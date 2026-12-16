{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Viewer.RefitScanFFI — REFITSCAN-MT (2026-09-05): bindings to
-- engine/refit_scan.{h,cpp}, the lock-free chunked kernel that replaces the three
-- candidate comprehensions of 'Viewer.TextureCache.runTextureRefitPass' (demote /
-- sharpen / self-baked). Design: _JOBSYS_RUNG_NEXT_DESIGN.md.
--
-- Everything that crosses is POD. The caller (render thread, inside the eviction
-- pass) pokes the SAME maps the Haskell pass read — Map.toAscList / Set.toAscList
-- order for the Haskell-owned ones, engine-snapshot order for the two engine lists
-- (the kernel sorts those with Map.fromList last-wins semantics) — into ONE arena,
-- calls the kernel, and peeks back the selected candidates as the same
-- @(uuid, curDiscard, target, distSq)@ tuples the comprehensions produce. hs-render
-- stays the sole forcer of every map involved; no thunk is shared with a worker.
--
-- Every exported function carries {-# INLINE #-} (module-extraction rule:
-- GHC binary-layout sensitivity breaks TP without them).
module Viewer.RefitScanFFI
  ( RefitScanParams(..)
  , RefitScanStats(..)
  , RefitScanCand
  , refitScanAbiOk
  , refitScanRun
  , refitScanEngineTables
  ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import Foreign.Marshal.Alloc (allocaBytes, alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr, nullPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID(..))

-- ---------------------------------------------------------------------------
-- C imports (all `unsafe`: render-thread-only, no callbacks into Haskell, bounded
-- work — the kernel's job_parallel_for barrier is the same shape collect_fold takes)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "refit_scan_sizeof_row"    c_refit_scan_sizeof_row    :: IO Word32
foreign import ccall unsafe "refit_scan_sizeof_kvf"    c_refit_scan_sizeof_kvf    :: IO Word32
foreign import ccall unsafe "refit_scan_sizeof_kvi"    c_refit_scan_sizeof_kvi    :: IO Word32
foreign import ccall unsafe "refit_scan_sizeof_out"    c_refit_scan_sizeof_out    :: IO Word32
foreign import ccall unsafe "refit_scan_sizeof_table"  c_refit_scan_sizeof_table  :: IO Word32
foreign import ccall unsafe "refit_scan_sizeof_inputs" c_refit_scan_sizeof_inputs :: IO Word32
foreign import ccall unsafe "refit_scan_sizeof_params" c_refit_scan_sizeof_params :: IO Word32
foreign import ccall unsafe "refit_scan_engine_tables"
  c_refit_scan_engine_tables :: Ptr Word8 -> Word32 -> Ptr Word32 -> Ptr Word8 -> Word32 -> Ptr Word32 -> IO Word32
foreign import ccall unsafe "refit_scan_run"
  c_refit_scan_run :: Ptr Word8 -> Ptr Word8
                   -> Ptr Word8 -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word8 -> Word32
                   -> Ptr Word32 -> IO Word32

-- | The scalar environment of one pass, computed by the caller EXACTLY as the legacy
-- comprehensions compute it (nothing is re-derived C-side with different arithmetic).
-- Field order == the C struct (refit_scan.h RefitScanParams, 60 bytes).
data RefitScanParams = RefitScanParams
  { rspFrameCount     :: !Int
  , rspCooldownFrames :: !Int     -- ^ refitCooldownFrames
  , rspResidencyOn    :: !Bool    -- ^ vramResidencyEnabled (demote target selector)
  , rspDemoteEligible :: !Bool    -- ^ the caller's lagged vramP fire gate (&& the [SENSOR-TRUTH] vendor guard)
  , rspSharpenOk      :: !Bool    -- ^ texSharpenEnabled && residency && sharpenGateOpen (device fraction) && vendor guard
  , rspSelfBakeOk     :: !Bool    -- ^ texSharpenEnabled && residency && not (Set.null selfBakedSet) && vendor guard
  , rspPressureFloor  :: !Int     -- ^ the pass's pressureFloor (fast-sensor ladder)
  , rspBufferSteps    :: !Int     -- ^ vramBufferSteps
  , rspRefitBatch     :: !Int     -- ^ demote @take@
  , rspSharpenBatchN  :: !Int     -- ^ sharpen @take@
  , rspVramP          :: !Float
  , rspVramFast       :: !Float
  , rspHpx            :: !Float
  , rspKProj          :: !Float   -- ^ @hpx / (2 * tan (defaultVfov / 2))@ — computed by the caller in Float
  , rspSevereVramP    :: !Float   -- ^ refitSevereVramP
  , rspUseEngineTables :: !Bool   -- ^ REFITTABLES rung 8: the kernel snapshots engMax/rep itself; the
                                  --   caller passes EMPTY engMax/rep lists (see 'refitScanEngineTables')
  }

-- | refit_scan_run's outStats[12].
data RefitScanStats = RefitScanStats
  { rssRows         :: !Int
  , rssDemoteCand   :: !Int
  , rssSharpenCand  :: !Int
  , rssSelfBakeCand :: !Int
  , rssDemoteOut    :: !Int
  , rssSharpenOut   :: !Int
  , rssSelfBakeOut  :: !Int
  , rssParChunks    :: !Int   -- ^ 1 == the serial-cutoff arm ran
  , rssKernelUs     :: !Int   -- ^ dispatch -> barrier (FREE)
  , rssSortUs       :: !Int   -- ^ gather + stable sort + take (PIN_SEQ)
  , rssAnomalies    :: !Int   -- ^ rows whose Haskell twin would have thrown / NaN'd
  , rssCapped       :: !Int   -- ^ 1 if an output array was undersized (a caller bug)
  } deriving (Show)

-- | One selected candidate — the legacy tuple shape @(uuid, curDiscard, target, distSq)@.
type RefitScanCand = (LLUUID, Int, Int, Float)

rowSize, kvSize, outSize, tableSize, inputsSize, paramsSize, statCount :: Int
rowSize    = 20
kvSize     = 20
outSize    = 28
tableSize  = 16
inputsSize = 160
paramsSize = 64
statCount  = 12

-- | One-time FFI layout check (the seven pack(1) sizes). Read by TextureCache's
-- 'refitScanEnabled' so a drifted struct disables the kernel LOUDLY instead of
-- feeding it mis-laid bytes. NOINLINE CAF: evaluated once, prints once.
{-# NOINLINE refitScanAbiOk #-}
refitScanAbiOk :: Bool
refitScanAbiOk = unsafePerformIO $ do
  r  <- fromIntegral <$> c_refit_scan_sizeof_row
  kf <- fromIntegral <$> c_refit_scan_sizeof_kvf
  ki <- fromIntegral <$> c_refit_scan_sizeof_kvi
  o  <- fromIntegral <$> c_refit_scan_sizeof_out
  t  <- fromIntegral <$> c_refit_scan_sizeof_table
  i  <- fromIntegral <$> c_refit_scan_sizeof_inputs
  p  <- fromIntegral <$> c_refit_scan_sizeof_params
  let ok = r == rowSize && kf == kvSize && ki == kvSize && o == outSize
        && t == tableSize && i == inputsSize && p == paramsSize
  when (not ok) $ do
    let m = "[REFITSCAN] ABI MISMATCH — C sizes row/kvf/kvi/out/table/inputs/params = "
            ++ show [r, kf, ki, o, t, i, p] ++ " vs Haskell "
            ++ show [rowSize, kvSize, kvSize, outSize, tableSize, inputsSize, paramsSize]
            ++ "; kernel DISABLED, legacy comprehensions in force"
    putStrLn m; hPutStrLn stderr m; hFlush stdout; hFlush stderr
  pure ok

-- | Copy a UUID's 16 bytes to @p+off@, zero-filling a short ByteString exactly as
-- SceneFFI.pokeUUID / CollectFFI.pokeUuidAt do.
{-# INLINE pokeUuidAt #-}
pokeUuidAt :: Ptr Word8 -> Int -> LLUUID -> IO ()
pokeUuidAt p off (LLUUID bs) = do
  let dst = p `plusPtr` off :: Ptr Word8
      n   = BS.length bs
  if n >= 16
    then BSU.unsafeUseAsCString bs $ \src -> copyBytes dst (castPtr src) 16
    else do
      fillBytes dst 0 16
      when (n > 0) $ BSU.unsafeUseAsCString bs $ \src -> copyBytes dst (castPtr src) n

{-# INLINE peekUuidAt #-}
peekUuidAt :: Ptr Word8 -> Int -> IO LLUUID
peekUuidAt p off = LLUUID <$> BS.packCStringLen (castPtr (p `plusPtr` off), 16)

-- | Run the scan over the pass's inputs. Table arguments, in order:
--   rows      : the @decoded@ map, 'Map.toAscList' (uuid, curDiscard)
--   dist/size : distMap / sizeMap, 'Map.toAscList'
--   engMax/rep: the engine snapshot LISTS as read this pass — (LLUUID u, maxDim) /
--               (LLUUID u, repeat) in ENGINE order (the kernel sorts, last-wins)
--   cooldown  : tcRefitCooldownRef, 'Map.toAscList' (uuid, lastRefitFrame)
--   selfTex / hud / inflight / selfBaked : the four Sets, 'Set.toAscList'
-- Returns @Nothing@ only when the kernel refused its arguments (the caller then takes
-- the legacy arm); otherwise the three batches in the legacy order + the stats.
-- | REFITTABLES rung 8: the raw resolution / max-repeat records the LAST kernel run used
-- (engine order, the same 20-byte layout 'rendererSnapshotResolution' /
-- 'rendererSnapshotMaxRepeats' parse), so the Haskell reference maps can be built from
-- exactly the kernel's inputs. ([], []) when the last run did not use engine tables.
{-# NOINLINE refitScanEngineTables #-}
refitScanEngineTables :: IO ([(BS.ByteString, Int)], [(BS.ByteString, Float)])
refitScanEngineTables =
  alloca $ \pM -> alloca $ \pR -> do
    used <- c_refit_scan_engine_tables nullPtr 0 pM nullPtr 0 pR
    if used == 0 then pure ([], []) else do
      nM <- fromIntegral <$> (peek pM :: IO Word32)
      nR <- fromIntegral <$> (peek pR :: IO Word32)
      allocaBytes (max 1 nM * 20) $ \bM -> allocaBytes (max 1 nR * 20) $ \bR -> do
        _ <- c_refit_scan_engine_tables bM (fromIntegral nM) pM bR (fromIntegral nR) pR
        let recI i = do
              let rec = bM `plusPtr` (i * 20)
              u <- BS.packCStringLen (castPtr rec, 16)
              r <- peekByteOff rec 16 :: IO Word32
              pure (u, fromIntegral r :: Int)
            recF i = do
              let rec = bR `plusPtr` (i * 20)
              u <- BS.packCStringLen (castPtr rec, 16)
              r <- peekByteOff rec 16 :: IO Float
              pure (u, r)
        ms <- mapM recI [0 .. nM - 1]
        rs <- mapM recF [0 .. nR - 1]
        pure (ms, rs)

{-# INLINE refitScanRun #-}
refitScanRun :: [(LLUUID, Int)] -> [(LLUUID, Float)] -> [(LLUUID, Float)]
             -> [(LLUUID, Int)] -> [(LLUUID, Float)] -> [(LLUUID, Int)]
             -> [LLUUID] -> [LLUUID] -> [LLUUID] -> [LLUUID]
             -> RefitScanParams
             -> IO (Maybe ([RefitScanCand], [RefitScanCand], [RefitScanCand], RefitScanStats))
refitScanRun rows dist size engMax rep cooldown selfTex hud inflight selfBaked p = do
  let nRows  = length rows
      nDist  = length dist
      nSize  = length size
      nMax   = length engMax
      nRep   = length rep
      nCool  = length cooldown
      nSelf  = length selfTex
      nHud   = length hud
      nInfl  = length inflight
      nBaked = length selfBaked
      -- output capacities: the takes, and (self-baked ⇒ member of the set) the set size
      maxD   = max 0 (rspRefitBatch p)
      maxS   = max 0 (rspSharpenBatchN p)
      maxB   = nBaked
      align4 x = ((x + 3) `div` 4) * 4
      -- ONE arena; every region 4-aligned (the packed C structs need none, the uint32
      -- stats array does; the pointer fields are 8-aligned by the 16-byte table stride
      -- starting at a 4-aligned inputs offset — x86-64 tolerates it, and the C side
      -- memcpy's the params/rows it reads).
      oParams = 0
      oStats  = align4 (oParams + paramsSize)
      oInputs = align4 (oStats  + statCount * 4)
      oRows   = align4 (oInputs + inputsSize)
      oDist   = align4 (oRows   + nRows  * rowSize)
      oSize   = align4 (oDist   + nDist  * kvSize)
      oMax    = align4 (oSize   + nSize  * kvSize)
      oRep    = align4 (oMax    + nMax   * kvSize)
      oCool   = align4 (oRep    + nRep   * kvSize)
      oSelf   = align4 (oCool   + nCool  * kvSize)
      oHud    = align4 (oSelf   + nSelf  * 16)
      oInfl   = align4 (oHud    + nHud   * 16)
      oBaked  = align4 (oInfl   + nInfl  * 16)
      oOutD   = align4 (oBaked  + nBaked * 16)
      oOutS   = align4 (oOutD   + maxD   * outSize)
      oOutB   = align4 (oOutS   + maxS   * outSize)
      total   = align4 (oOutB   + maxB   * outSize) + 16
  allocaBytes total $ \arenaAny -> do
    -- (no ScopedTypeVariables in this module: fix the arena's element type by a let)
    let arena = arenaAny :: Ptr Word8
    -- params (offsets == refit_scan.h RefitScanParams)
    let i32 :: Int -> Int32
        i32 = fromIntegral
        b32 :: Bool -> Int32
        b32 b = if b then 1 else 0
    pokeByteOff arena (oParams + 0)  (i32 (rspFrameCount p))
    pokeByteOff arena (oParams + 4)  (i32 (rspCooldownFrames p))
    pokeByteOff arena (oParams + 8)  (b32 (rspResidencyOn p))
    pokeByteOff arena (oParams + 12) (b32 (rspDemoteEligible p))
    pokeByteOff arena (oParams + 16) (b32 (rspSharpenOk p))
    pokeByteOff arena (oParams + 20) (b32 (rspSelfBakeOk p))
    pokeByteOff arena (oParams + 24) (i32 (rspPressureFloor p))
    pokeByteOff arena (oParams + 28) (i32 (rspBufferSteps p))
    pokeByteOff arena (oParams + 32) (i32 (rspRefitBatch p))
    pokeByteOff arena (oParams + 36) (i32 (rspSharpenBatchN p))
    pokeByteOff arena (oParams + 40) (rspVramP p)
    pokeByteOff arena (oParams + 44) (rspVramFast p)
    pokeByteOff arena (oParams + 48) (rspHpx p)
    pokeByteOff arena (oParams + 52) (rspKProj p)
    pokeByteOff arena (oParams + 56) (rspSevereVramP p)
    pokeByteOff arena (oParams + 60) (b32 (rspUseEngineTables p))
    -- tables
    let pokeKvI !off = go 0
          where go !_ [] = pure ()
                go !k ((u, v) : rest) = do
                  pokeUuidAt arena (off + k * kvSize) u
                  pokeByteOff arena (off + k * kvSize + 16) (i32 v)
                  go (k + 1) rest
        pokeKvF !off = go 0
          where go !_ [] = pure ()
                go !k ((u, v) : rest) = do
                  pokeUuidAt arena (off + k * kvSize) u
                  pokeByteOff arena (off + k * kvSize + 16) (v :: Float)
                  go (k + 1) rest
        pokeSet !off = go 0
          where go !_ [] = pure ()
                go !k (u : rest) = do
                  pokeUuidAt arena (off + k * 16) u
                  go (k + 1) rest
    pokeKvI oRows rows
    pokeKvF oDist dist
    pokeKvF oSize size
    pokeKvI oMax  engMax
    pokeKvF oRep  rep
    pokeKvI oCool cooldown
    pokeSet oSelf  selfTex
    pokeSet oHud   hud
    pokeSet oInfl  inflight
    pokeSet oBaked selfBaked
    -- the RefitScanInputs struct: ten 16-byte tables {ptr, n, sorted, pad}
    fillBytes (arena `plusPtr` oInputs) 0 inputsSize
    let pokeTable :: Int -> Int -> Int -> Bool -> IO ()
        pokeTable k off n sorted = do
          let t = oInputs + k * tableSize
          pokeByteOff arena t        (arena `plusPtr` off :: Ptr Word8)
          pokeByteOff arena (t + 8)  (fromIntegral n :: Word32)
          pokeByteOff arena (t + 12) (if sorted then 1 else 0 :: Word8)
    pokeTable 0 oRows  nRows  True
    pokeTable 1 oDist  nDist  True
    pokeTable 2 oSize  nSize  True
    pokeTable 3 oMax   nMax   False   -- engine list: kernel sorts, last duplicate wins
    pokeTable 4 oRep   nRep   False   -- engine list: kernel sorts, last duplicate wins
    pokeTable 5 oCool  nCool  True
    pokeTable 6 oSelf  nSelf  True
    pokeTable 7 oHud   nHud   True
    pokeTable 8 oInfl  nInfl  True
    pokeTable 9 oBaked nBaked True
    fillBytes (arena `plusPtr` oStats) 0 (statCount * 4)
    ok <- c_refit_scan_run (arena `plusPtr` oInputs) (arena `plusPtr` oParams)
                           (arena `plusPtr` oOutD) (fromIntegral maxD)
                           (arena `plusPtr` oOutS) (fromIntegral maxS)
                           (arena `plusPtr` oOutB) (fromIntegral maxB)
                           (castPtr (arena `plusPtr` oStats))
    st <- peekArray statCount (castPtr (arena `plusPtr` oStats) :: Ptr Word32)
    let stats = case map fromIntegral st of
          [a, b, c, d, e, f, g, h, i, j, k, l] -> RefitScanStats a b c d e f g h i j k l
          _ -> RefitScanStats 0 0 0 0 0 0 0 0 0 0 0 0
        peekOuts :: Int -> Int -> IO [RefitScanCand]
        peekOuts base n = mapM (\k -> do
            let o = base + k * outSize
            u <- peekUuidAt arena o
            c <- peekByteOff arena (o + 16) :: IO Int32
            t <- peekByteOff arena (o + 20) :: IO Int32
            d <- peekByteOff arena (o + 24) :: IO Float
            pure (u, fromIntegral c, fromIntegral t, d)) [0 .. n - 1]
    if ok == 0
      then pure Nothing
      else do
        dOut <- peekOuts oOutD (rssDemoteOut stats)
        sOut <- peekOuts oOutS (rssSharpenOut stats)
        bOut <- peekOuts oOutB (rssSelfBakeOut stats)
        pure (Just (dOut, sOut, bOut, stats))
