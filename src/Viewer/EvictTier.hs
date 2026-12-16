{-# LANGUAGE BangPatterns #-}
-- | E-1 eviction port (lane-ALPHA 2026-10-27; memory/lanes/lane-ALPHA_EVICTPORT_DESIGN_2026-10-27.md
-- s2-s4): the Haskell face of engine/evict_tier.{h,cpp}.
--
-- ONE render-thread crossing per eviction pass ('tierRun') replaces the Haskell frustum re-entry grace
-- traversal (MeshEviction's @gracedMeshProtect@, the 2.81 ms t12Grace leaf) and the per-tier
-- @evictOldestV2@ marshal. The engine keeps its own lid -> last-in-frustum table, fed from the SAME
-- drained {entered,left} pair 'noteFrustGraceDelta' folds into the Haskell IntMap; the Haskell IntMap
-- stays as the reference arm's state and the oracle's input.
--
-- Same-epoch fold (2026-10-28, Envy ruling ENVY_RULING_E1NVO_RESULT_2026-10-28.md addenda 1-2; fix page
-- lane-ALPHA_E1_SAME_EPOCH_FIX_PAGE_2026-10-28.md (A)): 'tierRun' makes TWO calls. The window call returns
-- the in-window lids; each is looked up in the SAME objectsRaw snapshot the Haskell reference folds
-- ('tiRow') and the rows go to the run, which folds them. The engine never reads the live scene store for
-- grace, so the fold and the reference see the same rows (time point, nearby window, DBUF bundle).
--
-- PIN_RENDER: every buffer and counter below is touched only on hs-render.
-- Buffers are PERSISTENT @malloc@ (allocated once, never freed; the remainder buffers grow only): no
-- per-pass alloca temporaries (creep guard, page s4b). The structs are poked / peeked by NUMBER;
-- engine/evict_tier.cpp static_asserts every offset used here.
--
-- Switches (read once; both default ON, opt-OUT):
--   OPENGIRL_EVICT_CPP=0         today's Haskell path (the reference arm)
--   OPENGIRL_T1SKIP=0            the C++ path with no Tier-1 skips
-- Diagnostics (never on a ship leg):
--   OPENGIRL_EVICT_CPP_ORACLE=N  every N-th pass: Haskell reference vs the C++ result (arms (i)/(ii))
--   OPENGIRL_EVICT_CPP_NEGCTL=1  oracle passes: the engine drops its smallest grace member
--   OPENGIRL_T1SKIP_NEGCTL=1     T1SKIP NEGCTL (G1): perturb a signature field + FORCE skips
module Viewer.EvictTier
  ( -- * Switches
    evictCppOn, t1SkipOn, evictCppOracleEvery, evictCppNegCtlOn, t1SkipNegCtlOn
    -- * Per-pass state
  , tierGraceNotedRef
    -- * The pass call
  , TierIn(..), TierOut(..), tierRun
  , tierOutT1, tierOutT2
  , tierPickGrace, tierPickOut
    -- * Oracle
  , tierOracleDue, tierGraceList, tierUnionHash, tierDryPick, tierRefOut, peekPicks
  , OracleCmp(..), tierOracleNote, tierOracleNoteTB, tierPrint
    -- * QC fixture
  , tierGraceFoldPod
  , pokeUuidSet
  ) where

import Control.Monad (when, unless, forM_)
import Data.IORef
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (alloca, callocBytes, reallocBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, nullPtr, plusPtr, castPtr)
import Foreign.Storable (peek, peekByteOff, peekElemOff, pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Numeric (showFFloat)
import Text.Read (readMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Set as Set

import LLCommon.UUID (LLUUID, uuidBytes, uuidFromBytes)

-- ---------------------------------------------------------------------------
-- Switches
-- ---------------------------------------------------------------------------

-- | E-1 port armed. DEFAULT-ON, opt-out OPENGIRL_EVICT_CPP=0.
{-# NOINLINE evictCppOn #-}
evictCppOn :: Bool
evictCppOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_CPP"
  pure $! mv /= Just "0"

-- | T1SKIP (skip the Tier-1 sweep while an empty sweep's inputs are unchanged). DEFAULT-ON, opt-out
-- OPENGIRL_T1SKIP=0. Meaningful only on the C++ path.
{-# NOINLINE t1SkipOn #-}
t1SkipOn :: Bool
t1SkipOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_T1SKIP"
  pure $! mv /= Just "0"

-- | OPENGIRL_EVICT_CPP_ORACLE=N: compare every N-th C++ pass (0 = off, the default).
{-# NOINLINE evictCppOracleEvery #-}
evictCppOracleEvery :: Int
evictCppOracleEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_CPP_ORACLE"
  pure $! maybe 0 (max 0) (mv >>= readMaybe)

{-# NOINLINE evictCppNegCtlOn #-}
evictCppNegCtlOn :: Bool
evictCppNegCtlOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_CPP_NEGCTL"
  pure $! mv == Just "1"

{-# NOINLINE t1SkipNegCtlOn #-}
t1SkipNegCtlOn :: Bool
t1SkipNegCtlOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_T1SKIP_NEGCTL"
  pure $! mv == Just "1"

-- | Set by 'noteFrustGraceDelta' when it folded a drained pair this pass; 'tierRun' hands it to the
-- engine (grace_noted: apply the captured pair) and clears it.
{-# NOINLINE tierGraceNotedRef #-}
tierGraceNotedRef :: IORef Bool
tierGraceNotedRef = unsafePerformIO (newIORef False)

-- ---------------------------------------------------------------------------
-- FFI (engine/evict_tier.h)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "engine_evict_tier_window"
  c_engine_evict_tier_window :: Ptr Word8 -> Ptr Word32 -> Ptr Word64 -> IO (Ptr Word32)
foreign import ccall unsafe "engine_evict_tier_run"
  c_engine_evict_tier_run :: Ptr Word8 -> Ptr Word8 -> IO Int32
foreign import ccall unsafe "engine_evict_tier_win_stats"
  c_engine_evict_tier_win_stats :: Ptr Word64 -> IO ()
foreign import ccall unsafe "engine_evict_tier_grace"
  c_engine_evict_tier_grace :: Ptr Word32 -> IO (Ptr Word8)
foreign import ccall unsafe "engine_evict_tier_union_hash"
  c_engine_evict_tier_union_hash :: IO Word64
foreign import ccall unsafe "engine_evict_tier_dry_pick"
  c_engine_evict_tier_dry_pick :: Word32 -> Word64 -> Word64 -> Ptr Word8 -> Word32 -> Word32
                               -> Ptr Word8 -> Ptr Word64 -> IO Word32
foreign import ccall unsafe "engine_evict_tier_pick_grace"
  c_engine_evict_tier_pick_grace :: Word32 -> Word64 -> Word64 -> Ptr Word8 -> Word32 -> Word32
                                 -> Ptr Word8 -> Ptr Word64 -> IO Word32
foreign import ccall unsafe "engine_evict_tier_grace_fold_pod"
  c_engine_evict_tier_grace_fold_pod :: Ptr Word32 -> Ptr Int64 -> Word32 -> Int64 -> Ptr Word32
                                     -> Ptr Word8 -> Ptr Word8 -> Word32 -> Word32 -> Ptr Word8
                                     -> Word32 -> IO Word32

-- ---------------------------------------------------------------------------
-- Persistent buffers
-- ---------------------------------------------------------------------------

-- EvictTierIn / EvictTierOut / EvictTierRow sizes and offsets (static_assert'd in evict_tier.cpp).
tierInSize, tierOutSize, offT1U, offT1F, offT2U, offT2F, outCap, rowSize :: Int
tierInSize  = 152
rowSize     = 24      -- lid u32 @0, present u8 @4, has_mesh u8 @5, mesh[16] @8
tierOutSize = 27784
offT1U = 136
offT1F = 16520
offT2U = 24712
offT2F = 26760
outCap = 1024    -- the reference / Tier-B out buffers hold up to EVICT_TIER_T1_CAP picks

{-# NOINLINE tierInBuf #-}
tierInBuf :: Ptr Word8
tierInBuf = unsafePerformIO (callocBytes tierInSize)

{-# NOINLINE tierOutBuf #-}
tierOutBuf :: Ptr Word8
tierOutBuf = unsafePerformIO (callocBytes tierOutSize)

-- | Grow-only remainder buffers: (pointer, capacity in UUIDs). One for the run / Tier-B, one for the
-- oracle's reference set, so a reference never overwrites the remainder the real pick still holds.
{-# NOINLINE tierExtraRef #-}
tierExtraRef :: IORef (Ptr Word8, Int)
tierExtraRef = unsafePerformIO (newIORef (nullPtr, 0))

{-# NOINLINE tierRefExtraRef #-}
tierRefExtraRef :: IORef (Ptr Word8, Int)
tierRefExtraRef = unsafePerformIO (newIORef (nullPtr, 0))

-- | Grow-only row buffer (pointer, capacity in rows) for the same-epoch fold.
{-# NOINLINE tierRowsRef #-}
tierRowsRef :: IORef (Ptr Word8, Int)
tierRowsRef = unsafePerformIO (newIORef (nullPtr, 0))

-- | The window call's out-params (k, live scene generation) and the win-stats out array.
{-# NOINLINE tierWinKBuf #-}
tierWinKBuf :: Ptr Word32
tierWinKBuf = unsafePerformIO (castPtr <$> callocBytes 4)
{-# NOINLINE tierWinGenBuf #-}
tierWinGenBuf :: Ptr Word64
tierWinGenBuf = unsafePerformIO (castPtr <$> callocBytes 8)
{-# NOINLINE tierWinStatsBuf #-}
tierWinStatsBuf :: Ptr Word64
tierWinStatsBuf = unsafePerformIO (castPtr <$> callocBytes (8 * 8))

-- | Out arrays for Tier-B's real pick and for the oracle's reference picks (outCap each).
{-# NOINLINE tierPickOutU #-}
tierPickOutU :: Ptr Word8
tierPickOutU = unsafePerformIO (callocBytes (outCap * 16))
{-# NOINLINE tierPickOutF #-}
tierPickOutF :: Ptr Word64
tierPickOutF = unsafePerformIO (castPtr <$> callocBytes (outCap * 8))
{-# NOINLINE tierRefOutU #-}
tierRefOutU :: Ptr Word8
tierRefOutU = unsafePerformIO (callocBytes (outCap * 16))
{-# NOINLINE tierRefOutF #-}
tierRefOutF :: Ptr Word64
tierRefOutF = unsafePerformIO (castPtr <$> callocBytes (outCap * 8))

-- | Write an ascending 'Set.Set' of UUIDs (Data.Set order = memcmp order, LLCommon.UUID's Ord) into a
-- grow-only buffer as 16N bytes. Returns the pointer and the count.
pokeUuidSet :: IORef (Ptr Word8, Int) -> Set.Set LLUUID -> IO (Ptr Word8, Int)
pokeUuidSet ref s = do
  let !n = Set.size s
  (p0, cap) <- readIORef ref
  p <- if n <= cap && p0 /= nullPtr
         then pure p0
         else do
           let !cap' = max 1024 (max n (cap * 2))
           p' <- reallocBytes p0 (cap' * 16)
           writeIORef ref (p', cap')
           pure p'
  let go !_ [] = pure ()
      go !i (u : us) = do
        BSU.unsafeUseAsCString (uuidBytes u) $ \src -> copyBytes (p `plusPtr` (i * 16)) (castPtr src) 16
        go (i + 1) us
  go (0 :: Int) (Set.toAscList s)
  pure (p, n)

-- | Write one EvictTierRow per window lid, in the window call's order, into the grow-only row buffer:
-- the lid as the reference snapshot sees it ('tiRow': Nothing = absent, Just Nothing = present with no
-- mesh, Just (Just m) = present with mesh m). Pad and the mesh bytes of mesh-less rows are not read.
pokeRows :: (Word32 -> Maybe (Maybe LLUUID)) -> Ptr Word32 -> Int -> IO (Ptr Word8)
pokeRows look pLids k = do
  (p0, cap) <- readIORef tierRowsRef
  p <- if k <= cap && p0 /= nullPtr
         then pure p0
         else do
           let !cap' = max 1024 (max k (cap * 2))
           p' <- reallocBytes p0 (cap' * rowSize)
           writeIORef tierRowsRef (p', cap')
           pure p'
  let u8 r o v = pokeByteOff r o (v :: Word8)
      go !i
        | i >= k = pure ()
        | otherwise = do
            lid <- peekElemOff pLids i
            let r = p `plusPtr` (i * rowSize)
            pokeByteOff r 0 lid
            case look lid of
              Nothing       -> u8 r 4 0 >> u8 r 5 0
              Just Nothing  -> u8 r 4 1 >> u8 r 5 0
              Just (Just m) -> do
                u8 r 4 1
                u8 r 5 1
                BSU.unsafeUseAsCString (uuidBytes m) $ \src -> copyBytes (r `plusPtr` 8) (castPtr src) 16
            go (i + 1)
  go 0
  pure p

-- ---------------------------------------------------------------------------
-- The pass call
-- ---------------------------------------------------------------------------

data TierIn = TierIn
  { tiFrame        :: !Int       -- ^ frameCount (stamp + grace-cutoff clock)
  , tiGraceFrames  :: !Int       -- ^ frustGraceFrames
  , tiCurFrame     :: !Word64    -- ^ mcRenderFrame (the LRU pick's render clock)
  , tiGraceEnabled :: !Bool
  , tiGracePrune   :: !Bool      -- ^ the mod-120 [FRUSTGRACE] prune ran this pass
  , tiGraceValve   :: !Bool      -- ^ combinedPressure > frustGraceHiWater && not yieldActive
  , tiWantGrace    :: !Bool
  , tiFlags        :: !Word32    -- ^ protFlags
  , tiT1Due        :: !Bool      -- ^ the whole Tier-1 gate, cacheSz > 1000 included
  , tiT1N          :: !Int
  , tiT2Due        :: !Bool
  , tiT2N          :: !Int
  , tiT1MinAge     :: !Word64
  , tiT2MinAge     :: !Word64
  , tiSigV         :: !Word64
  , tiSigI         :: !Word64
  , tiSigCache     :: !Word64
  , tiOracle       :: !Bool      -- ^ this pass is compared by the oracle
  , tiRow          :: Word32 -> Maybe (Maybe LLUUID)
    -- ^ the same-epoch row lookup: @fmap soMeshID (Map.lookup lid objectsRaw)@, the reference's snapshot
  , tiObjGen       :: !Word64    -- ^ efiObjectsRawGen (print-only context)
  , tiDbuf         :: !Bool      -- ^ a DBUF bundle drove this frame (print-only context)
  }

data TierOut = TierOut
  { toSuppressed :: !Bool, toValveHit :: !Bool, toGraceBuilt :: !Bool
  , toGraceN     :: !Int,  toStampsN  :: !Int
  , toT1Ran      :: !Bool, toT1Skipped :: !Bool, toT1Dry :: !Bool, toT1N :: !Int
  , toT2Ran      :: !Bool, toT2N :: !Int
  , toUnionN     :: !Int,  toUnionHash :: !Word64
  , toSkippedCum :: !Word64, toDryCum :: !Word64, toSkipMismCum :: !Word64, toHashMismCum :: !Word64
  , toEndSig     :: !Word64, toEndDl :: !Word64, toEndCap :: !Word64
  , toSpan0      :: !Int64, toSpan1 :: !Int64, toSpan2 :: !Int64   -- ^ QPC ticks: grace / Tier-1 / Tier-2
    -- Print-only context of the same-epoch fold (not in EvictTierOut):
  , toInWin      :: !Int      -- ^ rows handed to the run (the window call's k)
  , toLiveGen    :: !Word64   -- ^ scene_get_generation() at the window call
  , toObjGen     :: !Word64   -- ^ efiObjectsRawGen, echoed
  , toDbuf       :: !Bool     -- ^ tiDbuf, echoed
  }

-- | One pass: engine_evict_tier_window, the rows of its lids from 'tiRow', then engine_evict_tier_run.
-- The remainder (fullProtectExtra U admit) is marshalled only when a tier is due (the engine reads it
-- only then).
tierRun :: TierIn -> Set.Set LLUUID -> IO TierOut
tierRun ti remainder = do
  noted <- readIORef tierGraceNotedRef
  writeIORef tierGraceNotedRef False
  (pEx, nEx) <- if tiT1Due ti || tiT2Due ti
                  then pokeUuidSet tierExtraRef remainder
                  else pure (nullPtr, 0)
  let b = tierInBuf
      u32 o v = pokeByteOff b o (v :: Word32)
      u64 o v = pokeByteOff b o (v :: Word64)
      bit x = if x then 1 else 0 :: Word32
      negctl = (if evictCppNegCtlOn then 1 else 0) + (if t1SkipNegCtlOn then 6 else 0) :: Word32
      oracle = bit (tiOracle ti) + (if evictCppOracleEvery > 0 then 2 else 0) :: Word32
  pokeByteOff b 0 (fromIntegral (tiFrame ti) :: Int64)
  pokeByteOff b 8 (fromIntegral (tiGraceFrames ti) :: Int64)
  u64 16 (tiCurFrame ti)
  u32 24 (bit (tiGraceEnabled ti))
  u32 28 (bit noted)
  u32 32 (bit (tiGracePrune ti))
  u32 36 (bit (tiGraceValve ti))
  u32 40 (bit (tiWantGrace ti))
  u32 44 (tiFlags ti)
  pokeByteOff b 48 pEx
  u32 56 (fromIntegral nEx)
  u32 60 (bit (tiT1Due ti))
  u32 64 (fromIntegral (max 0 (tiT1N ti)))
  u32 68 (bit (tiT2Due ti))
  u32 72 (fromIntegral (max 0 (tiT2N ti)))
  u64 80 (tiT1MinAge ti)
  u64 88 (tiT2MinAge ti)
  u64 96 (tiSigV ti)
  u64 104 (tiSigI ti)
  u64 112 (tiSigCache ti)
  u32 120 (bit t1SkipOn)
  u32 124 oracle
  u32 128 negctl
  u32 132 0
  -- Same-epoch fold: the window call reads none of the row fields below.
  pLids <- c_engine_evict_tier_window tierInBuf tierWinKBuf tierWinGenBuf
  k <- fromIntegral <$> peek tierWinKBuf
  liveGen <- peek tierWinGenBuf
  pRows <- if k > 0 && pLids /= nullPtr then pokeRows (tiRow ti) pLids k else pure nullPtr
  pokeByteOff b 136 pRows
  u32 144 (fromIntegral k)
  u32 148 0
  rc <- c_engine_evict_tier_run tierInBuf tierOutBuf
  -- -2 (no window call) / -3 (row count) can only come from a change to this function: fail loudly.
  when (rc /= 0) $ error ("EvictTier.tierRun: engine_evict_tier_run rc=" ++ show rc ++ " k=" ++ show k)
  writeIORef tierLastCtxRef (k, tiObjGen ti, liveGen, tiDbuf ti)
  let o = tierOutBuf
      g32 :: Int -> IO Word32
      g32 = peekByteOff o
      g64 :: Int -> IO Word64
      g64 = peekByteOff o
      gb k = (/= 0) <$> g32 k
      gi k = fromIntegral <$> g32 k
      gt k = fromIntegral <$> g64 k
  TierOut <$> gb 0 <*> gb 4 <*> gb 8 <*> gi 12 <*> gi 16
          <*> gb 20 <*> gb 24 <*> gb 28 <*> gi 32
          <*> gb 36 <*> gi 40
          <*> gi 44 <*> g64 48
          <*> g64 56 <*> g64 64 <*> g64 72 <*> g64 80
          <*> g64 88 <*> g64 96 <*> g64 104
          <*> gt 112 <*> gt 120 <*> gt 128
          <*> pure k <*> pure liveGen <*> pure (tiObjGen ti) <*> pure (tiDbuf ti)

-- | The run's Tier-1 / Tier-2 out arrays (uuids 16N, frames), borrowed until the next 'tierRun'.
tierOutT1, tierOutT2 :: (Ptr Word8, Ptr Word64)
tierOutT1 = (tierOutBuf `plusPtr` offT1U, castPtr (tierOutBuf `plusPtr` offT1F))
tierOutT2 = (tierOutBuf `plusPtr` offT2U, castPtr (tierOutBuf `plusPtr` offT2F))

-- | Tier-B's real pick: remainder U this pass's engine grace set. Picks land in 'tierPickOut'.
tierPickGrace :: Int -> Word64 -> Word64 -> Set.Set LLUUID -> Word32 -> IO Int
tierPickGrace n minAge curFrame remainder flags
  | n <= 0 = pure 0
  | otherwise = do
      (p, k) <- pokeUuidSet tierExtraRef remainder
      fromIntegral <$> c_engine_evict_tier_pick_grace (fromIntegral (min n outCap)) minAge curFrame
                         (if k == 0 then nullPtr else p) (fromIntegral k) flags tierPickOutU tierPickOutF

tierPickOut :: (Ptr Word8, Ptr Word64)
tierPickOut = (tierPickOutU, tierPickOutF)

-- ---------------------------------------------------------------------------
-- Oracle
-- ---------------------------------------------------------------------------

{-# NOINLINE tierPassRef #-}
tierPassRef :: IORef Int
tierPassRef = unsafePerformIO (newIORef 0)

-- | Count one C++ pass; True when the oracle compares it (every N-th pass, N = evictCppOracleEvery).
tierOracleDue :: IO Bool
tierOracleDue = do
  p <- atomicModifyIORef' tierPassRef (\x -> (x + 1, x + 1))
  pure $! evictCppOracleEvery > 0 && p `mod` evictCppOracleEvery == 0

-- | The engine's grace set of the last run (sorted ascending).
tierGraceList :: IO [LLUUID]
tierGraceList = do
  (p, n) <- alloca $ \pc -> do
    p <- c_engine_evict_tier_grace pc
    n <- peek pc
    pure (p, fromIntegral n :: Int)
  if n == 0 || p == nullPtr then pure [] else peekUuids p n

tierUnionHash :: IO Word64
tierUnionHash = c_engine_evict_tier_union_hash

-- | The oracle's reference pick: the v2 union of @extra@ + the SAME ranking, DRY. Picks land in
-- 'tierRefOut'. Returns the (uuid, frame) list in pick order.
tierDryPick :: Int -> Word64 -> Word64 -> Set.Set LLUUID -> Word32 -> IO [(LLUUID, Word64)]
tierDryPick n minAge curFrame extra flags
  | n <= 0 = pure []
  | otherwise = do
      (p, k) <- pokeUuidSet tierRefExtraRef extra
      c <- fromIntegral <$> c_engine_evict_tier_dry_pick (fromIntegral (min n outCap)) minAge curFrame
                              (if k == 0 then nullPtr else p) (fromIntegral k) flags tierRefOutU tierRefOutF
      peekPicks tierRefOutU tierRefOutF c

tierRefOut :: (Ptr Word8, Ptr Word64)
tierRefOut = (tierRefOutU, tierRefOutF)

peekUuids :: Ptr Word8 -> Int -> IO [LLUUID]
peekUuids p n = mapM one [0 .. n - 1]
  where one i = do
          k16 <- BS.packCStringLen (p `plusPtr` (i * 16), 16)
          pure $! maybe (error "EvictTier: 16-byte uuid") id (uuidFromBytes k16)

peekPicks :: Ptr Word8 -> Ptr Word64 -> Int -> IO [(LLUUID, Word64)]
peekPicks pu pf c = do
  us <- peekUuids pu c
  fs <- peekArray c pf
  pure (zip us fs)

-- | One compared pass: what the Haskell reference and the engine disagreed on (each field = 1 per
-- mismatching item class) plus the vacuity facts.
data OracleCmp = OracleCmp
  { ocGraceMism :: !Bool, ocT1Mism :: !Bool, ocT2Mism :: !Bool, ocTBMism :: !Bool, ocUnionMism :: !Bool
  , ocGraceNonEmpty :: !Bool, ocT1Picked :: !Bool, ocT1Cmp :: !Bool, ocT2Cmp :: !Bool, ocTBCmp :: !Bool
  , ocSkipped :: !Bool
  }

data OracleAcc = OracleAcc
  { oaCmp :: !Int, oaMism :: !Int, oaGrace :: !Int, oaT1 :: !Int, oaT2 :: !Int, oaTB :: !Int
  , oaUnion :: !Int, oaGraceNE :: !Int, oaT1Picked :: !Int, oaT1Cmp :: !Int, oaT2Cmp :: !Int
  , oaTBCmp :: !Int, oaSkipCmp :: !Int, oaFirst :: !Int }

{-# NOINLINE tierOracleRef #-}
tierOracleRef :: IORef OracleAcc
tierOracleRef = unsafePerformIO (newIORef (OracleAcc 0 0 0 0 0 0 0 0 0 0 0 0 0 (-1)))

-- | The last run's T1SKIP counters (cumulative, engine-side), for the window line.
{-# NOINLINE tierLastOutRef #-}
tierLastOutRef :: IORef (Word64, Word64, Word64, Word64, Word64, Word64, Word64)
tierLastOutRef = unsafePerformIO (newIORef (0, 0, 0, 0, 0, 0, 0))

-- | The last run's same-epoch context (inWin k, efiObjectsRawGen, live gen at the window call, dbuf),
-- written by 'tierRun'. CONTEXT on the MISM / ORACLE lines, not a certificate: equal gens do not mean
-- equal rows (objectsRaw is a nearby window, and under DBUF the prior bundle's).
{-# NOINLINE tierLastCtxRef #-}
tierLastCtxRef :: IORef (Int, Word64, Word64, Bool)
tierLastCtxRef = unsafePerformIO (newIORef (0, 0, 0, False))

ctxStr :: IO String
ctxStr = do
  (k, og, lg, d) <- readIORef tierLastCtxRef
  pure $ " inWin=" ++ show k ++ " gen=" ++ show og ++ "/" ++ show lg ++ " dbuf=" ++ (if d then "1" else "0")

tierOracleNote :: Int -> OracleCmp -> IO ()
tierOracleNote frame c = do
  let i b = if b then 1 else 0
      anyM = ocGraceMism c || ocT1Mism c || ocT2Mism c || ocTBMism c || ocUnionMism c
  modifyIORef' tierOracleRef $ \a -> a
    { oaCmp = oaCmp a + 1, oaMism = oaMism a + i anyM
    , oaGrace = oaGrace a + i (ocGraceMism c), oaT1 = oaT1 a + i (ocT1Mism c), oaT2 = oaT2 a + i (ocT2Mism c)
    , oaTB = oaTB a + i (ocTBMism c), oaUnion = oaUnion a + i (ocUnionMism c)
    , oaGraceNE = oaGraceNE a + i (ocGraceNonEmpty c), oaT1Picked = oaT1Picked a + i (ocT1Picked c)
    , oaT1Cmp = oaT1Cmp a + i (ocT1Cmp c), oaT2Cmp = oaT2Cmp a + i (ocT2Cmp c), oaTBCmp = oaTBCmp a + i (ocTBCmp c)
    , oaSkipCmp = oaSkipCmp a + i (ocSkipped c)
    , oaFirst = if anyM && oaFirst a < 0 then frame else oaFirst a }
  when anyM $ do
    a <- readIORef tierOracleRef
    when (oaMism a <= 20) $ do
      cx <- ctxStr
      putStrLn $ "[EVICTCPP-MISM] f=" ++ show frame
              ++ " grace=" ++ show (i (ocGraceMism c) :: Int) ++ " t1=" ++ show (i (ocT1Mism c) :: Int)
              ++ " t2=" ++ show (i (ocT2Mism c) :: Int) ++ " tb=" ++ show (i (ocTBMism c) :: Int)
              ++ " union=" ++ show (i (ocUnionMism c) :: Int) ++ cx
      hFlush stdout

-- | Tier-B (the preemptive count cap) on a compared pass: its own compare class, folded into mismCum.
tierOracleNoteTB :: Int -> Bool -> IO ()
tierOracleNoteTB frame mism = do
  modifyIORef' tierOracleRef $ \a -> a
    { oaTBCmp = oaTBCmp a + 1
    , oaTB    = oaTB a + (if mism then 1 else 0)
    , oaMism  = oaMism a + (if mism then 1 else 0)
    , oaFirst = if mism && oaFirst a < 0 then frame else oaFirst a }
  when mism $ do
    cx <- ctxStr
    putStrLn $ "[EVICTCPP-MISM] f=" ++ show frame ++ " tb=1" ++ cx
    hFlush stdout

-- | Remember the run's cumulative engine counters for the window line (one IORef write per pass).
-- Called by the pass right after 'tierRun'.
-- ('tierPrint' reads them; it does not cross into the engine.)
noteOut :: TierOut -> IO ()
noteOut t = writeIORef tierLastOutRef
  (toSkippedCum t, toDryCum t, toSkipMismCum t, toHashMismCum t, toEndSig t, toEndDl t, toEndCap t)

-- | The mod-600 window lines. [EVICTCPP] on every C++-arm leg (vacuity: the path ran, the skip
-- counters); [EVICTCPP-ORACLE] when OPENGIRL_EVICT_CPP_ORACLE is set. arm=i (T1SKIP off) / ii (on).
tierPrint :: Int -> Maybe TierOut -> IO ()
tierPrint frame mOut = do
  forM_ mOut noteOut
  when (frame `mod` 600 == 0 && frame > 0) $ do
    passes <- readIORef tierPassRef
    (sk, dr, skM, hM, eS, eD, eC) <- readIORef tierLastOutRef
    -- Same-epoch window segment, report-only (Envy addendum 2 item 3; the stop rule is winMsPerFrame
    -- > 0.5 = back to Envy before landing): passes that asked for rows, their segment cost p50 / p99 /
    -- max, k p50 / max, and the segment's cumulative cost per frame. foldNoRows = TRIPWIRE, bar 0 on every
    -- leg (a fold on a pass whose window call asked for no rows; Envy ruling
    -- ENVY_RULING_E1_SAME_EPOCH_DIFF_2026-10-28.md item 1).
    c_engine_evict_tier_win_stats tierWinStatsBuf
    let ws j = peekElemOff tierWinStatsBuf j
    wN <- ws 0; wP50 <- ws 1; wP99 <- ws 2; wMaxNs <- ws 3; wSumNs <- ws 4; kP50 <- ws 5; kMax <- ws 6
    foldNoRows <- ws 7
    putStrLn $ "[EVICTCPP] f=" ++ show frame ++ " passes=" ++ show passes
            ++ " t1skip=" ++ show (if t1SkipOn then 1 else 0 :: Int)
            ++ " skipped=" ++ show sk ++ " dry=" ++ show dr
            ++ " skipMismCum=" ++ show skM ++ " hashMismCum=" ++ show hM
            ++ " endSig=" ++ show eS ++ " endDl=" ++ show eD ++ " endCap=" ++ show eC
            ++ " negctl=" ++ show (if evictCppNegCtlOn then 1 else 0 :: Int)
            ++ "/" ++ show (if t1SkipNegCtlOn then 1 else 0 :: Int)
            ++ " win=" ++ show wN ++ " inWinP50=" ++ show kP50 ++ " inWinMax=" ++ show kMax
            ++ " winUsP50=" ++ show wP50 ++ " winUsP99=" ++ show wP99
            ++ " winUsMax=" ++ show (wMaxNs `div` 1000)
            ++ " winMsPerFrame=" ++ showFFloat (Just 4) (fromIntegral wSumNs / 1e6 / fromIntegral frame :: Double) ""
            ++ " foldNoRows=" ++ show foldNoRows
    unless (evictCppOracleEvery <= 0) $ do
      a <- readIORef tierOracleRef
      cx <- ctxStr
      putStrLn $ "[EVICTCPP-ORACLE] arm=" ++ (if t1SkipOn then "ii" else "i")
              ++ " f=" ++ show frame ++ " every=" ++ show evictCppOracleEvery
              ++ " passes=" ++ show passes ++ " cmp=" ++ show (oaCmp a)
              ++ " skipped=" ++ show sk ++ " skippedCmp=" ++ show (oaSkipCmp a) ++ " dry=" ++ show dr
              ++ " mismCum=" ++ show (oaMism a)
              ++ " graceMism=" ++ show (oaGrace a) ++ " t1Mism=" ++ show (oaT1 a)
              ++ " t2Mism=" ++ show (oaT2 a) ++ " tbMism=" ++ show (oaTB a)
              ++ " unionMism=" ++ show (oaUnion a)
              ++ " skipMismCum=" ++ show skM ++ " hashMismCum=" ++ show hM
              ++ " firstMism=" ++ show (oaFirst a)
              ++ " endSig=" ++ show eS ++ " endDl=" ++ show eD ++ " endCap=" ++ show eC
              ++ " graceNonEmpty=" ++ show (oaGraceNE a) ++ " t1Cmp=" ++ show (oaT1Cmp a)
              ++ " t1Picked=" ++ show (oaT1Picked a) ++ " t2Cmp=" ++ show (oaT2Cmp a)
              ++ " tbCmp=" ++ show (oaTBCmp a) ++ cx
    hFlush stdout

-- ---------------------------------------------------------------------------
-- QC fixture
-- ---------------------------------------------------------------------------

-- | The production grace fold over POD inputs: stamps (lid, frame), cutoff, objects (lid, Maybe mesh).
-- Returns the engine's sorted unique mesh set. @sabotage@ drops its smallest member (NEG control).
tierGraceFoldPod :: [(Word32, Int64)] -> Int64 -> [(Word32, Maybe LLUUID)] -> Bool -> IO [LLUUID]
tierGraceFoldPod stamps cutoff objs sabotage = do
  let n = length stamps
      m = length objs
      zero16 = BS.replicate 16 0
  allocaArray (max 1 n) $ \pL -> allocaArray (max 1 n) $ \pF ->
    allocaArray (max 1 m) $ \oL -> allocaArray (max 1 m) $ \oH -> allocaArray (max 1 (m * 16)) $ \oM ->
      allocaArray (max 1 (n * 16)) $ \out -> do
        pokeArray pL (map fst stamps)
        pokeArray pF (map snd stamps)
        pokeArray oL (map fst objs)
        pokeArray (oH :: Ptr Word8) [ maybe 0 (const 1) mm | (_, mm) <- objs ]
        forM_ (zip [0 :: Int ..] objs) $ \(j, (_, mm)) ->
          BSU.unsafeUseAsCString (maybe zero16 uuidBytes mm) $ \src ->
            copyBytes ((oM :: Ptr Word8) `plusPtr` (j * 16)) (castPtr src) 16
        c <- fromIntegral <$> c_engine_evict_tier_grace_fold_pod pL pF (fromIntegral n) cutoff oL
                                oH oM (fromIntegral m)
                                (if sabotage then 1 else 0) out (fromIntegral n)
        peekUuids out (min c n)
