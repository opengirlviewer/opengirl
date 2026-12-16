{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | VISCORE — CPU arc lane B, rung 1 (2026-09-23). The render thread's per-frame visible-set algebra in C++
-- (@engine/frame_core_vis.cpp@) over the scene-double-buffer bundle's sorted raw-visible lid vector.
--
-- WHAT IT REPLACES in @app/OpenGirl.hs@ (all on worker-bundle frames, i.e. every production frame): the
-- sticky cull-departure hysteresis ('applyCullHystSticky'), the draw-cache fingerprint fold ('visFPHs'), and the
-- committed-set diff ('thisVisLIDs' / 'v2Delta' / 'v2Departed'). Each was one or more O(visible) walks or
-- IntSet builds over ~14k boxed rows every frame; VISCORE is one merge pass over a 4-byte-per-member vector.
--
-- PIN CLASSES (CLAUDE.md PIN TAXONOMY):
--   'vcFrame', 'resetHyst', 'absentMap', 'seedHyst' : PIN_RENDER (render-owned C++ state; kernel is FREE).
--   'commit', 'seedCommitted'                        : PIN_SEQ(GAP-3) — called exactly where OpenGirl.hs
--                                                      advances lastVisibleLIDsRef, under the same predicate.
--   'packVisLids'                                    : runs on the SDB worker inside its existing sole-forcer
--                                                      domain, over an IntMap whose spine the worker forced.
--
-- FLAGS: OPENGIRL_VISCORE=0 opts out (master's path, byte-identical). OPENGIRL_VISCORE_ORACLE=1 runs the legacy
-- Haskell path on its own state every frame and compares ([VISCORE-ORACLE]). OPENGIRL_VISCORE_NEGCTL=1|2
-- perturbs the C++ OUTPUT (1: drop the smallest held lid, 2: drop the smallest entered lid) so the oracle must
-- fire. The reference model ('hystStepRef', 'visFPRef', 'fnvLids') is the one the QuickCheck selftest
-- (@app/VisCoreSelftest.hs@, exe @viscore-selftest@) holds the C++ kernel to.
module Viewer.Frame.VisCore
  ( VisLids(..)
  , VcOut(..)
  , viscoreEnabled, viscoreOracleOn, viscoreNegctl
  , packVisLids
  , vcFrame, commit, seedCommitted, resetHyst, absentMap, seedHyst, setNegctl
  , diffValid, needSeed
  , noteFallback, noteSelfCheck
  , statsTick
  , fnvLids, visFPRef, hystStepRef
  , OracleIn(..), oracleCompare
  , banner
  ) where

import Control.Monad (when, unless)
import Data.Bits (xor, (.&.))
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.Int (Int32)
import Data.Word (Word32, Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen, allocaArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peekByteOff, pokeElemOff)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Frame.VisPhase (visPhaseOn)

-- ── flags ──────────────────────────────────────────────────────────────────────

-- VISPHASE (2026-09-28): under the chunk umbrella; OPENGIRL_VISPHASE=0 or OPENGIRL_VISCORE=0 = off.
{-# NOINLINE viscoreEnabled #-}
viscoreEnabled :: Bool
viscoreEnabled = visPhaseOn && unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_VISCORE")

{-# NOINLINE viscoreOracleOn #-}
viscoreOracleOn :: Bool
viscoreOracleOn = viscoreEnabled && unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_VISCORE_ORACLE")

{-# NOINLINE viscoreNegctl #-}
viscoreNegctl :: Int
viscoreNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VISCORE_NEGCTL"
  pure $ case v of { Just "1" -> 1; Just "2" -> 2; _ -> 0 }

{-# INLINE banner #-}
banner :: String
banner
  | not viscoreEnabled = "[VISCORE] OFF (OPENGIRL_VISCORE=0) - legacy Haskell hysteresis / visFP / visible diff"
  | otherwise = "[VISCORE] ON (default; OPENGIRL_VISCORE=0 opts out): visible-set algebra in C++ over the bundle's"
      ++ " sorted lids" ++ (if viscoreOracleOn then " | ORACLE every frame" else "")
      ++ (if viscoreNegctl /= 0 then " | NEGCTL=" ++ show viscoreNegctl ++ " (oracle MUST fire)" else "")

-- ── FFI ────────────────────────────────────────────────────────────────────────

foreign import ccall unsafe "fcvis_frame"
  c_fcvis_frame :: Ptr Word32 -> Word32 -> Int32 -> Int32 -> Ptr () -> IO Int32
foreign import ccall unsafe "fcvis_commit"
  c_fcvis_commit :: Int32 -> IO ()
foreign import ccall unsafe "fcvis_seed_committed"
  c_fcvis_seed_committed :: Ptr Word32 -> Word32 -> IO Int32
foreign import ccall unsafe "fcvis_reset_hyst"
  c_fcvis_reset_hyst :: IO ()
foreign import ccall unsafe "fcvis_get_absent"
  c_fcvis_get_absent :: Ptr Word32 -> Ptr Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "fcvis_seed_hyst"
  c_fcvis_seed_hyst :: Ptr Word32 -> Word32 -> Ptr Word32 -> Ptr Word32 -> Word32 -> IO Int32
foreign import ccall unsafe "fcvis_set_negctl"
  c_fcvis_set_negctl :: Int32 -> IO ()
foreign import ccall unsafe "fcvis_stats"
  c_fcvis_stats :: Ptr Word64 -> Word32 -> IO Word32

-- FcVisOut layout (engine/frame_core_vis.h; static_assert'ed = 88 bytes in the .cpp):
--   10 x uint32 @0..36, visFP @40, finalHash @48, committedHash @56, held* @64, entered* @72, departed* @80.
fcVisOutBytes :: Int
fcVisOutBytes = 88

{-# NOINLINE outBuf #-}
outBuf :: Ptr ()
outBuf = unsafePerformIO (mallocBytes fcVisOutBytes)

{-# NOINLINE negctlArmed #-}
negctlArmed :: IORef Bool
negctlArmed = unsafePerformIO (newIORef False)

-- ── the bundle's raw visible lids ─────────────────────────────────────────────

-- | The raw (pre-hysteresis) visible localIds of one bundle, strictly ascending, in a pinned buffer the bundle
-- owns (immutable after publish, so the render thread reads it with no race against the next build).
data VisLids = VisLids !(ForeignPtr Word32) !Int

-- | Worker side: pack the keys of the bundle's visible index (spine already forced by the worker). The caller
-- passes the length of the bundle's visible list: if the index has fewer keys, the list carried a duplicated
-- (recycled) localId, the legacy fold would count it twice, and VISCORE must not stand in for it -> Nothing,
-- the render thread uses the legacy path for that frame (exact). Nothing too when VISCORE is off, so the
-- opt-out arm does not even pay the pack.
{-# INLINE packVisLids #-}
packVisLids :: Int -> IntMap.IntMap a -> IO (Maybe VisLids)
packVisLids nVisible m
  | not viscoreEnabled = pure Nothing
  | otherwise = do
      let !n = IntMap.size m
      if n /= nVisible then pure Nothing else do
        fp <- mallocForeignPtrArray (max 1 n)
        withForeignPtr fp $ \p -> do
          let go !i (k:ks) = pokeElemOff p i (fromIntegral k :: Word32) >> go (i + 1) ks
              go _  []     = pure ()
          go 0 (IntMap.keys m)
        pure (Just (VisLids fp n))

-- ── one frame ──────────────────────────────────────────────────────────────────

data VcOut = VcOut
  { vcNRaw, vcNHeld, vcNFinal, vcNSticky, vcNAbsorbed, vcNDepH :: !Int
  , vcNEntered, vcNDeparted, vcNCommittedPrev, vcFlags :: !Int
  , vcVisFP, vcFinalHash, vcCommittedHash :: !Word64
  , vcHeld, vcEntered, vcDeparted :: ![Int]   -- ascending
  }

{-# INLINE diffValid #-}
diffValid :: VcOut -> Bool
diffValid o = vcFlags o .&. 1 /= 0

{-# INLINE needSeed #-}
needSeed :: VcOut -> Bool
needSeed o = vcFlags o .&. 2 /= 0

-- | Run the kernel for this bundle frame. Nothing = refused (unsorted input / OOM): caller uses its own path.
{-# INLINE vcFrame #-}
vcFrame :: VisLids -> Int -> Bool -> IO (Maybe VcOut)
vcFrame (VisLids fp n) effK callerPrevEmpty = do
  armed <- readIORef negctlArmed
  unless armed $ do
    writeIORef negctlArmed True
    when (viscoreNegctl /= 0) $ c_fcvis_set_negctl (fromIntegral viscoreNegctl)
  rc <- withForeignPtr fp $ \p ->
          c_fcvis_frame p (fromIntegral n) (fromIntegral (max 0 effK))
                        (if callerPrevEmpty then 1 else 0) outBuf
  if rc /= 0
    then do modifyIORef' refusalRef (+ 1); pure Nothing
    else do
      let u32 :: Int -> IO Int
          u32 off = (fromIntegral :: Word32 -> Int) <$> peekByteOff outBuf off
          u64 :: Int -> IO Word64
          u64 = peekByteOff outBuf
          arr :: Int -> Int -> IO [Int]
          arr off cnt
            | cnt <= 0  = pure []
            | otherwise = do
                p <- peekByteOff outBuf off :: IO (Ptr Word32)
                if p == nullPtr then pure [] else map fromIntegral <$> peekArray cnt p
      nRaw <- u32 0; nHeld <- u32 4; nFinal <- u32 8; nSticky <- u32 12; nAbs <- u32 16; nDepH <- u32 20
      nEnt <- u32 24; nDep <- u32 28; nComm <- u32 32; flags <- u32 36
      fpv <- u64 40; fh <- u64 48; ch <- u64 56
      held <- arr 64 nHeld
      ent  <- arr 72 nEnt
      dep  <- arr 80 nDep
      pure $! Just VcOut
        { vcNRaw = nRaw, vcNHeld = nHeld, vcNFinal = nFinal, vcNSticky = nSticky, vcNAbsorbed = nAbs
        , vcNDepH = nDepH, vcNEntered = nEnt, vcNDeparted = nDep, vcNCommittedPrev = nComm, vcFlags = flags
        , vcVisFP = fpv, vcFinalHash = fh, vcCommittedHash = ch
        , vcHeld = held, vcEntered = ent, vcDeparted = dep }

-- | Selftest hook: arm (or disarm, 0) the C++ output negative control directly, overriding the env flag.
setNegctl :: Int -> IO ()
setNegctl m = do
  writeIORef negctlArmed True
  c_fcvis_set_negctl (fromIntegral m)

{-# INLINE commit #-}
commit :: Bool -> IO ()
commit b = c_fcvis_commit (if b then 1 else 0)

{-# INLINE seedCommitted #-}
seedCommitted :: [Int] -> IO ()
seedCommitted lids = do
  _ <- withArrayLen (map fromIntegral lids :: [Word32]) $ \n p -> c_fcvis_seed_committed p (fromIntegral n)
  modifyIORef' seedCommitRef (+ 1)

{-# INLINE resetHyst #-}
resetHyst :: IO ()
resetHyst = c_fcvis_reset_hyst

-- | The C++ absent map (lid -> consecutive-absence count), for a fallback frame run by the legacy path.
{-# INLINE absentMap #-}
absentMap :: IO (IntMap.IntMap Int)
absentMap = do
  n0 <- c_fcvis_get_absent nullPtr nullPtr 0
  let n = fromIntegral n0 :: Int
  if n == 0 then pure IntMap.empty else
    allocaArray n $ \pl -> allocaArray n $ \pc -> do
      _ <- c_fcvis_get_absent pl pc (fromIntegral n)
      ls <- peekArray n pl
      cs <- peekArray n pc
      pure $! IntMap.fromDistinctAscList (zip (map fromIntegral ls) (map fromIntegral cs))

-- | Hand the legacy path's resulting hysteresis state to C++ (fallback frames only).
{-# INLINE seedHyst #-}
seedHyst :: [Int] -> [(Int, Int)] -> IO ()
seedHyst finalLids absent = do
  _ <- withArrayLen (map fromIntegral finalLids :: [Word32]) $ \nf pf ->
         withArrayLen (map (fromIntegral . fst) absent :: [Word32]) $ \na pa ->
           withArrayLen (map (fromIntegral . snd) absent :: [Word32]) $ \_ pc ->
             c_fcvis_seed_hyst pf (fromIntegral nf) pa pc (fromIntegral na)
  pure ()

-- ── counters + the periodic line ───────────────────────────────────────────────

{-# NOINLINE refusalRef #-}
refusalRef :: IORef Int
refusalRef = unsafePerformIO (newIORef 0)
{-# NOINLINE fallbackRef #-}
fallbackRef :: IORef Int
fallbackRef = unsafePerformIO (newIORef 0)
{-# NOINLINE seedCommitRef #-}
seedCommitRef :: IORef Int
seedCommitRef = unsafePerformIO (newIORef 0)
{-# NOINLINE selfCheckRef #-}
selfCheckRef :: IORef (Int, Int)     -- (checks, mismatches)
selfCheckRef = unsafePerformIO (newIORef (0, 0))

{-# INLINE noteFallback #-}
noteFallback :: IO ()
noteFallback = modifyIORef' fallbackRef (+ 1)

{-# INLINE noteSelfCheck #-}
noteSelfCheck :: Bool -> IO ()
noteSelfCheck ok = modifyIORef' selfCheckRef (\(c, m) -> (c + 1, if ok then m else m + 1))

-- | Every 600 frames: C++ counters + Haskell fallback/seed/self-check counters.
{-# INLINE statsTick #-}
statsTick :: Int -> IO ()
statsTick frameCount = when (viscoreEnabled && frameCount > 0 && frameCount `mod` 600 == 0) $ do
  st <- allocaArray 9 $ \p -> do
    n <- c_fcvis_stats p 9
    peekArray (fromIntegral n) p
  fb <- readIORef fallbackRef
  sc <- readIORef seedCommitRef
  rf <- readIORef refusalRef
  (chk, mis) <- readIORef selfCheckRef
  let at i = if i < length st then st !! i else 0
      nsPer = if at 0 == 0 then 0 else (fromIntegral (at 8) / fromIntegral (at 0) / 1000 :: Double)
  putStrLn $ "[VISCORE] f=" ++ show frameCount ++ " frames=" ++ show (at 0) ++ " commits=" ++ show (at 1)
    ++ " cppSeeds=" ++ show (at 2) ++ " hystResets=" ++ show (at 3) ++ " bufGrows=" ++ show (at 4)
    ++ " prevCleared=" ++ show (at 5) ++ " needSeed=" ++ show (at 6) ++ " cppRefusals=" ++ show (at 7)
    ++ " usPerCall=" ++ show (fromIntegral (round (nsPer * 100) :: Int) / 100 :: Double)
    ++ " | hsRefusals=" ++ show rf ++ " fallbacks=" ++ show fb ++ " commitSeeds=" ++ show sc
    ++ " selfCheck=" ++ show chk ++ "/mism=" ++ show mis
  hFlush stdout

-- ── reference model (the legacy semantics, on lids) ───────────────────────────

-- | Word-wise FNV-1a-64 over an ascending lid list (== fcvis_hash).
{-# INLINE fnvLids #-}
fnvLids :: [Int] -> Word64
fnvLids = foldl' (\h l -> (h `xor` fromIntegral l) * 1099511628211) 14695981039346656037

-- | visFPHs under OPENGIRL_VISFP_TIERHOLD (default on) and TTGEN off: |final| xor fold(lid*2654435761).
{-# INLINE visFPRef #-}
visFPRef :: Int -> [Int] -> Word64
visFPRef n = foldl' (\acc l -> acc `xor` (fromIntegral l * 2654435761)) (fromIntegral n)

-- | One hysteresis step, the legacy 'applyCullHystSticky' logic on lids (OpenGirl.hs @39cbc87b :12339-12380).
-- Inputs: effK, prev-final lids, absent map (previous frame's kept), raw lids.
-- Outputs: held (ascending), absent kept, nSticky, nAbsorbed, nDeparted(hyst).
{-# INLINE hystStepRef #-}
hystStepRef :: Int -> IntSet.IntSet -> IntMap.IntMap Int -> IntSet.IntSet
            -> ([Int], IntMap.IntMap Int, Int, Int, Int)
hystStepRef effK prevFinal absent raw =
  let departedLids = [ lid | lid <- IntSet.toList prevFinal, not (IntSet.member lid raw) ]
      step (hd, ab, ns) lid =
        let cnt = IntMap.findWithDefault 0 lid absent + 1
        in if cnt <= effK then (lid : hd, IntMap.insert lid cnt ab, ns + 1) else (hd, ab, ns)
      (heldRev, absentKept, nSticky) = foldl' step ([], IntMap.empty, 0 :: Int) departedLids
      nAbsorbed = length [ () | lid <- IntSet.toList raw, IntMap.member lid absent ]
  in (reverse heldRev, absentKept, nSticky, nAbsorbed, length departedLids)

-- ── the same-frame oracle ──────────────────────────────────────────────────────

-- | What the legacy path produced this frame, reduced to lids (the render thread fills it from the legacy run
-- on the oracle's own IORefs).
data OracleIn = OracleIn
  { oiFrame      :: !Int
  , oiHeldAsc    :: ![Int]        -- legacy held lids, ascending
  , oiNFinal     :: !Int          -- legacy length finalVis
  , oiCulled     :: !Int          -- legacy culledCount
  , oiCulledNew  :: !Int          -- VISCORE culledCount
  , oiSticky     :: !Int          -- legacy nSticky (delta of its cum ref)
  , oiAbsorbed   :: !Int          -- legacy nAbsorbed (delta of its cum ref)
  , oiVisFP      :: !(Maybe Word64)  -- legacy visFPHs (Nothing when TIERHOLD is off / TTGEN on: not compared)
  , oiEntered    :: !(Maybe [Int])   -- legacy IntSet.difference thisVis lastVis (ascending); Nothing = no diff
  , oiDeparted   :: !(Maybe [Int])
  , oiCountStats :: !Bool         -- legacy K>0 path (the sticky/absorbed counters are defined only there)
  }

data OAcc = OAcc
  { oaFrames, oaMism, oaHeldM, oaCntM, oaFpM, oaEntM, oaDepM, oaVacHeld, oaVacEnt, oaVacDep, oaPrinted :: !Int }

{-# NOINLINE oracleRef #-}
oracleRef :: IORef OAcc
oracleRef = unsafePerformIO (newIORef (OAcc 0 0 0 0 0 0 0 0 0 0 0))

firstDiffs :: [Int] -> [Int] -> ([Int], [Int])
firstDiffs a b =
  let sa = IntSet.fromList a; sb = IntSet.fromList b
  in (take 8 (IntSet.toList (IntSet.difference sa sb)), take 8 (IntSet.toList (IntSet.difference sb sa)))

-- | Compare VISCORE's output with the legacy run of the same frame. Prints the first 20 mismatching frames in
-- full and a summary every 240 oracle frames. Vacuity counters say how many frames had a non-empty held /
-- entered / departed set: an oracle with zero vacuity is INCONCLUSIVE, not a pass.
{-# INLINE oracleCompare #-}
oracleCompare :: VcOut -> OracleIn -> IO ()
oracleCompare o oi = do
  let heldNew  = vcHeld o
      heldM    = heldNew /= oiHeldAsc oi || vcNFinal o /= oiNFinal oi || oiCulled oi /= oiCulledNew oi
      cntM     = oiCountStats oi && (vcNSticky o /= oiSticky oi || vcNAbsorbed o /= oiAbsorbed oi)
      fpM      = maybe False (/= vcVisFP o) (oiVisFP oi)
      entM     = maybe False (/= vcEntered o) (oiEntered oi)
      depM     = maybe False (/= vcDeparted o) (oiDeparted oi)
      anyM     = heldM || cntM || fpM || entM || depM
      b x      = if x then 1 else 0 :: Int
  acc <- readIORef oracleRef
  let acc' = acc { oaFrames = oaFrames acc + 1, oaMism = oaMism acc + b anyM
                 , oaHeldM = oaHeldM acc + b heldM, oaCntM = oaCntM acc + b cntM, oaFpM = oaFpM acc + b fpM
                 , oaEntM = oaEntM acc + b entM, oaDepM = oaDepM acc + b depM
                 , oaVacHeld = oaVacHeld acc + b (not (null (oiHeldAsc oi)))
                 , oaVacEnt = oaVacEnt acc + b (maybe False (not . null) (oiEntered oi))
                 , oaVacDep = oaVacDep acc + b (maybe False (not . null) (oiDeparted oi))
                 , oaPrinted = oaPrinted acc + b (anyM && oaPrinted acc < 20) }
  writeIORef oracleRef acc'
  when (anyM && oaPrinted acc < 20) $ do
    let (hN, hO) = firstDiffs heldNew (oiHeldAsc oi)
        (eN, eO) = maybe ([], []) (firstDiffs (vcEntered o)) (oiEntered oi)
        (dN, dO) = maybe ([], []) (firstDiffs (vcDeparted o)) (oiDeparted oi)
    putStrLn $ "[VISCORE-ORACLE] MISM f=" ++ show (oiFrame oi)
      ++ " held(new/old)=" ++ show (length heldNew) ++ "/" ++ show (length (oiHeldAsc oi))
      ++ " onlyNew=" ++ show hN ++ " onlyOld=" ++ show hO
      ++ " final=" ++ show (vcNFinal o) ++ "/" ++ show (oiNFinal oi)
      ++ " culled=" ++ show (oiCulledNew oi) ++ "/" ++ show (oiCulled oi)
      ++ " sticky=" ++ show (vcNSticky o) ++ "/" ++ show (oiSticky oi)
      ++ " absorbed=" ++ show (vcNAbsorbed o) ++ "/" ++ show (oiAbsorbed oi)
      ++ " fpMism=" ++ show fpM
      ++ " entOnlyNew=" ++ show eN ++ " entOnlyOld=" ++ show eO
      ++ " depOnlyNew=" ++ show dN ++ " depOnlyOld=" ++ show dO
      ++ (if viscoreNegctl /= 0 then " [NEGCTL armed: EXPECTED]" else "")
    hFlush stdout
  when (oaFrames acc' `mod` 240 == 0) $ do
    putStrLn $ "[VISCORE-ORACLE] f=" ++ show (oiFrame oi) ++ " frames=" ++ show (oaFrames acc')
      ++ " mism=" ++ show (oaMism acc') ++ " (held=" ++ show (oaHeldM acc') ++ " counts=" ++ show (oaCntM acc')
      ++ " visFP=" ++ show (oaFpM acc') ++ " entered=" ++ show (oaEntM acc') ++ " departed=" ++ show (oaDepM acc')
      ++ ") vacuity heldFrames=" ++ show (oaVacHeld acc') ++ " enteredFrames=" ++ show (oaVacEnt acc')
      ++ " departedFrames=" ++ show (oaVacDep acc')
      ++ (if viscoreNegctl /= 0 then " [NEGCTL=" ++ show viscoreNegctl ++ ": mism MUST be > 0]" else "")
    hFlush stdout
