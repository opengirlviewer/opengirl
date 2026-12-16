{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | STAMP — CPU arc lane B, rung 2 (2026-09-23). The engine stamps touched / visible meshes directly
-- (@engine/frame_core_stamp.cpp@); the eviction pass's @visSet@ is read from the engine by epoch.
--
-- WHAT IT REPLACES. Every drawn or kept-visible mesh UUID was inserted into two boxed @Set LLUUID@s —
-- @mcTouchedRef@ (the LRU age batch) and @visibleThisFrameRef@ (the eviction visSet) — and the eviction pass
-- rebuilt @visSet = curVis ∪ (last K windows)@ from a FIFO of Sets. Now:
--
--   * W1 fbTouch (the engine's own built-mesh set, read back into Haskell) stamps in the engine
--     ('stampW1' → @fcst_skbuilt_stamp@): no readback, no Set.
--   * W2 kept-touch stamps the engine kept vector ("Viewer.Frame.StampKept").
--   * W3 (the per-draw Haskell writers: draw loop, eye/lash, HUD) still insert into @visibleThisFrameRef@;
--     the eviction pass ships that set to the engine ONCE per pass ('passTopVis').
--   * The pass reads @visSet(P) = {u : epoch[u] >= P-K}@ from the engine; the protect union takes it as
--     flags bit2 ('stampProtBit'), and the Haskell remainder drops it ('visForExtra') — the rung-4 interlock.
--   * Touches drain at 'flushTouches' through @fcst_touch_flush@ with the same frameNum ('flushEngineTouch').
--
-- Identity arguments: design memo @_CPU_ARC_HOTPATH_CPP_DESIGN_2026-09-23.md@ §10.
--
-- PIN CLASSES (CLAUDE.md PIN TAXONOMY): every export is PIN_RENDER (hs-render only). 'passReset' (the window
-- advance) and 'flushEngineTouch' are PIN_SEQ(protect): called exactly at the @visibleThisFrameRef@ reset and
-- inside 'flushTouches'. The C++ kernels are FREE. No Haskell node leaves the render thread.
--
-- FLAGS: @OPENGIRL_STAMP=0@ opts out (the VISCORE tip's path, no fcst call). @OPENGIRL_STAMP_KEPT=0@ keeps the
-- W2 pass legacy (its Set inserts are then shipped as W3, so visSet stays complete). @OPENGIRL_STAMP_ORACLE=1@
-- runs the legacy visSet / touch / warm computations in shadow and compares ([STAMP-ORACLE]).
-- @OPENGIRL_STAMP_NEGCTL=mask@ (bit0 vis drop-min, bit1 W1 skip-first) must make it fire.
module Viewer.Frame.Stamp
  ( -- * Flags
    stampOn, stampOracleOn, stampNegctl, stampKeptOn
  , stampSkipLegacyVis, stampVisInUnion, stampProtBit, visForExtra
  , banner
    -- * Eviction pass hooks
  , passTopVis, passTailVis, passReset, visSetFor
    -- * Touch drain
  , flushEngineTouch
    -- * Writers
  , stampW1
  , keptSetFromList, keptStamp, keptWarm
    -- * Oracle support (shadow = what the legacy writers would have inserted)
  , shadowVisAdd, shadowTouchAdd, shadowBoth
  , pendingMembers, windowMembers, visMembers
  , noteWarmCompare
    -- * Census
  , statsTick
  , famW2
  ) where

import Control.Monad (when, unless)
import Data.IORef
import Data.Word (Word8, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Set as Set
import Foreign.Marshal.Alloc (allocaBytes, mallocBytes, reallocBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Storable (peek)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr, nullPtr)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID(..), uuidBytes, uuidFromBytes)
import Renderer.FFI (engineSkinnedBuiltMeshIds)
import qualified Viewer.Frame.FrustSplit as FS
import qualified Viewer.Frame.ProtectStage as PS
import Viewer.Frame.VisPhase (visPhaseOn)

-- ── flags ──────────────────────────────────────────────────────────────────────

-- VISPHASE (2026-09-28): under the chunk umbrella; OPENGIRL_VISPHASE=0 or OPENGIRL_STAMP=0 = off.
{-# NOINLINE stampOn #-}
stampOn :: Bool
stampOn = visPhaseOn && unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_STAMP")

{-# NOINLINE stampOracleOn #-}
stampOracleOn :: Bool
stampOracleOn = stampOn && unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_STAMP_ORACLE")

-- | NEGCTL mask (gate legs only): bit0 = the engine vis materialisation drops its smallest member;
-- bit1 = W1 skips its first UUID in both stamps.
{-# NOINLINE stampNegctl #-}
stampNegctl :: Word32
stampNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_STAMP_NEGCTL"
  pure $! case v >>= readMaybe of
    Just n | n >= 0 && n <= 3 -> fromIntegral (n :: Int)
    _                         -> 0

-- | W2 on the engine. Needs the engine-owned fp set (FP-RELOCATE) for the warm half.
{-# NOINLINE stampKeptOn #-}
stampKeptOn :: Bool
stampKeptOn = stampOn && FS.fpRelocateOn
  && unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_STAMP_KEPT")

-- | The legacy visSet (FIFO history) is not maintained and must not be forced.
{-# INLINE stampSkipLegacyVis #-}
stampSkipLegacyVis :: Bool
stampSkipLegacyVis = stampOn && not stampOracleOn

-- | The engine protect union carries visSet (bit2); the Haskell remainder must drop it.
{-# INLINE stampVisInUnion #-}
stampVisInUnion :: Bool
stampVisInUnion = stampOn && PS.protRelocateOn

{-# INLINE stampProtBit #-}
stampProtBit :: Word32
stampProtBit = if stampVisInUnion then 4 else 0

-- | The interlock: visSet leaves the Haskell remainder exactly when the engine unions it (bit2).
{-# INLINE visForExtra #-}
visForExtra :: Set.Set LLUUID -> Set.Set LLUUID
visForExtra s = if stampVisInUnion then Set.empty else s

banner :: String
banner
  | not stampOn = "[STAMP] OFF (OPENGIRL_STAMP=0) - Haskell touch/visible sets + FIFO visSet"
  | otherwise = "[STAMP] ON (default; OPENGIRL_STAMP=0 opts out): fbTouch/kept-touch stamp in the engine,"
      ++ " visSet by epoch" ++ (if stampVisInUnion then " (protect bit2)" else " (v1 pick: materialised)")
      ++ (if stampKeptOn then "" else " | kept-touch LEGACY (STAMP_KEPT=0 or FP_RELOCATE=0)")
      ++ (if stampOracleOn then " | ORACLE" else "")
      ++ (if stampNegctl /= 0 then " | NEGCTL=" ++ show stampNegctl ++ " (oracle MUST fire)" else "")

-- ── FFI ────────────────────────────────────────────────────────────────────────

foreign import ccall unsafe "fcst_config"          c_fcst_config          :: Word32 -> IO ()
foreign import ccall unsafe "fcst_stamp"           c_fcst_stamp           :: Ptr Word8 -> Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_vis_advance"     c_fcst_vis_advance     :: IO ()
foreign import ccall unsafe "fcst_vis_members"     c_fcst_vis_members     :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_window_members"  c_fcst_window_members  :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_pending_members" c_fcst_pending_members :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_touch_flush"     c_fcst_touch_flush     :: Word64 -> IO Word32
foreign import ccall unsafe "fcst_kept_set"        c_fcst_kept_set        :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_kept_stamp"      c_fcst_kept_stamp      :: Word32 -> IO Word32
foreign import ccall unsafe "fcst_kept_warm"       c_fcst_kept_warm       :: Word32 -> Ptr Word8 -> Word32 -> Ptr Word32 -> IO Word32
foreign import ccall unsafe "fcst_skbuilt_stamp"   c_fcst_skbuilt_stamp   :: IO Word32
foreign import ccall unsafe "fcst_negctl_set"      c_fcst_negctl_set      :: Word32 -> IO ()
foreign import ccall unsafe "fcst_stats"           c_fcst_stats           :: Ptr Word64 -> Word32 -> IO Word32

flagTouch, flagVis, famW2, famW3 :: Word32
flagTouch = 1
flagVis   = 2
famW2     = 2 * 256
famW3     = 3 * 256

-- ── configuration (K + NEGCTL), once, at the first eviction pass ──────────────

{-# NOINLINE configuredRef #-}
configuredRef :: IORef Bool
configuredRef = unsafePerformIO (newIORef False)

ensureConfigured :: Int -> IO ()
ensureConfigured k = do
  done <- readIORef configuredRef
  unless done $ do
    c_fcst_config (fromIntegral (max 1 k))
    when (stampNegctl /= 0) $ c_fcst_negctl_set stampNegctl
    writeIORef configuredRef True
    putStrLn (banner ++ " | K=" ++ show k)
    hFlush stdout

-- ── marshalling ────────────────────────────────────────────────────────────────

-- | Stamp a list of UUIDs through one reused 16N buffer (no per-element crossing, no concat).
{-# NOINLINE stampBufRef #-}
stampBufRef :: IORef (Ptr Word8, Int)
stampBufRef = unsafePerformIO (newIORef (nullPtr, 0))

withPacked :: [LLUUID] -> (Ptr Word8 -> Word32 -> IO a) -> IO a
withPacked us k = do
  let !n = length us
  (p0, cap0) <- readIORef stampBufRef
  p <- if n <= cap0 && p0 /= nullPtr then pure p0 else do
         let !cap = max 4096 (n * 2)
         q <- if p0 == nullPtr then mallocBytes (cap * 16) else reallocBytes p0 (cap * 16)
         writeIORef stampBufRef (q, cap)
         pure q
  let go !_ [] = pure ()
      go !i (u:rest) = do
        BU.unsafeUseAsCString (uuidBytes u) $ \src -> copyBytes (p `plusPtr` (i * 16)) (castPtr src) 16
        go (i + 1) rest
  go 0 us
  k p (fromIntegral n)

stampUuidList :: Word32 -> [LLUUID] -> IO ()
stampUuidList flags us = unless (null us) $ withPacked us $ \p n -> () <$ c_fcst_stamp p n flags

peekUuids :: (Ptr Word8 -> Word32 -> IO Word32) -> IO (Set.Set LLUUID)
peekUuids reader = do
  n0 <- fromIntegral <$> reader nullPtr 0
  if n0 <= 0 then pure Set.empty else
    allocaBytes (n0 * 16) $ \buf -> do
      n <- min n0 . fromIntegral <$> reader buf (fromIntegral n0)
      xs <- mapM (\i -> LLUUID <$> BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)) [0 .. n - 1]
      pure $! Set.fromDistinctAscList xs

-- | Engine visSet(P), sorted (== Data.Set order). Oracle / capped diagnostics only.
visMembers :: IO (Set.Set LLUUID)
visMembers = peekUuids c_fcst_vis_members

-- | The UUIDs vis-stamped in the current window. Oracle only.
windowMembers :: IO (Set.Set LLUUID)
windowMembers = peekUuids c_fcst_window_members

-- | The pending touch list. Oracle only.
pendingMembers :: IO (Set.Set LLUUID)
pendingMembers = peekUuids c_fcst_pending_members

-- ── oracle shadow (what the legacy writers would have inserted) ───────────────

{-# NOINLINE shadowVisRef #-}
shadowVisRef :: IORef (Set.Set LLUUID)
shadowVisRef = unsafePerformIO (newIORef Set.empty)

{-# NOINLINE shadowTouchRef #-}
shadowTouchRef :: IORef (Set.Set LLUUID)
shadowTouchRef = unsafePerformIO (newIORef Set.empty)

shadowVisAdd, shadowTouchAdd, shadowBoth :: Set.Set LLUUID -> IO ()
shadowVisAdd s = when stampOracleOn $ modifyIORef' shadowVisRef (Set.union s)
shadowTouchAdd s = when stampOracleOn $ modifyIORef' shadowTouchRef (Set.union s)
shadowBoth s = shadowVisAdd s >> shadowTouchAdd s

-- | Oracle counters: vis (per pass), touch (per flush), warm (per warm fire). Each: (compared, mism, non-empty).
{-# NOINLINE oracleRef #-}
oracleRef :: IORef ((Int, Int, Int), (Int, Int, Int), (Int, Int, Int))
oracleRef = unsafePerformIO (newIORef ((0, 0, 0), (0, 0, 0), (0, 0, 0)))

{-# NOINLINE mismPrintsRef #-}
mismPrintsRef :: IORef Int
mismPrintsRef = unsafePerformIO (newIORef 0)

reportMism :: String -> Int -> Set.Set LLUUID -> Set.Set LLUUID -> IO Int
reportMism kind frame new legacy = do
  let onlyNew = Set.difference new legacy
      onlyLeg = Set.difference legacy new
      !d = Set.size onlyNew + Set.size onlyLeg
  when (d /= 0) $ do
    k <- atomicModifyIORef' mismPrintsRef (\n -> (n + 1, n))
    when (k < 40) $ do
      putStrLn $ "[STAMP-ORACLE] MISM kind=" ++ kind ++ " f=" ++ show frame
        ++ " new=" ++ show (Set.size new) ++ " legacy=" ++ show (Set.size legacy)
        ++ " onlyNew=" ++ show (map (take 8 . show) (take 4 (Set.toList onlyNew)))
        ++ " onlyLegacy=" ++ show (map (take 8 . show) (take 4 (Set.toList onlyLeg)))
        ++ (if stampNegctl /= 0 then " (NEGCTL - expected)" else "")
      hFlush stdout
  pure d

-- | Warm-half compare (called by "Viewer.Frame.StampKept" under the oracle).
noteWarmCompare :: Int -> [LLUUID] -> [LLUUID] -> IO ()
noteWarmCompare frame eng legacy = do
  let !mism = if eng == legacy then 0 else 1 :: Int
  when (mism /= 0) $ () <$ reportMism "warm" frame (Set.fromList eng) (Set.fromList legacy)
  modifyIORef' oracleRef $ \(v, t, (c, m, ne)) ->
    (v, t, (c + 1, m + mism, ne + (if null legacy then 0 else 1)))

-- ── eviction pass hooks ────────────────────────────────────────────────────────

-- | Pass top: read the per-frame visible set. On the STAMP arm it now holds only the W3 writers; ship it to the
-- engine at window P (one crossing). Returns the value the legacy algebra would have seen: under the oracle,
-- W3 ∪ the shadow of W1/W2; otherwise W3 (the legacy visSet binding is then never forced).
{-# NOINLINE passTopVis #-}
passTopVis :: Int -> IORef (Set.Set LLUUID) -> IO (Set.Set LLUUID)
passTopVis k ref
  | not stampOn = readIORef ref
  | otherwise = do
      ensureConfigured k
      w3 <- readIORef ref
      unless (Set.null w3) $ stampUuidList (flagVis + famW3) (Set.toAscList w3)
      if stampOracleOn
        then do sh <- atomicModifyIORef' shadowVisRef (\s -> (Set.empty, s))
                pure $! Set.union w3 sh
        else pure w3

-- | Pass tail: the set pushed into the legacy FIFO. The FIFO is only maintained when the legacy value is
-- needed (STAMP off, or the oracle); otherwise an empty set keeps it at zero cost.
{-# NOINLINE passTailVis #-}
passTailVis :: IORef (Set.Set LLUUID) -> Set.Set LLUUID -> IO (Set.Set LLUUID)
passTailVis ref curVis
  | not stampOn   = readIORef ref
  | stampOracleOn = pure curVis
  | otherwise     = pure Set.empty

-- | Pass end: reset the Haskell per-frame set AND close the engine window. PIN_SEQ(protect).
{-# NOINLINE passReset #-}
passReset :: IORef (Set.Set LLUUID) -> IO ()
passReset ref = do
  writeIORef ref Set.empty
  when stampOn c_fcst_vis_advance

-- | The @visSet@ the pass binds. STAMP off: the legacy value. Oracle: the legacy value, compared EPS=0 against the
-- engine's (every pass). Otherwise a lazy engine materialisation, forced only by capped diagnostics.
{-# NOINLINE visSetFor #-}
visSetFor :: Int -> Set.Set LLUUID -> IO (Set.Set LLUUID)
visSetFor frame legacy
  | not stampOn = pure legacy
  | stampOracleOn = do
      eng <- visMembers
      d <- reportMism "vis" frame eng legacy
      modifyIORef' oracleRef $ \((c, m, ne), t, w) ->
        ((c + 1, m + d, ne + (if Set.null legacy then 0 else 1)), t, w)
      pure legacy
  | otherwise = unsafeInterleaveIO visMembers

-- | 'flushTouches' companion: under the oracle, compare what mesh_touch_batch is about to stamp against the legacy
-- batch; then hand the engine's pending list to mesh_touch_batch with the same frameNum. PIN_SEQ(protect).
{-# NOINLINE flushEngineTouch #-}
flushEngineTouch :: Int -> Set.Set LLUUID -> Word64 -> IO ()
flushEngineTouch frame hsTouched frameNum = when stampOn $ do
  when stampOracleOn $ do
    pend <- pendingMembers
    sh <- atomicModifyIORef' shadowTouchRef (\s -> (Set.empty, s))
    let !new    = Set.union hsTouched pend
        !legacy = Set.union hsTouched sh
    d <- reportMism "touch" frame new legacy
    modifyIORef' oracleRef $ \(v, (c, m, ne), w) ->
      (v, (c + 1, m + d, ne + (if Set.null sh then 0 else 1)), w)
  _ <- c_fcst_touch_flush frameNum
  pure ()

-- ── writers ────────────────────────────────────────────────────────────────────

-- | W1 fbTouch: the engine stamps its own built-mesh set (touch + vis). The list is read back only when a
-- diagnostic needs it (the FBTOUCH shadow, or this rung's oracle, which feeds the legacy shadow).
{-# NOINLINE stampW1 #-}
stampW1 :: Bool -> IO [LLUUID]
stampW1 needList = do
  _ <- c_fcst_skbuilt_stamp
  if needList || stampOracleOn
    then do
      builtRaw <- engineSkinnedBuiltMeshIds
      let mids = [ m | bs <- builtRaw, Just m <- [uuidFromBytes bs] ]
      when stampOracleOn $ shadowBoth (Set.fromList mids)
      pure mids
    else pure []

-- | W2: sort + unique the visible list's mesh ids into the engine kept vector. Returns the unique count.
keptSetFromList :: [LLUUID] -> IO Int
keptSetFromList us = fromIntegral <$> withPacked us c_fcst_kept_set

-- | W2 touch half: stamp the kept vector (touch + vis).
keptStamp :: IO ()
keptStamp = () <$ c_fcst_kept_stamp (flagTouch + flagVis + famW2)

-- | W2 warm half: (WARM subset ascending, |cand|). The engine already pending-touched the WARM subset.
{-# NOINLINE warmBufRef #-}
warmBufRef :: IORef (Ptr Word8, Int)
warmBufRef = unsafePerformIO (newIORef (nullPtr, 0))

keptWarm :: Bool -> IO ([LLUUID], Int)
keptWarm skipLane = go
  where
    go = do
      (p0, cap0) <- readIORef warmBufRef
      (p, cap) <- if p0 /= nullPtr then pure (p0, cap0) else do
                    q <- mallocBytes (4096 * 16)
                    writeIORef warmBufRef (q, 4096)
                    pure (q, 4096)
      allocaArray 1 $ \pc -> do
        nw <- fromIntegral <$> c_fcst_kept_warm (if skipLane then 1 else 0) p (fromIntegral cap) pc
        nc <- peek pc
        if nw > cap
          then do q <- reallocBytes p (nw * 2 * 16)
                  writeIORef warmBufRef (q, nw * 2)
                  go
          else do
            xs <- mapM (\i -> LLUUID <$> BS.packCStringLen (castPtr (p `plusPtr` (i * 16)), 16)) [0 .. nw - 1]
            pure (xs, fromIntegral nc)

-- ── census ─────────────────────────────────────────────────────────────────────

{-# NOINLINE lastStatsRef #-}
lastStatsRef :: IORef [Word64]
lastStatsRef = unsafePerformIO (newIORef [])

-- | [STAMP] every 600 frames (cumulative engine counters + per-window deltas of the time counter) and
-- [STAMP-ORACLE] every 240 frames when the oracle is armed.
{-# NOINLINE statsTick #-}
statsTick :: Int -> IO ()
statsTick frame = when stampOn $ do
  when (stampOracleOn && frame `mod` 240 == 0) $ do
    ((vc, vm, vne), (tc, tm, tne), (wc, wm, wne)) <- readIORef oracleRef
    putStrLn $ "[STAMP-ORACLE] f=" ++ show frame
      ++ " visCmp=" ++ show vc ++ " visMism=" ++ show vm ++ " visNonEmpty=" ++ show vne
      ++ " touchCmp=" ++ show tc ++ " touchMism=" ++ show tm ++ " touchNonEmpty=" ++ show tne
      ++ " warmCmp=" ++ show wc ++ " warmMism=" ++ show wm ++ " warmNonEmpty=" ++ show wne
      ++ " negctl=" ++ show stampNegctl
    hFlush stdout
  when (frame `mod` 600 == 0) $ do
    s <- allocaArray 22 $ \p -> do
      n <- fromIntegral <$> c_fcst_stats p 22
      peekArray n p
    prev <- readIORef lastStatsRef
    writeIORef lastStatsRef s
    let at i = if i < length s then s !! i else 0
        dNs = if length prev == length s && not (null prev) then at 19 - (prev !! 19) else at 19
        dCalls = if length prev == length s && not (null prev)
                   then (at 0 - prev !! 0) + (at 8 - prev !! 8) + (at 9 - prev !! 9) + (at 11 - prev !! 11)
                   else 0
    putStrLn $ "[STAMP] f=" ++ show frame
      ++ " calls=" ++ show (at 0) ++ " uuids=" ++ show (at 1)
      ++ " w1=" ++ show (at 2) ++ " w2=" ++ show (at 3) ++ " w3=" ++ show (at 4) ++ " warm=" ++ show (at 5)
      ++ " newVis=" ++ show (at 6) ++ " newPend=" ++ show (at 7)
      ++ " adv=" ++ show (at 8) ++ " flushes=" ++ show (at 9) ++ " flushed=" ++ show (at 10)
      ++ " mats=" ++ show (at 11) ++ " visN=" ++ show (at 20)
      ++ " live=" ++ show (at 12) ++ " cap=" ++ show (at 13) ++ " rehash=" ++ show (at 14)
      ++ " keptSets=" ++ show (at 15) ++ " keptU=" ++ show (at 16)
      ++ " P=" ++ show (at 17) ++ " grows=" ++ show (at 18) ++ " refusals=" ++ show (at 21)
      ++ " msWin=" ++ show (fromIntegral dNs / 1.0e6 :: Double)
      ++ " opsWin=" ++ show dCalls
    hFlush stdout
