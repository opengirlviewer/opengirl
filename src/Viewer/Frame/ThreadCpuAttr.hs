{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | [RTSATTR] per-phase thread-CPU attribution for the hs-render thread
-- (branch rtsattrib-2026-08-05, diagnostic instrument).
--
-- WHY: the L0 thread ledger inverted the CPU map — settled process CPU is
-- ~38% hs-render + ~48% anonymous (GHC RTS capability workers), engine pools
-- ~1%. Wall-clock phase tiling (PerfTrace) cannot say which phases BURN CPU
-- versus block; this instrument samples QueryThreadCycleTime at the same
-- phase boundaries the wall tiling already uses, so each phase gets a
-- directly-measured share of the render thread's retired cycles.
--
-- Scale: cycles are converted to CPU-ms using GetThreadTimes over the report
-- window (absolute, quantum-granular but ~0.2% error over ~600 frames).
-- Process CPU from GetProcessTimes gives thread-vs-process share; GHC.Stats
-- gives the window's MUT/GC CPU split (RTS is built with -T).
--
-- Confounder, stated: the threaded RTS performs (parallel) GC work on the
-- capability OS threads themselves, so a GC striking mid-phase charges that
-- phase with GC cycles on this thread. The per-window gc_cpu_ns delta printed
-- in the summary bounds that contamination; it is not subtracted per-phase.
--
-- Cost: 16 marks/frame, each one unsafe QueryThreadCycleTime call plus a
-- couple of pointer ops (~5 us/frame total). Render-thread only — module
-- globals are single-threaded scratch, same discipline as DrawLoopBody's.
module Viewer.Frame.ThreadCpuAttr
  ( attrMark
  , attrFrameEnd
  , attrPhaseSnapshot
  , attrPhaseNames
  , phPump, phScene, phSnap, phCollect, phOracleReq, phSetupAnim
  , phPalette, phDrawLoop, phGpuWait, phFeedSubmit, phHudPasses
  , phPanelsBuild, phImguiSubmit, phUiTail, phEndFrame, phGcTail
  ) where

import Control.Monad (when, forM_)
import Data.IORef
import Data.Word (Word64)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, peekElemOff, pokeElemOff)
import GHC.Stats (getRTSStats, RTSStats(..), getRTSStatsEnabled)
import GHC.Conc (getAllocationCounter)
import Data.Int (Int64)
import Numeric (showFFloat)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

-- ── Win32 FFI (same plain-ccall style as Viewer.Win32) ──────────────────────

foreign import ccall unsafe "GetCurrentThread"
  c_GetCurrentThread :: IO (Ptr ())

foreign import ccall unsafe "GetCurrentProcess"
  c_GetCurrentProcess :: IO (Ptr ())

foreign import ccall unsafe "QueryThreadCycleTime"
  c_QueryThreadCycleTime :: Ptr () -> Ptr Word64 -> IO CInt

-- FILETIME out-params: 8-byte little-endian 100ns counts; Word64 slots are
-- layout-compatible and over-aligned, so peeking them as Word64 is exact.
foreign import ccall unsafe "GetThreadTimes"
  c_GetThreadTimes :: Ptr () -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO CInt

foreign import ccall unsafe "GetProcessTimes"
  c_GetProcessTimes :: Ptr () -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO CInt

foreign import ccall unsafe "QueryPerformanceCounter"
  c_QPC :: Ptr Word64 -> IO CInt

foreign import ccall unsafe "QueryPerformanceFrequency"
  c_QPF :: Ptr Word64 -> IO CInt

-- ── Phase indices (frame order; each bucket = cycles since the previous mark)

phPump, phScene, phSnap, phCollect, phOracleReq, phSetupAnim :: Int
phPalette, phDrawLoop, phGpuWait, phFeedSubmit, phHudPasses   :: Int
phPanelsBuild, phImguiSubmit, phUiTail, phEndFrame, phGcTail  :: Int
phPump        = 0   -- prev frame's final mark -> t0 (pump, input, cam, CSV trace write)
phScene       = 1   -- t0 -> tScene       (scene resolve, vis, pick, LRU stamp)
phSnap        = 2   -- tScene -> tSnap2   (mesh + gltf snapshot marshal)
phCollect     = 3   -- tSnap2 -> tCollect (AssetCollect fold)
phOracleReq   = 4   -- tCollect -> tReq   (drift-oracle advance + tex/baked requests)
phSetupAnim   = 5   -- tReq -> tAnimDone  (sculpt snap, draw setup, anim tick)
phPalette     = 6   -- tAnimDone -> tPreLoop (palette prep/gate/solve CPU side)
phDrawLoop    = 7   -- tPreLoop -> t1     (xform pokes, draw-list build/fold, dispatch, kept)
phGpuWait     = 8   -- t1 -> t2           (gpuPhase; CPU here = spin, not wait)
phFeedSubmit  = 9   -- t2 -> tMainSubmit  (feed build + main scene submit FFI)
phHudPasses   = 10  -- tMainSubmit -> tPanelsStart (HUD render pass + oracle dump)
phPanelsBuild = 11  -- tPanelsStart -> tPanelsDone (GUI [UICmd] build)
phImguiSubmit = 12  -- tPanelsDone -> tSubmitDone  (submitUI FFI -> ImGui)
phUiTail      = 13  -- tSubmitDone -> tHudDone     (UI event dispatch + tails)
phEndFrame    = 14  -- tHudDone -> tEndFrame       (rendererEndFrame: acquire/present)
phGcTail      = 15  -- tEndFrame -> t3             (forced-GC check/fire)

nPhases :: Int
nPhases = 16

phaseNames :: [String]
phaseNames =
  [ "pump", "scene", "snap", "collect", "oracleReq", "setupAnim"
  , "palette", "drawLoop", "gpuWait", "feedSubmit", "hudPasses"
  , "panels", "imgui", "uiTail", "endFrame", "gcTail" ]

reportEvery :: Int
reportEvery = 600

-- ── Render-thread-only global scratch ───────────────────────────────────────

{-# NOINLINE g_scratch #-}
g_scratch :: Ptr Word64          -- 8 Word64 slots: [0]=cycle out, [1..4]=times out
g_scratch = unsafePerformIO $ do
  p <- mallocBytes (8 * 8)
  fillBytes (castPtr p) 0 (8 * 8)
  pure p

{-# NOINLINE g_buckets #-}
-- nPhases CUMULATIVE cycle accumulators + [nPhases]=lastCycles cursor.
--
-- 2026-08-05 ([BMAP]): these used to be zeroed at every [RTSATTR] window boundary,
-- which made them unreadable by any second consumer — whoever polled last would see
-- a window someone else had already reset. They are now monotone for the life of the
-- process; each consumer keeps its OWN base and subtracts (g_rtsBase below is
-- [RTSATTR]'s). Cycle counters are 64-bit and the reader takes differences, so the
-- only failure mode a cumulative counter adds is a ~hundreds-of-years wraparound.
g_buckets :: Ptr Word64
g_buckets = unsafePerformIO $ do
  p <- mallocBytes ((nPhases + 1) * 8)
  fillBytes (castPtr p) 0 ((nPhases + 1) * 8)
  pure p

{-# NOINLINE g_rtsBase #-}
-- [RTSATTR]'s window base: the value of g_buckets at the last report. Its per-window
-- delta is exactly what the old reset-to-zero produced, so the printed line is
-- unchanged (bit-for-bit, same arithmetic on the same numbers).
g_rtsBase :: Ptr Word64
g_rtsBase = unsafePerformIO $ do
  p <- mallocBytes (nPhases * 8)
  fillBytes (castPtr p) 0 (nPhases * 8)
  pure p

{-# NOINLINE g_allocBuckets #-}
-- [RTSATTR-ALLOC] 2026-09-23 (hot-path arc, lane B): per-phase GHC-heap BYTES
-- allocated by THIS Haskell thread (hs-render), from 'getAllocationCounter'
-- (the thread's own counter, which counts DOWN as it allocates; no RTS flag
-- needed, a primop read, no syscall). Same cursor discipline as g_buckets:
-- [0..nPhases-1] = bytes charged to each phase in the current [RTSATTR]
-- window (reset at each report), [nPhases] = the counter at the last mark.
-- Nothing in this codebase calls setAllocationCounter on hs-render; a delta
-- <= 0 (counter reset) is dropped, never charged.
g_allocBuckets :: Ptr Int64
g_allocBuckets = unsafePerformIO $ do
  p <- mallocBytes ((nPhases + 1) * 8)
  fillBytes (castPtr p) 0 ((nPhases + 1) * 8)
  pure p

{-# NOINLINE g_allocPrimed #-}
g_allocPrimed :: IORef Bool
g_allocPrimed = unsafePerformIO (newIORef False)

-- | Cumulative retired cycles per phase, in 'attrPhaseNames' order. Consumers keep
-- their own base and subtract; see the note on 'g_buckets'. Render-thread only.
attrPhaseSnapshot :: IO [Word64]
attrPhaseSnapshot = mapM (peekElemOff g_buckets) [0 .. nPhases - 1]

-- | Phase labels, index-aligned with 'attrPhaseSnapshot'.
attrPhaseNames :: [String]
attrPhaseNames = phaseNames

-- (frames in window, window-start thread user+kern 100ns, proc user+kern 100ns,
--  qpc, mut_cpu_ns, gc_cpu_ns, gc_elapsed_ns, gcs, major_gcs) — 0 qpc = unprimed.
{-# NOINLINE g_winRef #-}
g_winRef :: IORef (Int, Word64, Word64, Word64, Word64, Word64, Word64, Word64, Word64)
g_winRef = unsafePerformIO (newIORef (0, 0, 0, 0, 0, 0, 0, 0, 0))

{-# NOINLINE g_qpcFreq #-}
g_qpcFreq :: Word64
g_qpcFreq = unsafePerformIO $ do
  _ <- c_QPF g_scratch
  v <- peek g_scratch
  pure (if v == 0 then 1 else v)

-- | Close the current phase: charge cycles since the previous mark to bucket i.
-- First call ever just primes the cursor (last==0 sentinel).
{-# INLINE attrMark #-}
attrMark :: Int -> IO ()
attrMark !i = do
  th <- c_GetCurrentThread
  ok <- c_QueryThreadCycleTime th g_scratch
  when (ok /= 0) $ do
    now  <- peek g_scratch
    lst  <- peekElemOff g_buckets nPhases
    pokeElemOff g_buckets nPhases now
    when (lst /= 0 && now > lst) $ do
      old <- peekElemOff g_buckets i
      pokeElemOff g_buckets i (old + (now - lst))
  -- [RTSATTR-ALLOC]: bytes this thread allocated since the previous mark.
  !ac   <- getAllocationCounter
  !prim <- readIORef g_allocPrimed
  !alst <- peekElemOff g_allocBuckets nPhases
  pokeElemOff g_allocBuckets nPhases ac
  if not prim
    then writeIORef g_allocPrimed True
    else when (alst > ac) $ do
      aold <- peekElemOff g_allocBuckets i
      pokeElemOff g_allocBuckets i (aold + (alst - ac))

-- | Per-frame close: bump the window frame count; every 'reportEvery' frames
-- print the [RTSATTR] block and reset. Call ONCE per frame, immediately after
-- the frame's final 'attrMark'.
{-# INLINE attrFrameEnd #-}
attrFrameEnd :: Int -> IO ()
attrFrameEnd !frameCount = do
  (n, tu0, tk0, pu0, pk0 , q0, mut0, gc0, gcE0) <- readIORef g_winRef
  -- window-boundary samples
  let sampleAll = do
        th <- c_GetCurrentThread
        pr <- c_GetCurrentProcess
        _ <- c_GetThreadTimes th g_scratch (advance 1) (advance 2) (advance 3)
        tk <- peekElemOff g_scratch 2      -- kernel 100ns
        tu <- peekElemOff g_scratch 3      -- user 100ns
        _ <- c_GetProcessTimes pr g_scratch (advance 1) (advance 2) (advance 3)
        pk <- peekElemOff g_scratch 2
        pu <- peekElemOff g_scratch 3
        _ <- c_QPC g_scratch
        q  <- peek g_scratch
        statsOn <- getRTSStatsEnabled
        (mutNs, gcNs, gcElapNs) <- if statsOn
          then do s <- getRTSStats
                  pure ( fromIntegral (mutator_cpu_ns s)
                       , fromIntegral (gc_cpu_ns s)
                       , fromIntegral (gc_elapsed_ns s) )
          else pure (0, 0, 0)
        pure (tu, tk, pu, pk, q, mutNs, gcNs, gcElapNs)
  if q0 == 0
    then do  -- unprimed: first frame establishes the window baseline
      (tu, tk, pu, pk, q, mutNs, gcNs, gcE) <- sampleAll
      writeIORef g_winRef (0, tu, tk, pu, pk, q, mutNs, gcNs, gcE)
      forM_ [0 .. nPhases - 1] $ \i -> peekElemOff g_buckets i >>= pokeElemOff g_rtsBase i
      forM_ [0 .. nPhases - 1] $ \i -> pokeElemOff g_allocBuckets i 0
    else if n + 1 < reportEvery
      then writeIORef g_winRef (n + 1, tu0, tk0, pu0, pk0, q0, mut0, gc0, gcE0)
      else do
        (tu, tk, pu, pk, q, mutNs, gcNs, gcE) <- sampleAll
        -- Window delta against [RTSATTR]'s own base (buckets are cumulative now).
        cycs <- mapM (\i -> do c <- peekElemOff g_buckets i
                               b <- peekElemOff g_rtsBase i
                               pure (if c >= b then c - b else 0))
                     [0 .. nPhases - 1]
        let frames    = n + 1
            totCyc    = max 1 (sum cycs)
            ms100 a b = fromIntegral (a - b) * 1e-4 :: Double
            thrCpuMs  = ms100 tu tu0 + ms100 tk tk0
            procCpuMs = ms100 pu pu0 + ms100 pk pk0
            wallMs    = fromIntegral (q - q0) * 1000.0 / fromIntegral g_qpcFreq :: Double
            nsMs a b  = fromIntegral (a - b) * 1e-6 :: Double
            f1 v      = showFFloat (Just 1) v ""
            f2 v      = showFFloat (Just 2) v ""
            f3 v      = showFFloat (Just 3) v ""
            perFrame c = thrCpuMs * (fromIntegral c / fromIntegral totCyc)
                           / fromIntegral frames
            pct c      = 100.0 * fromIntegral c / fromIntegral totCyc :: Double
            cell (nm, c) = nm ++ "=" ++ f3 (perFrame c) ++ "/" ++ f1 (pct c) ++ "%"
        putStrLn $ "[RTSATTR] f=" ++ show frameCount ++ " win=" ++ show frames
          ++ " wallMs=" ++ f1 wallMs
          ++ " thrCpuMs=" ++ f1 thrCpuMs
          ++ " (user=" ++ f1 (ms100 tu tu0) ++ " kern=" ++ f1 (ms100 tk tk0) ++ ")"
          ++ " procCpuMs=" ++ f1 procCpuMs
          ++ " thr/proc=" ++ f1 (100.0 * thrCpuMs / max 1e-9 procCpuMs) ++ "%"
          ++ " thrCpu/frame=" ++ f3 (thrCpuMs / fromIntegral frames)
        putStrLn $ "[RTSATTR] phases(ms/frame / % of thread cycles): "
          ++ unwords (map cell (zip phaseNames cycs))
        putStrLn $ "[RTSATTR] rts: mutCpuMs=" ++ f1 (nsMs mutNs mut0)
          ++ " gcCpuMs=" ++ f1 (nsMs gcNs gc0)
          ++ " gcElapMs=" ++ f1 (nsMs gcE gcE0)
          ++ " gcCpu/procCpu=" ++ f1 (100.0 * nsMs gcNs gc0 / max 1e-9 procCpuMs) ++ "%"
          ++ " (mut+gc)/procCpu=" ++ f2 (100.0 * (nsMs mutNs mut0 + nsMs gcNs gc0)
                                          / max 1e-9 procCpuMs) ++ "%"
        -- [RTSATTR-ALLOC] per-phase hs-render GHC-heap allocation, MB/frame.
        abs' <- mapM (peekElemOff g_allocBuckets) [0 .. nPhases - 1]
        let mbpf b = fromIntegral b / (1024 * 1024) / fromIntegral frames :: Double
            acell (nm, b) = nm ++ "=" ++ f2 (mbpf b)
        putStrLn $ "[RTSATTR] alloc(hs-render MB/frame): total=" ++ f2 (mbpf (sum abs'))
          ++ " " ++ unwords (map acell (zip phaseNames abs'))
        forM_ [0 .. nPhases - 1] $ \i -> pokeElemOff g_allocBuckets i 0
        hFlush stdout
        forM_ [0 .. nPhases - 1] $ \i -> peekElemOff g_buckets i >>= pokeElemOff g_rtsBase i
        writeIORef g_winRef (0, tu, tk, pu, pk, q, mutNs, gcNs, gcE)
  where
    advance :: Int -> Ptr Word64
    advance k = castPtr (g_scratch `plusPtr` (k * 8))
