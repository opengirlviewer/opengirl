{-# LANGUAGE BangPatterns #-}
-- | [SEMAX] — the Amdahl stopping-number print (2026-08-18).
--
-- WHY. CLAUDE.md's PIN TAXONOMY rule 1 states "SE_max = totalNodeMs / pinnedMs is
-- printed on every leg." Until this module, NO code emitted it and no leg artifact
-- contained it — the same "documented-as-enforced-when-it-isn't" defect the
-- token-discipline hook was (CLAUDE.md's own anti-pattern rule). This module makes the
-- claim TRUE.
--
-- INSTRUMENT ONLY. It moves no node, re-classes no pin, and forces no new thunk: every
-- input is a Double the [BMAP] window or the perf-CSV path ALREADY computed for other
-- reasons. It only sums those quantities, classified by PIN class, once per [BMAP]
-- ledger window. This print is the artifact a future re-class would be justified
-- against (PIN TAXONOMY rule 3). See _SEMAX_PREREG_2026-08-18.md.
--
-- THE DECOMPOSITION (from _RENDERTHREAD_CAMPAIGN_2026-08-12.md §4.2 and
-- _JOBSYSTEM_ANALYSIS_2026-08-18.md §2.2/§5.1; BoxName-settled masses in ()):
--
--   totalNodeMs = whole-process CPU / frame        -- [BMAP] procMs/frame; the
--                 (61.76 D_settled basis)             busyCores numerator
--   pinnedMs    = PIN_RENDER + PIN_ENGINE + PIN_SOLE_FORCER(resolve)   (~16)
--     PIN_RENDER = lodPresMs + imguiMs + declared  -- applyReadyLODSwaps slot splice
--                  instrument additions              + ImGui + explicitly timed
--                  (1.412 + 0.196 = 1.6 floor)        + ImGui; §4.2's genuinely-
--                                                      irreducible set, accumulated
--                                                      per-frame off the perf path
--     PIN_ENGINE = engine-frame thread CPU (8.02)  -- [BMAP] "engine-frame" ledger row
--     resolve    = SDB worker "resolve" stage wall -- [BMAP] workerStage 1; §4.2's ~6,
--                  (~6, UNMEASURED until now)          its FIRST measurement. WALL, not
--                                                      CPU: the worker blocks on a
--                                                      synchronous resolve FFI, so this
--                                                      is an UPPER BOUND on resolve CPU.
--   SE_max      = totalNodeMs / pinnedMs           -- Amdahl max parallel speedup
--   SE          = busyCores                        -- achieved ([BMAP])
--
-- THE FREE SUB-MEASUREMENT (§5.1's decision-useful half): hs-render thread CPU minus
-- PIN_RENDER is the un-extracted FREE-class mass RESIDING on hs-render — the mass a
-- future rung could DELETE or EXTRACT — as distinct from the small genuinely-pinned
-- part. It answers "is the serial wall pinned, or merely un-extracted?"
--
-- Default ON (project rule); opt-OUT with @OPENGIRL_SEMAX=0@. Render-thread only: both
-- callers (the perf path's per-frame accumulate and [BMAP]'s window close) run on
-- hs-render, so the plain-IORef accumulators need no atomics (the BottleneckMap /
-- ThreadCpuAttr convention). It is its own module per the MeshEviction/-O2
-- simplifier-cliff rule, but carries only POD Doubles, nothing that could trip it.
--
-- DECLARATION GAP (lane-HPSCENE 2026-12-08). Three render-thread nodes declare their own pin class in
-- their comments but were counted FREE here: N1 the avatar skin-state feed (fbFeed, PIN_SEQ feed ->
-- splice -> add-to-graph), N3 the skinned body splice (fbBuild, PIN_RENDER at the g_skPending handoff +
-- PIN_SEQ member) and N5 skinned add-to-graph (fbAddGraph, "M49b PIN_RENDER / PIN_SEQ"). 'semaxAccumDeclared'
-- adds their per-frame mass and the line prints BOTH numbers: SE_max_undecl (the formula above, unchanged,
-- still the CSV triple) and SE_max_decl (pinned + N1 + N3 + N5). Appended at the END of the line, so a
-- reader of the old fields is unaffected.
module Viewer.Frame.SeMax
  ( semaxAccumPinRender   -- per-frame: add the complete declared PIN_RENDER mass
  , semaxAccumDeclared    -- per-frame: add the self-declared N1 + N3 + N5 mass (the declaration gap)
  , semaxOnWindow         -- [BMAP] window close: compute + print [SEMAX] + store CSV
  , semaxCsvTriple        -- read (seMaxRatio, pinnedMs, seAchieved) for the CSV columns
  ) where

import Data.IORef
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

-- | Window accumulator of PIN_RENDER, summed per traced frame and
-- drained at each [BMAP] window. Render-thread only.
{-# NOINLINE g_prSum #-}
g_prSum :: IORef Double
g_prSum = unsafePerformIO (newIORef 0)

{-# NOINLINE g_prN #-}
g_prN :: IORef Int
g_prN = unsafePerformIO (newIORef 0)

-- | Window accumulator of the self-declared N1 + N3 + N5 mass (the declaration gap), summed per
-- traced frame and drained at each [BMAP] window. Render-thread only.
{-# NOINLINE g_declSum #-}
g_declSum :: IORef Double
g_declSum = unsafePerformIO (newIORef 0)

{-# NOINLINE g_declN #-}
g_declN :: IORef Int
g_declN = unsafePerformIO (newIORef 0)

-- | Last window's @(seMaxRatio, pinnedMs, seAchieved)@ for the sample-and-hold CSV
-- columns. All zero until the first window closes.
{-# NOINLINE g_csv #-}
g_csv :: IORef (Double, Double, Double)
g_csv = unsafePerformIO (newIORef (0, 0, 0))

{-# NOINLINE g_enabled #-}
g_enabled :: Bool
g_enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SEMAX"
  pure (v /= Just "0")             -- default ON, opt-OUT only

-- | Per-frame, on the perf-CSV path (render thread): add this frame's PIN_RENDER mass
-- (lodPresMs + imguiMs). Both terms are already forced for the CSV row, so this adds
-- no thunk force — only a strict add and a counter bump.
semaxAccumPinRender :: Double -> IO ()
semaxAccumPinRender !ms
  | not g_enabled = pure ()
  | otherwise = do
      modifyIORef' g_prSum (+ ms)
      modifyIORef' g_prN (+ 1)

-- | Per-frame, on the same perf-CSV path: add this frame's fbFeed + fbBuild + fbAddGraph ms
-- (already computed for the CSV row; 0 on a frame with no skinned build).
semaxAccumDeclared :: Double -> IO ()
semaxAccumDeclared !ms
  | not g_enabled = pure ()
  | otherwise = do
      modifyIORef' g_declSum (+ max 0 ms)
      modifyIORef' g_declN (+ 1)

-- | Read the last window's CSV triple @(seMaxRatio, pinnedMs, seAchieved)@.
semaxCsvTriple :: IO (Double, Double, Double)
semaxCsvTriple = readIORef g_csv

-- | Called once per [BMAP] ledger window on the render thread. All *Total args are
-- window TOTALS in ms (the same quantities [BMAP] already tiled); busyCores is the
-- window mean. Computes per-frame pinned/total, prints the [SEMAX] line, stores the
-- CSV triple, and drains the PIN_RENDER accumulator.
semaxOnWindow
  :: Int      -- ^ window seq no
  -> Int      -- ^ winFrames
  -> Double   -- ^ procMsTotal       whole-process CPU-ms over the window (totalNode basis)
  -> Double   -- ^ busyCores         achieved SE (window mean)
  -> Double   -- ^ hsMsTotal         hs-render thread CPU-ms over the window
  -> Double   -- ^ engineMsTotal     engine-frame thread CPU-ms over the window (PIN_ENGINE)
  -> Double   -- ^ resolveMsTotal    SDB "resolve" worker-stage wall-ms over the window
  -> Double   -- ^ imguiPhaseMsTotal hs:imgui phase ms over the window (PIN_RENDER fallback)
  -> IO ()
semaxOnWindow seqNo winFrames procMsTotal busyCores hsMsTotal engineMsTotal resolveMsTotal imguiPhaseMsTotal
  | not g_enabled = pure ()
  | otherwise = do
      prSum <- readIORef g_prSum
      prN   <- readIORef g_prN
      writeIORef g_prSum 0
      writeIORef g_prN 0
      declSum <- readIORef g_declSum
      declN   <- readIORef g_declN
      writeIORef g_declSum 0
      writeIORef g_declN 0
      let frames     = fromIntegral (max 1 winFrames) :: Double
          totalNodeF = procMsTotal    / frames
          engineF    = engineMsTotal  / frames
          resolveF   = resolveMsTotal / frames
          hsF        = hsMsTotal      / frames
          -- PIN_RENDER: prefer the complete per-frame declared accumulator
          -- (standing lodPres+imgui plus timed instrument additions; perf log
          -- ON); fall back to [BMAP]'s imgui phase when the perf log is OFF.
          (pinRenderF, prSrc)
            | prN > 0   = (prSum / fromIntegral prN, "declared")
            | otherwise = (imguiPhaseMsTotal / frames, "imgui-floor")
          pinnedF    = pinRenderF + engineF + resolveF
          seMax      = if pinnedF > 1e-9 then totalNodeF / pinnedF else 0
          gap        = if busyCores > 1e-9 then seMax / busyCores else 0
          hsFreeF    = max 0 (hsF - pinRenderF)
          pctPin     = if hsF > 1e-9 then 100 * pinRenderF / hsF else 0
          pctFree    = if hsF > 1e-9 then 100 * hsFreeF   / hsF else 0
          -- declaration gap: N1 + N3 + N5 per traced frame (0 when the perf log is OFF)
          declF      = if declN > 0 then declSum / fromIntegral declN else 0
          pinnedDecl = pinnedF + declF
          seMaxDecl  = if pinnedDecl > 1e-9 then totalNodeF / pinnedDecl else 0
          hsFreeDecl = max 0 (hsF - pinRenderF - declF)
          f1 v = showFFloat (Just 1) v ""
          f2 v = showFFloat (Just 2) v ""
      writeIORef g_csv (seMax, pinnedF, busyCores)
      putStrLn $ "[SEMAX] f=" ++ show seqNo ++ "w win=" ++ show winFrames ++ "f"
        ++ " totalNode=" ++ f2 totalNodeF ++ "ms/f pinned=" ++ f2 pinnedF ++ "ms/f"
        ++ " (RENDER " ++ f2 pinRenderF ++ "[" ++ prSrc ++ "]"
        ++ " + ENGINE " ++ f2 engineF ++ " + resolve[wall] " ++ f2 resolveF ++ ")"
        ++ " SE_max=" ++ f2 seMax ++ " SE=" ++ f2 busyCores ++ " gap=" ++ f2 gap ++ "x"
        ++ " | hs-render " ++ f2 hsF ++ "ms = pinned " ++ f2 pinRenderF
        ++ "(" ++ f1 pctPin ++ "%) + FREE " ++ f2 hsFreeF ++ "(" ++ f1 pctFree
        ++ "%, extract/delete target)"
        ++ " | DECL N1+N3+N5=" ++ f2 declF ++ "ms/f pinnedDecl=" ++ f2 pinnedDecl ++ "ms/f"
        ++ " SE_max_decl=" ++ f2 seMaxDecl ++ " SE_max_undecl=" ++ f2 seMax
        ++ " hsFreeDecl=" ++ f2 hsFreeDecl ++ "ms"
      hFlush stdout
