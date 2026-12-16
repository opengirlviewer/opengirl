{-# LANGUAGE BangPatterns #-}
-- | Network-replay tooling — per-frame driver glue (Phase 2a).
--
-- Thin module on top of 'Viewer.NetworkReplay' that the main render
-- loop calls once per frame in replay mode. Encapsulates:
--
--   * Per-frame stream advancement (push UDP/EQG records into queues
--     up to the next FRAME_MARKER for the target frame number).
--   * Force-time-of-day application (one-shot sky-preset write at
--     replay start, addressing Hard Problem #2e).
--   * Replay-done detection (wall duration, frame safety ceiling, or end-of-stream).
--
-- HC#1 deliverable: this module compiles. HC#2 wires the per-frame
-- tick into OpenGirl.hs's frame-counter increment site.
module Viewer.ReplayDriver
  ( -- * Per-frame tick
    tickReplayFrame
    -- * replay-pacing-v2 — off-render-thread stream pump (yeuph 2026-07-01)
  , runReplayPumpLoop
  , setReplayStreamMode
    -- * Initialisation hook for OpenGirl.hs
  , applyReplayForceTimeOfDay
    -- * End-of-replay detection
  , replayShouldExit
    -- * HC#3.2 telemetry trajectory
  , emitTelemetryFrame
  ) where

import Control.Concurrent (threadDelay)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import qualified Viewer.NetworkReplay as NR

-- replay-pacing-v1 (2026-07-01, yeuph verify round): playback speed knob.
-- OPENGIRL_REPLAY_SPEED: positive Double multiplier over the RECORDED
-- wall-clock timeline (1.0 = true real time, 4 = 4x fast-forward);
-- "max" = as fast as the per-tick advance cap allows. Default 1.0.
{-# NOINLINE replaySpeed #-}
replaySpeed :: Double
replaySpeed = unsafePerformIO $ do
  me <- lookupEnv "OPENGIRL_REPLAY_SPEED"
  pure $ case me of
    Just "max" -> 1.0e6
    Just s | [(v, _)] <- reads s, v > 0 -> v
    _ -> 1.0

-- replay-pacing-v1 schedule state: (lastTickMonoNs, deadlineOffsetNs, lastTarget).
-- deadlineOffsetNs is the CAPTURE-timeline offset (ns since the first frame
-- marker) playback has earned so far. Render-thread only (tickReplayFrame's
-- single call site) — plain IORef.
{-# NOINLINE pacingRef #-}
pacingRef :: IORef (Maybe (Word64, Word64, Word32))
pacingRef = unsafePerformIO (newIORef Nothing)

-- | Drive one replay frame — wall-clock-scheduled (replay-pacing-v1).
--
-- PRE-PACING BUG (yeuph, 2026-07-01 verify round): the target was the
-- VIEWER's frame counter, i.e. exactly one captured frame per rendered
-- frame — so playback wall speed equaled the render fps, and replay
-- renders SLOWER than live (message processing runs inline on the render
-- thread under HC#3.3). A 10-min capture played back in 20+ min.
--
-- NOW: each tick accrues real elapsed time (× OPENGIRL_REPLAY_SPEED) onto
-- a CAPTURE-timeline deadline, and advances to the largest captured frame
-- whose recorded FRAME_MARKER wallNs fits the deadline — so playback
-- tracks the recorded timeline regardless of render fps, catching up in
-- bursts after slow frames. Guards:
--   * per-tick accrual gap capped at 60s — ONLY a machine-suspend-class
--     stall is discarded. (2026-07-02 pacing-drift fix: the old 2s cap ate
--     real time whenever the pump thread was STARVED >2s by a saturated
--     RTS — slow render + skin-worker joins + decode workers — so replay
--     ran 40-60%+ behind wall clock exactly when the scene was heavy,
--     yeuph's "8 minutes and the crowd isn't loaded". A starved pump must
--     accrue the FULL gap and catch up in bursts; the timeline is the
--     benchmark contract. The pause case never reaches this cap — the pump
--     re-stamps the anchor while paused, see runReplayPumpLoop.)
--   * per-tick advance capped at 600 captured frames — bounds the worst
--     single-frame inline-processing burst;
--   * scrub detection: if replayCurrentFrameIdx moved under us (the
--     [Scrub] step/reset paths call advanceReplayToFrame directly), the
--     schedule re-anchors at the scrubbed-to frame's recorded offset;
--   * never regresses (target >= current) + pcap-EoF clamp (Patch
--     31-haskell [BUGFIX-FROM-WAVE-10A]: unbounded targets past EoF wrote
--     replCurrentFrameRef monotonically and the frame-target exit check
--     never fired — 19GB RAM over 5.5hr on 2026-05-19).
tickReplayFrame :: Word32 -> IO ()
tickReplayFrame !frameNum = do
  stream <- readIORef streamModeRef
  if stream
    then pure ()   -- replay-pacing-v2: the pump thread owns advancement
    else do
      active <- NR.isReplayActive
      if not active
        then pure ()
        else do
          deterministic <- NR.getReplayDeterministicTime
          if deterministic
            -- The CLI flag used to be parsed and reported but never affected
            -- replay advancement. For an oracle/byte-identity leg, bind the
            -- capture cursor to the viewer frame instead of wall-clock and
            -- scheduler timing. The normal performance lane remains on the
            -- recorded wall-clock pump below.
            then NR.advanceReplayToFrame frameNum
            else pacingAdvanceOnce

-- | One wall-clock-scheduled advancement step (shared by the render-thread
-- tick [sync mode] and the pump loop [stream mode]).
pacingAdvanceOnce :: IO ()
pacingAdvanceOnce = do
  mLastFn <- NR.replayLastFrameNum
  now <- getMonotonicTimeNSec
  cur <- NR.replayCurrentFrameIdx
  st  <- readIORef pacingRef
  acc <- case st of
    Just (lastMono, accPrev, lastTgt)
      | lastTgt == cur -> do
          let gapNs = min (now - lastMono) 60000000000  -- 60s suspend-class cap
          pure (accPrev + round (fromIntegral gapNs * replaySpeed :: Double))
    _ -> NR.replayCaptureOffsetNsOfFrame cur   -- first tick / scrub: re-anchor
  mSched <- NR.replayFrameTargetForOffsetNs acc
  let !schedTgt = fromMaybe cur mSched
      !capped   = min schedTgt (cur + 600)
      !eofSafe  = case mLastFn of
                    Just lastFn -> min capped lastFn
                    Nothing     -> capped
      !target   = max cur eofSafe
  NR.advanceReplayToFrame target
  writeIORef pacingRef (Just (now, acc, target))

-- replay-pacing-v2 (yeuph 2026-07-01: "put the stream on a different thread
-- than the render thread — we want to use this for performance too"): when
-- stream mode is active, the render loop's tickReplayFrame is a no-op and a
-- dedicated pump thread delivers records on the RECORDED timeline into the
-- consumer TQueues, which the SAME receive-loop/EQG threads that serve live
-- network then drain (UdpCircuit replay branch) — the live threading model,
-- so the render loop runs FREE and replay fps is a true perf measurement.
{-# NOINLINE streamModeRef #-}
streamModeRef :: IORef Bool
streamModeRef = unsafePerformIO (newIORef False)

setReplayStreamMode :: Bool -> IO ()
setReplayStreamMode = writeIORef streamModeRef

-- | The pump-thread body (forkIO'd once by OpenGirl.hs in stream mode).
-- `isPaused` is a cheap IORef read of the scrub pause state: while paused
-- the pump neither accrues schedule time nor advances, so the [Scrub]
-- step/reset paths keep sole ownership of advancement during a pause
-- (single-writer discipline on replPosRef: pump only writes while
-- unpaused, scrub UI only while paused). The pause freeze is EXPLICIT
-- (2026-07-02): each paused tick re-stamps the schedule anchor to "now"
-- (keeping the earned deadline + target), so on resume the pause gap is
-- exactly zero — the old approach relied on the accrual cap to absorb the
-- freeze, which forced the cap low (2s) and made pump STARVATION on a
-- saturated RTS eat real timeline (the replay-slower-than-live drift).
-- 5ms cadence ≈ 200 schedule checks/sec — far finer than the recorded
-- frame cadence; each check is two IORef reads + a binary search when idle.
runReplayPumpLoop :: IO Bool -> IO ()
runReplayPumpLoop isPaused = loop
  where
    loop = do
      active <- NR.isReplayActive
      if not active
        then pure ()   -- capture closed: pump retires
        else do
          paused <- isPaused
          if paused
            then do
              -- Freeze the schedule: re-anchor lastMono so pause time never
              -- enters the accrual gap (deadline + target stay untouched).
              now <- getMonotonicTimeNSec
              st <- readIORef pacingRef
              case st of
                Just (_, accPrev, lastTgt) ->
                  writeIORef pacingRef (Just (now, accPrev, lastTgt))
                Nothing -> pure ()
              threadDelay 50000   -- 50ms while frozen
            else pacingAdvanceOnce
          threadDelay 5000
          loop

-- | If --replay-force-time-of-day was supplied, write the sky-preset
-- IORef once at replay startup. Maps preset 0-4 onto the same values
-- that gsSkyPreset uses (0=Auto, 1=Sunrise, 2=Midday, 3=Sunset,
-- 4=Midnight). OpenGirl.hs invokes this once after GUI state init,
-- before the render loop starts.
applyReplayForceTimeOfDay :: IORef Int -> IO ()
applyReplayForceTimeOfDay skyPresetRef = do
  active <- NR.isReplayActive
  if not active
    then pure ()
    else do
      mTod <- NR.getReplayForceTimeOfDay
      case mTod of
        Nothing -> pure ()
        Just n  -> do
          let clamped = max 0 (min 4 n)
          writeIORef skyPresetRef clamped

-- | Per-frame deterministic-telemetry emit. Emits one JSONL line to
-- stdout prefixed with @[TRAJECTORY]@ when replay is active.
--
-- The fields are properties of the REPLAY-ENGINE state, not consumer-
-- thread timing — they're byte-identical-by-construction across N
-- replays of the same capture file. Engine-state telemetry (BIG-SHOE-DIAG
-- / FRUSTUM-RATIO / POLICY-METRICS) depends on async UDP/EQG processing
-- threads which interleave non-deterministically with the viewer frame
-- counter under the current architecture; using replay-engine-state
-- avoids that race for the HC#3.2 determinism gate (HC#3.3 will tackle
-- engine-state byte-identical via synchronous-replay-processing).
--
-- Fields:
--   frame         — viewer frame counter
--   replPos       — replay record-stream position (next-to-process index)
--   replCur       — replay current frame number (last advanced-to capture frame)
--   udpCum        — cumulative UDP_RECV records consumed by tickReplayFrame
--   eqgCum        — cumulative EQG_EVENT records consumed
--   respCum       — cumulative HTTP_RESP records walked
--   nearby        — HC#3.3: |Map.keys nearbyAll| (scene-graph "in range" set size)
--   primCount     — HC#3.3: object-list prim-count at frustum-cull input
--   visible       — HC#3.3: post-frustum-cull survivor count (length visible)
--   culled        — HC#3.3: per-frame culled count
--   cacheSz       — Phase C iter-1a: readyCacheSize (CEReady mesh-cache entries)
--   atlasV        — Phase C iter-1a: atlas vertex usage % (0-100)
--   atlasI        — Phase C iter-1a: atlas index usage % (0-100)
--   atlasFullCum  — Phase C iter-1a: rendererGetAtlasFullCount (cumulative atlas-FULL events)
--   evictCum      — Phase C iter-1a: cumulative evictions (Tier1 + Tier2 + Tier3) since launch
--   gpuCullVis    — Phase C iter-1a: rendererGpuCullVisibleCount (post-GPU-cull visible draws)
--
-- HC#3.3 SHIP gate per §7.3 (project_network_replay_hc33_sync_processing_design.md):
-- CPU-side fields (nearby/primCount/visible/culled) MUST be EXACT
-- byte-identical across N replays. They are deterministic-by-construction
-- after synchronous-replay-processing eliminates the consumer-thread
-- interleave race. FFI fields (drawCount/skinnedDrawCount) are scoped
-- OUT of HC#3.3 SHIP gate (not in-scope at this sampling site; would
-- require IORef plumb-forward or a second sample site post-renderer-flush).
--
-- Phase C iter-1a extension (project_phase_c_iter1_frustum_cull_into_eviction_design_2026-05-11.md):
-- 6 new fields for eviction-policy A/B baseline. All sources verified
-- deterministic given sync-replay-processing — atlas/cache state mutated
-- by handlePacket-driven mesh loads (sync-replay); evictCum incremented
-- on main thread inside eviction-trigger blocks; gpuCullVis reads engine
-- state from frame N-1 (deterministic given same CPU commands frame N-1).
-- Telemetry-revert-checkpoint clock starts at iter-1a commit per
-- feedback_telemetry_revert_checkpoint_discipline.md (3-session limit
-- to materialize iter-1b consumer; else revert).
{-# INLINE emitTelemetryFrame #-}
emitTelemetryFrame
  :: Word32   -- frameNum
  -> Int      -- nearby
  -> Int      -- primCount
  -> Int      -- visCount
  -> Int      -- culled
  -> Int      -- cacheSz (Phase C)
  -> Int      -- atlasV % (Phase C)
  -> Int      -- atlasI % (Phase C)
  -> Word64   -- atlasFullCum (Phase C)
  -> Word64   -- evictCum (Phase C)
  -> Word32   -- gpuCullVis (Phase C)
  -> IO ()
emitTelemetryFrame !frameNum !nearby !primCount !visCount !culled
                   !cacheSz !atlasV !atlasI !atlasFullCum !evictCum !gpuCullVis = do
  active <- NR.isReplayActive
  if not active
    then pure ()
    else do
      curFrame <- NR.replayCurrentFrameIdx
      (pos, udpCum, eqgCum, respCum) <- NR.replayPosAndCounts
      putStrLn $ "[TRAJECTORY] {\"frame\":" ++ show frameNum
              ++ ",\"replPos\":" ++ show pos
              ++ ",\"replCur\":" ++ show curFrame
              ++ ",\"udpCum\":" ++ show udpCum
              ++ ",\"eqgCum\":" ++ show eqgCum
              ++ ",\"respCum\":" ++ show respCum
              ++ ",\"nearby\":" ++ show nearby
              ++ ",\"primCount\":" ++ show primCount
              ++ ",\"visible\":" ++ show visCount
              ++ ",\"culled\":" ++ show culled
              ++ ",\"cacheSz\":" ++ show cacheSz
              ++ ",\"atlasV\":" ++ show atlasV
              ++ ",\"atlasI\":" ++ show atlasI
              ++ ",\"atlasFullCum\":" ++ show atlasFullCum
              ++ ",\"evictCum\":" ++ show evictCum
              ++ ",\"gpuCullVis\":" ++ show gpuCullVis
              ++ "}"
      hFlush stdout

-- | Should the viewer exit the frame loop because replay is done?
-- True iff replay is active AND either:
--   * The monotonic wall-clock duration target has elapsed, or
--   * The current frame number has reached --replay-frame-target, or
--   * The capture stream has been fully consumed (we're past the last
--     FRAME_MARKER) AND the consumer queues are empty.
--
-- HC#3 (this revision) wires the stream-end detection on top of the
-- HC#1 frame-target check.
replayShouldExit :: Word32 -> IO Bool
replayShouldExit currentFrame = do
  active <- NR.isReplayActive
  if not active
    then pure False
    else do
      mDuration <- NR.getReplayDurationTargetSec
      mElapsed <- NR.getReplayRunElapsedNs
      let durationDone = maybe False (NR.replayDurationReached mDuration) mElapsed
      if durationDone
        then pure True
        else do
          mTarget <- NR.getReplayFrameTarget
          case mTarget of
            Just t | currentFrame >= t -> pure True
            _ -> do
              mLast <- NR.replayLastFrameNum
              case mLast of
                Just lastFn | currentFrame > lastFn -> NR.replayQueuesEmpty
                _ -> pure False
