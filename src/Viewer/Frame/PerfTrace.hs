{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.Frame.PerfTrace
--
-- Phase 0F Wave 6 extraction (2026-05-27) — function-driven peak lever
-- against the post-Wave-5 dominant compile-time heap peak.
--
-- == Scope of this wave
--
-- Wave 6 lifts the per-frame performance-instrumentation block out of the
-- @app\/OpenGirl.hs@ main do-block. The block consists of:
--
--   * Texture-pipeline progress log (every 60 frames).
--   * Per-frame CSV trace open (gated on @OPENGIRL_PERF_LOG=1@ + frame
--     gate); writes one wide CSV row per frame for 9000 frames then
--     closes; appended GC delta + engine FrameStats + atlas-usage +
--     sub-pass GPU timings + cull-pipeline counters + HiZ skip-reason
--     breakdown + texture-upload frustum awareness + VRAM telemetry.
--   * 9000-frame GC summary closer (writes allocated / gc-elapsed /
--     gc-count / major-gcs / max-live).
--   * 500ms+ frame-time spike detection log line (only when diagOn).
--   * 60-frame periodic stats line (FPS, atlas usage, eviction rate,
--     vol/sculpt/param counts, GPU buffer estimates, scene-graph stats).
--   * Scene-health check (runs once, after 600 frames + textures done
--     downloading + mesh count ≥ 20).
--   * Frame-time-min/max/sum stat aggregation across the 60-frame window.
--
-- The two entry points 'runPerfTraceOpen' + 'runPerfTrace' reproduce, line-
-- for-line, the perf-trace blocks that previously lived at
-- @app\/OpenGirl.hs:5522-5546@ (trace-open) and @app\/OpenGirl.hs:6760-7076@
-- (texture progress + per-frame CSV write + 9000-frame close + spike
-- detection + 60-frame periodic stats + scene-health check).
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **@crashPhasePtr@ peek preserved verbatim.** The 60-frame stats line
-- > reads @crashPhase \<- peek crashPhasePtr@ for the @[PHASE]@ log line.
-- > CLAUDE.md: "DO NOT remove crashPhasePtr poke calls — they're crash
-- > diagnostics." The peek is read-only here; the pokes themselves live
-- > elsewhere (DrawLoopBody iterator + main per-frame phases).
--
-- > **No 'forkIO' here.** Pure logging. The scene-health check + the
-- > per-frame CSV row BUILD + 60-frame stats line run on the calling thread.
-- > The one exception is the CSV's file I/O ([PERFCSV-OFFTHREAD] 2026-11-05):
-- > rows are built and fully forced here, then handed to the writer thread in
-- > 'Viewer.Frame.PerfCsvWriter' (PIN class FREE, POD data; read its header).
--
-- > **'paletteInvalidQueueRef' is NOT touched here.** Carried forward
-- > from Wave 1 — palette buffers are freed on the render thread only via
-- > the queue pattern. This module only /reads/ @perMeshPaletteCache@ for
-- > size telemetry.
--
-- == Effect-ordering preservation (Wave-6-specific failure-mode guard)
--
-- Perf-trace logging is mostly side-effect-free against the render path,
-- but four invariants must hold:
--
-- 1. /Trace handle open/close lifecycle intact./ The handle is opened
--    once per cycle of 9000 frames; per-frame writes append to it; the
--    9000th frame writes the GC-summary closer and 'hClose's the handle.
--    The next cycle reopens via 'runPerfTraceOpen' (which resets
--    @traceFrameRef@ to 0 + resnapshots GC stats).
--
-- 2. /60-frame periodic stats firing condition unchanged./ Original
--    condition: @diagOn && frameCount \`mod\` 60 == 0@. Preserved verbatim.
--
-- 3. /500ms spike-detection threshold unchanged./ Original condition:
--    @diagOn && frameMs' > 500.0@. Preserved verbatim.
--
-- 4. /9000-frame GC summary firing condition unchanged./ Original
--    condition: when the CSV write hits @tf == 9000@, emit the summary +
--    close the handle. Preserved verbatim.
--
-- == GHC INLINE discipline
--
-- Every exported function carries @{-# INLINE #-}@. Project-wide rule
-- (CLAUDE.md): @"Module extraction REQUIRES INLINE pragmas on all
-- exported functions — GHC binary layout sensitivity breaks TP without
-- them."@
--
module Viewer.Frame.PerfTrace
  ( -- * Context (stable across-frame state)
    PerfTraceCtx(..)
  , newPerfTraceCtx

    -- * Per-frame inputs to the trace-open call
  , PerfTraceOpenInputs(..)

    -- * Per-frame inputs to the main perf-trace block
  , PerfTraceFrameInputs(..)

    -- * Run provenance (item (b), 2026-07-25)
  , PerfProvenance(..)
  , emptyPerfProvenance
  , setPerfProvenance

    -- * Entry points
  , runPerfTraceOpen
  , runPerfTrace
  , perfTraceShutdown

    -- * SCENESPLIT leaf ids (2026-08-18)
  , scSplitLeafName
  ) where

import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peek, peekByteOff, peekElemOff, pokeElemOff)
import Foreign.Marshal.Alloc (mallocBytes, allocaBytes)
import Data.IORef
import Data.Int (Int32, Int64)
import Data.Word (Word32, Word64)
import GHC.Conc (getNumProcessors)
import Control.Monad (when)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Numeric (showFFloat)
import System.IO
  ( Handle, hFlush, hPutStrLn
  , IOMode(..), stdout
  )
import System.IO.Unsafe (unsafePerformIO)
import System.FilePath ((</>))
import qualified Viewer.DevRoot as DevRoot
import System.Directory (createDirectoryIfMissing, doesFileExist)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Control.Exception (try, SomeException)
import System.Environment (lookupEnv)
import Linear (M44)

import GHC.Stats (getRTSStats, getRTSStatsEnabled, RTSStats(..), GCDetails(..))

import Renderer.Types (BufferHandle, MaterialHandle, TextureHandle)
import Renderer.FFI
  ( rendererGetFrameStats
  , sceneGetPbrPopulation
  , sceneGetOvrFallthrough
  , rendererGetEndframeSplit          -- rung 0c (2026-07-11 bottleneck report)
  , rendererGetCmdRecordSpans         -- [IN1] rung B3: cmdRecordMs sub-spans
  , rendererGetFenceWaitMs             -- item (c) 2026-07-25: vkWaitForFences span
  , rendererGetGpuSpanIntegrity        -- V1-f 2026-08-10: submits + span bubble (bar P7)
  , rendererGetFenceSpans              -- FSPAN 2026-08-11: gpFence's 3 mechanisms split
  , rendererGetSubmitLatency           -- SUBMITLAT 2026-08-11: submit->exec->fence split
  , rendererGetGpuVolumetricMs         -- VOLUMETRIC V1 2026-10-03: beams pass GPU ms
  , rendererGetGbufSpanCounts          -- GBSPAN 2026-11-21: gbuf static/skinned submitted indices + draws
  , rendererTakeJoinWaitMs             -- JOINWAIT 2026-10-30: engine-body join wait
  , rendererTakeBodyView               -- BODYVIEW 2026-11-01: the joined engine body, split six ways
  , rendererTextureDeviceFrac          -- REFIT-DEMOTE 2026-11-06: the texture governor's own used/budget
  , rendererGetAtlasUsageStats
  , rendererGetAtlasFullCount
  , rendererGetMemPoolStats
  , rendererThreadLedgerSample        -- 2026-08-03: procThreads (cheap cached read)
  , FrameStatsC(..)
  , AtlasUsageStats(..)
  )
import LLCommon.OffHeapGauge (readOffHeapBytes, readOffHeapCapBytes, readOffHeapPerSite)  -- task #20: off-heap live-byte gauge

import LLCommon.UUID (LLUUID)
import Viewer.PrimMesh (FaceRange)
import Viewer.FeedBuildFFI (feedBuildPerfFor)
import qualified Viewer.DrawLoopFFI as DrawLoopFFI
import Viewer.SceneTypes (SceneObject, VolumeParams)
import Viewer.SceneFFI (sceneGetCount)
import qualified Viewer.Frame.CollectInfr as CI
import Viewer.SceneHealth (runSceneHealthCheck, formatHealthReport)
import Viewer.MeshCache
  (MeshCache, MeshBuffersH, meshCacheStats, meshDiskStats, meshCacheCensus, snapshotMeshCache)
import Viewer.Skinning.PaletteEngine (PalEntry)  -- Stage B
import qualified Viewer.Skinning.PaletteEngine as PE  -- JOINTPUBSPLIT: takeJointPubSplit
import Viewer.Skinning.AnimUnitShadow (takePalSkinBatchMs)
import qualified Viewer.Skinning.PalettePush as PP
import qualified Viewer.Frame.ResolveSplit as RS       -- RESOLVESPLIT: takeResolveSplit
import qualified Viewer.Frame.ProtectStage as PS        -- DP-RELOCATE rung 2: per-frame regressors
import Viewer.TextureCache (TextureCache, textureCacheStats, textureDiskStats, textureCacheCensus, textureAllocBracketReadout)
import Viewer.DiskCacheCap (diskCapStats, diskFreeStats)
import Viewer.Frame.PhaseLeaf (phaseLeafOn)          -- PHASELEAF: the P2 negative-control arm
import qualified Viewer.Frame.SeMax as SeMax
import qualified Viewer.Frame.VramFill as VF
import Viewer.SculptCache (SculptCache, snapshotSculptCache)
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering
import qualified Viewer.Frame.PerfCsvWriter as PCW  -- [PERFCSV-OFFTHREAD] 2026-11-05: the CSV's file I/O, off hs-render

-- | Camera trace fields ship default-on with the normal PHASELEAF schema.  The
-- frozen PHASELEAF negative-control arm predates Mission 45 and is deliberately
-- the exact 386-column base schema; keeping the later camera suffix in that arm
-- would make an instrument-cost ABBA compare two different formatting loads.
-- M45-specific work can opt the camera suffix back in explicitly while leaving
-- the phase leaves off.  PIN_RENDER emission only; no feed node or PIN_SEQ order
-- is observed or changed here.
{-# NOINLINE cameraTraceOn #-}
cameraTraceOn :: Bool
cameraTraceOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_CAMTRACE"
  pure $ case mv of
    Just "0" -> False
    Just "1" -> True
    _        -> phaseLeafOn

-- ---------------------------------------------------------------------------
-- Run provenance (instrument patch item (b), 2026-07-25)
-- ---------------------------------------------------------------------------

-- | Identity of the binary + tree + venue producing a perf trace.
--
-- WHY THIS IS A MODULE-LEVEL REF AND NOT A 'PerfTraceCtx' FIELD: it is filled
-- ONCE at startup by the @[LAUNCH-MANIFEST]@ block in @app\/OpenGirl.hs@, which
-- already shells out to @certutil@ for the exe/DLL sha256 and to @git@ for the
-- revision. 'runPerfTraceOpen' re-executes every 9000 frames (the trace file is
-- closed and reopened for each window), so computing any of this THERE would put
-- two subprocess spawns and a directory walk on a recurring path. Capture once,
-- read many.
--
-- Every field is a plain 'String' and may be @\"unknown\"@: provenance must never
-- be able to fail a run. Worker processes never set it and get the empty record.
data PerfProvenance = PerfProvenance
  { ppGitSha    :: !String   -- ^ short git sha, e.g. @78e1e8b8@
  , ppGitDesc   :: !String   -- ^ @git describe --always --dirty --tags@
  , ppBranch    :: !String
  , ppExeSha    :: !String   -- ^ sha256 of opengirl.exe (full)
  , ppDllSha    :: !String   -- ^ sha256 of sl-engine-dll.dll (full)
  , ppGhcVer    :: !String
  , ppRtsOpts   :: !String   -- ^ the compiled-in @-with-rtsopts@ string
  , ppHost      :: !String
  , ppVenue     :: !String   -- ^ START_LOC, or @unknown@
  , ppCacheN    :: !String   -- ^ asset-cache file COUNT, sampled by the launcher
  , ppCacheGB   :: !String   -- ^ asset-cache SIZE in GB, sampled by the launcher
  , ppOutDir    :: !String   -- ^ where traces go; git toplevel when resolvable
  } deriving (Show)

-- | All-@unknown@ record. Used when nothing set provenance (worker processes,
-- or a launch path that skips the manifest) so the trace still opens.
emptyPerfProvenance :: PerfProvenance
emptyPerfProvenance = PerfProvenance
  { ppGitSha = "unknown", ppGitDesc = "unknown", ppBranch = "unknown"
  , ppExeSha = "unknown", ppDllSha = "unknown", ppGhcVer = "unknown"
  , ppRtsOpts = "unknown", ppHost = "unknown", ppVenue = "unknown"
  , ppCacheN = "unknown", ppCacheGB = "unknown"
  , ppOutDir = DevRoot.userBaseDir   -- boot replaces it with the dev root (Viewer.DevRoot)
  }

{-# NOINLINE perfProvRef #-}
perfProvRef :: IORef PerfProvenance
perfProvRef = unsafePerformIO (newIORef emptyPerfProvenance)

-- | [SPIKE-DRAWLOOP] threshold in milliseconds. Read ONCE from
-- @OPENGIRL_SPIKE_DUMP_MS@.
--
-- **DEFAULT 100 — the instrument ships ON.** Per the project's
-- features-ship-default-on rule this is an opt-OUT: @OPENGIRL_SPIKE_DUMP_MS=0@
-- disables it. A spike dump that has to be switched on is a spike dump that
-- was off on the run where the spike happened, and this project has lost
-- whole arms to exactly that (see the gated-witness note on
-- 'runPerfTraceOpen').
--
-- Cost when not firing: one 'Float' comparison per frame against this CAF.
-- The six 'queryPerformanceCounter' reads that feed the line are taken
-- unconditionally in the frame loop (~250 ns/frame total) because a
-- conditionally-taken timestamp cannot bracket the frame that needed it.
{-# NOINLINE spikeDumpMs #-}
spikeDumpMs :: Float
spikeDumpMs = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_SPIKE_DUMP_MS"
  -- Diagnostic default-OFF (owner directive 2026-09-07; diagnostics never ship
  -- default-on). 0 disables via the `spikeDumpMs > 0` guard at the emit site
  -- (PerfTrace.hs:2033); it prints [SPIKE-DRAWLOOP] to stdout on every frame over
  -- threshold. Opt-IN via OPENGIRL_SPIKE_DUMP_MS=<ms> (e.g. 100).
  pure $ case mv of
    Nothing -> 0
    Just s  -> case reads s :: [(Float, String)] of
                 [(v, _)] -> v
                 _        -> 0

-- | PHASELEAF-EMIT (rung 1, 2026-08-23) — cadence of the periodic @[PERF]@ /
-- @[F…]@ diagnostic block. **Default 61. Opt-out: @OPENGIRL_PERF_CADENCE=60@
-- restores the historical value.**
--
-- The block fired on @frameCount \`mod\` 60 == 0@. 60 is a terrible sampling
-- period on this frame path: it is divisible by 4 (@keptTouchEvery@), 30 (the
-- asset backstop and @[COLLECT-PROF2]@) and 60 (the eviction min-age telemetry
-- and the @[AVXF-FRESH]@ window), so residue-0 of mod-60 is the frame that ALSO
-- carries the mod-4, mod-30 and mod-60 periodic work — every frame the sampler
-- ever looked at was a maximally-loaded one, forever, and none of the frames it
-- never looked at could correct it. That is the duty-cycle board's headline
-- method finding restated: a fixed-cadence sampler against a fixed-period
-- subject measures one phase of the subject and calls it the mean.
--
-- 61 is prime, hence coprime to 4, 16, 30, 31, 60, 120, 240 and 600 — the
-- complete set of live periods on this path (@DrawLoopBody@ reached the same
-- conclusion independently and chose 127 for its own witness). The block still
-- fires ~once per second; it now walks the phase of everything it samples.
--
-- ⚠ This changes WHICH frames the periodic *prints* land on, and a print is not
-- free on the frame that carries it. It does not change any per-frame CSV
-- column: the CSV is emitted every frame and is the instrument of record.
{-# NOINLINE perfCadence #-}
perfCadence :: Int
perfCadence = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PERF_CADENCE"
  pure $ case mv of
    Nothing -> 61
    Just s  -> case reads s :: [(Int, String)] of
                 [(v, _)] | v > 0 -> v
                 _                -> 61

-- ---------------------------------------------------------------------------
-- ADMITMETER (2026-08-18) — P1 of the arrival-admission design
-- ---------------------------------------------------------------------------
--
-- Spec: '_ARRIVAL_ADMISSION_DESIGN_2026-08-18.md' parcel P1. Prereg:
-- '_ADMITMETER_PREREG_2026-08-18.md'.
--
-- == What this is
--
-- A per-frame slack budget and a five-consumer admission SIMULATION. It changes
-- NOTHING. It prices what an admission gate WOULD have done, from brackets that
-- already exist, so the design can be falsified before any mechanism ships. If
-- the counterfactual says the >150 ms tail would not flatten, P2 and P3 do not
-- get built and this instrument is the whole return.
--
-- == PIN class: FREE
--
-- POD in (already-forced 'Int64'\/'Float' phase values that the CSV row emits
-- anyway), POD out (22 'String' fields). NO new 'queryPerformanceCounter' read,
-- NO new bracket, NO thunk forced that the existing columns do not already
-- force. No node changes class; no node moves lane; 'SE_max' is unaffected
-- because nothing was added to or removed from the frame graph.
--
-- == The five consumers, and why one of them is a subtraction
--
--   1 snap    meshSnapMs                  (tSnap1 - tSnap0; the snapshotMeshCache
--                                          staging drain + promote-to-GPU)
--   2 feed    feedBuildMs                 (tMainSubmit - t2)
--   3 pal     palMs                       (tPreLoop - tAnimDone)
--   4 lodPres lodPresMs                   (contains lodReconMs + closeSelfMs)
--   5 evict   evictPassMs - lodPresMs
--
-- ⚠ Consumer 5 is a SUBTRACTION on purpose. Wave-B's own tiling says
-- @visSet+distProt+frustFfi+touch+protAsm+lodPres+other = evictPass@ EXACTLY, so
-- 'lodPres' is a tile INSIDE 'evictPass'. The design names them as two
-- consumers; pricing both at face value would double-count 'lodPres' in the
-- budget sum. Splitting here makes 4 and 5 disjoint and makes @4 + 5 =
-- evictPassMs@ exactly. A reader comparing @amAskEvMs@ against the
-- @evictPassMs@ column will otherwise think a column is wrong.
--
-- The five spans must be pairwise-disjoint sub-spans of totalMs or the base
-- estimate is not a base. 1-3 are distinct wall phases; 4+5 live inside
-- 'sceneMs', which is disjoint from all three. That obligation is CHECKED at
-- runtime and emitted: @amBaseNowMs@ is the RAW residue and must be >= 0. A
-- negative value means the spans overlap and no conclusion from these columns
-- is safe — the same proof-obligation discipline as @residMs@ \/ @scResidMs@.
--
-- == The estimator's lag, stated as a number
--
-- @baseEwma@ is computed from frames STRICTLY BEFORE the one being budgeted —
-- the meter does not peek at the frame it is pricing, because a real admission
-- gate cannot (the decision to admit meshSnap happens at tSnap0, when most of
-- the frame has not run). With alpha = 0.05 the exponential mean lag is
-- @(1-alpha)\/alpha = 19 frames@ ~ 0.72 s at this bench's 37.7 ms p50.
-- CONSEQUENCE: the meter cannot react to a base-cost SPIKE, only to a base-cost
-- REGIME. A frame whose 200 ms came from a GPU fence shows a healthy budget and
-- grants everything. That is why the analysis reports a CPU-attributed
-- population separately, and why the design's own bar is on MAIN.
--
-- == Target
--
-- Constant per run; opt-OUT via @OPENGIRL_ADMIT_TARGET_MS@, default 50 ms.
-- Chosen against measured bench shape, not a round aspiration: p50 totalMs is
-- 37.7 ms and mean base ~33.7 ms here, so a 33 ms target would sit BELOW the
-- mean base, the budget would be 0 nearly always, every consumer would defer,
-- and the sim would degenerate into "fire everything every K frames" — which
-- measures K, not admission. 150 ms would defer almost nothing. 50 ms leaves
-- ~16 ms of mean slack: real grant AND real defer traffic. The single in-viewer
-- target is not the finding; the raw ask columns make the whole (target, K)
-- space re-simulable offline from one leg, which is why they are emitted
-- alongside the verdict rather than instead of it.
{-# NOINLINE admitTargetMs #-}
admitTargetMs :: Double
admitTargetMs = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_ADMIT_TARGET_MS"
  pure $ case mv of
    Nothing -> 50.0
    Just s  -> case reads s :: [(Double, String)] of
                 [(v, _)] -> v
                 _        -> 50.0

-- | Max-defer bound: no deferrable item waits more than this many frames. The
-- design's starvation guarantee (open question 1 asks the owner for the real
-- number; 8 is the working assumption, ~0.3 s at 27 fps). The offline sweep
-- covers 2\/4\/8\/16 so his answer costs no leg.
admitK :: Double
admitK = 8.0

-- | EWMA weight for the base-cost estimator. See the lag note above.
admitAlpha :: Double
admitAlpha = 0.05

-- | Meter state, 12 'Double' slots, ZEROED at allocation:
--
--   [0]      seeded flag (0 until the first priced frame)
--   [1]      baseEwma
--   [2..6]   carry_c   for snap, feed, pal, lodPres, evict
--   [7..11]  age_c     for the same five
--
-- A 'mallocBytes' scratch rather than an 'IORef' holding a record, and
-- module-private rather than a 'PerfTraceCtx' field, for two separate reasons
-- that are both load-bearing:
--
--   * ALLOCATION. This is the same pattern as 'ptCpuFtBuf' and for the reason
--     stated there: a per-frame instrument that allocates perturbs the GC column
--     sitting a few fields away from it in the same row. The meter's STATE costs
--     zero heap per frame. (Its 22 'showD' calls of course allocate 'String's,
--     exactly as the ~280 columns ahead of them already do — the claim is about
--     the state, not about the row.)
--   * INTERFACE. Keeping it out of 'PerfTraceCtx' means the exported interface
--     of this module does not change, so no other module recompiles — the same
--     precedent as 'censusLastFireRef' and 'perfProvRef'.
--
-- 'mallocBytes' does not zero, and slot [0] must start at 0 or the first frame
-- would read garbage carries; hence the explicit poke loop.
{-# NOINLINE admitBuf #-}
admitBuf :: Ptr Double
admitBuf = unsafePerformIO $ do
  p <- mallocBytes (12 * 8)
  mapM_ (\i -> pokeElemOff p i (0 :: Double)) [0 .. 11 :: Int]
  pure p

{-# NOINLINE censusLastFireRef #-}
-- | (last fire frame, meshInvBind count at last fire) for the [RETAINER-CENSUS]
-- cadence-v2.1 trigger. (-1, 0) = never fired, which forces the FIRST check
-- (frame 1) to print — the pre-gate window is the one BoxName's soak lost.
censusLastFireRef :: IORef (Int, Int)
censusLastFireRef = unsafePerformIO (newIORef (-1, 0))

-- | Publish the run's provenance. Call ONCE, at startup, before the first
-- trace-open. Idempotent; last writer wins.
setPerfProvenance :: PerfProvenance -> IO ()
setPerfProvenance = writeIORef perfProvRef
{-# INLINE setPerfProvenance #-}

-- ---------------------------------------------------------------------------
-- PerfTraceCtx — stable across-frame state
-- ---------------------------------------------------------------------------

-- | Bundle of stable across-frame state used by the perf-trace block.
-- Allocated once in 'main' (see 'newPerfTraceCtx'); never freed during
-- the program's lifetime.
--
-- All 'IORef' / 'Handle' / 'Ptr' fields are /borrowed/ — the caller
-- (@app\/OpenGirl.hs@ main) retains ownership. 'PerfTraceCtx' performs
-- no allocation or freeing of its own.
data PerfTraceCtx = PerfTraceCtx
  { -- == Trace file lifecycle state.
    -- | 'Just' the writer's sink while a trace cycle is open, 'Nothing' otherwise.
    -- [PERFCSV-OFFTHREAD]: the file Handle itself belongs to the writer thread.
    ptTraceHandleRef     :: !(IORef (Maybe PCW.TraceSink))
    -- | Per-cycle CSV row counter. Reset to 0 on each open; once it
    -- reaches 9000 the handle is closed and a GC-summary footer written.
  , ptTraceFrameRef      :: !(IORef Int)
    -- | RTSStats snapshot taken at trace open, used as the baseline for
    -- the 9000-frame GC summary delta.
  , ptTraceGcStartRef    :: !(IORef (Maybe RTSStats))
    -- | Previous-frame GC elapsed nanoseconds (for per-frame GC delta column).
  , ptTracePrevGcNsRef   :: !(IORef Int64)
    -- | Previous-frame GC count (for per-frame GC count delta column).
  , ptTracePrevGcCntRef  :: !(IORef Int64)

    -- == Frame-time-window aggregation (60-frame window stats).
  , ptFrameMinRef        :: !(IORef Int64)
  , ptFrameMaxRef        :: !(IORef Int64)
  , ptFrameSumRef        :: !(IORef Int64)

    -- == Scene-health check (runs once after settle).
  , ptHealthCheckDoneRef :: !(IORef Bool)

    -- == Engine cache handles (read by trace + 60-frame stats line).
  , ptTexCache           :: !TextureCache
  , ptMeshCache          :: !MeshCache
  , ptSculptCache        :: !SculptCache

    -- == Perf log file handle (text log, separate from CSV trace).
  , ptPerfLogH           :: !Handle

    -- == Crash diagnostic. NEVER REMOVE.
    -- The 60-frame stats line /reads/ this pointer to emit the
    -- @[PHASE] last=N@ marker. The /pokes/ live in DrawLoopBody +
    -- main per-frame phases — not in this module.
  , ptCrashPhasePtr      :: !(Ptr Int)

    -- == Cache stats refs read by the 60-frame stats line.
  , ptVolCacheRef        :: !(IORef (Map.Map VolumeParams
                                       (BufferHandle, BufferHandle, Word32, [FaceRange])))
  , ptVolFailRef         :: !(IORef Int)
  , ptSculptCountRef     :: !(IORef Int)
  , ptParamCountRef      :: !(IORef Int)
  , ptPerMeshPaletteCache :: !(IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry))
  , ptMatCacheRef        :: !(IORef (Map.Map TextureHandle MaterialHandle))
  , ptAutoTPCountRef     :: !(IORef Int)
  , ptGpuProcessedRef    :: !(IORef Int)

    -- == Texture-pipeline progress (every 60 frames).
  , ptIncrTexSetRef      :: !(IORef (Set.Set LLUUID))

    -- == Trace-open inputs that are stable across cycles.
    -- | Read by 'runPerfTraceOpen' to derive the trace filename.
  , ptDrawDistRef        :: !(IORef Float)
    -- | @OPENGIRL_PERF_LOG=1@ gate; if False the trace file is never opened.
  , ptPerfLogEnabled     :: !Bool
    -- | Frame number at which the trace begins (default 900, override
    -- via @OPENGIRL_PERF_LOG_GATE@).
  , ptTraceGateFrame     :: !Int

    -- == QPC frequency (Int64 ticks-per-second).
  , ptFreq               :: !Int64

    -- == Console-log callback (used by the scene-health check). Defined
    -- in main as 'guiLog guiState'; threaded through here as a function
    -- because guiState is allocated in main.
  , ptLogConsole         :: !(String -> IO ())

    -- == RUNG-0 instrument hardening (2026-07-26, BoxName). See the
    -- 'runPerfTraceOpen' \/ heartbeat notes below for the incident.
    -- | Path of the trace file currently (or most recently) open. Empty
    -- until the first successful open. Retained so the 9000-frame cycle
    -- reopens the SAME per-run file rather than minting a second one,
    -- and so the heartbeat can stat the file it is supposed to be filling.
  , ptTracePathRef       :: !(IORef FilePath)
    -- (ptTraceLastSizeRef, the heartbeat's previous on-disk size, moved into the
    -- writer thread's own state with the stat itself: [PERFCSV-OFFTHREAD].)

    -- == Location provenance (2026-07-26, yeuph).
    -- | Reads the agent's current region name + SL-region position. Run ONCE
    -- per trace open (never per frame) to emit the @[POS]@ line beside
    -- @[TRACE] Started@, so every arm log states WHERE it was taken. Three
    -- venue\/spot confusions in one day: a stage time is not comparable across
    -- arms without the place that produced it, and the crowd at one venue
    -- drifted 74->81->83 avatars inside a single session.
    --
    -- A threaded 'IO' action rather than a ref pair because the two sources
    -- live in the UDP circuit config (an 'IORef' name + a 'TVar' camera), which
    -- main owns — the same reason 'ptLogConsole' is a function. Borrowed;
    -- this module allocates nothing for it.
  , ptAgentLoc           :: !(IO (String, (Float, Float, Float)))

    -- == RETAINER-CENSUS provider (2026-07-27, BoxName).
    -- | ELEMENT COUNTS of the long-lived Haskell containers that this module
    -- cannot reach: the cull-hysteresis / retained-draw / engine-feed-mirror
    -- refs owned by @app\/OpenGirl.hs@ main and the insert-only GUI caches
    -- owned by 'Viewer.GUI.PanelState'. Returned as @(name, count)@ pairs and
    -- appended verbatim to the @[RETAINER-CENSUS]@ line, so ADDING a container
    -- to the census is a one-line edit at the wiring site and needs no change
    -- to this module at all.
    --
    -- A threaded 'IO' action rather than ~15 more constructor parameters, for
    -- the same reason as 'ptAgentLoc' and 'ptLogConsole': the refs are main's,
    -- and the census must not become a reason to restructure ownership.
    -- Read-only by construction — the wiring site does 'readIORef' and a size,
    -- nothing else. Borrowed; this module allocates nothing for it.
  , ptCensus             :: !(IO [(String, Int)])

    -- == UTILIZATION TELEMETRY (2026-08-03, the "second curve" directive).
    --
    -- yeuph, voice 2026-08-02: at max frame rate this box runs CPU 25-30% /
    -- GPU ~35% -- the frame is mostly WAITING, and the utilization gap IS the
    -- remaining multiplier. Utilization is therefore a CO-EQUAL optimization
    -- curve to frame time, and it has to be readable PER FRAME, next to the
    -- phase columns, so that "did this spread work across cores or serialize
    -- it" is a data question and not an argument. Before this, the finest
    -- grain in the tree was the 30-second process-CPU window the leg runners
    -- sample, and the engine's own 600-frame [THREAD-LEDGER].
    --
    -- These five fields are ALLOCATED HERE (not threaded in from main), the
    -- same way 'ptTracePathRef' is: they are private
    -- to the trace writer, so @app\/OpenGirl.hs@ needs no edit.
    --
    -- | (previous QPC tick, previous process kernel+user time in 100ns units).
    -- @(0,0)@ until the first sample. The per-frame column is the ratio of the
    -- two deltas; the FIRST frame has no predecessor and emits 0.
  , ptCpuPrevRef         :: !(IORef (Int64, Word64))
    -- | 32-byte scratch for the four @FILETIME@ out-params of
    -- @GetProcessTimes@ (creation, exit, kernel, user). Allocated once and
    -- reused every frame so the sampler performs no allocation at all --
    -- an instrument that allocates per frame perturbs the GC column that
    -- sits four fields away from it in the same CSV row.
  , ptCpuFtBuf           :: !(Ptr Word64)
    -- | 8-byte scratch for 'QueryPerformanceCounter'. Same rationale.
  , ptCpuQpcBuf          :: !(Ptr Int64)
    -- | 24-byte scratch for @renderer_thread_ledger_sample@'s 6 uint32s.
  , ptCpuLedgerBuf       :: !(Ptr Word32)
    -- | Logical processor count ('GHC.Conc.getNumProcessors'), read once at
    -- boot. This is the DENOMINATOR that turns process CPU-seconds into the
    -- percentage Task Manager shows -- 100% means every logical core busy.
  , ptCpuCores           :: !Double
    -- | Self-cost accumulator: (summed sampler ticks, sample count, max ticks).
    -- The instrument measures ITSELF and prints the result every 600 frames.
    -- Banked lesson: an instrument once inflated its own subject by 27%, so a
    -- new per-frame probe ships with its price on the record, not asserted.
  , ptCpuSelfCostRef     :: !(IORef (Int64, Int64, Int64))
  }

-- | Construct a fresh 'PerfTraceCtx'. All inputs are /borrowed/. Wire
-- order matches the allocations in @app\/OpenGirl.hs@ main.
newPerfTraceCtx
  :: IORef (Maybe PCW.TraceSink)      -- traceHandleRef
  -> IORef Int                        -- traceFrameRef
  -> IORef (Maybe RTSStats)           -- traceGcStartRef
  -> IORef Int64                      -- tracePrevGcNsRef
  -> IORef Int64                      -- tracePrevGcCntRef
  -> IORef Int64                      -- frameMinRef
  -> IORef Int64                      -- frameMaxRef
  -> IORef Int64                      -- frameSumRef
  -> IORef Bool                       -- healthCheckDoneRef
  -> TextureCache
  -> MeshCache
  -> SculptCache
  -> Handle                           -- perfLogH
  -> Ptr Int                          -- crashPhasePtr
  -> IORef (Map.Map VolumeParams (BufferHandle, BufferHandle, Word32, [FaceRange]))
  -> IORef Int                        -- volFailRef
  -> IORef Int                        -- sculptCountRef
  -> IORef Int                        -- paramCountRef
  -> IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry)
  -> IORef (Map.Map TextureHandle MaterialHandle)
  -> IORef Int                        -- autoTPCountRef
  -> IORef Int                        -- gpuProcessedRef
  -> IORef (Set.Set LLUUID)           -- incrTexSetRef
  -> IORef Float                      -- drawDistRef
  -> Bool                             -- perfLogEnabled
  -> Int                              -- traceGateFrame
  -> Int64                            -- freq
  -> (String -> IO ())                -- logConsole
  -> IO (String, (Float, Float, Float))  -- agentLoc (region name, SL position)
  -> IO [(String, Int)]                  -- census (extra container element counts)
  -> IO PerfTraceCtx
newPerfTraceCtx
  thR tfR tgsR tpgnR tpgcR
  fminR fmaxR fsumR
  hcdR
  texC mshC scC
  perfH crashP
  vcR vfR scR pcR
  pmpcR mcR aTPR gpuPR
  itsR
  ddR perfEn gateF freqI lc aloc census = do
    -- Allocated HERE rather than threaded in from main: private to the
    -- trace writer, and keeping it out of the argument list means
    -- app/OpenGirl.hs needs no edit for the rung-0 fix.
    tracePathR <- newIORef ""
    -- UTILIZATION TELEMETRY (2026-08-03). Same "private to the trace writer"
    -- rationale as the two refs above: allocated here so the wiring site in
    -- main is untouched. The three buffers are malloc'd once for the process
    -- lifetime and never freed -- 'PerfTraceCtx' outlives every frame, and a
    -- 64-byte permanent allocation is the correct trade against per-frame
    -- 'alloca' churn on the hottest path in the program.
    cpuPrevR <- newIORef (0, 0)
    cpuFtB   <- mallocBytes 32            -- 4 x FILETIME
    cpuQpcB  <- mallocBytes 8             -- 1 x LARGE_INTEGER
    cpuLedB  <- mallocBytes 24            -- 6 x uint32
    cpuSelfR <- newIORef (0, 0, 0)
    nCores   <- getNumProcessors
    pure $ PerfTraceCtx
      { ptTraceHandleRef     = thR
      , ptTraceFrameRef      = tfR
      , ptTraceGcStartRef    = tgsR
      , ptTracePrevGcNsRef   = tpgnR
      , ptTracePrevGcCntRef  = tpgcR
      , ptFrameMinRef        = fminR
      , ptFrameMaxRef        = fmaxR
      , ptFrameSumRef        = fsumR
      , ptHealthCheckDoneRef = hcdR
      , ptTexCache           = texC
      , ptMeshCache          = mshC
      , ptSculptCache        = scC
      , ptPerfLogH           = perfH
      , ptCrashPhasePtr      = crashP
      , ptVolCacheRef        = vcR
      , ptVolFailRef         = vfR
      , ptSculptCountRef     = scR
      , ptParamCountRef      = pcR
      , ptPerMeshPaletteCache = pmpcR
      , ptMatCacheRef        = mcR
      , ptAutoTPCountRef     = aTPR
      , ptGpuProcessedRef    = gpuPR
      , ptIncrTexSetRef      = itsR
      , ptDrawDistRef        = ddR
      , ptPerfLogEnabled     = perfEn
      , ptTraceGateFrame     = gateF
      , ptFreq               = freqI
      , ptLogConsole         = lc
      , ptTracePathRef       = tracePathR
      , ptAgentLoc           = aloc
      , ptCensus             = census
      , ptCpuPrevRef         = cpuPrevR
      , ptCpuFtBuf           = cpuFtB
      , ptCpuQpcBuf          = cpuQpcB
      , ptCpuLedgerBuf       = cpuLedB
      -- 'max 1' so a hypothetical 0 from the RTS can never make the
      -- percentage a divide-by-zero / Infinity that poisons the column.
      , ptCpuCores           = fromIntegral (max 1 nCores)
      , ptCpuSelfCostRef     = cpuSelfR
      }
{-# INLINE newPerfTraceCtx #-}

-- ---------------------------------------------------------------------------
-- PerfTraceOpenInputs — per-frame inputs to the trace-open call
-- ---------------------------------------------------------------------------

-- | Per-frame inputs to 'runPerfTraceOpen'. The open is gated; the gate
-- compares 'ptoFrameCount' against 'ptTraceGateFrame' inside the Ctx.
data PerfTraceOpenInputs = PerfTraceOpenInputs
  { ptoFrameCount       :: !Int
  , ptoSkinnedDrawCount :: !Int   -- ^ Logged in the [TRACE] Started line.
  }

-- ---------------------------------------------------------------------------
-- PerfTraceFrameInputs — per-frame inputs to the main perf-trace block
-- ---------------------------------------------------------------------------

-- | Per-frame inputs to 'runPerfTrace'. Built fresh each frame in
-- @app\/OpenGirl.hs@ main from the per-frame perf-counter timestamps +
-- per-frame draw stats + per-frame cache-hit flags.
data PerfTraceFrameInputs = PerfTraceFrameInputs
  { -- == Frame-identity.
    pfiFrameCount       :: !Int
  , pfiDiagOn           :: !Bool

    -- == QPC timestamps. All Int64 ticks.
  , pfiT0               :: !Int64    -- frame start (post-pump/cam)
  , pfiTScene           :: !Int64
  , pfiTSnap0           :: !Int64
  , pfiTSnap1           :: !Int64
  , pfiTSnap2           :: !Int64
  , pfiTCollect         :: !Int64
    -- Change A (2026-07-11 attribution hygiene): the collect-phase END is now
    -- captured BEFORE the sliced drift-oracle ADVANCE fold (pfiTCollect), and the
    -- request-phase START is captured AFTER it (pfiTOracle == the pre-dc456fb1
    -- tCollect position). collectMs = pfiTCollect-pfiTSnap2 therefore no longer
    -- includes the oracle fold; requestMs keys off pfiTOracle so its value is
    -- byte-identical to before; the fold cost surfaces in the new oracleMs column.
    -- Invariant: old collectMs ≈ new collectMs + oracleMs.
  , pfiTOracle          :: !Int64
  , pfiTReqTex          :: !Int64
  , pfiTReqBaked        :: !Int64
  , pfiTReq             :: !Int64
  , pfiTDrawSetup       :: !Int64
  , pfiTAnimDone        :: !Int64

    -- == PHASELEAF-EMIT (rung 1, 2026-08-23): leaves for the three unleafed phases
    --
    -- requestMs (7.286 % of TestVenue static frame mass, 8.246 % orbit), collectMs
    -- (4.394 %, and the 84.30 ms / orbit 114.92 ms single-frame excursion that no
    -- column in the corpus could name) and animMs (3.344 %) were 15.02 % of TestVenue
    -- frame mass at 100 % fire with ZERO sub-columns anywhere in the 369-column
    -- header. You cannot rank what has no leaf.
    --
    -- What was actually there, versus what the rung menu believed:
    --   * requestMs was NOT "already split three ways". @pfiTReqBaked@ is assigned
    --     @tReqTex@ verbatim in OpenGirl.hs, so the reqBaked leaf was identically
    --     zero and reqRest was one pokePhase -- one live leaf out of three, and it
    --     was the whole phase. The six real leaves now come from AssetCollect.
    --   * collectMs was NOT stampless. Eight interior stamps already existed and
    --     were already taken every frame; they were readable only through
    --     [COLLECT-PROF2] (OPENGIRL_COLLECT_PROFILE2=1, default-off). Emit only.
    --   * animMs genuinely had nothing. Four new QPC reads, five leaves.
    --
    -- SELF-COST, published rather than asserted: 13 new QPC reads/frame -- 7 inside
    -- the request pass, 2 bracketing it at the call site, 4 in anim -- at ~375 ns
    -- each on BoxName (banked R82) = ~4.9 us/frame = 0.0091 % of a 53.8 ms frame.
    -- Bar P2 measures it against the leg's own noise band instead of trusting this
    -- arithmetic, which is the only honest order: an instrument is the last thing
    -- entitled to certify its own cost.
    --
    -- PIN CLASS: unchanged, all reads on hs-render (PIN_RENDER). No node moves, no
    -- forcer domain, pinnedMs untouched, SE_max unchanged. UNCONDITIONAL (no flag):
    -- default-ON per the ship rule, and an instrument that both arms of a future
    -- A/B carry identically cannot bias that A/B.
  , pfiTReqRadS         :: !Int64   -- outer bracket open  (before requestAssetDownloads)
  , pfiTReqRadE         :: !Int64   -- outer bracket close (after  requestAssetDownloads)
  , pfiReqSigTk         :: !Int64   -- inner leaf 1: fetch-context + change signal + sort memo
  , pfiReqBakedTk       :: !Int64   -- inner leaf 2: baked-texture requests
  , pfiReqTexTk         :: !Int64   -- inner leaf 3: regular texture pump + republish
  , pfiReqMeshTk        :: !Int64   -- inner leaf 4: mesh pump + re-drive + republish
  , pfiReqMatTk         :: !Int64   -- inner leaf 5: GLTF materials
  , pfiReqScTk          :: !Int64   -- inner leaf 6: sculpts
  , pfiReqInnerTk       :: !Int64   -- inner bracket total (== sum of six, vacuous)
  , pfiReqBakedMeasuredMs :: !Double
    -- ^ Mission 33 live baked-block leaf. The PHASELEAF request bracket also
    -- spans this block; retain the memo rung's independent measurement input.
  , pfiTCollDirty       :: !Int64   -- collect leaf 1 close
  , pfiTCollPrune       :: !Int64   -- collect leaf 2 close
  , pfiTCollBook        :: !Int64   -- collect leaf 3 close
  , pfiTCollFold        :: !Int64   -- collect leaf 4 close
  , pfiTCollPub         :: !Int64   -- collect leaf 5 close (== Fold on the cached branch)
  , pfiTCollInfr        :: !Int64   -- collect leaf 6 close (== Fold on the cached branch)
  , pfiTCollHud         :: !Int64   -- collect leaf 7 close (== Fold on the cached branch)
  , pfiTAnim1           :: !Int64   -- anim leaf 1 close: dt + anim-control suppression
  , pfiTAnim2           :: !Int64   -- anim leaf 2 close: signalled-anim asset prefetch (IO)
  , pfiTAnim3           :: !Int64   -- anim leaf 3 close: atomic tick+promote
  , pfiTAnim4           :: !Int64   -- anim leaf 4 close: registry drain + avatar slot feed
  , pfiTPreLoop         :: !Int64
  , pfiTPostLoop        :: !Int64
  , pfiT1               :: !Int64
  , pfiT2               :: !Int64

    -- == V1-a: the gpuPhaseMs split (board 2026-08-10 4.1 row V1-a, bars P1/P2)
    --
    -- The t1->t2 bracket is 10.6 % of ALL frame time in L1_C, means 45.0 ms on
    -- the 9.5 % of frames where it exceeds 5 ms (p99 245.8 ms), and means
    -- 127.8 ms on frames over 90 ms total against 1.5 ms on normal ones. It is
    -- the whole of the gap between the 37.4 ms median frame and the 45.1 ms
    -- mean frame -- and it had never been split. Four QPC reads per frame
    -- partition it five ways; gpResidMs is then a proof obligation, not a
    -- bucket. UNCONDITIONAL: no flag, so both arms of every future A/B print
    -- the same lines.
  , pfiTGpFence         :: !Int64   -- after rendererPrepareFrame (the fence wait)
  , pfiTGpTexQ          :: !Int64   -- after processTextureQueue + map-tile drain
  , pfiTGpBegin         :: !Int64   -- after beginFrame/clear/camera/terrain-dd
  , pfiTGpSky           :: !Int64   -- after setEnvironment/setSkyParams/setWaterParams
    -- [GPLT] S (lane-HPC 2026-11-25): three QPC reads that split the gpLightMs bracket (pfiTGpSky -> pfiT2) four
    -- ways, plus a count. UNCONDITIONAL (the V1-a pattern above). gpLtAttMs + gpLtLiveMs + gpLtJoinMs + gpLtSetMs
    -- == gpLightMs (all four are differences of the same stamps).
  , pfiTGpLtAtt         :: !Int64   -- after the ATTLIVE bind (tile A, gpLtAttMs)
  , pfiTGpLtLive        :: !Int64   -- after the avatar-rooted live positions are forced (tile B, gpLtLiveMs)
  , pfiTGpLtJoin        :: !Int64   -- after the join + nearest-64 select is forced (tile C, gpLtJoinMs); D = t2 - this
  , pfiGpLtAvLN         :: !Int     -- avatar-rooted lights sent to the live-position lookup this frame
  , pfiTMainSubmit      :: !Int64
  , pfiTPanelsStart     :: !Int64
  , pfiTPanelsDone      :: !Int64
  , pfiTSubmitDone      :: !Int64
  , pfiTHudDone         :: !Int64
  , pfiTEndFrame        :: !Int64
  , pfiT3               :: !Int64
  , pfiTFrameStart      :: !Int64
  , pfiTAfterPump       :: !Int64
  , pfiPrevFrameEnd     :: !Int64

    -- == SPIKE-ANATOMY brackets (2026-08-02, spikeanat branch).
    --
    -- Six new QPC reads per frame (~250 ns total, no allocation) that close
    -- the holes in the frame's wall-clock tiling. Before these, totalMs
    -- (t3-t0) minus every phase column left a 25-89 ms UNATTRIBUTED gap on
    -- the worst frames of the live club corpus, and that gap correlated
    -- positively with drawLoopMs and endFrameMs and negatively with every
    -- other phase — i.e. it lived in the drawLoop->endFrame corridor.
    --
    -- 'pfiTDlXform' / 'pfiTDlbRet' / 'pfiTKept0' / 'pfiTKept1' subdivide
    -- drawLoopMs; 'pfiTHudPass0' / 'pfiTHudPass1' bracket the REAL HUD
    -- render pass, which sits between tMainSubmit and tPanelsStart and was
    -- covered by no column at all (the column named hudMs is the block
    -- AFTER the panel submit — see the naming-inversion note at the
    -- 'runHudRender' call site).
  , pfiTDlXform         :: !Int64   -- end of avatar/eye transform-poke lanes
    -- [DLPSPLIT] 2026-11-19 (lane-HPC, DL-0 + DL-0b): nine QPC stamps inside dlPrep (tDlXform -> tBeforeCall), each
    -- the END of one leaf, so the ten leaves tile dlPrep edge to edge. Stamps only: no thunk is forced.
  , pfiTDlpCtx          :: !Int64   -- end of dlpCtx (emit ctx, sgRebuild arm)
  , pfiTDlpSets         :: !Int64   -- end of dlpSets (volPending, highlight, structural, walking-E, sticky)
  , pfiTDlpDelta        :: !Int64   -- end of dlpDelta (delta list + its default-off oracles)
  , pfiTDlpCensus       :: !Int64   -- end of dlpCensus
  , pfiTDlpTel          :: !Int64   -- end of dlpTel (probe, 2CV2, diag)
    -- [DLPSPLIT] DL-0b 2026-11-19: two more stamps split the old dlpTexPart into three leaves, so nine stamps
    -- now make ten leaves. dlpTexPart is prepareParticleFrame ONLY (pfiTDlpTexPart - pfiTDlpCloud).
  , pfiTDlpFailTex      :: !Int64   -- end of dlpFailTex (failed-texture snapshot)
  , pfiTDlpCloud        :: !Int64   -- end of dlpCloud (tickCloudSprite)
  , pfiTDlpTexPart      :: !Int64   -- end of dlpTexPart (prepareParticleFrame)
    -- [DLPSPLIT] DL-0b particle-prep census (perf-log builds only; 0 when OPENGIRL_PERF_LOG is unset).
  , pfiPpSrcN           :: !Int     -- prepared particle rows this frame
  , pfiPpPosedN         :: !Int     -- rows with a position
  , pfiPpMovedN         :: !Int     -- posed rows whose (position, pose) changed since last frame, by local ID
    -- [DL-1b] 2026-11-20 census (perf-log builds only; 0 otherwise).
  , pfiPpPendN          :: !Int     -- sprites pending on the last stable particle frame
  , pfiPpSnapPaid       :: !Int     -- 1 = the sprite requester was this frame's first getFrameSnapshots caller
  , pfiTDlpParent       :: !Int64   -- end of dlpParent (dlpArm = pfiTBeforeCall - this)
  , pfiTDlbRet          :: !Int64   -- runDrawLoopBody return (tPostLoop is INSIDE it)
  , pfiTKept0           :: !Int64   -- kept-visible touch pass start
  , pfiTKept1           :: !Int64   -- kept-visible touch pass end
    -- B1 / K-A (2026-08-12): the two halves of the kept-touch pass, accumulated ns
    -- INSIDE the tKept bracket. Sizing instrument -- both arms pay. Ships so this lane
    -- can never again be sized off the refuted 23/77 touch/warm split.
  , pfiKeptTouchNs      :: !Int64   -- TOUCH half (the K-A target)
  , pfiKeptWarmNs       :: !Int64   -- WARM-promote half (untouched by K-A)
    -- KTSPLIT (2026-08-18): the three-way split of the TOUCH half above. All three are
    -- 0 under OPENGIRL_KTSPLIT=0 (no QPC read is issued) and on frames where the half
    -- does not fire. 'pfiKtSetNs' is additionally 0 under OPENGIRL_KEPTSET_UNION=0,
    -- whose fold arm never builds the set -- see the gate at the bracket.
  , pfiKtListNs         :: !Int64   -- force the visible spine + soMeshID per element
  , pfiKtSetNs          :: !Int64   -- force the Set.fromList tree build
  , pfiKtUnionNs        :: !Int64   -- the two accumulator unions
  , pfiTHudPass0        :: !Int64   -- runHudRender start
  , pfiTHudPass1        :: !Int64   -- runHudRender end

    -- == Draw counts (per-frame).
  , pfiDrawCount        :: !Int
  , pfiSkinnedDrawCount :: !Int
  , pfiCulledCount      :: !Int

    -- == Cache-hit flags + fingerprints.
  , pfiDrawCacheHit     :: !Bool
  , pfiSgWalking        :: !Bool
  , pfiHudCacheHit      :: !Bool
  , pfiShouldRebuildUI  :: !Bool
  , pfiVisFP            :: !Word64
  , pfiCachedVisFP      :: !Word64
  , pfiCachedDrawDC     :: !Int
  , pfiCachedDrawSDC    :: !Int
  , pfiCachedDrawBuilt  :: !Bool   -- ^ Viewer.Frame.DrawCacheBuilt: the miss reason "0" (cache not built), not the counts
  , pfiHudFP            :: !Word64
  , pfiCachedHudFP      :: !Word64
  , pfiCachedHudDC      :: !Int

    -- == Texture pipeline (per-frame).
  , pfiPrevGpuUploads   :: !Word32
  , pfiGpuUploaded      :: !Word32

    -- == Misc per-frame.
  , pfiPaletteTime      :: !Int64
  , pfiUiCmdCount       :: !Int
  , pfiNearbyAll        :: !(Map.Map Word32 SceneObject)

    -- == Perf-arc attribution (2026-07-03). palMs sub-segment tick
    -- accumulators (QPC ticks, summed per frame in app/OpenGirl.hs around
    -- the moved-poke / skinWork / solve / push / re-home / mint blocks),
    -- the before-runDrawLoopBody stamp for the drawLoop split, and the
    -- per-frame avatar count (the scaling-curve x-axis).
  , pfiTBeforeCall      :: !Int64
  , pfiAvCount          :: !Int
  , pfiPalMovedTk       :: !Int64
  , pfiPalSkinATk       :: !Int64
  , pfiPalSolveTk       :: !Int64
  , pfiPalPushTk        :: !Int64
  , pfiPalRehomeTk      :: !Int64
  , pfiPalMintTk        :: !Int64
    -- PALPREP-FUSE (2026-07-11): the two big palMs slices the six palSeg segs
    -- above miss — the draw-cache gate/retention region (palGate) and the palette
    -- pre-pass region (palPrep, now a SINGLE fused O(visible) traversal). QPC ticks,
    -- END-appended to the CSV as palPrepMs,palGateMs so no existing column shifts.
  , pfiPalPrepTk        :: !Int64
  , pfiPalGateTk        :: !Int64
    -- feedBuild (t2→tMainSubmit) sub-segments: per-avatar engine feed loop,
    -- engineBuildSkinnedDrawsOwn FFI, built-mesh touch loop.
  , pfiFbFeedTk         :: !Int64
  , pfiFbBuildTk        :: !Int64
  , pfiFbTouchTk        :: !Int64
    -- feedBuild residue attribution (2026-07-04): names the previously-unnamed
    -- ~21 ms inside feedBuildMs. Non-rigged add-to-graph build (tBuild1-tBuild0),
    -- non-rigged mesh + sculpt/vol/gltf/facedata/nrSetDelta re-feed window
    -- (tRefeed1-tRefeed0), skinned add-to-graph FFI, and the terrain/water/poll
    -- submit tail. All QPC ticks; cache-miss-gated (0 on drawCacheHit frames).
  , pfiFbNrBuildTk      :: !Int64
  , pfiFbNrRefeedTk     :: !Int64
  , pfiFbAddGraphTk     :: !Int64
  , pfiFbSubmitTailTk   :: !Int64
    -- D5 (2026-07-04): the non-rigged retain-build MODE this frame == engine
    -- g_nrDeltaActive outcome. 0=cache-hit skip (whole block skipped), 1=delta
    -- (armed or non-empty: the fix's win path), 2=resync (full snapshot walk).
    -- END-APPENDED to the CSV (after otherMs) so existing column indices don't shift.
  , pfiFbNrMode         :: !Int

    -- == Eviction sub-attribution (2026-07-03, 30fps rung 1). Per-frame QPC tick
    -- deltas from Viewer.Frame.MeshEviction.takeEvictionTimers (read+zeroed each
    -- frame in main): distance-protect scan, whole eviction-policy pass, LOD
    -- reconcile, closeSelf fixpoint. 0 on odd (non-eviction) frames; lodRecon +
    -- closeSelf are also 0 on reconcile-throttled even frames.
  , pfiEvDistProtTk     :: !Int64
  , pfiEvEvictPassTk    :: !Int64
  , pfiEvLodReconTk     :: !Int64
  , pfiEvCloseSelfTk    :: !Int64
    -- == Eviction-pass CONTIGUOUS TILING (2026-07-04, 30fps rung 1). Wave-B QPC tick
    -- deltas from takeEvictionTimers that tile the whole runMeshEvictionPolicy pass:
    -- visSet+distProt+frustFfi+touch+protAsm+lodPres+other = evictPass (exact). closeSelf
    -- + lodRecon (above) are sub-slices of lodPres; evictSweep is a sub-slice of other.
    -- 0 on odd (non-eviction) frames.
  , pfiEvVisSetTk       :: !Int64
  , pfiEvFrustFfiTk     :: !Int64
  , pfiEvTouchTk        :: !Int64
  , pfiEvProtAsmTk      :: !Int64
  , pfiEvLodPresTk      :: !Int64
  , pfiEvEvictSweepTk   :: !Int64
  , pfiEvOtherTk        :: !Int64
    -- == V1-d: the six call-order stretches of otherMs (board 4.1 row V1-d,
    -- bar P5). They tile evReconEnd->epTEnd exactly, so the CSV's otherMs
    -- column becomes the RESIDUAL after them and must read ~0. Note
    -- evictSweepMs is a sub-slice of evOthTier12 and is NEVER added to the sum.
  , pfiEvOthPreRefitTk  :: !Int64
  , pfiEvOthRefitTk     :: !Int64
  , pfiEvOthTel120Tk    :: !Int64
  , pfiEvOthTier12Tk    :: !Int64
  , pfiEvOthTel60Tk     :: !Int64
  , pfiEvOthTailTk      :: !Int64
    -- == PALSOLVE-MT Amdahl micro-split (2026-07-11 threading arc). Per-frame span
    -- times in MILLISECONDS (already converted engine-side; read via
    -- AUS.takePalSolveAmdahl in main, mirroring the eviction-timer take): math
    -- (select+eval+solve), feedCopy (FeedAvatar input copy), gather (push). END-appended
    -- to the CSV after fbNrMode so existing column indices never shift. The design §2.6
    -- ship-gate falsifier: ship iff median(palSolveMathMs) >= 0.5*median(palPushMs); if
    -- palSolveCopyMs dominates, the real lever is feed-copy reduction, not threading.
  , pfiPalSolveMathMs   :: !Double
  , pfiPalSolveCopyMs   :: !Double
  , pfiPalSolveGatherMs :: !Double
    -- WORKER-WIDENING Inc-0 (2026-07-11): SDB worker buildBundle wall time (ms) and
    -- the consumed bundle's age (frameCount - rbFrameStamp; 0 when no bundle drove
    -- this frame). END-appended to the CSV after palGateMs so no existing column
    -- index shifts. workerMs vs render totalMs is the §3 split-trigger metric;
    -- bundleAge>1 is the staleness tripwire (per-fold fallback + [DBUF-AGE]).
  , pfiWorkerMs         :: !Double
  , pfiBundleAge        :: !Int
  , pfiDrawCacheCauseMask :: !Word32
    -- == EVICTSPLIT (2026-08-17) — LEVEL 2 of the eviction pass.
    -- Prereg: _EVICTSPLIT_PREREG_2026-08-17.md. Read via ME.takeEvictSplit in main,
    -- same every-frame read-and-zero discipline as takeEvictionTimers, so odd
    -- (non-eviction) frames report 0 instead of repeating the last even frame.
    --
    -- The level-1 tiling (visSet..other, cols 100-111 + the six V1-d stretches) already
    -- closes. These fourteen open the FOUR ROWS THAT CARRY 83 % OF THE PASS and were
    -- still opaque on a default leg: protAsm (fully opaque), lodPres (closeSelf is a
    -- three-thing bracket), evOthRefit (refitT1/T2/T3 are PROFILE2-gated, never in CSV),
    -- evOthTier12 (tT1/tT2 were print-only on the mod-600 [EVICT-OTHER] line).
    --
    -- Tiling obligations (bar P1, median residual < 5 % of the parent):
    --   protAsmMs     ==  paStat + paPub + paFull + paDist + visUnion(fire-gate arm) + rest
    --   lodPresMs     ==  lpGate + lpSelf + lpSpine + lpBudget + lodReconMs
    --   closeSelfMs   ==  lpSelf + lpSpine + lpBudget          (exact, by construction)
    --   evOthRefitMs  ==  rfPrep + rfPass + rest
    --   evOthTier12Ms ==  t12Grace + t12T1 + t12T2 + t12Dr     (exact, by construction)
    -- evictSweepMs stays a SUB-SLICE of t12T1/t12T2 and is NEVER added to any sum.
    --
    -- ⚠ Two of these are bounded by a force the instrument ADDS (evLpSpineMs,
    -- evRfPrepMs) — cost MOVES between sibling leaves, never into or out of the parent.
    -- Full caveat at the in-source sites in MeshEviction.hs and in prereg §2.
    -- All 0 under OPENGIRL_EVICTSPLIT=0 (no QPC read is issued).
  , pfiEvPaStatTk       :: !Int64
  , pfiEvPaPubTk        :: !Int64
  , pfiEvPaFullTk       :: !Int64
  , pfiEvPaDistTk       :: !Int64
  , pfiEvLpGateTk       :: !Int64
  , pfiEvLpSelfTk       :: !Int64
  , pfiEvLpSpineTk      :: !Int64
  , pfiEvLpBudgetTk     :: !Int64
  , pfiEvRfPrepTk       :: !Int64
  , pfiEvRfPassTk       :: !Int64
  , pfiEvT12GraceTk     :: !Int64
  , pfiEvT12T1Tk        :: !Int64
  , pfiEvT12T2Tk        :: !Int64
  , pfiEvT12DrTk        :: !Int64
    -- The do-nothing ratio: entries the pass ENUMERATED vs entries it ACTED ON.
    -- evActN/evExamN is what picks between the successor design's Step-2 forks.
    -- NOTE the known asymmetry, stated rather than estimated away: the eviction tiers
    -- contribute to evActN (meshes evicted) but NOT to evExamN — evictOldest's LRU
    -- heap walk happens engine-side and is not enumerable from Haskell.
  , pfiEvExamN          :: !Int
  , pfiEvActN           :: !Int
    -- The largest LEAF span of this pass and its stable leaf id (ME.evSplitLeafName).
    -- A mean-only table hides a pass whose mass moved somewhere else.
  , pfiEvWorstTk        :: !Int64
  , pfiEvWorstId        :: !Int
    -- visUnionMs: the 9-way visible-history union force. PRE-EXISTING measurement
    -- ([PROTECT-MARGIN]'s visUnion/visRest split) that never had a column. It is
    -- charged to visSetMs when OPENGIRL_EVICT_FIREGATE=0 and to protAsmMs when the
    -- fire gate is ON (default) -- so protAsm's tiling is
    -- paStat+paPub+paFull+paDist+visUnion+rest, and without this column the residual
    -- reads ~76 % for a bookkeeping reason.
  , pfiEvVisUnionTk     :: !Int64
    -- runLODReconcile's own do-nothing pair: unique in-frustum meshes WALKED vs
    -- LOD swaps DISPATCHED, this pass. 0 on a throttled pass.
  , pfiEvLodExamN       :: !Int
  , pfiEvLodDispN       :: !Int
    -- == DLBSPLIT (2026-08-17) — LEVEL 2 of 'dlbLoopMs', main's #1 addressable row.
    -- Prereg: _DLBSPLIT_PREREG_2026-08-17.md. Read via DLB.takeDlbSplit in main, same
    -- every-frame read-and-zero discipline as takeEvictSplit.
    --
    -- ⚠ dlbLoopMs was 0 % TILED before this. The neighbouring dl* columns are its
    -- SIBLINGS, not its children: drawLoopMs = dlXform + dlPrep + dlbLoop + dlPostLoop
    -- + dlMid + dlKept + dlEnd (see :1374 below). These 20 leaves are its first
    -- interior partition; ids and order match 'DLB.dlSplitLeafName' (1-based).
    --
    -- The three phase residuals (dlPreRest / dlLoopRest / dlTailRest) are computed by
    -- SUBTRACTION from their phase spans, so the 20 leaves tile the function's own
    -- span exactly and 'dlsResidMs' below measures only the call boundary.
    -- All 0 under OPENGIRL_DLBSPLIT=0 (no QPC read is issued).
  , pfiDlsLeafTk        :: ![Int64]  -- ^ 20 leaf spans, leaf-id order
  , pfiDlsCntN          :: ![Int64]  -- ^ obj, skipNR, av, avRet, prim, fol, dc, sdc, visN
  , pfiDlsWorstTk       :: !Int64
  , pfiDlsWorstId       :: !Int
    -- == PRIMACTED (2026-08-18, _PRIMACTED_PREREG_2026-08-18.md) — the nine "acted"-vs-
    -- "wasted" counters that partition 'dlsPrimN' (objects entering dispatchPrim) by
    -- whether each produced a NEW/CHANGED durable side-effect or reproduced cached state.
    -- Order: actVol, missVol, wstVol, wstSculpt, actClass, wstNoMesh, actRig, rigStub,
    -- wstHeldRig. Emitted END-APPENDED after snResidMs so no existing column index shifts.
    -- All 0 under OPENGIRL_DLBSPLIT=0. Trigger co-occurrence: read against the pre-existing
    -- per-frame 'dcFireMask' column on the SAME row (R38).
  , pfiDlsActN          :: ![Int64]  -- ^ actVol,missVol,wstVol,wstSculpt,actClass,wstNoMesh,actRig,rigStub,wstHeldRig
    -- PRIMSPLIT rung 0b (2026-09-04, BoxName draw-loop lane): the three interior spans of the
    -- prim slot — per-object hydrate, the Just-h pre-branch block, the rigged stub. QPC
    -- ticks; END-appended as dlsPrimHydMs,dlsPrimPreMs,dlsPrimStubMs after the palPrep suffix.
    -- RIGLEAN (rung 1) appends a fourth, dlsPrimLeanRdMs: the lean slot read inside the stub.
  , pfiDlsPrimSplitTk   :: ![Int64]  -- ^ hydrate, preBranch, stub, leanRead
    -- == PALRHSPLIT (2026-08-18) — the interior of 'palRehomeMs'.
    -- Prereg: _PALREHOME_PREREG_2026-08-18.md. Read via 'PE.takePalRhSplit' in
    -- main, same every-frame read-and-zero discipline as takeDlbSplit.
    --
    -- ⚠ READ palRehomeMs's MEAN AS A LIE OF SHAPE. Measured on four banked legs
    -- before this split existed: p50 = 0.001 ms (the 2026-07-05 quiesce gate
    -- skips ~89 % of frames) and the ~11 % that walk pay a p50 of 12 ms / p90 of
    -- 18 ms of serial hs-render time, 305 ms worst seen. The board's "2.06 ms
    -- steady" is a mean over that bimodal split and never happens on any frame.
    -- Aggregate these columns CONDITIONED ON prCause, never pooled.
    --
    -- The seven leaves tile palRehomeMs exactly: prRest is a RESIDUAL by
    -- subtraction (signed — a negative value means double-counted brackets, a
    -- defect to see rather than a number to clamp), and it is the pure-lookup
    -- enumeration leaf. prSpineMs is bounded by a force the instrument ADDS
    -- (same class as evLpSpineMs / dlRdySig): cost MOVES between sibling leaves,
    -- never into or out of the parent.
    -- All 0 under OPENGIRL_PALRHSPLIT=0 (no QPC read is issued).
  , pfiPrLeafTk         :: ![Int64]  -- ^ 7 leaf spans, leaf-id order (PE.palRhLeafName)
  , pfiPrCntN           :: ![Int64]  -- ^ examN, meshN, invN, ovN
    -- ^ Why this frame walked — the five disjuncts at the call site, distinguished
    -- for the first time. 0 = cadence gate closed, 1 = quiesce skip, 2 = not
    -- lastClean (the self-sustaining one), 3 = struct-gen bump, 4 = snapshot-size
    -- change, 5 = prevVisibleUploads>0, 6 = mod-64 safety, 7 = frameCount<600,
    -- 8 = quiesce gate disabled. Only 13 % of walks are id 6.
  , pfiPrCauseId        :: !Int
  , pfiPrWorstTk        :: !Int64
  , pfiPrWorstId        :: !Int
    -- == SCENESPLIT (2026-08-18) — the interior of 'sceneMs', main's #1 row on the
    -- re-based BoxName bench (14.812 ms/frame = 30.4 % of the frame,
    -- '_DLBFIX_RESULT_2026-08-18.md' §8.1). Prereg: '_SCENESPLIT_PREREG_2026-08-18.md'.
    --
    -- ⚠ THESE ARE NOT NEW PROBES. @app\/OpenGirl.hs@ has read all fifteen of the
    -- underlying QueryPerformanceCounter ticks every frame, on the shipping path, since
    -- the @[SCENEPROF]@\/@[SCENETAIL]@ profiler went default-ON (:5415). What it did with
    -- them was print a 60-FRAME MEAN to stdout — which the code itself says at :12395
    -- "dilutes a lone ~700 ms sceneMs frame", i.e. averages away exactly the tail frames
    -- the burst question is about, and which cannot be joined to the per-frame CSV that
    -- defines them. This block is PLUMBING, not probing: zero added QPC reads, zero added
    -- forced thunks.
    --
    -- 'pfiScLeafTk' TILES 'sceneMs' exactly — the eleven are edge differences of a
    -- monotone tick chain, so 'scResidMs' (emitted last) is a PROOF OBLIGATION, not a
    -- bucket. Under @OPENGIRL_SCENE_PROFILE=0@ every tick is 0 and 'scResidMs' reads
    -- exactly 'sceneMs' — a loud self-announcing tell that the leg ran with the profiler
    -- off, deliberately preferred over eleven silent zeros.
    --
    -- ⚠ ATTRIBUTION CAVEAT, stated where a reader of the columns will hit it: on the
    -- DEFAULT leg the profiler's P3\/P4\/P5 forcing blocks are OFF (they ride
    -- @OPENGIRL_SCENE_PROFILE_OLDPATH=1@), so the resolve\/cull\/sort boundaries are
    -- laziness-skewed. OpenGirl.hs:9948 records the direction: unprofiled, the @sortOn@
    -- is demanded at the @evaluate (length visible)@ just before @tScene@ — which sits
    -- AFTER the leaf-10 edge — so deferred sort\/cull demand lands in LEAF 11
    -- (@scDiagMs@). Leaf 11 is an upper bound on "diagnostics" and mass must not be
    -- attributed to diagnostics on its strength alone. The TILING is unaffected by the
    -- skew, which is why the tiling is what the bars are judged on.
  , pfiScLeafTk         :: ![Int64]  -- ^ 11 leaf spans, leaf-id order ('scSplitLeafName')
  , pfiScEvTk           :: ![Int64]  -- ^ 4 CHILDREN of leaf 9: defer, mesh, host, occl
  , pfiScCntN           :: ![Int]    -- ^ nearbyN, primN, cullN, visN, resolveCacheHit(0\/1)
  , pfiScSnapUs         :: !Double   -- ^ ⚠ SIBLING, NOT A CHILD: the C++ scene snapshot,
                                     --   which runs BEFORE t0 and is OUTSIDE sceneMs.
    -- == FRUSTFFISPLIT (2026-08-18) — the interior of 'frustFfiMs', the one Wave-B
    -- eviction tile never split and the carrier of FOUR OF THE FIVE WORST PASSES
    -- measured on 2026-08-18 (64–117 ms, '_EVICTMECH_RESULT_2026-08-18.md' §4).
    -- Prereg: '_FRUSTFFISPLIT_PREREG_2026-08-18.md'. Read via 'ME.takeFrustSplit' in
    -- main, same every-frame read-and-zero discipline as 'takeEvictSplit'.
    --
    -- ⚠ READ THE PARENT'S MEAN AS A LIE OF SHAPE. Measured on @_leg_emA0@ before this
    -- split existed, over 1,755 firing passes: __93.05 % cost < 5 µs__, __ZERO land
    -- between 0.1 ms and 5 ms__, 6.6 % cost ≥ 5 ms and four exceed 60 ms. The 0.938 ms
    -- mean is a number no pass ever pays. Aggregate these columns CONDITIONED ON
    -- @ffPath@ (0 = the B-flip freeze, 1 = the B-flip query frame), never pooled.
    --
    -- ⭐ Under the B-flip (default-ON) Haskell runs NO frustum walk and NO query ccall
    -- here — the engine walks inside @…add_to_graph@, a different phase — and every
    -- ccall reachable in this bracket is a lock-free memcpy or plain read. So an
    -- "engine-side query" component of this parent is ZERO BY CONSTRUCTION, and
    -- @ffCycK@ (retired cycles on hs-render across the bracket) is what separates the
    -- only two remaining explanations: walking, or not running.
    --
    -- The eight leaves TILE 'frustFfiMs' exactly (edge differences of one monotone
    -- tick chain), so @ffResidMs@ is a PROOF OBLIGATION emitted last, not a bucket.
    -- The four children are components of leaves 3 and 4 (FFI-proper vs marshal) and
    -- must NEVER be summed into the eight.
    --
    -- ⚠ ATTRIBUTION CAVEAT: @frustumLidsForFold@ is left at WHNF on purpose (the
    -- instrument adds no force), so the @IntSet.toList@ + @map@ cost is charged to
    -- LEAF 6 (@ffFpMs@), not leaf 5. Leaf 6 is an upper bound on the fp fold; leaf 5
    -- a lower bound on set maintenance.
    --
    -- All 0 under @OPENGIRL_FRUSTSPLIT=0@ (no QPC read is issued), in which case
    -- @ffResidMs@ reads exactly @frustFfiMs@ — a loud self-announcing tell that the
    -- leg ran with the instrument off, preferred over eight silent zeros.
  , pfiFrsLeafTk        :: ![Int64]  -- ^ 8 leaf spans, leaf-id order ('ME.frsSplitLeafName')
  , pfiFrsChildTk       :: ![Int64]  -- ^ drCall, drPeek, mbCall, mbPeek (components of 3 and 4)
  , pfiFrsCntN          :: ![Int]    -- ^ callsN, entN, leftN, membN, fpN, fullN, path
  , pfiFrsCyc           :: !Int64    -- ^ retired hs-render cycles across the whole bracket
    -- == SNAPSPLIT (2026-08-18) — the interior of 'meshSnapMs'
    --
    -- Prereg: '_SNAPSPLIT_PREREG_2026-08-18.md'. Read via 'SS.takeSnapSplit' in main,
    -- same every-frame read-and-zero discipline as 'takeFrustSplit'.
    --
    -- ⭐ WHY THIS ONE. @meshSnapMs@ is the LARGEST tail multiplier on both boxes —
    -- ×29.2 on BoxName (0.78 ms non-tail vs 22.54 ms on @>150 ms@ CPU-attributed
    -- frames, '_ADMITMETER_RESULT_2026-08-18.md' §5), ×19.4 on main ('_DLBFIX'),
    -- 16.3 % of main's tail mass (queue R31) — and the last of the five arrival
    -- consumers to be split.
    --
    -- ⚠ THE AMBIGUITY THESE COLUMNS EXIST TO REMOVE. The bracket holds TWO different
    -- workloads that fire on the SAME frames: a STAGING DRAIN sized by arrival volume
    -- (leaves 2–4) and an @O(resident meshes)@ INVENTORY WALK sized by the retained
    -- set (leaves 6–7). They are correlated BY CONSTRUCTION — an arrival bumps
    -- @c_mesh_inventory_gen@, which is exactly what defeats the walk's memo — so every
    -- arrival frame pays both, and before these columns no number could say which one
    -- the 22.5 ms was. Their fixes are OPPOSITE: pacing\/chunking intake for the drain,
    -- not re-deriving an unchanged answer for the walk.
    --
    -- The eight leaves TILE 'meshSnapMs' exactly (edge differences of one monotone tick
    -- chain with carry-forward), so @snResidMs@ is a PROOF OBLIGATION emitted last, not
    -- a bucket. The two children are components of LEAF 3 and must NEVER be summed into
    -- the eight; @snLoopMs - snItemsMs - snReqMs@ is the lazy nearest-first sort plus
    -- list production, recovered as a residual.
    --
    -- ⚠ ATTRIBUTION CAVEAT: @drainedSorted@ is left lazy on purpose (the instrument adds
    -- no force), so the @sortOn@ cost is charged to LEAF 3, not to a leaf of its own.
    --
    -- ⚠ @snDeferN@ IS A CONFOUND DETECTOR, not decoration. @OPENGIRL_MESHDRAIN_BUDGET_MS@
    -- defaults to 50 ms and the check is per item, so a binding budget MANUFACTURES a
    -- "linear in items" reading by truncating the loop. A non-zero @snDeferN@ on tail
    -- frames invalidates a volume verdict.
    --
    -- All 0 under @OPENGIRL_SNAPSPLIT=0@ (no QPC read is issued), in which case
    -- @snResidMs@ reads exactly @meshSnapMs@ — the same loud self-announcing tell.
  , pfiSnLeafTk         :: ![Int64]  -- ^ 8 leaf spans, leaf-id order ('SS.snSplitLeafName')
  , pfiSnChildTk        :: ![Int64]  -- ^ itemsTk, reqTk (components of leaf 3)
  , pfiSnCntN           :: ![Int64]  -- ^ depthN, drainN, decN, deferN, okN, bytes, keysN, hotN, memoHit
  , pfiSnWorstTk        :: !Int64    -- ^ worst single DECODED item this frame
  , pfiSnWorstBytes     :: !Int64    -- ^ that item's staged bytes

    -- == CAMERA PATH (Mission 45, 2026-08-24) — 7 columns, UNCONDITIONAL
    --
    -- The 386-column header had NO record of where the camera was looking. That
    -- is a gap independent of this mission: every perf comparison in the corpus
    -- rests on the unstated assumption that two arms looked at the same thing,
    -- and until now nothing in the artifact could confirm it. These columns make
    -- that assumption checkable after the fact on any leg, including legs that
    -- never arm the stress driver.
    --
    -- They are also the determinism bar's instrument: same seed twice must give
    -- byte-identical camera columns, and unset must give columns bit-identical
    -- to the pre-mission behavior (bars 1 and 3).
    --
    -- PIN CLASS: FREE. POD in, POD out. Every value here is ALREADY FORCED on
    -- the render thread earlier in the same frame — @cam@ for the view matrix,
    -- @actualCamEng@ for the camera upload. No new 'queryPerformanceCounter'
    -- read, no new bracket, no thunk forced that the frame does not already
    -- force. No node changes class or lane; @SE_max@ unaffected.
    --
    -- UNCONDITIONAL (no flag) per the ship rule, and because an instrument both
    -- arms of an A/B carry identically cannot bias that A/B.
  , pfiCamYaw           :: !Float    -- ^ degrees, engine space
  , pfiCamPitch         :: !Float    -- ^ degrees
  , pfiCamDist          :: !Float    -- ^ orbit distance, meters
  , pfiCamEye           :: !(Float, Float, Float)  -- ^ world-space eye position
  , pfiCamStressSeg     :: !Int      -- ^ 'Viewer.CamStress.segKindCode'; 0 = driver unarmed
  , pfiCamDollyM        :: !Float
    -- ^ Signed dolly displacement this frame, METERS along the horizontal view
    -- heading. 0 when no dolly. Emitted rather than derived so the analyzer can
    -- bin the 0.1 %-low frames by dolly phase without reconstructing the wave.
  , pfiCamGndY          :: !Float
    -- ^ 2026-09-14 ground-parallel bench camera. World height of the GROUND
    -- under the bench driver's planned eye (region heightmap where LayerData has
    -- delivered it, floored at the crowd's standing plane), 0 when no bench
    -- camera driver is armed. @camEyeY - camGndY@ is the acceptance metric the
    -- owner's ruling turned into a number: the eye must never go below ground.
    -- Emitted rather than recomputed because the analyzer has no heightmap.
    -- == PALPREP-LEAVES (2026-09-04) — the interior of the WORKER-PATH palPrep merge
    -- (OpenGirl.hs `Just pp ->` arm). Five leaves tile tPrep0..tPrep1 on a worker frame:
    -- resid (sticky-held residue fold + uncached findAvatarParent), d2 (d2/budget pass +
    -- the banged reverses), cache (STEP-3 render parent-cache union of ppInsRev), force
    -- (STEP-4 evaluate), tail (post-case: [PALPREP-W]/pgen mod-240 instruments, budget,
    -- the IORef news). All 0 on a fallback (non-worker) frame except tail. Counts: heldN
    -- (sticky rows the residue fold walked), insN (worker cache misses merged), rootsN.
    -- ⚠ 'resid' is bounded by a force the instrument ADDS ('evaluate mU'): cost MOVES
    -- from the d2 leaf's bangs into resid, never into or out of the parent.
    -- END-APPENDED after the VramFill suffix so no existing column index shifts.
    -- PALGATE-LEAVES (R4, 2026-09-14): the six call-order spans that tile
    -- 'pfiPalGateTk' exactly — pre, drain, mid, still, vis, up (QPC ticks) —
    -- plus the count of objects the retained-still pre-pass CLEARED this frame.
    -- palGateMs is 87 % of palMs on BoxName STEADY and owns the whole palMs
    -- tail, but it is an 850-line bracket; these name the owner inside it.
  , pfiPgLeafTk         :: ![Int64]  -- ^ pre, drain, mid, still, vis, up (QPC ticks)
  , pfiPgStillN         :: !Int      -- ^ objects cleared by the goPre pre-pass
    -- PGDRAIN-LEAVES (R4 level 2, 2026-09-14): the seven call-order spans that
    -- tile the pgDrain leaf exactly -- swap, evd, gltf, skMat, jfix, poll, tex.
    -- Level 1 measured pgDrain at 96.4 % of palGateMs and 99.4 % of its tail;
    -- these name the CALL inside it.
  , pfiPgdLeafTk        :: ![Int64]  -- ^ swap, evd, gltf, skMat, jfix, poll, tex
  , pfiPpLeafTk         :: ![Int64]  -- ^ resid, d2, cache, force, tail (QPC ticks)
  , pfiPpCntN           :: ![Int]    -- ^ heldN, insN, rootsN

    -- == RUNG 0 (2026-09-21, dC): per-stage pipeline profile. APPEND-ONLY, LAST.
    -- Only the two numbers that are NOT derivable from stamps already in this record live here:
    -- the SDB input change count (published from the terse drain, which is out of scope at the
    -- trace site) and the draw-build reuse count (the draw-cache hits).
  , pfiPipeSdbChg       :: !Int      -- ^ |terseMoved| this frame
  , pfiPipeBuildSame    :: !Int      -- ^ drawCacheCount + drawCacheSkinned (draws reused, not rebuilt)
  }

-- | Stable leaf ids for the SCENESPLIT partition of @sceneMs@ (1-based, matching the
-- emission order of 'pfiScLeafTk' and the @scWorstId@ column). Same convention as
-- @DLB.dlSplitLeafName@.
--
-- The eleven tile @sceneMs@. The four @scEv*@ children of leaf 9 are NOT in this table
-- and must never be summed into the eleven.
scSplitLeafName :: Int -> String
scSplitLeafName i = case i of
  1  -> "sound"     -- t0      -> spT2     sound update
  2  -> "resolve"   -- spT2    -> spT3     transform resolve (C++ FramePrep on fast path)
  3  -> "cull"      -- spT3    -> spT4     frustum cull / cpp-cull select
  4  -> "sort"      -- spT4    -> spT5     distance sort
  5  -> "stamp"     -- spT5    -> spTailA  visible-texture LRU stamp build + FFI (mod-8)
  6  -> "hover"     -- spTailA -> spTailB  annot harness, hover-pick, env-outline
  7  -> "oracle"    -- spTailB -> spTailC  NetCap marker, geom-oracle, replay drive
  8  -> "postTP"    -- spTailC -> spTailD  post-TP timed events, login-snapshot check
  9  -> "evict"     -- spTailD -> spTailE  deferred destroys, mesh-evict policy, occlusion
  10 -> "picks"     -- spTailE -> spTailF  TP clears, queues, periodics, autoTP, picks
  11 -> "diag"      -- spTailF -> tScene   periodic prints, final force (see caveat above)
  _  -> "leaf" ++ show i
{-# INLINE scSplitLeafName #-}

-- ---------------------------------------------------------------------------
-- Trace-open entry point
-- ---------------------------------------------------------------------------

-- | Gated open of the per-frame CSV trace file. Idempotent within a
-- cycle: if the handle is already open ('Just'), this is a no-op.
-- Otherwise, when the perf-log env gate is enabled + the frame number
-- reaches the configured gate frame, opens the trace file in append
-- mode, writes the wide column header, resets 'ptTraceFrameRef' to 0,
-- and snapshots RTSStats as the baseline for the 9000-frame GC summary.
--
-- Verbatim from @app\/OpenGirl.hs:5522-5546@, except for the rung-0
-- hardening described below.
--
-- == RUNG-0 hardening (2026-07-26, BoxName) — 3 of 4 arms lost to this writer
--
-- 1. /Shared fixed path./ Every run opened the same @perf_trace_\<dd\>m.csv@
--    'AppendMode', so two viewers interleaved into one file (90k rows, 11
--    headers, 996 backwards frame steps) and the driver had to @rm@ a shared
--    name between arms. Now: 'OPENGIRL_PERF_LOG_PATH', else the first FREE
--    @perf_trace_\<dd\>m[_k].csv@, 'WriteMode'. The 9000-frame cycle reopens
--    the same per-run path so one run still yields one file.
--
-- 2. /Silent open failure./ Unguarded; now 'try' + LOUD + retried next frame.
--
-- 3. ★ /Silent write failure — what actually cost the arms./ One arm wrote
--    181 rows then stopped while the process ran ~5900 more frames.
--    @[TEX-PROGRESS]@ (top of 'runPerfTrace') kept printing, the CSV ended
--    cleanly on a flush boundary, and the missing rows were nowhere on disk.
--    The handle only becomes 'Nothing' at @tf == 9000@, so it was still
--    'Just': the write block ran every frame and produced zero bytes,
--    silently, forever. Now 'try'-wrapped; a failure closes the handle so the
--    next frame re-opens — self-heal instead of wedge.
--
-- ⚠ @[TRACE-HB]@ reports **on-disk bytes** ('getFileSize'), never the row
-- counter — that counter is incremented by the path that failed above, so a
-- heartbeat built on it would have called the dead arm healthy to frame 6180.
-- A witness that shares the failing path is not a witness. (Catch: C\/.)
--
-- ⚠ Deliberately NOT gated on @diagOn@. Three gated-witness failures in two
-- days (@[HEALTH]@, @[F…]@, a process-census zero). An absent conditional
-- witness means nothing, and fails toward false-positive corruption — the
-- expensive direction. **Do not gate this for tidiness.**
runPerfTraceOpen :: PerfTraceCtx -> PerfTraceOpenInputs -> IO ()
runPerfTraceOpen ctx@PerfTraceCtx{..} PerfTraceOpenInputs{..} = do
  -- [PERFCSV-OFFTHREAD]: the writer thread reports an open failure / write failure / stall
  -- here, and this frame re-opens exactly as the in-thread code did on the same event.
  when ptPerfLogEnabled $ do
    rq <- PCW.takeResetRequest
    when (rq /= PCW.NoReset) $ do
      writeIORef ptTraceHandleRef Nothing
      -- FreshFile: force a fresh filename (the old stall self-heal). RetryOpen keeps the path.
      when (rq == PCW.FreshFile) $ writeIORef ptTracePathRef ""
      -- Re-open no sooner than 60 frames on: a persistent failure then costs one
      -- "[TRACE] Started" + "[TRACE] OPEN FAILED" pair per ~1 s (the old print limit), not one per frame.
      writeIORef reopenHoldRef $! ptoFrameCount + 60
  mh <- readIORef ptTraceHandleRef
  hold <- readIORef reopenHoldRef
  when (ptPerfLogEnabled && ptoFrameCount >= ptTraceGateFrame && isNothing mh && ptoFrameCount >= hold) $ do
    drawDist <- readIORef ptDrawDistRef
    prevPath <- readIORef ptTracePathRef
    -- Item (a)+(b), 2026-07-25 (BoxName-consumer-sweep). The old form was a FIXED
    -- ABSOLUTE PATH opened in AppendMode and keyed only by draw distance:
    --     "LocalDir/perf_trace_" ++ show dd ++ "m.csv"   -- AppendMode
    -- so every worktree and every run.bat launch appended into the same handful
    -- of files. A 92 MB perf_trace_128m.csv on this box turned out to be SIXTEEN
    -- concatenated runs, only separable by splitting on repeated header lines --
    -- and any per-run statistic taken without splitting was meaningless.
    -- Now: one file per run, WriteMode, named by tree+binary+time, with a
    -- provenance stamp as line 1 so a stray CSV can always be traced home.
    --
    -- MERGE-TRAIN NOTE (2026-07-26): this is the FUSION of consumer-sweep's
    -- naming/provenance with BoxName-tracewriter's open-hardening. Neither was
    -- dropped, and they are complementary:
    --   * consumer-sweep owns the NAME (tree+binary+UTC+dd) and the [PROV] stamp.
    --   * tracewriter owns the 'try'-guarded open with a loud non-fatal retry
    --     (the delete-pending failure that silently cost whole control arms),
    --     the 'prevPath' reopen, and 'OPENGIRL_PERF_LOG_PATH'.
    -- The 'prevPath' reopen additionally closes consumer-sweep's own documented
    -- gap that the docs say "one CSV per run" while 'runPerfTraceOpen' refires
    -- every 9000 frames: the cycle now re-opens THIS run's file in AppendMode
    -- instead of minting a second timestamped file, so a >9000-frame leg is one
    -- CSV and the '-Since' harvest can no longer analyse only its last window.
    PerfProvenance{..} <- readIORef perfProvRef
    utc <- formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" <$> getCurrentTime
    let dd     = show (round drawDist :: Int)
        -- Degrade to a legible marker, not a truncated word: an unresolved git
        -- probe used to render the filename as "perf_unavaila_..." which reads
        -- like a sha and isn't one. Fail visible, per the MISSING rule.
        sha8 s | s == "unavailable" || s == "unknown" || null s = "noprov"
               | otherwise                                      = take 8 s
    -- A reopen inside the same process (the 9000-frame cycle) appends to
    -- the path this run already owns; a first open mints a fresh one.
    (fname, mode) <-
      if not (null prevPath)
        then pure (prevPath, AppendMode)
        else do
          mEnvPath <- lookupEnv "OPENGIRL_PERF_LOG_PATH"
          case mEnvPath of
            Just p | not (null p) -> pure (p, WriteMode)
            _ -> do
              -- Never let provenance/dir-creation fail a run.
              _ <- (try (createDirectoryIfMissing True ppOutDir)
                      :: IO (Either SomeException ()))
              p <- pickFreeTracePath
                     (ppOutDir </> ("perf_" ++ sha8 ppGitSha ++ "_"
                                    ++ sha8 ppExeSha ++ "_" ++ utc))
                     ("_dd" ++ dd ++ ".csv")
              pure (p, WriteMode)
    -- [PERFCSV-OFFTHREAD]: the open itself runs on the writer thread. A failure
    -- there is still LOUD ("[TRACE] OPEN FAILED", ~1/s) and still NOT fatal: it
    -- posts a reset request that the next frame's runPerfTraceOpen acts on (top),
    -- so the retry cadence is the old one (every frame).
    sink <- PCW.csvOpen fname mode
    -- Stamp line 1 only on a FRESH file. An AppendMode reopen is the same
    -- run continuing, and a second [PROV] line mid-file would make the
    -- stamp look like a run boundary to anything that greps for it.
    -- [PROV-AT-ROW]: the stamp is BUILT at the first row (provStampLine via openedTrace), not here.
    openedTrace ctx sink fname ptoSkinnedDrawCount
      (if mode == WriteMode then Just (provStampLine ctx dd utc) else Nothing)
{-# INLINE runPerfTraceOpen #-}

-- | Body of a successful trace open: header, counter reset, GC baseline.
-- Split out of 'runPerfTraceOpen' only so the 'try' above stays narrow
-- (wrapping the whole block would swallow real bugs in the body).
openedTrace :: PerfTraceCtx -> PCW.TraceSink -> FilePath -> Int -> Maybe (IO String) -> IO ()
openedTrace PerfTraceCtx{..} sink fname sdc mStamp = do
    -- Tier 0 columns (session-28): per-pass GPU timings + draw-call /
    -- batch / Hi-Z counts pulled from engine FrameStats. gpuShadow..gpuTotal
    -- come from vkGetQueryPoolResults (lag ~2 pipeline frames; gpuValid=0
    -- until first readback). Use these to attribute gpuPhaseMs into
    -- per-pass shares vs CPU-side fence wait.
    -- [PROV-AT-ROW] (lane-YN 2026-10-31): a FRESH file's [PROV] line must stay line 1, so its column header
    -- no longer goes out here: both wait in 'provPendingRef' and land right before the file's first row
    -- ('flushPendingProv'). An AppendMode reopen (the 9000-frame cycle) writes its header at once, as before,
    -- unless a stamp is still owed (a reopen before the first row landed), which then writes both.
    pend <- readIORef provPendingRef
    case (mStamp, pend) of
      (Just mk, _)       -> writeIORef provPendingRef (Just (writeProvAndHeader mk))
      (Nothing, Just _)  -> pure ()
      (Nothing, Nothing) -> PCW.textLines [traceCsvHeaderLine] >>= PCW.csvText sink
    writeIORef ptTraceHandleRef (Just sink)
    -- Reset traceFrameRef so cycle-2+ get a fresh 9000-frame window.
    -- Without this, post-cycle-1 reopen leaves tf >= 9001, which fails
    -- `if tf < 9000` below and takes `else closeTraceCycle` → the file
    -- would close again on every frame (header + GC block, no data).
    -- (Phase 1.6 partial-fix gap surfaced by session-27 Step 1B trace
    -- inspection; [CYCLE-ROW] 10-31: that else was `when (tf == 9000)`.)
    writeIORef ptTraceFrameRef 0
    gcStart <- getRTSStats
    writeIORef ptTraceGcStartRef (Just gcStart)
    writeIORef ptTracePrevGcNsRef (gc_elapsed_ns gcStart)
    writeIORef ptTracePrevGcCntRef (fromIntegral (gcs gcStart) :: Int64)
    -- Remember the path so (a) the 9000-frame cycle reopens THIS file rather
    -- than minting a second one, and (b) the heartbeat can stat it.
    writeIORef ptTracePathRef fname
    -- [PERFCSV-OFFTHREAD]: "Started" = the open was handed to the writer; if it
    -- fails there, "[TRACE] OPEN FAILED" follows and the next frame re-opens.
    putStrLn $ "[TRACE] Started: " ++ fname ++ " (sdc=" ++ show sdc ++ ")"
    -- Location provenance, one line, right beside the file it describes. An arm log
    -- that does not say where it was taken is not comparable to another arm log; the
    -- [PROV] stamp already fixes the BINARY, this fixes the PLACE. Region name is
    -- empty until RegionHandshake lands, which is long before the trace gate frame.
    (rgn, (px, py, pz)) <- ptAgentLoc
    let f1 v = showFFloat (Just 1) v ""
    putStrLn $ "[POS] region=" ++ (if null rgn then "unknown" else rgn)
            ++ " pos=(" ++ f1 px ++ "," ++ f1 py ++ "," ++ f1 pz ++ ")"
    hFlush stdout
{-# INLINE openedTrace #-}

-- | [PERFCSV-OFFTHREAD] Exit path (app/OpenGirl.hs, the frameLoop `finally`): the writer drains its queue,
-- flushes and closes the CSV ("[TRACE] closed at shutdown ..."). Waits at most 3 s, then the exit goes on.
-- A no-op when no trace was ever opened (OPENGIRL_PERF_LOG off: the writer thread never started).
perfTraceShutdown :: IO ()
perfTraceShutdown = PCW.csvShutdown
{-# INLINE perfTraceShutdown #-}

-- | The CSV column header (one line). A CAF, so a fresh file's deferred header ('writeProvAndHeader') and an
-- AppendMode reopen's immediate one are the same string. Moved verbatim out of 'openedTrace' by [PROV-AT-ROW].
traceCsvHeaderLine :: String
traceCsvHeaderLine =
      "frame,totalMs,sceneMs,meshSnapMs,gltfSnapMs,collectMs,requestMs,setupMs,animMs,palMs,drawLoopMs,gpuPhaseMs,panelsMs,hudMs,endFrameMs,dc,sdc,gcMs,gcN,ghcMemMB,ghcLiveMB,offHeapMB,gpuShadow,gpuGbuffer,gpuLighting,gpuForward,gpuBloom,gpuComposite,gpuTotal,gpuValid,doOpa,doTra,doSkin,doTer,doWat,batchOpa,batchShd,igOpa,igShd,hizCulled,hizCullTer,hizCullTra,useIndirect,gpuFrameN,atlasUsedV,atlasCapV,atlasUsedI,atlasCapI,atlasMaxFreeV,atlasMaxFreeI,atlasFullCt,gbufStaticMs,gbufSkinnedMs,gbufTerrainMs,shadowStaticMs,shadowSkinnedMs,shadowTerrainMs,cullTested,cullOccluded,hizSkipNoData,hizSkipTinyR,hizSkipBehindCam,hizSkipOffscreen,hizSkipTooClose,hizSkipSkyTile,hizSkipNearTile,hizSkipNearDist,hizFailThr,texUpInFr,texUpOutFr,texUpDoneInFr,texUpDoneOutFr,vramUsageDeviceMB,vramBudgetDeviceMB,vramUsageHostMB,vramHeapCount,vkSubmitMs,vkPresentMs,vkAcquireMs,bumpPoolMB,bumpBlocks,hostSpillMB,avCount,palMovedMs,palSkinAMs,palSolveMs,palPushMs,palRehomeMs,palMintMs,dlbPreMs,dlbLoopMs,dlbTailMs,feedBuildMs,fbFeedMs,fbBuildMs,fbTouchMs,fbNrBuildMs,fbNrRefeedMs,fbAddGraphMs,fbSubmitTailMs,distProtMs,evictPassMs,lodReconMs,closeSelfMs,visSetMs,frustFfiMs,touchMs,protAsmMs,lodPresMs,evictSweepMs,otherMs,fbNrMode,palSolveMathMs,palSolveCopyMs,palSolveGatherMs,oracleMs,palPrepMs,palGateMs,workerMs,bundleAge,ssboUpdateMs,cmdRecordMs,dcFireMask,fenceWaitMs,offHeapCapMB,offHeapRgbaMB,offHeapHttpMB,offHeapDiskMB,offHeapOtherMB,gcGen,gcLargeMB,gcCopiedKB,gcSyncMs,gcNmSyncMs,betweenMs,dlXformMs,dlPrepMs,dlPostLoopMs,dlMidMs,dlKeptMs,dlKeptTouchMs,dlKeptWarmMs,dlEndMs,postSceneMs,postSubmitMs,hudPassMs,prePanelsMs,imguiMs,postFrameMs,gapMs,residMs,procCpuPct,procThreads,gpuBusyPct,gpFenceMs,gpTexQMs,gpBeginMs,gpSkyMs,gpLightMs,gpResidMs,gpLtAttMs,gpLtLiveMs,gpLtJoinMs,gpLtSetMs,gpLtAvLN,evOthPreRefitMs,evOthRefitMs,evOthTel120Ms,evOthTier12Ms,evOthTel60Ms,evOthTailMs,frameSubmits,auxSubmits,gpuBubbleMs,gpShadowRawMs,fspanHandoffMs,fspanFenceMs,fspanAtlasMs,fspanOtherMs,fspanResidMs,qlatSubmitToStartMs,qlatExecMs,qlatEndToFenceMs,qlatCpuToFenceMs,qlatMaxDevMs,qpcFrameMs,crRgBuildMs,crTexCopyMs,crParOverMs,crImguiMs,crMtParMs,crMtSerMs,crTailMs,crMtOn,evPaStatMs,evPaPubMs,evPaFullMs,evPaDistMs,evLpGateMs,evLpSelfMs,evLpSpineMs,evLpBudgetMs,evRfPrepMs,evRfPassMs,evT12GraceMs,evT12T1Ms,evT12T2Ms,evT12DrMs,evExamN,evActN,evWorstMs,evWorstId,evVisUnionMs,evLodExamN,evLodDispN,dlArmMs,dlRdyGateMs,dlRdySigMs,dlRdyFoldMs,dlRdyRestMs,dlRehomeMs,dlGateTelMs,dlCloudMs,dlPreRestMs,dlObjTopMs,dlAvDispMs,dlAvRetMs,dlFolMs,dlPrimMs,dlSkipNRMs,dlSgAddMs,dlRetTelMs,dlLoopRestMs,dlTailTelMs,dlTailRestMs,dlInpBuildMs,dlInpListsMs,dlInpSnapsMs,dlInpDirtyMs,dlInpCtxMs,dlsObjN,dlsSkipN,dlsAvN,dlsAvRetN,dlsPrimN,dlsFolN,dlsDcN,dlsSdcN,dlsVisN,dlsWorstMs,dlsWorstId,dlsResidMs,dlKtListMs,dlKtSetMs,dlKtUnionMs,prGateMs,prPreMs,prSpineMs,prInvMs,prOvMs,prPostMs,prRestMs,prExamN,prMeshN,prInvN,prOvN,prCause,prWorstMs,prWorstId,scSoundMs,scResolveMs,scCullMs,scSortMs,scStampMs,scHoverMs,scOracleMs,scPostTPMs,scEvictMs,scPicksMs,scDiagMs,scEvDeferMs,scEvMeshMs,scEvHostMs,scEvOcclMs,scNearbyN,scPrimN,scCullN,scVisN,scHitN,scWorstMs,scWorstId,scSnapMs,scResidMs,ffHovMs,ffGateMs,ffDrainMs,ffMembMs,ffSetMs,ffFpMs,ffTexMs,ffTailMs,ffDrCallMs,ffDrPeekMs,ffMbCallMs,ffMbPeekMs,ffCallsN,ffEntN,ffLeftN,ffMembN,ffFpN,ffFullN,ffPath,ffCycK,ffWorstMs,ffWorstId,ffResidMs,amTgtMs,amBaseNowMs,amBaseMs,amBudgetMs,amAskSnapMs,amAskFeedMs,amAskPalMs,amAskLodMs,amAskEvMs,amGrSnapMs,amGrFeedMs,amGrPalMs,amGrLodMs,amGrEvMs,amAgeSnap,amAgeFeed,amAgePal,amAgeLod,amAgeEv,amSimMs,amForceN,amDeferN,snGateMs,snDrainMs,snLoopMs,snPostMs,snGenMs,snResolveMs,snWalkMs,snPubMs,snItemsMs,snReqMs,snDepthN,snDrainN,snDecN,snDeferN,snOkN,snBytes,snKeysN,snHotN,snMemo,snWorstItemMs,snWorstBytes,snWorstMs,snWorstId,snResidMs,dlsActVolN,dlsMissVolN,dlsWstVolN,dlsWstSculptN,dlsActClassN,dlsWstNoMeshN,dlsActRigN,dlsRigStubN,dlsWstHeldRigN,semaxRatio,pinnedMs,seAchieved,jspTotMs,jspWalkMs,jspFfiMs,jspMapMs,jspPubN,rsHeadMs,rsPubMs,rsProbeMs,rsWiMs,rsLatestMs,rsBindMs,rsDispMs,rsTailMs,rsI1Ms,rsObjN,rsResidMs,rsI1HitN"
      -- ⚠ THE PARENTHESES AROUND THIS if ARE LOAD-BEARING. Haskell's else-branch
      -- extends as far right as it can, so `++ if c then a else "" ++ tail`
      -- parses as `++ if c then a else ("" ++ tail)` -- the tail is appended
      -- ONLY on the phaseLeafOn=False arm. That shipped for one leg: the header
      -- came out 410 columns while every data row was 417, silently shifting
      -- nothing (the extra fields have no name) but making the camera columns
      -- unreadable by name in the default configuration. Do not remove them.
      ++ (if phaseLeafOn
            then ",reqPreMs,reqSigMs,reqBakedMs,reqTexMs,reqMeshMs,reqMatMs,reqScMs,reqDispMs,reqPostMs,reqRadResidMs,reqResidMs,colDirtyMs,colPruneMs,colBookMs,colFoldMs,colPubMs,colInfrMs,colHudMs,colTailMs,anCtlMs,anFetchMs,anTickMs,anRegMs,anTailMs"
            else "")
      -- Mission 45 camera-path columns. Append-only relative to its frozen
      -- predecessor, so every older column keeps its index. The
      -- PHASELEAF=0 negative-control arm restores the frozen 386-column base;
      -- OPENGIRL_CAMTRACE=1 explicitly opts these fields back into that arm.
      ++ (if cameraTraceOn
            then ",camYaw,camPitch,camDist,camEyeX,camEyeY,camEyeZ,camStressSeg,camDollyM,camGndY"
            else "")
      -- M46 R0 is the newest append-only suffix.  Its opt-out returns the
      -- empty string, restoring the pre-R0 schema exactly.
      ++ VF.vramFillCsvHeader
      -- PALPREP-LEAVES (2026-09-04): five worker-path palPrep leaves + three counts.
      -- Unconditional, append-only after the VramFill suffix.
      ++ ",ppResidMs,ppD2Ms,ppCacheMs,ppForceMs,ppTailMs,ppHeldN,ppInsN,ppRootsN"
      -- PRIMSPLIT rung 0b (2026-09-04): three prim-slot interior spans. Append-only.
      ++ ",dlsPrimHydMs,dlsPrimPreMs,dlsPrimStubMs,dlsPrimLeanRdMs"
      -- FEEDBUILD-PLAN: sampled gate leaf (-1 when unsampled), append-only.
      ++ ",fbNrUntexMs,fbNrPlanOracleMs,fbNrPlanN,fbNrPlanHitN,fbNrPlanRefusedN"
      ++ CI.collectInfrCsvHeader
      ++ ",palSkinBatchMs"
      ++ DrawLoopFFI.drawLoopCsvHeader
      ++ PP.palPushCsvHeader
      -- DP-RELOCATE rung 2 (2026-09-08) — THE PER-FRAME REGRESSORS, append-only, LAST.
      --
      -- distProtMs and evPaDistMs are both LINEAR IN TWO INDEPENDENT VARIABLES, and a
      -- pooled mean across arms with different slopes manufactures a fixed cost that does
      -- not exist (the texture lane learned this the expensive way on 2026-09-08: a pooled
      -- mean invented a large intercept; within-branch per-frame regression settled it at
      -- 1.607 + 0.005178/lid, R^2 0.926, intercept near zero). A per-600-frame window mean
      -- cannot separate a slope change from a level change, and the SLOPE is this rung's
      -- whole claim.
      --
      --   dpChunkN  objects the shard slice actually visited THIS pass (chunkSz, or the
      --             full objectsRaw count on a forced full scan). The scan regressor.
      --   dpHitsN   uuids the slice handed to the engine THIS pass -- the near-set size.
      --             The per-hit regressor (old arm: one boxed Set.insert with a 16-byte
      --             memcmp each; new arm: one 16-byte memcpy into a shared buffer).
      --   dpSizeN   |consumed| THIS pass. The SET-SIZE regressor, and the one that
      --             carries the claim: evPaDistMs must be LINEAR in dpSizeN on the
      --             opt-out arm (two Set.unions over boxed trees) and FLAT in it on the
      --             relocated arm (a scalar read). That flattening IS the rung; a mean
      --             improvement alone would be a much weaker result.
      --
      -- Fit WITHIN arm, per frame: distProtMs ~ dpChunkN + dpHitsN, evPaDistMs ~ dpSizeN.
      -- All three are 0 on a pass that did not run the shard, so filter dpChunkN > 0.
      ++ ",dpChunkN,dpHitsN,dpSizeN"
      -- PALGATE-LEAVES (R4, 2026-09-14) — append-only, LAST. Six spans that tile
      -- palGateMs by construction + the cleared-object count + the vacuous
      -- residual tripwire (see the PerfFrameInfo comment and the OpenGirl.hs
      -- stamp sites). pgStillN is the DENOMINATOR the retained-still pre-pass is
      -- priced against; the visible count is the wrong one, because goPre bails
      -- at the first non-kept static.
      ++ ",pgPreMs,pgDrainMs,pgMidMs,pgStillMs,pgVisMs,pgUpMs,pgResidMs,pgStillN"
      -- PGDRAIN-LEAVES (R4 level 2, 2026-09-14) — append-only, LAST. Seven spans
      -- that tile pgDrainMs by construction + the vacuous residual tripwire.
      ++ ",pgdSwapMs,pgdEvdMs,pgdGltfMs,pgdSkMatMs,pgdJfixMs,pgdPollMs,pgdTexMs,pgdResidMs"
      -- RUNG 0 (2026-09-21, dC) -- per-stage pipeline profile, append-only, LAST.
      -- pipeCrit: 0=scene 1=collect 2=build 3=record (the window that ended last). pipeReadyMs is
      -- -1 until increment 2 (the readiness window is engine-side, meshSnapMs).
      ++ ",pipeSceneMs,pipeCollectMs,pipeBuildMs,pipeRecMs,pipeReadyMs,pipeCrit,pipeSdbChg,pipeSdbTot,pipeBuildSame,pipeBuildTot"
      -- [VOLUMETRIC V1] 2026-10-03: GPU ms of the volumetric-beams pass, append-only, LAST.
      -- 0 when OPENGIRL_VOLUMETRIC=0 (the pass is not recorded), -1 = timestamps n/a.
      ++ ",gpuVolumetric"
      -- [CHG5 lane M 10-07, Envy C4 ruling (A)] DECCORE cost columns, append-only, LAST: ladder selection flips since the
      -- previous row, this frame's recorded lane draws, joint-SSBO palettes, and 1 if the ladder residency tick ran.
      -- (merge of master e5f83deb 10-11: after master's gpuVolumetric, so master's column positions are unchanged.)
      ++ ",ladFlips,ladLaneDraws,ladSsboN,ladTick"
      -- [JOINWAIT] 2026-10-30 (laneBox measurement fix), append-only, LAST: the render
      -- thread's wait for the engine body this frame. render CPU = totalMs - fenceWaitMs - joinWaitMs.
      ++ ",joinWaitMs"
      -- [BODYVIEW] 2026-11-01 (lane-MAT), append-only, LAST: the engine body(ies) joined this row, split
      -- six ways (VulkanEngine::takeBodyView). bodyCpuMs is OS-tick quantized: read it summed over a window.
      ++ ",bodyMs,bodyBuildMs,wakeMs,doneWakeMs,bodyMcyc,bodyCpuMs"
      -- [REFIT-DEMOTE] 2026-11-06 (lane-HP; Envy: the VRAM HARD bar uses the governor's own budget), append-only,
      -- LAST: the texture governor's drift-corrected used over ITS budget (TextureManager::getDeviceUseFrac, the
      -- figure the sharpen gate reads). > 1 = over the governor's budget. -1 = no reading (sensor truth off, or
      -- the governor has no budget yet).
      ++ ",govUsedFrac"
      -- [DLPSPLIT] 2026-11-19 (lane-HPC, DL-0), append-only, LAST: dlPrepMs split into consecutive leaves
      -- (with DL-0b's two below they are ten and sum to dlPrepMs; the [DLPSPLIT] line checks their order in QPC ticks).
      ++ ",dlpCtxMs,dlpSetsMs,dlpDeltaMs,dlpCensusMs,dlpTelMs,dlpTexPartMs,dlpParentMs,dlpArmMs"
      -- [DLPSPLIT] DL-0b 2026-11-19, append-only, LAST: the old dlpTexPart leaf split in three. dlpTexPartMs
      -- above is now prepareParticleFrame ONLY; the ten dlp*Ms leaves sum to dlPrepMs. Then the particle-prep
      -- census (perf-log builds only): rows, posed rows, posed rows that moved since last frame.
      ++ ",dlpFailTexMs,dlpCloudMs,ppSrcN,ppPosedN,ppMovedN"
      -- [DL-1b] 2026-11-20 (lane-HPC), append-only, LAST: pending sprites + did the sprite requester pay the snapshot quad.
      ++ ",ppPendN,ppSnapPaid"
      -- [GBSPAN] 2026-11-21 (lane-HP, GBUF paper sec 5), append-only, LAST: the G-buffer static / skinned
      -- spans' SUBMITTED index sums (indexCount x instanceCount, CPU at record time) and draw counts, the
      -- same frame as the gbuf static / skinned span ms. Triangles = idx / 3. -1 = not counted.
      ++ ",gbStIdx,gbStDraws,gbSkIdx,gbSkDraws"

-- | [PROV-AT-ROW] (lane-YN 2026-10-31; prereg lane-YN_PROVSTAMP_PREREG_2026-10-31.md 51E191B2, fix A1).
-- A FRESH trace file owes its line 1 ([PROV]) and its column header until its FIRST ROW: 'openedTrace' parks
-- the writer here and 'flushPendingProv' (the row writer, right before row 1) runs it once. So the [PROV]
-- probes read the engine AFTER the gate frame's render / recreate boundary instead of before it.
-- PIN_RENDER: written and read on the render (main-loop) thread only. Global rather than a PerfTraceCtx field
-- for the same reason as 'diskCapLastPrintRef': the ctx record is constructed in the OpenGirl.hs monolith.
-- | [PERFCSV-OFFTHREAD] First frame at which 'runPerfTraceOpen' may re-open after a writer reset request.
-- PIN_RENDER (hs-render only), global for the same reason as 'provPendingRef' below.
{-# NOINLINE reopenHoldRef #-}
reopenHoldRef :: IORef Int
reopenHoldRef = unsafePerformIO (newIORef 0)

{-# NOINLINE provPendingRef #-}
provPendingRef :: IORef (Maybe (PCW.TraceSink -> IO ()))
provPendingRef = unsafePerformIO (newIORef Nothing)

-- | The deferred writer: [PROV] line (probes read NOW), then the column header. Both are fully forced HERE
-- (hs-render) and handed to the writer as one never-dropped text block ([PERFCSV-OFFTHREAD]).
writeProvAndHeader :: IO String -> PCW.TraceSink -> IO ()
writeProvAndHeader mkStamp sink = do
  s <- mkStamp
  PCW.textLines [s, traceCsvHeaderLine] >>= PCW.csvText sink

-- | Row-writer hook: a fresh file's owed [PROV] line + header land right before its first row. One readIORef
-- per row otherwise. Cleared only AFTER a successful hand-off, so a throw leaves the stamp owed, never lost.
-- PIN_RENDER (the row writer's thread).
flushPendingProv :: PCW.TraceSink -> IO ()
flushPendingProv h = do
  mp <- readIORef provPendingRef
  case mp of
    Nothing -> pure ()
    Just wr -> do
      wr h
      writeIORef provPendingRef Nothing

-- | [PROV-AT-ROW] Builds the [PROV] line, reading the engine probes (topology / swap extent, present extent,
-- VRAM scale) at CALL time = right before a fresh file's first row, after that frame's render / recreate
-- boundary. Until this fix the probes ran at the OPEN, in frame 0 BEFORE the render-thread recreate that
-- applies --res: BoxName D1 (m5l1onc, 10-31) stamped swapExtent=3840x2160 while its stdout reads "[TRACE] Started"
-- (L752) -> "G-buffer created: 1920x1080" (L756) -> "[RENDER-RES] achieved render=1920x1080" (L761) ->
-- "[TRACE-HB] frame=0 rows=1" (L830). openedUTC stays the OPEN time (the file name carries the same stamp).
-- Cost now lands once per fresh file on the render thread at its first row: three FFI reads + one
-- getPoolSlackStats walk (renderer_api.cpp Renderer_GetVramScale). The text below is moved verbatim.
provStampLine :: PerfTraceCtx -> String -> String -> IO String
provStampLine PerfTraceCtx{..} dd utc = do
    PerfProvenance{..} <- readIORef perfProvRef
    -- A2 (2026-08-12) — THE TWO PROVENANCE FACTS THAT DECIDE COMPARABILITY, and which
    -- until this rung were recorded in no artifact this project produces.
    --
    --   coresLogical  is 'ptCpuCores' ITSELF -- the live divisor that turns process
    --                 CPU-seconds into procCpuPct, and therefore the denominator under
    --                 every core-ms number in every cross-box table. It is READ, not
    --                 re-derived: a provenance token that called getNumProcessors a
    --                 second time could disagree with the number it exists to explain.
    --   coresPhysical the engine's job_physical_core_count(), the one query already
    --                 feeding [BMAP] and [JOBSYS]. 0 == unavailable, printed as 0.
    --   hwConc        the engine's hardware_concurrency(). Printed BESIDE coresLogical,
    --                 not instead of it: a disagreement between the RTS-visible and
    --                 engine-visible logical counts is a finding, and only a finding if
    --                 both are on the record.
    --   swapExtent    the achieved scene-render extent (historical token). Every GPU column is
    --                 pixel-count-proportional, so two legs at different extents are not
    --                 comparable in those columns -- a fact that was previously
    --                 unrecoverable from the artifact.
    --
    -- Cost: one unsafe ccall. It happens once per fresh file: at the mint until
    -- [PROV-AT-ROW] (2026-10-31), now right before that file's first row.
    (coresPhysicalV, hwConcV, swapWV, swapHV) <-
      allocaBytes 16 $ \pTopo -> do
        let pLog  = pTopo                    :: Ptr Word32
            pPhys = pTopo `plusPtr` 4        :: Ptr Word32
            pSwW  = pTopo `plusPtr` 8        :: Ptr Word32
            pSwH  = pTopo `plusPtr` 12       :: Ptr Word32
        c_PT_renderer_host_topology pLog pPhys pSwW pSwH
        lg <- peek pLog; ph <- peek pPhys; sw <- peek pSwW; sh <- peek pSwH
        pure (ph, lg, sw, sh)
    (presentWV, presentHV) <-
      allocaBytes 8 $ \pPresent -> do
        let pW = pPresent             :: Ptr Word32
            pH = pPresent `plusPtr` 4 :: Ptr Word32
        c_PT_renderer_present_extent pW pH
        (,) <$> peek pW <*> peek pH
    -- VRAM auto-scale provenance. Same once-per-file discipline as the topology
    -- probe above (read at the first row since [PROV-AT-ROW]).
    (vsTotalV, vsBudgetV, vsVtxV, vsIdxV, vsFlagsV) <-
      allocaBytes 20 $ \pVs -> do
        let pTot = pVs                  :: Ptr Word32
            pBud = pVs `plusPtr` 4      :: Ptr Word32
            pVtx = pVs `plusPtr` 8      :: Ptr Word32
            pIdx = pVs `plusPtr` 12     :: Ptr Word32
            pFlg = pVs `plusPtr` 16     :: Ptr Word32
        c_PT_renderer_vram_scale pTot pBud pVtx pIdx pFlg
        t <- peek pTot; b <- peek pBud; v <- peek pVtx; i <- peek pIdx; f <- peek pFlg
        pure (t, b, v, i, f)
    let
        -- Local, so the [PROV] line does not pull Numeric in for one field.
        showHex' :: Word32 -> String
        showHex' 0 = "0"
        showHex' n = go n ""
          where go 0 acc = acc
                go k acc = go (k `div` 16) (hexDigit (fromIntegral (k `mod` 16)) : acc)
                hexDigit d | d < 10    = toEnum (fromEnum '0' + d)
                           | otherwise = toEnum (fromEnum 'a' + d - 10)
        stamp  = "# [PROV] gitSha=" ++ ppGitSha ++ " gitDesc=" ++ ppGitDesc
              ++ " branch=" ++ ppBranch ++ " exeSha=" ++ ppExeSha
              ++ " dllSha=" ++ ppDllSha ++ " ghc=" ++ ppGhcVer
              ++ " rtsopts=\"" ++ ppRtsOpts ++ "\""
              ++ " host=" ++ ppHost ++ " venue=\"" ++ ppVenue ++ "\""
              ++ " dd=" ++ dd
              -- A2: see the block above. coresLogical is the procCpuPct divisor itself.
              ++ " coresLogical=" ++ show (round ptCpuCores :: Int)
              ++ " coresPhysical=" ++ show coresPhysicalV
              ++ " hwConc=" ++ show hwConcV
              ++ " swapExtent=" ++ show swapWV ++ "x" ++ show swapHV
              ++ " presentExtent=" ++ show presentWV ++ "x" ++ show presentHV
              ++ " upscaleMotionVectors=absent upscaleJitter=absent"
              -- VRAM auto-scale: DETECTED and DERIVED, both. vramHeapMB is the scale
              -- base -- the LARGEST device-local heap (a hardware constant), not the sum
              -- of them: this card also exposes a 215MB device-local BAR window that no
              -- large allocation can use, and summing it in oversized every budget by
              -- 0.4% until the exact-fixed-point bar caught it. vramBudgetMB is the
              -- allocation-aware figure, recorded so a leg run under external VRAM
              -- pressure is identifiable afterwards rather than merely odd.
              -- vtxAtlasMB/idxAtlasMB are what the allocator actually used: BOTH are read
              -- back from ResourceManager (Renderer_GetVramScale), so an operator dial
              -- (OPENGIRL_VERTEX/INDEX_ATLAS_MB) shows. [PROV-IDX] 2026-10-31: before that
              -- fix idxAtlasMB was the DERIVED size, so a pre-fix CSV from a leg with
              -- OPENGIRL_INDEX_ATLAS_MB set is wrong here; judge it by stdout's
              -- "[Atlas] Index: N MB" line instead.
              ++ " vramHeapMB=" ++ show vsTotalV
              ++ " vramBudgetMB=" ++ show vsBudgetV
              ++ " vtxAtlasMB=" ++ show vsVtxV
              ++ " idxAtlasMB=" ++ show vsIdxV
              ++ " vramScaleFlags=0x" ++ showHex' vsFlagsV
              ++ " cacheFiles=" ++ ppCacheN ++ " cacheGB=" ++ ppCacheGB
              ++ " openedUTC=" ++ utc
    pure stamp

-- | First non-existent @\<base\>\<suffix\>@ \/ @\<base\>_1\<suffix\>@ \/ … so two
-- runs can never share a trace file and no arm has to delete another's. Falls
-- back to @_overflow@ rather than looping forever.
--
-- MERGE-TRAIN NOTE (2026-07-26): the disambiguator is inserted BEFORE the
-- caller's suffix rather than appended to the whole name. It has to be:
-- 'tools/resolve_perf_csv.ps1' globs @perf_*_dd\<N\>.csv@ and throws on zero
-- matches BY DESIGN, so a trailing @_1@ would push the second of two
-- same-second runs outside the pattern and hard-fail the resolver. Keeping the
-- @_dd\<N\>.csv@ tail intact also closes the same-second WriteMode-truncation
-- hole that the per-run naming scheme still had on its own.
pickFreeTracePath :: FilePath -> String -> IO FilePath
pickFreeTracePath base suffix = go (0 :: Int)
  where
    go k
      | k > 999   = pure (base ++ "_overflow" ++ suffix)
      | otherwise = do
          let p = if k == 0 then base ++ suffix else base ++ "_" ++ show k ++ suffix
          exists <- doesFileExist p
          if exists then go (k + 1) else pure p
{-# INLINE pickFreeTracePath #-}

-- ---------------------------------------------------------------------------
-- Main perf-trace entry point
-- ---------------------------------------------------------------------------

-- | Run the full per-frame perf-trace block. Performs (in order):
--
--   1. Texture-pipeline progress log (every 60 frames).
--   2. Frame-time-window stat aggregation (min/max/sum across 60 frames).
--   3. Per-frame CSV trace row write (when the handle is open).
--      Includes per-pass GPU times, draw counts, Hi-Z counters, VRAM
--      telemetry, vkSubmit/Present/Acquire timings.
--   4. 9000-frame GC summary closer (writes summary, closes handle).
--   5. 500ms+ frame-time spike detection log line (only when diagOn).
--   6. 60-frame periodic stats line (FPS, draws, tex/mesh stats,
--      sub-timing breakdown, scene-graph stats, GPU buffer estimate,
--      [PHASE] crash marker readback).
--   7. Scene-health check (once, after settle conditions).
--
-- Verbatim from @app\/OpenGirl.hs:6760-7076@.
-- | Bytes as GB to 1dp, for the [DISKCAP] readout.
showGB1 :: Int64 -> String
showGB1 b =
  let gb = fromIntegral b / (1024 * 1024 * 1024) :: Double
  in show (fromIntegral (round (gb * 10) :: Int) / 10 :: Double) ++ "GB"

-- | Last-printed [DISKCAP] display state (files, GB-tenths, evicted count).
-- Global rather than a PerfTraceCtx field: this is print-dedup state, not
-- frame state, and the ctx record is constructed in the OpenGirl.hs monolith.
{-# NOINLINE diskCapLastPrintRef #-}
-- [DISKCAP-SCOPE 2026-11-25] + (engine sum GB-tenths, bc7 seeded, ladders prepared): the engine part moves it too.
diskCapLastPrintRef :: IORef (Maybe (Int, Int64, Int, Bool, (Int64, Bool, Bool)))
diskCapLastPrintRef = unsafePerformIO (newIORef Nothing)

-- | [DLPSPLIT] (lane-HPC 2026-11-19, DL-0): window MIN dlPrep leaf in QPC ticks (maxBound = none yet). PIN_RENDER.
{-# NOINLINE dlpSplitMinRef #-}
dlpSplitMinRef :: IORef Int64
dlpSplitMinRef = unsafePerformIO (newIORef maxBound)

-- | [DLPSPLIT] negative control, diag, default off: OPENGIRL_DLPSPLIT_NEGCTL=1 computes dlpDelta reversed.
{-# NOINLINE dlpSplitNegCtl #-}
dlpSplitNegCtl :: Bool
dlpSplitNegCtl = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_DLPSPLIT_NEGCTL"

runPerfTrace :: PerfTraceCtx -> PerfTraceFrameInputs -> IO ()
runPerfTrace PerfTraceCtx{..} PerfTraceFrameInputs{..} = do
  -- PIN_RENDER: drain on every frame, even while the CSV handle is closed.
  palSkinBatchMs <- takePalSkinBatchMs
  palPushPerf <- PP.takePalPushPerf
  -- [JOINWAIT] engine read-and-reset; drained with the two above so a closed CSV
  -- cannot let one frame's join wait leak into the next written row.
  joinWaitMs <- rendererTakeJoinWaitMs
  -- [BODYVIEW] same footing as joinWaitMs (bodies joined since the last take): drained beside it.
  (bvBodyMs, bvBuildMs, bvWakeMs, bvDoneWakeMs, bvMcyc, bvCpuMs) <- rendererTakeBodyView
  -- ==========================================================================
  -- UTILIZATION TELEMETRY -- sampled FIRST, unconditionally (2026-08-03)
  -- ==========================================================================
  --
  -- Deliberately at the very top of the per-frame block and OUTSIDE every
  -- gate, for two reasons:
  --
  --  1. The delta window must be exactly one frame period. If sampling were
  --     gated on the CSV trace being open, the first traced row would compare
  --     against a sample taken hundreds of frames earlier and report the
  --     COLD-LOAD AVERAGE as if it were one frame -- precisely the reading the
  --     cold-load positive control depends on being right.
  --  2. runPerfTrace itself does variable work below (the 60-frame stats block,
  --     the census, the health check). Sampling at a FIXED point in the frame
  --     keeps the sample-to-sample interval equal to the frame period instead
  --     of the frame period plus a jittering offset.
  --
  -- Cost: ~2 QPC + 1 GetProcessTimes + 1 cached ledger read, no allocation.
  -- Measured on a leg and printed by the [CPUTEL] line below -- never asserted.
  (procCpuPct, procThreads, cpuSelfTk) <-
    samplePerFrameCpu ptCpuFtBuf ptCpuQpcBuf ptCpuLedgerBuf
                      ptCpuPrevRef ptFreq ptCpuCores
  modifyIORef' ptCpuSelfCostRef
    (\(s, n, mx) -> (s + cpuSelfTk, n + 1, max mx cpuSelfTk))

  -- [DLPSPLIT] 2026-11-19 (lane-HPC, DL-0 order oracle). Every leaf must be >= 0 QPC ticks on every frame,
  -- i.e. the nine stamps (seven DL-0 + two DL-0b) ran in source order (their sum telescopes to dlPrep, so a
  -- sum check could not fail).
  -- The window MIN leaf prints every 600 frames, bar >= 0. Negative control (diag, default off):
  -- OPENGIRL_DLPSPLIT_NEGCTL=1 computes dlpDelta reversed (Sets - Delta), so the min must go < 0.
  -- PIN_RENDER (main-loop thread only); reads the stamps, forces no thunk.
  do
    -- DL-0b: ten leaves (FailTex + Cloud + TexPart replace the old TexPart), nine stamps in source order.
    let dlpLeaves = [ pfiTDlpCtx - pfiTDlXform, pfiTDlpSets - pfiTDlpCtx
                    , if dlpSplitNegCtl then pfiTDlpSets - pfiTDlpDelta else pfiTDlpDelta - pfiTDlpSets
                    , pfiTDlpCensus - pfiTDlpDelta, pfiTDlpTel - pfiTDlpCensus
                    , pfiTDlpFailTex - pfiTDlpTel, pfiTDlpCloud - pfiTDlpFailTex, pfiTDlpTexPart - pfiTDlpCloud
                    , pfiTDlpParent - pfiTDlpTexPart, pfiTBeforeCall - pfiTDlpParent ]
    prevMin <- readIORef dlpSplitMinRef
    let curMin = minimum (prevMin : dlpLeaves)
        verdict | dlpSplitNegCtl = if curMin < 0 then "NEGCTL-TRIPPED" else "NEGCTL-NOT-TRIPPED"
                | otherwise      = if curMin >= 0 then "PASS" else "FAIL"
    if TPH.telDue 600 98 pfiFrameCount && pfiFrameCount > 0
      then do
        writeIORef dlpSplitMinRef maxBound
        putStrLn $ "[DLPSPLIT] f=" ++ show pfiFrameCount ++ " negctl=" ++ (if dlpSplitNegCtl then "1" else "0")
          ++ " minLeafTk=" ++ show curMin ++ " bar>=0 " ++ verdict
      else curMin `seq` writeIORef dlpSplitMinRef curMin  -- forced: no 600-deep lazy minimum chain in the ref

  -- [CPUTEL] self-cost + liveness (every 600 frames). This is the rail-2
  -- positive control for the two new columns: it re-proves each window that
  -- the probe can emit a non-zero, and it publishes the instrument's own price
  -- rather than claiming it. Cadence matches the engine [THREAD-LEDGER] window
  -- so the two utilization views line up in the log.
  when (TPH.telDue 600 97 pfiFrameCount && pfiFrameCount > 0) $ do
    (sumTk, nTk, maxTk) <- readIORef ptCpuSelfCostRef
    writeIORef ptCpuSelfCostRef (0, 0, 0)
    let toUs t = fromIntegral t / fromIntegral ptFreq * 1.0e6 :: Double
        meanUs = if nTk > 0 then toUs sumTk / fromIntegral nTk else 0
    putStrLn $ "[CPUTEL] f=" ++ show pfiFrameCount
      ++ " procCpuPct=" ++ showF procCpuPct
      ++ " procThreads=" ++ show procThreads
      ++ " cores=" ++ show (round ptCpuCores :: Int)
      ++ " selfCostUs mean=" ++ showFFloat (Just 3) meanUs ""
      ++ " max=" ++ showFFloat (Just 3) (toUs maxTk) ""
      ++ " n=" ++ show nTk
    hFlush stdout

  -- Texture pipeline progress (every 60 frames)
  when (pfiFrameCount `mod` 60 == 0) $ do
    (texOk, texFail, texPending) <- textureCacheStats ptTexCache
    texSetSize <- Set.size <$> readIORef ptIncrTexSetRef
    -- On-disk J2C cache effectiveness (2026-08-01). 'tcDiskHits' had incremented
    -- since the disk cache was written and was read by NOBODY -- no printer anywhere
    -- in the tree -- so the disk hit rate was unobservable. It is the quantity the
    -- forthcoming on-disk cache cap (task #35) must not regress, which means it has
    -- to be visible BEFORE the cap ships: a cap validated against an absent gauge
    -- would report a zero from a dead instrument as a pass.
    --
    -- Emitted on the existing 60-frame texture line rather than a new one, and
    -- deliberately NOT on [RETAINER-CENSUS]: that line is leak forensics over LIVE
    -- container sizes, and a monotonically-rising cumulative counter sitting in it
    -- reads as a leak to anyone scanning for one.
    (dHit, dMiss) <- textureDiskStats ptTexCache
    let dTot = dHit + dMiss
        -- Explicit n/a, never a NaN or a fabricated 0%: before any texture is
        -- requested both terms are 0, and "0% hit rate" would be a false alarm about
        -- the cache rather than a statement that nothing has been asked of it yet.
        dPct | dTot == 0 = "n/a"
             | otherwise = show (round (100 * fromIntegral dHit
                                          / fromIntegral dTot :: Double) :: Int) ++ "%"
    putStrLn $ "[TEX-PROGRESS] f=" ++ show pfiFrameCount
      ++ " requested=" ++ show texSetSize
      ++ " ok=" ++ show texOk
      ++ " pending=" ++ show texPending
      ++ " failed=" ++ show texFail
      ++ " diskHit=" ++ show dHit
      ++ " diskMiss=" ++ show dMiss
      ++ " diskRate=" ++ dPct
    hFlush stdout

    -- MESH on-disk cache, per-region (both terms reset on TP-clear). Separate line from
    -- the texture counters above because the two are NOT the same quantity: texture
    -- hits/misses are cumulative, these are since-arrival. Printing them on one line
    -- would invite a comparison that is meaningless.
    --
    -- This is the discriminator for the rigged-mesh oscillation a human reported: a
    -- HEALTHY mesh hit rate during a residency trough means the bytes are on disk and
    -- the shortfall is downstream (drain/promotion scheduling), while a collapsed rate
    -- means the bytes genuinely are not there.
    (mHit, mMiss) <- meshDiskStats ptMeshCache
    let mTot = mHit + mMiss
        mPct | mTot == 0 = "n/a"     -- explicit: nothing asked yet, not "0% hit rate"
             | otherwise = show (round (100 * fromIntegral mHit
                                          / fromIntegral mTot :: Double) :: Int) ++ "%"
    putStrLn $ "[MESH-DISK] f=" ++ show pfiFrameCount
      ++ " hit=" ++ show mHit
      ++ " miss=" ++ show mMiss
      ++ " rate=" ++ mPct
      ++ " (since last TP)"

    -- On-disk cache cap occupancy (task #35). Nothing until initDiskCap has run; the
    -- reader never initialises it (that would move the startup walk onto this thread).
    -- Change-gated (2026-08-01): the unconditional 60-frame print put 1,595
    -- identical lines in one session log. Prints when the DISPLAYED state moves
    -- (file count, occupancy at the line's own 0.1GB precision, eviction count)
    -- plus once per 3600 frames regardless, so a quiet gauge stays
    -- distinguishable from a dead one.
    mCap <- diskCapStats
    case mCap of
      Nothing -> pure ()
      Just (cFiles, cBytes, cCap, cEvN, cEvB) -> do
        let gbTenths = (cBytes * 10 + 536870912) `div` 1073741824
        -- Free-disk guard (never waits: a tryReadMVar, else the last reading; no file-system
        -- call; a busy read repeats the last reading, so it cannot flip admitNow). The pause state is in the
        -- print key, so a pause or an un-pause prints at once; free= itself is not (it moves
        -- with every write and would defeat the dedupe).
        mFree <- diskFreeStats
        let admitNow = maybe True (\(_, _, _, a, _) -> a) mFree
            freePart = case mFree of
              Nothing -> ""
              Just (fFree, fRes, fEff, fAdmit, fRef) ->
                " free=" ++ showGB1 fFree ++ " reserve=" ++ showGB1 fRes
                  ++ " capEff=" ++ showGB1 fEff
                  ++ (if fAdmit then "" else " writes=PAUSED")
                  ++ (if fRef > 0 then " refused=" ++ show fRef else "")
        -- [DISKCAP-SCOPE 2026-11-25] The engine's own disk caches under the same root (not in the Haskell
        -- index): the totals they keep themselves, read-only (FREE: POD out, no lock, no file call).
        -- bc7 = textures_bc7, seeded by its writer's start-up walk (r3: the writer starts at TAM init,
        -- not at the session's first bc7 write; 'unseeded' until the walk ends, or for good when the tier
        -- is off). ladders = the .ldr entries, known once the pool's start scan ran ('unprepared' before).
        -- sum = GB + bc7 + ladders; the ladder pending spills (.ast) and .neg files have no kept total and
        -- are NOT in it. sum is '(partial)' while either engine part is not known yet. It prints on its
        -- OWN [DISKCAP-ENG] line under the f= line's change gate, so the f= line keeps its exact form
        -- (leg checkers match it end-anchored, and a [DISKCAP-ENG] line holds no '[DISKCAP]').
        (eBc7, eBc7Ok, eLdr, eLdrOk) <- allocaBytes 32 $ \eBuf -> do
            c_engine_disk_cache_totals eBuf
            (,,,) <$> peekElemOff eBuf 0 <*> peekElemOff eBuf 1 <*> peekElemOff eBuf 2 <*> peekElemOff eBuf 3
        let bc7Ok   = eBc7Ok /= (0 :: Word64)
            ldrOk   = eLdrOk /= (0 :: Word64)
            bc7B    = if bc7Ok then fromIntegral eBc7 else 0 :: Int64
            ldrB    = if ldrOk then fromIntegral eLdr else 0 :: Int64
            sumB    = cBytes + bc7B + ldrB
            engPart = " bc7=" ++ (if bc7Ok then showGB1 bc7B else "unseeded")
                   ++ " ladders=" ++ (if ldrOk then showGB1 ldrB else "unprepared")
                   ++ " sum=" ++ showGB1 sumB ++ (if bc7Ok && ldrOk then "" else "(partial)")
            engKey  = ((sumB * 10 + 536870912) `div` 1073741824, bc7Ok, ldrOk)
        lastP <- readIORef diskCapLastPrintRef
        when (lastP /= Just (cFiles, gbTenths, cEvN, admitNow, engKey)
              || pfiFrameCount `mod` 3600 == 0) $ do
          writeIORef diskCapLastPrintRef (Just (cFiles, gbTenths, cEvN, admitNow, engKey))
          putStrLn $ "[DISKCAP] f=" ++ show pfiFrameCount
            ++ " files=" ++ show cFiles
            ++ " GB=" ++ showGB1 cBytes
            ++ " cap=" ++ (if cCap == 0 then "OFF" else showGB1 cCap)
            ++ " evicted=" ++ show cEvN ++ "/" ++ showGB1 cEvB
            ++ freePart
          putStrLn $ "[DISKCAP-ENG] f=" ++ show pfiFrameCount ++ engPart
    hFlush stdout

  -- ---------------------------------------------------------------------
  -- [RETAINER-CENSUS] — one greppable line per 9000 frames (2026-07-27)
  -- ---------------------------------------------------------------------
  --
  -- WHAT IT IS FOR. The 4 h soak on 2026-07-27 (master 759981be) measured GHC
  -- LIVE heap climbing +629 MB / 2 h PARKED and +1153 MB / 2 h ORBIT at LOW
  -- crowd (15-32 avatars) while offHeapMB stayed 0 the whole time. offHeapMB==0
  -- is what makes this line necessary: the growth is NOT the tagged off-heap
  -- allocator and it is NOT the engine's C++ caches (mesh residency and texture
  -- residency both migrated out of Haskell), so it is a HASKELL-SIDE retention
  -- ratchet — some long-lived container that only ever inserts. Nothing in the
  -- 128-column CSV can say WHICH one; ghcLiveMB reports the total and stops.
  -- This line names the owner from an arm log alone, with no analysis tooling:
  --   Select-String RETAINER-CENSUS <log>   -- then read across the samples.
  -- The container whose count tracks the MB climb is the owner; the ones that
  -- stay flat are exonerated in the same pass.
  --
  -- WHY UNCONDITIONAL (no env gate). Three gated witnesses failed this week by
  -- being off in the arm that mattered, and the 9000-frame GC_Summary block
  -- below is itself unusable for this: it sits inside 'ptTraceHandleRef', so it
  -- only fires when OPENGIRL_PERF_LOG is on AND the trace gate has been passed.
  -- A retention instrument that is absent from the one log someone thinks to
  -- look at is worth nothing, so this rides the SAME 9000-frame cadence at the
  -- established UNCONDITIONAL site instead -- right beside [TEX-PROGRESS], which
  -- is reached on every frame of every run regardless of any flag. Cost of being
  -- always-on: ~17 pointer reads and one 'putStrLn' every 9000 frames.
  --
  -- WHY ELEMENT COUNTS, NOT BYTE ESTIMATES. A byte figure needs a guessed
  -- per-node overhead times a guessed payload size, and both guesses have been
  -- wrong on this project before; a count cannot be wrong in that way. Counts
  -- are also cheap: 'Map.size' / 'Set.size' are O(1) for 'Data.Map' /
  -- 'Data.Set' (the size is stored in the node), so the census is O(containers),
  -- NOT O(elements) -- it never walks what it measures and allocates nothing.
  -- (No 'Data.IntMap' is sampled here, deliberately: 'IntMap.size' IS O(n).)
  -- A count that grows without bound IS the finding even when the per-entry
  -- byte cost is unknown, because the ratchet is a missing DELETE, not a fat node.
  --
  -- ★ POSITIVE CONTROL (added with CENSUS-V2, 2026-07-27). 'nearby' is THE
  -- POSITIVE CONTROL for this whole line. It collapses to (near) zero at every
  -- teleport and refills as the destination region streams in, so ANY run
  -- containing a teleport must show 'nearby' moving across the census samples. If
  -- it does, the census ran and the readings are real. If 'nearby' is identical in
  -- every sample of a run that teleported, the instrument is dead and NOTHING
  -- else on the line may be read as evidence — not even the zeros.
  --
  -- This exists because A ZERO FROM A WITNESS THAT CANNOT DEMONSTRATE MOTION IS
  -- NOT AN ABSENCE. Three separate instruments returned flat zeros on 2026-07-26
  -- and were initially read as exonerations; all three turned out to be dead
  -- prints — never reached, or reading a container that is empty in the shipped
  -- configuration. A flat census with a MOVING 'nearby' means "the retainer is not
  -- in these containers". A flat census with a FLAT 'nearby' means nothing at all.
  -- The same discipline is why v2 rejects, rather than carries, every counter that
  -- can only ever read zero in a shipped run (the shadow-oracle capture buffers,
  -- the RetainedDraw telemetry state, the env-gated watch sets) — a row of
  -- guaranteed zeros dilutes the line and invites exactly this misreading. The
  -- per-container rejections are recorded in the census functions' haddocks.
  --
  -- The @[TP-CLEAR]@ lines (Viewer.TeleportHandler @site=phase2@,
  -- Viewer.UdpCircuit @site=reset@) are their own positive control by the same
  -- logic, resolved by PAIRING: each cleared container's pre-clear size there,
  -- against that container's row in the NEXT census window here. Refilled to a
  -- comparable size ⇒ clear and census are both live, behaviour normal. Pre-clear
  -- size present but the census size never drops ⇒ the clear did not reach the
  -- generation the census counts, and THAT is the conviction. Both zero ⇒
  -- undetermined, not innocent.
  --
  -- READING IT. 'nearby' is the DENOMINATOR as well as the positive control: it is
  -- the live scene size, so a suspect that grows in step with 'nearby' is merely
  -- tracking the scene, while one that climbs while 'nearby' is flat is the
  -- ratchet. Two
  -- NEGATIVE CONTROLS, 'texInflight' and 'mshInflight', are properly bracketed
  -- by 'finally' and must stay small and flat; if THEY climb, the defect is
  -- wider than per-container retention and every reading here must be re-read in
  -- that light. 'palCache' is a third kind of row -- a COMPARATOR: it has a
  -- departed-avatar prune and 'sgPalIdCache' has the same key type and no prune,
  -- so 'sgPalIdCache' >> 'palCache' names that missing prune directly.
  --
  -- The per-container rationale (which insert site, which delete site, and why
  -- each was picked) lives with the containers, in the census functions'
  -- haddocks: 'textureCacheCensus' in "Viewer.TextureCache", 'meshCacheCensus'
  -- in "Viewer.MeshCache", and the 'ptCensus' wiring block in @app/OpenGirl.hs@.
  -- CADENCE v2.1 (2026-07-27 evening, from BoxName's sparse-series post-mortem): the
  -- 9000-frame cadence yielded FOUR samples in a 92-minute soak — one usable
  -- pre-event interval, which cannot distinguish linear from quadratic from
  -- coincidence. A ratchet instrument needs CADENCE on the axis the mechanism
  -- moves on, so the census now fires on EITHER 1500 frames elapsed OR ~200 new
  -- unique-mesh admissions (meshInvBind delta — the leading admission proxy),
  -- whichever comes first, checked every 240 frames. It also carries its OWN
  -- ghcLiveMB/ghcMemMB: the CSV's ghcLive column only exists past the trace gate
  -- (default frame 900), which cost BoxName their first — and most informative —
  -- census window. This line must never depend on another instrument's gate.
  when (pfiFrameCount `mod` 240 == 1) $ do
    texRows <- textureCacheCensus ptTexCache
    mshRows <- meshCacheCensus ptMeshCache
    -- Reachable straight off the ctx; no wiring needed for this one.
    palN    <- Map.size <$> readIORef ptPerMeshPaletteCache
    extRows <- ptCensus
    let rows = ("nearby", Map.size pfiNearbyAll)
             : texRows
            ++ mshRows
            ++ [("palCache", palN)]
            ++ extRows
        adm  = maybe 0 id (lookup "meshInvBind" rows)
    (lastF, lastA) <- readIORef censusLastFireRef
    when (pfiFrameCount - lastF >= 1500 || adm - lastA >= 200 || lastF < 0) $ do
      writeIORef censusLastFireRef (pfiFrameCount, adm)
      rtsOn <- getRTSStatsEnabled
      (liveMB, memMB) <- if rtsOn
        then do s <- getRTSStats
                pure ( fromIntegral (gcdetails_live_bytes (gc s)) `div` (1024*1024 :: Int)
                     , fromIntegral (gcdetails_mem_in_use_bytes (gc s)) `div` (1024*1024) )
        else pure (-1, -1)
      putStrLn $ "[RETAINER-CENSUS] f=" ++ show pfiFrameCount
              ++ " ghcLiveMB=" ++ show liveMB
              ++ " ghcMemMB=" ++ show memMB
              ++ concatMap (\(n, v) -> ' ' : n ++ '=' : show v) rows
      -- -----------------------------------------------------------------
      -- [ALLOCBRACKET] — GHC-heap allocation attribution for the
      -- 'tcInflightSince' mutation sites (2026-07-30). Rides THIS cadence
      -- deliberately: the census names WHICH container retains, this names
      -- what one of them ALLOCATES, and the two are only comparable when
      -- sampled on the same clock (1500 frames elapsed OR ~200 new mesh
      -- admissions — the admission axis is the one the hypothesis moves on).
      --
      -- ⚠⚠ EXCLUSION-ONLY. 'getAllocationCounter' sees GHC-heap allocation
      -- and nothing else, and the 2026-07-29 soak put the wall's MASS
      -- OFF-HEAP (working set ~9 GB with ghcLive under 1 GB). So this line
      -- CANNOT find the main mass BY CONSTRUCTION: it BOUNDS the GHC-side
      -- contribution of these sites, no more. A SMALL reading does NOT
      -- locate the off-heap mass and exonerates nothing about it; a LARGE
      -- reading STILL CONVICTS the sites as a GHC-heap allocator worth
      -- fixing. THE CLASS: a GHC-heap probe on an off-heap defect is a
      -- probe with NO POWER for the primary question — it keeps power only
      -- for the exclusion. Never write this line up as "the inflight map is
      -- fine".
      --
      -- ghcAllocMB / pctGhcAlloc turn the byte totals into the "is it
      -- MAJOR?" test the hypothesis actually asks: totB as a share of ALL
      -- GHC allocation since process start. Both are -1 without +RTS -T,
      -- because 'GHC.Stats' is gated on it while 'getAllocationCounter' is
      -- not — so the byte fields stay valid even when the share cannot be
      -- computed. Read the FULL contract in the [ALLOCBRACKET] block in
      -- "Viewer.TextureCache" (positive controls, per-site triggers, which
      -- zeros are expected) before drawing any conclusion.
      (abBody, abTot) <- textureAllocBracketReadout ptTexCache
      (ghcAllocMB, pctAlloc) <- if rtsOn
        then do s <- getRTSStats
                let tot = fromIntegral (allocated_bytes s) :: Double
                    pct = if tot > 0 then fromIntegral abTot / tot * 100 else 0
                pure ( fromIntegral (allocated_bytes s) `div` (1024*1024 :: Int)
                     , fromIntegral (round (pct * 1000) :: Int) / 1000 :: Double )
        else pure (-1, -1)
      putStrLn $ "[ALLOCBRACKET] f=" ++ show pfiFrameCount
              ++ " " ++ abBody
              ++ " ghcAllocMB=" ++ show ghcAllocMB
              ++ " pctGhcAlloc=" ++ show pctAlloc
              ++ " EXCLUSION-ONLY"
      hFlush stdout

  -- Track min/max/sum frame time across 60-frame window
  let frameTicks = pfiT3 - pfiT0
      frameMs' = fromIntegral frameTicks / fromIntegral ptFreq * 1000.0 :: Float
  modifyIORef' ptFrameSumRef (+ frameTicks)
  modifyIORef' ptFrameMinRef (\cur -> min cur frameTicks)
  modifyIORef' ptFrameMaxRef (\cur -> max cur frameTicks)

  -- ==========================================================================
  -- SPIKE ANATOMY — the complete wall-clock tiling of totalMs (2026-08-02)
  -- ==========================================================================
  --
  -- == Why this exists
  --
  -- On the live club corpus (920 frames > 100 ms) the phase columns did not
  -- add up. Summing EVERY phase column still left 25-89 ms unattributed on
  -- the worst frames — ~30 % of each spike owned by nobody. A phase table
  -- that does not tile its own total cannot convict anything: the missing
  -- third is always available as an excuse for whichever suspect survives.
  --
  -- == The tiling (every boundary below is an actual QPC read, in order)
  --
  --   t0        -> tScene        sceneMs
  --   tScene    -> tSnap0        postSceneMs    ** was unowned **
  --   tSnap0    -> tSnap1        meshSnapMs
  --   tSnap1    -> tSnap2        gltfSnapMs
  --   tSnap2    -> tCollect      collectMs
  --   tCollect  -> tOracle       oracleMs       (existing column)
  --   tOracle   -> tReq          requestMs
  --   tReq      -> tDrawSetup    setupMs
  --   tDrawSetup-> tAnimDone     animMs
  --   tAnimDone -> tPreLoop      palMs
  --   tPreLoop  -> t1            drawLoopMs  = dlXform + dlPrep + dlbLoop
  --                                          + dlPostLoop + dlMid + dlKept + dlEnd
  --   t1        -> t2            gpuPhaseMs
  --   t2        -> tMainSubmit   feedBuildMs    (existing column)
  --   tMainSubmit->tHudPass0     postSubmitMs   ** was unowned **
  --   tHudPass0 -> tHudPass1     hudPassMs      ** was unowned — the REAL HUD pass **
  --   tHudPass1 -> tPanelsStart  prePanelsMs    ** was unowned **
  --   tPanelsStart->tPanelsDone  panelsMs
  --   tPanelsDone->tSubmitDone   imguiMs        ** was unowned **
  --   tSubmitDone->tHudDone      hudMs          (misnamed: post-panel block, NOT the HUD)
  --   tHudDone  -> tEndFrame     endFrameMs
  --   tEndFrame -> t3            postFrameMs    ** was unowned — the forced-MAJOR-GC block **
  --
  -- == gapMs vs residMs — two different numbers, on purpose
  --
  -- 'gapMs' reproduces the corpus quantity: totalMs minus the 13 wall-phase
  -- columns that existed before this change. It is the thing to explain.
  --
  -- 'residMs' is gapMs minus every newly-named stretch plus the two existing
  -- columns that were never in the corpus sum (oracleMs, feedBuildMs).
  -- **residMs must be ~0.** It is not a measurement, it is a PROOF
  -- OBLIGATION: a non-zero residMs means the tiling above is still wrong and
  -- no conclusion drawn from these columns is safe. Check it first.
  --
  -- ⚠ Do NOT add gcMs or betweenMs to a wall sum. gcMs is an RTS counter
  -- (GC time is smeared across the phases that triggered it, so it
  -- double-counts) and betweenMs is OUTSIDE totalMs entirely (it is
  -- t0 - previous t3). The corpus sum included both, which makes the
  -- published 25-89 ms gap a LOWER BOUND on the true unowned span.
  let msF :: Int64 -> Float
      msF x = fromIntegral x / fromIntegral ptFreq * 1000.0
      -- drawLoopMs 7-way split.
      dlXformMs    = msF (pfiTDlXform  - pfiTPreLoop)
      dlPrepMs     = msF (pfiTBeforeCall - pfiTDlXform)
      dlbLoopMs'   = msF (pfiTPostLoop - pfiTBeforeCall)
      dlPostLoopMs = msF (pfiTDlbRet   - pfiTPostLoop)
      dlMidMs      = msF (pfiTKept0    - pfiTDlbRet)
      dlKeptMs     = msF (pfiTKept1    - pfiTKept0)
      -- B1 / K-A sub-brackets. These are ACCUMULATED spans inside dlKeptMs, not a
      -- difference of two edges, so they do NOT tile it exactly: dlKept also carries
      -- the guard evaluation and the visMids/dispatchSkipped binding. Report them as
      -- components, never as a partition.
      dlKeptTouchMs = msF pfiKeptTouchNs
      dlKeptWarmMs  = msF pfiKeptWarmNs
      -- KTSPLIT: these three tile dlKeptTouchMs (bar A: residual <= 5 % of the parent).
      dlKtListMs    = msF pfiKtListNs
      dlKtSetMs     = msF pfiKtSetNs
      dlKtUnionMs   = msF pfiKtUnionNs
      -- SCENESPLIT: the eleven leaves TILE sceneMs' (edge differences of one monotone
      -- tick chain), so scResidMs is the tiling PROOF and is emitted last. scWorst* is
      -- derived here rather than passed in, so it can never disagree with the columns
      -- beside it. scSnapMs is the pre-t0 C++ snapshot -- a SIBLING of sceneMs, never a
      -- member of the eleven; it is on the row because the arrival-burst question cannot
      -- be answered without an upstream witness.
      scLeafMs      = map msF pfiScLeafTk
      scEvMs        = map msF pfiScEvTk
      scResidMs     = sceneMs' - sum scLeafMs
      scSnapMs      = realToFrac (pfiScSnapUs / 1000.0) :: Float
      (scWorstMs, scWorstId)
        | null scLeafMs = (0 :: Float, 0 :: Int)
        | otherwise     = maximum (zip scLeafMs [1 ..])
      -- FRUSTFFISPLIT: the eight leaves TILE frustFfiMs (edge differences of one
      -- monotone tick chain), so ffResidMs is the tiling PROOF and is emitted last.
      -- ffWorst* is DERIVED here rather than passed in, so it can never disagree with
      -- the columns beside it (the scWorst* / dlsWorst* precedent).
      ffLeafMs      = map msF pfiFrsLeafTk
      ffChildMs     = map msF pfiFrsChildTk
      ffParentMs    = msF pfiEvFrustFfiTk
      ffResidMs     = ffParentMs - sum ffLeafMs
      (ffWorstMs, ffWorstId)
        | null ffLeafMs = (0 :: Float, 0 :: Int)
        | otherwise     = maximum (zip ffLeafMs [1 ..])
      -- SNAPSPLIT: the eight leaves TILE meshSnapMs (edge differences of one monotone
      -- tick chain with carry-forward), so snResidMs is the tiling PROOF and is emitted
      -- last. snWorstId is DERIVED here rather than passed in, so it can never disagree
      -- with the columns beside it (the scWorst* / ffWorst* precedent). Note the worst
      -- ITEM (snWorstItemMs, from the drain loop) is a different quantity from the worst
      -- LEAF and both are on the row: one aims at an outlier mesh, the other at a phase.
      snLeafMs      = map msF pfiSnLeafTk
      snChildMs     = map msF pfiSnChildTk
      snResidMs     = meshSnapMs' - sum snLeafMs
      snWorstItemMs = msF pfiSnWorstTk
      (snWorstMs, snWorstId)
        | null snLeafMs = (0 :: Float, 0 :: Int)
        | otherwise     = maximum (zip snLeafMs [1 ..])
      dlEndMs      = msF (pfiT1        - pfiTKept1)
      -- Newly-named outer-frame stretches.
      postSceneMs  = msF (pfiTSnap0      - pfiTScene)
      postSubmitMs = msF (pfiTHudPass0   - pfiTMainSubmit)
      hudPassMs    = msF (pfiTHudPass1   - pfiTHudPass0)
      prePanelsMs  = msF (pfiTPanelsStart- pfiTHudPass1)
      imguiMs      = msF (pfiTSubmitDone - pfiTPanelsDone)
      postFrameMs  = msF (pfiT3          - pfiTEndFrame)
      -- Existing columns, recomputed here so the arithmetic is in one place.
      sceneMs'     = msF (pfiTScene     - pfiT0)
      meshSnapMs'  = msF (pfiTSnap1     - pfiTSnap0)
      gltfSnapMs'  = msF (pfiTSnap2     - pfiTSnap1)
      collectMs'   = msF (pfiTCollect   - pfiTSnap2)
      oracleMs'    = msF (pfiTOracle    - pfiTCollect)
      requestMs'   = msF (pfiTReq       - pfiTOracle)
      setupMs'     = msF (pfiTDrawSetup - pfiTReq)
      animMs'      = msF (pfiTAnimDone  - pfiTDrawSetup)
      palMs'       = msF (pfiTPreLoop   - pfiTAnimDone)
      drawLoopMs'  = msF (pfiT1         - pfiTPreLoop)
      gpuPhaseMs'  = msF (pfiT2         - pfiT1)
      feedBuildMs' = msF (pfiTMainSubmit- pfiT2)
      panelsMs'    = msF (pfiTPanelsDone- pfiTPanelsStart)
      hudMs'       = msF (pfiTHudDone   - pfiTSubmitDone)
      endFrameMs'  = msF (pfiTEndFrame  - pfiTHudDone)
      -- The corpus quantity: totalMs minus the 13 pre-existing wall phases.
      gapMs        = frameMs' - (sceneMs' + meshSnapMs' + gltfSnapMs' + collectMs'
                                 + requestMs' + setupMs' + animMs' + palMs'
                                 + drawLoopMs' + gpuPhaseMs' + panelsMs' + hudMs'
                                 + endFrameMs')
      -- Everything the gap is now known to consist of.
      namedGapMs   = postSceneMs + oracleMs' + feedBuildMs' + postSubmitMs
                     + hudPassMs + prePanelsMs + imguiMs + postFrameMs
      -- Proof obligation. ~0 == the tiling is complete.
      residMs      = gapMs - namedGapMs
      -- The corridor C/ named from the correlation pass: everything from the
      -- close of the drawLoop bracket to the close of endFrame. Printed on the
      -- spike line so the corridor share is readable without a join.
      corridorMs   = gpuPhaseMs' + feedBuildMs' + postSubmitMs + hudPassMs
                     + prePanelsMs + panelsMs' + imguiMs + hudMs' + endFrameMs'

  -- ==========================================================================
  -- [SPIKE-DRAWLOOP] — one line per spike frame, DEFAULT OFF
  -- ==========================================================================
  --
  -- OPENGIRL_SPIKE_DUMP_MS sets the threshold; unset/0 disables (default).
  -- Diagnostic default-OFF (owner directive 2026-09-07, voice: diagnostics never
  -- ship default-on — this putStrLn fired on every >100ms frame and is exactly
  -- the class we do not want sneaking back in). Opt-IN with OPENGIRL_SPIKE_DUMP_MS=100.
  --
  -- Two triggers, because the mission is the UNOWNED time and not every
  -- unowned-time frame is drawLoop-heavy: 'draw' = drawLoopMs over threshold,
  -- 'gap'  = the pre-tiling unattributed span over threshold. why= says which.
  --
  -- NOT gated on diagOn (three gated-witness failures on this project in two
  -- days). Cost when not firing: one Float compare.
  when (spikeDumpMs > 0
        && (drawLoopMs' > spikeDumpMs || gapMs > spikeDumpMs)) $ do
    let f1 v = showFFloat (Just 1) (realToFrac v :: Double) ""
    putStrLn $ "[SPIKE-DRAWLOOP] f=" ++ show pfiFrameCount
      ++ " why=" ++ (if drawLoopMs' > spikeDumpMs && gapMs > spikeDumpMs then "both"
                     else if drawLoopMs' > spikeDumpMs then "draw" else "gap")
      ++ " total=" ++ f1 frameMs'
      ++ " between=" ++ f1 (if pfiPrevFrameEnd > 0
                              then msF (pfiT0 - pfiPrevFrameEnd) else 0)
      -- drawLoop 7-way split (sums to draw=).
      ++ " | draw=" ++ f1 drawLoopMs'
      ++ " xform=" ++ f1 dlXformMs
      ++ " prep=" ++ f1 dlPrepMs
      ++ " loop=" ++ f1 dlbLoopMs'
      ++ " postLoop=" ++ f1 dlPostLoopMs
      ++ " mid=" ++ f1 dlMidMs
      ++ " kept=" ++ f1 dlKeptMs
      ++ " end=" ++ f1 dlEndMs
      -- the drawLoop -> endFrame corridor, fully tiled.
      ++ " | corridor=" ++ f1 corridorMs
      ++ " gpu=" ++ f1 gpuPhaseMs'
      ++ " feed=" ++ f1 feedBuildMs'
      ++ " postSub=" ++ f1 postSubmitMs
      ++ " hudPass=" ++ f1 hudPassMs
      ++ " prePanels=" ++ f1 prePanelsMs
      ++ " panels=" ++ f1 panelsMs'
      ++ " imgui=" ++ f1 imguiMs
      ++ " hudTail=" ++ f1 hudMs'
      ++ " endFrame=" ++ f1 endFrameMs'
      ++ " postFrame=" ++ f1 postFrameMs
      -- the pre-tiling frame head, for completeness.
      ++ " | scene=" ++ f1 sceneMs'
      ++ " postScene=" ++ f1 postSceneMs
      ++ " meshSnap=" ++ f1 meshSnapMs'
      ++ " gltfSnap=" ++ f1 gltfSnapMs'
      ++ " collect=" ++ f1 collectMs'
      ++ " oracle=" ++ f1 oracleMs'
      ++ " request=" ++ f1 requestMs'
      ++ " setup=" ++ f1 setupMs'
      ++ " anim=" ++ f1 animMs'
      ++ " pal=" ++ f1 palMs'
      -- the residual bookkeeping. resid should be ~0; if it is not, stop.
      ++ " | gap=" ++ f1 gapMs
      ++ " named=" ++ f1 namedGapMs
      ++ " resid=" ++ f1 residMs
      ++ " | dc=" ++ show pfiDrawCount ++ " sdc=" ++ show pfiSkinnedDrawCount
      ++ " av=" ++ show pfiAvCount
      ++ (if pfiDrawCacheHit then " DRAW$" else if pfiSgWalking then " SG-WALK" else " MISS")
    hFlush stdout

  -- JOINTPUBSPLIT: drain UNCONDITIONALLY, outside the trace-handle guard. The CSV row
  -- below is written only while a trace is open and tf < 9000; a drain placed inside
  -- that guard would let the slab accumulate across every untraced frame and dump the
  -- whole backlog into the FIRST traced row. That row is inside the analysis window
  -- whenever a leg opens its trace late, and it would read as a multi-millisecond
  -- publish that never happened. Draining here costs 6 peeks + 4 pokes per frame.
  (jpTotTk, jpWalkTk, jpFfiTk, jpPubN) <- PE.takeJointPubSplit
  -- RESOLVESPLIT: drained here for exactly the same reason and with exactly the same
  -- hazard -- see 'RS.takeResolveSplit'. Unconditional, outside the trace-handle guard.
  (rsHeadTk, rsPubTk, rsProbeTk, rsWiTk, rsLatestTk, rsBindTk
   ,rsDispTk, rsTailTk, rsI1Tk, rsObjNv, rsI1HitNv) <- RS.takeResolveSplit
  -- RUNG 0 (2026-09-21, dC): one [PIPE] line per 120 frames naming the critical-path stage.
  -- Placed at the TOP of runPerfTrace, outside the trace-handle and diag print gates: the
  -- [PERF]/[F...] lines live behind a gate that does not fire on an ordinary leg, and a
  -- telemetry line that only appears on a diagnostic arm is the "rotting behind an opt-in"
  -- failure the phase-leaf work already named.
  when (pfiFrameCount `mod` 120 == 0) $ do
      let pipeMs a b = fromIntegral (b - a) / fromIntegral ptFreq * 1000.0 :: Float
          pipeScene   = pipeMs pfiT0        pfiTScene
          pipeCollect = pipeMs pfiTSnap2    pfiTCollect
          pipeBuild   = pipeMs pfiTDrawSetup pfiTAnimDone
          pipeRec     = pipeMs pfiTAnimDone  pfiTEndFrame
          pipeReady   = pipeMs pfiTSnap0     pfiTSnap1
          pipeCrit    = fst (foldl1 (\a b -> if snd b > snd a then b else a)
                                    [(0::Int, pipeScene), (1, pipeCollect),
                                     (2, pipeBuild), (3, pipeRec)])
          critName    = case pipeCrit of { 0 -> "scene"; 1 -> "collect"; 2 -> "build"; _ -> "record" }
          pipeSdbTot  = Map.size pfiNearbyAll
          pipeBuildTot  = case pfiDlsCntN of { (o:_)   -> fromIntegral o ; _ -> (-1) }
          pipeBuildSame = case pfiDlsCntN of { (_:s:_) -> fromIntegral s ; _ -> (-1) }
          pct a b     = if b > 0 then (100.0 * fromIntegral a / fromIntegral b :: Float) else 0.0
      putStrLn $ "[PIPE] f=" ++ show pfiFrameCount
        ++ " scene=" ++ showF pipeScene ++ " collect=" ++ showF pipeCollect
        ++ " build=" ++ showF pipeBuild ++ " rec=" ++ showF pipeRec
        ++ " ready=" ++ showF pipeReady ++ " crit=" ++ critName
        ++ " | sdb=" ++ show pfiPipeSdbChg ++ "/" ++ show pipeSdbTot
        ++ " (" ++ showF (pct pfiPipeSdbChg pipeSdbTot) ++ "%)"
        ++ " buildReuse=" ++ show pipeBuildSame ++ "/" ++ show pipeBuildTot
        ++ " (" ++ showF (pct pipeBuildSame pipeBuildTot) ++ "% of walked objects)"
      hFlush stdout
  -- Perf trace: write per-frame CSV line
  do mTraceH <- readIORef ptTraceHandleRef
     case mTraceH of
       Nothing -> pure ()
       Just th -> do
         -- [CYCLE-ROW] PIN_RENDER (lane-YN 2026-10-31): the 9000-frame cycle closer, run right AFTER the frame that wrote
         -- row 9000 (below). It used to be the ELSE of `tf < 9000`, which made the closing frame skip its own row: one
         -- frame lost per cycle (HP 10-31: frames 9001 / 18002 / ... missing in lanealphaE1iC, lanehpATm, RQR1O1H).
         let closeTraceCycle = do
               gcEnd <- getRTSStats
               mGcStart <- readIORef ptTraceGcStartRef
               case mGcStart of
                 Just gcStart -> do
                   let allocD = allocated_bytes gcEnd - allocated_bytes gcStart
                       gcTimeD = gc_elapsed_ns gcEnd - gc_elapsed_ns gcStart
                       gcCnt = gcs gcEnd - gcs gcStart
                       majCnt = major_gcs gcEnd - major_gcs gcStart
                       maxLv = max_live_bytes gcEnd
                   PCW.textLines
                     [ ""
                     , "# GC_Summary_9000frames"
                     , "# allocated_MB=" ++ show (allocD `div` (1024*1024))
                     , "# gc_elapsed_ms=" ++ show (gcTimeD `div` 1000000)
                     , "# gc_count=" ++ show gcCnt
                     , "# major_gc_count=" ++ show majCnt
                     , "# max_live_MB=" ++ show (maxLv `div` (1024*1024))
                     ] >>= PCW.csvText th
                 Nothing -> pure ()
               -- [PERFCSV-OFFTHREAD]: the flush + close run on the writer, in queue order.
               PCW.csvCloseCycle th
               writeIORef ptTraceHandleRef Nothing
               modifyIORef' ptTraceFrameRef (+1)
               putStrLn "[TRACE] Complete (9000 frames, ~5min)."
               hFlush stdout
         tf <- readIORef ptTraceFrameRef
         if tf < 9000 then do
           flushPendingProv th   -- [PROV-AT-ROW] PIN_RENDER: a fresh file's [PROV] line + header, once, before row 1
           -- [PERFCSV-OFFTHREAD]: the row is BUILT here (hs-render) into 'rb', fully forced by 'PCW.rowFinish' at
           -- its end (small unpinned Text chunks), and only then handed to the writer thread. Same text, same order.
           rb <- PCW.newRowBuf
           let ms' x = showF (fromIntegral x / fromIntegral ptFreq * 1000.0 :: Float)
           PCW.rowPut rb $ show pfiFrameCount
             ++ "," ++ showF frameMs'
             ++ "," ++ ms' (pfiTScene - pfiT0)
             ++ "," ++ ms' (pfiTSnap1 - pfiTSnap0)
             ++ "," ++ ms' (pfiTSnap2 - pfiTSnap1)
             ++ "," ++ ms' (pfiTCollect - pfiTSnap2)
             -- Change A: requestMs keys off pfiTOracle (post-ADVANCE) so the oracle
             -- fold is billed to oracleMs, not requestMs. Value == pre-change (the
             -- old tCollect sat where pfiTOracle now sits).
             ++ "," ++ ms' (pfiTReq - pfiTOracle)
             ++ "," ++ ms' (pfiTDrawSetup - pfiTReq)
             ++ "," ++ ms' (pfiTAnimDone - pfiTDrawSetup)
             ++ "," ++ ms' (pfiTPreLoop - pfiTAnimDone)
             ++ "," ++ ms' (pfiT1 - pfiTPreLoop)
             ++ "," ++ ms' (pfiT2 - pfiT1)
             ++ "," ++ ms' (pfiTPanelsDone - pfiTPanelsStart)
             ++ "," ++ ms' (pfiTHudDone - pfiTSubmitDone)
             ++ "," ++ ms' (pfiTEndFrame - pfiTHudDone)
             ++ "," ++ show pfiDrawCount
             ++ "," ++ show pfiSkinnedDrawCount
           -- Per-frame GC delta (appended to same CSV line)
           gcNow <- getRTSStats
           prevNs <- readIORef ptTracePrevGcNsRef
           prevCnt <- readIORef ptTracePrevGcCntRef
           let gcDeltaNs = gc_elapsed_ns gcNow - prevNs
               gcDeltaCnt = (fromIntegral (gcs gcNow) :: Int64) - prevCnt
               gcDeltaMs = fromIntegral gcDeltaNs / 1000000.0 :: Float
               -- GHC-heap runaway instrumentation (task #20, 2026-06-13): committed
               -- (mem_in_use) vs live bytes from the last GC. If memInUse RATCHETS while
               -- live stays flat => -xn never munmaps freed segments back to the OS (the
               -- runaway). If live ALSO ratchets => a true Haskell retention leak.
               ghcMemInUseMB = gcdetails_mem_in_use_bytes (gc gcNow) `div` (1024*1024)
               ghcLiveMB     = gcdetails_live_bytes (gc gcNow) `div` (1024*1024)
           writeIORef ptTracePrevGcNsRef (gc_elapsed_ns gcNow)
           writeIORef ptTracePrevGcCntRef (fromIntegral (gcs gcNow) :: Int64)
           -- task #20: live off-heap C-malloc'd bytes (raw J2C + decoded RGBA +
           -- .mesh) from the gauge. (private WS) - ghcMemMB - vramUsageHostMB vs
           -- offHeapMB splits live/finalizer-pending off-heap from freed-but-
           -- -xn-not-returned CRT arena pages.
           offHeapMB <- (`div` (1024*1024)) <$> readOffHeapBytes
           PCW.rowPut rb $ "," ++ showF gcDeltaMs ++ "," ++ show gcDeltaCnt
             ++ "," ++ show ghcMemInUseMB ++ "," ++ show ghcLiveMB
             ++ "," ++ show offHeapMB
           -- Tier 0 (session-28): pull engine per-pass GPU timings + draw-call
           -- counts. Cheap (~1-2us): single struct copy from FrameStats. GPU
           -- timing values lag by ~2 pipeline frames; gpuValid=0 until first
           -- successful vkGetQueryPoolResults readback.
           fs <- rendererGetFrameStats
           PCW.rowPut rb $ "," ++ showF (fsShadowMs fs)
             ++ "," ++ showF (fsGbufferMs fs)
             ++ "," ++ showF (fsLightingMs fs)
             ++ "," ++ showF (fsForwardMs fs)
             ++ "," ++ showF (fsBloomMs fs)
             ++ "," ++ showF (fsCompositeMs fs)
             ++ "," ++ showF (fsTotalGpuMs fs)
             ++ "," ++ show (fsGpuValid fs)
             ++ "," ++ show (fsDrawCallsOpaque fs)
             ++ "," ++ show (fsDrawCallsTransparent fs)
             ++ "," ++ show (fsDrawCallsSkinned fs)
             ++ "," ++ show (fsDrawCallsTerrain fs)
             ++ "," ++ show (fsDrawCallsWater fs)
             ++ "," ++ show (fsBatchCountOpaque fs)
             ++ "," ++ show (fsBatchCountShadow fs)
             ++ "," ++ show (fsIndirectGroupsOpaque fs)
             ++ "," ++ show (fsIndirectGroupsShadow fs)
             ++ "," ++ show (fsHizCulled fs)
             ++ "," ++ show (fsHizCulledTerrain fs)
             ++ "," ++ show (fsHizCulledTransparent fs)
             ++ "," ++ show (fsUsingIndirectDraw fs)
             ++ "," ++ show (fsFrameNumber fs)
           -- Session-30 V1 atlas-eviction telemetry
           atUsage <- rendererGetAtlasUsageStats
           atFullCt <- rendererGetAtlasFullCount
           PCW.rowPut rb $ "," ++ show (ausVertexUsedBytes atUsage)
             ++ "," ++ show (ausVertexCapacity atUsage)
             ++ "," ++ show (ausIndexUsedBytes atUsage)
             ++ "," ++ show (ausIndexCapacity atUsage)
             ++ "," ++ show (ausVertexLargestFreeContiguous atUsage)
             ++ "," ++ show (ausIndexLargestFreeContiguous atUsage)
             ++ "," ++ show atFullCt
           -- Step 0c (session-34): gbuffer + shadow sub-pass times.
           -- Reuse the same `fs` snapshot above so the sums correspond to
           -- the same frame as gpuShadow/gpuGbuffer.
           PCW.rowPut rb $ "," ++ showF (fsGbufStaticMs fs)
             ++ "," ++ showF (fsGbufSkinnedMs fs)
             ++ "," ++ showF (fsGbufTerrainMs fs)
             ++ "," ++ showF (fsShadowStaticMs fs)
             ++ "," ++ showF (fsShadowSkinnedMs fs)
             ++ "," ++ showF (fsShadowTerrainMs fs)
           -- Session-36 Item 4: cull-pipeline I/O counters.
           PCW.rowPut rb $ "," ++ show (fsCullTested fs)
             ++ "," ++ show (fsCullOccluded fs)
           -- Session-37 Phase A axis-1: HiZ skip-reason breakdown.
           -- Discriminates which mechanism leaks geometry through
           -- the cull (NoData / TinyRadius / BehindCamera / Offscreen
           -- / TooClose / SkyTile / NearTile / NearDist / FailThr).
           PCW.rowPut rb $ "," ++ show (fsHizSkipNoData fs)
             ++ "," ++ show (fsHizSkipTinyRadius fs)
             ++ "," ++ show (fsHizSkipBehindCamera fs)
             ++ "," ++ show (fsHizSkipOffscreen fs)
             ++ "," ++ show (fsHizSkipTooClose fs)
             ++ "," ++ show (fsHizSkipSkyTile fs)
             ++ "," ++ show (fsHizSkipNearTile fs)
             ++ "," ++ show (fsHizSkipNearDist fs)
             ++ "," ++ show (fsHizFailThreshold fs)
           -- Session-37 Phase A axis-2: texture-upload frustum-awareness.
           -- queued-this-frame {in,out}-Frustum + completed-this-frame
           -- {in,out}-Frustum from engine's atomic counters (consumed +
           -- reset by renderer_get_frame_stats).
           PCW.rowPut rb $ "," ++ show (fsTexUploadsInFrustum fs)
             ++ "," ++ show (fsTexUploadsOutOfFrustum fs)
             ++ "," ++ show (fsTexUploadsCompletedInFrustum fs)
             ++ "," ++ show (fsTexUploadsCompletedOutOfFrustum fs)
           -- Session-40 Phase 3 RCA: VRAM budget snapshot
           -- + vk-call CPU-wall timestamps. A/'s analysis:
           -- 72 % of Phase 2 wall time is in unmeasured
           -- gap between trace rows; these columns probe
           -- where the gap lives (VRAM paging via present
           -- vs swapchain backpressure vs cmd-buf vs other).
           PCW.rowPut rb $ "," ++ show (fsVramUsageDeviceMB fs)
             ++ "," ++ show (fsVramBudgetDeviceMB fs)
             ++ "," ++ show (fsVramUsageHostMB fs)
             ++ "," ++ show (fsVramHeapCount fs)
             ++ "," ++ showF (fsVkSubmitMs fs)
             ++ "," ++ showF (fsVkPresentMs fs)
             ++ "," ++ showF (fsVkAcquireMs fs)
           -- Leak-fix (2026-06-25) Step 3: residual bump-pool live bytes/blocks
           -- + cumulative host-atlas spill volume. bumpBlocks ≈ 0 + hostSpillMB
           -- climbing = the host-atlas spill is catching the cold-load
           -- fall-through (bounded); bumpBlocks climbing = still leaking.
           (bumpBytes, bumpBlocks, hostSpillBytes) <- rendererGetMemPoolStats
           PCW.rowPut rb $ "," ++ show (bumpBytes `div` (1024*1024))
             ++ "," ++ show bumpBlocks
             ++ "," ++ show (hostSpillBytes `div` (1024*1024))
           -- Perf-arc attribution (2026-07-03): avatar count (scaling-curve
           -- x-axis) + palMs sub-segments + drawLoop pre/loop/tail split +
           -- the previously-unmeasured t2→tMainSubmit window (per-avatar
           -- engine feed + engine self-build + scene commit).
           PCW.rowPut rb $ "," ++ show pfiAvCount
             ++ "," ++ ms' pfiPalMovedTk
             ++ "," ++ ms' pfiPalSkinATk
             ++ "," ++ ms' pfiPalSolveTk
             ++ "," ++ ms' pfiPalPushTk
             ++ "," ++ ms' pfiPalRehomeTk
             ++ "," ++ ms' pfiPalMintTk
             ++ "," ++ ms' (pfiTBeforeCall - pfiTPreLoop)
             ++ "," ++ ms' (pfiTPostLoop - pfiTBeforeCall)
             ++ "," ++ ms' (pfiT1 - pfiTPostLoop)
             ++ "," ++ ms' (pfiTMainSubmit - pfiT2)
             ++ "," ++ ms' pfiFbFeedTk
             ++ "," ++ ms' pfiFbBuildTk
             ++ "," ++ ms' pfiFbTouchTk
             -- feedBuild residue (2026-07-04): names the ~21 ms unnamed slice —
             -- non-rigged build / re-feed window / skinned add-to-graph / submit tail.
             ++ "," ++ ms' pfiFbNrBuildTk
             ++ "," ++ ms' pfiFbNrRefeedTk
             ++ "," ++ ms' pfiFbAddGraphTk
             ++ "," ++ ms' pfiFbSubmitTailTk
           -- Eviction sub-attribution (2026-07-03, 30fps rung 1): distance-protect
           -- scan / whole eviction pass / LOD reconcile / closeSelf fixpoint. Same
           -- QPC frequency as the frame clock, so 'ms'' converts directly.
           PCW.rowPut rb $ "," ++ ms' pfiEvDistProtTk
             ++ "," ++ ms' pfiEvEvictPassTk
             ++ "," ++ ms' pfiEvLodReconTk
             ++ "," ++ ms' pfiEvCloseSelfTk
           -- Eviction-pass CONTIGUOUS TILING (2026-07-04, 30fps rung 1): the Wave-B
           -- sub-spans that tile evictPassMs (visSet+distProt+frustFfi+touch+protAsm+
           -- lodPres+other = evictPass). evictSweepMs is a sub-slice of otherMs.
           PCW.rowPut rb $ "," ++ ms' pfiEvVisSetTk
             ++ "," ++ ms' pfiEvFrustFfiTk
             ++ "," ++ ms' pfiEvTouchTk
             ++ "," ++ ms' pfiEvProtAsmTk
             ++ "," ++ ms' pfiEvLodPresTk
             ++ "," ++ ms' pfiEvEvictSweepTk
             -- V1-d (board 2026-08-10 4.1 row V1-d, bar P5): otherMs is now the
             -- RESIDUAL, not the bucket. It was 5.44 ms = 48.5 % of the pass --
             -- half of the largest render-thread block sitting in something whose
             -- name means "everything left over". The six call-order stretches
             -- that fill it are columns 159-164; what is left here must read ~0,
             -- and a non-zero value means the tiling is wrong and NOTHING in this
             -- eviction group can be trusted (the [FBBRK] residMs discipline).
             --
             -- *** THIS COLUMN CHANGED MEANING AT THIS COMMIT (PREREG D-5).
             --     Pre-V1 otherMs is a different quantity. Stratify any
             --     cross-corpus read on the [PROV] gitSha line. ***
             --
             -- evEvictSweepTk is deliberately absent from the subtraction: it is
             -- a SUB-SLICE of evOthTier12Tk, and subtracting it twice would drive
             -- the residual negative -- which is precisely the failure a residual
             -- exists to make visible rather than absorb.
             ++ "," ++ ms' (pfiEvOtherTk
                              - pfiEvOthPreRefitTk - pfiEvOthRefitTk
                              - pfiEvOthTel120Tk   - pfiEvOthTier12Tk
                              - pfiEvOthTel60Tk    - pfiEvOthTailTk)
           -- D5: non-rigged retain-build mode (0=hit,1=delta,2=resync == engine
           -- g_nrDeltaActive). END-appended; 'show' not 'ms'' (it is not a QPC tick).
           PCW.rowPut rb $ "," ++ show pfiFbNrMode
           -- PALSOLVE-MT Amdahl micro-split (2026-07-11): math/feedCopy/gather MS from
           -- the batch island's per-frame span timers (ALREADY in ms — not QPC ticks, so
           -- no 'ms'' conversion; realToFrac Double->Float for showF). END-appended after
           -- fbNrMode so no existing column index shifts. Ship-gate (design §2.6): ship
           -- iff median palSolveMathMs >= 0.5*median palPushMs.
           PCW.rowPut rb $ "," ++ showF (realToFrac pfiPalSolveMathMs :: Float)
             ++ "," ++ showF (realToFrac pfiPalSolveCopyMs :: Float)
             ++ "," ++ showF (realToFrac pfiPalSolveGatherMs :: Float)
           -- Change A (2026-07-11): oracleMs — the sliced drift-oracle ADVANCE fold
           -- cost, now sliced OUT of collectMs (dc456fb1 left it billed there). END-
           -- appended after palSolveGatherMs so no existing column index shifts.
           -- ~0.0 when no advance ran / oracle off (the ADVANCE block is a Nothing-
           -- read no-op then). Sanity: collectMs(new) + oracleMs ≈ collectMs(old).
           PCW.rowPut rb $ "," ++ ms' (pfiTOracle - pfiTCollect)
           -- PALPREP-FUSE (2026-07-11): palPrepMs (fused palette pre-pass region) +
           -- palGateMs (draw-cache gate/retention region). END-appended after oracleMs
           -- so no existing column index shifts. Same QPC frequency → 'ms'' converts.
           PCW.rowPut rb $ "," ++ ms' pfiPalPrepTk ++ "," ++ ms' pfiPalGateTk
           -- WORKER-WIDENING Inc-0 (2026-07-11): workerMs (already ms, not QPC ticks)
           -- + bundleAge. END-appended after palGateMs so no existing column shifts.
           PCW.rowPut rb $ "," ++ showF (realToFrac pfiWorkerMs :: Float)
             ++ "," ++ show pfiBundleAge
           -- Rung 0c (2026-07-11 bottleneck report §3): endFrame CPU-split —
           -- ssboUpdateMs (SSBO transform/joint/light writes) + cmdRecordMs (render-
           -- graph execute + submit + present). Read via the dedicated engine getter
           -- (NOT in FrameStats_C); last-completed-frame ms, already Double. END-appended
           -- after bundleAge so no existing column index shifts. Attributes the ~11.7 ms
           -- endFrame body that runs synchronously on the bound render thread.
           (ssboUpdMs, cmdRecMs, _submitMs) <- rendererGetEndframeSplit
           PCW.rowPut rb $ "," ++ showF (realToFrac ssboUpdMs :: Float)
             ++ "," ++ showF (realToFrac cmdRecMs :: Float)
             ++ "," ++ show pfiDrawCacheCauseMask
           -- Item (c) (2026-07-25): fenceWaitMs. cpuTiming.fenceWaitMs has been
           -- filled every frame since renderer_types.h:303 / vk_engine.cpp:6775 but
           -- had NEVER reached this CSV, so the trace could not tell "the GPU is
           -- genuinely busy" from "the CPU is blocked in vkWaitForFences" -- the
           -- whole question behind the gpuPhaseMs tail. Read via a DEDICATED new
           -- export (not a widened renderer_get_endframe_split) so a DLL/exe
           -- mismatch fails loudly at load instead of silently writing garbage into
           -- this column. END-appended after dcFireMask; no existing index shifts.
           -- Positive control for the smoke: fenceWaitMs <= gpuPhaseMs on frames
           -- where gpuPhaseMs > 50 ms.
           fenceWaitMs <- rendererGetFenceWaitMs
           PCW.rowPut rb $ "," ++ showF (realToFrac fenceWaitMs :: Float)
           -- 2026-07-26 off-heap ownership arc: CAPACITY (bytes actually
           -- resident) alongside the payload-semantics offHeapMB above, plus
           -- per-site attribution. END-appended so no existing column index
           -- shifts and every historical trace stays comparable -- offHeapMB
           -- deliberately keeps its old meaning because it is also the input to
           -- the default-ON OPENGIRL_GC_OFFHEAP_BUDGET_MB trigger.
           -- offHeapCapMB - offHeapMB = over-allocation (the HTTP body buffer
           -- floors at 256 KB and doubles). offHeapOtherMB MUST stay 0; a
           -- non-zero value means a caller is still on the untagged path.
           offHeapCapMB <- (`div` (1024*1024)) <$> readOffHeapCapBytes
           (ohRgba, ohHttp, ohDisk, ohOther) <- readOffHeapPerSite
           PCW.rowPut rb $ "," ++ show offHeapCapMB
             ++ "," ++ show (ohRgba  `div` (1024*1024))
             ++ "," ++ show (ohHttp  `div` (1024*1024))
             ++ "," ++ show (ohDisk  `div` (1024*1024))
             ++ "," ++ show (ohOther `div` (1024*1024))
           -- GC-SHAPE columns (2026-07-26, BoxName). END-appended, so no existing
           -- column index shifts.
           --
           -- Why: across 30 pauses >50 ms in four arms, NOTHING already in this
           -- 123-column row predicted pause duration — r(gcMs,ghcMemMB) = −0.105,
           -- r(gcMs,offHeapMB) = +0.058, signs flipping per arm. The row samples the
           -- pause AFTER the fact and cannot see its shape. These five say WHAT the
           -- collection was, not merely that it was slow:
           --
           --   gcGen        0 = minor, 1 = major. 9 of 11 pauses >200 ms had gcN=1,
           --                i.e. ONE collection — this names which kind.
           --   gcLargeMB    'gcdetails_large_objects_bytes'. Settles the open question
           --                that gates removing the forced timer at all: whole-asset
           --                'BS.useAsCStringLen' copies, 256 KB 'allocaBytes' drains and
           --                multi-MB decode vectors are all far above
           --                LARGE_OBJECT_THRESHOLD (~3276 B) and PINNED, so any survivor
           --                of one nursery pass lands in the nonmoving generation where
           --                only a MAJOR GC reclaims it. If this class is large and
           --                growing, the timer is doing work no budget trigger replaces.
           --                (Open item 6.3 of BoxName's ownership inventory; every agent
           --                that touched it flagged it as inference, never measured.)
           --   gcCopiedKB   STW evacuation volume. With -A256m x -N6 the nursery is
           --                ~1.5 GB, and every major GC must evacuate the live part of
           --                it before concurrent marking starts. This is the direct
           --                test of whether the nursery size drives the tail — -A was
           --                tuned on the MEDIAN in 07-12 and never on the tail.
           --   gcSyncMs     'gcdetails_sync_elapsed_ns' — the stop-the-world portion
           --                alone. THE discriminator: a 900 ms pause that is ~all sync
           --                is a different defect from one that is ~all concurrent mark.
           --   gcNmSyncMs   nonmoving-collector sync, the -xn-specific stall.
           let gcd' = gc gcNow
           PCW.rowPut rb $ "," ++ show (gcdetails_gen gcd')
             ++ "," ++ show (gcdetails_large_objects_bytes gcd' `div` (1024*1024))
             ++ "," ++ show (gcdetails_copied_bytes gcd' `div` 1024)
             ++ "," ++ showF (fromIntegral (gcdetails_sync_elapsed_ns gcd') / 1000000.0 :: Float)
             ++ "," ++ showF (fromIntegral (gcdetails_nonmoving_gc_sync_elapsed_ns gcd') / 1000000.0 :: Float)
           -- betweenMs (2026-07-31): the PRE-TIMER stretch, t0 - previousFrame's t3.
           -- totalMs is t3-t0 and is NOT the frame period: ~1000 lines of loop body
           -- run before t0 (pumpMessages, teleport handling, the C++ scene snapshot +
           -- marshal, and critically SDB.resolveWorkerAwait -- a BLOCKING takeMVar
           -- with a 2s timeout, which is where the render thread pays for worker
           -- overrun). None of that was in any column, so every fps computed from
           -- totalMs was an upper bound.
           --
           --   frame PERIOD == betweenMs + totalMs   (exactly: t3 - prev_t3)
           --   fps          == 1000 / (betweenMs + totalMs)
           --
           -- Same value the text [PERF] line already prints as `between=`; it was
           -- computed in-process every frame and thrown away at CSV time. Emitted
           -- LAST so every existing column keeps its index (134 -> 135).
           -- 0 on the first traced frame (no predecessor), same guard as [PERF].
             ++ "," ++ showF (if pfiPrevFrameEnd > 0
                                then fromIntegral (pfiT0 - pfiPrevFrameEnd)
                                       / fromIntegral ptFreq * 1000.0 :: Float
                                else 0)
           -- SPIKE-ANATOMY columns (2026-08-02). APPEND-ONLY: every existing
           -- column keeps its index (135 -> 149); the corpus reads by name.
           -- Six subdivide drawLoopMs, six name previously-unowned stretches of
           -- the outer frame, and the last two are the bookkeeping:
           --   gapMs   = totalMs - the 13 pre-existing wall phases (the thing
           --             the club corpus could not explain)
           --   residMs = gapMs - everything now named. ** Must be ~0. **
           --             A non-zero residMs invalidates any conclusion drawn
           --             from these columns; check it before reading anything
           --             else. See the tiling table above 'msF'.
           PCW.rowPut rb $ "," ++ showF dlXformMs
             ++ "," ++ showF dlPrepMs
             ++ "," ++ showF dlPostLoopMs
             ++ "," ++ showF dlMidMs
             ++ "," ++ showF dlKeptMs
             ++ "," ++ showF dlKeptTouchMs
             ++ "," ++ showF dlKeptWarmMs
             ++ "," ++ showF dlEndMs
             ++ "," ++ showF postSceneMs
             ++ "," ++ showF postSubmitMs
             ++ "," ++ showF hudPassMs
             ++ "," ++ showF prePanelsMs
             ++ "," ++ showF imguiMs
             ++ "," ++ showF postFrameMs
             ++ "," ++ showF gapMs
             ++ "," ++ showF residMs
           -- UTILIZATION columns (2026-08-03, the "second curve" directive).
           -- APPEND-ONLY: every existing column keeps its index (149 -> 152);
           -- downstream awk reads by position, so these go at the END, always.
           --
           --   150 procCpuPct  process kernel+user CPU as a % of ALL logical
           --                   cores over this frame's period. -1 = the Win32
           --                   call failed (BLIND, not idle); 0 on the first
           --                   traced row only. Read 'samplePerFrameCpu' before
           --                   trusting a single row -- the value is quantized
           --                   per frame and only the window mean is sound.
           --   151 procThreads process thread count from the engine's cached
           --                   thread-ledger summary. STALE by up to one
           --                   600-frame ledger window; 0 before the ledger's
           --                   first boundary or if it is disabled.
           --   152 gpuBusyPct  DERIVED, NOT A NEW PROBE: the engine's existing
           --                   GPU timestamp total (gpuTotal, col 29) over the
           --                   same frame period. Deliberately redundant with
           --                   cols 29/2/134 so that CPU% and GPU% sit ADJACENT
           --                   -- the directive reports wins as a utilization
           --                   PAIR, and a pair that needs a three-column join
           --                   to read does not get read. Costs one divide.
           --                   Zero when gpuValid=0 (no readback yet) -- check
           --                   col 30 before concluding the GPU was idle.
           --                   NVML / DXGI device-wide utilization was
           --                   considered and REJECTED: those APIs sample over
           --                   a ~1s internal window and cost 100us+ per call,
           --                   i.e. wrong grain AND over budget.
             ++ "," ++ showF procCpuPct
             ++ "," ++ show procThreads
             ++ "," ++ showF (let period = frameMs' + (if pfiPrevFrameEnd > 0
                                    then fromIntegral (pfiT0 - pfiPrevFrameEnd)
                                           / fromIntegral ptFreq * 1000.0
                                    else 0)
                              in if period > 0
                                   then fsTotalGpuMs fs / period * 100.0
                                   else 0)
           -- ============================================================
           -- V1 COLUMNS (2026-08-10, board _NEXTRUNG_BOARD_2026-08-10.md 4)
           -- APPEND-ONLY: every existing column keeps its index (152 -> 168).
           -- ============================================================
           --
           -- 153-158 V1-a  the gpuPhaseMs 5-way split + its residual.
           --               BAR P1: gpFence+gpTexQ+gpBegin+gpSky+gpLight+gpResid
           --               == gpuPhaseMs, with gpResidMs < 1 % of gpuPhaseMs in
           --               EVERY window. gpResidMs is COMPUTED AS A DIFFERENCE
           --               so an unnamed occupant of the bracket reads as a
           --               number instead of hiding in a bucket -- and because
           --               the five stamps tile by construction, a non-zero
           --               gpResidMs means someone moved a call across a stamp.
           --               It is a wiring check, not a measurement.
           --               BAR P2: on frames with gpuPhaseMs >= 5 ms, ONE
           --               sub-bracket must carry >= 90 % of it, by name.
           -- 159-164 V1-d  the six call-order stretches of the old otherMs
           --               bucket. otherMs (col 111) is now the RESIDUAL after
           --               these six plus the six pre-existing sub-timers --
           --               BAR P5 wants it under 15 % of evictPassMs, down from
           --               48.5 %. evictSweepMs stays a SUB-SLICE of
           --               evOthTier12Ms and is not part of the sum.
           --               *** col 111 CHANGED MEANING at this commit (PREREG
           --               D-5): stratify any cross-corpus read on [PROV]. ***
           -- 165-168 V1-f  the GPU-span integrity guard.
           --               BAR P7: frameSubmits == 1 on EVERY frame, and
           --               gpuBubbleMs within +/-3 % of the span on
           --               shadow-dirty frames. auxSubmits is reported beside
           --               frameSubmits, never lumped into it. gpShadowRawMs is
           --               the UNGATED ts[1]-ts[0]: 1.3.1 blames the
           --               cached-frame +7.6 % bubble on the shadowMs zeroing,
           --               but vk_engine.cpp:7168 already dummy-writes slots
           --               0/1 on cached frames -- if this column reads ~0 on
           --               cached frames then that explanation is refuted and
           --               the cached-frame bubble is UNEXPLAINED (PREREG D-2).
           --               gpuBubbleMs NEGATIVE is expected and healthy: the
           --               pass brackets overlap at barrier boundaries, and a
           --               sum exceeding its own container cannot be leaving
           --               idle gaps inside it ( 1.3.1 TEST 1, median -0.475).
           do let gpFenceMs' = msF (pfiTGpFence - pfiT1)
                  gpTexQMs'  = msF (pfiTGpTexQ  - pfiTGpFence)
                  gpBeginMs' = msF (pfiTGpBegin - pfiTGpTexQ)
                  gpSkyMs'   = msF (pfiTGpSky   - pfiTGpBegin)
                  gpLightMs' = msF (pfiT2       - pfiTGpSky)
                  gpResidMs' = gpuPhaseMs' - (gpFenceMs' + gpTexQMs' + gpBeginMs'
                                              + gpSkyMs' + gpLightMs')
                  -- [GPLT] S: the gpLight tiles (pfiTGpLt* above); they sum to gpLightMs'.
                  gpLtAttMs'  = msF (pfiTGpLtAtt  - pfiTGpSky)
                  gpLtLiveMs' = msF (pfiTGpLtLive - pfiTGpLtAtt)
                  gpLtJoinMs' = msF (pfiTGpLtJoin - pfiTGpLtLive)
                  gpLtSetMs'  = msF (pfiT2        - pfiTGpLtJoin)
              PCW.rowPut rb $ "," ++ showF gpFenceMs'
                ++ "," ++ showF gpTexQMs'
                ++ "," ++ showF gpBeginMs'
                ++ "," ++ showF gpSkyMs'
                ++ "," ++ showF gpLightMs'
                ++ "," ++ showF gpResidMs'
                ++ "," ++ showF gpLtAttMs'
                ++ "," ++ showF gpLtLiveMs'
                ++ "," ++ showF gpLtJoinMs'
                ++ "," ++ showF gpLtSetMs'
                ++ "," ++ show pfiGpLtAvLN
              PCW.rowPut rb $ "," ++ ms' pfiEvOthPreRefitTk
                ++ "," ++ ms' pfiEvOthRefitTk
                ++ "," ++ ms' pfiEvOthTel120Tk
                ++ "," ++ ms' pfiEvOthTier12Tk
                ++ "," ++ ms' pfiEvOthTel60Tk
                ++ "," ++ ms' pfiEvOthTailTk
              (fSub, aSub, bubbleMs, shRawMs) <- rendererGetGpuSpanIntegrity
              PCW.rowPut rb $ "," ++ show fSub
                ++ "," ++ show aSub
                ++ "," ++ showF (realToFrac bubbleMs :: Float)
                ++ "," ++ showF (realToFrac shRawMs :: Float)
              -- 169-173 [FSPAN] 2026-08-11. gpFenceMs above is a BRACKET, not a wait:
              --               it wraps ALL of rendererPrepareFrame, and
              --               _CORES_ITEMIZED_2026-08-11.md 5.2 found three distinct
              --               blocking mechanisms wearing that one name -- the third,
              --               a vkQueueWaitIdle WHOLE-QUEUE DRAIN per 64 MB atlas
              --               chunk in processPendingAtlasCopies, never measured by
              --               any counter. These five split it.
              --               fspanResidMs = gpFenceMs - (handoff+fence+atlas+other).
              --               The four engine spans tile to the prepareFrame call by
              --               construction, so this residual isolates ONLY FFI/bracket
              --               overhead: BAR P1 wants |resid| < 0.02 ms median. A
              --               non-zero residual means the spans are not wired to the
              --               paths they name -- which is exactly what
              --               OPENGIRL_FSPAN_NEGCTL=1 forces, as the witness.
              --               *** NOT the same quantity as col 124 fenceWaitMs. That
              --               column is last-completed-frame and is lagged by exactly
              --               one frame against every other column on its own row
              --               (r=0.837 at lag -1 vs 0.042 at lag 0); it keeps that
              --               meaning so the existing corpus stays comparable.
              --               fspanFenceMs is the same wait measured same-frame.
              --               Stratify on [PROV] gitSha; never pool the two. ***
              (fsHandoffMs, fsFenceMs, fsAtlasMs, fsOtherMs) <- rendererGetFenceSpans
              let fsHo = realToFrac fsHandoffMs :: Float
                  fsFe = realToFrac fsFenceMs   :: Float
                  fsAt = realToFrac fsAtlasMs   :: Float
                  fsOt = realToFrac fsOtherMs   :: Float
                  fsResid = gpFenceMs' - (fsHo + fsFe + fsAt + fsOt)
              PCW.rowPut rb $ "," ++ showF fsHo
                ++ "," ++ showF fsFe
                ++ "," ++ showF fsAt
                ++ "," ++ showF fsOt
                ++ "," ++ showF fsResid
              -- 174-179 [SUBMITLAT] 2026-08-11, STALL348 Phase 2 instrument A.
              --               The scout's central claim is that ~348 ms sits between
              --               vkQueueSubmit RETURNING and the GPU BEGINNING the command
              --               buffer. Every number behind that claim so far is a LEFTOVER
              --               from a subtraction (fence wait minus GPU span), which is the
              --               shape an artefact takes. These six measure the gap directly,
              --               against a VK_EXT_calibrated_timestamps anchor that puts GPU
              --               ticks and QPC on one axis.
              --               qlatSubmitToStartMs is THE column: the unmeasured gap.
              --               qlatExecMs must equal gpuTotal (col 29). Useful as a coding
              --               check (wrong slot / wrong ts index), NOT as a conversion
              --               check -- the qpcFreq cancels between the two, so they agree
              --               identically whenever the same timestampPeriod is used.
              --               qlatMaxDevMs is the instrument's OWN ERROR BAR, shipped as a
              --               column rather than a footnote: 348 ms beside maxDev 0.001 ms
              --               is a finding; 348 ms beside maxDev 400 ms is a measurement
              --               of the sampling window. IT IS THE ONLY HONEST BOUND ON THE
              --               CONVERSION -- never quote qlatSubmitToStartMs without it.
              --               qpcFrameMs is an ABSOLUTE QPC timestamp in ms (t_fenceSeen),
              --               for row-joining to the external [VIDMM] CSV. NOT a duration
              --               -- never average it. Double-formatted for that reason.
              --               TILING IDENTITY, checked below:
              --                 pre + exec + post - cpuToFence == fspanFenceMs
              --               *** THIS IS NOT A CONVERSION CHECK. *** Every GPU term and
              --               t_submit cancel algebraically, leaving t_fenceSeen -
              --               t_waitStart. An anchor wrong by delta moves pre DOWN and post
              --               UP by the same delta, so the residual stays EXACTLY 0
              --               (verified: injected anchor errors of +12345 / -999 ticks both
              --               give resid 0.000e+00). What it DOES catch is a one-frame
              --               STRADDLE: the render thread writes this row concurrently with
              --               the engine thread's readTimestampResults, since at depth 2
              --               endFrame kicks without joining. Non-zero resid = the qlat set
              --               is from a different frame than fspanFenceMs. That is the V1-f
              --               defect class, and it is the real reason to watch this number.
              --               -1 in ALL SIX = instrument unavailable that frame (extension
              --               missing, pfn null, calibration failed, or the
              --               OPENGIRL_SUBMITLAT=0 opt-out). Ships DEFAULT-ON.
              (qlPre, qlExec, qlPost, qlCpu, qlDev, qlQpc) <- rendererGetSubmitLatency
              PCW.rowPut rb $ "," ++ showD qlPre
                ++ "," ++ showD qlExec
                ++ "," ++ showD qlPost
                ++ "," ++ showD qlCpu
                ++ "," ++ showD qlDev
                ++ "," ++ showD qlQpc
              -- [IN1] cmdRecordMs SUB-SPANS (rung B3, 2026-08-12). END-appended, so no
              -- existing column index shifts.
              --
              -- cmdRecordMs is the second-largest engine-frame phase and ~3 ms of it was
              -- UNATTRIBUTED -- not unmeasured. All six values were filled every frame by
              -- the engine (vk_engine.cpp:8445-8452) and discarded at the FFI boundary,
              -- because renderer_c_api exported only submit/present/acquire.
              --
              -- TILING IDENTITY, and it is this rung's primary bar:
              --   crRgBuild + crTexCopy + crParOver + crImgui + crTail
              --     + (crMtOn ? crMtPar : crMtSer)  ==  cmdRecordMs
              --
              -- crTail (cpuEnd - _cpuAfterImguiSaved) EXISTS BECAUSE THIS BAR CAUGHT ITS
              -- ABSENCE: the first four spans stop at ImGui while cmdRecordMs runs to
              -- cpuEnd, so 5.6 %% of the phase was structurally unattributable. The bar
              -- was not relaxed; the instrument was completed.
              --
              -- ⚠ crMtOn IS A COLUMN, NOT A FOOTNOTE. mtEnabled can flip mid-leg; a
              -- consumer that assumed one MT span would double-count or drop ~3 ms on
              -- exactly the frames where the recording path changed -- the interesting ones.
              --
              -- Same Renderer_GetFrameStats() snapshot as ssboUpdateMs/cmdRecordMs above, so
              -- the sub-spans and their parent are SAME-FRAME by construction. Routing this
              -- through a different snapshot is how the legacy fenceWaitMs column got its
              -- one-frame lag (r=0.837 at lag -1); do not "harmonise" it later.
              (crRg, crTex, crPar, crIg, crMtP, crMtS, crTail, crMtOn)
                <- rendererGetCmdRecordSpans
              PCW.rowPut rb $ "," ++ showF (realToFrac crRg  :: Float)
                ++ "," ++ showF (realToFrac crTex :: Float)
                ++ "," ++ showF (realToFrac crPar :: Float)
                ++ "," ++ showF (realToFrac crIg  :: Float)
                ++ "," ++ showF (realToFrac crMtP :: Float)
                ++ "," ++ showF (realToFrac crMtS :: Float)
                ++ "," ++ showF (realToFrac crTail :: Float)
                ++ "," ++ (if crMtOn then "1" else "0")
              -- [IN1] heartbeat: carry the tiling residual ON THE LINE, same standing-
              -- obligation discipline as [SUBMITLAT]/[FSPAN]. A residual that drifts is the
              -- first sign the sub-spans and cmdRecordMs have come from different frames.
              when (tf `mod` 601 == 0) $ do
                let crLive = if crMtOn then crMtP else crMtS
                    crSum  = crRg + crTex + crPar + crIg + crTail + crLive
                    crRes  = crSum - cmdRecMs
                putStrLn $ "[IN1] f=" ++ show pfiFrameCount
                  ++ " cmdRecord=" ++ showD cmdRecMs
                  ++ " rgBuild=" ++ showD crRg
                  ++ " texCopy=" ++ showD crTex
                  ++ " parOver=" ++ showD crPar
                  ++ " imgui=" ++ showD crIg
                  ++ " tail=" ++ showD crTail
                  ++ " mt=" ++ showD crLive ++ (if crMtOn then "(par)" else "(ser)")
                  ++ " sum=" ++ showD crSum
                  ++ " resid=" ++ showD crRes
                hFlush stdout
              -- [SUBMITLAT] heartbeat. Same discipline as [FSPAN]/[GPUPHASE] below: carry
              -- the residual ON THE LINE as a standing obligation. It reports FRAME
              -- COHERENCE (a one-frame straddle between this row and the engine thread's
              -- readback), NOT conversion correctness -- see the identity note above.
              -- Silent while the instrument is unavailable: an all- -1 row is a legible
              -- state, not something to shout about 300 times a leg.
              when (TPH.telDue 300 120 tf && qlDev >= 0) $ do
                let qlTile  = qlPre + qlExec + qlPost - qlCpu
                    qlResid = qlTile - realToFrac fsFe
                putStrLn $ "[SUBMITLAT] f=" ++ show pfiFrameCount
                  ++ " submit->start=" ++ showD qlPre
                  ++ " exec=" ++ showD qlExec
                  ++ " end->fence=" ++ showD qlPost
                  ++ " cpu->fence=" ++ showD qlCpu
                  ++ " | maxDev=" ++ showD qlDev
                  ++ " | tile=" ++ showD qlTile
                  ++ " vs fspanFence=" ++ showF fsFe
                  ++ " resid=" ++ showD qlResid
                  ++ (if abs qlResid > 0.05 * max 1.0 (realToFrac fsFe :: Double)
                        then " *** STRADDLE: qlat set is from a DIFFERENT FRAME than fspanFence -- do not join these on-row ***"
                        else " (coherent)")
                  -- exec vs gpuTotal catches a coding error (wrong slot, wrong ts index).
                  -- It does NOT test the anchor: qpcFreq cancels between the two forms.
                  ++ " | gpuTotal=" ++ showF (fsTotalGpuMs fs)
                  ++ (if qlExec >= 0 && abs (qlExec - realToFrac (fsTotalGpuMs fs)) > 0.05 * max 1.0 (realToFrac (fsTotalGpuMs fs) :: Double)
                        then " *** EXEC/GPUTOTAL DISAGREE: wrong slot or wrong ts index ***"
                        else "")
              -- [FSPAN] heartbeat. Carries the tiling residual on the line as a proof
              -- obligation, same discipline as [GPUPHASE] below, and names the winning
              -- mechanism so a spike is attributable without post-processing the CSV.
              when (TPH.telDue 300 121 tf) $ do
                let fsDom | fsFe >= fsAt && fsFe >= fsOt && fsFe >= fsHo = "fence"
                          | fsAt >= fsOt && fsAt >= fsHo                 = "atlasDrain"
                          | fsOt >= fsHo                                 = "prepOther"
                          | otherwise                                    = "handoff"
                putStrLn $ "[FSPAN] f=" ++ show pfiFrameCount
                  ++ " gpFence=" ++ showF gpFenceMs'
                  ++ " | handoff=" ++ showF fsHo
                  ++ " fence=" ++ showF fsFe
                  ++ " atlas=" ++ showF fsAt
                  ++ " other=" ++ showF fsOt
                  ++ " | resid=" ++ showF fsResid
                  ++ " dom=" ++ fsDom
              -- [GPUPHASE] heartbeat ( 4.1 rows V1-a + V1-f). Self-identifying,
              -- and it carries residMs as a PROOF OBLIGATION on the line rather
              -- than leaving it to whoever reads the CSV later. Mod-300 so it
              -- interleaves with [SHADOW-TRIG] without either drowning the other.
              when (TPH.telDue 300 122 tf) $ do
                let dom | gpFenceMs' >= gpTexQMs' && gpFenceMs' >= gpBeginMs'
                          && gpFenceMs' >= gpSkyMs' && gpFenceMs' >= gpLightMs' = "fence"
                        | gpTexQMs'  >= gpBeginMs' && gpTexQMs' >= gpSkyMs'
                          && gpTexQMs' >= gpLightMs'                            = "texQ"
                        | gpBeginMs' >= gpSkyMs' && gpBeginMs' >= gpLightMs'    = "begin"
                        | gpSkyMs'   >= gpLightMs'                              = "sky"
                        | otherwise                                             = "light"
                    domMs = maximum [gpFenceMs', gpTexQMs', gpBeginMs', gpSkyMs', gpLightMs']
                    domPct = if gpuPhaseMs' > 0 then domMs / gpuPhaseMs' * 100.0 else 0
                putStrLn $ "[GPUPHASE] f=" ++ show pfiFrameCount
                  ++ " arm=unconditional gpuPhase=" ++ showF gpuPhaseMs'
                  ++ " | fence=" ++ showF gpFenceMs'
                  ++ " texQ=" ++ showF gpTexQMs'
                  ++ " begin=" ++ showF gpBeginMs'
                  ++ " sky=" ++ showF gpSkyMs'
                  ++ " light=" ++ showF gpLightMs'
                  ++ " | resid=" ++ showF gpResidMs'
                  ++ (if abs gpResidMs' > 0.01 * max 1.0 gpuPhaseMs'
                        then " *** P1 FAIL: the five stamps no longer tile the bracket ***"
                        else " (tiles)")
                  ++ " | dominant=" ++ dom ++ " (" ++ showF domPct ++ "%)"
                  ++ " | frameSubmits=" ++ show fSub
                  ++ (if fSub /= 1 then " *** P7 FAIL: mid-frame CPU dependency ***" else "")
                  ++ " auxSubmits=" ++ show aSub
                  ++ " bubble=" ++ showF (realToFrac bubbleMs :: Float)
                  ++ " shadowRaw=" ++ showF (realToFrac shRawMs :: Float)
                  ++ " gpuValid=" ++ show (fsGpuValid fs)
                hFlush stdout
           -- EVICTSPLIT (2026-08-17): the fourteen level-2 leaves of the eviction pass
           -- + the do-nothing ratio + the per-pass worst leaf. END-APPENDED, so no
           -- existing column index shifts. Tiling obligations are listed on the
           -- PerfTraceFrameInputs fields; evictSweepMs is NOT part of any sum.
           PCW.rowPut rb $ "," ++ ms' pfiEvPaStatTk
             ++ "," ++ ms' pfiEvPaPubTk
             ++ "," ++ ms' pfiEvPaFullTk
             ++ "," ++ ms' pfiEvPaDistTk
             ++ "," ++ ms' pfiEvLpGateTk
             ++ "," ++ ms' pfiEvLpSelfTk
             ++ "," ++ ms' pfiEvLpSpineTk
             ++ "," ++ ms' pfiEvLpBudgetTk
             ++ "," ++ ms' pfiEvRfPrepTk
             ++ "," ++ ms' pfiEvRfPassTk
             ++ "," ++ ms' pfiEvT12GraceTk
             ++ "," ++ ms' pfiEvT12T1Tk
             ++ "," ++ ms' pfiEvT12T2Tk
             ++ "," ++ ms' pfiEvT12DrTk
             ++ "," ++ show pfiEvExamN
             ++ "," ++ show pfiEvActN
             ++ "," ++ ms' pfiEvWorstTk
             ++ "," ++ show pfiEvWorstId
             ++ "," ++ ms' pfiEvVisUnionTk
             ++ "," ++ show pfiEvLodExamN
             ++ "," ++ show pfiEvLodDispN
           -- DLBSPLIT (2026-08-17): the twenty level-2 leaves of dlbLoopMs, the nine
           -- walk-vs-act counters, the frame's worst leaf, and the tiling residual.
           --
           -- dlsResidMs is THE TILING PROOF and is deliberately the last column: the
           -- three phase residuals close each phase by subtraction inside
           -- runDrawLoopBody, so what is left here is only the call boundary --
           -- pfiTBeforeCall (stamped by main, before the call) versus the function's
           -- own first statement. A drift in that number means the two stamps have
           -- come apart, not that a leaf is missing.
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) pfiDlsLeafTk
             ++ concatMap (\n -> "," ++ show n) pfiDlsCntN
             ++ "," ++ ms' pfiDlsWorstTk
             ++ "," ++ show pfiDlsWorstId
             ++ "," ++ showF (dlbLoopMs'
                              - sum (map (\t -> fromIntegral t / fromIntegral ptFreq * 1000.0)
                                         pfiDlsLeafTk))
           -- KTSPLIT (2026-08-18): the three leaves of the kept-touch TOUCH half.
           -- END-APPENDED after dlsResidMs so no existing column index shifts.
           PCW.rowPut rb $ "," ++ showF dlKtListMs
                     ++ "," ++ showF dlKtSetMs
                     ++ "," ++ showF dlKtUnionMs
           -- PALRHSPLIT (2026-08-18): the seven interior leaves of palRehomeMs, the
           -- four walk-vs-act counters, this frame's walk CAUSE, and its worst leaf.
           -- END-APPENDED after the KTSPLIT trio, same reason: no existing column
           -- index shifts. No residual column of its own -- prRestMs IS the residual,
           -- closed by subtraction at the call site against the pass's own span, so
           -- the seven leaves tile palRehomeMs exactly.
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) pfiPrLeafTk
             ++ concatMap (\n -> "," ++ show n) pfiPrCntN
             ++ "," ++ show pfiPrCauseId
             ++ "," ++ ms' pfiPrWorstTk
             ++ "," ++ show pfiPrWorstId
           -- SCENESPLIT (2026-08-18): the eleven leaves of sceneMs, the four children of
           -- leaf 9 (evict), the examined-vs-changed counters, the frame's worst leaf,
           -- the pre-t0 snapshot SIBLING, and the tiling residual.
           --
           -- END-APPENDED after dlKtUnionMs so no existing column index shifts.
           --
           -- scResidMs is THE TILING PROOF and is deliberately last. The eleven are edge
           -- differences of one monotone chain, so it should read ~0; a drift means the
           -- tick chain has come apart, not that a leaf is missing. It reads exactly
           -- sceneMs when the leg was run with OPENGIRL_SCENE_PROFILE=0 -- which is the
           -- point: an off-profiler leg announces itself instead of publishing zeros.
           PCW.rowPut rb $ concatMap (\m -> "," ++ showF m) scLeafMs
                     ++ concatMap (\m -> "," ++ showF m) scEvMs
                     ++ concatMap (\n -> "," ++ show n) pfiScCntN
                     ++ "," ++ showF scWorstMs
                     ++ "," ++ show scWorstId
                     ++ "," ++ showF scSnapMs
                     ++ "," ++ showF scResidMs
           -- FRUSTFFISPLIT (2026-08-18): the eight interior leaves of frustFfiMs, the
           -- four FFI-proper-vs-marshal children of leaves 3 and 4, the seven
           -- counters, the bracket's retired thread cycles (the wall-vs-CPU
           -- discriminator that aims the successor rung), the frame's worst leaf, and
           -- the tiling residual.
           --
           -- END-APPENDED after scResidMs so no existing column index shifts.
           --
           -- ffResidMs is deliberately LAST for the same reason scResidMs is: it is
           -- the proof the chain closed. It reads exactly frustFfiMs when the leg ran
           -- with OPENGIRL_FRUSTSPLIT=0, which announces the off-instrument arm
           -- instead of publishing eight silent zeros.
           PCW.rowPut rb $ concatMap (\m -> "," ++ showF m) ffLeafMs
                     ++ concatMap (\m -> "," ++ showF m) ffChildMs
                     ++ concatMap (\n -> "," ++ show n) pfiFrsCntN
                     ++ "," ++ show (pfiFrsCyc `div` 1000)
                     ++ "," ++ showF ffWorstMs
                     ++ "," ++ show ffWorstId
                     ++ "," ++ showF ffResidMs
           -- ADMITMETER (2026-08-18): the slack budget and the five-consumer
           -- admission SIMULATION. Zero behavior change — this prices what
           -- admission WOULD have done. Full rationale, PIN class (FREE), the
           -- consumer table, and the estimator's 19-frame lag are on 'admitBuf'
           -- and 'admitTargetMs' at the top of this module.
           --
           -- END-APPENDED after ffResidMs so no existing column index shifts.
           --
           -- Three modelling choices, each of which biases the counterfactual,
           -- and all three bias it the SAME way — toward understating the win:
           --
           --   A1  deferred work MERGES ADDITIVELY with new work (carry + new,
           --       not max). Deferral conserves cost rather than subsuming it.
           --       A "subsume" model would make deferral look free.
           --   A2  grants are ATOMIC. Nothing in the code today can hand back
           --       half a palette walk — splitting the grain IS parcel P3 — so
           --       a poor result here means "P3 first", not automatically
           --       "design dead".
           --   A3  deferring does not change baseNow. Zero-behavior-change
           --       pricing cannot see second-order effects. Direction unknown.
           --
           -- Priority order snap > feed > pal > lodPres > evict: snap and feed
           -- are closest to arrival CORRECTNESS (a stale feed is a wrong frame,
           -- not merely a late one); eviction and lodPres sit last because P2
           -- proposes gating exactly those two on slack.
           do
             seeded <- peekElemOff admitBuf 0
             ewPrev <- peekElemOff admitBuf 1
             ca1 <- peekElemOff admitBuf 2
             ca2 <- peekElemOff admitBuf 3
             ca3 <- peekElemOff admitBuf 4
             ca4 <- peekElemOff admitBuf 5
             ca5 <- peekElemOff admitBuf 6
             ag1 <- peekElemOff admitBuf 7
             ag2 <- peekElemOff admitBuf 8
             ag3 <- peekElemOff admitBuf 9
             ag4 <- peekElemOff admitBuf 10
             ag5 <- peekElemOff admitBuf 11
             let tkD :: Int64 -> Double
                 tkD x = fromIntegral x / fromIntegral ptFreq * 1000.0
                 mc1   = realToFrac meshSnapMs'  :: Double
                 mc2   = realToFrac feedBuildMs' :: Double
                 mc3   = realToFrac palMs'       :: Double
                 mc4   = tkD pfiEvLodPresTk
                 mc5   = tkD pfiEvEvictPassTk - mc4
                 totD  = realToFrac frameMs'     :: Double
                 -- PROOF OBLIGATION, emitted raw: >= 0 iff the five spans are
                 -- disjoint sub-spans of totalMs.
                 baseNow = totD - (mc1 + mc2 + mc3 + mc4 + mc5)
                 baseNn  = if baseNow > 0 then baseNow else 0
                 -- Strictly lagged: seeded from the first priced frame, then
                 -- never fed the frame it is budgeting.
                 ewUse   = if seeded == 0 then baseNn else ewPrev
                 budget  = let b = admitTargetMs - ewUse in if b > 0 then b else 0
                 ask1 = ca1 + mc1
                 ask2 = ca2 + mc2
                 ask3 = ca3 + mc3
                 ask4 = ca4 + mc4
                 ask5 = ca5 + mc5
                 -- (grant, newCarry, newAge, forced, deferred)
                 dec :: Double -> Double -> Double
                     -> (Double, Double, Double, Int, Int)
                 dec remain ask age
                   | ask <= 0       = (0,   0,   0,       0, 0)
                   | age >= admitK  = (ask, 0,   0,       1, 0)   -- starvation bound
                   | ask <= remain  = (ask, 0,   0,       0, 0)
                   | otherwise      = (0,   ask, age + 1, 0, 1)
                 (g1, nc1, na1, f1, d1) = dec budget          ask1 ag1
                 (g2, nc2, na2, f2, d2) = dec (budget - g1)   ask2 ag2
                 r3 = budget - g1 - g2
                 (g3, nc3, na3, f3, d3) = dec r3              ask3 ag3
                 (g4, nc4, na4, f4, d4) = dec (r3 - g3)       ask4 ag4
                 (g5, nc5, na5, f5, d5) = dec (r3 - g3 - g4)  ask5 ag5
                 simMs  = baseNow + g1 + g2 + g3 + g4 + g5
                 ewNext = ewUse + admitAlpha * (baseNn - ewUse)
                 ageI :: Double -> String
                 ageI x = show (round x :: Int)
             pokeElemOff admitBuf 0 (1 :: Double)
             pokeElemOff admitBuf 1 ewNext
             pokeElemOff admitBuf 2 nc1
             pokeElemOff admitBuf 3 nc2
             pokeElemOff admitBuf 4 nc3
             pokeElemOff admitBuf 5 nc4
             pokeElemOff admitBuf 6 nc5
             pokeElemOff admitBuf 7 na1
             pokeElemOff admitBuf 8 na2
             pokeElemOff admitBuf 9 na3
             pokeElemOff admitBuf 10 na4
             pokeElemOff admitBuf 11 na5
             PCW.rowPut rb $ "," ++ showD admitTargetMs
                       ++ "," ++ showD baseNow
                       ++ "," ++ showD ewUse
                       ++ "," ++ showD budget
                       ++ "," ++ showD ask1 ++ "," ++ showD ask2 ++ "," ++ showD ask3
                       ++ "," ++ showD ask4 ++ "," ++ showD ask5
                       ++ "," ++ showD g1 ++ "," ++ showD g2 ++ "," ++ showD g3
                       ++ "," ++ showD g4 ++ "," ++ showD g5
                       ++ "," ++ ageI na1 ++ "," ++ ageI na2 ++ "," ++ ageI na3
                       ++ "," ++ ageI na4 ++ "," ++ ageI na5
                       ++ "," ++ showD simMs
                       ++ "," ++ show (f1 + f2 + f3 + f4 + f5)
                       ++ "," ++ show (d1 + d2 + d3 + d4 + d5)
           -- SNAPSPLIT (2026-08-18): the eight interior leaves of meshSnapMs, the
           -- two children of the drain loop, the nine counters, the frame's worst
           -- DECODED ITEM and its size, the worst LEAF, and the tiling residual.
           --
           -- END-APPENDED after amDeferN so no existing column index shifts.
           --
           -- HOW TO READ THESE, in one paragraph, because the whole point of the
           -- rung is that the parent number is ambiguous:
           --   snLoopMs  large  =>  DRAIN mass   => arrival volume  => pace intake
           --   snWalkMs  large  =>  WALK mass    => retained set    => fix the memo/derivation
           -- and the two fire together on arrival frames by construction. Divide
           -- snItemsMs by snDecN for the drain's per-item cost, and snWalkMs by
           -- snKeysN for the walk's per-key cost; a per-unit cost that is FLAT as
           -- its denominator rises is a volume problem, one that RISES is a
           -- structure problem. snDeferN > 0 means the 50 ms drain budget was
           -- binding and the loop was TRUNCATED -- which manufactures a flat
           -- per-item cost, so a volume verdict is unsafe on those frames.
           PCW.rowPut rb $ concatMap (\m -> "," ++ showF m) snLeafMs
                     ++ concatMap (\m -> "," ++ showF m) snChildMs
                     ++ concatMap (\n -> "," ++ show n) pfiSnCntN
                     ++ "," ++ showF snWorstItemMs
                     ++ "," ++ show pfiSnWorstBytes
                     ++ "," ++ showF snWorstMs
                     ++ "," ++ show snWorstId
                     ++ "," ++ showF snResidMs
           -- PRIMACTED (2026-08-18): the nine "acted"-vs-"wasted" counters that partition
           -- dlsPrimN (objects entering dispatchPrim). DLBSPLIT §3.3's prerequisite — the
           -- dc/sdc cursors read 0 post-loop-delete, so these measure the loop's REAL
           -- products (volume-cache population, classification, rigged prep) by whether each
           -- was NEW/CHANGED or a no-op. Read against dcFireMask (this frame's invalidation
           -- trigger) on the same row for co-occurrence. END-APPENDED after snResidMs so no
           -- existing column index shifts. All 0 under OPENGIRL_DLBSPLIT=0.
           PCW.rowPut rb $ concatMap (\n -> "," ++ show n) pfiDlsActN
           -- [SEMAX] (2026-08-18): 3 window-aggregate columns, sample-and-hold
           -- from the last [BMAP] window. END-APPENDED after PRIMACTED so no
           -- existing column index shifts. Zero behaviour change.
           (smRatio, smPinned, smSE) <- SeMax.semaxCsvTriple
           PCW.rowPut rb $ "," ++ showF (realToFrac smRatio  :: Float)
                     ++ "," ++ showF (realToFrac smPinned :: Float)
                     ++ "," ++ showF (realToFrac smSE     :: Float)
           -- JOINTPUBSPLIT (2026-08-19): the three-way attribution of the joint-snapshot
           -- publish span. END-APPENDED after seAchieved so no existing column index
           -- shifts. Prereg: _JOINTPUBSPLIT_PREREG_2026-08-19.md.
           --
           -- HOW TO READ THESE, because the whole rung is that the parent number was
           -- ambiguous. jspTotMs is the WHOLE span (what the [JOINTSNAP] log called
           -- pubMs) and the three leaves tile it:
           --   jspWalkMs large => the ~97-entry candidate walk => a HASKELL rung exists
           --   jspFfiMs  large => the engine's n*NJ 64-byte memcpys => nothing here for
           --                      a Haskell rung; say so and stop
           --   jspMapMs  large => the CALL SITE's Map.fromList rebuild => the successor
           --                      rung is a signature change, not a body change
           --
           -- ⚠ These are ZERO on a paced-skip frame, deliberately NOT sticky like the
           -- [JOINTSNAP] log's pubMs. So mean(jspTotMs) over windowed frames is the
           -- PER-FRAME AMORTISED cost and is directly comparable to _AVIDX_RESULT's
           -- 0.3842 ms scResolveMs figure; mean(jspPubN) on the same row is the publish
           -- cadence that amortisation is over. Divide to recover per-publish cost.
           --
           -- jspMapMs is computed by SUBTRACTION and is SIGNED, like scResidMs/prRest: a
           -- negative value means the brackets double-count and no conclusion from these
           -- columns is safe. It is not clamped, so the reader SEES that.
           --
           -- MEASURED 2026-08-19 (6 x 300 s, ~61 av, bluemoon_fogbound): jspTotMs =
           -- 0.0772 ms/frame, walk 0.0156 / ffi 0.0337 / map 0.0280 -- i.e. the whole
           -- publish is 25 % of scResolveMs, not the "almost entirely" that
           -- _AVIDX_RESULT §6.1 predicted. ~0.23 ms/frame of that leaf is still
           -- unattributed and is NOT in the publish. Read these columns before
           -- proposing any publish-side rung.
           PCW.rowPut rb $ "," ++ ms' jpTotTk
                     ++ "," ++ ms' jpWalkTk
                     ++ "," ++ ms' jpFfiTk
                     ++ "," ++ ms' (jpTotTk - jpWalkTk - jpFfiTk)
                     ++ "," ++ show jpPubN
           -- RESOLVESPLIT (2026-08-19): the EIGHT interior leaves of scResolveMs, the
           -- I1-force sub-bracket and object exposure (NON-members), and the tiling
           -- residual. END-APPENDED after jspPubN so no existing column index shifts.
           -- Prereg: _RESOLVESPLIT_PREREG_2026-08-19.md.
           --
           -- WHY THIS EXISTS: JOINTPUBSPLIT measured the joint publish at 25.5 % of
           -- scResolveMs, leaving ~0.226 ms/frame -- 3x the publish -- unattributed.
           -- scResolveMs is spT3-spT2, and those stamps are 628 LINES APART: the leaf
           -- is NOT a resolve (on the shipped DBUF arm the resolve itself is
           -- `pure ([], rbHud rb, 0, empty)`). These columns say what it really is.
           --
           -- HOW TO READ THEM:
           --   rsDispMs large => the worker dispatch. Split it further with rsI1Ms:
           --     rsI1Ms/rsDispMs high => the I1 WHNF force over ALL of objectsRaw
           --       (~19k records EVERY frame). ⚠ Narrowing that force set is a
           --       PIN_SOLE_FORCER claim and the -xn two-threads-one-thunk AV class --
           --       see SceneDoubleBuffer.hs's UNION 2026-08-09 comment BEFORE touching it.
           --     rsI1Ms/rsDispMs low  => the mailbox post (atomicModifyIORef' + the
           --       latest-wins terseMoved/journal union), a different rung entirely.
           --   rsPubMs large  => the publish region; jspTotMs already splits its interior.
           --   rsLatestMs large => taking the worker bundle is blocking; that is a
           --                       WORKER-OVERRUN question, not a render-thread one.
           --   rsTailMs large => the mod-240 periodic PRINTS are on the frame path.
           --
           -- ⚠ rsI1Ms and rsObjN are NOT members of the partition and must never be
           -- summed into the eight (the scEv* / dlKept* convention). rsObjN is a LEVEL
           -- (Map.size, O(1)), not a rate.
           --
           -- rsResidMs is THE TILING PROOF, deliberately last, SIGNED and never
           -- clamped. It reads exactly scResolveMs under OPENGIRL_RESOLVESPLIT=0 --
           -- which is the point: an off-instrument leg announces itself in the residual
           -- instead of publishing silent zeros. ⚠ It is VACUOUS as evidence that the
           -- columns mean what they are named (the eight are edge differences of one
           -- monotone chain, so they tile by construction); the non-vacuous checks are
           -- the prereg's T-2 (rsPubMs cross-checked against the INDEPENDENT jp slab's
           -- jspTotMs), T-3 (rsI1Ms <= rsDispMs) and T-4 (rsI1Ms/rsObjN in 2-100 ns/obj).
           let rsF x = fromIntegral x / fromIntegral ptFreq * 1000.0 :: Float
               rsLeafTks = [ rsHeadTk, rsPubTk, rsProbeTk, rsWiTk
                           , rsLatestTk, rsBindTk, rsDispTk, rsTailTk ]
               -- scResolveMs is SCENESPLIT leaf 2 (scSplitLeafName 2 = "resolve"),
               -- i.e. scLeafMs !! 1. Pattern-matched rather than indexed so a future
               -- change to the eleven cannot turn this into a runtime exception.
               rsParentMs = case scLeafMs of { (_ : r : _) -> r ; _ -> 0 }
               rsResidMs  = rsParentMs - sum (map rsF rsLeafTks)
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) rsLeafTks
                     ++ "," ++ ms' rsI1Tk
                     ++ "," ++ show rsObjNv
                     ++ "," ++ showF rsResidMs
                     -- rsI1HitN: I1-memo pointer-identity HITS this frame (prereg
                     -- section 3.4). APPENDED AFTER rsResidMs on purpose -- rsResidMs
                     -- is conventionally last in its group, but slot POSITION is what a
                     -- corpus query joins on and the attribution legs already shipped
                     -- with rsResidMs at this index. Append-only wins over tidiness.
                     -- 0 every frame with rsObjN > 0 => the map identity never survives
                     -- a frame => THE MEMO IS DEAD and prereg bar 3 kills it.
                     ++ "," ++ show rsI1HitNv
           -- ==================================================================
           -- PHASELEAF-EMIT (rung 1, 2026-08-23) -- 24 columns, appended last.
           -- ==================================================================
           --
           -- THREE GROUPS, and they do NOT have the same evidential status. Say
           -- which is which, because a residual that tiles by construction is not
           -- a proof and the rsResidMs comment above already had to make this
           -- point once.
           --
           --   request (11 cols): reqPre + [6 inner leaves] + reqRadResid + reqDisp
           --     + reqPost == requestMs, and reqResidMs prints the signed
           --     difference. The outer bracket (reqPreMs / reqDispMs / reqPostMs)
           --     and the inner six come from TWO INDEPENDENT QPC CHAINS -- the
           --     inner one is taken inside AssetCollect.requestAssetDownloads --
           --     so reqRadResidMs (outer call bracket minus inner bracket) is a
           --     REAL obligation: it is call/return overhead only, and it grows if
           --     anyone adds work inside that function ahead of its first stamp.
           --     reqResidMs is then vacuous-by-arithmetic and is emitted anyway,
           --     because a column that is structurally 0.0000 is the cheapest
           --     possible tripwire for a future edit that breaks the chain.
           --
           --   collect (8 cols): eight edge differences of ONE monotone chain.
           --     They tile BY CONSTRUCTION; there is no residual column because a
           --     residual here would be vacuous AND misleading. The non-vacuous
           --     check on this group is external: colDirty+..+colTail must equal
           --     the pre-existing collectMs column, which is computed from the
           --     SAME endpoints -- so what it actually tests is that OpenGirl
           --     handed us the stamps it thinks it did. ⚠ On a collect-cache-HIT
           --     frame the pub/infr/hud refs still hold tCollectFold, so colPub,
           --     colInfr and colHud read 0.0000 and colTail carries the branch.
           --     Zeros there are the CACHED BRANCH, not a broken instrument.
           --
           --   anim (5 cols): same construction, same status as collect.
           --
           -- ⚠ ATTRIBUTION IS AT THE FORCE SITE. Haskell laziness means a leaf is
           -- billed where a thunk is forced, not where it is bound: the request
           -- pass's four sorted priority lists are bound in the sig leaf and
           -- forced in the tex/mesh leaves, and animatedAvatars is bound in anim
           -- leaf 3 and forced in leaf 4. These columns answer "what does this
           -- region cost", not "which line allocated it".
           -- PHASELEAF OFF arm (OPENGIRL_PHASELEAF=0): omit this entire 24-field
           -- suffix. The stamps remain untouched; this gate only prevents their
           -- formatting and CSV write, matching the conditional header above.
           let phZ  v = if phaseLeafOn then showF v else "0.0000"
               phZT t = if phaseLeafOn then ms' t  else "0.0000"
               phF x = fromIntegral x / fromIntegral ptFreq * 1000.0 :: Float
               reqPreMs   = phF (pfiTReqRadS - pfiTOracle)
               reqDispMs  = phF (pfiTReqTex  - pfiTReqRadE)
               reqPostMs  = phF (pfiTReq     - pfiTReqTex)
               reqRadResid = phF (pfiTReqRadE - pfiTReqRadS) - phF pfiReqInnerTk
               reqLeafSum = reqPreMs + phF pfiReqSigTk + phF pfiReqBakedTk
                            + phF pfiReqTexTk + phF pfiReqMeshTk + phF pfiReqMatTk
                            + phF pfiReqScTk + reqRadResid + reqDispMs + reqPostMs
               -- the parent recomputed from its own endpoints (identical to the
               -- requestMs column emitted at the head of this row), rather than
               -- reaching for the outer let's requestMs' -- one fewer scope to
               -- depend on, and the arithmetic is the same three tokens.
               reqParentMs = phF (pfiTReq - pfiTOracle)
               reqResidMs = reqParentMs - reqLeafSum
           -- Every leaf is emitted together or omitted together. This is deliberately
           -- an emission-only gate: collect and reqPost stamps still exist in the OFF
           -- arm, but none of their values are formatted into the 386-column row.
           when phaseLeafOn $ PCW.rowPut rb $ "," ++ phZ reqPreMs
                     ++ "," ++ phZT pfiReqSigTk
                     ++ "," ++ phZT pfiReqBakedTk
                     ++ "," ++ phZT pfiReqTexTk
                     ++ "," ++ phZT pfiReqMeshTk
                     ++ "," ++ phZT pfiReqMatTk
                     ++ "," ++ phZT pfiReqScTk
                     ++ "," ++ phZ reqDispMs
                     ++ "," ++ showF reqPostMs
                     ++ "," ++ phZ reqRadResid
                     ++ "," ++ phZ reqResidMs
                     ++ "," ++ ms' (pfiTCollDirty - pfiTSnap2)
                     ++ "," ++ ms' (pfiTCollPrune - pfiTCollDirty)
                     ++ "," ++ ms' (pfiTCollBook  - pfiTCollPrune)
                     ++ "," ++ ms' (pfiTCollFold  - pfiTCollBook)
                     ++ "," ++ ms' (pfiTCollPub   - pfiTCollFold)
                     ++ "," ++ ms' (pfiTCollInfr  - pfiTCollPub)
                     ++ "," ++ ms' (pfiTCollHud   - pfiTCollInfr)
                     ++ "," ++ ms' (pfiTCollect   - pfiTCollHud)
                     ++ "," ++ phZT (pfiTAnim1     - pfiTDrawSetup)
                     ++ "," ++ phZT (pfiTAnim2     - pfiTAnim1)
                     ++ "," ++ phZT (pfiTAnim3     - pfiTAnim2)
                     ++ "," ++ phZT (pfiTAnim4     - pfiTAnim3)
                     ++ "," ++ phZT (pfiTAnimDone  - pfiTAnim4)
           -- Mission 45 camera path. Same showF (4 dp) as every other float
           -- column, so "the checksum matches" and "the columns match" are the
           -- same claim at the same resolution.
           when cameraTraceOn $ do
             let (camEX, camEY, camEZ) = pfiCamEye
             PCW.rowPut rb $ "," ++ showF pfiCamYaw
                       ++ "," ++ showF pfiCamPitch
                       ++ "," ++ showF pfiCamDist
                       ++ "," ++ showF camEX
                       ++ "," ++ showF camEY
                       ++ "," ++ showF camEZ
                       ++ "," ++ show pfiCamStressSeg
                       ++ "," ++ showF pfiCamDollyM
                       ++ "," ++ showF pfiCamGndY
           -- M46 R0 append-only leaves.  takeVramFillCsv also returns this
           -- frame's measured PIN_RENDER mass for the SE_max denominator.
           (vramFillSuffix, vramFillMs) <- VF.takeVramFillCsv pfiFrameCount
           PCW.rowPut rb vramFillSuffix
           -- PALPREP-LEAVES (2026-09-04): END-APPENDED after the VramFill suffix.
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) pfiPpLeafTk
                     ++ concatMap (\n -> "," ++ show n) pfiPpCntN
           -- PRIMSPLIT rung 0b (2026-09-04): END-APPENDED after the palPrep suffix.
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) pfiDlsPrimSplitTk
           -- PIN_RENDER; frame tag rejects a previous build's sample.
           feedBuildSuffix <- feedBuildPerfFor pfiFrameCount
           PCW.rowPut rb feedBuildSuffix
           CI.collectInfrCsv pfiFrameCount >>= PCW.rowPut rb
           PCW.rowPut rb $ "," ++ showF (realToFrac palSkinBatchMs :: Float)
           -- PIN_RENDER: append-only, same order as the header; frame-tagged.
           DrawLoopFFI.drawLoopPerfFor pfiFrameCount >>= PCW.rowPut rb
           PCW.rowPut rb $ PP.palPushCsv palPushPerf
           -- DP-RELOCATE rung 2: the three per-frame regressors, END-APPENDED so every
           -- older column keeps its index. Read-and-reset here (to -1, not 0) on EVERY
           -- frame, the same discipline as takeEvictSplit: the reset is what makes a
           -- frame's columns ITS OWN rather than the last even frame's, and -1 vs 0 is
           -- what keeps "no pass this frame" distinguishable from "measured zero".
           (dpChunkNv, dpHitsNv, dpSizeNv) <- PS.takeDpRegressors
           PCW.rowPut rb $ "," ++ show dpChunkNv
                     ++ "," ++ show dpHitsNv
                     ++ "," ++ show dpSizeNv
           -- PALGATE-LEAVES (R4, 2026-09-14): append-only, LAST.
           let pgResidMs = fromIntegral pfiPalGateTk / fromIntegral ptFreq * 1000.0
                         - sum (map (\t -> fromIntegral t / fromIntegral ptFreq * 1000.0)
                                    pfiPgLeafTk) :: Float
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) pfiPgLeafTk
                     ++ "," ++ showF pgResidMs
                     ++ "," ++ show pfiPgStillN
           -- PGDRAIN-LEAVES (R4 level 2): append-only, LAST. pgDrainMs is
           -- 'pfiPgLeafTk !! 1'; pattern-matched rather than indexed so a future
           -- change to the six cannot turn this into a runtime exception.
           let pgDrainTk = case pfiPgLeafTk of { (_ : d : _) -> d ; _ -> 0 }
               pgdResidMs = fromIntegral pgDrainTk / fromIntegral ptFreq * 1000.0
                          - sum (map (\t -> fromIntegral t / fromIntegral ptFreq * 1000.0)
                                     pfiPgdLeafTk) :: Float
           PCW.rowPut rb $ concatMap (\t -> "," ++ ms' t) pfiPgdLeafTk
                     ++ "," ++ showF pgdResidMs
           -- RUNG 0 (2026-09-21, dC): the per-stage pipeline profile. Pure derivation from
           -- stamps already in this record -- ZERO new QPC reads.
           let pipeMs a b = fromIntegral (b - a) / fromIntegral ptFreq * 1000.0 :: Float
               pipeScene   = pipeMs pfiT0        pfiTScene
               pipeCollect = pipeMs pfiTSnap2    pfiTCollect
               pipeBuild   = pipeMs pfiTDrawSetup pfiTAnimDone
               pipeRec     = pipeMs pfiTAnimDone  pfiTEndFrame
               -- Readiness: the mesh-snapshot window (== the CSV's meshSnapMs). A SUB-window of the
               -- pre-collect phase, so it is deliberately NOT a critical-path candidate.
               pipeReady   = pipeMs pfiTSnap0 pfiTSnap1
               pipeCrit    = fst (foldl1 (\a b -> if snd b > snd a then b else a)
                                         [(0::Int, pipeScene), (1, pipeCollect),
                                          (2, pipeBuild), (3, pipeRec)])
               pipeSdbTot  = Map.size pfiNearbyAll
               -- Draw-build reuse = the draw loop's OWN walked/reused pair (dlsCntN: obj, skipNR, ...).
               -- Increment 1 refused a ratio built from pfiDrawCount+pfiSkinnedDrawCount (3 on a
               -- 17,307-object scene); this vector is named field-by-field at its declaration.
               pipeBuildTot  = case pfiDlsCntN of { (o:_)   -> fromIntegral o ; _ -> (-1) }
               pipeBuildSame = case pfiDlsCntN of { (_:s:_) -> fromIntegral s ; _ -> (-1) }
           PCW.rowPut rb $ "," ++ showF pipeScene ++ "," ++ showF pipeCollect
                     ++ "," ++ showF pipeBuild ++ "," ++ showF pipeRec ++ "," ++ showF pipeReady
                     ++ "," ++ show pipeCrit
                     ++ "," ++ show pfiPipeSdbChg ++ "," ++ show pipeSdbTot
                     ++ "," ++ show pipeBuildSame ++ "," ++ show pipeBuildTot
           -- [VOLUMETRIC V1] 2026-10-03: PIN_RENDER, append-only, LAST, same order as the header.
           volumetricMs <- rendererGetGpuVolumetricMs
           PCW.rowPut rb $ "," ++ showF (realToFrac volumetricMs :: Float)
           -- [CHG5 lane M 10-07] DECCORE cost columns (engine read-and-reset per row), append-only, LAST.
           (ladFlips, ladLaneDraws, ladSsboN, ladTick) <- allocaBytes 32 $ \lcBuf -> do
               c_engine_ladder_cost_frame lcBuf
               (,,,) <$> peekElemOff lcBuf 0 <*> peekElemOff lcBuf 1 <*> peekElemOff lcBuf 2 <*> peekElemOff lcBuf 3
           PCW.rowPut rb $ "," ++ show (ladFlips :: Word64) ++ "," ++ show (ladLaneDraws :: Word64)
                     ++ "," ++ show (ladSsboN :: Word64) ++ "," ++ show (ladTick :: Word64)
           -- [JOINWAIT] 2026-10-30: append-only, LAST, same order as the header.
           PCW.rowPut rb $ "," ++ showF (realToFrac joinWaitMs :: Float)
           -- [BODYVIEW] 2026-11-01: append-only, LAST, same order as the header.
           PCW.rowPut rb $ "," ++ showF (realToFrac bvBodyMs :: Float) ++ "," ++ showF (realToFrac bvBuildMs :: Float)
                     ++ "," ++ showF (realToFrac bvWakeMs :: Float) ++ "," ++ showF (realToFrac bvDoneWakeMs :: Float)
                     ++ "," ++ showF (realToFrac bvMcyc :: Float) ++ "," ++ showF (realToFrac bvCpuMs :: Float)
           -- [REFIT-DEMOTE] 2026-11-06: append-only, LAST, same order as the header. PIN_RENDER: the
           -- governor's render-thread scalars, read on the row writer (render thread), no new thunk.
           govFrac <- rendererTextureDeviceFrac
           PCW.rowPut rb $ "," ++ showF (maybe (-1) fst govFrac)
           -- [DLPSPLIT] 2026-11-19 (lane-HPC, DL-0): append-only, LAST, same order as the header. Stamps only.
           let dlpMs :: Int64 -> Int64 -> String
               dlpMs a b = showF (fromIntegral (b - a) / fromIntegral ptFreq * 1000.0 :: Float)
           PCW.rowPut rb $ "," ++ dlpMs pfiTDlXform pfiTDlpCtx ++ "," ++ dlpMs pfiTDlpCtx pfiTDlpSets
                     ++ "," ++ dlpMs pfiTDlpSets pfiTDlpDelta ++ "," ++ dlpMs pfiTDlpDelta pfiTDlpCensus
                     ++ "," ++ dlpMs pfiTDlpCensus pfiTDlpTel ++ "," ++ dlpMs pfiTDlpCloud pfiTDlpTexPart
                     ++ "," ++ dlpMs pfiTDlpTexPart pfiTDlpParent ++ "," ++ dlpMs pfiTDlpParent pfiTBeforeCall
           -- [DLPSPLIT] DL-0b: append-only, LAST, same order as the header.
           PCW.rowPut rb $ "," ++ dlpMs pfiTDlpTel pfiTDlpFailTex ++ "," ++ dlpMs pfiTDlpFailTex pfiTDlpCloud
                     ++ "," ++ show pfiPpSrcN ++ "," ++ show pfiPpPosedN ++ "," ++ show pfiPpMovedN
           -- [DL-1b]: append-only, LAST, same order as the header.
           PCW.rowPut rb $ "," ++ show pfiPpPendN ++ "," ++ show pfiPpSnapPaid
           -- [GBSPAN]: append-only, LAST, same order as the header. PIN_RENDER: a read of the engine's
           -- FrameStats snapshot on the row writer (render thread), no new thunk.
           (gbSi, gbSd, gbKi, gbKd) <- rendererGetGbufSpanCounts
           PCW.rowPut rb $ "," ++ show (round gbSi :: Int64) ++ "," ++ show (round gbSd :: Int64)
                     ++ "," ++ show (round gbKi :: Int64) ++ "," ++ show (round gbKd :: Int64)
           PCW.rowFinish rb >>= PCW.csvRow th
           -- Standing PBR GP purity witness. The resolver's cumulative atomics
           -- are unconditional; this 300-row heartbeat is diagnostics-only.
           when (TPH.telDue 300 123 tf) $ do
             (pbrSeen, pbrActive, pbrFallback) <- sceneGetPbrPopulation
             putStrLn $ "[PBR-POP] f=" ++ show pfiFrameCount
               ++ " seenTotal=" ++ show pbrSeen
               ++ " activeTotal=" ++ show pbrActive
               ++ " fallbackTotal=" ++ show pbrFallback
             ((ovrOn, ovrOff, ovrOnly), (ovrOnF, ovrOffF, ovrOnlyF, ovrFallF))
               <- sceneGetOvrFallthrough
             putStrLn $ "[OVR-FALL] f=" ++ show pfiFrameCount
               ++ " pbrOnTotal=" ++ show ovrOn
               ++ " pbrOffTotal=" ++ show ovrOff
               ++ " overrideOnlyTotal=" ++ show ovrOnly
               ++ " pbrOnFaces=" ++ show ovrOnF
               ++ " pbrOffFaces=" ++ show ovrOffF
               ++ " overrideOnlyFaces=" ++ show ovrOnlyF
               ++ " fallFaces=" ++ show ovrFallF
             hFlush stdout
           -- [SEMAX] PIN_RENDER accumulate (render thread, perf path): this
           -- frame's lodPresMs (ms' pfiEvLodPresTk) + imguiMs (tSubmitDone-
           -- tPanelsDone) + M46 R0 observer ms. All are already forced for
           -- the CSV row; this adds no new force.
           SeMax.semaxAccumPinRender
             ( fromIntegral pfiEvLodPresTk / fromIntegral ptFreq * 1000.0
             + fromIntegral (pfiTSubmitDone - pfiTPanelsDone) / fromIntegral ptFreq * 1000.0
             + vramFillMs )
           -- [SEMAX] declaration gap (lane-HPSCENE 12-08): N1 fbFeed + N3 fbBuild + N5 fbAddGraph,
           -- PIN_SEQ / PIN_RENDER by their own comments. Strict Int64 fields of this row; no new force.
           SeMax.semaxAccumDeclared
             ( fromIntegral (pfiFbFeedTk + pfiFbBuildTk + pfiFbAddGraphTk) / fromIntegral ptFreq * 1000.0 )
           modifyIORef' ptTraceFrameRef (+1)
           -- (The every-60-rows flush, so a taskkill loses at most ~60 rows, now
           -- runs on the writer thread: [PERFCSV-OFFTHREAD].)
           -- [CYCLE-ROW]: row 9000 is out; close the cycle now, so the NEXT frame is row 1 of the next cycle.
           when (tf + 1 == 9000) closeTraceCycle
         else closeTraceCycle   -- unreachable (the reopen resets tf to 0); a stray tf >= 9000 still closes, never loops

  -- ==========================================================================
  -- [TRACE-HB] — rung-0 heartbeat + stall self-heal (2026-07-26, BoxName)
  -- ==========================================================================
  -- Every 600 frames: flush, then stat the file ON DISK and compare with the
  -- previous heartbeat.
  --
  -- ⚠ The witness is BYTES ON DISK, never 'ptTraceFrameRef'. The row counter
  -- is incremented by the same code path that silently wrote nothing for
  -- ~5900 frames, so a row-counter heartbeat would have reported that arm
  -- healthy the whole way down. Cross-checking rows against bytes is the
  -- point: rows climbing while bytes are flat IS the failure signature.
  --
  -- Detection is deliberately mechanism-agnostic. The lost arm produced no
  -- evidence of a thrown exception — the writes were entered and yielded
  -- nothing — so a 'try' around the write would not have caught it. Watching
  -- the artifact catches every mechanism, including ones we have not named.
  --
  -- On a stall: LOUD, then close and clear the handle so the next frame opens
  -- a FRESH file ('pickFreeTracePath' guarantees a new name) and the rest of
  -- the arm is still recorded. A wedged writer costs the whole arm; a healed
  -- one costs a seam.
  --
  -- [PERFCSV-OFFTHREAD] 2026-11-05: the flush + both stats + the line + the
  -- stall decision now run on the WRITER thread (a heartbeat flush was itself
  -- a synchronous disk write on hs-render). Two size witnesses still, a stall
  -- only if BOTH are flat ('getFileSize' is handle-independent but Windows can
  -- report stale directory metadata under an open write handle; 'hFileSize' is
  -- accurate but handle-coupled). On a stall the writer closes its file and
  -- posts FreshFile; 'runPerfTraceOpen' then clears the handle + path here, so
  -- the next open mints a fresh name, as before. The line gains
  -- written= / drops= / lost= / qKB= (the queue's own witnesses).
  when (pfiFrameCount `mod` 600 == 0) $ do
    mHbH <- readIORef ptTraceHandleRef
    case mHbH of
      Nothing -> pure ()
      Just th -> do
        rows <- readIORef ptTraceFrameRef
        PCW.csvHeartbeat th pfiFrameCount rows

  -- Spike detection: log full breakdown for any frame > 500ms
  when (pfiDiagOn && frameMs' > 500.0) $ do
    let ms x = showF (fromIntegral x / fromIntegral ptFreq * 1000.0 :: Float)
    let spikeLine = "[SPIKE] F" ++ show pfiFrameCount ++ " " ++ showF frameMs' ++ "ms"
          ++ " scene=" ++ ms (pfiTScene-pfiT0)
          ++ " req=" ++ ms (pfiTReq-pfiTScene)
          ++ " anim=" ++ ms (pfiTAnimDone-pfiTReq)
          ++ " cacheChk=" ++ ms (pfiTPreLoop-pfiTAnimDone)
          ++ " mainLoop=" ++ ms (pfiTPostLoop-pfiTPreLoop)
          ++ " eyeLash=" ++ ms (pfiT1-pfiTPostLoop)
          ++ " gpu=" ++ ms (pfiT2-pfiT1)
          ++ " hud=" ++ ms (pfiTHudDone-pfiT2)
          ++ " endFrame=" ++ ms (pfiTEndFrame-pfiTHudDone)
          ++ " gc=" ++ ms (pfiT3-pfiTEndFrame)
          ++ (if pfiDrawCacheHit then " DRAW$" else if pfiSgWalking then " SG-WALK" else " MISS")
    putStrLn spikeLine
    hPutStrLn ptPerfLogH spikeLine
    hFlush stdout

  -- Log diagnostics every 'perfCadence' frames (~once/sec). PHASELEAF: 61, prime
  -- (was 60, which is divisible by every live period on this path). See 'perfCadence'.
  when (pfiDiagOn && pfiFrameCount `mod` perfCadence == 0) $ do
    let ms x = showF (fromIntegral x / fromIntegral ptFreq * 1000.0 :: Float)
        -- PHASELEAF OFF arm: the new stamps are 0, so their differences are large
        -- negatives. Print 0.0000 rather than nonsense (same reason as the CSV).
        msZ x = if phaseLeafOn then ms x else "0.0000"
    (texDec', texFail', texActive') <- textureCacheStats ptTexCache
    (mshDec', mshFail', mshActive', _) <- meshCacheStats ptMeshCache
    gpuProc' <- readIORef ptGpuProcessedRef
    let pending' = max 0 (texDec' - gpuProc')
        fps = fromIntegral ptFreq / fromIntegral (max 1 (pfiT3 - pfiT0)) :: Float
    putStrLn $ "[F" ++ show pfiFrameCount ++ "] "
             ++ showF fps ++ "fps "
             ++ show pfiDrawCount ++ "draws "
             ++ show pfiSkinnedDrawCount ++ "skinned "
             ++ show pfiCulledCount ++ "culled"
             ++ " | scene=" ++ ms (pfiTScene-pfiT0)
             ++ " req=" ++ ms (pfiTReq-pfiTScene)
             ++ " draw=" ++ ms (pfiT1-pfiTReq)
             ++ " gpu=" ++ ms (pfiT2-pfiT1)
             ++ " sub=" ++ ms (pfiT3-pfiT2)
             ++ " | tex:" ++ show texDec' ++ "ok "
             ++ show texFail' ++ "fail "
             ++ show texActive' ++ "dl "
             ++ show pending' ++ "pend "
             ++ show pfiGpuUploaded ++ "gpu/f"
             ++ " | mesh:" ++ show mshDec' ++ "ok "
             ++ show mshFail' ++ "fail "
             ++ show mshActive' ++ "dl"
    -- Sub-timing breakdown
    let betweenMs = if pfiPrevFrameEnd > 0
          then fromIntegral (pfiT0 - pfiPrevFrameEnd) / fromIntegral ptFreq * 1000.0 :: Float
          else 0
        pumpMs = fromIntegral (pfiTAfterPump - pfiTFrameStart) / fromIntegral ptFreq * 1000.0 :: Float
        camMs = fromIntegral (pfiT0 - pfiTAfterPump) / fromIntegral ptFreq * 1000.0 :: Float
    let perfLine = "  [PERF] between=" ++ showF betweenMs
             ++ "(pump=" ++ showF pumpMs ++ " cam=" ++ showF camMs ++ ")"
             ++ " scene=" ++ ms (pfiTSnap0-pfiT0)
             ++ " meshSnap=" ++ ms (pfiTSnap1-pfiTSnap0)
             ++ " gltfSnap=" ++ ms (pfiTSnap2-pfiTSnap1)
             ++ " collect=" ++ ms (pfiTCollect-pfiTSnap2)
             -- PHASELEAF (2026-08-23): the old reqTex/reqBaked/reqRest triple is
             -- GONE. It read as a three-way split and was not one -- OpenGirl set
             -- tReqBaked := tReqTex when the two baked calls collapsed into one, so
             -- reqBaked printed 0.00 on every frame this project has ever logged and
             -- reqRest was a lone pokePhase. reqTex carried the whole 7.29 % phase
             -- and the line said "split". These six are the real interior; the CSV
             -- carries the same six per-frame plus reqPre/reqDisp/reqPost.
             ++ " req(sig=" ++ msZ pfiReqSigTk
             ++ " bak=" ++ msZ pfiReqBakedTk
             ++ " tex=" ++ msZ pfiReqTexTk
             ++ " msh=" ++ msZ pfiReqMeshTk
             ++ " mat=" ++ msZ pfiReqMatTk
             ++ " scl=" ++ msZ pfiReqScTk
             ++ " disp=" ++ msZ (pfiTReqTex-pfiTReqRadE) ++ ")"
             ++ " coll(dty=" ++ ms (pfiTCollDirty-pfiTSnap2)
             ++ " prn=" ++ ms (pfiTCollPrune-pfiTCollDirty)
             ++ " bok=" ++ ms (pfiTCollBook-pfiTCollPrune)
             ++ " fld=" ++ ms (pfiTCollFold-pfiTCollBook)
             ++ " pub=" ++ ms (pfiTCollPub-pfiTCollFold)
             ++ " inf=" ++ ms (pfiTCollInfr-pfiTCollPub)
             ++ " hud=" ++ ms (pfiTCollHud-pfiTCollInfr)
             ++ " tal=" ++ ms (pfiTCollect-pfiTCollHud) ++ ")"
             ++ " | sculptSnap=" ++ ms (pfiTDrawSetup-pfiTReq)
             ++ " anim=" ++ ms (pfiTAnimDone-pfiTDrawSetup)
             -- PHASELEAF: animMs had no interior at all before this rung.
             ++ "(ctl=" ++ msZ (pfiTAnim1-pfiTDrawSetup)
             ++ " fet=" ++ msZ (pfiTAnim2-pfiTAnim1)
             ++ " tck=" ++ msZ (pfiTAnim3-pfiTAnim2)
             ++ " reg=" ++ msZ (pfiTAnim4-pfiTAnim3)
             ++ " tal=" ++ msZ (pfiTAnimDone-pfiTAnim4) ++ ")"
             ++ " pal=" ++ ms (pfiTPreLoop-pfiTAnimDone)
             ++ " drawLoop=" ++ ms (pfiT1-pfiTPreLoop)
             ++ " palette=" ++ ms pfiPaletteTime
             ++ " | gpu=" ++ ms (pfiT2-pfiT1)
             ++ " submit=" ++ ms (pfiTMainSubmit-pfiT2)
             ++ " panels=" ++ ms (pfiTPanelsDone-pfiTPanelsStart)
             ++ " cmds=" ++ show pfiUiCmdCount
             ++ " imgui=" ++ ms (pfiTSubmitDone-pfiTPanelsDone)
             ++ " hud=" ++ ms (pfiTHudDone-pfiTMainSubmit)
             ++ " endFrame=" ++ ms (pfiTEndFrame-pfiTHudDone)
             ++ " gc=" ++ ms (pfiT3-pfiTEndFrame)
             ++ " xf"
             ++ (if pfiDrawCacheHit then " DRAW$"
                 else if pfiSgWalking then " SG-WALK"
                 else " d!" ++ (if pfiPrevGpuUploads /= 0 then "T" else "")
                       ++ (if pfiVisFP /= pfiCachedVisFP then "V" else "")
                       ++ (if not pfiCachedDrawBuilt then "0" else ""))
             ++ (if pfiHudCacheHit then " HUD$" else
                  " h!" ++ (if pfiGpuUploaded /= 0 then "T" else "")
                       ++ (if pfiHudFP /= pfiCachedHudFP then "F" else "")
                       ++ (if pfiCachedHudDC <= 0 then "0" else ""))
             ++ (if pfiShouldRebuildUI then " UI!" else " UI$")
    -- Read and reset frame time window stats
    winMin <- readIORef ptFrameMinRef
    winMax <- readIORef ptFrameMaxRef
    winSum <- readIORef ptFrameSumRef
    writeIORef ptFrameMinRef 999999
    writeIORef ptFrameMaxRef 0
    writeIORef ptFrameSumRef 0
    let winAvgMs = fromIntegral winSum / (60.0 * fromIntegral ptFreq) * 1000.0 :: Float
        winMinMs = fromIntegral winMin / fromIntegral ptFreq * 1000.0 :: Float
        winMaxMs = fromIntegral winMax / fromIntegral ptFreq * 1000.0 :: Float
        winAvgFps = if winAvgMs > 0.01 then 1000.0 / winAvgMs else 0 :: Float
    let frameLine = "[F" ++ show pfiFrameCount ++ "] "
             ++ showF winAvgFps ++ "avg "
             ++ showF fps ++ "fps "
             ++ show pfiDrawCount ++ "draws "
             ++ show pfiSkinnedDrawCount ++ "skinned "
             ++ show pfiCulledCount ++ "culled"
             ++ " | min=" ++ showF winMinMs
             ++ " max=" ++ showF winMaxMs
             ++ " avg=" ++ showF winAvgMs
    putStrLn perfLine
    -- C++ scene graph stats
    cppObjCount <- sceneGetCount
    putStrLn $ "  [SCENE] cpp_objects=" ++ show cppObjCount
             ++ " nearby=" ++ show (Map.size pfiNearbyAll)
    -- Write to perf log file (readable by tools)
    hPutStrLn ptPerfLogH frameLine
    hPutStrLn ptPerfLogH perfLine
    volFails <- readIORef ptVolFailRef
    volCacheSize <- Map.size <$> readIORef ptVolCacheRef
    sculptCount <- readIORef ptSculptCountRef
    paramCount <- readIORef ptParamCountRef
    when (volFails > 0 || volCacheSize > 0 || sculptCount > 0 || paramCount > 0) $
      putStrLn $ "  vol: " ++ show volCacheSize ++ " cached, " ++ show volFails ++ " fails"
        ++ " | sculpt=" ++ show sculptCount ++ " param=" ++ show paramCount
    -- GPU resource tracking: mesh buffers (2 per mesh = VB+IB)
    -- Session-32: telemetry only cares about size; distance ordering not needed.
    meshSnapshotSize <- Map.size <$> snapshotMeshCache ptMeshCache Map.empty
    palCacheSize <- Map.size <$> readIORef ptPerMeshPaletteCache
    matCacheSize <- Map.size <$> readIORef ptMatCacheRef
    let gpuBufEstimate = volCacheSize * 2 + meshSnapshotSize * 2
        gpuLine = "  [GPU] ~" ++ show gpuBufEstimate ++ " bufs (vol=" ++ show volCacheSize
          ++ " mesh=" ++ show meshSnapshotSize ++ " pal=" ++ show palCacheSize
          ++ " mat=" ++ show matCacheSize
          ++ " tex=" ++ show texDec' ++ ")"
    putStrLn gpuLine
    hPutStrLn ptPerfLogH gpuLine
    hFlush ptPerfLogH
    crashPhase <- peek ptCrashPhasePtr
    autoTPs <- readIORef ptAutoTPCountRef
    putStrLn $ "  [PHASE] last=" ++ show crashPhase
      ++ (if autoTPs > 0 then " autoTP=" ++ show autoTPs else "")
    hFlush stdout
    -- Scene health check: runs once after downloads settle
    healthDone <- readIORef ptHealthCheckDoneRef
    when (not healthDone && pfiFrameCount >= 600
          && texActive' == 0
          && (mshDec' + fromIntegral sculptCount) > 20) $ do
      writeIORef ptHealthCheckDoneRef True
      let allSOs = Map.elems pfiNearbyAll
      volCacheMap <- readIORef ptVolCacheRef
      -- Session-32: non-render path (periodic health check); distance ordering not needed.
      meshSnapshot <- snapshotMeshCache ptMeshCache Map.empty
      sculptSnapshot <- snapshotSculptCache ptSculptCache
      let report = runSceneHealthCheck allSOs meshSnapshot sculptSnapshot volCacheMap
      mapM_ ptLogConsole (formatHealthReport report)
      hFlush stdout
-- INLINABLE (not INLINE): ~320-LOC body, 1x/frame; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. Perf logging, not TP-scene-resolve.
{-# INLINABLE runPerfTrace #-}

-- ---------------------------------------------------------------------------
-- Local helper
-- ---------------------------------------------------------------------------

showF :: Float -> String
showF x = showFFloat (Just 4) x ""
{-# INLINE showF #-}

-- | [SUBMITLAT] 2026-08-11. Same 4-decimal shape as 'showF', but Double all the way
-- through, and that is LOAD-BEARING for exactly one column: @qpcFrameMs@ is an ABSOLUTE
-- QPC time in ms, so on a box that has been up a few days it is ~1e8 and a Float's
-- 24-bit mantissa quantises it to ~16 ms steps — which would silently destroy the
-- per-frame join to the external [VIDMM] CSV that the column exists to enable.
-- Routing the other five through it too costs nothing and removes the question.
showD :: Double -> String
showD x = showFFloat (Just 4) x ""
{-# INLINE showD #-}

-- ---------------------------------------------------------------------------
-- UTILIZATION TELEMETRY -- the "second curve" (2026-08-03)
-- ---------------------------------------------------------------------------
--
-- == Why this exists
--
-- yeuph, voice 2026-08-02 (roadmap 0.1, THE UTILIZATION DIRECTIVE): at max
-- frame rate this box sits at CPU 25-30% and GPU ~35%. The frame is mostly
-- WAITING, not working, and that gap is the remaining multiplier. Every design
-- now answers "does this spread work across cores or serialize it?" -- which is
-- only a data question if utilization is measured at the same grain as the
-- thing it is being compared against. Frame time is per-frame; utilization was
-- per-30-seconds (leg-runner sampling) or per-600-frames (the engine's
-- [THREAD-LEDGER]). This closes that.
--
-- == What the number means
--
--   procCpuPct = (process kernel+user CPU time consumed since the previous
--                 frame) / (wall time since the previous frame x logical cores)
--
-- 100 = every logical core of this box busy for the whole frame period. This is
-- the SAME quantity Task Manager's per-process CPU column shows, so yeuph's
-- own observations ("steady 25%, storms spike to 70-80%") are directly
-- comparable against the column without a units argument.
--
-- The denominator is the frame PERIOD (previous sample to this sample), not
-- totalMs -- it therefore includes the between-frames gap, exactly like Task
-- Manager. A frame that is 60% idle-waiting reads low even if its totalMs is
-- large, which is the entire point of the directive.
--
-- == Sentinels -- read these before reading the column
--
--   -1  = @GetProcessTimes@ FAILED. The instrument is BLIND, and this is NOT
--         "0% CPU". Rail 2 ("instruments go blind while reporting success")
--         is paid for here: a dead probe must not be indistinguishable from a
--         genuine idle reading.
--    0  = first traced frame (no predecessor sample yet), or a non-positive
--         wall delta. Exactly one such row per run.
--
-- == Known granularity caveat (do not over-read a SINGLE row)
--
-- Windows updates process kernel/user FILETIMEs on scheduler accounting
-- boundaries, not continuously. A single frame's value is therefore quantized;
-- the quantization is unbiased, so a WINDOW MEAN is sound while one row is
-- coarse. Read this column the way the corpus reads gcMs: aggregate first.
-- (If a future arc needs single-frame precision, @QueryProcessCycleTime@ is
-- cycle-accurate at similar cost -- but it returns CYCLES, which need a
-- nominal-frequency assumption that turbo/downclock invalidates, so it is a
-- worse fit for a "percent of cores" column.)

foreign import ccall unsafe "windows.h GetCurrentProcess"
  c_PT_GetCurrentProcess :: IO (Ptr ())

-- BOOL GetProcessTimes(HANDLE, LPFILETIME creation, exit, kernel, user)
foreign import ccall unsafe "windows.h GetProcessTimes"
  c_PT_GetProcessTimes
    :: Ptr () -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO Int32

foreign import ccall unsafe "windows.h QueryPerformanceCounter"
  c_PT_QueryPerformanceCounter :: Ptr Int64 -> IO Int32

-- | A2 (render-thread campaign, 2026-08-12) — host topology + live swapchain extent
-- for the @[PROV]@ stamp. Called ONCE, at CSV open; never on the frame path.
--
-- Declared here rather than imported from "Renderer.FFI" for the same reason the three
-- Win32 imports above are: this module already owns its own foreign surface, and pulling
-- the renderer FFI module in for one provenance read would add a dependency edge from the
-- trace writer to the renderer for no benefit.
--
-- @outPhysical@ is the engine's @job_physical_core_count()@ — the SAME call behind the
-- @[BMAP]@ core denominator and the @[JOBSYS]@ budget line, not a second query. 0 means
-- the Win32 topology API was unavailable and is printed as 0.
-- [CHG5 lane M 10-07] DECCORE cost columns: out[4] = flips since the last read, lane draws, joint-SSBO palettes, tick flag.
foreign import ccall unsafe "engine_ladder_cost_frame"
  c_engine_ladder_cost_frame :: Ptr Word64 -> IO ()

-- [DISKCAP-SCOPE lane-BUG 2026-11-25] engine/renderer_c_api.h engine_disk_cache_totals: out4 = [bc7 subtree
-- bytes, bc7 seeded (1/0), ladder .ldr bytes, ladder start scan done (1/0)]. Read-only loads, no lock, no
-- callback into Haskell. Its M31_LINK_STUB is in test/Gate/ffi_stubs.c.
foreign import ccall unsafe "engine_disk_cache_totals"
  c_engine_disk_cache_totals :: Ptr Word64 -> IO ()

foreign import ccall unsafe "renderer_host_topology"
  c_PT_renderer_host_topology
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

foreign import ccall unsafe "renderer_present_extent"
  c_PT_renderer_present_extent :: Ptr Word32 -> Ptr Word32 -> IO ()

-- | VRAM auto-scale provenance (2026-08-12): @(totalMB, budgetMB, vertexAtlasMB,
-- indexAtlasMB, flags)@.
--
-- Until this rung nothing recorded the atlas size a leg ran with. That was harmless
-- only while the size was the same compile-time constant on every machine; it is now
-- derived per-device from the card's device-local heap size, so a leg that does not
-- record it is not comparable to one that does.
--
-- @flags@: 0x1 auto · 0x2 forced (diagnostic — not a measurement) · 0x4 ceiling guard ·
-- 0x8 floor guard · 0x10 safe-ceiling clamp · 0x20 @VK_EXT_memory_budget@ present.
foreign import ccall unsafe "renderer_vram_scale"
  c_PT_renderer_vram_scale
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

-- | Sample per-frame process CPU utilization + process thread count.
--
-- Returns @(procCpuPct, procThreads, selfCostTicks)@.
--
-- Call pattern per frame: 2 x QueryPerformanceCounter, 1 x GetCurrentProcess
-- (a pseudo-handle constant -- no kernel transition), 1 x GetProcessTimes,
-- 1 x renderer_thread_ledger_sample (6 relaxed global loads on the C++ side),
-- 3 pointer peeks. All @unsafe@ ccalls, zero allocation, zero locks.
-- The second QPC doubles as the wall timestamp AND the self-cost bracket end,
-- so measuring the instrument costs one extra QPC (~20-25ns) and not a bracket
-- pair. Self-cost is reported every 600 frames on the @[CPUTEL]@ line.
--
-- 'procThreads' is the engine thread ledger's cached @totalThreads@. It is a
-- CHEAP read but a STALE one: the ledger re-snapshots the process thread list
-- via Toolhelp32 once per 600-frame window, and this pulls the last published
-- value. That is the right trade -- a per-frame Toolhelp32 snapshot costs
-- milliseconds and would dwarf the frame it claims to measure. Thread count
-- moves on pool-resize timescales, not frame timescales. Reads 0 until the
-- ledger's first window boundary, and 0 permanently if the ledger is disabled
-- (@OPENGIRL_THREAD_LEDGER=0@) -- another "0 is not a measurement" case.
samplePerFrameCpu
  :: Ptr Word64            -- ^ 32-byte FILETIME scratch
  -> Ptr Int64             -- ^ 8-byte QPC scratch
  -> Ptr Word32            -- ^ 24-byte thread-ledger scratch
  -> IORef (Int64, Word64) -- ^ (prev tick, prev cpu 100ns)
  -> Int64                 -- ^ QPC frequency
  -> Double                -- ^ logical core count
  -> IO (Float, Int, Int64)
samplePerFrameCpu ftBuf qpcBuf ledBuf prevRef freq cores = do
  _  <- c_PT_QueryPerformanceCounter qpcBuf
  tA <- peek qpcBuf
  hProc <- c_PT_GetCurrentProcess
  ok <- c_PT_GetProcessTimes hProc ftBuf (ftBuf `plusPtr` 8)
                                   (ftBuf `plusPtr` 16) (ftBuf `plusPtr` 24)
  -- FILETIME is {DWORD low; DWORD high} = little-endian 64-bit on x86-64, so a
  -- straight Word64 peek is the 100ns count. Offsets 16 / 24 = kernel / user.
  kern <- peekByteOff ftBuf 16 :: IO Word64
  usr  <- peekByteOff ftBuf 24 :: IO Word64
  rendererThreadLedgerSample ledBuf
  nThreads <- peekElemOff ledBuf 0
  _  <- c_PT_QueryPerformanceCounter qpcBuf
  tB <- peek qpcBuf
  (prevTick, prevCpu) <- readIORef prevRef
  let cpu100ns = kern + usr
  writeIORef prevRef (tB, cpu100ns)
  let dTick = tB - prevTick
      -- Word64 subtraction is safe: both terms are monotonically nondecreasing
      -- process-lifetime totals, so the difference never wraps.
      dCpu  = cpu100ns - prevCpu
      pct | ok == 0                 = -1     -- BLIND, not idle. See sentinels above.
          | prevTick <= 0           = 0      -- first sample: no predecessor
          | dTick <= 0              = 0      -- clock went nowhere / backwards
          | otherwise =
              let wallSec = fromIntegral dTick / fromIntegral freq :: Double
                  cpuSec  = fromIntegral dCpu * 1.0e-7 :: Double
              in realToFrac (cpuSec / (wallSec * cores) * 100.0)
  pure (pct, fromIntegral nThreads, tB - tA)
{-# INLINE samplePerFrameCpu #-}
