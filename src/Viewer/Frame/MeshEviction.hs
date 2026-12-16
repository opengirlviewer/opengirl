{-# OPTIONS_GHC -fno-spec-constr #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Viewer.Frame.MeshEviction
--
-- Phase 0F Wave 4 extraction (2026-05-27) — pulls the per-frame
-- mesh-cache eviction-policy block out of the @app\/OpenGirl.hs@ main
-- render loop. This is a /pure-Haskell, render-thread-only/
-- orchestration of three eviction tiers plus protect-set computation
-- plus reconciliation telemetry.
--
-- == Scope of this wave
--
-- The single 'runMeshEvictionPolicy' entry point reproduces, bit-for-
-- bit, the eviction block that previously lived at
-- @app\/OpenGirl.hs:4200-4547@ (post-Wave-3 line numbers). It includes:
--
--   * 'setRenderFrame' + 'flushTouches' (touch flush MUST precede
--     eviction so this frame's accesses count against future
--     "oldest" picks).
--   * Protect-set computation:
--       - @visSet@: union of current-frame visible-mesh-set + rolling
--         K=30 history (Phase C iter-1b Candidate D).
--       - @selfAttachProtect@: self-avatar attachment mesh-UUIDs
--         (Session-42 TAM Warm-tier S3 Step 5 — always-Hot exception).
--       - @distanceProtect@: scene objects within
--         @max(30m, 1.2 * drawDist)@ of the avatar (Session-30 V1.5
--         Option 1 — distance-aware protect radius). Avatar-centred
--         (not camera-centred) so orbit-rotation does not flip
--         protection.
--       - @hoverProtect@: cursor-hover persistent protect (F4-v3,
--         30-frame window after last successful pick).
--   * Tier 1 (preemptive 85% high-water, size-aware
--     'evictOldest') with Option-3 no-frame-gate. Cold-cache
--     hardening via @readyCacheSize > 1000@. 30-frame cooldown,
--     120-frame min-age (dropped to 1 under @severePressure@ ≥ 95%).
--   * Tier 2 (reactive UINT32_MAX delta — atlas-full event) — defense-
--     in-depth, batch=128.
--   * Per-frame 'c_mesh_cache_drain_pending_tier_transitions' drain
--     (Session-42 TAM Warm-tier S3 Step 6).
--   * 600-frame [TAM-WARM-LRU] + [TAM-A3] telemetry.
--   * 120-frame / 2-second reconcile trigger (Session-44 a3 Path B).
--   * 60-frame [ColdDiag] telemetry (first 18000 frames).
--   * Preemptive (Tier B) sample-once-per-second eviction when
--     @readyCacheSize > 4096@ (batch=384, vb_manager-scale).
--   * Visibility-history rolling-window push + per-frame visibility
--     ref reset.
--
-- == /Critical landmines — DO NOT RE-INTRODUCE/
--
-- > **'paletteInvalidQueueRef' is NOT read or written by this module.**
-- > Per CLAUDE.md "DO NOT move palette invalidation into the UDP
-- > callback" + "Palette buffers must be freed on the render thread
-- > only" — this module enqueues 'IO ()' release thunks into
-- > 'meDeferredDestroyRef' which are drained by the render thread two
-- > frames later. No palette buffer is freed by this module
-- > directly; the release thunks come back from
-- > 'Viewer.MeshCache.evictOldest' which already routes palette frees
-- > through the deferred-destroy queue.
--
-- > **No 'forkIO' anywhere.** All eviction work runs on the render
-- > thread (CLAUDE.md: "DO NOT use forkIO for scene resolution").
-- > 'evictOldest' is single-threaded STM + IO. The
-- > @c_mesh_cache_drain_pending_tier_transitions 0 0@ call invokes
-- > C++ engine-side drain on the same render thread.
--
-- > **No 'crashPhasePtr' poke calls in this block.** Verified by
-- > grep — the eviction block at @app\/OpenGirl.hs:4200-4547@ contains
-- > zero @pokeDrawCrash@ / @pokeCrashState@ call sites.
--
-- > **Visibility classifier UNTOUCHED.** The eviction block never
-- > references @isNonSentinel@ / @isBodyDetail@ / @isMeshHeadPart@
-- > predicates. Wave 3 moved those to 'Viewer.Frame.DrawLoop' and
-- > Wave 4 does not touch them.
--
-- > **Bit-exact 1.2 * drawDist preserved.** The dispatch explicitly
-- > forbids applying Candidate B (1.2 → 0.8 reduction); the multiplier
-- > is copied verbatim from the source.
--
-- > **Severe-pressure protect-set bypass REMAINS reverted.** Phase C
-- > iter-1b Candidate A (2026-05-11) reverted the @if severePressure
-- > then Set.empty else fullProtect@ bypass — Wave 4 preserves the
-- > @extremeProtect = fullProtect@ binding and the
-- > @_unusedSeverePressure@ retention for telemetry log shape.
--
-- == GHC INLINE discipline
--
-- The single exported entry point 'runMeshEvictionPolicy' carries
-- @{-# INLINE #-}@. Project-wide rule (CLAUDE.md): @"Module extraction
-- REQUIRES INLINE pragmas on all exported functions — GHC binary
-- layout sensitivity breaks TP without them."@ The eviction block is
-- invoked once per render frame and houses 4 conditional eviction
-- triggers — failure to INLINE would risk allocation overhead on
-- every frame plus break GHC's layout discipline that earlier-wave
-- modules established.
--
-- 'newMeshEvictionCtx' is also INLINE for the same discipline (called
-- once in main; inlining costs nothing).
--
module Viewer.Frame.MeshEviction
  ( -- * Context (stable across-frame state)
    MeshEvictionCtx(..)
  , newMeshEvictionCtx

    -- * Per-frame inputs (loop-iteration values)
  , EvictionFrameInputs(..)

    -- * Entry point
  , runMeshEvictionPolicy

    -- * Wave-A always-on per-frame sub-timers (30fps rung 1, 2026-07-03)
  , takeEvictionTimers
  , takeEvictOtherSplit          -- V1-d 2026-08-10: the six otherMs stretches
  , takeEvictSplit               -- EVICTSPLIT 2026-08-17: the 14 level-2 leaves + counters
  , evSplitLeafName              -- EVICTSPLIT: leaf-id -> name (stable, append-only)

    -- * Task #32 (2026-07-12): the ref-counted in-frustum texture-set delta machinery,
    --   reused by the collect-swap block to make ITS OWN (visible-based) inFrustumTexSet
    --   build incremental — keeping the published set byte-identical to the from-scratch
    --   build (drift-oracle-proven) while collapsing the ~100ms swap cost to O(delta).
  , frustTexDeltaApply
  , frustTexDeltaApplyC
  , frustTexDeltaSet
    -- * [SELFMOVE] stuck witness (2026-08-06, zombie2 forensics)
  , noteSelfMoveInput
  ) where

import Data.IORef
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Set (Set)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Word (Word32, Word64)
import Data.Int (Int64)
import Foreign.Marshal.Array (allocaArray, peekArray, advancePtr)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import Data.Bits (testBit)
-- FRUSTFFISPLIT (2026-08-18): the interior split of 'frustFfiMs'. It lives in its
-- own module ON PURPOSE -- written inline here it drove GHC past 25 GB on this
-- one file and never finished (see that module's header). Only the probe CALLS
-- are here; the machinery, including the two hoisted 'allocaArray' blocks, is
-- there.
import Viewer.Frame.FrustSplit
  ( frustSplitOn, fsNow, fsCycles, fsMark
  , frsArm, frsNotePath, frsAddCalls, frsSetBoundary, frsNoteFp, frsMarkFp
  , frsMark345, frsDrain, frsReadMembers, frsClose
  , frsHovRef, frsGateRef, frsDrainRef, frsMembRef, frsSetRef, frsTexRef
    -- FP-RELOCATE rung 1 (2026-09-08): the engine owns the in-frustum residency set
  , fpRelocateOn, fpRelocOracleOn, fpRelocNegCtlOn
  , fpDeriveAtQuery, fpEngineBuild, fpEngineSize, fpEngineMembers, fpEngineMinMax
  , fpEngineMaskSubset, fpEngineStats )
-- FP-RELOCATE rung 1's gate is also read qualified, because the rung-4 interlock names
-- BOTH relocation gates side by side and reading them through one prefix each makes the
-- pairing legible at the use site.
import qualified Viewer.Frame.FrustSplit as FS
-- DP-RELOCATE rung 2 + PROTECT-UNION rung 4 (2026-09-08). Same split-module reason as
-- FrustSplit above: this module's giant 'do' block is at GHC's Core limit, so the engine
-- accessors live in their own NOINLINE module.
import qualified Viewer.Frame.ProtectStage as PS
import qualified Viewer.Frame.Stamp as ST   -- STAMP (lane B rung 2): visSet by engine epoch, the W3 ship, the advance
import Data.List (foldl', sort, sortOn, partition)
import Data.Foldable (toList)
import Control.Monad (when, unless, foldM, forM_)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Numeric (showFFloat)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID, uuidToString, isNull)

import Viewer.Camera (CameraState(..))
import Viewer.Win32 (queryPerformanceFrequency, queryPerformanceCounter)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.SceneFFI (sceneGetStructGeneration, sceneReferencedAssetUuids)
import qualified Viewer.Frame.CollectArrivals as CA
import qualified Viewer.Frame.FrTexRoll as FR
import qualified Viewer.Frame.VramFill as VF
import Viewer.Skeleton (attachmentIDFromState)
import Viewer.UdpCircuit (UdpConfig(..))
import Viewer.AvatarAttachmentCache (AttachmentCache, getAvatarAttachmentMeshIds)
import Viewer.TextureCache
  ( setTextureVramPressure, setTextureVramFast, setTextureVramDevice, getTexDiscardHist, getResidencyGauge
  , getScreenFloorGauge, TextureCache, runTextureRefitPass, texRefitEnabled, getRefitCount
  , refitDemoteBusy
  -- TAM INC-2a: banded residency census (instrument only, mod-300, zero behaviour).
  , runTamCensus
  , runMapSharpCensus   -- MAT S3 [MAT-MAPS-CENSUS]
  , sharpenPassEligible, setTextureCacheInFrustumSet, refitBatch, vramSetPoint
  -- t3 async-refit (2026-07-04): off-render-thread sharpen/selfbake.
  , refitAsyncEnabled, getRefitAsyncCounters )
import qualified Viewer.EvictStageRun as ESR
import qualified Viewer.EvictTier as ET   -- E-1 eviction port: tier12 in one engine call
import Viewer.MeshCache
  ( MeshCache, setRenderFrame, flushTouches, touchMesh, touchMeshSet, peekTouchedSet
  , evictOldest, evictOldestV2, readyCacheSize
  , evictPicksFromBuf, mcRenderFrameNow   -- E-1: the release tail over engine picks + the pick clock
  , tierCounts
  -- C5 cache-migration: reconcileMcEntries / reconcileTierFast DELETED (mcEntries retired).
  , getAndResetLookupCount, getAndResetPeekCount
  , setFrustumResidentSet
  , armFpTouch                 -- FP-RELOCATE rung 1: arm the engine-side residency stamp
  , takeFpTouchStamped         -- FP-RELOCATE rung 1: D8 stamp census
  , takeFpMaskDrift            -- FP-RELOCATE rung 1: C3 mask-oracle drift
  , getAvatarAdmitSet          -- AVLOAD (2026-09-03): off-frustum avatar admit set → eviction protect union
  , setLodBias
  , getRiggedLodPresence
  , lodReconcilerEnabled
  , runEngineLODReconcile
  , takeLodReconCounters       -- EVICTSPLIT: the reconcile's walk-vs-act counts
  , applyReadyLODSwaps
  , lodReconcileShadowCount
  , getLODReconTelemetry
  , getLodRetryTelemetry       -- [MESH-HEAL STEP 1] lane-HPFEED 2026-11-30: lodMiss= / lodRetryOther= on [LODRecon]
  , synthLowLodEnabled
  , getSynthLodTelemetry
  , meshPumpStopWater          -- [PUMP-STOP] lane-PUMP 2026-10-17: the guard yields while the pump is paused
  )
import Renderer.FFI
  ( rendererGetAtlasFullCount
  , rendererGetAtlasUsageStats
  , AtlasUsageStats(..)
  , engineQueryFrustumMembership
  , c_engine_query_frustum_membership
  , c_engine_frustum_drain_entered
  , c_engine_frustum_drain_left
  , c_engine_frustum_delta_status
  , c_engine_query_frustum_membership_delta
  , c_engine_frustum_sched_shadow_due_count
  , c_engine_frustum_sched_shadow_consider_count
  , c_engine_frustum_sched_query_gen
  , c_engine_frustum_sched_last_full
  , c_engine_frustum_read_members
  , rendererGetFrameStats
  , fsVramUsageDeviceMB
  , fsVramBudgetDeviceMB
  , fsTexUploadsInFrustum
  , fsTexUploadsCompletedInFrustum
  , rendererTextureLiveBytes
  , rendererTextureDeviceFrac   -- [SENSOR-TRUTH] F2: the sharpen gate's device fraction
  , rendererTextureResidency
  , engineFramesInFlight   -- FIF-arm audit 2026-07-30: deferred-destroy gap (fifFire)
  )
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering
import Renderer.MeshBuffersFFI
  ( c_mesh_cache_drain_pending_tier_transitions
  , c_mesh_cache_get_pending_demote_count
  , c_mesh_cache_get_pending_promote_count
  , c_mesh_cache_get_warm_tier_path
  )

-- ---------------------------------------------------------------------------
-- Frustum-aware residency tuning knobs (2026-06-02)
-- ---------------------------------------------------------------------------

-- | Env-overridable so the pop-in-vs-VRAM trade can be A/B'd by RELAUNCH (no
-- rebuild) during live gating — this is the knob the whole frustum-residency
-- redesign turns on. Read once (NOINLINE CAF).
--
-- 'frustumMarginScale' (OPENGIRL_FRUSTUM_MARGIN, default 1.25, clamped >= 1.0):
-- widens the kept-HOT set beyond the draw frustum. The promote DMA is ~1-3ms on
-- discrete GPUs, so a margin keeps about-to-be-visible meshes resident and kills
-- pop-in on fast turns. 1.0 == exactly the draw cull (tightest; max VRAM relief,
-- max pop-in risk). Higher == more resident (smoother turns, more VRAM).
-- | T1 experiment knob (OPENGIRL_LOD_FORCE_MAX): force lodBias=1.0 every frame so
-- ALL non-rigged meshes decode at LOWEST. Default off. Used to measure the upper
-- bound — does the atlas fit when everything is coarse? — independent of the
-- reactive/predictive ramp's cold-load lag. Not a shipping mode (no near-detail).
{-# NOINLINE forceMaxLodBias #-}
forceMaxLodBias :: Bool
forceMaxLodBias = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_LOD_FORCE_MAX"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- ── [SELFMOVE] stuck witness state (2026-08-06, zombie2 forensics) ──────────
-- Movement-input frames accumulated by the draw loop since the last mod-600
-- report, and the last reported self position with a run-length of windows it
-- has not changed for. Two tiny CAF IORefs rather than a plumbed context: the
-- producer (OpenGirl's per-frame input fold) and the consumer (the mod-600
-- telemetry block below) sit at opposite ends of the frame and share nothing
-- else. Same idiom as UdpCircuit's killMissBurstRef / recentKillsRef.
{-# NOINLINE selfMoveInputFramesRef #-}
selfMoveInputFramesRef :: IORef Int
selfMoveInputFramesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE selfMoveStuckRef #-}
selfMoveStuckRef :: IORef (Maybe (Int, Int, Int), Int)
selfMoveStuckRef = unsafePerformIO (newIORef (Nothing, 0))

-- | Called once per frame from the draw loop with this frame's movement-input
-- state (forward/back/strafe/up/down). Feeds the [SELFMOVE] STUCK witness.
-- Cheap: one counter bump on input frames, nothing at all otherwise.
noteSelfMoveInput :: Bool -> IO ()
noteSelfMoveInput active =
  when active $ atomicModifyIORef' selfMoveInputFramesRef (\n -> (n + 1, ()))

{-# NOINLINE frustumMarginScale #-}
frustumMarginScale :: Float
frustumMarginScale = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUSTUM_MARGIN"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1.0 -> v
    _                 -> 1.25

-- | 'residencyFloorM' (OPENGIRL_RESIDENCY_FLOOR_M, default 20m): a small
-- all-direction close-range floor kept HOT regardless of facing (so objects
-- right next to you survive a fast spin without a promote). This REPLACES the
-- old 1.2*drawDist (153m at DD=128) distanceProtect sphere that kept the whole
-- 360° draw-distance ball HOT — the root of the atlas overflow. SAFETY VALVE:
-- set high (e.g. 200) to restore the old distance-sphere residency by env if
-- the frustum path ever regresses, without a rebuild.
{-# NOINLINE residencyFloorM #-}
residencyFloorM :: Float
residencyFloorM = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_RESIDENCY_FLOOR_M"
  pure $! case mv >>= readMaybe of
    Just v | v >= 0.0 -> v
    _                 -> 20.0

-- | 'visHistoryK' (OPENGIRL_VIS_HISTORY_K, default 8, clamped >=1): rolling
-- visible-set history window (was a hardcoded 30). visSet = current-frame visible
-- ∪ last-K-frames visible; bounds camera-rotation re-enter ghosting. With
-- frustum-aware residency now protecting the in-view set (+margin) directly, the
-- long 30-frame trail is largely redundant AND harmful: as the camera pans it
-- accretes ~40 new meshes/frame, bloating the protect set from ~1150 (true in-view,
-- per [ProtectDiag] frustumProtect) up to ~2400 (vis) → re-saturates the 1GB atlas
-- → the degradation/black yeuph sees while moving. 8 keeps a short anti-blink tail;
-- the frustum margin + warm-tier promote-on-turn cover slower turn-backs.
--
-- !! NOT FINAL (2026-08-10): 8 -> 16 with the rest of the retention package. The
-- comment above argues 8 because a long trail "re-saturates the 1GB atlas" -- that
-- premise is the 1024MB atlas, two bumps ago; the arm-C legs ran K=16 against a
-- 2048MB atlas with grayN and complete% unchanged (178 vs 177/180, 90 vs 90/89).
-- Reverts as one unit with the atlas constants if E1 fails.
-- Opt-out unchanged: OPENGIRL_VIS_HISTORY_K=8.
{-# NOINLINE visHistoryK #-}
visHistoryK :: Int
visHistoryK = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_VIS_HISTORY_K"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1 -> v
    _               -> 16

-- | Throttle for the per-frame frustum-residency query (2026-06-02 perf fix):
-- engineQueryFrustumMembership copies the full nearby-object set + frustum-tests
-- it EVERY frame — ~15ms on the render thread (inflated sceneMs ~19->35), which
-- starved texture upload/decode processing (scene textures crawled: 3 of 2854
-- decoded, CPU pegged, GPU idle). Run it once every OPENGIRL_FRUSTUM_QUERY_EVERY
-- frames (default 8) and reuse the cached set in between; the in-frustum set
-- changes slowly + the marginScale absorbs the staleness. ~8x cheaper.
{-# NOINLINE frustumQueryEvery #-}
frustumQueryEvery :: Int
frustumQueryEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUSTUM_QUERY_EVERY"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1 -> v
    _               -> 8


-- | Cached (last-query-frame, in-frustum mesh-UUID set) backing 'frustumQueryEvery'.
{-# NOINLINE frustumQueryCacheRef #-}
frustumQueryCacheRef :: IORef (Int, Set LLUUID)
frustumQueryCacheRef = unsafePerformIO (newIORef (-100000, Set.empty))

-- | Baseline camera + scene-population fingerprint captured at the last ACTUAL frustum
-- query (NOT the last mod-8 check) — backs the camera-epsilon reuse gate ('frustEpsEnabled').
-- Tuple = (camX,camY,camZ, yaw,pitch, drawDist, structGen, frame). Comparing the CURRENT
-- camera against THIS fixed last-query pose bounds CUMULATIVE drift (not per-check drift).
-- Sentinel init (drawDist=-1, gen=maxBound, frame=-100000) so the first query always fires
-- (any real drawDist/struct-gen differs from the sentinel). Render-thread-only CAF.
{-# NOINLINE frustQueryBaselineRef #-}
frustQueryBaselineRef :: IORef (Float,Float,Float,Float,Float,Float,Word64,Int)
frustQueryBaselineRef = unsafePerformIO (newIORef (0,0,0, 0,0, -1, maxBound, -100000))

-- | Cached in-frustum localIDs from the last actual 'engineQueryFrustumMembership' run
-- (companion to 'frustumQueryCacheRef'; written on the same frames, from the same query).
-- The LOD reconcile's 'inFrustum' input iterates THESE (hundreds) + Map.lookup each in
-- objectsRaw — O(F log N) — instead of folding all ~20k objectsRaw and filtering by
-- 'frustumProtect' membership (O(N)). Consistent with the mesh-UUID set by construction
-- (both derive from the same LID list). 'peekArray' fully materializes the list, so it is
-- safe to hold across frames. Render-thread-only CAF.
--
-- [LPSPINE] 2026-08-18 — the element carries the lid's __QUERY-TIME mesh id__ alongside
-- the lid. This is what makes the reconcile spine's membership filter (:4524) a single
-- 'LLUUID' equality on the common path instead of an O(log M) 16-byte-UUID tree descent.
--
-- THE INVARIANT THAT MAKES IT EXACT — and it is a construction, not a practice:
-- this ref and 'frustumQueryCacheRef' are written ADJACENTLY and UNCONDITIONALLY by the
-- same query run (the two write sites below, one per branch), and EVERY non-query path
-- (the B-flip freeze, the A2 throttle, the eps-elide) returns the cached @fp@ and leaves
-- THIS ref untouched — so the pair can never straddle two queries. At the write site
--
--     fp == Set.fromList [ m | (_, Just m) <- thisList ]
--
-- literally, by construction. Hence @∀ (l, Just mq) ∈ list : mq ∈ fp@, and therefore
-- @mid == mq@ ALREADY IMPLIES @Set.member mid frustumProtect@. The short-circuit adds no
-- decision. An object whose mesh CHANGED since the query has @mid /= mq@ and falls through
-- to the original membership test — which is exactly the case the ":4453 defensive superset
-- guard" comment exists for, so it is handled, not assumed away.
--
-- ⚠ WIDENING THIS TYPE IS LOAD-BEARING: it makes every reader and writer of this ref a
-- COMPILE ERROR until updated (there are exactly two of each). A missed writer would park
-- a stale query-time id against a fresh @fp@ — so completeness is checked by the type
-- system rather than by an enumeration someone has to keep true.
--
-- FORCING: each element's 'Maybe' is bang-bound BEFORE the tuple is constructed, and
-- 'soMeshID' is a strict field. The SPINE is lazy, though. The "fully traversed by the @fp@ build"
-- claim stopped holding at FP-RELOCATE (2026-09-08), because the engine owns @fp@ and reads the
-- pairs only under @OPENGIRL_FP_RELOCATE_ORACLE=1@. On the shipped default that left an
-- unwalked spine parked here, holding the PRIOR @objectsRaw@ alive until the next query.
-- A13 rung 2 (2026-12-13): on the default arm the rows are not built at all (see
-- 'frustFoldLive'), so this ref holds @[]@ there. On the arms that build them, the
-- spine is as lazy as before.
{-# NOINLINE frustumLidsCacheRef #-}
frustumLidsCacheRef :: IORef [(Word32, Maybe LLUUID)]
frustumLidsCacheRef = unsafePerformIO (newIORef [])

-- | A13 rung 2 (lane-HPFEED 2026-12-13, Envy READ of fc64/A13_PAPER 76b44ee0): whether
-- ANY reader of the per-lid frustum fold ('inFrustumRows' / 'inFrustumSObjs' /
-- 'frustumLidsMids', at BOTH query tails) is live in this process. The readers, all keyed to
-- process-constant gates:
--
-- * @frustumLidsMids@ goes to 'fpDeriveAtQuery' / 'FS.fpDeriveAtQuerySets'. They read it only
--   under 'fpRelocOracleOn', or with FP-RELOCATE opted out (@not fpRelocateOn@).
-- * 'frustumLidsCacheRef' has one reader, the L1 eps drift oracle, gated on 'evictProfile2On'.
-- * @inFrustumSObjs@ feeds the frTex shadow oracle ('FS.frTexRelocOracleOn') and the
--   FRTEX-RELOCATE opt-out arm (@not FS.frTexRelocateOn@).
--
-- On the shipped default all five are off, so nothing walked the fold past its head. The
-- engine owns @fp@ (FP-RELOCATE) and the in-frustum texture set (FRTEX-RELOCATE). Measured
-- r1 1700: the fold's leaf @ffFpMs@ 0.54 ms on even frames is the engine call, not the fold.
-- When this is False the tails build NO rows. Every arm that reads them builds them exactly as before.
{-# NOINLINE frustFoldLive #-}
frustFoldLive :: Bool
frustFoldLive = fpRelocOracleOn || not fpRelocateOn
             || not FS.frTexRelocateOn || FS.frTexRelocOracleOn
             || evictProfile2On

-- | STAGE A2 (scenefeed Phase C, 2026-07-10) — engine-authored frustum-membership
-- {entered,left} LID delta, now PRODUCTION. The engine's 'engine_query_frustum_membership'
-- (+ the transport-free 'engine_query_frustum_membership_delta' variant) stages, every
-- query, the LIDs that entered (cur \\ prev) and left (prev \\ cur) the in-frustum set.
--
-- 'frustumLidsSetRef' = the delta-maintained in-frustum LID set (IntSet of Word32). Under
-- 'OPENGIRL_FRUST_MEMB_DELTA' (default-ON) it is the AUTHORITATIVE membership source: on a
-- delta query frame it is updated in place as @(cur \\ left) ∪ entered@; on a periodic
-- full-pull frame (every 'frFullEvery'-th query), a fullResync self-heal (scene clear /
-- would-exceed-cap), or cold start, it is rebuilt from the full peek. The consumers —
-- 'frustumLidsCacheRef' (LOD reconcile) and the derived 'fp'/'frustumProtect' mesh-UUID set
-- — read FROM this set (fp is a fresh map over the IntSet + 'soMeshID' each query, NO
-- refcount machinery: A1's ref-counted mesh shadow STALED on mid-residence 'soMeshID'
-- changes [frFpDrift=10,295] and is DELETED). 'OPENGIRL_FRUST_MEMB_DELTA'=0 restores the
-- legacy full-pull-every-query path byte-identically (this set is then unused).
-- Render-thread-only CAF.
{-# NOINLINE frustumLidsSetRef #-}
frustumLidsSetRef :: IORef IntSet
frustumLidsSetRef = unsafePerformIO (newIORef IntSet.empty)

-- | A2: query counter (bumped once per ACTUAL query frame, not per render frame) driving
-- the 1-in-'frFullEvery' periodic full-pull reconcile lane. Render-thread-only CAF.
{-# NOINLINE frMembQueryCountRef #-}
frMembQueryCountRef :: IORef Int
frMembQueryCountRef = unsafePerformIO (newIORef 0)

-- | A2 FLIP (OPENGIRL_FRUST_MEMB_DELTA, ships DEFAULT-ON, opt-OUT): source the LOD-reconcile
-- LID list + the 'fp'/'frustumProtect' residency mesh set from the engine-maintained
-- {entered,left} delta ('frustumLidsSetRef') instead of a full 65536-LID 'peekArray' every
-- query. The full pull is DEMOTED to a 1-in-'frFullEvery' periodic reconcile lane + the
-- fullResync self-heal + cold start (frCall = the delta ccall only, frPeek ≈ 0 on delta
-- frames). '=0'/'false' restores the legacy full-pull-every-query path byte-identically (the
-- clean A/B baseline leg — no drain, no IntSet maintenance, no derived-fp).
{-# NOINLINE frustMembDeltaEnabled #-}
frustMembDeltaEnabled :: Bool
frustMembDeltaEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUST_MEMB_DELTA"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | STAGE B THE B-FLIP (scenefeed Phase C, 2026-07-10, ships DEFAULT-ON, opt-OUT). Make the
-- engine self-scheduled frustum-query due-decision (the B1 shadow, commit 82db0883)
-- AUTHORITATIVE: the engine runs the membership WALK + {entered,left} staging itself, on its
-- own eps-gate cadence, inside 'engine_build_nonrigged_draws_add_to_graph'. Haskell no longer
-- runs the eps-gate, marshals the camera, or ccalls the query — under this flag the whole
-- decision block is replaced by a DRAIN-ONLY path keyed off the engine's query-generation
-- counter ('c_engine_frustum_sched_query_gen'): a walk ran this frame iff the gen advanced
-- since our last drain, and Haskell then drains {entered,left,status} and maintains
-- 'frustumLidsSetRef' / the derived 'fp' exactly as the A2 delta lane does. The per-query
-- FREEZE semantics are preserved verbatim (gen unchanged => reuse the cached fp + frozen LID
-- set, no side effects). The periodic full-fill oracle frame stays ENGINE-triggered
-- ('c_engine_frustum_sched_last_full'); the ground-truth set is read (no walk) via
-- 'c_engine_frustum_read_members'. This is the transport-zero deletion: the per-frame Haskell
-- eps-gate + camera marshal + FFI query round-trip die, so the [EVICTPROF2] frFfi/frCall spans
-- collapse to the two tiny drains. OPENGIRL_FRUST_SELF_SCHED=0 restores today's Haskell-
-- scheduled A2 path byte-identically (the engine also falls back to the perf-inert B1 shadow).
{-# NOINLINE frustSelfSchedEnabled #-}
frustSelfSchedEnabled :: Bool
frustSelfSchedEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUST_SELF_SCHED"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | B-FLIP: the last engine query-generation value THIS module drained. A self-scheduled
-- engine walk (add-to-graph, render thread) bumps 'engine_frustum_sched_query_gen'; the
-- eviction pass (every-EVEN frame) compares the live gen against this ref to decide whether a
-- walk ran since its last drain (=> a query frame) or not (=> freeze). Advanced by >1 signals a
-- missed walk (the engine may walk on an odd frame, or across an eviction skip) => the drain
-- takes the rebuild-from-full self-heal that frame. Render-thread-only CAF.
{-# NOINLINE frustSelfSchedGenRef #-}
frustSelfSchedGenRef :: IORef Word64
frustSelfSchedGenRef = unsafePerformIO (newIORef 0)

-- | A2 periodic full-pull cadence (OPENGIRL_FRUST_FULL_EVERY, default 64): every Nth ACTUAL
-- query frame takes the full-fill variant + peekArray as the drift-oracle ground truth AND
-- the reconcile self-heal (the delta-maintained IntSet is reset to the full pull that
-- frame). The A1 leg proved the {entered,left} delta EXACT (frMembDrift=0 across 42
-- TP-inclusive windows), so 64 is safe; clamp >=1 (=1 => full every query = a delta-lockstep
-- baseline that still exercises the derived-fp path).
{-# NOINLINE frFullEvery #-}
frFullEvery :: Int
frFullEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_FULL_EVERY"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1 -> v
    _               -> 64

-- | TEX-SET COARSENING (2026-07-04, ships DEFAULT-ON): the in-frustum TEXTURE-UUID set
-- ('inFrustumTex') is a SOFT upload-priority hint — it feeds 'tcInFrustumRef', which is
-- read only as a 0/1 upload-priority byte at queue time (TextureCache.hs:1631/1701) and
-- by two read-only telemetry gauges (getResidencyGauge :288, getScreenFloorGauge :316).
-- It is NEVER a residency/correctness gate (that is 'fp' via setFrustumResidentSet).
-- So rebuild it on a COARSER cadence than the mesh set 'fp': 'fp' still rebuilds every
-- 'frustumQueryEvery' (8) frames unchanged; the tex set rebuilds only every
-- 'frustTexEvery'-th QUERY (default 4 => every 32 render frames). On the skip queries the
-- cached rich set is RE-PUBLISHED (one writeIORef, no rebuild) so it keeps DOMINATING
-- OpenGirl's 60-frame soTextureIDs-only publisher (OpenGirl.hs:6905), which lacks the
-- GLTF-override + all material-channel UUIDs this set adds — re-publishing
-- preserves that invariant cheaply. Cadence tunable via OPENGIRL_FRUST_TEX_EVERY
-- (default 4 = new behavior; 1 = restores the old every-query rebuild = the single A/B
-- lever, an opt-OUT per project rules, NOT an opt-in gate).
{-# NOINLINE frustTexEvery #-}
frustTexEvery :: Int
frustTexEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_TEX_EVERY"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1 -> v
    _               -> 4

-- | CAMERA-EPSILON QUERY REUSE (2026-07-04, ships DEFAULT-ON, opt-OUT): skip the
-- per-query engine frustum-membership wrap (the FFI + the fp/tex Set builds — the
-- historic ~50ms/query spike) and REUSE the previous ACTUAL query's result whenever
-- the camera has not moved past 'frustEpsM' metres, has not rotated past 'frustEpsDeg'
-- degrees (vs the LAST-QUERY baseline, so the bound is on CUMULATIVE drift), the scene
-- population (struct-gen) is unchanged, and 'drawDist' is unchanged — with a hard
-- 'frustEpsMaxFrames' re-query floor for any undetected sub-eps drift. The mod-8
-- throttle ('frustumQueryEvery') is preserved unchanged as the MINIMUM inter-query gap;
-- this gate sits in front of the re-query itself. Engages ~never on the AUTO_ORBIT
-- bench (continuous rotation trips angEps every query — SAFE no-op, ~identical to
-- EPS=0) and ~fully on a parked static camera (the common real case = the win regime).
-- 'OPENGIRL_FRUST_EPS'=0/false is the opt-OUT AND the byte-identical A/B baseline leg:
-- when off the gate forces re-query with ZERO cameraRef/struct-gen/baseline touch.
{-# NOINLINE frustEpsEnabled #-}
frustEpsEnabled :: Bool
frustEpsEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUST_EPS"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Position epsilon (metres, OPENGIRL_FRUST_EPS_M, default 4.0). Matches the engine's
-- OPENGIRL_SNAP_CAM_EPS object-list reuse and is ≪ the ×1.25 'frustumMarginScale', so a
-- sub-eps move is already over-included in the kept-HOT ring.
{-# NOINLINE frustEpsM #-}
frustEpsM :: Float
frustEpsM = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_EPS_M"
  pure $! case mv >>= readMaybe of
    Just v | v >= 0.0 -> v
    _                 -> 4.0

-- | Orientation epsilon (degrees, OPENGIRL_FRUST_EPS_DEG, default 6.0):
-- 'minYawDelta' + |Δpitch|. LOAD-BEARING — at a close 3rd-person zoom the per-query
-- orbit ARC stays under 'frustEpsM' but the ~9.6°/query rotation trips this, forcing a
-- re-query (the position-only-epsilon-serves-stale-orientation failure this guards).
{-# NOINLINE frustEpsDeg #-}
frustEpsDeg :: Float
frustEpsDeg = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_EPS_DEG"
  pure $! case mv >>= readMaybe of
    Just v | v >= 0.0 -> v
    _                 -> 6.0

-- | Hard re-query floor (render-frames, OPENGIRL_FRUST_EPS_MAXFRAMES, default 64):
-- bounds any slow continuous sub-eps pan that stays under posEps/angEps per check yet
-- accumulates. 64 render-frames = 32 eviction passes = 8 would-be queries.
{-# NOINLINE frustEpsMaxFrames #-}
frustEpsMaxFrames :: Int
frustEpsMaxFrames = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_EPS_MAXFRAMES"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1 -> v
    _               -> 64

-- | Cached in-frustum texture-UUID set — rebuilt every 'frustTexEvery'-th query (from
-- THAT query's fresh in-frustum object list) and re-published on the skip queries.
{-# NOINLINE frustTexCacheRef #-}
frustTexCacheRef :: IORef (Set LLUUID)
frustTexCacheRef = unsafePerformIO (newIORef Set.empty)

-- | Monotonic query counter driving the 'frustTexEvery' cadence (queries 0,4,8,... rebuild;
-- the intervening queries re-publish the cache). Incremented once per actual frustum query.
{-# NOINLINE frustTexQueryCountRef #-}
frustTexQueryCountRef :: IORef Int
frustTexQueryCountRef = unsafePerformIO (newIORef 0)

-- | frTex ref-counted DELTA maintenance (2026-07-05, ships DEFAULT-ON, opt-OUT): instead
-- of a full 'Set.fromList' over EVERY in-frustum object's texture UUIDs on each rebuild
-- query (the ~100ms worst-frame spike when the frustum swings to face a dense crowd),
-- maintain the in-frustum texture set INCREMENTALLY across rebuilds — scan (texOf) only
-- objects that ENTERED the frustum since the last rebuild (ref-count++), and drop objects
-- that LEFT (ref-count--, prune at 0). Under a parked/slow camera |entered|+|left| << |all|
-- => the per-object scan + set build collapse to O(delta). A periodic FULL reconcile every
-- 'frustTexFullEvery' rebuilds (and a >50%-turnover force) re-scans everything — catching a
-- staying object whose textures changed (a SOFT bound, ALSO covered by OpenGirl's
-- independent 60-frame publisher + the 'fp' residency set) and measuring 'frTexDrift'
-- (delta-set vs full ground truth) as the correctness proof. Because this set is a SOFT
-- upload-priority hint (setTextureCacheInFrustumSet), NEVER the 'fp' residency LOAD gate,
-- bounded staleness is safe. OPENGIRL_FRUST_TEX_DELTA=0 restores the every-rebuild full
-- 'Set.fromList' (the set-identical A/B baseline, an opt-OUT per project rules).
-- | [EVICT-TEL120] the mod-120 [QualBias]/[VRAMResidency]/[LODRecon] telemetry block
-- (2026-09-08). DIAGNOSTIC, default-OFF, opt-in @OPENGIRL_EVICT_TEL120=1@. It escaped the
-- 2026-09-07 diagnostics-default-off flip and its column @evOthTel120Ms@ owns spikes on both
-- boxes: up to 64 ms on one main frame, 49 ms on BoxName (_SPIKE_ANATOMY_MAIN_2026-09-08.md
-- §3). Gauge reads + a texture-cache residency walk + I/O on hs-render, every 120th frame.
-- Nothing in tools/ parses the lines. No harness consumer; owner rule: diagnostics opt-in.
{-# NOINLINE evictTel120On #-}
evictTel120On :: Bool
evictTel120On = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_TEL120"
  pure $! v == Just "1"

{-# NOINLINE frustTexDeltaEnabled #-}
frustTexDeltaEnabled :: Bool
frustTexDeltaEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUST_TEX_DELTA"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Full-reconcile cadence (rebuilds, OPENGIRL_FRUST_TEX_FULL_EVERY, default 8): every Nth
-- rebuild re-scans ALL in-frustum objects (prunes accumulated drift + catches staying-object
-- texture changes). 8 rebuilds = ~256 render frames at the default query/tex cadences.
{-# NOINLINE frustTexFullEvery #-}
frustTexFullEvery :: Int
frustTexFullEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_TEX_FULL_EVERY"
  pure $! case mv >>= readMaybe of
    Just v | v >= 1 -> v
    _               -> 8

-- | S4 referenced-asset fold rewire. Opt-out restores the boxed SceneObject fold.
{-# NOINLINE s4FoldsEnabled #-}
s4FoldsEnabled :: Bool
s4FoldsEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_S4_FOLDS"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | S4 GEN-GATE REMOVED (2026-08-01) — the frTex lane's copy of the collect lane's
-- defect (_ARRIVAL_MISS_HUNT_2026-08-01.md). @OPENGIRL_GENGATE_OLD=1@ is the
-- NEGATIVE CONTROL: it restores the gate AND the unconditional stamp advance, in
-- BOTH lanes, from the SAME env read — so the A/B is same-binary.
--
-- The gate compared the S4 accessor's returned @_generation@ against the frame-top
-- @efiObjectsRawGen@ and, on mismatch, silently substituted 'boxedReferencedTexOf'
-- — which reads the four @SceneObject@ fields the S6 slim marshal leaves EMPTY
-- (@SceneFFI.hs:1377-1384@). It was never a fallback; it was data loss. One S4 call
-- is a single @shared_lock@ read whose rows are positionally keyed to the INPUT lid
-- list, so a newer store generation makes the answer FRESHER, not incoherent —
-- and fresher is the safe direction for an eviction-protection set.
{-# NOINLINE gengateOldEnabled #-}
gengateOldEnabled :: Bool
gengateOldEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_GENGATE_OLD"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | FIX A opt-out (belt): never advance a content stamp for a contribution captured
-- through a blind reader. @OPENGIRL_COLLECT_STAMP_GATE=0@ restores unconditional
-- stamp writes while keeping the gate removed. Forced OFF under 'gengateOldEnabled'
-- so the negative control reproduces the FULL pre-fix behaviour.
{-# NOINLINE stampGateEnabled #-}
stampGateEnabled :: Bool
stampGateEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_COLLECT_STAMP_GATE"
  pure $! (case v of { Just "0" -> False; Just "false" -> False; _ -> True })
          && not gengateOldEnabled

-- | Cumulative count of frTex S4 reads whose generation was NEWER than frame-top.
-- Pre-2026-08-01 each one forced the blind boxed reader; it is now a pure freshness
-- gauge (the rows are used anyway). Surfaced as @s4GenFallback=@ on [EVICTPROF2].
{-# NOINLINE s4FoldGenFallbackRef #-}
s4FoldGenFallbackRef :: IORef Int
s4FoldGenFallbackRef = unsafePerformIO (newIORef 0)

-- | Cumulative BLIND (boxed-reader) frTex publish reads. Nonzero only under
-- @OPENGIRL_S4_FOLDS=0@ / @OPENGIRL_GENGATE_OLD=1@. Surfaced as @frTexBlind=@.
{-# NOINLINE frTexBlindReadRef #-}
frTexBlindReadRef :: IORef Int
frTexBlindReadRef = unsafePerformIO (newIORef 0)

-- | Cumulative lids whose frTex content stamp write was skipped by FIX A.
-- Surfaced as @frTexStampsHeld=@.
{-# NOINLINE frTexStampsHeldRef #-}
frTexStampsHeldRef :: IORef Int
frTexStampsHeldRef = unsafePerformIO (newIORef 0)

-- | TRIPWIRE: the boxed reader is BLIND on the publish path under the S6 slim
-- marshal. Count every use; print the first few and then one in 512.
{-# INLINE noteFrTexBlindRead #-}
noteFrTexBlindRead :: String -> Int -> IO ()
noteFrTexBlindRead why nLids = do
  n <- atomicModifyIORef' frTexBlindReadRef (\v -> let !v' = v + 1 in (v', v'))
  when (n <= 8 || n `mod` 512 == 0) $ do
    putStrLn $ "[FRTEX-BLIND-READ] why=" ++ why ++ " n=" ++ show n
      ++ " lids=" ++ show nLids
      ++ " -- boxed reader on the frTex PUBLISH path: under the S6 slim marshal"
      ++ " soTextureIDs/soRenderMaterials/soGLTFOverrides are EMPTY, so this"
      ++ " rebuild's contributions are avatars-only. Stamps HELD."
    hFlush stdout

-- | Prepare the per-object referenced-texture reader for one frTex rebuild.
-- Returns @(texOf, sighted)@ — @sighted@ is False iff the reader is the blind boxed
-- fold, and gates the caller's content-stamp writeback (FIX A).
{-# INLINE prepareReferencedTexOf #-}
prepareReferencedTexOf
  :: Word64 -> [Word32] -> Map LLUUID [LLUUID]
  -> IO (SceneObject -> [LLUUID], Bool)
prepareReferencedTexOf objectsGen lids matTextures =
  if not s4FoldsEnabled
    then do
      noteFrTexBlindRead "S4_FOLDS=0" (length lids)
      pure (boxedReferencedTexOf matTextures, False)
    else if null lids
      -- Nothing to re-scan: the delta consults texOf only for changed lids, so
      -- `const []` is exact, not blind.
      then pure (const [], True)
    else do
      (assetGen, rows) <- sceneReferencedAssetUuids lids 93 32
      let !staleGen = assetGen /= objectsGen
      when staleGen $ modifyIORef' s4FoldGenFallbackRef (+ 1)
      if gengateOldEnabled && staleGen
        then do
          noteFrTexBlindRead "GENGATE_OLD" (length lids)
          pure (boxedReferencedTexOf matTextures, False)
        else do
          let ingredients = Map.fromList (zip lids rows)
          pure ( \so -> case Map.lookup (soLocalID so) ingredients of
                   Nothing -> []
                   Just (texUuids, matUuids) -> Set.toList $ Set.fromList
                     [ u
                     | u <- texUuids
                            ++ [ textureId
                               | matId <- matUuids
                               , Just textureIds <- [Map.lookup matId matTextures]
                               , textureId <- textureIds ]
                     , not (isNull u) ]
               , True )

-- | FIX A (2026-08-01): commit the frTex arrival scan's stamps ONLY when the
-- contributions stored beside them came from a SIGHTED reader. On a blind rebuild
-- the previous stamps are kept, so every touched lid stays `changed` and is
-- re-scanned next rebuild — a bounded one-rebuild lag instead of the permanent
-- staleness that an advanced-stamp/empty-contribution pair produced.
{-# INLINE commitFrTexStamps #-}
commitFrTexStamps :: Bool -> Map Word32 Word64 -> Int -> IO ()
commitFrTexStamps sighted stamps nLids
  | stampGateEnabled && not sighted = modifyIORef' frTexStampsHeldRef (+ nLids)
  | otherwise = Map.size stamps `seq` writeIORef frustTexStampRef stamps

boxedReferencedTexOf :: Map LLUUID [LLUUID] -> SceneObject -> [LLUUID]
boxedReferencedTexOf matTextures so = Set.toList $ Set.fromList
  [ u
  | u <- soTextureIDs so ++ Map.elems (soGLTFOverrides so)
         ++ [ textureId
            | matId <- Map.elems (soRenderMaterials so)
            , Just textureIds <- [Map.lookup matId matTextures]
            , textureId <- textureIds ]
  , not (isNull u) ]

-- | Per-LID texture-UUID contribution of the CURRENT in-frustum set (deduped per object) —
-- the removal key when an object leaves the frustum. Paired with 'frustTexRefCountRef'.
{-# NOINLINE frustTexContribRef #-}
frustTexContribRef :: IORef (Map Word32 [LLUUID])
frustTexContribRef = unsafePerformIO (newIORef Map.empty)

-- | Ref count per in-frustum texture UUID (# of in-frustum objects contributing it). The
-- published set is its keysSet; a UUID drops out when its count hits 0.
{-# NOINLINE frustTexRefCountRef #-}
frustTexRefCountRef :: IORef (Map LLUUID Int)
frustTexRefCountRef = unsafePerformIO (newIORef Map.empty)

-- | Rebuild counter driving the 'frustTexFullEvery' reconcile cadence (distinct from the
-- query counter — counts only the queries that actually rebuild the tex set).
{-# NOINLINE frustTexRebuildCountRef #-}
frustTexRebuildCountRef :: IORef Int
frustTexRebuildCountRef = unsafePerformIO (newIORef 0)

-- | Apply one in-frustum enter/leave delta to the ref-counted texture set: scan ONLY the
-- objects that ENTERED (via 'texOf'), and drop those that LEFT by decrementing their stored
-- contribution's ref counts. Returns (published set, ref counts, per-LID contribs). O(delta)
-- when few objects cross the frustum boundary (the parked/slow-camera win). A UUID persists
-- while any in-frustum object still contributes it (correct sharing across objects).
--
-- Kept as the ZERO-CHANGED specialisation of 'frustTexDeltaApplyC' so every existing caller
-- and the @OPENGIRL_COLLECT_ARRIVALS=0@ opt-out leg stay byte-identical.
frustTexDeltaApply
  :: Map Word32 [LLUUID]        -- ^ previous per-LID contributions
  -> Map LLUUID Int             -- ^ previous ref counts
  -> Map Word32 SceneObject     -- ^ current in-frustum objects, keyed by LID
  -> (SceneObject -> [LLUUID])  -- ^ per-object effective texture UUIDs (deduped, non-null)
  -> (Set LLUUID, Map LLUUID Int, Map Word32 [LLUUID])
frustTexDeltaApply = frustTexDeltaApplyC Set.empty

-- | M1 ARRIVAL LANE (2026-07-31): 'frustTexDeltaApply' plus a set of PERSISTING lids whose
-- content CHANGED while they stayed visible (see "Viewer.Frame.CollectArrivals" for how that
-- set is derived, and why it is complete by construction over the object-side inputs).
--
-- Without this, a lid present in both swaps kept its entry-time contribution VERBATIM: a
-- TextureEntry / GLTF override / render material / material-cache fill landing on a
-- still-visible object never reached the ref count until the object left and re-entered, or
-- until the periodic reconcile ~960 frames later. Because the published set is the engine's
-- only LRU eviction-protection stamp, that window is exactly "freshly loaded on-screen
-- textures are unprotected" -- the post-TP drop-to-white the owner reports.
--
-- Each changed lid is a DECREMENT of its stored contribution followed by an INCREMENT of its
-- freshly scanned one, so a replacement (an override swapping texture A for B) drops A's ref
-- and takes B's, and a shared UUID survives while any other in-frustum object still holds it.
frustTexDeltaApplyC
  :: Set Word32                 -- ^ persisting lids to RE-SCAN (empty = pre-fix behaviour)
  -> Map Word32 [LLUUID]        -- ^ previous per-LID contributions
  -> Map LLUUID Int             -- ^ previous ref counts
  -> Map Word32 SceneObject     -- ^ current in-frustum objects, keyed by LID
  -> (SceneObject -> [LLUUID])  -- ^ per-object effective texture UUIDs (deduped, non-null)
  -> (Set LLUUID, Map LLUUID Int, Map Word32 [LLUUID])
frustTexDeltaApplyC changed prevContrib prevRC curMap texOf =
  let curLids  = Map.keysSet curMap
      prevLids = Map.keysSet prevContrib
      entered  = Set.toList (curLids `Set.difference` prevLids)
      leftS    = prevLids `Set.difference` curLids
      -- Defensive intersection: ONLY a lid that is in both swaps may be re-scanned. An
      -- entered lid is scanned anyway (double-counting it would inflate the ref count) and a
      -- departed lid is already being decremented by leftS (decrementing twice would UNDER-
      -- protect -- the fatal direction). A caller cannot get this wrong.
      changedS = Set.intersection changed (Set.intersection curLids prevLids)
      rescan   = entered ++ Set.toAscList changedS
      rescanContribs = [ (lid, texOf so) | lid <- rescan, Just so <- [Map.lookup lid curMap] ]
      decU m u = Map.update (\c -> if c <= 1 then Nothing else Just (c - 1)) u m
      incU m u = Map.insertWith (+) u (1 :: Int) m
      decLid rc lid = maybe rc (foldl' decU rc) (Map.lookup lid prevContrib)
      !rcAfterLeft = foldl' decLid prevRC (Set.toList leftS)
      !rcAfterChg  = foldl' decLid rcAfterLeft (Set.toAscList changedS)
      !rcAfter     = foldl' (\rc (_, us) -> foldl' incU rc us) rcAfterChg rescanContribs
      -- Map.union is LEFT-biased: the freshly scanned contribution wins over the stale one.
      !contribAfter = Map.union (Map.fromList rescanContribs) (Map.withoutKeys prevContrib leftS)
  in (Map.keysSet rcAfter, rcAfter, contribAfter)

-- | The published set a delta WOULD produce (used only for the frTexDrift reconcile check).
frustTexDeltaSet
  :: Map Word32 [LLUUID] -> Map LLUUID Int -> Map Word32 SceneObject
  -> (SceneObject -> [LLUUID]) -> Set LLUUID
frustTexDeltaSet prevContrib prevRC curMap texOf =
  let (s, _, _) = frustTexDeltaApply prevContrib prevRC curMap texOf in s

-- | Per-LID content stamps stored beside 'frustTexContribRef' (M1 arrival lane). A lid is
-- re-scanned when its stamp moves; see "Viewer.Frame.CollectArrivals". Shared by BOTH frTex
-- rebuild branches below (they are alternative implementations of the same lane and share
-- the contribution/ref-count refs, so they share this one too).
{-# NOINLINE frustTexStampRef #-}
frustTexStampRef :: IORef (Map Word32 Word64)
frustTexStampRef = unsafePerformIO (newIORef Map.empty)

-- | Apply one rolling-window FIFO {enter,leave} delta to the ref-counted history union
-- (see the visHist* CAF block). @entered@ is the visible-set just pushed into the history
-- window; @left@ is the set that aged past K (Set.empty if the window has not yet filled).
-- Returns (published union, ref counts) with the union maintained in lockstep with the
-- ref-count: a UUID enters the union on its 0→1 transition and leaves on 1→0. O(|entered| +
-- |left|) — the FIFO delta — vs the O(K·|set|) 'Set.unions' it replaces. A UUID stays in the
-- union while ANY history set still contains it (correct sharing across the K frames).
visHistUnionApply
  :: Map LLUUID Int  -- ^ previous ref counts
  -> Set LLUUID      -- ^ previous published union (== keysSet of the previous ref counts)
  -> Set LLUUID      -- ^ set that ENTERED the window (the just-pushed frame's visible set)
  -> Set LLUUID      -- ^ set that LEFT the window (aged past K; empty while unfilled)
  -> (Set LLUUID, Map LLUUID Int)
visHistUnionApply prevRC prevUnion entered left =
  let -- Decrement the leaving set: rc-- (prune at 0) and drop from the union on 1→0.
      decStep (!rc, !u) uid =
        case Map.lookup uid rc of
          Just c | c <= 1 -> (Map.delete uid rc, Set.delete uid u)
                 | otherwise -> (Map.insert uid (c - 1) rc, u)
          Nothing -> (rc, u)  -- defensive: not present (cannot happen if invariant held)
      -- Increment the entering set: rc++ and add to the union on 0→1.
      incStep (!rc, !u) uid =
        case Map.lookup uid rc of
          Just c  -> (Map.insert uid (c + 1) rc, u)  -- already present => union unchanged
          Nothing -> (Map.insert uid 1 rc, Set.insert uid u)  -- 0→1 => enters the union
      !afterLeft  = Set.foldl' decStep (prevRC, prevUnion) left
      !(!rc', !u') = Set.foldl' incStep afterLeft entered
  in (u', rc')

-- ---------------------------------------------------------------------------
-- Distance-protect sharding (30fps rung 1, 2026-07-03)
--
-- 'distanceProtect' was an O(~20k) LAZY 'Map.elems objectsRaw' scan against the ~20m
-- residency floor, rebuilt on EVERY even-frame eviction pass (and forced by Tier-1 most
-- even frames). Shard the scan across 'distProtSlices' even-frame slices (full refresh
-- every 2*distProtSlices render frames) with a persistent cursor, mirroring the mod-60
-- collect-shard (app/OpenGirl.hs cshardObj / take-drop / phase-swap).
--
-- SUPERSET SAFETY — ⛔ under-inclusion is fatal (an unprotected visible mesh gets evicted
-- = unbounded artifact). The set CONSUMED during the accumulation window is ALWAYS
-- union(last-complete-set, accumulated-so-far): a grow-then-swap SUPERSET. The last
-- complete set only drops departed meshes at the 'distProtSlices'-slice swap boundary. The
-- shard merely DELAYS distance-only protection for an object that just moved within the
-- floor, bounded 2*distProtSlices frames — and that object is already covered by the
-- 60/120-frame min-age evict guard AND (if visible) by frustumProtect, so the delay is
-- safe. Over-protection (evicting less) is always safe.
--
-- OPENGIRL_PROTECT_SHARD=0 restores the full-scan-every-even-frame path (default ON,
-- mirroring the OPENGIRL_COLLECT_SHARD opt-out idiom).
-- ---------------------------------------------------------------------------

-- | Number of even-frame slices one full distance scan is spread over (full refresh every
-- 2*distProtSlices render frames = 8 at the default 4). A persistent cursor
-- (0..distProtSlices-1) advances one slice per even-frame pass.
distProtSlices :: Int
distProtSlices = 4

-- | Opt-out: OPENGIRL_PROTECT_SHARD=0 restores the old full O(~20k) scan every even frame.
{-# NOINLINE distProtShardOn #-}
distProtShardOn :: Bool
distProtShardOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PROTECT_SHARD"
  pure $! mv /= Just "0"

-- | Persistent slice cursor (0..distProtSlices-1). Reset to 0 on a forced full scan.
{-# NOINLINE distProtCursorRef #-}
distProtCursorRef :: IORef Int
distProtCursorRef = unsafePerformIO (newIORef 0)

-- | Partial distance-protect set accumulated over the slices swept so far this window
-- (union of complete slices 0..cursor-1). Reset to empty at the swap / on a forced scan.
{-# NOINLINE distProtAccumRef #-}
distProtAccumRef :: IORef (Set LLUUID)
distProtAccumRef = unsafePerformIO (newIORef Set.empty)

-- | Last COMPLETE distance-protect set (published at the previous 'distProtSlices'-slice
-- swap). The consumed set each even frame = union(this, accum) — the grow-then-swap superset.
{-# NOINLINE distProtPublishedRef #-}
distProtPublishedRef :: IORef (Set LLUUID)
distProtPublishedRef = unsafePerformIO (newIORef Set.empty)

-- | objectsRaw size at the previous even-frame pass. A big single-frame DROP (>25%)
-- signals a TP region-clear — the only big-change signal visible at the scan site
-- (lodSizeJump is computed later, after frustumProtect; and there is no external TP reset
-- hook) — and forces a full synchronous scan so the new region's near set resolves at once
-- instead of over 'distProtSlices' passes. Init -1 so the very first pass force-scans
-- (bootstrap the published set).
{-# NOINLINE distProtLastNRef #-}
distProtLastNRef :: IORef Int
distProtLastNRef = unsafePerformIO (newIORef (-1))

-- ---------------------------------------------------------------------------
-- Incremental visSet history-union (OPENGIRL_EVICT_INCR, 2026-07-13)
--
-- 'visSet' = curVis ∪ Set.unions(history_) was rebuilt EVERY even-frame eviction pass
-- as a 'Set.unions' over K+1 (default 9) visible-mesh sets, each up to |visible| entries
-- (~16.5k at a dense crowd). At that scale the 8-way union of large trees is the dominant
-- remaining un-incrementalized cost in the visSet lane of the protect-set algebra (distProt
-- + frustumProtect + frTex were already sharded / delta-maintained; this closes visSet).
--
-- INCREMENTAL FIX — ref-counted rolling-window union, the same idiom the frustTex delta
-- ('frustTexDeltaApply') and distProt shard already use. The history is a rolling FIFO:
-- exactly ONE set enters (the frame just drawn, pushed at pass-end) and ≤1 leaves (the set
-- that ages past K). Maintain the union of the history sets INCREMENTALLY:
--   * 'visHistRcRef'    : per-UUID ref-count = # of history sets containing it.
--   * 'visHistUnionRef' : the published Set.unions(history_), = keysSet(visHistRcRef),
--                         maintained in lockstep with the ref-count (add a UUID on 0→1,
--                         drop it on 1→0) so the pass-top reads it in O(1).
-- The pass-top union collapses from Set.unions[curVis, h0..h7] (8 large-tree merges) to a
-- single 'Set.union curVis visHistUnion' (curVis is the only fresh set), and the push-site
-- maintenance is O(|entered|+|left|) — the FIFO delta — instead of an 8-way rebuild.
--
-- SUPERSET SAFETY — ⛔ visSet PROTECTS visible meshes; under-inclusion = an evictable
-- visible mesh = the garbage-triangle/device-lost class. The maintained union is EXACT by
-- construction (drift-oracle-proven, below), so no protection is lost; and on ANY doubt the
-- design biases to SUPERSET, never subset:
--   1. Cold start (empty ref-count) rebuilds from the full history — the ground truth.
--   2. A big single-frame history-set turnover (TP region-clear, > 'visIncrTurnoverPct' of
--      the union) or a periodic reconcile ('visIncrFullEvery' pushes) rebuilds from scratch
--      + resets the ref-count — pruning any accrued drift.
--   3. The published visSet is ALWAYS 'Set.union curVis unionCache': curVis (this frame's
--      exact drawn set) is unioned FRESH every pass, so even a stale unionCache can only
--      OVER-include (extra history entries protect MORE) — it can never drop a
--      currently-visible mesh. The FIFO invariant guarantees the maintained union ⊇ the
--      true history union under any single-set delta error.
-- Because errors can only add protection, the fail-safe bias is satisfied.
--
-- OPENGIRL_EVICT_INCR=1 enables the maintained union. A matched live A/B on 2026-07-15
-- found that its 3.45 ms history-maintenance cost exceeded the 1.35 ms pass-top saving,
-- so the faster full 'Set.unions history_' path is the default again.

-- | Opt-in for the incremental visSet history-union. Default-OFF after its matched gate.
{-# NOINLINE evictIncrEnabled #-}
evictIncrEnabled :: Bool
evictIncrEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_INCR"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Per-UUID ref-count over the K history visible-sets (# of history sets containing it).
-- The published history union is its keysSet; a UUID drops when its count hits 0. Render-
-- thread-only CAF. Reset (with the union) on cold start / TP turnover / periodic reconcile.
{-# NOINLINE visHistRcRef #-}
visHistRcRef :: IORef (Map LLUUID Int)
visHistRcRef = unsafePerformIO (newIORef Map.empty)

-- | The maintained Set.unions(history_) — kept byte-identical to the from-scratch union of
-- the history Seq, updated by the FIFO {enter,leave} delta at each pass-end push. Read O(1)
-- at pass-top so 'visSet = Set.union curVis (this)'. Render-thread-only CAF.
{-# NOINLINE visHistUnionRef #-}
visHistUnionRef :: IORef (Set LLUUID)
visHistUnionRef = unsafePerformIO (newIORef Set.empty)

-- | Push counter driving the 'visIncrFullEvery' periodic full-reconcile (from-scratch rebuild
-- + ref-count reset, pruning any drift) + the drift-oracle window. Render-thread-only CAF.
{-# NOINLINE visIncrPushCountRef #-}
visIncrPushCountRef :: IORef Int
visIncrPushCountRef = unsafePerformIO (newIORef 0)

-- | Accumulated drift = Σ|maintained-union △ from-scratch-union| measured on the periodic
-- reconcile pushes (under evictProfile2On only). MUST stay 0 (proves the incremental union ==
-- the full Set.unions ground truth). Surfaced on the [EVICTPROF2] line as 'visIncrDrift'.
{-# NOINLINE visIncrDriftRef #-}
visIncrDriftRef :: IORef Int
visIncrDriftRef = unsafePerformIO (newIORef 0)

-- | # of full from-scratch reconciles (cold start / TP turnover / periodic) — the NEGCTL:
-- if this stays 0 forever the delta lane never ran; a healthy run shows the periodic cadence
-- firing (liveness) + occasional turnover fulls. Surfaced as 'visIncrFull'.
{-# NOINLINE visIncrFullCountRef #-}
visIncrFullCountRef :: IORef Int
visIncrFullCountRef = unsafePerformIO (newIORef 0)

-- | Periodic full-reconcile cadence (pushes, OPENGIRL_EVICT_INCR_FULL_EVERY, default 64).
-- Every Nth history push rebuilds the union from scratch + resets the ref-count, pruning any
-- accrued single-set-delta drift and providing the drift-oracle ground truth. Clamp >=1.
{-# NOINLINE visIncrFullEvery #-}
visIncrFullEvery :: Int
visIncrFullEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_INCR_FULL_EVERY"
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 64 }

-- ---------------------------------------------------------------------------
-- VISWIN — sliding-window aggregation for 'Set.unions history_' (2026-08-23)
--
-- MEASURED PROBLEM (this box, master 5201f4aae, TestVenue_repair 97 av, 120 s window):
-- 'visUnionMs' is 2.61-2.68 ms MEAN on every firing eviction pass — 16.7-18.0 % of the
-- whole pass and ~81 % of 'protAsmMs' — against a same-binary A/A spread of 0.066 ms.
-- It is the second-largest level-2 leaf in the pass and the largest one whose mechanism
-- was not already cashed in or already killed.
--
-- WHAT IT IS. 'visSet = curVis ∪ Set.unions(history_)' where 'history_' is a FIFO Seq of
-- the last K (default 8) visible-mesh sets, each up to |visible| entries. The 9-way union
-- is rebuilt FROM SCRATCH on every fire: ~7 large-tree merges for the history plus one
-- for curVis. Exactly ONE set enters and at most ONE leaves per pass, so 7 of those 8
-- merges re-derive a value that differed by two elements of the window.
--
-- ⛔ THIS IS NOT THE 2026-07-15 REF-COUNT LANE, AND MUST NOT BE CONFUSED WITH IT.
-- 'OPENGIRL_EVICT_INCR' (:906-943 above) maintains a per-UUID ref-count Map and derives
-- the union from it. That was built, matched-A/B'd live, and turned OFF because its
-- 3.45 ms of per-element Map maintenance exceeded its 1.35 ms pass-top saving — the whole
-- window enters and leaves each push, so "the FIFO delta" is O(|visible|) *individual*
-- Map operations, which is strictly worse than tree-merging near-identical sets.
-- VISWIN never touches an element. It re-associates the SAME 'Set.union' calls:
-- suffix-unions of the older window segment (dropped in O(1) as entries age out) plus a
-- running union of the newer segment, i.e. the standard two-stack sliding-window
-- aggregation for a non-invertible monoid. Amortised ~2.9 merges per pass against 7,
-- and every merge is the same operation on the same operands as today.
--
-- EXACTNESS. 'Set.union' is associative and idempotent, so the re-association is
-- value-identical, not an approximation: 'visSet' is bit-identical in both arms and NO
-- eviction decision, order, batch or deferred-destroy arming changes. The C1 oracle below
-- proves it rather than asserting it.
--
-- ⚠ LAZINESS IS LOAD-BEARING, NOT AN OPTIMISATION DETAIL. INCREMENT-1's fire-gate made
-- 'visSet' a lazy binding whose force moved to the gated protect assembly, so at Blue
-- Moon the union is built on only ~6.6 % of passes (evPaFull 122/1838) while at TestVenue it
-- is ~85 % (759/897). A maintenance step that ran eagerly on EVERY push would therefore
-- LOSE at Blue Moon — 1838 eager merges against 122 lazy ones — which is precisely how
-- the ref-count lane died. Every field VISWIN accumulates is therefore LAZY (no bangs on
-- 'vwSufs'/'vwNew'): a skipped pass allocates thunks and performs ZERO merges, and the
-- chain is bounded at K because the segment flip rebuilds from the live window.
{-# NOINLINE visWinEnabled #-}
visWinEnabled :: Bool
visWinEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_VISWIN"
  pure $! mv /= Just "0"

-- | C1 oracle cadence: every Nth *forced* pass recomputes 'Set.unions history_' from
-- scratch and symmetric-differences it against the cached aggregate. Default 64.
{-# NOINLINE visWinOracleEvery #-}
visWinOracleEvery :: Int
visWinOracleEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_VISWIN_ORACLE_EVERY"
  -- Diagnostic default-OFF (owner directive 2026-09-07). 0 disables via the
  -- `visWinOracleEvery > 0` guard at the call site (MeshEviction.hs:4497); a
  -- non-positive value is the OFF sentinel (was clamped to 64). Force >0 via
  -- OPENGIRL_EVICT_VISWIN_ORACLE_EVERY=K at gate time for byte-identity.
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 0 }

-- | The sliding-window aggregate of 'visibleHistoryRef'.
--
--   * 'vwSufs' — suffix unions of the OLDER segment, oldest-first, so
--     @vwSufs !! i == Set.unions (drop i olderSegment)@. Ageing an entry out is
--     'tail', i.e. O(1) and zero merges.
--   * 'vwNew'  — the running union of the NEWER segment (entries pushed since the last
--     segment flip).
--   * aggregate == @head vwSufs ∪ vwNew@ (or just 'vwNew' once the older segment is
--     exhausted, which is the flip trigger).
--
-- 'vwSufs' and 'vwNew' are DELIBERATELY LAZY (see the block comment): they must cost
-- nothing on a pass whose gated force never happens. The two counters are strict.
data VisWin = VisWin
  { vwSufs :: [Set LLUUID]
  , vwNew  :: Set LLUUID
  , vwLen  :: !Int   -- entries this cache covers; must equal Seq.length of the window
  , vwNewN :: !Int   -- entries in the newer segment
  }

-- | Rebuild from the live window. @scanr1 Set.union@ is the suffix-union pass: n-1 merges,
-- paid once per K pushes, which is what makes the amortised cost ~1 merge per push.
visWinRebuild :: Seq.Seq (Set LLUUID) -> VisWin
visWinRebuild h =
  let xs = toList h
  in VisWin { vwSufs = if null xs then [] else scanr1 Set.union xs
            , vwNew  = Set.empty
            , vwLen  = Seq.length h
            , vwNewN = 0 }
{-# INLINE visWinRebuild #-}

-- | The cached @Set.unions history_@. Lazy in exactly the way the caller needs.
visWinAgg :: VisWin -> Set LLUUID
visWinAgg vw = case vwSufs vw of
                 (s:_) -> Set.union s (vwNew vw)
                 []    -> vwNew vw
{-# INLINE visWinAgg #-}

{-# NOINLINE visWinRef #-}
visWinRef :: IORef VisWin
visWinRef = unsafePerformIO (newIORef (VisWin [] Set.empty 0 0))

-- | Pass-top reads that were served from the cache (P4 engagement numerator).
{-# NOINLINE visWinReadsRef #-}
visWinReadsRef :: IORef Int
visWinReadsRef = unsafePerformIO (newIORef 0)

-- | Pass-top reads where the cache did NOT cover the live window and the from-scratch
-- 'Set.unions' fallback ran. Single-writer state, so this must stay 0; a non-zero value
-- means the cache and 'visibleHistoryRef' have diverged structurally and the mechanism
-- is silently doing nothing.
{-# NOINLINE visWinDesyncRef #-}
visWinDesyncRef :: IORef Int
visWinDesyncRef = unsafePerformIO (newIORef 0)

-- | Pushes served by the O(1) suffix drop (the cheap path VISWIN exists for).
{-# NOINLINE visWinCheapRef #-}
visWinCheapRef :: IORef Int
visWinCheapRef = unsafePerformIO (newIORef 0)

-- | Segment flips: the older segment emptied and the suffixes were rebuilt. Expected
-- ~1 per K pushes. 'visWinCheapRef' >> this is the engagement signature.
{-# NOINLINE visWinRebuildRef #-}
visWinRebuildRef :: IORef Int
visWinRebuildRef = unsafePerformIO (newIORef 0)

-- | C1: Σ|cached △ from-scratch| over oracle passes. MUST be 0. This is an algebraic
-- identity (union is associative + idempotent), never a tolerance to be tuned.
{-# NOINLINE visWinDriftRef #-}
visWinDriftRef :: IORef Int
visWinDriftRef = unsafePerformIO (newIORef 0)

-- | C1 anti-vacuity companion: a zero drift with a zero run count proves nothing.
{-# NOINLINE visWinOracleRunsRef #-}
visWinOracleRunsRef :: IORef Int
visWinOracleRunsRef = unsafePerformIO (newIORef 0)

-- | Forced-pass counter driving the oracle cadence.
{-# NOINLINE visWinForcedRef #-}
visWinForcedRef :: IORef Int
visWinForcedRef = unsafePerformIO (newIORef 0)

-- | 'riggedLodMinRadius' (OPENGIRL_LOD_MIN_RADIUS_M, default 2.0m, clamped >= 0.5):
-- floor on the per-object bounding radius the per-LOD reconciler feeds into the
-- engine LOD-distance formula. Rigged avatar body parts (a hand, a shin) are
-- individually tiny → tiny radius → the thresholds (8.3r/33.3r/66.7r) collapse so the
-- mesh flips straight from HIGH to LOWEST with no MEDIUM/LOW between — and LOWEST is
-- where the toothpick / ovoid / disappearing-skin-band artifacts live (LL's lowest LOD
-- drops whole submeshes). A whole-avatar-scale floor makes coarsening GENTLE: full
-- detail close, a mild step down farther, and within draw distance avatars never reach
-- the broken LOWEST tier. Higher = more conservative (more stays HIGH, less atlas
-- saving); set 0.5 to restore the raw per-part radius.
--
-- 2026-07-05 near-tune step 1 (eyes-gated): default 2.0 -> 1.5. The effective
-- HIGH->MEDIUM boundary is max(lodNearHighM, r*8.3333); at 2.0 the radius floor
-- held it at 16.67m regardless of lodNearHighM. 1.5 (with lodNearHighM=12)
-- moves the boundary to 12.5m — other avatars' non-head body/clothing meshes
-- beyond 12.5m ride MEDIUM (self + heads stay identity-forced HIGH; MEDIUM cap
-- unchanged). Restore the old boundary: OPENGIRL_LOD_MIN_RADIUS_M=2 +
-- OPENGIRL_LOD_NEAR_HIGH_M=16.
{-# NOINLINE riggedLodMinRadius #-}
riggedLodMinRadius :: Float
riggedLodMinRadius = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_MIN_RADIUS_M"
  pure $! case mv >>= readMaybe of
    Just v | v >= 0.5 -> v
    _                 -> 1.5

-- | LOD-reconciler throttle (brick #3, 2026-06-14): 'runEngineLODReconcile' is called
-- every even frame and costs ~30ms (the swap pass) PLUS the ~9ms closeSelf/inFrustum
-- objectsRaw folds that feed it — the dominant chunk of the even-frame eviction tail.
-- The reconcile is a pure VISUAL refinement (swap a resident rigged mesh to the
-- distance-appropriate LOD as you approach / coarsen distant ones); a single resident
-- slot per mesh is always drawable, the swaps just pick the right detail tier. Running
-- it on fewer frames only DELAYS a swap by a few frames (a brief LOD-pop lag as you
-- approach a mesh) — NO correctness consequence: nothing depends on the swap landing
-- this exact frame, and the per-mesh 'lodSwapCooldownFrames' damper already spaces
-- swaps out by ~30 frames anyway. So throttling to every Nth even-frame is safe.
--
-- Default-ON, opt-out (=0 → every even frame, the prior behavior, bit-for-bit). When
-- on, the reconcile runs every 'lodReconEveryEven' even-frames (default 4 → every 8th
-- render frame), with a FORCE-run override on a big in-frustum-set change (TP cold-load
-- / walking into-or-out-of a crowd) so LODs settle promptly when the scene actually
-- changes, and on the first frames after start so the initial scene resolves at once.
{-# NOINLINE lodReconThrottleOn #-}
lodReconThrottleOn :: Bool
lodReconThrottleOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_THROTTLE"
  pure $! mv /= Just "0"

-- | Run the reconciler every Nth EVEN frame (N even-frames = 2N render frames) when
-- the throttle is on and no force-run trigger fires. Default 4 (→ every 8th render
-- frame). OPENGIRL_LODRECON_EVERY overrides (>=1; 1 == every even frame == off).
{-# NOINLINE lodReconEveryEven #-}
lodReconEveryEven :: Int
lodReconEveryEven = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_EVERY"
  -- Default 4 = every 8th render frame, per the doc block above. Was silently
  -- 2 (every 4th frame) — doc/code default drift; the 2026-07-03 A/B traced a
  -- mod-4 scene-spike train (~200ms on churn) straight to this cadence.
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 4 }

-- | ABSOLUTE FLOOR of the force-reconcile trigger: force a reconcile run (bypassing the
-- mod-N throttle) when the in-frustum mesh-set size changed by at least this many entries
-- since the last actual run — i.e. a TP cold-load or a big visibility change, where LODs
-- should resolve promptly rather than wait up to N even-frames.
-- OPENGIRL_LODRECON_FORCE_DELTA overrides (default 24).
--
-- ⚠ 2026-07-31: this is now only the FLOOR — the effective trigger is
-- @max lodReconForceDelta (curFpSize \`div\` lodReconForceDeltaDiv)@ at the use site
-- (:~3001), i.e. relative to the current in-frustum set. See lodReconForceDeltaDiv.
{-# NOINLINE lodReconForceDelta #-}
lodReconForceDelta :: Int
lodReconForceDelta = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_FORCE_DELTA"
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 24 }

-- | RELATIVE force-delta divisor (2026-07-31, DEFAULT-ON, no flag): the force-run
-- trigger scales with the in-frustum set — @curFpSize \`div\` 20@ = a 5% change.
--
-- WHY: 'lodReconForceDelta' was purely ABSOLUTE, and 24 entries is 1.7% of the
-- ~1400-entry in-frustum set at a 60-avatar club. At that scale ordinary steady-state
-- churn (avatars walking, attachments streaming in/out of frustum) crosses it — not the
-- TP-cold-load / big-visibility-jump exception the force-run was written for. Measured
-- (_SCENEMS_ATTRIBUTION_2026-07-31, 599 even frames @60av): mod8==2 force-ran 62/149 =
-- 41.6%, pushing the reconcile to 35.4% of even frames against the 25% the throttle
-- intends, at 11.25 ms per force-run vs 6.51 ms for a periodic one (a force-run also
-- forces the self-LID memo recompute at :~3085). That is 1.17 ms per even frame spent
-- on a trigger that is supposed to be an exception.
--
-- WHY 20 (5%): the observed crossing rate P(|delta| >= 1.7% of set) = 0.416 over the
-- ~8-render-frame accumulation window implies a p90 of the |delta| distribution at
-- ~3.5% (half-normal fit) to ~4.5% (exponential fit) of the set. 5% sits at/above that,
-- so the phase-2 fire rate is expected at/below the periodic rate rather than 1.7x it.
-- Raising the BARE default instead would desensitise small venues, where 24 entries IS
-- a big visibility change — hence max(floor, relative), not a bigger floor.
--
-- CROSSOVER: max() keeps the absolute 24 until the set exceeds 24*20 = 480 entries, so
-- sparse scenes retain today's sensitivity bit-for-bit. Region changes move the set by
-- hundreds of entries and still trip 5% on the frame they are detected, and the startup
-- sentinel (lodReconLastFpSizeRef = -100000) still forces the first run at any scale.
{-# INLINE lodReconForceDeltaDiv #-}
lodReconForceDeltaDiv :: Int
lodReconForceDeltaDiv = 20

-- | MOD-8 STAGGER (2026-07-05, DEFAULT-ON opt-out): phase the PERIODIC LOD
-- reconcile OFF the mod8==0 frustum-query frame so the two heaviest even-frame
-- passes (frustFfi query rebuild + lodPres reconcile) land on DIFFERENT frames
-- instead of compounding into one spike ([MESHEVICTSPIKE] evidence: 47/47
-- steady mod8==0 spike frames carried BOTH). Phase 4 = the unique clean even
-- slot (0=query+structuralDirty+fbNrBuild, 6=uploadRebuild, 2/6=Preempt
-- mod-60==26 residues). The phase-4 reconcile consumes the CACHED phase-0 fp
-- (4 frames stale — inside the throttle's own 8-frame reuse; pure visual LOD
-- refinement with a ~30f swap damper). lodSizeJump is UNTOUCHED: TP/visibility
-- jumps still force-run on the query frame they are detected (correctness).
-- OPENGIRL_LODRECON_STAGGER=0 → phase 0 = byte-identical prior behavior.
{-# NOINLINE lodReconStaggerOn #-}
lodReconStaggerOn :: Bool
lodReconStaggerOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_STAGGER"
  pure $! mv /= Just "0"

-- | L1 — lodPres CAMERA-POSITION-EPS EARLY-OUT (2026-07-06, OPENGIRL_LODRECON_EPS,
-- DEFAULT-OFF opt-IN, HELD for an eyes/venue flip). When the PERIODIC LOD reconcile is
-- due but the camera has not moved past 'lodReconEpsM' metres, the scene population
-- (struct-gen) is unchanged, and the 'lodReconEpsMaxFrames' hard re-run floor has not
-- elapsed, ELIDE the periodic pass and reuse last frame's LOD bands. lodSizeJump (TP /
-- big visibility change) is NEVER elided — jump-triggered refinement stays on the frame it
-- is detected (correctness), mirroring the frustEps struct-gen/jump backstop.
--
-- ⚠ NOT output-neutral at a moving crowd: effDist = |camPos − OBJECT pos| depends on the
-- OBJECT position, which changes via the quiet-replace path that holds struct-gen fixed
-- (scene_object_manager.cpp:144-149) — so a parked cam + walking avatar eps-skips a REAL
-- LOD-band crossing. This is a BOUNDED-DEFERRAL class (same family as lodReconThrottle),
-- bounded by the maxFrames floor, NOT an eviction hole; but a stale coarse band on an
-- approaching body has no superset backstop (unlike frustEps membership) → EYES-SENSITIVE
-- (toothpick/SwapIncompatible history). Ship-gate is NOT lodEpsDrift==0; it is "drift
-- bounded AND every elided swap recovered within lodReconEpsMaxFrames". Opt-IN this session
-- so tonight's leg MEASURES the parked win + motion drift for an eyes flip.
-- OPENGIRL_LODRECON_EPS=1 to enable (opt-IN — the ONLY default-OFF lever in this stack).
{-# NOINLINE lodReconEpsEnabled #-}
lodReconEpsEnabled :: Bool
lodReconEpsEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_EPS"
  pure $! mv == Just "1"

-- | Position epsilon (metres, OPENGIRL_LODRECON_EPS_M, default 0.5). TIGHTER than frustEps's
-- 4.0 — LOD-band staleness on an approaching body is more visible than the superset-backstopped
-- membership staleness frustEps defers, so a smaller camera move forces a re-run.
{-# NOINLINE lodReconEpsM #-}
lodReconEpsM :: Float
lodReconEpsM = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_EPS_M"
  pure $! case mv >>= readMaybe of { Just v | v >= 0.0 -> v; _ -> 0.5 }

-- | L1-a hard re-run floor (render-frames, OPENGIRL_LODRECON_EPS_MAXFRAMES, default 32).
-- Bounds worst-case coarse-LOD-on-approach to <= 32 frames even on a perfectly parked camera
-- (tighter than frustEps's 64 — LOD staleness has no superset backstop). BLOCKER per spec.
{-# NOINLINE lodReconEpsMaxFrames #-}
lodReconEpsMaxFrames :: Int
lodReconEpsMaxFrames = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LODRECON_EPS_MAXFRAMES"
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 32 }

-- | L1 eps baseline: (camX, camY, camZ, structGen, frame) captured at the last ACTUAL LOD
-- reconcile run. Comparing the current camera vs THIS fixed pose bounds CUMULATIVE drift (not
-- per-check). Sentinel gen=maxBound / frame=-100000 so the first periodic frame always runs
-- (any real struct-gen differs from the sentinel). Render-thread-only CAF.
{-# NOINLINE lodReconCamBaselineRef #-}
lodReconCamBaselineRef :: IORef (Float,Float,Float,Word64,Int)
lodReconCamBaselineRef = unsafePerformIO (newIORef (0,0,0, maxBound, -100000))

-- | L1 telemetry: cumulative eps-elided periodic passes (lodEpsSkip=S) + Σ elided candidate
-- swaps (lodEpsDrift=D, the read-only lodReconcileShadowCount fold). Reset each [EVICTPROF2]
-- window; bumped only under evictProfile2On (OFF path adds no counter traffic).
{-# NOINLINE epLodEpsSkipRef #-}
epLodEpsSkipRef :: IORef Int
epLodEpsSkipRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epLodEpsDriftRef #-}
epLodEpsDriftRef :: IORef Int
epLodEpsDriftRef = unsafePerformIO (newIORef 0)

-- | The in-frustum mesh-set size at the LAST actual reconcile run (force-trigger
-- baseline). Init negative so the first eligible even-frame always force-runs.
-- Render-thread-only CAF.
{-# NOINLINE lodReconLastFpSizeRef #-}
lodReconLastFpSizeRef :: IORef Int
lodReconLastFpSizeRef = unsafePerformIO (newIORef (-100000))

-- | Memoized converged self-avatar transitive-attachment localID set (30fps rung 1,
-- 2026-07-03). The 'closeSelf' fixpoint that feeds the LOD reconcile re-folds
-- 'Map.elems objectsRaw' (~20k) EACH fixpoint step until convergence (~9ms) — the
-- dominant closeSelfMs cost. The self attachment set changes only on attach/detach or
-- TP, so the converged set is memoized here and recomputed only (a) every
-- 'selfLidsRecomputeEvery'-th reconcile pass, (b) on a lodSizeJump force-run, or
-- (c) SELF-HEAL: the current self LID is absent from the memo (avatar re-LID'd) or a
-- memoized LID has vanished from objectsRaw (the TP path — this module has NO external
-- TP reset hook; verified 2026-07-03 that frustumQueryCacheRef/lodReconLastFpSizeRef/
-- refitPassFrameRef are referenced ONLY here, main never resets them). Benign staleness:
-- a self attachment briefly gets a distance-based LOD instead of forced-HIGH.

-- | Reconcile-pass counter backing the every-Nth-pass recompute of 'selfLidsMemoRef'.

-- | Recompute the memoized self-attachment set every Nth reconcile pass (default 4).
selfLidsRecomputeEvery :: Int
selfLidsRecomputeEvery = 4

-- | Memoized converged self-avatar LID closure for the RE-FIT pass (30fps rung 1,
-- 2026-07-04). The re-fit block re-runs a 'closeSelfR' fixpoint — a byte-identical
-- TWIN of the reconcile 'closeSelf' above — that re-folds 'Map.elems objectsRaw'
-- (~17.7k) K times PER PASS (every 'refitPassMinInterval' frames) to rebuild the
-- self-LID set that exempts self textures from demotion. This is a SECOND, un-memoized
-- copy of the exact work rung-1 already memoized for the LOD reconcile.
--
-- We do NOT reuse 'selfLidsMemoRef' directly: that ref is maintained ONLY inside the
-- @when (lodReconcilerEnabled && runReconcile)@ block, so it is (a) empty when the LOD
-- reconciler is opt-out-disabled (OPENGIRL_LOD_RECONCILER=0) and (b) up to
-- ~2*lodReconEveryEven render-frames stale under the reconcile throttle — either would
-- silently strip the re-fit self-exemption and let self textures be demoted. This
-- PARALLEL memo is maintained by the re-fit block itself (self-sufficient), on the same
-- benign-staleness policy as 'selfLidsMemoRef': recompute on empty / seed-absent /
-- vanished-LID self-heal (detach/TP) / every 'selfLidsRecomputeEvery'-th re-fit pass
-- (the catch-all that bounds attach/reparent staleness). Steady-state (where the pass
-- fires every mod-N frame) is mutation-free, so the memo == a fresh fixpoint there and
-- the [Refit] decision stream is unchanged. NOTE: 'selfTexUUIDs' is deliberately NOT
-- memoized on this same invalidation — it also depends on per-self-object texture-ID
-- CONTENT (outfit texture swaps have no structural signal) and on the @soFullID ==
-- agentId@ baked-body belt+braces (a re-LID edge), so it is rebuilt FRESH each pass from
-- the memoized LID set (see the re-fit block); only the expensive full-objectsRaw
-- fixpoint is memoized here.
{-# NOINLINE refitSelfLidsMemoRef #-}
refitSelfLidsMemoRef :: IORef (Set Word32)
refitSelfLidsMemoRef = unsafePerformIO (newIORef Set.empty)

-- | Re-fit-pass counter backing the every-Nth-pass recompute of 'refitSelfLidsMemoRef'.
{-# NOINLINE refitSelfLidsPassRef #-}
refitSelfLidsPassRef :: IORef Int
refitSelfLidsPassRef = unsafePerformIO (newIORef 0)

-- | RE-FIT (Increment 3) fire threshold: the re-fit pass runs only when vramRatio
-- exceeds this. Default 0.80 — LIVE-VALIDATED (2026-06-06): TestVenue settles at vramP
-- 0.85-0.92, so a 0.88 default never engaged ("ships effectively-off"); 0.80 engages
-- at real live pressure while staying a no-op at lighter regions (e.g. FSI < 0.80).
-- Paired with the decode-path sticky-floor release (0.72) for up/down hysteresis —
-- re-fit shrinks above 0.80, the floor holds shrunk textures down to 0.72, below
-- which refinement resumes. (OPENGIRL_REFIT_FIRE.)
{-# NOINLINE refitFireThreshold #-}
refitFireThreshold :: Double
refitFireThreshold = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_FIRE"
  pure $! case mv >>= readMaybe of
    Just v | v >= 0.0 -> v
    _                 -> 0.80

-- VRAM residency (Step 2b perf): ADAPTIVE re-fit-pass cadence. The pass does disk reads
-- ('readRefitJ2C') + GPU decodes on the RENDER THREAD; firing it every frame (continuous
-- crowd-load keeps producing demote candidates, since the decode path seeds new textures
-- at distance-band levels not the screen floor) is per-frame waste that tanks FPS. Instead
-- of a fixed gap, the interval ADAPTS to demand (yeuph: "the more it has to fire, the more
-- it can fire" — part of the adaptive arc): it snaps to MIN whenever a pass actually
-- demotes something (sustained work / heavy scene / slow hardware → fire fast) and ramps
-- toward MAX each idle pass (nothing to demote → back off to near-idle, near-zero cost).
-- OPENGIRL_REFIT_PASS_MIN / _MAX override.
{-# NOINLINE refitPassMinInterval #-}
refitPassMinInterval :: Int
refitPassMinInterval = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_PASS_MIN"
  pure $! case mv >>= readMaybe of { Just n | n > 0 -> n; _ -> 3 }

{-# NOINLINE refitPassMaxInterval #-}
refitPassMaxInterval :: Int
refitPassMaxInterval = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_PASS_MAX"
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 90 }

-- 2026-07-04 (RE-FIT arc, fix-shape #4): snap-to-MIN threshold. At a loaded steady state
-- the two sensors straddle their thresholds perpetually (lagged vramRatio > fire threshold
-- keeps demote eligible; fast vramFast < sharpen ceiling keeps sharpen eligible), so SOME
-- pass output is perpetual and "snap on ANY productive pass" pinned the interval at MIN=3
-- forever (96% of 431 passes, _REFIT_RECON_2026-07-04.md) = the mod-4 evictPass spike.
-- Now only a genuinely PRESSURED pass — one that fills a whole batch (refit >= refitBatch,
-- the per-pass demote/sharpen budget) — snaps to MIN; trickle passes (0 < refit < snapAt)
-- ramp toward MAX like idle ones, so equilibrium backs off while cold-load/TP bursts
-- (refit 8-20 observed) stay max-responsive. Tradeoff: slow-trickle convergence to the
-- VRAM set point takes longer (the recon's "mild residency-convergence latency").
-- OPENGIRL_REFIT_SNAP_AT overrides; =1 restores the legacy any-productive-pass snap
-- (the single-variable A/B lever).
{-# NOINLINE refitSnapAt #-}
refitSnapAt :: Int
refitSnapAt = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_SNAP_AT"
  pure $! case mv >>= readMaybe of { Just n | n > 0 -> n; _ -> refitBatch }

-- 2026-07-04 (RE-FIT arc, design option (d) "gap-aware demote gate" — the ROOT fix for
-- perpetual demote eligibility): the lagged driver-heap sensor is a HIGH-WATER MARK that
-- texture demotion CANNOT lower — the ImagePool returns a 64MB block to the driver only
-- when it FULLY empties (texture_manager.cpp:957-959), so freed texture regions stay
-- "used" in heapUsage. A lagged-only gate therefore left demote chasing a sensor its own
-- action can't move (lagged pinned 86-90% while fast reads 77-80%) = a full demote batch
-- every pass forever = the mod-4 refit cadence's fuel. Demote now ALSO requires the FAST
-- synchronous byte sensor to show real texture pressure (>= vramSetPoint), mirroring the
-- engine's own R2c evict fast-gate fix (texture_manager.cpp:931-954). The lagged conjunct
-- stays as the coarse backstop. Sharpen is UNTOUCHED (the ed0c735b coarse-ground/blurry-
-- doorway fix is preserved). OPENGIRL_REFIT_DEMOTE_FAST_GATE=0 restores lagged-only
-- (opt-out / single-variable A/B lever).
{-# NOINLINE refitDemoteFastGateOn #-}
refitDemoteFastGateOn :: Bool
refitDemoteFastGateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFIT_DEMOTE_FAST_GATE"
  pure (v /= Just "0")

-- Cumulative count of passes where the lagged sensor alone would have fired demote but
-- the fast gate suppressed it (quantifies the spurious-demote rate pre/post fix).
{-# NOINLINE refitDemoteSuppressedRef #-}
refitDemoteSuppressedRef :: IORef Int
refitDemoteSuppressedRef = unsafePerformIO (newIORef 0)

-- Last frame the re-fit pass actually fired (rate-limit gate state). Init negative so
-- the first eligible frame fires.
{-# NOINLINE refitPassFrameRef #-}
refitPassFrameRef :: IORef Int
refitPassFrameRef = unsafePerformIO (newIORef (-1000))

-- ADAPTIVE current interval (frames between passes). Snaps to MIN on a productive pass,
-- ramps toward MAX (by MIN each idle pass) when nothing needs demoting. Init to MIN so the
-- first pressure burst is responsive.
{-# NOINLINE refitPassIntervalRef #-}
refitPassIntervalRef :: IORef Int
refitPassIntervalRef = unsafePerformIO (newIORef refitPassMinInterval)

-- ---------------------------------------------------------------------------
-- [EVICTPROF2] sub-stage profiler (2026-06-14, brick #3)
--
-- PROFILE-FIRST instrumentation: breaks the ~162ms even-frame eviction cost
-- into per-sub-stage QPC-measured millisecond accumulators, emitted once per
-- N-even-frame window. Diagnostic; default-OFF; INERT when off (the
-- per-stage QPC reads are skipped by guarding on 'evictProfile2On', so when
-- the flag is off the only added work is one Bool read per gate). Does NOT
-- change eviction behavior — pure measurement.
--
-- Gate: OPENGIRL_EVICT_PROFILE2=1.
-- ---------------------------------------------------------------------------

-- | Whether [EVICTPROF2] sub-stage profiling is armed (OPENGIRL_EVICT_PROFILE2=1).
{-# NOINLINE evictProfile2On #-}
evictProfile2On :: Bool
evictProfile2On = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_PROFILE2"
  pure $! v == Just "1"

-- | Single-frame spike attribution gate ([MESHEVICTSPIKE]) — shares OpenGirl's
-- OPENGIRL_SCENE_PROFILE var so one run lights all three spike loggers
-- (SCENESPIKE / SCENETAILSPIKE / this). Diagnostic, default-OFF.
{-# NOINLINE sceneProfileOn #-}
sceneProfileOn :: Bool
sceneProfileOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SCENE_PROFILE"
  pure $! v == Just "1"

-- | TOUCH-GATE (spike #2 Candidate A, default-ON opt-out): frustumProtect is
-- FROZEN (cached) between mod-8 queries and on eps-skip holds, so re-touching
-- the identical ~1k-mesh set on every even frame is redundant work. When ON,
-- the touch loop runs only when the set was actually REBUILT (+ a bounded
-- safety cadence). Safety = SET MEMBERSHIP, not the age stamp: frustumProtect
-- ⊆ extremeProtect ⊆ fullProtect excludes in-frustum meshes from every
-- evictOldest regardless of last_used staleness. (Staler stamps make meshes
-- look OLDER = MORE evictable — the membership union is the guard, never the
-- age gate. epEvictInFrustumRef proves it holds: must stay 0.)
{-# NOINLINE meshEvictTouchGateOn #-}
meshEvictTouchGateOn :: Bool
meshEvictTouchGateOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_MESHEVICT_TOUCH_GATE"
  pure $! mv /= Just "0"

-- Bounded-staleness backstop: force a full touch every 16 render frames (16 is
-- even, so it always lands on a pass frame) — ≪ the 60-frame evict min-age.
touchSafetyEvery :: Int
touchSafetyEvery = 16

-- | L3 — TOUCH DE-STACK (2026-07-06, OPENGIRL_TOUCH_DESTACK, DEFAULT-ON opt-out): move the
-- ~1150-entry frustumProtect residency stamp OFF the mod8==0 frustum-query frame (where it
-- compounds with the frFfi query + lodPres reconcile into one additive spike) onto its own
-- even slot 'touchPhase'. Membership is UNCHANGED — touch only stamps last_used for warm-tier
-- aging; the fullProtect union is the evict guard (evictInFrustum==0 stays trivially true), so
-- re-cadencing it is pure timing/dedup. Under the touch-gate the set is frozen between rebuilds,
-- so stamping on mod8==2 (cached set) is bit-identical work to stamping it on mod8==0. The
-- query frame's phase DRIFTS (fires on frustumQueryEvery+eps, not pinned to mod8==0), so this
-- SPREADS rather than guarantees separation — a bucket-percentile win, not a worst-frame one.
-- OPENGIRL_TOUCH_DESTACK=0 restores the prior fpRebuilt-driven cadence (byte-identical A/B).
{-# NOINLINE touchDestackOn #-}
touchDestackOn :: Bool
touchDestackOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_TOUCH_DESTACK"
  pure $! mv /= Just "0"

-- | Even slot the de-stacked touch stamp lands on (mod 8). 2 = clean of the mod8==0
-- query/structuralDirty/fbNrBuild frame and the mod8==6 uploadRebuild frame.
touchPhase :: Int
touchPhase = 2

-- | LEAN EVICTION TELEMETRY (2026-07-05, DEFAULT-ON opt-out): logS40Evicts'
-- per-UUID [Evict]/[Churn] putStrLn loop was the mod-2 t2 spike (O(batch),
-- up to 128-384 lines per fire, UNGATED). Lean = one summary line per fire,
-- identical churn state. OPENGIRL_EVICT_LOG_LEAN=0 restores per-UUID lines
-- (byte-identical baseline; the cohort-forensics mode).
{-# NOINLINE evictLogLeanOn #-}
evictLogLeanOn :: Bool
evictLogLeanOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_LOG_LEAN"
  pure $! v /= Just "0"

-- | QPC ticks-per-second, read once. Used to convert tick deltas → ms.
{-# NOINLINE evictProfFreq #-}
evictProfFreq :: Int64
evictProfFreq = unsafePerformIO queryPerformanceFrequency

-- | Window length in EVEN frames before an [EVICTPROF2] line is emitted + reset.
-- OPENGIRL_EVICT_PROFILE2_WIN (default 30 even frames).
{-# NOINLINE evictProfWindow #-}
evictProfWindow :: Int
evictProfWindow = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_PROFILE2_WIN"
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 30 }

-- | Per-sub-stage cumulative-ms accumulators over the current window.
-- Order: protect, lodRecon, tierFast, mcEntries, evict, closeSelf, log, total.
-- One IORef each (avoids a record allocation on the hot path).
{-# NOINLINE epProtectRef #-}
epProtectRef :: IORef Double
epProtectRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epLodReconRef #-}
epLodReconRef :: IORef Double
epLodReconRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epTierFastRef #-}
epTierFastRef :: IORef Double
epTierFastRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epMcEntriesRef #-}
epMcEntriesRef :: IORef Double
epMcEntriesRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epEvictRef #-}
epEvictRef :: IORef Double
epEvictRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epCloseSelfRef #-}
epCloseSelfRef :: IORef Double
epCloseSelfRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epLogRef #-}
epLogRef :: IORef Double
epLogRef = unsafePerformIO (newIORef 0)
-- brick #3 (2026-06-14): four new sub-timers that carve up the ~45ms otherMs
-- residual into the previously-uninstrumented per-even-frame chunks.
-- atlasStat: the engine atlas/frame/VRAM-residency-stat FFI query calls.
-- drain    : the per-frame deferred/pending tier-transition drain FFI call.
-- visHist  : the rolling vis-history Seq push + reset (setRenderFrame/flushTouches
--            already live inside the protectMs span, so this is the Seq tail only).
-- telemetry: the mod-600/mod-120/mod-60 diagnostic blocks ([ProtectDiag]/[QualBias]/
--            [VRAMResidency]/[TAM-WARM-LRU]/[TAM-A3]/[ColdDiag] + their FFI reads/audit).
{-# NOINLINE epAtlasStatRef #-}
epAtlasStatRef :: IORef Double
epAtlasStatRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epDrainRef #-}
epDrainRef :: IORef Double
epDrainRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epVisHistRef #-}
epVisHistRef :: IORef Double
epVisHistRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epTelemetryRef #-}
epTelemetryRef :: IORef Double
epTelemetryRef = unsafePerformIO (newIORef 0)
-- 2026-06-19 (threading profile-first): isolate the texture RE-FIT pass
-- (runTextureRefitPass + its selfTex/closeSelfR folds, :1139-1167) out of otherMs.
-- The threading attribution swarm inferred this is the dominant unattributed
-- eviction-tail cost (16-29ms); this probe MEASURES it before any worker is built.
{-# NOINLINE epRefitRef #-}
epRefitRef :: IORef Double
epRefitRef = unsafePerformIO (newIORef 0)
-- 2026-07-04 (30fps rung 1): three INNER sub-timers that carve the refitMs span into
-- its three ranked sub-costs, so one stdout line names the dominant one. NOT added to
-- attribAvg (they are sub-slices of refitMs, already attributed) — informational only.
--   refitT1: prep = closeSelfR fixpoint (now memoized) + the selfTexUUIDs full scan.
--   refitT2: candidate prep = engResolutionMaxMap bulk FFI + decoded-map scans + sortOn.
--   refitT3: the decode/upload foldM (disk read + engine OpenJPEG decode + queueUpload).
-- t2/t3 are measured INSIDE runTextureRefitPass (TextureCache) and threaded back as raw
-- QPC tick deltas via 'epNow' passed in — 0 when OPENGIRL_EVICT_PROFILE2 is off.
{-# NOINLINE epRefitT1Ref #-}
epRefitT1Ref :: IORef Double
epRefitT1Ref = unsafePerformIO (newIORef 0)
{-# NOINLINE epRefitT2Ref #-}
epRefitT2Ref :: IORef Double
epRefitT2Ref = unsafePerformIO (newIORef 0)
{-# NOINLINE epRefitT3Ref #-}
epRefitT3Ref :: IORef Double
epRefitT3Ref = unsafePerformIO (newIORef 0)
-- 2026-07-04 (30fps rung 2): three sub-timers splitting the query-frame frustFfi span
-- (the else-branch inside 'frustumProtect', charged whole to evFrustFfiTkRef) into its
-- three ranked sub-costs, so one stdout line names the dominant one:
--   frFfi : the engineQueryFrustumMembership ccall + peekArray return.
--   frFp  : building the in-frustum object list + the mesh-UUID residency set 'fp'.
--   frTex : building the in-frustum TEXTURE-UUID set (0 on the coarsened skip queries).
-- These ONLY accumulate on QUERY frames (1 in frustumQueryEvery=8 even frames — the
-- else-branch runs; throttled frames reuse the cache and add nothing), yet the emit
-- divides by the window's even-frame count, so the printed avg is ~1/8 of the per-query
-- cost — read it as a window average, NOT a per-query time. NOT added to attribAvg (a
-- sub-slice of the Wave-B frustFfi tiling column, already attributed) — informational.
{-# NOINLINE epFrFfiRef #-}
epFrFfiRef :: IORef Double
epFrFfiRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrFpRef #-}
epFrFpRef :: IORef Double
epFrFpRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrTexRef #-}
epFrTexRef :: IORef Double
epFrTexRef = unsafePerformIO (newIORef 0)
-- 2026-07-06 frFfi DECOMPOSITION: the overnight P0 recon proved the engine WALK
-- is only 5-13ms ([FRUSTQ] times the per-object loop ONLY) while the frFfi
-- bracket spikes 40-107ms. The gap candidates are all Haskell/boundary spans the
-- walk timer cannot see: (a) the engine-side shared-snapshot ensure
-- (frameNearbyEnsure = scene shared-lock WAIT + full-refill copy — timed
-- engine-side, printed on [FRUSTQ]), (b) safe-ccall capability handoff/re-acquire,
-- (c) the peekArray [Word32] materialization. Split the frFfi bracket:
--   frCall : the raw ccall span (= engine ensure + lock + walk + safe-call overhead;
--            subtract [FRUSTQ] ensMax/walk to isolate the boundary cost).
--   frPeek : the peekArray marshal span.
--   (allocaArray = frFfi − frCall − frPeek, not separately stored.)
-- Window MAXes kept for both (spike shape matters; the window avg is ~1/8-diluted).
{-# NOINLINE epFrCallRef #-}
epFrCallRef :: IORef Double
epFrCallRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrCallMaxRef #-}
epFrCallMaxRef :: IORef Double
epFrCallMaxRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrPeekRef #-}
epFrPeekRef :: IORef Double
epFrPeekRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrPeekMaxRef #-}
epFrPeekMaxRef :: IORef Double
epFrPeekMaxRef = unsafePerformIO (newIORef 0)
-- Tex-set coarsening ENGAGEMENT counters over the window: rebuilt-queries / total-queries.
-- Emitted as 'frTexReb=N/M'. At OPENGIRL_FRUST_TEX_EVERY default (4) expect N/M ~= 1/4;
-- at =1 (A/B baseline) expect N==M (every query rebuilds) — proves the coarsening fired.
{-# NOINLINE epFrTexRebRef #-}
epFrTexRebRef :: IORef Int
epFrTexRebRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrTexQRef #-}
epFrTexQRef :: IORef Int
epFrTexQRef = unsafePerformIO (newIORef 0)
-- frTex delta/full rebuild split + drift (delta-set vs full ground truth on reconcile
-- frames). frTexDrift should be ~0 (delta == full); a persistent nonzero = a staleness bug.
{-# NOINLINE epFrTexDeltaRef #-}
epFrTexDeltaRef :: IORef Int
epFrTexDeltaRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrTexFullRef #-}
epFrTexFullRef :: IORef Int
epFrTexFullRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrTexDriftRef #-}
epFrTexDriftRef :: IORef Int
epFrTexDriftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epS4SetDriftRef #-}
epS4SetDriftRef :: IORef Int
epS4SetDriftRef = unsafePerformIO (newIORef 0)
-- Per-rebuild frTex TIME split by mode (delta vs full) — the confound-proof win signal:
-- perDelta << perFull on the SAME leg proves the incremental rebuild is cheaper than full
-- (no crowd/content-position confound, unlike a two-leg totalMs A/B).
{-# NOINLINE epFrTexDeltaMsRef #-}
epFrTexDeltaMsRef :: IORef Double
epFrTexDeltaMsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrTexFullMsRef #-}
epFrTexFullMsRef :: IORef Double
epFrTexFullMsRef = unsafePerformIO (newIORef 0)
-- Camera-epsilon reuse ENGAGEMENT counters over the window: eps-skipped-queries /
-- total would-be queries. Emitted as 'frEpsSkip=S/Q'. Static soak (EPS on) expects
-- S~=Q (every would-be query skipped, frFfi/frFp→0); the orbit bench expects S~=0
-- (angEps trips every query = SAFE); OPENGIRL_FRUST_EPS=0 keeps S==0 (gate off). Both
-- bump only under frustEpsEnabled, so the OFF path adds no counter traffic.
{-# NOINLINE epFrEpsSkipRef #-}
epFrEpsSkipRef :: IORef Int
epFrEpsSkipRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrEpsQRef #-}
epFrEpsQRef :: IORef Int
epFrEpsQRef = unsafePerformIO (newIORef 0)
-- STAGE A2 drift oracles (over the window; bumped only under evictProfile2On, on the
-- periodic full-pull frames — every 'frFullEvery'-th query). frMembDrift = Σ|maintained
-- △ full peek| where 'maintained' = the delta applied to the prior IntSet (so this
-- measures drift ACCRUED over the window before the reset-to-full); frFpDrift = Σ|derived
-- fp △ legacy list-built fp| (0 BY CONSTRUCTION — same LIDs, same objectsRaw — the belt
-- against a derivation bug). BOTH must stay 0. frMembOvfl = # fullResync self-heals
-- (scene-clear reset / would-exceed-cap); frFullPulls = # full-fill frames (periodic +
-- fallback + cold start). The tiny-cap / TP paths drive frMembOvfl > 0.
{-# NOINLINE epFrMembDriftRef #-}
epFrMembDriftRef :: IORef Int
epFrMembDriftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrFpDriftRef #-}
epFrFpDriftRef :: IORef Int
epFrFpDriftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrMembOvflRef #-}
epFrMembOvflRef :: IORef Int
epFrMembOvflRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epFrFullPullsRef #-}
epFrFullPullsRef :: IORef Int
epFrFullPullsRef = unsafePerformIO (newIORef 0)
-- STAGE B1 SHADOW (scenefeed Phase C) — the frSchedParity TRANSITIONAL oracle. The engine
-- evaluates the frustum-query due-decision engine-side (draw_builder.cpp add-to-graph,
-- perf-inert SHADOW, gated on OPENGIRL_EVICT_PROFILE2) against a port of THIS module's
-- camera-eps gate (:1772-1802). These let the window emit compare the engine's due cadence
-- vs Haskell's ACTUAL query cadence before the B-flip (OPENGIRL_FRUST_SELF_SCHED) moves
-- scheduling engine-side. 'epFrSchedHsQuery' = Haskell actual queries this window (bumped
-- when fpRebuilt). The engine's counters are CUMULATIVE (from the getters), so the window
-- delta is (cumNow − prevSnapshot); 'frSchedEngineDuePrev'/'frSchedConsiderPrev' hold the
-- prev-window cumulative snapshots (updated at emit, NOT window-reset). frSchedParity =
-- |engineDueWin − hsQueryWin| — a CADENCE gauge (small-nonzero expected from the angle-
-- metric difference + ≤1-frame camera-read skew; a GROWING value = a due-predicate port bug).
{-# NOINLINE epFrSchedHsQueryRef #-}
epFrSchedHsQueryRef :: IORef Int
epFrSchedHsQueryRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frSchedEngineDuePrevRef #-}
frSchedEngineDuePrevRef :: IORef Word64
frSchedEngineDuePrevRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frSchedConsiderPrevRef #-}
frSchedConsiderPrevRef :: IORef Word64
frSchedConsiderPrevRef = unsafePerformIO (newIORef 0)
{-# NOINLINE epTotalRef #-}
epTotalRef :: IORef Double
epTotalRef = unsafePerformIO (newIORef 0)
-- | Count of even frames accumulated into the current window.
{-# NOINLINE epWindowFramesRef #-}
epWindowFramesRef :: IORef Int
epWindowFramesRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- Wave-A always-on per-frame eviction sub-timers (2026-07-03, 30fps rung 1).
--
-- Unlike the [EVICTPROF2] window accumulators above (window-averaged, gated on
-- OPENGIRL_EVICT_PROFILE2), these hold the CURRENT even-frame's raw QPC tick
-- deltas UNCONDITIONALLY (a couple of counter reads, microseconds) so the frame-
-- attribution CSV can charge the eviction pass on every run. The CSV builder in
-- @main@ read-and-zeros them each frame via 'takeEvictionTimers'; the zeroing is
-- what makes odd (non-eviction) frames report 0. Ticks share the main-loop QPC
-- frequency, so PerfTrace converts them with its own 'ms'' helper.
--   distProt : the lazy distanceProtect objectsRaw scan (force-then-time site).
--   evictPass: the whole 'runMeshEvictionPolicy' pass (top..end).
--   lodRecon : the 'runEngineLODReconcile' swap pass (0 on reconcile-throttled frames).
--   closeSelf: the closeSelf fixpoint + inFrustum spine build (0 when reconcile off).
{-# NOINLINE evDistProtTkRef #-}
evDistProtTkRef :: IORef Int64
evDistProtTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evEvictPassTkRef #-}
evEvictPassTkRef :: IORef Int64
evEvictPassTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evLodReconTkRef #-}
evLodReconTkRef :: IORef Int64
evLodReconTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evCloseSelfTkRef #-}
evCloseSelfTkRef :: IORef Int64
evCloseSelfTkRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- Wave-B always-on per-frame eviction TILING sub-timers (2026-07-04, 30fps rung 1).
--
-- The Wave-A timers above named distProt/lodRecon/closeSelf but left ~100-180ms of
-- the mod-8 eviction-pass spike UNATTRIBUTED. Wave-B adds a CONTIGUOUS QPC tiling of
-- the WHOLE pass (epTStart..epTEnd) so the new columns SUM to evictPassMs exactly:
--
--   evictPassMs = visSet + distProt + frustFfi + touch + protAsm + lodPres + other
--
-- Every span abuts the next at a single QPC read (no gaps, no double-reads). The
-- Wave-A closeSelf/lodRecon are FINER sub-slices INSIDE lodPres; evEvictSweep is a
-- finer sub-slice INSIDE other (the 3 evictOldest calls, accumulated) — neither is
-- part of the tiling sum. Laziness: each span FORCES the lazy structure it builds at
-- the timing site (visSet is strict by construction; fullProtect is Set.size-forced;
-- the frustum fp/inFrustumTex are bang-forced+consumed; the pressure/lodBias let is
-- forced by setLodBias) so the columns attribute honestly — see per-span notes at the
-- write sites.
--   visSet     : top of pass → distProt start (setRenderFrame/flushTouches/visSet
--                ∪ K8-history / selfAttach fetch / distance-prep).
--   frustFfi   : distProt end → touch-loop start (hoverProtect + the frustum-query
--                FFI + in-frustum set/tex build + setFrustumResidentSet).
--   touch      : the per-protected-mesh residency touchMesh loop.
--   protAsm    : touch end → LOD-reconcile gate (fullProtect union force + atlas/frame
--                -stat FFI reads + pressure/lodBias let + setLodBias/VramPressure).
--   lodPres    : the whole per-LOD reconcile block (gate + closeSelf + inFrustum +
--                runEngineLODReconcile). closeSelf/lodRecon are sub-slices of this.
--   other      : reconcile end → pass end (re-fit + Tier1/Tier2/drain/telemetry/
--                Preempt/vis-history). evEvictSweep is a sub-slice of this.
{-# NOINLINE evVisSetTkRef #-}
evVisSetTkRef :: IORef Int64
evVisSetTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evFrustFfiTkRef #-}
evFrustFfiTkRef :: IORef Int64
evFrustFfiTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evTouchTkRef #-}
evTouchTkRef :: IORef Int64
evTouchTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evProtAsmTkRef #-}
evProtAsmTkRef :: IORef Int64
evProtAsmTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evLodPresTkRef #-}
evLodPresTkRef :: IORef Int64
evLodPresTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evEvictSweepTkRef #-}
evEvictSweepTkRef :: IORef Int64
evEvictSweepTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evOtherTkRef #-}
evOtherTkRef :: IORef Int64
evOtherTkRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- V1-d — NAMING THE evictPass RESIDUE (board 2026-08-10 4.1 row V1-d, bar P5)
-- ---------------------------------------------------------------------------
-- @otherMs@ is 5.44 ms — 48.5 % of a pass that costs 11.22 ms on the half of
-- frames it fires and 5.61 ms/frame amortised ( 1.8). __Half of the largest
-- render-thread block sat in a bucket whose name means \"everything left
-- over\".__
--
-- The stretches were already MEASURED (the same QPC stamps the mod-600
-- @[EVICT-OTHER]@ line prints) but never reached the CSV, so no corpus query
-- could see them and the column stayed 48.5 % opaque. These six refs promote
-- exactly those stamps to columns, and @otherMs@ becomes the RESIDUAL after
-- them — the @[FBBRK] residMs@ pattern: a proof obligation that must read ~0,
-- not a bucket.
--
-- __The @otherMs@ column therefore CHANGES MEANING at this commit__ (PREREG
-- D-5). Post-V1 @otherMs@ is not the pre-V1 quantity; any cross-corpus read of
-- it must stratify on the @[PROV] gitSha@ line.
--
-- New tiling, and it is contiguous:
--
-- @
--   visSet + distProt + frustFfi + touch + protAsm + lodPres
--         + preRefit + refit + tel120 + tier12dr + tel60pre + evTail
--         + other(residual)  ==  evictPass
-- @
--
-- @evictSweepMs@ remains a SUB-SLICE of @tier12dr@ and must never be added to
-- that sum — double-counting it would push the residual negative, which is
-- exactly the failure mode a residual exists to make visible.
{-# NOINLINE evOthPreRefitTkRef #-}
evOthPreRefitTkRef :: IORef Int64
evOthPreRefitTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evOthRefitTkRef #-}
evOthRefitTkRef :: IORef Int64
evOthRefitTkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evOthTel120TkRef #-}
evOthTel120TkRef :: IORef Int64
evOthTel120TkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evOthTier12TkRef #-}
evOthTier12TkRef :: IORef Int64
evOthTier12TkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evOthTel60TkRef #-}
evOthTel60TkRef :: IORef Int64
evOthTel60TkRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evOthTailTkRef #-}
evOthTailTkRef :: IORef Int64
evOthTailTkRef = unsafePerformIO (newIORef 0)
-- Always-on refit tick (unconditional QPC, unlike epRefitA/B which are
-- evictProfile2On-gated) — closes the only always-on attribution gap inside
-- "other" for the [MESHEVICTSPIKE] single-frame print. NOT exported to the CSV.
{-# NOINLINE evRefitTkRef #-}
evRefitTkRef :: IORef Int64
evRefitTkRef = unsafePerformIO (newIORef 0)
-- ---------------------------------------------------------------------------
-- EVICTSPLIT (2026-08-17) — LEVEL 2. Prereg: _EVICTSPLIT_PREREG_2026-08-17.md
-- ---------------------------------------------------------------------------
-- Step 1 of _EVICTPASS_SUCCESSOR_DESIGN_2026-08-17.md. @evictPassMs@ is p50
-- __8.899 ms = 15.0 % of the whole frame__ and 48.9 % of @sceneMs@ on the
-- re-based board — #1, and DOUBLED from 4.401 on the half-empty capture.
--
-- __The level-1 tiling above already closes__ (8.897 vs 8.899; @otherMs@ is a
-- residual reading ~0). What it cannot see is INSIDE the four rows that carry
-- 83 % of the pass, and every mechanism fork in the successor design is gated
-- on knowing which of them holds the mass:
--
-- @
--   lodPres      2.831   closeSelf is a THREE-thing bracket; lodRecon is opaque
--   evOthRefit   1.968   refitT1/T2/T3 exist but are PROFILE2-gated, never in CSV
--   protAsm      1.368   fully opaque -- and the board's biggest mover (+525 %)
--   evOthTier12  1.225   tT1/tT2 exist but are PRINT-ONLY (mod-600 [EVICT-OTHER])
-- @
--
-- Fourteen leaf spans below, each declaring its MECHANISM CLASS (the design's
-- fork taxonomy: enumeration walk / priority-score recompute / map-set
-- maintenance / FFI + engine frees / bookkeeping), plus the do-nothing ratio
-- and the per-pass worst leaf.
--
-- ⛔ INSTRUMENTS ONLY. Not one eviction decision, protect-set member, LOD swap,
-- refit pick, batch size or cadence changes in this commit.

-- | Master gate. __DEFAULT-ON, opt-OUT @OPENGIRL_EVICTSPLIT=0@__ (CLAUDE.md
-- default-on law: an instrument that ships off is an instrument that rots).
{-# NOINLINE evictSplitOn #-}
evictSplitOn :: Bool
evictSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICTSPLIT"
  pure $! v /= Just "0"

-- | Witness cadence (@OPENGIRL_EVICTSPLIT_EVERY@, default __122__). MUST stay
-- even: the pass is mod-2 gated, so an odd cadence would land on non-eviction
-- frames and print an all-zero line. Odd inputs are rounded up.
--
-- ⛔ WHY 122 AND NOT 120 — a real sampling defect caught on the first leg. The
-- reconcile fires on @frameCount `mod` 16 == 4@ (period 2*lodReconEveryEven=8
-- even frames, stagger phase 4) and the tel120 telemetry block fires on
-- @mod 120 == 0@. A cadence of 120 has a FIXED residue against both: it
-- sampled @lodPres@ on a reconcile frame __zero times in 35 lines__ (always
-- reading the ~0.002 ms throttled value) while sampling @tel120@ on its
-- firing frame __every single time__ (making it the reported "worst" leaf in
-- 30 of 35 lines). Both directions are the same bug: a fixed cadence against a
-- fixed period measures one phase forever.
--
-- 122 = 2 x 61, so its residue walks: mod 8 -> 2,4,6,0,... and mod 120 ->
-- 2,4,6,... Every phase of both schedules is eventually sampled. The CSV is
-- unaffected either way (it carries every frame) -- this is the witness line's
-- correctness, and a witness that lies about which leaf is worst is worse than
-- no witness.
{-# NOINLINE evictSplitEvery #-}
evictSplitEvery :: Int
evictSplitEvery = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICTSPLIT_EVERY"
  let n = case v >>= readMaybe of { Just k | k >= 2 -> k; _ -> 122 }
  pure $! if even n then n else n + 1

-- | QPC read only when the split instrument is armed; otherwise 0 (no syscall).
-- The 'epNow' / 'pmNow' idiom — the opt-out path is byte-for-byte the old code.
{-# INLINE esNow #-}
esNow :: IO Int64
esNow = if evictSplitOn then queryPerformanceCounter else pure 0

-- protAsm interior (parent 1.368 ms).
-- FFI: the three engine snapshot getters (atlas-full / atlas-usage / frame-stats).
{-# NOINLINE evPaStatTkRef #-}
evPaStatTkRef :: IORef Int64
evPaStatTkRef = unsafePerformIO (newIORef 0)
-- FFI + score: setLodBias + setTextureVramPressure. Forcing these publishes the
-- whole pressure/predictive/lodBias let-chain, so the bias arithmetic lands here.
{-# NOINLINE evPaPubTkRef #-}
evPaPubTkRef :: IORef Int64
evPaPubTkRef = unsafePerformIO (newIORef 0)
-- MAP/SET: the gated 5-way 'fullProtect' union force (visSet's own 9-way history
-- union is already isolated separately as visUnionMs — not double counted here).
{-# NOINLINE evPaFullTkRef #-}
evPaFullTkRef :: IORef Int64
evPaFullTkRef = unsafePerformIO (newIORef 0)
-- MAP/SET: the gated 'distanceProtect' shard-superset union force.
{-# NOINLINE evPaDistTkRef #-}
evPaDistTkRef :: IORef Int64
evPaDistTkRef = unsafePerformIO (newIORef 0)

-- lodPres interior (parent 2.831 ms — the largest interior row on the board).
-- BOOKKEEPING: throttle + eps gate + I-LODCHURN (incl. sceneGetStructGeneration).
{-# NOINLINE evLpGateTkRef #-}
evLpGateTkRef :: IORef Int64
evLpGateTkRef = unsafePerformIO (newIORef 0)
-- ENUMERATION: the selfLids fixpoint / memo-staleness check.
{-# NOINLINE evLpSelfTkRef #-}
evLpSelfTkRef :: IORef Int64
evLpSelfTkRef = unsafePerformIO (newIORef 0)
-- ENUMERATION WALK: the inFrustumAll spine build (cached-LID -> objectsRaw lookup
-- + frustumProtect membership filter). __This is the span the design's fork #1
-- ("mass in enumeration -> incremental/sharded candidate structure") is about.__
{-# NOINLINE evLpSpineTkRef #-}
evLpSpineTkRef :: IORef Int64
evLpSpineTkRef = unsafePerformIO (newIORef 0)
-- PRIORITY/SCORE: the staged re-promotion partition + nearest-first sortOn.
{-# NOINLINE evLpBudgetTkRef #-}
evLpBudgetTkRef :: IORef Int64
evLpBudgetTkRef = unsafePerformIO (newIORef 0)

-- refit interior (parent 1.968 ms).
-- ENUMERATION: closeSelfR fixpoint + selfTexUUIDs + gracedTexUUIDs objectsRaw scans.
{-# NOINLINE evRfPrepTkRef #-}
evRfPrepTkRef :: IORef Int64
evRfPrepTkRef = unsafePerformIO (newIORef 0)
-- FFI + ENGINE: runTextureRefitPass (candidate prep + decode/upload).
{-# NOINLINE evRfPassTkRef #-}
evRfPassTkRef :: IORef Int64
evRfPassTkRef = unsafePerformIO (newIORef 0)

-- tier12dr interior (parent 1.225 ms).
-- MAP/SET: the gated gracedMeshProtect force (the E1 deferred traversal).
{-# NOINLINE evT12GraceTkRef #-}
evT12GraceTkRef :: IORef Int64
evT12GraceTkRef = unsafePerformIO (newIORef 0)
-- ENUM + ENGINE FREES: Tier-1 block (evictOldest + FIF arming + log).
{-# NOINLINE evT12T1TkRef #-}
evT12T1TkRef :: IORef Int64
evT12T1TkRef = unsafePerformIO (newIORef 0)
-- ENUM + ENGINE FREES: Tier-2 block.
{-# NOINLINE evT12T2TkRef #-}
evT12T2TkRef :: IORef Int64
evT12T2TkRef = unsafePerformIO (newIORef 0)
-- FFI CROSSING + ENGINE FREES: c_mesh_cache_drain_pending_tier_transitions.
{-# NOINLINE evT12DrTkRef #-}
evT12DrTkRef :: IORef Int64
evT12DrTkRef = unsafePerformIO (newIORef 0)

-- | THE DO-NOTHING RATIO (prereg §1.3). Per-pass, read-and-zeroed with the spans.
--   examined = distProt slice objects + touched frustum meshes + inFrustumAll
--              spine length + refit-prep objectsRaw folds + grace stamp entries
--   acted    = LOD swaps dispatched + meshes evicted (all 3 tiers) + textures refit
-- @acted/examined@ is what picks between the design's Step-2 mechanism forks.
{-# NOINLINE evExamNRef #-}
evExamNRef :: IORef Int
evExamNRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evActNRef #-}
evActNRef :: IORef Int
evActNRef = unsafePerformIO (newIORef 0)

-- | Per-pass reconcile walk-vs-act snapshot drained from MeshCache:
-- @(examined, survivors, tier-gated candidates, dispatched)@. Witness-line only;
-- 'dispatched' is folded into 'evActNRef'. Zeroed at pass top so a throttled pass
-- reports 0 rather than repeating the last reconcile.
{-# NOINLINE evLodCntRef #-}
evLodCntRef :: IORef (Int, Int, Int, Int)
evLodCntRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | Per-pass WORST leaf span: (ticks, id). Ids are the fixed table in
-- 'evSplitLeafName' — a mean-only table hides a pass whose mass moved.
{-# NOINLINE evWorstTkRef #-}
evWorstTkRef :: IORef (Int64, Int)
evWorstTkRef = unsafePerformIO (newIORef (0, 0))

-- | Fixed leaf-id table. Stable across commits — a corpus query joins on the id,
-- so ids are APPENDED, never renumbered.
evSplitLeafName :: Int -> String
evSplitLeafName i = case i of
  1  -> "visSet";    2  -> "distProt";  3  -> "frustFfi";  4  -> "touch"
  5  -> "paStat";    6  -> "paPub";     7  -> "paFull";    8  -> "paDist"
  9  -> "visUnion";  10 -> "paRest";    11 -> "lpGate";    12 -> "lpSelf"
  13 -> "lpSpine";   14 -> "lpBudget";  15 -> "lodRecon";  16 -> "preRefit"
  17 -> "rfPrep";    18 -> "rfPass";    19 -> "rfRest";    20 -> "tel120"
  21 -> "t12Grace";  22 -> "t12T1";     23 -> "t12T2";     24 -> "t12Dr"
  25 -> "tel60";     26 -> "tail";      _  -> "none"

-- Touch-gate oracle: count of evicted meshes that were in frustumProtect at
-- eviction time. Membership in extremeProtect/fullProtect forbids this by
-- construction — MUST stay 0 (nonzero = invisible-mesh class = ship fail).
-- Accumulated AND emitted under evictProfile2On (same gate as the [EVICTPROF2]
-- line that surfaces it — the frTexDrift idiom).
{-# NOINLINE epEvictInFrustumRef #-}
epEvictInFrustumRef :: IORef Int
epEvictInFrustumRef = unsafePerformIO (newIORef 0)
-- Always-on eviction-telemetry tick (logS40Evicts span, accumulated across the
-- up-to-3 fire sites per pass) — the [MESHEVICTSPIKE] evLog= column. Expect
-- baseline evLog ≈ t2 − evictSweep; lean → ~0.
{-# NOINLINE evEvictLogTkRef #-}
evEvictLogTkRef :: IORef Int64
evEvictLogTkRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- [PROTECT-MARGIN] — the protect-set margin instrument (2026-08-01)
--
-- _EVICTION_WAR_DESIGN_2026-08-01.md §7 ("the one measurement to take before any
-- code"). It decides between the two top increments of the ladder, which differ by
-- 2x in payoff:
--
--   * margin ~= 27 UNDER CAMERA CHURN  => visSet + distanceProtect + selfAttach +
--     hover buy ~0.4% extra protection for the ~3.7 ms/even unconditional protect
--     floor  => rung 3 (visSet -> engine touch clock) is the target.
--   * margin blows to thousands under churn => the component sets are genuinely
--     load-bearing, rung 3 is the white-bodies class, and rung 1 (fire-gating) is
--     the right increment.
--
-- The §2d reading that motivates it (fullProtect 6193 vs frustumProtect 6166 = 27
-- unique members, 0.4%) is a PARKED-CAMERA sample and MUST NOT be generalised
-- (yeuph 2026-07-26: "steady state = ceiling, not workload; real play is camera
-- churn"). This line is the churn-side null test.
--
-- FREE RIDER: the visSetMs QPC split. visUnionMs = the
-- 'Set.union curVis (Set.unions history)' force alone; visRestMs = the remainder of
-- the visSetMs span (setRenderFrame / flushTouches / selfAttach FFI / distance prep).
-- This sizes the ±0.65 ms assumption in the increment-1 pre-registration EXACTLY and
-- is the DIRECT falsifier of F1 ("visSetMs on non-firing frames does not drop by
-- >=1.0 ms"), measured before the code that F1 would kill.
--
-- Cost: two QPC reads per even frame + four Set.difference + one atlas-stat FFI on a
-- mod-60 cadence. No behaviour change (read-only; every value printed is already
-- computed or is a pure function of values already computed).
--
-- Report 'margin' as p50/p90/max, NOT mean — the risk is in the excursions (§7).

-- | [PROTECT-MARGIN] instrument armed. DEFAULT-ON, opt-out OPENGIRL_PROTECT_MARGIN=0.
{-# NOINLINE protectMarginOn #-}
protectMarginOn :: Bool
protectMarginOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PROTECT_MARGIN"
  pure $! mv /= Just "0"

-- | Line cap (OPENGIRL_PROTECT_MARGIN_CAP, default 2000 samples = 120 000 render
-- frames ~ 2 h at the 16 fps dense-club regime). Bounds a long soak's stdout; the
-- instrument self-silences with one final CAP line rather than growing unbounded.
{-# NOINLINE protectMarginCap #-}
protectMarginCap :: Int
protectMarginCap = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PROTECT_MARGIN_CAP"
  pure $! case mv >>= readMaybe of { Just n | n > 0 -> n; _ -> 2000 }

-- | Emitted-line counter for the cap. Render-thread-only CAF.
{-# NOINLINE protectMarginCountRef #-}
protectMarginCountRef :: IORef Int
protectMarginCountRef = unsafePerformIO (newIORef 0)

-- | Raw QPC ticks spent forcing the visSet union THIS even frame — the
-- 'visUnionMs' half of the visSetMs split. Written at whichever site forces the
-- union (pass-top today; under OPENGIRL_EVICT_FIREGATE it moves to the gated
-- protect-assembly force), read by the [PROTECT-MARGIN] line. Render-thread only.
{-# NOINLINE evVisUnionTkRef #-}
evVisUnionTkRef :: IORef Int64
evVisUnionTkRef = unsafePerformIO (newIORef 0)

-- | QPC read only when the margin instrument is armed; otherwise 0 (no syscall).
-- Mirrors the 'epNow' idiom so the opt-out path is byte-for-byte the old code.
{-# INLINE pmNow #-}
pmNow :: IO Int64
pmNow = if protectMarginOn then queryPerformanceCounter else pure 0

-- ---------------------------------------------------------------------------
-- INCREMENT-1 — FIRE-GATED PROTECT ASSEMBLY (2026-08-01)
--
-- _EVICTION_WAR_DESIGN_2026-08-01.md section 6: compute 'willEvict' BEFORE the
-- protect algebra; force 'visSet' and the 'fullProtect' union ONLY on frames where
-- an evictOldest will actually run (or a telemetry frame demands a size).
--
-- THE OBSERVATION IT MONETISES (section 2e). visSet / distProt / protAsm fire 100%
-- on EVERY even phase — they are the unconditional floor of the pass, ~3.7 ms/even,
-- 36% of it. Their only per-frame consumer is 'fullProtect' -> 'evictProtect' -> the
-- three evictOldest calls. That consumer runs on 14.2% of even frames in the 8-run
-- corpus and 51.6% at dense club (atlasV 90-100%). The floor pays every frame for a
-- consumer that mostly is not there.
--
-- WHY THE CORRECTNESS RISK IS STRUCTURALLY ZERO. This is EXACT LAZINESS — not
-- deferral, not approximation, not staleness. 'fullProtect' is already a lazy 'let'
-- over components that are all bound before it; all this change does is stop
-- DEMANDING it on frames where nothing consumes it. On a firing frame the set is
-- built from the same inputs, on the same frame, by the same expression: it is
-- BIT-IDENTICAL. The white-bodies class (an evicted visible mesh) cannot be reached,
-- because the protection SEMANTICS are untouched — contrast ladder rung 3, which
-- changes what is protected and needs a soak-gated set-identity oracle.
--
-- FAIL-SAFE BY CONSTRUCTION. 'willEvict' is a PREDICTOR, and a mispredict cannot
-- break anything: if it says "no" and a trigger fires anyway, 'evictProtect' is still
-- a lazy thunk at the evictOldest call site and is forced there, producing the same
-- set. The only consequence of a mispredict-low is that the cost is attributed to
-- 'other' instead of 'protAsm' (which falsifier F3 watches for). We therefore make
-- the predicate a deliberate SUPERSET of the true fire condition — see the
-- readyCacheSize note at the willEvict site.
--
-- PRE-REGISTERED (section 6; state the assumption so it can be falsified):
--   gate-able cost   = 1.95 +/- 0.65 ms/even   ASSUMPTION — [PROTECT-MARGIN]'s
--                                              visUnionMs measures it directly
--   skip rate corpus = 85.8%   -> saving 1.67 ms/even = 0.84 ms/frame (+1.4% fps)
--   skip rate club   = 48.4%   -> saving 0.94 ms/even = 0.47 ms/frame (+0.6% fps)
-- This is a SMALL win and the doc says so. It is taken because it is the largest
-- provably-safe untried move and the enabling refactor for rungs 2-3.
--
-- FALSIFIERS (matched A/B, same venue, avCount 60-70, >=20000 even frames per arm,
-- OPENGIRL_SCENE_PROFILE=1, arms interleaved ABBA):
--   F1 (primary)  visSetMs mean ON NON-FIRING EVEN FRAMES does not drop by >=1.0 ms
--                 => the union is not the cost => increment-1 is DEAD, revert, and
--                 re-target from the [PROTECT-MARGIN] visUnionMs/visRestMs split.
--   F2            evictPassMs mean does not drop by >=1.2 ms at the corpus mixture
--                 => kill.
--   F3 (anti-     otherMs + evictSweepMs mean rises by more than the visSet+protAsm
--       shuffle)  drop => the cost MOVED instead of disappearing (lazy-thunk
--                 migration) => kill.
--   F4 (noise     the drop must exceed the run-to-run spread of the 8-run corpus for
--       floor)    the same lane. Per b2d554c3 ("2 of 4 claimed wins do not survive"):
--                 compute the arm-to-arm spread FIRST and report the delta against
--                 it, never against zero.
--
-- SHIP-GATE ORACLES (must be exactly 0, except O3 which must be NON-zero):
--   O1  set identity   — protIdentDrift on [EVICTPROF2]. Under evictProfile2On, on
--                        every built pass rebuild the protect union FROM SCRATCH out
--                        of its components and diff both ways. MUST be 0.
--   O2  touch-gate     — evictInFrustum (epEvictInFrustumRef), the pre-existing
--                        count of evicted meshes that were in frustumProtect.
--                        MUST stay 0.
--   O3  NEGCTL        — the db4b0cfd CLEAN-ZERO RULE: protectSkipN MUST be NON-ZERO
--       liveness       and protectBuildN non-zero. If protectSkipN == 0 the gate
--                      never engaged and O1's zero is MEANINGLESS. The skip counter
--                      must additionally demonstrate the flip: it goes to 0 under
--                      OPENGIRL_EVICT_FIREGATE=0 and non-zero with the gate on.
--
-- Ships DEFAULT-ON per the hard rule. Opt-out OPENGIRL_EVICT_FIREGATE=0 restores
-- unconditional assembly (the byte-identical A/B baseline arm).

-- | Fire-gated protect assembly armed. DEFAULT-ON, opt-out OPENGIRL_EVICT_FIREGATE=0.
{-# NOINLINE evictFireGateOn #-}
evictFireGateOn :: Bool
evictFireGateOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_FIREGATE"
  pure $! mv /= Just "0"

-- | O3 NEGCTL: even-frame passes on which the protect union was NOT built. MUST be
-- non-zero with the gate on (else O1's zero proves nothing) and 0 with it off.
{-# NOINLINE epProtectSkipRef #-}
epProtectSkipRef :: IORef Int
epProtectSkipRef = unsafePerformIO (newIORef 0)

-- | O3 NEGCTL companion: even-frame passes on which the union WAS built.
{-# NOINLINE epProtectBuildRef #-}
epProtectBuildRef :: IORef Int
epProtectBuildRef = unsafePerformIO (newIORef 0)

-- | Passes on which the fire predicate said "a trigger will run". The gap between
-- this and protectBuildN is the telemetry-frame forcing (mod-60/120/600).
{-# NOINLINE epWillEvictRef #-}
epWillEvictRef :: IORef Int
epWillEvictRef = unsafePerformIO (newIORef 0)

-- | O1 set-identity oracle: accumulated symmetric difference between the gated
-- 'fullProtect' and a from-scratch rebuild of the same union from its components.
-- MUST stay 0 — this is an algebraic identity, not an approximation, so any nonzero
-- is a coding bug in the lazy binding (not a tolerance to be tuned).
{-# NOINLINE epProtectIdentityRef #-}
epProtectIdentityRef :: IORef Int
epProtectIdentityRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- E1 — FIRE-GATING THE FRUSTUM-GRACE PROTECT SET (2026-08-11)
--
-- _E1_DESIGN_PREREG_2026-08-11.md. Increment-1 (above) fire-gated 'visSet' and
-- 'fullProtect'. It did NOT gate 'gracedMeshProtect' — because on 2026-08-01 that
-- cost was invisible, sitting inside @otherMs@, the 5.44 ms bucket whose name meant
-- "everything left over". V1 named it on 08-10 as @tier12dr@, and it is the LARGEST
-- component of the whole pass.
--
-- MEASURED (V1 per-frame CSV, orbit leg _leg_v1_B_census, n=3017 firing frames):
--
--   tier12dr        = 4.938 ms  — 40.7 % of evictPass (12.122), bigger than lodPres
--   present on      = 98.6 % of firing frames
--   evictSweepMs    = 0.059 ms  — the ACTUAL evictOldest sweeps, all three sites
--   sweeps nonzero  = 3.2 % of firing frames
--   settled control = 0.020 ms  (warmStamps 162 vs 7908-13710 — the cost tracks its input)
--
-- __The set is built on 98.6 % of firing frames and consumed on 3.2 % of them.__
--
-- SAME MECHANISM, SAME ARGUMENT as increment-1: this is EXACT LAZINESS — same
-- expression, same inputs, same frame, same thread — not deferral, not approximation,
-- not staleness. On a build pass the set is bit-identical; on a skip pass nothing
-- consumes it. 'willEvict' is reused verbatim and its three disjuncts are
-- character-identical to the three @when@ guards at the evictOldest call sites, so it
-- is a strict SUPERSET of the fire condition and a mispredict-low is structurally
-- impossible. Even if it were possible, 'evictProtect' is still a lazy thunk at every
-- call site and would be forced there, yielding the identical set.
--
-- WHAT STAYS EAGER, AND WHY IT MATTERS. The pressure valve
-- (@combinedPressure > frustGraceHiWater@ ⇒ grace dropped, "never OOM to stay smooth")
-- and its 'frustGracePressureOvRef' counter are O(1) and stay on EVERY pass, in phase
-- with the same-frame pressure signal they exist to answer. Only the O(n log m)
-- traversal is deferred. This is the hazard the off-thread design could not close
-- (it would put the valve one dispatch behind the signal) and this one does.
--
-- TELEMETRY IS PRESERVED EXACTLY. @[FRUSTGRACE]@ reads 'frustGraceProtectedRef' at
-- pass top, i.e. the value written by the pass TWO frames earlier. The gate therefore
-- also forces on @(frameCount + 2) `mod` 120 == 0@ — the precise minimal condition —
-- so @protected=@ keeps its bit-identical 2-frame staleness for 1 build per 120
-- frames (0.041 ms/frame amortised). Deliberately NOT 'telemetryDue' (mod-60), which
-- would cost twice as much for a staler number.
--
-- Ships DEFAULT-ON per the hard rule. Opt-out OPENGIRL_EVICT_GRACEGATE=0 restores
-- unconditional strict assembly (the byte-identical A/B baseline arm).

-- | E1 grace-set fire gate armed. DEFAULT-ON, opt-out OPENGIRL_EVICT_GRACEGATE=0.
{-# NOINLINE evictGraceGateOn #-}
evictGraceGateOn :: Bool
evictGraceGateOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_GRACEGATE"
  pure $! mv /= Just "0"

-- | E1 P5 NEGCTL: perturb the set-identity oracle's cutoff by half a grace window so
-- the oracle rebuilds a DIFFERENT set. 'graceIdentDrift' MUST go non-zero under this
-- flag — an oracle that reads 0 must be proven live, not proven quiet (arc1e §2.4).
-- Diagnostic only; never ship on. Affects the ORACLE's rebuild, never the set the
-- eviction tiers receive, so a NEGCTL leg is behaviourally identical to production.
{-# NOINLINE evictGraceNegCtlOn #-}
evictGraceNegCtlOn :: Bool
evictGraceNegCtlOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_GRACE_NEGCTL"
  pure $! mv == Just "1"

-- | E1 P1/P2 NEGCTL: even-frame passes on which the grace traversal was DEFERRED.
-- MUST be non-zero with the gate on (else 'evGraceIdentRef's zero proves nothing) and
-- MUST be exactly 0 under OPENGIRL_EVICT_GRACEGATE=0. Surfaced on the always-on
-- [FRUSTGRACE] line, not behind the profile flag — it is a primary bar.
{-# NOINLINE evGraceSkipRef #-}
evGraceSkipRef :: IORef Int
evGraceSkipRef = unsafePerformIO (newIORef 0)

-- | E1 companion: even-frame passes on which the grace traversal WAS materialised.
-- Must be non-zero in both arms (the gate must not starve the eviction tiers).
{-# NOINLINE evGraceBuildRef #-}
evGraceBuildRef :: IORef Int
evGraceBuildRef = unsafePerformIO (newIORef 0)

-- | E1 P4 set-identity oracle: Σ symmetric difference between the grace set the
-- eviction tiers actually received and a from-scratch rebuild performed AFTER all
-- three evictOldest sites from a RE-READ of 'frustGraceStampRef'. The re-read is the
-- load-bearing part — it is what tests the staleness hazard (could the stamp map have
-- moved under the deferred thunk mid-pass?) rather than restating an identity.
-- MUST be 0. Accumulated under evictProfile2On, emitted on [EVICTPROF2].
{-# NOINLINE evGraceIdentRef #-}
evGraceIdentRef :: IORef Int
evGraceIdentRef = unsafePerformIO (newIORef 0)

-- | E1 P4 non-vacuity companion: Σ size of the oracle's rebuilt set. A
-- 'graceIdentDrift' of 0 against an oracle that only ever built empty sets proves
-- nothing; this must be non-zero for P4 to count.
{-# NOINLINE evGraceOracleNRef #-}
evGraceOracleNRef :: IORef Int
evGraceOracleNRef = unsafePerformIO (newIORef 0)

-- ══════════ E1S — EVICTGATE (2026-08-13, DEFAULT-ON, opt-out OPENGIRL_EVICTGATE=0) ═════════
--
-- The GRACEGATE successor. E1-as-a-MOVE stays CLOSED (the marshal IS the traversal; the
-- FRUST_GRACE valve needs a same-frame answer) and the −3.57 core-ms E1 headline is already
-- SPENT — GRACEGATE cashed it as MASTER #9. What is left in this pass at steady state is
-- lodPres (53 %, eyes-class, NOT this rung — see I-LODCHURN below) and two recurring
-- traversals that are pure re-derivation:
--
--   T-1  the residency touch destroyed an existing Set into a list and re-inserted it one
--        element at a time into another Set — one modifyIORef' + one full tree descent per
--        element over 16-byte boxed keys. 'touchMeshSet' is the primitive that already
--        exists for exactly this, and its VALUE-IDENTITY to @forM_ (Set.toList s) touchMesh@
--        is argued at its own definition (MeshCache.hs:1508-1523): Ord LLUUID is a total
--        16-byte lexicographic compare (UUID.hs:71-76), so Set.insert's replace-on-equal and
--        Set.union's left-bias are indistinguishable. K-A's argument, second-largest
--        instance of the same pessimal shape in the frame.
--
--   T-2  the distance-protect grow-then-swap superset was FORCED on every even frame for a
--        consumer ('fullProtect' -> 'evictProtect' -> the three evictOldest sites) that this
--        module's own note records as running on 14.2 % of even frames. Under the gate the
--        final union becomes lazy and is forced at the site that consumes it — increment-1's
--        and GRACEGATE's exact-laziness argument, third application. ALL shard STATE stays
--        eager (cursor / accum / published / lastN): the cursor advance is the shard's
--        correctness, not its cost. The forceFull path (cold bootstrap / TP region-clear)
--        keeps its eager force — a TP must publish a complete set promptly.
--
-- Mispredict is structurally harmless for BOTH: the consumers are still thunks at their call
-- sites, so a force there yields the identical set and merely re-attributes the cost between
-- brackets (H2, E1 §3.2). ⛔ 'mcTouchedRef' is an AGE-BATCHING set, not the protect shield —
-- its only reader is 'flushTouches' (verified: sole caller repo-wide) — so T-1 needs no
-- protect-set equivalence proof. That is G2's finding, and this rung depends on it being right.
--
-- Ships DEFAULT-ON per the hard rule. =0 restores both legacy forms byte-identically.
{-# NOINLINE evictGateOn #-}
evictGateOn :: Bool
evictGateOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICTGATE"
  pure $! mv /= Just "0"

-- | E1S NEGCTL: before each union, drop the lexicographically-last element
-- ('Set.deleteMax') from BOTH the distance set and the touched set — the minimal detectable
-- defect and the real failure class (one mesh unprotected / one mesh aging while on screen).
-- 'dpIdentDrift' AND 'touchIdentDrift' MUST both go non-zero. Armed-and-silent = FAILED,
-- not clean. Diagnostic only; never ship on.
{-# NOINLINE evictGateNegCtlOn #-}
evictGateNegCtlOn :: Bool
evictGateNegCtlOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICTGATE_NEGCTL"
  pure $! mv == Just "1"

-- | E1S P2/P3: even-frame passes where the distance union was NOT / WAS forced.
-- dpSkip MUST be > 0 with the gate on and EXACTLY 0 under OPENGIRL_EVICTGATE=0.
-- dpBuild MUST be > 0 in BOTH arms (the gate must never become a permanent skip).
--
-- ★ THE INSTRUMENT-POWER PROBLEM, and its answer. At steady state the whole point of this
-- rung is that these read as skips, so a zero must be shown to be a MEASUREMENT and not a
-- silence. The positive control is a FORCED-CHURN leg: 'OPENGIRL_EVICT_FIREGATE=0' makes
-- 'wantProtect' true on every pass, so with this gate still ON, dpSkip MUST fall to exactly
-- 0 and dpBuild MUST equal the pass count. That leg is what distinguishes "nothing happened"
-- from "nothing was measured", and it also proves the deferred value is still built and
-- still correct when a consumer actually asks for it.
{-# NOINLINE evDpSkipRef #-}
evDpSkipRef :: IORef Int
evDpSkipRef = unsafePerformIO (newIORef 0)

{-# NOINLINE evDpBuildRef #-}
evDpBuildRef :: IORef Int
evDpBuildRef = unsafePerformIO (newIORef 0)

-- | E1S P1 baseline: Σ per-element touch inserts the LEGACY form performed. Exactly 0 on the
-- gated arm (union form); the OFF arm on the SAME BINARY is its own positive control.
{-# NOINLINE evTouchInsertsRef #-}
evTouchInsertsRef :: IORef Int
evTouchInsertsRef = unsafePerformIO (newIORef 0)

-- | E1S non-vacuity companion: Σ elements handed to the touch write, BOTH arms. A zero
-- 'touchInserts' against a touch that never had anything to write proves nothing.
{-# NOINLINE evTouchNRef #-}
evTouchNRef :: IORef Int
evTouchNRef = unsafePerformIO (newIORef 0)

-- | E1S O1a/O1b value-identity oracles (cadence 367 — prime, and NOT in the occupied phase
-- set 30/64/97/113/120/211/240/601, so no sampler measures this oracle).
--   O1a: rebuild the EAGER distance union into a throwaway and diff it against the value the
--        gated path actually hands to 'fullProtect'.
--   O1b: snapshot 'peekTouchedSet' before and after the touch write (the NON-DRAINING read
--        that exists for exactly this, MeshCache.hs:1531-1536), build the legacy
--        @foldl' (flip Set.insert)@ result independently, and diff.
-- Both are value-identity between two DIFFERENT derivations of the same set; neither side is
-- computed by the other, and O1b in particular cannot be satisfied by a no-op because the
-- legacy fold is executed independently. The oracle never writes or drains 'mcTouchedRef'.
{-# NOINLINE evDpIdentRef #-}
evDpIdentRef :: IORef Int
evDpIdentRef = unsafePerformIO (newIORef 0)

{-# NOINLINE evDpCmpRef #-}
evDpCmpRef :: IORef Int
evDpCmpRef = unsafePerformIO (newIORef 0)

{-# NOINLINE evTouchIdentRef #-}
evTouchIdentRef :: IORef Int
evTouchIdentRef = unsafePerformIO (newIORef 0)

{-# NOINLINE evTouchCmpRef #-}
evTouchCmpRef :: IORef Int
evTouchCmpRef = unsafePerformIO (newIORef 0)

-- | E1S O1a scratch: on the oracle cadence the distance union is ALSO built EAGERLY at the
-- shard site, from the same 'published'/'accum'' VALUES, and stashed here. At the force site
-- it is diffed against the (deferred) value 'fullProtect' actually consumed.
--   ★ The load-bearing part is the TIME GAP: the eager copy is built before the four IORef
--   writes advance the shard, the lazy one is forced after. If the deferred thunk had closed
--   over the REFS rather than their values, the two would differ — which is exactly the
--   staleness hazard, and exactly what GRACEGATE's re-read oracle was built to test.
--   Cleared to Nothing when not armed so a stale copy can never be diffed.
{-# NOINLINE evDpOracleEagerRef #-}
evDpOracleEagerRef :: IORef (Maybe (Set.Set LLUUID))
evDpOracleEagerRef = unsafePerformIO (newIORef Nothing)

-- | E1S oracle firing counters. The oracle cadences key on THESE, not on frameCount --
-- see the in-line note at the touch site. A frameCount-keyed prime cadence inside a
-- mod-2-gated pass that is itself inside a mod-8/rebuild-driven predicate is reachable
-- only when three schedules coincide, and the smoke leg proved it by reading a clean
-- touchCmp=0 that meant "never measured".
{-# NOINLINE evTouchFireNRef #-}
evTouchFireNRef :: IORef Int
evTouchFireNRef = unsafePerformIO (newIORef 0)

{-# NOINLINE evDpFireNRef #-}
evDpFireNRef :: IORef Int
evDpFireNRef = unsafePerformIO (newIORef 0)

-- ══════════ I-LODCHURN (2026-08-13) — BEHAVIOUR-FREE. It changes NOTHING. ══════════
-- 'lodPres' is 53 % of the settled eviction pass and is the real remaining mass, but it
-- creates GPU buffers, splices mesh slots and decides what the owner SEES — and there is
-- already a built-and-deliberately-HELD elision in that block ('lodReconEpsEnabled',
-- default-OFF opt-IN, held because it is "NOT output-neutral at a moving crowd →
-- bounded-deferral, eyes-class"). Flipping someone else's held eyes-class flag is not this
-- rung's business. So this rung MEASURES the opportunity instead of taking it.
--
-- On every periodic reconcile fire, record whether the reconcile's inputs are UNCHANGED
-- since the previous fire: struct-generation, camera position (BIT-identical, not an
-- epsilon — this is the output-neutral question, not L1's bounded-deferral one), and a cheap
-- proxy for the in-frustum set.
--
-- ⛔ HONEST LIMIT, stated in-source so the successor cannot inherit an overclaim: the
-- in-frustum proxy is (size, findMin, findMax) — O(log n), NOT a full signature. A
-- membership swap that preserves all three is missed, so 'sameAll' is an UPPER BOUND on the
-- elidable fraction. That is still decision-useful in one direction: a LOW reading CLOSES
-- the lane cheaply and definitively. A high reading licenses building a real signature, not
-- shipping an elision.
--
-- The instrument's own power is proven by the ORBIT leg, where sameCam must read ~0. A
-- counter that reads high at settled AND high at orbit is broken, not informative.
{-# NOINLINE lodChurnLastRef #-}
lodChurnLastRef :: IORef (Maybe (Word64, Float, Float, Float, Int, Maybe (LLUUID, LLUUID)))
lodChurnLastRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE lodChurnFiresRef #-}
lodChurnFiresRef :: IORef Int
lodChurnFiresRef = unsafePerformIO (newIORef 0)

{-# NOINLINE lodChurnSameAllRef #-}
lodChurnSameAllRef :: IORef Int
lodChurnSameAllRef = unsafePerformIO (newIORef 0)

{-# NOINLINE lodChurnSameGenRef #-}
lodChurnSameGenRef :: IORef Int
lodChurnSameGenRef = unsafePerformIO (newIORef 0)

{-# NOINLINE lodChurnSameCamRef #-}
lodChurnSameCamRef :: IORef Int
lodChurnSameCamRef = unsafePerformIO (newIORef 0)

{-# NOINLINE lodChurnSameFpRef #-}
lodChurnSameFpRef :: IORef Int
lodChurnSameFpRef = unsafePerformIO (newIORef 0)

-- | Read + zero the always-on per-frame eviction sub-timers (raw QPC tick deltas).
-- Called once per frame by the CSV builder in @main@; the write-back of 0 is what
-- makes non-eviction (odd) frames report 0. Order (Wave-A first, unchanged, then
-- Wave-B appended): distProt, evictPass, lodRecon, closeSelf, visSet, frustFfi,
-- touch, protAsm, lodPres, evictSweep, other. The Wave-B contiguous tiling
-- (visSet+distProt+frustFfi+touch+protAsm+lodPres+other) sums to evictPass; closeSelf
-- +lodRecon are sub-slices of lodPres and evictSweep is a sub-slice of other.
takeEvictionTimers
  :: IO ( Int64, Int64, Int64, Int64
        , Int64, Int64, Int64, Int64, Int64, Int64, Int64 )
takeEvictionTimers = do
  dp <- readIORef evDistProtTkRef;   writeIORef evDistProtTkRef 0
  ep <- readIORef evEvictPassTkRef;  writeIORef evEvictPassTkRef 0
  lr <- readIORef evLodReconTkRef;   writeIORef evLodReconTkRef 0
  cs <- readIORef evCloseSelfTkRef;  writeIORef evCloseSelfTkRef 0
  vs <- readIORef evVisSetTkRef;     writeIORef evVisSetTkRef 0
  ff <- readIORef evFrustFfiTkRef;   writeIORef evFrustFfiTkRef 0
  th <- readIORef evTouchTkRef;      writeIORef evTouchTkRef 0
  pa <- readIORef evProtAsmTkRef;    writeIORef evProtAsmTkRef 0
  lp <- readIORef evLodPresTkRef;    writeIORef evLodPresTkRef 0
  sw <- readIORef evEvictSweepTkRef; writeIORef evEvictSweepTkRef 0
  ot <- readIORef evOtherTkRef;      writeIORef evOtherTkRef 0
  pure (dp, ep, lr, cs, vs, ff, th, pa, lp, sw, ot)
{-# INLINE takeEvictionTimers #-}

-- | V1-d: read-and-zero the six @otherMs@ call-order stretches (board 2026-08-10
-- 4.1 row V1-d). Separate from 'takeEvictionTimers' rather than widening its
-- 11-tuple to 17 — the same reason the engine adds new C exports instead of
-- widening old signatures: a caller that misses the change should fail to
-- compile, not silently read a shifted field.
--
-- Order is CALL ORDER, which is also the order they tile in:
-- @(preRefit, refit, tel120, tier12dr, tel60pre, tail)@, spanning
-- @evReconEnd -> epTEnd@. Zeroed on read so an odd (non-firing) frame reports 0
-- instead of repeating the previous even frame's values.
takeEvictOtherSplit :: IO (Int64, Int64, Int64, Int64, Int64, Int64)
takeEvictOtherSplit = do
  a <- readIORef evOthPreRefitTkRef; writeIORef evOthPreRefitTkRef 0
  b <- readIORef evOthRefitTkRef;    writeIORef evOthRefitTkRef 0
  c <- readIORef evOthTel120TkRef;   writeIORef evOthTel120TkRef 0
  d <- readIORef evOthTier12TkRef;   writeIORef evOthTier12TkRef 0
  e <- readIORef evOthTel60TkRef;    writeIORef evOthTel60TkRef 0
  f <- readIORef evOthTailTkRef;     writeIORef evOthTailTkRef 0
  pure (a, b, c, d, e, f)
{-# INLINE takeEvictOtherSplit #-}

-- | EVICTSPLIT: read-and-zero the fourteen LEVEL-2 leaf spans plus the three
-- counters. A separate take (not a widened tuple) for the same reason
-- 'takeEvictOtherSplit' is separate — a stale caller must fail to compile.
--
-- Order is the leaf-id order of 'evSplitLeafName':
-- @(paStat, paPub, paFull, paDist, lpGate, lpSelf, lpSpine, lpBudget,
--   rfPrep, rfPass, t12Grace, t12T1, t12T2, t12Dr, examN, actN, worstTk, worstId)@
--
-- Every span is 0 under @OPENGIRL_EVICTSPLIT=0@ (no QPC read is issued at all),
-- and 0 on odd/non-firing frames because the read zeroes.
takeEvictSplit :: IO ( Int64, Int64, Int64, Int64, Int64, Int64, Int64
                     , Int64, Int64, Int64, Int64, Int64, Int64, Int64
                     , Int, Int, Int64, Int, Int64, Int, Int )
takeEvictSplit = do
  s1 <- readIORef evPaStatTkRef;   writeIORef evPaStatTkRef 0
  s2 <- readIORef evPaPubTkRef;    writeIORef evPaPubTkRef 0
  s3 <- readIORef evPaFullTkRef;   writeIORef evPaFullTkRef 0
  s4 <- readIORef evPaDistTkRef;   writeIORef evPaDistTkRef 0
  s5 <- readIORef evLpGateTkRef;   writeIORef evLpGateTkRef 0
  s6 <- readIORef evLpSelfTkRef;   writeIORef evLpSelfTkRef 0
  s7 <- readIORef evLpSpineTkRef;  writeIORef evLpSpineTkRef 0
  s8 <- readIORef evLpBudgetTkRef; writeIORef evLpBudgetTkRef 0
  s9 <- readIORef evRfPrepTkRef;   writeIORef evRfPrepTkRef 0
  sA <- readIORef evRfPassTkRef;   writeIORef evRfPassTkRef 0
  sB <- readIORef evT12GraceTkRef; writeIORef evT12GraceTkRef 0
  sC <- readIORef evT12T1TkRef;    writeIORef evT12T1TkRef 0
  sD <- readIORef evT12T2TkRef;    writeIORef evT12T2TkRef 0
  sE <- readIORef evT12DrTkRef;    writeIORef evT12DrTkRef 0
  ex <- readIORef evExamNRef;      writeIORef evExamNRef 0
  ac <- readIORef evActNRef;       writeIORef evActNRef 0
  (wTk, wId) <- readIORef evWorstTkRef; writeIORef evWorstTkRef (0, 0)
  -- visUnionMs: PRE-EXISTING measurement (the 9-way history union, [PROTECT-MARGIN]'s
  -- own split) that has never had a CSV column. Without it protAsm's tiling CANNOT
  -- close from the CSV -- the first leg read a 76 % median residual for exactly that
  -- reason, which is a missing column, not a missing measurement. Read-and-zeroed here
  -- like every other span; the pass-top write makes it per-pass already, so zeroing
  -- only stops an odd frame from repeating the previous even frame's value.
  vu <- readIORef evVisUnionTkRef; writeIORef evVisUnionTkRef 0
  -- The reconcile's own walk-vs-act pair, promoted from the witness line to columns:
  -- the do-nothing ratio for the single largest interior row is the number the
  -- successor design's fork #1 is decided on, and it must be queryable per-frame.
  (lcE, _, _, lcD) <- readIORef evLodCntRef
  pure ( s1, s2, s3, s4, s5, s6, s7, s8, s9, sA, sB, sC, sD, sE
       , ex, ac, wTk, wId, vu, lcE, lcD )
{-# INLINE takeEvictSplit #-}

-- | Convert a QPC tick delta to milliseconds.
{-# INLINE epTicksToMs #-}
epTicksToMs :: Int64 -> Int64 -> Double
epTicksToMs t0 t1 = fromIntegral (t1 - t0) * 1000.0 / fromIntegral evictProfFreq

-- | Read the QPC counter only when profiling is armed; otherwise 0 (no syscall).
{-# INLINE epNow #-}
epNow :: IO Int64
epNow = if evictProfile2On then queryPerformanceCounter else pure 0

-- ---------------------------------------------------------------------------
-- [REENTRY-ATTRIB] — frustum re-entry cost attribution (2026-07-10)
-- ---------------------------------------------------------------------------
-- Measurement-only, ZERO behavior change. When the auto-orbit swings a parked
-- crowd back INTO the view frustum the frame stutters once per revolution; the
-- suspected payers are GPU-residency re-promotion bursts (mesh LOD re-promote =
-- lodPres, frustum-membership storm = frustFfi, texture refit/sharpen = refit,
-- texture re-upload). This instrument names WHICH lane pays and how much.
--
-- Re-entry signal: the EXISTING engine-staged {entered} membership-delta set that
-- the frustum block already drains (engine_frustum_drain_entered). We do NOT add
-- a second walk — we read the IntSet.size of the set the drain already produced
-- (reentryEnteredNRef, written in both the B-flip + A2 delta branches). On a
-- burst (enteredN >= threshold) we open an N-pass window and accumulate the SAME
-- per-lane QPC spans the [MESHEVICTSPIKE] line reports (all captured
-- UNCONDITIONALLY, so this works with OPENGIRL_EVICT_PROFILE2 off). At window
-- close we print one line + push a bounded 64-window ring; every 600 frames we
-- emit p50/p95 per lane. Self-silencing at a parked camera (windows only open on
-- burst frames) => default-ON is cheap. NOTE: the eviction pass runs every EVEN
-- render frame (OpenGirl.hs frameCount `mod` 2 == 0), so a win8 spans ~16 render
-- frames of eviction-pass cadence.

-- | Default-ON opt-out master gate. OPENGIRL_REENTRY_ATTRIB=0 disables.
{-# NOINLINE reentryAttribOn #-}
reentryAttribOn :: Bool
reentryAttribOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REENTRY_ATTRIB"
  pure $! v /= Just "0"

-- | Rung 0b (2026-07-11 bottleneck report §3): default-ON opt-out gate for the
-- [EVICT-OTHER] breakdown that NAMES the ~8 ms "other" bucket (evReconEnd→epTEnd)
-- on a mod-600 cadence. OPENGIRL_EVICT_OTHER=0 disables. Cheap (reuses the always-on
-- QPC stamps the [MESHEVICTSPIKE] spike line already captures; one print / 600 frames).
{-# NOINLINE evictOtherOn #-}
evictOtherOn :: Bool
evictOtherOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_OTHER"
  pure $! v /= Just "0"

-- | Entered-count that opens a window (OPENGIRL_REENTRY_ENTER_THRESH, default 5).
{-# NOINLINE reentryEnterThresh #-}
reentryEnterThresh :: Int
reentryEnterThresh = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REENTRY_ENTER_THRESH"
  pure $! case v >>= readMaybe of { Just n | n >= 1 -> n; _ -> 5 }

-- | Window length in eviction-pass frames (OPENGIRL_REENTRY_WIN, default 8).
{-# NOINLINE reentryWinFrames #-}
reentryWinFrames :: Int
reentryWinFrames = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REENTRY_WIN"
  pure $! case v >>= readMaybe of { Just n | n >= 1 -> n; _ -> 8 }

-- | Bounded ring depth for the mod-600 p50/p95 summary.
reentryRingCap :: Int
reentryRingCap = 64

-- | Count of objects that transitioned out-of-frustum -> in-frustum on the LAST
-- membership walk this frame (0 on freeze / no-walk frames). Written from the
-- frustum-delta drain branch (IntSet.size of the engine-staged {entered} set),
-- read at pass end; reset per frame at pass start.
{-# NOINLINE reentryEnteredNRef #-}
reentryEnteredNRef :: IORef Int
reentryEnteredNRef = unsafePerformIO (newIORef 0)

-- | Active-window accumulator. One tiny strict record; a single read+write per
-- pass, no per-frame allocation churn (only mutated while a window is open).
data ReentryWin = ReentryWin
  { rwActive     :: !Bool
  , rwFramesLeft :: !Int
  , rwEnteredN   :: !Int      -- enteredN on the opening frame
  , rwLodPres    :: !Double   -- summed ms over the window
  , rwFrustFfi   :: !Double
  , rwRefit      :: !Double
  , rwTouch      :: !Double
  , rwTotal      :: !Double
  , rwTexUpQ     :: !Double    -- summed in-frustum tex-upload-queue calls over window
  }

emptyReentryWin :: ReentryWin
emptyReentryWin = ReentryWin False 0 0 0 0 0 0 0 0

{-# NOINLINE reentryWinRef #-}
reentryWinRef :: IORef ReentryWin
reentryWinRef = unsafePerformIO (newIORef emptyReentryWin)

-- | One closed-window record for the summary ring.
data ReentryRec = ReentryRec
  { rrEnteredN :: !Int
  , rrLodPres  :: !Double
  , rrFrustFfi :: !Double
  , rrRefit    :: !Double
  , rrTouch    :: !Double
  , rrOther    :: !Double
  , rrTotal    :: !Double
  , rrTexUpQ   :: !Double
  }

{-# NOINLINE reentryRingRef #-}
reentryRingRef :: IORef [ReentryRec]
reentryRingRef = unsafePerformIO (newIORef [])

-- | Nearest-rank percentile (p in [0,1]) over a materialised list. Empty -> 0.
-- Internal, summary path only (mod-600) — never on the per-frame hot path.
reentryPctl :: Double -> [Double] -> Double
reentryPctl p xs
  | null xs   = 0
  | otherwise = sorted !! idx
  where
    sorted = sort xs
    n      = length sorted
    idx    = max 0 (min (n - 1) (round (p * fromIntegral (n - 1))))

-- ---------------------------------------------------------------------------
-- FRUSTUM RE-ENTRY GRACE + STAGED RE-PROMOTION (2026-07-10)
-- ---------------------------------------------------------------------------
-- Owner intent (yeuph 2026-07-10): a crowd orbited back INTO the frustum
-- stutters once per revolution because out-of-frustum meshes/textures age →
-- the eviction/LOD/refit-demote policy drops their tier/sharpness under VRAM
-- pressure → re-entry pays a promote+refit BURST ([REENTRY-ATTRIB] verdict:
-- lodPres p50/p95 16.5/66ms + refit 52/59ms dominate). Fix = "keep them warm
-- without hoarding": (1) EVICTION HYSTERESIS — a grace window that protects a
-- mesh/texture that was in-frustum within the last 'frustGraceFrames' render
-- frames, so it is NOT eviction/demotion-eligible while warm; (2) STAGED
-- RE-PROMOTION — bound the per-reconcile re-entered-mesh LOD promotions to a
-- per-frame budget so the burst amortises. BOTH are PRESSURE-AWARE: above the
-- 'frustGraceHiWater' vramRatio the grace is dropped (pressure wins; never OOM
-- to stay smooth) — the safety valve, counted in [FRUSTGRACE].
--
-- Hysteresis is STRICTLY less-eager: it only ADDS to protect / exempt sets, it
-- never makes anything demotion-eligible that wasn't already. The re-entered
-- LID {entered,left} delta is the SAME engine-staged membership set the
-- [REENTRY-ATTRIB] tap reads (frustumLidsSetRef drain), so no extra walk.

-- | Master gate. ⛔ RE-HELD DEFAULT-OFF (2026-07-11 ~03:45Z): the grace failed its
-- gA/gB A/B (adverse refit p95, crowd-confounded but unrefuted) and rode the a9211f92
-- push by accident. At DD128-dense the venue runs ~90% vertex-atlas-full at BASELINE;
-- the grace's demotion protection feeds the [Atlas] FULL storm class that correlates
-- with the 0.1%-lows regression (historic 4.5 -> tonight 0.8). Re-land bar: matched-
-- crowd A/B with refit p95 non-regression + atlas headroom — shared bar with the
-- SKDIRTY gate + warm-halo (the retention levers land together, post task #23 + atlas
-- ceiling). OPENGIRL_FRUST_GRACE=1 re-arms for that A/B.
--
-- SUPERSEDED 2026-08-10 (ship-retention branch) -- the hold above is DISCHARGED and
-- the gate now ships DEFAULT-ON as an opt-OUT (OPENGIRL_FRUST_GRACE=0 disables).
-- The recorded reason for the hold was atlas headroom, and that reason was tested
-- directly on 2026-08-09: with the atlas at 2048MB the grace takes promoteDone from
-- ~50,000 per 600s orbit leg to 0 and 1 (n=2), evictions -99.7%, ring cycles -91%.
-- The ABLATION also ran: the grace WITHOUT the atlas bump (arm D) made atlas
-- exhaustion 5-9x WORSE than doing nothing (atlasFullCt 702 vs a control 76-142)
-- with the 0.92 pressure valve firing 1345 times. So the hold was correct, and it
-- was correct for exactly the stated reason.
--
-- !! NOT FINAL: this default flips as ONE UNIT with VERTEX_ATLAS_SIZE /
-- INDEX_ATLAS_SIZE (resource_manager.h) and DEMOTE_PICK_PROMOTE_GRACE_DEFAULT
-- (mesh_cache.cpp). Never ship this ON with the stock 1536MB atlas -- that is
-- literally arm D. The 20s configuration failed its soak (atlas drifts toward the
-- self-disarm valve; the -15.2% frame win decays to -8.3% by 13k frames), so the
-- whole package is staged behind the E1 (10s grace) verdict.
{-# NOINLINE frustGraceEnabled #-}
frustGraceEnabled :: Bool
frustGraceEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUST_GRACE"
  pure $! not (v == Just "0" || v == Just "false")

-- | Grace window length in SECONDS of recently-in-frustum warmth
-- (OPENGIRL_FRUST_GRACE_S, default = frustGraceDefaultSeconds — ~two-thirds of a 30s/rev auto-orbit, so
-- a mesh that swung out the back is still warm when it swings back around the
-- front). Converted to render-frames via 'frustGraceNominalFps'. Clamp >= 0.
--
-- THE DURATION LIVES IN EXACTLY ONE PLACE: 'frustGraceDefaultSeconds' below.
-- Nothing else in the tree may hardcode it.
{-# NOINLINE frustGraceSeconds #-}
frustGraceSeconds :: Double
frustGraceSeconds = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_GRACE_S"
  pure $! case mv >>= readMaybe of { Just v | v >= 0.0 -> v; _ -> frustGraceDefaultSeconds }

-- | THE ONE PLACE THE SHIPPED GRACE DURATION IS WRITTEN.
--
-- E1 VERDICT LANDED 2026-08-10 === FINAL VALUE: 20.0 ===
--
-- 20.0 is the value every 2026-08-09 arm-C leg ran, and it produced the headline
-- (promoteDone 0, ring -91%, totalMs -15.2%). The soak appeared to overturn that
-- headline; E1 REFUTED THE REFUTATION, and the -15% STANDS, replicated x3.
--
--   * THE "DECAY CURVE" WAS A CAPTURE-EOF CONFOUND. The soaks silently ended at
--     frame 16,771 -- the end of the capture -- and everything after that sampled
--     a degenerate tail, not a steady state. MATCHED-WINDOW CONTROLS RISE
--     IDENTICALLY, so the quintile ramp (-24.1 / -13.0 / +1.2 / +5.3 / -0.9)
--     measured the bench running out of capture, not retention decaying.
--     DO NOT re-derive "steady state is parity" from those quintiles.
--   * THE CLIFF DID NOT HAPPEN EITHER. Resident set tops out ~1790MB, BELOW the
--     ~1877MB 0.92 self-disarm valve, pressureOverrides 0, atlasFullCt 0 across
--     13k frames. Unchanged by the above -- that reading was never EOF-sensitive.
--   * E1 (10.0s) REFUTED IN BOTH DIRECTIONS: a shorter window neither preserved
--     the win nor exposed a cliff, so there is no cheaper sizing to prefer and no
--     safety argument for shrinking. 20.0 ships.
--
-- The MECHANISM holds (churn stays crushed, ~50k promotes -> ~350), the SAFETY holds,
-- and with the EOF confound removed the SIZING holds too. What the package buys:
-- churn off, ~60% more resident geometry at identical readiness, for 597MB at a
-- 79.7% ceiling, no cliff, no TDR -- plus the -15% frame win it was credited with
-- before the soak artifact. It is still gated on the owner's own bar --
-- "the building should just be there" -- because the visual is the point.
--
-- ⚠ ONE RULE THIS VERDICT PARTLY UNDERMINES, flagged rather than silently kept.
-- "SAME-LENGTH REPLICATION SAMPLES THE SAME TRANSIENT" was banked FLEET-WIDE off the
-- decay curve that has now been re-explained as capture EOF. Its worked example is
-- therefore GONE. The underlying caution is still sound on its own terms -- a clean
-- n=2 at one leg length replicates whatever systematic artifact that length carries,
-- and EOF is itself an instance of exactly that -- so the rule survives, but it needs
-- a NEW citation and its old one must not be quoted as evidence. Anyone re-deriving
-- "retention decays" from that rule's provenance is re-deriving the confound.
frustGraceDefaultSeconds :: Double
frustGraceDefaultSeconds = 20.0

-- | Nominal render-fps used to convert 'frustGraceSeconds' to a render-frame
-- count. Fixed 30 (the project's "30fps rung" reference); at the low real fps
-- of a dense crowd the wall-time grace is LONGER than nominal, which is safe —
-- the 'frustGraceHiWater' pressure valve, not wall-time, bounds the resident set.
frustGraceNominalFps :: Double
frustGraceNominalFps = 30.0

-- | Grace window in render frames (derived; >= 1). Compared against the stored
-- last-in-frustum render-frame stamp: @frameCount - stamp < frustGraceFrames@.
{-# NOINLINE frustGraceFrames #-}
frustGraceFrames :: Int
frustGraceFrames = max 1 (round (frustGraceSeconds * frustGraceNominalFps))

-- | PRESSURE OVERRIDE high-water (OPENGIRL_FRUST_GRACE_HIWATER, default 0.92):
-- when vramRatio exceeds this the grace is IGNORED — recently-warm meshes and
-- textures become eviction/demotion-eligible again so the resident set never
-- climbs past the mark. Sits ABOVE the atlas high-water (0.85) and refit fire
-- (0.80) — so [0.80,0.92] is the smoothing band where warmth is held — and
-- BELOW severeWater (0.95). Clamp to (0,1]. (OPENGIRL_FRUST_GRACE_HIWATER.)
{-# NOINLINE frustGraceHiWater #-}
frustGraceHiWater :: Double
frustGraceHiWater = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_FRUST_GRACE_HIWATER"
  pure $! case mv >>= readMaybe of { Just v | v > 0.0 && v <= 1.0 -> v; _ -> 0.92 }

-- | DEVICE-VRAM HEADROOM eviction guard (owner ruling, 2026-09-07, voice):
-- "there's no reason to evict when we're below the VRAM budget — keep everything
-- resident until we hit a real VRAM limit, then the tiered-access levers apply."
--
-- THE BUG: the mesh-eviction fire tiers key on the pre-allocated mesh ATLAS ratios
-- (vRatio = vertex-atlas used/cap ~2048MB, iRatio = index-atlas used/cap ~341MB),
-- NOT device VRAM. On the TestVenue 52-avatar bench the small index atlas transiently
-- crosses the 85% high-water (or Tier-B's periodic 60-frame cap fires) while device
-- VRAM sits at ~2GB against a ~5400MB real budget (~3-4GB of headroom). That evicts
-- off-frustum, recently-resident avatars during fast camera movement; they re-cloud
-- on re-entry — both a load regression (re-clouding) and a perf cost (evict/reload
-- churn). The device-VRAM budget wiring itself is CORRECT (engineDefaultGetVramBudget
-- → VK_EXT_memory_budget → ~5400MB); the eviction gate simply never consulted it.
--
-- THE GUARD: while device VRAM is below 'evictVramHeadroomFrac' of the REAL device
-- budget, suppress the two PREEMPTIVE tiers (Tier-1 85% atlas high-water + Tier-B
-- periodic count-cap). The GENUINE can't-fit signals still fire under headroom —
-- Tier-1's contiguityStarved disjunct, Tier-2 (atlas-full delta), and severePressure
-- (>=95% atlas) — because suppressing THOSE would overflow the fixed-size atlas. So
-- this is NOT an atlas / prefetch clamp raise (it grows nothing, loads nothing extra
-- — cf. [[project-vram-threshold-raise-is-not-fill]], which is about PREFETCH filling
-- VRAM); it only stops evicting ALREADY-RESIDENT assets while the card has real room.
-- Self-bounding: as residency climbs toward the real budget the guard flips off and
-- the tiers re-engage, so VRAM cannot grow unbounded. If device VRAM can't be
-- measured (vramRatio == 0, e.g. no VK_EXT_memory_budget) the guard is inert and
-- eviction behaves exactly as master. OPENGIRL_EVICT_VRAM_HEADROOM=0 opts out (A/B).
{-# NOINLINE evictVramHeadroomEnabled #-}
evictVramHeadroomEnabled :: Bool
evictVramHeadroomEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_VRAM_HEADROOM"
  pure $! not (v == Just "0" || v == Just "false")

-- | Device-VRAM fraction below which the preemptive tiers are held off (default
-- 0.80 of the REAL device budget; matches the texture governor's own 0.80 evict
-- high-water so mesh + texture residency share one headroom line). Clamp to (0,1].
{-# NOINLINE evictVramHeadroomFrac #-}
evictVramHeadroomFrac :: Double
evictVramHeadroomFrac = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_VRAM_HEADROOM_FRAC"
  pure $! case mv >>= readMaybe of { Just v | v > 0.0 && v <= 1.0 -> v; _ -> 0.80 }

-- | [PUMP-STOP] HEADROOM YIELD + ZERO-PICK COOLDOWN (lane-PUMP 2026-10-17, default ON).
-- The guard above assumes "the card has room, so nothing needs evicting". That stops being true
-- once the mesh pump has PAUSED on atlas pressure ('meshPumpStopWater', 0.93): the binding limit
-- is then the fixed-size atlas, not device VRAM, and a held-off Tier-1 85% / Tier-B is the only
-- thing that could reopen the pump. 4 GB AMD iGPU at TestVenue (memory/lanes/MESHPUMP_EVICT_DESK_2026-10-17.md
-- Mode H): vramP 62-67% held both tiers, atlas parked at 95-96%, the pump never reopened. The
-- comment above also promises a severe-pressure escape that the fire predicate never had; this is it,
-- at the pump's own threshold. Protect is still honoured: only unprotected residents can go.
-- Second half: a Tier-1 pick that returns nothing now arms the 30-frame cooldown like a real pick,
-- instead of re-firing (and rebuilding the protect set) on every even frame (Mode Z).
-- OPENGIRL_EVICT_HEADROOM_PAUSE_YIELD=0 restores both old behaviours. PIN_RENDER (eviction pass).
-- [ATLAS-SMALL] (lane-PUMP 2026-10-19, PKT prereg 9DCE340C sec 2): SMALL-SCOPED. Both halves act only on
-- the small-card atlas class (engine/atlas_va_policy.h isSmall, the engine's [ATLAS-SMALL] line), so every
-- other card keeps master's eviction decisions byte for byte. The zero-pick witness line still prints there.
{-# NOINLINE evictHeadroomPauseYieldOn #-}
evictHeadroomPauseYieldOn :: Bool
evictHeadroomPauseYieldOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_HEADROOM_PAUSE_YIELD"
  pure $! atlasSmallClass && not (v == Just "0" || v == Just "false")

-- | [ATLAS-SMALL] the small-card class = bit 0x40 of renderer_vram_scale's flags, set by the engine at atlas
-- init. Read once: a per-process constant (env + the derived atlas size). Forced only from the eviction
-- pass, which runs on hs-render after the engine and its atlases exist, so the init-time bit is in place.
{-# NOINLINE atlasSmallClass #-}
atlasSmallClass :: Bool
atlasSmallClass = unsafePerformIO $ allocaArray 5 $ \p -> do
  c_me_renderer_vram_scale p (p `advancePtr` 1) (p `advancePtr` 2) (p `advancePtr` 3) (p `advancePtr` 4)
  flags <- peekElemOff p 4
  pure $! testBit (flags :: Word32) 6

-- Same C symbol AvatarResidency and PerfTrace bind; a module may import it under its own name.
foreign import ccall unsafe "renderer_vram_scale"
  c_me_renderer_vram_scale
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

-- | (frame of the last [MeshLRU] zero-pick line, zero picks since it). PIN_RENDER: written only
-- by 'noteTier1ZeroPick' from the eviction pass on hs-render.
{-# NOINLINE tier1ZeroPickRef #-}
tier1ZeroPickRef :: IORef (Word64, Int)
tier1ZeroPickRef = unsafePerformIO (newIORef (0, 0))

-- | Tier 1 was due and picked nothing (every old-enough HOT mesh is protected or never touched).
-- That used to be silent. Arms the cooldown (unless opted out) and prints one line per >= 300
-- render frames carrying the count since the last line. The line prints in BOTH arms: it is the
-- witness that tells Mode Z (due, nothing evictable) from Mode H (guard holding). The size
-- arguments stay lazy, so they are forced only on the frames that print.
{-# NOINLINE noteTier1ZeroPick #-}
noteTier1ZeroPick :: IORef Word64 -> Word64 -> Int -> Int -> Double -> Double -> Bool -> Double -> Bool -> IO ()
noteTier1ZeroPick lastEvictRef frameW cacheSz protectN vR iR contig vramR paused = do
  when evictHeadroomPauseYieldOn $ writeIORef lastEvictRef frameW
  (lastLine, n0) <- readIORef tier1ZeroPickRef
  let !n = n0 + 1
  if frameW >= lastLine + 300 || frameW < lastLine
    then do
      writeIORef tier1ZeroPickRef (frameW, 0)
      putStrLn $ "[MeshLRU] Tier1-due zero-pick n=" ++ show n
              ++ " f=" ++ show frameW
              ++ " cache=" ++ show cacheSz
              ++ " protect=" ++ show protectN
              ++ " v=" ++ show (round (vR * 100) :: Int) ++ "%"
              ++ " i=" ++ show (round (iR * 100) :: Int) ++ "%"
              ++ " contigStarved=" ++ show contig
              ++ " vramP=" ++ show (round (vramR * 100) :: Int) ++ "%"
              ++ " pumpPaused=" ++ show paused
              ++ " cooldownArmed=" ++ show evictHeadroomPauseYieldOn
      hFlush stdout
    else writeIORef tier1ZeroPickRef (lastLine, n)

-- | STAGED RE-PROMOTION gate (OPENGIRL_REPROMOTE_BUDGET, ships DEFAULT-ON
-- opt-out). =0/false = feed the LOD reconcile the full in-frustum set every run
-- (legacy behavior byte-identical; no pending queue).
-- ⛔ RE-HELD DEFAULT-OFF with the grace (one system, one hold — see frustGraceEnabled):
-- repromoteDeferred hit 188k-242k cumulative in gA = possible LOD-lag on re-entry.
-- 2026-08-10 SCOPE NOTE -- DELIBERATELY LEFT OFF while the grace flips ON, which
-- breaks the "one system, one hold" pairing above ON PURPOSE. Staged re-promotion
-- was NOT in arm C's environment: every 2026-08-09 leg ran with this gate off, so
-- last night's evidence says nothing about it. Flipping it default-ON now would
-- ship a configuration nobody measured and would silently decouple the branch from
-- the numbers it is justified by. It needs its own A/B (its recorded risk is the
-- 188k-242k deferral above). Filed, not forgotten.
{-# NOINLINE repromoteBudgetEnabled #-}
repromoteBudgetEnabled :: Bool
repromoteBudgetEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REPROMOTE_BUDGET"
  pure $! v == Just "1" || v == Just "true"

-- | Per-reconcile-pass cap on how many NEWLY-RE-ENTERED meshes are admitted into
-- the LOD reconcile input (nearest-first); the rest keep their current resident
-- LOD (drawable — the reconcile only refines resident tiers, never gates whether
-- a mesh draws) and drain over subsequent passes. Mirrors the engine tier-drain
-- budget (8 demotes / 4 promotes per frame, mesh_cache.cpp:42-43).
-- OPENGIRL_REPROMOTE_PER_FRAME, default 6; clamp >= 1.
{-# NOINLINE repromotePerFrame #-}
repromotePerFrame :: Int
repromotePerFrame = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REPROMOTE_PER_FRAME"
  pure $! case mv >>= readMaybe of { Just n | n >= 1 -> n; _ -> 6 }

-- | Last-in-frustum render-frame stamp per scene localID (LID as IntMap key ->
-- frameCount). Written from the frustum-delta drain: a LID that LEFT the frustum
-- is stamped with the current frame (its last in-frustum moment); a LID that
-- (re-)ENTERED has its stamp dropped (it is in-frustum now → covered by
-- frustumProtect, and dropping bounds the map to "recently left, not yet back").
-- Pruned by time + objectsRaw-absence on the mod-120 cadence (self-heals TP /
-- scene-clear: vanished LIDs drop, stale re-used LIDs expire within the window
-- and only ever OVER-protect, which is safe). Render-thread-only CAF.
{-# NOINLINE frustGraceStampRef #-}
frustGraceStampRef :: IORef (IntMap Int)
frustGraceStampRef = unsafePerformIO (newIORef IntMap.empty)

-- | Re-entered LIDs awaiting staged LOD re-promotion (drained 'repromotePerFrame'
-- at a time, nearest-first, each reconcile pass). Populated on frustum ENTER;
-- entries that leave again or get admitted drop naturally (rebuilt as the still-
-- pending in-frustum remainder each pass). Render-thread-only CAF.

-- ═══════════════════════════════════════════════════════════════════════════════════
-- FP-RELOCATE rung 1 (2026-09-08) — the [EVSTAGE] shadow comparator + anti-vacuity
--
-- Layer B of the plan's three-layer oracle design (§3.3), scoped to what rung 1 actually
-- relocates: D1 @fpD@ (engine fp set vs the Haskell re-derivation, EPS=0, symmetric
-- difference BOTH ways), D8 @touchD@ (armed-vs-stamped census over the residency stamp),
-- and the §2.8-C3 @maskD@ (recompute @inFrustumOK@ from the Haskell set for every uuid in
-- the pump's candidate list and diff against the engine mask, bit for bit).
--
-- ALL DEFAULT-OFF (@OPENGIRL_FP_RELOCATE_ORACLE=1@, gate legs only — the
-- @readyMemoHashOracleEnabled@ rule, learned from @BATCHHYD_ORACLE@). The anti-vacuity
-- counters printed beside them (@passes@, @builds@, @fpSize@, @maskCalls@, @maskUuids@)
-- exist because a zero from an oracle that never engaged is not evidence (@db4b0cfd@,
-- the CLEAN-ZERO RULE); the N1 negative control (@OPENGIRL_FP_RELOCATE_NEGCTL=1@) makes
-- the engine drop its largest member so @fpD@ MUST go non-zero.
-- Render-thread-only CAFs, same idiom as every other counter in this module.
-- ═══════════════════════════════════════════════════════════════════════════════════

-- | D1: Σ |fp_engine △ fp_haskell| over the window. MUST be 0.
{-# NOINLINE evStageFpDriftRef #-}
evStageFpDriftRef :: IORef Int
evStageFpDriftRef = unsafePerformIO (newIORef 0)
-- FRTEX-RELOCATE rung 5: engine-vs-Haskell frustum-texture-set drift (symmetric
-- difference, EPS=0) and compare count, under OPENGIRL_FRTEX_RELOCATE_ORACLE=1.
{-# NOINLINE evStageFrTexDriftRef #-}
evStageFrTexDriftRef :: IORef Int
evStageFrTexDriftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evStageFrTexCmpRef #-}
evStageFrTexCmpRef :: IORef Int
evStageFrTexCmpRef = unsafePerformIO (newIORef 0)
-- Drift DIRECTION: members only the engine has / only Haskell has (the two halves of ftD).
{-# NOINLINE evStageFrTexEngOnlyRef #-}
evStageFrTexEngOnlyRef :: IORef Int
evStageFrTexEngOnlyRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evStageFrTexHsOnlyRef #-}
evStageFrTexHsOnlyRef :: IORef Int
evStageFrTexHsOnlyRef = unsafePerformIO (newIORef 0)
-- REFITPREP rung 7: self-texture-set drift (memo lookup vs the objectsRaw scan), under
-- OPENGIRL_REFITPREP_ORACLE=1. (The graced-set oracle went with the graced set: rung 10.)
{-# NOINLINE evStageSelfTexDriftRef #-}
evStageSelfTexDriftRef :: IORef Int
evStageSelfTexDriftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE evStageSelfTexCmpRef #-}
evStageSelfTexCmpRef :: IORef Int
evStageSelfTexCmpRef = unsafePerformIO (newIORef 0)

-- | D1 anti-vacuity: number of query frames on which the comparison actually ran.
{-# NOINLINE evStageFpCmpRef #-}
evStageFpCmpRef :: IORef Int
evStageFpCmpRef = unsafePerformIO (newIORef 0)

-- | D8: Σ fpSize armed for the residency stamp. Compared against the engine's own
-- stamped census ('takeFpTouchStamped'); they differ by at most ONE pass's fpSize,
-- because the stamp is deliberately deferred to the next 'flushTouches' exactly as the
-- Haskell touch was. A GROWING gap is a dropped arm, not lag.
{-# NOINLINE evStageTouchArmRef #-}
evStageTouchArmRef :: IORef Int
evStageTouchArmRef = unsafePerformIO (newIORef 0)

-- | D8 companion: Σ uuids the engine actually stamped.
{-# NOINLINE evStageTouchStampRef #-}
evStageTouchStampRef :: IORef Int
evStageTouchStampRef = unsafePerformIO (newIORef 0)

-- | Window pass counter for the [EVSTAGE] line.
{-# NOINLINE evStagePassRef #-}
evStagePassRef :: IORef Int
evStagePassRef = unsafePerformIO (newIORef 0)

-- ═══════════════════════════════════════════════════════════════════════════════════
-- DP-RELOCATE rung 2 / PROTECT-UNION rung 4 — the D2 and protect-union oracles
--
-- D2 (@dpD@, @OPENGIRL_DP_RELOCATE_ORACLE=1@, DEFAULT-OFF): the Haskell shard runs in
-- SHADOW beside the engine store — reusing 'distProtPublishedRef' \/ 'distProtAccumRef',
-- which the relocated arm otherwise leaves untouched, so the shadow is literally the old
-- code — and the two CONSUMED supersets are symmetric-differenced with EPS=0.
-- Anti-vacuity: 'PS.dpEngineStats' prints slices\/fulls\/hits\/publishes AND the shard
-- CURSOR BITMASK, which must read 15 (0→1→2→3→0 observed) or every zero beside it is
-- meaningless. N-dp (@OPENGIRL_DP_RELOCATE_NEGCTL=1@) makes the engine drop its smallest
-- member so @dpD@ MUST go non-zero.
--
-- @protD@ (@OPENGIRL_PROTECT_UNION_ORACLE=1@, DEFAULT-OFF) is the standing O1
-- @protIdentDrift@ RE-POINTED at the engine union per plan §5 rung 4: rebuild
-- @visSet ∪ frustumProtect ∪ distanceProtect ∪ selfAttachProtect ∪ hoverProtect ∪
-- gracedMeshProtect ∪ avatarResidentProtect@ from scratch in Haskell and diff it against
-- the set the engine actually handed to the demote pick. MUST be 0 — it is an algebraic
-- identity, never a tolerance. Its anti-vacuity companion is @protQ@ (v2 queries issued):
-- a @protD=0@ with @protQ=0@ is a vacuous green.
-- ═══════════════════════════════════════════════════════════════════════════════════

-- | D2: Σ |dp_engine △ dp_haskell| over the window. MUST be 0.
{-# NOINLINE evStageDpDriftRef #-}
evStageDpDriftRef :: IORef Int
evStageDpDriftRef = unsafePerformIO (newIORef 0)

-- | D2 anti-vacuity: passes on which the shadow comparison actually ran.
{-# NOINLINE evStageDpCmpRef #-}
evStageDpCmpRef :: IORef Int
evStageDpCmpRef = unsafePerformIO (newIORef 0)

-- The rung-2 PER-FRAME REGRESSORS (dpChunkN / dpHitsN / dpSizeN) live in
-- "Viewer.Frame.ProtectStage" ('dpNoteChunk' / 'dpNoteSize' / 'takeDpRegressors'), not
-- here, so "Viewer.Frame.PerfTrace" can read them for the CSV row without importing THIS
-- module — PerfTrace has no edge to it today and adding one risks a cycle through the
-- mesh-cache graph. The write sites are in 'dpRelocatedShard' and in the opt-out shard.

-- | Rung 4: Σ |protect_engine △ protect_haskell| over the window. MUST be 0.
{-# NOINLINE evStageProtDriftRef #-}
evStageProtDriftRef :: IORef Int
evStageProtDriftRef = unsafePerformIO (newIORef 0)

-- | Rung 4 anti-vacuity: firing passes on which the union comparison actually ran.
{-# NOINLINE evStageProtCmpRef #-}
evStageProtCmpRef :: IORef Int
evStageProtCmpRef = unsafePerformIO (newIORef 0)

-- | DP-RELOCATE rung 2 — the relocated distance-protect shard.
--
-- Kept OUT of 'runMeshEvictionPolicy''s giant @do@ block on purpose (the FrustSplit
-- lesson: inline statements there drove GHC past 25 GB) and __NOINLINE__ so the host
-- function's Core is one call site.
--
-- Every decision stays Haskell: the cursor, the @chunkSz@ arithmetic, the
-- @curN*4 < lastN*3@ TP-cleared force-full detector, the @lastN < 0@ cold bootstrap and
-- the EVICTSPLIT @examined@ accounting are byte-for-byte the shard's own. Only the SET
-- crosses, once, as a flat 16·N buffer of the slice's hits.
--
-- Returns the consumed superset as a THUNK ('unsafeInterleaveIO'), demanded only by the
-- fire-gated \/ cadenced readers — after rung 4 nothing on the production path demands it
-- at all. Single-forcer by construction: every demand site runs inline on this thread
-- inside THIS pass and the thunk is never parked in a cross-frame ref, so this is not the
-- CLAUDE.md "two threads forcing the same thunk" hazard. 'unsafeInterleaveIO' rather than
-- 'unsafePerformIO' because the payload READS MUTABLE ENGINE STATE and must stay anchored
-- in this IO sequence.
{-# NOINLINE dpRelocatedShard #-}
dpRelocatedShard :: Map Word32 SceneObject
                 -> (Float -> Float -> Float -> Bool)
                 -> IO (Set.Set LLUUID)
dpRelocatedShard objectsRaw nearViewer = do
  if not distProtShardOn
    then do
      -- OPENGIRL_PROTECT_SHARD=0: full scan every even frame. Relocated too, deliberately
      -- — leaving this arm Haskell-side would leave the ENGINE store unmaintained while
      -- rung 4 unions it, i.e. an UNDER-INCLUSIVE protect set. That is the
      -- evict-a-visible-mesh class, not a perf regression.
      let hits = [ mid
                 | so <- Map.elems objectsRaw
                 , Just mid <- [soMeshID so]
                 , nearViewer (soPosX so) (soPosY so) (soPosZ so) ]
      _ <- PS.dpPublishFull evictGateNegCtlOn hits
      PS.dpNoteChunk (Map.size objectsRaw)
      shadow <- if not PS.dpRelocOracleOn then pure Set.empty else do
        let !fullScan = Set.fromList hits
        writeIORef distProtPublishedRef fullScan
        writeIORef distProtAccumRef Set.empty
        pure fullScan
      dpCompare shadow
      dpThunk
    else do
      cursor <- readIORef distProtCursorRef
      lastN  <- readIORef distProtLastNRef
      let !curN     = Map.size objectsRaw
          -- TP region-clear = a >25% single-frame drop in the object count. lastN<0 is
          -- the cold bootstrap (force the first scan so 'published' starts complete).
          tpCleared = lastN >= 0 && curN * 4 < lastN * 3
          forceFull = lastN < 0 || tpCleared
      writeIORef distProtLastNRef curN
      if forceFull
        then do
          let hits = [ mid
                     | so <- Map.elems objectsRaw
                     , Just mid <- [soMeshID so]
                     , nearViewer (soPosX so) (soPosY so) (soPosZ so) ]
          _ <- PS.dpPublishFull evictGateNegCtlOn hits
          PS.dpNoteChunk curN
          when evictSplitOn $ modifyIORef' evExamNRef (+ curN)   -- EVICTSPLIT: full-scan path
          writeIORef distProtCursorRef 0
          shadow <- if not PS.dpRelocOracleOn then pure Set.empty else do
            let !fullScan = Set.fromList hits
            writeIORef distProtPublishedRef fullScan
            writeIORef distProtAccumRef Set.empty
            pure fullScan
          dpCompare shadow
          dpThunk
        else do
          -- Slice 'cursor' of objectsRaw — the SAME take/drop over the SAME ascending-LID
          -- 'Map.elems' the shard has always used. The hits stream straight into the
          -- crossing instead of into a boxed Set.
          -- SC-EV D1: the slice by index (PS.dpSlice, O(log n)), not a walk of its prefix.
          let !chunkSz  = max 1 ((curN + distProtSlices - 1) `div` distProtSlices)
              slice     = PS.dpSlice chunkSz cursor objectsRaw
              hits      = [ mid
                          | so <- slice
                          , Just mid <- [soMeshID so]
                          , nearViewer (soPosX so) (soPosY so) (soPosZ so) ]
          _ <- PS.dpSliceAdd evictGateNegCtlOn cursor hits
          PS.dpNoteChunk (max 0 (min chunkSz (curN - cursor * chunkSz)))
          -- ⛔ FREEZE BEFORE THE SWAP. The Haskell binding is
          --     consumed = Set.union published accum'
          -- with 'published' read BEFORE the boundary swap, so on the last slice the
          -- consumed value is a strict SUPERSET of the newly published accum'. Swapping
          -- first and then answering 'published ∪ accum' drops the old published set on
          -- exactly that pass — UNDER-INCLUSION, which this shard's own SUPERSET SAFETY
          -- note calls fatal. The engine freezes the same value at the same point.
          _ <- PS.dpFreeze
          -- EVICTSPLIT: objects the shard slice actually visited this pass. Computed
          -- arithmetically from cursor/chunk so no list spine is forced for a counter.
          when evictSplitOn $
            modifyIORef' evExamNRef (+ max 0 (min chunkSz (curN - cursor * chunkSz)))
          -- The E1S fire counter stays live so evDpBuild/evDpSkip keep their meaning.
          _ <- atomicModifyIORef' evDpFireNRef (\n -> (n + 1, n + 1))
          -- D2 SHADOW: the old shard, verbatim, over the same values, in the same order —
          -- and it binds 'consumed' from the PRE-swap 'published' exactly as the original
          -- does, so a freeze/swap ordering bug shows up as dpD, not as silence.
          shadow <- if not PS.dpRelocOracleOn then pure Set.empty else do
            accum     <- readIORef distProtAccumRef
            published <- readIORef distProtPublishedRef
            let !partial  = foldl' (flip Set.insert) Set.empty hits
                !accum'   = Set.union accum partial
                -- verbatim from the shard, INCLUDING the production evictGateNegCtl
                -- deleteMax, which only the SLICE path applies (the full-scan path below
                -- returns fullScan untouched, and the engine mirrors both).
                !consumed = if evictGateNegCtlOn && not (Set.null (Set.union published accum'))
                              then Set.deleteMax (Set.union published accum')
                              else Set.union published accum'
            if cursor >= distProtSlices - 1
              then do writeIORef distProtPublishedRef $! accum'
                      writeIORef distProtAccumRef Set.empty
              else writeIORef distProtAccumRef $! accum'
            pure consumed
          if cursor >= distProtSlices - 1
            then do _ <- PS.dpPublishAccum
                    writeIORef distProtCursorRef 0
            else writeIORef distProtCursorRef (cursor + 1)
          dpCompare shadow
          dpThunk
  where
    -- O1a is DISARMED on the relocated arm and D2 replaces it, exactly as rung 1 retired
    -- O1b in favour of D8: O1a diffed "the value the consumer got" against an eager
    -- companion built BEFORE the shard's IORef writes advanced, and on this arm there are
    -- no Haskell shard writes to race — the oracle is structurally vacuous, and a
    -- structural zero printed beside a live one is worse than no oracle at all.
    -- OPENGIRL_DP_RELOCATE=0 restores O1a exactly.
    -- 'shadow' arrives as the FINAL reference value each path produces (the slice path
    -- has already applied the production deleteMax; the full-scan path deliberately has
    -- not, matching the shard). Nothing is re-applied here.
    dpCompare shadow = do
      writeIORef evDpOracleEagerRef Nothing
      when PS.dpRelocOracleOn $ do
        eng <- PS.dpEngineMembers
        let !hs = shadow
            !d  = Set.size (Set.difference eng hs) + Set.size (Set.difference hs eng)
        modifyIORef' evStageDpDriftRef (+ d)
        modifyIORef' evStageDpCmpRef (+ 1)
        when (d /= 0) $ do
          putStrLn $ "[EVSTAGE-MISM] kind=dp eng=" ++ show (Set.size eng)
                  ++ " hs=" ++ show (Set.size hs) ++ " symDiff=" ++ show d
          hFlush stdout
    dpThunk = unsafeInterleaveIO PS.dpEngineMembers

-- | PROTECT-UNION rung 4 — the standing O1 @protIdentDrift@ RE-POINTED at the engine
-- union (plan §5 rung 4).
--
-- Called immediately after each v2 demote pick, while the engine still holds the union it
-- actually used. Rebuilds the protect set FROM SCRATCH in Haskell — @visSet ∪
-- frustumProtect ∪ distanceProtect ∪ selfAttachProtect ∪ hoverProtect ∪ gracedMeshProtect
-- ∪ avatarResidentProtect@, i.e. exactly what the v1 arm would have marshalled — and
-- symmetric-differences it against what the engine assembled. MUST be 0: this is an
-- algebraic identity, never a tolerance to be tuned. A non-zero is a coding bug in the
-- interlock or a drift in rung 1 \/ rung 2's own components, and it is the ONLY thing
-- standing between this rung and the evict-a-visible-mesh class.
--
-- __DEFAULT-OFF__ (@OPENGIRL_PROTECT_UNION_ORACLE=1@, gate legs only) because the
-- reference arm forces both engine materialisers — running it on a perf leg would
-- reinstate the exact cost the rung deletes. @protCmp@ is its anti-vacuity companion: a
-- @protD=0@ with @protCmp=0@ is a vacuous green, not a pass.
-- __NOINLINE__ and out-of-line for the same Core-size reason as 'dpRelocatedShard'.
{-# NOINLINE protectUnionOracle #-}
protectUnionOracle :: Int -> String -> Bool -> Set.Set LLUUID -> IO ()
protectUnionOracle frameCount site onArm hsProtect =
  when (onArm && PS.protRelocOracleOn) $ do
    eng <- PS.protectUnionMembers
    let !d = Set.size (Set.difference eng hsProtect)
           + Set.size (Set.difference hsProtect eng)
    modifyIORef' evStageProtDriftRef (+ d)
    modifyIORef' evStageProtCmpRef (+ 1)
    when (d /= 0) $ do
      putStrLn $ "[EVSTAGE-MISM] kind=protect site=" ++ site
              ++ " f=" ++ show frameCount
              ++ " eng=" ++ show (Set.size eng)
              ++ " hs=" ++ show (Set.size hsProtect)
              ++ " symDiff=" ++ show d
      hFlush stdout

-- ═══ E-1 eviction port: the tier12 block's C++ arm (lane-ALPHA 2026-10-27) ═══════════════════
-- Design memory/lanes/lane-ALPHA_EVICTPORT_DESIGN_2026-10-27.md s2-s4 (+ s4b creep guard, s5b).
-- ONE engine_evict_tier_run per pass builds the frustum re-entry grace set from the engine's own
-- stamp table (fed from the SAME drained {entered,left} pair 'noteFrustGraceDelta' folds; the in-window
-- lids are looked up in THIS pass's objectsRaw, 'taRow': the same-epoch fold, 2026-10-28), unions it
-- with the Haskell remainder INSIDE the Tier-1 / Tier-2 picks (the same protect_build_union +
-- mesh_query_oldest_hot ranking 'evictOldestV2' reaches) and hands back the picks. Everything after
-- a pick stays HERE, in the Haskell arm's order: the release tail ('evictPicksFromBuf' =
-- evictOldestWith's), noteTier1ZeroPick, the deferred-destroy arming (PIN_SEQ),
-- mcLastEvictFrameRef / mcEvictionCumRef, the [MeshLRU] lines. PIN_RENDER (hs-render only).
-- Out of line (NOINLINE) because the pass's giant do-block sits at GHC's Core limit.
-- Opt-out OPENGIRL_EVICT_CPP=0 = the Haskell arm below, untouched.
data Tier12Args = Tier12Args
  { taMeshCache      :: !MeshCache
  , taDeferRef       :: !(IORef [(Int, IO ())])
  , taLastEvictRef   :: !(IORef Word64)
  , taEvictCumRef    :: !(IORef Word64)
  , taAtlasFullRef   :: !(IORef Word64)
  , taFrame          :: !Int
  , taT1Gate         :: !Bool        -- ^ 'tier1Due': the cooldown + pressure trigger (Tier-1's own guard)
  , taAtStats        :: !AtlasUsageStats
  , taTargetWater    :: !Double
  , taCurAtlasFull   :: !Word64
  , taPrevAtlasFull  :: !Word64
  , taT1MinAge       :: !Word64
  , taT2MinAge       :: !Word64
  , taFlags          :: !Word32
  , taWantGrace      :: !Bool
  , taGraceValve     :: !Bool        -- ^ combinedPressure > frustGraceHiWater && not yieldActive
  , taGracePrune     :: !Bool        -- ^ the mod-120 [FRUSTGRACE] prune ran this pass
  , taRemainder      :: Set.Set LLUUID   -- ^ fullProtectExtra U admit (lazy: marshalled only when a tier is due)
  , taVRatio         :: !Double
  , taIRatio         :: !Double
  , taSevere         :: !Bool
  , taProtectN       :: !Int         -- ^ fullProtectSizeOf
  , taVisN           :: Int          -- ^ lazy: printed on the Tier-2 line only
  , taNearN          :: Int          -- ^ lazy: idem
  , taFrustumProtect :: Set.Set LLUUID   -- ^ lazy: evictProfile2On only
  , taZeroPick       :: Int -> IO () -- ^ noteTier1ZeroPick with this pass's scalars, given cacheSz
  , taLogS40         :: String -> Int -> Word64 -> [(LLUUID, Word64)] -> IO ()
    -- Oracle reference (lazy; forced only on compared passes, OPENGIRL_EVICT_CPP_ORACLE)
  , taRefGrace       :: Set.Set LLUUID   -- ^ the Haskell 'gracedMeshProtect'
  , taRefSuppressed  :: Bool             -- ^ the Haskell 'gSuppressed'
  , taRefValveHit    :: Bool             -- ^ the Haskell valve-counter condition
  , taRefExtra       :: Set.Set LLUUID   -- ^ the Haskell 'evictExtra'
  , taRefProtect     :: Set.Set LLUUID   -- ^ the Haskell 'evictProtect' (protectUnionOracle)
    -- Same-epoch fold (2026-10-28, fix page lane-ALPHA_E1_SAME_EPOCH_FIX_PAGE_2026-10-28.md (A))
  , taRow            :: Word32 -> Maybe (Maybe LLUUID)
    -- ^ a window lid as THIS pass's objectsRaw sees it (the snapshot 'gracedMeshProtect' folds)
  , taObjGen         :: !Word64      -- ^ efiObjectsRawGen (print-only context)
  , taDbuf           :: !Bool        -- ^ efiDbuf (print-only context)
  }

data Tier12Res = Tier12Res
  { trGraceN  :: !Int        -- ^ the engine grace set's size ([FRUSTGRACE] protected=)
  , trStampsN :: !Int        -- ^ live stamps after this pass's delta + prune (EVICTSPLIT examined)
  , trB1      :: !Int64      -- ^ QPC: the grace / Tier-1 leaf boundary inside the call
  , trB2      :: !Int64      -- ^ QPC: the Tier-1 / Tier-2 leaf boundary (incl. the Tier-1 tail)
  , trOracle  :: !Bool       -- ^ this pass is compared (Tier-B reads it)
  , trOut     :: !ET.TierOut
  }

{-# NOINLINE evictTier12Cpp #-}
evictTier12Cpp :: Tier12Args -> IO Tier12Res
evictTier12Cpp a = do
  let mc         = taMeshCache a
      frameCount = taFrame a
      frameW     = fromIntegral frameCount :: Word64
      atStats    = taAtStats a
  -- Tier-1's own gate + batch size, verbatim from the Haskell arm, evaluated BEFORE the call
  -- because the engine runs the pick inside it. readyCacheSize only when the trigger fired (as there).
  tRcA <- queryPerformanceCounter
  cacheSz <- if taT1Gate a then readyCacheSize mc else pure 0
  tRcB <- queryPerformanceCounter
  let vCap = ausVertexCapacity atStats
      iCap = ausIndexCapacity atStats
      totalUsed = fromIntegral (ausVertexUsedBytes atStats) + fromIntegral (ausIndexUsedBytes atStats) :: Word64
      totalCap  = fromIntegral vCap + fromIntegral iCap :: Word64
      targetBytes = floor (fromIntegral totalCap * taTargetWater a :: Double) :: Word64
      bytesToFree = if totalUsed > targetBytes then totalUsed - targetBytes else 0
      avgBytesPerMesh = if cacheSz > 0
                        then totalUsed `div` fromIntegral cacheSz
                        else (256 * 1024 :: Word64)
      n0 = if avgBytesPerMesh > 0
           then fromIntegral (bytesToFree `div` avgBytesPerMesh) :: Int
           else 64
      n  = max 64 (min 1024 n0)
      t1Due = taT1Gate a && cacheSz > 1000
      t2Due = taCurAtlasFull a > taPrevAtlasFull a
  curFrame  <- mcRenderFrameNow mc
  oracleNow <- ET.tierOracleDue
  tCallA <- queryPerformanceCounter
  o <- ET.tierRun ET.TierIn
         { ET.tiFrame = frameCount, ET.tiGraceFrames = frustGraceFrames, ET.tiCurFrame = curFrame
         , ET.tiGraceEnabled = frustGraceEnabled, ET.tiGracePrune = taGracePrune a
         , ET.tiGraceValve = taGraceValve a, ET.tiWantGrace = taWantGrace a, ET.tiFlags = taFlags a
         , ET.tiT1Due = t1Due, ET.tiT1N = n, ET.tiT2Due = t2Due, ET.tiT2N = 128
         , ET.tiT1MinAge = taT1MinAge a, ET.tiT2MinAge = taT2MinAge a
         , ET.tiSigV = fromIntegral (ausVertexUsedBytes atStats)
         , ET.tiSigI = fromIntegral (ausIndexUsedBytes atStats)
         , ET.tiSigCache = fromIntegral cacheSz, ET.tiOracle = oracleNow
         , ET.tiRow = taRow a, ET.tiObjGen = taObjGen a, ET.tiDbuf = taDbuf a }
         (taRemainder a)
  -- Tier-1 tail (the Haskell arm's, minus the pick and the justDemoted capture: the engine passed
  -- Tier-1's picks to Tier-2 itself). A skipped pass is an EMPTY sweep: noteTier1ZeroPick still runs.
  t1PostA <- queryPerformanceCounter
  when t1Due $ do
    let (pu, pf) = ET.tierOutT1
    (releases, evictedList) <- evictPicksFromBuf mc pu pf (ET.toT1N o)
    when evictSplitOn $ modifyIORef' evActNRef (+ length evictedList)
    when evictProfile2On $ modifyIORef' epEvictInFrustumRef
      (+ length [() | (k, _) <- evictedList, Set.member k (taFrustumProtect a)])
    modifyIORef' evEvictSweepTkRef (+ fromIntegral (ET.toSpan1 o))
    when evictProfile2On $ modifyIORef' epEvictRef (+ epTicksToMs 0 (fromIntegral (ET.toSpan1 o)))
    when (null evictedList && null releases) $ taZeroPick a cacheSz
    unless (null releases) $ do
      let fifFire = frameCount + engineFramesInFlight
      modifyIORef' (taDeferRef a) ((fifFire, sequence_ releases) :)
      writeIORef (taLastEvictRef a) frameW
      modifyIORef' (taEvictCumRef a) (+ fromIntegral (length releases))
      epLgA <- epNow
      putStrLn $ "[MeshLRU] Tier1-preempt v=" ++ show (round (taVRatio a*100) :: Int) ++ "%"
              ++ " i=" ++ show (round (taIRatio a*100) :: Int) ++ "%"
              ++ " mode=" ++ (if taSevere a then "BYPASS" else "GATED")
              ++ " evict=" ++ show (length releases)
              ++ " freeMB=" ++ show (bytesToFree `div` (1024*1024))
              ++ " cache=" ++ show cacheSz
              ++ " protect=" ++ show (taProtectN a)
              ++ " full=" ++ show (taProtectN a)
      taLogS40 a "Tier1" (round (taVRatio a*100) :: Int) frameW evictedList
      hFlush stdout
      epLgB <- epNow
      when evictProfile2On $ modifyIORef' epLogRef (+ epTicksToMs epLgA epLgB)
  t1PostB <- queryPerformanceCounter
  -- Tier-2 tail (the Haskell arm's, minus the pick).
  when t2Due $ do
    writeIORef (taAtlasFullRef a) (taCurAtlasFull a)
    let (pu, pf) = ET.tierOutT2
    (releases, evictedList) <- evictPicksFromBuf mc pu pf (ET.toT2N o)
    when evictSplitOn $ modifyIORef' evActNRef (+ length evictedList)
    when evictProfile2On $ modifyIORef' epEvictInFrustumRef
      (+ length [() | (k, _) <- evictedList, Set.member k (taFrustumProtect a)])
    modifyIORef' evEvictSweepTkRef (+ fromIntegral (ET.toSpan2 o))
    when evictProfile2On $ modifyIORef' epEvictRef (+ epTicksToMs 0 (fromIntegral (ET.toSpan2 o)))
    unless (null releases) $ do
      let fifFire = frameCount + engineFramesInFlight
      modifyIORef' (taDeferRef a) ((fifFire, sequence_ releases) :)
      writeIORef (taLastEvictRef a) frameW
      modifyIORef' (taEvictCumRef a) (+ fromIntegral (length releases))
      epLg2A <- epNow
      putStrLn $ "[MeshLRU] Tier2-react atlas-full=" ++ show (taCurAtlasFull a)
              ++ " mode=" ++ (if taSevere a then "BYPASS" else "GATED")
              ++ " evict=" ++ show (length releases)
              ++ " fire@" ++ show fifFire
              ++ " protect=" ++ show (taProtectN a)
              ++ " full=" ++ show (taProtectN a)
              ++ " (vis=" ++ show (taVisN a)
              ++ " near=" ++ show (taNearN a) ++ ")"
      taLogS40 a "Tier2" (round (taVRatio a*100) :: Int) frameW evictedList
      hFlush stdout
      epLg2B <- epNow
      when evictProfile2On $ modifyIORef' epLogRef (+ epTicksToMs epLg2A epLg2B)
  -- ORACLE (OPENGIRL_EVICT_CPP_ORACLE=N, compared passes only): the Haskell reference on the SAME
  -- frame and LRU state (nothing above changed it: the picks only queue deferred demotes, and the
  -- tier-transition drain runs after this call). Reference picks are DRY engine picks of the Haskell
  -- 'evictExtra' through the same ranking. It sits inside the tier12 leaves because it needs the
  -- pre-drain LRU state; it runs on oracle legs only, never on a perf leg.
  when oracleNow $ do
    let built = ET.toGraceBuilt o || ET.toT1Ran o || ET.toT2Ran o
        (t1u, t1f) = ET.tierOutT1
        (t2u, t2f) = ET.tierOutT2
    engGrace <- ET.tierGraceList
    let graceM = ET.toSuppressed o /= taRefSuppressed a
              || ET.toValveHit o /= taRefValveHit a
              || (built && engGrace /= Set.toAscList (taRefGrace a))
    engT1 <- ET.peekPicks t1u t1f (ET.toT1N o)
    (t1M, uM) <-
      if ET.toT1Ran o
        then do
          ref <- ET.tierDryPick n (taT1MinAge a) curFrame (taRefExtra a) (taFlags a)
          refHash <- ET.tierUnionHash
          -- the rung-4 identity oracle, now against the union the REFERENCE remainder built
          protectUnionOracle frameCount "Tier1" True (taRefProtect a)
          -- a skipped pass is checked by the engine's own dry sweep (skipMismCum), not here
          pure (not (ET.toT1Skipped o) && ref /= engT1, refHash /= ET.toUnionHash o)
        else pure (False, False)
    t2M <-
      if ET.toT2Ran o
        then do
          let justDemoted = Set.fromList (map fst engT1)
          ref <- ET.tierDryPick 128 (taT2MinAge a) curFrame (Set.union (taRefExtra a) justDemoted) (taFlags a)
          engT2 <- ET.peekPicks t2u t2f (ET.toT2N o)
          protectUnionOracle frameCount "Tier2" True (Set.union (taRefProtect a) justDemoted)
          pure (ref /= engT2)
        else pure False
    ET.tierOracleNote frameCount ET.OracleCmp
      { ET.ocGraceMism = graceM, ET.ocT1Mism = t1M, ET.ocT2Mism = t2M, ET.ocTBMism = False
      , ET.ocUnionMism = uM, ET.ocGraceNonEmpty = not (null engGrace)
      , ET.ocT1Picked = ET.toT1N o > 0, ET.ocT1Cmp = ET.toT1Ran o && not (ET.toT1Skipped o)
      , ET.ocT2Cmp = ET.toT2Ran o, ET.ocTBCmp = False, ET.ocSkipped = ET.toT1Skipped o }
  -- Leaf boundaries: the grace leaf ends at the call's grace span (readyCacheSize moves to Tier-1,
  -- where the Haskell arm spent it); the Tier-1 leaf adds Tier-1's span and its Haskell tail.
  let rcTicks = fromIntegral tRcB - fromIntegral tRcA :: Int64
      !b1 = fromIntegral tCallA - rcTicks + ET.toSpan0 o
      !b2 = b1 + rcTicks + ET.toSpan1 o + (fromIntegral t1PostB - fromIntegral t1PostA)
  pure Tier12Res { trGraceN = ET.toGraceN o, trStampsN = ET.toStampsN o, trB1 = b1, trB2 = b2
                 , trOracle = oracleNow, trOut = o }

-- | E-1 Tier-B (the preemptive count cap) on the C++ arm: the remainder U THIS pass's engine grace
-- set through the same ranking, then the same release tail. Compared against a DRY pick of the
-- Haskell 'evictExtra' on compared passes.
{-# NOINLINE evictTierBCpp #-}
evictTierBCpp :: MeshCache -> Int -> Word64 -> Set.Set LLUUID -> Word32 -> Bool -> Int -> Set.Set LLUUID
              -> IO ([IO ()], [(LLUUID, Word64)])
evictTierBCpp mc n minAge remainder flags oracleNow frameCount refExtra = do
  curFrame <- mcRenderFrameNow mc
  k <- ET.tierPickGrace n minAge curFrame remainder flags
  let (pu, pf) = ET.tierPickOut
  when oracleNow $ do
    eng <- ET.peekPicks pu pf k
    ref <- ET.tierDryPick n minAge curFrame refExtra flags
    ET.tierOracleNoteTB frameCount (ref /= eng)
  evictPicksFromBuf mc pu pf k

-- | [FRUSTGRACE] funnel: last-pass grace-protected mesh count (snapshot).
{-# NOINLINE frustGraceProtectedRef #-}
frustGraceProtectedRef :: IORef Int
frustGraceProtectedRef = unsafePerformIO (newIORef 0)

-- | [FRUSTGRACE] funnel: # even-frame passes this window where the pressure
-- override suppressed the grace (vramRatio > frustGraceHiWater with warm
-- entries present). The safety valve made unmissable — reset each mod-120 print.
{-# NOINLINE frustGracePressureOvRef #-}
frustGracePressureOvRef :: IORef Int
frustGracePressureOvRef = unsafePerformIO (newIORef 0)

-- | [FRUSTGRACE] funnel: Σ re-entered meshes deferred by the budget this window
-- (staged-out of the reconcile input). Reset each mod-120 print.
{-# NOINLINE frustGraceDeferredRef #-}
frustGraceDeferredRef :: IORef Int
frustGraceDeferredRef = unsafePerformIO (newIORef 0)

-- | Fold the engine-staged {entered,left} membership delta into the grace stamp
-- map + the staged-re-promotion pending set. Called ONCE per drain in BOTH the
-- B-flip self-sched and A2 delta branches (right where [REENTRY-ATTRIB] taps the
-- same delta). Left LIDs are stamped @now@ (last in-frustum); entered LIDs drop
-- their stamp (back in view) and enqueue for staged re-promotion. Both 'when's
-- are False on the OFF path → byte-identical no-op.
--
-- @doQuery@ (E-2 FRUSTSETS, 2026-10-30): False on the B-flip drain under 'FS.frustSetsActive',
-- where 'FS.fpDeriveAtQuerySets' sets the reconcile's query from the one engine fold instead.
{-# INLINE noteFrustGraceDelta #-}
noteFrustGraceDelta :: Bool -> Int -> IntSet -> IntSet -> IO ()
noteFrustGraceDelta doQuery now enteredIS leftIS = do
  when doQuery ESR.query -- accepted query only; same g_frustumPrev used by rung 1
  when frustGraceEnabled $
    modifyIORef' frustGraceStampRef $ \m0 ->
      let !m1 = IntSet.foldl' (\m lid -> IntMap.insert lid now m) m0 leftIS
          !m2 = IntSet.foldl' (\m lid -> IntMap.delete lid m) m1 enteredIS
      in m2
  -- E-1: tell this pass's engine_evict_tier_window to fold the SAME pair (the engine captured it in
  -- the drains) into its own stamp table. Haskell's IntMap above stays the reference arm's state.
  when (frustGraceEnabled && ET.evictCppOn) $ writeIORef ET.tierGraceNotedRef True
  when (repromoteBudgetEnabled && lodReconcilerEnabled && not (IntSet.null enteredIS)) $
    ESR.entered (map fromIntegral (IntSet.toAscList enteredIS))

-- ---------------------------------------------------------------------------
-- MeshEvictionCtx
-- ---------------------------------------------------------------------------

-- | Bundle of stable across-frame state used by 'runMeshEvictionPolicy'.
-- Allocated once in 'main' (see 'newMeshEvictionCtx'); never freed
-- during the program's lifetime.
--
-- All 'IORef' fields are /borrowed/ — the caller (@app\/OpenGirl.hs@
-- main) retains ownership. 'MeshEvictionCtx' performs no allocation
-- and no buffer freeing of any kind; eviction releases are routed
-- through 'meDeferredDestroyRef' for the render thread to drain on
-- frame @N+2@.
data MeshEvictionCtx = MeshEvictionCtx
  { meMeshCache              :: !MeshCache
    -- ^ The mesh cache to evict from. Created by 'newMeshCache' in
    -- main. Touch flush + setRenderFrame + evictOldest + tierCounts
    -- + reconcileMcEntries all dispatch against this.
  , meAttachCache            :: !AttachmentCache
    -- ^ The avatar-attachment cache. Used to fetch the self-avatar's
    -- attachment mesh-UUIDs for the 'selfAttachProtect' protect-set
    -- contribution (Session-42 TAM Warm-tier S3 Step 5).
  , meTextureCache           :: !TextureCache
    -- ^ RE-FIT (Increment 3): the texture cache the per-frame re-fit pass
    -- ('runTextureRefitPass') decodes/queues through. Borrowed; same handle as
    -- @texCache@ in main. Only touched when @OPENGIRL_TEX_REFIT=1@.
  , meCameraRef              :: !(IORef CameraState)
    -- ^ Camera state — read by the [ColdDiag] telemetry line every
    -- 60 frames during the first 18000 frames for camera-pos +
    -- orientation logging.
  , meUdpCfg                 :: !UdpConfig
    -- ^ UDP config — only field accessed is 'ucAgentId' for the
    -- self-attachment-protect path.
  , meVisibleThisFrameRef    :: !(IORef (Set LLUUID))
    -- ^ Per-frame visible-mesh-set populated by the draw loop's
    -- per-object iterator (see @app\/OpenGirl.hs@ render-iter call
    -- sites at lines 5860, 7300). Reset to 'Set.empty' at the end of
    -- 'runMeshEvictionPolicy' after pushing into rolling history.
  , meVisibleHistoryRef      :: !(IORef (Seq.Seq (Set LLUUID)))
    -- ^ Rolling K=30 history of per-frame visible-mesh sets. Phase C
    -- iter-1b Candidate D: union of this history with the current
    -- frame's visible-set forms 'visSet', which bounds camera-rotation
    -- re-enter ghosting.
  , meDeferredDestroyRef     :: !(IORef [(Int, IO ())])
    -- ^ Render-thread deferred-destroy queue. Each eviction trigger
    -- appends @(frameCount + engineFramesInFlight, sequence_ releases)@
    -- — the render thread drains entries whose fire-frame has elapsed.
    -- The gap is exactly the engine frame clock, which is the minimum
    -- that guarantees the queuing frame's fence has been waited on, so
    -- any in-flight engine references have settled before the 'IO ()'
    -- releases (palette buffer frees, etc.) run. It was a hardcoded 2
    -- until the 2026-07-30 FIF-arm audit; see
    -- 'Renderer.FFI.engineFramesInFlight' for why that was a hazard.
  , meMcAtlasFullSeenRef     :: !(IORef Word64)
    -- ^ Last-seen atlas-full counter snapshot (Tier 2 reactive
    -- trigger). Compared against 'rendererGetAtlasFullCount' to
    -- detect a new atlas-full event.
  , meMcLastEvictFrameRef    :: !(IORef Word64)
    -- ^ Last-eviction frame (cooldown coordination across Tier 1 +
    -- Tier 2). Cooldown is 30 frames.
  , meMcEvictionCumRef       :: !(IORef Word64)
    -- ^ Cumulative eviction count across all tiers (Phase C iter-1a
    -- telemetry).
  , meMcLastReconcileFrameRef :: !(IORef Word64)
    -- ^ Last reconcile frame (Session-44 a3 Path B trigger gate;
    -- 120-frame or 2-second whichever first).
  , meMcLastReconcileTimeRef :: !(IORef UTCTime)
    -- ^ Last reconcile wall-clock time (companion to the frame ref).
  , meEvictedRecentlyRef     :: !(IORef (Map LLUUID Word64))
    -- ^ Session-40 Phase 1 atlas-saturation churn detector. Maps
    -- mesh UUID → last-eviction-frame. Used by 'logS40Evicts' (a
    -- private helper of this module) to emit re-eviction-within-120-
    -- frames [Churn] diagnostic lines.
  , meLastHoverProtectRef    :: !(IORef (Maybe (LLUUID, Int)))
    -- ^ Cursor-hover persistent protect (F4-v3). Pair @(mid, lastF)@
    -- where @lastF@ is the frame of the last successful pick.
    -- 'hoverProtect' is non-empty for 30 frames after refresh.
    -- Refreshed by the object-picking path (see
    -- 'Viewer.ObjectPicking' — writes via 'lastHoverProtectRef').
  }

-- | Construct a fresh 'MeshEvictionCtx'. All inputs are /borrowed/ —
-- the caller retains ownership and is responsible for freeing the
-- 'IORef' state at shutdown.
--
-- Wire order matches the corresponding allocations in
-- @app\/OpenGirl.hs@ main.
newMeshEvictionCtx
  :: MeshCache
  -> AttachmentCache
  -> IORef CameraState
  -> UdpConfig
  -> IORef (Set LLUUID)
  -> IORef (Seq.Seq (Set LLUUID))
  -> IORef [(Int, IO ())]
  -> IORef Word64
  -> IORef Word64
  -> IORef Word64
  -> IORef Word64
  -> IORef UTCTime
  -> IORef (Map LLUUID Word64)
  -> IORef (Maybe (LLUUID, Int))
  -> TextureCache
  -> IO MeshEvictionCtx
newMeshEvictionCtx
  mc attach camRef udp visRef visHistRef deferRef
  atlasFullRef lastEvictRef evictCumRef
  lastReconFrameRef lastReconTimeRef evictedRecentRef hoverRef
  tcache =
    pure $ MeshEvictionCtx
      { meMeshCache              = mc
      , meAttachCache            = attach
      , meTextureCache           = tcache
      , meCameraRef              = camRef
      , meUdpCfg                 = udp
      , meVisibleThisFrameRef    = visRef
      , meVisibleHistoryRef      = visHistRef
      , meDeferredDestroyRef     = deferRef
      , meMcAtlasFullSeenRef     = atlasFullRef
      , meMcLastEvictFrameRef    = lastEvictRef
      , meMcEvictionCumRef       = evictCumRef
      , meMcLastReconcileFrameRef = lastReconFrameRef
      , meMcLastReconcileTimeRef = lastReconTimeRef
      , meEvictedRecentlyRef     = evictedRecentRef
      , meLastHoverProtectRef    = hoverRef
      }
{-# INLINE newMeshEvictionCtx #-}

-- ---------------------------------------------------------------------------
-- EvictionFrameInputs
-- ---------------------------------------------------------------------------

-- | Per-frame inputs to 'runMeshEvictionPolicy'. These change every
-- frame and are computed earlier in the main render loop (in
-- @app\/OpenGirl.hs@ around lines 2493-2843 of the post-Wave-3 tree).
data EvictionFrameInputs = EvictionFrameInputs
  { efiFrameCount  :: !Int
    -- ^ Current render-loop frame counter (@frameCountRef@ value).
  , efiDrawDist    :: !Float
    -- ^ Draw distance in meters (@gsDrawDistance@). Drives the
    -- distance-aware protect radius: @max(30m, 1.2 * drawDist)@.
  , efiPrevSlCx    :: !Float
    -- ^ Last-known camera X in SL coords (from 'ucCameraSL'). Used
    -- as fallback when 'efiMyAvatar' is 'Nothing' (pre-login).
  , efiPrevSlCy    :: !Float
    -- ^ Last-known camera Y in SL coords.
  , efiPrevSlCz    :: !Float
    -- ^ Last-known camera Z in SL coords.
  , efiMyAvatar    :: !(Maybe SceneObject)
    -- ^ Self-avatar scene object (or 'Nothing' if not yet resolved).
    -- Determines the distance-protect sphere centre — avatar-centred
    -- (not camera-centred) so orbit-rotation does not flip protection.
  , efiObjectsRaw  :: !(Map Word32 SceneObject)
    -- ^ The scene's full localID→SceneObject map (already resolved
    -- earlier in the frame). Source of candidates for
    -- 'distanceProtect'.
  , efiObjectsRawGen :: !Word64
    -- ^ The scene content generation read at FRAME TOP (@curGen@, OpenGirl.hs). When a DBUF
    -- bundle drives the frame, 'efiObjectsRaw' is the PRIOR bundle's map, so this gen is newer
    -- than the snapshot (the bundle carries no build gen). S4 ('prepareReferencedTexOf') uses its
    -- rows whatever this gen says (the gate was removed 2026-08-01): the gen only feeds the
    -- @s4GenFallback=@ gauge and the @OPENGIRL_GENGATE_OLD=1@ negative control
    -- (memory/lanes/lane-ALPHA_DBUF_LAG1_S4_TICKET_2026-10-28.md).
  , efiDbuf        :: !Bool
    -- ^ A DBUF bundle drove this frame, so objectsRaw is the prior bundle's rbObjectsRaw
    -- (OpenGirl.hs DBUF lag-1 rebind). Print-only context on E-1's oracle lines.
  , efiMatTextures :: !(Map LLUUID [LLUUID])
    -- ^ GLTF material asset-id to every resolved image UUID, snapshotted from
    -- gltfMatCache. The ~8-frame in-frustum publisher resolves each visible
    -- render material through this map so base color and every new PBR channel
    -- remain admitted to the upload latch and residency protection set.
  }

-- ---------------------------------------------------------------------------
-- runMeshEvictionPolicy
-- ---------------------------------------------------------------------------

-- | Run the per-frame mesh-cache eviction policy. Single entry point;
-- bit-exact port of the inline block that previously lived at
-- @app\/OpenGirl.hs:4200-4547@ (post-Wave-3 lines).
--
-- Render-thread-only. Safe to call once per frame after the per-object
-- render-iter has populated @meVisibleThisFrameRef@ for the current
-- frame.
--
-- Side effects (all on render thread):
--
--   * 'setRenderFrame' + 'flushTouches' on 'meMeshCache'.
--   * Reads 'meVisibleThisFrameRef' + 'meVisibleHistoryRef' for visSet.
--   * Reads 'meAttachCache' (via 'getAvatarAttachmentMeshIds') for
--     self-attach protect.
--   * Reads 'meLastHoverProtectRef' for hover protect.
--   * FFI calls: 'rendererGetAtlasFullCount',
--     'rendererGetAtlasUsageStats',
--     'c_mesh_cache_drain_pending_tier_transitions 0 0',
--     'c_mesh_cache_get_pending_demote_count',
--     'c_mesh_cache_get_pending_promote_count',
--     'c_mesh_cache_get_warm_tier_path'.
--   * May invoke 'evictOldest' (1-3 times per frame depending on
--     trigger firings); each invocation appends to
--     'meDeferredDestroyRef' with fire-frame @frameCount + 2@.
--   * Updates 'meMcLastEvictFrameRef', 'meMcEvictionCumRef',
--     'meMcAtlasFullSeenRef', 'meMcLastReconcileFrameRef',
--     'meMcLastReconcileTimeRef' as appropriate.
--   * May invoke 'reconcileMcEntries' (Session-44 Path B trigger).
--   * Pushes current frame's visible-set into rolling K=30 history,
--     then resets 'meVisibleThisFrameRef' to 'Set.empty'.
--   * Emits log lines via 'putStrLn' + 'hFlush stdout' for telemetry
--     (Tier1/Tier2/Preempt eviction events, [TAM-WARM-LRU]/[TAM-A3]
--     every 600 frames, [TAM-WARM-RECONCILE] on reconcile trigger,
--     [ColdDiag] every 60 frames during first 18000 frames,
--     [Evict]/[Churn] from 'logS40Evicts').
-- INLINABLE (not INLINE): ~405-LOC body, 1x/frame; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. Eviction policy, not TP-scene-resolve.
{-# INLINABLE runMeshEvictionPolicy #-}
runMeshEvictionPolicy :: MeshEvictionCtx -> EvictionFrameInputs -> IO ()
runMeshEvictionPolicy MeshEvictionCtx{..} EvictionFrameInputs{..} = do
  let meshCache         = meMeshCache
      attachCache       = meAttachCache
      cameraRef         = meCameraRef
      udpCfg            = meUdpCfg
      visibleThisFrameRef = meVisibleThisFrameRef
      visibleHistoryRef = meVisibleHistoryRef
      deferredDestroyRef = meDeferredDestroyRef
      mcAtlasFullSeenRef = meMcAtlasFullSeenRef
      mcLastEvictFrameRef = meMcLastEvictFrameRef
      mcEvictionCumRef  = meMcEvictionCumRef
      -- C5 cache-migration: mcLastReconcile{Frame,Time}Ref aliases dropped (the
      -- reconcileMcEntries trigger that consumed them is deleted).
      evictedRecentlyRef = meEvictedRecentlyRef
      lastHoverProtectRef = meLastHoverProtectRef
      frameCount        = efiFrameCount
      drawDist          = efiDrawDist
      prevSlCx          = efiPrevSlCx
      prevSlCy          = efiPrevSlCy
      prevSlCz          = efiPrevSlCz
      myAvatar          = efiMyAvatar
      objectsRaw        = efiObjectsRaw
  -- s40 logger for per-eviction diagnostic output. Reason ∈ {Tier1,Tier2,Preempt}.
  -- vRatioPct is round((vRatio*100) :: Int) — pass -1 for Preempt where vRatio
  -- isn't in scope. Frame is the current render-loop frame counter.
  let logS40Evicts :: String -> Int -> Word64 -> [(LLUUID, Word64)] -> IO ()
      logS40Evicts reason vRatioPct curFrame evicted = do
        evLgA <- queryPerformanceCounter
        recent0 <- readIORef evictedRecentlyRef
        -- Drop entries older than 600 frames (~2 min at 5fps DD=32) so the map
        -- doesn't grow unbounded over a 30-min cohort.
        let prune  = if curFrame > 600 then curFrame - 600 else 0
            recent = Map.filter (>= prune) recent0
        if evictLogLeanOn
          then do
            -- LEAN (default): ONE summary line per fire. The per-UUID [Evict]
            -- putStrLn loop was the mod-2 t2 spike (O(batch) String-builds +
            -- hFlush; 18k lines/leg, and console I/O in live runs is 10-100x a
            -- redirected file → a leg-vs-live jerkiness divergence). Eviction
            -- picks + evictedRecentlyRef churn state are BYTE-IDENTICAL; only
            -- telemetry volume changes. OPENGIRL_EVICT_LOG_LEAN=0 restores the
            -- per-UUID baseline (the A/B reference + cohort-forensics mode).
            let step (!m, !churnN) (uuid, _lastSeen) =
                  let isChurn = case Map.lookup uuid m of
                        Just prevEvictFrame
                          | curFrame >= prevEvictFrame
                          , curFrame - prevEvictFrame < 120 -> True
                        _ -> False
                  in (Map.insert uuid curFrame m, if isChurn then churnN + 1 else churnN)
                (recent', churnN') = foldl' step (recent, 0 :: Int) evicted
            unless (null evicted) $
              putStrLn $ "[Evict] reason=" ++ reason
                      ++ " count=" ++ show (length evicted)
                      ++ " churn=" ++ show churnN'
                      ++ " sample=" ++ take 8 (uuidToString (fst (head evicted)))
                      ++ " frame=" ++ show curFrame
                      ++ " atlasV%=" ++ show vRatioPct
            writeIORef evictedRecentlyRef recent'
          else do
            -- Per-UUID baseline (opt-out): verbatim original behavior.
            recent' <- foldM (\m (uuid, lastSeen) -> do
              let ageFrames = curFrame - lastSeen
                  churnDelta = case Map.lookup uuid m of
                    Just prevEvictFrame
                      | curFrame >= prevEvictFrame
                      , curFrame - prevEvictFrame < 120
                        -> Just (curFrame - prevEvictFrame)
                    _ -> Nothing
              putStrLn $ "[Evict] reason=" ++ reason
                      ++ " uuid=" ++ take 8 (uuidToString uuid)
                      ++ " lastSeen=" ++ show lastSeen
                      ++ " ageFrames=" ++ show ageFrames
                      ++ " frame=" ++ show curFrame
                      ++ " atlasV%=" ++ show vRatioPct
              case churnDelta of
                Just d -> putStrLn $ "[Churn] uuid=" ++ take 8 (uuidToString uuid)
                                  ++ " re-evicted in " ++ show d ++ " frames"
                                  ++ " reason=" ++ reason
                Nothing -> pure ()
              pure (Map.insert uuid curFrame m)
              ) recent evicted
            writeIORef evictedRecentlyRef recent'
        evLgB <- queryPerformanceCounter
        modifyIORef' evEvictLogTkRef (+ (evLgB - evLgA))
  -- [EVICTPROF2]: window-start marker (also covers setRenderFrame/flushTouches).
  -- Wave-A: now an UNCONDITIONAL QPC read (was epNow) — it doubles as the whole-
  -- pass start stamp for the always-on evictPassMs CSV column (paired with the
  -- end stamp at the visHist tail). One extra counter read per even frame; the
  -- [EVICTPROF2] protectMs/totalMs accumulators reuse this same timestamp.
  epTStart <- queryPerformanceCounter
  -- Wave-B tiling: evEvictSweepTk ACCUMULATES across the (up to 3) evictOldest calls
  -- below, so zero it at pass start. (takeEvictionTimers also zeroes it each frame in
  -- main; this is the defensive same-pass reset so the modifyIORef' adds start clean.)
  writeIORef evEvictSweepTkRef 0
  writeIORef evRefitTkRef 0
  writeIORef evEvictLogTkRef 0
  -- EVICTSPLIT: the same defensive same-pass reset. 'takeEvictSplit' zeroes these
  -- every frame in main, but the accumulating counters must start clean within the
  -- pass regardless of who called the take, and evLodCntRef is a WRITE (not an
  -- accumulate) so a throttled pass must report 0 rather than repeat the last
  -- reconcile's numbers.
  when evictSplitOn $ do
    writeIORef evExamNRef 0
    writeIORef evActNRef 0
    writeIORef evLodCntRef (0, 0, 0, 0)
  -- [REENTRY-ATTRIB] clear the per-frame entered-count; the frustum-delta drain
  -- below overwrites it with IntSet.size {entered} on a walk frame, so freeze /
  -- no-walk frames correctly report 0 re-entries.
  when reentryAttribOn $ writeIORef reentryEnteredNRef 0
  -- Phase B LRU: end-of-frame mesh-cache touch flush + eviction
  -- triggers. Touch flush MUST precede eviction so this frame's
  -- accesses count against future "oldest" picks. setRenderFrame
  -- syncs the cache's view of the render counter for the same
  -- reason — evictOldest's min-age gate uses it.
  setRenderFrame meshCache (fromIntegral frameCount)
  flushTouches  meshCache (fromIntegral frameCount)
  -- Phase B refinement (post-blink): minAgeFrames=60 protects
  -- entries touched within the last second from eviction even
  -- under atlas pressure; batch shrunk 256→128 to soften
  -- amplitude when min-age gate still admits visibles.
  let evictMinAge = 60 :: Word64
  -- Phase B refinement (visibility-aware): read the set
  -- populated by the previous frame's render-iter and pass
  -- it as an explicit protect-list to evictOldest. Reset
  -- AFTER both eviction triggers so this frame's render-iter
  -- can repopulate it for the next frame's eviction pass.
  -- Phase C iter-1b Candidate D: visSet = union of
  -- current-frame visible-mesh-set AND last K=30 frames'
  -- visible-sets. Bounds camera-rotation re-enter ghosting.
  -- STAMP (lane B rung 2): on the STAMP arm the ref holds only the per-draw (W3) writers; passTopVis ships it to
  -- the engine window once and returns the value the legacy algebra would see (see Viewer.Frame.Stamp).
  curVis_ <- ST.passTopVis visHistoryK visibleThisFrameRef
  history_ <- readIORef visibleHistoryRef
  -- INCREMENTAL visSet (OPENGIRL_EVICT_INCR, default-ON): 'Set.unions history_' — an 8-way
  -- union of large trees at a dense crowd — is replaced by a single read of the ref-count-
  -- maintained history union ('visHistUnionRef', updated by the FIFO {enter,leave} delta at
  -- the pass-end push below). curVis_ is still unioned FRESH so visSet ALWAYS covers this
  -- frame's exact drawn set (the superset-safety guarantee: a stale cache can only OVER-
  -- include, never drop a visible mesh). =0 restores the full Set.unions (set-identical A/B).
  -- [PROTECT-MARGIN] free rider (design §7): bracket the union force alone so
  -- visSetMs can be split into visUnionMs (this) vs visRestMs (the remainder of the
  -- pass-top span: setRenderFrame / flushTouches / selfAttach FFI / distance prep).
  -- Data.Set has strict subtree fields, so forcing the union to WHNF builds the whole
  -- tree — the bracket charges the real cost, not a thunk allocation. Two QPC reads
  -- per even frame; zero reads when OPENGIRL_PROTECT_MARGIN=0.
  -- INCREMENT-1 FIRE-GATE: 'visSet' is now a LAZY pure binding. The IORef reads it
  -- depends on happen eagerly here (so the thunk closes over immutable snapshots, not
  -- over the refs — the pass-end FIFO push at the tail of this function must not be
  -- able to change what this frame's visSet means). The FORCE moved to the gated
  -- protect-assembly site below; on a skipped pass the 9-way union of ~6.2k-element
  -- ByteString-keyed trees is never built at all.
  --   Retention note: on a skipped pass the thunk holds 'curVis_' + 'history_' to the
  --   end of the pass. Both are already reachable from visibleThisFrameRef /
  --   visibleHistoryRef; the only extra is the one history head dropped by this
  --   frame's push, i.e. <=1 set for <=1 frame. Negligible, and it dies with the pass.
  cachedHistUnion <- if evictIncrEnabled then readIORef visHistUnionRef else pure Set.empty
  -- VISWIN (OPENGIRL_EVICT_VISWIN, default-ON): read the sliding-window aggregate instead
  -- of re-associating 'Set.unions history_' from scratch. Reading the IORef is O(1) and
  -- the aggregate itself is a THUNK, so a pass whose gated force never happens still pays
  -- nothing (the Blue Moon polarity that killed the ref-count lane -- see the VISWIN block
  -- comment). The length test is the structural guard: single-writer state should always
  -- agree, and a disagreement falls back to the from-scratch union rather than trusting a
  -- cache that does not describe this window.
  vwNow <- if visWinEnabled && not evictIncrEnabled
             then Just <$> readIORef visWinRef
             else pure Nothing
  let visWinCovers = case vwNow of
                       Just vw -> vwLen vw == Seq.length history_
                       Nothing -> False
      histUnionScratch = Set.unions history_
      histUnion = case vwNow of
                    Just vw | visWinCovers -> visWinAgg vw
                    _                      -> histUnionScratch
  case vwNow of
    Just _ | visWinCovers -> modifyIORef' visWinReadsRef (+ 1)
           | otherwise    -> modifyIORef' visWinDesyncRef (+ 1)
    Nothing               -> pure ()
  let visSetLegacy = if evictIncrEnabled
                       then Set.union curVis_ cachedHistUnion
                       else Set.union curVis_ histUnion
  -- STAMP: the legacy value (STAMP off / oracle: compared EPS=0 against the engine), else a lazy engine read.
  visSet <- ST.visSetFor frameCount visSetLegacy
  -- Gate OFF (OPENGIRL_EVICT_FIREGATE=0) = the byte-identical A/B baseline arm: force
  -- here, at pass top, exactly as before. [PROTECT-MARGIN]'s visUnionMs follows the
  -- force to whichever site actually pays for it, so the F1 falsifier reads correctly
  -- in BOTH arms.
  pmVuA <- pmNow
  unless (evictFireGateOn || ST.stampSkipLegacyVis) $ Set.size visSet `seq` pure ()
  pmVuB <- pmNow
  writeIORef evVisUnionTkRef $! (pmVuB - pmVuA)
  -- Session-42 TAM Warm-tier S3 (Step 5): self-avatar always-Hot
  -- exception. Per design memo §5 "Self-avatar exception — REQUIRED
  -- for any combination": self-attachments render every frame in
  -- 1st + 3rd person; demote-promote on them = visible body-part
  -- flicker. Pull the cached attachment mesh-UUIDs for the SELF
  -- avatar (ucAgentId) and add them to the protect-set so
  -- evictOldest skips them as candidates regardless of age /
  -- distance / pressure. O(k) where k = self-attachment count
  -- (~10-30 typical). Empty set pre-snapshot (first frames after
  -- login) — that's fine; the LRU age gate alone protects fresh
  -- entries.
  selfAttachProtect <- getAvatarAttachmentMeshIds attachCache (ucAgentId udpCfg)
  ESR.attach selfAttachProtect -- push on change; never per-candidate
  -- Phase B refinement (distance-aware): camera-spin would
  -- evict off-frustum meshes that re-enter view on rotation,
  -- producing visible ghosting while HTTP+decode+upload
  -- catches up. Extend the protect-set to include any scene
  -- object whose position is within radius of the AVATAR
  -- (not camera): in 3rd-person the camera orbits the
  -- avatar, so a camera-centred sphere shifts every spin
  -- frame and objects on the orbit-far-side flip in/out
  -- of protection. Avatar-centred is stable across orbit.
  -- Radius 200m covers DD up to 200 + orbit-dist, generous
  -- but still leaves headroom outside-DD entries evictable.
  -- Falls back to camera position when myAvatar is Nothing
  -- (pre-login / scene not yet populated). Lazy let; forced
  -- only inside a firing trigger body.
  -- PROTECT-COLLAPSE FIX (2026-06-01): center distanceProtect on BOTH the avatar
  -- AND the live camera (prevSlCx/y/z), protecting any mesh near EITHER. A 10h soak
  -- showed distanceProtect collapse to ~1 (eviction then cleared the near set →
  -- buildings vanished, with the pump unable to reload): the self-avatar object's
  -- position went STALE over the long soak while the live camera stayed correct
  -- (sceneGetNearbyObjects uses prevSlC and reliably found the 1408 nearby). The old
  -- code centered ONLY on the avatar (falling back to camera only when myAvatar was
  -- Nothing) — so a stale-but-present avatar (myAvatar = Just at a frozen position)
  -- collapsed the protect set. Union with the camera makes that impossible: the
  -- camera half always covers the genuinely-near meshes. Radius stays 1.2 * drawDist
  -- so meshes beyond it (of BOTH centers) remain evictable — no protect-superset
  -- deadlock (the camera and avatar are co-located in 3rd person, so the union is
  -- ~one sphere there; it only widens when they genuinely diverge).
  let (!avX, !avY, !avZ) = case myAvatar of
        Just av -> (soPosX av, soPosY av, soPosZ av)
        Nothing -> (prevSlCx, prevSlCy, prevSlCz)
      !camX = prevSlCx; !camY = prevSlCy; !camZ = prevSlCz
      -- 2026-06-02 FRUSTUM-RESIDENCY REDESIGN: this distance sphere is now only a
      -- SMALL all-direction close-range FLOOR (residencyFloorM, default 20m). The
      -- PRIMARY near-protection moved to 'frustumProtect' below (view-cone, any
      -- distance up to drawDist). The old radius (Session-30 V1.5: max 30, 1.2*drawDist
      -- = 153m at DD=128) kept the WHOLE 360° draw-distance ball HOT → ~3300 meshes
      -- resident → 1GB device atlas overflow → eviction thrash + black/garbage. With
      -- frustumProtect covering what's actually in view, only this small floor is
      -- needed for fast-spin close-range safety. SUPERSEDES the module-header
      -- "bit-exact 1.2*drawDist" landmine (a port-fidelity constraint, not a bar on
      -- this intentional yeuph-approved redesign). Env safety valve:
      -- OPENGIRL_RESIDENCY_FLOOR_M=200 restores the old sphere without a rebuild.
      !distanceProtectRadius = max 1.0 residencyFloorM :: Float
      !distanceProtectRadiusSq = distanceProtectRadius * distanceProtectRadius
      nearViewer !sx !sy !sz =
        let dax = sx - avX;  day' = sy - avY;  daz = sz - avZ
            dcx = sx - camX; dcy  = sy - camY; dcz = sz - camZ
        in dax*dax + day'*day' + daz*daz <= distanceProtectRadiusSq
           || dcx*dcx + dcy*dcy + dcz*dcz <= distanceProtectRadiusSq
  -- Wave-A always-on distProtMs (30fps rung 1) + PROTECT-SHARD (2026-07-03): the
  -- distanceProtect near-floor set. With OPENGIRL_PROTECT_SHARD on (default) the O(~20k)
  -- nearViewer scan is spread over 'distProtSlices' even-frame slices with a persistent
  -- cursor; the CONSUMED set is always union(last-complete, accumulated-so-far) — a
  -- grow-then-swap SUPERSET (never under-includes; see the distProt* CAF section). A big
  -- single-frame objectsRaw DROP (TP region-clear) forces a full synchronous scan. =0
  -- restores the full scan every even frame. evDpA/evDpB time whatever path runs (the
  -- slice scan is the real per-frame cost now; 'fullProtect' below reuses the forced Set).
  evDpA <- queryPerformanceCounter
  -- Wave-B tiling: visSetMs = pass-top → distProt-start span (setRenderFrame/
  -- flushTouches/visSet ∪ K8-history / selfAttach fetch / distance-prep). visSet is
  -- strict by construction (Data.Set strict-field tree, bang-bound above) so no extra
  -- force is needed. Reuses epTStart + evDpA — no new QPC read.
  writeIORef evVisSetTkRef $! (evDpA - epTStart)
  -- ═══════════════════════════════════════════════════════════════════════════════════
  -- DP-RELOCATE rung 2 (2026-09-08) — the distance-protect SET moves engine-side
  --
  -- The shard's SCAN stays here, over the 'objectsRaw' snapshot this pass already holds;
  -- what moves is the SET ALGEBRA AND OWNERSHIP: 'distProtPublishedRef' /
  -- 'distProtAccumRef' become an engine-side sorted-unique pair, the slice's hits cross
  -- ONCE per pass as a flat 16·N buffer, and Haskell gets back a SCALAR.
  --
  -- ⚠ THE PLAN IS WRONG ABOUT THIS RUNG AND THE CORRECTION IS DELIBERATE. Plan §5 rung 2
  -- says the scan "moves to the engine, over the store it already walks". It cannot, and
  -- the two reasons are independent:
  --   (a) POPULATION — 'objectsRaw' is NOT 'SceneObjectManager::_objects'. It is the
  --       Haskell-side CACHED-AND-PATCHED marshal of getNearbyObjects(prevSlC, drawDist)
  --       (nearby roots + child closure, capped, reused while curGen==cGen && camDist2<16;
  --       app/OpenGirl.hs, the five snapshot exits). '_objects' is a strict superset.
  --   (b) POSITION — this predicate is a POSITION test, and position is the one field the
  --       plan's own §3.5 names volatile. Rung 1 folds meshID, immutable for an object's
  --       lifetime, so its live-store read is identical; a live-store POSITION read differs
  --       from the frame-top snapshot on every frame in which anything moved. EPS=0 is
  --       therefore unreachable for an engine-side rescan, by construction.
  -- Shipping LIDs so the engine can re-look-them-up is the third wrong answer: it ADDS a
  -- hash probe per element to delete a field read — the fpfold-cpp measured-negative.
  --
  -- BYTE-IDENTITY, by construction: same population, same order, same slice arithmetic,
  -- same cursor, same predicate on the same bits, same VALUES (Haskell still computes
  -- them). 'Data.Set' semantics make input order irrelevant to the value, so the engine's
  -- sort+unique+merge IS the set the @foldl' Set.insert@ built. What disappears is the
  -- @Set.insert@ per hit, @Set.union accum partial@, @Set.union published accum'@ (a fresh
  -- superset every even frame), and the two cross-frame boxed-'Set' GC roots.
  --
  -- PIN_RENDER; the engine merges are FREE (POD in, POD out, no lock, no thunk domain).
  -- PIN_SEQ(protect) is UNCHANGED: accumulate in slice order under the same cursor,
  -- swap at the same boundary, consume the same grow-then-swap SUPERSET.
  -- ⛔ SUPERSET SAFETY is preserved exactly — the engine returns published ∪ accum, never
  -- accum alone, so the set can only over-protect during the window (see the shard's own
  -- landmine note above). Under-inclusion here is the evict-a-visible-mesh class.
  -- ═══════════════════════════════════════════════════════════════════════════════════
  distanceProtect <-
    if PS.dpRelocateOn then dpRelocatedShard objectsRaw nearViewer else
    if not distProtShardOn
      then do
        let !fullScan = Set.fromList
              [ mid
              | so <- Map.elems objectsRaw
              , Just mid <- [soMeshID so]
              , nearViewer (soPosX so) (soPosY so) (soPosZ so) ]
        Set.size fullScan `seq` pure ()
        PS.dpNoteChunk (Map.size objectsRaw)
        pure fullScan
      else do
        cursor    <- readIORef distProtCursorRef
        accum     <- readIORef distProtAccumRef
        published <- readIORef distProtPublishedRef
        lastN     <- readIORef distProtLastNRef
        let !curN     = Map.size objectsRaw
            -- TP region-clear = a >25% single-frame drop in the object count. lastN<0 is
            -- the cold bootstrap (force the first scan so 'published' starts complete).
            tpCleared = lastN >= 0 && curN * 4 < lastN * 3
            forceFull = lastN < 0 || tpCleared
        writeIORef distProtLastNRef curN
        if forceFull
          then do
            let !fullScan = Set.fromList
                  [ mid
                  | so <- Map.elems objectsRaw
                  , Just mid <- [soMeshID so]
                  , nearViewer (soPosX so) (soPosY so) (soPosZ so) ]
            Set.size fullScan `seq` pure ()
            PS.dpNoteChunk curN
            when evictSplitOn $ modifyIORef' evExamNRef (+ curN)   -- EVICTSPLIT: full-scan path
            writeIORef distProtPublishedRef fullScan
            writeIORef distProtAccumRef Set.empty
            writeIORef distProtCursorRef 0
            pure fullScan
          else do
            -- Slice 'cursor' of objectsRaw (mirrors the collect-shard take/drop). STRICT:
            -- foldl' + strict Set.insert; the partial + consumed sets are forced before use.
            let !elemsAll = Map.elems objectsRaw
                !chunkSz  = max 1 ((curN + distProtSlices - 1) `div` distProtSlices)
                slice     = take chunkSz (drop (cursor * chunkSz) elemsAll)
                !partial  = foldl'
                  (\ !a so -> case soMeshID so of
                     Just mid | nearViewer (soPosX so) (soPosY so) (soPosZ so)
                                -> Set.insert mid a
                     _          -> a)
                  Set.empty slice
                !accum'   = Set.union accum partial
                -- Grow-then-swap SUPERSET consumed this frame (never under-includes the
                -- last complete set). At the last slice, swap published := accum'.
                --
                -- ═══ E1S T-2: this union is LAZY under OPENGIRL_EVICTGATE ═══
                -- Its only per-frame consumer is 'fullProtect' (:3460), which is ALREADY a
                -- deliberate lazy binding whose own in-source note records that its
                -- consumers run on 14.2 % of even frames. Forcing a multi-thousand-element
                -- union here, every even frame, for a consumer absent on ~86 % of them, is
                -- the same shape increment-1 and GRACEGATE already deleted twice. Exact
                -- laziness: same expression, same inputs, same frame, same thread — on a
                -- pass where a consumer forces it the set is bit-identical, and on a pass
                -- where none does it was never observed. Mispredict is structurally
                -- harmless (H2): 'fullProtect' is still a thunk at every call site.
                --   ⛔ ALL SHARD STATE STAYS EAGER above ('partial', 'accum'', and the four
                --   IORef writes below). The cursor advance is the shard's CORRECTNESS, not
                --   its cost; only the final superset union defers.
                consumed  = if evictGateNegCtlOn && not (Set.null (Set.union published accum'))
                              then Set.deleteMax (Set.union published accum')  -- NEGCTL
                              else Set.union published accum'
            unless evictGateOn $ Set.size consumed `seq` pure ()
            -- E1S O1a: eager companion, built HERE from the same values, BEFORE the four
            -- IORef writes below advance the shard. Diffed at the force site.
            -- Cadence on the PASS counter (see the O1b note): the pass is mod-2 gated, so
            -- an odd frameCount period only lands every 2P frames. 89 is prime.
            -- EVICTSPLIT: objects the shard slice actually visited this pass. Computed
            -- arithmetically from cursor/chunk so no list spine is forced for a counter.
            when evictSplitOn $
              modifyIORef' evExamNRef (+ max 0 (min chunkSz (curN - cursor * chunkSz)))
            -- rung 2 per-frame regressor, opt-out arm. Same arithmetic as the EVICTSPLIT
            -- counter above and identically defined to the relocated arm's, so
            -- 'distProtMs ~ dpChunkN' is comparable ACROSS arms. Unconditional (not
            -- evictSplitOn-gated): a regressor that only exists under a diagnostic flag
            -- cannot be fitted on the clean-perf legs that decide the rung.
            PS.dpNoteChunk (max 0 (min chunkSz (curN - cursor * chunkSz)))
            dpFires <- atomicModifyIORef' evDpFireNRef (\n -> (n + 1, n + 1))
            if dpFires `mod` 89 == 0
              then do
                let !eagerDp = Set.union published accum'
                writeIORef evDpOracleEagerRef (Just eagerDp)
              else writeIORef evDpOracleEagerRef Nothing
            if cursor >= distProtSlices - 1
              then do
                writeIORef distProtPublishedRef accum'
                writeIORef distProtAccumRef Set.empty
                writeIORef distProtCursorRef 0
              else do
                writeIORef distProtAccumRef accum'
                writeIORef distProtCursorRef (cursor + 1)
            pure consumed
  -- DP-RELOCATE rung 2: the SCALAR. Replaces every @Set.size distanceProtect@ on the
  -- telemetry lines, so none of them forces the materialiser thunk. Read here, once,
  -- immediately after the shard advanced — the engine's frozen consumed set for this
  -- pass. 0 (unused) on the opt-out arm, where the prints keep using @Set.size@.
  dpSizeN <- if PS.dpRelocateOn then PS.dpEngineSize else pure 0
  let dpSizeOf = if PS.dpRelocateOn then dpSizeN else Set.size distanceProtect
  -- rung 2 per-frame regressor: |consumed| this pass. On the relocated arm this is the
  -- free engine scalar. On the OPT-OUT arm it is deliberately NOT written here -- reading
  -- 'Set.size distanceProtect' would force the consumed set on every pass and defeat the
  -- E1S lazy gate the baseline arm is supposed to reproduce. It is written instead inside
  -- the existing 'when wantDist' force below, where the size is already computed, and
  -- left at the -1 sentinel on passes that never forced it. Fit within arm only.
  when PS.dpRelocateOn $ PS.dpNoteSize dpSizeN
  evDpB <- queryPerformanceCounter
  writeIORef evDistProtTkRef $! (evDpB - evDpA)
  -- FRUSTFFISPLIT (2026-08-18, prereg _FRUSTFFISPLIT_PREREG_2026-08-18.md): arm the
  -- boundary chain for THIS pass. Every boundary starts UNSET (0); the fold at
  -- 'evFrEnd' carries the previous boundary forward through any region this frame's
  -- control-flow path skipped, so a skipped leaf reads exactly 0 rather than a
  -- negative span or a stolen one. Nothing here forces a thunk.
  frsCyc0 <- fsCycles
  frsArm
  -- F4-v3 (iter N+1, supersedes F4-v2): cursor-hover
  -- auto-extends protect via persistent IORef
  -- (lastHoverProtectRef), decoupled from the sticky-debounce
  -- 6-frame budget. F4-v2 read getHoverStickyMesh, which
  -- timed out before the K=30 eviction cycle could complete
  -- under intermittent picks (32ms readback latency). The
  -- persistent ref refreshes on every successful hover-pick
  -- and holds the mesh in protect for 30 frames after the
  -- last refresh — comfortably outlasting K=30 so the
  -- cursor-target mesh stays evict-protected across the
  -- intermittent-pick gap windows. Naturally stales (empty
  -- set) after 30 frames of no pick — e.g. annotation mode
  -- toggled off, or cursor moved off scene.
  hoverProtect <- do
    persistent <- readIORef lastHoverProtectRef
    return $ case persistent of
      Just (mid, lastF)
        | frameCount - lastF <= 30 -> Set.singleton mid
      _ -> Set.empty
  -- Frustum-aware residency (2026-06-02): the PRIMARY near-protection. Keep HOT
  -- only meshes whose owning object is inside the view frustum (+ marginScale
  -- hysteresis), via the engine's exact draw-cull math (engineQueryFrustumMembership
  -- returns in-frustum localIds, mapped to mesh UUIDs through objectsRaw).
  -- Off-frustum meshes fall through to the warm host tier (promote-on-turn). This
  -- replaces the old 360° distance sphere as the near set; 'distanceProtect' above
  -- is now only a small close-range floor. Render-thread only (eviction runs here).
  (fpHs, fpRebuilt) <- do
    (lastQF, cachedFP) <- readIORef frustumQueryCacheRef
    -- FP-RELOCATE rung 1: the two A2-lane @Set.null cachedFP@ tests below ask "is the
    -- frustum query still cold?". Under relocation the authoritative answer is the
    -- engine's own member count, so read it once here (one unsafe scalar ccall) and use
    -- the number in both places. On the opt-out arm this is @Set.size@ on an
    -- already-forced Set — O(1), same answer, byte-identical.
    fpSizeCached <- if fpRelocateOn then fpEngineSize else pure (Set.size cachedFP)
    fsMark frsHovRef                                   -- FRUSTFFISPLIT leaf 1 edge
    if frustSelfSchedEnabled
      then do
        -- ===== STAGE B THE B-FLIP (OPENGIRL_FRUST_SELF_SCHED, default-ON) =====
        -- The engine self-schedules AND runs the membership walk itself (add-to-graph,
        -- engine_query_frustum_membership_delta semantics) on its own eps-gate cadence, and
        -- bumps a query-generation counter. Haskell runs NO eps-gate, NO camera marshal, NO
        -- query ccall — it DRAINS the engine-staged {entered,left} whenever the gen advanced
        -- since its last drain (a walk ran = a query frame), and FREEZES (reuses the cached
        -- fp + the frozen LID set, zero side effects) otherwise — the exact per-query freeze
        -- semantics of the A2 throttle/eps path. genNow>genPrev+1 => a walk was missed (the
        -- engine may walk on an odd frame, or across an eviction-skip; eviction runs every-even
        -- while the engine walks on cache-miss frames) => rebuild-from-full self-heal that drain.
        -- The tail below MIRRORS the A2 else-branch tail (fp derive + frTex + caches + timing +
        -- drift oracle) — kept a self-contained copy so the flag-OFF A2 path stays byte-
        -- identical; the eps-baseline write is OMITTED (the engine owns scheduling now, so the
        -- Haskell eps baseline + its camera marshal are dead — that death IS the transport-zero
        -- win). Any change to the A2 tail MUST be mirrored here.
        genNow  <- c_engine_frustum_sched_query_gen
        genPrev <- readIORef frustSelfSchedGenRef
        -- FRUSTFFISPLIT leaf 2 edge: the due-decision ends here. On the FREEZE
        -- branch below nothing else runs, so leaves 3-7 stay UNSET (0) and leaf 8
        -- spans this tick to evFrEnd -- which is exactly what the freeze costs.
        fsMark frsGateRef
        frsAddCalls 1                                  -- the sched-gen ccall
        if genNow == genPrev
          then pure (cachedFP, False)   -- no walk since last drain => freeze (== A2 throttle-freeze)
          else do
            frsNotePath 1                              -- B-flip DRAIN path
            writeIORef frustSelfSchedGenRef genNow
            epFrFfiA <- fsNow
            -- Drain the engine {entered,left,status} (bounded memcpy; unsafe ccalls). Paired
            -- 1:1 with the engine's self-scheduled walk (the gen advance we observed above).
            -- The drain moved VERBATIM into 'Viewer.Frame.FrustSplit.frsDrain'
            -- (bounded memcpy; the same three unsafe ccalls and two peekArrays, in
            -- the same order, on this thread), where it also records the FFI-PROPER
            -- vs MARSHAL split that is this rung's central question. Those two are
            -- CHILDREN of leaf 3 and are never summed into the eight leaves.
            (deltaEnt, deltaLeft, fullResync) <- frsDrain
            epFrDrainB <- fsNow
            frsSetBoundary frsDrainRef epFrDrainB              -- leaf 3 edge
            -- The engine owns the periodic full-fill cadence (design section 3): last_full=1
            -- on every frFullEvery-th self-scheduled walk + cold start. A full frame reads the
            -- full member set (a COPY of g_frustumPrev — NO ccall walk) for the rebuild-from-
            -- full self-heal + the frMembDrift oracle ground truth.
            lastFull   <- c_engine_frustum_sched_last_full
            frsAddCalls 1
            prevLidSet <- readIORef frustumLidsSetRef
            let !missedWalk = genNow > genPrev + 1
                !isFullFrame = lastFull /= 0 || fullResync || IntSet.null prevLidSet || missedWalk
            -- Likewise the periodic full-member read moved to
            -- 'FrustSplit.frsReadMembers', which returns the OUTER two ticks so
            -- 'frPeekMs' keeps its exact prior meaning (tA -> tB = call + peek) and
            -- the [EVICTPROF2] lane is unchanged; the child split only SUBDIVIDES
            -- that same span.
            (fullMembers, frPeekMs) <-
              if isFullFrame
                then do (ms, tMA, tMB) <- frsReadMembers
                        pure (ms, epTicksToMs tMA tMB)
                else pure ([], 0)
            fsMark frsMembRef                                  -- leaf 4 edge
            let !enteredIS  = IntSet.fromList (map fromIntegral deltaEnt)
                !leftIS     = IntSet.fromList (map fromIntegral deltaLeft)
                !fullLidSet = IntSet.fromList (map fromIntegral fullMembers)  -- meaningful iff isFullFrame
                !newLidSet  = if isFullFrame
                                then fullLidSet
                                else (prevLidSet `IntSet.difference` leftIS) `IntSet.union` enteredIS
            writeIORef frustumLidsSetRef newLidSet
            -- [REENTRY-ATTRIB] tap the EXISTING {entered} delta (no extra walk).
            when reentryAttribOn $ writeIORef reentryEnteredNRef (IntSet.size enteredIS)
            -- M46 R0 [FILL-LAG], PIN_RENDER: stamp the SAME already-drained
            -- entered delta.  No second frustum/scene walk and no publication.
            -- E-2: not while its only consumer (R0) is off ('FS.vfStampDead').
            when (VF.vramFillLagEnabled && not FS.vfStampDead) $
              VF.noteVramFillEntered frameCount enteredIS
            -- FRUST-GRACE: stamp left LIDs warm + enqueue entered LIDs for staged
            -- re-promotion (same {entered,left} delta; no extra walk). No-op when off.
            -- E-2: under 'FS.frustSetsActive' the reconcile's query comes from the one fold
            -- in 'FS.fpDeriveAtQuerySets' below (leaf 6, still before the reconcile).
            noteFrustGraceDelta (not FS.frustSetsActive) frameCount enteredIS leftIS
            let !frustumLidsForFold = map fromIntegral (IntSet.toList newLidSet)
                -- drift oracle inputs only on a CLEAN periodic full frame (engine last_full;
                -- no resync / cold / missed walk), mirroring A2's mOracle gate exactly.
                mOracle = if isFullFrame && not fullResync && not missedWalk && not (IntSet.null prevLidSet)
                            then Just (prevLidSet, enteredIS, leftIS, fullLidSet, fullMembers)
                            else Nothing
                !frCallMs = epTicksToMs epFrFfiA epFrDrainB   -- drain-only (transport-zero: no walk)
            epFrFfiB <- fsNow
            frsSetBoundary frsSetRef epFrFfiB                  -- leaf 5 edge
            -- ---- shared tail (mirror of the A2 else-branch tail below; eps-baseline OMITTED) ----
            -- [LPSPINE] ONE objectsRaw traversal feeds all three derivations. 'inFrustumRows'
            -- is transient; 'inFrustumSObjs' and 'fp' are element-for-element and order-for-
            -- order what they were before this restructure (same lids, same lookup, same
            -- soMeshID, same order), and 'frustumLidsMids' is the paired list the cache now
            -- holds. Building 'fp' FROM the paired list is what makes
            -- "fp == the set of these lids' query-time mesh ids" true by construction rather
            -- than by two agreeing folds.
            -- A13 rung 2: built only when a reader is live ('frustFoldLive'); [] on the default arm.
            let !inFrustumRows =
                  if frustFoldLive
                    then [ (lid, Map.lookup lid objectsRaw) | lid <- frustumLidsForFold ]
                    else []
                !inFrustumSObjs = [ so | (_, Just so) <- inFrustumRows ]
                !frustumLidsMids =
                  [ (lid, m) | (lid, mso) <- inFrustumRows, let !m = mso >>= soMeshID ]
            -- ═══ FP-RELOCATE rung 1 (2026-09-08): the residency set is ENGINE-OWNED ═══
            -- Was: @!fp = Set.fromList [mid | (_, Just mid) <- frustumLidsMids]@ + a force.
            -- Now the engine folds ITS in-frustum LID set over ITS store and KEEPS the
            -- result; 'fp' is 'Set.empty' on this arm and only 'fpSizeQ' crosses. The
            -- adjacency invariant below is preserved: this call sits exactly where the
            -- fold did, between 'frustumLidsMids' and the two cache writes.
            -- E-2 FRUSTSETS: the same call site, one engine fold feeding fp AND the reconcile query.
            (fp, fpSizeQ) <-
              if FS.frustSetsActive
                then FS.fpDeriveAtQuerySets frameCount (VF.vramFillLagEnabled && FS.vfStampDead)
                       evStageFpDriftRef evStageFpCmpRef frustumLidsMids
                else fpDeriveAtQuery evStageFpDriftRef evStageFpCmpRef frustumLidsMids
            epFrFpB <- fsNow
            -- leaf 6 edge + the O(1) working-set counter. 'fpSizeQ' is the engine's own
            -- unique-member count (or 'Set.size fp' on the opt-out arm), so this still
            -- reads a number that already exists -- it forces nothing new.
            frsNoteFp epFrFpB fpSizeQ
            qc <- readIORef frustTexQueryCountRef
            writeIORef frustTexQueryCountRef (qc + 1)
            (texRebuilt, texFull) <-
              if qc `mod` frustTexEvery == 0 && FS.frTexRelocateOn
                then do
                  -- FRTEX-RELOCATE rung 5 (2026-09-09): the engine builds the set from
                  -- the same in-frustum LID vector; the Haskell full/delta/roll rebuild
                  -- below is the opt-out arm (OPENGIRL_FRTEX_RELOCATE=0). The
                  -- contribution/ref-count maps are NOT maintained on this arm (they only
                  -- feed the delta arm and the [FILL] R0 observer, gated off here).
                  rebN <- readIORef frustTexRebuildCountRef
                  writeIORef frustTexRebuildCountRef (rebN + 1)
                  !nEng <- FS.frTexEngineBuild
                  eSet <- FS.frTexEngineMembers nEng
                  when FS.frTexRelocOracleOn $ do
                    let curLidsO = [ soLocalID so | so <- inFrustumSObjs ]
                    (texOfO, _) <- prepareReferencedTexOf efiObjectsRawGen curLidsO efiMatTextures
                    let !hsSet = Set.fromList [ u | so <- inFrustumSObjs, u <- texOfO so ]
                        !engOnly = Set.size (Set.difference eSet hsSet)
                        !hsOnly  = Set.size (Set.difference hsSet eSet)
                        !dFt = engOnly + hsOnly
                    modifyIORef' evStageFrTexDriftRef (+ dFt)
                    modifyIORef' evStageFrTexEngOnlyRef (+ engOnly)
                    modifyIORef' evStageFrTexHsOnlyRef (+ hsOnly)
                    modifyIORef' evStageFrTexCmpRef (+ 1)
                  Set.size eSet `seq` writeIORef frustTexCacheRef eSet
                  setTextureCacheInFrustumSet meTextureCache eSet
                  when evictProfile2On $ modifyIORef' epFrTexFullRef (+ 1)
                  pure (True, True)
              else if qc `mod` frustTexEvery == 0
                then do
                  let !curMap = Map.fromList [ (soLocalID so, so) | so <- inFrustumSObjs ]
                  rebN <- readIORef frustTexRebuildCountRef
                  writeIORef frustTexRebuildCountRef (rebN + 1)
                  prevContrib <- readIORef frustTexContribRef
                  prevRC      <- readIORef frustTexRefCountRef
                  let curLids  = Map.keysSet curMap
                      prevLids = Map.keysSet prevContrib
                      haveBaseline = not (Map.null prevContrib)
                      enteredS = curLids `Set.difference` prevLids
                      turnover = Set.size enteredS
                               + Set.size (prevLids `Set.difference` curLids)
                      -- FRTEXFULL (2026-08-19): OFF by default -- replaced by the rolling
                      -- shard below (Viewer.Frame.FrTexRoll). Restored by
                      -- OPENGIRL_FRTEX_PERIODIC_FULL=1 (legacy A/B arm), =2 (oracle arm),
                      -- and by the blindness interlock. 'turnoverFull' is untouched.
                      periodicFull = FR.frTexPeriodicFullOn
                                     && rebN `mod` frustTexFullEvery == 0
                      turnoverFull = turnover * 2 > Map.size curMap
                      doFull = not frustTexDeltaEnabled || not haveBaseline
                             || periodicFull || turnoverFull
                  -- M1 ARRIVAL LANE (2026-07-31). MUST run BEFORE prepareReferencedTexOf:
                  -- every stored stamp has to be at-or-older-than the contribution stored
                  -- beside it, else a stamp newer than its contribution pins the staleness
                  -- forever (see Viewer.Frame.CollectArrivals, "ORDERING DISCIPLINE").
                  -- On a doFull rebuild the cap is lifted: every contribution is recaptured
                  -- anyway, so every found lid must come out of this with a fresh stamp.
                  prevStamps <- readIORef frustTexStampRef
                  arrScan <- CA.scanArrivals prevStamps enteredS (Set.toAscList curLids)
                               (if doFull then 0 else CA.collectArrivalCap)
                  -- FRTEXFULL (2026-08-19) -- THE ROLLING RECONCILE. ~1/frustTexFullEvery of
                  -- the PERSISTING lids are force-rescanned on EVERY rebuild, instead of ALL
                  -- of them on one rebuild in eight. Same denominator => the staleness bound
                  -- is bit-for-bit the one periodicFull gave; the 55-106ms uninterruptible
                  -- block on hs-render is gone. Fed through 'arrChanged' so it inherits
                  -- frustTexDeltaApplyC's defensive (changed n cur n prev) intersection and
                  -- its decrement-then-increment discipline with no new apply-side code.
                  -- Computed UNCONDITIONALLY (not gated on doFull) so that on the oracle arm
                  -- the drift compare's delta CONTAINS the shard -- the oracle then validates
                  -- the set the default arm actually publishes, not one nobody runs.
                  let !rollShard = FR.frTexRollShard rebN frustTexFullEvery curLids prevLids
                      !arrChanged = Set.union (CA.asChanged arrScan) rollShard
                      changedLids = if doFull
                                      then Set.toList curLids
                                      else Set.toAscList (Set.union enteredS arrChanged)
                  FR.frTexNoteRoll (Set.size rollShard)
                  -- FIX A (2026-08-01): the stamp COMMIT moved BELOW the reader
                  -- selection so it can be gated on the reader's provenance. The
                  -- ordering discipline constrains the stamp READ (above, before the
                  -- asset rows are read) — not the write.
                  (texOf, readerSighted) <- prepareReferencedTexOf efiObjectsRawGen
                                              changedLids efiMatTextures
                  commitFrTexStamps readerSighted (CA.asStamps arrScan)
                    (length changedLids)
                  if doFull
                    then do
                      let !fContrib = Map.map texOf curMap
                          !fRC = Map.fromListWith (+) [ (u, 1 :: Int) | us <- Map.elems fContrib, u <- us ]
                          !fSet = Map.keysSet fRC
                      when (evictProfile2On && s4FoldsEnabled && periodicFull) $ do
                        let !boxedSet = Set.fromList
                              [ u | so <- Map.elems curMap
                                  , u <- boxedReferencedTexOf efiMatTextures so ]
                        modifyIORef' epS4SetDriftRef
                          (+ (Set.size (Set.difference fSet boxedSet)
                              + Set.size (Set.difference boxedSet fSet)))
                      when (evictProfile2On && frustTexDeltaEnabled && haveBaseline
                            && periodicFull && not turnoverFull) $ do
                        let (dSet, _, _) = frustTexDeltaApplyC arrChanged prevContrib prevRC
                                             curMap texOf
                        modifyIORef' epFrTexDriftRef
                          (+ (Set.size (Set.difference dSet fSet) + Set.size (Set.difference fSet dSet)))
                      Set.size fSet `seq` writeIORef frustTexCacheRef fSet
                      writeIORef frustTexContribRef fContrib
                      writeIORef frustTexRefCountRef fRC
                      setTextureCacheInFrustumSet meTextureCache fSet
                      when evictProfile2On $ modifyIORef' epFrTexFullRef (+ 1)
                    else do
                      let (dSet, dRC, dContrib) =
                            frustTexDeltaApplyC arrChanged prevContrib prevRC curMap texOf
                      Set.size dSet   `seq` writeIORef frustTexCacheRef dSet
                      Map.size dRC    `seq` writeIORef frustTexRefCountRef dRC
                      Map.size dContrib `seq` writeIORef frustTexContribRef dContrib
                      setTextureCacheInFrustumSet meTextureCache dSet
                      when evictProfile2On $ modifyIORef' epFrTexDeltaRef (+ 1)
                  pure (True, doFull)
                else do
                  cachedTex <- readIORef frustTexCacheRef
                  setTextureCacheInFrustumSet meTextureCache cachedTex
                  pure (False, False)
            epFrTexB <- fsNow
            frsSetBoundary frsTexRef epFrTexB                  -- leaf 7 edge
            -- [LPSPINE] these two writes are ADJACENT and UNCONDITIONAL, and 'fp' was built
            -- FROM 'frustumLidsMids' above. That adjacency IS the invariant the reconcile
            -- short-circuit rests on — do not separate them, and do not make either
            -- conditional.
            writeIORef frustumQueryCacheRef (frameCount, fp)
            writeIORef frustumLidsCacheRef frustumLidsMids
            when evictProfile2On $ do
              let !frTexSpanMs = epTicksToMs epFrFpB epFrTexB
              modifyIORef' epFrFfiRef (+ epTicksToMs epFrFfiA epFrFfiB)
              modifyIORef' epFrFpRef  (+ epTicksToMs epFrFfiB epFrFpB)
              modifyIORef' epFrTexRef (+ frTexSpanMs)
              -- transport-zero under the B-flip: frCall = the drains only, frPeek = the members
              -- read on full frames (0 on delta frames) => both collapse vs the A2 walk+peek.
              modifyIORef' epFrCallRef (+ frCallMs)
              modifyIORef' epFrCallMaxRef (max frCallMs)
              modifyIORef' epFrPeekRef (+ frPeekMs)
              modifyIORef' epFrPeekMaxRef (max frPeekMs)
              modifyIORef' epFrTexQRef (+ 1)
              when texRebuilt $ do
                modifyIORef' epFrTexRebRef (+ 1)
                if texFull then modifyIORef' epFrTexFullMsRef  (+ frTexSpanMs)
                           else modifyIORef' epFrTexDeltaMsRef (+ frTexSpanMs)
            -- STAGE A2 DRIFT ORACLE under the flip: engine-triggered full frames still run the
            -- frMembDrift / frFpDrift checks (design section 3). frMembOvfl on a fullResync self-
            -- heal. mOracle == Just only on a clean engine last_full frame (built above).
            when (evictProfile2On && isFullFrame) $ do
              modifyIORef' epFrFullPullsRef (+ 1)
              when fullResync $ modifyIORef' epFrMembOvflRef (+ 1)
              forM_ mOracle $ \(prevLidSet', enteredIS', leftIS', fullLidSet', fullPeek') -> do
                -- FP-RELOCATE: the frFpDrift ground truth is still the legacy objectsRaw
                -- re-derivation; the arm under test is the ENGINE set when relocated, so
                -- pull it here rather than diffing against the now-empty placeholder.
                -- Profiling-gated + full-frame-only, so the materialisation is off the
                -- ship path (this is the same lane the fpFoldCppDrift oracle used).
                fpNow <- if fpRelocateOn then fpEngineMembers else pure fp
                let !maintained = (prevLidSet' `IntSet.difference` leftIS') `IntSet.union` enteredIS'
                    !membDrift  = IntSet.size (IntSet.difference maintained fullLidSet')
                                + IntSet.size (IntSet.difference fullLidSet' maintained)
                    !fpLegacy   = Set.fromList
                                    [ mid | lid <- fullPeek'
                                          , Just so  <- [Map.lookup lid objectsRaw]
                                          , Just mid <- [soMeshID so] ]
                    !fpDrift    = Set.size (Set.difference fpNow fpLegacy)
                                + Set.size (Set.difference fpLegacy fpNow)
                modifyIORef' epFrMembDriftRef (+ membDrift)
                modifyIORef' epFrFpDriftRef   (+ fpDrift)
            pure (fp, True)
      else if frameCount - lastQF < frustumQueryEvery && fpSizeCached /= 0
      then do
        -- FRUSTFFISPLIT: A2 mod-8 throttle skip (reachable only under
        -- OPENGIRL_FRUST_SELF_SCHED=0). Leaf 2 closes here; leaves 3-7 stay 0.
        fsMark frsGateRef
        frsNotePath 2
        pure (cachedFP, False)   -- throttle: reuse the cached in-frustum set
      else do
        -- CAMERA-EPSILON REUSE CONTRACT (OPENGIRL_FRUST_EPS, default ON): the mod-8
        -- gap has elapsed, but the ~50ms frustum wrap only needs re-running when the VIEW
        -- actually changed. Re-query only if the camera moved > frustEpsM m OR rotated
        -- > frustEpsDeg deg (both vs the LAST-QUERY baseline, bounding CUMULATIVE drift),
        -- OR the scene POPULATION changed (struct-gen = the sole membership input), OR
        -- drawDist changed, OR the frustEpsMaxFrames floor elapsed. When OFF the path is
        -- byte-identical: reQuery is forced True with ZERO cameraRef/struct-gen/baseline
        -- touch, so OPENGIRL_FRUST_EPS=0 is the clean A/B baseline leg.
        reQuery <-
          if not frustEpsEnabled then pure True   -- opt-OUT => byte-identical baseline
          else do
            (bx,by,bz, byaw,bpitch, bdd, bgen, bframe) <- readIORef frustQueryBaselineRef
            cam  <- readIORef cameraRef
            gen  <- sceneGetStructGeneration
            -- minYawDelta: yaw/pitch are DEGREES; yaw wraps at 360, pitch clamped +/-89.
            let minYawDelta a b = let d = abs (a - b) in min d (360 - d)
                !dx = prevSlCx - bx; !dy = prevSlCy - by; !dz = prevSlCz - bz
                !posD2 = dx*dx + dy*dy + dz*dz
                !angD  = minYawDelta (camYaw cam) byaw + abs (camPitch cam - bpitch)
                !reQ = fpSizeCached == 0                              -- empty => must query (FP-RELOCATE)
                     || posD2 > frustEpsM * frustEpsM                 -- moved past posEps
                     || angD  > frustEpsDeg                           -- rotated past angEps
                     || gen /= bgen                                   -- structural add/remove
                     || drawDist /= bdd                               -- draw-distance change
                     || frameCount - bframe >= frustEpsMaxFrames      -- hard re-query floor
            pure reQ
        if not reQuery
          then do
            -- SKIP: view unchanged within eps => reuse the cached in-frustum set. Bump
            -- lastQF only (extends the reuse, preserving the mod-8 minimum gap); do NOT run
            -- the FFI / fp / tex rebuild or any other else-branch side effect. Only reachable
            -- when frustEpsEnabled (OFF forces reQuery), so these counters are enabled-only.
            -- FRUSTFFISPLIT: A2 camera-eps skip. Leaf 2 (the due-decision) closes
            -- AFTER the eps gate, which is where that cost belongs.
            fsMark frsGateRef
            frsNotePath 3
            writeIORef frustumQueryCacheRef (frameCount, cachedFP)
            when evictProfile2On $ do
              modifyIORef' epFrEpsSkipRef (+ 1)
              modifyIORef' epFrEpsQRef    (+ 1)
            pure (cachedFP, False)
          else do
            -- FRUSTFFISPLIT: A2 query path. Leaf 2 closes after the eps gate; the
            -- whole Haskell-scheduled query (walk ccall + peek + delta + IntSet
            -- maintenance) is charged to LEAF 3, and leaves 4 and 5 read 0 -- the
            -- A2 lane has no separate drain/full-member boundary to split on. Not
            -- the default lane and not what this rung measures; 'ffPath' = 3 or 4
            -- is the tell that a reader must not compare these rows to B-flip rows.
            fsMark frsGateRef
            frsNotePath 4
            let myAvLID = maybe 0 soLocalID myAvatar
            -- ===== A2 MEMBERSHIP SOURCE (OPENGIRL_FRUST_MEMB_DELTA, default-ON) =====
            -- frFfi split: the engine frustum-cull ccall (+ peekArray on full-pull frames).
            -- The DELTA lane runs 'c_engine_query_frustum_membership_delta' (no out-array =>
            -- frPeek ≈ 0) and maintains 'frustumLidsSetRef' incrementally from the engine's
            -- {entered,left} drain. The full peek survives ONLY as the 1-in-'frFullEvery'
            -- periodic reconcile lane, the fullResync self-heal, cold start, and flag-OFF.
            -- Sub-spans ride epNow (pure 0 when profiling off). The branch yields:
            --   frustumLidsForFold : the LID list the reconcile + fp fold consumes (the
            --                        IntSet under delta, the raw peek under flag-OFF)
            --   mOracle            : Just (prev, entered, left, fullLids, peek) on a CLEAN
            --                        periodic full frame (drift check inputs); else Nothing
            --   isFullFrame        : a full peek was taken this frame
            --   fullResync         : the engine signalled a scene-clear/cap self-heal
            epFrFfiA <- epNow
            (frustumLidsForFold, mOracle, isFullFrame, fullResync, frCallMs, frPeekMs) <-
              if not frustMembDeltaEnabled
                then do
                  -- LEGACY full pull (opt-OUT) — byte-identical baseline: full-fill variant +
                  -- peekArray, consumers fold the raw peek, NO drain / IntSet / derived-fp.
                  (lids, cMs, pMs) <- allocaArray 65536 $ \fqBuf -> do
                    tCallA <- epNow
                    nLids <- c_engine_query_frustum_membership prevSlCx prevSlCy prevSlCz
                                                               drawDist myAvLID frustumMarginScale
                                                               fqBuf 65536
                    tCallB <- epNow
                    lids' <- peekArray (fromIntegral nLids) fqBuf
                    tPeekB <- epNow
                    pure (lids', epTicksToMs tCallA tCallB, epTicksToMs tCallB tPeekB)
                  pure (lids, Nothing, False, False, cMs, pMs)
                else do
                  -- DELTA lane (default). Drain the engine-staged {entered,left,status}
                  -- (bounded memcpy; unsafe ccalls). Paired 1:1 with each query call.
                  let drainFrustumDelta = allocaArray 65536 $ \dBuf -> do
                        nEnt  <- c_engine_frustum_drain_entered dBuf 65536
                        ent   <- peekArray (fromIntegral (min nEnt 65536)) dBuf
                        nLeft <- c_engine_frustum_drain_left dBuf 65536
                        lft   <- peekArray (fromIntegral (min nLeft 65536)) dBuf
                        st    <- c_engine_frustum_delta_status
                        pure (ent, lft, st /= 0)
                      -- full-fill worker: full variant + peek + drain (the drain keeps the
                      -- engine prev-set in lockstep with Haskell AND yields the status).
                      runFullPull = allocaArray 65536 $ \fqBuf -> do
                        tCallA <- epNow
                        nLids <- c_engine_query_frustum_membership prevSlCx prevSlCy prevSlCz
                                                                   drawDist myAvLID frustumMarginScale
                                                                   fqBuf 65536
                        tCallB <- epNow
                        lids' <- peekArray (fromIntegral nLids) fqBuf
                        tPeekB <- epNow
                        (ent, lft, st) <- drainFrustumDelta
                        pure (lids', ent, lft, st, epTicksToMs tCallA tCallB, epTicksToMs tCallB tPeekB)
                  frMembQ    <- readIORef frMembQueryCountRef
                  writeIORef frMembQueryCountRef (frMembQ + 1)
                  prevLidSet <- readIORef frustumLidsSetRef
                  let doFullPull0 = IntSet.null prevLidSet || (frMembQ `mod` frFullEvery == 0)
                  (fullPeek, deltaEnt, deltaLeft, resync, wasFull, cMs, pMs) <-
                    if doFullPull0
                      then do
                        (lids', ent, lft, st, c, p) <- runFullPull
                        pure (lids', ent, lft, st, True, c, p)
                      else do
                        tCallA <- epNow
                        _ <- c_engine_query_frustum_membership_delta prevSlCx prevSlCy prevSlCz
                                                                     drawDist myAvLID frustumMarginScale
                        tCallB <- epNow
                        (ent, lft, st) <- drainFrustumDelta
                        if st
                          then do  -- fullResync on a delta frame => self-heal with a full pull THIS query
                            (lids', ent2, lft2, _st2, c2, p2) <- runFullPull
                            pure (lids', ent2, lft2, True, True, epTicksToMs tCallA tCallB + c2, p2)
                          else pure ([], ent, lft, False, False, epTicksToMs tCallA tCallB, 0)
                  -- maintain the authoritative IntSet: rebuild-from-full on a full frame
                  -- (periodic reconcile / cold start / fullResync self-heal), else the delta.
                  let !enteredIS  = IntSet.fromList (map fromIntegral deltaEnt)
                      !leftIS     = IntSet.fromList (map fromIntegral deltaLeft)
                      !fullLidSet = IntSet.fromList (map fromIntegral fullPeek)  -- meaningful iff wasFull
                      !newLidSet  = if wasFull
                                      then fullLidSet
                                      else (prevLidSet `IntSet.difference` leftIS) `IntSet.union` enteredIS
                  writeIORef frustumLidsSetRef newLidSet
                  -- [REENTRY-ATTRIB] tap the EXISTING {entered} delta (no extra walk).
                  when reentryAttribOn $ writeIORef reentryEnteredNRef (IntSet.size enteredIS)
                  -- M46 R0 mirror of the self-scheduled branch above.  Keep the
                  -- A2/B tails paired: same delta, same PIN_RENDER observer.
                  when (VF.vramFillLagEnabled && not FS.vfStampDead) $
                    VF.noteVramFillEntered frameCount enteredIS
                  -- FRUST-GRACE: stamp left LIDs warm + enqueue entered LIDs for staged
                  -- re-promotion (same {entered,left} delta; no extra walk). No-op when off.
                  noteFrustGraceDelta True frameCount enteredIS leftIS
                  let !lidsForFold = map fromIntegral (IntSet.toList newLidSet)
                      -- drift oracle inputs only on a CLEAN periodic full frame (with a
                      -- baseline); on a fullResync the delta is intentionally discarded.
                      mOr = if wasFull && not resync && not (IntSet.null prevLidSet)
                              then Just (prevLidSet, enteredIS, leftIS, fullLidSet, fullPeek)
                              else Nothing
                  pure (lidsForFold, mOr, wasFull, resync, cMs, pMs)
            epFrFfiB <- epNow
            -- FRUSTFFISPLIT (A2 lane): leaves 3, 4 and 5 all close at this one
            -- boundary, so leaf 3 carries the whole query and 4/5 read 0.
            frsMark345
            -- frFp split: the in-frustum object list + the mesh-UUID residency set 'fp'.
            -- 'fp' is DERIVED from the maintained LID list ('frustumLidsForFold') + FRESH
            -- objectsRaw 'soMeshID' reads — same output as the legacy list-fold, no
            -- staleness class, NO refcount machinery. It is the residency DECISION set
            -- (requestMeshesPump gate + evict protect + LOD reconcile), so it must NOT drift.
            -- 'inFrustumSObjs' likewise sourced from the maintained list so frTex's delta
            -- lane keeps its exact object-list input. Forced (Set.size seq) into frFp.
            -- [LPSPINE] MIRROR of the B-flip tail above (the file's own rule: any change to
            -- one tail must be mirrored in the other). One traversal; 'inFrustumSObjs' and
            -- 'fp' unchanged element- and order-wise; 'fp' built FROM the paired list.
            -- A13 rung 2 MIRROR: built only when a reader is live ('frustFoldLive').
            let !inFrustumRows =
                  if frustFoldLive
                    then [ (lid, Map.lookup lid objectsRaw) | lid <- frustumLidsForFold ]
                    else []
                !inFrustumSObjs = [ so | (_, Just so) <- inFrustumRows ]
                !frustumLidsMids =
                  [ (lid, m) | (lid, mso) <- inFrustumRows, let !m = mso >>= soMeshID ]
            -- FP-RELOCATE rung 1: MIRROR of the B-flip tail's engine-owned derivation
            -- (this file's own rule: any change to one tail must be mirrored in the other).
            (fp, fpSizeQ) <- fpDeriveAtQuery evStageFpDriftRef evStageFpCmpRef frustumLidsMids
            epFrFpB <- epNow
            -- A2 lane: leaf 6 edge. 'epFrFpB' is 0 unless OPENGIRL_EVICT_PROFILE2
            -- is armed, so this lane reads its own tick rather than reusing it --
            -- otherwise a 0 would read as UNSET and merge leaf 6 into leaf 7.
            frsMarkFp fpSizeQ
            -- frTex split: rebuild the in-frustum TEXTURE-UUID set (the SOFT upload-priority
            -- hint) only every 'frustTexEvery'-th query (default 4 => every 32 render frames);
            -- on the intervening queries RE-PUBLISH the cached rich set (one writeIORef, no
            -- rebuild) so it keeps dominating OpenGirl's 60-frame soTextureIDs-only publisher.
            -- When it DOES rebuild it uses THIS query's fresh 'inFrustumSObjs' — never a stale
            -- object list. Staleness bound = frustumQueryEvery*frustTexEvery = ~32 frames of a
            -- soft upload-priority set (worst case a TP: the pre-TP tex priority lingers ~5s at
            -- 6fps, but it's priority-only, never a residency gate, and 'fp' + OpenGirl's
            -- 60-frame publish both refresh independently). OPENGIRL_FRUST_TEX_EVERY=1 restores
            -- the old every-query rebuild (the A/B baseline).
            qc <- readIORef frustTexQueryCountRef
            writeIORef frustTexQueryCountRef (qc + 1)
            (texRebuilt, texFull) <-
              if qc `mod` frustTexEvery == 0 && FS.frTexRelocateOn
                then do
                  -- FRTEX-RELOCATE rung 5 (2026-09-09): the engine builds the set from
                  -- the same in-frustum LID vector; the Haskell full/delta/roll rebuild
                  -- below is the opt-out arm (OPENGIRL_FRTEX_RELOCATE=0). The
                  -- contribution/ref-count maps are NOT maintained on this arm (they only
                  -- feed the delta arm and the [FILL] R0 observer, gated off here).
                  rebN <- readIORef frustTexRebuildCountRef
                  writeIORef frustTexRebuildCountRef (rebN + 1)
                  !nEng <- FS.frTexEngineBuild
                  eSet <- FS.frTexEngineMembers nEng
                  when FS.frTexRelocOracleOn $ do
                    let curLidsO = [ soLocalID so | so <- inFrustumSObjs ]
                    (texOfO, _) <- prepareReferencedTexOf efiObjectsRawGen curLidsO efiMatTextures
                    let !hsSet = Set.fromList [ u | so <- inFrustumSObjs, u <- texOfO so ]
                        !engOnly = Set.size (Set.difference eSet hsSet)
                        !hsOnly  = Set.size (Set.difference hsSet eSet)
                        !dFt = engOnly + hsOnly
                    modifyIORef' evStageFrTexDriftRef (+ dFt)
                    modifyIORef' evStageFrTexEngOnlyRef (+ engOnly)
                    modifyIORef' evStageFrTexHsOnlyRef (+ hsOnly)
                    modifyIORef' evStageFrTexCmpRef (+ 1)
                  Set.size eSet `seq` writeIORef frustTexCacheRef eSet
                  setTextureCacheInFrustumSet meTextureCache eSet
                  when evictProfile2On $ modifyIORef' epFrTexFullRef (+ 1)
                  pure (True, True)
              else if qc `mod` frustTexEvery == 0
                then do
                  -- MIP fix (retained): 'texOf' = an object's EFFECTIVE per-face texture UUIDs
                  -- — raw TE textures PLUS GLTF per-face base-color OVERRIDES + resolved
                  -- every resolved material channel, deduped per object, non-null. Sponsor/ad boards are
                  -- commonly GLTF-override surfaces; omitting their override UUID left the
                  -- effective drawn texture out of tcInFrustumRef, so a sharper re-decode queued
                  -- inFrustum=false and was dropped by the engine upload latch under VRAM
                  -- pressure -> board stuck coarse.
                  let !curMap = Map.fromList [ (soLocalID so, so) | so <- inFrustumSObjs ]
                  -- frTex DELTA (2026-07-05, OPENGIRL_FRUST_TEX_DELTA default-ON): maintain the
                  -- in-frustum tex set incrementally (scan only ENTERED objects; drop LEFT ones
                  -- by ref-count). A periodic full reconcile (frustTexFullEvery) + a >50%-turnover
                  -- force keep it fresh — and make high-churn/orbit frames pay the plain full
                  -- (where the delta has no advantage anyway, and LID-reuse staleness is avoided).
                  -- With delta OFF, doFull is always True => set-identical to the old full build.
                  rebN <- readIORef frustTexRebuildCountRef
                  writeIORef frustTexRebuildCountRef (rebN + 1)
                  prevContrib <- readIORef frustTexContribRef
                  prevRC      <- readIORef frustTexRefCountRef
                  let curLids  = Map.keysSet curMap
                      prevLids = Map.keysSet prevContrib
                      haveBaseline = not (Map.null prevContrib)
                      enteredS = curLids `Set.difference` prevLids
                      turnover = Set.size enteredS
                               + Set.size (prevLids `Set.difference` curLids)
                      -- FRTEXFULL (2026-08-19): OFF by default -- replaced by the rolling
                      -- shard below (Viewer.Frame.FrTexRoll). Restored by
                      -- OPENGIRL_FRTEX_PERIODIC_FULL=1 (legacy A/B arm), =2 (oracle arm),
                      -- and by the blindness interlock. 'turnoverFull' is untouched.
                      periodicFull = FR.frTexPeriodicFullOn
                                     && rebN `mod` frustTexFullEvery == 0
                      turnoverFull = turnover * 2 > Map.size curMap
                      doFull = not frustTexDeltaEnabled || not haveBaseline
                             || periodicFull || turnoverFull
                  -- M1 ARRIVAL LANE (2026-07-31). MUST run BEFORE prepareReferencedTexOf:
                  -- every stored stamp has to be at-or-older-than the contribution stored
                  -- beside it, else a stamp newer than its contribution pins the staleness
                  -- forever (see Viewer.Frame.CollectArrivals, "ORDERING DISCIPLINE").
                  -- On a doFull rebuild the cap is lifted: every contribution is recaptured
                  -- anyway, so every found lid must come out of this with a fresh stamp.
                  prevStamps <- readIORef frustTexStampRef
                  arrScan <- CA.scanArrivals prevStamps enteredS (Set.toAscList curLids)
                               (if doFull then 0 else CA.collectArrivalCap)
                  -- FRTEXFULL (2026-08-19) -- THE ROLLING RECONCILE. ~1/frustTexFullEvery of
                  -- the PERSISTING lids are force-rescanned on EVERY rebuild, instead of ALL
                  -- of them on one rebuild in eight. Same denominator => the staleness bound
                  -- is bit-for-bit the one periodicFull gave; the 55-106ms uninterruptible
                  -- block on hs-render is gone. Fed through 'arrChanged' so it inherits
                  -- frustTexDeltaApplyC's defensive (changed n cur n prev) intersection and
                  -- its decrement-then-increment discipline with no new apply-side code.
                  -- Computed UNCONDITIONALLY (not gated on doFull) so that on the oracle arm
                  -- the drift compare's delta CONTAINS the shard -- the oracle then validates
                  -- the set the default arm actually publishes, not one nobody runs.
                  let !rollShard = FR.frTexRollShard rebN frustTexFullEvery curLids prevLids
                      !arrChanged = Set.union (CA.asChanged arrScan) rollShard
                      changedLids = if doFull
                                      then Set.toList curLids
                                      else Set.toAscList (Set.union enteredS arrChanged)
                  FR.frTexNoteRoll (Set.size rollShard)
                  -- FIX A (2026-08-01): the stamp COMMIT moved BELOW the reader
                  -- selection so it can be gated on the reader's provenance. The
                  -- ordering discipline constrains the stamp READ (above, before the
                  -- asset rows are read) — not the write.
                  (texOf, readerSighted) <- prepareReferencedTexOf efiObjectsRawGen
                                              changedLids efiMatTextures
                  commitFrTexStamps readerSighted (CA.asStamps arrScan)
                    (length changedLids)
                  if doFull
                    then do
                      -- Full ground truth (also the cold-start / reconcile path).
                      let !fContrib = Map.map texOf curMap
                          !fRC = Map.fromListWith (+) [ (u, 1 :: Int) | us <- Map.elems fContrib, u <- us ]
                          !fSet = Map.keysSet fRC
                      when (evictProfile2On && s4FoldsEnabled && periodicFull) $ do
                        let !boxedSet = Set.fromList
                              [ u | so <- Map.elems curMap
                                  , u <- boxedReferencedTexOf efiMatTextures so ]
                        modifyIORef' epS4SetDriftRef
                          (+ (Set.size (Set.difference fSet boxedSet)
                              + Set.size (Set.difference boxedSet fSet)))
                      -- Drift = delta-set vs full ground truth. Only on a periodic reconcile with
                      -- LOW turnover (so the delta dSet is cheap to evaluate — orbit/high-churn
                      -- fulls skip it). frTexDrift should stay 0 (delta == full).
                      when (evictProfile2On && frustTexDeltaEnabled && haveBaseline
                            && periodicFull && not turnoverFull) $ do
                        let (dSet, _, _) = frustTexDeltaApplyC arrChanged prevContrib prevRC
                                             curMap texOf
                        modifyIORef' epFrTexDriftRef
                          (+ (Set.size (Set.difference dSet fSet) + Set.size (Set.difference fSet dSet)))
                      Set.size fSet `seq` writeIORef frustTexCacheRef fSet
                      writeIORef frustTexContribRef fContrib
                      writeIORef frustTexRefCountRef fRC
                      setTextureCacheInFrustumSet meTextureCache fSet
                      when evictProfile2On $ modifyIORef' epFrTexFullRef (+ 1)
                    else do
                      -- Incremental: scan only entered objects, prune left ones by ref-count.
                      let (dSet, dRC, dContrib) =
                            frustTexDeltaApplyC arrChanged prevContrib prevRC curMap texOf
                      Set.size dSet   `seq` writeIORef frustTexCacheRef dSet
                      Map.size dRC    `seq` writeIORef frustTexRefCountRef dRC
                      Map.size dContrib `seq` writeIORef frustTexContribRef dContrib
                      setTextureCacheInFrustumSet meTextureCache dSet
                      when evictProfile2On $ modifyIORef' epFrTexDeltaRef (+ 1)
                  pure (True, doFull)
                else do
                  cachedTex <- readIORef frustTexCacheRef
                  setTextureCacheInFrustumSet meTextureCache cachedTex
                  pure (False, False)
            epFrTexB <- epNow
            fsMark frsTexRef                                   -- A2 lane: leaf 7 edge
            writeIORef frustumQueryCacheRef (frameCount, fp)
            -- Cache the in-frustum LIDs alongside the mesh-UUID set (same query, same frame)
            -- so the LOD reconcile's 'inFrustum' can iterate them (O(F log N)) rather than
            -- fold all objectsRaw. Reused on throttled frames (else-branch not entered).
            -- A2: sourced from the maintained LID set ('frustumLidsForFold' — the IntSet
            -- under delta, the raw peek under flag-OFF); the reconcile fold is order-
            -- independent (it dedups to nearestByMesh), so this is behaviorally identical.
            -- [LPSPINE] adjacent + unconditional with the 'fp' write above, and 'fp' was
            -- built FROM this list. See frustumLidsCacheRef's haddock.
            writeIORef frustumLidsCacheRef frustumLidsMids
            -- [EVICTPROF2] frFfi/frFp/frTex splits + tex-coarsening engagement counters.
            -- Only accumulate on QUERY frames (this else-branch); gated so off-path is 0-cost.
            when evictProfile2On $ do
              let !frTexSpanMs = epTicksToMs epFrFpB epFrTexB
              modifyIORef' epFrFfiRef (+ epTicksToMs epFrFfiA epFrFfiB)
              modifyIORef' epFrFpRef  (+ epTicksToMs epFrFfiB epFrFpB)
              modifyIORef' epFrTexRef (+ frTexSpanMs)
              -- frFfi decomposition: ccall + peek spans (window sum + window max each)
              modifyIORef' epFrCallRef (+ frCallMs)
              modifyIORef' epFrCallMaxRef (max frCallMs)
              modifyIORef' epFrPeekRef (+ frPeekMs)
              modifyIORef' epFrPeekMaxRef (max frPeekMs)
              modifyIORef' epFrTexQRef (+ 1)
              when texRebuilt $ do
                modifyIORef' epFrTexRebRef (+ 1)
                -- split the rebuild span by mode so perDelta vs perFull is legible per-leg
                if texFull then modifyIORef' epFrTexFullMsRef  (+ frTexSpanMs)
                           else modifyIORef' epFrTexDeltaMsRef (+ frTexSpanMs)
            -- STAGE A2 DRIFT ORACLE (2026-07-10) — evictProfile2On-gated + full-frame-only,
            -- placed AFTER the frFfi/frFp/frTex timing accumulate so it pollutes no span.
            -- On a full-fill frame, count frFullPulls (+ frMembOvfl on a fullResync); on a
            -- CLEAN periodic full frame ('mOracle' = Just) compare the delta-maintained set
            -- against this frame's full peek (same-instant ground truth):
            --   frMembDrift = |maintained △ fullLids| where maintained = the delta applied
            --                 to the PRIOR IntSet (the accrued-drift-over-the-window gauge;
            --                 the IntSet itself was already reset to fullLids above)
            --   frFpDrift   = |derived fp △ legacy list-built fp| (0 BY CONSTRUCTION — the
            --                 belt against an fp-derivation bug)
            -- Both must stay 0. On flag-OFF ('mOracle' Nothing, isFullFrame False) this is inert.
            when (evictProfile2On && isFullFrame) $ do
              modifyIORef' epFrFullPullsRef (+ 1)
              when fullResync $ modifyIORef' epFrMembOvflRef (+ 1)
              forM_ mOracle $ \(prevLidSet, enteredIS, leftIS, fullLidSet, fullPeek) -> do
                -- FP-RELOCATE: mirror of the B-flip tail above — diff the ENGINE set
                -- against the legacy objectsRaw ground truth when relocated.
                fpNow <- if fpRelocateOn then fpEngineMembers else pure fp
                let !maintained = (prevLidSet `IntSet.difference` leftIS) `IntSet.union` enteredIS
                    !membDrift  = IntSet.size (IntSet.difference maintained fullLidSet)
                                + IntSet.size (IntSet.difference fullLidSet maintained)
                    !fpLegacy   = Set.fromList
                                    [ mid | lid <- fullPeek
                                          , Just so  <- [Map.lookup lid objectsRaw]
                                          , Just mid <- [soMeshID so] ]
                    !fpDrift    = Set.size (Set.difference fpNow fpLegacy)
                                + Set.size (Set.difference fpLegacy fpNow)
                modifyIORef' epFrMembDriftRef (+ membDrift)
                modifyIORef' epFrFpDriftRef   (+ fpDrift)
            -- eps: capture a fresh baseline from THIS query's inputs (the SAME prevSlC*/
            -- drawDist/frameCount used above + the current cameraRef pose + struct-gen) so
            -- the next check measures drift from here. Enabled-only => the OFF path never
            -- reads cameraRef/struct-gen or writes the baseline (byte-identical baseline).
            when frustEpsEnabled $ do
              cam  <- readIORef cameraRef
              gen  <- sceneGetStructGeneration
              writeIORef frustQueryBaselineRef
                (prevSlCx, prevSlCy, prevSlCz, camYaw cam, camPitch cam, drawDist, gen, frameCount)
              when evictProfile2On $ modifyIORef' epFrEpsQRef (+ 1)
            pure (fp, True)
  -- STAGE B frSchedParity oracle — REPURPOSED under the B-flip (design section 4).
  -- 'fpRebuilt' is True on exactly the query frames. Its meaning shifts with the flag:
  --   * OPENGIRL_FRUST_SELF_SCHED=0 (A2 path): fpRebuilt = a Haskell-scheduled query ran
  --     (delta-lane or legacy full-pull) => frSchedParity = engine-shadow-due vs Haskell-due
  --     (the B1 port-validation oracle, unchanged).
  --   * default (B-flip): Haskell no longer schedules; fpRebuilt = a DRAIN happened this frame
  --     (the engine's query-gen advanced) => frSchedParity becomes ENGINE-DUE vs DRAIN-OBSERVED
  --     — the plumbing-liveness oracle proving Haskell drains once per engine walk (small |diff|
  --     from the ≤2-frame drain lag; a GROWING value = a dropped-drain / gen-tracking bug).
  -- Profiling-gated so the OFF path adds no counter traffic (matches frEpsSkip discipline).
  when (evictProfile2On && fpRebuilt) $ modifyIORef' epFrSchedHsQueryRef (+ 1)
  -- ═══════════════════════════════════════════════════════════════════════════════════
  -- FP-RELOCATE rung 1 (2026-09-08) — THE TWO BINDINGS THE REST OF THIS PASS USES
  --
  -- 'fpSizeN' is the SCALAR. It replaces every @Set.size frustumProtect@ /
  -- @Set.null frustumProtect@ on the hot path (the touch census, 'predictiveBias',
  -- 'curFpSize' and the reconcile throttle) — those are the uses that would otherwise
  -- force the set on EVERY pass and hand back the +28% the two prior rungs measured.
  --
  -- 'frustumProtect' is the SET, and under relocation it is a THUNK that pulls the
  -- engine's sorted member list only if something actually demands it. Everything that
  -- still demands it is gated: 'fullProtect' (INCREMENT-1's fire gate, 14-51% of even
  -- frames), [ProtectDiag] / [PROTECT-MARGIN] (profiling + the same gate), the three
  -- 'evictOldest' evictInFrustum oracles (firing frames only) and the L1 eps shadow
  -- (profiling, eps-elided passes only). If none of them fires, the thunk is dropped
  -- unevaluated and the set is never built at all.
  --
  -- PIN_RENDER, and the laziness is SAFE because it is single-forcer by construction:
  --   * every demand site above runs inline on this thread, inside THIS pass;
  --   * nothing stores the thunk anywhere it could outlive the pass — under relocation
  --     'frustumQueryCacheRef' holds 'Set.empty' and 'setFrustumResidentSet' is not
  --     called at all (the request gate is the engine mask now), so no other frame and
  --     no other thread can reach it. That is what makes this NOT the
  --     CLAUDE.md "two threads forcing the same thunk" hazard.
  --   * on the opt-out arm both bindings are the plain Haskell values, unchanged.
  -- 'unsafeInterleaveIO' rather than 'unsafePerformIO' ON PURPOSE: the payload READS
  -- MUTABLE ENGINE STATE, and 'unsafePerformIO' in a pure binding may be floated or CSE'd
  -- out of this pass by GHC, which would read the set at an unrelated point in the frame.
  -- 'unsafeInterleaveIO' is anchored in this IO sequence and can only be demanded from it.
  -- ═══════════════════════════════════════════════════════════════════════════════════
  fpSizeN <- if fpRelocateOn then fpEngineSize else pure (Set.size fpHs)
  frustumProtect <- if fpRelocateOn then unsafeInterleaveIO fpEngineMembers else pure fpHs
  -- Publish the in-frustum set to the request-side gate: 'requestMeshesPump' only
  -- LOADS these meshes, so the device atlas fills with the visible working set
  -- instead of the whole draw-distance ball (the atlas-overflow root). Empty (query
  -- not ready) → pump falls back to loading all (safe).
  --   FP-RELOCATE (BLOCKER B): under relocation the pump and the redrive read the engine
  --   directly through a BATCHED mask over their own candidate lists
  --   ('FS.fpEngineMaskSubset'), one crossing each. Publishing a materialised set here
  --   would force the very thunk this rung exists to avoid, on every single pass.
  unless fpRelocateOn $ setFrustumResidentSet frustumProtect
  -- Residency: stamp last_used_frame for the in-frustum non-rigged mesh set here (a
  -- superset of the drawn set, avatars excluded). REPLACES the draw loop's per-object
  -- non-rigged touchMesh (retired in the Ship-of-Theseus draw-loop removal, 2026-06-28).
  -- Drained by the next frame's flushTouches (1-frame lag, negligible vs the 60-frame
  -- evict min-age). Avatars keep their per-object touch (not in the frustum query).
  -- Wave-B tiling: frustFfiMs = distProt-end → touch-loop-start span (hoverProtect +
  -- the engineQueryFrustumMembership FFI + in-frustum mesh/tex set build +
  -- setFrustumResidentSet). On throttled frames the else-branch is skipped so this is
  -- ~0 (the FFI/build cost only lands on query frames — honest). fp/inFrustumTex are
  -- bang-forced + consumed above, so the build is charged here. Reuses evDpB start.
  evFrEnd <- queryPerformanceCounter
  writeIORef evFrustFfiTkRef $! (evFrEnd - evDpB)
  -- FRUSTFFISPLIT: close the chain (carry-forward fold; see 'frsClose'). The eight
  -- leaves are edge differences of one monotone tick sequence, so they TILE
  -- 'evFrustFfiTkRef' by construction and the CSV's ffResidMs is a proof
  -- obligation, not a bucket.
  frsClose evDpB evFrEnd frsCyc0
  -- TOUCH-GATE: touch only when the set was rebuilt this frame (or the safety
  -- cadence / opt-out). Between rebuilds the set is bit-identical, so the only
  -- delta is last_used staleness — covered by membership (see meshEvictTouchGateOn).
  -- L3 touch de-stack: when on, fire on the fixed even slot 'touchPhase' instead of the
  -- (drifty) query-rebuild frame — spreads the stamp off the mod8==0 co-fire. Safety cadence
  -- + gate-off path unchanged; membership guard (fullProtect) makes this pure timing.
  let touchDue = not meshEvictTouchGateOn
               || (if touchDestackOn then frameCount `mod` 8 == touchPhase else fpRebuilt)
               || (frameCount `mod` touchSafetyEvery == 0)
  -- ═══ E1S T-1: the residency touch stops destroying a Set into a list ═══
  -- 'frustumProtect' is ALREADY a Set. The legacy line below toList'd it and re-inserted it
  -- element by element into 'mcTouchedRef' — one modifyIORef' + one full tree descent per
  -- element over 16-byte boxed keys. 'touchMeshSet' is one union, and its VALUE-IDENTITY to
  -- the fold is argued at its own definition (MeshCache.hs:1508-1523). O1b (cadence 367)
  -- proves it per-leg rather than trusting the argument.
  --   ⛔ 'mcTouchedRef' is an AGE-BATCHING set, not the protect shield: its only reader is
  --   'flushTouches' (sole caller repo-wide, MeshEviction.hs:2694). So this needs no
  --   protect-set equivalence proof — G2's finding, and this rung depends on it.
  when touchDue $ do
    -- FP-RELOCATE: the scalar, not 'Set.size frustumProtect' -- this line ran on every
    -- touch-due pass and would force the whole set for a number the engine already has.
    let !touchN = fpSizeN
    modifyIORef' evTouchNRef (+ touchN)          -- non-vacuity, BOTH arms
    when evictSplitOn $ modifyIORef' evExamNRef (+ touchN)   -- EVICTSPLIT: examined
    -- O1b: independent legacy re-derivation on the oracle cadence, into a throwaway.
    -- peekTouchedSet is the NON-DRAINING read; the oracle can never eat a real touch.
    --   ⛔ CADENCE IS ON THE FIRING COUNTER, NOT ON frameCount. A frameCount-keyed prime
    --   cadence is UNREACHABLE here: the pass is mod-2 gated AND this block is inside
    --   'touchDue' (itself an fpRebuilt / mod-8 / safety-cadence predicate), so an odd
    --   period can only land when three independent schedules coincide. The smoke leg
    --   read touchCmp=0 over 1080 frames — a clean zero that meant "never measured", not
    --   "no drift". Keying on the block's OWN firing count makes the oracle reachable BY
    --   CONSTRUCTION. 89 is prime and shares no factor with any frame period.
    egFires <- atomicModifyIORef' evTouchFireNRef (\n -> (n + 1, n + 1))
    let egOracleDue = egFires `mod` 89 == 0 && touchN > 0
    if fpRelocateOn
      then do
        -- ═══ FP-RELOCATE rung 1, PIN_SEQ(protect) — C1, THE TOUCH RELOCATION ═══
        -- The whole round trip is gone: engine fp -> Haskell 'Set' -> 'mcTouchedRef'
        -- union -> next pass's 'flushTouches' 'Set.toList' -> 'BS.concat' 16N ->
        -- 'c_mesh_touch_batch'. We ARM instead, and 'flushTouches' has the engine stamp
        -- its own set at the SAME site with the SAME frameNum (MeshCache.flushTouches).
        -- Identity: 'mesh_touch_batch' writes last_used_frame = frameNum, idempotent and
        -- commutative over distinct keys for a fixed frame, so stamping the union is the
        -- same as stamping the two halves side by side (plan section 3.4). The engine
        -- entry point is the same one, so the HOT-only / WARM-skip rule and the
        -- UINT64_MAX never-touched sentinel are untouched.
        --   The O1b 'touchIdent' oracle is DELIBERATELY NOT RUN on this arm: it compares
        --   the Haskell union against a Haskell insert-fold over a mechanism that no
        --   longer exists here, so a number from it would be theatre. Its replacement is
        --   D8 ('touchD' on the [EVSTAGE] line): armed-vs-stamped census, which is a
        --   claim about the engine actually doing the work. 'OPENGIRL_FP_RELOCATE=0'
        --   restores O1b exactly.
        --
        -- ⚠ PREREG SPAN-MEANING CHANGE (state it, don't discover it — the otherMs
        -- precedent at :1852-1856). The stamp does not vanish, it MOVES between two
        -- spans that both already exist in the Wave-B tiling:
        --     touchMs  (this bracket)     -> ~0: no Set union, no toList, no 16N concat
        --     visSetMs (top of the pass)  -> +the engine stamp, because 'flushTouches'
        --                                    lives there and is where the engine now
        --                                    performs it (same frameNum, same deferral).
        -- So a leg must NOT read "touchMs -> 0" as pure deletion, and F3 (anti-shuffle)
        -- must be judged on touchMs + visSetMs together. Nothing lands in an
        -- unattributed lane: 'ffResidMs' and 'otherMs' are unaffected.
        armFpTouch
        modifyIORef' evStageTouchArmRef (+ touchN)
      else do
        -- O1b: independent legacy re-derivation on the oracle cadence, into a throwaway.
        egT0 <- if egOracleDue then peekTouchedSet meshCache else pure Set.empty
        if evictGateOn
          then do
            let !fpTouch = if evictGateNegCtlOn && not (Set.null frustumProtect)
                             then Set.deleteMax frustumProtect   -- NEGCTL: minimal defect
                             else frustumProtect
            touchMeshSet meshCache fpTouch
          else do
            mapM_ (touchMesh meshCache) (Set.toList frustumProtect)
            modifyIORef' evTouchInsertsRef (+ touchN)            -- P1 baseline (OFF arm)
        when egOracleDue $ do
          egT1 <- peekTouchedSet meshCache
          let !legacy = foldl' (flip Set.insert) egT0 (Set.toList frustumProtect)
              !drift  = Set.size (Set.difference egT1 legacy)
                      + Set.size (Set.difference legacy egT1)
          modifyIORef' evTouchCmpRef (+ Set.size legacy)
          modifyIORef' evTouchIdentRef (+ drift)
  -- Wave-B tiling: touchMs = the per-protected-mesh residency touchMesh loop (mapM_
  -- fully evaluates the IO, so it is charged whole).
  evTouchEnd <- queryPerformanceCounter
  writeIORef evTouchTkRef $! (evTouchEnd - evFrEnd)
  -- ═══════════════════════════════════════════════════════════════════════════════════
  -- PROTECT-UNION rung 4 (2026-09-08) — the union moves to the side that owns the pieces
  --
  -- 'fullProtect' (bound below) is the legacy value and stays for the opt-out arm and for
  -- the capped diagnostics that genuinely want the SET ([PROTECT-MARGIN]'s per-component
  -- differences, mod-600 [TAM-WARM-LRU]). Under relocation the eviction path never demands
  -- it: 'fullProtectExtra' is the Haskell REMAINDER, the engine unions in the components
  -- it owns, and Haskell gets a SCALAR.
  --
  -- ⛔ THE INTERLOCK. 'protFlags' is derived from which components the ENGINE IS ACTUALLY
  -- MAINTAINING on this run, and every cleared bit is paired with the matching Haskell set
  -- in the remainder. Unioning an unmaintained (empty) engine store would make the protect
  -- set UNDER-INCLUSIVE, which evicts visible meshes — not a perf regression, the
  -- white-bodies class. So OPENGIRL_FP_RELOCATE=0 and OPENGIRL_DP_RELOCATE=0 each stay
  -- individually safe with OPENGIRL_PROTECT_UNION=1.
  --
  -- 'selfAttachProtect' and 'hoverProtect' are DELIBERATELY NOT MIRRORED engine-side (plan
  -- §2.9/§2.10 proposes a push-on-change delta for the first). They ride in the remainder:
  -- hover is <=1 element and selfAttach is tens, so mirroring them would add attach/detach/
  -- TP/outfit delta machinery — a new state-synchronisation surface with its own staleness
  -- failure mode — to save ~0.5 KB of memcpy. Rung 4's win is the ~6.2k-element union and
  -- the 99 KB re-flattening, and it lands in full without that mirror.
  --
  -- Bound HERE (before the [EVSTAGE] line) only so the window line can print 'protFlags';
  -- nothing in it is forced at this point — they are all pure lazy bindings.
  -- PIN_RENDER; PIN_SEQ(protect) unchanged (derive → touch → union → query, same order).
  -- ═══════════════════════════════════════════════════════════════════════════════════
  let protUnionOn  = PS.protRelocateOn
      -- STAMP (lane B rung 2): bit2 = the engine unions its own visSet; 'ST.visForExtra' drops visSet from the
      -- Haskell remainder under exactly the same predicate (the interlock, same rule as bits 0/1).
      protFlags    = PS.protectFlagsFor FS.fpRelocateOn PS.dpRelocateOn + ST.stampProtBit
      -- a component the engine does NOT own stays in the Haskell remainder (the interlock)
      hsFpPart     = if FS.fpRelocateOn then Set.empty else frustumProtect
      hsDpPart     = if PS.dpRelocateOn then Set.empty else distanceProtect
      fullProtectExtra = Set.unions [ST.visForExtra visSet, hsFpPart, hsDpPart, selfAttachProtect, hoverProtect]
  -- Arm N-prot here rather than lazily inside the union builder: 'evictOldestV2' reaches
  -- the engine directly, so a negctl armed only at a size query could miss the very first
  -- demote pick and hand back a vacuous zero. One IORef read per pass on the ship path.
  when protUnionOn PS.protArmNegCtl
  -- ═══ FP-RELOCATE rung 1: the [EVSTAGE] window line ═══
  -- Placed here deliberately: OUTSIDE every timing bracket (the touch bracket closed on
  -- the line above and the protAsm bracket has not opened), per the [VISWIN] discipline.
  -- Cadence mod-600, and it prints only when a diagnostic gate is armed, so the ship path
  -- pays one Int compare. Read it as: the drift columns must be 0 AND the anti-vacuity
  -- columns must be non-zero -- a zero beside a zero `cmp` is not evidence (db4b0cfd).
  --   fpD    D1  |fp_engine △ fp_haskell| at the query site (EPS=0)
  --   touchD D8  |armed - stamped| over the residency stamp; bounded by ONE pass's fpSize
  --              because the stamp is deferred to the next flushTouches exactly as before
  --   maskD  C3  the request-side load gate's mask vs a from-the-set recomputation
  --   negctl     1 when N1 is armed, in which case fpD MUST be > 0
  --
  -- DP-RELOCATE rung 2 / PROTECT-UNION rung 4 add, on the SAME line and under the same
  -- discipline (outside every bracket, mod-600, diagnostic-gated):
  --   dpD    D2  |dp_engine △ dp_haskell| for the consumed superset (EPS=0)
  --   dpCur      the shard-cursor BITMASK the engine observed. ⛔ MUST read 15 (0→1→2→3
  --              all seen) or every zero beside it is vacuous — this is rung 2's
  --              anti-vacuity requirement, stated in plan §5 rung 2
  --   protD      the O1 protect-identity oracle re-pointed at the ENGINE union (EPS=0)
  --   protQ      v2 demote picks issued; protD=0 with protQ=0 is a vacuous green
  do
    p <- atomicModifyIORef' evStagePassRef (\n -> (n + 1, n + 1))
    stamped <- if fpRelocateOn then takeFpTouchStamped else pure 0
    when (stamped /= 0) $ modifyIORef' evStageTouchStampRef (+ stamped)
    when ((fpRelocateOn || PS.dpRelocateOn || PS.protRelocateOn)
          && (evictProfile2On || fpRelocOracleOn
              || PS.dpRelocOracleOn || PS.protRelocOracleOn || FS.refitPrepOracleOn)
          && frameCount `mod` 600 == 0) $ do
      fpD      <- readIORef evStageFpDriftRef
      fpCmp    <- readIORef evStageFpCmpRef
      ftD      <- readIORef evStageFrTexDriftRef
      ftCmp    <- readIORef evStageFrTexCmpRef
      ftEng    <- readIORef evStageFrTexEngOnlyRef
      ftHs     <- readIORef evStageFrTexHsOnlyRef
      ftBuilds <- FS.frTexEngineBuilds
      ftSize   <- Set.size <$> readIORef frustTexCacheRef
      armedN   <- readIORef evStageTouchArmRef
      stampN   <- readIORef evStageTouchStampRef
      (mD, mN) <- takeFpMaskDrift
      (bN, tN, tUu, mkC, mkU) <- fpEngineStats
      dpD      <- readIORef evStageDpDriftRef
      dpCmp    <- readIORef evStageDpCmpRef
      protD    <- readIORef evStageProtDriftRef
      protCmp  <- readIORef evStageProtCmpRef
      (dpSl, dpFl, dpHi, dpPub, dpCur) <- PS.dpEngineStats
      (puB, puEx, puUn, puQ)           <- PS.protectEngineStats
      -- REFITPREP rung 7 fields (stD/stCmp = self set oracle; the gr* graced-set fields
      -- went with the graced set, rung 10).
      stD      <- readIORef evStageSelfTexDriftRef
      stCmp    <- readIORef evStageSelfTexCmpRef
      putStrLn $ "[EVSTAGE] f=" ++ show frameCount
              ++ " passes=" ++ show p
              ++ " mode=cpp"
              ++ " fpD=" ++ show fpD ++ " fpCmp=" ++ show fpCmp
              ++ " ftD=" ++ show ftD ++ " ftCmp=" ++ show ftCmp
              ++ " ftEngOnly=" ++ show ftEng ++ " ftHsOnly=" ++ show ftHs
              ++ " ftBuilds=" ++ show ftBuilds ++ " ftSize=" ++ show ftSize
              ++ " ftReloc=" ++ show (if FS.frTexRelocateOn then 1 else (0 :: Int))
              ++ " ftNegctl=" ++ show (if FS.frTexRelocNegCtlOn then 1 else (0 :: Int))
              ++ " stD=" ++ show stD ++ " stCmp=" ++ show stCmp
              ++ " rpReloc=" ++ show (if FS.refitPrepRelocateOn then 1 else (0 :: Int))
              ++ " rpNegctl=" ++ show (if FS.refitPrepNegCtlOn then 1 else (0 :: Int))
              ++ " touchD=" ++ show (abs (armedN - stampN))
              ++ " armed=" ++ show armedN ++ " stamped=" ++ show stampN
              ++ " maskD=" ++ show mD ++ " maskN=" ++ show mN
              ++ " fpSize=" ++ show fpSizeN
              ++ " builds=" ++ show bN
              ++ " touches=" ++ show tN ++ " touchedN=" ++ show tUu
              ++ " maskCalls=" ++ show mkC ++ " maskUuids=" ++ show mkU
              ++ " oracle=" ++ show (if fpRelocOracleOn then 1 else (0 :: Int))
              ++ " negctl=" ++ show (if fpRelocNegCtlOn then 1 else (0 :: Int))
              -- rung 2
              ++ " dpD=" ++ show dpD ++ " dpCmp=" ++ show dpCmp
              ++ " dpSize=" ++ show dpSizeN
              ++ " dpSlices=" ++ show dpSl ++ " dpFulls=" ++ show dpFl
              ++ " dpHits=" ++ show dpHi ++ " dpPub=" ++ show dpPub
              ++ " dpCur=" ++ show dpCur
              ++ " dpOracle=" ++ show (if PS.dpRelocOracleOn then 1 else (0 :: Int))
              ++ " dpNegctl=" ++ show (if PS.dpRelocNegCtlOn then 1 else (0 :: Int))
              -- rung 4
              ++ " protD=" ++ show protD ++ " protCmp=" ++ show protCmp
              ++ " protBuilds=" ++ show puB ++ " protExtraN=" ++ show puEx
              ++ " protUnionN=" ++ show puUn ++ " protQ=" ++ show puQ
              ++ " protFlags=" ++ show protFlags
              ++ " protOracle=" ++ show (if PS.protRelocOracleOn then 1 else (0 :: Int))
              ++ " protNegctl=" ++ show (if PS.protRelocNegCtlOn then 1 else (0 :: Int))
      hFlush stdout
  let fullProtect = Set.unions [visSet, frustumProtect, distanceProtect, selfAttachProtect, hoverProtect]
  -- (X) DO NOT re-materialise fullProtect unconditionally -- see
  -- _EVICTION_WAR_DESIGN_2026-08-01.md section 6 (INCREMENT-1, fire-gated protect
  -- assembly) and the FIRE-GATE CAF section near the top of this module. This binding
  -- is LAZY ON PURPOSE. Its only per-frame consumer is 'extremeProtect' ->
  -- 'evictProtect' -> the three evictOldest calls, which run on 14.2% of even frames
  -- in the 8-run corpus and 51.6% at dense club. The outer union plus the 9-way visSet
  -- union underneath it are ~1.95 ms/even of the ~3.7 ms/even UNCONDITIONAL protect
  -- floor; forcing them here is paying that floor for a consumer that is usually not
  -- there. The force now lives under 'when wantProtect' below, after the atlas/frame-
  -- stat block that makes the fire prediction computable. Re-adding a
  -- 'Set.size fullProtect `seq`' at this line silently reverts increment-1 while
  -- leaving all of its counters looking perfectly healthy.
  --
  -- CODE MOTION: the atlas/frame-stat FFI block + the pressure/lodBias let below were
  -- HOISTED here from their old position after this force. They have NO protect-set
  -- dependency, so 'willEvict' is computable before the protect algebra. Section 2f
  -- re-verified against master cb74624a (the doc's :3654/:3711/:3873 shifted under the
  -- carve-budget merge; the conditions themselves are unchanged):
  --   Tier 1  cooldownOK && (vRatio>0.85 || iRatio>0.85 || contiguityStarved)
  --           <- mcLastEvictFrameRef + atStats
  --   Tier 2  curAtlasFull > prevAtlasFull
  --           <- rendererGetAtlasFullCount + mcAtlasFullSeenRef
  --   Tier B  frameCount `mod` 60 == 26
  --           <- the frame counter
  -- Their only other input is readyCacheSize, read inside each fire body (see the
  -- superset note at the willEvict binding). The hoist is behaviour-preserving: the
  -- three getters are pure engine snapshots (renderer_c_api.cpp:369) and nothing
  -- between the old and new positions mutates atlas state -- only a pure Set force and
  -- (on 1-in-600 frames) a putStrLn.
  -- Session-30 V1 dual-tier atlas eviction.
  -- Tier 1 (preemptive, NEW): high-water mark at 85% capacity →
  --   size-aware evictOldest. Cold-cache hardening: gates on
  --   frameCount >= 900 + readyCacheSize > 1000 (avoids
  --   freshly-promoted-but-not-yet-rendered mesh thrash).
  --   Cooldown: 30 frames (~0.5s @ regime-A FPS, ~2.5s @
  --   regime-B FPS). Min-age: 120 frames (looser than Tier 2).
  -- Tier 2 (reactive, RETAINED): existing UINT32_MAX delta path,
  --   defense-in-depth for transient bursts that exceed Tier 1's
  --   between-frame headroom.
  -- Both tiers update mcLastEvictFrameRef for cooldown coordination.
  -- [EVICTPROF2] atlasStatMs (1/3): the per-even-frame engine atlas/frame-stat FFI
  -- reads (atlas-full counter, vertex/index usage stats, frame VRAM stats). Each is
  -- a marshalling FFI call returning an engine-side snapshot; charged to atlasStatMs.
  -- EVICTSPLIT leaf 5 'paStat' (FFI): the same three getters, timed ALWAYS-ON.
  -- epAtlasStatRef sees them only under OPENGIRL_EVICT_PROFILE2, so on a default
  -- leg protAsmMs (1.368 ms, the board's biggest proportional mover at +525 %) is
  -- completely opaque. No force is added here — the getters are strict IO.
  esAsA <- esNow
  epAsA <- epNow
  curAtlasFull <- rendererGetAtlasFullCount
  prevAtlasFull <- readIORef mcAtlasFullSeenRef
  atStats <- rendererGetAtlasUsageStats
  frameStats <- rendererGetFrameStats   -- T1 adaptive-quality: VRAM pressure (pure getter, safe 2nd call)
  epAsB <- epNow
  esAsB <- esNow
  writeIORef evPaStatTkRef $! (esAsB - esAsA)
  when evictProfile2On $ modifyIORef' epAtlasStatRef (+ epTicksToMs epAsA epAsB)
  lastEvict <- readIORef mcLastEvictFrameRef
  let frameW = fromIntegral frameCount :: Word64
      frameDelta = if frameW > lastEvict then frameW - lastEvict else 0
      cooldownOK = frameDelta >= 30
      -- Session-30 V1.5 Option 3: removed `warmupOK = frameCount >= 900` gate.
      -- The frame-counter warmup was meant to avoid cold-load thrash, but smoke
      -- showed atlas saturates BEFORE frame 900 at FSI cold-load (atlasV%=100
      -- by frame 840). cacheSz>1000 inside the body is sufficient gating —
      -- no candidates to evict if cache <1000 anyway.
      vCap = ausVertexCapacity atStats
      iCap = ausIndexCapacity atStats
      vRatio = if vCap > 0
               then fromIntegral (ausVertexUsedBytes atStats) / fromIntegral vCap :: Double
               else 0.0
      iRatio = if iCap > 0
               then fromIntegral (ausIndexUsedBytes atStats) / fromIntegral iCap :: Double
               else 0.0
      -- SIZE-CLASS SLABS (2026-06-16): the 0.85 high-water keys on TOTAL used/cap
      -- (contiguity-blind). With slab zones, a fully-consumed LARGE/HUGE building
      -- reservoir reads LOW total yet rejects every new building mesh (no contiguous
      -- hole large enough). So ALSO fire eviction when the largest contiguous free
      -- region in either atlas drops below a building-mesh size (~1MB) — that is the
      -- real "buildings can't load" signal the total ratio misses. largestFree comes
      -- straight from getAtlasUsageStats (now a per-zone MAX, plumbed via
      -- AtlasUsageStats / rendererGetAtlasUsageStats).
      buildingMeshBytes = 1024 * 1024 :: Word32  -- a contiguous building-mesh slot
      vLargestFree = ausVertexLargestFreeContiguous atStats
      iLargestFree = ausIndexLargestFreeContiguous atStats
      -- 2026-06-16 TP-regression hardening (adversarial-review fix #3). The
      -- per-zone MAX above is dominated by the empty HUGE building reservoir, so
      -- it CANNOT see a saturated SMALL/MED (avatar/index) zone — which is exactly
      -- the warm/post-TP overload the slab clamp produced. The engine now also
      -- reports a small/med-zone-starved flag (1 = the size-appropriate avatar/index
      -- zone can no longer place a typical small mesh without spilling). OR it into
      -- the trigger so eviction fires to reclaim small-zone space on a WARM atlas
      -- BEFORE the allocator must spill small meshes into the building reservoir.
      -- This only lets eviction FIRE — it still honors the in-view protect set
      -- (extremeProtect = fullProtect), adds no aggression, and on a fully-cold
      -- empty cache finds nothing to evict (the C++ HUGE floor is the cold defense).
      smallZoneStarved = ausVertexSmallZoneStarved atStats /= 0
                      || ausIndexSmallZoneStarved atStats /= 0
      contiguityStarved = vLargestFree < buildingMeshBytes
                       || iLargestFree < buildingMeshBytes
                       || smallZoneStarved
      -- T1 adaptive-quality (2026-06-03): one global lodBias from GPU memory
      -- pressure (max of mesh-atlas vertex/index usage and VRAM usage). Published
      -- via setLodBias for the decode path to pick coarser non-rigged LODs under
      -- pressure, shrinking the resident working set so it fits the atlas.
      atlasPressure = max vRatio iRatio
      vramUseMB = fromIntegral (fsVramUsageDeviceMB frameStats) :: Double
      vramBudMB = fromIntegral (fsVramBudgetDeviceMB frameStats) :: Double
      vramRatio = if vramBudMB > 0 then vramUseMB / vramBudMB else 0.0
      combinedPressure = max atlasPressure vramRatio
      pressureBias = (if combinedPressure < 0.75 then 0.0
                 else if combinedPressure < 0.85 then 0.25
                 else if combinedPressure < 0.95 then 0.75
                 else 1.0) :: Float
      -- Predictive bias (yeuph's progressive "low-first" design): the in-frustum
      -- working-set size predicts atlas overflow BEFORE the atlas fills, so the
      -- initial load burst decodes coarse from the very first mesh instead of going
      -- in at HIGH and discovering the overflow too late (the reactive lag). When the
      -- visible working set exceeds what fits at HIGH (lodFitTarget), coarsen
      -- proportionally. This is the dominant fix; pressureBias is the backstop.
      lodFitTarget = 2000.0 :: Float
      -- FP-RELOCATE: the scalar (this feeds 'lodBias', which is published every pass).
      frustumCount = fromIntegral fpSizeN :: Float
      predictiveBias = max 0.0 (min 1.0 ((frustumCount - lodFitTarget) / lodFitTarget))
      lodBias = if forceMaxLodBias then 1.0 else max pressureBias predictiveBias
      highWater = 0.85 :: Double
      targetWater = 0.75 :: Double
      severeWater = 0.95 :: Double
      tier1MinAge = 120 :: Word64
      -- Session-30 V2.0: dynamic min-age under severePressure.
      -- promoteDecodedToGPU seeds lastUsedFrame = currentFrame on freshly-
      -- promoted CEReady entries (anti-flicker invariant per
      -- MeshCache.hs:285-287). At FSI cold-load this protects ~all of cache
      -- for the first 60-120 frames; combined with V1.5's BYPASS empty-
      -- protect, only ~7 entries are still old enough to evict per fire.
      -- Under severePressure, drop min-age to 1 → cutoff = curFrame-1 →
      -- entries with age >= 2 evictable. Just-promoted (age=0) and
      -- promoted-last-frame (age=1) remain protected; everything else
      -- becomes a candidate. Risk: visible-mesh blink during pressure
      -- bursts; bounded by re-decode within 1-2s. Trade per C/ 23:54Z:
      -- "viewer crash >> mesh flicker."
      tier1MinAgeEff = if severePressure then 1 else tier1MinAge
      tier2MinAgeEff = if severePressure then 1 else evictMinAge
      -- Session-30 V1.5 Option 2 (HISTORICAL): severe-pressure protect-set
      -- bypass. When atlas is >=95% full, evict from the entire CEReady
      -- population (empty protect set) instead of fullProtect. This was
      -- added to break the protect-set-superset deadlock found by V1 smoke
      -- where every CEReady was in visibility/distance protect → evictOldest
      -- returns []. Trade-off was visible-mesh blink during burst.
      --
      -- Phase C iter-1b Candidate A (2026-05-11): REVERTED per session-58/59
      -- yeuph empirical signal (auto-memory feedback_lru_eviction_must_be_
      -- visibility_aware.md + session_50_iter59_4lite_static_class_elim).
      -- The bypass was found to cause catastrophic visible-mesh eviction
      -- (yeuph long-soak FSI: denim dress → legs → full AvatarName evicted).
      -- A/A baseline (4e8e4c1b) showed 85.71% Jaccard with hot-set
      -- including self-attachment-class UUIDs cycling 26× evictions —
      -- exactly the BYPASS-pressure-eviction pattern this revert addresses.
      -- Trade-off accepted: under severe pressure, atlas-full = mesh-load
      -- blink (bounded; re-decode within 1-2s) instead of catastrophic
      -- visible-mesh eviction (unbounded).
      severePressure = vRatio > severeWater || iRatio > severeWater
      extremeProtect = fullProtect  -- iter-1b Candidate A: always honor protect-set
      _unusedSeverePressure = severePressure  -- retained for telemetry log lines that read it
  -- EVICTSPLIT leaf 6 'paPub' (FFI + score): the two publish crossings. These are
  -- the FIRST consumers of the pure pressure/predictive/lodBias let-chain above,
  -- so forcing them charges that arithmetic here. No force is ADDED — setLodBias
  -- demands lodBias on the next line either way; the stamps only name where the
  -- existing demand lands.
  esPubA <- esNow
  -- T1 adaptive-quality: publish lodBias for the decode path + 600-frame telemetry.
  setLodBias lodBias
  -- Task #9: publish VRAM pressure for the texture decode path (it boosts the
  -- discard level under pressure so the texture set shrinks to fit; gated by
  -- OPENGIRL_VRAM_TEX_ADAPT inside the decoder, so this write is always safe).
  setTextureVramPressure (realToFrac vramRatio)
  esPubB <- esNow
  writeIORef evPaPubTkRef $! (esPubB - esPubA)
  -- ===== INCREMENT-1: THE FIRE GATE =====
  -- willEvict = "one of the three evictOldest calls will run this pass", using exactly
  -- today's trigger conditions.
  --
  -- DELIBERATE SUPERSET -- the readyCacheSize deviation from the doc. Section 6 step 2
  -- also asks for a hoisted 'readyCacheSize meshCache' folding the Tier-1
  -- 'cacheSz > 1000' and Tier-B 'cacheSz > 4096' inner gates into the predicate. We do
  -- NOT hoist it: readyCacheSize is c_mesh_count_by_tier, an O(N) walk of g_live_meshes
  -- under g_live_mesh_mutex (engine/mesh_cache.cpp:2014-2029). Today it runs only after
  -- a trigger has already fired; making it unconditional would add a per-even-frame
  -- ~20k-element walk plus lock traffic against the worker -- plausibly eating the
  -- ~1.95 ms it is meant to unlock. Omitting the two cacheSz terms makes 'willEvict' a
  -- strict SUPERSET of the true fire condition, which is the safe direction twice over:
  -- it can only cause an unnecessary BUILD (never a missed one), and it keeps the cost
  -- attributed to protAsm instead of migrating into 'other' where F3 would flag it.
  -- The cacheSz reads at the fire sites are left EXACTLY as they are, so no eviction
  -- decision, batch size 'n', or avgBytesPerMesh changes by a single bit.
  --
  -- And even a mispredict cannot break anything: 'evictProtect' is still a lazy thunk
  -- at every evictOldest call site, so a "no" that turns out wrong is simply forced
  -- there, yielding the identical set. Correctness does not depend on this predicate.
  -- Device-VRAM headroom guard (owner 2026-09-07): holds off the two PREEMPTIVE
  -- tiers while the card has real room; the genuine can't-fit signals stay live.
  -- See evictVramHeadroomEnabled/evictVramHeadroomFrac. Inert when vramRatio == 0
  -- (unmeasurable device VRAM) so the fallback is byte-identical to master.
  -- [PUMP-STOP] (lane-PUMP 2026-10-17): the guard YIELDS while the pump is paused on atlas
  -- pressure -- see evictHeadroomPauseYieldOn. 'headroomRaw' is the old predicate, kept for the
  -- witness below so it can say "hold" or "yield".
  let pumpPaused = atlasPressure >= meshPumpStopWater
      headroomRaw = evictVramHeadroomEnabled
                 && vramRatio > 0.0
                 && vramRatio < evictVramHeadroomFrac
      evictVramHeadroom = headroomRaw && not (evictHeadroomPauseYieldOn && pumpPaused)
      -- The guard WOULD hold but yields to the paused pump. While it does, the grace set and
      -- the AVLOAD off-frustum avatar admit set stay protected even above frustGraceHiWater
      -- (below): the card has room (vramP < 80 %), so their "never OOM" valve is not what is
      -- at stake, and the yield must not open the anti-pop-in sets (owner 10-13: off-screen
      -- avatars are drawn on purpose). Only meshes master also treats as evictable can go.
      yieldActive = headroomRaw && not evictVramHeadroom
      tier1Due = cooldownOK
              && (contiguityStarved
                  || (not evictVramHeadroom && (vRatio > highWater || iRatio > highWater)))
      tier2Due = curAtlasFull > prevAtlasFull
      tierBDue = (frameCount `mod` 60 == 26) && not evictVramHeadroom
      willEvict = tier1Due || tier2Due || tierBDue
      -- The telemetry frames that demand a protect-set SIZE: [ProtectDiag] and
      -- [TAM-WARM-LRU] (mod 600), [ColdDiag] and [PROTECT-MARGIN] (mod 60), tel120
      -- (mod 120). Every cadence is a multiple of 60 so 'mod 60 == 0' alone would
      -- cover them; all three are spelled out so that a future cadence change is
      -- caught by grepping this binding rather than by a silently-empty log line.
      telemetryDue = TPH.telDue 60 13 frameCount
                  || TPH.telDue 120 13 frameCount
                  || TPH.telDue 600 13 frameCount
      wantProtect = not evictFireGateOn || willEvict || telemetryDue
  -- O3 NEGCTL -- the db4b0cfd CLEAN-ZERO RULE. protectSkipN MUST be non-zero with the
  -- gate on, or O1's zero below proves nothing whatsoever; protectBuildN must also be
  -- non-zero (the gate must not be starving the eviction tiers of a protect set).
  -- Under OPENGIRL_EVICT_FIREGATE=0, protectSkipN must go to exactly 0 -- that flip is
  -- the liveness demonstration, not the steady-state reading.
  when evictProfile2On $ do
    when willEvict $ modifyIORef' epWillEvictRef (+ 1)
    if wantProtect
      then modifyIORef' epProtectBuildRef (+ 1)
      else modifyIORef' epProtectSkipRef  (+ 1)
  -- [MeshLRU] VRAM-HEADROOM witness (owner 2026-09-07, default-ON): when the guard is
  -- holding off the preemptive tiers, report device-VRAM% vs the real budget alongside
  -- the atlas ratios, so validation can confirm eviction is suppressed under headroom
  -- (and see how close the atlas sits to the 85% high-water it would otherwise trip).
  -- mod-120 cadence matches [AVRESIDENT]; no cost when the guard is inert.
  -- [PUMP-STOP] (lane-PUMP 2026-10-17): was 'TPH.telDue 120 14' = residue 69, an ODD frame,
  -- inside a pass that runs on even frames only (OpenGirl.hs, frameCount `mod` 2 == 0): the
  -- line could never print. telDueIn 2 picks the even residue 18. It now also prints when the
  -- guard YIELDS to a paused pump, so both states are visible.
  when (headroomRaw && TPH.telDueIn 2 120 14 frameCount) $ do
    putStrLn $ (if evictVramHeadroom
                  then "[MeshLRU] VRAM-HEADROOM hold: preemptive evict suppressed"
                  else "[MeshLRU] VRAM-HEADROOM yield: pump paused, preemptive evict live")
            ++ " vramP=" ++ show (round (vramRatio * 100) :: Int) ++ "%"
            ++ " (<" ++ show (round (evictVramHeadroomFrac * 100) :: Int) ++ "% real budget)"
            ++ " atlasV=" ++ show (round (vRatio * 100) :: Int) ++ "%"
            ++ " atlasI=" ++ show (round (iRatio * 100) :: Int) ++ "%"
            ++ " contigStarved=" ++ show contiguityStarved
            ++ " pumpPaused=" ++ show pumpPaused
    hFlush stdout
  -- THE GATED FORCE. visSet is forced first and separately so [PROTECT-MARGIN]'s
  -- visUnionMs keeps isolating the 9-way history union -- the direct measurement that
  -- F1 is stated in -- rather than conflating it with the outer 5-way union. Forcing
  -- it explicitly changes nothing: Set.unions demands it on the very next line. Wave-B
  -- tiling is untouched (protAsmMs still spans touch-end -> reconcile-gate), so on a
  -- skipped pass that lane simply SHRINKS; if instead it merely moves, otherMs +
  -- evictSweepMs rise to match and F3 kills the increment.
  when wantProtect $ do
    pmFvA <- pmNow
    unless ST.stampSkipLegacyVis $ Set.size visSet `seq` pure ()   -- STAMP: the engine union owns visSet
    pmFvB <- pmNow
    modifyIORef' evVisUnionTkRef (+ (pmFvB - pmFvA))
    -- ═══ VISWIN C1 DRIFT ORACLE (default-ON, cadence OPENGIRL_EVICT_VISWIN_ORACLE_EVERY,
    -- default 64 forced passes) ═══
    -- Recompute 'Set.unions history_' from scratch and symmetric-difference it against the
    -- aggregate the pass actually consumed. Placed INSIDE the gated force so it only runs
    -- on passes that paid for the union anyway, and AFTER the visUnionMs bracket closes so
    -- the oracle's own cost is never charged to the statistic the rung is gated on.
    --
    -- MUST be 0: re-associating an associative, idempotent operator is an algebraic
    -- identity, not an approximation. 'visWinOracleRuns' is the anti-vacuity companion --
    -- a zero drift with a zero run count is a vacuous green, not a pass (addendum §6.1).
    when (visWinEnabled && not evictIncrEnabled) $ do
      fc <- atomicModifyIORef' visWinForcedRef (\n -> (n + 1, n + 1))
      when (visWinOracleEvery > 0 && fc `mod` visWinOracleEvery == 0) $ do
        let !truth = histUnionScratch
            !d = Set.size (Set.difference truth histUnion)
               + Set.size (Set.difference histUnion truth)
        modifyIORef' visWinDriftRef (+ d)
        modifyIORef' visWinOracleRunsRef (+ 1)
    -- EVICTSPLIT leaf 7 'paFull' (MAP/SET): the OUTER 5-way union only — visSet's
    -- own 9-way history union is already isolated as visUnionMs immediately above,
    -- so the two never double-count. The force itself is pre-existing (increment-1's
    -- gated assembly); the stamps only bracket it.
    --
    -- PROTECT-UNION rung 4 PREREG SPAN-MEANING CHANGE: on the relocated arm the outer
    -- 5-way union does not exist in Haskell, so this leaf measures nothing and reads ~0.
    -- The union work now happens inside the demote pick (a 3-way merge of sorted vectors,
    -- charged to evictSweepMs) and the SIZE is a lazy scalar demanded only by the log
    -- lines. F3 (anti-shuffle) is therefore judged on paFull + paDist + evictSweepMs
    -- together. ⛔ Re-adding an unconditional `Set.size fullProtect` here would force BOTH
    -- engine materialisers on every gated pass and silently revert rungs 1, 2 and 4 at
    -- once, while every counter kept looking healthy.
    esFpA <- esNow
    if protUnionOn then pure () else Set.size fullProtect `seq` pure ()
    esFpB <- esNow
    writeIORef evPaFullTkRef $! (esFpB - esFpA)
  -- PROTECT-UNION rung 4 — the |fullProtect| SCALAR, as a THUNK.
  -- Every remaining consumer of the size is a LOG LINE ([MeshLRU] on frames that actually
  -- evicted, mod-600 [TAM-WARM-LRU], mod-60 [ColdDiag]), so the union size is computed
  -- only when one of them fires — not once per gated pass. Demanding it costs one crossing
  -- carrying the remainder (visSet-dominated) plus an engine-side merge; it never
  -- materialises fp or dp back into Haskell.
  -- Single-forcer by construction, same argument as rung 1's 'frustumProtect': every
  -- demand site runs inline on this thread inside THIS pass, and the thunk is never parked
  -- in a cross-frame ref. 'unsafeInterleaveIO' (not 'unsafePerformIO') because the payload
  -- READS AND WRITES MUTABLE ENGINE STATE and must stay anchored in this IO sequence.
  fullProtectN <- if protUnionOn
                    then unsafeInterleaveIO (PS.protectUnionSize protFlags fullProtectExtra)
                    else pure 0
  let fullProtectSizeOf = if protUnionOn then fullProtectN else Set.size fullProtect
  -- ═══ E1S T-2: the distance union's gate, counters and O1a ═══
  -- 'wantDist' is deliberately the SAME predicate that governs fullProtect's force, because
  -- fullProtect is the distance set's only per-frame consumer. The counters are therefore
  -- exact rather than inferred. Under =0 the value was already forced at the shard site, so
  -- dpSkip is structurally 0 — which is P2's flip.
  let wantDist = not evictGateOn || wantProtect
  if wantDist
    then modifyIORef' evDpBuildRef (+ 1)
    else modifyIORef' evDpSkipRef  (+ 1)
  -- EVICTSPLIT leaf 8 'paDist' (MAP/SET): the shard-superset union force. Pre-existing
  -- force (E1S T-2's gate); stamps only. 0 when wantDist is False.
  -- DP-RELOCATE rung 2 PREREG SPAN-MEANING CHANGE: on the relocated arm the superset
  -- union no longer exists in Haskell, so this leaf measures a scalar read and goes to
  -- ~0. That is the rung's deliverable, not a lost measurement — F3 (anti-shuffle) is
  -- judged on paDist + distProt + protAsm together, and 'dpSizeN' above already paid for
  -- whatever the engine did. ⛔ Re-adding `Set.size distanceProtect` here would force the
  -- materialiser thunk on every gated pass and silently revert the rung.
  when wantDist $ do
    esDpA <- esNow
    if PS.dpRelocateOn then dpSizeOf `seq` pure ()
                       else Set.size distanceProtect `seq` pure ()
    esDpB <- esNow
    writeIORef evPaDistTkRef $! (esDpB - esDpA)
    -- OPT-OUT arm only: the set was just forced for the bracket above, so its size is
    -- already paid for and recording it adds nothing. This is the row on which
    -- 'evPaDistMs ~ dpSizeN' is fitted for the baseline arm -- and the rows where
    -- evPaDistMs is non-zero are exactly these, so the fit has data where it matters.
    unless PS.dpRelocateOn $ PS.dpNoteSize (Set.size distanceProtect)
  -- O1a: diff the value the consumer got against the eager companion built at the shard
  -- site BEFORE the shard's IORef writes advanced. Armed on BOTH arms.
  do
    mEager <- readIORef evDpOracleEagerRef
    case mEager of
      Nothing -> pure ()
      Just eagerDp -> do
        let !drift = Set.size (Set.difference distanceProtect eagerDp)
                   + Set.size (Set.difference eagerDp distanceProtect)
        modifyIORef' evDpCmpRef   (+ Set.size eagerDp)
        modifyIORef' evDpIdentRef (+ drift)
        when (drift /= 0) $ do
          putStrLn $ "[EVICTGATE-ORACLE-MISM] frame=" ++ show frameCount
            ++ " kind=dp eager=" ++ show (Set.size eagerDp)
            ++ " got=" ++ show (Set.size distanceProtect)
            ++ " symDiff=" ++ show drift
          hFlush stdout
        writeIORef evDpOracleEagerRef Nothing
  -- O1 SET-IDENTITY ORACLE (profiling-only, built passes only). Rebuild the protect
  -- union FROM SCRATCH out of its components -- including a from-scratch
  -- 'Set.union curVis (Set.unions history)' rather than reusing the visSet binding --
  -- and diff it BOTH ways against the set the eviction tiers will actually receive.
  -- MUST be 0. This is an algebraic identity, not an approximation, so a nonzero is a
  -- coding bug in the lazy binding and never a tolerance to be tuned. (Under
  -- OPENGIRL_EVICT_INCR=1 it additionally cross-checks the maintained history union
  -- against its ground truth -- that is visIncrDrift's job; the incr path is
  -- default-OFF, so by default oracleVis is the same expression the binding uses.)
  when (evictProfile2On && wantProtect && not ST.stampSkipLegacyVis) $ do
    let !oracleVis  = Set.union curVis_ (Set.unions history_)
        !oracleFull = Set.unions [oracleVis, frustumProtect, distanceProtect, selfAttachProtect, hoverProtect]
        !d = Set.size (Set.difference oracleFull fullProtect)
           + Set.size (Set.difference fullProtect oracleFull)
    modifyIORef' epProtectIdentityRef (+ d)
  epTProtect <- epNow
  -- PROTECT-COLLAPSE diagnostic (2026-06-01): every 600 frames, log how far the
  -- avatar-center has drifted from the live camera-center and the resulting
  -- distanceProtect size. Confirms the stale-avatar root cause (avCamDist grows while
  -- the union keeps distProtect healthy) and validates the union fix over a long soak.
  -- [EVICTPROF2] telemetryMs (1/4): mod-600 [ProtectDiag] block (Set.size scans + I/O).
  epTel1A <- epNow
  when (frameCount `mod` 600 == 0 && frameCount > 0) $ do
    -- [SELFMOVE] STUCK witness (2026-08-06, zombie2 forensics). THE line that
    -- names the 17:37 primary symptom. On 2026-08-06 the owner supplied 1381
    -- frames of movement input at Firestorm Social Island (more than at any
    -- other region that session) and his avatar did not move one metre for 6½
    -- minutes — while the event queue, the UDP circuit and the 10 Hz
    -- AgentUpdate heartbeat were all provably healthy. Reconstructing that took
    -- a hand-correlation of [2CV2] avMov against [ProtectDiag] avPos across
    -- 80k lines. This does the correlation in-place, so the next occurrence
    -- announces itself.
    --   fires only when input was held AND position never moved ⇒ silent while
    --   standing still (no input) and silent while walking (position changes).
    do let posNow = (round avX :: Int, round avY :: Int, round avZ :: Int)
       inFrames <- atomicModifyIORef' selfMoveInputFramesRef (\n -> (0, n))
       (lastPos, unchangedWins) <- readIORef selfMoveStuckRef
       let samePos = lastPos == Just posNow
           wins    = if samePos then unchangedWins + 1 else 0
       writeIORef selfMoveStuckRef (Just posNow, wins)
       when (inFrames >= 60 && samePos) $ do
         putStrLn $ "[SELFMOVE] *** STUCK: " ++ show inFrames
                 ++ "/600 frames of movement input, self position UNCHANGED at "
                 ++ show posNow ++ " for " ++ show wins
                 ++ " consecutive window(s) — the sim is not moving this agent ***"
         hFlush stdout
    let dca = avX - camX; dcb = avY - camY; dcc = avZ - camZ
        avCamDist = sqrt (dca*dca + dcb*dcb + dcc*dcc) :: Float
    putStrLn $ "[ProtectDiag] f=" ++ show frameCount
            ++ " myAvatar=" ++ (case myAvatar of Just _ -> "Y"; Nothing -> "N")
            ++ " avPos=(" ++ show (round avX :: Int) ++ "," ++ show (round avY :: Int) ++ "," ++ show (round avZ :: Int) ++ ")"
            ++ " camPos=(" ++ show (round camX :: Int) ++ "," ++ show (round camY :: Int) ++ "," ++ show (round camZ :: Int) ++ ")"
            ++ " avCamDist=" ++ show (round avCamDist :: Int)
            ++ " distProtect=" ++ show dpSizeOf
            ++ " frustumProtect=" ++ show (Set.size frustumProtect)
            ++ " vis=" ++ show (Set.size visSet)
    hFlush stdout
  epTel1B <- epNow
  when evictProfile2On $ modifyIORef' epTelemetryRef (+ epTicksToMs epTel1A epTel1B)
  -- [PROTECT-MARGIN] (design §7, 2026-08-01) — THE measurement that decides rung 1 vs
  -- rung 3. mod-60 cadence (60 is even, so it always lands on a pass frame; 60 render
  -- frames ~ 30 eviction passes). Each component set is differenced against
  -- frustumProtect: what does it add BEYOND the view cone?
  --
  --   margin = |fullProtect| - |frustumProtect|   (the whole protect algebra's yield)
  --   dVis / dDist / dSelf / dHover               (per-component attribution of it;
  --                                                these OVERLAP — Σd >= margin)
  --   visUnionMs / visRestMs                      (the free rider — F1's direct
  --                                                falsifier, measured pre-code)
  --   atlasV / atlasI                             (regime tag: §7 requires the churn
  --                                                run to sit in the 90-100% band)
  --
  -- The parked-camera null to beat is margin ~= 27 (§2d). Report p50/p90/max under
  -- churn, never the mean. Charged to telemetryMs so the [EVICTPROF2] tiling stays
  -- exact. The regime tag reuses the hoisted 'atStats' — the SAME snapshot the fire
  -- prediction was made from, so a row's regime and its gate decision can never
  -- disagree (increment-1 moved that read above this block; before the hoist this
  -- needed its own FFI call).
  --
  -- INCREMENT-1 interaction, by design: 'mod 60 == 0' is inside 'telemetryDue', so
  -- this line is only ever emitted on a pass where the protect set was BUILT. It can
  -- therefore never defeat the gate, and 'fired=' below records whether this
  -- particular row is a genuine firing pass or a telemetry-forced build — the churn
  -- corpus needs that split to read F1 (which is stated over NON-firing frames).
  epPmA <- epNow
  when (protectMarginOn && TPH.telDue 60 13 frameCount && frameCount > 0) $ do
    nPrev <- readIORef protectMarginCountRef
    when (nPrev <= protectMarginCap) $ do
      writeIORef protectMarginCountRef $! (nPrev + 1)
      if nPrev == protectMarginCap
        then do
          putStrLn $ "[PROTECT-MARGIN] CAP reached (" ++ show protectMarginCap
                  ++ " samples) — instrument silenced; OPENGIRL_PROTECT_MARGIN_CAP raises it"
          hFlush stdout
        else do
          vuTk  <- readIORef evVisUnionTkRef
          vsTk  <- readIORef evVisSetTkRef
          let pmSt = atStats
              tkMs t = fromIntegral t * 1000.0 / fromIntegral evictProfFreq :: Double
              sf3 x  = showFFloat (Just 3) (x :: Double) ""
              pct u c = if c > 0 then round (100.0 * fromIntegral u / fromIntegral c :: Double) :: Int else 0
              !fpN    = Set.size frustumProtect
              !fullN  = Set.size fullProtect
              !dVis   = Set.size (Set.difference visSet            frustumProtect)
              !dDist  = Set.size (Set.difference distanceProtect   frustumProtect)
              !dSelf  = Set.size (Set.difference selfAttachProtect frustumProtect)
              !dHover = Set.size (Set.difference hoverProtect      frustumProtect)
              !vuMs   = tkMs vuTk
              !vsMs   = tkMs vsTk
          putStrLn $ "[PROTECT-MARGIN] f=" ++ show frameCount
                  ++ " fp=" ++ show fpN
                  ++ " full=" ++ show fullN
                  ++ " dVis=" ++ show dVis
                  ++ " dDist=" ++ show dDist
                  ++ " dSelf=" ++ show dSelf
                  ++ " dHover=" ++ show dHover
                  ++ " margin=" ++ show (fullN - fpN)
                  ++ " visUnionMs=" ++ sf3 vuMs
                  ++ " visRestMs=" ++ sf3 (vsMs - vuMs)
                  ++ " visSetMs=" ++ sf3 vsMs
                  ++ " atlasV%=" ++ show (pct (ausVertexUsedBytes pmSt) (ausVertexCapacity pmSt))
                  ++ " atlasI%=" ++ show (pct (ausIndexUsedBytes pmSt) (ausIndexCapacity pmSt))
                  -- fired=1 => a trigger was predicted this pass (the protect set
                  -- would have been built anyway); fired=0 => telemetry-forced build,
                  -- i.e. a row that F1's "non-firing frames" population is about.
                  ++ " fired=" ++ (if willEvict then "1" else "0")
                  ++ " n=" ++ show (nPrev + 1) ++ "/" ++ show protectMarginCap
          hFlush stdout
  epPmB <- epNow
  when evictProfile2On $ modifyIORef' epTelemetryRef (+ epTicksToMs epPmA epPmB)
  -- Wave-B tiling: protAsmMs = touch-end → LOD-reconcile-gate span (the atlas/frame
  -- -stat FFI reads + the pressure/lodBias let, which is forced by setLodBias + the
  -- GATED fullProtect/visSet union force). Reuses evTouchEnd start. INCREMENT-1: the
  -- span boundaries are unchanged, so on a gate-SKIPPED pass this lane must SHRINK by
  -- the union cost. If it shrinks and otherMs/evictSweepMs grow to match, the cost
  -- migrated into a lazy thunk instead of disappearing — that is falsifier F3.
  evAsmEnd <- queryPerformanceCounter
  writeIORef evProtAsmTkRef $! (evAsmEnd - evTouchEnd)
  -- ═══ [VISWIN] mod-600 engagement + oracle line (default-ON) ═══
  -- ⚠ DELIBERATELY PLACED AFTER the protAsmMs stamp closes. protAsmMs is the parent this
  -- rung reduces; charging even a 1-in-600 diagnostic putStrLn to it would contaminate the
  -- statistic the rung is gated on. Same discipline as the oracle above, which sits
  -- outside the visUnionMs bracket.
  --
  -- P4 anti-vacuity: 'reads' must be non-zero (the cache actually served the pass-top),
  -- 'cheap' must dominate 'rebuild' (the O(1) suffix drop is the path this rung exists
  -- for; ~1 rebuild per K pushes is the expected flip rate), and 'desync' must be 0
  -- (single-writer state -- a non-zero means the cache stopped describing the window and
  -- the mechanism is silently a no-op behind the from-scratch fallback).
  -- C1: drift MUST be 0 with oracleRuns > 0.
  when (visWinEnabled && not evictIncrEnabled
        && TPH.telDue 600 93 frameCount && frameCount > 0) $ do
    vwT <- readIORef visWinRef
    rd  <- readIORef visWinReadsRef
    dsy <- readIORef visWinDesyncRef
    chp <- readIORef visWinCheapRef
    rbd <- readIORef visWinRebuildRef
    dft <- readIORef visWinDriftRef
    orn <- readIORef visWinOracleRunsRef
    putStrLn $ "[VISWIN] f=" ++ show frameCount
            ++ " reads=" ++ show rd ++ " desync=" ++ show dsy
            ++ " cheap=" ++ show chp ++ " rebuild=" ++ show rbd
            ++ " oracleRuns=" ++ show orn ++ " drift=" ++ show dft
            ++ " k=" ++ show visHistoryK
            ++ " winN=" ++ show (vwLen vwT)
            ++ " sufN=" ++ show (length (vwSufs vwT))
            ++ " newN=" ++ show (vwNewN vwT)
    hFlush stdout
  -- Per-LOD atlas residency: swap in-frustum rigged meshes to their distance-
  -- appropriate LOD (single resident slot, decode-on-demand from the disk-cached
  -- asset).
  --
  -- ⛔ COMMENT CORRECTED 2026-08-13 (E1S). This line previously read "Default OFF
  -- (OPENGIRL_LOD_RECONCILER) → immediate no-op." That is FALSE and has been for a long
  -- time: :1171 in this same file describes the same flag as "opt-out-disabled
  -- (OPENGIRL_LOD_RECONCILER=0)", i.e. DEFAULT-ON — which is what the project's default-on
  -- hard rule mandates and what the measured 2.633 ms settled cost of this bracket requires.
  -- A stale "this is off" comment on the largest remaining stretch of the eviction pass is
  -- exactly how a bottleneck stays unranked. (False-comment class.)
  -- DEFAULT-ON, opt-out OPENGIRL_LOD_RECONCILER=0. Render-thread
  -- only; runs here (eviction precedes draw) so swaps land before this frame's draw.
  -- The frustumProtect set is the in-view mesh UUIDs; objectsRaw gives each owning
  -- object's position + scale (radius), camera in SL coords.
  --
  -- THROTTLE (brick #3, 2026-06-14): the reconcile + its closeSelf/inFrustum folds are
  -- the dominant chunk of the even-frame eviction tail (~30ms + ~9ms). Run it every Nth
  -- even-frame (default 4 → every 8th render frame) instead of every even frame, with a
  -- FORCE override when the in-frustum mesh-set size jumps (TP / big visibility change)
  -- so LODs still settle promptly when the scene actually changes. The whole block is
  -- gated, so closeSelf/inFrustum (which feed ONLY this reconcile) are skipped too on
  -- throttled frames — closeSelfMs drops alongside lodReconMs. Default-ON; =0 → every
  -- even frame (prior behavior, bit-for-bit). No correctness impact (see notes on the
  -- throttle flags above) — only a few-frame LOD-pop lag.
  lodReconLastFp <- readIORef lodReconLastFpSizeRef
  -- FP-RELOCATE: the scalar. This one runs on EVERY pass and drives 'lodSizeJump' /
  -- 'runReconcile', so forcing the set here would defeat the whole rung.
  let curFpSize    = fpSizeN
      -- RELATIVE force-delta (2026-07-31): scale the force-run trigger with the
      -- in-frustum set instead of comparing a bare 24 against ~1400 entries (1.7%),
      -- which made the exception path fire as steady state. Floored at the absolute
      -- lodReconForceDelta so scenes under 480 in-frustum entries are unchanged.
      -- Derivation + measured fire rates: see 'lodReconForceDeltaDiv'.
      lodForceDelta = max lodReconForceDelta (curFpSize `div` lodReconForceDeltaDiv)
      lodSizeJump  = abs (curFpSize - lodReconLastFp) >= lodForceDelta
      -- MOD-8 STAGGER: phase = even-floor(lodReconEveryEven) — always an even
      -- residue < the modulus, so it always lands on an eviction-pass frame
      -- (default period 8 → phase 4; never starves). See lodReconStaggerOn.
      lodReconPhase = if lodReconStaggerOn then 2 * (lodReconEveryEven `div` 2) else 0
      lodModDue    = frameCount `mod` (2 * lodReconEveryEven) == lodReconPhase
  -- L1 (OPENGIRL_LODRECON_EPS, DEFAULT-OFF opt-IN; HELD): when the PERIODIC reconcile is due
  -- but the camera has not moved past lodReconEpsM, the scene population (struct-gen) is
  -- unchanged, and the hard re-run floor has not elapsed, ELIDE the periodic pass. Gated on
  -- lodReconThrottleOn so lodEpsSkip⟹runReconcile is impossible (no double-run). lodSizeJump
  -- is NEVER elided (correctness). NOT output-neutral at a moving crowd → bounded-deferral,
  -- eyes-class (see lodReconEpsEnabled). OFF path: pure False, zero cameraRef/struct-gen touch.
  lodEpsSkip <-
    if not (lodReconThrottleOn && lodReconEpsEnabled && lodModDue && not lodSizeJump)
      then pure False
      else do
        (bx,by,bz,bgen,bframe) <- readIORef lodReconCamBaselineRef
        curGen <- sceneGetStructGeneration
        let !dx = camX - bx; !dy = camY - by; !dz = camZ - bz
        pure $! (dx*dx + dy*dy + dz*dz) <= lodReconEpsM * lodReconEpsM
             && curGen == bgen
             && frameCount - bframe < lodReconEpsMaxFrames   -- L1-a floor
  let runReconcile = not lodReconThrottleOn || lodSizeJump || (lodModDue && not lodEpsSkip)
  -- On an ELIDED periodic pass keep any in-flight off-thread LOD swaps draining (prevents a
  -- mid-swap sticking across the elision; self-quiesces to a depth==0 no-op) and count the skip.
  when lodEpsSkip $ do
    applyReadyLODSwaps meshCache
    when evictProfile2On $ modifyIORef' epLodEpsSkipRef (+ 1)
  when (lodReconcilerEnabled && runReconcile) $ do
    writeIORef lodReconLastFpSizeRef curFpSize
    -- ═══ I-LODCHURN (2026-08-13) — BEHAVIOUR-FREE. Prices the successor, takes nothing. ═══
    -- See the ref block for the full note, including the honest limit: the in-frustum proxy
    -- is (size, min, max) -- O(log n), NOT a signature -- so 'sameAll' is an UPPER BOUND on
    -- the elidable fraction. A LOW reading closes the lane; a high one licenses building a
    -- real signature, not shipping an elision.
    do
      lcGen  <- sceneGetStructGeneration
      lcPrev <- readIORef lodChurnLastRef
      -- FP-RELOCATE: Set.findMin / Set.findMax without materialising the set — this is a
      -- reconcile-pass-cadence read of the sorted vector's two ends ('engine_fp_minmax'),
      -- and it is the LAST hot-path consumer that would otherwise have forced the thunk.
      lcMinMax <- if fpRelocateOn
                    then fpEngineMinMax
                    else pure (if Set.null frustumProtect
                                 then Nothing
                                 else Just (Set.findMin frustumProtect, Set.findMax frustumProtect))
      let !lcCur = (lcGen, camX, camY, camZ, curFpSize, lcMinMax)
      modifyIORef' lodChurnFiresRef (+ 1)
      case lcPrev of
        Nothing -> pure ()      -- first fire has no predecessor: counted in fires, nothing else
        Just (pGen, pX, pY, pZ, pN, pMM) -> do
          let sGen = pGen == lcGen
              sCam = pX == camX && pY == camY && pZ == camZ
              sFp  = pN == curFpSize && pMM == lcMinMax
          when sGen $ modifyIORef' lodChurnSameGenRef (+ 1)
          when sCam $ modifyIORef' lodChurnSameCamRef (+ 1)
          when sFp  $ modifyIORef' lodChurnSameFpRef  (+ 1)
          when (sGen && sCam && sFp) $ modifyIORef' lodChurnSameAllRef (+ 1)
      writeIORef lodChurnLastRef (Just lcCur)
    -- L1: capture the eps baseline (cam pos + struct-gen + frame) at each REAL run so the next
    -- check measures cumulative drift from here. Enabled-only (OFF never reads/writes it).
    when lodReconEpsEnabled $ do
      g <- sceneGetStructGeneration
      writeIORef lodReconCamBaselineRef (camX, camY, camZ, g, frameCount)
    -- PIN_RENDER: the entire self/spine/admit/reconcile stage is one engine call.
    epLodA <- queryPerformanceCounter
    writeIORef evLpGateTkRef $! (epLodA - evAsmEnd)
    ((spineN,_,_,deferredN),spans) <- runEngineLODReconcile meshCache riggedLodMinRadius
      selfLidsRecomputeEvery repromotePerFrame repromoteBudgetEnabled
      (maybe 0 soLocalID myAvatar) lodSizeJump camX camY camZ
    epLodC <- queryPerformanceCounter
    let tk i = fromIntegral (spans !! i)
        selfTk = tk 0 + tk 1
        spineTk = tk 2
        budgetTk = tk 3
        epLodB = epLodA + selfTk + spineTk + budgetTk
    writeIORef evLpSelfTkRef $! (if evictSplitOn then selfTk else 0)
    writeIORef evLpSpineTkRef $! (if evictSplitOn then spineTk else 0)
    writeIORef evLpBudgetTkRef $! (if evictSplitOn then budgetTk else 0)
    when evictSplitOn $ modifyIORef' evExamNRef (+ spineN)
    modifyIORef' frustGraceDeferredRef (+ deferredN)
    (lcExam,lcSurv,lcCand,lcDisp) <- takeLodReconCounters
    writeIORef evLodCntRef (lcExam,lcSurv,lcCand,lcDisp)
    modifyIORef' evActNRef (+ lcDisp)
    writeIORef evCloseSelfTkRef $! (epLodB-epLodA)
    writeIORef evLodReconTkRef $! (epLodC-epLodB)
    when evictProfile2On $ do
      modifyIORef' epCloseSelfRef (+ epTicksToMs epLodA epLodB)
      modifyIORef' epLodReconRef (+ epTicksToMs epLodB epLodC)
  -- Wave-B tiling: lodPresMs = protAsm-end → here span = the WHOLE per-LOD reconcile
  -- block (gate + closeSelf + inFrustum + runEngineLODReconcile). closeSelfMs + lodReconMs
  -- (Wave-A) are FINER sub-slices of this. 0 on throttled frames (the when-block is
  -- skipped, so the span is just the cheap gate). Reuses evAsmEnd start.
  evReconEnd <- queryPerformanceCounter
  writeIORef evLodPresTkRef $! (evReconEnd - evAsmEnd)
  -- EVICTSPLIT: on a THROTTLED / disabled pass the reconcile body never ran, so
  -- lpGate was not written inside it. Define the leaf here instead: the whole
  -- lodPres span WAS the gate. Without this the four lodPres leaves would sum to 0
  -- against a non-zero parent on ~7 of every 8 passes and the tiling bar would read
  -- a 100 % residual for a reason that is bookkeeping, not measurement.
  unless (lodReconcilerEnabled && runReconcile) $
    writeIORef evLpGateTkRef $! (evReconEnd - evAsmEnd)
  -- L1 DRIFT ORACLE (read-only, POST-timing so lodPresMs reflects the CHEAP skip): on an
  -- eps-elided periodic pass under profiling, rebuild the exact inFrustum LOD-input (reusing
  -- the memoized self-LID set — benign staleness for a gauge; self/heads are effDist=0→HIGH,
  -- rarely a drift candidate) and count how many real swaps the skip elided. Accumulated into
  -- epLodEpsDriftRef; the ship-gate is "bounded + recovered ≤ lodReconEpsMaxFrames", NOT ==0.
  when (lodEpsSkip && evictProfile2On) $ do
    frustumLidsCached <- readIORef frustumLidsCacheRef
    selfLidsMemo      <- ESR.selfMemo
    -- [LPSPINE] destructured for the widened cache, but the PREDICATE IS DELIBERATELY LEFT
    -- as the plain membership test: this shadow is the L1 eps drift oracle's ground truth,
    -- and an oracle that adopts the mechanism it is meant to check is not an oracle. It
    -- runs only under OPENGIRL_EVICTPROF2 on eps-elided passes, so its cost is not on the
    -- ship path.
    let shadowInFrustum =
          [ (mid, effDist, radius)
          | (lid, _) <- frustumLidsCached
          , Just so  <- [Map.lookup lid objectsRaw]
          , Just mid <- [soMeshID so]
          , Set.member mid frustumProtect
          , let dx = soPosX so - camX; dy = soPosY so - camY; dz = soPosZ so - camZ
                dist = sqrt (dx*dx + dy*dy + dz*dz)
                sx = soScaleX so; sy = soScaleY so; sz = soScaleZ so
                radius = max riggedLodMinRadius (sqrt (sx*sx + sy*sy + sz*sz) / 2)
                isSelf = Set.member mid selfAttachProtect || Set.member (soLocalID so) selfLidsMemo
                headAp = attachmentIDFromState (soState so)
                isHead = headAp == 2 || (headAp >= 11 && headAp <= 17)
                          || headAp == 39 || (headAp >= 47 && headAp <= 52)
                effDist = if isSelf || isHead then 0 else dist
          ]
    d <- lodReconcileShadowCount meshCache shadowInFrustum
    modifyIORef' epLodEpsDriftRef (+ d)
  -- RE-FIT (Increment 3): under sustained VRAM pressure, shrink already-resident
  -- textures sharper than pressure wants down to the pressure target, in place
  -- (small replaces big → net VRAM drop). Self EXEMPT (full quality). Default ON
  -- (OPENGIRL_TEX_REFIT=0 opts out, TextureCache.hs 'texRefitEnabled'; corrected A13 rung 2,
  -- 2026-12-13 — this line said "Default OFF"); the vramRatio fire gate + per-uuid cooldown throttle it,
  -- and the decode-path sticky floor (release 0.80) gives hysteresis vs refinement.
  -- Render-thread only (eviction runs here). Self-texture set = every texture on
  -- the self-localID closure UNION the baked-TE body (ucAgentId) — GAP-B belt+braces.
  -- VRAM residency (Step 2b): publish the FAST VRAM ratio (synchronous engine byte
  -- counter, no driver-heap lag) for the re-fit loop to steer its pressure floor on.
  -- The lagged vramRatio stays pinned at saturation; the fast sensor reflects a
  -- demote's freed bytes the same frame, so the loop converges to the set-point
  -- instead of pinning at the latch. Published every frame (the pass reads it).
  -- [EVICTPROF2] atlasStatMs (2/3): the per-even-frame FAST VRAM-byte sensor FFI read
  -- (synchronous engine texture-live-bytes counter). Same atlas/residency-stat family.
  epAs2A <- epNow
  liveBytesFast <- rendererTextureLiveBytes
  epAs2B <- epNow
  when evictProfile2On $ modifyIORef' epAtlasStatRef (+ epTicksToMs epAs2A epAs2B)
  let vramFastRatio = if vramBudMB > 0
                        then (fromIntegral liveBytesFast / (1024 * 1024)) / vramBudMB
                        else vramRatio  :: Double
  setTextureVramFast (realToFrac vramFastRatio)
  -- [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19): the governor's drift-corrected DEVICE fraction +
  -- its release line, for the SHARPEN gate only (sharpenPassEligible). The demote gate below and
  -- the refit pressure floor keep vramFastRatio, which F1 made true texture bytes. PIN_RENDER:
  -- one FFI read of render-thread engine scalars, on hs-render inside this pass (no thunk domain).
  setTextureVramDevice =<< rendererTextureDeviceFrac
  -- VRAM residency (Step 2b perf): ADAPTIVE rate-limit — the pass does disk reads + GPU
  -- decodes on the render thread, so its cadence scales with demand (snap to MIN under
  -- sustained demote work, ramp toward MAX when idle) instead of firing every frame.
  lastRefitPassF   <- readIORef refitPassFrameRef
  curRefitInterval <- readIORef refitPassIntervalRef
  -- SHARPEN (2026-06-09): the demote side keeps its lagged vramP > 0.80 fire gate;
  -- the new sharpen side fires only below the 0.72 sticky release on the FAST
  -- sensor (sharpenPassEligible — published just above via setTextureVramFast).
  -- The 0.72-0.80 band is a dead zone → up/down hysteresis, no fighting. Either
  -- eligibility invokes the ONE pass entry point; the pass builds each candidate
  -- side only under its own gate (demoteEligible passed through).
  -- ⚠ 2026-07-04 correction: the dead-zone premise above is STALE — sharpen's gate
  -- was later raised to the 0.88 hard ceiling (ed0c735b coarse-ground fix) and the
  -- two sides read DIFFERENT sensors (lagged vs fast) whose loaded equilibrium
  -- (~88% vs ~78%) straddles both thresholds, so both sides stayed eligible every
  -- pass (_REFIT_RECON_2026-07-04.md). The gap-aware demote gate below
  -- (refitDemoteFastGateOn) closes that.
  -- [EVICTPROF2] atlasStatMs (3/3): per-even-frame sharpen-eligibility engine gate read.
  epAs3A <- epNow
  sharpenOK <- sharpenPassEligible
  epAs3B <- epNow
  when evictProfile2On $ modifyIORef' epAtlasStatRef (+ epTicksToMs epAs3A epAs3B)
  let refitPassDue   = frameCount - lastRefitPassF >= curRefitInterval
      -- Gap-aware demote gate (see refitDemoteFastGateOn): lagged backstop AND fast
      -- pressure. demoteLagged kept separately so suppression is countable.
      demoteLagged   = vramRatio > refitFireThreshold
      demoteEligible = demoteLagged
                    && (not refitDemoteFastGateOn || vramFastRatio >= realToFrac vramSetPoint)
      demoteSuppressed = demoteLagged && not demoteEligible
  epRefitA <- epNow
  rfA <- queryPerformanceCounter
  when (texRefitEnabled && refitPassDue && (demoteEligible || sharpenOK)) $ do
    writeIORef refitPassFrameRef frameCount
    -- [EVICTPROF2] refitT1 (prep): the closeSelfR self-LID fixpoint (now MEMOIZED) + the
    -- selfTexUUIDs full-objectsRaw scan. epNow is 0-cost when the profile flag is off.
    epR1A <- epNow
    let myAvLIDr = maybe 0 soLocalID myAvatar
        -- Byte-identical TWIN of the reconcile 'closeSelf' (same fold over the same
        -- objectsRaw, same convergence test) — memoized in 'refitSelfLidsMemoRef'.
        closeSelfR acc =
          let acc' = Set.union acc (Set.fromList
                       [ soLocalID so | so <- Map.elems objectsRaw
                       , soParentID so `Set.member` acc ])
          in if Set.size acc' == Set.size acc then acc else closeSelfR acc'
        agentIdr = ucAgentId udpCfg
    -- Memoize the fixpoint (30fps rung 1): recompute ONLY on empty / seed-absent /
    -- vanished-LID self-heal (detach/TP) / every 'selfLidsRecomputeEvery'-th pass
    -- (attach/reparent catch-all). Self-sufficient (NOT 'selfLidsMemoRef', which is
    -- throttled + gated on the LOD reconciler). Benign staleness == the LOD memo's;
    -- steady-state is mutation-free so the memo == a fresh fixpoint (byte-identical
    -- [Refit] stream). Runs regardless of the profile flag (the memo is the optimization).
    selfLidsR <-
      if myAvLIDr == 0
        then pure Set.empty
        else do
          memo <- readIORef refitSelfLidsMemoRef
          pass <- readIORef refitSelfLidsPassRef
          let !pass'      = pass + 1
              -- self-heal short-circuits on the first vanished LID (memo is ~10-30 LIDs)
              memoLidGone = Set.foldr (\l acc -> not (Map.member l objectsRaw) || acc) False memo
              memoStale   = not (Set.member myAvLIDr memo) || memoLidGone
              recompute   = Set.null memo || memoStale
                         || pass' `mod` selfLidsRecomputeEvery == 0
          writeIORef refitSelfLidsPassRef pass'
          if recompute
            then do
              let !s = closeSelfR (Set.singleton myAvLIDr)
              Set.size s `seq` writeIORef refitSelfLidsMemoRef s
              pure s
            else pure memo
    -- selfTexUUIDs is rebuilt FRESH every pass (deliberately NOT memoized): it also
    -- depends on per-self-object texture-ID CONTENT (outfit texture swaps — no structural
    -- signal) and on the soFullID==agentId baked-body belt+braces (a re-LID edge), neither
    -- covered by the LID-closure invalidation — a stale copy would silently mis-exempt
    -- textures. It reads the MEMOIZED selfLidsR, so the expensive fixpoint is still saved.
    -- REFITPREP rung 7 (2026-09-09): under the S6 slim marshal only avatar rows (and
    -- the self-HUD full-tier prims) carry soTextureIDs, so this set is the self avatar's
    -- bakes -- yet the scan walked every objectsRaw row (~1 ms per pass) to find them.
    -- Relocated arm: look the memoized self-LID closure up directly. The closure's seed
    -- IS the avatar's lid, so the @soFullID == agentId@ belt+braces clause is covered
    -- whenever the avatar has a lid; the @myAvLIDr == 0@ startup case keeps the scan.
    -- Same rows -> same Set.fromList -> byte-identical. ORACLE compares against the
    -- scan (stD on [EVSTAGE]); NEGCTL drops the minimum of the relocated set.
    let selfTexScan = Set.fromList
          [ tid
          | so <- Map.elems objectsRaw
          , Set.member (soLocalID so) selfLidsR || soFullID so == agentIdr
          , tid <- soTextureIDs so ]
        selfTexFast0 = Set.fromList
          [ tid
          | lid <- Set.toList selfLidsR
          , Just so <- [Map.lookup lid objectsRaw]
          , tid <- soTextureIDs so ]
        selfTexFast = if FS.refitPrepNegCtlOn && not (Set.null selfTexFast0)
                        then Set.deleteMin selfTexFast0 else selfTexFast0
        selfTexRelocArm = FS.refitPrepRelocateOn && myAvLIDr /= 0
        selfTexUUIDs = if selfTexRelocArm then selfTexFast else selfTexScan
    when (selfTexRelocArm && FS.refitPrepOracleOn) $ do
      let !d = Set.size (Set.difference selfTexFast selfTexScan)
             + Set.size (Set.difference selfTexScan selfTexFast)
      modifyIORef' evStageSelfTexCmpRef (+ 1)
      modifyIORef' evStageSelfTexDriftRef (+ d)
    -- SELFTEX-RECOVER F0 (lane B, 2026-10-05): the self ATTACHMENTS' textures. Under the
    -- slim marshal the closure's attachment rows carry no soTextureIDs, so selfTexUUIDs is
    -- bakes + self-HUD only (beard repro b2: selfTex=25 vs 60 SELF face textures). Read them
    -- from the C store over the SAME memoized closure (~10-30 lids, one shared-lock call);
    -- texture ids + glTF override ids, as the in-frustum reader takes them. Always read, so
    -- the [SELFTEX-RES] witness sees the full SELF set on both arms; runTextureRefitPass
    -- applies it to the exempt set only under OPENGIRL_SELFTEX_RECOVER (default on).
    -- Render thread, inside this pass (PIN_RENDER, no new node).
    selfAttachTex <-
      if Set.null selfLidsR
        then pure Set.empty
        else do
          (_gA, attRows) <- sceneReferencedAssetUuids (Set.toList selfLidsR) 93 32
          pure $! Set.fromList [ u | (texUs, _mats) <- attRows, u <- texUs, not (isNull u) ]
    -- Force the fresh scan so its cost lands in refitT1 (not later inside the pass);
    -- gated so the flag-off path forces it naturally at its consumer instead.
    when evictProfile2On $ Set.size selfTexUUIDs `seq` pure ()
    epR1B <- epNow
    when evictProfile2On $ modifyIORef' epRefitT1Ref (+ epTicksToMs epR1A epR1B)
    -- FRUSTUM RE-ENTRY GRACE (refit-demoter side): also EXEMPT textures that were in
    -- the frustum within the grace window. 'runTextureRefitPass' treats the exempt
    -- set as demote-exempt AND sharpen-excluded (self-baked force-sharpen is a
    -- SEPARATE set), so a recently-left texture holds its current level — no
    -- demote/re-sharpen flap → no refit burst when the crowd rotates back in.
    -- PRESSURE-AWARE identically: above frustGraceHiWater the graced set is empty and
    -- normal demotion resumes (the override pass is COUNTED once per even frame on the
    -- mesh side above, so this side stays silent to avoid double-counting).
    -- GRACEDELETE rung 10 (2026-09-09, owner ruling): the frustum re-entry TEXTURE
    -- exemption is gone. It was provably the empty set since the S6 slim marshal
    -- (2026-07-17): the frustum walk skips avatar rows (draw_builder.cpp c2WalkMt / serial
    -- arm, pcode == PCODE_AVATAR), so no stamped lid is ever a fat-tier row, and only
    -- fat-tier rows carry soTextureIDs -- rung 7 relocated the walk and measured 0 members
    -- on 948 passes, also with a 300 s window. The stamp map (frustGraceStampRef) stays:
    -- the mesh-side evictOldest grace-protect reads it. The exempt set is the self set.
    let gracedTexUUIDs = Set.empty :: Set LLUUID
        refitExempt = Set.union selfTexUUIDs gracedTexUUIDs
    -- ═══ EVICTSPLIT leaf 17 'rfPrep' (ENUMERATION) ═══
    --
    -- rfA -> here: the closeSelfR self-LID fixpoint (memoized) + the selfTexUUIDs
    -- FULL objectsRaw scan + the gracedTexUUIDs IntMap walk. refitT1 already measures
    -- this stretch, but ONLY under OPENGIRL_EVICT_PROFILE2 and it never reaches the
    -- CSV, so on a default leg evOthRefitMs (1.968 ms) is opaque end to end.
    --
    -- ⚠ FORCING CAVEAT (prereg §2). 'Set.size refitExempt' is a force this instrument
    -- ADDS on the default path: gracedTexUUIDs is already strict ('pure $!') but
    -- selfTexUUIDs is only forced 'when evictProfile2On' four lines above. So with the
    -- split ON that scan is charged to rfPrep; with it OFF the identical work is
    -- charged inside runTextureRefitPass at its first demand. Cost MOVES between
    -- rfPrep and rfPass; the parent evOthRefitMs (stamped at rfA/rfB, outside both) is
    -- invariant, which is what the tiling bar checks.
    esRfA <- if evictSplitOn
               then do { Set.size refitExempt `seq` pure (); queryPerformanceCounter }
               else pure 0
    writeIORef evRfPrepTkRef $! (if evictSplitOn then esRfA - rfA else 0)
    -- EVICTSPLIT counter: the prep does TWO full folds over objectsRaw (closeSelfR's
    -- fixpoint step and the selfTexUUIDs comprehension), so this pass examined 2N.
    -- REFITPREP rung 7: on the relocated arm the prep examines only the self closure
    -- (the grace walk is engine-side); the OFF arm keeps its 2N accounting verbatim.
    when evictSplitOn $ modifyIORef' evExamNRef
      (+ (if selfTexRelocArm then Set.size selfLidsR else 2 * Map.size objectsRaw))
    -- runTextureRefitPass measures its own two inner spans (t2 candidate prep, t3 decode/
    -- upload) via the 'epNow' passed in and returns them as raw QPC tick deltas (0 when
    -- the profile flag is off). t2/t3 are sub-slices of refitMs — NOT added to attribAvg.
    ((nDemote, nSharpen, nSelfBake), t2Ticks, t3Ticks) <-
      runTextureRefitPass meTextureCache refitExempt selfAttachTex frameCount demoteEligible epNow
    -- EVICTSPLIT leaf 18 'rfPass' (FFI + ENGINE): the refit pass itself.
    esRfB <- esNow
    writeIORef evRfPassTkRef $! (if evictSplitOn then esRfB - esRfA else 0)
    -- t3 async-refit (2026-07-04) SEMANTIC SHIFT (inv#5): with OPENGIRL_REFIT_ASYNC on
    -- (default), nDemote is a COMPLETED count (demote stays synchronous) but nSharpen /
    -- nSelfBake are ENQUEUED counts (those sides now hand off to the refitWorker pool).
    -- [REFIT-DEMOTE] (2026-11-06, default ON): nDemote is an ENQUEUED count too, except on a
    -- G4 pass (completed here); OPENGIRL_REFIT_DEMOTE_ASYNC=0 = completed, as above.
    -- Keying the cadence on this mixed count is correct — a full sharpen batch (up to
    -- sharpenBatchN=16) is exactly the pressure signal that must snap the interval to MIN
    -- (refit >= refitSnapAt), and completed-count would read ~0 same-frame and ramp to MAX.
    -- With OPENGIRL_REFIT_ASYNC=0 all three are completed counts (legacy semantics).
    let refit = nDemote + nSharpen + nSelfBake
    -- EVICTSPLIT counter: textures actually demoted/sharpened/self-baked = ACTED ON.
    when evictSplitOn $ modifyIORef' evActNRef (+ refit)
    when demoteSuppressed $ modifyIORef' refitDemoteSuppressedRef (+ 1)
    when evictProfile2On $ do
      modifyIORef' epRefitT2Ref (+ epTicksToMs 0 t2Ticks)
      modifyIORef' epRefitT3Ref (+ epTicksToMs 0 t3Ticks)
    -- Adapt the cadence to demand: a PRESSURED pass (full batch, refit >= refitSnapAt)
    -- → snap to MIN (keep up with the work); a trickle or idle pass → ramp toward MAX
    -- (back off — the two-sensor equilibrium produces perpetual 1-3-refit trickles that
    -- must NOT pin the cadence at MIN; see refitSnapAt).
    -- [REFIT-DEMOTE] (lane-HP 2026-11-06): while a demote is queued or started on the worker
    -- lane, stay at MIN so the next pass refills the lane as it drains and checks the 500 ms
    -- G4 backstop on time (a pass that is capped out enqueues 0 and would otherwise ramp).
    -- Always False with OPENGIRL_REFIT_DEMOTE_ASYNC=0.
    demoteBusy <- refitDemoteBusy
    let nextRefitInterval = if refit >= refitSnapAt || demoteBusy
                              then refitPassMinInterval
                              else min refitPassMaxInterval (curRefitInterval + refitPassMinInterval)
    writeIORef refitPassIntervalRef nextRefitInterval
    when (refit > 0) $ do
      putStrLn $ "[Refit] f=" ++ show frameCount
              ++ " vramP=" ++ show (round (vramRatio * 100) :: Int) ++ "%"
              ++ " selfTex=" ++ show (Set.size selfTexUUIDs)
              -- refit = nDemote(completed) + nSharpen + nSelfBake; the latter two are
              -- ENQUEUED (not completed) when async is on — see the semantic-shift note above.
              ++ " refit=" ++ show refit
              ++ (if refitAsyncEnabled then " (shp+self=ENQ)" else "")
              ++ " interval=" ++ show curRefitInterval ++ "->" ++ show nextRefitInterval
      hFlush stdout
    -- [RefitDbg] (2026-07-04, gated EVICT_PROFILE2): EVERY executed pass — even refit=0 —
    -- names its per-side gate state + split counts, so an A/B null names its blocker
    -- (sensor-reconciliation design §5). demSuppTotal = cumulative fast-gate suppressions.
    when evictProfile2On $ do
      supp <- readIORef refitDemoteSuppressedRef
      -- t3 async-refit (inv#9): enqueued vs completed + REJECTED (consumed-but-failed) +
      -- staleness/gen drops + pending high-water. The settling fix (2026-07-04): refitRej
      -- counts the admission-latch/disk-miss/refetch fails that were previously invisible —
      -- when it climbs and enq stops racing done, the fail-cooldown + in-flight suppression
      -- are firing. pendHi must stay < 128 (the upload throttle / OOM guard).
      (aEnq, aDone, aRej, aStale, aGenD, aPendHi) <- getRefitAsyncCounters
      putStrLn $ "[RefitDbg] f=" ++ show frameCount
              ++ " vramRatio=" ++ show (round (vramRatio * 100) :: Int) ++ "%"
              ++ " vramFast=" ++ show (round (vramFastRatio * 100) :: Int) ++ "%"
              ++ " demoteElig=" ++ (if demoteEligible then "1" else "0")
              ++ " sharpenElig=" ++ (if sharpenOK then "1" else "0")
              ++ " nDem=" ++ show nDemote ++ " nShp=" ++ show nSharpen
              ++ " nSelf=" ++ show nSelfBake
              ++ " demSuppTotal=" ++ show supp
              ++ " async=" ++ (if refitAsyncEnabled then "1" else "0")
              ++ " refitEnq=" ++ show aEnq ++ " refitDone=" ++ show aDone
              ++ " refitRej=" ++ show aRej
              ++ " staleSkip=" ++ show aStale ++ " genDrop=" ++ show aGenD
              ++ " pendHi=" ++ show aPendHi
              ++ " interval=" ++ show curRefitInterval ++ "->" ++ show nextRefitInterval
      hFlush stdout
  epRefitB <- epNow
  when evictProfile2On $ modifyIORef' epRefitRef (+ epTicksToMs epRefitA epRefitB)
  rfB <- queryPerformanceCounter
  writeIORef evRefitTkRef $! (rfB - rfA)
  -- [EVICTPROF2] telemetryMs (2/4): mod-120 [QualBias]/[VRAMResidency]/[LODRecon] block
  -- (multiple gauge FFI reads + the runTexBooksAudit in-frustum walk + I/O).
  epTel2A <- epNow
  when (evictTel120On && frameCount `mod` 120 == 0 && frameCount > 0) $ do
    (tx0, tx1, tx2, tx3, tx4) <- getTexDiscardHist
    (rgTot, rgMed, rgLow, rgLowest) <- getRiggedLodPresence
    refitTot <- getRefitCount
    putStrLn $ "[QualBias] f=" ++ show frameCount
            ++ " atlasP=" ++ show (round (atlasPressure * 100) :: Int) ++ "%"
            ++ " vramP=" ++ show (round (vramRatio * 100) :: Int) ++ "%"
            ++ " frustumN=" ++ show (round frustumCount :: Int)
            ++ " pBias=" ++ showFFloat (Just 2) pressureBias ""
            ++ " predBias=" ++ showFFloat (Just 2) predictiveBias ""
            ++ " lodBias=" ++ showFFloat (Just 2) lodBias ""
            -- C4 cache-migration: the decode-LOD histogram (count[]/verts[])
            -- was fed by 'bumpDecodeLodHist' in the Haskell decode block that
            -- C3/C4 deleted (decode is now C++ render-thread staging-drain).
            -- The data source is gone, so the fields would print all-zeros —
            -- removed rather than left as silently-dead telemetry. Re-add via
            -- a C++ FFI counter if the LOD distribution is needed again.
            ++ " texDiscard[0/1/2/3/4]=" ++ show tx0 ++ "/" ++ show tx1
            ++ "/" ++ show tx2 ++ "/" ++ show tx3 ++ "/" ++ show tx4
            ++ " riggedLOD[tot/med/low/lowest]=" ++ show rgTot ++ "/" ++ show rgMed
            ++ "/" ++ show rgLow ++ "/" ++ show rgLowest
            ++ " refit=" ++ show refitTot
    -- VRAM residency arc (P0): residency SNAPSHOT (read-only diagnostic). The
    -- engine completeness counter (resident-with-handle / in-frustum total) is
    -- authoritative for grayN; the resDiscard gauge shows the resident level
    -- distribution; vramFast is the synchronous texture-byte sensor the Step-2
    -- loop will steer on (no driver-heap lag). ramP stubbed -1 until Step 6.
    do
      liveBytes <- rendererTextureLiveBytes
      (cmplTotal, cmplResident) <- rendererTextureResidency
      (rd0, rd1, rd2, rd3, rd4, rdAbsent) <- getResidencyGauge meTextureCache
      (sharperFloor, atFloor) <- getScreenFloorGauge meTextureCache
      let liveMB = fromIntegral liveBytes / (1024 * 1024) :: Double
          vramFastPct = if vramBudMB > 0 then liveMB / vramBudMB * 100 else 0
          grayN = if cmplTotal >= cmplResident then cmplTotal - cmplResident else 0
          completePct = if cmplTotal > 0
                        then round (fromIntegral cmplResident / fromIntegral cmplTotal * 100 :: Double) :: Int
                        else 100
      putStrLn $ "[VRAMResidency] f=" ++ show frameCount
              ++ " vramP=" ++ show (round (vramRatio * 100) :: Int) ++ "%"
              ++ " vramFast=" ++ show (round vramFastPct :: Int) ++ "%"
              ++ " liveTexMB=" ++ show (round liveMB :: Int)
              ++ " ramP=-1"
              ++ " complete=" ++ show completePct ++ "%[" ++ show cmplResident
              ++ "/" ++ show cmplTotal ++ "]"
              ++ " grayN=" ++ show grayN
              ++ " resDiscard[0/1/2/3/4]=" ++ show rd0 ++ "/" ++ show rd1
              ++ "/" ++ show rd2 ++ "/" ++ show rd3 ++ "/" ++ show rd4
              ++ " absent=" ++ show rdAbsent
              ++ " sharperThanFloor=" ++ show sharperFloor
              ++ " atFloor=" ++ show atFloor
              ++ " uploadsInFr=" ++ show (fsTexUploadsCompletedInFrustum frameStats)
              ++ "/" ++ show (fsTexUploadsInFrustum frameStats)
    -- C1 (cache-lineage migration): the books-vs-engine audit (runTexBooksAudit)
    -- is RETIRED. It existed to detect the book(CEUploaded, queue-time) vs
    -- engine(m_textureMap, completion-time) divergence; with CEUploaded deleted
    -- (the engine is the single source of truth for RESOLVED — C0) that divergence
    -- class is structurally impossible, so there is nothing to audit/heal.
    when lodReconcilerEnabled $ do
      (lrCnt, (rH, rM, rL, rLo), lkd, swaps) <- getLODReconTelemetry
      -- [MESH-HEAL STEP 1] (lane-HPFEED 2026-11-30): two plain readIORefs on hs-render (no lock,
      -- no disk); the LOD workers own the writes. Appended at the end of the line.
      (lrMiss, lrOther) <- getLodRetryTelemetry
      putStrLn $ "[LODRecon] f=" ++ show frameCount
              ++ " tracked=" ++ show lrCnt
              ++ " resident[hi/med/lo/lowest]=" ++ show rH ++ "/" ++ show rM
              ++ "/" ++ show rL ++ "/" ++ show rLo
              ++ " locked=" ++ show lkd
              ++ " swaps=" ++ show swaps
              ++ " lodMiss=" ++ show lrMiss
              ++ " lodRetryOther=" ++ show lrOther
      when synthLowLodEnabled $ do
        (synSwaps, synUndec, synPct) <- getSynthLodTelemetry
        putStrLn $ "[SynthLOD] f=" ++ show frameCount
                ++ " synthSwaps=" ++ show synSwaps
                ++ " submeshUndecimated=" ++ show synUndec
                ++ " meanVertReduction=" ++ show (round synPct :: Int) ++ "%"
                ++ " atlasP=" ++ show (round (atlasPressure * 100) :: Int) ++ "%"
    -- [FRUSTGRACE] frustum re-entry grace liveness funnel (mod-120). protected =
    -- last-pass grace-protected mesh count; pressureOverrides = # even-frame passes
    -- this window the vramRatio > hiWater override suppressed the grace (the safety
    -- valve — made unmissable); repromoteDeferred = Σ re-entered meshes staged out of
    -- the reconcile input this window. warmStamps/pending are the map/queue depths.
    -- Also prunes the stamp map (expired + objectsRaw-absent = TP/scene-clear heal).
    when frustGraceEnabled $ do
      protN  <- readIORef frustGraceProtectedRef
      povN   <- readIORef frustGracePressureOvRef
      defN   <- readIORef frustGraceDeferredRef
      stamps <- readIORef frustGraceStampRef
      pend   <- readIORef ESR.pendingCount
      -- E1 ship-gate counters (cumulative; see the annotation at the print below).
      gSkipN   <- readIORef evGraceSkipRef
      gBuildN  <- readIORef evGraceBuildRef
      gIdentN  <- readIORef evGraceIdentRef
      gOracleN <- readIORef evGraceOracleNRef
      let cutoff = frameCount - frustGraceFrames
          !stamps' = IntMap.filterWithKey
                       (\lid f -> f > cutoff && Map.member (fromIntegral lid) objectsRaw) stamps
      writeIORef frustGraceStampRef stamps'
      putStrLn $ "[FRUSTGRACE] f=" ++ show frameCount
              ++ " protected=" ++ show protN
              ++ " pressureOverrides=" ++ show povN
              ++ " repromoteDeferred=" ++ show defN
              ++ " warmStamps=" ++ show (IntMap.size stamps')
              ++ " pending=" ++ show pend
              ++ " graceFrames=" ++ show frustGraceFrames
              ++ " hiWater=" ++ show (round (frustGraceHiWater * 100) :: Int) ++ "%"
              -- E1 ship gate (_E1_DESIGN_PREREG_2026-08-11.md §4.1). CUMULATIVE since
              -- process start (NOT windowed like protected/pressureOverrides above) —
              -- the last line of a leg is the leg total, which is what P1/P2/P3 score.
              --   graceSkip  = P1/P2 NEGCTL. MUST be non-zero with the gate on (a zero
              --     makes graceIdentDrift=0 meaningless — the gate never engaged) and
              --     MUST be exactly 0 under OPENGIRL_EVICT_GRACEGATE=0.
              --   graceBuild = must be non-zero in BOTH arms (the gate must never
              --     starve the eviction tiers of a protect set).
              --   skip/(skip+build) = P3, the realised skip rate; pre-registered >=0.85.
              --   graceIdentDrift = P4 set identity. MUST be 0. graceOracleN is its
              --     non-vacuity companion (a drift of 0 against an oracle that only
              --     ever built empty sets proves nothing). Both need PROFILE2=1.
              ++ " graceSkip=" ++ show gSkipN
              ++ " graceBuild=" ++ show gBuildN
              ++ " graceIdentDrift=" ++ show gIdentN
              ++ " graceOracleN=" ++ show gOracleN
              ++ " graceGate=" ++ (if evictGraceGateOn then "1" else "0")
              ++ " graceNegCtl=" ++ (if evictGraceNegCtlOn then "1" else "0")
      writeIORef frustGracePressureOvRef 0
      writeIORef frustGraceDeferredRef 0
    -- ═══ E1S EVICTGATE + I-LODCHURN telemetry (same mod-120 cadence) ═══
    -- CUMULATIVE since process start, like the grace counters above: the last line of a leg
    -- is the leg total, which is what the bars score.
    --   touchInserts = P1. EXACTLY 0 on the gated arm; the OFF arm on the SAME BINARY is its
    --     own positive control and must read touchN per firing pass.
    --   touchN       = non-vacuity. A zero touchInserts against a touch that never had
    --     anything to write proves nothing.
    --   dpSkip/dpBuild = P2/P3/P4. dpSkip MUST be >0 with the gate on and EXACTLY 0 under
    --     OPENGIRL_EVICTGATE=0; dpBuild MUST be >0 in BOTH arms. ★ dpSkip's zero is given
    --     its POWER by the forced-churn leg (OPENGIRL_EVICT_FIREGATE=0, gate ON), where it
    --     must fall to exactly 0 — the leg that tells "nothing happened" from "nothing was
    --     measured".
    --   dpIdentDrift / touchIdentDrift = O1a/O1b. MUST be 0, with their Cmp companions >0.
    --   lodChurn* = I-LODCHURN, behaviour-free. sameAll/fires at settled is the churn-
    --     flatness number for lodPres, the largest remaining stretch. It is an UPPER BOUND
    --     (the fp proxy is size+min+max, not a signature). sameCam must read ~0 on an ORBIT
    --     leg — that is this instrument's own positive control.
    do
      egTI  <- readIORef evTouchInsertsRef
      egTN  <- readIORef evTouchNRef
      egDS  <- readIORef evDpSkipRef
      egDB  <- readIORef evDpBuildRef
      egDI  <- readIORef evDpIdentRef
      egDC  <- readIORef evDpCmpRef
      egTID <- readIORef evTouchIdentRef
      egTC  <- readIORef evTouchCmpRef
      lcF   <- readIORef lodChurnFiresRef
      lcA   <- readIORef lodChurnSameAllRef
      lcG   <- readIORef lodChurnSameGenRef
      lcC   <- readIORef lodChurnSameCamRef
      lcP   <- readIORef lodChurnSameFpRef
      putStrLn $ "[EVICTGATE] f=" ++ show frameCount
              ++ " on=" ++ (if evictGateOn then "1" else "0")
              ++ " negctl=" ++ (if evictGateNegCtlOn then "1" else "0")
              ++ " touchInserts=" ++ show egTI
              ++ " touchN=" ++ show egTN
              ++ " dpSkip=" ++ show egDS
              ++ " dpBuild=" ++ show egDB
              ++ " dpIdentDrift=" ++ show egDI
              ++ " dpCmp=" ++ show egDC
              ++ " touchIdentDrift=" ++ show egTID
              ++ " touchCmp=" ++ show egTC
      putStrLn $ "[LODCHURN] f=" ++ show frameCount
              ++ " fires=" ++ show lcF
              ++ " sameAll=" ++ show lcA
              ++ " sameGen=" ++ show lcG
              ++ " sameCam=" ++ show lcC
              ++ " sameFp=" ++ show lcP
    hFlush stdout
  -- [TAM-CENSUS] TAM INC-2a: banded residency census. INSTRUMENT ONLY — read-only
  -- fold over the same maps 'runTextureRefitPass' already joins, byte-weighted and
  -- banded, printing the design's decision variable f (the byte-fraction of the
  -- resident set carried sharper than the screen can resolve). mod-300 to land on
  -- the SAME frame as the engine's [BC7-AUDIT]/[TEX-AUDIT] lines: liveMB here vs
  -- trueMB there is the census's own validity gate. Opt-IN OPENGIRL_TAM_CENSUS=1
  -- (default OFF since 2026-09-22; see 'tamCensusEnabled').
  when (frameCount `mod` 300 == 0 && frameCount > 0) $
    runTamCensus meTextureCache frameCount
  -- MAT S3 [MAT-MAPS-CENSUS]: the "Sharp material maps" counter, mod-600. Opt-IN
  -- OPENGIRL_MAT_MAPS_CENSUS=1 (gate legs only; see 'mapSharpCensusEnabled').
  when (frameCount `mod` 600 == 0 && frameCount > 0) $
    runMapSharpCensus meTextureCache frameCount
  epTel2B <- epNow
  when evictProfile2On $ modifyIORef' epTelemetryRef (+ epTicksToMs epTel2A epTel2B)
  tOthA <- queryPerformanceCounter   -- [MESHEVICTSPIKE] other-split: end of mod-120 block
  -- C5 cache-migration (eviction-throughput fix): the demote is now FIF-deferred
  -- (fires at frameCount+2) and the candidate SOURCE is the engine tier_state, which
  -- stays HOT until that deferred demote runs. So Tier1's picks remain HOT when Tier2
  -- queries c_mesh_query_oldest_hot in the SAME frame, and Tier2 would re-pick them
  -- (the old code flipped mcEntries CEReady->CEWarm IMMEDIATELY at the query frame, so
  -- a same-frame Tier2 excluded them). To preserve DISTINCT per-frame eviction
  -- throughput, capture Tier1's just-queued UUIDs and add them to Tier2's protect set
  -- (so Tier2 picks the NEXT-oldest, not the same ones Tier1 already demoted).
  justDemotedRef <- newIORef Set.empty
  -- FRUSTUM RE-ENTRY GRACE (mesh eviction side): protect meshes that were in the
  -- frustum within the last 'frustGraceFrames' render frames so a crowd rotating
  -- back into view finds them still resident (no full re-load → no lodPres burst).
  -- PRESSURE-AWARE: above 'frustGraceHiWater' vramRatio the grace is DROPPED
  -- (pressure wins — never OOM to stay smooth) and the suppression is counted for
  -- the [FRUSTGRACE] funnel. Older-than-grace / never-visible meshes stay fully
  -- evictable, so there is always an evictable pool (no deadlock). vramRatio is in
  -- scope here (computed above with the atlas/frame stats) — correct phase, no lag.
  -- E1 (2026-08-11, _E1_DESIGN_PREREG_2026-08-11.md): SPLIT into an eager O(1)
  -- decision and a deferred O(n log m) materialisation. The IORef read, the
  -- IntMap.null test, the pressure valve and its [FRUSTGRACE] counter ALL stay on
  -- every pass — in phase with the same-frame pressure signal they exist to answer.
  -- Only the traversal is deferred. Every branch below is bit-identical to the pre-E1
  -- block; the sole behavioural change is WHEN the traversal is forced.
  gStamps <- if frustGraceEnabled then readIORef frustGraceStampRef else pure IntMap.empty
  -- AVLOAD (2026-09-03): admitted off-frustum avatars' mesh parts join the eviction
  -- protect set under the SAME 0.92 grace valve as 'gracedMeshProtect' below (never a
  -- protect term without a valve — owner guardrail). Empty when the feature is off /
  -- cold-start, so the protect union stays byte-identical to master.
  avAdmit <- getAvatarAdmitSet
  gSuppressed <-
    if not frustGraceEnabled || IntMap.null gStamps
      then pure True
      -- combinedPressure = max(atlasVertex%, atlasIndex%, deviceVRAM%): yield the
      -- grace on EITHER a full mesh-atlas OR device-VRAM saturation (an atlas
      -- overflow is the same "don't hang to stay smooth" failure as an OOM). This
      -- is strictly ⊇ the vramRatio gate, so the vramRatio-never-past-hiWater
      -- guarantee still holds; it just also protects the mesh atlas.
      else if combinedPressure > frustGraceHiWater && not yieldActive   -- [PUMP-STOP] keep grace while yielding
        then do modifyIORef' frustGracePressureOvRef (+ 1); pure True
        else pure False
  let !gCutoff = frameCount - frustGraceFrames
      -- DEFERRED — no bang, no forcing read. Forced only by the gated force below.
      -- (H2: 'willEvict' is a strict superset of the three evictOldest guards, so a
      -- mispredict-low is structurally impossible; and even if it happened,
      -- 'evictProtect' is still a lazy thunk at every call site and would force it
      -- there, yielding the identical set. Correctness does not depend on the gate.)
      gracedMeshProtect
        | gSuppressed = Set.empty
        | otherwise   = Set.fromList
                          [ mid
                          | (lid, f) <- IntMap.toList gStamps
                          , f > gCutoff
                          , Just so  <- [Map.lookup (fromIntegral lid) objectsRaw]
                          , Just mid <- [soMeshID so] ]
      -- THE GATE. 'willEvict' is reused VERBATIM from the increment-1 binding above.
      -- The mod-120 term keeps [FRUSTGRACE]'s protected= exactly as fresh as it is
      -- today: that line reads 'frustGraceProtectedRef' at pass top, i.e. the value
      -- written by the pass two frames earlier, so forcing on (frameCount+2) is the
      -- precise minimal condition (1 build per 120 frames = 0.041 ms/frame).
      wantGrace = not evictGraceGateOn || willEvict || ((frameCount + 2) `mod` 120 == 0)
  -- THE GATED FORCE. Sits INSIDE the tOthA->tOthB span, so on a build pass the cost
  -- stays attributed to tier12dr and on a skip pass it DISAPPEARS rather than
  -- migrating into an unnamed stretch (the F3 anti-shuffle class — and otherMs is the
  -- tiling residual, reading 0.000 today, so any migration surfaces as a number).
  -- E-1 (lane-ALPHA 2026-10-27): on the C++ arm the engine builds the grace set inside
  -- 'evictTier12Cpp' below, so this force and both Haskell tiers stand aside; the same three
  -- counters are written there from the engine's set. Needs the v2 union (the engine owns fp/dp/vis).
  let evictCppArm = ET.evictCppOn && protUnionOn
  if wantGrace && not evictCppArm
    then do
      let !gn = Set.size gracedMeshProtect
      unless gSuppressed $ writeIORef frustGraceProtectedRef gn
      modifyIORef' evGraceBuildRef (+ 1)
      -- EVICTSPLIT counter: the deferred traversal walked every live grace stamp.
      when (evictSplitOn && not gSuppressed) $
        modifyIORef' evExamNRef (+ IntMap.size gStamps)
    else unless evictCppArm $ modifyIORef' evGraceSkipRef (+ 1)
  -- EVICTSPLIT leaf 21 't12Grace' (MAP/SET): tOthA -> here. Deliberately anchored at
  -- tOthA (not at the 'if') so leaves 21+22+23+24 tile tOthA -> tOthB EXACTLY -- the
  -- tier12dr residual is 0 by construction, not by tolerance. Covers the gStamps read,
  -- the pressure valve, and the E1 gated force of gracedMeshProtect. One QPC read.
  esGrB <- esNow
  writeIORef evT12GraceTkRef $! (if evictSplitOn then esGrB - tOthA else 0)
  -- Eviction protect set = the existing in-view/near/self union PLUS the grace set
  -- PLUS the AVLOAD off-frustum avatar admit set. Only ADDS protection (strictly
  -- less-eager eviction), never removes any. The admit set is gated on the SAME 0.92
  -- pressure high-water as the grace valve ('frustGraceHiWater'), so above it the
  -- admit protection vanishes and pressure always wins (an evictable pool always
  -- exists — no protect-superset deadlock, E5). It uses the pressure test DIRECTLY
  -- rather than 'gSuppressed' so a quiet moment with no recent frustum-exits (empty
  -- grace stamps) does not spuriously drop admitted off-frustum avatars.
  let !avatarResidentProtect =   -- [PUMP-STOP] the admit set stays protected while the guard yields
        if combinedPressure > frustGraceHiWater && not yieldActive then Set.empty else avAdmit
      evictProtect = Set.unions [extremeProtect, gracedMeshProtect, avatarResidentProtect]
      -- PROTECT-UNION rung 4: the Haskell REMAINDER handed to the v2 demote pick. Same
      -- algebra, minus exactly the components the engine unions in itself (the interlock
      -- at 'protFlags' keeps a non-relocated component inside 'fullProtectExtra', so this
      -- expression is complete under every flag combination). ⛔ Under-inclusion here is
      -- the evict-a-visible-mesh class; grace and the AVLOAD admit set only ever ADD
      -- protection and must stay in.
      evictExtra   = Set.unions [fullProtectExtra, gracedMeshProtect, avatarResidentProtect]
      -- E-1: the C++ arm's remainder = 'evictExtra' minus the grace set the engine unions itself.
      cppRemainder = Set.union fullProtectExtra avatarResidentProtect
  -- E-1 eviction port, the C++ arm (lane-ALPHA 2026-10-27; 'evictTier12Cpp'): ONE engine call runs
  -- the grace build + Tier-1 + Tier-2 picks; the tails stay Haskell, in order. The two Haskell tiers
  -- below are guarded off on this arm. Leaves are re-split after tT2 (see 'trB1' / 'trB2').
  mCpp <-
    if evictCppArm
      then do
        c <- evictTier12Cpp Tier12Args
               { taMeshCache = meshCache, taDeferRef = deferredDestroyRef
               , taLastEvictRef = mcLastEvictFrameRef, taEvictCumRef = mcEvictionCumRef
               , taAtlasFullRef = mcAtlasFullSeenRef, taFrame = frameCount
               , taT1Gate = tier1Due, taAtStats = atStats, taTargetWater = targetWater
               , taCurAtlasFull = curAtlasFull, taPrevAtlasFull = prevAtlasFull
               , taT1MinAge = tier1MinAgeEff, taT2MinAge = tier2MinAgeEff, taFlags = protFlags
               , taWantGrace = wantGrace
               , taGraceValve = combinedPressure > frustGraceHiWater && not yieldActive
               , taGracePrune = evictTel120On && frameCount `mod` 120 == 0 && frameCount > 0
               , taRemainder = cppRemainder
               , taVRatio = vRatio, taIRatio = iRatio, taSevere = severePressure
               , taProtectN = fullProtectSizeOf, taVisN = Set.size visSet, taNearN = dpSizeOf
               , taFrustumProtect = frustumProtect
               , taZeroPick = \cs -> noteTier1ZeroPick mcLastEvictFrameRef frameW (fromIntegral cs)
                   (fromIntegral fullProtectSizeOf) vRatio iRatio contiguityStarved vramRatio pumpPaused
               , taLogS40 = logS40Evicts
               , taRefGrace = gracedMeshProtect, taRefSuppressed = gSuppressed
               , taRefValveHit = frustGraceEnabled && not (IntMap.null gStamps)
                                 && combinedPressure > frustGraceHiWater && not yieldActive
               , taRefExtra = evictExtra, taRefProtect = evictProtect
               , taRow = \lid -> soMeshID <$> Map.lookup lid objectsRaw
               , taObjGen = efiObjectsRawGen, taDbuf = efiDbuf }
        -- the grace counters of the guarded force above, from the engine's set (same rules)
        if wantGrace
          then do
            unless gSuppressed $ writeIORef frustGraceProtectedRef (trGraceN c)
            modifyIORef' evGraceBuildRef (+ 1)
            when (evictSplitOn && not gSuppressed) $
              modifyIORef' evExamNRef (+ trStampsN c)
          else modifyIORef' evGraceSkipRef (+ 1)
        pure (Just c)
      else pure Nothing
  -- Tier 1 (preemptive 85% high-water — Option 3: no frame gate)
  -- VRAM-headroom guard (owner 2026-09-07): the 85% atlas high-water is a PREEMPTIVE
  -- threshold — under real device-VRAM headroom it is held off so recently-resident
  -- avatars are not evicted (re-clouding + churn). 'contiguityStarved' is the GENUINE
  -- can't-fit signal and stays unguarded so a truly-full atlas still reclaims space.
  when (not evictCppArm && cooldownOK && (contiguityStarved
                       || (not evictVramHeadroom && (vRatio > highWater || iRatio > highWater)))) $ do
    cacheSz <- readyCacheSize meshCache
    when (cacheSz > 1000) $ do
      let totalUsed = fromIntegral (ausVertexUsedBytes atStats) + fromIntegral (ausIndexUsedBytes atStats) :: Word64
          totalCap  = fromIntegral vCap + fromIntegral iCap :: Word64
          targetBytes = floor (fromIntegral totalCap * targetWater :: Double) :: Word64
          bytesToFree = if totalUsed > targetBytes then totalUsed - targetBytes else 0
          avgBytesPerMesh = if cacheSz > 0
                            then totalUsed `div` fromIntegral cacheSz
                            else (256 * 1024 :: Word64)
          n0 = if avgBytesPerMesh > 0
               then fromIntegral (bytesToFree `div` avgBytesPerMesh) :: Int
               else 64
          n  = max 64 (min 1024 n0)
      -- [EVICTPROF2] evictMs: the Tier-1 evictOldest call (LRU heap scan + release thunks).
      epEvA <- queryPerformanceCounter
      (releases, evictedList) <-
        if protUnionOn
          then evictOldestV2 meshCache n tier1MinAgeEff evictExtra protFlags
          else evictOldest   meshCache n tier1MinAgeEff evictProtect
      epEvB <- queryPerformanceCounter
      -- Rung 4 identity oracle, OUTSIDE the evictSweepMs bracket (the [VISWIN]
      -- discipline): the oracle's own cost is never charged to the statistic the rung is
      -- gated on. It must run before any other union build, while the engine still holds
      -- the union this pick actually used.
      protectUnionOracle frameCount "Tier1" protUnionOn evictProtect
      -- EVICTSPLIT counter: meshes actually evicted = ACTED ON. (The engine-side LRU
      -- heap walk inside evictOldest is NOT enumerable from Haskell, so the eviction
      -- tiers contribute to 'acted' but not to 'examined' — stated in the result doc
      -- rather than papered over with an estimate.)
      when evictSplitOn $ modifyIORef' evActNRef (+ length evictedList)
      -- Touch-gate oracle: an evicted in-frustum mesh = membership guard failed.
      when evictProfile2On $ modifyIORef' epEvictInFrustumRef
        (+ length [() | (k, _) <- evictedList, Set.member k frustumProtect])
      -- Wave-B: accumulate the Tier-1 LRU sweep into evEvictSweepTk (a sub-slice of
      -- otherMs; 0 on frames the trigger doesn't fire). Reuses the epEv stamps.
      modifyIORef' evEvictSweepTkRef (+ (epEvB - epEvA))
      when evictProfile2On $ modifyIORef' epEvictRef (+ epTicksToMs epEvA epEvB)
      -- [PUMP-STOP] (lane-PUMP 2026-10-17): due but nothing picked = arm the cooldown + a
      -- rate-limited witness line (noteTier1ZeroPick). PIN_RENDER.
      when (null evictedList && null releases) $
        noteTier1ZeroPick mcLastEvictFrameRef frameW (fromIntegral cacheSz)
          (fromIntegral fullProtectSizeOf) vRatio iRatio contiguityStarved vramRatio pumpPaused
      -- C5 eviction-throughput fix: record Tier1's just-queued (demote-deferred, still
      -- engine-HOT this frame) UUIDs so Tier2 below excludes them and picks distinct meshes.
      unless (null evictedList) $
        writeIORef justDemotedRef (Set.fromList [k | (k, _) <- evictedList])
      unless (null releases) $ do
        -- FIF-arm audit 2026-07-30: was a bare `+ 2`. Now tracks the engine frame
        -- clock (Renderer.FFI.engineFramesInFlight) — at clock=3 a 2-frame gap frees
        -- these while the GPU may still reference them.
        let fifFire = frameCount + engineFramesInFlight
        modifyIORef' deferredDestroyRef ((fifFire, sequence_ releases) :)
        writeIORef mcLastEvictFrameRef frameW
        -- Phase C iter-1a: per-tier eviction-count accumulation for trajectory telemetry.
        modifyIORef' mcEvictionCumRef (+ fromIntegral (length releases))
        -- [EVICTPROF2] logMs: the per-eviction [Evict]/[Churn] putStrLn+hFlush logging.
        epLgA <- epNow
        putStrLn $ "[MeshLRU] Tier1-preempt v=" ++ show (round (vRatio*100) :: Int) ++ "%"
                ++ " i=" ++ show (round (iRatio*100) :: Int) ++ "%"
                ++ " mode=" ++ (if severePressure then "BYPASS" else "GATED")
                ++ " evict=" ++ show (length releases)
                ++ " freeMB=" ++ show (bytesToFree `div` (1024*1024))
                ++ " cache=" ++ show cacheSz
                ++ " protect=" ++ show fullProtectSizeOf
                ++ " full=" ++ show fullProtectSizeOf
        -- s40 Phase 1: log per-evicted UUID + churn detect
        logS40Evicts "Tier1" (round (vRatio*100) :: Int) (fromIntegral frameCount :: Word64) evictedList
        hFlush stdout
        epLgB <- epNow
        when evictProfile2On $ modifyIORef' epLogRef (+ epTicksToMs epLgA epLgB)
  tT1 <- queryPerformanceCounter   -- [MESHEVICTSPIKE] tier12dr sub-split: Tier1 end
  -- EVICTSPLIT leaf 22 't12T1' (ENUM + ENGINE FREES). Stamps already existed and were
  -- PRINT-ONLY (mod-600 [EVICT-OTHER]); this promotes them to a per-pass leaf so a
  -- corpus query can reach them. No QPC read added.
  writeIORef evT12T1TkRef $! (if evictSplitOn then tT1 - esGrB else 0)
  -- Tier 2 (reactive UINT32_MAX delta, retained as defense-in-depth)
  when (not evictCppArm && curAtlasFull > prevAtlasFull) $ do
    writeIORef mcAtlasFullSeenRef curAtlasFull
    -- C5 eviction-throughput fix: union Tier1's just-demoted (deferred, still-HOT) set
    -- into Tier2's protect set so Tier2 does NOT re-pick meshes Tier1 already queued
    -- this frame (those stay engine-HOT until the FIF demote fires at frame+2). This
    -- restores the OLD distinct-eviction throughput (~n+128) that the immediate-STM-flip
    -- gave; without it Tier2 wastes its budget re-queuing Tier1's picks (CAS-safe no-op
    -- at finalize, but lags host-atlas pressure relief by ~2 frames).
    justDemoted <- readIORef justDemotedRef
    let tier2Protect = Set.union evictProtect justDemoted
        tier2Extra   = Set.union evictExtra   justDemoted
    -- [EVICTPROF2] evictMs: Tier-2 reactive evictOldest call.
    epEv2A <- queryPerformanceCounter
    (releases, evictedList) <-
      if protUnionOn
        then evictOldestV2 meshCache 128 tier2MinAgeEff tier2Extra protFlags
        else evictOldest   meshCache 128 tier2MinAgeEff tier2Protect
    when evictSplitOn $ modifyIORef' evActNRef (+ length evictedList)   -- EVICTSPLIT: acted-on
    when evictProfile2On $ modifyIORef' epEvictInFrustumRef
      (+ length [() | (k, _) <- evictedList, Set.member k frustumProtect])
    epEv2B <- queryPerformanceCounter
    -- Rung 4 identity oracle, OUTSIDE the evictSweepMs bracket (see the Tier-1 note).
    protectUnionOracle frameCount "Tier2" protUnionOn tier2Protect
    -- Wave-B: accumulate the Tier-2 LRU sweep into evEvictSweepTk (sub-slice of otherMs).
    modifyIORef' evEvictSweepTkRef (+ (epEv2B - epEv2A))
    when evictProfile2On $ modifyIORef' epEvictRef (+ epTicksToMs epEv2A epEv2B)
    unless (null releases) $ do
      -- FIF-arm audit 2026-07-30: was a bare `+ 2`; tracks the engine frame clock now.
      let fifFire = frameCount + engineFramesInFlight
      modifyIORef' deferredDestroyRef ((fifFire, sequence_ releases) :)
      writeIORef mcLastEvictFrameRef frameW
      -- Phase C iter-1a: per-tier eviction-count accumulation for trajectory telemetry.
      modifyIORef' mcEvictionCumRef (+ fromIntegral (length releases))
      -- [EVICTPROF2] logMs: Tier-2 [Evict]/[Churn] putStrLn+hFlush logging.
      epLg2A <- epNow
      putStrLn $ "[MeshLRU] Tier2-react atlas-full=" ++ show curAtlasFull
              ++ " mode=" ++ (if severePressure then "BYPASS" else "GATED")
              ++ " evict=" ++ show (length releases)
              ++ " fire@" ++ show fifFire
              ++ " protect=" ++ show fullProtectSizeOf
              ++ " full=" ++ show fullProtectSizeOf
              ++ " (vis=" ++ show (Set.size visSet)
              ++ " near=" ++ show dpSizeOf ++ ")"
      -- s40 Phase 1: log per-evicted UUID + churn detect
      logS40Evicts "Tier2" (round (vRatio*100) :: Int) (fromIntegral frameCount :: Word64) evictedList
      hFlush stdout
      epLg2B <- epNow
      when evictProfile2On $ modifyIORef' epLogRef (+ epTicksToMs epLg2A epLg2B)
  -- Session-42 TAM Warm-tier S3 (Step 6): per-frame demote/promote
  -- queue drain. UMA path: queues empty, fast return (<1µs). Discrete:
  -- engine drains up to default budget (8 demotes / 4 promotes per
  -- frame). Sequenced AFTER both V2.0 fire sites so any newly
  -- enqueued demotes can drain the same frame they were created.
  -- Mirror of mesh_cache_drain_pending_destroys_impl pattern. Pass
  -- 0/0 to use engine defaults; tunable per-frame via constants in
  -- engine/mesh_cache.cpp:42-43.
  -- [EVICTPROF2] drainMs: the per-frame deferred/pending tier-transition drain. UMA path
  -- is a fast empty-queue return; discrete drains up to the engine budget (8 demotes /
  -- 4 promotes), each a device-side DMA/copy enqueue — the suspected per-frame hidden cost.
  tT2 <- queryPerformanceCounter   -- [MESHEVICTSPIKE] tier12dr sub-split: Tier2 end
  -- EVICTSPLIT leaf 23 't12T2' (ENUM + ENGINE FREES). Existing stamps; no read added.
  writeIORef evT12T2TkRef $! (if evictSplitOn then tT2 - tT1 else 0)
  -- E-1: on the C++ arm tier12 ran inside ONE call between esGrB and tT1, so re-split the SAME
  -- tOthA -> tT2 span at the engine's span boundaries. The three leaves still tile it exactly
  -- (tOthA <= trB1 <= trB2 <= tT2), so the tier12dr residual stays 0 by construction.
  case mCpp of
    Just c | evictSplitOn -> do
      writeIORef evT12GraceTkRef $! (fromIntegral (trB1 c) - tOthA)
      writeIORef evT12T1TkRef    $! (fromIntegral (trB2 c) - fromIntegral (trB1 c))
      writeIORef evT12T2TkRef    $! (tT2 - fromIntegral (trB2 c))
    _ -> pure ()
  epDrA <- epNow
  c_mesh_cache_drain_pending_tier_transitions 0 0
  epDrB <- epNow
  when evictProfile2On $ modifyIORef' epDrainRef (+ epTicksToMs epDrA epDrB)
  tOthB <- queryPerformanceCounter   -- [MESHEVICTSPIKE] other-split: end of Tier1+Tier2+drain
  -- EVICTSPLIT leaf 24 't12Dr' (FFI CROSSING + ENGINE-SIDE FREES): the per-frame
  -- deferred tier-transition drain. This is the leaf the design's fork #3 ("mass in
  -- FFI/engine frees -> batch the crossings, and check for a double-walk") reads.
  -- Existing stamps; no read added.
  writeIORef evT12DrTkRef $! (if evictSplitOn then tOthB - tT2 else 0)
  -- E-1: the [EVICTCPP] / [EVICTCPP-ORACLE] window lines (mod-600; one IORef write otherwise).
  when evictCppArm $ ET.tierPrint frameCount (trOut <$> mCpp)
  -- C5 cache-migration: reconcileTierFast DELETED. It kept the mcEntries
  -- CEReady/CEWarm in sync with the engine tier; with mcEntries retired the draw path
  -- reads the engine tier directly (lookupMesh/peekMesh, C4), so there is no Haskell
  -- cache state to reconcile. The orbit-away-then-back / rest-then-turn blink class it
  -- was built to kill now settles in <=1 frame by reading engine tier live.
  -- Session-42 TAM Warm-tier S3 (Step 6): tier-breakdown +
  -- pending-queue telemetry. Logged every 600 frames (~10 sec @
  -- 60 Hz) so cohort harness can grep + correlate Hot/Warm growth
  -- with eviction events. Cheap STM read (mcEntries fold) +
  -- 3 lock-free FFI counter loads.
  -- [EVICTPROF2] telemetryMs (3/4): mod-600 [TAM-WARM-LRU]/[TAM-A3] block
  -- (tierCounts STM fold over the cache + 3 FFI counter loads + I/O).
  epTel3A <- epNow
  when (frameCount `mod` 600 == 0 && frameCount > 0) $ do
    (hot, warm, dl, dec, fld) <- tierCounts meshCache
    pendD <- c_mesh_cache_get_pending_demote_count
    pendP <- c_mesh_cache_get_pending_promote_count
    path <- c_mesh_cache_get_warm_tier_path
    -- Session-43 TAM α-deep S3 (α): STM-contention telemetry per dispatch (b).
    -- Per-window count of lookupMesh STM transactions; reset each window.
    -- Fix-J (iter N+4 2026-05-17): peek-vs-lookup cardinality split —
    -- post-Fix-J, lookupSTMCnt measures only DRAW-path touches (promote-
    -- enqueueing reads); peekSTMCnt measures METADATA-only reads (no
    -- promote side effect). Pre-Fix-J both were conflated into
    -- lookupSTMCnt because metadata call sites used lookupMeshWithSnapshot.
    lookupSTMCnt <- getAndResetLookupCount meshCache
    peekSTMCnt   <- getAndResetPeekCount   meshCache
    putStrLn $ "[TAM-WARM-LRU] frame=" ++ show frameCount
            ++ " Hot=" ++ show hot
            ++ " Warm=" ++ show warm
            ++ " DL=" ++ show dl
            ++ " Dec=" ++ show dec
            ++ " Fail=" ++ show fld
            ++ " lookupSTM=" ++ show lookupSTMCnt
            ++ " peekSTM=" ++ show peekSTMCnt
            ++ " pendDem=" ++ show pendD
            ++ " pendProm=" ++ show pendP
            ++ " selfAttachProtect=" ++ show (Set.size selfAttachProtect)
            -- C4-regression fix (2026-06-18): the TRUE eviction protect-set sizes.
            -- selfAttachProtect= alone was the =0 red herring that made the missing-
            -- mesh regression look like an empty protect-set; the real shield is
            -- fullProtect = visSet ∪ frustumProtect ∪ distanceProtect ∪
            -- selfAttachProtect ∪ hoverProtect (bound at 837/857). mod-600 gated.
            ++ " frustumProtect=" ++ show (Set.size frustumProtect)
            ++ " fullProtect=" ++ show fullProtectSizeOf
            ++ " path=" ++ show path
    -- Session-43 Phase 1b a3 PRIMARY: lookupMeshWithSnapshot fallback
    -- fires (per-window). Per code-archeology only caller of lookupMesh
    -- is lookupMeshWithSnapshot's snapshot-miss path → lookupSTMCnt
    -- IS the a3 fallback-fire counter. Dedicated line for cohort grep
    -- convenience + cross-correlate with [TAM-A2-HOSTATLAS] fullCount
    -- in Phase 1c analysis (a3-amplifier-via-composition discriminator).
    -- Fix-J split: now reports draw-touches (promote-eligible) and
    -- peek-reads (metadata-only) as separate metrics. Post-Fix-J
    -- draw-touches should be ~baseline; peek-reads should absorb the
    -- per-60-frame meta-fetch traffic without triggering thrash.
    putStrLn $ "[TAM-A3] frame=" ++ show frameCount
            ++ " drawTouches=" ++ show lookupSTMCnt
            ++ " peekReads=" ++ show peekSTMCnt
    hFlush stdout
  epTel3B <- epNow
  when evictProfile2On $ modifyIORef' epTelemetryRef (+ epTicksToMs epTel3A epTel3B)
  -- C5 cache-migration: the 120-frame/2-sec Path-B reconcileMcEntries trigger +
  -- [TAM-WARM-RECONCILE] log are DELETED. They reverted stale mcEntries CEReady
  -- entries the engine had demoted; with mcEntries retired (the draw path reads engine
  -- tier directly, C4) there is nothing to reconcile. The mcLastReconcile* refs +
  -- epMcEntriesRef profiler become unused.
  -- Cold-cache diagnostic counter (V1, removable post-validation):
  -- log fullProtect + readyCacheSize every 60 frames during first
  -- 5 minutes (18000 frames @ 60Hz) to verify visibility-protect
  -- populates correctly during cold-load.
  -- [EVICTPROF2] telemetryMs (4/4): mod-60 [ColdDiag] block (readyCacheSize STM read +
  -- Set.size scans + camera read + I/O; only during the first 18000 frames).
  epTel4A <- epNow
  when (frameCount < 18000 && TPH.telDue 60 15 frameCount) $ do
    cacheSz <- readyCacheSize meshCache
    -- Session-36 Item 2: camera-pos + orientation for vis/near
    -- ratio interpretation (camera-state confound vs frustum
    -- bounding-volume drift across TPs).
    cam_cd <- readIORef cameraRef
    let (cdpx, cdpy, cdpz) = camPos cam_cd
        sf v = showFFloat (Just 1) v ""
    putStrLn $ "[ColdDiag] frame=" ++ show frameCount
            ++ " cache=" ++ show cacheSz
            ++ " protect=" ++ show fullProtectSizeOf
            ++ " vis=" ++ show (Set.size visSet)
            ++ " near=" ++ show dpSizeOf
            ++ " atlasV%=" ++ show (round (vRatio*100) :: Int)
            ++ " atlasI%=" ++ show (round (iRatio*100) :: Int)
            ++ " cam=(" ++ sf cdpx ++ "," ++ sf cdpy ++ "," ++ sf cdpz ++ ")"
            ++ " yaw=" ++ sf (camYaw cam_cd)
            ++ " pitch=" ++ sf (camPitch cam_cd)
            ++ " dist=" ++ sf (camDist cam_cd)
            ++ " pan=(" ++ sf (camPanX cam_cd)
            ++ "," ++ sf (camPanY cam_cd)
            ++ "," ++ sf (camPanZ cam_cd) ++ ")"
    hFlush stdout
  epTel4B <- epNow
  when evictProfile2On $ modifyIORef' epTelemetryRef (+ epTicksToMs epTel4A epTel4B)
  -- Preemptive: keep CEReady population below vb_manager-scale
  -- threshold (4096 gentle / 32768 aggressive precedent in
  -- vb_manager.cpp:188-191). Sample once per second at 60 Hz.
  -- Phase 26 (mod-60 stagger): must stay EVEN (outer mod-2 policy gate);
  -- 26 mod 8 = 2 also avoids the uploadRebuild@6 slot. Same 1 Hz cadence.
  -- VRAM-headroom guard (owner 2026-09-07): this periodic count-cap is PREEMPTIVE
  -- (fires regardless of pressure) — under real device-VRAM headroom it is held off
  -- so it does not evict recently-left, still-resident avatars during torture.
  when ((frameCount `mod` 60 == 26) && not evictVramHeadroom) $ do
    cacheSz <- readyCacheSize meshCache
    when (cacheSz > 4096) $ do
      -- [EVICTPROF2] evictMs: preemptive (Tier-B) evictOldest call. Honors the same
      -- frustum-grace protect (evictProtect) as Tier1/Tier2 — this count-cap path
      -- evicts by pure LRU age, which targets exactly the recently-left (graced)
      -- meshes, so grace must cover it too or the re-entry warmth is undone. The
      -- vramRatio > frustGraceHiWater override empties the grace here identically,
      -- so the population cap still fires unconditionally under real pressure.
      epEv3A <- queryPerformanceCounter
      (releases, evictedList) <-
        case mCpp of
          -- E-1: the C++ arm's grace set lives in the engine, so Tier-B unions it there too
          Just c  -> evictTierBCpp meshCache 384 evictMinAge cppRemainder protFlags (trOracle c)
                       frameCount evictExtra
          Nothing ->
            if protUnionOn
              then evictOldestV2 meshCache 384 evictMinAge evictExtra protFlags
              else evictOldest   meshCache 384 evictMinAge evictProtect
      when evictSplitOn $ modifyIORef' evActNRef (+ length evictedList)   -- EVICTSPLIT: acted-on
      when evictProfile2On $ modifyIORef' epEvictInFrustumRef
        (+ length [() | (k, _) <- evictedList, Set.member k frustumProtect])
      epEv3B <- queryPerformanceCounter
      -- Rung 4 identity oracle, OUTSIDE the evictSweepMs bracket (see the Tier-1 note).
      protectUnionOracle frameCount "Preempt" protUnionOn evictProtect
      -- Wave-B: accumulate the preemptive (Tier-B) LRU sweep into evEvictSweepTk.
      modifyIORef' evEvictSweepTkRef (+ (epEv3B - epEv3A))
      when evictProfile2On $ modifyIORef' epEvictRef (+ epTicksToMs epEv3A epEv3B)
      unless (null releases) $ do
        -- FIF-arm audit 2026-07-30: was a bare `+ 2`. Now tracks the engine frame
        -- clock (Renderer.FFI.engineFramesInFlight) — at clock=3 a 2-frame gap frees
        -- these while the GPU may still reference them.
        let fifFire = frameCount + engineFramesInFlight
        modifyIORef' deferredDestroyRef ((fifFire, sequence_ releases) :)
        -- Phase C iter-1a: per-tier eviction-count accumulation for trajectory telemetry.
        modifyIORef' mcEvictionCumRef (+ fromIntegral (length releases))
        -- [EVICTPROF2] logMs: preemptive [Evict]/[Churn] putStrLn+hFlush logging.
        epLg3A <- epNow
        putStrLn $ "[MeshLRU] preemptive cache=" ++ show cacheSz
                ++ " evict=" ++ show (length releases)
                ++ " fire@" ++ show fifFire
                ++ " protect=" ++ show fullProtectSizeOf
                ++ " (vis=" ++ show (Set.size visSet)
                ++ " near=" ++ show dpSizeOf ++ ")"
        -- s40 Phase 1: log per-evicted UUID + churn detect
        -- (vRatio not in scope here; emit -1 so analyzer skips)
        logS40Evicts "Preempt" (-1 :: Int) (fromIntegral frameCount :: Word64) evictedList
        hFlush stdout
        epLg3B <- epNow
        when evictProfile2On $ modifyIORef' epLogRef (+ epTicksToMs epLg3A epLg3B)
  -- Reset visibility set so this frame's render-iter populates
  -- a fresh set for the next frame's eviction pass.
  -- Phase C iter-1b Candidate D: push current frame's
  -- visible-set into rolling history (K=30 frames),
  -- evict oldest if over capacity. Then reset the
  -- per-frame ref for the next frame to repopulate.
  -- [EVICTPROF2] visHistMs: the rolling vis-history Seq push (Seq.|> + drop-tail) +
  -- per-frame reset. setRenderFrame/flushTouches are charged to protectMs above; this
  -- is just the Seq-tail bookkeeping at end-of-frame.
  tOthC <- queryPerformanceCounter   -- [MESHEVICTSPIKE] other-split: end of mod-600/60/Preempt
  epVhA <- epNow
  do curVis2_ <- ST.passTailVis visibleThisFrameRef curVis_   -- STAMP: empty unless the legacy FIFO is needed
     hPre <- readIORef visibleHistoryRef
     -- The FIFO push: append curVis2_; drop the head if the window is now over K. Exactly
     -- one set ENTERS (curVis2_); the set that LEFT is the old head iff the window was full.
     let !nPre        = Seq.length hPre
         kVisHistory  = visHistoryK
         !overflow    = nPre + 1 > kVisHistory
         !leftSet     = if overflow then case Seq.viewl hPre of { s Seq.:< _ -> s; Seq.EmptyL -> Set.empty }
                                    else Set.empty
         !hPost       = let h' = hPre Seq.|> curVis2_
                            n  = Seq.length h'
                        in if n > kVisHistory then Seq.drop (n - kVisHistory) h' else h'
     writeIORef visibleHistoryRef hPost
     -- VISWIN maintenance (OPENGIRL_EVICT_VISWIN, default-ON). Mirrors the FIFO exactly:
     -- the entering set joins the newer segment ('vwNew'), and an overflow ages one entry
     -- out of the older segment by dropping one suffix -- O(1), zero merges. When the
     -- older segment is exhausted the segments FLIP and the suffixes are rebuilt from the
     -- live post-push window; that is the only place merges are paid, once per K pushes,
     -- and it is what bounds both the amortised cost and the thunk chain.
     --
     -- ⚠ EVERY accumulation here is LAZY ON PURPOSE. 'Set.union (vwNew vw) curVis2_' must
     -- stay a thunk: on a pass whose gated protect force never happens, this whole block
     -- must cost an allocation and no merges. Adding a bang would re-create exactly the
     -- eager-maintenance polarity that killed OPENGIRL_EVICT_INCR at Blue Moon.
     when (visWinEnabled && not evictIncrEnabled) $ do
       vw <- readIORef visWinRef
       let pushed = vw { vwSufs = vwSufs vw
                       , vwNew  = Set.union (vwNew vw) curVis2_
                       , vwLen  = vwLen vw + 1
                       , vwNewN = vwNewN vw + 1 }
       if vwLen vw /= nPre
         then do
           -- The cache does not describe the pre-push window: resync from truth.
           modifyIORef' visWinRebuildRef (+ 1)
           writeIORef visWinRef $! visWinRebuild hPost
         else if not overflow
           then do
             modifyIORef' visWinCheapRef (+ 1)
             writeIORef visWinRef pushed
           else case vwSufs pushed of
             (_:rest) -> do
               modifyIORef' visWinCheapRef (+ 1)
               writeIORef visWinRef $! pushed { vwSufs = rest
                                              , vwLen  = vwLen pushed - 1 }
             [] -> do
               -- Segment flip: the older segment is gone, so 'vwNew' alone can no longer
               -- be decomposed to drop an entry. Rebuild the suffixes from hPost, which
               -- already excludes the entry that just left.
               modifyIORef' visWinRebuildRef (+ 1)
               writeIORef visWinRef $! visWinRebuild hPost
     -- INCREMENTAL visSet maintenance (OPENGIRL_EVICT_INCR, default-ON): keep
     -- 'visHistUnionRef' == Set.unions(hPost) for the next pass-top read, via the FIFO
     -- {enter=curVis2_, leave=leftSet} delta — O(|entered|+|left|). A periodic reconcile
     -- (visIncrFullEvery), a big turnover (TP region-clear), and cold start rebuild from
     -- scratch + reset the ref-count (drift prune + the drift-oracle ground truth). The
     -- superset-safety bias lives in the pass-top 'Set.union curVis_ …' (curVis fresh every
     -- pass), so a maintained-union delta error can only over-include, never drop a visible.
     when evictIncrEnabled $ do
       prevRC    <- readIORef visHistRcRef
       prevUnion <- readIORef visHistUnionRef
       pc        <- readIORef visIncrPushCountRef
       writeIORef visIncrPushCountRef (pc + 1)
       let haveBaseline = not (Map.null prevRC) || not (Set.null prevUnion)
           -- Big single-push turnover vs the current union (a TP region-clear churns the
           -- whole window) => rebuild from scratch rather than trust the accumulated delta.
           unionN       = Set.size prevUnion
           turnover     = Set.size (Set.difference curVis2_ prevUnion)
                        + Set.size (Set.difference leftSet  prevUnion)
           turnoverFull = unionN > 0 && turnover * 2 > unionN
           periodicFull = pc `mod` visIncrFullEvery == 0
           doFull       = not haveBaseline || periodicFull || turnoverFull
       if doFull
         then do
           -- From-scratch ground truth over the post-push history.
           let !fRC  = Map.fromListWith (+)
                         [ (u, 1 :: Int) | s <- toList hPost, u <- Set.toList s ]
               !fU   = Map.keysSet fRC
           -- Drift oracle (profiling-only, on a clean periodic reconcile with a baseline &
           -- low turnover so the delta is cheap to evaluate): |maintained-delta △ full|.
           when (evictProfile2On && haveBaseline && periodicFull && not turnoverFull) $ do
             let (dU, _) = visHistUnionApply prevRC prevUnion curVis2_ leftSet
             modifyIORef' visIncrDriftRef
               (+ (Set.size (Set.difference dU fU) + Set.size (Set.difference fU dU)))
           Set.size fU `seq` writeIORef visHistUnionRef fU
           Map.size fRC `seq` writeIORef visHistRcRef fRC
           modifyIORef' visIncrFullCountRef (+ 1)
         else do
           let (!dU, !dRC) = visHistUnionApply prevRC prevUnion curVis2_ leftSet
           Set.size dU  `seq` writeIORef visHistUnionRef dU
           Map.size dRC `seq` writeIORef visHistRcRef dRC
  ST.passReset visibleThisFrameRef   -- STAMP: + the engine window advance, PIN_SEQ(protect)
  epVhB <- epNow
  when evictProfile2On $ modifyIORef' epVisHistRef (+ epTicksToMs epVhA epVhB)
  -- Wave-A always-on evictPassMs: whole-pass end stamp (paired with the
  -- unconditional epTStart at the top). Written every even frame the pass runs;
  -- the CSV builder in main reads+zeros it each frame so odd frames report 0.
  -- The [EVICTPROF2] block below reuses this same stamp as its totalMs end marker.
  epTEnd <- queryPerformanceCounter
  writeIORef evEvictPassTkRef $! (epTEnd - epTStart)
  -- Wave-B tiling: otherMs = reconcile-end → pass-end span (re-fit + Tier1/Tier2/drain
  -- + mod-600/mod-120/mod-60 telemetry + Preempt + vis-history push). evEvictSweepTk
  -- (accumulated above) is a sub-slice of this. Closes the contiguous tiling:
  -- visSet+distProt+frustFfi+touch+protAsm+lodPres+other = evictPass. Reuses epTEnd.
  writeIORef evOtherTkRef $! (epTEnd - evReconEnd)
  -- V1-d: the same six stamps the mod-600 [EVICT-OTHER] line below already
  -- prints, promoted to per-frame refs so they reach the CSV. Six unconditional
  -- IORef writes on the half of frames the pass fires -- no new QPC reads at all
  -- (every stamp below already exists), so the instrument-tax rail is untouched.
  writeIORef evOthPreRefitTkRef $! (rfA    - evReconEnd)
  writeIORef evOthRefitTkRef    $! (rfB    - rfA)
  writeIORef evOthTel120TkRef   $! (tOthA  - rfB)
  writeIORef evOthTier12TkRef   $! (tOthB  - tOthA)
  writeIORef evOthTel60TkRef    $! (tOthC  - tOthB)
  writeIORef evOthTailTkRef     $! (epTEnd - tOthC)
  -- ═══════════════════════════════════════════════════════════════════════════
  -- EVICTSPLIT (2026-08-17) — the level-2 roll-up: worst leaf + witness line.
  -- Prereg: _EVICTSPLIT_PREREG_2026-08-17.md. Runs AFTER epTEnd, so neither the
  -- fold nor the I/O can touch evictPassMs — the number the board ranks on.
  -- ═══════════════════════════════════════════════════════════════════════════
  when evictSplitOn $ do
    paStatTk  <- readIORef evPaStatTkRef
    paPubTk   <- readIORef evPaPubTkRef
    paFullTk  <- readIORef evPaFullTkRef
    paDistTk  <- readIORef evPaDistTkRef
    vuTk      <- readIORef evVisUnionTkRef
    lpGateTk  <- readIORef evLpGateTkRef
    lpSelfTk  <- readIORef evLpSelfTkRef
    lpSpineTk <- readIORef evLpSpineTkRef
    lpBudTk   <- readIORef evLpBudgetTkRef
    lodRecTk  <- readIORef evLodReconTkRef
    rfPrepTk  <- readIORef evRfPrepTkRef
    rfPassTk  <- readIORef evRfPassTkRef
    grTk      <- readIORef evT12GraceTkRef
    t1Tk      <- readIORef evT12T1TkRef
    t2Tk      <- readIORef evT12T2TkRef
    drTk      <- readIORef evT12DrTkRef
    swTk      <- readIORef evEvictSweepTkRef
    examN     <- readIORef evExamNRef
    actN      <- readIORef evActNRef
    (lcE, lcS, lcC, lcD) <- readIORef evLodCntRef
        -- visUnionMs is charged to visSetMs when the fire gate is OFF (the force sits
        -- at pass top) and to protAsmMs when it is ON (the force moved into the gated
        -- assembly). Attribute it to the lane that actually paid, or paRest goes
        -- negative on one arm — the failure a residual exists to make visible.
    let !vuInPa   = if evictFireGateOn then vuTk else 0
        !paTk     = evAsmEnd - evTouchEnd
        !paRestTk = paTk - (paStatTk + paPubTk + paFullTk + paDistTk + vuInPa)
        !rfTotTk  = rfB - rfA
        !rfRestTk = rfTotTk - (rfPrepTk + rfPassTk)
        -- The 26 leaves, in leaf-id order (see 'evSplitLeafName'). evictSweepMs is
        -- DELIBERATELY absent: it is a sub-slice of t12T1/t12T2 and counting it here
        -- would let a sub-slice win "worst" against its own parent.
        leaves = [ (evDpA - epTStart, 1), (evDpB - evDpA, 2), (evFrEnd - evDpB, 3)
                 , (evTouchEnd - evFrEnd, 4)
                 , (paStatTk, 5), (paPubTk, 6), (paFullTk, 7), (paDistTk, 8)
                 , (vuInPa, 9), (paRestTk, 10)
                 , (lpGateTk, 11), (lpSelfTk, 12), (lpSpineTk, 13), (lpBudTk, 14)
                 , (lodRecTk, 15)
                 , (rfA - evReconEnd, 16), (rfPrepTk, 17), (rfPassTk, 18), (rfRestTk, 19)
                 , (tOthA - rfB, 20)
                 , (grTk, 21), (t1Tk, 22), (t2Tk, 23), (drTk, 24)
                 , (tOthC - tOthB, 25), (epTEnd - tOthC, 26) ] :: [(Int64, Int)]
        !worst = foldl' (\a@(!wa, _) b@(!wb, _) -> if wb > wa then b else a) (0, 0) leaves
    writeIORef evWorstTkRef worst
    -- The witness. Default cadence 120 (even -> always an eviction-pass frame), so a
    -- 300 s leg yields ~40 lines and idle frames do NO I/O at all.
    when (frameCount `mod` evictSplitEvery == 0) $ do
      let sf3 t = showFFloat (Just 3) (epTicksToMs 0 t) ""
          pctOf t p = if p <= 0 then "--"
                      else show (round (100 * fromIntegral t / fromIntegral p :: Double) :: Int)
          !passTk = epTEnd - epTStart
      putStrLn $ "[EVICTSPLIT] f=" ++ show frameCount
        ++ " pass=" ++ sf3 passTk
        ++ " | protAsm=" ++ sf3 paTk
        ++ " (stat=" ++ sf3 paStatTk ++ " pub=" ++ sf3 paPubTk
        ++ " full=" ++ sf3 paFullTk ++ " dist=" ++ sf3 paDistTk
        ++ " visUnion=" ++ sf3 vuInPa ++ " rest=" ++ sf3 paRestTk ++ ")"
        ++ " | lodPres=" ++ sf3 (evReconEnd - evAsmEnd)
        ++ " (gate=" ++ sf3 lpGateTk ++ " self=" ++ sf3 lpSelfTk
        ++ " spine=" ++ sf3 lpSpineTk ++ " budget=" ++ sf3 lpBudTk
        ++ " recon=" ++ sf3 lodRecTk ++ ")"
        ++ " | refit=" ++ sf3 rfTotTk
        ++ " (prep=" ++ sf3 rfPrepTk ++ " pass=" ++ sf3 rfPassTk
        ++ " rest=" ++ sf3 rfRestTk ++ ")"
        ++ " | tier12dr=" ++ sf3 (tOthB - tOthA)
        ++ " (grace=" ++ sf3 grTk ++ " t1=" ++ sf3 t1Tk ++ " t2=" ++ sf3 t2Tk
        ++ " dr=" ++ sf3 drTk ++ " sweep=" ++ sf3 swTk ++ ")"
        ++ " | exam=" ++ show examN ++ " act=" ++ show actN
        ++ " act%=" ++ pctOf actN examN
        ++ " lodRecon[exam=" ++ show lcE ++ " surv=" ++ show lcS
        ++ " cand=" ++ show lcC ++ " disp=" ++ show lcD ++ "]"
        ++ " worst=" ++ evSplitLeafName (snd worst) ++ "/" ++ sf3 (fst worst)
      hFlush stdout
  -- E1 P4 — SET-IDENTITY ORACLE (profiling-only; BUILT passes only).
  --
  -- Placed AFTER 'epTEnd' so it can never taint evictPassMs / tier12dr — the exact
  -- numbers M1/M2 are scored on — and AFTER all three evictOldest sites so the
  -- RE-READ of 'frustGraceStampRef' genuinely tests the staleness hazard (could the
  -- stamp map have moved under the deferred thunk mid-pass?) rather than restating an
  -- algebraic identity against itself.
  --
  -- Restricted to 'wantGrace' passes on purpose: on a SKIPPED pass nothing consumed
  -- the set, so there is nothing to be identical to — and forcing it here would
  -- rebuild the very traversal the gate exists to skip, destroying the measurement on
  -- exactly the legs that carry the oracle.
  --
  -- P5 NEGCTL: OPENGIRL_EVICT_GRACE_NEGCTL=1 shifts the ORACLE's cutoff by half a
  -- grace window, so it rebuilds a strictly smaller set and 'graceIdentDrift' MUST go
  -- non-zero. The perturbation touches the oracle only — never the set the eviction
  -- tiers receive — so a NEGCTL leg is behaviourally identical to production.
  when (evictProfile2On && wantGrace) $ do
    oStamps <- readIORef frustGraceStampRef
    let !oCutoff = gCutoff + (if evictGraceNegCtlOn then frustGraceFrames `div` 2 else 0)
        !oracleG = if gSuppressed
                     then Set.empty
                     else Set.fromList
                            [ mid
                            | (lid, f) <- IntMap.toList oStamps
                            , f > oCutoff
                            , Just so  <- [Map.lookup (fromIntegral lid) objectsRaw]
                            , Just mid <- [soMeshID so] ]
        !d = Set.size (Set.difference oracleG gracedMeshProtect)
           + Set.size (Set.difference gracedMeshProtect oracleG)
    modifyIORef' evGraceIdentRef   (+ d)
    modifyIORef' evGraceOracleNRef (+ Set.size oracleG)
  -- Rung 0b (2026-07-11 bottleneck report §3): NAME the ~8 ms "other" bucket on every
  -- evict frame (½ of frames), not just on the >30 ms [MESHEVICTSPIKE] spike frames. The
  -- evReconEnd→epTEnd span tiles EXACTLY into preRefit + refit + tel120 + tier12dr +
  -- tel60pre + tail using the SAME unconditional QPC stamps the spike line reads; printed
  -- here on a mod-600 cadence (600 is even ⇒ lands on eviction-pass frames). Default-ON
  -- (OPENGIRL_EVICT_OTHER=0 opts out); no per-frame prints.
  when (evictOtherOn && TPH.telDue 600 95 frameCount) $ do
    rfTk <- readIORef evRefitTkRef
    swTk <- readIORef evEvictSweepTkRef
    lgTk <- readIORef evEvictLogTkRef
    let sfMs t = showFFloat (Just 1) (epTicksToMs 0 t) ""
    putStrLn $ "[EVICT-OTHER] f=" ++ show frameCount
      ++ " other=" ++ sfMs (epTEnd - evReconEnd)
      ++ " | preRefit=" ++ sfMs (rfA - evReconEnd)
      ++ " refit=" ++ sfMs (rfB - rfA)
      ++ " tel120=" ++ sfMs (tOthA - rfB)
      ++ " tier12dr=" ++ sfMs (tOthB - tOthA)
      ++ " (t1=" ++ sfMs (tT1 - tOthA) ++ " t2=" ++ sfMs (tT2 - tT1)
      ++ " dr=" ++ sfMs (tOthB - tT2) ++ ")"
      ++ " tel60pre=" ++ sfMs (tOthC - tOthB)
      ++ " tail=" ++ sfMs (epTEnd - tOthC)
      ++ " [refitWork=" ++ sfMs rfTk ++ " evictSweep=" ++ sfMs swTk
      ++ " evLog=" ++ sfMs lgTk ++ "]"
    hFlush stdout
  -- [MESHEVICTSPIKE] single-frame attribution (spike #2 measure-first gate,
  -- OPENGIRL_SCENE_PROFILE=1): fires only when THIS pass exceeded 30ms; the
  -- mod8 field + span split names the culprit phase. mod8==0 = frustum-FFI +
  -- lodRecon eligible; mod8 ∈ {2,4,6} = plain even frame (culprit ∈ distProt /
  -- touch / refit / evictSweep by construction). Printed after epTEnd so the
  -- I/O never corrupts the measured span.
  when sceneProfileOn $ do
    let totMs = epTicksToMs epTStart epTEnd
    when (totMs > 30.0) $ do
      sw <- readIORef evEvictSweepTkRef
      rf <- readIORef evRefitTkRef
      lg <- readIORef evEvictLogTkRef
      let sfMs t = showFFloat (Just 1) (epTicksToMs 0 t) ""
      putStrLn $ "[MESHEVICTSPIKE] f=" ++ show frameCount
        ++ " mod8=" ++ show (frameCount `mod` 8)
        ++ " visSet="   ++ sfMs (evDpA - epTStart)
        ++ " distProt=" ++ sfMs (evDpB - evDpA)
        ++ " frustFfi=" ++ sfMs (evFrEnd - evDpB)
        ++ " touch="    ++ sfMs (evTouchEnd - evFrEnd)
        ++ " protAsm="  ++ sfMs (evAsmEnd - evTouchEnd)
        ++ " lodPres="  ++ sfMs (evReconEnd - evAsmEnd)
        ++ " other="    ++ sfMs (epTEnd - evReconEnd)
        ++ " [refit="   ++ sfMs rf ++ " evictSweep=" ++ sfMs sw
        ++ " preRefit=" ++ sfMs (rfA - evReconEnd)
        ++ " tel120="   ++ sfMs (tOthA - rfB)
        ++ " tier12dr=" ++ sfMs (tOthB - tOthA)
        ++ " t1=" ++ sfMs (tT1 - tOthA) ++ " t2=" ++ sfMs (tT2 - tT1)
        ++ " dr=" ++ sfMs (tOthB - tT2) ++ " evLog=" ++ sfMs lg
        ++ " tel60pre=" ++ sfMs (tOthC - tOthB)
        ++ " tail="     ++ sfMs (epTEnd - tOthC) ++ "]"
        ++ " total="    ++ showFFloat (Just 1) totMs ""
      hFlush stdout
  -- [REENTRY-ATTRIB] frustum re-entry cost attribution (measurement-only,
  -- default-ON opt-out). Reuses the SAME unconditional QPC spans the
  -- [MESHEVICTSPIKE] line reports (independent of OPENGIRL_EVICT_PROFILE2) +
  -- frameStats (already read at :2380). enteredN was written by the frustum-delta
  -- drain above. On a burst >= threshold we open an N-pass window, accumulate the
  -- per-lane ms, and print at window close; every 600 frames emit p50/p95 over the
  -- bounded 64-window ring. Printed AFTER epTEnd so window I/O never taints total.
  when reentryAttribOn $ do
    enteredN <- readIORef reentryEnteredNRef
    rfTk     <- readIORef evRefitTkRef
    let lodPresMs  = epTicksToMs evAsmEnd  evReconEnd
        frustFfiMs = epTicksToMs evDpB     evFrEnd
        refitMs    = epTicksToMs 0         rfTk
        touchMs    = epTicksToMs evFrEnd   evTouchEnd
        totMs      = epTicksToMs epTStart  epTEnd
        texUpQ     = fromIntegral (fsTexUploadsInFrustum frameStats) :: Double
    w0 <- readIORef reentryWinRef
    -- open a window on a burst when idle (no nesting: a mid-window burst is just
    -- absorbed into the current window's accumulation).
    let opening = not (rwActive w0) && enteredN >= reentryEnterThresh
        w1 | opening   = emptyReentryWin { rwActive = True
                                         , rwFramesLeft = reentryWinFrames
                                         , rwEnteredN = enteredN }
           | otherwise = w0
    if rwActive w1
      then do
        let !w2 = w1 { rwFramesLeft = rwFramesLeft w1 - 1
                     , rwLodPres    = rwLodPres  w1 + lodPresMs
                     , rwFrustFfi   = rwFrustFfi w1 + frustFfiMs
                     , rwRefit      = rwRefit    w1 + refitMs
                     , rwTouch      = rwTouch    w1 + touchMs
                     , rwTotal      = rwTotal    w1 + totMs
                     , rwTexUpQ     = rwTexUpQ   w1 + texUpQ }
        if rwFramesLeft w2 <= 0
          then do
            let other = max 0 (rwTotal w2 - (rwLodPres w2 + rwFrustFfi w2
                                             + rwRefit w2 + rwTouch w2))
                sf x  = showFFloat (Just 1) (x :: Double) ""
            putStrLn $ "[REENTRY-ATTRIB] f=" ++ show frameCount
              ++ " enteredN=" ++ show (rwEnteredN w2)
              ++ " win" ++ show reentryWinFrames ++ ":"
              ++ " lodPres="  ++ sf (rwLodPres w2)
              ++ " frustFfi=" ++ sf (rwFrustFfi w2)
              ++ " refit="    ++ sf (rwRefit w2)
              ++ " touch="    ++ sf (rwTouch w2)
              ++ " other="    ++ sf other
              ++ " total="    ++ sf (rwTotal w2)
              ++ " texUpQ="   ++ show (round (rwTexUpQ w2) :: Int)
            hFlush stdout
            modifyIORef' reentryRingRef $ \rs ->
              take reentryRingCap
                (ReentryRec (rwEnteredN w2) (rwLodPres w2) (rwFrustFfi w2) (rwRefit w2)
                            (rwTouch w2) other (rwTotal w2) (rwTexUpQ w2) : rs)
            writeIORef reentryWinRef emptyReentryWin
          else writeIORef reentryWinRef w2
      else writeIORef reentryWinRef w1
    -- mod-600 summary: p50/p95 per lane over the ring (bounded to reentryRingCap).
    when (frameCount `mod` 600 == 0) $ do
      rs <- readIORef reentryRingRef
      unless (null rs) $ do
        let sf x = showFFloat (Just 1) (x :: Double) ""
            pr f = let ys = map f rs
                   in sf (reentryPctl 0.5 ys) ++ "/" ++ sf (reentryPctl 0.95 ys)
            enN  = map (fromIntegral . rrEnteredN) rs :: [Double]
        putStrLn $ "[REENTRY-ATTRIB-SUMMARY] f=" ++ show frameCount
          ++ " windows=" ++ show (length rs)
          ++ " p50/p95"
          ++ " lodPres="  ++ pr rrLodPres
          ++ " frustFfi=" ++ pr rrFrustFfi
          ++ " refit="    ++ pr rrRefit
          ++ " touch="    ++ pr rrTouch
          ++ " other="    ++ pr rrOther
          ++ " total="    ++ pr rrTotal
          ++ " enteredN=" ++ show (round (reentryPctl 0.5 enN) :: Int)
                          ++ "/" ++ show (round (reentryPctl 0.95 enN) :: Int)
          ++ " texUpQ="   ++ pr rrTexUpQ
        hFlush stdout
  -- [EVICTPROF2]: window-end marker + per-window emit. The protectMs sub-stage is
  -- charged here from the epTStart..epTProtect span captured above (every-frame work);
  -- the other sub-stage refs were accumulated inline at their own fire sites. otherMs =
  -- total minus the sum of attributed stages (the [ProtectDiag]/[QualBias]/[VRAMResidency]/
  -- atlas-stat reads / drain / vis-history push that are not individually instrumented).
  -- Entirely skipped when OPENGIRL_EVICT_PROFILE2 is off.
  when evictProfile2On $ do
    -- INCREMENT-1 code motion: the atlas/frame-stat FFI block was hoisted INSIDE the
    -- epTStart..epTProtect window (it has to precede the fire prediction). That block
    -- is separately accumulated into epAtlasStatRef, so charge protectMs as the window
    -- MINUS that span — two abutting pieces, no gaps. Without the split, atlasStatMs
    -- would be counted twice in attribAvg and otherMs would silently absorb the error.
    modifyIORef' epProtectRef (+ (epTicksToMs epTStart epAsA + epTicksToMs epAsB epTProtect))
    modifyIORef' epTotalRef   (+ epTicksToMs epTStart epTEnd)
    wf0 <- readIORef epWindowFramesRef
    let wf = wf0 + 1
    if wf < evictProfWindow
      then writeIORef epWindowFramesRef wf
      else do
        protectAcc   <- readIORef epProtectRef
        lodReconAcc  <- readIORef epLodReconRef
        tierFastAcc  <- readIORef epTierFastRef
        mcEntriesAcc <- readIORef epMcEntriesRef
        evictAcc     <- readIORef epEvictRef
        closeSelfAcc <- readIORef epCloseSelfRef
        logAcc       <- readIORef epLogRef
        atlasStatAcc <- readIORef epAtlasStatRef
        drainAcc     <- readIORef epDrainRef
        visHistAcc   <- readIORef epVisHistRef
        telemetryAcc <- readIORef epTelemetryRef
        refitAcc     <- readIORef epRefitRef
        refitT1Acc   <- readIORef epRefitT1Ref
        refitT2Acc   <- readIORef epRefitT2Ref
        refitT3Acc   <- readIORef epRefitT3Ref
        frFfiAcc     <- readIORef epFrFfiRef
        frCallAcc    <- readIORef epFrCallRef
        frCallMax    <- readIORef epFrCallMaxRef
        frPeekAcc    <- readIORef epFrPeekRef
        frPeekMax    <- readIORef epFrPeekMaxRef
        frFpAcc      <- readIORef epFrFpRef
        frTexAcc     <- readIORef epFrTexRef
        frTexRebN    <- readIORef epFrTexRebRef
        frTexQN      <- readIORef epFrTexQRef
        frTexDeltaN  <- readIORef epFrTexDeltaRef
        frTexFullN   <- readIORef epFrTexFullRef
        frTexDriftN  <- readIORef epFrTexDriftRef
        s4SetDriftN  <- readIORef epS4SetDriftRef
        s4GenFallbackN <- readIORef s4FoldGenFallbackRef
        writeIORef s4FoldGenFallbackRef 0
        -- 2026-08-01: frTexBlind = boxed-reader publish rebuilds (MUST be 0 in a
        -- default run — nonzero only under OPENGIRL_S4_FOLDS=0 / GENGATE_OLD=1);
        -- frTexStampsHeld = lids whose content stamp FIX A refused to advance.
        -- Both cumulative (not window-reset) so a late reader still sees them.
        frTexBlindN      <- readIORef frTexBlindReadRef
        frTexStampsHeldN <- readIORef frTexStampsHeldRef
        -- FRTEXFULL (2026-08-19): rolling-reconcile engagement, cumulative.
        (frTexRollLids, frTexRollRebs) <- FR.frTexReadRoll
        frTexDeltaMs <- readIORef epFrTexDeltaMsRef
        frTexFullMs  <- readIORef epFrTexFullMsRef
        frEpsSkipN   <- readIORef epFrEpsSkipRef
        frEpsQN      <- readIORef epFrEpsQRef
        frMembDriftN <- readIORef epFrMembDriftRef
        frFpDriftN   <- readIORef epFrFpDriftRef
        frMembOvflN  <- readIORef epFrMembOvflRef
        frFullPullsN <- readIORef epFrFullPullsRef
        -- Incremental visSet history-union oracle (OPENGIRL_EVICT_INCR): visIncrDrift =
        -- Σ|delta-maintained union △ from-scratch union| on periodic reconciles (MUST stay 0
        -- = the incremental history union == the full Set.unions ground truth); visIncrFull =
        -- # from-scratch reconciles this window (the NEGCTL liveness — periodic + turnover +
        -- cold; if it never fires the delta lane isn't exercised). Read+reset each window.
        visIncrDriftN <- readIORef visIncrDriftRef; writeIORef visIncrDriftRef 0
        visIncrFullN  <- readIORef visIncrFullCountRef; writeIORef visIncrFullCountRef 0
        -- STAGE B1 SHADOW frSchedParity: window delta of the engine's cumulative due /
        -- consideration counts vs Haskell's actual queries this window. (Getters are plain
        -- reads on the render thread; only reached under evictProfile2On, aligned with the
        -- engine's own OPENGIRL_EVICT_PROFILE2 gate on the shadow eval.)
        frSchedHsQ       <- readIORef epFrSchedHsQueryRef
        frSchedEngDueCum <- c_engine_frustum_sched_shadow_due_count
        frSchedConsCum   <- c_engine_frustum_sched_shadow_consider_count
        frSchedEngDuePrev <- readIORef frSchedEngineDuePrevRef
        frSchedConsPrev   <- readIORef frSchedConsiderPrevRef
        let frSchedEngDueWin = fromIntegral (frSchedEngDueCum - frSchedEngDuePrev) :: Int
            frSchedConsWin   = fromIntegral (frSchedConsCum   - frSchedConsPrev)   :: Int
            frSchedParity    = abs (frSchedEngDueWin - frSchedHsQ)
        writeIORef frSchedEngineDuePrevRef frSchedEngDueCum
        writeIORef frSchedConsiderPrevRef  frSchedConsCum
        lodEpsSkipN  <- readIORef epLodEpsSkipRef
        lodEpsDriftN <- readIORef epLodEpsDriftRef
        evInFrN      <- readIORef epEvictInFrustumRef
        -- INCREMENT-1 fire-gate: O1 (protIdentDrift) + O3 NEGCTL (skip/build/willEvict).
        protSkipN    <- readIORef epProtectSkipRef
        protBuildN   <- readIORef epProtectBuildRef
        protWillN    <- readIORef epWillEvictRef
        protIdentN   <- readIORef epProtectIdentityRef
        totalAcc     <- readIORef epTotalRef
        let fw       = fromIntegral wf :: Double
            avg a    = a / fw
            attribAvg = avg (protectAcc + lodReconAcc + tierFastAcc + mcEntriesAcc
                             + evictAcc + closeSelfAcc + logAcc
                             + atlasStatAcc + drainAcc + visHistAcc + telemetryAcc
                             + refitAcc)
            otherAvg  = avg totalAcc - attribAvg
            sf x      = showFFloat (Just 2) (x :: Double) ""
            -- per-rebuild frTex ms by mode (total mode-ms / mode count) — perDelta<<perFull = win
            perDeltaMs = if frTexDeltaN > 0 then frTexDeltaMs / fromIntegral frTexDeltaN else 0
            perFullMs  = if frTexFullN  > 0 then frTexFullMs  / fromIntegral frTexFullN  else 0
        -- t3 async-refit (inv#9): cumulative enqueued/completed + REJECTED (consumed-but-
        -- failed) + staleness/gen drops + pending-upload high-water. Snapshot at window emit;
        -- the goal is refitT3Ms→~0 with refitEnq>0 (decode moved off the render thread),
        -- pendHi<128, and — the 2026-07-04 settling fix — refitEnq NOT racing far ahead of
        -- refitDone forever (refitRej absorbs the admission-latch fails; the fail-cooldown +
        -- in-flight suppression let the interval ramp back to MAX at steady state).
        (aEnq, aDone, aRej, aStale, aGenD, aPendHi) <- getRefitAsyncCounters
        putStrLn $ "[EVICTPROF2] f=" ++ show frameCount
                ++ " win=" ++ show wf ++ "evenF"
                ++ " protectMs=" ++ sf (avg protectAcc)
                ++ " lodReconMs=" ++ sf (avg lodReconAcc)
                ++ " tierFastMs=" ++ sf (avg tierFastAcc)
                ++ " mcEntriesMs=" ++ sf (avg mcEntriesAcc)
                ++ " evictMs=" ++ sf (avg evictAcc)
                ++ " closeSelfMs=" ++ sf (avg closeSelfAcc)
                ++ " logMs=" ++ sf (avg logAcc)
                ++ " atlasStatMs=" ++ sf (avg atlasStatAcc)
                ++ " drainMs=" ++ sf (avg drainAcc)
                ++ " visHistMs=" ++ sf (avg visHistAcc)
                ++ " telemetryMs=" ++ sf (avg telemetryAcc)
                ++ " refitMs=" ++ sf (avg refitAcc)
                ++ " refitT1Ms=" ++ sf (avg refitT1Acc)
                ++ " refitT2Ms=" ++ sf (avg refitT2Acc)
                ++ " refitT3Ms=" ++ sf (avg refitT3Acc)
                -- frFfi/frFp/frTex: query-frame frustFfi split (accumulate on 1-in-8 even
                -- frames but avg'd over the whole window => ~1/8 of the per-query cost).
                -- frTexReb=N/M: tex-coarsening engagement (rebuilt/total queries; ~1/4 at
                -- OPENGIRL_FRUST_TEX_EVERY=4, N==M at =1).
                ++ " frFfiMs=" ++ sf (avg frFfiAcc)
                -- frFfi decomposition (2026-07-06): frCall = raw ccall span (engine
                -- snapshot-ensure + lock + walk + safe-call overhead — compare vs the
                -- [FRUSTQ] ensMax/walk maxes to isolate the boundary cost); frPeek =
                -- peekArray marshal. Maxes are per-query worst in the window (the spike
                -- shape); the Ms sums are window-averaged like frFfi (~1/8-diluted).
                ++ " frCallMs=" ++ sf (avg frCallAcc) ++ " frCallMax=" ++ sf frCallMax
                ++ " frPeekMs=" ++ sf (avg frPeekAcc) ++ " frPeekMax=" ++ sf frPeekMax
                ++ " frFpMs=" ++ sf (avg frFpAcc)
                ++ " frTexMs=" ++ sf (avg frTexAcc)
                ++ " frTexReb=" ++ show frTexRebN ++ "/" ++ show frTexQN
                -- frTexDF=delta/full rebuild split; frTexDrift=Σ|deltaSet △ fullSet| on
                -- reconcile frames (must stay 0 — proves the incremental set == full ground truth).
                ++ " frTexDF=" ++ show frTexDeltaN ++ "/" ++ show frTexFullN
                ++ " frTexDrift=" ++ show frTexDriftN
                ++ " s4SetDrift=" ++ show s4SetDriftN
                -- s4GenFallback= is now a FRESHNESS gauge, not a fallback count: the
                -- gen gate was removed 2026-08-01 and the S4 rows are used whatever
                -- their generation. frTexBlind= is the count that still means "the
                -- blind boxed reader ran on the publish path" and must stay 0.
                ++ " s4GenFallback=" ++ show s4GenFallbackN
                ++ " frTexBlind=" ++ show frTexBlindN
                ++ " frTexStampsHeld=" ++ show frTexStampsHeldN
                -- FRTEXFULL: frTexRoll=lids/rebuilds -- the rolling reconcile's
                -- engagement. lids/rebuilds should sit near |curLids|/frustTexFullEvery;
                -- 0/0 means the shard is off (legacy arm or the blindness interlock).
                ++ " frTexRoll=" ++ show frTexRollLids ++ "/" ++ show frTexRollRebs
                ++ " frTexPerDelta=" ++ sf perDeltaMs ++ " frTexPerFull=" ++ sf perFullMs
                -- frEpsSkip=S/Q: camera-epsilon reuse engagement (eps-skipped/would-be
                -- queries). Static soak S~=Q, orbit S~=0, OPENGIRL_FRUST_EPS=0 => S==0.
                ++ " frEpsSkip=" ++ show frEpsSkipN ++ "/" ++ show frEpsQN
                -- STAGE A2 production drift oracles (full-frame-only): frMembDrift=Σ|delta-
                -- maintained set △ periodic full peek|; frFpDrift=Σ|derived fp △ legacy fp|.
                -- BOTH must stay 0 (delta membership + derived residency == full pull). Belt
                -- for the flipped consumers. frMembOvfl = # fullResync self-heals (scene-clear
                -- reset / would-exceed-cap / post-TP first query); frFullPulls = # full-fill
                -- frames (1-in-frFullEvery periodic + fallback + cold start). Delta frames =
                -- frFullPulls-complement pay the drain-only path (frPeek→0).
                ++ " frMembDrift=" ++ show frMembDriftN ++ " frFpDrift=" ++ show frFpDriftN
                ++ " frMembOvfl=" ++ show frMembOvflN ++ " frFullPulls=" ++ show frFullPullsN
                -- STAGE B frSchedParity oracle (REPURPOSED under the B-flip, design section 4):
                -- frSchedEngDue = engine self-schedule due-count THIS window (cumulative getter,
                -- authoritative under the flip / perf-inert shadow when OPENGIRL_FRUST_SELF_SCHED=0);
                -- frSchedHsQ = Haskell fpRebuilt frames = engine-scheduled queries under A2, or
                -- DRAINS under the flip; frSchedParity = |diff|. Under the flip this is the
                -- plumbing-liveness gauge (Haskell drains once per engine walk; small-nonzero from
                -- the ≤2-frame drain lag + the angle-vs-yaw+pitch metric; a GROWING value = a
                -- dropped-drain / gen-tracking bug). Under A2 it is the B1 due-predicate port
                -- validator. frSchedConsider = engine mod-N considerations.
                ++ " frSchedEngDue=" ++ show frSchedEngDueWin ++ " frSchedHsQ=" ++ show frSchedHsQ
                ++ " frSchedParity=" ++ show frSchedParity ++ " frSchedConsider=" ++ show frSchedConsWin
                -- L1 lodEpsSkip=S lodEpsDrift=D: eps-elided periodic LOD passes + Σ elided
                -- candidate swaps (read-only shadow). OPENGIRL_LODRECON_EPS=1 to engage;
                -- pass = D bounded + recovered ≤ lodReconEpsMaxFrames (NOT D==0). Off => S==0.
                ++ " lodEpsSkip=" ++ show lodEpsSkipN ++ " lodEpsDrift=" ++ show lodEpsDriftN
                -- evictInFrustum: touch-gate membership oracle — evicted meshes that
                -- were in frustumProtect at eviction time. MUST stay 0 (nonzero =
                -- in-frustum eviction = invisible-mesh class = ship fail).
                ++ " evictInFrustum=" ++ show evInFrN
                -- incremental visSet oracle: drift MUST be 0; full = NEGCTL liveness count.
                ++ " visIncrDrift=" ++ show visIncrDriftN ++ " visIncrFull=" ++ show visIncrFullN
                -- INCREMENT-1 FIRE-GATE ship gate (_EVICTION_WAR_DESIGN_2026-08-01 §6):
                --   protIdentDrift = O1 set identity, Σ|from-scratch rebuild △ the set
                --     the eviction tiers receive|. MUST be 0 — algebraic identity.
                --   protectSkip/Build/WillEvict = O3 NEGCTL, the db4b0cfd clean-zero
                --     rule. protectSkip MUST be NON-ZERO with the gate on (a zero makes
                --     protIdentDrift=0 meaningless — the gate never engaged) and MUST
                --     be 0 under OPENGIRL_EVICT_FIREGATE=0. skip/(skip+build) is the
                --     realised skip rate; pre-registered 85.8% corpus / 48.4% at dense
                --     club. willEvict-vs-build gap = the telemetry-frame forcing.
                ++ " protIdentDrift=" ++ show protIdentN
                ++ " protectSkip=" ++ show protSkipN
                ++ " protectBuild=" ++ show protBuildN
                ++ " protectWillEvict=" ++ show protWillN
                ++ " fireGate=" ++ (if evictFireGateOn then "1" else "0")
                ++ " otherMs=" ++ sf otherAvg
                ++ " totalMs=" ++ sf (avg totalAcc)
                -- t3 async-refit verification (inv#9): enqueued/completed + rej + skip/drop + pendHi.
                ++ " refitAsync=" ++ (if refitAsyncEnabled then "1" else "0")
                ++ " refitEnq=" ++ show aEnq ++ " refitDone=" ++ show aDone
                ++ " refitRej=" ++ show aRej
                ++ " refitStaleSkip=" ++ show aStale ++ " refitGenDrop=" ++ show aGenD
                ++ " refitPendHi=" ++ show aPendHi
        hFlush stdout
        writeIORef epProtectRef 0
        writeIORef epLodReconRef 0
        writeIORef epTierFastRef 0
        writeIORef epMcEntriesRef 0
        writeIORef epEvictRef 0
        writeIORef epCloseSelfRef 0
        writeIORef epLogRef 0
        writeIORef epAtlasStatRef 0
        writeIORef epDrainRef 0
        writeIORef epVisHistRef 0
        writeIORef epTelemetryRef 0
        writeIORef epRefitRef 0
        writeIORef epRefitT1Ref 0
        writeIORef epRefitT2Ref 0
        writeIORef epRefitT3Ref 0
        writeIORef epFrFfiRef 0
        writeIORef epFrCallRef 0
        writeIORef epFrCallMaxRef 0
        writeIORef epFrPeekRef 0
        writeIORef epFrPeekMaxRef 0
        writeIORef epFrFpRef 0
        writeIORef epFrTexRef 0
        writeIORef epFrTexRebRef 0
        writeIORef epFrTexQRef 0
        writeIORef epFrTexDeltaRef 0
        writeIORef epFrTexFullRef 0
        writeIORef epFrTexDriftRef 0
        writeIORef epS4SetDriftRef 0
        writeIORef epFrTexDeltaMsRef 0
        writeIORef epFrTexFullMsRef 0
        writeIORef epFrEpsSkipRef 0
        writeIORef epFrEpsQRef 0
        writeIORef epFrMembDriftRef 0
        writeIORef epFrFpDriftRef 0
        writeIORef epFrMembOvflRef 0
        writeIORef epFrFullPullsRef 0
        -- B1 SHADOW: reset only the per-window Haskell query count; the engine cumulative
        -- prev-snapshots (frSchedEngineDuePrev/frSchedConsiderPrev) were advanced at read.
        writeIORef epFrSchedHsQueryRef 0
        writeIORef epLodEpsSkipRef 0
        writeIORef epLodEpsDriftRef 0
        -- INCREMENT-1 fire-gate window counters (O1 + O3).
        writeIORef epProtectSkipRef 0
        writeIORef epProtectBuildRef 0
        writeIORef epWillEvictRef 0
        writeIORef epProtectIdentityRef 0
        writeIORef epTotalRef 0
        writeIORef epWindowFramesRef 0
  ESR.report (fromIntegral frameCount) -- AFTER all eviction timing brackets
  -- M46 R0 observer, PIN_RENDER.  This is intentionally after epTEnd and the
  -- existing profiler close so it cannot be mis-billed to an eviction leaf.
  -- The texture contribution map and membership set are whole-value IORef
  -- snapshots published above; R0 does not acquire or add any lock edge.
  -- FRTEX-RELOCATE rung 5: the R0 observer keys on the per-lid contribution map that only
  -- the Haskell rebuild arm maintains; on the engine arm it would read a frozen map and
  -- misreport, so it is inactive there (telemetry only; announced once per 3000 frames).
  when (VF.vramFillLagEnabled && not FS.frTexRelocateOn) $ do
    fillLids <- readIORef frustumLidsSetRef
    fillContrib <- readIORef frustTexContribRef
    VF.runVramFillR0 meTextureCache frameCount objectsRaw fillLids fillContrib
  when (VF.vramFillLagEnabled && FS.frTexRelocateOn && frameCount `mod` 3000 == 0) $
    putStrLn "[FILL] R0 observer inactive under FRTEX-RELOCATE (OPENGIRL_FRTEX_RELOCATE=0 restores it)"
