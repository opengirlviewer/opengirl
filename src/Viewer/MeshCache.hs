{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Mesh asset download, decode, and GPU buffer cache.
-- Downloads mesh assets via GetMesh2 capability URL,
-- decodes with MeshDecode, creates Vulkan vertex/index buffers,
-- caches by UUID for rendering. Includes persistent disk cache.
module Viewer.MeshCache
  ( MeshCache
  , MeshBuffersH(..)              -- Session-22 Variant B: off-heap handle
  , LODBuffers(..)
  , DecodedMesh(..)
  -- C5 cache-migration: the CacheEntry type is DELETED (mcEntries retired).
  , newMeshCache
  , warmDiskCache
  , requestMeshes
  , requestMeshesForReflection
  , requestMeshesDeltaForReflection   -- [TEXQ-MERGE] the arrival delta PREPENDS to the mesh queue
  , runMeshRedrive                 -- MESH RE-DRIVE (2026-08-16): the missing retry path
  , meshRedriveEnabled             -- flag (OPENGIRL_MESH_REDRIVE, opt-out)
  , meshRedrivePeriod
  , meshRedriveBatch
  , meshRedriveMaxBackoff
  , meshRedriveBackoffFrames       -- pure retry-budget logic (QuickCheck'd)
  , meshDecodeReasonIsTerminal     -- pure terminal-vs-soft engine decode classifier
  , meshRequestChangeSignal        -- Change C (2026-07-11): cheap scalar "engine mesh state moved?" signal
  , lookupMesh
  , lookupMeshWithSnapshot
  , getAndResetLookupCount
    -- * Fix-J (iter N+4 2026-05-17): tier-agnostic non-mutating handle peek
  , peekMesh
  , getAndResetPeekCount
  , warmMembers                   -- Mission-0 (2026-06-10): CEWarm filter for the kept-touch promote pass
  -- C5 cache-migration: reconcileMcEntries / reconcileTierFast DELETED — they
  -- existed to keep the mcEntries CEReady/CEWarm in sync with the engine tier; with
  -- mcEntries retired (the draw path reads the engine tier directly) they are dead.
  , snapshotMeshCache
  -- CI-2 GENMEMO (2026-07-30): the OPENGIRL_GENMEMO default-ON flag (shared with
  -- the face-data feed in OpenGirl.hs) + the snapshot memo's witness counters for
  -- the [GENMEMO] census line.
  , genMemoEnabled
  , genMemoSnapStats
  , meshCacheStats
  , meshDiskStats
  , meshCacheCensus
  , meshCacheKnownUuids            -- asset-vacuum (2026-08-01): manifest enumeration
  , selectLODBuffers
  , selectLODBuffersEngine        -- EOD sub-slice 2: engine-driven LOD pick (OPENGIRL_EOD_DRAWREC)
  , eodDrawRecEnabled             -- OPENGIRL_EOD_DRAWREC: production engine-owned LOD-pick flag
  , clearMeshCache
  , stopShadowDemandWaiter
  , touchMesh                     -- Phase B LRU: mark CEReady as recently looked up
  , touchMeshSet                  -- B1/K-A: same, whole set in one union (see touchMesh)
  , peekTouchedSet                -- B1/K-A: read-only, non-draining view for the oracle
  , flushTouches                  -- Phase B LRU: end-of-frame batch lastUsedFrame update
  , evictOldest                   -- Phase B LRU: pick oldest N CEReady; return release actions
  , evictOldestV2                 -- PROTECT-UNION rung 4: engine unions fp+dp; Haskell sends the remainder
  , evictPicksFromBuf             -- E-1 eviction port: the release tail over picks the engine already made
  , mcRenderFrameNow              -- E-1: the LRU pick's render clock (what evictOldestWith reads)
  , runHostAtlasEvictCheck       -- Trigger B (2026-06-12): DROP oldest CEWarm (host 2GB wall)
  , evictWarmOldest               -- [TPFIX B] TP_SHED makes WARM room before it demotes
  , readyCacheSize                -- Phase B LRU: cache-size telemetry for preemptive trigger
  , setFrustumResidentSet         -- frustum-aware residency: in-frustum mesh set → request-load gate
  , getFrustumResidentSet         -- C4-regression fix (2026-06-18): read the published in-frustum set for the warm-promote recovery pass
  , inFrustumResidentSet          -- [DebugObj] watchProbe (2026-06-10): membership probe
  , armFpTouch                    -- FP-RELOCATE rung 1: arm the engine-side residency stamp
  , takeFpTouchStamped            -- FP-RELOCATE rung 1: D8 stamp census (anti-vacuity)
  , takeFpMaskDrift               -- FP-RELOCATE rung 1: C3 mask-oracle drift + comparisons
  , setAvatarAdmitSet             -- AVLOAD (2026-09-03): off-frustum avatar admit set → widens the request-load gate
  , getAvatarAdmitSet             -- AVLOAD: read the admit set (eviction protect union)
  , setAvatarOwedPartSet          -- [MUDDY F1] incomplete-avatar part set → the pump's avatar lane at the stop water
  , noteMeshBudget, bdAdmitRelease, bdAdmitHold, bdAdmitNres  -- [M6k-W2] PRESSURE LOADGATE witness: log a budget refusal
  , meshPumpStopWater             -- [PUMP-STOP] the 0.93 pause threshold, shared with the eviction headroom guard
  , rendererMeshSnapshotResolved  -- AVLOAD: engine RESOLVED mesh-UUID snapshot (avatar load-progress scoring)
  , meshEntryStateName            -- [DebugObj] watchProbe (2026-06-10): entry-state name probe
  , setLodBias                    -- T1 adaptive-quality: publish memory-pressure LOD bias (eviction policy → decode path)
  , getLodBias                    -- T1 adaptive-quality: read LOD bias (decode path)
    -- * Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator
  , drainBufferSwapped            -- drain retired-mesh UUIDs (uuids, capHit); render-thread only
  , resetBufferSwapped            -- drop the accumulator without reading (TP reset)
  , drainSkinnedRedispatch        -- Stage-4 freed-buffer FIX: drain erased-avatar LIDs; render-thread only
  , drainNonRiggedRedispatch      -- Stage-4 freed-buffer FIX (non-rigged): drain erased-object LIDs; render-thread only
  , drainMeshReadyUuids           -- D4 cold-load carrier: drain newly-ready mesh UUIDs; render-thread only
  , drainReadyFanOwners           -- [JOURNALFIX] engine-side texture-UUID -> owning LID fan (slim-proof)
  , journalFixStats               -- [JOURNALFIX] cumulative funnel readout
  , journalFixCost                -- [JOURNALFIX] fan wall-time attribution
  , prepareSkMaterialEvents       -- src⑩d PIN_RENDER sole inbox consumer
  , evictDeltaEnabled             -- flag (OPENGIRL_EVICT_DELTA, opt-out): gate the eviction-delta fold + term
  , evictOracleOn                 -- flag (OPENGIRL_EVICT_ORACLE, opt-out): gate the freed-buffer oracle
    -- * Per-LOD atlas residency reconciler (OPENGIRL_LOD_RECONCILER)
  , lodReconcilerEnabled          -- flag: single-resident-LOD upload + per-frame swap reconciler
  , runEngineLODReconcile               -- per-frame: swap in-frustum rigged meshes to distance-appropriate LOD
  , takeLodReconCounters          -- EVICTSPLIT: read+zero (examined, survivors, candidates, dispatched)
  , applyReadyLODSwaps            -- L1 eps-elide: drain ready off-thread swaps on a skipped periodic pass
  , lodReconcileShadowCount       -- L1 drift oracle: read-only count of swaps a skipped reconcile elided
  , getLODReconTelemetry          -- [LODRecon] telemetry: (resident, levelHist, locked, cumSwaps)
  , synthLowLodEnabled            -- mesh-decimation arc (OPENGIRL_SYNTH_LOD): synth distance-LOD master switch
  , getSynthLodTelemetry          -- [SynthLOD] telemetry: (synthSwaps, undecimated, meanReductionPct)
  , getRiggedLodPresence          -- Task #7 Option B coverage probe: rigged meshes with usable med/low/lowest LODs
  , tierCounts                    -- Session-42 TAM Warm-tier S3: tier-breakdown snapshot for telemetry
  , setRenderFrame                -- Phase B LRU refinement: per-frame render counter sync
  , setMeshFetchContext           -- R9: request frame + avatar population witness
  , reconstructSkinInfo           -- Variant B lazy palette-miss helper (on-demand)
  , mbGetIndexCount
  , mbGetIsRigged
  , mbGetSubmeshRanges
  , mbGetSkinInfo
  , mbGetSkinJointCount
  , buildPalettePairsFromSkinPtr  -- Fix A: inline-FFI palette pair builder
  , extractJointPosOverridesFromSkinPtr  -- chest-above-head fix arc: alt_inv_bind → joint pos override
  , gpuSkinSplitEnabled           -- OPENGIRL_GPU_SKIN_SPLIT: one-palette-per-avatar gate
    -- C5 cache-migration: the GeometryOracle vertex/scale-cache web (getOracleStaticVerts /
    -- oracleStaticVertSnapshot / oracleRiggedMeshSet / oracleScaleSnapshot + the mcOracle*
    -- fields + helpers) is DELETED — it lost its sole writer in C3/C4 (decode now runs in
    -- C++ on the render thread, never retaining a DecodedMesh on the GHC heap) and read
    -- permanently-empty maps. See _EYES_REVIEW_LIST.md "C5 deletion items".
    -- * Exported for mesh worker process
  , decodeMeshLOD
  , loadDecodedMeshForOcclusion   -- occlusion culling: on-demand HIGH-LOD rest-pose geometry
  , readMeshAssetForOcclusion     -- occlusion off-thread: raw .mesh bytes (C++ worker decodes)
  , meshAssetOnDiskSize           -- cheap stat: current on-disk .mesh size (byte-cache validity)
  , loadDecodedMeshMatchingIC     -- occlusion culling: decode the RESIDENT LOD (by index count)
  , loadDecodedMeshCoarse         -- occlusion culling: coarse LOD for the garment ray target
  , applyBSMToVertex
  , det3x3ofM44
  , reverseTriWinding
  , buildJointRemap
  , sampleUVsPerFace
  , meshDiskReadWith              -- [MESH-HIT] lane-HPFEED: the live disk read + its hit note (selftest seam)
  , dropUndecodable               -- a cached mesh file whose bytes are bad (mesh-hit-selftest)
  , lodWorkerAssetBytesWith       -- [MESH-HIT] lane-HPFEED: the LOD worker read + its hit note (selftest seam)
  , getLodRetryTelemetry          -- [MESH-HEAL STEP 1] lane-HPFEED: (lodMiss, lodRetryOther) for [LODRecon]
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.QSem
import Control.Concurrent.STM
import GHC.Conc (getNumProcessors)  -- async LOD worker-pool sizing (step 8)
import Control.DeepSeq (NFData(..), deepseq)
import Control.Exception (SomeException, try, bracket_, evaluate, finally, onException)
import Control.Monad (when, unless, forever, void, foldM, filterM, forM_)
import Data.IORef
import Data.List (sortOn, sortBy, foldl', minimumBy, isInfixOf)
import Data.Char (toLower)
import Data.Ord (comparing)
import Data.Maybe (catMaybes, mapMaybe, listToMaybe, fromMaybe, isJust)
import System.Environment (lookupEnv)
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int32)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import GHC.Clock (getMonotonicTime)
import System.Directory (doesFileExist, createDirectoryIfMissing, listDirectory, getFileSize)
import qualified Viewer.SafeFile as SF
import System.FilePath ((</>), takeBaseName, takeExtension)
import Foreign (Ptr, nullPtr, alloca, allocaArray, allocaBytes, castPtr, peek, peekArray, peekByteOff, peekElemOff, plusPtr, poke, pokeArray, sizeOf, with, withArray, withMany)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CFloat(..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU  -- C3: zero-copy view of drained engine bytes
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS

import Linear (V3(..), V4(..), M44)

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, uuidFromBytes, isNull, uuidBytes)
import Renderer.Types (PBRVertex(..), SkinnedPBRVertex(..), BufferHandle, mkSkinnedVert)
import Renderer.FFI (rendererCreateBuffer, rendererDestroyBuffer, rendererGetAtlasUsageStats, rendererGetHostAtlasUsage, rendererGetHostAtlasFullCount, AtlasUsageStats(..))
import Renderer.MeshBuffersFFI
  ( MeshBuffersC, SkinInfoC
  , MeshBuffersH(..)
  , MeshBuffersRange(..)
  , LODBuffersC(..)
  , emptyLODBuffersC
  , nullMeshBuffersH, isNullMeshBuffersH
  , c_mesh_buffers_create, c_mesh_buffers_create_from_asset, c_mesh_asset_is_rigged
  , c_mesh_decode_last_fail_reason
  , c_mesh_buffers_retain, c_mesh_buffers_release
  , c_mesh_buffers_select_lod, c_mesh_buffers_is_rigged, c_mesh_buffers_get_skin_info
  , c_mesh_buffers_swap_active_lod  -- per-LOD atlas residency: swap the active resident LOD
  , c_mesh_buffers_swap_active_lod_from_asset  -- fused off-heap on-demand LOD swap (no GHC-heap VS.Vector)
  , c_mesh_buffers_get_index_count, c_mesh_buffers_get_submesh_ranges
  , c_skin_info_get_joint_count, c_skin_info_get_joint_name
  , c_skin_info_get_inv_bind_matrices_ptr
  , c_skin_info_get_alt_inv_bind_matrices_ptr
  -- Session-42 TAM Warm-tier S3: tier transition FFI consumed by evictOldest
  -- (demote on LRU pick) + lookupMesh (promote on CEWarm touch).
  , c_mesh_buffers_demote_to_warm
  , c_mesh_buffers_promote_to_hot
  -- Session-44 a3 Path B: lock-free atomic tier-state read for periodic
  -- reconciliation of stuck CEReady entries (engine reverted to WARM).
  , c_mesh_buffers_get_tier
  , meshTierHotVal
  , meshTierWarmVal
  , meshTierInTransitVal
  -- Commit-3 confirm-on-HOT: engine tier-transition completion generation
  -- (bumped at each FIF-deferred finalize). Gen-gates reconcileTierFast.
  , c_mesh_cache_get_tier_transition_completed_gen
  -- CI-2 GENMEMO: engine mesh-inventory generation (the counter the engine's own
  -- refeed early-out gates on).
  , c_mesh_inventory_gen
  -- C2 cache-migration: engine UUID -> MeshBuffersC_S* map. register ships
  -- default-ON; lookup is now the C4 production draw reader (lookupMesh/peekMesh/
  -- warmMembers/snapshotMeshCache-return repointed onto it). c_mesh_map_size deleted
  -- (oracle-only, C4-deleted with the C2 oracle).
  , c_mesh_register_uuid
  , c_mesh_lookup_by_uuid
  -- C5 cache-migration: engine-owned mesh LRU (retires the mcEntries TVar). The
  -- render thread re-keys flushTouches/evictOldest/evictWarmOldest/tierCounts/
  -- clearMeshCache off these (touch/oldest-hot/oldest-warm/count/release-all).
  , c_mesh_touch_batch
  , c_mesh_query_oldest_hot
  , c_mesh_query_oldest_hot_v2
  , c_mesh_query_oldest_warm
  , c_mesh_count_by_tier
  , c_mesh_release_all
  -- C4 cache-migration: engine RESOLVED + worker-CLAIM + terminal-DROP sets.
  , c_mesh_try_claim
  , c_mesh_release_claim
  , c_mesh_clear_claims
  , c_mesh_snapshot_inflight
  , c_mesh_snapshot_resolved
  -- Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator.
  , c_mesh_cache_drain_buffer_swapped
  , c_mesh_cache_reset_buffer_swapped
  , c_mesh_cache_drain_skinned_redispatch
  , c_mesh_cache_drain_nonrigged_redispatch
  , c_mesh_mark_dropped
  , c_mesh_snapshot_dropped
  , c_mesh_clear_dropped
  , c_mesh_staging_snapshot_uuids
  , c_mesh_pump_filter
  -- C3 cache-migration: mesh worker->render STAGING QUEUE (the [MIP-BLIT] AV-KILL
  -- core). The worker pushes raw bytes (COPY into engine memory); the render drains,
  -- decodes, writes CEReady. push/drain/requeue/free/clear ship DEFAULT-ON; depth
  -- feeds the default-off [C3STAGING] diag; bytes feeds the requestMeshesPump brake.
  , MeshStagedItemC(..), msiUuidPtr
  , c_mesh_staging_push
  , c_mesh_staging_push_prepared
  , c_mesh_staging_drain
  , c_mesh_staging_requeue
  , c_mesh_staging_requeue_prepared
  , c_mesh_staging_free
  , c_mesh_staging_clear
  , c_mesh_staging_bytes
  , c_mesh_staging_depth
  , MeshStagingOwnershipC(..)
  , c_mesh_staging_ownership_snapshot
  , MeshCreateAsyncStatsC(..)
  , c_mesh_create_decode_to_blob
  , c_mesh_create_blob_free
  , c_mesh_create_async_stats
  , c_mesh_buffers_create_from_blob
  -- Async LOD-swap decode pipeline (2026-06-24): off-thread decode → render-side
  -- splice. The worker decodes EXACTLY the target LOD off the render thread and
  -- pushes the engine-owned CpuMesh*; the render drains + applies (gate+splice+free).
  , LodStagedItemC(..), lsiUuidPtr
  , c_lod_decode_to_cpu
  , c_lod_staging_push
  , c_lod_staging_drain
  , c_lod_staging_apply
  , c_lod_staging_clear
  , c_lod_staging_depth
  , c_lod_staging_bytes
  , c_mesh_buffers_promote_epoch
  , c_mesh_redrive_flags  -- [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's one engine flags call
  )
import Viewer.MeshDecode (bindShapeDirs, turnDirs, wornNormalsBound, decodeMeshAsset, decodeMeshAssetAll, decodeMeshAssetSingleLOD, MeshLOD(..), MeshAllLODs(..), MeshSubmesh(..), defaultBoneWeight, BoneWeight(..), SkinInfo(..))
import Viewer.Mesh.Decimation (decimateMeshLODGridWeldStats)
-- MESH RE-DRIVE (2026-08-16): pure retry-budget rules, re-exported below.
-- lodRecon burst-variance rung (2026-09-08): the per-LOD state maps are keyed by
-- 'MeshKey' (two unboxed big-endian Word64s), NOT by 'LLUUID' (a memcmp on a
-- 16-byte ByteString). 'MeshKey' is an ORDER ISOMORPHISM of 'LLUUID' — the proof,
-- and what it buys for Map.toList order / fromListWith tie-breaks / sortBy
-- stability, is in the "Viewer.MeshKey" module header. Every re-keyed map below
-- cites it.
import Viewer.MeshKey (MeshKey, toMeshKey, fromMeshKey)
import qualified Viewer.EvictStage as ES
import qualified Viewer.EvictStageRun as ESR
import qualified Viewer.EvictStageOracle as ESO
import Viewer.RetryBudget (meshRedrivePeriod, meshRedriveBatch, meshRedriveMaxBackoff,
                           meshRedriveBackoffFrames, meshDecodeReasonIsTerminal, meshDecodeReasonIsBadBytes)
import qualified Viewer.PoolSizing as PS   -- C3: the ONE sizing authority
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.QueueMerge as QM   -- [TEXQ-MERGE] the pure publish rules
import qualified Viewer.MeshPumpBudget as MPB   -- [MUDDY F1] the pure pump budget + avatar lane
import Viewer.MeshPumpBudget (meshPumpStopWater)   -- re-exported: its definition moved there
import qualified Viewer.QueueForce as QF   -- PIN_SOLE_FORCER queue writes
import qualified Viewer.NetworkCapture as NetCapture
import qualified Viewer.ReplayAssets as RA
import Viewer.Skeleton (lookupJointIndex, skeletonBoneCount, defaultSkeleton, JointDef(..))
-- SNAPSPLIT (2026-08-18, _SNAPSPLIT_PREREG_2026-08-18.md): the interior of
-- meshSnapMs. Every export is NOINLINE and the machinery lives in its own module
-- for the reason the MeshEviction simplifier cliff taught -- one out-of-line call
-- per probe site keeps snapshotMeshCache's Core unchanged, which is what an
-- instrument owes the thing it measures. Probes are inert unless the render loop
-- has ARMED the tSnap0..tSnap1 window, so the five non-render callers of
-- snapshotMeshCache cost one Ptr read each and cannot pollute a frame's columns.
import qualified Viewer.Frame.SnapSplit as SS
-- FP-RELOCATE rung 1 (2026-09-08): the engine owns the in-frustum residency set; this
-- module reaches it for the touch stamp + the request-side LOAD gate's batched mask.
import qualified Viewer.Frame.FrustSplit as FS
import qualified Viewer.Frame.Stamp as ST   -- STAMP (lane B rung 2): the engine touch drain in flushTouches
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot, httpResponseToOffHeapBS, readFileOffHeap)
import Viewer.DiskCacheCap (noteCacheWrite, noteCacheHit, cacheWriteAdmit, noteCacheWriteFailed)
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering
import Data.Bits ((.&.), (.|.))  -- [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's engine flag bytes

-- | Intermediate decoded data (not yet uploaded to GPU).
-- ALL per-vertex computation (BSM transform, skinning) is done on the background decode thread.
-- Main thread only does VS.unsafeWith → rendererCreateBuffer (near-instant).
-- | Intermediate decoded data for a single LOD level.
data DecodedLOD = DecodedLOD
  { dlStaticVerts    :: !(VS.Vector PBRVertex)
  , dlSkinnedVerts   :: !(VS.Vector SkinnedPBRVertex)
  , dlIdxs           :: !(VS.Vector Word16)
  , dlRanges         :: ![(Int, Int)]
  }

instance NFData DecodedLOD where
  rnf (DecodedLOD sv skv idx r) =
    rnf sv `seq` rnf skv `seq` rnf idx `seq` rnf r

data DecodedMesh = DecodedMesh
  { dmStaticVerts    :: !(VS.Vector PBRVertex)           -- ^ Non-rigged vertex data (empty if rigged)
  , dmSkinnedVerts   :: !(VS.Vector SkinnedPBRVertex)    -- ^ Rigged vertex data with BSM+weights (empty if static)
  , dmIdxs           :: !(VS.Vector Word16)
  , dmRanges         :: ![(Int, Int)]
  , dmIsRigged       :: !Bool
  , dmSkinInfo       :: !(Maybe SkinInfo)
  , dmUVSamples      :: ![(Int, [(Float, Float)])]
  , dmMediumLOD      :: !(Maybe DecodedLOD)
  , dmLowLOD         :: !(Maybe DecodedLOD)
  , dmLowestLOD      :: !(Maybe DecodedLOD)
  , dmSubmeshScales  :: ![(Float, Float, Float)]
    -- ^ Patch 21 (2026-05-20): per-submesh NormalizedScale from LLM blob.
    -- Length matches dmRanges. Default per submesh (1,1,1) when absent.
    -- Used by oracle-emit-only path to divide positions per-submesh
    -- range (matches FS llvolume.cpp:5841 mPositions[i].mul(inv_scale)).
    -- Render path consumers ignore this field entirely.
  , dmBsmActuallyApplied :: !Bool
    -- ^ Path 4 sub-cause (c) fix (autonomous-geodiff 2026-05-22):
    -- True iff @applyBSMToVertex@ was actually called on the vertices
    -- during decode (i.e., @dmIsRigged && isJust bsm@). False when the
    -- mesh is classified rigged but the skin block lacks a usable
    -- bind_shape_matrix → BSM is NOT applied per @MeshCache.hs:1294-1296@
    -- @case bsm of Nothing -> allVerts@. Oracle dump @bsm_applied@ field
    -- now uses THIS instead of @dmIsRigged@ — sub-cause (c) was BG
    -- over-reporting bsm_applied=true while skinnedVerts == raw allVerts.
    -- See @memory/feedback_bsm_applied_bg_fs_semantic_divergence_2026-05-22.md@.
  }

instance NFData DecodedMesh where
  rnf (DecodedMesh sv skv idx r ir si uvs mlod llod lst ss baa) =
    rnf sv `seq` rnf skv `seq` rnf idx `seq` rnf r `seq` rnf ir
    `seq` rnf si `seq` rnf uvs `seq` rnf mlod `seq` rnf llod `seq` rnf lst
    `seq` rnf ss `seq` rnf baa

-- | Per-LOD geometry buffers (vertex buffer, index buffer, index count, face ranges).
data LODBuffers = LODBuffers
  { lbVertexBuffer  :: !BufferHandle
  , lbIndexBuffer   :: !BufferHandle
  , lbIndexCount    :: !Word32
  , lbSubmeshRanges :: ![(Int, Int)]
  } deriving (Show)

instance NFData LODBuffers where
  rnf (LODBuffers vb ib ic sr) =
    rnf vb `seq` rnf ib `seq` rnf ic `seq` rnf sr

-- | Select LOD buffers based on distance and object bounding radius.
-- Session-22 Variant B (Option 1): takes the off-heap handle directly, no
-- 'MeshBuffers' shim reconstruction. Forwards to 'c_mesh_buffers_select_lod'
-- which ports the same Firestorm LOD formula (lodFactor=2.0, high/med/low
-- ratios 0.24/0.06/0.03, r floor=0.5m) in C.
-- Returns (vertexBuffer, indexBuffer, indexCount, submeshRanges).
--
-- 2026-05-21 LOD permanent disable v3 (force-distance-0 approach):
-- yeuph 22:08Z empirical reported "worked best the first time" with
-- env-var version that forced distance=0. Distance-clamp at r*33.333
-- didn't produce same visual result — likely because pick_high() (which
-- distance-clamp routes to) returns whatever's in main slot which may
-- be LOWEST data if LOWEST was decoded first.
--
-- Reverting to the working approach: force effective distance to 0.0
-- unconditionally. Engine pick_high() called for all draws; LOW/LOWEST
-- branches never traversed regardless of cached state.
--
-- Note: this still doesn't fix the avatar-ovoid class (LOWEST data
-- in main buffer applied to HIGH-LOD-skin-binding). That's deferred
-- per yeuph 21:40Z. But for generic mesh LOD selection, force-distance-0
-- matches the empirically-validated env-var behavior yeuph confirmed
-- worked.
-- | OPENGIRL_EOD_DRAWREC (opt-IN, default OFF; read ONCE at startup). The
-- engine-owned-draw DRAW-RECORD sub-slice 2 PRODUCTION flip. OFF => the EXACT
-- current Haskell path runs ('selectLODBuffers' below — byte-identical / fully
-- reversible). ON => 'selectLODBuffersEngine' drives the LOD pick + input
-- reconstruction (objRadius/effDistance/effRadius) entirely in C++ via the new
-- 'scene_select_object_lod' SCENE_API symbol, deleting Haskell's per-object
-- effDistance/effRadius compute + the alloca x5 + 5-peek marshal. Features ship
-- default-on; this stays opt-in ONLY until oracle-green + yeuph eyes, then the
-- same commit flips it default-on (opt-OUT =0 thereafter). NOINLINE CAF.
{-# NOINLINE eodDrawRecEnabled #-}
eodDrawRecEnabled :: Bool
eodDrawRecEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EOD_DRAWREC"
  pure $! case mv of
    Just "1"    -> True
    Just "true" -> True
    _           -> False

-- | EOD sub-slice 2 engine FFI (direct SCENE_API symbols — same convention as
-- the DrawRecOracle scene_drawrec_* imports; no Renderer_* wrapper). The engine
-- reconstructs (objRadius, effDistance, effRadius) from RAW scale + dist + the
-- rigged flag and runs the UNCHANGED mesh_buffers_select_lod_impl, returning the
-- picked LOD's {vb, ib, indexCount, rangeCount} in *out + a BORROWED ranges
-- pointer (engine-owned, valid while the handle is retained).
--
-- DrawRecLodOut layout (pack(1), 24 bytes): vertexBuffer(u64)@0, indexBuffer(u64)@8,
-- indexCount(u32)@16, rangeCount(u32)@20. MUST match scene_draw_oracle.h.
foreign import ccall unsafe "scene_select_object_lod"
  c_scene_select_object_lod
    :: Ptr MeshBuffersC                -- ^ mesh handle (void* engine-side)
    -> CFloat -> CFloat -> CFloat      -- ^ raw scaleX/Y/Z (engine computes objRadius)
    -> CFloat                          -- ^ dist (engine computes effDistance)
    -> Word32                          -- ^ riggedDistanceLod (0/1)
    -> Ptr Word8                       -- ^ out DrawRecLodOut (24 bytes)
    -> Ptr (Ptr MeshBuffersRange)      -- ^ out borrowed ranges ptr
    -> IO ()

foreign import ccall unsafe "scene_select_object_lod_sizeof_out"
  c_scene_select_object_lod_sizeof_out :: IO Word32

-- | One-shot boot sizeof check for the DrawRecLodOut readback stride (proves the
-- 24-byte layout matches the engine struct). HALTs on mismatch the first time
-- 'selectLODBuffersEngine' runs.
{-# NOINLINE eodOutSizeCheckedRef #-}
eodOutSizeCheckedRef :: IORef Bool
eodOutSizeCheckedRef = unsafePerformIO (newIORef False)

-- | EOD sub-slice 2: engine-driven LOD pick. Takes the SAME raw inputs the
-- engine will reconstruct from — the mesh handle, the object's RAW scale, the
-- engine-space camera distance, and the riggedDistanceLod flag — and lets the
-- ENGINE compute (objRadius, effDistance, effRadius) + run
-- mesh_buffers_select_lod_impl. Returns the picked LOD's
-- (vertexBuffer, indexBuffer, indexCount, submeshRanges), bit-identical to
-- 'selectLODBuffers' (proven by the sub-slice-1 oracle's side-(a)/side-(b) EXACT-0
-- match) but WITHOUT Haskell computing effDistance/effRadius or doing the alloca x5
-- + 5 individual peeks: a single FFI call + one 24-byte struct peek + one ranges
-- peekArray. Same null-handle short-circuit semantics as 'selectLODBuffers'
-- (engine writes {0,0,0,0}/nullptr -> the draw-emit vb==0/ib==0 guards drop it).
--
-- Parameters mirror what the engine reconstructs from:
--   sx, sy, sz : raw object scale (engine: objRadius = sqrt(sx^2+sy^2+sz^2)/2).
--   dist       : engine-space camera distance (engine: effDistance = rigged?dist:0).
-- These are the SAME 'soScale*' / 'dist' values the OFF path feeds into its own
-- avRadius/objRadius compute, so the engine pick is identical by construction.
selectLODBuffersEngine :: Float -> Float -> Float -> Float -> MeshBuffersH
                       -> IO (BufferHandle, BufferHandle, Word32, [(Int, Int)])
selectLODBuffersEngine _sx _sy _sz _dist (MeshBuffersH p)
  | p == nullPtr = pure (0, 0, 0, [])
selectLODBuffersEngine sx sy sz dist (MeshBuffersH p) = do
  -- One-shot stride guard (HALT if the 24-byte DrawRecLodOut layout drifted).
  checked <- readIORef eodOutSizeCheckedRef
  unless checked $ do
    szW <- c_scene_select_object_lod_sizeof_out
    when (szW /= 24) $
      error $ "[EOD-DRAWREC] FATAL sizeof(DrawRecLodOut)=" ++ show szW
           ++ " /= Haskell stride 24 — engine/Haskell struct layout mismatch"
    writeIORef eodOutSizeCheckedRef True
  allocaBytes 24 $ \(outP :: Ptr Word8) -> alloca $ \rgP -> do
    c_scene_select_object_lod p (CFloat sx) (CFloat sy) (CFloat sz) (CFloat dist)
      (if riggedDistanceLod then 1 else 0) outP rgP
    vb <- peekByteOff outP 0  :: IO Word64
    ib <- peekByteOff outP 8  :: IO Word64
    ic <- peekByteOff outP 16 :: IO Word32
    rangeCountW <- peekByteOff outP 20 :: IO Word32
    rangesPtr <- peek rgP
    ranges <-
      if rangesPtr == nullPtr || rangeCountW == 0
        then pure []
        else do
          rs <- peekArray (fromIntegral rangeCountW) rangesPtr
          pure [(fromIntegral s, fromIntegral c) | MeshBuffersRange s c <- rs]
    pure (vb, ib, ic, ranges)

selectLODBuffers :: Float -> Float -> MeshBuffersH -> IO (BufferHandle, BufferHandle, Word32, [(Int, Int)])
-- BoxName-hardening: null handle short-circuit. The engine impl returns -1 on a
-- null handle WITHOUT writing the alloca out-params; the body below would then
-- 'peek' uninitialized stack → garbage-pointer deref (the ~90-avatar atlas-OOM AV
-- "reading 0x7ff3c0000010"). A dead/absent mesh handle yields vb==0/ib==0 here, and
-- the draw-emit vb==0/ib==0 guards drop that draw → skip, never a crash.
selectLODBuffers _distance _radius (MeshBuffersH p)
  | p == nullPtr = pure (0, 0, 0, [])
selectLODBuffers _distance _radius (MeshBuffersH p) = do
  -- Default: force effective distance to 0.0 → engine pick_high() unconditional
  -- (Patch 96 + yeuph 22:08Z empirical force-distance-0). Task #7 Option B
  -- (OPENGIRL_RIGGED_DISTANCE_LOD=1): pass the real camera distance/radius so the
  -- engine selector picks medium/low/lowest for distant avatars, shrinking the
  -- atlas working set. The C selector falls back to HIGH for any absent LOD, so
  -- this is safe even when a lower LOD is missing.
  let effDistance = if riggedDistanceLod then _distance else 0.0
      effRadius   = if riggedDistanceLod then max 0.5 _radius else 0.5
  alloca $ \vbP -> alloca $ \ibP -> alloca $ \icP ->
    alloca $ \rgP -> alloca $ \rcP -> do
      _ <- c_mesh_buffers_select_lod p (CFloat effDistance) (CFloat effRadius)
             vbP ibP icP rgP rcP
      vb <- peek vbP
      ib <- peek ibP
      ic <- peek icP
      rangesPtr <- peek rgP
      rangeCount <- peek rcP
      ranges <-
        if rangesPtr == nullPtr || rangeCount == 0
          then pure []
          else do
            rs <- peekArray (fromIntegral rangeCount) rangesPtr
            pure [(fromIntegral s, fromIntegral c) | MeshBuffersRange s c <- rs]
      pure (vb, ib, ic, ranges)

-- | Convenience wrapper: read @mbIndexCount@ via FFI.
{-# INLINE mbGetIndexCount #-}
mbGetIndexCount :: MeshBuffersH -> IO Word32
mbGetIndexCount (MeshBuffersH p) = c_mesh_buffers_get_index_count p

-- | Convenience wrapper: read @mbIsRigged@ via FFI.
{-# INLINE mbGetIsRigged #-}
mbGetIsRigged :: MeshBuffersH -> IO Bool
mbGetIsRigged (MeshBuffersH p) = do
  w <- c_mesh_buffers_is_rigged p
  pure (w /= 0)

-- | Convenience wrapper: read submesh ranges via FFI.
{-# INLINE mbGetSubmeshRanges #-}
mbGetSubmeshRanges :: MeshBuffersH -> IO [(Int, Int)]
mbGetSubmeshRanges (MeshBuffersH p) =
  alloca $ \cntP -> do
    rngP <- c_mesh_buffers_get_submesh_ranges p cntP
    cnt  <- peek cntP
    if rngP == nullPtr || cnt == 0
      then pure []
      else do
        rs <- peekArray (fromIntegral cnt) rngP
        pure [(fromIntegral s, fromIntegral c) | MeshBuffersRange s c <- rs]

-- | Convenience wrapper: read the raw 'Ptr SkinInfoC' (nullPtr if non-rigged).
{-# INLINE mbGetSkinInfo #-}
mbGetSkinInfo :: MeshBuffersH -> IO (Ptr SkinInfoC)
mbGetSkinInfo (MeshBuffersH p) = c_mesh_buffers_get_skin_info p

-- | Convenience wrapper: read joint count via FFI (0 if non-rigged).
-- Avoids materializing joint names / inv bind matrices for classification checks.
{-# INLINE mbGetSkinJointCount #-}
mbGetSkinJointCount :: MeshBuffersH -> IO Word32
mbGetSkinJointCount h = do
  skinP <- mbGetSkinInfo h
  if skinP == nullPtr
    then pure 0
    else c_skin_info_get_joint_count skinP

-- | Fix A: build palette (globalIdx, invBindMatrix) pairs directly from an
-- off-heap 'Ptr SkinInfoC'. Replaces the 'reconstructSkinInfo' → 'resolveJointPairs'
-- pipeline by skipping the intermediate 'SkinInfo' record allocation. Same FFI
-- call count (joint_count + N × joint_name + inv_bind_matrices_ptr + N × peek),
-- but filtering + index resolution happens inline during FFI read, so invalid
-- joints never allocate 'M44' records, and no full Haskell SkinInfo is built.
--
-- Returns @(jointCount, pairs)@: total joint count (for diagnostic logs),
-- filtered pairs for palette computation.
-- Returns 'Nothing' when @skinP == nullPtr@ OR the C-side reports 0 joints.
{-# INLINE buildPalettePairsFromSkinPtr #-}
buildPalettePairsFromSkinPtr
  :: Ptr SkinInfoC              -- ^ off-heap skin info (may be 'nullPtr')
  -> (String -> Maybe Int)      -- ^ name → global skeleton index lookup
  -> Int                        -- ^ max valid global index (exclusive)
  -> IO (Maybe (Int, [(Int, M44 Float)]))
buildPalettePairsFromSkinPtr skinP lookupName maxIndex
  | skinP == nullPtr = pure Nothing
  | otherwise = do
      countW <- c_skin_info_get_joint_count skinP
      let count = fromIntegral countW :: Int
      if count == 0
        then pure Nothing
        else do
          matsPtr <- c_skin_info_get_inv_bind_matrices_ptr skinP
          pairs <- mapM (\i -> do
            nPtr <- c_skin_info_get_joint_name skinP (fromIntegral i)
            if nPtr == nullPtr
              then pure Nothing
              else do
                name <- peekCString nPtr
                case lookupName name of
                  Just globalIdx | globalIdx < maxIndex ->
                    if matsPtr == nullPtr
                      then pure Nothing
                      else do
                        invBind <- peekM44FromCFloat (matsPtr `plusPtr` (i * 64))
                        pure (Just (globalIdx, name, invBind))
                  _ -> pure Nothing
            ) [0 .. count - 1]
          -- DUPLICATE-SLOT DEDUPE (2026-07-02, the [InvBindDup] stretch class): a mesh
          -- rigging BOTH a bone name and an alias of it ("mNeck" + "Neck") resolves
          -- two entries to ONE global slot; the palette scatter was last-wins, so
          -- vertices weighted to the loser skinned with the winner's invBind = the
          -- bounded "weirdly stretched" distortion (live-confirmed, up to 23 dup
          -- slots/mesh at TestVenue). One entry must win per slot — prefer the entry whose
          -- source name IS the canonical skeleton joint name (the mXxx form carries
          -- the author's primary bind; alias entries are usually export artifacts),
          -- else first-in-asset-order. Slot-level collapse cannot honor BOTH binds —
          -- the true per-mesh-local palette fix is a shader-indirection redesign.
          let flat = [p | Just p <- pairs]
              isCanon gi nm = case defaultSkeleton V.!? gi of
                Just j  -> jdName j == nm
                Nothing -> False
              canonSlots = Set.fromList [gi | (gi, nm, _) <- flat, isCanon gi nm]
              pick _ [] = []
              pick seen ((gi, nm, ib):rest)
                | gi `Set.member` seen = pick seen rest
                | gi `Set.member` canonSlots && not (isCanon gi nm) = pick seen rest
                | otherwise = (gi, ib) : pick (Set.insert gi seen) rest
          pure (Just (count, pick Set.empty flat))

-- | Extract per-joint LOCAL position overrides from alt_inverse_bind_matrix.
-- Mirrors FS @LLVOAvatar::addAttachmentOverridesForObject@ semantics
-- (llvoavatar.cpp:7720-7820): for each joint that the mesh names AND for which
-- the alt_inverse_bind_matrix translation is "above threshold", returns the
-- (globalIdx, V3 local-position) pair. BG's @computeAndPokeWorldMatrices@ /
-- @computeDistortedRestDirect@ substitute this local position for @jdRestPos j@
-- before computing forward kinematics, propagating the override to all
-- descendant joints (matches FS skeleton-rebuild behavior).
--
-- Returns @[]@ when @skinP@ is null, joint count is 0, or the asset did not
-- author @alt_inverse_bind_matrix@.
--
-- Threshold: FS uses @LL_JOINT_TRESHOLD_POS_OFFSET = 0.0001@ (linear, per-coord
-- comparison). Below threshold = "trivial override" = ignored. Here we square
-- it to compare against squared magnitude.
{-# INLINE extractJointPosOverridesFromSkinPtr #-}
extractJointPosOverridesFromSkinPtr
  :: Ptr SkinInfoC              -- ^ off-heap skin info (may be 'nullPtr')
  -> (String -> Maybe Int)      -- ^ name → global skeleton index lookup
  -> Int                        -- ^ max valid global index (exclusive)
  -> IO [(Int, V3 Float)]
extractJointPosOverridesFromSkinPtr skinP lookupName maxIndex
  | skinP == nullPtr = pure []
  | otherwise = do
      countW <- c_skin_info_get_joint_count skinP
      let count = fromIntegral countW :: Int
      if count == 0
        then pure []
        else do
          altPtr <- c_skin_info_get_alt_inv_bind_matrices_ptr skinP
          if altPtr == nullPtr
            then pure []
            else do
              entries <- mapM (\i -> do
                nPtr <- c_skin_info_get_joint_name skinP (fromIntegral i)
                if nPtr == nullPtr
                  then pure Nothing
                  else do
                    name <- peekCString nPtr
                    case lookupName name of
                      Just globalIdx | globalIdx < maxIndex -> do
                        altMat <- peekM44FromCFloat (altPtr `plusPtr` (i * 64))
                        let !pos@(V3 tx ty tz) = matrixTranslationM44 altMat
                            !magSq = tx*tx + ty*ty + tz*tz
                        if magSq > 1.0e-8  -- (0.0001)^2 = FS threshold squared
                          then pure (Just (globalIdx, pos))
                          else pure Nothing
                      _ -> pure Nothing
                ) [0 .. count - 1]
              pure [e | Just e <- entries]
  where
    -- Inline matrixTranslation: M44 stored with translation in last column.
    -- Linear's M44 = V4 row0 row1 row2 row3; translation = (row0[3], row1[3], row2[3]).
    matrixTranslationM44 :: M44 Float -> V3 Float
    matrixTranslationM44 (V4 (V4 _ _ _ x) (V4 _ _ _ y) (V4 _ _ _ z) _) = V3 x y z

-- C5 cache-migration: the CacheEntry type (CEDownloading/CEReady/CEWarm/CEFailed)
-- + its NFData instance are DELETED, and the mcEntries TVar is retired. The engine
-- is now the single source of truth for mesh residency + LRU: the draw path reads
-- g_mesh_by_uuid + the engine tier directly (lookupMesh/peekMesh/warmMembers, C4) and
-- the eviction orchestration re-keys off the engine `last_used_frame` field via
-- c_mesh_query_oldest_hot / _warm (touch via c_mesh_touch_batch at flushTouches). No
-- shared HEAVY/LRU Haskell cache structure remains that a worker writes + render reads.

-- | Mesh cache: tracks download/decode/upload state per UUID plus the explicit
-- request-readiness invalidations created by device-atlas eviction.
data MeshCache = MeshCache
  { mcManager   :: !HC.Manager
  , mcDownloads :: !(TVar Int)   -- ^ TVar for thread safety
  , mcDecoded   :: !(IORef Int)
  , mcFailed    :: !(IORef Int)
  , mcDiskCache :: !FilePath     -- ^ Disk cache directory
  , mcDiskHits  :: !(IORef Int)  -- ^ Disk cache hit count
  -- | Disk cache MISS count (entries into the HTTP fetch path).
  --
  -- Added 2026-08-01 because a human-visible bug landed on the mesh axis and the one
  -- number that would have discriminated its cause was unreadable. 'mcDiskHits' was
  -- not merely unprinted: 'meshCacheStats' returns it as its 4th element and ALL THREE
  -- consumers discard it -- @(_, _, meshDlActive, _)@, @(mshDec, mshFail, mshDl, _)@,
  -- and one that names the binding @_mshDiskHits@. Plumbed the whole way and dropped at
  -- every terminus, which hides better than an uncalled function because the wiring
  -- looks complete.
  --
  -- Hits alone cannot answer "are the bytes there?": they fall both when the cache
  -- degrades and when fewer meshes are requested. The miss count supplies the
  -- denominator. Reset on TP-clear alongside 'mcDiskHits', so both are PER-REGION --
  -- which is the granularity the residency question actually needs (what has this
  -- arrival managed to serve from disk?), but is NOT comparable to the cumulative
  -- texture-side counters.
  , mcDiskMiss  :: !(IORef Int)  -- ^ Disk cache miss count, reset per TP like mcDiskHits
  , mcDecodeSem :: !QSem         -- ^ Limits concurrent mesh decode threads
  , mcThrottle  :: !HttpThrottle -- ^ Global HTTP connection limiter
  , mcAttempts  :: !(TVar (Map.Map LLUUID Int))  -- ^ Per-UUID retry attempt count
  , mcGeneration :: !(IORef Int) -- ^ TP generation: bumped on clear, stale downloads discarded
  , mcDiagPrevNeeded :: !(IORef Int) -- ^ Diagnostic: previous needed count for change detection
  , mcDownloadFrame :: !(IORef (Map.Map LLUUID Int)) -- ^ Frame number when CEDownloading was set
  , mcFrameCounter  :: !(IORef Int) -- ^ Frame counter for download timeout
  , mcTouchedRef    :: !(IORef (Set.Set LLUUID))
    -- ^ Phase B LRU: UUIDs of CEReady entries looked up since the last
    -- 'flushTouches'. Filled by 'touchMesh' (cheap IORef set-insert per
    -- render-thread lookup); drained by 'flushTouches' at frame end via one
    -- STM transaction that updates 'lastUsedFrame' on each touched entry.
  , mcRenderFrame   :: !(TVar Word64)
    -- ^ Phase B LRU refinement: current render-frame counter, written by
    -- 'OpenGirl' once per frame. Read by 'evictOldest' to compute the
    -- min-age cutoff (refuse to evict entries touched within the last K
    -- frames) and by 'promoteDecodedToGPU' to seed initial 'lastUsedFrame'
    -- on freshly-promoted CEReady entries (was 0 — caused first-cycle
    -- eviction race for meshes loaded just before atlas saturation).
  , mcFetchFrame    :: !(IORef Word64)
    -- ^ R9 request-side observation frame. Published at the asset-request call
    -- site so worker events do not inherit the previous frame's eviction stamp.
  , mcAvatarPopulation :: !(IORef Int)
    -- ^ Protocol pcode-47 root population beside every request lifecycle event.
  , mcFetchDecision :: !(IORef (Map.Map LLUUID String))
    -- ^ R9 capture-only last request-decision state. A transition ledger is the
    -- pre-trigger witness for meshes gated before an @issued@ event can exist.
  , mcLookupCount   :: !(IORef Word64)
    -- ^ Session-43 TAM α-deep S3 (α): STM-contention telemetry. Incremented
    -- on each 'lookupMesh' call (which performs an STM read + optional
    -- CEWarm→CEReady transition). Read+reset by OpenGirl every 600 frames
    -- as part of the [TAM-WARM-LRU] log line, giving the cohort harness a
    -- per-window STM-rate observability metric. No specific halt threshold
    -- per dispatch (b); high rates may indicate cache-miss compound under
    -- per-object-lookup-fallback path.
    --
    -- Fix-J (iter N+4 2026-05-17) split: lookupMesh now measures
    -- *draw-touch* cardinality (calls that intend to render → promote if
    -- needed). Metadata-only call sites migrated to 'peekMesh' which
    -- increments 'mcPeekCount' separately. Pre-Fix-J the meta-fetch loop
    -- inflated mcLookupCount with per-object metadata reads that
    -- accidentally promoted CEWarm meshes; post-split the metric reflects
    -- only true render-path lookups.
  , mcPeekCount     :: !(IORef Word64)
    -- ^ Fix-J (iter N+4 2026-05-17): non-mutating peek telemetry.
    -- Incremented on each 'peekMesh' call. peekMesh returns the handle
    -- for CEReady AND CEWarm without firing the promote FFI, so this
    -- counter measures pure metadata-read traffic. Read+reset by OpenGirl
    -- every 600 frames alongside mcLookupCount; the [TAM-A3] log line
    -- emits both as "draw-touches=N peek-reads=M".
  -- C5 cache-migration: 'mcOracleVertCache' / 'mcOracleScaleCache' (the GeometryOracle
  -- vertex/scale retention) DELETED — they lost their sole writer in C3/C4 (decode now
  -- runs in C++ on the render thread, never retaining a DecodedMesh on the GHC heap) and
  -- read permanently-empty maps. The whole off-by-default vertex-mode oracle web is gone.
  , mcShadowWaiterDone :: !(MVar ())
  , mcShadowWaiterStop :: !(TVar Bool)
  , mcShadowWaiterEnabled :: !Bool
  , mcShadowNeededQueue :: !(TVar [(Word64,LLUUID)])
    -- ^ Change-driven native shadow demand. The ordinary queue always wins.
    -- PIN_SOLE_FORCER(shadow-queue): the writer ('shadowDemandWaiter') forces every
    -- cell and element before the write ('QF.writeQueue'); the fetch workers only
    -- match evaluated cells. Never write this TVar with an unforced list.
  , mcNeededQueue :: !(TVar [LLUUID])
    -- ^ MESH PUMP: shared distance-sorted (nearest-first) needed-queue.
    -- 'requestMeshes' republishes it each frame (re-sorted as the camera
    -- moves); the persistent fetch-worker pool drains it head-first. Workers
    -- block on an empty queue (STM 'retry') and wake on the next publish.
  , mcGetMeshCap :: !(IORef String)
    -- ^ MESH PUMP: latest GetMesh cap URL the workers fetch against
    -- (refreshed by 'requestMeshes' before each queue publish, so a worker
    -- always reads a valid cap — the queue write is the wake signal).
  , mcInflightSince :: !(IORef (Map.Map LLUUID Double))
    -- ^ MESH PUMP: monotonic wall-clock (s) when each in-flight fetch began.
    -- Drives the wall-clock stale-CEDownloading reaper (replaces the old
    -- invocation-count reaper that assumed a ~per-frame dispatch cadence).
  , mcRetryReady :: !(IORef (Map.Map LLUUID Double))
    -- ^ MESH PUMP: monotonic wall-clock (s) before which a failed mesh must not be
    -- retried — the non-blocking 5s/15s backoff (lives here, NOT in a threadDelay, so
    -- it never holds one of the 8 fetch slots hostage). C4: the pump's
    -- isRetryableTransient reads this + mcAttempts (the worker-coupled primitive
    -- residual, retired with the LRU in C5).
  -- C4 cache-migration: mcDecodedBacklog RETIRED — it gated the deleted CEDecoded
  -- worker-decode backlog (C3 replaced the gate with the engine staging-queue byte+
  -- depth caps; C4 deleted the last CEDecoded writer). No remaining reader.
  , mcLodNeededQueue :: !(TVar [LodJob])
    -- ^ Async LOD-swap decode pipeline (2026-06-24, _ASYNC_LOD_DESIGN.md): the
    -- render-thread reconciler DISPATCH stage appends one 'LodJob' per cache-MISS
    -- candidate (cheap ~0ms STM append, NOT a decode); the 'meshLodWorker' pool
    -- pops jobs (STM 'retry' when empty), reads the disk-cached asset OFF the render
    -- thread, decodes EXACTLY the target LOD in C++ (engine-owned CpuMesh*), and
    -- pushes the result into the engine LOD staging queue. The render thread drains
    -- + applies (gate+splice+free). The job carries STRICT PRIMITIVES + the UUID
    -- ONLY — never a 'MeshBuffersH'/handle ptr or a lazy 'SceneObject' thunk — so
    -- the '-xn' optimistic-blackholing AV precondition is ABSENT (the crash-safety
    -- rule). Cleared on TP ('clearMeshCache').
    -- PIN_SOLE_FORCER(lod-queue): the writer (hs-render, 'runEngineLODReconcile')
    -- forces every cell and every 'LodJob' before the write ('QF.appendQueue'); the
    -- 'meshLodWorker' pool only matches evaluated cells. Never write this TVar with
    -- an unforced list (2026-11-06: the old @modifyTVar' (q ++ jobs)@ left the spine
    -- and the jobs to the workers, two of which could force the same cell).
  , mcReadyInvalid :: !(IORef (Set.Set LLUUID))
    -- ^ M69 "black on turn": request-layer readiness invalidations for meshes whose
    -- HOT atlas residency was successfully evicted to WARM. The engine UUID->handle
    -- map deliberately retains the WARM handle and its host-atlas bytes, so its
    -- all-tier "resolved" snapshot cannot itself express "needs re-upload". This
    -- render-thread-only ledger supplies that missing negative state to MESHREDRIVE.
    -- PIN_RENDER: the successful demote, this insert, the re-drive promote, and the
    -- confirmed-HOT erase all run on hs-render. No lock is added and the texture-manager
    -- order lookup < claim < pendingUploads < resolution < {flip, meshReady} is untouched.
  }

-- | One async LOD-swap decode job (render→worker, over 'mcLodNeededQueue'). ALL
-- fields are STRICT primitives + the bare UUID — the crash-safety boundary: a
-- worker thread may touch these freely, but NEVER a handle ptr / GPU resource /
-- lazy scene thunk. The handle is re-resolved by UUID on the RENDER thread at apply
-- (a free between dispatch and apply just makes the re-resolve return null → drop).
data LodJob = LodJob
  { ljUuid      :: !LLUUID   -- ^ target mesh UUID (re-resolved on the render thread at apply)
  , ljLevel     :: !Int      -- ^ target LOD level (0=high,1=medium,2=low,3=lowest)
  , ljHighCount :: !Int      -- ^ HIGH submesh count at dispatch (GAP6 cross-check)
  , ljGen       :: !Int      -- ^ mcGeneration at dispatch (TP stale-gen discard)
  , ljEpoch     :: !Word64   -- ^ handle promote_epoch at dispatch (BLOCKER H1 gate)
  }

-- | Disk cache subdirectory from UUID (first hex char for bucket distribution).
uuidSubdir :: LLUUID -> String
uuidSubdir uuid = [head (uuidToString uuid)]

-- | Full disk cache path for a mesh UUID.
diskCachePath :: MeshCache -> LLUUID -> FilePath
diskCachePath mc uuid =
  let uuidStr = uuidToString uuid
      subdir = uuidSubdir uuid
  in mcDiskCache mc </> subdir </> (uuidStr ++ ".mesh")

-- | Create a new mesh cache.
newMeshCache :: HttpThrottle -> IO MeshCache
newMeshCache throttle = do
  _ <- evaluate meshPumpEarlyoutEnabled  -- latch the opt-out once at startup
  mgr <- HC.newManager (TLS.tlsManagerSettings
    { HC.managerConnCount = 16
    , HC.managerResponseTimeout = HC.responseTimeoutMicro (30 * 1000000)
    })
  -- C5 cache-migration: the mcEntries TVar is retired (engine owns mesh LRU).
  downloads <- newTVarIO 0
  decoded <- newIORef 0
  failed <- newIORef 0
  diskHits <- newIORef 0
  diskMiss <- newIORef 0
  attempts <- newTVarIO Map.empty
  let cacheDir = "cache/meshes"
  createDirectoryIfMissing True cacheDir
  mapM_ (\c -> createDirectoryIfMissing True (cacheDir </> [c]))
    (['0'..'9'] ++ ['a'..'f'])
  decodeSem <- newQSem 10  -- BoxName-proven knee: 10 (was 32 = 2.7x oversubscription on 12 cores)
  putStrLn $ "[MESH] In-process off-heap mesh loading (no pipe IPC)"
  hFlush stdout
  gen <- newIORef 0
  diagPrev <- newIORef 0
  dlFrames <- newIORef Map.empty
  frameRef <- newIORef 0
  touched <- newIORef Set.empty
  renderFrame <- newTVarIO 0
  fetchFrame <- newIORef 0
  avatarPopulation <- newIORef 0
  fetchDecision <- newIORef Map.empty
  lookupCount <- newIORef 0
  peekCount   <- newIORef 0   -- Fix-J (iter N+4): peekMesh telemetry counter
  -- C5 cache-migration: the oracle vertex/scale retention IORefs are deleted.
  -- MESH PUMP state: shared needed-queue + worker-visible cap + wall-clock maps.
  neededQueue   <- newTVarIO []
  shadowNeededQueue <- newTVarIO []
  shadowWaiterDone <- newEmptyMVar
  shadowWaiterStop <- newTVarIO False
  shadowFeed <- lookupEnv "OPENGIRL_SHADOW_FEED_A1"
  getMeshCapRef <- newIORef ""
  inflightSince <- newIORef Map.empty
  retryReady    <- newIORef Map.empty
  -- Async LOD-swap decode pipeline: the render→worker job queue (empty until the
  -- reconciler first dispatches a cache-MISS job).
  lodNeeded     <- newTVarIO []
  readyInvalid  <- newIORef Set.empty
  -- C4 cache-migration: mcDecodedBacklog retired (the deleted CEDecoded backlog gate).
  -- NOTE: positional construction -- mcDiskMiss sits immediately after mcDiskHits in the
  -- data declaration, so diskMiss must sit immediately after diskHits here.
  let mc = MeshCache mgr downloads decoded failed cacheDir diskHits diskMiss decodeSem throttle attempts gen diagPrev dlFrames frameRef touched renderFrame fetchFrame avatarPopulation fetchDecision lookupCount peekCount shadowWaiterDone shadowWaiterStop (shadowFeed == Just "1") shadowNeededQueue neededQueue getMeshCapRef inflightSince retryReady lodNeeded readyInvalid
  putStrLn $ "[MESHASYNC] feature=" ++ (if meshCreateAsyncEnabled then "1" else "0")
          ++ " audit=" ++ (if meshCreateBlobAuditEnabled then "1" else "0")
          ++ " sabotage=" ++ (if meshCreateBlobSabotageEnabled then "1" else "0")
          ++ " stats=" ++ (if meshCreateAsyncStatsEnabled then "1" else "0")
          ++ " decodeSlots=2"
  hFlush stdout
  -- Spawn the persistent fetch-worker pool (continuous 8-in-flight mesh pump).
  -- Workers block on the empty queue until 'requestMeshes' first publishes it.
  mapM_ (\_ -> forkIO (meshFetchWorker mc)) [1 .. meshFetchWorkers]
  -- Owner exception: feed caused visible flicker; default OFF until caching or deletion.
  putStrLn $ "[ShadowFeed] app=" ++ (if shadowFeed == Just "1" then "1" else "0")
  if shadowFeed == Just "1"
    then do
      c_engine_shadow_demand_start
      _ <- forkIO (shadowDemandWaiter mc `finally` putMVar shadowWaiterDone ())
      pure ()
    else putMVar shadowWaiterDone ()
  putStrLn $ "[MESH] Spawned " ++ show meshFetchWorkers ++ " persistent fetch workers (continuous pump)"
  hFlush stdout
  -- Async LOD-swap decode pipeline (step 8): spawn the LOD decode-worker pool. These
  -- workers block on 'mcLodNeededQueue' (zero CPU) until the reconciler first
  -- dispatches a MISS job.
  --
  -- C3 2026-08-13: sized by the ONE authority (Viewer.PoolSizing). Pre-C3 this was
  -- `max 2 (getNumProcessors - (8 fetch + 4 occlusion))` -- i.e. it budgeted against
  -- twelve LOGICAL PROCESSORS while the RTS handed Haskell six capabilities. These are
  -- Haskell threads doing decode work: they consume CAPABILITIES, and that is what the
  -- authority budgets them against. The mis-basing broke in BOTH directions at once --
  -- floored to 2 here (12-12), while a 32-thread box forked TWENTY of them onto six
  -- capabilities. Same integer as today on this box; sane at both ends.
  nproc <- getNumProcessors
  let nLod = PS.psMeshLodWorkers PS.poolSizing
  mapM_ (\_ -> forkIO (meshLodWorker mc)) [1 .. nLod]
  PS.reportMeshLodActual nLod
  putStrLn $ "[MESH] Spawned " ++ show nLod ++ " async LOD decode workers (hw=" ++ show nproc
          ++ ", caps=" ++ show (PS.psRtsCaps PS.poolSizing) ++ ")"
  hFlush stdout
  pure mc

-- | Pre-load entire disk cache at startup (non-blocking).
-- Forks background threads to scan, decode, and create GPU buffers for all cached meshes.
-- The render loop starts immediately; meshes appear as they become ready.
warmDiskCache :: MeshCache -> IO ()
warmDiskCache mc = do
  let cacheDir = mcDiskCache mc
  -- Scan all 16 hex subdirectories for .mesh files
  allFiles <- concat <$> mapM (\c -> do
    let subdir = cacheDir </> [c]
    files <- listDirectory subdir
    pure [(subdir </> f, takeBaseName f) | f <- files, takeExtension f == ".mesh"]
    ) (['0'..'9'] ++ ['a'..'f'])
  -- Parse UUID from filename
  let validEntries = [(uuid, path) | (path, base) <- allFiles
                     , length base == 36  -- UUID string length
                     , Just uuid <- [uuidFromString base]]
      total = length validEntries
  putStrLn $ "[MESH] Warming disk cache: " ++ show total ++ " files (background)"
  hFlush stdout
  -- C4 cache-migration: the de-dup is the engine CLAIM set (the pump's engine-
  -- authoritative filter subtracts it) — claimed PER-FORK below (try-claim; skip + no
  -- release if another path already owns it), replacing the bulk mcEntries CEDownloading
  -- de-dup write (mcEntries holds only CEReady/CEWarm post-C4).
  -- Fork background threads for each file (QSem throttles concurrency).
  -- File read is INSIDE the QSem bracket — limits concurrent memory to 32 × maxMeshSize.
  -- Previously all 2000+ files were read simultaneously, causing ~300MB of GHC-heap ByteStrings
  -- to wait for decode slots. Now readFileOffHeap puts data in C-malloced memory (off GHC heap).
  -- C3 cache-migration: warmDiskCache fires AT cold-load — exactly when [MIP-BLIT]
  -- is seen — so it MUST NOT write the heavy lazy CEDecoded into the shared TVar
  -- (the legacy decode-to-DecodedMesh path was a second cross-HEC AV surface). Each
  -- forked thread now reads the file off-heap, CLASSIFIES the header (the same
  -- c_mesh_asset_is_rigged probe the live worker uses), and PUSHES the raw bytes
  -- into the engine C++ staging queue with the matching is_unparseable flag:
  -- rg==0|1 → 0 (engine-decodable on render); rg==-1 OR engine-decode opted-out
  -- → 1 (Haskell-decode on render). This MUST mirror the live worker — hardcoding
  -- is_unparseable=0 (the old C3 draft) forced ALL warm bytes through the engine
  -- decoder, permanently CEFailing any disk-cached .mesh the engine can't parse
  -- but the Haskell decoder can (a silent cold-load regression on the [MIP-BLIT]
  -- path itself). The render thread decodes the drained bytes (engine C++ for
  -- parseable, Haskell-on-render for unparseable) and writes CEReady — no
  -- DecodedMesh ever materializes on the GHC heap or in mcEntries.
  -- The cold-load oracle vertex/scale retention (Patch 35 / Patch 21) consumed the
  -- now-absent `dm`; it was a diagnostic scaffold and is removed (no render-path use).
  -- mcGeneration gen-guard + the threadDelay-on-full backpressure mirror the worker.
  mapM_ (\(uuid, path) -> do
    warmGen <- readIORef (mcGeneration mc)
    _ <- forkIO $ do
      -- C4: try-claim in the engine set; if another path already owns it, skip (no
      -- release — we don't own it). On a won claim, release on EVERY exit.
      gotClaim <- rendererMeshTryClaim (uuidBytes uuid)
      when gotClaim $ (`finally` rendererMeshReleaseClaim (uuidBytes uuid)) $ do
        result <- try $
          bracket_ (waitQSem (mcDecodeSem mc)) (signalQSem (mcDecodeSem mc)) $ do
            meshData <- readFileOffHeap path
            if BS.length meshData < 32
              then fail "File too small"
              else do
                atomicModifyIORef' (mcDiskHits mc) (\x -> (x+1, ()))
                -- CLASSIFY (header-only, no decompress) exactly like the live worker so
                -- a warm .mesh the engine can't parse but Haskell can routes to the
                -- render-thread Haskell decode (unparseable=1) instead of terminal-CEFail.
                rg <- if not engineMeshDecodeEnabled then pure (-1) else
                        BS.useAsCStringLen meshData $ \(p, l) ->
                          c_mesh_asset_is_rigged (castPtr p) (fromIntegral l)
                let unparseable = if rg == 0 || rg == 1 then 0 else 1  -- 1 => Haskell-decode on render
                -- PIN_SOLE_FORCER(initial-mesh-payload): warm/live/replay all
                -- converge on the same bounded worker decode + queue commit.
                _ <- stageInitialMesh mc uuid meshData warmGen unparseable
                pure ()
        case (result :: Either SomeException ()) of
          -- C4 cache-migration: a warm-disk-cache read failure is BENIGN — do NOT write
          -- a CEFailed String into the shared mcEntries TVar (the String is the -xn
          -- heavy-lazy AV class a forkIO worker must never hand the render's deepseq).
          -- The uuid simply stays un-resolved; the pump re-requests it over HTTP. Just
          -- bump the diagnostic counter.
          Left _e  -> atomicModifyIORef' (mcFailed mc) (\n -> (n + 1, ()))
          Right () -> pure ()
    pure ()
    ) validEntries

-- | Look up a mesh by UUID. Returns @Just@ 'MeshBuffersH' (primitive off-heap
-- handle) if @CEReady@. Session-22 Variant B Option 1: no Haskell-side record
-- reconstruction; consumers call the targeted @c_mesh_buffers_*@ FFI accessor
-- they need directly from the handle.
--
-- Session-42 TAM Warm-tier S3: CEWarm hit triggers a lazy on-render-touch
-- promote (per design memo §5a). The cache entry is optimistically
-- transitioned CEWarm → CEReady in 'mcEntries' inside the same STM read so
-- subsequent lookups see Hot immediately; the engine-side
-- @c_mesh_buffers_promote_to_hot@ FFI is fired outside the STM transaction.
-- On UMA the promote is atomic state-only (no DMA latency); on discrete the
-- engine queues the host→device copy, drained per-frame by
-- @c_mesh_cache_drain_pending_tier_transitions@. The render path uses the
-- same 'MeshBuffersH' returned here; if the discrete-path promote is still
-- in flight the draw would render against the device atlas slot whose data
-- is stale-or-missing for ~1-3 frames (matching the design memo §5a
-- trade-off — visible "blink in" briefly, no crash). S3 defaults to this
-- semantic; an LOD0 fallback or skip-frame option is a future tunable.
lookupMesh :: MeshCache -> LLUUID -> IO (Maybe MeshBuffersH)
lookupMesh mc uuid = do
  -- Session-43 TAM α-deep S3 (α): increment STM-contention telemetry counter.
  -- Cohort observability per dispatch (b). Cheap: lock-free atomicModifyIORef'.
  atomicModifyIORef' (mcLookupCount mc) (\n -> (n + 1, ()))
  -- C4 cache-migration (the draw-path repoint): READ the engine UUID->handle map
  -- (g_mesh_by_uuid, C2) + the engine tier_state, NOT the shared mcEntries TVar, so
  -- the render thread is off the cache-lineage TVar for the drawable-handle class.
  -- EQUIVALENCE-PROVEN by the C2 [C2ORACLE] (g_mesh_by_uuid == the mcEntries
  -- CEReady/CEWarm handle set, mismatch=0/missing=0). C5 cache-migration: mcEntries +
  -- reconcileTierFast are now RETIRED — the engine tier_state is the SOLE residency
  -- truth; this read IS the authoritative source (no Haskell-side cache to reconcile).
  --
  -- Semantic map (1:1 with the pre-C4 confirm-on-HOT path; "CEReady/CEWarm" below are
  -- the historical tier names, now == engine tier_state HOT/WARM):
  --   * null handle (uuid not in the map)        -> Nothing (NULL-CHECK BEFORE tier —
  --     c_mesh_buffers_get_tier returns HOT=0 on a null handle, so without this guard
  --     a missing uuid would read as HOT and we'd draw a freed/absent slot).
  --   * tier==HOT                                 -> Just h (drawable).
  --   * tier==WARM / IN_TRANSIT                   -> fire promote, return Nothing
  --     (confirm-on-HOT: skip the draw this frame until the host->device promote
  --     finalizes — the engine tier flips to HOT and the NEXT-frame lookup draws it;
  --     no Haskell reconcile step is involved). The legacy optimistic flip is GONE.
  -- borrowed-ptr lifetime: c_mesh_lookup_by_uuid returns a BORROWED handle. It is
  -- safe to read tier / fire promote on it here because c_mesh_buffers_release is
  -- RENDER-THREAD-ONLY (TP clear + evictWarmOldest), so a worker can never free it
  -- mid-call. DO NOT move release to a worker without retaining across this window
  -- (this protects the Path-B threading phase this arc enables).
  p <- BS.useAsCString (uuidBytes uuid) (c_mesh_lookup_by_uuid . castPtr)
  if p == nullPtr
    then pure Nothing
    else do
      t <- c_mesh_buffers_get_tier p
      if t == meshTierHotVal
        then pure (Just (MeshBuffersH p))
        else do
          _ <- c_mesh_buffers_promote_to_hot p   -- WARM/IN_TRANSIT: promote, skip draw
          pure Nothing

-- | Session-43 TAM α-deep S3 (α): per-object render-path mesh lookup with
-- snapshot fast-path + lookupMesh fallback. The snapshot ('snapshotMeshCache')
-- returns CEReady-only entries (post-S3-revert behavior); CEWarm entries are
-- absent from the snapshot Map. When a render call-site does
-- @Map.lookup mid snap@ and gets @Nothing@, this helper falls back to
-- 'lookupMesh' which has the existing CEWarm-handling + promote-enqueue
-- wiring (MeshCache.hs:447-456) — routing the per-object render-touch through
-- the correct cardinality (per-mesh-on-demand, NOT per-frame all-meshes).
--
-- Returns @Just h@ on success (CEReady from snapshot OR CEWarm from
-- lookupMesh which optimistically promoted to CEReady + enqueued promote);
-- @Nothing@ on miss (CEDownloading / CEDecoded transient / CEFailed / not
-- in mcEntries — caller skips render this frame, retries next).
--
-- See <auto-memory>/session_43_tam_alpha_deep_amd_session2.md for storm-
-- pattern evidence that motivated the per-object cardinality fix.
--
-- Fix-J (iter N+4 2026-05-17) USAGE GUIDANCE: this function's promote side
-- effect is intentional for DRAW-PATH call sites (mesh handle returned will
-- be used for selectLODBuffers + render; the mesh must be in HOT tier).
-- For METADATA-ONLY call sites (e.g. reading mbGetIsRigged /
-- mbGetSkinJointCount / mbGetIndexCount for visibility-planning or oracle
-- queryMesh use), prefer 'peekMesh' which returns the handle for CEReady
-- AND CEWarm without firing the promote. Pre-Fix-J, the per-60-frame
-- meta-fetch at app/OpenGirl.hs:4779-4791 used lookupMeshWithSnapshot
-- which inadvertently promoted CEWarm meshes through this fallback path,
-- creating the hot↔warm thrash documented in
-- <repo>/memory/design_atlas_grace_period_after_cache_spike_2026-05-16.md.
-- The peek-vs-lookup split (peekSTM vs lookupSTM in [TAM-WARM-LRU])
-- attributes per-window cardinality to the correct caller class.
lookupMeshWithSnapshot :: MeshCache -> Map.Map LLUUID MeshBuffersH -> LLUUID -> IO (Maybe MeshBuffersH)
lookupMeshWithSnapshot mc snap uuid =
  case Map.lookup uuid snap of
    Just h  -> pure (Just h)
    Nothing -> lookupMesh mc uuid

-- | Session-43 TAM α-deep S3 (α): read + reset the lookupMesh STM-call
-- counter. Called by OpenGirl every 600 frames as part of the [TAM-WARM-LRU]
-- log line, giving cohort harness per-window STM-rate observability.
getAndResetLookupCount :: MeshCache -> IO Word64
getAndResetLookupCount mc =
  atomicModifyIORef' (mcLookupCount mc) (\n -> (0, n))

-- | Fix-J (iter N+4 2026-05-17): tier-agnostic non-mutating handle lookup.
-- Returns @Just h@ for CEReady AND CEWarm; @Nothing@ for CEDecoded /
-- CEFailed / not-in-map. Does NOT mutate mcEntries, does NOT fire
-- 'c_mesh_buffers_promote_to_hot', does NOT increment mcLookupCount.
-- Caller responsible for understanding that returned handle may have
-- stale GPU buffers if tier is Warm — only struct-member metadata reads
-- (mbGetIsRigged, mbGetSkinJointCount, mbGetIndexCount, mbGetSubmeshRanges)
-- are guaranteed valid since those read the C-side header, not the GPU
-- vertex/index buffer contents.
--
-- Use this for *metadata-only* call sites (e.g. the per-60-frame Variant B
-- Option 1 meta-fetch at OpenGirl.hs that reads rigged/joint-count/index-
-- count for visibility planning). Pre-Fix-J these call sites used
-- 'lookupMeshWithSnapshot' which falls back to 'lookupMesh' on snapshot
-- miss; 'lookupMesh' optimistically promotes CEWarm→CEReady which
-- triggered Tier1 hot↔warm thrash (60-frame period, deterministic 39-mesh
-- victim set — see <repo>/memory/design_atlas_grace_period_after_cache_
-- spike_2026-05-16.md §3.1 trace for the empirical evidence and
-- A/-adversarial-ratified mechanism diagnosis).
peekMesh :: MeshCache -> LLUUID -> IO (Maybe MeshBuffersH)
peekMesh mc uuid = do
  atomicModifyIORef' (mcPeekCount mc) (\n -> (n + 1, ()))
  -- C4 cache-migration (draw-path repoint): tier-agnostic non-mutating lookup off the
  -- engine UUID->handle map (g_mesh_by_uuid), NOT the shared mcEntries TVar. A non-null
  -- handle = Just (the pre-C4 CEReady ∪ CEWarm case — both held a live handle; the
  -- C-side struct HEADER metadata mbGetIsRigged/joint-count/index-count/submesh-ranges
  -- this peek's callers read is valid in HOT AND WARM, exactly as before). null = Nothing
  -- (CEDownloading/CEFailed/miss). Borrowed ptr — safe (release is render-thread-only).
  p <- BS.useAsCString (uuidBytes uuid) (c_mesh_lookup_by_uuid . castPtr)
  pure $! if p == nullPtr then Nothing else Just (MeshBuffersH p)

-- | Mission-0 kept-visible recovery (2026-06-10): filter a candidate mesh-UUID
-- list down to the CEWarm members in ONE STM read (no per-UUID transactions, no
-- promote side effect, no counter noise). The caller (OpenGirl's kept-touch
-- pass) fires 'lookupMesh' on exactly these to enqueue their promotes — the
-- bounded per-object cardinality Fix-J demands, instead of a per-frame
-- all-meshes promote storm. O(k log m) for k candidates.
{-# INLINE warmMembers #-}
warmMembers :: MeshCache -> [LLUUID] -> IO [LLUUID]
warmMembers _mc mids =
  -- C4 cache-migration (draw-path repoint): the CEWarm members come from the engine
  -- tier_state (g_mesh_by_uuid lookup + get_tier == WARM), NOT the mcEntries TVar.
  -- The caller fires 'lookupMesh' on exactly these to enqueue their promotes (bounded
  -- per-object cardinality, Fix-J). k candidates → k borrowed lookups (off the per-draw
  -- hot loop; the kept-touch pass already pre-filters visMids). IN_TRANSIT is excluded
  -- (only a settled WARM mesh needs a fresh promote; an in-transit one is already on
  -- its way). Borrowed ptrs — release is render-thread-only.
  filterM (\m -> do
    p <- BS.useAsCString (uuidBytes m) (c_mesh_lookup_by_uuid . castPtr)
    if p == nullPtr
      then pure False
      else (== meshTierWarmVal) <$> c_mesh_buffers_get_tier p) mids

-- | Fix-J (iter N+4 2026-05-17): read + reset the peekMesh telemetry
-- counter. Called by OpenGirl alongside 'getAndResetLookupCount' so the
-- per-window log line can show both metrics ("draw-touches" vs
-- "peek-reads") for cardinality-attribution observability.
getAndResetPeekCount :: MeshCache -> IO Word64
getAndResetPeekCount mc =
  atomicModifyIORef' (mcPeekCount mc) (\n -> (0, n))

-- C5 cache-migration: confirmOnHotEnabled / lastTierGenRef / reconcileMcEntries /
-- reconcileTierFast + the OPENGIRL_TIER_CONFIRM_ON_HOT flag are DELETED. They kept the
-- mcEntries CEReady/CEWarm in sync with the engine tier; with mcEntries retired the
-- draw path (lookupMesh/peekMesh, C4) reads the engine tier DIRECTLY, so there is no
-- Haskell-side cache state to reconcile. The orbit-away-then-back / rest-then-turn blink
-- class these were built to kill is now settled in <=1 frame by reading engine tier live.

-- | Snapshot all ready mesh buffers as a pure Map of primitive off-heap
-- handles. Promotes all pending @CEDecoded@ entries to GPU buffers in one
-- burst, then returns the @CEReady@ handle map. Session-22 Variant B
-- Option 1: no record reconstruction on the hot path. Consumers pattern-match
-- on the handle and call @c_mesh_buffers_*@ FFI directly per-field.
--
-- Session-32 Slot 1 (Stage G distance-sort): @distMap@ is the per-UUID
-- camera-relative squared-distance map (see @cachedDistMapRef@ in OpenGirl).
-- @CEDecoded@ entries are sorted by distance before promote so nearer meshes
-- get GPU buffers (and are therefore renderable) before farther ones, matching
-- the HTTP-layer distance-sort already shipped at @6781172@. Pass @Map.empty@
-- when distance is unknown / non-render path (Oracle, health checks).
snapshotMeshCache :: MeshCache -> Map.Map LLUUID Float -> IO (Map.Map LLUUID MeshBuffersH)
snapshotMeshCache mc distMap = do
  -- Session-43 TAM α-deep S3 (α): CEReady-only filter restored (pre-S1 shape).
  -- The S1 CEWarm-promote-on-snapshot path was reverted after S2 cohort 2
  -- empirically confirmed A/'s storm-pattern flag (per-frame all-meshes
  -- cardinality oscillates Hot↔Warm at snapshot-frequency, defeating TAM
  -- atlas-pressure-relief). The correct-cardinality replacement lives at the
  -- per-object render call-sites (OpenGirl.hs:3811 / 4318 / 5798-5802):
  -- Map.lookup miss falls back to lookupMesh (which has CEWarm-handling +
  -- promote-enqueue), routing CEWarm entries through per-object cardinality
  -- instead of per-frame all-meshes. See
  -- <auto-memory>/session_43_tam_alpha_deep_amd_session2.md for storm-pattern
  -- evidence + S3 (α) iteration-on-architecture rationale.
  -- C5 cache-migration: mcEntries is retired — there is no Haskell Map to read,
  -- deepseq, or write. The staging drain below decodes + REGISTERS each new handle
  -- directly into the engine (g_mesh_by_uuid), and the returned snapshot is built
  -- from the engine HOT set. The cross-HEC heavy-payload force that produced the
  -- [MIP-BLIT] -xn blackholing AV remains structurally absent (no heavy lazy value
  -- ever sat in the Map; now there is no Map at all).
  let maxDist  = 1e10 :: Float
  -- C3 cache-migration (the [MIP-BLIT] AV-KILL core): RENDER DRAIN of the engine
  -- C++ staging queue → CEReady handle. The forkIO worker pushes raw bytes; the
  -- render thread (this function) drains them, decodes (engine C++ for parseable,
  -- Haskell-on-render for the rare rg==-1), and registers the resulting handle into
  -- the engine UUID map — a RENDER-THREAD write, so the draw path reading
  -- g_mesh_by_uuid is unchanged. No heavy lazy value crosses HECs => the -xn
  -- optimistic-blackholing AV precondition is gone. Preserves: nearest-first ordering
  -- (sort within the drained batch), the capacity-park atlas-full retry, the TP
  -- stale-gen discard (gen-guard + free).
  do
    depth <- c_mesh_staging_depth
    SS.snMarkGate   -- SNAPSPLIT leaf 1 close: entry + caller distMap read + this probe
    if depth == 0 then emitMeshCreateAsyncTerminal mc else do
      when meshCreateAsyncStatsEnabled $
        writeIORef meshCreateAuditTerminalEmittedRef False
      capRetry <- readIORef meshCapacityRetryRef
      fNow <- readTVarIO (mcRenderFrame mc)
      curGen <- readIORef (mcGeneration mc)
      let outCap = 512 :: Int   -- large enough that a settled frame drains all ready items
      (drained, nStale, nUnparse) <- allocaArray outCap $ \outP -> do
        n <- fromIntegral <$> c_mesh_staging_drain (fromIntegral outCap) outP
        items <- mapM (\i -> do
                    let slotP = outP `plusPtr` (i * sizeOf (undefined :: MeshStagedItemC))
                    it <- peek slotP
                    -- reconstruct the LLUUID from the inline 16 raw bytes of this slot
                    muuid <- uuidFromBytes <$> BS.packCStringLen (castPtr (msiUuidPtr slotP), 16)
                    pure (muuid, it)) [0 .. n - 1]
        -- STALE-GEN: an item pushed before a TP (gen /= curGen) is freed + dropped.
        let isStale (_, it) = msiGen it /= fromIntegral curGen
            (staleItems, freshItems0) = (filter isStale items, filter (not . isStale) items)
        mapM_ (\(_, it) -> c_mesh_staging_free (msiBytes it)) staleItems
        -- Items whose UUID failed to reconstruct (defensive; should never happen) → free+drop.
        let (badItems, freshItems) = ( [it | (Nothing, it) <- freshItems0]
                                     , [(k, it) | (Just k, it) <- freshItems0] )
        mapM_ (\it -> c_mesh_staging_free (msiBytes it)) badItems
        let nUnp = length [() | (_, it) <- freshItems,
                               msiPayloadKind it == meshPayloadRawHaskell]
        -- SNAPSPLIT counters. Both are ccall returns already forced by the code
        -- around them (`if depth == 0` and `[0 .. n-1]`), so this observes
        -- nothing new. nStale/nUnp are deliberately NOT recorded: they are
        -- length-thunks that today are forced only on the mod-60 [Stage7] line,
        -- and snDrainN - snDecN - snDeferN gives the same quantity for free.
        SS.snNoteDrain (fromIntegral depth) n
        pure (freshItems, length staleItems + length badItems, nUnp)
      -- NEAREST-FIRST: the pump publishes nearest-first so FIFO≈distance, but re-sort
      -- within the drained batch by distMap (mirror the CEDecoded promote sort) so the
      -- nearest items in this batch decode first. The one-frame skew across budget
      -- boundaries is acknowledged (FIFO≈, not global-nearest) and bounded by outCap.
      -- SNAPSPLIT leaf 2 close (drain + marshal + stale filter). The sort below
      -- is LAZY and is forced by the mapM that follows, so its cost lands in
      -- leaf 3 -- deliberately: forcing it here to buy a snSortMs leaf would be
      -- a NEW O(n) traversal. It is recovered offline as
      -- snLoopMs - snItemsMs - snReqMs.
      SS.snMarkDrain
      let drainedSorted = sortOn (\(k, _) -> Map.findWithDefault maxDist k distMap) drained
      -- DRAIN BUDGET (2026-07-26, BoxName) — the 0.1%-low fix.
      --
      -- MEASURED: at the TestVenue club, 74 av, settled, this drain produced frames of
      -- 973 ms and 1048 ms, of which meshSnap was 831 ms and 778 ms. On those same
      -- frames the GC contributed 21 ms and 18 ms — about 2%. So the 0.1% low is
      -- THIS loop, not the GC pause class the whole arc has been chasing.
      --
      -- Cause: `outCap = 512` above lets ONE frame decode and GPU-promote up to 512
      -- staged meshes. A burst of arrivals therefore lands entirely in a single
      -- frame. The comment on outCap ("large enough that a settled frame drains all
      -- ready items") describes the intent exactly — it was tuned for throughput,
      -- and the tail is the cost nobody was looking at.
      --
      -- Fix: stop when the frame's drain budget is spent and requeue the rest. This
      -- reuses the EXISTING capacity-park requeue path verbatim, which is already
      -- exercised on every atlas-full retry — so deferred items keep their bytes
      -- counted, keep their generation, and re-drain next frame in nearest-first
      -- order. Nothing is dropped; the work is spread, not discarded.
      tDrainStart <- getMonotonicTime
      assetPromoted <- mapM (\(k, it) -> do
        -- SNAPSPLIT per-item probe. Called at the TOP of the lambda and closes
        -- the PREVIOUS item's span into whichever bucket that item declared --
        -- which is why the decode branch's five exit points are untouched and
        -- nothing here is restructured. Zero allocation (one malloc'd Ptr Int64).
        SS.snItemTick
        -- CAPACITY-PARK backoff: a uuid still inside its atlas-full retry window is
        -- requeued (keeping its bytes counted) WITHOUT a decode this frame.
        let parked = case Map.lookup k capRetry of
                       Just lastF -> fNow < lastF + meshCapacityRetryFrames
                       Nothing    -> False
        -- Budget check is per item, so the worst case is budget + ONE item's decode
        -- (an item already started is never abandoned half-done).
        overBudget <- if meshDrainBudgetSec <= 0
                        then pure False
                        else do tNow <- getMonotonicTime
                                pure (tNow - tDrainStart > meshDrainBudgetSec)
        if parked || overBudget
          then do
            SS.snClassReq   -- SNAPSPLIT: requeue-class item (snDeferN = the drain-budget confound detector)
            committed <- requeueInitialMesh k it
            if committed
              then pure (k, AssetDefer)
              else do
                c_mesh_staging_free (msiBytes it)
                pure (k, AssetSoftFail)
          else do
            -- SNAPSPLIT charges original source bytes, not the potentially larger
            -- packed CPU blob.  offset 36 is the Step-2 append-only ABI field.
            SS.snClassDec (fromIntegral (msiSourceLen it))
            if msiPayloadKind it == meshPayloadRawHaskell
              then do
                -- UNPARSEABLE (rg==-1, rare): the PURE Haskell decode pipeline ON THE
                -- RENDER THREAD (no heavy lazy value crosses HECs — this is the render
                -- thread itself). bytes viewed zero-copy (valid until we free below).
                -- try-guarded → CEFailed on any decode exception (fail-safe, no crash).
                bytesBS <- BSU.unsafePackCStringLen (castPtr (msiBytes it), fromIntegral (msiLen it))
                tRead0 <- getMonotonicTime
                mdm <- try (do
                          dm <- case decodeMeshAssetAll bytesBS of
                                  Nothing -> ioError (userError "C3 unparseable: decodeMeshAssetAll failed")
                                  Just allLODs -> case decodeMeshLOD (malHigh allLODs) of
                                    Nothing -> ioError (userError "C3 unparseable: decodeMeshLOD failed")
                                    Just dmHigh -> pure (populateRiggedLowerLODs allLODs (malHigh allLODs) dmHigh)
                          _ <- evaluate (VS.length (dmStaticVerts dm) + VS.length (dmSkinnedVerts dm))
                          pure dm) :: IO (Either SomeException DecodedMesh)
                noteMeshHaskellRead k (fromIntegral (msiLen it)) tRead0
                  (case mdm of { Right _ -> True; Left _ -> False })
                case mdm of
                  Left _  -> do
                    c_mesh_staging_free (msiBytes it)
                    dropUndecodable (diskCachePath mc k)
                    pure (k, AssetTerminal)
                  Right dm -> do
                    mh <- promoteDecodedToGPU dm
                    c_mesh_staging_free (msiBytes it)
                    case mh of
                      Just h -> do
                        when (lodReconcilerEnabled && dmIsRigged dm) $
                          -- BOUNDARY: LLUUID -> MeshKey on entry to the LOD maps.
                          do
                            let MeshBuffersH hp = h
                            ES.seed hp (fromIntegral (length (dmRanges dm)))
                            pure ()
                        SS.snNoteOk   -- SNAPSPLIT: snDecN - snOkN = decode failures
                        pure (k, AssetOk h)
                      Nothing -> do
                        -- [MESHDROP] (2026-08-12, atlas-TP rung B2). The SILENT sibling of
                        -- '[MeshFail]' below — and the only place a mesh can be dropped
                        -- with no record at all.
                        --
                        -- Why this exists. C/ raised the self-wearables-post-TP symptom
                        -- (clothes + head never load after a teleport, 2nd sighting) with the
                        -- hypothesis: post-TP atlas exhaustion -> arriving wearable meshes
                        -- cannot allocate -> self never resolves. That chain is TESTABLE on the
                        -- engine-decode branch below, which logs '[MeshFail] reason=2' on
                        -- atlas-capacity refusal — and in the owner's 8302-frame 2026-08-12
                        -- session it fired **zero times**, across both TPs and the entire
                        -- 96.5%-occupancy window. So the chain is unsupported THERE.
                        --
                        -- But it could never have been seen HERE: this branch reaches
                        -- 'promoteDecodedToGPU', whose failure is a bare 'Nothing' (a
                        -- 'rendererCreateBuffer' that returned no handle = an atlas refusal, or
                        -- a zero-vertex decode) and whose caller — this line, until now —
                        -- discarded it without a word. A wearable dropped here is invisible.
                        --
                        -- 'class=' is the arrival class C/ asked for: rigged meshes ARE the
                        -- wearables/attachments, so a post-TP burst of class=rigged drops is
                        -- the symptom's signature, and its absence during a reproduced
                        -- wearables failure falsifies the atlas-exhaustion explanation.
                        -- Unconditional + counted, matching '[MeshFail]' (which is also
                        -- ungated — that is what makes its zero trustworthy).
                        -- ⛔ USE-AFTER-FREE TRAP — do NOT add fields here without checking.
                        -- 'c_mesh_staging_free' ran on the line above, and 'bytesBS' is a
                        -- ZERO-COPY view of that buffer (BSU.unsafePackCStringLen — see the
                        -- "valid until we free below" comment at the decode). Every 'dm' field
                        -- is a thunk over those freed bytes UNLESS something already forced it.
                        -- Only three things are safe here, and each for a specific reason:
                        --   class : 'promoteDecodedToGPU' binds `isRigged = dmIsRigged dm` and
                        --           BRANCHES on it before returning — forced on every path.
                        --   vtx   : the decode's `evaluate (VS.length (dmStaticVerts dm)
                        --           + VS.length (dmSkinnedVerts dm))` forces BOTH lengths.
                        --   n     : ours.
                        -- 'dmIdxs' is NOT safe: promoteDecodedToGPU touches it only in its
                        -- vertCount>0 branch, so on the vertCount==0 path — one of the two ways
                        -- to reach THIS line — it is still an unforced thunk over freed memory.
                        -- An earlier draft printed `idx=VS.length (dmIdxs dm)` and would have
                        -- read freed staging bytes on exactly the path this log exists to
                        -- report. Dropped, not "fixed by forcing earlier": forcing it on the
                        -- success path would charge every healthy mesh for a failure-only log.
                        n <- atomicModifyIORef' meshDropCountRef (\c -> (c + 1, c + 1))
                        putStrLn $ "[MESHDROP] uuid=" ++ take 8 (uuidToString k)
                                ++ " class=" ++ (if dmIsRigged dm then "rigged" else "static")
                                ++ " vtx=" ++ show (if dmIsRigged dm
                                                      then VS.length (dmSkinnedVerts dm)
                                                      else VS.length (dmStaticVerts dm))
                                ++ " total=" ++ show n
                        hFlush stdout
                        pure (k, AssetTerminal)
              else do
                -- PARSEABLE: the SAME engine C++ decode path as the prior STAGE 7.
                mh <- if msiPayloadKind it == meshPayloadCpuBlob
                        then c_mesh_buffers_create_from_blob (msiBytes it) (msiLen it)
                        else c_mesh_buffers_create_from_asset (msiBytes it) (msiLen it)
                if mh == nullPtr
                  then do
                    reason <- c_mesh_decode_last_fail_reason
                    putStrLn $ "[MeshFail] uuid=" ++ take 8 (uuidToString k)
                            ++ " reason=" ++ show reason
                            ++ (if reason == 2 then " atlas-capacity RETRY in "
                                                  ++ show meshCapacityRetryFrames ++ "f"
                                else if meshDecodeReasonIsTerminal reason
                                       then " terminal"
                                       else " soft-fail RE-FETCH (undocumented reason)")
                    hFlush stdout
                    if reason == 2
                      then do
                        -- atlas full: stamp the backoff + REQUEUE the bytes (keep them
                        -- counted) so a later frame re-drains them after the window.
                        atomicModifyIORef' meshCapacityRetryRef
                          (\m2 -> (Map.insert k fNow m2, ()))
                        noteMeshBudget bdAtlasFull [k]   -- [M6k-W2] witness: the atlas-full refusal is a budget decision
                        committed <- requeueInitialMesh k it
                        if committed
                          then pure (k, AssetDefer)
                          else do
                            c_mesh_staging_free (msiBytes it)
                            pure (k, AssetSoftFail)
                      else do
                        -- MESH RE-DRIVE part 3 (terminal narrowing). Only the four
                        -- reasons engine/mesh_decode.cpp documents as terminal keep the
                        -- old zero-retry permanence; every other reason is charged ONE
                        -- attempt and re-fetched (bytes freed either way, so this can
                        -- never become a re-decode storm — see AssetSoftFail's note).
                        c_mesh_staging_free (msiBytes it)
                        when (meshDecodeReasonIsBadBytes reason) $ dropUndecodable (diskCachePath mc k)
                        pure (k, if meshDecodeReasonIsTerminal reason
                                   then AssetTerminal else AssetSoftFail)
                  else do
                    atomicModifyIORef' meshCapacityRetryRef (\m2 -> (Map.delete k m2, ()))
                    c_mesh_staging_free (msiBytes it)
                    -- STAGE 7 <-> reconciler integration (unchanged): seed residentLodRef
                    -- at HIGH for engine-decoded rigged meshes so the reconciler manages them.
                    when lodReconcilerEnabled $ do
                      rg <- c_mesh_buffers_is_rigged mh
                      when (rg /= 0) $ do
                        smCount <- alloca $ \cntP -> do
                          _ <- c_mesh_buffers_get_submesh_ranges mh cntP
                          peek cntP
                        -- BOUNDARY: LLUUID -> MeshKey on entry to the LOD maps.
                        ES.seed mh (fromIntegral (smCount :: Word32))
                        pure ()
                    SS.snNoteOk   -- SNAPSPLIT: snDecN - snOkN = decode failures
                    pure (k, AssetOk (MeshBuffersH mh))) drainedSorted
      -- SNAPSPLIT: close the last item, then close leaf 3 (sort + decode loop).
      SS.snItemsEnd
      SS.snMarkLoop
      curFrame <- readTVarIO (mcRenderFrame mc)
      let aOk       = [(k, h) | (k, AssetOk h)     <- assetPromoted]
          aTerminal = [k      | (k, AssetTerminal) <- assetPromoted]
          aSoftFail = [k      | (k, AssetSoftFail) <- assetPromoted]
          nDefer    = length [() | (_, AssetDefer) <- assetPromoted]
          -- AssetDefer entries were requeued into the staging queue (no register).
      -- C4 cache-migration: a deterministic engine-decode failure routes to the C++
      -- terminal-DROP set (g_mesh_dropped). The render publish-filter excludes dropped
      -- uuids (no re-fetch/decode storm). Also bump mcAttempts to maxRetries so the
      -- worker-side retry gate agrees (the downgraded primitive residual, C6).
      mapM_ (\k -> rendererMeshMarkDropped (uuidBytes k)) aTerminal
      unless (null aTerminal) $
        atomically $ modifyTVar' (mcAttempts mc)
          (\am -> foldl' (\a k -> Map.insertWith max k 3 a) am aTerminal)
      -- MESH RE-DRIVE part 3: the SOFT-fail class charges exactly one attempt and only
      -- reaches the DROP set once the ordinary 3-attempt budget is spent — the same
      -- bounded ladder 'handleFetchFailure' gives a transient HTTP failure. 'markMeshFailed'
      -- does both halves (bump + conditional mark) so the budget arithmetic lives in one place.
      mapM_ (\k -> markMeshFailed mc k "engine-decode soft fail") aSoftFail
      -- MESH RE-DRIVE part 2 — SUCCESS-HEAL. Mirror of 'TextureCache.noteUploadSuccess'
      -- ("a success self-heals a prior failure"): a mesh that finally promoted must not
      -- keep carrying the attempt count + backoff stamp of the tries that failed, or its
      -- NEXT eviction/refetch cycle starts with a spent budget and the pump's
      -- 'isRetryableTransient' gate refuses it forever. The mesh lane had no such twin —
      -- 'mcAttempts' only ever grew. Cheap: touches only the uuids promoted this frame.
      unless (null aOk) $ do
        let okKeys = map fst aOk
        atomically $ modifyTVar' (mcAttempts mc)
          (\am -> foldl' (flip Map.delete) am okKeys)
        modifyIORef' (mcRetryReady mc)
          (\rm -> foldl' (flip Map.delete) rm okKeys)
      -- C5 cache-migration: REGISTER each freshly-decoded handle into the engine UUID
      -- map (replaces the old mcEntries write + the separate register pass). The
      -- mcRegisteredUuids gate bounds the SET insert to O(new-promotions/frame).
      -- DUP-GUARD (BEHAVIOR-PRESERVING — restores the pre-C5 STM `slotFree` semantics):
      -- if a DIFFERENT live handle is already mapped for this uuid (a churn racer —
      -- warm-evict-then-refetch / TP-re-arm window where the needed-filter and the
      -- mcRegisteredUuids gate transiently disagree), KEEP the OLD handle and DROP the
      -- NEW one (release newP). This matches pre-C5 exactly (it dropped the new, kept the
      -- old) and is the SAFE choice:
      --   * No handle leak: we NEVER operator[]-overwrite a live old handle without a
      --     release (the C5-original fast-path skipped the lookup when k∈registered0 and
      --     clobbered a live old handle with no release => leaked GPU buffers + struct).
      --   * No struct-UAF: free_mesh_buffers_struct deletes the struct SYNCHRONOUSLY
      --     (mesh_cache.cpp:506; only the GPU buffers are FIF-deferred). Releasing the
      --     NEW struct (no draw captured it) is safe; releasing the OLD one (a prior
      --     frame's cached DrawCommand may still deref it) is the UAF the C5-original
      --     introduced. Keep-old avoids it by construction.
      -- We must ALWAYS do the lookup (no `k∈registered0 => trust it` shortcut): the gate
      -- being set does NOT prove the engine map still holds OUR handle under this churn
      -- window (that disagreement IS the case this guard exists for).
      droppedA <- fmap catMaybes $ mapM (\(k, MeshBuffersH newP) -> do
        existing <- BS.useAsCString (uuidBytes k) (c_mesh_lookup_by_uuid . castPtr)
        if existing /= nullPtr && existing /= newP
          then
            -- A different live handle is already mapped: KEEP it, drop the new (release
            -- newP). Do NOT meshRegisterUuid (that would overwrite the live old handle).
            pure $! Just (MeshBuffersH newP)
          else do
            -- Slot free (existing==nullPtr) or idempotent (existing==newP): register ours.
            meshRegisterUuid k (MeshBuffersH newP)
            pure Nothing) aOk
      unless (null aOk) $
        modifyIORef' mcRegisteredUuids
          (\s -> foldl' (\acc (k, _) -> Set.insert k acc) s aOk)
      -- C5 cache-migration: SEED last_used_frame = curFrame (grace) on the freshly-
      -- registered keys so a just-loaded mesh is NOT evicted on the very next atlas
      -- pressure (the engine create-seed was UINT64_MAX = protected-until-touched; this
      -- is its first touch). HOT-only, and a just-registered mesh IS HOT, so it lands.
      unless (null aOk) $
        -- One strict 16N buffer = concat of the 16-byte uuids (uuidBytes is exactly 16B).
        BS.useAsCStringLen (BS.concat [uuidBytes k | (k, _) <- aOk]) $ \(buf, _) ->
          c_mesh_touch_batch (castPtr buf) (fromIntegral (length aOk)) curFrame
      mapM_ (\(MeshBuffersH p) -> c_mesh_buffers_release p) droppedA
      -- Diagnostic heartbeat (parity with the prior [Stage7] line).
      when (not (null aTerminal) || curFrame `mod` 60 == 0) $ do
        putStrLn $ "[Stage7] engine-decode F" ++ show curFrame ++ ": "
          ++ show (length aOk) ++ " ok / " ++ show (length aTerminal)
          ++ " FAILED (" ++ show nDefer ++ " deferred, " ++ show nStale ++ " staleGen, "
          ++ show nUnparse ++ " unparse drained)"
        hFlush stdout
      SS.snMarkPost   -- SNAPSPLIT leaf 4 close: register + bookkeeping + [Stage7]
      pure ()
  -- C4/C5 cache-migration (draw-path return): the returned snapshot Map (the per-object
  -- draw FAST-PATH consumed by lookupMeshWithSnapshot, + the engineSetMeshReady key
  -- source) is built from the ENGINE g_mesh_by_uuid keys FILTERED to tier==HOT. It MUST
  -- be HOT-ONLY (engineSetMeshReady requires drawable keys; a WARM/IN_TRANSIT key would
  -- publish a not-yet-resident slot). Bulk: ONE rendererMeshSnapshotResolved (one engine
  -- lock) + a per-uuid get_tier filter.
  --
  -- CI-2 GENMEMO (2026-07-30): generation-memoized early-out over the walk below.
  --
  -- WHAT THE WALK COSTS. It is O(resident meshes) x 2 FFI crossings
  -- (c_mesh_lookup_by_uuid + c_mesh_buffers_get_tier) plus a fresh Map.fromList,
  -- unconditionally, every frame. The 2026-07-29 carried-state attribution
  -- measured meshSnapMs 1.224 -> 3.238 ms (2.64x) at a venue whose VISIBLE set was
  -- byte-identical across both arms, tracking the RETAINED-set multiplier exactly
  -- — i.e. the whole rise is the cost of re-deriving an unchanged answer over a
  -- club-inflated inventory. It is also the SECOND walk of that inventory each
  -- frame: engine_refeed_meshes_own walks the same one, and already early-outs on
  -- this generation. This gives the Haskell consumer the same early-out.
  --
  -- WHY IT IS SOUND (by construction, not by workload argument). The value built
  -- below is a pure function of {uuid in g_mesh_by_uuid : tier == HOT} -> handle
  -- ptr. That projection is precisely what c_mesh_inventory_gen covers: membership
  -- of g_mesh_by_uuid, every tier transition into/out of HOT, and the in-place
  -- vb/ib re-mint. Unchanged generation => identical projection => the previous
  -- Map IS the current answer. A handle pointer cannot silently change identity
  -- either: a re-decode erases and re-registers, and both bump.
  --
  -- ORDERING. The generation is read AFTER the staging drain above (the drain
  -- REGISTERS newly decoded handles, which bumps) and BEFORE the walk, then stored
  -- as the gen this walk observed. Any bump landing at or after that read — from a
  -- decode/tier worker thread mid-walk — leaves genNow < live, so the NEXT frame
  -- walks. Conservative in the only direction that matters, and identical to the
  -- discipline in engine_refeed_meshes_own.
  --
  -- The memo is invalidated explicitly on teleport (clearMeshCache) as well; TP
  -- already bumps via the release-all, so that reset is belt-and-braces.
  genNow <- if genMemoEnabled then c_mesh_inventory_gen else pure 0
  lastGen <- readIORef snapMemoGenRef
  SS.snMarkGen   -- SNAPSPLIT leaf 5 close: the memo's own cost
  if genMemoEnabled && genNow == lastGen
    then do
      modifyIORef' snapMemoStatsRef (\(sk, rn) -> let sk' = sk + 1 in sk' `seq` (sk', rn))
      -- SNAPSPLIT: the O(resident) walk did NOT run this frame. snHotN is still
      -- published because the retained-set cardinality is the walk's denominator
      -- in the linearity verdict and must be on EVERY row, not only walk rows.
      -- Map.size is O(1) on an already-retained Map.
      SS.snNoteMemoHit
      m <- readIORef snapMemoMapRef
      SS.snNoteHot (Map.size m)
      pure m
    else do
      resolvedKeys <- rendererMeshSnapshotResolved
      -- SNAPSPLIT leaf 6 close + the walk's cardinality. `length` forces
      -- nothing: goSnap builds the list with mapM in IO, which materialises the
      -- full cons spine before returning, and length is a pure pointer walk.
      SS.snMarkResolve
      SS.snNoteKeys (length resolvedKeys)
      hotPairs <- mapM (\u16 -> do
                    p <- BS.useAsCString u16 (c_mesh_lookup_by_uuid . castPtr)
                    if p == nullPtr
                      then pure Nothing
                      else do
                        t <- c_mesh_buffers_get_tier p
                        pure $! if t == meshTierHotVal
                                  then (\k -> (k, MeshBuffersH p)) <$> uuidFromBytes u16
                                  else Nothing) resolvedKeys
      let !hotMap = Map.fromList [ kp | Just kp <- hotPairs ]
      -- SNAPSPLIT leaf 7 close (the per-key FFI walk + fromList) + snHotN.
      -- Map.size is O(1) and hotMap is already bang-forced above.
      SS.snMarkWalk
      SS.snNoteHot (Map.size hotMap)
      when genMemoEnabled $ do
        writeIORef snapMemoMapRef $! hotMap
        writeIORef snapMemoGenRef $! genNow
      modifyIORef' snapMemoStatsRef (\(sk, rn) -> let rn' = rn + 1 in rn' `seq` (sk, rn'))
      pure hotMap

-- | Clear all mesh cache entries. Releases every CEReady handle on the C side,
-- which enqueues GPU buffers for FIF-deferred destroy (mirror of Session-17
-- Option E material queue — see mesh_cache.cpp:queue_buffer_for_destroy).
-- Resets download/fail counters. Called on teleport.
--
-- Session-22 change: returns @IO ()@ (was @IO [BufferHandle]@ whose result was
-- already being dropped on the floor by every caller, which caused a small
-- pre-existing GPU-buffer leak on TP). The C-side release + FIF-deferred drain
-- closes that leak as a natural byproduct.
clearMeshCache :: MeshCache -> IO ()
clearMeshCache mc = do
  -- [MeshFail] capacity-retry: old region's backoff stamps are meaningless after TP
  writeIORef meshCapacityRetryRef Map.empty
  -- CI-2 GENMEMO: drop the snapshot memo across TP. The c_mesh_release_all below
  -- bumps the inventory generation for every HOT handle it releases, so the memo
  -- would invalidate itself anyway; this makes the TP boundary explicit rather
  -- than dependent on that, and releases the retained Map instead of holding the
  -- old region's handles alive until the first post-TP walk overwrites it.
  writeIORef snapMemoGenRef maxBound
  writeIORef snapMemoMapRef Map.empty
  -- Bump generation: in-flight downloads from old sim will discard their results
  atomicModifyIORef' (mcGeneration mc) (\g -> (g + 1, ()))
  -- C3 cache-migration: drop all QUEUED old-region staged bytes (the worker->render
  -- staging queue). The generation bump above also invalidates (a) in-flight worker
  -- pushes — they gen-guard and abort before pushing — and (b) any drained-but-not-
  -- yet-committed items: the render drain's gen-guard (gen /= curGen) frees those
  -- stale-gen buffers on the next snapshot. So no old-region bytes leak across TP.
  -- Render-thread only (clearMeshCache runs on TP), so it cannot interleave within a
  -- snapshotMeshCache drain on the same thread.
  c_mesh_staging_clear
  -- C4 cache-migration: clear the engine-owned mesh CLAIM set + terminal-DROP set on
  -- TP. A stale old-region claim must not block the new region's fetch (the slab-clamp
  -- TP-regression class); the new region re-attempts any uuid the old region gave up on.
  -- (mesh_clear_claims clears BOTH sets, but call both for clarity + future-proofing.)
  rendererMeshClearClaims
  rendererMeshClearDropped
  c_engine_shadow_demand_clear
  atomically $ do
    -- MESH PUMP: drop old-region queued UUIDs so workers don't fetch stale-region
    -- meshes post-TP. They block on the empty queue until the next
    -- 'requestMeshesPump' publishes the new region's needed list. Defense-in-depth
    -- only — the generation guard in 'fetchAndDispatch' already discards any in-flight
    -- stale-gen result. Does NOT touch mcDownloads (R2-25 below).
    writeTVar (mcNeededQueue mc) []
    writeTVar (mcShadowNeededQueue mc) []
    -- R2-25: do NOT reset mcDownloads here. In-flight workers spawned before the
    -- TP still run downloadBody and decrement (subtract 1) afterwards; zeroing
    -- the counter under them drove it negative (~-8), so the next region computed
    -- max 0 (8 - (-8)) = 16 and ran ~2x the intended concurrent downloads. The
    -- +1 (spawn) / -1 (worker) pairing is self-balancing — let the workers drain.
    writeTVar (mcAttempts mc) Map.empty
  writeIORef (mcDecoded mc) 0
  writeIORef (mcFailed mc) 0
  writeIORef (mcDiskHits mc) 0
  -- Reset alongside hits so the pair stays a coherent per-region ratio. Resetting one
  -- and not the other would produce a rate that mixes this region's hits with every
  -- region's misses -- a number that looks like a hit rate and is not one.
  writeIORef (mcDiskMiss mc) 0
  writeIORef (mcFetchDecision mc) Map.empty
  -- M69: no old-region eviction invalidation may survive the bulk handle release below.
  -- PIN_RENDER, paired with the demote/re-drive ledger ownership on the same thread.
  writeIORef (mcReadyInvalid mc) Set.empty
  -- The retry ledger is also region-scoped. In particular, an invalidated WARM mesh
  -- can carry a backoff stamp; keeping that stamp after c_mesh_release_all would retain
  -- an absent old-region UUID forever because it is no longer in the resolved snapshot.
  writeIORef meshRedriveLedgerRef Map.empty
  -- C5 cache-migration: the oracle vertex/scale TP-clear writes are deleted (the
  -- caches themselves are gone).
  -- Per-LOD atlas residency: drop all resident-LOD tracking + the can't-coarsen
  -- lock set on TP (the new region's meshes get fresh single-slot HIGH residency
  -- via promoteDecodedToGPU → snapshotMeshCache). Render-thread only (clearMeshCache
  -- runs on TP from the render thread).
  ES.clear -- remains in dead clearMeshCache; never wired to teleport
  -- rung-1 (sceneMs attack): wipe the reconcile band-memo + restart the snapshot-prune
  -- cadence counter on TP. Stale cross-region band entries are a known leak class; a 0
  -- counter makes the fresh region prune on its first reconcile pass (passN `mod` 8 == 0).
  -- Async LOD-swap decode pipeline (step 12): drop all QUEUED-not-drained staged LOD
  -- swaps (deletes every queued CpuMesh — GAP4), empty the render→worker job queue, and
  -- reset the in-flight set so the new region dispatches fresh. The mcGeneration bump
  -- above already cancels in-flight worker pushes (the worker's per-job gen-guard
  -- abandons old-region jobs; and any push that does land is dropped by the apply
  -- gen/epoch gate on the new-region handle). Render-thread only (TP runs here).
  c_lod_staging_clear
  atomically $ writeTVar (mcLodNeededQueue mc) []
  -- HEAP-LEAK FIX: drop the decoded-LOD swap cache on TP (new region = fresh meshes).
  lodCacheClear
  -- C2 cache-migration: re-arm the Haskell-side already-registered gate for the
  -- new region. The engine g_mesh_by_uuid map self-cleans via the per-entry release
  -- below (release erases the map entry); this only resets our O(new-promotions)
  -- register-dedup set so the new region's survivors re-register.
  writeIORef mcRegisteredUuids Set.empty
  -- C5 cache-migration: release ALL live registered handles via the engine bulk
  -- release (replaces the old `mapM_ releaseEntry (Map.elems entries)` over mcEntries,
  -- which is retired). mesh_release_all walks g_mesh_by_uuid releasing each handle;
  -- refcount→0 enqueues GPU buffers via FIF-deferred drain (render-thread safe;
  -- processed at frame boundary by mesh_cache_drain_pending_destroys_impl) and
  -- self-cleans the engine map. Render thread only (clearMeshCache runs on TP).
  c_mesh_release_all

-- | Phase B LRU: record that a mesh was looked up this frame. Pushes the UUID
-- into 'mcTouchedRef' (cheap IORef set-insert; no FFI per call). 'flushTouches'
-- drains the set at end-of-frame and batches the engine 'last_used_frame' updates
-- into ONE c_mesh_touch_batch FFI call. UNCHANGED in C5 (touch-stream parity).
{-# INLINE touchMesh #-}
touchMesh :: MeshCache -> LLUUID -> IO ()
touchMesh mc uuid = modifyIORef' (mcTouchedRef mc) (Set.insert uuid)

-- | Phase B LRU, batch form (rung B1 / K-A, 2026-08-12). Touch a whole set at once.
--
-- Deliberately sited HERE, immediately under 'touchMesh', so the two forms are read
-- together and cannot drift apart: this is the same operation over a set instead of an
-- element, and nothing else.
--
-- VALUE-IDENTICAL to @forM_ (Set.toList s) (touchMesh mc)@. 'Set.insert' REPLACES on
-- collision and 'Set.union' is LEFT-biased, so the new set must go on the LEFT to
-- reproduce the fold's bias. That the bias is unobservable at all rests on
-- @Ord LLUUID@ (@LLCommon\/UUID.hs:71-77@): 'LLUUID' is a newtype over ONE
-- 'ByteString' with 'Ord' comparing the whole payload and 'Eq' derived over the same,
-- so two 'LLUUID's that compare @EQ@ are byte-identical and replace-vs-keep cannot be
-- told apart by value. Retention matches too — left-bias keeps the element the fold
-- would have stored.
--
-- The point of the rung: the caller was paying |s| individual tree inserts over 16-byte
-- boxed keys for a set it had already built.
{-# INLINE touchMeshSet #-}
touchMeshSet :: MeshCache -> Set.Set LLUUID -> IO ()
touchMeshSet mc s = modifyIORef' (mcTouchedRef mc) (Set.union s)

-- | B1 / K-A oracle support (2026-08-12): READ the pending touch set without draining it.
--
-- Exists so the @[KEPTSET-ORACLE]@ can compare what the union form actually wrote against
-- what the legacy insert-fold would have written, over the SAME live set. Read-only and
-- non-draining by construction — 'flushTouches' remains the only drain, so an oracle can
-- never eat a touch. Render thread only, like every other 'mcTouchedRef' user.
--
-- Exported rather than exposing 'mcTouchedRef' itself: the ref is the drain's, and handing
-- out a mutable handle to it invites a second writer.
{-# INLINE peekTouchedSet #-}
peekTouchedSet :: MeshCache -> IO (Set.Set LLUUID)
peekTouchedSet mc = readIORef (mcTouchedRef mc)

-- | Phase B LRU: flush queued touches into the engine 'last_used_frame' (the C5
-- replacement for the per-CEReady 'lastUsedFrame' Word64). Called once per render
-- frame from the mesh-eviction policy after the draw-submit pass. One FFI call over
-- the drained touch set (marshaled into a single 16N buffer). C4-regression fix
-- (2026-06-18): the engine mesh_touch_batch now refreshes last_used_frame for ALL
-- tiers (was HOT-only, the old touchEntry CEReady-only clause) — under C4's HOT-only
-- DRAW a demoted-but-still-visible mesh is INVISIBLE, so its age must track
-- visibility or it stays the permanent WARM cold-drop victim. The touch lands EXACTLY
-- at this site over the SAME drained set as before — the engine field's update cadence
-- matches the old IORef cadence (draw-touches commit at frame+2, preserved structurally).
flushTouches :: MeshCache -> Word64 -> IO ()
flushTouches mc frameNum = do
  touched <- atomicModifyIORef' (mcTouchedRef mc) (\s -> (Set.empty, s))
  unless (Set.null touched) $ do
    let ks = Set.toList touched
    -- One strict 16N buffer = concat of the 16-byte uuids (uuidBytes is exactly 16B).
    BS.useAsCStringLen (BS.concat (map uuidBytes ks)) $ \(buf, _) ->
      c_mesh_touch_batch (castPtr buf) (fromIntegral (length ks)) frameNum
  -- STAMP (lane B rung 2), PIN_SEQ(protect): the engine-stamped writers (fbTouch, kept-touch) pend their
  -- touches in frame_core_stamp instead of 'mcTouchedRef'; they drain HERE with the same frameNum.
  -- mesh_touch_batch is idempotent and commutative over keys, so two halves at one site == the old union.
  -- Under OPENGIRL_STAMP_ORACLE=1 the union is compared against the legacy batch first.
  ST.flushEngineTouch (fromIntegral frameNum) touched frameNum
  -- ═══ FP-RELOCATE rung 1 (2026-09-08), PIN_SEQ(protect) — THE RESIDENCY HALF ═══
  -- The eviction pass used to union its in-frustum residency set into 'mcTouchedRef' and
  -- let it drain HERE, one pass later, with THIS frameNum. The engine now owns that set,
  -- so the eviction pass ARMS the stamp instead ('armFpTouch') and the engine performs it
  -- at this exact site, with this exact frameNum. Identity: 'mesh_touch_batch' writes
  -- last_used_frame = frameNum, which is idempotent (same value) and commutative (distinct
  -- keys) for a fixed frame, so stamping A ∪ B is identical to stamping A then B here.
  -- Both halves also go through the SAME entry point, so the HOT-only / WARM-skip rule and
  -- the UINT64_MAX never-touched sentinel are unchanged (plan §3.4).
  when FS.fpRelocateOn $ do
    armed <- atomicModifyIORef' fpTouchPendingRef (\p -> (False, p))
    when armed $ do
      n <- FS.fpEngineTouch frameNum
      modifyIORef' fpTouchStampedRef (+ n)

-- | FP-RELOCATE: arm the engine-side residency stamp for the NEXT 'flushTouches'.
-- Called by the eviction pass exactly where @touchMeshSet meshCache frustumProtect@ used
-- to be, under the identical @touchDue@ predicate — so the stamp keeps its one-pass
-- deferral, its cadence and its frame number. Render-thread only.
{-# NOINLINE fpTouchPendingRef #-}
fpTouchPendingRef :: IORef Bool
fpTouchPendingRef = unsafePerformIO (newIORef False)

-- | D8 anti-vacuity census: how many uuids the engine has actually stamped.
{-# NOINLINE fpTouchStampedRef #-}
fpTouchStampedRef :: IORef Int
fpTouchStampedRef = unsafePerformIO (newIORef 0)

{-# INLINE armFpTouch #-}
armFpTouch :: IO ()
armFpTouch = writeIORef fpTouchPendingRef True

-- | Read-and-reset the D8 stamp census (the @touchD@ companion on the @[EVSTAGE]@ line).
{-# INLINE takeFpTouchStamped #-}
takeFpTouchStamped :: IO Int
takeFpTouchStamped = atomicModifyIORef' fpTouchStampedRef (\n -> (0, n))

-- | FP-RELOCATE rung 1 — the §2.8-C3 MASK ORACLE accumulators (@maskD@ / @maskN@).
-- Under @OPENGIRL_FP_RELOCATE_ORACLE=1@ the request-side load gate recomputes
-- @inFrustumOK@ from the materialised engine set for EVERY uuid in the pump's candidate
-- list and diffs it against the batched mask, bit for bit, EPS=0 — plus the
-- @fpSize == 0 ⟺ Set.null@ equivalence the cold-start fallback rests on. Default-OFF.
-- This is the oracle for the failure mode §6.7 calls out as SILENT: a broken mask stops
-- meshes LOADING while every perf column and every eviction drift counter stays green.
{-# NOINLINE fpMaskDriftRef #-}
fpMaskDriftRef :: IORef Int
fpMaskDriftRef = unsafePerformIO (newIORef 0)

{-# NOINLINE fpMaskCmpRef #-}
fpMaskCmpRef :: IORef Int
fpMaskCmpRef = unsafePerformIO (newIORef 0)

-- | Read-and-reset @(maskD, maskN)@ for the @[EVSTAGE]@ window line.
{-# INLINE takeFpMaskDrift #-}
takeFpMaskDrift :: IO (Int, Int)
takeFpMaskDrift = do
  d <- atomicModifyIORef' fpMaskDriftRef (\n -> (0, n))
  c <- atomicModifyIORef' fpMaskCmpRef   (\n -> (0, n))
  pure (d, c)

-- | The mask oracle body. @sub@ is what the batched mask produced over @us@; @fpN@ is the
-- global size the same crossing returned. NEGCTL (@OPENGIRL_FP_RELOCATE_NEGCTL=1@) flips
-- one bit of the REFERENCE arm, so @maskD@ MUST go non-zero — a @maskD=0@ that has never
-- seen the negctl fire is a vacuous zero.
fpMaskOracle :: [LLUUID] -> Int -> Set.Set LLUUID -> IO ()
fpMaskOracle us fpN sub =
  when (FS.fpRelocateOn && FS.fpRelocOracleOn && not (null us)) $ do
    full <- FS.fpEngineMembers
    let refRaw = [ u | u <- us, Set.member u full ]
        ref0   = Set.fromList refRaw
        -- NEGCTL: drop one admitted uuid from the REFERENCE (never from the live gate).
        ref    = if FS.fpRelocNegCtlOn && not (Set.null ref0)
                   then Set.deleteMax ref0 else ref0
        !d     = Set.size (Set.difference ref sub) + Set.size (Set.difference sub ref)
        -- the cold-start fallback's own equivalence: fpSize == 0 <=> Set.null fp
        !nullD = if (fpN == 0) == Set.null full then 0 else 1
    modifyIORef' fpMaskDriftRef (+ (d + nullD))
    modifyIORef' fpMaskCmpRef   (+ length us)

-- | Phase B LRU: evict up to @n@ CEReady entries with the smallest
-- 'lastUsedFrame', subject to a minimum-age gate of @minAgeFrames@ —
-- entries touched within @minAgeFrames@ of the current render frame are
-- protected from eviction even when atlas pressure is high. The gate
-- prevents the "evict-still-visible-mesh" failure mode where many meshes
-- share a near-identical recent timestamp and the bottom-N pick still
-- snags currently-drawn objects.
--
-- The @protect@ argument is an explicit per-frame visibility set —
-- mesh UUIDs that the render path populated this/previous frame.
-- Entries whose key is in @protect@ are excluded from candidates
-- regardless of age, providing a hard guarantee that currently-visible
-- meshes are never evicted (defense-in-depth alongside @minAgeFrames@,
-- which is necessary-but-not-sufficient when many entries cluster at
-- the same touch timestamp).
--
-- Removes the picked victims from 'mcEntries' inside one STM transaction
-- and returns one 'IO ()' release action per victim — caller enqueues
-- these into a FIF-deferred queue (compounding with the engine's own
-- enqueue-then-FIF-defer chain in 'mesh_buffers_release_impl') so any
-- snapshot still holding the handle has at least 2 frames of GPU-work-done
-- before the underlying 'MeshBuffersC_S' struct is freed.
--
-- Returns @[]@ when @n <= 0@, no CEReady entries exist, or no entries
-- pass the min-age gate / protect-set filter. Caller is responsible for
-- sequencing the actions inside a deferred drain.
-- Session-40 Phase 1 atlas saturation diagnostic: returns release actions
-- alongside per-evicted (uuid, lastSeenFrame) for offline correlation with
-- atlas-FULL events + re-upload-after-eviction churn detection.
--
-- Session-42 TAM Warm-tier S3 (commit 03570e3 + this commit): when the engine
-- reports a non-DISCRETE_SEPARATE-with-host-atlas-full path (i.e. UMA, OR
-- discrete with available host-atlas slots), picked CEReady entries demote
-- to CEWarm instead of being released. The 'MeshBuffersH' stays valid
-- (engine refcount unchanged); the engine-side @tier_state@ field tracks the
-- physical residency change. Returned IO action list runs
-- @c_mesh_buffers_demote_to_warm@ for the warm-bound picks (UMA path = atomic
-- CAS Hot→Warm; discrete path = enqueued for next-frame drain). For S3 the
-- warm-bound branch is the default; cold-bound (release-as-today) fallback
-- lands in S4 once host-atlas-full back-pressure is wired through (per
-- design memo §6b "Cold-eligible (or Warm tier full): release as today").
--
-- Caller (OpenGirl V2.0 fire site) treats the returned action list the same
-- as before: enqueue into FIF-deferred queue. For demote actions the
-- deferral isn't strictly required (the engine has its own per-frame budgeted
-- drain at the boundary), but the existing FIF cadence is harmless and
-- keeps the change minimal.
-- C5 cache-migration: the LRU candidate pick now reads the ENGINE last_used_frame
-- field via c_mesh_query_oldest_hot — NOT the retired mcEntries CEReady map. The
-- POLICY (Tier1/Tier2 n, minAge, the protect set) is UNCHANGED; only the age SOURCE
-- moved to the engine. The query enforces, in C++, the exact same exclusions the old
-- STM list comprehension did (HOT-only, age >= minAge, not-in-protect) PLUS the
-- never-touched sentinel + uuid_registered guard. Returns oldest-first; the demote
-- preserves handle identity (no release — CEReady→CEWarm equivalent), so no
-- mcRegisteredUuids prune is needed (only the full-release evictWarmOldest prunes).
--
-- ═══ PROTECT-UNION rung 4 (2026-09-08) ═══════════════════════════════════════════════
-- 'evictOldest' keeps the v1 shape (the caller hands over the WHOLE protect set) and is
-- the opt-out arm. 'evictOldestV2' hands over only the Haskell REMAINDER of the protect
-- algebra and lets the engine union in the components it already owns — @fp@ (rung 1) and
-- @dp@ (rung 2) — before it reaches the UNCHANGED ranking code.
--
-- That deletes, on every FIRING frame: the rung-1 @fp@ materialiser (~6.2k fresh 16-byte
-- 'BS.ByteString's + a @Set.fromDistinctAscList@), the @dp@ materialiser, the 5-way
-- @Set.unions@ over ~6.2k elements, and the @Set.toList -> map uuidBytes -> BS.concat@
-- 99 KB re-flattening below — replacing them with a marshal of the remainder only
-- (visSet-dominated, ~2.4k; rung 5 relocates that too).
--
-- ⛔ NOT ONE LINE OF THE RANKING CHANGES. v2 reaches @mesh_query_oldest_hot_impl@ through
-- the same byte-buffer interface v1 uses, so the exclusions (non-HOT, uuid_registered==0,
-- the @UINT64_MAX@ never-touched sentinel, the min-age gate, the ping-pong grace) and the
-- "last_used_frame ASC, __UUID ASC__" tiebreak — a standing PIN_SEQ obligation
-- (@mesh_cache.h@) — are untouched. Byte-identity is by construction, conditional only on
-- rungs 1 and 2 owning the same sets Haskell used to union (D1 @fpD@ = 0, D2 @dpD@ = 0).
--
-- PIN_RENDER, unchanged: same thread, same site, same order in the PIN_SEQ(protect) chain.
{-# INLINE evictOldest #-}
evictOldest :: MeshCache -> Int -> Word64 -> Set.Set LLUUID -> IO ([IO ()], [(LLUUID, Word64)])
evictOldest mc n minAgeFrames protect = evictOldestWith mc n minAgeFrames protect Nothing

-- | Rung 4: @protect@ here is the REMAINDER only; @flags@ says which components the engine
-- unions in (bit0 = fp, bit1 = dp). ⛔ A cleared bit MUST be paired with the matching
-- Haskell set inside @protect@ by the caller — unioning an unmaintained engine store would
-- produce an UNDER-INCLUSIVE protect set, which is the evict-a-visible-mesh class.
{-# INLINE evictOldestV2 #-}
evictOldestV2 :: MeshCache -> Int -> Word64 -> Set.Set LLUUID -> Word32
              -> IO ([IO ()], [(LLUUID, Word64)])
evictOldestV2 mc n minAgeFrames extra flags =
  evictOldestWith mc n minAgeFrames extra (Just flags)

evictOldestWith :: MeshCache -> Int -> Word64 -> Set.Set LLUUID -> Maybe Word32
                -> IO ([IO ()], [(LLUUID, Word64)])
evictOldestWith mc n minAgeFrames protect mFlags
  | n <= 0    = pure ([], [])
  | otherwise = do
      curFrame <- readTVarIO (mcRenderFrame mc)
      let protectList = Set.toList protect
          protectN    = length protectList
      -- Marshal the protect set (16N) + alloc the out-buffers (n*16 uuids + n frames).
      BS.useAsCStringLen (if protectN == 0 then BS.empty
                                           else BS.concat (map uuidBytes protectList))
        $ \(protectBuf, _) ->
          allocaBytes (n * 16) $ \outUuids ->
            allocaArray n $ \outFrames -> do
              let !pBuf = if protectN == 0 then nullPtr else castPtr protectBuf
              cnt <- fromIntegral <$> case mFlags of
                Nothing ->
                  c_mesh_query_oldest_hot
                       (fromIntegral n) minAgeFrames curFrame
                       pBuf (fromIntegral protectN)
                       (castPtr outUuids) outFrames
                Just flags ->
                  c_mesh_query_oldest_hot_v2
                       (fromIntegral n) minAgeFrames curFrame
                       pBuf (fromIntegral protectN) flags
                       (castPtr outUuids) outFrames
              picked <- mapM (\i -> do
                          k16 <- BS.packCStringLen (outUuids `plusPtr` (i * 16), 16)
                          f   <- peekElemOff outFrames i
                          p   <- BS.useAsCString k16 (c_mesh_lookup_by_uuid . castPtr)
                          pure (uuidFromBytes k16, p, f)) [0 .. cnt - 1]
              -- A returned uuid must still resolve to a live HOT handle (it did at query
              -- time, same render thread, no interleave) — skip any that don't (defensive).
              let valid = [ (k, p, f) | (Just k, p, f) <- picked, p /= nullPtr ]
              pure ( [ do
                         rc <- c_mesh_buffers_demote_to_warm p
                         -- M69 wedge fix: invalidate readiness only after the atlas
                         -- evictor has accepted HOT->WARM/IN_TRANSIT. The WARM handle
                         -- retains the local bytes; MESHREDRIVE will request a bounded
                         -- WARM->HOT re-upload instead of re-downloading the asset.
                         -- PIN_RENDER: this deferred action is drained on hs-render;
                         -- the IORef write introduces no lock or sole-forcer domain.
                         when (rc == 0) $
                           modifyIORef' (mcReadyInvalid mc) (Set.insert k)
                     | (k, p, _) <- valid ]
                   , [ (k, f) | (k, _, f) <- valid ] )

-- | E-1 eviction port (lane-ALPHA 2026-10-27): the release tail of 'evictOldestWith' (copied verbatim
-- from its @picked@ binding down), over @cnt@ picks the engine ALREADY made (engine_evict_tier_run /
-- engine_evict_tier_pick_grace out arrays: uuids 16N + frames). Same lookup, same defensive skip,
-- same deferred demote + mcReadyInvalid insert, same order. PIN_RENDER.
evictPicksFromBuf :: MeshCache -> Ptr Word8 -> Ptr Word64 -> Int -> IO ([IO ()], [(LLUUID, Word64)])
evictPicksFromBuf mc outUuids outFrames cnt
  | cnt <= 0  = pure ([], [])
  | otherwise = do
              picked <- mapM (\i -> do
                          k16 <- BS.packCStringLen (outUuids `plusPtr` (i * 16), 16)
                          f   <- peekElemOff outFrames i
                          p   <- BS.useAsCString k16 (c_mesh_lookup_by_uuid . castPtr)
                          pure (uuidFromBytes k16, p, f)) [0 .. cnt - 1]
              -- A returned uuid must still resolve to a live HOT handle (it did at query
              -- time, same render thread, no interleave) — skip any that don't (defensive).
              let valid = [ (k, p, f) | (Just k, p, f) <- picked, p /= nullPtr ]
              pure ( [ do
                         rc <- c_mesh_buffers_demote_to_warm p
                         -- M69 wedge fix: invalidate readiness only after the atlas
                         -- evictor has accepted HOT->WARM/IN_TRANSIT. The WARM handle
                         -- retains the local bytes; MESHREDRIVE will request a bounded
                         -- WARM->HOT re-upload instead of re-downloading the asset.
                         -- PIN_RENDER: this deferred action is drained on hs-render;
                         -- the IORef write introduces no lock or sole-forcer domain.
                         when (rc == 0) $
                           modifyIORef' (mcReadyInvalid mc) (Set.insert k)
                     | (k, p, _) <- valid ]
                   , [ (k, f) | (k, _, f) <- valid ] )

-- | E-1: the render clock 'evictOldestWith' passes the pick (@mcRenderFrame@).
mcRenderFrameNow :: MeshCache -> IO Word64
mcRenderFrameNow mc = readTVarIO (mcRenderFrame mc)

-- | Cold-tier eviction — design memo §4 "Trigger B", BUILT 2026-06-12 after
-- the 2GB host-atlas wall wedged the 84-hop soak: Warm meshes accumulated
-- cross-region with no host-side eviction. Fully DROP the oldest CEWarm
-- entries: delete the book entry + release the engine handle (host suballocs
-- free through the same FIF-deferred destroy path as device buffers). A
-- future request re-fetches from the DISK cache (cheap). The age key is the
-- demote frame (oldest-demoted = coldest); the kept-touch pass promotes
-- visible Warm members back to Hot, so on-screen meshes self-protect.
-- C5 cache-migration: the WARM cold-drop candidate pick reads the ENGINE
-- last_used_frame field via c_mesh_query_oldest_warm (no protect set — caller passes
-- Set.empty). POLICY (n=64, minAge=1800 from runHostAtlasEvictCheck) UNCHANGED. The
-- full handle release + the mcRegisteredUuids prune (the warm-evict-then-refetch
-- missed-register guard) are preserved.
{-# INLINE evictWarmOldest #-}
evictWarmOldest :: MeshCache -> Int -> Word64 -> Set.Set LLUUID -> IO Int
evictWarmOldest mc n minAgeFrames _protect
  | n <= 0 = pure 0
  | otherwise = do
      curFrame <- readTVarIO (mcRenderFrame mc)
      picked <- allocaBytes (n * 16) $ \outUuids -> do
        cnt <- fromIntegral <$> c_mesh_query_oldest_warm
                 (fromIntegral n) minAgeFrames curFrame (castPtr outUuids)
        mapM (\i -> do
                k16 <- BS.packCStringLen (outUuids `plusPtr` (i * 16), 16)
                p   <- BS.useAsCString k16 (c_mesh_lookup_by_uuid . castPtr)
                pure (uuidFromBytes k16, p)) [0 .. cnt - 1]
      let valid = [ (k, p) | (Just k, p) <- picked, p /= nullPtr ]
      mapM_ (\(_, p) -> c_mesh_buffers_release p) valid
      noteMeshBudget bdHostEvict (map fst valid)   -- [M6k-W2] witness: a cold-drop for the host-atlas budget
      -- C2 cache-migration (design-review MAJOR fix): the release above self-cleans
      -- g_mesh_by_uuid in the ENGINE (release erases the entry), but the Haskell-side
      -- register-dedup gate (mcRegisteredUuids) must ALSO drop these UUIDs or a later
      -- re-fetch → re-decode → NEW handle would be SKIPPED by the snapshotMeshCache
      -- register gate (registers only keys NOT already in the set), leaving
      -- g_mesh_by_uuid permanently missing a live handle until the next TP. This is the
      -- warm-evict-then-refetch missed-register case (host-atlas pressure / crowd
      -- regions fire this WITHOUT a TP). evictOldest (HOT→WARM demote) and lookupMesh
      -- (WARM→HOT promote) PRESERVE handle identity (no release), so only this
      -- full-release path needs the prune.
      unless (null valid) $
        modifyIORef' mcRegisteredUuids
          (\s -> foldl' (\acc (k, _) -> Set.delete k acc) s valid)
      -- A full WARM release removes the engine ready entry itself, so the M69
      -- demote-time invalidation is no longer needed; an eventual request is now an
      -- ordinary disk/local-cache admission. PIN_RENDER, like the release above.
      unless (null valid) $
        modifyIORef' (mcReadyInvalid mc)
          (\s -> foldl' (\acc (k, _) -> Set.delete k acc) s valid)
      pure (length valid)

-- | HOST-tier eviction "Trigger B" (2026-06-12, the 2GB host wall that wedged
-- the 84-hop soak at hop 80): every 120th frame, if the host atlas is past
-- 75%, drop the oldest CEWarm entries (book delete + handle release; a future
-- need re-fetches from the disk cache). Budgeted 64/check; minAge 1800 frames
-- so recently-demoted meshes (and anything mid-promotion) survive. Call from
-- the render thread only — releases route to the engine deferred-destroy.
--
-- NOINLINE (deliberate exception to the extracted-module INLINE convention,
-- which protects pre-existing hot-path code): this is new cold-path code, and
-- inlining it back into the OpenGirl draw-loop do-block grows that block's
-- pathological -O2 simplifier peak (~56GB commit, exceeds BoxName's limit).
{-# NOINLINE runHostAtlasEvictCheck #-}
runHostAtlasEvictCheck :: MeshCache -> Int -> IO ()
runHostAtlasEvictCheck mc frameCount =
  when (frameCount `mod` 120 == 0 && frameCount > 0) $ do
    (hUsed, hCap) <- rendererGetHostAtlasUsage
    -- [TPFIX B] (lane B 2026-09-30, owner bug P/_LANEB_WED_TP_TEXLOSS_2026-09-30.md) a second trigger: any host
    -- allocation REFUSED for room since the last check. FULL is per atlas (vertex 2 GB, index 0.5 GB) and counts
    -- fragmentation, so the summed net-bytes test below never saw it: on the owner's Wed run the host atlas sat at
    -- 2047/2048 MB rejecting from TP3 to exit while the sum read under 75 %. Refusals => drop more, younger WARM
    -- (256, minAge 600) so the next demote / spill finds room. Opt-out OPENGIRL_HOSTEVICT_ONFULL=0.
    fullNow  <- if hostEvictOnFullOn then rendererGetHostAtlasFullCount else pure 0
    fullPrev <- readIORef hostFullSeenRef
    writeIORef hostFullSeenRef fullNow
    let refused = fullNow > fullPrev
    -- widen before multiply: caps sum to 2.5GB, so the Word32 products wrap
    -- above 1GB used and the trigger would never fire past the wall
    if refused
      then do
        nDropped <- evictWarmOldest mc 256 600 Set.empty
        putStrLn $ "[HostEvict] reason=full refused=" ++ show (fullNow - fullPrev)
          ++ " dropped=" ++ show nDropped
          ++ " warm meshes (host " ++ show (hUsed `div` 1048576)
          ++ "/" ++ show (hCap `div` 1048576) ++ "MB)"
        hFlush stdout
      else when (hCap > 0 && toInteger hUsed * 4 > toInteger hCap * 3) $ do
        nDropped <- evictWarmOldest mc 64 1800 Set.empty
        when (nDropped > 0) $ do
          putStrLn $ "[HostEvict] dropped=" ++ show nDropped
            ++ " warm meshes (host " ++ show (hUsed `div` 1048576)
            ++ "/" ++ show (hCap `div` 1048576) ++ "MB)"
          hFlush stdout

{-# NOINLINE hostEvictOnFullOn #-}
hostEvictOnFullOn :: Bool
hostEvictOnFullOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_HOSTEVICT_ONFULL"

-- | [TPFIX B] the host-atlas refusal count at the previous check (render thread only).
{-# NOINLINE hostFullSeenRef #-}
hostFullSeenRef :: IORef Word64
hostFullSeenRef = unsafePerformIO (newIORef 0)

-- | Phase B LRU: 'OpenGirl' calls this once per render frame to keep
-- 'mcRenderFrame' in sync with the render-loop counter. Cheap STM write
-- (single TVar, no read-modify-write).
{-# INLINE setRenderFrame #-}
setRenderFrame :: MeshCache -> Word64 -> IO ()
setRenderFrame mc f = atomically $ writeTVar (mcRenderFrame mc) f

-- | Publish the request producer's frame and authoritative pcode-47 root count.
-- The two strict scalar writes are observational only; workers snapshot them
-- when an actual mesh fetch lifecycle event occurs.
{-# INLINE setMeshFetchContext #-}
setMeshFetchContext :: MeshCache -> Word64 -> Int -> IO ()
setMeshFetchContext mc frame population = do
  writeIORef (mcFetchFrame mc) frame
  writeIORef (mcAvatarPopulation mc) population

-- | Phase B LRU: count of HOT (drawable) registered mesh handles. Used as the
-- preemptive eviction trigger (cache-entry-count threshold). C5 cache-migration:
-- reads the ENGINE count (c_mesh_count_by_tier, uuid_registered-filtered) — the
-- C2-oracle-proven equivalent of the old mcEntries CEReady count, so the >1000
-- Tier1 / >4096 Tier-B triggers fire at the same population as the C4 baseline.
readyCacheSize :: MeshCache -> IO Int
readyCacheSize _mc =
  alloca $ \hotP -> alloca $ \warmP -> do
    c_mesh_count_by_tier hotP warmP
    fromIntegral <$> peek hotP

-- | Session-42 TAM Warm-tier S3: tier-breakdown snapshot for telemetry.
-- Returns @(hot, warm, downloading, decoded, failed)@. C5 cache-migration: hot/warm
-- come from the ENGINE (c_mesh_count_by_tier, uuid_registered-filtered); the
-- downloading/decoded/failed buckets are POST-C4 parity zeros (the worker claim is
-- the C++ g_mesh_claimed set + the terminal fail the C++ g_mesh_dropped set, not a
-- Haskell-side count — a future reader should NOT chase 'dl/dec/fail went to 0' as a
-- regression). Used by the periodic [TAM-WARM-LRU] log line.
tierCounts :: MeshCache -> IO (Int, Int, Int, Int, Int)
tierCounts _mc =
  alloca $ \hotP -> alloca $ \warmP -> do
    c_mesh_count_by_tier hotP warmP
    hot  <- fromIntegral <$> peek hotP
    warm <- fromIntegral <$> peek warmP
    pure (hot, warm, 0, 0, 0)

-- | MESH PUMP (2026-05-31): publish the per-frame distance-sorted needed list
-- to the shared queue that the persistent fetch-worker pool drains continuously.
-- This function NO LONGER dispatches downloads itself — the 8 workers (spawned
-- in 'newMeshCache') keep exactly 'meshFetchWorkers' fetches in flight at all
-- times, refilling the instant any one completes (the old code batch-dispatched
-- @take (8 - active)@ once per frame, then let the pool idle for the rest of the
-- frame). Each call: (1) recomputes @needed@ (not-cached OR retry-ready CEFailed,
-- preserving the caller's nearest-first order), (2) refreshes the GetMesh cap the
-- workers fetch against, (3) republishes the queue (re-prioritizing by the
-- current camera distance + dropping now-in-flight UUIDs), and (4) runs the
-- wall-clock stale-CEDownloading reaper. The @maxConcurrent@ argument is retained
-- for call-site compatibility but is now superseded by the fixed worker pool
-- (= the immovable Linden 8-concurrency ceiling). Returns the queued count.
-- | LIVE mesh-decision profiling gate (OPENGIRL_PUMP_PROFILE=1, default-off). When ON,
-- requestMeshesPump logs [PUMPTIME] sub-op timings (STM read / ceAssetBytes fold / needed
-- filter / atlas FFI) on any frame >80ms. The point: requestMeshesPump runs ONLY in LIVE
-- (replay uses requestMeshesReplayBatch), so a LIVE session with this flag shows the REAL
-- per-frame mesh-decision serial cost — which replay CANNOT measure. See
-- memory/project_replay_confound_mesh_lows_2026-06-15.md.
{-# NOINLINE pumpProfileEnabled #-}
pumpProfileEnabled :: Bool
pumpProfileEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PUMP_PROFILE"
  pure (v == Just "1" || v == Just "true")

-- | Default-ON mesh-pump dead-work skip; =0 restores the legacy A/B path.
{-# NOINLINE meshPumpEarlyoutEnabled #-}
meshPumpEarlyoutEnabled :: Bool
meshPumpEarlyoutEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHPUMP_EARLYOUT"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- [PUMP-STOP] 'meshPumpStopWater' (0.93) now lives in "Viewer.MeshPumpBudget" (pure, QuickChecked) and is
-- re-exported from here unchanged, so the eviction headroom guard reads the same definition as before.

-- | [MUDDY F1] the avatar lane through the pump pause, __DEFAULT-ON__; @OPENGIRL_MESHPUMP_AVATAR_LANE=0@ restores the
-- 0.7.3 publish ('MPB.legacyPublish') byte-identically at every pressure.
{-# NOINLINE meshPumpAvatarLaneOn #-}
meshPumpAvatarLaneOn :: Bool
meshPumpAvatarLaneOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHPUMP_AVATAR_LANE"
  pure $! v /= Just "0"

-- | [MUDDY F1] negative control, __DEFAULT-OFF__ (oracle legs only): the lane splits on the off-frustum admit set (the
-- plan's first marker) instead of the incomplete-avatar set. The admit set is empty at every pressure >= 0.92
-- (AvatarAdmitSelect BandRelease), so this arm must publish no avatar part while the pump is paused.
{-# NOINLINE meshPumpAvatarLaneNegCtlOn #-}
meshPumpAvatarLaneNegCtlOn :: Bool
meshPumpAvatarLaneNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHPUMP_AVATAR_LANE_NEGCTL"
  pure $! v == Just "1"

-- ================================================================
-- MESHPUMP-RELOCATE rung 6 (2026-09-09): the pump's `needed` filter runs in the engine
--
-- On every republish fire this pump copied the engine's resolved / claimed+staged /
-- dropped sets (thousands of uuids) into three Haskell Sets, built a fourth for the
-- in-frustum mask, and then filtered ~6k wanted uuids through Set.member x4 -- on main
-- a third of frames paid 5.7 ms mean (p99 35, max 74) here, and the stage was present
-- in 87% of the >150 ms frames. The engine now answers the same predicates from its own
-- containers (one hash probe each, its own locks, sequential) and returns a mask in the
-- caller's order; Haskell keeps everything else (retry state, budget, publish, telemetry).
-- Byte identity: the predicates are transcribed one-to-one (mesh_cache.cpp); the ORACLE
-- arm below runs the Haskell filter too and compares membership + order with EPS=0.

-- | Ships __DEFAULT-ON__; @OPENGIRL_MESHPUMP_RELOCATE=0@ restores the Haskell filter
-- byte-identically (the A/B baseline). Also falls back while a network capture is
-- recording (the fetch-decision journal needs the Haskell sets) and when the rung-1 fp
-- relocation is off (the engine mask is the only in-frustum source it has).
{-# NOINLINE meshPumpRelocateOn #-}
meshPumpRelocateOn :: Bool
meshPumpRelocateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHPUMP_RELOCATE"
  pure $! v /= Just "0"

-- | Shadow comparator, __DEFAULT-OFF__ (gate legs): both arms run; drift = list mismatch.
{-# NOINLINE meshPumpRelocOracleOn #-}
meshPumpRelocOracleOn :: Bool
meshPumpRelocOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHPUMP_RELOCATE_ORACLE"
  pure $! v == Just "1"

-- | Negative control, __DEFAULT-OFF__: drop the FIRST needed uuid on the engine arm.
{-# NOINLINE meshPumpRelocNegCtlOn #-}
meshPumpRelocNegCtlOn :: Bool
meshPumpRelocNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHPUMP_RELOCATE_NEGCTL"
  pure $! v == Just "1"

{-# NOINLINE meshPumpRelocCallsRef #-}
meshPumpRelocCallsRef :: IORef Int
meshPumpRelocCallsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE meshPumpRelocCmpRef #-}
meshPumpRelocCmpRef :: IORef Int
meshPumpRelocCmpRef = unsafePerformIO (newIORef 0)
{-# NOINLINE meshPumpRelocDriftRef #-}
meshPumpRelocDriftRef :: IORef Int
meshPumpRelocDriftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE meshPumpRelocRefusedRef #-}
meshPumpRelocRefusedRef :: IORef Int
meshPumpRelocRefusedRef = unsafePerformIO (newIORef 0)
-- Finer oracle metrics: compares with ANY difference, and the membership symmetric
-- difference (order-free), so a one-uuid worker race is not billed as the whole list.
{-# NOINLINE meshPumpRelocDiffCmpRef #-}
meshPumpRelocDiffCmpRef :: IORef Int
meshPumpRelocDiffCmpRef = unsafePerformIO (newIORef 0)
{-# NOINLINE meshPumpRelocSymRef #-}
meshPumpRelocSymRef :: IORef Int
meshPumpRelocSymRef = unsafePerformIO (newIORef 0)

-- | One crossing: wanted (nearest-first, null-free), admit set, retryable set, park flag
-- -> (mask in wanted order, |resolved|, |claimed U staged|, global fp size), or Nothing
-- when the engine refused (caller falls back to the Haskell arm, counted).
{-# NOINLINE meshPumpFilter #-}
meshPumpFilter :: [LLUUID] -> [LLUUID] -> [LLUUID] -> Bool -> IO (Maybe ([Word8], Int, Int, Int))
meshPumpFilter wanted admit retry parkOver = do
  let n = length wanted
      flatW = BS.concat (map uuidBytes wanted)
      flatA = BS.concat (map uuidBytes admit)
      flatR = BS.concat (map uuidBytes retry)
  BS.useAsCStringLen flatW $ \(wp, _) ->
    BS.useAsCStringLen flatA $ \(ap, _) ->
      BS.useAsCStringLen flatR $ \(rp, _) ->
        allocaBytes (max 1 n) $ \mask ->
          alloca $ \pE -> alloca $ \pS -> alloca $ \pF -> do
            r <- c_mesh_pump_filter (castPtr wp) (fromIntegral n)
                   (castPtr ap) (fromIntegral (length admit))
                   (castPtr rp) (fromIntegral (length retry))
                   1 (if parkOver then 1 else 0) mask pE pS pF
            if r == 0xFFFFFFFF
              then pure Nothing
              else do
                bits <- peekArray n mask
                nE <- peek pE; nS <- peek pS; nF <- peek pF
                pure (Just (bits, fromIntegral (nE :: Word32), fromIntegral (nS :: Word32), fromIntegral (nF :: Word32)))

-- ================================================================
-- [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness (prereg M6 22:0x 3a)
--
-- Envy's ruling: the witness records the budget DECISION itself and never infers "budget" from 0 in flight. Every
-- site here that decides not to request or keep a mesh because of a budget logs it into the engine registry
-- (engine/avatar_wait.cpp), which the [AVWAIT] census splits notreq by. The codes mirror the engine's BdReason; keep
-- the two lists in step. PIN_RENDER: every caller runs on hs-render. Always on; the pump pays one crossing per call.
bdAtlasTaper, bdAtlasPause, bdAtlasFull, bdHostEvict, bdAdmitRelease, bdAdmitHold, bdAdmitNres :: Word8
bdAtlasTaper   = 2   -- pump: needed beyond the 96 / 24 atlas budget
bdAtlasPause   = 3   -- pump: atlas >= 0.93, nothing published
bdAtlasFull    = 5   -- staging drain: create refused, atlas full (the capacity park)
bdHostEvict    = 6   -- warm cold-drop: host atlas full / over 75 %
bdAdmitRelease = 7   -- off-frustum avatar admission: released past the 0.92 valve
bdAdmitHold    = 8   -- off-frustum avatar admission: held in [0.80, 0.92), never admitted
bdAdmitNres    = 9   -- off-frustum avatar admission: beyond the VRAM-derived N_res ceiling

foreign import ccall unsafe "engine_budget_note_mesh"
  c_engine_budget_note_mesh :: Word8 -> Ptr Word8 -> Word32 -> IO ()
foreign import ccall unsafe "engine_budget_mesh_pump"
  c_engine_budget_mesh_pump :: Word8 -> Word32 -> Word8 -> Word8 -> Ptr Word8 -> Word32
                            -> Word8 -> Ptr Word8 -> Word32 -> IO ()   -- [MUDDY F1] atStop, published uuids, count

-- | One budget decision for a batch of meshes, one crossing. NOINLINE: new cold-path code (the same deliberate
-- exception as 'runHostAtlasEvictCheck').
{-# NOINLINE noteMeshBudget #-}
noteMeshBudget :: Word8 -> [LLUUID] -> IO ()
noteMeshBudget _ [] = pure ()
noteMeshBudget reason us =
  BS.useAsCStringLen (BS.concat (map uuidBytes us)) $ \(p, len) ->
    c_engine_budget_note_mesh reason (castPtr p) (fromIntegral (len `div` 16))

-- | The pump's decision for this call as ONE epoch (mode 0 full / 1 delta / 2 paused). On the engine arm the lists
-- never cross back (mesh_pump_filter_impl stashed them); only the Haskell arm sends its 'needed'.
-- [MUDDY F1] @atStop@ = this call ran at the stop water; @pub@ = what the avatar lane published (empty otherwise).
{-# NOINLINE noteMeshPumpDecision #-}
noteMeshPumpDecision :: Word8 -> Int -> Word8 -> Bool -> [LLUUID] -> Bool -> [LLUUID] -> IO ()
noteMeshPumpDecision mode published reason fromEngine needed atStop pub =
  BS.useAsCStringLen (if fromEngine then BS.empty else BS.concat (map uuidBytes needed)) $ \(p, len) ->
  BS.useAsCStringLen (BS.concat (map uuidBytes pub)) $ \(q, qlen) ->
    c_engine_budget_mesh_pump mode (fromIntegral published) reason (if fromEngine then 1 else 0)
                              (castPtr p) (fromIntegral (len `div` 16))
                              (if atStop then 1 else 0) (castPtr q) (fromIntegral (qlen `div` 16))

-- | Render frame of the last paused-pump witness filter (see 'requestMeshesPumpMode').
{-# NOINLINE pumpPauseWitnessRef #-}
pumpPauseWitnessRef :: IORef Word64
pumpPauseWitnessRef = unsafePerformIO (newIORef 0)

-- | OPENGIRL_REPLAY_LIVE_DECODE (default-ON opt-out; yeuph 2026-07-12): replay uses
-- the LIVE mesh pipeline (requestMeshesPump + forkIO decode workers) instead of the
-- inline-on-main sequential batch. Replay is supposed to be a BITSTREAM source with
-- everything downstream identical to live; the inline batch made playback "choppy
-- and unwieldy — a major performance detriment" (10-min captures playing in 20+ min;
-- ~70% of replay wall = main-thread decode, 2026-05-31 measurement) and left replay
-- unable to measure the live mesh-decision cost at all (the 2026-06-15 confound
-- memo). The replay HTTP cache is already safe under concurrent fetch workers
-- (lookupReplayHttpResponse's atomic per-URL consumed index, B2 M2), as the texture
-- path has exercised in replay since inception. =0 restores the inline-sequential
-- batch for the byte-identical determinism/oracle gates (HC#3.3 class) — that is a
-- HARNESS mode, not a measurement mode. KNOWN REMAINING CONFOUND (separate lane):
-- the replay UDP handler still runs inline-on-main in pumpUntilFrame.
{-# NOINLINE replayLiveDecodeEnabled #-}
replayLiveDecodeEnabled :: Bool
replayLiveDecodeEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REPLAY_LIVE_DECODE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

requestMeshes :: MeshCache -> String -> [LLUUID] -> Int -> IO Int
requestMeshes = requestMeshesForReflection Set.empty

-- Validated capture demand widens only the request frustum gate. All ordinary
-- worker, retry, staging and atlas limits remain in the existing pump.
requestMeshesForReflection :: Set.Set LLUUID -> MeshCache -> String -> [LLUUID] -> Int -> IO Int
requestMeshesForReflection demand mc getMeshCap uuids maxConcurrent = do
  when (Set.size demand>2048 || any isNull (Set.toList demand)) $ fail "invalid reflection mesh demand"
  -- Replay routing (2026-07-12): DEFAULT = the live pump even in replay
  -- ('replayLiveDecodeEnabled' — replay is a bitstream source, decode pipeline
  -- identical to live). OPENGIRL_REPLAY_LIVE_DECODE=0 restores the ORIGINAL
  -- inline batch dispatch (fetch+decode inline-on-main, sequential) for the
  -- byte-identical determinism gates — in that mode the worker pump's 8 workers
  -- stay blocked on the never-published queue, consuming zero CPU.
  replayActive <- NetReplay.isReplayActive
  if replayActive && not replayLiveDecodeEnabled
    then requestMeshesReplayBatch mc getMeshCap uuids maxConcurrent
    else requestMeshesPumpWithReflection demand mc getMeshCap uuids

-- | Frustum-aware residency (2026-06-02): the in-frustum mesh-UUID set, refreshed
-- each frame by 'Viewer.Frame.MeshEviction' (via 'setFrustumResidentSet', from the
-- engine frustum query) and read by 'requestMeshesPump' to GATE WHAT GETS LOADED —
-- the pump only pulls meshes whose owning object is in view, so the device atlas
-- fills with the visible working set (~fits the 1GB vertex atlas) instead of the
-- whole draw-distance ball (~4000+ meshes → overflow/thrash/black). Empty set = not
-- yet computed / disabled → pump loads ALL (safe cold-start fallback). Module-global
-- (render-thread-only access) to avoid threading an IORef through the MeshCache
-- record + every call site; NOINLINE per the standard top-level-IORef idiom.
{-# NOINLINE frustumResidentSetRef #-}
frustumResidentSetRef :: IORef (Set.Set LLUUID)
frustumResidentSetRef = unsafePerformIO (newIORef Set.empty)

-- | Publish the current in-frustum mesh-UUID set (called once per frame by the
-- eviction policy). Drives the request-side frustum gate in 'requestMeshesPump'.
setFrustumResidentSet :: Set.Set LLUUID -> IO ()
setFrustumResidentSet = writeIORef frustumResidentSetRef

-- | C4-regression fix (2026-06-18): read the published in-frustum mesh-UUID set.
-- The kept-touch warm-promote recovery pass uses this to cover the meshes the
-- per-object draw loop does NOT promote. On a REBUILD frame the per-object loop
-- already fires lookupMesh → c_mesh_buffers_promote_to_hot for every visible WARM
-- mesh (its snapshot miss falls through to lookupMesh, MeshCache.hs:850/817), so
-- the only uncovered class on that lane is frustSet \ visible — a mesh in the
-- engine's exact frustum-cull set but absent from the throttled per-frame
-- 'visible' snapshot. On a SKIP lane the per-object loop promotes nothing, so the
-- recovery pass scans visible ∪ frustSet. Either way the promoted WARM mesh
-- finalizes to drawable HOT via the existing drain. Render-thread-only read of the
-- already-published CAF; no behavior change.
-- FP-RELOCATE rung 1: under the default (engine-owned fp) this materialises the engine's
-- set. Both remaining callers are CADENCED, not per-frame — 'Viewer.Frame.AvatarResidency'
-- every @avComputeEvery@ frames and OpenGirl's warm-promote recovery every
-- @keptTouchEvery@ frames — so the bulk crossing is amortised the same way the fire gate
-- amortises 'Blocker A'. The engine returns the members SORTED ASCENDING, so the rebuild
-- is 'Set.fromDistinctAscList' (linear, zero comparisons) and the value is identical.
{-# INLINE getFrustumResidentSet #-}
getFrustumResidentSet :: IO (Set.Set LLUUID)
getFrustumResidentSet
  | FS.fpRelocateOn = FS.fpEngineMembers
  | otherwise       = readIORef frustumResidentSetRef

-- | [DebugObj] watchProbe support (2026-06-10): is a mesh in the request-side
-- frustum gate right now? (The pump only loads members; a near object whose
-- mesh never loads + never fails is the signature of being OUTSIDE this set.)
-- FP-RELOCATE rung 1: single-uuid, DEBUG-PROBE ONLY (one watched object, on the [DebugObj]
-- cadence). This is the one place a per-uuid crossing is acceptable; the production load
-- gate uses the batched 'FS.fpEngineMaskSubset'. §6.7 names this probe as the witness for
-- the silent failure mode (the mask must admit what the Haskell set admitted), so it must
-- read the SAME engine set the gate reads.
inFrustumResidentSet :: LLUUID -> IO Bool
inFrustumResidentSet mid
  | FS.fpRelocateOn = FS.fpEngineMember mid
  | otherwise       = Set.member mid <$> readIORef frustumResidentSetRef

-- | AVLOAD off-frustum avatar admission set (2026-09-03). Mesh UUIDs of avatars
-- that 'Viewer.Frame.AvatarResidency' has admitted to load + keep resident while
-- OFF the frustum (VRAM-derived, pressure-bounded, avatar-unit budget). Read by
-- 'requestMeshesPump' + 'runMeshRedrive' to WIDEN the in-frustum load gate, and by
-- 'Viewer.Frame.MeshEviction' to add them to the eviction protect set under the
-- 0.92 grace valve. Empty = feature off / cold start → gate + protect are
-- byte-identical to the frustum-only behaviour. Render-thread-only access
-- (published once per producer pass), NOINLINE top-level-IORef idiom.
{-# NOINLINE avatarAdmitSetRef #-}
avatarAdmitSetRef :: IORef (Set.Set LLUUID)
avatarAdmitSetRef = unsafePerformIO (newIORef Set.empty)

-- | Publish the off-frustum avatar admit set (once per AvatarResidency pass).
setAvatarAdmitSet :: Set.Set LLUUID -> IO ()
setAvatarAdmitSet = writeIORef avatarAdmitSetRef
{-# INLINE setAvatarAdmitSet #-}

-- | Read the off-frustum avatar admit set (eviction protect union / diagnostics).
getAvatarAdmitSet :: IO (Set.Set LLUUID)
getAvatarAdmitSet = readIORef avatarAdmitSetRef
{-# INLINE getAvatarAdmitSet #-}

-- | [MUDDY F1] the mesh UUIDs of every delivered avatar that is NOT mesh-complete (resolved parts /= parts), in or
-- off the frustum: the pump's avatar marker at the stop water ('MPB.splitPublish'). Replaced whole by each
-- AvatarResidency pass (so a departed or completed avatar leaves it at the next pass, and the set cannot grow beyond
-- the delivered avatars' parts) and emptied on TP ('resetAvatarResidency'). Publisher and reader both run on
-- hs-render (AvatarResidency's pass and 'requestMeshesPumpMode', PIN_RENDER): no cross-thread forcing. The setter
-- forces the set before the write anyway (Data.Set is spine- and element-strict, so WHNF is the whole set).
{-# NOINLINE avatarOwedPartSetRef #-}
avatarOwedPartSetRef :: IORef (Set.Set LLUUID)
avatarOwedPartSetRef = unsafePerformIO (newIORef Set.empty)

-- | Publish the incomplete-avatar part set (once per AvatarResidency pass), fully forced.
setAvatarOwedPartSet :: Set.Set LLUUID -> IO ()
setAvatarOwedPartSet s = evaluate s >>= writeIORef avatarOwedPartSetRef
{-# INLINE setAvatarOwedPartSet #-}

-- | [DebugObj] watchProbe support (2026-06-10): human-readable residency state for
-- one mesh UUID. C5 cache-migration: reads the ENGINE g_mesh_by_uuid + tier (the
-- mcEntries map is retired). A registered handle maps to its tier; absent = not
-- resolved (downloading / dropped / never-requested — those distinctions now live in
-- the C++ g_mesh_claimed / g_mesh_dropped sets, no per-uuid membership FFI; debug-only).
meshEntryStateName :: MeshCache -> LLUUID -> IO String
meshEntryStateName _mc uuid = do
  p <- BS.useAsCString (uuidBytes uuid) (c_mesh_lookup_by_uuid . castPtr)
  if p == nullPtr
    then pure "ABSENT"
    else do
      t <- c_mesh_buffers_get_tier p
      pure $ if      t == meshTierHotVal       then "HOT"
             else if t == meshTierWarmVal      then "WARM"
             else if t == meshTierInTransitVal then "IN_TRANSIT"
             else "RELEASED"

-- | Adaptive-quality LOD bias (2026-06-03, T1): one scalar in [0,1] derived each
-- frame from GPU memory pressure (max of mesh-atlas + VRAM) by the eviction policy
-- (setLodBias). 0 = ample headroom (full quality); 1 = severe pressure (coarsest).
-- Read by the decode path to pick a lower mesh LOD for non-rigged objects under
-- pressure, shrinking the resident working set so it fits the atlas (the dense-scene
-- black fix). Render-thread-only CAF, same idiom as frustumResidentSetRef.
{-# NOINLINE lodBiasRef #-}
lodBiasRef :: IORef Float
lodBiasRef = unsafePerformIO (newIORef 0.0)

-- | Publish the current adaptive-quality LOD bias (once per frame, eviction policy).
setLodBias :: Float -> IO ()
setLodBias = writeIORef lodBiasRef

-- | Read the current adaptive-quality LOD bias (decode path).
getLodBias :: IO Float
getLodBias = readIORef lodBiasRef

-- C4 cache-migration: 'decodeLodHistRef' / 'bumpDecodeLodHist' /
-- 'getDecodeLodHist' (the non-rigged decode-LOD histogram) were DELETED here.
-- Their sole writer was the Haskell decode block that C3/C4 removed (decode now
-- happens on the render thread draining the C++ staging queue), so the histogram
-- could never accumulate again. Re-introduce via a C++ FFI counter at the
-- engine decode site if the LOD distribution telemetry is needed again.

-- | Task #7 Option B coverage probe: cumulative count of RIGGED meshes promoted to
-- GPU and, of those, how many actually carry a usable medium / low / lowest LOD
-- (i.e. survived the submesh-count guard in populateRiggedLowerLODs). This is the
-- trust gate before enabling rigged distance-LOD: if few rigged meshes have lower
-- LODs, Option B cannot shrink the atlas. (totalRigged, hasMed, hasLow, hasLowest).
{-# NOINLINE riggedLodPresenceRef #-}
riggedLodPresenceRef :: IORef (Int, Int, Int, Int)
riggedLodPresenceRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | Bump the rigged-LOD presence probe for one promoted rigged mesh.
bumpRiggedLodPresence :: Bool -> Bool -> Bool -> IO ()
bumpRiggedLodPresence hasMed hasLow hasLowest =
  atomicModifyIORef' riggedLodPresenceRef $ \(t,m,l,lo) ->
    ((t+1, m + b hasMed, l + b hasLow, lo + b hasLowest), ())
  where b x = if x then 1 else 0

-- | Read the rigged-LOD presence probe: (totalRigged, hasMed, hasLow, hasLowest).
getRiggedLodPresence :: IO (Int, Int, Int, Int)
getRiggedLodPresence = readIORef riggedLodPresenceRef

-- | LIVE-mode continuous mesh pump: publish the per-frame distance-sorted needed
-- list to the shared queue the persistent fetch-worker pool drains. See the
-- 'requestMeshes' dispatcher + 'meshFetchWorker' for the full design.
requestMeshesPump :: MeshCache -> String -> [LLUUID] -> IO Int
requestMeshesPump = requestMeshesPumpWithReflection Set.empty

requestMeshesPumpWithReflection :: Set.Set LLUUID -> MeshCache -> String -> [LLUUID] -> IO Int
requestMeshesPumpWithReflection = requestMeshesPumpMode False

-- | [TEXQ-MERGE] (lane B 2026-10-01; memo P/_LANEB_PROTECTED_WAITERS_2026-09-30.md). The asset-collect arrival
-- delta used to REPLACE 'mcNeededQueue' with just the delta, and the full list is republished only when Change C's
-- 'repubFire' gate fires, so between republishes a delta frame left the workers nothing but the delta and the rest
-- of the region's wanted meshes went unrequested. A delta publish now PREPENDS (the delta first, the rest of the
-- queue after) and the merged list is re-capped by the same atlas-pressure budget, so the pause at the cliff
-- (budget 0) still empties the queue. Opt-out OPENGIRL_TEXQ_MERGE=0 (shared with the texture queue).
requestMeshesDeltaForReflection :: Set.Set LLUUID -> MeshCache -> String -> [LLUUID] -> Int -> IO Int
requestMeshesDeltaForReflection demand mc getMeshCap uuids maxConcurrent = do
  replayActive <- NetReplay.isReplayActive
  if replayActive && not replayLiveDecodeEnabled
    then requestMeshesReplayBatch mc getMeshCap uuids maxConcurrent
    else requestMeshesPumpMode True demand mc getMeshCap uuids

{-# NOINLINE meshQMergeOn #-}
meshQMergeOn :: Bool
meshQMergeOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_TEXQ_MERGE"

requestMeshesPumpMode :: Bool -> Set.Set LLUUID -> MeshCache -> String -> [LLUUID] -> IO Int
requestMeshesPumpMode prepend captureDemand mc getMeshCap uuids = do
  let validUUIDs = filter (not . isNull) uuids
  now <- getMonotonicTime
  -- C4 cache-migration: only the WORKER-coupled primitive retry state (mcAttempts /
  -- mcRetryReady) is still read here — the downgraded Int/Double residual (NOT the
  -- -xn heavy-lazy AV class), retired with the LRU in C5. The RESOLVED / IN-FLIGHT /
  -- DROPPED classes are now read from the ENGINE (below), not mcEntries.
  (activeDownloads, attemptCounts) <- atomically $ do
    d <- readTVar (mcDownloads mc)
    a <- readTVar (mcAttempts mc)
    pure (d, a)
  tPumpStm <- getMonotonicTime   -- [PUMPTIME] sub-op profiling (remove after investigation)
  retryReady <- readIORef (mcRetryReady mc)
  -- MESHPUMP-RELOCATE rung 6: the engine arm needs rung 1's mask and no recording journal.
  captureActive0 <- NetCapture.isCaptureActive
  let relocArm = meshPumpRelocateOn && FS.fpRelocateOn && not captureActive0
  -- ═══ FP-RELOCATE rung 1 (2026-09-08) — BLOCKER B, the request-side LOAD gate ═══
  -- This gate is NOT fire-gated: it runs every pump, on its own cadence, and its failure
  -- mode is SILENT — meshes stop loading while every perf column and every drift oracle
  -- stays green (plan §6.7; the 2026-06 monotone-sink post-mortem at :2367-2380 below is
  -- the last time this happened). So it is served by ONE batched crossing over this pump's
  -- own candidate list, never per-uuid, and never by materialising the whole set.
  -- 'frustumSet' becomes the SUBSET of validUUIDs that are fp members (it reuses the
  -- caller's own LLUUID values — no uuid bytes allocated), and 'fpGlobalN' is the GLOBAL
  -- fp size, which is what the cold-start fallback was really asking about. For every u
  -- drawn from validUUIDs the predicate below is byte-identical to the legacy one.
  (fpGlobalN, frustumSet) <- if relocArm then pure (0, Set.empty) else
    if FS.fpRelocateOn
      then FS.fpEngineMaskSubset validUUIDs
      else do { s <- readIORef frustumResidentSetRef; pure (Set.size s, s) }
  fpMaskOracle validUUIDs fpGlobalN frustumSet   -- FP-RELOCATE §2.8-C3 oracle (default-OFF)
  -- AVLOAD (2026-09-03): the off-frustum avatar admit set WIDENS the frustum load
  -- gate below so admitted off-frustum avatars' parts get fetched (they never earn
  -- enough continuous in-view time under rapid frustum churn otherwise). Empty when
  -- the feature is off / cold-start → 'inFrustumOK' is byte-identical to before.
  admitSet <- readIORef avatarAdmitSetRef
  -- [MUDDY F1] the avatar marker at the stop water: the parts of every delivered avatar still loading (the NEGCTL arm
  -- uses the admit set, empty at every pressure >= 0.92). Empty with the lane off, so every F1 term below is inert.
  avLaneSet <- if not meshPumpAvatarLaneOn then pure Set.empty
               else if meshPumpAvatarLaneNegCtlOn then pure admitSet
               else readIORef avatarOwedPartSetRef
  let isAvPart u = Set.member u avLaneSet
  -- C3/C4: the parked-bytes brake reads the engine staging-queue byte total (raw bytes
  -- live there, not in mcEntries). The engine push-reject is the HARD cap (byte+depth);
  -- this is the SOFT upstream brake. Cheap ccall unsafe atomic load.
  ceAssetBytes <- fromIntegral <$> c_mesh_staging_bytes :: IO Int
  -- Read atlas pressure before snapshots only on the optimized arm. The opt-out
  -- retains the legacy snapshot/filter/atlas order, including its strict probe.
  tEarlyAtlasStart <- if meshPumpEarlyoutEnabled then getMonotonicTime else pure tPumpStm
  earlyAtlas <- if meshPumpEarlyoutEnabled
    then Just <$> rendererGetAtlasUsageStats
    else pure Nothing
  tEarlyAtlasEnd <- if meshPumpEarlyoutEnabled then getMonotonicTime else pure tPumpStm
  let pressureOf atStats =
        let vCapP = ausVertexCapacity atStats
            iCapP = ausIndexCapacity atStats
            vRP = if vCapP > 0 then fromIntegral (ausVertexUsedBytes atStats) / fromIntegral vCapP else 0 :: Double
            iRP = if iCapP > 0 then fromIntegral (ausIndexUsedBytes atStats) / fromIntegral iCapP else 0 :: Double
        in max vRP iRP
      -- The 0.7.3 budget, now 'MPB.budgetFor' (same four bands): full speed < 0.80, 96 < 0.88, 24 < 0.93, else
      -- 0 = at the cliff: PAUSE — the validated 77afd10 behavior that held the atlas in the 85-93% GATED band.
      -- [MUDDY F1] the pause now holds SCENERY only: at the stop water 'MPB.splitPublish' publishes the nearest 24
      -- parts of avatars still loading (avLaneSet) and nothing else; below it the publish is byte-identical.
      budgetFor :: Double -> [LLUUID] -> Int
      budgetFor = MPB.budgetFor
                                                 -- History of the 0 at the cliff:
                                                 -- REVERTED from 8 (7462861) 2026-06-02: publishing 8
                                                 -- nearest EVERY frame at >93% kept feeding the atlas
                                                 -- past the 95% severePressure cliff on a TP + turn
                                                 -- (the new frustum's near meshes are protected, so
                                                 -- only far meshes are evictable) → min-age collapses
                                                 -- 120->1 → fresh-not-yet-drawn meshes get evicted =
                                                 -- the turn-black (objectsRaw=9666, v=95% BYPASS
                                                 -- evict=444). 0 self-regulates: stop AT the cliff, let
                                                 -- eviction drain far meshes, reopen once back <0.93.
                                                 -- TRADEOFF: 0 can starve the pump in a SUSTAINED-full
                                                 -- state (10h soak: atlasP pinned 96%, needed=1906,
                                                 -- published=0 → near meshes never reload). That
                                                 -- long-soak case is TP-resettable + the object-leak
                                                 -- fix's (task 7) domain; normal-use turn-black quality
                                                 -- wins (yeuph A/B). See HANDOFF-BoxName-overnight.
      -- Only the bounded bands can decide before 'needed' exists. The low
      -- band still uses length needed, exactly as on the legacy arm.
      -- [MUDDY F1] the cliff skip would skip the avatar lane too, so it fires only while no avatar is still loading
      -- (avLaneSet empty: lane off, NEGCTL at >= 0.92, or every delivered avatar mesh-complete). The steady full cliff
      -- with complete avatars keeps today's dead-work skip.
      skipNeeded0 = maybe False (\stats ->
        let pressure = pressureOf stats
        in pressure >= 0.80 && budgetFor pressure [] == 0 && Set.null avLaneSet) earlyAtlas
  -- [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: a paused pump (atlas >= 0.93) never builds 'needed', so it
  -- could not say what the pause defers. At most once per 30 render frames a paused FULL call on the engine arm runs
  -- the filter anyway and still publishes nothing (budget 0: the same [] the skip publishes); the epoch it commits
  -- below lists what the pause holds back, and the paused calls in between re-stamp that list.
  pauseWitness <- if skipNeeded0 && relocArm && not prepend
    then do
      rf <- readTVarIO (mcRenderFrame mc)
      lastW <- readIORef pumpPauseWitnessRef
      if rf >= lastW + 30 || rf < lastW
        then writeIORef pumpPauseWitnessRef rf >> pure True
        else pure False
    else pure False
  let skipNeeded = skipNeeded0 && not pauseWitness
  let -- Input already unique + distance-sorted by the caller; nearest-first order flows
      -- straight into the queue head. Frustum-aware request gate (2026-06-02): only
      -- LOAD meshes whose owning object is in view (empty set = cold-start → load all).
      -- AVLOAD (2026-09-03): OR admitted off-frustum avatar parts (avatarAdmitSetRef).
      -- FP-RELOCATE: 'Set.null frustumSet' became 'fpGlobalN == 0' — the same question
      -- (is the frustum query cold?) asked of the authoritative global size rather than of
      -- a per-pump subset, which would read empty whenever no candidate happened to be in
      -- view and would then wrongly open the gate to everything.
      inFrustumOK u = Set.member u captureDemand || fpGlobalN == 0 || Set.member u frustumSet
                                     || Set.member u admitSet
      -- task #20 round-4 (C3/C4): when staged bytes exceed the budget, fetch NO new
      -- meshes (the engine queue is full of raw bytes the render hasn't drained yet);
      -- staged entries drain as the atlas frees, reopening fetches (self-regulating).
      meshParkOver = meshParkBudgetBytes > 0 && ceAssetBytes > meshParkBudgetBytes
  -- MESHPUMP-RELOCATE rung 6: engine arm (Nothing = not this arm / refused -> Haskell arm).
  mNeededE <- if not relocArm || skipNeeded then pure Nothing else do
    let retryList = [ u | (u, c) <- Map.toList attemptCounts, c > 0, c < 3
                        , now >= Map.findWithDefault 0 u retryReady ]
    mr <- meshPumpFilter validUUIDs (Set.toList admitSet) retryList meshParkOver
    case mr of
      Nothing -> do { modifyIORef' meshPumpRelocRefusedRef (+ 1); pure Nothing }
      Just (mask, nEntE, nStuckE, _fpNE) -> do
        let neededE0 = [ u | (u, m) <- zip validUUIDs mask, m /= 0 ]
            neededE  = if meshPumpRelocNegCtlOn then drop 1 neededE0 else neededE0
        modifyIORef' meshPumpRelocCallsRef (+ 1)
        when meshPumpRelocOracleOn $ do
          resolvedR <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotResolved
          claimR <- rendererMeshSnapshotInFlight
          stagedR <- rendererMeshStagingSnapshotUuids
          let inflightR = Set.fromList (mapMaybe uuidFromBytes (claimR ++ stagedR))
          droppedR <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotDropped
          (fpNR, fsR) <- FS.fpEngineMaskSubset validUUIDs
          let okR u  = fpNR == 0 || Set.member u fsR || Set.member u admitSet
              retR u = Map.findWithDefault 0 u attemptCounts > 0
                       && Map.findWithDefault 0 u attemptCounts < 3
                       && now >= Map.findWithDefault 0 u retryReady
                       && not (Set.member u droppedR)
              newR u = not (Set.member u resolvedR) && not (Set.member u inflightR)
                       && not (Set.member u droppedR)
              neededR = filter (\u -> okR u && ((newR u && not meshParkOver) || retR u)) validUUIDs
              d | length neededR /= length neededE = max (length neededR) (length neededE)
                | otherwise = length (filter id (zipWith (/=) neededR neededE))
              sR = Set.fromList neededR; sE = Set.fromList neededE
              symd = Set.size (Set.difference sR sE) + Set.size (Set.difference sE sR)
          modifyIORef' meshPumpRelocCmpRef (+ 1)
          modifyIORef' meshPumpRelocDriftRef (+ d)
          when (d > 0) $ modifyIORef' meshPumpRelocDiffCmpRef (+ 1)
          modifyIORef' meshPumpRelocSymRef (+ symd)
        length neededE `seq` pure (Just (Set.empty, Set.empty, Set.empty, neededE, nEntE, nStuckE))
  (resolved, inflight, dropped, needed, nEntries, nStuckDL) <-
    if skipNeeded
      -- Still publish [] and run the shared frame clock / stale-CLAIM reaper.
      then pure (Set.empty, Set.empty, Set.empty, [], 0, 0)
      else case mNeededE of
       Just e -> pure e
       Nothing -> do
        -- C4 cache-migration (engine-authoritative `needed` filter): take the three engine
        -- snapshots ONCE per pump call (the pump runs once/frame, unlike the per-avatar
        -- texture path, so no per-frame snapshot cache is needed). resolved = the live
        -- registered-handle UUID set (C2-oracle-proven == mcEntries CEReady∪CEWarm); inflight
        -- = the worker claim set UNION the staged-but-undrained uuids (MUST fold the staged
        -- set or a pushed-not-yet-drained mesh re-publishes → a re-decode storm); dropped =
        -- the deterministic-terminal set. A uuid in ANY of these is NOT re-fetched.
        resolved <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotResolved
        claimInflight <- rendererMeshSnapshotInFlight
        stagedInflight <- rendererMeshStagingSnapshotUuids
        let inflight = Set.fromList (mapMaybe uuidFromBytes (claimInflight ++ stagedInflight))
        dropped <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotDropped
        let maxRetries = 3 :: Int
            -- C4: TRANSIENT-retry gate now reads ONLY the worker-written primitive maps
            -- (mcAttempts/mcRetryReady) — NOT a CEFailed entry in mcEntries (terminal fails
            -- are the engine DROP set, subtracted below). A uuid with attempts remaining AND
            -- past its wall-clock backoff is retryable; it falls through resolved/inflight/
            -- dropped exclusion (a transient HTTP fail is none of those). Down-residual, C5.
            isRetryableTransient u =
              Map.findWithDefault 0 u attemptCounts > 0
              && Map.findWithDefault 0 u attemptCounts < maxRetries
              && now >= Map.findWithDefault 0 u retryReady
              && not (Set.member u dropped)
            -- C4 engine-authoritative filter: needed = in-frustum AND
            --   ((not resolved AND not inflight AND not dropped AND not over-budget)
            --     OR a transient-retry-ready failure).
            isNew u = not (Set.member u resolved)
                   && not (Set.member u inflight)
                   && not (Set.member u dropped)
            needed = filter (\u -> inFrustumOK u
                                && ((isNew u && not meshParkOver)
                                    || isRetryableTransient u)) validUUIDs
            nEntries = Set.size resolved
            nStuckDL = Set.size inflight
        pure (resolved, inflight, dropped, needed, nEntries, nStuckDL)
  -- MESH PUMP atlas backpressure (cold-load distortion fix, 2026-06-01): without a
  -- brake the 8 workers race the WHOLE region's distance-sorted needed list into the
  -- GPU vertex/index atlas faster than the scene renders it, overshooting the
  -- eviction high-water (85%) into the severePressure band (>95%,
  -- MeshEviction.hs:547) where the anti-flicker min-age gate collapses 120->1
  -- (:527) and freshly-uploaded-but-not-yet-rendered meshes get evicted before
  -- their first draw — the cold-load black/distortion. Cap the PUBLISHED queue by
  -- atlas headroom so the pump tracks the visible working set instead of
  -- overflowing it: load freely with headroom, taper to a trickle near the
  -- high-water, and pause at the cliff so eviction (which only protects near/
  -- visible meshes) can drain the far ones first. Input is already nearest-first
  -- (sortByDist), so 'take' keeps the closest (most-likely-visible) meshes; the
  -- caller re-offers the full list every frame, so far meshes resume the instant
  -- pressure drops. Render-thread only (same thread as the eviction's
  -- rendererGetAtlasUsageStats call at MeshEviction.hs:493 and the draw loop) — the
  -- engine FFI is single-threaded-safe here (OpenGirl.hs:4516 call site, pre the
  -- "renderer FFI not MT-safe" draw-build section).
  !_ceB <- evaluate ceAssetBytes
  tPumpFold <- getMonotonicTime
  -- Keep the investigation-only full traversal solely in the legacy A/B arm.
  unless meshPumpEarlyoutEnabled $ void $ evaluate (length needed)
  let nNeed = length needed
  tPumpFilter <- getMonotonicTime
  atStats <- maybe rendererGetAtlasUsageStats pure earlyAtlas
  tPumpAtlas <- getMonotonicTime
  let atlasPressure = pressureOf atStats
      pumpBudget = budgetFor atlasPressure needed
      -- [MUDDY F1] at the stop water the nearest 24 parts of avatars still loading, no scenery; below it (or with the
      -- lane off) 'MPB.splitPublish' IS the 0.7.3 @take pumpBudget needed@.
      atStop = atlasPressure >= meshPumpStopWater
      avSplit = meshPumpAvatarLaneOn && atStop
      needed' = MPB.splitPublish meshPumpAvatarLaneOn isAvPart atlasPressure needed
      nPublished = length needed'
  -- R9 PRE-TRIGGER witness. An issued-only counter is silent when the failure
  -- occurs in this decision funnel, exactly like the retired-cloud counter was
  -- silent for avatars that never retired a cloud. In capture mode, emit only
  -- per-UUID STATE TRANSITIONS so the ledger records why a known mesh did not
  -- reach a worker without generating a per-frame firehose.
  captureActive <- NetCapture.isCaptureActive
  when captureActive $ do
    previous <- readIORef (mcFetchDecision mc)
    let publishedSet = Set.fromList needed'
        neededSet = Set.fromList needed
        decision u
          | Set.member u resolved = "resolved"
          | Set.member u inflight = "inflight"
          | Set.member u dropped = "dropped"
          | not (inFrustumOK u) = "gated_frustum"
          | meshParkOver = "gated_staging"
          -- AVLOAD: published only because the admit set widened the gate (off-frustum,
          -- not in the frustum resident set) — distinguish from ordinary in-view queues.
          | Set.member u publishedSet
            && fpGlobalN /= 0                       -- FP-RELOCATE: was not (Set.null frustumSet)
            && not (Set.member u frustumSet)
            && Set.member u admitSet = "admitted_offfrustum"
          | Set.member u publishedSet = "queued"
          | Set.member u neededSet = "gated_atlas"
          | otherwise = "not_eligible"
        current = Map.fromList [(u, decision u) | u <- validUUIDs]
        transitions =
          [ (u, state)
          | (u, state) <- Map.toList current
          , Map.lookup u previous /= Just state
          ]
    writeIORef (mcFetchDecision mc) current
    mapM_ (\(u, state) ->
      emitMeshFetchEvent mc ("decision_" ++ state) u "unknown" 0) transitions
  -- Refresh the cap the workers fetch against BEFORE publishing the queue (the
  -- queue write is the worker wake signal, so the cap must be set first).
  -- [CAPFORCE] (lane-HPFEED) PIN_SOLE_FORCER(mesh cap String) = hs-render, here. The fetch
  -- workers ('fetchAndDispatch') traverse the whole String; without this deepseq, a cap whose tail
  -- is still a thunk would be forced first by up to 8 workers at once (the -xn
  -- blackholing class). Live caps are already deep-forced at parse (Capabilities.hs);
  -- replay-harvested caps (NetworkReplay.harvestCapsByName) are not.
  getMeshCap `deepseq` writeIORef (mcGetMeshCap mc) getMeshCap
  -- Publish the (backpressure-capped) nearest-first needed list → wakes workers.
  -- [TEXQ-MERGE] a delta publish prepends to the queue instead of replacing it, re-capped by the same budget.
  if prepend && meshQMergeOn
    then atomically $ do
      old <- readTVar (mcNeededQueue mc)
      -- [MUDDY F1] at the stop water the merged queue is split the same way (avatar parts only, 24); below it the
      -- 0.7.3 expression, untouched.
      writeTVar (mcNeededQueue mc)
        (if avSplit then MPB.splitPublish True isAvPart atlasPressure (QM.prependCapped length old needed')
                    else QM.prependCapped (budgetFor atlasPressure) old needed')
    else atomically $ writeTVar (mcNeededQueue mc) needed'
  -- [M6k-W2 lane M 10-02] log this call's budget decision as one epoch: the first nPublished of 'needed' went to the
  -- workers (pending, not budget), the rest were deferred by the atlas budget (pause at 0, taper at 96 / 24), and the
  -- engine stash adds what the parked-bytes brake alone kept out. A paused call re-stamps the last list.
  -- [MUDDY F1] a call at the stop water also hands over what it published (<= 24 uuids): the engine moves those to the
  -- epoch's head (they are not the first nPublished of 'needed' once the split skips scenery) and the census classifies
  -- them against its own avatar part list ([PRESSURE-LOADGATE] stopCalls / stopPub / avPub / scenePub).
  noteMeshPumpDecision (if skipNeeded then 2 else if prepend then 1 else 0) nPublished
                       (if pumpBudget == 0 then bdAtlasPause else bdAtlasTaper)
                       (isJust mNeededE) (if skipNeeded || isJust mNeededE then [] else needed)
                       atStop (if avSplit then needed' else [])
  -- Diagnostic: log pipeline state when the needed-count changes. 'active' now
  -- hovers near 'meshFetchWorkers' under load (was ~0 in the batch design).
  when (not (null needed)) $ do
    prevNeeded <- readIORef (mcDiagPrevNeeded mc)
    let curNeeded = length needed
    when (curNeeded /= prevNeeded) $ do
      writeIORef (mcDiagPrevNeeded mc) curNeeded
      putStrLn $ "[MeshReq] offered=" ++ show (length validUUIDs)
        ++ " entries=" ++ show nEntries
        ++ " needed=" ++ show curNeeded
        ++ " active=" ++ show activeDownloads
        ++ " stuckDL=" ++ show nStuckDL
        ++ " atlasP=" ++ show (round (atlasPressure*100) :: Int) ++ "%"
        ++ " published=" ++ show nPublished
        ++ " ceAssetMB=" ++ show (ceAssetBytes `div` (1024*1024))
        ++ (if meshParkOver then " PARK-OVER" else "")
      hFlush stdout
  -- Wall-clock stale-CLAIM reaper. C4: the worker claim now lives in the engine
  -- g_mesh_claimed set (not a CEDownloading entry in mcEntries), so the reaper RELEASES
  -- the engine claim for any uuid whose fetch began > 60s ago (genuinely hung; HTTP
  -- times out at 30s, so this is belt-and-braces for any path that left a claim with no
  -- live worker behind it). Releasing un-blocks a re-fetch on the next pump pass.
  frame <- readIORef (mcFrameCounter mc)
  modifyIORef' (mcFrameCounter mc) (+1)
  when (TPH.telDue 600 99 frame && frame > 0) $ do
    mpCalls <- readIORef meshPumpRelocCallsRef
    mpCmp   <- readIORef meshPumpRelocCmpRef
    mpDrift <- readIORef meshPumpRelocDriftRef
    mpRef   <- readIORef meshPumpRelocRefusedRef
    mpDiffC <- readIORef meshPumpRelocDiffCmpRef
    mpSym   <- readIORef meshPumpRelocSymRef
    putStrLn $ "[MESHPUMP] pumpFrame=" ++ show frame
      ++ " reloc=" ++ show (if meshPumpRelocateOn then 1 else (0 :: Int))
      ++ " engineCalls=" ++ show mpCalls ++ " refused=" ++ show mpRef
      ++ " oracleCmp=" ++ show mpCmp ++ " drift=" ++ show mpDrift
      ++ " diffCmp=" ++ show mpDiffC ++ " symdiff=" ++ show mpSym
      ++ " negctl=" ++ show (if meshPumpRelocNegCtlOn then 1 else (0 :: Int))
      ++ " offered=" ++ show (length validUUIDs) ++ " needed=" ++ show (length needed)
    hFlush stdout
  when (frame `mod` 20 == 0 && frame > 0) $ do
    inflightSince <- readIORef (mcInflightSince mc)
    let stale = Map.filterWithKey (\_ t -> now - t > 60.0) inflightSince
    unless (Map.null stale) $ do
      let staleUUIDs = Map.keys stale
      mapM_ (rendererMeshReleaseClaim . uuidBytes) staleUUIDs
      atomically $ modifyTVar' (mcDownloads mc) (\d -> max 0 (d - length staleUUIDs))
      modifyIORef' (mcInflightSince mc) (\m -> foldl (flip Map.delete) m staleUUIDs)
      putStrLn $ "[MeshReaper] Released " ++ show (length staleUUIDs)
        ++ " stale mesh claims (>60s in-flight)"
      hFlush stdout
  -- [PUMPTIME] sub-op breakdown on slow pump frames (>80ms). Tells us whether the
  -- cost is the STM read / the ceAssetBytes Map.foldl' over mcEntries (NOT C++-portable)
  -- / the needed filter / the atlas FFI. Remove after the C++-vs-Haskell decision.
  do let pms a b = (b - a) * 1000 :: Double
         earlyAtlasMs = if meshPumpEarlyoutEnabled then pms tEarlyAtlasStart tEarlyAtlasEnd else 0
         pTot = pms now tPumpAtlas
     when (pumpProfileEnabled && pTot > 80) $ do
       putStrLn $ "[PUMPTIME] stm=" ++ show (round (pms now tPumpStm) :: Int)
         ++ " fold=" ++ show (round (pms tPumpStm tPumpFold - earlyAtlasMs) :: Int)
         ++ " filter=" ++ show (round (pms tPumpFold tPumpFilter) :: Int)
         ++ " atlas=" ++ show (round (earlyAtlasMs + pms tPumpFilter tPumpAtlas) :: Int)
         ++ " total=" ++ show (round pTot :: Int)
         ++ "ms entries=" ++ show nEntries ++ " needed=" ++ show nNeed
       hFlush stdout
  pure (length needed)

-- ============================================================================
-- MESH RE-DRIVE (2026-08-16) — the missing retry path
-- ============================================================================
--
-- THE DEFECT (`_R9_LEDGER_ANALYSIS_2026-08-16.md`, measured on a 3.03M-record
-- fetch ledger from a live 8,273-frame session): a mesh that misses its ONE-SHOT
-- launch window is dead until relog. 139 of 8,824 meshes were first seen at frame
-- 30, last touched at frame 226, and then NEVER CONSIDERED AGAIN for 8,000+ frames
-- — including when the owner walked right up to them. Proximity produced zero
-- ledger events: the decision layer no longer knew they were wanted.
--
-- WHY. 'requestMeshesPump' computes @needed = wanted \\ (resolved ∪ inflight ∪
-- dropped)@ and EVERY one of those sinks is monotone with no escape:
--   * 'dropped' (the C++ g_mesh_dropped set) is erased only by a successful
--     'mesh_register_uuid' or by 'clearMeshCache' — which has ZERO call sites
--     (TP deliberately preserves the mesh cache, TeleportHandler.hs:696).
--   * 'mcAttempts >= 3' closes 'isRetryableTransient' forever; nothing ever
--     cleared it, not even a later success (fixed separately — see the part-2
--     success-heal at the promote site).
--   * an ORPHANED engine claim (claimed, no live worker behind it) keeps a uuid in
--     'inflight' forever; the 60s wall-clock reaper only covers claims that took a
--     fetch clock, so a claim orphaned BEFORE 'fetchAndDispatch' stamped
--     'mcInflightSince' is invisible to it.
--
-- THE SHAPE OF THE FIX is already in-tree and proven: '[ANIMREDRIVE]'
-- (OpenGirl.hs:14366) re-offers stalled ANIMATIONS on a mod-30 cadence, capped at
-- 8 per pass, for exactly the same reason (a fetch refused at a region-arrival
-- concurrency cap was dropped with no entry, no retry and no witness). This is its
-- mesh twin. It also structurally retires the frame-226 settle window: a closed
-- settle window stops mattering once a sweep re-offers the survivors.
--
-- PIN CLASS: **PIN_RENDER**. Called from 'AssetCollect.requestAssetDownloads' on
-- the render thread's request phase — the same thread as the pump, the eviction's
-- atlas query and the draw loop. Touches engine claim/drop sets and the two
-- render-thread-owned retry maps. NO new thread, NO forkIO, NO new sole-forcer
-- domain; 'SE_max' is unmoved by this change.

-- | OPENGIRL_MESH_REDRIVE (default-ON opt-out, per CLAUDE.md "features ship
-- default-on"): the wanted-but-unresolved mesh re-drive sweep. =0 restores the
-- pre-2026-08-16 behaviour where a missed mesh is permanent until relog — which is
-- ONLY useful as the negative control for the acceptance oracle.
{-# NOINLINE meshRedriveEnabled #-}
meshRedriveEnabled :: Bool
meshRedriveEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESH_REDRIVE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- The cadence / batch / backoff constants and the pure backoff function live in
-- "Viewer.RetryBudget" (a zero-import leaf) so "Viewer.Properties" can QuickCheck
-- them without dragging this module's FFI + LLImage.OpenJPEG graph into the
-- test-suite link. They are re-exported from here, so call sites are unchanged.

-- | Re-drive ledger: uuid -> (re-drive count, first frame it is eligible again).
-- Render-thread-only, module-global (same idiom + ownership as
-- 'meshCapacityRetryRef' / 'frustumResidentSetRef'), pruned of resolved uuids on
-- every firing pass so it tracks the STALLED population, not the scene.
{-# NOINLINE meshRedriveLedgerRef #-}
meshRedriveLedgerRef :: IORef (Map.Map LLUUID (Int, Int))
meshRedriveLedgerRef = unsafePerformIO (newIORef Map.empty)

-- | Cumulative re-drive counters for the witness line: (passes fired, uuids healed).
{-# NOINLINE meshRedriveStatsRef #-}
meshRedriveStatsRef :: IORef (Int, Int)
meshRedriveStatsRef = unsafePerformIO (newIORef (0, 0))

-- | THE SWEEP. Every 'meshRedrivePeriod' frames, take up to 'meshRedriveBatch'
-- meshes that are WANTED (in the caller's nearest-first wanted list, and in the
-- frustum-resident gate when one is published) but UNRESOLVED, break whichever
-- permanence sink is holding each one, and return them so the caller re-offers them
-- to the ordinary fetch/promote path.
--
-- Returns the healed uuids (nearest-first). The caller MUST hand them to
-- 'requestMeshes' — this function deliberately does not publish the worker queue
-- itself, because 'requestMeshesPump' REPLACES 'mcNeededQueue' wholesale and a
-- separate 8-entry publish would clobber the frame's real streaming list.
--
-- Covers all three stall classes the R9 ledger found, plus the drop set and the
-- M69 device-atlas eviction state:
--   STUCK_QUEUE  — orphaned engine claim with no live fetch clock => release it.
--   DROPPED      — in g_mesh_dropped => un-drop (snapshot / clear / re-mark the
--                  survivors: the per-uuid erase has no FFI and this branch does
--                  not touch engine/. A worker marking a drop inside that window at
--                  worst costs that uuid one extra re-offer.)
--   EXHAUSTED    — mcAttempts at the 3-retry cap => clear attempts + backoff stamp.
--   PLAIN        — wanted, unresolved, unclaimed, undropped: the pump simply stopped
--                  being handed it (the frame-226 class). Re-offering IS the fix.
--   EVICTED_READY - the engine retains a WARM handle/local host-atlas bytes, so the
--                  all-tier snapshot still says resolved. Explicitly request its
--                  existing WARM->HOT path; never send it through download/decode.
runMeshRedrive :: MeshCache -> [LLUUID] -> Int -> IO [LLUUID]
runMeshRedrive mc wanted frameCount
  | not meshRedriveEnabled                  = pure []
  | frameCount < 30                         = pure []   -- pre-stream: nothing is stalled yet
  | frameCount `mod` meshRedrivePeriod /= 0 = pure []
  | otherwise = do
      -- [lane-HPSCENE RQM-L2 fused 2026-11-29] (paper 46312FB2, Envy READ ADB7BB66). The
      -- membership questions this pass asks per wanted uuid (resolved / claimed / staged /
      -- dropped / fp) are answered by ONE engine call, 'redriveFlagsE', instead of four
      -- snapshot -> Set builds + the fp mask (BoxName split: 69 % of a 9.21 ms pass).
      -- Arms: E (default) | H = today's code (OPENGIRL_REDRIVE_FUSE=0, an engine refusal, or
      -- OPENGIRL_FP_RELOCATE=0, whose frustum set is Haskell's). ORACLE=1 runs H1, E, H2 and
      -- compares; heal IO below runs ONCE, from E. PIN_RENDER throughout (render thread).
      -- ledger0 is read FIRST now: its keys join the crossing (the prune reads `resolved`
      -- for them). Its writers (here, the TP reset) are render-thread only: same value.
      ledger0 <- readIORef meshRedriveLedgerRef
      let ledgerKeys = Map.keys ledger0
          fuseArm    = redriveFuseOn && FS.fpRelocateOn
          oracle     = fuseArm && redriveFuseOracleOn
      h1   <- if oracle then Just <$> redriveSnapH wanted else pure Nothing
      eRaw <- if fuseArm then redriveFlagsE wanted ledgerKeys else pure Nothing
      h2   <- if oracle then Just <$> redriveSnapH wanted else pure Nothing
      armSel <- case eRaw of
        Just (fl, fpN) ->
          -- NEG acts only with the oracle on: alone it would silently sabotage a price leg.
          pure (Right (if oracle && redriveFuseNegOn then redriveNegClear fl else fl, fpN))
        Nothing -> do
          when fuseArm $ do
            k <- atomicModifyIORef' redriveFuseRefusedRef (\c -> (c + 1, c + 1))
            putStrLn ("[REDRIVE-FUSE] refused f=" ++ show frameCount ++ " cum=" ++ show k)
            hFlush stdout
          Left <$> maybe (redriveSnapH wanted) pure h1
      -- AVLOAD (2026-09-03): the self-heal redrive must also rescue admitted
      -- off-frustum avatars (E5) — otherwise an admitted avatar whose parts stall
      -- can never be re-driven. Empty admit set = byte-identical to before.
      admitSet      <- readIORef avatarAdmitSetRef
      inflightSince <- readIORef (mcInflightSince mc)
      attempts      <- readTVarIO (mcAttempts mc)
      readyInvalid0 <- readIORef (mcReadyInvalid mc)
      let ledgerOK u = case Map.lookup u ledger0 of
                         Nothing        -> True
                         Just (_, next) -> frameCount >= next
          -- H: today's decision code over the snapshot Sets (the opt-out arm, byte for byte).
          decH s =
            let inFrustumOK u = rsFpN s == 0 || Set.member u (rsFp s)   -- FP-RELOCATE
                                             || Set.member u admitSet
                -- A mesh whose bytes are ALREADY staged is mid-flight through the render
                -- drain, not stalled — never re-drive it (that would double-fetch a mesh
                -- that is about to promote).
                -- M69: an evicted WARM handle remains in the engine's all-tier resolved
                -- snapshot, but it is not drawable. Treat the explicit demote-time
                -- invalidation exactly like an absent ready entry so the existing bounded
                -- re-drive lane can see it.
                isStalled u = (not (Set.member u (rsRes s))
                               || Set.member u readyInvalid0)
                           && not (Set.member u (rsStaged s))
                           && inFrustumOK u
                -- 'wanted' arrives distance-sorted from the caller, so each partition
                -- below remains nearest-first. Eviction invalidations go first: they
                -- need only the local WARM->HOT upload, while an ordinary unresolved
                -- entry can remain blocked by the atlas-pressure pump gate. Letting
                -- those entries consume the whole eight-item batch would starve every
                -- invalidated ready mesh precisely while the atlas is at its cliff.
                stalledH  = filter isStalled wanted
                eligibleH = [ u | u <- stalledH, ledgerOK u ]
                invalidEligible  = filter (`Set.member` readyInvalid0) eligibleH
                ordinaryEligible = filter (`Set.notMember` readyInvalid0) eligibleH
                candsH = take meshRedriveBatch (invalidEligible ++ ordinaryEligible)
            in RedriveDec
                 { rdStalled   = stalledH
                 , rdEligible  = eligibleH
                 , rdCands     = candsH
                   -- A claim with NO fetch clock is an orphan: 'fetchAndDispatch' stamps
                   -- 'mcInflightSince' on entry and clears it when the fetch sub-stage ends,
                   -- and 'releaseSlot' releases the claim on EVERY exit — so claimed-without-
                   -- a-clock across a whole sweep window means nothing is behind it. (The
                   -- microsecond tryClaim->stamp gap can false-positive; the cost is one
                   -- duplicate fetch, which the promote DUP-GUARD already handles by keeping
                   -- the old handle and releasing the new one.)
                 , rdOrphan    = [ u | u <- candsH, Set.member u (rsClaim s)
                                     , not (Map.member u inflightSince) ]
                 , rdUndrop    = [ u | u <- candsH, Set.member u (rsDrop s) ]
                 , rdExhausted = [ u | u <- candsH, Map.findWithDefault 0 u attempts >= 3 ]
                 , rdReup      = [ u | u <- candsH, Set.member u readyInvalid0 ]
                 , rdResolved  = \u -> Set.member u (rsRes s) }
          -- E: the same decisions, positional over the engine flag bytes (wanted order;
          -- bit0 resolved, bit1 claimed, bit2 staged, bit3 dropped, bit4 fp). Each cand
          -- carries its own byte, so no big Set is built; the ledger prune reads a small
          -- Set of the resolved cands + ledger keys (the only keys it is asked about).
          decE fl fpN =
            let nW = length wanted
                has b f = f .&. b /= (0 :: Word8)
                wf = zip wanted (BS.unpack (BS.take nW fl))
                isStalledF (u, f) = (not (has 1 f) || Set.member u readyInvalid0)
                                 && not (has 4 f)
                                 && (fpN == 0 || has 16 f || Set.member u admitSet)
                stalledF  = filter isStalledF wf
                eligibleF = [ p | p@(u, _) <- stalledF, ledgerOK u ]
                invalidF  = filter ((`Set.member` readyInvalid0) . fst) eligibleF
                ordinaryF = filter ((`Set.notMember` readyInvalid0) . fst) eligibleF
                candsF = take meshRedriveBatch (invalidF ++ ordinaryF)
                candsE = map fst candsF
                resSmall = Set.fromList
                  ([ u | (u, f) <- candsF, has 1 f ]
                   ++ [ u | (u, f) <- zip ledgerKeys (BS.unpack (BS.drop nW fl)), has 1 f ])
            in RedriveDec
                 { rdStalled   = map fst stalledF
                 , rdEligible  = map fst eligibleF
                 , rdCands     = candsE
                 , rdOrphan    = [ u | (u, f) <- candsF, has 2 f
                                     , not (Map.member u inflightSince) ]
                 , rdUndrop    = [ u | (u, f) <- candsF, has 8 f ]
                 , rdExhausted = [ u | u <- candsE, Map.findWithDefault 0 u attempts >= 3 ]
                 , rdReup      = [ u | u <- candsE, Set.member u readyInvalid0 ]
                 , rdResolved  = \u -> Set.member u resSmall }
          dec = case armSel of
                  Right (fl, fpN) -> decE fl fpN
                  Left s          -> decH s
          stalled      = rdStalled dec
          eligible     = rdEligible dec
          cands        = rdCands dec
          candSet      = Set.fromList cands
          orphanClaims = rdOrphan dec
          toUndrop     = rdUndrop dec
          exhausted    = rdExhausted dec
          reuploads    = rdReup dec
      unless (null cands) $ do
        -- (1) orphaned claims: release so the pump's inflight subtraction stops
        --     excluding them. Idempotent (erase of an absent key is a no-op).
        mapM_ (rendererMeshReleaseClaim . uuidBytes) orphanClaims
        -- (2) drop set: no per-uuid erase FFI exists, so snapshot / clear / re-mark
        --     the survivors. Bounded by the drop-set size, once per 30 frames.
        unless (null toUndrop) $ do
          droppedRaw <- rendererMeshSnapshotDropped
          rendererMeshClearDropped
          mapM_ rendererMeshMarkDropped
            [ b | b <- droppedRaw
                , maybe True (\u -> not (Set.member u candSet)) (uuidFromBytes b) ]
        -- (3) retry budget: a re-driven mesh starts fresh, or the pump's
        --     'isRetryableTransient' gate refuses it the moment it fails once more.
        unless (null exhausted) $ do
          atomically $ modifyTVar' (mcAttempts mc)
            (\am -> foldl' (flip Map.delete) am cands)
          modifyIORef' (mcRetryReady mc)
            (\rm -> foldl' (flip Map.delete) rm cands)
        -- (4) eviction invalidations: lookupMesh is the existing WARM->HOT upload
        --     request. WARM/IN_TRANSIT returns Nothing after requesting promotion;
        --     HOT returns Just and is the confirmation that lets us erase the ledger.
        --     Missing handles remain eligible for the ordinary fetch path below.
        -- PIN_RENDER: no worker sees mcReadyInvalid and buffer promotion stays on the
        -- render thread, matching the buffer-free PIN class.
        hotConfirmed <- filterM (fmap isJust . lookupMesh mc) reuploads
        unless (null hotConfirmed) $
          modifyIORef' (mcReadyInvalid mc)
            (\s -> foldl' (flip Set.delete) s hotConfirmed)
      readyInvalid1 <- readIORef (mcReadyInvalid mc)
      -- Ledger: charge every candidate, prune everything that has since resolved
      -- AND is not eviction-invalidated (so the map tracks the stalled population and
      -- cannot grow with the scene). An all-tier-resolved WARM handle must retain its
      -- backoff entry or the nearest eight failures would starve every later invalidation.
      -- STRICT on purpose (paused-scene heap growth, 2026-10-19): the ledger is only
      -- forced on a pass that finds something stalled, so a lazy write kept each
      -- pass's 'resolved' Set (one fresh ByteString per resolved UUID) alive behind
      -- the previous pass's thunk, growing the heap while the camera sat still.
      -- '$!' forces the map; the bangs stop each entry's lazy count holding the old map.
      let bump m u = let !c  = maybe 0 fst (Map.lookup u m) + 1
                         !nx = frameCount + meshRedriveBackoffFrames c
                     in Map.insert u (c, nx) m
          ledger1 = foldl' bump ledger0 cands
          -- [lane-HPSCENE RQM-L2 fused] `resolved` = the arm's own predicate (H: the
          -- snapshot Set; E: the small Set of resolved cands + ledger keys).
          ledgerPrune isRes l = Map.filterWithKey
            (\u _ -> not (isRes u
                           && not (Set.member u readyInvalid1))) l
          ledger2 = ledgerPrune (rdResolved dec) ledger1
      writeIORef meshRedriveLedgerRef $! ledger2
      (passes, healedTot) <- atomicModifyIORef' meshRedriveStatsRef
        (\(p, h) -> let p' = p + 1; h' = h + length cands in ((p', h'), (p', h')))
      -- Witness. Printed ONLY on a pass that found something stalled — an idle
      -- scene pays no IO at all, and a firing pass pays one line per 30 frames.
      unless (null stalled) $ do
        putStrLn $ "[MESHREDRIVE] f=" ++ show frameCount
          ++ " wanted=" ++ show (length wanted)
          ++ " stalled=" ++ show (length stalled)
          ++ " eligible=" ++ show (length eligible)
          ++ " healed=" ++ show (length cands)
          ++ " unclaim=" ++ show (length orphanClaims)
          ++ " undrop=" ++ show (length toUndrop)
          ++ " unexhaust=" ++ show (length exhausted)
          ++ " reupload=" ++ show (length reuploads)
          ++ " invalid=" ++ show (Set.size readyInvalid1)
          ++ " ledger=" ++ show (Map.size ledger2)
          ++ " cum=" ++ show passes ++ "p/" ++ show healedTot ++ "h"
        hFlush stdout
      -- [lane-HPSCENE RQM-L2 fused] ORACLE (gate legs only, default OFF): the H1 / E / H2
      -- sandwich of paper 46312FB2 sec 4 + Envy riders (ADB7BB66). O1 = the flag bytes (H's
      -- rebuilt from its Sets) + fpN; O2 = the 7 decision outputs. STABLE = H1 == H2 on O1
      -- (no worker moved a set inside the bracket); REAL = a STABLE pass with E /= H1.
      when oracle $ case (h1, h2, armSel) of
        (Just a1, Just a2, Right (fl, fpN)) -> do
          let nW  = length wanted
              inp = wanted ++ ledgerKeys
              fH1 = redriveFlagsOfH a1 nW inp
              fH2 = redriveFlagsOfH a2 nW inp
              stable = fH1 == fH2 && rsFpN a1 == rsFpN a2
              o1 = length (filter id (BS.zipWith (/=) fl fH1))
                   + (if fpN /= rsFpN a1 then 1 else 0)
              dH = decH a1
              ledgerOf d = ledgerPrune (rdResolved d) (foldl' bump ledger0 (rdCands d))
              o2 = length (filter not
                     [ rdStalled dH == rdStalled dec, rdCands dH == rdCands dec
                     , rdOrphan dH == rdOrphan dec, rdUndrop dH == rdUndrop dec
                     , rdExhausted dH == rdExhausted dec, rdReup dH == rdReup dec
                     , ledgerOf dH == ledgerOf dec ])
              cls :: String
              cls | null wanted      = "IDLE"
                  | not stable       = "RACE"
                  | o1 > 0 || o2 > 0 = "REAL"
                  | otherwise        = "EQ"
          putStrLn $ "[REDRIVE-ORACLE] f=" ++ show frameCount ++ " cls=" ++ cls
            ++ " o1neq=" ++ show o1 ++ " o2neq=" ++ show o2
            ++ " n=" ++ show nW ++ " fpN=" ++ show fpN
          hFlush stdout
        _ -> do
          putStrLn $ "[REDRIVE-ORACLE] f=" ++ show frameCount ++ " cls=REFUSED o1neq=0 o2neq=0 n="
            ++ show (length wanted) ++ " fpN=0"
          hFlush stdout
      pure cands

-- ============================================================================
-- [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's two arms (paper 46312FB2,
-- Envy READ ADB7BB66). PIN_RENDER: everything here runs on the render thread.
-- ============================================================================

-- | DEFAULT ON. @OPENGIRL_REDRIVE_FUSE=0@ = today's arm (four snapshot Sets + the fp mask).
{-# NOINLINE redriveFuseOn #-}
redriveFuseOn :: Bool
redriveFuseOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REDRIVE_FUSE"
  pure $! v /= Just "0"

-- | Oracle, __DEFAULT-OFF__ (gate legs only): H1 / E / H2 per pass + one @[REDRIVE-ORACLE]@ line.
{-# NOINLINE redriveFuseOracleOn #-}
redriveFuseOracleOn :: Bool
redriveFuseOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REDRIVE_FUSE_ORACLE"
  pure $! v == Just "1"

-- | Negative control, __DEFAULT-OFF__, acts only with the oracle on: clear bit0 (resolved)
-- of the FIRST input byte that has it, on the E arm.
{-# NOINLINE redriveFuseNegOn #-}
redriveFuseNegOn :: Bool
redriveFuseNegOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REDRIVE_FUSE_NEGCTL"
  pure $! v == Just "1"

{-# NOINLINE redriveFuseRefusedRef #-}
redriveFuseRefusedRef :: IORef Int
redriveFuseRefusedRef = unsafePerformIO (newIORef 0)

-- | The H arm's inputs: today's four snapshot Sets + the fp subset (lazy, as before).
data RedriveSnapH = RedriveSnapH
  { rsRes    :: Set.Set LLUUID
  , rsClaim  :: Set.Set LLUUID
  , rsStaged :: Set.Set LLUUID
  , rsDrop   :: Set.Set LLUUID
  , rsFp     :: Set.Set LLUUID
  , rsFpN    :: Int
  }

-- | One pass's decisions (either arm). 'rdResolved' is asked only about ledger keys + cands.
data RedriveDec = RedriveDec
  { rdStalled   :: [LLUUID]
  , rdEligible  :: [LLUUID]
  , rdCands     :: [LLUUID]
  , rdOrphan    :: [LLUUID]
  , rdUndrop    :: [LLUUID]
  , rdExhausted :: [LLUUID]
  , rdReup      :: [LLUUID]
  , rdResolved  :: LLUUID -> Bool
  }

-- | H: today's four snapshot crossings + the fp mask, verbatim and in today's order.
redriveSnapH :: [LLUUID] -> IO RedriveSnapH
redriveSnapH wanted = do
  resolved  <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotResolved
  claimSet  <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotInFlight
  stagedSet <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshStagingSnapshotUuids
  dropped   <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotDropped
  -- FP-RELOCATE rung 1 — BLOCKER B, the redrive half of the same load gate.
  -- ONE batched crossing over this redrive's own 'wanted' list; 'frustumSet' is the
  -- in-fp SUBSET of it and 'fpGlobalN' is the global size (see 'requestMeshesPump').
  (fpGlobalN, frustumSet) <-
    if FS.fpRelocateOn
      then FS.fpEngineMaskSubset wanted
      else do { s <- readIORef frustumResidentSetRef; pure (Set.size s, s) }
  pure (RedriveSnapH resolved claimSet stagedSet dropped frustumSet fpGlobalN)

-- | E: ONE engine call over @wanted ++ ledgerKeys@ -> (one flag byte per input, fp size).
-- fp bits are computed for the @wanted@ prefix only. 'Nothing' = the engine refused.
redriveFlagsE :: [LLUUID] -> [LLUUID] -> IO (Maybe (BS.ByteString, Int))
redriveFlagsE wanted ledgerKeys = do
  let input = wanted ++ ledgerKeys
      !n    = length input
      !nFp  = length wanted
      flat  = BS.concat (map uuidBytes input)   -- 16N, the flushTouches idiom
  BS.useAsCStringLen flat $ \(ip, _) ->
    allocaBytes (max 1 n) $ \out ->
      alloca $ \pF -> do
        r <- c_mesh_redrive_flags (castPtr ip) (fromIntegral n) (fromIntegral nFp) out pF
        if r == 0xFFFFFFFF
          then pure Nothing
          else do
            fl  <- BS.packCStringLen (castPtr out, n)
            fpN <- peek pF
            pure (Just (fl, fromIntegral (fpN :: Word32)))

-- | NEG: clear bit0 of the first byte that has it (no-op when none does).
redriveNegClear :: BS.ByteString -> BS.ByteString
redriveNegClear fl = case BS.findIndex (\f -> f .&. 1 /= 0) fl of
  Nothing -> fl
  Just i  -> BS.concat [BS.take i fl, BS.singleton (BS.index fl i .&. 0xFE), BS.drop (i + 1) fl]

-- | Oracle only: H's flag bytes rebuilt from its Sets, in the E layout (fp for i < nW only).
redriveFlagsOfH :: RedriveSnapH -> Int -> [LLUUID] -> BS.ByteString
redriveFlagsOfH s nW input = BS.pack (zipWith one [0 :: Int ..] input)
  where
    one i u = (if Set.member u (rsRes s) then 1 else 0)
          .|. (if Set.member u (rsClaim s) then 2 else 0)
          .|. (if Set.member u (rsStaged s) then 4 else 0)
          .|. (if Set.member u (rsDrop s) then 8 else 0)
          .|. (if i < nW && Set.member u (rsFp s) then 16 else 0)

-- | Number of persistent mesh-fetch workers = the Linden server-imposed
-- concurrent-mesh-download ceiling. The pool size IS the concurrency limit (no
-- @maxConcurrent - active@ arithmetic) — exactly this many fetches stay in
-- flight continuously while the needed-queue is non-empty.
meshFetchWorkers :: Int
meshFetchWorkers = 8

-- C4 cache-migration: decodeBacklogCap RETIRED (dead CAF) — it bounded the deleted
-- CEDecoded worker-decode backlog (the STM mcDecodedBacklog gate). C3 replaced the
-- backpressure with the engine staging-queue byte+depth caps; C4 deleted the last
-- CEDecoded writer + the mcDecodedBacklog TVar. No remaining reader.

-- task #20 round-4 (2026-06-13): cap the raw CEAsset bytes held in mcEntries. At a crowd
-- cold-load the device atlas pegs and capacity-PARKED CEAsset entries (full raw .mesh
-- downloads, off-heap but reachable -> performMajorGC CANNOT free) accumulate UNBOUNDED to
-- ~21GB until the atlas drains -- the cold-load memory PEAK (the C1 fix excludes them from
-- the decode-backlog gate so the 8 workers keep fetching+parking). requestMeshesPump gates
-- NEW fetches when total CEAsset bytes exceed this budget; the parked entries drain as the
-- atlas frees, reopening fetches (self-regulating, no deadlock). DEFAULT-ON ~1GB; opt-out
-- OPENGIRL_MESH_PARK_BUDGET_MB=0.
{-# NOINLINE meshParkBudgetBytes #-}
meshParkBudgetBytes :: Int
meshParkBudgetBytes = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_MESH_PARK_BUDGET_MB"
  pure $! case mv >>= (\s -> case reads s of [(n,"")] -> Just (n :: Int); _ -> Nothing) of
    Just n | n >= 0 -> n * 1024 * 1024
    _              -> 1024 * 1024 * 1024   -- default 1 GB (ON)

-- | STAGE 7: route NON-rigged mesh decode into the C++ engine
-- ('mesh_buffers_create_from_asset') so the decoded vertex data is materialized
-- straight into GPU buffers and NEVER allocated on the GHC heap (the -xn sweep-lag
-- RSS bloat). The worker parks raw bytes as CEAsset; snapshotMeshCache decodes them
-- on the render thread. Rigged meshes keep the Haskell decode in this cutover.
-- Env OPENGIRL_ENGINE_MESH_DECODE. DEFAULT-ON (yeuph 2026-06-05 baseline —
-- validated: off-heap rigged decode, fastest-load; =0 to opt out → Haskell decode).
{-# NOINLINE engineMeshDecodeEnabled #-}
engineMeshDecodeEnabled :: Bool
engineMeshDecodeEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_ENGINE_MESH_DECODE"
  pure $! mv /= Just "0"

-- | M84 Step 3 ships default-ON.  Only the exact documented opt-outs disable
-- worker preparation; the control then retains the old raw-byte/render-decode
-- span without changing any other queue or renderer behavior.
{-# NOINLINE meshCreateAsyncEnabled #-}
meshCreateAsyncEnabled :: Bool
meshCreateAsyncEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_MESH_CREATE_ASYNC_DECODE"
  pure $! maybe True (\v -> map toLower v `notElem` ["0", "false"]) mv

{-# NOINLINE meshCreateBlobAuditEnabled #-}
meshCreateBlobAuditEnabled :: Bool
meshCreateBlobAuditEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_MESH_CREATE_BLOB_AUDIT"
  pure $! mv == Just "1"

{-# NOINLINE meshCreateBlobSabotageEnabled #-}
meshCreateBlobSabotageEnabled :: Bool
meshCreateBlobSabotageEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_MESH_CREATE_BLOB_SABOTAGE"
  pure $! mv == Just "1"

{-# NOINLINE meshCreateAsyncStatsEnabled #-}
meshCreateAsyncStatsEnabled :: Bool
meshCreateAsyncStatsEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_MESH_CREATE_ASYNC_STATS"
  pure $! mv == Just "1" || meshCreateBlobAuditEnabled || meshCreateBlobSabotageEnabled

-- PIN_SOLE_FORCER(initial-mesh-payload): exactly two simultaneous CPU decodes
-- across warm, live, and replay producers.  Queue backpressure is deliberately
-- outside this semaphore so a full queue cannot occupy a decode permit.
{-# NOINLINE meshCreateDecodeSem #-}
meshCreateDecodeSem :: QSem
meshCreateDecodeSem = unsafePerformIO (newQSem 2)

{-# NOINLINE meshCreateAuditTerminalEmittedRef #-}
meshCreateAuditTerminalEmittedRef :: IORef Bool
meshCreateAuditTerminalEmittedRef = unsafePerformIO (newIORef False)

meshPayloadRawEngine, meshPayloadRawHaskell, meshPayloadCpuBlob :: Word8
meshPayloadRawEngine  = 0
meshPayloadRawHaskell = 1
meshPayloadCpuBlob    = 2

-- FREE reader/audit terminal.  The ownership triple is one mutex-consistent
-- snapshot; cumulative uptake counters deliberately remain a separate POD.
-- A later non-empty drain resets the one-shot latch, so startup quiescence
-- cannot suppress the post-load proof line.
emitMeshCreateAsyncTerminal :: MeshCache -> IO ()
emitMeshCreateAsyncTerminal mc = when meshCreateAsyncStatsEnabled $ do
  emitted <- readIORef meshCreateAuditTerminalEmittedRef
  unless emitted $
    alloca $ \statsP -> alloca $ \ownersP -> do
      c_mesh_create_async_stats statsP
      ownerOk <- c_mesh_staging_ownership_snapshot ownersP
      stats <- peek statsP
      owners <- peek ownersP
      downloads <- readTVarIO (mcDownloads mc)
      let quiescent = ownerOk /= 0
                   && msoQueuedOwners owners == 0
                   && msoOutstandingOwners owners == 0
                   && msoRetainedBytes owners == 0
                   && downloads == 0
      when quiescent $ do
        putStrLn $ unwords
          [ "[MESHASYNC-STATS]"
          , "feature=" ++ if meshCreateAsyncEnabled then "1" else "0"
          , "sabotage=" ++ if meshCreateBlobSabotageEnabled then "1" else "0"
          , "preparedOk=" ++ show (mcasPreparedOk stats)
          , "preparedFail=" ++ show (mcasPreparedFail stats)
          , "queuedOk=" ++ show (mcasQueuedOk stats)
          , "queuedFail=" ++ show (mcasQueuedFail stats)
          , "fallbackRaw=" ++ show (mcasFallbackRaw stats)
          , "rawHaskell=" ++ show (mcasRawHaskell stats)
          , "rawEngineApply=" ++ show (mcasRawEngineApply stats)
          , "blobBytes=" ++ show (mcasBlobBytes stats)
          , "applyAttempts=" ++ show (mcasApplyAttempts stats)
          , "validatedOkUnique=" ++ show (mcasValidatedOk stats)
          , "validatedFailUnique=" ++ show (mcasValidatedFail stats)
          , "hashMismatchUnique=" ++ show (mcasHashMismatch stats)
          , "uploadAttempts=" ++ show (mcasUploadAttempts stats)
          , "uploadOk=" ++ show (mcasUploadOk stats)
          , "capacityRetry=" ++ show (mcasCapacityRetry stats)
          , "geometryCount=" ++ show (mcasGeometryCount stats)
          , "geometryXorLo=" ++ show (mcasGeometryXorLo stats)
          , "geometryXorHi=" ++ show (mcasGeometryXorHi stats)
          , "geometrySumLo=" ++ show (mcasGeometrySumLo stats)
          , "geometrySumHi=" ++ show (mcasGeometrySumHi stats)
          , "queuedOwners=" ++ show (msoQueuedOwners owners)
          , "outstandingOwners=" ++ show (msoOutstandingOwners owners)
          , "retainedBytes=" ++ show (msoRetainedBytes owners)
          , "activeDownloads=" ++ show downloads
          , "ownershipQuiescent=1"
          ]
        hFlush stdout
        writeIORef meshCreateAuditTerminalEmittedRef True

-- | [MeshFail] capacity-retry (2026-06-10, THE brick-wall root cause): an engine
-- CEAsset decode that fails because Renderer_CreateBuffer hit a FULL vertex/index
-- atlas was previously marked CEFailed-terminal (attempts stamped at max) — the
-- mesh NEVER rendered for the rest of the session, its textures were never
-- demanded, and the object simply did not exist in our scene (Mystic Harbor brick
-- wall, 41-84 meshes/session in [TAM-WARM-LRU] Fail). Capacity is TRANSIENT
-- (Tier-2 reactive eviction frees atlas space on exactly these full events), so
-- such entries now STAY CEAsset and re-try every 'meshCapacityRetryFrames'
-- frames; only parse-class failures remain terminal. Map: uuid → last attempt
-- frame. Cleared on TP (clearMeshCache).
{-# NOINLINE meshCapacityRetryRef #-}
meshCapacityRetryRef :: IORef (Map.Map LLUUID Word64)
meshCapacityRetryRef = unsafePerformIO (newIORef Map.empty)

-- | [MESHDROP] running count of meshes discarded by the SILENT
-- 'promoteDecodedToGPU'-returned-Nothing path (see the emit site in the staging drain).
-- Session-cumulative; never reset, so the printed 'total=' is directly comparable across
-- a whole log without joining anything.
{-# NOINLINE meshDropCountRef #-}
meshDropCountRef :: IORef Int
meshDropCountRef = unsafePerformIO (newIORef 0)

-- | [MESHHSREAD] the meshes read by the Haskell reader on the render thread because the
-- engine's header probe did not take them. Render thread only (the staging drain).
{-# NOINLINE meshHaskellReadSeenRef #-}
meshHaskellReadSeenRef :: IORef (Set.Set LLUUID)
meshHaskellReadSeenRef = unsafePerformIO (newIORef Set.empty)

-- | One line for each such mesh, the first time it happens in a session; a mesh that is tried
-- again says nothing new. Until now the only witness was the count in the [Stage7] line, and
-- that line shows good reads on every 60th frame only, so a mesh read this way could pass
-- unseen. Silent under OPENGIRL_ENGINE_MESH_DECODE=0, where every mesh is read this way.
noteMeshHaskellRead :: LLUUID -> Int -> Double -> Bool -> IO ()
noteMeshHaskellRead u nBytes t0 ok = when engineMeshDecodeEnabled $ do
  seen <- readIORef meshHaskellReadSeenRef
  unless (Set.member u seen) $ do
    t1 <- getMonotonicTime
    let !seen' = Set.insert u seen
    writeIORef meshHaskellReadSeenRef seen'
    putStrLn $ "[MESHHSREAD] uuid=" ++ take 8 (uuidToString u)
            ++ " bytes=" ++ show nBytes
            ++ " ok=" ++ (if ok then "1" else "0")
            ++ " ms=" ++ show (round ((t1 - t0) * 1000) :: Int)
            ++ " total=" ++ show (Set.size seen')
    hFlush stdout

meshCapacityRetryFrames :: Word64
meshCapacityRetryFrames = 120

-- | Per-frame wall-clock budget (SECONDS) for the render-thread mesh staging drain
-- in 'snapshotMeshCache'. @OPENGIRL_MESHDRAIN_BUDGET_MS@, default *50 ms*.
--
-- Ships DEFAULT-ON and the env var is an opt-OUT (@=0@ restores the old unbounded
-- drain), per the CLAUDE.md rule that a working feature is never hidden behind a
-- flag that defaults off.
--
-- Why 50 ms: measured at the TestVenue club, 74 av, settled, master defaults —
-- @totalMs@ p50 = 52 ms, p99 = 271 ms, **p99.9 = 973 ms**, and the two worst frames
-- were 973 ms / 1048 ms with @meshSnapMs@ = 831 / 778 of it. The GC on those same
-- frames was 21 / 18 ms. So the 0.1 % low was this drain, not the GC pause class.
-- A 50 ms budget puts the drain at roughly one median frame, so a burst costs a
-- doubled frame rather than a twenty-fold one.
--
-- The budget bounds work STARTED, not work finished: an item already begun runs to
-- completion, so the true worst case is 50 ms + one mesh decode. Deferred items are
-- requeued through the existing capacity-park path, keeping their bytes counted and
-- their generation intact, and re-drain next frame in nearest-first order.
{-# NOINLINE meshDrainBudgetSec #-}
meshDrainBudgetSec :: Double
meshDrainBudgetSec = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MESHDRAIN_BUDGET_MS"
  let ms = case v of
             Just s | [(n, _)] <- reads s, n >= (0 :: Double) -> n
             _                                                -> 50
  putStrLn $ "[MeshDrain] per-frame staging-drain budget = " ++ show ms ++ " ms"
    ++ (if ms <= 0
          then " (DISABLED -- unbounded drain; this is the 973ms-frame behaviour)"
          else " (OPENGIRL_MESHDRAIN_BUDGET_MS=0 to disable)")
  pure (ms / 1000)

-- ============================================================
-- CI-2 GENMEMO — generation-memoized snapshot early-out
-- ============================================================

-- | @OPENGIRL_GENMEMO@ — DEFAULT-ON opt-OUT (@=0@ restores always-run, i.e. the
-- byte-identical pre-CI-2 behaviour) for the generation-memoized early-outs in
-- 'snapshotMeshCache' (here) and in the engine face-data feed (OpenGirl.hs).
--
-- Ships on, per the CLAUDE.md rule that a working feature is never gated off.
-- The @=0@ arm exists as the A\/B NEGCTL, not as a safety hatch: with the memo
-- disabled both consumers re-derive the same answer at full cost, so the arm
-- difference is pure time, never state.
{-# NOINLINE genMemoEnabled #-}
genMemoEnabled :: Bool
genMemoEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_GENMEMO"
  let on = v /= Just "0"
  putStrLn $ "[GENMEMO] generation-memoized snapshot/facedata early-out = "
    ++ (if on then "ON (OPENGIRL_GENMEMO=0 to disable)"
              else "OFF (NEGCTL -- always-run, pre-CI-2 behaviour)")
  pure on

-- | CI-2 GENMEMO: the engine mesh-inventory generation observed by the last FULL
-- 'snapshotMeshCache' walk. Sentinel 'maxBound' => the first call always walks
-- (the live generation starts at 0 and is bounded by the process lifetime, so it
-- cannot alias the sentinel in any realistic run).
--
-- THREADING. Plain 'IORef', no atomicity — which is only correct because
-- 'snapshotMeshCache' is render-thread-only. That is a PRE-EXISTING invariant
-- this memo inherits rather than introduces: the staging drain inside the same
-- function decodes and REGISTERS handles into the engine map, and its own
-- haddock relies on being unable to interleave with 'clearMeshCache' "on the
-- same thread". Every caller in the tree is inside the frame body — the main
-- draw path, the two [MESH-CENSUS]/perf gauges in "Viewer.Frame.PerfTrace", the
-- Ctrl+Shift+O oracle dump, and the two diagnostic snapshots in OpenGirl —
-- so the two refs below have exactly one writer.
--
-- Several of those callers run in the SAME frame as the main one and will now
-- get a memo hit off its walk (or vice versa). That is sound for the same reason
-- the memo is: equal generation means equal projection, so which of them did the
-- walk cannot matter. The @distMap@ argument they differ on only orders the
-- DRAIN, which sits above the memo and still runs on every call.
--
-- (Same ownership 'meshCapacityRetryRef' has.)
{-# NOINLINE snapMemoGenRef #-}
snapMemoGenRef :: IORef Word64
snapMemoGenRef = unsafePerformIO (newIORef maxBound)

-- | CI-2 GENMEMO: the Map returned by the last FULL 'snapshotMeshCache' walk,
-- replayed verbatim on a memo hit.
--
-- SOUNDNESS. The returned Map is exactly the projection
-- @{uuid in g_mesh_by_uuid : tier == HOT} -> handle ptr@ — the SAME projection
-- @engine_refeed_meshes_own@ walks, and the same one 'c_mesh_inventory_gen' is
-- documented to cover. So an unchanged generation means that projection is
-- byte-identical and the previous Map IS the current answer, by construction of
-- the generation, not by inference about workload.
--
-- The narrowed\/suppressed bump sites do not weaken this: a non-HOT erase, a
-- pre-register create, an @IN_TRANSIT->WARM@ revert and a demote of a handle
-- that never entered @g_mesh_by_uuid@ are all invisible to a projection that
-- filters on @tier == HOT@ and on membership of that map.
{-# NOINLINE snapMemoMapRef #-}
snapMemoMapRef :: IORef (Map.Map LLUUID MeshBuffersH)
snapMemoMapRef = unsafePerformIO (newIORef Map.empty)

-- | CI-2 GENMEMO witness counters for the @[GENMEMO]@ line: (memo hits, full
-- walks). Cumulative for the process; the census print reads and does not reset,
-- so any two samples give the rate over the window between them.
{-# NOINLINE snapMemoStatsRef #-}
snapMemoStatsRef :: IORef (Word64, Word64)
snapMemoStatsRef = unsafePerformIO (newIORef (0, 0))

{-# INLINE genMemoSnapStats #-}
-- | CI-2 GENMEMO: @(snapSkipN, snapRunN, genLast)@ for the @[GENMEMO]@ witness
-- line. Read-only, O(1), allocates one tuple.
genMemoSnapStats :: IO (Word64, Word64, Word64)
genMemoSnapStats = do
  (sk, rn) <- readIORef snapMemoStatsRef
  g        <- readIORef snapMemoGenRef
  pure (sk, rn, g)

-- | Outcome of one engine CEAsset decode attempt.
--
-- MESH RE-DRIVE part 3 (2026-08-16), terminal narrowing: 'AssetSoftFail' is the new
-- middle class between 'AssetTerminal' (permanent, straight into the C++ DROP set with
-- ZERO fetch retries) and 'AssetDefer' (bytes requeued, same bytes re-drained later).
-- A soft fail FREES the bytes (so it is never a re-DECODE storm — the same bytes are
-- not retried) and bumps 'mcAttempts' by ONE, dropping only when the normal 3-attempt
-- budget is exhausted. It buys a genuinely-unclassified decode failure the same three
-- re-FETCHes a transient HTTP failure already gets.
--
-- Which reasons earn it: 'engine/mesh_decode.cpp:890' documents 10/11/12/13
-- (header / skin / no-decodable-LOD / merge-guard-overflow) as "all terminal classes"
-- — those stay 'AssetTerminal'. Reason 2 is atlas capacity and already had its own
-- requeue+backoff. Reasons 1 (stage unset ⇒ UNCLASSIFIED, e.g. a truncated body) and 3
-- ('mesh_buffers_create_impl' returned null AFTER both GPU buffers allocated fine ⇒ a
-- struct-alloc/resource-state failure) are nowhere documented as terminal, and before
-- this change a single one of them killed the mesh for the whole session.
data AssetDecodeOutcome
  = AssetOk !MeshBuffersH
  | AssetTerminal   -- ^ documented-terminal: DROP now, no retries
  | AssetSoftFail   -- ^ undocumented failure: bytes freed, ONE attempt charged
  | AssetDefer      -- ^ bytes requeued, re-drained later

-- ('meshDecodeReasonIsTerminal' — the documented-terminal reason set — lives in
-- "Viewer.RetryBudget" with the other pure retry-budget rules, and is re-exported
-- from this module.)

-- | OPENGIRL_GPU_SKIN_SPLIT: split the baked (restW × invBind) palette into a
-- per-AVATAR restW-only palette (binding 7) + a per-MESH invBind159 SSBO (binding
-- 10); the GPU multiplies them. Kills palMs + the joint-overflow "big shoe".
-- DEFAULT OFF (2026-06-12 regression park): split-retained caused SUSTAINED
-- avatar mutation across TPs — 3 same-evening fixes (FIF invBind mirror,
-- per-MESH 512k capacity, leak-at-TP) did NOT kill it; task #18 owns the
-- re-land with TP hardening + an automated repro. The split's wins are real
-- (pre-pass 11.9k→53 bakes/frame, joint pool 8.4k/1M) — re-enable with =1
-- for repro work only until #18 closes. The env token set MUST match the
-- engine's three C++ parsers.
{-# NOINLINE gpuSkinSplitEnabled #-}
gpuSkinSplitEnabled :: Bool
gpuSkinSplitEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_GPU_SKIN_SPLIT"
  pure $! mv /= Just "0"   -- DEFAULT ON (2026-06-20, yeuph-approved flip: +23% measured, palMgr leak sidestepped); opt-out with =0. #18 TP-mutation = engine-side clean (invBind mirror), live-verified on a spaceship+FSI TP circuit.

-- | One persistent fetch+decode worker. Forever: atomically pull-and-claim the
-- nearest needed UUID (blocking on an empty queue), fetch its bytes, then decode
-- it INLINE (see 'fetchAndDispatch' — inline decode is the backpressure that
-- bounds the pipeline to the worker count), and loop. The 8 workers give ≤8
-- concurrent fetches AND ≤8 concurrent decodes, continuously, with no per-frame
-- idle and no unbounded thread/RAM growth. NOTE: this is mesh *download*+decode,
-- NOT scene resolution — the no-forkIO-for-scene-resolve tripwire does not apply.
foreign import ccall safe "engine_shadow_demand_wait_pop"
  c_engine_shadow_demand_wait_pop :: Ptr Word8 -> Ptr Word64 -> IO Int32
foreign import ccall unsafe "engine_shadow_demand_epoch"
  c_engine_shadow_demand_epoch :: IO Word64
foreign import ccall unsafe "engine_shadow_demand_rearm_if_current"
  c_engine_shadow_demand_rearm_if_current :: Ptr Word8 -> Word64 -> IO ()
foreign import ccall unsafe "engine_shadow_demand_active"
  c_engine_shadow_demand_active :: Ptr Word8 -> Word64 -> IO Int32
foreign import ccall unsafe "engine_shadow_demand_rearm_after"
  c_engine_shadow_demand_rearm_after :: Ptr Word8 -> Word64 -> Word32 -> IO ()
foreign import ccall unsafe "engine_shadow_demand_clear"
  c_engine_shadow_demand_clear :: IO ()
foreign import ccall unsafe "engine_shadow_demand_start"
  c_engine_shadow_demand_start :: IO ()
foreign import ccall unsafe "engine_shadow_demand_stop"
  c_engine_shadow_demand_stop :: IO ()

-- One blocked safe-FFI waiter, not a render-frame poll or scene walk. The
-- engine publishes UUIDs only on native missing-asset transitions.
shadowDemandWaiter :: MeshCache -> IO ()
shadowDemandWaiter mc = loop where
 loop = do
  stopped <- readTVarIO (mcShadowWaiterStop mc)
  unless stopped $ allocaBytes 16 $ \out -> alloca $ \outEpoch -> do
    before <- readIORef (mcGeneration mc)
    ok <- c_engine_shadow_demand_wait_pop out outEpoch
    when (ok == 1) $ do
      epoch <- peek outEpoch
      after <- readIORef (mcGeneration mc)
      if before /= after
        then c_engine_shadow_demand_rearm_if_current out epoch
        else do
          bytes <- BS.packCStringLen (castPtr out,16)
          case uuidFromBytes bytes of
            Nothing -> pure ()
            Just uuid -> atomically $ do
              stopping <- readTVar (mcShadowWaiterStop mc)
              unless stopping $ do
                q <- readTVar (mcShadowNeededQueue mc)
                if length q >= 2048
                  then retry
                  else QF.writeQueue (mcShadowNeededQueue mc) (q ++ [(epoch,uuid)])
    loop

-- Normal logout owns this join before rendererShutdown/DLL teardown. Region clear
-- only changes epoch; it does not stop the process waiter.
stopShadowDemandWaiter :: MeshCache -> IO ()
stopShadowDemandWaiter mc = when (mcShadowWaiterEnabled mc) $ do
  atomically $ writeTVar (mcShadowWaiterStop mc) True
  c_engine_shadow_demand_stop
  takeMVar (mcShadowWaiterDone mc)

meshFetchWorker :: MeshCache -> IO ()
meshFetchWorker mc = forever $ do
  -- Per-iteration guard: an unexpected exception must not kill the worker — the
  -- pool must stay at full strength for the whole session.
  _ <- try runOne :: IO (Either SomeException ())
  pure ()
 where
  runOne = do
    mu <- atomically pullNext
    case mu of
      Nothing   -> pure ()              -- empty queue head; loop
      Just (uuid,shadowEpoch) -> do
        currentShadow <- case shadowEpoch of
          Nothing -> pure True
          Just e -> (==1) <$> BS.useAsCString (uuidBytes uuid)
            (\p -> c_engine_shadow_demand_active (castPtr p) e)
        when currentShadow $ do
          -- C4 cache-migration: the worker fetch de-dup CLAIM moved OFF the mcEntries
          -- CEDownloading shadow onto the engine g_mesh_claimed set (mirror C1's
          -- rendererTextureTryClaim). try_claim returns False iff another worker already
          -- holds it → drop (the render filter already excluded resolved/inflight/dropped
          -- before publishing, so a claimed-or-done uuid rarely reaches here). On a WON
          -- claim, guard the claim→fetch gap with `onException releaseClaim` so a throw
          -- before fetchAndDispatch's own `finally` arms can never leak the engine claim;
          -- fetchAndDispatch's finally releases on its normal/exception exit (idempotent
          -- double-release — erase of an absent key is a no-op).
          attemptsBefore <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (mcAttempts mc)
          readyMap <- readIORef (mcRetryReady mc)
          now <- getMonotonicTime
          let delayMs = max 0 (ceiling (1000 * (Map.findWithDefault 0 uuid readyMap - now)))
              schedule e ms = BS.useAsCString (uuidBytes uuid) $ \p ->
                c_engine_shadow_demand_rearm_after (castPtr p) e (fromIntegral (min 30000 ms))
          if isJust shadowEpoch && attemptsBefore >= (3 :: Int)
            then pure () -- terminal DROP remains unresolved in native census
            else if isJust shadowEpoch && delayMs > 0
              then maybe (pure ()) (\e -> schedule e delayMs) shadowEpoch
              else do
                ok <- rendererMeshTryClaim (uuidBytes uuid)
                if not ok
                  then maybe (pure ()) (\e -> schedule e 5000) shadowEpoch
                  else (`onException` rendererMeshReleaseClaim (uuidBytes uuid)) $ do
                    atomically $ modifyTVar' (mcDownloads mc) (+1)
                    fetchAndDispatch mc uuid
                    -- Only a newly failed shadow fetch is rearmed. A successful
                    -- stage remains outstanding until native registration clears it.
                    attemptsAfter <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (mcAttempts mc)
                    when (attemptsAfter > attemptsBefore && attemptsAfter < (3 :: Int)) $
                      case shadowEpoch of
                        Nothing -> pure ()
                        Just e -> do
                          readyNow <- readIORef (mcRetryReady mc)
                          nowAfter <- getMonotonicTime
                          let waitMs = max 0 (ceiling (1000 * (Map.findWithDefault 0 uuid readyNow - nowAfter)))
                          schedule e waitMs
  -- C4: pullNext just pops the queue HEAD (no mcEntries CEDownloading write — the
  -- claim is the engine atomic in runOne). 'retry' blocks the worker (zero CPU) until
  -- the next queue publish. The pump's engine-authoritative filter only queues
  -- genuinely-needed (not resolved/inflight/dropped) uuids, so the popped head is
  -- normally claimable; the rare race (a just-published uuid another worker grabbed)
  -- is caught by the try_claim False return.
  pullNext = do
    q <- readTVar (mcNeededQueue mc)
    case q of
      (u:rest) -> do
        writeTVar (mcNeededQueue mc) rest
        pure (Just (u,Nothing))
      [] -> do
        shadow <- readTVar (mcShadowNeededQueue mc)
        case shadow of
          [] -> retry
          ((epoch,u):rest) -> do
            writeTVar (mcShadowNeededQueue mc) rest
            pure (Just (u,Just epoch))

-- | Fetch one mesh's bytes (blocking the calling worker = one in-flight slot),
-- then dispatch its decode to the QSem-32 pool via forkIO so the worker resumes
-- fetching immediately. Generation-guarded end to end: a teleport bumps
-- 'mcGeneration' (and 'clearMeshCache' empties the queue), so stale-generation
-- results are dropped before decode and before commit. Fetched bytes are
-- off-heap (httpResponseToOffHeapBS / readFileOffHeap), so bytes parked awaiting
-- a decode slot add no GHC-heap / GC pressure.
emitMeshFetchEvent :: MeshCache -> String -> LLUUID -> String -> Int -> IO ()
emitMeshFetchEvent mc event uuid source byteCount = do
  frame <- readIORef (mcFetchFrame mc)
  population <- readIORef (mcAvatarPopulation mc)
  attempts <- atomically $
    Map.findWithDefault 0 uuid <$> readTVar (mcAttempts mc)
  NetCapture.captureMeshFetchEvent event (uuidToString uuid) frame population
    (attempts + 1) source byteCount

meshFetchFailureEvent :: SomeException -> String
meshFetchFailureEvent e
  | "timeout" `isInfixOf` map toLower (show e) = "timed_out"
  | otherwise = "failed"

fetchAndDispatch :: MeshCache -> LLUUID -> IO ()
fetchAndDispatch mc uuid = (`finally` releaseSlot) $ do
  cap <- readIORef (mcGetMeshCap mc)
  spawnGen <- readIORef (mcGeneration mc)
  now <- getMonotonicTime
  -- C4: the pipeline slot +1 was taken in runOne (paired 1:1 with releaseSlot's -1
  -- below — the C1 texFetchWorker pattern); the engine claim was won in runOne too.
  modifyIORef' (mcInflightSince mc) (Map.insert uuid now)
  result <- try (fetchMeshDataObserved mc cap uuid)
    :: IO (Either SomeException (String, BS.ByteString))
  -- Fetch sub-stage over: stop this UUID's fetch-timeout clock so a slow DECODE
  -- is never reaped as a hung fetch. The worker stays pipeline-occupied (the
  -- mcDownloads decrement is at the very end) through decode.
  modifyIORef' (mcInflightSince mc) (Map.delete uuid)
  curGen <- readIORef (mcGeneration mc)
  when (curGen == spawnGen) $ case result of
    Left e  -> do
      emitMeshFetchEvent mc (meshFetchFailureEvent e) uuid "unknown" 0
      handleFetchFailure mc uuid (show e)
    Right (source, meshData) -> do
      emitMeshFetchEvent mc "reply_received" uuid source (BS.length meshData)
      -- CRITICAL BACKPRESSURE: decode INLINE on this worker, NOT via forkIO. The
      -- worker blocks here for the full decode, so it cannot fetch the next mesh
      -- until this one is decoded — bounding the in-flight pipeline to the 8
      -- workers. The earlier forkIO-per-decode design let 8 fast fetchers (disk-
      -- cache hits ~10ms) spawn UNBOUNDED decode threads that piled up (107
      -- threads, ~9GB RAM), thrashed GC, and starved the single-threaded render
      -- thread → 0.4 fps. Inline decode = effective decode concurrency == worker
      -- count (8), the right gentle ceiling on this CPU-bound box (BoxName proved 32
      -- oversubscribes 12 cores; decode IS the contended stage, not fetch).
      -- C3 cache-migration (the [MIP-BLIT] cold-load AV-KILL core): the worker NO
      -- LONGER writes the heavy lazy CEAsset / CEDecoded into the shared mcEntries
      -- TVar (the cross-HEC -xn-blackholing AV driver). It pushes a COPY of the raw
      -- fetched bytes into the engine C++ STAGING QUEUE; the render thread drains,
      -- decodes (engine C++ for parseable, Haskell-on-render for the rare rg==-1),
      -- and writes CEReady. So the per-frame `entries deepseq` only ever walks
      -- spine/primitive entries — the heavy-payload force that raced a worker is gone.
      --
      -- BACKPRESSURE: the STM mcDecodedBacklog gate + the CEAsset park-write are
      -- REPLACED by the bounded push. The engine enforces the byte cap (1GB) + depth
      -- cap (4096); push returns 0 when full and the worker threadDelay()s + retries
      -- (it never re-fetches while the queue is full — mirrors the texture pump pause).
      -- This preserves the task#20 OOM ceiling WITHOUT the shared-TVar backlog gate.
      --
      -- CLASSIFY: the header-only rigged probe (no decompress, safe off the render
      -- thread) discriminates engine-decodable (rg==0 non-rigged / rg==1 rigged) from
      -- unparseable (rg==-1). With OPENGIRL_ENGINE_MESH_DECODE=0 (opt-out) ALL bytes
      -- are flagged unparseable so the render runs the Haskell decode for everything
      -- (still off the shared TVar — the AV cure holds in both configs).
      rg <- if not engineMeshDecodeEnabled then pure (-1) else
              BS.useAsCStringLen meshData $ \(p, l) ->
                c_mesh_asset_is_rigged (castPtr p) (fromIntegral l)
      let unparseable = if rg == 0 || rg == 1 then 0 else 1  -- 1 => Haskell-decode on render
      -- PIN_SOLE_FORCER(initial-mesh-payload): CPU decode happens inline on this
      -- existing fetch worker; no new forkIO or unbounded work class is created.
      _ <- stageInitialMesh mc uuid meshData spawnGen unparseable
      pure ()
  where
    -- C4: the single terminal — release the engine CLAIM (mirror C1's `finally`),
    -- drop the pipeline slot (1:1 with the +1 above; clamp at 0 — the reaper may have
    -- already decremented a >60s-hung fetch), and clear the inflight-since stamp. Runs
    -- on EVERY exit (fetch success → push, fetch fail, gen-mismatch, exception). The
    -- claim release is idempotent (erase of an absent key is a no-op), so runOne's
    -- onException double-release on a pre-fetchAndDispatch throw is harmless.
    releaseSlot = do
      rendererMeshReleaseClaim (uuidBytes uuid)
      atomically $ modifyTVar' (mcDownloads mc) (\d -> max 0 (d - 1))
      modifyIORef' (mcInflightSince mc) (Map.delete uuid)

-- | Async LOD-swap decode pipeline (step 9): persistent worker, sibling to
-- 'meshFetchWorker'. Pops one 'LodJob' off 'mcLodNeededQueue' (STM 'retry' blocks
-- at zero CPU on an empty queue), reads the disk-cached asset OFF the render thread,
-- decodes EXACTLY the target LOD in C++ (engine-owned CpuMesh*), and pushes the
-- result into the engine LOD staging queue. The render thread drains + applies.
--
-- CRASH-SAFETY: the worker touches ONLY off-render-thread-safe state — the job's
-- strict primitives + UUID, 'readFileOffHeap' (off-heap C-malloc, no GHC-heap
-- pressure), and 'c_lod_decode_to_cpu' (pure byte→CpuMesh decode, NO handle/GPU/
-- IORef — exactly the occlusion worker's 'decode_asset_to_cpu' invariant). It NEVER
-- resolves or touches a 'MeshBuffersH'; the handle is re-resolved by UUID on the
-- render thread at apply.
--
-- BLOCKER GAP1 (no starvation): 'c_lod_staging_push' is called EXACTLY ONCE per job
-- on ALL exit paths (disk-miss / read-throw / decode-fail → mesh=nullPtr, status=
-- retry/incompatible) inside a 'finally', so 'lodInFlightRef[mid]' always clears at
-- the matching apply — a mesh is never left stuck inflight at the wrong LOD.
--
-- BLOCKER H2/H3 (ownership): a successful 'c_lod_staging_push' (returns 1) transfers
-- CpuMesh ownership to the engine; a cap reject (0) leaves the worker owning the SAME
-- ptr → 'threadDelay' + re-push (mirror 'fetchAndDispatch's pushLoop). The worker
-- NEVER frees a CpuMesh (the engine frees it at apply/clear).
--
-- NOTE: module-internal (only spawned by 'newMeshCache'), and a self-recursive
-- 'forever' loop-breaker — so NO {-# INLINE #-} (GHC cannot inline a loop; the
-- CLAUDE.md INLINE-on-exports rule is for the TP-sensitive EXPORTED surface, of
-- which this is not part — sibling 'meshFetchWorker' is likewise un-pragma'd).
meshLodWorker :: MeshCache -> IO ()
meshLodWorker mc = forever $ do
  -- Per-iteration guard: an unexpected exception must not kill the worker — the
  -- pool must stay at full strength for the whole session.
  _ <- try runOne :: IO (Either SomeException ())
  pure ()
 where
  runOne = do
    job <- atomically pullNext
    spawnGen <- readIORef (mcGeneration mc)
    -- TP gen-guard: a job queued for an old region is silently abandoned. The render
    -- thread already cleared lodInFlightRef on TP (clearMeshCache), so NOT pushing
    -- here cannot strand an inflight entry for the NEW region.
    when (ljGen job == spawnGen) $ do
      let path = diskCachePath mc (ljUuid job)
      -- Decode OFF the render thread. readFileOffHeap can throw on disk I/O; an empty
      -- (file-missing / mid-write / throw) or short read yields a null CpuMesh with a
      -- retry status so the apply still clears lodInFlightRef[mid] (GAP1). The decode
      -- itself ('c_lod_decode_to_cpu') is an `unsafe` FFI call that returns a status
      -- code and NEVER throws — so the only throw site is the disk read, caught here.
      decoded <- try $ do
        asset <- lodWorkerAssetBytes path (ljUuid job)
        if BS.length asset < 32
          then pure (nullPtr, 1 :: Int32)   -- too small / mid-write → retry
          else BS.useAsCStringLen asset $ \(p, l) ->
                 alloca $ \stP -> do
                   poke stP (0 :: Int32)
                   mp <- c_lod_decode_to_cpu (castPtr p) (fromIntegral l)
                           (fromIntegral (ljLevel job)) stP
                   st <- peek stP
                   pure (mp, st)
      let (meshPtr, status) = case (decoded :: Either SomeException (Ptr (), Int32)) of
            Left _   -> (nullPtr, 1)        -- read threw → retry, null mesh
            Right ms -> ms
      -- BLOCKER GAP1: push EXACTLY ONCE per job (success OR null-on-fail), with the
      -- cap-reject re-push loop. The `try` above fully contains the read throw and
      -- yields a null-mesh retry, so the push below always runs exactly once with no
      -- orphaned CpuMesh (a CpuMesh exists ONLY on the Right-success path, and it is
      -- always handed to push). 'c_lod_decode_to_cpu' returning a real mesh with a
      -- non-zero status is contractually impossible (it returns NULL on any failure).
      pushOnce (ljUuid job) meshPtr (ljGen job) (ljLevel job)
               (ljHighCount job) (ljEpoch job) status
      -- [MESH-HEAL STEP 1] (lane-HPFEED 2026-11-30) count a status-1 outcome by class, AFTER the
      -- push: the push-exactly-once contract above is untouched (a throw here is caught by the
      -- per-iteration 'try' and loses one count, never a push). PIN class: FREE (this worker).
      when (status == 1) (noteLodRetry (ljUuid job) path)
  -- STM pop of the queue HEAD. 'retry' blocks (zero CPU) until the reconciler appends.
  pullNext = do
    q <- readTVar (mcLodNeededQueue mc)
    case q of
      []       -> retry
      (j:rest) -> do
        writeTVar (mcLodNeededQueue mc) rest
        pure j
  -- Push the (possibly-null) CpuMesh EXACTLY ONCE; re-push the SAME ptr on cap reject
  -- after a short pause (engine owns it iff push returns 1 — mirror the fetch pushLoop).
  -- A per-iteration TP gen-guard short-circuits an old-region re-push (the engine
  -- clear already dropped the queue; do not park a stale-gen mesh — but DO push once so
  -- the matching apply clears lodInFlightRef; the apply's own gen check drops it).
  pushOnce u mp g lvl hc ep st =
    BS.useAsCString (uuidBytes u) $ \up -> do
      let loop = do
            accepted <- c_lod_staging_push (castPtr up) mp (fromIntegral g)
                          (fromIntegral lvl) (fromIntegral hc) (fromIntegral ep) st
            when (accepted == 0) (threadDelay 8000 >> loop)
      loop

-- | [MESH-HEAL STEP 1] (lane-HPFEED 2026-11-30; paper lane-HPFEED_MESHHEAL_PAPER_2026-11-30.md sec (a) + STEP 1
-- FINDING; Envy GO dcd9ae4d, rider R1 + the [LOD-MISS] riders) cumulative status-1 outcomes of the LOD worker pool
-- this session, by class:
--   'lodMissRef'       = LIVE only: the disk-cache file is ABSENT after the failed read (a resident mesh lost its
--                        .mesh file; the case MESH-HEAL would heal);
--   'lodRetryOtherRef' = every other status 1 (short read, a read throw while the file exists, decode status 1), and
--                        EVERY status 1 in replay (the worker reads the capture bundle first; lodMiss = 0 by construction).
-- PIN class: FREE. Writers = the nLod forkIO LOD workers only (several writers -> atomicModifyIORef', strict). Readers =
-- a plain readIORef ('getLodRetryTelemetry'; the [LODRecon] print on hs-render). No decision reads them.
-- NOINLINE CAFs, the module's existing pattern ('fpMaskDriftRef').
{-# NOINLINE lodMissRef #-}
lodMissRef :: IORef Int
lodMissRef = unsafePerformIO (newIORef 0)

{-# NOINLINE lodRetryOtherRef #-}
lodRetryOtherRef :: IORef Int
lodRetryOtherRef = unsafePerformIO (newIORef 0)

-- | Classify + count one status-1 LOD job (see 'lodMissRef'). The existence check runs only here, after a failed
-- read, so a successful job pays no extra stat. A file that appears or vanishes between the read and this check
-- is classed by the check (rare either way). A lodMiss also prints ONE default-on line, because [LODRecon] prints
-- only under the opt-in OPENGIRL_EVICT_TEL120=1 (MeshEviction): @[LOD-MISS] n=<cum> uuid=<uuid>@ for the first 8
-- per session, then only when n is a power of two. The print decision reads the value the SAME atomic op bumped,
-- so two workers can never print the same n. Replay prints none (no lodMiss there). PIN class: FREE (LOD worker).
noteLodRetry :: LLUUID -> FilePath -> IO ()
noteLodRetry uuid path = do
  replayActive <- NetReplay.isReplayActive
  absent <- if replayActive then pure False else not <$> SF.doesFileExist path
  if not absent
    then atomicModifyIORef' lodRetryOtherRef (\k -> (k + 1, ()))
    else do
      n <- atomicModifyIORef' lodMissRef (\k -> let k' = k + 1 in (k', k'))
      when (n <= 8 || n .&. (n - 1) == 0) $
        putStrLn $ "[LOD-MISS] n=" ++ show n ++ " uuid=" ++ uuidToString uuid

-- | [MESH-HEAL STEP 1] (lodMiss, lodRetryOther) cumulative this session (see 'lodMissRef'). Plain readIORef only, so
-- it is safe on hs-render (the [LODRecon] print). Two reads, not one snapshot: diagnostic, accepted.
{-# INLINE getLodRetryTelemetry #-}
getLodRetryTelemetry :: IO (Int, Int)
getLodRetryTelemetry = (,) <$> readIORef lodMissRef <*> readIORef lodRetryOtherRef

-- | Record a fetch failure with NON-blocking backoff. Terminal in replay-mode or
-- once attempts are exhausted (CEFailed stays, never re-queued). Otherwise marks
-- CEFailed + stamps a wall-clock retry-ready time (5s after attempt 1, 15s after
-- attempt 2) that 'requestMeshes' honors when rebuilding the queue. The backoff
-- lives in the retry-ready map, NOT a threadDelay — so it never holds one of the
-- 8 fetch slots hostage (the worker returns to the pump immediately).
handleFetchFailure :: MeshCache -> LLUUID -> String -> IO ()
handleFetchFailure mc uuid reason = do
  replayActive <- NetReplay.isReplayActive
  attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (mcAttempts mc)
  let nextAttempt = attempts + 1   -- markMeshFailed bumps mcAttempts to this
      maxRetries  = 3 :: Int
  markMeshFailed mc uuid reason
  atomicModifyIORef' (mcFailed mc) (\n -> (n + 1, ()))
  unless (replayActive || nextAttempt >= maxRetries) $ do
    now <- getMonotonicTime
    let backoff = if nextAttempt == 1 then 5.0 else 15.0 :: Double
    modifyIORef' (mcRetryReady mc) (Map.insert uuid (now + backoff))

-- | REPLAY-mode mesh request: the ORIGINAL per-frame batch dispatch, preserved
-- verbatim for byte-identical replay-gate determinism. Dispatches @take (8 -
-- active)@ via 'startDownload' (which itself runs fetch+decode inline-on-main in
-- replay mode), and uses the invocation-count stale reaper. NOT used live — the
-- live path is 'requestMeshesPump' + the persistent worker pool.
requestMeshesReplayBatch :: MeshCache -> String -> [LLUUID] -> Int -> IO Int
requestMeshesReplayBatch mc getMeshCap uuids maxConcurrent = do
  let validUUIDs = filter (not . isNull) uuids
  -- C4 cache-migration: the replay batch is now engine-authoritative too (mcEntries
  -- holds only CEReady/CEWarm post-C4). needed = NOT resolved/inflight/dropped (the
  -- engine snapshots), and the de-dup CLAIM is the engine atomic (rendererMeshTryClaim)
  -- not a CEDownloading write. Replay is inline-sequential (startDownload runs the body
  -- on the calling thread), so this stays deterministic for the byte-identical A/B gate.
  activeDownloads <- atomically $ readTVar (mcDownloads mc)
  resolved <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotResolved
  claimInflight <- rendererMeshSnapshotInFlight
  stagedInflight <- rendererMeshStagingSnapshotUuids
  let inflight = Set.fromList (mapMaybe uuidFromBytes (claimInflight ++ stagedInflight))
  dropped <- Set.fromList . mapMaybe uuidFromBytes <$> rendererMeshSnapshotDropped
  let needed = filter (\u -> not (Set.member u resolved)
                          && not (Set.member u inflight)
                          && not (Set.member u dropped)) validUUIDs
      uniqueNeeded = needed
      canStart = max 0 (maxConcurrent - activeDownloads)
      toFetch = take canStart uniqueNeeded
      nEntries = Set.size resolved
      nStuckDL = Set.size inflight
  when (not (null toFetch) || not (null uniqueNeeded)) $ do
    prevNeeded <- readIORef (mcDiagPrevNeeded mc)
    let curNeeded = length uniqueNeeded
    when (curNeeded /= prevNeeded || not (null toFetch)) $ do
      writeIORef (mcDiagPrevNeeded mc) curNeeded
      putStrLn $ "[MeshReq] offered=" ++ show (length validUUIDs)
        ++ " entries=" ++ show nEntries
        ++ " needed=" ++ show curNeeded
        ++ " active=" ++ show activeDownloads
        ++ " stuckDL=" ++ show nStuckDL
        ++ " toFetch=" ++ show (length toFetch)
      hFlush stdout
  frame <- readIORef (mcFrameCounter mc)
  modifyIORef' (mcFrameCounter mc) (+1)
  -- C4: claim each fetched uuid in the engine claim set + take a pipeline slot; the
  -- claim is released by startDownload's terminal (decode→staging push / fail). A
  -- failed claim (another in-flight) is skipped (rare in inline replay).
  claimed <- filterM (rendererMeshTryClaim . uuidBytes) toFetch
  atomically $ modifyTVar' (mcDownloads mc) (+ length claimed)
  modifyIORef' (mcDownloadFrame mc) $ \m ->
    foldl (\acc u -> Map.insert u frame acc) m claimed
  mapM_ (startDownload mc getMeshCap) claimed
  pure (length claimed)

-- | Mark a mesh fetch/decode failure: bump the attempt counter and, when the failure
-- is TERMINAL (attempts have reached maxRetries), record it in the engine terminal-DROP
-- set so the pump's engine-authoritative filter stops re-publishing it.
--
-- C4 cache-migration: NO CEFailed String is written into mcEntries anymore (the String
-- is the -xn-blackholing AV class — a worker write the render's deepseq would force).
-- The TRANSIENT case is handled by mcAttempts + mcRetryReady (the worker-coupled
-- primitive residual the pump reads via isRetryableTransient — Int/Double, NOT the AV
-- class, retired with the LRU in C5). The TERMINAL case (attempts exhausted) marks the
-- C++ g_mesh_dropped set (mirror C1's markPermanentlyDropped). The @reason@ string is
-- now only used for logging (kept in the signature for call-site compatibility).
--
-- Soundness vs the engine UUID->handle map (unchanged from C2): markMeshFailed marks
-- UUIDs that are not yet a live registered handle (a download/decode failure on a
-- never-promoted mesh), so no g_mesh_by_uuid entry dangles (register self-cleans on
-- release; failures fire on never-registered uuids).
markMeshFailed :: MeshCache -> LLUUID -> String -> IO ()
markMeshFailed mc uuid _reason = do
  let maxRetries = 3 :: Int
  newAttempts <- atomically $ do
    modifyTVar' (mcAttempts mc) $ Map.insertWith (+) uuid 1
    Map.findWithDefault 0 uuid <$> readTVar (mcAttempts mc)
  -- Terminal (attempts exhausted): record in the engine DROP set so the pump filter
  -- excludes it (a quiet permanent strand, not a forever re-fetch). Cleared on TP +
  -- on a later successful register (mesh_register_uuid erases it).
  when (newAttempts >= maxRetries) $
    rendererMeshMarkDropped (uuidBytes uuid)

-- | Start an async in-process download+decode for one mesh.
-- Uses off-heap HTTP streaming (httpResponseToOffHeapBS) to avoid GHC heap pressure.
-- Generation-guarded: discards results if TP happened during download/decode.
--
-- Phase C gap-3 Sub-issue 1 / decode-sync-bypass (per A/+C/ dispatch 2026-05-11
-- c-amd 1503347048198701122): in replay-mode, run the body INLINE on calling
-- thread instead of forkIO. Eliminates decode-order non-determinism that broke
-- HC#3.3 N=2 byte-identical gate for mesh-cache trajectory fields (cacheSz/
-- atlasV/atlasI). Sibling-class to HC#3.3 SceneBuffer iter-2 fix per
-- feedback_replay_mode_inbound_async_consumer_guards.md methodology family
-- (MeshCache fetch threads were explicitly enumerated as deferred candidate;
-- now materialized as iter-1a telemetry made cacheSz gate-bearing).
-- Trade-offs ratified by A/ adversarial-roll:
--   (α) Main-thread CPU cost acceptable per HC#3.3 §4.5 Risk #1 framing
--       (replay-mode latency not gate criterion; Phase 2b refinement
--       candidate if empirical perf shows budget pressure)
--   (β) Existing `try` wrappers around fetchMeshData + decodeMeshData
--       preserve exception handling; outer `try` adds defense-in-depth
--       against markMeshFailed-class STM exceptions on main-thread inline path
--   (γ) Backpressure loss (32-concurrent QSem becomes sequential) tolerable
--       for SHIP gate; per-mesh decode latency dominates over throughput
startDownload :: MeshCache -> String -> LLUUID -> IO ()
startDownload mc getMeshCap uuid = do
  -- Capture generation: discard results if TP happened during download/decode
  spawnGen <- readIORef (mcGeneration mc)
  replayActive <- NetReplay.isReplayActive
  let downloadBody = do
        -- Backoff delay for retries (attempt 2 = 5s, attempt 3 = 15s)
        attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (mcAttempts mc)
        when (attempts > 0) $ do
          let delaySec = if attempts == 1 then 5 else 15 :: Int
          putStrLn $ "[MESH RETRY] " ++ uuidToString uuid ++ " attempt " ++ show (attempts + 1) ++ " (delay " ++ show delaySec ++ "s)"
          hFlush stdout
          threadDelay (delaySec * 1000000)
        -- Check generation before download
        curGen <- readIORef (mcGeneration mc)
        if curGen /= spawnGen
          then atomically $ modifyTVar' (mcDownloads mc) (subtract 1)
          else do
            result <- try (fetchMeshData mc getMeshCap uuid) :: IO (Either SomeException BS.ByteString)
            atomically $ modifyTVar' (mcDownloads mc) (subtract 1)
            curGen2 <- readIORef (mcGeneration mc)
            when (curGen2 == spawnGen) $
              case result of
                Left e -> do
                  markMeshFailed mc uuid (show e)
                  atomicModifyIORef' (mcFailed mc) (\n -> (n + 1, ()))
                Right meshData -> do
                  decodeResult <- try (decodeMeshData mc uuid meshData) :: IO (Either SomeException ())
                  -- Check generation one more time after decode (decode can take 100ms+)
                  curGen3 <- readIORef (mcGeneration mc)
                  when (curGen3 == spawnGen) $
                    case decodeResult of
                      Left e -> do
                        markMeshFailed mc uuid (show e)
                        atomicModifyIORef' (mcFailed mc) (\n -> (n + 1, ()))
                      Right () -> pure ()
  -- C4 cache-migration: release the engine CLAIM (taken in requestMeshesReplayBatch)
  -- at every terminal (mirror the live worker's `finally`). Idempotent.
  let downloadBody' = downloadBody `finally` rendererMeshReleaseClaim (uuidBytes uuid)
  if replayActive && not replayLiveDecodeEnabled
    then do
      -- Inline-on-main thread (determinism-gate mode only, =0); outer try guards
      -- against propagated exceptions bubbling into the frame loop (A/ β check).
      _ <- try downloadBody' :: IO (Either SomeException ())
      pure ()
    else do
      _ <- forkIO downloadBody'
      pure ()
  pure ()

-- | Fetch mesh data from disk cache or HTTP. Does NOT decode.
-- Uses off-heap reads: disk data and HTTP responses are backed by C-malloced memory.
fetchMeshData :: MeshCache -> String -> LLUUID -> IO BS.ByteString
fetchMeshData mc getMeshCap uuid = snd <$> fetchMeshDataObserved mc getMeshCap uuid

-- | Fetch with an explicit source witness for the independent R9 ledger.  The
-- emitted @issued@ event sits immediately before the disk read or HTTP call;
-- the caller emits reply/failure after this returns/throws.
fetchMeshDataObserved :: MeshCache -> String -> LLUUID -> IO (String, BS.ByteString)
fetchMeshDataObserved mc getMeshCap uuid = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then (,) "unknown" <$> fetchMeshReplay mc getMeshCap uuid
    else do
      let cachePath = diskCachePath mc uuid
      -- [FRZFIX L0] safe exists (SafeFile GetFileAttributesW): a held cache volume holds this fetch, never a GC sync.
      onDisk <- SF.doesFileExist cachePath
      if onDisk
        then do
          emitMeshFetchEvent mc "issued" uuid "disk" 0
          -- [SAFEFILE] a read that throws (a fresh file still held by its writer, an evicted file) = empty = the
          -- HTTP branch below, never a fetch failure (Envy [130957] 2026-11-06).
          -- [MESH-HIT] the hit now notes its access in the cap's index, as the replay hit and the texture hit do.
          d <- meshDiskReadWith noteCacheHit cachePath
          if BS.length d >= 32
            then do
              atomicModifyIORef' (mcDiskHits mc) (\x -> (x+1, x+1))
              pure ("disk", d)
            else do
              emitMeshFetchEvent mc "issued" uuid "http" 0
              (,) "http" <$> downloadMeshAndCache mc getMeshCap uuid cachePath
        else do
          emitMeshFetchEvent mc "issued" uuid "http" 0
          (,) "http" <$> downloadMeshAndCache mc getMeshCap uuid cachePath

-- | Replay-mode mesh bytes, in the hermetic-bundle consult order:
-- @canned capture HTTP → \<capture\>.assets bundle → disk cache → LOUD MISS@.
--
-- The disk cache is LAST here and FIRST in the live path above, and that
-- inversion is the point. Disk is the mortal tier: "Viewer.DiskCacheCap" evicts
-- least-recently-accessed down to a 35 GB low-water, and mesh bytes a capture
-- depends on are exactly the kind of thing a soak day reclaims. Consulting it
-- first would let a replay pass today and render a different scene next week off
-- the same file, with no signal that anything changed. Consulting it LAST means a
-- disk-served mesh is a bundle gap that the vacuum can close, and a mesh that is
-- in no tier at all gets a @[REPLAY-MISS]@ line instead of silently not existing.
--
-- Never reaches 'httpResponseToOffHeapBS': in replay that wrapper resolves the
-- same first two tiers and would emit a second, duplicate witness.
-- | 'meshLodWorker''s byte source. LIVE: the disk-cache file, exactly as before.
-- REPLAY: replay never writes the disk cache and the leg drive wipes it at START, so
-- the worker reads the capture's asset bundle first, then the disk. The canned-HTTP
-- tier is NOT used here: 'NetReplay.lookupReplayHttpResponse' bumps a per-URL
-- consumed index owned by the fetch path, and the worker has no mesh cap URL.
-- Reads only IO (replaySingleton MVar, files) and fully forced values (bundleDirRef).
-- Note: the worker's bundle hits also count in [REPLAY-ASSETS] bundle-served.
lodWorkerAssetBytes :: FilePath -> LLUUID -> IO BS.ByteString
lodWorkerAssetBytes = lodWorkerAssetBytesWith noteCacheHit

-- | [MESH-HIT] (lane-HPFEED 2026-11-30; card lane-HPFEED_MESHHIT_CARD_2026-11-30.md, Envy ruling 9f034ea5) 'lodWorkerAssetBytes'
-- with the hit note as a parameter (production = 'noteCacheHit'; mesh-hit-selftest passes its own, and @\\_ -> pure ()@ =
-- the code before MESH-HIT, its NEG arm). A DISK read of >= 32 bytes notes the access; a bundle read does not (no disk
-- access); a read that throws still throws (the worker's own 'try' turns it into a retry, as before), with no note.
-- PIN class: FREE (the forkIO LOD worker; the same call the replay hit makes on the fetch threads). Never on hs-render.
{-# INLINE lodWorkerAssetBytesWith #-}
lodWorkerAssetBytesWith :: (FilePath -> IO ()) -> FilePath -> LLUUID -> IO BS.ByteString
lodWorkerAssetBytesWith note path uuid = do
  replayActive <- NetReplay.isReplayActive
  if not replayActive
    then SF.intactOrEmpty "MeshCache.meshLodWorker" path =<< diskRead
    else do
      mb <- RA.lookupBundleAsset RA.ACMesh (uuidToString uuid)
      case mb of
        Just d | BS.length d >= 32 -> pure d
        _                          -> diskRead
  where
    diskRead = do
      d <- readFileOffHeap path
      when (BS.length d >= 32) (note path)
      pure d

-- | [MESH-HIT] (lane-HPFEED 2026-11-30) the live fetch's disk read: a read that throws = empty (SafeFile, Envy [130957]
-- 2026-11-06, unchanged), and a read of >= 32 bytes notes the access through @note@ (production = 'noteCacheHit').
-- PIN class: FREE (a texture / mesh fetch thread, as the replay hit's own note). Never on hs-render.
{-# INLINE meshDiskReadWith #-}
meshDiskReadWith :: (FilePath -> IO ()) -> FilePath -> IO BS.ByteString
meshDiskReadWith note path = do
  d <- SF.intactOrEmpty "MeshCache.fetchMeshDataObserved" path
         =<< SF.missOnIOError "MeshCache.fetchMeshDataObserved" path BS.empty (readFileOffHeap path)
  when (BS.length d >= 32) (note path)
  pure d

fetchMeshReplay :: MeshCache -> String -> LLUUID -> IO BS.ByteString
fetchMeshReplay mc getMeshCap uuid = do
  let uuidStr = uuidToString uuid
      url     = getMeshCap ++ "/?mesh_id=" ++ uuidStr
  mBytes <- RA.resolveCapturedAsset RA.ACMesh uuidStr url
  case mBytes of
    Just d | BS.length d >= 32 -> pure d
    _ -> do
      let cachePath = diskCachePath mc uuid
      onDisk <- SF.doesFileExist cachePath  -- [FRZFIX L0]
      d <- if onDisk then readFileOffHeap cachePath else pure BS.empty
      if BS.length d >= 32
        then do
          atomicModifyIORef' (mcDiskHits mc) (\x -> (x+1, x+1))
          noteCacheHit cachePath
          pure d
        else do
          _ <- atomicModifyIORef' (mcDiskMiss mc) (\x -> (x+1, ()))
          RA.noteReplayMiss RA.ACMesh uuidStr url
          fail ("REPLAY-MISS mesh " ++ uuidStr)

-- | T1 Step 2 (adaptive quality): when enabled (env OPENGIRL_ADAPTIVE_LOD=1,
-- default off), non-rigged meshes decode a coarser LOD under memory pressure
-- (lodBiasRef) to shrink the resident vertex-atlas working set. Off = always
-- HIGH (current behavior). Read once (NOINLINE CAF).
{-# NOINLINE adaptiveLodEnabled #-}
adaptiveLodEnabled :: Bool
adaptiveLodEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_ADAPTIVE_LOD"
  pure $! case mv of
    Just "1"    -> True
    Just "true" -> True
    _           -> False

-- | T1 mitigation (OPENGIRL_RIGGED_DROP_LODS, default-ON opt-out): skip decoding + uploading
-- the medium/low/lowest LODs for RIGGED meshes. They're dead atlas data — rigged always
-- draws HIGH (selectLODBuffers force-dist-0, Patch 96), and the engine bypasses rigged in
-- its own selectLOD — so dropping them is byte-identical drawn output (C pick_high handles
-- absent LODs) while freeing their atlas bytes. The atlasP delta (off vs on) directly
-- measures the rigged lower-LOD atlas contribution. NOINLINE CAF.
{-# NOINLINE riggedDropLods #-}
riggedDropLods :: Bool
riggedDropLods = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_RIGGED_DROP_LODS"
  pure $! case mv of
    Just "0"     -> False
    Just "false" -> False
    _            -> True

-- | Task #7 Option B (OPENGIRL_RIGGED_DISTANCE_LOD, default off): re-enable
-- distance-based LOD selection for RIGGED meshes (avatars) in selectLODBuffers.
-- Distant avatars draw cheaper resident LODs → shrinks the vertex-atlas working
-- set out of the severePressure-BYPASS cliff (the "black on turn" at dense
-- regions). All 4 rigged LODs are already uploaded (promoteDecodedToGPU), so the
-- switch is free atlas-wise. Lower-LOD skinning is correct by construction
-- (decodeMeshLODSimple carries each LOD's own per-vertex weights; skin_info is a
-- per-joint bind pose shared correctly across LODs) — the old "ovoid" concern was
-- a force-0/slot hypothesis that does not apply to the resident-LOD architecture.
-- Near avatars stay HIGH (distance < threshHigh). Fully reversible (flag off =
-- byte-identical force-0). NOINLINE CAF.
{-# NOINLINE riggedDistanceLod #-}
riggedDistanceLod :: Bool
riggedDistanceLod = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_RIGGED_DISTANCE_LOD"
  pure $! case mv of
    Just "1"    -> True
    Just "true" -> True
    _           -> False

-- | Mesh-decimation arc (OPENGIRL_SYNTH_LOD, default ON / opt-out =0): when ON, the reconciler's
-- level-1 (MEDIUM-band, ~16-66m where the TestVenue crowd sits) swap for rigged clothing
-- decodes the HIGH source LOD from disk and DECIMATES it via per-submesh grid-weld into a
-- visually-honest synthetic distance mesh, REPLACING Second Life's broken LOW/LOWEST (the
-- reconciler capped at MEDIUM because LL LOW/LOWEST toothpick/ovoid). Level 1 (not 2) is
-- the target because the level-2 band needs dist >= ~66m (radius floor 2m × 33.3) which
-- the camera-inside-the-pack crowd never reaches. Default OFF until yeuph's TestVenue visual
-- gate; flag off ⇒ byte-identical to the existing LL-MEDIUM swap. NOINLINE CAF.
{-# NOINLINE synthLowLodEnabled #-}
synthLowLodEnabled :: Bool
synthLowLodEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_SYNTH_LOD"
  -- Default-ON (opt-out =0). Visual-gate PASSED by yeuph 2026-06-21 (dense ~50-av crowd,
  -- "everything looks fine", perf-neutral + frees VRAM → FPS climbed to ~7, never below
  -- MEDIUM). Features ship default-on once gated.
  pure $! case mv of
    Just "0"     -> False
    Just "false" -> False
    _            -> True

-- | Grid-cell size as a fraction of each submesh's AABB diagonal
-- (OPENGIRL_SYNTH_LOD_CELL_FRAC, default 0.018, clamped 0.005..0.05). Larger = coarser /
-- cheaper mesh (more atlas saved, more silhouette loss). The yeuph visual-gate tuning knob.
-- NOINLINE CAF.
{-# NOINLINE synthCellFrac #-}
synthCellFrac :: Float
synthCellFrac = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_SYNTH_LOD_CELL_FRAC"
  pure $! case mv >>= readFloat of
    Just f  -> max 0.005 (min 0.05 f)
    Nothing -> 0.018
  where readFloat s = case reads s :: [(Float, String)] of
                        [(n, "")] -> Just n
                        _         -> Nothing

-- | [SynthLOD] cumulative telemetry: (synthSwapsBuilt, submeshUndecimatedTotal,
-- srcVertTotal, outVertTotal). Render-thread-only CAF (reconcile + swap run there).
{-# NOINLINE synthLodStatsRef #-}
synthLodStatsRef :: IORef (Int, Int, Int, Int)
synthLodStatsRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | Bump [SynthLOD] stats after a successful synthetic swap. Render-thread only.
bumpSynthLodStats :: Int -> Int -> Int -> IO ()
bumpSynthLodStats undec srcV outV =
  -- 2026-06-21 ★ THE GHC-HEAP LEAK (profiler-named, -hr): modifyIORef' forces only the
  -- TUPLE to WHNF, NOT its fields, so `s + srcV` accumulated as a lazy thunk and `srcV`
  -- (passed unforced) captured the full HIGH-LOD `lodRaw` in its closure. Every synth
  -- swap appended another thunk holding another `lodRaw` → an unbounded thunk chain
  -- retaining every decoded HIGH LOD (4.4GB at -hr). Force each field so the srcV/undec/
  -- outV thunks evaluate to plain Ints and the captured lodRaw is released immediately.
  modifyIORef' synthLodStatsRef
    (\(b, u, s, o) -> let !b' = b + 1; !u' = u + undec; !s' = s + srcV; !o' = o + outV
                      in (b', u', s', o'))

-- | [SynthLOD] telemetry snapshot: (synthSwapsBuilt, submeshUndecimatedTotal,
-- meanVertReductionPct over all synth swaps).
getSynthLodTelemetry :: IO (Int, Int, Double)
getSynthLodTelemetry = do
  (b, u, s, o) <- readIORef synthLodStatsRef
  let pct = if s > 0 then (1 - fromIntegral o / fromIntegral s) * 100 else 0 :: Double
  pure (b, u, pct)

-- | T1 Step 2: pick the coarsest decode-LOD (by memory-pressure bias) whose
-- decoded submesh count matches the HIGH LOD, so per-face texture binding is
-- preserved (the draw path indexes TE textures by submesh index — the same guard
-- 'populateRiggedLowerLODs' uses). Falls back to the HIGH decode when no coarser
-- LOD is present or structurally compatible, or when bias is 0 (no pressure).
-- Returns the chosen mesh plus its LOD level (0=high/fallback,1=med,2=low,3=lowest)
-- for the decode histogram.
chooseNonRiggedDecodeLOD :: MeshAllLODs -> DecodedMesh -> Float -> (DecodedMesh, Int)
chooseNonRiggedDecodeLOD allLODs dmHigh bias
  | bias <= 0 = (dmHigh, 0)
  | otherwise = fromMaybe (dmHigh, 0) (listToMaybe (mapMaybe tryLOD candidates))
  where
    highN = length (dmRanges dmHigh)
    candidates
      | bias >= 0.95 = [(malLowest allLODs, 3), (malLow allLODs, 2), (malMedium allLODs, 1)]
      | bias >= 0.70 = [(malLow allLODs, 2), (malMedium allLODs, 1)]
      | otherwise    = [(malMedium allLODs, 1)]
    tryLOD (mLOD, lvl) = do
      lod <- mLOD
      dl  <- decodeMeshLOD lod
      if length (dmRanges dl) == highN then Just (dl, lvl) else Nothing

-- | Hand a fetched mesh's raw bytes to the engine staging queue (REPLAY path).
-- C4 cache-migration: this used to DECODE the bytes on a background thread and write
-- the heavy lazy CEDecoded into the shared mcEntries TVar (a cross-HEC AV surface +
-- a structural violation of the C3/C4 invariant); the render then promoted CEDecoded
-- → CEReady in snapshotMeshCache. That CEDecoded path is GONE. decodeMeshData now
-- CLASSIFIES the header (the same c_mesh_asset_is_rigged probe the live worker uses)
-- and PUSHES the raw bytes into the engine C++ staging queue, exactly like the live
-- 'fetchAndDispatch' — so live and replay share ONE decode→CEReady path (the render
-- drain in snapshotMeshCache). The byte-identical A/B replay gate is preserved: the
-- decode now happens on the (single, deterministic) render thread for both modes, and
-- the staging queue is FIFO. No DecodedMesh ever materializes on the GHC heap or in
-- mcEntries. (Replay is inline-on-main via startDownload, so the push backpressure
-- threadDelay loop runs inline — bounded + deterministic.) The name is kept for the
-- replay call-site; the oracle-vertex retention scaffold (Patch 35 / Patch 21) that
-- consumed the now-absent DecodedMesh is removed (diagnostic-only, no render use).
decodeMeshData :: MeshCache -> LLUUID -> BS.ByteString -> IO ()
decodeMeshData mc uuid meshData = do
  spawnGen <- readIORef (mcGeneration mc)
  -- CLASSIFY (header-only, no decompress) so a .mesh the engine can't parse but
  -- Haskell can routes to the render-thread Haskell decode (unparseable=1).
  rg <- if not engineMeshDecodeEnabled then pure (-1) else
          BS.useAsCStringLen meshData $ \(p, l) ->
            c_mesh_asset_is_rigged (castPtr p) (fromIntegral l)
  let unparseable = if rg == 0 || rg == 1 then 0 else 1  -- 1 => Haskell-decode on render
  accepted <- stageInitialMesh mc uuid meshData spawnGen unparseable
  when accepted $ atomicModifyIORef' (mcDecoded mc) (\n -> (n + 1, ()))

-- | Phase 1 LOD-decode hybrid helper. For rigged meshes, attaches medium/
-- low/lowest decoded LODs into the 'DecodedMesh' so 'selectLODBuffers' can
-- pick distance-appropriate buffers. Non-rigged returns 'dm' unchanged.
--
-- Defensive guard: a lower LOD is included ONLY when its submesh count
-- matches the high-LOD\'s. This preserves the face-index → TE-texture
-- binding that per-face skinned rendering relies on (OpenGirl.hs draw
-- path emits one draw per face range and indexes into the object\'s
-- texture-entry array by submesh index). When submesh structure
-- mismatches, the C-side selector falls back to high-LOD via its
-- absent-LOD chain (engine/mesh_cache.cpp:243).
populateRiggedLowerLODs :: MeshAllLODs -> MeshLOD -> DecodedMesh -> DecodedMesh
populateRiggedLowerLODs allLODs highLOD dm
  | not (dmIsRigged dm) = dm
  | riggedDropLods      = dm   -- experiment: rigged draws HIGH only (Patch 96) → its
                               -- medium/low/lowest are dead atlas data; skip them.
  | lodReconcilerEnabled = dm  -- 2026-06-21 ARR_WORDS HEAP-LEAK FIX: when the reconciler
                               -- owns rigged LOD residency (DEFAULT-ON), promoteDecodedToGPU
                               -- sets skipLowerUploads=True → the 3 lower LODs are NEVER
                               -- uploaded, and the on-demand LOD swap re-decodes from the
                               -- asset in the ENGINE off-heap (c_mesh_buffers_swap_active_lod_
                               -- from_asset), NOT from these Haskell VS.Vectors. Populating
                               -- them here therefore only builds thunks that the
                               -- bumpRiggedLodPresence diagnostic (promoteDecodedToGPU:~2742)
                               -- FORCES → decodeMeshLODSimple allocates 3 lower-LOD
                               -- VS.Vector SkinnedPBRVertex (pinned = ARR_WORDS) per decode,
                               -- immediately discarded. Under orbit + atlas-full re-decode
                               -- churn (avatar meshes re-decoding), that wasted allocation
                               -- floods the GHC heap (-xn sweep can't keep pace) → the
                               -- 0→9GB ARR_WORDS climb. Skip them: the reconciler never reads
                               -- them. (Non-reconciler path below still uploads all LODs.)
  | otherwise = dm
      { dmMediumLOD = tryLowerLOD (malMedium allLODs)
      , dmLowLOD    = tryLowerLOD (malLow    allLODs)
      , dmLowestLOD = tryLowerLOD (malLowest allLODs)
      }
  where
    bsm    = mlBindShapeMatrix highLOD
    mSkin  = mlSkinInfo        highLOD
    rigged = dmIsRigged dm
    highSubmeshCount = length (dmRanges dm)
    tryLowerLOD mLOD = do
      lod <- mLOD
      dl  <- decodeMeshLODSimple rigged bsm mSkin lod
      if length (dlRanges dl) == highSubmeshCount
        then Just dl
        else Nothing

-- | Download mesh from HTTP and save to disk cache. Returns the raw mesh data.
-- Uses streaming response → off-heap C buffer to avoid GHC heap pressure.
-- Failure bookkeeping is handled by the caller (startDownload) — we just throw on error.
downloadMeshAndCache :: MeshCache -> String -> LLUUID -> FilePath -> IO BS.ByteString
downloadMeshAndCache mc getMeshCap uuid cachePath = do
  -- Disk MISS funnel. Every path that gives up on the disk copy reaches here, so the
  -- count needs no maintenance when a new give-up branch is added upstream.
  _ <- atomicModifyIORef' (mcDiskMiss mc) (\x -> (x+1, ()))
  let url = getMeshCap ++ "/?mesh_id=" ++ uuidToString uuid
  req <- HC.parseRequest url
  (status, meshData) <- withHttpSlot (mcThrottle mc)
    httpResponseToOffHeapBS req (mcManager mc)
  if status < 200 || status >= 300
    then fail $ "HTTP " ++ show status
    else if BS.length meshData < 32
    then fail "Response too small"
    else do
      -- [DISKCAP] free-disk guard: a paused cache (free space under the reserve) skips the write; the
      -- mesh is still returned and simply fetched again next session. Mesh fetch worker, never hs-render.
      admit <- cacheWriteAdmit
      when admit $ do
        -- [SAFEFILE] safe foreign calls: a held cache volume holds this worker only, never a GC sync (Viewer.SafeFile).
        wrote <- try (SF.writeStrict "MeshCache.downloadMeshAndCache" cachePath meshData) :: IO (Either SomeException ())
        -- Disk-cap accounting (task #35), success branch only -- see the note at the
        -- texture write site. A failure goes to the guard (deletes a short file that is ours, logs once).
        case wrote of
          Left e   -> noteCacheWriteFailed cachePath e
          Right () -> noteCacheWrite cachePath (fromIntegral (BS.length meshData))
      pure meshData

-- | Merge submeshes into flat vertex/index vectors and build GPU-ready vertex data.
-- ALL per-vertex computation (BSM transform, skinning) happens here on the background thread.
decodeMeshLOD :: MeshLOD -> Maybe DecodedMesh
decodeMeshLOD (MeshLOD [] _ _ _) = Nothing
decodeMeshLOD (MeshLOD submeshes rigged bsm mSkinInfo) =
  let merge [] _ vs is ws rs = (reverse vs, reverse is, reverse ws, reverse rs)
      merge (sm:rest) vOff vs is ws rs =
        let v  = msVertices sm
            ix = VS.map (+ fromIntegral vOff) (msIndices sm)
            nv = VS.length v
            w  = case msWeights sm of
                   Just wts | length wts == nv -> wts
                   _ -> replicate nv defaultBoneWeight
            idxStart = sum (map VS.length is)
        in merge rest (vOff + VS.length v) (v:vs) (ix:is) (w:ws) ((idxStart, VS.length ix):rs)
      (vertVecs, idxVecs, weightLists, ranges) = merge submeshes 0 [] [] [] []
      allVerts = VS.concat vertVecs
      allIdxs  = VS.concat idxVecs
      -- Patch 21: per-submesh NormalizedScale list, length-aligned to ranges
      submeshScales = map msNormalizedScale submeshes
      -- A mirrored bind shape does not turn the triangles round: the file's own winding is right as worn (Linden draws it as
      -- it is; mesh_decode.cpp mergeInto has the numbers). The reversal lives on in the before arm only.
      fixedIdxs = case bsm of
        Just bsmM44 | not wornNormalsBound, det3x3ofM44 bsmM44 < 0 -> reverseTriWinding allIdxs
        _ -> allIdxs
      -- UV samples for diagnostics
      uvSamples = sampleUVsPerFace allVerts fixedIdxs ranges
      -- Build GPU-ready vertex data
      (staticVerts, skinnedVerts)
        | rigged =
            let allWeights = V.fromList (concat weightLists)
                -- Apply BSM (Bind Shape Matrix) to transform vertices from mesh space to bind space
                transformedVerts = case bsm of
                  Just bsmM44 -> VS.map (applyBSMToVertex bsmM44) allVerts
                  Nothing     -> allVerts
                -- Joint remap table
                remapTable = case mSkinInfo of
                  Just si -> V.fromList (buildJointRemap (siJointNames si))
                  Nothing -> V.empty
                remapIdx meshIdx
                  | fromIntegral meshIdx < V.length remapTable =
                      remapTable V.! fromIntegral meshIdx
                  | otherwise = 0
                -- Build skinned vertices
                vertCount = VS.length transformedVerts
                skinned = case (V.length allWeights == vertCount) of
                  True -> VS.generate vertCount $ \i ->
                    let v  = transformedVerts VS.! i
                        bw = allWeights V.! i
                        (j0, j1, j2, j3) = bwJointIndices bw
                        remapped = (remapIdx j0, remapIdx j1, remapIdx j2, remapIdx j3)
                    in mkSkinnedVert v remapped (bwWeights bw)
                  False -> VS.generate vertCount $ \i ->
                    mkSkinnedVert (transformedVerts VS.! i) (0,0,0,0) (1,0,0,0)
            in (VS.empty, skinned)
        | otherwise = (allVerts, VS.empty)
  -- H16: indices are merged into ONE Word16 buffer; `+ fromIntegral vOff`
  -- (line ~1348) is monomorphic to Word16 and wraps mod 65536, so a merged mesh
  -- with >65536 verts produced wrapped indices -> garbage geometry. The engine
  -- always uploads Word16 indices (no index32 path), so reject such meshes
  -- cleanly rather than emit corruption. Max global index = totalVerts-1, so
  -- the exact overflow bound is totalVerts > 65536. (Proper fix = Word32 index
  -- buffer + engine index32 flag, an engine-batch follow-up.)
  in if VS.null allVerts || VS.null fixedIdxs || VS.length allVerts > 65536
     then Nothing
     else Just (DecodedMesh staticVerts skinnedVerts fixedIdxs ranges rigged mSkinInfo uvSamples
                Nothing Nothing Nothing submeshScales
                -- Path 4 sub-cause (c) fix: BSM was applied iff rigged AND
                -- bind_shape_matrix parsed successfully. When rigged but
                -- bsm=Nothing, skinnedVerts == raw allVerts (no BSM transform).
                (rigged && case bsm of Just _ -> True; Nothing -> False))

-- | Decode a lower LOD level into DecodedLOD (geometry only, sharing skin info from high LOD).
decodeMeshLODSimple :: Bool -> Maybe (M44 Float) -> Maybe SkinInfo -> MeshLOD -> Maybe DecodedLOD
decodeMeshLODSimple _ _ _ (MeshLOD [] _ _ _) = Nothing
decodeMeshLODSimple rigged bsm mSkinInfo (MeshLOD submeshes _ _ _) =
  let merge [] _ vs is ws rs = (reverse vs, reverse is, reverse ws, reverse rs)
      merge (sm:rest) vOff vs is ws rs =
        let v  = msVertices sm
            ix = VS.map (+ fromIntegral vOff) (msIndices sm)
            nv = VS.length v
            w  = case msWeights sm of
                   Just wts | length wts == nv -> wts
                   _ -> replicate nv defaultBoneWeight
            idxStart = sum (map VS.length is)
        in merge rest (vOff + VS.length v) (v:vs) (ix:is) (w:ws) ((idxStart, VS.length ix):rs)
      (vertVecs, idxVecs, weightLists, ranges) = merge submeshes 0 [] [] [] []
      allVerts = VS.concat vertVecs
      allIdxs  = VS.concat idxVecs
      fixedIdxs = case bsm of
        Just bsmM44 | not wornNormalsBound, det3x3ofM44 bsmM44 < 0 -> reverseTriWinding allIdxs
        _ -> allIdxs
      (staticVerts, skinnedVerts)
        | rigged =
            let allWeights = V.fromList (concat weightLists)
                transformedVerts = case bsm of
                  Just bsmM44 -> VS.map (applyBSMToVertex bsmM44) allVerts
                  Nothing     -> allVerts
                remapTable = case mSkinInfo of
                  Just si -> V.fromList (buildJointRemap (siJointNames si))
                  Nothing -> V.empty
                remapIdx meshIdx
                  | fromIntegral meshIdx < V.length remapTable = remapTable V.! fromIntegral meshIdx
                  | otherwise = 0
                vertCount = VS.length transformedVerts
                skinned = case (V.length allWeights == vertCount) of
                  True -> VS.generate vertCount $ \i ->
                    let v = transformedVerts VS.! i
                        bw = allWeights V.! i
                        (j0, j1, j2, j3) = bwJointIndices bw
                        remapped = (remapIdx j0, remapIdx j1, remapIdx j2, remapIdx j3)
                    in mkSkinnedVert v remapped (bwWeights bw)
                  False -> VS.generate vertCount $ \i ->
                    mkSkinnedVert (transformedVerts VS.! i) (0,0,0,0) (1,0,0,0)
            in (VS.empty, skinned)
        | otherwise = (allVerts, VS.empty)
  -- H16: same Word16 merged-index overflow guard as decodeMeshLOD (reject a
  -- >65536-vert merge rather than emit wrapped-garbage indices).
  in if VS.null allVerts || VS.null fixedIdxs || VS.length allVerts > 65536
     then Nothing
     else Just (DecodedLOD staticVerts skinnedVerts fixedIdxs ranges)

-- | Compute determinant of the upper-left 3x3 of an M44.
det3x3ofM44 :: M44 Float -> Float
det3x3ofM44 (V4 (V4 a b c _) (V4 d e f _) (V4 g h i _) _) =
  a*(e*i - f*h) - b*(d*i - f*g) + c*(d*h - e*g)

-- | Reverse triangle winding: swap 2nd and 3rd index of each triangle.
reverseTriWinding :: VS.Vector Word16 -> VS.Vector Word16
reverseTriWinding v = VS.generate (VS.length v) $ \i ->
  let triBase = (i `div` 3) * 3
      offset  = i `mod` 3
  in case offset of
       1 -> v VS.! (triBase + 2)  -- swap 2nd with 3rd
       2 -> v VS.! (triBase + 1)  -- swap 3rd with 2nd
       _ -> v VS.! triBase        -- keep 1st

-- | BUG-1 (BoxName-hardening): finalize a freshly-created VB/IB pair, guarding against the
-- engine's graceful buffer-alloc path (OPENGIRL_VRAM_GRACEFUL_BUFFER) returning 0 (INVALID)
-- for one of the pair under VRAM OOM. When either handle is 0 the engine create/swap impls
-- reject the pair (vb==0||ib==0), so the successfully-allocated SURVIVOR would leak; destroy
-- it and return Nothing for a clean skip+retry. No-op when graceful is off (handles are
-- never 0 there — the engine aborts), so this adds zero behavior change in the default path.
finishLODBuffers :: BufferHandle -> BufferHandle -> Int -> [(Int, Int)] -> IO (Maybe LODBuffers)
finishLODBuffers vb ib idxCount ranges
  | vb == 0 || ib == 0 = do
      when (vb /= 0) $ rendererDestroyBuffer vb
      when (ib /= 0) $ rendererDestroyBuffer ib
      pure Nothing
  | otherwise = pure $ Just $ LODBuffers vb ib (fromIntegral idxCount) ranges

-- | As 'finishLODBuffers' but for the raw (vb,ib,idxCount) tuple promoteDecodedToGPU feeds
-- to c_mesh_buffers_create (which also guards vb==0||ib==0 -> nullptr). Same survivor-leak
-- guard.
finishHighPair :: BufferHandle -> BufferHandle -> Int -> IO (Maybe (BufferHandle, BufferHandle, Word32))
finishHighPair vb ib idxCount
  | vb == 0 || ib == 0 = do
      when (vb /= 0) $ rendererDestroyBuffer vb
      when (ib /= 0) $ rendererDestroyBuffer ib
      pure Nothing
  | otherwise = pure $ Just (vb, ib, fromIntegral idxCount)

-- | VQUANT (2026-09-22): 'rendererCreateBuffer' type for RIGGED vertex data. The payload is
-- decoded 84-byte 'SkinnedPBRVertex' records; the engine packs them into its skinned GPU
-- record (engine/skin_vertex_gpu.h, RENDERER_BUFFER_SKINNED_VERTEX). Type 0 would store the
-- records raw, at a stride the skinned pipelines no longer read.
skinnedVertexBufferType :: Word32
skinnedVertexBufferType = 2

-- | Promote a DecodedLOD to GPU LODBuffers.
promoteLODToGPU :: Bool -> DecodedLOD -> IO (Maybe LODBuffers)
promoteLODToGPU isRigged dl
  | isRigged = do
      let skinnedV = dlSkinnedVerts dl
          vertCount = VS.length skinnedV
          vertByteSize = vertCount * sizeOf (undefined :: SkinnedPBRVertex)
      if vertCount == 0 then pure Nothing else do
        -- VQUANT: type 2 = rigged records -> the engine's skinned upload (skin_vertex_gpu.h).
        vb <- VS.unsafeWith skinnedV $ \p ->
          rendererCreateBuffer skinnedVertexBufferType (fromIntegral vertByteSize) (castPtr p)
        let idxs = dlIdxs dl
            idxCount = VS.length idxs
            idxByteSize = idxCount * sizeOf (undefined :: Word16)
        ib <- VS.unsafeWith idxs $ \p ->
          rendererCreateBuffer 1 (fromIntegral idxByteSize) (castPtr p)
        finishLODBuffers vb ib idxCount (dlRanges dl)
  | otherwise = do
      let staticV = dlStaticVerts dl
          vertCount = VS.length staticV
          vertByteSize = vertCount * sizeOf (undefined :: PBRVertex)
      if vertCount == 0 then pure Nothing else do
        vb <- VS.unsafeWith staticV $ \p ->
          rendererCreateBuffer 0 (fromIntegral vertByteSize) (castPtr p)
        let idxs = dlIdxs dl
            idxCount = VS.length idxs
            idxByteSize = idxCount * sizeOf (undefined :: Word16)
        ib <- VS.unsafeWith idxs $ \p ->
          rendererCreateBuffer 1 (fromIntegral idxByteSize) (castPtr p)
        finishLODBuffers vb ib idxCount (dlRanges dl)

-- | Identity 4x4 matrix placeholder (used for reconstructed SkinInfo fields
-- that no consumer reads post-Variant-B).
identityM44 :: M44 Float
identityM44 = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1)

-- | Peek a 16-element col-major 'CFloat' array at 'Ptr CFloat' into 'M44 Float'.
peekM44FromCFloat :: Ptr CFloat -> IO (M44 Float)
peekM44FromCFloat p = do
  fs <- peekArray 16 p
  let f (CFloat x) = x
  case map f fs of
    [c0r0,c0r1,c0r2,c0r3, c1r0,c1r1,c1r2,c1r3, c2r0,c2r1,c2r2,c2r3, c3r0,c3r1,c3r2,c3r3] ->
      pure (V4 (V4 c0r0 c1r0 c2r0 c3r0)
               (V4 c0r1 c1r1 c2r1 c3r1)
               (V4 c0r2 c1r2 c2r2 c3r2)
               (V4 c0r3 c1r3 c2r3 c3r3))
    _ -> pure identityM44

-- | Reconstruct 'SkinInfo' from an off-heap 'Ptr SkinInfoC'. Reads joint
-- names + inverse-bind matrices via FFI. 'siBindShapeMatrix' and
-- 'siAltInvBindMats' are placeholder-populated (grep-verified unused).
reconstructSkinInfo :: Ptr SkinInfoC -> IO (Maybe SkinInfo)
reconstructSkinInfo p
  | p == nullPtr = pure Nothing
  | otherwise = do
      count <- c_skin_info_get_joint_count p
      if count == 0
        then pure Nothing
        else do
          names <- mapM (\i -> do
            nPtr <- c_skin_info_get_joint_name p (fromIntegral i)
            if nPtr == nullPtr then pure "" else peekCString nPtr
            ) [0 .. fromIntegral count - 1 :: Int]
          matsPtr <- c_skin_info_get_inv_bind_matrices_ptr p
          mats <-
            if matsPtr == nullPtr
              then pure []
              else mapM (\i -> peekM44FromCFloat (matsPtr `plusPtr` (i * 64)))
                        [0 .. fromIntegral count - 1 :: Int]
          pure $ Just SkinInfo
            { siBindShapeMatrix = identityM44
            , siJointNames = names
            , siInvBindMatrices = mats
            , siAltInvBindMats = Nothing
            }

-- | Convert @[(Int, Int)]@ → @[MeshBuffersRange]@ (C-layout).
rangesToC :: [(Int, Int)] -> [MeshBuffersRange]
rangesToC = map (\(s, c) -> MeshBuffersRange (fromIntegral s) (fromIntegral c))

-- | Build a populated 'LODBuffersC' POD from a Haskell 'LODBuffers' + a
-- caller-provided ranges pointer (must be valid for the FFI-call duration).
lodToC :: LODBuffers -> Ptr MeshBuffersRange -> LODBuffersC
lodToC lb rangesPtr = LODBuffersC
  { lcbPresent       = 1
  , lcbVertexBuffer  = lbVertexBuffer lb
  , lcbIndexBuffer   = lbIndexBuffer lb
  , lcbIndexCount    = lbIndexCount lb
  , lcbSubmeshCount  = fromIntegral (length (lbSubmeshRanges lb))
  , lcbSubmeshRanges = rangesPtr
  }

-- | Run @action@ with a @Ptr LODBuffersC@. Passes 'nullPtr' when LOD absent.
-- Allocates the ranges array for the LOD via 'withArray', then 'with' the
-- POD struct; both stay valid for the duration of @action@.
withMaybeLOD :: Maybe LODBuffers -> (Ptr LODBuffersC -> IO r) -> IO r
withMaybeLOD Nothing   action = action nullPtr
withMaybeLOD (Just lb) action =
  withArray (rangesToC (lbSubmeshRanges lb)) $ \rngP ->
    with (lodToC lb rngP) action

-- | Convert 'M44 Float' → 16 col-major 'CFloat's for C-side storage.
m44ToColMajorCFloats :: M44 Float -> [CFloat]
m44ToColMajorCFloats (V4 (V4 c0r0 c1r0 c2r0 c3r0)
                         (V4 c0r1 c1r1 c2r1 c3r1)
                         (V4 c0r2 c1r2 c2r2 c3r2)
                         (V4 c0r3 c1r3 c2r3 c3r3)) =
  map CFloat
    [ c0r0, c0r1, c0r2, c0r3
    , c1r0, c1r1, c1r2, c1r3
    , c2r0, c2r1, c2r2, c2r3
    , c3r0, c3r1, c3r2, c3r3
    ]

-- | Marshal a 'SkinInfo' through 'withCString' + 'withArray' such that C
-- pointers remain valid for the duration of @action@. Provides
-- (jointCount, namesArrayPtr, invBindMatsPtr, altInvBindMatsPtr). The latter
-- three may be 'nullPtr' when absent.
withSkinInfoC
  :: SkinInfo
  -> ((Word32, Ptr CString, Ptr CFloat, Ptr CFloat) -> IO r)
  -> IO r
withSkinInfoC si action =
  let names0  = siJointNames si
      invs0   = siInvBindMatrices si
      altMs0  = siAltInvBindMats si
      -- C-6 fix: c_mesh_buffers_create reads `count` joint names and 16*count
      -- floats from each matrix array (mesh_cache.cpp memcpy 16*joint_count).
      -- decodeSkinInfo can produce fewer inverse-bind matrices than joint
      -- names (a malformed/attacker-supplied rigged mesh with a short/non-array
      -- inverse_bind_matrix entry), so passing count = length names drove a
      -- C-side OOB heap read of 16*(names-matrices) floats past the marshalled
      -- array. Clamp count to the SHORTEST array we actually marshal, and
      -- truncate every array to exactly that length so the C reads stay in
      -- bounds. (Well-formed meshes have all lists equal length ⇒ no-op.)
      countI  = case altMs0 of
                  Just altMs -> minimum [length names0, length invs0, length altMs]
                  Nothing    -> min (length names0) (length invs0)
      count   = fromIntegral countI :: Word32
      names   = take countI names0
      matFs   = concatMap m44ToColMajorCFloats (take countI invs0)
      altFs   = case altMs0 of
                  Just altMs -> concatMap m44ToColMajorCFloats (take countI altMs)
                  Nothing    -> []
  in withMany withCString names $ \namePtrs ->
       withArray namePtrs $ \namesArr ->
         withArray matFs $ \matsArr ->
           if null altFs
             then action (count, namesArr, matsArr, nullPtr)
             else withArray altFs $ \altArr ->
               action (count, namesArr, matsArr, altArr)

-- | Promote decoded mesh to GPU buffers + off-heap handle. Main-thread only.
-- Session-22 Variant B: returns 'MeshBuffersH' instead of 'MeshBuffers'.
--
-- Flow: (1) create high-LOD VB/IB via 'rendererCreateBuffer' (existing
-- in-process path), (2) create lower-LOD VB/IBs, (3) marshal submesh ranges
-- + skin info + LOD structs through nested @with@-scopes, (4) call
-- 'c_mesh_buffers_create' to allocate the C-side handle with refcount=1.
promoteDecodedToGPU :: DecodedMesh -> IO (Maybe MeshBuffersH)
promoteDecodedToGPU dm = do
  let isRigged = dmIsRigged dm
  highResult <-
    if isRigged
      then do
        let skinnedV = dmSkinnedVerts dm
            vertCount = VS.length skinnedV
            vertByteSize = vertCount * sizeOf (undefined :: SkinnedPBRVertex)
        if vertCount == 0
          then pure Nothing
          else do
            -- VQUANT: type 2 = rigged records -> the engine's skinned upload (skin_vertex_gpu.h).
            vb <- VS.unsafeWith skinnedV $ \p ->
              rendererCreateBuffer skinnedVertexBufferType (fromIntegral vertByteSize) (castPtr p)
            let idxs = dmIdxs dm
                idxCount = VS.length idxs
                idxByteSize = idxCount * sizeOf (undefined :: Word16)
            ib <- VS.unsafeWith idxs $ \p ->
              rendererCreateBuffer 1 (fromIntegral idxByteSize) (castPtr p)
            finishHighPair vb ib idxCount
      else do
        let staticV = dmStaticVerts dm
            vertCount = VS.length staticV
            vertByteSize = vertCount * sizeOf (undefined :: PBRVertex)
        if vertCount == 0
          then pure Nothing
          else do
            vb <- VS.unsafeWith staticV $ \p ->
              rendererCreateBuffer 0 (fromIntegral vertByteSize) (castPtr p)
            let idxs = dmIdxs dm
                idxCount = VS.length idxs
                idxByteSize = idxCount * sizeOf (undefined :: Word16)
            ib <- VS.unsafeWith idxs $ \p ->
              rendererCreateBuffer 1 (fromIntegral idxByteSize) (castPtr p)
            finishHighPair vb ib idxCount
  case highResult of
    Nothing -> pure Nothing
    Just (vb, ib, ic) -> do
      -- Per-LOD atlas residency: when the reconciler owns rigged LOD residency, upload
      -- ONLY the HIGH LOD as the single resident (main) slot — the reconciler swaps it
      -- to a distance-appropriate LOD per-frame via decode-on-demand. Skipping the 3
      -- lower-LOD uploads here is the ~4×-headroom collapse on the dominant ~98% rigged
      -- atlas (the 3 lower LODs were pure wasted atlas under the force-dist-0 draw path).
      let skipLowerUploads = lodReconcilerEnabled && isRigged
          promoteLower mLOD = if skipLowerUploads then pure Nothing
                              else maybe (pure Nothing) (promoteLODToGPU isRigged) mLOD
      medLB   <- promoteLower (dmMediumLOD dm)
      lowLB   <- promoteLower (dmLowLOD dm)
      lowstLB <- promoteLower (dmLowestLOD dm)
      -- Task #7 Option B coverage probe: for rigged meshes, record which lower LODs
      -- are actually present (passed the submesh-count guard) — tells us whether
      -- distance-LOD can shrink the atlas before we trust the selection.
      when isRigged $ bumpRiggedLodPresence
        (maybe False (const True) (dmMediumLOD dm))
        (maybe False (const True) (dmLowLOD dm))
        (maybe False (const True) (dmLowestLOD dm))
      let highRanges = rangesToC (dmRanges dm)
          rangeCount = fromIntegral (length highRanges) :: Word32
          mSkin      = if isRigged then dmSkinInfo dm else Nothing
          isRigW8    = if isRigged then 1 else 0 :: Word8
      -- Nested marshaling scopes; c_mesh_buffers_create copies inputs before
      -- returning, so pointers only need to be valid across the single call.
      ptr <- withArray highRanges $ \rangesPtr ->
        withMaybeLOD medLB   $ \medP ->
        withMaybeLOD lowLB   $ \lowP ->
        withMaybeLOD lowstLB $ \lowestP ->
          case mSkin of
            Nothing ->
              c_mesh_buffers_create vb ib ic rangesPtr rangeCount isRigW8
                nullPtr
                0 nullPtr nullPtr nullPtr
                medP lowP lowestP
            Just si ->
              withSkinInfoC si $ \(jc, namesArr, matsArr, altArr) ->
                c_mesh_buffers_create vb ib ic rangesPtr rangeCount isRigW8
                  nullPtr
                  jc namesArr matsArr altArr
                  medP lowP lowestP
      if ptr == nullPtr
        then pure Nothing
        else pure (Just (MeshBuffersH ptr))

-- ============================================================================
-- Per-LOD atlas residency reconciler (OPENGIRL_LOD_RECONCILER, default OFF)
--
-- yeuph's atlas design (NOT a bigger atlas): keep only ONE distance-appropriate
-- LOD resident in the GPU vertex atlas per rigged mesh, and swap it as the camera
-- moves. Collapses rigged meshes from 4-uploaded-LODs to 1, and lets distant
-- avatars draw a low LOD (~97% smaller) — the dominant ~98% rigged atlas comes off
-- the severePressure-BYPASS pin (the dense-scene "black on turn" / missing-mesh).
--
-- Storage = DECODE-ON-DEMAND (yeuph's call; NOT a ~580MB warm host store): on swap,
-- re-decode just the target LOD from the disk-cached raw asset (decodeMeshAssetSingleLOD
-- skips the strict, expensive HIGH decode). Render-thread only (snapshot init +
-- reconcile + clearMeshCache all run there, so the CAFs need no atomics); old GPU
-- buffers freed via the engine's FIF-deferred queue inside c_mesh_buffers_swap_active_lod;
-- no forkIO.
-- ============================================================================

-- | Flag: enable single-resident-LOD upload + the per-frame swap reconciler.
-- DEFAULT-ON (yeuph 2026-06-05 bells-and-whistles baseline — validated: gets the
-- TestVenue atlas off the 100% pin). Opt OUT with OPENGIRL_LOD_RECONCILER=0.
{-# NOINLINE lodReconcilerEnabled #-}
lodReconcilerEnabled :: Bool
lodReconcilerEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_RECONCILER"
  pure $! mv /= Just "0"

-- | Whether the geometry-oracle / marker-extraction diagnostic is active. When OFF
-- (normal viewer use — the default), no oracle export path runs. C5 cache-migration
-- DELETED the per-mesh oracle vertex/scale caches entirely (they lost their sole writer
-- in C3/C4 — decode now runs in C++ on the render thread and never retains a DecodedMesh
-- on the GHC heap — so they could only ever read empty). This flag still gates the
-- pixel-mode G-buffer export (triggerOracleExport in OpenGirl.hs), which is unaffected.
#ifdef BG_DEV_TOOLS
{-# NOINLINE oracleEmitEnabled #-}
oracleEmitEnabled :: Bool
oracleEmitEnabled = unsafePerformIO $ do
  d <- lookupEnv "OPENGIRL_GEOMETRY_ORACLE_DIR"
  m <- lookupEnv "OPENGIRL_MARKER_EXTRACTION_ONLY"
  s <- lookupEnv "OPENGIRL_GEOMETRY_ORACLE_SCHEDULED_MARKERS"
  pure $! isJust d || isJust m || isJust s
#else
-- [DEVTOOLS] user flavor: the geometry oracle is dev-only, so it is never active.
{-# INLINE oracleEmitEnabled #-}
oracleEmitEnabled :: Bool
oracleEmitEnabled = False
#endif

-- | Max LOD swaps attempted per frame (each = a disk read + single-LOD decode + GPU
-- upload, on the render thread). Bounds the per-frame reconcile cost; the working set
-- converges over a few frames of movement. Env OPENGIRL_LOD_SWAP_BUDGET (default 12).
{-# NOINLINE lodSwapBudget #-}
lodSwapBudget :: Int
lodSwapBudget = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_SWAP_BUDGET"
  pure $! case mv >>= readInt of
    Just n | n > 0 -> n
    _              -> 96  -- yeuph 2026-06-21: 12->96, converge LOD migration in ~200 frames not ~1560 (the slow FPS climb). Real fix = upload-side LOD selection.
  where readInt s = case reads s of [(n, "")] -> Just (n :: Int); _ -> Nothing

-- | Async LOD-swap decode pipeline (step 13): max staged LOD swaps APPLIED per
-- render frame (each apply = a render-side gate + GPU buffer-create + main-slot
-- splice; the disk-read + decode already happened OFF the render thread on a
-- worker). Bounds the per-frame render-thread cost of the drain stage. The
-- dispatch budget stays 'lodSwapBudget' (96, untouched). Env
-- OPENGIRL_LOD_APPLY_BUDGET (default 96).
{-# NOINLINE lodApplyBudget #-}
lodApplyBudget :: Int
lodApplyBudget = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_APPLY_BUDGET"
  pure $! case mv >>= readInt of
    Just n | n > 0 -> n
    _              -> 96
  where readInt s = case reads s of [(n, "")] -> Just (n :: Int); _ -> Nothing

-- Rung 3: residency/high-count, memo, locked, in-flight and cooldown now live
-- on MeshBuffersC_S. State lifetime is the handle lifetime; no cadence prune.
-- TP preserves handles and state. The worker carries only UUID/level/count/epoch.

-- ---------------------------------------------------------------------------
-- C2 cache-migration: engine UUID -> MeshBuffersC_S* map (additive foundation).
-- ---------------------------------------------------------------------------

-- | Render-thread already-registered gate for the engine UUID->handle map. Bounds
-- the per-frame register pass to O(new-promotions/frame) (single-digit on load/churn,
-- ~0 steady-state) instead of O(all-CEReady) g_live_mesh_mutex acquisitions/frame —
-- honors the HARD constraint against a new render hot-loop lock. Cleared in
-- clearMeshCache (the engine map self-cleans via the per-entry releases there; this
-- just re-arms the Haskell-side gate for the new region). Render-thread-only CAF.
{-# NOINLINE mcRegisteredUuids #-}
mcRegisteredUuids :: IORef (Set.Set LLUUID)
mcRegisteredUuids = unsafePerformIO (newIORef Set.empty)

-- | Marshal a UUID + handle into the engine UUID->MeshBuffersC_S* map. Called at
-- every CEReady binding site (the register ships default-ON — the map IS the C2
-- deliverable). The engine self-cleans on release, so there is NO Haskell-side
-- unregister: any path that turns a registered CEReady handle into CEFailed MUST
-- route through c_mesh_buffers_release first (release erases g_mesh_by_uuid), and
-- LOD swap mutates the handle IN PLACE (same pointer) so it needs no re-register.
meshRegisterUuid :: LLUUID -> MeshBuffersH -> IO ()
meshRegisterUuid k (MeshBuffersH p) =
  BS.useAsCString (uuidBytes k) (\cp -> c_mesh_register_uuid (castPtr cp) p)

-- | C3 cache-migration: push a fetched mesh's raw bytes into the engine C++
-- staging queue (the worker->render handoff that replaces the heavy-lazy CEAsset
-- write into the shared TVar — the [MIP-BLIT] AV cure). The engine COPIES the
-- bytes, so the off-heap ByteString may die the instant this returns (no UAF —
-- 'BS.useAsCStringLen' keeps it alive across the memcpy-in-push). @gen@ is the TP
-- generation stamp; @unp@=1 routes the render to the Haskell decode (rg==-1).
-- Returns 1=accepted, 0=rejected (queue full → the caller pauses + retries; it must
-- NOT re-fetch). Worker-thread call (any HEC) — the push takes only the LEAF
-- g_mesh_staging_mutex, never the shared Haskell TVar.
-- M84 PIN_SOLE_FORCER(initial-mesh-payload), shared by every producer.
-- PIN_SEQ(initial-mesh-create): fetch-decode -> queue-commit; queue waiting does
-- not hold one of the two decode permits.
stageInitialMesh :: MeshCache -> LLUUID -> BS.ByteString -> Int -> Word8 -> IO Bool
stageInitialMesh mc k bs gen rawKind
  | not meshCreateAsyncEnabled || rawKind /= meshPayloadRawEngine = pushRaw
  | otherwise = do
      (blob, blobLen) <- bracket_
        (waitQSem meshCreateDecodeSem)
        (signalQSem meshCreateDecodeSem) $
        BS.useAsCStringLen bs $ \(p, l) ->
          alloca $ \lenP -> alloca $ \reasonP -> do
            poke lenP 0
            poke reasonP 0
            b <- c_mesh_create_decode_to_blob
                   (castPtr p) (fromIntegral l) lenP reasonP
            n <- peek lenP
            pure (b, n)
      if blob == nullPtr || blobLen == 0
        then pushRaw
        else pushPrepared blob blobLen `finally` c_mesh_create_blob_free blob
  where
    sourceLen = fromIntegral (BS.length bs)

    pushRaw = BS.useAsCString (uuidBytes k) $ \up ->
      BS.useAsCStringLen bs $ \(p, l) ->
        let loop = do
              curGen <- readIORef (mcGeneration mc)
              if curGen /= gen
                then pure False
                else do
                  accepted <- c_mesh_staging_push
                    (castPtr up) (castPtr p) (fromIntegral l)
                    (fromIntegral gen) rawKind
                  if accepted == 0
                    then threadDelay 8000 >> loop
                    else pure True
        in loop

    pushPrepared blob blobLen =
      BS.useAsCString (uuidBytes k) $ \up ->
        let loop = do
              curGen <- readIORef (mcGeneration mc)
              if curGen /= gen
                then pure False
                else do
                  accepted <- c_mesh_staging_push_prepared
                    (castPtr up) blob blobLen sourceLen (fromIntegral gen)
                  if accepted == 0
                    then threadDelay 8000 >> loop
                    else pure True
        in loop

requeueInitialMesh :: LLUUID -> MeshStagedItemC -> IO Bool
requeueInitialMesh k it
  | msiPayloadKind it == meshPayloadCpuBlob =
      (/= 0) <$> c_mesh_staging_requeue_prepared (msiBytes it)
  | otherwise = do
      BS.useAsCString (uuidBytes k) $ \up ->
        c_mesh_staging_requeue
          (castPtr up) (msiBytes it) (msiLen it) (msiGen it)
          (msiPayloadKind it)
      pure True

-- | C4 cache-migration: BS-using wrappers over the engine RESOLVED + worker-CLAIM +
-- terminal-DROP FFI (the leaf c_mesh_* imports take raw Ptr Word8). Mirror the C1
-- texture claim/perm-drop wrappers. The render builds the requestMeshesPump `needed`
-- filter from these so it is off the shared mcEntries TVar for those classes. The
-- snapshots use the C1 grow-and-retry alloca idiom (16384 init cap, double on truncation).
rendererMeshTryClaim :: BS.ByteString -> IO Bool
rendererMeshTryClaim u16 =
  BS.useAsCString u16 $ \p -> (/= 0) <$> c_mesh_try_claim (castPtr p)

rendererMeshReleaseClaim :: BS.ByteString -> IO ()
rendererMeshReleaseClaim u16 =
  BS.useAsCString u16 $ \p -> c_mesh_release_claim (castPtr p)

rendererMeshClearClaims :: IO ()
rendererMeshClearClaims = c_mesh_clear_claims

rendererMeshMarkDropped :: BS.ByteString -> IO ()
rendererMeshMarkDropped u16 =
  BS.useAsCString u16 $ \p -> c_mesh_mark_dropped (castPtr p)

rendererMeshClearDropped :: IO ()
rendererMeshClearDropped = c_mesh_clear_dropped

-- | Change C (2026-07-11 request republish-skip): the CHEAPEST mesh-side
-- "did the engine resolved/inflight/dropped state move" signal — a pair of raw
-- scalar atomic loads, NOT a Set build. Compared frame-to-frame in
-- 'requestAssetDownloads' to decide whether to re-run the full republish (which
-- rebuilds FOUR engine UUID snapshots into Sets). Both terms are monotone-ish
-- proxies over the engine mesh pipeline:
--   * mesh_staging_bytes         — bytes queued in the worker→render staging queue;
--     moves whenever a mesh is pushed (inflight grows) or drained (resolves).
--   * tier_transition_completed_gen — bumps at each FIF-deferred HOT finalize
--     (a mesh became resident = resolved-state moved).
-- Neither serializes the fetch workers (unlike the snapshot copies). A missed
-- transition self-heals via the mod-30 backstop + the every-frame arrival pump,
-- so an imperfect-but-cheap signal is the correct trade here (do NOT add a new
-- engine export for a perfect one this increment).
{-# INLINE meshRequestChangeSignal #-}
meshRequestChangeSignal :: IO (Word64, Word64)
meshRequestChangeSignal =
  (,) <$> c_mesh_staging_bytes <*> c_mesh_cache_get_tier_transition_completed_gen

rendererMeshSnapshotResolved :: IO [BS.ByteString]
rendererMeshSnapshotResolved = goSnap c_mesh_snapshot_resolved

rendererMeshSnapshotInFlight :: IO [BS.ByteString]
rendererMeshSnapshotInFlight = goSnap c_mesh_snapshot_inflight

rendererMeshSnapshotDropped :: IO [BS.ByteString]
rendererMeshSnapshotDropped = goSnap c_mesh_snapshot_dropped

rendererMeshStagingSnapshotUuids :: IO [BS.ByteString]
rendererMeshStagingSnapshotUuids = goSnap c_mesh_staging_snapshot_uuids

-- | Shared grow-and-retry bulk-UUID snapshot driver (C1 alloca idiom): the engine
-- returns the TOTAL count (>= written when capped at maxOut); grow + retry on truncate.
goSnap :: (Ptr Word8 -> Word32 -> IO Word32) -> IO [BS.ByteString]
goSnap fn = go 16384
  where
    go cap =
      allocaBytes (cap * 16) $ \buf -> do
        total <- fromIntegral <$> fn buf (fromIntegral cap)
        if total > cap
          then go (total + 1024)
          else mapM (peekUUID buf) [0 .. total - 1]
    peekUUID buf i =
      BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

-- ============================================================================
-- Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator
-- ============================================================================

-- | Drain cap for 'drainBufferSwapped'. 1024 retired meshes/frame is far above any
-- realistic per-frame warm-release burst; if the accumulator ever exceeds it the cap
-- is detected (capHit) and the frame falls back to a full draw rebuild (the accumulator
-- is cleared on drain, so we can NOT grow-and-retry — capping is the safe path).
evictDrainCap :: Word32
evictDrainCap = 1024

-- | Drain the engine warm-release buffer-swapped accumulator: the UUIDs of meshes whose
-- GPU buffers were just retired by a warm release. Returns (uuids, capHit). capHit is True
-- iff the engine reported MORE pending than 'evictDrainCap' (we copied only the cap and the
-- caller must full-rebuild that frame). The accumulator is cleared by the drain regardless.
-- Render-thread only.
{-# INLINE drainBufferSwapped #-}
drainBufferSwapped :: Word32 -> IO ([LLUUID], Bool)
drainBufferSwapped maxOut =
  allocaBytes (fromIntegral maxOut * 16) $ \buf -> do
    total <- c_mesh_cache_drain_buffer_swapped buf maxOut
    let capHit = total > maxOut
        n      = fromIntegral (min total maxOut)
    uuids <- mapM (\i -> uuidFromBytes <$>
                           BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16))
                  [0 .. n - 1]
    pure (catMaybes uuids, capHit)

-- | Drop the engine warm-release buffer-swapped accumulator without reading it (TP reset —
-- the new region's draw set is unrelated to the old region's evicts). Render-thread only.
{-# INLINE resetBufferSwapped #-}
resetBufferSwapped :: IO ()
resetBufferSwapped = c_mesh_cache_reset_buffer_swapped

-- | Stage-4 freed-buffer FIX (2026-06-21): drain the avatar LIDs whose committed SkinnedMesh
-- records were just erased by the engine at a retire chokepoint (LOD swap / warm release).
-- Returns the LIDs (capped at maxOut). The accumulator is cleared by the drain regardless;
-- if the engine reported MORE than maxOut we silently keep only the cap (the union into
-- evictDelta is additive — a residual is covered by the warm-release UUID fan + the periodic
-- frame%31 full refresh). Render-thread only. Mirrors 'drainBufferSwapped'.
{-# INLINE drainSkinnedRedispatch #-}
drainSkinnedRedispatch :: Word32 -> IO [Word32]
drainSkinnedRedispatch maxOut =
  allocaBytes (fromIntegral maxOut * 4) $ \buf -> do
    total <- c_mesh_cache_drain_skinned_redispatch buf maxOut
    let n = fromIntegral (min total maxOut)
    mapM (\i -> peekElemOff buf i) [0 .. n - 1]

-- | Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling of 'drainSkinnedRedispatch'.
-- Drains the object LIDs whose committed non-rigged draws were erased at a generic-release
-- chokepoint (warm-release / tier-finalize / TP-finalize → engine_scene_remove_nonrigged_by_buffer).
-- The render thread folds these into evictDelta so a KEPT in-frustum object whose buffer was
-- freed re-dispatches its draws fresh. Render-thread only.
--
-- ⚠️ ACCURACY (this lever is load-bearing WITHOUT a backstop — unlike the skinned drain):
--   * There is NO frame%31 backstop for stable in-frustum non-rigged objects (the v2Delta cull
--     lane is frustum-ENTERED-only — a kept object never re-enters), and NO warm-release UUID-fan
--     backstop for MESH objects on a meshBufs==Nothing frame. nrRedispatch IS the recovery for
--     tier/TP erases of kept objects.
--   * For a MESH object (soMeshID=Just) the erase-frame re-emit is usually a NO-OP: a freed/demoted
--     buffer ⇒ mesh not HOT ⇒ meshBufs==Nothing ⇒ the draw-loop emits nothing; the object re-adds
--     on mesh re-residency (uploadAffectedLids/the request pump over `visible`). This is correct
--     (an object must not draw while its mesh is non-resident) but it means recovery is on the
--     re-upload window, not "this frame".
--   * Two ways the lane-1 hole reopens: a cap-overflow (>maxOut LIDs dropped here) or
--     OPENGIRL_EVICT_DELTA=0 (the union that consumes this is gated). Both self-heal on re-entry/
--     re-upload but are NOT instantaneous.
--   * INCOMPATIBLE with the opt-in retained2C (OPENGIRL_RETAINED_2C=1) per-object dispatcher until
--     do2COrEmit force-emits evictDelta members — under that flag an erased object is kept-skipped
--     into a no-op UpdateTransform = permanent vanish (oracle-green). The default lane (retained2Cv2)
--     is safe; a startup WARN fires if retained2C is enabled (see OpenGirl.hs flag-read).
{-# INLINE drainNonRiggedRedispatch #-}
drainNonRiggedRedispatch :: Word32 -> IO [Word32]
drainNonRiggedRedispatch maxOut =
  allocaBytes (fromIntegral maxOut * 4) $ \buf -> do
    total <- c_mesh_cache_drain_nonrigged_redispatch buf maxOut
    let n = fromIntegral (min total maxOut)
    mapM (\i -> peekElemOff buf i) [0 .. n - 1]

-- | D4 cold-load carrier: drain the UUIDs of meshes that became READY this frame
-- (confirmed resident now, not last frame — engine draw_builder.cpp g_mesh_ready_uuids,
-- fed by engine_refeed_meshes_own). Returns the UUIDs (capped at maxOut; a truncated
-- list defers a few first-draws to the mod-31 backstop, not a correctness loss). The
-- queue is cleared by the drain regardless. Render-thread only. Mirrors
-- 'drainBufferSwapped'. NB: the C symbol lives in draw_builder.cpp (engine self-build),
-- not mesh_cache — it is a non-rigged retain-build concern; this is its functional home
-- alongside the sibling UUID/LID drains.
{-# INLINE drainMeshReadyUuids #-}
drainMeshReadyUuids :: Word32 -> IO [LLUUID]
drainMeshReadyUuids maxOut =
  allocaBytes (fromIntegral maxOut * 16) $ \buf -> do
    total <- c_engine_nr_drain_ready_uuids buf maxOut
    let n = fromIntegral (min total maxOut)
    uuids <- mapM (\i -> uuidFromBytes <$>
                           BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16))
                  [0 .. n - 1]
    pure (catMaybes uuids)

foreign import ccall unsafe "engine_nr_drain_ready_uuids"
  c_engine_nr_drain_ready_uuids :: Ptr Word8 -> Word32 -> IO Word32

-- | [JOURNALFIX] (2026-08-02, LOWS WAR battle 5) drain the ENGINE-SIDE twin of the
-- ready-UUID queue and get back the localIDs of every object that names one of those
-- textures, resolved C-side over the FAT scene store.
--
-- WHY THIS EXISTS. 'drainMeshReadyUuids' hands the caller raw UUIDs and the caller folds
-- them over `visible` matching soMeshID/soSculptID/soTextureIDs/soGLTFOverrides. The S6
-- slim marshal (157b795f, 2026-07-17) sets soTextureIDs = [] and soGLTFOverrides =
-- Map.empty for every non-avatar, non-self-HUD object, so the TEXTURE arms of that fold
-- match NOTHING for world prims. Both texture-keyed journals — the texture-ready refeed
-- (2026-07-05 bare-canopy fix) and the soft-alpha verdict-flip close (a2e80210, the
-- "[NRDRIFT-FIELD] material-class close") — have been published-and-dropped since that
-- date: the retained DrawCommand keeps a SUPERSEDED material handle (and a stale
-- renderLayer, since dc.renderLayer = softA ? 1 : layerForFace) until the mod-31 RESYNC
-- silently re-grounds it. That is the un-journaled content-mutation class the [NRDRIFT]
-- oracle measures at 0.135 fieldMism/1000 compared on master, census material|renderLayer.
--
-- Returns (ownerLids, totalOwners). totalOwners > length ownerLids = the cap truncated
-- (defers those heals to the RESYNC, same semantics as the sibling drains). The mesh /
-- sculpt fan is UNCHANGED and still runs Haskell-side — this is purely additive.
{-# INLINE drainReadyFanOwners #-}
drainReadyFanOwners :: Word32 -> IO ([Word32], Word32)
drainReadyFanOwners maxOut =
  allocaArray (fromIntegral maxOut) $ \buf ->
    alloca $ \totPtr -> do
      poke totPtr 0
      n <- c_engine_nr_ready_fan_owners buf maxOut totPtr
      total <- peek totPtr
      let k = fromIntegral (min n maxOut)
      lids <- mapM (peekElemOff buf) [0 .. k - 1]
      pure (lids, total)

foreign import ccall unsafe "engine_nr_ready_fan_owners"
  c_engine_nr_ready_fan_owners :: Ptr Word32 -> Word32 -> Ptr Word32 -> IO Word32

-- | src⑩d PIN_RENDER: coalesce committed material-resolution transitions, fan
-- their typed UUIDs to scene owners, and return the staged-owner latch for this
-- frame's draw-cache decision. UUIDs never cross into or drain through Haskell.
{-# INLINE prepareSkMaterialEvents #-}
prepareSkMaterialEvents :: IO Word32
prepareSkMaterialEvents = c_engine_sk_prepare_material_events

foreign import ccall unsafe "engine_sk_prepare_material_events"
  c_engine_sk_prepare_material_events :: IO Word32

-- | [JOURNALFIX] cumulative funnel: (UUIDs pushed into the fan queue, owner LIDs named,
-- output-cap overflows). Cumulative since process start — the last print is the leg total.
{-# INLINE journalFixStats #-}
journalFixStats :: IO (Word64, Word64, Word64)
journalFixStats =
  alloca $ \p -> alloca $ \o -> alloca $ \c -> do
    poke p 0; poke o 0; poke c 0
    c_engine_nr_journalfix_stats p o c
    (,,) <$> peek p <*> peek o <*> peek c

foreign import ccall unsafe "engine_nr_journalfix_stats"
  c_engine_nr_journalfix_stats :: Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

-- | [JOURNALFIX] blocker-2 attribution: (total ms inside the owner fan, worst single call,
-- number of calls that actually walked the store). Cumulative since process start. A cost
-- this small cannot explain a frame-time delta — which is the point of measuring it rather
-- than assuming it.
{-# INLINE journalFixCost #-}
journalFixCost :: IO (Double, Double, Word64)
journalFixCost =
  alloca $ \t -> alloca $ \m -> alloca $ \c -> do
    poke t 0; poke m 0; poke c 0
    c_engine_nr_journalfix_cost t m c
    (,,) <$> peek t <*> peek m <*> peek c

foreign import ccall unsafe "engine_nr_journalfix_cost"
  c_engine_nr_journalfix_cost :: Ptr Double -> Ptr Double -> Ptr Word64 -> IO ()

-- | Flag: enable the Stage 4 eviction-delta fold (drainBufferSwapped → evictDelta) + the
-- drawLoopList evict term. DEFAULT-ON; opt OUT with OPENGIRL_EVICT_DELTA=0 (a temporary
-- eyes-gate revert — the LOD-swap gen-bump in mesh_cache.cpp stays UNCONDITIONAL regardless,
-- a pure correctness improvement). Delete this flag after the soak-green + yeuph eyes gate.
{-# NOINLINE evictDeltaEnabled #-}
evictDeltaEnabled :: Bool
evictDeltaEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_DELTA"
  pure $! mv /= Just "0"

-- | Flag: enable the Stage 4 freed-buffer oracle (engine_committed_handles_validate after
-- commit; HALTs on a stale committed handle). DEFAULT-OFF / opt-IN (OPENGIRL_EVICT_ORACLE=1).
-- It is a DIAGNOSTIC / soak gate, NOT a ship-time guard: on detect it `error`s = HALTs the
-- process (a crash). Flipped default-OFF 2026-06-21 — it was wrongly default-on and HALTed a
-- live session when it caught a RESIDUAL freed-buffer the Stage-4 fix doesn't fully cover
-- (badCount=14 lane=2 under camera motion in a dense scene; validation scene had 0). Run with
-- =1 for soaks / when root-causing the residual. (The residual is a latent device-lost of the
-- same pre-existing rigged-LOD-swap class; oracle-off = no worse than pre-Stage-4 + the fix
-- reduces it. ROOT-CAUSE PENDING — async-arc correctness prereq.)
{-# NOINLINE evictOracleOn #-}
evictOracleOn :: Bool
evictOracleOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_EVICT_ORACLE"
  pure $! mv == Just "1"

-- ---------------------------------------------------------------------------
-- EVICTSPLIT (2026-08-17) — the reconcile's DO-NOTHING RATIO
-- ---------------------------------------------------------------------------
-- _EVICTSPLIT_PREREG_2026-08-17.md §1.3. 'lodPresMs' is the #1 interior row of
-- the #1 board row (2.831 ms of evictPass's 8.899), and the design's first
-- mechanism fork ("mass in enumeration -> incremental/sharded candidate
-- structure") is decided by ONE number this module has always computed and
-- never published: how many meshes the reconcile WALKS versus how many it
-- ACTS on.
--
-- Four counters, written once per reconcile pass (~1 render frame in 8):
--   examined   = Map.size nearestByMesh   -- unique in-frustum mesh UUIDs walked
--   survivors  = length survivors         -- passed the pure band/lock/cooldown filters
--   candidates = length candidates        -- ALSO passed the engine tier==HOT FFI gate
--   dispatched = inline swaps + queued jobs -- actually ACTED ON
--
-- Cumulative; drained (read-and-zero) by 'takeLodReconCounters' from the
-- eviction pass. MEASUREMENT ONLY: not one swap decision reads these.
{-# NOINLINE lodReconCountersRef #-}
lodReconCountersRef :: IORef (Int, Int, Int, Int)
lodReconCountersRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | Read-and-zero the reconcile walk/act counters. Called once per eviction
-- pass (Viewer.Frame.MeshEviction), mirroring the takeEvictionTimers idiom: the
-- zeroing is what makes a pass that ran no reconcile report 0 instead of
-- repeating the last reconcile's numbers.
takeLodReconCounters :: IO (Int, Int, Int, Int)
takeLodReconCounters = atomicModifyIORef' lodReconCountersRef (\c -> ((0,0,0,0), c))
{-# INLINE takeLodReconCounters #-}

-- | Min frames between consecutive LOD swaps of the SAME mesh (OPENGIRL_LOD_SWAP_COOLDOWN,
-- default 30). Bounds the per-mesh re-decode rate so stale-position jitter can't drive an
-- unbounded re-decode firehose.
{-# NOINLINE lodSwapCooldownFrames #-}
lodSwapCooldownFrames :: Int
lodSwapCooldownFrames = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_SWAP_COOLDOWN"
  pure $! case mv >>= (\s -> case reads s of [(n,"")] -> Just (n :: Int); _ -> Nothing) of
    Just n | n >= 0 -> n
    _               -> 30

-- ============================================================================
-- 2026-06-21 HEAP-LEAK FIX: bounded decoded-LOD cache for the reconciler swap.
--
-- HISTORICAL ROOT CAUSE: the pre-async reconciler re-read the .mesh asset and decoded the
-- target LOD on EVERY swap (decode-on-demand, yeuph's no-host-store design). Under
-- heavy camera movement (continuous orbit maxes it) avatars cross distance bands
-- constantly → a flood of re-decodes. The SYNTH-LOD swap-to-MEDIUM path
-- ('decodeAndSwapLODSynth') decode+decimates on the GHC heap → an UNBOUNDED ARR_WORDS
-- (pinned VS.Vector) climb (0→9GB live-measured); plus a per-swap off-heap asset read.
--
-- FIX (yeuph-approved 2026-06-21: "add the host store, do the right fix"): cache the
-- decoded (decimated) LOD per (meshUUID, level) so a RE-swap re-uploads the cached copy
-- with NO disk read and NO re-decode. The cache is a SMALL host store (decimated LODs
-- are ~73% smaller than HIGH), LRU-capped by bytes (~175MB default) so the GHC heap
-- stays BOUNDED, and pruned on TP + when meshes leave the resolved set so it can never
-- grow unbounded. Render-thread only (same discipline as 'residentLodRef') → no atomics.
-- ============================================================================
data LodCacheEntry = LodCacheEntry
  { lceRigged :: !Bool, lceDl :: !DecodedLOD, lceBytes :: !Int, lceUsed :: !Word64 }

{-# NOINLINE lodSwapCacheRef #-}
lodSwapCacheRef :: IORef (Map.Map (LLUUID, Int) LodCacheEntry)
lodSwapCacheRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE lodSwapCacheBytesRef #-}
lodSwapCacheBytesRef :: IORef Int
lodSwapCacheBytesRef = unsafePerformIO (newIORef 0)

-- | LRU byte cap (OPENGIRL_LOD_CACHE_MB; =0 disables the cache). DEFAULT 0 (OFF):
-- the retainer profile showed this cache holding ~924MB despite a 175MB cap —
-- `decodedLODBytes` under-measures the true retained size (the cached DecodedLOD
-- retains more than its forced vertex bytes), so the byte-cap never evicts. The cache
-- was meant to skip re-decimation but the REAL leak was bumpSynthLodStats (now fixed);
-- with that fixed the synth decode is transient, so the cache is net-negative (it
-- CONVERTS transient garbage into retained live data). Left in, gated, default-OFF —
-- re-enable with OPENGIRL_LOD_CACHE_MB=<n> only after the byte-accounting is corrected.
{-# NOINLINE lodSwapCacheCapBytes #-}
lodSwapCacheCapBytes :: Int
lodSwapCacheCapBytes = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_CACHE_MB"
  pure $! case mv >>= (\s -> case reads s of [(n,"")] -> Just (n :: Int); _ -> Nothing) of
    Just n | n >= 0 -> n * 1024 * 1024
    _              -> 0

decodedLODBytes :: DecodedLOD -> Int
decodedLODBytes dl =
  VS.length (dlSkinnedVerts dl) * sizeOf (undefined :: SkinnedPBRVertex)
  + VS.length (dlStaticVerts dl) * sizeOf (undefined :: PBRVertex)
  + VS.length (dlIdxs dl)        * sizeOf (undefined :: Word16)

-- | Cache lookup + LRU-touch (stamps lceUsed). Render-thread only.
lodCacheLookup :: (LLUUID, Int) -> Word64 -> IO (Maybe (Bool, DecodedLOD))
lodCacheLookup key curFrame
  | lodSwapCacheCapBytes <= 0 = pure Nothing
  | otherwise = do
      m <- readIORef lodSwapCacheRef
      case Map.lookup key m of
        Nothing -> pure Nothing
        Just e  -> do
          writeIORef lodSwapCacheRef $! Map.insert key e { lceUsed = curFrame } m
          pure (Just (lceRigged e, lceDl e))

-- | Insert (replacing any prior entry for this key) then evict the LRU entries until
-- the total is under the byte cap. Never evicts the just-inserted key. Render-thread only.
lodCacheInsert :: (LLUUID, Int) -> Bool -> DecodedLOD -> Word64 -> IO ()
lodCacheInsert key rigged dl curFrame
  | lodSwapCacheCapBytes <= 0 = pure ()
  | otherwise = do
      let (uuid,level)=key
      when (level==1) $ ES.withUUID uuid $ \up ->
        VS.unsafeWith (dlIdxs dl) $ \ip -> withArray (rangesToC (dlRanges dl)) $ \rp -> do
          let put vp bytes = ESR.cachePut up vp (fromIntegral bytes) ip (fromIntegral (VS.length (dlIdxs dl)))
                               rp (fromIntegral (length (dlRanges dl))) curFrame (fromIntegral lodSwapCacheCapBytes)
          if rigged then VS.unsafeWith (dlSkinnedVerts dl) $ \vp ->
                           put vp (VS.length (dlSkinnedVerts dl)*sizeOf (undefined :: SkinnedPBRVertex))
                    else VS.unsafeWith (dlStaticVerts dl) $ \vp ->
                           put vp (VS.length (dlStaticVerts dl)*sizeOf (undefined :: PBRVertex))
      let b = decodedLODBytes dl
      m0     <- readIORef lodSwapCacheRef
      bytes0 <- readIORef lodSwapCacheBytesRef
      let oldB = maybe 0 lceBytes (Map.lookup key m0)
          m1   = Map.insert key (LodCacheEntry rigged dl b curFrame) m0
          go bs m
            | bs <= lodSwapCacheCapBytes = (bs, m)
            | otherwise =
                case [ (k, e) | (k, e) <- Map.toList m, k /= key ] of
                  [] -> (bs, m)
                  xs -> let (k, e) = minimumBy (comparing (lceUsed . snd)) xs
                        in go (bs - lceBytes e) (Map.delete k m)
          (bytesF, mF) = go (bytes0 - oldB + b) m1
      writeIORef lodSwapCacheRef      $! mF
      writeIORef lodSwapCacheBytesRef $! bytesF

-- | Prune the cache to the live (resolved) mesh set; recompute the byte total.
-- Render-thread only. Mirrors the residentLodRef prune in runEngineLODReconcile.
lodCachePruneTo :: Set.Set LLUUID -> IO ()
lodCachePruneTo live = do
  m <- readIORef lodSwapCacheRef
  let m' = Map.filterWithKey (\(u, _) _ -> Set.member u live) m
  writeIORef lodSwapCacheRef      $! m'
  writeIORef lodSwapCacheBytesRef $! foldl' (\a e -> a + lceBytes e) 0 (Map.elems m')

-- | Drop the whole cache (TP). Render-thread only.
lodCacheClear :: IO ()
lodCacheClear = do
  ESR.cacheClear
  writeIORef lodSwapCacheRef Map.empty
  writeIORef lodSwapCacheBytesRef 0

-- | Close-range floor (OPENGIRL_LOD_NEAR_HIGH_M, default 16m): never coarsen a mesh
-- within this distance of the camera regardless of its (possibly tiny) per-part
-- radius. Small body parts (legs/hands, radius ~0.5m → HIGH threshold only ~4m) would
-- otherwise drop to a coarse LOD when the camera is a few meters back (3rd person) and
-- look spindly. Keeps the immediate vicinity — including near OTHER avatars — sharp.
-- 2026-07-05 near-tune step 1 (paired with riggedLodMinRadius 2.0->1.5 in
-- Frame/MeshEviction.hs): default 16 -> 12. Effective HIGH boundary =
-- max(lodNearHighM, feedRadius*8.3333) = max(12, 12.5) = 12.5m. At the old
-- 2.0m radius floor this knob was dead code (boundary held at 16.67m by the
-- radius term). Restore: OPENGIRL_LOD_NEAR_HIGH_M=16 + OPENGIRL_LOD_MIN_RADIUS_M=2.
{-# NOINLINE lodNearHighM #-}
lodNearHighM :: Float
lodNearHighM = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_NEAR_HIGH_M"
  pure $! case mv of
    Just s -> case reads s :: [(Float, String)] of
                [(n, "")] | n >= 0 -> n
                _                  -> 12.0
    _ -> 12.0

-- | Coarsest LOD level the reconciler is allowed to swap to (OPENGIRL_LOD_MAX_LEVEL,
-- default 1 = MEDIUM, clamped 0..3). yeuph's directive (2026-06-03 visual gate):
-- "never go below medium, ever." LL's LOW and especially LOWEST LODs drop/merge whole
-- submeshes → toothpicks, ovoids, disappearing skin bands — unacceptable even at
-- distance. Capping at MEDIUM keeps coarsening visually honest while still saving
-- substantial atlas (MEDIUM is a fraction of HIGH's vertex count). It also bounds the
-- stale-avatar-position failure mode: objectsRaw holds STALE positions for OTHER
-- avatars (only the self avatar is refreshed each frame), so a near avatar can compute
-- as far — with this cap the worst case is MEDIUM, not a lowest-LOD toothpick.
-- Set 3 to allow lowest (old behavior); 0 to disable coarsening entirely.
{-# NOINLINE lodMaxCoarseLevel #-}
lodMaxCoarseLevel :: Int
lodMaxCoarseLevel = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LOD_MAX_LEVEL"
  pure $! case mv of
    Just s -> case reads s :: [(Int, String)] of
                [(n, "")] | n >= 0 && n <= 3 -> n
                _                            -> 1
    _ -> 1

-- | Distance-appropriate LOD level, mirroring the engine selector thresholds
-- (engine/mesh_cache.cpp mesh_buffers_select_lod_impl: lodFactor=2.0, ratios
-- 0.24/0.06/0.03, radius floor 0.5m). 0=high (<8.33r), 1=medium (<33.33r),
-- 2=low (<66.67r), else 3=lowest. A close-range floor (lodNearHighM) forces HIGH
-- for anything near the camera so small near parts never go spindly, and the result
-- is capped at 'lodMaxCoarseLevel' (default MEDIUM) so we never show the broken
-- low/lowest tiers.
lodForDistance :: Float -> Float -> Int
lodForDistance dist radius
  | dist < lodNearHighM = 0
  | otherwise = min lodMaxCoarseLevel raw
  where
    r = if radius < 0.5 then 0.5 else radius
    raw | dist < r * 8.3333333  = 0
        | dist < r * 33.333333  = 1
        | dist < r * 66.666667  = 2
        | otherwise             = 3

-- | Outcome of a decode-on-demand LOD swap attempt.
data LODSwapOutcome
  = SwapDone           -- ^ uploaded + spliced into the resident slot
  | SwapRetry          -- ^ transient (asset not on disk / read or GPU-upload failure)
  | SwapIncompatible   -- ^ permanent (target LOD absent, or submesh count != HIGH)

-- | Splice a freshly-decoded LOD into a resident mesh's main slot. Uploads the new
-- VB/IB via promoteLODToGPU, then c_mesh_buffers_swap_active_lod atomically replaces
-- the main slot and FIF-defers the OLD GPU buffers (engine side). Caller MUST have
-- verified submesh count == HIGH. Render-thread only.
swapMeshLOD :: MeshBuffersH -> Bool -> DecodedLOD -> IO Bool
swapMeshLOD (MeshBuffersH p) isRigged dl = do
  mlb <- promoteLODToGPU isRigged dl
  case mlb of
    Nothing -> pure False
    Just lb -> do
      let ranges = rangesToC (lbSubmeshRanges lb)
          rc     = fromIntegral (length ranges) :: Word32
      r <- withArray ranges $ \rp ->
        ES.swapLevel p
          (lbVertexBuffer lb) (lbIndexBuffer lb) (lbIndexCount lb) rp rc 1
      pure (r == 0)

-- | Result of the read+decode stage of a LOD swap (kept separate from the GPU swap
-- so the decode can be fully forced inside an exception guard).
data DecodeResult
  = DecRetry                       -- ^ transient (missing/too-small/unreadable file)
  | DecIncompat                    -- ^ permanent (absent target LOD / submesh count != HIGH)
  | DecReady !Bool !DecodedLOD !(Maybe (Int, Int, Int))
    -- ^ decoded + structurally valid, ready to upload. The 'Maybe' carries
    -- synthetic-LOD stats @(submeshUndecimated, srcVerts, outVerts)@ when this was a
    -- decimated synth swap; 'Nothing' for an ordinary LL-LOD swap.

-- | Decode-on-demand swap of one mesh to a target LOD level. Re-decodes ONLY the
-- target LOD from the disk-cached raw asset (no HIGH decode), guards submesh count
-- == HIGH (TE binding), then swaps. Render-thread only.
--
-- CRASH GUARD (2026-06-03, observed FSI-TP cold-load crash): the read+decode runs
-- inside 'try' AND the decoded vectors are forced THERE (evaluate), because a region
-- cold-load can have a download worker mid-writing this disk-cache file → we read a
-- TRUNCATED asset → 'Zlib.decompress' throws when the strict submesh vectors force it.
-- An uncaught exception on the render thread crashes the viewer; here it degrades to a
-- safe retry. The GPU swap runs only on a fully-forced, valid LOD, so it can't hit a
-- decompression exception (no buffer leak).
decodeAndSwapLOD :: MeshCache -> LLUUID -> MeshBuffersH -> Int -> Int -> IO LODSwapOutcome
decodeAndSwapLOD mc uuid h@(MeshBuffersH hp) highCount targetLevel = do
  let isSynth = synthLowLodEnabled && targetLevel == 1
      path    = diskCachePath mc uuid
  -- HEAP-LEAK FIX (2026-06-21): consult the bounded decoded-LOD cache FIRST. A hit
  -- re-swaps the cached (decimated) LOD with NO disk read + NO re-decode — exactly the
  -- per-swap re-decode that was the unbounded ARR_WORDS leak under orbit. Synth (MEDIUM)
  -- only; the non-synth LOW/LOWEST path stays the C++ off-heap fused swap below.
  curFrame  <- readTVarIO (mcRenderFrame mc)
  cachedHit <- if isSynth then lodCacheLookup (uuid, targetLevel) curFrame else pure Nothing
  case cachedHit of
   Just (rgC, dlC) -> do
     okC <- swapMeshLOD h rgC dlC
     pure (if okC then SwapDone else SwapRetry)
   Nothing -> do
    exists <- doesFileExist path
    if not exists then pure SwapRetry
    else if isSynth
      then decodeAndSwapLODSynth mc uuid h highCount   -- decodes + CACHES + swaps
      else do
        -- NON-SYNTH default path (2026-06-13 ~10GB ARR_WORDS-torrent fix): decode the
        -- EXACT target LOD OFF-HEAP in C++ and splice it in — NO transient GHC-heap
        -- VS.Vector. decode_asset_to_cpu NEVER throws (returns a code), so a truncated
        -- cold-load file degrades to code 1 (retry). The 'try' stays belt-and-braces:
        -- readFileOffHeap can throw on disk I/O and must degrade to SwapRetry, not crash
        -- the render thread. targetLevel maps 0=high/1=medium/2=low/3=lowest (== the old
        -- lodName case). The C++ guards submesh-count==HIGH + no empty range internally.
        r <- try $ do
               asset <- readFileOffHeap path
               if BS.length asset < 32
                 then pure (1 :: Int32)   -- too small / mid-write -> retry code
                 else BS.useAsCStringLen asset $ \(p, l) ->
                        c_mesh_buffers_swap_active_lod_from_asset
                          hp (castPtr p) (fromIntegral l)
                          (fromIntegral targetLevel) (fromIntegral highCount)
        case (r :: Either SomeException Int32) of
          Left _  -> pure SwapRetry          -- read/FFI threw -> safe retry
          Right 0 -> pure SwapDone
          Right 1 -> pure SwapRetry
          Right _ -> pure SwapIncompatible   -- 2 (and any other non-0/1)

-- | Synthetic distance-LOD swap (OPENGIRL_SYNTH_LOD, default-off): source HIGH (the
-- artist ground-truth), grid-weld-decimate it on the GHC heap, REPLACING LL's broken
-- MEDIUM. KEPT on the Haskell decode path — the C++ fused entry handles only the
-- non-synth default. Crash-guarded exactly as the original (try + evaluate force the
-- lazy Zlib decompress of a possibly-truncated cold-load file).
decodeAndSwapLODSynth :: MeshCache -> LLUUID -> MeshBuffersH -> Int -> IO LODSwapOutcome
decodeAndSwapLODSynth mc uuid h highCount = do
  let path = diskCachePath mc uuid
  decoded <- try $ do
    asset <- readFileOffHeap path
    if BS.length asset < 32
      then pure DecRetry
      else case decodeMeshAssetSingleLOD asset "high_lod" of
        Nothing -> pure DecIncompat
        Just (rigged, bsm, mSkin, lodRaw)
          | length (mlSubmeshes lodRaw) /= highCount -> pure DecIncompat
          | otherwise ->
              let (l, undec) = decimateMeshLODGridWeldStats synthCellFrac lodRaw
                  srcV = sum (map (VS.length . msVertices) (mlSubmeshes lodRaw))
                  outV = sum (map (VS.length . msVertices) (mlSubmeshes l))
              in case decodeMeshLODSimple rigged bsm mSkin l of
                   Nothing -> pure DecIncompat
                   Just dl
                     | length (dlRanges dl) /= highCount -> pure DecIncompat
                     | any ((== 0) . snd) (dlRanges dl) -> pure DecIncompat
                     | otherwise -> do
                         _ <- evaluate (dlSkinnedVerts dl `seq` dlStaticVerts dl
                                        `seq` dlIdxs dl `seq` ())
                         pure (DecReady rigged dl (Just (undec, srcV, outV)))
  case (decoded :: Either SomeException DecodeResult) of
    Left _            -> pure SwapRetry
    Right DecRetry    -> pure SwapRetry
    Right DecIncompat -> pure SwapIncompatible
    Right (DecReady rigged dl mStat) -> do
      -- HEAP-LEAK FIX: cache the decimated MEDIUM LOD (level 1) so a later swap back to
      -- MEDIUM for this mesh (the orbit re-entry case) reuses it with no disk read + no
      -- re-decode. Bounded LRU → the GHC heap stays capped.
      curFrame <- readTVarIO (mcRenderFrame mc)
      lodCacheInsert (uuid, 1) rigged dl curFrame
      ok <- swapMeshLOD h rigged dl
      when ok $ case mStat of
        Just (undec, srcV, outV) -> bumpSynthLodStats undec srcV outV
        Nothing                  -> pure ()
      pure (if ok then SwapDone else SwapRetry)

-- | Occlusion culling: decode a mesh's HIGH-LOD rest-pose geometry on demand from
-- the disk cache (positions+normals in 'dmSkinnedVerts'/'dmStaticVerts', submesh
-- ranges in 'dmRanges'), OUTSIDE the render/upload path. Pure decode; BSM is applied
-- but the per-submesh NormalizedScale is NOT (i.e. the verts are in RENDER space —
-- the space where a body and its garments provably align on screen — so two meshes'
-- positions are directly comparable). HIGH LOD preserves full submesh structure so the
-- decoded 'dmRanges' index order matches the rendered face index (caller still guards
-- on a submesh-count match before trusting alignment).
--
-- Crash-guarded exactly like 'decodeAndSwapLOD': a region cold-load can have a download
-- worker mid-writing this disk-cache file → a truncated read → 'Zlib.decompress' throws
-- when the strict submesh vectors force. The 'try' + 'evaluate' forces the vectors HERE
-- and degrades any failure to 'Nothing' (no render-thread crash). Returns 'Nothing' if
-- not yet disk-cached or on any decode failure. Render-thread safe.
-- | Occlusion off-thread worker: return the RAW disk-cached .mesh asset bytes
-- (off the GHC heap, via 'readFileOffHeap') WITHOUT decoding. The C++ occlusion
-- worker decodes them itself on its own thread (decode_asset_to_cpu). 'Nothing'
-- if not yet disk-cached, too small, or any read error. Render-thread safe.
readMeshAssetForOcclusion :: MeshCache -> LLUUID -> IO (Maybe BS.ByteString)
readMeshAssetForOcclusion mc uuid = do
  fromBundle <- replayBundleMeshForOcclusion uuid
  case fromBundle of
    Just _  -> pure fromBundle
    Nothing -> readMeshAssetForOcclusionDisk mc uuid

-- | [OCCL-REPLAY] REPLAY only: the capture's asset-bundle copy of the mesh, the same source
-- 'lodWorkerAssetBytes' reads first. Replay never writes the disk cache, so the disk-only read
-- below found no body in a replay leg (over-hide P/N legs 2026-11-27: bcEntries=0 on every
-- [Occlusion] line, [OCCL-STAGE] commits=0 aborts=462|464): no occlusion filter ever installed.
-- LIVE: one isReplayActive read, then Nothing, and the disk read runs exactly as before.
-- A bundle serve also counts in [REPLAY-ASSETS] bundle-served (lookupBundleAsset).
replayBundleMeshForOcclusion :: LLUUID -> IO (Maybe BS.ByteString)
replayBundleMeshForOcclusion uuid = do
  replayActive <- NetReplay.isReplayActive
  if not replayActive
    then pure Nothing
    else do
      mb <- RA.lookupBundleAsset RA.ACMesh (uuidToString uuid)
      pure $! case mb of
        Just d | BS.length d >= 32 -> Just d
        _                          -> Nothing

-- | The disk-cache read: the LIVE source, and the replay fallback after the bundle.
readMeshAssetForOcclusionDisk :: MeshCache -> LLUUID -> IO (Maybe BS.ByteString)
readMeshAssetForOcclusionDisk mc uuid = do
  let path = diskCachePath mc uuid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    r <- try (readFileOffHeap path)
    case (r :: Either SomeException BS.ByteString) of
      Left _   -> pure Nothing
      Right bs -> pure $! if BS.length bs < 32 then Nothing else Just bs

-- | Current on-disk size of a cached .mesh asset ('Nothing' if absent/unreadable).
-- Cheap stat, no read. The download path writes the final file directly (no
-- temp+rename), so a reader during the write window can capture a TRUNCATED
-- byte string; a cached copy whose length no longer matches the on-disk size
-- must be invalidated (the occlusion byte-cache's validity probe).
{-# INLINE meshAssetOnDiskSize #-}
meshAssetOnDiskSize :: MeshCache -> LLUUID -> IO (Maybe Integer)
meshAssetOnDiskSize mc uuid = do
  let path = diskCachePath mc uuid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    r <- try (getFileSize path)
    case (r :: Either SomeException Integer) of
      Left _  -> pure Nothing
      Right n -> pure (Just n)

loadDecodedMeshForOcclusion :: MeshCache -> LLUUID -> IO (Maybe DecodedMesh)
loadDecodedMeshForOcclusion mc uuid = do
  let path = diskCachePath mc uuid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    r <- try $ do
      asset <- readFileOffHeap path
      if BS.length asset < 32
        then pure Nothing
        else case decodeMeshAsset asset >>= decodeMeshLOD of
          Nothing -> pure Nothing
          Just dm -> do
            _ <- evaluate (dmSkinnedVerts dm `seq` dmStaticVerts dm
                           `seq` dmIdxs dm `seq` ())
            pure (Just dm)
    case (r :: Either SomeException (Maybe DecodedMesh)) of
      Left _   -> pure Nothing
      Right md -> pure md

-- | Occlusion culling: like 'loadDecodedMeshForOcclusion' but returns the LOD whose
-- TOTAL index count equals @targetIC@ — i.e. the LOD currently RESIDENT in the engine
-- (so the filtered indices reference the resident vertex buffer). At TestVenue the per-LOD
-- reconciler keeps most bodies at MEDIUM, so the HIGH decode would never match the
-- resident; this decodes all available LODs and picks the resident one. Crash-guarded
-- exactly like 'loadDecodedMeshForOcclusion'.
loadDecodedMeshMatchingIC :: MeshCache -> LLUUID -> Int -> IO (Maybe DecodedMesh)
loadDecodedMeshMatchingIC mc uuid targetIC = do
  let path = diskCachePath mc uuid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    r <- try $ do
      asset <- readFileOffHeap path
      if BS.length asset < 32
        then pure Nothing
        else case decodeMeshAssetAll asset of
          Nothing -> pure Nothing
          Just allLODs -> do
            let lods  = malHigh allLODs : catMaybes [ malMedium allLODs, malLow allLODs, malLowest allLODs ]
                match = listToMaybe [ dm | lod <- lods, Just dm <- [decodeMeshLOD lod]
                                         , VS.length (dmIdxs dm) == targetIC ]
            case match of
              Nothing -> pure Nothing
              Just dm -> do
                _ <- evaluate (dmSkinnedVerts dm `seq` dmStaticVerts dm `seq` dmIdxs dm `seq` ())
                pure (Just dm)
    case (r :: Either SomeException (Maybe DecodedMesh)) of
      Left _   -> pure Nothing
      Right md -> pure md

-- | Occlusion culling: decode a COARSE LOD of a mesh, for the GARMENT ray-cast TARGET.
-- The garment's LOD does NOT affect index validity (it is only the surface the coverage
-- rays hit, never drawn from), so a coarser garment is far cheaper (fewer ray/triangle
-- tests — the per-avatar-compute hot spot) with ~no coverage loss (the cloth surface is
-- continuous at any LOD). Prefers MEDIUM (preserves submesh structure), then LOW, then
-- HIGH. Crash-guarded like the others.
loadDecodedMeshCoarse :: MeshCache -> LLUUID -> IO (Maybe DecodedMesh)
loadDecodedMeshCoarse mc uuid = do
  let path = diskCachePath mc uuid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    r <- try $ do
      asset <- readFileOffHeap path
      if BS.length asset < 32
        then pure Nothing
        else case decodeMeshAssetAll asset of
          Nothing -> pure Nothing
          Just allLODs -> do
            let cands   = catMaybes [ malMedium allLODs, malLow allLODs ] ++ [ malHigh allLODs ]
                decoded = mapMaybe decodeMeshLOD cands
                pick    = listToMaybe [ dm | dm <- decoded, not (VS.null (dmIdxs dm)) ]
            case pick of
              Nothing -> pure Nothing
              Just dm -> do
                _ <- evaluate (dmSkinnedVerts dm `seq` dmStaticVerts dm `seq` dmIdxs dm `seq` ())
                pure (Just dm)
    case (r :: Either SomeException (Maybe DecodedMesh)) of
      Left _   -> pure Nothing
      Right md -> pure md

-- | Async LOD-swap decode pipeline STEP A (2026-06-24): drain the engine LOD staging
-- queue (worker-decoded CpuMesh*s ready to splice) and APPLY up to 'lodApplyBudget'
-- per call. Each apply is ONE C++ call ('c_lod_staging_apply') that re-resolves the
-- handle by UUID, gates on epoch (BLOCKER H1) + tier, validates ranges vs the LIVE
-- handle (GAP6), splices the new LOD into the main slot, and FREES the CpuMesh on
-- EVERY path (BLOCKER H3 — Haskell never frees a CpuMesh).
--
-- Engine bookkeeping clears in-flight and stamps cooldown on EVERY outcome.
-- Successful splices update the level at the buffer write site; incompatible
-- outcomes lock the current live handle. No LOD state is touched by workers.
-- PIN_RENDER / PIN_SEQ(lod-apply). Public residual shell, bookkeeping-free.
-- The fused stage runs this same drain/index-order/apply chain internally, after
-- testing its admitted input for emptiness, to preserve the old STEP A guard.
{-# INLINE applyReadyLODSwaps #-}
applyReadyLODSwaps :: MeshCache -> IO ()
applyReadyLODSwaps mc = do
  depth <- c_lod_staging_depth
  when (depth > 0) $ do
    frame <- readTVarIO (mcRenderFrame mc)
    allocaArray lodApplyBudget $ \items -> do
      n <- c_lod_staging_drain (fromIntegral lodApplyBudget) items
      forM_ [0 .. fromIntegral n-1] $ \i ->
        void $ ES.applyFrame (items `plusPtr` (i * sizeOf (undefined :: LodStagedItemC))) nullPtr frame

-- PIN_RENDER: engine snapshot -> full reconcile -> <=96 acts, once per pass.
-- PIN_SEQ(lod-dispatch): ordered MISS jobs enter the worker queue in ONE STM append.
-- No handle pointer or scene thunk is passed to a worker.
{-# INLINE runEngineLODReconcile #-}
runEngineLODReconcile :: MeshCache -> Float -> Int -> Int -> Bool -> Word32 -> Bool
                      -> Float -> Float -> Float -> IO ((Int,Int,Int,Int),[Word64])
runEngineLODReconcile mc minRadius selfEvery repBudget repEnabled avatar jump x y z = do
  frame <- readTVarIO (mcRenderFrame mc)
  let cfg=ESO.Config lodNearHighM minRadius lodMaxCoarseLevel lodSwapBudget
                     (fromIntegral lodSwapCooldownFrames) selfEvery repBudget repEnabled
  (acts,cnt,sizes,spans) <- ESR.run cfg lodApplyBudget synthLowLodEnabled
       (fromIntegral lodSwapCacheCapBytes) (ESO.Input frame x y z avatar jump)
  gen <- readIORef (mcGeneration mc)
  let jobs=[LodJob (fromMeshKey u) level high gen epoch | ESO.Act u level high epoch False <- acts]
  unless (null jobs) $ atomically $ QF.appendQueue (mcLodNeededQueue mc) jobs
  modifyIORef' lodReconCountersRef $ \(e,s,c,d) ->
    let (e1,s1,c1,d1)=cnt in (e+e1,s+s1,c+c1,d+d1)
  pure (sizes,spans)
-- | L1 READ-ONLY LOD-reconcile drift oracle (2026-07-06). Mirrors runEngineLODReconcile's
-- Phase-1 candidate fold (the :3866-3888 'step' above) with ZERO writes / dispatch / FFI:
-- returns the number of in-frustum meshes that WOULD dispatch a real LOD swap this pass
-- (band /= resident, not locked, not in-flight, cooldown elapsed). Used by the
-- OPENGIRL_LODRECON_EPS early-out leg to measure how many real swaps a skipped periodic
-- reconcile elided (the ship-gate is "drift bounded + recovered <= lodReconEpsMaxFrames",
-- NOT drift==0). No state mutation, so it is safe to call on an elided frame; it does NOT
-- read/write lodBandMemoRef mutably — it only reads it for the band==memo shortcut, exactly
-- like the real fold, so the count matches what the real pass would have found.
{-# INLINE lodReconcileShadowCount #-}
lodReconcileShadowCount :: MeshCache -> [(LLUUID, Float, Float)] -> IO Int
lodReconcileShadowCount mc inFrustum
  | not lodReconcilerEnabled || null inFrustum = pure 0
  | otherwise = do
      frame <- readTVarIO (mcRenderFrame mc)
      rows <- ES.snapshot -- diagnostic-only live-handle snapshot; no persistent maps
      let states=Map.fromList [(toMeshKey u,(l,b,k,f,t)) | ES.State u l _ b k f t _ _ <- rows, l>=0]
          nearest=Map.fromListWith (\a@(d1,_) b@(d2,_) -> if d1<=d2 then a else b)
                    [(toMeshKey u,(dist,radius)) | (u,dist,radius) <- inFrustum]
      pure $! length [() | (u,(dist,radius)) <- Map.toList nearest
                        , Just (level,memo,locked,inflight,stamp) <- [Map.lookup u states]
                        , let band=lodForDistance dist radius
                        , not (memo==band && band==level), not locked, not inflight, band/=level
                        , maybe True (\f -> frame-f >= fromIntegral lodSwapCooldownFrames) stamp]
-- | [LODRecon] telemetry snapshot: (#meshes tracked, level histogram (h,m,l,lowest),
-- #locked-at-HIGH, cumulative successful swaps).
getLODReconTelemetry :: IO (Int, (Int, Int, Int, Int), Int, Int)
getLODReconTelemetry = allocaArray 7 $ \p -> do
  ES.telemetry p
  xs <- map fromIntegral <$> peekArray 7 p
  case xs of
    [n,h,m,l,lo,k,swaps] -> pure (n,(h,m,l,lo),k,swaps)
    _ -> ioError (userError "LOD telemetry ABI")
-- | Apply bind shape matrix to a vertex: the position (affine transform) and, [WORNNRM], its normal and tangent.
-- Moves vertex from mesh object space into bind space at load time,
-- matching Firestorm's llface.cpp:1541 (BSM pre-multiply during VBO fill).
-- The directions' matrices are made once per mesh: apply it to the matrix first, then map the result over the vertices.
applyBSMToVertex :: M44 Float -> PBRVertex -> PBRVertex
applyBSMToVertex bsm@(V4 (V4 m00 m01 m02 m03)
                         (V4 m10 m11 m12 m13)
                         (V4 m20 m21 m22 m23)
                         _) =
  let !dirs = bindShapeDirs bsm
  in \v ->
    let (px, py, pz) = pvPos v
        x' = m00*px + m01*py + m02*pz + m03
        y' = m10*px + m11*py + m12*pz + m13
        z' = m20*px + m21*py + m22*pz + m23
    in turnDirs dirs v { pvPos = (x', y', z') }

-- | Build remap table from per-mesh joint indices to global skeleton indices.
-- Each entry maps mesh-local joint index i to the global skeleton index for
-- the joint named jointNames[i]. CV joint names (PELVIS/CHEST/BUTT/PEC/etc.)
-- resolve to their CV's own palette slot (133-158); paired with the per-axis
-- 'cvBaseScales' table applied in 'computeAndPokeWorldMatrices', the CV's
-- restWorld × invBind chain produces unit-scale skinning.
--
-- chest-above-head fix arc (2026-05-25): prior code consulted 'cvParentRemap'
-- to fold CV names into their parent standard bone, leaving the CV's own
-- palette slot unwritten — vertex shader read identity and the mesh
-- transformed to bind-pose-local position. Mirror of the FS fitted-mesh
-- convention is to write the CV's own slot and let the palette × invBind
-- chain encode the scale; that is what this implementation now does.
buildJointRemap :: [String] -> [Word8]
buildJointRemap jointNames =
  [ case lookupJointIndex name of
      Just idx | idx < skeletonBoneCount -> fromIntegral idx
      _ -> unknownFallback
  | name <- jointNames
  ]
  where
    -- 2026-07-01 #2 (exploding-ears arc): a truly-unknown joint name used to
    -- fall back to slot 0 (mPelvis) while the palette pair-builder DROPPED the
    -- joint — when the mesh carries no real mPelvis pair, invBind[0] stays
    -- identity and the GPU multiplies a raw world matrix into those vertices
    -- (the sim-sized / meter-tall-ears class, [JointRemap] UNMAPPED). Fall
    -- back instead to the mesh's FIRST resolvable joint: that slot always
    -- receives a real (world × invBind) pair from the same name list, so the
    -- worst case is wrong placement near a real body part, never an
    -- explosion. Slot 0 remains only for the pathological all-unknown mesh.
    unknownFallback =
      case [ fromIntegral idx
           | name <- jointNames
           , Just idx <- [lookupJointIndex name]
           , idx < skeletonBoneCount ] of
        (s:_) -> s
        []    -> 0

-- | Convert M44 to 16-element column-major float list for GPU consumption.
m44ToColumnMajor :: M44 Float -> [Float]
m44ToColumnMajor (V4 (V4 c0r0 c1r0 c2r0 c3r0)
                     (V4 c0r1 c1r1 c2r1 c3r1)
                     (V4 c0r2 c1r2 c2r2 c3r2)
                     (V4 c0r3 c1r3 c2r3 c3r3)) =
  [ c0r0, c0r1, c0r2, c0r3   -- column 0
  , c1r0, c1r1, c1r2, c1r3   -- column 1
  , c2r0, c2r1, c2r2, c2r3   -- column 2
  , c3r0, c3r1, c3r2, c3r3 ] -- column 3

-- | Get cache stats: (decoded, failed, downloading, diskHits).
-- | Mesh on-disk cache effectiveness for the CURRENT region: @(hits, misses)@.
--
-- Both terms reset on TP-clear, so this answers "what has this arrival been able to
-- serve from disk?" -- the granularity the residency question needs, and deliberately
-- NOT comparable to the cumulative texture-side counters.
--
-- Exists because the mesh axis is where a human-visible defect appeared (rigged meshes
-- oscillating 107 -> 45 -> 107 across TP churn while bakes stayed 11/11) and the number
-- that discriminates "bytes unavailable" from "bytes available, residency lagging" was
-- being computed and discarded at all three call sites of 'meshCacheStats'.
--
-- A separate reader rather than a fifth tuple element: the 4-tuple has three consumers
-- plus an export, and widening it to carry a value they already ignore would touch every
-- one of them to no benefit.
{-# INLINE meshDiskStats #-}
meshDiskStats :: MeshCache -> IO (Int, Int)
meshDiskStats mc = do
  h <- readIORef (mcDiskHits mc)
  m <- readIORef (mcDiskMiss mc)
  pure (h, m)

meshCacheStats :: MeshCache -> IO (Int, Int, Int, Int)
meshCacheStats mc = do
  d <- readIORef (mcDecoded mc)
  f <- readIORef (mcFailed mc)
  a <- atomically $ readTVar (mcDownloads mc)
  dh <- readIORef (mcDiskHits mc)
  pure (d, f, a, dh)

-- | RETAINER-CENSUS (2026-07-27): ELEMENT COUNTS of this module's long-lived
-- per-UUID containers, for the @[RETAINER-CENSUS]@ line in
-- "Viewer.Frame.PerfTrace". Companion to 'textureCacheCensus'.
--
-- WHY IT LIVES HERE: 'MeshCache' is exported ABSTRACT (module header: @MeshCache@,
-- no @(..)@), so no field accessor typechecks outside this module.
--
-- WHY COUNTS, NOT BYTES: @Map.size@ is O(1) for @Data.Map@ (the count is stored in
-- the node), so this is O(containers), not O(elements) — no traversal, no
-- allocation. A byte estimate would need a guessed per-node overhead, which is
-- exactly the kind of number that has been wrong here before.
--
-- NOTE ON WHAT IS *NOT* HERE: the main mesh store is no longer a Haskell
-- container. The C5 cache-migration retired @mcEntries@; residency lives in the
-- engine's @g_mesh_by_uuid@ + engine-owned LRU (C++ heap, invisible to GHC LIVE).
-- 'snapshotMeshCache' therefore MATERIALISES a fresh Map from the engine HOT set on
-- every call and is O(n) in allocation — it is deliberately NOT used here, because
-- a census that allocates proportionally to what it measures perturbs the thing it
-- is measuring.
--
-- Delete-site audit (2026-07-27, every mutation site in this file enumerated):
--
--   mshDlFrame   'mcDownloadFrame'. ONE insert site ('startDownloadBatch'), and
--                NO delete and NO clear anywhere in the repo — not on completion,
--                not on failure, not on teleport. One @LLUUID -> Int@ entry per
--                mesh UUID ever fetched, retained for the whole PROCESS lifetime.
--                Strictly monotonic. PRIME SUSPECT.
--   mshRetry     'mcRetryReady'. ONE insert site ('markMeshFailed' backoff stamp),
--                and likewise NO per-key delete and NO clear — 'clearMeshCache'
--                empties 'mcAttempts' beside it but leaves this one. Also strictly
--                monotonic, and the pairing is the tell: a viewer that retries a
--                lot grows this without bound while its partner map is reset.
--   mshAttempt   'mcAttempts'. No per-key delete either, but it IS wiped wholesale
--                by 'clearMeshCache' on teleport — so it is the WITHIN-LEG
--                comparator for the two above. Divergence between mshAttempt and
--                mshRetry across a teleport is the direct read-out of the leak.
--   mshInflight  'mcInflightSince'. NEGATIVE CONTROL, not a suspect: deleted on
--                both terminal paths and additionally stale-reaped, so it is
--                bounded by the in-flight count. If it climbs, the defect is wider
--                than per-container retention and the whole census must be re-read.
-- | Every mesh UUID this process knows about, for the asset-vacuum manifest.
--
-- Unions the four engine-authoritative sets (resolved / claimed-in-flight /
-- staged / terminally-dropped) with the Haskell-side attempt map. DROPPED is
-- included on purpose: a mesh that failed three times is precisely one the vacuum
-- should try to fetch capless, and excluding it would guarantee the bundle stays
-- short exactly where the capture is weakest.
--
-- Cheap enough for the once-per-session vacuum call; not for a per-frame path.
{-# INLINE meshCacheKnownUuids #-}
meshCacheKnownUuids :: MeshCache -> IO [LLUUID]
meshCacheKnownUuids mc = do
  resolved <- rendererMeshSnapshotResolved
  inflight <- rendererMeshSnapshotInFlight
  staged   <- rendererMeshStagingSnapshotUuids
  dropped  <- rendererMeshSnapshotDropped
  attempts <- atomically $ readTVar (mcAttempts mc)
  let fromBytes = mapMaybe uuidFromBytes
      s = Set.fromList (fromBytes (resolved ++ inflight ++ staged ++ dropped))
  pure $! Set.toList (Set.union s (Map.keysSet attempts))

meshCacheCensus :: MeshCache -> IO [(String, Int)]
meshCacheCensus mc = do
  dlf   <- Map.size <$> readIORef (mcDownloadFrame mc)
  retry <- Map.size <$> readIORef (mcRetryReady mc)
  att   <- Map.size <$> readTVarIO (mcAttempts mc)
  infl  <- Map.size <$> readIORef (mcInflightSince mc)
  pure [ ("mshDlFrame", dlf)
       , ("mshRetry", retry)
       , ("mshAttempt", att)
       , ("mshInflight", infl)
       ]
{-# INLINE meshCacheCensus #-}

-- C5 cache-migration: the GeometryOracle helper + reader web is DELETED:
--   * skinnedPosToPbr / computeVertCountsFromRanges / applyNormalizedScaleDivide
--   * getOracleStaticVerts / oracleStaticVertSnapshot / oracleRiggedMeshSet /
--     oracleScaleSnapshot / getOracleLODVerts
-- All read the now-removed mcOracleVertCache / mcOracleScaleCache (permanently empty
-- post-C3/C4). computeLODIndex / sampleUVsPerFace stay (LIVE, unrelated to the oracle).

-- | Patch 22 (2026-05-20 per A/-Option-(a)) — compute LOD index 0/1/2/3
-- using SL standard tan-angle formula, matching FS
-- LLVOVolume::computeLODDetail (llvovolume.cpp:1580-1594). Used to pick
-- which LOD to emit in the oracle dump, so BG matches FS's loaded-LOD
-- content. Inputs:
--   distance: camera-to-object Euclidean distance (m)
--   radius:   object bounding-sphere radius (m)
--   lodFactor: user setting (LLVOVolume::sLODFactor, default 2.0)
-- Output: S32 LOD index 0 (highest detail) to 3 (lowest).
--
-- Formula: tan_angle = (lodFactor * radius) / max(distance, 0.001)
-- Threshold values from FS LLVolumeLODGroup::getDetailFromTan defaults
-- (Settings.xml MeshLODBoostFactor adjusts these slightly):
--   tan_angle >= 0.5  -> LOD 0
--   tan_angle >= 0.125 -> LOD 1
--   tan_angle >= 0.0625 -> LOD 2
--   else                -> LOD 3
computeLODIndex :: Float -> Float -> Float -> Int
computeLODIndex distance radius lodFactor =
  let !safeDist = max distance 0.001
      !tanAngle = (lodFactor * radius) / safeDist
  in if tanAngle >= 0.5    then 0
     else if tanAngle >= 0.125  then 1
     else if tanAngle >= 0.0625 then 2
     else 3

-- C5 cache-migration: getOracleLODVerts DELETED (read the now-removed
-- mcOracleVertCache, permanently empty post-C3/C4).

-- | Sample first 10 UV coordinates per face for draw-time diagnostic.
-- Uses index ranges to look up actual vertex UVs the GPU will see.
sampleUVsPerFace :: VS.Vector PBRVertex -> VS.Vector Word16 -> [(Int, Int)] -> [(Int, [(Float, Float)])]
sampleUVsPerFace verts idxs ranges =
  [ (fi, take 10 faceUVs)
  | (fi, (startIdx, idxCount)) <- zip [0..] ranges
  , let n = min 10 idxCount
        faceUVs = [ pvTexCoord (verts VS.! fromIntegral idx)
                   | j <- [0..n-1]
                   , let idx = idxs VS.! (startIdx + j)
                   , fromIntegral idx < VS.length verts ]
  ]

-- | Show float with 4 decimal places for diagnostic logging.
showF :: Float -> String
showF f = show (fromIntegral (round (f * 10000) :: Int) / 10000 :: Float)

-- | The bytes of this cached mesh file are bad. Delete it, so the next fetch gets the mesh from the server instead of the
-- same bytes in every later session. Not in a replay: its bytes don't come back. On its own thread, because the caller is
-- the render thread.
{-# INLINE dropUndecodable #-}   -- like the two readers above: mesh-hit-selftest links without the engine
dropUndecodable :: FilePath -> IO ()
dropUndecodable path = do
  replayActive <- NetReplay.isReplayActive
  unless replayActive $ void $ forkIO $ void (try (SF.remove path) :: IO (Either SomeException ()))
