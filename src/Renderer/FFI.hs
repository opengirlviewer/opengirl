-- | FFI bindings to the Vulkan engine via renderer_c_api.h.
-- All functions use the C calling convention (ccall) and match
-- the snake_case names exported by sl-engine-dll.
module Renderer.FFI
  ( -- * Lifecycle
    rendererInit
  , rendererShutdown
  , rendererResetAllResources
  , rendererRegisterCrashCrumbs          -- AV parallel-track: install VEH crash-breadcrumb handler
  , rendererUpdateCrashHeapBounds        -- refresh moving RTS heap extent without re-install/log noise
  , rendererApplyTheme                   -- UI color theme switch (de-ugly): 0=OpenGirl,1=Cottage Core,2=Goth Girl
  , rendererGetTheme                     -- engine's current theme (source of truth â€” engine-side switches bypass Haskell)
  , rendererGetUiFrost
  , rendererSetUiFrost
  , rendererSetUiScale                   -- #10: live global UI/text scale multiplier (0.5..3 on the 1.5 baseline)
  , rendererGetUiScale                   -- #10: engine's current UI scale (source of truth; HUD bar-bound clamp reads it)
  , rendererGetInputHeight                -- #1b: measured height of a multiline auto-grow chat input (scroll-child sizing)
    -- * Buffer management
  , rendererCreateBuffer
  , rendererDestroyBuffer
  , rendererGetAtlasFullCount
  , AtlasUsageStats (..)
  , rendererGetAtlasUsageStats
  , rendererGetHostAtlasUsage
  , rendererGetHostAtlasFullCount
  , rendererPrewarmHostAtlas
  , rendererGetMemPoolStats
    -- * Texture management
  , rendererCreateTexture
  , rendererCreateTextureUI              -- UI-drawn textures (UNORM â€” no sRGB double-handling)
  , rendererDestroyTexture
  , rendererCreateTextureEx
  , rendererTextureToImGuiId
  , rendererUiPictureSet                 -- pictures the viewer draws itself (UICmd Picture / PictureButton)
  , rendererUiPictureClear
    -- * Material management
  , rendererCreateMaterial
  , rendererDestroyMaterial
    -- * Frame submission
  , rendererPrepareFrame
  , rendererBeginFrame
  , rendererClearDraws
  , rendererEndFrame
  , rendererRecordScene
  , rendererSubmitAndPresent
  , engineDrawcacheL1Frame
    -- * Draw submission
  , rendererSubmitDraws
  , rendererSubmitDrawsWithHashes        -- v2 Phase 2A Pivot B
  , rendererSubmitSkinnedDraws
  , rendererSubmitSkinnedDrawsWithHashes -- v2 Phase 2A Pivot B
  , rendererSubmitTerrainDraws
  , rendererSubmitWaterDraws
  , rendererSubmitHudDraws
    -- * Terrain (heightmap + LOD)
  , rendererTerrainLoadHeightmap
  , rendererTerrainSetTextures
  , rendererTerrainSetParams
  , rendererTerrainSetGroundMix
  , rendererTerrainSetOrigin
  , rendererTerrainAutoSubmit
    -- * Camera
  , rendererSetCamera
  , rendererSetCameraMatrices
  , rendererGetCamera
  , rendererSetTerrainDrawDistance
    -- * HUD camera
  , rendererSetHudCamera
  , rendererSkipHudRebuild
  , rendererInvalidateHudCache
  , rendererSkipSceneRebuild
  , rendererSkipImguiRebuild
    -- * GPU-driven Phase 1: Surgical transform updates
  , rendererUpdateTransform
  , rendererUpdateTransformsBatch
  , rendererGetDrawTransformMap
    -- * GPU-driven Phase 2: GPU frustum culling
  , rendererGpuCullSetEnabled
  , rendererGpuCullVisibleCount
    -- * Frustum-aware mesh residency
  , engineQueryFrustumMembership
    -- Raw ccall, exported for the [EVICTPROF2] frFfi decomposition â€” the
    -- instrumented call site in Viewer.Frame.MeshEviction inlines the marshal
    -- so the ccall vs peekArray spans time separately. Same args/maxOut.
  , c_engine_query_frustum_membership
    -- * Stage A1 (scenefeed Phase C): engine-authored frustum-membership deltas
  , c_engine_frustum_drain_entered
  , c_engine_frustum_drain_left
  , c_engine_frustum_delta_status
  , c_engine_query_frustum_membership_delta
    -- * Stage B1 SHADOW (scenefeed Phase C): engine self-schedule due/consider counts
  , c_engine_frustum_sched_shadow_due_count
  , c_engine_frustum_sched_shadow_consider_count
    -- * Stage B THE B-FLIP (scenefeed Phase C): engine-authoritative self-scheduled query
  , c_engine_frustum_sched_query_gen
  , c_engine_frustum_sched_last_full
  , c_engine_frustum_read_members
    -- * FP-RELOCATE rung 1 (2026-09-08): the engine OWNS the in-frustum residency set
  , c_engine_fp_build
  , c_engine_fp_size
  , c_engine_fp_gen
  , c_engine_fp_negctl_set
  , c_engine_fp_members
  , c_engine_fp_minmax
  , c_engine_fp_touch
  , c_mesh_frustum_resident_mask
  , c_engine_fp_stats
    -- * FRTEX-RELOCATE rung 5 (2026-09-09): the engine BUILDS the in-frustum texture set
  , c_engine_frtex_build
  , c_engine_frtex_members
  , c_engine_frtex_negctl_set
  , c_engine_frtex_builds
    -- * E-2 FRUSTSETS (2026-10-30): one fold per frustum drain feeds fp + the reconcile query
  , c_engine_frust_drain_sets
  , c_engine_frust_sets_fixture
    -- * DP-RELOCATE rung 2 (2026-09-08): the engine OWNS the distance-protect set
  , c_engine_dp_slice_add
  , c_engine_dp_freeze
  , c_engine_dp_publish_accum
  , c_engine_dp_publish_full
  , c_engine_dp_size
  , c_engine_dp_members
  , c_engine_dp_negctl_set
  , c_engine_dp_stats
    -- * PROTECT-UNION rung 4 (2026-09-08): the union + the demote pick's protect argument
  , c_engine_protect_union_size
  , c_engine_protect_union_members
  , c_engine_protect_negctl_set
  , c_engine_protect_stats
    -- * EOD Path A1 SHADOW draw-build (OPENGIRL_DRAWBUILD_SHADOW, non-production)
  , engineRegisterMeshFromHandle
  , engineRegisterSculpt
  , engineRegisterPrimFallback
  , engineRegisterVolume
  , engineSetFaceCentroids
  , engineSetFaceSigns                   -- [LEGACY-FACE-SIGN] per-face legacy face sign s (draw_builder.cpp)
  , enginePrimFillTangents               -- [PRIMTAN-CPP] prim volume tangents in place (prim_tangents.cpp)
  , sceneSetGltfMaterial
  , sceneGetPbrPopulation
  , sceneGetOvrFallthrough               -- [OVR-FALL] glTF-override face resolution counts
  , sceneRemoveGltfMaterial
  , sceneSetFacedataFallback
  , sceneClearFacedataFallback
  , engineClearMeshRegistry
  , engineUnregisterMesh
  , engineClearSculptRegistry
  , engineClearVolumeRegistry
  , engineMarkTextureFailed
  , engineClearFailedTextures
  , engineSetHideUntextured
  , engineDrainHeldTextures
  , engineSetMeshReady
  , engineSetMeshReadyBatch
  , engineClearMeshReady
  , engineRefeedMeshesOwn
  , engineArmMeshReady
  , engineNrSetVisible
  , engineNrClearVisible
  , engineNrClearDelta
  , engineNrSetDelta
  , engineNrSetDeparted
  , engineNrArmDelta
  , engineBuildDrawsShadow
  , engineBuildDrawsSubmit
  , engineBuildNonriggedDrawsAddToGraph
  , engineAttachmentFollowTick
  , engineAttachOracleTick               -- [ATTORACLE] leg-only attachment oracle (lane B, 09-24)
  , sceneAttachLiveBind                  -- [ATTLIVE] attachment bugs 1 + 2 fix (lane B, 09-24)
  , sceneAttachLiveWorldPos              -- [ATTLIVE] avatar-rooted light position
  , sceneAttachLiveWorldPosBatch         -- [GPLT] L1a: all avatar-rooted light positions, one call
  , sceneAttachLiveOwnersSet             -- [PETROOT] P1 fix: owner-root lids for the follow tick (lane-PET-B 11-07)
  , engineAttachmentFollowProbe
  , engineNrRetainClear
  , engineNrdriftCheck
    -- * EOD Path A1 per-slot DIFF oracle (OPENGIRL_DRAWBUILD_SHADOW, non-production)
  , DrawBuildA1Rec(..)
  , drawBuildA1SizeofRec
  , drawBuildA1Count
  , drawBuildA1Get
    -- * A2 Stage-b slice-1 SKINNED-draw build + DIFF oracle (non-production)
  , SkinDrawA2Rec(..)
  , engineSkinInputBegin
  , engineRegisterSkinInput
  , engineBuildSkinnedDraws
  , engineBuildSkinnedDrawsAddToGraph
  , R9EngineAvatarDiag(..)
  , engineVisualR9SnapshotAvatarDiag
    -- STEP-7 7a: engine-owned rigged-registration additive feeds
  , engineRiggedMeshSetInvbind
  , engineAvatarSkinStateSet
  , engineRiggedInvbindCount
  , engineAvatarSkinStateCount
    -- STEP-7 7b/7c: rigged decision cache + self-enum shadow diff
  , engineRiggedSetDecisions
  , engineRiggedClearDecisions
  , engineRiggedDecisionsCount
  , engineSkinownShadowSet
  , engineSkinownBegin
  , engineBuildSkinnedDrawsOwn
  , engineSkinnedBodySplice
  , engineL1NoteArmCause
  , engineAvBudgetSetCheap
  , engineSkinownDiff
  , engineSkinownSkipStats
  , skinBuildA2SizeofRec
  , skinBuildA2Count
  , skinBuildA2Get
    -- * Environment
  , rendererSetEnvironment
  , rendererSetSkyParams
  , rendererSetWaterParams
  , rendererSetLights
    -- * Threading
  , rendererSetParallelMode
    -- * GPU-skinning split (OPENGIRL_GPU_SKIN_SPLIT)
  , rendererSetGpuSkinSplit
    -- * Window
  , rendererNotifyResize
    -- * Texture pipeline
  , rendererQueueTextureUpload
  , rendererLookupTexture
  , rendererProcessTextureQueue
  , rendererConsumeDrawGateVisibleUploads
  , rendererGetPendingTextureUploadCount
  , rendererGetPendingTextureUploadBytes
  , rendererGetPendingTextureUploadBytesCap
  , rendererTextureMarkBake
  , rendererGetUploadRejectDiag
  , rendererGetTextureUUIDCount
  , rendererTextureClearAll
    -- * Selected GPU vendor (texture re-fit vendor gate)
  , rendererGpuVendorId
  , rendererTextureLiveBytes
  , rendererTextureDeviceFrac
  , rendererTextureResidency
  , rendererGetTextureResolution
  , rendererTextureMaxRepeat
  , rendererSnapshotMaxRepeats
  , rendererGetTextureState
  , rendererSnapshotResolvedTextures
  , engineSkinnedBuiltMeshIds
  , engineSkinnedBuiltMeshIdsSig
  , engineJoinSkinnedBuild
  , rendererTextureTryClaim
  , rendererTextureReleaseClaim
  , rendererTextureClearClaims
  , rendererDemandNumericTexture
  , rendererSnapshotInFlightTextures
  , rendererSnapshotResolution
  , rendererSnapshotPermanentlyDropped
  , rendererTextureMarkFailed
  , rendererSnapshotFailedTextures
  , rendererTextureClearFailed
  , rendererQueueTextureUploadJ2C
  , rendererJ2cSubmit
  , rendererJ2cStats
  , rendererJ2cDrainCompletions
    -- * ImGui
  , rendererToggleImGui
  , rendererIsImGuiEnabled
  , rendererBroadcastUIVersion
  , rendererBroadcastStateVisible
  , rendererGetEnginePanelVisible        -- GUI-6: engine's own "Engine" stats window (Panels checkbox)
  , rendererSetEnginePanelVisible        -- GUI-6: ... its setter
  , rendererAllowStartErrorBox           -- [START-WORDS] may a failed start of the graphics open a box
  , rendererForwardWndProc
  , rendererImGuiMouseMove
  , rendererImGuiMouseButton
  , rendererImGuiMouseWheel
  , rendererImGuiKey
  , rendererImGuiChar
  , rendererImGuiWantsKeyboard
  , rendererImGuiWantsTextInput
  , rendererImGuiWantsMouse
    -- * ImGui panels
  , rendererSetAgentInfo
  , rendererSetRegionInfo
  , rendererSetSceneStats
  , rendererRecordFrame
    -- * Status bar
  , rendererStatusbarSetPosition
  , rendererStatusbarSetRegion
  , rendererStatusbarSetFps
  , rendererStatusbarSetRegionFlags
    -- * Minimap
  , rendererMinimapSetAvatarPos
  , rendererMinimapSetRegionName
    -- * Console
  , rendererConsoleLog
  , rendererConsoleLogInfo
  , rendererConsoleLogWarning
  , rendererConsoleLogError
    -- * Chat
  , rendererChatAddMessage
  , rendererChatSetSendCallback
  , ChatSendCallbackC
  , mkChatSendCallback
    -- * Friends
  , rendererFriendsAddBuddy
  , rendererFriendsSetOnline
  , rendererFriendsSetName
    -- * World Map
  , rendererWorldmapSetRegion
  , rendererWorldmapSetTileFetchCallback
  , rendererWorldmapSetTileReady
  , rendererWorldmapSetTileFromHandle
  , rendererWorldmapSetTileFailed
  , MapTileFetchCallbackC
  , mkMapTileFetchCallback
    -- * Nearby
  , rendererNearbyUpdate
  , rendererNearbySetName
    -- * Screenshot / Oracle
  , rendererCaptureScreenshot
  , rendererCaptureGBuffer
  , rendererReadWorldPosition
  , rendererReadDepthAt
  , rendererHiZDepthAtNDC     -- name-tag occlusion (cheap CPU Hi-Z point query)
  , getLensShiftX            -- docked-panel-aware view centering (lens shift)
  , getLensShiftY, setLensShift, getViewCentralRect  -- G2: vertical shift + the central dock node rect
  , getPanelsRect  -- G2b (LEG 2 nit 2): the Panels column's live rect, re-fit only at its launch rect
  , rendererSetHoverHash      -- v2 Phase 2A.3
  , rendererSetHoverHashSet   -- 2026-09-13 whole-avatar outline
  , rendererResetHoverPixelCount    -- v2 Phase 2A.4
  , rendererGetHoverPixelCount      -- v2 Phase 2A.4
  , rendererGetVisibleMeshHashes    -- v2 Phase 2A.4
  , rendererGetEngineFrameCount     -- v2 Phase 2A.4
  , rendererBlinkFrame              -- BLINK-CATCHER: publish Haskell f=N to the engine
  , rendererSampleMeshHashAt        -- v2 Phase 2A.4
  , rendererReadbackGBufferPositionHash  -- M2 geometry-oracle hook
    -- * Size verification
  , rendererSizeofDrawCommand
  , rendererSizeofSkinnedDrawCommand
  , rendererSizeofCameraParams
  , rendererSizeofMaterialParams
  , rendererSizeofRendererConfig
  , rendererSizeofPBRVertex
  , rendererSizeofSkyParams
  , rendererSizeofWaterParams
  , rendererSizeofLightData
    -- * Convenience: verify all sizes match Haskell Storable
  , verifySizes
    -- * SSAO
  , rendererSetHovertextVisible
  , rendererSetSSAOEnabled
  , rendererSetSSAOQuality
    -- * Shadow quality (live shadow-map re-tier)
  , rendererSetShadowQuality
  , rendererGetShadowQuality
  , rendererSetWaterQuality
  , rendererGetWaterQuality
  , rendererSetShadowsOff
    -- * Shadow caster distance (Advanced Graphics > Shadows)
  , rendererSetShadowCasterDistance
    -- * Mesh detail (Advanced Graphics > Mesh detail)
  , rendererSetMeshDetail
  , rendererSetRenderResolution
  , rendererSetWindowed, rendererIsWindowed
    -- * Particles
  , rendererCreateParticleSource
  , rendererUpdateParticleSource
  , rendererDestroyParticleSource
  , rendererGetActiveParticleCount
  , rendererGetParticleSourceCount
  , rendererSetCloudParticleTexture
  , rendererSyncCloudParticleSources
  , rendererStampVisibleTextures
  , rendererDrainTextureDiscardEvents
  , rendererUpdateTextureDistances
  , rendererSetHudPinnedTextures
    -- * Portals
  , rendererCreatePortal
  , rendererUpdatePortal
  , rendererDestroyPortal
  , rendererGetPortalState
    -- * Ray Tracing
  , rendererRTSupported
  , rendererSetRTShadowsEnabled
  , rendererSetRTReflectionsEnabled
  , rendererSetRTShadowQuality
  , rendererSetRTReflectionQuality
    -- * Upscaling
  , rendererSetUpscaleEnabled
  , rendererSetUpscaleSharpness
    -- * Engine Scene Graph
  , rendererSceneAdd
  , rendererSceneAddMulti
  , rendererSceneUpdateTransform
  , rendererSceneUpdateTransformsBatch
  , rendererSceneUpdateMaterial
  , rendererSceneRemove
  , rendererSceneClear
  , rendererSceneAddSkinned
  , rendererSceneUpdateSkinnedTransform
  , rendererSceneUpdateSkinnedMeshTransform
  , rendererSceneUpdateSkinnedTransformsBatch
  , rendererSceneUpdateJoints
  , rendererSceneRemoveSkinned
  , rendererSceneRemoveSkinnedMeshRange
  , rendererSceneSetEnabled
  , rendererSceneIsEnabled
  , rendererSceneGetObjectCount
  , rendererSceneGetSkinnedCount
  , rendererSceneSkinnedDirty
  , rendererSceneCommittedSkinnedCount
  , rendererSceneSnapshotCommittedSkinnedAvatarIds
  , rendererSceneSnapshotCommittedSkinnedBodyAvatarIds
  , engineCommittedHandlesValidate   -- Dirty-set Stage 4: freed-buffer oracle (all 4 committed lists)
  , rendererSceneAddSkinnedWithPalette
    -- * Palette Manager
  , rendererPaletteRegister
  , rendererPaletteUpdate
  , rendererPaletteUpdateRange
  , rendererPaletteUpdateGather   -- S1a: engine-side transpose-gather
  , rendererPaletteGatherClear    -- S1a: erase gather source before worldMats free
  , rendererSkeletonRegister      -- S0: store static skeleton tables engine-side (boot)
  , rendererSkeletonEcho          -- S0: echo back stored skeleton tables (boot oracle)
  , rendererAnimRegister          -- S1c: upload decoded anim keyframe blob (render-thread drained)
  , rendererAnimQuery             -- S1c: query anim registry [present,byteLen,numJoints]
  , rendererAnimEcho              -- S1c: echo stored blob (round-trip oracle)
  , rendererAnimRegistryStats     -- S1c: [registered,evicted,capHits,bytesLo,bytesHi]
  , rendererAvatarSlotFeed        -- S1b: feed per-avatar distortions+overrides slot (render-thread drained)
  , rendererAvatarSlotQuery       -- S1b: query slot [present,distFloatCount,ovCount,lastFedFrame]
  , rendererAvatarSlotEcho        -- S1b: echo slot distortions+overrides (round-trip oracle)
  , rendererAvatarSlotFree        -- S1b: free slot on avatar departure
  , rendererAvatarSlotStats       -- S1b: [slots,feeds,frees,evictions]
  , rendererAnimEvalShadow        -- S1d: SHADOW pose eval (compare-only)
  , rendererAnimUnitRun           -- S1e: FUSED engine eval+solve+gather-push (the PRIZE)
  , rendererAnimUnitSolveOracle   -- S1e: eval+solve with explicit distortions (ship-gate oracle)
  , rendererAnimUnitRunBatch      -- PALSOLVE-MT: batched PASS-A/B/C threading island (07-11)
  , rendererPalSolveAmdahlTake    -- PALSOLVE-MT: Amdahl math/copy/gather ms take (ship-gate)
  , rendererThreadRegister        -- directive â‘¢: name the calling bound thread for the ledger
  , rendererThreadLedgerSample    -- directive â‘¢: pull last window summary [threads,userMs,kernMs,wallMs,utilPermille,topMcyc]
  , rendererPaletteClear
  , rendererPaletteCount
    -- * Descriptor Pool Telemetry (session-16 T1+FFI)
  , rendererGetDescriptorSetCount
  , rendererGetDescriptorSetMax
  , rendererIsDescriptorPoolNearFull
  , rendererIsDescriptorPoolFull
    -- * Material-Destroy Queue (session-17 Option E)
  , rendererGetDescriptorSetCreatedTotal
  , rendererGetDescriptorSetDestroyedTotal
  , rendererQueueMaterialDestroyBatch
  , rendererGetDescriptorDestroyFailureCount
    -- * Frame Stats (session-28 Tier 0 instrumentation)
  , FrameStatsC(..)
  , rendererGetFrameStats
  , rendererSizeofFrameStats
  , rendererGetEndframeSplit          -- rung 0c (2026-07-11 bottleneck report)
  , rendererGetCmdRecordSpans         -- [IN1] rung B3: the 4 discarded cmdRecordMs sub-spans
  , rendererGetFenceWaitMs             -- item (c) 2026-07-25: vkWaitForFences span
  , rendererGetGpuSpanIntegrity        -- V1-f 2026-08-10: submits + span bubble (bar P7)
  , rendererGetFenceSpans              -- FSPAN 2026-08-11: gpFence split into 3 mechanisms
  , rendererGetSubmitLatency           -- SUBMITLAT 2026-08-11: submit->exec->fence split
  , rendererGetGpuVolumetricMs         -- VOLUMETRIC V1 2026-10-03: beams pass GPU ms
  , rendererGetGbufSpanCounts          -- GBSPAN 2026-11-21: gbuf static/skinned submitted indices + draws
  , rendererTakeJoinWaitMs             -- JOINWAIT 2026-10-30: per-frame engine-body join wait
  , rendererTakeBodyView               -- BODYVIEW 2026-11-01: the joined engine body, split six ways
    -- * ImagePool state log (session-36 Item 5)
  , rendererLogImagePoolState
    -- * Engine frame clock (cross-language mirror â€” see binding comment)
  , engineFramesInFlight
  ) where

import Renderer.ParticleWire (invalidateWireEngine)
import Foreign
import Foreign.C.Types (CChar, CFloat(..), CInt(..))
import Foreign.C.String (CString, withCString)
import qualified Data.ByteString as BS  -- EOD Path A1 shadow: 16-byte mesh UUID marshal

import Renderer.Types
import Renderer.MeshBuffersFFI (MeshBuffersH(..))  -- EOD Path A1 shadow: unwrap the off-heap handle
import Viewer.UITypes (UICmdRaw, UIEventRaw)
import Viewer.UIFFI (rendererSizeofUICommand, rendererSizeofUIEvent)
import Viewer.FeedBuildFFI (withFeedBuild)

-- ================================================================
-- Engine frame clock â€” HASKELL MIRROR OF A C++ CONSTANT
-- ================================================================

-- | How many frames the engine may have in flight at once.
--
-- âš  THIS IS A MIRROR. The source of truth is @kEngineFramesInFlight@ in
-- @engine/renderer_types.h@. Nothing links the two at compile time â€” the
-- FFI exposes no getter for it â€” so a change on one side MUST be made on
-- the other. Getting it wrong is silent: the Haskell deferred-destroy
-- queue frees GPU-referenced buffers early and you get a use-after-free
-- that looks like random corruption, not a build error.
--
-- WHY IT EXISTS (FIF-arm audit, 2026-07-30): the value was previously
-- inlined as a bare literal @2@ at six sites across two files
-- (@Viewer.Frame.MeshEviction@ Ã—3, @OpenGirl@ Ã—3) with the name \"fif\"
-- appearing only in comments. That is the cross-language twin of the
-- six-file C++ hazard that @kEngineFramesInFlight@ was created to kill â€”
-- BoxName's unification fixed the C++ half, and the Haskell half was still
-- open. Collapsed to this one binding.
--
-- DERIVATION for the deferred-destroy gap: an entry queued at frame @F@
-- fires when the render loop reaches @F + engineFramesInFlight@. At the
-- top of frame @F+k@ the engine waits @fence[(F+k) \`mod\` k]@, which
-- retires frame @F@. So a gap of exactly @k@ is the minimum that
-- guarantees the GPU is done â€” correct-by-construction at any depth,
-- which is why it must track this constant rather than sit at 2.
--
-- FOLLOW-UP (not done here â€” would change the DLL export surface, which
-- this experiment branch deliberately does not touch): expose the engine
-- constant through the C API and read it at init, so the mirror becomes a
-- runtime-checked single source of truth instead of a documented promise.
engineFramesInFlight :: Int
engineFramesInFlight = 2
{-# INLINE engineFramesInFlight #-}

-- ================================================================
-- Lifecycle
-- ================================================================

foreign import ccall "renderer_init"
  rendererInitRaw :: Ptr RendererConfig -> IO ()

foreign import ccall "renderer_shutdown"
  rendererShutdownRaw :: IO ()

-- TP reset: destroy all dynamic GPU resources (safe between frames)
foreign import ccall "renderer_reset_all_resources"
  rendererResetAllResources :: IO ()

-- AV parallel-track diagnostic (2026-07-05): register the three off-heap crash
-- breadcrumb pointers (crash phase / occlusion section / palette section, all
-- @Ptr Int@ = C @const long long*@) + the committed GHC RTS heap extent bounds,
-- and install a first-hook VEH that dumps them on the FIRST access violation then
-- always continues the search (GHC's own RTS VEH still prints + the process dies).
-- Called once from the [ARENA] startup block after renderer_init. The executable
-- obtains the range from GHC's committed-megablock iterator and rejects 0/0.
foreign import ccall "renderer_register_crash_crumbs"
  rendererRegisterCrashCrumbs
    :: Ptr Int -> Ptr Int -> Ptr Int -> Word64 -> Word64 -> IO ()

-- Quiet FREE-worker refresh. The engine atomically widens the registered
-- range; it never shrinks away a previously covered RTS megablock.
foreign import ccall unsafe "renderer_update_crash_heap_bounds"
  rendererUpdateCrashHeapBounds :: Word64 -> Word64 -> IO ()

-- ================================================================
-- Buffer management
-- ================================================================

foreign import ccall "renderer_create_buffer"
  rendererCreateBuffer :: Word32 -> Word32 -> Ptr () -> IO BufferHandle

foreign import ccall "renderer_destroy_buffer"
  rendererDestroyBuffer :: BufferHandle -> IO ()

-- | Phase B trigger signal: monotonic count of atlas-suballocator full
-- events (vertex + index combined). Mesh cache polls each render frame;
-- on increase since last seen, runs LRU eviction to release oldest CEReady
-- entries, opening atlas regions for reuse via Phase A free-list.
foreign import ccall unsafe "renderer_get_atlas_full_count"
  rendererGetAtlasFullCount :: IO Word64

-- | Session-30 V1 atlas-eviction telemetry. Per-atlas live-byte usage +
-- largest contiguous free region. Read once per render frame from the
-- OpenGirl preemptive eviction trigger (high-water mark at 85% capacity).
data AtlasUsageStats = AtlasUsageStats
  { ausVertexUsedBytes              :: !Word32
  , ausVertexCapacity               :: !Word32
  , ausIndexUsedBytes               :: !Word32
  , ausIndexCapacity                :: !Word32
  , ausVertexLargestFreeContiguous  :: !Word32
  , ausIndexLargestFreeContiguous   :: !Word32
  -- 2026-06-16 TP-regression hardening (adversarial-review fix #3): 1 when the
  -- SMALL/MED (avatar/index) zone is saturated even though the per-zone MAX above
  -- (dominated by the empty HUGE building reservoir) reads healthy. Lets the
  -- eviction trigger reclaim small-zone space on a WARM/post-TP atlas.
  , ausVertexSmallZoneStarved       :: !Word32
  , ausIndexSmallZoneStarved        :: !Word32
  } deriving (Eq, Show)

foreign import ccall unsafe "renderer_get_atlas_usage_stats"
  c_renderer_get_atlas_usage_stats
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32
    -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

-- Host-tier eviction (2026-06-12): aggregate HOST atlas (used, cap) bytes â€”
-- the warm-drop ("Trigger B") pressure signal.
foreign import ccall unsafe "renderer_get_host_atlas_usage"
  c_renderer_get_host_atlas_usage :: Ptr Word32 -> Ptr Word32 -> IO ()

rendererGetHostAtlasUsage :: IO (Word32, Word32)
rendererGetHostAtlasUsage =
  alloca $ \pU -> alloca $ \pC -> do
    c_renderer_get_host_atlas_usage pU pC
    (,) <$> peek pU <*> peek pC

-- [TPFIX B] (lane B 2026-09-30): cumulative host-atlas allocations refused for room (vertex + index), i.e. the
-- "[host_atlas] FULL" lines. FULL is per atlas and includes fragmentation, which the summed usage above cannot see.
foreign import ccall unsafe "renderer_get_host_atlas_full_count"
  rendererGetHostAtlasFullCount :: IO Word64

-- T12FREEZE ARM A' (2026-08-18): materialize the 2048+512 MB HOST_VISIBLE host
-- atlases at the login-complete boundary, so the first tier demote does not pay
-- vkCreateBuffer+vkAllocateMemory+vkMapMemory mid-flight on the render thread
-- (p50 209 ms, max 2,913 ms; 69/69 demoting legs -- see
-- _T12FREEZE_DIAGNOSIS_2026-08-18.md).
--
-- No-op unless OPENGIRL_HOST_ATLAS_PREWARM=login; idempotent; the caller fires
-- it once per session.
--
-- PIN_RENDER -- creates and maps Vulkan buffers, so it must be called from
-- hs-render. Imported **safe**, NOT unsafe, and that is deliberate: this call
-- can block for seconds, and an `unsafe` import would hold its GHC capability
-- for the whole duration (that is exactly why the freeze frame showed gcN=0).
-- A `safe` call releases the capability while staying on the calling OS thread,
-- so the render thread is still the one inside Vulkan.
foreign import ccall safe "renderer_prewarm_host_atlas"
  c_renderer_prewarm_host_atlas :: IO ()

rendererPrewarmHostAtlas :: IO ()
rendererPrewarmHostAtlas = c_renderer_prewarm_host_atlas
{-# INLINE rendererPrewarmHostAtlas #-}

-- Leak-fix (2026-06-25) Step 3: residual bump-pool live bytes/blocks + the
-- cumulative host-atlas spill volume. Three perf-trace columns
-- (bumpPoolMB,bumpBlocks,hostSpillMB) prove the host-atlas spill is catching
-- the cold-load fall-through (hostSpillMB climbs, bumpBlocks â‰ˆ 0) vs the
-- unbounded bump pool growing.
foreign import ccall unsafe "renderer_get_mem_pool_stats"
  c_renderer_get_mem_pool_stats :: Ptr Word64 -> Ptr Word32 -> Ptr Word64 -> IO ()

-- | (liveBumpPoolBytes, liveBumpBlocks, cumulativeHostSpillBytes).
rendererGetMemPoolStats :: IO (Word64, Word32, Word64)
rendererGetMemPoolStats =
  alloca $ \pBytes -> alloca $ \pBlocks -> alloca $ \pSpill -> do
    c_renderer_get_mem_pool_stats pBytes pBlocks pSpill
    (,,) <$> peek pBytes <*> peek pBlocks <*> peek pSpill

-- | Single-call wrapper: allocates 8 stack uint32 slots, calls into engine,
-- returns populated 'AtlasUsageStats'. Cost: 8 alloca + 1 FFI call + 8 peek.
-- Engine-side cost <0.1 ms/frame at FSI density (two atlas mutex acquisitions
-- + O(freeList.size()) scan per atlas).
rendererGetAtlasUsageStats :: IO AtlasUsageStats
rendererGetAtlasUsageStats =
  alloca $ \pVu -> alloca $ \pVc ->
  alloca $ \pIu -> alloca $ \pIc ->
  alloca $ \pVf -> alloca $ \pIf ->
  alloca $ \pVs -> alloca $ \pIs -> do
    c_renderer_get_atlas_usage_stats pVu pVc pIu pIc pVf pIf pVs pIs
    AtlasUsageStats
      <$> peek pVu <*> peek pVc
      <*> peek pIu <*> peek pIc
      <*> peek pVf <*> peek pIf
      <*> peek pVs <*> peek pIs

-- ================================================================
-- Texture management
-- ================================================================

foreign import ccall "renderer_create_texture"
  rendererCreateTexture :: Word32 -> Word32 -> Ptr () -> IO TextureHandle

foreign import ccall "renderer_destroy_texture"
  rendererDestroyTexture :: TextureHandle -> IO ()

foreign import ccall "renderer_create_texture_ex"
  rendererCreateTextureEx :: Word32 -> Word32 -> Ptr () -> Word32 -> Word8 -> IO TextureHandle

-- | Make a texture a UI picture: the id the DrawImage UICmd draws it by (0 if it is no texture).
-- Call once per texture and cache the result. After 'rendererDestroyTexture' the id draws nothing.
foreign import ccall "renderer_texture_to_imgui_id"
  rendererTextureToImGuiId :: TextureHandle -> IO Word64

-- ================================================================
-- Material management
-- ================================================================

foreign import ccall "renderer_create_material"
  rendererCreateMaterial :: Ptr MaterialParams -> IO MaterialHandle

foreign import ccall "renderer_destroy_material"
  rendererDestroyMaterial :: MaterialHandle -> IO ()

-- ================================================================
-- Frame submission
-- ================================================================

foreign import ccall "renderer_prepare_frame"
  rendererPrepareFrame :: IO ()

foreign import ccall "renderer_begin_frame"
  rendererBeginFrame :: IO ()

foreign import ccall "renderer_clear_draws"
  rendererClearDraws :: IO ()

foreign import ccall "renderer_end_frame"
  rendererEndFrame :: IO ()

foreign import ccall "renderer_record_scene"
  rendererRecordScene :: IO ()

foreign import ccall "renderer_submit_and_present"
  rendererSubmitAndPresent :: IO ()

foreign import ccall unsafe "engine_drawcache_l1_frame"
  engineDrawcacheL1Frame :: Word32 -> Double -> Double -> Word32 -> Double -> IO ()

-- ================================================================
-- Draw submission
-- ================================================================

foreign import ccall "renderer_submit_draws"
  rendererSubmitDraws :: Ptr DrawCommand -> Word32 -> IO ()

-- v2 Phase 2A Pivot B (2026-05-13): parallel hash array variant. DrawCommand stays 128 bytes;
-- caller allocates a parallel Word32 array indexed identically to the DrawCommand array.
foreign import ccall "renderer_submit_draws_with_hashes"
  rendererSubmitDrawsWithHashes :: Ptr DrawCommand -> Ptr Word32 -> Word32 -> IO ()

foreign import ccall "renderer_submit_skinned_draws"
  rendererSubmitSkinnedDraws :: Ptr SkinnedDrawCommand -> Word32 -> IO ()

-- v2 Phase 2A Pivot B: parallel hash array variant for skinned draws.
foreign import ccall "renderer_submit_skinned_draws_with_hashes"
  rendererSubmitSkinnedDrawsWithHashes :: Ptr SkinnedDrawCommand -> Ptr Word32 -> Word32 -> IO ()

foreign import ccall "renderer_submit_terrain_draws"
  rendererSubmitTerrainDraws :: Ptr DrawCommand -> Word32 -> IO ()

foreign import ccall "renderer_submit_water_draws"
  rendererSubmitWaterDraws :: Ptr DrawCommand -> Word32 -> IO ()

foreign import ccall "renderer_submit_hud_draws"
  rendererSubmitHudDraws :: Ptr DrawCommand -> Word32 -> IO ()

-- ================================================================
-- Terrain (P5c heightmap + LOD)
-- ================================================================

foreign import ccall "renderer_terrain_load_heightmap"
  rendererTerrainLoadHeightmap :: Ptr Float -> Word32 -> IO ()

foreign import ccall "renderer_terrain_set_textures"
  rendererTerrainSetTextures :: TextureHandle -> TextureHandle -> TextureHandle -> TextureHandle -> IO ()

foreign import ccall "renderer_terrain_set_params"
  rendererTerrainSetParams :: CFloat -> CFloat -> CFloat -> IO ()

-- [SL-GROUND] A region's ground settings (TerrainStartHeight 00, 01, 10, 11, then TerrainHeightRange in the same
-- order) and its place on the grid in metres (east, north): the four ground pictures then lie where Second Life
-- shows them. Any thread; about 66000 points are computed on the caller's, so it stays a safe call.
foreign import ccall "renderer_terrain_set_ground_mix"
  rendererTerrainSetGroundMix
    :: CFloat -> CFloat -> CFloat -> CFloat
    -> CFloat -> CFloat -> CFloat -> CFloat
    -> Word32 -> Word32 -> IO ()

-- World-space translation applied to every terrain draw.
-- Heightmap VB is built centered at (0,0,0); this offset is injected into
-- DrawCommand.modelMatrix[12..14] at updateLOD time. Used to place the
-- current SL region's terrain over the avatar's region-corner in engine space.
foreign import ccall "renderer_terrain_set_origin"
  rendererTerrainSetOrigin :: CFloat -> CFloat -> CFloat -> IO ()

-- cameraPos is a pointer to 3 consecutive Float (x,y,z).
foreign import ccall "renderer_terrain_auto_submit"
  rendererTerrainAutoSubmit :: Ptr Float -> IO ()

-- ================================================================
-- Camera
-- ================================================================

foreign import ccall "renderer_set_camera"
  rendererSetCamera :: Ptr CameraParams -> IO ()

foreign import ccall "renderer_set_camera_matrices"
  rendererSetCameraMatrices :: Ptr Float -> Ptr Float -> Ptr Float -> IO ()

foreign import ccall "renderer_get_camera"
  rendererGetCamera :: Ptr Float -> Ptr Float -> Ptr Float -> IO ()

-- Terrain distance cull (yeuph 2026-06-18): push the live gsDrawDistance each frame.
-- The engine distance-culls terrain patches beyond this radius (angle-independent â€” never blinks).
foreign import ccall "renderer_set_terrain_draw_distance"
  rendererSetTerrainDrawDistance :: CFloat -> IO ()

-- | Apply a UI color theme live (0=CaliGirl, 1=Cottage Core, 2=Goth Girl). Takes effect
--   next frame, no re-init. Persisted separately via ui_theme.txt (see PanelState).
foreign import ccall "renderer_apply_theme"
  rendererApplyTheme :: CInt -> IO ()

-- | Apply the global UI/text scale live (#10). s in {0.5,0.75,1,2,3} on the 1.5
--   baseline: fonts re-bake crisp (dynamic atlas), chrome rescales from a captured
--   reference style. 1.0 == the historical look. Persisted via ui_scale.txt.
foreign import ccall "renderer_set_ui_scale"
  rendererSetUiScale :: CFloat -> IO ()

foreign import ccall unsafe "renderer_set_ui_frost"
  rendererSetUiFrost :: CFloat -> IO ()

foreign import ccall unsafe "renderer_get_ui_frost"
  rendererGetUiFrost :: IO CFloat

-- | Read the engine's current UI scale multiplier (#10). The engine is the source
--   of truth (it may clamp); the HUD-attachment bar-bound clamp reads it so its
--   bounds track the scaled chrome without threading GUIState into the render loop.
foreign import ccall "renderer_get_ui_scale"
  rendererGetUiScale :: IO CFloat

-- | #1b: last-rendered height (px) of the multiline auto-grow chat input with this
--   widget id. 0 until first render. The viewer sizes the scroll child above the
--   input from this (1-frame lag), so a long wrapped message grows the input box.
foreign import ccall "renderer_get_input_height"
  rendererGetInputHeight :: Word32 -> IO CFloat

-- | Read the ENGINE's current UI theme. The engine is the source of truth â€” the
--   engine can switch the theme without going through Haskell (F8 now toggles floating text), so theme-aware
--   GUI (SND/MUS accents, the prefs picker highlight) must render from this,
--   not from a cached IORef.
foreign import ccall "renderer_get_theme"
  rendererGetTheme :: IO CInt

-- | UI-drawn textures (TP-screen logo, ImGui::Image content): UNORM storage so
--   the sRGB-encoded pixels pass through the UNORM overlay pass unchanged.
--   World textures keep 'rendererCreateTexture' (SRGB).
foreign import ccall "renderer_create_texture_ui"
  rendererCreateTextureUI :: Word32 -> Word32 -> Ptr () -> IO TextureHandle

-- | Pictures the viewer draws itself, for the UICmds 'Picture' and 'PictureButton': slot (0..23, one set for all
--   windows), width, height, and width * height pixels of 4 bytes (red green blue alpha, the top row first; sRGB, shown
--   unchanged). They are copied before it returns. Call it again whenever the picture changes, with another size too:
--   nothing is used up. 1 = taken. 0 = refused and nothing changed: a slot over 23, a null pointer, a side of 0 or over
--   4096 pixels, or ImGui is not up yet or already down.
--   PIN_RENDER: on the render thread only, like submitUI; inside or outside a frame. Each changed picture costs an upload
--   at the end of the frame that waits for the GPU, so set what has changed, not every picture in every frame.
--   Real DLL exports: a stub belongs in test/Gate/ffi_stubs.c only, never in cbits/imgui_stubs.c.
foreign import ccall "renderer_ui_picture_set"
  rendererUiPictureSet :: Word32 -> Word32 -> Word32 -> Ptr Word8 -> IO Word8

-- | Empty a slot: 'Picture' shows a plain box again. An empty slot is fine. PIN_RENDER.
foreign import ccall "renderer_ui_picture_clear"
  rendererUiPictureClear :: Word32 -> IO ()

-- ================================================================
-- HUD camera (orthographic, for screen-space HUD attachments)
-- ================================================================

foreign import ccall "renderer_set_hud_camera"
  rendererSetHudCamera :: Ptr Float -> Ptr Float -> Ptr Float -> IO ()

foreign import ccall "renderer_skip_hud_rebuild"
  rendererSkipHudRebuild :: IO ()

foreign import ccall "renderer_invalidate_hud_cache"
  rendererInvalidateHudCache :: IO ()

foreign import ccall "renderer_skip_scene_rebuild"
  rendererSkipSceneRebuild :: IO ()

foreign import ccall "renderer_skip_imgui_rebuild"
  rendererSkipImguiRebuild :: IO ()

-- ================================================================
-- GPU-driven Phase 2: GPU frustum culling
-- ================================================================

foreign import ccall "renderer_gpu_cull_set_enabled"
  rendererGpuCullSetEnabled :: Word8 -> IO ()

foreign import ccall "renderer_gpu_cull_visible_count"
  rendererGpuCullVisibleCount :: IO Word32

-- | Frustum-aware mesh residency (engine draw_builder query). Returns the
-- localIds of non-avatar scene objects whose bounding sphere is inside the
-- view frustum (at @marginScale@ Ã— the draw cull's 1.5Ã— margin), reusing the
-- engine's CURRENT camera + the exact transform/bounds/frustum math as the
-- live draw cull, so the result is a superset of what is actually drawn.
-- Render-thread only. Drives the frustum-protect set in
-- 'Viewer.Frame.MeshEviction' (keep in-frustum meshes HOT in the device atlas,
-- demote the rest to the host warm tier). @camSL*@ = SL-space camera;
-- @myAvatarLocalID@ is kept always-resident; @marginScale@ >= 1.0 (widens the
-- kept set beyond the draw frustum for promote-pop-in hysteresis).
-- 'safe' ccall (matches @scene_get_nearby_objects@ â€” it takes the scene
-- shared lock; must not block the capability while a writer holds it).
engineQueryFrustumMembership
  :: Float -> Float -> Float  -- ^ camSLx, camSLy, camSLz
  -> Float                    -- ^ drawDist
  -> Word32                   -- ^ myAvatarLocalID (always-resident)
  -> Float                    -- ^ marginScale (>= 1.0)
  -> IO [Word32]              -- ^ in-frustum object localIds
engineQueryFrustumMembership camX camY camZ drawDist myAvLID marginScale =
  allocaArray maxOut $ \buf -> do
    n <- c_engine_query_frustum_membership camX camY camZ drawDist myAvLID marginScale
                                           buf (fromIntegral maxOut)
    peekArray (fromIntegral n) buf
  -- 2026-06-10: 32768â†’65536 alongside the nearbyBufPtr doubling (OpenGirl.hs)
  -- â€” the mirror's in-range population exceeded 32768 at TestVenue (ghost growth)
  -- and truncation here = arbitrary in-frustum meshes losing evict-protection.
  where maxOut = 65536 :: Int

foreign import ccall "engine_query_frustum_membership"
  c_engine_query_frustum_membership
    :: Float -> Float -> Float  -- camSLx/y/z
    -> Float                    -- drawDist
    -> Word32                   -- myAvatarLocalID
    -> Float                    -- marginScale
    -> Ptr Word32               -- outLocalIds
    -> Word32                   -- maxOut
    -> IO Word32                -- count written

-- | Stage A1 (scenefeed Phase C): drain the engine-authored {entered,left} frustum-
-- membership LID deltas staged by the last 'c_engine_query_frustum_membership' call,
-- plus the fullResync status. Copy up to @cap@ LIDs into the buffer, clear the stage,
-- return the TOTAL pending (n>cap => truncation; never for {entered} at cap==65536).
-- 'unsafe' (like 'engine_nr_drain_ready_uuids') â€” a bounded memcpy+clear that never
-- blocks or calls back; render-thread only, paired with the query. 'delta_status'
-- returns 1 when Haskell must rebuild both sets from the full pull this drain.
foreign import ccall unsafe "engine_frustum_drain_entered"
  c_engine_frustum_drain_entered :: Ptr Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_frustum_drain_left"
  c_engine_frustum_drain_left :: Ptr Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_frustum_delta_status"
  c_engine_frustum_delta_status :: IO Word32

-- | Stage A2 (scenefeed Phase C): the DELTA-LANE query variant. Runs the SAME walk +
-- {entered,left} staging as 'c_engine_query_frustum_membership' but fills NO out-array â€”
-- Haskell drains {entered,left,status} instead of peeking a full 65536-LID array (the
-- frCall/frPeek transport deletion). Returns the member count (telemetry only). 'safe'
-- like the full query (it takes the scene shared lock via frameNearbyEnsure; must not
-- block the capability while a writer holds it).
foreign import ccall safe "engine_query_frustum_membership_delta"
  c_engine_query_frustum_membership_delta
    :: Float -> Float -> Float  -- camSLx/y/z
    -> Float                    -- drawDist
    -> Word32                   -- myAvatarLocalID
    -> Float                    -- marginScale
    -> IO Word32                -- member count (no array written)

-- | Stage B1 SHADOW (scenefeed Phase C): read the engine-side self-scheduled frustum-query
-- due-decision counters. The engine evaluates a port of the Haskell camera-eps gate every
-- add-to-graph frame (draw_builder.cpp, perf-inert SHADOW â€” decision only, gated on
-- OPENGIRL_EVICT_PROFILE2) and accumulates cumulative "due" (would-query) + "consideration"
-- (passed the mod-N min-gap) counts. MeshEviction's window emit diffs them vs Haskell's
-- actual query cadence (fpRebuilt) => the frSchedParity oracle validating the port before
-- the B-flip (OPENGIRL_FRUST_SELF_SCHED). 'unsafe' â€” plain cumulative reads, render-thread.
foreign import ccall unsafe "engine_frustum_sched_shadow_due_count"
  c_engine_frustum_sched_shadow_due_count :: IO Word64
foreign import ccall unsafe "engine_frustum_sched_shadow_consider_count"
  c_engine_frustum_sched_shadow_consider_count :: IO Word64

-- | Stage B THE B-FLIP (scenefeed Phase C): engine-AUTHORITATIVE self-scheduled frustum query.
-- Under OPENGIRL_FRUST_SELF_SCHED (default-ON) the engine runs the membership walk + stages
-- {entered,left} on its own due-decision inside engine_build_nonrigged_draws_add_to_graph;
-- Haskell drains transport-free. 'query_gen' = cumulative self-scheduled walk count â€” Haskell's
-- "a walk ran this frame" edge (it drains + derives fp + reconciles + touches + times ONLY when
-- it advances since the last drain, freezing otherwise = the per-query semantics preserved).
-- 'last_full' = 1 if the last self-scheduled walk was a periodic (OPENGIRL_FRUST_FULL_EVERY) or
-- cold full-reconcile frame â€” the engine-owned full-fill cadence Haskell keys the frMembDrift
-- oracle + rebuild-from-full self-heal off (design section 3). 'read_members' copies the full
-- last-query in-frustum LID set (g_frustumPrev, NO clear) so Haskell can peek ground truth on a
-- full frame without a ccall walk. All 'unsafe' â€” plain reads / bounded memcpy, render-thread.
foreign import ccall unsafe "engine_frustum_sched_query_gen"
  c_engine_frustum_sched_query_gen :: IO Word64
foreign import ccall unsafe "engine_frustum_sched_last_full"
  c_engine_frustum_sched_last_full :: IO Word32
foreign import ccall unsafe "engine_frustum_read_members"
  c_engine_frustum_read_members :: Ptr Word32 -> Word32 -> IO Word32

-- ================================================================
-- FP-RELOCATE rung 1 (2026-09-08): the engine owns the in-frustum residency set
--
-- The engine derives @fp@ (MeshEviction's @frustumProtect@) from its own in-frustum LID
-- set over its own scene store, KEEPS it, stamps @last_used_frame@ for it itself, and
-- returns Haskell ONE SCALAR per query frame. The set only crosses back under the
-- INCREMENT-1 fire gate ('c_engine_fp_members') and for the cadenced periodic readers;
-- the request-side LOAD gate is served by a BATCHED mask, one crossing per pump.
-- Contract + byte-identity argument: @engine/draw_builder.cpp@ (FP-RELOCATE block).
-- All @unsafe@ — plain reads / bounded memcpy / one scene shared_lock; render-thread only.
foreign import ccall unsafe "engine_fp_build"
  c_engine_fp_build :: IO Word32
foreign import ccall unsafe "engine_fp_size"
  c_engine_fp_size :: IO Word32
foreign import ccall unsafe "engine_fp_gen"
  c_engine_fp_gen :: IO Word64
foreign import ccall unsafe "engine_fp_negctl_set"
  c_engine_fp_negctl_set :: Word32 -> IO ()
-- | Copies the SORTED ASCENDING, UNIQUE member set (16 B each) into the buffer; returns
-- the full size (peek @min ret cap@). Sorted-ascending is load-bearing: the caller rebuilds
-- the identical 'Data.Set' with @fromDistinctAscList@ — linear, zero comparisons.
foreign import ccall unsafe "engine_fp_members"
  c_engine_fp_members :: Ptr Word8 -> Word32 -> IO Word32
-- | @Set.findMin@ / @Set.findMax@ without materialising: writes 16 B to each output and
-- returns 1, or returns 0 when the set is empty (== @Set.null@).
foreign import ccall unsafe "engine_fp_minmax"
  c_engine_fp_minmax :: Ptr Word8 -> Ptr Word8 -> IO Word32
-- | Stamp @last_used_frame@ over the whole fp set (same semantics, same entry point and
-- same skip rules as 'c_mesh_touch_batch'). Returns the number of uuids stamped (D8).
foreign import ccall unsafe "engine_fp_touch"
  c_engine_fp_touch :: Word64 -> IO Word32
-- | BLOCKER B: the request-side load gate's batched membership predicate. @outMask[i]=1@
-- iff @uuids[i]@ is an fp member. Returns @fpSize@ so the caller also gets the
-- @Set.null frustumSet@ cold-start fallback from the same crossing.
foreign import ccall unsafe "mesh_frustum_resident_mask"
  c_mesh_frustum_resident_mask :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO Word32
foreign import ccall unsafe "engine_fp_stats"
  c_engine_fp_stats :: Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

-- FRTEX-RELOCATE rung 5 (2026-09-09): the engine builds the in-frustum TEXTURE set
-- (MeshEviction's frustTexCacheRef / setTextureCacheInFrustumSet) from g_frustumPrev and
-- hands back sorted-unique 16-byte members. Contract: engine/draw_builder.cpp.
foreign import ccall unsafe "engine_frtex_build"
  c_engine_frtex_build :: IO Word32
foreign import ccall unsafe "engine_frtex_members"
  c_engine_frtex_members :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_frtex_negctl_set"
  c_engine_frtex_negctl_set :: Word32 -> IO ()
foreign import ccall unsafe "engine_frtex_builds"
  c_engine_frtex_builds :: IO Word64

-- E-2 FRUSTSETS (lane-HP 2026-10-30): on a B-flip drain, ONE engine fold over the in-frustum LID
-- set builds fp (as engine_fp_build) AND the LOD reconcile's query (as engine_evict_stage_query).
-- Args: frame, flags (bit0 = the [FILL-LAG] stamp was gated off this drain). Returns fpSize.
-- Contract: engine/draw_builder.cpp (E-2 block). Unsafe: one scene shared_lock; render thread.
foreign import ccall unsafe "engine_frust_drain_sets"
  c_engine_frust_drain_sets :: Word64 -> Word32 -> IO Word32
-- | QC fixture: kind (0 E-2 texture dedup+sort / 1 pre-E-2 sort+unique / 2 E-2 fp key sort),
-- sabotage, keys (16 B each), n, out, cap. Returns the output count.
foreign import ccall unsafe "engine_frust_sets_fixture"
  c_engine_frust_sets_fixture :: Word32 -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word8 -> Word32 -> IO Word32

-- ================================================================
-- DP-RELOCATE rung 2 (2026-09-08): the engine owns the distance-protect near-floor set
--
-- The engine owns the grow-then-swap superset the @distanceProtect@ shard maintains
-- (@distProtPublishedRef@ / @distProtAccumRef@) and hands Haskell ONE SCALAR per pass.
-- Haskell still runs the slice SCAN over the @objectsRaw@ snapshot it already holds and
-- still owns the cursor + the force-full decision — an engine-side rescan cannot be
-- byte-identical (population: @objectsRaw@ is the cached nearby marshal, not @_objects@;
-- position: the predicate reads the one volatile field). Contract: @draw_builder.cpp@,
-- the DP-RELOCATE block. All @unsafe@ — plain memcpy/merge, no lock; render thread only.
-- | @accum := accum UNION this slice's hits@. @cursor@ is recorded for the anti-vacuity
-- census only (the shard cursor must be seen advancing 0->1->2->3->0); it is not policy.
foreign import ccall unsafe "engine_dp_slice_add"
  c_engine_dp_slice_add :: Ptr Word8 -> Word32 -> Word32 -> IO Word32
-- | @consumed := published UNION accum@ — THIS pass's value, taken where the Haskell shard
-- binds @consumed@. ⛔ MUST precede 'c_engine_dp_publish_accum' on a boundary pass: the
-- Haskell binding reads @published@ BEFORE the swap, so swapping first and then answering
-- would drop the old published set = under-inclusion = the evict-a-visible-mesh class.
foreign import ccall unsafe "engine_dp_freeze"
  c_engine_dp_freeze :: IO Word32
foreign import ccall unsafe "engine_dp_publish_accum"
  c_engine_dp_publish_accum :: IO Word32
foreign import ccall unsafe "engine_dp_publish_full"
  c_engine_dp_publish_full :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_dp_size"
  c_engine_dp_size :: IO Word32
-- | SORTED ASCENDING, UNIQUE (16 B each) -> @Set.fromDistinctAscList@. Oracle + capped
-- diagnostics only; nothing on the ship path calls it after rung 4.
foreign import ccall unsafe "engine_dp_members"
  c_engine_dp_members :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_dp_negctl_set"
  c_engine_dp_negctl_set :: Word32 -> IO ()
foreign import ccall unsafe "engine_dp_stats"
  c_engine_dp_stats :: Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64
                    -> Ptr Word32 -> IO ()

-- ================================================================
-- PROTECT-UNION rung 4 (2026-09-08): the protect union + the demote pick
--
-- @extra@ is the Haskell REMAINDER of the protect algebra, already sorted-ascending-
-- unique because it comes from @Set.toList@ on a @Data.Set LLUUID@. The engine 3-way
-- merges its own fp (rung 1) and dp (rung 2) into it and hands the result to the
-- UNCHANGED @mesh_query_oldest_hot_impl@. @flags@ bit0 = union fp, bit1 = union dp.
-- ⛔ The ranking's "last_used_frame ASC, UUID ASC" tiebreak is a standing PIN_SEQ
-- obligation and v2 does not touch it — only the protect set's ORIGIN changes.
foreign import ccall unsafe "engine_protect_union_size"
  c_engine_protect_union_size :: Ptr Word8 -> Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_protect_union_members"
  c_engine_protect_union_members :: Ptr Word8 -> Word32 -> IO Word32
-- | N-prot (gate legs only): the engine drops the LARGEST union member, so @protD@ MUST go
-- non-zero. ⛔ Never on a ship leg — it deliberately un-protects a mesh.
foreign import ccall unsafe "engine_protect_negctl_set"
  c_engine_protect_negctl_set :: Word32 -> IO ()
foreign import ccall unsafe "engine_protect_stats"
  c_engine_protect_stats :: Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

-- ================================================================
-- EOD Path A1 SHADOW draw-build (OPENGIRL_DRAWBUILD_SHADOW)
--
-- Non-production additive instrumentation: RE-GROUND the existing-but-dead
-- C++ draw builder (engine/draw_builder.cpp engine_build_draws) onto the live
-- mesh handles WITHOUT submitting anything. The production draw stays 100%
-- Haskell; the shadow build runs into an engine-internal scratch array and only
-- the draw COUNT comes back, so the C++ build can be proven to RUN + roughly
-- match the Haskell draw count before any production flip. The per-slot diff
-- oracle + the D1/D2/D3 material ports are the NEXT sub-step (this step is
-- count-only). Render-thread only. ALL of this is dead unless
-- 'drawbuildShadowEnabled' (the call sites gate on it), so flag-off is
-- byte-identical to the prior behavior.
-- ================================================================

-- | Register a mesh into the engine's draw-builder registry directly from the
-- live off-heap mesh handle Haskell already holds (the @Ptr@ inside the
-- 'MeshBuffersH'). The engine reads the high + medium\/low\/lowest LOD buffer
-- handles + submesh ranges straight out of the @MeshBuffersC_S@ struct â€” no
-- per-LOD marshal on the Haskell side. The 16-byte UUID is the mesh asset id
-- (must be exactly 16 bytes). No-op on a null handle. Render-thread only.
engineRegisterMeshFromHandle :: BS.ByteString -> MeshBuffersH -> IO ()
engineRegisterMeshFromHandle uuid16 (MeshBuffersH p) =
  BS.useAsCString uuid16 $ \uuidP ->
    c_engine_register_mesh_from_handle (castPtr uuidP) (castPtr p)

foreign import ccall "engine_register_mesh_from_handle"
  c_engine_register_mesh_from_handle
    :: Ptr Word8                -- uuid[16]
    -> Ptr ()                   -- MeshBuffersC_S* (void*)
    -> IO ()

-- | EOD Path A1 step-2: register a decoded SCULPT (keyed uuid+sculptType == the
-- engine SculptKey) so the C++ shadow build emits the real sculpt geometry.
engineRegisterSculpt :: BS.ByteString -> Word8 -> Word64 -> Word64 -> Word32 -> IO ()
engineRegisterSculpt uuid16 sculptType vb ib indexCount =
  BS.useAsCString uuid16 $ \uuidP ->
    c_engine_register_sculpt (castPtr uuidP) sculptType vb ib indexCount

foreign import ccall "engine_register_sculpt"
  c_engine_register_sculpt
    :: Ptr Word8 -> Word8 -> Word64 -> Word64 -> Word32 -> IO ()

-- | EOD Path A1 step-2: register one prim-fallback mesh (meshType 0..4) so the
-- C++ shadow build emits it for sculpt-pending + volume-miss prims.
engineRegisterPrimFallback
  :: Word32 -> Word64 -> Word64 -> Word32 -> Word32 -> [Word32] -> [Word32] -> IO ()
engineRegisterPrimFallback meshType vb ib indexCount numFaces faceStarts faceCounts =
  withArray faceStarts $ \sP ->
  withArray faceCounts $ \cP ->
    c_engine_register_prim_fallback meshType vb ib indexCount numFaces sP cP

foreign import ccall "engine_register_prim_fallback"
  c_engine_register_prim_fallback
    :: Word32 -> Word64 -> Word64 -> Word32 -> Word32
    -> Ptr Word32 -> Ptr Word32 -> IO ()

-- | EOD Path A1 step-2: register one generated-volume prim. @volKeyP@ is a
-- pointer to the raw 23-byte CVolumeParams image (== the Haskell dlbVolCacheRef
-- Map key, marshaled by 'volumeToC'); the engine memcmp-keys on those bytes.
engineRegisterVolume
  :: Ptr Word8 -> Word64 -> Word64 -> Word32 -> Word32 -> [Word32] -> [Word32] -> IO ()
engineRegisterVolume volKeyP vb ib indexCount numFaces faceStarts faceCounts =
  withArray faceStarts $ \sP ->
  withArray faceCounts $ \cP ->
    c_engine_register_volume volKeyP vb ib indexCount numFaces sP cP

foreign import ccall "engine_register_volume"
  c_engine_register_volume
    :: Ptr Word8 -> Word64 -> Word64 -> Word32 -> Word32
    -> Ptr Word32 -> Ptr Word32 -> IO ()

-- | Per-face LOCAL centroids for one geometry, keyed engine-side by
-- @(indexBuffer, faceStart)@ — exactly what @emitPerFace@ writes into each draw.
--
-- The transparent sort keys on @DrawCommand.worldCenter@, which is per-OBJECT: every
-- face of a prim shares it, so an object's own faces could only ever be ordered by a
-- fixed, view-INDEPENDENT rule. On a two-layer shell (a hollow\/cut sphere — a lamp
-- shade) correct alpha compositing needs them back-to-front PER VIEW, so any fixed
-- order is right for exactly half the sphere. Sending real per-face centroids lets the
-- engine sort faces the same way it sorts objects. Purely additive: no existing
-- signature or struct changes (@DrawCommand_C@ is @reinterpret_cast@ to
-- @DrawCommand@, so neither may gain a field).
--
-- @centroids@ is 3 floats per face, LOCAL space, in the same face order as
-- @faceStarts@. Call once per generated geometry; the engine retains it across the
-- per-frame volume re-registration.
engineSetFaceCentroids
  :: Word64 -> [Word32] -> [(Float, Float, Float)] -> IO ()
engineSetFaceCentroids ib faceStarts centroids
  | null faceStarts || length centroids /= length faceStarts = pure ()
  | otherwise =
      withArray faceStarts $ \sP ->
      withArray (concatMap (\(x,y,z) -> [x,y,z]) centroids) $ \cP ->
        c_engine_set_face_centroids ib (fromIntegral (length faceStarts)) sP cP

foreign import ccall "engine_set_face_centroids"
  c_engine_set_face_centroids
    :: Word64 -> Word32 -> Ptr Word32 -> Ptr Float -> IO ()

-- | [LEGACY-FACE-SIGN] (b') NEON back-face fix (lane-MAT 2026-11-06). The legacy face sign s (+1 \/ -1 \/ 0)
-- per face of one generated prim geometry, keyed engine-side by @(indexBuffer, faceStart)@ exactly like
-- 'engineSetFaceCentroids'; same caller, same thread (hs-render, PIN_RENDER), same lifecycle. The engine
-- gives s only to a single-sided legacy prim face material, where forward.frag discards the face's back
-- side in the transparent pass; 0 = no test = today's look. Purely additive.
--
-- @signs@ is one value per face, in the same order as @faceStarts@. Call once per generated geometry,
-- for EVERY face (0 included), so no key keeps a stale sign.
engineSetFaceSigns
  :: Word64 -> [Word32] -> [Float] -> IO ()
engineSetFaceSigns ib faceStarts signs
  | null faceStarts || length signs /= length faceStarts = pure ()
  | otherwise =
      withArray faceStarts $ \sP ->
      withArray signs $ \gP ->
        c_engine_set_face_signs ib (fromIntegral (length faceStarts)) sP gP

foreign import ccall "engine_set_face_signs"
  c_engine_set_face_signs
    :: Word64 -> Word32 -> Ptr Word32 -> Ptr Float -> IO ()

-- | [PRIMTAN-CPP] (lane-MAT 2026-10-17) Fill the tangents of a generated prim volume IN PLACE over its poked
-- PBRVertex array (engine/prim_tangents.cpp; the C++ port of Volume.hs withSweepTangents). Arguments: vertex
-- pointer, vertex count, stride in bytes (must be 52), index pointer, index count, cap block [capLo, capHi).
-- Returns 0, or a non-zero code with the array untouched. Unsafe call: pure C++ over caller memory, no callbacks.
foreign import ccall unsafe "engine_prim_fill_tangents"
  enginePrimFillTangents
    :: Ptr () -> Word32 -> Word32 -> Ptr Word16 -> Word32 -> Word32 -> Word32 -> IO CInt

-- | A1 step-3 (D1), PBR phase-3: publish all five core texture UUIDs,
-- base RGBA, metallic/roughness, normal/occlusion/emissive factors, alpha mode,
-- alpha cutoff, double-sided state,
-- all five raw KHR transforms, and five effective sampler codes in one
-- render-thread event. Nothing means identity.
sceneSetGltfMaterial
  :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
  -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
  -> BS.ByteString -> BS.ByteString
  -> (Float,Float,Float,Float,Float,Float) -> Int -> Float -> Bool -> Bool -> Bool -> Bool -> Bool
  -> (Float,Float,Float,Float,Float,Float,Float,Float)
  -> (Float,Float,Float,Float,Float,Float,Float)
  -> ( Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float)
     , Maybe (Float,Float,Float,Float,Float))
  -> (Int,Int,Int,Int,Int,Int,Int,Int,Int,Int) -> IO ()
sceneSetGltfMaterial matID baseTex normalTex mrTex occlusionTex emissiveTex
                     clearcoatTex clearcoatRoughnessTex clearcoatNormalTex
                     transmissionTex thicknessTex
                     (r,g,b,a,metallic,roughness) alphaMode alphaCutoff doubleSided unlit clearcoat transmission volume
                     (normalScale,occlusionStrength,emR,emG,emB,ccFactor,ccRoughness,ccNormalScale)
                     (transmissionFactor,thicknessFactor,attenuationDistance,
                      attenuationR,attenuationG,attenuationB,ior)
                     (baseXf,normalXf,mrXf,occlusionXf,emissiveXf,ccXf,ccRoughnessXf,ccNormalXf,
                      transmissionXf,thicknessXf)
                     (baseSampler,normalSampler,mrSampler,occlusionSampler,emissiveSampler,
                      ccSampler,ccRoughnessSampler,ccNormalSampler,
                      transmissionSampler,thicknessSampler) =
  BS.useAsCString matID   $ \mP ->
  BS.useAsCString baseTex $ \bP ->
  BS.useAsCString normalTex $ \nP ->
  BS.useAsCString mrTex   $ \mrP ->
  BS.useAsCString occlusionTex $ \oP ->
  BS.useAsCString emissiveTex $ \eP ->
  BS.useAsCString clearcoatTex $ \ccP ->
  BS.useAsCString clearcoatRoughnessTex $ \ccrP ->
  BS.useAsCString clearcoatNormalTex $ \ccnP ->
  BS.useAsCString transmissionTex $ \txP ->
  BS.useAsCString thicknessTex $ \thP ->
    withArray [r,g,b,a,metallic,roughness,
               normalScale,occlusionStrength,emR,emG,emB,
               ccFactor,ccRoughness,ccNormalScale,
               transmissionFactor,thicknessFactor,attenuationDistance,
               attenuationR,attenuationG,attenuationB,ior] $ \fP ->
      let xfs = [baseXf,normalXf,mrXf,occlusionXf,emissiveXf,
                 ccXf,ccRoughnessXf,ccNormalXf,transmissionXf,thicknessXf]
          oneXf (Just (x0,x1,x2,x3,x4)) = [x0,x1,x2,x3,x4]
          oneXf Nothing = [0,0,0,1,1]
          xs = concatMap oneXf xfs
          mask = sum [ if maybe False (const True) xf then bit else 0
                     | (xf,bit) <- zip xfs [1,2,4,8,16,32,64,128,256,512] ]
      in withArray xs $ \xP ->
           withArray (map fromIntegral
             [baseSampler,normalSampler,mrSampler,occlusionSampler,emissiveSampler,
              ccSampler,ccRoughnessSampler,ccNormalSampler,
              transmissionSampler,thicknessSampler]) $ \sP ->
             c_scene_set_gltf_material (castPtr mP) (castPtr bP) (castPtr nP)
               (castPtr mrP) (castPtr oP) (castPtr eP)
               (castPtr ccP) (castPtr ccrP) (castPtr ccnP)
               (castPtr txP) (castPtr thP) fP xP sP (fromIntegral mask)
               (fromIntegral alphaMode) alphaCutoff (if doubleSided then 1 else 0)
               (if unlit then 1 else 0) (if clearcoat then 1 else 0)
               (if transmission then 1 else 0) (if volume then 1 else 0)

foreign import ccall "scene_set_gltf_material_v2"
  c_scene_set_gltf_material
    :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8
    -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8
    -> Ptr Float -> Ptr Float -> Ptr Word8
    -> Word16 -> Word8 -> Float -> Word8 -> Word8 -> Word8 -> Word8 -> Word8 -> IO ()

-- | Process-lifetime PBR resolver counts: eligible descriptor observations,
-- active PBR material resolutions, and coherent-fallback resolutions.
sceneGetPbrPopulation :: IO (Word64, Word64, Word64)
sceneGetPbrPopulation =
  alloca $ \seenP -> alloca $ \activeP -> alloca $ \fallbackP -> do
    c_scene_get_pbr_population seenP activeP fallbackP
    (,,) <$> peek seenP <*> peek activeP <*> peek fallbackP

foreign import ccall unsafe "scene_get_pbr_population"
  c_scene_get_pbr_population :: Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

-- | [OVR-FALL] process-lifetime glTF-override face resolutions: (PBR kept,
-- xform only, texture only) as faces x frames, then the DISTINCT face counts
-- (PBR kept, xform only, texture only, fallthrough = kept | xform). Instrumentation only.
sceneGetOvrFallthrough :: IO ((Word64, Word64, Word64), (Word64, Word64, Word64, Word64))
sceneGetOvrFallthrough =
  allocaArray 7 $ \p -> do
    let at = advancePtr p
    c_scene_get_ovr_fallthrough (at 0) (at 1) (at 2) (at 3) (at 4) (at 5) (at 6)
    [onT, offT, onlyT, onF, offF, onlyF, fallF] <- peekArray 7 p
    pure ((onT, offT, onlyT), (onF, offF, onlyF, fallF))

foreign import ccall unsafe "scene_get_ovr_fallthrough"
  c_scene_get_ovr_fallthrough :: Ptr Word64 -> Ptr Word64 -> Ptr Word64
                              -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

-- | Ship-of-Theseus item 4 (d): remove one FIFO-evicted GLTF material from the
-- engine-owned table. Paired with 'sceneSetGltfMaterial'; together they are the only
-- engine-table mutators (no per-frame clear+refeed, no TP wipe). Render-thread only.
sceneRemoveGltfMaterial :: BS.ByteString -> IO ()
sceneRemoveGltfMaterial matID =
  BS.useAsCString matID $ \mP -> c_scene_remove_gltf_material (castPtr mP)

foreign import ccall "scene_remove_gltf_material"
  c_scene_remove_gltf_material :: Ptr Word8 -> IO ()

-- Ship-of-Theseus item 5: engineSetObjectHoverhash / engineClearHoverhashTable /
-- engineSetHoverhashBatch are GONE. The picking hash is now computed engine-side from
-- each scene object's own fullId (uuidToMeshHashCpp, draw_builder.cpp) at build time â€”
-- no Haskell feed and no g_hoverHashTable. (rendererSetHoverHash, the HOVERED-object
-- outline uniform, is a separate path and stays.)

-- | A1 step-4 (4a-2): register one mesh's face-data fallback. Low-level â€” the
-- caller (OpenGirl shadow block) marshals: meshIDp (16 bytes), texIDsp
-- (texIdCount*16 bytes), facesp (faceCount CTextureEntry, via textureEntryToC).
sceneSetFacedataFallback
  :: Ptr Word8 -> Ptr Word8 -> Word8 -> Ptr () -> Word8 -> IO ()
sceneSetFacedataFallback = c_scene_set_facedata_fallback

foreign import ccall "scene_set_facedata_fallback"
  c_scene_set_facedata_fallback
    :: Ptr Word8 -> Ptr Word8 -> Word8 -> Ptr () -> Word8 -> IO ()

sceneClearFacedataFallback :: IO ()
sceneClearFacedataFallback = c_scene_clear_facedata_fallback
foreign import ccall "scene_clear_facedata_fallback"
  c_scene_clear_facedata_fallback :: IO ()

-- | A1 step-4b: per-frame registry clears for the PRODUCTION submit lane. The
-- submit gate calls these BEFORE re-registering the current resident snapshot so
-- the engine mesh/sculpt/volume registries hold ONLY this frame's resident
-- geometry â€” no stale evicted entries the C++ build would draw into freed buffers
-- (device-lost). Mirrors the Haskell draw loop's per-frame snapshot resolve.
-- NB: binds the LIGHTWEIGHT engine_clear_mesh_entries (mesh registry only), NOT
-- engine_clear_mesh_registry (the heavy TP clear that also wipes material/texture
-- caches â€” calling that per-frame would rebuild every material every frame).
engineClearMeshRegistry :: IO ()
engineClearMeshRegistry = c_engine_clear_mesh_entries
foreign import ccall "engine_clear_mesh_entries"
  c_engine_clear_mesh_entries :: IO ()

-- | A3 NRRETAIN incremental prune: erase ONE mesh UUID from the engine
-- g_meshRegistry (engine_unregister_mesh). Used by the incremental re-feed to
-- drop meshes that LEFT this frame's CEReady snapshot (evicted), replacing the
-- per-frame full engine_clear_mesh_entries .clear(). Erases the registry entry
-- ONLY â€” the ready-set/hover-hash are re-fed full each frame, so co-membership
-- is not assumed. Render-thread only.
{-# INLINE engineUnregisterMesh #-}
engineUnregisterMesh :: BS.ByteString -> IO ()
engineUnregisterMesh uuid16 =
  BS.useAsCString uuid16 $ \p -> c_engine_unregister_mesh (castPtr p)
foreign import ccall "engine_unregister_mesh"
  c_engine_unregister_mesh :: Ptr Word8 -> IO ()

engineClearSculptRegistry :: IO ()
engineClearSculptRegistry = c_engine_clear_sculpt_registry
foreign import ccall "engine_clear_sculpt_registry"
  c_engine_clear_sculpt_registry :: IO ()

engineClearVolumeRegistry :: IO ()
engineClearVolumeRegistry = c_engine_clear_volume_registry
foreign import ccall "engine_clear_volume_registry"
  c_engine_clear_volume_registry :: IO ()

-- | A1 step-4 (4a-1): the skipUntextured gate's failed-texture set + hide flag.
-- engineMarkTextureFailed MUST be driven from the RENDER thread (drained from the
-- HS failed set each shadow frame), never the worker thread (UDP-thread race).
engineMarkTextureFailed :: BS.ByteString -> IO ()
engineMarkTextureFailed uuid16 =
  BS.useAsCString uuid16 $ \p -> c_engine_mark_texture_failed (castPtr p)
foreign import ccall "engine_mark_texture_failed"
  c_engine_mark_texture_failed :: Ptr Word8 -> IO ()

engineClearFailedTextures :: IO ()
engineClearFailedTextures = c_engine_clear_failed_textures
foreign import ccall "engine_clear_failed_textures"
  c_engine_clear_failed_textures :: IO ()

engineSetHideUntextured :: Word8 -> IO ()
engineSetHideUntextured = c_engine_set_hide_untextured
foreign import ccall "engine_set_hide_untextured"
  c_engine_set_hide_untextured :: Word8 -> IO ()

-- | FEEDBACK LOOP (2026-06-27 floor fix): drain the engine's "held texture" set â€” the
-- textures the C++ skipUntextured gate is holding a prim for â€” as raw 16-byte UUID
-- ByteStrings. The caller folds these into the texture request set so EVERY held
-- texture gets requested regardless of which admission path missed it. The engine
-- re-inserts still-held textures next frame, so draining every frame is safe.
engineDrainHeldTextures :: IO [BS.ByteString]
engineDrainHeldTextures = allocaBytes (maxHeld * 16) $ \buf -> do
  n <- c_renderer_drain_held_textures buf (fromIntegral maxHeld)
  let go i acc
        | i < 0     = pure acc
        | otherwise = do
            bs <- BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)
            go (i - 1) (bs : acc)
  go (fromIntegral n - 1) []
  where maxHeld = 4096
foreign import ccall "renderer_drain_held_textures"
  c_renderer_drain_held_textures :: Ptr Word8 -> CInt -> IO CInt

-- | A3 stage-b NRDRAW (flip-prep 4a): feed one mesh UUID into the C++ per-mesh
-- CE-READY set. Fed mod-31 over Map.keys meshSnapshot from the RENDER thread (same
-- discipline as engineMarkTextureFailed). The C++ static-mesh lane skips any
-- registered mesh NOT in this set, matching the Haskell lookupMeshWithSnapshot draw
-- gate exactly (under OPENGIRL_TIER_CONFIRM_ON_HOT=ON, the default) and closing
-- NRDRAW cppOnly. Same BS.ByteString/uuidBytes marshalling as engineMarkTextureFailed.
{-# INLINE engineSetMeshReady #-}
engineSetMeshReady :: BS.ByteString -> IO ()
engineSetMeshReady uuid16 =
  BS.useAsCString uuid16 $ \p -> c_engine_set_mesh_ready (castPtr p)
foreign import ccall "engine_set_mesh_ready"
  c_engine_set_mesh_ready :: Ptr Word8 -> IO ()

{-# INLINE engineClearMeshReady #-}
engineClearMeshReady :: IO ()
engineClearMeshReady = c_engine_clear_mesh_ready
foreign import ccall "engine_clear_mesh_ready"
  c_engine_clear_mesh_ready :: IO ()

-- | BATCH mesh-ready feed: one FFI crossing for the whole confirmed-key set instead of
-- ~4750 'engineSetMeshReady' calls. The 16-byte UUIDs are concatenated and passed with
-- an explicit length (UUIDs contain NUL bytes, so 'useAsCStringLen', NOT 'useAsCString').
-- Sets the latch ON exactly like 'engineSetMeshReady'; an empty list leaves the
-- (already-armed) latch intact â€” preserving the cold-load "draw nothing" safety. Caller
-- still does engineClearMeshReady + engineArmMeshReady FIRST.
{-# INLINE engineSetMeshReadyBatch #-}
engineSetMeshReadyBatch :: [BS.ByteString] -> IO ()
engineSetMeshReadyBatch uuids =
  BS.useAsCStringLen (BS.concat uuids) $ \(p, _len) ->
    c_engine_set_mesh_ready_batch (castPtr p) (fromIntegral (length uuids))
foreign import ccall "engine_set_mesh_ready_batch"
  c_engine_set_mesh_ready_batch :: Ptr Word8 -> Word32 -> IO ()

-- | ITEM 3: the engine OWNS the per-frame mesh registry + upload-confirmation ready-set,
-- derived from its own g_mesh_by_uuid HOT inventory. Called each cache-miss frame; it
-- maintains g_meshRegistry + g_meshReadySet itself (the engine port of the deleted Haskell
-- pointer-gated re-feed; shadow-proven bit-identical, device-lost-safe superset; yeuph
-- eyes-approved 2026-06-28). Render-thread only.
{-# INLINE engineRefeedMeshesOwn #-}
engineRefeedMeshesOwn :: Word32 -> IO ()
engineRefeedMeshesOwn = c_engine_refeed_meshes_own
foreign import ccall "engine_refeed_meshes_own"
  c_engine_refeed_meshes_own :: Word32 -> IO ()

-- | A3 NRRETAIN ISSUE-2 fix: ARM the per-mesh ready-set latch (g_meshReadyActive)
-- WITHOUT inserting any key. The mesh-lane gate is a NO-OP whenever the latch is
-- false; the incremental upload-confirmation gate may feed an EMPTY confirmed set
-- on a cold-load / post-TP first frame, and engine_set_mesh_ready (which sets the
-- latch) is never called when the set is empty â€” so the gate would be bypassed and
-- fresh-byte meshes drawn (device-lost) on exactly the highest-risk frame. Calling
-- this immediately AFTER engineClearMeshReady and BEFORE the confirmed feed forces
-- the latch ON, so an empty confirmed set means "draw nothing this frame" (correct:
-- nothing is upload-confirmed yet) instead of "gate disabled". Render-thread only.
{-# INLINE engineArmMeshReady #-}
engineArmMeshReady :: IO ()
engineArmMeshReady = c_engine_arm_mesh_ready
foreign import ccall "engine_arm_mesh_ready"
  c_engine_arm_mesh_ready :: IO ()

-- | A3 NRRETAIN component 1 (churn close): feed Haskell's EXACT emitted localId set
-- for this frame. The C++ retain build emits ONLY objects in this set, so its
-- build-time frustum cull cannot diverge from Haskell's cull-time `visible` set
-- under fast orbit (which would otherwise add transient phantom gray retained
-- draws). Keyed by localId (Word32), NOT a UUID. Render-thread only; flag-armed.
{-# INLINE engineNrSetVisible #-}
engineNrSetVisible :: Word32 -> IO ()
engineNrSetVisible = c_engine_nr_set_visible
foreign import ccall "engine_nr_set_visible"
  c_engine_nr_set_visible :: Word32 -> IO ()

{-# INLINE engineNrClearVisible #-}
engineNrClearVisible :: IO ()
engineNrClearVisible = c_engine_nr_clear_visible
foreign import ccall "engine_nr_clear_visible"
  c_engine_nr_clear_visible :: IO ()

-- | A3 NRRETAIN INCREMENTAL DELTA feed (perf â€” close the under-motion regression).
-- On a NORMAL delta frame, feed the entered âˆª changed âˆª forced localId set via
-- 'engineNrSetDelta' (the C++ retain build then skips every KEPT-UNCHANGED object's
-- 2637-byte copy + cull + build, so perObjMs scales with |delta|) + the frustum-
-- exited via 'engineNrSetDeparted' (an EXPLICIT SceneRemove feed â€” the engine's
-- prev\cur derivation would full-wipe under a delta-only emit). On a RESYNC frame
-- (mod-31 / post-TP / empty-prev / first NRRETAIN frame / scene clear) skip the
-- delta feed entirely (the latch stays false) and feed the FULL `visible` via
-- 'engineNrSetVisible' so the build falls back to the full walk. 'engineNrClearDelta'
-- clears both the delta set and the departed list and disarms the latch â€” call it at
-- the top of EVERY NRRETAIN frame so a RESYNC frame is recognised by the empty/false
-- latch. Render-thread only; flag-armed (no-op flags-off).
{-# INLINE engineNrClearDelta #-}
engineNrClearDelta :: IO ()
engineNrClearDelta = c_engine_nr_clear_delta
foreign import ccall "engine_nr_clear_delta"
  c_engine_nr_clear_delta :: IO ()

{-# INLINE engineNrSetDelta #-}
engineNrSetDelta :: Word32 -> IO ()
engineNrSetDelta = c_engine_nr_set_delta
foreign import ccall "engine_nr_set_delta"
  c_engine_nr_set_delta :: Word32 -> IO ()

{-# INLINE engineNrSetDeparted #-}
engineNrSetDeparted :: Word32 -> IO ()
engineNrSetDeparted = c_engine_nr_set_departed
foreign import ccall "engine_nr_set_departed"
  c_engine_nr_set_departed :: Word32 -> IO ()

-- | FIX-A: force-arm the NRRETAIN delta latch WITHOUT inserting a member, so a
-- retained2Cv2 frame whose delta set is EMPTY is an armed no-op build (walks 0
-- objects, retains committed draws) rather than a full-snapshot resync walk. Call
-- on the delta branch AFTER engineNrClearDelta and with the engineNrSetDelta loop;
-- the RESYNC branch must NOT call it. Render-thread only.
{-# INLINE engineNrArmDelta #-}
engineNrArmDelta :: IO ()
engineNrArmDelta = c_engine_nr_arm_delta
foreign import ccall "engine_nr_arm_delta"
  c_engine_nr_arm_delta :: IO ()

-- | Run the SHADOW (non-submitted) C++ draw build for this frame and return the
-- non-rigged draw count the engine produced. The engine pulls its CURRENT
-- camera internally (same viewProj as the live cull), so Haskell passes only
-- the SL-space camera, draw distance, own-avatar localId, and frame counter.
-- Nothing is submitted; this is observability only. Render-thread only.
engineBuildDrawsShadow
  :: Float -> Float -> Float  -- ^ camSLx, camSLy, camSLz
  -> Float                    -- ^ drawDist
  -> Word32                   -- ^ myAvatarLocalID
  -> Word32                   -- ^ frameCount
  -> IO Word32                -- ^ C++ non-rigged draw count
engineBuildDrawsShadow = c_engine_build_draws_shadow

foreign import ccall "engine_build_draws_shadow"
  c_engine_build_draws_shadow
    :: Float -> Float -> Float  -- camSLx/y/z
    -> Float                    -- drawDist
    -> Word32                   -- myAvatarLocalID
    -> Word32                   -- frameCount
    -> IO Word32                -- C++ draw count

-- | A1 step-4b: PRODUCTION submit of the C++ non-rigged draws (OPENGIRL_EOD_SUBMIT,
-- default-off). Builds + submits to the GPU; returns the non-rigged draw count.
engineBuildDrawsSubmit :: Float -> Float -> Float -> Float -> Word32 -> Word32 -> IO Word32
engineBuildDrawsSubmit = c_engine_build_draws_submit

foreign import ccall "engine_build_draws_submit"
  c_engine_build_draws_submit
    :: Float -> Float -> Float -> Float -> Word32 -> Word32 -> IO Word32

-- | A3 RETAINED non-rigged add-to-graph (OPENGIRL_EOD_NRRETAIN, default-OFF). Builds
-- the C++ non-rigged draws (residency/null-buffer device-lost guards active) and
-- routes them per-object into the engine's RETAINED scene-graph lanes WITH picking
-- hashes + per-frame tier reconciliation. The retained sibling of
-- engineBuildDrawsSubmit; mirrors engineBuildSkinnedDrawsAddToGraph. Returns the
-- number of objects added to the graph this frame. Render-thread only.
{-# INLINE engineBuildNonriggedDrawsAddToGraph #-}
engineBuildNonriggedDrawsAddToGraph
  :: Float -> Float -> Float  -- ^ camSLx, camSLy, camSLz
  -> Float                    -- ^ drawDist
  -> Word32                   -- ^ myAvatarLocalID
  -> Word32                   -- ^ frameCount
  -> IO Word32                -- ^ objects added
-- PIN_RENDER: the scoped cache/oracle wraps the existing safe native build.
engineBuildNonriggedDrawsAddToGraph x y z dist avatar frame =
  withFeedBuild frame $ c_engine_build_nonrigged_draws_add_to_graph x y z dist avatar frame

foreign import ccall "engine_build_nonrigged_draws_add_to_graph"
  c_engine_build_nonrigged_draws_add_to_graph
    :: Float -> Float -> Float -> Float -> Word32 -> Word32 -> IO Word32

-- | Default-on per-frame handoff for bone-animated retained non-rigged attachments.
-- OPENGIRL_ATTACH_FOLLOW=0 is the behavior opt-out.
{-# INLINE engineAttachmentFollowTick #-}
engineAttachmentFollowTick :: Word32 -> IO Word32
engineAttachmentFollowTick = c_engine_attachment_follow_tick

foreign import ccall "engine_attachment_follow_tick"
  c_engine_attachment_follow_tick :: Word32 -> IO Word32

-- | [ATTORACLE] attachment bugs 1 + 2 (lane B, 2026-09-24): LEG-ONLY oracle driver (OPENGIRL_ATTACH_ORACLE=1).
-- frame, sampled avatar lids, roots (7 floats each: render-root pos + rot xyzw, SL), world-matrix buffers, count,
-- self lid, camera yaw (rad, SL), light lids, light positions (3 floats each, SL), light count.
-- | [ATTLIVE] attachment bugs 1 + 2 FIX (lane B, 2026-09-24): bind each avatar's drawn root (7 floats, SL) +
-- world-matrix buffer for THIS frame (frame, lids, roots, buffers, count).
foreign import ccall "scene_attach_live_bind"
  sceneAttachLiveBind :: Word32 -> Ptr Word32 -> Ptr Float -> Ptr (Ptr Float) -> Word32 -> IO ()

-- | [ATTLIVE] one attachment prim's live world position (SL) this frame; 0 = not composed (keep the resolve).
foreign import ccall "scene_attach_live_world_pos"
  sceneAttachLiveWorldPos :: Word32 -> Word32 -> Ptr Float -> IO CInt

-- | [GPLT] L1a (lane-HPC 2026-11-25): every avatar-rooted light's live world position (SL) in ONE call and one gather
-- (frame, lids, count, out 3 floats per lid, out ok byte per lid). ok = 1 exactly where 'sceneAttachLiveWorldPos'
-- returns 1, with the same floats. Returns the ok count.
foreign import ccall "scene_attach_live_world_pos_batch"
  sceneAttachLiveWorldPosBatch :: Word32 -> Ptr Word32 -> Word32 -> Ptr Float -> Ptr Word8 -> IO Word32

-- | [PETROOT] P1 FIX (lane-PET-B, 2026-11-07): hand the engine the animesh owner-root lids (lids, count), change-
-- driven from the 60-frame sweep; the follow tick composes the worn pets' skin roots from them every frame.
foreign import ccall "scene_attach_live_owners_set"
  sceneAttachLiveOwnersSet :: Ptr Word32 -> Word32 -> IO ()

foreign import ccall "engine_attach_oracle_tick"
  engineAttachOracleTick :: Word32 -> Ptr Word32 -> Ptr Float -> Ptr (Ptr Float) -> Word32 -> Word32
                         -> Float -> Ptr Word32 -> Ptr Float -> Word32 -> IO ()

-- | MISSION-04 default-off, read-only numeric attachment-follow probe.
{-# INLINE engineAttachmentFollowProbe #-}
engineAttachmentFollowProbe :: Word32 -> Word32 -> IO ()
engineAttachmentFollowProbe = c_engine_attachment_follow_probe

foreign import ccall "engine_attachment_follow_probe"
  c_engine_attachment_follow_probe :: Word32 -> Word32 -> IO ()

-- | [NRDRIFT] LIVE retained-set drift oracle (default-ON, cadence OPENGIRL_NRDRIFT_EVERY).
-- Re-runs the engine's OWN full non-rigged build into a scratch buffer and diffs it vs
-- the live retained _objects set the delta feed maintains, printing a [NRDRIFT] window
-- line (compared/retainedOnly/rebuiltOnly/fieldMism). The permanent, engine-internal
-- replacement for the DEFUNCT [DRAWREC-A1DIFF]. Skips live full-walk (RESYNC) frames
-- engine-side. Nothing submitted / no graph mutation. Render-thread only.
{-# INLINE engineNrdriftCheck #-}
engineNrdriftCheck
  :: Float -> Float -> Float  -- ^ camSLx, camSLy, camSLz
  -> Float                    -- ^ drawDist
  -> Word32                   -- ^ myAvatarLocalID
  -> Word32                   -- ^ frameCount
  -> IO ()
engineNrdriftCheck = c_engine_nrdrift_check

foreign import ccall "engine_nrdrift_check"
  c_engine_nrdrift_check
    :: Float -> Float -> Float -> Float -> Word32 -> Word32 -> IO ()

-- | Clear the NRRETAIN per-object tracking set (call on TP / scene clear so a stale
-- prev-set does not SceneRemove fresh-region objects).
{-# INLINE engineNrRetainClear #-}
engineNrRetainClear :: IO ()
engineNrRetainClear = c_engine_nrretain_clear

foreign import ccall "engine_nrretain_clear"
  c_engine_nrretain_clear :: IO ()

-- ================================================================
-- EOD Path A1 per-slot DIFF oracle (OPENGIRL_DRAWBUILD_SHADOW, non-production)
--
-- Reads back the C++ shadow build's MESH-STATIC draw records so Haskell can diff
-- them PER-SLOT (keyed by objLID*256+slot) against its own production
-- DrawCommand records, to find where the C++ builder diverges before any
-- production flip. The C++ side (engine/draw_builder.cpp) records ONLY the
-- registered-non-rigged-mesh lane (sculpt / prim / rigged / GLTF excluded), and
-- excludes vb/ib/material HANDLE bits (recycle => false-fail). Geometry +
-- renderLayer are exact-0 comparable; modelMatrix / worldCenter / worldRadius
-- are tolerant-compare (quatMul-associativity divergence is expected). All dead
-- unless the shadow flags (the call site gates the readback). 120 bytes
-- (A3 stage-b added a1HoverHash, 116->120).
-- ================================================================

-- | One mesh-static draw record from the C++ shadow build. Mirrors the C++
-- 'DrawBuildA1Rec' (pack(1), 120 bytes). NO handle bits (vb\/ib\/material) â€”
-- excluded by construction so evict->realloc recycling can't false-fail.
data DrawBuildA1Rec = DrawBuildA1Rec
  { a1ObjLID      :: !Word32
  , a1Slot        :: !Word32
  , a1FirstVertex :: !Word32
  , a1VertexCount :: !Word32
  , a1FirstIndex  :: !Word32
  , a1IndexCount  :: !Word32
  , a1RenderLayer :: !Word32
  , a1ModelMatrix :: ![Float]   -- ^ 16 floats, column-major (as poked by C++)
  , a1WorldCenter :: !(Float, Float, Float)
  , a1WorldRadius :: !Float
  , a1MaterialKey :: !Word64   -- ^ A1 step-3 canonical material key (resolved params)
  , a1HoverHash   :: !Word32   -- ^ A3 stage-b: Haskell-fed CRC32 picking hash (0 if un-fed)
  } deriving (Show, Eq)

instance Storable DrawBuildA1Rec where
  sizeOf    _ = 120
  alignment _ = 1
  peek p = do
    objLID <- peekByteOff p 0  :: IO Word32
    slot   <- peekByteOff p 4  :: IO Word32
    fv     <- peekByteOff p 8  :: IO Word32
    vc     <- peekByteOff p 12 :: IO Word32
    fi     <- peekByteOff p 16 :: IO Word32
    ic     <- peekByteOff p 20 :: IO Word32
    rl     <- peekByteOff p 24 :: IO Word32
    let fp = castPtr (p `plusPtr` 28) :: Ptr Float
    mm <- mapM (peekElemOff fp) [0..15]
    cx <- peekByteOff p 92  :: IO Float
    cy <- peekByteOff p 96  :: IO Float
    cz <- peekByteOff p 100 :: IO Float
    wr <- peekByteOff p 104 :: IO Float
    mk <- peekByteOff p 108 :: IO Word64
    hh <- peekByteOff p 116 :: IO Word32
    return $ DrawBuildA1Rec objLID slot fv vc fi ic rl mm (cx,cy,cz) wr mk hh
  poke _ _ = error "DrawBuildA1Rec: readback-only (poke unused)"

-- | sizeof guard â€” MUST equal the 'sizeOf' of the Haskell 'DrawBuildA1Rec' (120).
foreign import ccall "engine_drawbuild_a1_sizeof_rec"
  drawBuildA1SizeofRec :: IO Word32

-- | Number of mesh-static records captured by the last shadow build.
foreign import ccall "engine_drawbuild_a1_count"
  drawBuildA1Count :: IO Word32

-- | Read back the C++ shadow build's mesh-static records. Returns the records
-- read (capped) plus the TRUE engine-side count: when the true count exceeds the
-- cap the caller treats it as a cap-hit and SKIPS the diff (never a silent
-- truncation). Render-thread only.
drawBuildA1Get :: IO ([DrawBuildA1Rec], Int)
drawBuildA1Get =
  allocaArray maxOut $ \buf -> do
    true_ <- c_engine_drawbuild_a1_get buf (fromIntegral maxOut)
    let n = min (fromIntegral true_) maxOut
    recs <- peekArray n buf
    return (recs, fromIntegral true_)
  where maxOut = 65536 :: Int

foreign import ccall "engine_drawbuild_a1_get"
  c_engine_drawbuild_a1_get
    :: Ptr DrawBuildA1Rec        -- out
    -> Word32                    -- maxOut
    -> IO Word32                 -- TRUE count

-- ================================================================
-- A2 Stage-b slice-1: C++ SKINNED-draw build + DIFF oracle (non-production)
--
-- The A1-analog for the rigged lane. Haskell registers the per-emit skinned
-- INPUTS (the values it already holds at emitSkinnedSingle'/emitSkinnedPerFace'
-- â€” vb/ib/material/skinnedMM/palette-ptrs/jointCount/renderLayer/hoverHash + the
-- per-face ranges + per-face visible bits the load-bearing visibility classifier
-- decided). engine_build_skinned_draws ASSEMBLES the 136-byte SkinnedDrawCommand
-- POD from them (NEVER submitted) and records the per-slot SDC for the
-- [SKINREC-A2DIFF] diff. The palette pointers are pass-through only (never
-- freed/owned C++-side). KEY = the SDC array slot. All dead unless the shadow
-- oracle drives it. Render-thread only.
-- ================================================================

-- | Begin a fresh skinned-input registration cycle (clears input + record tables).
foreign import ccall "engine_skin_input_begin"
  engineSkinInputBegin :: IO ()

-- | Register one per-emit skinned input unit (mode 0=single, 1=per-face). For a
-- single emit pass nFaces=1 with faceStarts=[0], faceCounts=[totalIdxCount],
-- faceVisible=[1]. For a per-face emit pass the per-face ranges + visible bits.
-- The two palette WordPtrs are pass-through (never owned C++-side). Register in
-- emit order; baseSlot = the SDC array slot of the first emit of this unit.
engineRegisterSkinInput
  :: Word32        -- ^ avatarLID
  -> Word32        -- ^ baseSlot (SDC array slot of first emit)
  -> Word8         -- ^ mode (0=single, 1=per-face)
  -> Word64        -- ^ vb (BufferHandle)
  -> Word64        -- ^ ib (BufferHandle)
  -> [Float]       -- ^ mm (16 floats, column-major as poked)
  -> Word32        -- ^ renderLayer
  -> Word8         -- ^ index32
  -> Word32        -- ^ jointCount
  -> WordPtr       -- ^ jointMatPtr
  -> WordPtr       -- ^ invBindPtr
  -> Word32        -- ^ hoverHash
  -> Word32        -- ^ paletteId (A3 retain: Haskell-minted pid; 0 = no retain)
  -> Word32        -- ^ meshIdBase (A3 retain: scene-graph meshId base)
  -> Word32        -- ^ removeRange (A3 retain: removeSkinnedMeshRange count, 0=none)
  -> [Word32]      -- ^ faceStarts
  -> [Word32]      -- ^ faceCounts
  -> [Word8]       -- ^ faceVisible
  -> [Word64]      -- ^ faceMaterials (per-face MaterialHandle)
  -> IO ()
engineRegisterSkinInput avatarLID baseSlot mode vb ib mm
                        renderLayer index32 jointCount jmp ibp hoverHash
                        paletteId meshIdBase removeRange
                        faceStarts faceCounts faceVisible faceMaterials =
  withArray mm            $ \mmP ->
  withArray faceStarts    $ \sP ->
  withArray faceCounts    $ \cP ->
  withArray faceVisible   $ \vP ->
  withArray faceMaterials $ \fmP ->
    c_engine_register_skin_input avatarLID baseSlot mode vb ib mmP
      renderLayer index32 jointCount
      (fromIntegral jmp)   -- WordPtr -> Word64 (raw palette address, pass-through)
      (fromIntegral ibp)
      hoverHash paletteId meshIdBase removeRange
      (fromIntegral (length faceStarts)) sP cP vP fmP

foreign import ccall "engine_register_skin_input"
  c_engine_register_skin_input
    :: Word32 -> Word32 -> Word8
    -> Word64 -> Word64
    -> Ptr Float -> Word32 -> Word8
    -> Word32 -> Word64 -> Word64
    -> Word32 -> Word32 -> Word32 -> Word32
    -> Word32
    -> Ptr Word32 -> Ptr Word32 -> Ptr Word8 -> Ptr Word64
    -> IO ()

-- | Assemble the SDCs from the registered inputs (NOT submitted). Returns count.
foreign import ccall "engine_build_skinned_draws"
  engineBuildSkinnedDraws :: IO Word32

-- | RETAINED skinned add-to-graph (UNCONDITIONAL â€” the engine owns skinned draws).
-- Routes the assembled skinned SDCs into the engine's retained scene-graph lane
-- (removeSkinnedMeshRange + addSkinnedWithPalette per unit) so the cache-hit fast
-- path re-renders avatars with zero per-frame work. Requires the per-unit
-- paletteId/meshIdBase/removeRange forwarded via 'engineRegisterSkinInput'.
-- Returns the SDC count added.
foreign import ccall "engine_build_skinned_draws_add_to_graph"
  engineBuildSkinnedDrawsAddToGraph :: IO Word32

-- | Observer-only R9 attribution from the most recent production self-build.
-- This is deliberately separate from the OA2 structural-differ export schema.
data R9EngineAvatarDiag = R9EngineAvatarDiag
  { r9dAvatarLid      :: !Word32
  , r9dBuildMask      :: !Word32
  , r9dInputRecords   :: !Word32
  , r9dRetainedRecords :: !Word32
  , r9dStateFlags     :: !Word32
  , r9dPaletteId      :: !Word32
  , r9dBuildSeq       :: !Word32
  } deriving (Eq, Show)

foreign import ccall "engine_visual_r9_snapshot_avatar_diag"
  c_engine_visual_r9_snapshot_avatar_diag
    :: Ptr Word32 -> Word32 -> Ptr Word32 -> Word32 -> IO Word32

-- | Snapshot seven uint32 words per requested avatar. The C++ readback performs
-- one bounded scan of current skinned inputs; callers should invoke it only
-- while the R9 oracle is armed.
engineVisualR9SnapshotAvatarDiag :: [Word32] -> IO [R9EngineAvatarDiag]
engineVisualR9SnapshotAvatarDiag [] = pure []
engineVisualR9SnapshotAvatarDiag lids =
  withArray lids $ \lidP ->
    allocaArray (length lids * 7) $ \outP -> do
      written <- c_engine_visual_r9_snapshot_avatar_diag
                   lidP (fromIntegral (length lids)) outP 7
      if written /= fromIntegral (length lids)
        then fail ("R9 engine diagnostic short write: " ++ show written
                   ++ " /= " ++ show (length lids))
        else do
          wordsOut <- peekArray (length lids * 7) outP
          pure (decode wordsOut)
  where
    decode (lid:mask:inputs:retained:stateFlags:paletteId:buildSeq:rest) =
      R9EngineAvatarDiag lid mask inputs retained stateFlags paletteId buildSeq
        : decode rest
    decode [] = []
    decode _ = error "R9 engine diagnostic malformed record"

-- ================================================================
-- STEP-7 (engine-owned rigged registration) â€” ADDITIVE feeds (7a)
-- These populate engine-side tables that NOTHING reads yet; the engine
-- self-enumeration (7c) consumes them. Zero behaviour change at 7a.
-- ================================================================

-- | 7a: register one rigged mesh's per-mesh invBind pointer (build-once content,
-- keyed by mesh UUID) into the engine g_riggedMeshInvBind. Pass-through WordPtr
-- (never owned C++-side), mirrors the per-frame invBindPtr sharing in
-- 'engineRegisterSkinInput'.
engineRiggedMeshSetInvbind :: BS.ByteString -> WordPtr -> Word32 -> IO ()
engineRiggedMeshSetInvbind meshUuid invBindPtr jointCount =
  BS.useAsCString meshUuid $ \mP ->
    c_engine_rigged_mesh_set_invbind (castPtr mP) (fromIntegral invBindPtr) jointCount

foreign import ccall "engine_rigged_mesh_set_invbind"
  c_engine_rigged_mesh_set_invbind :: Ptr Word8 -> Word64 -> Word32 -> IO ()

-- | 7a: set one avatar's per-rebuild-frame skin state (root M44 column-major +
-- Haskell-minted restW pid + crowd lodBias + numBones + gated) into engine
-- g_avatarSkinState, keyed by avatar ROOT localId. Cleared each rebuild frame by
-- 'engineSkinInputBegin'.
engineAvatarSkinStateSet :: Word32 -> [Float] -> Word32 -> Float -> Word32 -> Word8 -> IO ()
engineAvatarSkinStateSet avatarLID rootM44 paletteId lodBias numBones gated =
  withArray rootM44 $ \mP ->
    c_engine_avatar_skin_state_set avatarLID mP paletteId lodBias numBones gated

foreign import ccall "engine_avatar_skin_state_set"
  c_engine_avatar_skin_state_set
    :: Word32 -> Ptr Float -> Word32 -> Float -> Word32 -> Word8 -> IO ()

-- | 7a validation counters (confirm the additive tables populate).
foreign import ccall "engine_rigged_invbind_count"
  engineRiggedInvbindCount :: IO Word32
foreign import ccall "engine_avatar_skin_state_count"
  engineAvatarSkinStateCount :: IO Word32

-- ================================================================
-- STEP-7 7b/7c â€” engine-owned rigged registration SHADOW (default-OFF)
-- ================================================================

-- | 7b: upsert one rigged mesh's LOD-independent decision (mode/renderLayer + per-face
-- visible/material + occlusion override), keyed by the mesh object's localId, carrying
-- the Haskell-resolved avatarLID. Persisted engine-side. Called from dispatchRigged.
engineRiggedSetDecisions
  :: Word32 -> Word32 -> Word8 -> Word32 -> Word32
  -> [Word8] -> [Word64] -> [Word32] -> [Word32] -> Word8 -> Word64 -> Word64 -> Word32 -> [Word64] -> IO ()
engineRiggedSetDecisions objLID avatarLID mode renderLayer nFaces
                         faceVisible faceMaterial faceStart faceCount occlValid occlIb occlVb occlEic faceMatKey =
  withArray faceVisible  $ \vP ->
  withArray faceMaterial $ \mP ->
  withArray faceStart    $ \sP ->
  withArray faceCount    $ \cP ->
  withArray faceMatKey   $ \kP ->
    c_engine_rigged_set_decisions objLID avatarLID mode renderLayer nFaces
      vP mP sP cP occlValid occlIb occlVb occlEic kP

foreign import ccall "engine_rigged_set_decisions"
  c_engine_rigged_set_decisions
    :: Word32 -> Word32 -> Word8 -> Word32 -> Word32
    -> Ptr Word8 -> Ptr Word64 -> Ptr Word32 -> Ptr Word32 -> Word8 -> Word64 -> Word64 -> Word32 -> Ptr Word64 -> IO ()

foreign import ccall "engine_rigged_clear_decisions"
  engineRiggedClearDecisions :: IO ()
foreign import ccall "engine_rigged_decisions_count"
  engineRiggedDecisionsCount :: IO Word32

-- | 7c: enable the engine self-enumeration shadow (1=on). Call once at startup.
foreign import ccall "engine_skinown_shadow_set"
  engineSkinownShadowSet :: Word8 -> IO ()
-- | 7c: clear the per-frame self-enum set (legacy â€” the standalone build clears itself).
foreign import ccall "engine_skinown_begin"
  engineSkinownBegin :: IO ()

-- | 7c: build the engine's FULL visible rigged set into g_skinInputsOwn (standalone
-- enumeration: camera/frustum/nearby like the residency query, RIGGED meshes only, NOT
-- delta-gated; clears g_skinInputsOwn first; reads g_avatarSkinState + g_riggedDecisions
-- + g_riggedMeshInvBind). NEVER submits â€” read by engineSkinownDiff only. Args:
-- camSL x/y/z, drawDist, myAvatarLocalID, marginScale (1.0 == the draw cull).
foreign import ccall "engine_build_skinned_draws_own"
  engineBuildSkinnedDrawsOwn
    :: Float -> Float -> Float -> Float -> Word32 -> Float -> Word8 -> IO ()

-- | FB1S (2026-08-13): SPLICE + LIVE RE-STAMP. Replaces the inline
-- 'engineBuildSkinnedDrawsOwn' production call. Under the default-ON arm
-- (@OPENGIRL_FB1S@) the build itself runs one frame earlier, at the tail of the
-- engine thread's @endFrameBody@; this call splices those records into @g_skinInputs@,
-- re-stamping @mm@ and @paletteId@ from the avatar feed that just ran, dropping records
-- for departed/gated avatars and for buffers retired inside the window, and arming the
-- NEXT body build with this frame's camera params.
--
-- MUST be called AFTER the per-avatar 'engineAvatarSkinStateSet' feed (the re-stamp reads
-- it) and BEFORE 'engineBuildSkinnedDrawsAddToGraph' (which consumes the result).
--
-- The last argument mirrors the caller's @skinnedBuildFrame@ cache gate: 0 => arm nothing.
-- With the flag OFF this builds inline, right here, byte-identical to master.
-- Contract, frame ledger and divergence bound: @_FB1S_PREREG_2026-08-13.md@ and the block
-- above @engine_skin_input_begin@ in draw_builder.cpp.
foreign import ccall "engine_skinned_body_splice"
  engineSkinnedBodySplice
    :: Float -> Float -> Float -> Float -> Word32 -> Float -> Word8 -> IO ()

-- | [L1F] (Duet item 149) print-only: the caller's reason for arming this frame's skinned
-- build (the drawCacheFireMask bits; 0x8000 = loop-delete off). Call just before
-- 'engineSkinnedBodySplice'; the engine carries it into the build's [L1F] row and never
-- reads it for any decision.
foreign import ccall unsafe "engine_l1_note_arm_cause"
  engineL1NoteArmCause :: Word32 -> IO ()

-- | AVATAR BUDGET: push the over-budget (cheap-tier) avatar LocalID set to the engine
-- BEFORE 'engineBuildSkinnedDrawsOwn'. The engine force-selects the lowest resident LOD
-- and skips the occlusion filter for these avatars. Called every production build frame
-- (an empty list clears the set => today's force-high build). See @engine_avbudget_set_cheap@.
engineAvBudgetSetCheap :: [Word32] -> IO ()
engineAvBudgetSetCheap lids =
  withArray lids $ \p -> c_engine_avbudget_set_cheap p (fromIntegral (length lids))

foreign import ccall "engine_avbudget_set_cheap"
  c_engine_avbudget_set_cheap :: Ptr Word32 -> Word32 -> IO ()

-- | 7c: diff the engine self-enumerated set vs Haskell's registered g_skinInputs.
-- Returns (hsBodyUnits, matched, fieldMismatch, hsOnly, engineOnly, firstMismatchField).
engineSkinownDiff :: IO (Word32, Word32, Word32, Word32, Word32, Word32)
engineSkinownDiff =
  alloca $ \mP -> alloca $ \fP -> alloca $ \hP -> alloca $ \eP -> alloca $ \ffP -> do
    total   <- c_engine_skinown_diff mP fP hP eP ffP
    matched <- peek mP; mism <- peek fP; hsOnly <- peek hP
    engOnly <- peek eP; ff <- peek ffP
    pure (total, matched, mism, hsOnly, engOnly, ff)

foreign import ccall "engine_skinown_diff"
  c_engine_skinown_diff
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO Word32

-- | 7c skip-reason counters from the last engine_build_skinned_draws_own:
-- (seen, built, noDecision, noAvatar, notResident). Proves WHY hsOnly happens
-- (notResident = benign 1-frame g_meshRegistry residency lag).
engineSkinownSkipStats :: IO (Word32, Word32, Word32, Word32, Word32)
engineSkinownSkipStats =
  alloca $ \s -> alloca $ \b -> alloca $ \d -> alloca $ \a -> alloca $ \r -> do
    c_engine_skinown_skipstats s b d a r
    (,,,,) <$> peek s <*> peek b <*> peek d <*> peek a <*> peek r

foreign import ccall "engine_skinown_skipstats"
  c_engine_skinown_skipstats
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

-- | One assembled SkinnedDrawCommand readback record. Mirrors the C++
-- 'SkinDrawA2Rec' (pack(1), 141 bytes). Inputs are SHARED with Haskell by
-- construction, so even the handle/ptr bits are EXACT-0 comparable.
data SkinDrawA2Rec = SkinDrawA2Rec
  { a2AvatarLID   :: !Word32
  , a2Slot        :: !Word32
  , a2VertexBuffer :: !Word64
  , a2IndexBuffer  :: !Word64
  , a2FirstVertex :: !Word32
  , a2VertexCount :: !Word32
  , a2FirstIndex  :: !Word32
  , a2IndexCount  :: !Word32
  , a2Material    :: !Word64
  , a2ModelMatrix :: ![Float]   -- ^ 16 floats, column-major
  , a2RenderLayer :: !Word32
  , a2Index32     :: !Word8
  , a2JointCount  :: !Word32
  , a2JointMatPtr :: !Word64
  , a2InvBindPtr  :: !Word64
  , a2HoverHash   :: !Word32
  } deriving (Show, Eq)

instance Storable SkinDrawA2Rec where
  sizeOf    _ = 141
  alignment _ = 1
  peek p = do
    av  <- peekByteOff p 0   :: IO Word32
    sl  <- peekByteOff p 4   :: IO Word32
    vb  <- peekByteOff p 8   :: IO Word64
    ib  <- peekByteOff p 16  :: IO Word64
    fv  <- peekByteOff p 24  :: IO Word32
    vc  <- peekByteOff p 28  :: IO Word32
    fi  <- peekByteOff p 32  :: IO Word32
    ic  <- peekByteOff p 36  :: IO Word32
    mat <- peekByteOff p 40  :: IO Word64
    let fp = castPtr (p `plusPtr` 48) :: Ptr Float
    mm  <- mapM (peekElemOff fp) [0..15]
    rl  <- peekByteOff p 112 :: IO Word32
    i32 <- peekByteOff p 116 :: IO Word8
    jc  <- peekByteOff p 117 :: IO Word32
    jmp <- peekByteOff p 121 :: IO Word64
    ibp <- peekByteOff p 129 :: IO Word64
    hh  <- peekByteOff p 137 :: IO Word32
    return $ SkinDrawA2Rec av sl vb ib fv vc fi ic mat mm rl i32 jc jmp ibp hh
  poke _ _ = error "SkinDrawA2Rec: readback-only (poke unused)"

-- | sizeof guard â€” MUST equal 'sizeOf' of the Haskell 'SkinDrawA2Rec' (141).
foreign import ccall "engine_skinbuild_a2_sizeof_rec"
  skinBuildA2SizeofRec :: IO Word32

-- | Number of SDC records assembled by the last skinned build.
foreign import ccall "engine_skinbuild_a2_count"
  skinBuildA2Count :: IO Word32

-- | Read back the assembled SDC records + the TRUE count (cap-hit => SKIP).
skinBuildA2Get :: IO ([SkinDrawA2Rec], Int)
skinBuildA2Get =
  allocaArray maxOut $ \buf -> do
    true_ <- c_engine_skinbuild_a2_get (castPtr buf) (fromIntegral maxOut)
    let n = min (fromIntegral true_) maxOut
    recs <- peekArray n buf
    return (recs, fromIntegral true_)
  where maxOut = 65536 :: Int

foreign import ccall "engine_skinbuild_a2_get"
  c_engine_skinbuild_a2_get
    :: Ptr ()                    -- out (SkinDrawA2Rec*)
    -> Word32                    -- maxOut
    -> IO Word32                 -- TRUE count

-- ================================================================
-- GPU-driven Phase 1: Surgical transform SSBO updates
-- ================================================================

-- | Write a single model matrix to the transform SSBO at the given slot.
foreign import ccall "renderer_update_transform"
  rendererUpdateTransform :: Word32 -> Ptr Float -> IO ()

-- | Batch update: indices[i] = SSBO slot, matrices = NÃ—16 floats.
foreign import ccall "renderer_update_transforms_batch"
  rendererUpdateTransformsBatch :: Ptr Word32 -> Ptr Float -> Word32 -> IO ()

-- | Copy the draw-to-transform map (opaque draws).
-- Maps submission index â†’ SSBO slot (0xFFFFFFFF = dropped).
-- Returns number of entries written.
foreign import ccall "renderer_get_draw_transform_map"
  rendererGetDrawTransformMap :: Ptr Word32 -> Word32 -> IO Word32

-- ================================================================
-- Environment
-- ================================================================

foreign import ccall "renderer_set_environment"
  rendererSetEnvironment :: Ptr EnvironmentParams -> IO ()

foreign import ccall "renderer_set_sky_params"
  rendererSetSkyParams :: Ptr SkyParams -> IO ()

foreign import ccall "renderer_set_water_params"
  rendererSetWaterParams :: Ptr WaterParams -> IO ()

foreign import ccall "renderer_set_lights"
  rendererSetLights :: Ptr LightData -> Word32 -> IO ()

-- ================================================================
-- Threading
-- ================================================================

-- P0: resolves to the real DLL export renderer_set_parallel_mode (engine/
-- renderer_c_api.cpp); the former cbits no-op stub was removed.
foreign import ccall "renderer_set_parallel_mode"
  rendererSetParallelMode :: Word8 -> IO ()

-- OPENGIRL_GPU_SKIN_SPLIT: set the engine fill-path gate (binding 10/11). Call ONCE
-- at init with the same value as the gpuSkinSplitEnabled CAF (both read the env), so
-- the per-frame fill agrees with the pipeline spec constant (which is baked at init).
foreign import ccall unsafe "renderer_set_gpu_skin_split"
  c_renderer_set_gpu_skin_split :: Word8 -> IO ()

rendererSetGpuSkinSplit :: Bool -> IO ()
rendererSetGpuSkinSplit b = c_renderer_set_gpu_skin_split (if b then 1 else 0)

-- ================================================================
-- Window
-- ================================================================

foreign import ccall "renderer_notify_resize"
  rendererNotifyResize :: Word32 -> Word32 -> IO ()

-- ================================================================
-- Texture pipeline
-- ================================================================

-- distSq: camera-relative squared distance hint (lower = uploaded sooner).
-- Pass 0.0 for cold-load / unknown to give highest priority.
-- inFrustum: session-37 axis-2 â€” pass 1 if owning object intersects camera
-- frustum at queue time, 0 otherwise. Drives engine's texUploads* counters
-- (see FrameStatsC fsTexUploads* fields). Pass 0 from worker / cold-load
-- paths that have no scene-resolution context.
foreign import ccall "renderer_queue_texture_upload"
  rendererQueueTextureUpload :: Ptr Word8 -> Ptr Word8 -> Word32 -> Word32 -> Word32 -> Int32 -> CFloat -> Word8 -> Word8 -> IO Word8

foreign import ccall "renderer_lookup_texture"
  rendererLookupTexture :: Ptr Word8 -> IO TextureHandle

foreign import ccall "renderer_process_texture_queue"
  rendererProcessTextureQueue :: Word32 -> IO Word32

-- CPU-FPS draw-cache arc (Stage 1): drain the dedicated in-frustum completed-
-- upload counter (own consumer; does not race the PerfTrace frustum counters).
foreign import ccall "renderer_consume_drawgate_visible_uploads"
  rendererConsumeDrawGateVisibleUploads :: IO Word32

foreign import ccall "renderer_get_pending_texture_upload_count"
  rendererGetPendingTextureUploadCount :: IO Word32

-- [UPLGATE row 69, 2026-12-17] pending-upload backlog host bytes + the reject cap. One relaxed atomic load in
-- the engine, no lock, any thread (PIN class FREE). Real DLL exports: do NOT add them to cbits/imgui_stubs.c (a stub
-- there shadows the export in the viewer exe). M31_LINK_STUB: test/Gate/ffi_stubs.c (cap reads 0 there = gate off).
foreign import ccall unsafe "renderer_get_pending_texture_upload_bytes"
  rendererGetPendingTextureUploadBytes :: IO Word64

foreign import ccall unsafe "renderer_get_pending_texture_upload_bytes_cap"
  rendererGetPendingTextureUploadBytesCap :: IO Word64

-- [BAKE-OVERCAP] row 69 v4 (2026-12-18): mark uuid[16] as a viewer-started avatar bake; the engine then lets it
-- exceed the backlog cap by its allowance (64 MiB, opt-out OPENGIRL_BAKE_OVERCAP=0). Lock-free CAS insert, any
-- thread (PIN class FREE). Same stub rule as above: M31_LINK_STUB in test/Gate/ffi_stubs.c only.
foreign import ccall unsafe "renderer_texture_mark_bake"
  rendererTextureMarkBake :: Ptr Word8 -> IO ()

-- [UPLREJECT-SRC] row 69 v4: writes up to n Word64 diag fields, returns how many the engine has (13; the m31
-- stub returns 0). Fields: rc-2 rejects (cap, role-pending, cooldown) x (unmarked, marked bake), backlog peak
-- bytes, over-cap passes, BC7 cap refusals, marked ids, dropped marks, allowance bytes, cap bytes.
foreign import ccall unsafe "renderer_get_upload_reject_diag"
  rendererGetUploadRejectDiag :: Ptr Word64 -> Word32 -> IO Word32

foreign import ccall "renderer_get_texture_uuid_count"
  rendererGetTextureUUIDCount :: IO Word32

foreign import ccall "renderer_texture_clear_all"
  rendererTextureClearAll :: IO ()

-- ================================================================
-- Selected GPU vendor
-- ================================================================
-- (The nvJPEG2000 imports renderer_nvjpeg2k_available / renderer_last_decode_path
-- were removed 2026-10-30, the NVJ-DELETE follow-up: the engine has decoded J2C
-- with OpenJPEG on the CPU only since 6089bea16 and both exports return 0.)

-- | NVJ-DELETE r2 (2026-10-28): VkPhysicalDeviceProperties::vendorID of the
-- device the engine selected (0x10DE = NVIDIA); 0 before 'rendererInit' has
-- selected one. Keys the texture re-fit vendor gate ('setRefitVendorGate').
--
-- @unsafe@: one vkGetPhysicalDeviceProperties read, no blocking.
foreign import ccall unsafe "renderer_gpu_vendor_id"
  rendererGpuVendorId :: IO Word32

-- VRAM residency arc (P0): fast synchronous texture-byte sensor + in-frustum
-- completeness snapshot. Standalone C exports (no FrameStats_C layout change).
foreign import ccall unsafe "renderer_texture_live_bytes"
  rendererTextureLiveBytes :: IO Word64

foreign import ccall unsafe "renderer_texture_residency"
  c_rendererTextureResidency :: Ptr Word32 -> Ptr Word32 -> IO ()

-- [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19): the VRAM governor's drift-corrected device use and its
-- release (low-water) line, both as fractions of the budget.
foreign import ccall unsafe "renderer_texture_device_frac"
  c_rendererTextureDeviceFrac :: Ptr CFloat -> Ptr CFloat -> IO Int32

-- | @Just (usedFrac, releaseFrac)@; 'Nothing' = no budget yet, or the opt-out
-- OPENGIRL_TEX_SENSOR_TRUTH=0. Render thread only (PIN_RENDER: engine render-thread scalars).
rendererTextureDeviceFrac :: IO (Maybe (Float, Float))
rendererTextureDeviceFrac =
  alloca $ \pUsed -> alloca $ \pRelease -> do
    ok <- c_rendererTextureDeviceFrac pUsed pRelease
    if ok == 0
      then pure Nothing
      else do
        CFloat u <- peek pUsed
        CFloat r <- peek pRelease
        pure (Just (u, r))

-- | In-frustum texture completeness snapshot: (totalStamped, residentWithHandle).
-- grayN = total - resident. Engine-authoritative (a dropped texture leaves
-- m_textureMap), so it can't fake 100 % the way a Haskell CEUploaded count can.
rendererTextureResidency :: IO (Word32, Word32)
rendererTextureResidency =
  alloca $ \pTotal -> alloca $ \pResident -> do
    c_rendererTextureResidency pTotal pResident
    (,) <$> peek pTotal <*> peek pResident

-- | Books-vs-engine discriminator (2026-06-10): the engine's HONEST per-texture
-- GPU resolution (width*height px; 0 = no GPU texture). m_textureResolution is
-- written only at upload COMPLETION, so comparing it against the Haskell books
-- (tcDecodedDiscardRef / tcDimensions, written at decode+queue time) exposes
-- recorded-but-never-completed uploads. Arg: uuid[16] bytes.
foreign import ccall unsafe "renderer_get_texture_resolution"
  rendererGetTextureResolution :: Ptr Word8 -> IO Word32

-- | FOLIAGE-REPEAT (2026-07-05): max |TE repeat| the engine recorded for this
-- texture across emitted faces (0 = unknown/untiled). The decode discard
-- targeting divides distSq by clamp(repeat,1,32)^2 so an N-times-tiled texture
-- decodes ~N-times sharper (LL virtual-texture-size parity; the striped-cone
-- 256x leaf-strip class starved at ~1 texel/repeat without it). Arg: uuid[16].
foreign import ccall unsafe "renderer_texture_max_repeat"
  rendererTextureMaxRepeat :: Ptr Word8 -> IO Float

foreign import ccall unsafe "renderer_snapshot_max_repeats"
  c_rendererSnapshotMaxRepeats :: Ptr Word8 -> Word32 -> IO Word32

-- | FOLIAGE-REPEAT bulk snapshot: (rawUUID16, maxRepeat) for every texture the
-- emit path recorded a TE repeat for. ONE engine shared_lock per call â€” for the
-- render-thread refit/sharpen pass (mirrors 'rendererSnapshotResolution').
rendererSnapshotMaxRepeats :: IO [(BS.ByteString, Float)]
rendererSnapshotMaxRepeats = go 4096
  where
    go cap =
      allocaBytes (cap * 20) $ \buf -> do
        total <- fromIntegral <$> c_rendererSnapshotMaxRepeats buf (fromIntegral cap)
        if total > cap
          then go (total + 1024)
          else mapM (peekRec buf) [0 .. total - 1]
    peekRec buf i = do
      let rec = buf `plusPtr` (i * 20)
      u <- BS.packCStringLen (castPtr rec, 16)
      r <- peekByteOff rec 16 :: IO Float
      pure (u, r)

-- | C0 (cache-lineage migration): engine-authoritative texture resolved-state.
-- Returns 1 (UPLOADED) iff the uuid has a resident GPU handle in m_textureMap,
-- else 0 (ABSENT). The engine map is the MORE-CORRECT source than the Haskell
-- tcEntries CEUploaded shadow (written at queue time; lags the actual upload).
-- Arg: uuid[16] bytes. Used by the don't-show-untextured gate + the resolved-set
-- snapshot to read engine GPU residency directly.
foreign import ccall unsafe "renderer_get_texture_state"
  rendererGetTextureState :: Ptr Word8 -> IO Word8

-- | C0: bulk snapshot of the resolved-UUID set. Writes up to maxOut raw 16-byte
-- UUIDs of the resident set into outBuf; returns the TOTAL resident count (>=
-- written when truncated). Wrapped by 'rendererSnapshotResolvedTextures' below.
foreign import ccall unsafe "renderer_snapshot_resolved_textures"
  c_rendererSnapshotResolvedTextures :: Ptr Word8 -> Word32 -> IO Word32

-- | Engine-authoritative resolved-texture set: the raw 16-byte UUIDs currently
-- resident in the engine m_textureMap (== UPLOADED). Repoints the Haskell
-- resolved-state reader off the lagging tcEntries CEUploaded shadow (C0). Returns
-- the UUIDs as raw 16-byte ByteStrings (the caller wraps them in 'LLUUID' â€” this
-- low-level FFI module deliberately avoids an LLCommon dependency). Allocates a
-- scratch buffer sized to a generous cap; if the engine reports more resident
-- than the cap (rare â€” the live set is bounded), the buffer is grown + re-queried
-- so the resolved set is never silently truncated.
rendererSnapshotResolvedTextures :: IO [BS.ByteString]
rendererSnapshotResolvedTextures = go 16384
  where
    go cap =
      allocaBytes (cap * 16) $ \buf -> do
        total <- fromIntegral <$> c_rendererSnapshotResolvedTextures buf (fromIntegral cap)
        if total > cap
          then go (total + 1024)  -- engine has more resident than we sized for: grow + retry
          else mapM (peekUUID buf) [0 .. total - 1]
    peekUUID buf i =
      BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

-- | STEP-7 FULL-DELETE eviction-touch readback: the DEDUPED mesh UUIDs the last
-- production skinned self-build actually BUILT (raw 16-byte each; caller wraps in
-- LLUUID + touches the mesh-cache LRU). The engine draws the FULL frustum rigged
-- set â€” a superset of drawLoopList â€” and the difference set was never touched, so
-- it aged past the Tier2 demote threshold and cycled evictâ†’refetchâ†’redraw while ON
-- SCREEN (the disappearing-parts / decode-churn / worsening class, 2026-07-01).
foreign import ccall unsafe "engine_skinned_built_meshids"
  c_engineSkinnedBuiltMeshIds :: Ptr Word8 -> Word32 -> IO Word32

engineSkinnedBuiltMeshIds :: IO [BS.ByteString]
engineSkinnedBuiltMeshIds = go 16384
  where
    go cap =
      allocaBytes (cap * 16) $ \buf -> do
        written <- fromIntegral <$> c_engineSkinnedBuiltMeshIds buf (fromIntegral cap)
        if written >= cap
          then go (cap * 2)  -- capped write: grow + retry (readback never truncates silently)
          else mapM (peekUUID buf) [0 .. written - 1]
    peekUUID buf i =
      BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

-- | fbTouch DELTA (2026-07-10): a cheap order-independent content SIGNATURE of the
-- built-mesh set the last production self-build produced â€” a single uint64, no
-- marshalling. The render thread polls this each build frame and only re-runs the
-- O(N) 'engineSkinnedBuiltMeshIds' readback + mesh-touch pass when the signature
-- changed (membership / LOD / eviction / re-mint) or the backstop cadence elapsed;
-- an unchanged signature means the built UUID set is identical, so re-touching it
-- would only re-stamp already-fresh ages. See engine_skinned_built_meshids_sig.
foreign import ccall unsafe "engine_skinned_built_meshids_sig"
  c_engineSkinnedBuiltMeshIdsSig :: IO Word64

engineSkinnedBuiltMeshIdsSig :: IO Word64
engineSkinnedBuiltMeshIdsSig = c_engineSkinnedBuiltMeshIdsSig

-- | Wait until the engine thread has finished the frame before, its skinned build included, so that
-- what that build left behind ('engineSkinownSkipStats') may be read ahead of the frame's first joining call. No new export: with a null
-- mesh id @engine_rigged_mesh_set_invbind@ runs its Renderer_CallerMutationBarrier and returns before it touches
-- anything. A no-op when nothing is in flight. PIN_RENDER.
engineJoinSkinnedBuild :: IO ()
engineJoinSkinnedBuild = c_engine_rigged_mesh_set_invbind nullPtr 0 0

-- | C1 (cache-lineage migration): engine-owned texture worker-claim / in-flight
-- set. The 8 fetch workers claim a UUID before fetch (try_claim returns 1 iff it
-- was NOT already claimed = the de-dup) and release it at every terminal
-- (release_claim). clear_claims empties the set on TP. snapshot_inflight returns
-- the union of the claim set + pending uploads/downgrades so the render thread can
-- build its publish-set without reading the Haskell tcEntries CEDownloading shadow.
foreign import ccall unsafe "renderer_texture_try_claim"
  c_rendererTextureTryClaim :: Ptr Word8 -> IO Word8

foreign import ccall unsafe "renderer_texture_release_claim"
  c_rendererTextureReleaseClaim :: Ptr Word8 -> IO ()

foreign import ccall unsafe "renderer_texture_clear_claims"
  rendererTextureClearClaims :: IO ()

foreign import ccall unsafe "renderer_snapshot_inflight_textures"
  c_rendererSnapshotInFlightTextures :: Ptr Word8 -> Word32 -> IO Word32

-- | Claim a texture UUID for fetch (worker-thread de-dup). Returns True iff the
-- uuid was NOT already claimed â€” the caller fetches only on True. Arg: raw 16-byte
-- UUID. Engine-owned (m_claimMutex); does NOT touch m_textureMap (no render race).
rendererTextureTryClaim :: BS.ByteString -> IO Bool
rendererTextureTryClaim u16 =
  BS.useAsCString u16 $ \p -> (/= 0) <$> c_rendererTextureTryClaim (castPtr p)

-- | This texture holds plain numbers (a wave picture, a bump map), not colours. Said BEFORE its download is asked
-- for, because the engine keeps a picture the way it was wanted when it arrived. FREE: any thread, the engine's own lock.
foreign import ccall "renderer_demand_numeric_texture"
  c_rendererDemandNumericTexture :: Ptr Word8 -> IO ()

rendererDemandNumericTexture :: BS.ByteString -> IO ()
rendererDemandNumericTexture u16 = BS.useAsCString u16 (c_rendererDemandNumericTexture . castPtr)

-- | Release a previously-claimed texture UUID (worker terminal â€” MUST be called
-- exactly once per successful 'rendererTextureTryClaim', guaranteed by a `finally`).
rendererTextureReleaseClaim :: BS.ByteString -> IO ()
rendererTextureReleaseClaim u16 =
  BS.useAsCString u16 $ \p -> c_rendererTextureReleaseClaim (castPtr p)

-- | Engine-owned IN-FLIGHT texture set: the raw 16-byte UUIDs in the whole
-- pre-completion pipeline (claim set UNION pending uploads UNION pending
-- downgrades). The render thread subtracts this (+ the engine-resolved set) to
-- build its publish-set, so it no longer reads tcEntries for the in-flight class.
-- Same grow-and-retry idiom as 'rendererSnapshotResolvedTextures' (the C engine
-- returns the count WRITTEN, capped at maxOut; we size generously + grow if capped).
rendererSnapshotInFlightTextures :: IO [BS.ByteString]
rendererSnapshotInFlightTextures = go 16384
  where
    go cap =
      allocaBytes (cap * 16) $ \buf -> do
        written <- fromIntegral <$> c_rendererSnapshotInFlightTextures buf (fromIntegral cap)
        if written >= cap
          then go (cap * 2)  -- may have been truncated at the cap: grow + retry
          else mapM (peekUUID buf) [0 .. written - 1]
    peekUUID buf i =
      BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

-- | C1 review-fix (MAJOR 1): BULK texture-resolution snapshot â€” ONE engine
-- shared_lock for the whole resident set, replacing the per-uuid
-- 'rendererGetTextureResolution' find()+lock the render-thread refit/gauge passes
-- folded over thousands of UUIDs. Returns @(rawUUID16, width*height)@ pairs; the
-- caller folds them into a Map once per pass (zero per-uuid FFI/lock in the hot
-- loop). Record layout: 16-byte UUID + a little-endian u32 resolution (20B/record).
-- Same grow-and-retry idiom as the resolved snapshot (engine returns the TOTAL;
-- we size generously + grow if capped so the set is never silently truncated).
foreign import ccall unsafe "renderer_snapshot_resolution"
  c_rendererSnapshotResolution :: Ptr Word8 -> Word32 -> IO Word32

rendererSnapshotResolution :: IO [(BS.ByteString, Int)]
rendererSnapshotResolution = go 16384
  where
    go cap =
      allocaBytes (cap * 20) $ \buf -> do
        total <- fromIntegral <$> c_rendererSnapshotResolution buf (fromIntegral cap)
        if total > cap
          then go (total + 1024)
          else mapM (peekRec buf) [0 .. total - 1]
    peekRec buf i = do
      let rec = buf `plusPtr` (i * 20)
      u <- BS.packCStringLen (castPtr rec, 16)
      r <- peekByteOff rec 16 :: IO Word32
      pure (u, fromIntegral r)

-- | C1 review-fix (MAJOR 2): BULK permanent-drop snapshot â€” the raw 16-byte UUIDs
-- the engine upload pipeline gave up on after MAX_UPLOAD_ATTEMPTS. The render
-- publish-filter subtracts this (alongside resolved + in-flight) so a dropped uuid
-- is NOT re-fetched/re-decoded forever (the churn the C1 review caught escaping
-- through the engine's permanent-drop erase). Same grow-and-retry idiom.
foreign import ccall unsafe "renderer_snapshot_permanently_dropped"
  c_rendererSnapshotPermanentlyDropped :: Ptr Word8 -> Word32 -> IO Word32

rendererSnapshotPermanentlyDropped :: IO [BS.ByteString]
rendererSnapshotPermanentlyDropped = go 4096
  where
    go cap =
      allocaBytes (cap * 16) $ \buf -> do
        total <- fromIntegral <$> c_rendererSnapshotPermanentlyDropped buf (fromIntegral cap)
        if total > cap
          then go (total + 1024)
          else mapM (peekUUID buf) [0 .. total - 1]
    peekUUID buf i =
      BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

-- | C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) texture
-- set. C4 retires the Haskell tcEntries CEFailed map: the worker records a terminal
-- download/decode failure here (mark_failed), and the render thread reads the bulk
-- snapshot as the failed-EXEMPTION (don't-show-untextured for a terminally-failed
-- texture). DISTINCT from the permanent-drop set (the upload give-up). The set is
-- cleared on TP (clear_failed, + the engine Renderer_TextureClearAll also clears).
foreign import ccall unsafe "renderer_texture_mark_failed"
  c_rendererTextureMarkFailed :: Ptr Word8 -> IO ()

foreign import ccall unsafe "renderer_snapshot_failed_textures"
  c_rendererSnapshotFailedTextures :: Ptr Word8 -> Word32 -> IO Word32

foreign import ccall unsafe "renderer_texture_clear_failed"
  rendererTextureClearFailed :: IO ()

-- | Record a download/decode TERMINAL failure for a texture (worker-thread, at
-- markFailed). Arg: raw 16-byte UUID. The render thread reads the membership via
-- 'rendererSnapshotFailedTextures' (the failed-exemption). Engine-owned (own mutex).
rendererTextureMarkFailed :: BS.ByteString -> IO ()
rendererTextureMarkFailed u16 =
  BS.useAsCString u16 $ \p -> c_rendererTextureMarkFailed (castPtr p)

-- | Engine-owned TERMINAL-FAILED texture set: the raw 16-byte UUIDs the render
-- thread treats as the don't-show-untextured failed-exemption. Same grow-and-retry
-- idiom as 'rendererSnapshotPermanentlyDropped'.
rendererSnapshotFailedTextures :: IO [BS.ByteString]
rendererSnapshotFailedTextures = go 4096
  where
    go cap =
      allocaBytes (cap * 16) $ \buf -> do
        total <- fromIntegral <$> c_rendererSnapshotFailedTextures buf (fromIntegral cap)
        if total > cap
          then go (total + 1024)
          else mapM (peekUUID buf) [0 .. total - 1]
    peekUUID buf i =
      BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

-- | Hand RAW classic-J2C codestream bytes to the engine for GPU decode + upload.
-- The engine decodes to RGBA8 on the GPU (freeing the CPU decode cores) and
-- feeds the same queueUploadâ†’BC7 pipeline as 'rendererQueueTextureUpload',
-- writing the decoded width/height through the out-pointers. Returns 1 on
-- success, 0 on any decode failure (caller must fall back to CPU decode).
-- Args: uuid[16], j2cBytes, j2cLen, discardLevel, distSq, inFrustum, outW, outH.
-- `safe` (not `unsafe`): the call blocks on GPU sync for ms â€” a safe call lets
-- other Haskell threads run meanwhile (an unsafe call would pin the capability).
foreign import ccall safe "renderer_queue_texture_upload_j2c"
  rendererQueueTextureUploadJ2C
    :: Ptr Word8 -> Ptr Word8 -> Word32 -> Int32 -> CFloat -> Word8
    -> Ptr Word32 -> Ptr Word32 -> Word8 -> IO Word8

-- | INC-2c: hand a codestream to the engine's ASYNC J2C decode pool.
--
-- Args: uuid[16], j2cBytes, j2cLen, discardLevel, distSq, inFrustum,
-- allow_downgrade. Same leading arguments as
-- 'rendererQueueTextureUploadJ2C' minus the out-pointers, which have no meaning
-- here: nothing has been decoded when this returns, so the dimensions arrive
-- later on the completion record instead.
--
-- RETURNS 1 = accepted, 0 = REJECTED. âš  A REJECTION IS NOT A DECODE FAILURE â€”
-- it is byte-budget/queue-full BACKPRESSURE, so it maps to the SYNCHRONOUS
-- path's rc==2 arm (retry, do NOT markFailed), never to rc==0. Treating a
-- rejection as a failure is the documented white-bodies bookkeeping bug. The
-- outcome set here is genuinely two-valued; the FOUR-way terminal outcome
-- arrives separately via 'rendererJ2cDrainCompletions'.
--
-- âš  THIS CALL RETURNS BEFORE THE DECODE HAPPENS, which makes it a LIFETIME
-- change and not a faster version of the sync call. Everything the synchronous
-- return was holding â€” the engine texture claim, the reaper's clock stamp and
-- the active-download count â€” must be extended across the pool window by the
-- caller and released by the drain. See the INC-2c block in
-- Viewer.TextureCache.
--
-- @safe@, not @unsafe@: it copies the codestream under the pool mutex, which a
-- decode worker may briefly hold. A safe call cannot pin the capability if it
-- has to wait.
-- TAM INC-2b: the trailing 'Int32' is @screenFloorLevel@ -- this texture's
-- screen-space discard floor ('screenFloorDiscard'), or NEGATIVE for "no honest
-- floor, do not clamp". The engine admits at
-- @max(discardLevel, clamp(screenFloorLevel - HEADROOM, 0, 4))@ at Job
-- construction, i.e. before its (uuid, discardLevel)-keyed BC7 cache lookup.
-- This is the single field the increment is allowed to add; see
-- engine/tam_admit.h for why the policy lives on the engine side of it.
foreign import ccall safe "renderer_j2c_submit"
  rendererJ2cSubmit
    :: Ptr Word8 -> Ptr Word8 -> Word32 -> Int32 -> CFloat -> Word8
    -> Word8 -> Int32 -> IO Word8

-- | INC-2c: the async pool's own byte accounting.
--
-- Args (any may be NULL): outThreads, outQueued, outBytesInFlight, outDecodedOk,
-- outDecodeFailed, outRejected.
--
-- WHY THIS IS BOUND AT ALL. A 92-minute TP-churn soak grew private commit ~9.8 GB
-- while every live-set measure stayed bounded â€” the Haskell heap (offHeapMB=0, and
-- the forced-GC pause RECOVERED from 165 ms to 25 ms), the engine ImagePool
-- (3622 blocks allocated, 3593 freed, final live set 1 block), and every counted
-- retainer container (largest mover +2811 entries, ~1000x too small to matter).
-- The pool COPIES each codestream into engine memory, and until now nothing
-- measured that: it was the one suspect this arc introduced and could not exclude.
-- An unmeasured allocation belonging to the increment under test is not something
-- to leave to the next person.
foreign import ccall safe "renderer_j2c_stats"
  rendererJ2cStats
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word64
    -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

-- | INC-2b: drain terminal outcomes from the engine's ASYNC J2C decode pool.
--
-- Args: a buffer with room for @maxCount@ 36-byte 'RendererJ2cCompletion'
-- records, and @maxCount@. Returns how many were written; drained entries are
-- removed. Call once per frame from the render thread.
--
-- The buffer is @Ptr Word8@ and the fields are peeked at literal offsets rather
-- than through a Storable instance, deliberately: the layout is pinned on the C
-- side with explicit padding and @static_assert@s on every offset, and matching
-- that with visible arithmetic keeps the two descriptions of the record next to
-- each other instead of hiding one inside a derived instance.
-- See the RendererJ2cCompletion block in renderer_c_api.h.
--
-- @safe@, not @unsafe@: it takes the pool mutex, which a decode worker may hold
-- for a short critical section. Once per frame, so the extra cost is noise, and
-- a safe call cannot pin the capability if it does have to wait.
foreign import ccall safe "renderer_j2c_drain_completions"
  rendererJ2cDrainCompletions :: Ptr Word8 -> Word32 -> IO Word32

-- ================================================================
-- ImGui
-- ================================================================

foreign import ccall "renderer_toggle_imgui"
  rendererToggleImGui :: IO ()

foreign import ccall "renderer_is_imgui_enabled"
  rendererIsImGuiEnabled :: IO Word8

-- GUI-6 (2026-09-20, dC): the engine's own "Engine" stats window (overlay_system.cpp),
-- driven by the Panels panel's Develop-section checkbox.  Additional to the F1 overlay
-- toggle; default ON.
foreign import ccall "renderer_get_engine_panel_visible" rendererGetEnginePanelVisible :: IO Word8
foreign import ccall "renderer_set_engine_panel_visible" rendererSetEnginePanelVisible :: Word8 -> IO ()

-- [START-WORDS] May the engine open a message box when the graphics cannot start (engine/start_fail.h)? Default no.
-- Before rendererInit; see Viewer.LaunchDisposition.launchShowsStartErrors.
foreign import ccall "renderer_allow_start_error_box" rendererAllowStartErrorBox :: Word8 -> IO ()

-- Forward a Win32 message to ImGui. Returns 1 if consumed.
foreign import ccall "renderer_forward_wndproc"
  rendererForwardWndProc :: Ptr () -> Word32 -> WordPtr -> IntPtr -> IO Word8

-- Returns 1 if ImGui consumed the event, 0 otherwise
foreign import ccall "renderer_imgui_mouse_move"
  rendererImGuiMouseMove :: CFloat -> CFloat -> IO Word8

foreign import ccall "renderer_imgui_mouse_button"
  rendererImGuiMouseButton :: Word32 -> Word8 -> CFloat -> CFloat -> IO Word8

foreign import ccall "renderer_imgui_mouse_wheel"
  rendererImGuiMouseWheel :: CFloat -> IO Word8

foreign import ccall "renderer_imgui_key"
  rendererImGuiKey :: Word32 -> Word8 -> IO Word8

foreign import ccall "renderer_imgui_char"
  rendererImGuiChar :: Word32 -> IO Word8

foreign import ccall "renderer_imgui_wants_keyboard"
  rendererImGuiWantsKeyboard :: IO Word8

foreign import ccall "renderer_imgui_wants_text_input"
  rendererImGuiWantsTextInput :: IO Word8

foreign import ccall "renderer_imgui_wants_mouse"
  rendererImGuiWantsMouse :: IO Word8

-- ================================================================
-- ImGui panels
-- ================================================================

foreign import ccall "renderer_set_agent_info"
  rendererSetAgentInfo :: Ptr CChar -> Ptr CChar -> Ptr CChar -> Ptr CChar -> IO ()

foreign import ccall "renderer_set_region_info"
  rendererSetRegionInfo :: Ptr CChar -> CFloat -> Int32 -> IO ()

foreign import ccall "renderer_set_scene_stats"
  rendererSetSceneStats :: Int32 -> Int32 -> Int32 -> IO ()

foreign import ccall "renderer_record_frame"
  rendererRecordFrame :: CFloat -> CFloat -> CFloat -> Word32 -> Word32 -> Word32 -> IO ()

-- ================================================================
-- Status bar
-- ================================================================

foreign import ccall "renderer_statusbar_set_position"
  rendererStatusbarSetPosition :: CFloat -> CFloat -> CFloat -> IO ()

foreign import ccall "renderer_statusbar_set_region"
  rendererStatusbarSetRegion :: Ptr CChar -> IO ()

foreign import ccall "renderer_statusbar_set_fps"
  rendererStatusbarSetFps :: CFloat -> IO ()

foreign import ccall "renderer_statusbar_set_region_flags"
  rendererStatusbarSetRegionFlags :: Word32 -> Word8 -> IO ()

-- ================================================================
-- Minimap
-- ================================================================

foreign import ccall "renderer_minimap_set_avatar_pos"
  rendererMinimapSetAvatarPos :: CFloat -> CFloat -> IO ()

foreign import ccall "renderer_minimap_set_region_name"
  rendererMinimapSetRegionName :: Ptr CChar -> IO ()

-- ================================================================
-- Console
-- ================================================================

foreign import ccall "renderer_console_log"
  rendererConsoleLog :: Ptr CChar -> IO ()

foreign import ccall "renderer_console_log_info"
  rendererConsoleLogInfo :: Ptr CChar -> IO ()

foreign import ccall "renderer_console_log_warning"
  rendererConsoleLogWarning :: Ptr CChar -> IO ()

foreign import ccall "renderer_console_log_error"
  rendererConsoleLogError :: Ptr CChar -> IO ()

-- ================================================================
-- Chat
-- ================================================================

foreign import ccall "renderer_chat_add_message"
  rendererChatAddMessage :: Ptr CChar -> Ptr CChar -> Int32 -> IO ()

-- Chat send callback: text, chatType, channel
type ChatSendCallbackC = Ptr CChar -> Int32 -> Int32 -> IO ()

foreign import ccall "wrapper"
  mkChatSendCallback :: ChatSendCallbackC -> IO (FunPtr ChatSendCallbackC)

foreign import ccall "renderer_chat_set_send_callback"
  rendererChatSetSendCallback :: FunPtr ChatSendCallbackC -> IO ()

-- ================================================================
-- Friends
-- ================================================================

foreign import ccall "renderer_friends_add_buddy"
  rendererFriendsAddBuddy :: Ptr CChar -> Ptr CChar -> Word8 -> Int32 -> Int32 -> IO ()

foreign import ccall "renderer_friends_set_online"
  rendererFriendsSetOnline :: Ptr CChar -> Word8 -> IO ()

foreign import ccall "renderer_friends_set_name"
  rendererFriendsSetName :: Ptr CChar -> Ptr CChar -> IO ()

-- ================================================================
-- World Map
-- ================================================================

foreign import ccall "renderer_worldmap_set_region"
  rendererWorldmapSetRegion :: Ptr CChar -> CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> IO ()

-- Map tile fetch callback: gridX, gridY, zoomLevel
type MapTileFetchCallbackC = Int32 -> Int32 -> Int32 -> IO ()

foreign import ccall "wrapper"
  mkMapTileFetchCallback :: MapTileFetchCallbackC -> IO (FunPtr MapTileFetchCallbackC)

foreign import ccall "renderer_worldmap_set_tile_fetch_callback"
  rendererWorldmapSetTileFetchCallback :: FunPtr MapTileFetchCallbackC -> IO ()

foreign import ccall "renderer_worldmap_set_tile_ready"
  rendererWorldmapSetTileReady :: Int32 -> Int32 -> Int32 -> Word64 -> Word64 -> IO ()

foreign import ccall "renderer_worldmap_set_tile_from_handle"
  rendererWorldmapSetTileFromHandle :: Int32 -> Int32 -> Int32 -> TextureHandle -> IO ()

foreign import ccall "renderer_worldmap_set_tile_failed"
  rendererWorldmapSetTileFailed :: Int32 -> Int32 -> Int32 -> IO ()

-- ================================================================
-- Nearby
-- ================================================================

foreign import ccall "renderer_nearby_update"
  rendererNearbyUpdate :: Ptr Word8 -> Ptr (Ptr CChar) -> Int32 -> Int32 -> IO ()

foreign import ccall "renderer_nearby_set_name"
  rendererNearbySetName :: Ptr CChar -> Ptr CChar -> IO ()

-- ================================================================
-- Screenshot
-- ================================================================

foreign import ccall "renderer_capture_screenshot"
  rendererCaptureScreenshot :: Ptr CChar -> IO ()

foreign import ccall "renderer_capture_gbuffer"
  rendererCaptureGBuffer :: Ptr CChar -> IO ()

foreign import ccall "renderer_read_world_position"
  rendererReadWorldPosition :: Int32 -> Int32 -> Ptr CFloat -> IO ()

foreign import ccall "renderer_read_depth_at"
  rendererReadDepthAt :: Int32 -> Int32 -> IO CFloat

-- | NAME-TAG OCCLUSION (2026-09-13). Reversed-Z depth (0 = far, 1 = near) of the Hi-Z
-- CPU readback pyramid's 2x2 tile centred on the given NDC position; the value is the
-- tile MIN, i.e. the FARTHEST sample in it, which is the conservative answer.
--
-- ⚠ This is NOT 'rendererReadDepthAt'. That one submits a single-time command buffer
-- and WAITS on the queue, so it is a one-shot (click picking) call only. This one reads
-- host memory the frame already produced — no submit, no fence, no map — so it is
-- affordable once per visible avatar per frame. Imported @unsafe@ for that reason: it
-- neither blocks nor calls back into the RTS.
--
-- -1.0 means "no data / off-screen"; the caller MUST treat that as NOT occluded.
-- The pyramid is up to 2 frames stale, which a label tolerates.
foreign import ccall unsafe "renderer_hiz_depth_at_ndc"
  rendererHiZDepthAtNDC :: CFloat -> CFloat -> IO CFloat

-- | Horizontal projection lens-shift (proj column-major idx 8) for docked-panel-
-- aware view centering. Apply to BOTH the render projection and the click-pick
-- math so they stay consistent. 0 = no docks. (yeuph 2026-06-20)
foreign import ccall "renderer_get_lens_shift_x"
  c_renderer_get_lens_shift_x :: IO CFloat

getLensShiftX :: IO Float
getLensShiftX = realToFrac <$> c_renderer_get_lens_shift_x

-- | G2 (lane-GUI 2026-12-13): the vertical lens shift (proj column-major idx 9), the shift pair the
-- viewer pushes after computing it from the central dock node (Viewer.GUI.ViewRect), and that node's
-- rect (window px x, y, w, h; w <= 0 = unknown) from the last UI frame.
foreign import ccall "renderer_get_lens_shift_y"
  c_renderer_get_lens_shift_y :: IO CFloat

foreign import ccall "renderer_set_lens_shift"
  c_renderer_set_lens_shift :: CFloat -> CFloat -> IO ()

foreign import ccall "renderer_get_view_central"
  c_renderer_get_view_central :: Ptr CFloat -> IO ()

getLensShiftY :: IO Float
getLensShiftY = realToFrac <$> c_renderer_get_lens_shift_y

setLensShift :: Float -> Float -> IO ()
setLensShift sx sy = c_renderer_set_lens_shift (realToFrac sx) (realToFrac sy)

getViewCentralRect :: IO (Float, Float, Float, Float)
getViewCentralRect = allocaArray 4 $ \p -> do
  c_renderer_get_view_central p
  let at i = realToFrac <$> peekElemOff p i
  (,,,) <$> at 0 <*> at 1 <*> at 2 <*> at 3

-- | G2b (LEG 2 nit 2, 12-13): the Panels column's rect (x, y, w, h) from the last UI frame and whether it
-- was docked; Nothing = not drawn last frame. PIN_RENDER (render-thread engine state).
foreign import ccall "renderer_get_panels_rect"
  c_renderer_get_panels_rect :: Ptr CFloat -> IO CInt

getPanelsRect :: IO (Maybe ((Float, Float, Float, Float), Bool))
getPanelsRect = allocaArray 4 $ \p -> do
  st <- c_renderer_get_panels_rect p
  let at i = realToFrac <$> peekElemOff p i
  r <- (,,,) <$> at 0 <*> at 1 <*> at 2 <*> at 3
  pure (if st == 0 then Nothing else Just (r, st == 2))

-- v2 Phase 2A.3: set hover-mesh hash for composite outline pass.
-- @rendererSetHoverHash hash enable@: when enable /= 0, the composite shader's
-- gold-outline branch fires on all pixels whose meshHash matches @hash@.
-- enable == 0 disables the branch (zero per-pixel cost).
foreign import ccall "renderer_set_hover_hash"
  rendererSetHoverHash :: Word32 -> Word32 -> IO ()

-- 2026-09-13 (yeuph gate): whole-avatar outline. The hovered thing can be a SET
-- of mesh hashes — an avatar's own hash plus every attachment it wears — and the
-- composite pass then glows only the union's OUTER silhouette, with no edges where
-- an attachment meets the body. 'rendererSetHoverHash' clears the set on every
-- call, so single-mesh stays the default for the annotation tool and every other
-- existing caller; call this straight after it to widen the highlight.
foreign import ccall "renderer_set_hover_hash_set"
  c_renderer_set_hover_hash_set :: Ptr Word32 -> Word32 -> IO ()

-- | Widen the gold outline to cover a whole set of meshes as one silhouette.
-- Empty list = back to the single push-constant hash.
--
-- The list MUST be ASCENDING and UNIQUE: the outline pass binary-searches it, which
-- is what lets the set be large enough to hold everything a heavily attached avatar
-- owns without the per-pixel cost growing with it. Build it with
-- @Data.Set.toAscList . Data.Set.fromList@ so the ordering is a property of
-- construction and not a step anyone can forget. 1024 entries reach the shader.
{-# INLINE rendererSetHoverHashSet #-}
rendererSetHoverHashSet :: [Word32] -> IO ()
rendererSetHoverHashSet [] = c_renderer_set_hover_hash_set nullPtr 0
rendererSetHoverHashSet hs =
  let hs' = take 1024 hs
  in withArray hs' $ \p -> c_renderer_set_hover_hash_set p (fromIntegral (length hs'))

-- v2 Phase 2A.4: verification-harness API.
foreign import ccall "renderer_reset_hover_pixel_count"
  rendererResetHoverPixelCount :: IO ()

foreign import ccall "renderer_get_hover_pixel_count"
  rendererGetHoverPixelCount :: IO Word32

-- @rendererGetVisibleMeshHashes outHashes outAreas outCount maxCount@
-- Caller allocates outHashes :: Ptr Word32 (maxCount entries),
-- outAreas :: Ptr Float (maxCount entries), outCount :: Ptr Word32 (single).
foreign import ccall "renderer_get_visible_mesh_hashes"
  rendererGetVisibleMeshHashes :: Ptr Word32 -> Ptr CFloat -> Ptr Word32 -> Word32 -> IO ()

foreign import ccall "renderer_get_engine_frame_count"
  rendererGetEngineFrameCount :: IO Word64

-- BLINK-CATCHER: publish the Haskell render-loop frame counter (the `f=N` every witness
-- line prints) to the engine, so the blink ring's images and manifest are stamped with a
-- frame number a later agent can replay straight back to. One relaxed store; `unsafe`
-- because it neither blocks nor re-enters Haskell.
foreign import ccall unsafe "renderer_blink_frame"
  rendererBlinkFrame :: Word64 -> IO ()

foreign import ccall "renderer_sample_mesh_hash_at"
  rendererSampleMeshHashAt :: Int32 -> Int32 -> IO Word32

-- M2 (geometry-oracle): readback full G-buffer position image (XYZ float per
-- pixel, layout = width*height*3 floats) + mesh-hash image (uint32 per pixel).
-- Returns 0 on success, non-zero on error. M2-B engine stub returns 0 with
-- *outWidth = *outHeight = 0 (no data available); real readback in M2-C.
foreign import ccall "renderer_readback_gbuffer_position_hash"
  rendererReadbackGBufferPositionHash
    :: Ptr CFloat -> Ptr Word32 -> Ptr CInt -> Ptr CInt -> IO CInt

-- ================================================================
-- SSAO
-- ================================================================

foreign import ccall "renderer_set_hovertext_visible"
  rendererSetHovertextVisible :: Word8 -> IO ()

foreign import ccall "renderer_set_ssao_enabled"
  rendererSetSSAOEnabled :: Word8 -> IO ()

foreign import ccall "renderer_set_ssao_quality"
  rendererSetSSAOQuality :: Word32 -> IO ()

-- SHADOW-QUALITY SLIDER (2026-08-04): shadow map edge in TEXELS (not a tier index) --
-- 1024 | 2048 | 4096 | 8192. The engine clamps 8192 down if the device cannot back it,
-- and no-ops when the value already matches, so this is safe to call unconditionally.
-- Applies live: no restart, no shader recompile.
foreign import ccall "renderer_set_shadow_quality"
  rendererSetShadowQuality :: Word32 -> IO ()

-- WATER QUALITY: 1 = Standard, 2 = High. Applies live. Reading it back tells what is really drawn: on a card that
-- can't give High what it needs the engine stays on Standard.
foreign import ccall "renderer_set_water_quality"
  rendererSetWaterQuality :: Word32 -> IO ()
foreign import ccall "renderer_get_water_quality"
  rendererGetWaterQuality :: IO Word32

-- Current effective edge in texels. Read at startup so the slider reflects the real
-- value (which OPENGIRL_SHADOW_RES may have seeded) instead of overwriting it.
foreign import ccall "renderer_get_shadow_quality"
  rendererGetShadowQuality :: IO Word32

-- [SHADOWS-OFF] (2026-11-18): the "Off" entry of the shadow-quality combo. Nonzero = no shadow casters drawn
-- (the maps are cleared once to fully lit), zero = shadows on (the default). Live; an unchanged request no-ops.
foreign import ccall "renderer_set_shadows_off"
  rendererSetShadowsOff :: Int32 -> IO ()

-- ADVANCED GRAPHICS > SHADOWS (2026-09-14, owner ruling): live shadow CASTER distance
-- in METRES -- avatar half first, object half second. Beyond the distance the caster
-- is dropped from the shadow batch list for that frame. Both ship at 24 m and are
-- seeded together from OPENGIRL_SHADOW_DIST_M, so (24, 24) reproduces the pre-panel
-- engine exactly. Cheap and idempotent; called from the render thread (the C side
-- takes the caller mutation barrier).
foreign import ccall "renderer_set_shadow_caster_distance"
  rendererSetShadowCasterDistance :: CFloat -> CFloat -> IO ()

-- | Mesh detail (Advanced Graphics > Mesh detail; lane M M8, 2026-10-02). Mode -2 AUTO
-- (by graphics memory: a device-local heap <= 4.5 GB starts LOSSY, larger FAITHFUL),
-- -1 OFF, 0 FAITHFUL, 1 LOSSY, 2 AGGRESSIVE. Returns the tier now in force (-1..2).
-- Render thread, cheap and idempotent.
foreign import ccall "renderer_set_mesh_detail"
  rendererSetMeshDetail :: CInt -> IO CInt

-- ================================================================
-- Particles
-- ================================================================

foreign import ccall "renderer_create_particle_source"
  rendererCreateParticleSource :: Ptr ParticleSourceParams -> IO Word32

foreign import ccall "renderer_update_particle_source"
  rendererUpdateParticleSource :: Word32 -> Ptr ParticleSourceParams -> IO ()

foreign import ccall "renderer_destroy_particle_source"
  rendererDestroyParticleSource :: Word32 -> IO ()

foreign import ccall "renderer_get_active_particle_count"
  rendererGetActiveParticleCount :: IO Word32

foreign import ccall "renderer_get_particle_source_count"
  rendererGetParticleSourceCount :: IO Word32

-- | Bind a resolved texture handle as the shared cloud-sprite sampler for the
-- particle system (set 2). Returns 1 once the texture is GPU-resident and bound,
-- 0 while still pending â€” caller retries until 1. (OPENGIRL_PARTICLE_TEST wiring.)
foreign import ccall "renderer_set_cloud_particle_texture"
  rendererSetCloudParticleTexture :: Word64 -> IO Word8

-- Reconcile the held/loading-avatar set into stable per-UUID cloud particle sources.
-- uuids = count*16 raw UUID bytes; positions = count*3 floats (avatar world XYZ). The
-- engine diffs against the live set (create new / reposition existing / destroy gone),
-- so per-avatar churn never leaks allocator slots. count=0 destroys all clouds.
foreign import ccall "renderer_sync_cloud_particle_sources"
  rendererSyncCloudParticleSources :: Ptr Word8 -> Ptr CFloat -> Word32 -> IO ()

-- | Frustum-aware texture eviction: stamp the currently-VISIBLE texture set as
-- used-this-frame so the engine's age-LRU never evicts an on-screen texture
-- under VRAM pressure (off-screen textures aren't in the set â†’ they age out +
-- evict first). Called every frame from the resolved visible set. @uuids@ =
-- @count*16@ contiguous bytes. Additive-only â€” cannot cause over-eviction.
foreign import ccall "renderer_stamp_visible_textures"
  rendererStampVisibleTextures :: Ptr Word8 -> Word32 -> CInt -> IO ()

-- | [BLURFIX] (lane B 2026-10-01). Render thread only. Drain up to @cap@ changes of a resident texture's REAL discard
-- level (the governor's own mip drops, then the next upload landing), in render order and validated against the current
-- handle: @cap*16@ uuid bytes + @cap@ levels; returns the count written (call until 0). Feeds 'tcDecodedDiscardRef'
-- so the refit pass stops reading a floored 64 px copy as "native 64, already sharp".
foreign import ccall unsafe "renderer_drain_texture_discard_events"
  rendererDrainTextureDiscardEvents :: Ptr Word8 -> Ptr Word8 -> Word32 -> IO Word32

-- | [BLURFIX] Refresh the engine's CURRENT camera distance^2 for the given resident textures (the published refit map,
-- min over faces); every other texture keeps its last distance. The in-frustum shed ranks by it.
foreign import ccall unsafe "renderer_update_texture_distances"
  rendererUpdateTextureDistances :: Ptr Word8 -> Ptr CFloat -> Word32 -> IO ()

-- | [HUDPIN] Replace the engine's HUD texture pin group with @count@ raw 16-byte UUIDs. Call only
-- when the set changes; the engine applies it on the render thread at its next processQueue. Pinned
-- textures survive the TP clear and are never LRU-evicted; UUIDs that leave the set are unpinned.
foreign import ccall unsafe "renderer_set_hud_pinned_textures"
  rendererSetHudPinnedTextures :: Ptr Word8 -> Word32 -> IO ()

-- ================================================================
-- Portals
-- ================================================================

foreign import ccall "renderer_create_portal"
  rendererCreatePortal :: CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> IO Word32

foreign import ccall "renderer_update_portal"
  rendererUpdatePortal :: Word32 -> CFloat -> IO ()

foreign import ccall "renderer_destroy_portal"
  rendererDestroyPortal :: Word32 -> IO ()

foreign import ccall "renderer_get_portal_state"
  rendererGetPortalState :: Word32 -> IO Word32

-- ================================================================
-- Ray Tracing
-- ================================================================

foreign import ccall "renderer_rt_supported"
  rendererRTSupported :: IO Word8

foreign import ccall "renderer_set_rt_shadows_enabled"
  rendererSetRTShadowsEnabled :: Word8 -> IO ()

foreign import ccall "renderer_set_rt_reflections_enabled"
  rendererSetRTReflectionsEnabled :: Word8 -> IO ()

foreign import ccall "renderer_set_rt_shadow_quality"
  rendererSetRTShadowQuality :: Word32 -> IO ()

foreign import ccall "renderer_set_rt_reflection_quality"
  rendererSetRTReflectionQuality :: Word32 -> IO ()

-- ================================================================
-- Upscaling (FSR RCAS)
-- ================================================================

foreign import ccall "renderer_set_upscale_enabled"
  rendererSetUpscaleEnabled :: Word8 -> IO ()

foreign import ccall "renderer_set_upscale_sharpness"
  rendererSetUpscaleSharpness :: CFloat -> IO ()

-- | M80 live render-resolution selector: 0=Native, 1440, or 1080.
foreign import ccall "renderer_set_render_resolution"
  rendererSetRenderResolution :: Word32 -> IO ()

-- PIN_RENDER: safe because Win32 style/position changes reenter the Haskell WndProc.
foreign import ccall safe "renderer_set_windowed"
  rendererSetWindowed :: Word8 -> IO Word8

foreign import ccall "renderer_is_windowed"
  rendererIsWindowed :: IO Word8

-- ================================================================
-- Engine Scene Graph
-- ================================================================

foreign import ccall "renderer_scene_add"
  rendererSceneAdd :: Word32 -> Ptr DrawCommand -> IO Word8

foreign import ccall "renderer_scene_add_multi"
  rendererSceneAddMulti :: Word32 -> Ptr DrawCommand -> Word32 -> IO Word8

foreign import ccall "renderer_scene_update_transform"
  rendererSceneUpdateTransform :: Word32 -> Ptr Float -> IO ()

-- Stage 2 (mover-transform batch FFI): one call carrying `count` (lid, 16-float
-- matrix) updates. `lids` is `count` Word32s; `mats` is count*16 contiguous
-- floats, per-object layout identical to rendererSceneUpdateTransform. Engine
-- loops the single-object primitive, so committed state == N single calls.
foreign import ccall "renderer_scene_update_transforms_batch"
  rendererSceneUpdateTransformsBatch :: Ptr Word32 -> Ptr Float -> Word32 -> IO ()

foreign import ccall "renderer_scene_update_material"
  rendererSceneUpdateMaterial :: Word32 -> Word32 -> Word64 -> IO ()

foreign import ccall "renderer_scene_remove"
  rendererSceneRemove :: Word32 -> IO ()

foreign import ccall "renderer_scene_clear"
  rendererSceneClear :: IO ()

foreign import ccall "renderer_scene_add_skinned"
  rendererSceneAddSkinned :: Word32 -> Word32 -> Ptr () -> IO Word8

foreign import ccall "renderer_scene_update_skinned_transform"
  rendererSceneUpdateSkinnedTransform :: Word32 -> Ptr Float -> IO ()

foreign import ccall "renderer_scene_update_skinned_mesh_transform"
  rendererSceneUpdateSkinnedMeshTransform :: Word32 -> Word32 -> Ptr Float -> IO ()

-- drawLoop lever #2 (skinned-transform batch FFI, 2026-07-11): ONE crossing carrying
-- `count` SkinnedXformItem_C records (276-byte stride: u32 avatarLID; u32 meshCount;
-- u32 meshIds[3]; f32 rootMM[16] col-major; f32 meshMM[3][16] col-major). The engine
-- applies each via the same single-call primitives (committed state == N singles).
-- Final arg wantChecksum!=0 -> returns an FNV-1a-64 of every field read (transport
-- oracle); 0 otherwise. Buffer is a flat AoS of Word8; caller pokes by byte offset.
foreign import ccall "renderer_scene_update_skinned_transforms_batch"
  rendererSceneUpdateSkinnedTransformsBatch :: Ptr Word8 -> Word32 -> Word8 -> IO Word64

foreign import ccall "renderer_scene_update_joints"
  rendererSceneUpdateJoints :: Word32 -> Ptr Float -> Word32 -> IO ()

foreign import ccall "renderer_scene_remove_skinned"
  rendererSceneRemoveSkinned :: Word32 -> IO ()

-- | Stale-emit-shape purge: remove an avatar's skinned meshes with meshId in
-- [base, base+count) before re-emitting an object's skinned draws. Kills the
-- orphaned per-face records left behind when LOD changes flip an object's emit
-- shape PER-FACE <-> SINGLE (the 2026-06-12 "exploding avatar" oscillation).
foreign import ccall "renderer_scene_remove_skinned_mesh_range"
  rendererSceneRemoveSkinnedMeshRange :: Word32 -> Word32 -> Word32 -> IO ()

foreign import ccall "renderer_scene_set_enabled"
  rendererSceneSetEnabled :: Word8 -> IO ()

foreign import ccall "renderer_scene_is_enabled"
  rendererSceneIsEnabled :: IO Word8

foreign import ccall "renderer_scene_get_object_count"
  rendererSceneGetObjectCount :: IO Word32

foreign import ccall "renderer_scene_get_skinned_count"
  rendererSceneGetSkinnedCount :: IO Word32

-- | A3 retain verification: is the skinned committed list dirty (rebuilds next
-- commit)? Read after the per-frame skinned add â€” if True every frame during
-- steady animation, the retained cache evaporated.
foreign import ccall "renderer_scene_skinned_dirty"
  rendererSceneSkinnedDirtyRaw :: IO Word8

rendererSceneSkinnedDirty :: IO Bool
rendererSceneSkinnedDirty = (/= 0) <$> rendererSceneSkinnedDirtyRaw

-- | A3 retain verification: count of committed skinned draws (opaque + transparent).
foreign import ccall "renderer_scene_committed_skinned_count"
  rendererSceneCommittedSkinnedCount :: IO Word32

foreign import ccall "renderer_scene_snapshot_committed_skinned_avatar_ids"
  c_renderer_scene_snapshot_committed_skinned_avatar_ids
    :: Ptr Word32 -> Word32 -> IO Word32

-- | Snapshot distinct avatar IDs that have at least one minimum-ready retained
-- skinned command after rendererEndFrame. Absence is a hard no-draw result;
-- presence is not framebuffer proof. The 4096-avatar cap is explicit.
rendererSceneSnapshotCommittedSkinnedAvatarIds :: IO ([Word32], Word32)
rendererSceneSnapshotCommittedSkinnedAvatarIds = do
  trueCount <- c_renderer_scene_snapshot_committed_skinned_avatar_ids nullPtr 0
  let cap = min trueCount 4096
  if cap == 0
    then pure ([], trueCount)
    else allocaArray (fromIntegral cap) $ \buf -> do
      confirmed <- c_renderer_scene_snapshot_committed_skinned_avatar_ids buf cap
      avatarIds <- peekArray (fromIntegral (min cap confirmed)) buf
      pure (avatarIds, confirmed)

foreign import ccall "renderer_scene_snapshot_committed_skinned_body_avatar_ids"
  c_renderer_scene_snapshot_committed_skinned_body_avatar_ids
    :: Ptr Word32 -> Word32 -> IO Word32

-- | Body-only variant for cloud presentation; system eyes and highlight twins
-- are excluded. The engine waits for its frame handoff before reading. Absence is a hard no-draw result;
-- presence is not framebuffer proof. The 4096-avatar cap is explicit.
rendererSceneSnapshotCommittedSkinnedBodyAvatarIds :: IO ([Word32], Word32)
rendererSceneSnapshotCommittedSkinnedBodyAvatarIds = do
  trueCount <- c_renderer_scene_snapshot_committed_skinned_body_avatar_ids nullPtr 0
  let cap = min trueCount 4096
  if cap == 0
    then pure ([], trueCount)
    else allocaArray (fromIntegral cap) $ \buf -> do
      confirmed <- c_renderer_scene_snapshot_committed_skinned_body_avatar_ids buf cap
      avatarIds <- peekArray (fromIntegral (min cap confirmed)) buf
      pure (avatarIds, confirmed)

foreign import ccall "renderer_scene_add_skinned_with_palette"
  rendererSceneAddSkinnedWithPalette :: Word32 -> Word32 -> Ptr () -> Word32 -> IO Word8

-- | Dirty-set Stage 4 (eviction delta) freed-buffer oracle: count committed-draw vertex/
-- index handles that no longer name a live buffer pool slot (stale = latent device-lost).
foreign import ccall "engine_committed_handles_validate"
  c_engine_committed_handles_validate :: Ptr Word32 -> Ptr Word32 -> IO Word32

-- | Walk all four committed draw lists; returns (badCount, firstBadIdx, badLane) where
-- lane 0=opaque, 1=transparent, 2=skinnedOpaque, 3=skinnedTransparent. firstBadIdx/badLane
-- are 0xFFFFFFFF when badCount==0. Call AFTER the engine commit + destroy-drain (i.e. after
-- rendererEndFrame). Render-thread only.
{-# INLINE engineCommittedHandlesValidate #-}
engineCommittedHandlesValidate :: IO (Word32, Word32, Word32)
engineCommittedHandlesValidate =
  alloca $ \badIdxP -> alloca $ \badLaneP -> do
    bad     <- c_engine_committed_handles_validate badIdxP badLaneP
    badIdx  <- peek badIdxP
    badLane <- peek badLaneP
    pure (bad, badIdx, badLane)

-- ================================================================
-- Palette Manager
-- ================================================================

foreign import ccall "renderer_palette_register"
  rendererPaletteRegister :: Ptr Float -> Word32 -> IO Word32

foreign import ccall "renderer_palette_update"
  rendererPaletteUpdate :: Word32 -> Ptr Float -> Word32 -> IO ()

-- OPENGIRL_PAL_SPARSE_PUSH: ranged in-place palette update. `joints` is the FULL
-- palette base (same buffer as rendererPaletteUpdate); engine copies + GPU-marks
-- only [firstJoint, firstJoint+count).  pid  joints(full)  firstJoint  count(joints)
foreign import ccall "renderer_palette_update_range"
  rendererPaletteUpdateRange :: Word32 -> Ptr Float -> Word32 -> Word32 -> IO ()

-- S1a (OPENGIRL_PALGATHER_CPP, default-ON): register a ROW-MAJOR worldMats source
-- for a palette. The engine transposes it col-major straight into the SSBO staging
-- slot at fill time, replacing the Haskell writePaletteRestOnly bake + the heap
-- memcpy. Marks [firstJoint, firstJoint+count) dirty.  pid  worldMats(row-major full)  firstJoint  count
foreign import ccall "renderer_palette_update_gather"
  rendererPaletteUpdateGather :: Word32 -> Ptr Float -> Word32 -> Word32 -> IO ()

-- S1a UAF guard: erase a palette's gather source BEFORE its worldMats buffer is
-- freed on the render thread (avatar departure / appearance-invalidation).
foreign import ccall "renderer_palette_gather_clear"
  rendererPaletteGatherClear :: Word32 -> IO ()

-- S0 (palette-engine port): store the static avatar skeleton tables engine-side
-- (parent[numBones], restPos[numBones*3], cvBaseScales[numCv*3], cvBaseStart,
-- numBones, numCv). Called once at boot on the render thread. Byte-inert until the
-- S1e solve consumes the store. Fixed 256-bone / 32-CV engine-side capacity.
--                          parent          restPos      cvScales     cvBaseStart numBones  numCv
foreign import ccall unsafe "renderer_skeleton_register"
  rendererSkeletonRegister :: Ptr Int32 -> Ptr Float -> Ptr Float -> Word32 -> Word32 -> Word32 -> IO ()

-- S0 (palette-engine port): echo back the stored skeleton tables for the boot
-- round-trip oracle. metaOut = [cvBaseStart, numBones, numCv] (all zero if never
-- registered, in which case the array out-params are left untouched).
--                      parentOut       restPosOut   cvScalesOut  metaOut
foreign import ccall unsafe "renderer_skeleton_echo"
  rendererSkeletonEcho :: Ptr Int32 -> Ptr Float -> Ptr Float -> Ptr Word32 -> IO ()

-- S1c (palette-engine port): once-per-anim decoded-keyframe asset registry, keyed
-- by anim UUID (hi/lo). Register copies the contiguous blob engine-side (LRU-by-
-- ref, cap 8192 + 256MB budget). Byte-inert until the S1d/S1e eval consumes it.
-- Called on the render thread only (Haskell drains a queue populated off-thread).
--                       uuidHi    uuidLo    blob         byteLen   -> status (0 new/1 replaced/2 rejected)
foreign import ccall unsafe "renderer_anim_register"
  rendererAnimRegister :: Word64 -> Word64 -> Ptr Word8 -> Word32 -> IO Word32

-- outMeta = [present(0/1), byteLen, numJoints]
foreign import ccall unsafe "renderer_anim_query"
  rendererAnimQuery :: Word64 -> Word64 -> Ptr Word32 -> IO ()

-- Round-trip oracle: copy stored blob out (<= cap); returns bytesWritten (0 = absent)
foreign import ccall unsafe "renderer_anim_echo"
  rendererAnimEcho :: Word64 -> Word64 -> Ptr Word8 -> Word32 -> IO Word32

-- out = [registered, evicted, capHits, bytesLo, bytesHi]
foreign import ccall unsafe "renderer_anim_registry_stats"
  rendererAnimRegistryStats :: Ptr Word32 -> IO ()

-- Thread-throughput ledger (directive â‘¢, `_UNIFIED_PERF_ROADMAP_2026-07-07.md` Â§1).
-- Name the CALLING (bound) thread for the ledger's Toolhelp snapshot. The render
-- thread self-names "hs-render" at boot. Do NOT call for forkIO green threads â€”
-- GHC HECs are OS threads named by the RTS / caught unnamed by the snapshot anyway.
foreign import ccall unsafe "renderer_thread_register"
  rendererThreadRegister :: CString -> IO ()

-- Pull the last printed window summary. outMeta[6] =
--   [totalThreads, procUserMs, procKernelMs, wallMs, coreUtilPermille(0..1000), topThreadMcyc]
foreign import ccall unsafe "renderer_thread_ledger_sample"
  rendererThreadLedgerSample :: Ptr Word32 -> IO ()

-- S1b (palette-engine port): per-avatar appearance slot (distortions + joint-
-- position overrides), keyed by avatar UUID (hi/lo). Fed on the render thread
-- (Haskell drains an off-thread queue); NOTHING consumes the slot yet (transport
-- precondition). RESERVES worldMats/pose/playback for S1d/S1e.
--                       uuidHi    uuidLo    distortions  distFloatCount ovIdx        ovPos        ovCount
foreign import ccall unsafe "renderer_avatar_slot_feed"
  rendererAvatarSlotFeed :: Word64 -> Word64 -> Ptr Float -> Word32 -> Ptr Int32 -> Ptr Float -> Word32 -> IO ()

-- outMeta = [present(0/1), distFloatCount, ovCount, lastFedFrame]
foreign import ccall unsafe "renderer_avatar_slot_query"
  rendererAvatarSlotQuery :: Word64 -> Word64 -> Ptr Word32 -> IO ()

-- Round-trip oracle: copy distortions (<= distCap) + overrides (<= ovCap) out;
-- returns distortion floats written (0 = slot absent).
--                       uuidHi    uuidLo    distOut      distCap   ovIdxOut     ovPosOut     ovCap
foreign import ccall unsafe "renderer_avatar_slot_echo"
  rendererAvatarSlotEcho :: Word64 -> Word64 -> Ptr Float -> Word32 -> Ptr Int32 -> Ptr Float -> Word32 -> IO Word32

-- Free the slot on avatar departure (no-op if absent). Render-thread only.
foreign import ccall unsafe "renderer_avatar_slot_free"
  rendererAvatarSlotFree :: Word64 -> Word64 -> IO ()

-- out = [slots, feeds, frees, evictions]
foreign import ccall unsafe "renderer_avatar_slot_stats"
  rendererAvatarSlotStats :: Ptr Word32 -> IO ()

-- S1d (palette-engine port): SHADOW pose eval. feed = Ptr to feedCount * 32-byte
-- AnimPlaybackFeed entries (ascending-animID-String order); poseOut = 159*8 floats
-- (per joint: qw qx qy qz px py pz packed[bit0=hasPos]); outMeta = 4 Word32
-- [missCount, missMask, evaluatedJoints, feedCount]. Returns missCount. Compare-
-- only diagnostic â€” never a rendered pose. Render-thread only.
--                        avatarHi  avatarLo  feed         feedCount poseOut      outMeta      -> missCount
foreign import ccall unsafe "renderer_anim_eval_shadow"
  rendererAnimEvalShadow :: Word64 -> Word64 -> Ptr Word8 -> Word32 -> Ptr Float -> Ptr Word32 -> IO Word32

-- S1e (palette-engine port, the arc PRIZE): FUSED engine-side eval + solve for one
-- fed avatar. feed = feedCount * 32-byte AnimPlaybackFeed entries; paletteId = the
-- avatar's split-palette id; mirrorOut = nullable Haskell worldMatsBuf' (kept fresh
-- for legacy CPU readers); outMeta = 4 Word32 [missCount, missMask, substantial,
-- evaluatedJoints]. Returns missCount (0 = solved+pushed; >0 = Haskell must fall
-- back to legacy + self-heal). Render-thread only.
--                        avatarHi  avatarLo  feed         feedCount paletteId mirrorOut    outMeta      -> missCount
foreign import ccall unsafe "renderer_anim_unit_run"
  rendererAnimUnitRun :: Word64 -> Word64 -> Ptr Word8 -> Word32 -> Word32 -> Ptr Float -> Ptr Word32 -> IO Word32

-- S1e solve-oracle: eval + solve with EXPLICIT distortions/overrides into
-- outWorldMats (159*16 row-major); no slot mutation / no push. Ship-gate bit-
-- exactness harness. outMeta = 4 Word32 [missCount, missMask, substantial,
-- evaluatedJoints]. Returns missCount.
--                        feed         feedCount distortions  distCount ovIdx        ovPos        ovCount   outWorldMats outMeta      -> missCount
foreign import ccall unsafe "renderer_anim_unit_solve_oracle"
  rendererAnimUnitSolveOracle :: Ptr Word8 -> Word32 -> Ptr Float -> Word32 -> Ptr Int32 -> Ptr Float -> Word32 -> Ptr Float -> Ptr Word32 -> IO Word32

-- PALSOLVE-MT (2026-07-11 threading arc, _THREADING_ARC_DESIGN_2026-07-11 Â§4 FROZEN
-- contract): batched eval+solve+select over EVERY fed avatar this frame in ONE call.
-- The engine runs the proven PASS-A/B/C island (serial slot-prep -> job_parallel_for
-- worker solve -> serial FeedAvatar+gather+outMeta). `items` = AoS AnimUnitFeed[count]
-- (80 B/struct, natural x64 layout; the field-order + offsets live in
-- Viewer.Skinning.AnimUnitShadow.animUnitFeedStructBytes / aufOff_*). outMetaFlat =
-- count*4 Word32 [missCount, missMask, substantial, evaluatedJoints] per avatar
-- (avatar i at outMetaFlat[i*4 .. i*4+3]). Returns the TOTAL miss count.
--
-- NAME NOTE (contract-ambiguity resolution, documented in the deliverable): the design
-- writes the C++ symbol @Renderer_AnimUnitRunBatch@; the extern "C" ABI symbol the FFI
-- binds is the snake_case @renderer_anim_unit_run_batch@ â€” EXACTLY the convention by
-- which @Renderer_AnimUnitRun@ is bound as "renderer_anim_unit_run" today (T2 must
-- export this snake_case wrapper).
--
-- SAFE import (not `unsafe` like the serial rendererAnimUnitRun): the batch fork-joins
-- the engine job_system pool and does real multi-ms work, so it must RELEASE the GHC
-- capability for the call duration (the serial per-avatar call is ~0.2 ms => unsafe is
-- fine there; the aggregate batch is not). All marshalled buffers are alloca/withArray-
-- pinned across the call, so `safe` is correctness-equivalent to `unsafe` here.
--                        items        count     outMetaFlat  -> totalMiss
foreign import ccall safe "renderer_anim_unit_run_batch"
  rendererAnimUnitRunBatch :: Ptr Word8 -> Word32 -> Ptr Word32 -> IO Word32

-- PALSOLVE-MT Amdahl micro-split take: read+reset the engine island's per-frame span
-- accumulators â€” math (select+eval+solve), feedCopy (FeedAvatar input copy), gather
-- (push). ALL IN MILLISECONDS. The design Â§2.6 ship-gate falsifier (ship iff median
-- mathMs >= 0.5*median palPushMs; if feedCopy dominates the real lever is feed-copy
-- reduction, not threading). Mirrors ME.takeEvictionTimers: called once per frame in
-- main; the read zeroes the accumulators. Getter symbol is a T5<->T1 coordination point
-- (NOT in the frozen batch contract) â€” T1 must expose exactly this snake_case export.
--                        outMathMs    outFeedCopyMs outGatherMs  -> ()
foreign import ccall unsafe "renderer_palsolve_amdahl_take"
  rendererPalSolveAmdahlTake :: Ptr Double -> Ptr Double -> Ptr Double -> IO ()

foreign import ccall "renderer_palette_clear"
  rendererPaletteClear :: IO ()

foreign import ccall "renderer_palette_count"
  rendererPaletteCount :: IO Word32

-- ================================================================
-- Descriptor Pool Telemetry (session-16 T1+FFI)
-- Diagnostic window into engine descriptor-pool state. Used for cohort
-- pool-trajectory logging + proactive back-pressure hooks.
-- ================================================================

foreign import ccall "renderer_get_descriptor_set_count"
  rendererGetDescriptorSetCount :: IO Word32

foreign import ccall "renderer_get_descriptor_set_max"
  rendererGetDescriptorSetMax :: IO Word32

foreign import ccall "renderer_is_descriptor_pool_near_full"
  rendererIsDescriptorPoolNearFull :: IO Word8

foreign import ccall "renderer_is_descriptor_pool_full"
  rendererIsDescriptorPoolFull :: IO Word8

-- ================================================================
-- Material-Destroy Queue (session-17 Option E)
-- Thread-safe MaterialHandle bulk-enqueue + render-thread FIF-deferred
-- drain. Used at TP cache-clear to replace intentional-leak workaround.
-- ================================================================

foreign import ccall "renderer_get_descriptor_set_created_total"
  rendererGetDescriptorSetCreatedTotal :: IO Word64

foreign import ccall "renderer_get_descriptor_set_destroyed_total"
  rendererGetDescriptorSetDestroyedTotal :: IO Word64

-- | Bulk-enqueue MaterialHandles for deferred render-thread-safe destruction.
-- Safe to call from any thread; drain happens on render thread with FIF deferral.
foreign import ccall "renderer_queue_material_destroy_batch"
  rendererQueueMaterialDestroyBatch :: Ptr Word64 -> Word32 -> IO ()

foreign import ccall "renderer_get_descriptor_destroy_failure_count"
  rendererGetDescriptorDestroyFailureCount :: IO Word32

-- ================================================================
-- Frame Stats (session-28 Tier 0 instrumentation, Step 0c session-34)
-- Per-pass GPU timings + draw-call counts + Hi-Z culling stats from
-- the engine's vkGetQueryPoolResults pipeline. fsGpuValid is 0 until
-- the first successful query readback (typically after ~2 pipeline
-- frames). Step 0c (offsets 88-111) appended gbuffer + shadow sub-pass
-- timings (size 112). Session-36 Item 4 appended 2 cull-pipeline counters
-- (offsets 112-119, size 120). Session-37 Phase A appends 9 HiZ skip-reason
-- fields (offsets 120-155) + 4 texture-upload-frustum counters (offsets
-- 156-171), total 172 bytes. Layout matches FrameStats_C in
-- renderer_c_api.h (verified by Storable + the engine's
-- static_assert(sizeof(FrameStats_C) == 172)).
-- ================================================================

data FrameStatsC = FrameStatsC
  { fsFrameNumber          :: !Word64
  , fsShadowMs             :: !Float
  , fsGbufferMs            :: !Float
  , fsLightingMs           :: !Float
  , fsForwardMs            :: !Float
  , fsBloomMs              :: !Float
  , fsCompositeMs          :: !Float
  , fsTotalGpuMs           :: !Float
  , fsGpuValid             :: !Word8
  , fsUsingIndirectDraw    :: !Word8
  , fsDrawCallsOpaque      :: !Word32
  , fsDrawCallsTransparent :: !Word32
  , fsDrawCallsSkinned     :: !Word32
  , fsDrawCallsTerrain     :: !Word32
  , fsDrawCallsWater       :: !Word32
  , fsBatchCountOpaque     :: !Word32
  , fsBatchCountShadow     :: !Word32
  , fsIndirectGroupsOpaque :: !Word32
  , fsIndirectGroupsShadow :: !Word32
  , fsHizCulled            :: !Word32
  , fsHizCulledTerrain     :: !Word32
  , fsHizCulledTransparent :: !Word32
  -- Step 0c (session-34): gbuffer + shadow sub-pass timings (ms).
  -- gbufStaticMs+gbufSkinnedMs+gbufTerrainMs â‰ˆ fsGbufferMs (within GPU
  -- pipeline-stage rounding). Same shape for shadow pass. Drives
  -- B-stack vs C-stack decision tree in session-29 design memo.
  , fsGbufStaticMs         :: !Float
  , fsGbufSkinnedMs        :: !Float
  , fsGbufTerrainMs        :: !Float
  , fsShadowStaticMs       :: !Float
  , fsShadowSkinnedMs      :: !Float
  , fsShadowTerrainMs      :: !Float
  -- Session-36 Item 4: cull-pipeline I/O counters.
  -- fsCullTested  = total objects tested by HiZ system this frame
  --                 (engine "candidates submitted to cull").
  -- fsCullOccluded = objects rejected by HiZ specifically
  --                  (excludes frustum/skip reasons).
  -- Frustum-rejected = fsCullTested - fsCullOccluded - drawCalls* sum.
  , fsCullTested           :: !Word32
  , fsCullOccluded         :: !Word32
  -- Session-37 Phase A axis-1: HiZ skip-reason breakdown. The cull pipeline
  -- can either accept an object (drawn / Hi-Z occluded) or skip the Hi-Z test
  -- for one of nine reasons. Discriminates cull-leak mechanism per session-36
  -- "design itself broken" hypothesis: closed-room workload should hit 90-97 %
  -- rejection, observed 35 %, the missing 55 % concentrates in skip buckets.
  , fsHizSkipNoData        :: !Word32  -- HiZ pyramid not yet built (drew)
  , fsHizSkipTinyRadius    :: !Word32  -- bounding sphere < HiZ tile resolution
  , fsHizSkipBehindCamera  :: !Word32  -- frustum-out, correctly rejected
  , fsHizSkipOffscreen     :: !Word32  -- frustum-out, correctly rejected
  , fsHizSkipTooClose      :: !Word32  -- boundary case, drew without HiZ
  , fsHizSkipSkyTile       :: !Word32  -- sky-bucket projection, drew
  , fsHizSkipNearTile      :: !Word32  -- near-plane tile, drew
  , fsHizSkipNearDist      :: !Word32  -- near-clip distance bucket, drew
  , fsHizFailThreshold     :: !Word32  -- HiZ test inconclusive, drew
  -- Session-37 Phase A axis-2: texture-upload-pipeline frustum-awareness.
  -- Splits queueUpload + processQueue activity by frustum-membership at
  -- the time the operation happened. If queued >> completed for in-frustum,
  -- the queue is backing up on visible work. If completedOutOfFrustum >>
  -- completedInFrustum, the queue starves in-frustum work despite distance
  -- sort (e.g. avatar-attached far texture sorts ahead of nearby decor).
  , fsTexUploadsInFrustum            :: !Word32
  , fsTexUploadsOutOfFrustum         :: !Word32
  , fsTexUploadsCompletedInFrustum   :: !Word32
  , fsTexUploadsCompletedOutOfFrustum :: !Word32
  -- Session-40 Phase 3 RCA: VRAM budget snapshot via VK_EXT_memory_budget
  -- (or fallback to vkGetPhysicalDeviceMemoryProperties heap sizes when
  -- extension unavailable). Goal: empirically distinguish whether 2GB-atlas
  -- wall-fps regression is driver VRAM exhaustion â†’ paging vs heap
  -- fragmentation vs unrelated bottleneck.
  , fsVramUsageDeviceMB    :: !Word32  -- live usage across DEVICE_LOCAL heaps
  , fsVramBudgetDeviceMB   :: !Word32  -- reported budget across DEVICE_LOCAL heaps
  , fsVramUsageHostMB      :: !Word32  -- live usage across non-DEVICE_LOCAL heaps
  , fsVramHeapCount        :: !Word32  -- total memory heap count
  -- Session-40 Phase 3 RCA: vk-call CPU-wall timestamps. The engine already
  -- captures these in CpuTiming; Phase 3 forwards them to FrameStats_C and
  -- the trace CSV. A/'s analysis: 72 % of Phase 2 wall time is unmeasured
  -- gap between trace rows; vk-call wraps capture present-thread wait +
  -- driver-internal cmd-buf time + swapchain backpressure.
  , fsVkSubmitMs           :: !Float   -- vkQueueSubmit CPU-wall ms
  , fsVkPresentMs          :: !Float   -- vkQueuePresentKHR CPU-wall ms
  , fsVkAcquireMs          :: !Float   -- vkAcquireNextImageKHR CPU-wall ms
  } deriving (Show, Eq)

instance Storable FrameStatsC where
  -- 172 bytes prior + 16 bytes VRAM-budget (s40 Phase 3) + 12 bytes vk-call
  -- timestamp (s40 Phase 3) = 200 bytes. 8-aligned, no padding needed.
  sizeOf    _ = 200
  alignment _ = 8
  peek p = do
    fn  <- peekByteOff p 0  :: IO Word64
    sh  <- peekByteOff p 8  :: IO Float
    gb  <- peekByteOff p 12 :: IO Float
    li  <- peekByteOff p 16 :: IO Float
    fw  <- peekByteOff p 20 :: IO Float
    bl  <- peekByteOff p 24 :: IO Float
    co  <- peekByteOff p 28 :: IO Float
    to_ <- peekByteOff p 32 :: IO Float
    gv  <- peekByteOff p 36 :: IO Word8
    ui  <- peekByteOff p 37 :: IO Word8
    dco <- peekByteOff p 40 :: IO Word32
    dct <- peekByteOff p 44 :: IO Word32
    dcs <- peekByteOff p 48 :: IO Word32
    dcr <- peekByteOff p 52 :: IO Word32
    dcw <- peekByteOff p 56 :: IO Word32
    bco <- peekByteOff p 60 :: IO Word32
    bcs <- peekByteOff p 64 :: IO Word32
    igo <- peekByteOff p 68 :: IO Word32
    igs <- peekByteOff p 72 :: IO Word32
    hzc <- peekByteOff p 76 :: IO Word32
    hzt <- peekByteOff p 80 :: IO Word32
    hzr <- peekByteOff p 84 :: IO Word32
    -- Step 0c: gbuffer + shadow sub-pass times.
    gbs <- peekByteOff p 88  :: IO Float
    gbk <- peekByteOff p 92  :: IO Float
    gbt <- peekByteOff p 96  :: IO Float
    shs <- peekByteOff p 100 :: IO Float
    shk <- peekByteOff p 104 :: IO Float
    sht <- peekByteOff p 108 :: IO Float
    -- Session-36 Item 4: cull-pipeline I/O counters.
    cuT <- peekByteOff p 112 :: IO Word32
    cuO <- peekByteOff p 116 :: IO Word32
    -- Session-37 Phase A axis-1: HiZ skip-reason breakdown.
    hsND <- peekByteOff p 120 :: IO Word32
    hsTR <- peekByteOff p 124 :: IO Word32
    hsBC <- peekByteOff p 128 :: IO Word32
    hsOS <- peekByteOff p 132 :: IO Word32
    hsTC <- peekByteOff p 136 :: IO Word32
    hsST <- peekByteOff p 140 :: IO Word32
    hsNT <- peekByteOff p 144 :: IO Word32
    hsND2<- peekByteOff p 148 :: IO Word32
    hsFT <- peekByteOff p 152 :: IO Word32
    -- Session-37 Phase A axis-2: texture-upload frustum counters.
    txQI <- peekByteOff p 156 :: IO Word32
    txQO <- peekByteOff p 160 :: IO Word32
    txCI <- peekByteOff p 164 :: IO Word32
    txCO <- peekByteOff p 168 :: IO Word32
    -- Session-40 Phase 3: VRAM-budget snapshot.
    vrU  <- peekByteOff p 172 :: IO Word32
    vrB  <- peekByteOff p 176 :: IO Word32
    vrH  <- peekByteOff p 180 :: IO Word32
    vrHC <- peekByteOff p 184 :: IO Word32
    -- Session-40 Phase 3: vk-call CPU-wall timestamps.
    vkS  <- peekByteOff p 188 :: IO Float
    vkP  <- peekByteOff p 192 :: IO Float
    vkA  <- peekByteOff p 196 :: IO Float
    return $ FrameStatsC fn sh gb li fw bl co to_ gv ui
                         dco dct dcs dcr dcw bco bcs igo igs hzc hzt hzr
                         gbs gbk gbt shs shk sht cuT cuO
                         hsND hsTR hsBC hsOS hsTC hsST hsNT hsND2 hsFT
                         txQI txQO txCI txCO
                         vrU vrB vrH vrHC
                         vkS vkP vkA
  poke p fs = do
    -- Zero pad bytes first so the layout is deterministic on read-back.
    let bp = castPtr p :: Ptr Word8
    pokeByteOff bp 38 (0 :: Word8)
    pokeByteOff bp 39 (0 :: Word8)
    pokeByteOff p 0  (fsFrameNumber fs)
    pokeByteOff p 8  (fsShadowMs fs)
    pokeByteOff p 12 (fsGbufferMs fs)
    pokeByteOff p 16 (fsLightingMs fs)
    pokeByteOff p 20 (fsForwardMs fs)
    pokeByteOff p 24 (fsBloomMs fs)
    pokeByteOff p 28 (fsCompositeMs fs)
    pokeByteOff p 32 (fsTotalGpuMs fs)
    pokeByteOff p 36 (fsGpuValid fs)
    pokeByteOff p 37 (fsUsingIndirectDraw fs)
    pokeByteOff p 40 (fsDrawCallsOpaque fs)
    pokeByteOff p 44 (fsDrawCallsTransparent fs)
    pokeByteOff p 48 (fsDrawCallsSkinned fs)
    pokeByteOff p 52 (fsDrawCallsTerrain fs)
    pokeByteOff p 56 (fsDrawCallsWater fs)
    pokeByteOff p 60 (fsBatchCountOpaque fs)
    pokeByteOff p 64 (fsBatchCountShadow fs)
    pokeByteOff p 68 (fsIndirectGroupsOpaque fs)
    pokeByteOff p 72 (fsIndirectGroupsShadow fs)
    pokeByteOff p 76 (fsHizCulled fs)
    pokeByteOff p 80 (fsHizCulledTerrain fs)
    pokeByteOff p 84 (fsHizCulledTransparent fs)
    -- Step 0c sub-pass times (offsets 88..111).
    pokeByteOff p 88  (fsGbufStaticMs fs)
    pokeByteOff p 92  (fsGbufSkinnedMs fs)
    pokeByteOff p 96  (fsGbufTerrainMs fs)
    pokeByteOff p 100 (fsShadowStaticMs fs)
    pokeByteOff p 104 (fsShadowSkinnedMs fs)
    pokeByteOff p 108 (fsShadowTerrainMs fs)
    -- Session-36 Item 4 (offsets 112..119).
    pokeByteOff p 112 (fsCullTested fs)
    pokeByteOff p 116 (fsCullOccluded fs)
    -- Session-37 Phase A axis-1: HiZ skip-reason breakdown (offsets 120..155).
    pokeByteOff p 120 (fsHizSkipNoData fs)
    pokeByteOff p 124 (fsHizSkipTinyRadius fs)
    pokeByteOff p 128 (fsHizSkipBehindCamera fs)
    pokeByteOff p 132 (fsHizSkipOffscreen fs)
    pokeByteOff p 136 (fsHizSkipTooClose fs)
    pokeByteOff p 140 (fsHizSkipSkyTile fs)
    pokeByteOff p 144 (fsHizSkipNearTile fs)
    pokeByteOff p 148 (fsHizSkipNearDist fs)
    pokeByteOff p 152 (fsHizFailThreshold fs)
    -- Session-37 Phase A axis-2: texture-upload frustum counters (offsets 156..171).
    pokeByteOff p 156 (fsTexUploadsInFrustum fs)
    pokeByteOff p 160 (fsTexUploadsOutOfFrustum fs)
    pokeByteOff p 164 (fsTexUploadsCompletedInFrustum fs)
    pokeByteOff p 168 (fsTexUploadsCompletedOutOfFrustum fs)
    -- Session-40 Phase 3 VRAM budget (offsets 172..187).
    pokeByteOff p 172 (fsVramUsageDeviceMB fs)
    pokeByteOff p 176 (fsVramBudgetDeviceMB fs)
    pokeByteOff p 180 (fsVramUsageHostMB fs)
    pokeByteOff p 184 (fsVramHeapCount fs)
    -- Session-40 Phase 3 vk-call CPU-wall (offsets 188..199).
    pokeByteOff p 188 (fsVkSubmitMs fs)
    pokeByteOff p 192 (fsVkPresentMs fs)
    pokeByteOff p 196 (fsVkAcquireMs fs)

foreign import ccall "renderer_get_frame_stats"
  c_renderer_get_frame_stats :: Ptr FrameStatsC -> IO ()

foreign import ccall "renderer_sizeof_frame_stats"
  rendererSizeofFrameStats :: IO Word32

-- Session-36 Item 5: ImagePool state log for TP-disconnect leak verification.
-- Prints "[ImagePool] <label> blocks=N usedMB=N empty=N" via stdout. Call
-- before TP-out cleanup and after TP-in settle to expose the leak signature.
foreign import ccall "renderer_log_imagepool_state"
  c_renderer_log_imagepool_state :: CString -> IO ()

rendererLogImagePoolState :: String -> IO ()
rendererLogImagePoolState label =
  withCString label c_renderer_log_imagepool_state

-- | Read the engine's per-frame stats. Cheap (single struct copy + field
-- narrowing). Call once per frame post-endFrame for steady-state telemetry;
-- the GPU timing fields lag by ~2 pipeline frames (engine semantics).
rendererGetFrameStats :: IO FrameStatsC
rendererGetFrameStats = alloca $ \p -> do
  c_renderer_get_frame_stats p
  peek p

-- Rung 0c (2026-07-11 bottleneck report Â§3): endFrame CPU-split getter. The engine
-- fills CpuTiming.ssboUpdateMs / cmdRecordMs / queueSubmitMs every frame but never
-- exported them (they are NOT in the narrowed FrameStats_C struct â€” see the engine
-- note at renderer_c_api.h, "without a FrameStats_C layout change"). This surfaces
-- them so the perf-trace can attribute the ~11.7 ms endFrame body. Any out-pointer
-- may be null; values are last-completed-frame ms.
foreign import ccall "renderer_get_endframe_split"
  c_renderer_get_endframe_split :: Ptr Double -> Ptr Double -> Ptr Double -> IO ()

-- | (ssboUpdateMs, cmdRecordMs, queueSubmitMs) from the engine's last completed
-- frame. Cheap (one FrameStats copy + three narrowings). Values default 0 before
-- the first frame / if the engine is uninitialized.
rendererGetEndframeSplit :: IO (Double, Double, Double)
rendererGetEndframeSplit =
  alloca $ \pSsbo -> alloca $ \pCmd -> alloca $ \pSubmit -> do
    poke pSsbo 0; poke pCmd 0; poke pSubmit 0
    c_renderer_get_endframe_split pSsbo pCmd pSubmit
    (,,) <$> peek pSsbo <*> peek pCmd <*> peek pSubmit

-- | [IN1] @cmdRecordMs@ sub-spans (rung B3, 2026-08-12). See @renderer_c_api.h@ for
-- the per-field semantics and the tiling identity.
--
-- A SEPARATE export, not extra out-pointers on 'rendererGetEndframeSplit' — same
-- reasoning as the @fenceWaitMs@ getter below: widening a shipped signature makes a
-- DLL\/exe mismatch fail SILENTLY at measurement time, in the columns being judged.
foreign import ccall "renderer_get_cmdrecord_spans"
  c_renderer_get_cmdrecord_spans
    :: Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double
    -> Ptr Double -> Ptr Double -> Ptr Double -> Ptr Word32 -> IO ()

-- | @(rgBuildMs, texCopyMs, parOverheadMs, imguiMs, mtParallelMs, mtSerialMs, mtEnabled)@
-- for the engine's last completed frame.
--
-- These six values were computed EVERY FRAME by the engine and thrown away at the FFI
-- boundary; ~3 ms of @cmdRecordMs@ — the second-largest engine-frame phase — was
-- unattributed as a result. This surfaces them; it measures nothing new.
--
-- ⚠ @mtEnabled@ decides WHICH of @mtParallelMs@ \/ @mtSerialMs@ is live this frame, and
-- it can flip mid-leg. A consumer that assumes one of them silently double-counts or
-- drops ~3 ms on exactly the frames where the recording path changed.
rendererGetCmdRecordSpans :: IO (Double, Double, Double, Double, Double, Double, Double, Bool)
rendererGetCmdRecordSpans =
  alloca $ \pRg -> alloca $ \pTex -> alloca $ \pPar -> alloca $ \pImgui ->
  alloca $ \pMtP -> alloca $ \pMtS -> alloca $ \pTail -> alloca $ \pOn -> do
    poke pRg 0; poke pTex 0; poke pPar 0; poke pImgui 0
    poke pMtP 0; poke pMtS 0; poke pTail 0; poke pOn 0
    c_renderer_get_cmdrecord_spans pRg pTex pPar pImgui pMtP pMtS pTail pOn
    (,,,,,,,) <$> peek pRg <*> peek pTex <*> peek pPar <*> peek pImgui
              <*> peek pMtP <*> peek pMtS <*> peek pTail <*> ((/= 0) <$> peek pOn)

-- | Instrument-patch item (c) (2026-07-25): the engine's @vkWaitForFences@ span
-- for the last completed frame, in ms. @cpuTiming.fenceWaitMs@ has been filled
-- every frame since @renderer_types.h:303@ / @vk_engine.cpp:6775@ but had never
-- reached the perf CSV, so the trace could not separate \"the GPU is genuinely
-- busy\" from \"the CPU is blocked waiting on a fence\".
--
-- A SEPARATE export rather than a 4th out-pointer on 'rendererGetEndframeSplit':
-- widening that signature would make a DLL\/exe version mismatch fail SILENTLY at
-- measurement time, writing garbage into the one column the gpuPhaseMs tail
-- thesis is judged on. A new symbol makes the same mismatch fail LOUDLY at load.
--
-- REQUIRES A REBUILT ENGINE DLL: running against an older sl-engine-dll.dll fails
-- to resolve @renderer_get_fence_wait_ms@ at load, which is the intended failure.
foreign import ccall "renderer_get_fence_wait_ms"
  c_renderer_get_fence_wait_ms :: Ptr Double -> IO ()

rendererGetFenceWaitMs :: IO Double
rendererGetFenceWaitMs =
  alloca $ \p -> do
    poke p 0
    c_renderer_get_fence_wait_ms p
    peek p

-- | V1-f — GPU-span integrity guard (board @_NEXTRUNG_BOARD_2026-08-10.md@ 4.1
-- row V1-f, bar P7).
--
-- 1.3.1 closed the \"does the GPU span contain idle bubbles\" question three
-- ways (coverage 101.4 %, @r(span,totalMs) = 0.011@, slope 0.0008 ms\/ms) and
-- then named the one thing it did not directly count: @vkQueueSubmit@ calls per
-- frame. This is that counter — added as a STANDING REGRESSION GUARD, not
-- because the question is open. If @frameSubmits@ ever exceeds 1, some future
-- engine change has reintroduced a real mid-frame CPU dependency, and TEST 2
-- would otherwise only catch it later, as a rising slope, after conclusions had
-- already been built on the flat one.
--
-- Returns @(frameSubmits, auxSubmits, gpuBubbleMs, gpuShadowRawMs)@:
--
-- * @frameSubmits@   — submits of the FRAME command buffer. __Bar P7 is judged
--   on this: @== 1@ on every frame.__
-- * @auxSubmits@     — one-shot submits on the same graphics queue from the
--   upload paths. Reported beside @frameSubmits@ rather than lumped into it:
--   lumping would fail P7 for the wrong reason AND hide which path did it.
-- * @gpuBubbleMs@    — @gpuTotal - sum(6 passes)@, computed as a DIFFERENCE so
--   an unnamed occupant of the span reads as a number instead of hiding in a
--   bucket. NEGATIVE is expected and healthy ( 1.3.1 measured median
--   @-0.475 ms@): the pass brackets overlap at barrier boundaries, and a sum
--   that exceeds its own container cannot be leaving idle gaps inside it.
-- * @gpuShadowRawMs@ — the UNGATED @ts[1]-ts[0]@. The engine's @shadowMs@ stays
--   gated by @_shadowDirty ? : 0.0f@ (flicker-arc Fix-1 is load-bearing). This
--   ships beside it because 1.3.1 blames the cached-frame @+7.6 %@ bubble on
--   that zeroing, while @vk_engine.cpp:7168@ already dummy-writes slots 0\/1 on
--   cached frames — which would make the zeroing remove @~0@, not \"a term the
--   span still contains\". See @_V1_BUILD_PREREG_2026-08-10.md@ D-2. This column
--   settles it from data instead of from reading source.
--
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_get_gpu_span_integrity@ at load, which is the intended failure.
foreign import ccall "renderer_get_gpu_span_integrity"
  c_renderer_get_gpu_span_integrity
    :: Ptr Word32 -> Ptr Word32 -> Ptr Double -> Ptr Double -> IO ()

rendererGetGpuSpanIntegrity :: IO (Word32, Word32, Double, Double)
rendererGetGpuSpanIntegrity =
  alloca $ \pFs -> alloca $ \pAux -> alloca $ \pBub -> alloca $ \pRaw -> do
    poke pFs 0; poke pAux 0; poke pBub 0; poke pRaw 0
    c_renderer_get_gpu_span_integrity pFs pAux pBub pRaw
    (,,,) <$> peek pFs <*> peek pAux <*> peek pBub <*> peek pRaw

-- | [VOLUMETRIC V1] 2026-10-03 — GPU milliseconds of the engine's @volumetric@ pass
-- (volumetric light beams: half-res march + depth-aware upsample, additive into HDR),
-- last-completed frame, read from the same engine FrameStats snapshot as
-- 'rendererGetGpuSpanIntegrity' (whose @gpuBubbleMs@ subtracts it).
--
-- * @0@  — the pass is off (@OPENGIRL_VOLUMETRIC=0@: it is never recorded).
-- * @-1@ — on, but its timestamp pair was unavailable that frame.
--
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_get_gpu_volumetric_ms@ at load, which is the intended failure.
foreign import ccall "renderer_get_gpu_volumetric_ms"
  c_renderer_get_gpu_volumetric_ms :: Ptr Double -> IO ()

rendererGetGpuVolumetricMs :: IO Double
rendererGetGpuVolumetricMs =
  alloca $ \pVol -> do
    poke pVol 0
    c_renderer_get_gpu_volumetric_ms pVol
    peek pVol
{-# INLINE rendererGetGpuVolumetricMs #-}

-- | [GBSPAN] 2026-11-21 (lane-HP, GBUF paper sec 5) - the G-buffer static and skinned spans'
-- SUBMITTED index sums (indexCount x instanceCount, counted on the CPU at record time) and draw
-- counts, read from the same engine FrameStats snapshot as the gbuf span timings.
-- Order: (static idx, static draws, skinned idx, skinned draws). -1 = not counted.
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_get_gbuf_span_counts@ at load, which is the intended failure.
foreign import ccall "renderer_get_gbuf_span_counts"
  c_renderer_get_gbuf_span_counts :: Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double -> IO ()

rendererGetGbufSpanCounts :: IO (Double, Double, Double, Double)
rendererGetGbufSpanCounts =
  alloca $ \pSi -> alloca $ \pSd -> alloca $ \pKi -> alloca $ \pKd -> do
    poke pSi (-1); poke pSd (-1); poke pKi (-1); poke pKd (-1)
    c_renderer_get_gbuf_span_counts pSi pSd pKi pKd
    (,,,) <$> peek pSi <*> peek pSd <*> peek pKi <*> peek pKd
{-# INLINE rendererGetGbufSpanCounts #-}

-- | [JOINWAIT] 2026-10-30 (measurement fix) — milliseconds the render thread waited for the
-- engine body since the previous call (the depth-2 join, first caller barrier or
-- prepareFrame, all sites summed). __Read-and-reset__: drain it exactly once per perf row.
-- On TestVenue replay this wait sits inside palSkinBatchMs (the batch holds the frame's first
-- barrier), so render-thread CPU = @totalMs - fenceWaitMs - joinWaitMs@.
--
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_take_join_wait_ms@ at load, which is the intended failure.
foreign import ccall unsafe "renderer_take_join_wait_ms"
  c_renderer_take_join_wait_ms :: Ptr Double -> IO ()

rendererTakeJoinWaitMs :: IO Double
rendererTakeJoinWaitMs =
  alloca $ \pJw -> do
    poke pJw 0
    c_renderer_take_join_wait_ms pJw
    peek pJw
{-# INLINE rendererTakeJoinWaitMs #-}

-- | [BODYVIEW] 2026-11-01 (lane-MAT) — the engine body behind 'rendererTakeJoinWaitMs', split
-- six ways: @(bodyMs, bodyBuildMs, wakeMs, doneWakeMs, bodyMcyc, bodyCpuMs)@. Each is summed
-- over the bodies JOINED since the previous call (the joinWaitMs footing), __read-and-reset__:
-- drain it exactly once per perf row, beside joinWaitMs. bodyCpuMs is OS-tick quantized, so it
-- is only readable summed over a window. All 0 at depth 0; wakeMs / doneWakeMs 0 at depth 1.
--
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_take_body_view@ at load, which is the intended failure.
foreign import ccall unsafe "renderer_take_body_view"
  c_renderer_take_body_view
    :: Ptr Double -> Ptr Double -> Ptr Double
    -> Ptr Double -> Ptr Double -> Ptr Double -> IO ()

rendererTakeBodyView :: IO (Double, Double, Double, Double, Double, Double)
rendererTakeBodyView =
  alloca $ \pBody -> alloca $ \pBuild -> alloca $ \pWake ->
  alloca $ \pDone -> alloca $ \pCyc   -> alloca $ \pCpu -> do
    poke pBody 0; poke pBuild 0; poke pWake 0
    poke pDone 0; poke pCyc   0; poke pCpu  0
    c_renderer_take_body_view pBody pBuild pWake pDone pCyc pCpu
    (,,,,,) <$> peek pBody <*> peek pBuild <*> peek pWake
            <*> peek pDone <*> peek pCyc   <*> peek pCpu
{-# INLINE rendererTakeBodyView #-}

-- | [FSPAN] 2026-08-11 — the three mechanisms wearing the one name @gpFence@, plus the
-- by-difference remainder. Returns @(handoffMs, fenceOnlyMs, atlasDrainMs, prepOtherMs)@.
--
-- @gpFenceMs@ brackets ALL of @rendererPrepareFrame@, and
-- @_CORES_ITEMIZED_2026-08-11.md@ §5.2 established that three distinct blocking
-- mechanisms hide inside it — one of which, the @vkQueueWaitIdle@ whole-queue drain in
-- @processPendingAtlasCopies@, has never been measured by any counter. The four values
-- tile to the bracket, so @gpFenceMs - sum@ is a real tiling residual.
--
-- ⚠ CURRENT-frame values, unlike 'rendererGetFenceWaitMs' above, which is
-- last-completed-frame and is therefore lagged by exactly one frame relative to every
-- Haskell column on the same CSV row (r=0.837 at lag −1 vs 0.042 at lag 0). The legacy
-- column keeps that meaning for corpus comparability; these do not inherit it. Do not
-- pool the two.
--
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_get_fence_spans@ at load, which is the intended failure.
foreign import ccall "renderer_get_fence_spans"
  c_renderer_get_fence_spans
    :: Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double -> IO ()

rendererGetFenceSpans :: IO (Double, Double, Double, Double)
rendererGetFenceSpans =
  alloca $ \pHo -> alloca $ \pFe -> alloca $ \pAt -> alloca $ \pOt -> do
    poke pHo 0; poke pFe 0; poke pAt 0; poke pOt 0
    c_renderer_get_fence_spans pHo pFe pAt pOt
    (,,,) <$> peek pHo <*> peek pFe <*> peek pAt <*> peek pOt

-- | [SUBMITLAT] 2026-08-11 — STALL348 Phase 2, instrument A. Returns
-- @(preMs, execMs, postMs, cpuToFenceMs, maxDevMs, qpcFrameMs)@.
--
-- The scout's central claim is that ~348 ms sits between @vkQueueSubmit@ RETURNING and
-- the GPU BEGINNING the command buffer. Every number behind that claim so far is a
-- LEFTOVER from a subtraction (fence wait minus GPU span) — which is the shape an
-- artefact takes. This measures the gap directly, by putting the GPU tick domain and QPC
-- on one axis via @VK_EXT_calibrated_timestamps@.
--
-- * @preMs@ — @QPC(ts[12]) - t_submit@. __The unmeasured gap.__ If the scout is right,
--   this is the ~348 ms.
-- * @execMs@ — @QPC(ts[13]) - QPC(ts[12])@. Numerically identical to @gpuTotal@, and it
--   ships FOR that reason: it is the __tiling control__. If @execMs@ and @gpuTotal@
--   disagree, the tick→QPC conversion is broken and @preMs@ cannot be trusted.
-- * @postMs@ — @t_fenceSeen - QPC(ts[13])@: GPU finished → @vkWaitForFences@ returned.
-- * @cpuToFenceMs@ — @t_waitStart - t_submit@: CPU time between submitting frame F and
--   the render thread reaching the fence. Subtracted in the identity below.
-- * @maxDevMs@ — the calibration's own @maxDeviation@. __The error bar, published as a
--   column.__ A @preMs@ of 348 ms beside a @maxDevMs@ of 0.001 ms is a finding; the same
--   @preMs@ beside a @maxDevMs@ of 400 ms is a measurement of the sampling window.
-- * @qpcFrameMs@ — @t_fenceSeen@ as an ABSOLUTE QPC time in ms, for joining rows to the
--   external @[VIDMM]@ CSV. A timestamp, not a duration — never aggregate it.
--
-- __Exact tiling identity__:
--
-- > preMs + execMs + postMs - cpuToFenceMs == fspanFenceMs
--
-- ⚠ __This does NOT validate the conversion__, despite looking like it does. Expand it:
-- the @QPC(ts[12])@, @QPC(ts[13])@ and @t_submit@ terms all cancel, leaving
-- @t_fenceSeen - t_waitStart@. A calibration anchor wrong by @delta@ shifts both GPU
-- stamps by the SAME @delta@, so @preMs@ falls and @postMs@ rises equally and the
-- residual stays at EXACTLY zero (verified numerically with injected anchor errors of
-- +12345 and -999 ticks: residual @0.000e+00@). The identity is blind to the one error
-- mode that would corrupt @preMs@.
--
-- What it DOES test is __frame coherence__ — whether the @t_waitStart@\/@t_fenceSeen@ in
-- the slot are the pair that produced the @fspanFenceMs@ on the same row. That is a live
-- risk: the render thread writes the trace row CONCURRENTLY with the engine thread's
-- @readTimestampResults@, because at depth 2 @endFrame@ kicks without joining. A non-zero
-- residual means a one-frame straddle — the V1-f defect class (1.81 ms mean \/ 17.36 ms
-- max disagreement before V1-f moved onto the FrameStats snapshot).
--
-- The ONLY honest error bar on the conversion is @maxDevMs@. Never quote a @preMs@
-- without it. Secondary sanity: a large NEGATIVE @postMs@ is direct evidence of anchor
-- error, since anchor error moves @preMs@ and @postMs@ in opposite directions.
--
-- @-1.0@ in EVERY field means the instrument was unavailable that frame (extension
-- unsupported, entry point unresolvable, calibration call failed, or
-- @OPENGIRL_SUBMITLAT=0@). Ships DEFAULT-ON; the env var is opt-OUT only.
--
-- REQUIRES A REBUILT ENGINE DLL: an older @sl-engine-dll.dll@ fails to resolve
-- @renderer_get_submit_latency@ at load, which is the intended failure.
foreign import ccall "renderer_get_submit_latency"
  c_renderer_get_submit_latency
    :: Ptr Double -> Ptr Double -> Ptr Double
    -> Ptr Double -> Ptr Double -> Ptr Double -> IO ()

rendererGetSubmitLatency :: IO (Double, Double, Double, Double, Double, Double)
rendererGetSubmitLatency =
  alloca $ \pPre -> alloca $ \pExec -> alloca $ \pPost ->
  alloca $ \pCpu -> alloca $ \pDev  -> alloca $ \pQpc -> do
    -- Pre-poke the unavailable sentinel, not 0: zero is a LEGAL measurement (a submit
    -- that began executing immediately) and must never be confused with "no reading".
    poke pPre (-1); poke pExec (-1); poke pPost (-1)
    poke pCpu (-1); poke pDev  (-1); poke pQpc  (-1)
    c_renderer_get_submit_latency pPre pExec pPost pCpu pDev pQpc
    (,,,,,) <$> peek pPre <*> peek pExec <*> peek pPost
            <*> peek pCpu <*> peek pDev  <*> peek pQpc

-- ================================================================
-- Size verification
-- ================================================================

foreign import ccall "renderer_sizeof_draw_command"
  rendererSizeofDrawCommand :: IO Word32

-- OPENGIRL_GPU_SKIN_SPLIT: tripwire for the #1 coherence risk (128â†’136B). verifySizes
-- compares this against Haskell sizeOf so any future Haskell/engine layout drift fails
-- loudly at startup instead of silently corrupting every skinned draw.
foreign import ccall "renderer_sizeof_skinned_draw_command"
  rendererSizeofSkinnedDrawCommand :: IO Word32

foreign import ccall "renderer_sizeof_camera_params"
  rendererSizeofCameraParams :: IO Word32

foreign import ccall "renderer_sizeof_material_params"
  rendererSizeofMaterialParams :: IO Word32

foreign import ccall "renderer_sizeof_renderer_config"
  rendererSizeofRendererConfig :: IO Word32

foreign import ccall "renderer_sizeof_pbr_vertex"
  rendererSizeofPBRVertex :: IO Word32

foreign import ccall "renderer_sizeof_sky_params"
  rendererSizeofSkyParams :: IO Word32

foreign import ccall "renderer_sizeof_water_params"
  rendererSizeofWaterParams :: IO Word32

foreign import ccall "renderer_sizeof_light_data"
  rendererSizeofLightData :: IO Word32

-- | Verify all Haskell Storable sizes match C++ sizeof.
-- Returns a list of mismatches (empty = all good).
verifySizes :: IO [String]
verifySizes = do
  let check :: Storable a => String -> a -> IO Word32 -> IO (Maybe String)
      check name proxy getSize = do
        cSize <- getSize
        let hsSize = fromIntegral (sizeOf proxy)
        if cSize == hsSize
          then return Nothing
          else return $ Just $ name ++ ": Haskell=" ++ show hsSize
                             ++ " C++=" ++ show cSize
  results <- sequence
    [ check "DrawCommand"    (undefined :: DrawCommand)      rendererSizeofDrawCommand
    , check "SkinnedDrawCommand" (undefined :: SkinnedDrawCommand) rendererSizeofSkinnedDrawCommand
    , check "CameraParams"   (undefined :: CameraParams)     rendererSizeofCameraParams
    , check "MaterialParams" (undefined :: MaterialParams)   rendererSizeofMaterialParams
    , check "RendererConfig" (undefined :: RendererConfig)    rendererSizeofRendererConfig
    , check "PBRVertex"      (undefined :: PBRVertex)        rendererSizeofPBRVertex
    , check "SkyParams"      (undefined :: SkyParams)        rendererSizeofSkyParams
    , check "WaterParams"    (undefined :: WaterParams)      rendererSizeofWaterParams
    , check "LightData"      (undefined :: LightData)        rendererSizeofLightData
    , check "UICommand"      (undefined :: UICmdRaw)         rendererSizeofUICommand
    , check "UIEvent"        (undefined :: UIEventRaw)       rendererSizeofUIEvent
    , check "FrameStatsC"    (undefined :: FrameStatsC)      rendererSizeofFrameStats
    ]
  return [msg | Just msg <- results]


-- Wire handles are engine-instance scoped; reset/shutdown never reuse a ledger.
rendererInit :: Ptr RendererConfig -> IO ()
rendererInit p = invalidateWireEngine >> rendererInitRaw p
rendererShutdown :: IO ()
rendererShutdown = invalidateWireEngine >> rendererShutdownRaw

-- The DJ UI requires isolated credential buffers; old DLLs fail at link/load.
foreign import ccall "renderer_broadcast_ui_version"
  rendererBroadcastUIVersion :: IO Word32
-- DJ v4: 1 when the On Air phase label was really on screen last frame. PIN_RENDER.
foreign import ccall "renderer_broadcast_state_visible"
  rendererBroadcastStateVisible :: IO Word8
