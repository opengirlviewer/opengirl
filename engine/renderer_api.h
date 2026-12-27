#pragma once

#include "renderer_types.h"
struct ShadowSourcePacket;

// ======================================================================
// Renderer API — Milestone 6
//
// C-style free function API wrapping the Vulkan engine singleton.
// No Vulkan types leak through this interface.
// ======================================================================

// Lifecycle
void Renderer_Init(const RendererConfig& config);
void Renderer_Shutdown();

// TP reset: destroy all dynamic GPU resources. Safe to call between frames.
// Calls vkDeviceWaitIdle, resets all pools, clears texture/VB manager state.
void Renderer_ResetAllResources();

// Vector 1 (a) singleton-cleanup hygiene: deletes lazily-initialized
// TextureManager + VBManager singletons during engine shutdown. Must run
// BEFORE vkDestroyDevice so VBManager::processDeferredDestroys can still
// touch live Vulkan handles, and before ResourceManager is destroyed so
// the TextureManager's RM pointer can be severed first.
void Renderer_CleanupSingletons();

// Buffer management
BufferHandle Renderer_CreateBuffer(BufferType type, uint32_t size, const void* data);
BufferHandle Renderer_CreateSkinnedBuffer(uint32_t count, const SkinnedPBRVertex* data);
// VQUANT: `records` = count records ALREADY packed by packSkinnedVerticesForGpu (skin_vertex_gpu.h,
// skinnedGpuStride() bytes each) off the render thread; uploaded with a plain copy. Internal (not
// exported): only the engine's own decode workers produce packed records.
BufferHandle Renderer_CreateSkinnedBufferPacked(uint32_t count, const void* records);
void         Renderer_DestroyBuffer(BufferHandle handle);

// Session-30 V1: atlas usage telemetry for Haskell preemptive eviction trigger.
// Out-params: vertex/index used bytes, capacity, largest contiguous free region,
// and (2026-06-16 fix #3) per-atlas small/med-zone-starved flag (1=starved).
// Caller-owned storage; engine writes into the pointers. Safe to call any frame.
void Renderer_GetAtlasUsageStats(uint32_t* outVertexUsed, uint32_t* outVertexCap,
                                 uint32_t* outIndexUsed,  uint32_t* outIndexCap,
                                 uint32_t* outVertexMaxFree, uint32_t* outIndexMaxFree,
                                 uint32_t* outVertexSmallStarved,
                                 uint32_t* outIndexSmallStarved);

// Host-tier eviction (2026-06-12): aggregate HOST atlas used/capacity bytes
// (vertex+index) — the Haskell warm-drop ("Trigger B") pressure signal.
void Renderer_GetHostAtlasUsage(uint32_t* outUsed, uint32_t* outCap);
uint64_t Renderer_GetHostAtlasFullCount();   // [TPFIX B] cumulative host-atlas allocations refused for room

// T12FREEZE ARM A′ (2026-08-18): materialize both host atlases at the
// login-complete boundary rather than lazily under the first tier demote.
// No-op unless OPENGIRL_HOST_ATLAS_PREWARM=login. Idempotent — safe to call
// every frame, though the Haskell caller fires it once.
// PIN_RENDER: creates + maps Vulkan buffers. Render thread only.
void Renderer_PrewarmHostAtlas(void);

// Leak-fix (2026-06-25) Step 3: residual bump-pool live bytes/blocks + the
// cumulative host-atlas spill volume. The eyes-free proof that the host-atlas
// spill (Step 1) is catching the cold-load fall-through (hostSpillBytes climbs,
// bumpBlocks stays ≈ 0) rather than the unbounded bump pool growing. Out-params
// caller-owned; nullable OK.
void Renderer_GetMemPoolStats(uint64_t* outLiveBytes, uint32_t* outLiveBlocks,
                              uint64_t* outHostSpillBytes);

// Atlas compaction (TP-chain residency arc, 2026-06-11): classify a
// BufferHandle as a live DEVICE-atlas suballoc. Returns 1 and fills
// which (0 = vertex atlas, 1 = index atlas) + byte offset + size when the
// handle is a suballoc of one of the two DEVICE_LOCAL atlases; returns 0 for
// invalid handles, individual (non-atlas) buffers, the atlas handles
// themselves, and HOST-atlas (Warm-tier) suballocs. Render thread only
// (reads the buffer pool without a lock, like the draw path). Called by
// mesh_cache.cpp's compaction candidate walk — no FFI export.
int32_t Renderer_GetDeviceAtlasSuballoc(BufferHandle handle, uint32_t* outWhich,
                                        uint32_t* outOffset, uint32_t* outSize);

// Atlas carve (2026-07-01, demand-driven compaction redesign; consumers in
// mesh_cache.cpp's carve pass — no FFI export). which: 0 = vertex, 1 = index.
// ConsumeFailedDemand returns-and-clears the largest suballoc size that failed
// the NORMAL-region search since the last consume (0 = none). SetCarveGuard
// maintains the TTL'd spill-floor raise while a hole is being manufactured.
// SnapshotFreeRegions fills caller-owned arrays with every free region (zone
// freeList entries + bump tails) + the 4 zone bounds; returns the TOTAL count
// (> cap means truncated).
uint32_t Renderer_AtlasConsumeFailedDemand(uint32_t which);
void     Renderer_AtlasSetCarveGuard(uint32_t which, uint32_t bytes);
uint32_t Renderer_AtlasSnapshotFreeRegions(uint32_t which, uint32_t* outOffsets,
                                           uint32_t* outSizes, uint32_t cap,
                                           uint32_t* outZoneBases,
                                           uint32_t* outZoneCeilings);

// LEADING-TRIGGER GAUGE (2026-07-31 unleash arc). Returns the largest
// ALLOCATABLE contiguous free run in bytes (same accounting as the [Atlas] FULL
// line's maxContig: free-list regions + the virgin bump tail, never the occupied
// top-down spill region). Optional outs give the cumulative FULL count, total
// free bytes and free-region count. Cheap: one atlas.mutex hold, O(regions), no
// copy — but it IS on the allocator's hot mutex, so the caller throttles.
// Exists so the carve can arm on the gauge crossing a threshold instead of only
// on a failure that has already happened.
uint32_t Renderer_AtlasGauge(uint32_t which, uint64_t* outFullCt,
                             uint64_t* outFreeTotal, uint32_t* outRegions);

// [VRAM-GOV] (2026-09-13) texture-governor bridge. Render thread only.
// Per-texture residency as the driver bills it (pool sub-allocation bytes, pool
// block, mip shape) -- the CLAIMED width*height*4 ledger over-states BC7 4x and
// cannot see which 64 MB block a texture pins.
struct TextureResidencyInfoC {
    uint8_t  valid;
    uint8_t  bc7;
    int32_t  block;
    uint32_t width, height, mipLevels;
    uint64_t bytes;
    // [GOV-DRAWN-STAMP] rung S: drawnValid = a committed static draw sampled this handle in frustum within DD at
    // least once; drawnAge = engine frames since the last such frame (meaningless when drawnValid == 0).
    uint8_t  drawnValid;
    uint32_t drawnAge;
    // [GOV-SKIN-STAMP] A1: the same pair for a committed SKINNED draw (C++ only; no Haskell user of this struct).
    uint8_t  skinValid;
    uint32_t skinAge;
};
void     Renderer_TextureResidencyInfo(const TextureHandle* handles, uint32_t count,
                                       TextureResidencyInfoC* out);
// One image-pool block: capacity / live bytes / live sub-allocations. false = no block.
bool     Renderer_ImagePoolBlockInfo(int32_t block, uint64_t* outCapacity,
                                     uint64_t* outLiveBytes, uint32_t* outRefCount);
// Admission dry run: for each size (in order) 1 = lands in existing pool slack,
// 0 = would need a new 64 MB block. Returns the fit count. Nothing is reserved.
uint32_t Renderer_ImagePoolPlanFit(const uint64_t* sizes, uint32_t count, uint8_t* outFits);
// Lower MIP tier without a re-decode: a new handle holding mips [drop, n) of `src`,
// copied GPU-side this frame; `avoidBlock` (or -1) is a pool block the new image
// must not land in. INVALID_TEXTURE when not possible. Caller rebinds + defer-destroys.
TextureHandle Renderer_DowngradeTextureMips(TextureHandle src, uint32_t drop, int32_t avoidBlock);
// Tell the atlas tick (engine thread) whether the governor is shedding and how much.
void     Renderer_AtlasShedRequest(bool shedding, float shedMB);
void     Renderer_AtlasShedDemand(bool byDemand);   /* [ATLAS-P2b] witness: the request is armed by texture demand */
void     Renderer_AtlasLoadState(bool overBudget, uint64_t frame);   /* [ATLAS-1b(b)] unbind-hold inputs */
bool     Renderer_AtlasShedding();   // [M6g] the governor's shed signal, read by the decimator's residency policy
// ROUND 3: number of image-pool blocks that hold memory; keep-last-block latch;
// atlas shrink/recommit quiesce (~600 frames) after a clear.
uint32_t Renderer_ImagePoolBlockCount();
void     Renderer_ImagePoolKeepLastBlock(bool keep);
// ROUND 4: a block the compaction emptied takes no new allocation until it frees.
void     Renderer_ImagePoolSetDraining(int32_t block, bool draining);
void     Renderer_AtlasQuiesce();
// Device bytes the sparse vertex+index atlases currently hold (resident chunks).
float    Renderer_AtlasResidentMB();
// [GOV-DRIFT] (FIX12 Amendment 2 item 3b) what the driver bills both atlases: every chunk from its vkAllocateMemory to
// its vkFreeMemory, Binding chunks included (a plain, non-sparse atlas = its fixed capacity).
float    Renderer_AtlasAllocatedMB();
// [GOV-DRIFT] (item 3a) the engine VRAM cache's serial + refresh counters (renderer_types.h VramRefreshStats).
VramRefreshStats Renderer_GetVramRefreshStats();

// Atlas RELOCATION (2026-07-25 contiguity arc; consumer is the carve pass in
// mesh_cache.cpp — no FFI export). Queues a live DEVICE-atlas suballoc to be
// MOVED to another slot in the same atlas, preserving the geometry, instead of
// demoting it (which costs a refetch and cannot touch a drawn mesh at all).
// The BufferHandle is unchanged — only the internal atlasOffset moves — so the
// draw build picks the new position up on its next rebuild.
// Thread-safe enqueue; execution is render-thread, inside
// ResourceManager::processPendingAtlasCopies.
// avoidStart/avoidEnd reject a destination inside that byte range (pass 0,0 for
// no constraint) — needed when vacating a window so the allocator cannot hand
// back a hole inside the very window being cleared.
void     Renderer_AtlasEnqueueRelocate(BufferHandle handle,
                                       uint32_t avoidStart, uint32_t avoidEnd);
// 1 when relocation is armed (default), 0 under OPENGIRL_ATLAS_RELOCATE=0. The
// carve consults this to choose relocate-vs-demote, so the opt-out restores the
// exact pre-relocation behaviour instead of silently disabling the carve.
int32_t  Renderer_AtlasRelocateEnabled(void);

// ROUND 5 [ATLAS-COMPACT] idle sparse-atlas compaction (2026-09-14). The engine tick
// (PIN_ENGINE) publishes the byte window of the emptiest resident sparse chunk; the
// mesh-cache pass (PIN_RENDER) owns the live-mesh registry and is the only thing that
// can say which handles sit in it. Take returns 1 with [outLo,outHi) and the byte
// budget for this pass; Done reports what was handed to the relocation queue and
// hands the pass back to the engine tick, which closes it once the queue drains.
// Take must be followed by exactly one Done.
int32_t  Renderer_AtlasCompactTake(uint32_t which, uint32_t* outLo, uint32_t* outHi,
                                   uint32_t* outBudgetBytes);
void     Renderer_AtlasCompactDone(uint32_t which, uint32_t enqueued,
                                   uint64_t enqueuedBytes);

// VRAM residency arc (P0): fast synchronous texture-byte counter (the live loop
// sensor — booked on every upload/demote/evict, no driver-heap lag) + in-frustum
// completeness snapshot (total stamped vs resident-with-GPU-handle).
uint64_t Renderer_GetLiveTextureSizeBytes();
int32_t  Renderer_GetTextureDeviceFrac(float* outUsedFrac, float* outReleaseFrac);   // [SENSOR-TRUTH] F2
void     Renderer_GetTextureResidency(uint32_t* outInFrustumTotal,
                                      uint32_t* outInFrustumResident);

// V1-f GPU-span integrity (board 2026-08-10  4.1 row V1-f, bar P7). Standalone,
// not a FrameStats_C field: that struct's 200-byte layout is hand-mirrored in
// Haskell and must not move. See renderer_c_api.h for the field semantics.
void     Renderer_GetGpuSpanIntegrity(uint32_t* frameSubmits, uint32_t* auxSubmits,
                                      double* gpuBubbleMs, double* gpuShadowRawMs);

// [VOLUMETRIC V1 2026-10-03] GPU ms of the volumetric-beams pass. Standalone for the
// same reason as the getter above (FrameStats_C's 200-byte layout must not move).
// 0 when the pass is off; -1 (GPU_TS_NA) when on but unavailable that frame.
void     Renderer_GetGpuVolumetricMs(double* volumetricMs);
void     Renderer_GetGbufSpanCounts(double* stIdx, double* stDraws, double* skIdx, double* skDraws);  // [GBSPAN]

// [FSPAN] 2026-08-11. The gpFenceMs bracket wraps all of rendererPrepareFrame, inside
// which three distinct blocking mechanisms wear one name. These are the per-mechanism
// spans; they tile to the bracket. CURRENT-frame values (see VulkanEngine::getFenceSpans).
void     Renderer_GetFenceSpans(double* handoffMs, double* fenceOnlyMs,
                                double* atlasDrainMs, double* prepOtherMs);

// [JOINWAIT] 2026-10-30. Render-thread wait for the engine body since the last call, all
// join sites summed; read-and-reset. See VulkanEngine::takeJoinWaitMs.
void     Renderer_TakeJoinWaitMs(double* joinWaitMs);

// [BODYVIEW] 2026-11-01. The engine body behind joinWaitMs, split six ways, summed over the
// bodies joined since the last call; read-and-reset. See VulkanEngine::takeBodyView.
void     Renderer_TakeBodyView(double* bodyMs, double* bodyBuildMs, double* wakeMs,
                               double* doneWakeMs, double* bodyMcyc, double* bodyCpuMs);

// [SUBMITLAT] 2026-08-11 (STALL348 Phase 2, instrument A). Splits the frame fence wait
// into pre-execution / execution / post-execution against a VK_EXT_calibrated_timestamps
// anchor, so the claimed ~348 ms between vkQueueSubmit returning and the GPU starting the
// command buffer is measured rather than inferred. Standalone, not FrameStats_C fields
// (that struct's layout is hand-mirrored in Haskell and must not move). -1.0 in every
// field == instrument unavailable. See renderer_c_api.h for the per-field semantics.
void     Renderer_GetSubmitLatency(double* preMs, double* execMs, double* postMs,
                                   double* cpuToFenceMs, double* maxDevMs,
                                   double* qpcFrameMs);

// [PROV] host topology + achieved scene-render extent. The outSwap field name
// is historical and retained for artifact compatibility.
// Provenance only: read ONCE when the perf CSV is opened, never on the frame path.
//
// outPhysical forwards job_physical_core_count() -- the EXISTING single source of truth
// already feeding the [BMAP] core denominator (thread_ledger.cpp) and the [JOBSYS] budget
// line (job_system.cpp). job_system.h states in-source why a second local copy of that
// topology query is forbidden; this is a reader, not a second derivation. 0 means the
// Win32 topology API was unavailable and is reported as 0 -- never faked.
//
// outSwapW/H are the LIVE achieved render extent, so a leg's GPU columns carry
// the pixel count they were measured at. 0x0 before the engine exists.
void     Renderer_GetHostTopology(uint32_t* outLogical, uint32_t* outPhysical,
                                  uint32_t* outSwapW, uint32_t* outSwapH);
void     Renderer_GetPresentExtent(uint32_t* outPresentW, uint32_t* outPresentH);

// C3 POOL-SIZING (2026-08-13). Forwards job_system.h's PoolSizing to the Haskell side so
// its three worker pools and the GHC capability count derive from the SAME authority as
// the five engine pools. Field order and the length-check contract: renderer_c_api.h.
// Returns the number of fields the engine HAS, so a short read is detectable rather than
// silently truncating. Valid before the engine exists.
uint32_t Renderer_GetPoolSizing(uint32_t* out, uint32_t n);

// C3 — [POOLSIZE-AUDIT-ENG]. Intent vs live readback, all five engine rows. Idempotent.
void     Renderer_PoolSizingAudit(void);

// VRAM auto-scale provenance (2026-08-12). What the card reported and what was derived
// from it. Until this rung, no artifact this project produces recorded the atlas size a
// leg ran with — which was harmless only while that size was the same constant on every
// machine. It is now per-device, so a leg without it is not comparable to one with it.
// outFlags bits: 0x1 auto, 0x2 forced(diagnostic), 0x4 ceil, 0x8 floor, 0x10 safe-clamp,
// 0x20 VK_EXT_memory_budget. Forwarded from vramscale::get(); never re-derived.
// 0x40 [ATLAS-SMALL] the small-card atlas class (ResourceManager::atlasSmallClass, set at atlas init).
void     Renderer_GetVramScale(uint32_t* outTotalMB, uint32_t* outBudgetMB,
                               uint32_t* outVertexAtlasMB, uint32_t* outIndexAtlasMB,
                               uint32_t* outFlags);

// Texture management (M7a)
TextureHandle  Renderer_CreateTexture(uint32_t width, uint32_t height, const void* rgbaPixels);
// UI-drawn textures (TP-screen logo, anything shown via ImGui::Image): stored
// UNORM so the sRGB-encoded pixels pass through the UNORM overlay pass
// unchanged. World textures stay SRGB via Renderer_CreateTexture.
TextureHandle  Renderer_CreateTextureUI(uint32_t width, uint32_t height, const void* rgbaPixels);
void           Renderer_DestroyTexture(TextureHandle handle, bool gpuIdle = false);

// P6a: Extended texture creation (1-4 component input, optional Y-flip, RGB->RGBA padding)
TextureHandle  Renderer_CreateTextureEx(uint32_t width, uint32_t height,
                                        const void* pixels, uint32_t components, bool flipY);

// Batched extended texture creation (1 GPU stall per batch instead of 3N)
struct TextureExBatchItem {
    uint32_t width, height, components;
    const void* pixels;
    bool flipY;
    // off-thread texconv: when true, pixels are ALREADY RGBA+dilated (done on the
    // decode worker via ResourceManager::convertAndDilateToRGBA), so
    // createTextureExBatch skips the per-pixel convert + dilate on the render thread.
    bool preConverted = false;
    /* TAM T2 (bake decoded-cache). bc7Blocks non-null ⇒ the payload is already
     * GPU-ready BC7 blocks read from cache/textures_bc7/, so no decode and no
     * encode run for this item and `pixels` is ignored. bakeUuid non-null ⇒ this
     * item is an avatar bake, whose freshly encoded blocks get teed to disk.
     * NOTE these must be mirrored into ResourceManager::TextureExBatchItem by
     * the field-by-field bridge in Renderer_CreateTextureExBatch — the two
     * structs are NOT layout-shared despite the comment there calling them
     * "identical layout", and a field added to only one of them is silently
     * dropped rather than caught by the compiler. */
    const void* bc7Blocks     = nullptr;
    uint32_t    bc7BlockBytes = 0;
    uint32_t    bc7MipLevels  = 0;
    bool        allSizes      = false;   // every smaller copy down to one point, so not packed (TextureManager::demandNumericRole)
    const uint8_t* bakeUuid   = nullptr;
    int32_t     bakeDiscardLevel = 0;
};
void Renderer_CreateTextureExBatch(const TextureExBatchItem* items, uint32_t count,
                                   TextureHandle* outHandles);
// Native-only companion pointer lane; existing API structure/export layout unchanged.
// Explicit native managed-demand entry; existing batch ABI/layout remains unchanged.
void Renderer_CreateTextureDemandBatch(const TextureExBatchItem* items,uint32_t count,TextureHandle* outHandles,const void* const* linearPixels,const uint8_t* dataCompanions,const uint8_t* const* roleUUIDs);
void Renderer_CreateTextureRolesBatch(const TextureExBatchItem* items,uint32_t count,TextureHandle* outHandles,const void* const* linearPixels);

// Synchronous batch texture creation — ONE GPU stall for N textures.
// Used for font textures during UI bridge frame where deferred path unavailable.
struct TextureBatchSyncItem {
    uint32_t width, height;
    const void* rgbaPixels;  // must be RGBA (4 bytes/pixel)
};
void Renderer_CreateTextureBatchSync(const TextureBatchSyncItem* items, uint32_t count,
                                     TextureHandle* outHandles);

// P12e-perf: Deferred font texture batch — CPU-only prep, GPU copies piggyback on scene cmd buffer.
// Eliminates 1-11 second vkWaitForFences stalls from separate GPU submissions.
void Renderer_PrepareFontTextureBatch(const TextureBatchSyncItem* items, uint32_t count,
                                       TextureHandle* outHandles);

// Material management
// legacyFaceSign: [LEGACY-FACE-SIGN] s of a single-sided legacy prim face (draw builder only; default 0).
MaterialHandle Renderer_CreateMaterial(const MaterialParams& params, float legacyFaceSign = 0.0f);
// Copies params and enqueues a FIFO operation for the engine thread. It becomes
// visible in the frame whose retired slot next drains the operation queue.
void           Renderer_UpdateMaterial(MaterialHandle handle, const MaterialParams& params);
void           Renderer_DestroyMaterial(MaterialHandle handle, bool gpuIdle = false);

// Frame submission
// S25: PrepareFrame waits the GPU fence, selects the ResourceManager frame slot,
// and drains caller material operations queued so far. Operations enqueued later
// in a depth-1 frame are drained by endFrameBody before command recording.
void Renderer_PrepareFrame();
// D1 I-1 (2026-08-13): `site` is the [ENGTHR-BARRIER] attribution label. It defaulted to
// the function's own name, which meant all four anim_solve.cpp callers reported the same
// string — and that one string is 31.8% of the measured barrier-deadline mass, spanning a
// once-at-boot skeleton register and the per-frame palette-solve driver. Attribution that
// cannot tell those apart cannot adjudicate them. Pass a distinct literal at every call
// site. See _D1_BARRIER_LEDGER_2026-08-13.md §2.16.
void Renderer_CallerMutationBarrier(const char* site = nullptr);
// Live engine-thread depth: 0 inline, 1 same-frame join, 2 overlap (0 with no engine). It can
// drop 2 -> 1 at runtime (vk_engine.cpp demotion). FB1S hands records over only at depth 2.
int Renderer_EngineThreadDepth();
// I-FB1: OBSERVATIONAL arrival stamp at a writer of the skinned build's read set. Takes no
// handoff and changes no behaviour. Prices FB1's real deadline. See renderer_api.cpp.
void Renderer_NoteEarliestJoinCandidate(const char* site);
void Renderer_BeginFrame();
// [TEXANIM] per-face animated material copies (draw_builder texanim runtime). ReadBase/CreateCopy are callable
// from any build thread (resource-locked); RefreshCopy/WriteUV are owner-thread only, inside the frame hook.
struct TexAnimBaseInfo { TextureTransform uv[4]; bool khr[4]; bool pbr; uint64_t publishSerial; };
bool Renderer_TexAnimReadBase(MaterialHandle base, TexAnimBaseInfo* out);
MaterialHandle Renderer_TexAnimCreateCopy(MaterialHandle base, const TextureTransform uv[4]);
bool Renderer_TexAnimRefreshCopy(MaterialHandle copy, MaterialHandle base, const TextureTransform uv[4]);
bool Renderer_TexAnimWriteUV(MaterialHandle copy, const TextureTransform uv[4]);
int Renderer_TexAnimCurrentSlot();   // -1 without an engine
void Renderer_ClearDraws();  // P12e: Explicit draw list clear (call before submitting new draws)
void Renderer_EndFrame();

// P11 Step 5: Split frame — record scene commands but defer submit.
// Call Renderer_RecordScene() instead of Renderer_EndFrame(), then let the viewer
// run render_ui() (which the bridge captures), then call Renderer_SubmitAndPresent()
// to record the UI render pass + submit + present.
void Renderer_RecordScene();
void Renderer_SubmitAndPresent();

// P11 Step 5: Get UIRenderer pointer (for bridge init — cast to void*)
void* Renderer_GetUIRenderer();
void Renderer_SubmitDraws(const DrawCommand* commands, uint32_t count);
// Native-only A1 compact source handoff; false leaves ordinary rendering unchanged.
bool Renderer_HasCurrentShadowSource(uint64_t scene,uint64_t transform,uint64_t pose,float object,float avatar);
bool Renderer_StageShadowSourcePacket(ShadowSourcePacket&& packet);
// v2 Phase 2A Pivot B (2026-05-13): parallel hash array variant. DrawCommand stays 128 bytes;
// hashes flow via a separate per-draw parallel array indexed identically to `commands`.
void Renderer_SubmitDrawsWithHashes(const DrawCommand* commands, const uint32_t* hashes, uint32_t count);
void Renderer_SetCamera(const CameraParams& camera);
void Renderer_SetEnvironment(const EnvironmentParams& env);

// P6a: Camera from raw matrices (viewer integration — avoids recomputing from params)
void Renderer_SetCameraMatrices(const float view[16], const float proj[16], const float pos[3]);

// Terrain distance cull (yeuph 2026-06-18): live gsDrawDistance pushed from Haskell per frame.
void Renderer_SetTerrainDrawDistance(float meters);

// [INDOOR] GAP row e: indoor box volumes (renderer_c_api.h renderer_set_indoor_boxes).
void Renderer_SetIndoorBoxes(uint32_t count, const float* boxes, float kSky, float kHemi);

// SHADOW-QUALITY SLIDER (2026-08-04): set the shadow map edge in texels. Accepts
// 1024|2048|4096|8192; 8192 is clamped down if the device cannot back it. Applies
// LIVE (no restart). A request equal to the current size is a cheap no-op, so this
// is safe to call unconditionally from a slider handler.
void Renderer_SetShadowQuality(uint32_t sizeTexels);
void Renderer_SetWaterQuality(uint32_t quality);   // 1 = Standard, 2 = High
uint32_t Renderer_GetWaterQuality(void);           // what is really drawn

// [SHADOWS-OFF] (2026-11-18) user setting: nonzero = no shadow casters drawn (the maps are cleared once to
// fully lit), zero = shadows on (the default). Applies LIVE; an unchanged request is a no-op.
void Renderer_SetShadowsOff(int32_t off);

// Current effective shadow map edge in texels (so the GUI can show the truth at
// startup rather than clobbering an env-seeded value).
uint32_t Renderer_GetShadowQuality(void);

// ADVANCED GRAPHICS > SHADOWS (2026-09-14, owner ruling): live shadow CASTER
// distances in metres, avatars and objects separately. Zero means follow the
// active draw distance; positive values are explicit manual overrides.
void Renderer_SetShadowCasterDistance(float avatarMeters, float objectMeters);
// Render-thread read after the existing graphics setter; no Haskell ABI change.
void Renderer_GetEffectiveShadowCasterDistances(float* avatarMeters, float* objectMeters);

// M80 persisted render resolution. targetHeight is 0 (Native), 1440, or 1080.
// The request is queued into the existing render-thread recreation boundary.
void Renderer_SetRenderResolution(uint32_t targetHeight);
// HWND owner/render thread only. Queues the existing swapchain resize path.
bool Renderer_SetWindowed(bool windowed);
bool Renderer_IsWindowed();

// P10D: Get current camera state (for diagnostic transform chain)
void Renderer_GetCamera(float outView[16], float outProj[16], float outPos[3]);

// Window events
void Renderer_NotifyResize(uint32_t width, uint32_t height);

// ImGui debug overlay (M8)
void       Renderer_ToggleImGui();
bool       Renderer_IsImGuiEnabled();
void       Renderer_SetImGuiEnabled(bool enabled);   // GUI-6 fix: the Panels checkbox writes F1's flag
void       Renderer_SetHasExternalUI(bool v);
FrameStats Renderer_GetFrameStats();

// Multi-light support (P3)
void Renderer_SetLights(const LightData* lights, uint32_t count);

// Bloom post-processing (M9)
void          Renderer_SetBloomSettings(const BloomSettings& settings);
BloomSettings Renderer_GetBloomSettings();

// Exposure control (P11)
void  Renderer_SetExposure(float exposure);
float Renderer_GetExposure();

// Skinned mesh submission (P5b)
void Renderer_SubmitSkinnedDraws(const SkinnedDrawCommand* commands, uint32_t count);
// v2 Phase 2A Pivot B: parallel hash array variant for skinned draws.
void Renderer_SubmitSkinnedDrawsWithHashes(const SkinnedDrawCommand* commands, const uint32_t* hashes, uint32_t count);

// Terrain draw submission (P5c)
void Renderer_SubmitTerrainDraws(const DrawCommand* commands, uint32_t count);

// Terrain system access (P5c)
void Renderer_LoadTerrainHeightmap(const float* data, uint32_t gridsPerEdge);
void Renderer_SetTerrainTextures(TextureHandle layer0, TextureHandle layer1,
                                  TextureHandle layer2, TextureHandle layer3);
void Renderer_SetTerrainParams(float startHeight, float heightRange, float detailScale);
void Renderer_SetTerrainOrigin(float x, float y, float z);
// [SL-GROUND] corners in message order 00, 01, 10, 11; globalX / globalY = the region's place in metres.
void Renderer_SetTerrainGroundMix(const float start[4], const float range[4], uint32_t globalX, uint32_t globalY);
void Renderer_UpdateTerrainLOD(const float cameraPos[3]);
const DrawCommand* Renderer_GetTerrainDrawCommands(uint32_t* outCount);

// P7a: EEP Sky parameters (cite: INT-ENV-001)
void Renderer_SetSkyParams(const SkyParams& sky);

// P12A-6: Get last-set sky params (for diagnostic access after shim_sky removal)
const SkyParams& Renderer_GetLastSkyParams();

// P7d: Water parameters (cite: INT-ENV-001)
void Renderer_SetWaterParams(const WaterParams& water);

// P7d: Water draw submission
void Renderer_SubmitWaterDraws(const DrawCommand* commands, uint32_t count);

// P-HUD: HUD attachment draw submission (orthographic overlay)
void Renderer_SubmitHudDraws(const DrawCommand* commands, uint32_t count);
void Renderer_SetHudCamera(const float view[16], const float proj[16], const float pos[3]);
void Renderer_SkipHudRebuild();
void Renderer_InvalidateHudCache();
void Renderer_SkipSceneRebuild();
void Renderer_SkipOverlayRebuild();

// GPU-driven Phase 1: Surgical transform SSBO updates
void Renderer_UpdateTransform(uint32_t transformIndex, const float modelMatrix[16]);
void Renderer_UpdateTransformsBatch(const uint32_t* indices, const float* matrices, uint32_t count);
uint32_t Renderer_GetDrawTransformMap(uint32_t* outIndices, uint32_t maxCount);

// GPU-driven Phase 2: GPU frustum culling
void Renderer_SetGpuCullingEnabled(bool enabled);
uint32_t Renderer_GetGpuCullVisibleCount();

// NVJ-DELETE r2: selected VkPhysicalDevice vendorID (0x10DE = NVIDIA); 0 before init.
uint32_t Renderer_GetGpuVendorId();

// P8a-2: Resource statistics
ResourceStats Renderer_GetResourceStats();

// P10E: CPU timing from viewer side (shim begin/submit/end)
void Renderer_SetCpuTiming(float shimBeginMs, float submitMs, float shimEndMs,
                           float viewerLoopMs = 0.0f, float wallClockMs = 0.0f,
                           uint32_t viewerDrawCount = 0);

// Display() sub-phase timing from viewer side
void Renderer_SetDisplayTimings(float geomUpdateMs, float updateCullMs,
                                 float stateSortMs, float imageUpdateMs);

// P12e-perf: Display() geometry sub-phase breakdown
void Renderer_SetDisplayGeomSubTimings(float createObjMs, float partitionQMs,
                                        float updateGeomMs, float rebuildPoolsMs);

// P12e-perf: idle() fast path sub-phase breakdown
void Renderer_SetIdleSubTimings(float coroutineMs, float networkMs, float updateUIMs,
                                 float objectUpdateMs, float pipelineMoveMs,
                                 float terrainMs, float otherMs);

// P12e-perf: Draw extraction sub-phase breakdown
void Renderer_SetDrawExtractionSubTimings(float passCollectMs, float jointInitMs,
                                           float submitDrawMs, float jointFixupMs,
                                           float engineSubmitMs, float recordSceneMs,
                                           uint32_t opaqueDraws, uint32_t transparentDraws,
                                           uint32_t skinnedOpaqueDraws, uint32_t skinnedTransDraws,
                                           uint32_t riggedInitCount);

// P12e-perf: Begin-frame sub-phase timing (vrf.begin breakdown)
void Renderer_SetBeginFrameSubTimings(float prepareMs, float texUploadMs,
                                       float matResolveMs, float evictionMs, float diagMs);

// Oracle: G-buffer readback to PPM files
void Renderer_CaptureGBuffer(const char* outputDir);

// β residue picture: single-image readback (G-buffer albedo) to PPM file
void Renderer_CaptureScreenshot(const char* path);

// Read world position from G-buffer at screen pixel
void Renderer_ReadWorldPosition(int x, int y, float* outXYZ);

// Read depth value at screen pixel (D32_SFLOAT, reversed-Z: 0=far, 1=near)
float Renderer_ReadDepthAt(int x, int y);

/* 2026-09-13 (name-tag occlusion): reversed-Z depth of the Hi-Z CPU readback
 * pyramid's 2x2 tile centred on an NDC position. Pure CPU read of memory the
 * frame already produced — no submit, no fence, no map. -1.0f = no data (the
 * caller must then treat the point as NOT occluded). Unlike Renderer_ReadDepthAt
 * this is safe to call once per visible avatar per frame. */
float Renderer_HiZDepthAtNDC(float ndcX, float ndcY);

// v2 Phase 2A.3: set hover-mesh hash for composite outline pass. The composite
// fragment shader compares each pixel's mesh-UUID hash (R32_UINT G-buffer slot 4)
// against this value and outputs gold (1, 0.84, 0) at silhouette edges. enable=0
// disables the outline branch entirely (zero per-pixel cost).
void Renderer_SetHoverHash(uint32_t hash, uint32_t enable);

// 2026-09-13: the remaining mesh hashes of the hovered thing (an avatar's own hash
// plus every mesh it owns, at any nesting depth). The composite pass outlines the
// union's outer silhouette, so interior seams between the body and what it wears do
// not draw an edge. Pass (nullptr, 0) to go back to single-mesh; Renderer_SetHoverHash
// already does that, so this must be called after it, not before.
// MUST be ASCENDING AND UNIQUE — the outline pass binary-searches it. At most 1024
// entries are kept, which is enough for everything a fully attached avatar owns.
void Renderer_SetHoverHashSet(const uint32_t* hashes, uint32_t count);

// v2 Phase 2A.4: hover-pixel atomic counter access for the verification harness.
// The composite fragment shader does atomicAdd(counter, 1) per gold-outline pixel
// written (helper invocations excluded for AMD/NVIDIA parity). Reset is a host
// write through the host-coherent SSBO mapping; Get is a host read. Caller is
// responsible for ensuring frame-completion (vkDeviceWaitIdle) before reading.
void     Renderer_ResetHoverPixelCount(void);
uint32_t Renderer_GetHoverPixelCount(void);

// v2 Phase 2A.4: enumerate "visible" meshes from CPU-side draw-list bookkeeping
// (post-submit, pre-cull-by-sortAndBatchDrawList). Returns up to maxCount entries
// via outHashes (uint32_t per draw) + outScreenAreas (float NDC-space area per
// draw, approximated from worldRadius and camera projection). outCount receives
// the number of entries actually written. Hashes come from the same parallel
// arrays (_opaqueDrawHashes etc) that feed uuidHashSSBO. Zero-hash entries are
// skipped.
//
// **DIAGNOSTIC-ONLY** as of polish-pass: the production harness path uses
// `Renderer_SampleMeshHashAt` (direct G-buffer readback) instead — bookkeeping-
// side enumeration includes occluded / late-cull-discarded meshes whose hash
// never lands in the rendered meshHashTex, producing apparent false-positives
// from the harness's perspective. See
// `<repo>/memory/feedback_visibility_ask_the_renderer.md` for the methodology.
// API retained for future diagnostic / instrumentation use; do not use for
// hover-target selection in production code.
void Renderer_GetVisibleMeshHashes(uint32_t* outHashes, float* outScreenAreas,
                                    uint32_t* outCount, uint32_t maxCount);

// v2 Phase 2A.4: cumulative engine frame counter for harness frame-delta sanity.
uint64_t Renderer_GetEngineFrameCount(void);

// v2 Phase 2A.4: sample mesh-hash G-buffer at one screen pixel. Returns the
// uint32_t hash written by the gbuffer fragment shader at that pixel, or 0
// if the pixel is outside the swapchain or the gbuffer doesn't have a hash
// at that location (e.g., sky / no-geometry).
uint32_t Renderer_SampleMeshHashAt(int x, int y);

// Geometry-oracle (M2 opengirl-side hook for the Firestorm-replay-oracle arc):
// Readback the full G-buffer position image + mesh-hash image into
// caller-provided host buffers, for downstream per-mesh-hash filtering.
//
// On success:
//   *outWidth, *outHeight   set to current swapchain extent.
//   posOut[i*3+0..2]        XYZ world-space position from gbufPositionImage
//                           (RGBA16F expanded to float32, alpha discarded).
//                           Pixels not covered by any mesh have all-zeros.
//   hashOut[i]              uint32_t mesh hash from gbufMeshHashImage
//                           (R32_UINT). 0 = sky / no-geometry.
//
// Caller allocates:
//   posOut  >= width * height * sizeof(float) * 3
//   hashOut >= width * height * sizeof(uint32_t)
// Recommended: allocate after a "probe" call with posOut=hashOut=nullptr to
// learn width/height first; or assume worst-case 4K = 33.2 MB pos + 33.2 MB hash.
//
// Returns 0 on success, non-zero on error. M2-B STUB returns 0 with
// outWidth=outHeight=0 (engine readback is M2-C scope).
//
// Cost (M2-C): ~30-100 MB synchronous host transfer per call. NOT free.
// Caller MUST rate-limit (oracle-trigger only, never per-frame).
int Renderer_ReadbackGBufferPositionHash(float* posOut, uint32_t* hashOut,
                                          int* outWidth, int* outHeight);

// Particle system (GPU compute simulation + billboard rendering)
struct ParticleSourceParams;  // defined in particle_system.h
uint32_t Renderer_CreateParticleSource(const ParticleSourceParams& params);
void Renderer_UpdateParticleSource(uint32_t handle, const ParticleSourceParams& params);
void Renderer_DestroyParticleSource(uint32_t handle);
uint32_t Renderer_GetActiveParticleCount();
uint32_t Renderer_GetParticleSourceCount();
bool Renderer_SetCloudParticleTexture(TextureHandle handle);
void Renderer_SyncCloudParticleSources(const uint8_t* uuids, const float* positions, uint32_t count);

// Validation layer error tracking (for integration tests)
uint32_t Renderer_GetValidationErrorCount();
void Renderer_ResetValidationErrorCount();

// ---- Phase 12A-3: Engine-owned texture pipeline ----
// Thread-safe texture upload queue.
// distSq: camera-relative squared distance hint for upload-ordering priority
//         (lower = uploaded sooner; pass INFINITY when unknown / cold-load).
// inFrustum: session-37 axis-2 — set true when owning object intersects camera
//          frustum at queue time, false otherwise. Engine accumulates per-frame
//          counters split by this flag, surfaced via FrameStats_C.
bool Renderer_QueueTextureUpload(const uint8_t uuid[16], const uint8_t* data,
                                  uint32_t width, uint32_t height,
                                  uint32_t components, int32_t discardLevel,
                                  float distSq, bool inFrustum, bool allowDowngrade);

// Same call, but reports WHY it declined instead of collapsing five outcomes
// onto `false`. Returns one of the RENDERER_TEXUP_* wire codes declared in
// renderer_c_api.h -- deliberately a plain uint8_t rather than
// TextureManager::UploadResult, so the C boundary does not have to see the
// TextureManager header. See TextureManager::UploadResult for why the
// distinction is load-bearing (the resolution-skip class is a NORMAL outcome;
// treating it as failure is the white-bodies bug).
// TAM T2: `isBake` marks the 5-component avatar-bake class -- the only class
// whose GPU-encoded BC7 blocks are teed to the decoded-form disk cache. Defaulted
// so every pre-existing caller is unchanged; the decode lanes pass it explicitly.
uint8_t Renderer_QueueTextureUploadEx(const uint8_t uuid[16], const uint8_t* data,
                                       uint32_t width, uint32_t height,
                                       uint32_t components, int32_t discardLevel,
                                       float distSq, bool inFrustum, bool allowDowngrade,
                                       bool isBake = false);

// TAM T2 cache-hit twin: the payload is already GPU-ready BC7 blocks read from
// cache/textures_bc7/, so neither a decode nor an encode runs for it. Returns a
// RENDERER_TEXUP_* code on the same contract as the Ex form above.
uint8_t Renderer_QueueTextureUploadBC7(const uint8_t uuid[16], const uint8_t* blocks,
                                       uint32_t blockBytes, uint32_t width, uint32_t height,
                                       uint32_t mipLevels, int32_t discardLevel,
                                       float distSq, bool inFrustum);

// Session-37 Phase A axis-2: read-and-reset the texture-upload frustum counters.
// Each call exchanges the underlying atomic counters with 0, so successive
// callers see only the delta since the previous read. Per-frame consumer is
// renderer_get_frame_stats(); avoid calling from other sites or numbers split.
void Renderer_ConsumeTextureFrustumCounters(uint32_t* queuedInFrustum,
                                             uint32_t* queuedOutOfFrustum,
                                             uint32_t* completedInFrustum,
                                             uint32_t* completedOutOfFrustum);

// UUID-to-handle lookup (returns INVALID_TEXTURE if not uploaded)
TextureHandle Renderer_LookupTexture(const uint8_t uuid[16]);
void Renderer_CreditTextureLookup(bool resident, uint32_t additionalCount);
uint64_t Renderer_TextureLookupFrameNumber();
// FOLIAGE-ALPHA: LL analyzeAlpha verdict for a texture (soft alpha -> forward blend).
bool Renderer_TextureIsSoftAlpha(const uint8_t uuid[16]);
// FOLIAGE-ALPHA: drain UUIDs whose soft-alpha verdict flipped on a later refinement level.
uint32_t Renderer_DrainSoftAlphaFlips(uint8_t* out, uint32_t maxCount);
// [AMCENSUS] alpha-content profile for the auto-alpha-mask eligibility census. 0 = no
// profile (UNKNOWN); else 0x1000000 | (hasAlphaChan<<16) | (zeroPct<<8) | extremesPct.
uint32_t Renderer_TextureAlphaProfile(const uint8_t uuid[16]);
/* [ALPHACULL] RUNG D2: exact whole-plane max texel alpha. 0 = UNKNOWN (draw it);
 * otherwise 0x100 | maxAlpha. Published only from a FULL-RESOLUTION decode. */
uint32_t Renderer_TextureAlphaMax(const uint8_t uuid[16]);
/* [OPAQUEPROOF] 1 = proven alpha 1 everywhere (never revoked); 2 = census-only downscaled
 * all-255, NOT a proof; 0 = neither. */
uint32_t Renderer_TextureOpaqueProof(const uint8_t uuid[16]);
// FOLIAGE-REPEAT: record/query a texture's max |TE repeat| across emitted faces.
void  Renderer_TextureNoteRepeat(const uint8_t uuid[16], float repeat);
float Renderer_TextureMaxRepeat(const uint8_t uuid[16]);
uint32_t Renderer_SnapshotMaxRepeats(uint8_t* out, uint32_t maxOut);
// EVICTION-TEST (yeuph 2026-06-27): hard-pin a resident texture (evictLRU skips pins).
void Renderer_PinTexture(TextureHandle handle);
void Renderer_PinWaterTexture(const uint8_t uuid[16], bool on);
void Renderer_SetHudPinnedTextures(const uint8_t* uuids, uint32_t count);   // [HUDPIN]

// Record the currently-visible texture set (frustum-aware eviction). Always
// tracks last-visible frame for the objective eviction diagnostic; when
// protect=true also refreshes the LRU stamp so on-screen textures aren't
// evicted under VRAM pressure. uuids = count*16 contiguous bytes.
void Renderer_StampVisibleTextures(const uint8_t* uuids, uint32_t count, bool protect);
// [BLURFIX] (lane B 2026-10-01): the governor's own mip drops reach the refit pass; current texture distances reach the shed.
uint32_t Renderer_DrainTextureDiscardEvents(uint8_t* uuidsOut, uint8_t* levelsOut, uint32_t cap);
void Renderer_UpdateTextureDistances(const uint8_t* uuids, const float* distSq, uint32_t count);

// Deferred destruction by UUID (3-frame delay)
void Renderer_DestroyTextureByUUID(const uint8_t uuid[16]);

// Process pending upload queue (call once per frame, returns upload count)
// Also processes deferred texture destroys.
uint32_t Renderer_ProcessTextureQueue(uint32_t maxCount = 0);

// CPU-FPS draw-cache arc (Stage 1): drain the dedicated in-frustum completed-
// upload counter for the draw-cache gate. Separate consumer from the PerfTrace
// frustum counters above (do not share — each exchange-resets to 0).
uint32_t Renderer_ConsumeDrawGateVisibleUploads();

// Clear all textures (call on TP to free VRAM)
void Renderer_TextureClearAll();

// Stats
uint32_t Renderer_GetTextureUUIDCount();
uint32_t Renderer_GetTextureResolution(const uint8_t uuid[16]);
uint32_t Renderer_GetPendingTextureUploadCount();
// [UPLGATE row 69] pending-upload backlog host bytes (one relaxed atomic load, no lock) and the reject cap.
uint64_t Renderer_GetPendingTextureUploadBytes();
uint64_t Renderer_GetPendingTextureUploadBytesCap();
// [BAKE-OVERCAP] row 69 v4: mark a uuid as a viewer-started avatar bake (cap + 64 MiB allowance), lock-free.
void     Renderer_MarkTextureBake(const uint8_t uuid[16]);
// [UPLREJECT-SRC] row 69 v4: rc-2 sources + backlog peak; writes up to n fields, returns the field count.
uint32_t Renderer_GetUploadRejectDiag(uint64_t* out, uint32_t n);

// C0 (cache-lineage migration): engine-authoritative texture resolved-state.
// GetTextureState returns 1 (UPLOADED) iff the uuid has a resident GPU handle in
// m_textureMap, else 0 (ABSENT). SnapshotResolvedTextures writes up to maxOut raw
// 16-byte UUIDs of the resident set into outBuf and returns the TOTAL resident
// count (>= written when truncated). These repoint the Haskell resolved-state
// readers directly onto the engine's authoritative UUID map (off the lagging
// tcEntries CEUploaded shadow).
uint8_t  Renderer_GetTextureState(const uint8_t uuid[16]);
uint32_t Renderer_SnapshotResolvedTextures(uint8_t* outBuf, uint32_t maxOut);

// C1 (cache-lineage migration): engine-owned worker-claim / in-flight set. The
// 8 fetch workers claim a UUID before fetch (TextureTryClaim returns 1 iff it was
// NOT already claimed = the de-dup) and release it at every terminal
// (TextureReleaseClaim). TextureClearClaims empties the set on TP. The render
// thread builds its publish-set by subtracting SnapshotInFlightTextures (the union
// of the claim set + pending uploads/downgrades) so it no longer reads the Haskell
// tcEntries CEDownloading shadow for the in-flight class.
uint8_t  Renderer_TextureTryClaim(const uint8_t uuid[16]);
void     Renderer_TextureReleaseClaim(const uint8_t uuid[16]);
void     Renderer_TextureClearClaims();
uint32_t Renderer_SnapshotInFlightTextures(uint8_t* outBuf, uint32_t maxOut);

// C1 review-fix (MAJOR 1): BULK resolution snapshot — one shared_lock over the whole
// m_textureResolution map (vs the per-uuid GetTextureResolution find()+lock the
// render-thread refit/gauge passes folded over the resident set). 20-byte records:
// uuid[16] + resolution(u32, width*height). Caller resizes+retries when total>maxOut.
uint32_t Renderer_SnapshotResolution(uint8_t* outBuf, uint32_t maxOut);

// C1 review-fix (MAJOR 2): BULK permanent-drop snapshot — raw 16-byte UUIDs the
// upload pipeline gave up on after MAX_UPLOAD_ATTEMPTS. The render publish-filter
// subtracts this (like resolved/in-flight) so a dropped uuid is NOT re-fetched/
// re-decoded forever. Cleared per-uuid on a later successful upload + wholesale on TP.
uint32_t Renderer_SnapshotPermanentlyDropped(uint8_t* outBuf, uint32_t maxOut);

// C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) set. The
// Haskell worker records a download/decode terminal failure (markFailed); the render
// thread reads the bulk snapshot as the failed-EXEMPTION (don't-show-untextured),
// replacing the retired tcEntries CEFailed map. DISTINCT from the permanent-drop set
// (the upload give-up, already a separate render-filter subtraction). Cleared on TP.
void     Renderer_TextureMarkFailed(const uint8_t uuid[16]);
uint32_t Renderer_SnapshotFailedTextures(uint8_t* outBuf, uint32_t maxOut);
void     Renderer_TextureClearFailed();

// Diagnostic callbacks (optional, for SL_DIAG builds)
void Renderer_SetTextureDiagCallbacks(const TextureDiagCallbacks& cb);

// Texture lookup stats (hits/misses/nullIds since last call, resets counters)
void Renderer_GetTextureLookupStats(uint32_t& hits, uint32_t& misses, uint32_t& nullIds);

// Phase 11 Step 4: Resolve TextureHandle to raw VkImageView handle (as uint64_t).
// Returns 0 if handle is invalid or texture not found. The caller (bridge) casts to VkImageView.
uint64_t Renderer_ResolveTextureView(TextureHandle handle);

// Make a texture a UI picture and return the id UI_DRAW_IMAGE draws it by: the handle itself (0 if it is no texture).
// Renderer_DestroyTexture ends the picture; an id kept too long draws nothing. See ui_pictures.h.
uint64_t Renderer_TextureToImGuiId(TextureHandle handle);
// The VkDescriptorSet (as uint64) to draw picture `id` with this frame, 0 = draw nothing. UI_DRAW_IMAGE only.
uint64_t Renderer_UiPictureSet(uint64_t id);

// Texture deferred destroy queue size (for profiling)
uint32_t Renderer_GetTextureDestroyQueueSize();

// Enqueues a rebind in FIFO order with Renderer_UpdateMaterial. The operation
// rewrites the retired current slot and defers other slots to their fence
// boundaries. The historical touched-material return is unavailable without
// blocking on engine work, so deferred requests return 0 (existing use is
// diagnostic only).
// Caller gates on OPENGIRL_TEX_EAGER_REBIND (default ON, =0 opts out).
uint32_t Renderer_RebindMaterialsForTexture(TextureHandle oldHandle, TextureHandle newHandle);
// [UAF-FIX] retire-gated destroy: unpublish a handle at its destroy request (vis: 2 = in
// frustum within 2 frames of the request, 1 = within 60, 0 = neither), and ask whether the
// GPU-completed stamp now covers its last recorded use. Render thread only.
void Renderer_MarkTextureRetiring(TextureHandle handle, uint32_t vis);
bool Renderer_TextureRetireReady(TextureHandle handle);

// Access to the texture manager's texture map size (for diagnostics)
uint32_t Renderer_GetTextureMapSize();

// Iterate all live textures (for diagnostics — callback receives UUID bytes and handle)
void Renderer_EnumerateTextures(void (*callback)(const uint8_t uuid[16], TextureHandle handle, void* userData),
                                 void* userData);

// ---- Phase 12A-4: Engine-owned VB pipeline ----

struct VBSetResult;     // defined in vb_manager.h
struct VBCacheEntry;    // defined in vb_manager.h
struct VBDiagCallbacks; // defined in vb_manager.h

// VB management (port from shimSetBuffer/shimDrawRange/shimDestroyBuffer)
bool Renderer_SetBuffer(uintptr_t vbPtr, uint32_t typeMask,
    const uint8_t* mappedData, const uint8_t* mappedIndices,
    const uint32_t offsets[15], uint32_t numVerts,
    uint32_t numIndices, uint32_t indicesStride,
    uint64_t generation, bool isSkinned, VBSetResult* outResult);

void Renderer_VBDestroyBuffer(uintptr_t vbPtr);
void Renderer_DeferDestroyBuffer(BufferHandle handle);
uint32_t Renderer_ProcessBufferEviction();
uint32_t Renderer_ProcessDeferredBufferDestroys();
uint32_t Renderer_GetVBCacheCount();
uint32_t Renderer_GetDeferredBufferDestroyQueueSize();

// Phase B trigger signal: monotonic count of atlas-suballocator full events
// (vertex + index combined). Haskell polls each frame; on increase, runs
// LRU eviction over the mesh cache to free oldest entries.
uint64_t Renderer_GetAtlasFullCount();

// Lookup a VB cache entry (returns nullptr if not found)
const VBCacheEntry* Renderer_LookupVBEntry(uintptr_t vbPtr);

// Set VB manager frame number
void Renderer_SetVBFrameNumber(uint64_t frame);

// VB diagnostic callbacks (optional, for SL_DIAG builds)
void Renderer_SetVBDiagCallbacks(const VBDiagCallbacks& cb);

// P12e: Global parallel mode flag for conditional mutex acquisition.
// When false (serial mode), all thread-safety mutexes in the rendering pipeline
// are skipped to avoid ~12ms/frame overhead from 11K+ unnecessary lock/unlock cycles.
// Set to true in llvulkanrender.cpp only during parallel geometry extraction dispatch,
// then cleared after merge is complete.
extern bool g_rendererParallelMode;

// ======================================================================
// New subsystem APIs (Phase 2 engine integration)
// ======================================================================

// SSAO
void Renderer_SetSSAOEnabled(bool enabled);
void Renderer_SetSSAOQuality(uint32_t quality);  // 0=low, 1=med, 2=high
void Renderer_SetGpuSkinSplit(bool enabled);     // OPENGIRL_GPU_SKIN_SPLIT (fill-path gate)
void Renderer_SetParallelMode(bool enabled);     // P0: sets g_rendererParallelMode (left false this brick)

// Particles
#include "particle_system.h"
uint32_t Renderer_CreateParticleSource(const ParticleSourceParams& params);
void Renderer_UpdateParticleSource(uint32_t handle, const ParticleSourceParams& params);
void Renderer_DestroyParticleSource(uint32_t handle);
uint32_t Renderer_GetActiveParticleCount();
uint32_t Renderer_GetParticleSourceCount();
bool Renderer_SetCloudParticleTexture(TextureHandle handle);
void Renderer_SyncCloudParticleSources(const uint8_t* uuids, const float* positions, uint32_t count);

// Portal effect
uint32_t Renderer_CreatePortal(float x, float y, float z, float dx, float dy, float dz);
void Renderer_UpdatePortal(uint32_t id, float deltaTime);
void Renderer_DestroyPortal(uint32_t id);
uint32_t Renderer_GetPortalState(uint32_t id);

// RT
bool Renderer_RTSupported();
void Renderer_SetRTShadowsEnabled(bool enabled);
void Renderer_SetRTReflectionsEnabled(bool enabled);
void Renderer_SetRTShadowQuality(uint32_t quality);
void Renderer_SetRTReflectionQuality(uint32_t quality);

// Upscale (FSR RCAS)
void Renderer_SetUpscaleEnabled(bool enabled);
void Renderer_SetUpscaleSharpness(float sharpness);

// ======================================================================
// Engine Scene Graph — persistent draw list management
// ======================================================================

// Add a single draw for an object (one face). Replaces if objectId exists.
bool Renderer_SceneAdd(uint32_t objectId, const DrawCommand* cmd);

// Add multiple faces for one object (batch).
bool Renderer_SceneAddMulti(uint32_t objectId, const DrawCommand* cmds, uint32_t count);

// A3 non-rigged retain (OPENGIRL_EOD_NRRETAIN): batch add WITH a picking hash AND
// a memcmp change-guard (only dirties the scene graph when the draws/hash changed,
// so per-frame re-adds of unchanged objects retain the committed cache). The
// hover-hash is forwarded to the committed opaque/transparent hash lists so the
// retained non-rigged draws survive object-picking. See scene_graph.cpp.
bool Renderer_SceneAddMultiWithHash(uint32_t objectId, const DrawCommand* cmds,
                                    uint32_t count, uint32_t hoverHash);

// Update model matrix for all draws belonging to objectId.
void Renderer_SceneUpdateTransform(uint32_t objectId, const float modelMatrix[16]);
bool Renderer_SceneGetObjectTransform(uint32_t objectId, float modelMatrixOut[16]);

// Batch form of Renderer_SceneUpdateTransform: applies `count` (objectId,
// modelMatrix[16]) updates in one call. `matrices` is count*16 contiguous
// floats (same per-object layout as the single call). Pure transport — no
// policy change; identical committed state to N single calls.
void Renderer_SceneUpdateTransformsBatch(const uint32_t* objectIds,
    const float* matrices, uint32_t count);

// Pull authoritative matrices through `lookup`, then compare/update in one
// SceneGraph pass without staging a count*16 matrix buffer. Returns changed
// count; missingOut receives resolver plus retained-graph misses.
using RendererSceneTransformLookup = const float* (*)(uint32_t objectId);
uint32_t Renderer_SceneUpdateTransformsFromLookupIfChanged(
    const uint32_t* objectIds, uint32_t count,
    RendererSceneTransformLookup lookup, uint32_t* missingOut,
    uint32_t* committedDirectOut, uint32_t* deferredOut);

// Update material for a specific face of an object.
void Renderer_SceneUpdateMaterial(uint32_t objectId, uint32_t faceIndex, MaterialHandle material);

// Remove all draws for objectId.
void Renderer_SceneRemove(uint32_t objectId);

// [NRDRIFT] retained-set drift oracle probes (engine-internal, read-only). Thin C
// wrappers over SceneGraph::nrdriftCompare / snapshotObjectIds, called by
// engine_nrdrift_check to diff a same-instant full rebuild vs the live retained set.
// nrdriftCompare returns 0=match / 1=absent(rebuiltOnly) / 2=struct-mismatch(stale).
// [NRDRIFT-FIELD] optional outField: when non-null and the result is 2, receives the
// diverging-field breakdown (mask + first divergent face + value pair). Null => fast path.
int Renderer_SceneNrdriftCompare(uint32_t objectId, const DrawCommand* cmds,
                                 uint32_t count, uint32_t hoverHash,
                                 NrdriftFieldInfo* outField = nullptr);
// Fill outIds[] with every retained objectId + (if outEngineOwned!=null) a PARALLEL
// ownership byte (1=engine-owned addMultiWithHash, 0=legacy HS addMulti/foliage lane).
// Returns the TRUE count (total>cap = overflow). The oracle excludes HS-owned from the
// retainedOnly axis (engine nearby-set build structurally never emits foliage).
uint32_t Renderer_SceneSnapshotObjectIds(uint32_t* outIds, uint8_t* outEngineOwned,
                                         uint32_t cap);
// MISSION-09 post-commit attachment oracle. These read the committed arrays that
// Vulkan copies for submission; neither uses the maintained attachment map.
uint32_t Renderer_SceneSnapshotCommittedObjectIds(uint32_t* outIds, uint32_t cap);
// [STATIC-CENSUS v2, THROWAWAY diag] const view of the committed non-rigged lists
// (transparent=0 opaque, 1 transparent) + their parallel lid arrays. Render thread only;
// valid until the next scene-graph mutation. Read-only: no graph state is touched.
// [MATSWEEP] calls fn with every material number the engine can still draw with (draw_builder.cpp, matSweepCollectHeld).
void Renderer_ForEachDrawnMaterial(void (*fn)(void* ctx, MaterialHandle m), void* ctx);
// [MATSWEEP] how many of those numbers name no living material (0 = healthy); *looked = how many were looked up.
uint32_t Renderer_CountDeadDrawnMaterials(uint32_t* looked, MaterialHandle* firstDead);
uint32_t Renderer_SceneCensusCommitted(int transparent, const DrawCommand** outCmds,
                                       const uint32_t** outLids);
bool Renderer_SceneCompareCommittedObjectTransform(
    uint32_t objectId, const float expected[16], float firstActualOut[16],
    uint32_t* facesOut, uint32_t* mismatchedFacesOut, float* maxAbsOut);

// Remove all objects and skinned avatars (call on TP).
void Renderer_SceneClear();

// Add a skinned draw command. avatarId groups all attachments for one avatar.
bool Renderer_SceneAddSkinned(uint32_t avatarId, uint32_t meshId, const SkinnedDrawCommand* cmd);

// Update root transform for all skinned draws of an avatar.
void Renderer_SceneUpdateSkinnedTransform(uint32_t avatarId, const float modelMatrix[16]);

// [PETROOT] (lane-PET-B 11-07): n root transforms (column-major, 16 floats each), each written only where the live
// record differs; one caller barrier for the batch. Returns how many records changed.
uint32_t Renderer_SceneUpdateSkinnedTransformsIfChanged(const uint32_t* avatarIds, const float* modelMatrices,
                                                        uint32_t n);

// Update model matrix for a specific mesh within an avatar.
void Renderer_SceneUpdateSkinnedMeshTransform(uint32_t avatarId, uint32_t meshId, const float modelMatrix[16]);

// Update joint matrices for an avatar (engine copies and owns the data).
void Renderer_SceneUpdateJoints(uint32_t avatarId, const float* jointMatrices, uint32_t jointCount);

// Remove all skinned draws for an avatar.
void Renderer_SceneRemoveSkinned(uint32_t avatarId);

// Remove an avatar's skinned meshes with meshId in [meshIdBase, meshIdBase+count).
// Stale-emit-shape purge — see scene_graph.cpp removeSkinnedMeshRange.
void Renderer_SceneRemoveSkinnedMeshRange(uint32_t avatarId, uint32_t meshIdBase, uint32_t count);

// Enable/disable scene graph (when disabled, old submitDraws path is used).
void Renderer_SceneSetEnabled(bool enabled);

// Add a skinned draw with palette manager reference.
bool Renderer_SceneAddSkinnedWithPalette(uint32_t avatarId, uint32_t meshId,
                                          const SkinnedDrawCommand* cmd, uint32_t paletteId);

// A3 retained skinned: add a skinned draw with palette reference AND a hover-hash
// (object-picking survives on the retained lane). The hash-less variant above
// passes hoverHash=0 (kept for the existing Haskell-driven path).
bool Renderer_SceneAddSkinnedWithPaletteHash(uint32_t avatarId, uint32_t meshId,
                                              const SkinnedDrawCommand* cmd,
                                              uint32_t paletteId, uint32_t hoverHash);
// Object-attribution variant used by the engine-owned draw builder. objectLocalId
// names the scene object; meshId is only the retained face-range key.
bool Renderer_SceneAddSkinnedWithPaletteHashObject(uint32_t avatarId, uint32_t meshId,
                                                    const SkinnedDrawCommand* cmd,
                                                    uint32_t paletteId, uint32_t hoverHash,
                                                    uint32_t objectLocalId);
// Default-off named-avatar diagnostic twin. Uses the same retained skinned lane and
// mesh key as the source record; SceneGraph distinguishes it internally.
bool Renderer_SceneAddSkinnedHighlightWithPaletteHashObject(
    uint32_t avatarId, uint32_t meshId, const SkinnedDrawCommand* cmd,
    uint32_t paletteId, uint32_t hoverHash, uint32_t objectLocalId);
void Renderer_SceneSetSkinnedHighlightBias(const float bias[3]);
// Query scene graph state.
bool     Renderer_SceneIsEnabled();
uint32_t Renderer_SceneGetObjectCount();
uint32_t Renderer_SceneGetSkinnedCount();
// A3 retain verification.
uint8_t  Renderer_SceneSkinnedDirty();
uint32_t Renderer_SceneCommittedSkinnedCount();
uint32_t Renderer_SceneSnapshotCommittedSkinnedBodyAvatarIds(uint32_t* out, uint32_t cap);
uint32_t Renderer_SceneSnapshotCommittedSkinnedAvatarIds(uint32_t* out,
                                                         uint32_t cap);
uint32_t Renderer_SceneSnapshotCommittedSkinnedHighlightAvatarIds(uint32_t* out,
                                                                   uint32_t cap);
// Mission 28: exact retained-transaction readiness query used after the paired
// ON unit has been processed and before the OFF unit may be suppressed.
bool Renderer_SceneHasReadySkinnedRange(uint32_t avatarId, uint32_t meshIdBase,
                                        uint32_t meshIdCount, uint32_t expectedDrawCount,
                                        uint32_t attributionId,
                                        uint64_t excludedMaterial);
// Dirty-set Stage 4 (eviction delta) freed-buffer oracle: count committed draw-list
// vertex/index handles that no longer name a live buffer pool slot (stale = device-lost
// latent). Walks all four committed lists; skips INVALID_BUFFER. *firstBadIdxOut/
// *badLaneOut report the first offender (lane 0=opaq/1=transp/2=skinOpaq/3=skinTransp).
uint32_t Renderer_CommittedHandlesValidate(uint32_t* firstBadIdxOut, uint32_t* badLaneOut);

// ======================================================================
// Palette Manager — engine-owned bone palette storage
// ======================================================================

// Register a palette. Returns paletteId (>0). 0 on failure.
uint32_t Renderer_PaletteRegister(const float* joints, uint32_t jointCount);

// Mission 28: commit-equivalent palette readiness at the handoff boundary.
bool Renderer_PaletteStructurallyReady(uint32_t paletteId);

// Update palette data in-place (for animation). Pointer stays stable.
void Renderer_PaletteUpdate(uint32_t paletteId, const float* joints, uint32_t jointCount);

// Ranged in-place update (OPENGIRL_PAL_SPARSE_PUSH): memcpy only [firstJoint,
// firstJoint+count) of the full-base `joints` into the entry, then mark the
// engine dirty-range so the persistent joint-SSBO slot uploads just that range.
void Renderer_PaletteUpdateRange(uint32_t paletteId, const float* joints,
                                 uint32_t firstJoint, uint32_t count);

// S1a (OPENGIRL_PALGATHER_CPP): register a ROW-MAJOR worldMats source for a
// palette; updateJointSSBO transposes it col-major straight into the SSBO staging
// slot (replaces the Haskell bake + heap memcpy). Marks [firstJoint,count) dirty.
void Renderer_PaletteUpdateGather(uint32_t paletteId, const float* worldMatsRowMajor,
                                  uint32_t firstJoint, uint32_t count);

// S1a UAF guard: erase a palette's gather source before its worldMats buffer is
// freed (avatar departure / appearance-invalidation, Haskell render thread).
void Renderer_PaletteGatherClear(uint32_t paletteId);

// S2g-ES.2 (authoritative flip): mark a palette as GPU-AUTHORITATIVE for THIS frame
// (the batched compute writes its device slot directly). updateJointSSBO then skips
// this palette's CPU transpose-gather staging write + _palUploadRanges + cold-fill
// upload, KEEPING the _palResident slot assignment + pool accounting. Per-frame,
// never sticky — the engine clears the fed set at the end of each updateJointSSBO,
// so an un-fed frame's palette falls straight back to the CPU staging path. Called
// from Renderer_AnimUnitRun only when S2G_Prod_AuthActive() and the feed was accepted.
void Renderer_S2gMarkFedPalette(uint32_t paletteId);
void Renderer_S2gMarkFedPaletteForBody(uint32_t paletteId);

// S2g-ES.2: resolve a palette id to its device joint-SSBO slot offset (in joints)
// from the persistent _palResident pool. Returns false if the palette has no resident
// slot this frame (never drawn => nothing to write authoritatively). Called by
// s2g_prod at RecordDispatch (after updateJointSSBO has assigned the slot) to target
// the col-major authoritative write + the oracle readback. No Vulkan types leak.
bool Renderer_PaletteAuthSlot(uint32_t paletteId, uint32_t* outJointOffset);

// S2g-ES.2 precondition: true iff the persistent palette slot pool is live (the flip
// needs stable device slots). The feed site (Renderer_AnimUnitRun) ANDs this into the
// authoritative decision so a persistent-off / demoted config keeps the CPU path.
bool Renderer_S2gAuthUsable();

// S2g-ES.2 post-frame fed-mark backstop: clears the engine fed-mark set from
// Renderer_AnimUnitFrameBoundary (after endFrame returned, covering its early-return
// paths). Idempotent vs updateJointSSBO's normal end-of-consume clear.
void Renderer_S2gFedMarksClear();

// S2g-ES.3c restW hygiene (design item 6): force this palette's NEXT authoritative probe to
// refuse (=> a full CPU solve + both-FIF dirty). INERT wrapper — the plumbing exists so a
// future Haskell hook (ensureAvatarRestW's restW re-mint miss branch) can force a full solve
// once before the birth-fill consumer matters; the echo-blob-miss path already reaches the
// same force-full set engine-side. No-op when S2g is disarmed / the flip is off.
void Renderer_S2gForceFullNext(uint32_t paletteId);

// [S2G-PET] per-owner coverage witness (s2g_prod.h): replace the watched animesh-owner set
// (n pairs hi, lo in the FeedAvatar convention; capped at 16). Report-only: changes no feed,
// solve or draw. Haskell (Viewer.S2gPetWatch) calls it only when the set changes.
void Renderer_S2gPetWatch(const uint64_t* hiLo, uint32_t n);

// S0 (palette-engine port): store / echo the static avatar skeleton tables that
// S1e's engine-side solve will consume. DEFINED in anim_solve.cpp (the permanent
// anim-solve TU), not renderer_api.cpp — see `_PALETTE_S1D_DESIGN_2026-07-06.md`.
// Register stores copies engine-side (fixed 256-bone / 32-CV cap); echo returns
// exactly what was stored (or zeroed meta if never registered). Byte-inert until
// the solve lands. meta = [cvBaseStart, numBones, numCv].
void Renderer_SkeletonRegister(const int32_t* parent, const float* restPos,
                               const float* cvBaseScales, uint32_t cvBaseStart,
                               uint32_t numBones, uint32_t numCv);
void Renderer_SkeletonEcho(int32_t* parentOut, float* restPosOut,
                           float* cvScalesOut, uint32_t* metaOut);

// Fix R (2026-09-15): the 26 collision-volume REST ROTATIONS as unit quaternions
// (w,x,y,z), kMaxCv(32) entries, engine-side constant -- NOT registered over the
// Haskell FFI, so this adds no ABI surface. DEFINED in anim_solve.cpp beside the
// solve that consumes it; the S2G skeleton uploads hand the same pointer to the
// compute tier so CPU and GPU share one table. Returns all-identity under
// OPENGIRL_CV_REST_ROT=0 (the opt-out arm = pre-Fix-R behaviour). The literals
// are bit-identical to Viewer.Skeleton.cvRestRotTable.
const float* Renderer_CvRestRotTable();

// S1c (palette-engine port): the once-per-anim decoded-keyframe asset registry
// the S1d/S1e engine-side eval will read. DEFINED in anim_solve.cpp. Keyed by
// anim UUID (hi/lo). Register copies the contiguous blob engine-side; LRU-by-
// last-referenced-frame eviction (cap 8192 assets + 256MB budget). Byte-inert
// until the eval lands. Register returns 0=new / 1=replaced / 2=rejected-too-big.
// Query outMeta = [present, byteLen, numJoints]; Echo returns bytesWritten (the
// round-trip oracle); RegistryStats out = [registered, evicted, capHits, bytesLo, bytesHi].
uint32_t Renderer_AnimRegister(uint64_t uuidHi, uint64_t uuidLo,
                               const uint8_t* blob, uint32_t byteLen);
void     Renderer_AnimQuery(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta);
uint32_t Renderer_AnimEcho(uint64_t uuidHi, uint64_t uuidLo,
                           uint8_t* outBlob, uint32_t cap);
void     Renderer_AnimRegistryStats(uint32_t* out);

// S1b (palette-engine port): per-avatar appearance slot (distortions + joint-
// position overrides), keyed by avatar UUID (hi/lo). DEFINED in anim_solve.cpp.
// Distortions = 954 floats (adScales[159*3] then adOffsets[159*3]); overrides =
// count-prefixed (jointIdx int32 + pos float3). RESERVES worldMats[159*16] +
// pose scratch + a playback header for S1d/S1e (byte-inert today). Feed/free are
// render-thread only. Query outMeta = [present, distFloatCount, ovCount,
// lastFedFrame]; Echo returns distortion floats written (round-trip oracle);
// Stats out = [slots, feeds, frees, evictions]. LRU-by-last-fed cap (512).
void Renderer_AvatarSlotFeed(uint64_t uuidHi, uint64_t uuidLo,
                             const float* distortions, uint32_t distFloatCount,
                             const int32_t* ovIdx, const float* ovPos, uint32_t ovCount);
void Renderer_AvatarSlotQuery(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta);
uint32_t Renderer_AvatarSlotEcho(uint64_t uuidHi, uint64_t uuidLo,
                                 float* distOut, uint32_t distCap,
                                 int32_t* ovIdxOut, float* ovPosOut, uint32_t ovCap);
void Renderer_AvatarSlotFree(uint64_t uuidHi, uint64_t uuidLo);
void Renderer_AvatarSlotStats(uint32_t* out);
// TP mass-departure: drop all per-avatar appearance slots (anim asset registry
// persists). Engine-internal only (no FFI hop) — called from Renderer_PaletteClear.
void Renderer_AvatarSlotClearAll();

// S1d (palette-engine port): one per-avatar playing-anim feed entry (ascending-
// animID-String order = the CONTRACT tie-break order). 32 bytes, native LE, no
// padding (two u64 then four 4-byte scalars). Matched byte-for-byte by the Haskell
// marshaller (Viewer.Skinning.AnimUnitShadow). Guard-defined so renderer_api.h and
// renderer_c_api.h can both carry it without a redefinition clash.
#ifndef ANIM_PLAYBACK_FEED_DEFINED
#define ANIM_PLAYBACK_FEED_DEFINED
struct AnimPlaybackFeed {
    uint64_t animUuidHi;   // off 0
    uint64_t animUuidLo;   // off 8
    float    localTime;    // off 16  (apLocalTime -> eval t)
    float    globalTime;   // off 20  (apGlobalTime -> easeWeight gt)
    uint32_t stopping;     // off 24  (apStopping, 0/1)
    float    stopTime;     // off 28  (apStopTime)
};
#endif

// PALSOLVE-MT (_THREADING_ARC_DESIGN §4 frozen FFI contract): ONE fed avatar's inputs for
// the batched Renderer_AnimUnitRunBatch. AoS, one per fed avatar; feed points at that
// avatar's AnimPlaybackFeed[feedCount]. mirrorOut is the avatar's own render-allocated
// off-heap worldMatsBuf' (disjoint per avatar; may be null). Native x64 LSB layout — the
// Haskell marshaller (Viewer.Skinning.AnimUnitShadow) matches it byte-for-byte; field
// order + the natural padding are load-bearing (offsets annotated). Guard-defined so
// renderer_api.h and renderer_c_api.h can both carry it without a redefinition clash.
// distortions/ovIdx/ovPos/ovCount are RESERVED (v1 reads the S1b slot, which is the
// authoritative source Renderer_AnimUnitRun reads — this is what makes the opt-out
// byte-identical); T3 may pass null/0 for them.
#ifndef ANIM_UNIT_FEED_DEFINED
#define ANIM_UNIT_FEED_DEFINED
struct AnimUnitFeed {
    uint64_t                avatarHi;     // off 0
    uint64_t                avatarLo;     // off 8
    uint32_t                paletteId;    // off 16   (dlbSgAvatarPidRef)
    // 4 bytes pad -> off 20
    const struct AnimPlaybackFeed* feed;  // off 24   (this avatar's feed[feedCount])
    uint32_t                feedCount;    // off 32
    // 4 bytes pad -> off 36
    const float*            distortions;  // off 40   (RESERVED — slot is authoritative in v1)
    const int32_t*          ovIdx;        // off 48   (RESERVED)
    const float*            ovPos;        // off 56   (RESERVED)
    uint32_t                ovCount;      // off 64   (RESERVED)
    // 4 bytes pad -> off 68
    float*                  mirrorOut;    // off 72   (per-avatar off-heap; nullable)
};                                        // sizeof == 80
#endif

// S1d (palette-engine port): SHADOW pose eval. Ports resolveJointPoses engine-side
// from the S1c registry blobs and writes poseOut[159*8] for the Haskell harness to
// compare BIT-FOR-BIT (OPENGIRL_ANIMUNIT_SHADOW). DEFINED in anim_solve.cpp. Feed
// iterated in received order; first-writer-wins predicate exact. A registry miss
// skips that anim + flags outMeta.missMask for Haskell self-heal. poseOut slot =
// [qw qx qy qz px py pz packed(bit0=hasPos)]. outMeta = [missCount, missMask,
// evaluatedJoints, feedCount]. Returns missCount (0 = all present). Reads only —
// never a viewer/rendered pose; not an LRU touch on the registry.
uint32_t Renderer_AnimEvalShadow(uint64_t avatarHi, uint64_t avatarLo,
                                 const AnimPlaybackFeed* feed, uint32_t feedCount,
                                 float* poseOut, uint32_t* outMeta);

// S1e (palette-engine port, the arc PRIZE): FUSED engine-side eval + solve for one
// FED avatar. Eval (S1c registry) -> solve (S1b slot distortions/overrides, bit-
// exact computeAndPokeWorldMatrices) -> worldMats into the slot RESERVED block ->
// reuse the S1a gather transport (Renderer_PaletteUpdateGather). A registry MISS =>
// incomplete pose => NO solve/push, return missMask (Haskell falls back to legacy +
// self-heals). feedCount==0 => T-pose/distorted-rest. `mirrorOut` (nullable) = the
// Haskell worldMatsBuf' kept fresh for legacy CPU readers (transitional). outMeta =
// [missCount, missMask, substantial, evaluatedJoints]. DEFINED in anim_solve.cpp.
uint32_t Renderer_AnimUnitRun(uint64_t avatarHi, uint64_t avatarLo,
                              const AnimPlaybackFeed* feed, uint32_t feedCount,
                              uint32_t paletteId, float* mirrorOut, uint32_t* outMeta);

// S1e solve-oracle sibling: eval + solve with EXPLICIT distortions/overrides (NOT
// the live slot, no push) into outWorldMats[159*16] — the Haskell reference passes
// the same distortions'/overrides' so a bit-compare measures pure eval+solve float
// exactness (the ship gate). outMeta = [missCount, missMask, substantial,
// evaluatedJoints]. DEFINED in anim_solve.cpp.
uint32_t Renderer_AnimUnitSolveOracle(const AnimPlaybackFeed* feed, uint32_t feedCount,
                                      const float* distortions, uint32_t distFloatCount,
                                      const int32_t* ovIdx, const float* ovPos, uint32_t ovCount,
                                      float* outWorldMats, uint32_t* outMeta);

// PALSOLVE-MT (_THREADING_ARC_DESIGN, the first threading increment): batch the per-avatar
// eval+solve+select of `count` fed avatars through the proven PASS-A/B/C job island — PASS A
// serial (probe + slot fetch), PASS B threaded (job_parallel_for, pure POD math into each
// avatar's DISJOINT slot.worldMats), barrier, PASS C serial (S2G feed + gather push). Each
// avatar's math is byte-identical regardless of thread count (N-invariant). DEFAULT-ON
// (OPENGIRL_PALSOLVE_MT=0 => the exact per-avatar serial Renderer_AnimUnitRun loop); falls
// back to serial when the S2G shadow diagnostic is armed, below the fan-out threshold
// (OPENGIRL_PALSOLVE_THREADS, default 24), or above the S2g feed-cap safe ceiling.
// outMetaFlat = count*4 ints: [miss, missMask, substantial, evalJoints] per avatar (same as
// Renderer_AnimUnitRun's outMeta). Returns Σ missCount. DEFINED in anim_solve.cpp. Render-
// thread only. Renderer_AnimUnitRun STAYS the opt-out + per-avatar miss-fallback path.
uint32_t Renderer_AnimUnitRunBatch(const AnimUnitFeed* items, uint32_t count,
                                   uint32_t* outMetaFlat);

// PALSOLVE-MT Amdahl stats (the ship-gate falsifier — design §2.6). Returns the three
// per-pass timers accumulated since the last read, in MICROSECONDS, then resets:
// outMeta[4] = [mathUs (PASS B parallel wall), copyUs (PASS C FeedAvatar copy), gatherUs
// (PASS C gather-push), lastBatchAvatarCount]. Ship the thread iff median mathMs >=
// 0.5*median palPushMs. DEFINED in anim_solve.cpp. Render-thread only.
void Renderer_PalSolveMtStats(uint32_t* outMeta);

// P0 (morphism-P0 entropy ruler): advance the [P0-ENTROPY] 600-frame window. Call
// ONCE per rendered frame (from renderer_end_frame). Prints the per-frame feed-bytes
// vs counterfactual palette-bytes averages on window rollover; silent when no S1e
// recompute was fed in the window. DEFINED in anim_solve.cpp. Default-ON, cheap.
void Renderer_AnimUnitFrameBoundary();

// Clear all palettes (call on TP alongside SceneClear).
void Renderer_PaletteClear();

// Query palette count.
uint32_t Renderer_PaletteCount();

// S40 Phase 3 RCA: VRAM budget snapshot bridge (cross-TU, used by
// renderer_c_api.cpp FrameStats_C population).
void Renderer_QueryVRAMStats(uint32_t* outDeviceUsageMB,
                             uint32_t* outDeviceBudgetMB,
                             uint32_t* outHostUsageMB,
                             uint32_t* outHeapCount);

// ---------------------------------------------------------------------------
// Descriptor Pool Telemetry (session-16 T1+FFI)
// Expose ResourceManager's descriptor-pool state for Haskell-side diagnostic
// logging + proactive back-pressure. No behavior change on engine side.
// ---------------------------------------------------------------------------

uint32_t Renderer_GetDescriptorSetCount();
uint32_t Renderer_GetDescriptorSetMax();
bool     Renderer_IsDescriptorPoolNearFull();
bool     Renderer_IsDescriptorPoolFull();
// [POOLFULL] true, once, when a material was freed after the last request the pool refused: now asking again makes sense.
bool     Renderer_TakeMaterialRoomAgain();
// [POOLFULL] materials alive, materials with descriptor sets, places taken in their uniform buffers, requests refused
// since the start because the pool had no room. Zeros without an engine. Render thread (selftest).
void     Renderer_MaterialPoolCounts(uint64_t out[4]);

// Session-36 Item 5: ImagePool state log for TP-disconnect leak verification.
// Prints "[ImagePool] label=X blocks=N usedMB=N empty=N" via fprintf(stdout).
// Call from Haskell on TP-out and TP-in. Pre-leak-fix: blocks monotonic
// (no [ImagePool] Freed events). Post-fix (session-37): blocks should
// decrement on TP-out as old-region textures are released.
void     Renderer_LogImagePoolState(const char* label);

// ---------------------------------------------------------------------------
// Material-Destroy Queue (session-17 Option E)
// Thread-safe MaterialHandle enqueue + render-thread-safe FIF-deferred batch
// drain. Replaces the intentional-leak workaround at TP cache-clear. See
// resource_manager.h for full semantics.
// ---------------------------------------------------------------------------

uint64_t Renderer_GetDescriptorSetCreatedTotal();
uint64_t Renderer_GetDescriptorSetDestroyedTotal();
void     Renderer_QueueMaterialDestroyBatch(const MaterialHandle* handles, uint32_t count);
uint32_t Renderer_GetDescriptorDestroyFailureCount();

// ---------------------------------------------------------------------------
// Session-42 TAM Warm-tier S3.5: tier-transition copy batch driver.
// Forwards to VulkanEngine::tierProcessTransitions. Called from
// engine/mesh_cache.cpp's drain function on the render thread, NOT from
// Haskell — no FFI export. See vk_engine.h for full semantics.
// ---------------------------------------------------------------------------

struct TierTransitionEntry_RAW {
    BufferHandle vertex_buffer_in;
    BufferHandle index_buffer_in;
    BufferHandle vertex_buffer_out;
    BufferHandle index_buffer_out;
    uint8_t      to_host;   // 1 = demote (Hot→Warm), 0 = promote (Warm→Hot)
    // 0 success, -1 alloc-fail (entry skipped).
    // Renderer_TierProcessTransitions sets result on EVERY entry it is handed
    // (to -1, before doing anything), so any other value a caller pre-seeded
    // survives iff that entry was never passed in. mesh_cache's drain relies on
    // that: it seeds -2 = "not attempted" and slices the batch against a
    // wall-clock deadline, re-queueing whatever still reads -2 afterwards
    // (2026-08-01 tier-drain budget). Do not start emitting values below -1 here
    // without updating mesh_cache_drain_pending_tier_transitions_impl.
    int8_t       result;
};

void Renderer_TierProcessTransitions(TierTransitionEntry_RAW* entries, uint32_t count);

// [M1-PF lane M 10-03] The tier drain's own caller-mutation barrier, taken just before its first
// transition so the engine-thread join stays out of the transition budget (see renderer_api.cpp).
void Renderer_TierDrainJoin();

// Internal engine-frame callback, after slot fence/upload recording. Not a C/FFI entry.
void Renderer_PrepareParticleSprites(uint32_t frameIndex);

#include "particle_wire.h"
extern "C" {
int32_t renderer_particle_wire_create_v1(const ParticleWireV1*, uint64_t*);
int32_t renderer_particle_wire_destroy_v1(uint64_t);
int32_t renderer_particle_wire_status_v1(uint64_t);
}

TextureHandle Renderer_LookupNumericTexture(const uint8_t uuid[16]);
// MATQ F-cut: the same lookup with no role demand (draw_builder's event-cut peek). No barrier.
TextureHandle Renderer_PeekNumericTexture(const uint8_t uuid[16]);
void Renderer_RequestNumericMaterialRoles(const MaterialParams& params);
int32_t Renderer_TextureRoleUpgradeDiscard(const uint8_t uuid[16],int32_t requested,bool downgrade);

void Renderer_DemandNumericTexture(const uint8_t uuid[16]);
void Renderer_DemandWaveTexture(const uint8_t uuid[16]);   // the same for a region's wave picture: with all its smaller copies
