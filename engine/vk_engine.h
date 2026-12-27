#pragma once

#include <array>
#include "vk_context.h"
#include "render_graph.h"
#include "renderer_types.h"
#include "transparent_order.h"
#include "overlay_system.h"
#include "s2g_prod.h"
#include "ibl_system.h"
#include "reflection_selection.h"
#include "reflection_owner.h"
#include "shadow_system.h"
#include "shadow_distance_policy.h"
#include "shadow_ticket_lifecycle.h"
#include "post_processing.h"
#include "resource_manager.h"
#include "jssbo_cd.h"
#include "swapchain.h"
#include "deferred_renderer.h"
#include "terrain_system.h"
#include "hi_z_system.h"
#include "mesh_decimate_gpu.h"  // R7.1 GPU grid-weld decimation
#include "bc7_encoder.h"
#include "ui_renderer.h"
#include "particle_system.h"
#include "sky_system.h"
#include "portal_effect.h"
#include "gpu_culling.h"
#include "skin_combined.h"
#include "invbind_refill.h"
#include "indirect_draw.h"
#include "upscale_pass.h"
#include "ssao_system.h"
#include "volumetric_system.h"
#include "water_high.h"
#include "scene_graph.h"
#include "palette_manager.h"
#include "rt_accel.h"
#include "rt_shadows.h"
#include "rt_reflections.h"

#include <cmath>
#include <cstdio>
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <string>
#include <cstdint>
#include <thread>
#include <mutex>
#include <condition_variable>
#include <atomic>

class VulkanEngine {
    friend void Renderer_SetSSAOEnabled(bool);
    friend void Renderer_SetSSAOQuality(uint32_t);
    friend void Renderer_SetGpuSkinSplit(bool);  // OPENGIRL_GPU_SKIN_SPLIT
    friend ParticleSourceHandle Renderer_CreateParticleSource(const ParticleSourceParams&);
    friend void Renderer_UpdateParticleSource(ParticleSourceHandle, const ParticleSourceParams&);
    friend void Renderer_DestroyParticleSource(ParticleSourceHandle);
    friend uint32_t Renderer_GetActiveParticleCount();
    friend uint32_t Renderer_GetParticleSourceCount();
    friend uint32_t Renderer_CreatePortal(float,float,float,float,float,float);
    friend void Renderer_UpdatePortal(uint32_t, float);
    friend void Renderer_DestroyPortal(uint32_t);
    friend uint32_t Renderer_GetPortalState(uint32_t);
    friend bool Renderer_RTSupported();
    friend void Renderer_SetRTShadowsEnabled(bool);
    friend void Renderer_SetRTReflectionsEnabled(bool);
    friend void Renderer_SetRTShadowQuality(uint32_t);
    friend void Renderer_SetRTReflectionQuality(uint32_t);
    friend void Renderer_SetUpscaleEnabled(bool);
    friend void Renderer_SetUpscaleSharpness(float);
    friend void Renderer_SetRenderResolution(uint32_t);
    // [PROV] reads the achieved scene-render extent once at perf-CSV open. The
    // separate present-extent getter keeps the historical swapExtent token truthful.
    friend void Renderer_GetHostTopology(uint32_t*, uint32_t*, uint32_t*, uint32_t*);
    friend void Renderer_GetPresentExtent(uint32_t*, uint32_t*);
public:

#ifdef JOINT_NATIVE_RECORDER
    int32_t jointRecorderPrepare();
    int32_t jointRecorderFinish();
    void jointRecorderDispose();
    uint64_t _jointImageGeneration=0;
    float _jointShadowUBO[16]{};
#endif
#ifdef MATERIAL_ORACLE_DEPTH
    bool oracleCaptureDepth(const char* prefix);
    int _oracleForceStaticReuse = 0;
    bool _oracleStaticActive = false, _oracleStaticDirty = false;
    bool _oracleStaticValid = false, _oracleStaticHit = false, _oracleStaticForced = false;
    uint64_t _oracleStaticHits = 0, _oracleStaticRebuilds = 0;
    CameraParams _oracleDepthCamera; // Snapshot at actual UBO write, not restored caller state.
#endif
    void init(const RendererConfig& config);
    void cleanup();
    void notifyResize(uint32_t width, uint32_t height);
    void setRenderResolution(uint32_t targetHeight);
    bool setWindowed(bool windowed);
    bool isWindowed() const;

    // M6: Resource management (public API)
    BufferHandle   createBuffer(BufferType type, uint32_t size, const void* data);
    BufferHandle createSkinnedBuffer(uint32_t count,const SkinnedPBRVertex* data){return _resources.createSkinnedBuffer(count,data);}
    BufferHandle createSkinnedBufferPacked(uint32_t count,const void* records){return _resources.createSkinnedBufferPacked(count,records);}
    void runSkinPos16PixelProbe(uint32_t imageIndex);
    // VQUANT pixel probe (diagnostic, OPENGIRL_SKIN_VQ_PROBE=1): production vs legacy-format
    // re-render of one frozen frame; skin_vq_probe.inl.
    void runSkinVqPixelProbe(uint32_t imageIndex);
    bool vqProbeTwinBind(BufferHandle h, VkBuffer& buf, VkDeviceSize& off);
    std::unordered_map<BufferHandle, std::pair<VkBuffer, VkDeviceSize>> _vqProbeBinds;
    uint64_t _vqProbeMissingBinds = 0;
    uint32_t _vqProbeSamples = 0;
    uint64_t _vqProbeLastFrame = 0;
    // VQUANT guard: skinned draws skipped because their VB was not created by the skinned
    // upload (raw records at the wrong stride). Expected 0; any other value names a producer
    // that bypasses Renderer_CreateSkinnedBuffer. Printed in [SKIN-VQ].
    std::atomic<uint64_t> _vqForeignSkinnedDraws{0};
    bool vqForeignSkinnedVB(BufferHandle h, const ResourceManager::InternalBuffer* vb);
    void runDecimPixelProbe(uint32_t imageIndex);   /* [DECIM-PROBE] decim_pixel_probe.inl */
    bool decimProbeDue(uint64_t frame) const;       /* [DECIM-PROBE] this frame will sample (forces a shadow re-render) */
    uint32_t _decimProbeSamples = 0; uint64_t _decimProbeLastFrame = 0;
    void           destroyBuffer(BufferHandle handle);
    TextureHandle  createTexture(uint32_t width, uint32_t height, const void* rgbaPixels,
                                 VkFormat format = VK_FORMAT_R8G8B8A8_SRGB);
    TextureHandle  createTextureEx(uint32_t width, uint32_t height,
                                   const void* pixels, uint32_t components, bool flipY);
    std::vector<TextureHandle> createTextureExBatch(
                                   const ResourceManager::TextureExBatchItem* items, uint32_t count);
    std::vector<TextureHandle> createTextureBatchSync(
                                   const ResourceManager::TextureBatchItem* items, uint32_t count);
    // P12e-perf: Deferred font texture upload — CPU-only prep, GPU copies recorded into scene cmd buffer
    std::vector<TextureHandle> prepareFontTextureBatch(
                                   const ResourceManager::TextureBatchItem* items, uint32_t count);
    void           destroyTexture(TextureHandle handle, bool gpuIdle = false);
    MaterialHandle createMaterial(const MaterialParams& params, float legacyFaceSign = 0.0f);   // [LEGACY-FACE-SIGN]
    void           updateMaterial(MaterialHandle handle, const MaterialParams& params);
    void           destroyMaterial(MaterialHandle handle, bool gpuIdle = false);

    // M6: Frame submission (public API)
    // S25: Split fence wait from beginFrame so shim can upload textures + resolve
    // materials AFTER the fence, but BEFORE command recording.
    void prepareFrame();   // depth 2 also consumes the prior job at the handoff boundary
    void callerMutationBarrier(const char* site = nullptr); // caller APIs only; never performs recovery
    // I-FB1: record the caller's arrival at an FB1-read-set writer. OBSERVATIONAL — no
    // handoff, no wait, no state the frame depends on. First call per kicked job wins.
    void noteEarliestJoinCandidate(const char* site);
    void beginFrame();
    void clearDrawLists();      // P12e: Clear draw lists explicitly (not in beginFrame)
    void clearSceneDraws();     // Clear scene draw lists only (transition cleanup)
    void submitDraws(const DrawCommand* commands, uint32_t count);
    bool hasCurrentShadowSource(uint64_t scene,uint64_t transform,uint64_t pose,float object,float avatar) const;
    bool stageShadowSourcePacket(ShadowSourcePacket&& packet);
    const ShadowSourcePacket* shadowSourceForPreparation();
    const ShadowSourcePacket* shadowSourceForRecording();
    // [INVBIND-REFILL] render thread, at a teleport: the engine's next frame may empty the pool of inverse binds.
    void noteTeleportForInvBindPool() { _invBindTeleported.store(true, std::memory_order_release); }
    // v2 Phase 2A Pivot B (2026-05-13): parallel hash array variant. Mesh-UUID hashes
    // delivered via separate buffer so DrawCommand struct stays 128 bytes — avoids
    // the AMD-iGPU TDR observed with 136-byte DrawCommand at high draw density.
    void submitDrawsWithHashes(const DrawCommand* commands, const uint32_t* hashes, uint32_t count);
    void setCamera(const CameraParams& camera);
    void setCameraMatrices(const float view[16], const float proj[16], const float pos[3]);
    const CameraParams& getCamera() const;
    // [INDOOR] GAP row e: authored box probes as indoor volumes, pushed on change from Haskell
    // (Viewer/IndoorVolumes.hs). Copied into the probe-selection UBO each frame by beginReflectionFrame.
    void setIndoorBoxes(uint32_t count, const float* boxes, float kSky, float kHemi) {
        uint32_t n = !boxes ? 0u : (count > rp977::IndoorMax ? rp977::IndoorMax : count);
        for (uint32_t i = 0; i < n * rp977::IndoorFloats; ++i) if (!std::isfinite(boxes[i])) { n = 0; break; }
        if (n) std::memcpy(_indoorBoxes, boxes, size_t(n) * rp977::IndoorFloats * 4u);
        _indoorCount = n;
        _indoorK[0] = std::isfinite(kSky) ? kSky : 1.0f;
        _indoorK[1] = std::isfinite(kHemi) ? kHemi : 1.0f;
    }
    // Terrain distance cull (yeuph 2026-06-18): live gsDrawDistance pushed per frame from Haskell.
    void setTerrainDrawDistance(float meters) {
        _terrainDrawDistance = meters;
        if (!ShadowDistancePolicy::validDrawDistance(meters)) {
            if (!_shadowDrawDistanceRejected || (std::isfinite(meters) && _shadowRejectedDrawDistance != meters) || (std::isfinite(meters) != std::isfinite(_shadowRejectedDrawDistance))) {
                std::fprintf(stderr, "[SHADOW-RANGE] rejected published draw distance=%.9g; auto range remains %.9g (invalid source)\n", meters, _shadowRangePolicy.drawDistance);
                _shadowRejectedDrawDistance = meters; _shadowDrawDistanceRejected = true;
            }
            return;
        }
        _shadowDrawDistanceRejected = false;
        if (_shadowRangePolicy.setDrawDistance(meters)) {
            _skinnedShadowDistanceSq = _shadowRangePolicy.avatarEffective * _shadowRangePolicy.avatarEffective;
            _shadowDistanceSq = _shadowRangePolicy.objectEffective * _shadowRangePolicy.objectEffective;
            _shadowMapValid = false;
            logShadowCasterDistance();
        }
    }

    // ADVANCED GRAPHICS > SHADOWS (2026-09-14, owner ruling): live shadow CASTER
    // distances, avatar and object. Beyond these a caster is dropped from the shadow
    // batch lists entirely. Both default to automatic draw-distance following and are seeded together from
    // OPENGIRL_SHADOW_DIST_M, so a missing-key profile follows the active draw distance; the
    // graphics panel then moves them at runtime. Two float stores -- the caller-side
    // mutation barrier in Renderer_SetShadowCasterDistance keeps them off a frame the
    // engine thread is recording.
    void setShadowCasterDistances(float avatarMeters, float objectMeters) {
        if (!ShadowDistancePolicy::validRequest(avatarMeters)
            || !ShadowDistancePolicy::validRequest(objectMeters)) return;
        const bool modeChanged = avatarMeters != _shadowRangePolicy.avatarRequest
                              || objectMeters != _shadowRangePolicy.objectRequest;
        if (_shadowRangePolicy.setRequests(avatarMeters, objectMeters)) {
            _skinnedShadowDistanceSq = _shadowRangePolicy.avatarEffective * _shadowRangePolicy.avatarEffective;
            _shadowDistanceSq = _shadowRangePolicy.objectEffective * _shadowRangePolicy.objectEffective;
            _shadowMapValid = false;
            logShadowCasterDistance();
        } else if (modeChanged || !_shadowRangeLogged) {
            logShadowCasterDistance();
        }
    }

    // [SHADOWS-OFF] (2026-11-18, user setting "Off" in Advanced Graphics > Shadow quality): no caster is drawn
    // while it is set. Invalidating the map makes the next frame run the pass ONCE: Off = clear only (the map
    // reads "far" = fully lit, no stale casters); On = the normal full re-render. Written between frames under
    // Renderer_SetShadowsOff's caller mutation barrier, like the caster distances above.
    void setShadowsOff(bool off) {
        if (off == _shadowsOff) return;
        _shadowsOff = off;
        _shadowMapValid = false;
        std::fprintf(stderr, "[SHADOWS-OFF] off=%d\n", off ? 1 : 0);
    }
    bool shadowsOff() const { return _shadowsOff; }

    void getEffectiveShadowCasterDistances(float* avatar, float* object) const {
        if (avatar) *avatar = _shadowRangePolicy.avatarEffective;
        if (object) *object = _shadowRangePolicy.objectEffective;
    }

    void logShadowCasterDistance() {
        std::fprintf(stdout, "[SHADOW-RANGE] draw=%.1fm avatar=%.1fm(%s) object=%.1fm(%s)\n",
                     _shadowRangePolicy.drawDistance,
                     _shadowRangePolicy.avatarEffective,
                     _shadowRangePolicy.avatarRequest == 0.0f ? "auto" : "manual",
                     _shadowRangePolicy.objectEffective,
                     _shadowRangePolicy.objectRequest == 0.0f ? "auto" : "manual");
        _shadowRangeLogged = true;
    }

    // SHADOW-QUALITY SLIDER (2026-08-04): live shadow-map re-tier from the graphics
    // panel. Clamps the request against the real device limits, then (only if the
    // effective size actually changed) idles the device, recreates the size-dependent
    // shadow objects, and rewrites the shadow combined-image-sampler in every scene
    // and HUD descriptor set. Cheap and idempotent: a request equal to the current
    // size returns immediately without touching the device.
    void setShadowQuality(uint32_t requestedSize);
    void setWaterQuality(uint32_t quality);   // 1 = Standard, 2 = High; anything else = Standard
#ifdef BG_DEV_TOOLS
    void devResizeWindow(uint32_t w, uint32_t h);   // [DEVTOOLS] for OPENGIRL_WATER_TOUR; 0 x 0 = the size it had
#endif
    bool waterHighOn() const { return _waterHigh.on(); }

    // Current effective shadow map edge in texels. Haskell reads this at startup so
    // the slider shows the TRUTH (which may be env-seeded) rather than overwriting it.
    uint32_t shadowMapSize() const { return ShadowSystem::mapSize(); }
    // Cloud placeholder: reconcile the held/loading-avatar set (UUID + world pos) into
    // stable per-UUID particle sources. Called once per frame from Haskell with the FULL
    // desired set; diffs against the live set (create new, reposition existing, destroy
    // departed) so per-avatar churn never leaks allocator slots (review Issue 4).
    void syncCloudParticleSources(const uint8_t* uuids, const float* positions, uint32_t count);
    void snapshotCloudParticleUuids(std::vector<uint8_t>& out) const;
    void setEnvironment(const EnvironmentParams& env);
    void endFrame();

    // P11 Step 5: Split frame — record scene commands but defer submit
    void recordScene();
    // P11 Step 5: Record UI render pass + submit command buffer + present
    void submitAndPresent();
    bool isSceneRecorded() const { return _sceneRecorded; }
    // FB1S depth gate (draw_builder.cpp): 0 inline, 1 same-frame join, 2 overlap.
    int engineThreadDepth() const { return _engineThreadDepth; }

    // P5b: Skinned mesh submission
    void submitSkinnedDraws(const SkinnedDrawCommand* commands, uint32_t count);
    // v2 Phase 2A Pivot B: parallel hash array variant for skinned draws.
    void submitSkinnedDrawsWithHashes(const SkinnedDrawCommand* commands, const uint32_t* hashes, uint32_t count);

    // P5c: Terrain draw submission
    void submitTerrainDraws(const DrawCommand* commands, uint32_t count);

    // P7d: Water draw submission (renders as transparent forward pass)
    void submitWaterDraws(const DrawCommand* commands, uint32_t count);

    // P-HUD: HUD attachment submission (orthographic overlay after composite)
    void submitHudDraws(const DrawCommand* commands, uint32_t count);
    void skipHudRebuild();      // reuse cached HUD secondary command buffer
    void invalidateHudCache();  // force re-record on next frame (texture change)
    void skipSceneRebuild();  // reuse cached render graph secondaries
    void skipOverlayRebuild();  // reuse cached ImGui overlay secondary
    void setHudCamera(const float view[16], const float proj[16], const float pos[3]);

    // P5c: Terrain system access (for main.cpp terrain setup)
    TerrainSystem& terrain() { return _terrain; }

    // Particle system
    ParticleSystem& particles() { return _particles; }

    // M8: ImGui debug overlay
    void setImGuiEnabled(bool enabled);
    bool isImGuiEnabled() const;
    FrameStats getFrameStats() const;

    // V1-f GPU-span integrity guard (board 2026-08-10  4.1 row V1-f, bar P7).
    // Last-completed-frame values; any out-pointer may be null.
    void getGpuSpanIntegrity(uint32_t* frameSubmits, uint32_t* auxSubmits,
                             double* gpuBubbleMs, double* gpuShadowRawMs) const;

    // [VOLUMETRIC V1 2026-10-03] GPU ms of the "volumetric" pass (timestamp slots 18/19),
    // last-completed frame, from the same FrameStats snapshot as getGpuSpanIntegrity.
    // 0 when the pass is off (never recorded); GPU_TS_NA when on but unavailable.
    void getGpuVolumetricMs(double* volumetricMs) const;
    void getGbufSpanCounts(double* stIdx, double* stDraws, double* skIdx, double* skDraws) const;  // [GBSPAN]

    // [FSPAN] 2026-08-11. The Haskell gpFenceMs bracket wraps ALL of
    // rendererPrepareFrame, inside which three distinct blocking mechanisms wear one
    // name (_CORES_ITEMIZED_2026-08-11.md SS5.2). These are the per-mechanism spans,
    // measured in prepareFrame() and tiling to it by construction:
    //   handoff   -- engine-thread join (condvar wait for frame F-1's body)
    //   fenceOnly -- vkWaitForFences on F-2's fence
    //   atlasDrain-- processPendingAtlasCopies: vkQueueWaitIdle whole-queue drain
    //   prepOther -- the rest of prepareFrame, BY DIFFERENCE from an end-to-end span
    // CURRENT-frame values, deliberately NOT the last-completed-frame FrameStats
    // snapshot: reading these through FrameStats is what lags the legacy fenceWaitMs
    // column by exactly one frame (r=0.837 at lag -1). Any out-pointer may be null.
    void getFenceSpans(double* handoffMs, double* fenceOnlyMs,
                       double* atlasDrainMs, double* prepOtherMs) const;
    // [JOINWAIT] 2026-10-30: ms the caller waited for the engine body since the last call
    // (all join sites), then resets. Drained once per perf row. See the definition.
    void takeJoinWaitMs(double* joinWaitMs);
    // [BODYVIEW] 2026-11-01: engine-body wall, FB1S build, kick->start wake, done->caller
    // wake, thread cycles and thread CPU, summed over the bodies joined since the last
    // call, then reset. Drained once per perf row. See the definition.
    void takeBodyView(double* bodyMs, double* bodyBuildMs, double* wakeMs,
                      double* doneWakeMs, double* bodyMcyc, double* bodyCpuMs);

    // [SUBMITLAT] 2026-08-11 (STALL348 Phase 2, instrument A). Splits the frame fence
    // wait into pre-execution / execution / post-execution so the scout's central claim
    // -- that ~348 ms sits between vkQueueSubmit RETURNING and the GPU BEGINNING the
    // command buffer -- is MEASURED rather than inferred by subtraction.
    //
    //   frame F:    vkQueueSubmit returns -----> t_submit      (QPC)
    //               GPU begins CB ------------> ts[12]         (GPU ticks, TOP_OF_PIPE)
    //               GPU ends   CB ------------> ts[13]         (GPU ticks, BOTTOM_OF_PIPE)
    //   frame F+N:  render thread at fence ---> t_waitStart    (QPC)
    //               vkWaitForFences returns --> t_fenceSeen    (QPC)
    //
    //   preMs        = QPC(ts[12]) - t_submit    <-- THE UNMEASURED GAP
    //   execMs       = QPC(ts[13]) - QPC(ts[12]) (identical to gpuTotal; tiling control)
    //   postMs       = t_fenceSeen  - QPC(ts[13])
    //   cpuToFenceMs = t_waitStart  - t_submit
    //   maxDevMs     = the calibration's own maxDeviation, ns->ms (the ERROR BAR -- publish it)
    //   qpcFrameMs   = t_fenceSeen as absolute QPC ms, for joining to the external [VIDMM] CSV
    //
    // EXACT TILING IDENTITY:
    //   preMs + execMs + postMs - cpuToFenceMs == fspanFenceMs
    //
    // ⚠ READ THIS BEFORE CITING THE IDENTITY AS VALIDATION. It does NOT validate the
    // tick->QPC conversion. Expand it: the QPC(ts[12]), QPC(ts[13]) and t_submit terms
    // ALL cancel algebraically, leaving t_fenceSeen - t_waitStart. A calibration anchor
    // that is wrong by delta shifts QPC(ts[12]) and QPC(ts[13]) by the SAME delta, moving
    // preMs down and postMs up by equal amounts — and the residual stays at exactly zero.
    // Verified numerically: injecting anchor errors of +12345 and -999 QPC ticks leaves
    // the residual at 0.000e+00. The identity is BLIND to the one error mode that would
    // corrupt preMs, which is the column the whole arc turns on.
    //
    // What the identity DOES test is frame coherence: whether the t_waitStart/t_fenceSeen
    // sitting in this slot are the same pair that produced the fspanFenceMs on the row.
    // That is worth having — the render thread writes the trace row CONCURRENTLY with the
    // engine thread's readTimestampResults() (endFrame kicks without joining at depth 2),
    // so a one-frame straddle is a live risk, and it is exactly what a non-zero residual
    // reports. This is the V1-f defect class (measured 1.81 ms mean / 17.36 ms max
    // disagreement before that instrument moved onto the FrameStats snapshot).
    //
    // The ONLY honest error bar on the conversion is maxDevMs, the driver's own statement
    // of how wide the calibration window was. That is why it ships as a column and why a
    // preMs must never be quoted without it. Secondary sanity: a large NEGATIVE postMs is
    // direct evidence of anchor error, since anchor error pushes preMs and postMs in
    // opposite directions.
    //
    // Degrades to -1.0 in every field when VK_EXT_calibrated_timestamps is unsupported,
    // the function pointer is null, or OPENGIRL_SUBMITLAT=0. Any out-pointer may be null.
    void getSubmitLatency(double* preMs, double* execMs, double* postMs,
                          double* cpuToFenceMs, double* maxDevMs,
                          double* qpcFrameMs) const;
    OverlaySystem& overlay() { return _overlay; }

    // Oracle: G-buffer readback to PPM files
    void captureGBuffer(const char* outputDir);

    // β residue picture: single-image readback (G-buffer albedo) to PPM file at given path
    void captureScreenshot(const char* outputPath);

    // Read world position from G-buffer at screen pixel (x,y)
    void readWorldPosition(int x, int y, float* outXYZ);

    // Read depth buffer value at screen pixel (x,y). Returns reversed-Z depth (0=far, 1=near).
    // ⚠ SYNCHRONOUS: a single-time command-buffer submit + wait per call. One-shot
    // (click picking) only — never per-object per-frame. For that, hizDepthAtNDC.
    float readDepthAt(int x, int y);

    // 2026-09-13 (name-tag occlusion): reversed-Z tile depth of the ALREADY-RESIDENT
    // Hi-Z CPU readback pyramid at an NDC position. Pure CPU, no submit, no wait —
    // see HiZSystem::sampleReadbackNDC. -1.0f when no data is available.
    float hizDepthAtNDC(float ndcX, float ndcY) const;

    // M2 (geometry-oracle): readback full G-buffer position + mesh-hash images
    // to caller-provided buffers. Stub in M2-B; real Vulkan readback in M2-C.
    // Returns 0 on success, non-zero on error.
    int readGBufferPositionHash(float* posOut, uint32_t* hashOut,
                                int* outWidth, int* outHeight);

    // P8a-2: Resource statistics
    ResourceStats getResourceStats() const;

    // P3: Multi-light support
    void setLights(const LightData* lights, uint32_t count);

    // M9: Bloom post-processing
    void setBloomSettings(const BloomSettings& settings);
    BloomSettings getBloomSettings() const;

    // P11: Exposure control
    void setExposure(float exposure);
    float getExposure() const;

    // v2 Phase 2A Pivot B (2026-05-13): composite-pass gold hover-outline.
    // hash==0 OR enable==0 → outline disabled. hash is the per-object CRC32
    // written into uuidHashSSBO by submit*WithHashes.
    void setHoverHash(uint32_t hash, uint32_t enable);

    // 2026-09-13: the rest of the hovered thing. Pass an avatar's own hash plus
    // every attachment's and the composite pass outlines the union's outer
    // silhouette — no seams where an attachment meets the body. Setting a single
    // hover hash clears this, so single-mesh stays the default everywhere else.
    // Call it AFTER setHoverHash, never before. At most kHoverSetMax entries.
    void setHoverHashSet(const uint32_t* hashes, uint32_t count);

    // v2 Phase 2A.4: verification-harness atomic counter API.
    void     resetHoverPixelCount();
    uint32_t getHoverPixelCount() const;
    uint64_t engineFrameCount() const { return _frameCount.load(std::memory_order_relaxed); }
    void     getVisibleMeshHashes(uint32_t* outHashes, float* outScreenAreas,
                                  uint32_t* outCount, uint32_t maxCount) const;
    // Read mesh-hash G-buffer attachment at one screen pixel — robust selector
    // for the harness (only returns hashes that actually wrote to meshHashTex,
    // guaranteeing the gold-outline shader branch can fire).
    uint32_t sampleMeshHashAt(int x, int y);

    // P7a: EEP Sky parameters
    void setSkyParams(const SkyParams& sky);

    // P7d: Water parameters
    void setWaterParams(const WaterParams& water);

    // P10E: CPU timing from viewer side
    void setCpuTiming(float shimBeginMs, float submitMs, float shimEndMs,
                      float viewerLoopMs = 0.0f, float wallClockMs = 0.0f,
                      uint32_t viewerDrawCount = 0);

    // Display() sub-phase timing from viewer side
    void setDisplayTimings(float geomUpdateMs, float updateCullMs,
                           float stateSortMs, float imageUpdateMs);

    // P12e-perf: Display geometry sub-phase breakdown
    void setDisplayGeomSubTimings(float createObjMs, float partitionQMs,
                                   float updateGeomMs, float rebuildPoolsMs);

    // P12e-perf: idle() fast path sub-phase breakdown
    void setIdleSubTimings(float coroutineMs, float networkMs, float updateUIMs,
                            float objectUpdateMs, float pipelineMoveMs,
                            float terrainMs, float otherMs);

    // P12e-perf: Draw extraction sub-phase breakdown
    void setDrawExtractionSubTimings(float passCollectMs, float jointInitMs,
                                      float submitDrawMs, float jointFixupMs,
                                      float engineSubmitMs, float recordSceneMs,
                                      uint32_t opaqueDraws, uint32_t transparentDraws,
                                      uint32_t skinnedOpaqueDraws, uint32_t skinnedTransDraws,
                                      uint32_t riggedInitCount);

    // P12e-perf: Begin-frame sub-phase timing (vrf.begin breakdown)
    void setBeginFrameSubTimings(float prepareMs, float texUploadMs,
                                  float matResolveMs, float evictionMs, float diagMs);

    // P11 Step 4: Access resource manager (for texture view resolution in bridge)
    ResourceManager& getResources() { return _resources; }

    // Session-42 TAM Warm-tier S3.5: tier-transition copy batch driver. Called
    // from mesh_cache.cpp's per-frame drain function on the render thread via
    // Renderer_TierProcessTransitions in renderer_api.h. For each entry,
    // allocates a fresh atlas slot in the destination tier (host atlas for
    // demote, device atlas for promote) sized to match the source slot,
    // records the device↔host vkCmdCopyBuffer in a single-time command buffer
    // (one batch covering all entries in the call, mirrors
    // ResourceManager::processPendingAtlasCopies pattern), submits and waits
    // for completion. Updates each entry's out fields; on per-entry allocation
    // failure sets result = -1 and out handles to INVALID_BUFFER (caller skips
    // swap for that mesh). See memory/project_tam_warm_tier_design.md §6d.
    // The TierTransitionEntry_RAW struct is declared in renderer_api.h so
    // both the C-API wrapper and the VulkanEngine impl share the same layout.
    void tierProcessTransitions(struct TierTransitionEntry_RAW* entries, uint32_t count);

    // P11 Step 5: Access UIRenderer (for bridge init + frame integration)
    UIRenderer& getUIRenderer() { return _uiRenderer; }

    // GPU-driven Phase 1: Surgical transform SSBO updates
    void updateTransform(uint32_t transformIndex, const float modelMatrix[16]);
    void updateTransformsBatch(const uint32_t* indices, const float* matrices, uint32_t count);
    uint32_t getDrawTransformMap(uint32_t* outIndices, uint32_t maxCount) const;

    // GPU-driven Phase 2: GPU frustum culling
    void setGpuCullingEnabled(bool enabled) { _gpuCullingEnabled = enabled; }
    // FIF-arm 2026-07-30: was `_currentFrame ^ 1` — the same binary-only "other frame"
    // idiom as _palDirty's `1 - f`. At _currentFrame==2, 2^1==3 indexed one past the
    // end of GPUCulling::_counterMapped[FRAMES_IN_FLIGHT] and memcpy'd through whatever
    // pointer-sized bytes followed it. The previous frame is (f + N - 1) % N.
    uint32_t getGpuCullVisibleCount() const {
        return _gpuCulling.readVisibleCount((_currentFrame + MAX_FRAMES_IN_FLIGHT - 1) % MAX_FRAMES_IN_FLIGHT);
    }

    // NVJ-DELETE r2 (2026-10-28): VkPhysicalDeviceProperties::vendorID of the device
    // initPhysicalDevice() selected (0x10DE = NVIDIA). 0 = no device selected yet.
    // The Haskell re-fit vendor gate reads this once, after renderer_init.
    uint32_t getGpuVendorId() const {
        if (_ctx.physicalDevice == VK_NULL_HANDLE) return 0;
        VkPhysicalDeviceProperties props;
        vkGetPhysicalDeviceProperties(_ctx.physicalDevice, &props);
        return props.vendorID;
    }

    // Engine scene graph (persistent draw lists)
    SceneGraph& sceneGraph() { return _sceneGraph; }
    // [MATSWEEP] PIN_RENDER, after the caller barrier: every material number the engine can still draw with (the kept
    // scene, this frame's lists, a prepared reflection capture). A new list of draws that lives past its frame goes here.
    void forEachDrawnMaterial(void (*fn)(void* ctx, MaterialHandle m), void* ctx) const;
    PaletteManager& paletteManager() { return _paletteManager; }
    std::recursive_mutex& paletteStateMutex() { return _paletteStateMx; }

    // OPENGIRL_PAL_SPARSE_PUSH: mark a palette's joint range dirty so its resident
    // joint-SSBO slot re-uploads that range on its next per-FIF draw. Called from
    // Renderer_PaletteUpdate[Range] (render thread). No-op under bump mode.
    void markPaletteDirty(uint32_t paletteId, uint32_t firstJoint, uint32_t count);
    // Reset the persistent palette-slot pool (resident map + per-FIF dirty sets +
    // pool high-water + exhaustion latch). Called from Renderer_PaletteClear on TP.
    // CPU-only (touches no device memory) — no GPU sync needed.
    void resetPalettePool();

    // S1a palette engine-side gather (OPENGIRL_PALGATHER_CPP, default-ON opt-out).
    // Register/clear a per-palette ROW-MAJOR worldMats source keyed by the
    // stable slot ptr (== getPalettePtr(pid) == dc.jointMatrices). Register
    // DEEP-COPIES src's [firstJoint, firstJoint+count) matrix rows into the
    // engine-owned _palGatherSrc storage — the caller's ptr is never retained
    // (general UAF fix, see _palGatherSrc decl). When present, updateJointSSBO
    // transposes the owned copy→col-major straight into the SSBO staging slot
    // (replacing the memcpy-from-heap), so the Haskell transpose bake + heap
    // memcpy are deleted. Miss ⇒ existing memcpy-from-heap (baked eye/lash
    // palettes, gather-OFF). Called from Renderer_PaletteUpdateGather / the
    // Haskell free sites. Render-thread only (CPU map mutation, no device work).
    void setPaletteGatherSrc(const float* slotKey, const float* src,
                             uint32_t firstJoint, uint32_t count);
    void clearPaletteGatherSrc(const float* slotKey);
    // S2g-ES.2 (authoritative flip): mark a palette GPU-authoritative for THIS frame
    // (batched compute writes its device slot directly) so updateJointSSBO skips its
    // CPU staging write/upload but KEEPS the _palResident slot + pool accounting. The
    // fed set is rebuilt every frame (cleared at the end of updateJointSSBO) — never
    // sticky. paletteAuthSlot resolves a palette id to its persistent device slot
    // joint offset (false = no resident slot this frame). Render-thread only.
    void markS2gFedPalette(uint32_t paletteId);
    void markS2gFedPaletteForBody(uint32_t paletteId);
    bool paletteAuthSlot(uint32_t paletteId, uint32_t* outJointOffset) const;
    // Post-frame fed-mark backstop (called from Renderer_AnimUnitFrameBoundary):
    // idempotent vs the normal end-of-updateJointSSBO clear; recovers marks a bailed
    // endFrame (early-return before updateJointSSBO) would otherwise leak forward.
    void clearS2gFedPalettes();
    // S2g-ES.2 precondition: the authoritative flip requires BOTH (a) the persistent
    // per-palette device slot pool (stable _palResident offsets) and (b) the DEVICE_LOCAL
    // staged-upload SSBO mode (the compute->vertex barrier is recorded there + _jointSSBO
    // carries TRANSFER_SRC for the oracle readback). If either is off/demoted the CPU must
    // stay authoritative (no stable/safe device slot to target) — the feed site folds this
    // into its skip decision so a broken-config combo never dead-palettes or races.
    bool s2gAuthUsable() const { return _palSparse && !_palSparseDisabled && _resources.ssboStagedDeviceLocal(); }
    // S1a oracle (OPENGIRL_PALGATHER_ORACLE=1, opt-in harness): note that Haskell
    // wrote the PaletteManager heap for this pid over [first,first+count) THIS frame
    // (ground truth), so the gather transpose fill may byte-compare staging vs heap
    // over the intersection of that range with the fill range.
    void notePaletteHeapWritten(uint32_t paletteId, uint32_t first, uint32_t count);

    // S40 Phase 3 RCA: VRAM budget query. Uses VK_EXT_memory_budget when
    // available (live driver-tracked usage + budget per heap), falls back
    // to vkGetPhysicalDeviceMemoryProperties for heap-size only when not.
    // Output units: MB. Each pointer optional; pass nullptr to skip a metric.
    // [GOV-DRIFT] (FIX12 Amendment 2 item 3a): the caller decides who may refresh the cache (see VramRefreshStats).
    enum class VramQueryCaller : uint8_t { Other = 0, TextureManager = 1 };
    void queryVRAMStats(uint32_t* outDeviceUsageMB,
                        uint32_t* outDeviceBudgetMB,
                        uint32_t* outHostUsageMB,
                        uint32_t* outHeapCount,
                        VramQueryCaller caller = VramQueryCaller::Other);
    // [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1): the device-local sums above AND one heap's own usage/budget, from
    // the SAME cached reading (queryVRAMStats' throttle does the refresh). False = no live per-heap data
    // (no VK_EXT_memory_budget, heap out of range, or zero usage yet).
    bool queryVRAMHeap(uint32_t heapIndex, VramHeapReading* out,
                       VramQueryCaller caller = VramQueryCaller::Other);
    // [GOV-DRIFT] the refresh counters + the cache's serial. Read-only, hs-render.
    VramRefreshStats vramRefreshStats() const;

    // S40 Phase 3 RCA spot-sample: emits `[S40-VRAM-SPOT-<label>] ...` line
    // to stdout with current VRAM stats. Always queries (bypasses env gate
    // + throttle); used for cohort start/end checkpoints to capture mechanism
    // (b) heap fragmentation evidence without per-frame overhead.
    void logVRAMSpotSample(const char* label);

private:
    // Shared Vulkan state
    VulkanContext _ctx;

    // Swapchain + depth buffer
    SwapchainManager _swapchain;

    // Deferred renderer (G-buffer, lighting, forward, legacy PBR pipeline)
    DeferredRenderer _deferred;

    // Frames-in-flight (fixes semaphore reuse validation warning)
    // SHARED-CLOCK: aliases the single source of truth (renderer_types.h).
    static constexpr int MAX_FRAMES_IN_FLIGHT = kEngineFramesInFlight;
    uint32_t _currentFrame = 0;
    bool _framePrepared = false;  // S25: true after prepareFrame(), reset by beginFrame()

    // Commands (one per frame-in-flight)
    VkCommandPool _frameCommandPool = VK_NULL_HANDLE;
    VkCommandBuffer _commandBuffers[MAX_FRAMES_IN_FLIGHT] = {};

    // Synchronization (one set per frame-in-flight)
    VkSemaphore _imageAvailableSemaphores[MAX_FRAMES_IN_FLIGHT] = {};
    VkSemaphore _renderFinishedSemaphores[MAX_FRAMES_IN_FLIGHT] = {};
    /* PRESENT-SLACK rung 12: render-finished is signalled by the frame submit and waited by vkQueuePresentKHR,
     * whose completion is tied to the IMAGE, not the frame slot -> one semaphore per swapchain image, indexed
     * by the acquired image (closes VUID-vkQueuePresentKHR-pWaitSemaphores-01294, previously masked only by
     * the one-image acquire slack). Rebuilt whenever the swapchain image count changes (device idle there). */
    std::vector<VkSemaphore> _renderFinishedPerImage;
    void ensureRenderFinishedPerImage();
    VkFence _inFlightFences[MAX_FRAMES_IN_FLIGHT] = {};
    // [UAF-WIT] g_gpuRecordStamp of the frame last submitted on each slot. Stored by the
    // submitting thread after vkQueueSubmit; read at that slot's fence wait (completed
    // stamp) and by uafPollFences on the destroy path.
    std::atomic<uint64_t> _uafSlotStamp[MAX_FRAMES_IN_FLIGHT] = {};
    void uafNoteSubmitted();
public:
    void uafPollFences();   // non-blocking fence status -> g_gpuCompletedStamp
private:

    // M6: Resource management
    ResourceManager _resources;
    VkDescriptorSet _sceneDescSet[MAX_FRAMES_IN_FLIGHT] = {};

    // Moon-texture arc (2026-07-05): static moon photo for sky.frag (binding 12).
    VkImage _moonImage = VK_NULL_HANDLE;
    VkDeviceMemory _moonMemory = VK_NULL_HANDLE;
    VkImageView _moonView = VK_NULL_HANDLE;
    VkSampler _moonSampler = VK_NULL_HANDLE;
    void initMoonTexture();
    // PIN_ENGINE: called only after prepareFrame retired the selected slot;
    // descriptor writes never race an in-flight command buffer.
    void updateCelestialTexturesForFrame();
    TexUUID _celestialSunId[MAX_FRAMES_IN_FLIGHT] = {};
    TexUUID _celestialMoonId[MAX_FRAMES_IN_FLIGHT] = {};
    TextureHandle _celestialSunHandle[MAX_FRAMES_IN_FLIGHT] = {};
    TextureHandle _celestialMoonHandle[MAX_FRAMES_IN_FLIGHT] = {};
    bool _celestialSunReady[MAX_FRAMES_IN_FLIGHT] = {};
    bool _celestialMoonReady[MAX_FRAMES_IN_FLIGHT] = {};
    VkDescriptorImageInfo _celestialPics[MAX_FRAMES_IN_FLIGHT][2] = {};   // the moon and the sun binding 12 holds: High's mirror draws the same
    // The region's own wave picture (binding 12, place 2): the one in use, and how much of the waves it makes (0 = our own waves).
    void updateWaterWavesForFrame();
    TexUUID _wavesShown{}, _wavesKept[4] = {};   // _wavesKept: the last ones shown, newest first; only these are pinned
    TextureHandle _wavesHandle[MAX_FRAMES_IN_FLIGHT] = {};
    VkImageView _wavesView[MAX_FRAMES_IN_FLIGHT] = {};
    float _wavesShare = 0.0f, _wavesClock = 0.0f;

    // M6: Per-frame submission state
    std::vector<DrawCommand> _opaqueDrawList;
    std::vector<DrawCommand> _transparentDrawList;
    // v2 Phase 2A Pivot B: parallel hash arrays mirroring the draw lists, indexed identically.
    std::vector<uint32_t> _opaqueDrawHashes;
    std::vector<uint32_t> _transparentDrawHashes;
    std::vector<uint32_t> _skinnedOpaqueDrawHashes;
    std::vector<uint32_t> _skinnedTransparentDrawHashes;
    CameraParams _frameCamera = {};
    EnvironmentParams _frameEnv = {};
    SkyParams _frameSky = {};
    WaterParams _frameWater = {};
    std::vector<LightData> _frameLights;
    bool _cameraSet = false;

    // P5b: Skinned draw lists
    std::vector<SkinnedDrawCommand> _skinnedOpaqueDrawList;
    std::vector<SkinnedDrawCommand> _skinnedTransparentDrawList;

    // P5c: Terrain draw list (batches declared after DrawBatch struct)
    std::vector<DrawCommand> _terrainDrawList;
    // Terrain distance cull (yeuph 2026-06-18): patches beyond this radius from the camera are
    // dropped at submit time. Default ~infinite so terrain draws-all until the first Haskell push
    // (never accidentally all-culled at startup). Set per frame via setTerrainDrawDistance.
    float _terrainDrawDistance = 1.0e9f;

    // P7d: Water draw list
    std::vector<DrawCommand> _waterDrawList;

    // P-HUD: HUD attachment draw list + camera + render infrastructure
    std::vector<DrawCommand> _hudDrawList;
    CameraParams _hudCamera = {};
    bool _hudCameraSet = false;
    VkRenderPass _hudRenderPass = VK_NULL_HANDLE;
    std::vector<VkFramebuffer> _hudFramebuffers;
    VkBuffer _hudSceneUBO[MAX_FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _hudSceneUBOMemory[MAX_FRAMES_IN_FLIGHT] = {};
    void* _hudSceneUBOMapped[MAX_FRAMES_IN_FLIGHT] = {};
    VkDescriptorSet _hudDescSet[MAX_FRAMES_IN_FLIGHT] = {};
    rp977::Selection _reflectionSelection;
    float _indoorBoxes[rp977::IndoorMax * rp977::IndoorFloats] = {};  // [INDOOR] POD, written by setIndoorBoxes
    uint32_t _indoorCount = 0;
    float _indoorK[2] = {1.0f, 1.0f};
    rp977::Owner _reflectionOwner;
    ShadowTicketLifecycle<MAX_FRAMES_IN_FLIGHT> _shadowTickets;
    std::shared_ptr<ShadowSourcePacket> _shadowCurrentSource;
    uint64_t _reflectionNativeRevision=0, _reflectionSkyRevision=0, _reflectionGeometryRevision=0;
    uint64_t _reflectionCallerGeometryRevision=0; // caller phase only; copied into EngineFrameJob
    std::atomic<bool> _reflectionCanPrepare{false};
    std::shared_ptr<const rp977::PreparedCapture> _reflectionCallerPending;
    void prepareReflectionCapture();
    void beginReflectionFrame();

    // HUD secondary command buffer cache: record once, re-execute until dirty
    VkCommandPool _hudCmdPool = VK_NULL_HANDLE;
    VkCommandBuffer _hudSecondaryCmdBuf[MAX_FRAMES_IN_FLIGHT] = {};
    // FIF-arm audit 2026-07-30: was `= {false, false}` — a two-element initializer on a
    // FIF-sized array. Benign (C++ value-initializes the tail to false, which is the
    // wanted value) but it is a comment-free encoding of "there are two frames"; `{}`
    // says the same thing at any depth.
    bool _hudSecondaryValid[MAX_FRAMES_IN_FLIGHT] = {};
    bool _hudReuseRequested = false;  // set by renderer_skip_hud_rebuild()
    bool _skipOverlay = false;        // set by renderer_skip_imgui_rebuild()

    // Shadow mapping (M4)
    ShadowSystem _shadow;
    ShadowSystem _farShadow; // same-tier independent far cascade

    // Shadow caching — skip shadow pass when scene is static
    bool _shadowMapValid = false;
    bool _farShadowMapValid = false;       // Has shadow been rendered at least once?
    bool _shadowDirty = true;           // Must re-render this frame?
    bool _shadowsOff = false;           // [SHADOWS-OFF] user setting; default = shadows on
    float _lastShadowSunDir[3] = {0, 0, 0};
    float _lastShadowCamXZ[2] = {0, 0};
    float _lastShadowCamY = 0;
    uint32_t _lastShadowOpaqueCount = 0;
    uint32_t _lastShadowSkinnedCount = 0;
    uint32_t _lastShadowTransparentCount = 0;  // FOLIAGE-ALPHA shadow v2: transparent pool casts shadows
    uint64_t _lastShadowAlphaSignature = 0; // Current alpha coverage, including texture views.
    uint32_t _shadowSkipCount = 0;      // Frames since last render (force rebuild at 60)
    uint32_t _shadowCacheHits = 0;      // For stats logging

    // S3 SHADOW-PASS witness (2026-08-01, task #40) — the owner reported whole frames
    // with no shading. A shadow pass that silently does not happen must never again be
    // invisible in the logs. BUILT counts frames where the pass was added to the render
    // graph; RAN counts frames where its execute lambda actually recorded commands.
    // built != ran is the dropout signature: the graph carried the pass but the frame
    // died between build and execute, while _shadowMapValid had already been set true.
    uint64_t _shadowPassBuilt   = 0;
    uint64_t _shadowPassRan     = 0;
    uint64_t _shadowPassSkipped = 0;   // suppressed by the cache (expected, not a fault)
    uint32_t _shadowMaxSkipRun = 0;    // [TEXANIM] longest run of consecutive skipped shadow frames (staleness bound witness)
    uint64_t _shadowCasterAccum = 0;   // sum of casters over RAN frames -> avg
    uint64_t _shadowDropoutSeen = 0;   // latched count of built-but-never-ran frames
    uint64_t _lastShadowWitnessEmit = 0;  // de-dupe the mod-N emit across repeat ticks
    Mat4 _cachedLightSpaceVP = {};
    Mat4 _liveFarLightSpaceVP = {};
    Mat4 _cachedFarLightSpaceVP = {};
    float _shadowFarHalf = 384.0f;      // VP used when shadow was last rendered
    // [ATM-HOIST] this frame's light[0] as packed by updateLightSSBO (direction, normalized), recorded
    // by updateSceneUBO and reused for the HUD UBO, which shares the light SSBO but not the sky fields.
    float _atmLight0Dir[3] = {0.0f, 1.0f, 0.0f};
    bool _atmLight0Directional = true;

    // ===================================================================
    // V1-b / V1-e / [SHADOW-VP] — board _NEXTRUNG_BOARD_2026-08-10.md  4
    // ===================================================================
    // V1-b: the 7-trigger `_shadowDirty` census. Each trigger is evaluated and
    // counted INDEPENDENTLY, before the OR at :6238 short-circuits — the OR
    // hides every trigger past the first true one, and " 2.1: does camMoved
    // dominate, or do the count triggers?" is precisely the question a
    // short-circuited OR destroys the evidence for. Unconditional: no flag,
    // both arms of every future A/B print the same lines (the M1 property).
    // One uint64 increment per trigger per frame; never per candidate.
    uint64_t _shTrigInvalid   = 0;   // !_shadowMapValid
    uint64_t _shTrigSun       = 0;   // sunChanged
    uint64_t _shTrigCam       = 0;   // camMoved (>1 m XZ)
    uint64_t _shTrigDraw      = 0;   // opaque count changed (post-hysteresis)
    uint64_t _shTrigSkinned   = 0;   // skinned count changed (post-hysteresis)
    uint64_t _shTrigTrans     = 0;   // transparent count changed (post-hysteresis)
    uint64_t _shTrigBackstop  = 0;   // _shadowSkipCount >= 60
    uint64_t _shTrigDrawRaw   = 0;   // opaque count changed, PRE-hysteresis
    uint64_t _shTrigSkinRaw   = 0;   // skinned count changed, PRE-hysteresis
    uint64_t _shTrigTransRaw  = 0;   // transparent count changed, PRE-hysteresis
    uint64_t _shCountsOnly    = 0;   // dirty frames where ONLY count triggers fired
    uint64_t _shDirtyFrames   = 0;   // frames _shadowDirty came out true
    uint64_t _shTotalFrames   = 0;   // frames the dirty block ran at all
    uint64_t _shHystDamped    = 0;   // count changes hysteresis suppressed
    // Per-arm dirty-rate tallies, so the ping-pong leg is read within one leg.
    uint64_t _shArmOnFrames = 0,  _shArmOnDirty = 0;
    uint64_t _shArmOffFrames = 0, _shArmOffDirty = 0;
    uint64_t _lastShTrigEmit = 0;

    // V1-e arm state. Resolved once from the environment on first use; the arms
    // differ ONLY in the two integers handed to shadowtrig::countTriggerFires.
    int      _shHystMode     = -1;    // -1 uninit; else shadowtrig::HystArm
    bool     _shHystPingPong = false; // alternate arms on frame parity, one process
    bool     _shHystArmOnThisFrame = true;
    uint32_t _shHystAbs      = 32;    // OPENGIRL_SHADOW_HYST_ABS
    uint32_t _shHystRelPm    = 200;   // OPENGIRL_SHADOW_HYST_REL_PM (2 % = 200)

    // [SHADOW-VP] oracle. _shadowDrawnVP is captured at the shadow pass's OWN
    // execute site, so the comparison is "does the lighting shader sample the
    // map with the matrix the map was DRAWN with" — not the tautology  4.4
    // literally asks for (:10190 memcpys the field it would be compared to).
    Mat4     _shadowDrawnVP = {};
    bool     _shadowDrawnVPValid = false;
    bool     _shadowVpNegCtl = false;  // OPENGIRL_SHADOW_VP_NEGCTL=1
    uint64_t _shVpReuseFrames = 0;     // non-vacuity: must be > 0
    uint64_t _shVpMismOn  = 0;         // mismatches on the hysteresis-ON arm
    uint64_t _shVpMismOff = 0;         // mismatches on the hysteresis-OFF arm

    // ── FIX 2 (2026-08-10): the shadow-VP cache refresh must see the CURRENT frame ──
    // updateSceneUBO() is called at :6173; _shadowDirty for THIS frame is not computed
    // until :6362. The `if (_shadowDirty)` guard at :10483 therefore branched on the
    // PREVIOUS frame's dirty state, one frame out of phase with the shadow rebuild:
    //   dirty(N-1) -> clean(N): the cache is refreshed to VP(camera N) while the map
    //     still holds content drawn with VP(camera N-1). The light VP is snapped to a
    //     24 m SHADOW_GRID, so one wrong refresh POISONS EVERY LATER REUSE FRAME until
    //     the next rebuild (V1 leg C1: 350 mismatches from 81 rebuilds). This is the
    //     half [SHADOW-VP] sees. Convicted: vpMismOff 5/1002 motion, 0/5259 settled.
    //   clean(N-1) -> dirty(N): the cache is NOT refreshed, so the map is DRAWN with a
    //     stale VP centred up to one grid cell behind the camera. Both sides agree, so
    //     the oracle is blind to it — the silent half of the same defect.
    //
    // ⚠ THE FIX DOES NOT MOVE EITHER CALL SITE, and that is a deliberate, flagged
    // deviation from "just reorder". There is a genuine CYCLE: updateSceneUBO() bridges
    // _frameSky -> _frameEnv.sunDirection (:10408-10430) and the dirty block's
    // `sunChanged` trigger READS _frameEnv.sunDirection (:6331-6335). Hoisting either
    // call past the other silently makes a SECOND trigger read stale data. So the
    // DECISION moves, not the calls: updateSceneUBO() stashes the live VP here and (on
    // the fixed arm) leaves _cachedLightSpaceVP alone; applyShadowVpCachePolicy() runs
    // the guard against the current frame's _shadowDirty immediately after :6362 and
    // republishes the 16 floats into the already-written scene UBO. lightSpaceVP is the
    // ONLY UBO field that depends on _shadowDirty, the UBO is persistently mapped, and
    // its command buffer is not submitted until :7585 — so a 64-byte republish is
    // exactly the whole correction, ordered before both the shadow pass (:6639) and the
    // oracle (:6435).
    //
    // Default-ON. OPENGIRL_SHADOW_VP_ORDER=0 retreats to the exact master path.
    Mat4     _liveLightSpaceVP = {};   // this frame's freshly computed, texel-snapped VP
    bool     _shVpOrderFix  = true;    // opt-out OPENGIRL_SHADOW_VP_ORDER=0
    bool     _shVpOrderInit = false;
    bool     _shadowDirtyPrev = false;
    uint64_t _shVpRepublish = 0;       // frames the fix refreshed + republished
    uint64_t _shVpDiverge   = 0;       // frames where _shadowDirtyPrev != _shadowDirty:
                                       // EXACTLY the class where old and new orderings
                                       // disagree. Counted on BOTH arms — it is the
                                       // anti-vacuity proof that vpMismOff==0 means
                                       // something (arc1e 2.4: an oracle that reads 0
                                       // must be proven live, not proven quiet).
    uint64_t _shVpFixFrames = 0;
    void applyShadowVpCachePolicy();

    // V1-f: GPU-span integrity guard ( 1.3.1's belt-and-braces).
    // frameSubmits counts vkQueueSubmit of the FRAME command buffer (bar P7
    // is judged on this: == 1 every frame). auxSubmits counts one-shot submits
    // on the same graphics queue from upload paths — the mid-frame CPU
    // dependency class the guard exists for, named instead of lumped.
    uint32_t _frameSubmitsThisFrame = 0;
    uint32_t _frameSubmitsPublished = 0;
    uint32_t _auxSubmitsPublished   = 0;
    uint64_t _auxSubmitsAtFrameStart = 0;
    // Ungated ts[1]-ts[0]. The gated _gpuTiming.shadowMs stays exactly as it is
    // ( 1.3.1 / flicker-arc Fix-1); this ships BESIDE it so the cached-frame
    // bubble can be decomposed instead of assumed.
    float    _gpuShadowRawMs = 0.0f;
    float    _gpuBubbleMs    = 0.0f;   // span - sum(6 passes), RAW shadow term

    // Render graph (M4)
    RenderGraph _renderGraph;

    // M9: Post-processing (bloom/HDR/composite)
    PostProcessing _postProcess;

    // M10: IBL
    IBLSystem _ibl;

    // M8: ImGui overlay
    OverlaySystem _overlay;

    // P5c: Terrain
    TerrainSystem _terrain;

    // Particle system (GPU compute simulation + billboard rendering)
    ParticleSystem _particles;
    // Cloud placeholder: stable map from avatar UUID (16 raw bytes) -> particle source
    // handle. Diffed each frame by syncCloudParticleSources so a held avatar keeps ONE
    // source (repositioned via updateSource) instead of churning create/destroy.
    std::unordered_map<std::string, ParticleSourceHandle> _cloudSources;

    // P11 Step 5: UI renderer (Vulkan UI render pass)
    UIRenderer _uiRenderer;
    bool _sceneRecorded = false;
    bool _deferSubmit = false;         // when true, endFrame stops after recording
    uint32_t _acquiredImageIndex = 0;  // saved by recordScene for submitAndPresent

    // P12e-mt: Multi-threaded command buffer recording
    // Per-worker-thread command pool + secondary command buffer, double-buffered per frame
    // [PARREC-FIX 2026-12-11] Secondaries per worker are sized at init so the frame total is
    // >= MT_RP_PASS_BUDGET: per worker = max(MT_SECONDARIES_PER_WORKER, ceil(budget / workers)),
    // capped at MT_SECONDARY_CAP. 6+ workers keep 4 (unchanged); 4 -> 6, 3 -> 8, 2 -> 12, 1 -> 24.
    // Today's graph has at most 18 passes (12 addPass sites, bloom 3 x 2). Was a fixed 4 per worker,
    // which on a 4-thread CPU (3 workers = 12) fell short of a 14-pass frame and Phase 4 executed a
    // NULL secondary (NVIDIA AV). Phase 4 also records any unassigned render pass inline on the primary.
    static constexpr uint32_t MT_SECONDARIES_PER_WORKER = 4;  // per-worker floor
    static constexpr uint32_t MT_RP_PASS_BUDGET = 24;         // per-frame total, > 18-pass graph max
    static constexpr uint32_t MT_SECONDARY_CAP = 24;          // array capacity per worker
    struct WorkerCmdState {
        VkCommandPool pool = VK_NULL_HANDLE;
        VkCommandBuffer cmdBuffers[MT_SECONDARY_CAP] = {}; // pre-allocated secondaries
        uint32_t cmdBufferCount = 0; // how many are actually allocated (= _mtSecPerWorker)
    };
    uint32_t _mtSecPerWorker = MT_SECONDARIES_PER_WORKER; // decided once in initWorkerCommandPools()
    static constexpr uint32_t MT_MAX_WORKERS = 8; // max worker threads for cmd recording
    uint32_t _mtWorkerCount = 0; // actual worker count (= min(hw_threads-1, MT_MAX_WORKERS))
    WorkerCmdState _workerCmdState[MAX_FRAMES_IN_FLIGHT][MT_MAX_WORKERS] = {};
    bool _mtCommandRecording = true; // feature flag: parallel cmd recording
    float _mtCmdRecordSerialMs = 0.0f;   // timing: serial path
    float _mtCmdRecordParallelMs = 0.0f; // timing: parallel path
    float _mtDispatchMs = 0.0f;          // timing: dispatch + pool reset
    float _mtWorkerWaitMs = 0.0f;        // timing: waiting for workers
    float _mtPrimaryExecMs = 0.0f;       // timing: primary barrier+execute
    float _mtGetPassesMs = 0.0f;         // timing: getPassesForParallelExec
    float _mtPoolResetMs = 0.0f;         // timing: vkResetCommandPool × N
    float _mtSecAllocMs = 0.0f;          // timing: secondary allocation
    uint32_t _lastPassCount = 0;         // render graph pass count for logging
    // [PARREC] per-frame-cheap sanity counter for the parallel command-recording path.
    // _mtSecRecordedLast = secondaries actually dispatched to workers this frame;
    // _mtRpExpectedLast  = render-pass passes the graph produced this frame.
    // When parallel recording is healthy these are EQUAL. A shortfall means the
    // round-robin ran out of pre-allocated secondaries (the fallback `break` at the
    // Phase-1 assign loop) and passes were silently dropped from the primary — i.e.
    // a black/partial frame. Surfaced once at startup + on any mismatch (see endFrame).
    uint32_t _mtSecRecordedLast = 0;

    // L0 (JOBSYS design 2026-08-05): per-worker RECEIPT counter. §2.3 asked whether the
    // 8 vk-cmd-worker threads actually get work — they are ledger-named yet essentially
    // absent from the top-16 CPU ranking. Dispatch assigns round-robin over the number of
    // RENDER-PASS passes (`wIdx = assigned % _mtWorkerCount`, vk_engine.cpp:6715), so if a
    // frame has fewer render passes than workers, the high-index workers NEVER wake. This
    // counts what each worker actually claimed and recorded — receipt, not assignment.
    // Incremented inside the _workerMtx block the worker already takes to mark an item
    // done, so it costs nothing and needs no atomic.
    uint64_t _parrecItemsRecv[MT_MAX_WORKERS] = {};
    // Prints [PARREC-WORK] on the thread-ledger window cadence and resets the counters.
    void parrecCensusTick(uint64_t frameCount);
    uint32_t _mtRpExpectedLast  = 0;
    bool     _mtParEnvChecked   = false; // OPENGIRL_ENGINE_PARREC opt-out resolved once

    // Thread pool for command buffer recording
    std::vector<std::thread> _workerThreads;
    std::mutex _workerMtx;
    std::condition_variable _workerCV;
    std::condition_variable _workerDoneCV;
    std::atomic<bool> _workerShutdown{false};
    // Per-frame work items for worker threads
    struct WorkItem {
        VkCommandBuffer secondary;
        VkRenderPass renderPass;
        VkFramebuffer framebuffer;
        uint32_t subpass;
        uint32_t assignedWorker; // which worker thread should process this
        std::function<void(VkCommandBuffer)> callback;
        bool ready = false;
        bool done = false;
    };
    std::vector<WorkItem> _workItems;
    uint32_t _workItemsDispatched = 0;
    std::atomic<uint32_t> _workItemsDone{0};

    void initWorkerCommandPools();
    void cleanupWorkerCommandPools();
    void workerThreadFunc(uint32_t threadIndex);

    // P11 Step 5: CPU timing saved across recordScene/submitAndPresent split
    LARGE_INTEGER _cpuFreqSaved = {};
    LARGE_INTEGER _cpuStartSaved = {};
    LARGE_INTEGER _cpuAfterFenceSaved = {};
    LARGE_INTEGER _cpuAfterSSBOSaved = {};
    // C1 instrument fix (2026-07-29): the REAL vkWaitForFences span, measured inside
    // prepareFrame(). endFrameBody()'s _cpuAfterFenceSaved-_cpuStartSaved window only
    // contains the wait at depth 0/1; at the DEFAULT depth=2 prepareFrame() has already
    // run via Renderer_PrepareFrame and that window brackets an empty branch test.
    float _fenceWaitMsSaved = 0.0f;
    // [FSPAN] 2026-08-11 per-mechanism spans inside prepareFrame(). See getFenceSpans().
    // Written on the render thread in prepareFrame, read same-frame by the trace.
    float _fspanHandoffMs   = 0.0f;  // engine-thread join
    float _fspanFenceMs     = 0.0f;  // vkWaitForFences (mirrors _fenceWaitMsSaved, unlagged)
    float _fspanAtlasMs     = 0.0f;  // processPendingAtlasCopies -> vkQueueWaitIdle
    float _fspanOtherMs     = 0.0f;  // rest of prepareFrame, by difference
    // NEGCTL (OPENGIRL_FSPAN_NEGCTL=1): report atlasDrain as 0 WITHOUT folding its time
    // into prepOther, so the Haskell-side tiling residual must go non-zero and positive
    // on frames where the drain fired. A NEGCTL arm that still tiles proves the spans
    // are not wired to the paths they claim to measure. Resolved once, at first use.
    int   _fspanNegctl      = -1;
    // [NFLIGHT] 2026-08-11 IN-FLIGHT CENSUS -- the count-primary for the 2->3 depth change.
    // Immediately before the prepareFrame fence wait, count how many of the
    // MAX_FRAMES_IN_FLIGHT slot fences are UNSIGNALED (VK_NOT_READY = still executing on
    // the GPU). That is the true number of frames in flight at that instant, MEASURED --
    // not the compiled constant read back, which would be tautological. A depth-3 build
    // that never observes census==3 has not actually deepened the pipeline.
    // Cost: MAX_FRAMES_IN_FLIGHT vkGetFenceStatus calls/frame (~1us). Present in BOTH
    // arms of the A/B by construction, so it cannot confound the comparison.
    uint64_t _nflightCensus[MAX_FRAMES_IN_FLIGHT + 1] = {};  // histogram, index = in-flight count
    uint64_t _nflightMaxSeen = 0;
    // P12e-perf: Sub-breakdown QPC probes (saved for split-frame)
    LARGE_INTEGER _cpuAfterRGBuildSaved = {};   // after render graph build + compile
    LARGE_INTEGER _cpuAfterTexCopySaved = {};   // after recordPendingTextureCopies
    LARGE_INTEGER _cpuAfterRecordingSaved = {}; // after MT/serial recording (excludes overhead)
    LARGE_INTEGER _cpuAfterHudSaved = {};       // after HUD render pass (before ImGui)
    LARGE_INTEGER _cpuAfterImguiSaved = {};     // after ImGui overlay
    LARGE_INTEGER _cpuAfterTimestampsSaved = {}; // after readTimestampResults
    LARGE_INTEGER _cpuBeforeAcquireSaved = {};  // before vkAcquireNextImageKHR
    LARGE_INTEGER _cpuAfterAcquireSaved = {};   // after vkAcquireNextImageKHR

    // S44: Hi-Z occlusion culling
    HiZSystem _hiZ;
    GpuDecimateSystem _gpuDecimate;  // R7.1 GPU grid-weld decimation
    // M1b-1: GPU BC7 (mode 6) encoder — transcodes decoded RGBA staging into BC7
    // block buffers for ¼-VRAM compressed textures. Owned here next to _hiZ; init'd
    // after _resources.init + _supportsBC7 established, wired into _resources via
    // setBC7Encoder. Disables itself (ready()==false) if its .spv is missing.
    BC7Encoder _bc7;
    // S46: Temporal hysteresis — tracks consecutive occluded frames per draw identity.
    // Key = hash of (worldCenter, firstIndex, indexCount). Value = consecutive occluded count.
    //
    // ── [WALLSFIX RUNG 2, 2026-08-17] `lastSeen` and why the wholesale wipe had to go ──
    // These maps used to be `clear()`ed outright every 600 frames as stale-key hygiene.
    // That is correct for hygiene and catastrophic for the latch: HYSTERESIS_FRAMES = 3,
    // so on the two frames after a wipe every key sits at count 1 then 2 and NOTHING is
    // culled. The owner saw that as a 2-frame "blink" at every 600-boundary — it was the
    // wrongly-culled walls flashing into truth (_BLINK_3601_IDENT_2026-08-17.md).
    // Carrying `lastSeen` lets stale keys be evicted BY AGE without ever resetting a live
    // latch. A key is erased outright the moment its draw is not occluded, so entries only
    // go stale when the draw stops being submitted at all.
    struct OcclLatch {
        uint8_t  count    = 0;   // consecutive occluded frames
        uint32_t lastSeen = 0;   // frame number of the last touch — the eviction clock
    };
    std::unordered_map<uint64_t, OcclLatch> _occlusionHistory;
    std::unordered_map<uint64_t, OcclLatch> _terrainOcclusionHistory;   // S50: separate from opaque
    std::unordered_map<uint64_t, OcclLatch> _transparentOcclusionHistory; // S50: separate from opaque
    // Sweep cadence and staleness threshold. Sweeping on the old wipe's period keeps the
    // amortised cost identical (one O(n) pass per 600 frames, exactly what clear() was).
    static constexpr uint32_t OCCL_SWEEP_PERIOD = 600;
    static constexpr uint32_t OCCL_STALE_FRAMES = 300;
    uint64_t _occlEvictedCum = 0;   // keys evicted by age, cumulative (bar B7)
    // Never cull against an occluder nearer than this. Restores the documented intent of
    // the guard whose hardcoded depth constant (0.70f == 0.143 m) made it inert.
    static constexpr float HIZ_NEAR_GUARD_METRES = 7.0f;
    bool _hizNearGuardInit = false;
    bool _hizNearGuard     = true;  // opt-out OPENGIRL_HIZ_NEARGUARD=0
    bool     _hizAgeEvictInit = false;
    bool     _hizAgeEvict     = true;   // opt-out OPENGIRL_HIZ_AGEEVICT=0 restores the wipe
    // Evict every entry untouched for OCCL_STALE_FRAMES. Returns the number erased.
    template <typename M>
    static size_t occlEvictStale(M& m, uint32_t now) {
        size_t n = 0;
        for (auto it = m.begin(); it != m.end(); ) {
            if (now - it->second.lastSeen > OCCL_STALE_FRAMES) { it = m.erase(it); n++; }
            else ++it;
        }
        return n;
    }
    uint32_t _hizCulledThisFrame = 0;
    uint32_t _hizCulledTerrainThisFrame = 0;   // S50
    uint32_t _hizCulledTransparentThisFrame = 0; // S50

    // ── [HIZNP] near-point fix arm state + its standing oracle ──────────────────
    // FIX (hi_z_system.cpp): the occlusion verdict is taken at the bounding sphere's
    // NEAR point instead of its centre. Default-ON; OPENGIRL_HIZ_NEARPOINT=0 retreats.
    // The oracle counts the false-occlusion class either way: if the compare ever goes
    // back to the centre, `sav` stops matching `dis` and `dis` goes non-zero. The oracle
    // and its per-frame [HIZNP] line are LEG-ONLY, DEFAULT OFF (OPENGIRL_HIZNP=1 arms
    // them; 2026-12-14): every frame printed + fflushed in every user's log, menu included.
    // Resolved once in initLogicalDevice, before the first frame (see there).
    bool     _hizNPFix    = true;    // opt-out OPENGIRL_HIZ_NEARPOINT=0
    bool     _hizNPArmed  = false;   // oracle + heartbeat; opt-IN OPENGIRL_HIZNP=1 (leg-only)
    bool     _hizNPInit   = false;
    uint64_t _hizNPTests  = 0;       // tests with the oracle attached, this frame
    uint64_t _hizNPOccl   = 0;       // CENTRE verdict = occluded, this frame
    uint64_t _hizNPDis    = 0;       // production verdict occluded AND near point visible
    uint64_t _hizNPSav    = 0;       // centre would cull, near point keeps = what the fix saves
    uint64_t _hizNPSavCull= 0;       // of those, the ones the 3-frame hysteresis would have
                                     // matured (COUNTERFACTUAL on the fixed arm — see below)
    uint64_t _hizNPBin[4]  = {0,0,0,0};  // sav     by dist: [0,20) [20,50) [50,128) [128,inf)
    uint64_t _hizNPCBin[4] = {0,0,0,0};  // savCull by dist, same bins
    uint64_t _hizNPDisCum  = 0;      // cumulative dis — the fixed arm's bar reads EXACTLY 0
    uint64_t _hizNPSavCum  = 0;
    // Shadow hysteresis: master's 3-frame rule applied to the CENTRE verdict, so
    // `savCull` can be reported on the fixed arm where the real history never
    // accumulates (the draw is not occluded there, so the real map erases it).
    // ⚠ COUNTERFACTUAL: the fixed arm draws more, so its depth pyramid is not master's.
    // The exact number lives on the retreat arm, where savCull == the real hizCulled
    // contribution. Reported as an estimate, never as master's own count.
    std::unordered_map<uint64_t, OcclLatch> _hizNPSavHistory;
    struct HizNPRecur { uint32_t frames = 0; uint32_t culledFrames = 0; float lastDist = 0.0f;
                        float lastNdcZ = 0.0f; float lastNdcZNear = 0.0f; float lastPyr = 0.0f; };
    std::unordered_map<uint64_t, HizNPRecur> _hizNPRecur;
    uint64_t _hizNPRecurCleared = 0;
    void hizNPRecord(uint64_t key, const HiZSystem::NearPointOracle& o, bool culledCf);

    // ── [BLINKSET] 2026-08-17 blink-identification. LEG-ONLY (OPENGIRL_BLINKSET=1),
    // DEFAULT OFF. Throwaway diagnostic scaffolding — delete with the specimen.
    //
    // WHY IT EXISTS: `_occlusionHistory` (+ the terrain/transparent siblings) is WIPED
    // every 600 frames at vk_engine.cpp's "periodic cleanup". The opaque and transparent
    // lanes both require count >= HYSTERESIS_FRAMES(3) to cull, so the two frames after
    // each wipe cull NOTHING and every Hi-Z-occluded draw is admitted. That is the
    // owner's 2-frame "blink-in". This instrument dumps, on the LAST fully-culling frame
    // before a wipe (frame % 600 == 599), the exact set that will pop in — with LIDs,
    // world position, distance and SCREEN position so the dump can be matched pixel-for-
    // pixel against the blink-catcher BMPs.
    bool _blinkSetInit = false;
    bool _blinkSetArmed = false;
    struct BlinkRec { uint32_t lid; uint32_t hash; uint32_t idx; uint32_t indexCount;
                      uint32_t material; float wc[3]; float radius; float dist;
                      float px; float py; float pr;
                      // [WALLSFIX] what the test actually compared, so a culled row can be
                      // adjudicated: occluder distance = 0.10001/pyr - (near/far term).
                      float ndcZ; float ndcZNear; float pyrCentre; float pyrDepth;
                      uint32_t mip; };
    std::vector<BlinkRec> _blinkOpaqueRecs;
    std::vector<BlinkRec> _blinkTransparentRecs;
    std::vector<uint32_t> _opaqueDrawLids;        // synced from SceneGraph::committedOpaqueLids()
    std::vector<uint32_t> _transparentDrawLids;   // synced from SceneGraph::committedTransparentLids()
    void blinkSetNote(std::vector<BlinkRec>& out, const DrawCommand& cmd, size_t idx,
                      const std::vector<uint32_t>& lids, const std::vector<uint32_t>& hashes,
                      const float viewProj[16], const float camPos[3],
                      const HiZSystem::NearPointOracle& o);

    // ── [HIZTILE] conservative footprint window for the pyramid lookup (2026-08-11) ──
    // Master sampled a 2x2 MIN anchored at floor(u): biased a half texel in +u/+v, and
    // too small to cover the sphere's screen footprint. The window JUMPED a whole texel
    // when u crossed an integer => discontinuous verdict from an arbitrarily small camera
    // rotation. `tileSav` is the population the footprint window keeps and master's
    // window culled; it can never be negative (the subset proof in hi_z_system.h).
    bool     _hizTileInit     = false;     // own init block — see the ⚠ in vk_engine.cpp
    bool     _hizTileAnchor   = true;      // opt-out OPENGIRL_HIZ_TILE_ANCHOR=0
    bool     _hizTileNegCtl   = false;     // OPENGIRL_HIZ_TILE_NEGCTL=1 => window collapses
    uint64_t _hizTileSav      = 0;         // this frame
    uint64_t _hizTileSavCull  = 0;         // …of those, the ones the 3-frame latch matured
    uint64_t _hizTileBin[4]   = {0,0,0,0}; // by dist [0,20) [20,50) [50,128) [128,inf)
    uint64_t _hizTileSavCum   = 0;         // ★ NEGCTL bar: must be EXACTLY 0 under negctl
    // Shadow hysteresis for tileSavCull — same necessity as _hizNPSavHistory: the real
    // _occlusionHistory erases these keys every frame (production keeps the draw), so
    // reading it would make savCull ~0 by construction. ⚠ COUNTERFACTUAL on the fixed arm.
    std::unordered_map<uint64_t, uint8_t> _hizTileSavHistory;

    // ── [WALLSFIX] mip-0 pyramid REGISTRATION fix + its [HIZIDX] oracle (2026-08-17) ──
    // The pyramid is swapchain-sized, so mip 0 is the SAME size as the depth buffer — but
    // the build loop ran the 2x2 MIN reduce there too, storing a 2x downsample at 1x
    // indices. Mip-L texel p then described screen 2^(L+1)*p while testOcclusion indexed
    // it as 2^L*p: every read came from twice the screen coordinate, and CLAMP_TO_EDGE
    // made the right/bottom halves a replicated copy of the screen's last column/row.
    // See hi_z_system.h setMip0Copy() and _WALLSFIX_PREREG_2026-08-17.md §1.
    bool     _hizMip0Init  = false;         // own init block — see the ⚠ at [HIZTILE]
    bool     _hizMip0Copy  = true;          // opt-out OPENGIRL_HIZ_MIP0=0 (the control arm)
    bool     _hizIdxArmed  = false;         // leg-only oracle, OPENGIRL_HIZIDX=1
    uint64_t _hizIdxTests  = 0;             // oracle evaluations this frame
    uint64_t _hizIdxSaved  = 0;             // production culls AND the halved index keeps
    uint64_t _hizIdxRight  = 0;             // …of those, on the right/bottom half of screen
    uint64_t _hizIdxLeft   = 0;             // …of those, on the valid top-left quadrant
    uint64_t _hizIdxBin[4] = {0,0,0,0};     // saved by dist [0,20) [20,50) [50,128) [128,inf)
    uint64_t _hizIdxSavCum = 0;

    // ── [LAMPORD] RUNG 3's bar B9. LEG-ONLY, DEFAULT OFF (OPENGIRL_LAMPORD=1). ────────
    // Per-object hash of the sorted FACE SEQUENCE, compared frame to frame. With a merely
    // strict-weak comparator this goes nonzero whenever the transparent list resizes; with
    // a total order it must be exactly 0 for every object present in both frames.
    // Throwaway scaffolding — delete with the specimen.
    // ── [WALLSFIX RUNG 3] intra-object face-order polarity ────────────────────────────
    // The total order fixed the FLICKER; the polarity decides WHICH of the two historical
    // appearances it freezes on. Owner gated ascending as wrong ("cut off") on 2026-08-17,
    // so descending — back-to-front within the object — is the default.
    // ⚠ CALIBRATION SELECTOR, TO BE COLLAPSED ONCE HE CONFIRMS: OPENGIRL_TRNORDER=asc
    // restores ascending. Delete the knob and hardcode the winner after his gate.
    // 0 = none (RETREAT: distance only, no tiebreak -- the pre-fix comparator, and the
    // power control that proves [LAMPORD] can see a reshuffle at all), 1 = asc, 2 = desc.
    bool     _trnOrderInit = false;
    int      _trnOrderMode = 2;
    bool     _trnOrderDesc = true;
    // ── [RUNG 3b] PARKED EXPERIMENT — DEFAULT OFF, OPT-IN `OPENGIRL_TRNFACECTR=1` ──────
    // ⚠ This is NOT a shipped feature deliberately left off (which CLAUDE.md forbids). It
    // is an UNPROVEN experiment parked mid-investigation: per-FACE centroid as the
    // transparent sort's primary key, to give intra-object translucent order a
    // VIEW-DEPENDENT solution. Mechanism is sound and the plumbing works, but its one leg
    // (2026-08-17, `wf_facectr`) was AMBIGUOUS and the owner's gate window closed before it
    // could be judged. It is off so the merge candidate is exactly what his eyes approved.
    //
    // ⏳ DECIDE OR DELETE at the next lamp session — do not let it rot. Full
    // characterisation, including what the next session should try, is the KNOWN ISSUE
    // section of _WALLSFIX_RESULT_2026-08-17.md §4ter.
    bool     _trnFaceCentroid = false;
    std::vector<std::array<float, 3>> _trnFaceCtr;   // world face centres, parallel to list
    std::vector<size_t>               _trnPerm;      // sort permutation
    std::vector<DrawCommand>          _trnPermScratch;
    std::vector<uint32_t>             _trnPermScratchU;

    // Exact-tie comparison lives in transparent_order.h so production and the
    // G2B-D witness consume one n-independent contract (PIN_SEQ).
    // Apply _trnPerm to the transparent draw list AND its parallel arrays. The old in-place
    // std::sort reordered the draws while _transparentDrawHashes / _transparentDrawLids
    // stayed put, so every transparent hover hash written to uuidHashSSBO belonged to a
    // different face. Same family as the opaque cull-erase skew; fixed here for free.
    void applyTransparentPermutation() {
        const size_t n = _trnPerm.size();
        if (n == 0) return;
        _trnPermScratch.resize(n);
        for (size_t i = 0; i < n; i++) _trnPermScratch[i] = _transparentDrawList[_trnPerm[i]];
        _transparentDrawList.swap(_trnPermScratch);
        if (_transparentDrawHashes.size() == n) {
            _trnPermScratchU.resize(n);
            for (size_t i = 0; i < n; i++) _trnPermScratchU[i] = _transparentDrawHashes[_trnPerm[i]];
            _transparentDrawHashes.swap(_trnPermScratchU);
        }
        if (_transparentDrawLids.size() == n) {
            _trnPermScratchU.resize(n);
            for (size_t i = 0; i < n; i++) _trnPermScratchU[i] = _transparentDrawLids[_trnPerm[i]];
            _transparentDrawLids.swap(_trnPermScratchU);
        }
    }
    bool     _lampOrdInit  = false;
    bool     _lampOrdArmed = false;
    uint64_t _lampOrdChangedCum = 0;
    std::unordered_map<uint64_t, uint64_t> _lampOrdCur;
    std::unordered_map<uint64_t, uint64_t> _lampOrdPrev;
    // Fold one draw's registration verdict. No-op unless the oracle is armed.
    inline void hizIdxRecord(const HiZSystem::NearPointOracle& o) {
        if (!_hizIdxArmed || !o.idxEvaluated) return;
        _hizIdxTests++;
        if (!o.idxSaved) return;
        _hizIdxSaved++;
        // The mis-registered pyramid reads content at 2x the screen coordinate, so draws
        // past the half-way point read edge-replicated data. Split on that boundary.
        if (o.screenX * 2.0f >= static_cast<float>(_swapchain.renderExtent().width) ||
            o.screenY * 2.0f >= static_cast<float>(_swapchain.renderExtent().height)) _hizIdxRight++;
        else _hizIdxLeft++;
        const int b = o.dist < 20.0f ? 0 : (o.dist < 50.0f ? 1 : (o.dist < 128.0f ? 2 : 3));
        _hizIdxBin[b]++;
    }

    // ── [HIZBAND] owner's-band presence probe — LEG-ONLY, DEFAULT OFF ──────────────
    // OPENGIRL_HIZBAND=1. Throwaway diagnostic scaffolding under the debug exemption to
    // the ship-default-on rule (CLAUDE.md): it costs two extra O(n) passes over the
    // opaque list per frame. DELETE once the specimen is closed. Tracks, per draw key at
    // 15-25 m (the owner's newly-specified 17-21 m band, widened), how many frames the
    // draw was OFFERED to Hi-Z vs how many it SURVIVED — keptRate, the owner's-band
    // metric. Presence must be counted on skip frames too, which is why it is a separate
    // pass and not folded into the remove_if.
    bool     _hizBandArmed = false;
    bool     _hizBandInit  = false;
    // `lastPresentFrame` is load-bearing, not bookkeeping: pass 2 walks ALL survivors, so
    // without it a key that was in band on an EARLIER frame but is out of band now would
    // still be credited a `kept`, inflating the very rate P2 scores. Credit only keys pass
    // 1 offered on THIS frame.
    struct HizBandKey { uint32_t present = 0; uint32_t kept = 0;
                        uint64_t lastPresentFrame = UINT64_MAX; float lastDist = 0.0f; };
    std::unordered_map<uint64_t, HizBandKey> _hizBand;
    std::vector<uint64_t> _hizBandScratch;   // in-band keys offered this frame
    uint64_t _hizBandCleared = 0;

    // [HIZWATCH] / [HIZGATE] were the leg-only instruments (the ten convicted draw keys,
    // and the gate-input telemetry that checked the "neither the 5000 rank cut nor the
    // 2500 skipHiZCulling flip can be moved by this fix" claim). Both were throwaway and
    // are DELETED at merge, per _HIZNP_FIX_PREREG_2026-08-10.md §2.2. Their verdicts are
    // banked in _HIZNP_FIX_RESULT_2026-08-10.md §4 and §6. [HIZNP] above is what stays.

    // Sky system
    SkySystem _sky;

    // Portal effect (TP animation)
    PortalEffect _portalEffect;

    // GPU culling + indirect draw
    GPUCulling _gpuCulling;
    IndirectDrawManager _indirectDraw;

    // Engine-owned scene graph (persistent draw lists, delta updates)
    SceneGraph _sceneGraph;
    PaletteManager _paletteManager;

    // Upscale pass (FSR RCAS)
    UpscalePass _upscale;

    // SSAO
    SSAOSystem _ssao;
    bool _ssaoEnabled = false;
    // [VOLUMETRIC V1 2026-10-03] volumetric light beams (default-ON, opt-out
    // OPENGIRL_VOLUMETRIC=0). Initialised only when on; isReady() gates the graph pass.
    VolumetricSystem _volumetric;
    WaterHigh _waterHigh;           // exists only while High is chosen (Settings > Water quality)
    void resizeWaterHigh();
    bool _waterHighChosen = false;  // the setting: High starts again at the next size if a window's size stopped it
    bool _waterHighDrawn = false;   // was the last recorded frame drawn with it
    // OPENGIRL_GPU_SKIN_SPLIT — engine-side runtime gate for the updateJointSSBO
    // FILL path. Read once from env at init so it agrees with the pipeline spec
    // constant (both read OPENGIRL_GPU_SKIN_SPLIT). OFF ⇒ second dedup map untouched,
    // binding 10/11 stay zero-init ⇒ byte-identical to the legacy fill.
    bool _gpuSkinSplit = false;
    uint32_t _invBindCountLast = 0;   // split-staging: live invBind mat4 count this frame

    // [MATREUSE] 2026-07-31 — _MATRICES_REUSE_DESIGN_2026-07-31.md, INC-1 + INC-2.
    // Both DEFAULT-ON; the env vars are opt-OUT kill switches for bisect, each
    // restoring exactly the copy it deletes:
    //   OPENGIRL_MATREUSE_INVBIND=0     (alias OPENGIRL_SNAP_IBCOPY=0)  -> INC-1 off
    //   OPENGIRL_MATREUSE_JOINTGATHER=0 (alias OPENGIRL_SNAP_JMCOPY=0)  -> INC-2 off
    // INC-1: ownMatrices stops deep-copying the per-mesh invBind palettes into the
    //   job (the measured 17-25 MB/frame at a crowd-facing club). draw.invBindMatrices
    //   keeps pointing at the immutable, never-freed Haskell buffer that
    //   _invBindResident and g_riggedMeshInvBind already retain session-long.
    //   Tripwire: [INVBIND-IMMUT] (see _invBindImmut below) + the existing
    //   [ENGTHR-COPYSET] pinned-payload oracle, which after INC-1 proves the SOURCE
    //   is stable across the whole snapshot->body window (strictly stronger).
    // INC-2: ownMatrices skips the per-palette joint deep copy when a gather source
    //   is registered for that palette pointer — under gather-ON the PaletteManager
    //   heap those bytes come from is stale (vk_engine.cpp:2977) and the fill reads
    //   job.palGatherSrc instead. Palettes WITHOUT a gather source (baked eye/lash
    //   out of pePerMeshPaletteCache, which IS rewritten and IS freed per frame) keep
    //   today's copy bit-for-bit. The discriminator is the fill path's own lookup.
    bool _matReuseInvBind = true;
    bool _matReuseJointGather = true;

    // PERSISTENT invBind pool (2026-07-02, replaces the per-frame invBind arena —
    // the pool-overflow/white-mass follow-up): invBind content is IMMUTABLE per
    // mesh (build-once, never-freed host buffers), so entries upload ONCE and the
    // per-frame ~46MB re-upload + the cache-hit-frame carry memcpy both die.
    // Keyed by the HOST pointer (stable identity for the session; leak-don't-free
    // upstream: PaletteEngine.hs allocates one buffer per mesh and never frees it. If
    // that ever changes, a new mesh at an old address would get the old one's place).
    // Value = (pool joint offset, jointCount). Append-only BETWEEN two emptyings, and
    // FIF-safe there by construction: in-flight frames only reference offsets below the
    // high-water at their build time. Engine-frame thread only.
    //
    // [INVBIND-REFILL] Nothing gives a single place back, so after 13,189 different meshes (128 MB; a long evening in
    // clubs) the pool was full for good and every mesh not seen before was skipped until the viewer was restarted.
    // Now emptyInvBindPoolIfDue() empties it when it is full, or more than half full at a teleport (the rule:
    // invbind_refill.h); what is in view gets a place again in the same frame. It is the ONE place that takes offsets
    // back: before the frame's first mesh, after waiting for the frames in flight (they read the same buffer), no lock.
    // Copies of an offset that die there: _invBindResident, _invBindPoolUsed, _ssbIbRows + _ssbIbMapSize,
    // _invBindAppendsThisFrame (_invBindCountLast follows at the end of the same frame's fill). Passes recorded earlier
    // and used again (serial recording only) hold row numbers, which move when a skipped mesh gets its place: they are
    // recorded anew for one round of frames. Copies that stay right by themselves: skLkIbOff (a local of one pass),
    // _ssbChgShadow[f][r].ibo (compared by VALUE with this frame's offset), SkinCombinedPlan (its keys are the offsets,
    // its dispatch runs every frame), binding 11 (stored again for every skinned draw of every frame).
    // ANY NEW COPY of an offset that lives longer than one frame must be emptied there too: a forgotten one draws a
    // person with someone else's bones. PIN_ENGINE.
    std::unordered_map<const float*, std::pair<uint32_t, uint32_t>> _invBindResident;
    uint32_t _invBindPoolUsed = 0;    // append high-water (joints)
    std::vector<std::pair<uint32_t, uint32_t>> _invBindAppendsThisFrame;  // (offset, joints)
    InvBindRefill _invBindRefill;
    bool _invBindSkippedLast = false;                    // the last frame had no place left for a mesh
    std::atomic<bool> _invBindTeleported{false};         // render thread -> the engine's next frame
    bool _invBindUnsent = false;                         // places handed out, their frame not (yet) submitted
    int  _invBindRerecord = 0;                           // frames whose passes are recorded anew: row numbers moved
    std::unordered_set<const float*> _invBindImmutSeen;  // buffers with a fingerprint: one each, however often placed
    // [SSB-MEMO] SSB-1b (2026-11-18): one row per draw position of the skinned opaque [0] and transparent [1]
    // lists = the RESOLVED inverse-bind key that position had last time + its _invBindResident offset. A row
    // whose key equals this frame's key gives the offset with no map find. Exact because _invBindResident only
    // grows between two emptyings: its one writer is the emplace in updateJointSSBO, nothing erases or reassigns
    // an entry, and emptyInvBindPoolIfDue (the one clear) drops every row in the same step. _ssbIbMapSize backs
    // that claim at run time: if the map is ever found SMALLER than at the end of the previous frame, every row is
    // dropped. Anyone who adds another erase / clear / reassign must drop the rows there too. Rows only grow (no
    // per-frame allocation). Engine-frame thread only, like the map. PIN_ENGINE.
    // [IB-RESERVED] count = the joints reserved at offset (the map entry's .second): a hit whose draw asks for
    // more joints than that is skipped + counted, never read past the reservation. Same 16 bytes as before.
    struct SsbIbRow { const float* key = nullptr; uint32_t offset = 0; uint32_t count = 0; };
    std::vector<SsbIbRow> _ssbIbRows[2];
    size_t _ssbIbMapSize = 0;
    // [SSB-CHG] o1: change-driven OPAQUE skinned rows (updateJointSSBO; default ON, OPENGIRL_SSB_CHG=0 = opt-out).
    // (1) Row shadows, one per frame-in-flight: _ssbChgShadow[f][r] is what WE last stored into staging f row r, valid
    //     for rows [_ssbChgLo[f], _ssbChgHi[f]) only. A store is skipped only when the row is in that range AND the value
    //     equals the shadow. Every opaque row of staging f is stored or verified each o1 frame, so the range is reset to
    //     this frame's opaque rows after the pass. Invalidated (Hi = 0) by: any frame the opaque pass runs without o1,
    //     a mapped-pointer change of any of the 5 streams, and updateTransform / updateTransformsBatch writing a row
    //     inside the range. Scene rows [0, base) and transparent / shadow-feed rows (after the opaque end) lie outside.
    // (2) Per-draw records (_ssbChgRec[idx]): the link key (raw palette ptr, jointCount, material) and the index of the
    //     first EARLIER draw with the same palette ptr (jointCount not larger) / same material. A draw whose key and
    //     whose representative's key both equal the record takes the representative's THIS-FRAME result (the
    //     representative ran today's body verbatim), so no cross-frame resource state is assumed. Links are rebuilt
    //     after any frame with a key miss. A palette slot grow inside the pass turns palette links off for the rest of it.
    // (3) Per-draw index-buffer atlas offset + draw-range-guard result, cached as VALUES with the handle and
    //     bufferLayoutGen() they were read under (the [JSSBO-CD] retained-addressing epoch).
    // Engine-frame thread only, like the loop. PIN_ENGINE.
    struct SsbChgShadowRow { float m[16]; uint32_t jo, ibo, uuid, mat; };
    struct SsbChgDrawRec {
        const float* pal = nullptr; uint32_t jc = 0; uint64_t mat = 0;
        uint32_t palRep = UINT32_MAX, matRep = UINT32_MAX;
        uint64_t ibuf = 0, ibGen = 0, rgCap = 0;
        uint32_t ibAtlasOff = 0;
        bool ibAtlas = false, ibValid = false, rgValid = false, rgHave = false, rgJudge = false;
    };
    std::vector<SsbChgShadowRow> _ssbChgShadow[MAX_FRAMES_IN_FLIGHT];
    uint32_t _ssbChgLo[MAX_FRAMES_IN_FLIGHT] = {}, _ssbChgHi[MAX_FRAMES_IN_FLIGHT] = {};
    const void* _ssbChgMapped[MAX_FRAMES_IN_FLIGHT][5] = {};
    std::vector<SsbChgDrawRec> _ssbChgRec;
    std::vector<uint32_t> _ssbChgPalOff, _ssbChgMatRes;   // this frame's per-draw results (valid where _ssbChgOk says)
    std::vector<uint8_t> _ssbChgOk;                       // bit0 palette result, bit1 material result (key == record)
    bool _ssbChgLinksOk = false;
    uint32_t _ssbChgUPal = 0, _ssbChgUMat = 0;            // unique palette ptrs / materials at the last link rebuild

    // [INVBIND-IMMUT] 2026-07-31 (matricesMs INC-1). INC-1 stops deep-copying the
    // per-mesh invBind buffers into the frame job, so the ENGINE THREAD now reads the
    // Haskell-owned buffer directly during endFrameBody. That is safe only because
    // those buffers are (a) written once, entirely BEFORE publication
    // (PaletteEngine.ensureMeshInvBind: mallocBytes -> identityInitPalette ->
    // writeInvBind159 -> Map.insert; writeInvBind159 has exactly one call site), and
    // (b) NEVER freed — the TP path (OpenGirl.hs:9160) empties the MAP and
    // deliberately LEAKS the buffers, with an in-code comment saying the immediate
    // `mapM_ free` there was a CPU use-after-free precisely because the engine
    // retains these raw pointers. `_invBindResident` and draw_builder's
    // g_riggedMeshInvBind already bet the session on that invariant; INC-1 adds one
    // more consumer to it, so it gets an explicit tripwire.
    // One 64-bit FNV-1a per buffer at first sight (the frame the resident entry is
    // created anyway); one round-robin re-hash per 240 frames, so the whole resident
    // set is re-proved over time at ~10 KB hashed per 240 frames. Default-ON;
    // OPENGIRL_INVBIND_IMMUT=0 disables. A mismatch is the freed/mutated-buffer
    // tripwire for the "sim-scale masses / far-bind-space explosion" class.
    // Render/engine-thread only, exactly like _invBindResident.
    struct InvBindImmutEntry { const float* ptr; uint32_t joints; uint64_t hash; };
    std::vector<InvBindImmutEntry> _invBindImmut;
    size_t   _invBindImmutCursor = 0;
    uint32_t _invBindImmutChecks = 0;
    uint32_t _invBindImmutMism = 0;   // MUST stay 0 — nonzero ⇒ revert INC-1 via OPENGIRL_MATREUSE_INVBIND=0
    bool     _invBindImmutOn = true;

    // OPENGIRL_PAL_SPARSE_PUSH: persistent per-palette joint-SSBO slots + per-FIF
    // dirty-range upload, replacing the per-frame bump in updateJointSSBO. The
    // "pool" IS _jointSSBO[2]/_jointSSBOStaging[2] (NO new buffer). Keyed on the
    // stable entry.data ptr (== dc.jointMatrices). Frame-in-flight safety falls out
    // of the per-FIF buffers + the existing prepareFrame fence. Render-thread only.
    bool _palSparse         = true;   // read once at init (default ON, opt-out =0)
    bool _palSparseOracle   = false;  // read once at init (opt-in =1)
    bool _palSparseDisabled = false;  // runtime auto-demote latch on pool exhaustion; reset by resetPalettePool()
    bool _palUsePersistentThisFrame = false;  // (_palSparse && !_palSparseDisabled) latched at updateJointSSBO top
    std::unordered_map<const float*, std::pair<uint32_t, uint32_t>> _palResident;  // entry.data ptr -> (jointOffset, jointCount)
    uint32_t _palPoolUsed = 0;                                                     // append high-water (joints)
    // [PAL-COLDOWED] ptr -> bitmask of frame-in-flight slots whose DEVICE slot has not yet received one
    // full-range CPU write since the slot was minted / re-slotted. Non-zero => paletteAuthSlot refuses, so
    // the palette stays CPU-authoritative (S2G probe, feed, dispatch and echo all go through that one gate)
    // until every per-FIF device buffer holds defined bytes at the slot. INVARIANT: a set bit for a fif other
    // than the mint frame's is always backed by a full-range _palDirty[fif] entry (the cold fill sets both in
    // the same block, and a palette with a set bit is never fed, so Move C cannot erase the entry).
    // Same lock (_paletteStateMx) and lifetime as _palResident (cleared with it in resetPalettePool). PIN_ENGINE.
    std::unordered_map<const float*, uint32_t> _palColdOwed;
    // FIF-arm audit 2026-07-30 (CRASH ROOT CAUSE, frame-3 AV at clock=3): this was
    // `_palDirty[2]` — a literal-2 array whose own comment says "per-FIF", indexed by
    // _currentFrame. At clock=3 _palDirty[2] ran one past the end and aliased
    // _palUploadRanges (the very next member), reinterpreting that vector's three raw
    // heap pointers as hash-table bucket internals and dereferencing them — an AV
    // reading a freed heap block, which is exactly the fault that was observed.
    // Invisible to every literal-2 grep: the 2 is an array-bound token, not a constant.
    std::unordered_map<const float*, std::pair<uint32_t, uint32_t>> _palDirty[MAX_FRAMES_IN_FLIGHT];  // per-FIF: ptr -> dirty [start,end) in joints
    std::vector<std::pair<uint32_t, uint32_t>> _palUploadRanges;                   // this-frame (offset,count) joints, staging[f]->device[f]
    uint32_t _palOracleDiffN = 0;     // oracle: per-frame count of staging[f]!=heap mismatches

    // S1a palette engine-side gather (OPENGIRL_PALGATHER_CPP default-ON opt-out).
    // slotKey (== getPalettePtr(pid) == dc.jointMatrices, the stable heap ptr) ->
    // ENGINE-OWNED deep copy of the ROW-MAJOR worldMats source (row-major floats,
    // 16 per joint). General read-UAF fix 2026-07-16: setPaletteGatherSrc copies
    // the borrowed source (Haskell mallocBytes C-heap / anim_solve LRU slot) at
    // record time and the caller's ptr is NEVER held across a free — every free
    // path (TP clear 15c2df5f, anim-slot LRU erase 445a5db7, avatar departure,
    // region-cross) is harmless by construction, replacing per-trigger patches.
    // Present ⇒ updateJointSSBO transposes the owned copy→col-major straight into
    // staging; miss ⇒ memcpy-from-heap fallback. Erase/clear sites stay: they are
    // slot-ptr-aliasing hygiene (a reused slot address must not resurrect an old
    // avatar's matrices), no longer load-bearing for memory safety. Grow-only
    // per-key resize ⇒ steady-state re-registration does zero allocation.
    // Render-thread only.
    std::unordered_map<const float*, std::vector<float>> _palGatherSrc;
    bool _palGatherOracle = false;    // read once at init (opt-in =1)
    // S2g-ES.2 authoritative flip: palette slot ptrs whose device _jointSSBO slot the
    // batched compute writes directly THIS frame. updateJointSSBO skips their CPU
    // staging write/_palUploadRanges/cold-fill upload (keeps slot+pool accounting).
    // Populated via markS2gFedPalette during the fed avatars' solve; cleared at the
    // end of updateJointSSBO (per-frame, never sticky). Empty ⇒ zero overhead.
    std::unordered_set<const float*> _s2gFedPalettes;
    // Oracle: ptr -> the [first,end) joint range whose PaletteManager heap Haskell
    // freshly wrote THIS frame (via updateRange). The gather fill compares staging-vs-
    // heap only over the intersection of this range with the fill range (else the
    // stale gather-ON heap outside the written range, or a FIF-convergence-widened
    // fill range, would false-positive). Populated in push, cleared per frame.
    std::unordered_map<const float*, std::pair<uint32_t, uint32_t>> _palHeapWrittenThisFrame;
    uint32_t _palGatherOracleDiffN = 0;   // cumulative count of staging!=heap gather ranges
    float    _palGatherOracleMaxDiff = 0.0f;

    // Ray tracing (deferred init — probes hardware, pipelines created on enable)
    RTAccel _rtAccel;
    RTShadows _rtShadows;
    RTReflections _rtReflections;

    // Timing
    float _totalTime = 0.0f;
    // One logical writer (the active frame body); atomic only permits caller-side
    // telemetry reads while a depth-2 body is running.
    std::atomic<uint64_t> _frameCount{0};
    // G2B-B: default-off static visible PBR cull arm plus cumulative population
    // rulers. Atomics are required because render-pass secondaries may record in
    // parallel; each direct batch/MDI group contributes without changing order.
    bool _pbrCullEnabled = false;
    std::atomic<uint64_t> _pbrCullSingleCum{0};
    std::atomic<uint64_t> _pbrCullDoubleCum{0};

    // S40 Phase 3 RCA: VK_EXT_memory_budget extension support detection.
    // Set by initPhysicalDevice; consumed by initLogicalDevice (extension
    // enable list) + queryVRAMStats (live-budget vs heap-size fallback).
    bool _memoryBudgetSupported = false;

    // [SUBMITLAT] 2026-08-11. VK_EXT_calibrated_timestamps support + resolved entry
    // point. Set by initPhysicalDevice (enumeration) / initLogicalDevice (enable list
    // + vkGetDeviceProcAddr). Everything downstream is guarded on BOTH: a driver that
    // advertises the extension but hands back a null pfn must degrade to -1.0 columns,
    // never crash. _submitLatEnabled is the opt-OUT (OPENGIRL_SUBMITLAT=0); the
    // instrument ships ON, resolved exactly once at device creation so no per-frame
    // getenv and no cross-thread first-use race is possible.
    bool _calibratedTimestampsSupported = false;
    bool _submitLatEnabled = true;
    PFN_vkGetCalibratedTimestampsEXT _pfnGetCalibratedTimestamps = nullptr;

    // [SUBMITLAT] per-slot capture. Indexed by _currentFrame, i.e. by frame-in-flight
    // SLOT, which is what makes the readback correct without any extra bookkeeping:
    //   * prepareFrame() waits on _inFlightFences[_currentFrame]
    //   * readTimestampResults() reads _timestampPools[_currentFrame]
    //   * the submit that OVERWRITES _qpcAfterSubmitSlot[_currentFrame] happens later,
    //     in endFrameBody()/submitAndPresent(), and _currentFrame only advances after
    //     that submit (vk_engine.cpp:8486 / 8614 / 9116).
    // So at readback time the slot still holds the submit QPC + calibration of the very
    // frame whose fence just cleared and whose timestamps are being read. Verified, not
    // assumed -- see the ordering comment in readTimestampResults().
    LARGE_INTEGER _qpcAfterSubmitSlot[MAX_FRAMES_IN_FLIGHT]    = {};
    LARGE_INTEGER _qpcFenceWaitStartSlot[MAX_FRAMES_IN_FLIGHT] = {};
    LARGE_INTEGER _qpcFenceSeenSlot[MAX_FRAMES_IN_FLIGHT]      = {};
    uint64_t      _calDevTicksSlot[MAX_FRAMES_IN_FLIGHT]       = {};  // GPU domain, ticks
    uint64_t      _calQpcTicksSlot[MAX_FRAMES_IN_FLIGHT]       = {};  // QPC domain, ticks
    uint64_t      _calMaxDevNsSlot[MAX_FRAMES_IN_FLIGHT]       = {};  // ns
    bool          _calValidSlot[MAX_FRAMES_IN_FLIGHT]          = {};
    // [GBSPAN] lane-HP 11-21 (GBUF paper sec 5). Per-slot G-buffer span counts, written when the
    // gbuffer pass RECORDS into _currentFrame and read by readTimestampResults() at that slot's next
    // turn, which runs BEFORE the slot is recorded again (endFrameBody: readback first, record later):
    // the counts and the span ms come from the same frame, as with the QPC slots above.
    // SUBMITTED counts (indexCount x instanceCount summed on the CPU at record time, no GPU work);
    // instances a GPU cull zeroes after submit are still counted. -1 = not counted (static non-MDI lane).
    int64_t       _gbStIdxSlot[MAX_FRAMES_IN_FLIGHT]   = {};
    int64_t       _gbStDrawsSlot[MAX_FRAMES_IN_FLIGHT] = {};
    int64_t       _gbSkIdxSlot[MAX_FRAMES_IN_FLIGHT]   = {};
    int64_t       _gbSkDrawsSlot[MAX_FRAMES_IN_FLIGHT] = {};

    // [SUBMITLAT] computed once per readTimestampResults(), published by
    // getSubmitLatency(). -1.0 == instrument unavailable this frame (see the header
    // comment on the getter). Doubles, not floats: qpcFrameMs is an ABSOLUTE QPC
    // timestamp in ms and would lose ~ms-scale resolution in a float within hours
    // of uptime, which would break the [VIDMM] join this column exists for.
    double _qlatSubmitToStartMs = -1.0;
    double _qlatExecMs          = -1.0;
    double _qlatEndToFenceMs    = -1.0;
    double _qlatCpuToFenceMs    = -1.0;
    double _qlatMaxDevMs        = -1.0;
    double _qlatQpcFrameMs      = -1.0;

    // BC7 GPU texture compression capability (textureCompressionBC + BC7_SRGB_BLOCK
    // sampleable). Set by initLogicalDevice; gates BC7 texture path vs RGBA fallback.
    bool _supportsBC7 = false;

    // S40 Phase 3 (α-fix): throttle VRAM query to ~once per 60 frames + cache.
    // vkGetPhysicalDeviceMemoryProperties2 is hundreds-of-ms on NVIDIA
    // kernel-mode; per-frame call destroys frame time. Cached values returned
    // between live queries — the 60-frame staleness is acceptable since VRAM
    // changes on second-scale, not frame-scale.
    uint32_t _vramCachedDeviceUsageMB = 0;
    uint32_t _vramCachedDeviceBudgetMB = 0;
    uint32_t _vramCachedHostUsageMB = 0;
    uint32_t _vramCachedHeapCount = 0;
    uint64_t _vramLastQueryFrame = 0;
    // [GOV-YARDSTICK] the same reading, per heap (filled in the loop that makes the sums).
    uint32_t _vramCachedHeapUsageMB[VK_MAX_MEMORY_HEAPS]  = {};
    uint32_t _vramCachedHeapBudgetMB[VK_MAX_MEMORY_HEAPS] = {};
    uint32_t _vramCachedDeviceLocalMask = 0;
    uint64_t _vramCachedSerial = 0;
    // [GOV-DRIFT] (FIX12 Amendment 2 item 3a) refresh ownership + counters. hs-render only (amendment sec 7).
    bool     _vramTmSeen = false;            // the texture manager has queried at least once
    uint64_t _vramRefreshTmCum = 0, _vramRefreshOtherCum = 0, _vramRefreshFallbackCum = 0, _vramRefreshPreOwnCum = 0;
    uint64_t _vramLastRefreshUs = 0;

    // P8a-1: GPU timestamp queries (double-buffered per frame-in-flight)
    // Slots: 0=shadow-top, 1=shadow-bottom, 2=gbuf-top, 3=gbuf-bottom,
    //        4-5 lighting, 6-7 forward, 8-9 bloom, 10-11 composite, 12-13 frame total,
    //        14=shadow-static-end, 15=shadow-skinned-end (Step 0c interior),
    //        16=gbuf-static-end,   17=gbuf-skinned-end   (Step 0c interior),
    //        18-19 volumetric (written only while the pass is on; [VOLUMETRIC V1]).
    // Sub-pass times: e.g. shadowStaticMs = ts[14]-ts[0], shadowSkinnedMs = ts[15]-ts[14],
    //                       shadowTerrainMs = ts[1]-ts[15]; same shape for gbuffer (2/16/17/3).
    static constexpr uint32_t TIMESTAMP_COUNT = 20;
    VkQueryPool _timestampPools[MAX_FRAMES_IN_FLIGHT] = {};
    GPUTimingStats _gpuTiming = {};

    void initTimestampQueries();
    void readTimestampResults();

    // [SUBMITLAT] 2026-08-11. Called from BOTH submit sites -- endFrameBody() and
    // submitAndPresent() -- immediately after the existing QueryPerformanceCounter(
    // &qpcAfterSubmit). Patching only one of them would make the instrument read zero at
    // the SHIPPING frame depth, since depth 2 takes the submitAndPresent/_deferSubmit
    // path. Stores t_submit into the slot and takes ONE calibration sample pairing the
    // device tick domain with QPC, so the tick->QPC conversion done at readback is
    // contemporaneous with the timestamps it converts rather than with device init.
    void captureSubmitStamp(const LARGE_INTEGER& qpcAfterSubmit);

    // P8b-1: Per-frame overflow warnings
    EngineWarnings _frameWarnings = {};

    // P10E: CPU timing
    CpuTiming _cpuTiming = {};
    CpuTiming _viewerCpuTiming = {};  // set by viewer via Renderer_SetCpuTiming
    uint32_t _viewerDrawCount = 0;    // viewer-side totalDraws from collectAllPasses

    // updateTransformSSBO sub-timing (for xform spike diagnosis)
    float _xformHizMs  = 0.0f; // Hi-Z culling (opaque+terrain+transparent)
    float _xformSortMs = 0.0f; // sortAndBatchDrawList + shadow + indirect

    // Display() sub-phase timing
    float _dispGeomUpdateMs = 0.0f;
    float _dispUpdateCullMs = 0.0f;
    float _dispStateSortMs  = 0.0f;
    float _dispImageUpdateMs = 0.0f;
    // P12e-perf: Display geometry sub-phase breakdown
    float _dispCreateObjMs = 0.0f;
    float _dispPartitionQMs = 0.0f;
    float _dispUpdateGeomMs = 0.0f;
    float _dispRebuildPoolsMs = 0.0f;
    // P12e-perf: idle() fast path sub-phase breakdown
    float _idleCoroutineMs = 0.0f;
    float _idleNetworkMs = 0.0f;
    float _idleUpdateUIMs = 0.0f;
    float _idleObjectUpdateMs = 0.0f;
    float _idlePipelineMoveMs = 0.0f;
    float _idleTerrainMs = 0.0f;
    float _idleOtherMs = 0.0f;
    // P12e-perf: Draw extraction sub-phase breakdown
    float _drawPassCollectMs = 0.0f;
    float _drawJointInitMs = 0.0f;
    float _drawSubmitDrawMs = 0.0f;
    float _drawJointFixupMs = 0.0f;
    float _drawEngineSubmitMs = 0.0f;
    float _drawRecordSceneMs = 0.0f;
    uint32_t _drawOpaqueCount = 0;
    uint32_t _drawTransparentCount = 0;
    uint32_t _drawSkinnedOpaqueCount = 0;
    uint32_t _drawSkinnedTransCount = 0;
    uint32_t _drawRiggedInitCount = 0;

    // Resize tracking (with debounce to prevent oscillation)
    bool _framebufferResized = false;
    bool _surfaceLost = false;  // KVM recovery: surface needs full rebuild

    // TP device-lost arc (2026-06-10): bounded device-lost policy. A KVM switch
    // produces TRANSIENT -4s that the surface-recovery loop rides out; a real
    // TDR (TP cold-load transfer storm) loses the VkDevice PERMANENTLY — the
    // old loop spun forever on it ("retrying next frame" freeze). Policy:
    // noteDeviceLost() stamps first sighting; after a grace window with no
    // successful present, probeDeviceAlive() (fence-only submits)
    // discriminates: alive → keep KVM recovery running, dead → loud fail-fast
    // exit (a relaunch beats a frozen session).
    bool _deviceLost = false;
    uint64_t _deviceLostSinceMs = 0;     // GetTickCount64 at first -4
    const char* _deviceLostSite = "";    // first detection site (for the banner)
    bool _deviceFaultSupported = false;  // VK_EXT_device_fault enabled at device creation
    // TDR-HUNT 2026-08-04: the two extensions that turn a fault ADDRESS into a
    // fault CAUSE. Checkpoints name the pass that was in flight; the address-
    // binding report names the object the faulting VA used to belong to.
    bool _checkpointsSupported = false;  // VK_NV_device_diagnostic_checkpoints
    bool _addrBindingSupported = false;  // VK_EXT_device_address_binding_report
    // UI gamma fix: extension availability probes for mutable-format swapchain
    // (the composite decision lands in _ctx.swapchainMutableFormat).
    bool _swapchainMutableFormatExt = false;
    bool _imageFormatListExt = false;
    bool _maintenance2Ext = false;
    void noteDeviceLost(const char* site);
    bool probeDeviceAlive();             // 3 fence-only submits, any success = alive
    void checkDeviceLostPolicy();        // grace check + probe + fatal exit
    void dumpDeviceFaultInfo(bool tail = true);   // VK_EXT_device_fault report (page faults, faulting addrs); tail=false
                                                  // ([PIXUNION] first -4) = the fault record only, no binding summary / checkpoints

    uint32_t _pendingWidth = 0;
    uint32_t _pendingHeight = 0;
    // 0=Native; otherwise the selected output-independent render height.
    // PIN_ENGINE: mutated only after callerMutationBarrier, consumed by the
    // existing render-thread swapchain/resource recreation boundary.
    uint32_t _renderResolutionHeight = 0;
    bool _renderResolutionDirty = false;
    bool _windowModeDirty = false;
    uint64_t _resizeCooldownUntilFrame = 0;  // suppress resize until this frame
    void* _windowHandle = nullptr;
    // Normal window bounds in screen coordinates, retained across mode toggles.
    int32_t _windowedRect[4] = {};
    bool _windowedRectValid = false;
    // [Z113] The window was maximized when it left windowed mode: the way back maximizes again.
    bool _windowedMaximized = false;

    // Swapchain recreation
    void recreateSwapchain();
    bool tryRecreateSwapchain();  // KVM-safe: returns false on failure instead of abort
    void cleanupSwapchain();
    VkExtent2D desiredRenderExtent(uint32_t presentWidth, uint32_t presentHeight) const;
    bool mapPresentPointToRender(int& x, int& y) const;
    void recreateHudFramebuffers();
    void recreateSurface();  // KVM recovery: destroy + recreate VkSurfaceKHR from _windowHandle

    // Initialization steps
    void initInstance();
    void initDebugMessenger();
    void initSurface(void* windowHandle);
    void initPhysicalDevice();
    void initLogicalDevice();
    void initCommandPool();
    void initCommandBuffer();
    void initSyncObjects();

    // Shadow mapping / Render graph (M4)
    void initRenderGraph();

    // Per-frame updates
    void updateSceneUBO();
    void writeFarShadowDescriptors();
    void updateLightSSBO();

    // P4: Draw call batching
    struct DrawBatch {
        BufferHandle  vertexBuffer;
        BufferHandle  indexBuffer;
        MaterialHandle material;
        uint32_t      firstIndex;
        uint32_t      indexCount;
        int32_t       vertexOffset;
        uint32_t      firstInstance;  // index into transform SSBO
        uint32_t      instanceCount;
        bool          index32 = false; // S28: true for uint32 indices
    };

    std::vector<DrawBatch> _opaqueBatches;
    std::vector<DrawBatch> _transparentBatches;
    std::vector<DrawBatch> _shadowBatches;
    std::vector<DrawBatch> _shadowFeedBatches;
    std::vector<DrawBatch> _shadowFeedMaskBatches;
    std::vector<DrawBatch> _shadowFeedTerrainBatches;
    uint32_t _shadowRecordedSourceFrame = 0;
    bool _shadowFeedCapacityOK = false;
    void appendShadowFeedStaticBatches();
    std::vector<DrawBatch> _pbrMaskShadowBatches; // Material-bound static MASK coverage.
    std::vector<DrawBatch> _terrainBatches;        // P5c
    std::vector<DrawBatch> _terrainShadowBatches;  // P5c
    std::vector<DrawBatch> _waterBatches;          // P7d
    std::vector<DrawBatch> _hudBatches;            // P-HUD
    uint32_t _transformCount = 0;

    // Static batch caching: skip re-sort when scene graph is clean
    bool   _batchCacheValid = false;
    uint32_t _cachedOpaqueTransformEnd = 0;   // SSBO offset after opaque+transparent+skinned
    uint32_t _cachedSceneTransformEnd = 0;    // SSBO offset after all scene draws
    uint32_t _cachedJointCount = 0;           // cached joint SSBO count

    // Shadow distance limiting: only cast shadows for nearby objects.
    //
    // ADVANCED GRAPHICS > SHADOWS (2026-09-14, owner ruling): this used to be ONE
    // distance for both static and skinned casters, fixed at init from
    // OPENGIRL_SHADOW_DIST_M. It is now split so the avatar half can be tuned on its
    // own (it is the expensive half: the R3 census prices 24 -> 12 m at -76.5 % of
    // skinned shadow indices). BOTH are seeded from the same env/default at init, so
    // an untouched viewer and every existing bench arm are unchanged.
    ShadowDistancePolicy _shadowRangePolicy;
    float _shadowRejectedDrawDistance = 0.0f;
    bool _shadowDrawDistanceRejected = false;
    bool _shadowRangeLogged = false;
    float _shadowDistanceSq        = 32.0f * 32.0f;  // static/object casters
    float _skinnedShadowDistanceSq = 32.0f * 32.0f;  // avatar (skinned) casters

    void sortAndBatchDrawList(const std::vector<DrawCommand>& drawList,
                              std::vector<DrawBatch>& outBatches,
                              uint32_t& transformOffset,
                              bool allowInstancing,
                              std::vector<uint32_t>* outTransformMap = nullptr,
                              bool collectDrawBounds = false,
                              const std::vector<uint32_t>* drawHashes = nullptr);  // v2 Phase 2A Pivot B
    void updateTransformSSBO();
    // [GOV-DRAWN-STAMP] rung S (lane-CLOUD 10-25; Envy ruled 10-25 18:0x). The texture governor's "visible" test
    // also accepts a texture this frame's committed static draws sample in frustum (strict) and within draw
    // distance, BEFORE the Hi-Z cull. _govStampStatic = the last full path's committed static opaque +
    // transparent draws (pre-Hi-Z); the cached-batch path keeps that committed set and rebuilds nothing, so the
    // stamp re-tests it against the CURRENT camera every frame. Terrain is submitted fresh every frame.
    // PIN_ENGINE (engine body, the materials' and textures' owner thread); read by the governor on the render
    // thread through Renderer_TextureResidencyInfo behind callerMutationBarrier (PIN_RENDER). No lock, no
    // Haskell node. Default ON; opt-out OPENGIRL_GOV_DRAWN_STAMP=0.
    struct GovStampDraw { MaterialHandle material; float wc[3]; float wr; };
    std::vector<GovStampDraw> _govStampStatic;
    void govStampCaptureStatic();
    void govStampDrawnInFrustum();
    void drawBatchList(VkCommandBuffer cmd, VkPipelineLayout layout,
                       const std::vector<DrawBatch>& batches, bool bindMaterials,
                       VkPipeline noCullPipeline = VK_NULL_HANDLE,
                       VkPipeline backCullPipeline = VK_NULL_HANDLE);
    void drawTerrainBatchList(VkCommandBuffer cmd, VkPipelineLayout layout,
                              const std::vector<DrawBatch>& batches, bool bindMaterials);

    // P5b: Skinned draw batching (no instancing — each draw has unique joints)
    struct SkinnedDrawBatch {
        BufferHandle   vertexBuffer;
        BufferHandle   indexBuffer;
        MaterialHandle material;
        uint32_t       firstIndex;
        uint32_t       indexCount;
        int32_t        vertexOffset;
        uint32_t       firstInstance;  // index into transform SSBO
        uint32_t       jointOffset;    // index into joint SSBO
        uint32_t       feedIndex;      // source draw-list index; fingerprints skipped entries
        // [GDIST-XLATE] lane-LB 2026-10-11: the model translation (dc.modelMatrix[12..14]) processList wrote into this
        // batch's transform SSBO slot, carried so the shadow distance loop never reads the write-combined SSBO back.
        // 56 -> 64 B per batch (std::vector storage is only 16-B aligned, so most batches straddle two cache lines).
        float          tx = 0.f, ty = 0.f, tz = 0.f;
        bool           index32 = false; // S28: true for uint32 indices
        // [SKMERGE-XMAT] per-draw lane routing (set in processList, opaque list only):
        // xmatNotReady = material null / descriptor not yet created ⇒ merged lane with
        //   indirect instanceCount=0 (renders nothing — the per-draw NRRETAIN analog).
        // xmatOverflow = material's textures did not fit the frame's texArr ⇒ legacy
        //   lane (unmerged, per-material set-1 binds — rendered correctly, never dropped).
        // [SKMERGE] head-island (2026-07-12 face-bug root fix): 70-joint mesh-HEAD-class
        // draws are EXCLUDED from the sort and kept in FEED order (stable_partition to
        // the tail). Their coplanar onion-layer faces depth-TIE, so the winning layer is
        // decided by draw ORDER — the (vb,ib,material) sort re-decided it per-login
        // (material handles = creation-order values ⇒ the login race; bisect-convicted
        // d15af597, mechanism-confirmed by OPENGIRL_SKMERGE=0). Durable next-increment:
        // per-onion-layer depth lift, after which this island can be removed.
        bool           headClass = false;
        bool           xmatNotReady = false;
        bool           xmatOverflow = false;
    };

    std::vector<SkinnedDrawBatch> _skinnedOpaqueBatches;
    std::vector<SkinnedDrawBatch> _skinnedTransparentBatches;
    std::vector<SkinnedDrawBatch> _skinnedShadowBatches;
    std::vector<SkinnedDrawBatch> _shadowFeedSkinnedBatches;
    uint32_t _jointCount = 0;

    // ── [SKDRAW-STAGE0] draw-merge measurement gate (2026-07-06) ──────────────
    // Lightweight per-frame ruler for the OPAQUE-skinned gbuffer pass: N draws,
    // M distinct materials, indirect groups, and the ACTUAL VB/IB/material-descriptor
    // binds issued. drawIndirectGroupList / drawSkinnedBatchList OVERWRITE _sk0Bind
    // (exactly one opaque-skinned draw call per frame) via a passed pointer; every
    // other caller (static / hud / shadow / transparent) passes nullptr so their
    // binds are NOT counted. Counters are cheap and stay DEFAULT-ON as a ruler.
    struct SkDrawBindCounts { uint32_t vbBinds = 0, ibBinds = 0, matBinds = 0;
                              uint64_t indices = 0; uint32_t draws = 0; };  // [GBSPAN] + submitted indices / draws of the call
    SkDrawBindCounts _sk0Bind;   // realized binds of the last opaque-skinned draw call
    // [SKDRAW-STAGE0 attr] Lane-A2 (2026-07-10 draw-merge arc): per-frame wall-ms of the
    // engine-internal skinned pipeline stages the single cpuTotMs blob hides —
    // batchMs = updateJointSSBO processList span (per-command SSBO writes + batch emit);
    // grpMs   = shadow-subset + convertToDrawBatches + buildIndirectGroups;
    // recMs   = the opaque-skinned record call (indirect group list or batch list).
    // commit (scene_graph rebuild) rides SceneGraph::lastSkinnedCommitMs(). Diagnostic
    // ruler, default-on with the STAGE0 print.
    struct SkDrawAttrMs { float batchMs = 0, grpMs = 0, recMs = 0, sortMs = 0; };
    SkDrawAttrMs _sk0Attr;
    // ── [SKMERGE] Lane C — skinned draw-merge (sort-then-collapse) (2026-07-10) ──
    // OPENGIRL_SKMERGE (DEFAULT-ON opt-out; =0 ⇒ feed order ⇒ byte-identical legacy
    // group build). Sorts _skinnedOpaqueBatches by (vb,ib,material,index32,firstIndex,
    // firstInstance) so identical mesh-asset instances worn across the crowd (which
    // share ONE BufferHandle — vbCache is keyed by source mesh ptr) become ADJACENT ⇒
    // buildIndirectGroups collapses each run into ONE indirect group = one vb+ib+material
    // bind + K sub-commands (each keeps its own firstInstance ⇒ jointOffset/transform
    // SSBO resolution is untouched by the reorder). Kills the interleaved bind/state
    // changes the settled-crowd gbuffer pass is front-end-bound on; the GPU still
    // processes N sub-draws (same vertices/fill). OPAQUE only. See the ORACLE below.
    bool     _skMerge = true;          // read once at init from env (opt-out)
    bool     _skMergeOracle = false;   // [SKMERGE] ORACLE only: opt-IN OPENGIRL_SKMERGE_ORACLE=1 (2026-09-22)
    bool     _vbMerge = true;          // OPENGIRL_VBMERGE: real-atlas-buffer grouping (opt-out)
    bool     _skSortIncr = true;        // OPENGIRL_SKSORT_INCR: cached sort permutation (opt-out)
    bool     _skSortIncrNegctl = false;
    bool     _skSortPrevValid = false;   // [SKSORT-PLACE] = _skSortPrevKeys + _skMergePermutation describe the last frame
    std::vector<uint32_t> _skMergePermutation;
    // [SKSORT-PLACE] lane-LB 2026-10-11: per-slot POD sort keys = exactly the fields skBatchKeyLess reads, resolved ONCE per
    // batch per frame (no buffer lookups inside the comparator). When the slot membership (feedIndex, headClass per slot) is
    // unchanged, only the slots whose key changed are re-placed: drop them from last frame's order, sort them, merge. That
    // equals a full sort EXACTLY because (key, firstInstance) is a total order and firstInstance rises with the slot index
    // (processList assigns transform slots in feed order); the [SKSORT-PLACE] oracle checks it position by position.
    // Membership includes feedIndex although exactness needs only n + per-slot head: DELIBERATE (conservative): a skipped or
    // added early draw then takes the full sort rather than a re-place.
    struct SkSortKey {
        uint64_t a = 0, b = 0, c = 0, material = 0;   // atlas: (vb VkBuffer, vb atlasOffset % stride, ib VkBuffer); else (vb, 0, ib) handles
        uint32_t atlasRank = 0, stride = 0, index32 = 0, firstIndex = 0;   // atlasRank 0 = atlas (sorts first)
        uint32_t feedIndex = 0, head = 0;              // membership, not order
    };
    std::vector<SkSortKey> _skSortKeys, _skSortPrevKeys;
    std::vector<uint32_t>  _skSortChanged, _skSortScratch;
    std::vector<uint8_t>   _skSortIsChanged;
    bool     _skSortPlaceNegslot = false;   // OPENGIRL_SKSORT_INCR_NEGSLOT=1: oracle frames leave one changed slot stale (NEG)
    uint64_t _skSortPlaced = 0, _skSortPlacedSlots = 0;   // frames re-placed incrementally / slots re-placed (cumulative)
    // exact checks: mismatches on non-NEG frames (real defects), checks that ran on re-place frames (the merge path itself),
    // refusals (n == 0 or no non-head slot: nothing sorted); NEG-armed frames count under the NEG counters only.
    uint32_t _skSortExactMism = 0, _skSortExactPlacedChecks = 0, _skSortExactRefused = 0;
    uint32_t _skSortNegslotInjected = 0, _skSortNegslotHits = 0;
    std::vector<SkinnedDrawBatch> _skMergeGatherBatches;
    uint64_t _skMergeResorts = 0;      // cumulative sorts (== moving frames until Lane B)
    uint64_t _skMergeResortsSkipped = 0;
    uint64_t _skSortReconciles = 0;
    uint32_t _skSortNegctlHits = 0;
    uint32_t _skMergeOracleFired = 0;  // [SKMERGE-ORACLE] permutation-invariance checks run
    uint32_t _skMergeOracleMism  = 0;  // cumulative mismatches (MUST stay 0)
    uint32_t _vbMergeAddressMismFrame = 0; // exact legacy-vs-folded vertex byte address
    uint32_t _vbMergeAddressMismCum = 0;
    bool _grpBuildNoCopy = true;      // OPENGIRL_GRPBUILD_NOCOPY (default-on)
    bool _grpBuildNoCopyNegctl = false;
    uint32_t _grpBuildNoCopyOracleFired = 0;
    uint32_t _grpBuildNoCopyOracleMism = 0;
    uint32_t _grpBuildNoCopyNegctlHits = 0;
    // OPENGIRL_SKIN_FORCE1MAT — throwaway Stage-0 diagnostic (DEFAULT-OFF, DELETE at
    // ship): =1 collapses ALL opaque-skinned draws to a SINGLE material bind (overrides
    // the material term of the indirect group key + the batch-list material dedup) so
    // the ABAB (=0/=1) isolates material state-change cost from vertex/fill cost. Only
    // the opaque-skinned path is touched (transparent alpha sort/bind path untouched).
    bool _skinForce1Mat = false;   // read once at init from env
    // ── [SKMERGE-XMAT] cross-material draw-merge (2026-07-12, draw-merge arc ③) ──
    // OPENGIRL_SKMERGE_XMAT (DEFAULT-ON opt-out; auto-OFF when the device lacks both
    // sampler-array indexing features or MDI). Merged lane: material term dropped from
    // the group key; the FS reads a per-draw 144B record (matTable, set0 b14) via the
    // per-slot index (matIndex, set0 b13 — uuidHash channel clone) and samples from the
    // per-FIF texture-view array (set0 b15, fixed XMAT_TEX_ARRAY_SIZE, rebuilt each
    // frame at the fence boundary). Groups collapse toward the vb/ib run count and the
    // opaque-skinned pass binds set 1 ZERO times. Overflow lane (rider 2): draws whose
    // views don't fit the array render through the ORIGINAL pipeline + per-material
    // set-1 binds — unmerged, never dropped. Variant policy (BoxName 2026-07-12):
    // nonuniformEXT primary wherever the 1.2 feature exists; plain-dynamic is the
    // feature-less floor (contested-spec, fallback-only). FORCE_FLOOR env for eyes A/B.
    bool _skMergeXmat = false;              // final resolved state (env × features × MDI)
    int  _xmatVariant = 0;                  // 0 off / 1 dyn floor / 2 nonuniformEXT
    bool _xmatDynIndexSupported = false;    // 1.0 shaderSampledImageArrayDynamicIndexing
    bool _xmatNonUniformSupported = false;  // 1.2 shaderSampledImageArrayNonUniformIndexing
    bool _xmatNegctl = false;               // OPENGIRL_SKMERGE_XMAT_NEGCTL comparator-liveness arm
    struct XmatTexKey {
        TextureHandle handle;
        uint8_t samplerCode;
        bool linearData=false;
        bool operator==(const XmatTexKey& other) const noexcept {
            return handle == other.handle && samplerCode == other.samplerCode && linearData==other.linearData;
        }
    };
    struct XmatTexKeyHash {
        size_t operator()(const XmatTexKey& key) const noexcept {
            return std::hash<TextureHandle>{}(key.handle)
                ^ (static_cast<size_t>(key.samplerCode) << 1) ^ (static_cast<size_t>(key.linearData)<<10);
        }
    };
    std::unordered_map<MaterialHandle, uint32_t> _xmatMatToIdx;  // per-frame; bit31 = overflow
    std::unordered_map<XmatTexKey, uint32_t, XmatTexKeyHash> _xmatTexToSlot;
    std::vector<XmatTexKey> _xmatTexHandles;
    uint32_t _xmatTailHigh[MAX_FRAMES_IN_FLIGHT] = {};   // [XMAT-TAIL] dynamic elements last written per slot
    uint64_t _xmatTailResets = 0;                        // [XMAT-TAIL] tail elements reset to default white
    uint32_t _xmatTableCount = 0;                // live matTable records this frame
    uint32_t _xmatTableOverflow = 0;             // per-frame: table-cap misses
    uint32_t _xmatSlotOverflowMats = 0;          // per-frame: materials routed to legacy lane
    uint32_t _xmatNotReadyDraws = 0;             // per-frame: merged-lane instanceCount=0 draws
    uint32_t _xmatOverflowDraws = 0;             // per-frame: legacy-lane draws
    uint32_t _xmatOracleParamMism = 0;           // cumulative [SKMERGE-ORACLE] xmat record mism
    uint32_t _xmatOracleTexMism = 0;             // cumulative [SKMERGE-ORACLE] xmat slot mism
    uint32_t _xmatNegctlHits = 0;                // cumulative NEGCTL comparator fires
    // Rung 1c (2026-07-11 bottleneck report): gate the per-frame skinned-shadow batch
    // derive (distance-cull copy + convertToDrawBatches + buildIndirectGroups incl. a
    // transform-SSBO UC read-back, ~1.3-1.5 ms) on _shadowDirty — shadows render
    // 1-in-60, so the derive is dead work on ~59/60 frames. DEFAULT-ON opt-out
    // (OPENGIRL_SHADOW_DERIVE_GATE=0 restores the every-frame derive). Correct because
    // the derive is lazy-on-consume: it runs inside updateJointSSBO (which endFrame calls
    // AFTER computing _shadowDirty and BEFORE the shadow render pass records), so a shadow
    // frame always consumes a derive built from THIS frame's batches + transform SSBO.
    bool _shadowDeriveGate = true; // read once at init from env
    // [GDIST-XLATE] lane-LB 2026-10-11: the skinned shadow distance uses the batch's carried translation (default ON;
    // OPENGIRL_GDIST_XLATE=0 = the old write-combined SSBO read-back). Oracle (opt-IN OPENGIRL_GDIST_ORACLE=1, every
    // 60th derive): the carried translation must be BIT-EQUAL to the SSBO's on every batch, and the shadow subset
    // identical; NEG OPENGIRL_GDIST_ORACLE_NEG=1 moves one batch's oracle-local carried translation across the shadow distance on
    // alternate oracle frames; the memcmp, decision and subset-walk terms must ALL fire on exactly those frames.
    bool     _gdistXlate = true, _gdistOracle = false, _gdistOracleNeg = false;
    uint32_t _gdistOracleDerives = 0;
    uint64_t _gdistOracleChecked = 0;
    uint32_t _gdistOracleFrames = 0, _gdistOracleRefused = 0, _gdistOracleMism = 0, _gdistOracleSubsetMism = 0;
    uint32_t _gdistNegInjected = 0, _gdistNegHits = 0;

    SkinCombined _skinCombined;
    void emptyInvBindPoolIfDue();   // [INVBIND-REFILL] right before updateJointSSBO, once per frame
    void updateJointSSBO();
    // ── [ENGTHR] engine-owned frame thread (bottleneck report 5a, Inc-0 2026-07-12) ──
    // endFrame() = caller-thread preamble + ImGui finalization/deep clone + kick&join;
    // endFrameBody() = the full frame body (fence wait → acquire → SSBOs → record →
    // submit → present → frame-advance), runnable inline (=0 escape) or on the
    // engine thread. Inc-1 Step 4 keeps depth-1 same-frame join while handing a
    // caller-finalized, context-detached ImGui snapshot to the body.
    void endFrameBody();
    bool recoverFrameBoundary();
    void recreateFrameSync(uint32_t frameSlot);
    void engineThreadHandoff(const char* site = "join");   // site: [ENGTHR-WAIT] caller name
    void syncCommittedSceneDraws();
    // Default-off object-ID attribution dump. Reuses the existing R32_UINT
    // mesh-hash G-buffer target while OPENGIRL_RDCAPTURE_* is armed, so an
    // ordinary frame allocates and writes no additional attachment.
    void captureObjectAttribution(uint32_t presentNumber);
    struct EngineFrameJob {
        enum class Status : uint8_t {
            Pending, Success, AcquireOutOfDate, AcquireSurfaceLost,
            AcquireDeviceLost, AcquireError, SubmitDeviceLost, SubmitError,
            PresentOutOfDate, PresentSurfaceLost, PresentDeviceLost, PresentError,
            RecordError
        };
        uint64_t frameStamp = 0;
        uint64_t completionToken = 0;
        uint32_t frameSlot = 0;
        uint32_t acquiredImageIndex = 0;
        Status status = Status::Pending;
        VkResult result = VK_SUCCESS;
        bool submitted = false;
        bool advanceFrame = false;
        CameraParams frameCamera = {};
        EnvironmentParams frameEnv = {};
        SkyParams frameSky = {};
        WaterParams frameWater = {};
        CameraParams hudCamera = {};
        bool cameraSet = false;
        bool hudCameraSet = false;
        bool hudReuseRequested = false;
        bool skipOverlay = false;
        bool reuseScene = false;
        bool sceneGraphActive = false;
        bool sceneCommitDirty = false;
        bool invalidateBatchCache = false;
        uint32_t hoverHash = 0;
        uint32_t hoverEnable = 0;
        uint32_t sceneCommitPidOk = 0, sceneCommitPidDead = 0, sceneCommitPidZero = 0;
        uint32_t paletteCount = 0;
        float skinnedCommitMs = 0.0f;
        std::vector<LightData> frameLights;
        std::vector<DrawCommand> opaqueDrawList, transparentDrawList;
        std::vector<SkinnedDrawCommand> skinnedOpaqueDrawList, skinnedTransparentDrawList;
        std::vector<uint32_t> opaqueDrawHashes, transparentDrawHashes;
        std::vector<uint32_t> skinnedOpaqueDrawHashes, skinnedTransparentDrawHashes;
        std::vector<DrawCommand> terrainDrawList, waterDrawList, hudDrawList;
        std::vector<std::vector<float>> skinnedJointStorage;
        std::vector<std::vector<float>> skinnedInvBindStorage;
        std::unordered_map<const float*, const float*> jointIdentity;
        std::unordered_map<const float*, const float*> invBindIdentity;
        // Owned row-major worldMats copies, keyed by the ORIGINAL slot ptr
        // (jointIdentity maps a job's owned jointMatrices copy back to it).
        // Same value type as _palGatherSrc so runFrameJob can swap them.
        std::unordered_map<const float*, std::vector<float>> palGatherSrc;
        std::unordered_map<const float*, std::pair<uint32_t, uint32_t>> palHeapWritten;
        std::unordered_set<const float*> s2gFedPalettes;
        S2GProdFrameFeed s2gFeed;
        std::shared_ptr<OverlayDrawData> overlayDrawData;
        std::shared_ptr<const rp977::PreparedCapture> reflectionCapture;
        uint64_t reflectionGeometryRevision=0;
        uint64_t pinnedPayloadHash = 0;
        uint64_t sourceHash = 0, snapshotHash = 0, bodyHash = 0;
    };
    bool snapshotFrameJob(EngineFrameJob*& outJob);
    void runFrameJob(EngineFrameJob& job);
    uint64_t hashCurrentFrameInputs(uint64_t frameStamp, uint32_t frameSlot, bool sceneGraphActive,
                                    bool sceneCommitDirty) const;
    uint64_t hashFrameJob(const EngineFrameJob& job) const;
    // outJmRef/outIbRef/outIbRefBytes (optional): the unique joint/invBind palettes
    // this job's draws REFERENCE and their invBind byte volume. Free here — the
    // oracle already builds exactly those sets — and the honest denominator for the
    // [ENGTHR-SNAPSHOT] copied-counts once INC-1/INC-2 stop copying (2026-07-31).
    uint64_t hashPinnedFramePayload(const EngineFrameJob& job,
                                    uint32_t* outJmRef = nullptr,
                                    uint32_t* outIbRef = nullptr,
                                    uint64_t* outIbRefBytes = nullptr) const;
    void engineThreadKickAndJoin();
    void engineThreadKick();
    void engineThreadLoop();
    void bodyViewFoldLocked(uint64_t doneWakeNs);   // [BODYVIEW] caller holds _engineThreadMx
    void engineThreadStart();
    void engineThreadStop();
    int _engineThreadDepth = 2;             // 0 inline, 1 same-frame join, 2 overlap
    bool _engineThreadEnabled = false;
    std::thread _engineThread;
    std::mutex _engineThreadMx;
    std::mutex _engineHandoffMx;
    std::condition_variable _engineThreadCv;
    enum class EngJob : uint8_t { Free, Reserved, Kicked, Running, Done, Quit };
    EngJob _engineJobState = EngJob::Free;
    EngineFrameJob _engineFrameJobs[MAX_FRAMES_IN_FLIGHT];
    EngineFrameJob _callerFrameInputs;
    S2GProdFrameFeed _inlineS2gFeed;
    EngineFrameJob* _bodyFrameJob = nullptr;
    uint32_t _engNextJobIndex = 0;
    uint32_t _engKickedJobIndex = 0;
    bool _bodySceneGraphActive = false;
    bool _bodySceneCommitDirty = false;
    uint32_t _bodySceneCommitPidOk = 0, _bodySceneCommitPidDead = 0, _bodySceneCommitPidZero = 0;
    uint32_t _bodyPaletteCount = 0;
    float _bodySkinnedCommitMs = 0.0f;
    // [ENGTHR-ORACLE] sequence integrity: exactly one body per endFrame, monotonic
    // frame stamps, join-before-next-kick. NEGCTL (OPENGIRL_ENGINE_THREAD_NEGCTL=1)
    // skips one join per 240 frames — the oracle MUST fire (comparator liveness).
    uint64_t _engJobsKicked = 0, _engJobsJoined = 0, _engLastBodyFrame = ~0ull;
    uint64_t _engPublishSequence = 0;
    uint64_t _engExpectedCompletionToken = 0;
    uint32_t _engSeqMism = 0;               // cumulative — MUST stay 0 (negctl excepted)
    uint32_t _engNegctlHits = 0;
    bool _engNegctl = false;
    bool _engCopysetNegctl = false;
    uint32_t _engCopysetMism = 0;
    uint32_t _engCopysetNegctlHits = 0;
    uint32_t _engPinnedPayloadChecks = 0;
    uint32_t _engCopysetChecks = 0;         // sampled frames — copyMism is over THIS, not frame count
    bool _engSnapshotCopysetSampled = false; // did the last snapshot hash? (sourceHashMs/jobHashMs are 0 if not)
    // FB1S M-1: the skinned build's own wall inside the body, so bodyMs stays decomposable
    // and the falsifier (delta fbBuildMs must land in delta bodyMs at >= 0.70) is checkable.
    float _engBodyBuildMs = 0.0f;
    float _engJobMs = 0.0f;                 // last body wall-ms (the Inc-1 win preview)
    float _engHandoffWaitMs = 0.0f;
    std::atomic<uint64_t> _engJoinWaitNs{0};   // [JOINWAIT] sum of handoff waits since last take
    // [BODYVIEW] 2026-11-01. The body's own stamps, written by engine-frame inside the Done
    // critical section and folded into the sums below by the JOIN, under _engineThreadMx.
    // Folding at the join (not at completion) puts a row's sums on joinWaitMs's footing:
    // the bodies JOINED since the last take. See takeBodyView.
    struct EngBodyView { uint64_t wallNs = 0, buildNs = 0, wakeNs = 0, cycles = 0, cpu100ns = 0; };
    EngBodyView _engBvLast;                                  // guarded by _engineThreadMx
    std::chrono::steady_clock::time_point _engBodyEndTp{};   // guarded by _engineThreadMx
    bool _engBvKickFresh = false;   // guarded by _engineThreadMx; set only by engineThreadKick
    std::atomic<uint64_t> _engBvBodyNs{0}, _engBvBuildNs{0}, _engBvWakeNs{0},
                          _engBvDoneWakeNs{0}, _engBvCycles{0}, _engBvCpu100ns{0};
    float _engCallerEndMs = 0.0f;
    float _engSnapshotMs = 0.0f;
    float _engImguiCloneMs = 0.0f;
    float _engSnapshotSceneMs = 0.0f;
    float _engSnapshotSourceHashMs = 0.0f;
    float _engSnapshotTransferMs = 0.0f;
    float _engSnapshotMatricesMs = 0.0f;
    float _engSnapshotJobHashMs = 0.0f;
    // ownMatrices composition witnesses (2026-07-31 matricesMs design, measure-first).
    // SEMANTICS AFTER INC-1/INC-2 (do not misread these): jmUniq/ibUniq/ibBytes count
    // what ownMatrices STILL DEEP-COPIES this frame — with both increments ON that is
    // near-zero BY DESIGN (invBind: always 0; joints: only the gather-MISS baked
    // eye/lash palettes). They are NOT the referenced volume any more. The referenced
    // volume — the pre-change denominator — is jmRef/ibRef/ibRefBytes below, harvested
    // free from the pinned-payload oracle on ITS frame (frameStamp%120==59), which is
    // NOT the frame the [ENGTHR-SNAPSHOT] line prints; _engSnapshotRefFrame records
    // which frame they came from so the two can never be silently conflated.
    uint32_t _engSnapshotJmUniq = 0;      // joint palettes still deep-copied this frame
    uint32_t _engSnapshotIbUniq = 0;      // invBind buffers still deep-copied this frame
    uint64_t _engSnapshotIbBytes = 0;     // bytes still deep-copied this frame (invBind)
    uint32_t _engSnapshotJmRef = 0;       // unique joint palettes REFERENCED (sampled)
    uint32_t _engSnapshotIbRef = 0;       // unique invBind buffers REFERENCED (sampled)
    uint64_t _engSnapshotIbRefBytes = 0;  // invBind bytes REFERENCED (sampled) == pre-INC-1 copy volume
    uint64_t _engSnapshotRefFrame = ~0ull;// frameStamp the *Ref numbers were sampled on
    // Single-pass sizing guard (INC-2): jointCount is a function of the palette
    // pointer (one paletteId per pointer ⇒ one getJointCount), so the first draw on a
    // pointer fixes the copy extent. This counts draws that later presented a LARGER
    // jointCount on an already-seen pointer — expected identically 0. Such a draw is
    // left on its SOURCE pointer (never handed a short copy), so a nonzero value is a
    // premise violation to investigate, not a correctness break.
    uint32_t _engSnapJcMismN = 0;
    uint64_t _engBarrierStamp = ~0ull;
    float _engBarrierWaitMs = 0.0f;
    std::string _engBarrierSite;
    // D1 (MB1, 2026-08-13) — the BARRIER DEADLINE instruments. `waitMs` alone answers
    // "how long did the caller wait", which is NOT the question FB1 asks. FB1 adds
    // ~3.53 core-ms to the body and pays only if the caller reaches its first barrier
    // late enough to absorb it. That quantity is `slackMs` = (kick -> first barrier)
    // elapsed MINUS the body wall; negative slack means the deadline is already missed
    // and any body growth lands ~1:1 on the caller. `second`/`gapMs` price a relaxation
    // BEFORE it is built: relaxing the first site only pays by `gapMs`, because the
    // second site is promoted to first. See _D1_BARRIER_LEDGER_2026-08-13.md §0.4/§4.2.
    std::chrono::steady_clock::time_point _engKickTp{};
    bool _engKickTpValid = false;
    float _engBarrierFirstAtMs = 0.0f;  // kick -> first barrier, ms
    float _engBarrierSlackMs = 0.0f;    // (kick -> first barrier) - bodyMs; <0 = deadline missed
    float _engBarrierGapMs = 0.0f;      // first barrier -> second DISTINCT site, same frame
    std::string _engBarrierSite2;
    bool _engBarrierSecondSeen = false;
    // ── I-FB1 (2026-08-13) — the EARLIEST-SAFE-JOIN instrument. OBSERVATIONAL ONLY: it
    // takes no handoff, changes no behaviour, and is default-ON telemetry.
    //
    // WHY IT EXISTS. FB1 (skinned build -> endFrameBody) is priced against `slackMs`, which
    // measures the deadline at the frame's first EXISTING barrier. But FB1's read set is
    // written by two entry points that sit AHEAD of every existing barrier site and take
    // none: `engine_query_frustum_membership` (C2's fill of the single `g_frameSnap` static,
    // OpenGirl.hs:11215, every 2nd frame) and the occlusion drain's `g_occlFiltered` write
    // (OpenGirl.hs:11242, every frame). Whichever closure FB1 picks, the caller must join no
    // later than the earlier of those two -- so the deadline FB1 actually gets is
    // `earliestAtMs`, not `atMs`, and no instrument in the tree measures it.
    //
    // Slack is computed at the BARRIER PRINT, not here -- at candidate time `_engJobMs` is
    // still the PREVIOUS frame's body wall and would over-report on exactly the spike frames
    // the number is consulted about. That is D1 R3's instrument defect; it is not repeated.
    //
    // ⛔ SAMPLING: this must NOT ride the mod-120 phase the barrier print uses. The eviction
    // pass that reaches the frustum walk is gated `frameCount mod 2 == 0` (OpenGirl.hs:11213),
    // and `stamp % 120 == 119` selects only ODD stamps -- so a phase-locked read saw
    // earliestSeen=0 on 52 of 52 sampled frames and looked exactly like "the hazard never
    // happens". That is campaign law 14 (a sampler sharing a period with a periodic event
    // measures the event) biting the instrument written to check it. Every first barrier
    // contributes a sample; the mod-120 line prints the WINDOW's distribution.
    uint64_t _engEarliestStamp = ~0ull;   // job stamp this candidate belongs to
    float _engEarliestAtMs = 0.0f;        // kick -> first FB1-read-set writer, ms
    std::string _engEarliestSite;
    bool _engEarliestSeen = false;
    std::vector<float> _engEarliestSlackWin;  // per-window samples, drained at the print
    uint64_t _engEarliestFramesSeen = 0;      // cumulative: probe had power to fire
    uint64_t _engEarliestFramesMissed = 0;    // cumulative: no FB1-read-set writer that frame
    uint64_t _engEarliestFramesOther = 0;      // fired, but stamped a different job
    int64_t  _engEarliestLastDelta = 0;        // stamp - stampedStamp; 1 => landed after the barrier
    bool _engSkipFrame = false;
    bool _swapchainRecoveryPending = false;
    // [OODREBUILD] (owner bug 2026-09-28 "background freeze"): a swapchain that returned
    // VK_ERROR_OUT_OF_DATE_KHR must be REBUILT, even when the surface comes back at the
    // same extent (minimize -> restore). Set by noteSwapchainOutOfDate, consumed by
    // recoverFrameBoundary (PIN_ENGINE boundary). Opt-out OPENGIRL_OOD_REBUILD=0.
    bool _swapchainOutOfDate = false;
    int  _oodRebuildOn = -1;               // -1 = env not read yet
    uint64_t _oodEvents = 0;               // OUT_OF_DATE episodes seen
    uint64_t _oodRebuilds = 0;             // successful rebuilds
    uint64_t _oodSkippedFrames = 0;        // frames skipped while the surface was 0x0 (minimized)
    void noteSwapchainOutOfDate(const char* site);
    mutable std::recursive_mutex _paletteStateMx;
    // [SKMERGE-XMAT] one-time set-0 writes (bindings 13/14 buffer infos + full
    // default fill of the binding-15 texture array) — init-time, per FIF set.
    void writeXmatSceneBindings(VkDescriptorSet set, int frame);
    // [SKMERGE-XMAT] per-frame refresh of binding 15 slots [0, liveCount) on the
    // CURRENT frame's scene set (fence-waited — same discipline as updateMaterial's
    // descriptor writes). Handles re-resolve every frame: dead → default white.
    void writeXmatTexArrayForFrame();
    // OPENGIRL_PAL_SPARSE_ORACLE: shadow A/B — verify staging[_currentFrame] at the
    // palette's resident slot equals its CPU-heap bytes (what device[f] will render).
    void oracleCheckPalette(const float* heap, uint32_t jointOffset, uint32_t jointCount);
    // S1a gather oracle: byte-compare the just-transposed staging range [rs,rc) at
    // slot jointOffset against the Haskell-written heap (== the slotKey ptr) over the
    // same range. Accumulates driftN + maxAbsDiff (both must stay 0 — pure permutation).
    void oracleCheckPaletteGather(const float* heap, uint32_t jointOffset,
                                  uint32_t rs, uint32_t rc);
    void drawSkinnedBatchList(VkCommandBuffer cmd, VkPipelineLayout layout,
                              const std::vector<SkinnedDrawBatch>& batches, bool bindMaterials,
                              int dbgLayer = 0, SkDrawBindCounts* bindCounts = nullptr);

    // P4b: Multi-draw indirect
    struct IndirectGroup {
        BufferHandle   vertexBuffer;
        BufferHandle   indexBuffer;
        VkBuffer       realVertexBuffer = VK_NULL_HANDLE;
        VkBuffer       realIndexBuffer = VK_NULL_HANDLE;
        VkDeviceSize   vertexBindOffset = 0;
        MaterialHandle material;      // INVALID_MATERIAL for shadow
        uint32_t       firstCommand;  // offset into indirect buffer (command index)
        uint32_t       commandCount;  // draws in this group
        bool           index32 = false; // S28: true for uint32 indices
        bool           atlasMerged = false;
        bool position16 = false;
        uint64_t indexSum = 0;   // [GBSPAN] sum of indexCount x instanceCount over its commands (CPU-written values)
    };

    std::vector<IndirectGroup> _opaqueIndirectGroups;
    std::vector<IndirectGroup> _shadowIndirectGroups;
    std::vector<IndirectGroup> _hudIndirectGroups;
    std::vector<IndirectGroup> _terrainShadowIndirectGroups;
    std::vector<IndirectGroup> _skinnedOpaqueIndirectGroups;
    std::vector<IndirectGroup> _skinnedOpaqueOverflowGroups;  // [SKMERGE-XMAT] legacy lane
    std::vector<IndirectGroup> _skinnedShadowIndirectGroups;
    uint32_t _indirectCommandCount = 0;
    bool _supportsMultiDrawIndirect = false;
    bool _terrainShadowGroup = true;
    bool _terrainShadowGroupNegctl = false;
    uint32_t _terrainShadowGroupOracleFired = 0;
    uint32_t _terrainShadowGroupOracleMism = 0;
    uint32_t _terrainShadowGroupNegctlHits = 0;

    // [JSSBO-CD] lane-LB 2026-10-13: change-driven updateJointSSBO (engine/jssbo_cd.h). DEFAULT ON;
    // OPENGIRL_JSSBO_CD=0 = today's path (also the oracle's reference). PIN_ENGINE: all of it runs inside
    // updateJointSSBO on the frame body, under _paletteStateMx. No new thread, no FFI, no Haskell.
    //   _jcdOracle (OPENGIRL_JSSBO_CD_ORACLE=1, opt-in diagnostic): EVERY frame, each reuse is followed by
    //     today's full path in the same frame and the bytes are compared; today's output is what draws.
    //   _jcdNeg (OPENGIRL_JSSBO_CD_NEG=<kind>|rot): firing controls; armed only with the oracle.
    //   _jcdCount (OPENGIRL_JSSBO_CD_COUNT=1, witness): keys and would-reuse counts only, today's path draws.
    bool     _jcdOn = true, _jcdOracle = false, _jcdCount = false;
    int      _jcdNeg = 0;
    bool     _jcdSortValid = false;
    uint64_t _jcdSortKey = 0, _jcdSortLayoutGen = 0;
    uint64_t _jcdGrpKey = 0;          // this frame's opaque grpKey (feed order), set by the sort block
    bool     _jcdGrpKeyOk = false;    // ... and whether the sorted order is a reuse of the cached structure
    jcd::LaneCache<IndirectGroup> _jcdLane[3];   // 0 = opaque merged (or All), 1 = opaque overflow, 2 = shadow
    jcd::LaneCache<IndirectGroup>* _jcdCapture = nullptr;   // non-null while a full lane build is captured
    jcd::Counters _jcdCnt;
    std::vector<VkDrawIndexedIndirectCommand> _jcdScratchCmds;   // oracle frames only
    std::vector<IndirectGroup>                _jcdScratchGroups; // oracle frames only
    bool     _jcdNegLayoutArmed = false;   // NEG layout-bump armed this frame
    bool     _jcdNegWould = false;         // ... and the sort or a lane WOULD have reused under the pre-bump generation
    uint64_t _jcdNegPreGen = 0;            // the pre-bump generation
    uint64_t _jcdNegReuseBefore = 0;       // sortFast + all lane reuses when it armed
    uint64_t _jcdLastLayoutGen = 0;        // for the layoutBumpsSeen counter (the witness reports the bump rate)
    void jcdNoteMism(const char* what, uint64_t frame);

    // ignoreMaterial ([SKMERGE-XMAT] merged lane): the material term never breaks a
    // group (group.material = INVALID_MATERIAL; the caller draws with
    // bindMaterials=false — material state rides the per-draw record instead).
    void buildIndirectGroups(const std::vector<DrawBatch>& batches,
                             std::vector<IndirectGroup>& outGroups,
                             bool allowForce1Mat = false,
                             bool ignoreMaterial = false,
                             bool mergeAtlas = false);
    enum class SkinnedGroupLane : uint8_t { All, XmatMerged, XmatOverflow };
    void buildIndirectGroups(const std::vector<SkinnedDrawBatch>& batches,
                             std::vector<IndirectGroup>& outGroups,
                             SkinnedGroupLane lane,
                             bool allowForce1Mat = false,
                             bool ignoreMaterial = false,
                             bool mergeAtlas = false);
    void buildIndirectGroupsImpl(const std::vector<DrawBatch>* drawBatches,
                                 const std::vector<SkinnedDrawBatch>* skinnedBatches,
                                 std::vector<IndirectGroup>& outGroups,
                                 SkinnedGroupLane lane,
                                 bool allowForce1Mat,
                                 bool ignoreMaterial,
                                 bool mergeAtlas);
    void buildTerrainShadowGroups();
    void drawIndirectGroupList(VkCommandBuffer cmd, VkPipelineLayout layout,
                               const std::vector<IndirectGroup>& groups, bool bindMaterials,
                               SkDrawBindCounts* bindCounts = nullptr,
                               VkPipeline noCullPipeline = VK_NULL_HANDLE,
                               VkPipeline backCullPipeline = VK_NULL_HANDLE,
                               VkPipeline skinnedPipeline = VK_NULL_HANDLE,
                               VkPipeline skinnedPackedPipeline = VK_NULL_HANDLE);

    // GPU-driven Phase 1B: Draw-to-transform index map
    // Maps original opaque draw submission index → SSBO slot (UINT32_MAX = dropped).
    std::vector<uint32_t> _drawToTransformMap;

    // GPU-driven Phase 2: GPU frustum culling
    bool _gpuCullingEnabled = false;
    // Per-indirect-command world bounds (built during sortAndBatchDrawList)
    struct DrawBounds {
        float center[3];
        float radius;
    };
    std::vector<DrawBounds> _indirectDrawBounds;
    uint32_t _opaqueIndirectStart = 0;  // first opaque indirect cmd index
};
