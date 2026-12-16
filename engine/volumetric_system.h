#pragma once

#include "vk_context.h"
#include <atomic>
#include <cstdint>

// ======================================================================
// VolumetricSystem — volumetric light beams V1 ("unshadowed V1")
// [VOLUMETRIC V1 2026-10-03, lane L]
//
// One render-graph pass, "volumetric", recorded after "lighting" and before
// "forward" (vk_engine.cpp endFrameBody):
//   1. half-res march (shaders/volumetric.frag) into an RGBA16F target owned here:
//      rgb = in-scatter from PROJECTOR lights along the camera ray, a = march length;
//   2. depth-aware 2x upsample (shaders/volumetric_upsample.frag) blended ADDITIVELY
//      into PostProcessing's HDR target, through a LOAD render pass of our own.
// Both draws bind the engine scene descriptor set as set 0 (scene UBO binding 0,
// light SSBO binding 5) and a small set 1 of our own (depth / half-res target).
//
// Default ON. Opt-out OPENGIRL_VOLUMETRIC=0: the system is never initialised, the
// pass is never added, and the frame graph is the base graph. DEV-only overrides
// (no user UI), read once: OPENGIRL_VOLUMETRIC_DENSITY (float, replaces BASE),
// OPENGIRL_VOLUMETRIC_STEPS (int, the per-light sample cap) and
// OPENGIRL_VOLUMETRIC_MAX_LIGHTS (int 1..64, the beam-light cap). The V1 limits
// (unshadowed on the light side, no projector-texture modulation) are documented in
// volumetric.frag.
//
// [r2] BEAM-LIGHT CAP: each frame selectBeams() takes, from the packed light array the
// SSBO is filled from, the projectors whose radius sphere meets the view frustum, ranks
// them nearest first (distance to camera - radius, then intensity), keeps the first N
// (default 16) and record() hands their SSBO indices to the shader in push constants.
//
// NEGATIVE CONTROL (gate instrument only, default OFF): OPENGIRL_VOLUMETRIC_NEGCTL_TEMPORAL=1
// shifts the 4x4 Bayer start jitter by a per-frame offset, so a static scene's beams
// change frame to frame. It exists to prove a frame-stability gate can FAIL; it is not
// a quality mode.
// ======================================================================

struct VolumetricConfig {
    bool     enabled        = true;
    float    densityBase    = 0.0f;   // BASE: sigma = BASE * hazeDensity * densityMultiplier
    uint32_t steps          = 0;      // [r2] per-light sample cap (MAXS)
    uint32_t maxBeamLights  = 0;      // [r2] beam-light cap N
    bool     negctlTemporal = false;  // OPENGIRL_VOLUMETRIC_NEGCTL_TEMPORAL=1 (gate NEGCTL)
};

class VolumetricSystem {
public:
    // Environment, read ONCE (first call prints the one [VOLUMETRIC] stdout line).
    static const VolumetricConfig& config();

    // sceneSetLayout is borrowed (ResourceManager owns it); hdrView / depthView are
    // borrowed views of PostProcessing's HDR target and the swapchain depth image.
    void init(VulkanContext* ctx, VkDescriptorSetLayout sceneSetLayout,
              uint32_t fullWidth, uint32_t fullHeight,
              VkImageView hdrView, VkImageView depthView);
    void cleanup();
    // Device must be idle (both swapchain-recreate paths wait first). Call AFTER
    // PostProcessing::recreateOnResize, which replaces the HDR view.
    void recreateOnResize(uint32_t fullWidth, uint32_t fullHeight,
                          VkImageView hdrView, VkImageView depthView);

    // True once init() has run; the engine adds the graph pass only then.
    bool isReady() const { return _ready; }

    // Records both draws inline (own render passes). Expects depth in
    // DEPTH_STENCIL_READ_ONLY_OPTIMAL and the HDR target in COLOR_ATTACHMENT_OPTIMAL,
    // which the graph pass's declared reads/writes guarantee.
    void record(VkCommandBuffer cmd, VkDescriptorSet sceneDescSet);

    // [r2] Beam-light cap. PIN_ENGINE: called once per frame from
    // VulkanEngine::updateLightSSBO with POD in (the light array exactly as packed into the
    // SSBO, this frame's column-major view-projection and camera position); record() reads
    // the result later on the same engine frame path. No-op until init().
    void selectBeams(const LightBufferData& lights, const float viewProj[16], const float camPos[3]);

    // DEV-only capture (rides OPENGIRL_HDR_CAPTURE=1, like the HDR target): the half-res
    // in-scatter image as the march wrote it, resting in SHADER_READ_ONLY_OPTIMAL. NULL unless
    // the capture env was set at image creation (TRANSFER_SRC usage) and the pass has recorded
    // into the current image at least once. Never gates shading.
    VkImage captureImage() const {
        return (_ready && _captureable && _volWritten.load(std::memory_order_acquire))
            ? _volImage : VK_NULL_HANDLE;
    }
    uint32_t halfWidth() const { return _halfWidth; }
    uint32_t halfHeight() const { return _halfHeight; }

private:
    VulkanContext* _ctx = nullptr;
    bool _ready = false;
    VkDescriptorSetLayout _sceneSetLayout = VK_NULL_HANDLE;   // borrowed

    uint32_t _fullWidth = 0, _fullHeight = 0;
    uint32_t _halfWidth = 0, _halfHeight = 0;
    // NEGCTL only: advances once per recorded frame while negctlTemporal is on; stays 0
    // (the V1 jitter, unchanged) otherwise.
    uint32_t _negctlFrame = 0;
    // DEV capture: TRANSFER_SRC on the half-res image iff OPENGIRL_HDR_CAPTURE=1 (read once,
    // PostProcessing::hdrCaptureEnabled), and "the march has written the current image".
    bool _captureable = false;
    std::atomic<bool> _volWritten{false};

    // [r2] this frame's beam lights (selectBeams -> record), and the throttled witness
    uint8_t  _beamIdx[64] = {};
    uint32_t _beamCount = 0;
    uint32_t _beamCandidates = 0;
    int64_t  _beamLogNextNs = 0;

    // Half-res in-scatter target (RGBA16F): rgb = in-scatter, a = march length (m)
    VkImage        _volImage  = VK_NULL_HANDLE;
    VkDeviceMemory _volMemory = VK_NULL_HANDLE;
    VkImageView    _volView   = VK_NULL_HANDLE;

    VkSampler _sampler = VK_NULL_HANDLE;   // nearest/clamp; the shaders use texelFetch

    // March: CLEAR -> SHADER_READ_ONLY on the half-res target
    VkRenderPass  _marchRenderPass  = VK_NULL_HANDLE;
    VkFramebuffer _marchFramebuffer = VK_NULL_HANDLE;
    // Blend: LOAD/STORE on the HDR target, COLOR_ATTACHMENT_OPTIMAL in and out
    VkRenderPass  _blendRenderPass  = VK_NULL_HANDLE;
    VkFramebuffer _blendFramebuffer = VK_NULL_HANDLE;

    VkDescriptorSetLayout _marchSetLayout    = VK_NULL_HANDLE;  // b0 depth
    VkDescriptorSetLayout _upsampleSetLayout = VK_NULL_HANDLE;  // b0 half-res target, b1 depth
    VkDescriptorPool      _descriptorPool    = VK_NULL_HANDLE;
    VkDescriptorSet       _marchSet          = VK_NULL_HANDLE;
    VkDescriptorSet       _upsampleSet       = VK_NULL_HANDLE;

    VkPipelineLayout _marchLayout      = VK_NULL_HANDLE;
    VkPipeline       _marchPipeline    = VK_NULL_HANDLE;
    VkPipelineLayout _upsampleLayout   = VK_NULL_HANDLE;
    VkPipeline       _upsamplePipeline = VK_NULL_HANDLE;

    void initSampler();
    void initRenderPasses();
    void initDescriptors();
    void initPipelines();
    VkPipeline createFullscreenPipeline(const char* fragSpv, VkPipelineLayout layout,
                                        VkRenderPass renderPass, bool additive);
    void initResources(uint32_t fullWidth, uint32_t fullHeight, VkImageView hdrView);
    void cleanupResources();
    void writeDescriptors(VkImageView depthView);
};
