#pragma once

#include "vk_context.h"
#include "skin_vertex_gpu_input.h"   // VQUANT probe pipeline selector

// S2 SHADOW-RES (2026-08-01, task #40): the shadow map resolution is env-tiered and
// resolved ONCE at first call. OPENGIRL_SHADOW_RES in {1024, 2048, 4096}; DEFAULT 2048
// (ships default-ON per the project default-on rule — 1024 is the opt-OUT tier).
//
// The light ortho frustum is fixed at +/-48m per side (vk_engine.cpp mat4Ortho), so the
// tier maps directly to shadow texel density on the ground:
//     1024 -> 9.4 cm/texel     2048 -> 4.7 cm/texel     4096 -> 2.3 cm/texel
// Cost is on the SHADOW PASS ONLY (depth-only raster + the PCF taps' cache footprint);
// it does not touch g-buffer/lighting resolution. VRAM: 4 / 16 / 64 MB at D32.
//
// All three tiers are safe on any conformant device without a limits query: Vulkan
// guarantees maxImageDimension2D >= 4096 and maxFramebufferWidth/Height >= 4096.
//
// The lighting/forward shaders derive their PCF texel step from textureSize(shadowMap,0)
// (lighting.frag:111, forward.frag:124) — they are resolution-independent, so changing
// the tier needs NO shader recompile and the PCF kernel stays one-texel-per-tap.
uint32_t opengirlShadowMapSize();

// SHADOW-QUALITY SLIDER (2026-08-04): the tier is RUNTIME-MUTABLE so the graphics
// panel can re-tier live. OPENGIRL_SHADOW_RES still seeds the INITIAL value, so a
// launch with no GUI interaction behaves exactly as before this change.
//
// Returns true if the value was accepted AND actually differs from the current one
// (i.e. "a recreate is required"); false for an off-tier value or a no-op set. The
// 8192 tier is accepted here but is NOT universally supported — VulkanEngine::
// setShadowQuality() clamps against the real device limits before calling this.
bool opengirlSetShadowMapSize(uint32_t newSize);

// CLIFF-HEADROOM (2026-08-04): the shadow map's depth format, resolved ONCE against the
// physical device. Prefers VK_FORMAT_D32_SFLOAT (depth-only) over the context's
// stencil-capable D32_SFLOAT_S8_UINT, because nothing in the shadow path touches
// stencil — depth precision is identical, the stencil plane is pure waste (16MB at the
// default 2048 tier). Falls back to ctx->depthFormat, loudly, on any device that does
// not advertise DEPTH_STENCIL_ATTACHMENT + SAMPLED_IMAGE + SAMPLED_IMAGE_FILTER_LINEAR
// for D32_SFLOAT in optimal tiling. See shadow_system.cpp for the full rationale.
VkFormat opengirlShadowDepthFormat(VulkanContext* ctx);

class ShadowSystem {
public:
    void init(VulkanContext* ctx, VkDescriptorSetLayout sceneDescSetLayout,
              VkDescriptorSetLayout materialDescSetLayout);
    void cleanup();

    // SHADOW-QUALITY SLIDER (2026-08-04): live re-tier. Destroys and recreates ONLY
    // the size-dependent objects (image + memory + view + sampler + framebuffer) at
    // the size opengirlShadowMapSize() now reports.
    //
    // The render pass (format-only) and all three pipelines (shadow, skinned, alpha)
    // are resolution-INDEPENDENT because the shadow pass sets viewport and scissor
    // dynamically from mapSize() at record time every frame (vk_engine.cpp), so they
    // are deliberately kept — a tier change costs one small allocation, never a
    // pipeline rebuild or a shader recompile.
    //
    // PRECONDITION: the caller must have made the device idle. The sampler is
    // recreated too (not strictly size-dependent) purely so this can reuse
    // initResources() as the single creation path instead of duplicating it; that
    // makes the combined-image-sampler descriptor rewrite mandatory afterwards,
    // which setShadowQuality() does for both the scene and HUD sets.
    void recreateOnResize();

    // S2: was `static constexpr uint32_t MAP_SIZE = 1024;` — now runtime-tiered.
    // Every allocation/atlas/framebuffer/viewport/scissor site and the texel-snap
    // math read this same accessor, so no site can silently keep the old constant.
    static uint32_t mapSize() { return opengirlShadowMapSize(); }

    VkImage shadowImage() const { return _shadowImage; }
    // CLIFF-HEADROOM: the ACTUAL format of _shadowImage. The render-graph import in
    // vk_engine must pass this, not _ctx.depthFormat — render_graph infers the barrier
    // aspect mask from the format, and a DEPTH|STENCIL barrier against a stencil-less
    // image is undefined behaviour.
    VkFormat depthFormat() const { return _depthFormat; }
    VkImageView shadowView() const { return _shadowView; }
    VkSampler shadowSampler() const { return _shadowSampler; }
    VkRenderPass renderPass() const { return _shadowRenderPass; }
    VkFramebuffer framebuffer() const { return _shadowFramebuffer; }
    VkPipelineLayout pipelineLayout() const { return _shadowPipelineLayout; }
    VkPipeline pipeline() const { return _shadowPipeline; }

    // P5b: Skinned shadow pipeline
    VkPipelineLayout skinnedPipelineLayout() const { return _skinnedShadowPipelineLayout; }
    VkPipeline skinnedPipeline() const { return skinVqSelect(_skinnedShadowPipeline, _skinnedShadowPipelineRef); }
    VkPipeline skinnedPipeline16() const { return _skinnedShadowPipeline16; }

    // FOLIAGE-ALPHA shadow v2: alpha-tested shadow pipeline for the transparent
    // pool (set 0 = scene, set 1 = material — samples albedo alpha, discards <0.5).
    VkPipelineLayout alphaPipelineLayout() const { return _shadowAlphaPipelineLayout; }
    VkPipeline alphaPipeline() const { return _shadowAlphaPipeline; }

private:
    VulkanContext* _ctx = nullptr;

    VkImage _shadowImage = VK_NULL_HANDLE;
    VkFormat _depthFormat = VK_FORMAT_UNDEFINED;   // CLIFF-HEADROOM: set in initResources
    VkDeviceMemory _shadowMemory = VK_NULL_HANDLE;
    VkImageView _shadowView = VK_NULL_HANDLE;
    VkSampler _shadowSampler = VK_NULL_HANDLE;
    VkRenderPass _shadowRenderPass = VK_NULL_HANDLE;
    VkFramebuffer _shadowFramebuffer = VK_NULL_HANDLE;
    VkPipelineLayout _shadowPipelineLayout = VK_NULL_HANDLE;
    VkPipeline _shadowPipeline = VK_NULL_HANDLE;

    // P5b: Skinned shadow
    VkPipelineLayout _skinnedShadowPipelineLayout = VK_NULL_HANDLE;
    VkPipeline _skinnedShadowPipeline16 = VK_NULL_HANDLE;
    VkPipeline _skinnedShadowPipeline = VK_NULL_HANDLE;
    VkPipeline _skinnedShadowPipelineRef = VK_NULL_HANDLE;   // VQUANT probe clone (diagnostic)

    // FOLIAGE-ALPHA shadow v2
    VkPipelineLayout _shadowAlphaPipelineLayout = VK_NULL_HANDLE;
    VkPipeline _shadowAlphaPipeline = VK_NULL_HANDLE;

    void initResources();
    void initRenderPass();
    void initFramebuffer();
    void initPipeline(VkDescriptorSetLayout sceneDescSetLayout,
                      VkDescriptorSetLayout materialDescSetLayout);
};
