#pragma once

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vk_context.h"
#include "renderer_types.h"

#include <vector>
#include <cstdint>
#include <cstdlib>

class PostProcessing {
public:
    void init(VulkanContext* ctx, VkExtent2D renderExtent, VkExtent2D presentExtent,
              VkFormat swapchainFormat,
              VkImageView depthView,
              const std::vector<VkImageView>& swapchainImageViews,
              VkRenderPass lightingRenderPass, VkRenderPass forwardRenderPass);
    void cleanup();

    // Drop only extent-bound resources before the WSI/depth image views they
    // reference are destroyed. Safe to call again from recreateOnResize().
    void releaseResizeTargets() { if (_ctx) cleanupResizeable(); }

    void recreateOnResize(VkExtent2D renderExtent, VkExtent2D presentExtent,
                          VkImageView depthView,
                          const std::vector<VkImageView>& swapchainImageViews,
                          VkRenderPass lightingRenderPass, VkRenderPass forwardRenderPass);

    // Getters for resources used by other passes
    VkImageView hdrView() const { return _hdrView; }
    VkFramebuffer hdrFramebuffer() const { return _hdrFramebuffer; }
    VkFramebuffer hdrForwardFramebuffer() const { return _hdrForwardFramebuffer; }
    VkImage hdrImage() const { return _hdrImage; }
    // [LLAW] diagnostic only (default off): OPENGIRL_HDR_CAPTURE=1 creates the HDR
    // target with TRANSFER_SRC so captureGBuffer can read it back.
    static bool hdrCaptureEnabled() {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B7 HDR capture: dev flavor only (owner ruling 2026-11-10)
        static const bool on = [](){ const char* e = og_getenv("OPENGIRL_HDR_CAPTURE"); return e && e[0] == '1'; }();
        return on;
#else
        return false;   // user flavor: no HDR capture
#endif
    }

    // Bloom resource getters (for render graph pass registration)
    VkImage bloomImage(int index) const { return _bloomImages[index]; }
    VkImageView bloomView(int index) const { return _bloomViews[index]; }
    VkFramebuffer bloomFramebuffer(int index) const { return _bloomFramebuffers[index]; }
    VkRenderPass bloomRenderPass() const { return _bloomRenderPass; }
    VkRenderPass compositeRenderPass() const { return _compositeRenderPass; }
    VkFramebuffer compositeFramebuffer(uint32_t imageIndex) const {
        return _scaledPresent ? _upscaleInputFramebuffer : _compositeFramebuffers[imageIndex];
    }
    // Low-resolution scene/HUD target consumed by UpscalePass immediately before
    // native-resolution UI. Null in Native mode, whose old direct path is retained.
    bool scaledPresent() const { return _scaledPresent; }
    VkImage upscaleInputImage() const { return _upscaleInputImage; }
    VkImageView upscaleInputView() const { return _upscaleInputView; }
    uint32_t bloomWidth() const { return _bloomWidth; }
    uint32_t bloomHeight() const { return _bloomHeight; }

    // FXAA post-process (default-ON; opt-out via OPENGIRL_FXAA=0).
    // When enabled the composite pass writes to the LDR intermediate
    // (compositeLdrFramebuffer/ldrImage), then the FXAA pass samples that and
    // writes the swapchain (reusing compositeFramebuffer + compositeRenderPass).
    // When disabled, composite writes the swapchain directly (legacy path) and
    // none of the FXAA resources are created/used.
    bool fxaaEnabled() const { return _fxaaEnabled; }
    VkImage ldrImage() const { return _ldrImage; }
    VkImageView ldrView() const { return _ldrView; }
    VkFramebuffer compositeLdrFramebuffer() const { return _compositeLdrFramebuffer; }
    VkRenderPass fxaaRenderPass() const { return _compositeRenderPass; }

    // Per-pass recording (called from render graph execute callbacks)
    void recordExtract(VkCommandBuffer cmd);
    void recordBlurH(VkCommandBuffer cmd);
    void recordBlurV(VkCommandBuffer cmd);
    void recordComposite(VkCommandBuffer cmd, VkExtent2D swapchainExtent);
    void recordFxaa(VkCommandBuffer cmd, VkExtent2D swapchainExtent);

    void setBloomSettings(const BloomSettings& s) { _bloomSettings = s; }
    BloomSettings getBloomSettings() const { return _bloomSettings; }

    void setExposure(float e) { _exposure = e; }
    float getExposure() const { return _exposure; }

    // S48: Set bloom source to emissive G-buffer (only emissive/glow objects bloom)
    void setBloomSourceView(VkImageView emissiveView);

    // v2 Phase 2A.3: bind the mesh-UUID-hash R32_UINT G-buffer attachment to
    // the composite descriptor set (binding 2). Called after PostProcessing.init
    // + after every recreateOnResize since the underlying image is recreated.
    void setMeshHashView(VkImageView meshHashView);

    // F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): bind the
    // previous-frame mesh-hash mirror to composite binding 4. Composite shader
    // falls back to this when the live texel (binding 2) is 0, bridging the
    // single-frame draw drops that cause the outline to flicker out under
    // sustained atlas-eviction churn.
    void setMeshHashViewPrev(VkImageView meshHashViewPrev);

    // v2 Phase 2A.4: bind the hover-pixel atomic counter buffer to composite
    // descriptor set binding 3. ResourceManager owns the buffer; PostProcessing
    // just writes the descriptor. Called once at init.
    void setHoverPixelCounterBuffer(VkBuffer counterBuf);

    // 2026-09-13: bind the whole-avatar hover-set SSBO to composite binding 5.
    // The composite shader reads it to decide membership, so the gold outline
    // traces the union silhouette of an avatar and everything it wears.
    void setHoverSetBuffer(VkBuffer setBuf, VkDeviceSize range);

    // v2 Phase 2A.3: set the hover-mesh hash + enable flag pushed to the composite
    // shader each frame. enable==0 disables the outline branch (zero per-pixel cost
    // when annotation mode is off).
    void setHoverHash(uint32_t hash, uint32_t enable) { _hoverHash = hash; _hoverEnable = enable; }

private:
    VulkanContext* _ctx = nullptr;

    // HDR render target
    VkImage _hdrImage = VK_NULL_HANDLE;
    VkDeviceMemory _hdrMemory = VK_NULL_HANDLE;
    VkImageView _hdrView = VK_NULL_HANDLE;

    // Bloom ping-pong targets
    VkImage _bloomImages[2] = {VK_NULL_HANDLE, VK_NULL_HANDLE};
    VkDeviceMemory _bloomMemory[2] = {VK_NULL_HANDLE, VK_NULL_HANDLE};
    VkImageView _bloomViews[2] = {VK_NULL_HANDLE, VK_NULL_HANDLE};
    VkSampler _bloomSampler = VK_NULL_HANDLE;
    uint32_t _bloomWidth = 0;
    uint32_t _bloomHeight = 0;

    // HDR framebuffers
    VkFramebuffer _hdrFramebuffer = VK_NULL_HANDLE;
    VkFramebuffer _hdrForwardFramebuffer = VK_NULL_HANDLE;

    // Bloom render passes, framebuffers, pipelines
    VkRenderPass _bloomRenderPass = VK_NULL_HANDLE;
    VkRenderPass _compositeRenderPass = VK_NULL_HANDLE;
    VkFramebuffer _bloomFramebuffers[2] = {VK_NULL_HANDLE, VK_NULL_HANDLE};
    std::vector<VkFramebuffer> _compositeFramebuffers;

    VkDescriptorSetLayout _bloomDescSetLayout = VK_NULL_HANDLE;
    VkDescriptorSetLayout _compositeDescSetLayout = VK_NULL_HANDLE;
    VkPipelineLayout _bloomPipelineLayout = VK_NULL_HANDLE;
    VkPipelineLayout _compositePipelineLayout = VK_NULL_HANDLE;
    VkPipeline _bloomExtractPipeline = VK_NULL_HANDLE;
    VkPipeline _bloomBlurPipeline = VK_NULL_HANDLE;
    VkPipeline _compositePipeline = VK_NULL_HANDLE;

    VkDescriptorPool _bloomDescriptorPool = VK_NULL_HANDLE;
    VkDescriptorSet _bloomExtractDescSet = VK_NULL_HANDLE;
    VkDescriptorSet _bloomBlurDescSets[2] = {VK_NULL_HANDLE, VK_NULL_HANDLE};
    VkDescriptorSet _compositeDescSet = VK_NULL_HANDLE;

    BloomSettings _bloomSettings;
    float _exposure = 1.0f;

    // v2 Phase 2A.3: per-pixel mesh-hash sampler binding for composite outline pass.
    // _meshHashSampler is NEAREST-only (R32_UINT can't be linearly filtered). View
    // handle is set from the DeferredRenderer's gbuf attachment and rebound on resize.
    VkImageView _meshHashView = VK_NULL_HANDLE;
    VkSampler _meshHashSampler = VK_NULL_HANDLE;
    // F5: previous-frame mesh-hash view (binding 4). Re-uses _meshHashSampler
    // (same NEAREST-only R32_UINT semantics).
    VkImageView _meshHashViewPrev = VK_NULL_HANDLE;
    uint32_t _hoverHash = 0;
    uint32_t _hoverEnable = 0;

    // v2 Phase 2A.4: hover-pixel atomic counter SSBO (owned by ResourceManager,
    // referenced here for descriptor binding 3). Set via setHoverPixelCounterBuffer.
    VkBuffer _hoverPixelCounterBuf = VK_NULL_HANDLE;
    // 2026-09-13: hover-set SSBO (owned by ResourceManager, bound at binding 5).
    VkBuffer _hoverSetBuf = VK_NULL_HANDLE;
    VkDeviceSize _hoverSetRange = 0;

    // FXAA post-process (default-ON, opt-out OPENGIRL_FXAA=0). Read once in init().
    bool _fxaaEnabled = true;
    // Swapchain color format, stored so initResources() can size the LDR
    // intermediate to match across recreate-on-resize (which doesn't pass format).
    VkFormat _swapchainFormat = VK_FORMAT_UNDEFINED;

    // LDR intermediate the composite pass writes when FXAA is on. Same format as
    // the swapchain (B8G8R8A8_SRGB); COLOR_ATTACHMENT | SAMPLED usage. Recreated
    // on resize alongside the other render targets.
    VkImage _ldrImage = VK_NULL_HANDLE;
    VkDeviceMemory _ldrMemory = VK_NULL_HANDLE;
    VkImageView _ldrView = VK_NULL_HANDLE;
    VkFramebuffer _compositeLdrFramebuffer = VK_NULL_HANDLE;

    // Present-upscale input. Allocated only when renderExtent != presentExtent;
    // COLOR_ATTACHMENT for composite/HUD, TRANSFER_SRC for the v1 linear hook,
    // SAMPLED for a future spatial/temporal backend.
    bool _scaledPresent = false;
    VkImage _upscaleInputImage = VK_NULL_HANDLE;
    VkDeviceMemory _upscaleInputMemory = VK_NULL_HANDLE;
    VkImageView _upscaleInputView = VK_NULL_HANDLE;
    VkFramebuffer _upscaleInputFramebuffer = VK_NULL_HANDLE;

    // FXAA pipeline (reuses _compositeRenderPass + lighting.vert fullscreen tri).
    VkDescriptorSetLayout _fxaaDescSetLayout = VK_NULL_HANDLE;
    VkPipelineLayout _fxaaPipelineLayout = VK_NULL_HANDLE;
    VkPipeline _fxaaPipeline = VK_NULL_HANDLE;
    VkDescriptorSet _fxaaDescSet = VK_NULL_HANDLE;

    // Init helpers
    void initResources(VkExtent2D renderExtent);
    void initRenderPasses(VkFormat swapchainFormat);
    void initPipelines();
    void initDescriptors();
    void initFramebuffers(VkExtent2D renderExtent, VkImageView depthView,
                          const std::vector<VkImageView>& swapchainImageViews,
                          VkRenderPass lightingRenderPass, VkRenderPass forwardRenderPass);
    void updateDescriptors();
    void cleanupResizeable();
};
