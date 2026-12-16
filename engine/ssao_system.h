#pragma once

#include "vk_context.h"
#include <cstdint>
#include <array>
#include "renderer_types.h"

// SSAO System — HBAO+ quarter-resolution ambient occlusion
//
// Renders at quarter resolution (1/2 width x 1/2 height) for performance.
// Uses horizon-based ambient occlusion (HBAO+) with bilateral blur
// to prevent halo artifacts at depth discontinuities.
// Output bound at lighting pass descriptor set slot 4.

class SSAOSystem {
public:
    void init(VulkanContext* ctx, uint32_t fullWidth, uint32_t fullHeight);
    void cleanup();
    void recreateOnResize(uint32_t fullWidth, uint32_t fullHeight);

    // Toggle SSAO on/off at runtime
    void setEnabled(bool enabled) { _enabled = enabled; }
    bool isEnabled() const { return _enabled; }

    // Quality: 0 = low (4 samples), 1 = medium (8 samples), 2 = high (16 samples)
    void setQuality(uint32_t quality) { _quality = (quality > 2) ? 2 : quality; }
    uint32_t getQuality() const { return _quality; }

    // Set SSAO parameters
    void setRadius(float radius) { _radius = radius; }
    void setIntensity(float intensity) { _intensity = intensity; }
    void setBias(float bias) { _bias = bias; }

    // Record SSAO pass into command buffer (after G-buffer, before lighting)
    // Reads depth + normal from G-buffer, writes quarter-res AO texture.
    void recordSSAOPass(VkCommandBuffer cmd, uint32_t frameSlot, VkDescriptorSet sceneDescSet,
                        VkImageView depthView, VkImageView normalView,
                        uint32_t fullWidth, uint32_t fullHeight);

    // Record bilateral blur pass (runs after SSAO, writes to blurred AO output)
    void recordBlurPass(VkCommandBuffer cmd, uint32_t frameSlot, uint32_t fullWidth, uint32_t fullHeight);

    // Output image view (blurred AO) for binding into lighting descriptor set
    VkImageView aoOutputView() const { return _aoBlurredView; }
    VkImage aoOutputImage() const { return _aoBlurredImage; }
    VkSampler aoSampler() const { return _aoSampler; }

    // Quarter-res dimensions
    uint32_t aoWidth() const { return _aoWidth; }
    uint32_t aoHeight() const { return _aoHeight; }

private:
    VulkanContext* _ctx = nullptr;
    bool _enabled = true;
    uint32_t _quality = 1;  // medium by default
    float _radius = 0.5f;
    float _intensity = 1.5f;
    float _bias = 0.025f;

    uint32_t _aoWidth = 0;
    uint32_t _aoHeight = 0;

    // Quarter-res AO render target (raw SSAO output)
    VkImage        _aoImage = VK_NULL_HANDLE;
    VkDeviceMemory _aoMemory = VK_NULL_HANDLE;
    VkImageView    _aoView = VK_NULL_HANDLE;

    // Quarter-res blurred AO render target (bilateral blur output)
    VkImage        _aoBlurredImage = VK_NULL_HANDLE;
    VkDeviceMemory _aoBlurredMemory = VK_NULL_HANDLE;
    VkImageView    _aoBlurredView = VK_NULL_HANDLE;

    // Sampler for reading AO textures
    VkSampler _aoSampler = VK_NULL_HANDLE;

    // SSAO render pass + framebuffer (writes raw AO)
    VkRenderPass   _ssaoRenderPass = VK_NULL_HANDLE;
    VkFramebuffer  _ssaoFramebuffer = VK_NULL_HANDLE;

    // Blur render pass + framebuffer (writes blurred AO)
    VkRenderPass   _blurRenderPass = VK_NULL_HANDLE;
    VkFramebuffer  _blurFramebuffer = VK_NULL_HANDLE;

    // SSAO pipeline
    VkDescriptorSetLayout _ssaoDescSetLayout = VK_NULL_HANDLE;
    std::array<VkDescriptorSet, kEngineFramesInFlight> _ssaoDescSets{};
    VkPipelineLayout      _ssaoPipelineLayout = VK_NULL_HANDLE;
    VkPipeline            _ssaoPipeline = VK_NULL_HANDLE;

    // Blur pipeline
    VkDescriptorSetLayout _blurDescSetLayout = VK_NULL_HANDLE;
    std::array<VkDescriptorSet, kEngineFramesInFlight> _blurDescSets{};
    VkPipelineLayout      _blurPipelineLayout = VK_NULL_HANDLE;
    VkPipeline            _blurPipeline = VK_NULL_HANDLE;

    // Noise texture (4x4 random rotation vectors)
    VkImage        _noiseImage = VK_NULL_HANDLE;
    VkDeviceMemory _noiseMemory = VK_NULL_HANDLE;
    VkImageView    _noiseView = VK_NULL_HANDLE;

    // Descriptor pool for SSAO descriptors
    VkDescriptorPool _descriptorPool = VK_NULL_HANDLE;

    // Push constant data for SSAO pass
    struct SSAOPushConstants {
        float radius;
        float intensity;
        float bias;
        uint32_t sampleCount;
        float invWidth;   // 1.0 / aoWidth
        float invHeight;  // 1.0 / aoHeight
        float nearPlane;
        float farPlane;
    };

    // Push constant data for blur pass
    struct BlurPushConstants {
        float invWidth;
        float invHeight;
        float depthThreshold;  // bilateral depth threshold
        float pad;
    };

    void initResources(uint32_t fullWidth, uint32_t fullHeight);
    void initNoiseTexture();
    void initRenderPasses();
    void initFramebuffers();
    void initDescriptorPool();
    void initSSAOPipeline();
    void initBlurPipeline();
    void initDescriptorSets();
    void cleanupResources();
    void updateDescriptorSets(uint32_t frameSlot, VkImageView depthView, VkImageView normalView);
};
