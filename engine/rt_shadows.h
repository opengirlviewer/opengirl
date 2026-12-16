#pragma once

#include "vk_context.h"
#include "rt_accel.h"

#include <cstdint>

// ======================================================================
// RTShadows -- Ray-traced shadow pass
//
// Traces shadow rays from G-buffer world positions toward the sun
// direction. Outputs a shadow mask texture (R8) sampled in the
// deferred lighting pass alongside the existing CSM shadow map.
//
// Uses 1 SPP (sample per pixel) with temporal accumulation for
// smooth penumbra. RT shadows SUPPLEMENT CSM, not replace it --
// CSM remains the fallback when RT hardware is unavailable.
// ======================================================================

// RT shadow quality presets
enum class RTShadowQuality : uint32_t {
    Off = 0,
    Low = 1,      // half-res, 1 SPP, no temporal
    Medium = 2,   // full-res, 1 SPP, temporal accumulation
    High = 3      // full-res, 1 SPP, temporal + denoising
};

// Push constants for the ray generation shader
struct RTShadowPushConstants {
    float sunDirection[4];    // normalized sun direction (xyz) + shadow softness (w)
    float cameraPos[4];       // camera position (xyz) + max shadow distance (w)
    float invViewProj[16];    // inverse view-projection matrix
    uint32_t width;
    uint32_t height;
    uint32_t frameIndex;      // for temporal accumulation jitter
    float temporalBlend;      // blend factor with previous frame (0.0 = no temporal)
};

class RTShadows {
public:
    void init(VulkanContext* ctx, RTAccel* accel, uint32_t width, uint32_t height);
    void cleanup();
    void recreateOnResize(uint32_t width, uint32_t height);

    // Trace shadow rays for current frame
    void traceRays(VkCommandBuffer cmd, VkAccelerationStructureKHR tlas,
                   VkImageView positionView, VkImageView normalView,
                   const float sunDir[3], const float cameraPos[3],
                   const float invViewProj[16], uint32_t frameIndex);

    // Output shadow mask for lighting pass
    VkImageView shadowMaskView() const { return _shadowMaskView; }
    VkSampler shadowMaskSampler() const { return _shadowMaskSampler; }

    // Quality control
    void setQuality(RTShadowQuality quality) { _quality = quality; }
    RTShadowQuality getQuality() const { return _quality; }

    bool isEnabled() const { return _quality != RTShadowQuality::Off; }

private:
    VulkanContext* _ctx = nullptr;
    RTAccel* _accel = nullptr;

    uint32_t _width = 0;
    uint32_t _height = 0;
    RTShadowQuality _quality = RTShadowQuality::Medium;

    // Shadow mask output image (R8_UNORM)
    VkImage _shadowMaskImage = VK_NULL_HANDLE;
    VkDeviceMemory _shadowMaskMemory = VK_NULL_HANDLE;
    VkImageView _shadowMaskView = VK_NULL_HANDLE;
    VkSampler _shadowMaskSampler = VK_NULL_HANDLE;

    // Previous frame shadow mask (for temporal accumulation)
    VkImage _prevShadowMaskImage = VK_NULL_HANDLE;
    VkDeviceMemory _prevShadowMaskMemory = VK_NULL_HANDLE;
    VkImageView _prevShadowMaskView = VK_NULL_HANDLE;

    // RT pipeline
    VkPipeline _rtPipeline = VK_NULL_HANDLE;
    VkPipelineLayout _rtPipelineLayout = VK_NULL_HANDLE;
    VkDescriptorSetLayout _descriptorSetLayout = VK_NULL_HANDLE;
    VkDescriptorPool _descriptorPool = VK_NULL_HANDLE;
    VkDescriptorSet _descriptorSet = VK_NULL_HANDLE;

    // Shader Binding Table (SBT)
    VkBuffer _sbtBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _sbtMemory = VK_NULL_HANDLE;
    VkStridedDeviceAddressRegionKHR _rgenRegion = {};
    VkStridedDeviceAddressRegionKHR _missRegion = {};
    VkStridedDeviceAddressRegionKHR _hitRegion = {};
    VkStridedDeviceAddressRegionKHR _callRegion = {};  // unused but required

    // Helpers
    void createShadowMask(uint32_t width, uint32_t height);
    void destroyShadowMask();
    void createPipeline();
    void createDescriptors();
    void createSBT();
    void updateDescriptors(VkAccelerationStructureKHR tlas,
                           VkImageView positionView, VkImageView normalView);
};
