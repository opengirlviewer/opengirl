#pragma once

#include "vk_context.h"
#include "rt_accel.h"

#include <cstdint>

// ======================================================================
// RTReflections -- Ray-traced reflections for glossy surfaces
//
// Traces reflection rays from G-buffer data (position + normal + roughness).
// Output: RGBA16F reflection texture blended into the lighting pass.
// Only traces for surfaces with roughness < threshold (skip fully rough).
// ======================================================================

// RT reflection quality presets
enum class RTReflectionQuality : uint32_t {
    Off = 0,
    Low = 1,      // quarter-res, 1 SPP
    Medium = 2,   // half-res, 1 SPP
    High = 3      // full-res, 1 SPP with temporal
};

// Push constants for reflection ray generation
struct RTReflectionPushConstants {
    float cameraPos[4];       // xyz + max reflection distance
    float invViewProj[16];
    uint32_t width;
    uint32_t height;
    uint32_t frameIndex;
    float roughnessThreshold; // skip surfaces above this roughness
};

class RTReflections {
public:
    void init(VulkanContext* ctx, RTAccel* accel, uint32_t width, uint32_t height);
    void cleanup();
    void recreateOnResize(uint32_t width, uint32_t height);

    // Trace reflection rays for current frame
    void traceRays(VkCommandBuffer cmd, VkAccelerationStructureKHR tlas,
                   VkImageView positionView, VkImageView normalView,
                   VkImageView albedoView,
                   const float cameraPos[3], const float invViewProj[16],
                   uint32_t frameIndex);

    // Output reflection texture for lighting pass
    VkImageView reflectionView() const { return _reflectionView; }
    VkSampler reflectionSampler() const { return _reflectionSampler; }

    // Quality control
    void setQuality(RTReflectionQuality quality) { _quality = quality; }
    RTReflectionQuality getQuality() const { return _quality; }
    void setRoughnessThreshold(float threshold) { _roughnessThreshold = threshold; }

    bool isEnabled() const { return _quality != RTReflectionQuality::Off; }

private:
    VulkanContext* _ctx = nullptr;
    RTAccel* _accel = nullptr;

    uint32_t _width = 0;
    uint32_t _height = 0;
    RTReflectionQuality _quality = RTReflectionQuality::Off;  // off by default (expensive)
    float _roughnessThreshold = 0.3f;

    // Reflection output image (RGBA16F)
    VkImage _reflectionImage = VK_NULL_HANDLE;
    VkDeviceMemory _reflectionMemory = VK_NULL_HANDLE;
    VkImageView _reflectionView = VK_NULL_HANDLE;
    VkSampler _reflectionSampler = VK_NULL_HANDLE;

    // RT pipeline
    VkPipeline _rtPipeline = VK_NULL_HANDLE;
    VkPipelineLayout _rtPipelineLayout = VK_NULL_HANDLE;
    VkDescriptorSetLayout _descriptorSetLayout = VK_NULL_HANDLE;
    VkDescriptorPool _descriptorPool = VK_NULL_HANDLE;
    VkDescriptorSet _descriptorSet = VK_NULL_HANDLE;

    // SBT
    VkBuffer _sbtBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _sbtMemory = VK_NULL_HANDLE;
    VkStridedDeviceAddressRegionKHR _rgenRegion = {};
    VkStridedDeviceAddressRegionKHR _missRegion = {};
    VkStridedDeviceAddressRegionKHR _hitRegion = {};
    VkStridedDeviceAddressRegionKHR _callRegion = {};

    // Helpers
    void createReflectionImage(uint32_t width, uint32_t height);
    void destroyReflectionImage();
    void createPipeline();
    void createDescriptors();
    void createSBT();
    void updateDescriptors(VkAccelerationStructureKHR tlas,
                           VkImageView positionView, VkImageView normalView,
                           VkImageView albedoView);
};
