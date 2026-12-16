#pragma once

#include "vk_context.h"

// ======================================================================
// IBLSystem — Image-Based Lighting resource generation and management
//
// Generates BRDF LUT, irradiance cubemap, and prefiltered environment
// cubemap for split-sum IBL approximation.  Created once at init time;
// textures are resolution-independent and survive swapchain recreation.
// ======================================================================

class IBLSystem {
public:
    void init(VulkanContext* ctx, VkDescriptorSet* sceneDescSets, int descSetCount);
    void cleanup();

    bool isReady() const { return _iblReady; }

    VkImageView irradianceView() const { return _irradianceView; }
    VkImageView prefilteredView() const { return _prefilteredView; }
    VkImageView brdfLUTView() const { return _brdfLUTView; }

    VkSampler iblSampler() const { return _iblSampler; }
    VkSampler brdfSampler() const { return _brdfSampler; }

private:
    void generateBRDFLUT();
    void generateEnvironmentCubemap(VkDescriptorSet sceneDescSet);

    VulkanContext* _ctx = nullptr;

    // Irradiance cubemap
    VkImage _irradianceMap = VK_NULL_HANDLE;
    VkDeviceMemory _irradianceMemory = VK_NULL_HANDLE;
    VkImageView _irradianceView = VK_NULL_HANDLE;

    // Prefiltered environment cubemap
    VkImage _prefilteredMap = VK_NULL_HANDLE;
    VkDeviceMemory _prefilteredMemory = VK_NULL_HANDLE;
    VkImageView _prefilteredView = VK_NULL_HANDLE;

    // BRDF integration LUT
    VkImage _brdfLUT = VK_NULL_HANDLE;
    VkDeviceMemory _brdfLUTMemory = VK_NULL_HANDLE;
    VkImageView _brdfLUTView = VK_NULL_HANDLE;

    // Samplers
    VkSampler _iblSampler = VK_NULL_HANDLE;
    VkSampler _brdfSampler = VK_NULL_HANDLE;

    bool _iblReady = false;
};
