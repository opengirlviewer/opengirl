#pragma once

#include "vk_context.h"

#include <vulkan/vulkan.h>

// Explicit inputs for the render-to-present seam. The first implementation is
// deliberately spatial: no SDK, no temporal history, and no invented motion or
// jitter data. Those fields remain explicit so a future backend cannot silently
// assume data the renderer does not produce.
struct UpscaleFrameData {
    VkExtent2D renderExtent = {0, 0};
    VkExtent2D presentExtent = {0, 0};

    VkImage inputImage = VK_NULL_HANDLE;
    VkImage outputImage = VK_NULL_HANDLE;

    VkImage depthImage = VK_NULL_HANDLE;
    VkImageView depthView = VK_NULL_HANDLE;

    VkImage motionVectorImage = VK_NULL_HANDLE;
    VkImageView motionVectorView = VK_NULL_HANDLE;
    bool motionVectorsAvailable = false;

    bool jitterAvailable = false;
    float jitterX = 0.0f;
    float jitterY = 0.0f;
};

class UpscalePass {
public:
    void init(VulkanContext* ctx, VkExtent2D renderExtent,
              VkExtent2D presentExtent, VkFormat colorFormat);
    void cleanup();
    void recreateOnResize(VkExtent2D renderExtent, VkExtent2D presentExtent);

    // PIN_ENGINE: called on the render thread after scene/HUD rendering and
    // immediately before native-resolution UI/present work.
    void recordBeforePresent(VkCommandBuffer cmd, const UpscaleFrameData& frame);

    // These legacy controls remain ABI-compatible. They describe a future
    // optional sharpening backend and never gate the required spatial scale.
    void setSharpness(float sharpness) { _sharpness = sharpness; }
    float getSharpness() const { return _sharpness; }
    void setEnabled(bool enabled) { _optionalSharpeningEnabled = enabled; }
    bool isEnabled() const { return _optionalSharpeningEnabled; }

    const char* filterName() const {
        return _filter == VK_FILTER_LINEAR ? "linear" : "nearest-fallback";
    }

private:
    VulkanContext* _ctx = nullptr;
    VkExtent2D _renderExtent = {0, 0};
    VkExtent2D _presentExtent = {0, 0};
    VkFormat _colorFormat = VK_FORMAT_UNDEFINED;
    VkFilter _filter = VK_FILTER_NEAREST;
    float _sharpness = 0.5f;
    bool _optionalSharpeningEnabled = false;
};
