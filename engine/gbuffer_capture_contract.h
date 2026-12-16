#pragma once
#include <vulkan/vulkan.h>
#include <cstdint>
#include <cstddef>
#include <limits>

// Shared with the actual G-buffer image/view constructors.
namespace gbuffer_capture {
constexpr VkFormat albedoFormat = VK_FORMAT_R8G8B8A8_SRGB;
constexpr VkFormat vectorFormat = VK_FORMAT_R16G16B16A16_SFLOAT;
constexpr VkImageUsageFlags colorUsage = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
    VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
constexpr uint64_t maxCaptureBytes = 1024ull*1024*1024;
struct Format { uint32_t bytes; VkImageAspectFlags copyAspect, barrierAspect; bool depth; };
inline Format describe(VkFormat f) {
    switch (f) {
    case albedoFormat: return {4,VK_IMAGE_ASPECT_COLOR_BIT,VK_IMAGE_ASPECT_COLOR_BIT,false};
    case vectorFormat: return {8,VK_IMAGE_ASPECT_COLOR_BIT,VK_IMAGE_ASPECT_COLOR_BIT,false};
    case VK_FORMAT_R32G32B32A32_SFLOAT: return {16,VK_IMAGE_ASPECT_COLOR_BIT,VK_IMAGE_ASPECT_COLOR_BIT,false};
    case VK_FORMAT_D32_SFLOAT: return {4,VK_IMAGE_ASPECT_DEPTH_BIT,VK_IMAGE_ASPECT_DEPTH_BIT,true};
    case VK_FORMAT_D32_SFLOAT_S8_UINT: return {4,VK_IMAGE_ASPECT_DEPTH_BIT,VK_IMAGE_ASPECT_DEPTH_BIT|VK_IMAGE_ASPECT_STENCIL_BIT,true};
    default: return {}; // No invented D16/D24/packed-depth interpretation.
    }
}
inline bool checkedSize(uint32_t w,uint32_t h,VkFormat format,uint64_t& bytes) {
    bytes=0;const auto f=describe(format);
    if(!w||!h||!f.bytes)return false;
    const uint64_t pixels=uint64_t(w)*h;
    if(pixels>maxCaptureBytes/f.bytes || pixels>std::numeric_limits<size_t>::max()/f.bytes)return false;
    bytes=pixels*f.bytes;return true;
}
}
