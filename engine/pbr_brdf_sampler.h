#pragma once
#include <vulkan/vulkan.h>
// BRDF LUT contract: one mip, identical linear min/mag filtering, no anisotropy,
// LOD clamped to zero. Explicit LOD0 therefore preserves active-layer samples.
inline VkSamplerCreateInfo pbrBrdfSamplerInfo() {
 VkSamplerCreateInfo ci{};ci.sType=VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
 ci.magFilter=ci.minFilter=VK_FILTER_LINEAR;
 ci.addressModeU=ci.addressModeV=ci.addressModeW=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
 return ci;
}
