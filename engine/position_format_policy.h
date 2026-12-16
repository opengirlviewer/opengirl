#pragma once

#include <vulkan/vulkan.h>

namespace position_format {

// Exact "0" opts out for matched cost controls. Unset, "1", and malformed
// values use the owner-verified RGBA32F default. Call only at renderer init.
inline VkFormat select(const char* diagnosticPosition32) noexcept {
    return diagnosticPosition32
        && diagnosticPosition32[0] == '0'
        && diagnosticPosition32[1] == '\0'
        ? VK_FORMAT_R16G16B16A16_SFLOAT
        : VK_FORMAT_R32G32B32A32_SFLOAT;
}

}  // namespace position_format
