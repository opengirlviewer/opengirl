#pragma once

#include <algorithm>

struct PbrEmissiveVec3 {
    float x = 0.0f;
    float y = 0.0f;
    float z = 0.0f;
};

// Exact CPU mirror of the shipped hue-preserving HDR emissive knee.
inline PbrEmissiveVec3 pbrApplyEmissiveKnee(
        PbrEmissiveVec3 emissive) noexcept {
    constexpr float threshold = 0.75f;
    constexpr float cap = 1.35f;
    const float peak = std::max(emissive.x,
        std::max(emissive.y, emissive.z));
    if (peak > threshold) {
        const float range = cap - threshold;
        const float compressed = threshold
            + range * (peak - threshold) / ((peak - threshold) + range);
        const float scale = compressed / peak;
        emissive.x *= scale;
        emissive.y *= scale;
        emissive.z *= scale;
    }
    return emissive;
}

inline PbrEmissiveVec3 pbrComposeLitEmission(
        const PbrEmissiveVec3& directLight,
        const PbrEmissiveVec3& ambientLight,
        const PbrEmissiveVec3& emissiveLinear) noexcept {
    const PbrEmissiveVec3 emission = pbrApplyEmissiveKnee(emissiveLinear);
    return {directLight.x + ambientLight.x + emission.x,
            directLight.y + ambientLight.y + emission.y,
            directLight.z + ambientLight.z + emission.z};
}
