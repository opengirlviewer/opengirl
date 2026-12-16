#pragma once

#include <cmath>

// Shared CPU oracle for KHR_materials_ior.  The exact zero value is the
// ratified compatibility case and represents an effective infinite IOR.
inline bool pbrIorValid(float ior) noexcept {
    return std::isfinite(ior) && (ior == 0.0f || ior >= 1.0f);
}

inline float pbrDielectricF0(float ior) noexcept {
    if (ior == 0.0f) return 1.0f;
    const float ratio = (ior - 1.0f) / (ior + 1.0f);
    return ratio * ratio;
}

// Deferred material type and dielectric F0 share emissive alpha.  Preserve
// the historic default-IOR PBR bit pattern exactly (0.5), keep the full valid
// IOR range inside the existing PBR classifier interval, and leave 0/1 for
// legacy/fullbright unchanged.
inline float pbrIorMaterialFlag(float ior) noexcept {
    if (ior == 1.5f) return 0.5f;
    return 0.5f + 0.24f * (pbrDielectricF0(ior) - 0.04f);
}

inline float pbrMaterialFlagDielectricF0(float materialFlag) noexcept {
    const float f0 = 0.04f + (materialFlag - 0.5f) / 0.24f;
    return f0 < 0.0f ? 0.0f : (f0 > 1.0f ? 1.0f : f0);
}
