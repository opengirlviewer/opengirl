#pragma once

#include "math_types.h"
#include <algorithm>
#include <cmath>
#include <cstdint>

// Source candidate for the distance-shadow geometry. This is deliberately separate
// from VulkanEngine until its producer/caster contract is resolved (see RESULT.md).
namespace distance_shadow {
constexpr float kNearHalf = 48.0f;       // shipping near quality: 96 / mapSize
constexpr float kFarHalf = 384.0f;       // far coverage, same map tier
constexpr float kNearGrid = 24.0f;       // shipping near snap
constexpr float kFarGrid = 96.0f;
constexpr float kNearEye = 100.0f;
constexpr float kFarEye = 512.0f;
constexpr float kNearDepth = 250.0f;
constexpr float kFarDepth = 1024.0f;

struct Projection {
    Mat4 vp;
    Vec3 center;
    float halfExtent;
};

inline Projection build(const Vec3& camera, Vec3 lightDir, bool farCascade, uint32_t mapSize, float effectiveReach=128.0f) {
    const float grid = farCascade ? kFarGrid : kNearGrid;
    // Grid displacement and 8% edge fade still leave every valid receiver
    // inside the map when manual/automatic draw range rises toward 512 m.
    const float half = farCascade ? std::max(kFarHalf,48.0f*std::ceil((effectiveReach+84.0f)/0.84f/48.0f)) : kNearHalf;
    const float depth = farCascade ? std::max(kFarDepth,2.6f*half) : kNearDepth;
    const float eyeDistance = farCascade ? depth*0.5f : kNearEye;
    Vec3 center{
        std::round(camera.x / grid) * grid,
        std::round(camera.y / grid) * grid,
        std::round(camera.z / grid) * grid
    };
    lightDir = normalize(lightDir);
    if (length(lightDir) < 0.5f) lightDir = {0.0f, 1.0f, 0.0f};
    const Vec3 forward = -lightDir;
    // mat4LookAt's right vector is cross(forward, up). A polar sun otherwise
    // produces a zero basis and NaN VP.
    const Vec3 up = std::abs(dot(forward, Vec3{0.0f, 1.0f, 0.0f})) > 0.95f
                  ? Vec3{0.0f, 0.0f, 1.0f} : Vec3{0.0f, 1.0f, 0.0f};
    Mat4 vp = mat4Ortho(-half, half, -half, half, 0.1f, depth)
            * mat4LookAt(center + lightDir * eyeDistance, center, up);
    const float halfMap = static_cast<float>(mapSize) * 0.5f;
    if (halfMap > 0.0f) {
        const float tx = vp.m[12] * halfMap, ty = vp.m[13] * halfMap;
        vp.m[12] += (std::round(tx) - tx) / halfMap;
        vp.m[13] += (std::round(ty) - ty) / halfMap;
    }
    return {vp, center, half};
}

struct Clip { float x, y, z; };
inline Clip project(const Projection& p, const Vec3& point) {
    const float* m = p.vp.m;
    return {m[0]*point.x + m[4]*point.y + m[8]*point.z + m[12],
            m[1]*point.x + m[5]*point.y + m[9]*point.z + m[13],
            m[2]*point.x + m[6]*point.y + m[10]*point.z + m[14]};
}
inline float smooth(float a, float b, float x) {
    const float t = std::clamp((x-a)/(b-a), 0.0f, 1.0f);
    return t*t*(3.0f-2.0f*t);
}
inline float coverage(const Clip& c) {
    if (c.z < 0.0f || c.z > 1.0f) return 0.0f;
    const float edge = std::min(1.0f-std::abs(c.x), 1.0f-std::abs(c.y))*0.5f;
    return smooth(0.0f, 0.08f, edge);
}
// Near PCF should own the interior. In the overlap, blend onto a valid far
// sample *before* the near map's 8% edge fade reaches zero.
inline float nearWeight(const Clip& nearClip) {
    if (nearClip.z < 0.0f || nearClip.z > 1.0f) return 0.0f;
    const float edge = std::min(1.0f-std::abs(nearClip.x),
                                1.0f-std::abs(nearClip.y))*0.5f;
    return smooth(0.04f, 0.12f, edge);
}
inline float combine(float nearPCF, float farPCF, const Clip& nearClip,
                     const Clip& farClip) {
    const float f = farPCF * coverage(farClip);
    return f + (nearPCF - f) * nearWeight(nearClip);
}
} // namespace distance_shadow
