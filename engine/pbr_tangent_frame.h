#pragma once

#include <cmath>

struct PbrFrameVec3 {
    float x = 0.0f;
    float y = 0.0f;
    float z = 0.0f;
};

struct PbrTangentFrame {
    PbrFrameVec3 normal{};
    PbrFrameVec3 tangent{};
    PbrFrameVec3 bitangent{};
    float handedness = 1.0f;
};

inline float pbrFrameDot(const PbrFrameVec3& a, const PbrFrameVec3& b) noexcept {
    return a.x*b.x + a.y*b.y + a.z*b.z;
}

inline PbrFrameVec3 pbrFrameCross(const PbrFrameVec3& a,
                                  const PbrFrameVec3& b) noexcept {
    return {a.y*b.z - a.z*b.y,
            a.z*b.x - a.x*b.z,
            a.x*b.y - a.y*b.x};
}

inline PbrFrameVec3 pbrFrameNormalize(PbrFrameVec3 v,
                                      PbrFrameVec3 fallback) noexcept {
    const float lengthSquared = pbrFrameDot(v, v);
    if (lengthSquared <= 1.0e-12f) return fallback;
    const float inverseLength = 1.0f / std::sqrt(lengthSquared);
    return {v.x * inverseLength, v.y * inverseLength, v.z * inverseLength};
}

inline PbrTangentFrame pbrBuildTangentFrame(PbrFrameVec3 normal,
                                            PbrFrameVec3 tangent,
                                            PbrFrameVec3 incomingBitangent) noexcept {
    normal = pbrFrameNormalize(normal, {0.0f, 0.0f, 1.0f});
    const float normalProjection = pbrFrameDot(normal, tangent);
    tangent = {tangent.x - normal.x * normalProjection,
               tangent.y - normal.y * normalProjection,
               tangent.z - normal.z * normalProjection};
    if (pbrFrameDot(tangent, tangent) <= 1.0e-12f) {
        const PbrFrameVec3 axis = std::fabs(normal.z) < 0.999f
            ? PbrFrameVec3{0.0f, 0.0f, 1.0f}
            : PbrFrameVec3{0.0f, 1.0f, 0.0f};
        tangent = pbrFrameCross(axis, normal);
    }
    tangent = pbrFrameNormalize(tangent, {1.0f, 0.0f, 0.0f});
    PbrFrameVec3 crossNT = pbrFrameCross(normal, tangent);
    const float handedness = pbrFrameDot(crossNT, incomingBitangent) < 0.0f
        ? -1.0f : 1.0f;
    PbrFrameVec3 bitangent{crossNT.x * handedness,
                           crossNT.y * handedness,
                           crossNT.z * handedness};
    bitangent = pbrFrameNormalize(bitangent, {0.0f, 1.0f, 0.0f});
    return {normal, tangent, bitangent, handedness};
}

/* [FRAMEFIX] Mirror of pbr_tangent_frame.glsl pbrMapTangentFrame: the map's own axes in the (T, B) frame for the
 * shader's 2x2 UV transform xform = (x, y, z, w) (rows (x, y), (z, w)). The map frame is
 * Tm = T*tT + B*tB and Bm = T*bT + B*bB; identity xform -> (1, 0, 0, 1); |det| < 1e-8 -> identity. */
struct PbrMapFrameAxes {
    float tT = 1.0f, tB = 0.0f;   // map +x
    float bT = 0.0f, bB = 1.0f;   // map +y (image up)
};

inline PbrMapFrameAxes pbrMapFrameAxes(float x, float y, float z, float w) noexcept {
    PbrMapFrameAxes a{};
    const float det = x * w - y * z;
    if (std::fabs(det) < 1.0e-8f) return a;
    const float s = det < 0.0f ? -1.0f : 1.0f;
    float axu = w * s, axv = -z * s;
    float avu = -y * s, avv = x * s;
    const float axl = 1.0f / std::sqrt(axu * axu + axv * axv);
    const float avl = 1.0f / std::sqrt(avu * avu + avv * avv);
    axu *= axl; axv *= axl; avu *= avl; avv *= avl;
    a.tT = axu;  a.tB = -axv;
    a.bT = -avu; a.bB = avv;
    return a;
}

inline PbrTangentFrame pbrMapTangentFrame(const PbrTangentFrame& frame, float x, float y, float z,
                                          float w) noexcept {
    const PbrMapFrameAxes a = pbrMapFrameAxes(x, y, z, w);
    PbrTangentFrame out = frame;
    out.tangent = {frame.tangent.x * a.tT + frame.bitangent.x * a.tB,
                   frame.tangent.y * a.tT + frame.bitangent.y * a.tB,
                   frame.tangent.z * a.tT + frame.bitangent.z * a.tB};
    out.bitangent = {frame.tangent.x * a.bT + frame.bitangent.x * a.bB,
                     frame.tangent.y * a.bT + frame.bitangent.y * a.bB,
                     frame.tangent.z * a.bT + frame.bitangent.z * a.bB};
    return out;
}

inline PbrFrameVec3 pbrApplyTangentNormal(const PbrTangentFrame& frame,
                                          const PbrFrameVec3& tangentNormal) noexcept {
    PbrFrameVec3 world{
        frame.tangent.x * tangentNormal.x
            + frame.bitangent.x * tangentNormal.y
            + frame.normal.x * tangentNormal.z,
        frame.tangent.y * tangentNormal.x
            + frame.bitangent.y * tangentNormal.y
            + frame.normal.y * tangentNormal.z,
        frame.tangent.z * tangentNormal.x
            + frame.bitangent.z * tangentNormal.y
            + frame.normal.z * tangentNormal.z};
    return pbrFrameNormalize(world, frame.normal);
}
