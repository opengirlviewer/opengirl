#pragma once

#include <cmath>

struct PbrGenVec2 {
    float x = 0.0f;
    float y = 0.0f;
};

struct PbrGenVec3 {
    float x = 0.0f;
    float y = 0.0f;
    float z = 0.0f;
};

struct PbrTriangleTangents {
    PbrGenVec3 tangent{};
    PbrGenVec3 bitangent{};
};

struct PbrGeneratedTangent {
    float x = 1.0f;
    float y = 0.0f;
    float z = 0.0f;
    float w = 1.0f;
};

// Exact extraction of mesh_decode.cpp's shipped triangle UV-gradient math.
inline PbrTriangleTangents pbrTriangleTangents(
        const PbrGenVec3& p0, const PbrGenVec3& p1, const PbrGenVec3& p2,
        const PbrGenVec2& uv0, const PbrGenVec2& uv1,
        const PbrGenVec2& uv2) noexcept {
    const float e1x = p1.x - p0.x, e1y = p1.y - p0.y, e1z = p1.z - p0.z;
    const float e2x = p2.x - p0.x, e2y = p2.y - p0.y, e2z = p2.z - p0.z;
    const float du1 = uv1.x - uv0.x, dv1 = uv1.y - uv0.y;
    const float du2 = uv2.x - uv0.x, dv2 = uv2.y - uv0.y;
    const float determinant = du1 * dv2 - du2 * dv1;
    const float reciprocal = std::fabs(determinant) > 1.0e-10f
        ? 1.0f / determinant : 0.0f;
    PbrTriangleTangents result{};
    result.tangent = {
        reciprocal * (dv2 * e1x - dv1 * e2x),
        reciprocal * (dv2 * e1y - dv1 * e2y),
        reciprocal * (dv2 * e1z - dv1 * e2z)};
    result.bitangent = {
        reciprocal * (du1 * e2x - du2 * e1x),
        reciprocal * (du1 * e2y - du2 * e1y),
        reciprocal * (du1 * e2z - du2 * e1z)};
    return result;
}

// Exact extraction of the shipped per-vertex Gram-Schmidt/handedness fold.
inline PbrGeneratedTangent pbrFinalizeGeneratedTangent(
        const PbrGenVec3& normal, const PbrGenVec3& tangentAccum,
        const PbrGenVec3& bitangentAccum) noexcept {
    const float normalDotTangent = normal.x * tangentAccum.x
        + normal.y * tangentAccum.y + normal.z * tangentAccum.z;
    const float ox = tangentAccum.x - normal.x * normalDotTangent;
    const float oy = tangentAccum.y - normal.y * normalDotTangent;
    const float oz = tangentAccum.z - normal.z * normalDotTangent;
    const float orthogonalLength = std::sqrt(ox * ox + oy * oy + oz * oz);
    PbrGeneratedTangent result{};
    if (orthogonalLength > 1.0e-10f) {
        result.x = ox / orthogonalLength;
        result.y = oy / orthogonalLength;
        result.z = oz / orthogonalLength;
    }
    const float cx = normal.y * tangentAccum.z - normal.z * tangentAccum.y;
    const float cy = normal.z * tangentAccum.x - normal.x * tangentAccum.z;
    const float cz = normal.x * tangentAccum.y - normal.y * tangentAccum.x;
    result.w = (cx * bitangentAccum.x + cy * bitangentAccum.y
                + cz * bitangentAccum.z) < 0.0f ? -1.0f : 1.0f;
    return result;
}
