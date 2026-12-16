#version 450
// Split-sum environment BRDF table (OpenGirl, written 2026-12-13 from the published math only).
// Source: B. Karis, "Real Shading in Unreal Engine 4", SIGGRAPH 2013 course notes (split-sum approximation,
// GGX / Trowbridge-Reitz normal distribution, Schlick-Smith visibility with k = alpha / 2 for image-based
// lighting, Schlick Fresnel). The specular integral over the hemisphere is split into a pre-filtered radiance
// term (prefilter_env.frag) and this 2D table, indexed by (n.v, perceptual roughness), storing the scale and
// bias applied to F0:  integral ~= F0 * table.x + table.y .
// Directions are drawn with a low-discrepancy (radical-inverse base 2) point set mapped through the inverse
// CDF of the GGX half-vector distribution.
//
// Interface (unchanged): fullscreen pass, location 0 in = texture coordinate in [0,1]^2,
// x = n.v, y = roughness; location 0 out = (F0 scale, F0 bias) in an RG16F target.

layout(location = 0) in vec2 vUv;
layout(location = 0) out vec2 tableOut;

const float kTwoPi = 6.283185307179586;
const uint  kDirCount = 1024u;

// i-th point of the 2D low-discrepancy set: (i / n, base-2 radical inverse of i).
vec2 lowDiscrepancyPoint(uint i, uint n) {
    float reversed = float(bitfieldReverse(i)) * 2.3283064365386963e-10; // / 2^32
    return vec2(float(i) / float(n), reversed);
}

// Tangent-space GGX half vector (z = surface normal) for alpha = roughness^2.
// Inverse CDF of D(h) (n.h): cos^2(theta) = (1 - u) / (1 + (alpha^2 - 1) u).
vec3 ggxHalfVectorTangent(vec2 xi, float alpha) {
    float a2 = alpha * alpha;
    float phi = kTwoPi * xi.x;
    float cosT = sqrt((1.0 - xi.y) / (1.0 + (a2 - 1.0) * xi.y));
    float sinT = sqrt(max(0.0, 1.0 - cosT * cosT));
    return vec3(sinT * cos(phi), sinT * sin(phi), cosT);
}

// Schlick approximation of the Smith masking term for one direction, k = alpha / 2 (IBL remap).
float smithSchlickG1(float nDotX, float k) {
    return nDotX / (nDotX * (1.0 - k) + k);
}

void main() {
    float nDotV = max(vUv.x, 1.0e-4);
    float rough = vUv.y;
    float alpha = rough * rough;
    float k = alpha * 0.5;

    // View vector in tangent space with the normal along +z.
    vec3 v = vec3(sqrt(max(0.0, 1.0 - nDotV * nDotV)), 0.0, nDotV);

    float scaleSum = 0.0;
    float biasSum = 0.0;
    for (uint i = 0u; i < kDirCount; ++i) {
        vec3 h = ggxHalfVectorTangent(lowDiscrepancyPoint(i, kDirCount), alpha);
        float vDotH = dot(v, h);
        vec3 l = 2.0 * vDotH * h - v;
        float nDotL = clamp(l.z, 0.0, 1.0);
        if (nDotL <= 0.0) {
            continue;
        }
        float nDotH = clamp(h.z, 0.0, 1.0);
        vDotH = clamp(vDotH, 0.0, 1.0);
        float vis = smithSchlickG1(nDotV, k) * smithSchlickG1(nDotL, k);
        // Estimator weight of one GGX half-vector sample: G * (v.h) / ((n.h) (n.v)).
        float w = vis * vDotH / max(nDotH * nDotV, 1.0e-7);
        float fresnelTail = pow(1.0 - vDotH, 5.0);
        scaleSum += (1.0 - fresnelTail) * w;
        biasSum += fresnelTail * w;
    }
    tableOut = vec2(scaleSum, biasSum) / float(kDirCount);
}
