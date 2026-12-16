#version 450
// Pre-filtered specular radiance cube (OpenGirl, written 2026-12-13 from the published math only).
// Sources: B. Karis, "Real Shading in Unreal Engine 4", SIGGRAPH 2013 course notes (split-sum first term:
// radiance convolved with the GGX lobe under the n = v = r assumption, weighted by n.l);
// M. Colbert, J. Krivanek, "GPU-Based Importance Sampling", GPU Gems 3 ch. 20 (2007) (source mip chosen from
// the sample's pdf vs the texel solid angle, so a mip-mapped source is not under-sampled);
// T. Duff et al., "Building an Orthonormal Basis, Revisited", JCGT 6(1) 2017 (tangent frame).
//
// Interface (unchanged): fullscreen pass over one cube face; location 0 in = face texture coordinate in
// [0,1]^2; push block = the face's view-projection (eye at the origin) + roughness of the mip being written;
// set 0 binding 0 = source radiance cube; location 0 out = RGBA16F radiance (a = 1).

layout(push_constant) uniform Params {
    mat4  faceViewProj;
    float roughness;
    float pad0;
    float pad1;
    float pad2;
} u;

layout(set = 0, binding = 0) uniform samplerCube srcCube;

layout(location = 0) in vec2 vUv;
layout(location = 0) out vec4 fragOut;

const float kPi = 3.141592653589793;
const float kTwoPi = 6.283185307179586;
const uint  kDirCount = 1024u;

// World direction through this texel: un-project the face's NDC point on the far plane (eye at origin).
vec3 texelDirection(vec2 uv) {
    vec4 p = inverse(u.faceViewProj) * vec4(uv * 2.0 - 1.0, 1.0, 1.0);
    return normalize(p.xyz / p.w);
}

void tangentFrame(vec3 n, out vec3 t, out vec3 b) {
    float s = n.z >= 0.0 ? 1.0 : -1.0;
    float a = -1.0 / (s + n.z);
    float c = n.x * n.y * a;
    t = vec3(1.0 + s * n.x * n.x * a, s * c, -s * n.x);
    b = vec3(c, s + n.y * n.y * a, -n.y);
}

vec2 lowDiscrepancyPoint(uint i, uint n) {
    float reversed = float(bitfieldReverse(i)) * 2.3283064365386963e-10; // / 2^32
    return vec2(float(i) / float(n), reversed);
}

void main() {
    vec3 n = texelDirection(vUv);

    // Roughness 0 = a perfect mirror: the lobe is a delta along n.
    if (u.roughness <= 0.0) {
        fragOut = vec4(textureLod(srcCube, n, 0.0).rgb, 1.0);
        return;
    }

    float alpha = u.roughness * u.roughness;
    float a2 = alpha * alpha;
    vec3 t, b;
    tangentFrame(n, t, b);

    float srcRes = float(textureSize(srcCube, 0).x);
    float texelSolidAngle = 4.0 * kPi / (6.0 * srcRes * srcRes);

    vec3 sum = vec3(0.0);
    float weight = 0.0;
    for (uint i = 0u; i < kDirCount; ++i) {
        vec2 xi = lowDiscrepancyPoint(i, kDirCount);
        // GGX half vector by inverse CDF, alpha = roughness^2.
        float phi = kTwoPi * xi.x;
        float cosT = sqrt((1.0 - xi.y) / (1.0 + (a2 - 1.0) * xi.y));
        float sinT = sqrt(max(0.0, 1.0 - cosT * cosT));
        vec3 h = normalize(t * (sinT * cos(phi)) + b * (sinT * sin(phi)) + n * cosT);
        // n = v: reflect v about h.
        float nDotH = dot(n, h);
        vec3 l = 2.0 * nDotH * h - n;
        float nDotL = dot(n, l);
        if (nDotL <= 0.0) {
            continue;
        }
        // pdf of l = D(h) (n.h) / (4 v.h) = D / 4 when n = v.
        float d = nDotH * nDotH * (a2 - 1.0) + 1.0;
        float ggxD = a2 / (kPi * d * d);
        float pdf = max(ggxD * 0.25, 1.0e-6);
        float sampleSolidAngle = 1.0 / (float(kDirCount) * pdf);
        float lod = max(0.5 * log2(sampleSolidAngle / texelSolidAngle) + 1.0, 0.0);
        sum += textureLod(srcCube, l, lod).rgb * nDotL;
        weight += nDotL;
    }
    fragOut = vec4(sum / max(weight, 1.0e-6), 1.0);
}
