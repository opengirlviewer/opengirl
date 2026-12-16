#version 450
#extension GL_GOOGLE_include_directive : require

// volumetric_upsample.frag — VOLUMETRIC LIGHT BEAMS V1: depth-aware 2x upsample of the
// half-res in-scatter (volumetric.frag), ADDITIVELY blended into the HDR target (the
// pipeline blends ONE + ONE and writes RGB only, so the HDR alpha is untouched).
// [VOLUMETRIC V1 2026-10-03, lane L]
//
// 4-tap bilateral: the bilinear weights of the four half-res texels around this
// full-res pixel, each scaled by how closely that texel's march length (its alpha)
// matches this pixel's own camera-to-surface distance, so a beam marched to a far
// wall does not bleed onto a near object's silhouette and vice versa.

#include "volumetric_common.glsl"

layout(set = 1, binding = 0) uniform sampler2D volTex;    // half-res: rgb in-scatter, a = march length (m)
layout(set = 1, binding = 1) uniform sampler2D depthTex;  // full-res depth (reversed-Z)

layout(push_constant) uniform VolumetricUpsamplePC {
    float farM;          // must equal the march's far bound so sky/far pixels match
    float bilateralEps;  // relative length difference that halves a tap's weight vs an exact match
    float _pad0;
    float _pad1;
} pc;

layout(location = 0) in vec2 fragTexCoord;   // unused: fetches are pixel-exact via gl_FragCoord

layout(location = 0) out vec4 outColor;

void main() {
    ivec2 fullSize = textureSize(depthTex, 0);
    ivec2 halfSize = textureSize(volTex, 0);
    ivec2 p = ivec2(gl_FragCoord.xy);
    float depth = texelFetch(depthTex, min(p, fullSize - 1), 0).r;
    float lenHere;
    volCameraRay(p, fullSize, depth, pc.farM, lenHere);

    // Half-res texel j was marched at full-res pixel 2j, so relative to those sample
    // points full-res pixel p sits at half-res coordinate p / 2: base = p >> 1 and the
    // bilinear fraction is 0 (even) or 0.5 (odd) per axis. An even/even pixel takes its
    // own texel exactly.
    ivec2 base = p >> 1;
    vec2  f    = vec2(p & 1) * 0.5;
    const ivec2 offs[4] = ivec2[4](ivec2(0, 0), ivec2(1, 0), ivec2(0, 1), ivec2(1, 1));
    float wBil[4] = float[4]((1.0 - f.x) * (1.0 - f.y), f.x * (1.0 - f.y),
                             (1.0 - f.x) * f.y,         f.x * f.y);

    vec3  sum  = vec3(0.0);
    float wSum = 0.0;
    for (int k = 0; k < 4; k++) {
        if (wBil[k] <= 0.0) { continue; }
        vec4  tap = texelFetch(volTex, min(base + offs[k], halfSize - 1), 0);
        float rel = abs(tap.a - lenHere) / max(lenHere, 0.01);
        float w   = wBil[k] / (pc.bilateralEps + rel);
        sum  += tap.rgb * w;
        wSum += w;
    }
    vec3 scatter = wSum > 0.0 ? sum / wSum : vec3(0.0);
    outColor = vec4(scatter, 0.0);
}
