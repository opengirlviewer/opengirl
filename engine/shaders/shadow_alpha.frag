#version 450

// FOLIAGE-ALPHA shadow v2 (2026-07-05): alpha-tested shadow fragment for the
// transparent pool. Samples the material's albedo alpha (with the same set-1
// MaterialUBO layout + baseColor-channel UV transform as forward.frag) and
// discards below the LL-style shadow cutoff, so blended foliage casts
// leaf-shaped shadows instead of none (or full-quad slabs).

// P5a MaterialUBO — must match forward.frag / gbuffer.frag set-1 layout.
layout(set = 1, binding = 0) uniform MaterialUBO {
    vec4 albedoFactor;
    vec4 params;          // x = metallic, y = roughness, z = alphaCutoff, w = alphaMode
    vec4 emissiveFactor;
    vec4 uvXform0;        // baseColor 2x2 matrix: m00,m01,m10,m11
    vec4 uvXform1;
    vec4 uvXform2;
    vec4 uvXform3;
    vec4 uvOffsetX;       // offsetX for each channel [0-3]
    vec4 uvOffsetY;       // offsetY for each channel [0-3]
    vec4 pbrScalars;
    vec4 clearcoatFactors;      // Preserve the shared prefix through byte 191.
    vec4 clearcoatTextureFlags; // w = PBR coverage identity, independent of fullbright
} material;

layout(set = 1, binding = 1) uniform sampler2D albedoMap;

layout(location = 0) in vec2 fragTexCoord;

// transformUV — copied from forward.frag (LL llface xform parity).
vec2 transformUV(vec2 uv, vec4 xform, float offsetX, float offsetY) {
    vec2 d = uv - 0.5;
    vec2 transformed = vec2(dot(xform.xy, d), dot(xform.zw, d));
    return transformed + 0.5 + vec2(offsetX, offsetY);
}

void main() {
    vec2 uv = transformUV(fragTexCoord, material.uvXform0, material.uvOffsetX.x, material.uvOffsetY.x);
    float alpha = material.albedoFactor.a * texture(albedoMap, uv).a;
    // PBR MASK preserves authored surface coverage in the shadow map.
    // Existing BLEND/legacy foliage retains its binary 0.5 shadow policy.
    bool pbrMask = material.clearcoatTextureFlags.w > 0.5
                && material.params.w > 1.5;
    float cutoff = pbrMask ? material.params.z : 0.5;
    if (alpha < cutoff) {
        discard;
    }
    // Depth-only pass: no color output.
}
