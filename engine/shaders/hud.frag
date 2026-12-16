#version 450

// P-HUD: Simple HUD fragment shader — fullbright, no lighting, no shadows, no PBR.
// HUD objects are always unlit. This replaces the full PBR forward shader for
// the HUD render pass, cutting recording cost from ~4.4ms to ~1ms (401 draws).

layout(set = 1, binding = 0) uniform MaterialUBO {
    vec4 albedoFactor;
    vec4 params;          // z = alphaCutoff, w = alphaMode
    vec4 emissiveFactor;  // a > 0.75 = fullbright (use emissiveFactor.rgb as tint)
    vec4 uvXform0;        // baseColor 2x2 matrix: m00,m01,m10,m11
    vec4 uvXform1;
    vec4 uvXform2;
    vec4 uvXform3;
    vec4 uvOffsetX;       // offsetX for each channel [0-3]
    vec4 uvOffsetY;       // offsetY for each channel [0-3]
    vec4 pbrScalars;      // phase-2 layout tail (unused by HUD)
} material;

layout(set = 1, binding = 1) uniform sampler2D albedoMap;

layout(location = 0) in vec2 fragTexCoord;
layout(location = 1) in vec4 fragVertexColor;

layout(location = 0) out vec4 outColor;

void main() {
    // UV transform for base color channel — LL parity (2026-06-11 45deg fix):
    // rotate about center THEN scale; xform.z = RAW teRotation (V-flip
    // conjugate matrix), offsets (+offS, -offT). Matches gbuffer/forward.
    vec2 d = fragTexCoord - 0.5;
    vec2 transformed = vec2(dot(material.uvXform0.xy, d),
                            dot(material.uvXform0.zw, d));
    vec2 uv = transformed + 0.5 + vec2(material.uvOffsetX.x, material.uvOffsetY.x);

    // HUD atlas CLAMP (2026-07-11): the content sampler is global REPEAT (world
    // prims need scale>1 tiling), so a HUD atlas UV that leaves [0,1] wraps and
    // tiles the sheet (the VISTA side-menu "tiled 3x/oversized" bug). Firestorm
    // clamps HUD textures to the edge. Clamp here — HUD-pass-scoped, and a no-op
    // for in-range UVs (the main bar's UVs stay in [0,1], unaffected).
    uv = clamp(uv, vec2(0.0), vec2(1.0));

    vec4 texColor = texture(albedoMap, uv);

    // Fullbright uses emissive tint, otherwise albedo factor
    float fb = step(0.75, material.emissiveFactor.a);
    vec3 tint = mix(material.albedoFactor.rgb, material.emissiveFactor.rgb, fb);

    vec3 color = tint * texColor.rgb * fragVertexColor.rgb;
    float alpha = material.albedoFactor.a * texColor.a * fragVertexColor.a;

    // Alpha-mask discard (alphaMode 2.0 = MASK)
    if (material.params.w > 1.5 && alpha < material.params.z) {
        discard;
    }

    outColor = vec4(color, alpha);
}
