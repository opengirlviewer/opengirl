#version 450

// ======================================================================
// particle.frag — Particle billboard fragment shader (textured cloud)
//
// Samples the shared cloud sprite (set 2, binding 0) and modulates by the
// per-particle interpolated color. Outputs premultiplied alpha for OVER blend.
// ======================================================================

layout(location = 0) in vec4 fragColor;
layout(location = 1) in vec2 fragUV;
layout(location = 2) in float fragAlpha;
layout(location = 3) flat in uint wireSprite;

layout(set = 2, binding = 0) uniform sampler2D cloudTex;

layout(location = 0) out vec4 outColor;

void main() {
    vec4 tex = texture(cloudTex, fragUV);

    // Soft radial falloff so the billboard quad's alpha is guaranteed to reach zero
    // before the card's edge — otherwise the texture's non-zero edge alpha leaves a
    // faint visible square (the "bounding box" yeuph saw). UV center is 0.5; r2 runs
    // 0 at center -> 1 at the mid-edges -> 2 at the corners.
    vec2 centered = fragUV * 2.0 - 1.0;
    float r2 = dot(centered, centered);
    float edgeFade = 1.0 - smoothstep(0.55, 1.0, r2);   // 1 in the disc, 0 by the edge

    // Combine texture alpha with the per-particle fade alpha + the radial edge fade.
    float alpha = tex.a * fragAlpha * (wireSprite == 1u ? 1.0 : edgeFade);
    if (alpha <= (wireSprite == 1u ? 0.0 : 0.004)) discard;

    vec3 rgb = tex.rgb * fragColor.rgb;

    // Premultiplied output (matches the ONE / ONE_MINUS_SRC_ALPHA blend in 5a).
    outColor = vec4(rgb * alpha, alpha);
}
