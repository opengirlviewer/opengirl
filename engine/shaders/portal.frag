#version 450

// Portal fragment shader — procedural swirl + glow effect
// Creates an animated vortex pattern with rim glow.

layout(location = 0) in vec2 fragTexCoord;
layout(location = 1) in float fragAlpha;
layout(location = 2) in float fragTime;

layout(push_constant) uniform PushConstants {
    mat4 model;
    vec4 color;       // rgba (portal tint + alpha)
    vec4 params;      // x=time, y=rotation, z=radius, w=state
} pc;

layout(location = 0) out vec4 outColor;

// Procedural swirl pattern
float swirlPattern(vec2 uv, float time) {
    vec2 centered = uv - vec2(0.5);
    float dist = length(centered);
    float angle = atan(centered.y, centered.x);

    // Multi-layer swirl
    float swirl1 = sin(angle * 3.0 + time * 2.0 + dist * 8.0) * 0.5 + 0.5;
    float swirl2 = sin(angle * 5.0 - time * 3.0 + dist * 12.0) * 0.5 + 0.5;
    float swirl3 = sin(angle * 2.0 + time * 1.5 - dist * 6.0) * 0.5 + 0.5;

    return mix(swirl1, mix(swirl2, swirl3, 0.5), 0.3);
}

// Rim glow (brighter at edges)
float rimGlow(vec2 uv) {
    float dist = length(uv - vec2(0.5)) * 2.0; // 0 at center, 1 at edge
    float rim = smoothstep(0.6, 1.0, dist);
    float inner = 1.0 - smoothstep(0.0, 0.3, dist);
    return rim * 0.8 + inner * 0.3;
}

void main() {
    vec2 centered = fragTexCoord - vec2(0.5);
    float dist = length(centered) * 2.0; // 0 at center, 1 at edge

    // Discard fragments outside disc radius
    if (dist > 1.0) discard;

    // Swirl pattern
    float swirl = swirlPattern(fragTexCoord, fragTime);

    // Rim glow
    float glow = rimGlow(fragTexCoord);

    // Combine: swirl in center, glow at rim
    float centerFade = smoothstep(0.0, 0.4, dist);
    float edgeFade = 1.0 - smoothstep(0.85, 1.0, dist);

    vec3 swirlColor = pc.color.rgb * swirl * centerFade;
    vec3 glowColor = pc.color.rgb * 1.5 * glow;
    vec3 finalColor = swirlColor + glowColor;

    // Soft edge alpha
    float alpha = edgeFade * fragAlpha;

    // Add energy pulsation
    float pulse = 0.85 + 0.15 * sin(fragTime * 4.0);
    finalColor *= pulse;

    outColor = vec4(finalColor, alpha);
}
