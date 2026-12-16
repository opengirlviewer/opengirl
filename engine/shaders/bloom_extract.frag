#version 450

// M9: Bloom bright-pixel extraction.
// Soft-knee threshold: smoothly ramps from 0 at (threshold - knee) to 1 at (threshold + knee).

layout(set = 0, binding = 0) uniform sampler2D hdrScene;

layout(push_constant) uniform PushConstants {
    float threshold;
    float pad0;
    float pad1;
    float pad2;
} pc;

layout(location = 0) in vec2 fragTexCoord;
layout(location = 0) out vec4 outColor;

void main() {
    vec3 color = texture(hdrScene, fragTexCoord).rgb;
    // Use max channel instead of luminance — luminance discriminates heavily
    // against saturated colors (blue neon luminance weight is only 0.072).
    // Max channel treats all hues equally for bloom triggering.
    float brightness = max(color.r, max(color.g, color.b));

    // Soft-knee extraction
    float weight = max(brightness - pc.threshold, 0.0) / (brightness + 0.001);
    outColor = vec4(color * weight, 1.0);
}
