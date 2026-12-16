#version 450

// M9: 9-tap Gaussian blur.
// Push constant direction: (1/width, 0) for horizontal, (0, 1/height) for vertical.

layout(set = 0, binding = 0) uniform sampler2D sourceTexture;

layout(push_constant) uniform PushConstants {
    vec2 direction;  // texel-space blur direction
    float pad0;
    float pad1;
} pc;

layout(location = 0) in vec2 fragTexCoord;
layout(location = 0) out vec4 outColor;

void main() {
    // 9-tap Gaussian weights (sigma ~= 2.7)
    const float weights[5] = float[](0.227027, 0.194946, 0.121621, 0.054054, 0.016216);

    vec3 result = texture(sourceTexture, fragTexCoord).rgb * weights[0];

    for (int i = 1; i < 5; i++) {
        vec2 offset = pc.direction * float(i);
        result += texture(sourceTexture, fragTexCoord + offset).rgb * weights[i];
        result += texture(sourceTexture, fragTexCoord - offset).rgb * weights[i];
    }

    outColor = vec4(result, 1.0);
}
