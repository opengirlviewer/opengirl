#version 450

layout(location = 0) in vec4 fragColor;
layout(location = 1) in vec2 fragUV;

layout(location = 0) out vec4 outColor;

layout(set = 0, binding = 0) uniform sampler2D uTexture;

layout(push_constant) uniform PushConstants {
    mat4 mvp;
    uint hasTexture;  // 0 = vertex color only, 1 = sample texture
} pc;

void main() {
    if (pc.hasTexture != 0u) {
        vec4 texColor = texture(uTexture, fragUV);
        outColor = fragColor * texColor;
    } else {
        outColor = fragColor;
    }
}
