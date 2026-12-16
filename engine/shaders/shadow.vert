#version 450

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
} scene;
layout(push_constant) uniform ShadowVP { mat4 vp; } shadowPush;

// P4: Transform SSBO replaces push constants
layout(std430, set = 0, binding = 6) readonly buffer TransformBuffer {
    mat4 models[];
} transforms;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;    // unused, but must match vertex layout
layout(location = 2) in vec2 inTexCoord;  // unused, but must match vertex layout
layout(location = 3) in vec4 inTangent;   // unused, but must match vertex layout
layout(location = 4) in vec4 inColor;     // S28: unused, but must match vertex layout

void main() {
    gl_Position = shadowPush.vp * transforms.models[gl_InstanceIndex] * vec4(inPosition, 1.0);
}
