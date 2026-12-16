#version 450

// P-HUD: Simple HUD vertex shader — transform + UV + vertex color passthrough.
// No normal/tangent/bitangent/lightSpacePos — HUD objects are unlit.

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
} scene;

layout(std430, set = 0, binding = 6) readonly buffer TransformBuffer {
    mat4 models[];
} transforms;

layout(location = 0) in vec3 inPosition;
layout(location = 2) in vec2 inTexCoord;
layout(location = 4) in vec4 inColor;

layout(location = 0) out vec2 fragTexCoord;
layout(location = 1) out vec4 fragVertexColor;

void main() {
    mat4 model = transforms.models[gl_InstanceIndex];
    vec4 worldPos = model * vec4(inPosition, 1.0);
    gl_Position = scene.proj * scene.view * worldPos;
    fragTexCoord = inTexCoord;
    fragVertexColor = inColor;
}
