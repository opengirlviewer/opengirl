#version 450

// Portal vertex shader — positions disc mesh in world space
// with animated swirl rotation via push constants.

layout(push_constant) uniform PushConstants {
    mat4 model;
    vec4 color;       // rgba (portal tint + alpha)
    vec4 params;      // x=time, y=rotation, z=radius, w=state
} pc;

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
} scene;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec2 inTexCoord;

layout(location = 0) out vec2 fragTexCoord;
layout(location = 1) out float fragAlpha;
layout(location = 2) out float fragTime;

void main() {
    // Scale disc by radius
    vec3 scaled = inPosition * pc.params.z;

    // Apply model transform (positions portal in world)
    vec4 worldPos = pc.model * vec4(scaled, 1.0);

    gl_Position = scene.proj * scene.view * worldPos;

    // Pass UV-scrolling swirl coordinates
    // Rotate UVs by swirl rotation angle
    float rot = pc.params.y;
    vec2 uv = inTexCoord - vec2(0.5);
    float cosR = cos(rot);
    float sinR = sin(rot);
    uv = vec2(uv.x * cosR - uv.y * sinR,
              uv.x * sinR + uv.y * cosR);
    fragTexCoord = uv + vec2(0.5);

    fragAlpha = pc.color.a;
    fragTime = pc.params.x;
}
