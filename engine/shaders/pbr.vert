#version 450

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;    // xyz = direction TO light
    vec4 lightColor;  // rgb = color, a = ambient intensity
    mat4 lightSpaceVP;
} scene;

// P4: Transform SSBO replaces push constants
layout(std430, set = 0, binding = 6) readonly buffer TransformBuffer {
    mat4 models[];
} transforms;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec2 inTexCoord;
layout(location = 3) in vec4 inTangent;
layout(location = 4) in vec4 inColor;  // S28: vertex color (R8G8B8A8_UNORM)

layout(location = 0) out vec3 fragWorldPos;
layout(location = 1) out vec3 fragNormal;
layout(location = 2) out vec2 fragTexCoord;
layout(location = 3) out vec4 fragLightSpacePos;
layout(location = 4) out vec3 fragTangent;
layout(location = 5) out vec3 fragBitangent;
layout(location = 6) out vec4 fragVertexColor;  // S28

void main() {
    mat4 model = transforms.models[gl_InstanceIndex];
    vec4 worldPos = model * vec4(inPosition, 1.0);
    fragWorldPos = worldPos.xyz;
    gl_Position = scene.proj * scene.view * worldPos;

    mat3 linearModel = mat3(model);
    // Normals are covectors; tangent directions still use the model's linear map.
    // A singular transform has no inverse; retain its existing degenerate behavior.
    mat3 normalMatrix = linearModel;
    if (determinant(linearModel) != 0.0)
        normalMatrix = transpose(inverse(linearModel));
    fragNormal = normalize(normalMatrix * inNormal);
    fragTangent = normalize(linearModel * inTangent.xyz);
    fragBitangent = cross(fragNormal, fragTangent) * inTangent.w;

    fragTexCoord = inTexCoord;

    // Project into light space for shadow mapping
    fragLightSpacePos = scene.lightSpaceVP * worldPos;

    fragVertexColor = inColor;  // S28: pass through
}
