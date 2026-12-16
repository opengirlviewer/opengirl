#version 450
#extension GL_GOOGLE_include_directive : require

// OPENGIRL_GPU_SKIN_SPLIT: must match the gbuffer/forward skinned pipelines so the
// shadow silhouette skins identically. 0 = legacy pre-baked; 1 = restW × invBind.
layout(constant_id = 0) const uint USE_SPLIT = 0u;

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
} scene;
layout(push_constant) uniform ShadowVP { mat4 vp; } shadowPush;

// P4: Transform SSBO
layout(std430, set = 0, binding = 6) readonly buffer TransformBuffer {
    mat4 models[];
} transforms;

// P5b: Joint palette SSBO
layout(std430, set = 0, binding = 7) readonly buffer JointBuffer {
    mat4 joints[];
} jointPalette;

// Joint offset SSBO (maps gl_InstanceIndex → joint palette offset)
layout(std430, set = 0, binding = 8) readonly buffer JointOffsetBuffer {
    uint offsets[];
} jointOffsets;

// OPENGIRL_GPU_SKIN_SPLIT: per-mesh invBind palette (binding 10) + per-draw offset
// (binding 11). Read only when USE_SPLIT != 0 AND offset != 0xFFFFFFFF sentinel.
layout(std430, set = 0, binding = 10) readonly buffer InvBindBuffer {
    mat4 mats[];
} invBind;
layout(std430, set = 0, binding = 11) readonly buffer InvBindOffsetBuffer {
    uint offsets[];
} invBindOffsets;

// VQUANT: the skinned vertex inputs (legacy 84 B record, or the quantised GPU record
// when compiled with -DOPENGIRL_SKIN_VQ) -- see skin_vertex_input.glsl.
#include "skin_vertex_input.glsl"

#include "skinning.glsl"
#include "skin_combined.glsl"
#include "skin_pos16.glsl"

void main() {
    skinInputDecode();   // VQUANT: no-op for the legacy record
    vec3 position = skinPosition(inPosition);
    // Look up joint offset from SSBO (indexed by transform index)
    uint jointOffset = jointOffsets.offsets[gl_InstanceIndex];
    uint ibOffset = (USE_SPLIT != 0u) ? invBindOffsets.offsets[gl_InstanceIndex] : 0u;

    // P5b: Compute skinning matrix
    mat4 skin = BG_COMBINED_MATRIX(jointOffset, ibOffset, inJointIndices, inJointWeights);
    checkCombined(skin, jointOffset, ibOffset, inJointIndices, inJointWeights,
                  position, inNormal, inTangent.xyz);

    gl_Position = shadowPush.vp * transforms.models[gl_InstanceIndex] * skin * vec4(position, 1.0);
}
