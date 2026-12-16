#version 450
#extension GL_GOOGLE_include_directive : require

layout(constant_id = 0) const uint USE_SPLIT = 0u;

// These bindings match the production scene set so the reference path consumes
// the same palette and offset buffers as the legacy skinned vertex shaders.
layout(std430, set = 0, binding = 7) readonly buffer JointBuffer {
    mat4 joints[];
} jointPalette;
layout(std430, set = 0, binding = 8) readonly buffer JointOffsetBuffer {
    uint offsets[];
} jointOffsets;
layout(std430, set = 0, binding = 10) readonly buffer InvBindBuffer {
    mat4 mats[];
} invBind;
layout(std430, set = 0, binding = 11) readonly buffer InvBindOffsetBuffer {
    uint offsets[];
} invBindOffsets;

layout(std430, set = 1, binding = 0) writeonly buffer ReferenceVertexBuffer {
    uint words[];
} referenceVertices;

layout(push_constant) uniform PushConstants {
    uint firstVertex;
    uint dstWordBase;
} pc;

layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec2 inTexCoord;
layout(location = 3) in vec4 inTangent;
layout(location = 4) in vec4 inColor;
layout(location = 5) in uvec4 inJointIndices;
layout(location = 6) in vec4 inJointWeights;

#include "skinning.glsl"

void main() {
    uint jointOffset = jointOffsets.offsets[gl_InstanceIndex];
    uint ibOffset = (USE_SPLIT != 0u) ? invBindOffsets.offsets[gl_InstanceIndex] : 0u;

    vec4 skinnedPosition;
    vec3 skinnedNormal;
    vec3 skinnedTangent;
    skinVertex(
        jointOffset, ibOffset, inJointIndices, inJointWeights,
        inPosition, inNormal, inTangent.xyz,
        skinnedPosition, skinnedNormal, skinnedTangent);

    uint vertex = uint(gl_VertexIndex) - pc.firstVertex;
    uint dst = pc.dstWordBase + vertex * 13u;
    referenceVertices.words[dst + 0u] = floatBitsToUint(skinnedPosition.x);
    referenceVertices.words[dst + 1u] = floatBitsToUint(skinnedPosition.y);
    referenceVertices.words[dst + 2u] = floatBitsToUint(skinnedPosition.z);
    referenceVertices.words[dst + 3u] = floatBitsToUint(skinnedNormal.x);
    referenceVertices.words[dst + 4u] = floatBitsToUint(skinnedNormal.y);
    referenceVertices.words[dst + 5u] = floatBitsToUint(skinnedNormal.z);
    referenceVertices.words[dst + 6u] = floatBitsToUint(inTexCoord.x);
    referenceVertices.words[dst + 7u] = floatBitsToUint(inTexCoord.y);
    referenceVertices.words[dst + 8u] = floatBitsToUint(skinnedTangent.x);
    referenceVertices.words[dst + 9u] = floatBitsToUint(skinnedTangent.y);
    referenceVertices.words[dst + 10u] = floatBitsToUint(skinnedTangent.z);
    referenceVertices.words[dst + 11u] = floatBitsToUint(inTangent.w);
    referenceVertices.words[dst + 12u] = packUnorm4x8(inColor);

    // The oracle pipeline enables rasterizer discard; a defined position keeps
    // the shader valid independently of that pipeline state.
    gl_Position = vec4(0.0, 0.0, 0.0, 1.0);
}
