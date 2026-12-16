#version 450
#extension GL_GOOGLE_include_directive : require

// [SKMERGE-XMAT] variant of skinned_gbuffer.vert: identical skinning path, plus a
// per-draw material-table index read from binding 13 (indexed by gl_InstanceIndex,
// the same channel as jointOffset/transform/uuidHash) and forwarded to the fragment
// stage as a flat varying (location 7). Pairs with gbuffer_xmat_nu.frag /
// gbuffer_xmat_dyn.frag, which read the material record + textures from set 0
// (bindings 14/15) instead of the per-material set 1 — that is what lets
// buildIndirectGroups drop the material term from the group key.

// OPENGIRL_GPU_SKIN_SPLIT: 0 = legacy pre-baked palette (today's path; SPIR-V
// constant-folds the invBind reads away). 1 = restW × invBind multiplied on GPU.
layout(constant_id = 0) const uint USE_SPLIT = 0u;

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
} scene;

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

// v2 Phase 2A.2: per-draw mesh-UUID hash, indexed by gl_InstanceIndex.
layout(std430, set = 0, binding = 9) readonly buffer UuidHashBuffer {
    uint hashes[];
} uuidHashes;

// OPENGIRL_GPU_SKIN_SPLIT: per-mesh invBind palette (binding 10) + per-draw offset
// into it (binding 11). Read only when USE_SPLIT != 0 AND the offset is not the
// 0xFFFFFFFF legacy sentinel.
layout(std430, set = 0, binding = 10) readonly buffer InvBindBuffer {
    mat4 mats[];
} invBind;
layout(std430, set = 0, binding = 11) readonly buffer InvBindOffsetBuffer {
    uint offsets[];
} invBindOffsets;

// [SKMERGE-XMAT] per-draw material-table index (binding 13), same indexing
// convention as jointOffsets/uuidHashes above.
layout(std430, set = 0, binding = 13) readonly buffer MatIndexBuffer {
    uint indices[];
} matIndices;

// VQUANT: the skinned vertex inputs (legacy 84 B record, or the quantised GPU record
// when compiled with -DOPENGIRL_SKIN_VQ) -- see skin_vertex_input.glsl.
#include "skin_vertex_input.glsl"

layout(location = 0) out vec3 fragWorldPos;
layout(location = 1) out vec3 fragNormal;
layout(location = 2) out vec2 fragTexCoord;
layout(location = 3) out vec3 fragTangent;
layout(location = 4) out vec3 fragBitangent;
layout(location = 5) out vec4 fragVertexColor;  // S28
layout(location = 6) flat out uint vsMeshHash;  // v2 Phase 2A.2
layout(location = 7) flat out uint vsMatIdx;    // [SKMERGE-XMAT]

// OPENGIRL_GPU_SKIN_SPLIT: one weighted bone matrix. USE_SPLIT==0 OR the legacy
// sentinel offset ⇒ read the pre-baked jointPalette directly (today's path).
// Otherwise multiply per-avatar restW by per-mesh invBind on the GPU.
#include "skinning.glsl"
#include "skin_combined.glsl"
#include "skin_pos16.glsl"

void main() {
    skinInputDecode();   // VQUANT: no-op for the legacy record
    vec3 position = skinPosition(inPosition);
    // Look up joint offset from SSBO (indexed by transform index)
    uint jointOffset = jointOffsets.offsets[gl_InstanceIndex];
    uint ibOffset = (USE_SPLIT != 0u) ? invBindOffsets.offsets[gl_InstanceIndex] : 0u;

    // P5b: Compute skinning matrix from weighted joint palette
    mat4 skin = BG_COMBINED_MATRIX(jointOffset, ibOffset, inJointIndices, inJointWeights);
    checkCombined(skin, jointOffset, ibOffset, inJointIndices, inJointWeights,
                  position, inNormal, inTangent.xyz);

    vec4 skinnedPos = skin * vec4(position, 1.0);
    mat3 skinRot = mat3(skin);
    vec3 skinnedNormal = normalize(skinRot * inNormal);
    vec3 skinnedTangent = normalize(skinRot * inTangent.xyz);

    // Apply model transform (identity when joint matrices include world transform)
    mat4 model = transforms.models[gl_InstanceIndex];
    vec4 worldPos = model * skinnedPos;
    fragWorldPos = worldPos.xyz;
    gl_Position = scene.proj * scene.view * worldPos;

    mat3 normalMatrix = mat3(model);
    fragNormal = normalize(normalMatrix * skinnedNormal);
    fragTangent = normalize(normalMatrix * skinnedTangent);
    fragBitangent = cross(fragNormal, fragTangent) * inTangent.w;

    fragTexCoord = inTexCoord;
    fragVertexColor = inColor;  // S28: pass through
    vsMeshHash = uuidHashes.hashes[gl_InstanceIndex];  // v2 Phase 2A.2
    vsMatIdx = matIndices.indices[gl_InstanceIndex];   // [SKMERGE-XMAT]
}
