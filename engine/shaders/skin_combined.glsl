#ifndef OPENGIRL_SKIN_COMBINED_GLSL
#define OPENGIRL_SKIN_COMBINED_GLSL
layout(constant_id = 1) const uint USE_COMBINED = 1u;
layout(constant_id = 2) const uint COMBINED_ORACLE = 0u;
layout(std430, set=0, binding=16) readonly buffer CombinedBuffer { mat4 mats[]; } combinedSkin;
layout(std430, set=0, binding=17) readonly buffer CombinedOffsets { uint offsets[]; } combinedOffsets;
layout(std430, set=0, binding=18) buffer CombinedStats { uint compares; uint mismatches; uint reserved0; uint reserved1; } combinedStats;

mat4 combinedBoneMat(uint jo, uint ib, uint k) {
    if (USE_COMBINED != 0u) {
        uint co = combinedOffsets.offsets[gl_InstanceIndex];
        if (co != 0xFFFFFFFFu) return combinedSkin.mats[co+k];
    }
    return boneMat(jo, ib, k);
}
#define BG_COMBINED_MATRIX(jo, ib, ji, jw) \
    combinedBoneMat(jo, ib, ji.x) * jw.x \
  + combinedBoneMat(jo, ib, ji.y) * jw.y \
  + combinedBoneMat(jo, ib, ji.z) * jw.z \
  + combinedBoneMat(jo, ib, ji.w) * jw.w

// Same real vertex, same palette/mesh, independent old split expression.
// Sampling bounds atomic overhead while checking all four production pipelines.
void checkCombined(mat4 skin, uint jo, uint ib, uvec4 ji, vec4 jw,
                   vec3 pos, vec3 normal, vec3 tangent) {
    if (USE_COMBINED == 0u || COMBINED_ORACLE == 0u || uint(gl_VertexIndex) % 257u != 0u) return;
    if (combinedOffsets.offsets[gl_InstanceIndex] == 0xFFFFFFFFu) return;
    // Perturb exactly one CONSUMED weighted matrix per frame slot, before
    // the comparator reads it. A fixed palette joint can have zero weight
    // in every sampled vertex, making that earlier negative control vacuous.
    // skin is this function's private copy; the diagnostic does not deform draws.
    if (combinedStats.reserved1 != 0u && atomicCompSwap(combinedStats.reserved0, 0u, 1u) == 0u)
        skin[3][0] += 0.25;
    mat4 refSkin = boneMat(jo, ib, ji.x) * jw.x
                 + boneMat(jo, ib, ji.y) * jw.y
                 + boneMat(jo, ib, ji.z) * jw.z
                 + boneMat(jo, ib, ji.w) * jw.w;
    bool same = all(equal(floatBitsToUint(skin * vec4(pos, 1)), floatBitsToUint(refSkin * vec4(pos, 1))))
             && all(equal(floatBitsToUint(normalize(mat3(skin) * normal)), floatBitsToUint(normalize(mat3(refSkin) * normal))))
             && all(equal(floatBitsToUint(normalize(mat3(skin) * tangent)), floatBitsToUint(normalize(mat3(refSkin) * tangent))));
    atomicAdd(combinedStats.compares, 1u);
    if (!same) atomicAdd(combinedStats.mismatches, 1u);
}
#endif
