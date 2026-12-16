#ifndef OPENGIRL_SKINNING_GLSL
#define OPENGIRL_SKINNING_GLSL

// Consumers declare USE_SPLIT plus jointPalette.joints and invBind.mats before
// including this file. Keep the term and add order stable: the pre-skin oracle
// deliberately compares every output float bit.
mat4 boneMat(uint joOff, uint ibOff, uint k) {
    if (USE_SPLIT != 0u && ibOff != 0xFFFFFFFFu) {
        return jointPalette.joints[joOff + k] * invBind.mats[ibOff + k];
    }
    return jointPalette.joints[joOff + k];
}

#define BG_SKIN_MATRIX(joOff, ibOff, jointIndices, jointWeights) \
    boneMat(joOff, ibOff, jointIndices.x) * jointWeights.x       \
  + boneMat(joOff, ibOff, jointIndices.y) * jointWeights.y       \
  + boneMat(joOff, ibOff, jointIndices.z) * jointWeights.z       \
  + boneMat(joOff, ibOff, jointIndices.w) * jointWeights.w

void skinVertex(
    uint jointOffset,
    uint invBindOffset,
    uvec4 jointIndices,
    vec4 jointWeights,
    vec3 position,
    vec3 normal,
    vec3 tangent,
    out vec4 skinnedPosition,
    out vec3 skinnedNormal,
    out vec3 skinnedTangent) {
    mat4 skin = BG_SKIN_MATRIX(
        jointOffset, invBindOffset, jointIndices, jointWeights);
    skinnedPosition = skin * vec4(position, 1.0);
    mat3 skinRot = mat3(skin);
    skinnedNormal = normalize(skinRot * normal);
    skinnedTangent = normalize(skinRot * tangent);
}

#endif
