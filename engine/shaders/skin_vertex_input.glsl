#ifndef OPENGIRL_SKIN_VERTEX_INPUT_GLSL
#define OPENGIRL_SKIN_VERTEX_INPUT_GLSL
// The skinned vertex inputs, decoded -- ONE definition for the gbuffer, gbuffer_xmat, forward
// and shadow skinned shaders. Mirrors engine/skin_vertex_gpu.h (record) and
// engine/skin_vertex_gpu_input.h (VkFormats). A shader includes this, calls skinInputDecode()
// first thing in main(), and then reads inPosition / inNormal / inTexCoord / inTangent /
// inColor / inJointIndices / inJointWeights exactly as it did from the legacy 84 B record.
//
// Compiled twice: with -DOPENGIRL_SKIN_VQ=<format> (the production *_vq.vert.spv) and without
// (the legacy module: OPENGIRL_SKIN_VQ=0, the position16 opt-in, the VQ probe's reference arm).
#if defined(OPENGIRL_SKIN_VQ) && OPENGIRL_SKIN_VQ >= 2
#if OPENGIRL_SKIN_VQ >= 3
layout(location = 0) in uvec2 inPositionQ;      // R32G32_UINT: 3 x 19-bit signed + 7-bit exponent
#else
layout(location = 0) in vec3 inPositionF;       // R32G32B32_SFLOAT
#endif
layout(location = 1) in vec2 inNormalOct;       // R16G16_SNORM, octahedral
layout(location = 2) in vec2 inTexCoord;        // R32G32_SFLOAT
layout(location = 3) in vec2 inTangentOct;      // R16G16_SNORM, octahedral
layout(location = 4) in vec4 inColor;           // R8G8B8A8_UNORM
layout(location = 5) in uvec4 inJointIndices;   // R8G8B8A8_UINT
layout(location = 6) in uvec4 inWeightsFlags;   // R16G16B16A16_UINT: w0 w1 w2 flags; w3 = 65535 - w0 - w1 - w2

vec3 inPosition;
vec3 inNormal;
vec4 inTangent;
vec4 inJointWeights;

vec3 skinOctDecode(vec2 f) {
    vec3 n = vec3(f.x, f.y, 1.0 - abs(f.x) - abs(f.y));
    float t = max(-n.z, 0.0);
    n.x += n.x >= 0.0 ? -t : t;
    n.y += n.y >= 0.0 ? -t : t;
    return normalize(n);
}

void skinInputDecode() {
#if OPENGIRL_SKIN_VQ >= 3
    int x = bitfieldExtract(int(inPositionQ.x), 0, 19);
    int y = bitfieldExtract(int(bitfieldInsert(inPositionQ.x >> 19u, inPositionQ.y, 13, 6)), 0, 19);
    int z = bitfieldExtract(int(inPositionQ.y), 6, 19);
    int k = int(inPositionQ.y >> 25u) - 64;
    inPosition = ldexp(vec3(float(x), float(y), float(z)), ivec3(k - 18));   // exact (ldexp, not exp2)
#else
    inPosition = inPositionF;
#endif
    uint flags = inWeightsFlags.w;
    inNormal = (flags & 2u) != 0u ? vec3(0.0) : skinOctDecode(inNormalOct);
    inTangent = vec4((flags & 4u) != 0u ? vec3(0.0) : skinOctDecode(inTangentOct),
                     (flags & 1u) != 0u ? -1.0 : 1.0);
    uint w3 = 65535u - inWeightsFlags.x - inWeightsFlags.y - inWeightsFlags.z;
    inJointWeights = vec4(float(inWeightsFlags.x), float(inWeightsFlags.y), float(inWeightsFlags.z), float(w3))
                   * (1.0 / 65535.0);
}
#else
layout(location = 0) in vec3 inPosition;
layout(location = 1) in vec3 inNormal;
layout(location = 2) in vec2 inTexCoord;
layout(location = 3) in vec4 inTangent;
layout(location = 4) in vec4 inColor;
layout(location = 5) in uvec4 inJointIndices;
layout(location = 6) in vec4 inJointWeights;
void skinInputDecode() {}
#endif
#endif
