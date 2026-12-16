#version 450
#extension GL_GOOGLE_include_directive : require

#include "pbr_tangent_frame.glsl"
#include "legacy_specular.glsl"


// [SKMERGE-XMAT] cross-material fragment variant, plain-dynamic-indexing flavor —
// the FLOOR path for devices WITHOUT shaderSampledImageArrayNonUniformIndexing
// (needs only shaderSampledImageArrayDynamicIndexing, Vulkan 1.0 core). The array
// index is a flat varying = per-draw constant; that is dynamically uniform under
// the MDI invocation-group-per-sub-draw reading, but that reading is CONTESTED on
// some implementations (failure mode: silent wrong-texture sampling, not a crash),
// so gbuffer_xmat_nu.frag is PRIMARY wherever the 1.2 feature exists and this
// variant is fallback-only (BoxName merge-bar policy 2026-07-12). Shading math is
// identical to gbuffer.frag; the ONLY change is where material state comes from:
//   set 1 binding 0 MaterialUBO      → set 0 binding 14 material-record TABLE,
//                                      indexed by the per-draw flat varying vsMatIdx
//   set 1 bindings 1-4 sampler2D     → set 0 binding 15 texture-view array,
//                                      indexed by the record's texSlots quad
// Set 1 is never declared, so merged multi-draw groups need no per-material binds.
// Record layout MUST byte-match MaterialTableRec (vk_context.h): MaterialUBOData
// (23 vec4 = 368B) + uvec4 texSlots = 384B, std430.

struct MaterialRec {
    vec4 albedoFactor;    // rgb = base color, a = alpha
    vec4 params;          // x = metallic, y = roughness, z = alphaCutoff, w = alphaMode (0/1/2)
    vec4 emissiveFactor;  // rgb = emissive color, a = material-type flag
    vec4 uvXform0;        // baseColor 2x2 matrix: m00,m01,m10,m11
    vec4 uvXform1;        // normal
    vec4 uvXform2;        // metallic-roughness
    vec4 uvXform3;        // emissive
    vec4 uvOffsetX;       // offsetX for each channel [0-3]
    vec4 uvOffsetY;       // offsetY for each channel [0-3]
    vec4 pbrScalars;      // x=normalScale y=occlusionStrength z=hasNormal w=hasOcclusion
    vec4 clearcoatFactors;
    vec4 clearcoatTextureFlags;
    vec4 clearcoatUvXform0;
    vec4 clearcoatUvXform1;
    vec4 clearcoatUvXform2;
    vec4 clearcoatUvOffsetX;
    vec4 clearcoatUvOffsetY;
    vec4 transmissionFactors;
    vec4 attenuationColor;
    vec4 transmissionTextureFlags;
    vec4 transmissionUvXform;
    vec4 thicknessUvXform;
    vec4 transmissionUvOffsets;
    uvec4 texSlots;       // x=albedo y=normal z=MR w=emissive → texArr slot
};

layout(std430, set = 0, binding = 14) readonly buffer MatTable {
    MaterialRec recs[];
} matTable;

layout(set = 0, binding = 15) uniform sampler2D texArr[4096];

layout(location = 0) in vec3 fragWorldPos;
layout(location = 1) in vec3 fragNormal;
layout(location = 2) in vec2 fragTexCoord;
layout(location = 3) in vec3 fragTangent;
layout(location = 4) in vec3 fragBitangent;
layout(location = 5) in vec4 fragVertexColor;  // S28: per-vertex color tint
layout(location = 6) flat in uint vsMeshHash;  // v2 Phase 2A.2: per-draw UUID hash
layout(location = 7) flat in uint vsMatIdx;    // [SKMERGE-XMAT] material-table index

// MRT outputs
layout(location = 0) out vec4 outAlbedoMetallic;   // RGB=albedo, A=metallic
layout(location = 1) out vec4 outNormalRoughness;   // RGB=world normal, A=roughness
layout(location = 2) out vec4 outPosition;          // RGB=world position, A=occlusion (P5a)
layout(location = 3) out vec4 outEmissive;          // RGB=emissive, A=unused
layout(location = 4) out vec4 outClearcoat;
layout(location = 5) out uint outMeshHash;          // v2 Phase 2A.2: per-pixel UUID hash for hover-pick

// P5a: Apply UV transform — LL llface xform parity (2026-06-11 45deg fix):
// identical to gbuffer.frag.
vec2 transformUV(vec2 uv, vec4 xform, float offsetX, float offsetY) {
    vec2 d = uv - 0.5;
    vec2 transformed = vec2(dot(xform.xy, d), dot(xform.zw, d));
    return transformed + 0.5 + vec2(offsetX, offsetY);
}

void main() {
    // P5a: Per-channel UV transforms
    vec2 uvBase     = transformUV(fragTexCoord, matTable.recs[vsMatIdx].uvXform0, matTable.recs[vsMatIdx].uvOffsetX.x, matTable.recs[vsMatIdx].uvOffsetY.x);
    vec2 uvNormal   = transformUV(fragTexCoord, matTable.recs[vsMatIdx].uvXform1, matTable.recs[vsMatIdx].uvOffsetX.y, matTable.recs[vsMatIdx].uvOffsetY.y);
    vec2 uvMR       = transformUV(fragTexCoord, matTable.recs[vsMatIdx].uvXform2, matTable.recs[vsMatIdx].uvOffsetX.z, matTable.recs[vsMatIdx].uvOffsetY.z);
    vec2 uvEmissive = transformUV(fragTexCoord, matTable.recs[vsMatIdx].uvXform3, matTable.recs[vsMatIdx].uvOffsetX.w, matTable.recs[vsMatIdx].uvOffsetY.w);

    vec4 albedoSample = texture(texArr[matTable.recs[vsMatIdx].texSlots.x], uvBase);
    // S54: sRGB→linear decode handled by hardware; S28: vertex color modulates albedo
    vec3 albedo = matTable.recs[vsMatIdx].albedoFactor.rgb * albedoSample.rgb * fragVertexColor.rgb;
    float alpha = matTable.recs[vsMatIdx].albedoFactor.a * albedoSample.a * fragVertexColor.a;
    float alphaMode = matTable.recs[vsMatIdx].params.w;
    float matFlag = matTable.recs[vsMatIdx].emissiveFactor.a;
    bool pbrMaterial = matFlag > 0.25 && matFlag < 0.75;
    // Coverage includes unlit PBR; the emissive flag also encodes legacy fullbright.
    bool pbrCoverage = matTable.recs[vsMatIdx].clearcoatTextureFlags.w > 0.5;
    // RICH1 authored legacy coverage/normal tags reuse the existing scalar tail.
    bool legacyNormal = matTable.recs[vsMatIdx].pbrScalars.z > 1.5;
    bool legacyS1b = legacySpecularMaterial(matFlag);
    bool legacyCoverage = !pbrCoverage && matTable.recs[vsMatIdx].pbrScalars.w > 1.5;
    if (legacyCoverage && (matTable.recs[vsMatIdx].pbrScalars.w < 2.5 || matTable.recs[vsMatIdx].pbrScalars.w > 4.5))
        alpha = matTable.recs[vsMatIdx].albedoFactor.a * fragVertexColor.a;
    if (pbrCoverage && alphaMode < 0.5) alpha = 1.0;

    // Legacy-only fast reject; PBR MASK owns alpha=0/cutoff=0 equality.
    // [REVIEW-FIX-1 R1-2] Legacy MASK at cutoff 0 keeps it: UNCHANGED FROM MASTER (see gbuffer.frag).
    bool legacyMaskCut0 = legacyCoverage && alphaMode > 1.5 && matTable.recs[vsMatIdx].params.z < 0.001;
    if (!pbrCoverage && (!legacyCoverage || legacyMaskCut0) && alpha < 0.01) {
        discard;
    }

    // P5a: Alpha-mask discard (alphaMode == 2.0 = MASK)
    float alphaCutoff = matTable.recs[vsMatIdx].params.z;
    if (alphaMode > 1.5 && alpha < alphaCutoff) {
        discard;
    }

    vec4 mrSample = texture(texArr[matTable.recs[vsMatIdx].texSlots.z], uvMR);
    // S54: MR texture is SRGB but contains linear data — undo hardware decode
    vec3 mrLinear = pbrMaterial ? mrSample.rgb : pow(mrSample.rgb, vec3(1.0/2.2));
    float metallic  = matTable.recs[vsMatIdx].params.x * mrLinear.b;
    float roughness = max(matTable.recs[vsMatIdx].params.y * mrLinear.g, 0.04);
    float occlusion = pbrMaterial
        ? (matTable.recs[vsMatIdx].pbrScalars.w > 0.5
            ? mix(1.0, mrLinear.r, matTable.recs[vsMatIdx].pbrScalars.y) : 1.0)
        : mrLinear.r;

    // Flip normal for back-facing fragments (supports mixed CW/CCW geometry)
    vec3 N = normalize(fragNormal);
    if (!gl_FrontFacing) N = -N;

    // Normal mapping via TBN matrix
    vec3 T = fragTangent;
    vec3 B = fragBitangent;
    if (!gl_FrontFacing) B = -B;
    if ((pbrMaterial && matTable.recs[vsMatIdx].pbrScalars.z > 0.5) || (legacyS1b && matTable.recs[vsMatIdx].pbrScalars.z > 2.5)) {
        pbrOrthonormalizeFrame(N, T, B);
    } else {
        T = normalize(T);
        B = normalize(B);
    }
    // [FRAMEFIX] the normal map's own rotation / mirrored repeat (uvXform1) turns its frame with it.
    mat3 TBN = pbrMapTangentFrame(T, B, N, matTable.recs[vsMatIdx].uvXform1);

    vec4 normalRGBA = texture(texArr[matTable.recs[vsMatIdx].texSlots.y], uvNormal);
    vec3 normalSample = normalRGBA.rgb;
    // S54: Normal map is SRGB but contains linear data — undo hardware decode
    if (!pbrMaterial && !legacyNormal) normalSample = pow(normalSample, vec3(1.0/2.2));
    if (pbrMaterial || legacyNormal) {
        if (legacyNormal ? matTable.recs[vsMatIdx].pbrScalars.z > 2.5 : matTable.recs[vsMatIdx].pbrScalars.z > 0.5) {
            vec3 tangentNormal = normalSample * 2.0 - 1.0;
            tangentNormal.xy *= matTable.recs[vsMatIdx].pbrScalars.x;
            N = normalize(TBN * tangentNormal);
        }
    } else {
        if (normalSample.b >= 0.9) {
            vec3 tangentNormal = normalSample * 2.0 - 1.0;
            N = normalize(TBN * tangentNormal);
        }
    }

    LegacySpecular legacySpec = legacySpecularInputs(matTable.recs[vsMatIdx].clearcoatFactors,
        matTable.recs[vsMatIdx].clearcoatUvOffsetX.x,matTable.recs[vsMatIdx].clearcoatTextureFlags.xyz,normalRGBA,mrSample);
    if(legacyS1b) {
        metallic=0.0;roughness=max(matTable.recs[vsMatIdx].params.y,0.04);occlusion=1.0;
        // Keep the old generic RT roughness carrier. S1b lighting derives its
        // own footprint from tagged gloss; generic RT has no authored env mask.
    }

    // P10E-S17: emissiveFactor.a encodes material type (0.0 Legacy / 0.5 PBR / 1.0 fullbright)
    // PIN_ENGINE: production cross-material fragment node. Legacy TE glow is
    // scalar energy over the tinted surface; the PBR texture product is intact.
    // (matFlag is hoisted above for the alpha/pbrMaterial gates.)
    if (matFlag > 0.75) {
        vec3 fb = matTable.recs[vsMatIdx].emissiveFactor.rgb * albedo;

        outAlbedoMetallic  = vec4(0.0, 0.0, 0.0, 0.0);
        outNormalRoughness = vec4(N, 1.0);
        outPosition        = vec4(fragWorldPos, 1.0);
        outEmissive        = vec4(fb, 1.0); // alpha=1 signals fullbright
    } else {
        vec3 emissiveSample = texture(texArr[matTable.recs[vsMatIdx].texSlots.w], uvEmissive).rgb;
        vec3 emissive = (matFlag < 0.25)
            ? matTable.recs[vsMatIdx].emissiveFactor.rgb * albedo
            : matTable.recs[vsMatIdx].emissiveFactor.rgb * emissiveSample;

        outAlbedoMetallic  = vec4(albedo, legacyS1b ? legacySpec.gloss:metallic);
        outNormalRoughness = vec4(N, roughness);
        outPosition        = vec4(fragWorldPos, occlusion);
        float legacyTag=legacyCoverage && matTable.recs[vsMatIdx].pbrScalars.w > 4.5
            ? legacyEmissionTag(matFlag,albedoSample.a):matFlag;
        outEmissive        = vec4(emissive, legacyTag); // 0.0=Legacy, 0.5=PBR
    }

    // v2 Phase 2A.2: emit per-draw mesh-UUID hash to MRT slot 4 for hover-pick.
    outClearcoat = vec4(0.0);
    if(legacyS1b)outClearcoat=vec4(legacySpec.color,legacySpec.environment);
    outMeshHash = vsMeshHash;
}
