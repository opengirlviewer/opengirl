#version 450
#extension GL_GOOGLE_include_directive : require

#include "pbr_tangent_frame.glsl"
#include "legacy_specular.glsl"
#include "pbr_emissive.glsl"

// M7c: Forward PBR fragment shader for transparent objects.
// Same lighting as deferred lighting.frag but per-fragment, with alpha output.
// M7e: Added TBN normal mapping.
// P5a: Added UV transforms, ORM occlusion, alpha-mask (cite: INT-MAT-001)

const float PI = 3.14159265359;

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;

    // P7a: EEP Sky parameters (cite: INT-ENV-001)
    vec4 skyParam0, skyParam1, skyParam2, skyParam3;
    vec4 skyParam4, skyParam5, skyParam6, skyParam7, skyParam8;
    vec4 skyParam9;  // cloudDensity, shadowAmbient, customSunReady, customMoonReady

    // P7d: Water parameters (water-arc Phase 1: 5 vec4 layout)
    vec4 waterParam0, waterParam1, waterParam2, waterParam3, waterParam4;
    mat4 cascadeVP[4];
    vec4 frameAtm;   // [ATM-HOIST] rgb = fwdSunTrans, a = fwdDuskAmb (vk_engine.cpp atmHoistFill)
    vec4 shadowAtlasSize;
} scene;

// [ATM-HOIST] mirror of lighting.frag: ON reads the CPU-filled frame-uniform terms
// instead of three atmSunTau calls per blended layer; OFF = OPENGIRL_ATM_HOIST=0.
layout(constant_id = 34) const bool ATM_HOISTED = true;
// [PBR-FACE-SIDE] true in the rigged pipelines (deferred_renderer.cpp). They call counter-clockwise front, as Second Life
// does, so there gl_FrontFacing tells the back of a PBR face; for the rest see pbr_tangent_frame.glsl.
layout(constant_id = 35) const bool RIGGED = false;

layout(set = 0, binding = 1) uniform sampler2D shadowMap;
layout(set = 0, binding = 29) uniform sampler2D farShadowMap;

// M10: IBL textures (Set 0)
layout(set = 0, binding = 2) uniform samplerCube irradianceMap;
layout(set = 0, binding = 3) uniform samplerCube prefilteredMap;
#include "reflection_probe.glsl"
#include "pbr_clearcoat_zero.glsl"
layout(set = 0, binding = 4) uniform sampler2D brdfLUT;
#include "pbr_brdf_sample.glsl"

// P3: Light SSBO (Set 0, Binding 5) — mirror of GPULightData (vk_context.h)
struct GPULightSSBO {
    vec4 positionAndType;   // xyz = pos/dir, w = type (0=dir, 1=point)
    vec4 colorAndIntensity; // rgb = color * intensity, a = intensity
    vec4 params;            // x = radius, y = authored falloff, z = projector ambiance,
                            // w = projector cone edge scale (0 = omni)
    vec4 spot;              // [LLAW] xyz = projector axis, w = cos(FOV/2); read for projectors only
};
// The loop works on this 3-vec4 view; 'spot' is fetched only when params.w > 0.
struct GPULight {
    vec4 positionAndType;
    vec4 colorAndIntensity;
    vec4 params;
};
layout(std430, set = 0, binding = 5) readonly buffer LightBuffer {
    uint lightCount;
    uint _pad0, _pad1, _pad2;   // [LLAW] _pad0 = law (0 legacy, 1 provisional); _pad1/_pad2 reserved
    GPULightSSBO lights[];
} lightBuf;
#include "local_light.glsl"

// P5a: Expanded MaterialUBO with alphaCutoff, alphaMode, UV transforms
layout(set = 1, binding = 0) uniform MaterialUBO {
    vec4 albedoFactor;
    vec4 params;          // x = metallic, y = roughness, z = alphaCutoff, w = alphaMode
    vec4 emissiveFactor;
    vec4 uvXform0;        // baseColor 2x2 matrix: m00,m01,m10,m11
    vec4 uvXform1;        // normal
    vec4 uvXform2;        // metallic-roughness
    vec4 uvXform3;        // emissive
    vec4 uvOffsetX;       // offsetX for each channel [0-3]
    vec4 uvOffsetY;       // offsetY for each channel [0-3]
    vec4 pbrScalars;      // phase-2 layout tail; forward PBR is separately gated
    vec4 clearcoatFactors;
    vec4 clearcoatTextureFlags;
    vec4 clearcoatUvXform0;
    vec4 clearcoatUvXform1;
    vec4 clearcoatUvXform2;
    vec4 clearcoatUvOffsetX;
    vec4 clearcoatUvOffsetY;
    vec4 transmissionFactors;     // x=factor,y=thickness,z=distance(0=infinity),w=IOR
    vec4 attenuationColor;        // rgb=color,a=volume enabled
    vec4 transmissionTextureFlags;// x=transmission tex,y=thickness tex,z=enabled
                                  // w = TAKEN: the legacy face sign s ([LEGACY-FACE-SIGN], NOT transmission;
                                  // resource_manager.cpp packMaterialGpuRecord). Any transmission writer must use another slot.
    vec4 transmissionUvXform;
    vec4 thicknessUvXform;
    vec4 transmissionUvOffsets;   // xy=transmission, zw=thickness
} material;

layout(set = 1, binding = 1) uniform sampler2D albedoMap;
layout(set = 1, binding = 2) uniform sampler2D normalMap;
layout(set = 1, binding = 3) uniform sampler2D metalRoughMap;
layout(set = 1, binding = 4) uniform sampler2D emissiveMap;
layout(set = 1, binding = 5) uniform sampler2D clearcoatMap;
layout(set = 1, binding = 6) uniform sampler2D clearcoatRoughnessMap;
layout(set = 1, binding = 7) uniform sampler2D clearcoatNormalMap;
layout(set = 1, binding = 8) uniform sampler2D transmissionMap;
layout(set = 1, binding = 9) uniform sampler2D thicknessMap;

layout(location = 0) in vec3 fragWorldPos;
layout(location = 1) in vec3 fragNormal;
layout(location = 2) in vec2 fragTexCoord;
layout(location = 3) in vec4 fragLightSpacePos;
layout(location = 4) in vec3 fragTangent;
layout(location = 5) in vec3 fragBitangent;
layout(location = 6) in vec4 fragVertexColor;  // S28: per-vertex color tint

layout(location = 0) out vec4 outColor;

// P5a: Apply UV transform — LL llface xform parity (2026-06-11 45deg fix):
// LL rotates about center THEN scales; xform.z carries RAW teRotation and
// this matrix is the V-flip conjugate of LL's clockwise rotation, so a
// builder's theta renders as theta. Offsets arrive as (+offS, -offT).
vec2 transformUV(vec2 uv, vec4 xform, float offsetX, float offsetY) {
    vec2 d = uv - 0.5;
    vec2 transformed = vec2(dot(xform.xy, d), dot(xform.zw, d));
    return transformed + 0.5 + vec2(offsetX, offsetY);
}

float D_GGX(float NdotH, float roughness) {
    float a  = roughness * roughness;
    float a2 = a * a;
    float d  = NdotH * NdotH * (a2 - 1.0) + 1.0;
    return a2 / (PI * d * d);
}

float G_SchlickGGX(float NdotV, float roughness) {
    float r = roughness + 1.0;
    float k = (r * r) / 8.0;
    return NdotV / (NdotV * (1.0 - k) + k);
}

float G_Smith(float NdotV, float NdotL, float roughness) {
    return G_SchlickGGX(NdotV, roughness) * G_SchlickGGX(NdotL, roughness);
}

vec3 F_Schlick(float cosTheta, vec3 F0) {
    return F0 + (1.0 - F0) * pow(clamp(1.0 - cosTheta, 0.0, 1.0), 5.0);
}

// Compare each real depth texel before bilinear reconstruction. Interpolating
// depth first and comparing once per tap quantized the 25/9-tap kernels into
// visible steps on oblique edges. Reverse-Z: reference < stored means shadow.
float comparisonFirstTap(sampler2D depthMap, vec2 uv, float referenceDepth) {
    ivec2 extent=textureSize(depthMap,0);
    vec2 position=clamp(uv,vec2(0.0),vec2(1.0))*vec2(extent)-vec2(0.5);
    ivec2 base=ivec2(floor(position));
    vec2 phase=fract(position);
    ivec2 limit=extent-ivec2(1);
    float d00=texelFetch(depthMap,clamp(base,ivec2(0),limit),0).r;
    float d10=texelFetch(depthMap,clamp(base+ivec2(1,0),ivec2(0),limit),0).r;
    float d01=texelFetch(depthMap,clamp(base+ivec2(0,1),ivec2(0),limit),0).r;
    float d11=texelFetch(depthMap,clamp(base+ivec2(1,1),ivec2(0),limit),0).r;
    vec4 comparisons=vec4(referenceDepth<d00,referenceDepth<d10,
                          referenceDepth<d01,referenceDepth<d11);
    return mix(mix(comparisons.x,comparisons.y,phase.x),
               mix(comparisons.z,comparisons.w,phase.x),phase.y);
}

float calcNearShadow(vec4 lightSpacePos) {
    vec3 projCoords = lightSpacePos.xyz / lightSpacePos.w;
    vec2 shadowUV = projCoords.xy * 0.5 + 0.5;

    if (shadowUV.x < 0.0 || shadowUV.x > 1.0 ||
        shadowUV.y < 0.0 || shadowUV.y > 1.0 ||
        projCoords.z > 1.0 || projCoords.z < 0.0) {
        return 0.0;
    }

    float currentDepth = projCoords.z;
    float bias = 0.0001;

    float shadow = 0.0;
    vec2 texelSize = 1.0 / textureSize(shadowMap, 0);
    for (int x = -1; x <= 1; x++) {
        for (int y = -1; y <= 1; y++) {
            shadow += comparisonFirstTap(shadowMap, shadowUV + vec2(x, y) * texelSize, currentDepth + bias);
        }
    }
    shadow /= 9.0;

    return shadow;
}

float calcFarShadow(vec4 lightSpacePos) {
    vec3 projCoords = lightSpacePos.xyz / lightSpacePos.w;
    vec2 shadowUV = projCoords.xy * 0.5 + 0.5;

    if (shadowUV.x < 0.0 || shadowUV.x > 1.0 ||
        shadowUV.y < 0.0 || shadowUV.y > 1.0 ||
        projCoords.z > 1.0 || projCoords.z < 0.0) {
        return 0.0;
    }

    float currentDepth = projCoords.z;
    float bias = 0.0001;

    float shadow = 0.0;
    vec2 texelSize = 1.0 / textureSize(farShadowMap, 0);
    for (int x = -1; x <= 1; x++) {
        for (int y = -1; y <= 1; y++) {
            shadow += comparisonFirstTap(farShadowMap, shadowUV + vec2(x, y) * texelSize, currentDepth + bias);
        }
    }
    shadow /= 9.0;

    vec2 edgeDist = min(shadowUV, 1.0 - shadowUV);
    return shadow * smoothstep(0.0,0.08,min(edgeDist.x,edgeDist.y));
}

float calcShadow(vec4 nearPos, vec4 farPos) {
    vec3 n=nearPos.xyz/max(abs(nearPos.w),1e-6);
    float nearEdge=min(1.0-abs(n.x),1.0-abs(n.y))*0.5;
    float nearWeight=(n.z>=0.0 && n.z<=1.0)
                     ? smoothstep(0.04,0.12,nearEdge) : 0.0;
    // Texel-fetch PCF does not need screen derivatives. Outside the blend
    // interval, avoid evaluating the map whose weight is exactly zero.
    if (nearWeight <= 0.0) return calcFarShadow(farPos);
    if (nearWeight >= 1.0) return calcNearShadow(nearPos);
    return mix(calcFarShadow(farPos),calcNearShadow(nearPos),nearWeight);
}

// ══ One-atmosphere scene lighting (fable 2026-07-05; mirror of lighting.frag —
// see there for rationale). Constants/EEP mappings MUST match sky.frag. ══
const float ATM_R_PLANET = 6371.0;
const float ATM_H_R      = 8.0;
const float ATM_H_M      = 1.2;
const float ATM_CAM_ALT  = 0.03;

float atmSlantColumn(float r, float h, float cosChi, float H) {
    float X = r / H;
    float c = sqrt(X * 1.5707963);
    if (cosChi >= 0.0) {
        return H * exp(-h / H) * c / ((c - 1.0) * cosChi + 1.0);
    } else {
        float sinChi = sqrt(max(1.0 - cosChi * cosChi, 0.0));
        float h0 = r * sinChi - ATM_R_PLANET;
        float x0 = (r * sinChi) / H;
        float c0 = sqrt(x0 * 1.5707963);
        float upward = H * exp(-h / H) * c / ((c - 1.0) * (-cosChi) + 1.0);
        return 2.0 * c0 * H * exp(-max(h0, 0.0) / H) - upward;
    }
}

float atmOzoneColAbove(float h) {
    if (h <= 10.0) return 15.0;
    if (h <= 25.0) { float d = h - 10.0; return 15.0 - d * d / 30.0; }
    if (h <= 40.0) { float d = 40.0 - h; return d * d / 30.0; }
    return 0.0;
}

vec3 atmSunTau(float hKm, float cosChi) {
    float r = ATM_R_PLANET + hKm;
    float sinChi2 = max(1.0 - cosChi * cosChi, 0.0);
    if (cosChi < 0.0 && r * r * sinChi2 < ATM_R_PLANET * ATM_R_PLANET)
        return vec3(1e9);
    vec3  rBeta    = vec3(5.802e-3, 13.558e-3, 33.1e-3) * (0.5 + scene.skyParam4.xyz * 2.0);
    float mBetaExt = 21.0e-3 * (0.05 + 0.45 * scene.skyParam4.w) * 1.11;
    float densGain = clamp(scene.skyParam7.w * (1.0 / 0.00018), 0.5, 2.0);
    float airR = atmSlantColumn(r, hKm, cosChi, ATM_H_R) * densGain;
    float airM = atmSlantColumn(r, hKm, cosChi, ATM_H_M) * densGain;
    float airO = atmOzoneColAbove(hKm) * airR / max(ATM_H_R * exp(-hKm / ATM_H_R) * densGain, 1e-6);
    return rBeta * airR + vec3(mBetaExt) * airM + vec3(0.650e-3, 1.881e-3, 0.085e-3) * airO;
}

void main() {
    // [LLAW] diagnostic readback mode (default off): the lighting pass writes the
    // local incident sums; forward layers must not blend over them.
    if (LLAW_DIAG) { discard; }
    // P5a: Per-channel UV transforms
    vec2 uvBase     = transformUV(fragTexCoord, material.uvXform0, material.uvOffsetX.x, material.uvOffsetY.x);
    vec2 uvNormal   = transformUV(fragTexCoord, material.uvXform1, material.uvOffsetX.y, material.uvOffsetY.y);
    vec2 uvMR       = transformUV(fragTexCoord, material.uvXform2, material.uvOffsetX.z, material.uvOffsetY.z);
    vec2 uvEmissive = transformUV(fragTexCoord, material.uvXform3, material.uvOffsetX.w, material.uvOffsetY.w);
    vec2 uvClearcoat = transformUV(fragTexCoord, material.clearcoatUvXform0,
                                    material.clearcoatUvOffsetX.x, material.clearcoatUvOffsetY.x);
    vec2 uvClearcoatRoughness = transformUV(fragTexCoord, material.clearcoatUvXform1,
                                    material.clearcoatUvOffsetX.y, material.clearcoatUvOffsetY.y);
    vec2 uvClearcoatNormal = transformUV(fragTexCoord, material.clearcoatUvXform2,
                                    material.clearcoatUvOffsetX.z, material.clearcoatUvOffsetY.z);
    vec2 uvTransmission = transformUV(fragTexCoord, material.transmissionUvXform,
                                    material.transmissionUvOffsets.x, material.transmissionUvOffsets.y);
    vec2 uvThickness = transformUV(fragTexCoord, material.thicknessUvXform,
                                    material.transmissionUvOffsets.z, material.transmissionUvOffsets.w);

    vec4 albedoSample = texture(albedoMap, uvBase);
    // S54: sRGB→linear decode now handled by hardware (VK_FORMAT_R8G8B8A8_SRGB)
    // S28: vertex color modulates albedo (face color tint from SL viewer)
    vec3 albedo = material.albedoFactor.rgb * albedoSample.rgb * fragVertexColor.rgb;
    float alpha = material.albedoFactor.a * albedoSample.a * fragVertexColor.a;
    float alphaMode = material.params.w;
    float alphaCutoff = material.params.z;
    float fwdMatFlag = material.emissiveFactor.a;
    bool fwdPbrFaceRule = fwdMatFlag > 0.25 && fwdMatFlag < 0.75;
    // Alpha coverage is shared by lit and unlit PBR, independently of lighting.
    bool pbrCoverage = material.clearcoatTextureFlags.w > 0.5;
    // RICH1 authored legacy coverage/normal tags reuse the existing scalar tail.
    bool legacyNormal = material.pbrScalars.z > 1.5;
    bool legacyS1b = legacySpecularMaterial(fwdMatFlag);
    bool legacyCoverage = !pbrCoverage && material.pbrScalars.w > 1.5;
    if (legacyCoverage && (material.pbrScalars.w < 2.5 || material.pbrScalars.w > 4.5))
        alpha = material.albedoFactor.a * fragVertexColor.a;
    float transmissionFactor = fwdPbrFaceRule && material.transmissionTextureFlags.z > 0.5
        ? material.transmissionFactors.x : 0.0;
    if (material.transmissionTextureFlags.x > 0.5)
        transmissionFactor *= texture(transmissionMap, uvTransmission).r;
    transmissionFactor = clamp(transmissionFactor, 0.0, 1.0);
    float materialThickness = material.transmissionFactors.y;
    if (material.transmissionTextureFlags.y > 0.5)
        materialThickness *= texture(thicknessMap, uvThickness).g;
    materialThickness = max(materialThickness, 0.0);
    // Transmission is not alpha. glTF OPAQUE retains full coverage while its
    // separately routed forward shading carries refracted light.
    if (pbrCoverage && alphaMode < 0.5) alpha = 1.0;

    // [LEGACY-FACE-SIGN] (b') NEON back-face fix (lane-MAT 2026-11-06). s = the legacy face sign of a
    // single-sided legacy PRIM face (transmissionTextureFlags.w; the draw builder writes +-1 only for the
    // frozen s-table cells, 0 for every other material, so this block is a no-op for them). The pipeline
    // stays cull NONE because SL winding is not trustworthy (orientation block below). The back side is
    // decided geometrically instead: Ng = the screen-derivative face normal turned toward the camera, and
    // s * N (N = the stored normal, raw, before the view flip below) points OUT of the prim, so
    // s * dot(N, Ng) < 0 = the camera sees the face's back = discard. A degenerate Ng gives 0 = kept.
    // Placed before the first non-uniform discard so dFdx / dFdy run in uniform control flow (s and the
    // face rule are per-draw uniforms).
    // faceNg is also what the PBR face rule below asks (pbrBackSeen), so it is taken for every material.
    float legacyFaceSign = material.transmissionTextureFlags.w;
    vec3 faceNg = cross(dFdx(fragWorldPos), dFdy(fragWorldPos));
    if (!fwdPbrFaceRule && legacyFaceSign != 0.0) {
        vec3 Ng = faceNg;
        if (dot(Ng, scene.cameraPos.xyz - fragWorldPos) < 0.0) Ng = -Ng;
        if (legacyFaceSign * dot(fragNormal, Ng) < 0.0) discard;
    }

    // FOLIAGE-ALPHA: SL LLDrawPoolAlpha MINIMUM_ALPHA — skip fully-transparent texels
    // on legacy content. Core glTF BLEND retains exact over semantics.
    if (!pbrCoverage && alpha < 0.004) {
        discard;
    }

    // P5a: Alpha-mask discard (alphaMode == 2.0 = MASK)
    if (alphaMode > 1.5 && alpha < alphaCutoff) {
        discard;
    }
    // Surviving PBR MASK is opaque even on the alpha-blended forward route.
    if (pbrCoverage && alphaMode > 1.5) alpha = 1.0;

    vec4 mrSample = texture(metalRoughMap, uvMR);
    // S54: MR texture is SRGB but contains linear data — undo hardware decode
    vec3 mrLinear = fwdPbrFaceRule ? mrSample.rgb : pow(mrSample.rgb, vec3(1.0/2.2));
    float metallic  = material.params.x * mrLinear.b;
    float roughness = max(material.params.y * mrLinear.g, 0.04);
    // PBR uses its declared packed-occlusion presence and strength. Legacy
    // retains its historical unconditional MR.R behavior.
    float occlusion = fwdPbrFaceRule
        ? (material.pbrScalars.w > 0.5
            ? mix(1.0, mrLinear.r, material.pbrScalars.y) : 1.0)
        : mrLinear.r;

    // ── TWO-SIDED ORIENTATION WITHOUT TRUSTING WINDING (2026-08-17) ──────────────────
    // This used to read `if (!gl_FrontFacing) N = -N;`, which is only correct when a
    // surface's winding is CONSISTENT. It is not: deferred_renderer.cpp:386 keeps
    // cullMode = VK_CULL_MODE_NONE precisely because "SL content has inconsistent
    // winding — backface culling kills floors/walls". So within ONE prim some triangles
    // are CW and some CCW, gl_FrontFacing disagrees across the surface, and the flip
    // inverted the normal on an arbitrary SUBSET of it. That is the owner's report of
    // 2026-08-17: "normals look inverted on HALF the shade" on the club's stained-glass
    // lamp — a hollow two-sided translucent prim where both surfaces are drawn.
    //
    // Legacy remains oriented against the VIEW VECTOR because SL content winding is
    // not trustworthy. PBR keeps glTF's rule (a rendered back face reverses its shading
    // normal), but asks the face itself, not gl_FrontFacing: pbr_tangent_frame.glsl
    // [PBR-FACE-SIDE]; only rigged things keep gl_FrontFacing. The default-off cull arm
    // still goes by the winding.
    //
    // Costs one dot product. It is NOT the culling change that cost 4.5% GPU.
    vec3 N = normalize(fragNormal);
    vec3 Vw = normalize(scene.cameraPos.xyz - fragWorldPos);
    bool flipFace = !fwdPbrFaceRule ? dot(N, Vw) < 0.0 : RIGGED ? !gl_FrontFacing : pbrBackSeen(N, faceNg, Vw, fragWorldPos);
    if (flipFace) N = -N;

    // Normal mapping via TBN matrix. Flipping N and B together preserves the basis
    // handedness (two sign flips cancel in det(T, -B, -N)), so tangent-space maps stay
    // correct on the flipped side.
    vec3 T = fragTangent;
    vec3 B = fragBitangent;
    if (flipFace) B = -B;
    if ((fwdPbrFaceRule && material.pbrScalars.z > 0.5) || (legacyS1b && material.pbrScalars.z > 2.5)) {
        pbrOrthonormalizeFrame(N, T, B);
    } else {
        T = normalize(T);
        B = normalize(B);
    }
    // [FRAMEFIX] the normal map's own rotation / mirrored repeat (uvXform1) turns its frame with it.
    mat3 TBN = pbrMapTangentFrame(T, B, N, material.uvXform1);

    vec4 normalRGBA = texture(normalMap, uvNormal);
    vec3 normalSample = normalRGBA.rgb;
    // S54: Normal map is SRGB but contains linear data — undo hardware decode
    if (!fwdPbrFaceRule && !legacyNormal) normalSample = pow(normalSample, vec3(1.0/2.2));
    if (fwdPbrFaceRule || legacyNormal) {
        if (legacyNormal ? material.pbrScalars.z > 2.5 : material.pbrScalars.z > 0.5) {
            vec3 tangentNormal = normalSample * 2.0 - 1.0;
            tangentNormal.xy *= material.pbrScalars.x;
            N = normalize(TBN * tangentNormal);
        }
    } else if (normalSample.b >= 0.9) {
        // Preserve the legacy white-default heuristic outside PBR mode.
        vec3 tangentNormal = normalSample * 2.0 - 1.0;
        N = normalize(TBN * tangentNormal);
    }

    LegacySpecular legacySpec = legacySpecularInputs(material.clearcoatFactors,
        material.clearcoatUvOffsetX.x,material.clearcoatTextureFlags.xyz,normalRGBA,mrSample);
    if(legacyS1b) {
        metallic=0.0;roughness=legacySpecularRoughness(legacySpec.gloss);occlusion=1.0;
    }

    vec3 clearcoatN = N;
    float clearcoatFactor = 0.0;
    float clearcoatRoughness = 0.04;
    if (fwdPbrFaceRule && material.clearcoatFactors.w > 0.5) {
        clearcoatFactor = material.clearcoatFactors.x;
        if (material.clearcoatTextureFlags.x > 0.5)
            clearcoatFactor *= texture(clearcoatMap, uvClearcoat).r;
        clearcoatRoughness = material.clearcoatFactors.y;
        if (material.clearcoatTextureFlags.y > 0.5)
            clearcoatRoughness *= texture(clearcoatRoughnessMap, uvClearcoatRoughness).g;
        clearcoatRoughness = max(clearcoatRoughness, 0.04);
        if (material.clearcoatTextureFlags.z > 0.5) {
            vec3 ccTangentNormal = texture(clearcoatNormalMap, uvClearcoatNormal).rgb * 2.0 - 1.0;
            ccTangentNormal.xy *= material.clearcoatFactors.z;
            // [FRAMEFIX] the clearcoat normal map follows its OWN transform (TBN[2] = the geometric N).
            clearcoatN = normalize(pbrMapTangentFrame(T, B, TBN[2], material.clearcoatUvXform2) * ccTangentNormal);
        }
    }

    vec3 V = normalize(scene.cameraPos.xyz - fragWorldPos);
    float NdotV = max(dot(N, V), 0.001);

    float effectiveIor = material.transmissionFactors.w;
    float iorRatio = effectiveIor == 0.0
        ? 1.0 : (effectiveIor - 1.0) / (effectiveIor + 1.0);
    // Legacy C/FFI materials zero-initialize the unused PBR tail. IOR=0 means
    // infinite IOR only for PBR; applying it to foliage makes F0=1 (white specular).
    float dielectricF0 = fwdPbrFaceRule
        ? (effectiveIor == 0.0 ? 1.0 : iorRatio * iorRatio) : 0.04;
    vec3 F0 = mix(vec3(dielectricF0), albedo, metallic);

    // P10E-S17: Legacy vs PBR material branching
    float fwdIsPBR = fwdPbrFaceRule ? 1.0 : 0.0;

    // ── One-atmosphere direct luminary (mirror of lighting.frag; see there —
    // cosChi from light[0] so the MOON gets the same atmosphere at night) ──
    vec3 fwdSunTrans;
    if (ATM_HOISTED) {
        fwdSunTrans = scene.frameAtm.rgb;
    } else {
        float cosChi = (lightBuf.lightCount > 0u && lightBuf.lights[0].positionAndType.w < 0.5)
                     ? normalize(lightBuf.lights[0].positionAndType.xyz).y
                     : normalize(scene.skyParam0.xyz).y;
        vec3 tau     = atmSunTau(ATM_CAM_ALT, cosChi);
        vec3 tauNoon = atmSunTau(ATM_CAM_ALT, 1.0);
        fwdSunTrans = exp(-max(tau - tauNoon, vec3(0.0)));
    }

    // P3: Multi-light loop
    vec3 Lo = vec3(0.0);
    // SHADOW-CONTRAST (2026-07-05): mirror of lighting.frag — sun shadow attenuates ambient.
    float sunShadow = 0.0;
    // [LLAW r3.1 in forward] projector ambiance's diffuse colour is per-pixel, not per-light: hoisted
    // (mirror of lighting.frag r3.1; forward keeps its (1 - transmission) factor, same product order).
    vec3 ambDiffuse = (fwdIsPBR > 0.5 ? (1.0 - metallic) * albedo / PI : albedo) * (1.0 - transmissionFactor);
    for (uint i = 0; i < lightBuf.lightCount; i++) {
        GPULight light = GPULight(lightBuf.lights[i].positionAndType,
                                  lightBuf.lights[i].colorAndIntensity,
                                  lightBuf.lights[i].params);
        vec3 L;
        float attenuation = 1.0;

        if (light.positionAndType.w < 0.5) {
            // Directional light
            L = normalize(light.positionAndType.xyz);
        } else {
            // Point light
            vec3 toLight = light.positionAndType.xyz - fragWorldPos;
            float dist = length(toLight);
            L = toLight / max(dist, 0.001);
            float radius = light.params.x;
            // [LLAW 2026-10-01] local-light law — mirror of lighting.frag
            // (engine/shaders/local_light.glsl; legacy = the 1 m near-field clamp).
            if (lightBuf._pad0 == 0u) {
                attenuation = slLegacyAttenuation(dist, radius);
            } else {
                attenuation = slLawAttenuation(dist, radius);   // [LAW 2026-12-07]
            }
            // Out-of-radius early-out — mirror of lighting.frag (2026-08-01):
            // zero-falloff point light contributes exactly 0 but paid full
            // Cook-Torrance; forward pays it PER OVERDRAW LAYER. Pixel-identical.
            if (attenuation <= 0.0) { continue; }
            // [LLAW r3.1 in forward] the projector cone after the radius early-out (params.w is 0 in
            // legacy): same product, same skip - the shape lighting.frag got in r3.1 (LG 10-06: the r3
            // shape cost forward +0.86 ms p50 at TestVenue 1080p on BoxName).
            if (light.params.w > 0.0) {
                float cone = slProjectorCone(L, lightBuf.lights[i].spot, light.params.w);
                if (cone <= 0.0) { continue; }
                attenuation *= cone;
            }
        }

        vec3 H = normalize(V + L);
        float NdotL = max(dot(N, L), 0.0);
        float NdotH = max(dot(N, H), 0.0);
        float HdotV = max(dot(H, V), 0.0);

        // Cook-Torrance specular BRDF
        float D = D_GGX(NdotH, roughness);
        float G = G_Smith(NdotV, NdotL, roughness);
        vec3  F = F_Schlick(HdotV, F0);

        vec3 specular = (D * G * F) / max(4.0 * NdotV * NdotL, 0.001);
        if(legacyS1b)specular=legacyDirectSpecular(legacySpec,D,G,NdotV,NdotL);
        vec3 kD = (vec3(1.0) - F) * (1.0 - metallic);

        // Shadow: only light[0] if directional (uses fragLightSpacePos from vertex shader)
        float shadow = 0.0;
        if (i == 0 && light.positionAndType.w < 0.5) {
            shadow = calcShadow(fragLightSpacePos, scene.cascadeVP[1] * vec4(fragWorldPos, 1.0));
            sunShadow = shadow;   // SHADOW-CONTRAST: exported for the ambient term
        }

        vec3 radiance = light.colorAndIntensity.rgb * attenuation;
        // One-atmosphere: physical sun transmittance on the directional sun only.
        if (i == 0 && light.positionAndType.w < 0.5) {
            radiance *= fwdSunTrans;
        }

        // P10E-S17: Legacy materials skip /PI (matches stock viewer)
        vec3 diffuse = fwdIsPBR > 0.5 ? (kD * albedo / PI) : albedo;
        // Indirect-lighting P0: wrap diffuse on PRIM lights (mirror of
        // lighting.frag — see rationale there). Spec keeps true N·L.
        // [LAW 2026-12-07] prim lights: S x G(N.L) (local_light.glsl slLawDiffuse); the legacy
        // opt-out keeps the WRAP expression, unchanged.
        const float WRAP = 0.35;
        float NdotLd = (light.positionAndType.w < 0.5)
                     ? NdotL
                     : (lightBuf._pad0 == 0u)
                     ? clamp((dot(N, L) + WRAP) / ((1.0 + WRAP) * (1.0 + WRAP)), 0.0, 1.0)
                     : slLawDiffuse(dot(N, L));
        vec3 baseDirect = diffuse * NdotLd * (1.0 - transmissionFactor)
                        + specular * NdotL;
        vec3 layeredDirect = baseDirect;
        if (pbrEvaluateClearcoat(clearcoatFactor)) {
            vec3 ccH = normalize(V + L);
            float ccNdotV = max(abs(dot(clearcoatN, V)), 0.001);
            float ccNdotL = max(dot(clearcoatN, L), 0.0);
            float ccNdotH = max(dot(clearcoatN, ccH), 0.0);
            vec3 ccF = F_Schlick(abs(dot(clearcoatN, V)), vec3(0.04));
            float ccD = D_GGX(ccNdotH, clearcoatRoughness);
            float ccG = G_Smith(ccNdotV, ccNdotL, clearcoatRoughness);
            vec3 ccSpec = (ccD * ccG * ccF)
                        / max(4.0 * ccNdotV * ccNdotL, 0.001);
            layeredDirect = baseDirect * (vec3(1.0) - ccF * clearcoatFactor)
                               + ccSpec * ccNdotL * clearcoatFactor;
        }
        Lo += layeredDirect * radiance * (1.0 - shadow);
        // [LLAW] projector ambiance — mirror of lighting.frag (r3.1: branch-free, exactly 0 for omni
        // lights and in the legacy law, where params.z is 0).
        Lo += ambDiffuse * radiance * slProjectorAmbiance(light.params.z);
    }

    // M10: IBL ambient lighting (split-sum approximation)
    vec3 kS_ambient = F_Schlick(NdotV, F0);
    vec3 kD_ambient = (vec3(1.0) - kS_ambient) * (1.0 - metallic);

    // Diffuse IBL
    vec3 irradiance = sampledIrradiance(fragWorldPos, N);
    vec3 diffuseIBL = kD_ambient * albedo * irradiance;

    // Specular IBL (split-sum)
    vec3 R = reflect(-V, N);
    const float MAX_REFLECTION_LOD = 4.0;
    vec3 prefilteredColor = sampledPrefiltered(fragWorldPos, R, roughness * MAX_REFLECTION_LOD);
    vec2 brdf = texture(brdfLUT, vec2(NdotV, roughness)).rg;
    vec3 specularIBL = prefilteredColor * (F0 * brdf.x + brdf.y);
    // FOLIAGE-ALPHA arc (2026-07-05): stock-viewer parity — legacy materials get no
    // environment-specular sheen (mirrors lighting.frag; see rationale there).
    specularIBL *= fwdIsPBR;
    if(legacyS1b)specularIBL=legacyEnvironmentSpecular(legacySpec,prefilteredColor,
        diffuseIrradianceAvailable(fragWorldPos));
    vec3 ccFibl = vec3(0.0);
    if (pbrEvaluateClearcoat(clearcoatFactor)) {
        float ccNdotV = max(abs(dot(clearcoatN, V)), 0.001);
        vec2 ccBrdf = pbrClearcoatBrdf(vec2(ccNdotV, clearcoatRoughness));
        vec3 ccR = reflect(-V, clearcoatN);
        vec3 ccPrefiltered = sampledPrefiltered(fragWorldPos, ccR, clearcoatRoughness * MAX_REFLECTION_LOD);
        ccFibl = F_Schlick(ccNdotV, vec3(0.04));
        vec3 clearcoatIBL = ccPrefiltered * (vec3(0.04) * ccBrdf.x + ccBrdf.y)
                          * clearcoatFactor;
        diffuseIBL *= vec3(1.0) - ccFibl * clearcoatFactor;
        specularIBL *= vec3(1.0) - ccFibl * clearcoatFactor;
        specularIBL += clearcoatIBL;
    }

    // KHR_materials_transmission/volume: the forward lane samples the same
    // production environment used for IBL along the refracted direction.
    // Volume applies Beer attenuation using the ratified color/distance form;
    // distance=0 in the UBO denotes the extension's infinite default.
    vec3 transmittedIBL = vec3(0.0);
    if (transmissionFactor > 0.0) {
        // IOR zero is the positive-infinity compatibility value for every feature.
        float eta = effectiveIor == 0.0 ? 0.0 : 1.0 / effectiveIor;
        vec3 refractedDirection = refract(-V, N, eta);
        if (dot(refractedDirection, refractedDirection) < 1e-6)
            refractedDirection = reflect(-V, N);
        vec3 refractedColor = sampledPrefiltered(fragWorldPos, refractedDirection, roughness * MAX_REFLECTION_LOD);
        vec3 volumeAttenuation = vec3(1.0);
        if (material.attenuationColor.a > 0.5
            && material.transmissionFactors.z > 0.0) {
            volumeAttenuation = pow(max(material.attenuationColor.rgb, vec3(1e-6)),
                vec3(materialThickness / material.transmissionFactors.z));
        }
        // Two-sided transmission uses the magnitude of the surface/view cosine.
        vec3 transmissionWeight = (vec3(1.0) - F_Schlick(abs(dot(N, V)), vec3(dielectricF0)))
                                * (1.0 - metallic);
        transmittedIBL = refractedColor * albedo * volumeAttenuation
                       * transmissionFactor * transmissionWeight;
        diffuseIBL *= 1.0 - transmissionFactor;
    }

    // P10E-S13: Sky-direction ambient irradiance (see lighting.frag for full rationale)
    vec3 fwdSunDir = normalize(scene.skyParam0.xyz);
    vec3 fwdSkyAmbient = scene.skyParam3.xyz;
    vec3 fwdSkyZenith  = scene.skyParam4.xyz;
    vec3 fwdSkyHorizon = scene.skyParam5.xyz;
    float fwdNElev = max(N.y, 0.0);
    vec3 fwdSkyIrradiance = mix(fwdSkyHorizon, fwdSkyZenith, sqrt(fwdNElev));
    fwdSkyIrradiance = max(fwdSkyIrradiance, fwdSkyAmbient);
    fwdSkyIrradiance = pow(max(fwdSkyIrradiance, vec3(0.0)), vec3(0.9));
    // UP-hemisphere + moonlit night ambient (mirror of lighting.frag; see there
    // — the old abs(dot(N, lightDir)) axis term was the fake static shadow).
    float fwdHemiMod = mix(0.55, 1.0, clamp(N.y * 0.5 + 0.5, 0.0, 1.0));
    float fwdCosChiAmb = normalize(scene.skyParam0.xyz).y;
    float fwdDuskAmb;
    if (ATM_HOISTED) {
        fwdDuskAmb = scene.frameAtm.a;
    } else {
        vec3 fwdAmbTrans = exp(-atmSunTau(25.0, fwdCosChiAmb));
        fwdDuskAmb = dot(fwdAmbTrans, vec3(0.2126, 0.7152, 0.0722));
    }
    float fwdMoonUpF   = clamp(normalize(scene.skyParam1.xyz).y * 3.0, 0.0, 1.0);
    float fwdNightF    = 1.0 - smoothstep(-0.10, 0.02, fwdCosChiAmb);
    float fwdAmbientScale = 1.5 * mix(0.05 + 0.10 * fwdMoonUpF, 1.0, fwdDuskAmb);
    vec3 fwdTotalIrradiance = fwdSkyIrradiance * fwdHemiMod * fwdAmbientScale;
    fwdTotalIrradiance *= mix(vec3(1.0), vec3(0.62, 0.72, 1.08), fwdNightF);
    // The authored EEP ambient is part of legacy lighting even after a sky
    // capture completes. Only PBR replaces that fallback with captured irradiance.
    vec3 flatAmbient = fwdPbrFaceRule && diffuseIrradianceAvailable(fragWorldPos)
        ? vec3(0.0) : albedo * fwdTotalIrradiance;
    flatAmbient *= 1.0 - transmissionFactor;
    // [INDOOR] GAP row e: inside an authored box probe the sky is mostly roofed off.
    // L0: the legacy hemisphere takes k_hemi (0). L1+S: every sky-cube term (diffuse, base spec,
    // S1b env, clearcoat, refraction) takes k_sky, only where no local probe was picked. Outside every
    // box (n = 0 included) no expression changes: a branch, never a x1.0.
    int indoorBox = indoorBoxIndex(fragWorldPos);
    if (indoorBox >= 0) {
        flatAmbient *= reflectionProbe.indoorK.y;
        // [INDOOR-FILL] F2: the box's one-bounce fill (Viewer/IndoorVolumes.hs), after k_hemi, transmission as above.
        flatAmbient += albedo * reflectionProbe.indoorBoxes[indoorBox].fill.rgb * (1.0 - transmissionFactor);
        if (reflectionProbeIndex(fragWorldPos) < 0) {
            diffuseIBL *= reflectionProbe.indoorK.x;
            specularIBL *= reflectionProbe.indoorK.x;
            transmittedIBL *= reflectionProbe.indoorK.x;
        }
    }

    // P5a: Apply ORM occlusion to ambient/IBL term
    vec3 ambient = (diffuseIBL + specularIBL + flatAmbient + transmittedIBL) * occlusion;
    // FOLIAGE-ALPHA (2026-07-05): mirror the deferred resolve's ambient white-balance
    // + dim (lighting.frag: ambient *= vec3(1.0,0.90,0.90)*0.80, yeuph-tuned 06-21/23)
    // so a face routed from the gbuffer to forward blend keeps the scene's ambient
    // tone instead of rendering ~25% brighter/cooler. Deliberately NO SSAO term here —
    // blended foliage must not be AO-rimmed (that rim is the bug this pass fixes).
    ambient *= vec3(1.0, 0.90, 0.90) * 0.80;
    // SHADOW-CONTRAST (2026-07-05): mirror of lighting.frag (deferred/forward parity).
    float shadowAmb = scene.skyParam9.y > 0.0 ? scene.skyParam9.y : 1.0;
    ambient *= mix(1.0, shadowAmb, sunShadow);

    // P10E-S17: emissiveFactor.a encodes material type:
    // 0.0 = Legacy (no /PI), 0.5 = PBR, 1.0 = fullbright
    float isFullbright = material.emissiveFactor.a > 0.75 ? 1.0 : 0.0;

    // Indirect-lighting arc (2026-07-05): hue-preserving emissive knee —
    // mirror of lighting.frag (see rationale there). Peak channel soft-capped
    // toward 1.35 so glow fixtures keep their COLOR instead of white-blobbing.
    #define EMISSIVE_KNEE(e) { \
        const float ekS = 0.75; const float ekC = 1.35; \
        float ekM = max((e).r, max((e).g, (e).b)); \
        if (ekM > ekS) { \
            float ekD = ekC - ekS; \
            float ekNew = ekS + ekD * (ekM - ekS) / ((ekM - ekS) + ekD); \
            (e) *= ekNew / ekM; \
        } \
    }

    vec3 color;
    // PIN_ENGINE: production transparent fragment node. Legacy TE emission
    // uses scalar glow/fullbright energy over the complete tinted surface;
    // glTF keeps emissiveFactor * emissiveTexture unchanged.
    if (isFullbright > 0.5) {
        // Fullbright: emissiveFactor.rgb has glow boost from shim
        // S48: Removed shader-side neon bloom boost (see gbuffer.frag).
        color = material.emissiveFactor.rgb * albedo;
        EMISSIVE_KNEE(color)
    } else {
        // M7f: Emissive
        vec3 emissiveSample = texture(emissiveMap, uvEmissive).rgb;
        // S54: sRGB→linear decode now handled by hardware (VK_FORMAT_R8G8B8A8_SRGB)
        // M49c: legacy TE emission is scalar energy over the complete tinted
        // surface (factor * albedo); the glTF emissiveFactor * emissiveTexture
        // product is PBR-only. Without this split, legacy glow washes to white.
        vec3 emissive = fwdPbrFaceRule
            ? material.emissiveFactor.rgb * emissiveSample
            : material.emissiveFactor.rgb * albedo;
        if (fwdPbrFaceRule) {
            vec3 coatedEmissive = emissive * (vec3(1.0) - ccFibl * clearcoatFactor);
            color = pbrComposeLitEmission(Lo, ambient, coatedEmissive);
        } else {
            // Preserve the local legacy knee and composition byte-for-byte.
            EMISSIVE_KNEE(emissive)
            color = Lo + ambient + emissive;
            if(legacyCoverage && material.pbrScalars.w > 4.5) {
                float mask=clamp(albedoSample.a,0.0,1.0);
                color=(Lo+ambient)*(1.0-mask)+emissive+albedo*mask;
            }
        }
    }

    // M9: Output raw HDR (tone mapping moved to composite pass)
    outColor = vec4(color, alpha);
}
