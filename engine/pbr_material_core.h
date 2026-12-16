#pragma once

#include <cstddef>
#include <cstdint>
#include <cstring>
#include <cmath>

#include "pbr_ior.h"

/* Render-thread table payload after ViewerAsset decode and FFI validation.
 * Texture UUIDs remain semantic and separate even when SL packs occlusion into
 * the MR image; the resolver decides which combinations this rung can bind. */
struct PbrCoreMaterial {
    uint8_t normalTex[16];
    uint8_t metallicRoughnessTex[16];
    uint8_t occlusionTex[16];
    uint8_t emissiveTex[16];
    float baseColorFactor[4];
    float metallicFactor;
    float roughnessFactor;
    float normalScale;
    float occlusionStrength;
    float emissiveFactor[3];
    uint8_t alphaMode;  /* 0=OPAQUE, 1=BLEND, 2=MASK */
    /* Raw glTF order: offsetS, offsetT, rotation, scaleS, scaleT.
     * Slots: base, normal, metallic-roughness, occlusion, emissive. */
    float textureTransforms[5][5];
    uint8_t textureTransformMask;
    /* G2B-A fields are appended so the five transform offsets remain stable. */
    float alphaCutoff;
    uint8_t doubleSided;
    /* Effective glTF sampler codes: base, normal, MR, occlusion, emissive. */
    uint8_t samplerCodes[5];
    uint8_t unlit;  /* KHR_materials_unlit: base color is fullbright output. */
    /* KHR_materials_clearcoat is appended to preserve every accepted core
     * field offset. Texture order: factor(R), roughness(G), normal(RGB). */
    uint8_t clearcoatTex[16];
    uint8_t clearcoatRoughnessTex[16];
    uint8_t clearcoatNormalTex[16];
    float clearcoatFactor;
    float clearcoatRoughnessFactor;
    float clearcoatNormalScale;
    float clearcoatTextureTransforms[3][5];
    uint8_t clearcoatSamplerCodes[3];
    uint8_t clearcoat;
    /* KHR_materials_transmission / volume append. Texture order:
     * transmission(R), thickness(G). Defaults remain factor=0,
     * thickness=0, attenuationDistance=+inf, attenuationColor=white,
     * IOR=1.5. */
    uint8_t transmissionTex[16];
    uint8_t thicknessTex[16];
    float transmissionFactor;
    float thicknessFactor;
    float attenuationDistance;
    float attenuationColor[3];
    float ior = 1.5f;
    float transmissionTextureTransforms[2][5];
    uint8_t transmissionSamplerCodes[2];
    uint8_t transmission;
    uint8_t volume;
    uint8_t transmissionTextureTransformMask;
};

enum PbrCoreTextureSlot : uint8_t {
    PBR_TEX_BASE = 0,
    PBR_TEX_NORMAL = 1,
    PBR_TEX_METALLIC_ROUGHNESS = 2,
    PBR_TEX_OCCLUSION = 3,
    PBR_TEX_EMISSIVE = 4,
    PBR_TEX_CLEARCOAT = 5,
    PBR_TEX_CLEARCOAT_ROUGHNESS = 6,
    PBR_TEX_CLEARCOAT_NORMAL = 7,
    PBR_TEX_TRANSMISSION = 8,
    PBR_TEX_THICKNESS = 9
};

static_assert(sizeof(float) == 4, "PBR feed requires 32-bit IEEE floats");
static_assert(offsetof(PbrCoreMaterial, metallicRoughnessTex) == 16,
              "PBR normal/MR UUID layout drift");
static_assert(offsetof(PbrCoreMaterial, baseColorFactor) == 64,
              "PBR UUID/factor layout drift");
static_assert(offsetof(PbrCoreMaterial, metallicFactor) == 80,
              "PBR metallic factor layout drift");
static_assert(offsetof(PbrCoreMaterial, roughnessFactor) == 84,
              "PBR roughness factor layout drift");
static_assert(offsetof(PbrCoreMaterial, normalScale) == 88,
              "PBR normal scale layout drift");
static_assert(offsetof(PbrCoreMaterial, emissiveFactor) == 96,
              "PBR emissive factor layout drift");
static_assert(offsetof(PbrCoreMaterial, textureTransforms) == 112,
              "PBR transform layout drift");
static_assert(offsetof(PbrCoreMaterial, textureTransformMask) == 212,
              "PBR transform-mask layout drift");
static_assert(offsetof(PbrCoreMaterial, alphaCutoff) == 216,
              "PBR alpha-cutoff layout drift");
static_assert(offsetof(PbrCoreMaterial, doubleSided) == 220,
              "PBR double-sided layout drift");
static_assert(offsetof(PbrCoreMaterial, samplerCodes) == 221,
              "PBR sampler-code layout drift");
static_assert(offsetof(PbrCoreMaterial, unlit) == 226,
              "PBR unlit layout drift");
static_assert(offsetof(PbrCoreMaterial, clearcoatTex) == 227,
              "PBR clearcoat append offset drift");

inline bool pbrCoreAlphaRecordValid(const PbrCoreMaterial& material) {
    return material.alphaMode <= 2
        && std::isfinite(material.alphaCutoff)
        && material.alphaCutoff >= 0.0f
        && material.doubleSided <= 1
        && material.unlit <= 1
        && material.clearcoat <= 1
        && std::isfinite(material.clearcoatFactor)
        && material.clearcoatFactor >= 0.0f && material.clearcoatFactor <= 1.0f
        && std::isfinite(material.clearcoatRoughnessFactor)
        && material.clearcoatRoughnessFactor >= 0.0f
        && material.clearcoatRoughnessFactor <= 1.0f
        && std::isfinite(material.clearcoatNormalScale)
        && !(material.unlit && material.clearcoat)
        && material.transmission <= 1
        && material.volume <= 1
        && (!material.volume || material.transmission)
        && (!material.unlit || !material.transmission)
        && pbrIorValid(material.ior)
        && (!material.transmission
            || (std::isfinite(material.transmissionFactor)
                && material.transmissionFactor >= 0.0f
                && material.transmissionFactor <= 1.0f))
        && (!material.volume
            || (std::isfinite(material.thicknessFactor)
                && material.thicknessFactor >= 0.0f
                && (std::isinf(material.attenuationDistance)
                    || (std::isfinite(material.attenuationDistance)
                        && material.attenuationDistance > 0.0f))
                && std::isfinite(material.attenuationColor[0])
                && std::isfinite(material.attenuationColor[1])
                && std::isfinite(material.attenuationColor[2])
                && material.attenuationColor[0] >= 0.0f && material.attenuationColor[0] <= 1.0f
                && material.attenuationColor[1] >= 0.0f && material.attenuationColor[1] <= 1.0f
                && material.attenuationColor[2] >= 0.0f && material.attenuationColor[2] <= 1.0f));
}

/* RenderLayer_C values: opaque=0, transparent=1. MASK stays in the deferred
 * lane and discards in the fragment shader; only BLEND enters forward alpha. */
inline uint8_t pbrCoreRenderLayer(const PbrCoreMaterial& material) {
    return material.alphaMode == 1
        || (material.transmission && material.transmissionFactor > 0.0f)
        ? 1 : 0;
}

inline bool pbrCoreAlphaSurvives(const PbrCoreMaterial& material,
                                 float sampledAlpha) {
    return material.alphaMode != 2 || sampledAlpha >= material.alphaCutoff;
}

inline bool pbrCoreUuidIsNull(const uint8_t uuid[16]) {
    for (int i = 0; i < 16; ++i) if (uuid[i] != 0) return false;
    return true;
}

inline bool pbrCoreUuidEqual(const uint8_t a[16], const uint8_t b[16]) {
    return std::memcmp(a, b, 16) == 0;
}

inline bool pbrCoreHasTextureTransform(const PbrCoreMaterial& material,
                                       PbrCoreTextureSlot slot) {
    const uint8_t i = static_cast<uint8_t>(slot);
    return i < 8
        ? (material.textureTransformMask & (1u << i)) != 0
        : (material.transmissionTextureTransformMask & (1u << (i - 8))) != 0;
}

inline const float* pbrCoreTextureTransform(const PbrCoreMaterial& material,
                                            PbrCoreTextureSlot slot) {
    const uint8_t i = static_cast<uint8_t>(slot);
    return i < 5 ? material.textureTransforms[i]
         : i < 8 ? material.clearcoatTextureTransforms[i - 5]
                 : material.transmissionTextureTransforms[i - 8];
}

inline bool pbrCoreTextureTransformsEqual(const PbrCoreMaterial& material,
                                          PbrCoreTextureSlot a,
                                          PbrCoreTextureSlot b) {
    const bool hasA = pbrCoreHasTextureTransform(material, a);
    const bool hasB = pbrCoreHasTextureTransform(material, b);
    if (hasA != hasB) return false;
    return !hasA || std::memcmp(pbrCoreTextureTransform(material, a),
                                pbrCoreTextureTransform(material, b),
                                5 * sizeof(float)) == 0;
}

inline bool pbrCoreSamplerCodesEqual(const PbrCoreMaterial& material,
                                     PbrCoreTextureSlot a,
                                     PbrCoreTextureSlot b) {
    auto code = [&](PbrCoreTextureSlot slot) {
        const uint8_t i = static_cast<uint8_t>(slot);
        return i < 5 ? material.samplerCodes[i]
             : i < 8 ? material.clearcoatSamplerCodes[i - 5]
                     : material.transmissionSamplerCodes[i - 8];
    };
    return code(a) == code(b);
}

inline PbrCoreTextureSlot pbrCoreShaderTransformSource(uint8_t shaderSlot) {
    static constexpr PbrCoreTextureSlot kSources[4] = {
        PBR_TEX_BASE, PBR_TEX_NORMAL,
        PBR_TEX_METALLIC_ROUGHNESS, PBR_TEX_EMISSIVE
    };
    return kSources[shaderSlot < 4 ? shaderSlot : 0];
}

inline uint8_t pbrCoreShaderSamplerCode(const PbrCoreMaterial& material,
                                        uint8_t shaderSlot) {
    return material.samplerCodes[static_cast<uint8_t>(
        pbrCoreShaderTransformSource(shaderSlot))];
}

inline uint8_t pbrCoreClearcoatSamplerCode(const PbrCoreMaterial& material,
                                           uint8_t clearcoatSlot) {
    return material.clearcoatSamplerCodes[clearcoatSlot < 3 ? clearcoatSlot : 0];
}

inline uint8_t pbrCoreTransmissionSamplerCode(const PbrCoreMaterial& material,
                                              uint8_t slot) {
    return material.transmissionSamplerCodes[slot < 2 ? slot : 0];
}

/* This rung has one packed MR/occlusion sampler. Preserve distinct UUIDs in
 * storage, but never silently alias a distinct occlusion reference. */
inline bool pbrCoreReferencesCoherent(const PbrCoreMaterial& material) {
    if (pbrCoreUuidIsNull(material.occlusionTex)) return true;
    return !pbrCoreUuidIsNull(material.metallicRoughnessTex)
        && pbrCoreUuidEqual(material.occlusionTex,
                            material.metallicRoughnessTex)
        && pbrCoreTextureTransformsEqual(material,
                PBR_TEX_METALLIC_ROUGHNESS, PBR_TEX_OCCLUSION)
        && pbrCoreSamplerCodesEqual(material,
                PBR_TEX_METALLIC_ROUGHNESS, PBR_TEX_OCCLUSION);
}

/* Pure descriptor-to-shader-input binding shared by production resolution and
 * the engine-local numerical replay. Handles are already residency-validated;
 * semantic-presence flags still come from the retained UUID record. */
struct PbrCoreResolvedChannels {
    uint64_t normalHandle;
    uint64_t metallicRoughnessHandle;
    uint64_t emissiveHandle;
    uint64_t clearcoatHandle;
    uint64_t clearcoatRoughnessHandle;
    uint64_t clearcoatNormalHandle;
    uint64_t transmissionHandle;
    uint64_t thicknessHandle;
    float normalScale;
    float occlusionStrength;
    float emissiveFactor[3];
    bool hasNormalTexture;
    bool hasMetallicRoughnessTexture;
    bool hasOcclusionTexture;
    bool hasEmissiveTexture;
    bool hasClearcoatTexture;
    bool hasClearcoatRoughnessTexture;
    bool hasClearcoatNormalTexture;
    bool clearcoat;
    float clearcoatFactor;
    float clearcoatRoughnessFactor;
    float clearcoatNormalScale;
    bool transmission;
    bool volume;
    bool hasTransmissionTexture;
    bool hasThicknessTexture;
    float transmissionFactor;
    float thicknessFactor;
    float attenuationDistance;
    float attenuationColor[3];
    float ior;
};

inline PbrCoreResolvedChannels pbrCoreResolveChannels(
        const PbrCoreMaterial& material,
        uint64_t normalHandle,
        uint64_t metallicRoughnessHandle,
        uint64_t emissiveHandle,
        uint64_t clearcoatHandle = 0,
        uint64_t clearcoatRoughnessHandle = 0,
        uint64_t clearcoatNormalHandle = 0,
        uint64_t transmissionHandle = 0,
        uint64_t thicknessHandle = 0) {
    PbrCoreResolvedChannels out{};
    if (material.unlit) {
        out.normalScale = 1.0f;
        out.occlusionStrength = 1.0f;
        out.emissiveFactor[0] = 1.0f;
        out.emissiveFactor[1] = 1.0f;
        out.emissiveFactor[2] = 1.0f;
        return out;
    }
    out.normalHandle = normalHandle;
    out.metallicRoughnessHandle = metallicRoughnessHandle;
    out.emissiveHandle = emissiveHandle;
    out.clearcoatHandle = clearcoatHandle;
    out.clearcoatRoughnessHandle = clearcoatRoughnessHandle;
    out.clearcoatNormalHandle = clearcoatNormalHandle;
    out.transmissionHandle = transmissionHandle;
    out.thicknessHandle = thicknessHandle;
    out.normalScale = material.normalScale;
    out.occlusionStrength = material.occlusionStrength;
    std::memcpy(out.emissiveFactor, material.emissiveFactor,
                sizeof(out.emissiveFactor));
    out.hasNormalTexture = !pbrCoreUuidIsNull(material.normalTex);
    out.hasMetallicRoughnessTexture =
        !pbrCoreUuidIsNull(material.metallicRoughnessTex);
    out.hasOcclusionTexture = !pbrCoreUuidIsNull(material.occlusionTex);
    out.hasEmissiveTexture = !pbrCoreUuidIsNull(material.emissiveTex);
    out.clearcoat = material.clearcoat != 0;
    out.clearcoatFactor = material.clearcoatFactor;
    out.clearcoatRoughnessFactor = material.clearcoatRoughnessFactor;
    out.clearcoatNormalScale = material.clearcoatNormalScale;
    out.hasClearcoatTexture = !pbrCoreUuidIsNull(material.clearcoatTex);
    out.hasClearcoatRoughnessTexture =
        !pbrCoreUuidIsNull(material.clearcoatRoughnessTex);
    out.hasClearcoatNormalTexture =
        !pbrCoreUuidIsNull(material.clearcoatNormalTex);
    out.transmission = material.transmission != 0;
    out.volume = material.volume != 0;
    out.hasTransmissionTexture = !pbrCoreUuidIsNull(material.transmissionTex);
    out.hasThicknessTexture = !pbrCoreUuidIsNull(material.thicknessTex);
    out.transmissionFactor = material.transmissionFactor;
    out.thicknessFactor = material.thicknessFactor;
    out.attenuationDistance = material.attenuationDistance;
    std::memcpy(out.attenuationColor, material.attenuationColor,
                sizeof(out.attenuationColor));
    out.ior = material.ior;
    return out;
}

/* The descriptor is deliberately fail-closed. A referenced channel must be
 * resident before any OPAQUE/MASK/BLEND PBR descriptor is selected; an absent
 * texture is valid and uses the renderer's neutral binding. */
inline bool pbrCoreEligible(const PbrCoreMaterial* material,
                            bool renderMaterialSource,
                            bool softAlpha,
                            bool baseResident,
                            bool normalResident,
                            bool mrResident,
                            bool emissiveResident,
                            bool clearcoatResident = true,
                            bool clearcoatRoughnessResident = true,
                            bool clearcoatNormalResident = true,
                            bool transmissionResident = true,
                            bool thicknessResident = true) {
    if (!material || !renderMaterialSource || softAlpha || !baseResident) return false;
    if (!pbrCoreAlphaRecordValid(*material)) return false;
    if (material->unlit) return true;
    if (!pbrCoreReferencesCoherent(*material)) return false;
    if (!pbrCoreUuidIsNull(material->normalTex) && !normalResident) return false;
    if (!pbrCoreUuidIsNull(material->metallicRoughnessTex) && !mrResident) return false;
    if (!pbrCoreUuidIsNull(material->emissiveTex) && !emissiveResident) return false;
    if (material->clearcoat) {
        if (!pbrCoreUuidIsNull(material->clearcoatTex) && !clearcoatResident) return false;
        if (!pbrCoreUuidIsNull(material->clearcoatRoughnessTex)
            && !clearcoatRoughnessResident) return false;
        if (!pbrCoreUuidIsNull(material->clearcoatNormalTex)
            && !clearcoatNormalResident) return false;
    }
    if (material->transmission) {
        if (!pbrCoreUuidIsNull(material->transmissionTex)
            && !transmissionResident) return false;
        if (material->volume && !pbrCoreUuidIsNull(material->thicknessTex)
            && !thicknessResident) return false;
    }
    return true;
}

inline uint64_t pbrCoreHashBytes(uint64_t h, const void* bytes, size_t count) {
    const uint8_t* p = static_cast<const uint8_t*>(bytes);
    for (size_t i = 0; i < count; ++i) {
        h ^= p[i];
        h *= 1099511628211ULL;
    }
    return h;
}

/* Cache identity for the PBR portion only. mrHandle participates so a texture
 * replacement cannot hit a descriptor that still names the retired handle. */
inline uint64_t pbrCoreMaterialKey(uint64_t h, const PbrCoreMaterial& material,
                                   uint64_t normalHandle,
                                   uint64_t mrHandle,
                                   uint64_t emissiveHandle,
                                   uint64_t clearcoatHandle = 0,
                                   uint64_t clearcoatRoughnessHandle = 0,
                                   uint64_t clearcoatNormalHandle = 0,
                                   uint64_t transmissionHandle = 0,
                                   uint64_t thicknessHandle = 0) {
    static constexpr uint64_t kPbrDomain = 0x50324348414e4e4cULL; /* P2CHANNL */
    h = pbrCoreHashBytes(h, &kPbrDomain, sizeof(kPbrDomain));
    h = pbrCoreHashBytes(h, material.normalTex,
                         sizeof(material.normalTex));
    h = pbrCoreHashBytes(h, material.metallicRoughnessTex,
                         sizeof(material.metallicRoughnessTex));
    h = pbrCoreHashBytes(h, material.occlusionTex,
                         sizeof(material.occlusionTex));
    h = pbrCoreHashBytes(h, material.emissiveTex,
                         sizeof(material.emissiveTex));
    h = pbrCoreHashBytes(h, material.baseColorFactor,
                         sizeof(material.baseColorFactor));
    h = pbrCoreHashBytes(h, &material.metallicFactor,
                         sizeof(material.metallicFactor));
    h = pbrCoreHashBytes(h, &material.roughnessFactor,
                         sizeof(material.roughnessFactor));
    h = pbrCoreHashBytes(h, &material.normalScale,
                         sizeof(material.normalScale));
    h = pbrCoreHashBytes(h, &material.occlusionStrength,
                         sizeof(material.occlusionStrength));
    h = pbrCoreHashBytes(h, material.emissiveFactor,
                         sizeof(material.emissiveFactor));
    h = pbrCoreHashBytes(h, &material.alphaMode, sizeof(material.alphaMode));
    h = pbrCoreHashBytes(h, material.textureTransforms,
                         sizeof(material.textureTransforms));
    h = pbrCoreHashBytes(h, &material.textureTransformMask,
                         sizeof(material.textureTransformMask));
    h = pbrCoreHashBytes(h, &material.alphaCutoff,
                         sizeof(material.alphaCutoff));
    h = pbrCoreHashBytes(h, &material.doubleSided,
                         sizeof(material.doubleSided));
    h = pbrCoreHashBytes(h, material.samplerCodes,
                         sizeof(material.samplerCodes));
    h = pbrCoreHashBytes(h, &material.unlit, sizeof(material.unlit));
    h = pbrCoreHashBytes(h, material.clearcoatTex, sizeof(material.clearcoatTex));
    h = pbrCoreHashBytes(h, material.clearcoatRoughnessTex,
                         sizeof(material.clearcoatRoughnessTex));
    h = pbrCoreHashBytes(h, material.clearcoatNormalTex,
                         sizeof(material.clearcoatNormalTex));
    h = pbrCoreHashBytes(h, &material.clearcoatFactor,
                         sizeof(material.clearcoatFactor));
    h = pbrCoreHashBytes(h, &material.clearcoatRoughnessFactor,
                         sizeof(material.clearcoatRoughnessFactor));
    h = pbrCoreHashBytes(h, &material.clearcoatNormalScale,
                         sizeof(material.clearcoatNormalScale));
    h = pbrCoreHashBytes(h, material.clearcoatTextureTransforms,
                         sizeof(material.clearcoatTextureTransforms));
    h = pbrCoreHashBytes(h, material.clearcoatSamplerCodes,
                         sizeof(material.clearcoatSamplerCodes));
    h = pbrCoreHashBytes(h, &material.clearcoat, sizeof(material.clearcoat));
    h = pbrCoreHashBytes(h, material.transmissionTex, sizeof(material.transmissionTex));
    h = pbrCoreHashBytes(h, material.thicknessTex, sizeof(material.thicknessTex));
    h = pbrCoreHashBytes(h, &material.transmissionFactor, sizeof(material.transmissionFactor));
    h = pbrCoreHashBytes(h, &material.thicknessFactor, sizeof(material.thicknessFactor));
    h = pbrCoreHashBytes(h, &material.attenuationDistance, sizeof(material.attenuationDistance));
    h = pbrCoreHashBytes(h, material.attenuationColor, sizeof(material.attenuationColor));
    h = pbrCoreHashBytes(h, &material.ior, sizeof(material.ior));
    h = pbrCoreHashBytes(h, material.transmissionTextureTransforms,
                         sizeof(material.transmissionTextureTransforms));
    h = pbrCoreHashBytes(h, material.transmissionSamplerCodes,
                         sizeof(material.transmissionSamplerCodes));
    h = pbrCoreHashBytes(h, &material.transmission, sizeof(material.transmission));
    h = pbrCoreHashBytes(h, &material.volume, sizeof(material.volume));
    h = pbrCoreHashBytes(h, &material.transmissionTextureTransformMask,
                         sizeof(material.transmissionTextureTransformMask));
    h = pbrCoreHashBytes(h, &normalHandle, sizeof(normalHandle));
    h = pbrCoreHashBytes(h, &mrHandle, sizeof(mrHandle));
    h = pbrCoreHashBytes(h, &emissiveHandle, sizeof(emissiveHandle));
    h = pbrCoreHashBytes(h, &clearcoatHandle, sizeof(clearcoatHandle));
    h = pbrCoreHashBytes(h, &clearcoatRoughnessHandle,
                         sizeof(clearcoatRoughnessHandle));
    h = pbrCoreHashBytes(h, &clearcoatNormalHandle,
                         sizeof(clearcoatNormalHandle));
    h = pbrCoreHashBytes(h, &transmissionHandle, sizeof(transmissionHandle));
    return pbrCoreHashBytes(h, &thicknessHandle, sizeof(thicknessHandle));
}

struct PbrCoreShaderResult {
    float baseColor[4];
    float metallic;
    float roughness;
    float tangentNormal[3];
    float occlusion;
    float emissive[3];
    float materialFlag;
};

inline float pbrCoreSrgbDecode(float value) {
    return value <= 0.04045f
        ? value / 12.92f
        : std::pow((value + 0.055f) / 1.055f, 2.4f);
}

/* Pure contract oracle for the already-shipping shader math. The real shader
 * additionally applies vertex color; the locked fixture uses identity vertex
 * color so these are the exact expected G-buffer inputs. */
inline PbrCoreShaderResult pbrCoreCompose(const PbrCoreMaterial& material,
                                          const float baseSample[4],
                                          const float mrSample[4],
                                          const float normalSample[3],
                                          const float emissiveLinearSample[3],
                                          bool hasMrTexture,
                                          bool hasNormalTexture,
                                          bool hasOcclusionTexture,
                                          bool hasEmissiveTexture,
                                          bool swapMrChannels = false,
                                          bool forceLegacyFlag = false) {
    PbrCoreShaderResult out{};
    for (int i = 0; i < 4; ++i)
        out.baseColor[i] = material.baseColorFactor[i] * baseSample[i];
    if (material.unlit) {
        out.metallic = 0.0f;
        out.roughness = 1.0f;
        out.tangentNormal[2] = 1.0f;
        out.occlusion = 1.0f;
        for (int i = 0; i < 3; ++i) out.emissive[i] = out.baseColor[i];
        out.materialFlag = 1.0f;
        return out;
    }
    const float mrMetallic = hasMrTexture ? mrSample[swapMrChannels ? 1 : 2] : 1.0f;
    const float mrRoughness = hasMrTexture ? mrSample[swapMrChannels ? 2 : 1] : 1.0f;
    out.metallic = material.metallicFactor * mrMetallic;
    out.roughness = material.roughnessFactor * mrRoughness;
    if (out.roughness < 0.04f) out.roughness = 0.04f;
    if (hasNormalTexture) {
        float n[3] = {
            (normalSample[0] * 2.0f - 1.0f) * material.normalScale,
            (normalSample[1] * 2.0f - 1.0f) * material.normalScale,
             normalSample[2] * 2.0f - 1.0f
        };
        const float length = std::sqrt(n[0]*n[0] + n[1]*n[1] + n[2]*n[2]);
        if (length > 0.0f) {
            for (int i = 0; i < 3; ++i) out.tangentNormal[i] = n[i] / length;
        } else {
            out.tangentNormal[2] = 1.0f;
        }
    } else {
        out.tangentNormal[2] = 1.0f;
    }
    out.occlusion = hasOcclusionTexture
        ? 1.0f + material.occlusionStrength * (mrSample[0] - 1.0f)
        : 1.0f;
    for (int i = 0; i < 3; ++i) {
        const float sample = hasEmissiveTexture ? emissiveLinearSample[i] : 1.0f;
        out.emissive[i] = material.emissiveFactor[i] * sample;
    }
    out.materialFlag = forceLegacyFlag ? 0.0f
                                       : pbrIorMaterialFlag(material.ior);
    return out;
}
