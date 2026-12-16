#pragma once
#include "../../pbr_material_core.h"
#include <array>
#include <cstdint>

namespace material_oracle {
// Schema 2: 14 original scalar fields, 10*5 transforms, combined mask,
// 10 samplers. Added scalar/flags use the named extension table below.
constexpr uint32_t tableSchema = 2;
constexpr std::array<const char*,14> coreFields{{
    "baseColorR","baseColorG","baseColorB","baseColorA","metallic","roughness",
    "normalScale","occlusionStrength","emissiveR","emissiveG","emissiveB",
    "alphaMode","alphaCutoff","doubleSided"}};
constexpr std::array<const char*,10> channels{{
    "base","normal","metallicRoughness","occlusion","emissive",
    "clearcoat","clearcoatRoughness","clearcoatNormal","transmission","thickness"}};
constexpr std::array<const char*,5> transformFields{{"offsetS","offsetT","rotation","scaleS","scaleT"}};
constexpr uint32_t tableFloatCount = coreFields.size()
    + channels.size() * transformFields.size() + 1 + channels.size();
constexpr std::array<const char*,14> extensionFields{{
    "unlit","clearcoat","transmission","volume","clearcoatFactor",
    "clearcoatRoughnessFactor","clearcoatNormalScale","transmissionFactor",
    "thicknessFactor","attenuationDistance","attenuationR","attenuationG",
    "attenuationB","ior"}};
constexpr uint32_t extensionFloatCount = extensionFields.size();
static_assert(tableFloatCount == 75 && extensionFloatCount == 14);
constexpr int tableBadSchema = -1;
constexpr int tableBadCapacity = -2;
constexpr int tableBadPointer = -3;

inline int checkTableRequest(uint32_t schema, float* out, uint32_t capacity, uint32_t required = tableFloatCount) {
    if (schema != tableSchema) return tableBadSchema;
    if (capacity < required) return tableBadCapacity;
    if (!out) return tableBadPointer;
    return 0;
}

// Also used by the bounded CPU-only regression target. Reject before any write.
inline int writeTable(const PbrCoreMaterial& c, uint32_t schema,
                      float* out, uint32_t capacity) {
    const int error = checkTableRequest(schema, out, capacity);
    if (error) return error;
    static_assert(sizeof(c.textureTransforms) / sizeof(float) == 25);
    static_assert(sizeof(c.clearcoatTextureTransforms) / sizeof(float) == 15);
    static_assert(sizeof(c.transmissionTextureTransforms) / sizeof(float) == 10);
    static_assert(sizeof(c.samplerCodes) == 5);
    static_assert(sizeof(c.clearcoatSamplerCodes) == 3);
    static_assert(sizeof(c.transmissionSamplerCodes) == 2);
    std::array<float, tableFloatCount> record{};
    unsigned k = 0;
    for (float x : c.baseColorFactor) record[k++] = x;
    record[k++] = c.metallicFactor; record[k++] = c.roughnessFactor;
    record[k++] = c.normalScale; record[k++] = c.occlusionStrength;
    for (float x : c.emissiveFactor) record[k++] = x;
    record[k++] = c.alphaMode; record[k++] = c.alphaCutoff; record[k++] = c.doubleSided;
    for (const auto& a : c.textureTransforms) for (float x : a) record[k++] = x;
    for (const auto& a : c.clearcoatTextureTransforms) for (float x : a) record[k++] = x;
    for (const auto& a : c.transmissionTextureTransforms) for (float x : a) record[k++] = x;
    record[k++] = uint16_t(c.textureTransformMask)
               | (uint16_t(c.transmissionTextureTransformMask & 3u) << 8);
    for (auto x : c.samplerCodes) record[k++] = x;
    for (auto x : c.clearcoatSamplerCodes) record[k++] = x;
    for (auto x : c.transmissionSamplerCodes) record[k++] = x;
    std::memcpy(out, record.data(), sizeof(record));
    return static_cast<int>(record.size());
}
inline int writeExtensions(const PbrCoreMaterial& c, uint32_t schema,
                           float* out, uint32_t capacity) {
    const int error = checkTableRequest(schema, out, capacity, extensionFloatCount);
    if (error) return error;
    const std::array<float, extensionFloatCount> record{{
        float(c.unlit),float(c.clearcoat),float(c.transmission),float(c.volume),
        c.clearcoatFactor,c.clearcoatRoughnessFactor,c.clearcoatNormalScale,
        c.transmissionFactor,c.thicknessFactor,c.attenuationDistance,
        c.attenuationColor[0],c.attenuationColor[1],c.attenuationColor[2],c.ior}};
    std::memcpy(out, record.data(), sizeof(record));
    return static_cast<int>(record.size());
}
} // namespace material_oracle
