#pragma once
#include "../../renderer_types.h"
#include "../../renderer_c_api.h"
#include "../../vk_context.h"
#include <cstddef>

// Compile-time validation only. Expected offsets bind the existing Haskell
// MaterialParams Storable contract; this header never changes shipping layout.
static_assert(sizeof(MaterialParams) == 392 && alignof(MaterialParams) == 8);
static_assert(sizeof(MaterialParams_C) == 392 && alignof(MaterialParams_C) == 8);
#define ORACLE_MATERIAL_OFFSET(field, expected) \
    static_assert(offsetof(MaterialParams, field) == expected); \
    static_assert(offsetof(MaterialParams_C, field) == expected)
ORACLE_MATERIAL_OFFSET(clearcoatTexture,184);
ORACLE_MATERIAL_OFFSET(clearcoatRoughnessTexture,192);
ORACLE_MATERIAL_OFFSET(clearcoatNormalTexture,200);
ORACLE_MATERIAL_OFFSET(clearcoatFactor,208);
ORACLE_MATERIAL_OFFSET(clearcoatRoughness,212);
ORACLE_MATERIAL_OFFSET(clearcoatNormalScale,216);
ORACLE_MATERIAL_OFFSET(clearcoat,223);
ORACLE_MATERIAL_OFFSET(clearcoatUvTransform,224);
ORACLE_MATERIAL_OFFSET(clearcoatUvTransformIsKHR,284);
ORACLE_MATERIAL_OFFSET(clearcoatSamplerCodes,287);
ORACLE_MATERIAL_OFFSET(transmissionTexture,296);
ORACLE_MATERIAL_OFFSET(thicknessTexture,304);
ORACLE_MATERIAL_OFFSET(transmissionFactor,312);
ORACLE_MATERIAL_OFFSET(thicknessFactor,316);
ORACLE_MATERIAL_OFFSET(attenuationDistance,320);
ORACLE_MATERIAL_OFFSET(attenuationColor,324);
ORACLE_MATERIAL_OFFSET(ior,336);
ORACLE_MATERIAL_OFFSET(transmission,342);
ORACLE_MATERIAL_OFFSET(volume,343);
ORACLE_MATERIAL_OFFSET(transmissionUvTransform,344);
ORACLE_MATERIAL_OFFSET(thicknessUvTransform,364);
ORACLE_MATERIAL_OFFSET(transmissionUvTransformIsKHR,384);
ORACLE_MATERIAL_OFFSET(thicknessUvTransformIsKHR,385);
ORACLE_MATERIAL_OFFSET(transmissionSamplerCode,386);
ORACLE_MATERIAL_OFFSET(thicknessSamplerCode,387);
#undef ORACLE_MATERIAL_OFFSET
static_assert(sizeof(MaterialUBOData) == 368);
static_assert(offsetof(MaterialUBOData, clearcoatFactors) == 160);
static_assert(offsetof(MaterialUBOData, clearcoatTextureFlags) == 176);
static_assert(offsetof(MaterialUBOData, clearcoatTextureFlags) + 3*sizeof(float) == 188);
static_assert(offsetof(MaterialUBOData, transmissionFactors) == 272);
