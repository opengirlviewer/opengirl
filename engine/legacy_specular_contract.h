#pragma once
#include "legacy_material.h"

// RICH S1b: three former padding bytes, no MaterialParams/UBO ABI expansion.
// Non-PBR-only tagged transport:
//   slot2 = UNDILATED numeric specular RGBA, UV2 = its authored transform
//   clearcoat scalar RGB = authored tint; occlusionStrength = authored gloss
//   clearcoat UV0 offset.x = authored environment. No actual clearcoat enabled.
// Specular RGB transfer is declared linear reflectance (public transfer gap).
constexpr float LEGACY_SPECULAR_MATERIAL_TAG = 0.125f;

template<class P> inline bool legacySpecularContract(const P& p) {
    return !p.isPBR && !p.fullbright && p.legacyAuthored &&
           p.legacySpecularContract==1;
}
template<class P> inline void applyLegacySpecular(
    P& p,const LegacyMaterialC& m,uint64_t normalHandle,uint64_t specularHandle,bool enabled) {
    if(!enabled || p.isPBR || p.fullbright || !p.legacyAuthored)return;
    p.legacySpecularContract=1;
    p.legacyNormalPresent=legacyUuidPresent(m.normal)?1:0;
    p.legacySpecularPresent=legacyUuidPresent(m.specular)?1:0;
    p.metallicRoughnessTexture=p.legacySpecularPresent?specularHandle:0;
    auto& uv=p.uvTransform[2];
    uv.offset[0]=m.transform[5];uv.offset[1]=-m.transform[6];
    uv.scale[0]=m.transform[7];uv.scale[1]=m.transform[8];uv.rotation=m.transform[9];
    p.uvTransformIsKHR[2]=false;p.samplerCodes[2]=0;
    p.clearcoatFactor=float(m.color[0])/255.f;
    p.clearcoatRoughness=float(m.color[1])/255.f;
    p.clearcoatNormalScale=float(m.color[2])/255.f;
    p.occlusionStrength=float(m.exponent)/255.f;
    p.clearcoatUvTransform[0].offset[0]=float(m.environment)/255.f;
    (void)normalHandle; // residency is packed from the actual bound normal slot
}
template<class P,class U> inline void packLegacySpecular(const P& p,U& u) {
    if(!legacySpecularContract(p))return;
    u.emissiveFactor[3]=LEGACY_SPECULAR_MATERIAL_TAG;
    u.clearcoatFactors[0]=p.clearcoatFactor;
    u.clearcoatFactors[1]=p.clearcoatRoughness;
    u.clearcoatFactors[2]=p.clearcoatNormalScale;
    u.clearcoatFactors[3]=p.occlusionStrength;
    u.clearcoatUvOffsetX[0]=p.clearcoatUvTransform[0].offset[0];
    u.clearcoatTextureFlags[0]=p.legacySpecularPresent?1.f:0.f;
    u.clearcoatTextureFlags[1]=p.legacyNormalPresent?1.f:0.f;
    u.clearcoatTextureFlags[2]=p.legacySpecularPresent && p.metallicRoughnessTexture &&
        (!p.legacyNormalPresent || p.normalTexture) ? 1.f:0.f;
    // .w remains the existing PBR coverage identity (zero here).
}
template<class P> inline bool legacyNeedsNumericSlot(const P& p,unsigned slot) {
    return legacySpecularContract(p) && (slot==1 || slot==2);
}
