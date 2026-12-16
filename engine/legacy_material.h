#pragma once
#include <cstdint>
#include <cstring>
#include <cmath>
#include <type_traits>

// Wire-independent POD; decoded transform units are floats. Haskell writes 80B.
// Specular values retain their authored byte domain for the native lobe contract.
struct LegacyMaterialC {
    uint8_t normal[16], specular[16];
    float transform[10]; // offsetS,T, repeatS,T, radians; normal then specular
    uint8_t color[4], exponent, environment, alphaMode, cutoff;
};
static_assert(sizeof(LegacyMaterialC)==80,"LegacyMaterialC ABI");
static_assert(std::is_trivially_copyable<LegacyMaterialC>::value,"legacy POD");

inline bool legacyUuidPresent(const uint8_t* id) {
    uint8_t bits=0;for(int i=0;i<16;++i)bits|=id[i];return bits!=0;
}
inline bool legacyMaterialValid(const LegacyMaterialC& m) {
    if(m.alphaMode>3)return false;
    for(float f:m.transform)if(!std::isfinite(f))return false;
    return true;
}
// One decision for material creation AND draw-list routing. EMISSIVE (3)
// uses diffuse alpha as a lighting mask; only independent TE alpha blends.
// [OPAQUEPROOF] (lane-MAT 2026-10-19) opaqueProof = the diffuse texture is PROVEN to hold
// alpha 1 in every texel (no alpha channel, or an exact full-resolution min of 255). BLEND
// at TE alpha 1 over such a texture writes exactly what opaque writes, so it takes the
// deferred route: same coverage, lit like every other opaque surface. Unproven = BLEND.
inline uint32_t legacyEffectiveAlphaMode(const LegacyMaterialC& m,float alpha,uint32_t prior,
                                         bool opaqueProof=false) {
    if(m.alphaMode>3)return prior;
    if(m.alphaMode==0 || m.alphaMode==3)return alpha<1.0f?1u:0u;
    if(m.alphaMode==1 && opaqueProof && alpha>=1.0f)return 0u;
    // [REVIEW-FIX-1 R3-2] MASK under face transparency blends, as NONE/EMISSIVE do: on the
    // deferred route TE alpha folded into the cutoff test made the face vanish (0.5 x a <
    // cutoff 128) or draw solid (cutoff <= 127). Master drew such faces translucent.
    if(m.alphaMode==2 && alpha<1.0f)return 1u;
    return uint32_t(m.alphaMode);
}
// Stored override codes: 0 preserves the old non-legacy/PBR route,
// 1 opaque/deferred (including MASK at TE alpha 1), 2 forward BLEND.
inline uint8_t legacyAlphaRoute(const LegacyMaterialC& m,float alpha,bool opaqueProof=false) {
    return m.alphaMode<=3 ? uint8_t(legacyEffectiveAlphaMode(m,alpha,0,opaqueProof)==1?2:1):0;
}
inline uint32_t legacyResolveRoute(uint8_t code,uint32_t fallback) {
    return code ? uint32_t(code-1):fallback;
}
// Input wiring only: existing normal/alpha renderer fields. No gloss conversion,
// metallic substitute, invented environment strength, or lighting-model change.
template<class Params> inline void applyLegacyMaterial(
    Params& p,const LegacyMaterialC& m,uint64_t normalHandle,bool opaqueProof=false) {
    if(p.isPBR)return;
    p.legacyAuthored=uint8_t(m.alphaMode+1);
    if(m.alphaMode<=3) {
        // TE/vertex alpha can still require blending when texture alpha is NONE.
        const uint32_t mode=legacyEffectiveAlphaMode(m,p.baseColor[3],uint32_t(p.alphaMode),
                                                     opaqueProof);
        p.alphaMode=static_cast<decltype(p.alphaMode)>(mode);
        p.alphaCutoff=float(m.cutoff)/255.0f;
    }
    if(normalHandle && legacyUuidPresent(m.normal) && !p.fullbright) {
        p.normalTexture=normalHandle;p.normalScale=1.0f;
        auto& uv=p.uvTransform[1];
        uv.offset[0]=m.transform[0];uv.offset[1]=-m.transform[1];
        uv.scale[0]=m.transform[2];uv.scale[1]=m.transform[3];uv.rotation=m.transform[4];
        p.uvTransformIsKHR[1]=false;p.samplerCodes[1]=0;
    }
}
