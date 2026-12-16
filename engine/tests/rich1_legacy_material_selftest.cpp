#ifdef NDEBUG
#undef NDEBUG
#endif
// CPU-only checks of the production legacy bridge and the C/C++ material ABI.
#include "../legacy_material.h"
#include "../renderer_types.h"
#include "../renderer_c_api.h"
#include <cassert>
#include <cstddef>
#include <iostream>
#include <limits>

int main() {
    static_assert(sizeof(MaterialParams_C)==392,"C material ABI");
    static_assert(sizeof(MaterialParams)==392,"C++ material ABI");
    static_assert(offsetof(MaterialParams_C,legacyAuthored)==83,"C marker offset");
    static_assert(offsetof(MaterialParams,legacyAuthored)==83,"C++ marker offset");
    LegacyMaterialC m{};m.normal[15]=7;m.specular[15]=8;
    m.transform[0]=.125f;m.transform[1]=-.25f;m.transform[2]=2;
    m.transform[3]=.999f;m.transform[4]=.7f;
    m.color[0]=75;m.color[1]=12;m.color[2]=230;m.color[3]=255;
    m.exponent=80;m.environment=0;m.alphaMode=2;m.cutoff=137;
    assert(legacyMaterialValid(m));
    MaterialParams_C p{};p.baseColor[3]=1;p.roughness=.6f;
    applyLegacyMaterial(p,m,77);
    assert(p.normalTexture==77 && p.normalScale==1);
    assert(p.uvTransform[1].offset[0]==.125f && p.uvTransform[1].offset[1]==.25f);
    assert(p.uvTransform[1].scale[0]==2 && p.uvTransform[1].scale[1]==.999f);
    assert(p.uvTransform[1].rotation==.7f && !p.uvTransformIsKHR[1]);
    assert(p.alphaMode==2 && p.alphaCutoff==137.f/255.f && p.legacyAuthored==3);
    assert(p.metallic==0 && p.roughness==.6f && p.metallicRoughnessTexture==0);
    // Missing normal stays missing, with declared alpha still applied.
    p={};p.baseColor[3]=1;applyLegacyMaterial(p,m,0);
    assert(p.normalTexture==0 && p.alphaMode==2);
    // PBR precedence is byte preserving.
    p={};p.isPBR=1;auto before=p;applyLegacyMaterial(p,m,77);
    assert(std::memcmp(&p,&before,sizeof(p))==0);
    // Fullbright retains its emission; authored normal cannot perturb it.
    p={};p.fullbright=1;p.emissiveFactor[0]=6;applyLegacyMaterial(p,m,77);
    assert(p.normalTexture==0 && p.emissiveFactor[0]==6);
    m.alphaMode=0;p={};p.baseColor[3]=.5;applyLegacyMaterial(p,m,77);
    assert(p.alphaMode==1 && p.legacyAuthored==1);
    m.alphaMode=3;p={};p.baseColor[3]=1;p.alphaMode=2;applyLegacyMaterial(p,m,77);
    assert(p.alphaMode==0 && p.legacyAuthored==4); // texture alpha is emission, not coverage
    p.baseColor[3]=.4f;applyLegacyMaterial(p,m,77);assert(p.alphaMode==1); // TE opacity remains independent
    m.alphaMode=4;assert(!legacyMaterialValid(m));
    m.alphaMode=0;m.transform[0]=std::numeric_limits<float>::infinity();
    assert(!legacyMaterialValid(m));
    for(uint8_t mode=0;mode<4;++mode)for(float alpha:{1.f,.5f})for(uint32_t fallback:{0u,1u}) {
        m.alphaMode=mode;m.transform[0]=0;
        MaterialParams_C rigid{};rigid.baseColor[3]=alpha;rigid.alphaMode=fallback;
        applyLegacyMaterial(rigid,m,0);
        uint8_t route=legacyAlphaRoute(m,alpha);
        uint32_t expected=rigid.alphaMode==1?1u:0u;
        assert(legacyResolveRoute(route,fallback)==expected);
        auto pbr=rigid;pbr.isPBR=1;auto old=pbr;applyLegacyMaterial(pbr,m,77);
        assert(std::memcmp(&old,&pbr,sizeof(pbr))==0);
    }
    std::cout<<"RICH1 legacy bridge/ABI controls PASS\n";
}
