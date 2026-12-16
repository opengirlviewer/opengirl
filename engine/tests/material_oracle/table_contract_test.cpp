// Validation-only CPU regression. No renderer, device, window or GPU initialization.
#include "table_contract.h"
#include <algorithm>
#include <array>
#include <cstdio>

int main() {
    PbrCoreMaterial c{};
    const float base[4] = {.125f,.25f,.5f,1};
    std::memcpy(c.baseColorFactor,base,sizeof(base));
    c.metallicFactor=.375f; c.roughnessFactor=.625f;
    c.normalScale=2; c.occlusionStrength=.75f;
    c.emissiveFactor[0]=.5f; c.emissiveFactor[1]=1; c.emissiveFactor[2]=2;
    c.alphaMode=2; c.alphaCutoff=.25f; c.doubleSided=1;
    const float core[5][5]={{20,21,22,23,24},{25,26,27,28,29},{30,31,32,33,34},
                           {35,36,37,38,39},{40,41,42,43,44}};
    const float coat[3][5]={{45,46,47,48,49},{50,51,52,53,54},{55,56,57,58,59}};
    const float trans[2][5]={{60,61,62,63,64},{65,66,67,68,69}};
    std::memcpy(c.textureTransforms,core,sizeof(core));
    std::memcpy(c.clearcoatTextureTransforms,coat,sizeof(coat));
    std::memcpy(c.transmissionTextureTransforms,trans,sizeof(trans));
    c.textureTransformMask=0xa5; c.transmissionTextureTransformMask=3;
    const uint8_t coreSamplers[5]={1,2,3,4,5},coatSamplers[3]={6,7,8},transSamplers[2]={9,10};
    std::memcpy(c.samplerCodes,coreSamplers,sizeof(coreSamplers));
    std::memcpy(c.clearcoatSamplerCodes,coatSamplers,sizeof(coatSamplers));
    std::memcpy(c.transmissionSamplerCodes,transSamplers,sizeof(transSamplers));
    const std::array<float,75> expected = {{
        .125f,.25f,.5f,1,.375f,.625f,2,.75f,.5f,1,2,2,.25f,1,
        20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,
        40,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,
        60,61,62,63,64,65,66,67,68,69,933,1,2,3,4,5,6,7,8,9,10
    }};
    constexpr float sentinel=-12345.25f;
    std::array<float,78> buffer{};
    int checks=0,failures=0;
    auto check=[&](bool ok,const char* name) {
        ++checks;
        if(!ok) {++failures;std::printf("FAIL %s\n",name);}
    };
    // Full backing storage permits a guard-bypass mutant to fail deterministically,
    // without making the regression itself invoke undefined behavior.
    for(uint32_t capacity=0;capacity<75;++capacity) {
        buffer.fill(sentinel);
        const int n=material_oracle::writeTable(c,2,buffer.data()+1,capacity);
        check(n==-2,"insufficient capacity rejected");
        check(std::all_of(buffer.begin(),buffer.end(),[&](float x){return x==sentinel;}),
              "rejection writes no bytes including claimed-capacity boundary");
    }
    for(uint32_t schema : {0u,1u,3u,0xffffffffu}) {
        buffer.fill(sentinel);
        check(material_oracle::writeTable(c,schema,buffer.data()+1,75)==-1,"wrong schema rejected");
        check(std::all_of(buffer.begin(),buffer.end(),[&](float x){return x==sentinel;}),
              "wrong schema writes nothing");
    }
    check(material_oracle::writeTable(c,2,nullptr,75)==-3,"null output rejected");
    for(uint32_t capacity : {75u,76u}) {
        buffer.fill(sentinel);
        check(material_oracle::writeTable(c,2,buffer.data()+1,capacity)==75,"accepted count");
        check(std::equal(expected.begin(),expected.end(),buffer.begin()+1),"independent 75-field order");
        check(buffer.front()==sentinel && buffer[76]==sentinel && buffer[77]==sentinel,
              "exact and excess capacity preserve surrounding canaries");
    }
    // Named extension-table field order, independently chosen non-default values.
    c.unlit=1; c.clearcoat=0; c.transmission=1; c.volume=0;
    c.clearcoatFactor=.125f; c.clearcoatRoughnessFactor=.25f; c.clearcoatNormalScale=2;
    c.transmissionFactor=.75f; c.thicknessFactor=3; c.attenuationDistance=4;
    c.attenuationColor[0]=.375f; c.attenuationColor[1]=.5f; c.attenuationColor[2]=.625f; c.ior=1.75f;
    const std::array<float,14> extensionExpected{{1,0,1,0,.125f,.25f,2,.75f,3,4,.375f,.5f,.625f,1.75f}};
    for(uint32_t capacity=0;capacity<14;++capacity) {
        buffer.fill(sentinel);
        check(material_oracle::writeExtensions(c,2,buffer.data()+1,capacity)==-2,"extension short capacity");
        check(std::all_of(buffer.begin(),buffer.end(),[&](float x){return x==sentinel;}),"extension rejection writes nothing");
    }
    buffer.fill(sentinel);
    check(material_oracle::writeExtensions(c,1,buffer.data()+1,14)==-1,"extension wrong schema");
    check(std::all_of(buffer.begin(),buffer.end(),[&](float x){return x==sentinel;}),"extension schema rejection writes nothing");
    check(material_oracle::writeExtensions(c,2,nullptr,14)==-3,"extension null output");
    check(material_oracle::writeExtensions(c,2,buffer.data()+1,14)==14,"extension accepted count");
    check(std::equal(extensionExpected.begin(),extensionExpected.end(),buffer.begin()+1),"extension exact fields");
    check(buffer.front()==sentinel && buffer[15]==sentinel,"extension accepted canaries");
    // Exhaustive independent flag goldens catch stuck bits and every pairwise swap.
    const float flagGoldens[16][4] = {
        {0,0,0,0},{0,0,0,1},{0,0,1,0},{0,0,1,1},
        {0,1,0,0},{0,1,0,1},{0,1,1,0},{0,1,1,1},
        {1,0,0,0},{1,0,0,1},{1,0,1,0},{1,0,1,1},
        {1,1,0,0},{1,1,0,1},{1,1,1,0},{1,1,1,1}
    };
    for (unsigned pattern=0;pattern<16;++pattern) {
        c.unlit=(pattern>>3)&1; c.clearcoat=(pattern>>2)&1;
        c.transmission=(pattern>>1)&1; c.volume=pattern&1;
        buffer.fill(sentinel);
        check(material_oracle::writeExtensions(c,2,buffer.data()+1,14)==14,"boolean pattern count");
        check(std::equal(flagGoldens[pattern],flagGoldens[pattern]+4,buffer.begin()+1),
              "independent boolean pattern");
        check(std::equal(extensionExpected.begin()+4,extensionExpected.end(),buffer.begin()+5),
              "distinct extension scalar order");
        check(buffer.front()==sentinel && buffer[15]==sentinel,"boolean pattern canaries");
    }
    std::printf("table_contract checks=%d failures=%d\n",checks,failures);
    return failures ? 1 : 0;
}
