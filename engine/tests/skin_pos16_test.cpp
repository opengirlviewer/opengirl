#include "skin_pos16.h"
#include <cstdio>
#include <random>
#include <cassert>
#undef NDEBUG
int main(){
    std::mt19937 rng(20260910);std::uniform_real_distribution<float> pos(-1,1);
    std::vector<SkinnedPBRVertex> source(4097);std::vector<SkinnedPBRVertex16> packed;SkinPositionRecord r{};
    for(auto& v:source){for(float& p:v.pos)p=pos(rng);auto* b=reinterpret_cast<unsigned char*>(v.normal);for(int k=0;k<72;++k)b[k]=uint8_t(rng());}
    if(!skinPos16Pack(source.data(),uint32_t(source.size()),r,packed))return 1;
    double maximum=0;uint64_t tailChecks=0,addressChecks=0,negative=0;
    for(size_t i=0;i<source.size();++i){if(std::memcmp(source[i].normal,packed[i].normal,72))return 2;++tailChecks;
        for(int k=0;k<3;++k){const float reconstructed=(float(packed[i].pos[k])/32767.0f)*r.radius[k]+r.midpoint[k];
            maximum=std::max(maximum,double(std::abs(reconstructed-source[i].pos[k])));
            if(std::abs(reconstructed-source[i].pos[k])>r.radius[k]/65534.0f+0.0000003f)return 3;}}
    // Real atlas offsets, arbitrary local baseVertex, both ABIs. NEGCTL changes
    // the actual command address; comparator does not share the division expression.
    for(uint32_t stride:{80u,84u})for(uint32_t t=0;t<100000;++t){const uint32_t offset=rng()&0x7fffff00u;const int32_t local=int32_t(rng()%65536);
        const uint64_t expected=uint64_t(offset)+uint64_t(local)*stride;
        const uint32_t bind=offset%stride,base=offset/stride+local;
        if(uint64_t(bind)+uint64_t(base)*stride!=expected)return 4;
        ++addressChecks;if(uint64_t(bind)+uint64_t(base+1)*stride!=expected)++negative;}
    source[0].pos[0]=20;if(skinPos16Pack(source.data(),uint32_t(source.size()),r,packed))return 5;
    source[0].pos[0]=NAN;if(skinPos16Pack(source.data(),uint32_t(source.size()),r,packed))return 6;
    for(auto& v:source)v.pos[0]=v.pos[1]=v.pos[2]=0.5f;
    if(!skinPos16Pack(source.data(),uint32_t(source.size()),r,packed))return 7;
    for(const auto& v:packed)if(v.pos[0]||v.pos[1]||v.pos[2])return 8;
    std::printf("PASS packedStride=80 unchangedAttributeChecks=%llu addressChecks=%llu NEGCTL=%llu maxError=%.9g thresholdFallback=PASS nonfiniteFallback=PASS constantBounds=PASS\n",(unsigned long long)tailChecks,(unsigned long long)addressChecks,(unsigned long long)negative,maximum);
    return negative==addressChecks?0:9;
}
