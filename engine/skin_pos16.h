#pragma once
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "renderer_types.h"
#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <vector>

// The decoded/cache/FFI vertex ABI remains 84 bytes. Only GPU uploads use 80.
struct SkinnedPBRVertex16 {
    int16_t pos[4];
    float normal[3], texCoord[2], tangent[4];
    uint8_t color[4];
    uint32_t jointIndices[4];
    float jointWeights[4];
};
static_assert(sizeof(SkinnedPBRVertex16) == 80);
static_assert(offsetof(SkinnedPBRVertex16, normal) == 8);
static_assert(sizeof(SkinnedPBRVertex) - offsetof(SkinnedPBRVertex, normal) == 72);
struct SkinPositionRecord {
    float midpoint[4]{};
    float radius[4]{};
    uint32_t reference[4]{}; // chunk, float offset, MDI vertex bias, packed flag
};
static_assert(sizeof(SkinPositionRecord) == 48);
inline constexpr float SkinPos16ExtentLimit = 2.0f;
inline bool skinPos16Enabled() {
    static const bool on = [] { const char* e=og_getenv("OPENGIRL_SKIN_POS16"); return e && e[0]=='1'; }();  /* default OFF since 2026-09-11: measured -0.82 (BoxName) / -3.62 ms (desktop) CPU cost, ~0 GPU; opt-in for 6 GB-card atlas headroom */
    return on;
}
inline bool skinPos16Oracle() {
    static const bool on = [] { const char* e=og_getenv("OPENGIRL_SKIN_POS16_PIXEL_PROBE"); return e && e[0]=='1'; }();
    return on;
}
inline bool skinPos16Pack(const SkinnedPBRVertex* src, uint32_t count,
                         SkinPositionRecord& bounds, std::vector<SkinnedPBRVertex16>& out) {
    if (!src || !count) return false;
    float lo[3]={INFINITY,INFINITY,INFINITY},hi[3]={-INFINITY,-INFINITY,-INFINITY};
    for(uint32_t i=0;i<count;++i)for(int k=0;k<3;++k){
        const float p=src[i].pos[k];if(!std::isfinite(p))return false;
        lo[k]=std::min(lo[k],p);hi[k]=std::max(hi[k],p);
    }
    if(std::max({hi[0]-lo[0],hi[1]-lo[1],hi[2]-lo[2]})>SkinPos16ExtentLimit)return false;
    for(int k=0;k<3;++k){bounds.midpoint[k]=lo[k]+(hi[k]-lo[k])*0.5f;bounds.radius[k]=(hi[k]-lo[k])*0.5f;}
    bounds.reference[3]=1;
    out.resize(count);
    for(uint32_t i=0;i<count;++i){
        for(int k=0;k<3;++k){const float r=bounds.radius[k];
            const float n=r>0 ? std::clamp((src[i].pos[k]-bounds.midpoint[k])/r,-1.0f,1.0f):0;
            out[i].pos[k]=static_cast<int16_t>(std::lround(n*32767.0f));}
        out[i].pos[3]=0;
        std::memcpy(out[i].normal,src[i].normal,72);
    }
    return true;
}
