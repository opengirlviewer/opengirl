#pragma once
#include <cstdint>
#include <vector>
#include <algorithm>
#include <limits>
namespace TextureRolePlan {
// FREE scalar policy, called under TextureManager's existing resolution mutex.
// Resident UUIDs need role rows too; they must not consume the fixed reserve.
// Each insertion is bounded by reserve + current resident UUID count, so even
// retained numeric intent is bounded by reserve + the resident high-water mark.
// Existing unknown/untracked uploads still use the conservative paired path.
inline bool canTrackState(size_t states,size_t residents,size_t reserve) {
    if(states==std::numeric_limits<size_t>::max())return false;
    return states<reserve || states-reserve<residents; // no overflowing addition
}
// Colour-only bookkeeping carries no numeric promise after residency ends.
// Numeric intent remains durable across eviction and late re-upload.
inline bool keepIntentAfterRetire(uint8_t demanded) {return (demanded&2)!=0;}
// RICH2 MAT1: demanded role mask (1 colour, 2 numeric) -> demand-batch code
// (0 colour image, 1 colour+numeric pair, 2 ONE numeric image). A bake is
// never numeric-only (its TAM payload is a colour+linear pair).
inline uint8_t roleBatchCode(uint8_t mask,bool bake) {
    if(mask==2 && !bake)return 2;
    return (mask&2) ? 1 : 0;
}
// Roles actually resident after an upload made with that code.
inline uint8_t residentRolesFor(uint8_t code) {return code==2 ? 2 : (code ? 3 : 1);}

struct Requirement {uint64_t bytes=0,alignment=0,dataOffset=0;};
inline uint64_t aligned(uint64_t x,uint64_t a){
    if(!a || (a&(a-1)) || x>UINT64_MAX-(a-1))return UINT64_MAX;
    return (x+a-1)&~(a-1);
}
inline Requirement roles(uint64_t colour,uint64_t ca,uint64_t numeric,uint64_t na,bool pair){
    uint64_t a=pair?std::max(ca,na):ca;
    if(!colour||!a)return {};
    uint64_t offset=pair?aligned(colour,a):0;
    if(offset==UINT64_MAX || (pair&&(!numeric||offset>UINT64_MAX-numeric)))return {};
    return {pair?offset+numeric:colour,a,offset};
}
struct Region {uint64_t offset,size;};
struct Block {std::vector<Region> holes;uint64_t offset,capacity;};
struct Plan {
    std::vector<Block> blocks;
    bool freeList=true,allowNew=true;
    uint64_t remaining=0,minted=0,blockBytes=64ull*1024*1024;
    // 0=refused, 1=reused current/simulated slack, 2=new block.
    // Occupied/inflight/retiring extents are absent from holes/tails: no credit
    // for a pending destruction or a replacement's future retirement.
    uint8_t admit(Requirement r){
        if(!r.bytes||!r.alignment||aligned(0,r.alignment)==UINT64_MAX)return 0;
        if(freeList)for(auto& b:blocks)for(size_t i=0;i<b.holes.size();++i){
            auto h=b.holes[i];auto start=aligned(h.offset,r.alignment);
            if(start==UINT64_MAX || h.size>UINT64_MAX-h.offset)continue;
            auto end=h.offset+h.size;
            if(start<=end && r.bytes<=end-start){
                b.holes.erase(b.holes.begin()+i);
                if(start-h.offset>=r.alignment)b.holes.push_back({h.offset,start-h.offset});
                auto tail=start+r.bytes;
                if(end-tail>=r.alignment)b.holes.push_back({tail,end-tail});
                return 1;
            }
        }
        for(auto& b:blocks){
            auto start=aligned(b.offset,r.alignment);
            if(start<=b.capacity&&r.bytes<=b.capacity-start){b.offset=start+r.bytes;return 1;}
        }
        uint64_t cost=std::max(blockBytes,r.bytes);
        if(!allowNew||cost>remaining)return 0;
        remaining-=cost;minted+=cost;blocks.push_back({{},r.bytes,cost});return 2;
    }
};
}
