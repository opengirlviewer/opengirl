#pragma once
#include "shadow_source_packet.h"
#include "shadow_caster_feed.h"
#include <algorithm>
#include <cstdint>
#include <cstring>

// Shared by the native frame producer and its injected-source CPU control.
// A source row owns no palette; the packet takes a bounded copy before the
// Haskell/persistent source scratch can be reused on the next frame.
namespace shadow_source_assembly {
constexpr size_t PaletteByteCap=32u*1024u*1024u;
constexpr size_t SkinnedDrawCap=65536u;

inline bool appendTerrain(ShadowSourcePacket& packet,const DrawCommand& d,
                          float cx,float cy,float cz,float reach,size_t cap=1024) {
    shadow_feed::Source s{}; s.lid=1; s.x=d.worldCenter[0];
    s.y=d.worldCenter[1]; s.z=d.worldCenter[2]; s.radius=d.worldRadius;
    if (!std::isfinite(cx) || !std::isfinite(cy) || !std::isfinite(cz) ||
        !std::isfinite(reach) || reach<=0 || !std::isfinite(s.x) ||
        !std::isfinite(s.y) || !std::isfinite(s.z) ||
        !std::isfinite(s.radius) || s.radius<0) return false;
    if (!shadow_feed::intersectsReach(cx,cy,cz,reach,s)) return true;
    if (packet.terrainDraws.size()>=cap) return false;
    packet.terrainDraws.push_back(d); return true;
}

template <typename SkinRow>
bool appendSkin(ShadowSourcePacket& packet,const SkinRow& r,uint32_t maxFaces) {
    if (!r.jointMatPtr || !r.jointCount || r.jointCount>256 ||
        (r.mode!=0 && r.nFaces>maxFaces)) return false;
    const size_t floats=size_t(r.jointCount)*16u;
    const size_t incoming=floats*sizeof(float)*(r.invBindPtr ? 2u : 1u);
    if ((packet.jointStorage.size()+packet.invBindStorage.size())*sizeof(float)
        +incoming > PaletteByteCap) return false;
    const uint32_t jointOffset=static_cast<uint32_t>(packet.jointStorage.size());
    const auto* joint=reinterpret_cast<const float*>(uintptr_t(r.jointMatPtr));
    packet.jointStorage.insert(packet.jointStorage.end(),joint,joint+floats);
    uint32_t invOffset=UINT32_MAX;
    if (r.invBindPtr) {
        invOffset=static_cast<uint32_t>(packet.invBindStorage.size());
        const auto* inv=reinterpret_cast<const float*>(uintptr_t(r.invBindPtr));
        packet.invBindStorage.insert(packet.invBindStorage.end(),inv,inv+floats);
    }
    const uint32_t faces=r.mode==0 ? 1u : r.nFaces;
    for (uint32_t f=0;f<faces;++f) {
        if (r.mode!=0 && !r.faceVisible[f]) continue;
        if (packet.skinnedDraws.size()>=SkinnedDrawCap) return false;
        SkinnedDrawCommand d{};
        d.vertexBuffer=r.vb; d.indexBuffer=r.ib;
        d.firstIndex=r.mode==0 ? 0u : r.faceStart[f];
        d.indexCount=r.faceCount[f]; d.material=r.faceMaterial[f];
        d.renderLayer=RenderLayer::Opaque; d.index32=(r.index32!=0);
        d.jointCount=r.jointCount;
        std::memcpy(d.modelMatrix,r.mm,sizeof(d.modelMatrix));
        packet.skinnedDraws.push_back(d);
        packet.jointOffsets.push_back(jointOffset);
        packet.invBindOffsets.push_back(invOffset);
    }
    return true;
}
}
