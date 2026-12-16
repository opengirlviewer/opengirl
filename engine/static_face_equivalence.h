#pragma once
#include "scene_object_manager.h"
#include <cmath>
#include <cstring>

// Conservative admission for collapsing multiple authored ranges to face zero.
// Compare values, never a material hash or structure padding. PBR/override rows
// retain normal per-face resolution; absence of a complete TE is not equality.
namespace static_face {
inline bool entryEqual(const CTextureEntry& a, const CTextureEntry& b) {
    const float av[] = {a.colorR,a.colorG,a.colorB,a.colorA,a.scaleS,a.scaleT,a.offsetS,a.offsetT,a.rotation,a.glow};
    const float bv[] = {b.colorR,b.colorG,b.colorB,b.colorA,b.scaleS,b.scaleT,b.offsetS,b.offsetT,b.rotation,b.glow};
    for (unsigned i=0;i<10;++i)
        if (!std::isfinite(av[i]) || !std::isfinite(bv[i]) || av[i]!=bv[i]) return false;
    return std::memcmp(a.teID,b.teID,16)==0 && std::memcmp(a.materialID,b.materialID,16)==0
        && a.bump==b.bump && a.mediaFlags==b.mediaFlags;
}
template<class EffectiveTE>
inline bool equivalent(const CSceneObject& obj, int count, EffectiveTE effective) {
    if (count<=1) return count==1;
    if (count>SCENE_MAX_FACES || count>obj.faceCount || count>obj.texIdCount
        || obj.renderMaterialCount || obj.gltfOverrideCount) return false;
    const auto first=effective(obj,0,obj.faceData[0]);
    if (!entryEqual(first,first)) return false;
    for(int i=1;i<count;++i) {
        if (std::memcmp(obj.textureIDs[0],obj.textureIDs[i],16)!=0
            || !entryEqual(first,effective(obj,i,obj.faceData[i]))) return false;
    }
    return true;
}
}
