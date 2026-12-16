#pragma once
#include "scene_object_manager.h"
#include "static_link_pbr.h"

// The caller takes these stamps BEFORE fetching its emission source, not at
// admission. A later replacement cannot certify an earlier object/model copy.
// Exception (draw_builder [LINKPBR-RESTAMP], opt-out OPENGIRL_LINK_PBR_RESTAMP=0): a capture refused only because
// these stamps moved is retried once with fresh ones; the memcmp below still certifies the source copy.
struct StaticLinkSnapshot {
    CSceneObject objects[2]{};
    uint64_t generation=0, transformGeneration=0;
    bool admitted=false;
};
inline bool staticLinkSnapshotCurrent(const StaticLinkSnapshot& s) {
    return s.admitted && scene_get_generation()==s.generation
        && scene_get_transform_generation()==s.transformGeneration;
}
inline bool staticLinkSnapshotCapture(const CSceneObject& source,
        uint64_t generation, uint64_t transformGeneration, StaticLinkSnapshot& out) {
    out.admitted=false;
    if (!source.parentId || scene_get_generation()!=generation
        || scene_get_transform_generation()!=transformGeneration) return false;
    const uint32_t ids[2]={source.localId,source.parentId};
    // Both records are copied under the SAME registry shared lock. No graphics
    // or callback runs under that lock.
    if(scene_get_objects_batch(ids,2,out.objects,2)!=2) return false;
    if(memcmp(&source,&out.objects[0],sizeof(source))!=0
        || !staticLinkPbrFields(out.objects[0],out.objects[1])) return false;
    out.generation=generation;out.transformGeneration=transformGeneration;
    out.admitted=true;
    if(!staticLinkSnapshotCurrent(out)){out.admitted=false;return false;}
    return true;
}
