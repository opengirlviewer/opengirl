#include "scene_object_manager.h"
#include <cstdio>
#include <cstring>
#include <set>

static CSceneObject object(uint32_t lid, uint32_t parent, uint8_t pcode=9) {
    CSceneObject o{}; o.localId=lid; o.parentId=parent; o.pcode=pcode;
    o.fullId[14]=static_cast<uint8_t>(lid>>8);o.fullId[15]=static_cast<uint8_t>(lid);
    o.rotW=1; o.scaleX=o.scaleY=o.scaleZ=1; return o;
}
int main() {
    scene_clear();
    auto standing=object(100,0,47), seated=object(200,900,47), seat=object(900,0);
    auto link=object(101,100),child=object(102,101),child2=object(201,200),orphan=object(301,300);
    child.hasMeshID=child2.hasMeshID=orphan.hasMeshID=1;
    child.meshID[15]=1;child2.meshID[15]=2;orphan.meshID[15]=3;
    child.texIdCount=2;child.textureIDs[0][15]=7;child.textureIDs[1][15]=8;
    for (const auto* p:{&standing,&seated,&seat,&link,&child,&child2,&orphan}) scene_insert(p);
    CSceneObject av[4]{}; CAvatarWaitPart parts[4]{}; uint32_t na=0,np=0;
    auto check=[&] {
        const auto errors=scene_avatar_wait_snapshot(av,4,parts,4,&na,&np);
        std::set<uint32_t> roots;for(unsigned i=0;i<na;++i)roots.insert(av[i].localId);
        bool payload=false;for(unsigned i=0;i<np;++i)if(parts[i].meshId[15]==1)
            payload=parts[i].avatarLid==100 && parts[i].texIdCount==2 && parts[i].textureIDs[1][15]==8;
        return errors==0 && roots==std::set<uint32_t>{100,200} && np==2 && payload;
    };
    if (!check()) return 1;
    // The old parentId==0-only enumerator must fail the population comparator.
    const auto oldN=scene_get_avatars(av,4);
    if(oldN==2) return 2;
    // Count-only/capped reads must report true required sizes without overwrite.
    uint32_t aCap=0,pCap=0;
    if(scene_avatar_wait_snapshot(nullptr,0,nullptr,0,&aCap,&pCap) || aCap!=2 || pCap!=2) return 3;
    // Reparent invalidates the ownership truth without any render/camera event.
    link.parentId=200;scene_insert(&link);
    scene_avatar_wait_snapshot(av,4,parts,4,&na,&np);
    for(unsigned i=0;i<np;++i) if(parts[i].avatarLid!=200) return 4;
    // ANIMESH (lane D re-gate 2026-10-04): a part under an attachment root marked by the animesh fix
    // (SCENE_ANIMESH_SCULPT_BIT on a non-sculpt) is flagged animeshHidden; an unmarked root and a real
    // SCULPT carrying the same bit (the bit is inert on sculpts) are not.
    auto wearer=object(400,0,47), petRoot=object(401,400), petMesh=object(402,401);
    auto ownRoot=object(403,400), ownMesh=object(404,403), sculptRoot=object(405,400), sculptMesh=object(406,405);
    petRoot.sculptType=static_cast<uint8_t>(SCENE_ANIMESH_SCULPT_BIT);
    sculptRoot.isSculpt=1; sculptRoot.sculptType=static_cast<uint8_t>(SCENE_ANIMESH_SCULPT_BIT | 1u);
    petMesh.hasMeshID=ownMesh.hasMeshID=sculptMesh.hasMeshID=1;
    petMesh.meshID[15]=4; ownMesh.meshID[15]=5; sculptMesh.meshID[15]=6;
    for (const auto* p:{&wearer,&petRoot,&petMesh,&ownRoot,&ownMesh,&sculptRoot,&sculptMesh}) scene_insert(p);
    CSceneObject av2[8]{}; CAvatarWaitPart parts2[8]{}; uint32_t na2=0,np2=0;
    scene_avatar_wait_snapshot(av2,8,parts2,8,&na2,&np2);
    int pet=-1, own=-1, sculpt=-1;
    for(unsigned i=0;i<np2;++i){
        if(parts2[i].avatarLid!=400) continue;
        if(parts2[i].meshId[15]==4) pet=parts2[i].animeshHidden;
        if(parts2[i].meshId[15]==5) own=parts2[i].animeshHidden;
        if(parts2[i].meshId[15]==6) sculpt=parts2[i].animeshHidden;
    }
    if(pet!=1 || own!=0 || sculpt!=0) { std::printf("ANIMESH case FAIL pet=%d own=%d sculpt=%d\n",pet,own,sculpt); return 5; }
    std::puts("AVWAIT snapshot PASS: seated + nested ownership + payload + count-only + reparent; old-root-filter NEGCTL fires; "
              "animesh-hidden root flagged, unmarked root and marked sculpt not");
    return 0;
}
