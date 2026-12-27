#ifdef NDEBUG
#undef NDEBUG
#endif
#include "../scene_object_manager.h"
#include "../legacy_reference_index.h"
#include "../legacy_material_runtime.h"
#include "../legacy_material.h"
#include "../collect_accum.h"
#include <cassert>
#include <iostream>
#include <limits>
#include <array>
#include <cstring>
using namespace LegacyRefs;
// Exercise the actual exported runtime, scene publication and asset reader.
// No stand-in queue or budget counter is used. Every material has a real owner.
void boundedRuntimeControls() {
    constexpr unsigned count=513;
    const auto uuid=[](uint32_t value) {
        std::array<uint8_t,16> id{};
        for(unsigned k=0;k<4;++k)id[15-k]=uint8_t(value>>(8*k));
        return id;
    };
    scene_clear();assert(scene_legacy_reference_cache(nullptr,0,1)==1);
    void* runtime=rich_material_create();assert(runtime);
    rich_material_epoch(runtime,70);
    uint64_t work[10]{};
    for(unsigned i=0;i<count;++i) {
        CSceneObject object{};object.localId=1000+i;object.pcode=9;object.rotW=1;
        object.scaleX=object.scaleY=object.scaleZ=1;object.faceCount=1;
        auto id=uuid(10000+i);auto owner=uuid(object.localId);
        std::memcpy(object.fullId,owner.data(),16);
        std::memcpy(object.faceData[0].materialID,id.data(),16);
        scene_insert(&object);
    }
    const auto submit=[&](unsigned i,uint64_t epoch,uint32_t normal) {
        auto id=uuid(10000+i);auto n=uuid(normal);auto spec=uuid(24000+i);
        LegacyMaterialC material{};
        std::memcpy(material.normal,n.data(),16);std::memcpy(material.specular,spec.data(),16);
        material.transform[2]=material.transform[3]=material.transform[7]=material.transform[8]=1;
        return rich_material_submit(runtime,epoch,id.data(),&material,1);
    };
    const auto hasMaps=[&](unsigned i,uint32_t expectedNormal) {
        uint32_t lid=1000+i,totalTex=0,totalMat=0;uint16_t tc=0,mc=0,lc=0;
        uint8_t tex[16*96]{},mats[16*32]{};
        scene_referenced_asset_uuids_legacy(&lid,1,tex,96,&tc,mats,32,&mc,&totalTex,&totalMat,&lc);
        assert(lc==0||lc==2);
        if(lc) {
            assert(tc>=2);auto n=uuid(expectedNormal);auto spec=uuid(24000+i);
            assert(std::memcmp(tex+(tc-2)*16,n.data(),16)==0);
            assert(std::memcmp(tex+(tc-1)*16,spec.data(),16)==0);
        }
        return lc==2;
    };
    for(unsigned i=0;i<count;++i)assert(submit(i,70,23000+i)==1);
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(hasMaps(i,23000+i)==(i<512));
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(hasMaps(i,23000+i));

    // Old publications retire at most 512 per frame. New-epoch publication
    // waits until ALL old definitions are gone and shares the same budget.
    rich_material_epoch(runtime,71);
    assert(submit(0,70,60000)==0);
    assert(submit(512,71,60001)==1);
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(hasMaps(i,23000+i)==(i==512));
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(hasMaps(i,i==512?60001:23000+i)==(i==512));

    // A native refusal is contained; it permanently closes producer admission
    // and retires rendered definitions in later bounded pumps, without a throw.
    for(unsigned i=0;i<count;++i)assert(submit(i,71,23000+i)==1);
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(hasMaps(i,23000+i));
    assert(rich_material_pump(runtime,std::numeric_limits<float>::quiet_NaN(),0,0,8,work)==0);
    assert(submit(0,71,60002)==0);
    rich_material_epoch(runtime,72);assert(submit(0,72,60002)==0);
    uint64_t serial=0;uint8_t candidates[1600]{};
    assert(rich_material_requests(runtime,72,&serial,candidates,100)==UINT32_MAX);
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(hasMaps(i,23000+i)==(i==512));
    assert(rich_material_pump(runtime,0,0,0,8,work)==1);
    for(unsigned i=0;i<count;++i)assert(!hasMaps(i,23000+i));
    assert(rich_material_pump(runtime,std::numeric_limits<float>::quiet_NaN(),0,0,8,work)==1);
    rich_material_stop(runtime);rich_material_destroy(runtime);scene_clear();
}

int main() {
    scene_clear();
    CSceneObject object{};object.localId=21;object.fullId[15]=21;object.pcode=9;
    object.scaleX=object.scaleY=object.scaleZ=1;object.rotW=1;
    object.faceCount=2;object.faceData[0].materialID[15]=7;object.faceData[1].materialID[15]=7;
    scene_insert(&object);
    Object row{21,21,0,0,0,0,1,1,1};
    OldRow oracle{21,21,0,std::sqrt(3.f)/2.f};
    const void* out=nullptr;uint64_t stats[10]{};
    auto run=[&](const Object* rows,uint32_t n,uint32_t flags) {
        auto count=scene_legacy_reference_advance(rows,n,nullptr,0,0,0,0,8,&oracle,1,flags|1,&out,stats);
        assert(count!=UINT32_MAX);assert(stats[6]==0);return count;
    };
    auto n=run(&row,1,2);assert(n==1 && stats[2]==1);
    auto result=static_cast<const Delta*>(out);assert(result[0].id[15]==7 && result[0].present);
    n=run(nullptr,0,0);assert(n==0 && stats[0]==0 && stats[1]==0 && stats[2]==0 && stats[3]==0);
    // Actual production insert journal: same LID, different face UUID.
    object.faceData[1].materialID[15]=8;scene_insert(&object);
    n=run(nullptr,0,0);assert(n==1 && stats[2]==1);
    result=static_cast<const Delta*>(out);assert(result[0].id[15]==8 && result[0].present);
    // Irrelevant sound update dirties content but not material priorities.
    scene_update_sound_gain(object.fullId,.2f);
    n=run(nullptr,0,0);assert(n==0 && stats[2]==1 && stats[3]==0);
    // Ring overflow must resync current TE bytes, never silently advance stale.
    for(uint32_t i=0;i<32770;++i)scene_update_sound_gain(object.fullId,float(i%10)/10);
    object.faceCount=1;object.faceData[0].materialID[15]=9;scene_insert(&object);
    n=run(nullptr,0,0);assert(n==3 && stats[2]==1);
    // Scene clear epoch: the old Haskell snapshot can still contain a now-missing
    // native object; both the old full reader and the incremental reader omit it.
    scene_clear();n=run(nullptr,0,0);assert(n==1);
    result=static_cast<const Delta*>(out);assert(result[0].id[15]==9 && !result[0].present);
    // Reused local ID after clear/new epoch and explicit new-lane reset.
    scene_insert(&object);n=run(nullptr,0,0);assert(n==1 && static_cast<const Delta*>(out)[0].present);
    n=run(&row,1,2);assert(n==1 && stats[6]==0);

    // RICH2 production geometry acquisition: no Haskell rows. Terse movement,
    // content replacement, clear and known-key removal must all be visible.
    scene_clear();scene_legacy_reference_cache(nullptr,0,1);
    object.posX=10;object.faceCount=1;object.faceData[0].materialID[15]=9;scene_insert(&object);
    auto native=[&](){auto count=scene_legacy_reference_native(0,0,0,8,&out,stats);
        assert(count!=UINT32_MAX);return count;};
    native();uint8_t candidate[1600]{};
    assert(scene_legacy_reference_candidates(candidate,100)==1 && candidate[15]==9);
    CacheUpdate cache{};cache.id[15]=9;cache.normal[15]=23;cache.specular[15]=24;cache.flags=1|4|16|32;
    scene_legacy_reference_cache(&cache,1,0);
    assert(native()==2);
    float oldDistance=static_cast<const Delta*>(out)[0].distance;
    scene_update_terse(21,20,0,0,0,0,0,0,0,0,1,0,0,0);
    assert(native()==2 && static_cast<const Delta*>(out)[0].distance>oldDistance);
    assert(native()==0 && stats[0]==0 && stats[1]==0 && stats[2]==0);
    // Real scene acquisition, not an injected Index POD: NaN scale removes
    // this row's material demand and finite replacement restores it.
    object.scaleX=std::numeric_limits<float>::quiet_NaN();scene_insert(&object);
    assert(native()==2);
    for(uint32_t i=0;i<2;++i)assert(!static_cast<const Delta*>(out)[i].present);
    object.scaleX=1;scene_insert(&object);assert(native()==2);
    scene_remove(21);assert(native()==2);
    scene_insert(&object);assert(native()==2);
    for(uint32_t i=0;i<32770;++i)scene_update_sound_gain(object.fullId,float(i%10)/10);
    native();assert(stats[8]==1);
    scene_clear();assert(native()==2);

    // The transport/runtime boundary rejects old epochs and copies definitions.
    // These CPU calls use no renderer/device creation or Vulkan allocation.
    scene_insert(&object);
    void* runtime=rich_material_create();assert(runtime);
    rich_material_epoch(runtime,7);
    LegacyMaterialC authored{};authored.normal[15]=23;authored.specular[15]=24;
    authored.transform[2]=authored.transform[3]=authored.transform[7]=authored.transform[8]=1;
    uint8_t material[16]{};material[15]=9;
    assert(rich_material_submit(runtime,6,material,&authored,1)==0);
    assert(rich_material_submit(runtime,7,material,&authored,1)==1);
    authored.normal[15]=99; // queued POD must not borrow the producer's buffer
    assert(rich_material_pump(runtime,0,0,0,8,stats)==1);
    uint32_t lid=21,totalTex=0,totalMat=0;uint16_t tc=0,mc=0,lc=0;
    uint8_t tex[16*96]{},mats[16*32]{};
    scene_referenced_asset_uuids_legacy(&lid,1,tex,96,&tc,mats,32,&mc,&totalTex,&totalMat,&lc);
    assert(lc==2 && tex[(tc-2)*16+15]==23 && tex[(tc-1)*16+15]==24);

    // Authored maps reach the native request set even when ordinary sighted-distance
    // collection is disabled (sightedDistOn=0). For a STRUCTURE prim they arrive via the
    // map-only lane (COLLECT_LANE_MAPONLY), not the scene-wide TEX lane: RICH2 MAT4
    // (OPENGIRL_MAP_SEEN_ONLY, default on) requests a structure map only while its object
    // is in frustum, by unioning (in-frustum set AND map-only) at the swap. Distance and
    // size priority still cover every map. Run with OPENGIRL_MAP_SEEN_ONLY=0 and the
    // TEX==0 assert below must fail: that is this block's NEG.
    CollectRow cr{};cr.lid=21;cr.wx=10;cr.sx=cr.sy=cr.sz=1;cr.pcode=9;
    uint8_t emptyPool[16]{};uint32_t collectStats[8]{},contribN=0;
    CollectContrib contributions[8]{};
    collect_reset();collect_set_camera(0,0,0);
    collect_fold(&cr,1,emptyPool,0,nullptr,0,0,1,contributions,8,&contribN,collectStats);
    assert(collect_export_count(COLLECT_LANE_TEX)==0);
    assert(collect_export_count(COLLECT_LANE_DIST)==2);
    assert(collect_export_count(COLLECT_LANE_SIZE)==2);
    uint8_t requested[32]{};float values[2]{};
    // Set exports carry no order: check membership, not position.
    assert(collect_export(COLLECT_LANE_MAPONLY,requested,nullptr,nullptr,2)==2);
    assert((requested[15]==23 && requested[31]==24) || (requested[15]==24 && requested[31]==23));
    assert(collect_export(COLLECT_LANE_DIST,requested,values,nullptr,2)==2);
    assert(values[0]>0 && values[0]==values[1]);
    // AVATAR case: an avatar's maps stay in the scene-wide TEX lane unconditionally
    // (off-screen avatars are drawn on purpose) and also join the avatar texture lane.
    CollectRow av=cr;av.pcode=47;
    collect_reset();collect_set_camera(0,0,0);
    collect_fold(&av,1,emptyPool,0,nullptr,0,0,1,contributions,8,&contribN,collectStats);
    assert(collect_export_count(COLLECT_LANE_TEX)==2);
    assert(collect_export_count(COLLECT_LANE_AVTEX)==2);
    assert(collect_export(COLLECT_LANE_TEX,requested,nullptr,nullptr,2)==2);
    assert((requested[15]==23 && requested[31]==24) || (requested[15]==24 && requested[31]==23));
    rich_material_epoch(runtime,8);
    assert(rich_material_submit(runtime,7,material,&authored,1)==0);
    assert(rich_material_pump(runtime,0,0,0,8,stats)==1);
    scene_referenced_asset_uuids_legacy(&lid,1,tex,96,&tc,mats,32,&mc,&totalTex,&totalMat,&lc);
    assert(lc==0);
    collect_reset();
    collect_fold(&cr,1,emptyPool,0,nullptr,0,0,0,nullptr,0,&contribN,collectStats);
    assert(collect_export_count(COLLECT_LANE_TEX)==0);
    assert(collect_export_count(COLLECT_LANE_MAPONLY)==0); // no stale material after epoch retirement
    uint64_t serial=0;
    auto first=rich_material_requests(runtime,8,&serial,candidate,100);
    assert(first==1 && candidate[15]==9);
    // Unchanged candidates remain available after an empty GET/worker completion.
    assert(rich_material_requests(runtime,8,&serial,candidate,100)==1);
    rich_material_stop(runtime);
    assert(rich_material_submit(runtime,8,material,&authored,1)==0);
    rich_material_destroy(runtime);scene_clear();
    // The existing native PBR table must request all authored extension maps,
    // rather than silently truncating the POD feed after the five core slots.
    collect_clear_materials();collect_reset();
    uint8_t pbrId[16]{};pbrId[0]=1;pbrId[15]=100;
    uint8_t pbrMaps[160]{};
    for(unsigned k=0;k<10;++k){pbrMaps[k*16]=1;pbrMaps[k*16+15]=uint8_t(40+k);}
    collect_set_material_v2(pbrId,pbrMaps);
    cr={};cr.lid=21;cr.matCnt=1;cr.sx=cr.sy=cr.sz=1;cr.wx=10;
    collect_fold(&cr,1,pbrId,1,nullptr,0,0,0,nullptr,0,&contribN,collectStats);
    assert(collect_export_count(COLLECT_LANE_TEX)==10);
    assert(collect_export_count(COLLECT_LANE_DIST)==11); // material UUID + ten maps
    assert(collect_export_count(COLLECT_LANE_SIZE)==10);
    collect_clear_materials();collect_reset();
    boundedRuntimeControls();
    std::cout<<"RICH2 native journal/terse/remove/overflow/epoch/POD/retry/NaN/budget512/refusal-latch controls PASS\n";
}
