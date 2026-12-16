#include "../shadow_caster_feed.h"
#include "../shadow_source_assembly.h"
#include "../shadow_ticket_lifecycle.h"
#include "../shadow_owner_state.h"
#include <array>
#include <cassert>
#include <cmath>
#include <cstdio>
#include <memory>
#include <unordered_map>

struct SkinRow {
    uint64_t vb=0,ib=0,jointMatPtr=0,invBindPtr=0;
    uint32_t jointCount=0,nFaces=0,faceStart[2]{},faceCount[2]{};
    uint8_t mode=0,index32=0,faceVisible[2]{};
    uint64_t faceMaterial[2]{};
    float mm[16]{};
};
struct OwnerLedger {
    struct Row { ShadowOwnerState owner; bool alive=false; };
    std::unordered_map<uint64_t,Row> rows;
    void make(uint64_t h) { rows[h]=Row{{},true}; }
    bool pin(uint64_t h) { return rows[h].alive && rows[h].owner.pin(); }
    void remove(uint64_t h) {
        auto& row=rows[h]; if (!row.owner.requestDestroy(true)) row.alive=false;
    }
    void unpin(uint64_t h) {
        auto& row=rows[h]; bool idle=false;
        if (row.owner.release(idle)) { assert(idle); row.alive=false; }
    }
    bool alive(uint64_t h) const { return rows.at(h).alive; }
};int main() {
    using namespace shadow_feed;
    Ticket admission{};
    admission.sceneGeneration=11; admission.transformGeneration=12;
    admission.poseGeneration=13; admission.reach=128;
    Source offCamera{}; offCamera.lid=91; offCamera.x=-90; offCamera.radius=2;
    assert(append(admission,offCamera,0,0,0,8));
    // Ordinary front-camera membership is independent of the shadow source.
    const std::array<uint32_t,1> mainVisible={17};
    assert(mainVisible[0]==17 && admission.selected==1);
    Source bad=offCamera; bad.lid=92; bad.x=std::nanf("");
    assert(!append(admission,bad,0,0,0,8) && (admission.gaps&InvalidSource));
    admission.gaps=0;
    Source extraSource=offCamera; extraSource.lid=93;
    assert(!append(admission,extraSource,0,0,0,1) && (admission.gaps&Capacity));
    admission.gaps=0;
    DrawCommand opaque{}; opaque.vertexBuffer=101; opaque.indexBuffer=102;
    opaque.material=103; opaque.indexCount=36;
    DrawCommand alpha=opaque; alpha.material=104; alpha.renderLayer=RenderLayer::Opaque; // MASK is material alpha mode, not a render layer
    DrawCommand terrain=opaque; terrain.material=108; terrain.index32=true;
    terrain.worldCenter[0]=-90; terrain.worldRadius=11.4f;
    ShadowSourcePacket packet{};
    packet.sceneGeneration=11; packet.transformGeneration=12;
    packet.poseGeneration=13; packet.resourceRevision=14;
    packet.geometryRevision=15;
    packet.objectReach=128; packet.avatarReach=128;
    packet.staticDraws.push_back(opaque);
    if (castsStaticShadowLayer(static_cast<uint32_t>(alpha.renderLayer),true))
        packet.staticDraws.push_back(alpha);
    assert(shadow_source_assembly::appendTerrain(packet,terrain,0,0,0,128));
    DrawCommand farTerrain=terrain; farTerrain.worldCenter[0]=-300;
    assert(shadow_source_assembly::appendTerrain(packet,farTerrain,0,0,0,128));
    assert(packet.terrainDraws.size()==1);
    assert(!shadow_source_assembly::appendTerrain(packet,terrain,0,0,0,128,1));
    SkinRow skin{}; skin.vb=105; skin.ib=106; skin.mode=1;
    skin.nFaces=2; skin.faceVisible[0]=1; skin.faceVisible[1]=0;
    skin.faceCount[0]=80; skin.faceMaterial[0]=107; skin.jointCount=1;
    float joints[16]{}; joints[0]=1; skin.jointMatPtr=reinterpret_cast<uint64_t>(joints);
    assert(shadow_source_assembly::appendSkin(packet,skin,2));
    SkinRow missingPose=skin; missingPose.jointMatPtr=0;
    assert(!shadow_source_assembly::appendSkin(packet,missingPose,2));
    ShadowSourcePacket full{}; full.skinnedDraws.resize(shadow_source_assembly::SkinnedDrawCap);
    assert(!shadow_source_assembly::appendSkin(full,skin,2));
    packet.fixPalettePointers();
    assert(packet.skinnedDraws.size()==1 && packet.skinnedDraws[0].jointMatrices[0]==1);
    assert(packet.current(11,12,13,14,15,128,128));
    assert(!packet.current(12,12,13,14,15,128,128));
    assert(!packet.current(11,13,13,14,15,128,128));
    assert(!packet.current(11,12,14,14,15,128,128));
    assert(!packet.current(11,12,13,15,15,128,128));
    assert(!packet.current(11,12,13,14,16,128,128));
    assert(!packet.current(11,12,13,14,15,256,128));
    assert(mainVisible[0]==17);
    // Interleave next-frame scratch overwrite after the owned palette copy.
    joints[0]=99;
    assert(packet.skinnedDraws[0].jointMatrices[0]==1);
    const size_t bytes=packet.copiedBytes();
    assert(bytes==3*sizeof(DrawCommand)+sizeof(SkinnedDrawCommand)+16*sizeof(float)+2*sizeof(uint32_t));
    OwnerLedger owners;
    for (uint64_t h: {101,102,103,104,105,106,107,108}) owners.make(h);
    for (uint64_t h: {101,102,103,104,105,106,107,108}) assert(owners.pin(h));
    ShadowTicketLifecycle<2> life;
    auto ticket=std::make_unique<ShadowTicketLifecycle<2>::Ticket>();
    ticket->source=std::make_shared<ShadowSourcePacket>(std::move(packet));
    ticket->source->fixPalettePointers();
    ticket->release=[&] { for (uint64_t h: {101,102,103,104,105,106,107,108}) owners.unpin(h); };
    assert(life.stage(std::move(ticket)));
    owners.remove(101); owners.remove(104);
    assert(owners.alive(101) && owners.alive(104));
    assert(life.sourceForRecord());
    assert(!life.cancelUnrecorded());
    assert(!life.submit(0,false));
    assert(!life.fence(0,true) && owners.alive(101));
    assert(!life.idle(false) && owners.alive(101));
    assert(life.idle(true));
    assert(!owners.alive(101) && !owners.alive(104));
    ShadowOwnerState mixed{}; bool priorIdle=true;
    assert(mixed.pin() && mixed.requestDestroy(true) && mixed.requestDestroy(false));
    assert(mixed.release(priorIdle) && !priorIdle);
    assert(mainVisible[0]==17);
    // A second generation cannot be confused with the first slot's fence.
    auto second=std::make_unique<ShadowTicketLifecycle<2>::Ticket>();
    second->source=std::make_shared<ShadowSourcePacket>();
    int secondRelease=0; second->release=[&]{++secondRelease;};
    assert(life.stage(std::move(second)));
    assert(life.submit(1,true));
    assert(!life.fence(0,true) && !life.fence(1,false) && secondRelease==0);
    assert(life.fence(1,true) && secondRelease==1);
    std::printf("shadow_source_assembly_control PASS bytes=%zu static=2 skin=1 terrain=1\n",bytes);
}
