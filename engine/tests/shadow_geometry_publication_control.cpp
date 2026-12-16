#include "../draw_builder.h"
#include "../shadow_source_packet.h"
#include <cassert>
#include <cstdint>
#include <cstdio>
#include <cstring>

// Links the production DLL; registry writers and the publication epoch are real
// exported entrypoints. No Vulkan device or application source is involved.
int main() {
    const uint64_t initial=engine_shadow_geometry_generation_native();
    ShadowSourcePacket cached{};
    cached.sceneGeneration=11; cached.transformGeneration=12;
    cached.poseGeneration=13; cached.resourceRevision=14;
    cached.geometryRevision=initial;
    cached.objectReach=128; cached.avatarReach=128;
    cached.missing=1; // fixed camera/scene, roof asset absent at first build
    auto stillCurrent=[&] {
        return cached.current(11,12,13,14,
            engine_shadow_geometry_generation_native(),128,128);
    };
    assert(stillCurrent());
    DBMeshEntry mesh{};
    mesh.uuid[0]=0xA1; mesh.uuid[15]=0x42;
    mesh.high.vb=101; mesh.high.ib=102;
    mesh.high.indexCount=36; mesh.high.numFaces=1;
    mesh.high.faceStarts[0]=0; mesh.high.faceCounts[0]=36;
    engine_register_mesh(&mesh);
    const uint64_t ready=engine_shadow_geometry_generation_native();
    assert(ready>initial && !stillCurrent());
    cached.geometryRevision=ready; cached.missing=0;
    assert(stillCurrent());
    mesh.high.vb=201; mesh.high.ib=202; // LOD/buffer replacement
    engine_register_mesh(&mesh);
    const uint64_t replaced=engine_shadow_geometry_generation_native();
    assert(replaced>ready && !stillCurrent());
    cached.geometryRevision=replaced;
    engine_unregister_mesh(mesh.uuid);
    const uint64_t removed=engine_shadow_geometry_generation_native();
    assert(removed>replaced && !stillCurrent());
    cached.geometryRevision=removed;
    assert(stillCurrent());

    uint8_t sculpt[16]{}; sculpt[0]=7;
    engine_register_sculpt(sculpt,0,301,302,12);
    const uint64_t sculptReady=engine_shadow_geometry_generation_native();
    assert(sculptReady>removed);
    engine_register_sculpt(sculpt,0,301,302,12);
    assert(engine_shadow_geometry_generation_native()==sculptReady);
    engine_register_sculpt(sculpt,0,401,402,12);
    assert(engine_shadow_geometry_generation_native()>sculptReady);

    uint8_t volume[sizeof(CVolumeParams)]{}; volume[0]=3;
    uint32_t starts[1]={0}, counts[1]={12};
    engine_register_volume(volume,501,502,12,1,starts,counts);
    const uint64_t volumeReady=engine_shadow_geometry_generation_native();
    engine_register_volume(volume,501,502,12,1,starts,counts);
    assert(engine_shadow_geometry_generation_native()==volumeReady);
    engine_register_volume(volume,601,602,12,1,starts,counts);
    assert(engine_shadow_geometry_generation_native()>volumeReady);
    engine_clear_volume_registry();
    assert(engine_shadow_geometry_generation_native()>volumeReady);

    std::puts("production DLL geometry publication missing->ready->replace->remove PASS");
}
