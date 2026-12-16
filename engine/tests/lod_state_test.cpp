// PIN_RENDER fixture: no renderer initialization, Vulkan device, or viewer leg.
// A process-local dummy handle exercises the actual exported state/splice API.
#include "mesh_cache.h"
#include <cstdio>
#include <cstdlib>

static void check(bool ok,const char* what) {
    if(!ok) { std::fprintf(stderr,"FAIL: %s\n",what); std::exit(1); }
}
int main() {
    MeshBuffersC_S h{};
    h.refcount=1; h.tier_state=0; h.promote_epoch=17;
    uint8_t u[16]={0x80,0xff,0x01};
    mesh_register_uuid(u,&h);
    mesh_lod_seed(&h,3);
    MeshLodState s{};
    check(mesh_lod_snapshot(&s,1)==1 && s.level==0 && s.high_count==3,"load seed / snapshot");
    mesh_lod_memo(u,1); mesh_lod_inflight(u);
    check(h.lod_band_memo==1 && h.lod_inflight==1,"memo / dispatch");
    mesh_lod_outcome(u,0,1);
    mesh_lod_snapshot(&s,1);
    check(!s.inflight && s.reserved[0] && s.swap_frame==0,"frame-zero retry stamp");
    mesh_lod_inflight(u); mesh_lod_outcome(u,100,2);
    check(h.lod_locked && !h.lod_inflight && h.lod_swap_frame==100,"incompatible outcome");
    MeshBuffersRange_C range{0,3};
    check(mesh_buffers_swap_active_lod_level(&h,1,2,3,&range,1,1)==0,"splice");
    check(h.lod_level==1 && h.vertex_buffer==1 && h.index_buffer==2,"level travels with slot");
    mesh_lod_clear_all();
    check(h.lod_level==-1 && h.lod_band_memo==-1 && !h.lod_locked && !h.lod_inflight,"explicit clear");
    check(h.lod_swap_frame==100 && h.lod_swap_valid,"dead clear preserves stamp");
    delete[] h.submesh_ranges;
    std::puts("[RUNG3A-STATE] PASS seed=1 memo=1 inflight=1 retryFrame0=1 incompatible=1 splice=1 clear=1");
}
