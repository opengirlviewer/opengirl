#pragma once
#include <cstdint>

// ---------------------------------------------------------------------------
// R47 Stage-1 instrument (2026-08-18, _STAGINGPOOL_PREREG_2026-08-18.md):
// splits c_mesh_buffers_create_from_asset's cost into
//   decode / mutex-wait / atlas-suballoc / staging-alloc / map+copy
// so the arrival-burst tail's per-mesh vkAllocateMemory is PROVEN to be the mass
// (MESHCREATE §1.1 already argues it from size-independence; this confirms it
// directly and separates the render thread's OWN alloc time from mutex-wait) and
// so the Fix-B staging pool is MEASURABLE (alloc collapses to ~0 on pool hits).
//
// PIN class: FREE. POD in/out, render-thread, inert below the witness threshold.
// Thread-local: each thread tallies its own create; the render-thread drain's
// creates are what the tail frames are made of. Reset at the top of
// mesh_buffers_create_from_asset_impl, read at its bottom.
// ---------------------------------------------------------------------------
struct MeshCreateProfile {
    double decodeMs;      // decode_asset_to_cpu
    double mutexWaitMs;   // g_engineResourceMutex acquire (summed over the create's buffer creates;
                          // since 2026-12-13 this includes Renderer_CreateSkinnedBuffer[Packed],
                          // the rigged create's VB, which was untimed and sat in "other" before)
    double suballocMs;    // atlasSuballocate
    double allocMs;       // staging acquire (tryCreateVkBuffer on a MISS; ~0 on a HIT)
    double mapCopyMs;     // vkMapMemory + memcpy + vkUnmapMemory
    int    allocCalls;    // fresh vkAllocateMemory paid this create (pool MISS)
    int    poolHits;      // staging acquires served from the pool this create
    uint32_t bytes;       // largest single staged buffer this create (for the witness line)
    void reset() {
        decodeMs = mutexWaitMs = suballocMs = allocMs = mapCopyMs = 0.0;
        allocCalls = poolHits = 0; bytes = 0;
    }
};

extern thread_local MeshCreateProfile g_meshCreateProfile;

// QPC-based millisecond clock (single definition in resource_manager.cpp so the
// Windows header stays out of this file). Cheap (~40 ns); the create path it
// brackets is 0.9-143 ms, so overhead is < 0.005 %.
double mcpNowMs();
