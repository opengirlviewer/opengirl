#pragma once
#include "renderer_c_api.h"
#include "scene_object_manager.h"
#include <array>
#include <vector>

/* Rung 3b. PIN_RENDER: stage/config/delta/commit/debug entry points and all
 * handle access. PIN_SEQ(lod-dispatch): descending unsigned UUID input to the
 * stable (refine-before-coarsen, distance) sort; one ordered STM append in Haskell.
 * FREE: evict_stage_fold.h consumes and returns POD snapshots, with no locks.
 * No job_parallel_for, scene resolution, or worker-thread handle access here. */
using EvictUuid = std::array<uint8_t,16>; // == MeshKey unsigned BE Word64 pair order
struct EvictConfig {
    float near_high, min_radius;
    uint32_t max_level, budget;
    uint64_t cooldown;
    uint32_t self_every, repromote_budget, repromote_enabled, apply_budget;
    uint32_t synth_enabled, reserved;
    uint64_t synth_cap;
};
struct EvictStageIn {
    uint64_t frame;
    float cam_x, cam_y, cam_z;
    uint32_t avatar, size_jump, reference, oracle, negctl;
};
struct EvictAct {
    EvictUuid uuid;
    int32_t level, high_count;
    uint64_t epoch;
    uint32_t inline_swap, reserved;
};
struct EvictStageOut {
    uint32_t examined, survivors, candidates, dispatched;
    uint32_t spine_n, self_n, pending_n, deferred_n;
    uint64_t ties, sort_ties, tracked;
    uint64_t span_ticks[8]; // snapshot/self/spine/admit/state/filter/sort/commit; QPC
    EvictAct acts[96];
    uint64_t scene_wait_ns, scene_hold_ns;
};
struct EvictObject {
    uint32_t lid, parent;
    EvictUuid uuid, query_uuid;
    float px, py, pz, sx, sy, sz;
    uint32_t state, has_mesh, query_has_mesh, attached, fp_member;
};
struct EvictParent { uint32_t lid, parent; };
struct EvictSpine { uint32_t lid; EvictUuid uuid; float distance, radius; };
struct EvictSurvivor {
    EvictUuid uuid;
    float distance;
    int32_t current, target, high_count;
};
struct EvictMemo { EvictUuid uuid; int32_t band; };
struct EvictSceneSnapshot {
    std::vector<SlimObj> objects;
    std::vector<EvictParent> parents;
    std::vector<uint32_t> self_live;
    /* SELFCLOSURE rung 9 (2026-09-09): the self-avatar attachment closure computed UNDER the
     * same shared_lock as a BFS over the manager's child index (each child re-validated:
     * exists && parentId == parent), sorted unique. Valid only on a recompute snapshot
     * taken with bfs=true; the fixpoint over `parents` is its byte-identical twin. */
    std::vector<uint32_t> self_bfs;
    bool self_bfs_valid = false;
    bool recompute = false;
    uint64_t lock_wait_ns = 0, lock_hold_ns = 0;
};
// PIN_RENDER: ONE scene shared_lock for serial field copy; returns UNLOCKED.
void scene_evict_snapshot(const std::vector<uint32_t>& lids,
    const std::vector<uint32_t>& self, uint32_t root, bool due,
    bool bfs, bool alsoParents, EvictSceneSnapshot& out);

extern "C" {
RENDERER_API void engine_evict_stage_configure(const EvictConfig* config);
// Query-time identity delta: called only when Haskell accepts a frustum query.
// Composes with rung 1 at the same accepted-query site; never per reconcile row.
RENDERER_API void engine_evict_stage_query(void);
RENDERER_API void engine_evict_stage_entered(const uint32_t* lids, uint32_t n);
RENDERER_API void engine_evict_stage_attach(const uint8_t* uuids, uint32_t n);
// [LOD-CHEAP-MED lane-HP 11-18] PIN_RENDER: meshes worn ONLY by over-budget avatars (16-byte raw mesh ids); n == 0 = off.
RENDERER_API void engine_evict_stage_cheap_meshes(const uint8_t* uuids, uint32_t n);
// out3 = {capRowsCum, pubs, crossThreadPubs}, relaxed atomics (any thread).
RENDERER_API void engine_evict_stage_cheap_stats(uint64_t* out3);
RENDERER_API int32_t engine_evict_stage_run(const EvictStageIn*, EvictStageOut*);
// Opt-out/reference arm only. Batch commit of the independently computed Haskell plan.
RENDERER_API int32_t engine_evict_stage_commit(EvictAct*, uint32_t,
    const EvictMemo*, uint32_t, uint64_t);
// Oracle-only borrowed immutable snapshot views. Never used on the production arm.
RENDERER_API const void* engine_evict_stage_debug(uint32_t which, uint32_t* count);
// Deterministic POD fixture through the SAME production fold; no viewer/GPU/bench.
RENDERER_API void engine_evict_stage_fixture(uint32_t sabotage, EvictStageOut*);
RENDERER_API void engine_evict_stage_cache_put(const uint8_t* uuid, const void* vertices,
    uint32_t vertex_bytes, const uint16_t* indices, uint32_t index_count,
    const MeshBuffersRange_C* ranges, uint32_t range_count, uint64_t frame, uint64_t cap);
RENDERER_API void engine_evict_stage_cache_clear(void);
}
