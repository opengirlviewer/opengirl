/* mesh_lod_staging.cpp — Async LOD-swap worker->render STAGING QUEUE (2026-06-24).
 *
 * Clones the C3 g_mesh_staging_* design (mesh_cache.cpp:1539+) for the async LOD
 * pipeline (_ASYNC_LOD_DESIGN.md). The forkIO LOD worker decodes a single LOD off
 * the render thread into an engine-owned CpuMesh* and pushes the (uuid, mesh, gen,
 * level, highCount, epoch, status) item here; the render thread drains and applies
 * one item per call via c_lod_staging_apply, which does ALL CpuMesh ownership in C++
 * (BLOCKER H2/H3 — Haskell NEVER frees a CpuMesh).
 *
 * CRASH-SAFETY BOUNDARY (NON-NEGOTIABLE, from the spec):
 *   - push/_drain/_clear/_depth take ONLY the LEAF g_lod_staging_mutex (mirrors
 *     g_mesh_staging_mutex). It is taken ALONE, never nested with another mutex, so
 *     no lock-ordering cycle is introduced.
 *   - _apply runs RENDER-THREAD ONLY (it re-resolves the handle, re-checks the
 *     epoch gate, creates GPU buffers, splices, and frees the CpuMesh). It takes
 *     g_live_mesh_mutex (transitively, via mesh_lookup_by_uuid_impl) but NOT the
 *     staging mutex — the worker hands the CpuMesh* to the render thread at DRAIN.
 *
 * OWNERSHIP CONTRACT:
 *   - _push takes ownership of the CpuMesh* IFF it returns nonzero (accepted). On a
 *     cap reject (returns 0) the worker keeps the SAME ptr and re-pushes after a
 *     threadDelay (mirrors pushLoop). status<0 / mesh==nullptr items (disk/decode
 *     fail) are accepted (mesh==nullptr is a no-op CpuMesh) so lodInFlightRef clears.
 *   - _drain MOVES the CpuMesh* out to the render thread; the queued node is popped.
 *   - _apply CONSUMES the drained CpuMesh* (deletes it on every path via
 *     lod_upload_and_swap, or directly when the item carries no mesh / is gated out).
 *   - _clear iterates the QUEUED nodes and `delete`s every CpuMesh (GAP4 — else the
 *     leak just moves to the C++ heap), then empties the deque.
 *
 * BYTE CAP (GAP4): g_lod_staging_bytes tracks the estimated heap footprint of every
 * CpuMesh currently held by the QUEUED nodes (push +, pop/clear -). _push rejects
 * when it would exceed the cap (~512MB default, env OPENGIRL_LOD_STAGE_BYTES_MB).
 * The render thread drains promptly, so this is a safety wall, not a steady state.
 */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decode.h"     // CpuMesh, lod_upload_and_swap
#include "mesh_cache.h"      // MeshBuffersC_S, mesh_lookup_by_uuid_impl,
                             //   mesh_buffers_promote_epoch_impl, MeshTierState_C
#include "renderer_c_api.h"  // LodStagedItem POD (the drain hand-back layout)

#include <cstdint>
#include <cstdlib>           // std::getenv / std::strtoul
#include <cstring>           // std::memcpy
#include <deque>
#include <mutex>

namespace {

/* The staged item — engine-internal node. The CpuMesh* is engine-owned from the
 * moment _push accepts it until _apply (or _clear) deletes it. mesh==nullptr is a
 * VALID node: a disk/decode-fail job still pushes (status carries why) so the
 * Haskell lodInFlightRef[mid] clears (BLOCKER GAP1) — apply just stamps + drops. */
struct LodStagedNode {
    uint8_t   uuid[16];
    CpuMesh*  mesh;       /* engine-owned; nullable (disk/decode-fail item) */
    uint32_t  gen;        /* mcGeneration at dispatch (clear-mesh-cache cancels stale) */
    int32_t   level;      /* target LOD level 0=high..3=lowest (carried for telemetry) */
    uint32_t  highCount;  /* expected HIGH submesh count captured at dispatch (GAP6 cross-check) */
    uint32_t  epoch;      /* handle promote_epoch captured at dispatch (BLOCKER H1) */
    int32_t   status;     /* worker decode status: 0=ok / 1=retry / 2=incompatible */
    uint64_t  bytes;      /* estimated CpuMesh heap footprint (for the byte cap) */
};

std::mutex                 g_lod_staging_mutex;   /* LEAF — taken ALONE */
std::deque<LodStagedNode>  g_lod_staging;         /* QUEUED (not yet drained) */

/* Live estimated footprint of the QUEUED CpuMesh objects. Incremented at push,
 * decremented at pop (drain) AND at clear. The render thread owns drained meshes
 * (untracked here — they live <1 frame before apply frees them), so unlike the
 * C3 mesh-staging byte counter this drops at pop, giving a tight queue-only bound. */
uint64_t g_lod_staging_bytes = 0;   /* guarded by g_lod_staging_mutex */

constexpr uint32_t LOD_STAGING_CAP_DEPTH = 512u;   /* hard depth cap (GAP4) */

uint64_t lod_staging_cap_bytes() {
    static const uint64_t v = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_LOD_STAGE_BYTES_MB");
        if (e) {
            char* end = nullptr;
            unsigned long mb = std::strtoul(e, &end, 10);
            if (end && *end == '\0') return static_cast<uint64_t>(mb) * 1024ull * 1024ull; /* 0 => no cap */
        }
        return 512ull * 1024ull * 1024ull;  /* default 512 MB (GAP4 — bound the C++ heap) */
    }();
    return v;
}

/* Estimated heap footprint of a decoded CpuMesh (the vertex/index/range vectors —
 * the dominant cost; the skin-marshalling vectors are tiny). nullptr => 0. */
uint64_t lod_cpu_mesh_bytes(const CpuMesh* m) {
    if (!m) return 0u;
    uint64_t b = 0;
    b += static_cast<uint64_t>(m->staticVerts.size()) * sizeof(PBRVertex);        /* 52 */
    b += static_cast<uint64_t>(m->rigVerts.size())    * sizeof(SkinnedPBRVertex); /* 84 */
    b += static_cast<uint64_t>(m->idx.size())         * sizeof(uint16_t);
    b += static_cast<uint64_t>(m->ranges.size())      * sizeof(MeshBuffersRange_C);
    b += static_cast<uint64_t>(m->rangeBase.size())   * sizeof(uint32_t);           /* [SPLIT65536] 0 unless split */
    return b;
}

} /* anonymous namespace */

/* ============================================================================
 *  Engine-internal impls (called by the extern "C" wrappers in renderer_c_api.cpp).
 * ============================================================================ */

/* Push one staged item. Takes ownership of `mesh` (engine-frees it later) IFF this
 * returns 1. Returns 0 on cap reject (the worker keeps the ptr + re-pushes). */
uint8_t lod_staging_push_impl(const uint8_t* uuid, CpuMesh* mesh, uint32_t gen,
                              int32_t level, uint32_t highCount, uint32_t epoch,
                              int32_t status) {
    const uint64_t bytes = lod_cpu_mesh_bytes(mesh);
    const uint64_t cap_bytes = lod_staging_cap_bytes();
    std::lock_guard<std::mutex> lock(g_lod_staging_mutex);
    /* Depth cap (hard) + byte cap (GAP4). On reject the worker pauses + retries with
     * the SAME ptr — it does NOT free or re-decode. Note: a nullptr-mesh fail item is
     * 0 bytes, so it is never byte-cap-rejected (it MUST land so lodInFlightRef clears,
     * BLOCKER GAP1) — only the depth cap can reject it, and the render thread drains
     * far faster than 512 items accumulate. */
    if (g_lod_staging.size() >= LOD_STAGING_CAP_DEPTH) return 0u;
    if (cap_bytes > 0 && bytes > 0 && g_lod_staging_bytes + bytes > cap_bytes) return 0u;

    LodStagedNode node;
    std::memcpy(node.uuid, uuid, 16);
    node.mesh      = mesh;     /* ownership transfers to the engine NOW (accepted) */
    node.gen       = gen;
    node.level     = level;
    node.highCount = highCount;
    node.epoch     = epoch;
    node.status    = status;
    node.bytes     = bytes;
    g_lod_staging.push_back(std::move(node));
    g_lod_staging_bytes += bytes;
    return 1u;
}

/* Drain up to out_cap items to the render thread. MOVES each CpuMesh* into the
 * LodStagedItem hand-back; the queued node is popped (counter decremented by the
 * node's tracked bytes). The render thread MUST c_lod_staging_apply every drained
 * item (apply deletes the CpuMesh on every path). Returns the count drained. */
uint32_t lod_staging_drain_impl(uint32_t out_cap, LodStagedItem* out) {
    if (!out || out_cap == 0) return 0u;
    std::lock_guard<std::mutex> lock(g_lod_staging_mutex);
    uint32_t n = 0;
    while (n < out_cap && !g_lod_staging.empty()) {
        LodStagedNode& node = g_lod_staging.front();
        std::memcpy(out[n].uuid, node.uuid, 16);
        out[n].mesh      = node.mesh;       /* render thread now owns the CpuMesh* */
        out[n].gen       = node.gen;
        out[n].level     = node.level;
        out[n].highCount = node.highCount;
        out[n].epoch     = node.epoch;
        out[n].status    = node.status;
        if (g_lod_staging_bytes >= node.bytes) g_lod_staging_bytes -= node.bytes;
        else                                   g_lod_staging_bytes = 0;   /* defensive: never underflow */
        g_lod_staging.pop_front();
        ++n;
    }
    return n;
}

/* Apply ONE drained item on the RENDER THREAD. Does ALL CpuMesh ownership in C++
 * (BLOCKER H3): re-resolve handle by UUID -> epoch gate (BLOCKER H1) + tier gate ->
 * lod_upload_and_swap (which validates ranges vs the live handle = GAP6 and frees the
 * CpuMesh on EVERY path). On any gate-reject the CpuMesh is deleted here directly.
 *
 * *out_handle (nullable) is set to the re-resolved handle (or null) so the Haskell
 * render side can stamp lodSwapFrameRef[mid] on every outcome (GAP3). gen is the
 * dispatch-time mcGeneration; the Haskell drain pre-filters stale-gen items, but we
 * accept any gen here (the epoch gate is the real safety) and never touch a freed
 * handle (lookup returns the CURRENT registration or null).
 *
 * Return codes (mirror lod_upload_and_swap + the gate rejects):
 *   0 = swapped; 1 = retry (atlas-capacity, active tier transition, or a worker decode-retry status);
 *   2 = incompatible (worker decode-incompat, OR range/structure mismatch);
 *   3 = dropped (handle gone / epoch mismatch / released / no mesh) — terminal,
 *       NOT a retry: the captured state is stale, re-decoding the SAME job would
 *       reproduce the same drop. */
int32_t lod_staging_apply_impl(const LodStagedItem* item, MeshBuffersHandle_C* out_handle) {
    if (out_handle) *out_handle = nullptr;
    if (!item) return 3;

    CpuMesh* m = static_cast<CpuMesh*>(item->mesh);   /* engine-owned (drained); deleted on EVERY path below */

    /* Worker-side decode failure: no mesh to splice. Free any (there should be none)
     * + report the worker's status so the render side re-engages cooldown (GAP3) and,
     * for status==1, may re-dispatch later. status<0 is treated as drop. */
    if (!m || item->status != 0) {
        if (m) delete m;       /* defensive: a fail item should carry mesh==nullptr */
        if (item->status == 1) return 1;          /* worker retry  */
        if (item->status == 2) return 2;          /* worker incompatible */
        return 3;                                  /* status<0 / no-mesh ok => drop */
    }

    /* Re-resolve the handle on the render thread (the job carried only the UUID, never
     * a borrowed pointer — a free between dispatch and apply just makes this null). */
    MeshBuffersC_S* h = mesh_lookup_by_uuid_impl(item->uuid);
    if (out_handle) *out_handle = h;   /* MeshBuffersHandle_C == MeshBuffersC_S* */
    if (!h) { delete m; return 3; }   /* handle gone => drop (terminal) */

    /* EPOCH GATE (BLOCKER H1/GAP2): the captured epoch must still match the live
     * handle's. A free-then-recreate-same-UUID handle has a fresh (greater) epoch; a
     * mid-flight promote bumped it. Either way the captured decode is stale -> drop. */
    if (mesh_buffers_promote_epoch_impl(h) != static_cast<uint64_t>(item->epoch)) {
        delete m;
        return 3;
    }

    /* TIER GATE: never replace buffers while a tier copy owns their raw atlas
     * locations. Demote does not bump promote_epoch, so the epoch gate alone
     * allowed an LOD swap to retire/recycle the source before a bailed frame
     * re-recorded its deferred copy. Retry after the transition finalizes. */
    const uint32_t tier = mesh_buffers_get_tier_impl(h);
    if (tier == MESH_TIER_RELEASED) { delete m; return 3; }
    if (tier != MESH_TIER_HOT) { delete m; return 1; }

    /* LODFIX (b) 2026-09-25: DEGENERATE-LOD GUARD. Never coarsen a mesh away from HIGH onto a
     * LOD carrying under 1 % of HIGH's indices. Bake-on-mesh bodies and hands ship 10-triangle
     * placeholder MEDIUM/LOW/LOWEST LODs (a 69,150-tri hand -> 10 tris); swapping to one erases
     * the part (the owner's "skin and hands missing", memo _OPUS55_LANED_CRUMPLED_2026-09-24.md
     * section 4.8). Returned as 2 = incompatible, so mesh_lod_outcome locks the mesh at HIGH and
     * the reconciler never re-dispatches it. A real LOD chain (a decimated synth copy, an artist
     * MEDIUM at a few % and up) is untouched. Default ON; opt-out OPENGIRL_LOD_DEGENERATE_GUARD=0. */
    {
        static const bool s_guard = [](){
            const char* e = og_getenv("OPENGIRL_LOD_DEGENERATE_GUARD");
            return !(e && e[0] == '0');
        }();
        if (s_guard && item->level > 0 && h->lod_level == 0 && h->index_count > 0 &&
            static_cast<uint64_t>(m->idx.size()) * 100u < static_cast<uint64_t>(h->index_count)) {
            static uint64_t s_guarded = 0;
            if ((++s_guarded & (s_guarded - 1)) == 0)   /* powers of two: 1, 2, 4, ... */
                std::printf("[LOD-DEGENERATE-GUARD] kept HIGH (n=%llu) level=%d newIdx=%zu highIdx=%u\n",
                            (unsigned long long)s_guarded, item->level, m->idx.size(), h->index_count);
            delete m;
            return 2;
        }
    }

    /* Splice. lod_upload_and_swap re-validates m->ranges vs the LIVE h->submesh_count
     * (GAP6) AND vs the job-captured highCount, creates the GPU buffers, splices, and
     * ALWAYS deletes m. Its return (0/1/2) is our return. */
    const int32_t rc = lod_upload_and_swap(h, m, item->highCount, item->level);
    if (rc == 0 && item->level > 0) lod_cheapmed_note_swap();   /* [LOD-CHEAP-MED] applied level > 0 swaps */
    return rc;
}

/* Clear the QUEUED items, `delete`ing every CpuMesh (GAP4 — else the heap leaks).
 * Drained-but-not-yet-applied meshes are NOT touched here (the render thread owns
 * them and applies/frees them this frame); the dispatch-gen bump + the apply epoch
 * gate make any in-flight worker push that lands after this harmless. */
void lod_staging_clear_impl(void) {
    std::lock_guard<std::mutex> lock(g_lod_staging_mutex);
    for (LodStagedNode& node : g_lod_staging) {
        delete node.mesh;   /* delete nullptr is a no-op */
        node.mesh = nullptr;
    }
    g_lod_staging.clear();
    g_lod_staging_bytes = 0;
}

uint32_t lod_staging_depth_impl(void) {
    std::lock_guard<std::mutex> lock(g_lod_staging_mutex);
    return static_cast<uint32_t>(g_lod_staging.size());
}

uint64_t lod_staging_bytes_impl(void) {
    std::lock_guard<std::mutex> lock(g_lod_staging_mutex);
    return g_lod_staging_bytes;
}
