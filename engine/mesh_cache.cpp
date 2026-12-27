/* mesh_cache.cpp — Off-heap mesh buffer storage implementation (Variant B).
 *
 * See mesh_cache.h for design rationale. This file implements:
 *   - C-side allocation of MeshBuffersC + deep-copy of inputs
 *   - Atomic refcount for MeshBuffers + shared SkinInfoC
 *   - FIF-deferred GPU-buffer destroy queue (mirrors Session-17 Option E
 *     material-destroy queue in resource_manager.cpp:499-561)
 *   - LOD-select logic (ports Haskell selectLODBuffers from MeshCache.hs:127)
 *
 * Scope: Stage 1 of session-22 Variant B week-1 plan. Build-only gate.
 */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "mesh_cache.h"
#include "host_atlas.h"     // HOST_ATLAS_PATH_* enum (Session-42 TAM Warm-tier S2)
#include "renderer_api.h"   // Renderer_DestroyBuffer (engine C++ API)
#include "renderer_types.h" // C2: TexUUID/TexUUIDHasher (generic 16B wrapper; already
                            //     transitive via renderer_api.h -> renderer_types.h —
                            //     this is harmless IWYU hygiene, include guard no-ops it)

#include <chrono>   // wall-clock carve cooldown (pass-call rate is fps-coupled)
#include <cstdio>
#include <cstring>
#include <cstdlib>   // COMMIT-2 follow-up: std::getenv/strtoul for env-tunable tier budgets
#include <mutex>
#include <vector>
#include <atomic>
#include <algorithm>      // atlas compaction: partial_sort of highest-offset candidates
#include <unordered_set>  // atlas compaction: live-handle registry
#include <unordered_map>  // C2 cache-migration: g_mesh_by_uuid (UUID -> handle map)
#include <deque>          // C3 cache-migration: g_mesh_staging (worker->render queue)
#include <limits>         // atlas carve budget: LLONG_MAX sentinel for the "off" arm
#include <cstddef>        // offsetof (Step-2 completion POD layout assertions)
#include <type_traits>    // nothrow move proof for authoritative requeue
#include <cmath>          // [M1-PF lane M 10-03] std::isfinite / std::sqrt (promote rank + witness)

/* COMMIT-2: device-atlas promote-RESERVE hit counter, DEFINED with external
 * linkage in resource_manager.cpp (incremented when a promote alloc fell through
 * to the reserve region). Declared here at GLOBAL scope — NOT inside the
 * anonymous namespace below, or it would acquire internal linkage and fail to
 * resolve to the cross-TU definition. Read only by the [TAM-WARM-TIER] line. */
extern std::atomic<uint64_t> g_tier_reserve_hits;

/* Stage-4 freed-buffer FIX (2026-06-21): forward decl of the scene-graph remove (defined
 * extern "C" in renderer_api.cpp; also declared in renderer_c_api.h, included transitively
 * via mesh_cache.h — this explicit decl keeps the call site self-documenting + robust to
 * include reordering). Called at the two retire chokepoints below to strip any committed
 * SkinnedMesh still naming the buffer handle being freed this frame. */
extern "C" uint32_t engine_scene_remove_skinned_by_buffer(BufferHandle_C old_vb,
                                                          BufferHandle_C old_ib,
                                                          uint32_t* outAvatars,
                                                          uint32_t maxAvatars);
/* Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling (defined extern "C" in
 * renderer_api.cpp; also in renderer_c_api.h). Called at the three generic-release chokepoints
 * below (warm-release + per-frame tier-finalize drain + TP force-finalize) to strip any
 * committed non-rigged object still naming a buffer handle freed this frame. NOT called at the
 * LOD swap (rigged-only per runLODReconcile residentLodRef — a non-rigged hook there erases 0). */
extern "C" uint32_t engine_scene_remove_nonrigged_by_buffer(BufferHandle_C old_vb,
                                                            BufferHandle_C old_ib,
                                                            uint32_t* outLids,
                                                            uint32_t maxLids);

namespace {

/* INDEPENDENT RING (classified 2026-07-29), not the frame clock: a deferred-destroy
 * delay that must be STRICTLY GREATER than the deepest in-flight frame. Was the literal
 * 3 with the "+1 over MAX_FRAMES_IN_FLIGHT" relationship living only in this comment —
 * so a 2->3 frame-clock bump would have left it EQUAL to the clock, margin silently gone.
 * Now DERIVED, and the inequality is a compile error instead of a comment.
 * (The old cross-reference to texture_manager.cpp:130 has drifted — that line is
 * unrelated code today. vb_manager.h is the live peer.) Phase 2 a2-1 fix-candidate per
 * session_43_phase1c_cohort_findings.md (100% fifBoundary signature). */
constexpr uint32_t MESH_CACHE_FRAMES_IN_FLIGHT = (uint32_t)kDeferredDestroyRing;
static_assert(MESH_CACHE_FRAMES_IN_FLIGHT > (uint32_t)kEngineFramesInFlight,
              "deferred-destroy ring must outlive the deepest in-flight frame");

struct PendingMeshBufferDestroy {
    BufferHandle_C handle;
    uint64_t not_before_frame_idx;
};

std::mutex                              g_destroy_queue_mutex;
std::vector<PendingMeshBufferDestroy>   g_pending_destroys;
std::atomic<uint64_t>                   g_destroy_frame_idx{0};

/* Dirty-set Stage 4 (eviction delta) accumulator: the raw 16-byte UUIDs of meshes
 * whose GPU buffers were retired by a WARM RELEASE (the one gen-uncovered free site;
 * the LOD swap is now gen-covered, the UMA demote frees nothing). The render thread
 * drains this each frame and folds the affected LIDs into evictDelta so the draw cache
 * misses on a release frame (re-emits the affected objects' draws). Pushed only at
 * mesh_buffers_release_impl (render-thread adjacent) and drained/cleared by the render
 * thread — a dedicated leaf mutex guards the brief multi-context window within a frame
 * (Haskell ref-drops + tier-finalize releases). Declared here (TexUUID is available via
 * renderer_types.h); the push helper is defined after toMeshUUID below. */
std::mutex                              g_buffer_swapped_mutex;
std::vector<TexUUID>                    g_buffer_swapped_uuids;

/* Stage-4 freed-buffer FIX (2026-06-21) accumulator: the avatar LIDs whose committed
 * SkinnedMesh records were just erased by engine_scene_remove_skinned_by_buffer at a
 * retire chokepoint (LOD swap / warm release). The render thread drains these each frame
 * (mesh_cache_drain_skinned_redispatch) and folds them into evictDelta so an erased
 * in-visible avatar re-dispatches its skinned draws fresh. Same leaf-mutex discipline as
 * the buffer-swapped accumulator above (its own mutex — taken alone, no lock-ordering edge).
 * Pushed at the two retire sites (render-thread adjacent), drained/cleared by render. */
std::mutex                              g_skinned_redispatch_mutex;
std::vector<uint32_t>                   g_skinned_redispatch_avatars;

/* Stage-4 freed-buffer FIX (2026-06-21) NON-RIGGED accumulator: the object LIDs whose committed
 * non-rigged records were erased by engine_scene_remove_nonrigged_by_buffer at a generic-release
 * chokepoint. Drained each frame (mesh_cache_drain_nonrigged_redispatch) and folded into
 * evictDelta. Own leaf mutex (taken alone, no lock-ordering edge). Mirrors the skinned accumulator. */
std::mutex                              g_nonrigged_redispatch_mutex;
std::vector<uint32_t>                   g_nonrigged_redispatch_lids;

/* Session-43 Phase 1b a2 PRIMARY discriminators: drain-delta histogram +
 * FIF-boundary signature. Bucketed [0-2, 3-4, 5-8, 9+] frames; expected modal
 * bucket=0-2 (=MESH_CACHE_FRAMES_IN_FLIGHT). g_fif_boundary_slot_reuses fires
 * when drain_delta == MESH_CACHE_FRAMES_IN_FLIGHT exactly — captures the
 * 2-vs-3 cliff signature flagged in AgentName main's a2 findings (peer
 * subsystems use 3 = +1 safety margin). Non-zero indicates current 2-defer is
 * just-at-boundary; bumping to 3 expected to push these to bucket 3-4. */
std::atomic<uint64_t>                   g_drain_delta_bucket_0_2{0};
std::atomic<uint64_t>                   g_drain_delta_bucket_3_4{0};
std::atomic<uint64_t>                   g_drain_delta_bucket_5_8{0};
std::atomic<uint64_t>                   g_drain_delta_bucket_9_plus{0};
std::atomic<uint64_t>                   g_fif_boundary_slot_reuses{0};

/* ---- Session-42 TAM Warm-tier state (S2) ---------------------------------
 *
 * Per-frame demote/promote budgets keep DMA-copy spike bounded on cold-load
 * (per design memo §5c + §7 risk #2). Tunable via constants here; revisit at
 * S4 cohort if telemetry shows starvation or oversaturation. */
// Defaults raised 2026-06-07 (8/4 -> 16/32) after the live TestVenue gate: the async
// rework (commit-1) removed the per-batch vkQueueWaitIdle, so the budget's only
// cost is per-frame copy bandwidth, not a full-queue stall. At the old 4-promote
// budget a camera rest->turn queued ~250 re-promotes (pendingP=251), starving the
// drain and (via the optimistic-CEReady draw) blacking the screen. promote=32
// drained the backlog (pendingP 251->0) live + yeuph-validated "much, much
// better". Env OPENGIRL_TIER_{DEMOTE,PROMOTE}_BUDGET still overrides per-machine.
// 2026-06-09 (residency iteration cycle 3): demote 16 -> 64. At a loaded TestVenue
// crowd under sustained eviction pressure the demote queue backed up to 3,246
// entries at 16/frame (~2 FPS = 32/s drain vs faster enqueue) -> the atlas
// could not shed -> 8.2k atlas-full rejections. Live-validated at 64: backlog
// 3,246 -> 0, rejections collapsed to 354, complete% 98. Env still overrides.
constexpr uint32_t TAM_DEFAULT_DEMOTE_BUDGET_PER_FRAME  = 64u;
constexpr uint32_t TAM_DEFAULT_PROMOTE_BUDGET_PER_FRAME = 32u;

/* COMMIT-2 LIVE-GATE follow-up (2026-06-07): the TestVenue movement gate showed
 * promoteStarved is dominated by the per-frame BUDGET backlog (pending − budget
 * every drain, pendingP~251), NOT atlas-full starvation (reserveHits=0 @ 73%
 * VRAM). Now that commit-1 made the tier copies ASYNC (no vkQueueWaitIdle), the
 * budget can rise — its only cost now is per-frame copy bandwidth / cmd-buffer
 * volume, not a full-queue stall. Make the per-frame budgets env-tunable so the
 * live gate can sweep without a rebuild. Env UNSET => the prior constexpr default
 * => behavior-preserving. Cached once (a running process's env can't change, so
 * a relaunch is required to re-read; caching avoids a getenv per drain). */
inline uint32_t tam_demote_budget() {
    static uint32_t cached = 0u;
    if (cached == 0u) {
        cached = TAM_DEFAULT_DEMOTE_BUDGET_PER_FRAME;
        if (const char* e = og_getenv("OPENGIRL_TIER_DEMOTE_BUDGET")) {
            char* end = nullptr; unsigned long v = std::strtoul(e, &end, 10);
            if (end != e && v > 0u) cached = static_cast<uint32_t>(v);
        }
        std::fprintf(stdout, "[TAM-BUDGET] demote_budget=%u\n", cached);
        std::fflush(stdout);
    }
    return cached;
}
inline uint32_t tam_promote_budget() {
    static uint32_t cached = 0u;
    if (cached == 0u) {
        cached = TAM_DEFAULT_PROMOTE_BUDGET_PER_FRAME;
        if (const char* e = og_getenv("OPENGIRL_TIER_PROMOTE_BUDGET")) {
            char* end = nullptr; unsigned long v = std::strtoul(e, &end, 10);
            if (end != e && v > 0u) cached = static_cast<uint32_t>(v);
        }
        std::fprintf(stdout, "[TAM-BUDGET] promote_budget=%u\n", cached);
        std::fflush(stdout);
    }
    return cached;
}

/* [M1-PF lane M 10-03] RE-ENTRY PROMOTE FIX: switches + constants. The mechanism, the measurements
 * and the ordering argument sit with its state, after g_tier_drain_call_count below. All DEFAULT-ON;
 * each env var is an opt-OUT (=0 / =false). OPENGIRL_PROMOTE_PF_NEGCTL=1 turns all three off = the
 * pre-fix drain exactly (the A/B control arm). Cached once (a running process's env cannot change). */
static bool pf_env_off(const char* name) {
    const char* e = og_getenv(name);
    return e && (std::strcmp(e, "0") == 0 || std::strcmp(e, "false") == 0);
}
static bool pf_negctl() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_PROMOTE_PF_NEGCTL");
                               return e != nullptr && std::strcmp(e, "1") == 0; }();
    return v;
}
/* (J) join-free tier budget. Applies to every time-bounded pass (demotes too): it is an accounting fix. */
static bool pf_join_free_on() {
    static const bool v = !pf_negctl() && !pf_env_off("OPENGIRL_TIER_JOINFREE");
    return v;
}
/* (B) backlog-scaled promote count budget. */
static bool pf_backlog_on() {
    static const bool v = !pf_negctl() && !pf_env_off("OPENGIRL_PROMOTE_BACKLOG");
    return v;
}
/* (A) avatar-coherent, nearest-first promote order. */
static bool pf_avatar_order_on() {
    static const bool v = !pf_negctl() && !pf_env_off("OPENGIRL_PROMOTE_AVATAR");
    return v;
}
constexpr uint32_t PF_BACKLOG_DIV       = 8u;    /* budget = backlog / 8: a backlog clears in ~8 passes if the clock allows */
constexpr uint32_t PF_BUDGET_CAP        = 256u;  /* count ceiling; the wall clock is the real bound */
constexpr uint32_t PF_GROUP_EXTEND      = 64u;   /* take up to this far past the budget to finish the boundary avatar */
constexpr float    PF_RERANK_MOVE_M     = 4.0f;  /* camera move that makes the ranks stale */
constexpr uint32_t PF_RERANK_NEW_MIN    = 16u;   /* unranked arrivals that justify a re-rank */
constexpr uint64_t PF_RERANK_MIN_PASSES = 3u;    /* after the first rank of an episode: at most every 3 passes */
constexpr uint64_t PF_RERANK_MAX_PASSES = 16u;   /* ...and at least every 16 while arrivals are unranked */

/* Engine memory-architecture path. Set once at engine init by
 * mesh_cache_set_warm_tier_path_impl from ResourceManager. 0 = uninitialized,
 * 1 = UMA_UNIFIED, 2 = DISCRETE_SEPARATE (matches HostAtlasPath_t). */
std::atomic<uint32_t> g_warm_tier_path{0u};

struct PendingTierTransition {
    MeshBuffersC_S* h;          /* retained for the queue lifetime */
    uint8_t attempts = 0;       /* warm-tier async rework: promote retry count (bounded by
                                 * TAM_PROMOTE_RETRY_CAP) so a permanently-over-budget atlas
                                 * cannot grow g_pending_promotes past the >100000 WARN. */
    /* [M1-PF lane M 10-03] promote RANK (avatar-coherent order). ORDERING DATA ONLY: no state-machine
     * meaning; it travels with the entry through defer (front) and retry (back). rank_d2 = squared
     * distance camera -> the nearest owner's top root (+inf = no owner found / not ranked yet),
     * rank_group = that owner's avatar LID (rank_avatar=1) or top-root LID, rank_seen = a rank pass
     * has looked at this entry. Defaults = unranked; NEGCTL never sets them. */
    float    rank_d2 = std::numeric_limits<float>::infinity();
    uint32_t rank_group = 0u;
    uint8_t  rank_avatar = 0u;
    uint8_t  rank_seen = 0u;
};

std::mutex                              g_tier_queue_mutex;
std::vector<PendingTierTransition>      g_pending_demotes;
std::vector<PendingTierTransition>      g_pending_promotes;
std::atomic<uint64_t>                   g_demote_completed_total{0};
std::atomic<uint64_t>                   g_promote_completed_total{0};
/* BACKLOG WITNESS (2026-08-01). Transitions pulled off the queue but NOT attempted
 * because the pass's wall-clock budget was spent — re-queued at the front, retain
 * and IN_TRANSIT intact. Distinct from *_starved_total, which means "attempted and
 * refused by the allocator". This is the number the falsifier watches: if it climbs
 * unbounded while demoteDone/promoteDone flatten, the budget is starving the tier
 * machine and OPENGIRL_ATLAS_CONSOLIDATE_MS must go up — the enforcement stays. */
std::atomic<uint64_t>                   g_tier_deferred_total{0};
std::atomic<uint64_t>                   g_demote_starved_total{0};   /* enqueued but starved by budget */
std::atomic<uint64_t>                   g_promote_starved_total{0};
std::atomic<uint64_t>                   g_tier_drain_call_count{0};

/* ---- [M1-PF lane M 10-03] RE-ENTRY PROMOTE FIX -------------------------------------------------
 *
 * MEASURED (lane M p06 re-entry repro on BoxName, dsRF1 vs dsRB1; _LANEM_M1_DRAWNSET section 13-14):
 * the camera parks ~3,100 frames away from avatar c5624a34, then jumps onto it. Its parts trickle back
 * over ~80-110 frames under VQUANT (F) against ~50-80 on master (B): F keeps more meshes WARM, and the
 * warm->hot PROMOTE queue drains slowly. In dsRF1 the queue peaks at 1,112 and drains at ~7 promotes
 * per frame against a nominal 32. Three causes, all in this drain:
 *   1. THE ENGINE-THREAD JOIN IS CHARGED TO THE TIER BUDGET. Renderer_TierProcessTransitions opens with
 *      callerMutationBarrier(). When the drain is the frame's first caller-mutation site, that JOINS the
 *      in-flight engine-thread job ([ENGTHR-BARRIER] first=Renderer_TierProcessTransitions waitMs
 *      0-19 ms). The deadline clock started before the join, so after transition 0 the 3 ms pass
 *      budget was gone and everything else deferred: 45 of ~78 passes in dsRF1's window ran ONE
 *      transition ([ATLAS-TRIGGER] tierDefer=31, pendP falling by exactly 1 per pass). An un-joined
 *      transition costs ~30-70 us (dsRB1: 96 transitions in 2.94 ms).
 *   2. 32 promotes per PASS, and the pass runs every 2nd render frame (the drain rides
 *      runMeshEvictionPolicy, OpenGirl.hs `frameCount mod 2 == 0`): a 16/frame ceiling at best.
 *   3. FIFO in request order. The kept-touch pass (StampKept.hs) requests every WARM frustum mesh in
 *      ASCENDING UUID order, so one avatar's parts are scattered through the whole queue; at the jump
 *      ~780 entries requested on the approach were ahead of the avatar's.
 *
 * THE FIX (per-frame path only, `timeBounded`; the TP-boundary flush is never touched):
 *   (J) The drain does the barrier itself, just before transition 0 (the same point of the frame where
 *       transition 0 paid it, so no engine overlap is lost) and keeps the join, and this pass's rank,
 *       OUT of the transition budget. The transitions still get exactly the pass budget.
 *   (B) While the backlog exceeds the base, the promote count budget is clamp(backlog / 8, base, 256),
 *       still under the (now honest) wall-clock bound. Deferred entries keep going to the front.
 *   (A) While the backlog exceeds the base budget, pending promotes are RANKED by their scene owner
 *       (scene_mesh_owner_rank: the nearest owning object's top-root distance to the camera; group =
 *       the avatar on its parent chain, else the top root). The queue is stable-sorted by (distance,
 *       group): nearest avatar first, its parts contiguous, FIFO inside a group. The take runs up to 64
 *       past the budget to finish the avatar group at the boundary. Re-rank on episode start; on a
 *       >= 4 m camera move or >= 16 unranked arrivals (>= 3 passes apart); or every 16 passes while
 *       arrivals are unranked.
 *
 * ORDERING / UAF: re-ordering the PENDING queue changes no per-handle state. Each entry is a retained
 * IN_TRANSIT handle present at most once (the WARM->IN_TRANSIT CAS). Kept exactly: demotes before
 * promotes in the batch, never-attempted entries back to the FRONT, retries to the BACK, finalize
 * staged and then committed post-submit and FIF-gated, the queue retain released exactly once. The rank
 * reads only handles the queue retains (uuid is immutable once registered) and the scene store under ITS
 * shared_lock, with g_tier_queue_mutex RELEASED (no nesting, no new lock order).
 * PIN_RENDER: everything below runs on hs-render (the drain's thread) and is plain render-thread state.
 * Witness: [TAM-PROMOTE-PF] per pass in a backlog episode, [TAM-PROMOTE-PF-SUM] at the [TAM-WARM-TIER]
 * cadence, [TAM-BUDGET] promote_pf once. (This block sits in the file's anonymous namespace; the
 * externally-linked setter, mesh_cache_set_promote_rank_fn_impl, is defined outside it, by
 * mesh_cache_get_pending_promote_count_impl.) */
static MeshPromoteRankFn g_pf_rank_fn = nullptr;

struct PfPassStats {
    bool      episode = false;      /* backlog > base budget this pass: the witness line prints */
    uint32_t  backlog = 0u, base = 0u, budget = 0u, taken = 0u, extended = 0u;
    uint32_t  stagedP = 0u;
    bool      ranked = false;
    long long rankUs = 0;           /* kept out of the transition budget (bounded, rare) */
    long long joinUs = -1;          /* -1 = not hoisted (NEGCTL / JOINFREE off / no transition) */
    long long tierUs = 0;           /* the transition loop itself */
    uint32_t  rankedN = 0u;         /* pending entries with an owner after this pass's ordering */
    float     headD2 = std::numeric_limits<float>::infinity();
    std::vector<uint32_t> stagedAvGroups;
};
static uint64_t g_pf_episode_passes    = 0u;
static uint64_t g_pf_episodes_total    = 0u;
static bool     g_pf_ranked_in_episode = false;
static uint64_t g_pf_last_rank_call    = 0u;
static float    g_pf_rank_cam[3]       = {0.0f, 0.0f, 0.0f};
static uint64_t g_pf_ranks_total       = 0u;
static double   g_pf_rank_ms_total     = 0.0;
static double   g_pf_join_ms_total     = 0.0;
static uint64_t g_pf_av_grp_done_total = 0u;
static uint32_t g_pf_budget_max        = 0u;

/* The camera in the scene store's frame. Engine(-y,z,-x) -> SL(-z,-x,y): the convention the store's own
 * camera probe uses (scene_object_manager.cpp cameraProbeLocked). Renderer_GetCamera reads the caller-
 * side frame camera on this thread; false when there is no engine or no finite camera. */
static bool pf_camera_sl(float out[3]) {
    float view[16], proj[16];
    float pos[3] = {std::numeric_limits<float>::quiet_NaN(), std::numeric_limits<float>::quiet_NaN(),
                    std::numeric_limits<float>::quiet_NaN()};
    Renderer_GetCamera(view, proj, pos);
    if (!std::isfinite(pos[0]) || !std::isfinite(pos[1]) || !std::isfinite(pos[2])) return false;
    out[0] = -pos[2]; out[1] = -pos[0]; out[2] = pos[1];
    return true;
}

/* Before the pop: open / continue / close the backlog episode, size the promote count budget (B) and
 * rank + order the pending queue (A). Returns this pass's count budget. Takes g_tier_queue_mutex
 * itself, never across the scene query. */
static uint32_t pf_prepare_promotes(uint32_t base, uint64_t call, PfPassStats& st) {
    static bool s_cfgPrinted = false;
    if (!s_cfgPrinted) {
        s_cfgPrinted = true;
        std::fprintf(stdout, "[TAM-BUDGET] promote_pf joinfree=%d backlog=%d avatar=%d negctl=%d div=%u cap=%u "
                             "extend=%u rankFn=%d\n",
                     pf_join_free_on() ? 1 : 0, pf_backlog_on() ? 1 : 0, pf_avatar_order_on() ? 1 : 0,
                     pf_negctl() ? 1 : 0, PF_BACKLOG_DIV, PF_BUDGET_CAP, PF_GROUP_EXTEND, g_pf_rank_fn ? 1 : 0);
        std::fflush(stdout);
    }
    st.base = base;
    st.budget = base;
    const bool avOrder = pf_avatar_order_on();
    float cam[3] = {0.0f, 0.0f, 0.0f};
    bool doRank = false;
    std::vector<MeshBuffersC_S*> rh;
    std::vector<uint8_t> ru;
    {
        std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
        st.backlog = static_cast<uint32_t>(g_pending_promotes.size());
        if (st.backlog <= base) {                       /* no backlog: the old drain, untouched */
            g_pf_episode_passes = 0u;
            g_pf_ranked_in_episode = false;
            return base;
        }
        st.episode = true;
        if (g_pf_episode_passes++ == 0u) ++g_pf_episodes_total;
        if (pf_backlog_on()) {
            const uint32_t want = st.backlog / PF_BACKLOG_DIV;
            if (want > base) st.budget = (want < PF_BUDGET_CAP) ? want : PF_BUDGET_CAP;
            if (st.budget < base) st.budget = base;     /* an env base above the cap stays the base */
        }
        if (st.budget > g_pf_budget_max) g_pf_budget_max = st.budget;
        if (avOrder && g_pf_rank_fn && pf_camera_sl(cam)) {
            uint32_t fresh = 0u;
            for (const auto& e : g_pending_promotes) if (!e.rank_seen) ++fresh;
            const uint64_t since = call - g_pf_last_rank_call;
            const float dx = cam[0] - g_pf_rank_cam[0], dy = cam[1] - g_pf_rank_cam[1], dz = cam[2] - g_pf_rank_cam[2];
            const bool moved = (dx * dx + dy * dy + dz * dz) >= PF_RERANK_MOVE_M * PF_RERANK_MOVE_M;
            doRank = !g_pf_ranked_in_episode
                  || (since >= PF_RERANK_MIN_PASSES && (moved || fresh >= PF_RERANK_NEW_MIN))
                  || (since >= PF_RERANK_MAX_PASSES && fresh > 0u);
            if (doRank) {
                rh.reserve(g_pending_promotes.size());
                ru.reserve(g_pending_promotes.size() * 16u);
                for (const auto& e : g_pending_promotes) {
                    if (!e.h || !e.h->uuid_registered) continue;
                    rh.push_back(e.h);
                    ru.insert(ru.end(), e.h->uuid, e.h->uuid + 16);
                }
            }
        }
    }
    if (doRank) {
        const auto t0 = std::chrono::steady_clock::now();
        const uint32_t n = static_cast<uint32_t>(rh.size());
        std::vector<uint32_t> grp(n, 0u);
        std::vector<float>    d2(n, std::numeric_limits<float>::infinity());
        std::vector<uint8_t>  av(n, 0u);
        if (n) g_pf_rank_fn(ru.data(), n, cam, grp.data(), d2.data(), av.data());  /* scene shared_lock; queue mutex NOT held */
        std::unordered_map<const MeshBuffersC_S*, uint32_t> at;
        at.reserve(static_cast<size_t>(n) * 2u);
        for (uint32_t i = 0; i < n; ++i) at.emplace(rh[i], i);
        {
            std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
            for (auto& e : g_pending_promotes) {
                auto it = at.find(e.h);
                if (it == at.end()) {
                    if (e.h && !e.h->uuid_registered) e.rank_seen = 1u;   /* nothing to rank: not "fresh" */
                    continue;
                }
                const uint32_t i = it->second;
                const bool ok = std::isfinite(d2[i]);
                e.rank_d2     = ok ? d2[i] : std::numeric_limits<float>::infinity();
                e.rank_group  = ok ? grp[i] : 0u;
                e.rank_avatar = static_cast<uint8_t>((ok && av[i]) ? 1u : 0u);
                e.rank_seen   = 1u;
            }
        }
        st.ranked = true;
        st.rankUs = std::chrono::duration_cast<std::chrono::microseconds>(
                        std::chrono::steady_clock::now() - t0).count();
        g_pf_ranked_in_episode = true;
        g_pf_last_rank_call = call;
        g_pf_rank_cam[0] = cam[0]; g_pf_rank_cam[1] = cam[1]; g_pf_rank_cam[2] = cam[2];
        ++g_pf_ranks_total;
        g_pf_rank_ms_total += static_cast<double>(st.rankUs) / 1000.0;
    }
    if (avOrder) {
        std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
        std::stable_sort(g_pending_promotes.begin(), g_pending_promotes.end(),
                         [](const PendingTierTransition& a, const PendingTierTransition& b) {
                             if (a.rank_d2 != b.rank_d2) return a.rank_d2 < b.rank_d2;
                             return a.rank_group < b.rank_group;
                         });
        uint32_t rankedN = 0u;
        for (const auto& e : g_pending_promotes)
            if (e.rank_d2 < std::numeric_limits<float>::infinity()) ++rankedN;
        st.rankedN = rankedN;
    }
    return st.budget;
}

/* Under g_tier_queue_mutex (the drain's pop): finish the avatar group at the budget boundary (A), and
 * record the take for the witness. */
static uint32_t pf_extend_take_locked(uint32_t take, uint32_t budget, PfPassStats& st) {
    if (pf_avatar_order_on()) {
        const size_t qn = g_pending_promotes.size();
        const uint64_t lim64 = static_cast<uint64_t>(budget) + PF_GROUP_EXTEND;
        const size_t lim = (lim64 < static_cast<uint64_t>(qn)) ? static_cast<size_t>(lim64) : qn;
        while (take > 0u && static_cast<size_t>(take) < lim) {
            const PendingTierTransition& prev = g_pending_promotes[take - 1u];
            const PendingTierTransition& next = g_pending_promotes[take];
            if (!next.rank_avatar || next.rank_group != prev.rank_group) break;
            ++take;
            ++st.extended;
        }
    }
    st.taken = take;
    if (take > 0u) st.headD2 = g_pending_promotes[0].rank_d2;
    return take;
}

/* After the pass's re-queue: avatar groups completed (every pending promote of the group reached the
 * copy queue this pass) and the per-pass witness line. Avatar fields need the rank (arm=pf). */
static void pf_witness(PfPassStats& st, uint32_t deferP, uint32_t retryP) {
    if (!st.episode) return;
    uint32_t avGrp = 0u, avDone = 0u;
    if (!st.stagedAvGroups.empty()) {
        std::sort(st.stagedAvGroups.begin(), st.stagedAvGroups.end());
        st.stagedAvGroups.erase(std::unique(st.stagedAvGroups.begin(), st.stagedAvGroups.end()),
                                st.stagedAvGroups.end());
        avGrp = static_cast<uint32_t>(st.stagedAvGroups.size());
        std::unordered_set<uint32_t> still;   /* avatar groups with promotes still pending */
        {
            std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
            for (const auto& e : g_pending_promotes) if (e.rank_avatar) still.insert(e.rank_group);
        }
        for (uint32_t g : st.stagedAvGroups) if (!still.count(g)) ++avDone;
        g_pf_av_grp_done_total += avDone;
    }
    if (g_pf_episode_passes > 240u && (g_pf_episode_passes % 30u) != 0u) return;   /* a stuck backlog stays readable */
    const double headM = std::isfinite(st.headD2) ? std::sqrt(static_cast<double>(st.headD2)) : -1.0;
    std::fprintf(stdout,
        "[TAM-PROMOTE-PF] dfi=%llu call=%llu arm=%s backlog=%u base=%u budget=%u taken=%u ext=%u "
        "staged=%u defer=%u retry=%u joinMs=%.2f tierMs=%.2f rank=%d rankMs=%.2f ranked=%u headM=%.1f "
        "avGrp=%u avGrpDone=%u avGrpDoneCum=%llu\n",
        static_cast<unsigned long long>(g_destroy_frame_idx.load(std::memory_order_relaxed)),
        static_cast<unsigned long long>(g_tier_drain_call_count.load(std::memory_order_relaxed)),
        pf_negctl() ? "negctl" : "pf",
        st.backlog, st.base, st.budget, st.taken, st.extended, st.stagedP, deferP, retryP,
        st.joinUs >= 0 ? static_cast<double>(st.joinUs) / 1000.0 : -1.0,
        static_cast<double>(st.tierUs) / 1000.0,
        st.ranked ? 1 : 0, static_cast<double>(st.rankUs) / 1000.0, st.rankedN, headM,
        avGrp, avDone, static_cast<unsigned long long>(g_pf_av_grp_done_total));
    std::fflush(stdout);
}

/* At the [TAM-WARM-TIER] cadence. */
static void pf_summary(uint64_t calls) {
    std::fprintf(stdout,
        "[TAM-PROMOTE-PF-SUM] calls=%llu arm=%s episodes=%llu ranks=%llu rankMsCum=%.1f joinMsCum=%.1f "
        "budgetMax=%u avGrpDoneCum=%llu\n",
        static_cast<unsigned long long>(calls), pf_negctl() ? "negctl" : "pf",
        static_cast<unsigned long long>(g_pf_episodes_total), static_cast<unsigned long long>(g_pf_ranks_total),
        g_pf_rank_ms_total, g_pf_join_ms_total, g_pf_budget_max,
        static_cast<unsigned long long>(g_pf_av_grp_done_total));
}
/* BUG-A4-001 Option 2: monotonically-incrementing generation counter,
 * fetch_add(1) once per drain completion. Haskell-side reads via FFI and
 * xors into the visFP seed — when this generation changes, the draw-cache
 * is invalidated for ALL objects (forcing visFP recomputation that respects
 * the new tier state). O(1) per-frame instead of O(N) per-object FFI of
 * Option 1. */
std::atomic<uint64_t>                   g_tier_transition_completed_gen{0};

/* L1-i1 REFEED-GEN (2026-07-10): mesh-inventory change generation. Bumped at EVERY
 * mutation that engine_refeed_meshes_own's walk can observe: the resolved-HOT UUID set
 * (every tier_state transition into/out of HOT — the .store finalizes AND the demote/promote
 *  REQUEST-time compare_exchange sites, which is where a mesh actually leaves/enters HOT on
 *  the UMA metadata-only path and at discrete demote-request — plus the g_mesh_by_uuid
 *  register-insert / release-erase)
 * and the per-handle in-place vb/ib re-mint (LOD active-slot swap + tier-finalize drain =
 * the contentStale class at draw_builder.cpp:3993-3999). The refeed early-outs (retains the
 * registry / ready-set / prev-hot as-is, stays armed) when this is unchanged across two
 * consecutive walks (OPENGIRL_REFEED_GEN). Safety bias: over-bump = a harmless missed
 * early-out (the walk re-derives the same answer); under-bump = a stale registry, which the
 * refeed's mod-120 forced walk is the missed-bump self-heal backstop for. Written from
 * decode/tier-worker threads (create/register/release) as well as the render thread
 * (swap/finalize) => atomic, release/acquire like g_tier_transition_completed_gen. */
std::atomic<uint64_t>                   g_meshInvGen{0};

/* L1-i1 REFEED-GEN ATTRIBUTION (2026-07-10): per-site bump counters so the gen-storm
 * SOURCE is MEASURED, not guessed. One counter per bump site (MeshInvGenSite below);
 * emitted by the [REFEED-OWN] mod-120 line as bumpBySite=[idx:count ...]. Relaxed atomic
 * — bumps come from decode/tier-worker AND render threads, but a per-site counter needs
 * no ordering vs the gen it accompanies (the gen's own release fence is the walk's
 * synchronization edge). Cheap + permanent. Index legend is this enum's declaration
 * order; the getter mesh_inv_gen_site_counts_impl exposes it to the draw-builder print. */
enum MeshInvGenSite : uint32_t {
    MIG_CREATE = 0,             /* 0  mesh_buffers_create_impl — new HOT handle (pre-register)     [NARROWED: removed] */
    MIG_RELEASE_ERASE,         /* 1  mesh_buffers_release_impl — handle left g_mesh_by_uuid        [NARROWED: HOT-only] */
    MIG_LOD_SWAP,              /* 2  mesh_buffers_swap_active_lod_impl — in-place vb/ib re-mint */
    MIG_FINALIZE_DRAIN,        /* 3  drain_pending_tier_finalize — promote INTO HOT                [NARROWED: promote-only]
                                *    2026-07-30 bumpsite6: measured 22,612 in the treated soak — but this site is
                                *    already COALESCED (one bump per DRAIN CALL, not per mesh, mesh_cache.cpp
                                *    `if (anyIntoHot)`) and it is the MIRROR of the site-6 demote storm: every
                                *    ping-pong demote needs a promote back. It has no no-op shape of its own and
                                *    falls with site 6. LEFT BUMPING — a promote into HOT genuinely re-enters the
                                *    walk's tier==HOT projection. */
    MIG_TP_FINALIZE_ALL,       /* 4  force_finalize_all — TP boundary (force-walk anyway) */
    MIG_UMA_DEMOTE_REQ,        /* 5  demote_to_warm (UMA) — HOT->WARM at request                   [GUARDED: walkable-only] */
    MIG_DISCRETE_DEMOTE_REQ,   /* 6  demote_to_warm (discrete) — HOT->IN_TRANSIT at request        [GUARDED: walkable-only]
                                *    2026-07-30 bumpsite6: THE storm site — 359,131 of 408,929 bumps (88%) in the
                                *    post-club treated soak, 1.43/frame, vs a control arm at the SAME venue that
                                *    bumps 3,425 times in 1.1M frames. Root cause is NOT a no-op stamp here (each
                                *    bump follows a real HOT->IN_TRANSIT CAS): it is a never-satisfiable
                                *    contiguityStarved eviction trigger feeding a demote/promote ping-pong. Killed
                                *    at the PICK (see demote_pick_promote_grace), not by muting this bump. */
    MIG_UMA_PROMOTE_REQ,       /* 7  promote_to_hot (UMA) — WARM->HOT at request */
    MIG_REGISTER,              /* 8  mesh_register_uuid_impl — handle entered g_mesh_by_uuid
                                *    2026-07-30 bumpsite6: 14,739 in the treated soak (4% of bumps). AUDITED, NOT
                                *    CHANGED. The one no-op shape here would be an idempotent re-register (same
                                *    uuid -> SAME handle pointer, an operator[] overwrite that changes nothing the
                                *    walk projects), which a compare-before-stamp could suppress — but it does not
                                *    occur: LOD swap mutates the handle IN PLACE and needs no re-register
                                *    (MeshCache.hs meshRegisterUuid doc), so every register either inserts a new
                                *    key or replaces the pointer, both genuinely observable. Suppressing it would
                                *    also risk hiding an in-place vb/ib re-mint from the walk's contentStale
                                *    compare. FOLLOW-UP ONLY IF a re-register-same-ptr population is ever measured. */
    MIG_UMA_DEMOTE_APPLY,      /* 9  drain isUma demote — DEAD on active path (UMA req doesn't enqueue) */
    MIG_UMA_PROMOTE_APPLY,     /* 10 drain isUma promote — DEAD on active path */
    MIG_DEMOTE_REVERT_HOT,     /* 11 drain discrete demote alloc-fail — IN_TRANSIT->HOT revert */
    MIG_PROMOTE_CAP_REVERT_WARM,/* 12 drain discrete promote retry-cap — IN_TRANSIT->WARM         [NARROWED: removed] */
    MIG_SITE_COUNT
};
static std::atomic<uint64_t> g_meshInvGenBySite[MIG_SITE_COUNT];
static inline void bump_mesh_inv_gen(MeshInvGenSite site) {
    g_meshInvGenBySite[site].fetch_add(1, std::memory_order_relaxed);
    g_meshInvGen.fetch_add(1, std::memory_order_release);
}
/* REFEED-JOURNAL rung 11 (2026-09-09). Every inventory-generation bump names the uuid it is
 * about, so the refeed walk (draw_builder.cpp engine_refeed_meshes_own) can re-evaluate ONLY
 * the touched meshes instead of re-snapshotting all ~5.7k resolved meshes on every bumped
 * frame. A bump without a registered handle (or the TP finalize-all) sets the overflow flag,
 * which forces the full walk -- under-journaling is never silent. Mutex-protected vector:
 * bumps come from decode/tier workers AND the render thread. NEGCTL drops one site's entries
 * so the mod-120 full-walk oracle MUST report a mismatch (proves the comparator is live). */
static std::mutex g_invJournalMu;
static std::vector<TexUUID> g_invJournal;
static bool g_invJournalOverflow = false;
static std::atomic<uint64_t> g_invJournalPushes{0};
static uint32_t g_invJournalNegctlSite = 0xFFFFFFFFu;
constexpr size_t INV_JOURNAL_CAP = 8192;
static inline void inv_journal_push(MeshInvGenSite site, const MeshBuffersC_S* h) {
    std::lock_guard<std::mutex> lk(g_invJournalMu);
    if (!h || h->uuid_registered != 1u) { g_invJournalOverflow = true; return; }
    if ((uint32_t)site == g_invJournalNegctlSite) return;   /* NEGCTL: silently drop */
    if (g_invJournal.size() >= INV_JOURNAL_CAP) { g_invJournalOverflow = true; return; }
    TexUUID t; std::memcpy(t.data, h->uuid, 16); g_invJournal.push_back(t);
    g_invJournalPushes.fetch_add(1, std::memory_order_relaxed);
}
static inline void inv_journal_all() {
    std::lock_guard<std::mutex> lk(g_invJournalMu);
    g_invJournalOverflow = true;
}
/* bump + journal: the handle names the uuid. */
static inline void bump_mesh_inv_gen_j(MeshInvGenSite site, const MeshBuffersC_S* h) {
    inv_journal_push(site, h);
    bump_mesh_inv_gen(site);
}
/* bump without a nameable uuid: journal overflow (full walk next). */
static inline void bump_mesh_inv_gen_all(MeshInvGenSite site) {
    inv_journal_all();
    bump_mesh_inv_gen(site);
}

/* BUMP-SITE NARROWING WITNESS (2026-07-30, bumpsite6 arc) — per-site count of bumps
 * that were SUPPRESSED because the transition is provably invisible to the refeed
 * walk. Emitted next to bumpBySite on the same mod-120 [REFEED-OWN] line, so the fix's
 * effect is visible in the instrument that convicted the site (`bumpSupp=[idx:count]`).
 * Relaxed atomic, same rationale as g_meshInvGenBySite. */
static std::atomic<uint64_t> g_meshInvGenSuppressedBySite[MIG_SITE_COUNT];

/* WALKABILITY GUARD (compare-before-stamp) for the request-time DEMOTE sites.
 *
 * The refeed walk's projection is EXACTLY {uuid : uuid in g_mesh_by_uuid} filtered to
 * tier == HOT (draw_builder.cpp:5135 snapshots g_mesh_by_uuid, :5155 drops non-HOT).
 * A handle with uuid_registered != 1 has NEVER been inserted into g_mesh_by_uuid
 * (mesh_register_uuid_impl sets the flag and inserts under the same g_live_mesh_mutex
 * hold), so it cannot appear in the snapshot and its tier transition changes nothing
 * the walk can observe — bumping for it is pure over-bump.
 *
 * UNDER-BUMP SAFETY (the only dangerous direction): the flag is read WITHOUT the
 * inventory lock, so a register racing this read could make us suppress for a handle
 * that IS about to become visible. That is still safe because mesh_register_uuid_impl
 * bumps MIG_REGISTER *after* the insert — the register's own bump forces the walk that
 * observes the handle in whatever tier it then holds. At least one bump always covers
 * the transition; there is no ordering in which the walk can miss it.
 *
 * Applied to the two demote REQUEST sites only (5 = UMA, 6 = discrete). The promote
 * REQUEST site (7) has the identical shape and is deliberately left bumping this
 * increment (scope discipline — see the commit message follow-ups). */
static inline void bump_mesh_inv_gen_if_walkable(MeshInvGenSite site,
                                                 const MeshBuffersC_S* h) {
    if (!h || h->uuid_registered != 1u) {
        g_meshInvGenSuppressedBySite[site].fetch_add(1, std::memory_order_relaxed);
        return;
    }
    bump_mesh_inv_gen_j(site, h);   /* REFEED-JOURNAL: the handle names the uuid */
}

/* TAM Warm-tier telemetry log cadence: print every N drain calls. Stub for
 * S2 — real cohort wiring lands in S4 + Haskell-side counters in S3. */
constexpr uint64_t TAM_TELEMETRY_LOG_INTERVAL = 600u; /* ~10 sec @ 60 Hz */

/* ---- Warm-tier ASYNC rework (2026-06-07) ----------------------------------
 *
 * The device<->host tier copy no longer does a synchronous vkQueueWaitIdle in
 * the drain. Instead the drain (Phase 1) allocates the dst slots + enqueues the
 * vkCmdCopyBuffer descriptors (ResourceManager::_pendingTierCopies); the copy is
 * recorded into the per-frame primary command buffer (Phase 2, endFrame) and
 * rides the frame's _inFlightFences submit; the handle-swap + old-slot destroy +
 * tier_state finalize are DEFERRED (Phase 3) until the copy's frame fence has
 * passed — FIF-gated on the SAME monotonic g_destroy_frame_idx clock the destroy
 * queue uses (mesh_cache.cpp:181-191/426-463).
 *
 * Finalize records are STAGED unstamped at drain time (g_tier_finalize_unsubmitted)
 * and COMMITTED (stamped not_before = g_destroy_frame_idx + FIF, moved to
 * g_pending_tier_finalize) only AFTER the frame's vkQueueSubmit succeeds. A
 * mid-frame early-bail discards the recorded copies (cmd buffer reset) but the
 * matching finalize stays unstamped → never fires for a copy that did not run; the
 * pending copies are re-recorded next frame. The queue retain added at enqueue
 * (mesh_buffers_demote_to_warm_impl/promote_to_hot_impl) is held across all 3
 * phases and released EXACTLY ONCE in the finalize drain. */
struct PendingTierFinalize {
    MeshBuffersC_S* h;          /* retained across all 3 phases; released here once */
    BufferHandle_C  old_vb;
    BufferHandle_C  old_ib;
    BufferHandle_C  new_vb;
    BufferHandle_C  new_ib;
    uint32_t        target_tier;   /* MESH_TIER_WARM (demote) or MESH_TIER_HOT (promote) */
    uint64_t        not_before;    /* stamped at commit (post-submit) time */
};
std::mutex                              g_tier_finalize_mutex;
std::vector<PendingTierFinalize>        g_tier_finalize_unsubmitted;  /* staged at drain, pre-submit */
std::vector<PendingTierFinalize>        g_pending_tier_finalize;      /* committed (stamped) post-submit */

/* Promote retry cap: a promote whose device-slot alloc fails is RE-ENQUEUED (it
 * retries on later drains as demoted slots free up ~FIF frames later) rather than
 * reverted-and-stuck. Bounded so a permanently-over-budget atlas cannot grow
 * g_pending_promotes without limit; on cap-exhaust we fall back to today's
 * revert-to-WARM behavior (no worse than the pre-rework path). The structural
 * stick-fix (confirm-on-HOT) lands in a follow-on commit. */
constexpr uint8_t TAM_PROMOTE_RETRY_CAP = 12u;  /* = MESH_CACHE_FRAMES_IN_FLIGHT * 4 */

/* ---- Atlas compaction state (TP-chain residency arc, 2026-06-11) ----------
 *
 * Live-handle registry: the engine previously had NO inventory of alive
 * MeshBuffersC_S handles (Haskell's mcEntries map owns them), so the
 * compaction pass keeps its own. Registered at create, erased at refcount==0
 * in mesh_buffers_release_impl BEFORE the struct is freed — so any walker
 * holding g_live_mesh_mutex never touches freed memory.
 *
 * LOCK ORDERING: g_live_mesh_mutex is only ever taken ALONE (create/release
 * scope it to the insert/erase; the compaction walk takes no other lock while
 * holding it — demote enqueue + guard release happen after it is dropped).
 * No path acquires it while holding g_tier_queue_mutex / g_destroy_queue_mutex
 * / g_tier_finalize_mutex, so no ordering cycle is possible. */
std::mutex                          g_live_mesh_mutex;
std::unordered_set<MeshBuffersC_S*> g_live_meshes;

/* ATLAS PASS ANATOMY (2026-08-01). `dr=` in [EVICT-OTHER] brackets exactly one
 * FFI call — mesh_cache_drain_pending_tier_transitions — which runs the atlas
 * consolidation pass and THEN the tier-transition drain. It measured 12.7-23.1 ms
 * against a 3 ms declared consolidation budget and there was no way to tell which
 * half owned it. These two carry the split to the [ATLAS-TRIGGER] PASS line so
 * `dr` is never an unattributed number again. Written by the compaction pass and
 * consumed (exchange-to-zero) by the tier drain, which runs immediately after it
 * in the wrapper and therefore knows both halves. Atomic because the tier drain
 * has a second caller (the TP-boundary flush in renderer_api.cpp) that can run
 * from a different context — the exchange makes that caller read 0 rather than a
 * stale carve time. */
std::atomic<double> g_atlas_carve_last_ms{0.0};

/* Atlas carve (2026-07-01): the most recent Haskell frameCount seen by
 * mesh_touch_batch — the "now" of the last_used_frame TOUCH clock (deliberately
 * distinct from g_destroy_frame_idx; see the last_used_frame doc in
 * mesh_cache.h). Written by mesh_touch_batch_impl and read by the carve pass,
 * both render-thread — plain field, no atomic. */
uint64_t g_last_touch_frame_seen = 0u;

/* C2 cache-migration (additive): engine UUID -> MeshBuffersC_S* map. Guarded by
 * the SAME g_live_mesh_mutex above (no new mutex, no new lock-ordering edge — the
 * register/lookup/unregister are O(1) hash ops inside the already-taken section).
 * This is the cache-lineage off-heap store (Haskell mcEntries' engine mirror),
 * DISTINCT from the scene-graph g_meshRegistry draw-membership store (engine_*
 * FFI). In C2 nothing in the production render path reads it — the only reader is
 * the default-OFF shadow oracle (mesh_lookup_by_uuid / mesh_map_size). The map is
 * self-cleaned at release (the single consistency chokepoint), so no Haskell-side
 * unregister call can be forgotten. */
std::unordered_map<TexUUID, MeshBuffersC_S*, TexUUIDHasher> g_mesh_by_uuid;
/* [M10 lane M 10-02] HOT ATTACH pending index: ladder cache key -> UUIDs of handles registered as HIGH while that
 * ladder was being built. Same mutex as the map above (no new lock, no new edge). Entries are UUIDs, never handles:
 * the render thread re-looks each one up and re-checks ladder_pending_key, so a released or re-registered handle
 * leaves only a harmless stale entry, removed when its key is taken. Bounded (kLadderPendingCap). */
std::unordered_multimap<uint64_t, TexUUID> g_ladder_pending;
constexpr size_t kLadderPendingCap = 1u << 18;

/* Async LOD-swap pipeline (2026-06-24): the GLOBAL monotonic source for every
 * per-handle promote_epoch. Starts at 1 so 0 is reserved as the "null handle"
 * sentinel returned by mesh_buffers_promote_epoch_impl. Each create / promote /
 * release fetches a strictly fresh value, so a recreated-same-UUID handle (or a
 * mid-flight promote of the same handle) ALWAYS differs from any value a worker
 * captured at dispatch -> a stale staged LOD decode is rejected at apply (H1). */
std::atomic<uint64_t> g_lod_promote_epoch_seq{1};

static inline TexUUID toMeshUUID(const uint8_t* u) {
    TexUUID t;
    std::memcpy(t.data, u, 16);
    return t;
}

/* Dirty-set Stage 4: record a mesh whose buffers were just retired, keyed by its
 * registered UUID (so Haskell can map it back to the affected object LIDs). No-op for
 * an unregistered handle (zero UUID can never round-trip to Haskell). MUST be called
 * with h->uuid still valid (i.e. BEFORE free_mesh_buffers_struct). */
static inline void push_buffer_swapped(const MeshBuffersC_S* h) {
    if (!h || !h->uuid_registered) return;
    std::lock_guard<std::mutex> lock(g_buffer_swapped_mutex);
    g_buffer_swapped_uuids.push_back(toMeshUUID(h->uuid));
}

/* Stage-4 freed-buffer FIX (2026-06-21): accumulate the avatar LIDs whose skinned committed
 * records were just erased by engine_scene_remove_skinned_by_buffer at a retire chokepoint.
 * The render thread drains them (mesh_cache_drain_skinned_redispatch) and folds into
 * evictDelta. No-op for n==0. Mirrors push_buffer_swapped's mutex discipline. */
static inline void push_skinned_redispatch_avatars(const uint32_t* ids, uint32_t n) {
    if (!ids || n == 0) return;
    std::lock_guard<std::mutex> lock(g_skinned_redispatch_mutex);
    for (uint32_t i = 0; i < n; ++i) g_skinned_redispatch_avatars.push_back(ids[i]);
}

/* Stage-4 freed-buffer FIX (2026-06-21): accumulate the object LIDs whose non-rigged committed
 * records were just erased by engine_scene_remove_nonrigged_by_buffer. No-op for n==0. Mirrors
 * push_skinned_redispatch_avatars's mutex discipline (own leaf mutex). */
static inline void push_nonrigged_redispatch_lids(const uint32_t* ids, uint32_t n) {
    if (!ids || n == 0) return;
    std::lock_guard<std::mutex> lock(g_nonrigged_redispatch_mutex);
    for (uint32_t i = 0; i < n; ++i) g_nonrigged_redispatch_lids.push_back(ids[i]);
}

/* ---- C4 cache-migration: mesh worker CLAIM set + terminal-DROP set ------------
 * C4 moves the mesh-fetch worker-claim de-dup OFF the Haskell render-readable
 * mcEntries CEDownloading shadow (and the deterministic-terminal CEFailed off the
 * render publish filter) onto engine-owned sets, exactly mirroring the C1 texture
 * tryClaim / markPermanentlyDropped pattern. The render thread then builds its
 * requestMeshesPump `needed` filter from engine snapshots (resolved ∪ in-flight ∪
 * dropped) instead of reading mcEntries for those classes.
 *
 * LOCK SAFETY (C1 hard rule): BOTH sets live behind a NEW LEAF g_mesh_claim_mutex,
 * taken ALONE. They MUST NOT read g_live_meshes / g_mesh_by_uuid (taking
 * g_live_mesh_mutex) inside the claim path — that would create a worker<->render
 * data race / a lock-ordering edge. The claim/drop ops are O(1) hash ops; the only
 * render-thread callers are the bulk snapshots + the TP clears (off the per-draw
 * hot path). */
std::mutex                                  g_mesh_claim_mutex;   /* LEAF — taken alone */
std::unordered_set<TexUUID, TexUUIDHasher>  g_mesh_claimed;       /* worker fetch de-dup */
std::unordered_set<TexUUID, TexUUIDHasher>  g_mesh_dropped;       /* deterministic-terminal */

/* ---- C3 cache-migration: mesh worker->render STAGING QUEUE (the AV-KILL core) -
 * The forkIO fetch worker pushes a COPY of the raw fetched bytes here (engine-
 * owned) instead of writing the heavy lazy CEAsset/CEDecoded into the shared
 * Haskell mcEntries TVar; the render thread drains, decodes, and writes CEReady.
 * No heavy lazy value crosses HECs => the [MIP-BLIT] -xn blackholing AV precondition
 * is gone.
 *
 * g_mesh_staging_mutex is a LEAF, taken ALONE by every op. The drain pops a batch
 * UNDER it, RELEASES it, THEN decodes (+ takes g_live_mesh_mutex to register) — the
 * staging mutex is NEVER held across the decode and NEVER nested with any other
 * mutex, so no lock-ordering cycle is introduced. */
std::mutex                          g_mesh_staging_mutex;   /* LEAF — taken alone */

struct StagedNode {
    uint8_t              uuid[16];
    std::vector<uint8_t> bytes;
    uint32_t             source_len;
    uint32_t             gen;
    uint8_t              payload_kind;
};
std::deque<StagedNode>  g_mesh_staging;                     /* QUEUED (not yet drained) */

static_assert(std::is_nothrow_move_constructible_v<StagedNode> &&
              std::is_nothrow_move_assignable_v<StagedNode>,
              "authoritative staging transfer requires nothrow node moves");
static_assert(sizeof(MeshStagedItem) == 40, "MeshStagedItem ABI must remain 40 bytes");
static_assert(offsetof(MeshStagedItem, payload_kind) == 32,
              "MeshStagedItem payload_kind ABI drift");
static_assert(offsetof(MeshStagedItem, source_len) == 36,
              "MeshStagedItem source_len ABI drift");
static_assert(sizeof(MeshStagingOwnership) == 24,
              "MeshStagingOwnership fixed-width POD ABI drift");

/* Byte counter = live staged (queued) + drained-not-yet-freed bytes. Incremented
 * at push, decremented ONLY at free (NEVER at pop). Single source of truth for the
 * pump's soft brake (meshParkOver on c_mesh_staging_bytes). */
std::atomic<uint64_t>   g_mesh_staging_bytes{0};

/* Per-buffer ownership registry for drained/render-owned nodes. Keeping the full
 * StagedNode makes UUID/generation/kind/source length authoritative across requeue
 * and lets free decrement exactly the owned vector size. No container reference
 * escapes; all readers take g_mesh_staging_mutex. */
std::unordered_map<uint8_t*, StagedNode> g_mesh_staging_outstanding;

/* [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: uuids whose staging push the byte / depth cap refused (the worker
 * keeps its claim and retries every 8 ms), stamped with the steady-clock ms of the last refusal. The census counts a
 * claimed mesh refused within the last second as held by the staging budget, not in flight. Guarded by
 * g_mesh_staging_mutex like every staging container; pruned by mesh_staging_refused_snapshot_impl. */
static std::unordered_map<TexUUID, int64_t, TexUUIDHasher> g_mesh_staging_refused;
static int64_t meshStagingNowMs() {
    return std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
}

bool mesh_staging_zero_copy_enabled() {
    static const bool on = []() {
        const char* e = og_getenv("OPENGIRL_MESH_STAGING_ZERO_COPY");
        return !e || std::strcmp(e, "0") != 0;
    }();
    return on;
}

/* Env-init'd caps (read ONCE on first push). cap_bytes: the task#20 OOM guard,
 * default 1GB, env OPENGIRL_MESH_PARK_BUDGET_MB (0 = NO byte cap — NOT a zero-size
 * queue; matches the Haskell meshParkBudgetBytes semantics). cap_depth: secondary
 * fast hard-stop, env OPENGIRL_MESH_STAGE_DEPTH default 4096 (0 = no depth cap). */
uint64_t mesh_staging_cap_bytes() {
    static const uint64_t v = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_MESH_PARK_BUDGET_MB");
        if (e) {
            char* end = nullptr;
            unsigned long mb = std::strtoul(e, &end, 10);
            if (end && *end == '\0') return static_cast<uint64_t>(mb) * 1024ull * 1024ull; /* 0 => no cap */
        }
        return 1024ull * 1024ull * 1024ull;  /* default 1 GB (ON) */
    }();
    return v;
}
uint32_t mesh_staging_cap_depth() {
    static const uint32_t v = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_MESH_STAGE_DEPTH");
        if (e) {
            char* end = nullptr;
            unsigned long d = std::strtoul(e, &end, 10);
            if (end && *end == '\0') return static_cast<uint32_t>(d); /* 0 => no cap */
        }
        return 4096u;
    }();
    return v;
}

/* Compaction pass cadence + guards. Interval matches the coarse reconcile
 * cadence order-of-magnitude (~2s @ 60Hz); the pass is a cheap stats check on
 * non-trigger frames. MIN_SLOT_AGE covers the staging→atlas flush latency
 * (next prepareFrame) + FIF margin so we never demote a slot whose upload has
 * not executed yet. FREE_RATIO encodes "genuinely fragmented, not just full":
 * totalFree must exceed 4x maxFree or compaction cannot help (eviction owns
 * the actually-full case). */
constexpr uint64_t ATLAS_COMPACT_MIN_SLOT_AGE     = 8u;   /* frames, > FIF+flush */
/* Atlas CARVE guards (2026-07-01 demand-driven redesign — history + mechanism
 * in the block comment at mesh_cache_run_atlas_compaction_impl).
 * DRAW_EXCLUDE is on the TOUCH clock (Haskell frameCount via mesh_touch_batch):
 * a mesh drawn within that window is never carved — this makes the carve
 * protect-AWARE where the 06-11 top-K pass was protect-blind. PROMOTE_EXCLUDE
 * is on the destroy clock (g_destroy_frame_idx): just-promoted grace, the
 * 06-11 ping-pong guard. GUARD_TTL bounds the spill-floor raise that keeps a
 * carved hole intact until the failed alloc's retry lands. */
/* COOLDOWN IS A UNIT BUG, not a tuning knob (2026-07-26). It was 30 "pass-frames",
 * but this pass is driven from runMeshEvictionPolicy behind `frameCount mod 2 == 0`,
 * so a pass-call is 2 RENDER frames — and its rate therefore tracks FRAME RATE.
 * At the 60fps the constant was written for, 30 pass-calls == 60 frames == ~1.0s.
 * Measured under real load: 2.1 pass-calls/sec on BoxName and 8.5/sec on BoxName
 * (ratio matches the two boxes' fps), so the SAME constant means a ~3.5s cooldown
 * there and a ~14s cooldown here. The rate limiter silently stretches by 14x
 * exactly when the atlas is in trouble, because that is when fps collapses.
 *
 * Why that is fatal for this workload: BoxName's 1,996 atlas-FULL events are ONE
 * burst inside the LOGIN window (atlasFullCt hits 1996 by frame 120 and does not
 * move for the next 11,600 frames). All the demand arrives during the storm, the
 * storm is when fps is on the floor, so cooldown starvation peaks precisely when
 * every carve opportunity exists. The atlas then lives with the login wreckage —
 * the canary's 5.24MB rigged VB loses at login and never re-fits.
 *
 * Fix restores the ORIGINAL INTENT (~1s between carves) in wall-clock, so the
 * limiter means the same thing at 60fps and at 4fps. This is a unit correction;
 * it deliberately does not make the carve more aggressive than designed.
 * OPENGIRL_ATLAS_CARVE_COOLDOWN_MS overrides for tuning arms. */
constexpr uint32_t ATLAS_CARVE_COOLDOWN_MS_DEFAULT = 1000u;
inline uint32_t atlas_carve_cooldown_ms() {
    static uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_CARVE_COOLDOWN_MS");
        if (!e) return ATLAS_CARVE_COOLDOWN_MS_DEFAULT;
        long v = std::atol(e);
        return (v >= 0 && v < 600000) ? static_cast<uint32_t>(v)
                                      : ATLAS_CARVE_COOLDOWN_MS_DEFAULT;
    }();
    return cached;
}
constexpr uint64_t ATLAS_CARVE_DRAW_EXCLUDE       = 180u; /* touch-clock frames (BASE — adaptive, see below) */
/* ADAPTIVE ESCALATION (2026-07-02, the NO-WINDOW 18/21 tune): the base window is
 * fps-dependent (touch clock advances per BUILD frame — 180 frames ≈ 90s at a 2fps
 * soak, stricter than Tier2's own eviction criterion) and starved eligibility.
 * Per NO-WINDOW round for an atlas the effective window HALVES (180→90→45→22→11→8
 * floor), resetting on any successful carve or self-satisfied demand. Rationale:
 * while the atlas is healthy the carve stays maximally protect-aware; under
 * PERSISTENT unmet demand it relaxes toward — but never past — a floor that still
 * protects anything drawn in the last few build frames. Every mesh a relaxed carve
 * demotes would otherwise be picked by the FULL-triggered Tier2 evict-128 storm
 * (which under severe pressure runs at min-age 1) — the carve at floor is strictly
 * gentler than the alternative it prevents. */
constexpr uint64_t ATLAS_CARVE_DRAW_EXCLUDE_FLOOR = 8u;   /* escalation floor (touch-clock frames) */
constexpr uint32_t ATLAS_CARVE_MAX_RELAX_SHIFT    = 5u;   /* 180>>5 = 5 → clamped to floor */
constexpr uint64_t ATLAS_CARVE_PROMOTE_EXCLUDE    = 240u; /* destroy-clock frames */
constexpr uint32_t ATLAS_CARVE_MAX_REGIONS        = 8192u;/* free-snapshot cap */
constexpr uint32_t ATLAS_CARVE_MAX_MESHES         = 64u;  /* max demotes per carve */
constexpr uint64_t ATLAS_CARVE_GUARD_TTL_FRAMES   = 600u; /* spill-guard lifetime */

/* ===================== CONSOLIDATION (2026-07-31 unleash arc) ===============
 * Two structural limits keep the proven carve from ever repairing contiguity,
 * and the eyes7 dense-club 65av log shows both:
 *
 *  (1) IT ARMS ONLY ON FAILURE. `failedDemandMax` is set by a FAILED alloc, so
 *      the pass exits on `nodemand` while the atlas is merely getting worse.
 *      Measured: 100% nodemand for the ~2300 pass-calls BEFORE the phase
 *      transition, and again for the last ~3000 pass-calls AFTER it — at which
 *      point maxContig had been pinned at 0.68MB for ~14,000 consecutive FULL
 *      events against a 5.24MB canary VB. The repair cannot re-engage because
 *      nothing new is failing at a size that CASes; the quiet frames, which are
 *      the only cheap ones, are exactly the frames it declines to use.
 *
 *  (2) IT TARGETS ONE HOLE AND STOPS. `need = failedDemandMax + 64` and the pass
 *      returns after a single window, so maxContig cannot structurally rise —
 *      one carve makes room for one allocation, it does not defragment.
 *
 * The fix for (1) is a LEVEL trigger on the maxContig gauge (arm while below
 * threshold, not on the edge — the eyes7 atlas spends the entire session below
 * it, so an edge trigger would fire once at minute one and never again), and for
 * (2) repeated budgeted rounds per armed pass, each excluding the windows the
 * earlier rounds already claimed.
 *
 * ECONOMICS ARE THE WIN CONDITION, not throughput: the arc's proven ratio is
 * "0.08MB copied clears a 3.11MB window", because a good window is mostly free
 * space with a few live blocks stranded in it. The wall-clock budget is what
 * keeps this a defragmenter rather than a memcpy storm — do NOT raise it to
 * brute-force megabytes per frame.
 *
 * Threshold default = 2x the canary rigged-avatar VB (5.24MB = 100,840 verts x
 * 52B, the same popular mesh that reads identically on both rigs), i.e. ~10.5MB:
 * enough headroom that the canary fits with room for a second arrival.
 * OPENGIRL_ATLAS_CONSOLIDATE=0 opts out to failure-armed single-hole behaviour. */
constexpr uint32_t ATLAS_CANARY_VB_BYTES          = 5243680u; /* 100,840 x 52 */
constexpr uint32_t ATLAS_CONSOLIDATE_ROUND_CAP    = 16u;      /* hard cap per pass */

inline bool atlas_consolidate_enabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_ATLAS_CONSOLIDATE");
        cached = (e && e[0] == '0' && e[1] == '\0') ? 0 : 1;
        if (cached == 0) {
            std::fprintf(stdout, "[ATLAS-TRIGGER] consolidation disabled "
                                 "(OPENGIRL_ATLAS_CONSOLIDATE=0) - failure-armed "
                                 "single-hole carve only\n");
            std::fflush(stdout);
        }
    }
    return cached != 0;
}

/* Gauge threshold in BYTES. Below this, the carve arms proactively. */
inline uint32_t atlas_consolidate_threshold_bytes() {
    static uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_CONSOLIDATE_MB");
        if (e) {
            long v = std::atol(e);
            if (v > 0 && v < 4096) return static_cast<uint32_t>(v) * 1024u * 1024u;
        }
        return 2u * ATLAS_CANARY_VB_BYTES;   /* ~10.5MB */
    }();
    return cached;
}

/* Wall-clock budget for ONE consolidation pass — ALL of it.
 *
 * ⚠ 2026-08-01 BUDGET-ENFORCEMENT FIX. This used to bound the extra consolidation
 * ROUNDS only, and only from round 1: `roundsStart` was taken AFTER the free-region
 * snapshot, after the O(g_live_meshes) candidate walk and after the std::sort, so
 * the three phases that actually scale with the scene were outside the budget
 * entirely. Measured consequence (_EVICTION_WAR_DESIGN_2026-08-01 §5.1, `_eyes9`
 * dense club): `[EVICT-OTHER] dr=12.7-23.1ms` against a declared 3 ms — 4-8x over,
 * on the eviction-pass thread, ~48-60% of the whole `other` lane.
 *
 * The budget now starts the moment the pass commits to real work (right after the
 * demote-queue gate, BEFORE the snapshot) and is checked at every phase boundary
 * and inside both O(n) loops. Work that does not fit CARRIES OVER — the candidate
 * walk keeps a bucket cursor, the demand stays armed and the cooldown is not
 * stamped — so nothing is dropped, it is deferred.
 *
 * Same env var, same default: OPENGIRL_ATLAS_CONSOLIDATE_MS (3). */
inline uint32_t atlas_consolidate_budget_ms() {
    static uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_CONSOLIDATE_MS");
        if (e) {
            long v = std::atol(e);
            if (v >= 0 && v < 1000) return static_cast<uint32_t>(v);
        }
        return 3u;
    }();
    return cached;
}

/* Deadline-check granularity inside the O(live) candidate walk. Checking a
 * steady_clock on every mesh would itself be a measurable tax at tens of
 * thousands of live meshes; checking once per bucket-block bounds the overshoot
 * to (stride x per-mesh cost) which is microseconds. */
constexpr uint32_t ATLAS_CARVE_WALK_CHECK_STRIDE = 256u;

/* Fraction of the pass budget the candidate walk may consume, as num/den. The
 * remainder is RESERVED for sort + rounds + enqueue, so a pass can never spend
 * its whole budget collecting candidates and then have nothing left to do
 * anything with them — which would carry forever and never carve. */
constexpr uint32_t ATLAS_CARVE_WALK_BUDGET_NUM = 2u;
constexpr uint32_t ATLAS_CARVE_WALK_BUDGET_DEN = 3u;

/* Bound on consecutive carried passes for one atlas. A carry deliberately does
 * NOT stamp the cooldown (that is what lets the deferred work resume on the next
 * even frame), so without this the expensive path could re-arm every pass
 * indefinitely. Each carried pass is still budget-bounded, so this caps the
 * WORST-CASE duty cycle, not the per-pass cost. On reaching it the pass stamps
 * the cooldown normally and the cursor survives to the next arm. */
constexpr uint32_t ATLAS_CARVE_MAX_CARRY_PASSES = 16u;

/* Relocation enqueues charged to ONE pass. The enqueue itself is cheap (a
 * push_back under _pendingRelocMutex) but each one buys the render thread up to
 * 17 atlasSuballocate calls under atlas.mutex plus a device-local vkCmdCopyBuffer
 * in processPendingRelocations — so an unbounded enqueue here is an unbounded
 * cost THERE. Blocks not enqueued this pass are simply not enqueued: the window
 * is re-derived from a fresh snapshot next pass, so nothing is lost.
 * OPENGIRL_ATLAS_RELOC_ENQUEUE_MAX (default 32; 0 = unbounded, legacy). */
inline uint32_t atlas_reloc_enqueue_max() {
    static uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_RELOC_ENQUEUE_MAX");
        if (e) {
            long v = std::atol(e);
            if (v >= 0 && v < 4096) return static_cast<uint32_t>(v);
        }
        return 32u;
    }();
    return cached;
}

/* How often the gauge is sampled, in pass-calls. The gauge takes the allocator's
 * hot mutex, so it is not free — but it must be sampled often enough to lead the
 * failure it exists to pre-empt. The eyes7 phase transition ran ~1000 pass-calls,
 * so every 8 gives ~125 samples inside it. Sized against the SLOWEST rate the
 * pass can run at (~2/sec measured), i.e. ~4s between samples worst case. */
inline uint32_t atlas_gauge_every_n() {
    static uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_GAUGE_EVERY");
        if (e) {
            long v = std::atol(e);
            if (v > 0 && v < 4096) return static_cast<uint32_t>(v);
        }
        return 8u;
    }();
    return cached;
}

/* Ships default-ON; OPENGIRL_ATLAS_COMPACT=0 is the opt-OUT. Cached-once
 * getenv idiom matches tam_demote_budget above. */
inline bool atlas_compact_enabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_ATLAS_COMPACT");
        /* DEFAULT ON per project rules (the demand trigger makes the carve
         * inert while the atlas is healthy: no failed alloc, no work). The
         * 2026-06-12 default-OFF verdict (1,848 top-K-offset cycling passes
         * -> 1 effective settle, "needs allocator-cooperative redesign")
         * applied to the OLD selection strategy; the 2026-07-01 demand-driven
         * carve IS that redesign. =0 opts out. */
        cached = (e && e[0] == '0' && e[1] == '\0') ? 0 : 1;
        if (cached == 0) {
            std::fprintf(stdout, "[AtlasCarve] disabled (OPENGIRL_ATLAS_COMPACT=0)\n");
            std::fflush(stdout);
        }
    }
    return cached == 1;
}

/* Conditional retain — the weak-ptr lock pattern. Bumps the refcount only if
 * it is still non-zero; returns false when a release already hit zero (the
 * struct is mid-teardown — caller must skip it). Must be called while holding
 * g_live_mesh_mutex so the pointed-to memory cannot be freed underneath the
 * CAS loop (release erases from the registry under the same mutex before
 * deleting). A plain mesh_buffers_retain_impl would resurrect a dead count. */
inline bool try_retain_live(MeshBuffersC_S* h) {
    uint32_t cur = h->refcount.load(std::memory_order_relaxed);
    while (cur != 0u) {
        if (h->refcount.compare_exchange_weak(cur, cur + 1u,
                std::memory_order_acq_rel, std::memory_order_relaxed)) {
            return true;
        }
    }
    return false;
}

/* ---- Utility: deep-copy a MeshBuffersRange array ---- */
MeshBuffersRange_C* copy_ranges(const MeshBuffersRange_C* src, uint32_t count) {
    if (!src || count == 0) return nullptr;
    MeshBuffersRange_C* dst = new MeshBuffersRange_C[count];
    std::memcpy(dst, src, count * sizeof(MeshBuffersRange_C));
    return dst;
}

/* ---- Utility: populate internal LOD slot from POD input ---- */
void fill_lod_internal(LODBuffersC_Internal* dst, const LODBuffersC_C* src) {
    /* INVALID_BUFFER-consumer guard (BoxName-hardening, 2026-06-25): treat a
     * present LOD whose vb/ib is INVALID_BUFFER(0) as ABSENT. Mirrors the
     * sibling vb==0/ib==0 rejects in mesh_buffers_create_impl (:617) and
     * mesh_buffers_swap_active_lod_impl (:770). Under the graceful-buffer flag a
     * LOD's Renderer_CreateBuffer can return 0; a caller that stamped present=1
     * before the alloc could otherwise install present=1 + vb/ib=0. Both
     * downstream selectors already read "vb==0 == absent" (mesh_buffers_select_lod_impl
     * pick_lod + draw_builder selectLOD/fillDBMeshLODFromInternal), so this is the
     * SAME absent-LOD outcome they expect — zero behaviour change when buffers are
     * valid (the only state in the default graceful-OFF build), where vb/ib are
     * always non-zero and this branch is never taken. */
    if (!src || !src->present || src->vertex_buffer == 0 || src->index_buffer == 0) {
        dst->present = 0;
        dst->vertex_buffer = 0;
        dst->index_buffer = 0;
        dst->index_count = 0;
        dst->submesh_count = 0;
        dst->submesh_ranges = nullptr;
        /* R7.1 STEP 2: an absent slot carries no band lane. */
        dst->frac_built = 0.0f;
        dst->slot_gen = 0;
        dst->dedup_vb_bytes = 0; dst->dedup_ib_bytes = 0; dst->dedup_identity = 0;
        dst->ladder_dcert = 0.0f; dst->ladder_level = 0;
        return;
    }
    dst->present = 1;
    dst->vertex_buffer = src->vertex_buffer;
    dst->index_buffer = src->index_buffer;
    dst->index_count = src->index_count;
    dst->submesh_count = src->submesh_count;
    dst->submesh_ranges = copy_ranges(src->submesh_ranges, src->submesh_count);
    /* R7.1 STEP 2: a caller-supplied LOD is NOT a generated weld, so it carries no band
     * fraction; genesis is slot_gen=1 because it IS a distinct band-lane content state. A
     * later re-weld through r71_upload_band_slot bumps it to 2, which is what makes the
     * change visible to the draw-builder contentStale gate. */
    dst->frac_built = 0.0f;
    dst->slot_gen = 1;
    /* [DEDUP C2 accounting] a caller-supplied LOD is a creator LOD, not a generated band. */
    dst->dedup_vb_bytes = 0; dst->dedup_ib_bytes = 0; dst->dedup_identity = 0;
    dst->ladder_dcert = 0.0f; dst->ladder_level = 0;
}

/* ---- SkinInfoC_S lifecycle (refcount shared across mesh-UUID clones) ---- */

SkinInfoC_S* create_skin_info(
    uint32_t joint_count,
    const char* const* joint_names,
    const float* inv_bind_matrices,
    const float* alt_inv_bind_matrices)
{
    if (joint_count == 0 || !joint_names) return nullptr;

    SkinInfoC_S* s = new SkinInfoC_S();
    s->refcount.store(1, std::memory_order_relaxed);
    s->joint_count = joint_count;

    s->joint_names = new char*[joint_count];
    for (uint32_t i = 0; i < joint_count; i++) {
        const char* name = joint_names[i];
        if (!name) {
            s->joint_names[i] = nullptr;
            continue;
        }
        const size_t len = std::strlen(name);
        s->joint_names[i] = new char[len + 1];
        std::memcpy(s->joint_names[i], name, len + 1);
    }

    if (inv_bind_matrices) {
        const size_t n = 16u * static_cast<size_t>(joint_count);
        s->inv_bind_matrices = new float[n];
        std::memcpy(s->inv_bind_matrices, inv_bind_matrices, n * sizeof(float));
    } else {
        s->inv_bind_matrices = nullptr;
    }

    if (alt_inv_bind_matrices) {
        const size_t n = 16u * static_cast<size_t>(joint_count);
        s->alt_inv_bind_matrices = new float[n];
        std::memcpy(s->alt_inv_bind_matrices, alt_inv_bind_matrices, n * sizeof(float));
    } else {
        s->alt_inv_bind_matrices = nullptr;
    }

    return s;
}

void skin_info_release(SkinInfoC_S* s) {
    if (!s) return;
    const uint32_t prev = s->refcount.fetch_sub(1, std::memory_order_acq_rel);
    if (prev != 1) return;  // not last ref

    if (s->joint_names) {
        for (uint32_t i = 0; i < s->joint_count; i++) {
            delete[] s->joint_names[i];
        }
        delete[] s->joint_names;
    }
    delete[] s->inv_bind_matrices;
    delete[] s->alt_inv_bind_matrices;
    delete s;
}

/* ---- Queue a GPU buffer handle for FIF-deferred destroy ---- */

void queue_buffer_for_destroy(BufferHandle_C handle) {
    if (handle == 0) return;  // INVALID_BUFFER
    std::lock_guard<std::mutex> lock(g_destroy_queue_mutex);
    const uint64_t frame = g_destroy_frame_idx.load(std::memory_order_relaxed);
    g_pending_destroys.push_back({handle, frame + MESH_CACHE_FRAMES_IN_FLIGHT});
    if (g_pending_destroys.size() > 100000u) {
        std::fprintf(stderr,
            "[WARN] mesh-buffer destroy queue at %zu entries — investigate drain rate\n",
            g_pending_destroys.size());
    }
}

void enqueue_all_buffers_for_destroy(MeshBuffersC_S* h) {
    queue_buffer_for_destroy(h->vertex_buffer);
    queue_buffer_for_destroy(h->index_buffer);
    auto q_lod = [](const LODBuffersC_Internal& lod) {
        if (!lod.present) return;
        queue_buffer_for_destroy(lod.vertex_buffer);
        queue_buffer_for_destroy(lod.index_buffer);
    };
    q_lod(h->medium_lod);
    q_lod(h->low_lod);
    q_lod(h->lowest_lod);
}

void free_mesh_buffers_struct(MeshBuffersC_S* h) {
    if (h->ladder_hash && !h->ladder_src_numbered) mesh_cache_ladder_live_note(h->ladder_hash, -1);   /* [R3] [MIP LANES] */
    delete[] h->submesh_ranges;
    delete[] h->main_range_vbase;   /* [SPLIT65536] */
    delete[] h->medium_lod.submesh_ranges;
    delete[] h->low_lod.submesh_ranges;
    delete[] h->lowest_lod.submesh_ranges;
    skin_info_release(h->skin_info);
    delete h;
}

} /* anonymous namespace */

/* =========================================================================
 *  Public engine-internal implementation (called by renderer_c_api.cpp
 *  wrappers + vk_engine.cpp frame-hook calls).
 * ========================================================================= */

MeshBuffersC_S* mesh_buffers_create_impl(
    BufferHandle_C vertex_buffer,
    BufferHandle_C index_buffer,
    uint32_t index_count,
    const MeshBuffersRange_C* submesh_ranges,
    uint32_t submesh_count,
    uint8_t is_rigged,
    const float* bind_shape_matrix_16f,
    uint32_t skin_joint_count,
    const char* const* skin_joint_names,
    const float* skin_inv_bind_matrices,
    const float* skin_alt_inv_bind_matrices,
    const LODBuffersC_C* medium_lod,
    const LODBuffersC_C* low_lod,
    const LODBuffersC_C* lowest_lod)
{
    if (vertex_buffer == 0 || index_buffer == 0 || index_count == 0) {
        return nullptr;
    }

    MeshBuffersC_S* h = new MeshBuffersC_S();
    h->refcount.store(1, std::memory_order_relaxed);
    /* Session-42 TAM Warm-tier S2: every newly-created mesh starts in the Hot
     * tier (DEVICE_LOCAL atlas resident, freshly uploaded). */
    h->tier_state.store(MESH_TIER_HOT, std::memory_order_relaxed);
    /* L1-i1 REFEED-GEN NARROWING (site MIG_CREATE): NO bump here. A freshly-created handle
     * is NOT yet in g_mesh_by_uuid (the only thing mesh_snapshot_resolved_impl reads), so
     * it is INVISIBLE to the refeed walk until mesh_register_uuid_impl inserts it — and that
     * register site (MIG_REGISTER) bumps unconditionally. Bumping at create was pure
     * over-bump (2 bumps per new mesh where the walk can observe exactly 1 transition:
     * the register). Zero under-bump risk: register always precedes observability. */
    /* Atlas compaction: stamp creation on the destroy-queue frame clock so the
     * compaction pass can age-gate (the staging→atlas upload for these buffers
     * only flushes at the NEXT prepareFrame). */
    h->main_slot_stamp_frame = g_destroy_frame_idx.load(std::memory_order_relaxed);
    /* Ping-pong fix: a fresh mesh was never promoted — back-date the stamp so
     * the recent-promote exclusion can't shield brand-new Hot meshes (the
     * MIN_SLOT_AGE gate above already covers the upload-flush window). */
    h->last_promote_frame = 0u;

    h->vertex_buffer = vertex_buffer;
    h->index_buffer  = index_buffer;
    h->index_count   = index_count;
    h->submesh_count = submesh_count;
    h->submesh_ranges = copy_ranges(submesh_ranges, submesh_count);

    h->is_rigged = (is_rigged ? 1u : 0u);

    if (bind_shape_matrix_16f) {
        h->has_bsm = 1u;
        std::memcpy(h->bsm, bind_shape_matrix_16f, 16 * sizeof(float));
    } else {
        h->has_bsm = 0u;
        std::memset(h->bsm, 0, 16 * sizeof(float));
    }

    h->skin_info = create_skin_info(
        skin_joint_count, skin_joint_names,
        skin_inv_bind_matrices, skin_alt_inv_bind_matrices);

    fill_lod_internal(&h->medium_lod, medium_lod);
    fill_lod_internal(&h->low_lod,    low_lod);
    fill_lod_internal(&h->lowest_lod, lowest_lod);

    /* C2 cache-migration: zero the UUID self-clean fields BEFORE the live-handle
     * publish below — `new MeshBuffersC_S()` does NOT zero trailing POD (the
     * std::atomic members make the ctor non-trivial; existing code inits every
     * scalar explicitly). A handle visible in any engine inventory must have
     * uuid_registered fully initialized so any future C3 reader sees a defined
     * value, and so an early release (before any register) skips the self-clean. */
    std::memset(h->uuid, 0, 16);
    h->uuid_registered = 0u;

    /* C5 cache-migration: seed the LRU age key to the NEVER-USED sentinel (not 0 —
     * 0 reads as ancient = evict-fresh; `new MeshBuffersC_S()` does not zero trailing
     * POD given the atomic members make the ctor non-trivial). UINT64_MAX protects a
     * brand-new mesh until its first render touch (mesh_touch_batch); the eviction
     * queries also exclude this sentinel explicitly. */
    h->last_used_frame = UINT64_MAX;

    /* Async LOD-swap pipeline: seed the lifecycle epoch from the global monotonic
     * allocator. A recreated-same-UUID handle (CEReady->evict->refetch->new handle)
     * therefore gets a strictly-greater epoch than the freed handle ever had, so a
     * worker's captured (uuid,epoch) for the old handle mismatches at apply. */
    h->promote_epoch.store(mesh_lod_next_promote_epoch(), std::memory_order_relaxed);

    /* Atlas compaction: register in the live-handle inventory (erased at
     * refcount==0 in mesh_buffers_release_impl, before the struct is freed). */
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        g_live_meshes.insert(h);
    }

    return h;
}

void mesh_buffers_set_main_range_vbase_impl(MeshBuffersC_S* h, const uint32_t* bases, uint32_t n) {   /* [SPLIT65536] */
    if (!h) return;
    delete[] h->main_range_vbase;
    h->main_range_vbase = nullptr;
    if (!bases || n == 0 || n != h->submesh_count) return;
    bool any = false;
    for (uint32_t i = 0; i < n; ++i) any = any || bases[i] != 0u;
    if (!any) return;   /* all zero = one run: stored as nullptr, the unsplit handle byte for byte */
    h->main_range_vbase = new uint32_t[n];
    std::memcpy(h->main_range_vbase, bases, n * sizeof(uint32_t));
}

void mesh_buffers_retain_impl(MeshBuffersC_S* h) {
    if (!h) return;
    h->refcount.fetch_add(1, std::memory_order_relaxed);
}

void mesh_buffers_release_impl(MeshBuffersC_S* h) {
    if (!h) return;
    const uint32_t prev = h->refcount.fetch_sub(1, std::memory_order_acq_rel);
    if (prev != 1) return;  // not last strong ref

    /* L1-i1 REFEED-GEN NARROWING (site MIG_RELEASE_ERASE): capture the tier the walk
     * would have seen BEFORE we store RELEASED just below. Only a HOT-handle erase changes
     * the walk's HOT-filtered projection (it was in g_meshRegistry → prune). A WARM/
     * IN_TRANSIT release is background-eviction churn the walk never had in its projection
     * (a demoted mesh already left HOT — and bumped — at its demote REQUEST, so it was
     * pruned frames ago). Gating the erase bump on HOT kills the settled-venue WARM-release
     * storm; under-bump risk is nil (a non-HOT mesh's erase is invisible to the walk). */
    const uint32_t prevTier = h->tier_state.load(std::memory_order_acquire);

    /* Session-42 TAM Warm-tier S2: mark RELEASED before destroy enqueue so any
     * in-flight tier transition draining concurrently sees the terminal state.
     * std::memory_order_release pairs with the queue-drain's acquire load. */
    h->tier_state.store(MESH_TIER_RELEASED, std::memory_order_release);
    /* Async LOD-swap pipeline: bump the lifecycle epoch on the LAST release (this is
     * the refcount->0 terminal — the struct is freed below). Any in-flight async LOD
     * job that captured this handle's pre-release epoch will, even in the pathological
     * free-then-recreate-same-UUID-with-the-same-address case, see the recreated
     * handle's FRESH create-seeded epoch (always > this one) and be rejected. Bumping
     * here too keeps the invariant "every lifecycle terminal advances the epoch". */
    h->promote_epoch.store(mesh_lod_next_promote_epoch(), std::memory_order_release);
    /* Atlas compaction: drop out of the live-handle inventory BEFORE the free
     * below — a compaction walk holding g_live_mesh_mutex either still sees the
     * handle (we block here until it finishes; its try_retain_live then fails
     * on the zero refcount) or never sees it. Either way no freed-memory touch. */
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        g_live_meshes.erase(h);
        /* C2 cache-migration: self-clean the UUID map inside the SAME critical
         * section (before free_mesh_buffers_struct below — reading h->uuid after
         * the free would be a use-after-free). This makes release the single
         * consistency chokepoint: no Haskell unregister site can be forgotten.
         * clobber-guard it->second==h: under churn (CEReady->evict->refetch->new
         * handle) the new handle re-registers map[uuid]=newH; the old handle's
         * release then sees it->second != oldH and must NOT erase the live
         * registration. */
        if (h->uuid_registered) {
            TexUUID id = toMeshUUID(h->uuid);
            auto it = g_mesh_by_uuid.find(id);
            if (it != g_mesh_by_uuid.end() && it->second == h) {
                g_mesh_by_uuid.erase(it);
                /* Narrowed: bump only for a HOT handle (the walk's projection actually
                 * shrinks). A WARM/IN_TRANSIT release is invisible to the tier==HOT walk. */
                if (prevTier == MESH_TIER_HOT)
                    bump_mesh_inv_gen_j(MIG_RELEASE_ERASE, h);
            }
        }
    }
    /* Dirty-set Stage 4: the WARM-RELEASE delta push. This is the ONE gen-uncovered
     * buffer-retirement site (the LOD swap is now gen-bumped at :mesh_buffers_swap_active_lod_impl;
     * the UMA demote frees nothing). Read h->uuid HERE — after the map erase, BEFORE
     * free_mesh_buffers_struct below — the free zeroes/deletes the struct (UAF guard). */
    push_buffer_swapped(h);
    /* STAGE-4 FREED-BUFFER FIX (2026-06-21, the LOAD-BEARING layer): the warm release frees
     * this mesh's GPU buffers entirely — any committed SkinnedMesh still naming them would
     * point at freed memory (= device-lost). REMOVE those records by handle here (h still
     * alive, BEFORE free_mesh_buffers_struct reads/zeroes the struct). Frustum-independent ⇒
     * _skinnedDirty ⇒ commit rebuilds clean; Haskell re-dispatches the touched avatars. */
    {
        /* [DEDUP C2] returns (skinnedErased, nonriggedErased) so a band lane's retire can be
         * witnessed ([DEDUP-RM]). Behaviour unchanged: the same removes, the same pushes. */
        auto _removeByPair = [](BufferHandle_C vb, BufferHandle_C ib, uint32_t* outSk, uint32_t* outNr) {
            uint32_t _rb[256];
            uint32_t _rn = engine_scene_remove_skinned_by_buffer(vb, ib, _rb, 256);
            push_skinned_redispatch_avatars(_rb, _rn < 256 ? _rn : 256);
            /* NON-RIGGED sibling (2026-06-21, oracle lane=1): the SAME freed buffers can back a
             * committed non-rigged draw (lane 0/1). Erase those objects by handle + queue their
             * LIDs for re-dispatch. Single free event (warm release) ⇒ inline walks are fine. */
            uint32_t _nrb[256];
            uint32_t _nrn = engine_scene_remove_nonrigged_by_buffer(vb, ib, _nrb, 256);
            push_nonrigged_redispatch_lids(_nrb, _nrn < 256 ? _nrn : 256);
            if (outSk) *outSk = _rn;
            if (outNr) *outNr = _nrn;
        };
        /* [DEDUP C2] BAND LANES FIRST, THEN THE MAIN SLOT. An identity-space band's committed
         * records carry the MAIN slot's vb (dbMeshVbFor substitutes it), so the main-slot remove
         * would erase them too -- and the band lane's own remove would then match nothing and read
         * as the site-28 stale-record signature. Removing by the band's own ib first attributes each
         * record to the lane that drew it. Every record is still removed exactly as before. */
        {
            uint32_t sk = 0, nr = 0;
            if (h->medium_lod.present) {
                _removeByPair(h->medium_lod.vertex_buffer, h->medium_lod.index_buffer, &sk, &nr);
                if (h->medium_lod.dedup_ib_bytes) dedup_band_lane_retired(1, h->medium_lod, sk, nr, "release");
            }
            sk = 0; nr = 0;
            if (h->low_lod.present) {
                _removeByPair(h->low_lod.vertex_buffer, h->low_lod.index_buffer, &sk, &nr);
                if (h->low_lod.dedup_ib_bytes) dedup_band_lane_retired(2, h->low_lod, sk, nr, "release");
            }
        }
        _removeByPair(h->vertex_buffer, h->index_buffer, nullptr, nullptr);
        /* LOD-LANE FIX (2026-07-02): enqueue_all_buffers_for_destroy below frees the
         * medium/low/lowest LOD-lane buffers TOO, but the removes above only covered the
         * main slot — a committed NON-RIGGED record can name a LOD-lane pair (the engine
         * build's selectLOD emits medium/low/lowest), so it survived this release with no
         * _sortDirty edge. The cached MDI batches bake atlas offsets at batch-build, so the
         * surviving record keeps drawing through the shared atlas handle at the old byte
         * offset: once the FIF drain frees the space and a cold-load reuses it, the batch
         * draws FOREIGN vertex data — the stale-record shard/explosion class that clusters
         * around atlas-full eviction storms. Remove by EVERY lane this release retires
         * (exactly the enqueue_all_buffers_for_destroy set; not-present lanes are skipped,
         * INVALID handles never match inside the removes).
         * [DEDUP C2] medium/low now run above, before the main slot; lowest stays here. */
        if (h->lowest_lod.present)
            _removeByPair(h->lowest_lod.vertex_buffer, h->lowest_lod.index_buffer, nullptr, nullptr);
    }
    enqueue_all_buffers_for_destroy(h);
    free_mesh_buffers_struct(h);
}

int32_t mesh_buffers_swap_active_lod_impl(
    MeshBuffersC_S* h,
    BufferHandle_C new_vertex_buffer,
    BufferHandle_C new_index_buffer,
    uint32_t new_index_count,
    const MeshBuffersRange_C* new_ranges,
    uint32_t new_range_count, int32_t target_level)
{
    if (!h || new_vertex_buffer == 0 || new_index_buffer == 0 || new_index_count == 0) {
        return -1;
    }
    /* Single-resident-LOD model: the main slot holds whichever LOD is currently
     * drawn. Swap it for the new LOD. Old main-slot GPU buffers are FIF-deferred
     * (the GPU may still reference them for up to FRAMES_IN_FLIGHT frames); the
     * old ranges array is CPU-only (consumed by last frame's draw) and freed now.
     * Render-thread-only, sequenced before this frame's draw — no concurrent read
     * of the main slot, so the pointer flip needs no atomic. */
    const BufferHandle_C old_vb = h->vertex_buffer;
    const BufferHandle_C old_ib = h->index_buffer;
    MeshBuffersRange_C* const old_ranges = h->submesh_ranges;

    h->vertex_buffer  = new_vertex_buffer;
    h->index_buffer   = new_index_buffer;
    h->index_count    = new_index_count;
    h->submesh_ranges = copy_ranges(new_ranges, new_range_count);
    h->submesh_count  = new_range_count;
    /* Atlas compaction: re-stamp — the new main-slot buffers' staging→atlas
     * upload flushes at the next prepareFrame, so the age gate must restart. */
    h->main_slot_stamp_frame = g_destroy_frame_idx.load(std::memory_order_relaxed);
    if (target_level >= 0 && h->lod_level >= 0) h->lod_level = target_level;

    queue_buffer_for_destroy(old_vb);
    queue_buffer_for_destroy(old_ib);
    delete[] old_ranges;
    /* [SPLIT65536] the bases described the old ranges; a caller holding the new level's bases re-installs them */
    delete[] h->main_range_vbase;
    h->main_range_vbase = nullptr;
    /* [DEDUP C2, review F1c] the main slot's CONTENT changed (a different LOD's array). */
    ++h->main_content_gen;
    /* [residency review 9.1] numbering unknown until the caller that holds the CPU indices stamps it
     * (lod_upload_and_swap does); unknown => the occlusion filter is never drawn against this slot. */
    h->main_ib_hash = 0;
    /* [R3] the main slot is no longer the ladder's level 0 */
    if (h->ladder_hash) { if (!h->ladder_src_numbered) mesh_cache_ladder_live_note(h->ladder_hash, -1); h->ladder_hash = 0; }
    h->ladder_curves.reset();   /* [SELECTOR] the curves described the ladder's lanes, which the swap retired */
    h->ladder_src_numbered = 0; /* [MIP LANES] the new content's numbering is whatever the caller installs */
    h->main_vert_count = 0;     /* unknown until a caller that holds the vertex count stamps it */
    /* [DEDUP C2 2026-09-22] AN IDENTITY-SPACE BAND DIES WITH THE VERTEX ARRAY IT INDEXES.
     * A band lane with vertex_buffer == 0 addresses the MAIN slot's vertex array by SOURCE index
     * (dbMeshVbFor substitutes h->vertex_buffer at draw time). This swap has just replaced that
     * array with a different LOD's -- different count, different order -- so the band's indices
     * now address the wrong vertices (and may run past the new, smaller buffer). A band that owns
     * its own VB is unaffected (it indexes its own array), which is why only identity lanes are
     * retired. Retire = remove every committed record naming the band's ib (same chokepoint as
     * the release path), FIF-defer the ib, drop the ranges, and bump slot_gen so the draw
     * registry's contentStale gate refolds the entry: the mesh then draws its (new) main slot at
     * band distances -- a lost band, never a wrong draw. Counted ([DEDUP-RM] why=swap) so the
     * rate is measured, not assumed. */
    {
        LODBuffersC_Internal* lanes[2] = { &h->medium_lod, &h->low_lod };
        for (int li = 0; li < 2; ++li) {
            LODBuffersC_Internal& L = *lanes[li];
            if (!L.present || L.vertex_buffer != 0 || L.index_buffer == 0) continue;
            uint32_t _rb[256];
            const uint32_t sk = engine_scene_remove_skinned_by_buffer(0, L.index_buffer, _rb, 256);
            push_skinned_redispatch_avatars(_rb, sk < 256 ? sk : 256);
            uint32_t _nrb[256];
            const uint32_t nr = engine_scene_remove_nonrigged_by_buffer(0, L.index_buffer, _nrb, 256);
            push_nonrigged_redispatch_lids(_nrb, nr < 256 ? nr : 256);
            dedup_band_lane_retired(li + 1, L, sk, nr, "swap");
            queue_buffer_for_destroy(L.index_buffer);
            delete[] L.submesh_ranges;
            const uint32_t gen = L.slot_gen;
            L.present = 0; L.vertex_buffer = 0; L.index_buffer = 0; L.index_count = 0;
            L.submesh_count = 0; L.submesh_ranges = nullptr; L.frac_built = 0.0f;
            L.dedup_vb_bytes = 0; L.dedup_ib_bytes = 0; L.dedup_identity = 0; L.dedup_main_gen = 0;
            L.ladder_dcert = 0.0f; L.ladder_level = 0;
            L.slot_gen = gen + 1;   /* the draw registry's contentStale gate sees the lane change */
        }
    }
    /* Dirty-set Stage 4 (THE fix): the LOD active-slot swap retires the old main-slot
     * GPU buffers (FIF-deferred above) and installs new ones, but unlike the
     * discrete/TP finalizers (:878/:909) it had NO gen bump — so a draw command
     * already committed (incl. a SKINNED-committed buffer; this swap is rigged-only)
     * could keep referencing the stale buffer past the FIF horizon. Bumping the
     * tier-transition generation folds this swap into the Haskell visFP seed
     * (OpenGirl.hs:6607) → drawCacheHit=False → full rebuild re-emits the committed
     * lists (incl. _committedSkinned* on _skinnedDirty||_sortDirty) in the SAME frame
     * as the swap; the old buffer's FIF-deferred destroy (N+3) lands after the rebuild.
     * Render-thread only (same context as :878/:909). UNCONDITIONAL — a pure
     * correctness improvement independent of the OPENGIRL_EVICT_DELTA opt-out. */
    /* STAGE-4 FIX (oracle-driven 2026-06-21): the gen-bump alone does NOT cover this site
     * in the default retained2Cv2 lane — there sgRebuilding (OpenGirl.hs:7641) is gated
     * `&& not retained2Cv2` ⇒ ALWAYS False ⇒ drawCacheHit=False does NOT SceneClear/re-add;
     * the delta lane runs and a kept LOD-swapped rigged avatar is in NO delta ⇒ its skinned
     * committed draw keeps the FREED old buffer (the freed-buffer oracle caught exactly this:
     * lane=2 skinnedOpaque, frame 542). FIX: push the swapped mesh UUID into the same
     * warm-release accumulator ⇒ Haskell fans meshUUID→visible LID ⇒ evictDelta (no avatar
     * exclusion, OpenGirl.hs:7722) ⇒ re-dispatched THIS frame (swap@:5395 precedes the
     * drain@:6664, both before the N+FIF free). h stays alive (swap, not free); h->uuid valid. */
    push_buffer_swapped(h);
    /* STAGE-4 FREED-BUFFER FIX (2026-06-21, the LOAD-BEARING layer): the UUID fan above is
     * demoted (it leaks through the off-frustum membership gap + memcmp-equal commit-skip +
     * zero-emit held avatars). REMOVE every committed SkinnedMesh that still names the old
     * (now FIF-queued) handles — frustum-independent ⇒ _skinnedDirty ⇒ commit rebuilds clean.
     * old_vb/old_ib are still in scope (captured at function top, before the slot flip). */
    {
        uint32_t _rb[256];
        uint32_t _rn = engine_scene_remove_skinned_by_buffer(old_vb, old_ib, _rb, 256);
        push_skinned_redispatch_avatars(_rb, _rn < 256 ? _rn : 256);
    }
    g_tier_transition_completed_gen.fetch_add(1, std::memory_order_release);
    /* KEEP: in-place vb/ib re-mint on a HOT (resident, rigged, drawn) handle IS the
     * contentStale class the walk observes (regIt->high.vb/ib compare). HOT-by-construction
     * (only the drawn main slot is LOD-swapped) + quiet at a settled venue (no LOD-threshold
     * crossings when the camera is still). */
    bump_mesh_inv_gen_j(MIG_LOD_SWAP, h);
    return 0;
}

// Draw selector only; reconcile near-floor/coarse-cap math is evict_lod_for_distance
// (evict_stage_fold.h). scene_draw_oracle.cpp mirrors THIS draw selector.
int32_t mesh_buffers_select_lod_impl(
    const MeshBuffersC_S* h,
    float distance,
    float radius,
    BufferHandle_C* out_vertex_buffer,
    BufferHandle_C* out_index_buffer,
    uint32_t* out_index_count,
    const MeshBuffersRange_C** out_ranges,
    uint32_t* out_range_count)
{
    if (!h) return -1;

    /* Port of selectLODBuffers (src/Viewer/MeshCache.hs:127).
     * LL LOD formula: switch to lower LOD when distance > radius * lodFactor / ratio
     * Firestorm defaults: lodFactor=2.0, high=0.24, medium=0.06, low=0.03. */
    const float lodFactor    = 2.0f;
    const float r            = (radius < 0.5f) ? 0.5f : radius;
    const float threshHigh   = r * lodFactor / 0.24f;   /* ~8.3 * radius  */
    const float threshMedium = r * lodFactor / 0.06f;   /* ~33.3 * radius */
    const float threshLow    = r * lodFactor / 0.03f;   /* ~66.7 * radius */

    auto pick_high = [&]() {
        *out_vertex_buffer = h->vertex_buffer;
        *out_index_buffer  = h->index_buffer;
        *out_index_count   = h->index_count;
        *out_ranges        = h->submesh_ranges;
        *out_range_count   = h->submesh_count;
    };
    auto pick_lod = [&](const LODBuffersC_Internal& lod) {
        /* [DEDUP C2] an identity-space band lane owns no VB: its indices address the main slot's
         * vertex array, so that is the buffer a caller must bind (same rule as dbMeshVbFor in
         * draw_builder.cpp). Without this a caller would receive vb=0 and drop the draw. */
        *out_vertex_buffer = (lod.vertex_buffer == 0 && lod.index_buffer != 0)
                           ? h->vertex_buffer : lod.vertex_buffer;
        *out_index_buffer  = lod.index_buffer;
        *out_index_count   = lod.index_count;
        *out_ranges        = lod.submesh_ranges;
        *out_range_count   = lod.submesh_count;
    };

    if (distance < threshHigh) {
        pick_high();
    } else if (distance < threshMedium) {
        if (h->medium_lod.present) pick_lod(h->medium_lod);
        else                       pick_high();
    } else if (distance < threshLow) {
        if      (h->low_lod.present)    pick_lod(h->low_lod);
        else if (h->medium_lod.present) pick_lod(h->medium_lod);
        else                            pick_high();
    } else {
        if      (h->lowest_lod.present) pick_lod(h->lowest_lod);
        else if (h->low_lod.present)    pick_lod(h->low_lod);
        else if (h->medium_lod.present) pick_lod(h->medium_lod);
        else                            pick_high();
    }
    return 0;
}

uint8_t mesh_buffers_is_rigged_impl(const MeshBuffersC_S* h) {
    return h ? h->is_rigged : 0u;
}

const SkinInfoC_S* mesh_buffers_get_skin_info_impl(const MeshBuffersC_S* h) {
    return h ? h->skin_info : nullptr;
}

/* Stage 4 integration additions. Trivial read-through accessors; no lock
 * needed post-create (contents are immutable). */
uint32_t mesh_buffers_get_index_count_impl(const MeshBuffersC_S* h) {
    return h ? h->index_count : 0u;
}

const MeshBuffersRange_C* mesh_buffers_get_submesh_ranges_impl(
    const MeshBuffersC_S* h, uint32_t* out_count)
{
    if (!h) {
        if (out_count) *out_count = 0u;
        return nullptr;
    }
    if (out_count) *out_count = h->submesh_count;
    return h->submesh_ranges;
}

uint32_t skin_info_get_joint_count_impl(const SkinInfoC_S* s) {
    return s ? s->joint_count : 0u;
}

const char* skin_info_get_joint_name_impl(const SkinInfoC_S* s, uint32_t idx) {
    if (!s || !s->joint_names || idx >= s->joint_count) return nullptr;
    return s->joint_names[idx];
}

const float* skin_info_get_inv_bind_matrices_ptr_impl(const SkinInfoC_S* s) {
    return s ? s->inv_bind_matrices : nullptr;
}

const float* skin_info_get_alt_inv_bind_matrices_ptr_impl(const SkinInfoC_S* s) {
    return s ? s->alt_inv_bind_matrices : nullptr;
}

/* =========================================================================
 *  Frame hooks — called from vk_engine.cpp after Session-17 Option E drain.
 * ========================================================================= */

void mesh_cache_advance_destroy_frame_impl() {
    g_destroy_frame_idx.fetch_add(1, std::memory_order_relaxed);
}

void mesh_cache_drain_pending_destroys_impl() {
    /* Render thread only. Called once per frame after fence-wait + Option E
     * drain. Entries whose notBeforeFrameIdx <= current counter have had
     * MESH_CACHE_FRAMES_IN_FLIGHT frames of GPU-work-done guaranteed. */
    std::vector<BufferHandle_C> ready_handles;
    {
        std::lock_guard<std::mutex> lock(g_destroy_queue_mutex);
        if (g_pending_destroys.empty()) return;
        const uint64_t cur = g_destroy_frame_idx.load(std::memory_order_relaxed);
        std::vector<PendingMeshBufferDestroy> held;
        held.reserve(g_pending_destroys.size());
        ready_handles.reserve(g_pending_destroys.size());
        for (const auto& entry : g_pending_destroys) {
            if (entry.not_before_frame_idx <= cur) {
                /* Session-43 Phase 1b a2 instrumentation: classify drain delta.
                 * not_before_frame_idx = enqueue_frame + MESH_CACHE_FRAMES_IN_FLIGHT
                 * → drain_delta = cur - enqueue_frame = (cur - not_before) + MESH_CACHE_FRAMES_IN_FLIGHT */
                const uint64_t drain_delta = (cur - entry.not_before_frame_idx) + MESH_CACHE_FRAMES_IN_FLIGHT;
                if      (drain_delta <= 2u)                          g_drain_delta_bucket_0_2.fetch_add(1, std::memory_order_relaxed);
                else if (drain_delta <= 4u)                          g_drain_delta_bucket_3_4.fetch_add(1, std::memory_order_relaxed);
                else if (drain_delta <= 8u)                          g_drain_delta_bucket_5_8.fetch_add(1, std::memory_order_relaxed);
                else                                                 g_drain_delta_bucket_9_plus.fetch_add(1, std::memory_order_relaxed);
                if (drain_delta == MESH_CACHE_FRAMES_IN_FLIGHT)      g_fif_boundary_slot_reuses.fetch_add(1, std::memory_order_relaxed);
                ready_handles.push_back(entry.handle);
            } else {
                held.push_back(entry);
            }
        }
        g_pending_destroys.swap(held);
    }
    for (BufferHandle_C handle : ready_handles) {
        Renderer_DestroyBuffer(static_cast<BufferHandle>(handle));
    }
}

/* ---- Dirty-set Stage 4: buffer-swapped (warm-release) delta drain -------------
 * Drain the accumulated retired-mesh UUIDs into out16 (16 bytes each), clear the
 * accumulator, and return the TOTAL count that was pending. Copies min(n, maxOut)
 * UUIDs; if n > maxOut the caller (Haskell drainBufferSwapped) detects the cap-hit
 * (n > maxOut) and falls back to a full draw rebuild that frame (the accumulator is
 * already cleared, so we cannot grow-and-retry — capping is the correct safe path).
 * Render thread only. */
uint32_t mesh_cache_drain_buffer_swapped_impl(uint8_t* out16, uint32_t maxOut) {
    std::lock_guard<std::mutex> lock(g_buffer_swapped_mutex);
    const uint32_t n = static_cast<uint32_t>(g_buffer_swapped_uuids.size());
    const uint32_t toCopy = (n < maxOut) ? n : maxOut;
    if (out16 && toCopy > 0u) {
        for (uint32_t i = 0; i < toCopy; ++i) {
            std::memcpy(out16 + static_cast<size_t>(i) * 16,
                        g_buffer_swapped_uuids[i].data, 16);
        }
    }
    g_buffer_swapped_uuids.clear();
    return n;
}

/* Dirty-set Stage 4: drop any accumulated retired-mesh UUIDs without reading them
 * (the TP reset — the new region's draw set is unrelated to the old region's evicts).
 * Render thread only. */
void mesh_cache_reset_buffer_swapped_impl(void) {
    std::lock_guard<std::mutex> lock(g_buffer_swapped_mutex);
    g_buffer_swapped_uuids.clear();
}

/* ---- Stage-4 freed-buffer FIX (2026-06-21): skinned-redispatch avatar-LID drain --------
 * Drain the accumulated avatar LIDs whose skinned committed records were erased at a retire
 * chokepoint into out, clear the accumulator, and return the TOTAL count that was pending.
 * Copies min(n, maxOut) LIDs; if n > maxOut the caller (Haskell drainSkinnedRedispatch)
 * detects the cap-hit and falls back to a full draw rebuild that frame (the accumulator is
 * already cleared, so we cannot grow-and-retry — capping is the correct safe path). Mirrors
 * mesh_cache_drain_buffer_swapped_impl exactly. Render thread only. */
uint32_t mesh_cache_drain_skinned_redispatch_impl(uint32_t* out, uint32_t maxOut) {
    std::lock_guard<std::mutex> lock(g_skinned_redispatch_mutex);
    const uint32_t n = static_cast<uint32_t>(g_skinned_redispatch_avatars.size());
    const uint32_t toCopy = (n < maxOut) ? n : maxOut;
    if (out && toCopy > 0u) {
        std::memcpy(out, g_skinned_redispatch_avatars.data(),
                    static_cast<size_t>(toCopy) * sizeof(uint32_t));
    }
    g_skinned_redispatch_avatars.clear();
    return n;
}

/* Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED-redispatch object-LID drain. Mirrors the
 * skinned drain exactly. Render thread only. */
uint32_t mesh_cache_drain_nonrigged_redispatch_impl(uint32_t* out, uint32_t maxOut) {
    std::lock_guard<std::mutex> lock(g_nonrigged_redispatch_mutex);
    const uint32_t n = static_cast<uint32_t>(g_nonrigged_redispatch_lids.size());
    const uint32_t toCopy = (n < maxOut) ? n : maxOut;
    if (out && toCopy > 0u) {
        std::memcpy(out, g_nonrigged_redispatch_lids.data(),
                    static_cast<size_t>(toCopy) * sizeof(uint32_t));
    }
    g_nonrigged_redispatch_lids.clear();
    return n;
}

/* ---- Warm-tier async rework: deferred finalize (Phase 3) + commit ---------
 *
 * mesh_cache_commit_tier_finalize_impl(): called from the engine AFTER the
 * per-frame vkQueueSubmit succeeds. Stamps every staged finalize record with
 * not_before = g_destroy_frame_idx + MESH_CACHE_FRAMES_IN_FLIGHT (the same clock
 * + depth the destroy queue uses) and moves it to the live queue. A mid-frame
 * early-bail (no submit) leaves the staging list untouched, so nothing fires for
 * a copy that did not execute; the matching pending copies are re-recorded next
 * frame (ResourceManager::recordPendingTierCopies).
 *
 * mesh_cache_drain_pending_tier_finalize_impl(): called from prepareFrame's
 * reclaim block (after the FIF fence wait + destroy-frame advance), mirroring the
 * destroy drain. For each live record whose fence has passed: swap the draw
 * handle to the freshly-copied dst slot, FIF-defer destroy of the now-stale
 * source slot, finalize tier_state, release the queue retain (held since enqueue,
 * released here EXACTLY once), then bump the visFP draw-cache generation. */
void mesh_cache_commit_tier_finalize_impl() {
    std::lock_guard<std::mutex> lock(g_tier_finalize_mutex);
    if (g_tier_finalize_unsubmitted.empty()) return;
    const uint64_t fr = g_destroy_frame_idx.load(std::memory_order_relaxed);
    for (auto& f : g_tier_finalize_unsubmitted) {
        f.not_before = fr + MESH_CACHE_FRAMES_IN_FLIGHT;
        g_pending_tier_finalize.push_back(f);
    }
    g_tier_finalize_unsubmitted.clear();
}

void mesh_cache_drain_pending_tier_finalize_impl() {
    std::vector<PendingTierFinalize> ready;
    {
        std::lock_guard<std::mutex> lock(g_tier_finalize_mutex);
        if (g_pending_tier_finalize.empty()) return;
        const uint64_t cur = g_destroy_frame_idx.load(std::memory_order_relaxed);
        std::vector<PendingTierFinalize> held;
        held.reserve(g_pending_tier_finalize.size());
        ready.reserve(g_pending_tier_finalize.size());
        for (const auto& f : g_pending_tier_finalize) {
            if (f.not_before <= cur) ready.push_back(f);
            else                     held.push_back(f);
        }
        g_pending_tier_finalize.swap(held);
    }
    if (ready.empty()) return;
    /* Stage-4 freed-buffer FIX (2026-06-21) NON-RIGGED hoist (Lens-3): a per-record non-rigged
     * remove would walk ~2000 _objects per finalize. The skinned remove stays per-record (it
     * walks only ~200 avatars); the non-rigged source-slot pairs are accumulated here and erased
     * AFTER the loop. (New-slot frees, via mesh_buffers_release_impl below, are covered by Site A's
     * inline non-rigged remove.) FOLLOW-UP if a heavy-eviction soak shows a stall: a set-based
     * single-walk variant (match each draw against all retired handles in one _objects pass). */
    std::vector<std::pair<BufferHandle_C, BufferHandle_C>> _nrRetired;
    _nrRetired.reserve(ready.size());
    /* L1-i1 REFEED-GEN NARROWING (site MIG_FINALIZE_DRAIN): only a PROMOTE finalize
     * (IN_TRANSIT->HOT, fresh device-atlas buffers) changes the walk's HOT-filtered
     * projection. A DEMOTE finalize (IN_TRANSIT->WARM) already left HOT at its demote
     * REQUEST bump (MIG_DISCRETE_DEMOTE_REQ) — the mesh was pruned from g_meshRegistry
     * then — so its host-atlas buffer swap on a now-WARM handle is invisible to the
     * tier==HOT walk. Track whether this drain promoted anything INTO HOT; bump only then.
     * (The visFP gen g_tier_transition_completed_gen + engine_scene_remove_*_by_buffer that
     * carry the freed-buffer device-lost safety stay UNCONDITIONAL below — untouched.) */
    bool anyIntoHot = false;
    for (auto& f : ready) {
        if (!f.h) continue;
        /* Leak-fix (2026-06-25) Step 4 — metadata-only demote (host→host).
         * tierProcessTransitions signals "no slot moved" by setting new == old
         * (a cold-load-spilled mesh that was already host-resident; its HOT→WARM
         * demote needs no copy). In that case the draw handle is unchanged and
         * the source slot is STILL LIVE — we must NOT queue_buffer_for_destroy it
         * (that would free the buffer the mesh still points at = freed-buffer
         * device-lost). Just CAS the tier_state + release the retain. */
        const bool metaOnly = (f.new_vb == f.old_vb && f.new_ib == f.old_ib);
        if (metaOnly) {
            f.h->tier_state.store(f.target_tier, std::memory_order_release);
            if (f.target_tier == MESH_TIER_HOT) anyIntoHot = true;  /* narrowing: promote into HOT */
            if (f.target_tier == MESH_TIER_WARM)
                g_demote_completed_total.fetch_add(1, std::memory_order_relaxed);
            else
                g_promote_completed_total.fetch_add(1, std::memory_order_relaxed);
            mesh_buffers_release_impl(f.h);
            continue;
        }
        /* The copy completed (fence passed). Point the draw handle at the new
         * slot, FIF-defer destroy of the stale source slot, finalize the tier. */
        f.h->vertex_buffer = f.new_vb;
        f.h->index_buffer  = f.new_ib;
        queue_buffer_for_destroy(f.old_vb);
        queue_buffer_for_destroy(f.old_ib);
        /* STAGE-4 RESIDUAL FIX (2026-06-21): this tier-finalize drain frees the OLD
         * demote/promote source slot, but the gen-bump below only forces visFP->full-
         * rebuild, which (in the default retained2Cv2 lane) does NOT re-add the skinned
         * committed draws — so a skinned committed draw can keep f.old_vb/f.old_ib =
         * the freed-buffer device-lost the oracle caught (badCount=14 lane=2, NOT covered
         * by the swap@:771 / warm-release@:703 hooks). Erase stale skinned records by the
         * retired handle (handle-keyed, frustum-independent) + capture touched avatars for
         * Haskell re-dispatch — same chokepoint pattern as the other two retire sites. */
        {
            uint32_t _rb[256];
            uint32_t _rn = engine_scene_remove_skinned_by_buffer(f.old_vb, f.old_ib, _rb, 256);
            push_skinned_redispatch_avatars(_rb, _rn < 256 ? _rn : 256);
        }
        _nrRetired.push_back({f.old_vb, f.old_ib});  // NON-RIGGED: erased post-loop (hoist)
        f.h->tier_state.store(f.target_tier, std::memory_order_release);
        if (f.target_tier == MESH_TIER_HOT) { anyIntoHot = true; inv_journal_push(MIG_FINALIZE_DRAIN, f.h); }  /* narrowing: promote into HOT; REFEED-JOURNAL: per mesh */
        if (f.target_tier == MESH_TIER_WARM)
            g_demote_completed_total.fetch_add(1, std::memory_order_relaxed);
        else
            g_promote_completed_total.fetch_add(1, std::memory_order_relaxed);
        /* Release the queue retain held across all 3 phases (exactly once). If
         * Haskell already dropped its ref, this frees the struct + FIF-defers its
         * buffers (incl. the new slot) — correct, no leak. */
        mesh_buffers_release_impl(f.h);
    }
    /* NON-RIGGED post-loop pass (the Lens-3 hoist): erase committed non-rigged objects naming any
     * retired source slot + queue their LIDs for re-dispatch, ONCE for this drain. */
    for (const auto& pr : _nrRetired) {
        uint32_t _nrb[256];
        uint32_t _nrn = engine_scene_remove_nonrigged_by_buffer(pr.first, pr.second, _nrb, 256);
        push_nonrigged_redispatch_lids(_nrb, _nrn < 256 ? _nrn : 256);
    }
    /* visFP draw-cache invalidation: bump only now that handles have swapped. */
    g_tier_transition_completed_gen.fetch_add(1, std::memory_order_release);
    /* Narrowed: only bump the refeed gen if this drain promoted something INTO HOT
     * (see anyIntoHot rationale above). Demote-only drains are invisible to the walk. */
    if (anyIntoHot) bump_mesh_inv_gen(MIG_FINALIZE_DRAIN);
}

void mesh_cache_force_finalize_all_impl() {
    /* Teleport boundary only: the caller (Renderer_FlushTierCopiesSync) has just
     * synchronously completed ALL tier copies (device idle via endSingleTimeCommands
     * / vkQueueWaitIdle), so every staged + committed finalize record is safe to
     * apply now regardless of the FIF gate. Leaves both queues empty + consistent
     * before clearMeshCache / the destroy-drain runs. */
    std::vector<PendingTierFinalize> all;
    {
        std::lock_guard<std::mutex> lock(g_tier_finalize_mutex);
        all.insert(all.end(), g_tier_finalize_unsubmitted.begin(), g_tier_finalize_unsubmitted.end());
        all.insert(all.end(), g_pending_tier_finalize.begin(),     g_pending_tier_finalize.end());
        g_tier_finalize_unsubmitted.clear();
        g_pending_tier_finalize.clear();
    }
    if (all.empty()) return;
    std::vector<std::pair<BufferHandle_C, BufferHandle_C>> _nrRetired;  // NON-RIGGED hoist (Lens-3)
    _nrRetired.reserve(all.size());
    for (auto& f : all) {
        if (!f.h) continue;
        /* Leak-fix (2026-06-25) Step 4 — metadata-only demote (host→host): new ==
         * old means no slot moved (already host-resident). Do NOT destroy the
         * still-live source slot; just CAS the tier + release. Same guard as the
         * per-frame drain. */
        if (f.new_vb == f.old_vb && f.new_ib == f.old_ib) {
            f.h->tier_state.store(f.target_tier, std::memory_order_release);
            if (f.target_tier == MESH_TIER_WARM)
                g_demote_completed_total.fetch_add(1, std::memory_order_relaxed);
            else
                g_promote_completed_total.fetch_add(1, std::memory_order_relaxed);
            mesh_buffers_release_impl(f.h);
            continue;
        }
        f.h->vertex_buffer = f.new_vb;
        f.h->index_buffer  = f.new_ib;
        queue_buffer_for_destroy(f.old_vb);
        queue_buffer_for_destroy(f.old_ib);
        /* STAGE-4 RESIDUAL FIX (2026-06-21): TP-boundary finalize-all — same freed-skinned
         * hazard as the per-frame drain (erase stale skinned records by the retired handle).
         * Belt-and-suspenders here (the scene clears on TP anyway) but cheap + consistent. */
        {
            uint32_t _rb[256];
            uint32_t _rn = engine_scene_remove_skinned_by_buffer(f.old_vb, f.old_ib, _rb, 256);
            push_skinned_redispatch_avatars(_rb, _rn < 256 ? _rn : 256);
        }
        _nrRetired.push_back({f.old_vb, f.old_ib});  // NON-RIGGED: erased post-loop (hoist)
        f.h->tier_state.store(f.target_tier, std::memory_order_release);
        if (f.target_tier == MESH_TIER_WARM)
            g_demote_completed_total.fetch_add(1, std::memory_order_relaxed);
        else
            g_promote_completed_total.fetch_add(1, std::memory_order_relaxed);
        mesh_buffers_release_impl(f.h);
    }
    /* NON-RIGGED post-loop pass (Lens-3 hoist). At TP _objects is being cleared anyway, so each
     * walk is near-empty/cheap; belt-and-suspenders, consistent with the skinned remove above. */
    for (const auto& pr : _nrRetired) {
        uint32_t _nrb[256];
        uint32_t _nrn = engine_scene_remove_nonrigged_by_buffer(pr.first, pr.second, _nrb, 256);
        push_nonrigged_redispatch_lids(_nrb, _nrn < 256 ? _nrn : 256);
    }
    g_tier_transition_completed_gen.fetch_add(1, std::memory_order_release);
    bump_mesh_inv_gen_all(MIG_TP_FINALIZE_ALL);  /* L1-i1 REFEED-GEN: TP-boundary finalize-all (force-walk re-arms anyway); REFEED-JOURNAL: full walk */
}

/* =========================================================================
 *  Test/diagnostic hooks (used by Stage 2 unit tests).
 * ========================================================================= */

uint32_t mesh_cache_get_destroy_queue_size() {
    std::lock_guard<std::mutex> lock(g_destroy_queue_mutex);
    return static_cast<uint32_t>(g_pending_destroys.size());
}

uint64_t mesh_cache_get_current_destroy_frame() {
    return g_destroy_frame_idx.load(std::memory_order_relaxed);
}

/* =========================================================================
 *  Session-42 TAM Warm-tier (S2) — tier transition queue + drain
 *
 *  See engine/host_atlas.h for the host-atlas allocator that backs the Warm
 *  tier; see memory/project_tam_warm_tier_design.md §6 for the integration
 *  points. The S2 implementation lands the API surface + UMA-path-complete
 *  semantics + queue infrastructure for the discrete path; S3 fills in the
 *  vkCmdCopyBuffer recording on the discrete branch (needs render-thread
 *  command-buffer context that doesn't exist at this layer yet).
 *
 *  CONCURRENCY MODEL (matches existing destroy queue):
 *    - Enqueue: any thread (typically render thread for V2.0 evictOldest +
 *      lookupMesh). Mutex-protected.
 *    - Drain: render thread only (frame hook from vk_engine.cpp, sequenced
 *      after destroy drain).
 *    - tier_state writes happen atomically; drain reads via acquire to
 *      observe enqueuer's release-store on the handle.
 * ========================================================================= */

void mesh_cache_set_warm_tier_path_impl(uint32_t path_value) {
    g_warm_tier_path.store(path_value, std::memory_order_release);
    std::fprintf(stdout,
        "[mesh_cache] Warm-tier path set: %u (0=uninit, 1=UMA_UNIFIED, 2=DISCRETE_SEPARATE)\n",
        path_value);
}

uint32_t mesh_cache_get_warm_tier_path_impl() {
    return g_warm_tier_path.load(std::memory_order_acquire);
}

int32_t mesh_buffers_demote_to_warm_impl(MeshBuffersC_S* h) {
    if (!h) return -1;

    /* Refuse if already demoted, in-transit, or released. Only Hot may demote. */
    uint32_t expected = MESH_TIER_HOT;
    const uint32_t pathv = g_warm_tier_path.load(std::memory_order_acquire);

    if (pathv == HOST_ATLAS_PATH_UMA_UNIFIED) {
        /* UMA path: tier transition is metadata-only — no DMA, no slot
         * reallocation. CAS Hot → Warm directly. Refuse on any other state. */
        if (!h->tier_state.compare_exchange_strong(
                expected, MESH_TIER_WARM,
                std::memory_order_release, std::memory_order_relaxed)) {
            return -1;
        }
        /* L1-i1 REFEED-GEN: UMA demote-REQUEST CASes HOT->WARM directly and returns
         * (no enqueue), so the drain-apply isUma bump is dead on UMA — bump HERE.
         * Mesh left the HOT set; the refeed walk (tier==HOT filter) must re-derive. */
        bump_mesh_inv_gen_if_walkable(MIG_UMA_DEMOTE_REQ, h);
        g_demote_completed_total.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    /* Discrete path: CAS Hot → InTransit, then enqueue. Drain (S3+) will
     * issue the DEVICE→HOST copy + slot management + final CAS InTransit
     * → Warm. For S2, the queue infrastructure is plumbed but the actual
     * vkCmdCopyBuffer recording is left as a TODO emission inside the
     * drain so cohort harness can detect any unexpected discrete-path
     * activations during S2 build-only verification. */
    if (!h->tier_state.compare_exchange_strong(
            expected, MESH_TIER_IN_TRANSIT,
            std::memory_order_release, std::memory_order_relaxed)) {
        return -1;
    }
    /* L1-i1 REFEED-GEN: discrete demote leaves the HOT set at REQUEST time (HOT->
     * IN_TRANSIT), not at finalize — the finalize IN_TRANSIT->WARM bump lands frames
     * later, so the walk (tier==HOT filter) would keep a stale entry meanwhile. Bump now. */
    bump_mesh_inv_gen_if_walkable(MIG_DISCRETE_DEMOTE_REQ, h);
    /* Retain so the handle stays alive while the queue references it. */
    mesh_buffers_retain_impl(h);
    {
        std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
        g_pending_demotes.push_back({h});
    }
    return 0;
}

int32_t mesh_buffers_promote_to_hot_impl(MeshBuffersC_S* h) {
    if (!h) return -1;

    uint32_t expected = MESH_TIER_WARM;
    const uint32_t pathv = g_warm_tier_path.load(std::memory_order_acquire);

    if (pathv == HOST_ATLAS_PATH_UMA_UNIFIED) {
        if (!h->tier_state.compare_exchange_strong(
                expected, MESH_TIER_HOT,
                std::memory_order_release, std::memory_order_relaxed)) {
            return -1;
        }
        /* L1-i1 REFEED-GEN: UMA promote-REQUEST CASes WARM->HOT directly and returns
         * (no enqueue), so the drain-apply isUma bump is dead on UMA — bump HERE.
         * Mesh entered the HOT set; the refeed walk must re-derive to include it. */
        bump_mesh_inv_gen_j(MIG_UMA_PROMOTE_REQ, h);
        /* Ping-pong fix: a promote REQUEST is the demand signal — the
         * compaction pick excludes recently-promoted meshes. */
        h->last_promote_frame = g_destroy_frame_idx.load(std::memory_order_relaxed);
        /* Async LOD-swap pipeline: a promote re-uploads the handle's main slot
         * (UMA: metadata-only, but the residency/slot semantics change). Advance the
         * epoch so a LOD decode dispatched against the pre-promote state is rejected. */
        h->promote_epoch.store(mesh_lod_next_promote_epoch(), std::memory_order_release);
        g_promote_completed_total.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    /* Discrete path: CAS Warm → InTransit, enqueue. */
    if (!h->tier_state.compare_exchange_strong(
            expected, MESH_TIER_IN_TRANSIT,
            std::memory_order_release, std::memory_order_relaxed)) {
        return -1;
    }
    /* Ping-pong fix: stamp at request time (see UMA branch above). */
    h->last_promote_frame = g_destroy_frame_idx.load(std::memory_order_relaxed);
    /* Async LOD-swap pipeline: advance the epoch at the promote REQUEST (see the
     * UMA branch). The eventual InTransit->Hot copy swaps the main-slot buffers; a
     * LOD decode dispatched against the pre-promote slot must not splice onto it. */
    h->promote_epoch.store(mesh_lod_next_promote_epoch(), std::memory_order_release);
    mesh_buffers_retain_impl(h);
    {
        std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
        g_pending_promotes.push_back({h});
    }
    return 0;
}

uint32_t mesh_buffers_get_tier_impl(const MeshBuffersC_S* h) {
    if (!h) return MESH_TIER_HOT;
    return h->tier_state.load(std::memory_order_acquire);
}

/* Async LOD-swap pipeline: the one monotonic epoch allocator (definition for the
 * header-declared accessor). Relaxed is fine — the only requirement is uniqueness,
 * not ordering vs other memory; the apply-side re-check observes the value through
 * the handle's own atomic load with acquire. */
uint64_t mesh_lod_next_promote_epoch() {
    return g_lod_promote_epoch_seq.fetch_add(1, std::memory_order_relaxed);
}

uint64_t mesh_buffers_promote_epoch_impl(const MeshBuffersC_S* h) {
    if (!h) return 0u;   /* 0 = null sentinel (never a real allocated epoch; seq starts at 1) */
    return h->promote_epoch.load(std::memory_order_acquire);
}

/* ---- C2 cache-migration: engine UUID -> MeshBuffersC_S* map -----------------
 * register/lookup/map_size all take ONLY g_live_mesh_mutex (taken alone — no new
 * lock-ordering edge vs g_tier_finalize/g_tier_queue/g_destroy_queue). Register
 * ships default-ON (the map IS the C2 deliverable); lookup + map_size are read
 * ONLY by the default-OFF shadow oracle in C2. */

void mesh_register_uuid_impl(const uint8_t* uuid, MeshBuffersC_S* h) {
    if (!h) return;
    /* C4: a successful (re-)register means a genuine decode landed for this uuid —
     * clear any stale terminal-DROP record so the render filter stops excluding it
     * (mirrors C1's upload-success markPermanentlyDropped erase). Done UNDER the LEAF
     * g_mesh_claim_mutex, taken+released BEFORE g_live_mesh_mutex below (no nesting,
     * no lock-ordering edge between the two — the C1 claim-set hard rule). */
    {
        std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
        if (!g_mesh_dropped.empty()) g_mesh_dropped.erase(toMeshUUID(uuid));
    }
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    std::memcpy(h->uuid, uuid, 16);
    h->uuid_registered = 1u;
    /* operator[] overwrite-safe: a re-register of the same uuid with a new handle
     * (CEReady->evict->refetch churn) replaces the stale mapping; the old handle's
     * later release sees it->second != oldH (clobber-guard) and leaves this live. */
    g_mesh_by_uuid[toMeshUUID(uuid)] = h;
    if (h->ladder_pending_key && !h->ladder_hash && g_ladder_pending.size() < kLadderPendingCap)   /* [M10] */
        g_ladder_pending.emplace(h->ladder_pending_key, toMeshUUID(uuid));
    bump_mesh_inv_gen_j(MIG_REGISTER, h);  /* L1-i1 REFEED-GEN: handle entered the resolved inventory (the ONE observable new-mesh transition; now also covers create, MIG_CREATE removed) */
}

/* ---- R1 (arc-1c) LOCK-ACQUISITION CENSUS ---------------------------------------
 * The mesh-inventory lock population R1 targets, counted EXACTLY so the primary bar is
 * a count and not a millisecond. Two counters, both relaxed atomics (a census needs no
 * ordering vs the map it accompanies) and both bumped in BOTH arms, so the C arm's
 * reading is the non-vacuous baseline the bar demands rather than an assumption:
 *   lookups  = mesh_lookup_by_uuid_impl calls  (ONE g_live_mesh_mutex round trip each)
 *   snaps    = bulk inventory snapshots        (ONE round trip each, however large)
 * NOT counted: register / release / touch / tier-query / compaction. Those are the
 * SAME work in both arms (R1 does not touch them), so excluding them keeps the delta
 * exact for the population under test — but it means this is "render-path inventory
 * lookups", not "every acquisition of g_live_mesh_mutex in the process". Named that way
 * on the print line so nobody quotes it as the latter. */
std::atomic<uint64_t> g_meshLookupCalls{0};
std::atomic<uint64_t> g_meshSnapCalls{0};

uint64_t mesh_lookup_calls_impl(void)  { return g_meshLookupCalls.load(std::memory_order_relaxed); }
uint64_t mesh_snapshot_calls_impl(void){ return g_meshSnapCalls.load(std::memory_order_relaxed); }

MeshBuffersC_S* mesh_lookup_by_uuid_impl(const uint8_t* uuid) {
    g_meshLookupCalls.fetch_add(1, std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    auto it = g_mesh_by_uuid.find(toMeshUUID(uuid));
    return it == g_mesh_by_uuid.end() ? nullptr : it->second;  // BORROWED (not retained)
}

uint32_t mesh_map_size_impl(void) {
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    return static_cast<uint32_t>(g_mesh_by_uuid.size());
}

/* [M10] take every pending entry filed under these keys (render thread; the leaf g_live_mesh_mutex, taken alone). */
void mesh_ladder_pending_take_impl(const uint64_t* keys, uint32_t n, std::vector<LadderPendingHit>& out) {
    if (!keys || n == 0) return;
    const auto w0 = std::chrono::steady_clock::now();
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    ladder_rt_lock_wait_note(w0);                                /* [M6g] RT witness */
    if (g_ladder_pending.empty()) return;
    for (uint32_t i = 0; i < n; ++i) {
        auto range = g_ladder_pending.equal_range(keys[i]);
        for (auto it = range.first; it != range.second; ++it) {
            LadderPendingHit hit; hit.key = keys[i]; std::memcpy(hit.uuid, it->second.data, 16);
            out.push_back(hit);
        }
        g_ladder_pending.erase(range.first, range.second);
    }
}
uint32_t mesh_ladder_pending_size_impl() {
    const auto w0 = std::chrono::steady_clock::now();
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    ladder_rt_lock_wait_note(w0);                                /* [M6g] RT witness */
    return static_cast<uint32_t>(g_ladder_pending.size());
}

/* [M6g] render-thread decimator lock-wait witness (see mesh_cache.h). Relaxed atomics: a witness, not a sync point. */
static std::atomic<uint64_t> g_ladderRtWaitSumUs{0}, g_ladderRtWaitMaxUs{0};
void ladder_rt_lock_wait_note(std::chrono::steady_clock::time_point before) {
    const uint64_t us = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(
                            std::chrono::steady_clock::now() - before).count();
    g_ladderRtWaitSumUs.fetch_add(us, std::memory_order_relaxed);
    uint64_t mx = g_ladderRtWaitMaxUs.load(std::memory_order_relaxed);
    while (us > mx && !g_ladderRtWaitMaxUs.compare_exchange_weak(mx, us, std::memory_order_relaxed)) {}
}
void ladder_rt_lock_wait_take(uint64_t* sumUs, uint64_t* maxUs) {
    const uint64_t s = g_ladderRtWaitSumUs.exchange(0, std::memory_order_relaxed);
    const uint64_t m = g_ladderRtWaitMaxUs.exchange(0, std::memory_order_relaxed);
    if (sumUs) *sumUs = s;
    if (maxUs) *maxUs = m;
}

/* [HEAP-AUDIT] live mesh-buffer handle count (g_live_meshes set — distinct from the
 * UUID->handle map above). extern "C" so the render-thread heap probe in
 * texture_manager.cpp can call it with no header dependency / no name mangling.
 * Takes ONLY the LEAF g_live_mesh_mutex (alone) — the caller reads this BEFORE it
 * takes any HeapLock, so no HeapLock<->g_live_mesh_mutex ordering edge is created. */
extern "C" uint32_t engine_live_mesh_count(void) {
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    return static_cast<uint32_t>(g_live_meshes.size());
}

/* ---- C5 cache-migration: engine-owned mesh LRU (retires Haskell mcEntries) -----
 * The render thread re-keys its eviction orchestration off last_used_frame via these
 * queries. The engine is a passive ranked store; the eviction POLICY stays Haskell.
 * All take ONLY g_live_mesh_mutex (taken alone). */

void mesh_touch_batch_impl(const uint8_t* uuids, uint32_t n, uint64_t frame) {
    if (!uuids || n == 0u) return;
    /* Atlas carve: advance the touch clock's "now" (render thread, plain). */
    if (frame > g_last_touch_frame_seen) g_last_touch_frame_seen = frame;
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (uint32_t i = 0; i < n; ++i) {
        auto it = g_mesh_by_uuid.find(toMeshUUID(uuids + static_cast<size_t>(i) * 16));
        if (it == g_mesh_by_uuid.end()) continue;
        MeshBuffersC_S* h = it->second;
        /* C4-regression fix (2026-06-18): refresh age regardless of tier. The old
         * HOT-only guard kept a touched-but-demoted (WARM/IN_TRANSIT) mesh at its
         * demote-era age, so a continuously-visible mesh that demoted once stayed the
         * oldest candidate forever. The genuine effect is on the protect-BLIND WARM
         * cold-drop (mesh_query_oldest_warm has NO protect set, only a strict min-age
         * gate that a frozen demote-era age trivially passed); for mesh_query_oldest_hot
         * the mesh is irrelevant once demoted (it skips non-HOT) and while still HOT the
         * old guard already refreshed it — so this changes nothing on the HOT query.
         * Under C4's HOT-only DRAW path a WARM mesh is now INVISIBLE (not merely slower),
         * so a recently-visible mesh MUST track visibility to stay out of the WARM
         * cold-drop: touch = age-refresh; the promote (lookupMesh / the kept-touch
         * warm-promote recovery pass) is the ONLY path back to drawable HOT. (No new
         * behavior for the sentinel: a freshly-created mesh is born HOT, so the old
         * HOT-only guard ALSO cleared its UINT64_MAX on first touch; a mesh cannot be
         * WARM before its first draw.) */
        h->last_used_frame = frame;
    }
}

/* rung 3b (2026-07-11): batched WARM-membership query. Collapses the kept-touch
 * warm-promote recovery pass's per-candidate scan (OpenGirl.hs warmMembers →
 * mesh_lookup_by_uuid + mesh_buffers_get_tier, 2 FFI crossings + 1 g_live_mesh_mutex
 * acquisition EACH, over the full resident set on skip-lane mod-4 frames) into ONE
 * crossing that takes g_live_mesh_mutex ONCE. For each of the n input 16-byte UUIDs,
 * writes out_warm[i] = 1 iff the uuid is registered AND its tier == MESH_TIER_WARM,
 * else 0 — byte-identical to the per-item filter (find in g_mesh_by_uuid, then
 * tier_state.load(acquire) == WARM; a null/absent handle reads "not warm", matching the
 * per-item nullPtr path). PURE derivation over engine tier state; no mutation. When
 * wantChecksum != 0, also returns an FNV-1a-64 over the UUID words it READ (4
 * native-endian u32 per uuid, canonical order) — the transport oracle mirroring
 * renderer_scene_update_skinned_transforms_batch (same init/prime/word-mix); returns 0
 * when wantChecksum == 0. */
uint64_t mesh_warm_members_batch_impl(const uint8_t* uuids, uint32_t n,
                                      uint8_t* out_warm, uint8_t wantChecksum) {
    if (!uuids || !out_warm || n == 0u) return 0ull;
    uint64_t h = 0xcbf29ce484222325ULL;
    const uint64_t P = 0x100000001b3ULL;
    auto mix = [&h, P](uint32_t w) { h = (h ^ static_cast<uint64_t>(w)) * P; };
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);   /* ONCE for the whole batch */
    for (uint32_t i = 0; i < n; ++i) {
        const uint8_t* u = uuids + static_cast<size_t>(i) * 16;
        auto it = g_mesh_by_uuid.find(toMeshUUID(u));
        uint8_t warm = 0u;
        if (it != g_mesh_by_uuid.end() && it->second) {
            uint32_t t = it->second->tier_state.load(std::memory_order_acquire);
            warm = (t == MESH_TIER_WARM) ? 1u : 0u;
        }
        out_warm[i] = warm;
        if (wantChecksum) {
            for (int k = 0; k < 4; ++k) { uint32_t w; std::memcpy(&w, u + k * 4, 4); mix(w); }
        }
    }
    return wantChecksum ? h : 0ull;
}

/* [AV-ADM lane-HPSCENE 2026-11-19] batched RESOLVED membership (see mesh_cache.h). The
 * predicate is key-presence in g_mesh_by_uuid, exactly what mesh_snapshot_resolved_impl
 * copies out (it copies every key, null handle or not), so a uuid is in the Haskell
 * `Set.fromList` of that snapshot iff its bit here is 1. ONE hold for the whole batch. */
void mesh_resolved_mask_impl(const uint8_t* uuids, uint32_t n, uint8_t* out) {
    if (!uuids || !out || n == 0u) return;
    g_meshSnapCalls.fetch_add(1, std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (uint32_t i = 0; i < n; ++i)
        out[i] = g_mesh_by_uuid.count(toMeshUUID(uuids + static_cast<size_t>(i) * 16)) ? 1u : 0u;
}

/* [MUDDY P v3 DROP] see mesh_cache.h: per-uuid handle reads, ONE g_live_mesh_mutex hold, no counter bump. */
void mesh_peek_batch_impl(const uint8_t* uuids, uint32_t n, MeshBuffersC_S** out) {
    if (!uuids || !out || n == 0u) return;
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (uint32_t i = 0; i < n; ++i) {
        const auto it = g_mesh_by_uuid.find(toMeshUUID(uuids + static_cast<size_t>(i) * 16));
        out[i] = it == g_mesh_by_uuid.end() ? nullptr : it->second;
    }
}

/* DEMOTE-PICK PING-PONG GRACE (2026-07-30, bumpsite6 arc) — default-ON, opt-OUT.
 *
 * THE LOOP THIS BREAKS (measured, `_arm4_joint_soak2` vs `_arm4_joint_soak`, matched
 * venue + binary): after ~20 min at a packed club the DEVICE atlas is shattered —
 * atlasUsedV 464 MB -> 1208 MB but atlasMaxFreeV (largest contiguous hole) 737 MB ->
 * 8.4 MB with atlasFullCt 13303. `contiguityStarved` (MeshEviction.hs:2902,
 * vLargestFree < buildingMeshBytes) is therefore TRUE FOREVER at the next venue even
 * though vRatio is only 75% (below the 0.85 high-water): Tier-1 preemptive eviction
 * (MeshEviction.hs:3538) re-arms on every 30-frame cooldown and asks for up to n=64
 * demotes. Demoting does NOT restore a large contiguous hole, so the trigger can never
 * be satisfied — it is a permanently-armed, never-satisfiable pass.
 *
 * The picks then ping-pong: the pick key is `last_used_frame` (draw touches only), the
 * way BACK into HOT is a promote (lookupMesh on a snapshot miss, MeshCache.hs:904, and
 * the kept-touch warm recovery pass, OpenGirl.hs:15172-15199), and NOTHING re-ages a
 * mesh that is resolved but not drawn — so the same cold-ish set is re-picked every
 * firing. Measured: 359,131 site-6 (discrete demote REQUEST) bumps over 251k frames
 * = 1.43/frame ~= 43 picks per 30-frame firing, mirrored by the promote-into-HOT
 * finalizes (site 3, coalesced per drain call: 22,612). The CONTROL arm, same venue
 * from a light region, never arms the trigger at all: gen 3,425 over 1.1M frames.
 *
 * THE GUARD: skip a candidate that was promoted into HOT within the last
 * `grace` destroy-clock frames. This is the SAME ping-pong guard the atlas-carve pick
 * has used since the 2026-06-11 live fire (mesh_cache.cpp `ATLAS_CARVE_PROMOTE_EXCLUDE`,
 * `curFrame - h->last_promote_frame < ...` with the rjPromo reject counter) — same
 * field, same clock, same shape, applied to the pick that was still missing it.
 *
 * WHY THIS IS NOT A SUPPRESSED INVALIDATION: no bump semantics change. Every real
 * tier transition still bumps the inventory generation. What disappears is the
 * TRANSITION — a demote that a promote was going to undo within a frame or two, whose
 * only durable effect was to re-stamp the generation and force the refeed's O(resident)
 * walk. A mesh nothing re-promotes never enters the guard (last_promote_frame stays at
 * its create-time 0 back-date, mesh_cache.cpp:736) and stays fully evictable, so there
 * is always an evictable pool — no pressure deadlock.
 *
 * Env: OPENGIRL_DEMOTE_PROMOTE_GRACE = destroy-clock frames, 0 = OFF (byte-identical
 * NEGCTL arm). Default 240 == ATLAS_CARVE_PROMOTE_EXCLUDE (~4 s at 60 fps), i.e. 8
 * Tier-1 firings of grace per promote. Cached once (a running process's env cannot
 * change), matching the tam_*_budget idiom. */
/* !! NOT FINAL (2026-08-10, ship-retention branch) -- STAGED, NOT GATED, and it
 * reverts as one unit with the atlas constants + the MeshEviction grace defaults.
 * 240 -> 480 is the value the 2026-08-09 arm-C legs ran
 * (OPENGIRL_DEMOTE_PROMOTE_GRACE=480). Those legs took promoteDone from ~50,000 per
 * 600s orbit leg to 0 and 1 -- but the 20s-grace soak then failed on atlas drift, so
 * this is held behind the E1 verdict with the rest of the package.
 * Opt-out unchanged: OPENGIRL_DEMOTE_PROMOTE_GRACE=240 restores the old default,
 * =0 disables the guard entirely (the byte-identical NEGCTL arm). */
constexpr uint64_t DEMOTE_PICK_PROMOTE_GRACE_DEFAULT = 480u; /* destroy-clock frames */
static std::atomic<uint64_t> g_demotePickPromoGraceSkips{0};
static inline uint64_t demote_pick_promote_grace() {
    static uint64_t cached = UINT64_MAX;   /* UINT64_MAX = not yet read */
    if (cached == UINT64_MAX) {
        cached = DEMOTE_PICK_PROMOTE_GRACE_DEFAULT;
        if (const char* e = og_getenv("OPENGIRL_DEMOTE_PROMOTE_GRACE")) {
            char* end = nullptr; unsigned long long v = std::strtoull(e, &end, 10);
            if (end != e) cached = static_cast<uint64_t>(v);   /* 0 = disable */
        }
        std::fprintf(stdout, "[TAM-BUDGET] demote_pick_promote_grace=%llu frames%s\n",
                     (unsigned long long)cached, cached == 0u ? " (OFF)" : "");
        std::fflush(stdout);
    }
    return cached;
}

uint32_t mesh_query_oldest_hot_impl(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                    const uint8_t* protect, uint32_t protectN,
                                    uint8_t* outUuids, uint64_t* outFrames) {
    return mesh_query_oldest_hot_ex(n, minAge, curFrame, protect, protectN,
                                    outUuids, outFrames, 1, nullptr, nullptr);
}

uint64_t mesh_destroy_clock_now(void) {
    return g_destroy_frame_idx.load(std::memory_order_relaxed);
}

/* E-1: the body of mesh_query_oldest_hot_impl, unchanged except (a) the witness bump is skipped on a
 * DRY pick (countWitness=0) and (b) the `continue` branches that hold an entry back for TIME
 * (min-age, ping-pong grace, the never-touched sentinel's first-touch bound) record when it would
 * come free, for the T1SKIP deadline. Ranking, exclusions and the tiebreak are untouched. */
uint32_t mesh_query_oldest_hot_ex(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                  const uint8_t* protect, uint32_t protectN,
                                  uint8_t* outUuids, uint64_t* outFrames, int countWitness,
                                  uint64_t* dlRender, uint64_t* dlDestroy) {
    if (n == 0u || !outUuids || !outFrames) return 0u;
    /* Ping-pong grace: read the DESTROY clock here (last_promote_frame is stamped from
     * it at both promote-request sites), NOT the caller's render-frame `curFrame` —
     * the two clocks are deliberately distinct (see the last_used_frame doc). */
    const uint64_t promoGrace   = demote_pick_promote_grace();
    const uint64_t destroyNow   = g_destroy_frame_idx.load(std::memory_order_relaxed);
    uint64_t       graceSkipped = 0u;
    /* Build the protect set once (raw 16B UUIDs). */
    std::unordered_set<TexUUID, TexUUIDHasher> protectSet;
    if (protect && protectN > 0u) {
        protectSet.reserve(protectN);
        for (uint32_t i = 0; i < protectN; ++i)
            protectSet.insert(toMeshUUID(protect + static_cast<size_t>(i) * 16));
    }
    struct Cand { TexUUID uuid; uint64_t frame; };
    std::vector<Cand> cands;
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        cands.reserve(g_mesh_by_uuid.size());
        for (const auto& kv : g_mesh_by_uuid) {
            MeshBuffersC_S* h = kv.second;
            if (h->uuid_registered != 1u) continue;   /* create-window / zero-uuid guard */
            if (h->tier_state.load(std::memory_order_acquire) != MESH_TIER_HOT) continue;
            const uint64_t luf = h->last_used_frame;
            if (luf == UINT64_MAX) {                   /* never-touched sentinel: protected */
                /* E-1 deadline (Envy Q4): a first touch at curFrame frees it at curFrame + minAge + 1 and
                 * changes no T1SKIP signature field, so record that bound too (unprotected only, as below).
                 * At minAge 120 it lies past the 30-pass cap; at the severe-pressure minAge 1 it ends the run. */
                if (dlRender && !protectSet.count(kv.first)) {
                    const uint64_t due = curFrame + minAge + 1u;
                    if (due < *dlRender) *dlRender = due;
                }
                continue;
            }
            /* min-age gate (STRICT, matches the old Haskell evictOldest `f < cutoff`
             * where cutoff = curFrame - minAge, i.e. eligible iff curFrame - f > minAge):
             * skip entries whose age is <= minAge. Guard the unsigned subtraction
             * (curFrame can lag a stale luf in pathological races). */
            if (curFrame < luf || (curFrame - luf) <= minAge) {
                /* E-1 deadline: first curFrame with curFrame - luf > minAge, unprotected only. */
                if (dlRender && !protectSet.count(kv.first)) {
                    const uint64_t due = luf + minAge + 1u;
                    if (due < *dlRender) *dlRender = due;
                }
                continue;
            }
            if (protectSet.count(kv.first)) continue;
            /* Ping-pong grace (see the block comment above this function): a mesh that
             * was promoted back into HOT this recently is one the demand side is still
             * asking for — demoting it again just re-stamps the inventory generation.
             * Guard the unsigned subtraction the same way the min-age gate does. */
            if (promoGrace > 0u
                && destroyNow >= h->last_promote_frame
                && (destroyNow - h->last_promote_frame) < promoGrace) {
                ++graceSkipped;
                /* E-1 deadline on the DESTROY clock: first destroyNow out of the grace. */
                if (dlDestroy) {
                    const uint64_t due = h->last_promote_frame + promoGrace;
                    if (due < *dlDestroy) *dlDestroy = due;
                }
                continue;
            }
            cands.push_back({ kv.first, luf });
        }
    }
    /* Witness: cumulative candidates the ping-pong grace withheld from the demote pick.
     * Printed as pickGrace= on the mod-120 [REFEED-OWN] line next to bumpBySite, so the
     * suppression and the site-6 bump rate it removes read off ONE instrument. */
    if (countWitness && graceSkipped > 0u)
        g_demotePickPromoGraceSkips.fetch_add(graceSkipped, std::memory_order_relaxed);
    /* Oldest-first by last_used_frame ASC; UUID ASC tiebreak (memcmp) to match the
     * Haskell Map.toList key order so the pick is deterministic across the migration.
     * stable_sort per the design (a deterministic total order — memcmp tiebreak makes
     * it total, but keep stable_sort to mirror Haskell sortOn's stability exactly). */
    std::stable_sort(cands.begin(), cands.end(),
        [](const Cand& a, const Cand& b) {
            if (a.frame != b.frame) return a.frame < b.frame;
            return std::memcmp(a.uuid.data, b.uuid.data, 16) < 0;
        });
    const uint32_t take = (static_cast<uint32_t>(cands.size()) < n)
                            ? static_cast<uint32_t>(cands.size()) : n;
    for (uint32_t i = 0; i < take; ++i) {
        std::memcpy(outUuids + static_cast<size_t>(i) * 16, cands[i].uuid.data, 16);
        outFrames[i] = cands[i].frame;
    }
    return take;
}

uint32_t mesh_query_oldest_warm_impl(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                     uint8_t* outUuids) {
    if (n == 0u || !outUuids) return 0u;
    struct Cand { TexUUID uuid; uint64_t frame; };
    std::vector<Cand> cands;
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        cands.reserve(g_mesh_by_uuid.size());
        for (const auto& kv : g_mesh_by_uuid) {
            MeshBuffersC_S* h = kv.second;
            if (h->uuid_registered != 1u) continue;
            if (h->tier_state.load(std::memory_order_acquire) != MESH_TIER_WARM) continue;
            const uint64_t luf = h->last_used_frame;
            if (luf == UINT64_MAX) continue;
            /* STRICT min-age, parity with old evictWarmOldest `f < cutoff` (see HOT query). */
            if (curFrame < luf || (curFrame - luf) <= minAge) continue;
            cands.push_back({ kv.first, luf });
        }
    }
    std::stable_sort(cands.begin(), cands.end(),
        [](const Cand& a, const Cand& b) {
            if (a.frame != b.frame) return a.frame < b.frame;
            return std::memcmp(a.uuid.data, b.uuid.data, 16) < 0;
        });
    const uint32_t take = (static_cast<uint32_t>(cands.size()) < n)
                            ? static_cast<uint32_t>(cands.size()) : n;
    for (uint32_t i = 0; i < take; ++i)
        std::memcpy(outUuids + static_cast<size_t>(i) * 16, cands[i].uuid.data, 16);
    return take;
}

void mesh_count_by_tier_impl(uint32_t* out_hot, uint32_t* out_warm) {
    uint32_t hot = 0u, warm = 0u;
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        for (MeshBuffersC_S* h : g_live_meshes) {
            if (h->uuid_registered != 1u) continue;   /* eviction-trigger population */
            switch (h->tier_state.load(std::memory_order_acquire)) {
                case MESH_TIER_HOT:  ++hot;  break;
                case MESH_TIER_WARM: ++warm; break;
                default: break;
            }
        }
    }
    if (out_hot)  *out_hot  = hot;
    if (out_warm) *out_warm = warm;
}

void mesh_release_all_impl(void) {
    /* Snapshot the live handle pointers UNDER the mutex, then release OUTSIDE it —
     * mesh_buffers_release_impl re-takes g_live_mesh_mutex (g_live_meshes.erase +
     * g_mesh_by_uuid self-clean), so releasing while holding it would self-deadlock.
     * Walk g_mesh_by_uuid (the registered set; clearMeshCache only releases what it
     * registered, matching the old `Map.elems entries` sweep). */
    std::vector<MeshBuffersC_S*> handles;
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        handles.reserve(g_mesh_by_uuid.size());
        for (const auto& kv : g_mesh_by_uuid) handles.push_back(kv.second);
    }
    for (MeshBuffersC_S* h : handles) mesh_buffers_release_impl(h);
}

/* ---- C4 cache-migration: engine-authoritative RESOLVED + CLAIM/DROP snapshots --
 * These feed the requestMeshesPump engine-authoritative `needed` filter (the C2
 * oracle proved g_mesh_by_uuid == the mcEntries CEReady/CEWarm handle set, so the
 * resolved snapshot is the equivalence-validated replacement for the mcEntries
 * Map.member check). All bulk (one lock-pair copy), never per-uuid in the hot loop. */

/* RESOLVED: the raw 16-byte UUIDs of every live registered mesh handle. ONE bulk
 * copy under g_live_mesh_mutex (C1 MAJOR-1 — not N c_mesh_lookup_by_uuid calls).
 * Writes up to maxOut UUIDs; returns the TOTAL (>= written when capped → caller
 * grows + retries, mirroring snapshotResolved). Render-thread bulk read. */
uint32_t mesh_snapshot_resolved_impl(uint8_t* outBuf, uint32_t maxOut) {
    g_meshSnapCalls.fetch_add(1, std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    uint32_t written = 0;
    for (const auto& kv : g_mesh_by_uuid) {
        if (outBuf && written < maxOut) {
            std::memcpy(outBuf + static_cast<size_t>(written) * 16, kv.first.data, 16);
            ++written;
        }
    }
    return static_cast<uint32_t>(g_mesh_by_uuid.size());
}

/* ---- R1 (arc-1c): RESOLVED **PAIRS** — the snapshot this file's own comment asked for
 *
 * mesh_snapshot_resolved_impl above holds g_live_mesh_mutex ONCE, walks the whole map,
 * and then returns only the 16-byte UUIDs — forcing every caller into exactly the "N
 * c_mesh_lookup_by_uuid calls" its comment disowns. Two hot render-path loops did that:
 * the refeed own-walk (~4.3k/frame, one acquire per resident mesh) and skBuildHead's
 * gate-2 residency re-check (2.5-6k/frame, one acquire per rigged candidate) = 7-10k
 * acquire/release round trips per MOTION frame on a mutex decode + tier workers contend.
 *
 * This emits (uuid, handle) from the SAME single hold. Parallel output arrays keep the
 * uuid buffer byte-identical to the caller's existing one, so the C arm and the F arm
 * differ only in whether outH is consulted.
 *
 * ⛔ BORROWED, NOT RETAINED — AND HELD LONGER THAN A LOOKUP'S RESULT IS.
 * These handles carry mesh_lookup_by_uuid_impl's lifetime contract, and the caller keeps
 * them for a whole build (~11 ms) instead of one dereference. That is safe for exactly
 * ONE reason: a handle is freed only at refcount->0 in mesh_buffers_release_impl, and
 * EVERY path there is RENDER-THREAD-ONLY (tier-finalize drain via prepareFrame; the
 * tier-transition + atlas-compaction drains via the frame-body FFI; force_finalize_all
 * and mesh_release_all on TP; MeshCache.hs's snapshotMeshCache + evictWarmOldest, both
 * render-thread-only). A render thread inside its own build cannot simultaneously be in
 * a release site, so nothing in this snapshot can be freed before the caller is done.
 * Decode/tier workers only CREATE and REGISTER (map inserts / overwrites), which can make
 * the snapshot STALE but never DANGLING — a missing entry reads as not-resident and the
 * candidate is skipped and retried, which is the conservative direction.
 * DO NOT move any release to a worker without retaining across this window — the same
 * sentence MeshCache.hs:929 has carried since C4, now load-bearing for ~11 ms. */
uint32_t mesh_snapshot_resolved_pairs_impl(uint8_t* outUuid, MeshBuffersC_S** outH,
                                           uint32_t maxOut) {
    g_meshSnapCalls.fetch_add(1, std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    uint32_t written = 0;
    for (const auto& kv : g_mesh_by_uuid) {
        if (written < maxOut) {
            if (outUuid) std::memcpy(outUuid + static_cast<size_t>(written) * 16,
                                     kv.first.data, 16);
            if (outH)    outH[written] = kv.second;
            ++written;
        }
    }
    return static_cast<uint32_t>(g_mesh_by_uuid.size());
}

/* ---- C4 cache-migration: mesh worker CLAIM set impls (mirror C1 tryClaim) ----
 * All take ONLY the LEAF g_mesh_claim_mutex; NONE read g_live_meshes/g_mesh_by_uuid. */

uint8_t mesh_try_claim_impl(const uint8_t* uuid) {
    static const uint8_t nullUUID[16] = {};
    if (std::memcmp(uuid, nullUUID, 16) == 0) return 0u;  /* never claim the null UUID */
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    return g_mesh_claimed.insert(toMeshUUID(uuid)).second ? 1u : 0u;  /* 1 iff not already claimed */
}

void mesh_release_claim_impl(const uint8_t* uuid) {
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    g_mesh_claimed.erase(toMeshUUID(uuid));
}

void mesh_clear_claims_impl(void) {
    /* TP: a stale old-region claim must not block the new region's fetch. Also clear
     * the terminal-DROP set on TP (the new region may re-attempt any uuid the old
     * region gave up on, under a different asset/pressure state — mirrors C1). */
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    g_mesh_claimed.clear();
    g_mesh_dropped.clear();
}

uint32_t mesh_snapshot_inflight_impl(uint8_t* outBuf, uint32_t maxOut) {
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    uint32_t written = 0;
    for (const auto& id : g_mesh_claimed) {
        if (outBuf && written < maxOut) {
            std::memcpy(outBuf + static_cast<size_t>(written) * 16, id.data, 16);
            ++written;
        }
    }
    return static_cast<uint32_t>(g_mesh_claimed.size());
}

/* ---- C4 cache-migration: mesh terminal-DROP set impls (mirror C1 perm-drop) --- */

void mesh_mark_dropped_impl(const uint8_t* uuid) {
    static const uint8_t nullUUID[16] = {};
    if (std::memcmp(uuid, nullUUID, 16) == 0) return;
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    g_mesh_dropped.insert(toMeshUUID(uuid));
}

uint32_t mesh_snapshot_dropped_impl(uint8_t* outBuf, uint32_t maxOut) {
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    uint32_t written = 0;
    for (const auto& id : g_mesh_dropped) {
        if (outBuf && written < maxOut) {
            std::memcpy(outBuf + static_cast<size_t>(written) * 16, id.data, 16);
            ++written;
        }
    }
    return static_cast<uint32_t>(g_mesh_dropped.size());
}

/* [MUDDY P v3 DROP] see mesh_cache.h: per-uuid membership of the set above, ONE g_mesh_claim_mutex hold. */
void mesh_dropped_mask_impl(const uint8_t* uuids, uint32_t n, uint8_t* out) {
    if (!uuids || !out || n == 0u) return;
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    for (uint32_t i = 0; i < n; ++i)
        out[i] = g_mesh_dropped.count(toMeshUUID(uuids + static_cast<size_t>(i) * 16)) ? 1u : 0u;
}

void mesh_clear_dropped_impl(void) {
    std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
    g_mesh_dropped.clear();
}
/* ---- MESHPUMP-RELOCATE rung 6 (2026-09-09): the pump's `needed` filter -----------
 * requestMeshesPump (MeshCache.hs) copied THREE engine sets (resolved / claimed+staged /
 * dropped, thousands of uuids each) into Haskell Sets on every republish fire (a third of
 * frames on main: reqMeshMs 5.7 ms mean, p99 35, present in 87% of the >150 ms frames)
 * only to answer, per wanted uuid, "is it new / in flight / dropped / in frustum". The
 * engine answers those here from its own containers, one hash probe each, and hands back
 * a mask in the caller's order. PIN_RENDER (render thread; worker containers read under
 * their own locks). No handle is retained. */
extern "C" RENDERER_API uint32_t mesh_frustum_resident_mask(const uint8_t* uuids, uint32_t n,
                                                            uint8_t* outMask);
/* [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness stash: the last filter call's NEEDED uuids (wanted order) and the
 * uuids the parked-bytes brake alone kept out (in frustum, new, parkOver), raw 16 B each. The pump commits them, with
 * its published count and budget reason, as ONE decision epoch (avatar_wait.cpp engine_budget_mesh_pump); nothing
 * per-uuid here beyond the append. PIN_RENDER. */
static std::vector<uint8_t> g_pumpStashNeeded, g_pumpStashParked;
void mesh_pump_stash_swap_impl(std::vector<uint8_t>& needed, std::vector<uint8_t>& parked) {
    g_pumpStashNeeded.swap(needed);
    g_pumpStashParked.swap(parked);
}
/* [LADDER-LOAD lane-LB 2026-10-10] the last filter call's in-frustum-OK wanted uuids + the call count. PIN_RENDER. */
static std::vector<TexUUID> g_pumpLoadFpWanted;
static uint64_t g_pumpLoadCalls = 0;
void mesh_pump_load_probe_impl(uint32_t* fpWanted, uint32_t* resident, uint32_t* dropped, uint64_t* calls) {
    uint32_t res = 0, drp = 0;
    {
        std::lock_guard<std::mutex> lk(g_live_mesh_mutex);
        for (const auto& u : g_pumpLoadFpWanted) if (g_mesh_by_uuid.count(u)) ++res;
    }
    {
        std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
        for (const auto& u : g_pumpLoadFpWanted) if (g_mesh_dropped.count(u)) ++drp;
    }
    if (fpWanted) *fpWanted = (uint32_t)g_pumpLoadFpWanted.size();
    if (resident) *resident = res;
    if (dropped) *dropped = drp;
    if (calls) *calls = g_pumpLoadCalls;
}
uint32_t mesh_pump_filter_impl(const uint8_t* wanted, uint32_t n,
                               const uint8_t* admit, uint32_t nAdmit,
                               const uint8_t* retry, uint32_t nRetry,
                               uint32_t useFpGate, uint32_t parkOver,
                               uint8_t* outMask, uint32_t* outResolvedN,
                               uint32_t* outInflightN, uint32_t* outFpN) {
    if (outResolvedN) *outResolvedN = 0;
    if (outInflightN) *outInflightN = 0;
    if (outFpN) *outFpN = 0;
    g_pumpStashNeeded.clear(); g_pumpStashParked.clear();   /* [M6k-W2] this call's witness lists */
    g_pumpLoadFpWanted.clear(); ++g_pumpLoadCalls;           /* [LADDER-LOAD] */
    if (!outMask || n == 0) {
        /* still report the counts the Haskell telemetry prints */
        { std::lock_guard<std::mutex> lk(g_live_mesh_mutex); if (outResolvedN) *outResolvedN = (uint32_t)g_mesh_by_uuid.size(); }
        return 0;
    }
    std::unordered_set<TexUUID, TexUUIDHasher> admitSet, retrySet, stagedSet;
    for (uint32_t i = 0; i < nAdmit; ++i) admitSet.insert(toMeshUUID(admit + (size_t)i * 16));
    for (uint32_t i = 0; i < nRetry; ++i) retrySet.insert(toMeshUUID(retry + (size_t)i * 16));
    /* flags per wanted index: bit0 resolved, bit1 inflight (claimed|staged), bit2 dropped, bit3 fp */
    std::vector<uint8_t> flags(n, 0);
    {   /* staged uuids: snapshot the (small) queue under its leaf lock, then probe */
        std::vector<uint8_t> stagedBuf;
        uint32_t tot = mesh_staging_snapshot_uuids_impl(nullptr, 0);
        if (tot) {
            stagedBuf.resize((size_t)tot * 16 + 16 * 64);
            uint32_t cap = (uint32_t)(stagedBuf.size() / 16);
            uint32_t got = mesh_staging_snapshot_uuids_impl(stagedBuf.data(), cap);
            uint32_t use = got < cap ? got : cap;
            for (uint32_t i = 0; i < use; ++i) stagedSet.insert(toMeshUUID(stagedBuf.data() + (size_t)i * 16));
        }
    }
    uint32_t resolvedN = 0, claimedN = 0, stagedNotClaimed = 0;
    {
        std::lock_guard<std::mutex> lk(g_live_mesh_mutex);
        resolvedN = (uint32_t)g_mesh_by_uuid.size();
        for (uint32_t i = 0; i < n; ++i)
            if (g_mesh_by_uuid.count(toMeshUUID(wanted + (size_t)i * 16))) flags[i] |= 1u;
    }
    {
        std::lock_guard<std::mutex> clk(g_mesh_claim_mutex);
        claimedN = (uint32_t)g_mesh_claimed.size();
        for (const auto& sid : stagedSet) if (!g_mesh_claimed.count(sid)) ++stagedNotClaimed;
        for (uint32_t i = 0; i < n; ++i) {
            const TexUUID u = toMeshUUID(wanted + (size_t)i * 16);
            if (g_mesh_claimed.count(u) || stagedSet.count(u)) flags[i] |= 2u;
            if (g_mesh_dropped.count(u)) flags[i] |= 4u;
        }
    }
    uint32_t fpN = 0;
    if (useFpGate) {
        std::vector<uint8_t> fpMask(n, 0);
        fpN = mesh_frustum_resident_mask(wanted, n, fpMask.data());
        for (uint32_t i = 0; i < n; ++i) if (fpMask[i]) flags[i] |= 8u;
    }
    uint32_t needed = 0;
    for (uint32_t i = 0; i < n; ++i) {
        const uint8_t f = flags[i];
        const bool resolved = (f & 1u) != 0, inflight = (f & 2u) != 0, dropped = (f & 4u) != 0;
        const bool inFrustumOK = !useFpGate || fpN == 0 || (f & 8u) != 0
                              || admitSet.count(toMeshUUID(wanted + (size_t)i * 16)) != 0;
        const bool isNew = !resolved && !inflight && !dropped;
        const bool retryable = !dropped && retrySet.count(toMeshUUID(wanted + (size_t)i * 16)) != 0;
        const bool need = inFrustumOK && ((isNew && !parkOver) || retryable);
        if (inFrustumOK) g_pumpLoadFpWanted.push_back(toMeshUUID(wanted + (size_t)i * 16));   /* [LADDER-LOAD] */
        outMask[i] = need ? 1u : 0u;
        if (need) ++needed;
        const uint8_t* w16 = wanted + (size_t)i * 16;                                     /* [M6k-W2] witness stash */
        if (need) g_pumpStashNeeded.insert(g_pumpStashNeeded.end(), w16, w16 + 16);
        else if (parkOver && inFrustumOK && isNew) g_pumpStashParked.insert(g_pumpStashParked.end(), w16, w16 + 16);
    }
    if (outResolvedN) *outResolvedN = resolvedN;
    if (outInflightN) *outInflightN = claimedN + stagedNotClaimed;
    if (outFpN) *outFpN = fpN;
    return needed;
}

/* ---- [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's per-uuid membership flags ----------
 * MeshCache.hs runMeshRedrive copied FOUR engine sets (resolved ~5.5k, claimed, staged, dropped) into
 * Haskell Sets every 30th frame, plus one fp mask crossing, only to ask per wanted uuid "is it in set X".
 * Measured BoxName (split leg, 182 passes): 9.21 ms per pass, 69 % in those Set builds + the mask.
 * Here: outFlags[i] = bit0 resolved (g_mesh_by_uuid) | bit1 claimed (g_mesh_claimed) | bit2 staged
 * (staging queue) | bit3 dropped (g_mesh_dropped) | bit4 fp member (g_fpMids, only for i < nFp).
 * LOCKS (Envy READ ADB7BB66 rider 1: no lock is held longer than today's snapshot of the same container).
 * Each container is COPIED by the SAME snapshot impl runMeshRedrive called through goSnap, with the same
 * grow-and-retry (16384 first, then total + 1024), so every lock hold IS today's hold. The lock drops, and the
 * COPY is probed with no lock held. No lock is nested; no lock is held across the probe walk.
 *   resolved: mesh_snapshot_resolved_impl     (g_live_mesh_mutex, alone)  -> copy, probe the copy
 *   claimed : mesh_snapshot_inflight_impl     (g_mesh_claim_mutex, alone) -> copy, probe the copy
 *   staged  : mesh_staging_snapshot_uuids_impl (staging leaf, alone)      -> copy, probe the copy
 *   dropped : mesh_snapshot_dropped_impl      (g_mesh_claim_mutex, alone) -> copy, probe the copy
 *   fp      : mesh_frustum_resident_mask      (render-thread g_fpMids, no lock), as fpEngineMaskSubset did
 * ORDER = today's Haskell order (resolved, claimed, staged, dropped, then fp), so the worker-race windows are
 * today's. PIN_RENDER: render thread only (runMeshRedrive); the static scratch below relies on that.
 * No handle is retained. Returns n; the export's catch returns 0xFFFFFFFF = the Haskell arm runs instead. */
static void redrive_snap(uint32_t (*fn)(uint8_t*, uint32_t), std::vector<uint8_t>& buf,
                         std::unordered_set<TexUUID, TexUUIDHasher>& out) {
    uint32_t cap = 16384;
    uint32_t total = 0;
    for (;;) {
        if (buf.size() < (size_t)cap * 16) buf.resize((size_t)cap * 16);
        total = fn(buf.data(), cap);
        if (total <= cap) break;
        cap = total + 1024;
    }
    out.clear();
    out.reserve(total);
    for (uint32_t i = 0; i < total; ++i) out.insert(toMeshUUID(buf.data() + (size_t)i * 16));
}

uint32_t mesh_redrive_flags_impl(const uint8_t* uuids, uint32_t n, uint32_t nFp,
                                 uint8_t* outFlags, uint32_t* outFpN) {
    static std::vector<uint8_t> s_buf;   /* PIN_RENDER scratch (render thread only) */
    static std::unordered_set<TexUUID, TexUUIDHasher> s_res, s_clm, s_stg, s_drp;
    if (nFp > n) nFp = n;
    redrive_snap(mesh_snapshot_resolved_impl, s_buf, s_res);
    redrive_snap(mesh_snapshot_inflight_impl, s_buf, s_clm);
    redrive_snap(mesh_staging_snapshot_uuids_impl, s_buf, s_stg);
    redrive_snap(mesh_snapshot_dropped_impl, s_buf, s_drp);
    if (outFlags) {
        for (uint32_t i = 0; i < n; ++i) {
            const TexUUID u = toMeshUUID(uuids + (size_t)i * 16);
            uint8_t f = 0;
            if (s_res.count(u)) f |= 1u;
            if (s_clm.count(u)) f |= 2u;
            if (s_stg.count(u)) f |= 4u;
            if (s_drp.count(u)) f |= 8u;
            outFlags[i] = f;
        }
    }
    uint32_t fpN = 0;
    if (outFlags && nFp > 0) {
        std::vector<uint8_t> fpMask(nFp, 0);
        fpN = mesh_frustum_resident_mask(uuids, nFp, fpMask.data());
        for (uint32_t i = 0; i < nFp; ++i) if (fpMask[i]) outFlags[i] |= 16u;
    } else {
        fpN = mesh_frustum_resident_mask(nullptr, 0, nullptr);   /* returns the fp size only */
    }
    if (outFpN) *outFpN = fpN;
    return n;
}

/* ---- C3 cache-migration: mesh worker->render STAGING QUEUE impls -------------
 * All take ONLY g_mesh_staging_mutex (LEAF, alone). The drain holds it ONLY to pop
 * the batch; the heavy decode happens on the render thread AFTER the lock drops. */

static uint8_t meshStagingPushOwned(const uint8_t* uuid, const uint8_t* bytes,
                                    uint32_t len, uint32_t sourceLen,
                                    uint32_t gen, uint8_t payloadKind) {
    if (!uuid || !bytes || len == 0 ||
        payloadKind > MESH_PAYLOAD_CPU_BLOB) return 0u;
    const uint64_t cap_bytes = mesh_staging_cap_bytes();
    const uint32_t cap_depth = mesh_staging_cap_depth();
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    /* Hard caps (the task#20 OOM guard + the fast depth hard-stop). Reject => the
     * worker pauses (threadDelay) and retries; it does NOT re-fetch while full. */
    const uint64_t retained = g_mesh_staging_bytes.load(std::memory_order_relaxed);
    if (cap_bytes > 0 &&
        (static_cast<uint64_t>(len) > cap_bytes ||
         retained > cap_bytes - static_cast<uint64_t>(len))) {
        g_mesh_staging_refused[toMeshUUID(uuid)] = meshStagingNowMs();   /* [M6k-W2] witness: a budget refusal */
        return 0u;
    }
    if (cap_depth > 0 && g_mesh_staging.size() >= cap_depth) {
        g_mesh_staging_refused[toMeshUUID(uuid)] = meshStagingNowMs();   /* [M6k-W2] */
        return 0u;
    }
    StagedNode node;
    std::memcpy(node.uuid, uuid, 16);
    node.bytes.assign(bytes, bytes + len);   /* COPY into engine memory (caller may free its BS) */
    node.source_len = sourceLen;
    node.gen = gen;
    node.payload_kind = payloadKind;
    g_mesh_staging.push_back(std::move(node));
    g_mesh_staging_bytes.fetch_add(len, std::memory_order_relaxed);
    return 1u;
}

/* PIN_SEQ(initial-mesh-create): legacy raw queue commit. Values 0/1 retain their
 * original byte-32 meaning and source telemetry remains the raw payload length. */
uint8_t mesh_staging_push_impl(const uint8_t* uuid, const uint8_t* bytes,
                               uint32_t len, uint32_t gen, uint8_t is_unparseable) {
    return meshStagingPushOwned(
        uuid, bytes, len, len, gen,
        is_unparseable ? MESH_PAYLOAD_RAW_HASKELL : MESH_PAYLOAD_RAW_ENGINE);
}

/* PIN_SEQ(initial-mesh-create): Step-2 packed completion submit. This queue is a
 * lossless ownership seam, not a second parser: validation remains at the later
 * completion/apply boundary, so a sabotage byte reaches the production parser. */
uint8_t mesh_staging_push_prepared_impl(const uint8_t* uuid, const uint8_t* blob,
                                        uint32_t blob_len, uint32_t source_len,
                                        uint32_t gen) {
    return meshStagingPushOwned(uuid, blob, blob_len, source_len, gen,
                                MESH_PAYLOAD_CPU_BLOB);
}

uint32_t mesh_staging_drain_impl(uint32_t out_cap, MeshStagedItem* out) {
    if (!out || out_cap == 0) return 0u;
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    uint32_t n = 0;
    while (n < out_cap && !g_mesh_staging.empty()) {
        try {
            StagedNode& node = g_mesh_staging.front();
            const uint32_t len = static_cast<uint32_t>(node.bytes.size());
            /* PIN_SEQ(initial-mesh-create): establish the outstanding map node BEFORE
             * moving the queued allocation. try_emplace may allocate and throw; until
             * it succeeds the queue node remains authoritative and the retained-byte
             * count is exact. No renderer/registry call occurs under this leaf lock. */
            uint8_t* buf = nullptr;
            decltype(g_mesh_staging_outstanding)::iterator ownerIt;
            if (mesh_staging_zero_copy_enabled()) {
                buf = node.bytes.data();
                auto inserted = g_mesh_staging_outstanding.try_emplace(buf);
                if (!inserted.second) break; /* impossible live-pointer collision: keep queued */
                ownerIt = inserted.first;
                ownerIt->second = std::move(node);
            } else {
                StagedNode copy = node; /* a throw leaves the queued owner unchanged */
                buf = copy.bytes.data();
                auto inserted = g_mesh_staging_outstanding.try_emplace(buf);
                if (!inserted.second) break;
                ownerIt = inserted.first;
                ownerIt->second = std::move(copy);
            }
            const StagedNode& owned = ownerIt->second;
            std::memcpy(out[n].uuid, owned.uuid, 16);
            out[n].bytes = buf;
            out[n].len = len;
            out[n].gen = owned.gen;
            out[n].payload_kind = owned.payload_kind;
            std::memset(out[n]._pad, 0, sizeof(out[n]._pad));
            out[n].source_len = owned.source_len;
            g_mesh_staging.pop_front();
            ++n;
        } catch (...) {
            /* Return the committed prefix. The current queue owner was not moved,
             * so the caller can consume out[0..n) without losing any ownership. */
            break;
        }
    }
    return n;
}

uint8_t mesh_staging_requeue_prepared_impl(uint8_t* bytes) {
    if (!bytes) return 0u;
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    auto it = g_mesh_staging_outstanding.find(bytes);
    if (it == g_mesh_staging_outstanding.end()) return 0u;
    /* PIN_SEQ(initial-mesh-create): commit the possibly-allocating deque insert
     * before erasing the authoritative outstanding owner. StagedNode's move is
     * statically proven noexcept, so allocation failure leaves the map node whole. */
    if (mesh_staging_zero_copy_enabled())
        g_mesh_staging.push_back(std::move(it->second));
    else
        g_mesh_staging.push_back(it->second);
    g_mesh_staging_outstanding.erase(it);
    return 1u;
}

void mesh_staging_requeue_impl(const uint8_t* uuid, uint8_t* bytes,
                               uint32_t len, uint32_t gen, uint8_t is_unparseable) {
    /* Registry metadata is authoritative. Keeping the legacy parameters in this
     * ABI does not give a caller permission to rewrite UUID/gen/kind on requeue. */
    (void)uuid; (void)len; (void)gen; (void)is_unparseable;
    (void)mesh_staging_requeue_prepared_impl(bytes);
}

void mesh_staging_free_impl(uint8_t* bytes) {
    if (!bytes) return;
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    auto it = g_mesh_staging_outstanding.find(bytes);
    if (it != g_mesh_staging_outstanding.end()) {
        g_mesh_staging_bytes.fetch_sub(it->second.bytes.size(), std::memory_order_relaxed);
        g_mesh_staging_outstanding.erase(it);
    }
}

void mesh_staging_clear_impl(void) {
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    /* Drop only the QUEUED nodes; subtract their bytes from the counter. The
     * outstanding (drained, render-owned) buffers remain counted until the render
     * frees them (the drain's gen-guard frees stale-gen items; the commit frees the
     * rest) — so the counter after this == the outstanding-sum. */
    uint64_t queuedBytes = 0;
    for (const StagedNode& node : g_mesh_staging) queuedBytes += node.bytes.size();
    g_mesh_staging.clear();
    g_mesh_staging_bytes.fetch_sub(queuedBytes, std::memory_order_relaxed);
}

uint64_t mesh_staging_bytes_impl(void) {
    return g_mesh_staging_bytes.load(std::memory_order_relaxed);
}

uint32_t mesh_staging_depth_impl(void) {
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    return static_cast<uint32_t>(g_mesh_staging.size());
}

uint32_t mesh_snapshot_staged_impl(uint8_t* out, uint32_t cap) {
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    uint32_t n=0;
    auto emit=[&](const StagedNode& node) { if(out && n<cap) std::memcpy(out+16*n,node.uuid,16); ++n; };
    for(const auto& node:g_mesh_staging) emit(node);
    for(const auto& kv:g_mesh_staging_outstanding) emit(kv.second);
    return n;
}

uint32_t mesh_staging_refused_snapshot_impl(uint8_t* out, uint32_t cap, uint32_t maxAgeMs) {
    /* [M6k-W2 lane M 10-02] see g_mesh_staging_refused. Returns the total; drops stamps older than maxAgeMs. */
    const int64_t now = meshStagingNowMs();
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    uint32_t n = 0;
    for (auto it = g_mesh_staging_refused.begin(); it != g_mesh_staging_refused.end(); ) {
        if (now - it->second > static_cast<int64_t>(maxAgeMs)) { it = g_mesh_staging_refused.erase(it); continue; }
        if (out && n < cap) std::memcpy(out + 16 * static_cast<size_t>(n), it->first.data, 16);
        ++n; ++it;
    }
    return n;
}

uint8_t mesh_staging_ownership_snapshot_impl(MeshStagingOwnership* out) {
    if (!out) return 0u;
    /* FREE reader. Every owner-set writer updates the byte counter while holding
     * this same leaf mutex, so all three POD fields describe one coherent state. */
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    out->queued_owners = static_cast<uint64_t>(g_mesh_staging.size());
    out->outstanding_owners =
        static_cast<uint64_t>(g_mesh_staging_outstanding.size());
    out->retained_bytes = g_mesh_staging_bytes.load(std::memory_order_relaxed);
    return 1u;
}

/* C4 cache-migration: snapshot the UUIDs of the QUEUED-but-undrained staged nodes.
 * The requestMeshesPump in-flight filter MUST fold these — a uuid that has been
 * fetched + pushed (claim released at push-accept) but not yet drained into
 * g_mesh_by_uuid is neither claimed nor resolved, so without this it would be
 * re-published → re-fetched → a re-decode storm. Emit the FRONT-to-back queued
 * uuids WITHOUT popping. Bulk read under the SAME LEAF g_mesh_staging_mutex. */
uint32_t mesh_staging_snapshot_uuids_impl(uint8_t* outBuf, uint32_t maxOut) {
    std::lock_guard<std::mutex> lock(g_mesh_staging_mutex);
    uint32_t written = 0;
    for (const StagedNode& node : g_mesh_staging) {
        if (outBuf && written < maxOut) {
            std::memcpy(outBuf + static_cast<size_t>(written) * 16, node.uuid, 16);
            ++written;
        }
    }
    return static_cast<uint32_t>(g_mesh_staging.size());
}

void mesh_cache_drain_pending_tier_transitions_impl(uint32_t demote_budget,
                                                     uint32_t promote_budget) {
    /* Apply per-frame budgets if caller passed 0 (use env-tunable defaults).
     * Haskell calls with 0 0 (MeshEviction.hs:957) so these govern. */
    /* ⚠ WALL-CLOCK BOUND ON THE TIER DRAIN (2026-08-01, follow-up).
     *
     * The count budget (8 demotes / 4 promotes) rests on an assumption that was
     * never checked: that a transition is cheap. It is not, at load-in. The first
     * armed run of the pass-anatomy witness printed
     *
     *   [ATLAS-TRIGGER] PASS drMs=200.49 carveMs=0.00 drainMs=200.49 budgetMs=3
     *
     * — 200 ms in the DRAIN with the carve inert, i.e. ~25 ms per transition. The
     * cost is Renderer_TierProcessTransitions -> allocAtlasSlotForTier, which at
     * load-in can have to mint a whole new host/device atlas buffer (vkCreateBuffer
     * + vkAllocateMemory) under atlas.mutex. A budget denominated in COUNT cannot
     * see that, and 12 transitions x 25 ms is a 200 ms frame no matter how small
     * the count is.
     *
     * So the drain now spends WHAT THE CARVE LEFT of the same pass budget, one
     * transition at a time, and carries the rest — the same deadline, the same
     * deferral idiom, the same witnesses.
     *
     * ONLY ON THE PER-FRAME PATH. The TP-boundary flush (renderer_api.cpp:809)
     * passes UINT32_MAX/UINT32_MAX precisely because the queues MUST be empty
     * before the ImagePool vkDeviceWaitIdle — time-bounding that would reopen the
     * cross-region AV window it was added to close. The per-frame caller passes
     * 0/0 ("use engine defaults"), and that is the discriminator. Captured BEFORE
     * the defaults overwrite the parameters. */
    const bool timeBounded = (demote_budget == 0u && promote_budget == 0u);
    if (demote_budget == 0u)  demote_budget  = tam_demote_budget();
    if (promote_budget == 0u) promote_budget = tam_promote_budget();

    g_tier_drain_call_count.fetch_add(1, std::memory_order_relaxed);
    /* Consume the carve's cost for THIS pass (exchange-to-zero so the TP-boundary
     * caller, which no carve precedes, reads 0 rather than a stale number). */
    const double   carveMsThisPass = g_atlas_carve_last_ms.exchange(0.0, std::memory_order_relaxed);
    const uint32_t passBudgetMs    = atlas_consolidate_budget_ms();
    const long long passBudgetUs   = static_cast<long long>(passBudgetMs) * 1000ll;
    const long long carveUs        = static_cast<long long>(carveMsThisPass * 1000.0);
    /* What the carve left. Can be zero — a transition still runs (see below). */
    const long long tierBudgetUs   = (passBudgetUs > carveUs) ? (passBudgetUs - carveUs) : 0ll;
    const auto tierDrainStart = std::chrono::steady_clock::now();
    auto tierElapsedUs = [&tierDrainStart]() -> long long {
        return std::chrono::duration_cast<std::chrono::microseconds>(
                   std::chrono::steady_clock::now() - tierDrainStart).count();
    };
    uint32_t tierDeferred = 0u;   /* transitions taken but not attempted this pass */
    struct TierDrainTimer {
        const std::chrono::steady_clock::time_point& t0;
        const double&   carveMs;
        const uint32_t& budgetMs;
        const uint32_t& deferred;
        ~TierDrainTimer() {
            const double ms = std::chrono::duration_cast<std::chrono::microseconds>(
                                  std::chrono::steady_clock::now() - t0).count() / 1000.0;
            /* ONE line for the whole `dr` span: carve + drain. Emitted here because
             * this runs LAST in the wrapper (renderer_c_api.cpp runs the compaction
             * pass first), so both halves are known.
             *
             * `over=` counts ANY COMPONENT over the pass budget, not just the carve.
             * The first version asked only `carveMs > budget`, which is how
             * drMs=200.49 printed beside over=0 — a witness that reports a 200 ms
             * frame as within budget is worse than no witness, because it launders
             * the number. Same defect class as the throttle that never fired. */
            const double passMs = carveMs + ms;
            const bool over = (passMs  > (double)budgetMs) ||
                              (carveMs > (double)budgetMs) ||
                              (ms      > (double)budgetMs);
            if (passMs >= 2.0 || over) {
                std::fprintf(stdout,
                    "[ATLAS-TRIGGER] PASS drMs=%.2f carveMs=%.2f drainMs=%.2f "
                    "budgetMs=%u over=%d who=%s | tierDefer=%u pendD=%u pendP=%u "
                    "demoteDone=%llu promoteDone=%llu tierDeferCum=%llu\n",
                    passMs, carveMs, ms, budgetMs, over ? 1 : 0,
                    !over ? "-" : (ms > carveMs ? "drain" : "carve"),
                    deferred,
                    mesh_cache_get_pending_demote_count_impl(),
                    mesh_cache_get_pending_promote_count_impl(),
                    (unsigned long long)g_demote_completed_total.load(std::memory_order_relaxed),
                    (unsigned long long)g_promote_completed_total.load(std::memory_order_relaxed),
                    (unsigned long long)g_tier_deferred_total.load(std::memory_order_relaxed));
                std::fflush(stdout);
            }
        }
    } tierDrainTimer{ tierDrainStart, carveMsThisPass, passBudgetMs, tierDeferred };

    /* [M1-PF lane M 10-03] (B)+(A) before the pop, per-frame path only: size the promote count budget
     * from the backlog and rank/order the pending promotes (see the block at g_tier_drain_call_count).
     * Outside a backlog episode, under NEGCTL and on the TP flush the budget comes back unchanged and
     * the queue is left as it is. */
    PfPassStats pfStats;
    if (timeBounded)
        promote_budget = pf_prepare_promotes(promote_budget,
                                             g_tier_drain_call_count.load(std::memory_order_relaxed), pfStats);

    /* Pull up to N entries from each queue under a single mutex acquisition;
     * release the lock before issuing the (S3+) GPU copies. */
    std::vector<PendingTierTransition> demote_batch;
    std::vector<PendingTierTransition> promote_batch;
    uint32_t starved_demotes  = 0u;
    uint32_t starved_promotes = 0u;
    {
        std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
        const uint32_t take_d = (uint32_t)g_pending_demotes.size() < demote_budget
            ? (uint32_t)g_pending_demotes.size() : demote_budget;
        uint32_t take_p = (uint32_t)g_pending_promotes.size() < promote_budget
            ? (uint32_t)g_pending_promotes.size() : promote_budget;
        if (pfStats.episode) take_p = pf_extend_take_locked(take_p, promote_budget, pfStats);   /* [M1-PF] (A) */
        starved_demotes  = (uint32_t)g_pending_demotes.size()  - take_d;
        starved_promotes = (uint32_t)g_pending_promotes.size() - take_p;
        demote_batch.assign(g_pending_demotes.begin(),
                            g_pending_demotes.begin() + take_d);
        g_pending_demotes.erase(g_pending_demotes.begin(),
                                g_pending_demotes.begin() + take_d);
        promote_batch.assign(g_pending_promotes.begin(),
                             g_pending_promotes.begin() + take_p);
        g_pending_promotes.erase(g_pending_promotes.begin(),
                                 g_pending_promotes.begin() + take_p);
    }
    if (starved_demotes > 0u)  g_demote_starved_total.fetch_add(starved_demotes,  std::memory_order_relaxed);
    if (starved_promotes > 0u) g_promote_starved_total.fetch_add(starved_promotes, std::memory_order_relaxed);

    /* Session-42 TAM Warm-tier S3.5: REAL device↔host vkCmdCopyBuffer recording
     * lands in this drain pass. The S2-era stderr TODO canary is replaced by:
     * (a) UMA path = atomic state-only finalize (no copy, allocation, or swap;
     *     the underlying memory is shared between device-atlas and host-atlas
     *     by construction on UMA hardware);
     * (b) DISCRETE path = build a TierTransitionEntry_RAW batch and call
     *     Renderer_TierProcessTransitions which (ASYNC REWORK) allocates target
     *     slots + ENQUEUES the vkCmdCopyBuffer (recorded into the per-frame
     *     command buffer, NO submit/wait). The handle-swap + old-slot destroy +
     *     tier finalize are DEFERRED to mesh_cache_drain_pending_tier_finalize_impl
     *     once the copy's frame fence has passed (FIF-gated, g_destroy_frame_idx).
     *
     * Budget-exhausted events still emit to stderr (kept; cohort-greppable).
     */
    const uint32_t pathv = g_warm_tier_path.load(std::memory_order_acquire);
    const bool isUma = (pathv == HOST_ATLAS_PATH_UMA_UNIFIED);

    if (isUma) {
        /* UMA path: no copy needed. Just finalize tier_state + release the
         * queue retain. Identical to S2 behavior on this path; correct. */
        for (auto& entry : demote_batch) {
            if (!entry.h) continue;
            entry.h->tier_state.store(MESH_TIER_WARM, std::memory_order_release);
            /* DEAD on the active path: UMA demote REQUEST (MIG_UMA_DEMOTE_REQ) CASes + returns
             * WITHOUT enqueueing, so demote_batch is empty on UMA. Kept + counted (reads 0) so
             * attribution proves it, and correct if the warm-tier path is ever switched mid-run. */
            bump_mesh_inv_gen_all(MIG_UMA_DEMOTE_APPLY);
            g_demote_completed_total.fetch_add(1, std::memory_order_relaxed);
            mesh_buffers_release_impl(entry.h);
        }
        for (auto& entry : promote_batch) {
            if (!entry.h) continue;
            entry.h->tier_state.store(MESH_TIER_HOT, std::memory_order_release);
            /* DEAD on the active path (sibling of MIG_UMA_DEMOTE_APPLY): UMA promote REQUEST
             * returns without enqueueing, so promote_batch is empty on UMA. Kept + counted. */
            bump_mesh_inv_gen_all(MIG_UMA_PROMOTE_APPLY);
            g_promote_completed_total.fetch_add(1, std::memory_order_relaxed);
            mesh_buffers_release_impl(entry.h);
        }
    } else {
        /* DISCRETE path: build TierTransitionEntry_RAW batch + invoke engine
         * driver in single-time-commands. The driver does:
         *   - allocate target slot (host-atlas for demote, device-atlas for promote)
         *   - record vkCmdCopyBuffer (one batch covering all entries)
         *   - submit + wait
         *   - update each entry's out_vertex_buffer/out_index_buffer; on
         *     allocation failure sets result=-1 + out=INVALID_BUFFER.
         * After the call returns, we atomically swap MeshBuffersC's handles +
         * destroy the old ones (FIF-deferred) + finalize tier_state. */
        const uint32_t totalEntries = static_cast<uint32_t>(demote_batch.size() + promote_batch.size());
        if (totalEntries > 0u) {
            std::vector<TierTransitionEntry_RAW> raw_entries;
            raw_entries.reserve(totalEntries);
            for (auto& entry : demote_batch) {
                if (!entry.h) continue;
                TierTransitionEntry_RAW r = {};
                r.vertex_buffer_in   = static_cast<BufferHandle>(entry.h->vertex_buffer);
                r.index_buffer_in    = static_cast<BufferHandle>(entry.h->index_buffer);
                r.vertex_buffer_out  = INVALID_BUFFER;
                r.index_buffer_out   = INVALID_BUFFER;
                r.to_host            = 1;   /* demote: device→host */
                /* -2 = NOT ATTEMPTED. Renderer_TierProcessTransitions overwrites
                 * result on every entry it is handed (it sets -1 before doing
                 * anything), so a surviving -2 unambiguously means "the deadline
                 * stopped us before this one" and is distinguishable from -1
                 * ("attempted, allocator refused"). No engine-side change needed. */
                r.result             = -2;
                raw_entries.push_back(r);
            }
            for (auto& entry : promote_batch) {
                if (!entry.h) continue;
                TierTransitionEntry_RAW r = {};
                r.vertex_buffer_in   = static_cast<BufferHandle>(entry.h->vertex_buffer);
                r.index_buffer_in    = static_cast<BufferHandle>(entry.h->index_buffer);
                r.vertex_buffer_out  = INVALID_BUFFER;
                r.index_buffer_out   = INVALID_BUFFER;
                r.to_host            = 0;   /* promote: host→device */
                r.result             = -2;   /* NOT ATTEMPTED — see the demote note */
                raw_entries.push_back(r);
            }

            /* ONE AT A TIME, AGAINST THE PASS DEADLINE (2026-08-01). Was a single
             * batched call over all 12 entries, which is why a 25 ms-per-transition
             * regime produced a 200 ms drain with no way to stop partway.
             *
             * The FIRST transition always runs, whatever the clock says — the carve
             * can legitimately have consumed the entire budget, and a drain that can
             * be reduced to zero work is a drain that can deadlock the tier machine
             * behind a busy carve. One guaranteed transition per pass is the
             * liveness floor; everything after it is discretionary.
             *
             * The un-attempted tail keeps result=-2 and is re-queued below.
             *
             * ⚠ 2026-08-18 (T12FREEZE Fix B): the floor is now CONDITIONAL on the
             * case it was written for. `i > 0u` was unconditional, so the ONE
             * transition that was never time-checked was the first transition of
             * the process — which is the only one that ever cost a second and a
             * third (`_T12FREEZE_DIAGNOSIS_2026-08-18.md` §4). The floor's own
             * justification names the carve: "the carve can legitimately have
             * consumed the entire budget". So exempt i == 0 only when the carve
             * ACTUALLY consumed it (carveUs >= passBudgetUs, i.e. tierBudgetUs
             * clamped to 0). When the carve left budget, the first transition
             * faces the same deadline as every other.
             *
             * ⚠ HONEST SCOPE — this edit is NEARLY INERT and must not be sold as
             * the tail fix. Measured on the 2,924 [ATLAS-TRIGGER] PASS lines in
             * C:\babygirl_strain816 before the edit: 13 passes (0.4 %) have
             * carveMs >= budgetMs and keep the exemption unchanged; 1,957 have
             * carveMs == 0 exactly. At i == 0 tierElapsedUs() measures only the
             * queue pop + batch build (microseconds), so the newly-applied check
             * can fire ONLY in the narrow window where the carve consumed most —
             * not all — of the budget AND that setup overhead exceeds the
             * remainder (139 passes even have carveMs > half the budget). What
             * this edit buys is that the exemption is no longer UNCONDITIONAL:
             * the one transition nobody could stop was the process's first, and
             * that is the transition that cost 1.35 s. It does NOT close the
             * 3–17 ms drain tail — that tail is a SINGLE transition costing more
             * than the entire budget (P2 p50 = 3.73 ms against a 3 ms budget),
             * which no pre-check can see without a per-transition cost model.
             * See `_ATLASPREWARM_RESULT_2026-08-18.md` §5 for the specced,
             * UNSHIPPED predictive variant and its measured bucket masses. */
            if (!raw_entries.empty()) {
                const size_t nRaw = raw_entries.size();
                const bool carveAteBudget = (carveUs >= passBudgetUs);
                /* [M1-PF lane M 10-03] (J) JOIN-FREE BUDGET. Transition 0 always runs (the floor, or a
                 * clock with nothing spent yet), and its first act is callerMutationBarrier(): when this
                 * drain is the frame's first caller-mutation site, that JOINS the in-flight engine-thread
                 * job (measured 0-19 ms), and the clock above charged the wait to the transitions, so on
                 * a join frame only transition 0 ran. Take the barrier HERE, at the point of the frame
                 * where transition 0 would have taken it, and keep the join (and this pass's rank) out of
                 * the transition budget. The transitions keep the full pass budget, nothing more.
                 * NEGCTL / OPENGIRL_TIER_JOINFREE=0: no hoist, pfExcludeUs = 0 = the old check.
                 * The hoist fires only when transition 0 WOULD run (the old i == 0 condition), and then
                 * transition 0 is guaranteed: the join happens on exactly the passes it happened before. */
                long long pfExcludeUs = pfStats.rankUs;
                bool pfJoined = false;
                if (timeBounded && pf_join_free_on() &&
                    (carveAteBudget || (tierElapsedUs() - pfExcludeUs) < tierBudgetUs)) {
                    const auto tj0 = std::chrono::steady_clock::now();
                    Renderer_TierDrainJoin();
                    pfStats.joinUs = std::chrono::duration_cast<std::chrono::microseconds>(
                                         std::chrono::steady_clock::now() - tj0).count();
                    pfExcludeUs += pfStats.joinUs;
                    g_pf_join_ms_total += static_cast<double>(pfStats.joinUs) / 1000.0;
                    pfJoined = true;
                }
                const auto tLoop0 = std::chrono::steady_clock::now();
                for (size_t i = 0u; i < nRaw; ++i) {
                    const bool floorExempt = (i == 0u && (carveAteBudget || pfJoined));
                    if (timeBounded && !floorExempt && (tierElapsedUs() - pfExcludeUs) >= tierBudgetUs) break;
                    Renderer_TierProcessTransitions(&raw_entries[i], 1u);
                }
                pfStats.tierUs = std::chrono::duration_cast<std::chrono::microseconds>(
                                     std::chrono::steady_clock::now() - tLoop0).count();
            }

            /* Apply per-entry results. ASYNC REWORK: the engine driver now only
             * ALLOCATES the dst slot + ENQUEUES the vkCmdCopyBuffer descriptor
             * (recorded into the per-frame command buffer later, completed after
             * the frame fence). So r.result==0 means "alloc+enqueue OK" — we DEFER
             * the handle-swap + old-slot destroy + tier finalize to the FIF-gated
             * finalize drain (the handle still points at the live SOURCE slot, so
             * draws this frame and next read valid geometry). On alloc failure
             * (no copy enqueued) we revert/re-enqueue + release the retain NOW. */
            std::vector<PendingTierFinalize>   staged;
            std::vector<PendingTierTransition> reenqueue;
            /* Deferred = pulled off the queue, never attempted. They go back to the
             * FRONT of their queue with retain and IN_TRANSIT untouched — which is
             * exactly the state they had while queued, so a re-queue is a no-op on
             * the mesh. NOT counted as starved: starvation means the allocator said
             * no, and conflating the two would make the existing starve counters
             * unreadable the moment this bound engages. */
            std::vector<PendingTierTransition> deferDemotes, deferPromotes;
            staged.reserve(totalEntries);
            uint32_t raw_idx = 0u;
            for (auto& entry : demote_batch) {
                if (!entry.h) continue;
                const TierTransitionEntry_RAW& r = raw_entries[raw_idx++];
                if (r.result == -2) { deferDemotes.push_back(entry); continue; }
                if (r.result == 0 &&
                    r.vertex_buffer_out != INVALID_BUFFER &&
                    r.index_buffer_out  != INVALID_BUFFER) {
                    /* Alloc+enqueue OK: stage an UNSTAMPED finalize (swap to WARM
                     * after the copy fence). Keep IN_TRANSIT + hold the retain. */
                    staged.push_back({ entry.h,
                                       entry.h->vertex_buffer, entry.h->index_buffer,
                                       static_cast<BufferHandle_C>(r.vertex_buffer_out),
                                       static_cast<BufferHandle_C>(r.index_buffer_out),
                                       MESH_TIER_WARM, 0u });
                } else {
                    /* Host-atlas alloc failed: no copy enqueued. Revert HOT (mesh
                     * stays device-resident) + release the queue retain now. */
                    entry.h->tier_state.store(MESH_TIER_HOT, std::memory_order_release);
                    /* KEEP: re-enters HOT from IN_TRANSIT (the demote left HOT at its REQUEST
                     * bump; this revert re-adds it) — observable to the walk. Rare (host-atlas
                     * alloc failure), not a storm contributor. */
                    bump_mesh_inv_gen_j(MIG_DEMOTE_REVERT_HOT, entry.h);
                    g_demote_starved_total.fetch_add(1, std::memory_order_relaxed);
                    mesh_buffers_release_impl(entry.h);
                }
            }
            for (auto& entry : promote_batch) {
                if (!entry.h) continue;
                const TierTransitionEntry_RAW& r = raw_entries[raw_idx++];
                /* Deferred: re-queue WITHOUT bumping `attempts`. The retry cap
                 * counts allocator refusals; charging it for our own scheduling
                 * would burn a mesh's 12 retries on a busy frame and revert a
                 * perfectly promotable mesh to WARM (= invisible under the C4
                 * HOT-only draw path). */
                if (r.result == -2) { deferPromotes.push_back(entry); continue; }
                if (r.result == 0 &&
                    r.vertex_buffer_out != INVALID_BUFFER &&
                    r.index_buffer_out  != INVALID_BUFFER) {
                    /* Alloc+enqueue OK: stage finalize (swap to HOT after fence). */
                    staged.push_back({ entry.h,
                                       entry.h->vertex_buffer, entry.h->index_buffer,
                                       static_cast<BufferHandle_C>(r.vertex_buffer_out),
                                       static_cast<BufferHandle_C>(r.index_buffer_out),
                                       MESH_TIER_HOT, 0u });
                    ++pfStats.stagedP;                                              /* [M1-PF] witness */
                    if (pfStats.episode && entry.rank_avatar) pfStats.stagedAvGroups.push_back(entry.rank_group);
                } else if (static_cast<uint32_t>(entry.attempts) + 1u < TAM_PROMOTE_RETRY_CAP) {
                    /* Device-atlas alloc failed (atlas full): RE-ENQUEUE to retry on
                     * a later drain — demoted device slots free ~FIF frames later, so
                     * a turn-back promote that starves now usually succeeds within a
                     * few frames. Keep the retain + IN_TRANSIT; bump attempts. No
                     * revert => no stick for the common transient-saturation case.
                     * (A re-fire of mesh_buffers_promote_to_hot_impl on this still-
                     * IN_TRANSIT handle CAS-fails as a cheap no-op, so no double-
                     * enqueue.) */
                    {   /* [M1-PF lane M 10-03] the retry keeps its rank: same h, attempts + 1 */
                        PendingTierTransition retry = entry;
                        retry.attempts = static_cast<uint8_t>(entry.attempts + 1u);
                        reenqueue.push_back(retry);
                    }
                    g_promote_starved_total.fetch_add(1, std::memory_order_relaxed);
                } else {
                    /* Retry cap exhausted (permanently over-budget): revert WARM +
                     * release retain. NOTE (C4-regression, 2026-06-18): the old
                     * "renders host-atlas, slow but correct" claim is NO LONGER TRUE —
                     * under C4's HOT-only DRAW path a WARM mesh is SKIPPED from the
                     * frame (invisible), not host-atlas-rendered. For the common
                     * TRANSIENT saturation case the re-enqueue branch above keeps the
                     * mesh IN_TRANSIT and it promotes-and-draws within a few frames; the
                     * kept-touch warm-promote recovery pass also re-fires the promote so
                     * a frustum-visible mesh keeps trying until a device slot frees. The
                     * ONLY residual where a visible mesh stays invisible is PERSISTENT
                     * device-atlas over-subscription (atlasP~93% needed>>published) —
                     * that is the adaptive-graphics arc's job (relevance-eviction +
                     * per-class LOD), NOT this fix's. The Haskell optimistic-CEReady
                     * stick for this terminal case is fixed structurally by confirm-on-
                     * HOT (feedback_promote_failure_stickiness...). */
                    entry.h->tier_state.store(MESH_TIER_WARM, std::memory_order_release);
                    /* L1-i1 REFEED-GEN NARROWING (site MIG_PROMOTE_CAP_REVERT_WARM): NO bump.
                     * A failed promote's lifecycle is WARM -> IN_TRANSIT (request, no bump) ->
                     * ...retries... -> WARM (here). The mesh was NEVER HOT throughout, so it
                     * never entered the walk's tier==HOT projection — reverting to WARM changes
                     * nothing observable. The old "left HOT set" comment was wrong (it was never
                     * in it). Zero under-bump risk. */
                    g_promote_starved_total.fetch_add(1, std::memory_order_relaxed);
                    mesh_buffers_release_impl(entry.h);
                }
            }
            /* Stage the finalize records (committed = stamped + moved live only
             * after this frame's vkQueueSubmit succeeds, in mesh_cache_commit_
             * tier_finalize_impl). Re-enqueue starved promotes for a later drain. */
            if (!staged.empty()) {
                std::lock_guard<std::mutex> lock(g_tier_finalize_mutex);
                g_tier_finalize_unsubmitted.insert(g_tier_finalize_unsubmitted.end(),
                                                   staged.begin(), staged.end());
            }
            if (!reenqueue.empty() || !deferDemotes.empty() || !deferPromotes.empty()) {
                std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
                /* Deferred entries go to the FRONT (they were at the front when we
                 * took them and were never attempted — FIFO is preserved), retries
                 * to the BACK (unchanged). One lock acquisition for all three. */
                if (!deferDemotes.empty())
                    g_pending_demotes.insert(g_pending_demotes.begin(),
                                             deferDemotes.begin(), deferDemotes.end());
                if (!deferPromotes.empty())
                    g_pending_promotes.insert(g_pending_promotes.begin(),
                                              deferPromotes.begin(), deferPromotes.end());
                if (!reenqueue.empty())
                    g_pending_promotes.insert(g_pending_promotes.end(),
                                              reenqueue.begin(), reenqueue.end());
            }
            tierDeferred = static_cast<uint32_t>(deferDemotes.size() + deferPromotes.size());
            if (tierDeferred > 0u)
                g_tier_deferred_total.fetch_add(tierDeferred, std::memory_order_relaxed);
            pf_witness(pfStats, static_cast<uint32_t>(deferPromotes.size()),
                       static_cast<uint32_t>(reenqueue.size()));                     /* [M1-PF lane M 10-03] */
        }
    }

    /* Periodic telemetry log so cohort harness can grep + sanity-check counts. */
    const uint64_t calls = g_tier_drain_call_count.load(std::memory_order_relaxed);
    if ((calls % TAM_TELEMETRY_LOG_INTERVAL) == 0u && calls > 0u) {
        std::fprintf(stdout,
            "[TAM-WARM-TIER] calls=%llu demoteDone=%llu promoteDone=%llu "
            "demoteStarved=%llu promoteStarved=%llu reserveHits=%llu pendingD=%u pendingP=%u path=%u\n",
            static_cast<unsigned long long>(calls),
            static_cast<unsigned long long>(g_demote_completed_total.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_promote_completed_total.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_demote_starved_total.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_promote_starved_total.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_tier_reserve_hits.load(std::memory_order_relaxed)),
            mesh_cache_get_pending_demote_count_impl(),
            mesh_cache_get_pending_promote_count_impl(),
            g_warm_tier_path.load(std::memory_order_relaxed));
        /* Session-43 Phase 1b a2 PRIMARY: drain-delta histogram + FIF-boundary signature.
         * Cohort grep [TAM-A2-DRAIN]. fifBoundary > 0 indicates 2-vs-3 cliff (peer
         * subsystems use 3); modal expected b02 (matches MESH_CACHE_FRAMES_IN_FLIGHT). */
        std::fprintf(stdout,
            "[TAM-A2-DRAIN] b02=%llu b34=%llu b58=%llu b9p=%llu fifBoundary=%llu\n",
            static_cast<unsigned long long>(g_drain_delta_bucket_0_2.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_drain_delta_bucket_3_4.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_drain_delta_bucket_5_8.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_drain_delta_bucket_9_plus.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(g_fif_boundary_slot_reuses.load(std::memory_order_relaxed)));
        pf_summary(calls);   /* [M1-PF lane M 10-03] */
        std::fflush(stdout);
    }

    /* BUG-A4-001 Option 2: the visFP draw-cache generation bump MOVED to the
     * finalize drain (mesh_cache_drain_pending_tier_finalize_impl) — it must fire
     * when handles ACTUALLY swap (post-fence), not when the copy is merely
     * enqueued here, else the cache invalidates before the new geometry is resident. */
}

/* =========================================================================
 *  Atlas CARVE — demand-driven compaction (2026-07-01 redesign)
 *
 *  HISTORY: the 2026-06-11 pass ("compaction by tier-cycling", see
 *  memory/project_tp_device_lost_root_cause_2026-06-10.md for the motivating
 *  fragmentation curve) demoted the K highest-offset Hot meshes per interval
 *  and relied on demand re-promotes to re-pack them low. The 2026-06-12 soak
 *  benched it default-OFF: 1,848 passes -> 1 effective settle — the freed
 *  shards were immediately re-consumed by the churn's own allocation traffic,
 *  so contiguity never accumulated. Its verdict asked for an "allocator-
 *  cooperative redesign"; this is it.
 *
 *  WHY (2026-07-01 _7soak evidence): 4,569 vertex-atlas FULL events fired
 *  with ~640MB free fragmented into 4,439 sub-3MB holes (live occupancy only
 *  57-59%) while 3-5MB rigged vertex allocs failed. Every FULL fired the
 *  reactive Tier2 128-mesh evict storm (714 fires) = the eviction/refetch
 *  churn class. Neither Tier1 trigger could see it (85% used-ratio high-water
 *  never trips at 59%; the 1MB contiguity floor is below the 3-5MB demand).
 *
 *  MECHANISM (fires only on real unmet demand — inert on a healthy atlas):
 *    1. atlasSuballocate's FULL branch records the failed size
 *       (failedDemandMax); this pass consumes it once per frame, sticky
 *       across the carve cooldown.
 *    2. It snapshots the atlas free regions + zone bounds, and — under
 *       g_live_mesh_mutex — the offset/size of every ELIGIBLE Hot mesh block
 *       in the failing atlas. Eligible = slot old enough (MIN_SLOT_AGE,
 *       upload flushed), not promoted recently (ping-pong guard), and NOT
 *       DRAWN within ATLAS_CARVE_DRAW_EXCLUDE touch-frames (last_used_frame
 *       is stamped by mesh_touch_batch from the drawn-set readback, so unlike
 *       the 06-11 pass the selection is protect-AWARE: a visible mesh is
 *       touched every build frame and never picked).
 *    3. It merges free + eligible segments into contiguous runs (broken at
 *       zone boundaries, unknown live bytes, and snapshot races) and
 *       two-pointers the minimum-evict-cost window with span >= need.
 *    4. It demotes exactly that window's meshes through the EXISTING FIF-safe
 *       tier machinery — same safety as the Haskell evictOldest fire site:
 *       during IN_TRANSIT the handle still points at the live SOURCE slot;
 *       the handle swap is FIF-gated (finalize drain); the old device slot
 *       survives FIF more frames; demand promotes bring a mesh back if the
 *       camera returns (bounded blink, same class as a Tier2 evict).
 *    5. atlasFree coalesces the window into ONE hole >= need and the failed
 *       alloc's normal retry lands in it. While the hole is being
 *       manufactured, a TTL'd carve guard raises the sub-HUGE spill floor
 *       (resource_manager.cpp) so spill can't shave the hole below the
 *       waiter's size.
 *  A carve replaces ~19MB of scattered LRU eviction per failure with one
 *  targeted window of ~need bytes of provably-stale meshes.
 * ========================================================================= */
/* ===========================================================================
 * ROUND 5 [ATLAS-COMPACT] — the render half of idle sparse-atlas compaction.
 *
 * The engine tick (ResourceManager::atlasCompactTick, PIN_ENGINE) decides WHEN and
 * WHICH chunk: it owns the allocator free-lists, the sparse chunk table and the
 * quarantine, and it is the only lane allowed to touch them. It cannot do the other
 * half, because the mapping from "these bytes are live" to "this BufferHandle owns
 * them" lives in g_live_meshes, which is this thread's registry (and behind
 * g_live_mesh_mutex). So the two lanes meet at a published byte window.
 *
 * PIN_RENDER. Called once per frame from the tier-drain wrapper, immediately after
 * the demand-driven carve pass, so a taken window is enqueued in the same frame and
 * drains through the same processPendingAtlasCopies path. Enqueue-only: no GPU work,
 * no allocator mutation, no atlas lock.
 *
 * WHY THIS IS SAFE TO DO TO A DRAWN MESH: a relocation is not an eviction. The bytes
 * are copied with the GPU idle and InternalBuffer::atlasOffset is rewritten before
 * the next draw build reads it, so the mesh never vanishes for a frame — which is
 * why the carve's draw-exclude / promote-exclude filters are already exempt in
 * relocate mode (mesh_cache.cpp:3470-3505). The min-slot-age hazard (a block whose
 * staging→atlas upload has not executed) is refused BY IDENTITY inside the drain
 * (`pendingUpload` / `tierBusy`), not by a proxy here.
 * =========================================================================== */
void mesh_cache_run_atlas_idle_compaction_impl() {
    if (Renderer_AtlasRelocateEnabled() == 0) return;
    /* Discrete path only, same reason as the carve: on UMA a demote/promote is
     * metadata and the device atlas is not the thing holding VRAM. */
    if (g_warm_tier_path.load(std::memory_order_acquire) != HOST_ATLAS_PATH_DISCRETE_SEPARATE)
        return;
    /* Bound on relocation-queue entries per pass. The byte budget (8 MB) is the real
     * limiter — at the shape this exists for, ~1 live region per 32 MB chunk, a pass
     * enqueues one or two blocks — but a chunk full of small meshes must not hand the
     * drain more than a couple of its 16-per-flush batches, because every flush rides
     * a vkQueueWaitIdle. */
    constexpr uint32_t COMPACT_MAX_ENQUEUE = 32u;
    for (uint32_t which = 0u; which < 2u; ++which) {
        uint32_t lo = 0u, hi = 0u, budget = 0u;
        if (!Renderer_AtlasCompactTake(which, &lo, &hi, &budget)) continue;
        /* From here on the pass IS taken: every exit must call Done, or the engine
         * tick sits in state 2 until its take-timeout. */
        uint32_t enq = 0u;
        uint64_t enqBytes = 0u;
        std::vector<MeshBuffersC_S*> picked;
        {
            std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
            for (MeshBuffersC_S* h : g_live_meshes) {
                if (enqBytes >= budget || picked.size() >= COMPACT_MAX_ENQUEUE) break;
                if (h->tier_state.load(std::memory_order_acquire) != MESH_TIER_HOT) continue;
                const uint64_t bh = (which == 0u) ? h->vertex_buffer : h->index_buffer;
                uint32_t w = 0u, off = 0u, sz = 0u;
                if (!Renderer_GetDeviceAtlasSuballoc(static_cast<BufferHandle>(bh), &w, &off, &sz))
                    continue;
                if (w != which) continue;
                if (off < lo || off >= hi) continue;          /* not in the target chunk */
                /* Retain under the registry mutex so the struct cannot be deleted
                 * between here and the enqueue; the queue itself holds only a
                 * BufferHandle, and HandlePool bumps the generation on free, so a
                 * mesh that dies before the drain fails get() and is skipped. */
                if (!try_retain_live(h)) continue;
                picked.push_back(h);
                enqBytes += sz;
            }
        }
        for (MeshBuffersC_S* h : picked) {
            const BufferHandle bh = static_cast<BufferHandle>(
                (which == 0u) ? h->vertex_buffer : h->index_buffer);
            /* avoid = the chunk being emptied. Without it the allocator would keep
             * offering holes INSIDE the chunk and the move would net zero — the same
             * lesson the 2026-07-31 hold-and-retry block records. */
            Renderer_AtlasEnqueueRelocate(bh, lo, hi);
            ++enq;
            mesh_buffers_release_impl(h);      /* drop the guard retain */
        }
        Renderer_AtlasCompactDone(which, enq, enqBytes);
    }
}

void mesh_cache_run_atlas_compaction_impl() {
    if (!atlas_compact_enabled()) return;
    /* Discrete path only: UMA demote/promote are metadata-only (no slot
     * movement), so a demote cannot reclaim device-atlas bytes there. */
    if (g_warm_tier_path.load(std::memory_order_acquire) != HOST_ATLAS_PATH_DISCRETE_SEPARATE)
        return;

    /* Whole-pass timer, RAII so it covers EVERY exit — including the skip returns
     * and the NO-WINDOW return, which are not free (NO-WINDOW pays the snapshot,
     * the O(live) walk and the sort before it decides there is nothing to do).
     * Read by the tier drain to compose the [ATLAS-TRIGGER] PASS line. */
    const auto carveT0 = std::chrono::steady_clock::now();
    struct CarveTimer {
        const std::chrono::steady_clock::time_point& t0;
        ~CarveTimer() {
            g_atlas_carve_last_ms.store(
                std::chrono::duration_cast<std::chrono::microseconds>(
                    std::chrono::steady_clock::now() - t0).count() / 1000.0,
                std::memory_order_relaxed);
        }
    } carveTimer{ carveT0 };

    /* Render-thread-only statics (called once per frame from the drain wrapper). */
    static uint64_t s_call = 0u;
    /* Wall-clock carve cooldown (see atlas_carve_cooldown_ms). steady_clock, not
     * pass-calls: the pass rate collapses with fps exactly when the carve is needed. */
    using CarveClock = std::chrono::steady_clock;
    static CarveClock::time_point s_lastCarveAt[2] = { CarveClock::time_point{},
                                                       CarveClock::time_point{} };
    static uint64_t s_lastCarve[2]   = { 0u, 0u };   /* kept for the guard TTL bookkeeping */
    static uint32_t s_pending[2]     = { 0u, 0u };
    static uint64_t s_guardExpiry[2] = { 0u, 0u };
    static uint32_t s_noWindow[2]    = { 0u, 0u };  /* consecutive NO-WINDOW rounds (adaptive relax) */
    ++s_call;

    /* Sticky demand: consume every frame (one relaxed exchange per atlas) so a
     * failure recorded during the carve cooldown is never lost. Arm the spill
     * guard as soon as demand is seen — the waiter retries on its own cadence
     * and the hole must survive until then (TTL-bounded). */
    for (uint32_t w = 0u; w < 2u; ++w) {
        uint32_t d = Renderer_AtlasConsumeFailedDemand(w);
        if (d > s_pending[w]) s_pending[w] = d;
        if (d > 0u) {
            Renderer_AtlasSetCarveGuard(w, s_pending[w]);
            s_guardExpiry[w] = s_call + ATLAS_CARVE_GUARD_TTL_FRAMES;
        } else if (s_guardExpiry[w] != 0u && s_call > s_guardExpiry[w]) {
            Renderer_AtlasSetCarveGuard(w, 0u);
            s_guardExpiry[w] = 0u;
        }
    }

    /* ===================== LEADING TRIGGER (2026-07-31) =====================
     * Everything above arms on a FAILURE that already happened. This arms on the
     * GAUGE, so consolidation can run in the quiet frames before the phase
     * transition destroys them — and, just as importantly, can re-engage AFTER
     * one, when the atlas is wrecked but nothing new is failing at a size that
     * CASes (eyes7: the last ~3000 pass-calls were 100% `nodemand` with maxContig
     * pinned at 0.68MB).
     *
     * LEVEL-triggered, not edge-triggered. The obvious reading of "crosses down
     * through the threshold" is an edge, and an edge is useless here: the eyes7
     * atlas is below threshold for essentially the whole session, so an edge
     * would fire once in minute one and never again. We arm while below and let
     * the existing wall-clock cooldown do the rate limiting. The CROSSINGS are
     * still what gets logged, because those are what the falsifier needs.
     *
     * VERTEX ONLY. Every observation in this arc is the vertex atlas; the index
     * atlas recorded lastDemandI=0 across the entire eyes7 session, so arming it
     * against a vertex-sized threshold would burn budget on a healthy structure.
     *
     * PRE-REGISTERED FALSIFIER (the arc's, kept honest here): if this trigger
     * only ever fires AFTER fullCt has already moved, then it is not leading —
     * it is a reactive trigger with extra steps, and the design failed. That is
     * why fullCt is sampled and printed on the SAME line as the arm, rather than
     * being correlated after the fact from two different logs. */
    static uint32_t s_gaugeLast    = UINT32_MAX;  /* last sampled maxContig (V) */
    static uint64_t s_gaugeFullAt  = 0u;          /* fullCt at the last down-crossing */
    static bool     s_gaugeBelow   = false;
    static uint64_t s_trigArms     = 0u;
    static uint64_t s_trigLastLog  = 0u;
    bool proactiveArm = false;
    if (atlas_consolidate_enabled() && (s_call % atlas_gauge_every_n()) == 0u) {
        const uint32_t thr = atlas_consolidate_threshold_bytes();
        uint64_t fullCt = 0u, freeTotal = 0u;
        uint32_t regions = 0u;
        const uint32_t mc = Renderer_AtlasGauge(0u, &fullCt, &freeTotal, &regions);
        const bool below = (mc < thr);
        const bool crossedDown = below && !s_gaugeBelow;
        const bool crossedUp   = !below && s_gaugeBelow;

        if (below && s_pending[0] == 0u) {
            /* Synthesise demand so the rest of the pass runs unchanged. Target the
             * threshold: a window that big is what actually raises the gauge, and
             * the consolidation cost cap (not the window size) is what keeps this
             * from turning into a memcpy storm. Deliberately does NOT arm the
             * spill guard — that raises the sub-HUGE spill floor for a 600-pass
             * TTL and is already over-eager on real failures; a speculative arm
             * must not add pressure to the thing it is trying to relieve. */
            s_pending[0]  = thr;
            proactiveArm  = true;
            ++s_trigArms;
        }

        /* Throttle sized against the SLOWEST rate the pass can run at (~2/sec
         * measured), and both crossings ALWAYS print. The arc has now been bitten
         * twice by throttles that never fired; a gauge line that is silent under
         * load is worse than no gauge at all. */
        const bool forceLog = crossedDown || crossedUp || (s_trigLastLog == 0u);
        if (forceLog || (s_call - s_trigLastLog) >= 256u) {
            s_trigLastLog = s_call;
            if (crossedDown) s_gaugeFullAt = fullCt;
            /* prev= is the trend. A gauge that is FALLING while fullCt is still
             * flat is the leading trigger doing its job; a gauge already on the
             * floor when fullCt starts moving is the trailing case the falsifier
             * is looking for. One number, and it separates them. */
            std::fprintf(stdout,
                "[ATLAS-TRIGGER] V maxContig=%.2fMB prev=%.2fMB thr=%.2fMB %s%s | "
                "fullCt=%llu fullCtAtCross=%llu dFullSinceCross=%lld | "
                "freeMB=%.1f regions=%u meanHoleKB=%.1f | "
                "arms=%llu pass=%llu pend=%.2fMB\n",
                mc / (1024.0 * 1024.0),
                (s_gaugeLast == UINT32_MAX) ? -1.0 : s_gaugeLast / (1024.0 * 1024.0),
                thr / (1024.0 * 1024.0),
                below ? "BELOW" : "ok",
                crossedDown ? " CROSS-DOWN" : (crossedUp ? " CROSS-UP" : ""),
                (unsigned long long)fullCt,
                (unsigned long long)s_gaugeFullAt,
                (long long)((long long)fullCt - (long long)s_gaugeFullAt),
                freeTotal / (1024.0 * 1024.0), regions,
                regions ? (freeTotal / 1024.0) / regions : 0.0,
                (unsigned long long)s_trigArms, (unsigned long long)s_call,
                s_pending[0] / (1024.0 * 1024.0));
            std::fflush(stdout);
        }
        s_gaugeLast  = mc;
        s_gaugeBelow = below;
    }


    /* SKIP-REASON TELEMETRY (2026-07-25). Every return below this point up to the
     * window search is SILENT — the pass can decline to carve for five different
     * reasons and emit nothing at all. That makes "zero [AtlasCarve] lines in the
     * log" an unreadable observation: it is indistinguishable between "never
     * called", "no demand", "cooldown", "snapshot truncated" and "a big enough
     * hole already existed". BoxName hit exactly that on 2026-07-26 and had to
     * report a regression they could not localise.
     *
     * Same fix as the candidate-rejection counters: one counter per reason, one
     * throttled summary line. Note reasons `hole` and `nodemand` are HEALTHY —
     * they mean the atlas resolved its own demand — so a silent pass is not
     * evidence of breakage either way until this line says which. */
    static uint64_t s_skNoDemand = 0, s_skCooldown = 0, s_skDemoteQ = 0,
                    s_skTrunc = 0, s_skHole = 0, s_skCalls = 0, s_skLastPrint = 0;
    static uint32_t s_lastDemand[2] = { 0u, 0u };
    ++s_skCalls;
    /* Throttle is 64, not 1024, and the first skip always prints. Learned the hard
     * way one build earlier: at 1024 the line NEVER appeared across a 300s soak
     * with 2519 atlas-FULL events, because this pass is driven from
     * runMeshEvictionPolicy behind `frameCount mod 2 == 0` — so its call rate is
     * proportional to FRAME RATE, and under exactly the load where the carve
     * matters the frame rate has collapsed. At ~2-5 fps that is ~1-2.5 pass-calls
     * per second, i.e. a few hundred over a whole soak. A diagnostic that needs
     * 1024 samples to say anything is silent precisely when it is needed —
     * the same silence-is-not-a-state trap this counter was added to fix.
     *
     * That call rate WAS the headline finding, and it is why the cooldown is now
     * wall-clock (atlas_carve_cooldown_ms) instead of counted in these pass-calls:
     * measured 2.1/sec on BoxName and 8.5/sec on BoxName, so a 30-pass-call limiter
     * meant ~14s on one box and ~3.5s on the other, against an intended ~1s. */
    auto skipSummary = [&]() {
        if (s_skLastPrint != 0u && s_skCalls - s_skLastPrint < 64u) return;
        s_skLastPrint = s_skCalls;
        std::fprintf(stdout,
            "[AtlasCarve] SKIP passCalls=%llu nodemand=%llu cooldown=%llu demoteQ=%llu "
            "trunc=%llu hole=%llu | lastDemandV=%u lastDemandI=%u\n",
            (unsigned long long)s_skCalls, (unsigned long long)s_skNoDemand,
            (unsigned long long)s_skCooldown, (unsigned long long)s_skDemoteQ,
            (unsigned long long)s_skTrunc, (unsigned long long)s_skHole,
            s_lastDemand[0], s_lastDemand[1]);
        std::fflush(stdout);
    };

    /* One carve per cooldown; vertex first (the observed failing atlas). */
    uint32_t which = 2u;
    if      (s_pending[0] != 0u) which = 0u;
    else if (s_pending[1] != 0u) which = 1u;
    if (which == 2u) { ++s_skNoDemand; skipSummary(); return; }
    s_lastDemand[which] = s_pending[which];
    {
        const auto nowTp = CarveClock::now();
        const uint32_t cdMs = atlas_carve_cooldown_ms();
        if (s_lastCarveAt[which] != CarveClock::time_point{}) {
            const auto elapsedMs = std::chrono::duration_cast<std::chrono::milliseconds>(
                                       nowTp - s_lastCarveAt[which]).count();
            if (elapsedMs < static_cast<long long>(cdMs)) {
                ++s_skCooldown; skipSummary(); return;
            }
        }
    }
    /* Don't pile onto a saturated demote queue (drain budget is ~8/frame). */
    if (mesh_cache_get_pending_demote_count_impl() > 128u) { ++s_skDemoteQ; skipSummary(); return; }

    /* ================== THE PASS BUDGET STARTS HERE (2026-08-01) ==================
     * Every `return` above this line is a cheap decline (an atomic exchange, a
     * steady_clock compare, an atomic load) — nothing worth charging. Everything
     * BELOW is real work that scales with the scene: one atlas.mutex-held
     * free-region walk, one O(g_live_meshes) candidate walk with two buffer-pool
     * lookups per mesh, an O(n log n) sort over the resulting timeline, up to 16
     * O(n) search rounds and the enqueue loop.
     *
     * The declared budget bounds ALL of it now. `roundsStart` used to be taken
     * three phases later, which is the whole bug. */
    const auto passStart = CarveClock::now();
    auto elapsedUs = [&passStart]() -> long long {
        return std::chrono::duration_cast<std::chrono::microseconds>(
                   CarveClock::now() - passStart).count();
    };
    const uint32_t  budgetMs   = atlas_consolidate_budget_ms();
    /* OPENGIRL_ATLAS_CONSOLIDATE_MS=0 keeps the meaning it had before enforcement:
     * "no extra rounds" (round 0 ran, round 1 broke immediately on elapsed >= 0).
     * Mapping it to a zero deadline instead would make every pass bail at the
     * snapshot and carry forever — a NEGCTL arm that silently disables the whole
     * carve is not the arm anyone reaching for that env var wants. */
    const bool      budgetOff  = (budgetMs == 0u);
    const long long budgetUs   = budgetOff ? std::numeric_limits<long long>::max()
                                           : static_cast<long long>(budgetMs) * 1000ll;
    /* Walk gets a fraction; the rest is reserved so the pass can always act on
     * whatever it collected (see ATLAS_CARVE_WALK_BUDGET_NUM). */
    const long long walkBudgetUs =
        budgetOff ? budgetUs                       /* no overflow on the LLONG_MAX arm */
                  : (budgetUs * ATLAS_CARVE_WALK_BUDGET_NUM) / ATLAS_CARVE_WALK_BUDGET_DEN;
    /* Carry state. `s_walkBucket` is the resume point into g_live_meshes' bucket
     * array; `s_carryStreak` bounds how many consecutive passes may decline to
     * stamp the cooldown. Both are per-atlas and render-thread-only, like every
     * other static in this function. */
    static uint32_t s_walkBucket[2]  = { 0u, 0u };
    static uint32_t s_carryStreak[2] = { 0u, 0u };
    /* Phase anatomy — the witness that makes over-budget impossible to hide. */
    double snapMs = 0.0, walkMs = 0.0, sortMs = 0.0, enqMs = 0.0;
    uint32_t carriedN = 0u;      /* live meshes the walk did not reach this pass */
    uint32_t deferEnq = 0u;      /* picked blocks not enqueued (per-pass cap)    */
    bool     carried  = false;   /* set on any deferral: suppresses the cooldown */
    /* Stamp the cooldown + clear the demand, UNLESS this pass carried work over.
     * Carrying deliberately leaves the demand armed and the cooldown unstamped so
     * the deferred remainder resumes on the very next pass — the deferral pattern,
     * not a drop. ATLAS_CARVE_MAX_CARRY_PASSES bounds the duty cycle. */
    auto finishPass = [&](bool didCarry) {
        if (didCarry && s_carryStreak[which] < ATLAS_CARVE_MAX_CARRY_PASSES) {
            ++s_carryStreak[which];
            return;   /* demand stays armed, cooldown NOT stamped: resume next pass */
        }
        s_carryStreak[which] = 0u;
        s_pending[which]     = 0u;
        s_lastCarve[which]   = s_call;
        s_lastCarveAt[which] = CarveClock::now();
    };

    /* Alignment slack: a window's usable span loses up to align-1 bytes to the
     * zoneFit align-up (PBR_VERTEX_STRIDE=52 / INDEX_ALIGNMENT=4).
     *
     * PROACTIVE ARMS SIZE THE WINDOW TO THE CANARY, NOT TO THE THRESHOLD. The
     * threshold is the level at which we decide the atlas needs help (2x canary);
     * it is NOT the size of window each round should try to vacate. Carving a
     * 10.5MB window costs roughly twice as much as a 5.24MB one and buys the
     * failing allocation nothing extra — what has to fit is one rigged-avatar VB.
     * The gauge threshold is reached by ACCUMULATING rounds (adjacent vacated
     * spans coalesce on free), not by demanding one enormous window. */
    const uint32_t need = proactiveArm ? (ATLAS_CANARY_VB_BYTES + 64u)
                                       : (s_pending[which] + 64u);
    /* Stop-work level. A reactive arm is satisfied the moment its own failed
     * allocation would fit; a proactive arm keeps consolidating until the gauge
     * itself clears — otherwise it would down-tools at one canary-sized hole and
     * maxContig would never rise past 5.24MB, which is the number this lever
     * exists to move. */
    const uint32_t holeTarget = proactiveArm ? atlas_consolidate_threshold_bytes()
                                             : need;

    /* Free-region snapshot. Static buffers: 2 x 32KB, render thread only. */
    static uint32_t s_freeOff[ATLAS_CARVE_MAX_REGIONS];
    static uint32_t s_freeSz [ATLAS_CARVE_MAX_REGIONS];
    uint32_t zoneBase[4] = {0u,0u,0u,0u}, zoneCeil[4] = {0u,0u,0u,0u};
    const uint32_t nFree = Renderer_AtlasSnapshotFreeRegions(
        which, s_freeOff, s_freeSz, ATLAS_CARVE_MAX_REGIONS, zoneBase, zoneCeil);
    /* The snapshot is one atlas.mutex-held walk of every free region across four
     * size classes. It cannot be sliced (a half-snapshot's adjacency is a lie),
     * so it is the pass's entry price — but it is NOT free, and the mutex is the
     * one decode workers hit in createBuffer, so this timer also captures lock
     * WAIT. If that alone blows the budget, the [ATLAS-TRIGGER] line will say so
     * with snapMs= rather than leaving it inside an unattributed `dr`. */
    snapMs = elapsedUs() / 1000.0;
    if (nFree > ATLAS_CARVE_MAX_REGIONS) {
        /* Truncated snapshot — adjacency can't be trusted. Skip this round;
         * the demand re-records on the waiter's next failed retry. */
        finishPass(/*didCarry=*/false);
        ++s_skTrunc; skipSummary();
        return;
    }
    /* Deadline already gone before a single candidate was examined — the snapshot
     * (or a wait on atlas.mutex behind it) ate the whole budget. Yield rather than
     * charge the walk + sort + rounds to this frame on top: the demand stays
     * armed and the next pass gets a fresh budget. */
    if (elapsedUs() >= budgetUs) {
        finishPass(/*didCarry=*/true);
        /* Loud, but not a storm: first occurrence always prints, then every 64th
         * (the skipSummary idiom from this same function — a throttle that never
         * fires is how the last two instrumentation defects in this arc hid). */
        static uint64_t s_snapOut = 0u;
        if ((s_snapOut++ % 64u) == 0u) {
            std::fprintf(stdout,
                "[ATLAS-TRIGGER] CONSOLIDATE %s BUDGET-OUT-AT-SNAPSHOT snapMs=%.2f "
                "budgetMs=%u nFree=%u carryStreak=%u n=%llu\n",
                (which == 0u) ? "V" : "I", snapMs, budgetMs, nFree,
                s_carryStreak[which], (unsigned long long)s_snapOut);
            std::fflush(stdout);
        }
        return;
    }
    /* If a hole >= need exists already (frees landed since the failure), the
     * waiter's own retry will succeed — nothing to carve. Guard stays armed
     * so spill can't shave that hole before the retry.
     *
     * ⚠ This is the highest-traffic silent exit and it is HEALTHY, not a fault:
     * it fires whenever the largest failure since the last consume was small
     * (e.g. a class-0 4056-byte alloc) because almost any fragmented atlas still
     * holds a 4KB hole. `need` is failedDemandMax+64, and failedDemandMax is
     * consumed to zero EVERY pass — so it reflects the worst failure in roughly
     * one frame, not the worst since the atlas got tight. A run dominated by
     * small-class failures will therefore skip here indefinitely while still
     * logging thousands of [Atlas] FULL lines. That combination looks exactly
     * like "the carve is broken" and is not. */
    for (uint32_t i = 0u; i < nFree; ++i) {
        if (s_freeSz[i] >= holeTarget) {
            s_pending[which] = 0u;
            s_noWindow[which] = 0u;  /* demand self-satisfied: reset the relax ladder */
            s_carryStreak[which] = 0u;
            ++s_skHole; skipSummary();
            return;
        }
    }

    /* Adaptive draw-exclude: halve the protect window per consecutive NO-WINDOW
     * round for this atlas (180→90→45→22→11→8-floor), reset on success. */
    const uint32_t relaxShift = (s_noWindow[which] > ATLAS_CARVE_MAX_RELAX_SHIFT)
                                    ? ATLAS_CARVE_MAX_RELAX_SHIFT : s_noWindow[which];
    uint64_t drawExclude = ATLAS_CARVE_DRAW_EXCLUDE >> relaxShift;
    if (drawExclude < ATLAS_CARVE_DRAW_EXCLUDE_FLOOR)
        drawExclude = ATLAS_CARVE_DRAW_EXCLUDE_FLOOR;

    /* Segment timeline: free regions + ELIGIBLE Hot mesh blocks in this atlas.
     * h == nullptr marks a free segment. `zone` is resolved ONCE here (2026-08-01)
     * instead of by a linear zoneOf() lookup 2-3x per segment per round: with a
     * 16-round cap that was up to ~48 four-way scans per segment per pass, all of
     * it inside the budget it was supposed to fit in. Same values, same breaks. */
    struct Seg { uint32_t off; uint32_t size; MeshBuffersC_S* h; bool claimed; int8_t zone; };
    std::vector<Seg> segs;
    segs.reserve(static_cast<size_t>(nFree) + 1024u);
    for (uint32_t i = 0u; i < nFree; ++i)
        segs.push_back({ s_freeOff[i], s_freeSz[i], nullptr, false, -1 });

    /* One window claimed by one consolidation round. `picked` is retained under
     * g_live_mesh_mutex and released in the enqueue loop below, exactly as the
     * single-round version did. */
    struct CarveRound {
        uint32_t off = 0u, span = 0u, meshes = 0u;
        uint64_t cost = 0u;
        std::vector<MeshBuffersC_S*> picked;
    };
    std::vector<CarveRound> rounds;
    double roundsMs = 0.0;
    uint32_t roundsRunAll = 0u;   /* rounds actually entered (<= roundCap) */
    size_t   segsAll      = 0u;   /* timeline size, for the anatomy witness */
    /* Chosen BEFORE the candidate walk: it decides eligibility, not just the
     * terminal action (see the draw-exclude exemption below). */
    const bool relocateMode = (Renderer_AtlasRelocateEnabled() != 0);
    uint32_t rjLive = 0u, rjNotHot = 0u, rjYoung = 0u, rjPromo = 0u,
             rjDrawn = 0u, rjNotDev = 0u, rjEligible = 0u;
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        const uint64_t curFrame = g_destroy_frame_idx.load(std::memory_order_relaxed);
        const uint64_t touchNow = g_last_touch_frame_seen;
        /* Candidate-rejection breakdown (2026-07-25). "meshes=0" on the NO-WINDOW
         * line says no candidate survived, but NOT which of five filters ate them
         * — and with five suspects, guessing is how you tune the wrong one. This
         * is the instrument-the-CONSUMER rule: one counter per reject reason,
         * printed on the NO-WINDOW line. Costs 5 increments on a pass that
         * already walks every live mesh. */
        rjLive = static_cast<uint32_t>(g_live_meshes.size());
        /* ============ RESUMABLE CANDIDATE WALK (2026-08-01) ============
         * This loop is the pass's single largest scene-scaling cost: per live mesh
         * it does an acquire load, up to four frame-age compares and TWO
         * Renderer_GetDeviceAtlasSuballoc calls (each a generation-validated
         * buffer-pool lookup plus VkBuffer pointer compares). It ran to completion
         * unconditionally, outside the declared budget.
         *
         * It is now walked BUCKET-WISE from a persistent cursor and stops at the
         * walk deadline. Two facts make that safe rather than merely cheaper:
         *
         *   1. A PARTIAL TIMELINE CANNOT PRODUCE A WRONG WINDOW. The search breaks
         *      a run whenever consecutive segments do not abut. A mesh we did not
         *      reach is absent from `segs`, so its bytes appear as a coverage gap
         *      and the run breaks there — exactly as it does today for a non-mesh
         *      suballoc or a filtered-out mesh. Truncation can only make windows
         *      FEWER or SMALLER, never fictitious.
         *   2. The cursor is a BUCKET index, so resuming is O(1) rather than
         *      re-advancing an iterator, and a rehash between passes can only
         *      re-partition which meshes are seen — never corrupt anything.
         *
         * The deadline is only checked every ATLAS_CARVE_WALK_CHECK_STRIDE meshes;
         * a steady_clock read per mesh would be a real tax at this cardinality. */
        const uint32_t nBuckets = static_cast<uint32_t>(g_live_meshes.bucket_count());
        uint32_t walkedN = 0u;
        uint32_t bucketsDone = 0u;
        uint32_t b = (nBuckets == 0u) ? 0u : (s_walkBucket[which] % nBuckets);
        bool walkTruncated = false;
        for (; bucketsDone < nBuckets; ++bucketsDone, b = (b + 1u) % nBuckets) {
            /* Bucket-boundary check as well as the per-element one: a table that is
             * mostly empty buckets still costs a pointer chase each, so the
             * element-strided check alone could stall on a long empty run. */
            if ((bucketsDone % ATLAS_CARVE_WALK_CHECK_STRIDE) == 0u &&
                elapsedUs() >= walkBudgetUs) { walkTruncated = true; break; }
            for (auto it = g_live_meshes.begin(b); it != g_live_meshes.end(b); ++it) {
                MeshBuffersC_S* h = *it;
                ++walkedN;
                if ((walkedN % ATLAS_CARVE_WALK_CHECK_STRIDE) == 0u &&
                    elapsedUs() >= walkBudgetUs) { walkTruncated = true; break; }
                if (h->tier_state.load(std::memory_order_acquire) != MESH_TIER_HOT) { rjNotHot++; continue; }
                /* MIN_SLOT_AGE: a conservative PROXY for "this block's staging->atlas
                 * copy may not have executed yet". Moving such a block propagates
                 * garbage, because processPendingAtlasCopies validates
                 * owner->atlasOffset == copies[k].dstOffset and SKIPS on mismatch —
                 * so the mesh's bytes are never written at all.
                 *
                 * RELOCATION IS EXEMPT (2026-07-31) — but NOT by the reasoning that
                 * exempted draw-exclude and promote-exclude. Those two guard DEMOTION
                 * hazards that relocation structurally cannot create, so exempting
                 * them was free. This one guards a hazard relocation absolutely can
                 * create, and pattern-matching it to the other two would have been
                 * wrong three-for-three. It is exempt only because the drain already
                 * makes the EXACT check this approximates, by IDENTITY:
                 *   - resource_manager.cpp: the `pendingUpload` set is built from
                 *     _pendingAtlasCopies under _pendingAtlasMutex and excludes any
                 *     queued block;
                 *   - the `tierBusy` set excludes blocks named by a staged or
                 *     inflight tier copy, keyed on the (buffer, offset) pairs rather
                 *     than trusting a filter.
                 *
                 * VERIFIED COVERAGE of the young-mesh window before exempting (this
                 * was the load-bearing check, not a formality):
                 *   - CREATE: createBuffer pushes the staging copy (resource_manager
                 *     .cpp:3253) BEFORE it returns the handle (:3257) — so the copy is
                 *     already queued before mesh_buffers_create_impl can set HOT
                 *     (mesh_cache.cpp:778) or insert into g_live_meshes (:844). A mesh
                 *     this walk can see always has its copy visible to pendingUpload.
                 *   - LOD SWAP: same ordering — Renderer_CreateBuffer (mesh_decode
                 *     .cpp:1039-1040) enqueues before mesh_buffers_swap_active_lod_impl
                 *     installs the handle (mesh_cache.cpp:973-974).
                 *   - PROMOTE: the device slot is unreachable from any live mesh until
                 *     the FIF-gated finalize installs it (mesh_cache.cpp:1308) and
                 *     sets HOT (:1326), which is behind the copy's fence. Note the
                 *     finalize never restamps main_slot_stamp_frame, so this age check
                 *     was giving the promote path ZERO coverage anyway.
                 *   - The one interval where a copy is in neither the queue nor the
                 *     atlas (between the swap at :2360 and the slices completing) is
                 *     single-threaded and closed by processPendingAtlasCopies calling
                 *     the relocation drain only at :2446, after every slice's
                 *     endSingleTimeCommands has waited the queue idle.
                 *
                 * KEPT FOR DEMOTE. The demote branch below shares this line and has NO
                 * _pendingAtlasCopies exclusion anywhere: it CASes HOT->IN_TRANSIT and
                 * tierProcessTransitions then reads the source atlasOffset and copies
                 * device->host from a possibly-unwritten slot. So this is gated, not
                 * deleted — the age check remains exactly as strong as it was for
                 * every path that cannot make the identity check. */
                if (!relocateMode &&
                    curFrame - h->main_slot_stamp_frame < ATLAS_COMPACT_MIN_SLOT_AGE) { rjYoung++; continue; }
                /* Ping-pong guard (2026-06-11 live fire): just-promoted grace.
                 *
                 * RELOCATION IS EXEMPT (2026-07-25), same reasoning as the
                 * draw-exclude below and the same evidence class. This guard exists
                 * so a mesh that was just PROMOTED into the device atlas is not
                 * immediately DEMOTED back out — the 06-11 ping-pong. Relocation
                 * neither promotes nor demotes; it moves an offset within the tier
                 * the mesh is already in and never touches last_promote_frame, so it
                 * cannot ping-pong by construction.
                 *
                 * Measured cost of leaving it on (DD=64, TESTCAP 256MB, this box):
                 *   reject: live=4019 notHot=0 young=20 promo=3999 drawn=0 notDev=0
                 *           ELIGIBLE=0 mode=reloc
                 * 3999 of 4019 — 99.5% of every live mesh — rejected by THIS line
                 * alone, with the draw-exclude already exempted (drawn=0). It is the
                 * real NO-WINDOW wall, and I would have bet on the wrong one: the
                 * per-filter counter is what found it. */
                if (!relocateMode &&
                    curFrame - h->last_promote_frame < ATLAS_CARVE_PROMOTE_EXCLUDE) { rjPromo++; continue; }
                /* Protect-aware pick: never DEMOTE a mesh drawn within the exclude
                 * window. UINT64_MAX = uploaded but never drawn yet — skip (same
                 * protection the eviction queries give the sentinel).
                 *
                 * RELOCATION IS EXEMPT (2026-07-25). This filter exists because a
                 * demoted mesh VANISHES until a demand-promote brings it back, so
                 * carving a visible one is a visible blink. A RELOCATED mesh never
                 * vanishes: its bytes are copied to the new slot with the GPU idle
                 * and the draw build re-derives position from atlasOffset on its next
                 * rebuild. Applying a protect filter to a non-destructive move buys
                 * nothing and costs everything — measured on this box under the
                 * forcing lane: "[AtlasCarve] V need=5.25MB NO-WINDOW (best=0.00MB
                 * meshes=0 segs=12 excl=180)". meshes=0 means not one mesh in the
                 * whole atlas was eligible, so no window could exist and relocation
                 * never got a candidate. That is the same NO-WINDOW wall BoxName sees
                 * 8 rounds in 9. min-slot-age and promote-exclude above are KEPT:
                 * they guard upload-flush latency and promote ping-pong, both of
                 * which still apply to a move. */
                if (!relocateMode) {
                    if (h->last_used_frame == UINT64_MAX) { rjDrawn++; continue; }
                    if (touchNow < h->last_used_frame ||
                        touchNow - h->last_used_frame < drawExclude) { rjDrawn++; continue; }
                }
                uint32_t vbW = 0u, vbO = 0u, vbS = 0u;
                uint32_t ibW = 0u, ibO = 0u, ibS = 0u;
                if (!Renderer_GetDeviceAtlasSuballoc(
                        static_cast<BufferHandle>(h->vertex_buffer), &vbW, &vbO, &vbS))
                    { rjNotDev++; continue; }
                if (!Renderer_GetDeviceAtlasSuballoc(
                        static_cast<BufferHandle>(h->index_buffer), &ibW, &ibO, &ibS))
                    { rjNotDev++; continue; }
                if (vbW != 0u || ibW != 1u) { rjNotDev++; continue; }   /* sanity: vb in V, ib in I */
                rjEligible++;
                segs.push_back({ (which == 0u) ? vbO : ibO,
                                 (which == 0u) ? vbS : ibS, h, false, -1 });
            }
            if (walkTruncated) break;
        }
        /* Cursor bookkeeping. On truncation we resume at the bucket we stopped in
         * (not the next one — its tail may be unwalked); on completion the cursor
         * resets so the next pass starts from the top with a full timeline. */
        if (walkTruncated) {
            s_walkBucket[which] = b;
            carriedN = (rjLive > walkedN) ? (rjLive - walkedN) : 0u;
            carried  = true;
        } else {
            s_walkBucket[which] = 0u;
        }
        walkMs = elapsedUs() / 1000.0 - snapMs;

        std::sort(segs.begin(), segs.end(),
                  [](const Seg& a, const Seg& b) { return a.off < b.off; });

        /* Min-evict-cost window with span >= need, two-pointered over maximal
         * contiguous runs of {free ∪ eligible}. A run breaks on a coverage gap
         * (unknown live bytes: non-mesh suballocs or ineligible meshes), an
         * overlap (snapshot race), or a zone boundary (the coalesced hole must
         * live in ONE zone's free-list to be allocatable as one region).
         * Reserve-region segments (no zone) are excluded. */
        auto zoneOf = [&zoneBase, &zoneCeil](uint32_t off) -> int {
            for (int z = 0; z < 4; ++z)
                if (off >= zoneBase[z] && off < zoneCeil[z]) return z;
            return -1;
        };
        /* Resolve each segment's zone ONCE (2026-08-01). Identical values to the
         * per-use zoneOf() calls it replaces; the round loop below now reads a
         * cached int8_t instead of re-running a four-way range scan two-to-three
         * times per segment per round. */
        for (Seg& s : segs) s.zone = static_cast<int8_t>(zoneOf(s.off));
        sortMs = elapsedUs() / 1000.0 - snapMs - walkMs;

        /* ================= CONSOLIDATION ROUNDS (2026-07-31) =================
         * The proven carve ran this search ONCE and returned, so it made room for
         * exactly one allocation and maxContig could not structurally rise. Now
         * the search repeats over the SAME segment timeline, each round excluding
         * the windows earlier rounds claimed, until the wall-clock budget or the
         * round cap stops it.
         *
         * Why the timeline is reused rather than re-snapshotted: nothing frees
         * until the relocation drain runs (next processPendingAtlasCopies), so a
         * fresh snapshot inside this pass would return byte-identical data and the
         * search would pick the same window forever. Claim-marking is what makes
         * round N+1 find something new. It also keeps the expensive part — the
         * O(live) candidate walk and the sort — paid exactly once.
         *
         * ECONOMICS, NOT THROUGHPUT. Extra rounds use a much tighter cost cap than
         * round 1: the win condition for this arc is the measured "0.08MB copied
         * clears a 3.11MB window" ratio, i.e. windows that are mostly free with a
         * few stranded blocks. A round that would copy megabytes is exactly what
         * this must not become, so it is refused rather than budgeted for.
         *
         * KNOWN LIMITATION (recorded, not hidden): each block's avoid-range is its
         * OWN window, so a relocation from round 1 can in principle be given a
         * destination inside round 2's window, partially undoing it. The drain's
         * per-reason `avoid=` counter is what will size that effect; the single
         * avoid-range is an API shape inherited from the proven increment and
         * widening it to the union of all claimed windows would forbid so much of
         * the atlas that nothing could move at all. */
        const bool     consolidate  = atlas_consolidate_enabled();
        const uint32_t roundCap     = (consolidate && !budgetOff)
                                        ? ATLAS_CONSOLIDATE_ROUND_CAP : 1u;
        /* ⚠ `roundsStart` USED TO BE THE BUDGET ORIGIN, and it is taken here —
         * after the snapshot, after the O(live) walk, after the sort. That is the
         * 2026-08-01 bug: three scene-scaling phases sat outside the budget they
         * were declared to fit in. It is kept ONLY so `roundsMs=` still reports the
         * search in isolation; the enforcement deadline is `passStart`. */
        const auto     roundsStart  = CarveClock::now();
        const uint64_t costCap      = static_cast<uint64_t>(need) * 2u + (1u << 20);
        /* Extra-round cost cap: keep the per-round move budget small so this stays
         * a defragmenter. OPENGIRL_ATLAS_CONSOLIDATE_COST_KB (default 1024). */
        static const uint64_t sExtraCostCap = []() -> uint64_t {
            const char* e = og_getenv("OPENGIRL_ATLAS_CONSOLIDATE_COST_KB");
            long kb = e ? std::atol(e) : 1024;
            if (kb <= 0) kb = 1024;
            return static_cast<uint64_t>(kb) * 1024ull;
        }();

        uint32_t roundsRun = 0u;
        for (uint32_t round = 0u; round < roundCap; ++round) {
            /* ⚠ 2026-08-01: this check was `if (round > 0u)` against `roundsStart`.
             * Two defects, both load-bearing: (a) round 0 was never checked at all,
             * so a pass that had already spent 20 ms on the walk still ran a full
             * O(segs) search; (b) the origin was `roundsStart`, so the search got a
             * fresh 3 ms no matter what the earlier phases had cost. Now EVERY
             * round is checked against the PASS deadline. Whatever is left unsearched
             * carries: the demand stays armed and the next pass re-derives from a
             * fresh snapshot (the timeline is only valid within one pass anyway —
             * nothing frees until the relocation drain runs). */
            if (elapsedUs() >= budgetUs) { carried = true; break; }
            ++roundsRun;
            /* The generous round-0 cap (need*2 + 1MB) is justified only when a
             * real allocation is BLOCKED — pay to unblock it. A speculative arm
             * has no stalled waiter, so it gets the tight consolidation budget
             * from its very first round; otherwise the leading trigger would turn
             * every quiet moment into a licence to copy tens of megabytes, which
             * is precisely the brute-force failure mode this lever must not
             * become. */
            const uint64_t roundCostCap =
                (round == 0u && !proactiveArm) ? costCap : sExtraCostCap;

            uint64_t bestCost = UINT64_MAX;
            uint32_t bestMeshes = 0u;
            size_t bestLo = 0u, bestHi = 0u;
            uint64_t cost = 0u;
            uint32_t meshes = 0u;
            size_t lo = 0u;
            for (size_t i = 0u; i < segs.size(); ++i) {
                bool runBreak = (i == 0u) || (segs[i].zone < 0) || segs[i].claimed;
                if (!runBreak) {
                    const Seg& p = segs[i - 1u];
                    runBreak = (static_cast<uint64_t>(p.off) + p.size != segs[i].off)
                            || (p.zone != segs[i].zone);
                }
                if (runBreak) { lo = i; cost = 0u; meshes = 0u; }
                /* Reserve regions are not carvable; claimed segments belong to a
                 * window this pass has already committed to clearing. */
                if (segs[i].zone < 0 || segs[i].claimed) continue;
                if (segs[i].h) { cost += segs[i].size; ++meshes; }
                while (lo <= i) {
                    const uint32_t span = segs[i].off + segs[i].size - segs[lo].off;
                    if (span < need) break;
                    if (cost < bestCost ||
                        (cost == bestCost && meshes < bestMeshes)) {
                        bestCost = cost; bestMeshes = meshes; bestLo = lo; bestHi = i;
                    }
                    if (segs[lo].h) { cost -= segs[lo].size; --meshes; }
                    ++lo;
                }
            }

            if (bestCost == UINT64_MAX || bestCost > roundCostCap ||
                bestMeshes > ATLAS_CARVE_MAX_MESHES) {
                if (round > 0u) break;   /* consolidation exhausted — not a failure */
                /* No affordable eligible window at all. Clear the demand (it
                 * re-records on the next failed retry) but keep the cooldown so
                 * the O(live) scan can't run every frame. */
                std::fprintf(stdout, "[AtlasCarve] %s need=%.2fMB NO-WINDOW "
                             "(best=%.2fMB meshes=%u segs=%zu excl=%llu relax=%u) "
                             "reject: live=%u notHot=%u young=%u promo=%u drawn=%u "
                             "notDev=%u ELIGIBLE=%u mode=%s arm=%s "
                             "| carried=%u walked=%u/%u passMs=%.2f\n",
                             (which == 0u) ? "V" : "I",
                             need / (1024.0 * 1024.0),
                             (bestCost == UINT64_MAX) ? 0.0 : bestCost / (1024.0 * 1024.0),
                             bestMeshes, segs.size(),
                             static_cast<unsigned long long>(drawExclude),
                             s_noWindow[which],
                             rjLive, rjNotHot, rjYoung, rjPromo, rjDrawn, rjNotDev,
                             rjEligible, relocateMode ? "reloc" : "demote",
                             proactiveArm ? "lead" : "fail",
                             carriedN, walkedN, rjLive, elapsedUs() / 1000.0);
                std::fflush(stdout);
                /* A NO-WINDOW on a TRUNCATED timeline is not evidence that the atlas
                 * has no window — it is evidence that we did not look at all of it.
                 * Do not escalate the draw-exclude relax ladder on it (that would
                 * loosen a safety filter on the strength of a measurement we
                 * deliberately cut short), and carry so the rest gets walked. */
                if (carried) {
                    finishPass(/*didCarry=*/true);
                } else {
                    finishPass(/*didCarry=*/false);
                    if (s_noWindow[which] < 32u) ++s_noWindow[which];  /* escalate next round */
                }
                return;
            }

            CarveRound r;
            r.off    = segs[bestLo].off;
            r.span   = segs[bestHi].off + segs[bestHi].size - segs[bestLo].off;
            r.cost   = bestCost;
            r.meshes = bestMeshes;
            r.picked.reserve(bestMeshes);
            for (size_t i = bestLo; i <= bestHi; ++i) {
                segs[i].claimed = true;     /* off-limits to every later round */
                if (segs[i].h && try_retain_live(segs[i].h)) r.picked.push_back(segs[i].h);
            }
            rounds.push_back(std::move(r));
        }
        roundsMs = std::chrono::duration_cast<std::chrono::microseconds>(
                       CarveClock::now() - roundsStart).count() / 1000.0;
        roundsRunAll = roundsRun;
        segsAll      = segs.size();
    }

    /* Clear the window. TWO actions are possible and the difference is the whole
     * 2026-07-25 contiguity arc:
     *
     *   RELOCATE (default) — MOVE each mesh's suballoc to another slot in the
     *     same atlas. The geometry survives, so the vacated span costs one
     *     device-local vkCmdCopyBuffer (tens of microseconds for a 5MB block)
     *     instead of a network refetch + J2C decode. Executed on the render
     *     thread inside processPendingAtlasCopies, where endSingleTimeCommands
     *     already submits + vkQueueWaitIdles — so the vacated slot is freed with
     *     the GPU provably idle and there is no frames-in-flight seam.
     *     winOff/winEnd are passed as the avoid-range: the window is a run of
     *     {free ∪ live}, so without it the allocator could hand back a hole
     *     INSIDE the window we are clearing and the move would net zero.
     *
     *   DEMOTE (OPENGIRL_ATLAS_RELOCATE=0) — the pre-2026-07-25 behaviour, kept
     *     byte-identical so the opt-out is a real NEGCTL arm rather than a
     *     disabled carve.
     *
     * Note the relocation path is NOT bound by the eligibility filter's reason
     * for existing: that filter protects DRAWN meshes because demoting one makes
     * it vanish. A relocated mesh never vanishes. The filter is left in place
     * this increment (conservative, proven) — relaxing it is what will make
     * windows findable on the 8-of-9 NO-WINDOW rounds, and is the next step.
     *
     * The guard retain is dropped immediately in both paths: the relocation
     * queue holds a BufferHandle, and HandlePool bumps the generation on free,
     * so a mesh that dies before the drain fails get() and is skipped rather
     * than being followed into freed memory. */
    const bool relocate = relocateMode;
    uint32_t clearedAll = 0u, meshesAll = 0u;
    uint64_t costAll = 0u, spanAll = 0u;
    /* PER-PASS ENQUEUE CAP (2026-08-01). The enqueue is trivially cheap HERE, but
     * every block handed over buys the render thread up to sDestTries+1
     * atlasSuballocate calls under atlas.mutex plus a device-local copy inside
     * processPendingRelocations — and that drain rides a vkQueueWaitIdle. So an
     * unbounded enqueue on this thread is an unbounded stall on the other one.
     * Blocks beyond the cap are released un-enqueued; the window is re-derived
     * from a fresh snapshot next pass, so the work is deferred, not lost. The
     * cooldown IS stamped in this case (see finishPass below): hitting the cap
     * means the pass already handed off a full batch, and that batch has to drain
     * before re-deriving is anything but duplicate work. `deferEnq=` is the
     * witness — if it is chronically non-zero the cap is the binding limit, not
     * the budget, and it is the number to raise. */
    const uint32_t enqMax = atlas_reloc_enqueue_max();
    uint32_t enqUsed = 0u;
    for (size_t ri = 0u; ri < rounds.size(); ++ri) {
        CarveRound& r = rounds[ri];
        const uint32_t winEnd = r.off + r.span;
        uint32_t cleared = 0u;
        for (MeshBuffersC_S* h : r.picked) {
            if (enqMax != 0u && enqUsed >= enqMax) {
                ++deferEnq;
                mesh_buffers_release_impl(h);   /* drop the guard retain, no enqueue */
                continue;
            }
            if (relocate) {
                const BufferHandle bh = static_cast<BufferHandle>(
                    (which == 0u) ? h->vertex_buffer : h->index_buffer);
                Renderer_AtlasEnqueueRelocate(bh, r.off, winEnd);
                cleared++; ++enqUsed;
            } else {
                if (mesh_buffers_demote_to_warm_impl(h) == 0) { cleared++; ++enqUsed; }
            }
            mesh_buffers_release_impl(h);       /* drop the guard retain */
        }
        clearedAll += cleared;
        meshesAll  += r.meshes;
        costAll    += r.cost;
        spanAll    += r.span;
        /* One line per round, unchanged in shape — every downstream reader of
         * [AtlasCarve] keeps working. `rnd=` is additive. */
        if (cleared > 0u) {
            std::fprintf(stdout, "[AtlasCarve] %s need=%.2fMB win=[%u +%.2fMB] "
                         "%s=%u/%u cost=%.2fMB rnd=%zu/%zu arm=%s\n",
                         (which == 0u) ? "V" : "I",
                         need / (1024.0 * 1024.0),
                         r.off, r.span / (1024.0 * 1024.0),
                         relocate ? "reloc" : "demote",
                         cleared, r.meshes, r.cost / (1024.0 * 1024.0),
                         ri + 1u, rounds.size(),
                         proactiveArm ? "lead" : "fail");
            /* One fflush after the loop instead of one per round: with a 16-round
             * cap this was up to 16 synchronous stdout flushes charged to the
             * budget, on a log that is normally redirected to a file. */
        }
    }
    if (deferEnq > 0u) carried = true;
    enqMs  = elapsedUs() / 1000.0 - snapMs - walkMs - sortMs - roundsMs;
    if (clearedAll > 0u) s_noWindow[which] = 0u;  /* successful carve: reset the relax ladder */
    /* Suppress the cooldown ONLY when the pass made no forward progress. If blocks
     * were enqueued, THAT is this cycle's progress and the cooldown is the right
     * pacing — re-deriving next frame from a free list the drain has not touched
     * yet would just re-pick the same window and enqueue the same handles twice
     * (the drain would abort the duplicates, but the atlas.mutex traffic is real).
     * `carried` stays set for the witness either way. */
    finishPass(carried && clearedAll == 0u);
    const double passMs = elapsedUs() / 1000.0;

    /* ===== CONSOLIDATION COST, VISIBLE AND BOUNDED (2026-08-01 witness) =====
     * The pre-registered obligation for this lever. It used to print ONLY when
     * rounds > 1 and reported a single `searchMs` measured from an origin that
     * excluded the three most expensive phases — which is exactly how a pass
     * running 4-8x its declared budget stayed invisible for a whole arc while
     * showing up as an unattributed `dr=` in [EVICT-OTHER].
     *
     * Now: the full phase anatomy (snap/walk/sort/rounds/enq summing to passMs),
     * the deferral state (carried=, deferEnq=, walk cursor coverage), and an
     * explicit over= flag. It prints on multi-round passes as before AND on any
     * pass that exceeded budget or deferred work — so over-budget can never hide
     * behind a quiet log again. */
    const bool overBudget = !budgetOff && (passMs > static_cast<double>(budgetMs));
    if (rounds.size() > 1u || overBudget || carried || deferEnq > 0u) {
        std::fprintf(stdout,
            "[ATLAS-TRIGGER] CONSOLIDATE %s rounds=%zu/%u enq=%u/%u "
            "spanMB=%.2f costMB=%.2f ratio=%.1fx searchMs=%.2f budgetMs=%u arm=%s "
            "| passMs=%.2f snapMs=%.2f walkMs=%.2f sortMs=%.2f roundsMs=%.2f "
            "enqMs=%.2f | carried=%u deferEnq=%u walkCur=%u "
            "carryStreak=%u segs=%zu over=%d\n",
            (which == 0u) ? "V" : "I",
            rounds.size(), roundsRunAll, clearedAll, meshesAll,
            spanAll / (1024.0 * 1024.0), costAll / (1024.0 * 1024.0),
            costAll ? (double)spanAll / (double)costAll : 0.0,
            roundsMs, budgetMs,
            proactiveArm ? "lead" : "fail",
            passMs, snapMs, walkMs, sortMs, roundsMs, enqMs,
            carriedN, deferEnq, s_walkBucket[which], s_carryStreak[which],
            segsAll, overBudget ? 1 : 0);
    }
    std::fflush(stdout);
}

/* BUG-A4-001 Option 2: getter for Haskell-side FFI. Lock-free relaxed-acquire
 * load; safe to call from any thread (typically the render thread reading
 * once per frame). */
uint64_t mesh_cache_get_tier_transition_completed_gen_impl() {
    return g_tier_transition_completed_gen.load(std::memory_order_acquire);
}

/* L1-i1 REFEED-GEN getter — the mesh-inventory change generation the refeed early-out
 * gates on (see g_meshInvGen). Lock-free acquire load; the render thread reads it once
 * per cache-miss frame at the top of engine_refeed_meshes_own. */
/* REFEED-JOURNAL rung 11: public entry points (outside the anonymous namespace). */
uint32_t mesh_inv_journal_drain_impl(uint8_t* out, uint32_t cap, uint32_t* overflow) {
    std::lock_guard<std::mutex> lk(g_invJournalMu);
    const size_t n = g_invJournal.size();
    const size_t c = (n < cap) ? n : cap;
    for (size_t i = 0; i < c; ++i) std::memcpy(out + i * 16, g_invJournal[i].data, 16);
    if (overflow) *overflow = (g_invJournalOverflow || n > cap) ? 1u : 0u;
    g_invJournal.clear();
    g_invJournalOverflow = false;
    return (uint32_t)c;
}
void mesh_inv_journal_negctl_impl(uint32_t dropSite) { g_invJournalNegctlSite = dropSite; }
uint64_t mesh_inv_journal_pushes_impl() { return g_invJournalPushes.load(std::memory_order_relaxed); }
uint64_t mesh_inventory_gen_impl() {
    return g_meshInvGen.load(std::memory_order_acquire);
}

/* L1-i1 REFEED-GEN ATTRIBUTION getter — copies the per-site bump totals into
 * out[0..min(count,maxOut)) and returns the site count (MIG_SITE_COUNT). Relaxed loads;
 * a slightly-skewed cross-thread snapshot is fine for a mod-120 telemetry line. Index
 * legend = the MeshInvGenSite enum declaration order (see the bumpBySite print). */
uint32_t mesh_inv_gen_site_counts_impl(uint64_t* out, uint32_t maxOut) {
    const uint32_t n = (uint32_t)MIG_SITE_COUNT;
    if (out) {
        const uint32_t lim = (n < maxOut) ? n : maxOut;
        for (uint32_t i = 0; i < lim; i++)
            out[i] = g_meshInvGenBySite[i].load(std::memory_order_relaxed);
    }
    return n;
}

/* BUMP-SITE NARROWING WITNESS getter — same shape/legend as the counts getter above,
 * but for bumps the walkability guard SUPPRESSED (see bump_mesh_inv_gen_if_walkable). */
uint32_t mesh_inv_gen_suppressed_counts_impl(uint64_t* out, uint32_t maxOut) {
    const uint32_t n = (uint32_t)MIG_SITE_COUNT;
    if (out) {
        const uint32_t lim = (n < maxOut) ? n : maxOut;
        for (uint32_t i = 0; i < lim; i++)
            out[i] = g_meshInvGenSuppressedBySite[i].load(std::memory_order_relaxed);
    }
    return n;
}

/* DEMOTE-PICK PING-PONG GRACE witness — cumulative candidates withheld from the LRU
 * demote pick because they were promoted back into HOT within the grace window. Each
 * one is a site-6 (or site-5) bump, plus its mirror promote, that never happened. */
uint64_t mesh_demote_pick_grace_skips_impl() {
    return g_demotePickPromoGraceSkips.load(std::memory_order_relaxed);
}

uint32_t mesh_cache_get_pending_demote_count_impl() {
    std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
    return static_cast<uint32_t>(g_pending_demotes.size());
}

/* [M1-PF lane M 10-03] The promote-rank provider setter (see mesh_cache.h and the block at
 * g_tier_drain_call_count). Defined OUTSIDE the anonymous namespace on purpose: the DLL's drain
 * wrapper (renderer_c_api.cpp) links against it. */
void mesh_cache_set_promote_rank_fn_impl(MeshPromoteRankFn fn) { g_pf_rank_fn = fn; }

uint32_t mesh_cache_get_pending_promote_count_impl() {
    std::lock_guard<std::mutex> lock(g_tier_queue_mutex);
    return static_cast<uint32_t>(g_pending_promotes.size());
}

/* Session-43 Phase 1b a2 PRIMARY telemetry accessor: drain-delta histogram +
 * FIF-boundary signature. Lock-free relaxed loads. */
void mesh_cache_get_drain_delta_stats_impl(uint64_t* out_b02,
                                           uint64_t* out_b34,
                                           uint64_t* out_b58,
                                           uint64_t* out_b9p,
                                           uint64_t* out_fif_boundary) {
    if (out_b02)          *out_b02          = g_drain_delta_bucket_0_2.load(std::memory_order_relaxed);
    if (out_b34)          *out_b34          = g_drain_delta_bucket_3_4.load(std::memory_order_relaxed);
    if (out_b58)          *out_b58          = g_drain_delta_bucket_5_8.load(std::memory_order_relaxed);
    if (out_b9p)          *out_b9p          = g_drain_delta_bucket_9_plus.load(std::memory_order_relaxed);
    if (out_fif_boundary) *out_fif_boundary = g_fif_boundary_slot_reuses.load(std::memory_order_relaxed);
}

/* [DEDUP C2 accounting, 2026-09-22] RESIDENT WALK -- the headline byte reading, measured at the
 * allocator. For every live handle: the main slot's vertex bytes when device-resident, and each
 * generated band lane's vertex and index bytes, each sized by the device
 * atlas's own reservation (Renderer_GetDeviceAtlasSuballoc -> slotSize, the footprint the atlas
 * actually spends). An identity-space band has vertex_buffer == 0 and contributes 0 vertex bytes
 * BY MEASUREMENT, not by assumption: a band that still owns a VB is sized like any other buffer.
 * Render thread only (called from the per-frame dedup tick); takes g_live_mesh_mutex alone, like
 * the compaction walk, and holds no other lock while holding it. */
void mesh_cache_dedup_resident_walk(DedupResidentWalk* out) {
    if (!out) return;
    DedupResidentWalk w{};
    auto sizeOf = [&](BufferHandle_C bh, uint64_t& acc) {
        if (bh == 0) return;
        uint32_t which = 0u, off = 0u, sz = 0u;
        if (Renderer_GetDeviceAtlasSuballoc(static_cast<BufferHandle>(bh), &which, &off, &sz)) acc += sz;
        else ++w.unmeasured;
    };
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        for (MeshBuffersC_S* h : g_live_meshes) {
            ++w.handles;
            if (h->tier_state.load(std::memory_order_acquire) == MESH_TIER_HOT) ++w.hot;
            /* Main slot: counted when it is in the DEVICE vertex atlas (a WARM handle's main slot
             * lives in the host atlas and is not device-resident -- counted as unmeasured instead).
             * Band lanes are counted for EVERY live handle: a demote moves only the main slot, so a
             * WARM handle's band lanes still occupy the device atlas. */
            uint64_t mv = 0;
            sizeOf(h->vertex_buffer, mv);
            w.mainVbBytes += mv;
            if (h->is_rigged) { ++w.rigged; w.mainVbRiggedBytes += mv; }
            if (dedup_handle_locked_by_bands(h)) ++w.lockedByBands;
            const LODBuffersC_Internal& m = h->medium_lod;
            if (m.present && m.dedup_ib_bytes) {
                ++w.band1Lanes; if (m.dedup_identity) ++w.band1Identity;
                sizeOf(m.vertex_buffer, w.band1VbBytes);
                sizeOf(m.index_buffer, w.band1IbBytes);
            }
            const LODBuffersC_Internal& l = h->low_lod;
            if (l.present && l.dedup_ib_bytes) {
                ++w.band2Lanes; if (l.dedup_identity) ++w.band2Identity;
                sizeOf(l.vertex_buffer, w.band2VbBytes);
                sizeOf(l.index_buffer, w.band2IbBytes);
            }
        }
    }
    *out = w;
}
void mesh_cache_ladder_lane_census(std::vector<LadderLaneRef>& out) {   /* [CHG3] see mesh_cache.h */
    out.clear();
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (MeshBuffersC_S* h : g_live_meshes) {
        if (!h->uuid_registered) continue;
        for (int k = 0; k < 2; ++k) {
            const LODBuffersC_Internal& L = (k == 0) ? h->medium_lod : h->low_lod;
            if (!L.present || !L.dedup_ib_bytes) continue;
            LadderLaneRef r{};
            std::memcpy(r.uuid, h->uuid, 16);
            r.k = (uint8_t)k;
            r.reachable = (L.vertex_buffer == 0 && L.index_buffer != 0) ? 1u : 0u;   /* ladder_lane_detach's precondition */
            out.push_back(r);
        }
    }
}
void mesh_cache_create_class_walk(CreateClassWalk* out) {   /* [C5-DIAG] see mesh_cache.h */
    if (!out) return;
    CreateClassWalk w{};
    auto sizeOf = [](BufferHandle_C bh, uint64_t& acc) {
        if (bh == 0) return;
        uint32_t which = 0u, off = 0u, sz = 0u;
        if (Renderer_GetDeviceAtlasSuballoc(static_cast<BufferHandle>(bh), &which, &off, &sz)) acc += sz;
    };
    {
        std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
        for (MeshBuffersC_S* h : g_live_meshes) {
            const int k = h->ladder_hash != 0 ? (h->ladder_attached ? 3 : 2) : (h->ladder_pending_key != 0 ? 1 : 0);
            uint64_t mv = 0, mi = 0, lv = 0, li = 0;
            sizeOf(h->vertex_buffer, mv);
            sizeOf(h->index_buffer, mi);
            for (const LODBuffersC_Internal* l : { &h->medium_lod, &h->low_lod, &h->lowest_lod })
                if (l->present) { sizeOf(l->vertex_buffer, lv); sizeOf(l->index_buffer, li); }
            ++w.handles[k]; w.mainVb[k] += mv; w.mainIb[k] += mi; w.lodVb[k] += lv; w.lodIb[k] += li;
            if (h->is_rigged) { ++w.rHandles[k]; w.rMainVb[k] += mv; w.rMainIb[k] += mi; w.rLodVb[k] += lv; w.rLodIb[k] += li; }   /* [LADWIT (c)] */
        }
    }
    *out = w;
}
#include "mesh_lod_state.inc"

/* [R3 2026-09-23] live-ladder registry (see mesh_cache.h). Leaf mutex; never held across any other lock. */
static std::mutex g_ladderLiveMu;
static std::unordered_map<uint64_t, int> g_ladderLive;
void mesh_cache_ladder_live_note(uint64_t lh, int delta) {
    if (lh == 0) return;
    std::lock_guard<std::mutex> lk(g_ladderLiveMu);
    const int v = (g_ladderLive[lh] += delta);
    if (v <= 0) g_ladderLive.erase(lh);
}
bool mesh_cache_ladder_live(uint64_t lh) {
    if (lh == 0) return false;
    std::lock_guard<std::mutex> lk(g_ladderLiveMu);
    return g_ladderLive.count(lh) != 0;
}

/* [DECIM-PROBE] see mesh_cache.h */
bool ladder_probe_armed() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_DECIM_PROBE"); return e && e[0] == '1'; }();
    return on;
}
void mesh_cache_ladder_range_maps(std::vector<LadderRangeMap>& toHigh, std::vector<LadderRangeMap>& toCoarse,
                                  uint32_t& ladderHandles, uint32_t& trimmedHandles) {
    toHigh.clear(); toCoarse.clear(); ladderHandles = 0; trimmedHandles = 0;
    auto base = [](BufferHandle_C bh, uint32_t& out) -> bool {
        uint32_t which = 0, off = 0, sz = 0;
        if (!Renderer_GetDeviceAtlasSuballoc(static_cast<BufferHandle>(bh), &which, &off, &sz)) return false;
        out = static_cast<uint32_t>(off / 2u); return true;
    };
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (const auto& kv : g_mesh_by_uuid) {
        MeshBuffersC_S* h = kv.second;
        if (!h || !h->ladder_hash) continue;
        ++ladderHandles;
        if (h->ladder_trimmed) { ++trimmedHandles; continue; }
        uint32_t hb = 0;
        if (!base(h->index_buffer, hb)) continue;
        const LODBuffersC_Internal* lanes[2] = { &h->medium_lod, &h->low_lod };
        for (int li = 0; li < 2; ++li) {
            const LODBuffersC_Internal& L = *lanes[li];
            if (!L.present || L.vertex_buffer != 0 || !L.index_buffer || L.submesh_count != h->submesh_count) continue;
            uint32_t lb = 0;
            if (!base(L.index_buffer, lb)) continue;
            toHigh.push_back({ lb, L.index_count, hb, h->index_count });
            if (li == 0) toCoarse.push_back({ hb, h->index_count, lb, L.index_count });
            for (uint32_t f = 0; f < L.submesh_count; ++f) {
                const MeshBuffersRange_C& a = L.submesh_ranges[f];
                const MeshBuffersRange_C& b = h->submesh_ranges[f];
                if (a.index_count <= 0 || b.index_count <= 0) continue;
                toHigh.push_back({ lb + (uint32_t)a.start_index, (uint32_t)a.index_count, hb + (uint32_t)b.start_index, (uint32_t)b.index_count });
                if (li == 0) toCoarse.push_back({ hb + (uint32_t)b.start_index, (uint32_t)b.index_count, lb + (uint32_t)a.start_index, (uint32_t)a.index_count });
            }
        }
    }
}

/* [CHG4 TRI-DRAWN] see mesh_cache.h. A lane's indices are LOCAL to its own IB (a record's firstIndex = the face's
 * start_index), so the key is the IB handle and the faces are matched by (start, count). */
void mesh_cache_ladder_lane_high_map(std::unordered_map<uint64_t, LadderLaneHigh>& out) {
    out.clear();
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (MeshBuffersC_S* h : g_live_meshes) {
        if (!h->ladder_hash || h->ladder_trimmed || !h->submesh_ranges) continue;
        for (const LODBuffersC_Internal* L : { &h->medium_lod, &h->low_lod }) {
            if (!L->present || !L->index_buffer || !L->submesh_ranges || L->submesh_count != h->submesh_count) continue;
            LadderLaneHigh& e = out[(uint64_t)L->index_buffer];
            e.laneTotal = L->index_count; e.highTotal = h->index_count;
            e.faces.clear(); e.faces.reserve(L->submesh_count);
            for (uint32_t f = 0; f < L->submesh_count; ++f)
                e.faces.push_back({ (uint32_t)L->submesh_ranges[f].start_index, (uint32_t)L->submesh_ranges[f].index_count,
                                    (uint32_t)h->submesh_ranges[f].index_count });
        }
    }
}

/* [CHG5 lane M 10-07] see mesh_cache.h. Trimmed meshes count too: their present lanes are drawable IBs. */
static std::atomic<uint64_t> g_ladderLaneIbGen{1};
uint64_t mesh_cache_ladder_lane_gen() { return g_ladderLaneIbGen.load(std::memory_order_relaxed); }
void mesh_cache_ladder_lane_gen_bump() { g_ladderLaneIbGen.fetch_add(1, std::memory_order_relaxed); }
void mesh_cache_ladder_lane_ibs(std::vector<uint64_t>& out) {
    out.clear();
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (MeshBuffersC_S* h : g_live_meshes) {
        if (!h->ladder_hash) continue;
        for (const LODBuffersC_Internal* L : { &h->medium_lod, &h->low_lod })
            if (L->present && L->index_buffer) out.push_back((uint64_t)L->index_buffer);
    }
}

/* [R4 IB residency] see mesh_cache.h */
void mesh_cache_note_lane_change(MeshBuffersC_S* h) { bump_mesh_inv_gen_j(MIG_LOD_SWAP, h); mesh_cache_ladder_lane_gen_bump(); }
extern std::atomic<int64_t> g_ladderLaneIbDetached;
std::atomic<int64_t> g_ladderLaneIbDetached{0};
static std::atomic<uint64_t> g_ladderLaneDetachN{0};   /* [CHG4] [LADDER-CHURN] retire term (render thread writes) */
uint64_t ladder_lane_detach_count() { return g_ladderLaneDetachN.load(std::memory_order_relaxed); }
bool ladder_lane_detach(MeshBuffersC_S* h, int k, std::vector<uint32_t>* avOut) {
    if (!h || k < 0 || k > 1) return false;
    LODBuffersC_Internal& L = (k == 0) ? h->medium_lod : h->low_lod;
    if (!L.present || L.vertex_buffer != 0 || L.index_buffer == 0) return false;
    uint32_t _rb[256];
    const uint32_t sk = engine_scene_remove_skinned_by_buffer(0, L.index_buffer, _rb, 256);
    push_skinned_redispatch_avatars(_rb, sk < 256 ? sk : 256);
    if (avOut) avOut->insert(avOut->end(), _rb, _rb + (sk < 256 ? sk : 256));   /* [CHG4] [SKDIRTY-CAUSE] laneRetire */
    g_ladderLaneDetachN.fetch_add(1, std::memory_order_relaxed);
    mesh_cache_ladder_lane_gen_bump();   /* [CHG5] perf.csv ladLaneDraws */
    uint32_t _nrb[256];
    const uint32_t nr = engine_scene_remove_nonrigged_by_buffer(0, L.index_buffer, _nrb, 256);
    push_nonrigged_redispatch_lids(_nrb, nr < 256 ? nr : 256);
    dedup_band_lane_retired(k + 1, L, sk, nr, "detach");
    g_ladderLaneIbDetached.fetch_add((int64_t)L.index_count * 2, std::memory_order_relaxed);
    queue_buffer_for_destroy(L.index_buffer);
    delete[] L.submesh_ranges;
    const uint32_t gen = L.slot_gen;
    L.present = 0; L.vertex_buffer = 0; L.index_buffer = 0; L.index_count = 0;
    L.submesh_count = 0; L.submesh_ranges = nullptr; L.frac_built = 0.0f;
    L.dedup_vb_bytes = 0; L.dedup_ib_bytes = 0; L.dedup_identity = 0; L.dedup_main_gen = 0;
    L.ladder_dcert = 0.0f; L.ladder_level = 0;
    L.slot_gen = gen + 1;
    bump_mesh_inv_gen_j(MIG_LOD_SWAP, h);
    return true;
}
