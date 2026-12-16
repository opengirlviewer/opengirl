#pragma once
#include "renderer_c_api.h"
#include <cstdint>

/* E-1 eviction port (lane-ALPHA 2026-10-27; memory/lanes/lane-ALPHA_EVICTPORT_DESIGN_2026-10-27.md s2-s4).
 * The eviction pass's tier12 block -- frustum re-entry grace set, Tier-1 / Tier-2 demote picks and the
 * T1SKIP guard -- in ONE render-thread call per pass. Replaces the Haskell grace traversal
 * (MeshEviction.hs gracedMeshProtect) and the per-tier evictOldestV2 marshal.
 *
 * PIN_RENDER: hs-render only, no worker thread, no job_parallel_for; the union and the pick reach the SAME
 * protect_build_union + mesh_query_oldest_hot_impl ranking the v2 entry uses (not one ranking line changes).
 * Stays Haskell (PIN_SEQ): building the release actions from the returned picks, deferred-destroy arming,
 * mcLastEvictFrameRef / mcEvictionCumRef, the [MeshLRU] lines.
 *
 * Grace stamps: the engine keeps its own lid -> last-in-frustum-frame table, fed from the SAME {entered,left}
 * pair Haskell drains (captured inside engine_frustum_drain_*; applied only on a pass where Haskell says it
 * noted that pair). Haskell keeps its IntMap as the reference arm's state and the oracle's input.
 *
 * Same-epoch fold (2026-10-28, Envy ruling ENVY_RULING_E1NVO_RESULT_2026-10-28.md addenda 1-2; fix page
 * lane-ALPHA_E1_SAME_EPOCH_FIX_PAGE_2026-10-28.md (A)): TWO calls per pass. engine_evict_tier_window applies
 * the drained pair and the prune's expiry half, then returns the in-window lids; Haskell looks each one up in
 * THE objectsRaw snapshot the reference reads and passes the rows (EvictTierRow) to engine_evict_tier_run,
 * which folds them and runs the prune's presence half on them. The grace path never reads the live scene
 * store, so the fold sees the reference's rows: same time point, same nearby window, same DBUF bundle. */

struct EvictTierIn {
    int64_t  frame;           /* Haskell frameCount: the stamp + grace-cutoff clock */
    int64_t  grace_frames;    /* frustGraceFrames (member iff stamp > frame - grace_frames) */
    uint64_t cur_frame;       /* mcRenderFrame: the LRU pick's render clock */
    uint32_t grace_enabled;   /* frustGraceEnabled */
    uint32_t grace_noted;     /* noteFrustGraceDelta ran this pass: apply the last drained pair */
    uint32_t grace_prune;     /* the mod-120 [FRUSTGRACE] prune ran this pass */
    uint32_t grace_valve;     /* combinedPressure > frustGraceHiWater && not yieldActive */
    uint32_t want_grace;      /* not evictGraceGateOn || willEvict || (frame+2) mod 120 == 0 */
    uint32_t flags;           /* protFlags (bit0 fp, bit1 dp, bit2 vis) */
    const uint8_t* extra;     /* Haskell remainder = fullProtectExtra U admit; 16 B, ascending unique */
    uint32_t extra_n;
    uint32_t t1_due;          /* the whole Tier-1 gate, cacheSz > 1000 included */
    uint32_t t1_n;            /* <= EVICT_TIER_T1_CAP */
    uint32_t t2_due;          /* curAtlasFull > prevAtlasFull */
    uint32_t t2_n;            /* <= EVICT_TIER_T2_CAP */
    uint64_t t1_min_age, t2_min_age;
    uint64_t sig_v_used, sig_i_used, sig_cache_sz;   /* T1SKIP signature scalars */
    uint32_t skip_on;         /* OPENGIRL_T1SKIP (default 1) */
    uint32_t oracle;          /* bit0 = this pass is compared by the Haskell oracle; bit1 = oracle leg (dry on EVERY skip) */
    uint32_t negctl;          /* bit0 EVICT_CPP_NEGCTL (oracle passes: drop the smallest grace member);
                                 bit1 T1SKIP_NEGCTL (a): perturb a signature field after the hash;
                                 bit2 T1SKIP_NEGCTL (b): force skips regardless of signature/deadline (30 cap) */
    uint32_t reserved;
    /* Set between the two calls (engine_evict_tier_window reads none of these): */
    const uint8_t* rows;      /* rows_n EvictTierRow, one per lid the window call returned, in its order */
    uint32_t rows_n;          /* MUST equal the window call's count (run returns -3 otherwise) */
    uint32_t reserved2;
};

/* One in-window lid as the reference snapshot (Haskell objectsRaw) sees it. 24 B, read by number. */
struct EvictTierRow {
    uint32_t lid;
    uint8_t  present;         /* Map.member lid objectsRaw */
    uint8_t  has_mesh;        /* present && soMeshID == Just mesh */
    uint8_t  pad[2];
    uint8_t  mesh[16];        /* valid iff has_mesh */
};

enum { EVICT_TIER_T1_CAP = 1024, EVICT_TIER_T2_CAP = 128 };

struct EvictTierOut {
    uint32_t grace_suppressed, grace_valve_hit, grace_built, grace_n;
    uint32_t stamps_n;        /* live stamp count after this pass's delta (IntMap.size gStamps) */
    uint32_t t1_ran, t1_skipped, t1_dry, t1_n;
    uint32_t t2_ran, t2_n;
    uint32_t union_n;         /* Tier-1 union size the pick saw (0 if Tier-1 not due) */
    uint64_t union_hash;      /* hash of that union (oracle compare) */
    uint64_t skipped_cum, dry_cum, skip_mism_cum, hash_mism_cum;
    uint64_t end_sig_cum, end_deadline_cum, end_cap_cum;
    uint64_t span_ticks[3];   /* grace (from the window call's entry) / t1 / t2, QPC */
    uint8_t  t1_uuids[EVICT_TIER_T1_CAP * 16];
    uint64_t t1_frames[EVICT_TIER_T1_CAP];
    uint8_t  t2_uuids[EVICT_TIER_T2_CAP * 16];
    uint64_t t2_frames[EVICT_TIER_T2_CAP];
};

/* Internal hooks (not exported). draw_builder.cpp: the drains call evict_tier_note_drained before they clear;
 * evict_tier_protect_union wraps the static protect_build_union. mesh_cache.cpp: the pick with deadlines.
 * C linkage: the two union hooks are DEFINED inside draw_builder.cpp's long extern "C" block. */
extern "C" {
void evict_tier_note_drained(int which /*0 entered, 1 left*/, const uint32_t* lids, uint32_t n);
void evict_tier_protect_union(const uint8_t* extra, uint32_t extraN, uint32_t flags,
                              const uint8_t** flat, uint32_t* count);
void evict_tier_current_union(const uint8_t** flat, uint32_t* count);   /* the last built union, no rebuild */
}

extern "C" {
/* Call 1 of 2 per pass. Applies the drained pair and (on a prune pass) the expiry half of the prune, then
 * returns the in-window lids (stamp > frame - grace_frames), borrowed until the run: all of them on a prune
 * pass, or when the grace set is built and the valve is shut; none otherwise. *k = their count; *liveGen =
 * scene_get_generation() at this call (print-only context next to efiObjectsRawGen). */
RENDERER_API const uint32_t* engine_evict_tier_window(const EvictTierIn* in, uint32_t* k, uint64_t* liveGen);
/* Call 2 of 2. Needs this pass's window call (else -2) and one row per returned lid (else -3); nothing is
 * changed on either error. */
RENDERER_API int32_t engine_evict_tier_run(const EvictTierIn* in, EvictTierOut* out);
/* Report-only window-segment stats (window call entry -> run call entry: the lid walk, the Haskell lookups,
 * the row pokes, two crossings), over the passes that asked for rows. out8: [0] those passes, [1] p50 us,
 * [2] p99 us (1 us buckets, lower edges), [3] max ns, [4] sum ns, [5] k p50 (8-lid buckets), [6] k max,
 * [7] foldNoRows (TRIPWIRE, cumulative: a fold on a pass whose window call asked for no rows; bar 0). */
RENDERER_API void engine_evict_tier_win_stats(uint64_t* out8);
/* Oracle-only borrowed views, valid until the next run: the sorted grace set of the last build. */
RENDERER_API const uint8_t* engine_evict_tier_grace(uint32_t* count);
/* Hash of the engine's CURRENT protect union (after any v2 / tier call): the oracle's union compare. */
RENDERER_API uint64_t engine_evict_tier_union_hash(void);
/* Oracle reference pick: the v2 union of `extra` + the SAME ranking, DRY (no pickGrace witness bump). */
RENDERER_API uint32_t engine_evict_tier_dry_pick(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                                 const uint8_t* extra, uint32_t extraN, uint32_t flags,
                                                 uint8_t* outUuids, uint64_t* outFrames);
/* Tier-B (the preemptive count cap, MeshEviction.hs Tier-B site): `extra` (the Haskell remainder, 16 B
 * ascending unique) U THIS pass's grace set from engine_evict_tier_run, through the SAME union + ranking.
 * A real pick (witness counted). Call it only after this pass's engine_evict_tier_run. */
RENDERER_API uint32_t engine_evict_tier_pick_grace(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                                   const uint8_t* extra, uint32_t extraN, uint32_t flags,
                                                   uint8_t* outUuids, uint64_t* outFrames);
/* QC fixture: the SAME grace fold as production (rows built from POD objects, as Haskell builds them from
 * objectsRaw). Returns the member count; out16 gets the sorted unique mesh ids. sabotage=1 drops the
 * smallest member. */
RENDERER_API uint32_t engine_evict_tier_grace_fold_pod(const uint32_t* stampLids, const int64_t* stampFrames,
    uint32_t n, int64_t cutoff, const uint32_t* objLids, const uint8_t* objHasMesh, const uint8_t* objMesh16,
    uint32_t m, uint32_t sabotage, uint8_t* out16, uint32_t cap);
}
