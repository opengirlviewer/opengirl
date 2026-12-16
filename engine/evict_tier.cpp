#include "evict_tier.h"
#include "mesh_cache.h"
#include "scene_object_manager.h"
#include <windows.h>
#include <algorithm>
#include <array>
#include <cstddef>
#include <cstring>
#include <iterator>
#include <unordered_map>
#include <vector>

/* E-1 eviction port. Contract in evict_tier.h. PIN_RENDER throughout: every static below is touched only on
 * hs-render (the frustum drains, engine_evict_tier_run, the oracle views). The QC fixture touches none. */

typedef std::array<uint8_t, 16> TierUuid;   /* operator< = memcmp order = Data.Set LLUUID order */
static_assert(sizeof(TierUuid) == 16, "TierUuid vectors are read as flat 16N buffers");

/* src/Viewer/EvictTier.hs pokes / peeks these structs BY NUMBER (persistent malloc buffers, no Storable
 * instance). Any layout change must fail the build HERE, never shift a field under the Haskell side. */
static_assert(offsetof(EvictTierIn, frame) == 0 && offsetof(EvictTierIn, grace_frames) == 8
           && offsetof(EvictTierIn, cur_frame) == 16 && offsetof(EvictTierIn, grace_enabled) == 24
           && offsetof(EvictTierIn, grace_noted) == 28 && offsetof(EvictTierIn, grace_prune) == 32
           && offsetof(EvictTierIn, grace_valve) == 36 && offsetof(EvictTierIn, want_grace) == 40
           && offsetof(EvictTierIn, flags) == 44 && offsetof(EvictTierIn, extra) == 48
           && offsetof(EvictTierIn, extra_n) == 56 && offsetof(EvictTierIn, t1_due) == 60
           && offsetof(EvictTierIn, t1_n) == 64 && offsetof(EvictTierIn, t2_due) == 68
           && offsetof(EvictTierIn, t2_n) == 72 && offsetof(EvictTierIn, t1_min_age) == 80
           && offsetof(EvictTierIn, t2_min_age) == 88 && offsetof(EvictTierIn, sig_v_used) == 96
           && offsetof(EvictTierIn, sig_i_used) == 104 && offsetof(EvictTierIn, sig_cache_sz) == 112
           && offsetof(EvictTierIn, skip_on) == 120 && offsetof(EvictTierIn, oracle) == 124
           && offsetof(EvictTierIn, negctl) == 128 && offsetof(EvictTierIn, rows) == 136
           && offsetof(EvictTierIn, rows_n) == 144 && sizeof(EvictTierIn) == 152,
              "EvictTierIn layout is mirrored by number in src/Viewer/EvictTier.hs");
static_assert(offsetof(EvictTierRow, lid) == 0 && offsetof(EvictTierRow, present) == 4
           && offsetof(EvictTierRow, has_mesh) == 5 && offsetof(EvictTierRow, mesh) == 8
           && sizeof(EvictTierRow) == 24,
              "EvictTierRow layout is mirrored by number in src/Viewer/EvictTier.hs");
static_assert(offsetof(EvictTierOut, grace_suppressed) == 0 && offsetof(EvictTierOut, grace_valve_hit) == 4
           && offsetof(EvictTierOut, grace_built) == 8 && offsetof(EvictTierOut, grace_n) == 12
           && offsetof(EvictTierOut, stamps_n) == 16 && offsetof(EvictTierOut, t1_ran) == 20
           && offsetof(EvictTierOut, t1_skipped) == 24 && offsetof(EvictTierOut, t1_dry) == 28
           && offsetof(EvictTierOut, t1_n) == 32 && offsetof(EvictTierOut, t2_ran) == 36
           && offsetof(EvictTierOut, t2_n) == 40 && offsetof(EvictTierOut, union_n) == 44
           && offsetof(EvictTierOut, union_hash) == 48 && offsetof(EvictTierOut, skipped_cum) == 56
           && offsetof(EvictTierOut, dry_cum) == 64 && offsetof(EvictTierOut, skip_mism_cum) == 72
           && offsetof(EvictTierOut, hash_mism_cum) == 80 && offsetof(EvictTierOut, end_sig_cum) == 88
           && offsetof(EvictTierOut, end_deadline_cum) == 96 && offsetof(EvictTierOut, end_cap_cum) == 104
           && offsetof(EvictTierOut, span_ticks) == 112 && offsetof(EvictTierOut, t1_uuids) == 136
           && offsetof(EvictTierOut, t1_frames) == 16520 && offsetof(EvictTierOut, t2_uuids) == 24712
           && offsetof(EvictTierOut, t2_frames) == 26760 && sizeof(EvictTierOut) == 27784,
              "EvictTierOut layout is mirrored by number in src/Viewer/EvictTier.hs");

static std::unordered_map<uint32_t, int64_t> g_tierStamp;  /* lid -> last-in-frustum frame (Haskell clock) */
static std::vector<uint32_t> g_tierDrEnt, g_tierDrLeft;    /* the LAST drained pair (assigned, not accumulated) */
static std::vector<uint32_t> g_tierWinLids;                 /* the window call's in-window lids (borrowed by Haskell) */
static std::vector<TierUuid> g_tierGrace;                   /* THE grace set of the last build: sorted, unique */
static std::vector<TierUuid> g_tierExtra;                   /* remainder U grace */
static std::vector<TierUuid> g_tierPicks;                   /* Tier-1 picks, sorted (Tier-2's justDemoted) */
static std::vector<TierUuid> g_tierExtra2;                  /* remainder U grace U Tier-1 picks */

struct TierSkip {
    bool     active = false;
    uint64_t sig = 0;
    uint32_t len = 0;
    uint64_t dlRender = UINT64_MAX, dlDestroy = UINT64_MAX;
};
static TierSkip g_skip;
static uint64_t g_skippedCum = 0, g_dryCum = 0, g_skipMismCum = 0, g_hashMismCum = 0;
static uint64_t g_endSig = 0, g_endDl = 0, g_endCap = 0;

/* Window call -> run handshake (one window per run), and the report-only segment stats. */
static bool     g_winOpen = false;      /* a window call ran and its run has not yet */
static bool     g_winRows = false;      /* that window call asked for rows (a stats sample) */
static uint64_t g_winQ0 = 0;            /* QPC at that window call's entry */
enum { WIN_HIST = 4096 };
static uint64_t g_winSegHist[WIN_HIST + 1];   /* 1 us buckets; the last one = overflow */
static uint64_t g_winKHist[WIN_HIST + 1];     /* 8-lid buckets; the last one = overflow */
static uint64_t g_winN = 0, g_winSegSumNs = 0, g_winSegMaxNs = 0, g_winKMax = 0;
static uint64_t g_foldNoRowsCum = 0;          /* TRIPWIRE: a fold ran on a pass whose window call asked for no rows */

/* Called by engine_frustum_drain_entered/_left with exactly the lids they hand Haskell, before they clear.
 * Assigned, so a pass that drains twice (the A2 full-pull self-heal) keeps the LAST pair -- the one Haskell
 * passes to noteFrustGraceDelta. Applied only when the window call is told the note ran (grace_noted). */
void evict_tier_note_drained(int which, const uint32_t* lids, uint32_t n) {
    std::vector<uint32_t>& v = (which == 0) ? g_tierDrEnt : g_tierDrLeft;
    if (lids && n) v.assign(lids, lids + n);
    else v.clear();
}

static inline uint64_t tier_mix(uint64_t h, uint64_t w) {
    h ^= w + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
    return h * 0xff51afd7ed558ccdULL;
}
static uint64_t tier_hash_flat(const uint8_t* p, uint32_t n16) {
    uint64_t h = 0xcbf29ce484222325ULL;
    for (uint32_t i = 0; i < n16 * 2u; i++) {
        uint64_t w;
        std::memcpy(&w, p + (size_t)i * 8, 8);
        h = tier_mix(h, w);
    }
    return tier_mix(h, n16);
}
/* T1SKIP signature: the FULL union the pick sees (remainder, grace, fp, dp, vis) + every scalar input. */
static uint64_t tier_sig(uint64_t unionHash, const EvictTierIn* in) {
    uint64_t h = tier_mix(unionHash, in->t1_min_age);
    h = tier_mix(h, in->t1_n);
    h = tier_mix(h, in->flags);
    h = tier_mix(h, in->sig_cache_sz);
    h = tier_mix(h, in->sig_v_used);
    return tier_mix(h, in->sig_i_used);
}

/* THE grace fold, shared by production and the QC fixture: rows of the in-window lids (stamp > cutoff),
 * as the reference snapshot sees them -> the sorted unique mesh ids of those with a mesh. Haskell original
 * (MeshEviction.hs, the `gracedMeshProtect` binding): Set.fromList [ mid | (lid, f) <- IntMap.toList gStamps,
 * f > gCutoff, Just so <- [Map.lookup lid objectsRaw], Just mid <- [soMeshID so] ]. The rows ARE those
 * lookups (has_mesh = Just mid), made by Haskell on the same objectsRaw. Set semantics make the input order
 * irrelevant, so sort+unique is the same value. */
static void grace_fold_rows(const EvictTierRow* rows, uint32_t n, std::vector<TierUuid>& out) {
    out.clear();
    if (!rows || n == 0) return;
    out.reserve(n);
    for (uint32_t i = 0; i < n; i++) {
        if (!rows[i].has_mesh) continue;
        TierUuid u;
        std::memcpy(u.data(), rows[i].mesh, 16);
        out.push_back(u);
    }
    std::sort(out.begin(), out.end());
    out.erase(std::unique(out.begin(), out.end()), out.end());
}

static inline uint64_t tier_qpc() {
    LARGE_INTEGER q;
    QueryPerformanceCounter(&q);
    return (uint64_t)q.QuadPart;
}

static uint64_t tier_ticks_to_ns(uint64_t t) {
    static uint64_t freq = 0;
    if (freq == 0) {
        LARGE_INTEGER f;
        QueryPerformanceFrequency(&f);
        freq = f.QuadPart > 0 ? (uint64_t)f.QuadPart : 1;
    }
    return (uint64_t)((double)t * 1e9 / (double)freq);
}

extern "C" RENDERER_API const uint32_t* engine_evict_tier_window(const EvictTierIn* in, uint32_t* k,
                                                                 uint64_t* liveGen) {
    if (k) *k = 0;
    if (liveGen) *liveGen = scene_get_generation();
    if (!in) return nullptr;
    const uint64_t q0 = tier_qpc();

    /* 1. The drained pair, in noteFrustGraceDelta's order: LEFT stamped @frame, THEN ENTERED deleted. */
    if (in->grace_enabled && in->grace_noted) {
        for (uint32_t lid : g_tierDrLeft) g_tierStamp[lid] = in->frame;
        for (uint32_t lid : g_tierDrEnt)  g_tierStamp.erase(lid);
    }
    g_tierDrEnt.clear();
    g_tierDrLeft.clear();

    /* 2a. The mod-120 [FRUSTGRACE] prune (keep stamp > cutoff && lid present), on the passes Haskell ran
     *     it: the expiry half here; the presence half in the run, on the rows. */
    const int64_t cutoff = in->frame - in->grace_frames;
    if (in->grace_enabled && in->grace_prune)
        for (auto it = g_tierStamp.begin(); it != g_tierStamp.end(); )
            if (it->second <= cutoff) it = g_tierStamp.erase(it); else ++it;

    /* The in-window lids, on the passes that use rows: a prune pass (all lids left are in-window), or a
     * built grace with the valve shut. The run's `suppressed` can only be MORE true than this test (the
     * presence half may empty the table), so every fold it does has its rows. */
    g_tierWinLids.clear();
    const bool built = in->want_grace || (in->t1_due && in->t1_n > 0) || (in->t2_due && in->t2_n > 0);
    const bool rows = in->grace_enabled && !g_tierStamp.empty()
                   && (in->grace_prune || (built && !in->grace_valve));
    if (rows)
        for (const auto& kv : g_tierStamp)
            if (kv.second > cutoff) g_tierWinLids.push_back(kv.first);

    g_winOpen = true;
    g_winRows = rows;
    g_winQ0 = q0;
    if (k) *k = (uint32_t)g_tierWinLids.size();
    return g_tierWinLids.empty() ? nullptr : g_tierWinLids.data();
}

extern "C" RENDERER_API int32_t engine_evict_tier_run(const EvictTierIn* in, EvictTierOut* out) {
    if (!in || !out) return -1;
    const uint64_t q0 = tier_qpc();
    out->grace_suppressed = out->grace_valve_hit = out->grace_built = out->grace_n = 0;
    out->stamps_n = 0;
    out->t1_ran = out->t1_skipped = out->t1_dry = out->t1_n = 0;
    out->t2_ran = out->t2_n = 0;
    out->union_n = 0;
    out->union_hash = 0;
    if (!g_winOpen) return -2;
    if (in->rows_n != (uint32_t)g_tierWinLids.size() || (in->rows_n && !in->rows)) return -3;
    g_winOpen = false;
    const EvictTierRow* rows = reinterpret_cast<const EvictTierRow*>(in->rows);
    const uint32_t rowsN = in->rows_n;
    if (g_winRows) {
        const uint64_t segNs = tier_ticks_to_ns(q0 - g_winQ0);
        const uint64_t us = segNs / 1000u;
        g_winSegHist[us < WIN_HIST ? us : WIN_HIST]++;
        g_winKHist[rowsN / 8u < WIN_HIST ? rowsN / 8u : WIN_HIST]++;
        g_winN++;
        g_winSegSumNs += segNs;
        if (segNs > g_winSegMaxNs) g_winSegMaxNs = segNs;
        if (rowsN > g_winKMax) g_winKMax = rowsN;
    }

    /* 2b. The prune's presence half: drop the in-window lids the snapshot does not hold (`Map.member lid
     *     objectsRaw`, MeshEviction.hs [FRUSTGRACE] block). On a prune pass the rows cover every lid left. */
    if (in->grace_enabled && in->grace_prune)
        for (uint32_t i = 0; i < rowsN; i++)
            if (!rows[i].present) g_tierStamp.erase(rows[i].lid);
    out->stamps_n = (uint32_t)g_tierStamp.size();

    /* 3. Valve + gated build (the Haskell gSuppressed / wantGrace logic). A due tier also forces the
     *    build: the Haskell set was a lazy thunk at every pick site (H2), so it was always available there. */
    bool suppressed = true;
    if (in->grace_enabled && !g_tierStamp.empty()) {
        if (in->grace_valve) out->grace_valve_hit = 1;
        else suppressed = false;
    }
    out->grace_suppressed = suppressed ? 1u : 0u;
    const uint32_t t1n = in->t1_n < (uint32_t)EVICT_TIER_T1_CAP ? in->t1_n : (uint32_t)EVICT_TIER_T1_CAP;
    const uint32_t t2n = in->t2_n < (uint32_t)EVICT_TIER_T2_CAP ? in->t2_n : (uint32_t)EVICT_TIER_T2_CAP;
    const bool t1Due = in->t1_due && t1n > 0;
    const bool t2Due = in->t2_due && t2n > 0;
    g_tierGrace.clear();
    if (in->want_grace || t1Due || t2Due) {
        out->grace_built = in->want_grace ? 1u : 0u;
        if (!suppressed) {
            /* rows = every in-window lid (the window call's `rows` test holds whenever this branch runs);
             * any of them the presence half just erased has present = 0, hence has_mesh = 0.
             * TRIPWIRE (Envy ruling ENVY_RULING_E1_SAME_EPOCH_DIFF_2026-10-28.md item 1): that implication is
             * by construction; count any pass where it fails, so an edit to either test shows. Bar = 0. */
            if (!g_winRows) g_foldNoRowsCum++;
            grace_fold_rows(rows, rowsN, g_tierGrace);
            /* NEGCTL (OPENGIRL_EVICT_CPP_NEGCTL=1, oracle passes only): drop the smallest member, so the
             * oracle MUST see a mismatch. Never on a ship leg. */
            if ((in->negctl & 1u) && (in->oracle & 1u) && !g_tierGrace.empty())
                g_tierGrace.erase(g_tierGrace.begin());
        }
        out->grace_n = (uint32_t)g_tierGrace.size();
    }
    const uint64_t q1 = tier_qpc();

    /* 4. Tier-1 extra = remainder U grace (both ascending unique). */
    if (t1Due || t2Due) {
        const TierUuid* ex = reinterpret_cast<const TierUuid*>(in->extra);
        const uint32_t exN = (in->extra && in->extra_n) ? in->extra_n : 0u;
        g_tierExtra.clear();
        g_tierExtra.reserve((size_t)exN + g_tierGrace.size());
        std::set_union(ex, ex + exN, g_tierGrace.begin(), g_tierGrace.end(),
                       std::back_inserter(g_tierExtra));
    }

    /* 5. Tier-1 (+ T1SKIP). */
    g_tierPicks.clear();
    if (t1Due) {
        out->t1_ran = 1;
        const uint8_t* uflat = nullptr;
        uint32_t un = 0;
        evict_tier_protect_union(g_tierExtra.empty() ? nullptr : g_tierExtra.front().data(),
                                 (uint32_t)g_tierExtra.size(), in->flags, &uflat, &un);
        const uint64_t uh = tier_hash_flat(uflat, un);
        const uint64_t sig = tier_sig(uh, in);
        out->union_n = un;
        out->union_hash = uh;
        bool skip = false;
        if (in->skip_on && g_skip.active) {
            const bool forced = (in->negctl & 4u) != 0;
            const bool cap    = g_skip.len >= 30u;
            const bool sigChg = sig != g_skip.sig;
            const bool dl     = in->cur_frame >= g_skip.dlRender
                             || mesh_destroy_clock_now() >= g_skip.dlDestroy;
            if (!cap && (forced || (!sigChg && !dl))) {
                skip = true;
            } else {
                if (cap) g_endCap++; else if (sigChg) g_endSig++; else g_endDl++;
                g_skip.active = false;
            }
        }
        if (skip) {
            g_skip.len++;
            g_skippedCum++;
            out->t1_skipped = 1;
            /* Dry check: every 8th skipped pass, every one on oracle legs. Side-effect-free pick on the same
             * LRU state; it must pick NOTHING. Then re-derive the signature from the full fields
             * (T1SKIP NEGCTL (a) perturbs one field after the hash, so the compare MUST fire). */
            if ((in->oracle & 2u) || (g_skip.len % 8u) == 0u) {
                g_dryCum++;
                out->t1_dry = 1;
                const uint32_t k = mesh_query_oldest_hot_ex(t1n, in->t1_min_age, in->cur_frame, uflat, un,
                                                            out->t1_uuids, out->t1_frames, 0, nullptr, nullptr);
                if (k > 0) g_skipMismCum++;
                EvictTierIn chk = *in;
                if (in->negctl & 2u) chk.sig_v_used ^= 1u;
                if (tier_sig(tier_hash_flat(uflat, un), &chk) != g_skip.sig) g_hashMismCum++;
            }
            out->t1_n = 0;   /* a skipped pass IS an empty sweep */
        } else {
            uint64_t dlR = UINT64_MAX, dlD = UINT64_MAX;
            const bool wantDl = in->skip_on != 0;
            const uint32_t k = mesh_query_oldest_hot_ex(t1n, in->t1_min_age, in->cur_frame, uflat, un,
                                                        out->t1_uuids, out->t1_frames, 1,
                                                        wantDl ? &dlR : nullptr, wantDl ? &dlD : nullptr);
            out->t1_n = k;
            /* A run starts after an EMPTY sweep. T1SKIP NEGCTL (b) starts one after ANY sweep, so a box whose
             * Tier-1 always picks something still gets forced skips the dry check must catch (G1). */
            if (in->skip_on && (k == 0 || (in->negctl & 4u))) {
                g_skip.active = true;
                g_skip.sig = sig;
                g_skip.len = 0;
                g_skip.dlRender = dlR;
                g_skip.dlDestroy = dlD;
            } else {
                g_skip.active = false;
            }
            for (uint32_t i = 0; i < k; i++) {
                TierUuid u;
                std::memcpy(u.data(), out->t1_uuids + (size_t)i * 16, 16);
                g_tierPicks.push_back(u);
            }
            std::sort(g_tierPicks.begin(), g_tierPicks.end());
        }
    } else {
        g_skip.active = false;   /* a pass with Tier-1 not due ends any run (conservative) */
    }
    const uint64_t q2 = tier_qpc();

    /* 6. Tier-2: protect = Tier-1 extra U Tier-1's picks (justDemoted, still engine-HOT this frame). */
    if (t2Due) {
        out->t2_ran = 1;
        g_tierExtra2.clear();
        g_tierExtra2.reserve(g_tierExtra.size() + g_tierPicks.size());
        std::set_union(g_tierExtra.begin(), g_tierExtra.end(), g_tierPicks.begin(), g_tierPicks.end(),
                       std::back_inserter(g_tierExtra2));
        const uint8_t* f2 = nullptr;
        uint32_t n2 = 0;
        evict_tier_protect_union(g_tierExtra2.empty() ? nullptr : g_tierExtra2.front().data(),
                                 (uint32_t)g_tierExtra2.size(), in->flags, &f2, &n2);
        out->t2_n = mesh_query_oldest_hot_ex(t2n, in->t2_min_age, in->cur_frame, f2, n2,
                                             out->t2_uuids, out->t2_frames, 1, nullptr, nullptr);
    }
    const uint64_t q3 = tier_qpc();

    out->skipped_cum = g_skippedCum;
    out->dry_cum = g_dryCum;
    out->skip_mism_cum = g_skipMismCum;
    out->hash_mism_cum = g_hashMismCum;
    out->end_sig_cum = g_endSig;
    out->end_deadline_cum = g_endDl;
    out->end_cap_cum = g_endCap;
    /* The grace span starts at the WINDOW call: its lid walk and the Haskell row lookups are grace work, and
     * MeshEviction's tier12 leaf split (trB1 = tCallA - rc + span0) must keep them in the grace leaf. */
    out->span_ticks[0] = q1 - g_winQ0;
    out->span_ticks[1] = q2 - q1;
    out->span_ticks[2] = q3 - q2;
    return 0;
}

static uint64_t tier_hist_pct(const uint64_t* h, uint64_t n, double p) {
    if (n == 0) return 0;
    uint64_t need = (uint64_t)((double)n * p);   /* nearest rank: ceil(n p), at least 1 */
    if ((double)need < (double)n * p) need++;
    if (need < 1) need = 1;
    uint64_t c = 0;
    for (uint32_t b = 0; b <= WIN_HIST; b++) {
        c += h[b];
        if (c >= need) return b;
    }
    return WIN_HIST;
}

extern "C" RENDERER_API void engine_evict_tier_win_stats(uint64_t* out8) {
    if (!out8) return;
    out8[0] = g_winN;
    out8[1] = tier_hist_pct(g_winSegHist, g_winN, 0.50);
    out8[2] = tier_hist_pct(g_winSegHist, g_winN, 0.99);
    out8[3] = g_winSegMaxNs;
    out8[4] = g_winSegSumNs;
    out8[5] = tier_hist_pct(g_winKHist, g_winN, 0.50) * 8u;
    out8[6] = g_winKMax;
    out8[7] = g_foldNoRowsCum;
}

extern "C" RENDERER_API const uint8_t* engine_evict_tier_grace(uint32_t* count) {
    if (count) *count = (uint32_t)g_tierGrace.size();
    return g_tierGrace.empty() ? nullptr : g_tierGrace.front().data();
}

extern "C" RENDERER_API uint64_t engine_evict_tier_union_hash(void) {
    const uint8_t* f = nullptr;
    uint32_t n = 0;
    evict_tier_current_union(&f, &n);
    return tier_hash_flat(f, n);
}

/* Oracle reference pick: the v2 union + the SAME ranking, DRY (no pickGrace witness bump). */
extern "C" RENDERER_API uint32_t engine_evict_tier_dry_pick(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                                           const uint8_t* extra, uint32_t extraN, uint32_t flags,
                                                           uint8_t* outUuids, uint64_t* outFrames) {
    const uint8_t* f = nullptr;
    uint32_t un = 0;
    evict_tier_protect_union(extra, extraN, flags, &f, &un);
    return mesh_query_oldest_hot_ex(n, minAge, curFrame, f, un, outUuids, outFrames, 0, nullptr, nullptr);
}

/* Tier-B: remainder U this pass's grace set (g_tierGrace, built by the run because Tier-B due implies
 * want_grace), the SAME union + ranking, a real pick. g_tierExtra2 is free scratch here (Tier-2 is done). */
extern "C" RENDERER_API uint32_t engine_evict_tier_pick_grace(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                                             const uint8_t* extra, uint32_t extraN, uint32_t flags,
                                                             uint8_t* outUuids, uint64_t* outFrames) {
    const TierUuid* ex = reinterpret_cast<const TierUuid*>(extra);
    const uint32_t exN = (extra && extraN) ? extraN : 0u;
    g_tierExtra2.clear();
    g_tierExtra2.reserve((size_t)exN + g_tierGrace.size());
    std::set_union(ex, ex + exN, g_tierGrace.begin(), g_tierGrace.end(), std::back_inserter(g_tierExtra2));
    const uint8_t* f = nullptr;
    uint32_t un = 0;
    evict_tier_protect_union(g_tierExtra2.empty() ? nullptr : g_tierExtra2.front().data(),
                             (uint32_t)g_tierExtra2.size(), flags, &f, &un);
    return mesh_query_oldest_hot_ex(n, minAge, curFrame, f, un, outUuids, outFrames, 1, nullptr, nullptr);
}

extern "C" RENDERER_API uint32_t engine_evict_tier_grace_fold_pod(const uint32_t* stampLids,
    const int64_t* stampFrames, uint32_t n, int64_t cutoff, const uint32_t* objLids,
    const uint8_t* objHasMesh, const uint8_t* objMesh16, uint32_t m, uint32_t sabotage,
    uint8_t* out16, uint32_t cap) {
    std::unordered_map<uint32_t, uint32_t> objAt;
    for (uint32_t j = 0; j < m; j++) objAt[objLids[j]] = j;
    /* The rows, built as Haskell builds them from objectsRaw (EvictTier.hs pokeRows). */
    std::vector<EvictTierRow> rows;
    for (uint32_t i = 0; i < n; i++) {
        if (stampFrames[i] <= cutoff) continue;
        EvictTierRow r{};
        r.lid = stampLids[i];
        auto it = objAt.find(r.lid);
        if (it != objAt.end()) {
            r.present = 1;
            r.has_mesh = objHasMesh[it->second] ? 1 : 0;
            if (r.has_mesh) std::memcpy(r.mesh, objMesh16 + (size_t)it->second * 16, 16);
        }
        rows.push_back(r);
    }
    std::vector<TierUuid> set;
    grace_fold_rows(rows.data(), (uint32_t)rows.size(), set);
    if (sabotage && !set.empty()) set.erase(set.begin());
    const uint32_t c = (uint32_t)set.size();
    for (uint32_t i = 0; i < c && i < cap; i++) std::memcpy(out16 + (size_t)i * 16, set[i].data(), 16);
    return c;
}
