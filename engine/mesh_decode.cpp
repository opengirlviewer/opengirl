// engine/mesh_decode.cpp — Stage 7: C++ SL .mesh decoder (non-rigged-first).
// See mesh_decode.h + memory/project_stage7_cpp_mesh_decode_spec.md.
//
// Byte-identical to the Haskell decode (MeshDecode.hs + MeshCache.hs non-rigged
// merge) so the existing shaders/draw path consume the buffers unchanged.
// CRITICAL: header = BIG-ENDIAN LLSD; geometry blobs = LITTLE-ENDIAN U16.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decode.h"
#include "skin_vertex_gpu.h"   // VQUANT: the skinned GPU record + its pack
#include "renderer_api.h"      // Renderer_CreateBuffer / Renderer_DestroyBuffer / BufferType / INVALID_BUFFER
#include "mesh_create_profile.h" // R47 Stage-1 sub-cost instrument (2026-08-18)
#include "pbr_tangent_generate.h"
#include "renderer_types.h"    // PBRVertex (52 bytes)
#include "mesh_decimate.h"  // R7.1 generated-LOD decimator
#include "ladder_pool.h"    // [R2] background ladder builder + ladder cache
#include "mesh_ladder.h"    // [R3] create from the ladder (ladder_view)
#include <condition_variable>   // [R4] residency worker
#include <deque>
#include <thread>
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>          // [R4] SetThreadPriority
#include "mesh_simplify.h"   // R7.2 area+topology-preserving band builder
#include <functional>   // R7.4 seam weld: std::function for the union-find
#include <set>          // R7.4
#include <tuple>        // R7.4
#include <mutex>        // [LAZYBAND] phase 1b pending-attach queue

/* R7.2 (2026-09-18): band-builder selection. DEFAULT **ON** as of 2026-09-21 -- this is now the SHIPPED
 * band builder and the R7.1 grid weld is the fallback.
 *
 * WHY THE DEFAULT FLIPPED. It shipped OFF while the operator was being proven, which left the DEFAULT
 * build running the R7.1 grid weld -- the operator that measured 107/107 topology FAILURES on 109 real
 * avatars and removes 189,498 boundary edges (it welds unrelated sheets of an open avatar together;
 * that is the webbing). yeuph's standing bar is "topology preserving and integral preserving ... I'm not
 * going to accept loss of fidelity", so shipping the weld by default was shipping the thing he ruled out.
 *
 * Measured on the SAME capture, resolution and 150 s leg (TestVenue_pbr_eep_20260902_204259):
 *   GENLOD_OP=0 (weld, the old default): [R71-GPU-DECIMATE] weld x350+ | host staging 5.5 MB,
 *       alloc 10.4 MB (mesh_decimate_gpu.cpp:194) | [MeshLODFallback] lod=medium_lod x20+ (the welded
 *       band is unusable and it falls back to a DENSER asset LOD) | gbufSkinnedMs 17.10
 *   GENLOD_OP=1 (operator):              [GENLOD-OP] TOPO-VIOLATIONS=0 | hostMB 0.0, allocMB 0.0
 *       (no staging at all) | gbufSkinnedMs 2.41
 * Those two legs are NOT equal-load (doSkin 8254 vs 958), so the 7x is DIRECTIONAL, not a frame-rate
 * claim -- it is reported as such and not subtracted. The fidelity argument does not depend on it.
 *
 * ============== CORRECTION x2 (the first correction was itself wrong; 2026-09-19) ==============
 * This block has been wrong twice, so both earlier claims are kept and struck rather than deleted.
 *
 * (1) The commit that flipped this default claimed the two >1 s frames were "band-build stalls".
 *     *** WRONG *** -- workerMs / feedBuildMs / meshSnapMs show no spike on either frame.
 * (2) The correction that replaced it claimed the cost was "932 invBind CACHE MISSES IN ONE FRAME at
 *     ~1.9 ms each", and that prInvN counts FEEDS. *** ALSO WRONG. *** Two interventions, four bounded
 *     200 s legs each, one binary per A/B (memory/_DC_PALRH_MISS_PRICE_2026-09-19.md,
 *     memory/_DC_FITMESH_TAIL_2026-09-19.md):
 *
 *     - prInvN counts OCCURRENCES whose mesh UUID is absent from the PRE-WALK map -- not misses and not
 *       feeds. The witness instrument showed the big walk is occ=1289 against distinct=177, i.e. ~7
 *       repeats of each UUID (worst walk 48x), because that map is one snapshot taken at the walk's
 *       start and never updated during it.
 *     - Removing every repeat (a walk-local seen-set, OPENGIRL_PALRH_DEDUPE=1) removed 69 % of the
 *       occurrences and moved prInvMs by -0.4 %, palRehomeMs by -0.1 % and totalMs by +0.02 %.
 *       *** THE REPEATS AND THE FEED ARE FREE, and no "ms per feed" was ever real. ***
 *     - Splitting the cold path (OPENGIRL_INVBIND_COLD=1) put 99.3-99.4 % of the ~6 ms "miss" inside
 *       ONE span, the buffer block, which contains `when fitMeshDiagEnabled $ logFitMeshDiag ...`.
 *     - Turning that instrument off (OPENGIRL_FITMESH_DIAG=0) took that span from 6.048/5.870 ms per
 *       build to 0.037/0.036 ms (160x), prInvMs from 13,420 to 697.6 ms pooled, totalMs max from 1353
 *       to 284 ms, and frames > 300 ms from 4 to 0. fitMeshDiagEnabled is now OPT-IN, so the diagnostic
 *       no longer runs on the render thread at all.
 *
 *     So the hitch was never the operator's invBind builds. It was a DEFAULT-ON diagnostic that walks
 *     every joint of a first-seen mesh through FFI and prints ~35 lines per mesh, landing on exactly the
 *     avatar-arrival bursts. A miss now costs 0.072 ms. The uncomfortable table above (operator 6,562 ms
 *     vs weld 410 ms of prInvMs) is that instrument: the operator mints new mesh identities so it fires
 *     once per band, while the weld's bands mostly fail validation and reuse an existing LOD.
 *
 * THE ATTEMPTED FIX, RE-RATED: the miss-budget experiment below reported 0 [INVBIND-BUDGET] lines and
 * was taken to eliminate "the cold build is expensive". That conclusion does not hold either -- a frame
 * with 143 misses at the ~6 ms measured then could not have left a 2 ms budget silent -- and the budget
 * implementation was never committed (`git log -S BUDGET -- src/Viewer/Skinning/PaletteEngine.hs` is
 * empty), so its failure cannot be re-examined. The lane is RE-OPENED as UNVERIFIED, not eliminated --
 * but with the diagnostic off there is almost nothing left to amortise (0.072 ms per miss).
 *
 * STILL TRUE FROM THE OLD BLOCK: the wall-clock-window reasoning -- a wall-clock window cannot bound a
 * single frame, because wall time keeps advancing while the frame is stuck and keeps refilling the
 * window -- is sound as reasoning, and reverting rather than shipping an inert change in the frame path
 * was the right call.
 * ===============================================================================================
 *
 * Fidelity argument for this default, which does not depend on any of the above: the weld measured
 * 107/107 topology failures; the operator measures 0 on 1,648 real avatars with 1,458 chi-bit-exact.
 *
 * Opt-OUT (not opt-in): OPENGIRL_GENLOD_OP=0 restores the weld for A/B. */

/* [DEDUP C2 2026-09-22 (dC)] WHY THE SLOT IS MEASURED RATHER THAN TOLD.
 *
 * C2 removes the band lane's own vertex buffer: a band's indices address mesh.high.vb
 * directly when the producer emits SURVIVOR VERBATIM (mesh_simplify.cpp:912) and can
 * therefore emit SOURCE indices. Whether it did cannot be carried as a promise -- the band
 * arrives through a blob packed on a worker, and through a FILE-BACKED band cache
 * (bandCacheLoad) whose entries may have been written by an earlier build. A flag would
 * have to be plumbed through the blob header AND the cache format, and could still lie.
 *
 * So slot.vertex_buffer is DERIVED FROM THE DATA. In identity space the producer emits the
 * WHOLE source array verbatim, so the band's vertex array is byte-identical to the main
 * slot's. The count test is a necessary condition and the fast path (a compacted band is
 * almost always smaller); the memcmp is the witness. Once per band registration, off the
 * hot path. */
static bool dedupBandOwnsVb(const SkinnedPBRVertex* bandVerts, uint32_t bandVertCount,
                            const SkinnedPBRVertex* mainVerts, uint32_t mainVertCount) {
    bool owns = true;
    if (bandVerts && mainVerts && bandVertCount != 0 && mainVertCount != 0) {
        if (bandVertCount == mainVertCount &&
            std::memcmp(bandVerts, mainVerts,
                        (size_t)bandVertCount * sizeof(SkinnedPBRVertex)) == 0)
            owns = false;               /* identity space: indices address the shared slot */
    }
    /* THE WITNESS. One emitter, at the decision, carrying BOTH numbers that decide it -- so a
     * reader can separate the three causes without a second probe: nv == main > 65535 is the
     * u16 fallback, nv < main is a compacting producer, and nv == main with unequal bytes is
     * the one case that should never happen and is worth seeing. Throttled; the first 8 are
     * the population census and every 256th is the rate. */
    if (owns) {
        static std::atomic<uint64_t> dedupFallbackN{0};
        const uint64_t k = ++dedupFallbackN;
        if (k <= 8 || k % 256 == 0) {
            std::fprintf(stderr, "[DEDUP] fallback nv=%u main=%u nth=%llu\n",
                         (unsigned)bandVertCount, (unsigned)mainVertCount,
                         (unsigned long long)k);
            std::fflush(stderr);
        }
    }
    return owns;
}

/* [DEDUP C2] the (d2) producer: delete-only QEM on the band lanes, emitted in identity index
 * space, so a band is an index list over the main slot's vertex array and owns no VB.
 * Priced in memory/_DC_ITEM1_D2_PRICING_FINAL_2026-09-22.md.
 *
 * [2026-09-22, Opus dedup lane] STILL OPT-IN (explicit "1"), BY COORDINATOR RULING (F12 of
 * memory/_OPUS55_DECIMATOR_REVIEW_DEDUP_2026-09-22.md): the default flips only with the owner's
 * decimator-tier ruling (OFF / LOSSLESS / LOSSY / AGGRESSIVE), because DEDUP bands are lossy QEM
 * cuts and belong to the tiers that draw bands. This is a stated exception to the default-ON rule,
 * not an oversight. THE GATE CONSEQUENCE, measured: the C2 gate legs set no env, so every CAND leg
 * ran the blended producer ([DEDUP] fallback nth>=1024 in
 * C:\LocalDir\dedup_main\_leg_ddCAND1.err.txt) -- a CAND leg must RECORD
 * OPENGIRL_DEDUP_VERBATIM=1 in its env snapshot, and the [DEDUP-BAND-SUM] line stamps verbatimOp=. */
static bool dedupVerbatimEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_DEDUP_VERBATIM");
        return e && e[0] == '1' && e[1] == '\0';   /* opt-IN until the owner's tier ruling (F12) */
    }();
    return on;
}

/* [DEDUP C2 TOKENS, 2026-09-22 (Opus dedup lane)] -- the pre-registered token contract
 * (memory/_DSTAR_DEDUP_GATE_PREP_2026-09-21.md sections 7-12, parser C:\dstar\workspace\
 * dstar_c2_contract.ps1). ONE owner for every counter. Band ATTACH accounting is done at the
 * only band-slot writer (r71_upload_band_slot); RETIRE accounting at the two retire chokepoints
 * in mesh_cache.cpp (release, and the main-slot LOD swap that invalidates an identity band);
 * PRODUCER census on the decode worker in makeBand. All relaxed atomics: the worker and the
 * render thread both write. Nothing here changes behaviour. */
struct DedupCounters {
    /* attach side (render thread) */
    std::atomic<uint64_t> attaches{0}, band1{0}, band2{0};
    std::atomic<uint64_t> vbBytes{0}, ibBytes{0};                 /* bytes CREATED by band attaches */
    std::atomic<uint64_t> b1Vb{0}, b1Ib{0}, b2Vb{0}, b2Ib{0};
    std::atomic<uint64_t> vbAvoided{0};                           /* vertCount*84 NOT uploaded (identity) */
    std::atomic<uint64_t> identity{0}, ownVb{0};
    std::atomic<uint64_t> eqChecked{0}, eqFail{0}, eqMargin{0};
    std::atomic<uint64_t> refusedByBudget{0};
    /* live (attach adds, retire subtracts) */
    std::atomic<uint64_t> live1Vb{0}, live1Ib{0}, live2Vb{0}, live2Ib{0};
    /* retire side */
    std::atomic<uint64_t> retired{0}, retiredSwap{0}, retiredMatchedSk{0}, retiredMatchedNr{0};
    std::atomic<uint64_t> lazyStaleDrop{0};                       /* review F1c: stale lazy band2 never attached */
    /* producer census (decode worker) */
    std::atomic<uint64_t> prodQemIdentity{0}, prodQemCompact{0}, prodGpuWeld{0}, prodCpuWeld{0};
    std::atomic<uint64_t> prodCacheHit{0}, prodRefused{0};
    std::atomic<uint64_t> vCollapses{0}, vKeptU{0}, vKeptV{0}, vRecordMismatch{0};
};
static DedupCounters g_dd;
/* [review F6] SURVIVOR COUNT = distinct(indices). In identity space the band's vertex ARRAY is the
 * whole source array, so its size reads as a 100 % kept fraction; the survivors are the distinct
 * indices. Printed beside the array size on the [GENLOD*] lines (throttled, so the scan is cheap). */
static uint32_t dedupDistinctIdx(const uint16_t* idx, size_t n, size_t nv) {
    if (!idx || n == 0 || nv == 0) return 0;
    std::vector<uint8_t> seen(nv, 0);
    uint32_t d = 0;
    for (size_t k = 0; k < n; ++k) { const uint16_t ix = idx[k]; if (ix < nv && !seen[ix]) { seen[ix] = 1; ++d; } }
    return d;
}
/* [DEDUP C2] draw-time binding witness counters -- see mesh_cache.h. */
std::atomic<uint64_t> g_dedupDrawWitness[5] = {};
std::atomic<uint64_t> g_occlNum[6] = {};   /* [residency review 9.1] -- see mesh_cache.h */
std::atomic<uint64_t> g_ladderCreate[6] = {};   /* [R3] -- see mesh_cache.h */
static std::atomic<uint64_t> g_ladderDormantHits{0};   /* [DORMANT] hits created as HIGH + key at effTier 0 */
std::atomic<uint64_t> g_ladderDraw[4] = {};     /* [R3] -- see mesh_cache.h */
std::atomic<uint64_t> g_ladderHyst[4] = {};     /* [R3] -- see mesh_cache.h */
bool dedup_bands_own_distance_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_BANDS_OWN_DISTANCE");
        if (!e) return true;                           /* DEFAULT ON (owner ruling 2026-09-22 17:13) */
        return !(e[0] == '0' && e[1] == '\0');        /* explicit "0" is the only opt-out */
    }();
    return on;
}

static bool r71_genlod_op_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_OP");
        if (!e) return true;                       /* default ON */
        return !(e[0] == '0' && e[1] == '\0');     /* explicit "0" is the only opt-out */
    }();
    return on;
}

/* R7.5 (2026-09-21): BOUNDARY-EDGE COLLAPSE on the DISTANT band only.
 *
 * WHAT IT BUYS, measured on real avatars through this same operator: kept-fraction 56.1 % -> 21.2 % at
 * target frac 0.08, i.e. ~3x fewer vertices in the band, with the topology checker reporting ZERO
 * violations on 26/26 avatars (chi and the non-manifold count identical to the input, and the boundary
 * shrink predicted exactly one edge per accepted rim collapse).
 *
 * WHAT IT COSTS, stated plainly: boundary loops become COARSER. An eye or mouth opening becomes a
 * coarser polygon. That is a real geometric change and it is why this is applied to band1 -- the
 * DISTANT band, where those pixels cannot be resolved -- and NOT to HIGH (untouched) or band2 (the
 * NEAR, gentler band, which keeps exact rims). Distance-graded, which is the ladder yeuph asked for.
 *
 * DEFAULT ON, because a frame-rate fix that ships disabled fixes nothing. OPENGIRL_GENLOD_RIM=0
 * restores exact rims everywhere for an A/B. Only meaningful when OPENGIRL_GENLOD_OP=1; the R7.1 weld
 * path below does not use the operator at all. */
static bool r71_genlod_rim_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_RIM");
        if (!e) return true;                       /* default ON */
        return !(e[0] == '0' && e[1] == '\0');     /* any explicit non-"0" also leaves it on */
    }();
    return on;
}

/* [LAZYBAND] 2026-09-19 (dC, phase 1 of the lazy band-2 attach). SKIP THE BAND-2 *UPLOAD* ONLY.
 *
 * WHY: round 79b measured band 2 as both the whole decimator win and the whole residency cost -- 1,951
 * resident meshes with it armed vs 4,745 with OPENGIRL_GENLOD_FRAC2=0, against a 4,758 decimator-off
 * reference. The engine's own witness localises the cost: [MESHCREATE] poolHits is 6 per rigged mesh with
 * band 2 armed and 4 with FRAC2=0, i.e. band 2 adds TWO pooled buffer creations on the MESH-CREATE path --
 * and that is the path a mesh must clear before it EXISTS at all (draw_builder.cpp:624 skips any mesh whose
 * tier is not HOT). Band 2 is WELDED in the decode worker, off the render thread (:2093-2094), but it is
 * UPLOADED from the create path via r71_register_generated_band_view. This flag removes only that upload.
 *
 * WHAT IT DELIBERATELY DOES NOT DO: the weld and the band-cache store still run in pack_cpu_mesh_blob, and
 * the band-2 bytes are still packed into the blob. This is the smallest change that tests the create-path
 * hypothesis -- and BECAUSE the weld and cache stay, an A/B against OPENGIRL_GENLOD_FRAC2=0 separates the
 * upload cost from the weld cost, since FRAC2=0 removes both.
 *
 * A mesh with no band-2 lane draws HIGH or band 1 (draw_builder.cpp:14078, :14638-14682), so this costs GPU
 * time and never fidelity: there is no new hole. Default OFF = byte-identical behaviour.
 * A/B: OPENGIRL_LAZYBAND=1. */
static bool r71_genlod_lazyband_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_LAZYBAND");
        return e && e[0] == '1' && e[1] == '\0';   /* explicit "1" only; unset or invalid = OFF */
    }();
    return on;
}

/* [BANDTIME] 2026-09-19 (dC round 58). WHAT A BAND DISK CACHE WOULD ACTUALLY SAVE.
 *
 * The owner's design caches generated bands on disk keyed asset+band+decimator-version, and two things
 * were verified absent: no decimator/band version term exists anywhere, and generated bands are never
 * written to disk. Before building that cache, the thing it would cache has to be priced -- and it is
 * not: none of the 513 perf-CSV columns times the band build (checked: no band/operator timing column),
 * so "band construction is expensive" was never a measurement.
 *
 * One line per band build, DEFAULT OFF (env-off costs one predicate per build and one clock pair).
 * Records: memory/_DC_BANDTIME_2026-09-19.md. */
/* [BANDTIME] the asset identity for the probe above. The engine entry point takes RAW asset bytes and
 * no UUID, so the only identity available here is a hash of those bytes; it is computed on the decode
 * worker immediately before packing and read by the band line on the same thread. Purpose: decide
 * whether the ~196 s of band work per session is DISTINCT assets or the same asset decoded repeatedly,
 * which is the difference between needing a disk cache and needing a memo. */
static thread_local uint64_t t_bandAssetHash = 0;

/* [MESH-DECODE] 2026-09-19. HOW MANY TIMES THE BLOB ENTRY POINT IS ENTERED, independent of any cache.
 *
 * Why this exists: an A/B that reduces decode work has to be separable from a leg that simply saw less
 * content. Two runs of the SAME configuration issued different decode-call counts under the same 200 s
 * cap, and a memo arm once showed 98 band builds against a control's 1,664 -- which turned out to be a
 * coverage difference, not a saving. A call counter makes that distinction measurable instead of
 * argurable. One atomic increment per decode; the line is gated on the BANDTIME probe. */
static std::atomic<uint64_t> g_decodeCalls{0};

static bool bandTimeEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_BANDTIME");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return on;
}

/* [BANDSHARE] 2026-09-19 (round 59). STOP BAND BUILDING FROM STARVING MESH DECODE.
 *
 * Measured: band construction costs 197 s of decode-worker time per 200 s session (mean 124 ms per band,
 * max 1.4 s), and the worker builds HIGH *and* its band. While it is inside makeBand it is not producing
 * meshes, and an undecoded mesh does not exist at all -- which is the owner's "missing 50 % of the avatar
 * meshes" report. It is a LATENCY problem made permanent by his viewer freezing on the last frame of the
 * replay (memory/_DC_MESH_STARVATION_2026-09-19.md).
 *
 * This is a valve, not a quality change: band work may consume at most OPENGIRL_GENLOD_BANDSHARE of
 * session wall time, and when it is over budget the band is simply NOT BUILT THIS TIME. A mesh with no
 * band still draws at HIGH -- verified at draw_builder.cpp:14140, useBand = (me.medium.vb != 0) && ... --
 * so a deferred band costs GPU time, never fidelity, and the same band is built on a later decode. The
 * budget grows with elapsed session time, so bands can never be starved out permanently.
 *
 * 0 / unset = OFF = previous behaviour exactly, so both arms run from ONE binary. */
static double genlodBandShareTarget() {
    static const double v = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_BANDSHARE");
        if (!e || !e[0]) return 0.0;
        const double s = std::atof(e);
        return (s > 0.0 && s < 0.95) ? s : 0.0;
    }();
    return v;
}
static double genlodBandElapsedMs() {
    static const auto t0 = std::chrono::steady_clock::now();
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}
static std::atomic<uint64_t> g_bandWorkUs{ 0 };
static std::atomic<uint64_t> g_bandSkips{ 0 };

/* [BANDBUDGET] 2026-09-19 (round 79, dC). BOUND BAND-LANE VRAM AT MESH-CREATE TIME.
 *
 * THE SEAM (memory/_DC_LAZYBAND_PLAN_2026-09-19.md): band bytes ride inside the mesh blob and the GPU
 * band lane is created UNCONDITIONALLY in the mesh-buffers create path, before anything knows whether the
 * mesh will ever be drawn in a band. Measured cost: 0.824 MB of atlas per resident mesh with the decimator
 * on vs 0.425 MB with it off (R76), and band 2 alone is 27% of the atlas bytes (R75) -- the atlas then
 * saturates (atlasV 93-98%) and the residency pump STOPS. That is the mesh-starvation wall.
 *
 * WHY BOUNDING IT IS SAFE: `useBand = (me.medium.vb != 0) && (gTheta < gThetaStar)`
 * (draw_builder.cpp:14140) already treats "no band buffer" as a legitimate state and draws HIGH, so
 * withholding a band costs GPU time, never fidelity -- the trade already recorded at :159-163 of this file.
 *
 * THIS IS THE CHEAPEST OPTION (A) FROM THE PLAN: a cumulative budget on band-lane bytes created. It is a
 * PROBE, not the final fix -- create time has no camera and no object context, so the proxy is weak, and
 * meshes created after the budget is spent never get a band (fidelity unaffected, GPU time up). Option (C)
 * -- true lazy residency with a host-side side-store and release-on-eviction -- remains the real fix, and
 * this probe is what decides whether it is worth building.
 *
 * 0 / unset = OFF = previous behaviour EXACTLY, so both arms run from ONE binary. */
static uint64_t bandVramBudgetBytes() {
    static const uint64_t v = [] {
        const char* e = og_getenv("OPENGIRL_BAND_VRAM_BUDGET_MB");
        if (!e || !e[0]) return (uint64_t)0;
        const double mb = std::atof(e);
        return (mb > 0.0) ? (uint64_t)(mb * 1048576.0) : (uint64_t)0;
    }();
    return v;
}
static std::atomic<uint64_t> g_bandVramUsedBytes{ 0 };
static std::atomic<uint64_t> g_bandVramSkips{ 0 };
static std::atomic<uint64_t> g_bandVramGrants{ 0 };
static bool bandVramBudgetAllows(uint64_t need) {
    const uint64_t budget = bandVramBudgetBytes();
    if (budget == 0) return true;
    if (need == 0) return true;
    uint64_t cur = g_bandVramUsedBytes.load(std::memory_order_relaxed);
    for (;;) {
        if (cur + need > budget) {
            const uint64_t k = ++g_bandVramSkips;
            if (k <= 8ull || (k % 256ull) == 0ull) {
                std::fprintf(stderr, "[BANDBUDGET] skips=%llu usedMB=%.1f capMB=%.1f needKB=%.0f"
                                     " -> band DEFERRED, mesh draws HIGH\n",
                             (unsigned long long)k, (double)cur / 1048576.0,
                             (double)budget / 1048576.0, (double)need / 1024.0);
                std::fflush(stderr);
            }
            return false;
        }
        if (g_bandVramUsedBytes.compare_exchange_weak(cur, cur + need, std::memory_order_relaxed)) {
            const uint64_t g = ++g_bandVramGrants;
            if (g <= 4ull || (g % 512ull) == 0ull) {
                std::fprintf(stderr, "[BANDBUDGET] grants=%llu usedMB=%.1f capMB=%.1f\n",
                             (unsigned long long)g, (double)(cur + need) / 1048576.0,
                             (double)budget / 1048576.0);
                std::fflush(stderr);
            }
            return true;
        }
    }
}

static bool genlodBandBudgetAllows() {
    const double share = genlodBandShareTarget();
    if (share <= 0.0) return true;
    const double spentMs = (double)g_bandWorkUs.load(std::memory_order_relaxed) / 1000.0;
    if (spentMs > share * genlodBandElapsedMs()) {
        const uint64_t k = ++g_bandSkips;
        if ((k % 256ull) == 0ull) {
            fprintf(stderr, "[BANDSHARE] skips=%llu share=%.3f elapsedMs=%.0f spentMs=%.0f"
                            " -> band DEFERRED, mesh draws HIGH\n",
                    (unsigned long long)k, share, genlodBandElapsedMs(), spentMs);
            fflush(stderr);
        }
        return false;
    }
    return true;
}
static void genlodBandBudgetCharge(double ms) {
    if (genlodBandShareTarget() <= 0.0) return;
    g_bandWorkUs.fetch_add((uint64_t)(ms * 1000.0), std::memory_order_relaxed);
}

/* [GENLOD-ERRMM] 2026-09-19 (round 58, owner redirect). MILLIMETRES of geometric error the band builder
 * may spend. The operator's stop rule was a triangle quota, so it spent fidelity evenly instead of where
 * it shows; this ceiling makes it stop when the next collapse would start to be visible, which is the
 * "smart enough to keep the curves you can see" behaviour the owner asked for. Area-normalised quadric
 * distance, so the number is comparable across meshes. 0 / unset = OFF = the old behaviour exactly, so
 * both arms run from ONE binary. */
/* [GENLOD-ERRPX] 2026-09-19 (round 72, owner redirect). PROJECTED / SCREEN-SPACE error budget.
 *
 * The owner's bar is not a kept-fraction: it is "smart enough that it's maintaining the curves that are
 * seen on screen", with little to no fidelity loss. A fixed millimetre ceiling (GENLOD-ERRMM) is the right
 * IDEA but the wrong unit -- 20 mm is invisible on an avatar filling the screen and enormous on one 30 m
 * away. This bounds the error in PIXELS instead, which is the unit the requirement is actually stated in.
 *
 * DERIVATION (every quantity already in the tree; no new camera plumbing, no render-thread work):
 *   draw_builder.cpp:14128   gTheta = c.wr / c.dist            (angular radius, radians)
 *   mesh_decimate.cpp:247    thetaStar = base * 1080 / H       (resolution-aware)
 *   draw_builder.cpp:14733   hysteresis leaves at theta > 1.25*thetaEnter
 *   vk_engine.cpp:6181       screenRadiusPx = 0.5 * H * theta / tanHalfFov
 * The band is drawn at its LARGEST (worst) when theta sits at the hysteresis limit 1.25*thetaStar, so a
 * world-space error E there subtends
 *   px = E * 1.25*thetaStar / wr * 0.5*H/tanHalfFov
 *      = E * 1.25 * base * 1080 / (wr * 2 * tanHalfFov)        <-- H CANCELS ENTIRELY
 * so the bound is BOTH resolution-independent and camera-independent. That is exactly what lets it be
 * applied in the DECODE WORKER, where no camera and no draw-list entry exist. Solving px = P for E:
 *   E_max = P * wr * 2 * tanHalfFov / (1.25 * base * 1080)
 * Scale check: wr = 0.5 m, P = 1 px, base = 0.0625, fov 60 deg -> E_max = 6.8 mm, the same order as the
 * 20 mm ceiling that was measured to cut worst-case band error 377x. So the constant is calibratable, not
 * arbitrary.
 *
 * tanHalfFov is the engine's VERTICAL fov: Types.hs:495 defaultVfov = 60 * pi / 180, used at
 * Camera.hs:849; ObjectPicking.hs and OpenGirl.hs independently use radians 60.
 *
 * This changes the BUDGET ONLY. Every guard the operator already has -- link condition, non-manifold,
 * flip, area, spike, boundary rule -- is untouched, and a zero budget is still "no ceiling". 0 / unset =
 * OFF = the previous behaviour exactly, so both arms run from ONE binary. */
#include <cmath>   /* std::sqrt for bandInputRadius; harmless if already included via guard */
static double genlodErrPxEnv() {
    static const double v = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_ERRPX");
        if (!e || !e[0]) return 0.0;
        const double px = std::atof(e);
        return (px > 0.0) ? px : 0.0;
    }();
    return v;
}
/* [QEM TIERS 2026-09-22] THE PIXEL CEILING IS NOW ALWAYS ARMED: the current tier's errPx (FAITHFUL by default),
 * unless OPENGIRL_GENLOD_ERRPX overrides it for a bench leg. 0 only with the tier OFF (nothing is built then). */
static double genlodErrBudgetPixels() {
    const double env = genlodErrPxEnv();
    if (env > 0.0) return env;
    const int tier = r71_genlod_tier();
    if (tier == R71_TIER_OFF) return 0.0;
    return (double)r71_genlod_tier_params(tier).errPx;
}

/* Bounding-sphere radius of the band builder's OWN input, about the vertex centroid. One pass over the
 * vertices the operator is about to touch anyway, so it is negligible against a ~157 ms build, and it is
 * self-contained: the decode worker has no camera, but it does have exactly the geometry being simplified.
 * Deliberately computed from the RIG LANE input, which is the lane the ring bands are built from. */
static float bandInputRadius(const SkinnedPBRVertex* v, size_t n) {
    if (v == nullptr || n == 0) return 0.0f;
    double cx = 0.0, cy = 0.0, cz = 0.0;
    for (size_t i = 0; i < n; ++i) { cx += (double)v[i].pos[0]; cy += (double)v[i].pos[1]; cz += (double)v[i].pos[2]; }
    const double inv = 1.0 / (double)n;
    cx *= inv; cy *= inv; cz *= inv;
    double r2 = 0.0;
    for (size_t i = 0; i < n; ++i) {
        const double dx = (double)v[i].pos[0] - cx;
        const double dy = (double)v[i].pos[1] - cy;
        const double dz = (double)v[i].pos[2] - cz;
        const double d2 = dx * dx + dy * dy + dz * dz;
        if (d2 > r2) r2 = d2;
    }
    return (float)std::sqrt(r2);
}

/* [QEM A2/A6 2026-09-22] `wr` is r71_genlod_drawn_radius() (the radius draw selection uses -- NOT the band
 * input's own radius, which made this budget ~41x too tight for worn meshes), and `thetaBase` is the base of the
 * band being built (theta* for band1, theta2 for band2 -- band2 used band1's theta and was 2x over budget). */
static double genlodErrBudgetWorldProjected(float wr, double thetaBase) {
    const double px = genlodErrBudgetPixels();
    if (px <= 0.0 || !(wr > 0.0f)) return 0.0;
    const double base = thetaBase;
    if (!(base > 0.0)) return 0.0;
    const double kTanHalfFov = 0.5773502691896258;   /* vertical fov 60 deg (Types.hs defaultVfov) */
    /* [round 72 FIX] A CEILING OF EXACTLY 0 MEANS "NO CEILING" TO THE OPERATOR, so a budget that
     * legitimately rounds to 0 must NOT be passed through as 0 -- doing so silently UNCAPPED the very
     * meshes the ceiling was tightest on. Measured on the errpx_1p0_2 leg: 320 of 3,169 bands had
     * wr < 1 cm, their derived budget underflowed toward 0, and they ran unconstrained (predicted
     * on-screen error up to 8459 px against a 1 px budget) while the wr >= 1 cm class calibrated
     * correctly at p90 = 0.96 px. Armed therefore always means a POSITIVE ceiling: below the floor we
     * bind hard, which costs GPU time (the band falls back toward HIGH) and never fidelity. */
    const double kMinErrWorld = 1.0e-6;              /* 1 micron */
    if (!(wr > 0.0f)) return kMinErrWorld;           /* degenerate radius: bind, never uncap */
    const double e = px * (double)wr * 2.0 * kTanHalfFov / (1.25 * base * 1080.0);
    return (e > kMinErrWorld) ? e : kMinErrWorld;
}

/* Predicted on-screen error, in PIXELS, of an accepted world-space error at the worst-case band distance.
 * The exact inverse of the derivation above, printed per band so the budget's claim is CHECKABLE rather
 * than asserted: if the operator respected the ceiling, this comes back at or under the budget. */
static double genlodErrToPixels(double errWorld, float wr, double thetaBase) {
    if (!(errWorld > 0.0) || !(wr > 0.0f)) return 0.0;
    const double base = thetaBase;
    if (!(base > 0.0)) return 0.0;
    const double kTanHalfFov = 0.5773502691896258;
    return errWorld * 1.25 * base * 1080.0 / ((double)wr * 2.0 * kTanHalfFov);
}

/* The TIGHTER ceiling wins when both are armed; either alone is used as-is; both zero = no ceiling. */
static double genlodErrBudgetCombine(double a, double b) {
    if (a > 0.0 && b > 0.0) return (a < b) ? a : b;
    return (a > 0.0) ? a : b;
}

static double genlodErrBudgetWorld() {
    static const double v = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_ERRMM");
        if (!e || !e[0]) return 0.0;
        const double mm = std::atof(e);
        return (mm > 0.0) ? mm * 0.001 : 0.0;
    }();
    return v;
}

/* [QEM TIERS 2026-09-22] THE ONE PLACE A BAND'S OPERATOR SETUP IS BUILT -- makeBand and every gate entry point
 * call this, so the gate measures exactly what ships. Band 1 = the distant band (theta* base, rim per tier),
 * band 2 = the near band (theta2 base, rim never). frac = the band's quota fraction on quota tiers, 0 (= collapse
 * until the ceiling) on error-only tiers. The ceiling is the tier's pixel budget (or the ERRPX bench override)
 * projected at r71_genlod_drawn_radius() and this band's theta. Returns false when the tier is OFF. */
struct GenlodBandSetup {
    SimplifyParams sp;
    float  frac = 0.0f;        /* fraction handed to the operator (0 = error-only) */
    double thetaBase = 0.0;
    double errPx = 0.0;
    int    tier = R71_TIER_OFF;
    int    band = 0;
};
static bool dedupVerbatimEnabled();
static bool r71_genlod_rim_enabled();
static bool genlodBandSetup(int band, GenlodBandSetup& S) {
    S = GenlodBandSetup();
    S.band = band;
    S.tier = r71_genlod_tier();
    if (S.tier == R71_TIER_OFF) return false;
    const R71TierParams tp = r71_genlod_tier_params(S.tier);
    S.thetaBase = (band == 1) ? (double)r71_genlod_get_theta_base() : (double)r71_genlod_get_theta2_base();
    const float quotaFrac = (band == 1) ? r71_genlod_band_frac() : r71_genlod_band2_frac();
    S.frac = tp.quota ? quotaFrac : 0.0f;
    S.sp.allowBoundaryEdgeCollapse = (band == 1) && tp.rimBand1 && r71_genlod_rim_enabled();
    S.sp.survivorVerbatim = dedupVerbatimEnabled();   /* DEDUP C2: the (d2) producer, opt-in (DEDUP lane) */
    S.sp.skinL1Max = tp.skinL1Max;
    S.sp.normalCosMin = tp.normalCosMin;
    S.sp.flipCosMin = tp.flipCosMin;
    S.sp.normalTol = tp.normalTol;   /* [QEM ATTR] interpolated-normal tolerance (0 = channel off) */
    S.errPx = genlodErrBudgetPixels();
    const double proj = genlodErrBudgetWorldProjected(r71_genlod_drawn_radius(), S.thetaBase);
    S.sp.maxErrWorld = genlodErrBudgetCombine(genlodErrBudgetWorld(), proj);
    return true;
}
/* [QEM TIERS] a band must remove at least this fraction of the input triangles to be worth a lane: a band that
 * keeps nearly everything costs a second vertex/index copy (VRAM) and a transition for almost no draw saving.
 * Refused as "not-worth-it": the mesh draws HIGH at every distance. */
static const double kGenlodMinBandReduction = 0.2;
/* [QEM A2 follow-up 2026-09-22] OVERSIZE MESHES GET NO BAND. Draw selection bands every rigged mesh at the shared
 * drawn radius (3 m), but a mesh whose own bind-space radius is larger is bigger on screen than that radius says --
 * gate v2 measured 6 such meshes (bind radius 6.5-17.7 m) holding 7 of the 12 LOSSY-failing rows and up to 39 % of
 * a 1080p frame in the image arm. Until selection is per mesh (the certified switch distance -- see the result
 * memo), such a mesh is refused ("oversize"): no lane, HIGH at every distance. Costs GPU time, never fidelity. */
static bool genlodBandOversize(float bindRadius) { return bindRadius > r71_genlod_drawn_radius(); }

#include "mesh_decimate_gpu.h"  // R7.1 GPU grid-weld hand-off (submit/drain)
#include "vendor/stb/stb_image.h"  // stbi_zlib_decode_malloc (declarations; impl in stb_image_impl.cpp)
// Defined in stb_image_impl.cpp: stbi_zlib_decode_malloc that never grows its output past maxOut bytes.
char* stbi_zlib_decode_malloc_capped(const char* buffer, int len, int maxOut, int* outlen);

#include <cstdint>
#include <cstring>
#include <cstdlib>
#include <chrono>      // [BANDTIME] band-build timing probe
#include <cstdio>      // [BANDTIME] fprintf/stdout (explicit rather than transitive)
#include <cmath>
#include <string>
#include <vector>
#include <map>
#include <algorithm>   // std::min (skin_joint_count clamp)
#include <limits>
#include <new>
#include <type_traits>
#include <utility>     // std::swap (winding reversal)
#include <atomic>
#include <mutex>
#include <unordered_set>

// ---- Stage 7 RIGGED: skeleton joint-name -> global-index table ----
// File scope (NOT inside the anonymous namespace) so the externally-linkable
// setter mesh_decode_set_skeleton_impl() can write it. Populated ONCE at startup
// (render thread) with Viewer.Skeleton defaultSkeleton's 159 names in index
// order. Read-only afterwards on the render thread during decode — no locking.
/* [BANDCACHE] 2026-09-19 (round 64). THE OWNER'S BAND DISK CACHE, per
 * memory/_DC_BANDCACHE_PLAN_2026-09-19.md.
 *
 * WHY: band construction costs ~157 ms of decode-worker time per DISTINCT rigged mesh (measured: the
 * one-band leg's 157 ms/mesh equals the two-band leg's 158 ms/mesh, so it is per-MESH work, not
 * per-band-pass work), which is ~197 s per 200 s session and is what starves mesh decode so avatar meshes
 * never arrive. Every alternative was measured and eliminated: throttling costs 42 % of the frame rate,
 * dropping a band gives up the mid tier, the guard precheck is inert, and the remaining cost is inherent to
 * the operator's candidate evaluation. A cache removes that per-session cost on every later run while
 * KEEPING BOTH BANDS and touching no geometry.
 *
 * SAFETY. `OPENGIRL_BANDCACHE_DIR` unset means OFF, so this cannot engage by accident. A hit is validated
 * by magic, format version, the full key, size bounds and a payload hash; any failure is a MISS, never an
 * error, and a torn write can never be read because the file is written to .tmp and renamed. The key
 * includes kBandCacheOperator, which MUST be bumped in the same commit as any change to the operator that
 * can alter its output -- that term is the only thing standing between a rebuild and a stale band, which is
 * exactly the fidelity hazard that matters here. `OPENGIRL_BANDCACHE_VERIFY=1` rebuilds on every hit and
 * compares byte for byte, which is the evidence that a hit is the same computation reused. */
static const uint32_t kBandCacheFormat   = 2;   /* v2: the band's certified errors (BandCertErr) in the header */
static const uint32_t kBandCacheOperator = 7;   /* BUMP on any operator/output change (v2: error budget in the key;
                                                 * v3 [review F11]: the weld's identity-space output (1ab16563) and the
                                                 * delete-only producer's endpoint survivors (8679860f) both changed band
                                                 * output -- every earlier file must MISS, not be re-interpreted)
                                                 * v4: QEM A1/A7 -- accumulated quadrics, max-error order + stop)
                                                 * v5: QEM A2/A6 -- drawn radius + per-band theta budget)
                                                 * v6: QEM A4/A5/A10/A11 guards, tiers, attribute-aware error)
                                                 * v7: PRIMTAN green-up tangent w; every pre-sign file misses and is
                                                 * pruned. The sign itself is NOT carried by this integer: it is its
                                                 * own key field, mesh_decode_tangent_convention()) */
static const uint32_t kBandCacheMagic    = 0x31434442u;   /* 'BDC1' */
/* [R2] the ladder cache keys on the operator's code version too (the ladder's paramsHash covers its parameters,
 * not the code that runs them): one version number for both caches, bumped by the same rule. */
/* [PRIMTAN] green-up tangent handedness (lane-MAT 2026-10-17, DEFAULT ON; OPENGIRL_TANGENT_GREEN_UP=0 = the old
 * sign, the fix oracle's mesh NEG arm). The shader builds B = cross(N, T) * w; pbrFinalizeGeneratedTangent's raw w
 * puts B along +dP/dv of the STORED v (1 - v), which is image-down (world textures upload with row 0 at v = 0), so a
 * normal map's bright green pointed down, inverted against SL's documented "bright green is up" (measured, PT1
 * 144FB62B). -1 puts B along -dP/dv_stored = image-up. Applied at the call site so the extracted helper stays locked
 * to its rows; MeshDecode.hs meshTangentWSign reads the same variable. */
static float meshTangentWSign() {
    static const float s = []() {
        const char* v = og_getenv("OPENGIRL_TANGENT_GREEN_UP");
        return (v && v[0] == '0' && v[1] == '\0') ? 1.0f : -1.0f;
    }();
    return s;
}
uint32_t mesh_decode_operator_version() { return kBandCacheOperator; }
/* [PRIMTAN] the tangent convention as its OWN cache-key field (band key here, ladder keyOf in ladder_pool.cpp), so a
 * later operator-integer bump on another branch can never make one sign's file hit under the other. */
uint32_t mesh_decode_tangent_convention() {
    return meshTangentWSign() < 0.0f ? 0x554E5247u /* "GRNU" green-up */ : 0x444E5247u /* "GRND" old sign */;
}
/* [WORNNRM] worn normals + tangents go through the bind shape as the positions do (see bindShapeDirs). DEFAULT ON;
 * OPENGIRL_WORN_NORMALS=0 = the raw copy (the before arm of a picture pair, the test's NEG arm). MeshDecode.hs
 * wornNormalsBound reads the same variable. */
static bool wornNormalsBound() {
    static const bool on = []() {
        const char* v = og_getenv("OPENGIRL_WORN_NORMALS");
        return !(v && v[0] == '0' && v[1] == '\0');
    }();
    return on;
}
/* a field of the ladder key for the day worn meshes join that cache (ladder_pool.cpp keyOf, kRiggedClass). The band key hashes
 * its input vertices, normals and tangents among them: it needs no field and no new operator number. */
uint32_t mesh_decode_worn_normal_convention() {
    return wornNormalsBound() ? 0x31424E57u /* "WNB1" bound */ : 0x30424E57u /* "WNB0" raw copy */;
}
static std::atomic<uint64_t> g_bandCacheBytes{ 0 };
static std::atomic<uint64_t> g_bandCacheHits{ 0 };
static std::atomic<uint64_t> g_bandCacheMiss{ 0 };
static std::atomic<uint64_t> g_bandCacheWritten{ 0 };
static std::atomic<uint64_t> g_bandCacheVerified{ 0 };
static std::atomic<uint64_t> g_bandCacheMismatch{ 0 };

/* [QEM LEVEL RECORD 2026-09-22] a band's CERTIFIED errors, stored with the band (coordinator: every consumer --
 * colour at a screen-pixel budget, shadow at a texel budget, later ray tracing -- picks its own level from the
 * level's certified WORLD-UNIT error, rest AND posed). From the operator's running maxima:
 *   geoM   max distance from a survivor to its cluster's original planes (m)
 *   slideM max texture slide (m)
 *   restM  max(geoM, slideM)  -- the rest-pose bound the pixel ceiling was enforced on
 *   posedM restM + skinL1 * bindRadius  (the skin L1/2 * span bound, span <= 2 bind radii; conservative)
 *   normalChord, skinL1  the attribute maxima.
 * The prefix LADDER's per-level record carries the same fields plus the EXECUTED rest deviation (SimplifyStep). */
struct BandCertErr {
    float geoM = 0.0f, slideM = 0.0f, restM = 0.0f, posedM = 0.0f, normalChord = 0.0f, skinL1 = 0.0f;
};
struct BandCacheHeader {
    uint32_t magic;
    uint32_t format;
    uint64_t key;
    uint32_t nVerts;
    uint32_t nIdx;
    uint32_t nStarts;
    uint32_t payloadBytes;
    uint64_t payloadHash;
    BandCertErr cert;          /* [QEM LEVEL RECORD] format 2 */
};

static bool bandCacheVerifyOn() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_BANDCACHE_VERIFY");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return on;
}
static uint64_t bandCacheCapBytes() {
    static const uint64_t cap = [] {
        const char* e = og_getenv("OPENGIRL_BANDCACHE_MB");
        if (!e || !e[0]) return (uint64_t)256 * 1024ull * 1024ull;
        const double v = std::atof(e);
        return (uint64_t)((v > 0.0 ? v : 256.0) * 1024.0 * 1024.0);
    }();
    return cap;
}
static const std::string& bandCacheDir() {
    static const std::string d = [] {
        const char* e = og_getenv("OPENGIRL_BANDCACHE_DIR");
        return e ? std::string(e) : std::string();
    }();
    return d;
}
static void bandCacheLog() {
    const uint64_t n = g_bandCacheHits.load() + g_bandCacheMiss.load();
    if (n == 0 || (n % 256ull) != 0ull) return;
    fprintf(stderr, "[BANDCACHE] hit=%llu miss=%llu written=%llu verified=%llu mismatch=%llu heldMB=%.1f\n",
            (unsigned long long)g_bandCacheHits.load(), (unsigned long long)g_bandCacheMiss.load(),
            (unsigned long long)g_bandCacheWritten.load(), (unsigned long long)g_bandCacheVerified.load(),
            (unsigned long long)g_bandCacheMismatch.load(), (double)g_bandCacheBytes.load() / (1024.0 * 1024.0));
    fflush(stderr);
}
static uint64_t bandCacheKey(float frac, bool allowRim, float thetaBase, const GenlodBandSetup* S,
                             const SkinnedPBRVertex* inV, uint32_t inVCount,
                             const uint16_t* inI, uint32_t inICount) {
    if (bandCacheDir().empty() || inV == nullptr || inVCount == 0 || inI == nullptr || inICount == 0) return 0;
    uint64_t h = 1469598103934665603ull;
    auto mix = [&](uint64_t x) { h ^= x; h *= 1099511628211ull; };
    /* RE-KEYED 2026-09-19 (round 67). The key was the thread-local asset hash, which is only set on the
     * reason-0 decode path -- so in a measured warm leg the cache was consulted for just 768 of 2,227 band
     * requests and the other ~1,460 returned key 0 (memory/_DC_BANDCACHE_GAP_2026-09-19.md). Keying on the
     * band builder's OWN INPUT removes that coupling entirely: this is exactly what the operator consumes,
     * so "same key implies same band" holds regardless of which thread or entry point got here, and a
     * second call site is covered for free. Cost is ~0.2 ms of hashing against a ~157 ms band build. */
    {
        const uint8_t* vb = reinterpret_cast<const uint8_t*>(inV);
        const size_t   vn = (size_t)inVCount * sizeof(SkinnedPBRVertex);
        for (size_t i = 0; i < vn; ++i) { h ^= (uint64_t)vb[i]; h *= 1099511628211ull; }
        const uint8_t* ib = reinterpret_cast<const uint8_t*>(inI);
        const size_t   inn = (size_t)inICount * sizeof(uint16_t);
        for (size_t i = 0; i < inn; ++i) { h ^= (uint64_t)ib[i]; h *= 1099511628211ull; }
    }
    uint32_t fb = 0;  std::memcpy(&fb, &frac, 4);
    float f2 = r71_genlod_band2_frac(); uint32_t f2b = 0; std::memcpy(&f2b, &f2, 4);
    mix(fb);
    mix(allowRim ? 1ull : 0ull);
    mix(f2b);
    mix(r71_genlod_enabled() ? 1ull : 0ull);
    mix(r71_genlod_op_enabled() ? 1ull : 0ull);
    mix(kBandCacheFormat);
    mix(kBandCacheOperator);
    mix(mesh_decode_tangent_convention());
    /* [GENLOD-ERRPX] 2026-09-19 (round 72). THE ERROR BUDGET IS A BAND-BUILD INPUT AND WAS MISSING
     * FROM THIS KEY. The operator is a function of its input geometry AND of the error ceiling it stops
     * at, so two different ceilings must not share a cache entry. Without this line a cache populated
     * under ERRMM=20 -- or under no ceiling at all -- is served VERBATIM to a later leg asking for
     * ERRMM=5: a byte-valid hit carrying the WRONG fidelity, which is the one failure mode a band cache
     * must not have. The mm and px ceilings are the INPUTS; the per-mesh world budget is derived from
     * them plus that mesh's radius, so the inputs are what get mixed here, not the derived value.
     * kBandCacheOperator was bumped to 2 alongside this so every pre-existing file MISSES rather than
     * being silently re-interpreted under the new derivation. */
    { double mm = genlodErrBudgetWorld();  uint64_t bm = 0; std::memcpy(&bm, &mm, sizeof(double)); mix(bm); }
    { double px = genlodErrBudgetPixels(); uint64_t bp = 0; std::memcpy(&bp, &px, sizeof(double)); mix(bp); }
    /* [DEDUP C2, 2026-09-22] THE PRODUCER IS A BAND-BUILD INPUT TOO. The delete-only producer
     * emits different geometry (endpoint survivors) in a different index space (identity) than
     * the blended one, so the two must never share an entry: without this, a cache written by a
     * pre-DEDUP build is served to a DEDUP build (bands measured as owning a VB -> the prize is
     * silently lost) and a DEDUP entry would be served to the opt-out arm [review F11]. Mixed only
     * when the producer is on; kBandCacheOperator 3 makes every pre-fix file miss in both arms. */
    if (dedupVerbatimEnabled()) mix(0xDED0C2D2ull);
    /* [QEM A6] the band's theta BASE is a budget input too (the world ceiling is derived from it), and the
     * drawn radius the budget is projected at. Without these a theta preset change served a band built for
     * another distance. */
    { uint32_t tb = 0; std::memcpy(&tb, &thetaBase, 4); mix(tb); }
    { const float dr = r71_genlod_drawn_radius(); uint32_t db = 0; std::memcpy(&db, &dr, 4); mix(db); }
    /* [QEM TIERS] EVERY resolved operator input of the band: the tier, the fraction actually handed to the
     * operator (0 on error-only tiers), the world ceiling, and every guard parameter -- including
     * survivorVerbatim / halfEdgeOnly, which the key used to omit (DEDUP review F11). */
    if (S) {
        auto mixd = [&](double d) { uint64_t b = 0; std::memcpy(&b, &d, sizeof(double)); mix(b); };
        mix((uint64_t)(int64_t)S->tier);
        mixd((double)S->frac);
        mixd(S->errPx);
        mixd(S->sp.maxErrWorld);
        mixd(S->sp.skinL1Max);
        mixd(S->sp.normalCosMin);
        mixd(S->sp.flipCosMin);
        mixd(S->sp.normalTol);
        mix(S->sp.uvSlide ? 1ull : 0ull);
        mix((S->sp.allowBoundaryEdgeCollapse ? 1ull : 0ull) | (S->sp.boundaryPlanes ? 2ull : 0ull) |
            (S->sp.lockSeams ? 4ull : 0ull) | (S->sp.survivorVerbatim ? 8ull : 0ull) |
            (S->sp.halfEdgeOnly ? 16ull : 0ull));
    }
    return h ? h : 1ull;
}
static bool bandCacheLoad(uint64_t key, std::vector<SkinnedPBRVertex>& v, std::vector<uint16_t>& idx,
                          std::vector<int32_t>& st, std::vector<int32_t>& ct, BandCertErr* certOut = nullptr) {
    const std::string& d = bandCacheDir();
    if (d.empty() || key == 0) return false;
    char path[1100];
    std::snprintf(path, sizeof(path), "%s\\%016llx.bn", d.c_str(), (unsigned long long)key);
    FILE* f = std::fopen(path, "rb");
    if (!f) { ++g_bandCacheMiss; bandCacheLog(); return false; }
    BandCacheHeader h{};
    bool ok = std::fread(&h, sizeof(h), 1, f) == 1;
    ok = ok && h.magic == kBandCacheMagic && h.format == kBandCacheFormat && h.key == key;
    ok = ok && h.nVerts <= 200000u && h.nIdx <= 4000000u && h.nStarts <= 8192u;
    const size_t expect = (size_t)h.nVerts * sizeof(SkinnedPBRVertex) + (size_t)h.nIdx * sizeof(uint16_t)
                        + (size_t)h.nStarts * 2u * sizeof(int32_t);
    ok = ok && (size_t)h.payloadBytes == expect && expect > 0;
    std::vector<uint8_t> buf;
    if (ok) { buf.resize(expect); ok = std::fread(buf.data(), 1, expect, f) == expect; }
    std::fclose(f);
    if (!ok) { ++g_bandCacheMiss; bandCacheLog(); return false; }
    uint64_t hh = 1469598103934665603ull;
    for (size_t i = 0; i < buf.size(); ++i) { hh ^= (uint64_t)buf[i]; hh *= 1099511628211ull; }
    if (hh != h.payloadHash) { ++g_bandCacheMismatch; bandCacheLog(); return false; }
    size_t off = 0;
    v.resize(h.nVerts); idx.resize(h.nIdx); st.resize(h.nStarts); ct.resize(h.nStarts);
    if (h.nVerts)  { std::memcpy(v.data(),   buf.data() + off, (size_t)h.nVerts * sizeof(SkinnedPBRVertex)); off += (size_t)h.nVerts * sizeof(SkinnedPBRVertex); }
    if (h.nIdx)    { std::memcpy(idx.data(), buf.data() + off, (size_t)h.nIdx * sizeof(uint16_t));          off += (size_t)h.nIdx * sizeof(uint16_t); }
    if (h.nStarts) { std::memcpy(st.data(),  buf.data() + off, (size_t)h.nStarts * sizeof(int32_t));        off += (size_t)h.nStarts * sizeof(int32_t);
                     std::memcpy(ct.data(),  buf.data() + off, (size_t)h.nStarts * sizeof(int32_t)); }
    if (certOut) *certOut = h.cert;   /* [QEM LEVEL RECORD] */
    ++g_bandCacheHits;
    bandCacheLog();
    return true;
}
static void bandCacheStore(uint64_t key, const std::vector<SkinnedPBRVertex>& v, const std::vector<uint16_t>& idx,
                           const std::vector<int32_t>& st, const std::vector<int32_t>& ct,
                           const BandCertErr& cert = BandCertErr()) {
    const std::string& d = bandCacheDir();
    if (d.empty() || key == 0 || v.empty() || st.size() != ct.size()) return;
    const size_t payload = v.size() * sizeof(SkinnedPBRVertex) + idx.size() * sizeof(uint16_t)
                         + st.size() * sizeof(int32_t) * 2u;
    if (g_bandCacheBytes.load() + payload > bandCacheCapBytes()) return;
    std::vector<uint8_t> buf(payload);
    size_t off = 0;
    std::memcpy(buf.data() + off, v.data(), v.size() * sizeof(SkinnedPBRVertex)); off += v.size() * sizeof(SkinnedPBRVertex);
    if (!idx.empty()) { std::memcpy(buf.data() + off, idx.data(), idx.size() * sizeof(uint16_t)); off += idx.size() * sizeof(uint16_t); }
    if (!st.empty())  { std::memcpy(buf.data() + off, st.data(), st.size() * sizeof(int32_t));    off += st.size() * sizeof(int32_t);
                        std::memcpy(buf.data() + off, ct.data(), ct.size() * sizeof(int32_t)); }
    uint64_t hh = 1469598103934665603ull;
    for (size_t i = 0; i < buf.size(); ++i) { hh ^= (uint64_t)buf[i]; hh *= 1099511628211ull; }
    BandCacheHeader h{};
    h.magic = kBandCacheMagic; h.format = kBandCacheFormat; h.key = key;
    h.nVerts = (uint32_t)v.size(); h.nIdx = (uint32_t)idx.size(); h.nStarts = (uint32_t)st.size();
    h.payloadBytes = (uint32_t)payload; h.payloadHash = hh;
    h.cert = cert;                    /* [QEM LEVEL RECORD] */
    char tmp[1100], fin[1100];
    std::snprintf(tmp, sizeof(tmp), "%s\\%016llx.tmp", d.c_str(), (unsigned long long)key);
    std::snprintf(fin, sizeof(fin), "%s\\%016llx.bn",  d.c_str(), (unsigned long long)key);
    FILE* f = std::fopen(tmp, "wb");
    if (!f) return;
    bool ok = std::fwrite(&h, sizeof(h), 1, f) == 1 && std::fwrite(buf.data(), 1, payload, f) == payload;
    std::fclose(f);
    if (!ok) { std::remove(tmp); return; }
    std::remove(fin);
    if (std::rename(tmp, fin) != 0) { std::remove(tmp); return; }
    g_bandCacheBytes.fetch_add(payload);
    ++g_bandCacheWritten;
}
static std::map<std::string, int> gSkelMap;
static uint32_t                   gSkelCount = 0;

namespace {

// ---- limits (mirror LLSDSerialize.hs / MeshDecode.hs) ----
constexpr uint32_t MAX_FIELD_BYTES   = 16u * 1024u * 1024u;  // string/binary/key len cap
constexpr uint32_t MAX_COLL_ENTRIES  = 1u * 1024u * 1024u;   // map/array count cap
constexpr int      MAX_DECOMP_BYTES  = 64 * 1024 * 1024;     // zlib bomb cap (enforced during inflate + post-check)
constexpr uint32_t MAX_MERGED_VERTS  = 65536u;               // Word16 index ceiling
// Total LLSD values one parse may build. Each value costs ~150 B of heap but can cost 1 B of input, so
// without a total a 64 MiB block of nested arrays builds ~10 GB of nodes. A real header / LOD / skin
// block holds a few thousand values (a skin with 256 joints is ~9,000), so 262,144 never binds on one.
constexpr size_t   MAX_LLSD_NODES    = 262144u;

// ============================================================================
// Minimal binary-LLSD DOM (BIG-ENDIAN scalars). Ports LLSDSerialize.hs:426-484.
// ============================================================================
struct LLSD {
    enum Type { Undef, Bool, Int, Real, Str, Uuid, Bin, Map, Arr } t = Undef;
    bool        b = false;
    int32_t     i = 0;
    double      r = 0.0;
    std::string s;                       // string payload
    std::vector<uint8_t> bin;            // binary payload
    std::map<std::string, LLSD> m;       // map
    std::vector<LLSD> a;                 // array
};

struct Reader {
    const uint8_t* p;
    size_t n;
    size_t pos = 0;
    size_t nodes = 0;        // LLSD values built so far (MAX_LLSD_NODES)
    bool ok = true;

    explicit Reader(const uint8_t* buf, size_t len) : p(buf), n(len) {}

    bool need(size_t k) {
        if (!ok || pos + k > n) { ok = false; return false; }
        return true;
    }
    uint8_t u8() { if (!need(1)) return 0; return p[pos++]; }
    uint32_t u32be() {
        if (!need(4)) return 0;
        uint32_t v = (uint32_t(p[pos]) << 24) | (uint32_t(p[pos+1]) << 16)
                   | (uint32_t(p[pos+2]) << 8) | uint32_t(p[pos+3]);
        pos += 4; return v;
    }
    int32_t i32be() { return (int32_t)u32be(); }
    double r64be() {
        if (!need(8)) return 0.0;
        uint64_t v = 0;
        for (int k = 0; k < 8; ++k) v = (v << 8) | uint64_t(p[pos + k]);
        pos += 8;
        double d; std::memcpy(&d, &v, 8); return d;
    }
};

// Parse one binary-LLSD value. On any malformation sets r.ok=false.
LLSD parseLLSD(Reader& r, int depth = 0) {
    LLSD out;
    if (!r.ok || depth > 64 || ++r.nodes > MAX_LLSD_NODES) { r.ok = false; return out; }
    uint8_t tag = r.u8();
    if (!r.ok) return out;
    switch (tag) {
        case '!': out.t = LLSD::Undef; break;
        case '1': out.t = LLSD::Bool; out.b = true; break;
        case '0': out.t = LLSD::Bool; out.b = false; break;
        case 'i': out.t = LLSD::Int;  out.i = r.i32be(); break;
        case 'r': out.t = LLSD::Real; out.r = r.r64be(); break;
        case 'd': { // Date: 8 LE bytes -> reverse to BE double (not used by mesh, but consume)
            out.t = LLSD::Real;
            if (r.need(8)) { uint64_t v = 0; for (int k = 7; k >= 0; --k) v = (v << 8) | uint64_t(r.p[r.pos + k]); r.pos += 8; std::memcpy(&out.r, &v, 8); }
            break;
        }
        case 'u': { // UUID: 16 raw bytes
            out.t = LLSD::Uuid;
            if (r.need(16)) { out.s.assign((const char*)(r.p + r.pos), 16); r.pos += 16; }
            break;
        }
        case 's': case 'l': { // String / URI: 4B BE len + bytes
            uint32_t ln = r.u32be();
            if (!r.ok || ln > MAX_FIELD_BYTES || !r.need(ln)) { r.ok = false; break; }
            out.t = LLSD::Str; out.s.assign((const char*)(r.p + r.pos), ln); r.pos += ln;
            break;
        }
        case 'b': { // Binary: 4B BE len + raw bytes
            uint32_t ln = r.u32be();
            if (!r.ok || ln > MAX_FIELD_BYTES || !r.need(ln)) { r.ok = false; break; }
            out.t = LLSD::Bin; out.bin.assign(r.p + r.pos, r.p + r.pos + ln); r.pos += ln;
            break;
        }
        case '{': { // Map: 4B BE count, {keytag, 4B keylen, key, value}*, '}'
            uint32_t c = r.u32be();
            if (!r.ok || c > MAX_COLL_ENTRIES) { r.ok = false; break; }
            out.t = LLSD::Map;
            for (uint32_t e = 0; e < c && r.ok; ++e) {
                r.u8(); // key tag byte (expected 'k'; not validated, matches Haskell)
                uint32_t kn = r.u32be();
                if (!r.ok || kn > MAX_FIELD_BYTES || !r.need(kn)) { r.ok = false; break; }
                std::string key((const char*)(r.p + r.pos), kn); r.pos += kn;
                LLSD val = parseLLSD(r, depth + 1);
                if (!r.ok) break;
                out.m[key] = std::move(val);
            }
            if (r.ok) { uint8_t close = r.u8(); if (close != '}') r.ok = false; }
            break;
        }
        case '[': { // Array: 4B BE count, values*, ']'
            uint32_t c = r.u32be();
            if (!r.ok || c > MAX_COLL_ENTRIES) { r.ok = false; break; }
            out.t = LLSD::Arr; out.a.reserve(c < 4096 ? c : 4096);
            for (uint32_t e = 0; e < c && r.ok; ++e) {
                LLSD val = parseLLSD(r, depth + 1);
                if (!r.ok) break;
                out.a.push_back(std::move(val));
            }
            if (r.ok) { uint8_t close = r.u8(); if (close != ']') r.ok = false; }
            break;
        }
        default: r.ok = false; break;
    }
    return out;
}

// ---- LLSD accessors (mirror MeshDecode.hs getSubMap/getInt/getBinary + LLSD.hs asReal) ----
const LLSD* mapGet(const LLSD& v, const char* key) {
    if (v.t != LLSD::Map) return nullptr;
    auto it = v.m.find(key);
    return it == v.m.end() ? nullptr : &it->second;
}
const LLSD* getSubMap(const LLSD& v, const char* key) {
    const LLSD* c = mapGet(v, key);
    return (c && c->t == LLSD::Map) ? c : nullptr;
}
bool getInt(const LLSD& v, const char* key, int32_t& out) {  // strict: LLSDInteger only
    const LLSD* c = mapGet(v, key);
    if (!c || c->t != LLSD::Int) return false;
    out = c->i; return true;
}
const std::vector<uint8_t>* getBinary(const LLSD& v, const char* key) {
    const LLSD* c = mapGet(v, key);
    return (c && c->t == LLSD::Bin) ? &c->bin : nullptr;
}
double asReal(const LLSD& v) {
    switch (v.t) {
        case LLSD::Real: return v.r;
        case LLSD::Int:  return (double)v.i;
        case LLSD::Bool: return v.b ? 1.0 : 0.0;
        default: return 0.0;
    }
}

// ---- geometry helpers ----
struct V3 { float x, y, z; };
struct V2 { float u, v; };

inline uint16_t u16le(const uint8_t* b, size_t off) {
    return (uint16_t)(b[off] | (uint16_t(b[off + 1]) << 8));
}

// getVec3 (MeshDecode.hs:805-822): Array[x,y,z] OR Map{x|0,y|1,z|2}, else default.
V3 getVec3(const LLSD* node, V3 def) {
    if (!node) return def;
    if (node->t == LLSD::Arr && node->a.size() >= 3)
        return V3{ (float)asReal(node->a[0]), (float)asReal(node->a[1]), (float)asReal(node->a[2]) };
    if (node->t == LLSD::Map) {
        auto axis = [&](const char* a, const char* b, float d) -> float {
            const LLSD* x = mapGet(*node, a); if (!x) x = mapGet(*node, b);
            return x ? (float)asReal(*x) : d;
        };
        return V3{ axis("x", "0", def.x), axis("y", "1", def.y), axis("z", "2", def.z) };
    }
    return def;
}
// getVec2 (MeshDecode.hs:786-793): Array[u,v] ONLY (no map form), else default.
V2 getVec2(const LLSD* node, V2 def) {
    if (node && node->t == LLSD::Arr && node->a.size() >= 2)
        return V2{ (float)asReal(node->a[0]), (float)asReal(node->a[1]) };
    return def;
}

// ---- Stage 7 RIGGED helpers ----

// remapTable builder: one entry per skin-block joint name. Mirrors
// MeshCache.hs buildJointRemap (:2681-2687): lookupJointIndex(name) if found AND
// idx < gSkelCount, else 0 (pelvis fallback). gSkelMap is last-wins on duplicate
// keys to match Data.Map.fromList (Skeleton.hs jointNameIndex) — inert today
// (the 159 defaultSkeleton names are unique) but kept exact.
inline uint8_t buildJointRemap(const std::string& name) {
    auto it = gSkelMap.find(name);
    if (it == gSkelMap.end()) return 0;
    int idx = it->second;
    if (idx < 0 || (uint32_t)idx >= gSkelCount) return 0;
    return (uint8_t)idx;
}

// One decoded per-vertex bone weight: 4 mesh-global joint indices (into the skin
// block's joint_names) + 4 weights. Mirrors MeshDecode.hs BoneWeight (:95-97).
struct BoneWeight {
    uint8_t j[4];
    float   w[4];
};
// MeshDecode.hs defaultBoneWeight (:101-102): idx (0,0,0,0), w (1,0,0,0).
inline BoneWeight defaultBoneWeight() {
    BoneWeight bw;
    bw.j[0] = 0; bw.j[1] = 0; bw.j[2] = 0; bw.j[3] = 0;
    bw.w[0] = 1.0f; bw.w[1] = 0.0f; bw.w[2] = 0.0f; bw.w[3] = 0.0f;
    return bw;
}

// Decode the per-submesh "Weights" binary blob into nv BoneWeights. Wire format
// (LITTLE-ENDIAN U16 weight): per vertex, up to 4 influences, each = {U8 joint
// (0xFF = terminator), U16-LE weight}. Ports MeshDecode.hs decodeWeightsBlob
// (:124-173) + the verified weight-finalize order EXACTLY:
//   - 0 influences  -> {idx(0,0,0,0), w(1,0,0,0)}
//   - else: clamp each REAL weight to [0.001,0.999] -> sum -> normalize by /sum
//           -> pad weights to 4 with literal 0.0 -> pad joints to 4 with literal 0
// Reading-loop stop conditions, in order: count>=4 (no terminator consumed),
// off>=blen, 0xFF terminator (consumes +1), off+2>=blen (no consumption).
std::vector<BoneWeight> decodeWeightsBlob(const std::vector<uint8_t>& blob, size_t nv) {
    std::vector<BoneWeight> out;
    if (nv == 0) return out;
    out.reserve(nv);
    const size_t blen = blob.size();
    size_t off = 0;
    for (size_t vtx = 0; vtx < nv; ++vtx) {
        uint8_t js[4];
        float   ws[4];
        int     count = 0;
        while (count < 4) {
            if (off >= blen) break;                       // ran out of data
            uint8_t joint = blob[off];
            if (joint == 0xFF) { off += 1; break; }       // terminator: consume, stop
            if (off + 2 >= blen) break;                   // not enough bytes for weight; no consume
            uint16_t w16 = u16le(blob.data(), off + 1);   // LITTLE-ENDIAN
            js[count] = joint;
            ws[count] = (float)w16 / 65535.0f;
            off += 3;
            count += 1;
        }
        BoneWeight bw;
        if (count == 0) {
            bw = defaultBoneWeight();
        } else {
            // (1) clamp each REAL weight to [0.001,0.999]
            float clamped[4];
            float sum = 0.0f;
            for (int k = 0; k < count; ++k) {
                float c = ws[k];
                if (c < 0.001f) c = 0.001f;
                if (c > 0.999f) c = 0.999f;
                clamped[k] = c;
                sum += c;
            }
            // (2)(3) normalize by /sum (sum>0 always here since each >=0.001),
            // (4) pad weights to 4 with literal 0.0
            for (int k = 0; k < 4; ++k) {
                if (k < count) bw.w[k] = (sum > 0.0f) ? (clamped[k] / sum) : clamped[k];
                else           bw.w[k] = 0.0f;
            }
            // (5) pad joints to 4 with literal 0
            for (int k = 0; k < 4; ++k)
                bw.j[k] = (k < count) ? js[k] : 0;
        }
        out.push_back(bw);
    }
    return out;
}

// One decoded submesh: merged-ready local verts + local indices, plus (rigged
// only) per-vertex bone weights aligned 1:1 with verts.
struct Submesh {
    std::vector<PBRVertex>  verts;
    std::vector<uint16_t>   idx;        // local, 0-based into verts
    std::vector<BoneWeight> weights;    // empty unless hasWeights
    bool                    hasWeights = false;
};

// Decode one submesh map -> Submesh, or false (= None: NoGeometry / missing required /
// empty). Ports MeshDecode.hs decodeSubmesh (:426-508) + computeTangents (:515-590),
// non-rigged subset (no Weights/skin).
// vertBudget: vertices this submesh may still add to its LOD. A submesh that would decode with more
// returns false BEFORE allocating and sets *overBudget (decodeLOD then refuses the LOD, which the merge
// guard would refuse anyway).
bool decodeSubmesh(const LLSD& sm, Submesh& out, bool wantWeights, size_t vertBudget, bool* overBudget) {
    if (sm.t != LLSD::Map) return false;
    // NoGeometry == true -> None
    const LLSD* ng = mapGet(sm, "NoGeometry");
    if (ng && ng->t == LLSD::Bool && ng->b) return false;

    const std::vector<uint8_t>* posB = getBinary(sm, "Position");
    const std::vector<uint8_t>* triB = getBinary(sm, "TriangleList");
    if (!posB || !triB) return false;

    const size_t numVerts = posB->size() / 6;             // U16x3
    if (numVerts == 0) return false;
    if (numVerts > vertBudget && (triB->size() / 2) / 3 > 0) {   // would decode: refuse before the allocations
        if (overBudget) *overBudget = true;
        return false;
    }

    // domains
    const V3 pMinDef{ -0.5f, -0.5f, -0.5f }, pMaxDef{ 0.5f, 0.5f, 0.5f };
    V3 pMin = pMinDef, pMax = pMaxDef;
    if (const LLSD* pd = getSubMap(sm, "PositionDomain")) {
        pMin = getVec3(mapGet(*pd, "Min"), pMinDef);
        pMax = getVec3(mapGet(*pd, "Max"), pMaxDef);
    }
    const V2 tMinDef{ 0.0f, 0.0f }, tMaxDef{ 1.0f, 1.0f };
    V2 tMin = tMinDef, tMax = tMaxDef;
    if (const LLSD* td = getSubMap(sm, "TexCoord0Domain")) {
        tMin = getVec2(mapGet(*td, "Min"), tMinDef);
        tMax = getVec2(mapGet(*td, "Max"), tMaxDef);
    }

    const std::vector<uint8_t>* nrmB = getBinary(sm, "Normal");
    const bool haveNrm = nrmB && nrmB->size() >= numVerts * 6;
    const std::vector<uint8_t>* tcB = getBinary(sm, "TexCoord0");
    const bool haveTc = tcB && tcB->size() >= numVerts * 4;

    out.verts.resize(numVerts);
    std::vector<V3> nrm(numVerts);   // dequantized normals (for tangent pass)
    std::vector<V2> tc(numVerts);

    const float INV = 1.0f / 65535.0f;
    for (size_t v = 0; v < numVerts; ++v) {
        // Position
        const float rx = (float)u16le(posB->data(), v * 6 + 0);
        const float ry = (float)u16le(posB->data(), v * 6 + 2);
        const float rz = (float)u16le(posB->data(), v * 6 + 4);
        PBRVertex& pv = out.verts[v];
        pv.pos[0] = pMin.x + rx * INV * (pMax.x - pMin.x);
        pv.pos[1] = pMin.y + ry * INV * (pMax.y - pMin.y);
        pv.pos[2] = pMin.z + rz * INV * (pMax.z - pMin.z);
        // Normal
        V3 nv{ 0.0f, 1.0f, 0.0f };
        if (haveNrm) {
            float nx = (float)u16le(nrmB->data(), v * 6 + 0) * INV * 2.0f - 1.0f;
            float ny = (float)u16le(nrmB->data(), v * 6 + 2) * INV * 2.0f - 1.0f;
            float nz = (float)u16le(nrmB->data(), v * 6 + 4) * INV * 2.0f - 1.0f;
            float ln = std::sqrt(nx * nx + ny * ny + nz * nz);
            if (ln > 1e-10f) nv = V3{ nx / ln, ny / ln, nz / ln };
        }
        nrm[v] = nv;
        pv.normal[0] = nv.x; pv.normal[1] = nv.y; pv.normal[2] = nv.z;
        // TexCoord (V-flip)
        V2 tv{ 0.0f, 0.0f };
        if (haveTc) {
            float u = tMin.u + (float)u16le(tcB->data(), v * 4 + 0) * INV * (tMax.u - tMin.u);
            float w = tMin.v + (float)u16le(tcB->data(), v * 4 + 2) * INV * (tMax.v - tMin.v);
            tv = V2{ u, 1.0f - w };
        }
        tc[v] = tv;
        pv.texCoord[0] = tv.u; pv.texCoord[1] = tv.v;
        // tangent filled below
        pv.tangent[0] = 1.0f; pv.tangent[1] = 0.0f; pv.tangent[2] = 0.0f; pv.tangent[3] = 1.0f;
        pv.color[0] = 255; pv.color[1] = 255; pv.color[2] = 255; pv.color[3] = 255;
    }

    // indices (U16 LE, drop stray)
    const size_t rawIdx = triB->size() / 2;
    const size_t triIdx = (rawIdx / 3) * 3;
    if (triIdx == 0) return false;
    out.idx.resize(triIdx);
    for (size_t k = 0; k < triIdx; ++k) out.idx[k] = u16le(triB->data(), k * 2);
    // Drop triangles that name a vertex past this face's own. A valid asset has none, so this changes
    // nothing for it.
    {
        size_t keep = 0;
        for (size_t t = 0; t + 2 < triIdx; t += 3) {
            const uint16_t a = out.idx[t], b = out.idx[t + 1], c = out.idx[t + 2];
            if (a < numVerts && b < numVerts && c < numVerts) {
                out.idx[keep] = a; out.idx[keep + 1] = b; out.idx[keep + 2] = c;
                keep += 3;
            }
        }
        if (keep != triIdx) {
            out.idx.resize(keep);
            if (keep == 0) return false;   // nothing drawable: the caller keeps an empty slot, as for NoGeometry
        }
    }

    // --- tangents (MeshDecode.hs:515-590) ---
    std::vector<V3> tanAcc(numVerts, V3{ 0, 0, 0 });
    std::vector<V3> bitAcc(numVerts, V3{ 0, 0, 0 });
    const size_t numTris = out.idx.size() / 3;
    for (size_t tr = 0; tr < numTris; ++tr) {
        uint16_t i0 = out.idx[tr * 3 + 0], i1 = out.idx[tr * 3 + 1], i2 = out.idx[tr * 3 + 2];
        if (i0 >= numVerts || i1 >= numVerts || i2 >= numVerts) continue;  // skip bad tri
        const PBRVertex& p0 = out.verts[i0]; const PBRVertex& p1 = out.verts[i1]; const PBRVertex& p2 = out.verts[i2];
        const V2& uv0 = tc[i0]; const V2& uv1 = tc[i1]; const V2& uv2 = tc[i2];
        const PbrTriangleTangents derivatives = pbrTriangleTangents(
            {p0.pos[0], p0.pos[1], p0.pos[2]},
            {p1.pos[0], p1.pos[1], p1.pos[2]},
            {p2.pos[0], p2.pos[1], p2.pos[2]},
            {uv0.u, uv0.v}, {uv1.u, uv1.v}, {uv2.u, uv2.v});
        for (uint16_t vi : { i0, i1, i2 }) {
            tanAcc[vi].x += derivatives.tangent.x;
            tanAcc[vi].y += derivatives.tangent.y;
            tanAcc[vi].z += derivatives.tangent.z;
            bitAcc[vi].x += derivatives.bitangent.x;
            bitAcc[vi].y += derivatives.bitangent.y;
            bitAcc[vi].z += derivatives.bitangent.z;
        }
    }
    for (size_t v = 0; v < numVerts; ++v) {
        const V3 n = nrm[v]; const V3 t = tanAcc[v]; const V3 b = bitAcc[v];
        const PbrGeneratedTangent tangent = pbrFinalizeGeneratedTangent(
            {n.x, n.y, n.z}, {t.x, t.y, t.z}, {b.x, b.y, b.z});
        PBRVertex& pv = out.verts[v];
        pv.tangent[0] = tangent.x; pv.tangent[1] = tangent.y;
        pv.tangent[2] = tangent.z; pv.tangent[3] = meshTangentWSign() * tangent.w;
    }

    // --- per-vertex bone weights (rigged only) ---
    // Mirrors MeshDecode.hs decodeSubmesh:491-495 — present only when the
    // "Weights" key exists and is non-empty; decoded for `numVerts` verts.
    if (wantWeights) {
        const std::vector<uint8_t>* wB = getBinary(sm, "Weights");
        if (wB && !wB->empty()) {
            out.weights = decodeWeightsBlob(*wB, numVerts);
            out.hasWeights = true;
        }
    }
    return true;
}

// Decode one LOD block (decompressed bytes) -> list of non-rigged submeshes.
// Returns false on inflate/parse failure or all-submeshes-empty.
// Also false, with *overBudget set, as soon as the decoded vertices pass MAX_MERGED_VERTS * kMeshMaxRuns:
// the merge guard refuses any LOD that large (runs of <= 65,536, at most kMeshMaxRuns of them), so this
// only stops the decode before it allocates for vertices that would be thrown away.
bool decodeLOD(const uint8_t* comp, size_t compLen, std::vector<Submesh>& out, bool wantWeights,
               bool* overBudget = nullptr) {
    int decLen = 0;
    char* dec = stbi_zlib_decode_malloc_capped((const char*)comp, (int)compLen, MAX_DECOMP_BYTES, &decLen);
    if (!dec) return false;
    if (decLen <= 0 || decLen > MAX_DECOMP_BYTES) { std::free(dec); return false; }
    Reader r((const uint8_t*)dec, (size_t)decLen);
    LLSD arr = parseLLSD(r);
    bool ok = r.ok && arr.t == LLSD::Arr;
    bool anyGeometry = false;
    if (ok) {
        const size_t vertBudget = (size_t)MAX_MERGED_VERTS * kMeshMaxRuns;
        size_t vertsSoFar = 0;
        for (const LLSD& sm : arr.a) {
            Submesh s;
            bool over = false;
            if (decodeSubmesh(sm, s, wantWeights, vertBudget - vertsSoFar, &over)) {
                anyGeometry = true;
                vertsSoFar += s.verts.size();
                out.push_back(std::move(s));
            } else if (over) {
                if (overBudget) *overBudget = true;
                std::free(dec);
                return false;
            } else {
                /* SLOT PRESERVATION (2026-06-10, attack-plan §3.3): a NoGeometry/
                 * failed submesh previously VANISHED from the list, shifting every
                 * subsequent face index — per-face texture bindings land on the
                 * WRONG faces for any LOD whose submesh set differs from HIGH
                 * (exactly the meshes the new >65536-vert LOD fallback now renders
                 * at MEDIUM). Emit an EMPTY placeholder instead: it merges as a
                 * {startIdx, 0} range (zero-count draws are no-ops in the draw
                 * loop), keeping range index == TE face index at every LOD. */
                out.push_back(Submesh{});
            }
        }
    }
    std::free(dec);
    return ok && anyGeometry;
}

// ============================================================================
// Stage 7 RIGGED: skin block (bind_shape_matrix, joint_names, inverse_bind_matrix,
// alt_inverse_bind_matrix). Ports MeshDecode.hs decodeSkinInfo (:362-423) +
// decodeSkinBindShape (:347-358).
// ============================================================================

// Identity flat (col-major == row-major for identity).
static const float kIdentity16[16] = {
    1,0,0,0,  0,1,0,0,  0,0,1,0,  0,0,0,1
};

// Decoded skin block. invBind/altInvBind are stored as raw wire row-major
// 16-float arrays; m44ToColMajorCFloats . rowMajorToM44 == identity, so the raw
// wire bytes ARE the col-major flat the engine wants (verified).
struct SkinBlock {
    std::vector<std::string> jointNames;     // nJoints
    std::vector<float>       invBind;        // 16*nJoints when hasInvBind
    bool                     hasInvBind = false;   // false => key absent => empty
    std::vector<float>       altInvBind;     // 16*nJoints when hasAlt
    bool                     hasAlt = false;
    float                    bsm[16];        // raw wire row-major (REQUIRED)
};

// Parse one 16-float row-major matrix from arr.a[i] into dst[0..15]; identity-pad
// if the entry is missing or has <16 floats. Mirrors decodeBindMat (C-6).
inline void parseBindMat16(const LLSD& arr, size_t i, float* dst) {
    if (arr.t == LLSD::Arr && i < arr.a.size()) {
        const LLSD& inner = arr.a[i];
        if (inner.t == LLSD::Arr && inner.a.size() >= 16) {
            for (int k = 0; k < 16; ++k) dst[k] = (float)asReal(inner.a[k]);
            return;
        }
    }
    std::memcpy(dst, kIdentity16, 16 * sizeof(float));
}

// Decompress + parse the skin block. Returns false on any failure OR when
// bind_shape_matrix / joint_names are absent (== decodeSkinInfo returning Nothing).
bool decodeSkinBlock(const uint8_t* comp, size_t compLen, SkinBlock& out) {
    int decLen = 0;
    char* dec = stbi_zlib_decode_malloc_capped((const char*)comp, (int)compLen, MAX_DECOMP_BYTES, &decLen);
    if (!dec) return false;
    if (decLen <= 0 || decLen > MAX_DECOMP_BYTES) { std::free(dec); return false; }
    Reader r((const uint8_t*)dec, (size_t)decLen);
    LLSD m = parseLLSD(r);
    if (!r.ok || m.t != LLSD::Map) { std::free(dec); return false; }

    // bind_shape_matrix (REQUIRED; array >= 16) -> raw wire floats.
    const LLSD* bsmNode = mapGet(m, "bind_shape_matrix");
    if (!bsmNode || bsmNode->t != LLSD::Arr || bsmNode->a.size() < 16) {
        std::free(dec); return false;   // decodeSkinInfo -> Nothing
    }
    for (int k = 0; k < 16; ++k) out.bsm[k] = (float)asReal(bsmNode->a[k]);

    // joint_names (REQUIRED; non-empty). asString: a String/URI node carries its
    // bytes in .s (URI 'l' folds into LLSD::Str at parse); others -> "" (joint
    // names are always wire Strings in real assets).
    const LLSD* jnNode = mapGet(m, "joint_names");
    if (jnNode && jnNode->t == LLSD::Arr) {
        out.jointNames.reserve(jnNode->a.size());
        for (const LLSD& e : jnNode->a)
            out.jointNames.push_back(e.t == LLSD::Str ? e.s : std::string());
    }
    if (out.jointNames.empty()) { std::free(dec); return false; }

    const size_t nJoints = out.jointNames.size();

    // inverse_bind_matrix: emit exactly nJoints (identity-pad), or empty if key
    // absent. (Empty => skin_joint_count clamps to 0 => create_skin_info nullptr.)
    const LLSD* ibNode = mapGet(m, "inverse_bind_matrix");
    if (ibNode && ibNode->t == LLSD::Arr) {
        out.invBind.resize(16 * nJoints);
        out.hasInvBind = true;
        for (size_t i = 0; i < nJoints; ++i)
            parseBindMat16(*ibNode, i, out.invBind.data() + 16 * i);
    }

    // alt_inverse_bind_matrix: only Just when >=1 entry is well-formed (>=16 floats).
    const LLSD* altNode = mapGet(m, "alt_inverse_bind_matrix");
    if (altNode && altNode->t == LLSD::Arr) {
        bool wellFormed = false;
        for (const LLSD& e : altNode->a) {
            if (e.t == LLSD::Arr && e.a.size() >= 16) { wellFormed = true; break; }
        }
        if (wellFormed) {
            out.altInvBind.resize(16 * nJoints);
            out.hasAlt = true;
            for (size_t i = 0; i < nJoints; ++i)
                parseBindMat16(*altNode, i, out.altInvBind.data() + 16 * i);
        }
    }

    std::free(dec);
    return true;
}

// det of the upper-left 3x3 of the bind-shape matrix. Transpose-invariant, so we
// compute directly from the raw wire row-major floats: rows are
// (f0,f1,f2)/(f4,f5,f6)/(f8,f9,f10). Equals det3x3ofM44 of the col-major M44
// (MeshCache.hs:2061-2063).
inline float bsmDet3x3(const float* f) {
    float a = f[0],  b = f[1],  c = f[2];
    float d = f[4],  e = f[5],  g = f[6];
    float h = f[8],  i = f[9],  j = f[10];
    return a*(e*j - g*i) - b*(d*j - g*h) + c*(d*i - e*h);
}

// Apply the bind-shape matrix to a POSITION (affine 3x4) using raw wire floats.
// Mirrors applyBSMToVertex (MeshCache.hs:2657-2666): with col-major M44
// M = rowMajorToM44(f), m00=f[0],m01=f[4],m02=f[8],m03=f[12], etc., so
//   x' = f0*px + f4*py + f8*pz  + f12
//   y' = f1*px + f5*py + f9*pz  + f13
//   z' = f2*px + f6*py + f10*pz + f14
inline void applyBSMpos(const float* f, float px, float py, float pz,
                        float& ox, float& oy, float& oz) {
    ox = f[0]*px + f[4]*py + f[8]*pz  + f[12];
    oy = f[1]*px + f[5]*py + f[9]*pz  + f[13];
    oz = f[2]*px + f[6]*py + f[10]*pz + f[14];
}

// [WORNNRM] (lane-LOOK 2026-12-22) The bind shape on a worn vertex's DIRECTIONS. A mesh file stores worn vertices in a
// squashed and sometimes turned box; the bind shape M brings the positions back. The normal and the tangent used to be
// copied raw, so every worn mesh was lit as if it still stood in that box (39 deg off by vertex count over the 4991 worn
// meshes of one club; a hair with a quarter turn in its M 77 deg).
//   normal'  = inverse transpose of M3 * normal (Linden: llface.cpp:1565-1577 + 2066 at 6ecec638), taken as
//              sign(det) * cofactor(M3) * normal: the same direction, no division by det
//   tangent' = M3 * tangent, squared against normal'; a mirrored M (det < 0) turns w round; the winding is the file's own
// Kept bit for bit: M3 = a positive multiple of the identity (no direction changes); a flat M3 (an axis of size 0) or one
// that is not finite (no inverse exists); a vertex whose normal has no length.
// Twin: MeshDecode.hs bindShapeDirs / turnDirs, the same operations in the same order. Test: worn-normals-selftest (this
// loader) + worn-normals-hs-selftest (the Haskell one) on the same files. OPENGIRL_WORN_NORMALS=0 = the raw copy.
struct BindShapeDirs {
    bool  turn = false;      // false: normal and tangent stay as they are
    float n[9] = {};         // rows of sign(det) * cofactor(M3), largest element 1
    float t[9] = {};         // rows of M3, largest element 1
    float w = 1.0f;          // sign(det)
};
inline BindShapeDirs bindShapeDirs(const float* f) {
    BindShapeDirs d;
    if (!wornNormalsBound()) return d;
    // the rows of M3 as applyBSMpos uses them: x' = m[0..2].p, y' = m[3..5].p, z' = m[6..8].p
    const double m[9] = { f[0], f[4], f[8],  f[1], f[5], f[9],  f[2], f[6], f[10] };
    if (m[1] == 0.0 && m[2] == 0.0 && m[3] == 0.0 && m[5] == 0.0 && m[6] == 0.0 && m[7] == 0.0
        && m[0] == m[4] && m[4] == m[8] && m[0] > 0.0) return d;
    const double c[9] = {
        m[4]*m[8] - m[5]*m[7], m[5]*m[6] - m[3]*m[8], m[3]*m[7] - m[4]*m[6],     // row y x row z
        m[7]*m[2] - m[8]*m[1], m[8]*m[0] - m[6]*m[2], m[6]*m[1] - m[7]*m[0],     // row z x row x
        m[1]*m[5] - m[2]*m[4], m[2]*m[3] - m[0]*m[5], m[0]*m[4] - m[1]*m[3] };   // row x x row y
    const double det = m[0]*c[0] + m[1]*c[1] + m[2]*c[2];
    const double box = std::sqrt((m[0]*m[0] + m[1]*m[1] + m[2]*m[2]) * (m[3]*m[3] + m[4]*m[4] + m[5]*m[5])
                                 * (m[6]*m[6] + m[7]*m[7] + m[8]*m[8]));
    if (!(std::fabs(det) > 1.0e-6 * box)) return d;     // flat, or not a number
    double cMax = 0.0, mMax = 0.0;
    for (int k = 0; k < 9; ++k) { cMax = std::max(cMax, std::fabs(c[k])); mMax = std::max(mMax, std::fabs(m[k])); }
    const double s = det < 0.0 ? -1.0 : 1.0;
    for (int k = 0; k < 9; ++k) { d.n[k] = (float)(s * c[k] / cMax); d.t[k] = (float)(m[k] / mMax); }
    d.w = det < 0.0 ? -1.0f : 1.0f;
    d.turn = true;
    return d;
}
inline void turnDirs(const BindShapeDirs& d, SkinnedPBRVertex& v) {
    if (!d.turn) return;
    const float nx = v.normal[0], ny = v.normal[1], nz = v.normal[2];
    const float ax = d.n[0]*nx + d.n[1]*ny + d.n[2]*nz;
    const float ay = d.n[3]*nx + d.n[4]*ny + d.n[5]*nz;
    const float az = d.n[6]*nx + d.n[7]*ny + d.n[8]*nz;
    const float ln = std::sqrt(ax*ax + ay*ay + az*az);
    if (!(ln > 1.0e-10f)) return;
    const float hx = ax / ln, hy = ay / ln, hz = az / ln;
    const float tx = v.tangent[0], ty = v.tangent[1], tz = v.tangent[2];
    const float bx = d.t[0]*tx + d.t[1]*ty + d.t[2]*tz;
    const float by = d.t[3]*tx + d.t[4]*ty + d.t[5]*tz;
    const float bz = d.t[6]*tx + d.t[7]*ty + d.t[8]*tz;
    const float hb = hx*bx + hy*by + hz*bz;
    const float ox = bx - hx*hb, oy = by - hy*hb, oz = bz - hz*hb;
    const float lt = std::sqrt(ox*ox + oy*oy + oz*oz);
    v.normal[0] = hx; v.normal[1] = hy; v.normal[2] = hz;
    if (lt > 1.0e-10f) { v.tangent[0] = ox / lt; v.tangent[1] = oy / lt; v.tangent[2] = oz / lt; }
    v.tangent[3] = d.w * v.tangent[3];
}

} // namespace

// ============================================================================
// Public impl
// ============================================================================

// Header-only rigged classifier (no decompress) — cheap, touches no engine/GPU
// state, safe to call off the render thread. Lets the Haskell worker route only
// NON-rigged meshes to the C++ decode path (rigged keep the worker-thread Haskell
// decode in this cutover). 1 = rigged (skin size>0), 0 = non-rigged, -1 = unparseable.
int mesh_asset_is_rigged_impl(const unsigned char* asset, unsigned int len) {
    if (!asset || len == 0) return -1;
    size_t prefixLen = 0;
    if (len >= 2 && asset[0] == '<' && asset[1] == '?') {
        for (size_t k = 0; k < len; ++k) { if (asset[k] == '\n') { prefixLen = k + 1; break; } }
    }
    Reader hr(asset + prefixLen, len - prefixLen);
    LLSD header = parseLLSD(hr);
    if (!hr.ok || header.t != LLSD::Map) return -1;
    if (const LLSD* skin = getSubMap(header, "skin")) {
        int32_t ssize = 0;
        if (getInt(*skin, "size", ssize) && ssize > 0) return 1;
    }
    return 0;
}

// Stage 7 RIGGED: install the skeleton joint-name -> index table. Called ONCE at
// startup (render thread) with Viewer.Skeleton defaultSkeleton's names in index
// order, BEFORE any rigged decode. Rebuilds the map on each call. `count` == the
// number of names handed in. Last-wins on duplicate keys (matches Data.Map.fromList).
void mesh_decode_set_skeleton_impl(const char* const* names, unsigned int count) {
    gSkelMap.clear();
    gSkelCount = count;
    if (!names) { gSkelCount = 0; return; }
    for (unsigned int i = 0; i < count; ++i) {
        if (names[i]) gSkelMap[std::string(names[i])] = (int)i;  // last-wins
    }
}

// ============================================================================
// CPU-only decode (no GPU step). Shared by mesh_buffers_create_from_asset_impl
// (Stage-7 production) AND the off-thread occlusion worker (engine/occlusion.cpp).
// THREAD-SAFE: reads only gSkelMap (startup-installed, read-only afterward) + the
// caller-owned `asset` bytes; touches no engine/GPU/render-thread state.
// LOD_FIRST_AVAILABLE reproduces the pre-refactor inline behavior byte-for-byte.
// ============================================================================
// [MeshFail] stage granularity (2026-06-10): which stage of decode_asset_to_cpu
// failed, for the production wrapper's fail-reason export. thread_local because
// the occlusion workers call this concurrently. 0=ok, 10=header parse,
// 11=skin block, 12=no decodable LOD, 13=merge guard (vert overflow on EVERY LOD).
static thread_local int g_cpuDecodeFailStage = 0;
static thread_local std::vector<uint32_t>* t_splitRefIdx32 = nullptr;   /* [SPLIT65536] tool-only reference */
void mesh_decode_set_u32_reference(std::vector<uint32_t>* out) { t_splitRefIdx32 = out; }

bool decode_asset_to_cpu(const unsigned char* asset, unsigned int len,
                         int lodSelect, int targetIC, CpuMesh& out) {
    out = CpuMesh{};
    g_cpuDecodeFailStage = 0;
    const bool allowRuns = (lodSelect & LOD_ALLOW_RUNS) != 0;   /* [SPLIT65536] the caller reads CpuMesh::rangeBase */
    lodSelect &= ~LOD_ALLOW_RUNS;
    if (!asset || len == 0) { g_cpuDecodeFailStage = 10; return false; }

    // --- 1. optional "<?LLSD/Binary?>" prefix: skip up to & incl. first '\n' ---
    size_t prefixLen = 0;
    if (len >= 2 && asset[0] == '<' && asset[1] == '?') {
        for (size_t k = 0; k < len; ++k) { if (asset[k] == '\n') { prefixLen = k + 1; break; } }
    }
    // --- 2. parse header map; headerSize = prefixLen + parse cursor ---
    Reader hr(asset + prefixLen, len - prefixLen);
    LLSD header = parseLLSD(hr);
    if (!hr.ok || header.t != LLSD::Map) { g_cpuDecodeFailStage = 10; return false; }
    const size_t headerSize = prefixLen + hr.pos;

    // --- 3. detect + decode the skin block (rigged path). Skin offset is absolute
    //        (headerSize + off), gated like a LOD. If rigged but the skeleton table
    //        is not yet set, OR the skin block fails to parse, return false so the
    //        Haskell caller falls back to its on-heap decode. ---
    bool      isRigged = false;
    SkinBlock skin;
    if (const LLSD* skinHdr = getSubMap(header, "skin")) {
        int32_t ssize = 0, soff = 0;
        if (getInt(*skinHdr, "size", ssize) && ssize > 0) {
            isRigged = true;
            if (gSkelCount == 0) { g_cpuDecodeFailStage = 11; return false; }   // skeleton not installed
            if (!getInt(*skinHdr, "offset", soff)) { g_cpuDecodeFailStage = 11; return false; }
            if (soff < 0) { g_cpuDecodeFailStage = 11; return false; }
            const size_t sstart = headerSize + (size_t)soff;
            if (sstart + (size_t)ssize > len) { g_cpuDecodeFailStage = 11; return false; }
            if (!decodeSkinBlock(asset + sstart, (size_t)ssize, skin)) { g_cpuDecodeFailStage = 11; return false; }
        }
    }

    // locate one named LOD's compressed bytes (absolute-gated).
    auto lodBytes = [&](const char* name, const uint8_t*& bp, size_t& bl) -> bool {
        const LLSD* li = getSubMap(header, name);
        if (!li) return false;
        int32_t off = 0, size = 0;
        if (!getInt(*li, "offset", off) || !getInt(*li, "size", size)) return false;
        if (off < 0 || size <= 0) return false;
        const size_t start = headerSize + (size_t)off;
        if (start + (size_t)size > len) return false;
        bp = asset + start; bl = (size_t)size; return true;
    };

    // merge a decoded submesh list into `m`. Returns false on the merge guard
    // (empty / >65536 verts). Byte-identical to the pre-refactor inline merge:
    //   RIGGED (84B): BSM baked into position, normal and tangent; joints remapped to skeleton
    //   space + widened u8->u32 (default joints STILL remap through remapTable[0],
    //   not raw 0); weights copied; per-submesh vertex offset; winding = the
    //   file's own [WORNNRM]. NON-RIGGED (52B): plain concat.
    // [SPLIT65536 lane-OP 10-19, design A] the RUN CUT. Walk the faces in their order; a face opens a new run when it would
    // push the current run past 65,536 vertices. A face never splits (its indices are u16 face-local), faces are never
    // reordered and the vertex arrays stay the plain concatenation, so a run is a contiguous span of faces and of vertices.
    // There is no cross-face weld, so a cut between faces cuts no triangle: a seam is impossible by construction.
    // <= 65,536 vertices in all: one run, base 0, `base` left EMPTY, and the merge below is the unsplit merge byte for byte.
    // Returns false (the old merge guard) when runs are not allowed, a face alone exceeds the cap, or the runs exceed
    // kMeshMaxRuns.
    auto planRuns = [&](const std::vector<Submesh>& submeshes, size_t totalVerts, std::vector<uint32_t>& base) -> bool {
        base.clear();
        if (totalVerts <= MAX_MERGED_VERTS) return true;
        if (!allowRuns) return false;
        base.reserve(submeshes.size());
        uint32_t vOff = 0, runBase = 0, nRuns = 1;
        for (const Submesh& s : submeshes) {
            const uint32_t nv = (uint32_t)s.verts.size();
            if (nv > MAX_MERGED_VERTS) return false;
            if ((size_t)(vOff - runBase) + nv > MAX_MERGED_VERTS) { runBase = vOff; ++nRuns; }
            base.push_back(runBase);
            vOff += nv;
        }
        return nRuns <= kMeshMaxRuns;
    };
    auto mergeInto = [&](std::vector<Submesh>& submeshes, CpuMesh& m) -> bool {
        m.isRigged = isRigged;
        if (isRigged) {
            size_t totalVerts = 0, totalIdx = 0;
            for (const Submesh& s : submeshes) { totalVerts += s.verts.size(); totalIdx += s.idx.size(); }
            if (totalVerts == 0 || totalIdx == 0 || !planRuns(submeshes, totalVerts, m.rangeBase)) return false;

            std::vector<uint8_t> remapTable;
            remapTable.reserve(skin.jointNames.size());
            for (const std::string& nm : skin.jointNames) remapTable.push_back(buildJointRemap(nm));

            // A mirrored bind shape does NOT turn the triangles round: the file's own winding is right in the worn frame (Linden
            // draws it as it is; the outside is in front on 27 of the 28 mirrored meshes of one club, all rings of a right hand,
            // measured by the body's volume). The reversal drew those inside out; it lives on in the before arm only.
            const bool reverseWind = !wornNormalsBound() && (bsmDet3x3(skin.bsm) < 0.0f);
            const BindShapeDirs dirs = bindShapeDirs(skin.bsm);     // [WORNNRM]

            m.rigVerts.reserve(totalVerts);
            m.idx.reserve(totalIdx);
            m.ranges.reserve(submeshes.size());
            if (t_splitRefIdx32) t_splitRefIdx32->clear();   /* [SPLIT65536] tool-only u32 reference */

            uint32_t vOff = 0;
            for (const Submesh& s : submeshes) {
                const size_t nv = s.verts.size();
                if (t_splitRefIdx32) for (uint16_t ix : s.idx) t_splitRefIdx32->push_back((uint32_t)ix + vOff);
                const bool useW = (s.hasWeights && s.weights.size() == nv);
                for (size_t v = 0; v < nv; ++v) {
                    const PBRVertex& pv = s.verts[v];
                    SkinnedPBRVertex sv;
                    applyBSMpos(skin.bsm, pv.pos[0], pv.pos[1], pv.pos[2],
                                sv.pos[0], sv.pos[1], sv.pos[2]);
                    sv.normal[0] = pv.normal[0]; sv.normal[1] = pv.normal[1]; sv.normal[2] = pv.normal[2];
                    sv.texCoord[0] = pv.texCoord[0]; sv.texCoord[1] = pv.texCoord[1];
                    sv.tangent[0] = pv.tangent[0]; sv.tangent[1] = pv.tangent[1];
                    sv.tangent[2] = pv.tangent[2]; sv.tangent[3] = pv.tangent[3];
                    turnDirs(dirs, sv);                              // [WORNNRM]
                    sv.color[0] = 255; sv.color[1] = 255; sv.color[2] = 255; sv.color[3] = 255;
                    const BoneWeight bw = useW ? s.weights[v] : defaultBoneWeight();
                    for (int k = 0; k < 4; ++k) {
                        uint8_t mj = bw.j[k];
                        uint8_t gj = (mj < remapTable.size()) ? remapTable[mj] : 0;
                        sv.jointIndices[k] = (uint32_t)gj;   // widen u8 -> u32
                        sv.jointWeights[k] = bw.w[k];
                    }
                    m.rigVerts.push_back(sv);
                }
                const int32_t startIdx = (int32_t)m.idx.size();
                const uint32_t rel = vOff - cpu_mesh_range_base(m, m.ranges.size());   /* [SPLIT65536] run-relative */
                for (uint16_t ix : s.idx) m.idx.push_back((uint16_t)(ix + rel));
                m.ranges.push_back(MeshBuffersRange_C{ startIdx, (int32_t)s.idx.size() });
                vOff += (uint32_t)nv;
            }

            if (reverseWind) {
                for (size_t t = 0; t + 2 < m.idx.size(); t += 3)
                    std::swap(m.idx[t + 1], m.idx[t + 2]);
                if (t_splitRefIdx32)
                    for (size_t t = 0; t + 2 < t_splitRefIdx32->size(); t += 3)
                        std::swap((*t_splitRefIdx32)[t + 1], (*t_splitRefIdx32)[t + 2]);
            }

            // skin marshalling data (RAW, un-remapped) for the production wrapper.
            m.jointNames = skin.jointNames;
            m.invBind    = skin.invBind;    m.hasInvBind = skin.hasInvBind;
            m.altInvBind = skin.altInvBind; m.hasAlt     = skin.hasAlt;
            return true;
        } else {
            size_t totalVerts = 0, totalIdx = 0;
            for (const Submesh& s : submeshes) { totalVerts += s.verts.size(); totalIdx += s.idx.size(); }
            if (totalVerts == 0 || totalIdx == 0 || !planRuns(submeshes, totalVerts, m.rangeBase)) return false;
            m.staticVerts.reserve(totalVerts);
            m.idx.reserve(totalIdx);
            m.ranges.reserve(submeshes.size());
            if (t_splitRefIdx32) t_splitRefIdx32->clear();   /* [SPLIT65536] tool-only u32 reference */
            uint32_t vOff = 0;
            for (const Submesh& s : submeshes) {
                if (t_splitRefIdx32) for (uint16_t ix : s.idx) t_splitRefIdx32->push_back((uint32_t)ix + vOff);
                const int32_t startIdx = (int32_t)m.idx.size();
                const uint32_t rel = vOff - cpu_mesh_range_base(m, m.ranges.size());   /* [SPLIT65536] run-relative */
                for (uint16_t ix : s.idx) m.idx.push_back((uint16_t)(ix + rel));
                m.ranges.push_back(MeshBuffersRange_C{ startIdx, (int32_t)s.idx.size() });
                m.staticVerts.insert(m.staticVerts.end(), s.verts.begin(), s.verts.end());
                vOff += (uint32_t)s.verts.size();
            }
            return true;
        }
    };

    // decode+merge one named LOD into a fresh CpuMesh. false if absent/empty/guard-fail.
    auto tryLod = [&](const char* name, CpuMesh& m) -> bool {
        const uint8_t* lodP = nullptr; size_t lodL = 0;
        if (!lodBytes(name, lodP, lodL)) return false;
        std::vector<Submesh> submeshes;
        if (!decodeLOD(lodP, lodL, submeshes, /*wantWeights*/ isRigged)) return false;
        return mergeInto(submeshes, m);
    };

    const char* highFirst[4] = { "high_lod", "medium_lod", "low_lod", "lowest_lod" };

    if (lodSelect == LOD_MATCH_IC) {
        // body resident LOD: high->medium->low->lowest, the one whose merged
        // index count == targetIC (mirrors loadDecodedMeshMatchingIC).
        for (const char* nm : highFirst) {
            CpuMesh tmp;
            if (tryLod(nm, tmp) && (int)tmp.idx.size() == targetIC) { out = std::move(tmp); return true; }
        }
        return false;
    } else if (lodSelect == LOD_COARSE) {
        // garment ray target: medium->low->high, first non-empty (mirrors
        // loadDecodedMeshCoarse — cheaper, blockier surface is fine as a ray target).
        const char* coarse[3] = { "medium_lod", "low_lod", "high_lod" };
        for (const char* nm : coarse) {
            CpuMesh tmp;
            if (tryLod(nm, tmp) && !tmp.idx.empty()) { out = std::move(tmp); return true; }
        }
        return false;
    } else if (lodSelect == LOD_EXACT_LEVEL) {
        // On-demand LOD swap: decode EXACTLY the requested level (targetIC overloaded
        // as the level index 0..3). NO fallback — tryLod returns false on absent LOD,
        // decodeLOD parse failure, empty submesh list, OR the >65536 merge guard,
        // which is exactly the SwapIncompatible/retry class the Haskell guards expect.
        if (targetIC < 0 || targetIC > 3) { g_cpuDecodeFailStage = 12; return false; }
        CpuMesh tmp;
        if (tryLod(highFirst[targetIC], tmp) && !tmp.idx.empty()) {
            out = std::move(tmp); return true;
        }
        g_cpuDecodeFailStage = 12;   // requested LOD absent / empty / guard-fail
        return false;
    }

    // LOD_FIRST_AVAILABLE — the production path. 2026-06-10 FIX: the pre-refactor
    // behavior failed the WHOLE decode when the first decodable LOD tripped the
    // merge guard (>65536 merged verts) — a big architecture mesh whose HIGH LOD
    // overflows simply never existed in our scene (the Mystic Harbor brick wall
    // class: the object is absent, its textures never demanded, the base wall
    // behind shows through as a "low-res smear"). Now a merge-guard failure FALLS
    // BACK to the next smaller LOD (matching LL viewers, which always render some
    // LOD); only "no LOD decodes at all" remains terminal.
    {
        int lastStage = 12;   // default: nothing decodable
        for (const char* nm : highFirst) {
            const uint8_t* lodP = nullptr; size_t lodL = 0;
            if (!lodBytes(nm, lodP, lodL)) continue;
            std::vector<Submesh> submeshes;
            bool overBudget = false;
            if (!decodeLOD(lodP, lodL, submeshes, /*wantWeights*/ isRigged, &overBudget)) {
                if (overBudget) lastStage = 13;   // the merge guard's verdict, reached before the allocations
                continue;
            }
            if (submeshes.empty()) continue;
            CpuMesh tmp;
            if (mergeInto(submeshes, tmp)) {
                /* [MeshLODFallback] (2026-06-10 §3.3): the fallback was SILENT —
                 * a >65536-vert HIGH overflow renders MEDIUM at ALL distances and
                 * nobody knew. Print which LOD actually shipped. */
                if (nm != highFirst[0]) {
                    std::printf("[MeshLODFallback] lod=%s subs=%zu verts=%zu\n",
                                nm, tmp.ranges.size(),
                                tmp.isRigged ? tmp.rigVerts.size() : tmp.staticVerts.size());
                    std::fflush(stdout);
                }
                if (!tmp.rangeBase.empty()) {   /* [SPLIT65536] what used to be a fallback now ships split */
                    uint32_t runs = 1;
                    for (size_t r = 1; r < tmp.rangeBase.size(); ++r) runs += tmp.rangeBase[r] != tmp.rangeBase[r - 1];
                    std::printf("[MeshSplit] lod=%s subs=%zu runs=%u verts=%zu rigged=%d\n",
                                nm, tmp.ranges.size(), runs,
                                tmp.isRigged ? tmp.rigVerts.size() : tmp.staticVerts.size(), tmp.isRigged ? 1 : 0);
                    std::fflush(stdout);
                }
                out = std::move(tmp); return true;
            }
            lastStage = 13;   // merge guard (vert overflow) — try the next smaller LOD
        }
        g_cpuDecodeFailStage = lastStage;
        return false;
    }
}

namespace {

// Step-3 counters are cumulative for one process/leg. Worker-side fields are
// atomic; the order-independent geometry digest is render-produced and guarded
// only so a diagnostic snapshot can never tear. PIN class: FREE bookkeeping.
struct MeshCreateAsyncAtomicStats {
    std::atomic<uint64_t> preparedOk{0};
    std::atomic<uint64_t> preparedFail{0};
    std::atomic<uint64_t> queuedOk{0};
    std::atomic<uint64_t> queuedFail{0};
    std::atomic<uint64_t> fallbackRaw{0};
    std::atomic<uint64_t> rawHaskell{0};
    std::atomic<uint64_t> rawEngineApply{0};
    std::atomic<uint64_t> blobBytes{0};
    std::atomic<uint64_t> applyAttempts{0};
    std::atomic<uint64_t> validatedOkUnique{0};
    std::atomic<uint64_t> validatedFailUnique{0};
    std::atomic<uint64_t> hashMismatchUnique{0};
    std::atomic<uint64_t> uploadAttempts{0};
    std::atomic<uint64_t> uploadOk{0};
    std::atomic<uint64_t> capRetry{0};
};

MeshCreateAsyncAtomicStats g_meshCreateAsyncStats;
std::atomic<uint64_t> g_meshCreateAuditSeq{1};
std::mutex g_meshCreateCheckedMutex;
std::unordered_set<uint64_t> g_meshCreateCheckedIds;
std::mutex g_meshCreateDigestMutex;
uint64_t g_meshCreateDigestCount = 0;
uint64_t g_meshCreateDigestXorLo = 0;
uint64_t g_meshCreateDigestXorHi = 0;
uint64_t g_meshCreateDigestSumLo = 0;
uint64_t g_meshCreateDigestSumHi = 0;

bool meshCreateAuditEnabled() {
    static const bool on = []() {
        const char* e = og_getenv("OPENGIRL_MESH_CREATE_BLOB_AUDIT");
        return e && std::strcmp(e, "1") == 0;
    }();
    return on;
}

bool meshCreateSabotageEnabled() {
    static const bool on = []() {
        const char* e = og_getenv("OPENGIRL_MESH_CREATE_BLOB_SABOTAGE");
        return e && std::strcmp(e, "1") == 0;
    }();
    return on;
}

uint64_t nextMeshCreateAuditId() {
    uint64_t id = g_meshCreateAuditSeq.fetch_add(1, std::memory_order_relaxed);
    if (id != 0) return id;
    return g_meshCreateAuditSeq.fetch_add(1, std::memory_order_relaxed);
}

struct MeshCreateHash128 {
    uint64_t lo = 1469598103934665603ull;
    uint64_t hi = 1099511628211ull ^ 0x9e3779b97f4a7c15ull;

    void add(const void* data, size_t len) {
        const uint8_t* p = static_cast<const uint8_t*>(data);
        for (size_t i = 0; i < len; ++i) {
            lo ^= static_cast<uint64_t>(p[i]);
            lo *= 1099511628211ull;
            hi ^= static_cast<uint64_t>(p[i]) + 0x9e3779b97f4a7c15ull +
                  (hi << 6) + (hi >> 2);
            hi = (hi << 17) | (hi >> 47);
            hi *= 0x100000001b3ull;
        }
    }
};

bool noteUniqueMeshCreateAuditId(uint64_t auditId) {
    std::lock_guard<std::mutex> lock(g_meshCreateCheckedMutex);
    return g_meshCreateCheckedIds.insert(auditId).second;
}

// FREE view over either a local CpuMesh or an already-validated packed blob.
// The shared PIN_RENDER upload helper consumes this without copying vertex,
// index, range, or matrix arrays.
struct MeshCreatePackView {
    bool isRigged = false;
    const SkinnedPBRVertex* rigVerts = nullptr;
    const uint8_t* rigGpu = nullptr;   // VQUANT: packed GPU records (rigVertCount of them)
    uint32_t rigVertCount = 0;
    const PBRVertex* staticVerts = nullptr;
    uint32_t staticVertCount = 0;
    const uint16_t* indices = nullptr;
    uint32_t indexCount = 0;
    const MeshBuffersRange_C* ranges = nullptr;
    uint32_t rangeCount = 0;
    const uint32_t* rangeBases = nullptr;   // [SPLIT65536] rangeCount vertex bases of a split mesh; null = all 0
    uint32_t jointCount = 0;
    const std::vector<std::string>* legacyJointNames = nullptr;
    const uint32_t* jointOffsets = nullptr;
    const char* jointNameBytes = nullptr;
    const float* invBind = nullptr;
    uint32_t invFloatCount = 0;
    const float* altInvBind = nullptr;
    uint32_t altFloatCount = 0;
    // R7.1: the generated band, decimated off-thread and carried through the blob.
    const SkinnedPBRVertex* bandRigVerts = nullptr;
    uint32_t bandRigVertCount = 0;
    const uint16_t* bandIndices = nullptr;
    uint32_t bandIndexCount = 0;
    const MeshBuffersRange_C* bandRanges = nullptr;
    uint32_t bandRangeCount = 0;
    // R7.1 tier 2: the second, gentler band. All null/zero on the shipped default.
    const SkinnedPBRVertex* band2RigVerts = nullptr;
    uint32_t band2RigVertCount = 0;
    const uint16_t* band2Indices = nullptr;
    uint32_t band2IndexCount = 0;
    const MeshBuffersRange_C* band2Ranges = nullptr;
    uint32_t band2RangeCount = 0;
    // [R3] created from the ladder (see MeshCreateBlobHeader); zero otherwise.
    uint64_t ladderHash = 0;
    float    ladderSlackM = 0.0f;
    float    curvePpm0 = 0.0f, curvePpmStep = 0.0f;
    uint16_t curvePoints = 0;
    uint8_t  ladderLevel[2] = { 0, 0 };
    uint8_t  ladderK = 0;
    uint32_t lanePrefixV[3] = { 0, 0, 0 }, laneIndexCount[3] = { 0, 0, 0 };
    const uint16_t* laneCurve = nullptr;   // [2][32] inside the blob header
    uint64_t ladderCacheKey = 0;
    float    laneDCert[2][3] = {};         // [M6] per lane, per tier (MeshCreateBlobHeader::laneDCert)
    float    laneEpsColor[2] = {};
};

bool meshCreateCountFitsU32(size_t n) {
    return n <= static_cast<size_t>(std::numeric_limits<uint32_t>::max());
}

bool meshCreateView(const CpuMesh& mesh, MeshCreatePackView& view) {
    if (!meshCreateCountFitsU32(mesh.rigVerts.size()) ||
        !meshCreateCountFitsU32(mesh.staticVerts.size()) ||
        !meshCreateCountFitsU32(mesh.idx.size()) ||
        !meshCreateCountFitsU32(mesh.ranges.size())) return false;
    if (!mesh.rangeBase.empty() && mesh.rangeBase.size() != mesh.ranges.size()) return false;   /* [SPLIT65536] */
    view = MeshCreatePackView{};
    view.isRigged = mesh.isRigged;
    view.rigVerts = mesh.rigVerts.data();
    if (!mesh.rigGpu.empty() &&
        mesh.rigGpu.size() == mesh.rigVerts.size() * size_t(skinnedGpuStride()))
        view.rigGpu = mesh.rigGpu.data();
    view.rigVertCount = static_cast<uint32_t>(mesh.rigVerts.size());
    view.staticVerts = mesh.staticVerts.data();
    view.staticVertCount = static_cast<uint32_t>(mesh.staticVerts.size());
    view.indices = mesh.idx.data();
    view.indexCount = static_cast<uint32_t>(mesh.idx.size());
    view.ranges = mesh.ranges.data();
    view.rangeCount = static_cast<uint32_t>(mesh.ranges.size());
    view.rangeBases = mesh.rangeBase.empty() ? nullptr : mesh.rangeBase.data();
    if (mesh.isRigged && mesh.hasInvBind) {
        size_t joints = std::min(mesh.jointNames.size(), mesh.invBind.size() / 16u);
        if (mesh.hasAlt) joints = std::min(joints, mesh.altInvBind.size() / 16u);
        if (!meshCreateCountFitsU32(joints) ||
            joints > std::numeric_limits<uint32_t>::max() / 16u) return false;
        view.jointCount = static_cast<uint32_t>(joints);
        view.legacyJointNames = &mesh.jointNames;
        view.invBind = joints ? mesh.invBind.data() : nullptr;
        view.invFloatCount = static_cast<uint32_t>(joints * 16u);
        if (mesh.hasAlt && joints) {
            view.altInvBind = mesh.altInvBind.data();
            view.altFloatCount = static_cast<uint32_t>(joints * 16u);
        }
    }
    return true;
}

void hashMeshCreateBlobLogical(const MeshCreateBlobHeader& stored,
                               const uint8_t* blob,
                               MeshCreateHash128& hash) {
    MeshCreateBlobHeader h = stored;
    h.auditHashLo = 0;
    h.auditHashHi = 0;
    hash.add(&h, sizeof(h));
    auto section = [&](uint32_t offset, size_t bytes) {
        if (bytes) hash.add(blob + offset, bytes);
    };
    section(h.rigVertsOffset, static_cast<size_t>(h.rigVerts) *
            ((h.flags & MESH_CREATE_BLOB_RIG_GPU) ? skinnedGpuStride() : sizeof(SkinnedPBRVertex)));
    section(h.staticVertsOffset,
            static_cast<size_t>(h.staticVerts) * sizeof(PBRVertex));
    section(h.indicesOffset,
            static_cast<size_t>(h.indices) * sizeof(uint16_t));
    section(h.rangesOffset,
            static_cast<size_t>(h.ranges) * sizeof(MeshBuffersRange_C));
    section(h.jointOffsetsOffset,
            h.joints ? (static_cast<size_t>(h.joints) + 1u) * sizeof(uint32_t) : 0u);
    section(h.jointNamesOffset, h.jointNameBytes);
    section(h.invBindOffset, static_cast<size_t>(h.invFloats) * sizeof(float));
    section(h.altInvBindOffset, static_cast<size_t>(h.altFloats) * sizeof(float));
    section(h.rangeBasesOffset, static_cast<size_t>(h.rangeBases) * sizeof(uint32_t));   /* [SPLIT65536] */
}

void hashMeshCreateGeometryView(const MeshCreatePackView& view,
                                MeshCreateHash128& hash) {
    const uint32_t rigged = view.isRigged ? 1u : 0u;
    hash.add(&rigged, sizeof(rigged));
    hash.add(&view.rigVertCount, sizeof(view.rigVertCount));
    hash.add(&view.staticVertCount, sizeof(view.staticVertCount));
    hash.add(&view.indexCount, sizeof(view.indexCount));
    hash.add(&view.rangeCount, sizeof(view.rangeCount));
    hash.add(&view.jointCount, sizeof(view.jointCount));
    hash.add(&view.invFloatCount, sizeof(view.invFloatCount));
    hash.add(&view.altFloatCount, sizeof(view.altFloatCount));
    if (view.rigVertCount) {   // VQUANT: digest the GPU records whichever form the view holds
        const size_t gpuBytes = static_cast<size_t>(view.rigVertCount) * skinnedGpuStride();
        if (view.rigGpu) hash.add(view.rigGpu, gpuBytes);
        else {
            std::vector<uint8_t> packed(gpuBytes);
            packSkinnedVerticesForGpu(view.rigVerts, view.rigVertCount, packed.data());
            hash.add(packed.data(), gpuBytes);
        }
    }
    if (view.staticVertCount) hash.add(view.staticVerts,
        static_cast<size_t>(view.staticVertCount) * sizeof(PBRVertex));
    if (view.indexCount) hash.add(view.indices,
        static_cast<size_t>(view.indexCount) * sizeof(uint16_t));
    if (view.rangeCount) hash.add(view.ranges,
        static_cast<size_t>(view.rangeCount) * sizeof(MeshBuffersRange_C));
    /* [SPLIT65536] only a split mesh adds its bases, so every unsplit mesh's digest is master's */
    if (view.rangeBases && view.rangeCount) hash.add(view.rangeBases,
        static_cast<size_t>(view.rangeCount) * sizeof(uint32_t));
    for (uint32_t i = 0; i < view.jointCount; ++i) {
        const char* p = nullptr;
        uint32_t len = 0;
        if (view.legacyJointNames) {
            const std::string& name = (*view.legacyJointNames)[i];
            p = name.data();
            len = static_cast<uint32_t>(name.size());
        } else {
            const uint32_t begin = view.jointOffsets[i];
            const uint32_t end = view.jointOffsets[i + 1u];
            p = view.jointNameBytes + begin;
            len = end - begin;
        }
        hash.add(&len, sizeof(len));
        if (len) hash.add(p, len);
    }
    if (view.invFloatCount) hash.add(view.invBind,
        static_cast<size_t>(view.invFloatCount) * sizeof(float));
    if (view.altFloatCount) hash.add(view.altInvBind,
        static_cast<size_t>(view.altFloatCount) * sizeof(float));
}

void accumulateMeshCreateGeometryDigest(const MeshCreatePackView& view) {
    if (!meshCreateAuditEnabled()) return;
    MeshCreateHash128 hash;
    hashMeshCreateGeometryView(view, hash);
    std::lock_guard<std::mutex> lock(g_meshCreateDigestMutex);
    ++g_meshCreateDigestCount;
    g_meshCreateDigestXorLo ^= hash.lo;
    g_meshCreateDigestXorHi ^= hash.hi;
    const uint64_t oldLo = g_meshCreateDigestSumLo;
    g_meshCreateDigestSumLo += hash.lo;
    g_meshCreateDigestSumHi += hash.hi +
        (g_meshCreateDigestSumLo < oldLo ? 1u : 0u);
}

void meshCreateViewFromBlob(const uint8_t* blob,
                            const MeshCreateBlobHeader& h,
                            MeshCreatePackView& view) {
    view = MeshCreatePackView{};
    view.isRigged = (h.flags & MESH_CREATE_BLOB_RIGGED) != 0;
    if (h.flags & MESH_CREATE_BLOB_RIG_GPU)
        view.rigGpu = h.rigVerts ? blob + h.rigVertsOffset : nullptr;
    else view.rigVerts = h.rigVerts
        ? reinterpret_cast<const SkinnedPBRVertex*>(blob + h.rigVertsOffset) : nullptr;
    view.rigVertCount = h.rigVerts;
    view.staticVerts = h.staticVerts
        ? reinterpret_cast<const PBRVertex*>(blob + h.staticVertsOffset) : nullptr;
    view.staticVertCount = h.staticVerts;
    view.indices = h.indices
        ? reinterpret_cast<const uint16_t*>(blob + h.indicesOffset) : nullptr;
    view.indexCount = h.indices;
    view.ranges = h.ranges
        ? reinterpret_cast<const MeshBuffersRange_C*>(blob + h.rangesOffset) : nullptr;
    view.rangeCount = h.ranges;
    view.rangeBases = h.rangeBases
        ? reinterpret_cast<const uint32_t*>(blob + h.rangeBasesOffset) : nullptr;   /* [SPLIT65536] */
    view.jointCount = h.joints;
    view.jointOffsets = h.joints
        ? reinterpret_cast<const uint32_t*>(blob + h.jointOffsetsOffset) : nullptr;
    view.jointNameBytes = h.jointNameBytes
        ? reinterpret_cast<const char*>(blob + h.jointNamesOffset) : nullptr;
    view.invBind = h.invFloats
        ? reinterpret_cast<const float*>(blob + h.invBindOffset) : nullptr;
    view.invFloatCount = h.invFloats;
    view.altInvBind = h.altFloats
        ? reinterpret_cast<const float*>(blob + h.altInvBindOffset) : nullptr;
    view.altFloatCount = h.altFloats;
    // R7.1: the generated band, when the worker packed it.
    view.bandRigVerts = (h.bandRigVerts && h.bandRigVertsOffset)
        ? reinterpret_cast<const SkinnedPBRVertex*>(blob + h.bandRigVertsOffset) : nullptr;
    view.bandRigVertCount = h.bandRigVerts;
    view.bandIndices = (h.bandIndices && h.bandIndicesOffset)
        ? reinterpret_cast<const uint16_t*>(blob + h.bandIndicesOffset) : nullptr;
    view.bandIndexCount = h.bandIndices;
    view.bandRanges = (h.bandRanges && h.bandRangesOffset)
        ? reinterpret_cast<const MeshBuffersRange_C*>(blob + h.bandRangesOffset) : nullptr;
    view.bandRangeCount = h.bandRanges;
    // R7.1 tier 2: present only in blobs packed with OPENGIRL_GENLOD_FRAC2 armed.
    view.band2RigVerts = (h.band2RigVerts && h.band2RigVertsOffset)
        ? reinterpret_cast<const SkinnedPBRVertex*>(blob + h.band2RigVertsOffset) : nullptr;
    view.band2RigVertCount = h.band2RigVerts;
    view.band2Indices = (h.band2Indices && h.band2IndicesOffset)
        ? reinterpret_cast<const uint16_t*>(blob + h.band2IndicesOffset) : nullptr;
    view.band2IndexCount = h.band2Indices;
    view.band2Ranges = (h.band2Ranges && h.band2RangesOffset)
        ? reinterpret_cast<const MeshBuffersRange_C*>(blob + h.band2RangesOffset) : nullptr;
    view.band2RangeCount = h.band2Ranges;
    // [R3] ladder provenance
    view.ladderHash = h.ladderHash;
    view.ladderSlackM = h.ladderSlackM;
    view.curvePpm0 = h.curvePpm0; view.curvePpmStep = h.curvePpmStep;
    view.curvePoints = (h.curvePoints <= kLadderLaneCurveMax) ? h.curvePoints : 0;
    view.ladderLevel[0] = h.ladderLevel[0]; view.ladderLevel[1] = h.ladderLevel[1];
    view.ladderK = h.ladderK;
    for (int k = 0; k < 3; ++k) { view.lanePrefixV[k] = h.lanePrefixV[k]; view.laneIndexCount[k] = h.laneIndexCount[k]; }
    view.laneCurve = reinterpret_cast<const uint16_t*>(blob + offsetof(MeshCreateBlobHeader, laneCurve));
    view.ladderCacheKey = h.ladderCacheKey;
    std::memcpy(view.laneDCert, h.laneDCert, sizeof(view.laneDCert));
    std::memcpy(view.laneEpsColor, h.laneEpsColor, sizeof(view.laneEpsColor));
}

bool verifyMeshCreateAudit(const uint8_t* blob,
                           const MeshCreateBlobHeader& h,
                           int32_t validation) {
    if (!meshCreateAuditEnabled()) return true;
    if (h.auditId == 0) return false;
    const bool unique = noteUniqueMeshCreateAuditId(h.auditId);
    MeshCreateHash128 actual;
    hashMeshCreateBlobLogical(h, blob, actual);
    if (actual.lo != h.auditHashLo || actual.hi != h.auditHashHi) {
        if (unique)
            g_meshCreateAsyncStats.hashMismatchUnique.fetch_add(
                1, std::memory_order_relaxed);
        return false;
    }
    if (unique) {
        if (validation == MESH_CREATE_BLOB_VALID)
            g_meshCreateAsyncStats.validatedOkUnique.fetch_add(
                1, std::memory_order_relaxed);
        else
            g_meshCreateAsyncStats.validatedFailUnique.fetch_add(
                1, std::memory_order_relaxed);
    }
    return true;
}

bool meshCreateMul(uint32_t count, size_t elementBytes, size_t& out) {
    if (elementBytes != 0 && static_cast<size_t>(count) >
        std::numeric_limits<size_t>::max() / elementBytes) return false;
    out = static_cast<size_t>(count) * elementBytes;
    return true;
}

bool meshCreateAlignAndAdd(size_t bytes, size_t& total, uint32_t& offset) {
    if (bytes == 0) { offset = 0; return true; }
    if (total > std::numeric_limits<size_t>::max() - 7u) return false;
    const size_t aligned = (total + 7u) & ~size_t(7u);
    if (aligned > std::numeric_limits<uint32_t>::max() ||
        bytes > std::numeric_limits<uint32_t>::max() - aligned) return false;
    offset = static_cast<uint32_t>(aligned);
    total = aligned + bytes;
    return true;
}

struct MeshCreateRange { uint64_t begin; uint64_t end; };

bool meshCreateValidateSection(uint32_t offset, size_t bytes, uint32_t total,
                               std::vector<MeshCreateRange>& sections) {
    if (bytes == 0) return offset == 0;
    if ((offset & 7u) != 0 || offset < sizeof(MeshCreateBlobHeader)) return false;
    if (offset > total || bytes > static_cast<size_t>(total - offset)) return false;
    sections.push_back(MeshCreateRange{offset, static_cast<uint64_t>(offset) + bytes});
    return true;
}

int32_t validateMeshCreateBlobStructure(const uint8_t* blob, uint32_t len,
                                        uint32_t* outReason) {
    if (outReason) *outReason = 13u;
    if (!blob || len < sizeof(MeshCreateBlobHeader)) return MESH_CREATE_BLOB_CORRUPT;
    MeshCreateBlobHeader h{};
    std::memcpy(&h, blob, sizeof(h));
    constexpr uint32_t knownFlags = MESH_CREATE_BLOB_RIGGED |
        MESH_CREATE_BLOB_HAS_INV_BIND | MESH_CREATE_BLOB_HAS_ALT | MESH_CREATE_BLOB_RIG_GPU;
    if (h.magic != MESH_CREATE_BLOB_MAGIC || h.version != MESH_CREATE_BLOB_VERSION ||
        h.headerBytes != sizeof(MeshCreateBlobHeader) || h.totalBytes != len ||
        (h.flags & ~knownFlags) != 0) return MESH_CREATE_BLOB_CORRUPT;

    const bool rigged = (h.flags & MESH_CREATE_BLOB_RIGGED) != 0;
    const bool hasInv = (h.flags & MESH_CREATE_BLOB_HAS_INV_BIND) != 0;
    const bool hasAlt = (h.flags & MESH_CREATE_BLOB_HAS_ALT) != 0;
    if (h.reason != 0) {
        if (h.reason < 10u || h.reason > 13u) return MESH_CREATE_BLOB_CORRUPT;
        const bool countsZero = h.rigVerts == 0 && h.staticVerts == 0 &&
            h.indices == 0 && h.ranges == 0 && h.joints == 0 &&
            h.invFloats == 0 && h.altFloats == 0 && h.jointNameBytes == 0 && h.rangeBases == 0;
        const bool offsetsZero = h.rigVertsOffset == 0 && h.staticVertsOffset == 0 &&
            h.indicesOffset == 0 && h.rangesOffset == 0 && h.jointOffsetsOffset == 0 &&
            h.jointNamesOffset == 0 && h.invBindOffset == 0 && h.altInvBindOffset == 0 &&
            h.rangeBasesOffset == 0;
        if (!countsZero || !offsetsZero || h.flags != 0 || len != sizeof(h))
            return MESH_CREATE_BLOB_CORRUPT;
        if (outReason) *outReason = h.reason;
        return MESH_CREATE_BLOB_FAILURE;
    }

    if ((rigged && (h.rigVerts == 0 || h.staticVerts != 0)) ||
        (!rigged && (h.staticVerts == 0 || h.rigVerts != 0)) ||
        h.indices == 0 || h.ranges == 0) return MESH_CREATE_BLOB_CORRUPT;
    if (!rigged && (h.flags & MESH_CREATE_BLOB_RIG_GPU)) return MESH_CREATE_BLOB_CORRUPT;
    if (!rigged && (hasInv || hasAlt || h.joints != 0 || h.invFloats != 0 ||
                    h.altFloats != 0 || h.jointNameBytes != 0))
        return MESH_CREATE_BLOB_CORRUPT;
    if (hasAlt && !hasInv) return MESH_CREATE_BLOB_CORRUPT;
    if ((hasInv && (h.joints == 0 || h.joints > UINT32_MAX / 16u ||
                    h.invFloats != h.joints * 16u)) ||
        (!hasInv && (h.joints != 0 || h.invFloats != 0 || h.jointNameBytes != 0)) ||
        (hasAlt && h.altFloats != h.joints * 16u) || (!hasAlt && h.altFloats != 0))
        return MESH_CREATE_BLOB_CORRUPT;
    if (h.rangeBases != 0 && h.rangeBases != h.ranges) return MESH_CREATE_BLOB_CORRUPT;   /* [SPLIT65536] */

    size_t rigBytes = 0, staticBytes = 0, indexBytes = 0, rangeBytes = 0;
    size_t jointOffsetBytes = 0, invBytes = 0, altBytes = 0;
    const size_t baseBytes = static_cast<size_t>(h.rangeBases) * sizeof(uint32_t);
    const size_t rigRecord = (h.flags & MESH_CREATE_BLOB_RIG_GPU) ? skinnedGpuStride() : sizeof(SkinnedPBRVertex);
    if (!meshCreateMul(h.rigVerts, rigRecord, rigBytes) ||
        !meshCreateMul(h.staticVerts, sizeof(PBRVertex), staticBytes) ||
        !meshCreateMul(h.indices, sizeof(uint16_t), indexBytes) ||
        !meshCreateMul(h.ranges, sizeof(MeshBuffersRange_C), rangeBytes) ||
        !meshCreateMul(h.invFloats, sizeof(float), invBytes) ||
        !meshCreateMul(h.altFloats, sizeof(float), altBytes))
        return MESH_CREATE_BLOB_CORRUPT;
    if (h.joints != 0) {
        if (static_cast<size_t>(h.joints) + 1u >
            std::numeric_limits<size_t>::max() / sizeof(uint32_t))
            return MESH_CREATE_BLOB_CORRUPT;
        jointOffsetBytes = (static_cast<size_t>(h.joints) + 1u) * sizeof(uint32_t);
    }

    std::vector<MeshCreateRange> sections;
    sections.reserve(8);
    if (!meshCreateValidateSection(h.rigVertsOffset, rigBytes, len, sections) ||
        !meshCreateValidateSection(h.staticVertsOffset, staticBytes, len, sections) ||
        !meshCreateValidateSection(h.indicesOffset, indexBytes, len, sections) ||
        !meshCreateValidateSection(h.rangesOffset, rangeBytes, len, sections) ||
        !meshCreateValidateSection(h.jointOffsetsOffset, jointOffsetBytes, len, sections) ||
        !meshCreateValidateSection(h.jointNamesOffset, h.jointNameBytes, len, sections) ||
        !meshCreateValidateSection(h.invBindOffset, invBytes, len, sections) ||
        !meshCreateValidateSection(h.altInvBindOffset, altBytes, len, sections) ||
        !meshCreateValidateSection(h.rangeBasesOffset, baseBytes, len, sections))
        return MESH_CREATE_BLOB_CORRUPT;
    if (h.rangeBases) {   /* [SPLIT65536] bases start at 0, never decrease (face order), and every face's base + its largest
                           * index stays inside the vertex array (a split blob only: ~71 meshes at TestVenue, one index pass each) */
        const uint32_t nVerts = rigged ? h.rigVerts : h.staticVerts;
        uint32_t prev = 0;
        for (uint32_t i = 0; i < h.rangeBases; ++i) {
            uint32_t b = 0;
            std::memcpy(&b, blob + h.rangeBasesOffset + static_cast<size_t>(i) * sizeof(b), sizeof(b));
            if ((i == 0 && b != 0) || b < prev || b >= nVerts) return MESH_CREATE_BLOB_CORRUPT;
            MeshBuffersRange_C rg{};
            std::memcpy(&rg, blob + h.rangesOffset + static_cast<size_t>(i) * sizeof(rg), sizeof(rg));
            if (rg.start_index < 0 || rg.index_count < 0 ||
                static_cast<uint64_t>(rg.start_index) + static_cast<uint64_t>(rg.index_count) > h.indices)
                return MESH_CREATE_BLOB_CORRUPT;
            uint32_t mx = 0;
            for (int32_t k = 0; k < rg.index_count; ++k) {
                uint16_t ix = 0;
                std::memcpy(&ix, blob + h.indicesOffset + (static_cast<size_t>(rg.start_index) + k) * sizeof(ix), sizeof(ix));
                mx = ix > mx ? ix : mx;
            }
            if (rg.index_count > 0 && static_cast<uint64_t>(b) + mx >= nVerts) return MESH_CREATE_BLOB_CORRUPT;
            prev = b;
        }
    }
    std::sort(sections.begin(), sections.end(),
              [](const MeshCreateRange& a, const MeshCreateRange& b) {
                  return a.begin < b.begin;
              });
    for (size_t i = 1; i < sections.size(); ++i)
        if (sections[i].begin < sections[i - 1u].end) return MESH_CREATE_BLOB_CORRUPT;

    if (h.joints) {
        auto readJointOffset = [&](uint32_t i) {
            uint32_t value = 0;
            std::memcpy(&value, blob + h.jointOffsetsOffset +
                        static_cast<size_t>(i) * sizeof(value), sizeof(value));
            return value;
        };
        if (readJointOffset(0) != 0 || readJointOffset(h.joints) != h.jointNameBytes)
            return MESH_CREATE_BLOB_CORRUPT;
        uint32_t begin = 0;
        for (uint32_t i = 0; i < h.joints; ++i) {
            const uint32_t end = readJointOffset(i + 1u);
            if (begin > end || end > h.jointNameBytes) return MESH_CREATE_BLOB_CORRUPT;
            if (end != begin &&
                std::memchr(blob + h.jointNamesOffset + begin, 0, end - begin))
                return MESH_CREATE_BLOB_CORRUPT;
            begin = end;
        }
    }
    if (outReason) *outReason = 0;
    return MESH_CREATE_BLOB_VALID;
}

} // namespace

/* ============================ R7.4 boundary seam weld ============================
 * Merges position-coincident boundary vertex PAIRS whose attributes are IDENTICAL. Rationale and every
 * measurement behind it are in the commit; the short version:
 *   - ~74% of real-avatar boundary EDGES are position-coincident duplicates created by the decoder not
 *     welding across submesh boundaries, and every boundary vertex is frozen by the never-remove rule;
 *   - BUT 80% of those pairs are UV SEAMS (texCoord differs), so welding them would corrupt texturing
 *     while leaving geometry untouched -- invisible to area/volume. Only attribute-identical pairs are
 *     eligible here;
 *   - the accepted set is then validated and bisected so it cannot INCREASE the non-manifold edge count.
 * Measured: reduction 62.7% -> 57.0% kept, topology preserved, operator self-check clean.
 * Runs in the DECODE WORKER, so it is off the render thread. Opt out with OPENGIRL_MESH_SEAMWELD=0. */
static bool r71_seamweld_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_MESH_SEAMWELD");
        return !(e && e[0] == '0' && e[1] == '\0');   /* default ON; explicit "0" disables */
    }();
    return on;
}

static int64_t mc_nonManifoldEdges(const std::vector<uint16_t>& idx) {
    std::map<std::pair<int32_t, int32_t>, int> mult;
    for (size_t t = 0; t + 2 < idx.size(); t += 3) {
        int32_t a = idx[t], b = idx[t + 1], c = idx[t + 2];
        auto addE = [&](int32_t x, int32_t y) { if (x == y) return; if (x > y) std::swap(x, y); ++mult[{x, y}]; };
        addE(a, b); addE(b, c); addE(a, c);
    }
    int64_t nm = 0;
    for (const auto& kv : mult) if (kv.second > 2) ++nm;
    return nm;
}

static void mc_applyWeld(std::vector<SkinnedPBRVertex>& verts, std::vector<uint16_t>& idx,
                         const std::vector<std::pair<int32_t, int32_t>>& pairs) {
    if (pairs.empty()) return;
    std::vector<int32_t> parent(verts.size());
    for (size_t i = 0; i < parent.size(); ++i) parent[i] = (int32_t)i;
    std::function<int32_t(int32_t)> find = [&](int32_t x) {
        while (parent[x] != x) { parent[x] = parent[parent[x]]; x = parent[x]; }
        return x;
    };
    for (const auto& pr : pairs) {
        const int32_t ra = find(pr.first), rb = find(pr.second);
        if (ra != rb) parent[rb] = ra;
    }
    std::vector<int32_t> remap(verts.size());
    std::vector<SkinnedPBRVertex> nv;
    std::map<int32_t, int32_t> rootToNew;
    for (size_t i = 0; i < verts.size(); ++i) {
        const int32_t r = find((int32_t)i);
        auto it = rootToNew.find(r);
        if (it == rootToNew.end()) { const int32_t n = (int32_t)nv.size(); rootToNew[r] = n; remap[i] = n; nv.push_back(verts[i]); }
        else remap[i] = it->second;
    }
    for (auto& ix : idx) ix = (uint16_t)remap[ix];
    verts.swap(nv);
}

static std::vector<std::pair<int32_t, int32_t>>
mc_filterSafeWeld(const std::vector<SkinnedPBRVertex>& baseV, const std::vector<uint16_t>& baseI,
                  const std::vector<std::pair<int32_t, int32_t>>& cand, int64_t nmBase,
                  const std::vector<std::pair<int32_t, int32_t>>& already) {
    if (cand.empty()) return {};
    std::vector<std::pair<int32_t, int32_t>> trial = already;
    trial.insert(trial.end(), cand.begin(), cand.end());
    std::vector<SkinnedPBRVertex> tv = baseV;
    std::vector<uint16_t> ti = baseI;
    mc_applyWeld(tv, ti, trial);
    if (mc_nonManifoldEdges(ti) <= nmBase) return cand;
    if (cand.size() == 1) return {};
    const size_t half = cand.size() / 2;
    std::vector<std::pair<int32_t, int32_t>> lo(cand.begin(), cand.begin() + half);
    std::vector<std::pair<int32_t, int32_t>> hi(cand.begin() + half, cand.end());
    auto a = mc_filterSafeWeld(baseV, baseI, lo, nmBase, already);
    std::vector<std::pair<int32_t, int32_t>> withA = already;
    withA.insert(withA.end(), a.begin(), a.end());
    auto b = mc_filterSafeWeld(baseV, baseI, hi, nmBase, withA);
    a.insert(a.end(), b.begin(), b.end());
    return a;
}

static int64_t weld_attribute_identical_boundary_seams(CpuMesh& mesh) {
    if (!mesh.isRigged || mesh.rigVerts.size() < 4 || mesh.idx.size() < 3) return 0;
    std::vector<SkinnedPBRVertex>& V = mesh.rigVerts;
    std::vector<uint16_t>& I = mesh.idx;

    std::map<std::pair<int32_t, int32_t>, int> mult;
    for (size_t t = 0; t + 2 < I.size(); t += 3) {
        int32_t a = I[t], b = I[t + 1], c = I[t + 2];
        auto addE = [&](int32_t x, int32_t y) { if (x == y) return; if (x > y) std::swap(x, y); ++mult[{x, y}]; };
        addE(a, b); addE(b, c); addE(a, c);
    }
    std::set<int32_t> bnd;
    std::map<int32_t, std::vector<int32_t>> bnb;
    for (const auto& kv : mult) {
        if (kv.second != 1) continue;
        bnd.insert(kv.first.first); bnd.insert(kv.first.second);
        bnb[kv.first.first].push_back(kv.first.second);
        bnb[kv.first.second].push_back(kv.first.first);
    }
    if (bnd.empty()) return 0;

    std::map<std::tuple<uint32_t, uint32_t, uint32_t>, std::vector<int32_t>> byPos;
    for (size_t i = 0; i < V.size(); ++i) {
        uint32_t bx, by, bz;
        std::memcpy(&bx, &V[i].pos[0], 4);
        std::memcpy(&by, &V[i].pos[1], 4);
        std::memcpy(&bz, &V[i].pos[2], 4);
        byPos[std::make_tuple(bx, by, bz)].push_back((int32_t)i);
    }
    std::map<std::tuple<uint32_t, uint32_t, uint32_t>, int32_t> posIdOf;
    std::vector<int32_t> pid(V.size(), -1);
    for (const auto& kv : byPos) {
        const int32_t id = (int32_t)posIdOf.size();
        posIdOf[kv.first] = id;
        for (int32_t i : kv.second) pid[i] = id;
    }

    std::vector<std::pair<int32_t, int32_t>> cand;
    for (const auto& kv : byPos) {
        std::vector<int32_t> bm;
        for (int32_t i : kv.second) if (bnd.count(i)) bm.push_back(i);
        if (bm.size() != 2) continue;
        const int32_t u = bm[0], w = bm[1];
        const auto& nu = bnb[u];
        const auto& nw = bnb[w];
        if (nu.size() != 2 || nw.size() != 2) continue;
        std::set<int32_t> pu, pw;
        for (int32_t x : nu) pu.insert(pid[x]);
        for (int32_t x : nw) pw.insert(pid[x]);
        if (pu != pw) continue;
        /* ATTRIBUTES MUST BE IDENTICAL -- this is the gate that keeps the weld fidelity-neutral. */
        bool same = true;
        for (int k = 0; k < 2 && same; ++k) if (std::fabs(V[u].texCoord[k] - V[w].texCoord[k]) > 1e-5f) same = false;
        for (int k = 0; k < 3 && same; ++k) if (std::fabs(V[u].normal[k] - V[w].normal[k]) > 1e-3f) same = false;
        for (int k = 0; k < 4 && same; ++k) {
            if (V[u].jointIndices[k] != V[w].jointIndices[k]) same = false;
            if (std::fabs(V[u].jointWeights[k] - V[w].jointWeights[k]) > 1e-3f) same = false;
        }
        if (!same) continue;
        cand.push_back({ u, w });
    }
    if (cand.empty()) return 0;

    const int64_t nmBase = mc_nonManifoldEdges(I);
    std::vector<std::pair<int32_t, int32_t>> accepted =
        mc_filterSafeWeld(V, I, cand, nmBase, std::vector<std::pair<int32_t, int32_t>>());
    if (accepted.empty()) return 0;
    mc_applyWeld(V, I, accepted);
    return (int64_t)accepted.size();
}

/* [residency review 9.1 -> R3] numbering identity of a main slot / an occlusion filter (see mesh_decode.h). */
uint64_t mesh_numbering_hash(const uint16_t* idx, size_t n, size_t nv) {
    uint64_t h = 1469598103934665603ull;
    auto mix = [&](uint64_t x) { h ^= x; h *= 1099511628211ull; };
    mix((uint64_t)nv); mix((uint64_t)n);
    if (idx) for (size_t k = 0; k < n; ++k) mix((uint64_t)idx[k]);
    return h ? h : 1ull;
}
/* DEFAULT ON; OPENGIRL_OCCL_NUMBERING=0 = no numbering check at the draw and no ladder-numbered filter (the
 * pre-fix behaviour, counted: drawMisnumbered), so a before/after runs from one binary. */
bool occl_numbering_fix_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_OCCL_NUMBERING");
        if (!e) return true;
        return !(e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

uint8_t* pack_cpu_mesh_blob(const CpuMesh& mesh, uint32_t reason,
                            uint32_t* out_len, const LadderLanesPack* lanes) noexcept {
    if (out_len) *out_len = 0;
    try {
        static_assert(std::is_trivially_copyable_v<SkinnedPBRVertex>);
        static_assert(std::is_trivially_copyable_v<PBRVertex>);
        static_assert(std::is_trivially_copyable_v<MeshBuffersRange_C>);
        if (reason != 0 && (reason < 10u || reason > 13u)) return nullptr;
        MeshCreatePackView view{};
        if (reason == 0 && !meshCreateView(mesh, view)) return nullptr;
        MeshCreateBlobHeader h{};
        std::vector<SkinnedPBRVertex> bandVerts;
        std::vector<uint16_t> bandIdx;
        std::vector<int32_t> bandStarts, bandCounts;
        std::vector<MeshBuffersRange_C> bandRangePOD;
        // R7.1 tier 2 scratch: only ever filled when OPENGIRL_GENLOD_FRAC2 armed tier 2.
        std::vector<SkinnedPBRVertex> band2Verts;
        std::vector<uint16_t> band2Idx;
        std::vector<int32_t> band2Starts, band2Counts;
        std::vector<MeshBuffersRange_C> band2RangePOD;
        h.magic = MESH_CREATE_BLOB_MAGIC;
        h.version = MESH_CREATE_BLOB_VERSION;
        h.headerBytes = static_cast<uint16_t>(sizeof(h));
        h.reason = reason;
        size_t total = sizeof(h);
        std::vector<uint32_t> jointOffsets;
        std::vector<char> jointNames;
        if (reason == 0) {
            if ((view.isRigged && (view.rigVertCount == 0 || view.staticVertCount != 0)) ||
                (!view.isRigged && (view.staticVertCount == 0 || view.rigVertCount != 0)) ||
                view.indexCount == 0 || view.rangeCount == 0) return nullptr;
            h.flags = view.isRigged ? MESH_CREATE_BLOB_RIGGED : 0u;
            // VQUANT: quantise here, once, on the decode worker; the render thread then
            // uploads packed records with a plain memcpy (44 B/vertex, not 84).
            if (view.isRigged && skinPrepackOffThread()) h.flags |= MESH_CREATE_BLOB_RIG_GPU;
            if (view.invFloatCount) h.flags |= MESH_CREATE_BLOB_HAS_INV_BIND;
            if (view.altFloatCount) h.flags |= MESH_CREATE_BLOB_HAS_ALT;
            h.rigVerts = view.rigVertCount;
            h.staticVerts = view.staticVertCount;
            h.indices = view.indexCount;
            h.ranges = view.rangeCount;
            h.rangeBases = view.rangeBases ? view.rangeCount : 0u;   /* [SPLIT65536] 0 for every unsplit mesh */
            h.joints = view.jointCount;
            h.invFloats = view.invFloatCount;
            h.altFloats = view.altFloatCount;
            if (view.jointCount) jointOffsets.push_back(0);
            for (uint32_t i = 0; i < view.jointCount; ++i) {
                const std::string& name = (*view.legacyJointNames)[i];
                if (std::memchr(name.data(), 0, name.size()) ||
                    name.size() > std::numeric_limits<uint32_t>::max() - jointNames.size())
                    return nullptr;
                jointNames.insert(jointNames.end(), name.begin(), name.end());
                jointOffsets.push_back(static_cast<uint32_t>(jointNames.size()));
            }
            h.jointNameBytes = static_cast<uint32_t>(jointNames.size());
            /* [R3] ladder lanes: index lists only (identity over the main VB), in the two band sections. */
            if (lanes && lanes->ladderHash != 0 && view.isRigged) {
                h.ladderHash = lanes->ladderHash;
                h.ladderSlackM = lanes->slackM;
                h.ladderK = lanes->nLevels;
                h.curvePpm0 = lanes->curvePpm0; h.curvePpmStep = lanes->curvePpmStep; h.curvePoints = lanes->curvePoints;
                for (int k = 0; k < 2; ++k) {
                    h.ladderLevel[k] = lanes->level[k];
                    std::memcpy(h.laneCurve[k], lanes->curve[k], sizeof(h.laneCurve[k]));
                }
                for (int k = 0; k < 3; ++k) { h.lanePrefixV[k] = lanes->prefixV[k]; h.laneIndexCount[k] = lanes->indexCount[k]; }
                h.ladderCacheKey = lanes->cacheKey;
                std::memcpy(h.laneDCert, lanes->dCert, sizeof(h.laneDCert));
                std::memcpy(h.laneEpsColor, lanes->epsColor, sizeof(h.laneEpsColor));
                bandIdx = lanes->idx[0];  bandRangePOD = lanes->ranges[0];
                band2Idx = lanes->idx[1]; band2RangePOD = lanes->ranges[1];
                h.bandIndices = (uint32_t)bandIdx.size();   h.bandRanges = (uint32_t)bandRangePOD.size();
                h.band2Indices = (uint32_t)band2Idx.size(); h.band2Ranges = (uint32_t)band2RangePOD.size();
            } else if (lanes && lanes->ladderHash == 0 && lanes->cacheKey != 0) {   /* [STATIC] either class */
                h.ladderCacheKey = lanes->cacheKey;   /* [M10] HIGH with a ladder build pending: every other ladder field 0 */
            }
            /* [R2 2026-09-22] DECODE-TIME BANDS DELETED (residency design s1.1 / s8 R2). This block used to build
             * band 1 and band 2 here, inside the decode permit and BEFORE the mesh existed: ~124 ms mean per band,
             * and on the TestVenue replay the branch held 394 resident meshes at f502 against master's 4,994. The mesh is
             * now created as HIGH, exactly as the decimator-off build creates it; its ladder is built afterwards on the
             * background pool (ladder_pool.cpp, queued from mesh_create_decode_to_blob_impl) and cached on disk. The
             * blob keeps its band fields, always zero, so the format and every reader are unchanged. */
            size_t bytes = 0;
            const size_t rigRecord = (h.flags & MESH_CREATE_BLOB_RIG_GPU) ? skinnedGpuStride() : sizeof(SkinnedPBRVertex);
            if (!meshCreateMul(h.rigVerts, rigRecord, bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.rigVertsOffset) ||
                !meshCreateMul(h.staticVerts, sizeof(PBRVertex), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.staticVertsOffset) ||
                !meshCreateMul(h.indices, sizeof(uint16_t), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.indicesOffset) ||
                !meshCreateMul(h.ranges, sizeof(MeshBuffersRange_C), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.rangesOffset) ||
                !meshCreateAlignAndAdd(jointOffsets.size() * sizeof(uint32_t), total,
                                       h.jointOffsetsOffset) ||
                !meshCreateAlignAndAdd(jointNames.size(), total, h.jointNamesOffset) ||
                !meshCreateMul(h.invFloats, sizeof(float), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.invBindOffset) ||
                !meshCreateMul(h.altFloats, sizeof(float), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.altInvBindOffset) ||
                !meshCreateMul(h.bandRigVerts, sizeof(SkinnedPBRVertex), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.bandRigVertsOffset) ||
                !meshCreateMul(h.bandIndices, sizeof(uint16_t), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.bandIndicesOffset) ||
                !meshCreateMul(h.bandRanges, sizeof(MeshBuffersRange_C), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.bandRangesOffset) ||
                // R7.1 tier 2 (all six are 0/absent unless OPENGIRL_GENLOD_FRAC2 armed it):
                // every 0-count entry below is offset=0 / total-unchanged.
                !meshCreateMul(h.band2RigVerts, sizeof(SkinnedPBRVertex), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.band2RigVertsOffset) ||
                !meshCreateMul(h.band2Indices, sizeof(uint16_t), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.band2IndicesOffset) ||
                !meshCreateMul(h.band2Ranges, sizeof(MeshBuffersRange_C), bytes) ||
                !meshCreateAlignAndAdd(bytes, total, h.band2RangesOffset) ||
                !meshCreateMul(h.rangeBases, sizeof(uint32_t), bytes) ||   /* [SPLIT65536] last: 0 bytes when unsplit */
                !meshCreateAlignAndAdd(bytes, total, h.rangeBasesOffset)) return nullptr;
        }
        if (total > std::numeric_limits<uint32_t>::max()) return nullptr;
        h.totalBytes = static_cast<uint32_t>(total);
        if (meshCreateAuditEnabled()) h.auditId = nextMeshCreateAuditId();
        uint8_t* blob = new (std::nothrow) uint8_t[total];
        if (!blob) return nullptr;
        std::memset(blob, 0, total);
        std::memcpy(blob, &h, sizeof(h));
        auto copy = [&](uint32_t offset, const void* data, size_t bytes) {
            if (bytes) std::memcpy(blob + offset, data, bytes);
        };
        if (reason == 0) {
            if (h.flags & MESH_CREATE_BLOB_RIG_GPU) {
                if (view.rigGpu) copy(h.rigVertsOffset, view.rigGpu, static_cast<size_t>(h.rigVerts) * skinnedGpuStride());
                else if (h.rigVerts) packSkinnedVerticesForGpu(view.rigVerts, h.rigVerts, blob + h.rigVertsOffset);
            } else {
                copy(h.rigVertsOffset, view.rigVerts,
                     static_cast<size_t>(h.rigVerts) * sizeof(SkinnedPBRVertex));
            }
            copy(h.staticVertsOffset, view.staticVerts,
                 static_cast<size_t>(h.staticVerts) * sizeof(PBRVertex));
            copy(h.indicesOffset, view.indices,
                 static_cast<size_t>(h.indices) * sizeof(uint16_t));
            copy(h.rangesOffset, view.ranges,
                 static_cast<size_t>(h.ranges) * sizeof(MeshBuffersRange_C));
            copy(h.jointOffsetsOffset, jointOffsets.data(),
                 jointOffsets.size() * sizeof(uint32_t));
            copy(h.jointNamesOffset, jointNames.data(), jointNames.size());
            copy(h.invBindOffset, view.invBind,
                 static_cast<size_t>(h.invFloats) * sizeof(float));
            copy(h.altInvBindOffset, view.altInvBind,
                 static_cast<size_t>(h.altFloats) * sizeof(float));
            copy(h.bandRigVertsOffset, bandVerts.data(),
                 static_cast<size_t>(bandVerts.size()) * sizeof(SkinnedPBRVertex));
            copy(h.bandIndicesOffset, bandIdx.data(),
                 static_cast<size_t>(bandIdx.size()) * sizeof(uint16_t));
            copy(h.bandRangesOffset, bandRangePOD.data(),
                 static_cast<size_t>(bandRangePOD.size()) * sizeof(MeshBuffersRange_C));
            // R7.1 tier 2: empty vectors => 0 bytes => no-op on the shipped default.
            copy(h.band2RigVertsOffset, band2Verts.data(),
                 static_cast<size_t>(band2Verts.size()) * sizeof(SkinnedPBRVertex));
            copy(h.band2IndicesOffset, band2Idx.data(),
                 static_cast<size_t>(band2Idx.size()) * sizeof(uint16_t));
            copy(h.band2RangesOffset, band2RangePOD.data(),
                 static_cast<size_t>(band2RangePOD.size()) * sizeof(MeshBuffersRange_C));
            copy(h.rangeBasesOffset, view.rangeBases,
                 static_cast<size_t>(h.rangeBases) * sizeof(uint32_t));
        }
        if (h.auditId != 0) {
            MeshCreateHash128 hash;
            hashMeshCreateBlobLogical(h, blob, hash);
            h.auditHashLo = hash.lo;
            h.auditHashHi = hash.hi;
            std::memcpy(blob, &h, sizeof(h));
        }
        if (out_len) *out_len = h.totalBytes;
        return blob;
    } catch (...) { return nullptr; }
}

int32_t validate_mesh_create_blob_structure_impl(const uint8_t* blob, uint32_t len,
                                                 uint32_t* out_reason) noexcept {
    try { return validateMeshCreateBlobStructure(blob, len, out_reason); }
    catch (...) {
        if (out_reason) *out_reason = 13u;
        return MESH_CREATE_BLOB_CORRUPT;
    }
}

/* One ladder level -> (index list, face ranges relative to it); every index < prefixV, every range inside. [M10] shared
 * by the create path and the hot attach worker. */
static bool ladder_level_out(const ladder::View& v, uint32_t L, std::vector<uint16_t>& idx, std::vector<MeshBuffersRange_C>& rg) {
    const ladder::Header& H = *v.hdr;
    if (L >= H.nLevels) return false;
    const uint32_t nF = H.nFaces;
    const ladder::LevelRec& R = v.levels[L];
    if (R.indexCount < 3 || (uint64_t)R.indexFirst + R.indexCount > (uint64_t)H.indicesTotal) return false;
    idx.assign(v.indices + R.indexFirst, v.indices + R.indexFirst + R.indexCount);
    for (uint16_t x : idx) if (x >= H.ladderVerts || x >= R.prefixV) return false;
    rg.resize(nF);
    for (uint32_t f = 0; f < nF; ++f) {
        const ladder::FaceRange& fr = v.faceRanges[(size_t)L * nF + f];
        const int64_t s = (int64_t)fr.first - (int64_t)R.indexFirst;
        if (fr.count < 0 || (fr.count > 0 && (s < 0 || s + fr.count > (int64_t)R.indexCount))) return false;
        rg[f].start_index = (int32_t)(fr.count ? s : 0);
        rg[f].index_count = fr.count;
    }
    return true;
}

/* The lane choice of a ladder (everything in LadderLanesPack but the index lists and the cache key). [M10] shared by
 * the create path (ladder_mesh_from_blob) and the hot attach worker, so a hot-attached mesh holds exactly the lanes a
 * later session's create would give it. */
void ladder_lanes_from_view(const ladder::View& v, LadderLanesPack& lanes) {
    const ladder::Header& H = *v.hdr;
    const SkinnedPBRVertex* LV = v.vertsF32();
    const uint32_t K = H.nLevels;
    /* [SELECTOR 09-23] lanes: the COARSEST level and a MIDDLE one, each with its visible-pixel cost curve. Which lane is
     * drawn is decided per frame by the budget selector (draw_builder), never here. No curves = no lanes: a level that
     * cannot be costed is never drawn (kCostUnknown = HIGH). OPENGIRL_LADDER_TIER=-1 = OFF (level 0 only). */
    lanes = LadderLanesPack{};
    lanes.ladderHash = H.ladderHash;
    lanes.nLevels = (uint8_t)K;
    lanes.prefixV[0] = v.levels[0].prefixV; lanes.indexCount[0] = v.levels[0].indexCount;
    /* [CURVEV 10-10] cached curves count only at today's producer (ladder_pool::curves_usable), never by cache history */
    const bool haveCurves = ladder_pool::curves_usable(H) && v.costCurve && H.curvePoints > 0 && H.curvePoints <= kLadderLaneCurveMax &&
                            H.curvePpm0 > 0.0f && H.curvePpmStep > 1.0f;
    /* [M6 lane M 10-02] lanes no longer need cost curves: the atlas-pressure policy selects by each lane's GEOMETRIC
     * certificate (LevelRec::dCert per tier), carried here. Without curves the FAITHFUL budget selector simply never
     * picks a lane (kCostUnknown = HIGH), so a curve-less lane is drawn only under pressure, outside the near band. */
    if (ladder_pool::tier() >= 0 && K >= 2) {
        if (haveCurves) { lanes.curvePpm0 = H.curvePpm0; lanes.curvePpmStep = H.curvePpmStep; lanes.curvePoints = H.curvePoints; }
        /* [CHG2 lane M 10-07, Envy [f085d9] MEDIUM ruling (1)] TIER-AWARE LANES. The TestVenue desk analysis (lane-M_MEDIUM_WHY):
         * the fixed K-1 / (K-1)/2 lanes left 40 % of ladders with NO lane legal at LOSSY (levels are FAITHFUL- or
         * AGGRESSIVE-class), so user MEDIUM could not coarsen them at any distance. Now the medium slot holds the coarsest
         * level legal at LOSSY (the MEDIUM user tier) and the low slot the coarsest level legal at AGGRESSIVE (pressure /
         * user AGGRESSIVE), empty when it is the same level. No LOSSY-legal level: the medium slot takes the AGGRESSIVE one. */
        auto coarsestLegal = [&](int t) -> uint32_t {
            for (uint32_t L = K - 1; L >= 1; --L) if (std::isfinite(v.levels[L].dCert[t])) return L;
            return 0u;
        };
        const uint32_t lossyL = coarsestLegal(1), aggrL = coarsestLegal(2);
        const uint32_t want[2] = { lossyL ? lossyL : aggrL, (lossyL && aggrL && aggrL != lossyL) ? aggrL : 0u };
        for (int k = 0; k < 2; ++k) {
            const uint32_t L = want[k];
            if (L < 1 || (k == 1 && L == want[0])) continue;
            /* [R4 IB residency] validated here, uploaded LAZILY (ladder_residency_request_lane): no lane IB at create */
            { std::vector<uint16_t> ti; std::vector<MeshBuffersRange_C> tr; if (!ladder_level_out(v, L, ti, tr)) continue; }
            lanes.level[k] = (uint8_t)L;
            lanes.prefixV[1 + k] = v.levels[L].prefixV; lanes.indexCount[1 + k] = v.levels[L].indexCount;
            if (haveCurves) std::memcpy(lanes.curve[k], v.costCurve + (size_t)L * H.curvePoints, H.curvePoints * sizeof(uint16_t));
            for (int t = 0; t < 3; ++t) lanes.dCert[k][t] = v.levels[L].dCert[t];
            lanes.epsColor[k] = v.levels[L].epsColor;
            lanes.epsPosed[k] = v.levels[L].epsPosed;                     /* [CHG2] posed fidelity witness */
        }
    }
    /* d_eff slack: the mesh's own extent from the bind-space origin (rigged vertices are avatar-relative) plus 1 m
     * for the attach point's offset from that origin. Conservative: it can only make a finer level be drawn. */
    float r2 = 0.0f;
    for (uint32_t i = 0; i < H.ladderVerts; ++i)
        r2 = std::max(r2, LV[i].pos[0] * LV[i].pos[0] + LV[i].pos[1] * LV[i].pos[1] + LV[i].pos[2] * LV[i].pos[2]);
    lanes.slackM = std::sqrt(r2) + 1.0f;
    if (lanes.level[0] == 0 && lanes.level[1] == 0) lanes.curvePoints = 0;
}

/* [R3 2026-09-23] CREATE FROM THE LADDER (residency design s8 R3). On a ladder-cache hit the mesh is created as
 * the ladder's LEVEL 0 -- the same triangles as HIGH in the same order, renumbered into the ladder's vertex array
 * (exact-record welded, collapse-ordered) -- and two coarser levels travel as INDEX lists over that same array:
 *   lane 0 -> medium: the COARSEST level legal in the tier (finite dCert[tier]),
 *   lane 1 -> low:    the FINEST legal level coarser than 0, when it differs from lane 0.
 * The draw picks a lane only at or beyond its certified switch distance (draw_builder ladderPick). Everything is
 * validated here, on the decode worker: a view that fails any check leaves `high` untouched (created as HIGH).
 * Joint names / inverse binds are unchanged: survivors are verbatim source records. Returns false = create HIGH. */
static bool ladder_mesh_from_blob(const std::vector<uint8_t>& blob, CpuMesh& high, LadderLanesPack& lanes) {
    if (!high.rangeBase.empty()) return false;   /* [SPLIT65536] a split mesh has no ladder (on_create refuses > 65,535) */
    ladder::View v;
    if (!ladder::ladder_view(blob.data(), blob.size(), v, nullptr)) return false;
    const ladder::Header& H = *v.hdr;
    const SkinnedPBRVertex* LV = v.vertsF32();
    if (!LV || H.ladderVerts < 3 || H.ladderVerts > 65535u || H.nLevels < 1 ||
        H.nFaces != (uint32_t)high.ranges.size() || H.srcVerts != (uint32_t)high.rigVerts.size() ||
        H.srcIndices != (uint32_t)high.idx.size()) return false;
    std::vector<uint16_t> idx0; std::vector<MeshBuffersRange_C> rg0;
    if (!ladder_level_out(v, 0, idx0, rg0) || idx0.size() != high.idx.size()) return false;
    ladder_lanes_from_view(v, lanes);
    high.rigVerts.assign(LV, LV + H.ladderVerts);
    high.rigGpu.clear();   /* VQUANT: any pre-packed records describe the OLD numbering; the blob packs these */
    high.idx.swap(idx0);
    high.ranges.swap(rg0);
    return true;
}

uint8_t* mesh_create_decode_to_blob_impl(const uint8_t* asset, uint32_t len,
                                         uint32_t* out_len,
                                         int32_t* out_reason) noexcept {
    if (out_len) *out_len = 0;
    if (out_reason) *out_reason = 10;
    try {
        if (bandTimeEnabled() && asset && len) {
            uint64_t hh = 1469598103934665603ull;
            for (uint32_t i = 0; i < len; ++i) { hh ^= (uint64_t)asset[i]; hh *= 1099511628211ull; }
            t_bandAssetHash = hh ? hh : 1ull;
        }
        {
            const uint64_t dc = ++g_decodeCalls;
            if (bandTimeEnabled() && (dc % 256ull) == 0ull) {
                fprintf(stdout, "[MESH-DECODE] calls=%llu\n", (unsigned long long)dc);
                fflush(stdout);
            }
        }
        CpuMesh mesh;
        /* [SPLIT65536] a HIGH of more than 65,536 vertices ships split into runs (the blob carries the bases) */
        const bool ok = decode_asset_to_cpu(asset, len, LOD_FIRST_AVAILABLE | LOD_ALLOW_RUNS, -1, mesh);
        const uint32_t reason = ok ? 0u : static_cast<uint32_t>(
            g_cpuDecodeFailStage >= 10 && g_cpuDecodeFailStage <= 13
                ? g_cpuDecodeFailStage : 10);
        /* [R2 2026-09-22] The R7.4 seam weld no longer runs on the create path. It existed for the decode-time
         * bands (deleted above), and it renumbered HIGH while two consumers -- the occlusion filter (residency
         * review 9.1) and the creator-LOD swap -- decode the asset WITHOUT it, so a filter could be drawn against
         * a different numbering with the same index count. The ladder does its own exact-record weld (design
         * s1 step 1: ONE producer of the numbering), and R3 moves those consumers onto the ladder's numbering.
         * Until then HIGH is created in the asset's own numbering, exactly as master creates it.
         *
         * Background ladder: look the asset up in the ladder cache (default-ON); on a miss queue a build on the
         * LOWEST-priority pool. Either way this mesh is created as HIGH right now: decimation never gates arrival. */
        LadderLanesPack lanes;
        const LadderLanesPack* lanesP = nullptr;
        /* [STATIC lane M 10-07] the pool's class switch decides which meshes get here (static ON, rigged OFF: ladder_pool.h).
         * A static mesh is ALWAYS created HIGH with its key (the dormant path), never from the ladder's level 0: its lanes are
         * index lists remapped onto its own PBRVertex VB at the hot attach, so the HIGH draw stays master's. */
        if (ok && ladder_pool::class_on(mesh.isRigged)) {
            std::vector<uint8_t> hit;
            const bool wantLadder = ladder_pool::create_enabled();
            /* [DORMANT lane M 10-06] effTier 0: a hit is created as HIGH with its key (the M10 pending path, below) and
             * reported ready; the blob is not even read. The hot attach brings the ladder in once a pressure tier arms it. */
            const bool dormant = wantLadder && ladder_pool::hot_enabled() && (ladder_pool::dormant() || !mesh.isRigged);
            uint64_t key = 0;
            const bool hitOk = ladder_pool::on_create(asset, len, mesh, (wantLadder && !dormant && mesh.isRigged) ? &hit : nullptr, &key);
            if (hitOk && dormant && key != 0) {
                g_ladderDormantHits.fetch_add(1, std::memory_order_relaxed);
                lanes = LadderLanesPack{};
                lanes.cacheKey = key;
                lanesP = &lanes;
                ladder_pool::note_ready(key);
            } else if (hitOk && !hit.empty()) {
                g_ladderCreate[0].fetch_add(1, std::memory_order_relaxed);
                if (ladder_mesh_from_blob(hit, mesh, lanes)) {   /* [R3] level 0 + coarser lanes */
                    lanes.cacheKey = key;
                    lanesP = &lanes;
                    g_ladderCreate[1].fetch_add(1, std::memory_order_relaxed);
                } else {
                    g_ladderCreate[2].fetch_add(1, std::memory_order_relaxed);
                }
            } else if (!hitOk && key != 0 && wantLadder && ladder_pool::hot_enabled()) {
                /* [M10] a miss (build queued now or earlier this session): created as HIGH, and the key travels with
                 * it (ladderHash 0 + ladderCacheKey) so the finished ladder can be attached in place mid-session */
                lanes = LadderLanesPack{};
                lanes.cacheKey = key;
                lanesP = &lanes;
            }
        }
        uint32_t blobLen = 0;
        uint8_t* blob = pack_cpu_mesh_blob(mesh, reason, &blobLen, lanesP);
        if (!blob) {
            g_meshCreateAsyncStats.fallbackRaw.fetch_add(1, std::memory_order_relaxed);
            return nullptr;
        }
        if (ok)
            g_meshCreateAsyncStats.preparedOk.fetch_add(1, std::memory_order_relaxed);
        else
            g_meshCreateAsyncStats.preparedFail.fetch_add(1, std::memory_order_relaxed);
        g_meshCreateAsyncStats.blobBytes.fetch_add(blobLen, std::memory_order_relaxed);
        // Powered production sabotage: preserve the correct stored hash, then
        // corrupt one success payload byte before queue commit.
        if (ok && meshCreateAuditEnabled() && meshCreateSabotageEnabled()) {
            MeshCreateBlobHeader h{};
            std::memcpy(&h, blob, sizeof(h));
            const uint32_t offset = h.rigVerts ? h.rigVertsOffset : h.staticVertsOffset;
            if (offset < blobLen) blob[offset] ^= 0x01u;
        }
        if (out_len) *out_len = blobLen;
        if (out_reason) *out_reason = static_cast<int32_t>(reason);
        return blob;
    } catch (...) {
        g_meshCreateAsyncStats.fallbackRaw.fetch_add(1, std::memory_order_relaxed);
        return nullptr;
    }
}

void mesh_create_blob_free_impl(uint8_t* blob) noexcept { delete[] blob; }

void mesh_create_async_note_queued(const uint8_t* payload, uint32_t len,
                                   uint8_t payload_kind) noexcept {
    if (payload_kind == MESH_PAYLOAD_RAW_HASKELL) {
        g_meshCreateAsyncStats.rawHaskell.fetch_add(1, std::memory_order_relaxed);
        return;
    }
    if (payload_kind != MESH_PAYLOAD_CPU_BLOB) return;
    MeshCreateBlobHeader h{};
    if (payload && len >= sizeof(h)) std::memcpy(&h, payload, sizeof(h));
    if (h.magic == MESH_CREATE_BLOB_MAGIC &&
        h.version == MESH_CREATE_BLOB_VERSION &&
        h.headerBytes == sizeof(h) && h.totalBytes == len && h.reason == 0)
        g_meshCreateAsyncStats.queuedOk.fetch_add(1, std::memory_order_relaxed);
    else
        g_meshCreateAsyncStats.queuedFail.fetch_add(1, std::memory_order_relaxed);
}

void mesh_create_async_stats_impl(MeshCreateAsyncStats* out) noexcept {
    if (!out) return;
    MeshCreateAsyncStats s{};
    s.prepared_ok = g_meshCreateAsyncStats.preparedOk.load(std::memory_order_relaxed);
    s.prepared_fail = g_meshCreateAsyncStats.preparedFail.load(std::memory_order_relaxed);
    s.queued_ok = g_meshCreateAsyncStats.queuedOk.load(std::memory_order_relaxed);
    s.queued_fail = g_meshCreateAsyncStats.queuedFail.load(std::memory_order_relaxed);
    s.fallback_raw = g_meshCreateAsyncStats.fallbackRaw.load(std::memory_order_relaxed);
    s.raw_haskell = g_meshCreateAsyncStats.rawHaskell.load(std::memory_order_relaxed);
    s.raw_engine_apply = g_meshCreateAsyncStats.rawEngineApply.load(std::memory_order_relaxed);
    s.blob_bytes = g_meshCreateAsyncStats.blobBytes.load(std::memory_order_relaxed);
    s.apply_attempts = g_meshCreateAsyncStats.applyAttempts.load(std::memory_order_relaxed);
    s.validated_ok_unique =
        g_meshCreateAsyncStats.validatedOkUnique.load(std::memory_order_relaxed);
    s.validated_fail_unique =
        g_meshCreateAsyncStats.validatedFailUnique.load(std::memory_order_relaxed);
    s.hash_mismatch_unique =
        g_meshCreateAsyncStats.hashMismatchUnique.load(std::memory_order_relaxed);
    s.upload_attempts = g_meshCreateAsyncStats.uploadAttempts.load(std::memory_order_relaxed);
    s.upload_ok = g_meshCreateAsyncStats.uploadOk.load(std::memory_order_relaxed);
    s.cap_retry = g_meshCreateAsyncStats.capRetry.load(std::memory_order_relaxed);
    {
        std::lock_guard<std::mutex> lock(g_meshCreateDigestMutex);
        s.geometry_digest_count = g_meshCreateDigestCount;
        s.geometry_digest_xor_lo = g_meshCreateDigestXorLo;
        s.geometry_digest_xor_hi = g_meshCreateDigestXorHi;
        s.geometry_digest_sum_lo = g_meshCreateDigestSumLo;
        s.geometry_digest_sum_hi = g_meshCreateDigestSumHi;
    }
    *out = s;
}

// [MeshFail] discriminator (2026-06-10 brick-wall root cause): the Haskell
// caller only sees nullptr, but a CAPACITY failure (vertex/index atlas full →
// Renderer_CreateBuffer INVALID_BUFFER) is transient and must stay retryable,
// while a PARSE failure is terminal. Render-thread only (matches the caller).
//   0 = none/success, 1 = cpu-decode/parse fail, 2 = buffer-create (capacity),
//   3 = handle-create fail.
static int g_meshDecodeLastFailReason = 0;
int mesh_decode_last_fail_reason_impl() { return g_meshDecodeLastFailReason; }

// R47 Stage-1 witness: on a create whose WALL cost exceeds the threshold (default
// 20ms, OPENGIRL_MESHCREATE_WITNESS_MS), print the sub-cost split so the tail item's
// mass is attributable to decode vs alloc vs mutex-wait vs copy directly in the leg
// log. Fires only on the tail (95.8% of creates are far below 20ms), so it is inert
// in the common case. PIN class FREE.
static void emitMeshCreateWitness(double totalMs, int rigged) {
    static double sThreshMs = []() -> double {
        const char* e = og_getenv("OPENGIRL_MESHCREATE_WITNESS_MS");
        double v = e ? atof(e) : 20.0;
        return v < 0.0 ? 1e18 : v;   // negative => off
    }();
    if (totalMs < sThreshMs) return;
    const MeshCreateProfile& p = g_meshCreateProfile;
    const double accounted = p.decodeMs + p.mutexWaitMs + p.suballocMs + p.allocMs + p.mapCopyMs;
    fprintf(stdout,
        "[MESHCREATE] total=%.2f decode=%.2f mutexWait=%.2f suballoc=%.3f alloc=%.2f "
        "mapcopy=%.2f other=%.2f allocCalls=%d poolHits=%d bytes=%u rigged=%d\n",
        totalMs, p.decodeMs, p.mutexWaitMs, p.suballocMs, p.allocMs, p.mapCopyMs,
        totalMs - accounted, p.allocCalls, p.poolHits, p.bytes, rigged);
    std::fflush(stdout);
}

namespace {

// PIN_RENDER: one GPU/resource mutation body for both raw-control and prepared
// blob views. Vertex/index/range/matrix bytes are consumed synchronously; only
// joint-name NUL terminators require a small temporary on the blob arm.
/* R7.1: materialise ONE generated band into ONE LOD slot: create the GPU buffers and
 * copy/derive the submesh ranges. Shared by band 1 (medium_lod) and tier 2 (low_lod) so
 * the buffer + range ownership discipline exists exactly once. Returns true when filled.
 * On any failure the partially-created GPU buffers are destroyed and the slot is left
 * untouched (present stays 0). `rangesSrc` is the packed-blob arm; `fallbackStarts`/
 * `fallbackCounts` are the inline-decimation arm.
 * R7.1 STEP 2 (2026-09-18): `fracBuilt` is the decimation fraction this band was welded at;
 * it is stamped into the slot together with a bump of the slot's mint generation. This is the
 * ONLY band-slot writer, so the generation is authoritative for "the band lane changed". */
/* [CHG4 lane M 10-07, chg4 item 3] a LADDER lane attach (ladder_residency_apply) prints no per-attach [DEDUP-BAND] line: one
 * printf + fflush on the render thread per attach (2,411 per c3 M leg). The cumulative [DEDUP-BAND-SUM] counters still count
 * every attach; [DEDUP-EQ-FAIL] still prints. Render thread only (both writers are). */
static bool s_ladderLaneUploadQuiet = false;
static bool r71_upload_band_slot(LODBuffersC_Internal& slot,
                                 const SkinnedPBRVertex* verts, uint32_t vertCount,
                                 const uint16_t* idx, uint32_t idxCount,
                                 const MeshBuffersRange_C* rangesSrc, uint32_t rangeCount,
                                 bool ownVb,
                                 float fracBuilt,
                                 const int32_t* fallbackStarts, const int32_t* fallbackCounts,
                                 int lane, uint32_t mainVertCount, int eq, uint32_t eqMargin,
                                 uint32_t mainGen) {
    if (!verts || !idx || vertCount < 3 || idxCount < 3) return false;
    /* DEDUP C2 (2026-09-22): the band lane owns a vertex buffer ONLY when its indices cannot
     * address the main slot's vertex space. `ownVb` says which, and it is a MEASUREMENT
     * (dedupBandOwnsVb), not a promise -- see its definition for why a carried flag cannot be
     * trusted here. Every byte not uploaded is the DEDUP prize. The fallback arms (the >65535
     * compaction, the CPU grid weld, and a band-cache entry written by an earlier build) keep
     * the old two-buffer shape: correct, just not deduped. */
    BufferHandle bandIb = Renderer_CreateBuffer(BufferType::Index,
        (uint32_t)(idxCount * sizeof(uint16_t)), idx);
    if (bandIb == INVALID_BUFFER) return false;
    BufferHandle bandVb = INVALID_BUFFER;
    /* DEDUP: the VB exists ONLY when the band cannot address the shared slot. `ownVb` is a
     * MEASURED fact computed by the caller against the main slot's vertex array
     * (dedupBandOwnsVb), never a promise from the producer -- which is what keeps this
     * correct on the arms that still compact: the >65535 fallback, the CPU grid weld, and a
     * band-cache entry written by an earlier build. */
    if (ownVb) {
        bandVb = Renderer_CreateSkinnedBuffer(vertCount, verts);
        if (bandVb == INVALID_BUFFER) { Renderer_DestroyBuffer(bandIb); return false; }
    }
    MeshBuffersRange_C* ranges = nullptr;
    if (rangeCount > 0) {
        ranges = new (std::nothrow) MeshBuffersRange_C[rangeCount];
        if (!ranges) {
            Renderer_DestroyBuffer(bandIb);
            if (bandVb != INVALID_BUFFER) Renderer_DestroyBuffer(bandVb);
            return false;
        }
        if (rangesSrc) {
            std::memcpy(ranges, rangesSrc, rangeCount * sizeof(MeshBuffersRange_C));
        } else if (fallbackStarts && fallbackCounts) {
            for (uint32_t i = 0; i < rangeCount; ++i) { ranges[i].start_index = fallbackStarts[i]; ranges[i].index_count = fallbackCounts[i]; }
        } else {
            for (uint32_t i = 0; i < rangeCount; ++i) { ranges[i].start_index = 0; ranges[i].index_count = 0; }
        }
    }
    slot.present = 1;
    mesh_cache_ladder_lane_gen_bump();   /* [CHG5] perf.csv ladLaneDraws: the lane IB set changed */
    /* DEDUP: 0 means "the band's indices address mesh.high.vb" and the draw substitutes it
     * (dbMeshVbFor). Non-zero means the band owns the array its indices address. The two
     * cases are mutually exclusive and this field is the ONLY discriminator at draw time,
     * which is why it is set from the measurement and not from a caller's belief. */
    slot.vertex_buffer = ownVb ? bandVb : 0;
    slot.index_buffer = bandIb;
    slot.index_count = idxCount;
    slot.submesh_count = rangeCount;
    slot.submesh_ranges = ranges;
    /* R7.1 STEP 2: stamp the band-lane bookkeeping the instant the slot becomes valid. Both
     * writes sit on the SUCCESS path only, so a failed weld (which leaves the slot untouched)
     * never advances the generation — the draw-builder gate must not fire on a no-op. */
    slot.frac_built = fracBuilt;
    ++slot.slot_gen;
    /* [DEDUP C2 TOKENS] attach accounting, at the ONLY band-slot writer, from the buffers this
     * call actually created. vbBytes is 0 exactly when no VB was created (identity space). */
    {
        const uint32_t vbB = ownVb ? (uint32_t)(vertCount * sizeof(SkinnedPBRVertex)) : 0u;
        const uint32_t ibB = (uint32_t)(idxCount * sizeof(uint16_t));
        slot.dedup_vb_bytes = vbB;
        slot.dedup_ib_bytes = ibB;
        slot.dedup_identity = ownVb ? 0 : 1;
        slot.dedup_main_gen = mainGen;   /* review F1c: the main content this lane indexes */
        g_dd.attaches.fetch_add(1, std::memory_order_relaxed);
        g_dd.vbBytes.fetch_add(vbB, std::memory_order_relaxed);
        g_dd.ibBytes.fetch_add(ibB, std::memory_order_relaxed);
        if (lane == 2) {
            g_dd.band2.fetch_add(1, std::memory_order_relaxed);
            g_dd.b2Vb.fetch_add(vbB, std::memory_order_relaxed); g_dd.b2Ib.fetch_add(ibB, std::memory_order_relaxed);
            g_dd.live2Vb.fetch_add(vbB, std::memory_order_relaxed); g_dd.live2Ib.fetch_add(ibB, std::memory_order_relaxed);
        } else {
            g_dd.band1.fetch_add(1, std::memory_order_relaxed);
            g_dd.b1Vb.fetch_add(vbB, std::memory_order_relaxed); g_dd.b1Ib.fetch_add(ibB, std::memory_order_relaxed);
            g_dd.live1Vb.fetch_add(vbB, std::memory_order_relaxed); g_dd.live1Ib.fetch_add(ibB, std::memory_order_relaxed);
        }
        /* vbBytesAvoided: a PREDICTION to falsify, never an input to the claim (contract rule 4).
         * Counted only for identity lanes, from the band's own distinct-vertex count -- the VB
         * the pre-C2 compaction would have uploaded for this band. */
        uint32_t avoided = 0, distinct = 0;
        if (!ownVb) {
            std::vector<uint8_t> seen(vertCount, 0);
            for (uint32_t k = 0; k < idxCount; ++k) {
                const uint16_t ix = idx[k];
                if (ix < vertCount && !seen[ix]) { seen[ix] = 1; ++distinct; }
            }
            avoided = distinct * (uint32_t)sizeof(SkinnedPBRVertex);
            g_dd.vbAvoided.fetch_add(avoided, std::memory_order_relaxed);
            g_dd.identity.fetch_add(1, std::memory_order_relaxed);
        } else {
            g_dd.ownVb.fetch_add(1, std::memory_order_relaxed);
        }
        g_dd.eqChecked.fetch_add(1, std::memory_order_relaxed);
        g_dd.eqMargin.fetch_add(eqMargin, std::memory_order_relaxed);
        if (!eq) g_dd.eqFail.fetch_add(1, std::memory_order_relaxed);
        /* One line per attach, UNTHROTTLED (~2k per 300 s leg): the contract sums per-attach
         * vbBytes/ibBytes and requires vertsIn == vertsOut on EVERY attach, so a throttled line
         * would make those checks vacuous. idxFmt is the format actually created (R16 -- see
         * the memo: the source array is u16-addressable by construction, MAX_MERGED_VERTS). */
        if (!s_ladderLaneUploadQuiet) std::fprintf(stdout,
            "[DEDUP-BAND] lane=%d band=%d gen=%u vertsIn=%u vertsOut=%u distinctOut=%u idxCount=%u idxFmt=R16"
            " vbBytes=%u ibBytes=%u space=%s eq=%d margin=%u vbBytesAvoided=%u frac=%.3f\n",
            lane, lane, (unsigned)slot.slot_gen, (unsigned)mainVertCount, (unsigned)vertCount,
            (unsigned)(ownVb ? vertCount : distinct), (unsigned)idxCount, (unsigned)vbB, (unsigned)ibB,
            ownVb ? "own" : "identity", eq ? 1 : 0, (unsigned)eqMargin, (unsigned)avoided, (double)fracBuilt);
        if (!eq) {
            std::fprintf(stdout, "[DEDUP-EQ-FAIL] lane=%d gen=%u margin=%u vertsIn=%u vertsOut=%u space=%s\n",
                         lane, (unsigned)slot.slot_gen, (unsigned)eqMargin, (unsigned)mainVertCount,
                         (unsigned)vertCount, ownVb ? "own" : "identity");
        }
        if (!s_ladderLaneUploadQuiet || !eq) std::fflush(stdout);   /* [review hardening] only when this call printed */
    }
    return true;
}

/* [DEDUP C2] bandRefusedByBudget -- emitted on the refuse path, so "our own byte charge refused the
 * band" is distinguishable from "never attached" and from a dead lane (pre-registered token). The
 * budget (OPENGIRL_BAND_VRAM_BUDGET_MB) is OFF by default, so this is expected to stay at 0; the
 * count is also carried on every [DEDUP-BAND-SUM] line so its ABSENCE is never the only witness. */
static void dedupNoteRefusedByBudget(int lane, uint64_t needBytes) {
    const uint64_t k = g_dd.refusedByBudget.fetch_add(1, std::memory_order_relaxed) + 1;
    if (k <= 8 || k % 256 == 0) {
        std::fprintf(stdout, "[DEDUP-REFUSED] bandRefusedByBudget=%llu lane=%d needBytes=%llu\n",
                     (unsigned long long)k, lane, (unsigned long long)needBytes);
        std::fflush(stdout);
    }
}

/* [DEDUP C2] [DEDUP-LANES] lane witness (pre-registered): the four lane index buffers of one mesh
 * (c0 = high, c1 = medium/band1, c2 = low/band2, c3 = lowest) must be DISTINCT over the ATTACHED
 * lanes -- ib is the lane identity key since C2 step 2 (bandPresent, headGuardLod, the skin-add
 * signature and the dirty fold all key on it), so two lanes sharing an ib would make one lane
 * indistinguishable from another. Emitted after every successful band attach. */
static void dedupEmitLanes(const MeshBuffersC_S* h) {
    if (!h) return;
    const uint64_t c[4] = { (uint64_t)h->index_buffer,
                            h->medium_lod.present ? (uint64_t)h->medium_lod.index_buffer : 0ull,
                            h->low_lod.present    ? (uint64_t)h->low_lod.index_buffer    : 0ull,
                            h->lowest_lod.present ? (uint64_t)h->lowest_lod.index_buffer : 0ull };
    int distinct = 1;
    for (int i = 0; i < 4; ++i) for (int j = i + 1; j < 4; ++j)
        if (c[i] != 0 && c[i] == c[j]) distinct = 0;
    std::fprintf(stdout, "[DEDUP-LANES] c0=%llu c1=%llu c2=%llu c3=%llu distinct=%d\n",
                 (unsigned long long)c[0], (unsigned long long)c[1], (unsigned long long)c[2],
                 (unsigned long long)c[3], distinct);
}

/* [DEDUP C2] bandEq -- an EXECUTABLE witness, not a classification (pre-registered, dC
 * 2026-09-22). Resolve the band's indices through the VB the draw will actually BIND and count
 * the indices that do not land on a matching record: identity space binds the MAIN array
 * (mesh.high.vb, uploaded from mainVerts in the same create call), so every index must be
 * < mainVertCount and the record there must equal the band's own record at that index (content,
 * bitwise -- never buffer identity, because the band array is a copy); own-VB space binds the
 * band's own array, so every index must be < bandVertCount. Returns the MARGIN (0 == eq). Runs
 * once per band registration, while both arrays are in hand -- the only time both exist. */
static uint32_t dedupBandEqMargin(const SkinnedPBRVertex* bandVerts, uint32_t bandVertCount,
                                  const uint16_t* idx, uint32_t idxCount,
                                  const SkinnedPBRVertex* mainVerts, uint32_t mainVertCount,
                                  bool ownsVb) {
    uint32_t margin = 0;
    if (!idx) return 0;
    if (ownsVb) {
        for (uint32_t k = 0; k < idxCount; ++k) if (idx[k] >= bandVertCount) ++margin;
        return margin;
    }
    if (!bandVerts || !mainVerts) return idxCount;   /* nothing to resolve through: all unresolved */
    std::vector<uint8_t> checked(mainVertCount, 0);
    for (uint32_t k = 0; k < idxCount; ++k) {
        const uint16_t ix = idx[k];
        if (ix >= mainVertCount || ix >= bandVertCount) { ++margin; continue; }
        if (checked[ix]) continue;
        checked[ix] = 1;
        if (std::memcmp(&bandVerts[ix], &mainVerts[ix], sizeof(SkinnedPBRVertex)) != 0) ++margin;
    }
    return margin;
}

/* ===================== [LAZYBAND] PHASE 1b — DEFERRED BAND-2 ATTACH =====================
 *
 * WHY. Round 82 measured that band 2's TWO buffer creations on the mesh-create path were the ENTIRE
 * residency cost: skipping only the upload put residency exactly on the FRAC2=0 ceiling (snHotN
 * 4,755/4,721 vs 4,721; NoMesh/prim 0.04%/0.13% vs 0.28%) with [MESHCREATE] poolHits 6 -> 4. But with no
 * band-2 lane tier 2 stands down entirely and the win goes with the holes (totalMs 44.0 -> 47.7, the
 * decimator-off level). This queue is how the win comes back WITHOUT re-blocking publication: the mesh
 * publishes immediately and its band-2 lane is attached later, off the create path.
 *
 * WHY A QUEUE MAY HOLD A HANDLE. The create path never learns the mesh UUID (the blob carries asset bytes
 * and no identity), so an entry cannot be keyed for a later UUID lookup — and it does not need to be:
 * MeshBuffersC_S is refcounted and mesh_buffers_retain_impl/release_impl are documented safe to call from
 * any thread, so the queue HOLDS A REFERENCE and the pointer cannot go stale underneath it.
 *
 * BOUNDED, AND ITS FAILURE MODE IS ALREADY LEGAL. Capped by OPENGIRL_LAZYBAND_QUEUE_MB (default 64 MB,
 * ~260 band-2 payloads). On overflow the entry is DROPPED, and a mesh with no band-2 lane simply draws
 * HIGH or band 1 (draw_builder.cpp:14078, :14638-14682) — dropping costs GPU time, never a hole. An entry
 * whose handle is not HOT is retried a bounded number of times and then dropped for the same reason.
 *
 * THREADING. Enqueue is on the create path (render thread); the drain runs on the render thread from
 * engine_refeed_meshes_own, BUDGETED per frame — buffer creation cannot happen anywhere else, and the
 * budget is what keeps this off the serial hot path (owner instruction, 2026-09-19). Only the queue is
 * mutex-guarded, and no lock is ever held across an attach.
 *
 * KNOWN GATE LIMITATION (state it, do not hide it): the drain gates on HOT, not on the band regime. The
 * distance/θ test lives in the draw path, which this queue has no access to, so a band-2 lane can be
 * attached to a mesh that is currently far away. That wastes bytes, not draws — the band is only DRAWN
 * when θ selects it. A frustum/θ gate is the obvious refinement and needs a signal the refeed walk does
 * not currently carry. */
struct LazyBand2Pending {
    MeshBuffersC_S*                 h = nullptr;   /* retained while queued */
    std::vector<SkinnedPBRVertex>   verts;
    std::vector<uint16_t>           idx;
    std::vector<MeshBuffersRange_C> ranges;
    float                           frac  = 0.0f;
    bool                            ownsVb = false;   /* DEDUP: measured at enqueue, where view.rigVerts is still in hand */
    uint32_t                        mainVerts = 0;    /* [DEDUP C2 tokens] vertsIn for [DEDUP-BAND] */
    uint32_t                        eqMargin = 0;     /* [DEDUP C2] bandEq margin, measured at enqueue (both arrays in hand) */
    uint32_t                        mainGen = 0;      /* [review F1c] main content gen the band was measured against */
    uint64_t                        bytes = 0;
    uint8_t                         tries = 0;
};

static std::mutex                    g_lazyBand2Mu;
static std::vector<LazyBand2Pending> g_lazyBand2Q;
static std::atomic<uint64_t>         g_lazyBand2Bytes{0};
static std::atomic<uint64_t>         g_lazyBand2Pushed{0};
static std::atomic<uint64_t>         g_lazyBand2Attached{0};
static std::atomic<uint64_t>         g_lazyBand2NotHot{0};
static std::atomic<uint64_t>         g_lazyBand2Failed{0};
static std::atomic<uint64_t>         g_lazyBand2Dropped{0};

static uint64_t lazyBand2QueueCapBytes() {
    static const uint64_t cap = [] {
        const char* e = og_getenv("OPENGIRL_LAZYBAND_QUEUE_MB");
        if (e && e[0]) { const double mb = atof(e); if (mb > 0.0) return (uint64_t)(mb * 1048576.0); }
        return (uint64_t)64 * (uint64_t)1048576;   /* 64 MB default */
    }();
    return cap;
}

/* [LAZYBAND] DRAIN TIME BUDGET (2026-09-19, dC round 87).
 *
 * WHY A TIME BUDGET AND NOT A COUNT. The drain used to be a fixed 4 attaches per frame. That is 80/s at
 * 20 fps but only 24/s at 6 fps, while the create path keeps producing at the same WALL-CLOCK rate — so in
 * any frame-rate-capped or slow regime the queue falls behind, entries exhaust their retries and get dropped
 * (measured: attached=2304 dropped=1032 at 6 fps vs 0-71 dropped at speed). Because the drop count then
 * varies RUN TO RUN, the lazy population stops being reproducible, which is what made the round-86 albedo
 * A/A floor (9.428%) larger than the theta2 signal it was supposed to bound. A wall-clock budget makes the
 * attach rate independent of frame rate, so the same configuration produces the same population.
 *
 * BOUNDED ON BOTH AXES: the caller still passes a hard count cap, and this budget stops the loop early, so
 * the worst case per frame is min(cap, ~budget ms) of buffer creation on the render thread. Default 2.0 ms;
 * OPENGIRL_LAZYBAND_DRAIN_MS overrides (and 0/unset/invalid falls back to the default). */
static double lazyBand2DrainBudgetMs() {
    static const double ms = [] {
        const char* e = og_getenv("OPENGIRL_LAZYBAND_DRAIN_MS");
        if (e && e[0]) { const double v = atof(e); if (v > 0.0) return v; }
        return 2.0;
    }();
    return ms;
}

/* Enqueue one deferred band-2 attach. Called from the create path at the moment the upload is skipped. */
static void r71_lazyband_enqueue(MeshBuffersC_S* h, const MeshCreatePackView& view) {
    if (!h) return;
    const uint64_t bytes = (uint64_t)view.band2RigVertCount * (uint64_t)sizeof(SkinnedPBRVertex)
                         + (uint64_t)view.band2IndexCount * (uint64_t)sizeof(uint16_t)
                         + (uint64_t)view.band2RangeCount * (uint64_t)sizeof(MeshBuffersRange_C);
    std::lock_guard<std::mutex> lk(g_lazyBand2Mu);
    if (g_lazyBand2Bytes.load(std::memory_order_relaxed) + bytes > lazyBand2QueueCapBytes()) {
        const uint64_t d = ++g_lazyBand2Dropped;
        if (d <= 4 || d % 256 == 0) {
            std::fprintf(stdout, "[LAZYBAND] queue FULL -- dropping band2 payload (dropped=%llu pending=%llu bytes=%llu cap=%llu)\n",
                         (unsigned long long)d, (unsigned long long)g_lazyBand2Q.size(),
                         (unsigned long long)g_lazyBand2Bytes.load(std::memory_order_relaxed),
                         (unsigned long long)lazyBand2QueueCapBytes());
            std::fflush(stdout);
        }
        return;                                  /* no band-2 lane -> draws HIGH/band1, never a hole */
    }
    LazyBand2Pending e;
    e.h     = h;
    e.frac  = r71_genlod_band2_frac();
    /* DEDUP: the measurement needs view.rigVerts, which the drain no longer has -- so it is
     * taken HERE and carried in the queue, not recomputed at attach time. */
    e.ownsVb = dedupBandOwnsVb(view.band2RigVerts, view.band2RigVertCount,
                               view.rigVerts, view.rigVertCount);
    e.mainVerts = view.rigVertCount;
    e.mainGen = h->main_content_gen;
    e.eqMargin = dedupBandEqMargin(view.band2RigVerts, view.band2RigVertCount,
                                   view.band2Indices, view.band2IndexCount,
                                   view.rigVerts, view.rigVertCount, e.ownsVb);
    e.bytes = bytes;
    e.verts.assign(view.band2RigVerts, view.band2RigVerts + view.band2RigVertCount);
    e.idx.assign(view.band2Indices, view.band2Indices + view.band2IndexCount);
    if (view.band2Ranges && view.band2RangeCount)
        e.ranges.assign(view.band2Ranges, view.band2Ranges + view.band2RangeCount);
    mesh_buffers_retain_impl(h);                 /* the queue owns a reference while queued */
    g_lazyBand2Bytes.fetch_add(bytes, std::memory_order_relaxed);
    g_lazyBand2Q.push_back(std::move(e));
    const uint64_t p = ++g_lazyBand2Pushed;
    if (p <= 8 || p % 256 == 0) {
        std::fprintf(stdout, "[LAZYBAND] queued band2 attach verts=%u idx=%u bytes=%llu (pushed=%llu pending=%llu)\n",
                     (unsigned)view.band2RigVertCount, (unsigned)view.band2IndexCount,
                     (unsigned long long)bytes, (unsigned long long)p,
                     (unsigned long long)g_lazyBand2Q.size());
        std::fflush(stdout);
    }
}

/* Attach deferred band-2 lanes until either the caller's count cap or the wall-clock budget runs out.
 * RENDER THREAD ONLY (creates GPU buffers). Internal linkage: this file's band helpers all live in the
 * anonymous namespace; the public entry point is the thin wrapper after the namespace closes. */
static void r71_lazyband_drain_ns(uint32_t budget) {
    if (!r71_genlod_lazyband_enabled() || budget == 0) return;
    const auto   t0       = std::chrono::steady_clock::now();
    const double msBudget = lazyBand2DrainBudgetMs();
    for (uint32_t i = 0; i < budget; ++i) {
        if (i > 0 &&
            std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count() >= msBudget) {
            break;                                  /* time budget spent: keep the frame's cost bounded */
        }
        LazyBand2Pending e;
        {
            std::lock_guard<std::mutex> lk(g_lazyBand2Mu);
            if (g_lazyBand2Q.empty()) break;
            e = std::move(g_lazyBand2Q.front());
            g_lazyBand2Q.erase(g_lazyBand2Q.begin());
        }
        const bool hot = e.h && e.h->tier_state.load(std::memory_order_relaxed) == (uint32_t)MESH_TIER_HOT;
        /* [review F1c] an identity band measured against a main slot that has since been swapped
         * indexes the wrong array: never attach it (drop = the mesh draws HIGH/band1, never a hole). */
        if (hot && !e.ownsVb && e.mainGen != e.h->main_content_gen) {
            g_dd.lazyStaleDrop.fetch_add(1, std::memory_order_relaxed);
            ++g_lazyBand2Dropped;
            g_lazyBand2Bytes.fetch_sub(e.bytes, std::memory_order_relaxed);
            mesh_buffers_release_impl(e.h);
            continue;
        }
        if (hot) {
            const bool ok = r71_upload_band_slot(e.h->low_lod, e.verts.data(), (uint32_t)e.verts.size(),
                                                 e.idx.data(), (uint32_t)e.idx.size(),
                                                 e.ranges.empty() ? nullptr : e.ranges.data(),
                                                 (uint32_t)e.ranges.size(), e.ownsVb, e.frac, nullptr, nullptr,
                                                 2, e.mainVerts, e.eqMargin == 0 ? 1 : 0, e.eqMargin,
                                                 e.mainGen);
            if (ok) dedupEmitLanes(e.h);   /* [DEDUP C2] lane witness */
            if (ok) ++g_lazyBand2Attached; else ++g_lazyBand2Failed;
        } else {
            ++g_lazyBand2NotHot;
            if (++e.tries < 3) {                     /* not HOT yet: keep it, retry on a later frame */
                std::lock_guard<std::mutex> lk(g_lazyBand2Mu);
                g_lazyBand2Q.push_back(std::move(e));
                continue;                            /* bytes and reference stay owned by the queue */
            }
            ++g_lazyBand2Dropped;
        }
        g_lazyBand2Bytes.fetch_sub(e.bytes, std::memory_order_relaxed);
        mesh_buffers_release_impl(e.h);              /* queue's reference released */
    }
    const uint64_t at = g_lazyBand2Attached.load(std::memory_order_relaxed);
    if (at != 0 && (at <= 8 || at % 128 == 0)) {
        std::fprintf(stdout, "[LAZYBAND-DRAIN] attached=%llu notHot=%llu failed=%llu dropped=%llu pushed=%llu pending=%llu bytes=%llu\n",
                     (unsigned long long)at,
                     (unsigned long long)g_lazyBand2NotHot.load(std::memory_order_relaxed),
                     (unsigned long long)g_lazyBand2Failed.load(std::memory_order_relaxed),
                     (unsigned long long)g_lazyBand2Dropped.load(std::memory_order_relaxed),
                     (unsigned long long)g_lazyBand2Pushed.load(std::memory_order_relaxed),
                     (unsigned long long)g_lazyBand2Q.size(),
                     (unsigned long long)g_lazyBand2Bytes.load(std::memory_order_relaxed));
        std::fflush(stdout);
    }
}

// R7.1: register the 8% generated band into the medium LOD lane and, when tier 2 is armed,
// the gentler band into the low LOD lane (best-effort).
// Operates on the packed view so it covers BOTH the STAGE-7 render decode and the
// async blob upload (the common PIN_RENDER body). Gated on OPENGIRL_GENLOD (ON).
[[maybe_unused]] static void r71_register_generated_band_view(MeshBuffersC_S* h, const MeshCreatePackView& view) {   /* [R2] no caller */
    if (!r71_genlod_enabled()) return;
    if (!h || !view.isRigged) return;
    // R7.1: use the band the worker decimated off-thread (blob arm). Fall back to
    // inline decimation only when the band is absent (STAGE-7 render decode).
    const SkinnedPBRVertex* outVertsPtr = view.bandRigVerts;
    const uint16_t* outIdxPtr = view.bandIndices;
    const MeshBuffersRange_C* bandRangesSrc = view.bandRanges;
    uint32_t outVertCount = view.bandRigVertCount;
    uint32_t outIdxCount = view.bandIndexCount;
    uint32_t outRangeCount = view.bandRangeCount;
    std::vector<SkinnedPBRVertex> inlineVerts;
    std::vector<uint16_t> inlineIdx;
    std::vector<int32_t> os, oc;
    if (!outVertsPtr || !outIdxPtr || outVertCount < 3 || outIdxCount < 3) {
        std::vector<SkinnedPBRVertex> inVerts(view.rigVerts, view.rigVerts + view.rigVertCount);
        std::vector<uint16_t> inIdx(view.indices, view.indices + view.indexCount);
        std::vector<int32_t> rs, rc;
        for (uint32_t i = 0; i < view.rangeCount; ++i) { rs.push_back(view.ranges[i].start_index); rc.push_back(view.ranges[i].index_count); }
        const uint32_t n = decimate_grid_weld_to_frac(inVerts, inIdx,
            rs.empty() ? nullptr : rs.data(), rc.empty() ? nullptr : rc.data(), (uint32_t)rs.size(),
            r71_genlod_band_frac(), inlineVerts, inlineIdx, os, oc);
        if (n < 3 || inlineIdx.empty()) return;
        outVertsPtr = inlineVerts.data();
        outIdxPtr = inlineIdx.data();
        outVertCount = (uint32_t)inlineVerts.size();
        outIdxCount = (uint32_t)inlineIdx.size();
        outRangeCount = (uint32_t)oc.size();
    }
    /* DEDUP: charge the bytes this band ACTUALLY uploads. In identity space the band has no
     * vertex buffer, so charging one would under-fill the band population against a budget
     * the residency never pays -- i.e. the dedup prize would be invisible to the very gate
     * that is supposed to spend it. Measured here, charged here, one field apart. */
    const bool band1OwnsVb = dedupBandOwnsVb(outVertsPtr, outVertCount, view.rigVerts, view.rigVertCount);
    const uint64_t band1Bytes = (band1OwnsVb ? (uint64_t)outVertCount * (uint64_t)sizeof(SkinnedPBRVertex) : 0ull)
                              + (uint64_t)outIdxCount * (uint64_t)sizeof(uint16_t);
    const uint32_t band1Margin = dedupBandEqMargin(outVertsPtr, outVertCount, outIdxPtr, outIdxCount,
                                                   view.rigVerts, view.rigVertCount, band1OwnsVb);
    if (!bandVramBudgetAllows(band1Bytes)) {        /* no band lane -> useBand draws HIGH */
        dedupNoteRefusedByBudget(1, band1Bytes);
        return;
    }
    if (!r71_upload_band_slot(h->medium_lod, outVertsPtr, outVertCount,
                              outIdxPtr, outIdxCount, bandRangesSrc, outRangeCount,
                              band1OwnsVb,
                              r71_genlod_band_frac(),
                              os.empty() ? nullptr : os.data(),
                              oc.empty() ? nullptr : oc.data(),
                              1, view.rigVertCount, band1Margin == 0 ? 1 : 0, band1Margin,
                              h->main_content_gen)) return;
    dedupEmitLanes(h);   /* [DEDUP C2] lane witness */

    static uint32_t g_genlodRegs = 0;
    ++g_genlodRegs;
    if (g_genlodRegs <= 12 || g_genlodRegs % 64 == 0) {
        /* residentVerts is the DEDUP PRIZE, printed beside the sizes it came out of: the
         * vertex count this band actually holds in VRAM. 0 means the band addresses the shared
         * high slot and owns no vertex buffer; outVertCount means it owns one (the >65535
         * fallback, a compacting producer, or a band-cache entry from an earlier build). The
         * band's vt= field alone cannot say which -- both cases print the same shape. */
        std::fprintf(stdout, "[GENLOD] band verts=%u->%u idx=%u ranges=%u residentVerts=%u survivors=%u (total=%u)\n",
            view.rigVertCount, outVertCount, outIdxCount, outRangeCount,
            (unsigned)(band1OwnsVb ? outVertCount : 0u),
            dedupDistinctIdx(outIdxPtr, outIdxCount, outVertCount), g_genlodRegs);
        std::fflush(stdout);
    }

    /* R7.1 tier 2 (NEAR band) -> low_lod. BEST-EFFORT and armed ONLY by
     * OPENGIRL_GENLOD_FRAC2 (>0). When the env is unset no band 2 was ever packed AND the
     * STAGE-7 inline fallback deliberately does not weld a second band (that would pay a
     * second decimation on the render thread), so this returns before touching low_lod --
     * byte-identical to the shipped default. Same "first 12 then every 64" throttle. */
    if (r71_genlod_band2_frac() <= 0.0f) return;
    if (!view.band2RigVerts || !view.band2Indices ||
        view.band2RigVertCount < 3 || view.band2IndexCount < 3) return;
    /* [LAZYBAND] phase 1: publish the mesh WITHOUT paying band 2's two buffer creations. Placed BEFORE
     * the budget charge, so a band that is never uploaded is never charged either. The weld and the cache
     * store already ran in the worker's pack, so this removes upload cost only. See the flag comment near
     * r71_genlod_rim_enabled for the measurement this rests on. */
    if (r71_genlod_lazyband_enabled()) {
        r71_lazyband_enqueue(h, view);   /* publish the mesh now; attach its band-2 lane later, off this path */
        return;
    }
    /* DEDUP: as band 1 -- charge only what is uploaded. */
    const bool band2OwnsVb = dedupBandOwnsVb(view.band2RigVerts, view.band2RigVertCount,
                                             view.rigVerts, view.rigVertCount);
    const uint64_t band2Bytes = (band2OwnsVb ? (uint64_t)view.band2RigVertCount * (uint64_t)sizeof(SkinnedPBRVertex) : 0ull)
                              + (uint64_t)view.band2IndexCount * (uint64_t)sizeof(uint16_t);
    const uint32_t band2Margin = dedupBandEqMargin(view.band2RigVerts, view.band2RigVertCount,
                                                   view.band2Indices, view.band2IndexCount,
                                                   view.rigVerts, view.rigVertCount, band2OwnsVb);
    if (!bandVramBudgetAllows(band2Bytes)) {        /* no band2 lane -> draws HIGH/band1 */
        dedupNoteRefusedByBudget(2, band2Bytes);
        return;
    }
    if (!r71_upload_band_slot(h->low_lod, view.band2RigVerts, view.band2RigVertCount,
                              view.band2Indices, view.band2IndexCount,
                              view.band2Ranges, view.band2RangeCount,
                              band2OwnsVb,
                              r71_genlod_band2_frac(),
                              nullptr, nullptr,
                              2, view.rigVertCount, band2Margin == 0 ? 1 : 0, band2Margin,
                              h->main_content_gen)) return;
    dedupEmitLanes(h);   /* [DEDUP C2] lane witness */

    static uint32_t g_genlod2Regs = 0;
    ++g_genlod2Regs;
    if (g_genlod2Regs <= 12 || g_genlod2Regs % 64 == 0) {
        /* residentVerts: as [GENLOD] above -- the DEDUP PRIZE, stated on the line a reader
         * already parses for this band's sizes. */
        std::fprintf(stdout, "[GENLOD2] band verts=%u->%u idx=%u ranges=%u residentVerts=%u survivors=%u (total=%u)\n",
            view.rigVertCount, view.band2RigVertCount, view.band2IndexCount,
            view.band2RangeCount, (unsigned)(band2OwnsVb ? view.band2RigVertCount : 0u),
            dedupDistinctIdx(view.band2Indices, view.band2IndexCount, view.band2RigVertCount), g_genlod2Regs);
        std::fflush(stdout);
    }
}

/* [R3] register a ladder-created mesh's coarser levels as identity lanes over its main VB (render thread). */
/* [SELECTOR] the immutable per-mesh selection data the per-frame selector reads (draw_builder), from a ladder's lane
 * choice (ladder_mesh_from_blob / ladder_lanes_from_view). [M6] built whenever the mesh has a lane, with or without cost
 * curves: the pressure policy needs only the geometric certificates. null = no lane. The cost curves are IGNORED until
 * real-shading curves are certified (lane M plan M4): the 09-23 proxy curves read >= 40x low (G1 FAIL), so the FAITHFUL
 * budget selector draws HIGH. OPENGIRL_LADDER_CURVES_TRUSTED=1 = diagnostic only (the M3 darkening legs need the
 * proxy-selected lanes on screen); default OFF until M4 replaces the curves. [M10] shared by create and hot attach. */
static std::shared_ptr<LadderCurveSet> ladder_curve_set(uint64_t ladderHash, float slackM, const uint8_t level[2],
                                                        const float dCert[2][3], const float epsColor[2],
                                                        const uint32_t prefixV[3], const uint32_t indexCount[3],
                                                        uint16_t curvePoints, float ppm0, float ppmStep,
                                                        const uint16_t* laneCurve /* [2][kLadderLaneCurveMax] */,
                                                        const float* epsPosed = nullptr /* [CHG2] [2]; null = epsColor */,
                                                        std::shared_ptr<const LadderLevelTab> tab = nullptr /* [CHG4] */) {
    if (level[0] == 0 && level[1] == 0) return nullptr;
    static const bool curvesTrusted = [] { const char* e = og_getenv("OPENGIRL_LADDER_CURVES_TRUSTED"); return e && e[0] == '1'; }();
    const bool haveCurves = curvesTrusted && curvePoints > 0 && laneCurve;
    auto cs = std::make_shared<LadderCurveSet>();
    cs->ladderHash = ladderHash;
    cs->slackM = slackM;
    cs->hdr = ladder::Header{};
    cs->hdr.nLevels = 3; cs->hdr.curvePoints = haveCurves ? curvePoints : 0;
    cs->hdr.curvePpm0 = ppm0; cs->hdr.curvePpmStep = ppmStep;
    cs->hasCurves = haveCurves;
    if (haveCurves) cs->cost.assign((size_t)3 * curvePoints, 0);   /* empty = view().costCurve null = kCostUnknown */
    for (int k = 0; k < 2; ++k) {
        cs->level[k] = level[k];
        cs->epsColor[1 + k] = epsColor[k];
        cs->epsPosed[1 + k] = epsPosed ? epsPosed[k] : epsColor[k];   /* [CHG2] the R3 create blob carries no posed bound */
        /* [CHG4 item 2] POSED LEGALITY: the slot's switch distance is the larger of the rest certificate and the posed bound
         * at the same tier tau, so every pick (ladder_pressure_pick) and interval edge (ladderObsInterval) holds both. On the
         * create path epsPosed == epsColor (no posed bound in the blob): unchanged there, reported as the (j1)(5) share. */
        for (int t = 0; t < 3; ++t)
            cs->dCert[1 + k][t] = level[k] ? ladder_dlegal(dCert[k][t], cs->epsColor[1 + k], cs->epsPosed[1 + k])
                                           : std::numeric_limits<float>::infinity();
        if (!haveCurves) continue;
        if (level[k] == 0) std::fill(cs->cost.begin() + (size_t)(1 + k) * curvePoints,
                                     cs->cost.begin() + (size_t)(2 + k) * curvePoints, (uint16_t)65535);
        else std::memcpy(cs->cost.data() + (size_t)(1 + k) * curvePoints,
                         laneCurve + (size_t)k * kLadderLaneCurveMax, curvePoints * sizeof(uint16_t));
    }
    for (int k = 0; k < 3; ++k) {
        cs->bytes[k] = prefixV[k] * skinnedGpuStride() + indexCount[k] * 2u;   /* RESIDENT bytes: the GPU record (VQUANT), not the 84 B decode record */
        cs->tris[k] = indexCount[k] / 3u;                                         /* [TRI-BAND] triangles per lane */
    }
    cs->verts0 = prefixV[0];
    cs->tab = std::move(tab);
    return cs;
}

static void ladder_register_lanes(MeshBuffersC_S* h, const MeshCreatePackView& view) {
    h->ladder_hash = view.ladderHash;
    h->ladder_slack_m = view.ladderSlackM;
    h->ladder_cache_key = view.ladderCacheKey;
    h->ladder_trimmed = 0;
    mesh_cache_ladder_live_note(view.ladderHash, +1);
    if (auto cs = ladder_curve_set(view.ladderHash, view.ladderSlackM, view.ladderLevel, view.laneDCert, view.laneEpsColor,
                                   view.lanePrefixV, view.laneIndexCount, view.curvePoints, view.curvePpm0, view.curvePpmStep,
                                   view.laneCurve))
        h->ladder_curves = std::move(cs);
    for (int k = 0; k < 2; ++k) {
        const uint16_t* idx = k == 0 ? view.bandIndices : view.band2Indices;
        const uint32_t  n   = k == 0 ? view.bandIndexCount : view.band2IndexCount;
        const MeshBuffersRange_C* rg = k == 0 ? view.bandRanges : view.band2Ranges;
        const uint32_t  nr  = k == 0 ? view.bandRangeCount : view.band2RangeCount;
        if (!idx || n < 3) continue;
        bool okB = (nr == view.rangeCount) && rg != nullptr;
        for (uint32_t i = 0; okB && i < n; ++i) okB = idx[i] < view.rigVertCount;
        for (uint32_t f = 0; okB && f < nr; ++f)
            okB = rg[f].index_count >= 0 && rg[f].start_index >= 0 &&
                  (int64_t)rg[f].start_index + rg[f].index_count <= (int64_t)n;
        LODBuffersC_Internal& slot = (k == 0) ? h->medium_lod : h->low_lod;
        if (!okB || !r71_upload_band_slot(slot, view.rigVerts, view.rigVertCount, idx, n, rg, nr,
                                          /*ownVb*/ false, /*frac*/ 0.0f, nullptr, nullptr,
                                          k == 0 ? 1 : 2, view.rigVertCount, /*eq*/ 1, /*eqMargin*/ 0,
                                          h->main_content_gen)) {
            g_ladderCreate[5].fetch_add(1, std::memory_order_relaxed);
            continue;
        }
        slot.ladder_level = view.ladderLevel[k];
        g_ladderCreate[k == 0 ? 3 : 4].fetch_add(1, std::memory_order_relaxed);
    }
}

MeshBuffersC_S* meshBuffersCreateFromCpuView(const MeshCreatePackView& view,
                                             double totalStartMs,
                                             double decodeMs,
                                             bool fromBlob) {
    g_meshDecodeLastFailReason = 0;
    g_meshCreateProfile.reset();
    g_meshCreateProfile.decodeMs = decodeMs;
    const uint64_t vertexBytes64 = view.isRigged
        ? static_cast<uint64_t>(view.rigVertCount) * sizeof(SkinnedPBRVertex)
        : static_cast<uint64_t>(view.staticVertCount) * sizeof(PBRVertex);
    const uint64_t indexBytes64 =
        static_cast<uint64_t>(view.indexCount) * sizeof(uint16_t);
    if (vertexBytes64 == 0 || indexBytes64 == 0 ||
        vertexBytes64 > UINT32_MAX || indexBytes64 > UINT32_MAX ||
        view.rangeCount == 0) {
        g_meshDecodeLastFailReason = 13;
        return nullptr;
    }
    if (fromBlob)
        g_meshCreateAsyncStats.uploadAttempts.fetch_add(1, std::memory_order_relaxed);
    const void* vertexData = view.isRigged
        ? static_cast<const void*>(view.rigVerts)
        : static_cast<const void*>(view.staticVerts);
    BufferHandle vb = view.isRigged
        ? (view.rigGpu ? Renderer_CreateSkinnedBufferPacked(view.rigVertCount, view.rigGpu)
                       : Renderer_CreateSkinnedBuffer(view.rigVertCount, view.rigVerts))
        : Renderer_CreateBuffer(BufferType::Vertex, static_cast<uint32_t>(vertexBytes64), vertexData);
    BufferHandle ib = Renderer_CreateBuffer(
        BufferType::Index, static_cast<uint32_t>(indexBytes64), view.indices);
    if (vb == INVALID_BUFFER || ib == INVALID_BUFFER) {
        if (vb != INVALID_BUFFER) Renderer_DestroyBuffer(vb);
        if (ib != INVALID_BUFFER) Renderer_DestroyBuffer(ib);
        g_meshDecodeLastFailReason = 2;
        if (fromBlob)
            g_meshCreateAsyncStats.capRetry.fetch_add(1, std::memory_order_relaxed);
        return nullptr;
    }

    std::vector<std::string> blobNames;
    std::vector<const char*> namePtrs;
    if (view.jointCount) {
        if (!view.legacyJointNames) {
            blobNames.reserve(view.jointCount);
            for (uint32_t i = 0; i < view.jointCount; ++i) {
                const uint32_t begin = view.jointOffsets[i];
                const uint32_t end = view.jointOffsets[i + 1u];
                blobNames.emplace_back(view.jointNameBytes + begin, end - begin);
            }
        }
        namePtrs.reserve(view.jointCount);
        for (uint32_t i = 0; i < view.jointCount; ++i) {
            namePtrs.push_back(view.legacyJointNames
                ? (*view.legacyJointNames)[i].c_str()
                : blobNames[i].c_str());
        }
    }

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        vb, ib, view.indexCount,
        view.ranges, view.rangeCount,
        view.isRigged ? 1u : 0u,
        /*bind_shape*/ nullptr,
        view.jointCount,
        namePtrs.empty() ? nullptr : namePtrs.data(),
        view.invFloatCount ? view.invBind : nullptr,
        view.altFloatCount ? view.altInvBind : nullptr,
        /*medium*/ nullptr, /*low*/ nullptr, /*lowest*/ nullptr);
    if (!h) {
        Renderer_DestroyBuffer(vb);
        Renderer_DestroyBuffer(ib);
        g_meshDecodeLastFailReason = 3;
        return nullptr;
    }
    /* [R2] no generated-band registration: decode-time bands are deleted. [R3] a mesh created from its ladder
     * registers the ladder's coarser levels as identity lanes over this VB (ladder_register_lanes). */
    /* [residency review 9.1 -> R3] the resident numbering: the asset's own (HIGH) or the ladder's (level 0). The
     * occlusion filter may be drawn against this slot only when its own numbering hash equals this one. */
    h->main_ib_hash = mesh_numbering_hash(view.indices, view.indexCount,
                                          view.isRigged ? view.rigVertCount : view.staticVertCount);
    h->main_vert_count = view.isRigged ? view.rigVertCount : view.staticVertCount;   /* [MIP LANES] */
    mesh_buffers_set_main_range_vbase_impl(h, view.rangeBases, view.rangeCount);   /* [SPLIT65536] before register */
    if (view.isRigged && view.ladderHash != 0) ladder_register_lanes(h, view);
    else if (view.ladderCacheKey != 0) h->ladder_pending_key = view.ladderCacheKey;   /* [M10] before register; [STATIC] either class */
    accumulateMeshCreateGeometryDigest(view);
    if (fromBlob)
        g_meshCreateAsyncStats.uploadOk.fetch_add(1, std::memory_order_relaxed);
    emitMeshCreateWitness(mcpNowMs() - totalStartMs, view.isRigged ? 1 : 0);
    return h;
}

} // namespace

/* [LAZYBAND] phase 1b external entry point (2026-09-19, dC). The definition lives inside this file's
 * anonymous namespace, with internal linkage like every other band helper here; this wrapper gives it the
 * linkage mesh_decode.h declares so the render-thread refeed walk (engine_refeed_meshes_own) can call it. */
void r71_lazyband_drain_impl(uint32_t budget) { r71_lazyband_drain_ns(budget); }

/* ===================== [DEDUP C2 TOKENS] retire hook + per-frame emitter =====================
 * Contract: memory/_DSTAR_DEDUP_GATE_PREP_2026-09-21.md sections 7-12; parser
 * C:\dstar\workspace\dstar_c2_contract.ps1. Every name below is the pre-registered name with its
 * pre-registered meaning; the cumulative fields are cum* (monotone), liveBytes is a LEVEL.
 * The legacy names the brief quotes (attaches, band1, band2, idxBytes, bandAllocBytes,
 * bandLiveBytes, eqFail) are emitted beside their cum* twins with the SAME value -- the parser
 * treats any disagreement between twins as an instrument error, so they are computed once. */
uint64_t dedup_live_band_ib_bytes() {   /* [CHG] see mesh_cache.h */
    return g_dd.live1Ib.load(std::memory_order_relaxed) + g_dd.live2Ib.load(std::memory_order_relaxed);
}
/* [CHG3] retired lane IB bytes still in the index atlas: (destroy frame at retire, bytes), expired one destroy frame after the
 * FIF-deferred destroy (queue_buffer_for_destroy: not before retire + MESH_CACHE_FRAMES_IN_FLIGHT; drained every frame). */
static std::mutex g_lanePendMutex;
static std::deque<std::pair<uint64_t, uint64_t>> g_lanePend;
static uint64_t g_lanePendSum = 0;
static void lanePendPruneLocked(uint64_t cur) {
    while (!g_lanePend.empty() && g_lanePend.front().first + kDeferredDestroyRing + 1u <= cur) {
        g_lanePendSum -= g_lanePend.front().second;
        g_lanePend.pop_front();
    }
}
uint64_t ladder_lane_pending_free_bytes() {   /* [CHG3] see mesh_cache.h */
    std::lock_guard<std::mutex> lk(g_lanePendMutex);
    lanePendPruneLocked(mesh_cache_get_current_destroy_frame());
    return g_lanePendSum;
}
static std::atomic<LadderLaneAtlasHookFn> g_laneAtlasHook{nullptr};   /* [CHG3] the DLL draw builder's hook */
static std::atomic<void (*)()> g_laneYieldFinal{nullptr};
void ladder_lane_atlas_hook_register(LadderLaneAtlasHookFn hook, void (*emitFinal)()) {
    g_laneYieldFinal.store(emitFinal, std::memory_order_release);
    g_laneAtlasHook.store(hook, std::memory_order_release);
}
uint64_t ladder_lane_atlas_hook(uint64_t idxUsed, uint64_t idxCap, uint64_t vtxUsed, uint64_t vtxCap) {
    if (const LadderLaneAtlasHookFn fn = g_laneAtlasHook.load(std::memory_order_acquire)) return fn(idxUsed, idxCap, vtxUsed, vtxCap);
    return dedup_live_band_ib_bytes() + ladder_lane_pending_free_bytes();
}
void ladder_yield_emit_final() {
    if (void (*fn)() = g_laneYieldFinal.load(std::memory_order_acquire)) fn();
}
void dedup_band_lane_retired(int lane, const LODBuffersC_Internal& l,
                             uint32_t skinnedMatched, uint32_t nonriggedMatched, const char* why) {
    const bool swap = why && why[0] == 's';
    g_dd.retired.fetch_add(1, std::memory_order_relaxed);
    if (swap) g_dd.retiredSwap.fetch_add(1, std::memory_order_relaxed);
    g_dd.retiredMatchedSk.fetch_add(skinnedMatched, std::memory_order_relaxed);
    g_dd.retiredMatchedNr.fetch_add(nonriggedMatched, std::memory_order_relaxed);
    if (lane == 2) {
        g_dd.live2Vb.fetch_sub(l.dedup_vb_bytes, std::memory_order_relaxed);
        g_dd.live2Ib.fetch_sub(l.dedup_ib_bytes, std::memory_order_relaxed);
    } else {
        g_dd.live1Vb.fetch_sub(l.dedup_vb_bytes, std::memory_order_relaxed);
        g_dd.live1Ib.fetch_sub(l.dedup_ib_bytes, std::memory_order_relaxed);
    }
    if (l.dedup_ib_bytes) {   /* [CHG3] the IB leaves the atlas only at the deferred destroy */
        std::lock_guard<std::mutex> lk(g_lanePendMutex);
        const uint64_t cur = mesh_cache_get_current_destroy_frame();
        lanePendPruneLocked(cur);
        g_lanePend.emplace_back(cur, (uint64_t)l.dedup_ib_bytes);
        g_lanePendSum += l.dedup_ib_bytes;
    }
    /* One line per retire (render thread). skinnedMatched/nonriggedMatched are the committed records
     * this retire erased BY THE LANE'S OWN ib (release now removes band lanes before the main slot,
     * so a band's records are attributed to the band). A retire with 0 matches is normal for a lane
     * that was never drawn; the site-28 bug is "removes fire and NONE ever match", read over a leg. */
    /* [CHG4] a ladder lane DETACH (why=detach: ladder_lane_detach, the only caller) prints no per-retire line; it is counted
     * in [LADDER-CHURN] retire= (ladder_lane_detach_count). Every other retire class prints as before. */
    if (why && std::strcmp(why, "detach") == 0) return;
    /* [review C#3 10-14] release / swap retires are THROTTLED like every other line here (first 8, then every 256th): a TP
     * or an eviction storm retires thousands of laned meshes in a few frames, one printf + fflush each on the render thread.
     * The g_dd counters above carry the totals. */
    static std::atomic<uint64_t> s_rmLines{ 0 };
    const uint64_t rmN = s_rmLines.fetch_add(1, std::memory_order_relaxed);
    if (rmN >= 8 && (rmN & 255) != 0) return;
    std::fprintf(stdout, "[DEDUP-RM] lane=%d gen=%u why=%s space=%s skinnedMatched=%u nonriggedMatched=%u vbBytes=%u ibBytes=%u\n",
                 lane, (unsigned)l.slot_gen, why ? why : "?", l.dedup_identity ? "identity" : "own",
                 (unsigned)skinnedMatched, (unsigned)nonriggedMatched,
                 (unsigned)l.dedup_vb_bytes, (unsigned)l.dedup_ib_bytes);
    std::fflush(stdout);
}

static void dedup_emit_sum(uint32_t frame, const char* when) {
    const auto ld = [](const std::atomic<uint64_t>& a) { return (unsigned long long)a.load(std::memory_order_relaxed); };
    const unsigned long long att = ld(g_dd.attaches), b1 = ld(g_dd.band1), b2 = ld(g_dd.band2);
    const unsigned long long vb = ld(g_dd.vbBytes), ib = ld(g_dd.ibBytes);
    const unsigned long long alloc = vb + ib, eqf = ld(g_dd.eqFail);
    const unsigned long long l1v = ld(g_dd.live1Vb), l1i = ld(g_dd.live1Ib), l2v = ld(g_dd.live2Vb), l2i = ld(g_dd.live2Ib);
    const unsigned long long live = l1v + l1i + l2v + l2i;
    std::fprintf(stdout,
        "[DEDUP-BAND-SUM] frame=%u when=%s cumAttaches=%llu cumBand1=%llu cumBand2=%llu cumIdxBytes=%llu"
        " cumBandAllocBytes=%llu cumEqFail=%llu liveBytes=%llu cumVbBytes=%llu cumIbBytes=%llu"
        " cumBand1Vb=%llu cumBand1Ib=%llu cumBand2Vb=%llu cumBand2Ib=%llu"
        " attaches=%llu band1=%llu band2=%llu idxBytes=%llu bandAllocBytes=%llu bandLiveBytes=%llu eqFail=%llu"
        " vbBytesAvoided=%llu identity=%llu ownVb=%llu refusedByBudget=%llu retired=%llu retiredSwap=%llu"
        " verbatimOp=%d genlodOp=%d\n",
        (unsigned)frame, when, att, b1, b2, ib, alloc, eqf, live, vb, ib,
        ld(g_dd.b1Vb), ld(g_dd.b1Ib), ld(g_dd.b2Vb), ld(g_dd.b2Ib),
        att, b1, b2, ib, alloc, live, eqf,
        ld(g_dd.vbAvoided), ld(g_dd.identity), ld(g_dd.ownVb), ld(g_dd.refusedByBudget),
        ld(g_dd.retired), ld(g_dd.retiredSwap),
        dedupVerbatimEnabled() ? 1 : 0, r71_genlod_op_enabled() ? 1 : 0);
    std::fprintf(stdout, "[DEDUP-MEM] frame=%u lane=1 liveBytes=%llu allocBytes=%llu liveVb=%llu liveIb=%llu\n",
                 (unsigned)frame, l1v + l1i, ld(g_dd.b1Vb) + ld(g_dd.b1Ib), l1v, l1i);
    std::fprintf(stdout, "[DEDUP-MEM] frame=%u lane=2 liveBytes=%llu allocBytes=%llu liveVb=%llu liveIb=%llu\n",
                 (unsigned)frame, l2v + l2i, ld(g_dd.b2Vb) + ld(g_dd.b2Ib), l2v, l2i);
    std::fprintf(stdout, "[DEDUP-EQ] frame=%u checked=%llu fail=%llu marginSum=%llu\n",
                 (unsigned)frame, ld(g_dd.eqChecked), eqf, ld(g_dd.eqMargin));
    uint64_t dw[5];
    for (int i = 0; i < 5; ++i) dw[i] = g_dedupDrawWitness[i].load(std::memory_order_relaxed);
    std::fprintf(stdout, "[DEDUP-DRAW] frame=%u bandIdentDraws=%llu bandOwnDraws=%llu highDraws=%llu bindMismatch=%llu"
                         " contentGenRefused=%llu lazyStaleDrop=%llu bandsOwnDistance=%d"
                         " rmSkinnedMatched=%llu rmNonriggedMatched=%llu\n",
                 (unsigned)frame, (unsigned long long)dw[0], (unsigned long long)dw[1],
                 (unsigned long long)dw[2], (unsigned long long)dw[3], (unsigned long long)dw[4],
                 ld(g_dd.lazyStaleDrop), dedup_bands_own_distance_enabled() ? 1 : 0,
                 ld(g_dd.retiredMatchedSk), ld(g_dd.retiredMatchedNr));
    std::fprintf(stdout, "[DEDUP-PRODUCER] frame=%u verbatimOp=%d genlodOp=%d qemIdentity=%llu qemCompact=%llu"
                         " qemRefused=%llu gpuWeld=%llu cpuWeld=%llu cacheHit=%llu collapses=%llu keptU=%llu keptV=%llu"
                         " recordMismatch=%llu\n",
                 (unsigned)frame, dedupVerbatimEnabled() ? 1 : 0, r71_genlod_op_enabled() ? 1 : 0,
                 ld(g_dd.prodQemIdentity), ld(g_dd.prodQemCompact), ld(g_dd.prodRefused),
                 ld(g_dd.prodGpuWeld), ld(g_dd.prodCpuWeld), ld(g_dd.prodCacheHit),
                 ld(g_dd.vCollapses), ld(g_dd.vKeptU), ld(g_dd.vKeptV), ld(g_dd.vRecordMismatch));
    std::fprintf(stdout, "[LADDER-CREATE] frame=%u tier=%d hitBlobs=%llu created=%llu refused=%llu mediumLanes=%llu lowLanes=%llu"
                         " laneRefused=%llu dormantHits=%llu | [LADDER-DRAW] noDist=%llu level0=%llu medium=%llu low=%llu"
                         " | sel coarser=%llu finer=%llu retained=%llu unknown=%llu budgetPx=%s\n",
                 (unsigned)frame, ladder_pool::tier(),
                 ld(g_ladderCreate[0]), ld(g_ladderCreate[1]), ld(g_ladderCreate[2]), ld(g_ladderCreate[3]),
                 ld(g_ladderCreate[4]), ld(g_ladderCreate[5]), ld(g_ladderDormantHits),
                 ld(g_ladderDraw[0]), ld(g_ladderDraw[1]), ld(g_ladderDraw[2]), ld(g_ladderDraw[3]),
                 ld(g_ladderHyst[0]), ld(g_ladderHyst[1]), ld(g_ladderHyst[2]), ld(g_ladderHyst[3]),
                 ladder_pool::selector_budget_note());
    std::fprintf(stdout, "[OCCL-NUMBERING] frame=%u fix=%d jobs=%llu ladderVariant=%llu installedLadder=%llu drawMatched=%llu"
                         " drawRefused=%llu drawMisnumbered=%llu\n",
                 (unsigned)frame, occl_numbering_fix_enabled() ? 1 : 0,
                 ld(g_occlNum[0]), ld(g_occlNum[1]), ld(g_occlNum[2]), ld(g_occlNum[3]), ld(g_occlNum[4]), ld(g_occlNum[5]));
    /* THE HEADLINE: resident mesh vertex bytes, main + band, measured at the allocator over every
     * live HOT handle at this instant (not a counter -- a walk, so it cannot drift from the truth). */
    DedupResidentWalk w{};
    mesh_cache_dedup_resident_walk(&w);
    const unsigned long long bandVb = (unsigned long long)(w.band1VbBytes + w.band2VbBytes);
    const unsigned long long bandIb = (unsigned long long)(w.band1IbBytes + w.band2IbBytes);
    std::fprintf(stdout, "[DEDUP-RESIDENT] frame=%u handles=%llu hot=%llu rigged=%llu mainVbBytes=%llu mainVbRiggedBytes=%llu"
                         " band1VbBytes=%llu band1IbBytes=%llu band2VbBytes=%llu band2IbBytes=%llu bandVbBytes=%llu bandIbBytes=%llu"
                         " residentMeshVbBytes=%llu residentMeshBytesWithBandIb=%llu band1Lanes=%llu band2Lanes=%llu"
                         " band1Identity=%llu band2Identity=%llu unmeasured=%llu lockedByBands=%llu\n",
                 (unsigned)frame, (unsigned long long)w.handles, (unsigned long long)w.hot, (unsigned long long)w.rigged,
                 (unsigned long long)w.mainVbBytes, (unsigned long long)w.mainVbRiggedBytes,
                 (unsigned long long)w.band1VbBytes, (unsigned long long)w.band1IbBytes,
                 (unsigned long long)w.band2VbBytes, (unsigned long long)w.band2IbBytes, bandVb, bandIb,
                 (unsigned long long)w.mainVbBytes + bandVb, (unsigned long long)w.mainVbBytes + bandVb + bandIb,
                 (unsigned long long)w.band1Lanes, (unsigned long long)w.band2Lanes,
                 (unsigned long long)w.band1Identity, (unsigned long long)w.band2Identity,
                 (unsigned long long)w.unmeasured, (unsigned long long)w.lockedByBands);
    std::fflush(stdout);
}

static uint32_t g_dedupLastTickFrame = UINT32_MAX;
/* [review C#4 10-14] the tick's 9 lines + fflush + the resident walk (every live handle under g_live_mesh_mutex, 1-5 atlas
 * queries each) are pure instrumentation on the render thread. STILL DEFAULT ON for now: the Thursday gate's scorers (lane M
 * census / s_score) parse the per-tick lines; OPENGIRL_DEDUP_TICK=0 turns them off. PRE-MERGE ITEM: make it opt-in once the
 * gate is read (the walk is a recurring render-thread spike, review C#4). The counters keep counting and the shutdown
 * summary (dedup_emit_sum_final) always prints. */
static bool dedupTickEnabled() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_DEDUP_TICK"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
void dedup_frame_tick(uint32_t frameCount) {
    /* Every 120 frames, and never twice for one frame number (engine_refeed_meshes_own can be
     * entered more than once per frame on some paths). Frame 0 emits too, so presence is
     * established before any attach. */
    if (frameCount % 120u != 0u || frameCount == g_dedupLastTickFrame) return;
    g_dedupLastTickFrame = frameCount;               /* kept when OFF too: the final line carries the last tick's frame */
    if (!dedupTickEnabled()) return;
    dedup_emit_sum(frameCount, "tick");
}
void dedup_emit_sum_final() {
    dedup_emit_sum(g_dedupLastTickFrame == UINT32_MAX ? 0u : g_dedupLastTickFrame, "final");
}

// Thin render-thread wrapper: CPU decode (LOD_FIRST_AVAILABLE) + GPU buffer
// creation + skin marshalling. Byte-identical output to the pre-refactor inline
// path; the expensive parse/dequant/merge now lives in decode_asset_to_cpu so the
// occlusion worker can reuse it off-thread.

MeshBuffersC_S* mesh_buffers_create_from_asset_impl(const unsigned char* asset,
                                                    unsigned int len) {
    g_meshCreateAsyncStats.rawEngineApply.fetch_add(1, std::memory_order_relaxed);
    g_meshDecodeLastFailReason = 0;
    // R47 Stage-1 instrument: reset the thread-local sub-cost accumulator, then time decode.
    g_meshCreateProfile.reset();
    const double _mcT0 = mcpNowMs();
    CpuMesh m;
    const double _mcDecodeA = mcpNowMs();
    bool _mcDecodeOk = decode_asset_to_cpu(asset, len, LOD_FIRST_AVAILABLE | LOD_ALLOW_RUNS, -1, m);   /* [SPLIT65536] */
    g_meshCreateProfile.decodeMs = mcpNowMs() - _mcDecodeA;
    if (!_mcDecodeOk) {
        // Stage granularity: 10=header, 11=skin, 12=no decodable LOD,
        // 13=merge-guard overflow on every LOD (all terminal classes).
        g_meshDecodeLastFailReason =
            (g_cpuDecodeFailStage >= 10 && g_cpuDecodeFailStage <= 13)
                ? g_cpuDecodeFailStage : 10;
        return nullptr;
    }

    MeshCreatePackView step3View{};
    if (!meshCreateView(m, step3View)) {
        g_meshDecodeLastFailReason = 13;
        return nullptr;
    }
    return meshBuffersCreateFromCpuView(
        step3View, _mcT0, g_meshCreateProfile.decodeMs, false);

#if 0  // Replaced above by the shared Step-3 PIN_RENDER upload body.
    if (m.isRigged) {
        // create GPU buffers (84B-stride VB)
        const uint32_t vBytes = (uint32_t)(m.rigVerts.size() * sizeof(SkinnedPBRVertex));  // 84 each
        const uint32_t iBytes = (uint32_t)(m.idx.size() * sizeof(uint16_t));
        BufferHandle vb = Renderer_CreateBuffer(BufferType::Vertex, vBytes, m.rigVerts.data());
        BufferHandle ib = Renderer_CreateBuffer(BufferType::Index,  iBytes, m.idx.data());
        if (vb == INVALID_BUFFER || ib == INVALID_BUFFER) {
            if (vb != INVALID_BUFFER) Renderer_DestroyBuffer(vb);
            if (ib != INVALID_BUFFER) Renderer_DestroyBuffer(ib);
            g_meshDecodeLastFailReason = 2;   // capacity (atlas full) — retryable
            return nullptr;
        }

        // skin marshalling: clamp count = min(nNames, nInvBind[, nAlt]); pass RAW
        // joint names (un-remapped) + wire-flat matrices. Mirrors withSkinInfoC.
        const size_t nNames   = m.jointNames.size();
        const size_t nInvBind = m.hasInvBind ? (m.invBind.size() / 16) : 0;
        size_t jc = std::min(nNames, nInvBind);
        if (m.hasAlt) jc = std::min(jc, m.altInvBind.size() / 16);

        std::vector<const char*> namePtrs;
        const char* const* namesArg = nullptr;
        if (jc > 0) {
            namePtrs.reserve(jc);
            for (size_t i = 0; i < jc; ++i) namePtrs.push_back(m.jointNames[i].c_str());
            namesArg = namePtrs.data();
        }
        const float* invArg = (jc > 0 && m.hasInvBind) ? m.invBind.data()    : nullptr;
        const float* altArg = (jc > 0 && m.hasAlt)     ? m.altInvBind.data() : nullptr;

        MeshBuffersC_S* h = mesh_buffers_create_impl(
            vb, ib, (uint32_t)m.idx.size(),
            m.ranges.data(), (uint32_t)m.ranges.size(),
            /*is_rigged*/ 1u,
            /*bind_shape*/ nullptr,                 // BSM baked into verts (has_bsm=0)
            /*skin_joint_count*/ (uint32_t)jc,
            /*names*/ namesArg,
            /*inv_bind*/ invArg,
            /*alt_inv_bind*/ altArg,
            /*medium*/ nullptr, /*low*/ nullptr, /*lowest*/ nullptr);
        if (!h) {
            Renderer_DestroyBuffer(vb);
            Renderer_DestroyBuffer(ib);
            g_meshDecodeLastFailReason = 3;
            return nullptr;
        }
        emitMeshCreateWitness(mcpNowMs() - _mcT0, /*rigged=*/1);
        return h;
    }

    // --- non-rigged (52B) ---
    const uint32_t vBytes = (uint32_t)(m.staticVerts.size() * sizeof(PBRVertex));   // 52 each
    const uint32_t iBytes = (uint32_t)(m.idx.size() * sizeof(uint16_t));
    BufferHandle vb = Renderer_CreateBuffer(BufferType::Vertex, vBytes, m.staticVerts.data());
    BufferHandle ib = Renderer_CreateBuffer(BufferType::Index,  iBytes, m.idx.data());
    if (vb == INVALID_BUFFER || ib == INVALID_BUFFER) {
        if (vb != INVALID_BUFFER) Renderer_DestroyBuffer(vb);
        if (ib != INVALID_BUFFER) Renderer_DestroyBuffer(ib);
        g_meshDecodeLastFailReason = 2;   // capacity (atlas full) — retryable
        return nullptr;
    }
    MeshBuffersC_S* h = mesh_buffers_create_impl(
        vb, ib, (uint32_t)m.idx.size(),
        m.ranges.data(), (uint32_t)m.ranges.size(),
        /*is_rigged*/ 0u,
        /*bind_shape*/ nullptr,
        /*skin_joint_count*/ 0u, /*names*/ nullptr,
        /*inv_bind*/ nullptr, /*alt_inv_bind*/ nullptr,
        /*medium*/ nullptr, /*low*/ nullptr, /*lowest*/ nullptr);
    emitMeshCreateWitness(mcpNowMs() - _mcT0, /*rigged=*/0);
    return h;
#endif
}

// Step-3 render half: production structural/audit validation, zero-copy view,
// then the shared PIN_RENDER upload body. It never calls decode_asset_to_cpu.
MeshBuffersC_S* mesh_buffers_create_from_blob_impl(const uint8_t* blob,
                                                   uint32_t len) noexcept {
    g_meshDecodeLastFailReason = 0;
    try {
        const double totalStart = mcpNowMs();
        uint32_t reason = 13u;
        g_meshCreateAsyncStats.applyAttempts.fetch_add(1, std::memory_order_relaxed);
        const int32_t validation =
            validateMeshCreateBlobStructure(blob, len, &reason);
        if (validation == MESH_CREATE_BLOB_CORRUPT) {
            g_meshDecodeLastFailReason = 13;
            return nullptr;
        }
        MeshCreateBlobHeader h{};
        std::memcpy(&h, blob, sizeof(h));
        if (!verifyMeshCreateAudit(blob, h, validation)) {
            g_meshDecodeLastFailReason = 13;
            return nullptr;
        }
        if (validation == MESH_CREATE_BLOB_FAILURE) {
            g_meshDecodeLastFailReason = static_cast<int>(reason);
            return nullptr;
        }
        MeshCreatePackView view{};
        meshCreateViewFromBlob(blob, h, view);
        return meshBuffersCreateFromCpuView(view, totalStart, 0.0, true);
    } catch (...) {
        g_meshDecodeLastFailReason = 13;
        return nullptr;
    }
}

// Fused on-demand LOD swap, fully off the GHC heap (2026-06-13, ~10GB cold-load
// ARR_WORDS-torrent fix): decode the EXACT targetLevel (0=high..3=lowest) into a
// CpuMesh (C++ vectors, never a GHC-heap VS.Vector), guard merged-submesh-count ==
// expectedHighCount + no empty range (mirrors decodeAndSwapLOD's guards), create the
// GPU VB/IB, then call the EXISTING mesh_buffers_swap_active_lod_impl (FIF-defers the
// OLD buffers). Skin info on the handle is UNTOUCHED — the swap impl only replaces
// VB/IB+ranges, never h->skin_info, so the LOD correctly shares the original mesh's
// joint table / inverse-bind (this entry does NOT re-marshal skin). Render thread only.
//   ret 0 = swapped; 1 = retry (truncated/mid-write asset OR atlas-capacity);
//   2 = incompatible (target LOD absent/empty / submesh count != HIGH / empty range).
// ---- Async LOD-swap pipeline (2026-06-24): the decode HALF (off-thread-safe) -----
// Pure bytes -> CpuMesh*. NO handle / GPU / render-thread state touched (the same
// guarantee decode_asset_to_cpu gives the occlusion worker). The thread_local
// g_cpuDecodeFailStage is read HERE, in the worker, so the retry/incompat split is
// captured on the decoding thread (it would be a stale read on the render thread).
// SYMMETRIC `new`/`delete`: this `new`s; lod_upload_and_swap (or the caller) `delete`s.
// [LOD-CHEAP-MED lane-HP 11-18] PER-SUBMESH AREA GUARD + NO-GAIN SKIP, on every creator-LOD decode above HIGH.
// Under the default config (CREATOR LODS OUT on) the only level > 0 dispatch is the cheap-avatar MEDIUM cap
// (evict_stage.cpp), which an EMPTY over-budget set never arms, so at the default budget this never runs.
// AREA (09-26 FIX SPEC, memory/_LEGBANDS_LUER_BoxName_NOREPRO_2026-09-26.md): refuse if any submesh holding >= 1 % of
// the mesh's HIGH area keeps < OPENGIRL_LOD_AREA_FLOOR (default 0.5; 0 = off) of its own HIGH area. Area, not
// triangles: a real LOD cuts triangles 3-10x at equal area, a broken one (luer's legs) keeps ~0.
// NO-GAIN: skip if the LOD keeps > OPENGIRL_LOD_NOGAIN (default 0.8; >= 1 = off) of HIGH's indices.
// Both return 2 = incompatible, so mesh_lod_outcome locks the mesh at HIGH (no re-dispatch).
// PIN: FREE. C++ over the caller-owned asset bytes on the decode worker, POD in / POD out; the counters are
// relaxed atomics read by the [LOD-CHEAP-MED] line (draw_builder.cpp). No handle, lock, thunk or GPU state.
static std::atomic<uint64_t> g_cmAreaDecodes{0}, g_cmAreaRefused{0}, g_cmOtherRefused{0}, g_cmNoGain{0}, g_cmSwaps{0};
static float cmEnvF(const char* name, float def) {
    const char* e = og_getenv(name);
    return (e && *e) ? static_cast<float>(std::atof(e)) : def;
}
static float cmAreaFloor() { static const float v = cmEnvF("OPENGIRL_LOD_AREA_FLOOR", 0.5f); return v; }
static float cmNoGain()    { static const float v = cmEnvF("OPENGIRL_LOD_NOGAIN", 0.8f);      return v; }
// [CM-W1 lane-HP 11-19] W1 DROPPED-JOINT guard (G3 guard probe WINNER, Envy READ 682D7D69; engine-semantics re-run
// GUARD_PROBE_ENG 57F04B04, 0 flips): refuse a rigged level > 0 decode if some OUR joint k has wmaxHIGH(k) >= 0.25 and
// wmaxLOD(k) < 0.25 * wmaxHIGH(k). wmax(k) = largest stored weight on k over the 4 influences of every vertex used by a
// whole triangle (index walk as cmRangeAreas). rigVerts carry OUR joint (buildJointRemap, unknown name -> 0) and the
// stored weight (defaultBoneWeight when a submesh has no usable weights, the useW test in the rigged merge).
// Default ON; OPENGIRL_LOD_W1=0 = off (opt-OUT). PIN: FREE (same decode worker, same POD in / POD out as cmGuard).
static std::atomic<uint64_t> g_cmW1Evals{0}, g_cmW1Refused{0};
static bool cmW1On() { static const bool v = cmEnvF("OPENGIRL_LOD_W1", 1.0f) != 0.0f; return v; }
static void cmJointWmax(const CpuMesh& m, float (&w)[256]) {
    for (float& x : w) x = 0.0f;
    const size_t nv = m.rigVerts.size();
    for (size_t r = 0; r < m.ranges.size(); ++r) {
        const size_t base = cpu_mesh_range_base(m, r);
        const int64_t s = m.ranges[r].start_index, n = m.ranges[r].index_count;
        if (s < 0 || n <= 0 || static_cast<size_t>(s + n) > m.idx.size()) continue;
        for (int64_t i = s; i + 2 < s + n; i += 3) {
            const size_t c[3] = { base + m.idx[i], base + m.idx[i + 1], base + m.idx[i + 2] };
            if (c[0] >= nv || c[1] >= nv || c[2] >= nv) continue;
            for (size_t v : c) {
                const SkinnedPBRVertex& sv = m.rigVerts[v];
                for (int k = 0; k < 4; ++k) {
                    const uint32_t j = sv.jointIndices[k];
                    if (j < 256 && sv.jointWeights[k] > w[j]) w[j] = sv.jointWeights[k];
                }
            }
        }
    }
}
static uint32_t cmFnv1a(const unsigned char* p, unsigned int len) {
    uint32_t h = 2166136261u;
    for (unsigned int i = 0; i < len; ++i) { h ^= p[i]; h *= 16777619u; }
    return h;
}
// True when W1 fires. ONE [CM-W1] line per evaluation = the parity tag: the decode worker gets bytes only (no asset id),
// so the line carries FNV-1a 32 of the asset bytes + len; the parity reader hashes the leg's .mesh files to join the id.
// j = the lowest firing OUR-joint index (-1 = none), n = how many joints fire.
static bool cmW1Fires(const unsigned char* asset, unsigned int len, const CpuMesh& hi, const CpuMesh& lod, int32_t level) {
    float wh[256], wl[256];
    cmJointWmax(hi, wh); cmJointWmax(lod, wl);
    int first = -1, nFire = 0;
    for (int k = 0; k < 256; ++k)
        if (wh[k] >= 0.25f && wl[k] < 0.25f * wh[k]) { if (first < 0) first = k; ++nFire; }
    g_cmW1Evals.fetch_add(1, std::memory_order_relaxed);
    std::printf("[CM-W1] h=%08x len=%u lvl=%d fire=%d n=%d j=%d wH=%.4f wM=%.4f\n", cmFnv1a(asset, len), len, (int)level,
                first >= 0 ? 1 : 0, nFire, first, first >= 0 ? wh[first] : 0.0f, first >= 0 ? wl[first] : 0.0f);
    return first >= 0;
}
static void cmRangeAreas(const CpuMesh& m, std::vector<double>& out) {
    out.assign(m.ranges.size(), 0.0);
    const size_t nv = m.isRigged ? m.rigVerts.size() : m.staticVerts.size();
    for (size_t r = 0; r < m.ranges.size(); ++r) {
        const size_t base = cpu_mesh_range_base(m, r);
        const int64_t s = m.ranges[r].start_index, n = m.ranges[r].index_count;
        if (s < 0 || n <= 0 || static_cast<size_t>(s + n) > m.idx.size()) continue;
        double a = 0.0;
        for (int64_t i = s; i + 2 < s + n; i += 3) {
            const size_t ia = base + m.idx[i], ib = base + m.idx[i + 1], ic = base + m.idx[i + 2];
            if (ia >= nv || ib >= nv || ic >= nv) continue;
            const float* p0 = m.isRigged ? m.rigVerts[ia].pos : m.staticVerts[ia].pos;
            const float* p1 = m.isRigged ? m.rigVerts[ib].pos : m.staticVerts[ib].pos;
            const float* p2 = m.isRigged ? m.rigVerts[ic].pos : m.staticVerts[ic].pos;
            const double ux = p1[0] - p0[0], uy = p1[1] - p0[1], uz = p1[2] - p0[2];
            const double vx = p2[0] - p0[0], vy = p2[1] - p0[1], vz = p2[2] - p0[2];
            const double cx = uy * vz - uz * vy, cy = uz * vx - ux * vz, cz = ux * vy - uy * vx;
            a += 0.5 * std::sqrt(cx * cx + cy * cy + cz * cz);
        }
        out[r] = a;
    }
}
// 0 = accept; 1 = retry (HIGH read truncated, as the LOD's own decode); 2 = refuse / skip.
// Order: area, no-gain, then W1 (W1 is evaluated + printed first, so every rigged row gets its line, but the area /
// no-gain counters keep their meaning; w1Refused counts only rows W1 alone refuses).
static int32_t cmGuard(const unsigned char* asset, unsigned int len, const CpuMesh& lod, int32_t level) {
    const float floorF = cmAreaFloor(), ng = cmNoGain();
    const bool w1 = cmW1On() && lod.isRigged;
    if (!(floorF > 0.0f) && !(ng < 1.0f) && !w1) return 0;
    g_cmAreaDecodes.fetch_add(1, std::memory_order_relaxed);
    CpuMesh hi;
    if (!decode_asset_to_cpu(asset, len, LOD_EXACT_LEVEL | LOD_ALLOW_RUNS, 0, hi)) {
        const int st = g_cpuDecodeFailStage;
        if (st == 10 || st == 11) return 1;
        g_cmOtherRefused.fetch_add(1, std::memory_order_relaxed);
        return 2;
    }
    if (hi.ranges.size() != lod.ranges.size()) { g_cmOtherRefused.fetch_add(1, std::memory_order_relaxed); return 2; }
    const bool w1Fire = w1 && hi.isRigged && cmW1Fires(asset, len, hi, lod, level);
    if (floorF > 0.0f) {
        std::vector<double> ah, al;
        cmRangeAreas(hi, ah); cmRangeAreas(lod, al);
        double tot = 0.0;
        for (double a : ah) tot += a;
        if (tot > 0.0)
            for (size_t r = 0; r < ah.size(); ++r)
                if (ah[r] >= 0.01 * tot && al[r] < static_cast<double>(floorF) * ah[r]) {
                    g_cmAreaRefused.fetch_add(1, std::memory_order_relaxed);
                    return 2;
                }
    }
    if (ng < 1.0f && !hi.idx.empty() &&
        static_cast<double>(lod.idx.size()) > static_cast<double>(ng) * static_cast<double>(hi.idx.size())) {
        g_cmNoGain.fetch_add(1, std::memory_order_relaxed);
        return 2;
    }
    if (w1Fire) { g_cmW1Refused.fetch_add(1, std::memory_order_relaxed); return 2; }
    return 0;
}
void lod_cheapmed_note_swap() { g_cmSwaps.fetch_add(1, std::memory_order_relaxed); }
void lod_cheapmed_counters(uint64_t* out7) {
    if (!out7) return;
    out7[0] = g_cmSwaps.load(std::memory_order_relaxed);
    out7[1] = g_cmAreaDecodes.load(std::memory_order_relaxed);
    out7[2] = g_cmAreaRefused.load(std::memory_order_relaxed);
    out7[3] = g_cmNoGain.load(std::memory_order_relaxed);
    out7[4] = g_cmOtherRefused.load(std::memory_order_relaxed);
    out7[5] = g_cmW1Evals.load(std::memory_order_relaxed);
    out7[6] = g_cmW1Refused.load(std::memory_order_relaxed);
}
CpuMesh* lod_decode_to_cpu_impl(const unsigned char* asset, unsigned int len,
                                int32_t targetLevel, int32_t* out_status) {
    if (out_status) *out_status = 1;        // default: retry (covers all early outs)
    if (!asset || len < 32) return nullptr; // truncated/too-small cold-load file -> RETRY
    if (targetLevel < 0 || targetLevel > 3) { if (out_status) *out_status = 2; return nullptr; }

    CpuMesh* m = new CpuMesh();
    // decode_asset_to_cpu NEVER throws (returns false on any parse/inflate/guard
    // failure) — that IS the crash-guard the Haskell 'try'/'evaluate' provided. A
    // truncated mid-write file makes decodeLOD's inflate fail -> false (stage 10/11).
    /* [SPLIT65536] a split level travels to lod_upload_and_swap, which installs its bases with the swap */
    if (!decode_asset_to_cpu(asset, len, LOD_EXACT_LEVEL | LOD_ALLOW_RUNS, (int)targetLevel, *m)) {
        // stage 10=header / 11=skin (a truncated read can fail here) -> RETRY;
        // stage 12=LOD absent / 13=merge-guard (structural) -> INCOMPATIBLE.
        // Mirrors the Haskell DecRetry vs DecIncompat split (a Zlib throw -> SwapRetry,
        // a count/structure mismatch -> SwapIncompatible).
        const int st = g_cpuDecodeFailStage;
        if (out_status) *out_status = (st == 10 || st == 11) ? 1 : 2;
        delete m;                           // SYMMETRIC: no partial CpuMesh escapes
        return nullptr;
    }
    if (targetLevel > 0) {                  // [LOD-CHEAP-MED] area guard + no-gain skip (see cmGuard)
        const int32_t g = cmGuard(asset, len, *m, targetLevel);
        if (g != 0) { if (out_status) *out_status = g; delete m; return nullptr; }
    }
    // VQUANT: quantise on this worker so lod_upload_and_swap (render thread) only copies.
    if (m->isRigged && !m->rigVerts.empty() && skinPrepackOffThread()) {
        m->rigGpu.resize(m->rigVerts.size() * size_t(skinnedGpuStride()));
        packSkinnedVerticesForGpu(m->rigVerts.data(), uint32_t(m->rigVerts.size()), m->rigGpu.data());
    }
    if (out_status) *out_status = 0;        // ok — caller owns *m
    return m;
}

// ---- Async LOD-swap pipeline: the upload+splice HALF (RENDER-THREAD ONLY) ---------
// OWNS m: ALWAYS `delete m` before returning, on every path. Validates the decoded
// ranges against the LIVE handle (BLOCKER GAP6), creates the GPU buffers, and splices.
//   0 = swapped; 1 = retry (atlas-capacity); 2 = incompatible (range/structure mismatch).
int32_t lod_upload_and_swap(MeshBuffersC_S* h, CpuMesh* m, uint32_t expectedHighCount, int32_t targetLevel) {
    if (!m) return 2;                       // contract violation (caller bug) — nothing to free
    if (!h) { delete m; return 2; }         // handle gone -> permanent; free the orphan decode

    // Guard 1 (GAP6, HANDLE-LIVE): merged submesh count must equal the CURRENT handle's
    // submesh_count (per-face TE binding indexes textures by submesh position). Validating
    // the live h->submesh_count — NOT just the job-captured expectedHighCount — defeats a
    // count-mismatched re-promoted handle splicing ranges that mis-index its live TE
    // bindings. expectedHighCount is still checked: a divergence between it and the live
    // count means the handle changed shape mid-flight -> reject.
    const uint32_t liveCount = m ? (uint32_t)m->ranges.size() : 0u;
    if (liveCount != h->submesh_count || liveCount != expectedHighCount) { delete m; return 2; }
    // Guard 2: no EMPTY range (indexCount==0) — that face would vanish (mirrors the
    // Haskell any((==0).snd) (dlRanges dl)).
    for (const MeshBuffersRange_C& r : m->ranges) { if (r.index_count == 0) { delete m; return 2; } }
    if (m->idx.empty()) { delete m; return 2; }

    // Create the new GPU buffers (same stride logic as create-from-asset: 84B rigged /
    // 52B static). decode populates exactly one of rigVerts/staticVerts per isRigged.
    uint32_t vBytes, iBytes; const void* vData;
    if (m->isRigged) {
        vBytes = (uint32_t)(m->rigVerts.size() * sizeof(SkinnedPBRVertex)); // 84
        vData  = m->rigVerts.data();
    } else {
        vBytes = (uint32_t)(m->staticVerts.size() * sizeof(PBRVertex));     // 52
        vData  = m->staticVerts.data();
    }
    iBytes = (uint32_t)(m->idx.size() * sizeof(uint16_t));
    BufferHandle vb = !m->isRigged ? Renderer_CreateBuffer(BufferType::Vertex, vBytes, vData)
        : (m->rigGpu.size() == m->rigVerts.size() * size_t(skinnedGpuStride()) && !m->rigGpu.empty())
            ? Renderer_CreateSkinnedBufferPacked(static_cast<uint32_t>(m->rigVerts.size()), m->rigGpu.data())   // VQUANT: packed off-thread
            : Renderer_CreateSkinnedBuffer(static_cast<uint32_t>(m->rigVerts.size()), m->rigVerts.data());
    BufferHandle ib = Renderer_CreateBuffer(BufferType::Index,  iBytes, m->idx.data());
    if (vb == INVALID_BUFFER || ib == INVALID_BUFFER) {
        if (vb != INVALID_BUFFER) Renderer_DestroyBuffer(vb);
        if (ib != INVALID_BUFFER) Renderer_DestroyBuffer(ib);
        delete m;
        return 1;   // atlas full (capacity) — retryable (matches create path reason==2)
    }

    // Splice into the resident main slot: copies ranges, FIF-defers OLD vb/ib, frees
    // OLD ranges, re-stamps main_slot_stamp_frame, leaves skin_info UNTOUCHED.
    const int32_t sr = mesh_buffers_swap_active_lod_impl(
        h, (BufferHandle_C)vb, (BufferHandle_C)ib, (uint32_t)m->idx.size(),
        m->ranges.data(), (uint32_t)m->ranges.size(), targetLevel);
    if (sr != 0) {
        // swap returns -1 only on null h / zero buffers — impossible here (h!=null,
        // vb/ib just created non-zero). Defensive: the swap did NOT adopt vb/ib, so
        // destroy the orphaned new buffers (else every reject leaks a VB+IB).
        Renderer_DestroyBuffer(vb);
        Renderer_DestroyBuffer(ib);
        delete m;
        return 1;
    }
    /* [residency review 9.1] the swapped-in main slot's numbering (an artist LOD, the asset's own numbering) */
    h->main_ib_hash = mesh_numbering_hash(m->idx.data(), m->idx.size(),
                                          m->isRigged ? m->rigVerts.size() : m->staticVerts.size());
    /* [SPLIT65536] the swap cleared the bases; a split level installs its own, in the same render-thread call, so the draw
     * registry's refold (main_content_gen moved) reads them */
    mesh_buffers_set_main_range_vbase_impl(h, m->rangeBase.empty() ? nullptr : m->rangeBase.data(),
                                           (uint32_t)m->ranges.size());
    delete m;                               // ALWAYS: m's data was COPIED into GPU buffers + ranges
    return 0;
}

// ---- The original FUSED entry, now decode->upload (sync + cache-hit paths) --------
// Zero behavior change: shares the exact back-half via lod_upload_and_swap, so the
// async and synchronous paths can never drift. expectedHighCount is the caller's
// contract (sync path: the resident HIGH submesh count) — passed straight through.
int32_t mesh_buffers_swap_active_lod_from_asset_impl(
        MeshBuffersC_S* h, const unsigned char* asset, unsigned int len,
        int32_t targetLevel, uint32_t expectedHighCount) {
    if (!h) return 2;                       // null handle -> permanent (caller bug)
    int32_t st = 1;
    CpuMesh* m = lod_decode_to_cpu_impl(asset, len, targetLevel, &st);
    if (!m) return st;                      // 1=retry / 2=incompatible (no CpuMesh allocated)
    return lod_upload_and_swap(h, m, expectedHighCount, targetLevel);   // OWNS + frees m
}


// [SPLIT65536 review 5c] decimate_cpu_mesh_to_band (R7.1) DELETED 10-19: no callers, and it read split (run-relative)
// indices as absolute.

// ---------------------------------------------------------------------------
// F1 FIDELITY GATE (2026-09-20, dC) -- see mesh_decode.h. Tool-only; nothing in the
// engine calls these. They exist so the gate's band geometry is THE SHIPPING BAND and
// not a reimplementation of it.
/* [QEM A2/A6 2026-09-22] one internal builder for every gate entry point, budgeting at r71_genlod_drawn_radius(),
 * which is also what it returns as *outRadius -- so the gate's d_band = *outRadius / (1.25 * theta_band) IS the
 * distance draw selection first draws the band at. (It returned the band input's own bind-space radius before.)
 * [QEM TIERS] The setup comes from genlodBandSetup() -- the SAME function makeBand uses -- so the gate builds
 * exactly what ships for the current tier. `shipping` also applies makeBand's not-worth-it refusal;
 * the explicit-parameter arm (calibration rows) overrides fraction, rim and ceiling and does not. */
static bool buildBandForGateImpl(const CpuMesh& high, int band, bool shipping,
                                 float fracOverride, int rimOverride, bool useCeilings,
                                 std::vector<SkinnedPBRVertex>& outVerts,
                                 std::vector<uint16_t>& outIdx,
                                 float* outRadius) {
    outVerts.clear(); outIdx.clear();
    if (outRadius) *outRadius = 0.0f;
    if (!high.isRigged || high.rigVerts.size() < 3 || high.idx.size() < 3) return false;
    if (!r71_genlod_op_enabled()) return false;
    GenlodBandSetup S;
    if (!genlodBandSetup(band, S)) return false;           /* tier OFF: no band */
    if (shipping && genlodBandOversize(bandInputRadius(high.rigVerts.data(), high.rigVerts.size())))
        return false;                                      /* makeBand refuses oversize meshes */
    if (band == 2 && !(r71_genlod_band2_frac() > 0.0f)) return false;   /* band2 disarmed (FRAC2=0) */
    if (!shipping) {
        S.frac = fracOverride;
        if (!(S.frac > 0.0f)) return false;
        if (rimOverride >= 0) S.sp.allowBoundaryEdgeCollapse = (rimOverride != 0);
    }
    if (!useCeilings) S.sp.maxErrWorld = 0.0;   /* 0 = no ceiling, exactly as the engine reads it */

    std::vector<int32_t> rs, rc, os, oc;
    rs.reserve(high.ranges.size()); rc.reserve(high.ranges.size());
    for (const auto& r : high.ranges) { rs.push_back(r.start_index); rc.push_back(r.index_count); }
    const uint32_t n = simplify_qem_to_vert_frac(
        high.rigVerts, high.idx,
        rs.empty() ? nullptr : rs.data(), rc.empty() ? nullptr : rc.data(),
        (uint32_t)rs.size(), S.frac,
        outVerts, outIdx, os, oc, S.sp);
    if (outRadius) *outRadius = r71_genlod_drawn_radius();
    bool ok = n >= 3 && !outIdx.empty() && simplify_last_stats().topologyViolation == 0;
    if (ok && shipping &&
        !((double)(outIdx.size() / 3) <= (1.0 - kGenlodMinBandReduction) * (double)(high.idx.size() / 3)))
        ok = false;   /* makeBand's not-worth-it refusal: no band ships for this mesh */
    if (!ok) { outVerts.clear(); outIdx.clear(); }
    return ok;
}

bool mesh_build_band_with_params_for_gate(const CpuMesh& high, float frac, bool rim,
                                          bool useCeilings,
                                          std::vector<SkinnedPBRVertex>& outVerts,
                                          std::vector<uint16_t>& outIdx,
                                          float* outRadius) {
    /* The explicit-fraction arm (calibration rows) is band1-shaped: band1's theta and the tier's guards. */
    return buildBandForGateImpl(high, 1, false, frac, rim ? 1 : 0, useCeilings, outVerts, outIdx, outRadius);
}

/* [F3 SECTION 7.1] 2026-09-21 (dC). The cut arm: identical call, explicit budget. The formula and the
 * 1-micron floor are copied VERBATIM from genlodErrBudgetWorldProjected() above, because that function
 * reads the pixel budget from a cached static and therefore cannot serve a per-asset sweep.
 *   E = px * wr * 2 * tanHalfFov / (1.25 * base * 1080)
 * A budget of exactly 0 means "NO CEILING" to the operator, so the floor is load-bearing: a budget that
 * legitimately rounds to 0 must bind hard, never uncap (measured: 320 of 3,169 bands once ran uncapped). */
bool mesh_build_cut_for_gate(const CpuMesh& high, double pxBudget, bool rim,
                             std::vector<SkinnedPBRVertex>& outVerts,
                             std::vector<uint16_t>& outIdx, float* outRadius) {
    outVerts.clear(); outIdx.clear();
    if (outRadius) *outRadius = 0.0f;
    if (!high.isRigged || high.rigVerts.size() < 3 || high.idx.size() < 3) return false;
    if (!(pxBudget > 0.0)) return false;

    std::vector<int32_t> rs, rc, os, oc;
    rs.reserve(high.ranges.size()); rc.reserve(high.ranges.size());
    for (const auto& r : high.ranges) { rs.push_back(r.start_index); rc.push_back(r.index_count); }

    const float wr = r71_genlod_drawn_radius();   /* [QEM A2] the radius draw selection uses */
    if (outRadius) *outRadius = wr;
    const double base = (double)r71_genlod_get_theta_base();
    if (!(wr > 0.0f) || !(base > 0.0)) return false;
    const double kTanHalfFovCut = 0.5773502691896258;   /* vertical fov 60 deg (Types.hs defaultVfov) */
    const double kMinErrWorld = 1.0e-6;                 /* 1 micron -- see the note above */
    double e = pxBudget * (double)wr * 2.0 * kTanHalfFovCut / (1.25 * base * 1080.0);
    if (!(e > kMinErrWorld)) e = kMinErrWorld;

    SimplifyParams sp;
    sp.allowBoundaryEdgeCollapse = rim;
    sp.survivorVerbatim = dedupVerbatimEnabled();   /* DEDUP C2: the (d2) producer, opt-in */
    sp.maxErrWorld = e;
    /* [DEDUP] one binary, two arms: OPENGIRL_DEDUP_HALFEDGE=1 constrains every collapse to an endpoint
     * position. Read here rather than in the operator so the engine keeps a single code path. */
    { const char* he = og_getenv("OPENGIRL_DEDUP_HALFEDGE");
      sp.halfEdgeOnly = (he && he[0] == '1' && he[1] == '\0'); }
    const uint32_t n = simplify_qem_to_vert_frac(
        high.rigVerts, high.idx,
        rs.empty() ? nullptr : rs.data(), rc.empty() ? nullptr : rc.data(),
        (uint32_t)rs.size(), 0.0f,
        outVerts, outIdx, os, oc, sp);
    return n >= 3 && !outIdx.empty();
}

bool mesh_build_shipping_band_for_gate(const CpuMesh& high, int bandIndex,
                                       std::vector<SkinnedPBRVertex>& outVerts,
                                       std::vector<uint16_t>& outIdx,
                                       float* outRadius) {
    if (bandIndex == 1 || bandIndex == 2)
        return buildBandForGateImpl(high, bandIndex, true, 0.0f, -1, true, outVerts, outIdx, outRadius);
    outVerts.clear(); outIdx.clear();
    if (outRadius) *outRadius = 0.0f;
    return false;
}

// ---------------------------------------------------------------------------
// FIDELITY GATE v2 hooks (2026-09-22) -- see mesh_decode.h. Tool-only; nothing in the engine calls these.
int64_t mesh_seam_weld_for_gate(CpuMesh& mesh) {
    if (!r71_seamweld_enabled()) return -1;
    return weld_attribute_identical_boundary_seams(mesh);
}

bool mesh_build_band_ex_for_gate(const CpuMesh& high, const FgBandRequest& req, FgBandResult& res) {
    res = FgBandResult{};
    if (!high.isRigged || high.rigVerts.size() < 3 || high.idx.size() < 3) return false;
    if (!(req.frac > 0.0f)) return false;

    std::vector<int32_t> rs, rc, os, oc;
    rs.reserve(high.ranges.size()); rc.reserve(high.ranges.size());
    for (const auto& r : high.ranges) { rs.push_back(r.start_index); rc.push_back(r.index_count); }
    const int32_t* rsp = rs.empty() ? nullptr : rs.data();
    const int32_t* rcp = rc.empty() ? nullptr : rc.data();
    res.wrInput = bandInputRadius(high.rigVerts.data(), high.rigVerts.size());

    /* [QEM operator lane, adapting the v2 hook to this branch's makeBand]
     *   band: req.band, else inferred from req.frac (the gate passes r71_genlod_band_frac()/band2_frac()).
     *   ceilingMode 0 ("engine"): EXACTLY makeBand -- genlodBandSetup(band): the tier's fraction handed to the
     *     operator (0 on error-only tiers), rim, per-band theta, drawn-radius ceiling and guards, plus the
     *     not-worth-it refusal.
     *   ceilingMode 1 / 2: the tier's guards, with req.frac / req.rim and the explicit (1) or no (2) ceiling.
     *   A refusal on the QEM lane is NO BAND (review A8, commit "QEM operator A8"): the weld is reached only
     *   with OPENGIRL_GENLOD_OP=0, as in the engine. refusal 4 = not-worth-it (< 20 % of triangles removed). */
    int band = req.band;
    if (band != 1 && band != 2)
        band = (req.frac == r71_genlod_band2_frac() && req.frac != r71_genlod_band_frac()) ? 2 : 1;
    if (r71_genlod_op_enabled()) {
        GenlodBandSetup S;
        if (!genlodBandSetup(band, S)) { res.refusal = 3; return false; }   /* tier OFF: nothing is built */
        if (req.ceilingMode == 0 && genlodBandOversize(res.wrInput)) { res.refusal = 5; return false; }   /* oversize */
        SimplifyParams sp = S.sp;
        float frac = S.frac;
        if (req.ceilingMode != 0) {
            frac = req.frac;
            sp.allowBoundaryEdgeCollapse = req.rim;
            sp.maxErrWorld = (req.ceilingMode == 1) ? req.explicitMaxErrWorld : 0.0;
        }
        res.survivorVerbatim = sp.survivorVerbatim;
        res.maxErrWorldUsed = sp.maxErrWorld;
        const uint32_t opn = simplify_qem_to_vert_frac(high.rigVerts, high.idx, rsp, rcp,
                                                       (uint32_t)rs.size(), frac,
                                                       res.verts, res.idx, os, oc, sp);
        const SimplifyStats& st = simplify_last_stats();   /* per-thread (review F7) */
        res.opn = opn;
        res.topologyViolation = (opn >= 3) ? st.topologyViolation : 0;
        res.collapses = st.collapsesAccepted;
        res.stoppedOnError = st.stoppedOnError;
        res.stoppedOnTarget = st.stoppedOnTarget;
        res.maxErrAccepted = st.maxErrAccepted;
        res.verbatimCollapses = st.verbatimCollapses;
        res.verbatimKeptV = st.verbatimKeptV;
        res.verbatimRecordMismatch = st.verbatimRecordMismatch;
        res.identityOut = st.identityOut;
        const bool produced = (opn >= 3 && !res.idx.empty());
        const bool worthIt = (req.ceilingMode != 0) ||
            (double)(res.idx.size() / 3) <= (1.0 - kGenlodMinBandReduction) * (double)(high.idx.size() / 3);
        if (produced && res.topologyViolation == 0 && worthIt) { res.kind = 1; return true; }
        res.refusal = !produced ? 1 : (res.topologyViolation != 0 ? 2 : 4);
        res.verts.clear(); res.idx.clear();
        return false;                                     /* [QEM A8] no weld on the QEM lane */
    }
    res.refusal = 3;
    if (!req.weldFallback) return false;
    /* makeBand, weld arms (reached only with OPENGIRL_GENLOD_OP=0): the CPU mirror of the GPU weld. */
    os.clear(); oc.clear();
    const uint32_t bn = decimate_grid_weld_to_frac(high.rigVerts, high.idx, rsp, rcp, (uint32_t)rs.size(),
                                                   req.frac, res.verts, res.idx, os, oc);
    if (bn >= 3 && !res.idx.empty()) { res.kind = 2; return true; }
    res.verts.clear(); res.idx.clear();
    res.kind = 0;
    return false;
}


/* ==================================================================================== [R4] LADDER RESIDENCY (rung 1)
 * Residency design s2 (rung 1: reuse the swap pipeline). A ladder mesh's main slot is either FULL (level 0: every
 * vertex, IB_0; its lanes are identity index lists over it) or TRIMMED to the coarsest lane's level: the vertex PREFIX
 * that level references + that level's index list, and no lanes. The worker re-reads the cached ladder blob (content-
 * addressed, integrity-checked) off the render thread; the render thread uploads and splices the result through
 * mesh_buffers_swap_active_lod_impl (old buffers FIF-deferred, committed-draw purge, MIG_LOD_SWAP), then restores the
 * ladder identity the swap clears and re-attaches the lanes on a grow. Every consumer of the main slot therefore draws
 * valid geometry in both states; a trimmed mesh draws the coarsest level (its cost is charged by the selector).
 * Decisions (which mesh, when) are the draw builder's (ladderResidencyFrame). PIN: worker FREE (file + POD),
 * apply PIN_RENDER. */
namespace {
struct ResJob { MeshBuffersC_S* h = nullptr; uint64_t key = 0, ladderHash = 0; uint32_t gen = 0; bool shrink = false;
                uint8_t lvlMed = 0, lvlLow = 0; int lane = -1; /* >= 0: attach that lane's index list only */
                /* [M10] hot attach: the live HIGH's shape (validated against the ladder) and the trimmed-or-full inputs */
                bool hot = false; uint32_t srcIndices = 0; std::vector<int32_t> faceCounts;
                float distMin = 0.0f, presentH = 0.0f, vfov = 0.0f; int etier = 0;
                int utier = 0;   /* [CHG4] the user tier at request: >= 1 = band-aware lane levels */
                /* [MIP LANES] the live main slot's vertex count, and whether its numbering is the asset's (remap a lane) */
                uint32_t srcVerts = 0; bool srcNumbered = false; };
struct ResOut {
    ResJob job; bool ok = false;
    std::vector<SkinnedPBRVertex> verts;
    std::vector<uint8_t> gpu;                                /* [M10] verts pre-packed off the render thread (VQUANT) */
    std::vector<uint16_t> idx; std::vector<MeshBuffersRange_C> rg;
    std::vector<uint16_t> lidx[2]; std::vector<MeshBuffersRange_C> lrg[2];
    /* [M10] hot attach: the identity to install, and whether the main slot goes straight to the trimmed level */
    uint64_t ladderHash = 0; float slackM = 0.0f; std::shared_ptr<LadderCurveSet> cs; bool trimmed = false;
    uint64_t seq = 0;   /* [review C#2] arrival order across g_resDone + g_resHeld (g_resMu) */
};
/* [review C#2 10-14] results an all=false apply HOLDS for the tick's batch (trims + hot attaches) */
inline bool resHeldClass(const ResJob& j) { return j.hot || (j.lane < 0 && j.shrink); }
std::mutex g_resMu; std::condition_variable g_resCv;
std::deque<ResJob> g_resQ; std::deque<ResOut> g_resDone;
std::deque<ResOut> g_resHeld;   /* [review C#2] the held class, arrival order; only an all=true apply reads it */
uint64_t g_resSeq = 0;          /* [review C#2] g_resMu */
std::atomic<bool> g_resStarted{false};
std::atomic<uint64_t> r_reqShrink{0}, r_reqGrow{0}, r_applied{0}, r_appShrink{0}, r_appGrow{0}, r_dropped{0}, r_allocFail{0}, r_readFail{0};
std::atomic<int64_t>  r_saved{0};
std::atomic<uint64_t> r_swapFrames{0};   /* [M6g-3c] */
std::atomic<uint64_t> r_shrinkVetoed{0}; /* [M6i] */
std::atomic<uint64_t> r_laneReq{0}, r_laneAtt{0}, r_laneDet{0};
std::atomic<int64_t>  r_laneIb{0};
std::atomic<uint32_t> r_inFlight{0};
std::atomic<uint64_t> r_hotReq{0}, r_hotFull{0}, r_hotTrim{0}, r_hotDropped{0}, r_hotAllocFail{0}, r_hotReadFail{0};
/* [M6 fix] the dedup oracle: lane requests refused because one is already in flight (fix on), or SENT while one was
 * (OPENGIRL_LADDER_LANE_DEDUP=0, the NEGCTL); and the lane jobs in flight, budgeted apart from trims / grows. */
std::atomic<uint64_t> r_laneDupRefused{0}, r_laneDupSent{0};
std::atomic<uint32_t> r_inFlightLane{0};
/* [MIP LANES] Envy [5fa47c] condition 2 witness: refusals stay <= 1 % of requests */
std::atomic<uint64_t> r_hotMapRefused{0}, r_hotLiveRefused{0}, r_laneMapRefused{0}, r_laneLiveRefused{0}, r_mapWelds{0};
std::atomic<uint64_t> r_bandAwareAttach{0}, r_relevels{0};   /* [CHG4] hot attaches with band-aware lanes; re-levels */
bool laneDedupEnabled() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_LANE_DEDUP"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}

/* [MIP LANES lane M 10-07] the inverse of the blob's perm[src] -> ladder: inv[l] = the FIRST source vertex mapped to l.
 * Several sources reach one l only through the builder's exact-record weld (step 1: bit-identical records), so any one of
 * them draws the same vertex: counted as welds. A ladder vertex no source reaches is unmapped (the map is not onto the
 * ladder); the caller refuses. Source indices are u16 and 0xFFFF is the sentinel, so srcVerts <= 65535. */
bool resInverseMap(const ladder::View& v, std::vector<uint16_t>& inv, uint32_t& welds, uint32_t& unmapped) {
    const ladder::Header& H = *v.hdr;
    welds = 0; unmapped = 0;
    if (!v.perm || H.ladderVerts == 0 || H.ladderVerts > 65535u || H.srcVerts == 0 || H.srcVerts > 65535u) return false;
    inv.assign(H.ladderVerts, (uint16_t)0xFFFFu);
    for (uint32_t s = 0; s < H.srcVerts; ++s) {
        const uint16_t l = v.perm[s];
        if (l == 0xFFFFu) continue;
        if (l >= H.ladderVerts) return false;
        if (inv[l] == 0xFFFFu) inv[l] = (uint16_t)s; else ++welds;
    }
    for (uint32_t l = 0; l < H.ladderVerts; ++l) if (inv[l] == 0xFFFFu) ++unmapped;
    return true;
}
/* [MIP LANES] a level's index list (ladder numbering) -> the asset's own numbering, in place. False = a lookup failed. */
bool resRemapToSrc(const ladder::View& v, std::vector<uint16_t>& idx) {
    std::vector<uint16_t> inv; uint32_t welds = 0, unmapped = 0;
    if (!resInverseMap(v, inv, welds, unmapped)) return false;
    for (uint16_t& x : idx) {
        if (x >= inv.size() || inv[x] == 0xFFFFu) return false;
        x = inv[x];
    }
    return true;
}

/* [M10] the hot attach's worker half (FREE: a cache read + POD). Validates the ladder against the live HIGH's shape
 * (index count, face count, per-face index counts: the ladder's level 0 keeps every face's triangles) and builds the
 * identity a create would have built (ladder_lanes_from_view + ladder_curve_set).
 * [MIP LANES lane M 10-07, Envy [5fa47c] ruling (b) phase 1] CURVES ONLY: the attach no longer swaps the main slot to the
 * ladder's level 0 (the e5 oracle: drawing level 0 in the ladder's vertex order cost +4.79 ms mean / +3.54 GPU on BoxName
 * TestVenue). A mesh drawn at full detail now draws its original HIGH buffers. The worker also checks what a remapped lane
 * needs: the live vertex count equals the ladder's source count, and every ladder vertex has a source (condition 1). */
bool resHotOut(const ResJob& j, const ladder::View& v, ResOut& o) {
    const ladder::Header& H = *v.hdr;
    const SkinnedPBRVertex* LV = v.vertsF32();
    if (!LV || H.ladderVerts < 3 || H.ladderVerts > 65535u || H.nLevels < 1 || H.srcIndices != j.srcIndices ||
        H.nFaces != (uint32_t)j.faceCounts.size()) return false;
    std::vector<uint16_t> idx0; std::vector<MeshBuffersRange_C> rg0;
    if (!ladder_level_out(v, 0, idx0, rg0) || idx0.size() != j.srcIndices) return false;
    for (uint32_t f = 0; f < H.nFaces; ++f) if (rg0[f].index_count != j.faceCounts[f]) return false;
    if (H.srcVerts != j.srcVerts) { ++r_hotLiveRefused; return false; }
    {
        std::vector<uint16_t> inv; uint32_t welds = 0, unmapped = 0;
        if (!resInverseMap(v, inv, welds, unmapped) || unmapped != 0) { ++r_hotMapRefused; return false; }
        r_mapWelds.fetch_add(welds, std::memory_order_relaxed);
    }
    LadderLanesPack lanes;
    ladder_lanes_from_view(v, lanes);
    /* [CHG4 lane M 10-07, chg4 item 1] THE LEVEL TABLE + BAND-AWARE INITIAL LANES (user tier >= 1 only; OFF / FAITHFUL keep the
     * CHG2 tier-aware lanes). The table keeps every level's posed-inclusive switch distance, so the draw builder can re-level
     * the two slots later (ladder_relevel_lanes) from the observed instance distances. Initial choice at attach: medium = the
     * coarsest chain level legal at the nearest instance the watch saw (distMin; the chain's finest level when none is
     * legal there), low = the chain's coarsest level when coarser. Curves stay untrusted on this path (lanes.curvePoints is
     * ignored unless OPENGIRL_LADDER_CURVES_TRUSTED=1, a diagnostic; then the CHG2 lanes stand). */
    auto tab = std::make_shared<LadderLevelTab>();
    tab->nLevels = (uint8_t)std::min<uint32_t>(H.nLevels, (uint32_t)ladder::kMaxLevels);
    for (uint32_t L = 0; L < tab->nLevels; ++L) {
        const ladder::LevelRec& R = v.levels[L];
        tab->epsColor[L] = R.epsColor; tab->epsPosed[L] = R.epsPosed;
        tab->prefixV[L] = R.prefixV; tab->indexCount[L] = R.indexCount;
        for (int t = 0; t < 3; ++t) {
            tab->dCert[L][t] = L == 0 ? 0.0f : R.dCert[t];
            tab->dLegal[L][t] = L == 0 ? 0.0f : ladder_dlegal(R.dCert[t], R.epsColor, R.epsPosed);
        }
    }
    if (j.utier >= 1 && tab->nLevels >= 2 && j.presentH > 0.0f) {
        uint8_t ch[ladder::kMaxLevels]; float dl[ladder::kMaxLevels];
        const int n = ladder_level_chain(*tab, std::min(2, j.utier), ch, dl);
        uint8_t want[2] = { 0, 0 };
        if (n > 0) {
            const double scale = ladder_cert_scale(j.presentH, j.vfov > 0.0f ? j.vfov : (float)ladder::kCurveVfovRad)
                               * ladder_tier_px_scale(std::min(2, j.utier));   /* [MEDIUM] the picks' 3 px */
            const double dEff = std::isfinite(j.distMin) ? std::max(0.1, (double)j.distMin - (double)lanes.slackM) : 1e30;
            int m = -1;
            for (int i = 0; i < n; ++i) if ((double)dl[i] * scale <= dEff) m = i;
            if (m < 0) m = 0;
            want[0] = ch[m];
            if (m < n - 1) want[1] = ch[n - 1];
        }
        lanes.curvePoints = 0;                                            /* the CHG2 levels' curves do not describe these */
        for (int k = 0; k < 2; ++k) {
            const uint32_t L = want[k];
            lanes.level[k] = (uint8_t)L;
            lanes.prefixV[1 + k] = L ? v.levels[L].prefixV : 0u; lanes.indexCount[1 + k] = L ? v.levels[L].indexCount : 0u;
            for (int t = 0; t < 3; ++t) lanes.dCert[k][t] = L ? v.levels[L].dCert[t] : std::numeric_limits<float>::infinity();
            lanes.epsColor[k] = L ? v.levels[L].epsColor : 0.0f;
            lanes.epsPosed[k] = L ? v.levels[L].epsPosed : 0.0f;
        }
        ++r_bandAwareAttach;
    }
    o.cs = ladder_curve_set(H.ladderHash, lanes.slackM, lanes.level, lanes.dCert, lanes.epsColor, lanes.prefixV,
                            lanes.indexCount, lanes.curvePoints, lanes.curvePpm0, lanes.curvePpmStep, &lanes.curve[0][0],
                            lanes.epsPosed, tab);
    o.ladderHash = H.ladderHash; o.slackM = lanes.slackM;
    o.trimmed = false;
    return true;
}

bool resLevelArrays(const ladder::View& v, uint32_t L, std::vector<uint16_t>& idx, std::vector<MeshBuffersRange_C>& rg) {
    const ladder::Header& H = *v.hdr;
    if (L >= H.nLevels) return false;
    const ladder::LevelRec& R = v.levels[L];
    if (R.indexCount < 3 || (uint64_t)R.indexFirst + R.indexCount > (uint64_t)H.indicesTotal) return false;
    idx.assign(v.indices + R.indexFirst, v.indices + R.indexFirst + R.indexCount);
    rg.resize(H.nFaces);
    for (uint32_t f = 0; f < H.nFaces; ++f) {
        const ladder::FaceRange& fr = v.faceRanges[(size_t)L * H.nFaces + f];
        const int64_t s0 = (int64_t)fr.first - (int64_t)R.indexFirst;
        if (fr.count < 0 || (fr.count > 0 && (s0 < 0 || s0 + fr.count > (int64_t)R.indexCount))) return false;
        rg[f].start_index = (int32_t)(fr.count ? s0 : 0); rg[f].index_count = fr.count;
    }
    return true;
}
void resWorker() {
    SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_BELOW_NORMAL);   /* IO + copies; a grow waits on it */
    for (;;) {
        ResJob j;
        /* [review C#1] moved, not copied: a copy of faceCounts could throw here, outside the try below */
        { std::unique_lock<std::mutex> lk(g_resMu); g_resCv.wait(lk, [] { return !g_resQ.empty(); }); j = std::move(g_resQ.front()); g_resQ.pop_front(); }
        ResOut o;
        /* [review C#1 10-14] a DETACHED thread: anything escaping this body is std::terminate. A throw (bad_alloc from the
         * blob / copies / make_shared under host memory pressure) becomes a FAILED result that is still pushed, so the apply
         * path releases the retain and clears the in-flight bits exactly as for a read failure. */
        try {
        o.job = j;
        std::vector<uint8_t> blob; ladder::View v;
        if (j.hot) {                                             /* [M10] the ladder's hash is learned from the blob */
            if (ladder_pool::blob_for_key(j.key, blob) && ladder::ladder_view(blob.data(), blob.size(), v, nullptr) &&
                resHotOut(j, v, o)) o.ok = true;
            else ++r_hotReadFail;
        } else if (ladder_pool::blob_for_key(j.key, blob) && ladder::ladder_view(blob.data(), blob.size(), v, nullptr) &&
            v.hdr->ladderHash == j.ladderHash && v.vertsF32()) {
            const SkinnedPBRVertex* LV = v.vertsF32();
            bool refused = false;
            if (j.lane >= 0) {
                const uint32_t L = j.lane == 0 ? j.lvlMed : j.lvlLow;
                if (L > 0 && L < v.hdr->nLevels && resLevelArrays(v, L, o.idx, o.rg)) {
                    if (!j.srcNumbered) o.ok = true;                           /* the main slot is in ladder numbering */
                    else if (v.hdr->srcVerts != j.srcVerts || v.hdr->srcIndices != j.srcIndices) { ++r_laneLiveRefused; refused = true; }
                    else if (resRemapToSrc(v, o.idx)) o.ok = true;             /* [MIP LANES] over the original VB */
                    else { ++r_laneMapRefused; refused = true; }
                }
            } else if (j.shrink) {
                const uint32_t L = j.lvlMed;
                if (L > 0 && L < v.hdr->nLevels && resLevelArrays(v, L, o.idx, o.rg)) {
                    o.verts.assign(LV, LV + v.levels[L].prefixV);
                    o.ok = true;
                }
            } else if (resLevelArrays(v, 0, o.idx, o.rg)) {
                o.verts.assign(LV, LV + v.hdr->ladderVerts);
                o.ok = true;

            }
            if (!o.ok && !refused) ++r_readFail;
        } else ++r_readFail;
        /* [M10] VQUANT: quantise here, as the decode worker does, so the render thread's upload is a plain copy */
        if (o.ok && !o.verts.empty() && skinPrepackOffThread()) {
            o.gpu.resize(o.verts.size() * size_t(skinnedGpuStride()));
            packSkinnedVerticesForGpu(o.verts.data(), uint32_t(o.verts.size()), o.gpu.data());
        }
        } catch (...) {
            if (j.hot) ++r_hotReadFail; else ++r_readFail;
            o = ResOut{}; o.job = std::move(j); o.ok = false;   /* moves never throw: the shell carries only the job */
        }
        /* deque::push_back has the strong guarantee (o is untouched if it throws): on bad_alloc drop the payload and
         * retry, so the answer is never lost (a lost answer leaks the retain and pins the in-flight bits). */
        for (;;) {
            try {
                std::lock_guard<std::mutex> lk(g_resMu);
                o.seq = ++g_resSeq;
                (resHeldClass(o.job) ? g_resHeld : g_resDone).push_back(std::move(o));
                break;
            }
            catch (...) { ResJob jj = std::move(o.job); o = ResOut{}; o.job = std::move(jj); Sleep(1); }
        }
    }
}

/* [review C#1 10-14] start the residency worker once. std::thread can throw std::system_error (thread or memory exhaustion),
 * and the request functions run inside the draw builder: never let it into the frame. false = not started (retried by
 * the next request); the caller undoes its own bookkeeping. */
bool resEnsureWorker() {
    if (g_resStarted.exchange(true)) return true;
    try { std::thread(resWorker).detach(); return true; }
    catch (...) { g_resStarted.store(false); return false; }
}
}  // namespace

bool ladder_residency_request_lane(MeshBuffersC_S* h, int k) {
    if (!h || !h->ladder_hash || !h->ladder_cache_key || !h->ladder_curves || h->ladder_trimmed || k < 0 || k > 1) return false;
    const LadderCurveSet& cs = *h->ladder_curves;
    LODBuffersC_Internal& slot = (k == 0) ? h->medium_lod : h->low_lod;
    if (cs.level[k] == 0 || slot.present) return false;
    if (h->ladder_lane_inflight & (1u << k)) {        /* [M6 fix] already asked: never a second blob read */
        if (laneDedupEnabled()) { ++r_laneDupRefused; return false; }
        ++r_laneDupSent;
    }
    const uint8_t prevInflight = h->ladder_lane_inflight;
    h->ladder_lane_inflight |= (uint8_t)(1u << k);
    if (!resEnsureWorker()) { h->ladder_lane_inflight = prevInflight; return false; }   /* [review C#1] nothing retained yet */
    mesh_buffers_retain_impl(h);
    ResJob j; j.h = h; j.key = h->ladder_cache_key; j.ladderHash = h->ladder_hash; j.gen = h->main_content_gen;
    j.lvlMed = cs.level[0]; j.lvlLow = cs.level[1]; j.lane = k;
    j.srcNumbered = h->ladder_src_numbered != 0; j.srcVerts = h->main_vert_count; j.srcIndices = h->index_count;   /* [MIP LANES] */
    { std::lock_guard<std::mutex> lk(g_resMu); g_resQ.push_back(j); }
    g_resCv.notify_one();
    ++r_inFlight; ++r_laneReq; ++r_inFlightLane;
    return true;
}

/* [CHG4 lane M 10-07] see mesh_cache.h */
bool ladder_relevel_lanes(MeshBuffersC_S* h, uint8_t lm, uint8_t ll, std::vector<uint32_t>* avOut) {
    if (!h || !h->ladder_hash || !h->ladder_curves || !h->ladder_curves->tab || h->ladder_trimmed || h->ladder_res_inflight ||
        h->ladder_lane_inflight || h->tier_state.load(std::memory_order_relaxed) != (uint32_t)MESH_TIER_HOT) return false;
    const LadderCurveSet& cur = *h->ladder_curves;
    const LadderLevelTab& T = *cur.tab;
    if (lm >= T.nLevels || ll >= T.nLevels || (lm && ll && ll <= lm) || (lm == 0 && ll == 0)) return false;
    if (cur.level[0] == lm && cur.level[1] == ll) return false;
    const uint8_t lv[2] = { lm, ll };
    float dC[2][3], eC[2], eP[2]; uint32_t pV[3], iC[3];
    pV[0] = T.prefixV[0]; iC[0] = T.indexCount[0];
    for (int k = 0; k < 2; ++k) {
        const uint8_t L = lv[k];
        /* the RAW rest certificate: ladder_curve_set applies the posed term itself (ladder_dlegal) */
        for (int t = 0; t < 3; ++t) dC[k][t] = L ? T.dCert[L][t] : std::numeric_limits<float>::infinity();
        eC[k] = L ? T.epsColor[L] : 0.0f; eP[k] = L ? T.epsPosed[L] : 0.0f;
        pV[1 + k] = L ? T.prefixV[L] : 0u; iC[1 + k] = L ? T.indexCount[L] : 0u;
    }
    auto cs = ladder_curve_set(cur.ladderHash, cur.slackM, lv, dC, eC, pV, iC, 0, 0.0f, 0.0f, nullptr, eP, cur.tab);
    if (!cs) return false;
    for (int k = 0; k < 2; ++k)
        if (cur.level[k] != lv[k]) ladder_lane_detach(h, k, avOut);   /* no-op for an absent slot */
    h->ladder_curves = std::move(cs);
    ++h->ladder_gen;                                                 /* the draw registry refolds the entry this refeed */
    mesh_cache_note_lane_change(h);
    ++r_relevels;
    return true;
}

bool ladder_residency_request(MeshBuffersC_S* h, bool shrink) {
    if (!h || !h->ladder_hash || !h->ladder_cache_key || !h->ladder_curves) return false;
    if (h->ladder_src_numbered) return false;   /* [MIP LANES] phase 1: a curves-only attach is never trimmed (phase 2 owed) */
    const LadderCurveSet& cs = *h->ladder_curves;
    if (shrink && (h->ladder_trimmed || cs.level[0] == 0)) return false;
    if (!shrink && !h->ladder_trimmed) return false;
    if (h->ladder_res_inflight) return false;          /* [M6 fix] one trim/grow in flight per mesh */
    h->ladder_res_inflight = 1;
    if (!resEnsureWorker()) { h->ladder_res_inflight = 0; return false; }   /* [review C#1] nothing retained yet */
    mesh_buffers_retain_impl(h);                      /* released after apply */
    ResJob j; j.h = h; j.key = h->ladder_cache_key; j.ladderHash = h->ladder_hash; j.gen = h->main_content_gen;
    j.shrink = shrink; j.lvlMed = cs.level[0]; j.lvlLow = cs.level[1];
    { std::lock_guard<std::mutex> lk(g_resMu); g_resQ.push_back(j); }
    g_resCv.notify_one();
    ++r_inFlight;
    if (shrink) ++r_reqShrink; else ++r_reqGrow;
    return true;
}

bool ladder_hot_attach_request(MeshBuffersC_S* h, float distMin, int etier, float presentH, float vfov) {
    /* [STATIC] either class: only a class the pool serves ever carries a pending key (ladder_pool::class_on at create) */
    if (!h || h->ladder_hash || !h->ladder_pending_key || !h->submesh_ranges || h->submesh_count == 0 ||
        h->medium_lod.present || h->low_lod.present ||
        h->main_vert_count == 0 ||                    /* [MIP LANES] no live-mesh check possible: stay HIGH */
        h->tier_state.load(std::memory_order_relaxed) != (uint32_t)MESH_TIER_HOT) return false;
    if (!resEnsureWorker()) return false;             /* [review C#1] nothing retained yet */
    mesh_buffers_retain_impl(h);                      /* released after apply */
    ResJob j; j.h = h; j.key = h->ladder_pending_key; j.gen = h->main_content_gen; j.hot = true;
    j.srcIndices = h->index_count; j.srcVerts = h->main_vert_count; j.srcNumbered = true;
    j.faceCounts.resize(h->submesh_count);
    for (uint32_t f = 0; f < h->submesh_count; ++f) j.faceCounts[f] = h->submesh_ranges[f].index_count;
    j.distMin = distMin; j.etier = etier; j.presentH = presentH; j.vfov = vfov;
    j.utier = ladder_pool::user_tier();                                   /* [CHG4] */
    { std::lock_guard<std::mutex> lk(g_resMu); g_resQ.push_back(std::move(j)); }
    g_resCv.notify_one();
    ++r_inFlight; ++r_hotReq;
    return true;
}

/* the main slot's new VB: pre-packed by the worker when VQUANT is on, else packed (or not) at upload */
static BufferHandle resCreateVb(const ResOut& o) {
    return o.gpu.empty() ? Renderer_CreateSkinnedBuffer((uint32_t)o.verts.size(), o.verts.data())
                         : Renderer_CreateSkinnedBufferPacked((uint32_t)o.verts.size(), o.gpu.data());
}

void ladder_residency_apply(uint32_t maxApply, bool all, bool (*shrinkVeto)(const MeshBuffersC_S*)) {
    /* [M6g-3c] all=false: trims (shrinks) and hot attaches are HELD for the tick's batch; grows and lane attaches apply now.
     * [review C#2 10-14] The held class waits in its own deque (g_resHeld, filled by the worker), which all=false never
     * touches: a call is O(applied), not O(backlog) (it used to pop and re-push every held result, one lock each).
     * all=true takes the two deques merged by arrival seq -- exactly the old single queue's order, since a held result
     * was always re-queued in order ahead of results that arrived after it. Every applied result is processed as before. */
    bool swapped = false;
    struct Tail {   /* runs on every exit path: count a swap frame */
        bool& swapped;
        ~Tail() { if (swapped) ++r_swapFrames; }
    } tail{swapped};
    for (uint32_t n = 0; n < maxApply; ) {
        ResOut o;
        {
            const auto w0 = std::chrono::steady_clock::now();
            std::lock_guard<std::mutex> lk(g_resMu);
            ladder_rt_lock_wait_note(w0);                        /* [M6g] RT witness: decimator lock waits */
            std::deque<ResOut>* q = &g_resDone;
            if (all && !g_resHeld.empty() && (g_resDone.empty() || g_resHeld.front().seq < g_resDone.front().seq)) q = &g_resHeld;
            if (q->empty()) return;
            o = std::move(q->front()); q->pop_front();
        }
        ++n;
        --r_inFlight;
        MeshBuffersC_S* h = o.job.h;
        if (o.job.hot) {   /* [M10] [MIP LANES] the ladder identity on the UNTOUCHED HIGH: no buffer, no swap, no numbering change */
            const bool live = o.ok && o.cs && h->ladder_hash == 0 && h->ladder_pending_key == o.job.key &&
                              h->main_content_gen == o.job.gen && !h->medium_lod.present && !h->low_lod.present &&
                              h->main_vert_count == o.job.srcVerts && h->index_count == o.job.srcIndices &&
                              h->submesh_count == (uint32_t)o.job.faceCounts.size() &&
                              h->tier_state.load(std::memory_order_relaxed) == (uint32_t)MESH_TIER_HOT;
            if (!live) { ++r_hotDropped; mesh_buffers_release_impl(h); continue; }
            h->ladder_hash = o.ladderHash; h->ladder_cache_key = o.job.key; h->ladder_slack_m = o.slackM;
            h->ladder_curves = o.cs;
            h->ladder_src_numbered = 1;     /* not in the live-ladder registry: the occlusion filter stays in source numbering */
            h->ladder_trimmed = 0;
            h->ladder_pending_key = 0;
            h->ladder_attached = 1;                              /* [C5-DIAG] */
            ++h->ladder_gen;                                     /* the draw registry refolds the entry: same buffers */
            mesh_cache_note_lane_change(h);
            ++r_hotFull; ++r_applied;
            mesh_buffers_release_impl(h);
            continue;
        }
        if (o.job.lane >= 0) {                                   /* lazy lane attach over the (untrimmed) main VB */
            h->ladder_lane_inflight &= (uint8_t)~(1u << o.job.lane);   /* [M6 fix] answered, whatever the outcome */
            --r_inFlightLane;
            LODBuffersC_Internal& slot = (o.job.lane == 0) ? h->medium_lod : h->low_lod;
            const bool okL = o.ok && h->ladder_hash == o.job.ladderHash && h->main_content_gen == o.job.gen && !h->ladder_trimmed &&
                             !slot.present && h->ladder_curves && o.rg.size() == h->submesh_count &&
                             (h->ladder_src_numbered != 0) == o.job.srcNumbered &&                       /* [MIP LANES] */
                             (!o.job.srcNumbered || h->main_vert_count == o.job.srcVerts) &&
                             h->ladder_curves->level[o.job.lane] == (o.job.lane == 0 ? o.job.lvlMed : o.job.lvlLow) &&   /* [CHG4] */
                             h->tier_state.load(std::memory_order_relaxed) == (uint32_t)MESH_TIER_HOT;
            /* the vertex space the lane's indices address: the asset's (remapped) or the ladder's level 0 */
            const uint32_t space = o.job.srcNumbered ? h->main_vert_count : (h->ladder_curves ? h->ladder_curves->verts0 : 0u);
            s_ladderLaneUploadQuiet = true;                      /* [CHG4] no per-attach [DEDUP-BAND] line */
            const bool upOk = okL && r71_upload_band_slot(slot, reinterpret_cast<const SkinnedPBRVertex*>(o.idx.data()), space,
                                            o.idx.data(), (uint32_t)o.idx.size(), o.rg.data(), (uint32_t)o.rg.size(), false, 0.0f,
                                            nullptr, nullptr, o.job.lane + 1, space, 1, 0, h->main_content_gen);
            s_ladderLaneUploadQuiet = false;
            if (upOk) {
                slot.ladder_level = o.job.lane == 0 ? o.job.lvlMed : o.job.lvlLow;
                ++r_laneAtt; r_laneIb.fetch_add((int64_t)o.idx.size() * 2, std::memory_order_relaxed);
                mesh_cache_note_lane_change(h);
            } else ++r_dropped;
            mesh_buffers_release_impl(h);
            continue;
        }
        h->ladder_res_inflight = 0;                              /* [M6 fix] answered, whatever the outcome */
        const bool live = o.ok && h->ladder_hash == o.job.ladderHash && h->main_content_gen == o.job.gen &&
                          h->tier_state.load(std::memory_order_relaxed) == (uint32_t)MESH_TIER_HOT &&
                          (o.job.shrink ? !h->ladder_trimmed : h->ladder_trimmed);
        if (!live) { ++r_dropped; mesh_buffers_release_impl(h); continue; }
        if (o.job.shrink && shrinkVeto && shrinkVeto(h)) { ++r_shrinkVetoed; mesh_buffers_release_impl(h); continue; }   /* [M6i] */
        BufferHandle vb = resCreateVb(o);
        BufferHandle ib = (vb != INVALID_BUFFER)
            ? Renderer_CreateBuffer(BufferType::Index, (uint32_t)(o.idx.size() * sizeof(uint16_t)), o.idx.data()) : INVALID_BUFFER;
        if (vb == INVALID_BUFFER || ib == INVALID_BUFFER) {       /* the atlas refused: never exceed it; stay as is */
            if (vb != INVALID_BUFFER) Renderer_DestroyBuffer(vb);
            ++r_allocFail; mesh_buffers_release_impl(h); continue;
        }
        const int64_t before = (int64_t)h->ladder_curves->bytes[0];
        /* the swap clears the ladder identity (it was written for creator-LOD swaps): keep it across a residency swap */
        const uint64_t lh = h->ladder_hash, key = h->ladder_cache_key;
        const float slack = h->ladder_slack_m;
        std::shared_ptr<const LadderCurveSet> cs = h->ladder_curves;
        if (mesh_buffers_swap_active_lod_impl(h, (BufferHandle_C)vb, (BufferHandle_C)ib, (uint32_t)o.idx.size(),
                                              o.rg.data(), (uint32_t)o.rg.size(), -1) != 0) {
            Renderer_DestroyBuffer(vb); Renderer_DestroyBuffer(ib); ++r_dropped; mesh_buffers_release_impl(h); continue;
        }
        h->ladder_hash = lh; h->ladder_cache_key = key; h->ladder_slack_m = slack; h->ladder_curves = cs;
        mesh_cache_ladder_live_note(lh, +1);
        h->ladder_trimmed = o.job.shrink ? 1 : 0;
        h->main_ib_hash = mesh_numbering_hash(o.idx.data(), o.idx.size(), o.verts.size());
        h->main_vert_count = (uint32_t)o.verts.size();           /* [MIP LANES] ladder numbering (the swap cleared src) */
        if (!o.job.shrink) {                                     /* a grow: lanes re-attach lazily, on demand */
            ++r_appGrow;
            /* [M6g] NET: a grow gives the trimmed bytes back. (m6f did fetch_sub of this NEGATIVE delta, i.e. ADDED the
             * grow's bytes, so savedMB summed |delta| over shrinks AND grows and read 658-720 MB on a thrash netting ~0.) */
            r_saved.fetch_add(before - (int64_t)(o.verts.size() * skinnedGpuStride() + o.idx.size() * 2), std::memory_order_relaxed);
        } else {
            ++r_appShrink;
            r_saved.fetch_add(before - (int64_t)(o.verts.size() * skinnedGpuStride() + o.idx.size() * 2), std::memory_order_relaxed);
        }
        ++r_applied; swapped = true;
        mesh_buffers_release_impl(h);
    }
}

uint64_t ladder_relevel_count() { return r_relevels.load(std::memory_order_relaxed); }             /* [CHG4] */
uint64_t ladder_band_aware_attach_count() { return r_bandAwareAttach.load(std::memory_order_relaxed); }
LadderResStats ladder_residency_stats() {
    LadderResStats s{};
    s.reqShrink = r_reqShrink.load(); s.reqGrow = r_reqGrow.load(); s.applied = r_applied.load();
    s.appliedShrink = r_appShrink.load(); s.appliedGrow = r_appGrow.load(); s.dropped = r_dropped.load();
    s.allocFail = r_allocFail.load(); s.readFail = r_readFail.load(); s.savedVbBytes = r_saved.load(); s.inFlight = r_inFlight.load(); s.swapFrames = r_swapFrames.load(); s.shrinkVetoed = r_shrinkVetoed.load();
    s.laneReq = r_laneReq.load(); s.laneAttached = r_laneAtt.load(); s.laneDetached = r_laneDet.load(); s.laneIbBytes = r_laneIb.load();
    s.hotReq = r_hotReq.load(); s.hotFull = r_hotFull.load(); s.hotTrim = r_hotTrim.load(); s.hotDropped = r_hotDropped.load();
    s.hotAllocFail = r_hotAllocFail.load(); s.hotReadFail = r_hotReadFail.load();
    s.laneDupRefused = r_laneDupRefused.load(); s.laneDupSent = r_laneDupSent.load();
    s.inFlightLane = r_inFlightLane.load(); s.inFlightRes = s.inFlight > s.inFlightLane ? s.inFlight - s.inFlightLane : 0u;
    s.hotMapRefused = r_hotMapRefused.load(); s.hotLiveRefused = r_hotLiveRefused.load();
    s.laneMapRefused = r_laneMapRefused.load(); s.laneLiveRefused = r_laneLiveRefused.load(); s.mapWelds = r_mapWelds.load();
    return s;
}
