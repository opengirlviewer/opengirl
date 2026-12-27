/* mesh_cache.h — Off-heap mesh buffer storage (Variant B, session-22 Stage 1).
 *
 * C-side allocation + atomic refcount + FIF-deferred GPU buffer destruction
 * for mesh cache entries. Target: move CEReady payload off GHC heap to eliminate
 * the nonmoving-marker-vs-mutator race identified in session-21.
 *
 * This header is ENGINE-INTERNAL. Public FFI surface lives in renderer_c_api.h
 * (opaque MeshBuffersHandle_C + 6 v1-minimum entry points). This file declares
 * the full C++ struct layouts + engine-internal frame hooks called by
 * vk_engine.cpp at frame boundary.
 *
 * Lifecycle:
 *   - mesh_buffers_create_impl: caller owns input; we copy needed data.
 *     Returns handle with refcount=1. Allocation: one `new` per handle + one
 *     `new[]` per non-empty submesh-ranges array (per LOD) + optional SkinInfoC.
 *   - mesh_buffers_retain_impl: atomic inc.
 *   - mesh_buffers_release_impl: atomic dec; at zero, enqueues GPU buffers for
 *     FIF-deferred destroy, then deletes the struct + shared SkinInfoC if last
 *     reference.
 *
 * Memory model:
 *   - Refcount is std::atomic<uint32_t>, lock-free.
 *   - Accessors return borrowed pointers; safe from any thread (immutable after
 *     create).
 *   - GPU-buffer-destroy queue mirrors Session-17 Option E (resource_manager.cpp
 *     queueMaterialDestroy pattern): std::mutex + std::vector<{handle, frame}>,
 *     drained on render thread after frame fence-wait.
 *
 * Frame hooks (called from vk_engine.cpp:~1611 next to Option E):
 *   - mesh_cache_advance_destroy_frame_impl()
 *   - mesh_cache_drain_pending_destroys_impl()
 *
 * Scope-lock: this module is strictly scope per session22_variant_b_week1_plan.
 * No adjacent-module refactors.
 */
#ifndef MESH_CACHE_H
#define MESH_CACHE_H

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "renderer_c_api.h"   // MeshBuffersHandle_C, LODBuffersC_C, MeshBuffersRange_C, BufferHandle_C

#include <atomic>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <limits>
#include <memory>
#include <unordered_map>
#include <utility>
#include <vector>
#include "mesh_ladder.h"      // [SELECTOR] ladder::Header for the per-mesh cost curves

/* [SELECTOR 09-23] Immutable per-mesh data the per-frame budget selector reads: a 3-"level" curve view over the mesh's
 * resident lanes (0 = HIGH, cost 0; 1 = medium lane; 2 = low lane; 65535 = refuse), and each lane's drawn bytes
 * (prefixV * vertex stride + indexCount * 2). hdr carries only the curve grid (nLevels 3, curvePoints, ppm0, step), so
 * ladder::ladder_level_cost_px applies the shipped COST_FRAME rules to it unchanged. Shared by the handle and its
 * registry copies (shared_ptr: the handle may die while a registry snapshot still reads it). */
/* [CHG4 lane M 10-07, Envy [bb9c12] chg4 items 1+2] EVERY ladder level's certificate, immutable and shared by every curve set
 * of the mesh (a re-level builds a new LadderCurveSet over the same table). dLegal = the USER-TIER LEGAL switch distance (m at
 * H = 1080, 60 deg vfov) per tier: the larger of the rest certificate dCert and the POSED bound at the same tier tau
 * (dCert * epsPosed / epsColor), +inf = not legal in that tier. Built by the hot attach (mesh_decode.cpp resHotOut). */
struct LadderLevelTab {
    uint8_t  nLevels = 0;
    float    dCert[ladder::kMaxLevels][3] = {};    /* the raw rest certificate (LevelRec::dCert) */
    float    dLegal[ladder::kMaxLevels][3] = {};
    float    epsColor[ladder::kMaxLevels] = {};
    float    epsPosed[ladder::kMaxLevels] = {};
    uint32_t prefixV[ladder::kMaxLevels] = {};
    uint32_t indexCount[ladder::kMaxLevels] = {};
};
/* [CHG4] the posed-inclusive switch distance: a level is legal at tier t only where BOTH its rest certificate and its posed
 * bound project to <= the tier's tau (dCert = epsColor * k / tau, so the posed distance is dCert * epsPosed / epsColor). */
inline float ladder_dlegal(float dCert, float epsColor, float epsPosed) {
    if (!std::isfinite(dCert)) return dCert;
    return (epsColor > 0.0f && epsPosed > epsColor) ? dCert * (epsPosed / epsColor) : dCert;
}
/* [CHG4] the certificates' distance scale at this present height / vfov (they are stated at H = 1080, 60 deg vfov). */
inline double ladder_cert_scale(double presentH, double vfov) {
    return (presentH / 1080.0) * (std::tan(ladder::kCurveVfovRad * 0.5) / std::tan(vfov * 0.5 > 1e-3 ? vfov * 0.5 : 1e-3));
}
/* [MEDIUM lane-OP 10-14] the owner's tiers (voice 10-14 06:24): FAITHFUL 1 px / MEDIUM 3 px / AGGRESSIVE 8 px. MEDIUM is the
 * ladder's tier 1 (LOSSY), whose certificate is stated at tau = 1 px (LadderParams::proxyTauPx[1]); dCert = epsColor x
 * px-per-rad / tau, so the same level stays <= 3 px from 1/3 of its 1-px distance. MEDIUM 3 px is therefore a SELECTION-time
 * scale on tier 1's switch distances (dCert[.][1] x 1/3): no ladder rebuild, no kOpVersion bump, the stored certificates
 * unchanged. Every site that compares a distance with a tier-1 certificate multiplies by this (picks AND interval edges, so
 * the two can never disagree). OPENGIRL_LADDER_MEDIUM_PX=<1..8> overrides (1 = the 1-px certificate). Tier 0 unchanged.
 * [SATDEC fix #2, Envy 07:11 (d)] AGGRESSIVE = 8 px the same way: tier 2's certificates are stated at its 4-px proxy
 * (LadderParams::proxyTauPx[2]) and scale as 1/distance like tier 1's, so tier 2 read at 8 px = dCert[.][2] x 4/8; 8 px > 3 px,
 * so AGGRESSIVE again simplifies at least as much as MEDIUM on the default path (the image-certified clamp of tier 2 to the
 * 1-px LOSSY distance lives in mesh_ladder_cert.cpp, which has no default caller). OPENGIRL_LADDER_AGGRESSIVE_PX=<4..16>
 * overrides (4 = the stored certificate). A pressure-raised effective tier reads the same scale as the user tier of that
 * number, by design. Any thread (magic statics).
 * [HYB3 lane-OP 10-17, kOpVersion 6] A HYB3 ladder's dCert (LevelRec::certSource 2) is a band distance at which the level
 * PASSED the tier's own bar (F 1 / M 3 / A 8 px + shade / xor), stored pre-divided by THIS scale's defaults
 * (mesh_ladder.h kHybTierPreDiv {1, 3, 2}), so at the defaults every site reads the band distance exactly (gate 6e). For
 * such a ladder OPENGIRL_LADDER_MEDIUM_PX / _AGGRESSIVE_PX no longer mean px: they only stretch the band distances. */
inline double ladder_tier_px_scale(int t) {
    static const double s = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_MEDIUM_PX");
        double px = (e && e[0]) ? std::atof(e) : 3.0;
        if (!(px >= 1.0 && px <= 8.0)) px = 3.0;
        return 1.0 / px;
    }();
    static const double s2 = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_AGGRESSIVE_PX");
        double px = (e && e[0]) ? std::atof(e) : 8.0;
        if (!(px >= 4.0 && px <= 16.0)) px = 8.0;
        return 4.0 / px;
    }();
    return t == 1 ? s : (t == 2 ? s2 : 1.0);
}
/* [CHG4] the PARETO CHAIN of a level table at tier t: levels L >= 1 with a finite dLegal that no COARSER level dominates (a
 * coarser level legal at least as close). Along the chain both coarseness and dLegal strictly increase, so the levels legal
 * at a distance are a prefix of the chain. Writes ascending L into lv / dLegal into dl; returns the length. */
inline int ladder_level_chain(const LadderLevelTab& tab, int t, uint8_t* lv, float* dl) {
    int n = 0;
    float best = std::numeric_limits<float>::infinity();
    for (int L = (int)tab.nLevels - 1; L >= 1; --L) {
        const float d = tab.dLegal[L][t];
        if (std::isfinite(d) && d < best) { lv[n] = (uint8_t)L; dl[n] = d; ++n; best = d; }
    }
    for (int i = 0; i < n / 2; ++i) { std::swap(lv[i], lv[n - 1 - i]); std::swap(dl[i], dl[n - 1 - i]); }
    return n;
}
uint64_t ladder_relevel_count();             /* [CHG4] mesh_decode.cpp */
uint64_t ladder_band_aware_attach_count();
struct LadderCurveSet {
    uint64_t ladderHash = 0;
    std::shared_ptr<const LadderLevelTab> tab;   /* [CHG4] null = no re-level (create path: the blob carries two lanes only) */
    float    slackM = 0.0f;
    ladder::Header hdr{};
    std::vector<uint16_t> cost;       /* 3 * hdr.curvePoints */
    uint8_t  level[2] = { 0, 0 };     /* ladder level held by the medium / low lane (0 = absent) */
    uint32_t bytes[3] = { 0, 0, 0 };  /* HIGH, medium, low */
    uint32_t tris[3] = { 0, 0, 0 };   /* [TRI-BAND] triangles per lane: HIGH, medium, low (index count / 3) */
    uint32_t verts0 = 0;              /* level-0 (full main slot) vertex count */
    /* [M6] the lanes' GEOMETRIC certificates (ladder LevelRec), HIGH / medium / low: the switch distance (m) per tier
     * FAITHFUL / LOSSY / AGGRESSIVE at H = 1080 and a 60 deg vfov (+inf = not legal in that tier; HIGH = 0), and the
     * level's colour error (m). Read by the atlas-pressure policy, which never reads the cost curves. */
    float    dCert[3][3] = {};            /* [CHG4] POSED-INCLUSIVE (ladder_dlegal): every pick and interval edge reads this */
    float    epsColor[3] = {};
    float    epsPosed[3] = {};        /* [CHG2] posed bound (m) per lane: rest + skinL1 * bindRadius (dCert certifies the REST pose) */
    bool     hasCurves = false;       /* false = no cost curves: the FAITHFUL budget selector never picks a lane */
    ladder::View view() const {
        ladder::View v; v.hdr = &hdr; v.costCurve = cost.empty() ? nullptr : cost.data(); return v;
    }
};

/* [M6] the near band's radius (m): within it a mesh is PROTECTED (never drawn coarser than level 0 because of pressure).
 * The larger of 16 m and the distance at which the mesh's own extent spans 10 % of the screen height (Envy ruling D4).
 * slackM = extent + 1 m (the attach offset), so r = slackM - 1. Shared by the draw builder's pressure picks and the
 * [M10] hot attach's trimmed-or-full decision, so both read the same band. */
inline double ladder_near_radius_m(const LadderCurveSet& cs, double vfov) {
    const double r = (cs.slackM - 1.0 > 0.1) ? (double)cs.slackM - 1.0 : 0.1;
    const double t = std::tan(vfov * 0.5 > 1e-3 ? vfov * 0.5 : 1e-3);
    const double d = r / (0.10 * t);   /* projected diameter 2r*H/(2 d tan) = 0.1 H  =>  d = r / (0.1 tan) */
    return d > 16.0 ? d : 16.0;
}
/* [M6 -> CHG2] the COARSEST lane (fewest triangles; 1 = medium slot, 2 = low slot; 0 = HIGH) whose tier certificate holds at
 * dEff. [CHG2] with tier-aware lanes the low slot can be the coarser one, so the pick compares triangles, not slot order.
 * [CHG5 lane M 10-07, Envy C4 ruling (A)] FLIP HYSTERESIS: cur = the instance's last pick (0 = HIGH, 1 / 2 = lane; -1 = none).
 * A lane COARSER than cur (fewer triangles) is picked only at dEff >= kLadderCoarserHyst x its legal-from distance; a lane
 * not coarser than cur keeps the plain rule, so going FINER is immediate and the 1 px certificate holds. */
constexpr double kLadderCoarserHyst = 1.15;
inline int ladder_pressure_pick(const LadderCurveSet& cs, int tier, double dEff, double presentH, double vfov, int cur = -1) {
    const int t = tier < 0 ? 0 : (tier > 2 ? 2 : tier);
    const double scale = (presentH / 1080.0) * (std::tan(ladder::kCurveVfovRad * 0.5) / std::tan(vfov * 0.5 > 1e-3 ? vfov * 0.5 : 1e-3))
                         * ladder_tier_px_scale(t);   /* [MEDIUM] tier 1 read at 3 px */
    const uint32_t curTris = (cur >= 0 && cur <= 2) ? cs.tris[cur] : 0u;
    int best = 0;
    for (int lane = 1; lane <= 2; ++lane) {
        if (cs.level[lane - 1] == 0) continue;
        const float dc = cs.dCert[lane][t];
        if (!std::isfinite(dc)) continue;                       /* +inf = not legal in this tier */
        const double hy = (cur >= 0 && cs.tris[lane] < curTris) ? kLadderCoarserHyst : 1.0;   /* [CHG5] coarser than cur */
        if (dEff >= hy * (double)dc * scale && (best == 0 || cs.tris[lane] < cs.tris[best])) best = lane;
    }
    return best;
}

/* ---- Tier residency state (Session-42 TAM Warm-tier S2) ----
 * Append-only enum; Hot is the default (tier-0, DEVICE_LOCAL atlas resident).
 * Warm = host-atlas resident (HOST_VISIBLE), demoted under V2.0 atlas pressure.
 * InTransit = demote/promote DMA copy in flight (discrete path only; UMA path
 * never enters InTransit since tier transitions are metadata-only).
 * Released = refcount hit zero, FIF-deferred destroy queued.
 * See memory/project_tam_warm_tier_design.md §6a + §6d. */
typedef enum {
    MESH_TIER_HOT        = 0,
    MESH_TIER_WARM       = 1,
    MESH_TIER_IN_TRANSIT = 2,
    MESH_TIER_RELEASED   = 3
} MeshTierState_C;

/* ---- Engine-internal struct definitions ---- */

struct SkinInfoC_S {
    std::atomic<uint32_t> refcount;    /* starts at 1 */
    uint32_t joint_count;
    char** joint_names;                /* joint_count null-terminated strings */
    float* inv_bind_matrices;          /* 16 * joint_count floats, col-major; or nullptr */
    float* alt_inv_bind_matrices;      /* 16 * joint_count floats, col-major; or nullptr */
};

/* Per-LOD slot inside MeshBuffersC_S. Layout-compatible with LODBuffersC_C for its first
 * six fields, and DELIBERATELY WIDER (R7.1 STEP 2, 2026-09-18 — see below). The extra fields
 * are internal-only: nothing memcpy's or reinterpret_casts between this type and LODBuffersC_C
 * (verified — the only bridge is fill_lod_internal(), which assigns field by field), so the
 * public POD's layout is untouched by appending here. */
struct LODBuffersC_Internal {
    uint8_t present;                   /* 0 = LOD absent */
    BufferHandle_C vertex_buffer;
    BufferHandle_C index_buffer;
    uint32_t index_count;
    uint32_t submesh_count;
    MeshBuffersRange_C* submesh_ranges; /* owned; nullable when submesh_count==0 */
    /* R7.1 STEP 2 (2026-09-18) — BAND-LANE BOOKKEEPING, append-only.
     * The fraction this slot was last welded at (0 = never welded / not a generated band).
     * Informational today; it is what the Step 4/5 hysteresis reads to know what is actually
     * resident, which is the whole point of a one-slot re-weld ladder. */
    float frac_built = 0.0f;
    /* Monotonic per-slot mint counter. Bumped by r71_upload_band_slot on EVERY successful
     * fill. It exists because a vb/ib comparison cannot see a re-mint that the allocator
     * satisfies with the SAME handle values — the band-lane case. Default-initialised so a
     * slot no weld ever touched still reads a defined value. */
    uint32_t slot_gen = 0;
    /* [DEDUP C2 accounting, 2026-09-22] bytes THIS lane's r71_upload_band_slot actually created
     * (0/0 for a caller-supplied creator LOD, which is not a generated band). dedup_identity = 1
     * when the lane owns NO vertex buffer and its indices address the main slot's vertex array.
     * Append-only; read at the retire chokepoints so live bytes fall exactly when they are freed. */
    uint32_t dedup_vb_bytes = 0;
    uint32_t dedup_ib_bytes = 0;
    uint8_t  dedup_identity = 0;
    /* [DEDUP C2, review F1c] the owning handle's main_content_gen at the moment this lane was
     * attached: an identity lane is valid ONLY while the main slot still holds that content. */
    uint32_t dedup_main_gen = 0;
    /* [R3] a ladder lane: the ladder level it holds and that level's certified switch distance for the tier in force
     * at create (metres at H = 1080). Zero on every non-ladder lane (fill_lod_internal / the retire paths). */
    float    ladder_dcert = 0.0f;
    uint8_t  ladder_level = 0;
};

/* [DEDUP C2 accounting] retire hooks, defined in mesh_decode.cpp next to the band writer so the
 * counters have ONE owner. `lane` is 1 for medium_lod (band 1) and 2 for low_lod (band 2).
 * `why` is "release" (the handle is freed) or "swap" (the main slot's vertex array was replaced
 * under an identity-space band, which invalidates the band's indices -- see
 * mesh_buffers_swap_active_lod_impl). Render-thread only (both callers are). */
void dedup_band_lane_retired(int lane, const LODBuffersC_Internal& l,
                             uint32_t skinnedMatched, uint32_t nonriggedMatched, const char* why);
/* [CHG lane M 10-07] index-atlas bytes held by live band lanes right now (attach adds, every retire subtracts): the
 * decimator's own share of the index atlas, which the pressure tier excludes (lanes are shed first, never tip a TIER). */
uint64_t dedup_live_band_ib_bytes();
/* [CHG3 lane M 10-07, Envy [f085d9] lane-room condition] LANES YIELD TO THE SCENE FIRST.
 * ladder_lane_pending_free_bytes: lane IB bytes retired (dedup_band_lane_retired) whose buffer has not left the index atlas
 *   yet (the FIF-deferred destroy frees it MESH_CACHE_FRAMES_IN_FLIGHT destroy frames later). mesh_decode.cpp.
 * mesh_cache_ladder_lane_census: every live handle's band lanes (medium = k 0, low = k 1) holding index-atlas bytes;
 *   reachable = an identity lane ladder_lane_detach can retire. Under g_live_mesh_mutex; mesh_cache.cpp.
 * ladder_lane_atlas_hook: called by the atlas bridge (Renderer_GetAtlasUsageStats) with the index used / cap it is about to
 *   report and the vertex used / cap. The draw builder's hook (draw_builder.cpp, registered at its first frame) first
 *   DETACHES lanes on the render thread (least recently wanted first) while scene + live lanes >= the shed line, down to the
 *   cap line, and counts the [LADDER-YIELD] witness; the call returns the bytes the bridge removes from the reported index
 *   USED (live lanes + lanes pending free), so every reader of the bridge (mesh pump brake and taper, scene eviction,
 *   lodBias, avatar residency, TP shed, perf trace) sees the SCENE alone. The bridge lives in sl-engine-lib and the draw
 *   builder in the DLL, so the lib dispatches through the registered pointers (unset in lib-only tools: report only).
 * ladder_yield_emit_final: the leg-end [LADDER-YIELD] line (Renderer_Shutdown). mesh_decode.cpp dispatchers. */
uint64_t ladder_lane_pending_free_bytes();
struct LadderLaneRef { uint8_t uuid[16]; uint8_t k; uint8_t reachable; };
void mesh_cache_ladder_lane_census(std::vector<LadderLaneRef>& out);
typedef uint64_t (*LadderLaneAtlasHookFn)(uint64_t idxUsed, uint64_t idxCap, uint64_t vtxUsed, uint64_t vtxCap);
void ladder_lane_atlas_hook_register(LadderLaneAtlasHookFn hook, void (*emitFinal)());
uint64_t ladder_lane_atlas_hook(uint64_t idxUsed, uint64_t idxCap, uint64_t vtxUsed, uint64_t vtxCap);
void ladder_yield_emit_final();
/* [DEDUP C2 accounting] resident walk over every live mesh handle: device-resident main-slot vertex
 * bytes, band-lane vertex/index bytes, measured at the allocator (Renderer_GetDeviceAtlasSuballoc).
 * Defined in mesh_cache.cpp (it owns g_live_meshes). */
struct DedupResidentWalk {
    uint64_t handles = 0, hot = 0, rigged = 0;
    uint64_t mainVbBytes = 0, mainVbRiggedBytes = 0;
    uint64_t band1VbBytes = 0, band1IbBytes = 0, band2VbBytes = 0, band2IbBytes = 0;
    uint64_t band1Lanes = 0, band2Lanes = 0, band1Identity = 0, band2Identity = 0;
    uint64_t unmeasured = 0;   /* buffers the allocator could not size (not in the device atlas) */
    uint64_t lockedByBands = 0; /* handles the LOD reconciler is told to leave alone (bands own distance) */
};
void mesh_cache_dedup_resident_walk(DedupResidentWalk* out);
/* [C5-DIAG lane M 10-06, deleted after the DECCORE gate] device atlas bytes per CREATE CLASS of every live handle:
 * 0 plain HIGH (no ladder, no key), 1 pending HIGH (key set: dormant hit or queued miss), 2 created from the ladder,
 * 3 hot-attached. Per class: handles, main-slot VB/IB bytes, and the bytes of the medium/low/lowest slots (creator
 * LODs on a HIGH handle, ladder lanes on a ladder one). Render thread, every 600 frames (one g_live_mesh_mutex hold).
 * [LADWIT (c) lane-CLOUD 10-26, Envy 06:2x: permanent] the r* arrays = the is_rigged subset of each class (static = total
 * minus rigged): the static decimator's ceiling, the bytes static scenery could ever give. */
struct CreateClassWalk { uint64_t handles[4] = {}, mainVb[4] = {}, mainIb[4] = {}, lodVb[4] = {}, lodIb[4] = {};
                         uint64_t rHandles[4] = {}, rMainVb[4] = {}, rMainIb[4] = {}, rLodVb[4] = {}, rLodIb[4] = {}; };
void mesh_cache_create_class_walk(CreateClassWalk* out);
/* [DEDUP C2 tokens] per-frame tick (render thread, from engine_refeed_meshes_own): emits the
 * cumulative [DEDUP-BAND-SUM] / [DEDUP-MEM] / [DEDUP-RESIDENT] / [DEDUP-EQ] block every 120
 * frames, INCLUDING at zero attaches (presence is the instrumentation witness). The final block
 * is emitted once from Renderer_Shutdown. Both defined in mesh_decode.cpp. */
void dedup_frame_tick(uint32_t frameCount);
void dedup_emit_sum_final();
/* [DEDUP C2] draw-time binding witness, INCREMENTED in draw_builder.cpp where the band's VB is
 * resolved (dbMeshVbFor), DEFINED in mesh_decode.cpp (sl-engine-lib, so lib-only tools link):
 * [0] band records resolved through the main slot (identity lanes), [1] band records through their
 * own VB, [2] HIGH records, [3] identity band records whose bound VB value != the high slot's VB
 * (or 0) -- must be 0, [4] identity band selections REFUSED because the main slot's content
 * generation differs from the one the band was built against (review F1c) -- the record falls back
 * to HIGH instead. Relaxed atomics (the skinned build runs on MT lanes). */
extern std::atomic<uint64_t> g_dedupDrawWitness[5];
/* [residency review 9.1] occlusion-filter NUMBERING witnesses (defined in mesh_decode.cpp, printed as
 * [OCCL-NUMBERING] on the dedup tick): [0] occlusion jobs decoded, [1] jobs whose raw LOD_MATCH_IC decode
 * DIFFERS from its R7.4-welded numbering (the misindex risk), [2] jobs whose filter was built in the
 * welded numbering (the fix), [3] occluded draws whose filter numbering == the resident's, [4] occluded
 * draws REFUSED on a numbering mismatch (drawn unfiltered instead), [5] occluded draws DRAWN with a
 * mismatched numbering (the bug; only possible under the opt-out). */
extern std::atomic<uint64_t> g_occlNum[6];

struct MeshBuffersC_S {
    std::atomic<uint32_t> refcount;    /* starts at 1 */

    /* High LOD — always present */
    BufferHandle_C vertex_buffer;
    BufferHandle_C index_buffer;
    uint32_t index_count;
    uint32_t submesh_count;
    MeshBuffersRange_C* submesh_ranges; /* owned; nullable when submesh_count==0 */

    uint8_t is_rigged;                 /* 0 or 1 */
    uint8_t has_bsm;                   /* 0 or 1 */
    float bsm[16];                     /* column-major; valid iff has_bsm==1 */

    SkinInfoC_S* skin_info;            /* nullable; shared-refcounted */

    LODBuffersC_Internal medium_lod;
    LODBuffersC_Internal low_lod;
    LODBuffersC_Internal lowest_lod;

    /* Session-42 TAM Warm-tier extension (append-only — preserves ABI for
     * existing FFI consumers, who see only the opaque MeshBuffersHandle_C
     * pointer). Initialized to MESH_TIER_HOT in mesh_buffers_create_impl.
     * Atomic for concurrent reads (render-thread lookupMesh) + writes
     * (demote/promote queue drain on render thread). Stored as uint32_t so
     * std::atomic gives lock-free single-word semantics on Windows MSVC. */
    std::atomic<uint32_t> tier_state;

    /* Atlas compaction (TP-chain residency arc, 2026-06-11, append-only):
     * g_destroy_frame_idx stamp of the last main-slot buffer WRITE (create /
     * swap_active_lod). The compaction pass skips entries younger than a few
     * frames: a just-created mesh's staging→atlas upload only flushes at the
     * NEXT prepareFrame (ResourceManager::processPendingAtlasCopies), so a
     * same-frame demote would copy a not-yet-written device slot to host
     * (silent geometry corruption). Render-thread write discipline (same as
     * the main-slot handle flips at swap_active_lod) — plain field, no atomic. */
    uint64_t main_slot_stamp_frame;

    /* Compaction ping-pong fix (2026-06-11 live-fire finding, append-only):
     * g_destroy_frame_idx stamp of the last promote-to-hot REQUEST. A promote
     * is the demand signal — a mesh promoted recently is being drawn, and
     * demoting it again just cycles it through the same atlas slot (measured:
     * maxFree pinned at 7.7MB across 10+ passes while yeuph explored). The
     * compaction pick skips recently-promoted entries so selection migrates
     * to genuinely stale Hot meshes, whose freed slots STAY free and coalesce.
     * Render-thread write discipline (promote requests + compaction both run
     * on the render thread) — plain field, no atomic. */
    uint64_t last_promote_frame;

    /* C2 cache-migration (additive): UUID self-clean key for g_mesh_by_uuid.
     * The engine previously had NO UUID->handle inventory (Haskell's mcEntries
     * map owns the UUID<->handle binding); C2 adds an engine-side map so a future
     * C3 staging path can route worker->render without the render thread reading
     * the shared lazy Haskell cache TVars. Render-thread write-once at register
     * (mesh_register_uuid_impl); read under g_live_mesh_mutex at release (self-
     * clean). ABI-safe append, same convention as tier_state / main_slot_stamp_frame
     * / last_promote_frame (opaque MeshBuffersHandle_C consumers see only the
     * pointer). uuid_registered=0 means never mapped -> release skips the self-clean. */
    uint8_t uuid[16];
    uint8_t uuid_registered;

    /* C5 cache-migration (additive, ABI-safe): the render-thread LRU age key —
     * the Haskell frameCount of the last render touch (mesh_touch_batch). This
     * RETIRES the Haskell-side mcEntries CEReady/CEWarm `lastUsedFrame` Word64;
     * the engine is now the single source of truth for mesh residency + LRU.
     *
     * PASSIVE store: written ONLY by mesh_touch_batch_impl (render thread) and
     * seeded at create. NEVER derived from g_destroy_frame_idx (that clock drives
     * the SEPARATE atlas-compaction actor — see mesh_cache_run_atlas_compaction_impl;
     * the two age-rankers are deliberately on different clocks). Demote/promote do
     * NOT touch it (warm-age continuity: a demoted-then-stale Warm mesh keeps its
     * last-touch age so the host-wall eviction picks the genuinely-coldest).
     *
     * UINT64_MAX sentinel (set at create) = NEVER touched yet => never-evictable
     * (protected) until the first render touch. A 0 seed would read as ancient =
     * evict-fresh; the eviction queries also exclude UINT64_MAX explicitly.
     * Plain field, render-thread write discipline (same as main_slot_stamp_frame /
     * last_promote_frame) — no atomic. */
    uint64_t last_used_frame;

    /* Async LOD-swap pipeline (2026-06-24, additive ABI-safe): a per-handle
     * lifecycle epoch that DEFEATS the free-then-recreate-same-UUID use-after-free
     * (BLOCKER H1/GAP2). The async LOD worker decodes off-thread carrying the
     * (uuid, epoch) it observed at DISPATCH; c_lod_staging_apply re-resolves the
     * handle by UUID on the render thread and rejects the staged swap unless the
     * CURRENT handle's promote_epoch still equals the job's epoch. Seeded from a
     * GLOBAL monotonic counter at create (so a recreated-same-UUID handle gets a
     * strictly fresh value) and BUMPED (re-assigned a fresh global value) on every
     * promote-to-hot AND on every release (refcount->0). A free-then-recreate or a
     * mid-flight promote therefore mismatches the captured epoch -> the stale decode
     * is dropped (its CpuMesh freed by apply), never spliced onto the wrong handle.
     * Atomic for the cross-thread read at register/lookup ordering safety; written
     * only on the render thread (create/promote) + the release chokepoint. */
    std::atomic<uint64_t> promote_epoch;

    /* Rung 3: append-only, opaque-handle ABI. PIN_RENDER: eviction/reconcile,
     * load seed and staged apply are the only writers. State dies with the handle;
     * no side map or cadence prune. lod_swap_frame uses mcRenderFrame, NOT the
     * engine destroy clock. lod_swap_valid distinguishes never; subtraction is unsigned. */
    int32_t lod_level = -1;
    int32_t lod_high_count = 0;
    int32_t lod_band_memo = -1;
    uint64_t lod_swap_frame = 0;
    uint8_t lod_locked = 0;
    uint8_t lod_inflight = 0;
    /* Preserve Just 0 vs Nothing (and Word64 wrap); frame 0 is a valid stamp. */
    uint8_t lod_swap_valid = 0;
    /* [DEDUP C2, review F1c] MAIN-SLOT CONTENT GENERATION. Bumped ONLY where the main slot's vertex
     * CONTENT changes (mesh_buffers_swap_active_lod_impl -- a different LOD's array). NOT bumped by tier
     * finalize, demote/promote or atlas compaction: those copy the same bytes. An identity band stores
     * the value it was built against (LODBuffersC_Internal::dedup_main_gen); the draw builder refuses to
     * resolve the band through a main slot of any other generation. Append-only (opaque-handle ABI). */
    uint32_t main_content_gen = 0;
    /* [residency review 9.1, 2026-09-22] NUMBERING HASH of the main slot's index list (FNV over the vertex
     * count + the u16 indices), 0 = unknown. Set where the main slot's CPU indices are in hand: create
     * (meshBuffersCreateFromCpuView -- the R7.4-WELDED numbering on the blob path) and the C++ LOD swap
     * (lod_upload_and_swap); every other swap resets it to 0. The occlusion filter is built in the numbering
     * of ITS OWN decode, and may be drawn against this slot only when the two hashes are equal. */
    uint64_t main_ib_hash = 0;
    /* [R3 2026-09-23] non-zero = the main slot is this ladder's LEVEL 0 (created from the ladder cache), and its
     * lanes are the ladder's coarser levels. Cleared by any main-slot swap. ladder_slack_m: the conservative
     * extent subtracted from camera distance to get d_eff for certified level selection. Append-only. */
    uint64_t ladder_hash = 0;
    float    ladder_slack_m = 0.0f;
    std::shared_ptr<const LadderCurveSet> ladder_curves;   /* [SELECTOR] null = no curves = always HIGH */
    /* [R4] residency: where the ladder lives in the cache, and whether the main slot is TRIMMED to the coarsest lane's
     * vertex prefix + index list (the medium lane's level) instead of level 0. Trimmed: no lanes; every consumer of
     * the main slot draws the coarsest level (valid geometry, never an index past the prefix). */
    uint64_t ladder_cache_key = 0;
    uint8_t  ladder_trimmed = 0;
    /* [M10 lane M 10-02] HOT ATTACH: the ladder cache key of a rigged mesh created as HIGH because its ladder was not
     * built yet (the create path queued the build). Non-zero only while ladder_hash == 0; cleared when the finished
     * ladder is attached in place (ladder_hot_attach_request -> ladder_residency_apply). Set before register. */
    uint64_t ladder_pending_key = 0;
    /* [M6 fix lane M 10-02] one residency request in flight per lane (bits 0/1) and per trim/grow: the IB-residency
     * loop used to re-ask every frame (M6 gate: 11k lane requests, 7k duplicate drops) and starve grows. Render thread. */
    uint8_t  ladder_lane_inflight = 0;
    uint8_t  ladder_res_inflight = 0;
    uint8_t  ladder_attached = 0;   /* [C5-DIAG] the ladder came by hot attach (deleted after the DECCORE gate) */
    /* [MIP LANES lane M 10-07, phase 1] ladder_src_numbered = 1: the ladder is attached CURVES-ONLY over the main slot's OWN
     * (the asset's) numbering. Level 0 draws the original HIGH buffers byte for byte; a lane's index list is remapped through
     * the inverse of the blob's perm[] (mesh_decode.cpp resRemapToSrc). Such a handle is never in the live-ladder registry
     * (the occlusion filter stays in source numbering) and is never trimmed (a prefix needs the collapse order: phase 2).
     * main_vert_count: the main slot's vertex count while it holds the create-time buffers (0 after any swap), the live-mesh
     * check a remapped lane needs. ladder_gen: bumped when the ladder identity changes with no buffer change, so the draw
     * registry refolds the entry (draw_builder contentStale). Render thread. Append-only. */
    uint8_t  ladder_src_numbered = 0;
    uint32_t main_vert_count = 0;
    uint32_t ladder_gen = 0;
    /* [SPLIT65536 lane-OP 10-19] the main slot's per-range VERTEX BASES (submesh_count of them, owned), nullptr = every base
     * 0, which is every mesh of <= 65,536 vertices. A larger main slot is cut into runs of whole faces; its u16 indices are
     * RUN-relative, so a face's draw adds main_range_vbase[f] to firstVertex (draw_builder DBMeshLOD::faceVBase). Set by
     * mesh_buffers_set_main_range_vbase_impl at create and by the C++ LOD swap; every main-slot swap clears it first.
     * A split mesh has no ladder (ladder_pool::on_create refuses > 65,535) and no lanes. Render thread. Append-only. */
    uint32_t* main_range_vbase = nullptr;
};
/* [R4] render thread: apply finished residency transitions (<= maxApply per frame); request one (retains h). */
void ladder_residency_apply(uint32_t maxApply, bool all = true,   /* [M6g-3c] all=false: trims + hot attaches wait */
                            bool (*shrinkVeto)(const MeshBuffersC_S*) = nullptr);   /* [M6i] drop a trim whose mesh came near */
/* [DECIM-PROBE] every live, untrimmed ladder handle's lane draw ranges and the HIGH ranges they stand for, in index-atlas
 * INDEX units (what a skinned batch's firstIndex / indexCount hold): per face, plus the whole-mesh range. toCoarse =
 * the reverse map (HIGH -> the coarsest lane) for the probe's negative control. Counts trimmed handles. */
struct LadderRangeMap { uint32_t fromFirst, fromCount, toFirst, toCount; };
void mesh_cache_ladder_range_maps(std::vector<LadderRangeMap>& toHigh, std::vector<LadderRangeMap>& toCoarse,
                                  uint32_t& ladderHandles, uint32_t& trimmedHandles);
bool ladder_probe_armed();
void mesh_cache_note_lane_change(MeshBuffersC_S* h);   /* [R4] a lane attached/detached: the refeed walks again */   /* OPENGIRL_DECIM_PROBE=1: residency transitions pause (the probe measures the selector) */
bool ladder_residency_request(MeshBuffersC_S* h, bool shrink);
/* [R4 IB residency] attach lane k (0 medium, 1 low) on demand; detach it (FIF-deferred) when unused. Render thread. */
bool ladder_residency_request_lane(MeshBuffersC_S* h, int k);
/* [CHG4] avOut (optional): the avatar LIDs whose committed skinned records the detach erased (pushed for redispatch), for
 * the [SKDIRTY-CAUSE] laneRetire attribution. ladder_lane_detach_count: detaches so far (the [LADDER-CHURN] retire term). */
bool ladder_lane_detach(MeshBuffersC_S* h, int k, std::vector<uint32_t>* avOut = nullptr);
uint64_t ladder_lane_detach_count();
/* [CHG4 lane M 10-07] RE-LEVEL a hot-attached mesh's lane slots to ladder levels (lm, ll) (0 = slot empty; lm < ll when both).
 * Render thread. Refuses (false) a mesh without a level table, trimmed, with a lane or residency request in flight, not HOT,
 * or already at (lm, ll). A slot whose level changes is detached (FIF-deferred, as any retire); the handle gets a new curve
 * set over the same table and a ladder_gen bump (the registry refolds the entry this refeed). mesh_decode.cpp. */
bool ladder_relevel_lanes(MeshBuffersC_S* h, uint8_t lm, uint8_t ll, std::vector<uint32_t>* avOut = nullptr);
/* [CHG4 TRI-DRAWN lane M 10-07] per live ladder lane IB (key = the IB BufferHandle value): its faces as (laneStart, laneCount,
 * highCount) plus whole-mesh totals, so the engine's post-cull witness can price a lane draw at its HIGH-equivalent
 * triangles. Under g_live_mesh_mutex (render thread, every 600 frames). mesh_cache.cpp. */
struct LadderLaneHighFace { uint32_t laneStart, laneCount, highCount; };
struct LadderLaneHigh { uint32_t laneTotal = 0, highTotal = 0; std::vector<LadderLaneHighFace> faces; };
void mesh_cache_ladder_lane_high_map(std::unordered_map<uint64_t, LadderLaneHigh>& out);
/* [CHG5 lane M 10-07] perf.csv ladLaneDraws: the live lane IB handles, and a generation that moves on every lane attach /
 * detach / re-level (vk_engine re-reads the handles only when it moves). */
uint64_t mesh_cache_ladder_lane_gen();
void mesh_cache_ladder_lane_gen_bump();
void mesh_cache_ladder_lane_ibs(std::vector<uint64_t>& out);
struct LadderResStats { uint64_t reqShrink, reqGrow, applied, appliedShrink, appliedGrow, dropped, allocFail, readFail; int64_t savedVbBytes; uint32_t inFlight;
                        uint64_t laneReq, laneAttached, laneDetached; int64_t laneIbBytes;
                        uint64_t hotReq, hotFull, hotTrim, hotDropped, hotAllocFail, hotReadFail;
                        uint64_t laneDupRefused, laneDupSent; uint32_t inFlightLane, inFlightRes;
                        uint64_t swapFrames;      /* [M6g-3c] frames on which >= 1 main-slot swap applied */
                        uint64_t shrinkVetoed;    /* [M6i] trims dropped at apply because the mesh came near */
                        /* [MIP LANES] refusals: hot attach (map not onto the ladder / live mesh != the ladder's source),
                         * lane (a level index with no source vertex / live mesh changed), and source vertices welded */
                        uint64_t hotMapRefused, hotLiveRefused, laneMapRefused, laneLiveRefused, mapWelds; };
LadderResStats ladder_residency_stats();
/* [M10 lane M 10-02] HOT ATTACH. A ladder that finishes building mid-session reaches the meshes already on screen: the
 * residency worker re-reads it by key (FREE), the render thread swaps the live HIGH main slot for the ladder's level 0
 * (or, outside the near band under pressure, straight to the coarsest level's prefix) through the same swap the
 * residency transitions use, and installs the ladder identity (PIN_RENDER). Render thread; retains h.
 * distMin = nearest observed instance distance (m; +inf = not seen), etier = effective tier, presentH / vfov = output. */
bool ladder_hot_attach_request(MeshBuffersC_S* h, float distMin, int etier, float presentH, float vfov);
/* [M10] the pending-key index (mesh_cache.cpp, under the leaf g_live_mesh_mutex): register files a handle whose
 * ladder_pending_key is set under that key; take removes every entry of the given keys and returns their mesh UUIDs
 * (UUIDs, never handles: the caller re-looks each up and re-checks it). */
struct LadderPendingHit { uint64_t key; uint8_t uuid[16]; };
void mesh_ladder_pending_take_impl(const uint64_t* keys, uint32_t n, std::vector<LadderPendingHit>& out);
uint32_t mesh_ladder_pending_size_impl();
/* [M6g] render-thread witness (Envy 17:1x): time the render thread spent WAITING for a decimator lock (residency
 * results, pending index, done queue, pool counters). Called right after the lock is taken, with the time taken before
 * the lock() call. Summed + max'd per witness window; mesh_cache.cpp. */
void ladder_rt_lock_wait_note(std::chrono::steady_clock::time_point before);
void ladder_rt_lock_wait_take(uint64_t* sumUs, uint64_t* maxUs);

/* [R3] live-ladder registry: how many live handles were created from ladder `lh`. The occlusion drain installs a
 * filter in ladder numbering only when its body's ladder is live (mesh_cache.cpp; any thread, leaf mutex). */
void mesh_cache_ladder_live_note(uint64_t lh, int delta);
bool mesh_cache_ladder_live(uint64_t lh);
/* [R3] ladder create / draw witnesses (defined in mesh_decode.cpp, printed as [LADDER-CREATE] / [LADDER-DRAW]):
 * g_ladderCreate: [0] hit blobs offered, [1] meshes created from the ladder, [2] refused (bad view/shape),
 *                 [3] medium lanes attached, [4] low lanes attached, [5] lanes refused (bounds / upload)
 * g_ladderDraw:   draws by lane: [1] level 0 (HIGH), [2] medium lane, [3] low lane, [0] ladder mesh with dist<=0 */
extern std::atomic<uint64_t> g_ladderCreate[6];
extern std::atomic<uint64_t> g_ladderDraw[4];
/* g_ladderHyst: [0] moved coarser (cleared the margin), [1] forced finer (below the certificate), [2] held inside
 * the band at a level the enter-pick would not choose, [3] latch miss (no/colliding state: enter-pick used) */
extern std::atomic<uint64_t> g_ladderHyst[4];

/* [DEDUP C2, review F1 (a)] OUR BANDS OWN DISTANCE -- OWNER RULING 2026-09-22 17:13 ET (relayed by
 * the coordinator): creator LODs are OUT ("god-awful 2005 decimations; we use our own"), so for EVERY
 * handle that carries a generated band lane (whatever its index space) the LOD reconciler must not swap
 * the main slot to an artist LOD. Such a handle is reported LOCKED to the reconciler (evict_stage
 * read_state, mesh_lod_snapshot_impl) and keeps its create-time main slot; the generated bands are its
 * distance LOD. DEFAULT ON; opt-out OPENGIRL_BANDS_OWN_DISTANCE=0 restores the reconciler for A/B.
 * The swap-time retire (F1b) and the content-generation check (F1c) stay as the belt for any swap that
 * still happens (opt-out, or a path that does not read the lock). Defined in mesh_decode.cpp. */
bool dedup_bands_own_distance_enabled();
inline bool dedup_handle_locked_by_bands(const MeshBuffersC_S* h) {
    if (!h || !dedup_bands_own_distance_enabled()) return false;
    return (h->medium_lod.present && h->medium_lod.dedup_ib_bytes != 0) ||
           (h->low_lod.present && h->low_lod.dedup_ib_bytes != 0) ||
           h->ladder_hash != 0;   /* [R3] a ladder mesh retires the creator LODs, lanes or not */
}

void mesh_lod_seed_impl(MeshBuffersHandle_C, int32_t);
uint32_t mesh_lod_snapshot_impl(MeshLodState*, uint32_t);
void mesh_lod_memo_impl(const uint8_t*, int32_t);
void mesh_lod_inflight_impl(const uint8_t*);
void mesh_lod_outcome_impl(const uint8_t*, uint64_t, int32_t);
void mesh_lod_clear_all_impl();
void mesh_lod_telemetry_impl(uint64_t*);

/* ---- Engine-internal implementation entry points (called by renderer_c_api.cpp wrappers) ---- */

/* Create a new MeshBuffersC handle. Refcount=1. Returns nullptr on bad input. */
MeshBuffersC_S* mesh_buffers_create_impl(
    BufferHandle_C vertex_buffer,
    BufferHandle_C index_buffer,
    uint32_t index_count,
    const MeshBuffersRange_C* submesh_ranges,
    uint32_t submesh_count,
    uint8_t is_rigged,
    const float* bind_shape_matrix_16f,           /* nullptr if absent */
    uint32_t skin_joint_count,                    /* 0 if no skin */
    const char* const* skin_joint_names,          /* nullable */
    const float* skin_inv_bind_matrices,          /* nullable */
    const float* skin_alt_inv_bind_matrices,      /* nullable */
    const LODBuffersC_C* medium_lod,              /* nullable */
    const LODBuffersC_C* low_lod,                 /* nullable */
    const LODBuffersC_C* lowest_lod);             /* nullable */

/* [SPLIT65536 lane-OP 10-19] install (or, bases == nullptr, clear) the main slot's per-range vertex bases
 * (MeshBuffersC_S::main_range_vbase). n must equal submesh_count, else the bases are cleared. An all-zero array is stored
 * as nullptr. Render thread, after the create / swap that installed the matching ranges. */
void mesh_buffers_set_main_range_vbase_impl(MeshBuffersC_S* h, const uint32_t* bases, uint32_t n);

/* Atomic refcount increment. Safe to call from any thread. No-op on nullptr. */
void mesh_buffers_retain_impl(MeshBuffersC_S* h);

/* Atomic refcount decrement. At zero, enqueues GPU buffers for FIF-deferred
 * destroy, releases SkinInfoC (if last ref), and deletes the struct. */
void mesh_buffers_release_impl(MeshBuffersC_S* h);

/* ---- C2 cache-migration (additive): engine UUID -> MeshBuffersC_S* map ----
 * Co-located with g_live_meshes, guarded by the SAME g_live_mesh_mutex (no new
 * mutex, no new lock-ordering edge). The cache-lineage off-heap store, DISTINCT
 * from the scene-graph g_meshRegistry draw-membership store. In C2 NOTHING in
 * the production render path reads this map; the only reader is the default-OFF
 * shadow oracle. It is the FOUNDATION C3 consumes (worker->render staging). */

/* Register/overwrite uuid -> h (render thread, at a CEReady binding site). Sets
 * h->uuid + uuid_registered=1. operator[] overwrite-safe: a re-register of the
 * same uuid with a new handle (churn) replaces the stale mapping. No-op on h==null. */
void mesh_register_uuid_impl(const uint8_t* uuid, MeshBuffersC_S* h);

/* Lookup uuid -> handle. Returns a BORROWED pointer (not retained) or nullptr.
 * Oracle-only reader in C2 (C3 will consume it on the production staging path). */
MeshBuffersC_S* mesh_lookup_by_uuid_impl(const uint8_t* uuid);

/* Reverse count of g_mesh_by_uuid entries (oracle size cross-check). */
uint32_t mesh_map_size_impl(void);

/* ---- Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator ----
 * The render thread drains the UUIDs of meshes whose GPU buffers were just retired by a
 * warm release (mesh_buffers_release_impl) and folds the affected object LIDs into the
 * draw-cache eviction delta so a release frame re-emits those objects' draws. drain copies
 * up to maxOut raw 16-byte UUIDs into out16, clears the accumulator, and returns the TOTAL
 * pending (caller detects total > maxOut = cap-hit). reset drops without reading (TP).
 * Render thread only. */
uint32_t mesh_cache_drain_buffer_swapped_impl(uint8_t* out16, uint32_t maxOut);
void     mesh_cache_reset_buffer_swapped_impl(void);

/* ---- Stage-4 freed-buffer FIX (2026-06-21): skinned-redispatch avatar-LID drain ----
 * Drain the avatar LIDs whose committed SkinnedMesh records were erased at a retire
 * chokepoint (engine_scene_remove_skinned_by_buffer). Copies up to maxOut LIDs into out,
 * clears the accumulator, returns the TOTAL pending (caller detects total > maxOut =
 * cap-hit → full rebuild). Render thread only. Mirrors mesh_cache_drain_buffer_swapped_impl. */
uint32_t mesh_cache_drain_skinned_redispatch_impl(uint32_t* out, uint32_t maxOut);

/* ---- Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED-redispatch object-LID drain ----
 * Drain the object LIDs whose committed non-rigged draws were erased at a generic-release
 * chokepoint (engine_scene_remove_nonrigged_by_buffer). Copies up to maxOut LIDs into out,
 * clears the accumulator, returns the TOTAL pending. Render thread only. Mirrors the skinned
 * drain. */
uint32_t mesh_cache_drain_nonrigged_redispatch_impl(uint32_t* out, uint32_t maxOut);

/* ---- C5 cache-migration: engine-owned mesh LRU (retires Haskell mcEntries) -----
 * The render thread re-keys its existing eviction ORCHESTRATION (MeshEviction.hs
 * Tier1/Tier2/host-wall policy, n-computation) off the engine `last_used_frame`
 * field via these queries.
 * All take ONLY g_live_mesh_mutex (taken alone — no new lock-ordering edge).
 *
 * ⚠ AMENDED BY FP-RELOCATE rung 1 AND EVICT-STAGE rung 3 (both 2026-09-08,
 * _STAGE_RELOCATION_PLAN section 4.4; composed on the rebase of rung 3 onto rung 1).
 * This block used to claim the protect-set was "UNCHANGED" in Haskell and that the
 * engine "does NOT own the eviction POLICY". Two things have moved:
 *   rung 1 — the in-frustum residency set `fp` (frustumProtect) is now derived, owned and
 *     stamped engine-side (engine_fp_build / engine_fp_touch / mesh_frustum_resident_mask,
 *     declared in draw_builder.h);
 *   rung 3 — the LOD candidate/act computation (self closure, spine, admission, dedup,
 *     band/memo + survivor filters, tier gate, ordering, budget walk, dispatch) is now
 *     engine_evict_stage_run (evict_stage.h), and the five Haskell LOD maps are gone —
 *     that policy state lives on the mesh handle (MeshBuffersC_S, above).
 * Every eviction THRESHOLD, cadence and gate decision still lives in MeshEviction.hs:
 * Tier1/Tier2/Preempt thresholds, batch sizes, cooldowns, min-ages, and WHEN the stage and
 * the eviction fire gate run. See renderer_c_api.h for the full stays/moves table.
 *
 * ⚠ AMENDED AGAIN BY DP-RELOCATE rung 2 + PROTECT-UNION rung 4 (2026-09-08, same plan
 * section). A SECOND component has moved — the distance-protect near-floor set
 * (distanceProtect: engine_dp_*) — and the UNION of the components is now assembled
 * engine-side for the demote pick (mesh_query_oldest_hot_v2, draw_builder.h). Haskell
 * hands v2 only the REMAINDER (visSet + selfAttach + hover + grace + avatar-admit) and
 * never materialises fp or dp again. Still Haskell policy: every threshold, batch size,
 * cooldown, min-age, the 85% high-water, the VRAM-headroom guard, the fire-gate
 * predicate, the shard cursor and the force-full decision. ⛔ mesh_query_oldest_hot_impl
 * below is UNCHANGED by rung 4 and its UUID-ASC tiebreak is a standing PIN_SEQ
 * obligation — v2 changes only where the protect set comes from. */

/* Render touch-batch (the flushTouches engine equivalent): for each of the `n`
 * inline 16-byte UUIDs, if the handle is live AND tier==HOT set last_used_frame =
 * frame. WARM/IN_TRANSIT are skipped (a touched-but-demoted mesh's promote is the
 * draw signal; its warm age stays the demote age). Render thread only. */
void mesh_touch_batch_impl(const uint8_t* uuids, uint32_t n, uint64_t frame);

/* rung 3b (2026-07-11): batched WARM-membership query for the kept-touch warm-promote
 * recovery pass — see the impl in mesh_cache.cpp. Collapses the per-candidate
 * mesh_lookup_by_uuid+mesh_buffers_get_tier warmMembers scan into ONE call (one
 * g_live_mesh_mutex acquisition for the whole batch). Writes out_warm[i]=1 iff uuid i is
 * registered AND tier==MESH_TIER_WARM, else 0. Returns an FNV-1a-64 of the input uuid
 * words when wantChecksum!=0 (transport oracle), else 0. Render thread only. */
uint64_t mesh_warm_members_batch_impl(const uint8_t* uuids, uint32_t n,
                                      uint8_t* out_warm, uint8_t wantChecksum);

/* [AV-ADM lane-HPSCENE 2026-11-19] batched RESOLVED membership for the AVLOAD admit pass
 * (engine/avatar_admit.cpp). out[i] = 1 iff uuid i is a key of g_mesh_by_uuid: the SAME
 * predicate as mesh_snapshot_resolved_impl (which copies exactly those keys), under ONE
 * g_live_mesh_mutex hold taken alone (no new lock, no new edge). Bumps the R1 arc-1c
 * bulk-snapshot census once per call (it is one bulk inventory read). Render thread only. */
void mesh_resolved_mask_impl(const uint8_t* uuids, uint32_t n, uint8_t* out);

/* [MUDDY P v3 DROP] the change-driven cloud-keep drop's per-uuid mesh reads (engine/avatar_wait.cpp), so it never copies
 * a whole set per frame. peek: out[i] = g_mesh_by_uuid's handle for uuid i, or nullptr (the SAME value the census reads
 * from mesh_snapshot_resolved_pairs_impl: absent and null-handle keys both read nullptr); BORROWED, valid on the render
 * thread (the sole releaser). dropped_mask: out[i] = 1 iff uuid i is in the terminal-DROP set mesh_snapshot_dropped_impl
 * copies. Each takes its ONE leaf lock alone, as the bulk readers do (no new lock, no new edge). Neither bumps the lookup
 * or snapshot counters: an observer's read, not a draw lookup or a bulk inventory read. Render thread only. */
void mesh_peek_batch_impl(const uint8_t* uuids, uint32_t n, MeshBuffersC_S** out);
void mesh_dropped_mask_impl(const uint8_t* uuids, uint32_t n, uint8_t* out);

/* Query the oldest-N HOT meshes by last_used_frame, ASCending (oldest first), for
 * the Tier1/Tier2 LRU demote pick. EXCLUDES: non-HOT, uuid_registered==0 (the
 * create-window handle whose zero UUID can never round-trip to Haskell), the
 * never-touched sentinel (last_used_frame==UINT64_MAX), entries younger than
 * minAge (curFrame - last_used_frame < minAge), and any uuid in the protect set
 * (protect/protectN, raw 16-byte UUIDs). Tiebreak: UUID ASC (matches the Haskell
 * Map.toList key order so the pick is deterministic). Writes up to n (uuid, frame)
 * pairs into outUuids (16N bytes) / outFrames (N u64); returns the count written.
 * Render thread only. */
uint32_t mesh_query_oldest_hot_impl(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                    const uint8_t* protect, uint32_t protectN,
                                    uint8_t* outUuids, uint64_t* outFrames);
/* E-1 (evict_tier.cpp): the SAME pick (the _impl above is this with countWitness=1 and no deadlines).
 * countWitness=0 = a DRY pick: no pickGrace witness bump (T1SKIP dry checks, the oracle's reference).
 * dlRender (render clock) / dlDestroy (destroy clock), when non-null, get the EARLIEST frame any
 * UNPROTECTED HOT resident leaves the min-age gate / the ping-pong grace (UINT64_MAX = none): the
 * T1SKIP run deadline. Caller pre-sets both to UINT64_MAX. */
uint32_t mesh_query_oldest_hot_ex(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                  const uint8_t* protect, uint32_t protectN,
                                  uint8_t* outUuids, uint64_t* outFrames, int countWitness,
                                  uint64_t* dlRender, uint64_t* dlDestroy);
/* The ping-pong grace's DESTROY clock now (the clock dlDestroy is in). */
uint64_t mesh_destroy_clock_now(void);

/* Query the oldest-N WARM meshes by last_used_frame, ASC, for the host-atlas-wall
 * cold-tier drop (runHostAtlasEvictCheck). Same exclusions as the HOT query but
 * tier==WARM and NO protect set (caller passes Set.empty). Writes up to n raw
 * 16-byte UUIDs into outUuids; returns the count. Render thread only. */
uint32_t mesh_query_oldest_warm_impl(uint32_t n, uint64_t minAge, uint64_t curFrame,
                                     uint8_t* outUuids);

/* Eviction-TRIGGER population counts: live registered handles by tier. Filters
 * uuid_registered==1 so this matches the old mcEntries CEReady/CEWarm count (the
 * readyCacheSize > 1000 Tier1 + > 4096 Tier-B triggers must not fire more
 * aggressively than the C4 baseline). Render thread (cheap O(live)). */
void mesh_count_by_tier_impl(uint32_t* out_hot, uint32_t* out_warm);

/* TP bulk release: release EVERY live registered handle (the clearMeshCache sweep
 * that previously iterated mcEntries). Walks a snapshot of g_mesh_by_uuid values
 * and mesh_buffers_release_impl's each; release self-cleans the map entry. Render
 * thread only (clearMeshCache runs on TP). */
void mesh_release_all_impl(void);

/* ---- C4 cache-migration: engine-authoritative RESOLVED + CLAIM/DROP sets -----
 * C4 takes the render thread OFF the shared mcEntries TVar for the CLAIM (worker
 * fetch de-dup) and the deterministic-terminal DROP classes (mirroring the C1
 * texture tryClaim / markPermanentlyDropped). The requestMeshesPump `needed` filter
 * becomes engine-authoritative: resolved (g_mesh_by_uuid) ∪ in-flight (claim ∪
 * staged-undrained) ∪ dropped. The claim + drop sets live behind a NEW LEAF
 * g_mesh_claim_mutex that NEVER reads g_live_meshes/g_mesh_by_uuid (the C1 hard
 * rule — no worker<->render m_textureMap-class race, no lock-ordering edge). */

/* Bulk RESOLVED snapshot — the raw 16-byte UUIDs of every live registered handle,
 * ONE copy under g_live_mesh_mutex (the C2-oracle-proven equivalent of the mcEntries
 * CEReady/CEWarm key set). Up to maxOut UUIDs; returns the TOTAL (caller grows). */
uint32_t mesh_snapshot_resolved_impl(uint8_t* outBuf, uint32_t maxOut);
/* MESHPUMP-RELOCATE rung 6 (2026-09-09): the requestMeshesPump `needed` filter, engine-side.
 * wanted = the caller's nearest-first, null-free candidate list (16 B each); admit / retry
 * = the two small Haskell-owned sets (off-frustum avatar admit; retryable-transient uuids);
 * useFpGate = apply the in-frustum residency mask (rung 1's g_fpMids); parkOver = the soft
 * staging brake. Writes outMask[i] = 1 iff wanted[i] is NEEDED, preserving the caller's
 * order; *outResolvedN = |g_mesh_by_uuid|, *outInflightN = |claimed ∪ staged|, *outFpN =
 * the global fp size. Same predicates as the Haskell arm, each container read under ITS
 * OWN lock, sequentially (never nested): g_live_mesh_mutex, g_mesh_claim_mutex (claimed +
 * dropped), g_mesh_staging_mutex (leaf). Returns the needed count. */
uint32_t mesh_pump_filter_impl(const uint8_t* wanted, uint32_t n,
                               const uint8_t* admit, uint32_t nAdmit,
                               const uint8_t* retry, uint32_t nRetry,
                               uint32_t useFpGate, uint32_t parkOver,
                               uint8_t* outMask, uint32_t* outResolvedN,
                               uint32_t* outInflightN, uint32_t* outFpN);
/* [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's per-uuid membership flags: one byte per input uuid,
 * bit0 resolved, bit1 claimed, bit2 staged, bit3 dropped, bit4 fp member (indices < nFp only); *outFpN = fp size.
 * Every container is copied by its OWN existing snapshot impl (today's lock holds, unchanged) and the copy is
 * probed after the lock drops. PIN_RENDER. Returns n. See the impl comment in mesh_cache.cpp. */
uint32_t mesh_redrive_flags_impl(const uint8_t* uuids, uint32_t n, uint32_t nFp,
                                 uint8_t* outFlags, uint32_t* outFpN);
/* [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: hand the last mesh_pump_filter_impl call's lists (NEEDED in wanted
 * order; the uuids the parked-bytes brake alone kept out) to the caller by swap, 16 B per uuid; the caller's cleared
 * buffers become the next stash. PIN_RENDER (the pump is the filter's only caller). */
void mesh_pump_stash_swap_impl(std::vector<uint8_t>& needed, std::vector<uint8_t>& parked);
/* [LADDER-LOAD lane-LB 2026-10-10] static-scene load witness for the owner-bar measurement (lane-LB_PLAN_2026-10-10.md
 * §2): re-probes the last mesh_pump_filter_impl call's in-frustum-OK wanted uuids (the pump's own frustum gate) against
 * the resolved and dropped sets NOW. outstanding = fpWanted - resident - dropped = the scene meshes on screen still
 * loading. calls = filter calls so far (0 = the engine filter never ran: the field is void). PIN_RENDER (same thread as
 * the filter; takes the live-mesh and claim locks one after the other, never nested). */
void mesh_pump_load_probe_impl(uint32_t* fpWanted, uint32_t* resident, uint32_t* dropped, uint64_t* calls);

/* R1 (arc-1c): the SAME single g_live_mesh_mutex hold, emitting (uuid, handle) pairs so
 * the render path never re-enters the lock once per element. Parallel output arrays; the
 * uuid buffer is byte-identical to mesh_snapshot_resolved_impl's. Returns the TOTAL
 * (caller grows + retries). ⛔ Handles are BORROWED and are held for a whole build — the
 * full lifetime argument (every mesh free is render-thread-only, so a render thread inside
 * its own build cannot free one) is at the definition in mesh_cache.cpp. DO NOT move any
 * mesh release to a worker without retaining across that window. */
uint32_t mesh_snapshot_resolved_pairs_impl(uint8_t* outUuid, MeshBuffersC_S** outH,
                                           uint32_t maxOut);

/* R1 (arc-1c) lock-acquisition census — render-path mesh-inventory acquisitions ONLY
 * (per-uuid lookups + bulk snapshots), bumped in BOTH arms so the baseline is measured
 * rather than assumed. Does NOT count register/release/touch/tier-query/compaction. */
uint64_t mesh_lookup_calls_impl(void);
uint64_t mesh_snapshot_calls_impl(void);

/* Worker fetch CLAIM (de-dup). try_claim returns 1 iff the uuid was NOT already
 * claimed (caller fetches only on 1); null uuid → 0. release_claim erases (worker
 * terminal — guaranteed by a Haskell `finally`). clear_claims empties the claim set
 * AND the drop set on TP. snapshot_inflight emits the claim-set UUIDs (bulk). */
uint8_t  mesh_try_claim_impl(const uint8_t* uuid);
void     mesh_release_claim_impl(const uint8_t* uuid);
void     mesh_clear_claims_impl(void);
uint32_t mesh_snapshot_inflight_impl(uint8_t* outBuf, uint32_t maxOut);

/* Deterministic-terminal DROP set (engine/GPU decode-fail, attempts>=3). mark_dropped
 * records a uuid the render publish-filter must stop re-publishing (else a re-fetch +
 * re-decode storm); snapshot_dropped emits it (bulk); clear_dropped empties it.
 * Cleared per-uuid on a successful mesh_register_uuid + wholesale on TP. */
void     mesh_mark_dropped_impl(const uint8_t* uuid);
uint32_t mesh_snapshot_dropped_impl(uint8_t* outBuf, uint32_t maxOut);
void     mesh_clear_dropped_impl(void);

/* Snapshot the QUEUED-but-undrained staging-queue UUIDs (the in-flight filter MUST
 * fold these — a pushed-not-yet-drained uuid is neither claimed nor resolved). */
uint32_t mesh_staging_snapshot_uuids_impl(uint8_t* outBuf, uint32_t maxOut);

/* ---- C3 cache-migration: mesh worker->render C++ STAGING QUEUE -------------
 * The [MIP-BLIT] cold-load AV-KILL core. Before C3 the forkIO fetch worker wrote
 * the HEAVY lazy values CEAsset !ByteString / CEDecoded !DecodedMesh into the
 * shared Haskell mcEntries TVar; the render thread then FORCED them out (decode +
 * the per-frame `entries deepseq`). Under GHC -xn optimistic blackholing that
 * cross-HEC force of a thunk a worker is also evaluating = an ACCESS VIOLATION.
 * C3 routes the raw fetched bytes through this POD engine queue instead: the
 * worker mesh_staging_push()es a COPY of the bytes (engine-owned); the render
 * thread mesh_staging_drain()s them, decodes, and writes the resulting CEReady
 * handle into mcEntries (a render-thread write — the draw path is unchanged). No
 * heavy lazy value ever crosses HECs again.
 *
 * BACKPRESSURE (NON-NEGOTIABLE — the task#20 23GB OOM guard): push is bounded by
 *   (a) a BYTE cap (default 1GB, env OPENGIRL_MESH_PARK_BUDGET_MB; 0 = NO byte
 *       cap, NOT a zero-size queue) — reuses the existing meshParkBudgetBytes
 *       value so the pump's soft brake and this hard cap agree, AND
 *   (b) a secondary DEPTH cap (env OPENGIRL_MESH_STAGE_DEPTH default 4096; 0 = no
 *       depth cap) restoring the fast hard-stop the deleted decodeBacklogCap gave.
 * push returns 0 when full; the worker threadDelay()s and retries (it never
 * re-fetches while the queue is full — mirrors the texture pump's pend>128 pause).
 *
 * BYTE-COUNTER OWNERSHIP (UAF/leak/underflow safe): the byte counter is
 * incremented at push and decremented ONLY at free — NEVER at pop. drain MOVES
 * ownership of the bytes to the render thread (still counted) without touching the
 * counter; the render frees each buffer (decode-success / terminal-fail) via
 * mesh_staging_free which is the SOLE decrement site; requeue (atlas-full park)
 * leaves the bytes counted. Haskell NEVER frees engine memory directly.
 *
 * COPY-at-push: push memcpy's the caller's bytes into engine memory, so the
 * caller's (off-heap) ByteString may die the instant push returns — no UAF.
 *
 * LOCK SAFETY: g_mesh_staging_mutex is a LEAF taken ALONE (push/pop/requeue/clear/
 * bytes/depth/free). The drain pops a batch UNDER it, RELEASES it, THEN does the
 * heavy decode + mesh_register_uuid (which takes g_live_mesh_mutex). The staging
 * mutex is NEVER held across the decode and NEVER nested with g_live_mesh_mutex /
 * g_tier_finalize_mutex / g_destroy_queue_mutex — no ordering cycle. ABI: append-only.
 *
 * The staging handoff ships DEFAULT-ON (it IS the C3 deliverable). */

/* The POD hand-back struct `MeshStagedItem` is defined in renderer_c_api.h (the
 * public ABI header this file #includes at the top) so the Haskell FFI peeks one
 * canonical layout. `bytes` is owned by the outstanding registry after drain;
 * the render thread MUST mesh_staging_free it after consumption, or commit a
 * requeue on atlas-full. payload_kind distinguishes raw-engine, raw-Haskell, and
 * packed-CpuMesh data; source_len preserves original-asset telemetry. */

/* Worker push: COPY `bytes` (len) into an engine-owned node; returns 1=accepted,
 * 0=rejected (byte-cap OR depth-cap full → worker pauses + retries). Increments
 * the byte counter by len on accept. Thread: fetch worker (any HEC). */
uint8_t mesh_staging_push_impl(const uint8_t* uuid, const uint8_t* bytes,
                               uint32_t len, uint32_t gen, uint8_t is_unparseable);

/* PIN_SEQ(initial-mesh-create), Step 2. COPY one packed CpuMesh blob into the
 * existing bounded queue. Returns 1 only after queue ownership commits;
 * on 0 the caller retains its temporary. Thread: the sole-forcer fetch worker. */
uint8_t mesh_staging_push_prepared_impl(const uint8_t* uuid, const uint8_t* blob,
                                        uint32_t blob_len, uint32_t source_len,
                                        uint32_t gen);

/* Render drain: pop up to out_cap nodes from the FRONT (FIFO ≈ nearest-first,
 * the pump publishes nearest-first), MOVE byte-ownership into out[i].bytes
 * (heap buffer the render must free/requeue), and return the count drained. Does
 * NOT decrement the byte counter (ownership moved, bytes still counted). Thread:
 * render only. */
uint32_t mesh_staging_drain_impl(uint32_t out_cap, MeshStagedItem* out);

/* Legacy render requeue, kept ABI-stable until Step-3 wiring. The outstanding
 * registry, not these caller fields, is authoritative. */
void mesh_staging_requeue_impl(const uint8_t* uuid, uint8_t* bytes,
                               uint32_t len, uint32_t gen, uint8_t is_unparseable);

/* PIN_SEQ(initial-mesh-create), Step 2. Move the registry-authoritative
 * outstanding owner back to the queue. The possibly-allocating queue insertion
 * commits before the outstanding owner is erased. Returns 1 on committed transfer;
 * on 0 the outstanding owner remains authoritative. Thread: render only. */
uint8_t mesh_staging_requeue_prepared_impl(uint8_t* bytes);

/* Default-on ownership transfer; OPENGIRL_MESH_STAGING_ZERO_COPY=0 restores
 * copies while preserving the public pointer/lifetime and byte-counter contract. */

/* Free a drained/render-owned buffer AND decrement the byte counter by its tracked
 * len. The SOLE byte-counter decrement site. No-op on null. Thread: render only. */
void mesh_staging_free_impl(uint8_t* bytes);

/* TP: drop all QUEUED (not-yet-drained) nodes + subtract their bytes from the
 * counter. Drained-but-outstanding render-owned buffers are NOT touched here (the
 * render frees them via the drain's own gen-guard / commit). Thread: render only. */
void mesh_staging_clear_impl(void);

/* Live staged + drained-not-yet-freed byte total (the pump's soft-brake input). */
uint64_t mesh_staging_bytes_impl(void);

/* Current QUEUED node count (telemetry / drain early-out). */
uint32_t mesh_staging_depth_impl(void);
// AVWAIT observer: queued and checked-out staging UUIDs, read under the leaf
// staging mutex only. Required count returned; no ownership or queue mutation.
uint32_t mesh_snapshot_staged_impl(uint8_t* out, uint32_t cap);
/* [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: uuids whose staging push the byte / depth cap refused within the
 * last maxAgeMs (16 B each, up to cap); returns the total and prunes older stamps. Leaf staging mutex only. */
uint32_t mesh_staging_refused_snapshot_impl(uint8_t* out, uint32_t cap, uint32_t maxAgeMs);

/* FREE reader: one mutex-consistent snapshot covering every queued/outstanding
 * owner and the retained-byte count. No container reference escapes. */
uint8_t mesh_staging_ownership_snapshot_impl(MeshStagingOwnership* out);

/* LOD selector — ports selectLODBuffers Haskell logic (MeshCache.hs:127).
 * Returns 0 with out-params filled on success; -1 if h is nullptr. */
int32_t mesh_buffers_select_lod_impl(
    const MeshBuffersC_S* h,
    float distance,
    float radius,
    BufferHandle_C* out_vertex_buffer,
    BufferHandle_C* out_index_buffer,
    uint32_t* out_index_count,
    const MeshBuffersRange_C** out_ranges,        /* borrow, lifetime=handle's */
    uint32_t* out_range_count);

uint8_t mesh_buffers_is_rigged_impl(const MeshBuffersC_S* h);

/* Per-LOD atlas residency (2026-06-03): atomically replace the active (drawn)
 * main-slot vertex/index buffers + submesh ranges with a newly-uploaded LOD.
 * The caller created new_vertex/index_buffer via renderer_create_buffer from the
 * warm host LOD data. The OLD main-slot buffers are FIF-deferred for destroy
 * (queue_buffer_for_destroy, frame+FRAMES_IN_FLIGHT) so in-flight frames stay
 * valid; the old ranges array is CPU-only and freed immediately. Render thread
 * only. new_range_count MUST equal the HIGH submesh count (per-face TE binding
 * indexes textures by submesh position). Returns 0 on success, -1 on null handle
 * / zero new buffers. Single-resident-LOD model: only the main slot is used. */
int32_t mesh_buffers_swap_active_lod_impl(
    MeshBuffersC_S* h,
    BufferHandle_C new_vertex_buffer,
    BufferHandle_C new_index_buffer,
    uint32_t new_index_count,
    const MeshBuffersRange_C* new_ranges,
    uint32_t new_range_count, int32_t target_level = -1);

const SkinInfoC_S* mesh_buffers_get_skin_info_impl(const MeshBuffersC_S* h);

/* Stage 4 integration additions (driven by consumer-site need). Retaining the
 * FFI surface scope within scoping-doc §2's 11 total (6 v1-min + 5 week-2
 * accessors). Adding the 5 ahead of schedule because Stage 4 consumer-site
 * rewrites cannot avoid heap-resident SkinInfo / list-of-ranges without these. */
uint32_t mesh_buffers_get_index_count_impl(const MeshBuffersC_S* h);
const MeshBuffersRange_C* mesh_buffers_get_submesh_ranges_impl(
    const MeshBuffersC_S* h, uint32_t* out_count);

uint32_t skin_info_get_joint_count_impl(const SkinInfoC_S* s);
const char* skin_info_get_joint_name_impl(const SkinInfoC_S* s, uint32_t idx);
const float* skin_info_get_inv_bind_matrices_ptr_impl(const SkinInfoC_S* s);
const float* skin_info_get_alt_inv_bind_matrices_ptr_impl(const SkinInfoC_S* s);

/* ---- Frame hooks (called from vk_engine.cpp after Option E drain) ---- */

/* Increment destroy-queue frame counter. Render thread only. */
void mesh_cache_advance_destroy_frame_impl();

/* Drain entries whose notBeforeFrameIdx <= current counter. Calls
 * Renderer_DestroyBuffer for each ready handle. Render thread only. */
void mesh_cache_drain_pending_destroys_impl();

/* Warm-tier async rework (2026-06-07): deferred tier-transition finalize.
 *   commit  — post-submit: stamp staged finalize records onto the FIF clock +
 *             move them live (called after a successful vkQueueSubmit).
 *   drain   — prepareFrame reclaim: apply records whose copy fence has passed
 *             (swap handles, FIF-defer old slots, finalize tier, release retain).
 *   force   — teleport boundary: apply ALL records unconditionally (device idle).
 * Render thread only. */
void mesh_cache_commit_tier_finalize_impl();
void mesh_cache_drain_pending_tier_finalize_impl();
void mesh_cache_force_finalize_all_impl();

/* ---- Tier transition (Session-42 TAM Warm-tier S2) ----
 *
 * Demote: Hot → Warm. UMA path = atomic state update (no copy). Discrete path
 * = enqueue device→host vkCmdCopyBuffer at next frame boundary, free
 * DEVICE_LOCAL atlas slot, allocate HOST_VISIBLE host-atlas slot,
 * tier_state = InTransit until copy completes → Warm.
 *
 * Promote: Warm → Hot. UMA path = atomic state update. Discrete path =
 * enqueue host→device copy + DEVICE_LOCAL slot allocation, tier_state =
 * InTransit → Hot.
 *
 * Both ops are bounded by per-frame budgets in
 * mesh_cache_drain_pending_tier_transitions_impl. Caller (V2.0 evictOldest /
 * lookupMesh CEWarm) enqueues; render thread drains.
 *
 * S2 SCOPE: API plumbed end-to-end + UMA path complete. Discrete path
 * vkCmdCopyBuffer recording lands in S3 (needs render-thread command-buffer
 * context); for now S2 enqueues + leaves the GPU-copy as a TODO emission to
 * stderr so any out-of-band caller surfaces a diagnostic instead of silently
 * succeeding.
 */

/* Enqueue a demote (Hot → Warm). No-op on null handle or non-Hot state.
 * Returns 0 on enqueued/applied, -1 on rejected (already demoted/in-transit). */
int32_t mesh_buffers_demote_to_warm_impl(MeshBuffersC_S* h);

/* Enqueue a promote (Warm → Hot). No-op on null handle or non-Warm state.
 * Returns 0 on enqueued/applied, -1 on rejected (already hot/in-transit). */
int32_t mesh_buffers_promote_to_hot_impl(MeshBuffersC_S* h);

/* Returns the current MeshTierState_C value (cast from atomic). 0 (HOT) on
 * null handle. Lock-free; safe from any thread. */
uint32_t mesh_buffers_get_tier_impl(const MeshBuffersC_S* h);

/* Async LOD-swap pipeline (2026-06-24): read a handle's current promote_epoch.
 * The Haskell dispatcher captures this at DISPATCH and carries it in the LOD job;
 * c_lod_staging_apply re-reads it on the render thread and rejects the swap on a
 * mismatch (the free-then-recreate-same-UUID / mid-flight-promote UAF guard).
 * Returns 0 on null handle (a 0 captured at dispatch could only have come from a
 * null handle, which the dispatcher would not have queued). Lock-free. */
uint64_t mesh_buffers_promote_epoch_impl(const MeshBuffersC_S* h);

/* Global monotonic epoch allocator (async LOD pipeline). Returns a strictly fresh
 * value on each call; seeds promote_epoch at create and re-stamps it on promote +
 * release. Internal — exposed in the header only so mesh_lod_staging.cpp's clear
 * path / future callers share the one counter. */
uint64_t mesh_lod_next_promote_epoch();

/* Render-thread frame hook: process pending demote + promote queues with
 * per-frame budgets. Mirrors mesh_cache_drain_pending_destroys_impl pattern.
 *
 * Default budgets defined at mesh_cache.cpp:42-43 (8 demotes / 4 promotes per
 * frame). Pass 0 for either parameter to use the default; non-zero overrides.
 *
 * Per-path semantics (S3.5 — actual vkCmdCopyBuffer wired):
 *
 *   - UMA_UNIFIED path: queues hold zero entries by construction (the
 *     enqueue path takes the metadata-only branch). Function returns fast.
 *
 *   - DISCRETE_SEPARATE path: builds a TierTransitionEntry_RAW batch from
 *     the pending demote/promote queues (capped by per-frame budget) and
 *     invokes Renderer_TierProcessTransitions in renderer_api.h. That
 *     allocates a destination slot in the appropriate atlas (host atlas
 *     for demote, device atlas for promote), records vkCmdCopyBuffer for
 *     each entry's vertex + index buffers in a single-time-commands batch,
 *     submits + waits for completion. After the call returns, this drain
 *     atomically swaps each MeshBuffersC's vertex_buffer/index_buffer to
 *     the new slot, FIF-defers free of the old slot via
 *     queue_buffer_for_destroy, and finalizes tier_state to the target
 *     state (Warm for demote, Hot for promote). Per-entry allocation
 *     failures (host atlas full, device atlas full on promote) are
 *     telemetered via g_demote_starved_total / g_promote_starved_total
 *     counters; the affected entry's tier_state reverts (Hot on demote
 *     fail, Warm on promote fail) so the mesh continues to render against
 *     its original slot until headroom frees and the next drain retries. */
void mesh_cache_drain_pending_tier_transitions_impl(uint32_t demote_budget,
                                                     uint32_t promote_budget);

/* [M1-PF lane M 10-03] Promote-rank provider for the drain's avatar-coherent order. The scene store
 * (scene_mesh_owner_rank, scene_object_manager.cpp) lives in the DLL target only, so the static lib
 * takes it as a pointer: the DLL's per-frame drain wrapper (renderer_c_api.cpp) sets it before every
 * drain, and a binary that never sets it (the standalone tests) ranks nothing and keeps FIFO order.
 * Same signature as scene_mesh_owner_rank. Render-thread only. */
typedef uint32_t (*MeshPromoteRankFn)(const uint8_t* uuids16, uint32_t n, const float* camSl,
                                      uint32_t* outGroup, float* outDistSq, uint8_t* outIsAvatar);
void mesh_cache_set_promote_rank_fn_impl(MeshPromoteRankFn fn);

/* ---- Atlas CARVE + CONSOLIDATION pass ------------------------------------
 *
 * ⚠ THIS COMMENT PREVIOUSLY DOCUMENTED A DELETED DESIGN. Until 2026-07-31 it
 * described the 2026-06-11 tier-cycling pass — a watermark trigger
 * (`maxFree < watermark`), a "demote the K highest-offset meshes" policy, and
 * two env vars (OPENGIRL_ATLAS_COMPACT_WATERMARK_MB, _K) that do not exist in
 * the code and have no getenv anywhere in the tree. It also called
 * atlasSuballocate "address-ordered first-fit"; it has been BEST-fit by default
 * since R3 (OPENGIRL_ATLAS_BESTFIT, resource_manager.cpp). None of that survived
 * the 2026-07-01 demand-driven redesign. The mechanism below is what runs.
 *
 * The fragmentation observation that motivated the original pass is still true
 * and is still the reason this exists: usedV stays flat while the largest
 * contiguous free run collapses, because survivor allocations pepper the address
 * space and freed regions cannot coalesce past them. Measured 2026-07-31 at a
 * dense 65-avatar venue: ~86MB free in ~400 regions with maxContig pinned at
 * 0.68MB, against a 5.24MB rigged-avatar VB. That is a CONTIGUITY failure at
 * high occupancy — growing the atlas is not the lever.
 *
 * WHAT IT DOES NOW (mechanism + history in the block comment on the definition
 * in mesh_cache.cpp):
 *   - Arms on unmet demand (atlasSuballocate's failedDemandMax, consumed every
 *     pass and sticky across the cooldown) OR, since 2026-07-31, proactively on
 *     the maxContig GAUGE falling below a threshold — so consolidation can run
 *     in the quiet frames instead of only after allocations have already failed.
 *   - Snapshots the free regions, walks live HOT meshes for ELIGIBLE device-atlas
 *     blocks, and two-pointers a min-EVICT-COST window whose span >= need over
 *     maximal contiguous runs of {free ∪ eligible}.
 *   - RELOCATES the live blocks out of that window (default) — a device-local
 *     vkCmdCopyBuffer plus an atlasOffset repoint, geometry preserved — rather
 *     than DEMOTING them, which evicts and costs a refetch + J2C decode per mesh.
 *     OPENGIRL_ATLAS_RELOCATE=0 restores the demote behaviour byte-identically.
 *   - Repeats the window search for a wall-clock-budgeted number of rounds per
 *     pass, each excluding the windows earlier rounds claimed, so maxContig can
 *     structurally rise instead of one hole being opened per pass.
 *
 * Called from runMeshEvictionPolicy, which OpenGirl.hs gates behind
 * `frameCount mod 2 == 0` — so a "pass-call" is TWO render frames and this
 * pass's rate tracks FRAME RATE. Every cadence constant here is therefore in
 * wall-clock, not pass-calls (that mismatch was a measured unit bug; see
 * atlas_carve_cooldown_ms). Render thread only.
 *
 * Env (all opt-OUT or tuning; the feature ships ON):
 *   OPENGIRL_ATLAS_COMPACT=0             disable the pass entirely
 *   OPENGIRL_ATLAS_RELOCATE=0            demote instead of relocate (NEGCTL arm)
 *   OPENGIRL_ATLAS_CONSOLIDATE=0         failure-armed single-hole behaviour
 *   OPENGIRL_ATLAS_CARVE_COOLDOWN_MS     min wall-clock between carves (1000)
 *   OPENGIRL_ATLAS_CONSOLIDATE_MB        gauge threshold, MB (2x canary ~10.5)
 *   OPENGIRL_ATLAS_CONSOLIDATE_MS        per-pass round budget, ms (3)
 *   OPENGIRL_ATLAS_CONSOLIDATE_COST_KB   per-extra-round move budget, KB (1024)
 *   OPENGIRL_ATLAS_GAUGE_EVERY           gauge sample period, pass-calls (8)
 *   OPENGIRL_ATLAS_RELOC_TRIES           destination retries per block (16)
 *   OPENGIRL_ATLAS_RELOC_HOLD_MB         reject-hold budget per drain, MB (24) */
void mesh_cache_run_atlas_compaction_impl();

/* ROUND 5 [ATLAS-COMPACT] (2026-09-14). The render half of idle sparse-atlas
 * compaction: take the byte window the engine tick published for the emptiest
 * resident sparse chunk, enqueue relocations for the live mesh slots inside it, and
 * hand the pass back. Enqueue-only, PIN_RENDER, called once per frame from the tier
 * drain right after the demand-driven carve. Inert unless the engine tick has
 * published a window (it only does so when the box is idle and there is bound-but-
 * free atlas above the resident floor).
 *   OPENGIRL_ATLAS_COMPACT=0             opt-out (default ON)
 *   OPENGIRL_ATLAS_COMPACT_MB            bytes moved per pass, MB (8)
 *   OPENGIRL_ATLAS_COMPACT_INTERVAL      min frames between passes (30)
 *   OPENGIRL_ATLAS_RELOC_ORACLE=0        opt out of the move oracle (default ON)
 *   OPENGIRL_ATLAS_COMPACT_NEGCTL=1      corrupt one moved dword (oracle must catch)
 *   OPENGIRL_ATLAS_COMPACT_FORCE=1       diagnostic: drop the idle floor/pressure gates
 *                                        so the lane can run on a full 6 GB-box atlas */
void mesh_cache_run_atlas_idle_compaction_impl();

/* Engine init hook: caller (ResourceManager) reports the detected memory-
 * architecture path. Stored in this module's TU as a single global; consumed
 * by demote/promote to decide UMA vs discrete branch. Call exactly once at
 * engine boot, before any demote/promote can fire. Path values match
 * HostAtlasPath_t (0 = uninit, 1 = UMA_UNIFIED, 2 = DISCRETE_SEPARATE). */
void mesh_cache_set_warm_tier_path_impl(uint32_t path_value);

/* Test/diagnostic accessor for the path stored above. Returns 0 if not set. */
uint32_t mesh_cache_get_warm_tier_path_impl();

/* Test/diagnostic: pending-queue sizes (demote + promote). Useful for
 * cohort-harness telemetry assertions in S4. */
uint32_t mesh_cache_get_pending_demote_count_impl();
uint32_t mesh_cache_get_pending_promote_count_impl();

/* BUG-A4-001 Option 2: tier-transition completion generation counter.
 * Increments once per drain_pending_tier_transitions completion. Haskell-
 * side reads via FFI + xors into the visFP seed for O(1) draw-cache
 * invalidation when tier states change. */
uint64_t mesh_cache_get_tier_transition_completed_gen_impl();

/* L1-i1 REFEED-GEN (2026-07-10): mesh-inventory change generation. Bumped at every
 * mutation engine_refeed_meshes_own's walk observes (tier transitions into/out of HOT —
 * both the .store finalizes and the demote/promote REQUEST-time compare_exchange sites —
 * handle insert/erase, in-place vb/ib re-mint). The refeed early-outs when it is unchanged
 * across two walks. Acquire load; render thread reads once per cache-miss frame. */
uint64_t mesh_inventory_gen_impl();
/* REFEED-JOURNAL rung 11 (2026-09-09): drain the per-uuid inventory change journal written
 * beside every inventory-generation bump. Copies up to `cap` 16-byte uuids into `out`,
 * returns the count, sets *overflow=1 when the journal overflowed or an un-attributable
 * bump (no handle / unregistered / TP finalize-all) happened since the last drain -- the
 * consumer must then take the full walk. Resets the journal and the overflow flag. */
uint32_t mesh_inv_journal_drain_impl(uint8_t* out, uint32_t cap, uint32_t* overflow);
void     mesh_inv_journal_negctl_impl(uint32_t dropSite);
uint64_t mesh_inv_journal_pushes_impl();

/* L1-i1 REFEED-GEN ATTRIBUTION (2026-07-10): per-site bump totals for the mod-120
 * [REFEED-OWN] bumpBySite= line — the gen-storm source is MEASURED here, not guessed.
 * Copies min(site-count, maxOut) counters into out[] and returns the site count. The
 * index legend is the MeshInvGenSite enum in mesh_cache.cpp (currently 13 sites). */
uint32_t mesh_inv_gen_site_counts_impl(uint64_t* out, uint32_t maxOut);

/* BUMP-SITE NARROWING WITNESS (2026-07-30 bumpsite6 arc): per-site count of bumps the
 * walkability guard SUPPRESSED (transition provably invisible to the refeed walk —
 * handle never entered g_mesh_by_uuid). Same index legend as the counts getter above;
 * emitted as bumpSupp= on the mod-120 [REFEED-OWN] line so the fix's effect reads off
 * the same instrument that convicted the site. */
uint32_t mesh_inv_gen_suppressed_counts_impl(uint64_t* out, uint32_t maxOut);

/* DEMOTE-PICK PING-PONG GRACE WITNESS (2026-07-30): cumulative LRU-demote candidates
 * withheld because they were promoted back into HOT within
 * OPENGIRL_DEMOTE_PROMOTE_GRACE destroy-clock frames (default 240, 0 = OFF). Each is a
 * demote/promote round-trip — and its site-6 generation bump — that did not happen.
 * Emitted as pickGrace= on the same [REFEED-OWN] line. */
uint64_t mesh_demote_pick_grace_skips_impl();

/* Session-43 Phase 1b a2 PRIMARY telemetry: drain-delta histogram + FIF-boundary
 * signature. Buckets [0-2, 3-4, 5-8, 9+] frames; modal expected 0-2 == FIF-defer.
 * out_fif_boundary counts drain_delta == MESH_CACHE_FRAMES_IN_FLIGHT exactly —
 * captures 2-vs-3 cliff per AgentName main a2 findings + Phase 1a spec §2 row 4. */
void mesh_cache_get_drain_delta_stats_impl(uint64_t* out_b02,
                                           uint64_t* out_b34,
                                           uint64_t* out_b58,
                                           uint64_t* out_b9p,
                                           uint64_t* out_fif_boundary);

/* ---- Test/diagnostic hooks (used by Stage 2 unit tests) ---- */

uint32_t mesh_cache_get_destroy_queue_size();     /* pending count */
uint64_t mesh_cache_get_current_destroy_frame();  /* frame counter value */

#endif /* MESH_CACHE_H */
