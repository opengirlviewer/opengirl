// scene_draw_oracle.cpp — engine-owned-draw DRAW-RECORD sub-slice 1, ADDITIVE
// diagnostic oracle. See scene_draw_oracle.h for the full design rationale.
//
// Zero production-draw change: nothing in the draw path calls these symbols.
// They are reached ONLY from the Haskell DrawRecOracle module, ONLY when
// OPENGIRL_DRAWREC_ORACLE is set AND only on mod-31 forced-rebuild frames.
// With the flag off Haskell never calls any of these => zero added engine cost.
//
// Render-thread only: g_recs is filled during the draw emit and read back at the
// same frame's end, never concurrently (single render thread; NO forkIO, NO
// parallel build — that is a later phase).
#include "scene_draw_oracle.h"
#include "mesh_cache.h"   // MeshBuffersC_S, LODBuffersC_Internal, mesh_buffers_select_lod_impl
#include <vector>
#include <cmath>
#include <cstring>

// LOD level enum mirrored from the selector's pick branches.
enum DrawRecLodLevel : uint32_t {
    LOD_HIGH   = 0,
    LOD_MEDIUM = 1,
    LOD_LOW    = 2,
    LOD_LOWEST = 3,
};

// Derive WHICH LOD level mesh_buffers_select_lod_impl would pick for these
// inputs. This is a BIT-FOR-BIT mirror of the impl's band logic
// (mesh_cache.cpp:557-595) INCLUDING the absent-LOD fallback chain — so the
// level we report is exactly the level whose buffers the impl actually returns.
// The thresholds/constants are IDENTICAL (lodFactor=2.0, 0.24/0.06/0.03, the
// r=max(0.5,radius) clamp); single precision throughout; no double intermediates.
// Mirrors mesh_buffers_select_lod_impl, NOT evict_lod_for_distance:
// the reconcile selector (evict_stage_fold.h) also has a near floor and coarse cap.
static uint32_t select_lod_level(const MeshBuffersC_S* h, float distance, float radius) {
    if (!h) return LOD_HIGH;   // null short-circuit (caller records ic=0 anyway)
    const float lodFactor    = 2.0f;
    const float r            = (radius < 0.5f) ? 0.5f : radius;
    const float threshHigh   = r * lodFactor / 0.24f;
    const float threshMedium = r * lodFactor / 0.06f;
    const float threshLow    = r * lodFactor / 0.03f;

    if (distance < threshHigh) {
        return LOD_HIGH;
    } else if (distance < threshMedium) {
        if (h->medium_lod.present) return LOD_MEDIUM;
        else                       return LOD_HIGH;
    } else if (distance < threshLow) {
        if      (h->low_lod.present)    return LOD_LOW;
        else if (h->medium_lod.present) return LOD_MEDIUM;
        else                            return LOD_HIGH;
    } else {
        if      (h->lowest_lod.present) return LOD_LOWEST;
        else if (h->low_lod.present)    return LOD_LOW;
        else if (h->medium_lod.present) return LOD_MEDIUM;
        else                            return LOD_HIGH;
    }
}

// Run the UNCHANGED selector for (distance, radius) and return {level, indexCount}.
// level is derived by select_lod_level (the exact branch the impl took); ic comes
// from mesh_buffers_select_lod_impl itself (the ground-truth index count). The
// out-buffer handles are intentionally discarded — they recycle on evict->realloc
// and are NOT part of the EXACT-0 oracle.
static void eval_pick(const MeshBuffersC_S* h, float distance, float radius,
                      uint32_t& outLevel, uint32_t& outIndexCount) {
    if (!h) { outLevel = LOD_HIGH; outIndexCount = 0u; return; }
    BufferHandle_C vb = 0, ib = 0;
    uint32_t ic = 0;
    const MeshBuffersRange_C* ranges = nullptr;
    uint32_t rangeCount = 0;
    int32_t rc = mesh_buffers_select_lod_impl(h, distance, radius,
                                              &vb, &ib, &ic, &ranges, &rangeCount);
    if (rc != 0) { outLevel = LOD_HIGH; outIndexCount = 0u; return; }  // -1 == null handle
    outLevel = select_lod_level(h, distance, radius);
    outIndexCount = ic;
}

// File-static accumulator. Render-thread only; reset at gated frame start.
static std::vector<DrawRecOracleRec> g_recs;

extern "C" {

SCENE_API uint32_t scene_drawrec_oracle_sizeof_rec(void) {
    return (uint32_t)sizeof(DrawRecOracleRec);
}

SCENE_API void scene_drawrec_oracle_reset(void) {
    g_recs.clear();
}

SCENE_API void scene_drawrec_oracle_record(
    uint64_t key,
    const void* meshHandle,
    float hsEffDistance,
    float hsEffRadius,
    float scaleX, float scaleY, float scaleZ,
    float dist,
    uint32_t riggedDistanceLod)
{
    const MeshBuffersC_S* h = reinterpret_cast<const MeshBuffersC_S*>(meshHandle);

    DrawRecOracleRec rec;
    rec.key = key;

    // --- side (a): the Haskell pick. Selector with the EXACT (effDistance,
    //     effRadius) Haskell's selectLODBuffers passed (MeshCache.hs:247-251).
    //     This IS Haskell's pick by construction (same selector, same inputs). ---
    eval_pick(h, hsEffDistance, hsEffRadius, rec.lodHs, rec.icHs);

    // --- side (b): the engine reconstruction. Recompute (objRadius, effDistance,
    //     effRadius) from RAW per-object data exactly as MeshCache.hs would, then
    //     call the SAME selector. objRadius = sqrt(Sum scale^2)/2 — the object-
    //     scale diagonal/2 the selector clamps to max(0.5,r) internally (NOT the
    //     cull bounding-sphere radius). effDistance/effRadius reproduce
    //     MeshCache.hs:247-248 verbatim, branching on the riggedDistanceLod flag. ---
    const float objRadius = std::sqrt(scaleX*scaleX + scaleY*scaleY + scaleZ*scaleZ) / 2.0f;
    float effDistance, effRadius;
    if (riggedDistanceLod != 0u) {
        effDistance = dist;
        effRadius   = (objRadius < 0.5f) ? 0.5f : objRadius;   // max 0.5 objRadius
    } else {
        effDistance = 0.0f;
        effRadius   = 0.5f;
    }
    eval_pick(h, effDistance, effRadius, rec.lodEng, rec.icEng);

    g_recs.push_back(rec);
}

SCENE_API uint32_t scene_drawrec_oracle_count(void) {
    return (uint32_t)g_recs.size();
}

SCENE_API uint32_t scene_drawrec_oracle_get(DrawRecOracleRec* out, uint32_t maxOut) {
    uint32_t n = (uint32_t)g_recs.size();
    if (out && maxOut > 0) {
        uint32_t cnt = (n < maxOut) ? n : maxOut;
        std::memcpy(out, g_recs.data(), (size_t)cnt * sizeof(DrawRecOracleRec));
    }
    return n;
}

// ---------------------------------------------------------------------------
// DRAW-RECORD sub-slice 2 — PRODUCTION engine-driven LOD pick (OPENGIRL_EOD_DRAWREC).
// See scene_draw_oracle.h for the full contract. This reuses the SAME input
// reconstruction the oracle's side-(b) proved bit-identical to Haskell, then runs
// the SAME UNCHANGED mesh_buffers_select_lod_impl and returns its FULL output (vb,
// ib, indexCount, AND the borrowed submesh ranges) — not just {level, ic} like the
// oracle's eval_pick. Render-thread only; no allocation, no state.
// ---------------------------------------------------------------------------

SCENE_API uint32_t scene_select_object_lod_sizeof_out(void) {
    return (uint32_t)sizeof(DrawRecLodOut);
}

SCENE_API void scene_select_object_lod(
    const void* meshHandle,
    float scaleX, float scaleY, float scaleZ,
    float dist,
    uint32_t riggedDistanceLod,
    DrawRecLodOut* out,
    const void** outRanges)
{
    // Defensive: never deref null out-params (the Haskell caller always passes
    // valid alloca'd storage, but a hard contract here keeps a future caller safe).
    if (outRanges) *outRanges = nullptr;
    if (out) { out->vertexBuffer = 0; out->indexBuffer = 0; out->indexCount = 0; out->rangeCount = 0; }

    const MeshBuffersC_S* h = reinterpret_cast<const MeshBuffersC_S*>(meshHandle);
    if (!h) return;   // dead/absent handle -> {0,0,0,0}/nullptr (MeshCache.hs:239 parity)

    // Input reconstruction — IDENTICAL to scene_drawrec_oracle_record side (b)
    // (which the sub-slice-1 oracle proved bit-exact to MeshCache.hs across 67k+
    // records). objRadius = sqrt(Sum scale^2)/2; effDistance/effRadius branch on
    // the riggedDistanceLod flag exactly like MeshCache.hs:247-248.
    const float objRadius = std::sqrt(scaleX*scaleX + scaleY*scaleY + scaleZ*scaleZ) / 2.0f;
    float effDistance, effRadius;
    if (riggedDistanceLod != 0u) {
        effDistance = dist;
        effRadius   = (objRadius < 0.5f) ? 0.5f : objRadius;   // max 0.5 objRadius
    } else {
        effDistance = 0.0f;
        effRadius   = 0.5f;
    }

    // Run the SAME selector the flag-OFF path runs, and return its FULL output.
    BufferHandle_C vb = 0, ib = 0;
    uint32_t ic = 0;
    const MeshBuffersRange_C* ranges = nullptr;
    uint32_t rangeCount = 0;
    int32_t rc = mesh_buffers_select_lod_impl(h, effDistance, effRadius,
                                              &vb, &ib, &ic, &ranges, &rangeCount);
    if (rc != 0) return;   // -1 == null handle (already guarded; defensive)

    if (out) {
        out->vertexBuffer = (uint64_t)vb;
        out->indexBuffer  = (uint64_t)ib;
        out->indexCount   = ic;
        out->rangeCount   = rangeCount;
    }
    // Borrow the engine-owned ranges array (valid while h is retained), exactly
    // like mesh_buffers_select_lod's out_ranges. Haskell peekArray's it unchanged.
    if (outRanges) *outRanges = (rangeCount == 0) ? nullptr : reinterpret_cast<const void*>(ranges);
}

} // extern "C"
