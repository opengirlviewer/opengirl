/* mesh_decimate.h — R7.1 generated-LOD decimator (v1 grid-weld vertex clustering).
 *
 * Off-render-thread CPU decimation of a rigged skinned mesh. Each output vertex is
 * ONE surviving source vertex with its jointIndices[4]/jointWeights[4] copied as a
 * unit (dominant-endpoint, never averaged) — the FAIL-LOUD rule from the design:
 * decimated verts keep verts/weights 1:1 so the defaultBoneWeight fallthrough
 * (mesh_decode.cpp:738/744) can never fire silently.
 *
 * v1 = per-mesh uniform-grid weld. The upgrade (QEM collapse-to-endpoint) is
 * keyed separately by the decimator-version term in the disk-cache key.
 */

#pragma once

#include "renderer_types.h"  // SkinnedPBRVertex (84B)
#include <cstdint>
#include <vector>

/* Grid-weld the vertex set and remap the index buffer, REBUILDING the per-submesh
 * ranges so the output keeps the same submesh structure.
 *
 * inVerts / inIdx : the merged rigged mesh (object-local pos already BSM-baked).
 * rangeStarts/Counts : submesh index ranges (start_index, index_count) into inIdx;
 *                      pass nullptr rangeCount=0 for "one whole-mesh range".
 * cellSize        : object-local cell edge; a smaller cell keeps more verts.
 * outVerts        : the surviving representatives (verbatim copies).
 * outIdx          : the remapped index buffer; degenerate triangles (any two
 *                   corners landing in one cell) are DROPPED.
 * outRangeStarts/Counts : the rebuilt ranges (same count as the input ranges).
 *
 * Returns the number of surviving vertices, or 0 when the weld is a no-op
 * (fewer than 3 input verts, or every triangle collapses — the caller must then
 * keep HIGH). */
uint32_t decimate_grid_weld(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    float                                cellSize,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts);

/* Convenience: the object-local cell edge that produces roughly `targetFrac` of the
 * input vertices surviving, from the vertex bounding box. targetFrac is clamped to
 * (0, 1). Used to map a band (8% = 0.08) to a concrete grid without hand-tuning. */
float decimate_cell_size_for_frac(
    const std::vector<SkinnedPBRVertex>& verts,
    float                                targetFrac);

/* Decimate to a TARGET surviving fraction, iterating the cell size so the result
 * lands close to targetFrac even for non-uniform (clustered) meshes — the bbox
 * heuristic alone under-shoots (large meshes land 2-4% for an 8% target). Up to 3
 * iterations; each re-run shrinks the cell by cbrt(actual/target) when over-reduced.
 * Returns the surviving vertex count, or 0 on a no-op. */
uint32_t decimate_grid_weld_to_frac(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    float                                targetFrac,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts);

/* GPU-path compaction: build the decimated mesh from a representative map.
 * repOf[vert] = ORIGINAL index of the vertex that represents vert's cell (the
 * GPU grid-weld elects the lowest index via atomicMin, matching the CPU's
 * first-vertex-in-cell rule). Mirrors decimate_grid_weld's index remap + range
 * rebuild WITHOUT the grid-weld itself. Returns the surviving vertex count, or 0
 * on a no-op (fewer than 3 survivors / every triangle collapses).
 *
 * [DEDUP C2 2026-09-22 (dC)] TWO INDEX SPACES. At or below 65535 input vertices the
 * output is in IDENTITY space: compactOf is the identity map, so every emitted index is
 * an ORIGINAL vertex index and outVerts is a verbatim copy of the WHOLE input -- the draw
 * then serves the band out of the main slot's vertex buffer and the band owns no vertex
 * buffer of its own. Above 65535 the identity space cannot exist (the band IB is u16), so
 * this falls back to the COMPACTION described above and the band keeps its own vertex
 * buffer. Which space came back is DECIDED BY MEASURING outVerts against the main slot's
 * vertex array (dedupBandOwnsVb, mesh_decode.cpp), never by the caller assuming.
 *
 * [2026-09-22, review F3] IDENTITY SPACE IS OPT-IN PER CALL (`identitySpace`, default false). It was
 * unconditional since 1ab16563, which silently changed the DEFAULT build (weld-fallback bands owned no
 * VB and were exposed to the main-slot LOD swap, review F1). makeBand passes the SAME switch as the QEM
 * producer (dedupVerbatimEnabled); every other caller keeps the pre-C2 compaction byte-for-byte. */
uint32_t decimate_compact_from_rep(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const uint32_t*                      repOf,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    bool                                 identitySpace = false);

/* R7.1 feature gate: default-ON, opt-OUT OPENGIRL_GENLOD=0. Read once (cached).
 * 2026-09-17: this on/off toggle now drives the GPU decimator (the GPU path is the
 * shipped default); the CPU grid-weld behind it is deprecated.
 * Gates BOTH the band registration (mesh_decode) and the θ-keyed selection
 * (draw_builder), so the A/B is one switch. */
bool r71_genlod_enabled();

/* RUNTIME override (2026-09-17): the Advanced Graphics "mesh decimator" checkbox
 * flips this live (no restart). Defaults ON so the decimator ships enabled; the
 * env gate in r71_genlod_enabled() still wins for a bench opt-out. */
void r71_genlod_set_runtime(bool on);

/* RENDER-RESOLUTION-AWARE theta* (2026-09-17, owner): the sub-pixel fidelity
 * threshold is an ANGLE, so it must scale with the RENDER resolution (the
 * graphics-panel setting, not the desktop). r71_genlod_set_render_height is fed by
 * the swapchain (init/recreate) with the actual render height; r71_genlod_theta_star
 * returns base * (1080/height) so 4K halves the angle and keeps the same sub-pixel
 * quality. Live-updates on a resolution change. */
void  r71_genlod_set_render_height(uint32_t h);
uint32_t r71_genlod_render_height();   /* [R3] the render target height the ladder draw scales dCert by */
float r71_genlod_theta_star();

/* RUNTIME theta BASE (2026-09-18, owner): the Advanced Graphics "Decimator quality" preset
 * writes this live via renderer_set_genlod_theta, so the quality/speed trade-off can be
 * tuned BY EYE with a few discrete settings and no restart. theta* stays
 * base * (1080/height) -- the base is the only thing that moves.
 *
 * The base ships at 0.125f and is seeded from OPENGIRL_GENLOD_THETA exactly as the one-shot
 * static it replaces was, so with no preset applied the effective threshold is IDENTICAL to
 * before (0.125f is an exact binary fraction, and it is multiplied by the same expression).
 *
 * When OPENGIRL_GENLOD_THETA is set and valid it also PINS the base: the setter is then a
 * no-op, because the env gate must keep winning for the bench legs -- the viewer pushes its
 * saved preset during startup, right after renderer_init, and that must not overwrite the
 * threshold a leg selected.
 *
 * Non-positive input is ignored: theta* must stay positive. */
void  r71_genlod_set_theta_base(float v);
float r71_genlod_get_theta_base();

/* R7.1 band target fraction (2026-09-17). Surviving-vertex fraction the generated band is
 * built to; default 0.08f, env override OPENGIRL_GENLOD_FRAC. Exists to answer "is a gentler
 * band clean at the aggressive threshold?" before committing to a multi-tier pyramid. */
float r71_genlod_band_frac();

/* RUNTIME-MUTABLE BAND LADDER PARAMETERS (2026-09-18). The three below are now settable at runtime so the
 * Advanced Graphics panel can move the band boundaries without a restart. Each setter is a NO-OP while its
 * env gate is set (the env must keep winning for bench legs).
 *
 * WHAT IS HONEST TO CALL LIVE: the THRESHOLDS (theta2 here, theta* via r71_genlod_set_theta_base) are pure
 * selection and apply live through the walk fold. The FRACTIONS are baked into the band's bytes at
 * mesh-create time, so a fraction change only affects meshes welded afterwards and needs a re-mint trigger
 * (not built) before a slider can be described as live.
 *
 * r71_genlod_set_band2_frac accepts an explicit 0.0f -- that IS the "tier 2 off" sentinel, so a
 * (0.01, 1.0] clamp would make tier 2 impossible to switch off. */
void r71_genlod_set_band_frac(float v);
void r71_genlod_set_band2_frac(float v);
void r71_genlod_set_theta2(float v);

/* R7.1 TIER 2 (2026-09-17, the "near tier"). Surviving-vertex fraction of the SECOND,
 * GENTLER band, env override OPENGIRL_GENLOD_FRAC2, accepted only in (0.01, 1.0].
 * Returns 0.0f when the env is unset or invalid, and 0.0f is the DEFINITION of "tier 2 is
 * off": nothing is packed, low_lod is never filled, and the θ ladder stays single-band.
 * Read once (cached). */
float r71_genlod_band2_frac();

/* R7.1 tier-2 theta (2026-09-17; RESOLUTION-AWARE since 2026-09-18): the NEAR-tier threshold, env
 * override OPENGIRL_GENLOD_THETA2, base default 0.25f. Contract: theta2 > r71_genlod_theta_star() or
 * tier 2 stands down (a "gentler band selected closer than the aggressive one" configuration is
 * nonsense and must not be trusted).
 *
 * IT IS RENDER-HEIGHT SCALED NOW, exactly like theta*, because it is the same kind of quantity -- an
 * angle threshold. It used to be deliberately unscaled, which made the band2 window widen with
 * resolution (at renderHeight=1681 the 32% band covered 6.96-21.6 m instead of 6.96-13.9 m), so a
 * 1080p measurement did not describe what a higher-resolution viewer actually ran. Both scale by the
 * same factor, so the contract above is preserved at every resolution. The setter sets the BASE. */
float r71_genlod_theta2();

/* [QEM A6, 2026-09-22] the UNSCALED base of theta2 (the render-height-free value r71_genlod_theta2() scales),
 * for the decode worker's per-band error budget: band2 is drawn out to 1.25 * theta2, so its world budget must
 * be derived from theta2, not from the band1 base (review A6: band2 was budgeted at band1's theta, 2x over). */
float r71_genlod_get_theta2_base();

/* [QEM A2, 2026-09-22] THE BAND'S DRAWN RADIUS -- ONE function, used by all three consumers that must agree:
 *   draw selection  (draw_builder: theta = r71_genlod_drawn_radius() / dist, both the walk fold and skBuildSlot)
 *   decode budget   (mesh_decode: the ERRPX world ceiling is derived at d_min = radius / (1.25 * theta_band))
 *   fidelity gate   (mesh_build_*_for_gate return it as *outRadius, so the gate projects at the same d_min)
 * Review A2: the decode budget and the gate used the band input's own bind-space radius (median 0.073 m on the
 * committed rows) while draw selection used max(0.87 * primScale, 3.0) for attachments and 0.87 * primScale for
 * animesh -- so the budget was ~41x too tight for worn meshes and could be too LOOSE for small-root animesh.
 *
 * It is deliberately MESH-INDEPENDENT (3.0 m = draw_builder's ATTACHMENT_MIN_RADIUS = AVATAR_RADIUS, the value
 * every worn mesh already selects with). A band's on-screen error is  E * ppm(dist)  and the band is drawn only
 * at dist >= radius / (1.25 * theta), so ANY radius gives a correct pixel bound as long as the budget and the
 * selection use the SAME one; a constant keeps every mesh of an avatar switching together under the per-avatar
 * latch, and it removes the prim-scale input that made animesh unsafe. A per-mesh radius (select by the mesh's
 * own angular size) is the alternative; it needs a per-mesh latch and is superseded by per-distance prefix cuts. */
float r71_genlod_drawn_radius();

/* [QEM TIERS 2026-09-22, owner rulings 09-21 19:11, 09-22 16:51 / 17:13 / 18:27] THE DECIMATOR TIER.
 *   OFF         no band is built or drawn (r71_genlod_enabled() is false). The only literal 0 px.
 *   FAITHFUL    DEFAULT. "No visible difference": owner definition (18:27) = a per-mesh certified switch
 *               distance at the perceptual threshold (dE2000 < 1), certified by the gate lane's image arm.
 *               Here: error-only stop (no triangle quota) at a sub-pixel geometric + texture-slide ceiling, a
 *               tight normal tolerance (shading does not shrink with distance), rim rule OFF (every open
 *               boundary and seam exact), tight skin and flip guards. The ceiling values are the proxy the
 *               operator enforces; they are set so the image arm certifies, and tightened if it does not.
 *   LOSSY       "under ~1 % visual loss": error-only at ~1 px, looser normal tolerance, rim rule ON (priced by
 *               the boundary planes, seams locked).
 *   AGGRESSIVE  the quota ladder (band fractions 8 % / 32 %) with an error CAP, rim ON, loosest guards.
 * The pixel ceilings are errors at the band's nearest drawn distance (r71_genlod_drawn_radius() /
 * (1.25 * theta_band)), enforced as the operator's max over plane distance and texture slide.
 * OPENGIRL_DECIMATOR_TIER = off | faithful | lossy | aggressive (or 0..3; "lossless" is accepted as FAITHFUL)
 * PINS the tier (bench / opt-out: OPENGIRL_DECIMATOR_TIER=off). r71_genlod_set_tier is the runtime path
 * (graphics panel; the owner's VRAM-size starting tier) and is a no-op while the env pins.
 * OPENGIRL_GENLOD_ERRPX still overrides the tier's pixel ceiling for a bench leg. */
enum R71DecimatorTier : int { R71_TIER_OFF = 0, R71_TIER_FAITHFUL = 1, R71_TIER_LOSSY = 2, R71_TIER_AGGRESSIVE = 3 };
struct R71TierParams {
    float  errPx;          /* ceiling, px at the band's nearest drawn distance (geometry + texture slide) */
    bool   quota;          /* true: also stop at the band fraction (AGGRESSIVE); false: error-only */
    bool   rimBand1;       /* boundary-edge (rim) collapse allowed on band1 (band2 never) */
    double skinL1Max;      /* SimplifyParams::skinL1Max */
    double normalCosMin;   /* SimplifyParams::normalCosMin (the cluster fold guard) */
    double flipCosMin;     /* SimplifyParams::flipCosMin */
    double normalTol;      /* SimplifyParams::normalTol (interpolated-normal chord; 0 = channel off) */
};
int           r71_genlod_tier();
void          r71_genlod_set_tier(int tier);
R71TierParams r71_genlod_tier_params(int tier);
const char*   r71_genlod_tier_name(int tier);

/* R7.1 JOINT-AWARE GRID WELD (2026-09-17): opt-IN, DEFAULT OFF, env
 * OPENGIRL_GENLOD_JOINTWELD (read once, cached; enabled ONLY for the exact string "1").
 *
 * WHY: the grid-weld quantizes verts into spatial cells and collapses each cell to ONE
 * representative, copying that representative's jointIndices[4]/jointWeights[4] VERBATIM.
 * Vertices belonging to DIFFERENT JOINTS therefore get merged and then follow only the
 * representative's bones, so the span between merged vertices TEARS OPEN when a limb bends.
 * That matches the owner's artifact exactly: pose- and view-angle-dependent (perfect from
 * one angle, hollow and jagged after she turns), identical on the CPU and GPU welders,
 * visible at the shipped default threshold, worst on long limbs with large joint motion --
 * and the band is welded ONCE PER MESH IN THE REST POSE, so the cell decision has no
 * knowledge of how the merged vertices move.
 *
 * WHAT IT DOES: cellKey() gains a 10-bit dominant-joint signature (the JOINT INDEX of the
 * largest jointWeights[k], lowest k on ties, 0 when all four weights are zero) and drops
 * from 20 to 18 bits of position per axis:
 *     (sig << 54) | (x << 36) | (y << 18) | z,  x/y/z clamped to 0x3FFFF,
 *                                                sig masked to 0x3FF.
 * 18 bits per axis at ~5 cm cells still spans ~13 km, so it is safe. The key stays EXACT
 * (pure bit-packing => injective), so no hash collisions are introduced.
 *
 * GPU PARITY IS LOST IN THIS MODE: engine/shaders/grid_weld.comp is position-only (the host
 * uploads a compacted vec4 array; the shader has no joint data), so the GPU weld cannot
 * build the joint-aware key. mesh_decode.cpp therefore skips the GPU submit and forces the
 * CPU decimate_grid_weld_to_frac() fallback whenever this gate is on. No shader or GPU-path
 * file is modified by this change.
 *
 * TO MAKE THE GPU PATH JOINT-AWARE LATER: upload a per-vertex joint-signature array as an
 * EXTRA STORAGE BUFFER (a 5th binding alongside Verts/RepTable/Remap), have the host
 * compute the signature with the same dominant-joint rule, and fold that sig into
 * cellKey() in grid_weld.comp with the IDENTICAL 18/10-bit layout above -- so the two keys
 * match again and both welders elect the same representatives. Until then the CPU key and
 * the GPU key are NOT interchangeable while joint-aware mode is on.
 *
 * Default OFF => no behavioural change whatsoever: the shipped branch and the produced
 * uint64 keys are byte-identical when the env is unset. */
bool r71_genlod_jointweld();

/* Dominant-joint signature used by the joint-aware cell key: the JOINT INDEX of the largest of
 * the 4 jointWeights (lowest influence slot on ties, 0 when all four weights are zero), masked to
 * the 10 bits the key reserves. EXPORTED rather than duplicated because grid_weld.comp now folds
 * the SAME quantity into its key -- a second copy of this rule is exactly how the CPU and GPU keys
 * diverged once already. */
uint32_t r71_genlod_dominant_joint_sig(const SkinnedPBRVertex& v);

/* OPENGIRL_GENLOD_FORCECPU=1 (default OFF): abandon the GPU weld and weld on the CPU even though the
 * GPU weld is joint-aware now. Kept so the two welders can still be compared against each other. */
bool r71_genlod_force_cpu_weld();
