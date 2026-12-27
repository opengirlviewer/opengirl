/* mesh_simplify.h — R7.2 "no-fidelity-loss" decimator (topology- AND integral-preserving).
 *
 * WHY THIS EXISTS. The R7.1 grid weld is a DENSITY RESAMPLER: it elects one representative per
 * grid cell, remaps indices, then DROPS degenerate and over-stretched triangles without
 * re-triangulating. On a closed input a drop is a hole. Measured on analytic primitives with
 * exact ground truth (_DC_TOPOLOGY_INTEGRAL_VERDICT_2026-09-18.md): a unit sphere at the shipped
 * 8 % band kept 6.5 % of its surface area, with chi 2 -> 16 and 77 boundary edges. Topology and
 * area are incidental to that operator; no threshold or fraction can repair it.
 *
 * yeuph's BINDING bar (2026-09-18, voice): "topology preserving and integral preserving at that
 * given pixel range ... I'm not going to accept loss of fidelity."
 *
 * THE GUARANTEES THIS OPERATOR MAKES, and why each is structural rather than hoped for:
 *
 *   G1 TOPOLOGY. Only collapses satisfying the LINK CONDITION are taken (N(u) cap N(v) is exactly
 *      the set of vertices opposite the shared faces), AND only edges with exactly two incident
 *      faces (interior manifold edges) are considered at all. The link condition makes the
 *      collapse a homotopy equivalence, so chi = V - E + F is INVARIANT; restricting to interior
 *      edges means a boundary edge is never touched, so an input boundary is preserved exactly
 *      and a closed input stays closed. No triangle is ever dropped without the collapse that
 *      removed it, so holes cannot be manufactured. Violations are REJECTED, never repaired.
 *
 *   G2 INTEGRAL. (a) Every candidate collapse is checked against a LOCAL AREA BOUND: the area of
 *      the incident patch may not change by more than `areaSlack` (relative). (b) The collapse
 *      POSITION is chosen by a cost that includes an explicit area-deviation term, so the operator
 *      actively PREFERS area-neutral collapses instead of merely rejecting the bad ones. This is
 *      what makes the area integral an objective rather than a side effect.
 *
 *   G3 NO INVERSION / NO DEGENERACY. Every surviving incident triangle must keep a non-degenerate
 *      normal that has not flipped. A collapse that would degenerate a triangle is not taken --
 *      which is precisely the case the weld answered with a hole.
 *
 *   G4 NO SPIKES. A surviving incident triangle may not stretch an edge past `spikeK` x the
 *      corresponding pre-collapse edge, so a thin feature cannot be smeared into a sliver.
 *
 * SCOPE / HONEST LIMITS. This is quadric-error simplification (Garland-Heckbert) with hard guards
 * and an area term, not a remesher. It cannot always reach an arbitrary target: legs stop when no
 * collapse can pass the guards, and the caller gets however far it legally got. Exact area
 * equality is also not attainable in general (a coarse polyhedron inscribed in a sphere has less
 * area than the sphere), so the contract is a BOUNDED ratio, reported honestly via the stats, that
 * the caller gates on -- not a promise of 1.000.
 */
#pragma once

#include "renderer_types.h"

#include <cstdint>
#include <vector>

/* [QEM SEQUENCE API 2026-09-22] for the collapse-ordered prefix LADDER (memory/_OPUS55_RESIDENCY_DESIGN_2026-09-22.md
 * sections 0, 1, 8; engine/mesh_ladder.* builds on it). ONE delete-only collapse sequence with PHASED guards: the
 * operator runs phase 0's guards until no collapse is legal (or its cap binds), then relaxes to phase 1's, and so
 * on. Every prefix of the sequence is a valid mesh, so every tier's levels are prefixes of the same order.
 * A phase overrides only these fields of SimplifyParams; everything else (area, spike, link, seams, boundary
 * planes, verbatim / half-edge, uvSlide) stays as the caller set it. */
struct SimplifyPhase {
    bool   allowBoundaryEdgeCollapse = false;
    double skinL1Max    = 0.2;
    double normalCosMin = 0.0;
    double flipCosMin   = 0.3;
    double normalTol    = 0.0;   /* admission only (a phased run has no pixel ceiling unless maxErrWorld is set) */
    double maxErrWorld  = 0.0;   /* optional cap for this phase (metres-equivalent key); 0 = none */
};
/* One committed collapse. Delete-only (survivorVerbatim): `removed` is dropped and its faces are re-pointed at
 * `survivor`, which keeps its source record; so the index list of ANY prefix is the source list with every
 * removed index replaced by its survivor chain and degenerate triangles dropped. The *Max fields are RUNNING
 * maxima up to and including this step, hence monotone along the sequence (a prefix's error = its last step's). */
struct SimplifyStep {
    int32_t  removed  = -1;      /* source index */
    int32_t  survivor = -1;      /* source index */
    uint8_t  phase    = 0;
    uint32_t trisAfter = 0;      /* live triangles after this step */
    float    key       = 0.0f;   /* this step's own priority key (metres-equivalent) */
    float    geoMax    = 0.0f;   /* max distance from a survivor to its cluster's ORIGINAL planes (m) */
    float    slideMax  = 0.0f;   /* max texture slide (m) */
    float    normalMax = 0.0f;   /* max interpolated-normal chord |n - n'| */
    float    skinL1Max = 0.0f;   /* max cluster-exact skin-weight L1 */
    /* EXECUTED rest deviation (m): every original vertex of every cluster whose fan this step changed is
     * re-projected (point-to-triangle) onto that cluster's current fan; max over the sequence so far. It is an
     * UPPER bound on each original vertex's distance to the band surface (a fan is a subset of the surface). */
    float    execRestMax = 0.0f;
    /* POSED bound (m) = execRestMax + skinL1Max * bindRadius: a vertex skinned with weights w' instead of w moves by
     * at most (L1/2) * max_{j,k} |M_j x - M_k x|, and that span is taken as <= 2 * bindRadius (the lever to a
     * joint pivot within one bind radius of the mesh centre, any articulation). Conservative; the gate's posed
     * rows measure the real value. */
    float    posedMax = 0.0f;
    /* [QEM A5 part 2] 1 = the NEXT step is this step's seam twin: the pair is atomic, never cut a level between. */
    uint8_t  pairNext = 0;
};

/* Tunables. All are read once per call; defaults are the conservative, fidelity-first values. */
struct SimplifyParams {
    /* Relative local-area change permitted for a single collapse (patch-level guard, G2a). */
    float  areaSlack = 0.25f;
    /* Weight of the patch-level area-deviation term in the position cost. */
    double areaWeight = 0.02;
    /* GLOBAL area tolerance (G2b): the running surface area may not leave the INPUT area by more
     * than this relative amount. This is yeuph's integral criterion in enforceable form -- it is a
     * hard constraint, so when it binds, the operator stops rather than silently losing area. */
    double areaTol = 0.01;
    /* Barrier weight for the global area error: geometric error is minimised freely until the
     * error reaches areaBarrierStart * areaTol, after which this term dominates and forces
     * area-restoring collapses to be preferred. This is what makes the integral an OBJECTIVE. */
    double areaBarrierWeight = 1.0e3;
    double areaBarrierStart  = 0.8;
    /* Max stretch factor allowed for a surviving edge (G4). */
    float  spikeK = 3.0f;
    /* Refuse to collapse an edge whose longest incident edge is below this, so we do not
     * chew through numerically-degenerate slivers. */
    double minEdgeLen = 1e-9;
    /* [DEDUP 2026-09-21 (dC)] HALF-EDGE / SUBSET COLLAPSES. When true, the merged vertex must take one of
     * the two ENDPOINT positions instead of the quadric minimiser: the candidate list drops the Q-optimal
     * and midpoint positions and keeps only s.pos[u] / s.pos[v], so the error cost still picks the cheaper
     * endpoint. This is what lets a decimated band be a SUBSET of the source vertex set, which is the
     * precondition for DEDUP (one shared vertex set + remapped index lists instead of a second vertex set).
     * The trade it prices: an endpoint position cannot beat the minimiser on quadric error, so at matched
     * fidelity the constrained cut needs MORE vertices. Default false = today's behaviour exactly. */
    bool   halfEdgeOnly = false;
    /* [C2 2026-09-22 (dC)] SURVIVOR VERBATIM. When true a collapse does NOT blend the two
     * endpoints: the survivor keeps its OWN full source record (position, normal, UV, joint
     * weights) and the other vertex is simply removed. This is the (d2) producer -- it makes
     * the band's emitted vertex set an EXACT subset of the source vertex set, which is the
     * precondition for the C2 remap (band indices addressing the shared slot rather than a
     * separate band vertex buffer).
     *
     * THE TRADE, STATED WHERE THE FLAG IS DEFINED: `mergeAttrs` blends joint weights BECAUSE
     * verbatim caused the measured cross-joint tear. A skinning deformation is not a silhouette
     * error, so an ERRPX silhouette gate reads CLEAN EITHER WAY -- this changes what a distant
     * band SKINS, not how it LOOKS. Priced and signed off as (d2); see
     * memory/_DC_ITEM1_D2_PRICING_FINAL_2026-09-22.md.
     *
     * [2026-09-22, Opus dedup lane] DELETE-ONLY MEANS ENDPOINT-ONLY, AND THE CHOSEN ENDPOINT'S INDEX
     * SURVIVES. The first cut of this flag kept u's record but still let the cost pick the Q-optimal
     * or midpoint position, so the flip/area/spike guards and the error ceiling were evaluated at a
     * point the emitted mesh never takes. Now: with survivorVerbatim the candidate list is the two
     * endpoints only (as halfEdgeOnly), and when the cost picks v's position the collapse is committed
     * as u -> v (v survives, with its own record). Every guard and the ceiling are therefore evaluated
     * on exactly the geometry that is emitted, and the output index for a survivor is its SOURCE index.
     *
     * Setting this flag IMPLIES halfEdgeOnly inside the operator (endpointOnly = halfEdgeOnly ||
     * survivorVerbatim), so no construction site can build the incoherent variant again (review F2/A3).
     * Default false in this struct; the engine's band builder sets it from dedupVerbatimEnabled()
     * (OPENGIRL_DEDUP_VERBATIM=1, opt-in until the owner's tier ruling). */
    bool   survivorVerbatim = false;
    /* G1 boundary rule (default OFF): a vertex lying on an open boundary is NEVER removed, so an
     * existing boundary is preserved EXACTLY -- no new holes, no shortened seams.
     *
     * *** THIS FLAG IS UNSOUND AND IS RETAINED ONLY AS A NEGATIVE CONTROL. *** It was added as "the
     * only way past the reduction ceiling, a bounded fidelity trade". MEASURED ON 26 REAL AVATARS, IT
     * IS NOT A BOUNDED TRADE -- IT BREAKS TOPOLOGY: chi came out 421 vs 417 on one, and 2099 vs 348 on
     * another, with 24 of 26 rows failing the topology check. Absorbing a rim vertex through an
     * interior edge merges or pinches boundary loops, and chi counts those loops. The premise was also
     * wrong: with this flag on the binding counter simply MOVED to `rejectedNonManifold` (6368), because
     * a rim vertex's incident edges are mostly rim EDGES (one face) and this flag does nothing for
     * those. USE allowBoundaryEdgeCollapse INSTEAD -- it moves the rim the same way but removes exactly
     * one face per collapse, so chi is invariant and the checker confirms it. Default OFF. */
    bool allowBoundaryVertexRemoval = false;

    /* G1 boundary-EDGE rule (default OFF): allow collapsing an edge with exactly ONE incident face,
     * i.e. an edge of an open boundary loop. THIS IS THE ACTUAL REDUCTION UNLOCK, and the G1 split is
     * what identified it as such: with the boundary-VERTEX rule alone relaxed, the binding counter
     * simply MOVED to `rejectedNonManifold` (357,955) -- because a boundary vertex's incident edges are
     * mostly boundary EDGES (one face), so relaxing the vertex rule cannot help them. By contrast the
     * LINK CONDITION rejects only ~1,000 attempts out of ~800,000: it was never the constraint.
     *
     * WHY THIS IS TOPOLOGY-PRESERVING AND NOT A HOLE. A boundary-edge collapse shortens ONE boundary
     * loop by one vertex and one edge and removes exactly ONE triangle, so chi = V - E + F is
     * INVARIANT (dV - dE + dF = -1 + 2 - 1 = 0) and no hole is manufactured -- unlike the R7.1 weld,
     * which dropped triangles without re-triangulating. It is taken only when:
     *   (1) both endpoints are SIMPLE boundary vertices (exactly two incident boundary edges each), so
     *       no second boundary loop can arrive and pinch;
     *   (2) the shared face is not a dangling flap -- its other two edges are interior -- so exactly
     *       one face is removed and no rim edge is left dangling;
     *   (3) the EXTENDED LINK CONDITION holds: u and v share no neighbour other than the single
     *       opposite vertex of the shared face. This SUBSUMES "the two outbound boundary neighbours
     *       are distinct and not adjacent to the opposite endpoint" -- either violation is itself a
     *       shared neighbour, so it is caught by the same test.
     * The rim therefore MOVES (bounded by the same area, flip and spike guards as every other
     * collapse) while the surface remains a manifold of the same chi and the same number of boundary
     * loops. Default OFF; gate on the reported counters. */
    bool allowBoundaryEdgeCollapse = false;

    /* GEOMETRIC ERROR CEILING (owner redirect 2026-09-19). The stop rule was a triangle QUOTA: simplify
     * until `targetFrac` of the input triangles remain. That answers "have we removed enough", never
     * "would removing this start to SHOW". yeuph's ask is the second question -- "the decimator is smart
     * enough that it's maintaining the curves that are seen on screen" -- so this adds a ceiling on the
     * collapse error itself.
     *
     * Units are WORLD METRES. [QEM OPERATOR 2026-09-22, review A1/A7] THE ERROR IS THE MAXIMUM, AGAINST THE
     * ORIGINAL SURFACE: every vertex carries the list of ORIGINAL planes its cluster has absorbed (a survivor
     * inherits the victim's list), and a collapse's error is the largest distance from the merged position
     * to any of those planes. It used to be sqrt(eval/trace) of a quadric REBUILT from the current faces --
     * an area-weighted RMS against the already-simplified surface, so each step was judged against the
     * previous step and the total drift grew as k x the ceiling. The heap is ordered by this same error and
     * the band stops when the heap MINIMUM passes the ceiling, so a cut at a smaller ceiling is an exact
     * PREFIX of the collapse sequence at a larger one (the property a progressive-mesh record needs).
     *
     * <= 0 disables the ceiling and leaves the previous behaviour exactly, so both arms run from one
     * binary. The guards (G1 link + manifold + pinched, G2 area, G3 flip, G4 spike) are untouched: they
     * are the part that measured zero topology failures on 1,648 real avatars, and this changes the
     * BUDGET, not the safety. */
    double maxErrWorld = 0.0;

    /* Heap reseed per accepted collapse (default ON -- this is the state yeuph validated live).
     *
     * HISTORY, because this switch is the difference between a real ceiling and a false one.
     * ac321070 removed the reseed as "pure waste" (2.38x faster, "no quality loss"). It was NOT waste:
     * on real avatars the link condition refuses most edges, so a collapse can CREATE edges whose only
     * chance to be collapsed later is to be pushed onto the heap. 2d0e38a1 reverted it after yeuph
     * reported "like half the frame rate" on the deployed build, measuring ~1.5x denser bands.
     * d319a593 THEN SILENTLY RE-REMOVED IT while publishing the "THE 8% TARGET IS UNREACHABLE" trade
     * curve -- its message discusses its option set at length and never mentions the removal. Every
     * kept-fraction in that commit (62.7 / 52.8 / 44.2 %) and in the commits after it was therefore
     * measured on a build carrying the regression that had just been reverted for halving the frame
     * rate. The "8 % is unreachable" verdict is NOT established; it has to be re-measured here, with the
     * reseed restored and the rim rule available, before any option set is put to yeuph. */
    bool reseed = true;

    /* [QEM A4 2026-09-22] SKIN-WEIGHT COMPATIBILITY, CLUSTER-EXACT. A collapse is taken only if EVERY original
     * vertex in the two merging clusters, skinned with the survivor's joint weights, differs from its own
     * weights by at most this L1 distance (sum over the union of joints of |w_a - w_b|, range 0..2).
     * WHY CLUSTER-EXACT, not endpoints: the survivor's weights are applied to every vertex it has absorbed, so
     * an endpoint-only test lets the drift compound down a chain of absorptions -- the A1 mistake again, in
     * skin space. WHAT IT BOUNDS: a vertex skinned with w' instead of w moves by at most
     * (L1/2) * max_{j,k} |M_j x - M_k x| in any pose -- the posed-tear bound the rest-pose gate cannot see.
     * Review A4: nothing constrained collapses across skin weights, and the (d2) verbatim producer puts back
     * exactly the weights that caused the recorded cross-joint tear. < 0 disables (not a shipping value). */
    double skinL1Max = 0.2;

    /* [QEM A5 2026-09-22] BOUNDARY CONSTRAINT PLANES. Every open-boundary edge adds a plane that CONTAINS the
     * edge and is PERPENDICULAR to its face (Garland-Heckbert's boundary constraint). It enters the vertex plane
     * lists, so the MAX error of a rim collapse includes how far the rim moves sideways in the surface -- a
     * rim vertex sliding in its tangent plane used to cost exactly 0, so no ceiling could stop it (review A5).
     * It also enters the area-weighted quadric with weight 10 x |edge|^2, pulling the Q-optimal point onto the
     * rim. Matters only when a rim can move at all (allowBoundaryEdgeCollapse). */
    bool boundaryPlanes = true;
    /* [QEM FOLD 2026-09-22] FOLD PLANES (default ON, needs boundaryPlanes): an interior edge whose two faces' unit
     * normals have dot < foldCos (a near-180-degree fold: the rim of a zero-thickness double-sided shell) gets the
     * same perpendicular constraint planes as a boundary edge, because its face planes are nearly coplanar and
     * cannot price moving the fold (property suite: a 59 mm corner cut certified at 0.5 mm). -0.5 = folds sharper
     * than 120 degrees between the normals; ordinary creases up to that are priced by their own face planes. */
    bool   foldPlanes = true;
    double foldCos    = -0.5;
    /* [QEM A5] SEAMS ARE LOCKED. A boundary vertex that has a POSITION-COINCIDENT twin (another vertex within
     * 1 micron: a UV / normal seam or a submesh junction -- the decoder merges submeshes without welding) is
     * never removed or moved: a rim collapse touching one is refused. Each side of a seam is a separate boundary
     * loop to the link and pinch tests, so collapsing them independently opens hairline cracks along the seam.
     * Locking is the conservative form of "wedge-aware" collapse (collapsing both sides together is the
     * follow-up). Interior collapses never touch boundary vertices, so with the rim rule off seams were already
     * exact; this closes the rim-rule path. */
    bool lockSeams = true;
    /* [QEM A5 wedge-aware, part 1 -- 2026-09-22] BOUNDARY-SURVIVOR COLLAPSES (default ON). The boundary rule used
     * to refuse EVERY interior edge touching a boundary vertex, so the ring of interior vertices next to every
     * hem, opening and seam could never be decimated (the largest rejection counter: ~0.8 M per 200 TestVenue meshes;
     * seam vertices alone are ~27 % of the vertices). An interior edge with exactly one boundary endpoint is now
     * legal when that boundary endpoint SURVIVES AT ITS OWN POSITION -- it is the only candidate, and it keeps its
     * own attributes (t = 0) -- so every boundary, seam and twin wedge stays exact and nothing can crack. The
     * link condition and the post-check are unchanged. Removing a boundary vertex is still refused (see
     * allowBoundaryVertexRemoval). Part 2 (collapsing ALONG a seam, both wedges together) is not built yet. */
    bool boundarySurvivorCollapse = true;
    /* [QEM A5 wedge-aware, part 2 -- 2026-09-22] SEAM-PAIR COLLAPSES (default ON; needs lockSeams). A rim edge (a,b)
     * whose endpoints are both seam vertices with exactly one position-coincident twin each (a', b') collapses
     * TOGETHER with the twin edge (a',b') on the other chart: endpoint-only, the SAME endpoint surviving on both
     * sides, so the two survivors stay coincident and nothing cracks; attributes stay per chart. The twin side is
     * validated in full (rim rules, link, disjoint stars, guards with this side's area change included, attribute
     * error, skin, normal) before EITHER side commits; the pair's error is the max of both. Seam edges are legal
     * this way even when allowBoundaryEdgeCollapse is off: moving both sides together changes the surface, not a
     * visible boundary. In the step record the first half carries pairNext = 1 (never cut a level between them). */
    bool seamPairCollapse = true;

    /* [QEM A10 2026-09-22] CLUSTER NORMAL GUARD. A collapse is taken only if EVERY original vertex in the two
     * merging clusters has a normal within acos(normalCosMin) of the survivor's emitted normal (the shading
     * normal it will now be lit with). The default 0.0 refuses any opposed pair -- the fold case mergeAttrs
     * used to count (normalMergeOpposed) and blend anyway, and the verbatim producer copied across. Tiers
     * tighten it: Lambert shading changes by up to |n - n'| ~ the angle, so it is a direct shading-pop bound.
     * Input normals shorter than 1e-6 carry no direction and are skipped. <= -1 disables. */
    double normalCosMin = 0.0;
    /* [QEM A11 2026-09-22] FLIP BOUND. A surviving face may rotate by at most acos(flipCosMin). It was
     * dot(nOld, nNew) <= 0, i.e. anything under 90 degrees passed -- an 89-degree turn of a surviving face is a
     * near-fold and a shading pop. 0.3 (72.5 degrees) is the chosen default: inside the conventional 0.2..0.5
     * range, tight enough to refuse near-folds, loose enough not to bind ordinary collapses on curved regions
     * (measured: see the result memo's rejection counts at 0 / 0.3 / 0.5). */
    double flipCosMin = 0.3;

    /* [QEM ATTR 2026-09-22] ATTRIBUTE-AWARE ERROR (gate v2 finding: at the switch distances the band differs from
     * HIGH on 88-100 % of its footprint because the INTERPOLATED NORMAL AND UV change, even at 0.006 px geometric
     * p90 -- a geometric budget alone cannot certify "no visible difference").
     * Every original face carries the affine interpolant of its UV and vertex normal (appearance-preserving
     * quadrics, Garland-Heckbert 1998 / Hoppe 1999), and a collapse is priced at the MAXIMUM over its clusters'
     * faces of:
     *   uvSlide  (default ON): |uv_emitted - UV_f(p)| * (metres per UV unit on f) = the TEXTURE SLIDE in metres.
     *            It joins the geometric error inside the same metre-valued key, so the pixel ceiling bounds it
     *            too (it shrinks with distance exactly like geometry). UV-degenerate faces use a cap scale.
     *   normalTol (> 0 enables): the chord |n_emitted - N_f(p)| of the interpolated normal. Shading error does
     *            not shrink with distance, so it has its own tolerance; with a ceiling G it enters the key as
     *            (G / normalTol) * chord, so key <= G <=> every channel is within tolerance and the heap stays one
     *            order (the prefix property covers attributes). Without a ceiling it is an admission test. */
    bool   uvSlide   = true;
    double normalTol = 0.0;

    /* [QEM SEQUENCE API] phases (see SimplifyPhase): phases[0] applies from the start, phases[k] once phase k-1 has
     * no legal collapse left. nullptr / 0 = the fields above, one phase. recordSteps (optional): every committed
     * collapse is appended in order (also computes the executed deviation, which costs a point-to-triangle pass
     * over the changed fans per step -- off unless recording). */
    const SimplifyPhase*       phases   = nullptr;
    uint32_t                   nPhases  = 0;
    std::vector<SimplifyStep>* recordSteps = nullptr;

    /* [SEAMS TOGETHER, lane-UPLOAD 2026-12-22] both OFF: the viewer's own meshes go through the operator above, to the bit as before.
     * seamsTogether hands the mesh to another operator (mesh_simplify_seams.h has its rule and all its cases): the points on both sides
     * of a seam are one point for it, so the low levels of an uploaded model can really be low. It reads maxErrWorld, flipCosMin,
     * uvSlide, foldPlanes and foldCos of the fields above. It refuses a mesh with joint weights, and it knows neither phases, nor
     * recordSteps, nor survivorVerbatim (it returns 0).
     * seamJunctionsMove: also a point where three seams meet, or where one ends, may go. Without it such points stay where they are. */
    bool seamsTogether     = false;
    bool seamJunctionsMove = false;
};

struct SimplifyStats {
    uint64_t collapsesAccepted = 0;
    uint64_t rejectedLink       = 0;   /* G1 (whole rule, kept for continuity) */
    /* G1 SPLIT -- these two have OPPOSITE implications and were being conflated:
     *   rejectedBoundaryRule  = refused because an endpoint is a BOUNDARY vertex. Fixable by unfreezing
     *                           (welding attribute-identical seams, or relaxing the rule).
     *   rejectedNonManifold   = refused because the edge is not a 2-faced interior edge.
     *   rejectedLinkCondition = refused by the LINK CONDITION itself: u and v share a neighbour beyond the
     *                           two opposite vertices. This one is INTRINSIC to the surface, not a policy
     *                           choice, and no amount of unfreezing or relaxation removes it. */
    uint64_t rejectedBoundaryRule  = 0;
    uint64_t rejectedNonManifold   = 0;
    uint64_t rejectedLinkCondition = 0;
    /* G1 boundary-EDGE split. Only reachable once allowBoundaryEdgeCollapse is ON; with the flags off
     * these stay 0 and the rejections above are attributed exactly as before, so the earlier numbers
     * remain directly comparable. */
    uint64_t rejectedBoundaryEdgeRule  = 0;  /* boundary edge, but allowBoundaryEdgeCollapse is OFF */
    uint64_t rejectedBoundaryEdgePinch = 0;  /* endpoint is not a SIMPLE boundary vertex (2 bnd edges) */
    uint64_t rejectedBoundaryEdgeFlap  = 0;  /* shared face is a dangling flap: (u,w) or (v,w) is a rim */
    /* G1 PINCHED-VERTEX rule. A pinched vertex is two or more face fans meeting at one vertex: every
     * EDGE-based test passes on it, so it reads as manifold, but its LINK IS TWO CYCLES and the link
     * condition is only sufficient when the link is one cycle. This is the measured cause of the
     * `chi 3344 vs in 3346, nm 0 vs 0` breach -- a chi move on an input that reports no non-manifold
     * EDGES at all. Refusing these edges is what makes chi invariant STRUCTURALLY rather than by luck. */
    uint64_t rejectedPinched          = 0;
    /* Pinched-vertex census of the INPUT and of the OUTPUT. The gate requires the output not to
     * increase it, so a pinched input cannot be made worse (and chi is still gated normally on inputs
     * that have none, which is the strict contract). */
    uint64_t pinchedVertsIn           = 0;
    uint64_t pinchedVertsOut          = 0;
    /* Boundary-edge collapses actually TAKEN. The boundary-edge count of the output is exactly
     * inBnd - this, which is how the end-of-run invariant check knows a boundary SHRINK is legal
     * rather than a violation. */
    uint64_t acceptedBoundaryEdge      = 0;
    uint64_t rejectedFlip       = 0;   /* G3 */
    uint64_t rejectedArea       = 0;   /* G2a patch-level area bound */
    uint64_t rejectedGlobalArea = 0;   /* G2b global area tolerance (the integral guarantee) */
    uint64_t rejectedSpike      = 0;   /* G4 */
    /* Error-ceiling census (see SimplifyParams::maxErrWorld). stoppedOnError counts meshes that stopped
     * because the next available collapse was already past the ceiling; maxErrAccepted is the largest
     * error that was actually taken, i.e. the achieved accuracy, and is the number to compare against
     * the budget when deciding whether the ceiling or the guards were what bound the run. */
    uint64_t stoppedOnError     = 0;
    double   maxErrAccepted     = 0.0;
    /* ---- R7.2 SKINNING-SAFETY WITNESSES (added round 40) -------------------------------------
     * The crowd/synth weld it replaces advertises "no new joint reference is ever introduced" and
     * protects the Word16 joint/palette lane with that. mergeAttrs BLENDS instead of copying, so the
     * equivalent property has to be WITNESSED here rather than argued. All four are pure counters on
     * the existing merge path: they read the influence sets that were already in registers and add no
     * branch that can change a collapse decision.
     *   jointAlienRefs   -- output slots with weight>0 that appear in NEITHER endpoint's input set.
     *                       BY CONSTRUCTION THIS MUST STAY 0; any non-zero value is a real bug that
     *                       would grow the referenced-slot set and could worsen joint overflow.
     *   jointUnionMax    -- largest number of DISTINCT joint slots seen in one union (<= 8 by the
     *                       ji[8]/jw[8] bound; the output keeps at most 4).
     *   jointUnionGt4    -- unions where >4 distinct slots were present, i.e. the top-4 truncation
     *                       actually fired. Non-zero is expected and is NOT a defect: the DROPPED
     *                       influences are the weakest, and the kept weights are renormalised to 1.
     *   jointWeightSumBad-- merges whose output weights do not sum to 1 within 1e-3. The weld's stated
     *                       guarantee is that artist weights are already clamp+normalised; this checks
     *                       the operator preserves that rather than replacing one defect with another. */
    uint64_t jointAlienRefs    = 0;
    uint64_t jointUnionMax     = 0;
    uint64_t jointUnionGt4     = 0;
    uint64_t jointWeightSumBad = 0;
    /* ---- R93q NORMAL-MERGE WITNESSES ----------------------------------------------------------
     * mergeAttrs averages the two endpoint normals, then normalises. Two endpoints on a fold, on a
     * thin shell, or on the "unrelated sheets welded together" population the decoder itself
     * describes (mesh_decode.cpp:2122-2129) can be (near-)ANTIPARALLEL, and the average of two
     * opposing unit vectors is a zero or near-zero vector.
     *   normalMergeDegenerate  -- the average was too short to normalise (|sum| < 1e-20). nrm3()
     *                             returns WITHOUT touching its argument, so before R93q a literal
     *                             (0,0,0) reached the vertex buffer and the GPU turned it into NaN
     *                             via normalize(0). R93q keeps the SURVIVOR's normal instead and
     *                             counts the substitution here. This one is a FIX.
     *   tangentMergeDegenerate -- the same hole on the tangent lane (nrm3 touches only [0..2]; [3] is
     *                             the handedness sign and is carried through). Also a FIX.
     *   normalMergeOpposed     -- the two endpoint normals had a NEGATIVE dot product, i.e. the merge
     *                             crossed a fold. PURE INSTRUMENTATION: it reads registers that were
     *                             already loaded, changes no collapse decision and no output byte.
     *                             It prices the NEAR-antiparallel population, which still normalises
     *                             but to a numerically arbitrary direction -- so the merged normal's
     *                             sign is arbitrary. That is a mechanism for a fully reversed normal
     *                             (chord 2.00) at fixed raster state. Widen the guard only with this
     *                             number in hand.
     * All three are 0 on any mesh that never merges across a fold. */
    uint64_t normalMergeDegenerate  = 0;
    uint64_t normalMergeOpposed     = 0;
    uint64_t tangentMergeDegenerate = 0;
    /* Set only under OPENGIRL_SIMPLIFY_VERIFY=1, or by the end-of-run invariant check. A non-zero
     * value means the topology guarantee was VIOLATED and the output must not be used. */
    uint64_t topologyViolation  = 0;
    uint64_t rejectedShortEdge  = 0;
    uint64_t targetTris         = 0;
    uint64_t trisIn             = 0;
    uint64_t trisOut            = 0;
    double   areaIn             = 0.0;
    double   areaOut            = 0.0;
    bool     stoppedOnTarget    = false;
    /* [DEDUP C2 producer, 2026-09-22 (Opus dedup lane)] DELETE-ONLY census, survivorVerbatim runs only.
     *   verbatimCollapses  -- collapses committed on the delete-only path.
     *   verbatimKeptU/V    -- which endpoint the cost chose. keptV > 0 proves the survivor-swap path
     *                         (the chosen endpoint is v, so v's INDEX survives) is exercised, not dead.
     *   verbatimRecordMismatch -- post-condition: every source record must be byte-identical to its
     *                         input after the run (delete-only never writes a record). Must be 0; a
     *                         non-zero value means the output is not identity space and is refused.
     *   identityOut        -- 1 when the output was emitted in identity index space (source indices). */
    uint64_t verbatimCollapses      = 0;
    uint64_t verbatimKeptU          = 0;
    uint64_t verbatimKeptV          = 0;
    uint64_t verbatimRecordMismatch = 0;
    uint32_t identityOut            = 0;
    /* [QEM OPERATOR 2026-09-22, Opus 5.5] heap + error-bookkeeping census (review A1/A7).
     *   rejectedCeiling    -- pops whose fresh error was over maxErrWorld (pushed back at the fresh error),
     *                         plus 1 for the terminating pop when the heap MINIMUM passed the ceiling.
     *   recostPushBack     -- stale entries whose fresh error had grown and were re-queued at it (lazy re-cost).
     *   supersededDropped  -- entries dropped because an endpoint survived a later collapse; the reseed
     *                         had already queued a fresh entry for that edge.
     *   rejectedSkin / rejectedNormalFold / rejectedSeam -- reserved for the A4 / A10 / A5 guards. */
    uint64_t rejectedCeiling        = 0;
    uint64_t recostPushBack         = 0;
    uint64_t supersededDropped      = 0;
    uint64_t rejectedSkin           = 0;
    uint64_t rejectedNormalFold     = 0;
    uint64_t rejectedSeam           = 0;
    /* [QEM A4] the largest cluster-exact skin L1 actually accepted (0 on unskinned input). */
    double   skinL1MaxAccepted      = 0.0;
    /* [QEM A5] input census: boundary constraint planes added, and boundary vertices locked as seam vertices. */
    uint64_t boundaryPlanesIn       = 0;
    uint64_t seamVertsIn            = 0;
    /* [QEM ATTR 2026-09-22] the band's CERTIFIED per-channel errors, i.e. the running maxima over the committed
     * collapses of: pure plane distance (m), texture slide (m), normal chord |n - n'| (unitless). maxErrAccepted
     * is the combined key (metres-equivalent) the ceiling was enforced on. A per-mesh certified switch distance
     * is a function of these (geometry and slide scale as 1/distance in px; the normal chord does not). */
    double   maxGeoErrAccepted      = 0.0;
    double   maxUvSlideAccepted     = 0.0;
    double   maxNormalErrAccepted   = 0.0;
    uint64_t rejectedAttr           = 0;   /* no ceiling + normalTol: every candidate over the normal tolerance */
    /* [QEM A5 part 2] seam-pair collapses committed (each = 2 steps), and pairs refused because the twin side
     * failed a check (no twin, non-disjoint stars, rim rules, guards, attributes). */
    uint64_t seamPairs              = 0;
    uint64_t seamPairRefused        = 0;
    /* [QEM NON-FINITE] referenced input vertices with a non-finite float; > 0 = the call REFUSED (returned 0). */
    uint64_t nonFiniteInput         = 0;
    /* [QEM FOLD] perpendicular constraint planes added on fold edges (also counted in boundaryPlanesIn). */
    uint64_t foldPlanesIn           = 0;
    /* [QEM POSED 2026-09-22] the POSED certificate, priced like geometry (property suite P7: the old one compared
     * each member with the SURVIVOR's weights, so a collapse along a limb across a hard joint seam read skin L1 = 0
     * while the covering face interpolated the other joint -- 0.45 m posed error certified at ~1 um).
     * For every original member m of every cluster whose covering fan a collapse changes (u, v and the ring), at its
     * closest point q on that fan (barycentrics b_i over the face's records): with W = sum b_i w_i the INTERPOLATED
     * weights and a pose of rigid joint transforms,
     *   |posed band(q) - posed m| <= |q - p_m| + (L1(w_m, W) / 2) * span + sum_i b_i L1(w_i, W) |p_i - q|
     * where span = max_{j,k} |M_j q - M_k q| is taken as <= 2 * bindRadius (joint pivots within one bind radius of
     * the mesh centre; the same pose model as the old bound). posedErrAccepted = the running max of that bound;
     * skinL1MaxAccepted now also carries its skin part in L1 units (so restM + skinL1MaxAccepted * bindRadius is a
     * true posed certificate); rejectedSkinInterp / rejectedPosed count the new guard's refusals. */
    double   posedErrAccepted       = 0.0;
    uint64_t rejectedSkinInterp     = 0;
    uint64_t rejectedPosed          = 0;
    uint32_t cancelled              = 0;   /* [BUDGET] 1 = stopped early on simplify_set_cancel's predicate: discard */
    /* [SEAMS TOGETHER] only with SimplifyParams::seamsTogether: refusedWorn = 1: the mesh hangs on joints, nothing was done; the
     * places of the input, and how many of them the strict rule holds (three seams, the end of one, a seam at a rim). */
    uint32_t refusedWorn            = 0;
    uint64_t placesIn               = 0;
    uint64_t placesHeldIn           = 0;
};

/* Simplify to a TARGET TRIANGLE count (or as close as the guards legally allow).
 * Submesh ranges are rebuilt in original order, preserving submesh grouping and order.
 * Returns the surviving vertex count, or 0 on a no-op / refusal (caller keeps HIGH). */
uint32_t simplify_qem_to_tri_target(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    uint32_t                             targetTris,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    const SimplifyParams&                params = SimplifyParams());

/* Convenience: target by FRACTION of input vertices, matching the ladder's `frac` semantics
 * (the R7.1 weld's outVerts.size()/inVerts.size()). Triangle target is derived from the input's
 * own triangle/vertex ratio so the two operators are asked for comparable density. */
uint32_t simplify_qem_to_vert_frac(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    float                                targetFrac,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    const SimplifyParams&                params = SimplifyParams());

/* Stats from the most recent call on this thread. */
const SimplifyStats& simplify_last_stats();
/* [BUDGET lane M 10-06] cooperative cancel for long runs (the in-session ladder builder must stop within a frame when the
 * viewer becomes visible): a THREAD-LOCAL predicate polled every 256 collapse-loop iterations and every 1024 edges of each
 * heap seed (review D1); true = stop now, and simplify_last_stats().cancelled = 1 (the caller discards the sequence). A
 * cancelled run returns 0 with no output and skips the post-condition; simplify_qem_sequence then returns 0 steps.
 * nullptr (the default) = never cancel. */
void simplify_set_cancel(bool (*pred)());
/* [BUDGET] poll the same thread-local predicate from other long loops of the same build (the cost-curve pass). */
bool simplify_cancel_poll();

/* [QEM SEQUENCE API 2026-09-22] the full DELETE-ONLY collapse sequence for the prefix ladder: survivorVerbatim is
 * forced on (endpoint-only; the survivor keeps its source record and index), there is no triangle target (it runs
 * until no phase has a legal collapse, or a phase cap binds), and every committed collapse is appended to `steps`
 * in order (see SimplifyStep). `base` supplies every non-phased field and, with base.phases / nPhases, the phases.
 * Returns steps.size(). Check simplify_last_stats().topologyViolation == 0 before using the sequence. */
uint32_t simplify_qem_sequence(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    const SimplifyParams&                base,
    std::vector<SimplifyStep>&           steps);
