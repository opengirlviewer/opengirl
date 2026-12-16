/* qd_operator.h -- (b1) item 1: lane-QD's L1 collapse operator in the engine (kOpVersion 6).
 * [lane-OP 2026-10-17, Envy build ruling lanes/lane-OP_HYB3_BUILD_RULING_2026-10-17.md 77a8a00a]
 *
 * A TRANSLITERATION of our qd.cpp b699ddac `struct Simp` + `buildLadder` + `levelContentHash` on the QD_LEVER=1 path
 * (spec memory/_QD_L1_OPERATOR_SPEC_2026-10-15.md 65c61934), not a re-derivation: half-edge quadric collapse (plane +
 * normal / UV attribute quadrics per wedge), canonical wedges, exact-bit position weld, coincident-layer representatives
 * (lever bit 1), MANIFOLD / SLIDE / LOCK kinds, border + seam penalty planes, skin FORBID, wedge cap 4, flip and link
 * checks, lazy heap with the (cost, vertex id) total order. Every lever-2/4/8 branch, FREE, NEW wedges, the region lock,
 * the NEG / trace hooks and the rdtsc counters are dead on that path and are not ported.
 *
 * GATE 6a: tris + floor + chash per (mesh, level) == REF_L1_v3 (qd built with the engine's decimator flags; lanes/
 * lane-QD_FMA_RULING_2026-10-17.md 309e70e4). This TU is compiled with -ffp-contract=off (CMakeLists, the decimator TUs):
 * FMA would move ladders per CPU. Do NOT add -ffast-math. Any change to its output needs a kOpVersion bump.
 *
 * Threading / pin class: FREE. Pure CPU over caller-owned inputs, no globals; safe on any number of threads. */
#pragma once

#include <cstdint>
#include <vector>

namespace qd_operator {

/* One mesh as the operator sees it = qd's Mesh: per WEDGE pos[3] nrm[3] uv[2] (float), sj[4] (uint8, 255 = none) and sw[4]
 * (float); per triangle 3 wedge ids + its SL face. Wedges in SL asset order, faces concatenated (the CLM / engine order). */
struct Mesh {
    const float*   pos = nullptr;
    const float*   nrm = nullptr;
    const float*   uv  = nullptr;
    const uint8_t* sj  = nullptr;   /* may be null when !skin */
    const float*   sw  = nullptr;   /* may be null when !skin */
    int            nWedges = 0;
    bool           skin = false;
    const int*     tri = nullptr;   /* 3 per triangle */
    const int*     tface = nullptr;
    int            nTris = 0;
};

struct Params {
    double lambdaN = 0.01;   /* metres-equivalent per unit normal error (world); divided by mx */
    double kBorder = 16.0;   /* border penalty plane weight x |e|^2 */
    double kSeam = 16.0;     /* seam penalty plane weight x |e|^2 */
    double skinL1 = 0.3;     /* FORBID if L1(weights) > this, or the argmax joints differ */
    double uvW = 1.0;        /* UV attribute weight multiplier */
};

/* One emitted level: target = floor(frac * T + 0.5) source triangles (T = nTris, degenerates included); tris = the alive
 * triangles when it was snapshotted; floor = the operator stopped before the target (snapshotted at the final state).
 * idx = 3 canonical ORIGINAL wedge ids per alive triangle, in original triangle order; face = its SL face. */
struct Level {
    double frac = 1.0;
    int target = 0, tris = 0;
    bool floor = false;
    std::vector<int> idx, face;
};

struct Stats { int W = 0, NW = 0, nt0 = 0, mani = 0, slide = 0, lock = 0, collapses = 0, pops = 0, invalid = 0, blocked = 0, dirtyPops = 0,
                cancelled = 0; };

/* qd's buildLadder: one level per frac (in the order given), stable-sorted by target descending, then one collapse run.
 * [ON1 A2] cancel: polled every 256 heap pops of the collapse run; on true, Stats::cancelled = 1 and it returns at once, WITHOUT
 * the trailing (floor) snapshots: `out` is then partial and the caller discards it (mesh_ladder: BUILD_CANCELLED). nullptr and a
 * never-true predicate are byte-identical to the uncancelled run (the poll has no other effect). */
void build_ladder(const Mesh& m, double mx, const double* fracs, int nFracs, std::vector<Level>& out,
                  const Params& p = Params(), Stats* st = nullptr, bool (*cancel)() = nullptr);

/* qd's levelContentHash (spec s6): order-independent wrap-around sum over the level's triangles. */
uint64_t level_content_hash(const Level& lv);

}  // namespace qd_operator
