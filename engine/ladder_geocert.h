/* ladder_geocert.h -- (b1) HYB3 item 3b: the FINE geo certificate behind ladder_hyb::Hooks::geo.
 * [lane-QD 2026-10-17, written by lane-QD's Opus helper; desk proof geo3b\qd_geo.cpp (FULL / FAST / THRESH) + 6c harness geocert6c.cpp]
 *
 * Per mesh: ctx_create(Grid, Thresholds, Params) welds HIGH (float position bits), builds the source BVH, the boundary set, the
 * flip context and flipBase. Per level, on request: geo_hook(ctx, level, &Geo) = qd's certify() FINE certificate
 *   epsFine = max(V1, directedFine(level -> HIGH), directedFine(HIGH -> level))   (exact skip of shared welded triangles)
 *   flips   = level faces whose orientation flips against HIGH (qd faceFlipsPos, memoised; T4 filter, exact)
 *   flipBase = the same count over HIGH itself;  cracks = open level edges not on HIGH's boundary
 * without the mirror directed() / epsRest (the decider never reads them). Verdict per (band b, tier t), ladder_hyb's rule:
 *   epsFine <= kBar[t].tauPx * pxMesh[b]  &&  flips <= flipBase  &&  cracks == 0.
 *
 * MODES
 *   EXACT : Geo bit-identical to qd certify(C, SL, true, R, mxBand) -> (epsFine, flips, C.flipBase, cracks) (6c: exactSame).
 *   THRESH: VERDICT-exact for every threshold X in the set { kBar[t].tauPx * pxMesh[b] : t in tierMask, b in bandMask }:
 *           (1) cracks != 0, or flips > flipBase (counted with an early exit) -> epsFine = +inf, nothing sampled;
 *           (2) a V1 vertex / lattice sample is skipped when its term provably <= max(running max, Xmin);
 *           (3) a component whose running max exceeds Xmax aborts (epsFine = that max > Xmax: every verdict fails).
 *           Geo.epsFine is then NOT qd's epsFine: it is a value with the same verdict at every X in the set (<= qd's, or
 *           +inf / > Xmax on a fail); Geo.flips is exact unless (1) stopped it at flipBase + 1. Use the Geo ONLY against the
 *           threshold set it was made for (a MEDIUM-only caller may pass tierMask = 2; then only MEDIUM verdicts are valid).
 *           Caveat (shared with qd itself): qd's box-pruned nearest triangle can differ by ~1 ulp with its seed; a verdict can
 *           only differ if epsFine sits within ~1 ulp of a threshold (6c: 0 on every smoke level).
 * pxMesh is an INPUT (Envy 10-17 screen-size bands): statics pxMesh[b] = diag / px_b[b], px_b = {224, 112, 56, 28}; rigged =
 * kBandM[b] / 935.3 (mx 1). For bit parity with qd's rows pass px_qd(mxBand) / rho_qd(mxBand) (qd's expressions).
 *
 * Threading: FREE class (pure CPU on caller-owned arrays). ONE thread per Ctx at a time (the flip memo is mutable); any number
 * of Ctx in parallel. The Grid's arrays must outlive the Ctx. No engine / GPU state.
 * Floating point: build with -ffp-contract=off (no FMA contraction) and no -ffast-math, like every engine binary (Envy ruling).
 * The distance kernels are this file's OWN copies (fr_min.h aa38ff7a / cert_mirror.h 425820f1 / qd.cpp b699ddac): engine
 * fidelity_raster.h's ptTriDist2 lacks the [lane-QD 10-15] collinear-triangle guard, so do NOT swap them for it. */
#pragma once

#include "ladder_hyb.h"

#include <cstddef>
#include <cstdint>

static_assert(ladder_hyb::kInterfaceVersion == 2, "ladder_geocert: built against ladder_hyb.h interface version 2");

namespace ladder_geocert {

constexpr double kPxPerM = 935.3;        /* qd: 1080 / (2 tan 30 deg) px per metre at 1 m */
constexpr double kFineRhoPx = 0.25;      /* FINE lattice target: covering radius <= 0.25 px at the finest band */
constexpr size_t kFineCap = 1000000;     /* lattice points per direction (rho grows until it fits) */
constexpr int    kFineNsub = 32;         /* max subdivisions per triangle edge */

/* the threshold set THRESH must stay verdict-exact on */
struct Thresholds {
    double  pxMesh[ladder_hyb::kBands] = {};   /* = MeshRows::pxMesh: mesh units per pixel at band b */
    uint8_t tierMask = 7;                      /* bit t = tier t (F 1, M 2, A 4) */
    uint8_t bandMask = 15;                     /* bit b = band b */
};
enum Mode : uint8_t { EXACT = 0, THRESH = 1 };
struct Params {
    double rhoMesh = 0.0;   /* FINE lattice target in mesh units (qd: rho_qd(mxBand) = 0.25 x pxMesh[0]); <= 0 -> epsFine = +inf */
    Mode   mode = THRESH;
    /* the A2 cooperative-cancel predicate (lane-OP's convention, engine/ladder_cancel.h; nullptr = never), polled once per ~4096
     * units of work (weld / BVH / edge items, one lattice or V1 nearest query = 16, one flip evaluation = 64; the std::sort calls
     * are polled at their boundaries). Once true the Ctx is CANCELLED for good: a cancel inside ctx_create still returns the
     * (cancelled) Ctx, not nullptr (nullptr = invalid input); geo_hook returns false with *out untouched; ctx_cancelled() = true;
     * the predicate is not called again. A cancelled Ctx must not outlive its build. With nullptr or a never-true predicate every
     * Geo is byte-identical. */
    bool (*cancel)() = nullptr;
};
/* qd's exact expressions (bit parity with qd's rows): pxMesh[b] = kBandM[b] / (kPxPerM * mxBand); rho = kFineRhoPx * kBandM[0] /
 * (kPxPerM * mxBand); statics: mxBand = kBandM[0] * px_b0 / (kPxPerM * diag), rigged: mxBand = the list mx (1). */
void   px_qd(double mxBand, double pxMesh[ladder_hyb::kBands]);
double rho_qd(double mxBand);

struct Stats {
    double   msBuild = 0, msGeo = 0;
    uint32_t calls = 0, fails = 0;
    uint32_t stop[6] = {};      /* THRESH: 0 sampled to the end, 1 cracks, 2 flips, 3 V1 > Xmax, 4 level->HIGH > Xmax, 5 HIGH->level */
    uint64_t flipEvals = 0, flipFallbacks = 0;
    uint32_t cancels = 0;       /* 1 once the A2 cancel predicate tripped (sticky) */
};

struct Ctx;
/* nullptr on invalid input (index out of range, no source triangle): the caller's geo then FAILS (the mesh stays finer). */
Ctx* ctx_create(const ladder_hyb::Grid& g, const Thresholds& th, const Params& p);
void ctx_destroy(Ctx* c);
/* ladder_hyb::Hooks::geo: ctx = a Ctx*. false = level out of range / an index out of range / ctx null (a geo FAIL), or cancelled
 * (ctx_cancelled() tells them apart; a cancelled false is never a verdict). */
bool geo_hook(void* ctx, int level, ladder_hyb::Geo* out);
const Stats& ctx_stats(const Ctx* c);
bool ctx_cancelled(const Ctx* c);
/* the scheduler's geo rule (ladder_hyb.h), for tests and logs */
inline bool geo_pass(const ladder_hyb::Geo& g, double pxMeshB, int tier) {
    return g.epsFine <= ladder_hyb::kBar[tier].tauPx * pxMeshB && g.flips <= g.flipBase && g.cracks == 0;
}

}  // namespace ladder_geocert
