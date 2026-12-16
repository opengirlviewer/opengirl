/* ladder_pixcpu.h -- [HYB3 item 3, lane-QD 2026-10-17] the decimator's CPU CONFIRM: qd's pixel oracle in the engine.
 * Build ruling lanes/lane-OP_HYB3_BUILD_RULING_2026-10-17.md (77a8a00a) item 3; port spec lanes/lane-QD_HYB3_PORT_SPEC_2026-10-17.md.
 *
 * WHAT: for one (band, level) of one mesh, the c_* columns of our qd desk gate (qd.cpp b699ddac raster() L1224 + compare() L1296
 * over makeFrame()'s 8 orthographic views L1334), computed with lane-QD's qdc4 OPT path (qdc4.cpp 60db53a0, every lever
 * BIT-IDENTICAL by construction): P = one vertex projection per frame shared by HIGH and every level; S = exact per-row spans
 * (each sample still decided by the same barycentric expression); H = HIGH's normalised normal + 3 Lambert terms once per frame;
 * U = the unchanged-triangle fast path in compare. qdc4's AVX2 pre-cull (raster3) is NOT ported: the engine's decimator TUs
 * build without -march (Envy FMA ruling 309e70e4), so this is qdc4's QDC_R=2 path.
 * RIGGED (skin != nullptr): the verdict is max(bind, lane M's 3 canonical poses): every Pix field is the max over the 4 poses,
 * so pix(c) passes iff it passes at every pose (each bar is a <= on one field).
 *
 * GATE 6c: one engine-flag binary, this port vs qd raster() + compare() on the same frames, Acc EXACT on every field (incl. the
 * slide / texel histograms), per (mesh, pose, band, level), + a NEG that must fire (tools/qdcheck_selftest/pixcpu6c_main.cpp).
 * Float flags: -ffp-contract=off (CMakeLists decimator TU list), no -ffast-math, no -march.
 *
 * Threading / pin class: FREE. A Ctx belongs to ONE mesh and is used by one thread at a time (the builder thread that runs
 * ladder_hyb::plan_band / walk_band for that mesh); different meshes' Ctx run on any number of threads. No GPU, no globals
 * besides immutable tables. Memory: a per-(pose, band) cache of HIGH's 8 views (projection, raster, shading, uv Jacobian) is kept
 * while it fits cacheCapBytes, else every confirm streams view by view (same result, more work). */
#pragma once

#include "ladder_hyb.h"
#include "ladder_qdcheck.h"

#include <cstddef>
#include <cstdint>
#include <vector>

namespace ladder_pixcpu {

static_assert(ladder_hyb::kInterfaceVersion == 2, "ladder_pixcpu is written against ladder_hyb interface v2");

constexpr int kViews = 8;
constexpr int kHist = 4000;   /* qd kHist: slide bins of 0.025 px to 100 px, texel bins of 0.25 to 1000 */

/* qd's Acc (qd.cpp L1276), field for field: what one (pose, band, level) accumulates over the 8 views. */
struct Acc {
    double covH = 0, covO = 0, xr = 0, both = 0, same = 0, chordOver = 0, chordMax = 0, slideMax = 0, slideN = 0;
    double ch5[3] = { 0, 0, 0 }, ch10[3] = { 0, 0, 0 };
    std::vector<double> hs, ht;
    Acc() : hs(kHist + 2, 0.0), ht(kHist + 2, 0.0) {}
};

struct Stats {   /* per Ctx, for the timing lines */
    uint64_t confirms = 0, levelRasters = 0, highBuilds = 0, streamedBands = 0, uSamples = 0, bothSamples = 0;
    uint32_t cancels = 0;   /* 1 once the A2 cancel predicate tripped (sticky) */
    double   msHigh = 0, msLevel = 0, msCompare = 0, msPose = 0;
    size_t   cachePeakBytes = 0;
    /* review 10-17n F1: the most HIGH-view bytes held at once by the cache + the A2 spare pool, MEASURED from the buffers'
     * capacities (<= cacheCapBytes); views reused from the pool (exact fit only) and released from it */
    size_t   viewPeakBytes = 0;
    uint64_t spareReused = 0, spareDropped = 0;
    /* [FF F5] the streamed scratch (Ctx::tmp + Ctx::IO, outside cacheCapBytes): its high-water, how often a cached band released
     * it (once per band), the most bytes left right after a release (0 = released for real), and the INVARIANT (lane-QD review):
     * rasters in a cached band with no streamed pose that still found tmp holding bytes (must be 0) */
    size_t   scratchPeakBytes = 0, scratchAfterReleaseBytes = 0;
    uint32_t scratchReleases = 0;
    uint64_t tmpInCached = 0;
};

struct Ctx;

/* One mesh. g = the bind-pose grid (arrays referenced, must outlive the Ctx), pxMesh = mesh units per px per band (the scheduler's
 * MeshRows::pxMesh), skin = rigged inputs or nullptr (statics). Returns nullptr only on bad input (no vertices / triangles).
 * cancel = the A2 cooperative-cancel predicate (lane-OP's convention, engine/ladder_cancel.h; nullptr = never): polled once per
 * ~4096 units of work (raster samples, compare pixels, vertices). Once it returns true the Ctx is CANCELLED for good: acc() and
 * confirm() return false with *out untouched, cancelled() = true, no partial HIGH view set or U map is ever published, and the
 * predicate is not called again. A cancel during create() still returns the (cancelled) Ctx. A cancelled Ctx must not outlive its
 * build (lane-OP's PoolHybCheck binds one per build). With nullptr or a never-true predicate every output is byte-identical. */
Ctx* create(const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands], const ladder_qdcheck::SkinIn* skin,
            size_t cacheCapBytes = (size_t)96 << 20, bool (*cancel)() = nullptr);
void destroy(Ctx* c);
int poses(const Ctx* c);            /* 1 (static) or 4 (rigged: bind + 3) */
const Stats& stats(const Ctx* c);
bool cancelled(const Ctx* c);       /* the A2 cancel tripped: a false from acc() / confirm() is CANCELLED, not a quality reject */

/* The raw accumulator of one (pose, band, level); level = -1 = HIGH against itself (a control). false = bad arguments or
 * cancelled (cancelled() tells them apart). */
bool acc(Ctx* c, int pose, int band, int level, Acc* out);
/* qd's c_* conversion of one Acc (pix6d / qd_gpx6 convention): xorPct = 100 xr / max(1, covH), b5 = 100 ch5 / max(1, covH),
 * slideP99 = histQ(hs, 0.025, 0.99) (the bucket's upper edge). */
void to_pix(const Acc& a, ladder_hyb::Pix* out);
/* ladder_hyb::Hooks::confirm: ctx = a Ctx*. Max over poses for rigged. */
bool confirm(void* ctx, int band, int level, ladder_hyb::Pix* out);

}  // namespace ladder_pixcpu
