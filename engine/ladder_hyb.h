/* ladder_hyb.h -- (b1) HYB3-HO: THE FROZEN INTERFACE between the decimator's per-level check and its scheduler.
 * [lane-OP 2026-10-17, Envy [ee6916] build ruling lanes/lane-OP_HYB3_BUILD_RULING_2026-10-17.md 77a8a00a + ADDENDUM 1 5c5aa187]
 *
 * Who writes what (separate files, one interface):
 *   item 1  lane-OP  the qd L1 operator (kOpVersion 6)            -> Grid        (the candidate levels, finest first)
 *   item 2  lane-QD  ladder_pixgpu: the GPU pixel screen (MODE 3) -> Row::g      (every band x level of a mesh, one job)
 *   item 3  lane-QD  the CPU confirm (qd's comparator port)       -> Row::c      (one band x level, on request: Hooks::confirm)
 *   item 3b lane-QD  FINE geo (step 5b): epsFine / flips / cracks -> Geo, pxMesh (per level, on request: Hooks::geo)
 *   item 4  lane-OP  ladder_hyb.cpp: the scheduler (this API)     -> BandPick    (preview at once, final after the walk)
 *   item 5  lane-OP  mesh_ladder step 8 + draw_builder (dCert / costCurve) read BandPick.
 *
 * THE DECISION RULES are lane-QD's frozen decider hyb3.py ff6d487e (memo _BEST_DECIMATOR_QD_2026-10-15.md f3e6d100, 4.11
 * HYB3-HO PREREG + AMENDMENT S3b + RESULT; PASS on A5 + S3b), transliterated, not re-derived. Term 6b replays qd's recorded rows
 * (gpx6_a5_rows.tsv 8590294f, gpx6_s3b_rows.tsv ada783c1) through plan_band / walk_band: preview AND final picks per (mesh, band,
 * tier) must equal hyb3.py's, bit-exact. Hence every measured value below is a double holding EXACTLY what the qd column holds
 * (the replay parses the TSV text with strtod, as Python's float() does), and every comparison is written in hyb3.py's order.
 *
 * Per (band, tier), with the screen S = g_ and margin K = K[tier] (default 1 / 2 / 2 samples):
 *   pix(r, p, bar, K)  = max(p.b5[0], p.b5[1], p.b5[2]) + add <= bar.shadePct  AND  p.xorPct + add <= bar.xorPct
 *                        AND  p.slideP99 <= bar.tauPx;   add = 100 K / g.covH when K > 0 and g.covH > 0, else 0
 *                        (the denominator is the GPU screen's covH; every CPU verdict runs at K = 0)
 *   geo(level, band, bar) = epsFine <= bar.tauPx * pxMesh[band]  AND  flips <= flipBase  AND  cracks == 0
 *   ok(r, p, bar, K)   = pix AND geo   (pix first: geo is read only where pix passes, as Python's `and`)
 *   tris(level)        = srcTris when frac >= 1.0 (drawn as HIGH: the L1-tris rule), else Grid tris
 *   L = the band's levels in grid order (finest first), minus atlasRef rows. No L -> the band stays HIGH, no pick line.
 *   ROUTED iff K > 0 AND 0 < max(g.covH over L's levels with frac < 1) < FLOOR, FLOOR = 100 K / min(shadePct, xorPct)
 *     (F 100, M 100, A 40). Also routed: every band when the device has no GPU screen (Grid::screen == 0; see below).
 *   NOT ROUTED: gi = the level of L passing ok(g, K) with the fewest tris (tie: the finer = earlier one). cands = [gi] + every
 *     finer level (gi-1, gi-2, ...) passing ok(g, K), stopping at the first frac >= 1. PREVIEW = cands[1] if it exists, else
 *     HIGH. WALK = cands in order: CPU-confirm each; the first ok(c, 0) is FINAL; each reject counts; none -> FINAL = HIGH.
 *   ROUTED: PREVIEW = HIGH. WALK = every level of L with frac < 1 passing geo, finest first: a CPU pass becomes the candidate,
 *     the FIRST CPU reject stops the walk (depth <= 1, asserted). FINAL = the last candidate (the coarsest passed), else HIGH.
 *   Invariant (asserted, hyb3.py's `th >= tc` needs every c_ row and is checked by the 6b replay, not at run time): never
 *     coarser than the CPU-only pick.
 *
 * Threading / pin class: FREE. Pure CPU over caller-owned inputs; the hooks run synchronously on the calling (builder) thread;
 * no engine, GPU or render-thread state. Deterministic: the same rows and hook results give the same picks on any thread.
 *
 * NO GPU SCREEN on a device (no compute-only queue family and no 2nd graphics queue: ladder_gpu's existing rule; or
 * OPENGIRL_PIXEL_GPU=0): Grid::screen = 0, every band is ROUTED (no preview, HIGH until the CPU walk confirms). It costs
 * time-at-HIGH on the builder threads (THREAD_PRIORITY_LOWEST), never a frame: nothing here touches the graphics queue.
 *
 * NEG (TEST ONLY, off by default): test_set_neg_k0(true) -> K = 0 in every tier (no margin, nothing routed = hyb2 at margin 0;
 * the GPU-pass / CPU-fail previews it shows are what term 5's NEG must count). Printed once as [LADDER-HYB] NEG k0. [FF F3] It
 * was the env var OPENGIRL_LADDER_HYB_NEG=k0, read in the product: no env var may switch a safety margin off in the shipped
 * viewer, so a viewer-level k0 NEG now needs a leg-only build.
 *
 * PER-PICK LINE (term 5), one per (mesh, band, tier) when its walk ends:
 *   [LADDER-HYB] key=<016llx> band=<0..3> pxMesh=<g> tier=<F|M|A> routed=<0|1|2> K=<g> preview=<Lfrac|HIGH> final=<Lfrac|HIGH>
 *                chk=<n> rej=<n> cpu=<Lfrac:P|F,...>
 *   routed 2 = no GPU screen on this device. Lfrac = the grid label exactly as qd's arm column ("L0.59").
 */
#pragma once

#include <cstdint>

namespace ladder_hyb {

constexpr uint32_t kInterfaceVersion = 2;   /* bump on ANY change below; producers static_assert it (2: walk_band takes mg) */

/* ---- the grid: qd's G24 (QD_FRACS, run21.cmd), finest first. Level g targets floor(kGridFrac[g] * T + 0.5) source tris. ---- */
constexpr int kGridLevels = 24;
constexpr double kGridFrac[kGridLevels] = { 1.0, 0.9, 0.8, 0.72, 0.65, 0.59, 0.53, 0.48, 0.43, 0.39, 0.35, 0.31,
                                            0.28, 0.25, 0.22, 0.19, 0.16, 0.13, 0.1, 0.08, 0.06, 0.04, 0.02, 0.01 };
constexpr const char* kGridLabel[kGridLevels] = { "L1", "L0.9", "L0.8", "L0.72", "L0.65", "L0.59", "L0.53", "L0.48",
                                                  "L0.43", "L0.39", "L0.35", "L0.31", "L0.28", "L0.25", "L0.22", "L0.19",
                                                  "L0.16", "L0.13", "L0.1", "L0.08", "L0.06", "L0.04", "L0.02", "L0.01" };

/* ---- bands (m) at 1080p; qd: px = diag * 935.3 * mx / band ---- */
constexpr int kBands = 4;
constexpr double kBandM[kBands] = { 8.0, 16.0, 32.0, 64.0 };

/* ---- tiers: (tau px, shade %, xor %), hyb3.py TIERS ---- */
enum Tier : int { FAITHFUL = 0, MEDIUM = 1, AGGRESSIVE = 2 };
constexpr int kTiers = 3;
struct Bar { double tauPx, shadePct, xorPct; };
constexpr Bar kBar[kTiers] = { { 1.0, 1.0, 1.0 }, { 3.0, 3.0, 2.0 }, { 8.0, 10.0, 5.0 } };
constexpr Bar kPreviewBarMedium = { 5.0, 3.0, 2.0 };   /* the owner's MEDIUM preview bar: REPORTED / 6d only, never decides */
constexpr double kMarginDefault[kTiers] = { 1.0, 2.0, 2.0 };   /* K in GPU samples of g.covH (hyb3.py --margin 1,2,2) */
constexpr char kTierChar[kTiers] = { 'F', 'M', 'A' };

/* ---- item 1's output: the candidate levels of ONE mesh, bind pose. Read-only to items 2 / 3 / 3b / 4. ----
 * Vertices = the operator's input wedges (qd spec 65c61934 s1: pos / nrm / uv as float), in the order ladder_build received
 * them; every level is a triangle list over THESE ids (a half-edge collapse keeps HIGH's vertices). HIGH = srcTri, all source
 * triangles including degenerates (T = nSrcTri). Arrays are owned by the producer of the Grid and outlive every hook call. */
struct Grid {
    uint64_t key = 0;                    /* the engine's ladder cache key: the log join key */
    double   mx = 1.0;                   /* metres per mesh unit (the same mx qd's list file feeds) */
    const float*    pos = nullptr;       /* 3 per vertex, mesh units */
    const float*    nrm = nullptr;       /* 3 per vertex */
    const float*    uv  = nullptr;       /* 2 per vertex */
    uint32_t        nVerts = 0;
    const int32_t*  srcTri = nullptr;    /* 3 vertex ids per HIGH triangle */
    const uint16_t* srcFace = nullptr;   /* SL face (texture entry) per HIGH triangle */
    uint32_t        nSrcTri = 0;
    int             nLevels = 0;         /* <= kGridLevels: level g = kGridFrac[g] (a grid is never re-ordered or thinned) */
    const int32_t*  lvTri[kGridLevels] = {};
    const uint16_t* lvFace[kGridLevels] = {};
    uint32_t        lvNTri[kGridLevels] = {};
    uint8_t         screen = 1;          /* 1 = the GPU screen ran (Row::g valid); 0 = no screen on this device: all ROUTED */
};

/* ---- measurements ----
 * Pix = one level vs HIGH at one band, the qd_gpx6 columns of the same name with prefix g_ (item 2, the GPU screen) or c_
 * (item 3, the CPU confirm): covH covO xorPct b5_30 b5_60 b5_90 slideP99. Units, percent convention (incl. covH == 0) and
 * rounding are qd's own; 6c / 6d compare them column by column. */
struct Pix {
    double covH = 0, covO = 0, xorPct = 0;
    double b5[3] = { 0, 0, 0 };          /* suns 30 / 60 / 90 deg */
    double slideP99 = 0;
};
/* Geo = one level, band-independent (item 3b): qd columns epsFine (mesh units) flips flipBase cracks. */
struct Geo {
    double  epsFine = 0;
    int32_t flips = 0, flipBase = 0, cracks = 0;
};
enum Have : uint8_t { HAVE_G = 1, HAVE_C = 2 };
struct Row {                             /* one (band, level) */
    Pix     g, c;
    uint8_t have = 0;                    /* Have bits */
    uint8_t atlasRef = 0;                /* 1 = not rasterised (qd's atlasRef): the row is dropped from its band */
};
/* Everything the scheduler reads for one mesh. Item 2 fills row[b][l].g (+ HAVE_G) for every (band, level) and pxMesh; the
 * hooks fill geo and c on request (the scheduler stores them here, so a CPU confirm is shared by every tier). */
struct MeshRows {
    uint64_t key = 0;
    uint32_t srcTris = 0;
    int      nLevels = 0;
    uint32_t tris[kGridLevels] = {};     /* the level's triangle count = qd's tris column (item 1's contract, 6a-checked) */
    double   frac[kGridLevels] = {};
    double   pxMesh[kBands] = {};        /* qd column pxMesh: mesh units per px at the band */
    Geo      geo[kGridLevels];
    uint8_t  geoHave[kGridLevels] = {};
    uint8_t  geoTiers[kGridLevels] = {}; /* bit t = geo[l] is verdict-exact at tier t (the producer's Hooks::geoTiers; valid
                                          * when geoHave): a geo judged at any other tier is REFUSED (geocert review 8227ef03) */
    Row      row[kBands][kGridLevels];
    uint8_t  screen = 1;                 /* = Grid::screen; item 2 sets 0 when its job fails for this mesh (all ROUTED) */
};

/* ---- producers the scheduler calls, synchronously, on the calling thread. false = the producer failed: a failed geo is a geo
 * FAIL, a failed confirm is a CPU REJECT (both safe: the mesh only stays finer). ---- */
struct Hooks {
    void* ctx = nullptr;
    bool (*geo)(void* ctx, int level, Geo* out) = nullptr;                   /* item 3b */
    bool (*confirm)(void* ctx, int band, int level, Pix* out) = nullptr;     /* item 3 */
    /* the tiers geo's answers are verdict-exact for (bit t; 7 = every tier, e.g. EXACT; ladder_geocert THRESH = its tierMask).
     * A cached geo judged at a tier outside its record is REFUSED (counted, geo_tier_refused) and replaced by geoAll's full
     * geo (exact at every tier); no geoAll, or it fails = geo FAIL for that judge (safe: the mesh only stays finer). */
    uint8_t geoTiers = 7;
    bool (*geoAll)(void* ctx, int level, Geo* out) = nullptr;
};
/* geo judges refused so far (process total): a cached geo asked for a tier it was not made for. 0 on every build that reads
 * its tier once (the pool); the NEG unit (hyb-geotier-neg) proves the refusal fires. */
uint64_t geo_tier_refused();

struct Margins { double K[kTiers] = { kMarginDefault[0], kMarginDefault[1], kMarginDefault[2] }; };
/* kMarginDefault, or K = 0 everywhere after test_set_neg_k0(true) (prints the NEG line once). */
Margins current_margins();
/* [FF F3] TEST ONLY (selftests / gate tools): the k0 NEG control. The viewer never calls it and no env var reaches it. */
void test_set_neg_k0(bool on);

/* ---- the scheduler (item 4) ---- */
struct BandPick {
    int8_t   preview = -1;               /* grid level shown at once, -1 = HIGH */
    int8_t   final_ = -1;                /* grid level after the walk, -1 = HIGH; valid when done */
    uint8_t  routed = 0;                 /* 0 = screened, 1 = routed by the floor, 2 = no GPU screen */
    uint8_t  done = 0;                   /* 1 = the walk ended (final_ is final) */
    uint8_t  present = 0;                /* 0 = no level rows in this band (all atlasRef): HIGH, no walk, no line */
    uint8_t  nWalk = 0, chk = 0, rej = 0;
    int8_t   walk[kGridLevels] = {};     /* the levels the walk may visit, in order (screened: cands; routed: every frac < 1
                                          * level finest first, geo read lazily during the walk, as hyb3.py) */
    uint32_t cpuChecked = 0, cpuPassed = 0;   /* bit l = level l */
};
/* PREVIEW: needs row g (HAVE_G) of the band; calls Hooks::geo for levels whose geo is not yet known, only where hyb3.py reads
 * it. Returns the plan with preview set and the walk listed; walk_band runs it. */
BandPick plan_band(MeshRows& m, int band, int tier, const Margins& mg, const Hooks& h);
/* FINAL: runs p's walk, calling Hooks::confirm for each (band, level) not yet HAVE_C (and, on a screened band, generating
 * the next finer candidate with the same margins only when the walk needs it); sets final_, chk, rej, done; prints the
 * per-pick line when `log`. mg must be the plan's. (v2: mg added; producer types unchanged.) */
void walk_band(MeshRows& m, int band, int tier, const Margins& mg, BandPick& p, const Hooks& h, bool log);

}  // namespace ladder_hyb
