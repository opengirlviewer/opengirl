/* mesh_ladder.h -- R1 of the residency design: the collapse-ordered PREFIX LADDER for one rigged mesh.
 *
 * Design: memory/_OPUS55_RESIDENCY_DESIGN_2026-09-22.md sections 0, 1, 4, 8 (rung R1).
 *
 * WHAT A LADDER IS. One delete-only collapse sequence (the QEM operator's simplify_qem_sequence(): survivors keep
 * their source records verbatim, phased guards FAITHFUL -> LOSSY -> AGGRESSIVE in ONE order) is turned into K
 * LEVELS over ONE permuted vertex array:
 *   - the vertex array is ordered so that every level's vertices are a PREFIX of it: vertices the coarsest level
 *     still uses come first, then the rest in reverse removal order ("never-removed first, then reverse removal");
 *   - level L = the first prefixV_L vertices + its own index list over that prefix;
 *   - level 0 is HIGH: the same triangles in the same order, only renumbered (bitwise the same vertex records);
 *   - index lists are stored COARSE-FIRST [IB_{K-1} ... IB_1 | IB_0], so the resident index lists are a prefix too,
 *     with (first, count) per level per face (submesh); a face that has no triangle left keeps a zero-count slot so
 *     the texture-entry face index is preserved.
 * A draw-level change is therefore an index-range change and a residency change is a prefix length.
 *
 * WHAT EACH LEVEL CARRIES. Its certified errors in WORLD units -- rest (the operator's EXECUTED deviation: every
 * original vertex re-projected onto the simplified fan) and posed (the operator's skin bound) -- plus the geometric
 * plane distance, texture slide, interpolated-normal chord and skin-weight L1, all running maxima along the
 * sequence (so monotone in L). Each consumer picks its own level from them: colour at a pixel budget (switch
 * distance d_cert per tier, section 4), the shadow pass at a texel budget (geometric rest+posed only), later ray
 * tracing. d_cert is the PROXY (epsColor at tau px, 1080p) until R1b's image certification replaces it.
 *
 * THREADING / PIN CLASS: FREE. Pure CPU over caller-owned inputs; no engine, GPU or render-thread state. Safe to call
 * concurrently from any number of threads (the operator's stats are thread_local). Deterministic: the same input
 * gives the same ladderHash on any thread.
 *
 * SCOPE (R1). Build + blob + view only. Nothing in the engine calls this yet (R2 wires the blob, cache and create
 * path; R3 the draw side; R4 residency). Meshes over 65,535 welded vertices are refused (u16 ladder; phase 2).
 */
#pragma once

#include "renderer_types.h"
#include "ladder_hyb.h"     /* (b1) HYB3: Grid / MeshRows / BandPick (the per-level check's interface) */
#include "qd_operator.h"    /* (b1) item 1: the qd L1 collapse operator (kOpVersion 6) */

#include <cmath>
#include <cstddef>
#include <cstdint>
#include <vector>

struct CpuMesh;   /* mesh_decode.h */
namespace ladder_gpu { struct Service; }   /* ladder_gpu.h */

namespace ladder {

constexpr uint32_t kMagic       = 0x3152444Cu;   /* little-endian "LDR1" */
constexpr uint16_t kFormat      = 2;             /* blob layout version (2: visible-pixel cost curves) */
constexpr uint32_t kOpVersion   = 6;             /* bump when the builder's choices change the output (2: selection tiers; 3: seam-pair operator + pair-safe cuts;
                                                  * 4: degenerate-triangle distances -> nearest edge (fidelity_raster + simplifier) and
                                                  * the GPU step 5b certificates (float + margin), ONE bump [lane M GI2 10-10, amendment c];
                                                  * 5: the simplifier heap's TOTAL order (cost, cost2, u, v, epoch, vu, vv) [lane M 10-10, Envy c597a5];
                                                  * 6: (b1) HYB3 = the qd L1 operator on the G24 grid + per-band picks of the per-level check
                                                  *    [lane-OP 10-17]; the v5 builder stays as ladder_build_v5, stamped kOpVersionV5) */
constexpr uint32_t kOpVersionV5 = 5;             /* ladder_build_v5's stamp (lane M's bench / probe / GPU selftest tools) */
constexpr uint32_t kCurveVersion = 1;            /* [CURVEV] output version of the cost-curve pass, stamped in Header::curveVersion.
                                                  * Cached curves at any other version (0 = written before the stamp) are ABSENT:
                                                  * selection is a function of content + kOpVersion only, never of cache history
                                                  * (Envy 10-10). Bump when ladder_cost_curve's output changes. */
constexpr int      kMaxLevels   = 8;             /* including level 0 (the draw registry budgets K <= 8) */
constexpr int      kMaxTargets  = 16;

enum TierClass : uint8_t { TIER_FAITHFUL = 0, TIER_LOSSY = 1, TIER_AGGRESSIVE = 2 };
constexpr int kNumTiers = 3;

enum LevelFlags : uint8_t {
    LEVEL_PHASE_FLOOR = 1u << 0,   /* the last level of its operator phase: the coarsest level of that tier */
    LEVEL_SHADOW      = 1u << 1,   /* the shadow pass's default level S (coarsest with epsPosed <= shadowEpsM) */
};

/* The blob's vertex section is RECORDS OF A DECLARED FORMAT, not a hard-coded 84-byte stride (coordinator 09-22:
 * the vquant lane shrinks SkinnedPBRVertex 84 B -> 40 B, packed once through its own call at upload). The ladder is
 * built on, and stores, the decoded float records (VF_SKINNED_F32): verbatim-survivor equality is a byte compare on
 * those, before any packing. A packed format would be a new enum value; every size is prefixV * vertexStride. */
enum VertexFormat : uint16_t {
    VF_SKINNED_F32 = 0,   /* SkinnedPBRVertex as decoded (84 B) */
};
constexpr uint32_t kStrideF32 = (uint32_t)sizeof(SkinnedPBRVertex);
constexpr uint32_t kStridePacked40 = 40;   /* the vquant lane's packed record, for byte tables only */

enum CurveFlags : uint16_t {
    CURVE_POSED       = 1u << 0,   /* max over rest + 3 canonical poses */
    CURVE_WORST_VIEW  = 1u << 1,   /* worst of the gate's 8 view directions */
};
constexpr double kCurveRefH = 2160.0;      /* the reference output height the curves are measured on */
constexpr double kCurveVfovRad = 1.0471975511965976;   /* 60 deg: the curves' ppm is for this vertical fov */

enum BuildStatus : int32_t {
    BUILD_OK             = 0,
    BUILD_NOT_RIGGED     = 1,
    BUILD_EMPTY          = 2,   /* < 4 vertices or no triangle */
    BUILD_TOO_MANY_VERTS = 3,   /* > 65,535 welded vertices: needs u32 indices (phase 2); also ladder_src_refused (review C#5) */
    BUILD_TOPOLOGY       = 4,   /* the operator reported a topology violation: no ladder, the mesh draws HIGH */
    BUILD_BAD_RANGES     = 5,
    BUILD_NONFINITE      = 6,   /* a referenced vertex carries a NaN/inf attribute: no ladder, the mesh draws HIGH */
    BUILD_CANCELLED      = 7,   /* [BUDGET] the operator stopped on the caller's cancel predicate: retry later, no verdict */
};

struct LadderParams {
    bool  weld        = true;       /* exact 84-byte record weld before the sequence (lossless, subsumes R7.4's intent) */
    int   maxLevels   = kMaxLevels; /* including level 0 */
    float minSaving   = 0.10f;      /* a kept level must drop >= this fraction of the finer kept level's vertices */
    float epsMaxM     = 0.200f;     /* PRE-CERT candidate filter (metres): a cut is a candidate only while its operator-side
                                     * eColor = max(execRestMax, slideMax) <= this. NOT a cap on the record: step 5b's certificate
                                     * may raise the published epsColor above it, and the runtime selects on dCert, which is
                                     * derived from that post-cert epsColor (gate term (a), lane M 10-10: over-cap levels are
                                     * counted, not refused) */
    float shadowEpsM  = 0.0117f;    /* shadow level: min(0.25 texel @2048, 12.5 mm), rest + posed (shadow memo s2) */
    /* colour error targets (metres): the x2 ladder the design priced (price.py LAD2) */
    int   nTargets    = 10;
    float targetsM[kMaxTargets] = { 0.0005f, 0.001f, 0.002f, 0.004f, 0.0075f, 0.015f, 0.03f, 0.05f, 0.1f, 0.2f };
    /* FAITHFUL IS A SELECTION POLICY, NOT A BUILD PHASE (coordinator 09-22 20:4x). Default ON: the sequence runs ONE
     * phase with the SAFETY-class guards (the LOSSY tier row: link/pinch topology, skin L1 0.2, fold, flip, rim; the
     * normal channel only as a loose 0.1-chord admission), then an AGGRESSIVE tail. Every level of the first phase is
     * class 0, eligible for every tier; which tier may draw it at which distance is decided by its CERTIFIED switch
     * distance (R1b image certification; the proxy below until then). Levels of the tail are AGGRESSIVE-only.
     * false = the previous 3-phase build (FAITHFUL -> LOSSY -> AGGRESSIVE tier rows), kept for comparison. */
    bool  selectionTiers = true;
    /* PROXY switch distances until R1b: epsColor = tau px at 1080p, vertical fov 60 deg (design 5.1), legal for a tier
     * only while the level's recorded normal chord and skin L1 are within that tier's bar (design 5.1: FAITHFUL 2 deg /
     * 0.05, LOSSY 8 deg / 0.2; AGGRESSIVE unbounded). */
    float proxyTauPx[kNumTiers] = { 0.5f, 1.0f, 4.0f };
    float proxyNormalChordMax[kNumTiers] = { 0.0349f, 0.1395f, 2.0f };
    float proxySkinL1Max[kNumTiers] = { 0.05f, 0.2f, 2.0f };
    /* per-phase cap on the operator key (metres-equivalent; 0 = none): a phase stops when its cheapest legal collapse
     * costs more. It bounds how far a phase TAIL raises the running error that every later phase starts from. */
    float phaseCapM[kNumTiers] = { 0.0f, 0.0f, 0.0f };
    /* per-phase guard override (probe / tuning only; off = the operator lane's tier table, r71_genlod_tier_params) */
    struct PhaseOverride { bool on = false; bool rim = false; double skinL1Max = 0.2, normalCosMin = 0.0, flipCosMin = 0.3, normalTol = 0.0; };
    PhaseOverride phaseOverride[kNumTiers];
};

#pragma pack(push, 1)
struct LevelRec {                 /* 64 bytes */
    uint32_t prefixV;             /* this level references only vertices [0, prefixV) */
    uint32_t indexFirst;          /* into the coarse-first index array */
    uint32_t indexCount;
    uint32_t stepCount;           /* collapse steps applied (0 = level 0) */
    uint8_t  tierClass;           /* TierClass; level 0 is FAITHFUL (legal in every tier, and in OFF) */
    uint8_t  phase;               /* operator phase of the last applied step */
    uint8_t  flags;               /* LevelFlags */
    uint8_t  pad0;
    float    epsColor;            /* max(epsRest, slideMax): the colour proxy (m) */
    float    epsRest;             /* CERTIFIED rest deviation (m): max(the operator's executed execRest, step 5b's two-sided
                                   * certRest), monotone in L: every original vertex -> this level's surface */
    float    epsPosed;            /* posed bound (m): certified rest + max(operator posed excess, skin-as-drawn L1 x bindRadius),
                                   * monotone in L */
    float    geoMax;              /* survivor -> its cluster's original planes (m) */
    float    slideMax;            /* texture slide (m) */
    float    normalChord;         /* interpolated-normal chord |n - n'| */
    float    skinL1;              /* cluster-exact skin-weight L1 */
    float    dCert[kNumTiers];    /* switch distance at H = 1080 (m) per tier = epsColor x px-per-rad / proxyTauPx[t] while
                                   * certSource = 0; +inf = not legal in that tier */
    uint32_t certSource;          /* 0 = proxy (epsColor at proxyTauPx), 1 = image-certified (R1b) */
};
static_assert(sizeof(LevelRec) == 64, "LevelRec ABI");

struct FaceRange { int32_t first; int32_t count; };   /* absolute into the coarse-first index array */

struct Header {                   /* 128 bytes */
    uint32_t magic;
    uint16_t format;
    uint16_t headerBytes;
    uint32_t totalBytes;
    uint32_t opVersion;
    uint32_t srcVerts;            /* decoded HIGH vertex count (before the weld) */
    uint32_t srcIndices;          /* decoded HIGH index count */
    uint32_t ladderVerts;         /* vertices in the ladder VB (= prefixV of level 0) */
    uint32_t indicesTotal;        /* all levels' index lists */
    uint16_t nLevels;             /* K, including level 0 */
    uint16_t nFaces;              /* submesh ranges */
    uint32_t nSteps;              /* collapse steps in the operator sequence */
    uint32_t levelsOffset;        /* LevelRec[nLevels] */
    uint32_t faceRangesOffset;    /* FaceRange[nLevels * nFaces], level-major */
    uint32_t permOffset;          /* uint16 perm[srcVerts]: source index -> ladder index, 0xFFFF = unreferenced */
    uint32_t vertsOffset;         /* ladderVerts records of vertexFormat, vertexStride bytes each */
    uint32_t indicesOffset;       /* uint16 [indicesTotal], coarse-first */
    uint32_t shadowLevel;         /* LEVEL_SHADOW's index (0 when none is coarser than HIGH) */
    float    bindRadius;          /* max |p - centroid| over the welded vertices (m) */
    float    pad1;
    uint64_t ladderHash;          /* identity: verts + indices + face ranges + level structure (not the errors) */
    uint64_t paramsHash;          /* builder + operator configuration (cache key part) */
    uint64_t certHash;            /* the level error/cert fields (changes when R1b certifies) */
    uint16_t vertexFormat;        /* VertexFormat of the vertex section */
    uint16_t vertexStride;        /* bytes per vertex record in the vertex section */
    /* [format 2] VISIBLE-PIXEL COST CURVES (owner ruling 09-23 06:23: FAITHFUL = a per-FRAME budget of visibly different
     * output pixels). uint16 cost[nLevels * curvePoints], level-major, at curveOffset; 0 = no curves (uncertified).
     * cost[L][k] = pixels at CIEDE2000 >= 1 or a coverage flip, drawing level L instead of HIGH, ONE instance, worst of
     * the gate's 8 views, max over rest + 3 canonical poses, at output pixels-per-metre ppm_k = curvePpm0 * curvePpmStep^k
     * (vertical fov 60 deg, measured on a 3840x2160 target); 65535 = saturated (>= 65535). Level 0's row is all 0. */
    uint32_t curveOffset;
    uint16_t curvePoints;
    uint16_t curveFlags;          /* CurveFlags */
    float    curvePpm0;           /* ppm of sample 0 (the object's radius covers 0.25 px there) */
    float    curvePpmStep;        /* ratio between successive samples */
    uint32_t curveVersion;        /* [CURVEV] kCurveVersion of the pass that wrote the curves; 0 = none / before the stamp */
    uint32_t reserved[2];
};
static_assert(sizeof(Header) == 128, "ladder::Header ABI");
#pragma pack(pop)

/* The in-memory ladder (what the builder produces; ladder_pack() serialises it). */
struct Ladder {
    Header                        hdr{};
    std::vector<LevelRec>         levels;
    std::vector<FaceRange>        faceRanges;   /* nLevels * nFaces, level-major */
    std::vector<uint16_t>         perm;         /* srcVerts */
    std::vector<SkinnedPBRVertex> verts;        /* ladderVerts, permuted */
    std::vector<uint16_t>         indices;      /* coarse-first */
    std::vector<uint16_t>         costCurve;    /* nLevels * hdr.curvePoints (empty until ladder_cost_curve) */
};

/* Build diagnostics (not part of the blob). */
struct BuildInfo {
    int32_t  status = BUILD_OK;
    uint32_t srcVerts = 0, weldVerts = 0, srcTris = 0;
    uint32_t steps = 0, stepsPhase[3] = { 0, 0, 0 };
    uint32_t candidates = 0;
    uint32_t seamPairSteps = 0;        /* steps that are the first half of a seam pair (pairNext = 1) */
    uint32_t pairCutViolations = 0;    /* kept levels cut between the halves of a seam pair: MUST be 0 */
    uint32_t levelsDroppedFlip = 0;    /* candidate levels dropped because a face flipped against the original surface */
    uint64_t flippedFaces = 0;         /* flipped faces in those dropped levels */
    uint64_t topologyViolation = 0;
    double   msWeld = 0.0, msOperator = 0.0, msAssemble = 0.0, msTotal = 0.0;   /* wall */
    uint8_t  gpuPath = 0;              /* step 5b: 0 = CPU path, 1 = GPU path, 2 = GPU failed -> CPU path ([LADDER-GPU] FALLBACK) */
    uint8_t  skinSkipped = 0;          /* [GI2 r4] step 5b skin term: 0 = computed, 1 = skipped (ONE-JOINT, exactly 0), 2 = skipped by the NEG */
    /* (b1) HYB3 (kOpVersion 6) */
    uint32_t hybClamped = 0;           /* band picks drawn finer by the monotone clamp (step 8) */
    uint32_t hybNoGeo = 0;             /* picks dropped to HIGH: the level's geo was never computed (must be 0) */
    uint32_t hybDegenerate = 0;        /* level triangles whose corners met in weld space (dropped; must be 0) */
    double   msScreen = 0.0, msPlan = 0.0, msWalk = 0.0;   /* wall */
};

/* The collapse sequence's phases, from the operator lane's tier table (r71_genlod_tier_params). */
void phase_params(int tier, bool& rim, double& skinL1Max, double& normalCosMin, double& flipCosMin, double& normalTol);

/* [review C#5 10-14] HOSTILE / OVERSIZED SOURCE: refused before any work (ladder_build -> BUILD_TOO_MANY_VERTS, a NEG; the mesh
 * draws HIGH). A manifold mesh has F ~ 2V, so F > 4V is massively non-manifold (a double-sided closed shell sharing its
 * vertices is ~4V - 8, still accepted); > 1,000,000 triangles bounds step 5b's S0 copy + double BVH + flip memo (~1.5-2 GB
 * otherwise). nVerts / nIndices are the SOURCE counts (CpuMesh rigVerts.size() / idx.size()), so on_create can ask first. */
inline bool ladder_src_refused(uint32_t nVerts, uint64_t nIndices) {
    const uint64_t tris = nIndices / 3;
    return tris > 4ull * (uint64_t)nVerts || tris > 1000000ull;
}

/* LadderBuild(CpuMesh) -> Ladder. Returns BUILD_OK and fills `out`, or a BuildStatus (out cleared).
 * kOpVersion 6: the HYB3 build below, synchronous: prepare -> screen -> plan -> walk (this thread's HybCheck and walk tier,
 * ladder_set_thread_hyb) -> the FINAL ladder. No HybCheck set = every band HIGH (a one-level ladder). */
int32_t ladder_build(const CpuMesh& high, const LadderParams& p, Ladder& out, BuildInfo* info = nullptr);
/* The kOpVersion 5 builder (simplify_qem_sequence + step 5b certificates + proxy dCert), unchanged, stamped kOpVersionV5. */
int32_t ladder_build_v5(const CpuMesh& high, const LadderParams& p, Ladder& out, BuildInfo* info = nullptr);

/* ================================================================== (b1) HYB3 build (kOpVersion 6)
 * [lane-OP 2026-10-17; Envy rulings lanes/lane-OP_HYB3_BUILD_RULING_2026-10-17.md 77a8a00a and
 *  lanes/lane-OP_ITEM5_PREVIEW_FINAL_RULING_2026-10-17.md 3dbaa9a2; px_b / lamN lanes/lane-QD_PXB_LAMN_PREDATA_2026-10-17.md 88a7fb2a]
 *
 * ladder_hyb_prepare: steps 1 (the exact 84-byte weld, unchanged: storage stays in weld space) + the qd L1 operator on the
 * SOURCE vertices in asset order (qd's Mesh: faces concatenated, an unskinned mesh as sj 255 / sw 0) -> the 24 G24 levels.
 * The per-level check (items 2 / 3 / 3b through HybCheck) fills hb.rows; ladder_hyb.h's scheduler turns them into picks.
 * ladder_hyb_assemble: the picks of ONE walked tier -> a Ladder: HIGH + the distinct picked levels, steps 6-7 unchanged,
 * step 8 from the picks (below).
 *
 * BANDS = screen-size bands (Envy call 2): a band is the screen size px_b of the mesh's bbox diagonal at 1080p, 60 deg; its
 * mesh units per px pxMesh[b] = diag / px_b, its switch distance in ASSET units vBand[b] = kPxPerRad1080 x pxMesh[b] (the
 * runtime multiplies by the instance's mx, scale-invariant). Rigged meshes: qd's metre bands 8 / 16 / 32 / 64 m at mx = 1
 * (pxMesh = band / 935.3), unchanged from qd. Operator: lamN = lambdaN / mx at mx = 1 for every class (lamN_ref 0.01).
 *
 * STEP 8 from picks (walked tier w, band picks P_b, -1 = HIGH):
 *   - MONOTONE: the runtime draws, at distance d, the coarsest level whose dCert <= d, so a level must be at least as fine
 *     as every farther band's pick: P'_3 = P_3, P'_b = finer(P_b, P'_{b+1}). A clamp only ever draws FINER than a pick
 *     ("finer is always legal"); counted in BuildInfo::hybClamped.
 *   - levels = HIGH + the distinct P'_b (finest first). dCert[w](L) = vBand of the nearest band whose P' is L.
 *   - TIER NESTING (the bars nest F < M < A): dCert[t > w] = dCert[w]; dCert[t < w] = +inf.
 *   - PRE-DIVIDED by the runtime's tier px scale (mesh_cache.h ladder_tier_px_scale: tier 1 x 1/3, tier 2 x 4/8): stored
 *     dCert[t] = v x kHybTierPreDiv[t], so every runtime site's dCert x scale reads v (6e replays the real sites).
 *   - epsRest = the level's FINE distance (Geo::epsFine, mesh units, monotone); epsColor = epsPosed = epsRest (Envy's
 *     condition: the shipped confirm is max(bind, 3 poses) for rigged meshes, lane-QD 10-17); certSource = kCertSourceHyb;
 *     stepCount = grid level + 1 (the level's grid identity, part of ladderHash).
 * Header::reserved[0] = HYB flags: bit 0 PREVIEW (published before the walk), bits 4-5 = walked tier + 1 (0 = not HYB3). */
constexpr uint32_t kCertSourceHyb = 2;
constexpr uint32_t kHybPreview = 1u << 0;
inline bool hyb_is_preview(const Header& h) { return (h.reserved[0] & kHybPreview) != 0; }
inline int  hyb_walked_tier(const Header& h) { return (int)((h.reserved[0] >> 4) & 3u) - 1; }   /* -1 = not a HYB3 blob */
constexpr double kPxPerRad1080 = 1080.0 / (2.0 * 0.5773502691896258);   /* the runtime's px per radian at H 1080, 60 deg */
constexpr double kHybStaticBandPx[ladder_hyb::kBands] = { 224.0, 112.0, 56.0, 28.0 };   /* px_b, lane-QD 88a7fb2a */
constexpr double kHybMx = 1.0;                                          /* the operator's mx (lamN 0.01), every class */
/* Bump when a STORED cert value changes without an operator change (paramsHashOf keys it, so the old blobs miss).
 * 1 = 9744191bd: PoolHybCheck::geo stores max(epsFine, Xmin), the true upper bound. */
constexpr uint32_t kHybCertRev = 1;
constexpr double kHybTierPreDiv[kNumTiers] = { 1.0, 3.0, 2.0 };        /* 1 / ladder_tier_px_scale(t) at its defaults */

struct HybBuild {
    HybBuild() = default;
    HybBuild(const HybBuild&) = delete;              /* grid holds pointers into the vectors below */
    HybBuild& operator=(const HybBuild&) = delete;
    const CpuMesh* src = nullptr;          /* the decoded HIGH (skin, joints: the CPU confirm's posed inputs); outlives the build */
    /* step 1 */
    std::vector<SkinnedPBRVertex> WV;
    std::vector<int32_t>  srcToWeld, fStart, fCount;
    std::vector<uint16_t> WI;
    uint32_t nSrcV = 0, nSrcIdx = 0, nFaces = 0;
    /* the operator's input (qd Mesh over the source vertices) */
    std::vector<float>    pos, nrm, uv, sw;
    std::vector<uint8_t>  sj;
    std::vector<int32_t>  tri;             /* 3 source vertex ids per HIGH triangle, faces in order */
    std::vector<int>      tfaceI;          /* face per HIGH triangle (the operator's tface) */
    std::vector<uint16_t> tface;           /* the same for Grid::srcFace */
    bool   skin = false, rigged = false;
    double mx = kHybMx, diag = 0.0;        /* diag: bbox diagonal of every source vertex (qd's), mesh units */
    std::vector<qd_operator::Level> lv;    /* G24, grid order (build_ladder's stable sort keeps it: targets non-increasing) */
    std::vector<std::vector<uint16_t>> lvFace16;
    qd_operator::Stats opStats;
    ladder_hyb::Grid     grid;             /* views into the above */
    ladder_hyb::MeshRows rows;             /* pxMesh set here; g / c / geo by the checks */
    double vBand[ladder_hyb::kBands] = {};
};

/* The per-level check producers for the build on THIS thread (items 2, 3, 3b; lane-QD's code behind ladder_pool's glue). Called
 * synchronously on the builder thread. false = the producer failed: no screen = every band routed; a failed geo = geo FAIL;
 * a failed confirm = CPU REJECT (all safe: the mesh only stays finer). */
struct HybCheck {
    virtual ~HybCheck() {}
    virtual bool screen(const HybBuild& hb, ladder_hyb::MeshRows& rows) = 0;        /* item 2: rows.row[b][l].g + HAVE_G */
    virtual bool geo(const HybBuild& hb, int level, ladder_hyb::Geo* out) = 0;      /* item 3b */
    virtual bool confirm(const HybBuild& hb, int band, int level, ladder_hyb::Pix* out) = 0;   /* item 3 */
    /* the tiers geo() is verdict-exact for (= ladder_hyb::Hooks::geoTiers; 7 = every tier): ladder_hyb REFUSES a cached geo
     * judged at any other tier and asks geoAll (exact at every tier); false = geo FAIL (safe). Pure: a producer must say. */
    virtual uint8_t geoTiers() const = 0;
    virtual bool geoAll(const HybBuild&, int, ladder_hyb::Geo*) { return false; }
};
/* [HYB3 item 3] the CPU confirm's joint pivots (ladder_qdcheck::SkinIn::jointPivot), 3 per joint of a CpuMesh::invBind (16
 * floats per joint, translation in elements 12-14): the translation row of inv(invBind_j), in double (Gauss-Jordan, partial
 * pivoting); 0 0 0 when singular (qd_decode's jo rule). hyb-engine-bins writes the reference jo files with this function. */
void hyb_joint_pivots(const std::vector<float>& invBind, std::vector<double>& out);
/* ladder_build's checks + walk tier on THIS thread (nullptr = no checks: every band HIGH). */
void ladder_set_thread_hyb(HybCheck* c, int tier);

int32_t ladder_hyb_prepare(const CpuMesh& high, const LadderParams& p, HybBuild& hb, BuildInfo* info = nullptr);
/* PREVIEW: c->screen, then plan_band per band at `tier` (geo on request). plan[b].preview is the preview pick. */
void ladder_hyb_plan(HybBuild& hb, HybCheck* c, int tier, const ladder_hyb::Margins& mg, ladder_hyb::BandPick plan[ladder_hyb::kBands]);
/* FINAL: walk_band per band (confirm on request); `log` prints the [LADDER-HYB] per-pick lines. */
void ladder_hyb_walk(HybBuild& hb, HybCheck* c, int tier, const ladder_hyb::Margins& mg, ladder_hyb::BandPick plan[ladder_hyb::kBands], bool log);
/* pick[b] = grid level of band b (-1 = HIGH; a frac >= 1 level is HIGH). preview stamps kHybPreview. */
int32_t ladder_hyb_assemble(const HybBuild& hb, const LadderParams& p, int tierWalked, const int8_t pick[ladder_hyb::kBands],
                            bool preview, Ladder& out, BuildInfo* info = nullptr);

/* [lane M GI2 10-10] the GPU service the next ladder_build calls ON THIS THREAD use for step 5b (certificates + flip verdicts);
 * nullptr = the CPU path. ladder_pool's workers set ladder_gpu::engine_service() before each build. Either path's output is a
 * valid entry under the same kOpVersion (the cache key holds no GPU bit, by design: amendment c). */
void ladder_set_thread_gpu(ladder_gpu::Service* s);
/* [P1b lane M 10-11] this thread's GPU-wait hook (ladder_pool's CPU token): ladder_build calls it with true before it blocks on a
 * still-pending GPU ticket and with false after; nullptr = none. It changes only when this thread holds a token, never WHAT is
 * built. ladder_pool sets it around each build. */
void ladder_set_thread_wait_hook(void (*hook)(bool waiting));
/* [GI2 r2] flip faces step 5b decided on the CPU (ladder_gpu::flip_route_cpu, review F1) since start: the ladder summary's gpuRouted */
uint64_t ladder_gpu_routed_faces();
/* [GI2 r4] the bench's skin-term switch for the next ladder_build calls ON THIS THREAD (diagnostic; never set by the engine):
 * 0 = production (skip iff ONE-JOINT), 1 = never skip (the pre-r4 builder: the gate's A arm), 2 = skip on every mesh (the NEG:
 * a multi-joint mesh's stored bytes must change, so the gate's byte-identity check fires). */
void ladder_set_thread_skin_skip(int mode);

/* Serialise to one self-describing blob (8-byte aligned sections). */
std::vector<uint8_t> ladder_pack(const Ladder& L);

/* A validated, zero-copy view into a blob. Returns false on any structural error (bounds, magic, format, prefix
 * bound of every index, monotone prefixV). The view borrows the blob's memory. */
struct View {
    const Header*    hdr = nullptr;
    const LevelRec*  levels = nullptr;
    const FaceRange* faceRanges = nullptr;
    const uint16_t*  perm = nullptr;
    const uint8_t*   vertBytes = nullptr;   /* ladderVerts * hdr->vertexStride bytes, format hdr->vertexFormat */
    const uint16_t*  indices = nullptr;
    const uint16_t*  costCurve = nullptr;   /* nLevels * hdr->curvePoints, or nullptr when the ladder has no curves */
    /* typed access for the decoded-float format (nullptr for any other format) */
    const SkinnedPBRVertex* vertsF32() const {
        return (hdr && hdr->vertexFormat == VF_SKINNED_F32) ? (const SkinnedPBRVertex*)vertBytes : nullptr;
    }
};

/* Resident bytes of a level's prefix at a given vertex stride: VB prefix + this level's own index list. */
inline uint64_t level_vb_bytes(const LevelRec& r, uint32_t stride) { return (uint64_t)r.prefixV * stride; }
inline uint64_t level_ib_bytes(const LevelRec& r) { return (uint64_t)r.indexCount * sizeof(uint16_t); }
bool ladder_view(const uint8_t* blob, size_t len, View& v, const char** why = nullptr);

/* ladderHash / certHash as the builder computes them (exposed for the probe's determinism and blob checks). */
uint64_t ladder_hash(const Ladder& L);
uint64_t ladder_cert_hash(const Ladder& L);
/* paramsHash for a LadderParams without building (the R2 cache key needs it before a build). */
uint64_t ladder_params_hash(const LadderParams& p);

/* The coarsest level that may be drawn at distance dEff (m) on a render target H px high in `tier`
 * (section 4: d_eff >= dCert * H / 1080). Finer is always legal. */
int ladder_level_for(const LevelRec* levels, int nLevels, int tier, double dEff, double H);

/* ================================================================== RUNTIME API for the per-FRAME budget selector
 * Owner ruling 09-23 06:23: FAITHFUL = at most 0.005 % of the FINAL OUTPUT pixels visibly different (CIEDE2000 >= 1)
 * per frame, at the monitor's native resolution; with render-scale / upscaling / frame generation, judge the presented
 * image. The selector sums per-instance costs from the curves below and spends the budget (greedy: most bytes saved per
 * pixel first); the curves are one instance, worst view, max over rest + 3 poses (conservative).
 *
 * SCALING RULE (validated in the R1 memo, section 11):
 *   - resolution: a curve is a function of OUTPUT pixels-per-metre only (the gate measured per-object pixel counts equal
 *     at matched ppm on 1080p and 2160p), so any output height H and vertical fov use ppm = H / (2 tan(fov/2) d_eff);
 *   - render scale s (render height s*H, upscaled to H by the engine's bilinear blit): the region is measured at the RENDER
 *     ppm, s * ppm, and bilinear spreads each differing render pixel over its neighbours: cost_out = (2/s)^2 (C(s*ppm) + 1)
 *     (validated conservative; the naive C/s^2 under-reads up to 6x). Native: 1.5 C + 1 covers the between-sample error.
 *     NOT validated: the FSR RCAS sharpen after the blit (it can only amplify a difference -- measure before enabling it
 *     under the budget) and frame generation (treat a generated frame as costing the same as its source frames). */

/* output pixels per metre for an object at distance dEffM, output height outH, vertical fov vfovRad */
inline double ladder_ppm(double dEffM, double outH, double vfovRad = kCurveVfovRad) {
    return outH / (2.0 * std::tan(0.5 * vfovRad) * (dEffM > 1e-3 ? dEffM : 1e-3));
}
constexpr uint32_t kCostUnknown = 0xFFFFFFFFu;   /* refuse -> the selector draws HIGH: no curve, nearer than the curve's
                                                   * last sample, a saturated sample, or an UNVALIDATED present path */

/* How the frame reaches the monitor. Only VALIDATED paths get a cost (R1 memo sections 11-12); anything else returns
 * kCostUnknown, never a guessed factor:
 *   native            renderScale == 1, UPSCALE_NONE, no frame generation;
 *   bilinear blit     UPSCALE_BILINEAR_BLIT (the engine's vkCmdBlitImage LINEAR path) with 0.5 <= renderScale <= 0.75
 *                     (measured at 0.5 and 0.75), no frame generation.
 * Refused until measured: UPSCALE_RCAS (the FSR RCAS sharpen after the blit), UPSCALE_OTHER, renderScale in (0.75, 1)
 * or < 0.5, renderScale != 1 without an upscaler, and frame generation. */
enum Upscaler : uint8_t { UPSCALE_NONE = 0, UPSCALE_BILINEAR_BLIT = 1, UPSCALE_RCAS = 2, UPSCALE_OTHER = 3 };
struct PresentPath {
    double  renderScale = 1.0;       /* render height / presented height */
    uint8_t upscaler = UPSCALE_NONE;
    bool    frameGeneration = false;
};
bool ladder_present_path_validated(const PresentPath& p);

/* Which margin the cost carries (R1 memo section 12, calibrated on 173 meshes, verified on 60 held-out meshes):
 *   COST_FRAME (default)   for a per-FRAME SUM (the owner's budget): native ceil(1.05 C), bilinear ceil((C + 2) / s^2).
 *                          Held-out: crowd sums >= actual in >= 99.9 % of random and cheapest-first crowds of 10 and 50;
 *                          median over-read 1.7x native, 1.5x (s 0.75) / 2.2x (s 0.5).
 *   COST_PER_INSTANCE      each instance alone never under-reads (100 % held-out): native ceil(1.5 C') + 1, bilinear
 *                          ceil((2/s)^2 (C' + 1)); C' = the larger bracketing sample. Over-reads 2.5x / 4-6x median.
 *   COST_RAW               C / s^2, for pricing only (under-reads upscaled paths).
 * C = the curve sample AT OR ABOVE the query render ppm (s * ppmOut): never an interpolation downward. */
enum CostRule : uint8_t { COST_FRAME = 0, COST_PER_INSTANCE = 1, COST_RAW = 2 };

/* Visibly different OUTPUT pixels of drawing `level` instead of HIGH, one instance. Level 0 = 0. */
uint32_t ladder_level_cost_px(const View& v, int level, double ppmOut, const PresentPath& path = PresentPath(),
                              CostRule rule = COST_FRAME);
/* The coarsest level whose cost is <= maxPx (0 = HIGH): the per-instance convenience for a fixed allowance. */
int ladder_coarsest_within(const View& v, double ppmOut, const PresentPath& path, uint32_t maxPx, CostRule rule = COST_PER_INSTANCE);
/* The frame budget in output pixels for a W x H presented frame (the owner's 0.005 %). */
inline uint32_t ladder_frame_budget_px(uint32_t outW, uint32_t outH, double fraction = 5.0e-5) {
    return (uint32_t)((double)outW * (double)outH * fraction);
}

}  // namespace ladder
