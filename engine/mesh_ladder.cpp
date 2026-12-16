/* mesh_ladder.cpp -- R1: LadderBuild(CpuMesh) -> Ladder / blob. See mesh_ladder.h and
 * memory/_OPUS55_RESIDENCY_DESIGN_2026-09-22.md section 1 (build steps 1-9).
 *
 * Steps (numbers are the design's):
 *   1  exact-attribute weld: vertices whose full 84-byte records are bit-identical share one index. Lossless by
 *      construction (a triangle's three records are unchanged), so level 0 stays bitwise HIGH.
 *   2-4 the operator's delete-only, phased collapse sequence (simplify_qem_sequence, qemop lane): FAITHFUL guards
 *      until no collapse is legal, then LOSSY's, then AGGRESSIVE's; one order serves every tier.
 *   5  level cuts at the x2 colour-error targets inside each phase + each phase's floor; a level must save >= 10 %
 *      of the finer kept level's vertices; K <= 8.
 *   6  permutation: vertices ordered by the coarsest level that still uses them, then reverse removal order, so
 *      level L's vertices are exactly the prefix [0, prefixV_L); every level IB rewritten in that numbering,
 *      triangles grouped by face in source order.
 *   7  coarse-first index storage with (first, count) per level per face (zero-count slots kept).
 *   8  certification: the PROXY d_cert (epsColor at tau px, 1080p) until R1b's image certification.
 *   9  header, perm[src] -> ladder, ladderHash / certHash / paramsHash.
 */
#include "mesh_ladder.h"

#if defined(__has_include)
#if __has_include("mesh_decimate.h")
#include "mesh_decimate.h"   /* r71_genlod_tier_params: the operator lane's tier table */
#define LADDER_HAVE_TIER_TABLE 1
#endif
#endif
#include "mesh_decode.h"     /* CpuMesh */
#include "mesh_simplify.h"   /* simplify_qem_sequence */
#include "fidelity_raster.h" /* Surf / Bvh / ptSegDist2: the gate's exact nearest-triangle queries (step 5b) */
#include "ladder_gpu.h"      /* [lane M GI2 10-10] step 5b on the builder-GPU lane */
#include "diag_waits.h"      /* [GI2 r8 DIAG, throwaway] the GPU-job wait below joins the blocking-call trace */

#include <algorithm>
#include <chrono>
#include <atomic>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <exception>
#include <future>
#include <limits>
#include <string>
#include <unordered_map>

namespace ladder {
namespace {

/* ------------------------------------------------------------------ hashing (deterministic, 64-bit) */
struct Hasher {
    uint64_t h = 0x9E3779B97F4A7C15ull;
    static uint64_t mix(uint64_t x) {
        x ^= x >> 30; x *= 0xBF58476D1CE4E5B9ull;
        x ^= x >> 27; x *= 0x94D049BB133111EBull;
        x ^= x >> 31; return x;
    }
    void word(uint64_t w) { h = mix(h ^ (w + 0x9E3779B97F4A7C15ull + (h << 6) + (h >> 2))); }
    void bytes(const void* p, size_t n) {
        const uint8_t* b = (const uint8_t*)p;
        size_t i = 0;
        for (; i + 8 <= n; i += 8) { uint64_t w; std::memcpy(&w, b + i, 8); word(w); }
        uint64_t t = 0; int s = 0;
        for (; i < n; ++i, s += 8) t |= (uint64_t)b[i] << s;
        word(t ^ ((uint64_t)n << 56));
    }
    template <class T> void pod(const T& v) { bytes(&v, sizeof(T)); }
};

double msSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}

/* [review hardening 10-14] the two-sided certificate fold FAILS CLOSED: a NaN side (std::max drops it when it is the second
 * argument, and the later max against execRestMax drops it again) makes the level illegal (+inf), never quietly the
 * one-sided bound. Finite sides: exactly std::max (the float -> double widening is exact and monotone). */
double certFold(double a, double b) {
    return (std::isfinite(a) && std::isfinite(b)) ? std::max(a, b) : std::numeric_limits<double>::infinity();
}

/* hash of one vertex record, for the weld's sort */
uint64_t recHash(const SkinnedPBRVertex& v) { Hasher h; h.bytes(&v, sizeof(v)); return h.h; }

struct Cut { uint32_t s = 0; uint8_t flags = 0; };

thread_local ladder_gpu::Service* t_gpu = nullptr;   /* [GI2] ladder_set_thread_gpu */
thread_local int t_skinSkip = 0;                      /* [GI2 r4] ladder_set_thread_skin_skip (the bench's A/B + NEG only) */
thread_local void (*t_waitHook)(bool) = nullptr;      /* [P1b] ladder_set_thread_wait_hook */
/* [P1b lane M 10-11] around a GPU ticket wait: the hook releases this thread's CPU token (true) and re-acquires it (false).
 * Only when a result is still pending; WHAT is built never depends on it. */
struct GpuWaitScope {
    bool on;
    explicit GpuWaitScope(bool pending) : on(pending && t_waitHook != nullptr) { if (on) t_waitHook(true); }
    ~GpuWaitScope() { if (on) t_waitHook(false); }
};
std::atomic<uint64_t> g_gpuFallbacks{ 0 };           /* [GI2] loud, rate-limited: any non-zero is a bug ticket */
std::atomic<uint64_t> g_gpuRoutedCpu{ 0 };           /* [GI2 r2] flip faces decided on the CPU by flip_route_cpu (review F1) */

}  // namespace

void ladder_set_thread_gpu(ladder_gpu::Service* s) { t_gpu = s; }
uint64_t ladder_gpu_routed_faces() { return g_gpuRoutedCpu.load(std::memory_order_relaxed); }
void ladder_set_thread_skin_skip(int mode) { t_skinSkip = mode; }
void ladder_set_thread_wait_hook(void (*hook)(bool waiting)) { t_waitHook = hook; }

void phase_params(int tier, bool& rim, double& skinL1Max, double& normalCosMin, double& flipCosMin, double& normalTol) {
#ifdef LADDER_HAVE_TIER_TABLE
    const R71TierParams tp = r71_genlod_tier_params(tier == TIER_FAITHFUL ? R71_TIER_FAITHFUL
                                                  : tier == TIER_LOSSY    ? R71_TIER_LOSSY
                                                                          : R71_TIER_AGGRESSIVE);
    rim = tp.rimBand1;
    skinL1Max = tp.skinL1Max;
    normalCosMin = tp.normalCosMin;
    flipCosMin = tp.flipCosMin;
    normalTol = tp.normalTol;
#else
    /* A tree without the operator lane's tier table (master, for the R1c in-process measurement): the same rows,
     * copied from mesh_decimate.cpp r71_genlod_tier_params at qemop d100b102. paramsHash covers the values, so a
     * drift between the two copies changes the cache key instead of silently mixing ladders. */
    switch (tier) {
        case TIER_FAITHFUL:   rim = false; skinL1Max = 0.1; normalCosMin = 0.0; flipCosMin = 0.5; normalTol = 0.02; break;
        case TIER_LOSSY:      rim = true;  skinL1Max = 0.2; normalCosMin = 0.0; flipCosMin = 0.3; normalTol = 0.1;  break;
        default:              rim = true;  skinL1Max = 0.5; normalCosMin = 0.0; flipCosMin = 0.3; normalTol = 0.0;  break;
    }
#endif
}

static uint64_t paramsHashOf(const LadderParams& p, uint32_t opVersion) {
    Hasher h;
    h.pod(kFormat); h.pod(opVersion);
    h.pod(p.weld); h.pod(p.maxLevels); h.pod(p.minSaving); h.pod(p.epsMaxM); h.pod(p.shadowEpsM); h.pod(p.nTargets);
    for (int i = 0; i < p.nTargets && i < kMaxTargets; ++i) h.pod(p.targetsM[i]);
    for (int t = 0; t < kNumTiers; ++t) h.pod(p.proxyTauPx[t]);
    h.pod(p.selectionTiers);
    for (int t = 0; t < kNumTiers; ++t) { h.pod(p.proxyNormalChordMax[t]); h.pod(p.proxySkinL1Max[t]); }
    for (int t = 0; t < kNumTiers; ++t) h.pod(p.phaseCapM[t]);
    for (int t = 0; t < kNumTiers; ++t) {
        const LadderParams::PhaseOverride& o = p.phaseOverride[t];
        h.pod(o.on);
        if (o.on) { h.pod(o.rim); h.pod(o.skinL1Max); h.pod(o.normalCosMin); h.pod(o.flipCosMin); h.pod(o.normalTol); }
    }
    for (int t = 0; t < kNumTiers; ++t) {
        bool rim; double a, b, c, d;
        phase_params(t, rim, a, b, c, d);
        h.pod(rim); h.pod(a); h.pod(b); h.pod(c); h.pod(d);
    }
    const SimplifyParams sp;   /* the operator defaults the sequence runs with */
    h.pod(sp.areaSlack); h.pod(sp.areaWeight); h.pod(sp.areaTol); h.pod(sp.areaBarrierWeight); h.pod(sp.areaBarrierStart);
    h.pod(sp.spikeK); h.pod(sp.minEdgeLen); h.pod(sp.reseed); h.pod(sp.boundaryPlanes); h.pod(sp.lockSeams);
    h.pod(sp.uvSlide);
    /* [review D3 10-14] the operator defaults the first 11 missed: flipping one now changes the key (params=82f0a85a1bfae4f6
     * -> b27aa70d7a55ce6f at kOpVersion 5) instead of silently serving ladders built under the old rule from cache. */
    h.pod(sp.allowBoundaryVertexRemoval); h.pod(sp.foldPlanes); h.pod(sp.foldCos);
    h.pod(sp.boundarySurvivorCollapse); h.pod(sp.seamPairCollapse);
    if (opVersion >= 6) {   /* (b1) HYB3: the operator, the grid, the bands and the decision rules are part of the key */
        const qd_operator::Params qp;
        h.pod(qp.lambdaN); h.pod(qp.kBorder); h.pod(qp.kSeam); h.pod(qp.skinL1); h.pod(qp.uvW); h.pod(kHybMx);
        h.pod(ladder_hyb::kInterfaceVersion); h.pod(ladder_hyb::kGridFrac); h.pod(ladder_hyb::kBandM); h.pod(kHybStaticBandPx);
        h.pod(ladder_hyb::kBar); h.pod(ladder_hyb::kMarginDefault); h.pod(kHybTierPreDiv);
        h.pod(kHybCertRev);   /* [ON1 A3] a stored cert value changed (9744191bd) with no operator change */
    }
    return h.h;
}

uint64_t ladder_params_hash(const LadderParams& p) { return paramsHashOf(p, kOpVersion); }

uint64_t ladder_hash(const Ladder& L) {
    Hasher h;
    h.pod(L.hdr.nLevels); h.pod(L.hdr.nFaces); h.pod(L.hdr.ladderVerts); h.pod(L.hdr.indicesTotal);
    h.pod(L.hdr.vertexFormat); h.pod(L.hdr.vertexStride);
    for (const LevelRec& r : L.levels) { h.pod(r.prefixV); h.pod(r.indexFirst); h.pod(r.indexCount); h.pod(r.stepCount); h.pod(r.tierClass); }
    h.bytes(L.faceRanges.data(), L.faceRanges.size() * sizeof(FaceRange));
    h.bytes(L.verts.data(), L.verts.size() * sizeof(SkinnedPBRVertex));
    h.bytes(L.indices.data(), L.indices.size() * sizeof(uint16_t));
    return h.h;
}

uint64_t ladder_cert_hash(const Ladder& L) {
    Hasher h;
    for (const LevelRec& r : L.levels) {
        h.pod(r.flags); h.pod(r.phase); h.pod(r.epsColor); h.pod(r.epsRest); h.pod(r.epsPosed); h.pod(r.geoMax);
        h.pod(r.slideMax); h.pod(r.normalChord); h.pod(r.skinL1);
        for (int t = 0; t < kNumTiers; ++t) h.pod(r.dCert[t]);
        h.pod(r.certSource);
    }
    h.pod(L.hdr.curvePoints); h.pod(L.hdr.curveFlags); h.pod(L.hdr.curvePpm0); h.pod(L.hdr.curvePpmStep);
    h.bytes(L.costCurve.data(), L.costCurve.size() * sizeof(uint16_t));
    return h.h;
}

namespace {
/* step 0 (input checks + submesh ranges) and step 1 (the exact-attribute weld), shared by ladder_build_v5 and
 * ladder_hyb_prepare (moved here unchanged from the v5 builder, 10-17). */
struct SrcPrep {
    std::vector<int32_t> fStart, fCount, srcToWeld;
    std::vector<SkinnedPBRVertex> WV;
    std::vector<uint16_t> WI;
    uint32_t nFaces = 0;
};
int32_t prepSource(const CpuMesh& high, const LadderParams& p, BuildInfo& I, SrcPrep& S) {
    if (!high.isRigged) return BUILD_NOT_RIGGED;
    const std::vector<SkinnedPBRVertex>& SV = high.rigVerts;
    const std::vector<uint16_t>& SI = high.idx;
    const uint32_t nSrcV = (uint32_t)SV.size();
    I.srcVerts = nSrcV;
    I.srcTris = (uint32_t)(SI.size() / 3);
    if (nSrcV < 4 || SI.size() < 3) return BUILD_EMPTY;
    if (nSrcV > 65535) return BUILD_TOO_MANY_VERTS;
    if (ladder_src_refused(nSrcV, (uint64_t)SI.size())) return BUILD_TOO_MANY_VERTS;   /* [review C#5] hostile / oversized */

    /* ---- faces (submesh ranges) ---- */
    std::vector<int32_t>& fStart = S.fStart;
    std::vector<int32_t>& fCount = S.fCount;
    if (high.ranges.empty()) { fStart.push_back(0); fCount.push_back((int32_t)(SI.size() - SI.size() % 3)); }
    else {
        for (const MeshBuffersRange_C& r : high.ranges) {
            if (r.start_index < 0 || r.index_count < 0 || (r.index_count % 3) != 0 ||
                (size_t)r.start_index + (size_t)r.index_count > SI.size()) return BUILD_BAD_RANGES;
            fStart.push_back(r.start_index); fCount.push_back(r.index_count);
        }
    }
    const uint32_t nFaces = S.nFaces = (uint32_t)fStart.size();
    if (nFaces == 0 || nFaces > 0xFFFF) return BUILD_BAD_RANGES;
    for (uint32_t f = 0; f < nFaces; ++f)
        for (int32_t k = 0; k < fCount[f]; ++k)
            if (SI[(size_t)fStart[f] + k] >= nSrcV) return BUILD_BAD_RANGES;

    /* ---- step 1: exact-attribute weld over the REFERENCED source vertices ---- */
    std::vector<uint8_t> referenced(nSrcV, 0);
    for (uint32_t f = 0; f < nFaces; ++f)
        for (int32_t k = 0; k < fCount[f]; ++k) referenced[SI[(size_t)fStart[f] + k]] = 1;
    /* NON-FINITE INPUT IS REFUSED (property suite: one NaN disables every guard around it). */
    for (uint32_t i = 0; i < nSrcV; ++i) {
        if (!referenced[i]) continue;
        const SkinnedPBRVertex& v = SV[i];
        bool ok = true;
        for (int k = 0; k < 3; ++k) ok = ok && std::isfinite(v.pos[k]) && std::isfinite(v.normal[k]);
        for (int k = 0; k < 2; ++k) ok = ok && std::isfinite(v.texCoord[k]);
        for (int k = 0; k < 4; ++k) ok = ok && std::isfinite(v.tangent[k]) && std::isfinite(v.jointWeights[k]);
        if (!ok) return BUILD_NONFINITE;
    }
    std::vector<int32_t>& srcToWeld = S.srcToWeld;
    srcToWeld.assign(nSrcV, -1);
    std::vector<SkinnedPBRVertex>& WV = S.WV;
    {
        std::vector<std::pair<uint64_t, uint32_t>> keyed;
        keyed.reserve(nSrcV);
        for (uint32_t i = 0; i < nSrcV; ++i) if (referenced[i]) keyed.push_back({ p.weld ? recHash(SV[i]) : (uint64_t)i, i });
        /* equal records are grouped by (hash, then source index); the group's FIRST source index names it */
        std::sort(keyed.begin(), keyed.end());
        std::vector<int32_t> repOf(nSrcV, -1);
        size_t g = 0;
        while (g < keyed.size()) {
            size_t e = g + 1;
            while (e < keyed.size() && keyed[e].first == keyed[g].first) ++e;
            /* inside one hash bucket, records may still differ (a collision): split by exact bytes */
            for (size_t a = g; a < e; ++a) {
                const uint32_t ia = keyed[a].second;
                if (repOf[ia] >= 0) continue;
                repOf[ia] = (int32_t)ia;
                if (!p.weld) continue;
                for (size_t b = a + 1; b < e; ++b) {
                    const uint32_t ib = keyed[b].second;
                    if (repOf[ib] < 0 && std::memcmp(&SV[ia], &SV[ib], sizeof(SkinnedPBRVertex)) == 0) repOf[ib] = (int32_t)ia;
                }
            }
            g = e;
        }
        /* weld numbering in SOURCE order of the representatives (deterministic, thread-independent) */
        for (uint32_t i = 0; i < nSrcV; ++i) {
            if (!referenced[i] || repOf[i] != (int32_t)i) continue;
            srcToWeld[i] = (int32_t)WV.size();
            WV.push_back(SV[i]);
        }
        for (uint32_t i = 0; i < nSrcV; ++i) if (referenced[i] && repOf[i] != (int32_t)i) srcToWeld[i] = srcToWeld[(uint32_t)repOf[i]];
    }
    const uint32_t W = (uint32_t)WV.size();
    I.weldVerts = W;
    if (W < 4) return BUILD_EMPTY;
    std::vector<uint16_t>& WI = S.WI;
    WI.assign(SI.size(), 0);
    for (size_t k = 0; k < SI.size(); ++k) WI[k] = (SI[k] < nSrcV && referenced[SI[k]]) ? (uint16_t)srcToWeld[SI[k]] : 0;
    return BUILD_OK;
}
}  // namespace

int32_t ladder_build_v5(const CpuMesh& high, const LadderParams& p, Ladder& out, BuildInfo* info) {
    const auto t0 = std::chrono::steady_clock::now();
    BuildInfo localInfo;
    BuildInfo& I = info ? *info : localInfo;
    I = BuildInfo();
    out = Ladder();
    auto fail = [&](int32_t st) { I.status = st; out = Ladder(); I.msTotal = msSince(t0); return st; };

    SrcPrep S;
    if (const int32_t st = prepSource(high, p, I, S); st != BUILD_OK) return fail(st);
    const std::vector<uint16_t>& SI = high.idx;
    const uint32_t nSrcV = (uint32_t)high.rigVerts.size();
    const std::vector<int32_t>& fStart = S.fStart;
    const std::vector<int32_t>& fCount = S.fCount;
    const std::vector<int32_t>& srcToWeld = S.srcToWeld;
    const std::vector<SkinnedPBRVertex>& WV = S.WV;
    const std::vector<uint16_t>& WI = S.WI;
    const uint32_t nFaces = S.nFaces;
    const uint32_t W = (uint32_t)WV.size();
    I.msWeld = msSince(t0);

    /* ---- steps 2-4: the operator's phased delete-only sequence ---- */
    const auto tOp = std::chrono::steady_clock::now();
    /* operator phases: selectionTiers = [SAFETY (the LOSSY tier row) -> class 0, AGGRESSIVE -> class 2];
     * legacy = [FAITHFUL -> 0, LOSSY -> 1, AGGRESSIVE -> 2]. Caps and overrides are indexed by OPERATOR phase. */
    const int nOp = p.selectionTiers ? 2 : 3;
    const int phaseRow[3]   = { p.selectionTiers ? (int)TIER_LOSSY : (int)TIER_FAITHFUL, p.selectionTiers ? (int)TIER_AGGRESSIVE : (int)TIER_LOSSY, (int)TIER_AGGRESSIVE };
    const int phaseClass[3] = { 0, p.selectionTiers ? 2 : 1, 2 };
    SimplifyPhase ph[3];
    for (int t = 0; t < nOp; ++t) {
        phase_params(phaseRow[t], ph[t].allowBoundaryEdgeCollapse, ph[t].skinL1Max, ph[t].normalCosMin, ph[t].flipCosMin,
                     ph[t].normalTol);
        ph[t].maxErrWorld = (double)p.phaseCapM[t];   /* 0 = no cap: the phase runs until its guards allow nothing */
        const LadderParams::PhaseOverride& o = p.phaseOverride[t];
        if (o.on) {
            ph[t].allowBoundaryEdgeCollapse = o.rim; ph[t].skinL1Max = o.skinL1Max; ph[t].normalCosMin = o.normalCosMin;
            ph[t].flipCosMin = o.flipCosMin; ph[t].normalTol = o.normalTol;
        }
    }
    SimplifyParams base;
    base.phases = ph;
    base.nPhases = (uint32_t)nOp;
    std::vector<SimplifyStep> steps;
    simplify_qem_sequence(WV, WI, fStart.data(), fCount.data(), nFaces, base, steps);
    I.topologyViolation = simplify_last_stats().topologyViolation;
    I.msOperator = msSince(tOp);
    if (simplify_last_stats().cancelled) return fail(BUILD_CANCELLED);   /* [BUDGET] the caller retries it later */
    if (I.topologyViolation != 0) return fail(BUILD_TOPOLOGY);
    const uint32_t N = (uint32_t)steps.size();
    I.steps = N;
    for (const SimplifyStep& s : steps) if (s.phase < 3) ++I.stepsPhase[s.phase];
    const auto tAs = std::chrono::steady_clock::now();

    if (simplify_cancel_poll()) return fail(BUILD_CANCELLED);   /* [BUDGET] step boundary */
    /* ---- step 5: level cuts ---- */
    auto eColor = [&](uint32_t s) -> double {   /* s = number of steps applied (1..N) */
        const SimplifyStep& st = steps[s - 1];
        return std::max((double)st.execRestMax, (double)st.slideMax);
    };
    uint32_t lastInPhase[3] = { 0, 0, 0 };
    for (uint32_t s = 1; s <= N; ++s)
        for (int q = steps[s - 1].phase; q < nOp; ++q) lastInPhase[q] = s;
    std::vector<Cut> cands;
    auto lastWithin = [&](uint32_t hi, double lim) -> uint32_t {   /* largest s <= hi with eColor(s) <= lim */
        uint32_t lo = 0, h = hi;                                      /* eColor is monotone: binary search */
        while (lo < h) { const uint32_t m = lo + (h - lo + 1) / 2; if (eColor(m) <= lim) lo = m; else h = m - 1; }
        return lo;
    };
    for (int q = 0; q < nOp; ++q) {
        const uint32_t hi = lastInPhase[q];
        if (hi == 0) continue;
        const bool phaseHasSteps = (q == 0) ? true : (lastInPhase[q] != lastInPhase[q - 1]);
        for (int t = 0; t < p.nTargets && t < kMaxTargets; ++t) {
            const uint32_t s = lastWithin(hi, (double)p.targetsM[t]);
            if (s > 0) cands.push_back({ s, 0 });
        }
        if (phaseHasSteps && eColor(hi) <= (double)p.epsMaxM) cands.push_back({ hi, LEVEL_PHASE_FLOOR });
    }
    {   /* the shadow cut: coarsest step whose posed bound is within the shadow texel budget */
        uint32_t lo = 0, h = N;
        while (lo < h) { const uint32_t m = lo + (h - lo + 1) / 2; if ((double)steps[m - 1].posedMax <= (double)p.shadowEpsM) lo = m; else h = m - 1; }
        if (lo > 0 && eColor(lo) <= (double)p.epsMaxM) cands.push_back({ lo, 0 });
    }
    /* SEAM PAIRS (qemop A5 part 2): a step with pairNext = 1 and the step after it are ONE atomic collapse of the two
     * wedges of a seam. A level cut between them would leave one wedge collapsed and its twin in place: a crack along the
     * seam that no deviation oracle sees (the twin still sits exactly on the original surface). Every cut backs off to
     * the boundary before such a pair. */
    for (Cut& c : cands)
        while (c.s > 0 && steps[c.s - 1].pairNext) --c.s;
    cands.erase(std::remove_if(cands.begin(), cands.end(), [](const Cut& c) { return c.s == 0; }), cands.end());
    std::sort(cands.begin(), cands.end(), [](const Cut& a, const Cut& b) { return a.s < b.s; });
    {
        std::vector<Cut> u;
        for (const Cut& c : cands) {
            if (!u.empty() && u.back().s == c.s) u.back().flags |= c.flags;
            else u.push_back(c);
        }
        cands.swap(u);
    }
    I.candidates = (uint32_t)cands.size();

    /* live (non-degenerate-face) vertex count: each step removes exactly one of them */
    uint32_t W0live = 0;
    {
        std::vector<uint8_t> live(W, 0);
        for (uint32_t f = 0; f < nFaces; ++f)
            for (int32_t k = 0; k + 2 < fCount[f]; k += 3) {
                const size_t b = (size_t)fStart[f] + k;
                const uint16_t a = WI[b], c = WI[b + 1], d = WI[b + 2];
                if (a == c || c == d || a == d) continue;
                live[a] = live[c] = live[d] = 1;
            }
        for (uint32_t i = 0; i < W; ++i) W0live += live[i];
    }
    struct Kept { uint32_t s; uint8_t flags; double V; };
    std::vector<Kept> kept;
    kept.push_back({ 0u, (uint8_t)0, (double)W });
    const double keepFrac = 1.0 - (double)p.minSaving;
    for (const Cut& c : cands) {
        const double Vc = (double)W0live - (double)c.s;
        if (Vc <= keepFrac * kept.back().V) kept.push_back({ c.s, c.flags, Vc });
        else if ((c.flags & LEVEL_PHASE_FLOOR) && kept.size() > 1 && !(kept.back().flags & LEVEL_PHASE_FLOOR))
            kept.back() = { c.s, c.flags, Vc };   /* a tier's floor replaces the finer non-floor level it crowds */
    }
    const int maxLv = std::max(1, std::min(p.maxLevels, kMaxLevels));
    while ((int)kept.size() > maxLv) {
        /* drop the interior level whose removal leaves the smallest combined step (floors last) */
        int best = -1; double bestR = 1e300; bool bestFloor = true;
        for (size_t i = 1; i + 1 < kept.size(); ++i) {
            const bool fl = (kept[i].flags & LEVEL_PHASE_FLOOR) != 0;
            const double r = kept[i - 1].V / std::max(1.0, kept[i + 1].V);
            if ((bestFloor && !fl) || (fl == bestFloor && r < bestR)) { best = (int)i; bestR = r; bestFloor = fl; }
        }
        if (best < 0) break;
        kept.erase(kept.begin() + best);
    }
    uint32_t K = (uint32_t)kept.size();   /* not const: step 5b may drop invalid levels */
    for (const SimplifyStep& st : steps) I.seamPairSteps += st.pairNext ? 1u : 0u;
    for (uint32_t L = 1; L < K; ++L) if (steps[kept[L].s - 1].pairNext) ++I.pairCutViolations;

    /* ---- level index lists in WELD space: removed indices replaced by their survivor chain ---- */
    std::vector<int32_t> rep(W);
    for (uint32_t i = 0; i < W; ++i) rep[i] = (int32_t)i;
    auto find = [&](int32_t x) {
        int32_t r = x;
        while (rep[r] != r) r = rep[r];
        while (rep[x] != r) { const int32_t n = rep[x]; rep[x] = r; x = n; }
        return r;
    };
    std::vector<uint32_t> removalStep(W, N + 1);
    std::vector<std::vector<uint16_t>> lvIdx(K);                  /* weld space, face-grouped */
    std::vector<std::vector<int32_t>> lvFaceCount(K, std::vector<int32_t>(nFaces, 0));
    std::vector<std::vector<int32_t>> lvAnc(K);   /* per level triangle: the index of its SOURCE triangle's first corner in WI */
    uint32_t applied = 0;
    for (uint32_t L = 0; L < K; ++L) {
        const uint32_t s = kept[L].s;
        for (; applied < s; ++applied) {
            const SimplifyStep& st = steps[applied];
            rep[st.removed] = st.survivor;
            removalStep[st.removed] = applied + 1;
        }
        std::vector<uint16_t>& ib = lvIdx[L];
        for (uint32_t f = 0; f < nFaces; ++f) {
            const size_t before = ib.size();
            for (int32_t k = 0; k + 2 < fCount[f]; k += 3) {
                const size_t b = (size_t)fStart[f] + k;
                if (L == 0) { ib.push_back(WI[b]); ib.push_back(WI[b + 1]); ib.push_back(WI[b + 2]); lvAnc[L].push_back((int32_t)b); continue; }
                const int32_t a = find(WI[b]), c = find(WI[b + 1]), d = find(WI[b + 2]);
                if (a == c || c == d || a == d) continue;
                ib.push_back((uint16_t)a); ib.push_back((uint16_t)c); ib.push_back((uint16_t)d);
                lvAnc[L].push_back((int32_t)b);
            }
            lvFaceCount[L][f] = (int32_t)(ib.size() - before);
        }
    }
    for (; applied < N; ++applied) removalStep[steps[applied].removed] = applied + 1;

    if (simplify_cancel_poll()) return fail(BUILD_CANCELLED);   /* [BUDGET] step boundary */
    /* ---- step 5b: VALIDATE every level against the ORIGINAL surface (property suite P9, 09-22 21:2x) ----
     * (1) CERTIFIED TWO-SIDED REST ERROR. The operator's execRest is one-sided (every original VERTEX re-projected onto
     *     the simplified fan); the suite measured a level surface lying 2.7x farther from the original than that. Both
     *     directions are certified here by lattice sampling: each triangle of A is sampled at barycentric step
     *     (longest edge / n), the exact distance to B comes from a BVH, and because the distance field is 1-Lipschitz,
     *     d(x) <= d(q) + rho for every point x of that triangle (rho = (longest edge / n) / sqrt(3), the lattice covering
     *     radius). Certificate = max over triangles of (sampled max + rho). A point whose Lipschitz upper bound (the
     *     previous point's distance + the step) cannot raise the certificate is not queried.
     * (2) FLIPS. A level face whose normal opposes BOTH its own ancestor (the source face it derives from) AND the
     *     nearest original face at its centroid is flipped; a level with any flipped face is dropped (each level is a
     *     standalone mesh, so coarser levels are validated on their own).
     * epsRest := max(execRest, both directions) and epsPosed moves by the same amount (posed = rest + skin term). */
    std::vector<double> certRest(K, 0.0), skinInterp(K, 0.0);
    /* [review C#5 10-14] only when there is a coarser level to validate. With K == 1 every loop below is empty and the
     * compaction keeps level 0 with certRest/skinInterp 0: skipping the S0 copy, the double BVH, flipMemo and live0 changes
     * no output byte (only BuildInfo::skinSkipped, a witness, stays 0). */
    if (K > 1) {
        namespace fr = fidelity_raster;
        fr::Surf S0;
        S0.v.resize((size_t)W * 3);
        for (uint32_t i = 0; i < W; ++i) for (int k = 0; k < 3; ++k) S0.v[3 * (size_t)i + k] = (double)WV[i].pos[k];
        for (size_t k = 0; k + 2 < lvIdx[0].size(); k += 3) {
            const uint16_t a = lvIdx[0][k], b = lvIdx[0][k + 1], c = lvIdx[0][k + 2];
            if (a == b || b == c || a == c) continue;
            S0.t.push_back(a); S0.t.push_back(b); S0.t.push_back(c);
        }
        fr::Bvh B0;
        B0.build(S0);
        auto triN = [&](int ia, int ib, int ic, double* n) {
            const double* A = &S0.v[3 * (size_t)ia]; const double* B = &S0.v[3 * (size_t)ib]; const double* C = &S0.v[3 * (size_t)ic];
            const double u[3] = { B[0] - A[0], B[1] - A[1], B[2] - A[2] }, w[3] = { C[0] - A[0], C[1] - A[1], C[2] - A[2] };
            fr::cross3(u, w, n);
        };
        /* fr::Bvh::nearest2's traversal, also returning the triangle that attains the minimum (bestF keeps its input
         * when no triangle is strictly below `best`). */
        auto nearestTri = [](const fr::Bvh& B, const double* p, double best, int& bestF) -> double {
            if (B.nodes.empty()) return best;
            const std::vector<double>& V = B.m->v;
            const std::vector<int>& T = B.m->t;
            int stack[128];
            int sp = 0;
            stack[sp++] = 0;
            while (sp > 0) {
                const fr::Bvh::Node& n = B.nodes[(size_t)stack[--sp]];
                if (fr::Bvh::boxDist2(n, p) >= best) continue;
                if (n.count > 0) {
                    for (int i = n.start; i < n.start + n.count; ++i) {
                        const int f = B.tris[(size_t)i];
                        const double d2 = fr::ptTriDist2(p, &V[3 * (size_t)T[3 * (size_t)f]], &V[3 * (size_t)T[3 * (size_t)f + 1]],
                                                         &V[3 * (size_t)T[3 * (size_t)f + 2]]);
                        if (d2 < best) { best = d2; bestF = f; }
                    }
                    continue;
                }
                const double dl = fr::Bvh::boxDist2(B.nodes[(size_t)n.left], p), dr = fr::Bvh::boxDist2(B.nodes[(size_t)n.right], p);
                if (sp + 2 > 128) continue;
                if (dl < dr) {
                    if (dr < best) stack[sp++] = n.right;
                    if (dl < best) stack[sp++] = n.left;
                } else {
                    if (dl < best) stack[sp++] = n.left;
                    if (dr < best) stack[sp++] = n.right;
                }
            }
            return best;
        };
        /* One direction's lattice plan: each triangle's longest edge and subdivision n (<= 8; past `cap` samples the target
         * covering radius grows). [GI1 10-10] shared by directed() and the GPU path, so both sample the same points. */
        auto planLattice = [&](const std::vector<int>& At, double rhoTarget, size_t cap, std::vector<int>& nsub, std::vector<double>& edge) {
            const size_t nt = At.size() / 3;
            nsub.assign(nt, 1);
            edge.assign(nt, 0.0);
            for (size_t f = 0; f < nt; ++f) {
                const double* a = &S0.v[3 * (size_t)At[3 * f]]; const double* b = &S0.v[3 * (size_t)At[3 * f + 1]];
                const double* c = &S0.v[3 * (size_t)At[3 * f + 2]];
                edge[f] = std::sqrt(std::max(fr::ptSegDist2(a, b, b), std::max(fr::ptSegDist2(b, c, c), fr::ptSegDist2(c, a, a))));
            }
            for (int pass = 0; pass < 8; ++pass) {
                size_t total = 0;
                for (size_t f = 0; f < nt; ++f) {
                    const int n = (rhoTarget > 0.0) ? (int)std::ceil(edge[f] / (rhoTarget * std::sqrt(3.0))) : 1;
                    nsub[f] = std::max(1, std::min(n, 8));
                    total += (size_t)(nsub[f] + 1) * (size_t)(nsub[f] + 2) / 2;
                }
                if (total <= cap) break;
                rhoTarget *= std::sqrt((double)total / (double)cap) * 1.05;
            }
        };
        auto directed = [&](const std::vector<int>& At, const fr::Bvh& BB, double rhoTarget, size_t cap) -> double {
            const size_t nt = At.size() / 3;
            std::vector<int> nsub;
            std::vector<double> edge;
            planLattice(At, rhoTarget, cap, nsub, edge);
            /* [SPEED 09-23] The previous point's NEAREST TRIANGLE bounds this point's distance (one point-triangle
             * distance, no traversal): a point whose bound cannot raise the certificate is skipped, and a queried point
             * searches under that tight bound. The certificate is the same maximum: a skipped point's computed distance
             * (a minimum over a set containing that triangle) is <= the bound, and a queried point's distance is the
             * minimum of the same computed values. */
            const std::vector<double>& BV = BB.m->v;
            const std::vector<int>& BT = BB.m->t;
            double cert = 0.0, prevD = -1.0, prevP[3] = { 0, 0, 0 };
            int prevF = -1;
            for (size_t f = 0; f < nt; ++f) {
                if ((f & 255) == 0 && simplify_cancel_poll()) break;   /* [BUDGET] sticky cancel: the caller returns CANCELLED */
                const double* a = &S0.v[3 * (size_t)At[3 * f]]; const double* b = &S0.v[3 * (size_t)At[3 * f + 1]];
                const double* c = &S0.v[3 * (size_t)At[3 * f + 2]];
                const int n = nsub[f];
                const double rho = (edge[f] / (double)n) / std::sqrt(3.0);
                for (int i = 0; i <= n; ++i)
                    for (int j = 0; j <= n - i; ++j) {
                        const int k = n - i - j;
                        double p[3];
                        for (int e = 0; e < 3; ++e) p[e] = (a[e] * i + b[e] * j + c[e] * k) / (double)n;
                        double best = 1e300;
                        if (prevF >= 0) {
                            const double t2 = fr::ptTriDist2(p, &BV[3 * (size_t)BT[3 * (size_t)prevF]], &BV[3 * (size_t)BT[3 * (size_t)prevF + 1]],
                                                             &BV[3 * (size_t)BT[3 * (size_t)prevF + 2]]);
                            if (std::sqrt(t2) + rho <= cert) continue;    /* cannot raise the certificate */
                            best = t2;
                        }
                        if (prevD >= 0.0) {
                            const double s[3] = { p[0] - prevP[0], p[1] - prevP[1], p[2] - prevP[2] };
                            const double ub = prevD + std::sqrt(fr::dot3(s, s));
                            if (ub + rho <= cert) continue;               /* cannot raise the certificate */
                            best = std::min(best, ub * ub * (1.0 + 1e-9) + 1e-30);   /* a valid upper bound for the search */
                        }
                        int bf = prevF;
                        const double d = std::sqrt(nearestTri(BB, p, best, bf));
                        prevD = d;
                        prevF = bf;
                        for (int e = 0; e < 3; ++e) prevP[e] = p[e];
                        if (d + rho > cert) cert = d + rho;
                    }
            }
            return cert;
        };
        const size_t kCap = 100000;   /* samples per direction per level; past it the covering radius grows (looser) */
        /* FLIPS, the property suite's rule (decimator_props.cpp flipCount): a face opposes the COHERENT normal of the
         * original surface around it -- the area-weighted normal sum of the original faces within half the face's longest
         * edge of its centroid (the nearest face when none is), used only when coherent (|sum| >= 0.5 x total area), so
         * thin two-sided regions are skipped. A level is invalid when it has MORE such faces than the input has against
         * itself (the input baseline). */
        std::vector<int> nearBuf;
        /* [SPEED 09-23] a node whose box lies ENTIRELY within r contributes all its triangles, appended in the same
         * right-first order the traversal would visit them (the sum below is order-dependent in the last bits). */
        std::vector<int> subStack;
        auto appendAll = [&](int root, std::vector<int>& out) {
            subStack.clear();
            subStack.push_back(root);
            while (!subStack.empty()) {
                const fr::Bvh::Node& n = B0.nodes[(size_t)subStack.back()];
                subStack.pop_back();
                if (n.count > 0) { for (int i = n.start; i < n.start + n.count; ++i) out.push_back(B0.tris[(size_t)i]); continue; }
                subStack.push_back(n.left);
                subStack.push_back(n.right);
            }
        };
        auto within = [&](const double* q, double r, std::vector<int>& out) {
            out.clear();
            if (B0.nodes.empty()) return;
            int stack[128]; int sp = 0; stack[sp++] = 0;
            const double r2 = r * r;
            while (sp > 0) {
                const int ni = stack[--sp];
                const fr::Bvh::Node& n = B0.nodes[(size_t)ni];
                if (fr::Bvh::boxDist2(n, q) > r2) continue;
                {
                    double far2 = 0.0;
                    for (int e = 0; e < 3; ++e) {
                        const double a = q[e] - n.lo[e], b = n.hi[e] - q[e];
                        far2 += std::max(a * a, b * b);
                    }
                    if (far2 <= r2) { appendAll(ni, out); continue; }
                }
                if (n.count > 0) {
                    for (int i = n.start; i < n.start + n.count; ++i) {
                        const int f = B0.tris[(size_t)i];
                        double bd = 0.0;   /* [SPEED] the triangle's own box first: a lower bound of its distance */
                        for (int e = 0; e < 3; ++e) {
                            const double lo = B0.tlo[3 * (size_t)f + e], hi = B0.thi[3 * (size_t)f + e];
                            const double d = (q[e] < lo) ? (lo - q[e]) : ((q[e] > hi) ? (q[e] - hi) : 0.0);
                            bd += d * d;
                        }
                        if (bd > r2) continue;
                        if (fr::ptTriDist2(q, &S0.v[3 * (size_t)S0.t[3 * (size_t)f]], &S0.v[3 * (size_t)S0.t[3 * (size_t)f + 1]],
                                           &S0.v[3 * (size_t)S0.t[3 * (size_t)f + 2]]) <= r2) out.push_back(f);
                    }
                    continue;
                }
                if (sp + 2 <= 128) { stack[sp++] = n.left; stack[sp++] = n.right; }
            }
        };
        auto faceFlipsRaw = [&](int ta, int tb, int tc) -> bool {
            double nL[3];
            triN(ta, tb, tc, nL);
            const double l = std::sqrt(fr::dot3(nL, nL));
            if (!(l > 0.0)) return false;
            const double* P = &S0.v[3 * (size_t)ta]; const double* Q = &S0.v[3 * (size_t)tb]; const double* R = &S0.v[3 * (size_t)tc];
            double c[3];
            for (int e = 0; e < 3; ++e) c[e] = (P[e] + Q[e] + R[e]) / 3.0;
            const double r = 0.5 * std::sqrt(std::max(fr::ptSegDist2(P, Q, Q), std::max(fr::ptSegDist2(Q, R, R), fr::ptSegDist2(R, P, P))));
            within(c, r, nearBuf);
            if (nearBuf.empty()) { double bc[3]; const int nf = fr::bvhNearestTri(B0, c, bc); if (nf < 0) return false; nearBuf.push_back(nf); }
            double sum[3] = { 0, 0, 0 }, tot = 0.0;
            for (int f : nearBuf) {
                double nb[3];
                triN(S0.t[3 * (size_t)f], S0.t[3 * (size_t)f + 1], S0.t[3 * (size_t)f + 2], nb);
                for (int e = 0; e < 3; ++e) sum[e] += 0.5 * nb[e];
                tot += 0.5 * std::sqrt(fr::dot3(nb, nb));
            }
            if (!(tot > 0.0) || std::sqrt(fr::dot3(sum, sum)) < 0.5 * tot) return false;
            return fr::dot3(nL, sum) < 0.0;
        };
        /* [SPEED 09-23] a face's verdict depends only on its own corner triple (the original surface is fixed), so it is
         * MEMOIZED: a face every level keeps unchanged, or that several levels share, is evaluated once. The input's own
         * count (the baseline) is needed only when some level has a flip at all: 0 can never exceed it. */
        std::unordered_map<uint64_t, uint8_t> flipMemo;
        flipMemo.reserve(S0.t.size() / 3);   /* [review C#5] S0.t is an INDEX array: one bucket per triangle, not per index */
        auto flipCount = [&](const std::vector<int>& At) -> uint32_t {
            uint32_t flips = 0;
            for (size_t t = 0; t + 2 < At.size(); t += 3) {
                if ((t & 1023) == 0 && simplify_cancel_poll()) break;   /* [BUDGET] sticky cancel: the caller returns CANCELLED */
                const uint64_t key = (uint64_t)(uint32_t)At[t] | ((uint64_t)(uint32_t)At[t + 1] << 20) | ((uint64_t)(uint32_t)At[t + 2] << 40);
                auto it = flipMemo.find(key);
                bool fl;
                if (it != flipMemo.end()) fl = it->second != 0;
                else { fl = faceFlipsRaw(At[t], At[t + 1], At[t + 2]); flipMemo.emplace(key, (uint8_t)(fl ? 1 : 0)); }
                flips += fl ? 1u : 0u;
            }
            return flips;
        };
        const uint32_t kFlipBaseUnset = 0xFFFFFFFFu;
        uint32_t flipBase = kFlipBaseUnset;
        /* SKIN AS DRAWN: each original vertex's weights vs the weights INTERPOLATED on the level surface at its nearest
         * point (review A4 follow-up / suite P7: the cluster-exact L1 reads 0 along a hard joint seam, yet the face that now
         * covers the removed vertex interpolates the other joint). posed <= rest + L1 * bindRadius (span <= 2 R, L1/2). */
        std::vector<char> live0(W, 0);
        for (size_t k = 0; k + 2 < S0.t.size(); k += 3) live0[(size_t)S0.t[k]] = live0[(size_t)S0.t[k + 1]] = live0[(size_t)S0.t[k + 2]] = 1;
        /* [GI2 r4, G2 item 3] ONE-JOINT (exact predicate): every welded vertex has exactly one weight > 0, on the same joint
         * with the bitwise-same value w. Every corner of every level face then carries (j, w), so the interpolated field is
         * w (bc0 + bc1 + bc2) = w for exact barycentrics, and every vertex's own weight is w: the skin term is exactly 0. The
         * loop's value is only the rounding of the barycentrics and the three products (a few u x w). Skipped, it stays 0:
         * rides kOpVersion 4; the stored floats that move are skinL1 and the posed bound (through skinMon x bindRadius) of
         * such meshes, by that rounding only. A mesh with two joints, or one joint at two weights, runs the loop. */
        bool oneJoint = W > 0;
        {
            uint32_t j0 = 0; float w0 = 0.0f;
            for (uint32_t i = 0; i < W && oneJoint; ++i) {
                int n = 0; uint32_t j = 0; float w = 0.0f;
                for (int k = 0; k < 4; ++k)
                    if (WV[i].jointWeights[k] > 0.0f) { ++n; j = WV[i].jointIndices[k]; w = WV[i].jointWeights[k]; }
                if (n != 1) oneJoint = false;
                else if (i == 0) { j0 = j; w0 = w; }
                else if (j != j0 || std::memcmp(&w, &w0, sizeof w) != 0) oneJoint = false;
            }
        }
        const bool skinSkip = t_skinSkip == 2 || (t_skinSkip == 0 && oneJoint);
        I.skinSkipped = !skinSkip ? 0 : (oneJoint ? 1 : 2);
        /* [SPEED 09-23] fr::bvhNearestTri with an initial bound strictly ABOVE the minimum. The answer is the same
         * triangle and barycentrics: the first minimiser in the traversal's depth-first order is never pruned (every box
         * on its path is <= the minimum < the running bound), and the traversal order does not depend on the bound. A
         * vertex the level still uses lies ON the level surface (distance exactly 0), so a bound of 1e-300 suffices; any
         * other vertex takes the previous vertex's triangle distance (x (1 + 1e-9)). */
        auto nearestTriBary = [](const fr::Bvh& B, const double* p, double best, double* bcOut) -> int {
            if (B.nodes.empty()) return -1;
            int bestF = -1;
            int stack[128];
            int sp = 0;
            stack[sp++] = 0;
            while (sp > 0) {
                const fr::Bvh::Node& n = B.nodes[(size_t)stack[--sp]];
                if (fr::Bvh::boxDist2(n, p) >= best) continue;
                if (n.count > 0) {
                    for (int i = n.start; i < n.start + n.count; ++i) {
                        const int f = B.tris[(size_t)i];
                        double bc[3];
                        const double d2 = fr::ptTriClosestBary(p, &B.m->v[3 * (size_t)B.m->t[3 * (size_t)f + 0]], &B.m->v[3 * (size_t)B.m->t[3 * (size_t)f + 1]],
                                                               &B.m->v[3 * (size_t)B.m->t[3 * (size_t)f + 2]], bc);
                        if (d2 < best) { best = d2; bestF = f; bcOut[0] = bc[0]; bcOut[1] = bc[1]; bcOut[2] = bc[2]; }
                    }
                    continue;
                }
                const double dl = fr::Bvh::boxDist2(B.nodes[(size_t)n.left], p), dr = fr::Bvh::boxDist2(B.nodes[(size_t)n.right], p);
                if (sp + 2 > 128) continue;
                if (dl < dr) { if (dr < best) stack[sp++] = n.right; if (dl < best) stack[sp++] = n.left; }
                else { if (dl < best) stack[sp++] = n.left; if (dr < best) stack[sp++] = n.right; }
            }
            return bestF;
        };
        std::vector<char> inLevel(W, 0);
        auto skinInterpL1 = [&](const fr::Bvh& BL, const std::vector<int>& Lt) -> double {
            double worst = 0.0;
            std::fill(inLevel.begin(), inLevel.end(), (char)0);
            for (int x : Lt) inLevel[(size_t)x] = 1;
            int prevF = -1;
            for (uint32_t i = 0; i < W; ++i) {
                if (!live0[i]) continue;
                double bc[3];
                const double* pi = &S0.v[3 * (size_t)i];
                double bound = 1e300;
                if (inLevel[i]) bound = 1e-300;
                else if (prevF >= 0) {
                    double tb[3];
                    const double d2 = fr::ptTriClosestBary(pi, &BL.m->v[3 * (size_t)Lt[3 * (size_t)prevF]], &BL.m->v[3 * (size_t)Lt[3 * (size_t)prevF + 1]],
                                                           &BL.m->v[3 * (size_t)Lt[3 * (size_t)prevF + 2]], tb);
                    bound = d2 * (1.0 + 1e-9) + 1e-300;
                }
                int f = nearestTriBary(BL, pi, bound, bc);
                if (f < 0 && bound < 1e300) f = nearestTriBary(BL, pi, 1e300, bc);   /* cannot happen; kept exact regardless */
                if (f < 0) continue;
                prevF = f;
                uint32_t jid[12]; double jw[12]; int nj = 0;
                for (int c = 0; c < 3; ++c) {
                    const SkinnedPBRVertex& vv = WV[(size_t)Lt[3 * (size_t)f + c]];
                    for (int k = 0; k < 4; ++k) {
                        if (!(vv.jointWeights[k] > 0.0f)) continue;
                        int s = 0; while (s < nj && jid[s] != vv.jointIndices[k]) ++s;
                        if (s == nj) { if (nj == 12) continue; jid[nj] = vv.jointIndices[k]; jw[nj] = 0.0; ++nj; }
                        jw[s] += bc[c] * (double)vv.jointWeights[k];
                    }
                }
                const SkinnedPBRVertex& x = WV[i];
                double l1 = 0.0;
                bool used[12] = { false };
                for (int k = 0; k < 4; ++k) {
                    if (!(x.jointWeights[k] > 0.0f)) continue;
                    int s = 0; while (s < nj && jid[s] != x.jointIndices[k]) ++s;
                    if (s < nj) { l1 += std::fabs((double)x.jointWeights[k] - jw[s]); used[s] = true; }
                    else l1 += (double)x.jointWeights[k];
                }
                for (int s = 0; s < nj; ++s) if (!used[s]) l1 += jw[s];
                worst = std::max(worst, l1);
            }
            return worst;
        };
        std::vector<uint32_t> flips(K, 0);
        /* [lane M GI2 10-10] step 5b on the builder-GPU lane (prereg lanes/lane-M_PREREG_gpuint_2026-10-10.md; GI1 gate: ladderHash
         * and lane selection identical on 1,906 meshes, two vendors). One job carries both lattice certificates of every level
         * (the CPU's own lattice plan: the same points), one job every distinct level face's flip predicate; the skin term runs
         * on this thread meanwhile. UNCERTAIN flip verdicts are decided by faceFlipsRaw (the CPU's double code); certificates
         * carry the float margin (ladder_gpu.h), so they are >= the CPU's. The results land in the same certRest / skinInterp /
         * flipMemo / flipBase / flips the CPU loop fills. Any GPU failure -> false and the CPU loop below runs instead.
         * GI2 r2 (Envy's GI1 review): near-zero-normal faces decided here on the CPU (F1); tickets own the outputs (F6); the
         * waits poll the build's cancel and a cancelled build abandons its jobs (F7). UNCERTAIN rechecks stay inline on this
         * worker (no pool tasks: a waiting worker never starves the pool).
         * PIN: this worker FREE (it waits on its own tickets, holding no lock); the service's submit threads PIN_ENGINE(builder-queue). */
        auto gpu5b = [&]() -> bool {
            namespace lg = ladder_gpu;
            const uint32_t nS = (uint32_t)(S0.t.size() / 3);
            auto fallback = [&](const std::string& why) -> bool {
                const uint64_t n = ++g_gpuFallbacks;
                if (n <= 16 || n % 256 == 0) {
                    std::fprintf(stdout, "[LADDER-GPU] FALLBACK n=%llu srcTris=%u reason=%s (this mesh runs the CPU path)\n",
                                 (unsigned long long)n, nS, why.c_str());
                    std::fflush(stdout);
                }
                I.gpuPath = 2;
                flipMemo.clear(); flipBase = kFlipBaseUnset;
                return false;
            };
            std::vector<std::vector<int>> lvT(K);
            std::vector<std::vector<uint8_t>> nsLS(K), nsSL(K);
            std::vector<int> nsub;
            std::vector<double> edge;
            lg::CertIn ci;
            ci.v = S0.v.data(); ci.nV = W; ci.srcT = S0.t.data(); ci.nSrcT = nS;
            /* [PACK-R lane M 10-10] the source surface's BVH topology, built ONCE for the cert job and every flip job of this
             * mesh (the baseline flip below copies fi); packing is synchronous inside the *_async calls, so this scope outlives it */
            const std::shared_ptr<const lg::SrcTopo> srcTopo = lg::build_src_topo(S0.v.data(), S0.t.data(), nS);
            ci.srcTopo = srcTopo.get();
            for (uint32_t L = 1; L < K; ++L) {
                const double target = 0.5 * std::max((double)steps[kept[L].s - 1].execRestMax, 2.0e-5);
                lvT[L].assign(lvIdx[L].begin(), lvIdx[L].end());
                planLattice(lvT[L], target, kCap, nsub, edge); nsLS[L].assign(nsub.begin(), nsub.end());
                planLattice(S0.t, target, kCap, nsub, edge); nsSL[L].assign(nsub.begin(), nsub.end());
                lg::CertLevel cl; cl.t = lvT[L].data(); cl.nT = (uint32_t)(lvT[L].size() / 3); cl.nsLS = nsLS[L].data(); cl.nsSL = nsSL[L].data();
                ci.levels.push_back(cl);
            }
            /* distinct faces not yet decided, first-seen order; a degenerate face is the CPU's "no flip", without a query. A face
             * whose double normal is within the kernel's float error (review F1: its float normal may be exactly zero, which the
             * kernel reports as a certain "no flip") is decided here by faceFlipsRaw, never sent. */
            double vScale = 0.0;   /* max |x| of the flip job's vertex array: the kernel's own scale */
            for (size_t i = 0; i < 3 * (size_t)W; ++i) vScale = std::max(vScale, std::fabs(S0.v[i]));
            std::vector<uint64_t> qKey; std::vector<int> qTri; std::vector<double> qR;
            std::unordered_map<uint64_t, uint32_t> pend;
            auto collect = [&](const std::vector<int>& At) {
                for (size_t t = 0; t + 2 < At.size(); t += 3) {
                    const uint64_t key = (uint64_t)(uint32_t)At[t] | ((uint64_t)(uint32_t)At[t + 1] << 20) | ((uint64_t)(uint32_t)At[t + 2] << 40);
                    if (flipMemo.count(key) || pend.count(key)) continue;
                    const int ta = At[t], tb = At[t + 1], tc = At[t + 2];
                    double nL[3];
                    triN(ta, tb, tc, nL);
                    if (!(std::sqrt(fr::dot3(nL, nL)) > 0.0)) { flipMemo.emplace(key, (uint8_t)0); continue; }
                    const double* P = &S0.v[3 * (size_t)ta]; const double* Q = &S0.v[3 * (size_t)tb]; const double* R = &S0.v[3 * (size_t)tc];
                    if (lg::flip_route_cpu(P, Q, R, vScale)) {
                        flipMemo.emplace(key, (uint8_t)(faceFlipsRaw(ta, tb, tc) ? 1 : 0));
                        ++g_gpuRoutedCpu;
                        continue;
                    }
                    pend.emplace(key, (uint32_t)qR.size());
                    qKey.push_back(key); qTri.push_back(ta); qTri.push_back(tb); qTri.push_back(tc);
                    qR.push_back(0.5 * std::sqrt(std::max(fr::ptSegDist2(P, Q, Q), std::max(fr::ptSegDist2(Q, R, R), fr::ptSegDist2(R, P, P)))));
                }
            };
            auto resolve = [&](const lg::FlipOut& fo) {   /* verdicts -> flipMemo; UNCERTAIN ones by the CPU's own double code */
                for (size_t i = 0; i < qKey.size(); ++i) {
                    uint8_t vb = (uint8_t)(fo.res[i] & 1u);
                    if (fo.res[i] & 2u) vb = faceFlipsRaw(qTri[3 * i], qTri[3 * i + 1], qTri[3 * i + 2]) ? 1 : 0;
                    flipMemo.emplace(qKey[i], vb);
                }
            };
            /* review F7: wait in 5 ms steps polling the build's cancel; a cancelled build ABANDONS its jobs (the tickets'
             * shared outputs keep them valid; the submit thread stops at its next slice) and returns true without the CPU loop:
             * the step-6 boundary returns BUILD_CANCELLED. Not a fallback. */
            auto waitOrCancel = [&](std::future<void>& f) -> bool {
                const double dq0 = slDiagWaitOn() ? slDiagQpcMs() : 0.0;   /* [r8 DIAG] */
                while (f.wait_for(std::chrono::milliseconds(5)) != std::future_status::ready)
                    if (simplify_cancel_poll()) return false;
                if (slDiagWaitOn()) slDiagNoteMs("gpuJobWait", dq0, __FILE__, __LINE__);
                return true;
            };
            for (uint32_t L = 1; L < K; ++L) collect(lvT[L]);
            lg::FlipIn fi;
            fi.v = S0.v.data(); fi.nV = W; fi.srcT = S0.t.data(); fi.nSrcT = nS;
            fi.q = qTri.data(); fi.r = qR.data(); fi.nQ = (uint32_t)qR.size(); fi.srcTopo = srcTopo.get();
            lg::CertTicket tc = lg::cert_async(t_gpu, ci);
            lg::FlipTicket tf = lg::flip_async(t_gpu, fi);
            for (uint32_t L = 1; L < K && !skinSkip; ++L) {   /* the skin term meanwhile, exactly as the CPU loop computes it */
                if (simplify_cancel_poll()) break;
                fr::Surf SL;
                SL.v = S0.v;
                SL.t.assign(lvIdx[L].begin(), lvIdx[L].end());
                fr::Bvh BL;
                BL.build(SL);
                skinInterp[L] = skinInterpL1(BL, SL.t);
            }
            auto ready = [](std::future<void>& f) { return f.wait_for(std::chrono::seconds(0)) == std::future_status::ready; };
            bool waitedOk;
            {   /* [P1b] no CPU token is held across the GPU wait */
                GpuWaitScope ws(!(ready(tc.done) && ready(tf.done)));
                waitedOk = waitOrCancel(tc.done) && waitOrCancel(tf.done);
            }
            if (!waitedOk) {
                tc.out->cancel = true; tf.out->cancel = true;
                I.gpuPath = 0;
                return true;
            }
            const lg::CertOut& co = *tc.out;
            const lg::FlipOut& fo = *tf.out;
            if (!co.ok) return fallback("cert: " + co.why);
            if (!fo.ok) return fallback("flip: " + fo.why);
            for (uint32_t L = 1; L < K; ++L) certRest[L] = certFold(co.dLS[L - 1], co.dSL[L - 1]);   /* [hardening] fail closed */
            resolve(fo);
            for (uint32_t L = 1; L < K; ++L) {
                const uint32_t fl = flipCount(lvT[L]);   /* every key is decided: lookups only */
                if (fl > 0 && flipBase == kFlipBaseUnset) {   /* the input baseline, as the CPU loop: only when some level flips */
                    qKey.clear(); qTri.clear(); qR.clear(); pend.clear();
                    collect(S0.t);
                    lg::FlipIn fb = fi;
                    fb.q = qTri.data(); fb.r = qR.data(); fb.nQ = (uint32_t)qR.size();
                    lg::FlipTicket tb = lg::flip_async(t_gpu, fb);
                    bool baseOk;
                    { GpuWaitScope ws(!ready(tb.done)); baseOk = waitOrCancel(tb.done); }   /* [P1b] */
                    if (!baseOk) { tb.out->cancel = true; I.gpuPath = 0; return true; }
                    const lg::FlipOut& fob = *tb.out;
                    if (!fob.ok) return fallback("flip base: " + fob.why);
                    resolve(fob);
                    flipBase = flipCount(S0.t);
                }
                flips[L] = (fl > 0 && fl > flipBase) ? fl - flipBase : 0;
            }
            I.gpuPath = 1;
            return true;
        };
        /* review #2: an exception on the GPU path (host OOM in the topology / a packer / a ticket) takes the designed fallback,
         * never std::terminate on the detached builder: the CPU loop below runs and recomputes every output gpu5b may have
         * touched. Jobs already enqueued finish on their own shared outputs (packing copies the inputs). */
        bool done5b = false;
        if (t_gpu != nullptr && K > 1) {
            try {
                done5b = gpu5b();
            } catch (const std::exception& e) {
                const uint64_t n = ++g_gpuFallbacks;
                if (n <= 16 || n % 256 == 0) {
                    std::fprintf(stdout, "[LADDER-GPU] FALLBACK n=%llu srcTris=%u reason=exception: %s (this mesh runs the CPU path)\n",
                                 (unsigned long long)n, (uint32_t)(S0.t.size() / 3), e.what());
                    std::fflush(stdout);
                }
                I.gpuPath = 2;
                flipMemo.clear(); flipBase = kFlipBaseUnset;
                done5b = false;
            }
        }
        for (uint32_t L = 1; L < K && !done5b; ++L) {
            const double target = 0.5 * std::max((double)steps[kept[L].s - 1].execRestMax, 2.0e-5);
            fr::Surf SL;
            SL.v = S0.v;
            SL.t.assign(lvIdx[L].begin(), lvIdx[L].end());
            fr::Bvh BL;
            BL.build(SL);
            certRest[L] = certFold(directed(SL.t, B0, target, kCap), directed(S0.t, BL, target, kCap));   /* [hardening] fail closed */
            if (!skinSkip) skinInterp[L] = skinInterpL1(BL, SL.t);
            const uint32_t fl = flipCount(SL.t);
            if (fl > 0 && flipBase == kFlipBaseUnset) flipBase = flipCount(S0.t);
            flips[L] = (fl > 0 && fl > flipBase) ? fl - flipBase : 0;
        }
        uint32_t w = 1;   /* drop flipped levels (never level 0) */
        for (uint32_t L = 1; L < K; ++L) {
            if (flips[L] > 0) { ++I.levelsDroppedFlip; I.flippedFaces += flips[L]; continue; }
            if (w != L) {
                kept[w] = kept[L]; lvIdx[w].swap(lvIdx[L]); lvFaceCount[w].swap(lvFaceCount[L]); lvAnc[w].swap(lvAnc[L]);
                certRest[w] = certRest[L]; skinInterp[w] = skinInterp[L];
            }
            ++w;
        }
        kept.resize(w); lvIdx.resize(w); lvFaceCount.resize(w); lvAnc.resize(w); certRest.resize(w); skinInterp.resize(w);
        K = w;
    }

    if (simplify_cancel_poll()) return fail(BUILD_CANCELLED);   /* [BUDGET] step boundary (5b's loops break on the sticky cancel) */
    /* ---- step 6: permutation ---- */
    std::vector<int32_t> lastLevel(W, -1);
    for (uint32_t L = 0; L < K; ++L)
        for (uint16_t x : lvIdx[L]) lastLevel[x] = std::max(lastLevel[x], (int32_t)L);
    std::vector<uint32_t> order(W);
    for (uint32_t i = 0; i < W; ++i) order[i] = i;
    std::sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) {
        if (lastLevel[a] != lastLevel[b]) return lastLevel[a] > lastLevel[b];
        if (removalStep[a] != removalStep[b]) return removalStep[a] > removalStep[b];
        return a < b;
    });
    std::vector<uint16_t> ladderOf(W);
    for (uint32_t i = 0; i < W; ++i) ladderOf[order[i]] = (uint16_t)i;

    /* ---- step 7: coarse-first storage ---- */
    out.levels.assign(K, LevelRec{});
    out.faceRanges.assign((size_t)K * nFaces, FaceRange{ 0, 0 });
    size_t totalIdx = 0;
    for (uint32_t L = 0; L < K; ++L) totalIdx += lvIdx[L].size();
    out.indices.reserve(totalIdx);
    for (int32_t L = (int32_t)K - 1; L >= 0; --L) {
        LevelRec& r = out.levels[(size_t)L];
        r.indexFirst = (uint32_t)out.indices.size();
        r.indexCount = (uint32_t)lvIdx[(size_t)L].size();
        int32_t cur = (int32_t)r.indexFirst;
        for (uint32_t f = 0; f < nFaces; ++f) {
            out.faceRanges[(size_t)L * nFaces + f] = FaceRange{ cur, lvFaceCount[(size_t)L][f] };
            cur += lvFaceCount[(size_t)L][f];
        }
        for (uint16_t x : lvIdx[(size_t)L]) out.indices.push_back(ladderOf[x]);
    }
    out.verts.resize(W);
    for (uint32_t i = 0; i < W; ++i) out.verts[i] = WV[order[i]];
    out.perm.assign(nSrcV, 0xFFFF);
    for (uint32_t i = 0; i < nSrcV; ++i) if (srcToWeld[i] >= 0) out.perm[i] = ladderOf[(uint32_t)srcToWeld[i]];

    if (simplify_cancel_poll()) return fail(BUILD_CANCELLED);   /* [BUDGET] step boundary */
    /* ---- level records: prefix, errors, tier class, proxy certification (step 8) ---- */
    double bindRadius = 0.0;
    {
        double c[3] = { 0, 0, 0 };
        for (const SkinnedPBRVertex& v : WV) for (int k = 0; k < 3; ++k) c[k] += v.pos[k];
        for (int k = 0; k < 3; ++k) c[k] /= (double)W;
        for (const SkinnedPBRVertex& v : WV) {
            const double d[3] = { v.pos[0] - c[0], v.pos[1] - c[1], v.pos[2] - c[2] };
            bindRadius = std::max(bindRadius, std::sqrt(d[0] * d[0] + d[1] * d[1] + d[2] * d[2]));
        }
    }
    const double kPxPerRadAt1080 = 1080.0 / (2.0 * 0.5773502691896258);   /* px per metre at 1 m, 1080p, 60 deg */
    const float kInf = std::numeric_limits<float>::infinity();
    uint32_t shadowLevel = 0;
    double certMon = 0.0, posedMon = 0.0, skinMon = 0.0;
    for (uint32_t L = 0; L < K; ++L) {
        LevelRec& r = out.levels[L];
        uint32_t pv = 0;
        for (uint32_t i = 0; i < W; ++i) if (lastLevel[i] >= (int32_t)L) ++pv;
        r.prefixV = pv;
        r.stepCount = kept[L].s;
        r.flags = kept[L].flags;
        if (L == 0) {
            r.tierClass = TIER_FAITHFUL; r.phase = 0;
            for (int t = 0; t < kNumTiers; ++t) r.dCert[t] = 0.0f;
        } else {
            const SimplifyStep& st = steps[kept[L].s - 1];
            r.phase = st.phase;
            r.tierClass = (uint8_t)phaseClass[std::min<int>(st.phase, nOp - 1)];
            r.geoMax = st.geoMax;
            r.slideMax = st.slideMax;
            r.normalChord = st.normalMax;
            r.skinL1 = (float)std::max((double)st.skinL1Max, std::max(skinMon, skinInterp[L]));
            /* the CERTIFIED rest error (step 5b: max of the operator's one-sided execRest and the sampled two-sided bound),
             * kept monotone in L; the posed bound moves by the same amount (posed = rest + skin term) */
            certMon = std::max(certMon, std::max((double)st.execRestMax, certRest[L]));
            r.epsRest = (float)certMon;
            skinMon = std::max(skinMon, std::max((double)st.skinL1Max, skinInterp[L]));   /* skin as drawn (step 5b) */
            posedMon = std::max(posedMon, std::max((double)st.posedMax - (double)st.execRestMax, skinMon * bindRadius) + certMon);
            r.epsPosed = (float)posedMon;
            r.epsColor = std::max(r.epsRest, st.slideMax);
            for (int t = 0; t < kNumTiers; ++t)
                r.dCert[t] = (r.tierClass <= t && r.normalChord <= p.proxyNormalChordMax[t] && r.skinL1 <= p.proxySkinL1Max[t])
                           ? (float)((double)r.epsColor * kPxPerRadAt1080 / (double)p.proxyTauPx[t]) : kInf;
            if ((double)r.epsPosed <= (double)p.shadowEpsM) shadowLevel = L;
        }
        r.certSource = 0;
    }
    if (shadowLevel > 0) out.levels[shadowLevel].flags |= LEVEL_SHADOW;

    /* ---- step 9: header + hashes ---- */
    Header& h = out.hdr;
    h.magic = kMagic;
    h.format = kFormat;
    h.headerBytes = (uint16_t)sizeof(Header);
    h.opVersion = kOpVersionV5;
    h.srcVerts = nSrcV;
    h.srcIndices = (uint32_t)SI.size();
    h.ladderVerts = W;
    h.indicesTotal = (uint32_t)out.indices.size();
    h.nLevels = (uint16_t)K;
    h.nFaces = (uint16_t)nFaces;
    h.nSteps = N;
    h.shadowLevel = shadowLevel;
    h.bindRadius = (float)bindRadius;
    h.vertexFormat = VF_SKINNED_F32;
    h.vertexStride = (uint16_t)kStrideF32;
    h.ladderHash = ladder_hash(out);
    h.certHash = ladder_cert_hash(out);
    h.paramsHash = paramsHashOf(p, kOpVersionV5);
    I.msAssemble = msSince(tAs);
    I.msTotal = msSince(t0);
    I.status = BUILD_OK;
    return BUILD_OK;
}

/* ================================================================== (b1) HYB3 build (kOpVersion 6), see mesh_ladder.h
 * [lane-OP 2026-10-17] FREE: pure CPU over caller-owned inputs; the HybCheck producers run synchronously on this thread. */
static_assert(sizeof(int) == sizeof(int32_t), "qd_operator's int arrays are viewed as int32_t (Grid, HybBuild::tri)");

namespace {
thread_local HybCheck* t_hyb = nullptr;      /* ladder_set_thread_hyb */
thread_local int       t_hybTier = 1;
struct HookCtx { HybBuild* hb; HybCheck* c; };
bool hookGeo(void* ctx, int level, ladder_hyb::Geo* out) {
    const HookCtx* x = (const HookCtx*)ctx;
    try { return x->c && x->c->geo(*x->hb, level, out); } catch (const std::exception&) { return false; }   /* = geo FAIL */
}
bool hookConfirm(void* ctx, int band, int level, ladder_hyb::Pix* out) {
    const HookCtx* x = (const HookCtx*)ctx;
    try { return x->c && x->c->confirm(*x->hb, band, level, out); } catch (const std::exception&) { return false; }   /* = REJECT */
}
bool hookGeoAll(void* ctx, int level, ladder_hyb::Geo* out) {
    const HookCtx* x = (const HookCtx*)ctx;
    try { return x->c && x->c->geoAll(*x->hb, level, out); } catch (const std::exception&) { return false; }   /* = geo FAIL */
}
ladder_hyb::Hooks hooksOf(HookCtx& ctx) {
    ladder_hyb::Hooks h;
    h.ctx = &ctx; h.geo = &hookGeo; h.confirm = &hookConfirm; h.geoAll = &hookGeoAll;
    h.geoTiers = ctx.c ? ctx.c->geoTiers() : (uint8_t)7;   /* no checks: geo FAIL at every tier anyway */
    return h;
}
}  // namespace

void ladder_set_thread_hyb(HybCheck* c, int tier) { t_hyb = c; t_hybTier = (tier < 0 || tier > 2) ? 1 : tier; }   /* OFF walks MEDIUM */

int32_t ladder_hyb_prepare(const CpuMesh& high, const LadderParams& p, HybBuild& hb, BuildInfo* info) {
    const auto t0 = std::chrono::steady_clock::now();
    BuildInfo localInfo;
    BuildInfo& I = info ? *info : localInfo;
    I = BuildInfo();
    auto fail = [&](int32_t st) { I.status = st; I.msTotal = msSince(t0); return st; };

    SrcPrep S;
    if (const int32_t st = prepSource(high, p, I, S); st != BUILD_OK) return fail(st);
    hb.WV = std::move(S.WV); hb.srcToWeld = std::move(S.srcToWeld); hb.fStart = std::move(S.fStart);
    hb.fCount = std::move(S.fCount); hb.WI = std::move(S.WI); hb.nFaces = S.nFaces;
    hb.nSrcV = (uint32_t)high.rigVerts.size();
    hb.nSrcIdx = (uint32_t)high.idx.size();
    I.msWeld = msSince(t0);
    if (simplify_cancel_poll()) return fail(BUILD_CANCELLED);   /* [BUDGET] step boundary */

    /* ---- the operator's input = qd's Mesh: every SOURCE vertex in asset order (the decoder concatenates the faces), one
     * triangle per range triple, faces in order. A static reaches the builder as ladder_pool's one-joint wrap (no inverse
     * bind): it goes in UNSKINNED, as qd's CLM1. A rigged mesh's zero-weight slots are the decoder's padding (a real
     * influence is clamped >= 0.001 before the normalise, mesh_decode.cpp decodeWeightsBlob): they go in as qd's sj 255 / sw 0. */
    const auto tOp = std::chrono::steady_clock::now();
    const std::vector<SkinnedPBRVertex>& SV = high.rigVerts;
    const std::vector<uint16_t>& SI = high.idx;
    const uint32_t n = hb.nSrcV;
    hb.rigged = high.hasInvBind;
    hb.skin = hb.rigged;
    hb.mx = kHybMx;
    hb.pos.resize((size_t)n * 3); hb.nrm.resize((size_t)n * 3); hb.uv.resize((size_t)n * 2);
    if (hb.skin) { hb.sj.assign((size_t)n * 4, 255); hb.sw.assign((size_t)n * 4, 0.0f); }
    double lo[3] = { 1e300, 1e300, 1e300 }, hi[3] = { -1e300, -1e300, -1e300 };
    for (uint32_t i = 0; i < n; ++i) {
        const SkinnedPBRVertex& v = SV[i];
        for (int k = 0; k < 3; ++k) { hb.pos[3 * (size_t)i + k] = v.pos[k]; hb.nrm[3 * (size_t)i + k] = v.normal[k]; }
        hb.uv[2 * (size_t)i] = v.texCoord[0]; hb.uv[2 * (size_t)i + 1] = v.texCoord[1];
        /* qd's operator diag: every vertex (its weld covers every wedge), std::min / std::max as qd */
        for (int k = 0; k < 3; ++k) { lo[k] = std::min(lo[k], (double)v.pos[k]); hi[k] = std::max(hi[k], (double)v.pos[k]); }
        if (!hb.skin) continue;
        for (int k = 0; k < 4; ++k)
            if (v.jointWeights[k] > 0.0f) { hb.sj[4 * (size_t)i + k] = (uint8_t)std::min<uint32_t>(v.jointIndices[k], 255u); hb.sw[4 * (size_t)i + k] = v.jointWeights[k]; }
    }
    hb.diag = n ? std::sqrt((hi[0] - lo[0]) * (hi[0] - lo[0]) + (hi[1] - lo[1]) * (hi[1] - lo[1]) + (hi[2] - lo[2]) * (hi[2] - lo[2])) : 0.0;
    hb.tri.clear(); hb.tfaceI.clear(); hb.tface.clear();
    for (uint32_t f = 0; f < hb.nFaces; ++f)
        for (int32_t k = 0; k + 2 < hb.fCount[f]; k += 3) {
            const size_t b = (size_t)hb.fStart[f] + k;
            hb.tri.push_back(SI[b]); hb.tri.push_back(SI[b + 1]); hb.tri.push_back(SI[b + 2]);
            hb.tfaceI.push_back((int)f); hb.tface.push_back((uint16_t)f);
        }
    qd_operator::Mesh m;
    m.pos = hb.pos.data(); m.nrm = hb.nrm.data(); m.uv = hb.uv.data();
    m.sj = hb.skin ? hb.sj.data() : nullptr; m.sw = hb.skin ? hb.sw.data() : nullptr;
    m.nWedges = (int)n; m.skin = hb.skin;
    m.tri = reinterpret_cast<const int*>(hb.tri.data()); m.tface = hb.tfaceI.data(); m.nTris = (int)hb.tfaceI.size();
    qd_operator::build_ladder(m, hb.mx, ladder_hyb::kGridFrac, ladder_hyb::kGridLevels, hb.lv, qd_operator::Params(), &hb.opStats,
                              &simplify_cancel_poll);   /* [ON1 A2] the in-session builder's yield, inside the collapse run */
    I.msOperator = msSince(tOp);
    I.steps = (uint32_t)hb.opStats.collapses;
    if (hb.opStats.cancelled) return fail(BUILD_CANCELLED);   /* [BUDGET] hb.lv is partial: retry later, no verdict */
    if ((int)hb.lv.size() != ladder_hyb::kGridLevels) return fail(BUILD_EMPTY);
    for (int g = 0; g < ladder_hyb::kGridLevels; ++g) if (hb.lv[(size_t)g].frac != ladder_hyb::kGridFrac[g]) return fail(BUILD_EMPTY);   /* grid order */
    if (simplify_cancel_poll()) return fail(BUILD_CANCELLED);   /* [BUDGET] step boundary */

    /* ---- the Grid (views) + the scheduler's rows ---- */
    hb.lvFace16.assign((size_t)ladder_hyb::kGridLevels, {});
    ladder_hyb::Grid& G = hb.grid;
    G = ladder_hyb::Grid();
    G.mx = hb.mx;
    G.pos = hb.pos.data(); G.nrm = hb.nrm.data(); G.uv = hb.uv.data(); G.nVerts = n;
    G.srcTri = hb.tri.data(); G.srcFace = hb.tface.data(); G.nSrcTri = (uint32_t)hb.tface.size();
    G.nLevels = ladder_hyb::kGridLevels;
    ladder_hyb::MeshRows& R = hb.rows;
    R = ladder_hyb::MeshRows();
    R.srcTris = G.nSrcTri;
    R.nLevels = G.nLevels;
    for (int g = 0; g < ladder_hyb::kGridLevels; ++g) {
        const qd_operator::Level& lv = hb.lv[(size_t)g];
        std::vector<uint16_t>& f16 = hb.lvFace16[(size_t)g];
        f16.resize(lv.face.size());
        for (size_t t = 0; t < lv.face.size(); ++t) f16[t] = (uint16_t)lv.face[t];
        G.lvTri[g] = reinterpret_cast<const int32_t*>(lv.idx.data());
        G.lvFace[g] = f16.data();
        G.lvNTri[g] = (uint32_t)lv.tris;
        R.tris[g] = (uint32_t)lv.tris;
        R.frac[g] = ladder_hyb::kGridFrac[g];
    }
    /* BANDS (Envy call 2, addendum 98425733): statics = screen-size bands, pxMesh = diag / px_b; rigged = qd's metre bands at
     * mx = 1, pxMesh = band / 935.3 (qd.cpp :1333's sPx). vBand = the runtime's px per radian x pxMesh: a hair farther than
     * 935.3 x pxMesh (8 ppm), the conservative side. */
    for (int b = 0; b < ladder_hyb::kBands; ++b) {
        R.pxMesh[b] = hb.rigged ? ladder_hyb::kBandM[b] / (935.3 * hb.mx) : hb.diag / kHybStaticBandPx[b];
        hb.vBand[b] = kPxPerRad1080 * R.pxMesh[b];
    }
    I.msTotal = msSince(t0);
    I.status = BUILD_OK;
    return BUILD_OK;
}

void hyb_joint_pivots(const std::vector<float>& invBind, std::vector<double>& out) {
    const size_t nj = invBind.size() / 16;
    out.assign(nj * 3, 0.0);
    for (size_t j = 0; j < nj; ++j) {
        double a[4][8];   /* [invBind_j | I], Gauss-Jordan with partial pivoting, double */
        for (int i = 0; i < 4; ++i) for (int k = 0; k < 8; ++k) a[i][k] = k < 4 ? (double)invBind[16 * j + 4 * i + k] : (k - 4 == i ? 1.0 : 0.0);
        bool singular = false;
        for (int c = 0; c < 4 && !singular; ++c) {
            int p = c;
            for (int i = c + 1; i < 4; ++i) if (std::fabs(a[i][c]) > std::fabs(a[p][c])) p = i;
            if (std::fabs(a[p][c]) < 1e-300) { singular = true; break; }
            if (p != c) for (int k = 0; k < 8; ++k) std::swap(a[p][k], a[c][k]);
            const double d = a[c][c];
            for (int k = 0; k < 8; ++k) a[c][k] /= d;
            for (int i = 0; i < 4; ++i) if (i != c) { const double f = a[i][c]; for (int k = 0; k < 8; ++k) a[i][k] -= f * a[c][k]; }
        }
        if (singular) continue;   /* 0 0 0: the confirm keeps the skeleton's own pivot */
        for (int k = 0; k < 3; ++k) out[3 * j + k] = a[3][4 + k];   /* the inverse's translation row */
    }
}

void ladder_hyb_plan(HybBuild& hb, HybCheck* c, int tier, const ladder_hyb::Margins& mg, ladder_hyb::BandPick plan[ladder_hyb::kBands]) {
    HookCtx ctx{ &hb, c };
    const ladder_hyb::Hooks h = hooksOf(ctx);
    bool screened = false;
    if (c) { try { screened = c->screen(hb, hb.rows); } catch (const std::exception&) { screened = false; } }
    if (!screened) hb.rows.screen = 0;   /* no screen for this mesh: every band ROUTED (HIGH until the walk confirms) */
    hb.grid.screen = hb.rows.screen;
    for (int b = 0; b < ladder_hyb::kBands; ++b) plan[b] = ladder_hyb::plan_band(hb.rows, b, tier, mg, h);
}

void ladder_hyb_walk(HybBuild& hb, HybCheck* c, int tier, const ladder_hyb::Margins& mg, ladder_hyb::BandPick plan[ladder_hyb::kBands], bool log) {
    HookCtx ctx{ &hb, c };
    const ladder_hyb::Hooks h = hooksOf(ctx);
    for (int b = 0; b < ladder_hyb::kBands; ++b) ladder_hyb::walk_band(hb.rows, b, tier, mg, plan[b], h, log);
}

int32_t ladder_hyb_assemble(const HybBuild& hb, const LadderParams& p, int tierWalked, const int8_t pick[ladder_hyb::kBands],
                            bool preview, Ladder& out, BuildInfo* info) {
    const auto t0 = std::chrono::steady_clock::now();
    BuildInfo localInfo;
    BuildInfo& I = info ? *info : localInfo;   /* adds to prepare's record */
    out = Ladder();
    const int tw = (tierWalked < 0 || tierWalked >= kNumTiers) ? 1 : tierWalked;
    const uint32_t W = (uint32_t)hb.WV.size();
    const uint32_t nFaces = hb.nFaces;
    if (W == 0 || nFaces == 0 || (int)hb.lv.size() != ladder_hyb::kGridLevels) { I.status = BUILD_EMPTY; return BUILD_EMPTY; }

    /* ---- step 8a: the band picks, MONOTONE (each band at least as fine as every farther band's pick; HIGH = -1 is the
     * finest, so finer = min). A pick needs a passed geo (its epsRest) and a positive band distance, else it is HIGH. ---- */
    int Pp[ladder_hyb::kBands];
    for (int b = ladder_hyb::kBands - 1; b >= 0; --b) {
        int g = pick[b];
        if (g < 0 || g >= ladder_hyb::kGridLevels || ladder_hyb::kGridFrac[g] >= 1.0 || !(hb.vBand[b] > 0.0)) g = -1;
        if (g >= 0 && !(hb.rows.geoHave[g] && hb.rows.geo[g].cracks == 0 && std::isfinite(hb.rows.geo[g].epsFine))) { ++I.hybNoGeo; g = -1; }
        Pp[b] = (b == ladder_hyb::kBands - 1) ? g : std::min(g, Pp[b + 1]);
        if (Pp[b] != g) ++I.hybClamped;
    }
    /* levels = HIGH + the distinct picks, finest first (Pp is non-decreasing in b); a pick whose triangles equal the finer kept
     * level's (a floored grid tail) merges into it. nearBand = the nearest band drawing the level. */
    std::vector<int> gl, nearBand;
    for (int b = 0; b < ladder_hyb::kBands; ++b) {
        const int g = Pp[b];
        if (g < 0 || (!gl.empty() && gl.back() == g)) continue;
        if (!gl.empty() && hb.lv[(size_t)g].idx == hb.lv[(size_t)gl.back()].idx && hb.lv[(size_t)g].face == hb.lv[(size_t)gl.back()].face) continue;
        gl.push_back(g); nearBand.push_back(b);
    }
    const uint32_t K = 1u + (uint32_t)gl.size();   /* <= 1 + kBands <= kMaxLevels */

    /* ---- level index lists in WELD space, grouped by face in source triangle order ---- */
    std::vector<std::vector<uint16_t>> lvIdx(K);
    std::vector<std::vector<int32_t>> lvFaceCount(K, std::vector<int32_t>(nFaces, 0));
    for (uint32_t f = 0; f < nFaces; ++f) {   /* level 0 = HIGH, exactly v5's */
        for (int32_t k = 0; k + 2 < hb.fCount[f]; k += 3) {
            const size_t b = (size_t)hb.fStart[f] + k;
            lvIdx[0].push_back(hb.WI[b]); lvIdx[0].push_back(hb.WI[b + 1]); lvIdx[0].push_back(hb.WI[b + 2]);
        }
        lvFaceCount[0][f] = (int32_t)(hb.fCount[f] - hb.fCount[f] % 3);
    }
    {
        std::vector<std::vector<uint16_t>> byFace(nFaces);
        for (uint32_t L = 1; L < K; ++L) {
            const qd_operator::Level& lv = hb.lv[(size_t)gl[L - 1]];
            for (auto& v : byFace) v.clear();
            for (int t = 0; t < lv.tris; ++t) {
                const int f = lv.face[(size_t)t];
                int32_t w[3];
                bool ok = f >= 0 && (uint32_t)f < nFaces;
                for (int k = 0; k < 3 && ok; ++k) {
                    const int s = lv.idx[3 * (size_t)t + k];
                    w[k] = (s >= 0 && (uint32_t)s < hb.nSrcV) ? hb.srcToWeld[(size_t)s] : -1;
                    ok = w[k] >= 0;
                }
                if (!ok || w[0] == w[1] || w[1] == w[2] || w[0] == w[2]) { ++I.hybDegenerate; continue; }
                std::vector<uint16_t>& v = byFace[(size_t)f];
                v.push_back((uint16_t)w[0]); v.push_back((uint16_t)w[1]); v.push_back((uint16_t)w[2]);
            }
            for (uint32_t f = 0; f < nFaces; ++f) {
                lvIdx[L].insert(lvIdx[L].end(), byFace[f].begin(), byFace[f].end());
                lvFaceCount[L][f] = (int32_t)byFace[f].size();
            }
        }
    }

    /* ---- step 6: permutation (v5's, without the removal-step key: by the coarsest level using the vertex, then index) ---- */
    std::vector<int32_t> lastLevel(W, -1);
    for (uint32_t L = 0; L < K; ++L)
        for (uint16_t x : lvIdx[L]) lastLevel[x] = std::max(lastLevel[x], (int32_t)L);
    std::vector<uint32_t> order(W);
    for (uint32_t i = 0; i < W; ++i) order[i] = i;
    std::sort(order.begin(), order.end(), [&](uint32_t a, uint32_t b) {
        if (lastLevel[a] != lastLevel[b]) return lastLevel[a] > lastLevel[b];
        return a < b;
    });
    std::vector<uint16_t> ladderOf(W);
    for (uint32_t i = 0; i < W; ++i) ladderOf[order[i]] = (uint16_t)i;

    /* ---- step 7: coarse-first storage (v5's) ---- */
    out.levels.assign(K, LevelRec{});
    out.faceRanges.assign((size_t)K * nFaces, FaceRange{ 0, 0 });
    size_t totalIdx = 0;
    for (uint32_t L = 0; L < K; ++L) totalIdx += lvIdx[L].size();
    out.indices.reserve(totalIdx);
    for (int32_t L = (int32_t)K - 1; L >= 0; --L) {
        LevelRec& r = out.levels[(size_t)L];
        r.indexFirst = (uint32_t)out.indices.size();
        r.indexCount = (uint32_t)lvIdx[(size_t)L].size();
        int32_t cur = (int32_t)r.indexFirst;
        for (uint32_t f = 0; f < nFaces; ++f) {
            out.faceRanges[(size_t)L * nFaces + f] = FaceRange{ cur, lvFaceCount[(size_t)L][f] };
            cur += lvFaceCount[(size_t)L][f];
        }
        for (uint16_t x : lvIdx[(size_t)L]) out.indices.push_back(ladderOf[x]);
    }
    out.verts.resize(W);
    for (uint32_t i = 0; i < W; ++i) out.verts[i] = hb.WV[order[i]];
    out.perm.assign(hb.nSrcV, 0xFFFF);
    for (uint32_t i = 0; i < hb.nSrcV; ++i) if (hb.srcToWeld[i] >= 0) out.perm[i] = ladderOf[(uint32_t)hb.srcToWeld[i]];

    /* ---- step 8: records from the picks (mesh_ladder.h, HYB3 block) ---- */
    double bindRadius = 0.0;
    {
        double c[3] = { 0, 0, 0 };
        for (const SkinnedPBRVertex& v : hb.WV) for (int k = 0; k < 3; ++k) c[k] += v.pos[k];
        for (int k = 0; k < 3; ++k) c[k] /= (double)W;
        for (const SkinnedPBRVertex& v : hb.WV) {
            const double d[3] = { v.pos[0] - c[0], v.pos[1] - c[1], v.pos[2] - c[2] };
            bindRadius = std::max(bindRadius, std::sqrt(d[0] * d[0] + d[1] * d[1] + d[2] * d[2]));
        }
    }
    const float kInf = std::numeric_limits<float>::infinity();
    uint32_t shadowLevel = 0;
    double epsMon = 0.0;
    for (uint32_t L = 0; L < K; ++L) {
        LevelRec& r = out.levels[L];
        uint32_t pv = 0;
        for (uint32_t i = 0; i < W; ++i) if (lastLevel[i] >= (int32_t)L) ++pv;
        r.prefixV = pv;
        r.tierClass = TIER_FAITHFUL;   /* legality is dCert's alone */
        r.phase = 0;
        r.flags = 0;
        r.certSource = kCertSourceHyb;
        if (L == 0) { r.stepCount = 0; for (int t = 0; t < kNumTiers; ++t) r.dCert[t] = 0.0f; continue; }
        const int g = gl[L - 1];
        r.stepCount = (uint32_t)g + 1u;
        epsMon = std::max(epsMon, hb.rows.geo[g].epsFine);
        r.epsRest = r.epsColor = r.epsPosed = (float)epsMon;
        const double v = hb.vBand[nearBand[L - 1]];
        for (int t = 0; t < kNumTiers; ++t) r.dCert[t] = (t < tw) ? kInf : (float)(v * kHybTierPreDiv[t]);
        if ((double)r.epsPosed <= (double)p.shadowEpsM) shadowLevel = L;
    }
    if (shadowLevel > 0) out.levels[shadowLevel].flags |= LEVEL_SHADOW;

    /* ---- step 9: header + hashes ---- */
    Header& h = out.hdr;
    h.magic = kMagic;
    h.format = kFormat;
    h.headerBytes = (uint16_t)sizeof(Header);
    h.opVersion = kOpVersion;
    h.srcVerts = hb.nSrcV;
    h.srcIndices = hb.nSrcIdx;
    h.ladderVerts = W;
    h.indicesTotal = (uint32_t)out.indices.size();
    h.nLevels = (uint16_t)K;
    h.nFaces = (uint16_t)nFaces;
    h.nSteps = (uint32_t)hb.opStats.collapses;
    h.shadowLevel = shadowLevel;
    h.bindRadius = (float)bindRadius;
    h.vertexFormat = VF_SKINNED_F32;
    h.vertexStride = (uint16_t)kStrideF32;
    h.reserved[0] = (preview ? kHybPreview : 0u) | ((uint32_t)(tw + 1) << 4);
    h.ladderHash = ladder_hash(out);
    h.certHash = ladder_cert_hash(out);
    h.paramsHash = paramsHashOf(p, kOpVersion);
    I.msAssemble += msSince(t0);
    I.status = BUILD_OK;
    return BUILD_OK;
}

int32_t ladder_build(const CpuMesh& high, const LadderParams& p, Ladder& out, BuildInfo* info) {
    const auto t0 = std::chrono::steady_clock::now();
    BuildInfo localInfo;
    BuildInfo& I = info ? *info : localInfo;
    out = Ladder();
    HybBuild hb;
    if (const int32_t st = ladder_hyb_prepare(high, p, hb, &I); st != BUILD_OK) return st;
    int8_t pick[ladder_hyb::kBands] = { -1, -1, -1, -1 };
    const int tier = t_hybTier;
    if (t_hyb) {
        const ladder_hyb::Margins mg = ladder_hyb::current_margins();
        ladder_hyb::BandPick plan[ladder_hyb::kBands];
        const auto tp = std::chrono::steady_clock::now();
        ladder_hyb_plan(hb, t_hyb, tier, mg, plan);
        I.msPlan = msSince(tp);
        if (simplify_cancel_poll()) { I.status = BUILD_CANCELLED; I.msTotal = msSince(t0); return BUILD_CANCELLED; }
        const auto tw = std::chrono::steady_clock::now();
        ladder_hyb_walk(hb, t_hyb, tier, mg, plan, true);
        I.msWalk = msSince(tw);
        for (int b = 0; b < ladder_hyb::kBands; ++b) pick[b] = plan[b].done ? plan[b].final_ : (int8_t)-1;
    }
    if (simplify_cancel_poll()) { I.status = BUILD_CANCELLED; I.msTotal = msSince(t0); return BUILD_CANCELLED; }
    const int32_t st = ladder_hyb_assemble(hb, p, tier, pick, false, out, &I);
    I.msTotal = msSince(t0);
    return st;
}

/* ------------------------------------------------------------------ blob */
static size_t align8(size_t x) { return (x + 7) & ~(size_t)7; }

std::vector<uint8_t> ladder_pack(const Ladder& L) {
    Header h = L.hdr;
    size_t off = align8(sizeof(Header));
    h.levelsOffset = (uint32_t)off;     off = align8(off + L.levels.size() * sizeof(LevelRec));
    h.faceRangesOffset = (uint32_t)off; off = align8(off + L.faceRanges.size() * sizeof(FaceRange));
    h.permOffset = (uint32_t)off;       off = align8(off + L.perm.size() * sizeof(uint16_t));
    h.vertsOffset = (uint32_t)off;      off = align8(off + L.verts.size() * sizeof(SkinnedPBRVertex));
    h.indicesOffset = (uint32_t)off;    off = align8(off + L.indices.size() * sizeof(uint16_t));
    const bool hasCurve = h.curvePoints > 0 && L.costCurve.size() == (size_t)L.levels.size() * h.curvePoints;
    if (!hasCurve) { h.curvePoints = 0; h.curveOffset = 0; }
    else { h.curveOffset = (uint32_t)off; off = align8(off + L.costCurve.size() * sizeof(uint16_t)); }
    h.totalBytes = (uint32_t)off;
    std::vector<uint8_t> b(off, 0);
    std::memcpy(b.data(), &h, sizeof(Header));
    if (!L.levels.empty())     std::memcpy(b.data() + h.levelsOffset, L.levels.data(), L.levels.size() * sizeof(LevelRec));
    if (!L.faceRanges.empty()) std::memcpy(b.data() + h.faceRangesOffset, L.faceRanges.data(), L.faceRanges.size() * sizeof(FaceRange));
    if (!L.perm.empty())       std::memcpy(b.data() + h.permOffset, L.perm.data(), L.perm.size() * sizeof(uint16_t));
    if (!L.verts.empty())      std::memcpy(b.data() + h.vertsOffset, L.verts.data(), L.verts.size() * sizeof(SkinnedPBRVertex));
    if (!L.indices.empty())    std::memcpy(b.data() + h.indicesOffset, L.indices.data(), L.indices.size() * sizeof(uint16_t));
    if (hasCurve)              std::memcpy(b.data() + h.curveOffset, L.costCurve.data(), L.costCurve.size() * sizeof(uint16_t));
    return b;
}

bool ladder_view(const uint8_t* blob, size_t len, View& v, const char** why) {
    v = View();
    auto no = [&](const char* w) { if (why) *why = w; return false; };
    if (!blob || len < sizeof(Header)) return no("short");
    if (((uintptr_t)blob & 7) != 0) return no("unaligned blob");
    const Header* h = (const Header*)blob;
    if (h->magic != kMagic) return no("magic");
    if (h->format != kFormat || h->headerBytes != sizeof(Header)) return no("format");
    if (h->totalBytes != len) return no("totalBytes");
    if (h->nLevels < 1 || h->nLevels > kMaxLevels || h->nFaces < 1) return no("counts");
    auto inb = [&](uint32_t off, size_t bytes) { return (off & 7) == 0 && (size_t)off + bytes <= len && off >= sizeof(Header); };
    if (!inb(h->levelsOffset, (size_t)h->nLevels * sizeof(LevelRec))) return no("levels");
    if (!inb(h->faceRangesOffset, (size_t)h->nLevels * h->nFaces * sizeof(FaceRange))) return no("faceRanges");
    if (!inb(h->permOffset, (size_t)h->srcVerts * sizeof(uint16_t))) return no("perm");
    if (h->vertexFormat != VF_SKINNED_F32 || h->vertexStride != kStrideF32) return no("vertex format");
    if (!inb(h->vertsOffset, (size_t)h->ladderVerts * h->vertexStride)) return no("verts");
    if (!inb(h->indicesOffset, (size_t)h->indicesTotal * sizeof(uint16_t))) return no("indices");
    const LevelRec* lv = (const LevelRec*)(blob + h->levelsOffset);
    const FaceRange* fr = (const FaceRange*)(blob + h->faceRangesOffset);
    const uint16_t* ix = (const uint16_t*)(blob + h->indicesOffset);
    if (lv[0].prefixV != h->ladderVerts) return no("level0 prefix");
    for (uint32_t L = 0; L < h->nLevels; ++L) {
        const LevelRec& r = lv[L];
        if (L > 0 && r.prefixV > lv[L - 1].prefixV) return no("prefix not monotone");
        if ((size_t)r.indexFirst + r.indexCount > h->indicesTotal) return no("level range");
        for (uint32_t k = 0; k < r.indexCount; ++k) if (ix[r.indexFirst + k] >= r.prefixV) return no("index past prefix");
        int64_t sum = 0;
        for (uint32_t f = 0; f < h->nFaces; ++f) {
            const FaceRange& q = fr[(size_t)L * h->nFaces + f];
            if (q.count < 0 || q.first < (int32_t)r.indexFirst || (int64_t)q.first + q.count > (int64_t)r.indexFirst + r.indexCount)
                return no("face range");
            sum += q.count;
        }
        if (sum != (int64_t)r.indexCount) return no("face sum");
    }
    const uint16_t* pm = (const uint16_t*)(blob + h->permOffset);
    for (uint32_t i = 0; i < h->srcVerts; ++i) if (pm[i] != 0xFFFF && pm[i] >= h->ladderVerts) return no("perm range");
    v.hdr = h; v.levels = lv; v.faceRanges = fr; v.perm = pm;
    v.vertBytes = blob + h->vertsOffset;
    v.indices = ix;
    if (h->curvePoints > 0) {
        if (!inb(h->curveOffset, (size_t)h->nLevels * h->curvePoints * sizeof(uint16_t))) return no("curve");
        if (!(h->curvePpm0 > 0.0f) || !(h->curvePpmStep > 1.0f)) return no("curve grid");
        v.costCurve = (const uint16_t*)(blob + h->curveOffset);
    }
    return true;
}

bool ladder_present_path_validated(const PresentPath& p) {
    if (p.frameGeneration) return false;
    if (!(p.renderScale > 0.0)) return false;
    if (p.upscaler == UPSCALE_NONE) return std::fabs(p.renderScale - 1.0) <= 1e-6;
    if (p.upscaler == UPSCALE_BILINEAR_BLIT) return p.renderScale >= 0.5 - 1e-9 && p.renderScale <= 0.75 + 1e-9;
    return false;   /* RCAS, other upscalers: not measured */
}

uint32_t ladder_level_cost_px(const View& v, int level, double ppmOut, const PresentPath& path, CostRule rule) {
    if (level <= 0) return 0;
    if (!v.hdr || !v.costCurve || level >= (int)v.hdr->nLevels) return kCostUnknown;
    if (!ladder_present_path_validated(path)) return kCostUnknown;
    if (!(ppmOut > 0.0) || !std::isfinite(ppmOut)) return kCostUnknown;
    const bool native = path.upscaler == UPSCALE_NONE;
    const double s = native ? 1.0 : path.renderScale;
    const double ppm = s * ppmOut;                     /* the differing region is measured at the RENDER ppm */
    const int M = v.hdr->curvePoints;
    const uint16_t* c = v.costCurve + (size_t)level * M;
    const double x = std::log(ppm / (double)v.hdr->curvePpm0) / std::log((double)v.hdr->curvePpmStep);
    /* the sample AT OR ABOVE the query ppm (never interpolate downward); a query within 1e-9 of a sample uses it */
    int up;
    if (!(x > 1e-9)) up = 0;
    else up = (int)std::ceil(x - 1e-9);
    if (up >= M) return kCostUnknown;                  /* nearer than the last sample */
    const int lo = std::max(0, up - 1);
    const double cUp = c[up];
    const double cMax = (up > 0 && !(std::fabs(x - std::round(x)) <= 1e-9)) ? std::max(c[lo], c[up]) : cUp;
    if (cUp >= 65535.0 || cMax >= 65535.0) return kCostUnknown;   /* saturated: never guess past it */
    double px;
    switch (rule) {
        case COST_RAW:          px = cUp / (s * s); break;
        case COST_PER_INSTANCE: px = native ? std::ceil(1.5 * cMax) + 1.0 : std::ceil((2.0 / s) * (2.0 / s) * (cMax + 1.0)); break;
        case COST_FRAME:
        default:                px = native ? std::ceil(1.05 * cUp) : std::ceil((cUp + 2.0) / (s * s)); break;
    }
    px = std::ceil(px);
    if (!(px < 4.0e9)) return kCostUnknown;            /* never wraps: an out-of-range cost is a refusal */
    return (uint32_t)px;
}

int ladder_coarsest_within(const View& v, double ppmOut, const PresentPath& path, uint32_t maxPx, CostRule rule) {
    if (!v.hdr) return 0;
    for (int L = (int)v.hdr->nLevels - 1; L > 0; --L) {
        const uint32_t c = ladder_level_cost_px(v, L, ppmOut, path, rule);
        if (c != kCostUnknown && c <= maxPx) return L;
    }
    return 0;
}

int ladder_level_for(const LevelRec* levels, int nLevels, int tier, double dEff, double H) {
    if (tier < 0) return 0;                       /* OFF */
    const int t = std::min(tier, kNumTiers - 1);
    for (int L = nLevels - 1; L > 0; --L) {
        const LevelRec& r = levels[L];
        if (r.tierClass > t) continue;
        if (!(r.dCert[t] < std::numeric_limits<float>::infinity())) continue;
        if (dEff >= (double)r.dCert[t] * H / 1080.0) return L;
    }
    return 0;
}

}  // namespace ladder
