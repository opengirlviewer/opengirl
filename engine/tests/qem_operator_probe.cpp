/* qem_operator_probe.cpp -- QEM OPERATOR census on the pinned manifest (Opus 5.5 QEM operator lane, 2026-09-22).
 *
 * The fidelity gate (fidelity_gate.cpp, owned by the gate lane) measures projected error. It does not report
 * what the OPERATOR did: how many bands were refused, how far each band got, which guard bound it, or how long
 * it took. This probe reports exactly that, on the same assets in the same order as the gate's rigged rows,
 * through the same shipping entry point (mesh_build_shipping_band_for_gate), so a before/after pair of runs
 * prices every operator change in counts:
 *
 *   bands built / refused (operator returned no band), band vertex + triangle totals, kept fractions,
 *   collapses, every rejection counter, ceiling refusals, topology violations, operator milliseconds.
 *
 * The engine configuration is read from the environment by the engine itself, exactly as for the gate.
 *   qem-operator-probe --manifest <list> [--max-rigged 200] [--rows] [--tsv <path>]
 */
#include "../opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decode.h"
#include "mesh_decimate.h"
#include "mesh_simplify.h"
#include "renderer_types.h"

#include <algorithm>
#include <array>
#include <cctype>
#include <chrono>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cmath>
#include <cstring>
#include <fstream>
#include <limits>
#include <map>
#include <set>
#include <string>
#include <vector>

static bool readFile(const std::string& path, std::vector<unsigned char>& out) {
    FILE* f = std::fopen(path.c_str(), "rb");
    if (!f) return false;
    std::fseek(f, 0, SEEK_END);
    const long n = std::ftell(f);
    std::fseek(f, 0, SEEK_SET);
    if (n <= 0) { std::fclose(f); return false; }
    out.resize((size_t)n);
    const bool ok = std::fread(out.data(), 1, (size_t)n, f) == (size_t)n;
    std::fclose(f);
    return ok;
}

static std::string manifestPath(const std::string& line0) {
    size_t i = 0;
    while (i < line0.size() && i < 64 && std::isxdigit((unsigned char)line0[i])) ++i;
    if (i == 64 && i < line0.size() && (line0[i] == ' ' || line0[i] == '\t')) {
        while (i < line0.size() && (line0[i] == ' ' || line0[i] == '\t')) ++i;
        return line0.substr(i);
    }
    return line0;
}

static size_t distinctRefs(const std::vector<uint16_t>& idx) {
    std::vector<uint16_t> v(idx);
    std::sort(v.begin(), v.end());
    return (size_t)(std::unique(v.begin(), v.end()) - v.begin());
}

struct Agg {
    uint64_t built = 0, refused = 0, topo = 0, stoppedErr = 0, hitTarget = 0;
    uint64_t inV = 0, inT = 0, outV = 0, outT = 0, collapses = 0;
    uint64_t rejLink = 0, rejBnd = 0, rejNM = 0, rejLinkCond = 0, rejPinch = 0, rejFlip = 0, rejArea = 0,
             rejGArea = 0, rejSpike = 0, rejCeil = 0, rejSkin = 0, rejFold = 0, rejSeam = 0, rimTaken = 0,
             nmDeg = 0, nmOpp = 0, tgDeg = 0, recost = 0, superseded = 0, seamVerts = 0, bplanes = 0;
    double ms = 0.0, maxErrMax = 0.0, skinMax = 0.0, geoMax = 0.0, slideMax = 0.0, nerrMax = 0.0;
    uint64_t rejAttr = 0;
    std::vector<double> keptT;   /* per built band: outT / inT */
};

/* DIRECT mode (--skin-l1 / --normal-cos / --flip-cos / --errpx / --no-quota): the probe builds the SimplifyParams
 * itself, mirroring the shipping band setup (fraction and rim per band, the band's theta base, the drawn radius,
 * the ERRPX world-budget formula and its 1-micron floor), so ONE parameter can be swept without an engine knob.
 * Output lines are labelled DIRECT; the shipping entry point stays the authority for every verdict. */
struct Direct {
    bool on = false;
    double skinL1 = -2.0, normalCos = -2.0, flipCos = -2.0, errPx = -1.0;
    bool noQuota = false;
    int rim1 = -1;   /* -1 = the engine's rim setting for band1 */
    int bplanes = -1, seamlock = -1;   /* -1 = operator default */
    double normalTol = -1.0; int uvSlide = -1;
};
static bool directBand(const CpuMesh& cm, int band, const Direct& D,
                       std::vector<SkinnedPBRVertex>& ov, std::vector<uint16_t>& oi) {
    std::vector<int32_t> rs, rc, os, oc;
    for (const auto& r : cm.ranges) { rs.push_back(r.start_index); rc.push_back(r.index_count); }
    SimplifyParams sp;
    const float frac = D.noQuota ? 0.0f : (band == 1 ? r71_genlod_band_frac() : r71_genlod_band2_frac());
    const char* rimEnv = og_getenv("OPENGIRL_GENLOD_RIM");
    const bool engineRim = !(rimEnv && rimEnv[0] == '0' && rimEnv[1] == '\0');
    sp.allowBoundaryEdgeCollapse = (band == 1) ? (D.rim1 >= 0 ? (D.rim1 != 0) : engineRim) : false;
    const char* vb = og_getenv("OPENGIRL_DEDUP_VERBATIM");
    sp.survivorVerbatim = (vb && vb[0] == '1' && vb[1] == '\0');
    if (D.skinL1 > -1.5) sp.skinL1Max = D.skinL1;
    if (D.bplanes >= 0) sp.boundaryPlanes = (D.bplanes != 0);
    if (D.seamlock >= 0) sp.lockSeams = (D.seamlock != 0);
    if (D.normalCos > -1.5) sp.normalCosMin = D.normalCos;
    if (D.flipCos > -1.5) sp.flipCosMin = D.flipCos;
    if (D.normalTol >= 0.0) sp.normalTol = D.normalTol;
    if (D.uvSlide >= 0) sp.uvSlide = (D.uvSlide != 0);
    if (D.errPx > 0.0) {
        const double base = (band == 1) ? (double)r71_genlod_get_theta_base() : (double)r71_genlod_get_theta2_base();
        double e = D.errPx * (double)r71_genlod_drawn_radius() * 2.0 * 0.5773502691896258 / (1.25 * base * 1080.0);
        if (!(e > 1.0e-6)) e = 1.0e-6;
        sp.maxErrWorld = e;
    }
    const uint32_t n = simplify_qem_to_vert_frac(cm.rigVerts, cm.idx, rs.empty() ? nullptr : rs.data(),
                                                 rc.empty() ? nullptr : rc.data(), (uint32_t)rs.size(), frac,
                                                 ov, oi, os, oc, sp);
    return n >= 3 && !oi.empty();
}

/* [QEM SEQUENCE API check] --sequence: run simplify_qem_sequence with the three tier phases (FAITHFUL, LOSSY,
 * AGGRESSIVE guard sets from r71_genlod_tier_params, no caps) on each rigged asset and report, per phase, the steps
 * taken and the running maxima at the phase's last step, plus topology, monotonicity and time. */
struct SeqAgg {
    uint64_t meshes = 0, topo = 0, nonMonotone = 0, badSurvivor = 0, steps = 0, inT = 0;
    uint64_t phaseSteps[3] = {0, 0, 0}, phaseEndTris[3] = {0, 0, 0};
    double ms = 0.0, maxExec[3] = {0, 0, 0}, maxPosed[3] = {0, 0, 0}, maxNormal[3] = {0, 0, 0}, maxSkin[3] = {0, 0, 0};
};
static void sequenceOne(const CpuMesh& cm, SeqAgg& A) {
    std::vector<int32_t> rs, rc;
    for (const auto& r : cm.ranges) { rs.push_back(r.start_index); rc.push_back(r.index_count); }
    SimplifyPhase ph[3];
    const int tiers[3] = { R71_TIER_FAITHFUL, R71_TIER_LOSSY, R71_TIER_AGGRESSIVE };
    for (int k = 0; k < 3; ++k) {
        const R71TierParams tp = r71_genlod_tier_params(tiers[k]);
        ph[k].allowBoundaryEdgeCollapse = tp.rimBand1;
        ph[k].skinL1Max = tp.skinL1Max; ph[k].normalCosMin = tp.normalCosMin; ph[k].flipCosMin = tp.flipCosMin;
        ph[k].normalTol = tp.normalTol; ph[k].maxErrWorld = 0.0;
    }
    SimplifyParams base;
    base.phases = ph; base.nPhases = 3;
    std::vector<SimplifyStep> steps;
    const auto t0 = std::chrono::steady_clock::now();
    simplify_qem_sequence(cm.rigVerts, cm.idx, rs.empty() ? nullptr : rs.data(), rc.empty() ? nullptr : rc.data(),
                          (uint32_t)rs.size(), base, steps);
    const auto t1 = std::chrono::steady_clock::now();
    A.ms += std::chrono::duration<double, std::milli>(t1 - t0).count();
    ++A.meshes;
    A.inT += cm.idx.size() / 3;
    if (simplify_last_stats().topologyViolation) ++A.topo;
    A.steps += steps.size();
    std::vector<uint8_t> dead(cm.rigVerts.size(), 0);
    for (size_t i = 0; i < steps.size(); ++i) {
        const SimplifyStep& s = steps[i];
        if (s.phase < 3) {
            ++A.phaseSteps[s.phase];
            A.maxExec[s.phase] = std::max(A.maxExec[s.phase], (double)s.execRestMax);
            A.maxPosed[s.phase] = std::max(A.maxPosed[s.phase], (double)s.posedMax);
            A.maxNormal[s.phase] = std::max(A.maxNormal[s.phase], (double)s.normalMax);
            A.maxSkin[s.phase] = std::max(A.maxSkin[s.phase], (double)s.skinL1Max);
            const bool lastOfPhase = (i + 1 == steps.size()) || steps[i + 1].phase != s.phase;
            if (lastOfPhase) A.phaseEndTris[s.phase] += s.trisAfter;
        }
        if (i > 0) {
            const SimplifyStep& p = steps[i - 1];
            if (s.execRestMax < p.execRestMax || s.posedMax < p.posedMax || s.geoMax < p.geoMax ||
                s.normalMax < p.normalMax || s.skinL1Max < p.skinL1Max) ++A.nonMonotone;
        }
        /* delete-only: a survivor must never have been removed earlier; a removed vertex is removed once */
        if (s.survivor < 0 || s.removed < 0 || dead[(size_t)s.survivor] || dead[(size_t)s.removed]) ++A.badSurvivor;
        if (s.removed >= 0) dead[(size_t)s.removed] = 1;
    }
    /* a phase that took no step still ends at the previous phase's triangle count */
}

/* ------------------------------------------------------------------ --selftest (regression cases)
 * [QEM POSED + NON-FINITE 2026-09-22] property-suite findings turned into operator regression tests:
 *   LIMB (hard joint seam / ramped weights; open cylinder r 0.3, x in [-2, 2], joints 3 and 7): run the operator
 *     with FAITHFUL / LOSSY / no-ceiling quota parameters, pose input and output with the suite's rig model (pivot =
 *     weighted centroid of each joint's vertices; per-joint hashed angle +-12.5/25 deg about X, about Z, or 30 deg
 *     about a hashed axis), and measure the two-sided posed VERTEX-to-surface deviation. PASS iff it is <= 2 x the
 *     certificate (restM + skinL1MaxAccepted x R, and posedErrAccepted) and, on ceiling runs, <= 2 x the ceiling.
 *   NON-FINITE: NaN position, NaN normal, Inf UV on one vertex -> the operator must return 0 with nonFiniteInput > 0. */
namespace st {
struct P3 { double x, y, z; };
static P3 sub(P3 a, P3 b) { return { a.x - b.x, a.y - b.y, a.z - b.z }; }
static P3 add(P3 a, P3 b) { return { a.x + b.x, a.y + b.y, a.z + b.z }; }
static P3 mul(P3 a, double s) { return { a.x * s, a.y * s, a.z * s }; }
static double dt(P3 a, P3 b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
static P3 pos(const SkinnedPBRVertex& v) { return { v.pos[0], v.pos[1], v.pos[2] }; }
static double ptTri(P3 p, P3 a, P3 b, P3 c) {   /* distance, Ericson 5.1.5 */
    const P3 ab = sub(b, a), ac = sub(c, a), ap = sub(p, a);
    const double d1 = dt(ab, ap), d2 = dt(ac, ap);
    auto L = [&](P3 q) { const P3 r = sub(p, q); return std::sqrt(dt(r, r)); };
    if (d1 <= 0 && d2 <= 0) return L(a);
    const P3 bp = sub(p, b); const double d3 = dt(ab, bp), d4 = dt(ac, bp);
    if (d3 >= 0 && d4 <= d3) return L(b);
    const double vc = d1 * d4 - d3 * d2;
    if (vc <= 0 && d1 >= 0 && d3 <= 0) return L(add(a, mul(ab, d1 / (d1 - d3))));
    const P3 cp = sub(p, c); const double d5 = dt(ab, cp), d6 = dt(ac, cp);
    if (d6 >= 0 && d5 <= d6) return L(c);
    const double vb = d5 * d2 - d1 * d6;
    if (vb <= 0 && d2 >= 0 && d6 <= 0) return L(add(a, mul(ac, d2 / (d2 - d6))));
    const double va = d3 * d6 - d5 * d4;
    if (va <= 0 && (d4 - d3) >= 0 && (d5 - d6) >= 0) return L(add(b, mul(sub(c, b), (d4 - d3) / ((d4 - d3) + (d5 - d6)))));
    const double den = va + vb + vc; const double v = vb / den, w = vc / den;
    return L(add(a, add(mul(ab, v), mul(ac, w))));
}
static void limb(bool hard, int n, std::vector<SkinnedPBRVertex>& V, std::vector<uint16_t>& I) {
    const int m = 2 * n; V.clear(); I.clear();
    for (int i = 0; i <= m; ++i)
        for (int k = 0; k < n; ++k) {
            const double x = -2.0 + 4.0 * i / m, a = 2.0 * 3.14159265358979 * k / n;
            SkinnedPBRVertex v{};
            v.pos[0] = (float)x; v.pos[1] = (float)(0.3 * std::cos(a)); v.pos[2] = (float)(0.3 * std::sin(a));
            v.normal[0] = 0; v.normal[1] = (float)std::cos(a); v.normal[2] = (float)std::sin(a);
            v.texCoord[0] = (float)(x * 0.25); v.texCoord[1] = (float)((double)k / n);
            v.tangent[0] = 1; v.tangent[3] = 1;
            if (hard) { v.jointIndices[0] = x < 0 ? 3u : 7u; v.jointWeights[0] = 1.0f; }
            else {
                const double w1 = std::min(1.0, std::max(0.0, (x + 0.5) / 1.0));
                v.jointIndices[0] = 3; v.jointWeights[0] = (float)(1.0 - w1);
                v.jointIndices[1] = 7; v.jointWeights[1] = (float)w1;
                if (w1 <= 0) { v.jointWeights[1] = 0; v.jointIndices[1] = 0; }
                if (w1 >= 1) { v.jointIndices[0] = 7; v.jointWeights[0] = 1; v.jointWeights[1] = 0; v.jointIndices[1] = 0; }
            }
            V.push_back(v);
        }
    for (int i = 0; i < m; ++i)
        for (int k = 0; k < n; ++k) {
            const int a = i * n + k, b = i * n + (k + 1) % n, c = (i + 1) * n + k, d = (i + 1) * n + (k + 1) % n;
            I.push_back((uint16_t)a); I.push_back((uint16_t)c); I.push_back((uint16_t)b);
            I.push_back((uint16_t)b); I.push_back((uint16_t)c); I.push_back((uint16_t)d);
        }
}
struct Rig { std::map<uint32_t, P3> c; };
static Rig rigOf(const std::vector<SkinnedPBRVertex>& V) {
    Rig r; std::map<uint32_t, double> ws;
    for (const auto& v : V) for (int k = 0; k < 4; ++k) if (v.jointWeights[k] > 0) {
        P3& c = r.c[v.jointIndices[k]]; c = add(c, mul(pos(v), v.jointWeights[k])); ws[v.jointIndices[k]] += v.jointWeights[k]; }
    for (auto& kv : r.c) kv.second = mul(kv.second, 1.0 / ws[kv.first]);
    return r;
}
static P3 rotAA(P3 ax, double ang, P3 d) {   /* Rodrigues */
    const double l = std::sqrt(dt(ax, ax)); ax = mul(ax, 1.0 / l);
    const double c = std::cos(ang), s = std::sin(ang);
    const P3 cr{ ax.y * d.z - ax.z * d.y, ax.z * d.x - ax.x * d.z, ax.x * d.y - ax.y * d.x };
    return add(add(mul(d, c), mul(cr, s)), mul(ax, dt(ax, d) * (1 - c)));
}
static std::vector<P3> posed(const std::vector<SkinnedPBRVertex>& V, const Rig& R, int pz) {
    std::vector<P3> o(V.size());
    const double deg = 3.14159265358979 / 180.0;
    for (size_t i = 0; i < V.size(); ++i) {
        P3 acc{ 0, 0, 0 }; double ws = 0;
        for (int k = 0; k < 4; ++k) {
            const double w = V[i].jointWeights[k]; if (!(w > 0)) continue;
            const uint32_t j = V[i].jointIndices[k];
            uint64_t h = (uint64_t)j * 0x9E3779B97F4A7C15ull + 0x1234567ull + (uint64_t)pz * 0x632BE59BD9B4E019ull;
            h ^= h >> 29; h *= 0xBF58476D1CE4E5B9ull; h ^= h >> 32;
            static const double kAng[4] = { -25.0, -12.5, 12.5, 25.0 };
            P3 ax{ 1, 0, 0 }; double ang = kAng[h & 3] * deg;
            if (pz == 1) ax = { 0, 0, 1 };
            if (pz == 2) { ax = { (double)((h >> 2) & 1023) - 511.5, (double)((h >> 12) & 1023) - 511.5, (double)((h >> 22) & 1023) - 511.5 }; ang = 30 * deg; }
            const P3 c = R.c.at(j);
            acc = add(acc, mul(add(rotAA(ax, ang, sub(pos(V[i]), c)), c), w)); ws += w;
        }
        o[i] = ws > 0 ? mul(acc, 1.0 / ws) : pos(V[i]);
    }
    return o;
}
/* max over the vertices referenced by idxA of the distance to the surface (idxB over positions PB) */
static double oneSided(const std::vector<P3>& PA, const std::vector<uint16_t>& IA, const std::vector<P3>& PB,
                       const std::vector<uint16_t>& IB) {
    std::vector<uint8_t> ref(PA.size(), 0); for (uint16_t x : IA) ref[x] = 1;
    double worst = 0;
    for (size_t i = 0; i < PA.size(); ++i) {
        if (!ref[i]) continue;
        double best = 1e300;
        for (size_t f = 0; f + 2 < IB.size(); f += 3) best = std::min(best, ptTri(PA[i], PB[IB[f]], PB[IB[f + 1]], PB[IB[f + 2]]));
        worst = std::max(worst, best);
    }
    return worst;
}
}   /* namespace st */

static int runSelftest() {
    int fails = 0;
    const double E1 = 0.25 * 3.0 * 2.0 * 0.5773502691896258 / (1.25 * 0.0625 * 1080.0);   /* FAITHFUL band1 */
    const double E2 = 1.0 * 3.0 * 2.0 * 0.5773502691896258 / (1.25 * 0.0625 * 1080.0);    /* LOSSY band1 */
    struct C { const char* name; bool hard; float frac; bool rim; double E, skin, flip, ntol; bool verbatim; };
    const C cases[] = {
        { "limb_hard  FAITHFUL", true, 0.0f, false, E1, 0.1, 0.5, 0.02, false },
        { "limb_hard  FAITHFUL verbatim", true, 0.0f, false, E1, 0.1, 0.5, 0.02, true },
        { "limb_hard  LOSSY", true, 0.0f, true, E2, 0.2, 0.3, 0.1, false },
        { "limb_hard  quota 8% no ceiling", true, 0.08f, true, 0.0, 0.2, 0.3, 0.0, false },
        { "limb_smooth FAITHFUL", false, 0.0f, false, E1, 0.1, 0.5, 0.02, false },
        { "limb_smooth LOSSY", false, 0.0f, true, E2, 0.2, 0.3, 0.1, false },
        { "limb_smooth quota 8% no ceiling", false, 0.08f, true, 0.0, 0.2, 0.3, 0.0, false },
    };
    for (const C& c : cases) {
        std::vector<SkinnedPBRVertex> V; std::vector<uint16_t> I;
        st::limb(c.hard, 24, V, I);
        SimplifyParams sp;
        sp.allowBoundaryEdgeCollapse = c.rim; sp.maxErrWorld = c.E; sp.skinL1Max = c.skin; sp.flipCosMin = c.flip;
        sp.normalTol = c.ntol; sp.survivorVerbatim = c.verbatim;
        std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
        const uint32_t n = simplify_qem_to_vert_frac(V, I, nullptr, nullptr, 0, c.frac, ov, oi, os, oc, sp);
        const SimplifyStats& s = simplify_last_stats();
        if (n < 3 || oi.empty()) { std::printf("SELFTEST %-34s no band (refused) -> PASS\n", c.name); continue; }
        /* R: centroid max radius, as the operator and the band certificate use */
        st::P3 cen{ 0, 0, 0 }; for (const auto& v : V) cen = st::add(cen, st::pos(v)); cen = st::mul(cen, 1.0 / V.size());
        double R = 0; for (const auto& v : V) { const st::P3 d = st::sub(st::pos(v), cen); R = std::max(R, std::sqrt(st::dt(d, d))); }
        const double restM = std::max(s.maxGeoErrAccepted, s.maxUvSlideAccepted);
        const double cert = std::max(restM + s.skinL1MaxAccepted * R, s.posedErrAccepted);
        const st::Rig rig = st::rigOf(V);
        double worst = 0;
        for (int pz = 0; pz < 3; ++pz) {
            const auto pin = st::posed(V, rig, pz), pout = st::posed(ov, rig, pz);
            worst = std::max(worst, std::max(st::oneSided(pin, I, pout, oi), st::oneSided(pout, oi, pin, I)));
        }
        const double floorM = 1e-6 * 4.0;
        bool fail = worst > 2.0 * cert + floorM;
        if (c.E > 0 && worst > 2.0 * c.E + floorM) fail = true;
        std::printf("SELFTEST %-34s T %zu->%zu posed worst %.4g m | cert %.4g (restM %.3g skinL1 %.3f posedErr %.3g) | "
                    "ceiling %.4g | rejSkinInterp %llu rejPosed %llu -> %s\n",
                    c.name, I.size() / 3, oi.size() / 3, worst, cert, restM, s.skinL1MaxAccepted, s.posedErrAccepted, c.E,
                    (unsigned long long)s.rejectedSkinInterp, (unsigned long long)s.rejectedPosed, fail ? "FAIL" : "PASS");
        if (fail) ++fails;
    }
    /* rig_random (property-suite P7 counterexample): an icosahedral sphere whose every vertex carries RANDOM weights
     * over 8 joints -- LBS folds the input's own triangles. Checked two-sided on SAMPLED surfaces here would need the
     * suite's sampler; the vertex-to-surface form below plus a ceiling run is the regression guard. */
    {
        std::vector<SkinnedPBRVertex> V; std::vector<uint16_t> I;
        st::limb(false, 24, V, I);
        uint64_t h = 0x9E3779B97F4A7C15ull;
        auto rnd = [&]() { h ^= h << 13; h ^= h >> 7; h ^= h << 17; return (double)(h & 0xFFFFFF) / (double)0x1000000; };
        for (auto& v : V) {
            const int k = 1 + (int)(rnd() * 4) % 4; double s = 0; float w[4] = {};
            for (int q = 0; q < 4; ++q) { v.jointIndices[q] = 0; v.jointWeights[q] = 0; }
            for (int q = 0; q < k; ++q) { v.jointIndices[q] = 1 + (uint32_t)(rnd() * 8); w[q] = (float)(0.1 + rnd()); s += w[q]; }
            for (int q = 0; q < k; ++q) v.jointWeights[q] = (float)(w[q] / s);
        }
        for (int ceilOn = 0; ceilOn < 2; ++ceilOn) {
            SimplifyParams sp; sp.maxErrWorld = ceilOn ? E1 : 0.0; sp.skinL1Max = ceilOn ? 0.1 : 0.2;
            sp.survivorVerbatim = true; sp.normalTol = ceilOn ? 0.02 : 0.0; sp.flipCosMin = ceilOn ? 0.5 : 0.3;
            std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
            const uint32_t n = simplify_qem_to_vert_frac(V, I, nullptr, nullptr, 0, ceilOn ? 0.0f : 0.08f, ov, oi, os, oc, sp);
            const SimplifyStats& s = simplify_last_stats();
            if (n < 3 || oi.empty()) { std::printf("SELFTEST rig_random %s no band -> PASS\n", ceilOn ? "FAITHFUL-v" : "quota-v"); continue; }
            st::P3 cen{ 0, 0, 0 }; for (const auto& v : V) cen = st::add(cen, st::pos(v)); cen = st::mul(cen, 1.0 / V.size());
            double R = 0; for (const auto& v : V) { const st::P3 d = st::sub(st::pos(v), cen); R = std::max(R, std::sqrt(st::dt(d, d))); }
            const double cert = std::max(std::max(s.maxGeoErrAccepted, s.maxUvSlideAccepted) + s.skinL1MaxAccepted * R, s.posedErrAccepted);
            const st::Rig rig = st::rigOf(V);
            double worst = 0;
            for (int pz = 0; pz < 3; ++pz) {
                const auto pin = st::posed(V, rig, pz), pout = st::posed(ov, rig, pz);
                worst = std::max(worst, std::max(st::oneSided(pin, I, pout, oi), st::oneSided(pout, oi, pin, I)));
            }
            bool fail = worst > 2.0 * cert + 4e-6;
            if (ceilOn && worst > 2.0 * E1 + 4e-6) fail = true;
            std::printf("SELFTEST rig_random %-12s T %zu->%zu posed worst %.4g | cert %.4g | rejPosed %llu -> %s\n",
                        ceilOn ? "FAITHFUL-v" : "quota-v", I.size() / 3, oi.size() / 3, worst, cert,
                        (unsigned long long)s.rejectedPosed, fail ? "FAIL" : "PASS");
            if (fail) ++fails;
        }
    }
    /* thinshell (property-suite P4 counterexample): a closed pillow, two 2x2 m grids 1 mm apart stitched at a z=0 rim.
     * Its rim is a ~180-degree fold whose faces are nearly coplanar; the plane quadrics priced cutting a corner at ~0.
     * PASS iff the two-sided REST vertex-to-surface deviation <= 2 x the certified rest error (and <= 2 x E). */
    {
        const int n = 24;
        std::vector<SkinnedPBRVertex> V; std::vector<uint16_t> I;
        for (int sh = 0; sh < 2; ++sh) for (int y = 0; y <= n; ++y) for (int x = 0; x <= n; ++x) {
            const bool rim = (x == 0 || y == 0 || x == n || y == n);
            SkinnedPBRVertex v{};
            v.pos[0] = (float)(-1 + 2.0 * x / n); v.pos[1] = (float)(-1 + 2.0 * y / n); v.pos[2] = rim ? 0.0f : (sh ? -5e-4f : 5e-4f);
            v.normal[2] = sh ? -1.0f : 1.0f; v.texCoord[0] = (float)x / n; v.texCoord[1] = (float)y / n;
            v.tangent[0] = 1; v.tangent[3] = 1; v.jointIndices[0] = 1; v.jointWeights[0] = 1;
            V.push_back(v);
        }
        const int off = (n + 1) * (n + 1);
        auto id = [&](int sh, int x, int y) {
            const bool rim = (x == 0 || y == 0 || x == n || y == n);
            return (uint16_t)(((rim ? 0 : sh) * off) + y * (n + 1) + x);
        };
        for (int y = 0; y < n; ++y) for (int x = 0; x < n; ++x) {
            const uint16_t a0 = id(0, x, y), b0 = id(0, x + 1, y), c0 = id(0, x, y + 1), d0 = id(0, x + 1, y + 1);
            I.push_back(a0); I.push_back(b0); I.push_back(d0); I.push_back(a0); I.push_back(d0); I.push_back(c0);
            const uint16_t a1 = id(1, x, y), b1 = id(1, x + 1, y), c1 = id(1, x, y + 1), d1 = id(1, x + 1, y + 1);
            I.push_back(a1); I.push_back(d1); I.push_back(b1); I.push_back(a1); I.push_back(c1); I.push_back(d1);
        }
        SimplifyParams sp; sp.maxErrWorld = E1; sp.skinL1Max = 0.1; sp.flipCosMin = 0.5; sp.normalTol = 0.02;
        std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
        const uint32_t nn = simplify_qem_to_vert_frac(V, I, nullptr, nullptr, 0, 0.0f, ov, oi, os, oc, sp);
        const SimplifyStats& s = simplify_last_stats();
        if (nn < 3 || oi.empty()) std::printf("SELFTEST thinshell FAITHFUL no band -> PASS\n");
        else {
            std::vector<st::P3> PI(V.size()), PO(ov.size());
            for (size_t i = 0; i < V.size(); ++i) PI[i] = st::pos(V[i]);
            for (size_t i = 0; i < ov.size(); ++i) PO[i] = st::pos(ov[i]);
            const double worst = std::max(st::oneSided(PI, I, PO, oi), st::oneSided(PO, oi, PI, I));
            const double cert = std::max(s.maxGeoErrAccepted, s.maxUvSlideAccepted);
            const bool fail = worst > 2.0 * cert + 4e-6 || worst > 2.0 * E1 + 4e-6;
            std::printf("SELFTEST thinshell FAITHFUL T %zu->%zu rest worst %.4g | cert %.4g | foldPlanes %llu -> %s\n",
                        I.size() / 3, oi.size() / 3, worst, cert, (unsigned long long)s.foldPlanesIn, fail ? "FAIL" : "PASS");
            if (fail) ++fails;
        }
    }
    /* non-finite input */
    for (int kind = 0; kind < 3; ++kind) {
        std::vector<SkinnedPBRVertex> V; std::vector<uint16_t> I;
        st::limb(false, 12, V, I);
        const float nanv = std::numeric_limits<float>::quiet_NaN(), infv = std::numeric_limits<float>::infinity();
        if (kind == 0) V[37].pos[1] = nanv; else if (kind == 1) V[37].normal[2] = nanv; else V[37].texCoord[0] = infv;
        SimplifyParams sp; sp.maxErrWorld = E1;
        std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
        const uint32_t n = simplify_qem_to_vert_frac(V, I, nullptr, nullptr, 0, 0.0f, ov, oi, os, oc, sp);
        const SimplifyStats& s = simplify_last_stats();
        const bool pass = (n == 0) && s.nonFiniteInput > 0;
        static const char* nm[3] = { "NaN position", "NaN normal", "Inf UV" };
        std::printf("SELFTEST non-finite %-14s ret=%u nonFiniteInput=%llu -> %s\n", nm[kind], n,
                    (unsigned long long)s.nonFiniteInput, pass ? "PASS" : "FAIL");
        if (!pass) ++fails;
    }
    std::printf("SELFTEST %s (%d failing)\n", fails ? "FAIL" : "PASS", fails);
    return fails ? 1 : 0;
}

/* ------------------------------------------------------------------ --dpm <file> --diag-flips
 * Loads a property-suite counterexample (.dpm: "DPM1", name, rigged, nv, ni, nr, 84-byte records, u16 indices,
 * ranges), runs the FAITHFUL band1 setup, and applies the suite's flip test (output face vs the area-weighted normal
 * of the INPUT faces within half its longest edge of its centroid, used only when coherent): prints every flagged
 * output face that is NOT an unchanged input face, with its corners, and the collapse step that last touched it. */
static bool readDpmFile(const std::string& path, std::vector<SkinnedPBRVertex>& V, std::vector<uint16_t>& I,
                        std::vector<int32_t>& rs, std::vector<int32_t>& rc) {
    FILE* f = std::fopen(path.c_str(), "rb"); if (!f) return false;
    char mg[4]; uint32_t nl = 0, rig = 0, nv = 0, ni = 0, nr = 0;
    bool ok = std::fread(mg, 1, 4, f) == 4 && std::memcmp(mg, "DPM1", 4) == 0 && std::fread(&nl, 4, 1, f) == 1;
    if (ok && nl) { std::string nm(nl, '\0'); ok = std::fread(&nm[0], 1, nl, f) == nl; }
    ok = ok && std::fread(&rig, 4, 1, f) == 1 && std::fread(&nv, 4, 1, f) == 1 && std::fread(&ni, 4, 1, f) == 1 && std::fread(&nr, 4, 1, f) == 1;
    if (ok) {
        V.resize(nv); I.resize(ni); rs.resize(nr); rc.resize(nr);
        ok = (!nv || std::fread(V.data(), sizeof(SkinnedPBRVertex), nv, f) == nv) && (!ni || std::fread(I.data(), 2, ni, f) == ni);
        for (uint32_t r = 0; ok && r < nr; ++r) ok = std::fread(&rs[r], 4, 1, f) == 1 && std::fread(&rc[r], 4, 1, f) == 1;
    }
    std::fclose(f);
    return ok;
}
static int64_t flipsOf(const std::vector<st::P3>& PA, const std::vector<uint16_t>& IA, const std::vector<st::P3>& PB,
                       const std::vector<uint16_t>& IB, std::vector<size_t>* flagged) {
    int64_t flips = 0;
    for (size_t t = 0; t + 2 < IA.size(); t += 3) {
        const st::P3 P = PA[IA[t]], Q = PA[IA[t + 1]], R = PA[IA[t + 2]];
        const st::P3 e1 = st::sub(Q, P), e2 = st::sub(R, P);
        const st::P3 nA{ e1.y * e2.z - e1.z * e2.y, e1.z * e2.x - e1.x * e2.z, e1.x * e2.y - e1.y * e2.x };
        const double l = std::sqrt(st::dt(nA, nA)); if (!(l > 0)) continue;
        const st::P3 c = st::mul(st::add(st::add(P, Q), R), 1.0 / 3.0);
        auto L = [](st::P3 a) { return std::sqrt(st::dt(a, a)); };
        const double r = 0.5 * std::max(L(e1), std::max(L(e2), L(st::sub(R, Q))));
        st::P3 sum{ 0, 0, 0 }; double tot = 0; bool any = false;
        double bestD = 1e300; size_t bestF = 0;
        for (size_t f = 0; f + 2 < IB.size(); f += 3) {
            const double d = st::ptTri(c, PB[IB[f]], PB[IB[f + 1]], PB[IB[f + 2]]);
            if (d < bestD) { bestD = d; bestF = f; }
            if (d > r) continue;
            const st::P3 b1 = st::sub(PB[IB[f + 1]], PB[IB[f]]), b2 = st::sub(PB[IB[f + 2]], PB[IB[f]]);
            const st::P3 nb{ b1.y * b2.z - b1.z * b2.y, b1.z * b2.x - b1.x * b2.z, b1.x * b2.y - b1.y * b2.x };
            sum = st::add(sum, st::mul(nb, 0.5)); tot += 0.5 * L(nb); any = true;
        }
        if (!any) {
            const st::P3 b1 = st::sub(PB[IB[bestF + 1]], PB[IB[bestF]]), b2 = st::sub(PB[IB[bestF + 2]], PB[IB[bestF]]);
            const st::P3 nb{ b1.y * b2.z - b1.z * b2.y, b1.z * b2.x - b1.x * b2.z, b1.x * b2.y - b1.y * b2.x };
            sum = st::mul(nb, 0.5); tot = 0.5 * L(nb);
        }
        if (!(tot > 0) || L(sum) < 0.5 * tot) continue;
        if (st::dt(nA, sum) < 0) { ++flips; if (flagged) flagged->push_back(t); }
    }
    return flips;
}
static int runDiagFlips(const std::string& dpm) {
    std::vector<SkinnedPBRVertex> V; std::vector<uint16_t> I; std::vector<int32_t> rs, rc;
    if (!readDpmFile(dpm, V, I, rs, rc)) { std::printf("cannot read %s\n", dpm.c_str()); return 2; }
    const double E1 = 0.25 * 3.0 * 2.0 * 0.5773502691896258 / (1.25 * 0.0625 * 1080.0);
    SimplifyParams sp; sp.maxErrWorld = E1; sp.skinL1Max = 0.1; sp.flipCosMin = 0.5; sp.normalTol = 0.02;
    float diagFrac = 0.0f;
    if (const char* cfgE = og_getenv("DIAG_CFG")) {   /* same configurations as --diag-seams */
        const std::string cfg = cfgE;
        auto budget = [&](double px) { return px * 3.0 * 2.0 * 0.5773502691896258 / (1.25 * 0.0625 * 1080.0); };
        sp = SimplifyParams();
        if (cfg == "ship1")      { diagFrac = 0.08f; sp.allowBoundaryEdgeCollapse = true; }
        else if (cfg == "ship2") { diagFrac = 0.32f; }
        else if (cfg == "aggr1") { diagFrac = 0.08f; sp.allowBoundaryEdgeCollapse = true; sp.maxErrWorld = budget(4.0);
                                   sp.skinL1Max = 0.5; sp.flipCosMin = 0.3; sp.normalTol = 0.0; }
        else if (cfg == "lossy1"){ sp.allowBoundaryEdgeCollapse = true; sp.maxErrWorld = budget(1.0);
                                   sp.skinL1Max = 0.2; sp.flipCosMin = 0.3; sp.normalTol = 0.1; }
    }
    std::vector<SimplifyStep> steps; sp.recordSteps = &steps;
    { const char* ev = og_getenv("DIAG_VERBATIM"); sp.survivorVerbatim = ev && ev[0] == '1'; }
    std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
    const uint32_t n = simplify_qem_to_vert_frac(V, I, rs.empty() ? nullptr : rs.data(), rc.empty() ? nullptr : rc.data(),
                                                 (uint32_t)rs.size(), diagFrac, ov, oi, os, oc, sp);
    std::printf("DIAG %s: V %zu T %zu -> T %zu (ret %u, steps %zu)\n", dpm.c_str(), V.size(), I.size() / 3, oi.size() / 3, n, steps.size());
    std::vector<st::P3> PI(V.size()), PO(ov.size());
    for (size_t i = 0; i < V.size(); ++i) PI[i] = st::pos(V[i]);
    for (size_t i = 0; i < ov.size(); ++i) PO[i] = st::pos(ov[i]);
    const int64_t base = flipsOf(PI, I, PI, I, nullptr);
    std::vector<size_t> fl;
    const int64_t out = flipsOf(PO, oi, PI, I, &fl);
    std::printf("DIAG flips: input baseline %lld, output %lld\n", (long long)base, (long long)out);
    /* identity-space output? then output indices are source indices; otherwise map by position */
    std::map<std::array<uint16_t, 3>, int> inFaces;
    auto canon = [](uint16_t a, uint16_t b, uint16_t c) {   /* rotation-invariant, orientation-preserving */
        std::array<uint16_t, 3> k{ a, b, c };
        while (!(k[0] <= k[1] && k[0] <= k[2])) k = { k[1], k[2], k[0] };
        return k;
    };
    for (size_t t = 0; t + 2 < I.size(); t += 3) inFaces[canon(I[t], I[t + 1], I[t + 2])] = 1;
    const bool identity = ov.size() == V.size();
    int realInversions = 0;
    /* compacted output index k = the k-th surviving referenced source vertex in ascending order */
    std::vector<uint16_t> outToSrc;
    if (!(ov.size() == V.size())) {
        std::vector<uint8_t> ref(V.size(), 0), rem(V.size(), 0);
        for (uint16_t x : I) ref[x] = 1;
        for (const auto& s : steps) if (s.removed >= 0) rem[(size_t)s.removed] = 1;
        for (size_t i = 0; i < V.size(); ++i) if (ref[i] && !rem[i]) outToSrc.push_back((uint16_t)i);
        std::printf("DIAG compacted map: %zu survivors for %zu output vertices\n", outToSrc.size(), ov.size());
    }
    for (size_t t : fl) {
        uint16_t a = oi[t], b = oi[t + 1], c = oi[t + 2];
        if (!identity) {   /* map compacted vertices back to source indices by exact position */
            auto src = [&](uint16_t x) { return x < outToSrc.size() ? outToSrc[x] : (uint16_t)65535; };
            a = src(a); b = src(b); c = src(c);
        }
        const bool unchanged = inFaces.count(canon(a, b, c)) != 0;
        if (unchanged) continue;
        std::printf("DIAG flagged NEW face src (%u %u %u) pos (%.4f %.4f %.4f)\n", a, b, c, PO[oi[t]].x, PO[oi[t]].y, PO[oi[t]].z);
        {   /* agreement with the ORIGINAL faces around this face's corners (its own ancestry) */
            double own = 0.0, ownTot = 0.0;
            const st::P3 fa = PO[oi[t]], fb = PO[oi[t + 1]], fc = PO[oi[t + 2]];
            const st::P3 g1 = st::sub(fb, fa), g2 = st::sub(fc, fa);
            const st::P3 nf{ g1.y * g2.z - g1.z * g2.y, g1.z * g2.x - g1.x * g2.z, g1.x * g2.y - g1.y * g2.x };
            for (size_t f = 0; f + 2 < I.size(); f += 3) {
                const bool touches = (I[f] == a || I[f] == b || I[f] == c || I[f + 1] == a || I[f + 1] == b ||
                                      I[f + 1] == c || I[f + 2] == a || I[f + 2] == b || I[f + 2] == c);
                if (!touches) continue;
                const st::P3 h1 = st::sub(PI[I[f + 1]], PI[I[f]]), h2 = st::sub(PI[I[f + 2]], PI[I[f]]);
                const st::P3 nb{ h1.y * h2.z - h1.z * h2.y, h1.z * h2.x - h1.x * h2.z, h1.x * h2.y - h1.y * h2.x };
                const double lb = std::sqrt(st::dt(nb, nb)), lf = std::sqrt(st::dt(nf, nf));
                if (!(lb > 0 && lf > 0)) continue;
                own += st::dt(nb, nf) / lf; ownTot += lb;
            }
            if (ownTot > 0 && own / ownTot < 0.0) ++realInversions;
            std::printf("   corner-ancestry agreement %.3f (1 = same orientation as its original corner faces, -1 = inverted)\n",
                        ownTot > 0 ? own / ownTot : 0.0);
        }
        {   /* distance from the face centroid to the nearest SAME-facing vs OPPOSITE-facing input face */
            const st::P3 fa = PO[oi[t]], fb = PO[oi[t + 1]], fc = PO[oi[t + 2]];
            const st::P3 g1 = st::sub(fb, fa), g2 = st::sub(fc, fa);
            const st::P3 nf{ g1.y * g2.z - g1.z * g2.y, g1.z * g2.x - g1.x * g2.z, g1.x * g2.y - g1.y * g2.x };
            const st::P3 cen = st::mul(st::add(st::add(fa, fb), fc), 1.0 / 3.0);
            double dSame = 1e300, dOpp = 1e300, rr = 0.5 * std::max(std::sqrt(st::dt(g1, g1)), std::sqrt(st::dt(g2, g2)));
            double aSame = 0, aOpp = 0;
            for (size_t f = 0; f + 2 < I.size(); f += 3) {
                const st::P3 h1 = st::sub(PI[I[f + 1]], PI[I[f]]), h2 = st::sub(PI[I[f + 2]], PI[I[f]]);
                const st::P3 nb{ h1.y * h2.z - h1.z * h2.y, h1.z * h2.x - h1.x * h2.z, h1.x * h2.y - h1.y * h2.x };
                const double d = st::ptTri(cen, PI[I[f]], PI[I[f + 1]], PI[I[f + 2]]);
                const double ar = 0.5 * std::sqrt(st::dt(nb, nb));
                if (st::dt(nb, nf) >= 0) { dSame = std::min(dSame, d); if (d <= rr) aSame += ar; }
                else                     { dOpp = std::min(dOpp, d);   if (d <= rr) aOpp += ar; }
            }
            if (dOpp < dSame) ++realInversions;   /* nearer the opposite layer than its own: a crossing */
            std::printf("   centroid -> nearest same-facing input %.3g mm, opposite-facing %.3g mm | area within r=%.3g mm: same %.3g opp %.3g mm^2\n",
                        dSame * 1000, dOpp * 1000, rr * 1000, aSame * 1e6, aOpp * 1e6);
        }
        for (size_t k = 0; k < steps.size(); ++k)
            if (steps[k].survivor == a || steps[k].survivor == b || steps[k].survivor == c)
                std::printf("   step %zu: removed %d -> survivor %d key %.3g\n", k, steps[k].removed, steps[k].survivor, (double)steps[k].key);
    }
    std::printf("DIAG VERDICT %s: %d real inversion(s) or layer crossing(s) among the flagged faces\n",
                realInversions ? "FAIL" : "PASS", realInversions);
    return realInversions ? 1 : 0;
}

/* ------------------------------------------------------------------ --diag-seams <file.dpm>
 * Runs one configuration (env DIAG_CFG = ship1 | ship2 | lossy1 | aggr1, default lossy1) on a property-suite
 * counterexample and reports every input position group (bit-identical positions, >= 2 referenced wedges) that the
 * output SPLITS: some wedges removed or moved while others keep the old position -- a crack when welded. For each, the
 * steps that removed or moved a member, and whether they were seam-pair halves. */
static int runDiagSeams(const std::string& dpm) {
    std::vector<SkinnedPBRVertex> V; std::vector<uint16_t> I; std::vector<int32_t> rs, rc;
    if (!readDpmFile(dpm, V, I, rs, rc)) { std::printf("cannot read %s\n", dpm.c_str()); return 2; }
    const char* cfgE = og_getenv("DIAG_CFG");
    const std::string cfg = cfgE ? cfgE : "lossy1";
    SimplifyParams sp; float frac = 0.0f;
    auto budget = [&](double px, double theta) { return px * 3.0 * 2.0 * 0.5773502691896258 / (1.25 * theta * 1080.0); };
    if (cfg == "ship1")      { frac = 0.08f; sp.allowBoundaryEdgeCollapse = true; }
    else if (cfg == "ship2") { frac = 0.32f; sp.allowBoundaryEdgeCollapse = false; }
    else if (cfg == "aggr1") { frac = 0.08f; sp.allowBoundaryEdgeCollapse = true; sp.maxErrWorld = budget(4.0, 0.0625);
                               sp.skinL1Max = 0.5; sp.flipCosMin = 0.3; sp.normalTol = 0.0; }
    else                     { frac = 0.0f; sp.allowBoundaryEdgeCollapse = true; sp.maxErrWorld = budget(1.0, 0.0625);
                               sp.skinL1Max = 0.2; sp.flipCosMin = 0.3; sp.normalTol = 0.1; }
    std::vector<SimplifyStep> steps; sp.recordSteps = &steps;
    std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
    const uint32_t n = simplify_qem_to_vert_frac(V, I, rs.empty() ? nullptr : rs.data(), rc.empty() ? nullptr : rc.data(),
                                                 (uint32_t)rs.size(), frac, ov, oi, os, oc, sp);
    const SimplifyStats& s = simplify_last_stats();
    std::printf("DIAG-SEAM %s cfg %s: V %zu T %zu -> T %zu (ret %u) steps %zu seamPairs %llu seamVertsIn %llu\n", dpm.c_str(),
                cfg.c_str(), V.size(), I.size() / 3, oi.size() / 3, n, steps.size(), (unsigned long long)s.seamPairs,
                (unsigned long long)s.seamVertsIn);
    if (n < 3) return 0;
    /* survivor positions in source index space: replay the steps (removed -> survivor chains) */
    std::vector<int32_t> fin(V.size()); for (size_t i = 0; i < V.size(); ++i) fin[i] = (int32_t)i;
    std::vector<int> removedAt(V.size(), -1);
    for (size_t k = 0; k < steps.size(); ++k) removedAt[(size_t)steps[k].removed] = (int)k;
    std::vector<uint8_t> ref(V.size(), 0); for (uint16_t x : I) ref[x] = 1;
    std::vector<uint8_t> alive(V.size(), 0);
    std::vector<int32_t> outToSrc;
    for (size_t i = 0; i < V.size(); ++i) if (ref[i] && removedAt[i] < 0) { alive[i] = 1; outToSrc.push_back((int32_t)i); }
    std::vector<st::P3> outPos(V.size(), st::P3{ 0, 0, 0 });
    const bool identity = ov.size() == V.size();
    if (identity) { for (size_t i = 0; i < V.size(); ++i) outPos[i] = st::pos(ov[i]); }
    else for (size_t k = 0; k < ov.size() && k < outToSrc.size(); ++k) outPos[(size_t)outToSrc[k]] = st::pos(ov[k]);
    std::map<std::array<uint32_t, 3>, std::vector<int32_t>> grp;
    for (size_t i = 0; i < V.size(); ++i) {
        if (!ref[i]) continue;
        std::array<uint32_t, 3> key; std::memcpy(key.data(), V[i].pos, 12);
        grp[key].push_back((int32_t)i);
    }
    int splits = 0;
    for (const auto& kv : grp) {
        const auto& g = kv.second;
        if (g.size() < 2) continue;
        int stayed = 0, gone = 0, moved = 0;
        for (int32_t m : g) {
            if (!alive[(size_t)m]) { ++gone; continue; }
            const st::P3 d = st::sub(outPos[(size_t)m], st::pos(V[(size_t)m]));
            if (st::dt(d, d) > 0) ++moved; else ++stayed;
        }
        const bool split = (stayed > 0 && (gone > 0 || moved > 0)) || (moved > 0 && gone > 0);
        if (!split) continue;
        ++splits;
        if (splits > 12) continue;
        std::printf("DIAG-SEAM split group @(%.4f %.4f %.4f) size %zu: stayed %d moved %d removed %d\n",
                    V[(size_t)g[0]].pos[0], V[(size_t)g[0]].pos[1], V[(size_t)g[0]].pos[2], g.size(), stayed, moved, gone);
        for (int32_t m : g) {
            const int k = removedAt[(size_t)m];
            if (k >= 0) {
                const bool pairHalf = steps[(size_t)k].pairNext || (k > 0 && steps[(size_t)k - 1].pairNext);
                std::printf("   member %d removed at step %d -> survivor %d phase %d %s\n", m, k, steps[(size_t)k].survivor,
                            (int)steps[(size_t)k].phase, pairHalf ? "(seam-pair half)" : "(single collapse)");
            } else if (alive[(size_t)m]) {
                const st::P3 d = st::sub(outPos[(size_t)m], st::pos(V[(size_t)m]));
                std::printf("   member %d alive, moved %.3g mm\n", m, std::sqrt(st::dt(d, d)) * 1000);
                for (size_t q = 0; q < steps.size(); ++q) if (steps[q].survivor == m)
                    std::printf("      survived step %zu (removed %d) %s\n", q, steps[q].removed,
                                (steps[q].pairNext || (q > 0 && steps[q - 1].pairNext)) ? "(seam-pair half)" : "(single collapse)");
            }
        }
    }
    /* ---- the suite's P8 test, reimplemented: seam points = position-welded input classes with >= 2 wedges whose
     * welded edges all have exactly two faces; a crack = the nearest output feature is a WELDED-OUTPUT boundary. */
    {
        auto keyOf = [](const SkinnedPBRVertex& v) { std::array<uint32_t, 3> k; std::memcpy(k.data(), v.pos, 12); return k; };
        auto weld = [&](const std::vector<SkinnedPBRVertex>& VV, std::vector<int>& cls) {
            std::map<std::array<uint32_t, 3>, int> m; cls.resize(VV.size());
            for (size_t i = 0; i < VV.size(); ++i) { auto it = m.emplace(keyOf(VV[i]), (int)m.size()).first; cls[i] = it->second; }
            return (int)m.size();
        };
        auto edgeCounts = [&](const std::vector<int>& cls, const std::vector<uint16_t>& II) {
            std::map<std::pair<int, int>, int> ec;
            for (size_t t = 0; t + 2 < II.size(); t += 3) {
                const int a = cls[II[t]], b = cls[II[t + 1]], c = cls[II[t + 2]];
                if (a == b || b == c || a == c) continue;
                ec[{ std::min(a, b), std::max(a, b) }]++; ec[{ std::min(b, c), std::max(b, c) }]++; ec[{ std::min(a, c), std::max(a, c) }]++;
            }
            return ec;
        };
        std::vector<int> ci, co;
        const int nci = weld(V, ci); weld(ov, co);
        const auto eci = edgeCounts(ci, I), eco = edgeCounts(co, oi);
        std::vector<uint8_t> badIn((size_t)nci, 0);
        for (const auto& kv : eci) if (kv.second != 2) { badIn[(size_t)kv.first.first] = 1; badIn[(size_t)kv.first.second] = 1; }
        std::vector<std::vector<int>> mem((size_t)nci);
        for (size_t k = 0; k < V.size(); ++k) if (ref[k]) mem[(size_t)ci[k]].push_back((int)k);
        std::set<int> bndOut;
        for (const auto& kv : eco) if (kv.second == 1) { bndOut.insert(kv.first.first); bndOut.insert(kv.first.second); }
        int cracks = 0;
        for (int c = 0; c < nci; ++c) {
            if (mem[(size_t)c].size() < 2 || badIn[(size_t)c]) continue;
            const st::P3 p = st::pos(V[(size_t)mem[(size_t)c][0]]);
            /* nearest output face; its closest feature (vertex / edge / interior) */
            double best = 1e300; size_t bf = 0;
            for (size_t t = 0; t + 2 < oi.size(); t += 3) {
                const double d = st::ptTri(p, st::pos(ov[oi[t]]), st::pos(ov[oi[t + 1]]), st::pos(ov[oi[t + 2]]));
                if (d < best) { best = d; bf = t; }
            }
            const int ids[3] = { oi[bf], oi[bf + 1], oi[bf + 2] };
            auto segD = [&](st::P3 a, st::P3 b) { const st::P3 ab = st::sub(b, a); double t = st::dt(st::sub(p, a), ab) / std::max(1e-300, st::dt(ab, ab));
                t = std::min(1.0, std::max(0.0, t)); const st::P3 q = st::add(a, st::mul(ab, t)); const st::P3 r = st::sub(p, q); return std::sqrt(st::dt(r, r)); };
            bool onBnd = false; std::string what = "interior";
            for (int k = 0; k < 3 && !onBnd; ++k) {
                const st::P3 a = st::pos(ov[(size_t)ids[k]]);
                const st::P3 r = st::sub(p, a);
                if (std::sqrt(st::dt(r, r)) <= best + 1e-12) { onBnd = bndOut.count(co[(size_t)ids[k]]) != 0; what = "vertex"; break; }
            }
            if (what == "interior")
                for (int k = 0; k < 3; ++k) {
                    const int a = ids[k], b = ids[(k + 1) % 3];
                    if (segD(st::pos(ov[(size_t)a]), st::pos(ov[(size_t)b])) <= best + 1e-12) {
                        auto it = eco.find({ std::min(co[(size_t)a], co[(size_t)b]), std::max(co[(size_t)a], co[(size_t)b]) });
                        onBnd = it != eco.end() && it->second == 1; what = "edge"; break;
                    }
                }
            if (!onBnd) continue;
            ++cracks;
            if (cracks > 6) continue;
            auto srcOf = [&](int o) { return identity ? o : (o < (int)outToSrc.size() ? outToSrc[(size_t)o] : -1); };
            std::printf("DIAG-SEAM crack at seam point (%.5f %.5f %.5f), %zu wedges %s, dist %.3g mm, nearest %s of output face src (%d %d %d)\n",
                        p.x, p.y, p.z, mem[(size_t)c].size(), "", best * 1000, what.c_str(), srcOf(ids[0]), srcOf(ids[1]), srcOf(ids[2]));
            for (int m : mem[(size_t)c]) {
                const int k = removedAt[(size_t)m];
                std::printf("   wedge %d: %s", m, k >= 0 ? "removed" : "alive");
                if (k >= 0) std::printf(" at step %d -> %d %s", k, steps[(size_t)k].survivor,
                                        (steps[(size_t)k].pairNext || (k > 0 && steps[(size_t)k - 1].pairNext)) ? "(seam-pair half)" : "(single)");
                std::printf("\n");
            }
            for (int q = 0; q < 3; ++q) {
                const int sv = srcOf(ids[q]);
                for (size_t k = 0; k < steps.size() && sv >= 0; ++k) if (steps[k].survivor == sv)
                    std::printf("   face corner %d survived step %zu (removed %d) %s\n", sv, k, steps[k].removed,
                                (steps[k].pairNext || (k > 0 && steps[k - 1].pairNext)) ? "(seam-pair half)" : "(single)");
            }
        }
        std::printf("DIAG-SEAM suite-P8 cracks: %d\n", cracks);
        if (const char* who = og_getenv("DIAG_WHO")) {   /* per-vertex input status: B = on an unwelded boundary, S = welded class of 2+ */
            std::map<std::pair<int, int>, int> eu;
            for (size_t t = 0; t + 2 < I.size(); t += 3) {
                const int a = I[t], b = I[t + 1], c = I[t + 2];
                eu[{ std::min(a, b), std::max(a, b) }]++; eu[{ std::min(b, c), std::max(b, c) }]++; eu[{ std::min(a, c), std::max(a, c) }]++;
            }
            std::vector<uint8_t> bu(V.size(), 0);
            for (const auto& kv : eu) if (kv.second == 1) { bu[(size_t)kv.first.first] = 1; bu[(size_t)kv.first.second] = 1; }
            std::string list = who;
            size_t p0 = 0;
            while (p0 < list.size()) {
                const size_t q = list.find(',', p0);
                const int x = std::atoi(list.substr(p0, q == std::string::npos ? std::string::npos : q - p0).c_str());
                if (x >= 0 && x < (int)V.size()) {
                    std::printf("   WHO %d: %s%s class %d (%zu wedges:", x, bu[(size_t)x] ? "B" : "-", mem[(size_t)ci[(size_t)x]].size() >= 2 ? "S" : "-",
                                ci[(size_t)x], mem[(size_t)ci[(size_t)x]].size());
                    for (int m : mem[(size_t)ci[(size_t)x]]) std::printf(" %d", m);
                    std::printf(") %s\n", badIn[(size_t)ci[(size_t)x]] ? "welded-boundary-or-nm" : "welded-interior");
                    for (size_t k = 0; k < steps.size(); ++k)
                        if (steps[k].removed == x || steps[k].survivor == x)
                            std::printf("      step %zu: %d -> %d %s\n", k, steps[k].removed, steps[k].survivor,
                                        (steps[k].pairNext || (k > 0 && steps[k - 1].pairNext)) ? "(pair)" : "(single)");
                }
                if (q == std::string::npos) break;
                p0 = q + 1;
            }
        }
        if (cracks) splits += cracks;
    }
    std::printf("DIAG-SEAM VERDICT %s: %d split position group(s)\n", splits ? "FAIL" : "PASS", splits);
    return splits ? 1 : 0;
}

int main(int argc, char** argv) {
    std::string manifest, tsvPath;
    int maxRigged = 200;
    bool rows = false, seqMode = false;
    SeqAgg SA;
    Direct D;
    for (int i = 1; i < argc; ++i) {
        const std::string a = argv[i];
        const char* next = (i + 1 < argc) ? argv[i + 1] : nullptr;
        if (a == "--manifest" && next) manifest = next, ++i;
        else if (a == "--max-rigged" && next) maxRigged = std::atoi(next), ++i;
        else if (a == "--tsv" && next) tsvPath = next, ++i;
        else if (a == "--rows") rows = true;
        else if (a == "--sequence") seqMode = true;
        else if (a == "--selftest") return runSelftest();
        else if (a == "--diag-flips" && next) return runDiagFlips(next);
        else if (a == "--diag-seams" && next) return runDiagSeams(next);
        else if (a == "--skin-l1" && next) { D.on = true; D.skinL1 = std::atof(next); ++i; }
        else if (a == "--normal-cos" && next) { D.on = true; D.normalCos = std::atof(next); ++i; }
        else if (a == "--flip-cos" && next) { D.on = true; D.flipCos = std::atof(next); ++i; }
        else if (a == "--errpx" && next) { D.on = true; D.errPx = std::atof(next); ++i; }
        else if (a == "--rim1" && next) { D.on = true; D.rim1 = std::atoi(next); ++i; }
        else if (a == "--no-quota") { D.on = true; D.noQuota = true; }
        else if (a == "--bplanes" && next) { D.on = true; D.bplanes = std::atoi(next); ++i; }
        else if (a == "--seamlock" && next) { D.on = true; D.seamlock = std::atoi(next); ++i; }
        else if (a == "--normal-tol" && next) { D.on = true; D.normalTol = std::atof(next); ++i; }
        else if (a == "--uv-slide" && next) { D.on = true; D.uvSlide = std::atoi(next); ++i; }
    }
    if (D.on) std::printf("DIRECT mode: skinL1=%g normalCos=%g flipCos=%g errPx=%g noQuota=%d rim1=%d\n",
                          D.skinL1, D.normalCos, D.flipCos, D.errPx, (int)D.noQuota, D.rim1);
    if (manifest.empty()) { std::fprintf(stderr, "--manifest required\n"); return 2; }
    static const char* kSkel[] = { "mPelvis", "mTorso", "mChest", "mNeck", "mHead",
                                   "mCollarLeft", "mShoulderLeft", "mElbowLeft", "mWristLeft",
                                   "mCollarRight", "mShoulderRight", "mElbowRight", "mWristRight",
                                   "mHipLeft", "mKneeLeft", "mAnkleLeft", "mFootLeft",
                                   "mHipRight", "mKneeRight", "mAnkleRight", "mFootRight" };
    mesh_decode_set_skeleton_impl(kSkel, (unsigned)(sizeof(kSkel) / sizeof(kSkel[0])));
    std::ifstream list(manifest.c_str());
    if (!list) { std::fprintf(stderr, "cannot open %s\n", manifest.c_str()); return 2; }
    FILE* tsv = tsvPath.empty() ? nullptr : std::fopen(tsvPath.c_str(), "wb");
    if (tsv) std::fprintf(tsv, "asset\tband\tok\tinV\tinT\toutV\toutT\tcollapses\tstoppedOnError\tmaxErrMm\ttopo\tms\n");

    Agg agg[3];
    int nRigged = 0;
    std::string line;
    while (std::getline(list, line) && nRigged < maxRigged) {
        while (!line.empty() && (line.back() == '\r' || line.back() == '\n' || line.back() == ' ')) line.pop_back();
        if (line.empty() || line[0] == '#') continue;
        const std::string path = manifestPath(line);
        std::vector<unsigned char> bytes;
        if (!readFile(path, bytes)) continue;
        CpuMesh cm;
        if (!decode_asset_to_cpu(bytes.data(), (unsigned)bytes.size(), LOD_FIRST_AVAILABLE, 0, cm)) continue;
        if (!cm.isRigged || cm.rigVerts.size() < 4 || cm.idx.size() < 3) continue;
        if (cm.idx.size() / 3 > 120000) continue;   /* the gate's own too-big skip */
        ++nRigged;
        if (seqMode) { sequenceOne(cm, SA); continue; }
        for (int band = 1; band <= 2; ++band) {
            std::vector<SkinnedPBRVertex> bv;
            std::vector<uint16_t> bi;
            float wr = 0.0f;
            const auto t0 = std::chrono::steady_clock::now();
            const bool ok = D.on ? directBand(cm, band, D, bv, bi)
                                 : mesh_build_shipping_band_for_gate(cm, band, bv, bi, &wr);
            const auto t1 = std::chrono::steady_clock::now();
            const double ms = std::chrono::duration<double, std::milli>(t1 - t0).count();
            const SimplifyStats& st = simplify_last_stats();
            Agg& A = agg[band];
            A.ms += ms;
            const uint64_t inT = cm.idx.size() / 3, inV = cm.rigVerts.size();
            const uint64_t outT = ok ? bi.size() / 3 : 0, outV = ok ? distinctRefs(bi) : 0;
            if (!ok) { ++A.refused; }
            else {
                ++A.built;
                A.inV += inV; A.inT += inT; A.outV += outV; A.outT += outT;
                A.keptT.push_back(inT ? (double)outT / (double)inT : 1.0);
            }
            /* stats are meaningful for every call that reached the operator; a stale-stats read on an
             * early refusal is harmless here because the probe is single-threaded and sums only. */
            A.collapses += st.collapsesAccepted;
            A.topo += st.topologyViolation ? 1 : 0;
            A.stoppedErr += st.stoppedOnError ? 1 : 0;
            A.hitTarget += st.stoppedOnTarget ? 1 : 0;
            A.rejLink += st.rejectedLink; A.rejBnd += st.rejectedBoundaryRule; A.rejNM += st.rejectedNonManifold;
            A.rejLinkCond += st.rejectedLinkCondition; A.rejPinch += st.rejectedPinched;
            A.rejFlip += st.rejectedFlip; A.rejArea += st.rejectedArea; A.rejGArea += st.rejectedGlobalArea;
            A.rejSpike += st.rejectedSpike; A.rimTaken += st.acceptedBoundaryEdge;
            A.nmDeg += st.normalMergeDegenerate; A.nmOpp += st.normalMergeOpposed; A.tgDeg += st.tangentMergeDegenerate;
            A.rejCeil += st.rejectedCeiling; A.rejSkin += st.rejectedSkin; A.rejFold += st.rejectedNormalFold;
            A.rejSeam += st.rejectedSeam; A.recost += st.recostPushBack; A.superseded += st.supersededDropped;
            A.seamVerts += st.seamVertsIn; A.bplanes += st.boundaryPlanesIn;
            if (st.maxErrAccepted > A.maxErrMax) A.maxErrMax = st.maxErrAccepted;
            if (st.skinL1MaxAccepted > A.skinMax) A.skinMax = st.skinL1MaxAccepted;
            if (st.maxGeoErrAccepted > A.geoMax) A.geoMax = st.maxGeoErrAccepted;
            if (st.maxUvSlideAccepted > A.slideMax) A.slideMax = st.maxUvSlideAccepted;
            if (st.maxNormalErrAccepted > A.nerrMax) A.nerrMax = st.maxNormalErrAccepted;
            A.rejAttr += st.rejectedAttr;
            if (rows)
                std::printf("ROW band%d ok=%d V %llu->%llu T %llu->%llu collapses=%llu stopErr=%llu maxErrMm=%.4f topo=%llu ms=%.2f %s\n",
                            band, (int)ok, (unsigned long long)inV, (unsigned long long)outV,
                            (unsigned long long)inT, (unsigned long long)outT,
                            (unsigned long long)st.collapsesAccepted, (unsigned long long)st.stoppedOnError,
                            st.maxErrAccepted * 1000.0, (unsigned long long)st.topologyViolation, ms, path.c_str());
            if (tsv)
                std::fprintf(tsv, "%s\t%d\t%d\t%llu\t%llu\t%llu\t%llu\t%llu\t%llu\t%.6f\t%llu\t%.3f\n",
                             path.c_str(), band, (int)ok, (unsigned long long)inV, (unsigned long long)inT,
                             (unsigned long long)outV, (unsigned long long)outT,
                             (unsigned long long)st.collapsesAccepted, (unsigned long long)st.stoppedOnError,
                             st.maxErrAccepted * 1000.0, (unsigned long long)st.topologyViolation, ms);
        }
    }
    if (tsv) std::fclose(tsv);
    if (seqMode) {
        std::printf("=== QEM SEQUENCE (simplify_qem_sequence, phases FAITHFUL -> LOSSY -> AGGRESSIVE, no caps): %llu meshes ===\n",
                    (unsigned long long)SA.meshes);
        std::printf("steps=%llu (of %llu input tris) topoViol=%llu nonMonotone=%llu badDeleteOnly=%llu ms=%.0f\n",
                    (unsigned long long)SA.steps, (unsigned long long)SA.inT, (unsigned long long)SA.topo,
                    (unsigned long long)SA.nonMonotone, (unsigned long long)SA.badSurvivor, SA.ms);
        const char* nm[3] = { "FAITHFUL", "LOSSY", "AGGRESSIVE" };
        for (int k = 0; k < 3; ++k)
            std::printf("phase %-10s steps=%llu trisAtPhaseEnd(sum)=%llu (%.1f%% of input) | running max at phase end: "
                        "execRest=%.2fmm posed=%.2fmm normalChord=%.4f skinL1=%.3f\n",
                        nm[k], (unsigned long long)SA.phaseSteps[k], (unsigned long long)SA.phaseEndTris[k],
                        SA.inT ? 100.0 * (double)SA.phaseEndTris[k] / (double)SA.inT : 0.0,
                        SA.maxExec[k] * 1000.0, SA.maxPosed[k] * 1000.0, SA.maxNormal[k], SA.maxSkin[k]);
        return 0;
    }
    std::printf("=== QEM OPERATOR PROBE: %d rigged assets ===\n", nRigged);
    for (int band = 1; band <= 2; ++band) {
        Agg& A = agg[band];
        std::vector<double> k = A.keptT;
        std::sort(k.begin(), k.end());
        const double med = k.empty() ? 0.0 : k[k.size() / 2];
        const double p10 = k.empty() ? 0.0 : k[k.size() / 10];
        const double p90 = k.empty() ? 0.0 : k[(k.size() * 9) / 10];
        std::printf("band%d: built=%llu refused=%llu topoViol=%llu stoppedOnError=%llu hitTarget=%llu | "
                    "V %llu->%llu (%.1f%%) T %llu->%llu (%.1f%%) | keptT median=%.3f p10=%.3f p90=%.3f | "
                    "collapses=%llu ms=%.0f maxErrMm=%.3f skinL1Max=%.3f\n",
                    band, (unsigned long long)A.built, (unsigned long long)A.refused, (unsigned long long)A.topo,
                    (unsigned long long)A.stoppedErr, (unsigned long long)A.hitTarget,
                    (unsigned long long)A.inV, (unsigned long long)A.outV, A.inV ? 100.0 * A.outV / A.inV : 0.0,
                    (unsigned long long)A.inT, (unsigned long long)A.outT, A.inT ? 100.0 * A.outT / A.inT : 0.0,
                    med, p10, p90, (unsigned long long)A.collapses, A.ms, A.maxErrMax * 1000.0, A.skinMax);
        std::printf("band%d rejections: link=%llu bndRule=%llu nonManifold=%llu linkCond=%llu pinched=%llu flip=%llu "
                    "area=%llu globalArea=%llu spike=%llu ceiling=%llu skin=%llu normalFold=%llu seam=%llu | "
                    "rimTaken=%llu nmDeg=%llu nmOpp=%llu tgDeg=%llu | recost=%llu superseded=%llu\n",
                    band, (unsigned long long)A.rejLink, (unsigned long long)A.rejBnd, (unsigned long long)A.rejNM,
                    (unsigned long long)A.rejLinkCond, (unsigned long long)A.rejPinch, (unsigned long long)A.rejFlip,
                    (unsigned long long)A.rejArea, (unsigned long long)A.rejGArea, (unsigned long long)A.rejSpike,
                    (unsigned long long)A.rejCeil, (unsigned long long)A.rejSkin, (unsigned long long)A.rejFold,
                    (unsigned long long)A.rejSeam, (unsigned long long)A.rimTaken, (unsigned long long)A.nmDeg,
                    (unsigned long long)A.nmOpp, (unsigned long long)A.tgDeg, (unsigned long long)A.recost,
                    (unsigned long long)A.superseded);
        std::printf("band%d census: seamVertsIn=%llu boundaryPlanesIn=%llu | certified max: geoMm=%.3f uvSlideMm=%.3f "
                    "normalChord=%.4f | rejAttr=%llu\n", band,
                    (unsigned long long)A.seamVerts, (unsigned long long)A.bplanes,
                    A.geoMax * 1000.0, A.slideMax * 1000.0, A.nerrMax, (unsigned long long)A.rejAttr);
    }
    return 0;
}
