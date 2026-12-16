/* ladder_probe.cpp -- R1 offline probe for the collapse-ordered PREFIX LADDER (engine/mesh_ladder.*).
 *
 * Runs ladder::ladder_build() on real rigged .mesh assets decoded by the ENGINE'S OWN decoder
 * (decode_asset_to_cpu, LOD_FIRST_AVAILABLE = the production HIGH), packs the blob, and checks R1's oracles
 * against the BLOB (never against the builder's internals):
 *   (a) level 0 == HIGH bitwise: per face, the same triangle count, and every corner's 84-byte record in the ladder
 *       VB (via IB_0) equals the decoded HIGH record at the same corner; perm[src] agrees with IB_0.
 *   (b) every IB_L index < prefixV_L; no repeated-corner triangle at L >= 1; the blob validates (ladder_view).
 *   (c) prefixV non-increasing; every error field, tierClass and d_cert non-decreasing in L.
 *   (d) determinism: every --d-every'th mesh is built twice more, CONCURRENTLY on two threads; both blobs must be
 *       byte-identical to the first (and so share its ladderHash).
 *   (e) every --e-every'th mesh (5 % at 20): an INDEPENDENT BRUTE-FORCE deviation check -- every ladder vertex
 *       against every triangle of each level (no BVH, no fan bookkeeping), at rest and in 3 canonical poses (the
 *       fidelity gate's poses, shader skinning rule): max distance <= the level's certified epsRest / epsPosed.
 * Outputs (under --out):
 *   ladder_rows.tsv    one MESH row + K LEVEL rows per asset, every oracle verdict, build timing
 *   curves/<TAG>_<shard>.csv  price.py-format V(eps)/T(eps) curves per tier (oracle f), TAG =
 *                      LLg/LYg/AGg (epsRest, the pricer's semantics) and LLc/LYc/AGc (epsColor = max(rest, slide))
 *   summary.txt        oracle totals and build cost (ms per 10k verts p50/p90/p99)
 * usage:
 *   ladder-probe --list <file: one asset path or UUID per line> [--assets <dir for UUIDs>] --out <dir>
 *                [--threads 4] [--d-every 10] [--e-every 20] [--e-budget 4e8] [--max N] [--shard 0]
 */
#include "mesh_decode.h"
#include "mesh_ladder.h"
#include "mesh_simplify.h"
#include "renderer_types.h"
#include "fidelity_skeleton.h"

#include <algorithm>
#include <array>
#include <atomic>
#include <chrono>
#include <cmath>
#include <cstdarg>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <limits>
#include <map>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#endif

using namespace ladder;

/* Thread CPU time in ms from QueryThreadCycleTime (GetThreadTimes ticks at 15.6 ms, too coarse for one mesh),
 * converted with a cycles-per-ms rate calibrated once against the wall clock on a busy loop. */
static double g_cyclesPerMs = 0.0;
static uint64_t threadCycles() {
#if defined(_WIN32)
    ULONG64 c = 0;
    QueryThreadCycleTime(GetCurrentThread(), &c);
    return (uint64_t)c;
#else
    return 0;
#endif
}
static void calibrateCycles() {
    /* max over 5 x 100 ms: preemption can only LOWER a sample's rate, so the max is the unpreempted rate */
    double best = 0.0;
    for (int rep = 0; rep < 5; ++rep) {
        const auto w0 = std::chrono::steady_clock::now();
        const uint64_t c0 = threadCycles();
        volatile double x = 1.0;
        while (std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - w0).count() < 100.0)
            for (int i = 0; i < 10000; ++i) x = x * 1.0000001 + 1e-9;
        const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - w0).count();
        best = std::max(best, (double)(threadCycles() - c0) / ms);
    }
    g_cyclesPerMs = best;
}
/* Thread CPU ms from GetThreadTimes. The cycle-count variant above over-reported by >= 1.4x on the full sample (its
 * sum exceeded the wall-clock sum of single-threaded builds: the calibration does not survive frequency changes), so it
 * is not used. GetThreadTimes is exact in total and +-15.6 ms per reading. */
static double threadCpuMs() {
#if defined(_WIN32)
    FILETIME c, e, k, u;
    if (!GetThreadTimes(GetCurrentThread(), &c, &e, &k, &u)) return 0.0;
    const uint64_t kk = ((uint64_t)k.dwHighDateTime << 32) | k.dwLowDateTime;
    const uint64_t uu = ((uint64_t)u.dwHighDateTime << 32) | u.dwLowDateTime;
    return (double)(kk + uu) / 1.0e4;
#else
    return 0.0;
#endif
}

/* PREEMPTIBLE (coordinator 09-22 21:0x): between meshes every worker checks LocalDir\.bench-lock. A lock with
 * mode=perf, mode=build or no mode line blocks: the worker finishes its current mesh, then waits until no blocking lock
 * has been seen for 45 s (legs in a sequence leave second-long gaps). mode=correctness does not block. */
static bool lockBlocks() {
    std::FILE* f = std::fopen("LocalDir\\.bench-lock", "rb");
    if (!f) return false;
    char buf[1024] = { 0 };
    const size_t n = std::fread(buf, 1, sizeof(buf) - 1, f);
    std::fclose(f);
    buf[n] = 0;
    return std::strstr(buf, "mode=correctness") == nullptr;
}
static std::mutex g_gateMu;
static bool g_noPreempt = false;
static void preemptGate() {
    if (g_noPreempt) return;
    if (!lockBlocks()) return;
    std::lock_guard<std::mutex> lk(g_gateMu);   /* one waiter polls; the others queue behind it */
    auto clearSince = std::chrono::steady_clock::now();
    bool announced = false;
    for (;;) {
        if (lockBlocks()) {
            if (!announced) { std::fprintf(stderr, "[ladder-probe] paused: bench lock blocks\n"); std::fflush(stderr); announced = true; }
            clearSince = std::chrono::steady_clock::now();
        } else if (std::chrono::duration<double>(std::chrono::steady_clock::now() - clearSince).count() >= 45.0) {
            break;
        }
        std::this_thread::sleep_for(std::chrono::seconds(3));
    }
    if (announced) { std::fprintf(stderr, "[ladder-probe] resumed\n"); std::fflush(stderr); }
}

static std::string fmt(const char* f, ...) {
    char buf[4096];
    va_list ap;
    va_start(ap, f);
    std::vsnprintf(buf, sizeof(buf), f, ap);
    va_end(ap);
    return std::string(buf);
}

/* ------------------------------------------------------------------ geometry (independent of the builder/operator) */
static inline double dot3(const double* a, const double* b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
/* squared point-triangle distance, closest point by Voronoi region (Ericson 5.1.5) -- written again here on purpose */
static double ptTri2(const double* p, const double* a, const double* b, const double* c) {
    const double ab[3] = { b[0] - a[0], b[1] - a[1], b[2] - a[2] }, ac[3] = { c[0] - a[0], c[1] - a[1], c[2] - a[2] };
    const double ap[3] = { p[0] - a[0], p[1] - a[1], p[2] - a[2] };
    const double d1 = dot3(ab, ap), d2 = dot3(ac, ap);
    if (d1 <= 0.0 && d2 <= 0.0) return dot3(ap, ap);
    const double bp[3] = { p[0] - b[0], p[1] - b[1], p[2] - b[2] };
    const double d3 = dot3(ab, bp), d4 = dot3(ac, bp);
    if (d3 >= 0.0 && d4 <= d3) return dot3(bp, bp);
    const double vc = d1 * d4 - d3 * d2;
    if (vc <= 0.0 && d1 >= 0.0 && d3 <= 0.0) {
        const double t = d1 / (d1 - d3);
        const double q[3] = { ap[0] - t * ab[0], ap[1] - t * ab[1], ap[2] - t * ab[2] };
        return dot3(q, q);
    }
    const double cp[3] = { p[0] - c[0], p[1] - c[1], p[2] - c[2] };
    const double d5 = dot3(ab, cp), d6 = dot3(ac, cp);
    if (d6 >= 0.0 && d5 <= d6) return dot3(cp, cp);
    const double vb = d5 * d2 - d1 * d6;
    if (vb <= 0.0 && d2 >= 0.0 && d6 <= 0.0) {
        const double t = d2 / (d2 - d6);
        const double q[3] = { ap[0] - t * ac[0], ap[1] - t * ac[1], ap[2] - t * ac[2] };
        return dot3(q, q);
    }
    const double va = d3 * d6 - d5 * d4;
    if (va <= 0.0 && (d4 - d3) >= 0.0 && (d5 - d6) >= 0.0) {
        const double t = (d4 - d3) / ((d4 - d3) + (d5 - d6));
        const double q[3] = { bp[0] - t * (c[0] - b[0]), bp[1] - t * (c[1] - b[1]), bp[2] - t * (c[2] - b[2]) };
        return dot3(q, q);
    }
    const double den = va + vb + vc;
    if (!(std::fabs(den) > 1e-300)) {   /* degenerate: nearest of the three edges */
        auto seg = [&](const double* s0, const double* s1) {
            const double sd[3] = { s1[0] - s0[0], s1[1] - s0[1], s1[2] - s0[2] };
            const double sp[3] = { p[0] - s0[0], p[1] - s0[1], p[2] - s0[2] };
            const double dd = dot3(sd, sd);
            const double t = dd > 0.0 ? std::max(0.0, std::min(1.0, dot3(sp, sd) / dd)) : 0.0;
            const double q[3] = { sp[0] - t * sd[0], sp[1] - t * sd[1], sp[2] - t * sd[2] };
            return dot3(q, q);
        };
        return std::min(seg(a, b), std::min(seg(b, c), seg(c, a)));
    }
    const double v = vb / den, w = vc / den;
    const double q[3] = { ap[0] - v * ab[0] - w * ac[0], ap[1] - v * ab[1] - w * ac[1], ap[2] - v * ab[2] - w * ac[2] };
    return dot3(q, q);
}

/* ------------------------------------------------------------------ posing: the fidelity gate's (A9d) rules, copied
 * from engine/tests/fidelity_gate.cpp (gate v2, 8a1d4231) so the ladder's posed check uses the same three canonical
 * poses, pivots from the mesh's own inverse binds and the shader's skinning rule (sum_k w_k M_jk, no renorm). */
static const double kPi = 3.14159265358979323846;
struct Aff { double m[12]; };
static Aff affIdent() { Aff a; std::memset(a.m, 0, sizeof(a.m)); a.m[0] = a.m[5] = a.m[10] = 1.0; return a; }
static Aff affMul(const Aff& A, const Aff& B) {
    Aff C;
    for (int r = 0; r < 3; ++r) {
        for (int c = 0; c < 3; ++c)
            C.m[r * 4 + c] = A.m[r * 4 + 0] * B.m[0 * 4 + c] + A.m[r * 4 + 1] * B.m[1 * 4 + c] + A.m[r * 4 + 2] * B.m[2 * 4 + c];
        C.m[r * 4 + 3] = A.m[r * 4 + 0] * B.m[3] + A.m[r * 4 + 1] * B.m[7] + A.m[r * 4 + 2] * B.m[11] + A.m[r * 4 + 3];
    }
    return C;
}
static Aff rotAbout(const double* axis0, double deg, const double* p) {
    double ax[3] = { axis0[0], axis0[1], axis0[2] };
    const double l = std::sqrt(dot3(ax, ax));
    for (int k = 0; k < 3; ++k) ax[k] /= l;
    const double a = deg * kPi / 180.0, c = std::cos(a), s = std::sin(a), t = 1.0 - c;
    Aff R;
    R.m[0] = t * ax[0] * ax[0] + c;         R.m[1] = t * ax[0] * ax[1] - s * ax[2]; R.m[2] = t * ax[0] * ax[2] + s * ax[1];
    R.m[4] = t * ax[0] * ax[1] + s * ax[2]; R.m[5] = t * ax[1] * ax[1] + c;         R.m[6] = t * ax[1] * ax[2] - s * ax[0];
    R.m[8] = t * ax[0] * ax[2] - s * ax[1]; R.m[9] = t * ax[1] * ax[2] + s * ax[0]; R.m[10] = t * ax[2] * ax[2] + c;
    for (int r = 0; r < 3; ++r) R.m[r * 4 + 3] = p[r] - (R.m[r * 4 + 0] * p[0] + R.m[r * 4 + 1] * p[1] + R.m[r * 4 + 2] * p[2]);
    return R;
}
struct PoseRot { const char* joint; double axis[3]; double deg; };
static const PoseRot kPose1[] = { { "mShoulderLeft", { 1, 0, 0 }, -60 }, { "mShoulderRight", { 1, 0, 0 }, 60 },
    { "mNeck", { 0, 0, 1 }, 20 }, { "mHead", { 0, 0, 1 }, 20 }, { "mHead", { 0, 1, 0 }, 10 } };
static const PoseRot kPose2[] = { { "mElbowLeft", { 0, 0, 1 }, -70 }, { "mElbowRight", { 0, 0, 1 }, 70 },
    { "mHipLeft", { 0, 1, 0 }, -45 }, { "mHipRight", { 0, 1, 0 }, -45 },
    { "mKneeLeft", { 0, 1, 0 }, 60 }, { "mKneeRight", { 0, 1, 0 }, 60 } };
static const PoseRot kPose3[] = { { "mTorso", { 0, 0, 1 }, 25 }, { "mChest", { 0, 1, 0 }, 15 },
    { "mWristLeft", { 1, 0, 0 }, 30 }, { "mWristRight", { 1, 0, 0 }, -30 },
    { "mAnkleLeft", { 0, 1, 0 }, 20 }, { "mAnkleRight", { 0, 1, 0 }, -15 },
    { "mCollarLeft", { 1, 0, 0 }, -15 }, { "mCollarRight", { 1, 0, 0 }, 15 } };
static std::map<std::string, int>& skelIndex() {
    static std::map<std::string, int> m = [] {
        std::map<std::string, int> mm;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) mm[kFgSkeleton[i].name] = (int)i;
        return mm;
    }();
    return m;
}
static void jointPivots(const CpuMesh& cm, std::vector<double>& piv) {
    const unsigned N = kFgSkeletonCount;
    std::vector<double> sw(N * 3, 0.0);
    for (unsigned s = 0; s < N; ++s) {
        const int p = kFgSkeleton[s].parent;
        for (int k = 0; k < 3; ++k) sw[3 * s + k] = (p >= 0 ? sw[3 * (size_t)p + k] : 0.0) + (double)kFgSkeleton[s].rest[k];
    }
    std::vector<double> mp(N * 3, 0.0);
    std::vector<int> have(N, 0);
    int nHave = 0;
    if (cm.hasInvBind) {
        for (size_t k = 0; k < cm.jointNames.size(); ++k) {
            if (cm.invBind.size() < 16 * (k + 1)) break;
            auto it = skelIndex().find(cm.jointNames[k]);
            if (it == skelIndex().end()) continue;
            const float* M = &cm.invBind[16 * k];
            double R[3][3], t[3];
            for (int r = 0; r < 3; ++r) { for (int c = 0; c < 3; ++c) R[r][c] = M[c * 4 + r]; t[r] = M[12 + r]; }
            const double det = R[0][0] * (R[1][1] * R[2][2] - R[1][2] * R[2][1]) - R[0][1] * (R[1][0] * R[2][2] - R[1][2] * R[2][0])
                             + R[0][2] * (R[1][0] * R[2][1] - R[1][1] * R[2][0]);
            if (!(std::fabs(det) > 1e-12)) continue;
            double Iv[3][3];
            Iv[0][0] = (R[1][1] * R[2][2] - R[1][2] * R[2][1]) / det; Iv[0][1] = (R[0][2] * R[2][1] - R[0][1] * R[2][2]) / det;
            Iv[0][2] = (R[0][1] * R[1][2] - R[0][2] * R[1][1]) / det; Iv[1][0] = (R[1][2] * R[2][0] - R[1][0] * R[2][2]) / det;
            Iv[1][1] = (R[0][0] * R[2][2] - R[0][2] * R[2][0]) / det; Iv[1][2] = (R[0][2] * R[1][0] - R[0][0] * R[1][2]) / det;
            Iv[2][0] = (R[1][0] * R[2][1] - R[1][1] * R[2][0]) / det; Iv[2][1] = (R[0][1] * R[2][0] - R[0][0] * R[2][1]) / det;
            Iv[2][2] = (R[0][0] * R[1][1] - R[0][1] * R[1][0]) / det;
            const int s = it->second;
            for (int r = 0; r < 3; ++r) mp[3 * (size_t)s + r] = -(Iv[r][0] * t[0] + Iv[r][1] * t[1] + Iv[r][2] * t[2]);
            if (!have[s]) ++nHave;
            have[s] = 1;
        }
    }
    double off[3] = { 0, 0, 0 };
    if (nHave > 0)
        for (int k = 0; k < 3; ++k) {
            std::vector<double> d;
            for (unsigned s = 0; s < N; ++s) if (have[s]) d.push_back(mp[3 * s + k] - sw[3 * s + k]);
            std::nth_element(d.begin(), d.begin() + d.size() / 2, d.end());
            off[k] = d[d.size() / 2];
        }
    piv.assign(N * 3, 0.0);
    for (unsigned s = 0; s < N; ++s)
        for (int k = 0; k < 3; ++k) piv[3 * s + k] = have[s] ? mp[3 * s + k] : sw[3 * s + k] + off[k];
}
static void buildPalette(int pose, const std::vector<double>& piv, std::vector<Aff>& G) {
    const unsigned N = kFgSkeletonCount;
    std::vector<Aff> Lc(N, affIdent());
    const PoseRot* rots = nullptr;
    size_t nr = 0;
    if (pose == 1) { rots = kPose1; nr = sizeof(kPose1) / sizeof(kPose1[0]); }
    if (pose == 2) { rots = kPose2; nr = sizeof(kPose2) / sizeof(kPose2[0]); }
    if (pose == 3) { rots = kPose3; nr = sizeof(kPose3) / sizeof(kPose3[0]); }
    for (size_t i = 0; i < nr; ++i) {
        auto it = skelIndex().find(rots[i].joint);
        if (it == skelIndex().end()) continue;
        const int s = it->second;
        Lc[s] = affMul(Lc[s], rotAbout(rots[i].axis, rots[i].deg, &piv[3 * (size_t)s]));
    }
    G.assign(N, affIdent());
    for (unsigned s = 0; s < N; ++s) {
        const int p = kFgSkeleton[s].parent;
        G[s] = (p >= 0) ? affMul(G[p], Lc[s]) : Lc[s];
    }
}
static void skinPositions(const SkinnedPBRVertex* vv, size_t n, const std::vector<Aff>& G, std::vector<double>& out) {
    out.resize(n * 3);
    const unsigned N = kFgSkeletonCount;
    for (size_t i = 0; i < n; ++i) {
        double S[12] = { 0 };
        for (int k = 0; k < 4; ++k) {
            const double w = vv[i].jointWeights[k];
            if (w == 0.0) continue;
            unsigned j = vv[i].jointIndices[k];
            if (j >= N) j = 0;
            for (int e = 0; e < 12; ++e) S[e] += w * G[j].m[e];
        }
        const double p[3] = { vv[i].pos[0], vv[i].pos[1], vv[i].pos[2] };
        for (int r = 0; r < 3; ++r) out[3 * i + r] = S[r * 4] * p[0] + S[r * 4 + 1] * p[1] + S[r * 4 + 2] * p[2] + S[r * 4 + 3];
    }
}

/* ------------------------------------------------------------------ oracles */
struct Oracles {
    bool a = true, b = true, c = true, d = true, dRun = false, e = true, eRun = false;
    std::string aWhy, bWhy, cWhy, dWhy, eWhy;
    double eCoverage = 1.0;                  /* fraction of query vertices checked (budget stride) */
    double eWorstRatioRest = 0.0, eWorstRatioPosed = 0.0;   /* measured / certified, max over levels (reported) */
    double eMaxRestM = 0.0, eMaxPosedM = 0.0;
};

static bool readFile(const std::string& path, std::vector<unsigned char>& out) {
    std::ifstream f(path.c_str(), std::ios::binary);
    if (!f) return false;
    f.seekg(0, std::ios::end);
    const std::streamoff n = f.tellg();
    f.seekg(0, std::ios::beg);
    if (n <= 0) return false;
    out.resize((size_t)n);
    f.read((char*)out.data(), n);
    return (bool)f;
}

static void oracleA(const CpuMesh& cm, const View& v, Oracles& O) {
    const Header& h = *v.hdr;
    const uint32_t nF = h.nFaces;
    std::vector<std::pair<int32_t, int32_t>> src;
    if (cm.ranges.empty()) src.push_back({ 0, (int32_t)(cm.idx.size() - cm.idx.size() % 3) });
    else for (const auto& r : cm.ranges) src.push_back({ r.start_index, r.index_count });
    if (src.size() != nF) { O.a = false; O.aWhy = "face count"; return; }
    for (uint32_t f = 0; f < nF; ++f) {
        const FaceRange& fr = v.faceRanges[f];   /* level 0 */
        if (fr.count != src[f].second) { O.a = false; O.aWhy = fmt("face %u count %d vs %d", f, fr.count, src[f].second); return; }
        for (int32_t k = 0; k < fr.count; ++k) {
            const uint16_t li = v.indices[fr.first + k];
            const uint16_t si = cm.idx[(size_t)src[f].first + k];
            if (li >= h.ladderVerts) { O.a = false; O.aWhy = "index range"; return; }
            if (std::memcmp(&v.vertsF32()[li], &cm.rigVerts[si], sizeof(SkinnedPBRVertex)) != 0) {
                O.a = false; O.aWhy = fmt("face %u corner %d record differs", f, k); return;
            }
            if (v.perm[si] != li) { O.a = false; O.aWhy = fmt("perm[%u]=%u vs IB0 %u", si, v.perm[si], li); return; }
        }
    }
}

static void oracleBC(const View& v, Oracles& O) {
    const Header& h = *v.hdr;
    for (uint32_t L = 0; L < h.nLevels; ++L) {
        const LevelRec& r = v.levels[L];
        for (uint32_t k = 0; k < r.indexCount; ++k)
            if (v.indices[r.indexFirst + k] >= r.prefixV) { O.b = false; O.bWhy = fmt("L%u idx %u >= prefix %u", L, v.indices[r.indexFirst + k], r.prefixV); return; }
        if (L > 0)
            for (uint32_t k = 0; k + 2 < r.indexCount; k += 3) {
                const uint16_t* t = &v.indices[r.indexFirst + k];
                if (t[0] == t[1] || t[1] == t[2] || t[0] == t[2]) { O.b = false; O.bWhy = fmt("L%u repeated-corner tri", L); return; }
            }
    }
    for (uint32_t L = 1; L < h.nLevels; ++L) {
        const LevelRec& a = v.levels[L - 1];
        const LevelRec& b = v.levels[L];
        auto bad = [&](const char* w) { O.c = false; O.cWhy = fmt("L%u %s", L, w); };
        if (b.prefixV > a.prefixV) { bad("prefixV"); return; }
        if (b.stepCount <= a.stepCount) { bad("stepCount"); return; }
        if (b.tierClass < a.tierClass) { bad("tierClass"); return; }
        if (b.epsColor < a.epsColor || b.epsRest < a.epsRest || b.epsPosed < a.epsPosed || b.geoMax < a.geoMax ||
            b.slideMax < a.slideMax || b.normalChord < a.normalChord || b.skinL1 < a.skinL1) { bad("eps"); return; }
        for (int t = 0; t < kNumTiers; ++t) if (b.dCert[t] < a.dCert[t]) { bad("dCert"); return; }
    }
}

/* (e) brute force: every ladder vertex (all of them, so survivors and removed alike) against every triangle of the
 * level, at rest and in each pose. Budget: when nQuery * nTri exceeds it, the query vertices are strided (reported
 * as coverage < 1 -- sampling can only MISS a violation, never invent one). */
static void oracleE(const CpuMesh& cm, const View& v, double budget, Oracles& O) {
    O.eRun = true;
    const Header& h = *v.hdr;
    const uint32_t W = h.ladderVerts;
    std::vector<double> piv;
    jointPivots(cm, piv);
    std::vector<std::vector<double>> P(4);
    for (int pose = 0; pose < 4; ++pose) {
        if (pose == 0) {
            P[0].resize((size_t)W * 3);
            for (uint32_t i = 0; i < W; ++i) for (int k = 0; k < 3; ++k) P[0][3 * i + k] = v.vertsF32()[i].pos[k];
        } else {
            std::vector<Aff> G;
            buildPalette(pose, piv, G);
            skinPositions(v.vertsF32(), W, G, P[pose]);
        }
    }
    /* query set: vertices of a NON-degenerate HIGH triangle (distinct corner indices). A vertex used only by
     * repeated-index triangles draws nothing, is never a member of an operator cluster, and has no deviation to bound. */
    std::vector<uint32_t> Q;
    {
        std::vector<uint8_t> live(W, 0);
        const LevelRec& r0 = v.levels[0];
        for (uint32_t k = 0; k + 2 < r0.indexCount; k += 3) {
            const uint16_t* t = &v.indices[r0.indexFirst + k];
            if (t[0] == t[1] || t[1] == t[2] || t[0] == t[2]) continue;
            live[t[0]] = live[t[1]] = live[t[2]] = 1;
        }
        for (uint32_t i = 0; i < W; ++i) if (live[i]) Q.push_back(i);
    }
    double worstCov = 1.0;
    for (uint32_t L = 1; L < h.nLevels; ++L) {
        const LevelRec& r = v.levels[L];
        const uint32_t nT = r.indexCount / 3;
        if (nT == 0) continue;
        const double work = (double)Q.size() * (double)nT;
        const uint32_t stride = (work > budget) ? (uint32_t)std::ceil(work / budget) : 1u;
        worstCov = std::min(worstCov, 1.0 / (double)stride);
        const uint16_t* ib = &v.indices[r.indexFirst];
        for (int pose = 0; pose < 4; ++pose) {
            const std::vector<double>& X = P[pose];
            double worst2 = 0.0;
            /* removed vertices first in ladder order: [prefixV, W); survivors on the level are at distance 0 at rest,
             * but in a pose a survivor is still exactly a level vertex, so all of them are checked the same way */
            for (size_t qi = 0; qi < Q.size(); qi += stride) {
                const double* p = &X[3 * (size_t)Q[qi]];
                double best = 1e300;
                for (uint32_t t = 0; t < nT && best > worst2; ++t) {
                    const double d2 = ptTri2(p, &X[3 * (size_t)ib[3 * t]], &X[3 * (size_t)ib[3 * t + 1]], &X[3 * (size_t)ib[3 * t + 2]]);
                    if (d2 < best) best = d2;
                }
                if (best > worst2 && best < 1e299) worst2 = best;
            }
            const double worst = std::sqrt(worst2);
            const double cert = (pose == 0) ? (double)r.epsRest : (double)r.epsPosed;
            const double tol = cert * 1e-5 + 1e-7;
            if (pose == 0) { O.eMaxRestM = std::max(O.eMaxRestM, worst); if (cert > 0) O.eWorstRatioRest = std::max(O.eWorstRatioRest, worst / cert); }
            else           { O.eMaxPosedM = std::max(O.eMaxPosedM, worst); if (cert > 0) O.eWorstRatioPosed = std::max(O.eWorstRatioPosed, worst / cert); }
            if (worst > cert + tol && O.e) {
                O.e = false;
                O.eWhy = fmt("L%u pose%d measured %.6g m > certified %.6g m", L, pose, worst, cert);
            }
        }
    }
    O.eCoverage = worstCov;
}

/* ------------------------------------------------------------------ R1b: engine certification vs the gate tool
 * Compiled only when the fgate lane's shared raster (engine/fidelity_raster.h) is on this branch. The ENGINE side is
 * ladder_certify() (all levels in one sweep, transition rows, monotone fold); the GATE side is the gate's own
 * certLadder() called exactly as the gate calls it, once per level with that level as its only band. Both report the
 * certified pixels-per-metre vs HIGH at dE2000 >= 1 counts of 0 px and 1 px; the oracle is |d_engine/d_gate - 1| <= 5 %. */
#if defined(__has_include)
#if __has_include("fidelity_raster.h") && __has_include("mesh_ladder_cert.h")
#define LADDER_HAVE_RASTER 1
#endif
#endif
#ifdef LADDER_HAVE_RASTER
#include "fidelity_raster.h"
#include "mesh_ladder_cert.h"
struct CertCmp {
    bool run = false, pass = true;
    int levels = 0, compared = 0, mismatched = 0;
    double worstRel = 0.0;
    double ms = 0.0, gateMs = 0.0;
    std::string rows;
};
static void certCompare(const std::string& uuid, const Ladder& L0, const CertParams& cp, CertCmp& C, bool compareGate,
                        std::vector<LevelRec>* certifiedOut, const CpuMesh* rig) {
    namespace fr = fidelity_raster;
    C.run = true;
    Ladder Lc = L0;
    CertInfo ci;
    const double c0 = threadCpuMs();
    ladder_certify(Lc, cp, &ci, rig);
    C.ms = threadCpuMs() - c0;
    if (certifiedOut) *certifiedOut = Lc.levels;
    if (!compareGate) {
        C.rows += fmt("CERTONLY\t%s\tK=%d\tms=%.1f\trenders=%ld\tsteps=%d\tposes=%d\n", uuid.c_str(), (int)Lc.levels.size(), C.ms,
                      ci.renders, ci.steps, ci.poses);
        for (size_t l = 1; l < ci.levels.size(); ++l)
            C.rows += fmt("CERTLV\t%s\t%zu\tdF=%.4g\tdL=%.4g\tcensF=%d\tfailCov=%ld\tfailLsb1=%ld\tfailShade=%ld\n", uuid.c_str(), l,
                          ci.levels[l].dFaithful, ci.levels[l].dLossy, (int)ci.levels[l].censored[0], ci.levels[l].failCov,
                          ci.levels[l].failLsb1, ci.levels[l].failShade);
        return;
    }
    const int K = (int)Lc.levels.size();
    C.levels = K;
    std::vector<fr::Surf> S((size_t)K);
    for (int l = 0; l < K; ++l) {
        const LevelRec& r = Lc.levels[(size_t)l];
        S[(size_t)l] = fr::surfFrom(Lc.verts, std::vector<uint16_t>(Lc.indices.begin() + r.indexFirst,
                                                                  Lc.indices.begin() + r.indexFirst + r.indexCount));
    }
    double center[3];
    const double R = fr::objRadius(S[0], center);
    const double g0 = threadCpuMs();
    const int levOf[2] = { cp.faithfulLev, cp.lossyLev };
    const int pxOf[2] = { (int)cp.faithfulPx, (int)cp.lossyPx };
    for (int l = 1; l < K; ++l) {
        const fr::Surf* bands[3] = { nullptr, &S[(size_t)l], nullptr };
        fr::LadderOut LO;
        fr::certLadder(S[0], bands, center, R, cp.stepsPerOctave, cp.radiusPxMax, LO);
        const LevelRec& r = Lc.levels[(size_t)l];
        const CertLevelInfo& e = ci.levels[(size_t)l];
        for (int t = 0; t < 2; ++t) {
            /* the gate's certificate for the same rule: strictness level levOf[t], pixel allowance pxOf[t] (0 or 1) */
            const double pg = LO.c[1][levOf[t]].ppm[pxOf[t]], pe = e.ppmRest[t];
            double rel = 0.0;
            if (pg > 0.0 && pe > 0.0) rel = std::fabs(pg / pe - 1.0);   /* d = k / ppm: the same ratio */
            else if (!(pg == 0.0 && pe == 0.0)) rel = 1e9;
            ++C.compared;
            C.worstRel = std::max(C.worstRel, rel);
            if (rel > 0.05) { ++C.mismatched; C.pass = false; }
            C.rows += fmt("CERT\t%s\t%d\trule=%s\ttier=%u\tepsColor=%.6g\tproxyF=%.4g\tengineRest=%.4g\tgateRest=%.4g\trel=%.4g\t"
                          "fullRule=%.4g\tcensored=%d\tposes=%d\tdCertF=%.4g\tdCertL=%.4g\tdCertA=%.4g\n",
                          uuid.c_str(), l, t == 0 ? "FAITHFUL" : "LOSSY", (unsigned)r.tierClass, r.epsColor,
                          L0.levels[(size_t)l].dCert[0], pe > 0.0 ? fr::kPpmAt1m1080 / pe : std::numeric_limits<double>::infinity(),
                          pg > 0.0 ? fr::kPpmAt1m1080 / pg : std::numeric_limits<double>::infinity(), rel,
                          t == 0 ? e.dFaithful : e.dLossy, (int)e.censored[t], ci.poses, r.dCert[0], r.dCert[1], r.dCert[2]);
        }
    }
    C.gateMs = threadCpuMs() - g0;
}

/* positive controls (the gate's runControls3 intent, on synthetic ladders): an identical level never fails; a 1 cm
 * radial offset of a 0.5 m sphere is certified no nearer than ~1 px of outline shift (gate: ppm in [1, 100]); a UV shift
 * of 0.02 is visible; the transition row catches a level that is identical to HIGH but not to its finer neighbour. */
static void uvSphere(double R, double scale, float du, std::vector<SkinnedPBRVertex>& V, std::vector<uint16_t>& I, uint16_t base) {
    const int nu = 48, nv = 24;
    for (int j = 0; j <= nv; ++j)
        for (int i = 0; i <= nu; ++i) {
            const double th = kPi * j / nv, ph = 2 * kPi * i / nu;
            SkinnedPBRVertex x{};
            const double n[3] = { std::sin(th) * std::cos(ph), std::sin(th) * std::sin(ph), std::cos(th) };
            for (int k = 0; k < 3; ++k) { x.pos[k] = (float)(R * scale * n[k]); x.normal[k] = (float)n[k]; }
            x.texCoord[0] = (float)i / nu + du; x.texCoord[1] = (float)j / nv;
            x.tangent[0] = (float)-std::sin(ph); x.tangent[1] = (float)std::cos(ph); x.tangent[2] = 0; x.tangent[3] = 1;
            x.jointWeights[0] = 1.0f;
            V.push_back(x);
        }
    for (int j = 0; j < nv; ++j)
        for (int i = 0; i < nu; ++i) {
            const uint16_t a = (uint16_t)(base + j * (nu + 1) + i), b = (uint16_t)(a + 1), c = (uint16_t)(a + nu + 1), d = (uint16_t)(c + 1);
            if (j > 0)      { I.push_back(a); I.push_back(c); I.push_back(b); }
            if (j < nv - 1) { I.push_back(b); I.push_back(c); I.push_back(d); }
        }
}
static Ladder synthLadder(const std::vector<std::vector<uint16_t>>& lv, const std::vector<SkinnedPBRVertex>& V) {
    Ladder L;
    L.verts = V;
    L.hdr.vertexFormat = VF_SKINNED_F32;
    L.hdr.vertexStride = (uint16_t)kStrideF32;
    for (size_t l = 0; l < lv.size(); ++l) {
        LevelRec r{};
        r.indexFirst = (uint32_t)L.indices.size();
        r.indexCount = (uint32_t)lv[l].size();
        r.prefixV = (uint32_t)V.size();
        r.tierClass = TIER_FAITHFUL;
        for (int t = 0; t < kNumTiers; ++t) r.dCert[t] = 0.0f;
        L.indices.insert(L.indices.end(), lv[l].begin(), lv[l].end());
        L.levels.push_back(r);
    }
    L.hdr.nLevels = (uint16_t)lv.size();
    return L;
}
/* --frame-dist: VISIBLY-DIFFERENT PIXELS PER LEVEL AT THE MESH'S OWN TestVenue DISTANCE (coordinator 09-22 23:5x, the
 * per-FRAME budget arm). For each level vs HIGH, at d_eff = (nearest instance distance - 1 m) on a 3840x2160 target:
 * pixels at CIEDE2000 >= 1 or a coverage flip, worst of the gate's 8 views, max over rest + 3 canonical poses. One row
 * per level; the greedy allocation of a frame budget is done offline (price_frame_budget.py). */
static std::string framePx(const std::string& uuid, const Ladder& L, const CpuMesh& cm, double deff, int inst) {
    namespace fr = fidelity_raster;
    const int K = (int)L.levels.size();
    std::vector<std::vector<uint16_t>> idx((size_t)K);
    for (int l = 0; l < K; ++l) {
        const LevelRec& r = L.levels[(size_t)l];
        idx[(size_t)l].assign(L.indices.begin() + r.indexFirst, L.indices.begin() + r.indexFirst + r.indexCount);
    }
    std::vector<std::vector<fr::Surf>> S(1, std::vector<fr::Surf>((size_t)K));
    for (int l = 0; l < K; ++l) S[0][(size_t)l] = fr::surfFrom(L.verts, idx[(size_t)l]);
    if (cm.hasInvBind) {
        std::vector<double> piv;
        fr::jointPivots(cm, piv);
        for (int pose = 1; pose <= 3; ++pose) {
            std::vector<fr::Aff> G;
            fr::buildPalette(pose, piv, G);
            S.emplace_back((size_t)K);
            for (int l = 0; l < K; ++l) S.back()[(size_t)l] = fr::posedSurf(L.verts, idx[(size_t)l], G);
        }
    }
    std::vector<long> px((size_t)K, 0), foot((size_t)K, 0);
    for (size_t q = 0; q < S.size(); ++q) {
        double c[3];
        fr::objRadius(S[q][0], c);
        for (int l = 1; l < K; ++l) {
            const fr::ObjLev o = fr::imgCompare3(S[q][0], S[q][(size_t)l], c, deff, 2160);
            px[(size_t)l] = std::max(px[(size_t)l], o.lev[0]);
            foot[(size_t)l] = std::max(foot[(size_t)l], o.footMax);
        }
    }
    std::string out;
    for (int l = 0; l < K; ++l) {
        const LevelRec& r = L.levels[(size_t)l];
        out += fmt("FRAMEPX\t%s\t%d\t%.4f\t%d\t%ld\t%ld\t%u\t%u\t%u\t%.6g\n", uuid.c_str(), l, deff, inst, px[(size_t)l], foot[(size_t)l],
                   r.prefixV, r.indexCount, (unsigned)r.flags, r.epsPosed);
    }
    return out;
}

/* --curve-every / --curve-validate: the per-FRAME budget arm (owner ruling 09-23 06:23). Curves are computed by the
 * engine's ladder_cost_curve() and read back through the packed blob's View (ladder_level_cost_px), exactly as the
 * runtime selector will. Validation measures DIRECTLY, with the same renderer, at points BETWEEN curve samples:
 *   res<H>  : native output at H = 1080 / 1440 / 2160 at the SAME output ppm (the resolution rule: cost depends on ppm)
 *   up<s>   : render at s x 2160, bilinear-upscale both images to 2160, count dE2000 >= 1 in OUTPUT pixels (the
 *             render-scale rule: cost_out = C(s * ppm) / s^2) */
static void directCost(const std::vector<std::vector<fidelity_raster::Surf>>& S, const std::vector<std::array<double, 3>>& C,
                       int level, double ppmOut, int H, double s, long& out) {
    namespace fr = fidelity_raster;
    const double Hr = s * H;
    const double d = (Hr / (2.0 * std::tan(0.5 * kCurveVfovRad))) / (s * ppmOut);   /* distance giving render ppm s*ppmOut */
    long worst = 0;
    for (size_t q = 0; q < S.size(); ++q) {
        for (int vi = 0; vi < 8; ++vi) {
            const fr::View3 v = fr::viewFor(S[q][0], nullptr, nullptr, C[q].data(), vi, d, (int)std::lround(Hr));
            if (!v.ok) continue;
            fr::Shot a, b;
            fr::shoot(S[q][0], v, a);
            fr::shoot(S[q][(size_t)level], v, b);
            long n = 0;
            if (s == 1.0) n = fr::compareRgb(a.rb, a.rgb, b.rb, b.rgb).lev[0];
            else {
                /* bilinear upscale of the render crop (background black outside it) to output pixels */
                const int X0 = (int)std::floor(v.x0 / s), X1 = (int)std::ceil((v.x0 + v.w) / s);
                const int Y0 = (int)std::floor(v.y0 / s), Y1 = (int)std::ceil((v.y0 + v.h) / s);
                auto sample = [&](const fr::Shot& sh, double xr, double yr, int ch) {
                    const int xi = (int)std::floor(xr), yi = (int)std::floor(yr);
                    const double fx = xr - xi, fy = yr - yi;
                    double acc = 0.0;
                    for (int dy = 0; dy < 2; ++dy)
                        for (int dx = 0; dx < 2; ++dx) {
                            const int x = xi + dx, y = yi + dy;
                            double c = 0.0;
                            if (x >= 0 && y >= 0 && x < v.w && y < v.h) {
                                const size_t pi = (size_t)y * v.w + x;
                                if (sh.rb.tri[pi] >= 0) c = sh.rgb[3 * pi + ch];
                            }
                            acc += c * (dx ? fx : 1.0 - fx) * (dy ? fy : 1.0 - fy);
                        }
                    return (uint8_t)std::lround(std::min(255.0, std::max(0.0, acc)));
                };
                for (int Y = Y0; Y < Y1; ++Y)
                    for (int X = X0; X < X1; ++X) {
                        const double xr = (X + 0.5) * s - 0.5 - v.x0, yr = (Y + 0.5) * s - 0.5 - v.y0;
                        uint8_t ca[3], cb[3];
                        for (int ch = 0; ch < 3; ++ch) { ca[ch] = sample(a, xr, yr, ch); cb[ch] = sample(b, xr, yr, ch); }
                        if (ca[0] == cb[0] && ca[1] == cb[1] && ca[2] == cb[2]) continue;
                        double la[3], lb[3];
                        fr::srgb8ToLab(ca, la);
                        fr::srgb8ToLab(cb, lb);
                        if (fr::deltaE2000(la, lb) >= 1.0) ++n;
                    }
            }
            worst = std::max(worst, n);
        }
    }
    out = worst;
}
static std::string curveValidate(const std::string& uuid, const Ladder& L, const View& v, const CpuMesh& cm) {
    namespace fr = fidelity_raster;
    const int K = (int)L.levels.size();
    std::vector<std::vector<uint16_t>> idx((size_t)K);
    for (int l = 0; l < K; ++l) {
        const LevelRec& r = L.levels[(size_t)l];
        idx[(size_t)l].assign(L.indices.begin() + r.indexFirst, L.indices.begin() + r.indexFirst + r.indexCount);
    }
    std::vector<std::vector<fr::Surf>> S(1, std::vector<fr::Surf>((size_t)K));
    for (int l = 0; l < K; ++l) S[0][(size_t)l] = fr::surfFrom(L.verts, idx[(size_t)l]);
    if (cm.hasInvBind) {
        std::vector<double> piv;
        fr::jointPivots(cm, piv);
        for (int pose = 1; pose <= 3; ++pose) {
            std::vector<fr::Aff> G;
            fr::buildPalette(pose, piv, G);
            S.emplace_back((size_t)K);
            for (int l = 0; l < K; ++l) S.back()[(size_t)l] = fr::posedSurf(L.verts, idx[(size_t)l], G);
        }
    }
    std::vector<std::array<double, 3>> C(S.size());
    for (size_t q = 0; q < S.size(); ++q) { double c[3]; fr::objRadius(S[q][0], c); for (int k = 0; k < 3; ++k) C[q][(size_t)k] = c[k]; }
    std::string out;
    const int M = v.hdr->curvePoints;
    for (int l = 1; l < K; ++l) {
        /* test points: geometric midpoints between samples whose cost is in [2, 4000] px (the budget-relevant range) */
        int tested = 0;
        for (int k = 0; k + 1 < M && tested < 3; ++k) {
            const uint16_t c0 = v.costCurve[(size_t)l * M + k], c1 = v.costCurve[(size_t)l * M + k + 1];
            if (std::max(c0, c1) < 2 || std::max(c0, c1) > 4000) continue;
            ++tested;
            const double ppm = (double)v.hdr->curvePpm0 * std::pow((double)v.hdr->curvePpmStep, k + 0.5);
            const struct { const char* name; int H; double s; } arms[5] = {
                { "res1080", 1080, 1.0 }, { "res1440", 1440, 1.0 }, { "res2160", 2160, 1.0 }, { "up0.5", 2160, 0.5 }, { "up0.75", 2160, 0.75 } };
            for (const auto& a : arms) {
                long direct = 0;
                directCost(S, C, l, ppm, a.H, a.s, direct);
                PresentPath pp;
                pp.renderScale = a.s;
                pp.upscaler = (a.s == 1.0) ? (uint8_t)UPSCALE_NONE : (uint8_t)UPSCALE_BILINEAR_BLIT;
                const uint32_t pred = ladder_level_cost_px(v, l, ppm, pp, COST_PER_INSTANCE);
                const uint32_t raw = ladder_level_cost_px(v, l, ppm, pp, COST_RAW);
                const uint32_t frameC = ladder_level_cost_px(v, l, ppm, pp, COST_FRAME);
                out += fmt("CURVEVAL\t%s\t%d\t%s\t%.5g\t%u\t%ld\t%u\t%u\t%u\t%u\n", uuid.c_str(), l, a.name, ppm, pred, direct, c0, c1, raw, frameC);
            }
        }
    }
    return out;
}

/* API controls (coordinator QC items 3 and 5): the lookup takes the sample AT OR ABOVE the query ppm, a saturated sample
 * and anything past the last sample refuse, the curve pass saturates at 65535 instead of wrapping, and every unvalidated
 * present path refuses. */
static std::string apiControls(bool& pass) {
    std::string out;
    auto ctrl = [&](const char* name, double got, double lo, double hi) {
        const bool ok = got >= lo && got <= hi;
        pass = pass && ok;
        out += fmt("APICTRL\t%s\tgot=%.6g\texpect=[%.6g,%.6g]\t%s\n", name, got, lo, hi, ok ? "OK" : "FAIL");
    };
    Ladder L;
    L.hdr.nLevels = 2;
    L.levels.resize(2);
    L.hdr.curvePoints = 5;
    L.hdr.curvePpm0 = 10.0f;
    L.hdr.curvePpmStep = 2.0f;   /* samples at ppm 10, 20, 40, 80, 160 */
    L.costCurve = { 0, 0, 0, 0, 0,   /* level 0 */
                    3, 1, 40, 65534, 65535 };
    L.verts.resize(4); L.indices = { 0, 1, 2 };
    L.levels[0].prefixV = 4; L.levels[0].indexCount = 3; L.levels[1].prefixV = 4; L.levels[1].indexCount = 3;
    L.hdr.ladderVerts = 4; L.hdr.indicesTotal = 3; L.hdr.nFaces = 1; L.faceRanges = { { 0, 3 }, { 0, 3 } };
    L.hdr.magic = kMagic; L.hdr.format = kFormat; L.hdr.headerBytes = sizeof(Header);
    L.hdr.vertexFormat = VF_SKINNED_F32; L.hdr.vertexStride = (uint16_t)kStrideF32;
    const std::vector<uint8_t> b = ladder_pack(L);
    std::vector<uint64_t> al((b.size() + 7) / 8);
    std::memcpy(al.data(), b.data(), b.size());
    View v;
    const char* why = nullptr;
    ctrl("synthetic_blob_views", ladder_view((const uint8_t*)al.data(), b.size(), v, &why) && v.costCurve ? 1 : 0, 1, 1);
    if (!v.costCurve) return out;
    PresentPath nat;
    ctrl("at_sample_uses_it_raw", ladder_level_cost_px(v, 1, 20.0, nat, COST_RAW), 1, 1);
    ctrl("between_uses_upper_raw_15ppm", ladder_level_cost_px(v, 1, 15.0, nat, COST_RAW), 1, 1);      /* upper = 1, not 3 */
    ctrl("between_uses_upper_raw_30ppm", ladder_level_cost_px(v, 1, 30.0, nat, COST_RAW), 40, 40);    /* never 1 (downward) */
    ctrl("frame_rule_native_30ppm", ladder_level_cost_px(v, 1, 30.0, nat, COST_FRAME), 42, 42);       /* ceil(1.05*40) */
    ctrl("per_instance_takes_bracket_max_15ppm", ladder_level_cost_px(v, 1, 15.0, nat, COST_PER_INSTANCE), 6, 6); /* ceil(1.5*3)+1 */
    ctrl("below_first_sample_uses_sample0", ladder_level_cost_px(v, 1, 5.0, nat, COST_RAW), 3, 3);
    ctrl("65534_is_a_value", ladder_level_cost_px(v, 1, 80.0, nat, COST_RAW), 65534, 65534);
    ctrl("saturated_65535_refuses", ladder_level_cost_px(v, 1, 160.0, nat, COST_RAW) == kCostUnknown ? 1 : 0, 1, 1);
    ctrl("bracketing_a_saturated_sample_refuses", ladder_level_cost_px(v, 1, 120.0, nat, COST_FRAME) == kCostUnknown ? 1 : 0, 1, 1);
    ctrl("past_last_sample_refuses", ladder_level_cost_px(v, 1, 400.0, nat, COST_FRAME) == kCostUnknown ? 1 : 0, 1, 1);
    ctrl("level0_costs_0", ladder_level_cost_px(v, 0, 400.0, nat, COST_FRAME), 0, 0);
    PresentPath p;
    p.upscaler = UPSCALE_BILINEAR_BLIT; p.renderScale = 0.5;
    ctrl("bilinear_0.5_frame_rule", ladder_level_cost_px(v, 1, 60.0, p, COST_FRAME), 168, 168);   /* ppmR 30 -> upper 40; (40+2)/0.25 */
    p.renderScale = 0.9;  ctrl("bilinear_0.9_unvalidated_refuses", ladder_level_cost_px(v, 1, 60.0, p) == kCostUnknown ? 1 : 0, 1, 1);
    p.renderScale = 0.4;  ctrl("bilinear_0.4_unvalidated_refuses", ladder_level_cost_px(v, 1, 60.0, p) == kCostUnknown ? 1 : 0, 1, 1);
    p.renderScale = 0.5; p.upscaler = UPSCALE_RCAS;  ctrl("rcas_refuses", ladder_level_cost_px(v, 1, 60.0, p) == kCostUnknown ? 1 : 0, 1, 1);
    p.upscaler = UPSCALE_OTHER; ctrl("other_upscaler_refuses", ladder_level_cost_px(v, 1, 60.0, p) == kCostUnknown ? 1 : 0, 1, 1);
    p.upscaler = UPSCALE_BILINEAR_BLIT; p.frameGeneration = true; ctrl("frame_generation_refuses", ladder_level_cost_px(v, 1, 60.0, p) == kCostUnknown ? 1 : 0, 1, 1);
    PresentPath rs; rs.renderScale = 0.5;   /* render scale without an upscaler named */
    ctrl("renderscale_without_upscaler_refuses", ladder_level_cost_px(v, 1, 60.0, rs) == kCostUnknown ? 1 : 0, 1, 1);
    PresentPath nr; nr.upscaler = UPSCALE_RCAS;  /* sharpen at native */
    ctrl("native_rcas_refuses", ladder_level_cost_px(v, 1, 60.0, nr) == kCostUnknown ? 1 : 0, 1, 1);
    ctrl("no_curve_refuses", [&] { View w = v; w.costCurve = nullptr; return ladder_level_cost_px(w, 1, 20.0, nat) == kCostUnknown ? 1 : 0; }(), 1, 1);
    return out;
}

/* the curve pass SATURATES: a level that differs everywhere (a 1.5x sphere) exceeds 65,535 differing pixels at the near
 * samples (the object radius reaches 256 px); the stored value must be exactly 65535 there, never a wrapped small number */
static std::string curveSatControl(bool& pass) {
    std::vector<SkinnedPBRVertex> V;
    std::vector<uint16_t> I0, I1;
    uvSphere(0.5, 1.0, 0.0f, V, I0, 0);
    const uint16_t n0 = (uint16_t)V.size();
    uvSphere(0.5, 1.5, 0.0f, V, I1, n0);
    Ladder L = synthLadder({ I0, I1 }, V);
    CurveInfo ci;
    CurveParams cp;
    cp.posed = false;
    ladder_cost_curve(L, cp, &ci, nullptr);
    const int M = L.hdr.curvePoints;
    int sat = 0, wrapped = 0;
    uint16_t prev = 0, maxv = 0;
    for (int k = 0; k < M; ++k) {
        const uint16_t c = L.costCurve[(size_t)M + k];
        if (c == 65535) ++sat;
        if (prev == 65535 && c != 65535) ++wrapped;   /* once saturated, a nearer sample may not drop back */
        prev = c; maxv = std::max(maxv, c);
    }
    const bool ok = sat >= 1 && wrapped == 0 && maxv == 65535;
    pass = pass && ok;
    return fmt("APICTRL\tcurve_pass_saturates_not_wraps\tpoints=%d\tsaturated=%d\tdropBack=%d\tmax=%u\t%s\n", M, sat, wrapped, (unsigned)maxv,
               ok ? "OK" : "FAIL");
}

static std::string certControls(const CertParams& cp, bool& pass) {
    std::string out;
    auto ctrl = [&](const char* name, double got, double lo, double hi) {
        const bool ok = got >= lo && got <= hi;
        pass = pass && ok;
        out += fmt("CERTCTRL\t%s\tgot=%.6g\texpect=[%.6g,%.6g]\t%s\n", name, got, lo, hi, ok ? "OK" : "FAIL");
    };
    std::vector<SkinnedPBRVertex> V;
    std::vector<uint16_t> I0, I1, I2;
    uvSphere(0.5, 1.0, 0.0f, V, I0, 0);
    const uint16_t n0 = (uint16_t)V.size();
    uvSphere(0.5, 1.02, 0.0f, V, I1, n0);             /* 1 cm radial offset */
    const uint16_t n1 = (uint16_t)V.size();
    uvSphere(0.5, 1.0, 0.02f, V, I2, n1);             /* UV shift 0.02 (16 % of a texture cycle) */
    {
        Ladder L = synthLadder({ I0, I0 }, V);
        CertInfo ci;
        ladder_certify(L, cp, &ci);
        ctrl("identity_level_censored_t0", ci.levels[1].censored[0] ? 1 : 0, 1, 1);
        const double dHi = fidelity_raster::kPpmAt1m1080 / ci.ppmHi, f = std::pow(2.0, 1.0 / cp.stepsPerOctave);
        ctrl("identity_level_dCertF_is_nearest_step_m", L.levels[1].dCert[0], dHi * 0.9999, dHi * f * 1.0001);
    }
    {
        Ladder L = synthLadder({ I0, I1 }, V);
        CertInfo ci;
        ladder_certify(L, cp, &ci);
        ctrl("offset_1cm_certified_ppm_rest_faithful", ci.levels[1].ppmRest[0], 1.0, 100.0);
        ctrl("offset_1cm_not_censored", ci.levels[1].censored[0] ? 1 : 0, 0, 0);
    }
    {
        Ladder L = synthLadder({ I0, I2 }, V);
        CertInfo ci;
        ladder_certify(L, cp, &ci);
        ctrl("uv_shift_0.02_not_censored", ci.levels[1].censored[0] ? 1 : 0, 0, 0);
    }
    {   /* level 1 = offset, level 2 = identical to HIGH: vs HIGH is clean, the transition from level 1 is not */
        Ladder L = synthLadder({ I0, I1, I0 }, V);
        CertInfo ci;
        ladder_certify(L, cp, &ci);
        /* level 2 is identical to HIGH: its rest vs-HIGH certificate reaches the nearest step, but the full rule fails
         * because the L1 -> L2 transition pops */
        ctrl("transition_row_catches_L1_to_L2", (!ci.levels[2].censored[0] && ci.levels[2].ppmRest[0] >= ci.ppmHi / std::pow(2.0, 1.0 / cp.stepsPerOctave) * 0.999) ? 1 : 0, 1, 1);
        ctrl("transition_level2_rest_vsHigh_reaches_nearest", ci.levels[2].ppmRest[0] > 0.0 ? 1 : 0, 1, 1);
        ctrl("monotone_dCertF_L2_ge_L1", L.levels[2].dCert[0] >= L.levels[1].dCert[0] ? 1 : 0, 1, 1);
    }
    return out;
}
#endif

/* ------------------------------------------------------------------ --profile: where the build time goes
 * Per mesh, single thread, thread-CPU ms of the operator on the welded input in 4 configurations:
 *   F1   FAITHFUL phase only, no step record   (what one band costs)
 *   F3   all 3 phases, no step record          (the phase re-seeds)
 *   F3R  all 3 phases, step record (= simplify_qem_sequence: executed-deviation re-projection per step)
 *   LB   the whole ladder_build (weld + F3R + assembly) */
static std::string profileMesh(const CpuMesh& cm, const LadderParams& lp) {
    Ladder L;
    BuildInfo bi;
    double c0 = threadCpuMs();
    if (ladder_build_v5(cm, lp, L, &bi) != BUILD_OK) return "";
    const double lb = threadCpuMs() - c0;
    /* rebuild the welded input exactly as ladder_build does: ladder VB in ladder order + IB_0 (a renumbering only) */
    std::vector<SkinnedPBRVertex> WV(L.verts);
    const LevelRec& r0 = L.levels[0];
    std::vector<uint16_t> WI(L.indices.begin() + r0.indexFirst, L.indices.begin() + r0.indexFirst + r0.indexCount);
    std::vector<int32_t> fs, fc;
    for (uint32_t f = 0; f < L.hdr.nFaces; ++f) { fs.push_back(L.faceRanges[f].first - (int32_t)r0.indexFirst); fc.push_back(L.faceRanges[f].count); }
    SimplifyPhase ph[3];
    for (int t = 0; t < 3; ++t) {
        const int row = lp.selectionTiers ? (t == 0 ? (int)TIER_LOSSY : (int)TIER_AGGRESSIVE) : t;
        phase_params(row, ph[t].allowBoundaryEdgeCollapse, ph[t].skinL1Max, ph[t].normalCosMin, ph[t].flipCosMin, ph[t].normalTol);
        ph[t].maxErrWorld = (double)lp.phaseCapM[t];
        const LadderParams::PhaseOverride& o = lp.phaseOverride[t];
        if (o.on) { ph[t].allowBoundaryEdgeCollapse = o.rim; ph[t].skinL1Max = o.skinL1Max; ph[t].normalCosMin = o.normalCosMin;
                    ph[t].flipCosMin = o.flipCosMin; ph[t].normalTol = o.normalTol; }
    }
    std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> os, oc;
    SimplifyStats stF;
    auto run = [&](int nPh, bool rec) {
        SimplifyParams sp;
        sp.phases = ph; sp.nPhases = (uint32_t)nPh; sp.survivorVerbatim = true;
        std::vector<SimplifyStep> steps;
        if (rec) sp.recordSteps = &steps;
        const double t0 = threadCpuMs();
        simplify_qem_to_tri_target(WV, WI, fs.data(), fc.data(), (uint32_t)fs.size(), 4u, ov, oi, os, oc, sp);
        const double ms = threadCpuMs() - t0;
        if (nPh == 1 && !rec) stF = simplify_last_stats();
        return ms;
    };
    const int nOp = lp.selectionTiers ? 2 : 3;
    const double f1 = run(1, false), f3 = run(nOp, false), f3r = run(nOp, true);
    const SimplifyStats& s = stF;
    return fmt("PROF\tV=%u\tsteps=%u\tF1=%.2f\tF3=%.2f\tF3R=%.2f\tLB=%.2f\tweldMs=%.2f\tasmMs=%.2f"
               "\tFcollapses=%llu\trejAttr=%llu\trejSkin=%llu\trejNormFold=%llu\trejFlip=%llu\trejArea=%llu\trejGArea=%llu"
               "\trejSpike=%llu\trejBndRule=%llu\trejLink=%llu\trejLinkCond=%llu\trejNonMan=%llu\trejPinch=%llu\trejSeam=%llu"
               "\trejBndEdge=%llu\trecost=%llu\tsuperseded=%llu\n",
               L.hdr.ladderVerts, bi.steps, f1, f3, f3r, lb, bi.msWeld, bi.msAssemble,
               (unsigned long long)s.collapsesAccepted, (unsigned long long)s.rejectedAttr, (unsigned long long)s.rejectedSkin,
               (unsigned long long)s.rejectedNormalFold, (unsigned long long)s.rejectedFlip, (unsigned long long)s.rejectedArea,
               (unsigned long long)s.rejectedGlobalArea, (unsigned long long)s.rejectedSpike, (unsigned long long)s.rejectedBoundaryRule,
               (unsigned long long)s.rejectedLink, (unsigned long long)s.rejectedLinkCondition, (unsigned long long)s.rejectedNonManifold,
               (unsigned long long)s.rejectedPinched, (unsigned long long)s.rejectedSeam, (unsigned long long)s.rejectedBoundaryEdgeRule,
               (unsigned long long)s.recostPushBack, (unsigned long long)s.supersededDropped);
}

/* ------------------------------------------------------------------ main */
struct Cfg {
    std::string list, assets, out;
    int threads = 4, dEvery = 10, eEvery = 20, maxN = 0, shard = 0;
    int certEvery = 0, certMax = 50;
    double caps[3] = { 0.0, 0.0, 0.0 };
    int profile = 0;
    bool legacy = false;
    double certDE = 0.0;
    std::string frameDist;
    std::string dumpDir;
    std::string dumpCpuDir;   /* --dump-cpu: the decoded CpuMesh (ladder_build's exact input) for ladder-bench */
    int curveEvery = 0, curveValidateN = 0;
    LadderParams::PhaseOverride guard[3];
    double eBudget = 4.0e8;
};

struct Result {
    std::string uuid, path;
    int32_t status = 0;
    BuildInfo info;
    double cpuMs = 0.0, wallMs = 0.0;
    std::vector<LevelRec> levels;
    Header hdr{};
    Oracles O;
    size_t blobBytes = 0;
    uint32_t srcTris = 0;
#ifdef LADDER_HAVE_RASTER
    CertCmp cert;
#endif
    std::string prof;
    std::string framePx;
    std::string curveRows;
    int curvePoints = 0;
    double curveMs = 0.0;
    size_t curveBytes = 0;
    bool curveRoundTrip = true;
};

static std::string uuidOf(const std::string& path) {
    size_t s = path.find_last_of("/\\");
    std::string f = (s == std::string::npos) ? path : path.substr(s + 1);
    size_t d = f.find('.');
    return d == std::string::npos ? f : f.substr(0, d);
}

int main(int argc, char** argv) {
    Cfg cfg;
    for (int i = 1; i < argc; ++i) {
        const std::string a = argv[i];
        const char* nx = (i + 1 < argc) ? argv[i + 1] : nullptr;
        if (a == "--list" && nx) cfg.list = nx, ++i;
        else if (a == "--assets" && nx) cfg.assets = nx, ++i;
        else if (a == "--out" && nx) cfg.out = nx, ++i;
        else if (a == "--threads" && nx) cfg.threads = std::max(1, std::atoi(nx)), ++i;
        else if (a == "--d-every" && nx) cfg.dEvery = std::atoi(nx), ++i;
        else if (a == "--e-every" && nx) cfg.eEvery = std::atoi(nx), ++i;
        else if (a == "--e-budget" && nx) cfg.eBudget = std::atof(nx), ++i;
        else if (a == "--max" && nx) cfg.maxN = std::atoi(nx), ++i;
        else if (a == "--shard" && nx) cfg.shard = std::atoi(nx), ++i;
        else if (a == "--cert-every" && nx) cfg.certEvery = std::atoi(nx), ++i;
        else if (a == "--cert-max" && nx) cfg.certMax = std::atoi(nx), ++i;
        else if (a == "--profile" && nx) cfg.profile = std::atoi(nx), ++i;
        else if (a == "--legacy") cfg.legacy = true;
        else if (a == "--no-preempt") g_noPreempt = true;   /* the A/B pool emulation runs INSIDE its own leg's lock */
        else if (a == "--cert-de" && nx) cfg.certDE = std::atof(nx), ++i;
        else if (a == "--frame-dist" && nx) cfg.frameDist = nx, ++i;
        else if (a == "--dump-blobs" && nx) cfg.dumpDir = nx, ++i;
        else if (a == "--dump-cpu" && nx) cfg.dumpCpuDir = nx, ++i;
        else if (a == "--curve-every" && nx) cfg.curveEvery = std::atoi(nx), ++i;
        else if (a == "--curve-validate" && nx) cfg.curveValidateN = std::atoi(nx), ++i;
        else if (a == "--guard" && nx) {   /* --guard <0|1|2>:normalTol,skinL1Max,flipCosMin,rim[,normalCosMin] */
            int ph = -1; double nt = 0, sk = 0.2, fl = 0.3, nc = 0.0; int rim = 0;
            if (std::sscanf(nx, "%d:%lf,%lf,%lf,%d,%lf", &ph, &nt, &sk, &fl, &rim, &nc) >= 5 && ph >= 0 && ph < 3) {
                cfg.guard[ph].on = true; cfg.guard[ph].normalTol = nt; cfg.guard[ph].skinL1Max = sk; cfg.guard[ph].flipCosMin = fl;
                cfg.guard[ph].rim = rim != 0; cfg.guard[ph].normalCosMin = nc;
            }
            ++i;
        }
        else if (a == "--caps" && nx) { std::sscanf(nx, "%lf,%lf,%lf", &cfg.caps[0], &cfg.caps[1], &cfg.caps[2]); ++i; }
        else { std::fprintf(stderr, "usage: ladder-probe --list <f> [--assets <dir>] --out <dir> [--threads N] [--d-every N] [--e-every N] [--e-budget X] [--max N] [--shard k]\n"); return 2; }
    }
    if (cfg.list.empty() || cfg.out.empty()) { std::fprintf(stderr, "--list and --out are required\n"); return 2; }
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
        calibrateCycles();
    }
    std::vector<std::string> paths;
    {
        std::ifstream f(cfg.list.c_str());
        if (!f) { std::fprintf(stderr, "cannot open %s\n", cfg.list.c_str()); return 2; }
        std::string line;
        while (std::getline(f, line)) {
            while (!line.empty() && (line.back() == '\r' || line.back() == ' ')) line.pop_back();
            if (line.empty() || line[0] == '#') continue;
            std::string p = line;
            if (p.find('/') == std::string::npos && p.find('\\') == std::string::npos && !cfg.assets.empty())
                p = cfg.assets + "\\" + p + ".mesh";
            else if (!cfg.assets.empty()) p = cfg.assets + "\\" + uuidOf(p) + ".mesh";
            paths.push_back(p);
            if (cfg.maxN > 0 && (int)paths.size() >= cfg.maxN) break;
        }
    }
    LadderParams lp;
    /* --frame-dist: uuid -> (nearest non-self instance distance, instance count) from the TestVenue settled-frame census */
    std::map<std::string, std::pair<double, int>> frameD;
    if (!cfg.frameDist.empty()) {
        std::ifstream fd(cfg.frameDist.c_str());
        std::string line;
        std::getline(fd, line);
        while (std::getline(fd, line)) {
            std::vector<std::string> c;
            size_t s = 0;
            for (;;) { const size_t e = line.find(',', s); c.push_back(line.substr(s, e == std::string::npos ? std::string::npos : e - s)); if (e == std::string::npos) break; s = e + 1; }
            if (c.size() < 7 || c[2] == "1" || c[3].empty()) continue;   /* self is pinned HIGH */
            const double d = std::atof(c[3].c_str());
            auto& v = frameD[c[6]];
            if (v.second == 0 || d < v.first) v.first = d;
            ++v.second;
        }
    }
    for (int t = 0; t < kNumTiers; ++t) lp.phaseCapM[t] = (float)cfg.caps[t];
    for (int t = 0; t < kNumTiers; ++t) if (cfg.guard[t].on) lp.phaseOverride[t] = cfg.guard[t];
    lp.selectionTiers = !cfg.legacy;
    std::vector<Result> results(paths.size());
    std::atomic<size_t> next{ 0 };
    std::atomic<int> done{ 0 };
    std::atomic<int> certTaken{ 0 };
    std::atomic<int> valTaken{ 0 };
    (void)certTaken;
    std::string certCtrlOut;
    bool certCtrlPass = true;
#ifdef LADDER_HAVE_RASTER
    if (cfg.certEvery > 0) certCtrlOut = certControls(CertParams(), certCtrlPass);
    if (cfg.curveEvery > 0) { bool ap = true; certCtrlOut += apiControls(ap); certCtrlOut += curveSatControl(ap); certCtrlOut += fmt("API controls: %s\n", ap ? "PASS" : "FAIL"); }
#endif
    const auto t0 = std::chrono::steady_clock::now();
    auto worker = [&]() {
        for (;;) {
            preemptGate();
            const size_t i = next++;
            if (i >= paths.size()) return;
            Result& R = results[i];
            R.path = paths[i];
            R.uuid = uuidOf(paths[i]);
            std::vector<unsigned char> bytes;
            if (!readFile(paths[i], bytes)) { R.status = -1; continue; }
            CpuMesh cm;
            if (!decode_asset_to_cpu(bytes.data(), (unsigned)bytes.size(), LOD_FIRST_AVAILABLE, 0, cm)) { R.status = -2; continue; }
            if (!cm.isRigged) { R.status = -3; continue; }
            R.srcTris = (uint32_t)(cm.idx.size() / 3);
            if (!cfg.dumpCpuDir.empty()) {   /* <uuid>.cpm: "CPM1", nV, nI, nR, SkinnedPBRVertex[nV], uint16[nI], {int32 start, count}[nR] */
                if (std::FILE* cf = std::fopen((cfg.dumpCpuDir + "\\" + R.uuid + ".cpm").c_str(), "wb")) {
                    const uint32_t hdr[4] = { 0x314D5043u, (uint32_t)cm.rigVerts.size(), (uint32_t)cm.idx.size(), (uint32_t)cm.ranges.size() };
                    std::fwrite(hdr, sizeof(hdr), 1, cf);
                    std::fwrite(cm.rigVerts.data(), sizeof(SkinnedPBRVertex), cm.rigVerts.size(), cf);
                    std::fwrite(cm.idx.data(), sizeof(uint16_t), cm.idx.size(), cf);
                    std::fwrite(cm.ranges.data(), sizeof(MeshBuffersRange_C), cm.ranges.size(), cf);
                    std::fclose(cf);
                }
            }
            if (cfg.profile > 0 && i < (size_t)cfg.profile) R.prof = profileMesh(cm, lp);
            Ladder L;
            const double c0 = threadCpuMs();
            const auto w0 = std::chrono::steady_clock::now();
            R.status = ladder_build_v5(cm, lp, L, &R.info);
            R.wallMs = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - w0).count();
            R.cpuMs = threadCpuMs() - c0;
            if (R.status != BUILD_OK) continue;
            const std::vector<uint8_t> blob = ladder_pack(L);
            if (!cfg.dumpDir.empty()) {   /* R1c workload input: the blob + the rig's joint pivots (159 x 3 double, mesh frame) */
                if (std::FILE* bf = std::fopen((cfg.dumpDir + "\\" + R.uuid + ".ldr").c_str(), "wb")) { std::fwrite(blob.data(), 1, blob.size(), bf); std::fclose(bf); }
                /* ladder_cost_curve poses the mesh only when the rig has inverse binds: no .piv = rest only, the same rule */
                if (cm.hasInvBind) {
                    std::vector<double> piv;
#ifdef LADDER_HAVE_RASTER
                    fidelity_raster::jointPivots(cm, piv);   /* exactly the pivots ladder_cost_curve uses */
#else
                    jointPivots(cm, piv);
#endif
                    if (std::FILE* pv = std::fopen((cfg.dumpDir + "\\" + R.uuid + ".piv").c_str(), "wb")) { std::fwrite(piv.data(), sizeof(double), piv.size(), pv); std::fclose(pv); }
                }
            }
            R.blobBytes = blob.size();
            /* the blob is the object under test: copy into 8-aligned storage and view it */
            std::vector<uint64_t> aligned((blob.size() + 7) / 8);
            std::memcpy(aligned.data(), blob.data(), blob.size());
            const uint8_t* bp = (const uint8_t*)aligned.data();
            View v;
            const char* why = nullptr;
            if (!ladder_view(bp, blob.size(), v, &why)) { R.O.b = false; R.O.bWhy = std::string("view: ") + (why ? why : "?"); }
            else {
                R.hdr = *v.hdr;
                R.levels.assign(v.levels, v.levels + v.hdr->nLevels);
                oracleA(cm, v, R.O);
                oracleBC(v, R.O);
                if (v.hdr->ladderHash != ladder_hash(L)) { R.O.d = false; R.O.dWhy = "stored hash != recomputed"; }
                if (cfg.dEvery > 0 && (i % (size_t)cfg.dEvery) == 0) {
                    R.O.dRun = true;
                    Ladder L1, L2;
                    std::thread other([&]() { ladder_build_v5(cm, lp, L2, nullptr); });
                    ladder_build_v5(cm, lp, L1, nullptr);
                    other.join();
                    const std::vector<uint8_t> b1 = ladder_pack(L1), b2 = ladder_pack(L2);
                    if (b1 != blob || b2 != blob) {
                        R.O.d = false;
                        R.O.dWhy = fmt("hash %016llx / %016llx / %016llx", (unsigned long long)L.hdr.ladderHash,
                                       (unsigned long long)L1.hdr.ladderHash, (unsigned long long)L2.hdr.ladderHash);
                    }
                }
                if (cfg.eEvery > 0 && (i % (size_t)cfg.eEvery) == 0) oracleE(cm, v, cfg.eBudget, R.O);
#ifdef LADDER_HAVE_RASTER
                if (cfg.certEvery > 0 && (i % (size_t)cfg.certEvery) == 0) {
                    const bool cmp = certTaken++ < cfg.certMax;
                    { CertParams cpx; cpx.faithfulDE = cfg.certDE; certCompare(R.uuid, L, cpx, R.cert, cmp, &R.levels, &cm); }
                }
                if (cfg.curveEvery > 0 && (i % (size_t)cfg.curveEvery) == 0) {
                    Ladder Lk = L;
                    CurveInfo ci;
                    const double c0 = threadCpuMs();
                    ladder_cost_curve(Lk, CurveParams(), &ci, &cm);
                    R.curveMs = threadCpuMs() - c0;
                    R.curvePoints = ci.points;
                    R.curveBytes = Lk.costCurve.size() * sizeof(uint16_t);
                    R.curveRows += fmt("CURVETIME\t%s\t%.1f\t%d\t%ld\t%u\t%zu\t%.4f\n", R.uuid.c_str(), R.curveMs, ci.points, ci.renders,
                                       L.hdr.ladderVerts, L.levels.size(), ci.R);
                    const std::vector<uint8_t> cb = ladder_pack(Lk);
                    std::vector<uint64_t> al((cb.size() + 7) / 8);
                    std::memcpy(al.data(), cb.data(), cb.size());
                    View cv;
                    const char* cwhy = nullptr;
                    if (!ladder_view((const uint8_t*)al.data(), cb.size(), cv, &cwhy) || !cv.costCurve) R.curveRoundTrip = false;
                    else {
                        for (size_t k = 0; k < Lk.costCurve.size(); ++k) if (cv.costCurve[k] != Lk.costCurve[k]) R.curveRoundTrip = false;
                        if (cv.hdr->ladderHash != L.hdr.ladderHash) R.curveRoundTrip = false;   /* curves never change identity */
                        const int M = cv.hdr->curvePoints;
                        for (int l = 1; l < (int)Lk.levels.size(); ++l) {
                            std::string row = fmt("CURVE\t%s\t%d\tppm0=%.6g\tstep=%.6g\tM=%d", R.uuid.c_str(), l, (double)cv.hdr->curvePpm0,
                                                  (double)cv.hdr->curvePpmStep, M);
                            for (int k = 0; k < M; ++k) row += fmt("\t%u", (unsigned)cv.costCurve[(size_t)l * M + k]);
                            R.curveRows += row + "\n";
                        }
                        if (valTaken++ < cfg.curveValidateN) R.curveRows += curveValidate(R.uuid, Lk, cv, cm);
                    }
                }
                if (!frameD.empty()) {
                    auto it = frameD.find(R.uuid);
                    if (it != frameD.end()) R.framePx = framePx(R.uuid, L, cm, std::max(it->second.first - 1.0, 0.5), it->second.second);
                }
#endif
            }
            const int d = ++done;
            if (d % 25 == 0) {
                const double s = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
                std::fprintf(stderr, "[ladder-probe] %d/%zu  %.0fs\n", d, paths.size(), s);
                std::fflush(stderr);
            }
        }
    };
    std::vector<std::thread> pool;
    for (int t = 0; t < cfg.threads; ++t) pool.emplace_back(worker);
    for (auto& t : pool) t.join();
    const double secs = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();

    /* ---- outputs ---- */
    std::string outDir = cfg.out;
    std::FILE* rows = std::fopen((outDir + "\\ladder_rows.tsv").c_str(), "wb");
    if (!rows) { std::fprintf(stderr, "cannot write under %s\n", outDir.c_str()); return 2; }
    std::fprintf(rows, "MESH\tuuid\tstatus\tsrcV\tsrcT\tweldV\tsteps\tstepsF\tstepsL\tstepsA\tK\tshadowL\tblobB\tcpuMs\twallMs\topMs\tasmMs"
                       "\toA\toB\toC\toD\toDrun\toE\toErun\teCov\teRatioRest\teRatioPosed\teMaxRest\teMaxPosed\tladderHash\twhy\n");
    std::fprintf(rows, "LEVEL\tuuid\tL\tprefixV\ttris\tsteps\ttier\tphase\tflags\tepsColor\tepsRest\tepsPosed\tgeo\tslide\tnormalChord\tskinL1\tdCertF\tdCertL\tdCertA\n");
    int nOK = 0, nFailA = 0, nFailB = 0, nFailC = 0, nFailD = 0, nFailE = 0, nD = 0, nE = 0;
    uint64_t pairSteps = 0, pairViol = 0, flipLevels = 0, flipFaces = 0, flipMeshes = 0;
    std::map<int, int> statusCount;
    std::vector<double> perTenK;
    double eWorstRest = 0.0, eWorstPosed = 0.0, eMinCov = 1.0;
    for (const Result& R : results) {
        statusCount[R.status]++;
        if (R.status != BUILD_OK) continue;
        ++nOK;
        const Oracles& O = R.O;
        nFailA += !O.a; nFailB += !O.b; nFailC += !O.c; nFailD += !O.d; nFailE += (O.eRun && !O.e);
        nD += O.dRun; nE += O.eRun;
        if (O.eRun) { eWorstRest = std::max(eWorstRest, O.eWorstRatioRest); eWorstPosed = std::max(eWorstPosed, O.eWorstRatioPosed); eMinCov = std::min(eMinCov, O.eCoverage); }
        if (R.info.weldVerts >= 1000) perTenK.push_back(R.cpuMs * 10000.0 / (double)R.info.weldVerts);
        pairSteps += R.info.seamPairSteps; pairViol += R.info.pairCutViolations;
        flipLevels += R.info.levelsDroppedFlip; flipFaces += R.info.flippedFaces; if (R.info.levelsDroppedFlip) ++flipMeshes;
        std::string why = O.aWhy + (O.bWhy.empty() ? "" : "|" + O.bWhy) + (O.cWhy.empty() ? "" : "|" + O.cWhy) +
                          (O.dWhy.empty() ? "" : "|" + O.dWhy) + (O.eWhy.empty() ? "" : "|" + O.eWhy);
        std::fprintf(rows, "MESH\t%s\t%d\t%u\t%u\t%u\t%u\t%u\t%u\t%u\t%u\t%u\t%zu\t%.3f\t%.3f\t%.3f\t%.3f\t%d\t%d\t%d\t%d\t%d\t%d\t%d\t%.4f\t%.4f\t%.4f\t%.6g\t%.6g\t%016llx\t%s\n",
                     R.uuid.c_str(), R.status, R.info.srcVerts, R.srcTris, R.info.weldVerts, R.info.steps, R.info.stepsPhase[0],
                     R.info.stepsPhase[1], R.info.stepsPhase[2], (unsigned)R.hdr.nLevels, R.hdr.shadowLevel, R.blobBytes, R.cpuMs,
                     R.wallMs, R.info.msOperator, R.info.msAssemble, (int)O.a, (int)O.b, (int)O.c, (int)O.d, (int)O.dRun, (int)O.e,
                     (int)O.eRun, O.eCoverage, O.eWorstRatioRest, O.eWorstRatioPosed, O.eMaxRestM, O.eMaxPosedM,
                     (unsigned long long)R.hdr.ladderHash, why.c_str());
        for (size_t L = 0; L < R.levels.size(); ++L) {
            const LevelRec& r = R.levels[L];
            std::fprintf(rows, "LEVEL\t%s\t%zu\t%u\t%u\t%u\t%u\t%u\t%u\t%.6g\t%.6g\t%.6g\t%.6g\t%.6g\t%.6g\t%.6g\t%.6g\t%.6g\t%.6g\n",
                         R.uuid.c_str(), L, r.prefixV, r.indexCount / 3, r.stepCount, (unsigned)r.tierClass, (unsigned)r.phase,
                         (unsigned)r.flags, r.epsColor, r.epsRest, r.epsPosed, r.geoMax, r.slideMax, r.normalChord, r.skinL1,
                         r.dCert[0], r.dCert[1], r.dCert[2]);
        }
    }
    std::fclose(rows);
    if (cfg.curveEvery > 0) {
        std::FILE* cf = std::fopen((outDir + "\\curves_" + std::to_string(cfg.shard) + ".tsv").c_str(), "wb");
        std::vector<double> ms;
        size_t bytes = 0; int nC = 0, bad = 0;
        for (const Result& R : results) {
            if (R.curvePoints <= 0) continue;
            ++nC; bad += !R.curveRoundTrip; ms.push_back(R.curveMs); bytes += R.curveBytes;
            if (cf) std::fputs(R.curveRows.c_str(), cf);
        }
        if (cf) std::fclose(cf);
        std::sort(ms.begin(), ms.end());
        if (nC > 0)
            std::printf("cost curves: %d meshes, blob round-trip failures %d, curve bytes mean %.0f, CPU ms per mesh p50 %.0f p90 %.0f max %.0f\n",
                        nC, bad, (double)bytes / nC, ms[ms.size() / 2], ms[(size_t)(0.9 * (ms.size() - 1))], ms.back());
    }
    if (!cfg.frameDist.empty()) {
        std::FILE* ff = std::fopen((outDir + "\\frame_px_" + std::to_string(cfg.shard) + ".tsv").c_str(), "wb");
        if (ff) { for (const Result& R : results) if (!R.framePx.empty()) std::fputs(R.framePx.c_str(), ff); std::fclose(ff); }
    }
    if (cfg.profile > 0) {
        std::FILE* pf = std::fopen((outDir + "\\prof_" + std::to_string(cfg.shard) + ".tsv").c_str(), "wb");
        if (pf) { for (const Result& R : results) if (!R.prof.empty()) std::fprintf(pf, "%s	%s", R.uuid.c_str(), R.prof.c_str()); std::fclose(pf); }
    }

    /* price.py-format curves: the pricer's eps grid (cprice3.cpp) */
    const double eps[] = { 0.00005, 0.0001, 0.0002, 0.0003, 0.0005, 0.00075, 0.001, 0.0015, 0.002, 0.003, 0.004, 0.005,
                           0.0075, 0.01, 0.015, 0.02, 0.03, 0.05, 0.075, 0.1, 0.15, 0.2 };
    const int NE = (int)(sizeof(eps) / sizeof(eps[0]));
    const char* tags[6] = { "LLg", "LYg", "AGg", "LLc", "LYc", "AGc" };
    for (int tg = 0; tg < 6; ++tg) {
        const int tier = tg % 3;
        const bool colour = tg >= 3;
        std::FILE* f = std::fopen((outDir + "\\curves\\" + tags[tg] + "_" + std::to_string(cfg.shard) + ".csv").c_str(), "wb");
        if (!f) { std::fprintf(stderr, "cannot write curves (mkdir %s\\curves)\n", outDir.c_str()); break; }
        std::fprintf(f, "uuid,nv_in,nt_in,nv,nt,locked,floorV,floorT");
        for (int i = 0; i < NE; ++i) std::fprintf(f, ",V%.5f,T%.5f", eps[i], eps[i]);
        std::fprintf(f, "\n");
        for (const Result& R : results) {
            if (R.status != BUILD_OK || R.levels.empty()) continue;
            const uint32_t V0 = R.levels[0].prefixV, T0 = R.levels[0].indexCount / 3;
            int floorL = 0;
            for (size_t L = 1; L < R.levels.size(); ++L) if (std::isfinite(R.levels[L].dCert[tier])) floorL = (int)L;
            std::fprintf(f, "x/%s.mesh,%u,%u,%u,%u,0,%u,%u", R.uuid.c_str(), R.info.srcVerts, R.srcTris, V0, T0,
                         R.levels[(size_t)floorL].prefixV, R.levels[(size_t)floorL].indexCount / 3);
            for (int i = 0; i < NE; ++i) {
                size_t best = 0;
                for (size_t L = 1; L < R.levels.size(); ++L) {
                    const LevelRec& r = R.levels[L];
                    const double e = colour ? r.epsColor : r.epsRest;
                    if (std::isfinite(r.dCert[tier]) && e <= eps[i] + 1e-12) best = L;   /* eligible in this tier (class + proxy bars, or certified) */
                }
                std::fprintf(f, ",%u,%u", R.levels[best].prefixV, R.levels[best].indexCount / 3);
            }
            std::fprintf(f, "\n");
        }
        std::fclose(f);
    }

    std::sort(perTenK.begin(), perTenK.end());
    auto pct = [&](double q) { return perTenK.empty() ? 0.0 : perTenK[std::min(perTenK.size() - 1, (size_t)(q * (double)(perTenK.size() - 1) + 0.5))]; };
    std::string sum;
    sum += fmt("meshes=%zu built=%d seconds=%.1f threads=%d\n", results.size(), nOK, secs, cfg.threads);
    for (const auto& kv : statusCount) sum += fmt("  status %d: %d\n", kv.first, kv.second);
    sum += fmt("oracle a (level0 == HIGH bitwise): %d fail / %d\n", nFailA, nOK);
    sum += fmt("oracle b (index < prefixV, no repeated corner, view): %d fail / %d\n", nFailB, nOK);
    sum += fmt("oracle c (monotone prefixV, eps, tier, dCert): %d fail / %d\n", nFailC, nOK);
    sum += fmt("levels dropped for flipped faces: %llu levels on %llu meshes (%llu flipped faces)\n",
               (unsigned long long)flipLevels, (unsigned long long)flipMeshes, (unsigned long long)flipFaces);
    sum += fmt("seam pairs: %llu first-half steps; levels cut inside a pair: %llu (must be 0)\n",
               (unsigned long long)pairSteps, (unsigned long long)pairViol);
    sum += fmt("oracle d (2 concurrent rebuilds byte-identical): %d fail / %d run (+ stored-hash check on all)\n", nFailD, nD);
    sum += fmt("oracle e (brute-force deviation <= certified, rest + 3 poses): %d fail / %d run; worst measured/certified rest %.4f posed %.4f; min coverage %.4f\n",
               nFailE, nE, eWorstRest, eWorstPosed, eMinCov);
    sum += fmt("build cost, thread CPU ms per 10k welded verts (meshes >= 1k verts, n=%zu): p50 %.1f p90 %.1f p99 %.1f max %.1f\n",
               perTenK.size(), pct(0.5), pct(0.9), pct(0.99), perTenK.empty() ? 0.0 : perTenK.back());
    {
        double cpuSum = 0.0, vSum = 0.0, srcVSum = 0.0;
        std::vector<double> perMesh;
        for (const Result& R : results) if (R.status == BUILD_OK) { cpuSum += R.cpuMs; vSum += R.info.weldVerts; srcVSum += R.info.srcVerts; perMesh.push_back(R.cpuMs); }
        std::sort(perMesh.begin(), perMesh.end());
        auto pm = [&](double q) { return perMesh.empty() ? 0.0 : perMesh[std::min(perMesh.size() - 1, (size_t)(q * (double)(perMesh.size() - 1) + 0.5))]; };
        sum += fmt("build cost per mesh, thread CPU ms: p50 %.2f p90 %.2f p99 %.2f max %.2f; total %.1f s over %.0f welded (%.0f source) verts = %.2f ms per 1k source verts\n",
                   pm(0.5), pm(0.9), pm(0.99), perMesh.empty() ? 0.0 : perMesh.back(), cpuSum / 1000.0, vSum, srcVSum,
                   srcVSum > 0 ? cpuSum / (srcVSum / 1000.0) : 0.0);
    }
    sum += certCtrlOut;
    if (!certCtrlOut.empty()) sum += fmt("R1b positive controls: %s\n", certCtrlPass ? "PASS" : "FAIL");
#ifdef LADDER_HAVE_RASTER
    {
        int nC = 0, nCfail = 0, cmp = 0, mism = 0;
        double worst = 0.0, eMs = 0.0, gMs = 0.0;
        std::FILE* cf = nullptr;
        for (const Result& R : results) {
            if (!R.cert.run) continue;
            if (!cf) cf = std::fopen((outDir + "\\cert_rows_" + std::to_string(cfg.shard) + ".tsv").c_str(), "wb");
            if (cf) std::fputs(R.cert.rows.c_str(), cf);
            eMs += R.cert.ms;
            if (R.cert.compared == 0) continue;
            ++nC; nCfail += !R.cert.pass; cmp += R.cert.compared; mism += R.cert.mismatched;
            worst = std::max(worst, R.cert.worstRel); gMs += R.cert.gateMs;
        }
        if (cf) std::fclose(cf);
        if (nC > 0)
            sum += fmt("R1b (engine d_cert == gate certLadder within 5 %%): %d/%d assets pass; %d/%d level-thresholds mismatched; worst rel %.4f; engine cert %.0f ms total (%.0f ms/asset), gate %.0f ms\n",
                       nC - nCfail, nC, mism, cmp, worst, eMs, eMs / nC, gMs);
    }
#endif
    std::fputs(sum.c_str(), stdout);
    std::FILE* sf = std::fopen((outDir + "\\summary_" + std::to_string(cfg.shard) + ".txt").c_str(), "wb");
    if (sf) { std::fputs(sum.c_str(), sf); std::fclose(sf); }
    return (nFailA + nFailB + nFailC + nFailD + nFailE) == 0 && pairViol == 0 ? 0 : 1;
}
