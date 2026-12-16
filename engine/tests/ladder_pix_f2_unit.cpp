/* ladder_pix_f2_unit.cpp -- [F2, lane-OP 10-18, FF review F2] the pixel screen's big-triangle work is charged and bounded.
 * One standalone service (ladder_gpu::create_standalone, device index as ladder-gpu-selftest). Synthetic grids: a 1 m patch of
 * small triangles + the vertices of N thin diagonal triangle pairs over a 10 m diagonal (both windings: one is a front face in
 * every view). Tiny area, a tile-sized bbox: the big passes scan all of it.
 *   S1 exact  N = 8 pairs in levels L5..L8 only (HIGH, L1..L4 = the patch), slice cap 1,024 units: the F2 planner and the
 *             pre-F2 planner (test_set_f2_mode 1) give IDENTICAL rows (tiles are independent: slicing never changes a row).
 *   S2 bound  the same two jobs: under F2 no slice's big work exceeds max(items, its forced part) (overBudget 0); NEG: the pre-F2
 *             planner exceeds it (overBudget > 0). big_census agrees with the job's forced part.
 *   S3 route  N = 2,000 pairs in HIGH: the forced part is over the bound, start() returns null (routed_big + 1, big_census routed).
 *             Never submitted under the pre-F2 planner: that dispatch is the stall / TDR this guards.
 * usage: ladder-pix-f2-unit [devIndex]; exit 0 = PASS. */
#include "ladder_gpu.h"
#include "ladder_pixgpu.h"
#include "ladder_hyb.h"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <string>
#include <vector>

namespace lg = ladder_gpu;
namespace lp = ladder_pixgpu;

namespace {
int g_fail = 0;
void check(bool ok, const char* what) {
    std::printf("[F2-UNIT] %s: %s\n", ok ? "ok  " : "FAIL", what);
    if (!ok) ++g_fail;
}

struct Syn {
    std::vector<float> pos, nrm, uv;
    std::vector<int32_t> patch, thin;
    int32_t v(float x, float y, float z) {
        pos.insert(pos.end(), { x, y, z }); nrm.insert(nrm.end(), { 0.f, 0.f, 1.f }); uv.insert(uv.end(), { 0.f, 0.f });
        return (int32_t)(pos.size() / 3 - 1);
    }
    explicit Syn(int nThin) {
        const int n = 16;   /* a 1 m patch in the x = 0 plane, 16 x 16 quads: every bbox a few samples at band 0 */
        std::vector<int32_t> id((size_t)(n + 1) * (n + 1));
        for (int j = 0; j <= n; ++j) for (int i = 0; i <= n; ++i) id[(size_t)j * (n + 1) + i] = v(0.f, (float)i / n, (float)j / n);
        for (int j = 0; j < n; ++j) for (int i = 0; i < n; ++i) {
            const int32_t a = id[(size_t)j * (n + 1) + i], b = a + 1, c = a + (n + 1), d = c + 1;
            patch.insert(patch.end(), { a, b, d, a, d, c, a, d, b, a, c, d });   /* both sides */
        }
        for (int k = 0; k < nThin; ++k) {
            const float o = 0.01f * (float)k;
            const int32_t A = v(0.f, o, 0.f), B = v(10.f, 10.f + o, 10.f), C = v(10.003f, 9.997f + o, 10.f);
            thin.insert(thin.end(), { A, B, C, A, C, B });
        }
    }
};

/* HIGH + 8 levels; levels in [hostileFrom, 8) also carry the thin pairs (hostileFrom = 0: HIGH too) */
struct Lv { std::vector<int32_t> t[1 + 8]; };
void grid(const Syn& s, int hostileFrom, Lv& L, ladder_hyb::Grid& g) {
    for (int a = 0; a <= 8; ++a) {
        L.t[a] = s.patch;
        if (a >= hostileFrom && hostileFrom >= 0) L.t[a].insert(L.t[a].end(), s.thin.begin(), s.thin.end());
    }
    g = ladder_hyb::Grid{};
    g.key = 0xF2F2F2F2ull; g.mx = 1.0;
    g.pos = s.pos.data(); g.nrm = s.nrm.data(); g.uv = s.uv.data(); g.nVerts = (uint32_t)(s.pos.size() / 3);
    g.srcTri = L.t[0].data(); g.nSrcTri = (uint32_t)(L.t[0].size() / 3);
    g.nLevels = 8;
    for (int l = 0; l < 8; ++l) { g.lvTri[l] = L.t[l + 1].data(); g.lvNTri[l] = (uint32_t)(L.t[l + 1].size() / 3); }
}

struct Run { bool ok = false; ladder_hyb::MeshRows rows; lp::SliceStats st; };
Run run(lg::Service* s, const ladder_hyb::Grid& g, const double px[ladder_hyb::kBands], int mode) {
    Run r;
    lp::test_set_f2_mode(mode);
    std::shared_ptr<lp::Screen> S = lp::start(s, g, px);
    if (!S) { lp::test_set_f2_mode(0); return r; }
    std::string why;
    r.ok = lp::finish(*S, r.rows, &why);
    lp::slice_stats(*S, &r.st);
    lp::test_set_f2_mode(0);
    if (!r.ok) std::printf("[F2-UNIT] finish failed: %s\n", why.c_str());
    std::printf("[F2-UNIT] mode=%s slices=%llu overBudget=%llu sliceBigMax=%llu sliceUnitsMax=%llu forcedBig=%llu bigSum=%llu hostUs=%llu sliceMsMax=%.2f\n",
                mode == 1 ? "pre-F2" : "F2", (unsigned long long)r.st.slices, (unsigned long long)r.st.overBudget,
                (unsigned long long)r.st.sliceBigMax, (unsigned long long)r.st.sliceUnitsMax, (unsigned long long)r.st.forcedBigMax,
                (unsigned long long)r.st.bigSum, (unsigned long long)r.st.hostUs, r.st.sliceMsMax);
    return r;
}
bool sameRows(const ladder_hyb::MeshRows& a, const ladder_hyb::MeshRows& b, int nLevels) {
    if (a.screen != b.screen) return false;
    for (int bd = 0; bd < ladder_hyb::kBands; ++bd)
        for (int l = 0; l < nLevels; ++l) {
            const ladder_hyb::Row &x = a.row[bd][l], &y = b.row[bd][l];
            if (x.have != y.have || x.atlasRef != y.atlasRef || std::memcmp(&x.g, &y.g, sizeof x.g) != 0) return false;
        }
    return true;
}
}  // namespace

int main(int argc, char** argv) {
    const int devIndex = argc > 1 ? std::atoi(argv[1]) : -1;
    std::string why;
    lg::Service* s = lg::create_standalone(nullptr, devIndex, &why);
    if (!s) { std::printf("[F2-UNIT] FAIL create_standalone: %s\n", why.c_str()); return 2; }
    std::printf("[F2-UNIT] device: %s\n", lg::device_name(s));
    double px[ladder_hyb::kBands];
    lp::px_mesh_qd(1.0, px);

    /* S1 / S2 */
    {
        const Syn syn(8);   /* BoxName data run 10-18: 32 pairs = an 81 M forced part, over the bound; 8 pairs = ~20 M */
        Lv L; ladder_hyb::Grid g;
        grid(syn, 5, L, g);
        lp::BigCensus c;
        check(lp::big_census(g, px, &c) && !c.routed && c.bigSum > 0, "S2 census: the thin pairs are counted, under the bound");
        check(c.naiveMismatch == 0, "S2 census: the fast count == the naive per-view count");
        std::printf("[F2-UNIT] S1 census forcedBig=%llu tileBigMax=%llu bigSum=%llu bound=%llu tiles=%llu hostUs=%llu\n",
                    (unsigned long long)c.forcedBigMax, (unsigned long long)c.tileBigMax, (unsigned long long)c.bigSum,
                    (unsigned long long)c.bound, (unsigned long long)c.tiles, (unsigned long long)c.hostUs);
        lg::set_max_slice(s, 1024);
        const Run f2 = run(s, g, px, 0);
        const Run old = run(s, g, px, 1);
        lg::set_max_slice(s, 0);
        check(f2.ok && old.ok, "S1 both jobs ran on the GPU");
        check(f2.ok && old.ok && sameRows(f2.rows, old.rows, g.nLevels), "S1 exact: F2 rows == pre-F2 rows (slicing-invariant)");
        std::printf("[F2-UNIT] S1 slices F2=%llu pre-F2=%llu; sliceMsMax F2=%.2f pre-F2=%.2f (reported: the ramp's own dynamics)\n",
                    (unsigned long long)f2.st.slices, (unsigned long long)old.st.slices, f2.st.sliceMsMax, old.st.sliceMsMax);
        check(f2.ok && f2.st.overBudget == 0, "S2 F2: no slice's big work exceeds max(items, its forced part)");
        check(old.ok && old.st.overBudget > 0, "S2 NEG: the pre-F2 planner exceeds it on the same job");
        check(f2.st.forcedBigMax == c.forcedBigMax && f2.st.bigSum == c.bigSum, "S2 big_census == the job's own counts");
    }
    /* S3 */
    {
        const Syn syn(2000);
        Lv L; ladder_hyb::Grid g;
        grid(syn, 0, L, g);
        lp::BigCensus c;
        check(lp::big_census(g, px, &c) && c.routed && c.forcedBigMax > c.bound, "S3 census: the forced part is over the bound");
        check(c.naiveMismatch == 0, "S3 census: the fast count == the naive per-view count");
        std::printf("[F2-UNIT] S3 census forcedBig=%llu bound=%llu (%.0fx) hostUs=%llu\n", (unsigned long long)c.forcedBigMax,
                    (unsigned long long)c.bound, c.bound ? (double)c.forcedBigMax / (double)c.bound : 0.0, (unsigned long long)c.hostUs);
        const uint64_t r0 = lp::routed_big();
        const std::shared_ptr<lp::Screen> S = lp::start(s, g, px);
        check(!S && lp::routed_big() == r0 + 1, "S3 route: start() returns null (every band to the CPU walk), counted");
    }
    /* S4 rate (Envy bar B1): ms per 1 M counted big samples on THIS GPU = (ms_N - ms_0) / ((bigSum_N - bigSum_0) / 1e6), each the
     * best of 3 jobs (no slice cap; GPU timestamps, else the job's wall), and the bound it implies: the largest power of two whose
     * forced part takes <= 500 ms (25 % of a 2 s TDR window) here. */
    {
        bool wall = false;
        auto best = [&](int nThin, uint64_t* bigSum) {
            const Syn syn(nThin);
            Lv L; ladder_hyb::Grid g;
            grid(syn, 0, L, g);
            double ms = 1e300;
            for (int k = 0; k < 3; ++k) {
                const auto t0 = std::chrono::steady_clock::now();
                std::shared_ptr<lp::Screen> S = lp::start(s, g, px);
                if (!S) return -1.0;
                ladder_hyb::MeshRows rows; std::string w; double m = 0;
                if (!lp::finish(*S, rows, &w, &m)) return -1.0;
                if (!(m > 0)) { m = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count(); wall = true; }
                lp::SliceStats st; lp::slice_stats(*S, &st); *bigSum = st.bigSum;
                ms = std::min(ms, m);
            }
            return ms;
        };
        uint64_t b0 = 0, bN = 0;
        const double m0 = best(0, &b0), mN = best(8, &bN);
        const double r = (m0 >= 0 && mN > m0 && bN > b0) ? (mN - m0) / ((double)(bN - b0) / 1e6) : 0.0;
        uint64_t bound = 0;
        if (r > 0) { const double cap = 500.0 / r * 1e6; bound = 1; while ((double)(bound * 2) <= cap && bound < (1ull << 62)) bound *= 2; }
        std::printf("[F2-UNIT] S4 rate msPer1M=%.5f (%s) ms0=%.2f msN=%.2f bigSum0=%llu bigSumN=%llu -> boundAt500ms=%llu (built with %llu)\n",
                    r, wall ? "wall" : "gpu", m0, mN, (unsigned long long)b0, (unsigned long long)bN, (unsigned long long)bound,
                    (unsigned long long)lp::route_bound());
        check(r > 0, "S4 rate measured (the thin pairs cost GPU time)");
    }
    lg::destroy(s);
    std::printf("[F2-UNIT] %s fails=%d\n", g_fail ? "FAIL" : "PASS", g_fail);
    std::fflush(stdout);
    return g_fail ? 1 : 0;
}
