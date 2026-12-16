/* qdop_cancel_unit.cpp -- (b1) ON1 review A2: the operator's cancel poll (qd_operator::build_ladder's `cancel`). [lane-OP 2026-10-17]
 *
 * One synthetic fixture (a 40 x 40 height-field grid, 3,200 tris, no skin), the HYB3 grid (ladder_hyb::kGridFrac, kHybMx):
 *   EQ    nullptr vs a never-true predicate: same levels (tris, floor, level_content_hash per level), same Stats, cancelled 0;
 *         the predicate is called exactly pops / 256 times (the stride).
 *   NEG   a predicate true from its N-th call on (N = 2): cancelled 1, pops == 256 * N (it stops AT the poll that saw true, so
 *         within 256 pops of the cancel), fewer pops than the full run, and NO trailing floor snapshots (a level never reached
 *         stays empty). Without the poll this reads cancelled 0 and FAILS.
 * Exit 0 = all PASS. Build: the qdop-cancel-unit target (engine/CMakeLists.txt). */
#include "qd_operator.h"
#include "ladder_hyb.h"
#include "mesh_ladder.h"

#include <cmath>
#include <cstdio>
#include <vector>

namespace {

int g_fail = 0;
void check(bool ok, const char* what) {
    std::printf("%s %s\n", ok ? "PASS" : "FAIL", what);
    if (!ok) ++g_fail;
}

long g_calls = 0, g_trueAt = 0;   /* g_trueAt 0 = never true */
bool countingCancel() { ++g_calls; return g_trueAt > 0 && g_calls >= g_trueAt; }

struct Fixture {
    std::vector<float> pos, nrm, uv;
    std::vector<int> tri, tface;
    qd_operator::Mesh m;
    Fixture() {
        const int N = 40;
        for (int j = 0; j <= N; ++j)
            for (int i = 0; i <= N; ++i) {
                const double x = (double)i / N, y = (double)j / N;
                const double z = 0.08 * std::sin(7.0 * x) * std::cos(5.0 * y);
                const double dx = 0.56 * std::cos(7.0 * x) * std::cos(5.0 * y), dy = -0.40 * std::sin(7.0 * x) * std::sin(5.0 * y);
                const double l = std::sqrt(dx * dx + dy * dy + 1.0);
                pos.insert(pos.end(), { (float)x, (float)y, (float)z });
                nrm.insert(nrm.end(), { (float)(-dx / l), (float)(-dy / l), (float)(1.0 / l) });
                uv.insert(uv.end(), { (float)x, (float)y });
            }
        for (int j = 0; j < N; ++j)
            for (int i = 0; i < N; ++i) {
                const int a = j * (N + 1) + i, b = a + 1, c = a + N + 1, d = c + 1;
                tri.insert(tri.end(), { a, b, d, a, d, c });
                tface.insert(tface.end(), { 0, 0 });
            }
        m.pos = pos.data(); m.nrm = nrm.data(); m.uv = uv.data();
        m.nWedges = (N + 1) * (N + 1); m.skin = false;
        m.tri = tri.data(); m.tface = tface.data(); m.nTris = (int)tface.size();
    }
};

bool sameLevels(const std::vector<qd_operator::Level>& a, const std::vector<qd_operator::Level>& b) {
    if (a.size() != b.size()) return false;
    for (size_t g = 0; g < a.size(); ++g)
        if (a[g].tris != b[g].tris || a[g].floor != b[g].floor ||
            qd_operator::level_content_hash(a[g]) != qd_operator::level_content_hash(b[g])) return false;
    return true;
}

bool sameStats(const qd_operator::Stats& a, const qd_operator::Stats& b) {
    return a.W == b.W && a.NW == b.NW && a.nt0 == b.nt0 && a.mani == b.mani && a.slide == b.slide && a.lock == b.lock &&
           a.collapses == b.collapses && a.pops == b.pops && a.invalid == b.invalid && a.blocked == b.blocked &&
           a.dirtyPops == b.dirtyPops && a.cancelled == b.cancelled;
}

}  // namespace

int main() {
    const Fixture F;
    const double mx = ladder::kHybMx;

    std::vector<qd_operator::Level> L0, L1, L2;
    qd_operator::Stats s0, s1, s2;
    qd_operator::build_ladder(F.m, mx, ladder_hyb::kGridFrac, ladder_hyb::kGridLevels, L0, qd_operator::Params(), &s0);
    g_calls = 0; g_trueAt = 0;
    qd_operator::build_ladder(F.m, mx, ladder_hyb::kGridFrac, ladder_hyb::kGridLevels, L1, qd_operator::Params(), &s1, &countingCancel);
    const long neverCalls = g_calls;
    std::printf("fixture tris=%d wedges=%d  full: pops=%d collapses=%d levels=%zu  never-true polls=%ld\n",
                F.m.nTris, F.m.nWedges, s0.pops, s0.collapses, L0.size(), neverCalls);
    check(s0.cancelled == 0 && (int)L0.size() == ladder_hyb::kGridLevels, "EQ  the uncancelled run emits every grid level");
    check(sameLevels(L0, L1), "EQ  nullptr == never-true: tris / floor / level_content_hash per level");
    check(sameStats(s0, s1), "EQ  nullptr == never-true: Stats");
    check(neverCalls == s0.pops / 256, "EQ  the predicate is polled exactly pops / 256 times");

    const long N = 2;
    check(s0.pops > 256 * N, "NEG the fixture runs past the cancel point (else the NEG proves nothing)");
    g_calls = 0; g_trueAt = N;
    qd_operator::build_ladder(F.m, mx, ladder_hyb::kGridFrac, ladder_hyb::kGridLevels, L2, qd_operator::Params(), &s2, &countingCancel);
    int floors = 0, empty = 0;
    for (const qd_operator::Level& lv : L2) { floors += lv.floor ? 1 : 0; empty += lv.idx.empty() ? 1 : 0; }
    std::printf("cancel-after-%ld: cancelled=%d pops=%d polls=%ld floors=%d unreached=%d\n", N, s2.cancelled, s2.pops, g_calls, floors, empty);
    check(s2.cancelled == 1, "NEG a true predicate sets Stats::cancelled");
    check(s2.pops == 256 * N && g_calls == N, "NEG it stops at the poll that saw true (within 256 pops)");
    check(s2.pops < s0.pops, "NEG the cancelled run is cut short");
    check(floors == 0 && empty > 0, "NEG no trailing floor snapshots (unreached levels stay empty)");

    std::printf("QDOP-CANCEL %s\n", g_fail == 0 ? "PASS" : "FAIL");
    return g_fail == 0 ? 0 : 1;
}
