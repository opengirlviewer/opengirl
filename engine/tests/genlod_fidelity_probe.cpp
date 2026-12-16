/* _genlod_fidelity_probe2.cpp — dC 2026-09-18.
 *
 * A/B of the two operators against yeuph's BINDING bar (topology-preserving + integral-preserving):
 *   OLD = R7.1 grid weld            (decimate_grid_weld_to_frac, mesh_decimate.cpp)
 *   NEW = R7.2 area-aware collapse  (simplify_qem_to_vert_frac, mesh_simplify.cpp)
 *
 * Both are asked for the SAME density (same fraction of input vertices), and both results are
 * measured by the SAME accounting. Three analytic primitives, each with EXACT ground truth, so the
 * probe validates itself before judging anything:
 *
 *   sphere  64x32  R=1        chi = 2   boundary = 0     exact area 4*pi*R^2
 *   torus   64x32  R=1 r=.35  chi = 0   boundary = 0     exact area 4*pi^2*R*r
 *   plane   40x40              chi = 1   boundary = 160   exact area = side^2
 *
 * The plane is the open-surface control: G1 restricts collapses to INTERIOR edges, so the NEW
 * operator should preserve the boundary loop EXACTLY (same count), while the weld has no notion of
 * it at all.
 *
 * BUILD (no cmake, no GPU; both .cpp files pull renderer_types.h + std only):
 *   clang++ -O2 -std=c++17 -I. probe2.cpp mesh_simplify.cpp mesh_decimate.cpp -o probe2.exe
 */
#include "mesh_decimate.h"
#include "mesh_simplify.h"
#include "renderer_types.h"

#include <cmath>
#include <cstdio>
#include <cstdint>
#include <map>
#include <set>
#include <utility>
#include <vector>
#include <algorithm>
#include <chrono>

static const double PI = 3.14159265358979323846;

struct Mesh { std::vector<SkinnedPBRVertex> v; std::vector<uint16_t> idx; };

static SkinnedPBRVertex mk(double x, double y, double z) {
    SkinnedPBRVertex p{};
    p.pos[0] = (float)x; p.pos[1] = (float)y; p.pos[2] = (float)z;
    p.jointIndices[0] = 0; p.jointWeights[0] = 1.0f;
    return p;
}

/* ---------------- primitives ---------------- */

static Mesh makeSphere(int slices, int stacks, double R) {
    Mesh m;
    m.v.push_back(mk(0, R, 0));
    for (int i = 1; i < stacks; ++i) {
        double phi = PI * i / stacks, y = R * std::cos(phi), r = R * std::sin(phi);
        for (int j = 0; j < slices; ++j) {
            double th = 2.0 * PI * j / slices;
            m.v.push_back(mk(r * std::cos(th), y, r * std::sin(th)));
        }
    }
    int south = (int)m.v.size(); m.v.push_back(mk(0, -R, 0));
    auto ring = [&](int i) { return 1 + (i - 1) * slices; };
    for (int j = 0; j < slices; ++j) {
        int a = 0, b = ring(1) + j, c = ring(1) + (j + 1) % slices;
        m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)c, (uint16_t)b });
    }
    for (int i = 1; i < stacks - 1; ++i)
        for (int j = 0; j < slices; ++j) {
            int a = ring(i) + j, b = ring(i) + (j + 1) % slices;
            int c = ring(i + 1) + j, d = ring(i + 1) + (j + 1) % slices;
            m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)c, (uint16_t)b });
            m.idx.insert(m.idx.end(), { (uint16_t)b, (uint16_t)c, (uint16_t)d });
        }
    for (int j = 0; j < slices; ++j) {
        int a = south, b = ring(stacks - 1) + j, c = ring(stacks - 1) + (j + 1) % slices;
        m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)b, (uint16_t)c });
    }
    return m;
}

static Mesh makeTorus(int nu, int nv, double R, double r) {
    Mesh m;
    for (int i = 0; i < nu; ++i) {
        double u = 2.0 * PI * i / nu;
        for (int j = 0; j < nv; ++j) {
            double v = 2.0 * PI * j / nv, rr = R + r * std::cos(v);
            m.v.push_back(mk(rr * std::cos(u), r * std::sin(v), rr * std::sin(u)));
        }
    }
    auto id = [&](int i, int j) { return (i % nu) * nv + (j % nv); };
    for (int i = 0; i < nu; ++i)
        for (int j = 0; j < nv; ++j) {
            int a = id(i, j), b = id(i + 1, j), c = id(i + 1, j + 1), d = id(i, j + 1);
            m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)b, (uint16_t)c });
            m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)c, (uint16_t)d });
        }
    return m;
}

/* Open surface: an s x s plane patch. chi = 1, boundary edges = 4s, exact area = side^2. */
static Mesh makePlane(int s, double side) {
    Mesh m;
    for (int i = 0; i <= s; ++i)
        for (int j = 0; j <= s; ++j)
            m.v.push_back(mk(side * (j / (double)s - 0.5), 0.0, side * (i / (double)s - 0.5)));
    auto id = [&](int i, int j) { return i * (s + 1) + j; };
    for (int i = 0; i < s; ++i)
        for (int j = 0; j < s; ++j) {
            int a = id(i, j), b = id(i, j + 1), c = id(i + 1, j + 1), d = id(i + 1, j);
            m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)b, (uint16_t)c });
            m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)c, (uint16_t)d });
        }
    return m;
}

/* ---------------- accounting ---------------- */

struct Stats {
    size_t V = 0, Vref = 0, E = 0, F = 0;
    size_t boundary = 0, nonManifold = 0, degenerate = 0;
    double area = 0.0, chi = 0.0;
};

static Stats analyze(const Mesh& m) {
    Stats s;
    s.V = m.v.size();
    std::map<std::pair<uint32_t, uint32_t>, int> edges;
    std::set<uint32_t> used;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        uint32_t a = m.idx[t], b = m.idx[t + 1], c = m.idx[t + 2];
        if (a == b || b == c || a == c) { ++s.degenerate; continue; }
        used.insert(a); used.insert(b); used.insert(c);
        auto add = [&](uint32_t x, uint32_t y) { if (x > y) std::swap(x, y); edges[{x, y}]++; };
        add(a, b); add(b, c); add(a, c);
        const SkinnedPBRVertex& A = m.v[a]; const SkinnedPBRVertex& B = m.v[b]; const SkinnedPBRVertex& C = m.v[c];
        double ux = B.pos[0] - A.pos[0], uy = B.pos[1] - A.pos[1], uz = B.pos[2] - A.pos[2];
        double vx = C.pos[0] - A.pos[0], vy = C.pos[1] - A.pos[1], vz = C.pos[2] - A.pos[2];
        double cx = uy * vz - uz * vy, cy = uz * vx - ux * vz, cz = ux * vy - uy * vx;
        s.area += 0.5 * std::sqrt(cx * cx + cy * cy + cz * cz);
    }
    s.F = m.idx.size() / 3 - s.degenerate;
    s.E = edges.size();
    s.Vref = used.size();
    for (const auto& kv : edges) {
        if (kv.second == 1) ++s.boundary;
        else if (kv.second > 2) ++s.nonManifold;
    }
    s.chi = (double)s.Vref - (double)s.E + (double)s.F;
    return s;
}

static int g_harnessFail = 0;
static int g_topoFails = 0, g_intFails = 0, g_rows = 0;

static void verdict(const char* op, const char* name, double frac, const Stats& a, const Stats& b) {
    if (b.Vref < 3) { std::printf("  %-4s %-7s frac=%.2f  REFUSED/NO-OP\n", op, name, frac); return; }
    ++g_rows;
    const double vRatio = (double)b.Vref / (double)a.Vref;
    const double fRatio = (double)b.F / (double)a.F;
    const double areaRatio = b.area / a.area;
    const bool topoOK = (std::fabs(b.chi - a.chi) < 1e-6) && b.boundary == a.boundary && b.nonManifold == 0;
    const bool integralOK = std::fabs(areaRatio - 1.0) <= 0.01;
    if (!topoOK) ++g_topoFails;
    if (!integralOK) ++g_intFails;
    std::printf("  %-4s %-7s frac=%.2f | V %zu->%zu (%5.1f%%) F %zu->%zu (%5.1f%%) | "
                "AREA %7.4f (%+7.2f%%) | chi %.0f->%.0f | bnd %zu->%zu | nm %zu | "
                "TOPO %-4s | INTEGRAL %s\n",
                op, name, frac, a.Vref, b.Vref, 100.0 * vRatio, a.F, b.F, 100.0 * fRatio,
                areaRatio, 100.0 * (areaRatio - 1.0), a.chi, b.chi, a.boundary, b.boundary, b.nonManifold,
                topoOK ? "OK" : "FAIL", integralOK ? "OK" : "FAIL");
}

int main(void) {
    std::printf("=== R7.1 weld vs R7.2 area-aware collapse — topology + integral bar ===\n");
    std::printf("bar: chi unchanged, boundary-edge count unchanged, no non-manifold, area within 1%%\n\n");

    Mesh sphere = makeSphere(64, 32, 1.0);
    Mesh torus  = makeTorus(64, 32, 1.0, 0.35);
    Mesh plane  = makePlane(40, 2.0);
    /* Thin-tube stress: r=0.05 against R=1 is a 1:20 aspect. This is the case the weld's "finger
     * spike" guard was invented for -- a cell wider than the tube collapses the cross-section to
     * one representative and smears the feature. The new operator must hold chi AND area here. */
    Mesh thin   = makeTorus(96, 24, 1.0, 0.05);
    /* COARSE primitive, added 2026-09-18 because its absence hid a real defect. A 32x16 sphere is
     * the same shape at 1/4 the linear resolution, where vertex valences are low and the 1-ring is
     * small. The R7.2 operator produced a non-manifold edge and chi 2->3 here (collapse #312) while
     * passing every finer case -- the failure was STALE CACHED LEGALITY, not an arithmetic error, so
     * only a coarse case could expose it. Keep this in the gate. */
    Mesh coarse = makeSphere(32, 16, 1.0);

    struct Prim { const char* name; const Mesh* m; double chi; size_t bnd; double area; };
    const Prim prims[] = {
        { "sphere", &sphere, 2.0, 0,   4.0 * PI },
        { "torus",  &torus,  0.0, 0,   4.0 * PI * PI * 1.0 * 0.35 },
        { "plane",  &plane,  1.0, 160, 4.0 },
        { "thin",   &thin,   0.0, 0,   4.0 * PI * PI * 1.0 * 0.05 },
        { "coarse", &coarse, 2.0, 0,   12.4657 },
    };

    for (const Prim& p : prims) {
        Stats a = analyze(*p.m);
        const bool ok = std::fabs(a.chi - p.chi) < 1e-6 && a.boundary == p.bnd && a.nonManifold == 0;
        std::printf("SOURCE %-7s V=%zu F=%zu chi=%.0f (expect %.0f) boundary=%zu (expect %zu) area=%.4f (expect %.4f)  %s\n",
                    p.name, a.Vref, a.F, a.chi, p.chi, a.boundary, p.bnd, a.area, p.area,
                    ok ? "[self-check OK]" : "[SELF-CHECK FAILED]");
        if (!ok) g_harnessFail = 1;
    }
    if (g_harnessFail) { std::printf("\nPROBE INVALID: source accounting wrong, refusing to judge.\n"); return 2; }
    std::printf("\n");

    const double fracs[] = { 0.32, 0.08, 0.02 };
    for (const Prim& p : prims) {
        std::printf("---- %s ----\n", p.name);
        Stats a = analyze(*p.m);
        for (double f : fracs) {
            std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> ors, orc;
            const auto t0 = std::chrono::steady_clock::now();
            const uint32_t nOld = decimate_grid_weld_to_frac(p.m->v, p.m->idx, nullptr, nullptr, 0, (float)f, ov, oi, ors, orc);
            const auto t1 = std::chrono::steady_clock::now();
            const double msOld = std::chrono::duration<double, std::milli>(t1 - t0).count();
            if (nOld >= 3) {
                Mesh out; out.v.swap(ov); out.idx.swap(oi);
                verdict("OLD", p.name, f, a, analyze(out));
            } else {
                verdict("OLD", p.name, f, a, Stats());
            }
            std::printf("       OLD time: %.2f ms\n", msOld);
            ov.clear(); oi.clear(); ors.clear(); orc.clear();
            const auto t2 = std::chrono::steady_clock::now();
            const uint32_t nNew = simplify_qem_to_vert_frac(p.m->v, p.m->idx, nullptr, nullptr, 0, (float)f, ov, oi, ors, orc);
            const auto t3 = std::chrono::steady_clock::now();
            const double msNew = std::chrono::duration<double, std::milli>(t3 - t2).count();
            if (nNew >= 3) {
                Mesh out; out.v.swap(ov); out.idx.swap(oi);
                const SimplifyStats st = simplify_last_stats();
                verdict("NEW", p.name, f, a, analyze(out));
                std::printf("       NEW time: %.2f ms (%.1f us per collapse) | stats: collapses=%llu rejLink=%llu rejFlip=%llu rejArea=%llu rejGlobalArea=%llu rejSpike=%llu target=%llu hit=%d areaIn=%.4f areaOut=%.4f\n",
                            msNew,
                            st.collapsesAccepted ? 1000.0 * msNew / (double)st.collapsesAccepted : 0.0,
                            (unsigned long long)st.collapsesAccepted, (unsigned long long)st.rejectedLink,
                            (unsigned long long)st.rejectedFlip, (unsigned long long)st.rejectedArea,
                            (unsigned long long)st.rejectedGlobalArea, (unsigned long long)st.rejectedSpike,
                            (unsigned long long)st.targetTris, (int)st.stoppedOnTarget,
                            st.areaIn, st.areaOut);
            } else {
                verdict("NEW", p.name, f, a, Stats());
                std::printf("       NEW time: %.2f ms (refused)\n", msNew);
            }
        }
        std::printf("\n");
    }

    std::printf("TOTALS over %d comparable rows: TOPOLOGY fails=%d  INTEGRAL fails=%d\n",
                g_rows, g_topoFails, g_intFails);
    std::printf("PROBE VALID (every source passed its own self-check)\n");
    return 0;
}
