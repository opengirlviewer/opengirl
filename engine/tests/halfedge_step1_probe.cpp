/* _r72/he_probe.cpp - R7.3 step 1 validation: does the half-edge structure reproduce the face-set
 * accounting EXACTLY, and does its one-ring walk produce the same neighbour SETS?
 *
 * This changes no decimation behaviour. It exists because the design's step 2 ("port the predicate with no
 * behaviour change") is worthless if the representation underneath it is wrong, and because this project
 * has repeatedly been burned by validating on the wrong thing.
 */
#include "mesh_halfedge.h"
#include "renderer_types.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdint>
#include <map>
#include <set>
#include <string>
#include <utility>
#include <vector>

static const double PI = 3.14159265358979323846;
struct Mesh { std::vector<SkinnedPBRVertex> v; std::vector<uint16_t> idx; };

static SkinnedPBRVertex mk(double x, double y, double z) {
    SkinnedPBRVertex p{};
    p.pos[0] = (float)x; p.pos[1] = (float)y; p.pos[2] = (float)z;
    p.jointIndices[0] = 0; p.jointWeights[0] = 1.0f;
    return p;
}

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
    /* CAP WINDING: must OPPOSE the first belt triangle across the shared (r1_j, r1_{j+1}) edge.
     * The belt triangle (a,c,b) = (r1_j, r2_j, r1_{j+1}) traverses that edge as (r1_{j+1} -> r1_j),
     * so the cap must traverse it as (r1_j -> r1_{j+1}) — hence (0, b, c), not (0, c, b).
     * Getting this wrong makes the mesh INCONSISTENTLY WOUND, which a half-edge structure cannot
     * represent: the two same-direction half-edges get twinned and every ring walk then traverses the
     * wrong fan (a 5-vertex ring walked 129 vertices). */
    for (int j = 0; j < slices; ++j) {
        int a = 0, b = ring(1) + j, c = ring(1) + (j + 1) % slices;
        m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)b, (uint16_t)c });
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
        m.idx.insert(m.idx.end(), { (uint16_t)a, (uint16_t)c, (uint16_t)b });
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

/* INDEPENDENT face-set accounting - deliberately NOT derived from the half-edge structure. */
struct FS { size_t V = 0, E = 0, F = 0, boundary = 0, nonManifold = 0; double chi = 0; };
static FS facesetCounts(const Mesh& m) {
    FS s;
    std::map<std::pair<uint32_t, uint32_t>, int> edges;
    std::set<uint32_t> used;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        uint32_t a = m.idx[t], b = m.idx[t + 1], c = m.idx[t + 2];
        if (a == b || b == c || a == c) continue;
        used.insert(a); used.insert(b); used.insert(c);
        auto add = [&](uint32_t x, uint32_t y) { if (x > y) std::swap(x, y); edges[{x, y}]++; };
        add(a, b); add(b, c); add(a, c);
    }
    s.V = used.size(); s.F = m.idx.size() / 3; s.E = edges.size();
    for (const auto& kv : edges) { if (kv.second == 1) ++s.boundary; else if (kv.second > 2) ++s.nonManifold; }
    s.chi = (double)s.V - (double)s.E + (double)s.F;
    return s;
}

/* face-set neighbour set for one vertex, for comparison against the half-edge one-ring walk */
static std::set<int32_t> facesetNeighbours(const Mesh& m, int32_t u) {
    std::set<int32_t> n;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        const int32_t a = m.idx[t], b = m.idx[t + 1], c = m.idx[t + 2];
        if (a == u) { n.insert(b); n.insert(c); }
        else if (b == u) { n.insert(a); n.insert(c); }
        else if (c == u) { n.insert(a); n.insert(b); }
    }
    return n;
}

static int g_fail = 0;

static void check(const char* name, const Mesh& m) {
    const FS fs = facesetCounts(m);
    HalfEdgeMesh h;
    std::string why;
    if (!h.build(m.v.data(), (uint32_t)m.v.size(), m.idx.data(), (uint32_t)m.idx.size(), &why)) {
        std::printf("%-8s BUILD FAILED: %s\n", name, why.c_str()); ++g_fail; return;
    }
    if (!h.validate(&why)) { std::printf("%-8s STRUCTURE INVALID: %s\n", name, why.c_str()); ++g_fail; return; }

    size_t V = 0, E = 0, F = 0, bnd = 0, nm = 0;
    h.counts(V, E, F, bnd, nm);
    const double chi = (double)V - (double)E + (double)F;

    /* NEIGHBOUR-SET EQUALITY: walk every vertex's one-ring through the half-edge structure and compare the
     * resulting SET against the face-set set. This is the check that matters for the next step, because
     * every future legality predicate is built on this walk. */
    size_t ringChecked = 0; size_t ringMismatch = 0; size_t ringRefused = 0;
    int shown = 0;
    for (int32_t u = 0; u < (int32_t)m.v.size(); ++u) {
        std::set<int32_t> want = facesetNeighbours(m, u);
        if (want.empty()) continue;
        std::set<int32_t> got;
        const bool ok = h.forEachNeighbour(u, [&](int32_t w) { got.insert(w); });
        ++ringChecked;
        if (!ok) { ++ringRefused; continue; }   /* OPEN FAN: the walk refuses by contract, not a bug */
        if (got != want) { ++ringMismatch; }
        if (shown < 3 && got != want) {
            ++shown;
            std::set<int32_t> missing, extra;
            std::set_difference(want.begin(), want.end(), got.begin(), got.end(),
                                std::inserter(missing, missing.begin()));
            std::set_difference(got.begin(), got.end(), want.begin(), want.end(),
                                std::inserter(extra, extra.begin()));
            std::printf("         ring-mismatch u=%d want=%zu got=%zu missing=%zu extra=%zu\n",
                        u, want.size(), got.size(), missing.size(), extra.size());
            std::printf("           want:"); for (int32_t x : want) std::printf(" %d", x);
            std::printf("\n           got :"); for (int32_t x : got) std::printf(" %d", x);
            std::printf("\n");
        }
    }

    const bool eq = (V == fs.V && E == fs.E && F == fs.F && bnd == fs.boundary && nm == fs.nonManifold);
    std::printf("%-8s V %zu/%zu E %zu/%zu F %zu/%zu bnd %zu/%zu nm %zu/%zu chi %.0f/%.0f | rings %zu checked: %zu WRONG, %zu refused(open fan) | wind %lld | %s\n",
                name, V, fs.V, E, fs.E, F, fs.F, bnd, fs.boundary, nm, fs.nonManifold, chi, fs.chi,
                ringChecked, ringMismatch, ringRefused, (long long)h.inconsistentWinding,
                (eq && ringMismatch == 0) ? "OK" : "*** MISMATCH ***");
    if (h.inconsistentWinding)
        std::printf("         *** INCONSISTENT WINDING: %lld directed edges duplicated. A half-edge structure\n"
                    "             cannot represent this mesh; it must be oriented first. ***\n",
                    (long long)h.inconsistentWinding);
    if (ringRefused)
        std::printf("         (refused = boundary vertices: the closed-fan walk declines by CONTRACT rather\n"
                    "          than returning a wrong neighbour set. Open-fan traversal is the known next fix.)\n");
    if (!eq || ringMismatch) ++g_fail;
    if (nm) std::printf("         (note: %zu non-manifold edges present in the SOURCE; untwinned by design)\n", nm);
    if (h.pinchedBoundaryVerts) std::printf("         (note: %lld pinched boundary vertices)\n", (long long)h.pinchedBoundaryVerts);
}

/* ---- R7.3 step 2: collapse edges and check the RESULT against an independently derived face list ----
 * After every collapse: (a) the structure must still validate, and (b) the counts re-derived from the
 * DCEL's LIVE faces must equal the DCEL's own counts. (b) is the real test -- it rebuilds an independent
 * face-set from the surviving half-edges, so a mis-wired collapse cannot hide behind consistent counters. */
static void collapseTest(const char* name, const Mesh& m) {
    HalfEdgeMesh h;
    std::string why;
    if (!h.build(m.v.data(), (uint32_t)m.v.size(), m.idx.data(), (uint32_t)m.idx.size(), &why)) {
        std::printf("%-8s COLLAPSE: build failed: %s\n", name, why.c_str()); ++g_fail; return;
    }
    size_t V0 = 0, E0 = 0, F0 = 0, B0 = 0, N0 = 0;
    h.counts(V0, E0, F0, B0, N0);
    const double chi0 = (double)V0 - (double)E0 + (double)F0;
    int done = 0, bad = 0;
    const int kTarget = 150;
    for (int iter = 0; iter < kTarget; ++iter) {
        int32_t pu = -1, pv = -1;
        for (int32_t u = 0; u < h.nverts && pu < 0; ++u) {
            h.forEachNeighbour(u, [&](int32_t w) { if (pu < 0 && h.linkOK(u, w)) { pu = u; pv = w; } });
        }
        if (pu < 0) break;
        if (!h.collapseEdge(pu, pv)) { std::printf("%-8s COLLAPSE FAILED at iter %d on edge (%d,%d)\n", name, iter, pu, pv); ++bad; break; }
        ++done;
        if (!h.validate(&why)) { std::printf("%-8s STRUCTURE INVALID after collapse %d: %s\n", name, done, why.c_str()); ++bad; break; }

        /* independent face list from the DCEL's live faces */
        Mesh re; re.v = m.v;
        for (int32_t f = 0; f < h.nfaces; ++f) {
            if (h.fhe[f] < 0) continue;
            const int32_t a = h.fhe[f], b = h.he[a].next, c = h.he[b].next;
            re.idx.push_back((uint16_t)h.he[a].vert);
            re.idx.push_back((uint16_t)h.he[b].vert);
            re.idx.push_back((uint16_t)h.he[c].vert);
        }
        const FS fs = facesetCounts(re);
        size_t V = 0, E = 0, F = 0, B = 0, N = 0;
        h.counts(V, E, F, B, N);
        const double chi = (double)V - (double)E + (double)F;
        if (V != fs.V || E != fs.E || F != fs.F || B != fs.boundary || N != fs.nonManifold) {
            std::printf("%-8s MISMATCH after collapse %d: dcel V%zu E%zu F%zu b%zu nm%zu | derived V%zu E%zu F%zu b%zu nm%zu\n",
                        name, done, V, E, F, B, N, fs.V, fs.E, fs.F, fs.boundary, fs.nonManifold);
            ++bad; break;
        }
        if (std::fabs(chi - chi0) > 1e-9) {
            std::printf("%-8s CHI CHANGED after collapse %d: %.0f -> %.0f\n", name, done, chi0, chi);
            ++bad; break;
        }
    }
    size_t V = 0, E = 0, F = 0, B = 0, N = 0;
    h.counts(V, E, F, B, N);
    std::printf("%-8s COLLAPSE: %d edges collapsed | V %zu->%zu F %zu->%zu E %zu->%zu bnd %zu->%zu | chi %.0f->%.0f | %s\n",
                name, done, V0, V, F0, F, E0, E, B0, B, chi0, (double)V - (double)E + (double)F,
                bad ? "*** FAIL ***" : "OK (matches the independently derived face list at every step)");
    if (bad) ++g_fail;
}

int main(void) {
    std::printf("=== R7.3 step 1: half-edge structure vs the independent face-set accounting ===\n");
    std::printf("(counts are halfedge/faceset; both must match, and every one-ring walk must match as a SET)\n\n");
    check("sphere", makeSphere(64, 32, 1.0));
    check("coarse", makeSphere(32, 16, 1.0));
    check("torus",  makeTorus(64, 32, 1.0, 0.35));
    check("thin",   makeTorus(96, 24, 1.0, 0.05));
    check("plane",  makePlane(40, 2.0));
    std::printf("\n=== R7.3 step 2: half-edge EDGE COLLAPSE (validated against an independently derived face list) ===\n");
    collapseTest("sphere", makeSphere(64, 32, 1.0));
    collapseTest("coarse", makeSphere(32, 16, 1.0));
    collapseTest("torus",  makeTorus(64, 32, 1.0, 0.35));
    std::printf("\n%s\n", g_fail ? "STEP 1 FAILED - do NOT proceed to step 2" : "STEP 1 OK - structure agrees with the face-set accounting");
    return g_fail ? 1 : 0;
}
