/* ladder_geocert.cpp -- (b1) HYB3 item 3b: the FINE geo certificate behind ladder_hyb::Hooks::geo. See ladder_geocert.h.
 * [lane-QD 2026-10-17, written by lane-QD's Opus helper]
 * Sources, ported VERBATIM (names kept; our own engine / desk code): fr_min.h aa38ff7a (= engine fidelity_raster.h excerpts +
 * the [lane-QD 10-15] collinear guard in ptTriDist2), cert_mirror.h 425820f1 (nearestTri, FlipCtx, FlipMemo, keys), qd.cpp
 * b699ddac L1025-1207 (certSrcBuild, directedFine, triKey, certify's V1 / flips / FINE / cracks), geo3b\qd_geo.cpp (FlipFast,
 * nearestOrHit, directedThr, geoFast, geoThresh). Everything lives in an anonymous namespace: no symbol clashes with the
 * engine's fidelity_raster.h or mesh_ladder.cpp copies. Build: -O3 -DNDEBUG -std=gnu++17 -ffp-contract=off (no -march / fast-math). */
#include "ladder_geocert.h"
#include "ladder_cancel.h"

#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#include <memory>
#include <unordered_map>
#include <vector>

namespace ladder_geocert {
namespace {

using ladder_cancel::Poll;   /* A2 cancel: ticks at batch boundaries only, never inside an expression (Geo stays byte-identical) */
const double kInf = std::numeric_limits<double>::infinity();
double nowMs() { return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now().time_since_epoch()).count(); }

/* ================================================================== fr_min.h aa38ff7a (verbatim excerpts) */
namespace fr {
inline double dot3(const double* a, const double* b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
inline void cross3(const double* a, const double* b, double* o) {
    o[0] = a[1] * b[2] - a[2] * b[1];
    o[1] = a[2] * b[0] - a[0] * b[2];
    o[2] = a[0] * b[1] - a[1] * b[0];
}
struct Surf {
    std::vector<double> v;   /* 3 per vertex */
    std::vector<int>    t;   /* 3 per triangle */
    size_t nv() const { return v.size() / 3; }
    size_t nt() const { return t.size() / 3; }
};
inline double ptSegDist2(const double* p, const double* a, const double* b) {
    const double abx = b[0] - a[0], aby = b[1] - a[1], abz = b[2] - a[2];
    const double apx = p[0] - a[0], apy = p[1] - a[1], apz = p[2] - a[2];
    const double denom = abx * abx + aby * aby + abz * abz;
    double t = 0.0;
    if (denom > 0.0) {
        t = (apx * abx + apy * aby + apz * abz) / denom;
        if (t < 0.0) t = 0.0;
        if (t > 1.0) t = 1.0;
    }
    const double qx = a[0] + t * abx - p[0], qy = a[1] + t * aby - p[1], qz = a[2] + t * abz - p[2];
    return qx * qx + qy * qy + qz * qz;
}
/* Closest point on triangle (Ericson, Real-Time Collision Detection 5.1.5), squared distance. */
inline double ptTriDist2(const double* p, const double* a, const double* b, const double* c) {
    const double abx = b[0] - a[0], aby = b[1] - a[1], abz = b[2] - a[2];
    const double acx = c[0] - a[0], acy = c[1] - a[1], acz = c[2] - a[2];
    {   /* [lane-QD 10-15] an exactly (or nearly) COLLINEAR triangle with distinct vertices is a segment set: the region tests
         * below then pick a wrong vertex / edge region (over-estimates up to the triangle's size; never under, 1 M random tests).
         * Same rule as the GPU cert kernel's degenerate leaf (ladder_gpu.cpp triNormal): min height <= 1e-8 x longest edge. */
        const double nx = aby * acz - abz * acy, ny = abz * acx - abx * acz, nz = abx * acy - aby * acx;
        const double bcx = c[0] - b[0], bcy = c[1] - b[1], bcz = c[2] - b[2];
        const double l2 = std::max(abx * abx + aby * aby + abz * abz, std::max(acx * acx + acy * acy + acz * acz, bcx * bcx + bcy * bcy + bcz * bcz));
        if (!(std::sqrt(nx * nx + ny * ny + nz * nz) > 1e-8 * l2))
            return std::min(ptSegDist2(p, a, b), std::min(ptSegDist2(p, b, c), ptSegDist2(p, c, a)));
    }
    const double apx = p[0] - a[0], apy = p[1] - a[1], apz = p[2] - a[2];
    const double d1 = abx * apx + aby * apy + abz * apz;
    const double d2 = acx * apx + acy * apy + acz * apz;
    if (d1 <= 0.0 && d2 <= 0.0) return apx * apx + apy * apy + apz * apz;
    const double bpx = p[0] - b[0], bpy = p[1] - b[1], bpz = p[2] - b[2];
    const double d3 = abx * bpx + aby * bpy + abz * bpz;
    const double d4 = acx * bpx + acy * bpy + acz * bpz;
    if (d3 >= 0.0 && d4 <= d3) return bpx * bpx + bpy * bpy + bpz * bpz;
    const double vc = d1 * d4 - d3 * d2;
    /* A zero edge denominator means coincident vertices (a == b here): the region tests collapse (d1 = d3 = vc = 0) and
       the old v = 0 returned |p - a| even where p lies on the other edges. Such a triangle is a segment: nearest edge.
       [lane M CERTGPU 10-10: found by the GPU cert gate; every non-degenerate input is bit-identical] */
    auto edges2 = [&]() { return std::min(ptSegDist2(p, a, b), std::min(ptSegDist2(p, b, c), ptSegDist2(p, c, a))); };
    if (vc <= 0.0 && d1 >= 0.0 && d3 <= 0.0) {
        const double denom = d1 - d3;
        if (!(denom != 0.0)) return edges2();
        const double v = d1 / denom;
        const double qx = a[0] + v * abx - p[0], qy = a[1] + v * aby - p[1], qz = a[2] + v * abz - p[2];
        return qx * qx + qy * qy + qz * qz;
    }
    const double cpx = p[0] - c[0], cpy = p[1] - c[1], cpz = p[2] - c[2];
    const double d5 = abx * cpx + aby * cpy + abz * cpz;
    const double d6 = acx * cpx + acy * cpy + acz * cpz;
    if (d6 >= 0.0 && d5 <= d6) return cpx * cpx + cpy * cpy + cpz * cpz;
    const double vb = d5 * d2 - d1 * d6;
    if (vb <= 0.0 && d2 >= 0.0 && d6 <= 0.0) {
        const double denom = d2 - d6;
        if (!(denom != 0.0)) return edges2();
        const double w = d2 / denom;
        const double qx = a[0] + w * acx - p[0], qy = a[1] + w * acy - p[1], qz = a[2] + w * acz - p[2];
        return qx * qx + qy * qy + qz * qz;
    }
    const double va = d3 * d6 - d5 * d4;
    if (va <= 0.0 && (d4 - d3) >= 0.0 && (d5 - d6) >= 0.0) {
        const double denom = (d4 - d3) + (d5 - d6);
        if (!(denom != 0.0)) return edges2();
        const double w = (d4 - d3) / denom;
        const double qx = b[0] + w * (c[0] - b[0]) - p[0];
        const double qy = b[1] + w * (c[1] - b[1]) - p[1];
        const double qz = b[2] + w * (c[2] - b[2]) - p[2];
        return qx * qx + qy * qy + qz * qz;
    }
    const double denom = va + vb + vc;
    if (!(std::fabs(denom) > 0.0)) return edges2();
    const double v = vb / denom, w = vc / denom;
    const double qx = a[0] + abx * v + acx * w - p[0];
    const double qy = a[1] + aby * v + acy * w - p[1];
    const double qz = a[2] + abz * v + acz * w - p[2];
    return qx * qx + qy * qy + qz * qz;
}
struct Bvh {
    struct Node { double lo[3], hi[3]; int left = -1, right = -1, start = 0, count = 0; };
    const Surf* m = nullptr;
    std::vector<Node> nodes;
    std::vector<int> tris;
    std::vector<double> cen, tlo, thi;
    Poll* pl = nullptr;   /* A2 cancel (nullptr = never): a cancelled build is discarded by its caller (see buildRec) */

    void build(const Surf& s) {
        m = &s;
        nodes.clear();
        const size_t nt = s.nt();
        tris.resize(nt);
        for (size_t i = 0; i < nt; ++i) tris[i] = (int)i;
        if (pl) {   /* A2: = the three assign() calls below, in polled pieces (~8 MB of zero fill on a big level) */
            cen.clear(); tlo.clear(); thi.clear();
            if (!ladder_cancel::polledResize(cen, nt * 3, 0.0, *pl) || !ladder_cancel::polledResize(tlo, nt * 3, 0.0, *pl) ||
                !ladder_cancel::polledResize(thi, nt * 3, 0.0, *pl))
                return;   /* nodes empty: the caller discards */
        } else { cen.assign(nt * 3, 0.0); tlo.assign(nt * 3, 0.0); thi.assign(nt * 3, 0.0); }
        for (size_t f = 0; f < nt; ++f) {
            if (pl && (f & 1023) == 1023 && pl->tick(2048)) return;   /* nodes empty: traversal finds nothing; caller discards */
            for (int k = 0; k < 3; ++k) { tlo[3 * f + k] = 1e300; thi[3 * f + k] = -1e300; }
            for (int j = 0; j < 3; ++j) {
                const double* p = &s.v[3 * (size_t)s.t[3 * f + j]];
                for (int k = 0; k < 3; ++k) {
                    tlo[3 * f + k] = std::min(tlo[3 * f + k], p[k]);
                    thi[3 * f + k] = std::max(thi[3 * f + k], p[k]);
                    cen[3 * f + k] += p[k] / 3.0;
                }
            }
        }
        if (nt == 0) return;
        nodes.reserve(nt / 2 + 2);
        buildRec(0, (int)nt);
    }
    int buildRec(int start, int end) {
        Node nd;
        if (pl && pl->tick((uint32_t)(end - start))) {
            /* cancelled: one unbounded leaf over this range (valid indices, infinite box) keeps the tree traversable; the caller
             * sees pl->hit and discards the whole build */
            for (int k = 0; k < 3; ++k) { nd.lo[k] = -1e300; nd.hi[k] = 1e300; }
            nd.start = start; nd.count = end - start;
            nodes.push_back(nd);
            return (int)nodes.size() - 1;
        }
        for (int k = 0; k < 3; ++k) { nd.lo[k] = 1e300; nd.hi[k] = -1e300; }
        double clo[3] = { 1e300, 1e300, 1e300 }, chi[3] = { -1e300, -1e300, -1e300 };
        for (int i = start; i < end; ++i) {
            const int f = tris[i];
            for (int k = 0; k < 3; ++k) {
                nd.lo[k] = std::min(nd.lo[k], tlo[3 * f + k]);
                nd.hi[k] = std::max(nd.hi[k], thi[3 * f + k]);
                clo[k] = std::min(clo[k], cen[3 * f + k]);
                chi[k] = std::max(chi[k], cen[3 * f + k]);
            }
        }
        const int me = (int)nodes.size();
        nodes.push_back(nd);
        int axis = 0;
        for (int k = 1; k < 3; ++k) if (chi[k] - clo[k] > chi[axis] - clo[axis]) axis = k;
        if (end - start <= 4 || !(chi[axis] - clo[axis] > 0.0)) {
            nodes[me].start = start;
            nodes[me].count = end - start;
            return me;
        }
        const int mid = (start + end) / 2;
        const double* c = cen.data();
        std::nth_element(tris.begin() + start, tris.begin() + mid, tris.begin() + end,
                         [c, axis](int a, int b) { return c[3 * a + axis] < c[3 * b + axis]; });
        const int l = buildRec(start, mid);
        const int r = buildRec(mid, end);
        nodes[me].left = l;
        nodes[me].right = r;
        return me;
    }
    static double boxDist2(const Node& n, const double* p) {
        double d2 = 0.0;
        for (int k = 0; k < 3; ++k) {
            const double d = (p[k] < n.lo[k]) ? (n.lo[k] - p[k]) : ((p[k] > n.hi[k]) ? (p[k] - n.hi[k]) : 0.0);
            d2 += d * d;
        }
        return d2;
    }
};
inline double ptTriClosestBary(const double* p, const double* a, const double* b, const double* c, double* bc) {
    const double ab[3] = { b[0] - a[0], b[1] - a[1], b[2] - a[2] }, ac[3] = { c[0] - a[0], c[1] - a[1], c[2] - a[2] };
    const double ap[3] = { p[0] - a[0], p[1] - a[1], p[2] - a[2] };
    const double d1 = dot3(ab, ap), d2 = dot3(ac, ap);
    auto fin = [&](double u, double v, double w) {
        bc[0] = u; bc[1] = v; bc[2] = w;
        double q[3];
        for (int k = 0; k < 3; ++k) q[k] = u * a[k] + v * b[k] + w * c[k] - p[k];
        return dot3(q, q);
    };
    if (d1 <= 0.0 && d2 <= 0.0) return fin(1, 0, 0);
    const double bp[3] = { p[0] - b[0], p[1] - b[1], p[2] - b[2] };
    const double d3 = dot3(ab, bp), d4 = dot3(ac, bp);
    if (d3 >= 0.0 && d4 <= d3) return fin(0, 1, 0);
    const double vc = d1 * d4 - d3 * d2;
    if (vc <= 0.0 && d1 >= 0.0 && d3 <= 0.0) { const double den = d1 - d3; const double v = den != 0.0 ? d1 / den : 0.0; return fin(1 - v, v, 0); }
    const double cp[3] = { p[0] - c[0], p[1] - c[1], p[2] - c[2] };
    const double d5 = dot3(ab, cp), d6 = dot3(ac, cp);
    if (d6 >= 0.0 && d5 <= d6) return fin(0, 0, 1);
    const double vb = d5 * d2 - d1 * d6;
    if (vb <= 0.0 && d2 >= 0.0 && d6 <= 0.0) { const double den = d2 - d6; const double w = den != 0.0 ? d2 / den : 0.0; return fin(1 - w, 0, w); }
    const double va = d3 * d6 - d5 * d4;
    if (va <= 0.0 && (d4 - d3) >= 0.0 && (d5 - d6) >= 0.0) {
        const double den = (d4 - d3) + (d5 - d6);
        const double w = den != 0.0 ? (d4 - d3) / den : 0.0;
        return fin(0, 1 - w, w);
    }
    const double den = va + vb + vc;
    if (!(std::fabs(den) > 0.0)) {
        double best = 1e300, bb[3] = { 1, 0, 0 };
        const double* V[3] = { a, b, c };
        for (int e = 0; e < 3; ++e) {
            const double* s0 = V[e];
            const double* s1 = V[(e + 1) % 3];
            const double sd[3] = { s1[0] - s0[0], s1[1] - s0[1], s1[2] - s0[2] };
            const double dd = dot3(sd, sd);
            double t = 0.0;
            if (dd > 0.0) {
                const double sp[3] = { p[0] - s0[0], p[1] - s0[1], p[2] - s0[2] };
                t = std::max(0.0, std::min(1.0, dot3(sp, sd) / dd));
            }
            double w3[3] = { 0, 0, 0 };
            w3[e] = 1 - t;
            w3[(e + 1) % 3] = t;
            double q[3];
            for (int k = 0; k < 3; ++k) q[k] = w3[0] * a[k] + w3[1] * b[k] + w3[2] * c[k] - p[k];
            const double d = dot3(q, q);
            if (d < best) { best = d; bb[0] = w3[0]; bb[1] = w3[1]; bb[2] = w3[2]; }
        }
        bc[0] = bb[0]; bc[1] = bb[1]; bc[2] = bb[2];
        return best;
    }
    const double v = vb / den, w = vc / den;
    return fin(1 - v - w, v, w);
}
inline int bvhNearestTri(const Bvh& B, const double* p, double* bcOut) {
    if (B.nodes.empty()) return -1;
    double best = 1e300;
    int bestF = -1;
    int stack[128];
    int sp = 0;
    stack[sp++] = 0;
    while (sp > 0) {
        const Bvh::Node& n = B.nodes[stack[--sp]];
        if (Bvh::boxDist2(n, p) >= best) continue;
        if (n.count > 0) {
            for (int i = n.start; i < n.start + n.count; ++i) {
                const int f = B.tris[i];
                double bc[3];
                const double d2 = ptTriClosestBary(p, &B.m->v[3 * (size_t)B.m->t[3 * f + 0]], &B.m->v[3 * (size_t)B.m->t[3 * f + 1]],
                                                   &B.m->v[3 * (size_t)B.m->t[3 * f + 2]], bc);
                if (d2 < best) { best = d2; bestF = f; bcOut[0] = bc[0]; bcOut[1] = bc[1]; bcOut[2] = bc[2]; }
            }
            continue;
        }
        const double dl = Bvh::boxDist2(B.nodes[n.left], p), dr = Bvh::boxDist2(B.nodes[n.right], p);
        if (sp + 2 > 128) continue;
        if (dl < dr) { if (dr < best) stack[sp++] = n.right; if (dl < best) stack[sp++] = n.left; }
        else { if (dl < best) stack[sp++] = n.left; if (dr < best) stack[sp++] = n.right; }
    }
    return bestF;
}
}  // namespace fr

/* ================================================================== cert_mirror.h 425820f1 (verbatim excerpts) */
inline uint64_t mix64(uint64_t x) { x ^= x >> 33; x *= 0xff51afd7ed558ccdULL; x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ULL; x ^= x >> 33; return x; }
inline uint64_t ekey(int a, int b) { if (a > b) std::swap(a, b); return ((uint64_t)(uint32_t)a << 32) | (uint64_t)(uint32_t)b; }
struct K9 { uint64_t v[9]; bool operator==(const K9& o) const { return std::memcmp(v, o.v, sizeof v) == 0; } };
struct HK9 { size_t operator()(const K9& k) const { uint64_t h = 0x1234567ull; for (int i = 0; i < 9; ++i) h = mix64(h ^ k.v[i]); return (size_t)h; } };
struct KF { uint32_t a, b, c; bool operator==(const KF& o) const { return a == o.a && b == o.b && c == o.c; } };
struct HKF { size_t operator()(const KF& k) const { return (size_t)mix64(((uint64_t)k.a << 32 | k.b) ^ mix64(k.c + 0x9E37ull)); } };
inline uint64_t dbits(double d) { uint64_t u; std::memcpy(&u, &d, 8); return u; }
inline uint32_t fbits(float f) { uint32_t u; std::memcpy(&u, &f, 4); return u; }
double nearestTri(const fr::Bvh& B, const double* p, double best, int& bestF) {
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
}
struct FlipCtx {
    const fr::Surf& S0;
    const fr::Bvh& B0;
    std::vector<int> nearBuf, subStack;
    Poll* pl = nullptr;   /* A2: the owning Ctx's poll (set after construction); a cancelled walk returns early, its caller drops it */
    FlipCtx(const fr::Surf& s, const fr::Bvh& b) : S0(s), B0(b) {}
    void triN(int ia, int ib, int ic, double* n) const {
        const double* A = &S0.v[3 * (size_t)ia]; const double* B = &S0.v[3 * (size_t)ib]; const double* C = &S0.v[3 * (size_t)ic];
        const double u[3] = { B[0] - A[0], B[1] - A[1], B[2] - A[2] }, w[3] = { C[0] - A[0], C[1] - A[1], C[2] - A[2] };
        fr::cross3(u, w, n);
    }
    void appendAll(int root, std::vector<int>& out) {
        subStack.clear();
        subStack.push_back(root);
        while (!subStack.empty()) {
            const fr::Bvh::Node& n = B0.nodes[(size_t)subStack.back()];
            subStack.pop_back();
            if (pl && pl->tick(2u + (uint32_t)n.count)) return;
            if (n.count > 0) { for (int i = n.start; i < n.start + n.count; ++i) out.push_back(B0.tris[(size_t)i]); continue; }
            subStack.push_back(n.left);
            subStack.push_back(n.right);
        }
    }
    void within(const double* q, double r, std::vector<int>& out) {
        out.clear();
        if (B0.nodes.empty()) return;
        int stack[128]; int sp = 0; stack[sp++] = 0;
        const double r2 = r * r;
        while (sp > 0) {
            const int ni = stack[--sp];
            const fr::Bvh::Node& n = B0.nodes[(size_t)ni];
            if (pl && pl->tick(8u + 4u * (uint32_t)n.count)) return;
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
                    double bd = 0.0;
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
    }
    bool faceFlipsPos(const double* P, const double* Q, const double* R) {
        double nL[3];
        {
            const double u[3] = { Q[0] - P[0], Q[1] - P[1], Q[2] - P[2] }, w[3] = { R[0] - P[0], R[1] - P[1], R[2] - P[2] };
            fr::cross3(u, w, nL);
        }
        const double l = std::sqrt(fr::dot3(nL, nL));
        if (!(l > 0.0)) return false;
        double c[3];
        for (int e = 0; e < 3; ++e) c[e] = (P[e] + Q[e] + R[e]) / 3.0;
        const double r = 0.5 * std::sqrt(std::max(fr::ptSegDist2(P, Q, Q), std::max(fr::ptSegDist2(Q, R, R), fr::ptSegDist2(R, P, P))));
        within(c, r, nearBuf);
        if (pl && pl->hit) return false;   /* cancelled: never memoised (memoGetFast checks) */
        if (nearBuf.empty()) { double bc[3]; const int nf = fr::bvhNearestTri(B0, c, bc); if (nf < 0) return false; nearBuf.push_back(nf); }
        double sum[3] = { 0, 0, 0 }, tot = 0.0;
        size_t nb_i = 0;
        for (int f : nearBuf) {
            if (pl && (++nb_i & 1023) == 0 && pl->tick(4096)) return false;
            double nb[3];
            triN(S0.t[3 * (size_t)f], S0.t[3 * (size_t)f + 1], S0.t[3 * (size_t)f + 2], nb);
            for (int e = 0; e < 3; ++e) sum[e] += 0.5 * nb[e];
            tot += 0.5 * std::sqrt(fr::dot3(nb, nb));
        }
        if (!(tot > 0.0) || std::sqrt(fr::dot3(sum, sum)) < 0.5 * tot) return false;
        return fr::dot3(nL, sum) < 0.0;
    }
};
struct FlipMemo { std::unordered_map<K9, uint8_t, HK9> m; };

/* ================================================================== qd.cpp b699ddac (verbatim excerpts) */
inline uint64_t triKey(int a, int b, int c) {
    int x[3] = { a, b, c }; std::sort(x, x + 3);
    return ((uint64_t)(uint32_t)x[0] << 42) ^ ((uint64_t)(uint32_t)x[1] << 21) ^ (uint64_t)(uint32_t)x[2];
}
/* FINE certificate (qd L1069-1143, the cb == nullptr path; rawMax / rhoUsed / pts dropped: they never feed cert) */
double directedFine(const fr::Surf& A, const std::vector<char>& skip, const fr::Bvh& BB, double rhoTarget, size_t cap, int nsubMax, Poll& pl) {
    const std::vector<int>& At = A.t;
    const size_t nt = At.size() / 3;
    std::vector<int> nsub(nt, 0);
    std::vector<double> edge(nt, 0.0);
    for (size_t f = 0; f < nt; ++f) {
        if ((f & 1023) == 1023 && pl.tick(2048)) return 0.0;   /* cancelled: the caller checks pl.hit, the value is never used */
        if (skip[f]) continue;
        const double* a = &A.v[3 * (size_t)At[3 * f]]; const double* b = &A.v[3 * (size_t)At[3 * f + 1]]; const double* c = &A.v[3 * (size_t)At[3 * f + 2]];
        edge[f] = std::sqrt(std::max(fr::ptSegDist2(a, b, b), std::max(fr::ptSegDist2(b, c, c), fr::ptSegDist2(c, a, a))));
    }
    double rho = rhoTarget;
    size_t total = 0;
    for (int pass = 0; pass < 12; ++pass) {
        total = 0;
        for (size_t f = 0; f < nt; ++f) {
            if ((f & 1023) == 1023 && pl.tick(1024)) return 0.0;
            if (skip[f]) continue;
            const int n = (rho > 0.0) ? (int)std::ceil(edge[f] / (rho * std::sqrt(3.0))) : 1;
            nsub[f] = std::max(1, std::min(n, nsubMax));
            total += (size_t)(nsub[f] + 1) * (size_t)(nsub[f] + 2) / 2;
        }
        if (total <= cap) break;
        rho *= std::sqrt((double)total / (double)cap) * 1.05;
    }
    const std::vector<double>& BV = BB.m->v;
    const std::vector<int>& BT = BB.m->t;
    double cert = 0.0, prevD = -1.0, prevP[3] = { 0, 0, 0 };
    int prevF = -1;
    for (size_t f = 0; f < nt; ++f) {
        if ((f & 1023) == 1023 && pl.tick(1024)) return cert;   /* skipped triangles too (a fully shared level samples nothing) */
        if (skip[f]) continue;
        const double* a = &A.v[3 * (size_t)At[3 * f]]; const double* b = &A.v[3 * (size_t)At[3 * f + 1]]; const double* c = &A.v[3 * (size_t)At[3 * f + 2]];
        const int n = nsub[f];
        /* A2 polls: one unit per lattice sample (below) + 255 more per nearest query: a poll every 16 queries at most */
        const double r = (edge[f] / (double)n) / std::sqrt(3.0);
        for (int i = 0; i <= n; ++i)
            for (int j = 0; j <= n - i; ++j) {
                if (pl.tick(1)) return cert;
                const int k = n - i - j;
                double p[3];
                for (int e = 0; e < 3; ++e) p[e] = (a[e] * i + b[e] * j + c[e] * k) / (double)n;
                double best = 1e300; bool skipFull = false;
                if (prevF >= 0) {
                    const double t2 = fr::ptTriDist2(p, &BV[3 * (size_t)BT[3 * (size_t)prevF]], &BV[3 * (size_t)BT[3 * (size_t)prevF + 1]], &BV[3 * (size_t)BT[3 * (size_t)prevF + 2]]);
                    if (std::sqrt(t2) + r <= cert) skipFull = true; else best = t2;
                }
                if (!skipFull && prevD >= 0.0) {
                    const double s[3] = { p[0] - prevP[0], p[1] - prevP[1], p[2] - prevP[2] };
                    const double ub = prevD + std::sqrt(fr::dot3(s, s));
                    if (ub + r <= cert) skipFull = true; else best = std::min(best, ub * ub * (1.0 + 1e-9) + 1e-30);
                }
                if (skipFull) continue;
                if (pl.tick(255)) return cert;
                int bf = prevF;
                const double d = std::sqrt(nearestTri(BB, p, best, bf));
                prevD = d; prevF = bf;
                for (int e = 0; e < 3; ++e) prevP[e] = p[e];
                if (d + r > cert) cert = d + r;
            }
    }
    return cert;
}

/* ================================================================== geo3b\qd_geo.cpp (T4 flip filter, THRESH levers) */
/* T4: faceFlipsPos with whole-inside BVH subtrees added from precomputed sums (same triangle set and per-triangle terms, other
 * summation order); a decision is taken only when its margin exceeds a bound on that reordering + the final rounding, else
 * faceFlipsPos itself decides. The flag equals faceFlipsPos's (qd_geo: thrFlipsMis 0, flipBaseMis 0). */
struct FlipFast {
    const fr::Surf* S0 = nullptr; const fr::Bvh* B0 = nullptr;
    std::vector<double> hn, ha, ns, na; std::vector<int> nc;
    uint64_t evals = 0, fallbacks = 0;
    Poll* plp = nullptr;   /* A2: the owning Ctx's poll, from build() */
    void build(const FlipCtx& fx, Poll& pl) {   /* cancelled (pl.hit): partial, the owning Ctx is cancelled and never evaluates */
        S0 = &fx.S0; B0 = &fx.B0; plp = &pl;
        const size_t nt = S0->t.size() / 3;
        hn.assign(nt * 3, 0.0); ha.assign(nt, 0.0);
        for (size_t f = 0; f < nt; ++f) {
            if ((f & 1023) == 1023 && pl.tick(2048)) return;
            double nb[3];
            fx.triN(S0->t[3 * f], S0->t[3 * f + 1], S0->t[3 * f + 2], nb);
            for (int e = 0; e < 3; ++e) hn[3 * f + e] = 0.5 * nb[e];
            ha[f] = 0.5 * std::sqrt(fr::dot3(nb, nb));
        }
        const size_t nn = B0->nodes.size();
        ns.assign(nn * 3, 0.0); na.assign(nn, 0.0); nc.assign(nn, 0);
        for (size_t i = nn; i-- > 0;) {   /* children are built after their parent: reverse order is bottom-up */
            if ((i & 1023) == 1023 && pl.tick(2048)) return;
            const fr::Bvh::Node& n = B0->nodes[i];
            if (n.count > 0) {
                for (int k = n.start; k < n.start + n.count; ++k) {
                    const size_t f = (size_t)B0->tris[(size_t)k];
                    for (int e = 0; e < 3; ++e) ns[3 * i + e] += hn[3 * f + e];
                    na[i] += ha[f];
                }
                nc[i] = n.count;
            } else {
                const size_t l = (size_t)n.left, r = (size_t)n.right;
                for (int e = 0; e < 3; ++e) ns[3 * i + e] = ns[3 * l + e] + ns[3 * r + e];
                na[i] = na[l] + na[r]; nc[i] = nc[l] + nc[r];
            }
        }
    }
    bool eval(FlipCtx& fx, const double* P, const double* Q, const double* R) {
        double nL[3];
        {
            const double u[3] = { Q[0] - P[0], Q[1] - P[1], Q[2] - P[2] }, w[3] = { R[0] - P[0], R[1] - P[1], R[2] - P[2] };
            fr::cross3(u, w, nL);
        }
        const double l = std::sqrt(fr::dot3(nL, nL));
        if (!(l > 0.0)) return false;
        double c[3];
        for (int e = 0; e < 3; ++e) c[e] = (P[e] + Q[e] + R[e]) / 3.0;
        const double r = 0.5 * std::sqrt(std::max(fr::ptSegDist2(P, Q, Q), std::max(fr::ptSegDist2(Q, R, R), fr::ptSegDist2(R, P, P))));
        ++evals;
        double s[3] = { 0, 0, 0 }, T = 0.0; size_t n = 0;
        if (!B0->nodes.empty()) {   /* FlipCtx::within, verbatim traversal */
            int stack[128]; int sp = 0; stack[sp++] = 0;
            const double r2 = r * r;
            while (sp > 0) {
                const int ni = stack[--sp];
                const fr::Bvh::Node& nd = B0->nodes[(size_t)ni];
                if (plp && plp->tick(8u + 4u * (uint32_t)nd.count)) return false;   /* cancelled: never memoised */
                if (fr::Bvh::boxDist2(nd, c) > r2) continue;
                {
                    double far2 = 0.0;
                    for (int e = 0; e < 3; ++e) {
                        const double a = c[e] - nd.lo[e], b = nd.hi[e] - c[e];
                        far2 += std::max(a * a, b * b);
                    }
                    if (far2 <= r2) { for (int e = 0; e < 3; ++e) s[e] += ns[3 * (size_t)ni + e]; T += na[(size_t)ni]; n += (size_t)nc[(size_t)ni]; continue; }
                }
                if (nd.count > 0) {
                    for (int i = nd.start; i < nd.start + nd.count; ++i) {
                        const int f = B0->tris[(size_t)i];
                        double bd = 0.0;
                        for (int e = 0; e < 3; ++e) {
                            const double lo = B0->tlo[3 * (size_t)f + e], hi = B0->thi[3 * (size_t)f + e];
                            const double d = (c[e] < lo) ? (lo - c[e]) : ((c[e] > hi) ? (c[e] - hi) : 0.0);
                            bd += d * d;
                        }
                        if (bd > r2) continue;
                        if (fr::ptTriDist2(c, &S0->v[3 * (size_t)S0->t[3 * (size_t)f]], &S0->v[3 * (size_t)S0->t[3 * (size_t)f + 1]],
                                           &S0->v[3 * (size_t)S0->t[3 * (size_t)f + 2]]) <= r2) {
                            for (int e = 0; e < 3; ++e) s[e] += hn[3 * (size_t)f + e];
                            T += ha[(size_t)f]; ++n;
                        }
                    }
                    continue;
                }
                if (sp + 2 <= 128) { stack[sp++] = nd.left; stack[sp++] = nd.right; }
            }
        }
        if (n == 0 || !(T >= 1e-150) || !std::isfinite(T)) { ++fallbacks; return fx.faceFlipsPos(P, Q, R); }
        const double eps = (4.0 * (double)n + 64.0) * 1.1102230246251565e-16;
        const double tolA = 4.0 * eps * T;
        const double m1 = std::sqrt(fr::dot3(s, s)) - 0.5 * T;
        if (m1 < -tolA) return false;
        if (!(m1 > tolA)) { ++fallbacks; return fx.faceFlipsPos(P, Q, R); }
        const double L1 = std::fabs(nL[0]) + std::fabs(nL[1]) + std::fabs(nL[2]);
        const double tolB = 4.0 * eps * L1 * T;
        const double dv = fr::dot3(nL, s);
        if (dv < -tolB) return true;
        if (dv > tolB) return false;
        ++fallbacks; return fx.faceFlipsPos(P, Q, R);
    }
};
bool memoGetFast(FlipMemo& memo, FlipFast& ff, FlipCtx& fx, const double* P, const double* Q, const double* R) {   /* FlipMemo::get, T4 on a miss */
    K9 k;
    for (int e = 0; e < 3; ++e) { k.v[e] = dbits(P[e]); k.v[3 + e] = dbits(Q[e]); k.v[6 + e] = dbits(R[e]); }
    auto it = memo.m.find(k);
    if (it != memo.m.end()) return it->second != 0;
    const bool f = ff.eval(fx, P, Q, R);
    if ((ff.plp && ff.plp->hit) || (fx.pl && fx.pl->hit)) return false;   /* A2: a cancelled evaluation is not a value: never cached */
    memo.m.emplace(k, (uint8_t)(f ? 1 : 0));
    return f;
}
/* qd nearestTri's traversal verbatim + one exit: the first leaf triangle with sqrt(d2) + r <= thr (then true; bestF / d2out =
 * that triangle and its distance). Otherwise false and d2out / bestF = exactly what nearestTri(B, p, best, bestF) gives. */
bool nearestOrHit(const fr::Bvh& B, const double* p, double best, int& bestF, double r, double thr, double& d2out) {
    if (B.nodes.empty()) { d2out = best; return false; }
    const double R = thr - r;
    const double R2 = (R >= 0.0) ? R * R * (1.0 + 1e-9) + 1e-300 : -1.0;   /* prefilter only; the exit test is the exact one */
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
                if (d2 <= R2 && std::sqrt(d2) + r <= thr) { bestF = f; d2out = d2; return true; }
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
    d2out = best;
    return false;
}
/* directedFine's lattice (verbatim: same nsub / r per triangle, same sample order) with the T2 skips and the T3 abort.
 * floor0 = max(Xmin, the other components' running max). Returns this component's max over the samples it resolved. */
double directedThr(const fr::Surf& A, const std::vector<char>& skip, const fr::Bvh& BB, double rhoTarget, size_t cap, int nsubMax,
                   double floor0, double xmax, bool& aborted, Poll& pl) {
    aborted = false;
    const std::vector<int>& At = A.t;
    const size_t nt = At.size() / 3;
    std::vector<int> nsub(nt, 0);
    std::vector<double> edge(nt, 0.0);
    for (size_t f = 0; f < nt; ++f) {
        if ((f & 1023) == 1023 && pl.tick(2048)) return 0.0;   /* cancelled: the caller checks pl.hit, the value is never used */
        if (skip[f]) continue;
        const double* a = &A.v[3 * (size_t)At[3 * f]]; const double* b = &A.v[3 * (size_t)At[3 * f + 1]]; const double* c = &A.v[3 * (size_t)At[3 * f + 2]];
        edge[f] = std::sqrt(std::max(fr::ptSegDist2(a, b, b), std::max(fr::ptSegDist2(b, c, c), fr::ptSegDist2(c, a, a))));
    }
    double rho = rhoTarget;
    size_t total = 0;
    for (int pass = 0; pass < 12; ++pass) {
        total = 0;
        for (size_t f = 0; f < nt; ++f) {
            if ((f & 1023) == 1023 && pl.tick(1024)) return 0.0;
            if (skip[f]) continue;
            const int n = (rho > 0.0) ? (int)std::ceil(edge[f] / (rho * std::sqrt(3.0))) : 1;
            nsub[f] = std::max(1, std::min(n, nsubMax));
            total += (size_t)(nsub[f] + 1) * (size_t)(nsub[f] + 2) / 2;
        }
        if (total <= cap) break;
        rho *= std::sqrt((double)total / (double)cap) * 1.05;
    }
    const std::vector<double>& BV = BB.m->v;
    const std::vector<int>& BT = BB.m->t;
    double cert = 0.0, prevD = -1.0, prevP[3] = { 0, 0, 0 };
    int prevF = -1;
    for (size_t f = 0; f < nt; ++f) {
        if ((f & 1023) == 1023 && pl.tick(1024)) return cert;   /* skipped triangles too (a fully shared level samples nothing) */
        if (skip[f]) continue;
        const double* a = &A.v[3 * (size_t)At[3 * f]]; const double* b = &A.v[3 * (size_t)At[3 * f + 1]]; const double* c = &A.v[3 * (size_t)At[3 * f + 2]];
        const int n = nsub[f];
        /* A2 polls: one unit per lattice sample (below) + 255 more per nearest query: a poll every 16 queries at most */
        const double r = (edge[f] / (double)n) / std::sqrt(3.0);
        for (int i = 0; i <= n; ++i)
            for (int j = 0; j <= n - i; ++j) {
                if (pl.tick(1)) return cert;
                const int k = n - i - j;
                double p[3];
                for (int e = 0; e < 3; ++e) p[e] = (a[e] * i + b[e] * j + c[e] * k) / (double)n;
                const double thr = std::max(cert, floor0);
                double best = 1e300;
                if (prevF >= 0) {
                    const double t2 = fr::ptTriDist2(p, &BV[3 * (size_t)BT[3 * (size_t)prevF]], &BV[3 * (size_t)BT[3 * (size_t)prevF + 1]], &BV[3 * (size_t)BT[3 * (size_t)prevF + 2]]);
                    if (std::sqrt(t2) + r <= thr) continue;
                    best = t2;
                }
                if (prevD >= 0.0) {
                    const double s[3] = { p[0] - prevP[0], p[1] - prevP[1], p[2] - prevP[2] };
                    const double ub = prevD + std::sqrt(fr::dot3(s, s));
                    if (ub + r <= thr) continue;
                    best = std::min(best, ub * ub * (1.0 + 1e-9) + 1e-30);
                }
                if (pl.tick(255)) return cert;
                int bf = prevF; double d2 = 0.0;
                const bool hit = nearestOrHit(BB, p, best, bf, r, thr, d2);
                const double d = std::sqrt(d2);
                prevD = d; prevF = bf;   /* on a hit d is the distance to that triangle: still an upper bound at p */
                for (int e = 0; e < 3; ++e) prevP[e] = p[e];
                if (hit) continue;
                if (d + r > cert) { cert = d + r; if (cert > xmax) { aborted = true; return cert; } }
            }
    }
    return cert;
}

struct Res { double eps = kInf; long long flips = 0; int cracks = -1; int stop = 0; };

}  // namespace

/* ================================================================== the per-mesh context */
struct Ctx {
    ladder_hyb::Grid grid;
    Thresholds th; Params prm;
    bool useThr = false; double xmin = 0, xmax = 0;
    std::vector<int> wid; std::vector<double> wp; fr::Surf S0; fr::Bvh B0; std::vector<char> live0, bndW; uint32_t flipBase = 0;
    std::unique_ptr<FlipCtx> fx; FlipMemo memo; FlipFast ff;
    std::vector<uint64_t> k0, k0s;    /* the triKey of every S0 triangle (in order) and the same keys sorted */
    fr::Surf SL;                      /* per-level scratch: SL.v = wp once, SL.t per call */
    std::vector<int> inc;             /* per-level scratch (THRESH V1 seed) */
    Stats st;
    Poll pl;                          /* A2 cancel: sticky; once hit, every geo_hook returns false at once */
    std::unordered_map<KF, int, HKF> weld;   /* A2: ctx_create's weld map, kept to ctx_destroy: its ~100 K-node teardown at
                                              * ctx_create's exit was the cert's longest unpolled stretch (~4.5 ms) */
};

namespace {
/* = certify's sk0 / skL sets. A2: polled (the sort in pieces, ladder_cancel::polledSort = std::sort's result); cancelled -> partial,
 * the caller sees pl.hit and drops it */
void skipArrays(const Ctx& C, const fr::Surf& SL, std::vector<char>& skipL, std::vector<char>& skip0, Poll& pl) {
    const size_t nt = SL.t.size() / 3;
    std::vector<uint64_t> kL(nt);
    for (size_t t = 0; t < nt; ++t) { if ((t & 4095) == 4095 && pl.tick(2048)) return; kL[t] = triKey(SL.t[3 * t], SL.t[3 * t + 1], SL.t[3 * t + 2]); }
    std::vector<uint64_t> sL = kL;
    if (!ladder_cancel::polledSort(sL, pl)) return;
    skipL.assign(nt, 0); skip0.assign(C.k0.size(), 0);
    for (size_t t = 0; t < nt; ++t) { if ((t & 1023) == 1023 && pl.tick(4096)) return; skipL[t] = std::binary_search(C.k0s.begin(), C.k0s.end(), kL[t]) ? 1 : 0; }
    for (size_t i = 0; i < C.k0.size(); ++i) { if ((i & 1023) == 1023 && pl.tick(4096)) return; skip0[i] = std::binary_search(sL.begin(), sL.end(), C.k0[i]) ? 1 : 0; }
}
int crackCount(const Ctx& C, const fr::Surf& SL, Poll& pl) {   /* certify's crack block, verbatim (+ A2 polls; cancelled -> -1, dropped) */
    const int nt = (int)(SL.t.size() / 3);
    std::vector<uint64_t> es; es.reserve((size_t)nt * 3);
    for (int t = 0; t < nt; ++t) {
        if ((t & 4095) == 4095 && pl.tick(4096)) return -1;
        const int a = SL.t[3 * t], b = SL.t[3 * t + 1], c = SL.t[3 * t + 2];
        if (a == b || b == c || a == c) continue;
        es.push_back(ekey(a, b)); es.push_back(ekey(b, c)); es.push_back(ekey(c, a));
    }
    if (!ladder_cancel::polledSort(es, pl)) return -1;
    int cracks = 0;
    for (size_t i = 0; i < es.size();) {
        if (pl.tick(1)) return -1;   /* one edge run (i steps by the run length: a mask on i can miss every poll) */
        size_t j = i; while (j < es.size() && es[j] == es[i]) ++j;
        if (j - i == 1) { const int a = (int)(es[i] >> 32), b = (int)(es[i] & 0xFFFFFFFFu); if (!(C.bndW[(size_t)a] && C.bndW[(size_t)b])) ++cracks; }
        i = j;
    }
    return cracks;
}
/* EXACT: certify(C, SL, true, R, mxFine) minus the mirror directed() / epsRest */
void geoExact(Ctx& C, const fr::Surf& SL, Res& R) {   /* cancelled (C.pl.hit): R is partial, geo_hook drops it */
    const int nt = (int)(SL.t.size() / 3);
    if (nt == 0) return;
    fr::Bvh BS; BS.pl = &C.pl; BS.build(SL);
    if (C.pl.now()) return;   /* stage boundary */
    int prevF = -1; double V1 = 0.0;
    const int W = (int)(C.wp.size() / 3);
    for (int w = 0; w < W; ++w) {
        if (!C.live0[(size_t)w]) continue;
        if (C.pl.tick(256)) return;   /* one nearest query: a poll every 16 */
        const double* p = &C.wp[3 * (size_t)w];
        double bound = 1e300;
        if (prevF >= 0) { const double t2 = fr::ptTriDist2(p, &SL.v[3 * (size_t)SL.t[3 * (size_t)prevF]], &SL.v[3 * (size_t)SL.t[3 * (size_t)prevF + 1]], &SL.v[3 * (size_t)SL.t[3 * (size_t)prevF + 2]]); bound = t2 * (1.0 + 1e-9) + 1e-300; }
        int bf = prevF;
        const double d2 = nearestTri(BS, p, bound, bf);
        prevF = bf;
        V1 = std::max(V1, std::sqrt(d2));
    }
    R.flips = 0;
    for (int t = 0; t < nt; ++t) {
        if (C.pl.tick(4096)) return;   /* one flip evaluation (T4 / faceFlipsPos: up to ms on a coarse level): a poll each */
        if (memoGetFast(C.memo, C.ff, *C.fx, &SL.v[3 * (size_t)SL.t[3 * t]], &SL.v[3 * (size_t)SL.t[3 * t + 1]], &SL.v[3 * (size_t)SL.t[3 * t + 2]])) ++R.flips;
    }
    if (C.prm.rhoMesh > 0) {
        std::vector<char> skipL, skip0;
        if (C.pl.now()) return;
        skipArrays(C, SL, skipL, skip0, C.pl);
        if (C.pl.now()) return;   /* stage boundary */
        const double rhoT = C.prm.rhoMesh;
        const double f1 = directedFine(SL, skipL, C.B0, rhoT, kFineCap, kFineNsub, C.pl);
        if (C.pl.now()) return;   /* stage boundary */
        const double f2 = directedFine(C.S0, skip0, BS, rhoT, kFineCap, kFineNsub, C.pl);
        if (C.pl.now()) return;   /* stage boundary */
        R.eps = std::max(V1, std::max(f1, f2));
    }
    if (C.pl.now()) return;
    R.cracks = crackCount(C, SL, C.pl);
    if (C.pl.now()) return;   /* stage boundary */
}
/* THRESH: EXACT + the verdict-exact levers (see ladder_geocert.h) */
void geoThresh(Ctx& C, const fr::Surf& SL, Res& R) {   /* cancelled (C.pl.hit): R is partial, geo_hook drops it */
    const int nt = (int)(SL.t.size() / 3);
    if (nt == 0) return;   /* eps inf, flips 0, cracks -1 (as certify) */
    if (C.pl.now()) return;
    R.cracks = crackCount(C, SL, C.pl);
    if (C.pl.now()) return;   /* stage boundary */
    if (R.cracks != 0) { R.stop = 1; R.eps = kInf; return; }
    R.flips = 0;
    for (int t = 0; t < nt; ++t) {
        if (C.pl.tick(4096)) return;   /* one flip evaluation (T4 / faceFlipsPos: up to ms on a coarse level): a poll each */
        if (memoGetFast(C.memo, C.ff, *C.fx, &SL.v[3 * (size_t)SL.t[3 * t]], &SL.v[3 * (size_t)SL.t[3 * t + 1]], &SL.v[3 * (size_t)SL.t[3 * t + 2]]))
            if (++R.flips > (long long)C.flipBase) break;
    }
    if (R.flips > (long long)C.flipBase) { R.stop = 2; R.eps = kInf; return; }
    if (!(C.prm.rhoMesh > 0)) { R.eps = kInf; return; }
    const double xmin = C.xmin, xmax = C.xmax;
    fr::Bvh BS; BS.pl = &C.pl; BS.build(SL);
    if (C.pl.now()) return;   /* stage boundary */
    /* V1 with an incident-triangle seed: a source vertex that is also a level vertex is usually at exactly 0 from it */
    const int W = (int)(C.wp.size() / 3);
    std::vector<int>& inc = C.inc;
    inc.assign((size_t)W, -1);
    for (int t = nt - 1; t >= 0; --t) for (int k = 0; k < 3; ++k) inc[(size_t)SL.t[3 * t + k]] = t;
    int prevF = -1; double V1 = 0.0;
    auto triD2 = [&](const double* p, int t) { return fr::ptTriDist2(p, &SL.v[3 * (size_t)SL.t[3 * (size_t)t]], &SL.v[3 * (size_t)SL.t[3 * (size_t)t + 1]], &SL.v[3 * (size_t)SL.t[3 * (size_t)t + 2]]); };
    for (int w = 0; w < W; ++w) {
        if (!C.live0[(size_t)w]) continue;
        if (C.pl.tick(256)) return;   /* one nearest query: a poll every 16 */
        const double* p = &C.wp[3 * (size_t)w];
        const double thr = std::max(V1, xmin);
        double bound = 1e300;
        if (inc[(size_t)w] >= 0) { const double t2 = triD2(p, inc[(size_t)w]); if (std::sqrt(t2) <= thr) continue; bound = t2 * (1.0 + 1e-9) + 1e-300; }
        if (prevF >= 0) { const double t2 = triD2(p, prevF); if (std::sqrt(t2) <= thr) continue; bound = std::min(bound, t2 * (1.0 + 1e-9) + 1e-300); }
        int bf = prevF; double d2 = 0.0;
        const bool hit = nearestOrHit(BS, p, bound, bf, 0.0, thr, d2);
        prevF = bf;
        if (hit) continue;
        V1 = std::max(V1, std::sqrt(d2));
        if (V1 > xmax) { R.eps = V1; R.stop = 3; return; }
    }
    std::vector<char> skipL, skip0;
    if (C.pl.now()) return;
    skipArrays(C, SL, skipL, skip0, C.pl);
    if (C.pl.now()) return;   /* stage boundary */
    const double rhoT = C.prm.rhoMesh;
    bool ab = false;
    const double f1 = directedThr(SL, skipL, C.B0, rhoT, kFineCap, kFineNsub, std::max(xmin, V1), xmax, ab, C.pl);
    if (C.pl.now()) return;   /* stage boundary */
    if (ab) { R.eps = f1; R.stop = 4; return; }
    const double f2 = directedThr(C.S0, skip0, BS, rhoT, kFineCap, kFineNsub, std::max(xmin, std::max(V1, f1)), xmax, ab, C.pl);
    if (C.pl.now()) return;   /* stage boundary */
    if (ab) { R.eps = f2; R.stop = 5; return; }
    R.eps = std::max(V1, std::max(f1, f2));
}
}  // namespace

void px_qd(double mxBand, double pxMesh[ladder_hyb::kBands]) {
    for (int b = 0; b < ladder_hyb::kBands; ++b) pxMesh[b] = ladder_hyb::kBandM[b] / (kPxPerM * mxBand);
}
double rho_qd(double mxBand) { return kFineRhoPx * ladder_hyb::kBandM[0] / (kPxPerM * mxBand); }

Ctx* ctx_create(const ladder_hyb::Grid& g, const Thresholds& th, const Params& p) {
    const double t0 = nowMs();
    if (!g.pos || !g.srcTri || g.nVerts == 0 || g.nSrcTri == 0 || g.nLevels < 0 || g.nLevels > ladder_hyb::kGridLevels) return nullptr;
    for (uint32_t i = 0; i < 3 * g.nSrcTri; ++i) if (g.srcTri[i] < 0 || (uint32_t)g.srcTri[i] >= g.nVerts) return nullptr;
    std::unique_ptr<Ctx> C(new Ctx());
    C->grid = g; C->th = th; C->prm = p;
    C->pl = Poll(p.cancel);
    /* A2 cancel: a cancelled build returns the Ctx flagged (never nullptr: nullptr = invalid input); geo_hook then fails at once */
    auto cancelled = [&]() { C->st.cancels = 1; C->st.msBuild = nowMs() - t0; return C.release(); };
    /* the threshold set */
    double xmin = kInf, xmax = 0.0; int nx = 0; bool finite = true;
    for (int b = 0; b < ladder_hyb::kBands; ++b)
        for (int t = 0; t < ladder_hyb::kTiers; ++t) {
            if (!(th.bandMask & (1 << b)) || !(th.tierMask & (1 << t))) continue;
            const double x = ladder_hyb::kBar[t].tauPx * th.pxMesh[b];
            if (!std::isfinite(x)) finite = false;
            xmin = std::min(xmin, x); xmax = std::max(xmax, x); ++nx;
        }
    C->useThr = p.mode == THRESH && nx > 0 && finite;   /* an empty / non-finite set: EXACT (always verdict-exact) */
    C->xmin = xmin; C->xmax = xmax;
    /* certSrcBuild (qd L1030-1065): weld by float position bits, S0 without (welded) degenerates, BVH, boundary, flipBase */
    auto& wm = C->weld; wm.reserve((size_t)g.nVerts * 2 + 16);   /* A2: the Ctx owns it (see Ctx::weld) */
    C->wid.assign((size_t)g.nVerts, -1);
    int W = 0;
    for (uint32_t i = 0; i < g.nVerts; ++i) {
        if ((i & 255) == 255 && C->pl.tick(4096)) return cancelled();
        const float* q = &g.pos[3 * (size_t)i];
        const KF k{ fbits(q[0]), fbits(q[1]), fbits(q[2]) };
        auto ins = wm.emplace(k, W);
        if (ins.second) { C->wp.push_back(q[0]); C->wp.push_back(q[1]); C->wp.push_back(q[2]); ++W; }
        C->wid[(size_t)i] = ins.first->second;
    }
    C->S0.v = C->wp;
    C->live0.assign((size_t)W, 0);
    for (uint32_t t = 0; t < g.nSrcTri; ++t) {
        if ((t & 1023) == 1023 && C->pl.tick(2048)) return cancelled();
        const int a = C->wid[(size_t)g.srcTri[3 * (size_t)t]], b = C->wid[(size_t)g.srcTri[3 * (size_t)t + 1]], c = C->wid[(size_t)g.srcTri[3 * (size_t)t + 2]];
        if (a == b || b == c || a == c) continue;
        C->S0.t.push_back(a); C->S0.t.push_back(b); C->S0.t.push_back(c);
        C->live0[(size_t)a] = C->live0[(size_t)b] = C->live0[(size_t)c] = 1;
    }
    C->B0.pl = &C->pl;
    C->B0.build(C->S0);
    C->B0.pl = nullptr;   /* B0 is shared by every later geo call: its traversals never poll */
    if (C->pl.hit || C->pl.now()) return cancelled();
    {
        std::vector<uint64_t> es;
        for (size_t i = 0; i < C->S0.t.size() / 3; ++i) {
            if ((i & 4095) == 4095 && C->pl.tick(4096)) return cancelled();
            for (int k = 0; k < 3; ++k) es.push_back(ekey(C->S0.t[3 * i + k], C->S0.t[3 * i + (k + 1) % 3]));
        }
        if (!ladder_cancel::polledSort(es, C->pl)) return cancelled();   /* = std::sort's result, in polled pieces */
        C->bndW.assign((size_t)W, 0);
        for (size_t i = 0; i < es.size();) {
            if (C->pl.tick(1)) return cancelled();   /* one edge run (i steps by the run length) */
            size_t j = i; while (j < es.size() && es[j] == es[i]) ++j;
            if (j - i == 1) { C->bndW[(size_t)(es[i] >> 32)] = 1; C->bndW[(size_t)(es[i] & 0xFFFFFFFFu)] = 1; }
            i = j;
        }
    }
    if (C->pl.now()) return cancelled();
    C->fx.reset(new FlipCtx(C->S0, C->B0));
    C->fx->pl = &C->pl;
    {   /* A2: the flip memo reserved ONCE for every key it can ever hold (HIGH + every level's triangles): a rehash of ~1 M keys
         * inside one emplace was the cert's longest unpolled stretch (~23 ms). A memo caches exact values: its bucket layout
         * changes nothing it returns. */
        size_t keys = g.nSrcTri;
        for (int l = 0; l < g.nLevels; ++l) keys += g.lvNTri[l];
        C->memo.m.reserve(keys);
    }
    if (C->pl.now()) return cancelled();
    C->ff.build(*C->fx, C->pl);
    if (C->pl.hit) return cancelled();
    const int n = (int)(C->S0.t.size() / 3);
    for (int i = 0; i < n; ++i) {
        if (C->pl.tick(4096)) return cancelled();   /* a poll per flip evaluation */
        C->flipBase += memoGetFast(C->memo, C->ff, *C->fx, &C->wp[3 * (size_t)C->S0.t[3 * i]], &C->wp[3 * (size_t)C->S0.t[3 * i + 1]], &C->wp[3 * (size_t)C->S0.t[3 * i + 2]]) ? 1u : 0u;
    }
    C->k0.resize((size_t)n);
    for (size_t i = 0; i < (size_t)n; ++i) { if ((i & 4095) == 4095 && C->pl.tick(2048)) return cancelled(); C->k0[i] = triKey(C->S0.t[3 * i], C->S0.t[3 * i + 1], C->S0.t[3 * i + 2]); }
    C->k0s = C->k0;
    if (!ladder_cancel::polledSort(C->k0s, C->pl)) return cancelled();
    C->SL.v = C->wp;
    C->st.msBuild = nowMs() - t0;
    return C.release();
}
void ctx_destroy(Ctx* c) { delete c; }
const Stats& ctx_stats(const Ctx* c) { return c->st; }
bool ctx_cancelled(const Ctx* c) { return c && c->pl.hit; }

bool geo_hook(void* ctx, int level, ladder_hyb::Geo* out) {
    Ctx* C = static_cast<Ctx*>(ctx);
    if (!C || !out || level < 0 || level >= C->grid.nLevels) return false;
    if (C->pl.hit || C->pl.now()) { C->st.cancels = 1; return false; }   /* A2: CANCELLED, *out untouched, never a verdict */
    const double t0 = nowMs();
    ++C->st.calls;
    const int32_t* idx = C->grid.lvTri[level];
    const uint32_t ntl = C->grid.lvNTri[level];
    if (ntl > 0 && !idx) { ++C->st.fails; return false; }
    fr::Surf& SL = C->SL;
    SL.t.clear();
    for (uint32_t t = 0; t < ntl; ++t) {   /* qd_gpx6's arm build: welded ids, (welded) degenerates dropped */
        if ((t & 1023) == 1023 && C->pl.tick(2048)) { C->st.cancels = 1; C->st.msGeo += nowMs() - t0; return false; }
        const int32_t i0 = idx[3 * (size_t)t], i1 = idx[3 * (size_t)t + 1], i2 = idx[3 * (size_t)t + 2];
        if (i0 < 0 || i1 < 0 || i2 < 0 || (uint32_t)i0 >= C->grid.nVerts || (uint32_t)i1 >= C->grid.nVerts || (uint32_t)i2 >= C->grid.nVerts) { ++C->st.fails; return false; }
        const int x = C->wid[(size_t)i0], y = C->wid[(size_t)i1], z = C->wid[(size_t)i2];
        if (x == y || y == z || x == z) continue;
        SL.t.push_back(x); SL.t.push_back(y); SL.t.push_back(z);
    }
    Res R;
    const uint64_t e0 = C->ff.evals, fb0 = C->ff.fallbacks;
    if (C->useThr) geoThresh(*C, SL, R); else geoExact(*C, SL, R);
    C->st.flipEvals += C->ff.evals - e0; C->st.flipFallbacks += C->ff.fallbacks - fb0;
    if (C->pl.hit) { C->st.cancels = 1; C->st.msGeo += nowMs() - t0; return false; }   /* R is partial: dropped, *out untouched */
    C->st.stop[R.stop < 0 || R.stop > 5 ? 0 : R.stop]++;
    out->epsFine = R.eps;
    out->flips = (int32_t)std::min<long long>(R.flips, 0x7FFFFFFF);
    out->flipBase = (int32_t)std::min<uint32_t>(C->flipBase, 0x7FFFFFFFu);
    out->cracks = R.cracks;
    C->st.msGeo += nowMs() - t0;
    return true;
}

}  // namespace ladder_geocert
