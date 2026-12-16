/* fidelity_raster.h -- the fidelity gate's geometry + software-raster core, as a HEADER-ONLY LIBRARY.
 *
 * Extracted from engine/tests/fidelity_gate.cpp (gate v2/v3, Opus 5.5 gate worker, 2026-09-22) so that the ladder
 * builder's per-level certification (residency design R1b) runs the SAME renderer, the same CIEDE2000 and the same
 * certificate ladder as the gate. Nothing here touches engine, GPU or render-thread state; every function is
 * re-entrant (callers may run it on worker threads). Everything is in namespace fidelity_raster.
 *
 * ENTRY POINTS (all take Surf, built by surfFrom() from the engine's own vertex/index arrays):
 *   Surf surfFrom(verts, idx, posOverride=nullptr)          drops unreferenced vertices; optional posed positions
 *   double objRadius(const Surf&, double center[3])         bounding radius + centre (the camera target)
 *   ObjLev imgCompare3(off, on, center, dist, H)            shaded image diff, worst of 8 views, per strictness level
 *   void certLadder(ref, cands[3], center, R, stepsPerOctave, radiusPxMax, LadderOut&)
 *                                                           certified pixels-per-metre per candidate and level
 *   void attrSplit(ref, refBvh, band, center, dist, H, ObjLev[6])   normal / UV / tangent attribution
 *   posing: jointPivots(CpuMesh, piv), buildPalette(pose, piv, G), skinPositions(verts, G, out),
 *           posedSurf(verts, idx, G)                        skinned positions + normals + tangents
 *   R3 gate: LevelPolicy / shippingPolicy / selectLevel     level choice with hysteresis (finer is always legal)
 *            dolly(levels, n, policy, center, dNear, dFar, stepFrac, H, view)   pop detector over a sweep
 * Levels (index into ObjLev::lev): 0 = CIEDE2000 >= 1 (FAITHFUL, "visibly different"), 1 = dE >= 0.5,
 * 2..5 = max channel >= 1/2/4/8 LSB; a coverage flip counts at every level.
 * Distances: 1080p distance = kPpmAt1m1080 / ppm; at render height H the same pixels-per-metre is at H/1080 x that.
 */
#pragma once
#include "mesh_decode.h"
#include "renderer_types.h"
#include "fidelity_skeleton.h"

#include <algorithm>
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <map>
#include <string>
#include <tuple>
#include <vector>

namespace fidelity_raster {

static const double kTanHalfFov = 0.5773502691896258;  /* vertical fov 60 deg, Types.hs defaultVfov */
static const double kPi = 3.14159265358979323846;

/* ------------------------------------------------------------------ small vector helpers */
static inline double dot3(const double* a, const double* b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
static inline void cross3(const double* a, const double* b, double* o) {
    o[0] = a[1] * b[2] - a[2] * b[1];
    o[1] = a[2] * b[0] - a[0] * b[2];
    o[2] = a[0] * b[1] - a[1] * b[0];
}
static inline void norm3(double* a) {
    const double l = std::sqrt(dot3(a, a));
    if (l > 0.0) { a[0] /= l; a[1] /= l; a[2] /= l; }
}

/* ------------------------------------------------------------------ surfaces */
struct Surf {
    std::vector<double> v;   /* 3 per vertex */
    std::vector<int>    t;   /* 3 per triangle */
    std::vector<float>  n;   /* 3 per vertex (shading) */
    std::vector<float>  uv;  /* 2 per vertex (shading) */
    std::vector<float>  tg;  /* 4 per vertex (shading: xyz + handedness w) */
    size_t nv() const { return v.size() / 3; }
    size_t nt() const { return t.size() / 3; }
};

/* Build a surface from a vertex array + index list, DROPPING UNREFERENCED VERTICES (the 19bf00d1 rule, kept and
 * applied to BOTH sides: an identity-space band carries the whole source array, and a vertex no triangle
 * references is not drawn, so it must not be measured). Triangles with out-of-range indices are dropped. */
static inline Surf surfFrom(const std::vector<SkinnedPBRVertex>& in, const std::vector<uint16_t>& idx,
                     const std::vector<double>* posOverride = nullptr) {
    Surf s;
    const size_t nv = in.size();
    std::vector<int> remap(nv, -1);
    s.t.reserve(idx.size());
    for (size_t k = 0; k + 2 < idx.size(); k += 3) {
        const size_t a = idx[k], b = idx[k + 1], c = idx[k + 2];
        if (a >= nv || b >= nv || c >= nv) continue;
        const size_t tri[3] = { a, b, c };
        for (int j = 0; j < 3; ++j) {
            const size_t i = tri[j];
            if (remap[i] < 0) {
                remap[i] = (int)s.nv();
                if (posOverride) {
                    s.v.push_back((*posOverride)[3 * i + 0]);
                    s.v.push_back((*posOverride)[3 * i + 1]);
                    s.v.push_back((*posOverride)[3 * i + 2]);
                } else {
                    s.v.push_back((double)in[i].pos[0]);
                    s.v.push_back((double)in[i].pos[1]);
                    s.v.push_back((double)in[i].pos[2]);
                }
                s.n.push_back(in[i].normal[0]);
                s.n.push_back(in[i].normal[1]);
                s.n.push_back(in[i].normal[2]);
                s.uv.push_back(in[i].texCoord[0]);
                s.uv.push_back(in[i].texCoord[1]);
                for (int k = 0; k < 4; ++k) s.tg.push_back(in[i].tangent[k]);
            }
            s.t.push_back(remap[i]);
        }
    }
    return s;
}

/* ------------------------------------------------------------------ point-triangle distance */
static inline double ptSegDist2(const double* p, const double* a, const double* b) {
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
static inline double ptTriDist2(const double* p, const double* a, const double* b, const double* c) {
    const double abx = b[0] - a[0], aby = b[1] - a[1], abz = b[2] - a[2];
    const double acx = c[0] - a[0], acy = c[1] - a[1], acz = c[2] - a[2];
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

/* ------------------------------------------------------------------ exact BVH nearest-triangle */
struct Bvh {
    struct Node { double lo[3], hi[3]; int left = -1, right = -1, start = 0, count = 0; };
    const Surf* m = nullptr;
    std::vector<Node> nodes;
    std::vector<int> tris;
    std::vector<double> cen, tlo, thi;

    void build(const Surf& s) {
        m = &s;
        nodes.clear();
        const size_t nt = s.nt();
        tris.resize(nt);
        for (size_t i = 0; i < nt; ++i) tris[i] = (int)i;
        cen.assign(nt * 3, 0.0); tlo.assign(nt * 3, 0.0); thi.assign(nt * 3, 0.0);
        for (size_t f = 0; f < nt; ++f) {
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
    /* Exact squared distance to the nearest triangle, given a valid upper bound `best` (the true value is
     * returned whenever it is < best; otherwise best itself, which is then the true value up to rounding). */
    double nearest2(const double* p, double best) const {
        if (nodes.empty()) return best;
        int stack[128];
        int sp = 0;
        stack[sp++] = 0;
        while (sp > 0) {
            const Node& n = nodes[stack[--sp]];
            if (boxDist2(n, p) >= best) continue;
            if (n.count > 0) {
                for (int i = n.start; i < n.start + n.count; ++i) {
                    const int f = tris[i];
                    const double d2 = ptTriDist2(p, &m->v[3 * (size_t)m->t[3 * f + 0]],
                                                 &m->v[3 * (size_t)m->t[3 * f + 1]],
                                                 &m->v[3 * (size_t)m->t[3 * f + 2]]);
                    if (d2 < best) best = d2;
                }
                continue;
            }
            const double dl = boxDist2(nodes[n.left], p), dr = boxDist2(nodes[n.right], p);
            if (sp + 2 > 128) continue;   /* cannot happen for median-split trees (depth ~ log2 n) */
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
};

struct Cam {
    double eye[3], right[3], up[3], fwd[3], light[3];
    double f = 1.0;
    int W = 1920, H = 1080;
};

static inline Cam makeCam(const double* center, const double* dirToEye, double dist, int H) {
    Cam c;
    c.H = H;
    c.W = (H * 16) / 9;
    c.f = (double)H / (2.0 * kTanHalfFov);
    double d[3] = { dirToEye[0], dirToEye[1], dirToEye[2] };
    norm3(d);
    for (int k = 0; k < 3; ++k) { c.eye[k] = center[k] + d[k] * dist; c.fwd[k] = -d[k]; }
    double zup[3] = { 0, 0, 1 };
    if (std::fabs(c.fwd[2]) > 0.95) { zup[0] = 1; zup[2] = 0; }
    cross3(c.fwd, zup, c.right);
    norm3(c.right);
    cross3(c.right, c.fwd, c.up);
    norm3(c.up);
    for (int k = 0; k < 3; ++k) c.light[k] = 0.35 * c.right[k] + 0.55 * c.up[k] - 0.75 * c.fwd[k];
    norm3(c.light);
    return c;
}

static inline bool projectSurf(const Surf& m, const Cam& c, std::vector<double>& sx, std::vector<double>& sy,
                        std::vector<double>& iz) {
    const size_t nv = m.nv();
    sx.resize(nv); sy.resize(nv); iz.resize(nv);
    for (size_t i = 0; i < nv; ++i) {
        const double rel[3] = { m.v[3 * i] - c.eye[0], m.v[3 * i + 1] - c.eye[1], m.v[3 * i + 2] - c.eye[2] };
        const double zc = dot3(rel, c.fwd);
        if (!(zc > 1e-3)) { iz[i] = -1.0; sx[i] = sy[i] = 0.0; continue; }
        sx[i] = 0.5 * c.W + c.f * dot3(rel, c.right) / zc;
        sy[i] = 0.5 * c.H - c.f * dot3(rel, c.up) / zc;
        iz[i] = 1.0 / zc;
    }
    return true;
}

static inline uint8_t q8(double x) {
    const int v = (int)std::floor(x * 255.0 + 0.5);
    return (uint8_t)(v < 0 ? 0 : (v > 255 ? 255 : v));
}

static const double kImgViews[8][2] = {   /* azimuth, elevation (deg); SL frame: X forward, Y left, Z up */
    { 0, 0 }, { 90, 0 }, { 180, 0 }, { 270, 0 }, { 45, 30 }, { 225, 30 }, { 135, -20 }, { 315, -20 } };

static inline void screenBox(const Surf& m, const Cam& c, double& xlo, double& xhi, double& ylo, double& yhi) {
    std::vector<double> sx, sy, iz;
    projectSurf(m, c, sx, sy, iz);
    for (size_t i = 0; i < sx.size(); ++i) {
        if (iz[i] <= 0.0) continue;
        xlo = std::min(xlo, sx[i]); xhi = std::max(xhi, sx[i]);
        ylo = std::min(ylo, sy[i]); yhi = std::max(yhi, sy[i]);
    }
}

/* ================================================================== v3 IMAGE ANALYSIS (2026-09-22, round 2: FAITHFUL tier)
 * Owner ruling 18:27: the base tier is FAITHFUL = "no visible difference"; a pixel counts as different only at
 * CIEDE2000 >= 1 (JND). LSB levels are secondary columns.
 * A  strictness levels per object: dE2000 >= 1 (PRIMARY), dE2000 >= 0.5, max channel diff >= 1 / 2 / 4 / 8 LSB.
 * B  certified distance: per mesh and band, the nearest distance beyond which the image diff stays <= 0 px and
 *    <= 1 px at each level (a far-to-near ladder in pixels-per-metre, verified at 2160p).
 * C  attribute split: the band is rasterised once; each covered pixel is shaded with each attribute class
 *    (normal / UV / tangent) taken either from the band or from the REFERENCE surface at the nearest point
 *    (per-pixel transfer), plus a vertex-transfer variant (every band vertex takes the nearest source vertex's
 *    attributes, interpolated over the band's triangles).
 * MATERIAL (v3). Colour = albedo(uv) * (0.2 + 0.8 * Lambert(n')), n' = the interpolated normal perturbed by a
 * tangent-space normal map h(uv) = sin(w u) sin(w v) (so tangents matter), albedo = three UV sinusoids, w = 2 pi * 8
 * cycles per UV unit. Every UV term is PREFILTERED the way a mip-mapped texture is: amplitude * exp(-(w' sigma)^2/2)
 * with sigma = 0.5 * the pixel's UV footprint (max derivative length), so sub-pixel texture detail averages out
 * instead of aliasing. 8-bit sRGB output, black background, point-sampled pixel centres, z-buffer, two-sided.
 * A COVERAGE FLIP (object vs background) counts as different at EVERY level, whatever its colour distance.
 * ================================================================== */
static const double kTexCycles = 8.0;

struct Attr {
    double n[3] = { 0, 0, 1 };
    double t[4] = { 1, 0, 0, 1 };
    double uv[2] = { 0, 0 };
    double sig = 0.0;   /* UV-space filter std (UV units) */
};

struct RBuf {
    int x0 = 0, y0 = 0, w = 0, h = 0;
    std::vector<int> tri;           /* -1 = background */
    std::vector<double> b;          /* 3 perspective-correct barycentrics per pixel */
};

struct Proj { std::vector<double> sx, sy, iz; };

static inline void projectInto(const Surf& m, const Cam& c, Proj& P) { projectSurf(m, c, P.sx, P.sy, P.iz); }

/* rasterise triangle IDs + perspective-correct barycentrics (no shading) */
static inline void rasterIds(const Surf& m, const Proj& P, int x0, int y0, int w, int h, RBuf& rb) {
    rb.x0 = x0; rb.y0 = y0; rb.w = w; rb.h = h;
    rb.tri.assign((size_t)w * h, -1);
    rb.b.assign((size_t)w * h * 3, 0.0);
    std::vector<double> zbuf((size_t)w * h, DBL_MAX);
    const size_t nt = m.nt();
    for (size_t f = 0; f < nt; ++f) {
        const int i0 = m.t[3 * f], i1 = m.t[3 * f + 1], i2 = m.t[3 * f + 2];
        if (P.iz[i0] <= 0.0 || P.iz[i1] <= 0.0 || P.iz[i2] <= 0.0) continue;
        const double X0 = P.sx[i0], Y0 = P.sy[i0], X1 = P.sx[i1], Y1 = P.sy[i1], X2 = P.sx[i2], Y2 = P.sy[i2];
        const double area = (X1 - X0) * (Y2 - Y0) - (X2 - X0) * (Y1 - Y0);
        if (!(std::fabs(area) > 1e-14)) continue;
        int bx0 = (int)std::floor(std::min(X0, std::min(X1, X2)));
        int bx1 = (int)std::ceil(std::max(X0, std::max(X1, X2)));
        int by0 = (int)std::floor(std::min(Y0, std::min(Y1, Y2)));
        int by1 = (int)std::ceil(std::max(Y0, std::max(Y1, Y2)));
        bx0 = std::max(bx0, x0); by0 = std::max(by0, y0);
        bx1 = std::min(bx1, x0 + w - 1); by1 = std::min(by1, y0 + h - 1);
        if (bx0 > bx1 || by0 > by1) continue;
        const double inv = 1.0 / area;
        for (int y = by0; y <= by1; ++y) {
            const double cy = (double)y + 0.5;
            for (int x = bx0; x <= bx1; ++x) {
                const double cx = (double)x + 0.5;
                const double b0 = ((X1 - cx) * (Y2 - cy) - (X2 - cx) * (Y1 - cy)) * inv;
                const double b1 = ((X2 - cx) * (Y0 - cy) - (X0 - cx) * (Y2 - cy)) * inv;
                const double b2 = 1.0 - b0 - b1;
                if (b0 < 0.0 || b1 < 0.0 || b2 < 0.0) continue;
                const double q = b0 * P.iz[i0] + b1 * P.iz[i1] + b2 * P.iz[i2];
                if (!(q > 0.0)) continue;
                const double z = 1.0 / q;
                const size_t pi = (size_t)(y - y0) * w + (size_t)(x - x0);
                if (!(z < zbuf[pi])) continue;
                zbuf[pi] = z;
                rb.tri[pi] = (int)f;
                rb.b[3 * pi + 0] = b0 * P.iz[i0] / q;
                rb.b[3 * pi + 1] = b1 * P.iz[i1] / q;
                rb.b[3 * pi + 2] = b2 * P.iz[i2] / q;
            }
        }
    }
}

/* attributes of mesh m at triangle f, barycentrics (p0,p1,p2); UV footprint from the triangle's screen-space map */
static inline void attrAt(const Surf& m, const Proj& P, int f, double p0, double p1, double p2, Attr& a) {
    const int i[3] = { m.t[3 * (size_t)f], m.t[3 * (size_t)f + 1], m.t[3 * (size_t)f + 2] };
    const double p[3] = { p0, p1, p2 };
    for (int k = 0; k < 3; ++k) a.n[k] = 0.0;
    for (int k = 0; k < 4; ++k) a.t[k] = 0.0;
    a.uv[0] = a.uv[1] = 0.0;
    for (int j = 0; j < 3; ++j) {
        for (int k = 0; k < 3; ++k) a.n[k] += p[j] * m.n[3 * (size_t)i[j] + k];
        if (!m.tg.empty()) for (int k = 0; k < 4; ++k) a.t[k] += p[j] * m.tg[4 * (size_t)i[j] + k];
        a.uv[0] += p[j] * m.uv[2 * (size_t)i[j]];
        a.uv[1] += p[j] * m.uv[2 * (size_t)i[j] + 1];
    }
    const double X0 = P.sx[i[0]], Y0 = P.sy[i[0]], X1 = P.sx[i[1]], Y1 = P.sy[i[1]], X2 = P.sx[i[2]], Y2 = P.sy[i[2]];
    const double area = (X1 - X0) * (Y2 - Y0) - (X2 - X0) * (Y1 - Y0);
    double L = 0.0;
    if (std::fabs(area) > 1e-14) {
        double gx[2], gy[2];
        for (int c = 0; c < 2; ++c) {
            const double u0 = m.uv[2 * (size_t)i[0] + c], u1 = m.uv[2 * (size_t)i[1] + c], u2 = m.uv[2 * (size_t)i[2] + c];
            gx[c] = ((u1 - u0) * (Y2 - Y0) - (u2 - u0) * (Y1 - Y0)) / area;
            gy[c] = ((u2 - u0) * (X1 - X0) - (u1 - u0) * (X2 - X0)) / area;
        }
        L = std::max(std::sqrt(gx[0] * gx[0] + gx[1] * gx[1]), std::sqrt(gy[0] * gy[0] + gy[1] * gy[1]));
    }
    a.sig = 0.5 * L;
}

static inline void shadeV3(const Attr& a, const Cam& c, uint8_t rgb[3]) {
    double n[3] = { a.n[0], a.n[1], a.n[2] };
    const double nl = std::sqrt(dot3(n, n));
    if (nl > 1e-20) { n[0] /= nl; n[1] /= nl; n[2] /= nl; }
    else { n[0] = -c.fwd[0]; n[1] = -c.fwd[1]; n[2] = -c.fwd[2]; }
    if (dot3(n, c.fwd) > 0.0) { n[0] = -n[0]; n[1] = -n[1]; n[2] = -n[2]; }
    double t[3] = { a.t[0], a.t[1], a.t[2] };
    const double tn = dot3(t, n);
    for (int k = 0; k < 3; ++k) t[k] -= tn * n[k];
    double tl = std::sqrt(dot3(t, t));
    if (!(tl > 1e-12)) {
        const double ax[3] = { std::fabs(n[0]) < 0.9 ? 1.0 : 0.0, std::fabs(n[0]) < 0.9 ? 0.0 : 1.0, 0.0 };
        cross3(n, ax, t);
        tl = std::sqrt(dot3(t, t));
    }
    for (int k = 0; k < 3; ++k) t[k] /= tl;
    double b[3];
    cross3(n, t, b);
    if (a.t[3] < 0.0) { b[0] = -b[0]; b[1] = -b[1]; b[2] = -b[2]; }
    const double w = 2.0 * kPi * kTexCycles;
    const double A1 = std::exp(-0.5 * (w * a.sig) * (w * a.sig));
    const double A2 = std::exp(-0.5 * 2.0 * (w * a.sig) * (w * a.sig));   /* |grad(u+v)| = sqrt(2) w */
    const double su = std::sin(w * a.uv[0]), cu = std::cos(w * a.uv[0]);
    const double sv = std::sin(w * a.uv[1]), cv = std::cos(w * a.uv[1]);
    const double k = 0.35 * A1 * A1;
    double np[3];
    for (int e = 0; e < 3; ++e) np[e] = n[e] - k * cu * sv * t[e] - k * su * cv * b[e];
    norm3(np);
    const double lam = std::max(0.0, dot3(np, c.light));
    const double light = 0.2 + 0.8 * lam;
    rgb[0] = q8((0.5 + 0.35 * A1 * su) * light);
    rgb[1] = q8((0.5 + 0.35 * A1 * sv) * light);
    rgb[2] = q8((0.5 + 0.35 * A2 * std::sin(w * (a.uv[0] + a.uv[1]))) * light);
}

/* ---- CIEDE2000 (Sharma, Wu, Dalal 2005), from 8-bit sRGB via linear RGB -> XYZ (D65) -> CIELAB */
static inline void srgb8ToLab(const uint8_t* c, double* lab) {
    double lin[3];
    for (int k = 0; k < 3; ++k) {
        const double v = c[k] / 255.0;
        lin[k] = (v <= 0.04045) ? v / 12.92 : std::pow((v + 0.055) / 1.055, 2.4);
    }
    const double X = (0.4124564 * lin[0] + 0.3575761 * lin[1] + 0.1804375 * lin[2]) / 0.95047;
    const double Y = (0.2126729 * lin[0] + 0.7151522 * lin[1] + 0.0721750 * lin[2]);
    const double Z = (0.0193339 * lin[0] + 0.1191920 * lin[1] + 0.9503041 * lin[2]) / 1.08883;
    auto fl = [](double t) { const double e = 216.0 / 24389.0; return t > e ? std::cbrt(t) : (24389.0 / 27.0 * t + 16.0) / 116.0; };
    const double fx = fl(X), fy = fl(Y), fz = fl(Z);
    lab[0] = 116.0 * fy - 16.0;
    lab[1] = 500.0 * (fx - fy);
    lab[2] = 200.0 * (fy - fz);
}
static inline double deltaE2000(const double* l1, const double* l2) {
    const double deg = 180.0 / kPi, rad = kPi / 180.0;
    const double C1 = std::sqrt(l1[1] * l1[1] + l1[2] * l1[2]), C2 = std::sqrt(l2[1] * l2[1] + l2[2] * l2[2]);
    const double Cb = 0.5 * (C1 + C2);
    const double Cb7 = std::pow(Cb, 7.0);
    const double G = 0.5 * (1.0 - std::sqrt(Cb7 / (Cb7 + 6103515625.0)));
    const double a1 = (1.0 + G) * l1[1], a2 = (1.0 + G) * l2[1];
    const double C1p = std::sqrt(a1 * a1 + l1[2] * l1[2]), C2p = std::sqrt(a2 * a2 + l2[2] * l2[2]);
    double h1 = (a1 == 0.0 && l1[2] == 0.0) ? 0.0 : std::atan2(l1[2], a1) * deg;
    double h2 = (a2 == 0.0 && l2[2] == 0.0) ? 0.0 : std::atan2(l2[2], a2) * deg;
    if (h1 < 0) h1 += 360.0;
    if (h2 < 0) h2 += 360.0;
    const double dL = l2[0] - l1[0], dC = C2p - C1p;
    double dh = 0.0;
    if (C1p * C2p != 0.0) {
        dh = h2 - h1;
        if (dh > 180.0) dh -= 360.0;
        else if (dh < -180.0) dh += 360.0;
    }
    const double dH = 2.0 * std::sqrt(C1p * C2p) * std::sin(0.5 * dh * rad);
    const double Lb = 0.5 * (l1[0] + l2[0]), Cbp = 0.5 * (C1p + C2p);
    double hb = h1 + h2;
    if (C1p * C2p != 0.0) {
        if (std::fabs(h1 - h2) <= 180.0) hb = 0.5 * (h1 + h2);
        else if (h1 + h2 < 360.0) hb = 0.5 * (h1 + h2 + 360.0);
        else hb = 0.5 * (h1 + h2 - 360.0);
    }
    const double T = 1.0 - 0.17 * std::cos((hb - 30.0) * rad) + 0.24 * std::cos(2.0 * hb * rad)
                   + 0.32 * std::cos((3.0 * hb + 6.0) * rad) - 0.20 * std::cos((4.0 * hb - 63.0) * rad);
    const double dTh = 30.0 * std::exp(-((hb - 275.0) / 25.0) * ((hb - 275.0) / 25.0));
    const double Cbp7 = std::pow(Cbp, 7.0);
    const double RC = 2.0 * std::sqrt(Cbp7 / (Cbp7 + 6103515625.0));
    const double SL = 1.0 + 0.015 * (Lb - 50.0) * (Lb - 50.0) / std::sqrt(20.0 + (Lb - 50.0) * (Lb - 50.0));
    const double SC = 1.0 + 0.045 * Cbp, SH = 1.0 + 0.015 * Cbp * T;
    const double RT = -std::sin(2.0 * dTh * rad) * RC;
    const double x = dL / SL, y = dC / SC, z = dH / SH;
    return std::sqrt(x * x + y * y + z * z + RT * y * z);
}

/* strictness levels. 0 = dE2000 >= 1 (PRIMARY, "visibly different"), 1 = dE2000 >= 0.5, 2..5 = max channel diff
 * >= 1, 2, 4, 8 LSB. A coverage flip counts at every level. */
static const int kNLev = 6;
static const char* kLevName[kNLev] = { "dE1", "dE05", "d1", "d2", "d4", "d8" };
struct LevStats { long foot = 0, cov = 0, lev[kNLev] = { 0, 0, 0, 0, 0, 0 }; double sumDE = 0.0; };

static inline void comparePixel(bool ca, bool cb, const uint8_t* ra, const uint8_t* rbp, LevStats& s) {
    if (ca || cb) ++s.foot;
    if (ca != cb) { ++s.cov; for (int l = 0; l < kNLev; ++l) ++s.lev[l]; return; }
    if (!ca) return;
    int md = 0;
    for (int k = 0; k < 3; ++k) md = std::max(md, std::abs((int)ra[k] - (int)rbp[k]));
    if (md == 0) return;
    ++s.lev[2];
    if (md >= 2) ++s.lev[3];
    if (md >= 4) ++s.lev[4];
    if (md >= 8) ++s.lev[5];
    double la[3], lb[3];
    srgb8ToLab(ra, la);
    srgb8ToLab(rbp, lb);
    const double de = deltaE2000(la, lb);
    s.sumDE += de;
    if (de >= 1.0) ++s.lev[0];
    if (de >= 0.5) ++s.lev[1];
}

/* shade a mesh's own raster with its own attributes */
static inline void shadeOwn(const Surf& m, const Proj& P, const RBuf& rb, const Cam& c, std::vector<uint8_t>& rgb) {
    rgb.assign((size_t)rb.w * rb.h * 3, 0);
    for (size_t pi = 0; pi < rb.tri.size(); ++pi) {
        if (rb.tri[pi] < 0) continue;
        Attr a;
        attrAt(m, P, rb.tri[pi], rb.b[3 * pi], rb.b[3 * pi + 1], rb.b[3 * pi + 2], a);
        shadeV3(a, c, &rgb[3 * pi]);
    }
}

/* ---- closest point on a triangle, as barycentrics (Ericson 5.1.5), squared distance returned */
static inline double ptTriClosestBary(const double* p, const double* a, const double* b, const double* c, double* bc) {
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

static inline int bvhNearestTri(const Bvh& B, const double* p, double* bcOut) {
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

/* ---- vertex transfer: every band vertex takes the attributes of the nearest source vertex (ties: the most similar
 * normal + UV), then the band is interpolated as usual. This is what an endpoint-verbatim producer gives. */
static inline Surf vertexTransfer(const Surf& band, const Surf& ref) {
    Surf out = band;
    const size_t nr = ref.nv();
    if (nr == 0) return out;
    double lo[3] = { 1e300, 1e300, 1e300 }, hi[3] = { -1e300, -1e300, -1e300 };
    for (size_t i = 0; i < nr; ++i)
        for (int k = 0; k < 3; ++k) { lo[k] = std::min(lo[k], ref.v[3 * i + k]); hi[k] = std::max(hi[k], ref.v[3 * i + k]); }
    const double diag = std::sqrt((hi[0] - lo[0]) * (hi[0] - lo[0]) + (hi[1] - lo[1]) * (hi[1] - lo[1]) + (hi[2] - lo[2]) * (hi[2] - lo[2]));
    const double cell = std::max(diag / 64.0, 1e-9);
    int dim[3];
    for (int k = 0; k < 3; ++k) dim[k] = std::max(1, std::min(128, (int)std::floor((hi[k] - lo[k]) / cell) + 1));
    auto cid = [&](const double* p, int* c3) {
        for (int k = 0; k < 3; ++k) c3[k] = std::max(0, std::min(dim[k] - 1, (int)std::floor((p[k] - lo[k]) / cell)));
    };
    std::map<long, std::vector<int> > grid;
    for (size_t i = 0; i < nr; ++i) {
        int c3[3];
        cid(&ref.v[3 * i], c3);
        grid[((long)c3[2] * dim[1] + c3[1]) * dim[0] + c3[0]].push_back((int)i);
    }
    const int rmax = std::max(dim[0], std::max(dim[1], dim[2]));
    for (size_t j = 0; j < band.nv(); ++j) {
        const double* p = &band.v[3 * j];
        int c3[3];
        cid(p, c3);
        double best = 1e300, bestSim = 1e300;
        int bi = -1;
        for (int r = 0; r <= rmax; ++r) {
            if (bi >= 0 && (double)(r - 1) * cell > std::sqrt(best) + 1e-12) break;
            for (int z = c3[2] - r; z <= c3[2] + r; ++z)
                for (int y = c3[1] - r; y <= c3[1] + r; ++y)
                    for (int x = c3[0] - r; x <= c3[0] + r; ++x) {
                        if (x < 0 || y < 0 || z < 0 || x >= dim[0] || y >= dim[1] || z >= dim[2]) continue;
                        if (std::max(std::abs(x - c3[0]), std::max(std::abs(y - c3[1]), std::abs(z - c3[2]))) != r) continue;
                        auto it = grid.find(((long)z * dim[1] + y) * dim[0] + x);
                        if (it == grid.end()) continue;
                        for (int i : it->second) {
                            const double d[3] = { ref.v[3 * (size_t)i] - p[0], ref.v[3 * (size_t)i + 1] - p[1], ref.v[3 * (size_t)i + 2] - p[2] };
                            const double d2 = dot3(d, d);
                            double sim = 0.0;
                            for (int k = 0; k < 3; ++k) sim += std::fabs((double)ref.n[3 * (size_t)i + k] - band.n[3 * j + k]);
                            for (int k = 0; k < 2; ++k) sim += std::fabs((double)ref.uv[2 * (size_t)i + k] - band.uv[2 * j + k]);
                            if (d2 < best - 1e-18 || (std::fabs(d2 - best) <= 1e-18 && sim < bestSim)) { best = d2; bestSim = sim; bi = i; }
                        }
                    }
        }
        if (bi < 0) continue;
        for (int k = 0; k < 3; ++k) out.n[3 * j + k] = ref.n[3 * (size_t)bi + k];
        for (int k = 0; k < 2; ++k) out.uv[2 * j + k] = ref.uv[2 * (size_t)bi + k];
        if (!ref.tg.empty() && !out.tg.empty()) for (int k = 0; k < 4; ++k) out.tg[4 * j + k] = ref.tg[4 * (size_t)bi + k];
    }
    return out;
}

/* ---- one camera framing up to three meshes */
struct View3 {
    Cam cam;
    int x0 = 0, y0 = 0, w = 0, h = 0;
    bool ok = false;
};

static inline View3 viewFor(const Surf& A, const Surf* B, const Surf* C, const double* center, int vi, double dist, int H) {
    View3 v;
    const double az = kImgViews[vi][0] * kPi / 180.0, el = kImgViews[vi][1] * kPi / 180.0;
    const double dir[3] = { std::cos(el) * std::cos(az), std::cos(el) * std::sin(az), std::sin(el) };
    v.cam = makeCam(center, dir, dist, H);
    double xlo = 1e300, xhi = -1e300, ylo = 1e300, yhi = -1e300;
    screenBox(A, v.cam, xlo, xhi, ylo, yhi);
    if (B) screenBox(*B, v.cam, xlo, xhi, ylo, yhi);
    if (C) screenBox(*C, v.cam, xlo, xhi, ylo, yhi);
    if (!(xhi >= xlo)) return v;
    v.x0 = std::max(0, (int)std::floor(xlo) - 2);
    const int x1 = std::min(v.cam.W - 1, (int)std::ceil(xhi) + 2);
    v.y0 = std::max(0, (int)std::floor(ylo) - 2);
    const int y1 = std::min(v.cam.H - 1, (int)std::ceil(yhi) + 2);
    if (x1 < v.x0 || y1 < v.y0) return v;
    v.w = x1 - v.x0 + 1;
    v.h = y1 - v.y0 + 1;
    v.ok = true;
    return v;
}

struct Shot { RBuf rb; Proj P; std::vector<uint8_t> rgb; };
static inline void shoot(const Surf& m, const View3& v, Shot& s) {
    projectInto(m, v.cam, s.P);
    rasterIds(m, s.P, v.x0, v.y0, v.w, v.h, s.rb);
    shadeOwn(m, s.P, s.rb, v.cam, s.rgb);
}
static inline LevStats compareRgb(const RBuf& ra, const std::vector<uint8_t>& ca, const RBuf& rbb, const std::vector<uint8_t>& cb) {
    LevStats s;
    for (size_t pi = 0; pi < ra.tri.size(); ++pi) comparePixel(ra.tri[pi] >= 0, rbb.tri[pi] >= 0, &ca[3 * pi], &cb[3 * pi], s);
    return s;
}

/* per-object worst over views, per level (each level's own worst view; its footprint is kept for the fraction) */
struct ObjLev {
    long lev[kNLev] = { 0, 0, 0, 0, 0, 0 };
    long footAt[kNLev] = { 0, 0, 0, 0, 0, 0 };
    long cov = 0, footMax = 0;
    double meanDEmax = 0.0;   /* worst view's mean dE2000 over its footprint */
    int views = 0;
};
static inline void foldView(ObjLev& o, const LevStats& s) {
    ++o.views;
    o.cov = std::max(o.cov, s.cov);
    o.footMax = std::max(o.footMax, s.foot);
    if (s.foot > 0) o.meanDEmax = std::max(o.meanDEmax, s.sumDE / (double)s.foot);
    for (int l = 0; l < kNLev; ++l)
        if (s.lev[l] > o.lev[l] || (s.lev[l] == o.lev[l] && s.foot > o.footAt[l])) { o.lev[l] = s.lev[l]; o.footAt[l] = s.foot; }
}

/* ---- attribute split: shade the band raster with per-class attribute sources.
 * mask bits: 1 = normal from band, 2 = UV from band, 4 = tangent from band (a cleared bit = from the reference
 * surface at the nearest point). mask 7 = the shipped band. The nearest-point lookup is cached per view. */
static inline void shadeTransfer(const Surf& band, const Shot& bs, const Surf& ref, const Proj& refP, const Bvh& bref,
                          const Cam& cam, int mask, std::vector<uint8_t>& rgb, std::vector<int>& cacheTri,
                          std::vector<double>& cacheBc) {
    const size_t np = bs.rb.tri.size();
    rgb.assign(np * 3, 0);
    const bool fill = cacheTri.empty();
    if (fill && mask != 7) { cacheTri.assign(np, -1); cacheBc.assign(np * 3, 0.0); }
    for (size_t pi = 0; pi < np; ++pi) {
        const int f = bs.rb.tri[pi];
        if (f < 0) continue;
        Attr ab;
        attrAt(band, bs.P, f, bs.rb.b[3 * pi], bs.rb.b[3 * pi + 1], bs.rb.b[3 * pi + 2], ab);
        if (mask == 7) { shadeV3(ab, cam, &rgb[3 * pi]); continue; }
        if (fill) {
            double p[3] = { 0, 0, 0 };
            for (int j = 0; j < 3; ++j)
                for (int k = 0; k < 3; ++k) p[k] += bs.rb.b[3 * pi + j] * band.v[3 * (size_t)band.t[3 * (size_t)f + j] + k];
            double bc[3] = { 1, 0, 0 };
            cacheTri[pi] = bvhNearestTri(bref, p, bc);
            for (int k = 0; k < 3; ++k) cacheBc[3 * pi + k] = bc[k];
        }
        Attr ar = ab;
        const int rf = cacheTri[pi];
        if (rf >= 0) attrAt(ref, refP, rf, cacheBc[3 * pi], cacheBc[3 * pi + 1], cacheBc[3 * pi + 2], ar);
        Attr a = ar;
        if (mask & 1) for (int k = 0; k < 3; ++k) a.n[k] = ab.n[k];
        if (mask & 2) { a.uv[0] = ab.uv[0]; a.uv[1] = ab.uv[1]; a.sig = ab.sig; }
        if (mask & 4) for (int k = 0; k < 4; ++k) a.t[k] = ab.t[k];
        shadeV3(a, cam, &rgb[3 * pi]);
    }
}

/* ------------------------------------------------------------------ posing (A9d) */
struct Aff { double m[12]; };   /* row-major 3x4 [R | t] */
static inline Aff affIdent() { Aff a; std::memset(a.m, 0, sizeof(a.m)); a.m[0] = a.m[5] = a.m[10] = 1.0; return a; }
static inline Aff affMul(const Aff& A, const Aff& B) {   /* A o B */
    Aff C;
    for (int r = 0; r < 3; ++r) {
        for (int c = 0; c < 3; ++c)
            C.m[r * 4 + c] = A.m[r * 4 + 0] * B.m[0 * 4 + c] + A.m[r * 4 + 1] * B.m[1 * 4 + c] + A.m[r * 4 + 2] * B.m[2 * 4 + c];
        C.m[r * 4 + 3] = A.m[r * 4 + 0] * B.m[3] + A.m[r * 4 + 1] * B.m[7] + A.m[r * 4 + 2] * B.m[11] + A.m[r * 4 + 3];
    }
    return C;
}
static inline Aff rotAbout(const double* axis0, double deg, const double* p) {
    double ax[3] = { axis0[0], axis0[1], axis0[2] };
    norm3(ax);
    const double a = deg * kPi / 180.0, c = std::cos(a), s = std::sin(a), t = 1.0 - c;
    Aff R;
    R.m[0] = t * ax[0] * ax[0] + c;         R.m[1] = t * ax[0] * ax[1] - s * ax[2]; R.m[2] = t * ax[0] * ax[2] + s * ax[1];
    R.m[4] = t * ax[0] * ax[1] + s * ax[2]; R.m[5] = t * ax[1] * ax[1] + c;         R.m[6] = t * ax[1] * ax[2] - s * ax[0];
    R.m[8] = t * ax[0] * ax[2] - s * ax[1]; R.m[9] = t * ax[1] * ax[2] + s * ax[0]; R.m[10] = t * ax[2] * ax[2] + c;
    for (int r = 0; r < 3; ++r)
        R.m[r * 4 + 3] = p[r] - (R.m[r * 4 + 0] * p[0] + R.m[r * 4 + 1] * p[1] + R.m[r * 4 + 2] * p[2]);
    return R;
}

struct PoseRot { const char* joint; double axis[3]; double deg; };
static const PoseRot kPose1[] = {   /* arms down + head turn */
    { "mShoulderLeft", { 1, 0, 0 }, -60 }, { "mShoulderRight", { 1, 0, 0 }, 60 },
    { "mNeck", { 0, 0, 1 }, 20 }, { "mHead", { 0, 0, 1 }, 20 }, { "mHead", { 0, 1, 0 }, 10 } };
static const PoseRot kPose2[] = {   /* elbows, hips, knees bent */
    { "mElbowLeft", { 0, 0, 1 }, -70 }, { "mElbowRight", { 0, 0, 1 }, 70 },
    { "mHipLeft", { 0, 1, 0 }, -45 }, { "mHipRight", { 0, 1, 0 }, -45 },
    { "mKneeLeft", { 0, 1, 0 }, 60 }, { "mKneeRight", { 0, 1, 0 }, 60 } };
static const PoseRot kPose3[] = {   /* torso twist, chest bend, wrists, ankles, collars */
    { "mTorso", { 0, 0, 1 }, 25 }, { "mChest", { 0, 1, 0 }, 15 },
    { "mWristLeft", { 1, 0, 0 }, 30 }, { "mWristRight", { 1, 0, 0 }, -30 },
    { "mAnkleLeft", { 0, 1, 0 }, 20 }, { "mAnkleRight", { 0, 1, 0 }, -15 },
    { "mCollarLeft", { 1, 0, 0 }, -15 }, { "mCollarRight", { 1, 0, 0 }, 15 } };
static const char* kPoseNames[4] = { "identity", "armsdown_headturn", "bent", "twist" };

static inline std::map<std::string, int>& skelIndex() {
    static std::map<std::string, int> m = [] {
        std::map<std::string, int> mm;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) mm[kFgSkeleton[i].name] = (int)i;   /* last-wins, as the engine */
        return mm;
    }();
    return m;
}

/* Joint pivots in the MESH frame: from the mesh's own inverse-bind matrices where it lists the joint (the joint
 * origin is inverse(invBind) * 0), else the skeleton's rest position shifted by the median mesh-vs-skeleton
 * offset. Returns the number of joints whose pivot came from the mesh. */
static inline int jointPivots(const CpuMesh& cm, std::vector<double>& piv) {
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
            const float* M = &cm.invBind[16 * k];   /* column-major, index = col*4 + row */
            double R[3][3], t[3];
            for (int r = 0; r < 3; ++r) { for (int c = 0; c < 3; ++c) R[r][c] = M[c * 4 + r]; t[r] = M[12 + r]; }
            const double det = R[0][0] * (R[1][1] * R[2][2] - R[1][2] * R[2][1])
                             - R[0][1] * (R[1][0] * R[2][2] - R[1][2] * R[2][0])
                             + R[0][2] * (R[1][0] * R[2][1] - R[1][1] * R[2][0]);
            if (!(std::fabs(det) > 1e-12)) continue;
            double I[3][3];
            I[0][0] = (R[1][1] * R[2][2] - R[1][2] * R[2][1]) / det;
            I[0][1] = (R[0][2] * R[2][1] - R[0][1] * R[2][2]) / det;
            I[0][2] = (R[0][1] * R[1][2] - R[0][2] * R[1][1]) / det;
            I[1][0] = (R[1][2] * R[2][0] - R[1][0] * R[2][2]) / det;
            I[1][1] = (R[0][0] * R[2][2] - R[0][2] * R[2][0]) / det;
            I[1][2] = (R[0][2] * R[1][0] - R[0][0] * R[1][2]) / det;
            I[2][0] = (R[1][0] * R[2][1] - R[1][1] * R[2][0]) / det;
            I[2][1] = (R[0][1] * R[2][0] - R[0][0] * R[2][1]) / det;
            I[2][2] = (R[0][0] * R[1][1] - R[0][1] * R[1][0]) / det;
            const int s = it->second;
            for (int r = 0; r < 3; ++r) mp[3 * (size_t)s + r] = -(I[r][0] * t[0] + I[r][1] * t[1] + I[r][2] * t[2]);
            if (!have[s]) ++nHave;
            have[s] = 1;
        }
    }
    double off[3] = { 0, 0, 0 };
    if (nHave > 0) {
        for (int k = 0; k < 3; ++k) {
            std::vector<double> d;
            for (unsigned s = 0; s < N; ++s) if (have[s]) d.push_back(mp[3 * s + k] - sw[3 * s + k]);
            std::nth_element(d.begin(), d.begin() + d.size() / 2, d.end());
            off[k] = d[d.size() / 2];
        }
    }
    piv.assign(N * 3, 0.0);
    for (unsigned s = 0; s < N; ++s)
        for (int k = 0; k < 3; ++k) piv[3 * s + k] = have[s] ? mp[3 * s + k] : sw[3 * s + k] + off[k];
    return nHave;
}

static inline void buildPalette(int pose, const std::vector<double>& piv, std::vector<Aff>& G) {
    const unsigned N = kFgSkeletonCount;
    std::vector<Aff> L(N, affIdent());
    const PoseRot* rots = nullptr;
    size_t nr = 0;
    if (pose == 1) { rots = kPose1; nr = sizeof(kPose1) / sizeof(kPose1[0]); }
    if (pose == 2) { rots = kPose2; nr = sizeof(kPose2) / sizeof(kPose2[0]); }
    if (pose == 3) { rots = kPose3; nr = sizeof(kPose3) / sizeof(kPose3[0]); }
    for (size_t i = 0; i < nr; ++i) {
        auto it = skelIndex().find(rots[i].joint);
        if (it == skelIndex().end()) continue;
        const int s = it->second;
        L[s] = affMul(L[s], rotAbout(rots[i].axis, rots[i].deg, &piv[3 * (size_t)s]));
    }
    G.assign(N, affIdent());
    for (unsigned s = 0; s < N; ++s) {
        const int p = kFgSkeleton[s].parent;
        G[s] = (p >= 0) ? affMul(G[p], L[s]) : L[s];
    }
}

/* skinned = (sum_k w_k * G[j_k]) * [pos, 1] -- the shader's rule, no renormalisation */
static inline void skinPositions(const std::vector<SkinnedPBRVertex>& vv, const std::vector<Aff>& G, std::vector<double>& out) {
    out.resize(vv.size() * 3);
    const unsigned N = kFgSkeletonCount;
    for (size_t i = 0; i < vv.size(); ++i) {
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

/* ================================================================== v3 per-asset analysis (A / B / C) */
static const double kPpmAt1m1080 = 1080.0 / (2.0 * 0.5773502691896258);   /* pixels per metre at 1 m, 1080p */

/* A: one comparison (a = what OFF draws, b = what ON draws), worst over the 8 views, per level */
static inline ObjLev imgCompare3(const Surf& a, const Surf& b, const double* center, double dist, int H) {
    ObjLev o;
    for (int vi = 0; vi < 8; ++vi) {
        const View3 v = viewFor(a, &b, nullptr, center, vi, dist, H);
        if (!v.ok) continue;
        Shot sa, sb;
        shoot(a, v, sa);
        shoot(b, v, sb);
        foldView(o, compareRgb(sa.rb, sa.rgb, sb.rb, sb.rgb));
    }
    return o;
}

/* C: attribute split. out[0..5] = SHIP (band attrs), GEO (all attrs from the reference at the nearest point),
 * +N (band normals), +UV (band UVs), +TAN (band tangents), VT (vertex transfer from the nearest source vertex). */
static const int kNVar = 6;
static const char* kVarName[kNVar] = { "ship", "geo", "nrm", "uv", "tan", "vtx" };
static inline void attrSplit(const Surf& ref, const Bvh& bref, const Surf& band, const double* center, double dist, int H,
                      ObjLev out[kNVar]) {
    const Surf vt = vertexTransfer(band, ref);
    for (int vi = 0; vi < 8; ++vi) {
        const View3 v = viewFor(ref, &band, nullptr, center, vi, dist, H);
        if (!v.ok) continue;
        Shot sr;
        shoot(ref, v, sr);
        Shot sb;
        projectInto(band, v.cam, sb.P);
        rasterIds(band, sb.P, v.x0, v.y0, v.w, v.h, sb.rb);
        std::vector<int> cTri;
        std::vector<double> cBc;
        std::vector<uint8_t> rgb;
        const int masks[5] = { 0, 1, 2, 4, 7 };
        const int slot[5] = { 1, 2, 3, 4, 0 };
        for (int m = 0; m < 5; ++m) {
            shadeTransfer(band, sb, ref, sr.P, bref, v.cam, masks[m], rgb, cTri, cBc);
            foldView(out[slot[m]], compareRgb(sr.rb, sr.rgb, sb.rb, rgb));
        }
        Shot sv;
        shoot(vt, v, sv);
        foldView(out[5], compareRgb(sr.rb, sr.rgb, sv.rb, sv.rgb));
    }
}

/* B: certificates. For each band and level, the LARGEST pixels-per-metre (nearest distance) such that the object's
 * worst-view diff is <= 0 px (resp. <= 1 px) there AND at every farther ladder step. */
struct Cert3 { double ppm[2] = { 0.0, 0.0 }; bool failed[2] = { false, false }; };

static inline double objRadius(const Surf& s, double* center) {
    double lo[3] = { 1e300, 1e300, 1e300 }, hi[3] = { -1e300, -1e300, -1e300 };
    for (size_t i = 0; i < s.nv(); ++i)
        for (int k = 0; k < 3; ++k) { lo[k] = std::min(lo[k], s.v[3 * i + k]); hi[k] = std::max(hi[k], s.v[3 * i + k]); }
    for (int k = 0; k < 3; ++k) center[k] = 0.5 * (lo[k] + hi[k]);
    double r2 = 0.0;
    for (size_t i = 0; i < s.nv(); ++i) {
        double d2 = 0.0;
        for (int k = 0; k < 3; ++k) d2 += (s.v[3 * i + k] - center[k]) * (s.v[3 * i + k] - center[k]);
        r2 = std::max(r2, d2);
    }
    return std::sqrt(r2);
}

struct LadderOut { Cert3 c[3][kNLev]; int steps = 0; double ppmLo = 0.0, ppmHi = 0.0; };

static inline void certLadder(const Surf& ref, const Surf* bands[3], const double* center, double R, double stepsPerOctave,
                       double radiusPxMax, LadderOut& L) {
    L.ppmLo = 0.25 / R;
    L.ppmHi = std::min(radiusPxMax / R, kPpmAt1m1080 / 1.0);   /* never nearer than 1 m */
    const double f = std::pow(2.0, 1.0 / stepsPerOctave);
    for (double ppm = L.ppmLo; ppm <= L.ppmHi * 1.000001; ppm *= f) {
        bool live[3] = { false, false, false }, any = false;
        for (int b = 1; b <= 2; ++b) {
            if (!bands[b]) continue;
            for (int l = 0; l < kNLev; ++l) if (!L.c[b][l].failed[0] || !L.c[b][l].failed[1]) live[b] = true;
            any = any || live[b];
        }
        if (!any) break;
        const double d = kPpmAt1m1080 / ppm;
        ObjLev o[3];
        for (int vi = 0; vi < 8; ++vi) {
            const View3 v = viewFor(ref, bands[1], bands[2], center, vi, d, 1080);
            if (!v.ok) continue;
            Shot sr;
            shoot(ref, v, sr);
            for (int b = 1; b <= 2; ++b) {
                if (!live[b]) continue;
                Shot sb;
                shoot(*bands[b], v, sb);
                foldView(o[b], compareRgb(sr.rb, sr.rgb, sb.rb, sb.rgb));
            }
        }
        for (int b = 1; b <= 2; ++b) {
            if (!live[b]) continue;
            for (int l = 0; l < kNLev; ++l)
                for (int t = 0; t < 2; ++t) {
                    Cert3& c = L.c[b][l];
                    if (c.failed[t]) continue;
                    if (o[b].lev[l] <= (long)t) c.ppm[t] = ppm;
                    else c.failed[t] = true;
                }
        }
        ++L.steps;
    }
}


/* ================================================================== R3-GATE MODES (residency design R3/R1b)
 * FORCE-LEVEL: ON draws the policy's level, OFF draws level 0 (HIGH) -> imgCompare3(level0, levelL).
 * DOLLY: the camera dollies out from dNear to dFar and back in (stepFrac per frame) through every switch distance;
 *   each frame draws the policy's level (with hysteresis state). Per frame it measures ON-vs-OFF; at every SWITCH frame
 *   it measures the POP = the switch's own image change: the level before vs the level after, rendered with the SAME
 *   camera (frame t). (A frame-to-frame "ON change minus OFF change" was tried first and rejected by its own positive
 *   control: motion confounds it -- a 3 % larger level offsets a 2 % dolly shrink and a visible pop reads negative.)
 * POSED: ref and level skinned with the same palette (positions, normals and tangents), then imgCompare3.
 * ================================================================== */

/* Level selection. levels are ordered finer -> coarser (0 = HIGH). dMin1080[L] = the nearest 1080p distance at which
 * level L may be drawn (<= 0: never); a switch to a COARSER level needs d >= hyst[L] * dMin, a switch back FINER happens
 * when d < dMin. Distances scale with H/1080 (theta scales 1080/H in the engine). */
struct LevelPolicy {
    std::vector<double> dMin1080;
    std::vector<double> hyst;
};
static inline int selectLevel(const LevelPolicy& P, double d, int H, int prev) {
    const double s = (double)H / 1080.0;
    int best = 0;
    for (int L = 1; L < (int)P.dMin1080.size(); ++L) {
        const double dm = P.dMin1080[L] * s;
        if (!(dm > 0.0)) continue;
        const double need = (L <= prev) ? dm : dm * (L < (int)P.hyst.size() ? P.hyst[L] : 1.0);
        if (d >= need) best = L;
    }
    return best;
}
/* the shipping rule today (draw_builder.cpp skBuildSlot): band2 enters at theta < theta2 and leaves at
 * theta > 1.25 theta2; band1 is stateless at theta*. wr = the draw radius. levels: 0 HIGH, 1 band2, 2 band1. */
static inline LevelPolicy shippingPolicy(double wr, double thetaBase, double theta2Base) {
    LevelPolicy P;
    P.dMin1080 = { 0.0, wr / (1.25 * theta2Base), wr / thetaBase };
    P.hyst = { 1.0, 1.25, 1.0 };
    return P;
}

/* compare two shots taken with DIFFERENT cameras of the same render height, over the union of their crops (frame
 * coordinates): the frame-to-frame difference. */
static inline LevStats compareFrames(const Shot& a, const Shot& b) {
    LevStats s;
    const int x0 = std::min(a.rb.x0, b.rb.x0), y0 = std::min(a.rb.y0, b.rb.y0);
    const int x1 = std::max(a.rb.x0 + a.rb.w, b.rb.x0 + b.rb.w), y1 = std::max(a.rb.y0 + a.rb.h, b.rb.y0 + b.rb.h);
    static const uint8_t bg[3] = { 0, 0, 0 };
    for (int y = y0; y < y1; ++y)
        for (int x = x0; x < x1; ++x) {
            bool ca = false, cb = false;
            const uint8_t* pa = bg;
            const uint8_t* pb = bg;
            if (x >= a.rb.x0 && y >= a.rb.y0 && x < a.rb.x0 + a.rb.w && y < a.rb.y0 + a.rb.h) {
                const size_t i = (size_t)(y - a.rb.y0) * a.rb.w + (size_t)(x - a.rb.x0);
                if (a.rb.tri[i] >= 0) { ca = true; pa = &a.rgb[3 * i]; }
            }
            if (x >= b.rb.x0 && y >= b.rb.y0 && x < b.rb.x0 + b.rb.w && y < b.rb.y0 + b.rb.h) {
                const size_t i = (size_t)(y - b.rb.y0) * b.rb.w + (size_t)(x - b.rb.x0);
                if (b.rb.tri[i] >= 0) { cb = true; pb = &b.rgb[3 * i]; }
            }
            comparePixel(ca, cb, pa, pb, s);
        }
    return s;
}

struct DollyResult {
    int frames = 0, switches = 0;
    long maxOnOff[kNLev] = { 0, 0, 0, 0, 0, 0 };   /* worst ON-vs-OFF over all frames */
    long maxPop[kNLev] = { 0, 0, 0, 0, 0, 0 };     /* worst switch pop (level before vs after, same camera) */
    double popDist = 0.0;       /* distance of the worst dE1 pop */
    int popFrom = 0, popTo = 0;
    int levelsSeen = 0;         /* bitmask */
};

/* one view (vi), both sweep directions; frames step by (1 + stepFrac) in distance */
static inline DollyResult dolly(const Surf* const* levels, int nLevels, const LevelPolicy& P, const double* center,
                                double dNear, double dFar, double stepFrac, int H, int vi) {
    DollyResult r;
    std::vector<double> ds;
    for (double d = dNear; d <= dFar; d *= (1.0 + stepFrac)) ds.push_back(d);
    const size_t n = ds.size();
    for (size_t i = 0; i < n; ++i) ds.push_back(ds[n - 1 - i]);   /* out, then back in */
    int prev = 0;
    bool havePrev = false;
    for (size_t k = 0; k < ds.size(); ++k) {
        const double d = ds[k];
        const int lv = std::min(nLevels - 1, selectLevel(P, d, H, prev));
        r.levelsSeen |= (1 << lv);
        const View3 v = viewFor(*levels[0], levels[lv], nullptr, center, vi, d, H);
        if (!v.ok) { prev = lv; havePrev = false; continue; }
        Shot sOn, sOff;
        shoot(*levels[0], v, sOff);
        if (lv == 0) sOn = sOff; else shoot(*levels[lv], v, sOn);
        const LevStats oo = compareRgb(sOff.rb, sOff.rgb, sOn.rb, sOn.rgb);
        for (int l = 0; l < kNLev; ++l) r.maxOnOff[l] = std::max(r.maxOnOff[l], oo.lev[l]);
        if (havePrev && lv != prev) {
            ++r.switches;
            /* the switch's own change: previous level vs new level, same camera; the view must frame both */
            const View3 v2 = viewFor(*levels[0], levels[lv], levels[prev], center, vi, d, H);
            Shot a, b;
            shoot(*levels[prev], v2, a);
            shoot(*levels[lv], v2, b);
            const LevStats pp = compareRgb(a.rb, a.rgb, b.rb, b.rgb);
            if (pp.lev[0] > r.maxPop[0] || r.switches == 1) { r.popDist = d; r.popFrom = prev; r.popTo = lv; }
            for (int l = 0; l < kNLev; ++l) r.maxPop[l] = std::max(r.maxPop[l], pp.lev[l]);
        }
        havePrev = true;
        prev = lv;
        ++r.frames;
    }
    return r;
}

/* POSED: skin a vertex array with palette G -- positions, and normals / tangents by the blended 3x3 (the shader's
 * rule: sum_k w_k * M_jk, no renormalisation) -- and build the Surf. */
static inline Surf posedSurf(const std::vector<SkinnedPBRVertex>& vv, const std::vector<uint16_t>& idx, const std::vector<Aff>& G) {
    std::vector<SkinnedPBRVertex> pv = vv;
    const unsigned N = kFgSkeletonCount;
    for (size_t i = 0; i < vv.size(); ++i) {
        double S[12] = { 0 };
        for (int k = 0; k < 4; ++k) {
            const double w = vv[i].jointWeights[k];
            if (w == 0.0) continue;
            unsigned j = vv[i].jointIndices[k];
            if (j >= N) j = 0;
            for (int e = 0; e < 12; ++e) S[e] += w * G[j].m[e];
        }
        const double p[3] = { vv[i].pos[0], vv[i].pos[1], vv[i].pos[2] };
        const double n[3] = { vv[i].normal[0], vv[i].normal[1], vv[i].normal[2] };
        const double t[3] = { vv[i].tangent[0], vv[i].tangent[1], vv[i].tangent[2] };
        for (int r = 0; r < 3; ++r) {
            pv[i].pos[r] = (float)(S[r * 4] * p[0] + S[r * 4 + 1] * p[1] + S[r * 4 + 2] * p[2] + S[r * 4 + 3]);
            pv[i].normal[r] = (float)(S[r * 4] * n[0] + S[r * 4 + 1] * n[1] + S[r * 4 + 2] * n[2]);
            pv[i].tangent[r] = (float)(S[r * 4] * t[0] + S[r * 4 + 1] * t[1] + S[r * 4 + 2] * t[2]);
        }
    }
    return surfFrom(pv, idx);
}

}  // namespace fidelity_raster
