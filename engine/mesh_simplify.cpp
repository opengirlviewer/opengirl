/* mesh_simplify.cpp — R7.2 area- and topology-preserving simplification.
 * See mesh_simplify.h for the guarantees (G1 link condition, G2 area, G3 no flip/degenerate,
 * G4 no spikes) and for why the R7.1 grid weld cannot meet the bar.
 *
 * This file is deliberately self-contained (renderer_types.h + std only) so it can be built
 * standalone by the fidelity probe with no cmake and no GPU, exactly like mesh_decimate.cpp.
 */
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_simplify.h"
#include "mesh_simplify_seams.h"   /* [SEAMS TOGETHER] params.seamsTogether */

#include <algorithm>
#include <array>
#include <cmath>
#include <cstring>
#include <iterator>
#include <map>
#include <queue>
#include <set>
#include <string>
#include <unordered_map>
#include <unordered_set>

namespace {

/* ------------------------------------------------------------------ small vector math */
struct V3 { double x = 0, y = 0, z = 0; };
inline V3  operator+(const V3& a, const V3& b) { return { a.x + b.x, a.y + b.y, a.z + b.z }; }
inline V3  operator-(const V3& a, const V3& b) { return { a.x - b.x, a.y - b.y, a.z - b.z }; }
inline V3  operator*(const V3& a, double s)   { return { a.x * s, a.y * s, a.z * s }; }
inline double dot(const V3& a, const V3& b)   { return a.x * b.x + a.y * b.y + a.z * b.z; }
inline V3  cross(const V3& a, const V3& b) {
    return { a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x };
}
inline double len(const V3& a) { return std::sqrt(dot(a, a)); }
inline V3 v3of(const float* p) { return { (double)p[0], (double)p[1], (double)p[2] }; }

/* ------------------------------------------------------------------ quadric (symmetric 4x4) */
struct Quad {
    double a11 = 0, a12 = 0, a13 = 0, a14 = 0;
    double a22 = 0, a23 = 0, a24 = 0;
    double a33 = 0, a34 = 0, a44 = 0;

    /* Area-weighted plane quadric: v^T Q v = sum over faces of area * (signed distance)^2. */
    void addPlane(const V3& n, double d, double w) {
        a11 += w * n.x * n.x; a12 += w * n.x * n.y; a13 += w * n.x * n.z; a14 += w * n.x * d;
        a22 += w * n.y * n.y; a23 += w * n.y * n.z; a24 += w * n.y * d;
        a33 += w * n.z * n.z; a34 += w * n.z * d;
        a44 += w * d * d;
    }
    void add(const Quad& o) {
        a11 += o.a11; a12 += o.a12; a13 += o.a13; a14 += o.a14;
        a22 += o.a22; a23 += o.a23; a24 += o.a24;
        a33 += o.a33; a34 += o.a34; a44 += o.a44;
    }
    double eval(const V3& v) const {
        return a11 * v.x * v.x + 2 * a12 * v.x * v.y + 2 * a13 * v.x * v.z + 2 * a14 * v.x
             + a22 * v.y * v.y + 2 * a23 * v.y * v.z + 2 * a24 * v.y
             + a33 * v.z * v.z + 2 * a34 * v.z + a44;
    }
    /* Solve for the minimiser; returns false when the system is near-singular. */
    bool solve(V3& out) const {
        const double det =
              a11 * (a22 * a33 - a23 * a23)
            - a12 * (a12 * a33 - a23 * a13)
            + a13 * (a12 * a23 - a22 * a13);
        const double scale = std::fabs(a11) + std::fabs(a22) + std::fabs(a33) + 1e-30;
        if (!(std::fabs(det) > 1e-12 * scale * scale * scale)) return false;
        const double inv = 1.0 / det;
        const double b1 = -a14, b2 = -a24, b3 = -a34;
        out.x = inv * (b1 * (a22 * a33 - a23 * a23) - a12 * (b2 * a33 - a23 * b3) + a13 * (b2 * a23 - a22 * b3));
        out.y = inv * (a11 * (b2 * a33 - a23 * b3) - b1 * (a12 * a33 - a23 * a13) + a13 * (a12 * b3 - b2 * a13));
        out.z = inv * (a11 * (a22 * b3 - b2 * a23) - a12 * (a12 * b3 - b2 * a13) + b1 * (a12 * a23 - a22 * a13));
        return std::isfinite(out.x) && std::isfinite(out.y) && std::isfinite(out.z);
    }
};

/* ------------------------------------------------------------------ mesh state */
struct Simp {
    std::vector<V3>                   pos;
    std::vector<SkinnedPBRVertex>     vtx;
    std::vector<uint8_t>              vAlive;
    /* Bumped on EVERY accepted collapse, so any cached edge legality is known to be stale. See Entry. */
    uint32_t                          topoEpoch = 0;
    std::vector<std::vector<int>>     vtri;    /* vertex -> incident face ids (may hold dead) */
    std::vector<uint8_t>              vBoundary; /* 1 = lies on an open boundary */
    /* NUMBER of boundary edges incident to each vertex (0, 1, 2, ...). Needed by the boundary-EDGE
     * rule, which requires a SIMPLE boundary vertex (exactly 2). Kept exact across collapses by the
     * update at commit: cnt[u] += cnt[v] - 2*(the collapsed edge was itself a boundary edge), which
     * is right for both cases -- a rim edge hands u its other rim edge and nothing else, an interior
     * edge hands u all of v's rim edges. */
    std::vector<uint8_t>              vbndCnt;
    /* 1 = PINCHED vertex: two or more face fans meeting at one vertex. See fanComponents() below. */
    std::vector<uint8_t>              vPinched;
    /* [QEM A5] 1 = boundary vertex with a position-coincident twin (a seam): locked against rim collapse. */
    std::vector<uint8_t>              vSeam;
    /* [QEM A5 part 2] the seam twin (the other wedge at the same position), or -1 (none, or 3+ wedges). */
    std::vector<int32_t>              vTwin;
    std::vector<uint32_t>             mark;      /* scratch stamp array for the allocation-free link test */
    uint32_t                          stamp = 0;
    std::vector<std::array<int32_t, 3>> tri;
    std::vector<uint8_t>              triAlive;
    std::vector<int32_t>              triRange;
    /* ACCUMULATED area-weighted quadric (Garland-Heckbert): Q_u += Q_v at every collapse, never rebuilt, so
     * it always describes the ORIGINAL planes of the cluster. Used for the optimal position and as the
     * secondary heap key. (Review A1: this used to be rebuilt from u's current faces at every collapse.) */
    std::vector<Quad>                 quad;
    /* [QEM P1 fix] each face's ORIGINAL unit normal (zero for a degenerate input face), for the cumulative flip bound */
    std::vector<V3>                   faceN0;
    /* [QEM A1/A7] ORIGINAL constraint planes (unit normal + offset) and, per vertex, the ids of every plane
     * its cluster has absorbed. The stop metric is the MAXIMUM distance from a candidate position to any of
     * them -- exact, not a bound through a weighted sum. Total list length is constant (3 per face plus the
     * boundary planes), because a collapse MOVES the victim's ids into the survivor's list. */
    struct Plane { double nx, ny, nz, d; };
    std::vector<Plane>                planes;
    /* [QEM ATTR 2026-09-22] per-plane ATTRIBUTE FIELDS (face planes only; boundary planes have none): the
     * affine interpolant of the face's UV and of its vertex normals over the face plane, A(x) = g.x + c, as
     * in appearance-preserving quadrics (Garland-Heckbert 1998, Hoppe 1999) but evaluated as a MAXIMUM like the
     * geometry. uvScale = metres per UV unit on this face (sqrt(world area / UV area), capped), so a UV error
     * becomes a TEXTURE SLIDE in metres -- commensurate with geometric error, and it shrinks with distance in
     * pixels exactly as geometry does. */
    struct AttrField { double gu[3], cu, gv[3], cv, uvScale; double gn[3][3], cn[3]; };
    std::vector<AttrField>            afield;   /* indexed by plane id */
    std::vector<uint8_t>              hasAttr;  /* indexed by plane id */
    std::vector<std::vector<int32_t>> vpl;
    /* Per-vertex version: bumped whenever the vertex SURVIVES a collapse (its quadric, plane list and
     * position change). An entry built before the bump is superseded: the reseed re-queued that edge. */
    std::vector<uint32_t>             vver;
    /* [QEM A4] per-vertex CLUSTER MEMBERS: the ORIGINAL vertex ids this vertex now represents (itself plus
     * everything it has absorbed). Moved into the survivor at commit, like the plane lists. The attribute
     * guards (skin, and the normal guard) test every member against the survivor's record. */
    std::vector<std::vector<int32_t>> cmem;
    int64_t aliveTris = 0;
};

/* Clamped parameter of p's projection on segment (u, w); 0 for a zero-length segment. */
inline double segParam(const V3& p, const V3& u, const V3& w) {
    const V3 e = w - u;
    const double den = dot(e, e);
    return den > 0.0 ? std::min(1.0, std::max(0.0, dot(p - u, e) / den)) : 0.0;
}

/* [QEM SEQUENCE] squared distance from p to triangle (a,b,c): closest point by Voronoi region (Ericson, Real-Time
 * Collision Detection, 5.1.5). A zero edge denominator means coincident vertices, and |den| ~ 0 a collinear triangle:
 * either way it is a segment (or a point), so the answer is the nearest edge. The walk alone divided 0/0 (NaN, which
 * the exec reprojection skips) or returned |p - a|. [lane M SIBFIX 10-10, sibling of the fidelity_raster.h ptTriDist2
 * fix; only those degenerate branches change, every other input is bit-identical] */
inline double ptTriDist2(const V3& p, const V3& a, const V3& b, const V3& c) {
    auto edges2 = [&]() {
        auto seg2 = [&](const V3& u, const V3& w) { const V3 r = p - (u + (w - u) * segParam(p, u, w)); return dot(r, r); };
        return std::min(seg2(a, b), std::min(seg2(b, c), seg2(c, a)));
    };
    const V3 ab = b - a, ac = c - a, ap = p - a;
    const double d1 = dot(ab, ap), d2 = dot(ac, ap);
    if (d1 <= 0.0 && d2 <= 0.0) return dot(ap, ap);
    const V3 bp = p - b;
    const double d3 = dot(ab, bp), d4 = dot(ac, bp);
    if (d3 >= 0.0 && d4 <= d3) return dot(bp, bp);
    const double vc = d1 * d4 - d3 * d2;
    if (vc <= 0.0 && d1 >= 0.0 && d3 <= 0.0) {
        const double dn = d1 - d3;
        if (!(dn != 0.0)) return edges2();
        const double t = d1 / dn;
        const V3 q = a + ab * t, r = p - q; return dot(r, r);
    }
    const V3 cp = p - c;
    const double d5 = dot(ab, cp), d6 = dot(ac, cp);
    if (d6 >= 0.0 && d5 <= d6) return dot(cp, cp);
    const double vb = d5 * d2 - d1 * d6;
    if (vb <= 0.0 && d2 >= 0.0 && d6 <= 0.0) {
        const double dn = d2 - d6;
        if (!(dn != 0.0)) return edges2();
        const double t = d2 / dn;
        const V3 q = a + ac * t, r = p - q; return dot(r, r);
    }
    const double va = d3 * d6 - d5 * d4;
    if (va <= 0.0 && (d4 - d3) >= 0.0 && (d5 - d6) >= 0.0) {
        const double dn = (d4 - d3) + (d5 - d6);
        if (!(dn != 0.0)) return edges2();
        const double t = (d4 - d3) / dn;
        const V3 q = b + (c - b) * t, r = p - q; return dot(r, r);
    }
    const double den = va + vb + vc;
    if (!(std::fabs(den) > 1e-300)) return edges2();
    const double v = vb / den, w = vc / den;
    const V3 q = a + ab * v + ac * w, r = p - q;
    return dot(r, r);
}

/* [QEM POSED] closest point on triangle (a,b,c) to p with its barycentrics (ba, bb, bc); returns the squared distance.
 * Same Voronoi-region walk as ptTriDist2 (Ericson 5.1.5), and the same degenerate rule: nearest edge (ties: ab, bc, ca).
 * [lane M SIBFIX 10-10: a == b gave t = 0/0, NaN distance and NaN barycentrics, so the posed guard skipped the face] */
inline double ptTriClosest(const V3& p, const V3& a, const V3& b, const V3& c, double& ba, double& bb, double& bc) {
    const V3 ab = b - a, ac = c - a, ap = p - a;
    const double d1 = dot(ab, ap), d2 = dot(ac, ap);
    auto at = [&](double x, double y, double z) { ba = x; bb = y; bc = z; const V3 q = a * x + b * y + c * z; const V3 r = p - q; return dot(r, r); };
    auto edges = [&]() {
        const double t0 = segParam(p, a, b), t1 = segParam(p, b, c), t2 = segParam(p, c, a);
        const double e0 = at(1 - t0, t0, 0), e1 = at(0, 1 - t1, t1), e2 = at(t2, 0, 1 - t2);
        if (e0 <= e1 && e0 <= e2) return at(1 - t0, t0, 0);
        if (e1 <= e2) return at(0, 1 - t1, t1);
        return at(t2, 0, 1 - t2);
    };
    if (d1 <= 0.0 && d2 <= 0.0) return at(1, 0, 0);
    const V3 bp = p - b;
    const double d3 = dot(ab, bp), d4 = dot(ac, bp);
    if (d3 >= 0.0 && d4 <= d3) return at(0, 1, 0);
    const double vc = d1 * d4 - d3 * d2;
    if (vc <= 0.0 && d1 >= 0.0 && d3 <= 0.0) {
        const double dn = d1 - d3;
        if (!(dn != 0.0)) return edges();
        const double t = d1 / dn; return at(1 - t, t, 0);
    }
    const V3 cp = p - c;
    const double d5 = dot(ab, cp), d6 = dot(ac, cp);
    if (d6 >= 0.0 && d5 <= d6) return at(0, 0, 1);
    const double vb = d5 * d2 - d1 * d6;
    if (vb <= 0.0 && d2 >= 0.0 && d6 <= 0.0) {
        const double dn = d2 - d6;
        if (!(dn != 0.0)) return edges();
        const double t = d2 / dn; return at(1 - t, 0, t);
    }
    const double va = d3 * d6 - d5 * d4;
    if (va <= 0.0 && (d4 - d3) >= 0.0 && (d5 - d6) >= 0.0) {
        const double dn = (d4 - d3) + (d5 - d6);
        if (!(dn != 0.0)) return edges();
        const double t = (d4 - d3) / dn; return at(0, 1 - t, t);
    }
    const double den = va + vb + vc;
    if (!(std::fabs(den) > 1e-300)) return edges();
    const double v = vb / den, w = vc / den;
    return at(1 - v - w, v, w);
}

/* [QEM POSED] a small sparse joint-weight vector (the interpolation of up to 3 records x 4 slots). */
struct SkinVec {
    uint32_t j[12]; double w[12]; int n = 0;
    void add(uint32_t jj, double ww) {
        if (!(ww > 0.0)) return;
        for (int k = 0; k < n; ++k) if (j[k] == jj) { w[k] += ww; return; }
        if (n < 12) { j[n] = jj; w[n] = ww; ++n; }
    }
    void addRec(const SkinnedPBRVertex& r, double s) {
        for (int k = 0; k < 4; ++k) if (r.jointWeights[k] > 0.0f) add(r.jointIndices[k], s * (double)r.jointWeights[k]);
    }
};
/* L1 between a record's weights and a SkinVec (union of joints). */
inline double skinL1Vec(const SkinnedPBRVertex& r, const SkinVec& s) {
    SkinVec a; a.addRec(r, 1.0);
    double d = 0.0;
    for (int k = 0; k < a.n; ++k) {
        double ws = 0.0;
        for (int q = 0; q < s.n; ++q) if (s.j[q] == a.j[k]) { ws = s.w[q]; break; }
        d += std::fabs(a.w[k] - ws);
    }
    for (int q = 0; q < s.n; ++q) {
        bool inA = false;
        for (int k = 0; k < a.n; ++k) if (a.j[k] == s.j[q]) { inA = true; break; }
        if (!inA) d += s.w[q];
    }
    return d;
}

/* [QEM A4] L1 distance between two vertices' skin-weight vectors, over the union of their joints (0..2).
 * Slots with weight <= 0 carry no influence and are ignored. */
inline double skinL1(const SkinnedPBRVertex& a, const SkinnedPBRVertex& b) {
    double d = 0.0;
    for (int i = 0; i < 4; ++i) {
        if (!(a.jointWeights[i] > 0.0f)) continue;
        double wb = 0.0;
        for (int j = 0; j < 4; ++j)
            if (b.jointWeights[j] > 0.0f && b.jointIndices[j] == a.jointIndices[i]) wb += (double)b.jointWeights[j];
        double wa = 0.0;   /* a may list the same joint twice: sum its own slots for that joint once */
        bool first = true;
        for (int j = 0; j < 4; ++j) {
            if (!(a.jointWeights[j] > 0.0f) || a.jointIndices[j] != a.jointIndices[i]) continue;
            if (j < i) { first = false; break; }
            wa += (double)a.jointWeights[j];
        }
        if (first) d += std::fabs(wa - wb);
    }
    for (int j = 0; j < 4; ++j) {          /* joints only b uses */
        if (!(b.jointWeights[j] > 0.0f)) continue;
        bool inA = false;
        for (int i = 0; i < 4; ++i)
            if (a.jointWeights[i] > 0.0f && a.jointIndices[i] == b.jointIndices[j]) { inA = true; break; }
        if (!inA) d += (double)b.jointWeights[j];
    }
    return d;
}

/* ------------------------------------------------------------------ attribute merge */
/* CONTRACT (R93q): returns the pre-normalisation length, and 0.0f when v was too short to
 * normalise. ON THAT PATH v IS LEFT EXACTLY AS IT WAS -- this function does NOT substitute a safe
 * axis. Every caller must therefore handle the 0 return itself; mergeAttrs does, by keeping the
 * survivor's attribute. Leaving a zero vector in v is what put a literal (0,0,0) normal into the
 * vertex buffer and produced NaN in the normal G-buffer layer. */
inline float nrm3(float* v) {
    const double l = std::sqrt((double)v[0] * v[0] + (double)v[1] * v[1] + (double)v[2] * v[2]);
    /* [QEM A10] NaN-SAFE: `l < 1e-20` is FALSE for NaN, so a NaN vector used to be "normalised" and shipped
     * (the aa9088e9 class). Negated form: anything not provably long enough is refused. */
    if (!(l >= 1e-20)) return 0.0f;
    v[0] = (float)(v[0] / l); v[1] = (float)(v[1] / l); v[2] = (float)(v[2] / l);
    return (float)l;
}

/* Merge a (survivor) and b at position p. SKINNING IS BLENDED, NOT COPIED: the R7.1 weld copied
 * the representative's jointIndices/jointWeights verbatim, so verts from different joints followed
 * one vertex's bones and the span between them tore open when a limb bent (the measured
 * cross-joint tear). Here the two influence sets are unioned and renormalised over the best 4, so
 * a collapsed edge keeps a weighted blend of both endpoints' bones. */
void mergeAttrs(const SkinnedPBRVertex& a, const SkinnedPBRVertex& b, const V3& p,
                SkinnedPBRVertex& out, SimplifyStats& st) {
    out = a;
    out.pos[0] = (float)p.x; out.pos[1] = (float)p.y; out.pos[2] = (float)p.z;

    /* [QEM A10] ATTRIBUTES AT THE EXECUTED POSITION. Every blended attribute is interpolated at t, the
     * parameter of p's projection onto the edge a->b (clamped to [0,1]; NaN -> 0), instead of at the
     * midpoint: the position is the Q-optimal point, and a midpoint UV under it made textures swim. t = 0 at
     * a's position and 1 at b's, so an endpoint collapse keeps that endpoint's attributes exactly. */
    double t = 0.5;
    {
        const V3 pa = v3of(a.pos), pb = v3of(b.pos), ab = pb - pa;
        const double l2 = dot(ab, ab);
        if (l2 > 1e-30) t = dot(p - pa, ab) / l2;
        if (!(t >= 0.0)) t = 0.0;
        if (t > 1.0) t = 1.0;
    }
    const float tb = (float)t, ta = 1.0f - tb;

    /* R93q DEGENERATE-MERGE GUARD + FOLD WITNESS. See SimplifyStats in mesh_simplify.h.
     * The blend is built in a TEMP and committed ONLY if it could actually be normalised. nrm3()
     * returns 0 and leaves its argument untouched when the length is not provably >= 1e-20 -- the
     * antiparallel case and (since A10) NaN. The survivor's own normal/tangent is kept instead: always a real
     * unit vector. (Opposed normals no longer reach here in practice: the cluster normal guard refuses them.) */
    {
        float nn[3];
        for (int i = 0; i < 3; ++i) nn[i] = a.normal[i] * ta + b.normal[i] * tb;
        /* witness only -- no branch below depends on it */
        if ((double)a.normal[0] * b.normal[0] + (double)a.normal[1] * b.normal[1] +
            (double)a.normal[2] * b.normal[2] < 0.0) ++st.normalMergeOpposed;
        if (nrm3(nn) > 0.0f) { for (int i = 0; i < 3; ++i) out.normal[i] = nn[i]; }
        else                 { ++st.normalMergeDegenerate; }   /* out.normal is still a.normal */
    }
    for (int i = 0; i < 2; ++i) out.texCoord[i] = a.texCoord[i] * ta + b.texCoord[i] * tb;
    {
        /* [QEM A10] the handedness sign tangent[3] is the SURVIVOR's, never averaged: an average of +1 and -1
         * is 0, a zero bitangent (the tangent-space twin of the 05cea413 zero normal). */
        float tg[4];
        for (int i = 0; i < 3; ++i) tg[i] = a.tangent[i] * ta + b.tangent[i] * tb;
        tg[3] = a.tangent[3];
        if (nrm3(tg) > 0.0f) { for (int i = 0; i < 4; ++i) out.tangent[i] = tg[i]; }
        else                 { ++st.tangentMergeDegenerate; }  /* out.tangent is still a.tangent */
    }
    for (int i = 0; i < 4; ++i) {
        const double c = (double)a.color[i] * ta + (double)b.color[i] * tb;
        out.color[i] = (uint8_t)std::min(255.0, std::max(0.0, std::floor(c + 0.5)));
    }

    /* Union the skinning influences, weighted by (1-t, t), keep the strongest 4, renormalise. An endpoint
     * whose weight in the blend is exactly 0 contributes no influences at all. */
    uint32_t ji[8]; double jw[8]; int n = 0;
    if (ta > 0.0f)
        for (int k = 0; k < 4; ++k) {
            if (a.jointWeights[k] > 0.0f) { ji[n] = a.jointIndices[k]; jw[n] = (double)a.jointWeights[k] * ta; ++n; }
        }
    if (tb > 0.0f)
        for (int k = 0; k < 4; ++k) {
            if (b.jointWeights[k] <= 0.0f) continue;
            bool merged = false;
            for (int j = 0; j < n; ++j) {
                if (ji[j] == b.jointIndices[k]) { jw[j] += (double)b.jointWeights[k] * tb; merged = true; break; }
            }
            if (!merged && n < 8) { ji[n] = b.jointIndices[k]; jw[n] = (double)b.jointWeights[k] * tb; ++n; }
        }
    /* R7.2 WITNESS (round 40): the union above is drawn ONLY from a.jointIndices / b.jointIndices, so
     * every slot that can reach the output is already present at one of the two endpoints. Record the
     * union size and whether the top-4 truncation fired -- this is what makes "the operator cannot grow
     * the referenced-slot set" a COUNTED fact instead of a second reading of the same code. */
    if ((uint64_t)n > st.jointUnionMax) st.jointUnionMax = (uint64_t)n;
    if (n > 4) ++st.jointUnionGt4;
    if (n > 0) {
        int ord[8]; for (int i = 0; i < n; ++i) ord[i] = i;
        std::sort(ord, ord + n, [&](int x, int y) { return jw[x] > jw[y]; });
        double sum = 0.0;
        const int keep = n < 4 ? n : 4;
        for (int i = 0; i < keep; ++i) sum += jw[ord[i]];
        if (sum <= 0.0) sum = 1.0;
        for (int i = 0; i < 4; ++i) {
            if (i < keep) {
                out.jointIndices[i] = ji[ord[i]];
                out.jointWeights[i] = (float)(jw[ord[i]] / sum);
            } else {
                out.jointIndices[i] = 0;
                out.jointWeights[i] = 0.0f;
            }
        }
        /* R7.2 WITNESS: (1) no output slot may be absent from the union, (2) the kept weights must still
         * sum to 1 -- the weld's guarantee is that artist weights are already clamp+normalised, so
         * blending must preserve that rather than swap the cross-joint tear for a collapse-to-zero. */
        double wsum = 0.0;
        for (int i = 0; i < 4; ++i) {
            if (out.jointWeights[i] <= 0.0f) continue;
            wsum += (double)out.jointWeights[i];
            bool known = false;
            for (int j = 0; j < n; ++j) if (ji[j] == out.jointIndices[i]) { known = true; break; }
            if (!known) ++st.jointAlienRefs;
        }
        if (wsum <= 0.999 || wsum > 1.001) ++st.jointWeightSumBad;
    }
}

/* ------------------------------------------------------------------ heap entry */
struct Entry {
    /* [QEM A1/A7] PRIMARY KEY = the collapse's MAXIMUM distance to the original planes of both clusters,
     * at its best legal candidate position (metres; values below kFlatErr read as exactly 0 so coplanar
     * collapses tie and fall to the secondary key). Because plane lists only GROW, this key is a LOWER
     * BOUND on the entry's fresh error: that is what lets the loop break on the heap minimum.
     * SECONDARY KEY = the accumulated area-weighted quadric cost + the global-area barrier (the previous
     * sole priority), ordering the coplanar ties. */
    double   cost;
    double   cost2;
    int32_t  u, v;
    /* TOPOLOGY EPOCH, not per-vertex version stamps. The only thing this entry CACHES is the link
     * legality + a priority. Legality depends on the 1-rings of both endpoints, and a collapse moves
     * the 1-rings of its NEIGHBOURS too -- so per-endpoint versions cannot express staleness (bumping
     * the whole ring instead cost a full re-cost of dozens of entries per collapse). A single global
     * epoch says "the topology moved", and on pop we re-run the CHEAP allocation-free link test and
     * keep the stale cost purely as a heap PRIORITY. Position and guards are re-derived from scratch
     * at commit time, so a stale priority cannot affect correctness. */
    uint32_t epoch;
    /* [QEM A7] the endpoints' vver at creation (see Simp::vver). */
    uint32_t vu, vv;
};
/* [TIEBREAK, kOpVersion 5, lane M 10-10, Envy c597a5] TOTAL order (cost, cost2, u, v, epoch, vu, vv). With (cost, cost2)
 * alone, equal-key entries popped in whatever order the binary heap's push history left them, so the collapse sequence
 * depended on insertion order as well as on content. Lower (u, v) pops first; of two twins of one edge the fresher epoch
 * pops first (the stale one is re-validated anyway). Gate: lanes/lane-M_TIEBREAK_K5_2026-10-10.md (its reversed-(u, v)
 * NEGCTL lived only in the gate build). */
struct EntryGreater {
    bool operator()(const Entry& a, const Entry& b) const {
        if (a.cost != b.cost) return a.cost > b.cost;
        if (a.cost2 != b.cost2) return a.cost2 > b.cost2;
        if (a.u != b.u) return a.u > b.u;
        if (a.v != b.v) return a.v > b.v;
        if (a.epoch != b.epoch) return a.epoch < b.epoch;
        if (a.vu != b.vu) return a.vu > b.vu;
        return a.vv > b.vv;
    }
};
/* Errors at or below this are coplanar-to-rounding: 0.1 micron, four orders below one pixel at any band
 * distance in use (1 px at 19 m is ~2 cm at 1080p). Treating them as 0 makes flat collapses TIE, so the
 * secondary key (quadric + area barrier) orders them instead of float noise. */
constexpr double kFlatErr = 1.0e-7;
using Heap = std::priority_queue<Entry, std::vector<Entry>, EntryGreater>;

/* [review F7 / QEM A12] THE STATS ARE PER THREAD, END TO END. They used to be copied into a process
 * global (g_statsStore) at the end of every run and simplify_last_stats() returned that global -- so
 * with 2+ decode workers (meshCreateDecodeSem, default 2) makeBand's topology self-gate could read
 * ANOTHER mesh's topologyViolation and ship a violating band or refuse a clean one. Now the run writes
 * a thread_local store and simplify_last_stats() returns this thread's own last run. */
thread_local SimplifyStats  t_statsStore;
thread_local SimplifyStats* t_stats = nullptr;
thread_local bool (*t_cancel)() = nullptr;   /* [BUDGET] simplify_set_cancel */

/* Diagnostic switch for the topology invariant: verify chi / boundary / non-manifold after EVERY
 * collapse and print the first collapse that breaks invariance, with its full local state. O(F) per
 * collapse, so it is for investigation only. Default OFF. */
inline bool simplifyVerifyEnabled() {
    static const bool e = [] {
        const char* s = og_getenv("OPENGIRL_SIMPLIFY_VERIFY");
        return s && s[0] == '1' && s[1] == '\0';
    }();
    return e;
}

} /* namespace */

const SimplifyStats& simplify_last_stats() {
    static const SimplifyStats empty;
    return t_stats ? *t_stats : empty;
}
void simplify_set_cancel(bool (*pred)()) { t_cancel = pred; }   /* [BUDGET] this thread only */
bool simplify_cancel_poll() { return t_cancel && t_cancel(); }  /* [BUDGET] */

/* ------------------------------------------------------------------ the operator */
uint32_t simplify_qem_to_tri_target(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    uint32_t                             targetTris,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    const SimplifyParams&                params)
{
    outVerts.clear(); outIdx.clear(); outRangeStarts.clear(); outRangeCounts.clear();
    if (params.seamsTogether) {   /* [SEAMS TOGETHER] off by default: another operator, and nothing below runs */
        t_statsStore = SimplifyStats();
        t_stats = &t_statsStore;
        if (params.phases || params.recordSteps || params.survivorVerbatim) return 0;
        return simplify_seams_to_tri_target(inVerts, inIdx, rangeStarts, rangeCounts, rangeCount, targetTris,
                                            outVerts, outIdx, outRangeStarts, outRangeCounts, params, t_statsStore);
    }
    /* [QEM SEQUENCE] a MUTABLE copy: a phased run relaxes the guards between phases (SimplifyParams::phases). */
    SimplifyParams P = params;
    SimplifyStats& stats = t_statsStore;   /* [F7] this thread's store, reset for this run */
    stats = SimplifyStats();
    t_stats = &stats;

    const int64_t nv = (int64_t)inVerts.size();
    const int64_t ntri = (int64_t)inIdx.size() / 3;
    if (nv < 4 || ntri < 1 || nv > 65535) return 0;
    /* [QEM NON-FINITE 2026-09-22] REFUSE non-finite input up front (property suite: one NaN position disables every
     * guard around it -- a band 85x over budget certified at 0). Every float of every REFERENCED vertex (position,
     * normal, UV, tangent, joint weights) must be finite; otherwise count them and return 0: no band, the caller
     * draws HIGH (which carries the same input, so nothing new is drawn wrong). */
    {
        std::vector<uint8_t> seenNF((size_t)nv, 0);
        for (size_t k = 0; k < inIdx.size(); ++k) {
            const uint16_t x = inIdx[k];
            if ((int64_t)x >= nv || seenNF[x]) continue;
            seenNF[x] = 1;
            const SkinnedPBRVertex& r = inVerts[x];
            bool ok = true;
            for (int c = 0; c < 3; ++c) ok = ok && std::isfinite(r.pos[c]) && std::isfinite(r.normal[c]);
            for (int c = 0; c < 2; ++c) ok = ok && std::isfinite(r.texCoord[c]);
            for (int c = 0; c < 4; ++c) ok = ok && std::isfinite(r.tangent[c]) && std::isfinite(r.jointWeights[c]);
            if (!ok) ++stats.nonFiniteInput;
        }
        if (stats.nonFiniteInput > 0) return 0;
    }
    if (targetTris < 4) targetTris = 4;
    stats.targetTris = targetTris;
    stats.trisIn = (uint64_t)ntri;

    Simp s;
    s.pos.resize(nv);
    s.vtx = inVerts;
    s.vAlive.assign(nv, 1);
    s.vtri.assign(nv, {});
    s.quad.assign(nv, Quad());
    s.tri.resize(ntri);
    s.triAlive.assign(ntri, 1);
    s.triRange.assign(ntri, 0);
    for (int64_t i = 0; i < nv; ++i) s.pos[i] = v3of(inVerts[i].pos);

    /* ---- load faces, assign ranges, build vertex->face incidence ---- */
    const uint32_t nRanges = (rangeCount == 0 || !rangeStarts || !rangeCounts) ? 1u : rangeCount;
    int64_t t = 0;
    for (uint32_t r = 0; r < nRanges; ++r) {
        int64_t b = 0, e = (int64_t)inIdx.size();
        if (nRanges != 1 || (rangeStarts && rangeCounts)) {
            b = (int64_t)(rangeStarts[r] < 0 ? 0 : rangeStarts[r]);
            int64_t c = (int64_t)(rangeCounts[r] < 0 ? 0 : rangeCounts[r]);
            e = b + c; if (e > (int64_t)inIdx.size()) e = (int64_t)inIdx.size();
        }
        for (int64_t k = b; k + 2 < e; k += 3, ++t) {
            if (t >= ntri) break;
            const int32_t a = inIdx[k], bb = inIdx[k + 1], cc = inIdx[k + 2];
            s.tri[t] = { a, bb, cc };
            s.triRange[t] = (int32_t)r;
            /* [review D2] an index past the vertex array would write s.vtri out of bounds: the face stays dead (like a
             * degenerate one) and carries in-range indices, so no later loop over s.tri can read past nv either. */
            if ((int64_t)a >= nv || (int64_t)bb >= nv || (int64_t)cc >= nv) { s.tri[t] = { 0, 0, 0 }; s.triAlive[t] = 0; continue; }
            if (a == bb || bb == cc || a == cc) { s.triAlive[t] = 0; continue; }
            s.vtri[a].push_back((int)t);
            s.vtri[bb].push_back((int)t);
            s.vtri[cc].push_back((int)t);
        }
        /* Any face not reached (malformed range table) stays dead and is never emitted. */
    }
    for (int64_t i = t; i < ntri; ++i) s.triAlive[i] = 0;
    s.aliveTris = 0;
    for (int64_t i = 0; i < ntri; ++i) if (s.triAlive[i]) ++s.aliveTris;
    if (s.aliveTris < 4) return 0;

    /* ---- boundary vertices (those incident to an edge with exactly one face) ----
     * Computed ONCE from the input. This is still sound now that boundary edges may be collapsed: a
     * surviving boundary vertex keeps exactly the boundary degree it had (a rim collapse hands u the
     * far endpoint's rim edge in place of the one it lost), and an interior collapse only ever ADDS
     * v's rim edges to u -- both accounted by the vbndCnt update at commit. No collapse can CREATE a
     * boundary edge where there was none, so an interior vertex never silently becomes a rim vertex. */
    s.vBoundary.assign(nv, 0);
    s.vbndCnt.assign(nv, 0);
    {
        std::unordered_map<uint64_t, int> ec;   /* [SPEED 09-23] hashed: only counts are used */
        ec.reserve((size_t)ntri * 2);
        for (int64_t f = 0; f < ntri; ++f) {
            if (!s.triAlive[f]) continue;
            for (int k = 0; k < 3; ++k) {
                int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                if (a == b) continue;
                if (a > b) std::swap(a, b);
                ec[((uint64_t)(uint32_t)a << 32) | (uint32_t)b]++;
            }
        }
        for (const auto& kv : ec) {
            if (kv.second == 1) {
                const int32_t a = (int32_t)(kv.first >> 32), b = (int32_t)(uint32_t)kv.first;
                s.vBoundary[a] = 1;
                s.vBoundary[b] = 1;
                if (s.vbndCnt[a] < 255) ++s.vbndCnt[a];
                if (s.vbndCnt[b] < 255) ++s.vbndCnt[b];
            }
        }
    }
    s.mark.assign(nv, 0);
    s.stamp = 0;

    /* ---- input surface area, seeding the global integral constraint (G2b) ---- */
    double areaIn = 0.0, curArea = 0.0;
    for (int64_t f = 0; f < ntri; ++f) {
        if (!s.triAlive[f]) continue;
        const V3 &A = s.pos[s.tri[f][0]], &B = s.pos[s.tri[f][1]], &C = s.pos[s.tri[f][2]];
        areaIn += 0.5 * len(cross(B - A, C - A));
    }
    curArea = areaIn;

    /* ---- topology invariant tracking (see simplifyVerifyEnabled) ---- */
    auto meshInvariants = [&](double& chi, int64_t& bnd, int64_t& nm, int64_t& faces) {
        std::unordered_map<uint64_t, int> ec;   /* [SPEED 09-23] hashed: counts only */
        std::unordered_set<int32_t> used;
        ec.reserve((size_t)ntri * 2);
        faces = 0;
        for (int64_t f = 0; f < ntri; ++f) {
            if (!s.triAlive[f]) continue;
            ++faces;
            for (int k = 0; k < 3; ++k) {
                int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                used.insert(a);
                if (a == b) continue;
                if (a > b) std::swap(a, b);
                ec[((uint64_t)(uint32_t)a << 32) | (uint32_t)b]++;
            }
        }
        bnd = 0; nm = 0;
        for (const auto& kv : ec) {
            if (kv.second == 1) ++bnd; else if (kv.second > 2) ++nm;
        }
        chi = (double)used.size() - (double)ec.size() + (double)faces;
    };
    double inChi = 0; int64_t inBnd = 0, inNm = 0, inFaces = 0;
    meshInvariants(inChi, inBnd, inNm, inFaces);

    /* ---- quadrics from face planes, area-weighted (G2 in its soft form) ---- */
    for (int64_t f = 0; f < ntri; ++f) {
        if (!s.triAlive[f]) continue;
        const V3 &A = s.pos[s.tri[f][0]], &B = s.pos[s.tri[f][1]], &C = s.pos[s.tri[f][2]];
        V3 n = cross(B - A, C - A);
        const double area2 = len(n);
        if (area2 < 1e-30) continue;
        n = n * (1.0 / area2);
        const double d = -dot(n, A);
        const double area = 0.5 * area2;
        for (int k = 0; k < 3; ++k) s.quad[s.tri[f][k]].addPlane(n, d, area);
    }

    /* ---- [QEM A1/A7] original plane table + per-vertex plane lists (the MAX error metric) ---- */
    s.vpl.assign(nv, {});
    s.faceN0.assign((size_t)ntri, V3{});
    for (int64_t f = 0; f < ntri; ++f) {
        if (!s.triAlive[f]) continue;
        const V3 &A = s.pos[s.tri[f][0]], &B = s.pos[s.tri[f][1]], &C = s.pos[s.tri[f][2]];
        const V3 n = cross(B - A, C - A); const double l = len(n);
        if (l > 1e-30) s.faceN0[(size_t)f] = n * (1.0 / l);
    }
    s.vver.assign(nv, 0u);
    s.cmem.assign(nv, {});
    for (int64_t i = 0; i < nv; ++i) s.cmem[i].push_back((int32_t)i);
    s.planes.reserve((size_t)ntri);
    s.afield.reserve((size_t)ntri);
    s.hasAttr.reserve((size_t)ntri);
    /* [QEM ATTR] UV-degenerate faces (all three UVs ~equal: the face samples one texel) get the CAP scale: a UV
     * shift of one texel of a 1024 map there reads as a slide of the whole mesh diagonal, i.e. it is refused. */
    double meshDiag = 0.0;
    {
        V3 lo = s.pos[0], hi = s.pos[0];
        for (int64_t i = 1; i < nv; ++i) {
            lo.x = std::min(lo.x, s.pos[i].x); lo.y = std::min(lo.y, s.pos[i].y); lo.z = std::min(lo.z, s.pos[i].z);
            hi.x = std::max(hi.x, s.pos[i].x); hi.y = std::max(hi.y, s.pos[i].y); hi.z = std::max(hi.z, s.pos[i].z);
        }
        meshDiag = len(hi - lo);
    }
    const double uvScaleCap = std::max(meshDiag, 1e-6) * 1024.0;
    for (int64_t f = 0; f < ntri; ++f) {
        if (!s.triAlive[f]) continue;
        const V3 &A = s.pos[s.tri[f][0]], &B = s.pos[s.tri[f][1]], &C = s.pos[s.tri[f][2]];
        V3 n = cross(B - A, C - A);
        const double area2 = len(n);
        if (area2 < 1e-30) continue;          /* a degenerate face has no plane; it constrains nothing */
        n = n * (1.0 / area2);
        const int32_t pid = (int32_t)s.planes.size();
        s.planes.push_back({ n.x, n.y, n.z, -dot(n, A) });
        for (int k = 0; k < 3; ++k) s.vpl[s.tri[f][k]].push_back(pid);
        /* [QEM ATTR] affine attribute fields over this face: g lies in the face plane, g.e1 = da1, g.e2 = da2. */
        Simp::AttrField af{};
        bool ok = false;
        {
            const V3 e1 = B - A, e2 = C - A;
            const double g11 = dot(e1, e1), g12 = dot(e1, e2), g22 = dot(e2, e2);
            const double det = g11 * g22 - g12 * g12;
            if (det > 1e-40) {
                const SkinnedPBRVertex& r0 = inVerts[(size_t)s.tri[f][0]];
                const SkinnedPBRVertex& r1 = inVerts[(size_t)s.tri[f][1]];
                const SkinnedPBRVertex& r2 = inVerts[(size_t)s.tri[f][2]];
                auto field = [&](double a0, double a1, double a2, double* g, double& c) {
                    const double d1 = a1 - a0, d2 = a2 - a0;
                    const double al = (d1 * g22 - d2 * g12) / det, be = (d2 * g11 - d1 * g12) / det;
                    const V3 gv = e1 * al + e2 * be;
                    g[0] = gv.x; g[1] = gv.y; g[2] = gv.z;
                    c = a0 - dot(gv, A);
                };
                field(r0.texCoord[0], r1.texCoord[0], r2.texCoord[0], af.gu, af.cu);
                field(r0.texCoord[1], r1.texCoord[1], r2.texCoord[1], af.gv, af.cv);
                for (int ch = 0; ch < 3; ++ch) field(r0.normal[ch], r1.normal[ch], r2.normal[ch], af.gn[ch], af.cn[ch]);
                const double du1 = (double)r1.texCoord[0] - r0.texCoord[0], dv1 = (double)r1.texCoord[1] - r0.texCoord[1];
                const double du2 = (double)r2.texCoord[0] - r0.texCoord[0], dv2 = (double)r2.texCoord[1] - r0.texCoord[1];
                const double areaUv = 0.5 * std::fabs(du1 * dv2 - du2 * dv1);
                const double areaW = 0.5 * area2;
                af.uvScale = (areaUv > 1e-14) ? std::min(std::sqrt(areaW / areaUv), uvScaleCap) : uvScaleCap;
                ok = std::isfinite(af.cu) && std::isfinite(af.cv) && std::isfinite(af.uvScale);
            }
        }
        s.afield.push_back(af);
        s.hasAttr.push_back(ok ? 1 : 0);
    }
    /* [QEM A5] BOUNDARY CONSTRAINT PLANES: for every open-boundary edge (a,b) of face f, the plane through the
     * edge perpendicular to f. Appended after every face plane, so each vertex list stays sorted. */
    if (P.boundaryPlanes) {
        std::unordered_map<uint64_t, int> ecnt;     /* [SPEED 09-23] hashed: counts and lookups only */
        std::unordered_map<uint64_t, int> efirst;   /* [QEM FOLD] first face of each edge */
        ecnt.reserve((size_t)ntri * 2); efirst.reserve((size_t)ntri * 2);
        auto ekey = [](int32_t a, int32_t b) { return ((uint64_t)(uint32_t)std::min(a, b) << 32) | (uint32_t)std::max(a, b); };
        for (int64_t f = 0; f < ntri; ++f) {
            if (!s.triAlive[f]) continue;
            for (int k = 0; k < 3; ++k) {
                int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                if (a > b) std::swap(a, b);
                if (ecnt[ekey(a, b)]++ == 0) efirst[ekey(a, b)] = (int)f;
            }
        }
        /* [QEM FOLD 2026-09-22] FOLD EDGES get the same perpendicular constraint planes as boundary edges. An interior
         * edge whose two faces' normals are nearly OPPOSITE (a zero-thickness fold: the rim of a thin double-sided
         * shell, a folded hem) has both face planes almost coplanar, so the plane quadrics price sliding or cutting
         * the fold at ~0 -- the property suite's thinshell pillow lost a 59 mm corner certified at 0.5 mm. */
        auto unitNormal = [&](int f, V3& n) {
            const V3 &A = s.pos[s.tri[f][0]], &B = s.pos[s.tri[f][1]], &C = s.pos[s.tri[f][2]];
            n = cross(B - A, C - A);
            const double l = len(n);
            if (l < 1e-30) return false;
            n = n * (1.0 / l);
            return true;
        };
        auto isFold = [&](int f, int32_t a, int32_t b) {
            if (!P.foldPlanes) return false;
            const uint64_t key = ekey(a, b);
            if (ecnt[key] != 2) return false;
            int g = efirst[key];
            if (g == f) {   /* find the other face of this edge */
                g = -1;
                for (int h : s.vtri[a]) if (h != f && s.triAlive[h] && (s.tri[h][0] == b || s.tri[h][1] == b || s.tri[h][2] == b)) { g = h; break; }
                if (g < 0) return false;
            }
            V3 n1, n2;
            if (!unitNormal(f, n1) || !unitNormal(g, n2)) return false;
            return dot(n1, n2) < P.foldCos;
        };
        for (int64_t f = 0; f < ntri; ++f) {
            if (!s.triAlive[f]) continue;
            const V3 &A = s.pos[s.tri[f][0]], &B = s.pos[s.tri[f][1]], &C = s.pos[s.tri[f][2]];
            V3 nf = cross(B - A, C - A);
            const double l2 = len(nf);
            if (l2 < 1e-30) continue;
            nf = nf * (1.0 / l2);
            for (int k = 0; k < 3; ++k) {
                const int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                const int ec = ecnt[ekey(a, b)];
                if (ec != 1 && !(ec == 2 && isFold((int)f, a, b))) continue;
                if (ec == 2) ++stats.foldPlanesIn;
                const V3 e = s.pos[b] - s.pos[a];
                V3 m = cross(e, nf);
                const double lm = len(m);
                if (lm < 1e-30) continue;
                m = m * (1.0 / lm);
                const double dd = -dot(m, s.pos[a]);
                const int32_t pid = (int32_t)s.planes.size();
                s.planes.push_back({ m.x, m.y, m.z, dd });
                s.afield.push_back(Simp::AttrField{});   /* [QEM ATTR] a boundary plane carries no attributes */
                s.hasAttr.push_back(0);
                s.vpl[a].push_back(pid);
                s.vpl[b].push_back(pid);
                const double w = 10.0 * dot(e, e);
                s.quad[a].addPlane(m, dd, w);
                s.quad[b].addPlane(m, dd, w);
                ++stats.boundaryPlanesIn;
            }
        }
    }
    /* [QEM A5] SEAM VERTICES: boundary vertices sharing a 1-micron position cell with another vertex. */
    s.vSeam.assign(nv, 0);
    s.vTwin.assign(nv, -1);
    if (P.lockSeams) {
        std::map<std::array<long long, 3>, int> cell;
        std::map<std::array<long long, 3>, int32_t> firstOf;
        auto keyOf = [&](int64_t i) {
            return std::array<long long, 3>{ (long long)std::llround(s.pos[i].x * 1.0e6),
                                             (long long)std::llround(s.pos[i].y * 1.0e6),
                                             (long long)std::llround(s.pos[i].z * 1.0e6) };
        };
        for (int64_t i = 0; i < nv; ++i) {
            if (s.vtri[i].empty()) continue;
            const auto k = keyOf(i);
            if (cell[k]++ == 0) firstOf[k] = (int32_t)i;
        }
        for (int64_t i = 0; i < nv; ++i) {
            if (!s.vBoundary[i] || s.vtri[i].empty()) continue;
            const auto k = keyOf(i);
            const int n = cell[k];
            if (n >= 2) { s.vSeam[i] = 1; ++stats.seamVertsIn; }
            /* [QEM A5 part 2] exactly two wedges, both boundary: they are each other's TWIN. */
            if (n == 2) {
                const int32_t f0 = firstOf[k];
                const int32_t other = (f0 == (int32_t)i) ? -1 : f0;
                if (other >= 0 && s.vBoundary[other]) { s.vTwin[i] = other; s.vTwin[other] = (int32_t)i; }
            }
        }
    }
    /* MAX distance from each of n candidate positions to every original plane absorbed by u's and v's
     * clusters -- one pass over the two lists for all candidates (each plane is loaded once). */
    /* [QEM ATTR] ...and, for each candidate's EMITTED attributes (uv[i], nrm[i]), the MAX texture slide in metres
     * (|uv - UV_f(p)| * uvScale_f) and the MAX normal deviation (chord |n - N_f(p)|) over every face field of both
     * clusters. geo = plane distance only; slide = texture slide; nerr = normal chord. */
    bool uvOn = P.uvSlide;              /* not const: a phase switch re-derives these (applyPhase) */
    bool nOn = P.normalTol > 0.0;
    auto errMaxAtN = [&](int32_t u, int32_t v, const V3* p, int n, const float (*uv)[2], const float (*nrm)[3],
                         double* geo, double* slide, double* nerr) {
        double m[4] = { 0.0, 0.0, 0.0, 0.0 }, sl[4] = { 0.0, 0.0, 0.0, 0.0 }, ne[4] = { 0.0, 0.0, 0.0, 0.0 };
        for (int pass = 0; pass < 2; ++pass) {
            const std::vector<int32_t>& L = pass ? s.vpl[v] : s.vpl[u];
            for (int32_t id : L) {
                const Simp::Plane& P = s.planes[(size_t)id];
                const bool attr = (uvOn || nOn) && s.hasAttr[(size_t)id];
                const Simp::AttrField* F = attr ? &s.afield[(size_t)id] : nullptr;
                for (int i = 0; i < n; ++i) {
                    const double x = p[i].x, y = p[i].y, z = p[i].z;
                    const double dd = std::fabs(P.nx * x + P.ny * y + P.nz * z + P.d);
                    if (dd > m[i]) m[i] = dd;
                    if (!F) continue;
                    if (uvOn) {
                        const double du = (double)uv[i][0] - (F->gu[0] * x + F->gu[1] * y + F->gu[2] * z + F->cu);
                        const double dv = (double)uv[i][1] - (F->gv[0] * x + F->gv[1] * y + F->gv[2] * z + F->cv);
                        const double sd = F->uvScale * std::sqrt(du * du + dv * dv);
                        if (sd > sl[i]) sl[i] = sd;
                    }
                    if (nOn) {
                        double q = 0.0;
                        for (int ch = 0; ch < 3; ++ch) {
                            const double dn = (double)nrm[i][ch] -
                                (F->gn[ch][0] * x + F->gn[ch][1] * y + F->gn[ch][2] * z + F->cn[ch]);
                            q += dn * dn;
                        }
                        if (q > ne[i]) ne[i] = q;
                    }
                }
            }
        }
        for (int i = 0; i < n; ++i) {
            geo[i] = (m[i] <= kFlatErr) ? 0.0 : m[i];
            slide[i] = (sl[i] <= kFlatErr) ? 0.0 : sl[i];
            nerr[i] = std::sqrt(ne[i]);
        }
    };

    /* ------------------------------------------------------------------ helpers */
    auto faceHas = [&](int f, int32_t x) {
        return s.tri[f][0] == x || s.tri[f][1] == x || s.tri[f][2] == x;
    };

    /* ---------------------------------------------------------------- PINCHED VERTICES
     * Count the connected components of the face fan around x, where two faces are joined if they
     * share an EDGE AT x. One component = a single fan (a cycle if x is interior, an arc if x is on
     * the rim). TWO OR MORE = a pinch: two sheets meeting at one vertex.
     *
     * WHY THIS IS THE MISSING GUARD. A pinched vertex passes every EDGE-based manifoldness test --
     * every edge still has at most two faces -- so meshInvariants reports nm = 0 and the input is
     * treated as manifold. But its LINK IS TWO CYCLES, and the link condition
     * (N(u) cap N(v) == the opposite vertices) is only SUFFICIENT when the link is a single cycle.
     * Collapsing an edge at a pinched vertex can therefore SPLIT one surface into two or MERGE two
     * into one, and chi moves.
     *
     * MEASURED, and this is exactly the signature: a manifold-reporting engine input (in nm = 0) came
     * out `chi 3344 vs in 3346` with the boundary predicted EXACTLY and nothing becoming non-manifold,
     * reproducing with the rim rule completely off. The half-edge work on this same corpus
     * independently measures 16,345 pinched refusals. So this is the real cause, not a guess.
     *
     * Computed ONCE from the input and treated as invariant, for the same reason the boundary flag is:
     * a collapse taken under the link condition with both endpoints single-fan UNIONs two fans into
     * one -- that is precisely what "no shared neighbour beyond the opposites" buys -- so it cannot
     * CREATE a pinch. It can only ever meet one that was already there, and that is now refused. */
    /* R92: `capHit` reports that the fixed 96-face / 192-edge ceiling was reached, i.e. this call
     * measured a TRUNCATED configuration. A truncated fan can report >1 component for a vertex that
     * is a single fan, so a capped call is never evidence of a pinch -- see fanComponentsExact. */
    auto fanComponents = [&](int32_t x, bool* capHit = nullptr) -> int {
        if (capHit) *capHit = false;
        int32_t faces[96];
        int nf = 0;
        for (int f : s.vtri[x]) {
            if (nf >= 96) break;
            if (!s.triAlive[f] || !faceHas(f, x)) continue;
            faces[nf++] = f;
        }
        if (nf <= 1) return nf;                    /* 0 or 1 face: a single, degenerate fan */
        int par[96];
        for (int i = 0; i < nf; ++i) par[i] = i;
        auto findRoot = [&](int i) -> int {
            while (par[i] != i) { par[i] = par[par[i]]; i = par[i]; }
            return i;
        };
        int comps = nf;
        int32_t edgeOther[192];
        int     edgeFirst[192];
        int     nEdge = 0;
        /* R92: the ceiling is a real limit, reachable on the corpus's largest meshes (46,013 faces).
         * An overflow used to be SILENT: the faces beyond 96 were dropped from the union-find and any
         * edge beyond 192 was never recorded, both of which inflate `comps` and can turn a single fan
         * into a reported pinch. Flag it and let the exact path above decide. */
        int liveFaces = 0;
        for (int f : s.vtri[x]) if (s.triAlive[f] && faceHas(f, x)) ++liveFaces;
        if (liveFaces > 96 && capHit) *capHit = true;
        for (int i = 0; i < nf; ++i) {
            const int f = faces[i];
            for (int k = 0; k < 3; ++k) {
                const int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                if (a != x && b != x) continue;    /* only the two edges AT x */
                const int32_t o = (a == x) ? b : a;
                int slot = -1;
                for (int e = 0; e < nEdge; ++e) if (edgeOther[e] == o) { slot = e; break; }
                if (slot < 0) {
                    if (nEdge < 192) { edgeOther[nEdge] = o; edgeFirst[nEdge] = i; ++nEdge; }
                    else if (capHit) *capHit = true;
                } else {
                    const int ri = findRoot(i), rj = findRoot(edgeFirst[slot]);
                    if (ri != rj) { par[ri] = rj; --comps; }
                }
            }
        }
        return comps;
    };

    /* R92: the UNCAPPED form, used for every pinch CLAIM. No fixed ceiling means no truncation, so
     * `comps > 1` here is a genuine pinch and `comps == 1` proves a capped call's >1 was an artifact.
     * Allocation is proportional to the vertex's own fan, and this runs only where a capped call has
     * already reported >1 or where a pinch is being counted for the record -- not on the hot path. */
    auto fanComponentsExact = [&](int32_t x) -> int {
        std::vector<int32_t> faces;
        for (int f : s.vtri[x])
            if (s.triAlive[f] && faceHas(f, x)) faces.push_back(f);
        const int nf = (int)faces.size();
        if (nf <= 1) return nf;
        std::vector<int> par((size_t)nf);
        for (int i = 0; i < nf; ++i) par[i] = i;
        auto findRoot = [&](int i) -> int {
            while (par[i] != i) { par[i] = par[par[i]]; i = par[i]; }
            return i;
        };
        std::vector<int32_t> edgeOther;
        std::vector<int>     edgeFirst;
        edgeOther.reserve((size_t)nf * 2);
        edgeFirst.reserve((size_t)nf * 2);
        int comps = nf;
        for (int i = 0; i < nf; ++i) {
            const int f = faces[i];
            for (int k = 0; k < 3; ++k) {
                const int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                if (a != x && b != x) continue;
                const int32_t o = (a == x) ? b : a;
                int slot = -1;
                for (size_t e = 0; e < edgeOther.size(); ++e) if (edgeOther[e] == o) { slot = (int)e; break; }
                if (slot < 0) { edgeOther.push_back(o); edgeFirst.push_back(i); }
                else {
                    const int ri = findRoot(i), rj = findRoot(edgeFirst[(size_t)slot]);
                    if (ri != rj) { par[ri] = rj; --comps; }
                }
            }
        }
        return comps;
    };
    s.vPinched.assign(nv, 0);
    /* R92: a pinch CLAIM is only ever made from the uncapped measurement. `capHit` names the case the
     * 96-face ceiling used to hide: a high-valence single fan measured as >1 component purely because
     * its own fan was truncated. MAXFAN/MAXOUT/PINCHCAP are per-run witnesses, reset at the next run. */
    static long long s_r92MaxFan = 0, s_r92MaxOutComps = 0, s_r92PinchCapArtifacts = 0;
    s_r92MaxFan = 0; s_r92MaxOutComps = 0; s_r92PinchCapArtifacts = 0;
    {
        size_t maxFan = 0;
        for (int64_t i = 0; i < nv; ++i) {
            if (!s.vAlive[i]) continue;
            bool capHit = false;
            const int capped = fanComponents((int32_t)i, &capHit);
            if (capped <= 1) continue;                     /* one component stays one component */
            const int exact = fanComponentsExact((int32_t)i);
            size_t fan = 0;
            for (int f : s.vtri[i]) if (s.triAlive[f] && faceHas(f, (int32_t)i)) ++fan;
            if (fan > maxFan) maxFan = fan;
            if (capped > exact) {
                ++s_r92PinchCapArtifacts;
                if (simplifyVerifyEnabled()) std::printf("[SIMPLIFY-PINCH-CAP] INPUT-CLASSIFIED vertex=%lld fan=%zu capped=%d exact=%d%s\n",
                            (long long)i, fan, capped, exact, capHit ? " (96-face ceiling hit)" : "");
                if (simplifyVerifyEnabled()) std::fflush(stdout);
            }
            if (exact > 1) { s.vPinched[i] = 1; ++stats.pinchedVertsIn; }
        }
        s_r92MaxFan = (long long)maxFan;
        if (simplifyVerifyEnabled()) std::printf("[SIMPLIFY-PINCH-CAP] input pass: maxFan=%zu | cap-artifacts=%lld | pinchedVertsIn=%llu\n",
                    maxFan, s_r92PinchCapArtifacts, (unsigned long long)stats.pinchedVertsIn);
        if (simplifyVerifyEnabled()) std::fflush(stdout);
    }
    /* CRITICAL: BOTH u and v collapse to `np`. An earlier revision substituted only u, which left
     * v at its old position when evaluating v's surviving faces -- i.e. the flip, spike and area
     * guards were blind to exactly the geometry the collapse changes, and nothing got rejected. */
    auto posOf = [&](int32_t x, int32_t u, int32_t v, const V3& np) -> V3 {
        return (x == u || x == v) ? np : s.pos[x];
    };
    auto triAreaAt = [&](int f, int32_t u, int32_t v, const V3& np) {
        const V3 A = posOf(s.tri[f][0], u, v, np), B = posOf(s.tri[f][1], u, v, np), C = posOf(s.tri[f][2], u, v, np);
        return 0.5 * len(cross(B - A, C - A));
    };
    auto maxEdgeAt = [&](int f, int32_t u, int32_t v, const V3& np) {
        const V3 A = posOf(s.tri[f][0], u, v, np), B = posOf(s.tri[f][1], u, v, np), C = posOf(s.tri[f][2], u, v, np);
        return std::max(len(B - A), std::max(len(C - B), len(A - C)));
    };
    auto faceNormalAt = [&](int f, int32_t u, int32_t v, const V3& np) {
        const V3 A = posOf(s.tri[f][0], u, v, np), B = posOf(s.tri[f][1], u, v, np), C = posOf(s.tri[f][2], u, v, np);
        return cross(B - A, C - A);
    };
    /* "-1, -1" means "original positions", used for every BEFORE quantity. */
    const int32_t NO = -1;

    /* Running surface-area state for the GLOBAL integral constraint (G2b), declared and seeded
     * above: `areaIn` is the input area, `curArea` is maintained incrementally by exactly
     * dA = aAfter - aBefore on each committed collapse, so it is the true current area without an
     * O(F) rescan. */

    /* Guard evaluation for merging v into u at position np. Returns 0 = legal, else a rejection
     * code: 2 = patch area, 3 = flip/degenerate, 4 = spike, 5 = global area tolerance. */
    auto guardReason = [&](int32_t u, int32_t v, const V3& np,
                           std::vector<int>& survivors,
                           double* aBeforeOut, double* dAOut) -> int {
        /* `survivors` is caller-owned and REUSED: clear() retains capacity, so the steady state
         * performs no allocation. This is called up to 4x per candidate edge, so a fresh vector
         * here was one of the two dominant costs in the first profile. */
        survivors.clear();
        for (int f : s.vtri[u]) if (s.triAlive[f] && !faceHas(f, v)) survivors.push_back(f);
        for (int f : s.vtri[v]) if (s.triAlive[f] && !faceHas(f, u)) survivors.push_back(f);

        /* BEFORE covers every alive face incident to u or v, each counted EXACTLY ONCE. The faces
         * shared by u and v die in the collapse, so their area genuinely leaves the mesh and must
         * be counted here -- otherwise the global area servo tracks a number that is not the area. */
        double aBefore = 0.0, aAfter = 0.0;
        for (int f : s.vtri[u]) if (s.triAlive[f]) aBefore += triAreaAt(f, NO, NO, np);
        for (int f : s.vtri[v]) if (s.triAlive[f] && !faceHas(f, u)) aBefore += triAreaAt(f, NO, NO, np);

        for (int f : survivors) {
            /* G3: the surviving triangle must not invert or collapse. */
            const V3 nOld = faceNormalAt(f, NO, NO, np);
            const V3 nNew = faceNormalAt(f, u, v, np);
            const double lOld = len(nOld), lNew = len(nNew);
            if (lNew < 1e-18) return 3;
            /* [QEM A11] rotation bound acos(flipCosMin), not 90 degrees. The 0.0 floor keeps a flipped face
             * refused even if a caller configures a negative bound. */
            if (lOld > 1e-18 && dot(nOld, nNew) <= std::max(0.0, P.flipCosMin) * lOld * lNew) return 3;
            /* [QEM P1 fix] CUMULATIVE: the face may not have turned more than acos(flipCosMin) from its OWN ORIGINAL normal.
             * The per-step bound above compares with the current face, so rotation accumulated over many collapses and
             * a coarse AGGRESSIVE band could stand a face on edge or invert it (property suite uvsphere_seam: 91 deg). */
            if (s.faceN0[(size_t)f].x != 0.0 || s.faceN0[(size_t)f].y != 0.0 || s.faceN0[(size_t)f].z != 0.0)
                if (dot(s.faceN0[(size_t)f], nNew) <= std::max(0.0, P.flipCosMin) * lNew) return 3;

            /* G4: no surviving edge may stretch past spikeK x its pre-collapse length. */
            const double mOld = maxEdgeAt(f, NO, NO, np);
            const double mNew = maxEdgeAt(f, u, v, np);
            if (mOld > P.minEdgeLen && mNew > P.spikeK * mOld) return 4;

            aAfter += triAreaAt(f, u, v, np);
        }
        /* G2a: bounded PATCH area change. */
        if (aBefore > 1e-18) {
            const double dev = std::fabs(aAfter - aBefore) / aBefore;
            if (dev > (double)P.areaSlack) return 2;
        }
        const double dA = aAfter - aBefore;
        /* G2b: the HARD GLOBAL constraint -- yeuph's integral criterion in enforceable form. The
         * running total may not leave the input area by more than areaTol. */
        if (areaIn > 1e-18) {
            const double err = (curArea + dA - areaIn) / areaIn;
            if (std::fabs(err) > P.areaTol) return 5;
        }
        if (aBeforeOut) *aBeforeOut = aBefore;
        if (dAOut) *dAOut = dA;
        return 0;
    };

    /* Cost of a legal candidate position: normalised quadric error, plus a BARRIER on the global
     * area error that is INERT near zero and dominant as the error approaches areaTol. That barrier
     * is what turns the operator into a servo on area: once collapsing starts to drift the
     * integral, the remaining (available) area-restoring collapses become the preferred ones. */
    auto costOf = [&](int32_t u, int32_t v, const V3& np, double aBefore, double dA) {
        Quad q = s.quad[u]; q.add(s.quad[v]);
        double c = q.eval(np) / (aBefore + 1e-12);
        if (areaIn > 1e-18) {
            const double err = (curArea + dA - areaIn) / areaIn;
            const double soft = P.areaBarrierStart * P.areaTol;
            const double ae = std::fabs(err);
            if (ae > soft) {
                const double t = (ae - soft) / std::max(P.areaTol - soft, 1e-12);
                c += P.areaBarrierWeight * t * t;
            }
        }
        return c;
    };

    /* G1: the LINK CONDITION, the interior-edge restriction, and the two BOUNDARY rules.
     *
     * The edge classes and what each boundary rule does about them:
     *   shared == 2  interior manifold edge. Removing an interior vertex is always topologically
     *                safe; removing a BOUNDARY vertex here (absorbing a rim vertex into an interior
     *                neighbour) is a policy choice, gated by allowBoundaryVertexRemoval.
     *   shared == 1  BOUNDARY edge -- one face, both endpoints rim vertices by construction. Gated by
     *                allowBoundaryEdgeCollapse; see SimplifyParams for the three conditions.
     *   shared == 0  not a real edge (never produced by the heap).
     *   shared > 2   non-manifold.
     *
     * The vBoundary rule (when relaxed) keeps the boundary loop VALID but CONTRACTS it, so this is a
     * fidelity trade, not a free win -- measured: a 40x40 plane's boundary went 160 -> 118 edges with
     * chi still 1. Boundary-EDGE collapse is the deliberate, conservative form of that trade.
     *
     * The link condition (N(u) cap N(v) == the opposite vertices of the shared faces) makes the
     * collapse a homotopy equivalence, so chi = V - E + F is INVARIANT. Measured on 109 real avatars it
     * is nearly free: it rejects ~1,000 of ~800,000 attempts. It is NOT the reduction ceiling. */
    /* [QEM A5 part 2] a rim edge between two seam vertices that both have a live twin (see SimplifyParams). */
    auto seamPairEdge = [&](int32_t u, int32_t v) {
        return P.seamPairCollapse && s.vSeam[u] && s.vSeam[v] && s.vTwin[u] >= 0 && s.vTwin[v] >= 0 &&
               s.vTwin[u] != v && s.vTwin[v] != u && s.vAlive[s.vTwin[u]] && s.vAlive[s.vTwin[v]];
    };
    auto linkOK = [&](int32_t u, int32_t v) {
        /* PINCHED-VERTEX RULE, checked FIRST because it is the outermost structural guarantee: the
         * link condition below is only sufficient when both links are single cycles. See
         * fanComponents() for the measurement that identified this as the cause of the chi breach. */
        if (s.vPinched[u] || s.vPinched[v]) { ++stats.rejectedPinched; return false; }
        const bool bu = s.vBoundary[u] != 0, bv = s.vBoundary[v] != 0;
        /* Shared faces and their opposite vertices (the only legal common neighbours). */
        int shared = 0;
        int32_t opp[2] = { -1, -1 };
        for (int f : s.vtri[u]) {
            if (!s.triAlive[f] || !faceHas(f, v)) continue;
            if (shared >= 2) { ++stats.rejectedNonManifold; return false; }   /* >2 shared faces */
            for (int k = 0; k < 3; ++k) {
                const int32_t w = s.tri[f][k];
                if (w != u && w != v) opp[shared] = w;
            }
            ++shared;
        }
        if (shared == 1) {
            /* BOUNDARY EDGE. [QEM A5 part 2] a SEAM edge (both endpoints seam vertices with twins) is legal on the
             * pair path even with the rim rule off; the twin side is validated in the collapse loop. */
            const bool seamEdge = seamPairEdge(u, v);
            if (!P.allowBoundaryEdgeCollapse && !seamEdge) {
                /* Attribute to whichever rule the caller would have to relax to get past this edge,
                 * so the split continues to mean what the previously published numbers meant. */
                if (bu || bv) {
                    if (!P.allowBoundaryVertexRemoval) ++stats.rejectedBoundaryRule;
                    else                                   ++stats.rejectedBoundaryEdgeRule;
                } else {
                    ++stats.rejectedNonManifold;
                }
                return false;
            }
            /* [QEM A5] a rim collapse may not touch a SEAM vertex (see SimplifyParams::lockSeams) -- except as a
             * seam PAIR (both endpoints seam vertices with twins; part 2). */
            if (!seamEdge && (s.vSeam[u] || s.vSeam[v])) { ++stats.rejectedSeam; return false; }
            const int32_t w = opp[0];
            /* (1) SIMPLE boundary vertices only: exactly two incident rim edges each. A pinch point
             * (three or more rim edges) is where two boundary loops meet; collapsing there would
             * MERGE them, which is a real topology change. */
            if (s.vbndCnt[u] != 2 || s.vbndCnt[v] != 2) { ++stats.rejectedBoundaryEdgePinch; return false; }
            /* (2) Not a dangling flap: the shared face's other two edges must each still have a second
             * face after this one dies. If (u,w) or (v,w) is itself a rim edge the flap would be left
             * as a dangling edge, and then dE is not -2 -- chi would NOT be invariant. */
            int uw = 0, vw = 0;
            for (int f : s.vtri[u]) if (s.triAlive[f] && faceHas(f, w)) ++uw;
            for (int f : s.vtri[v]) if (s.triAlive[f] && faceHas(f, w)) ++vw;
            if (uw < 2 || vw < 2) { ++stats.rejectedBoundaryEdgeFlap; return false; }
        } else if (shared != 2) {
            ++stats.rejectedNonManifold; return false;   /* 0 shared faces: not a real edge */
        } else if ((bu || bv) && !P.allowBoundaryVertexRemoval) {
            /* [QEM A5 wedge-aware, part 1] an INTERIOR edge with exactly ONE boundary endpoint may collapse when
             * the BOUNDARY endpoint survives at its own position (buildCands restricts the candidate to it): the
             * boundary, every seam and every twin wedge stay exact. Only removing a boundary vertex is refused. */
            if (!(P.boundarySurvivorCollapse && bu != bv)) { ++stats.rejectedBoundaryRule; return false; }
            /* ...and only in a MANIFOLD neighbourhood: the rim endpoint is SIMPLE (exactly two rim edges) and every
             * edge at the interior endpoint has exactly two faces. The link condition guarantees invariance only on
             * manifold neighbourhoods; measured (TestVenue 9766e86b): an interior vertex on a 3-face edge collapsed into
             * a 3-valent rim vertex shrank the boundary by 1-2 edges with no rim collapse, and the post-check
             * refused the band. */
            {
                const int32_t rimV = bu ? u : v, inV = bu ? v : u;
                if (s.vbndCnt[rimV] != 2) { ++stats.rejectedBoundaryRule; return false; }
                int32_t nb[64]; int nbc[64]; int nn = 0;
                for (int f : s.vtri[inV]) {
                    if (!s.triAlive[f]) continue;
                    for (int k = 0; k < 3; ++k) {
                        const int32_t w = s.tri[f][k];
                        if (w == inV) continue;
                        int j = 0;
                        while (j < nn && nb[j] != w) ++j;
                        if (j == nn) {
                            if (nn >= 64) { ++stats.rejectedBoundaryRule; return false; }   /* huge fan: refuse */
                            nb[nn] = w; nbc[nn] = 0; ++nn;
                        }
                        ++nbc[j];
                    }
                }
                for (int j = 0; j < nn; ++j)
                    if (nbc[j] != 2) { ++stats.rejectedNonManifold; return false; }
            }
        }

        /* (3) EXTENDED LINK CONDITION. For a boundary edge the boundary itself plays the role of the
         * virtual vertex the edge's two faces share, so the condition is unchanged in form: no REAL
         * shared neighbour beyond the opposite vertex/vertices. This subsumes the usual extra
         * boundary wording -- the outbound rim neighbours pu and pv are both neighbours of one
         * endpoint; if pu == pv, or pu is adjacent to v, that vertex is a shared neighbour other than
         * w and is rejected right here.
         *
         * Allocation-free link test. Original form built and std::sort-ed two neighbour vectors per
         * edge (the hot path, and vector<vector<int>> makes every touch a cache miss). This is the
         * same predicate as "N(u) cap N(v) == the opposite vertices": stamp v's neighbours, then ask
         * whether u has any neighbour outside {opp[0], opp[1]} that is also v's. An EXISTENCE test
         * needs no dedup, so no sort and no allocation are required. */
        ++s.stamp;
        for (int f : s.vtri[v]) {
            if (!s.triAlive[f]) continue;
            for (int k = 0; k < 3; ++k) {
                const int32_t w = s.tri[f][k];
                if (w != v) s.mark[w] = s.stamp;
            }
        }
        for (int f : s.vtri[u]) {
            if (!s.triAlive[f]) continue;
            for (int k = 0; k < 3; ++k) {
                const int32_t w = s.tri[f][k];
                if (w == u || w == opp[0] || w == opp[1]) continue;
                if (s.mark[w] == s.stamp) { ++stats.rejectedLinkCondition; return false; }
            }
        }
        return true;
    };

    std::vector<int32_t> plMerge;        /* [QEM A1] reused scratch for the sorted plane-list union */
    std::vector<int32_t> ringScratch;    /* [QEM SEQUENCE] reused scratch for the executed-deviation ring */
    std::vector<int> trialSurv;          /* reused scratch: no per-call allocation in the guards */
    std::vector<int> bestSurvivors;      /* reused across collapses */
    bool firstViolationReported = false; /* diagnostic: only the first topology breach is dumped */
    /* [DEDUP C2 producer] delete-only implies endpoint-only: the survivor keeps its own position, so
     * the only positions a collapse can legally be priced and guarded at are the two endpoints. */
    const bool endpointOnly = P.halfEdgeOnly || P.survivorVerbatim;
    /* [QEM A5 wedge-aware, part 1] exactly one endpoint on a boundary (so the edge is interior) and the boundary
     * rule in force: the collapse is legal only with the boundary endpoint surviving, unmoved. */
    auto bsRestricted = [&](int32_t u, int32_t v) {
        return P.boundarySurvivorCollapse && !P.allowBoundaryVertexRemoval &&
               (s.vBoundary[u] != 0) != (s.vBoundary[v] != 0);
    };
    auto boundaryFirst = [&](int32_t& u, int32_t& v) {
        if (bsRestricted(u, v) && s.vBoundary[v] && !s.vBoundary[u]) std::swap(u, v);
    };
    /* Candidate positions for collapsing (u,v), and each one's MAX error. The candidates are then tried in
     * ascending error order, so the first one that passes the guards IS the minimum-error legal position:
     * one guard evaluation on the common path. [QEM A7] (Replaces "first two legal in the fixed order
     * Q-optimal, midpoint, u, v, cheaper by the area-normalised cost".) Ties keep that fixed order. */
    double ceiling = P.maxErrWorld;   /* <= 0: no ceiling (not const: re-derived per phase) */
    /* [QEM ATTR] ONE KEY, IN METRES-EQUIVALENT: key = max(plane distance, texture slide, nScale * normal chord).
     * With a ceiling G and a normal tolerance N, nScale = G / N, so key <= G  <=>  every channel is within its
     * own tolerance -- the heap stays a single order and the heap-minimum stop (and so the PREFIX property)
     * covers attributes too. Without a ceiling the normal channel is an admission test only (kBadKey). */
    double nScale = (ceiling > 0.0 && nOn) ? ceiling / P.normalTol : 0.0;
    const double kBadKey = 1.0e298;
    struct Cands {
        V3 p[4]; double err[4], geo[4], slide[4], nerr[4]; float uv[4][2]; float nrm[4][3]; int ord[4]; int n = 0;
    };
    /* The attributes a collapse to p would EMIT: mergeAttrs' interpolation at t (the projection of p onto u->v),
     * which is exactly an endpoint's own record at t = 0 / 1 (the verbatim and half-edge candidates). */
    auto emitAttrs = [&](int32_t u, int32_t v, const V3& p, float* uvOut, float* nOut) {
        const SkinnedPBRVertex& a = s.vtx[u];
        const SkinnedPBRVertex& b = s.vtx[v];
        const V3 pa = v3of(a.pos), ab = v3of(b.pos) - pa;
        const double l2 = dot(ab, ab);
        double t = (l2 > 1e-30) ? dot(p - pa, ab) / l2 : 0.5;
        if (!(t >= 0.0)) t = 0.0;
        if (t > 1.0) t = 1.0;
        const float tb = (float)t, ta = 1.0f - tb;
        uvOut[0] = a.texCoord[0] * ta + b.texCoord[0] * tb;
        uvOut[1] = a.texCoord[1] * ta + b.texCoord[1] * tb;
        float nn[3];
        for (int k = 0; k < 3; ++k) nn[k] = a.normal[k] * ta + b.normal[k] * tb;
        if (nrm3(nn) > 0.0f) { for (int k = 0; k < 3; ++k) nOut[k] = nn[k]; }
        else                 { for (int k = 0; k < 3; ++k) nOut[k] = a.normal[k]; }
    };
    auto buildCands = [&](int32_t u, int32_t v, Cands& c) {
        c.n = 0;
        /* [QEM A5 wedge-aware, part 1] one boundary endpoint: it must survive, unmoved -- the only candidate.
         * Callers order the edge so that endpoint is u (boundaryFirst). */
        if (bsRestricted(u, v)) {
            c.p[c.n++] = s.pos[u];
            emitAttrs(u, v, c.p[0], c.uv[0], c.nrm[0]);
            errMaxAtN(u, v, c.p, c.n, c.uv, c.nrm, c.geo, c.slide, c.nerr);
            double k = std::max(c.geo[0], c.slide[0]);
            if (nScale > 0.0)    k = std::max(k, nScale * c.nerr[0]);
            else if (nOn && c.nerr[0] > P.normalTol) k = kBadKey;
            c.err[0] = k; c.ord[0] = 0;
            return;
        }
        if (!endpointOnly && !seamPairEdge(u, v)) {  /* [DEDUP] endpoint-only when constrained; [A5 p2] seam edges too */
            Quad q = s.quad[u]; q.add(s.quad[v]);
            V3 opt;
            if (q.solve(opt)) {
                const V3 mid = (s.pos[u] + s.pos[v]) * 0.5;
                if (len(opt - mid) <= 4.0 * (len(s.pos[v] - s.pos[u]) + 1e-12)) c.p[c.n++] = opt;
            }
            c.p[c.n++] = (s.pos[u] + s.pos[v]) * 0.5;
        }
        c.p[c.n++] = s.pos[u];
        c.p[c.n++] = s.pos[v];
        for (int i = 0; i < c.n; ++i) emitAttrs(u, v, c.p[i], c.uv[i], c.nrm[i]);
        errMaxAtN(u, v, c.p, c.n, c.uv, c.nrm, c.geo, c.slide, c.nerr);
        for (int i = 0; i < c.n; ++i) {
            double k = std::max(c.geo[i], c.slide[i]);
            if (nScale > 0.0)    k = std::max(k, nScale * c.nerr[i]);
            else if (nOn && c.nerr[i] > P.normalTol) k = kBadKey;   /* admission only (no ceiling) */
            c.err[i] = k;
            c.ord[i] = i;
        }
        std::stable_sort(c.ord, c.ord + c.n, [&](int a, int b) { return c.err[a] < c.err[b]; });
    };
    auto computeEntry = [&](int32_t u, int32_t v) -> Entry {
        Entry e; e.u = u; e.v = v; e.epoch = s.topoEpoch; e.cost = 1e300; e.cost2 = 0.0;
        e.vu = s.vver[u]; e.vv = s.vver[v];
        if (u == v || !s.vAlive[u] || !s.vAlive[v]) return e;
        boundaryFirst(u, v);                           /* [QEM A5] the surviving boundary endpoint is u */
        e.u = u; e.v = v; e.vu = s.vver[u]; e.vv = s.vver[v];
        if (!linkOK(u, v)) { e.cost = 1e299; return e; }   /* sorted last: always rejected on pop */
        Cands c;
        buildCands(u, v, c);
        for (int k = 0; k < c.n; ++k) {
            const int i = c.ord[k];
            if (c.err[i] >= kBadKey) break;                 /* sorted: every later candidate is refused too */
            double aB = 0.0, dA = 0.0;
            if (guardReason(u, v, c.p[i], trialSurv, &aB, &dA) != 0) continue;
            e.cost = c.err[i];
            e.cost2 = costOf(u, v, c.p[i], aB, dA);
            break;
        }
        return e;
    };

    /* [QEM A5 part 2] SEAM PAIRS. validateTwin checks the twin side (uB, vB) = (twin[uA], twin[vA]) of a seam rim
     * collapse whose chosen endpoint index is idxA (0 = uA's position, 1 = vA's), BEFORE either side commits:
     *   - the twin edge is a rim edge that passes linkOK (simple rim vertices, not a flap, extended link condition);
     *   - the two closed stars are vertex-disjoint, so the two collapses cannot interact (A's commit changes no
     *     face, position or link that B's checks read);
     *   - the twin's same endpoint (index idxA) passes every guard, with A's area change already in the global
     *     area total, and its error (planes, texture slide, normal) is within the normal tolerance;
     *   - the record it would emit passes the cluster-exact skin and normal guards.
     * Returns the twin side's error, or -1 on refusal; on success `out` holds everything the commit needs. */
    struct SeamPending {
        bool on = false; int32_t u = -1, v = -1; Cands cc; int bestIdx = -1; double err = 0.0, dA = 0.0;
        std::vector<int> surv; SkinnedPBRVertex rec{}; SimplifyStats mst; double skinWorst = 0.0;
    };
    SeamPending pend;
    bool pairNextFlag = false;
    auto validateTwin = [&](int32_t uA, int32_t vA, int idxA, double dAA, SeamPending& out) -> double {
        out.on = false;
        if (idxA < 0 || idxA > 1) return -1.0;
        const int32_t uB = s.vTwin[uA], vB = s.vTwin[vA];
        if (uB < 0 || vB < 0 || uB == vB || !s.vAlive[uB] || !s.vAlive[vB]) return -1.0;
        int sh = 0;
        for (int f : s.vtri[uB]) if (s.triAlive[f] && faceHas(f, vB)) ++sh;
        if (sh != 1) return -1.0;
        if (!linkOK(uB, vB)) return -1.0;
        /* [QEM A5 part 2 fix] the REMOVED vertex (on both sides) must lie wholly INSIDE the seam: both of its rim edges
         * must be seam edges (the twin edge exists on the other chart). Removing the seam's END -- the vertex where
         * the seam meets an open boundary -- moves that open boundary one vertex along the seam, and the welded
         * output then has a boundary at a former seam point (property suite P8, even with the rim rule off). */
        {
            auto rimNbrs = [&](int32_t x, int32_t* nb) {   /* the other endpoint of each rim edge at x (<= 2) */
                int n = 0;
                for (int f : s.vtri[x]) {
                    if (!s.triAlive[f]) continue;
                    for (int k = 0; k < 3; ++k) {
                        const int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                        if (a != x && b != x) continue;
                        const int32_t o = (a == x) ? b : a;
                        int cnt = 0;
                        for (int g : s.vtri[x]) if (s.triAlive[g] && faceHas(g, o)) ++cnt;
                        if (cnt != 1) continue;
                        bool dup = false;
                        for (int q = 0; q < n; ++q) if (nb[q] == o) dup = true;
                        if (!dup) { if (n >= 2) return 3; nb[n++] = o; }
                    }
                }
                return n;
            };
            auto isRimEdge = [&](int32_t a, int32_t b) {
                int cnt = 0;
                for (int g : s.vtri[a]) if (s.triAlive[g] && faceHas(g, b)) ++cnt;
                return cnt == 1;
            };
            const int32_t remA = (idxA == 1) ? uA : vA, remB = (idxA == 1) ? uB : vB;
            int32_t nbA[2], nbB[2];
            if (rimNbrs(remA, nbA) != 2 || rimNbrs(remB, nbB) != 2) return -1.0;
            /* a vertex is INSIDE the seam when both of its rim edges on this chart have twin rim edges on the other */
            auto insideSeam = [&](int32_t x) {
                const int32_t xt = s.vTwin[x];
                if (xt < 0 || !s.vAlive[xt]) return false;
                int32_t nb[2];
                if (rimNbrs(x, nb) != 2) return false;
                for (int q = 0; q < 2; ++q) {
                    const int32_t ot = s.vTwin[nb[q]];
                    if (ot < 0 || !s.vAlive[ot] || !isRimEdge(xt, ot)) return false;
                }
                return true;
            };
            for (int q = 0; q < 2; ++q) {
                const int32_t o = nbA[q];
                const int32_t ot = (o >= 0) ? s.vTwin[o] : -1;
                if (ot < 0 || !s.vAlive[ot] || !isRimEdge(remB, ot)) return -1.0;   /* not a seam edge: the seam ends here */
                /* ...and neither rim neighbour may be the seam's END (a junction with an open boundary): removing the
                 * last interior seam vertex before a junction moves the seam line into the junction corner, and the
                 * former seam point then lies nearest the open boundary (property suite P8, 0.03-0.26 mm). */
                if (!insideSeam(o)) return -1.0;
            }
        }
        ++s.stamp;
        const int32_t sideA[2] = { uA, vA }, sideB[2] = { uB, vB };
        for (int32_t x : sideA)
            for (int f : s.vtri[x]) if (s.triAlive[f]) for (int k = 0; k < 3; ++k) s.mark[s.tri[f][k]] = s.stamp;
        for (int32_t x : sideB)
            for (int f : s.vtri[x]) if (s.triAlive[f]) for (int k = 0; k < 3; ++k)
                if (s.mark[s.tri[f][k]] == s.stamp) return -1.0;
        Cands cb;
        buildCands(uB, vB, cb);
        if (cb.n != 2 || cb.err[idxA] >= kBadKey) return -1.0;
        double aB = 0.0, dAB = 0.0;
        curArea += dAA;
        const int reason = guardReason(uB, vB, cb.p[idxA], out.surv, &aB, &dAB);
        curArea -= dAA;
        if (reason != 0) return -1.0;
        const SkinnedPBRVertex* rec = nullptr;
        out.mst = SimplifyStats();
        if (P.survivorVerbatim) { out.rec = s.vtx[idxA == 1 ? vB : uB]; rec = &out.rec; }
        else { mergeAttrs(s.vtx[uB], s.vtx[vB], cb.p[idxA], out.rec, out.mst); rec = &out.rec; }
        double worst = 0.0;
        if (P.skinL1Max >= 0.0) {
            for (int32_t x : sideB)
                for (int32_t m : s.cmem[x]) worst = std::max(worst, skinL1(inVerts[(size_t)m], *rec));
            if (worst > P.skinL1Max) return -1.0;
        }
        if (P.normalCosMin > -1.0) {
            const float* ns = rec->normal;
            const double ls = std::sqrt((double)ns[0] * ns[0] + (double)ns[1] * ns[1] + (double)ns[2] * ns[2]);
            if (ls >= 1e-6)
                for (int32_t x : sideB)
                    for (int32_t m : s.cmem[x]) {
                        const float* nm = inVerts[(size_t)m].normal;
                        const double lm = std::sqrt((double)nm[0] * nm[0] + (double)nm[1] * nm[1] + (double)nm[2] * nm[2]);
                        if (!(lm >= 1e-6)) continue;
                        const double c = ((double)nm[0] * ns[0] + (double)nm[1] * ns[1] + (double)nm[2] * ns[2]) / (lm * ls);
                        if (!(c >= P.normalCosMin)) return -1.0;
                    }
        }
        out.u = uB; out.v = vB; out.cc = cb; out.bestIdx = idxA; out.err = cb.err[idxA]; out.dA = dAB;
        out.skinWorst = worst; out.on = true;
        return cb.err[idxA];
    };

    /* [QEM SEQUENCE] phase k's guard fields replace P's, and the values derived from them are re-derived. */
    int phaseIdx = 0;
    auto applyPhase = [&](int k) {
        const SimplifyPhase& ph = P.phases[k];
        P.allowBoundaryEdgeCollapse = ph.allowBoundaryEdgeCollapse;
        P.skinL1Max = ph.skinL1Max;
        P.normalCosMin = ph.normalCosMin;
        P.flipCosMin = ph.flipCosMin;
        P.normalTol = ph.normalTol;
        P.maxErrWorld = ph.maxErrWorld;
        nOn = P.normalTol > 0.0;
        ceiling = P.maxErrWorld;
        nScale = (ceiling > 0.0 && nOn) ? ceiling / P.normalTol : 0.0;
    };
    if (P.phases && P.nPhases > 0) applyPhase(0);

    /* ------------------------------------------------------------------ seed the heap */
    Heap heap;
    auto seedHeap = [&]() {                       /* every live edge, once (re-run at each phase switch) */
        heap = Heap();
        std::unordered_set<uint64_t> seen;
        uint64_t seeded = 0;                      /* [BUDGET review D1] poll the cancel every 1024 edges: the seed runs
                                                   * computeEntry on EVERY edge before the loop's first poll. A poll
                                                   * reads nothing the build uses, so a run that is not cancelled is
                                                   * unchanged; a cancelled one is discarded by the caller. */
        for (int64_t f = 0; f < ntri; ++f) {
            if (!s.triAlive[f]) continue;
            for (int k = 0; k < 3; ++k) {
                int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                if (a == b) continue;
                uint64_t key = ((uint64_t)(uint32_t)std::min(a, b) << 32) | (uint32_t)std::max(a, b);
                if (!seen.insert(key).second) continue;
                if (t_cancel && (++seeded & 1023) == 0 && t_cancel()) { stats.cancelled = 1; return; }
                heap.push(computeEntry(std::min(a, b), std::max(a, b)));
            }
        }
    };
    seedHeap();

    /* [QEM SEQUENCE] running maxima for the step record (see SimplifyStep). */
    double runGeo = 0.0, runSlide = 0.0, runNormal = 0.0, runSkin = 0.0, runExec = 0.0;
    double runPosed = 0.0;
    /* [QEM POSED] each ORIGINAL face's own LBS interpolation term: posing the face's vertices and interpolating is
     * not skinning its interior with interpolated weights, and differs by at most (max pairwise weight L1 of its
     * three records) x (its longest edge). Where the band replaces a face, both surfaces' interiors carry such a term,
     * so the posed bound of a collapse adds the largest faceTear of the faces it changes. 0 for a face whose three
     * vertices share their weights (the common case). */
    std::vector<float> faceTear((size_t)ntri, 0.0f);
    for (int64_t f = 0; f < ntri; ++f) {
        if (!s.triAlive[f]) continue;
        const SkinnedPBRVertex &a = inVerts[(size_t)s.tri[f][0]], &b = inVerts[(size_t)s.tri[f][1]], &c = inVerts[(size_t)s.tri[f][2]];
        const double l1 = std::max(skinL1(a, b), std::max(skinL1(b, c), skinL1(a, c)));
        if (!(l1 > 1e-6)) continue;
        const V3 A = v3of(a.pos), B = v3of(b.pos), C = v3of(c.pos);
        faceTear[(size_t)f] = (float)(l1 * std::max(len(B - A), std::max(len(C - B), len(A - C))));
    }
    double bindRadius = 0.0;   /* centroid max radius: the same R the band certificate and the gate use */
    {
        V3 c{};
        for (int64_t i = 0; i < nv; ++i) c = c + s.pos[i];
        c = c * (1.0 / (double)nv);
        for (int64_t i = 0; i < nv; ++i) bindRadius = std::max(bindRadius, len(s.pos[i] - c));
    }

    /* [QEM POSED] the posed bound of a candidate collapse (u, v) -> position p emitting record `rec` (see
     * SimplifyStats::posedErrAccepted). Evaluated BEFORE commit on the post-collapse geometry: faces that die (shared
     * by u and v) are skipped, u and v read as `p` / `rec`. Clusters: u+v against the new fan of u; every ring vertex
     * w against w's own post-collapse fan. If every record and member involved carries the same weights as `rec`,
     * LBS moves the whole neighbourhood by one map and the posed error is the rest error (already certified): skip. */
    struct PosedEval { double bound = 0.0, dW = 0.0, skinEff = 0.0; bool evaluated = false; };
    std::vector<int32_t> posedRing;
    struct PosedFanFace { int f; V3 lo, hi; };
    std::vector<PosedFanFace> posedFanScratchStore;
    PosedEval pendPE;   /* [QEM POSED] the pending seam twin's posed evaluation */
    auto posedEvalCand = [&](int32_t u, int32_t v, const V3& p, const SkinnedPBRVertex& rec, double restNow,
                             PosedEval& pe) {
        pe = PosedEval();
        auto dies = [&](int f) { return faceHas(f, u) && faceHas(f, v); };
        auto posAt = [&](int32_t x) -> V3 { return (x == u || x == v) ? p : s.pos[x]; };
        auto recAt = [&](int32_t x) -> const SkinnedPBRVertex& { return (x == u || x == v) ? rec : s.vtx[x]; };
        posedRing.clear();
        for (int pass = 0; pass < 2; ++pass)
            for (int f : s.vtri[pass ? v : u]) {
                if (!s.triAlive[f] || dies(f)) continue;
                for (int k = 0; k < 3; ++k) { const int32_t w = s.tri[f][k]; if (w != u && w != v) posedRing.push_back(w); }
            }
        std::sort(posedRing.begin(), posedRing.end());
        posedRing.erase(std::unique(posedRing.begin(), posedRing.end()), posedRing.end());
        /* uniformity: every fan record and every member vs rec */
        bool uniform = true;
        auto sameAsRec = [&](const SkinnedPBRVertex& r) { return skinL1(r, rec) <= 1e-6; };
        auto clusterUniform = [&](int32_t x) {
            for (int32_t m : s.cmem[x]) if (!sameAsRec(inVerts[(size_t)m])) return false;
            for (int f : s.vtri[x]) {
                if (!s.triAlive[f] || dies(f)) continue;
                for (int k = 0; k < 3; ++k) if (!sameAsRec(recAt(s.tri[f][k]))) return false;
            }
            return true;
        };
        uniform = clusterUniform(u) && clusterUniform(v);
        for (size_t i = 0; uniform && i < posedRing.size(); ++i) uniform = clusterUniform(posedRing[i]);
        if (uniform) return;
        pe.evaluated = true;
        const double R = std::max(bindRadius, 1e-12);
        /* [SPEED 09-23] the fan's faces with their boxes, in the SAME order as before; a face whose box is farther than
         * the current best (with a 1e-9 margin over rounding) cannot be strictly nearer, so the first strict minimum -- the
         * face and barycentrics used below -- is unchanged. */

        std::vector<PosedFanFace>& fan = posedFanScratchStore;
        auto evalMembers = [&](int32_t x, bool withV) {
            fan.clear();
            for (int side = 0; side < (withV ? 2 : 1); ++side)
                for (int f : s.vtri[side ? v : x]) {
                    if (!s.triAlive[f] || dies(f)) continue;
                    const V3 A = posAt(s.tri[f][0]), B = posAt(s.tri[f][1]), C = posAt(s.tri[f][2]);
                    PosedFanFace ff;
                    ff.f = f;
                    ff.lo = V3{ std::min(A.x, std::min(B.x, C.x)), std::min(A.y, std::min(B.y, C.y)), std::min(A.z, std::min(B.z, C.z)) };
                    ff.hi = V3{ std::max(A.x, std::max(B.x, C.x)), std::max(A.y, std::max(B.y, C.y)), std::max(A.z, std::max(B.z, C.z)) };
                    fan.push_back(ff);
                }
            for (int pass = 0; pass < (withV ? 2 : 1); ++pass)
                for (int32_t m : s.cmem[pass ? v : x]) {
                    const V3 pm = v3of(inVerts[(size_t)m].pos);
                    double best = 1e300; int bf = -1; double bb[3] = { 0, 0, 0 };
                    for (const PosedFanFace& ff : fan) {
                        const double ex = (pm.x < ff.lo.x) ? ff.lo.x - pm.x : ((pm.x > ff.hi.x) ? pm.x - ff.hi.x : 0.0);
                        const double ey = (pm.y < ff.lo.y) ? ff.lo.y - pm.y : ((pm.y > ff.hi.y) ? pm.y - ff.hi.y : 0.0);
                        const double ez = (pm.z < ff.lo.z) ? ff.lo.z - pm.z : ((pm.z > ff.hi.z) ? pm.z - ff.hi.z : 0.0);
                        if (ex * ex + ey * ey + ez * ez > best * (1.0 + 1e-9) + 1e-300) continue;
                        const int f = ff.f;
                        double b0, b1, b2;
                        const double d2 = ptTriClosest(pm, posAt(s.tri[f][0]), posAt(s.tri[f][1]), posAt(s.tri[f][2]), b0, b1, b2);
                        if (d2 < best) { best = d2; bf = f; bb[0] = b0; bb[1] = b1; bb[2] = b2; }
                    }
                    if (bf < 0) continue;
                    SkinVec W;
                    for (int k = 0; k < 3; ++k) W.addRec(recAt(s.tri[bf][k]), bb[k]);
                    const V3 q = posAt(s.tri[bf][0]) * bb[0] + posAt(s.tri[bf][1]) * bb[1] + posAt(s.tri[bf][2]) * bb[2];
                    double within = 0.0;
                    for (int k = 0; k < 3; ++k)
                        if (bb[k] > 0.0) within += bb[k] * skinL1Vec(recAt(s.tri[bf][k]), W) * len(posAt(s.tri[bf][k]) - q);
                    const double dist = std::sqrt(best);
                    const double dW = skinL1Vec(inVerts[(size_t)m], W);
                    const double bound = dist + dW * R + within;
                    const double eff = dW + (within + std::max(0.0, dist - restNow)) / R;
                    if (bound > pe.bound) pe.bound = bound;
                    if (dW > pe.dW) pe.dW = dW;
                    if (eff > pe.skinEff) pe.skinEff = eff;
                }
        };
        /* the input's own interpolation term over every face this collapse changes (dies or is rewired) */
        double tear = 0.0;
        for (int pass = 0; pass < 2; ++pass)
            for (int f : s.vtri[pass ? v : u]) if (s.triAlive[f]) tear = std::max(tear, (double)faceTear[(size_t)f]);
        evalMembers(u, true);
        for (int32_t w : posedRing) evalMembers(w, false);
        if (tear > 0.0) { pe.bound += tear; pe.skinEff += tear / R; }
    };

    /* ------------------------------------------------------------------ collapse loop */
    const int64_t stopAt = (int64_t)targetTris;
    const int64_t maxIter = 64 * ntri + 1024;
    for (;;) {                                    /* [QEM SEQUENCE] one pass per phase */
    if (stats.cancelled) break;                   /* [BUDGET review D1] the seed stopped on the cancel */
    int64_t guardIter = 0;
    while (s.aliveTris > stopAt && !heap.empty() && guardIter++ < maxIter) {
        if (t_cancel && (guardIter & 255) == 0 && t_cancel()) { stats.cancelled = 1; break; }   /* [BUDGET] yield now */
        Entry e = heap.top(); heap.pop();
        if (!s.vAlive[e.u] || !s.vAlive[e.v]) continue;

        /* [QEM A7] SUPERSEDED: an endpoint survived a collapse after this entry was built, so its quadric,
         * plane list or position changed -- and the reseed queued a fresh entry for this edge at that time.
         * Without the reseed nothing re-queues it, so the entry is kept and simply re-costed below. */
        if (P.reseed && (e.vu != s.vver[e.u] || e.vv != s.vver[e.v])) { ++stats.supersededDropped; continue; }

        /* [QEM A7] THE CEILING STOPS ON THE HEAP MINIMUM. Every priority is a LOWER BOUND on its entry's
         * fresh error (plane lists only grow; a stale entry is re-queued at its grown error below). So once
         * the minimum priority is over the ceiling, no remaining collapse can pass it and the band is done.
         * This replaces a break on the first over-ceiling pop of a STALE priority (review A7), which ended
         * bands while cheaper collapses were still queued. */
        if (ceiling > 0.0 && e.cost > ceiling && e.cost < 1e298) { ++stats.rejectedCeiling; stats.stoppedOnError = 1; break; }

        /* STALENESS HANDLING -- the whole point of the epoch. If the topology has moved since this
         * entry was costed, the ONE thing that must be re-validated is link legality, and that test is
         * now cheap and allocation-free. Position and every guard are re-derived below, and the fresh
         * error is compared with the priority (lazy re-cost). */
        if (e.epoch != s.topoEpoch) {
            if (!linkOK(e.u, e.v)) { ++stats.rejectedLink; continue; }
            e.epoch = s.topoEpoch;
        }
        if (e.cost >= 1e298) { ++stats.rejectedLink; continue; }

        int32_t u = e.u, v = e.v;   /* not const: the delete-only path may swap them (see below) */
        boundaryFirst(u, v);                           /* [QEM A5] the surviving boundary endpoint is u */

        /* Re-pick the minimum-error legal position now. */
        Cands cc;
        buildCands(u, v, cc);
        const V3* cand = cc.p;
        int bestReason = 3, bestIdx = -1; double bestErr = 1e300, bestCost2 = 0.0, bestDA = 0.0;
        bestSurvivors.clear();
        for (int k = 0; k < cc.n; ++k) {
            const int i = cc.ord[k];
            if (cc.err[i] >= kBadKey) { if (bestIdx < 0) bestReason = 6; break; }   /* [QEM ATTR] normal tolerance */
            double aB = 0.0, dA = 0.0;
            const int reason = guardReason(u, v, cand[i], trialSurv, &aB, &dA);
            if (reason != 0) { if (bestIdx < 0) bestReason = reason; continue; }
            bestIdx = i; bestErr = cc.err[i]; bestDA = dA; bestSurvivors = trialSurv;
            bestCost2 = costOf(u, v, cand[i], aB, dA);
            break;
        }
        if (bestIdx < 0) {
            switch (bestReason) {
                case 6: ++stats.rejectedAttr;   break;
                case 2: ++stats.rejectedArea;   break;
                case 4: ++stats.rejectedSpike;  break;
                case 5: ++stats.rejectedGlobalArea; break;
                default: ++stats.rejectedFlip;  break;
            }
            continue;
        }

        /* [QEM A7] LAZY RE-COST. The priority was the error when the entry was built; if the fresh error is
         * larger (a neighbouring collapse changed the legal set, or the entry pre-dates a merge), re-queue it
         * at the fresh error instead of committing it out of order. Over the ceiling is the same case: the
         * entry goes back at its true error and the heap-minimum test above ends the band when it is reached. */
        if (bestErr > e.cost * (1.0 + 1e-9) + 1e-15 || (ceiling > 0.0 && bestErr > ceiling)) {
            if (ceiling > 0.0 && bestErr > ceiling) ++stats.rejectedCeiling;
            else                                    ++stats.recostPushBack;
            Entry re = e;
            re.cost = bestErr; re.cost2 = bestCost2; re.epoch = s.topoEpoch;
            re.vu = s.vver[u]; re.vv = s.vver[v];
            heap.push(re);
            continue;
        }

        /* [QEM A4] ATTRIBUTE GUARDS on the survivor record this collapse would EMIT -- verbatim: the chosen
         * endpoint's own record; blended: the merge, computed ONCE here and reused at commit (its witness
         * counters are folded into the stats only if the collapse is committed). Cluster-exact: every original
         * vertex either cluster represents is tested against that record. */
        SkinnedPBRVertex mergedRec{};
        SimplifyStats mergeSt;
        const SkinnedPBRVertex* survRec = nullptr;
        if (P.survivorVerbatim) survRec = &s.vtx[bestIdx == 1 ? v : u];
        else { mergeAttrs(s.vtx[u], s.vtx[v], cand[bestIdx], mergedRec, mergeSt); survRec = &mergedRec; }
        if (P.skinL1Max >= 0.0) {
            double worst = 0.0;
            for (int pass = 0; pass < 2 && worst <= P.skinL1Max; ++pass)
                for (int32_t m : s.cmem[pass ? v : u]) {
                    const double d = skinL1(inVerts[(size_t)m], *survRec);
                    if (d > worst) { worst = d; if (worst > P.skinL1Max) break; }
                }
            if (worst > P.skinL1Max) { ++stats.rejectedSkin; continue; }
            /* [QEM POSED] the certificate takes the INTERPOLATED skin L1 (peA below), not this survivor-record L1 */
        }
        if (P.normalCosMin > -1.0) {   /* [QEM A10] cluster-exact normal guard */
            const float* ns = survRec->normal;
            const double ls = std::sqrt((double)ns[0] * ns[0] + (double)ns[1] * ns[1] + (double)ns[2] * ns[2]);
            bool bad = false;
            if (ls >= 1e-6) {
                for (int pass = 0; pass < 2 && !bad; ++pass)
                    for (int32_t m : s.cmem[pass ? v : u]) {
                        const float* nm = inVerts[(size_t)m].normal;
                        const double lm = std::sqrt((double)nm[0] * nm[0] + (double)nm[1] * nm[1] + (double)nm[2] * nm[2]);
                        if (!(lm >= 1e-6)) continue;
                        const double c = ((double)nm[0] * ns[0] + (double)nm[1] * ns[1] + (double)nm[2] * ns[2]) / (lm * ls);
                        if (!(c >= P.normalCosMin)) { bad = true; break; }
                    }
            }
            if (bad) { ++stats.rejectedNormalFold; continue; }
        }
        /* [QEM POSED] price skin like geometry: the INTERPOLATED weights on the new fan at every covered member. The
         * interpolated L1 obeys the skin guard; the posed bound obeys the ceiling (when there is one). */
        PosedEval peA;
        {
            const double restNow = std::max(std::max(stats.maxGeoErrAccepted, stats.maxUvSlideAccepted),
                                            std::max(cc.geo[bestIdx], cc.slide[bestIdx]));
            posedEvalCand(u, v, cand[bestIdx], *survRec, restNow, peA);
            if (peA.evaluated) {
                if (P.skinL1Max >= 0.0 && peA.dW > P.skinL1Max) { ++stats.rejectedSkinInterp; continue; }
                if (ceiling > 0.0 && peA.bound > ceiling) { ++stats.rejectedPosed; continue; }
            }
        }
        /* [QEM A5 part 2] a SEAM rim edge commits only together with its twin (validated here, committed right
         * after this one through the same commit code, below). The pair's error is the larger of the two: if the twin
         * side is worse than this entry's priority, re-queue at the pair error (lazy re-cost, and the ceiling). */
        bool pairThis = false;
        pend.on = false;
        if (seamPairEdge(u, v)) {
            int shA = 0;
            for (int f : s.vtri[u]) if (s.triAlive[f] && faceHas(f, v)) ++shA;
            if (shA == 1) {
                const double errB = validateTwin(u, v, bestIdx, bestDA, pend);
                if (errB < 0.0) { ++stats.seamPairRefused; continue; }
                {   /* [QEM POSED] the twin side obeys the same posed guard */
                    const double restB = std::max(std::max(stats.maxGeoErrAccepted, stats.maxUvSlideAccepted),
                                                  std::max(pend.cc.geo[pend.bestIdx], pend.cc.slide[pend.bestIdx]));
                    posedEvalCand(pend.u, pend.v, pend.cc.p[pend.bestIdx], pend.rec, restB, pendPE);
                    if (pendPE.evaluated && ((P.skinL1Max >= 0.0 && pendPE.dW > P.skinL1Max) || (ceiling > 0.0 && pendPE.bound > ceiling))) {
                        ++stats.seamPairRefused; pend.on = false; continue;
                    }
                }
                const double pairErr = std::max(bestErr, errB);
                if (pairErr > e.cost * (1.0 + 1e-9) + 1e-15 || (ceiling > 0.0 && pairErr > ceiling)) {
                    if (ceiling > 0.0 && pairErr > ceiling) ++stats.rejectedCeiling;
                    else                                    ++stats.recostPushBack;
                    Entry re = e;
                    re.cost = pairErr; re.cost2 = bestCost2; re.epoch = s.topoEpoch;
                    re.vu = s.vver[u]; re.vv = s.vver[v];
                    heap.push(re);
                    pend.on = false;
                    continue;
                }
                pairThis = true;
            }
        }
        pairNextFlag = pairThis;
        if (peA.evaluated) {   /* [QEM POSED] certificate */
            if (peA.bound > stats.posedErrAccepted) stats.posedErrAccepted = peA.bound;
            if (peA.skinEff > stats.skinL1MaxAccepted) stats.skinL1MaxAccepted = peA.skinEff;
        }
        if (bestErr > stats.maxErrAccepted) stats.maxErrAccepted = bestErr;
        /* [QEM ATTR] per-channel CERTIFIED errors of the emitted band (running maxima over committed collapses). */
        if (cc.geo[bestIdx] > stats.maxGeoErrAccepted)      stats.maxGeoErrAccepted = cc.geo[bestIdx];
        if (cc.slide[bestIdx] > stats.maxUvSlideAccepted)   stats.maxUvSlideAccepted = cc.slide[bestIdx];
        if (cc.nerr[bestIdx] > stats.maxNormalErrAccepted)  stats.maxNormalErrAccepted = cc.nerr[bestIdx];

    commitCollapse:   /* [QEM A5 part 2] the twin side of a seam pair re-enters here (goto at the end of the body) */
        /* [DEDUP C2 producer] THE CHOSEN ENDPOINT'S INDEX SURVIVES. With endpointOnly the candidate
         * list is exactly {s.pos[u], s.pos[v]} (nc == 2), so bestIdx == 1 means the cost chose v's
         * position. On the delete-only path the survivor must then be v ITSELF -- its own index and
         * its own record -- so the emitted index addresses the source vertex whose position the guards
         * and the error ceiling were just evaluated at. Swapping the labels is exact: every guard
         * (guardReason's survivor set, the patch/global area, flip, spike), the link test and the
         * boundary-degree carry below are symmetric in (u, v); only which label is kept changes. */
        if (P.survivorVerbatim) {
            if (bestIdx == 1) { std::swap(u, v); ++stats.verbatimKeptV; }
            else              { ++stats.verbatimKeptU; }
        }

        /* ---- commit the collapse: v is absorbed into u ---- */
        const V3 np = cand[bestIdx];
        const size_t valenceU = s.vtri[u].size(), valenceV = s.vtri[v].size();
        const bool vbU = s.vBoundary[u] != 0, vbV = s.vBoundary[v] != 0;

        /* DIAGNOSTIC: capture the full local configuration BEFORE mutating, so a violation can be
         * explained rather than merely detected. Only built when the verify switch is on. */
        std::string preState;
        if (simplifyVerifyEnabled()) {
            auto tris = [&](int32_t x) {
                std::string o;
                for (int f : s.vtri[x]) if (s.triAlive[f]) {
                    o += "(" + std::to_string(s.tri[f][0]) + "," + std::to_string(s.tri[f][1])
                       + "," + std::to_string(s.tri[f][2]) + ")";
                }
                return o;
            };
            std::vector<int32_t> nbu, nbv, common;
            for (int f : s.vtri[u]) if (s.triAlive[f]) for (int k = 0; k < 3; ++k) if (s.tri[f][k] != u) nbu.push_back(s.tri[f][k]);
            for (int f : s.vtri[v]) if (s.triAlive[f]) for (int k = 0; k < 3; ++k) if (s.tri[f][k] != v) nbv.push_back(s.tri[f][k]);
            std::sort(nbu.begin(), nbu.end()); nbu.erase(std::unique(nbu.begin(), nbu.end()), nbu.end());
            std::sort(nbv.begin(), nbv.end()); nbv.erase(std::unique(nbv.begin(), nbv.end()), nbv.end());
            std::set_intersection(nbu.begin(), nbu.end(), nbv.begin(), nbv.end(), std::back_inserter(common));
            int shared = 0;
            for (int f : s.vtri[u]) if (s.triAlive[f] && faceHas(f, v)) ++shared;
            preState = "sharedFaces=" + std::to_string(shared)
                     + " commonNbrs=" + std::to_string(common.size()) + " [";
            for (int32_t w : common) preState += std::to_string(w) + " ";
            preState += "] nbU=" + std::to_string(nbu.size()) + " nbV=" + std::to_string(nbv.size());
            preState += " F(u)=" + tris(u) + " F(v)=" + tris(v);
        }
        /* Count the shared faces as they die: the count tells us both whether this was a BOUNDARY
         * collapse (1 shared face) and how to carry the rim degree over to u. */
        int sharedNow = 0;
        for (int f : s.vtri[u]) if (s.triAlive[f] && faceHas(f, v)) { s.triAlive[f] = 0; --s.aliveTris; ++sharedNow; }
        for (int f : s.vtri[v]) if (s.triAlive[f] && faceHas(f, u)) { s.triAlive[f] = 0; --s.aliveTris; }

        /* Carry the boundary degree across. A rim edge (sharedNow == 1) hands u the far endpoint's
         * OTHER rim edge in place of the one that just died, so the net is 0; an interior edge hands
         * u every rim edge v had. Exact in both cases, so vbndCnt stays a true count and the SIMPLE
         * test above never reads a stale value. */
        {
            const int ncNew = (int)s.vbndCnt[u] + (int)s.vbndCnt[v] - (sharedNow == 1 ? 2 : 0);
            s.vbndCnt[u] = (uint8_t)(ncNew < 0 ? 0 : (ncNew > 255 ? 255 : ncNew));
            s.vbndCnt[v] = 0;
        }
        if (sharedNow == 1) {
            ++stats.acceptedBoundaryEdge;
            /* A rim collapse moves the silhouette. Say so at the moment it happens rather than
             * leaving it to be inferred from a boundary count that differs from the input. */
            if (simplifyVerifyEnabled() && (stats.acceptedBoundaryEdge <= 3 || (stats.acceptedBoundaryEdge % 1000) == 0)) {
                std::fprintf(stdout, "[SIMPLIFY-RIM] accepted=%llu u=%d v=%d vBnd u=%d v=%d -> u=%d\n",
                             (unsigned long long)stats.acceptedBoundaryEdge, (int)u, (int)v,
                             (int)vbU, (int)vbV, (int)s.vbndCnt[u]);
                std::fflush(stdout);
            }
        }

        std::vector<int> merged;
        merged.reserve(bestSurvivors.size());
        for (int f : bestSurvivors) {
            if (!s.triAlive[f]) continue;
            for (int k = 0; k < 3; ++k) if (s.tri[f][k] == v) s.tri[f][k] = u;
            merged.push_back(f);
        }
        s.vtri[u].swap(merged);
        s.vtri[v].clear();
        s.vAlive[v] = 0;

        if (P.survivorVerbatim) {
            /* [C2] NO BLENDING. u keeps its own record; v was already detached above (:905-:910
             * rewired the faces and cleared vAlive). s.pos[u] is re-derived from the record so the
             * `s.pos[i] == v3of(s.vtx[i].pos)` invariant still holds -- it is seeded from inVerts
             * and re-derived at output, and this path must satisfy it too.
             *
             * The survivor keeps its own position as well as its own attributes. Because the
             * candidate list on this path is endpoint-only and the chosen endpoint's label was
             * swapped into `u` above, s.pos[u] == np here: the geometry the guards and the error
             * ceiling priced is exactly the geometry emitted. */
            s.pos[u] = v3of(s.vtx[u].pos);
            ++stats.verbatimCollapses;
        } else {
            s.vtx[u] = mergedRec;   /* [QEM A4] the merge the attribute guards just passed, at np */
            s.pos[u] = np;
            stats.normalMergeDegenerate  += mergeSt.normalMergeDegenerate;
            stats.normalMergeOpposed     += mergeSt.normalMergeOpposed;
            stats.tangentMergeDegenerate += mergeSt.tangentMergeDegenerate;
            stats.jointAlienRefs         += mergeSt.jointAlienRefs;
            stats.jointUnionGt4          += mergeSt.jointUnionGt4;
            stats.jointWeightSumBad      += mergeSt.jointWeightSumBad;
            if (mergeSt.jointUnionMax > stats.jointUnionMax) stats.jointUnionMax = mergeSt.jointUnionMax;
        }

        /* [QEM A1] ACCUMULATE, never rebuild: the survivor's quadric is Q_u + Q_v and its plane list is the
         * union of both lists, so every later collapse is measured against the ORIGINAL surface of the whole
         * cluster. (The previous code rebuilt Q_u from u's current faces -- each step was judged against the
         * previous step's output, and a fine feature could be flattened one in-budget step at a time.)
         * The lists are kept SORTED and DUPLICATE-FREE (a face's plane sits in all three of its vertices'
         * lists, so a cluster that absorbs two of them would otherwise hold it twice): a linear merge. */
        s.quad[u].add(s.quad[v]);
        s.quad[v] = Quad();
        {
            std::vector<int32_t>& lu = s.vpl[u];
            std::vector<int32_t>& lv = s.vpl[v];
            plMerge.clear();
            plMerge.reserve(lu.size() + lv.size());
            std::set_union(lu.begin(), lu.end(), lv.begin(), lv.end(), std::back_inserter(plMerge));
            lu.swap(plMerge);
            std::vector<int32_t>().swap(lv);
        }
        {   /* [QEM A4] cluster members move into the survivor (order is irrelevant: small into large) */
            std::vector<int32_t>& mu = s.cmem[u];
            std::vector<int32_t>& mv = s.cmem[v];
            if (mu.size() < mv.size()) mu.swap(mv);
            mu.insert(mu.end(), mv.begin(), mv.end());
            std::vector<int32_t>().swap(mv);
        }
        ++s.vver[u];
        ++s.topoEpoch;
        ++stats.collapsesAccepted;
        curArea += bestDA;   /* the true incremental area change of this collapse */

        /* [QEM SEQUENCE] record the step. EXECUTED deviation: the clusters whose fans this collapse changed are u
         * and u's ring (the rewired faces' corners); every original member of each is re-projected onto that
         * cluster's current fan. */
        if (P.recordSteps) {
            double execStep = 0.0;
            /* [SPEED 09-23] only runExec = max(runExec, sqrt(max over members of the nearest-face distance^2)) is kept, so
             * a member with ANY face within max(execStep, runExec^2 (1 - 1e-12)) cannot change it: stop at that face. */
            const double runExec2 = runExec * runExec * (1.0 - 1e-12);
            auto reproject = [&](int32_t x) {
                for (int32_t m : s.cmem[x]) {
                    const V3 pm = v3of(inVerts[(size_t)m].pos);
                    const double thr = std::max(execStep, runExec2);
                    double best = 1e300;
                    bool covered = false;
                    for (int f : s.vtri[x]) {
                        if (!s.triAlive[f]) continue;
                        const double d2 = ptTriDist2(pm, s.pos[s.tri[f][0]], s.pos[s.tri[f][1]], s.pos[s.tri[f][2]]);
                        if (d2 <= thr) { covered = true; break; }
                        if (d2 < best) best = d2;
                    }
                    if (covered) continue;
                    if (best < 1e299 && best > execStep) execStep = best;
                }
            };
            reproject(u);
            {
                ringScratch.clear();
                for (int f : s.vtri[u]) {
                    if (!s.triAlive[f]) continue;
                    for (int k = 0; k < 3; ++k) if (s.tri[f][k] != u) ringScratch.push_back(s.tri[f][k]);
                }
                std::sort(ringScratch.begin(), ringScratch.end());
                ringScratch.erase(std::unique(ringScratch.begin(), ringScratch.end()), ringScratch.end());
                for (int32_t w : ringScratch) if (s.vAlive[w]) reproject(w);
            }
            execStep = std::sqrt(execStep);
            runGeo    = std::max(runGeo, cc.geo[bestIdx]);
            runSlide  = std::max(runSlide, cc.slide[bestIdx]);
            runNormal = std::max(runNormal, cc.nerr[bestIdx]);
            runSkin   = std::max(runSkin, stats.skinL1MaxAccepted);
            runExec   = std::max(runExec, execStep);
            SimplifyStep st;
            st.removed = v; st.survivor = u; st.phase = (uint8_t)phaseIdx;
            st.trisAfter = (uint32_t)s.aliveTris;
            st.key = (float)bestErr;
            st.geoMax = (float)runGeo; st.slideMax = (float)runSlide; st.normalMax = (float)runNormal;
            st.skinL1Max = (float)runSkin; st.execRestMax = (float)runExec;
            runPosed = std::max(runPosed, stats.posedErrAccepted);
            /* [QEM POSED] max of the rest + skin model (now fed the INTERPOLATED skin L1) and the direct bound */
            st.posedMax = (float)std::max(runExec + runSkin * bindRadius, runPosed);
            st.pairNext = pairNextFlag ? 1 : 0;   /* [QEM A5 part 2] */
            P.recordSteps->push_back(st);
        }

        /* RESEED (default ON). Only the popped edge's own entry is consumed by a collapse; the edges
         * whose PRIORITY changed are (u,w) for w in u's NEW 1-ring, and -- critically -- the edges that
         * did not exist before, because a collapse re-points v's faces at u and can therefore create
         * (u,w) for w that was a neighbour of v but not of u. Those new edges have no entry in a heap
         * that was seeded once, so without this push they can NEVER be collapsed: the operator burns
         * through the original edge set and then stops, which is exactly the ~1.5x denser band measured
         * in 2d0e38a1. The loop runs AFTER s.vtri[u] has been swapped, so u's new 1-ring is what it
         * walks, and it covers the newly created edges as well as the stale priorities.
         *
         * The 1-ring staleness GUARANTEE is still carried by `++s.topoEpoch` above: on pop, an entry
         * from an older epoch has its link legality re-validated with the cheap allocation-free stamp
         * test, so a stale PRIORITY can never let an illegal collapse through. */
        if (P.reseed) {
            std::vector<int32_t> touched;
            for (int f : s.vtri[u]) {
                if (!s.triAlive[f]) continue;
                for (int k = 0; k < 3; ++k) if (s.tri[f][k] != u) touched.push_back(s.tri[f][k]);
            }
            std::sort(touched.begin(), touched.end());
            touched.erase(std::unique(touched.begin(), touched.end()), touched.end());
            for (int32_t w : touched) {
                if (!s.vAlive[w]) continue;
                heap.push(computeEntry(std::min(u, w), std::max(u, w)));
            }
        }

        if (simplifyVerifyEnabled()) {
            double c = 0; int64_t b = 0, n = 0, fc = 0;
            meshInvariants(c, b, n, fc);
            /* THE CONTRACT IS RELATIVE TO THE INPUT, because "chi and the non-manifold count are
             * unchanged" is only a valid guarantee on a MANIFOLD input -- and the engine's real band
             * inputs are NOT manifold (measured in-engine: in nm = 1, 3, 41).
             *
             * Collapsing beside a pre-existing non-manifold edge can legitimately REMOVE it (measured:
             * in nm 41 -> out 37, in nm 1 -> out 0), and that changes chi as well. The operator is
             * REPAIRING the input, not damaging it. Failing closed on that refuses the band and throws
             * away the entire reduction for meshes that merely arrived imperfect -- measured as 53
             * refused band builds per run, each falling back to the fidelity-losing R7.1 weld.
             *
             * So, for a manifold input the strict contract stands. For a non-manifold input the
             * guarantee that actually matters is that no NEW non-manifold edge is created (nm must not
             * increase); chi is reported but is not gated, because chi is not a meaningful invariant of
             * a complex that was already non-manifold when it arrived. The boundary is gated exactly in
             * both cases. */
            const bool inputManifold = (inNm == 0 && stats.pinchedVertsIn == 0);
            /* DIRECT VALIDATION of the structural claim, and cheap: the survivor must still be a
             * single fan. If a collapse could create a pinch, this catches it AT the collapse that
             * did it rather than only at the end of the run.
             * R92: `fanComponents` can only OVERSTATE the component count when its 96-face ceiling
             * truncates a high-valence fan, never understate it -- so `<= 1` is accepted directly and
             * only a `> 1` claim is re-measured without the cap. That keeps the hot path allocation-free
             * for every good collapse while making the refusal itself sound. */
            bool pinchCapHit = false;
            const int pinchCapped = fanComponents(u, &pinchCapHit);
            const int pinchExact = (pinchCapped > 1) ? fanComponentsExact(u) : pinchCapped;
            if (pinchCapped > pinchExact) ++s_r92PinchCapArtifacts;
            const bool pinchOK = (pinchExact <= 1);
            const bool chiOK  = inputManifold ? (std::fabs(c - inChi) <= 1e-9) : true;
            const bool nmOK   = (inputManifold ? (n == inNm) : (n <= inNm)) && pinchOK;
            const int64_t expectBnd = inBnd - (int64_t)stats.acceptedBoundaryEdge;
            const bool bndOK = P.allowBoundaryVertexRemoval ? true : (b == expectBnd);
            if (!chiOK || !nmOK || !bndOK) {
                ++stats.topologyViolation;
                if (!firstViolationReported) {
                    firstViolationReported = true;
                    std::fprintf(stdout,
                        "[SIMPLIFY-VIOLATION] FIRST at collapse#%llu u=%d v=%d valence u=%zu v=%zu"
                        " boundaryVert u=%d v=%d sharedNow=%d\n  chi=%.0f (in %.0f) %s  bnd=%lld (exp %lld, in %lld) %s"
                        "  nm=%lld (in %lld) %s  faces=%lld (in %lld)\n  %s\n",
                        (unsigned long long)stats.collapsesAccepted, (int)u, (int)v,
                        valenceU, valenceV, (int)vbU, (int)vbV, sharedNow,
                        c, inChi, chiOK ? "OK" : "*** BREACH ***",
                        (long long)b, (long long)expectBnd, (long long)inBnd, bndOK ? "OK" : "*** BREACH ***",
                        (long long)n, (long long)inNm, nmOK ? "OK" : "*** BREACH ***",
                        (long long)fc, (long long)inFaces, preState.c_str());
                    std::fflush(stdout);
                }
            }
        }
        /* [QEM A5 part 2] commit the seam twin, validated before this side committed, through the same code. */
        if (pend.on) {
            pend.on = false;
            u = pend.u; v = pend.v; cc = pend.cc; bestIdx = pend.bestIdx; bestErr = pend.err; bestDA = pend.dA;
            bestSurvivors = pend.surv; mergedRec = pend.rec; mergeSt = pend.mst;
            pairNextFlag = false;
            if (bestErr > stats.maxErrAccepted) stats.maxErrAccepted = bestErr;
            if (cc.geo[bestIdx] > stats.maxGeoErrAccepted)      stats.maxGeoErrAccepted = cc.geo[bestIdx];
            if (cc.slide[bestIdx] > stats.maxUvSlideAccepted)   stats.maxUvSlideAccepted = cc.slide[bestIdx];
            if (cc.nerr[bestIdx] > stats.maxNormalErrAccepted)  stats.maxNormalErrAccepted = cc.nerr[bestIdx];
            /* [QEM POSED] certificate from pendPE (interpolated), not the survivor-record L1 */
            if (pendPE.evaluated) {
                if (pendPE.bound > stats.posedErrAccepted) stats.posedErrAccepted = pendPE.bound;
                if (pendPE.skinEff > stats.skinL1MaxAccepted) stats.skinL1MaxAccepted = pendPE.skinEff;
            }
            ++stats.seamPairs;
            goto commitCollapse;
        }
    }
        /* [QEM SEQUENCE] next phase: relax the guards and re-seed every live edge. */
        if (stats.cancelled) break;                                                            /* [BUDGET] */
        if (!(P.phases && phaseIdx + 1 < (int)P.nPhases) || s.aliveTris <= stopAt) break;
        ++phaseIdx;
        applyPhase(phaseIdx);
        seedHeap();
    }
    stats.stoppedOnTarget = (s.aliveTris <= stopAt);
    /* [BUDGET review D1] a cancelled run is discarded by every caller (ladder_build tests `cancelled` before
     * topologyViolation): skip the post-condition's two hashed edge maps and the output assembly. */
    if (stats.cancelled) return 0;

    /* PERMANENT POST-CONDITION (not env-gated): the topology invariant must hold on the output.
     * This is what makes the operator SELF-GATING rather than merely believed -- a run whose output
     * violates chi, the boundary count or manifoldness increments topologyViolation, and the caller
     * is expected to refuse that band. Cheap: one O(F) pass. */
    {
        double c = 0; int64_t b = 0, n = 0, fc = 0;
        meshInvariants(c, b, n, fc);
        const bool inputManifold = (inNm == 0 && stats.pinchedVertsIn == 0);
        /* Count pinched vertices in the OUTPUT. A collapse taken under the link condition with two
         * single-fan endpoints cannot create a pinch, so this must never increase -- and if it did, the
         * structural claim above would be false and the band must not ship. */
        int64_t outPinched = 0;
        long long maxOutComps = 0;
        for (int64_t i = 0; i < nv; ++i) {
            if (!s.vAlive[i]) continue;
            bool capHit = false;
            const int capped = fanComponents((int32_t)i, &capHit);
            if (capped <= 1) continue;                     /* one component stays one component */
            const int exact = fanComponentsExact((int32_t)i);
            if (capped > exact) ++s_r92PinchCapArtifacts;
            if (exact > maxOutComps) maxOutComps = exact;
            if (exact > 1) {
                ++outPinched;
                /* R92 DIAGNOSTIC: identify the failing vertex rather than only counting it. */
                size_t fan = 0, rimEdges = 0;
                for (int f : s.vtri[i]) if (s.triAlive[f] && faceHas(f, (int32_t)i)) ++fan;
                for (int f : s.vtri[i]) {
                    if (!s.triAlive[f]) continue;
                    for (int k = 0; k < 3; ++k) {
                        const int32_t a = s.tri[f][k], b = s.tri[f][(k + 1) % 3];
                        if (a == (int32_t)i || b == (int32_t)i) ++rimEdges;
                    }
                }
                if (simplifyVerifyEnabled()) std::printf("[SIMPLIFY-PINCHOUT] vertex=%lld fan=%zu capped=%d exact=%d rimEdgeSlots=%zu"
                            " rimDegree=%u alive=%d  -- %s\n",
                            (long long)i, fan, capped, exact, rimEdges,
                            (unsigned)s.vbndCnt[i], (int)s.vAlive[i],
                            (capped > exact) ? "CAP ARTIFACT (exact says single fan)"
                                             : "REAL PINCH in output");
                if (simplifyVerifyEnabled()) std::fflush(stdout);
            }
        }
        s_r92MaxOutComps = maxOutComps;
        if (simplifyVerifyEnabled()) std::printf("[SIMPLIFY-PINCH-CAP] output pass: maxFanSeen=%lld maxOutComps=%lld outPinched=%lld"
                    " cap-artifacts=%lld in=%llu\n",
                    s_r92MaxFan, maxOutComps, (long long)outPinched, s_r92PinchCapArtifacts,
                    (unsigned long long)stats.pinchedVertsIn);
        if (simplifyVerifyEnabled()) std::fflush(stdout);
        stats.pinchedVertsOut = (uint64_t)outPinched;
        const bool chiOK  = inputManifold ? (std::fabs(c - inChi) <= 1e-9) : true;
        const bool nmOK   = (inputManifold ? (n == inNm) : (n <= inNm))
                         && (outPinched <= (int64_t)stats.pinchedVertsIn);
        const int64_t expectBnd = inBnd - (int64_t)stats.acceptedBoundaryEdge;
        const bool bndOK = P.allowBoundaryVertexRemoval ? true : (b == expectBnd);
        if (!chiOK || !nmOK || !bndOK) {
            ++stats.topologyViolation;
            std::fprintf(stdout,
                "[SIMPLIFY-TOPO-FAIL] output violates the topology invariant: chi %.0f vs in %.0f %s,"
                " bnd %lld vs expected %lld (in %lld, %llu rim collapses) %s, nm %lld vs in %lld %s,"
                " pinched %lld vs in %llu %s [input %s] -- THIS BAND MUST NOT BE USED\n",
                c, inChi, chiOK ? "OK" : "*** BREACH ***",
                (long long)b, (long long)expectBnd, (long long)inBnd,
                (unsigned long long)stats.acceptedBoundaryEdge, bndOK ? "OK" : "*** BREACH ***",
                (long long)n, (long long)inNm, nmOK ? "OK" : "*** BREACH ***",
                (long long)outPinched, (unsigned long long)stats.pinchedVertsIn,
                (outPinched <= (int64_t)stats.pinchedVertsIn) ? "OK" : "*** BREACH ***",
                inputManifold ? "manifold: strict contract"
                              : "NON-manifold (edges or pinched verts): must not get worse");
            std::fflush(stdout);
        }
    }

    /* ------------------------------------------------------------------ output assembly */
    /* [DEDUP C2 2026-09-22 (dC)] IDENTITY SPACE OR COMPACTION.
     *
     * With survivorVerbatim the survivor keeps its OWN source record, so the band's emitted
     * vertex set is an exact subset of the source vertex set -- the precondition for
     * addressing the shared slot. What was still missing is the INDEX SPACE: the compaction
     * below renumbers survivors 0..k-1, which is exactly why the band used to need a vertex
     * buffer of its own. Emitting the SOURCE index instead makes the band's indices valid
     * against mesh.high.vb with no band vertex buffer at all.
     *
     * outVerts is the WHOLE source array here, verbatim, and deliberately so: it is the
     * witness r71_upload_band_slot measures to decide whether the slot owns a vertex buffer
     * (dedupBandOwnsVb). A compacted band is strictly smaller, so the size test alone is
     * already decisive; the copy is what makes the test exact rather than inferred. The copy
     * costs blob and cache bytes that are not uploaded -- recorded as the next step, not
     * hidden here.
     *
     * REQUIRES nv <= 65535 -- a SOURCE index above that does not fit the u16 band IB. Above
     * the ceiling this falls through to the compaction unchanged: the band keeps its own
     * vertex buffer rather than being dropped (the >65535 fallback).
     *
     * The `a < 0` test is not reproduced on this arm: a live face only ever references live
     * vertices (every incident face is rewired to u when v is absorbed), so nothing a live
     * face carries can be rejected by the compaction's remap. */
    /* POST-CONDITION of the delete-only path, measured rather than assumed: no source record was
     * written. If any was (a bug), the output is NOT identity space -- fall through to the
     * compaction, so the band keeps its own vertex buffer (a lost prize, never a wrong draw). */
    if (P.survivorVerbatim) {
        for (int64_t i = 0; i < nv; ++i)
            if (std::memcmp(&s.vtx[i], &inVerts[i], sizeof(SkinnedPBRVertex)) != 0) ++stats.verbatimRecordMismatch;
    }
    const bool dedupIdentityOut = P.survivorVerbatim && nv <= 65535 && stats.verbatimRecordMismatch == 0;
    stats.identityOut = dedupIdentityOut ? 1u : 0u;
    std::vector<SkinnedPBRVertex> ov;
    outRangeStarts.assign(nRanges, 0);
    outRangeCounts.assign(nRanges, 0);
    std::vector<uint16_t> oi;
    if (dedupIdentityOut) {
        for (int64_t i = 0; i < nv; ++i) s.pos[i] = v3of(s.vtx[i].pos);
        for (int64_t r = 0; r < (int64_t)nRanges; ++r) {
            outRangeStarts[r] = (int32_t)oi.size();
            for (int64_t f = 0; f < ntri; ++f) {
                if (!s.triAlive[f] || s.triRange[f] != r) continue;
                const int32_t a = s.tri[f][0], b = s.tri[f][1], c = s.tri[f][2];
                if (a == b || b == c || a == c) continue;
                oi.push_back((uint16_t)a); oi.push_back((uint16_t)b); oi.push_back((uint16_t)c);
            }
            outRangeCounts[r] = (int32_t)oi.size() - outRangeStarts[r];
        }
        ov.assign(inVerts.begin(), inVerts.end());
    } else {
        std::vector<int32_t> remap(nv, -1);
        /* First pass: which vertices are actually referenced by a surviving face (in range order). */
        std::vector<uint8_t> used(nv, 0);
        for (int64_t r = 0; r < (int64_t)nRanges; ++r)
            for (int64_t f = 0; f < ntri; ++f)
                if (s.triAlive[f] && s.triRange[f] == r)
                    for (int k = 0; k < 3; ++k) used[s.tri[f][k]] = 1;
        for (int64_t i = 0; i < nv; ++i) {
            if (!used[i]) continue;
            remap[i] = (int32_t)ov.size();
            ov.push_back(s.vtx[i]);
            s.pos[i] = v3of(s.vtx[i].pos);
        }
        if (ov.size() < 3 || ov.size() > 65535) return 0;
        for (int64_t r = 0; r < (int64_t)nRanges; ++r) {
            outRangeStarts[r] = (int32_t)oi.size();
            for (int64_t f = 0; f < ntri; ++f) {
                if (!s.triAlive[f] || s.triRange[f] != r) continue;
                const int32_t a = remap[s.tri[f][0]], b = remap[s.tri[f][1]], c = remap[s.tri[f][2]];
                if (a < 0 || b < 0 || c < 0) continue;
                if (a == b || b == c || a == c) continue;   /* unreachable by G3, kept as belt-and-braces */
                oi.push_back((uint16_t)a); oi.push_back((uint16_t)b); oi.push_back((uint16_t)c);
            }
            outRangeCounts[r] = (int32_t)oi.size() - outRangeStarts[r];
        }
    }
    if (oi.empty()) return 0;

    outVerts.swap(ov);
    outIdx.swap(oi);
    stats.trisOut = (uint64_t)(outIdx.size() / 3);

    /* Area accounting for the caller's gate. */
    auto meshArea = [](const std::vector<SkinnedPBRVertex>& V, const std::vector<uint16_t>& I) {
        double a = 0.0;
        for (size_t k = 0; k + 2 < I.size(); k += 3) {
            if (I[k] >= V.size() || I[k + 1] >= V.size() || I[k + 2] >= V.size()) continue;   /* [review D2] */
            const V3 A = v3of(V[I[k]].pos), B = v3of(V[I[k + 1]].pos), C = v3of(V[I[k + 2]].pos);
            a += 0.5 * len(cross(B - A, C - A));
        }
        return a;
    };
    stats.areaIn = meshArea(inVerts, inIdx);
    stats.areaOut = meshArea(outVerts, outIdx);
    t_stats = &t_statsStore;   /* [F7] no process-global copy: the caller reads its own thread's run */
    return (uint32_t)outVerts.size();
}

uint32_t simplify_qem_to_vert_frac(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    float                                targetFrac,
    std::vector<SkinnedPBRVertex>&       outVerts,
    std::vector<uint16_t>&               outIdx,
    std::vector<int32_t>&                outRangeStarts,
    std::vector<int32_t>&                outRangeCounts,
    const SimplifyParams&                params)
{
    /* [F7] a no-op return below must not leave the PREVIOUS run's stats readable as this call's. */
    t_statsStore = SimplifyStats();
    t_stats = &t_statsStore;
    const double nv = (double)inVerts.size();
    const double ntri = (double)(inIdx.size() / 3);
    if (nv < 4.0 || ntri < 4.0) return 0;
    /* Ask for the SAME DENSITY the weld's frac means, using this mesh's own tri/vert ratio. */
    const double triPerVert = ntri / nv;
    double want = nv * (double)targetFrac * triPerVert;
    if (want < 4.0) want = 4.0;
    if (want >= ntri) return 0;                       /* nothing to do: caller keeps HIGH */
    return simplify_qem_to_tri_target(inVerts, inIdx, rangeStarts, rangeCounts, rangeCount,
                                      (uint32_t)want, outVerts, outIdx, outRangeStarts, outRangeCounts, params);
}

uint32_t simplify_qem_sequence(
    const std::vector<SkinnedPBRVertex>& inVerts,
    const std::vector<uint16_t>&         inIdx,
    const int32_t*                       rangeStarts,
    const int32_t*                       rangeCounts,
    uint32_t                             rangeCount,
    const SimplifyParams&                base,
    std::vector<SimplifyStep>&           steps)
{
    steps.clear();
    /* [BUDGET review D1] already cancelled: do not start (no seed, no output); the caller reads `cancelled`. */
    if (t_cancel && t_cancel()) {
        t_statsStore = SimplifyStats();
        t_statsStore.cancelled = 1;
        t_stats = &t_statsStore;
        return 0;
    }
    SimplifyParams p = base;
    p.survivorVerbatim = true;          /* delete-only: every level's vertex set is a subset of the source */
    p.recordSteps = &steps;
    std::vector<SkinnedPBRVertex> ov;
    std::vector<uint16_t> oi;
    std::vector<int32_t> os, oc;
    (void)simplify_qem_to_tri_target(inVerts, inIdx, rangeStarts, rangeCounts, rangeCount, 4u,
                                     ov, oi, os, oc, p);
    if (t_statsStore.cancelled) { steps.clear(); return 0; }   /* [BUDGET review D1] a partial sequence is never used */
    return (uint32_t)steps.size();
}
