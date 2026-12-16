/* fidelity_gate.cpp - THE PER-BUILD FIDELITY GATE for the decimator, v2.
 *
 * v1: dC, 2026-09-20 (F1, 6a92430b).  v2: Opus 5.5 gate worker, 2026-09-22, after the independent review
 * (memory/_OPUS55_DECIMATOR_REVIEW_QEMCORE_2026-09-22.md A2/A6/A8/A9) found v1 mis-projected, and after the
 * owner's 17:13 ruling that LOSSLESS means PIXEL-IDENTICAL ON vs OFF at the screen's resolution.
 *
 * WHAT CHANGED IN v2 (each item has a positive control in runControls()):
 *   A2  PROJECTION RADIUS. v1 projected at d = wr/(1.25*theta) with wr = the band INPUT's bind-space radius
 *       (median 0.073 m). The draw path selects bands with wr = max(0.87*primScale, ATTACHMENT_MIN_RADIUS=3.0)
 *       for attachments and 0.87*primScale for animesh (draw_builder.cpp skBuildSlot). drawRadius() below is
 *       that function; every px number in v2 is projected with it. The v1 projection is still printed as
 *       *_old columns so the two can be compared row by row.
 *   A6  PER-BAND THETA + RESOLUTION. band1 uses theta*, band2 uses theta2, both with the 1.25 latch guard,
 *       both scaled 1080/H exactly as r71_genlod_theta_star()/r71_genlod_theta2() scale them. Rows are
 *       computed at 1080p and 2160p. (Because theta scales with 1/H the band's nearest pixel scale is
 *       resolution-independent; the gate computes both and prints both rather than assuming it.)
 *   A8  REFUSALS ARE MEASURED. v1 `continue`d past an operator refusal. v2 calls the makeBand decision
 *       (mesh_build_band_ex_for_gate): a refusal falls through to the weld exactly as the engine does, and the
 *       weld band that would ship is measured. Refusals and fallbacks are counted per band.
 *   A9a THE SHIPPING INPUT. The default-ON R7.4 seam weld is applied before the bands (mesh_seam_weld_for_gate),
 *       and the engine's full 159-joint skeleton is installed (v1 used 21 joints, which remapped most joints to
 *       the pelvis and changed the seam weld's attribute test and the weld's joint-aware key).
 *   A9b SILHOUETTE = EVERY PIXEL OF THE MASK XOR, 13 unique orthographic directions (3 axes, 6 face diagonals,
 *       4 body diagonals), 8x supersampled. v1 tested only boundary pixels of 3 axis views, so a hole or crack
 *       inside the outline read 0 px.
 *   A9c DENSE, CERTIFIED SAMPLING. Every triangle is sampled on a barycentric lattice with spacing <= 0.1 px at
 *       the band's nearest drawn distance; the distance field is 1-Lipschitz, so worst_true <= worst_sampled +
 *       rho (rho = lattice covering radius), and v2 reports that certified upper bound. p90 is AREA-WEIGHTED.
 *       Nearest-triangle queries use an exact BVH (branch and bound).
 *   A9d POSED ROWS. Three canonical poses (arms down + head turn; elbows/hips/knees bent; torso twist + wrists
 *       + ankles) skinned with the shader's rule (sum_k w_k * M_jk, no renormalisation), pivots from the mesh's
 *       own inverse-bind matrices, hierarchy from Skeleton.hs. Band vertices carry their OWN (blended or
 *       verbatim) weights, which is exactly what rest-pose rows cannot see.
 *   A9e POSITIVE CONTROLS: known delta displacement reads delta*ppm; a synthetic hole is caught (and the v1
 *       boundary-only metric is shown missing it); A/A = 0; posed identity = rest.
 *   A9f TRANSITIONS. band2<->band1 at the stateless switch distance wr/theta* (surface + silhouette + image);
 *       HIGH<->band2 at the enter distance wr/theta2 and the leave distance wr/(1.25*theta2) (image).
 *   IMG THE OWNER'S LOSSLESS DEFINITION (17:13): a shaded software raster (Lambert on the interpolated vertex
 *       normal + a UV-driven procedural texture, 8-bit output, z-buffer, point-sampled pixel centres, no culling),
 *       HIGH vs band at the band's switch distances, at 1920x1080 and 3840x2160, 8 view directions. Differing
 *       pixels are counted exactly (any channel >= 1 LSB, or coverage), plus a >= 4 LSB column, as a fraction of
 *       the full frame and of the object's footprint. The geometric px bar is a PROXY column; this is the
 *       definition.
 *
 * usage:
 *   fidelity-gate --manifest <list> --out <rows.tsv> [--json <summary.json>] [--arm <name>]
 *                 [--ceiling engine|none|drawpx:<px>] [--max-rigged 200] [--threads 10]
 *                 [--spacing-px 0.1] [--ss 8] [--no-posed] [--no-image] [--controls-only] [--git <sha>]
 * The engine configuration (OPENGIRL_GENLOD_* and OPENGIRL_DEDUP_VERBATIM) is read from the ENVIRONMENT by the
 * engine itself, exactly as a bench leg would set it, and recorded in the output.
 */
#include "../opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decode.h"
#include "mesh_decimate.h"
#include "mesh_simplify.h"
#include "renderer_types.h"
#include "fidelity_raster.h"

#include <algorithm>
#include <atomic>
#include <cctype>
#include <cstdarg>
#include <chrono>
#include <tuple>
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <fstream>
#include <map>
#include <mutex>
#include <numeric>
#include <set>
#include <sstream>
#include <string>
#include <thread>
#include <vector>

using namespace fidelity_raster;


/* ------------------------------------------------------------------ the draw path's radius (A2) */
/* Mirrors draw_builder.cpp: ATTACHMENT_MIN_RADIUS = 3.0f, PRIM_RADIUS_FACTOR = 0.87f, and skBuildSlot's
 *   wr = (obj.parentId != 0) ? max(c.mx * PRIM_RADIUS_FACTOR, ATTACHMENT_MIN_RADIUS) : c.mx * PRIM_RADIUS_FACTOR
 * The gate has no prim scale (the manifest is mesh assets, not objects), so attachment rows use the floor
 * (3.0 m), which is the NEAREST any attachment with primScale <= 3.45 m is ever banded -- the worst case.
 * Animesh has no floor: its px scale by 3.0 / (0.87 * primScale) against the attachment rows. */
static const double kAttachmentMinRadius = 3.0;
static const double kPrimRadiusFactor = 0.87;
static double drawRadius(bool attachment, double primScale) {
    const double r = kPrimRadiusFactor * primScale;
    return attachment ? std::max(r, kAttachmentMinRadius) : r;
}


/* ------------------------------------------------------------------ certified lattice sampling (A9c) */
struct DirStats {
    double maxD = 0.0;          /* sampled max distance (m) */
    double rho = 0.0;           /* lattice covering radius (m): true max <= maxD + rho */
    double p90 = 0.0;           /* area-weighted p90 (m) */
    size_t n = 0;
};

static double weightedPercentile(std::vector<std::pair<double, double> >& dw, double q) {
    if (dw.empty()) return 0.0;
    std::sort(dw.begin(), dw.end());
    double tot = 0.0;
    for (size_t i = 0; i < dw.size(); ++i) tot += dw[i].second;
    if (!(tot > 0.0)) return dw[(size_t)std::floor(q * (double)(dw.size() - 1))].first;
    const double target = q * tot;
    double acc = 0.0;
    for (size_t i = 0; i < dw.size(); ++i) {
        acc += dw[i].second;
        if (acc >= target) return dw[i].first;
    }
    return dw.back().first;
}

/* Samples every triangle of A on a barycentric lattice with spacing <= h (world), queries the distance to B.
 * If the total would exceed `cap`, h is widened (and rho grows, and is reported). */
static DirStats directedDistance(const Surf& A, const Bvh& bB, double h, size_t cap) {
    DirStats r;
    const size_t nt = A.nt();
    if (nt == 0 || bB.nodes.empty()) return r;
    const int nmax = 256;
    std::vector<int> nsub(nt, 1);
    for (int pass = 0; pass < 8; ++pass) {
        size_t total = 0;
        for (size_t f = 0; f < nt; ++f) {
            const double* a = &A.v[3 * (size_t)A.t[3 * f + 0]];
            const double* b = &A.v[3 * (size_t)A.t[3 * f + 1]];
            const double* c = &A.v[3 * (size_t)A.t[3 * f + 2]];
            double L = std::sqrt(std::max(ptSegDist2(a, b, b), std::max(ptSegDist2(b, c, c), ptSegDist2(c, a, a))));
            int n = (h > 0.0) ? (int)std::ceil(L / h) : 1;
            if (n < 1) n = 1;
            if (n > nmax) n = nmax;
            nsub[f] = n;
            total += (size_t)(n + 1) * (size_t)(n + 2) / 2;
        }
        if (total <= cap || pass == 7) break;
        h *= std::sqrt((double)total / (double)cap) * 1.05;
    }
    std::vector<std::pair<double, double> > dw;
    double prevP[3] = { 0, 0, 0 };
    double prevD = -1.0;
    for (size_t f = 0; f < nt; ++f) {
        const double* a = &A.v[3 * (size_t)A.t[3 * f + 0]];
        const double* b = &A.v[3 * (size_t)A.t[3 * f + 1]];
        const double* c = &A.v[3 * (size_t)A.t[3 * f + 2]];
        double ab[3] = { b[0] - a[0], b[1] - a[1], b[2] - a[2] };
        double ac[3] = { c[0] - a[0], c[1] - a[1], c[2] - a[2] };
        double cr[3];
        cross3(ab, ac, cr);
        const double area = 0.5 * std::sqrt(dot3(cr, cr));
        const double L = std::sqrt(std::max(ptSegDist2(a, b, b), std::max(ptSegDist2(b, c, c), ptSegDist2(c, a, a))));
        const int n = nsub[f];
        const double cnt = (double)(n + 1) * (double)(n + 2) / 2.0;
        const double w = area / cnt;
        r.rho = std::max(r.rho, (L / (double)n) / std::sqrt(3.0));
        for (int i = 0; i <= n; ++i) {
            for (int j = 0; j <= n - i; ++j) {
                const int k = n - i - j;
                double p[3];
                for (int e = 0; e < 3; ++e) p[e] = ((double)i * a[e] + (double)j * b[e] + (double)k * c[e]) / (double)n;
                double bound = 1e300;
                if (prevD >= 0.0) {
                    const double dx = p[0] - prevP[0], dy = p[1] - prevP[1], dz = p[2] - prevP[2];
                    const double ub = (prevD + std::sqrt(dx * dx + dy * dy + dz * dz)) * (1.0 + 1e-9) + 1e-15;
                    bound = ub * ub;
                }
                const double d = std::sqrt(bB.nearest2(p, bound));
                dw.push_back(std::make_pair(d, w));
                if (d > r.maxD) r.maxD = d;
                prevD = d;
                prevP[0] = p[0]; prevP[1] = p[1]; prevP[2] = p[2];
            }
        }
    }
    r.n = dw.size();
    r.p90 = weightedPercentile(dw, 0.90);
    return r;
}

struct SurfMetric {
    double worst = 0.0, worstUB = 0.0, p90 = 0.0, rho = 0.0;   /* metres */
    size_t samples = 0;
    bool ok = false;
};

static SurfMetric surfaceMetric(const Surf& A, const Bvh& bA, const Surf& B, const Bvh& bB, double h, size_t cap) {
    SurfMetric m;
    if (A.nt() == 0 || B.nt() == 0) return m;
    const DirStats f = directedDistance(A, bB, h, cap);
    const DirStats r = directedDistance(B, bA, h, cap);
    m.worst = std::max(f.maxD, r.maxD);
    m.worstUB = std::max(f.maxD + f.rho, r.maxD + r.rho);
    m.p90 = std::max(f.p90, r.p90);
    m.rho = std::max(f.rho, r.rho);
    m.samples = f.n + r.n;
    m.ok = true;
    return m;
}

/* ------------------------------------------------------------------ silhouette XOR (A9b) */
static const double kDirs13[13][3] = {
    { 1, 0, 0 }, { 0, 1, 0 }, { 0, 0, 1 },
    { 1, 1, 0 }, { 1, -1, 0 }, { 1, 0, 1 }, { 1, 0, -1 }, { 0, 1, 1 }, { 0, 1, -1 },
    { 1, 1, 1 }, { 1, 1, -1 }, { 1, -1, 1 }, { -1, 1, 1 } };
static const int kDirs7[7] = { 0, 1, 2, 9, 10, 11, 12 };   /* posed rows: axes + body diagonals */

static void basisFor(const double* d0, double* u, double* v) {
    double d[3] = { d0[0], d0[1], d0[2] };
    norm3(d);
    double up[3] = { 0, 0, 1 };
    if (std::fabs(d[2]) > 0.9) { up[0] = 0; up[1] = 1; up[2] = 0; }
    cross3(up, d, u);
    norm3(u);
    cross3(d, u, v);
    norm3(v);
}

static void rasterMask(const Surf& m, const double* u, const double* v, double ox, double oy, double scale,
                       int W, int H, std::vector<uint8_t>& mask) {
    mask.assign((size_t)W * H, 0);
    std::vector<double> px(m.nv()), py(m.nv());
    for (size_t i = 0; i < m.nv(); ++i) {
        px[i] = (dot3(&m.v[3 * i], u) - ox) * scale;
        py[i] = (dot3(&m.v[3 * i], v) - oy) * scale;
    }
    for (size_t f = 0; f < m.nt(); ++f) {
        const int i0 = m.t[3 * f], i1 = m.t[3 * f + 1], i2 = m.t[3 * f + 2];
        const double x0 = px[i0], y0 = py[i0], x1 = px[i1], y1 = py[i1], x2 = px[i2], y2 = py[i2];
        const double area = (x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0);
        if (!(std::fabs(area) > 1e-12)) continue;
        int ix0 = (int)std::floor(std::min(x0, std::min(x1, x2)));
        int ix1 = (int)std::ceil(std::max(x0, std::max(x1, x2)));
        int iy0 = (int)std::floor(std::min(y0, std::min(y1, y2)));
        int iy1 = (int)std::ceil(std::max(y0, std::max(y1, y2)));
        ix0 = std::max(ix0, 0); iy0 = std::max(iy0, 0);
        ix1 = std::min(ix1, W - 1); iy1 = std::min(iy1, H - 1);
        const double inv = 1.0 / area;
        for (int y = iy0; y <= iy1; ++y) {
            const double cy = (double)y + 0.5;
            for (int x = ix0; x <= ix1; ++x) {
                const double cx = (double)x + 0.5;
                const double w0 = ((x1 - cx) * (y2 - cy) - (x2 - cx) * (y1 - cy)) * inv;
                const double w1 = ((x2 - cx) * (y0 - cy) - (x0 - cx) * (y2 - cy)) * inv;
                const double w2 = 1.0 - w0 - w1;
                if (w0 >= -1e-12 && w1 >= -1e-12 && w2 >= -1e-12) mask[(size_t)y * W + x] = 1;
            }
        }
    }
}

static void edt1d(const double* f, int n, double* d, std::vector<int>& v, std::vector<double>& z) {
    v.assign((size_t)n, 0);
    z.assign((size_t)n + 1, 0.0);
    int k = 0;
    v[0] = 0; z[0] = -1e300; z[1] = 1e300;
    for (int q = 1; q < n; ++q) {
        double s = ((f[q] + (double)q * q) - (f[v[k]] + (double)v[k] * v[k])) / (2.0 * q - 2.0 * v[k]);
        while (s <= z[k]) {
            --k;
            s = ((f[q] + (double)q * q) - (f[v[k]] + (double)v[k] * v[k])) / (2.0 * q - 2.0 * v[k]);
        }
        ++k;
        v[k] = q; z[k] = s; z[k + 1] = 1e300;
    }
    k = 0;
    for (int q = 0; q < n; ++q) {
        while (z[k + 1] < (double)q) ++k;
        const double dq = (double)(q - v[k]);
        d[q] = dq * dq + f[v[k]];
    }
}

/* squared distance (grid px) from every pixel to the nearest SOLID pixel of mask */
static void distanceTransform(const std::vector<uint8_t>& mask, int W, int H, std::vector<double>& out) {
    const double INF = 1e20;
    out.assign((size_t)W * H, INF);
    for (size_t i = 0; i < mask.size(); ++i) if (mask[i]) out[i] = 0.0;
    std::vector<double> col((size_t)std::max(W, H)), res((size_t)std::max(W, H));
    std::vector<int> vv;
    std::vector<double> zz;
    for (int x = 0; x < W; ++x) {
        for (int y = 0; y < H; ++y) col[y] = out[(size_t)y * W + x];
        edt1d(col.data(), H, res.data(), vv, zz);
        for (int y = 0; y < H; ++y) out[(size_t)y * W + x] = res[y];
    }
    for (int y = 0; y < H; ++y) {
        edt1d(&out[(size_t)y * W], W, res.data(), vv, zz);
        std::memcpy(&out[(size_t)y * W], res.data(), sizeof(double) * (size_t)W);
    }
}

static bool isBoundaryPx(const std::vector<uint8_t>& m, int W, int H, int x, int y) {
    if (!m[(size_t)y * W + x]) return false;
    if (x == 0 || y == 0 || x == W - 1 || y == H - 1) return true;
    return !(m[(size_t)(y - 1) * W + x] && m[(size_t)(y + 1) * W + x] && m[(size_t)y * W + x - 1] && m[(size_t)y * W + x + 1]);
}

struct SilResult {
    double hausPx = 0.0;       /* XOR Hausdorff, display px (max over views) */
    double legacyPx = 0.0;     /* v1's boundary-only metric on the same masks (controls only) */
    double uncovPx2 = 0.0;     /* max over views: ref-covered pixels the band does not cover (display px^2) */
    double extraPx2 = 0.0;     /* max over views: band-covered pixels outside the ref (display px^2) */
    int views = 0, skipped = 0, vanished = 0;
    int ssMin = 0;
};

static SilResult silhouetteXor(const Surf& A, const Surf& B, double ppm, int ss, const int* dirIdx, int nDirs,
                               bool legacy = false, int maxGridPx = 4000000) {
    SilResult r;
    r.ssMin = ss;
    for (int di = 0; di < nDirs; ++di) {
        const double* d = kDirs13[dirIdx ? dirIdx[di] : di];
        double u[3], v[3];
        basisFor(d, u, v);
        double ulo = 1e300, uhi = -1e300, vlo = 1e300, vhi = -1e300;
        const Surf* both[2] = { &A, &B };
        for (int s = 0; s < 2; ++s)
            for (size_t i = 0; i < both[s]->nv(); ++i) {
                const double pu = dot3(&both[s]->v[3 * i], u), pv = dot3(&both[s]->v[3 * i], v);
                ulo = std::min(ulo, pu); uhi = std::max(uhi, pu);
                vlo = std::min(vlo, pv); vhi = std::max(vhi, pv);
            }
        if (!(uhi > ulo) || !(vhi > vlo)) { ++r.skipped; continue; }
        if ((uhi - ulo) * ppm < 1.0 || (vhi - vlo) * ppm < 1.0) { ++r.skipped; continue; }
        int sse = ss;
        int W = 0, H = 0;
        for (;;) {
            const double scale = ppm * sse;
            const int margin = 4 * sse;
            W = (int)std::ceil((uhi - ulo) * scale) + 2 * margin;
            H = (int)std::ceil((vhi - vlo) * scale) + 2 * margin;
            if ((double)W * (double)H <= (double)maxGridPx || sse == 1) break;
            sse = std::max(1, sse / 2);
        }
        r.ssMin = std::min(r.ssMin, sse);
        const double scale = ppm * sse;
        const double ox = ulo - 4.0 / ppm, oy = vlo - 4.0 / ppm;
        std::vector<uint8_t> ma, mb;
        rasterMask(A, u, v, ox, oy, scale, W, H, ma);
        rasterMask(B, u, v, ox, oy, scale, W, H, mb);
        long ca = 0, cb = 0, xa = 0, xb = 0;
        for (size_t i = 0; i < ma.size(); ++i) {
            ca += ma[i]; cb += mb[i];
            if (ma[i] && !mb[i]) ++xa;
            if (mb[i] && !ma[i]) ++xb;
        }
        ++r.views;
        /* v1 skipped views where both masks were < 4 px and reported the GRID DIAGONAL when only one was:
         * an arbitrary threshold that turned a small mesh whose coverage straddled it into a 10-20 px
         * "deviation" (seen in the v2 smoke run: 16.45 px silhouette against a 0.45 px surface Hausdorff,
         * which is geometrically impossible -- an orthographic coverage set is the projection of the surface,
         * so its Hausdorff cannot exceed the 3D one beyond raster quantisation). v2: skip only when BOTH are
         * empty; when exactly ONE is empty (all its triangles are slivers that miss every sample centre),
         * measure the covered side against the empty mesh's projected VERTICES, which is where it really is. */
        if (ca == 0 && cb == 0) { ++r.skipped; continue; }
        if (ca == 0 || cb == 0) {
            ++r.vanished;
            const Surf& E = (ca == 0) ? A : B;
            const std::vector<uint8_t>& full = (ca == 0) ? mb : ma;
            std::vector<uint8_t> pts((size_t)W * H, 0);
            for (size_t i = 0; i < E.nv(); ++i) {
                const int x = (int)std::floor((dot3(&E.v[3 * i], u) - ox) * scale);
                const int y = (int)std::floor((dot3(&E.v[3 * i], v) - oy) * scale);
                if (x >= 0 && y >= 0 && x < W && y < H) pts[(size_t)y * W + x] = 1;
            }
            std::vector<double> dtp;
            distanceTransform(pts, W, H, dtp);
            double w2 = 0.0;
            for (size_t i = 0; i < full.size(); ++i) if (full[i]) w2 = std::max(w2, dtp[i]);
            r.hausPx = std::max(r.hausPx, std::sqrt(w2) / sse);
            continue;
        }
        r.uncovPx2 = std::max(r.uncovPx2, (double)xa / ((double)sse * sse));
        r.extraPx2 = std::max(r.extraPx2, (double)xb / ((double)sse * sse));
        if (xa == 0 && xb == 0 && !legacy) continue;
        std::vector<double> dta, dtb;
        distanceTransform(ma, W, H, dta);
        distanceTransform(mb, W, H, dtb);
        double worst2 = 0.0;
        for (size_t i = 0; i < ma.size(); ++i) {
            if (ma[i] && !mb[i]) worst2 = std::max(worst2, dtb[i]);
            else if (mb[i] && !ma[i]) worst2 = std::max(worst2, dta[i]);
        }
        r.hausPx = std::max(r.hausPx, std::sqrt(worst2) / sse);
        if (legacy) {
            double lw2 = 0.0;
            for (int y = 0; y < H; ++y)
                for (int x = 0; x < W; ++x) {
                    if (isBoundaryPx(ma, W, H, x, y)) lw2 = std::max(lw2, dtb[(size_t)y * W + x]);
                    if (isBoundaryPx(mb, W, H, x, y)) lw2 = std::max(lw2, dta[(size_t)y * W + x]);
                }
            r.legacyPx = std::max(r.legacyPx, std::sqrt(lw2) / sse);
        }
    }
    return r;
}

/* ------------------------------------------------------------------ shaded image diff (owner's LOSSLESS def) */

struct Img {
    int x0 = 0, y0 = 0, w = 0, h = 0;
    std::vector<uint8_t> rgb, cov;
};


static void renderShaded(const Surf& m, const Cam& c, int x0, int y0, int w, int h, Img& out,
                         const std::vector<int>* triOrder = nullptr) {
    out.x0 = x0; out.y0 = y0; out.w = w; out.h = h;
    out.rgb.assign((size_t)w * h * 3, 0);
    out.cov.assign((size_t)w * h, 0);
    std::vector<double> zbuf((size_t)w * h, DBL_MAX);
    std::vector<double> sx, sy, iz;
    projectSurf(m, c, sx, sy, iz);
    const double twoPiF = 2.0 * kPi * 8.0;   /* procedural texture: 8 cycles per UV unit */
    const size_t nt = m.nt();
    for (size_t ff = 0; ff < nt; ++ff) {
        const size_t f = triOrder ? (size_t)(*triOrder)[ff] : ff;
        const int i0 = m.t[3 * f], i1 = m.t[3 * f + 1], i2 = m.t[3 * f + 2];
        if (iz[i0] <= 0.0 || iz[i1] <= 0.0 || iz[i2] <= 0.0) continue;
        const double X0 = sx[i0], Y0 = sy[i0], X1 = sx[i1], Y1 = sy[i1], X2 = sx[i2], Y2 = sy[i2];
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
                const double q = b0 * iz[i0] + b1 * iz[i1] + b2 * iz[i2];
                if (!(q > 0.0)) continue;
                const double z = 1.0 / q;
                const size_t pi = (size_t)(y - y0) * w + (size_t)(x - x0);
                if (!(z < zbuf[pi])) continue;
                zbuf[pi] = z;
                const double p0 = b0 * iz[i0] / q, p1 = b1 * iz[i1] / q, p2 = b2 * iz[i2] / q;
                double n[3];
                for (int k = 0; k < 3; ++k)
                    n[k] = p0 * m.n[3 * (size_t)i0 + k] + p1 * m.n[3 * (size_t)i1 + k] + p2 * m.n[3 * (size_t)i2 + k];
                const double nl = std::sqrt(dot3(n, n));
                if (nl > 1e-20) { n[0] /= nl; n[1] /= nl; n[2] /= nl; }
                else { n[0] = -c.fwd[0]; n[1] = -c.fwd[1]; n[2] = -c.fwd[2]; }
                if (dot3(n, c.fwd) > 0.0) { n[0] = -n[0]; n[1] = -n[1]; n[2] = -n[2]; }   /* two-sided */
                const double lam = std::max(0.0, dot3(n, c.light));
                const double u = p0 * m.uv[2 * (size_t)i0] + p1 * m.uv[2 * (size_t)i1] + p2 * m.uv[2 * (size_t)i2];
                const double v = p0 * m.uv[2 * (size_t)i0 + 1] + p1 * m.uv[2 * (size_t)i1 + 1] + p2 * m.uv[2 * (size_t)i2 + 1];
                out.rgb[3 * pi + 0] = q8(0.2 + 0.8 * lam);
                out.rgb[3 * pi + 1] = q8(0.5 + 0.5 * std::sin(twoPiF * u));
                out.rgb[3 * pi + 2] = q8(0.5 + 0.5 * std::sin(twoPiF * v));
                out.cov[pi] = 1;
            }
        }
    }
}


struct ImgRow {
    long diffPx = 0, diff4Px = 0, covPx = 0, footPx = 0;   /* worst view */
    long sumDiffPx = 0;                                     /* all views */
    double fracFrame = 0.0, fracFoot = 0.0;                 /* worst view */
    int W = 0, H = 0, views = 0, identicalViews = 0;
};


static ImgRow imageDiff(const Surf& A, const Surf& B, const double* center, double dist, int H,
                        const std::vector<int>* orderB = nullptr) {
    ImgRow r;
    r.H = H;
    r.W = (H * 16) / 9;
    for (int vi = 0; vi < 8; ++vi) {
        const double az = kImgViews[vi][0] * kPi / 180.0, el = kImgViews[vi][1] * kPi / 180.0;
        const double dir[3] = { std::cos(el) * std::cos(az), std::cos(el) * std::sin(az), std::sin(el) };
        const Cam c = makeCam(center, dir, dist, H);
        double xlo = 1e300, xhi = -1e300, ylo = 1e300, yhi = -1e300;
        screenBox(A, c, xlo, xhi, ylo, yhi);
        screenBox(B, c, xlo, xhi, ylo, yhi);
        if (!(xhi >= xlo)) continue;
        int x0 = std::max(0, (int)std::floor(xlo) - 2), x1 = std::min(c.W - 1, (int)std::ceil(xhi) + 2);
        int y0 = std::max(0, (int)std::floor(ylo) - 2), y1 = std::min(c.H - 1, (int)std::ceil(yhi) + 2);
        if (x1 < x0 || y1 < y0) continue;
        Img ia, ib;
        renderShaded(A, c, x0, y0, x1 - x0 + 1, y1 - y0 + 1, ia);
        renderShaded(B, c, x0, y0, x1 - x0 + 1, y1 - y0 + 1, ib, orderB);
        long diff = 0, diff4 = 0, cov = 0, foot = 0;
        for (size_t p = 0; p < ia.cov.size(); ++p) {
            const bool ca = ia.cov[p] != 0, cb = ib.cov[p] != 0;
            if (ca || cb) ++foot;
            if (ca != cb) { ++cov; ++diff; ++diff4; continue; }
            if (!ca) continue;
            int md = 0;
            for (int k = 0; k < 3; ++k) md = std::max(md, std::abs((int)ia.rgb[3 * p + k] - (int)ib.rgb[3 * p + k]));
            if (md >= 1) ++diff;
            if (md >= 4) ++diff4;
        }
        ++r.views;
        if (diff == 0) ++r.identicalViews;
        r.sumDiffPx += diff;
        if (diff > r.diffPx || (diff == r.diffPx && foot > r.footPx)) {
            r.diffPx = diff; r.diff4Px = diff4; r.covPx = cov; r.footPx = foot;
        }
    }
    r.fracFrame = (double)r.diffPx / ((double)r.W * (double)r.H);
    r.fracFoot = r.footPx > 0 ? (double)r.diffPx / (double)r.footPx : 0.0;
    return r;
}


/* ------------------------------------------------------------------ config */
struct Cfg {
    std::string manifest, outPath, jsonPath, arm = "arm", git = "unknown";
    std::string ceiling = "engine";   /* engine | none | drawpx:<px> */
    double ceilingPx = 0.0;
    int maxRigged = 200, threads = 10, ss = 8;
    double spacingPx = 0.1;
    size_t sampleCap = 2500000;
    bool posed = true, image = true, controlsOnly = false, noControls = false;
    bool image3 = false;              /* round 2: strictness levels, certified distance, attribute split */
    bool r3 = false;                  /* R3 gate modes: dolly + posed (implies image3) */
    double ladderSteps = 6.0;         /* ladder steps per octave of pixels-per-metre */
    double ladderRadiusPx = 256.0;    /* nearest ladder step: object radius in px (and never nearer than 1 m) */
    double thetaBase = 0.0625, theta2Base = 0.125;
    float frac1 = 0.08f, frac2 = 0.32f;
    bool rim1 = true;
};

static double thetaAt(double base, int H) { return base * (1080.0 / (double)H); }
static double ppmAt(int H, double dist) { return (double)H / (2.0 * kTanHalfFov * dist); }

/* The explicit ceiling the A2+A6 engine fix would derive: px budget at the band's NEAREST drawn distance
 * wrDraw/(1.25*theta_band), resolution-independent (theta scales with 1/H), floored at 1 micron. */
static double drawCeilingWorld(double px, double wrDraw, double thetaBandBase) {
    const double e = px * wrDraw * 2.0 * kTanHalfFov / (1.25 * thetaBandBase * 1080.0);
    return (e > 1.0e-6) ? e : 1.0e-6;
}

/* ------------------------------------------------------------------ output rows */
static std::mutex g_outMu;
static std::ofstream g_out;
static void emit(const std::string& s) {
    std::lock_guard<std::mutex> lk(g_outMu);
    g_out << s << "\n";
}
static std::string fmt(const char* f, ...) {
    char buf[4096];
    va_list ap;
    va_start(ap, f);
    std::vsnprintf(buf, sizeof(buf), f, ap);
    va_end(ap);
    return std::string(buf);
}

/* ------------------------------------------------------------------ positive controls (A9e) */
static void icosphere(int level, double R, Surf& s) {
    const double t = (1.0 + std::sqrt(5.0)) / 2.0;
    std::vector<double> v = { -1, t, 0, 1, t, 0, -1, -t, 0, 1, -t, 0, 0, -1, t, 0, 1, t, 0, -1, -t, 0, 1, -t,
                              t, 0, -1, t, 0, 1, -t, 0, -1, -t, 0, 1 };
    std::vector<int> f = { 0, 11, 5, 0, 5, 1, 0, 1, 7, 0, 7, 10, 0, 10, 11, 1, 5, 9, 5, 11, 4, 11, 10, 2, 10, 7, 6, 7, 1, 8,
                           3, 9, 4, 3, 4, 2, 3, 2, 6, 3, 6, 8, 3, 8, 9, 4, 9, 5, 2, 4, 11, 6, 2, 10, 8, 6, 7, 9, 8, 1 };
    for (size_t i = 0; i < v.size(); i += 3) { double p[3] = { v[i], v[i + 1], v[i + 2] }; norm3(p); v[i] = p[0]; v[i + 1] = p[1]; v[i + 2] = p[2]; }
    for (int l = 0; l < level; ++l) {
        std::map<std::pair<int, int>, int> mid;
        std::vector<int> nf;
        auto midp = [&](int a, int b) {
            const std::pair<int, int> key(std::min(a, b), std::max(a, b));
            auto it = mid.find(key);
            if (it != mid.end()) return it->second;
            double p[3] = { (v[3 * a] + v[3 * b]) / 2, (v[3 * a + 1] + v[3 * b + 1]) / 2, (v[3 * a + 2] + v[3 * b + 2]) / 2 };
            norm3(p);
            const int id = (int)(v.size() / 3);
            v.push_back(p[0]); v.push_back(p[1]); v.push_back(p[2]);
            mid[key] = id;
            return id;
        };
        for (size_t i = 0; i < f.size(); i += 3) {
            const int a = f[i], b = f[i + 1], c = f[i + 2];
            const int ab = midp(a, b), bc = midp(b, c), ca = midp(c, a);
            const int nn[12] = { a, ab, ca, b, bc, ab, c, ca, bc, ab, bc, ca };
            nf.insert(nf.end(), nn, nn + 12);
        }
        f.swap(nf);
    }
    s = Surf();
    s.t = f;
    for (size_t i = 0; i < v.size(); i += 3) {
        for (int k = 0; k < 3; ++k) { s.v.push_back(v[i + k] * R); s.n.push_back((float)v[i + k]); }
        s.uv.push_back((float)(0.5 + std::atan2(v[i + 1], v[i]) / (2 * kPi)));
        { double tx = -v[i + 1], ty = v[i], tl = std::sqrt(tx * tx + ty * ty); if (tl < 1e-9) { tx = 1; ty = 0; tl = 1; }
          s.tg.push_back((float)(tx / tl)); s.tg.push_back((float)(ty / tl)); s.tg.push_back(0.0f); s.tg.push_back(1.0f); }
        s.uv.push_back((float)(0.5 + std::asin(std::max(-1.0, std::min(1.0, v[i + 2]))) / kPi));
    }
}

static void gridSheet(int n, double size, Surf& s) {
    s = Surf();
    for (int j = 0; j <= n; ++j)
        for (int i = 0; i <= n; ++i) {
            s.v.push_back(size * ((double)i / n - 0.5));
            s.v.push_back(size * ((double)j / n - 0.5));
            s.v.push_back(0.0);
            s.n.push_back(0); s.n.push_back(0); s.n.push_back(1);
            s.uv.push_back((float)i / n); s.uv.push_back((float)j / n);
            s.tg.push_back(1.0f); s.tg.push_back(0.0f); s.tg.push_back(0.0f); s.tg.push_back(1.0f);
        }
    for (int j = 0; j < n; ++j)
        for (int i = 0; i < n; ++i) {
            const int a = j * (n + 1) + i, b = a + 1, c = a + n + 1, d = c + 1;
            const int tt[6] = { a, b, d, a, d, c };
            s.t.insert(s.t.end(), tt, tt + 6);
        }
}

static void punchHole(const Surf& in, const double* center, double r, Surf& out) {
    out = in;
    out.t.clear();
    for (size_t f = 0; f < in.nt(); ++f) {
        double c[3] = { 0, 0, 0 };
        for (int j = 0; j < 3; ++j) for (int k = 0; k < 3; ++k) c[k] += in.v[3 * (size_t)in.t[3 * f + j] + k] / 3.0;
        const double d[3] = { c[0] - center[0], c[1] - center[1], c[2] - center[2] };
        if (dot3(d, d) < r * r) continue;
        out.t.push_back(in.t[3 * f]); out.t.push_back(in.t[3 * f + 1]); out.t.push_back(in.t[3 * f + 2]);
    }
}

struct Controls { bool pass = true; std::vector<std::string> lines; };

static void ctrl(Controls& C, const char* name, double got, double lo, double hi, const std::string& note) {
    const bool ok = (got >= lo && got <= hi);
    if (!ok) C.pass = false;
    const std::string s = fmt("CTRL\t%s\tgot=%.6g\texpect=[%.6g,%.6g]\t%s\t%s", name, got, lo, hi, ok ? "OK" : "FAIL", note.c_str());
    C.lines.push_back(s);
    std::printf("%s\n", s.c_str());
    std::fflush(stdout);
}

static Controls runControls(const Cfg& cfg, const CpuMesh* realAsset) {
    Controls C;
    const double ppm = ppmAt(1080, 3.0 / (1.25 * cfg.thetaBase));   /* band1 nearest scale at wr=3 */
    const double h = cfg.spacingPx / ppm;
    /* 1. delta-sphere: radial offset delta reads delta*ppm (surface + silhouette), at 1.0 and 0.25 px */
    Surf sph;
    icosphere(4, 0.5, sph);
    Bvh bs;
    bs.build(sph);
    for (double dpx : { 1.0, 0.25 }) {
        const double delta = dpx / ppm;
        Surf s2 = sph;
        for (size_t i = 0; i < s2.v.size(); ++i) s2.v[i] *= (0.5 + delta) / 0.5;
        Bvh b2;
        b2.build(s2);
        const SurfMetric m = surfaceMetric(sph, bs, s2, b2, h, cfg.sampleCap);
        /* flat facets: the offset between parallel facets is delta*cos(half facet angle) >= 0.99*delta */
        ctrl(C, dpx > 0.5 ? "delta_sphere_1px_p90" : "delta_sphere_0.25px_p90", m.p90 * ppm, 0.98 * dpx, 1.01 * dpx, "surface p90 must read delta*ppm");
        ctrl(C, dpx > 0.5 ? "delta_sphere_1px_worstUB" : "delta_sphere_0.25px_worstUB", m.worstUB * ppm, 0.99 * dpx, dpx + m.rho * ppm + 1e-9, "certified worst >= delta, <= delta + rho");
        const SilResult sr = silhouetteXor(sph, s2, ppm, cfg.ss, nullptr, 13);
        ctrl(C, dpx > 0.5 ? "delta_sphere_1px_silhouette" : "delta_sphere_0.25px_silhouette", sr.hausPx, dpx - 1.5 / cfg.ss, dpx + 1.5 / cfg.ss, "XOR Hausdorff reads delta*ppm to 1/ss");
    }
    /* 2. A/A */
    {
        const SurfMetric m = surfaceMetric(sph, bs, sph, bs, h, cfg.sampleCap);
        ctrl(C, "aa_sphere_surface_worst_px", m.worst * ppm, 0.0, 1e-9, "reference vs itself");
        const SilResult sr = silhouetteXor(sph, sph, ppm, cfg.ss, nullptr, 13);
        ctrl(C, "aa_sphere_silhouette_px", sr.hausPx, 0.0, 0.0, "reference vs itself");
        const double center[3] = { 0, 0, 0 };
        const ImgRow ir = imageDiff(sph, sph, center, 3.0 / (1.25 * cfg.thetaBase), 1080);
        ctrl(C, "aa_sphere_image_diffpx", (double)ir.diffPx, 0, 0, "shaded image vs itself: pixel-identical");
        std::vector<int> perm(sph.nt());
        for (size_t i = 0; i < perm.size(); ++i) perm[i] = (int)(perm.size() - 1 - i);
        const ImgRow ip = imageDiff(sph, sph, center, 3.0 / (1.25 * cfg.thetaBase), 1080, &perm);
        ctrl(C, "aa_sphere_image_reversed_tri_order_diffpx", (double)ip.diffPx, 0, 0, "draw order must not register as a difference");
    }
    /* 3. image sensitivity: a 0.25 px radial offset must NOT read pixel-identical */
    {
        Surf s2 = sph;
        for (size_t i = 0; i < s2.v.size(); ++i) s2.v[i] *= (0.5 + 0.25 / ppm) / 0.5;
        const double center[3] = { 0, 0, 0 };
        const ImgRow ir = imageDiff(sph, s2, center, 3.0 / (1.25 * cfg.thetaBase), 1080);
        ctrl(C, "delta_sphere_0.25px_image_diffpx", (double)ir.diffPx, 1, 1e12, "a quarter-pixel change must be visible to the image arm");
    }
    /* 4. synthetic hole in an OPEN sheet: XOR silhouette catches it; v1 boundary-only reads ~0 */
    {
        Surf sheet;
        gridSheet(96, 1.0, sheet);
        Bvh bsh;
        bsh.build(sheet);
        const double c0[3] = { 0.013, -0.007, 0.0 };
        const double rpx = 2.0, r = rpx / ppm;
        Surf holed;
        punchHole(sheet, c0, r, holed);
        Bvh bh;
        bh.build(holed);
        const int zdir[1] = { 2 };
        const SilResult sr = silhouetteXor(sheet, holed, ppm, cfg.ss, zdir, 1, true);
        const double removedR = std::sqrt((double)(sheet.nt() - holed.nt()) * (1.0 / 96.0) * (1.0 / 96.0) / 2.0 / kPi) * ppm;
        ctrl(C, "hole_sheet_xor_silhouette_px", sr.hausPx, 0.5 * rpx, 2.0 * removedR + 1.0, fmt("hole radius %.2f px (removed-area radius %.2f px)", rpx, removedR));
        ctrl(C, "hole_sheet_v1_boundary_only_px", sr.legacyPx, 0.0, 0.25, "v1 metric: a hole inside the outline reads ~0 (the defect)");
        ctrl(C, "hole_sheet_see_through_px2", sr.uncovPx2, 0.5 * kPi * rpx * rpx, 1e9, "see-through area is reported");
        const SurfMetric m = surfaceMetric(sheet, bsh, holed, bh, h, cfg.sampleCap);
        ctrl(C, "hole_sheet_surface_worst_px", m.worstUB * ppm, 0.5 * rpx, 2.0 * removedR + 1.0, "surface metric reads ~hole radius");
    }
    /* 5. synthetic hole in a CLOSED sphere: surface catches it (silhouette cannot: the back layer covers it) */
    {
        const double c0[3] = { 0.5, 0.0, 0.0 };
        const double rpx = 2.0, r = rpx / ppm;
        Surf holed;
        punchHole(sph, c0, r, holed);
        Bvh bh;
        bh.build(holed);
        const SurfMetric m = surfaceMetric(sph, bs, holed, bh, h, cfg.sampleCap);
        ctrl(C, "hole_sphere_surface_worst_px", m.worstUB * ppm, 0.5 * rpx, 3.0 * rpx + 1.0, "closed mesh: surface metric catches the hole");
        const double center[3] = { 0, 0, 0 };
        const ImgRow ir = imageDiff(sph, holed, center, 3.0 / (1.25 * cfg.thetaBase), 1080);
        ctrl(C, "hole_sphere_image_diffpx", (double)ir.diffPx, 1, 1e12, "closed mesh: the image arm sees the interior through the hole");
    }
    /* 6. real asset: offset along position-group normals by 0.5 px -> p90 reads ~0.5 px */
    if (realAsset) {
        const std::vector<SkinnedPBRVertex>& V = realAsset->rigVerts;
        Surf ref = surfFrom(V, realAsset->idx);
        Bvh br;
        br.build(ref);
        std::map<std::tuple<double, double, double>, std::vector<size_t> > grp;
        for (size_t i = 0; i < ref.nv(); ++i) grp[std::make_tuple(ref.v[3 * i], ref.v[3 * i + 1], ref.v[3 * i + 2])].push_back(i);
        std::vector<double> an(ref.nv() * 3, 0.0);
        for (size_t f = 0; f < ref.nt(); ++f) {
            const double* a = &ref.v[3 * (size_t)ref.t[3 * f]];
            const double* b = &ref.v[3 * (size_t)ref.t[3 * f + 1]];
            const double* c = &ref.v[3 * (size_t)ref.t[3 * f + 2]];
            double ab[3] = { b[0] - a[0], b[1] - a[1], b[2] - a[2] }, ac[3] = { c[0] - a[0], c[1] - a[1], c[2] - a[2] }, cr[3];
            cross3(ab, ac, cr);
            for (int j = 0; j < 3; ++j) for (int k = 0; k < 3; ++k) an[3 * (size_t)ref.t[3 * f + j] + k] += cr[k];
        }
        Surf off = ref;
        const double dpx = 0.5, delta = dpx / ppm;
        for (auto& g : grp) {
            double n[3] = { 0, 0, 0 };
            for (size_t i : g.second) for (int k = 0; k < 3; ++k) n[k] += an[3 * i + k];
            norm3(n);
            for (size_t i : g.second) for (int k = 0; k < 3; ++k) off.v[3 * i + k] += n[k] * delta;
        }
        Bvh bo;
        bo.build(off);
        const SurfMetric m = surfaceMetric(ref, br, off, bo, h, cfg.sampleCap);
        ctrl(C, "delta_real_asset_0.5px_p90", m.p90 * ppm, 0.40 * dpx, 1.10 * dpx, fmt("V=%zu T=%zu; p90 of a smooth offset reads ~delta (creases/thin shells read less)", ref.nv(), ref.nt()));
        ctrl(C, "delta_real_asset_0.5px_worstUB", m.worstUB * ppm, 0.9 * dpx, 1e9, "certified worst >= delta");
        /* posed identity must reproduce rest */
        std::vector<double> piv;
        jointPivots(*realAsset, piv);
        std::vector<Aff> G;
        buildPalette(0, piv, G);
        std::vector<double> pp;
        skinPositions(V, G, pp);
        double maxd = 0.0;
        for (size_t i = 0; i < V.size(); ++i)
            for (int k = 0; k < 3; ++k) maxd = std::max(maxd, std::fabs(pp[3 * i + k] - (double)V[i].pos[k]));
        ctrl(C, "posed_identity_vs_rest_max_m", maxd, 0.0, 1e-5, "identity palette reproduces rest positions (weights sum ~1)");
        buildPalette(2, piv, G);
        skinPositions(V, G, pp);
        double maxMove = 0.0;
        for (size_t i = 0; i < V.size(); ++i) {
            double d2 = 0.0;
            for (int k = 0; k < 3; ++k) d2 += (pp[3 * i + k] - (double)V[i].pos[k]) * (pp[3 * i + k] - (double)V[i].pos[k]);
            maxMove = std::max(maxMove, std::sqrt(d2));
        }
        ctrl(C, "posed_bent_moves_vertices_m", maxMove, 0.01, 10.0, "a canonical pose must actually deform the mesh");
    }
    return C;
}

/* ------------------------------------------------------------------ per-asset measurement */
struct Asset {
    int line = 0;
    std::string path;
    CpuMesh cm;
    int64_t seamWelded = 0;
    FgBandResult band[3];   /* [1], [2] */
    bool haveBand[3] = { false, false, false };
};

static void measureAsset(const Cfg& cfg, Asset& A) {
    const CpuMesh& cm = A.cm;
    const Surf ref = surfFrom(cm.rigVerts, cm.idx);
    Bvh bref;
    bref.build(ref);
    const double wrDraw = drawRadius(true, 0.0);   /* attachment floor: 3.0 m */
    double center[3] = { 0, 0, 0 };
    {
        double lo[3] = { 1e300, 1e300, 1e300 }, hi[3] = { -1e300, -1e300, -1e300 };
        for (size_t i = 0; i < ref.nv(); ++i) for (int k = 0; k < 3; ++k) { lo[k] = std::min(lo[k], ref.v[3 * i + k]); hi[k] = std::max(hi[k], ref.v[3 * i + k]); }
        for (int k = 0; k < 3; ++k) center[k] = 0.5 * (lo[k] + hi[k]);
    }
    std::vector<double> piv;
    int pivFromMesh = 0;
    if (cfg.posed) pivFromMesh = jointPivots(cm, piv);

    Surf bs[3];
    Bvh bb[3];
    for (int b = 1; b <= 2; ++b) {
        const FgBandResult& R = A.band[b];
        const double thBase = (b == 1) ? cfg.thetaBase : cfg.theta2Base;
        /* distances and pixel scale at 1080p and 2160p */
        const double dmin1080 = wrDraw / (1.25 * thetaAt(thBase, 1080)), dmin2160 = wrDraw / (1.25 * thetaAt(thBase, 2160));
        const double ppm1080 = ppmAt(1080, dmin1080), ppm2160 = ppmAt(2160, dmin2160);
        const double dOld = (double)R.wrInput / (1.25 * thBase);   /* v1: input radius, 1080p */
        const double ppmOld = (dOld > 0.0) ? ppmAt(1080, dOld) : 0.0;
        std::string head = fmt("ROW\t%s\t%d\t%s\tband=%d\tkind=%d\trefusal=%d\topn=%u\ttopo=%llu\tstopErr=%llu\tstopTarget=%d\t"
                               "collapses=%llu\tverbatim=%d\tverbMismatch=%llu\tidentityOut=%u\tkeptV=%llu\tseamWelded=%lld\t"
                               "refV=%zu\trefT=%zu\twrIn=%.6g\twrDraw=%.3f\tceilW=%.6g\tmaxErrAcc=%.6g",
                               cfg.arm.c_str(), A.line, A.path.c_str(), b, R.kind, R.refusal, R.opn,
                               (unsigned long long)R.topologyViolation, (unsigned long long)R.stoppedOnError, (int)R.stoppedOnTarget,
                               (unsigned long long)R.collapses, (int)R.survivorVerbatim, (unsigned long long)R.verbatimRecordMismatch,
                               R.identityOut, (unsigned long long)R.verbatimKeptV, (long long)A.seamWelded,
                               ref.nv(), ref.nt(), (double)R.wrInput, wrDraw, R.maxErrWorldUsed, R.maxErrAccepted);
        if (R.kind == 0) {   /* no band: HIGH is drawn at every distance -- zero error by construction */
            emit(head + fmt("\tdecV=0\tdecT=0\tdmin1080=%.4f\tdmin2160=%.4f\tppm1080=%.6g\tppm2160=%.6g\tnoband=1", dmin1080, dmin2160, ppm1080, ppm2160));
            continue;
        }
        bs[b] = surfFrom(R.verts, R.idx);
        bb[b].build(bs[b]);
        const double h = cfg.spacingPx / ppm1080;
        const SurfMetric sm = surfaceMetric(ref, bref, bs[b], bb[b], h, cfg.sampleCap);
        const SilResult sil = silhouetteXor(ref, bs[b], ppm1080, cfg.ss, nullptr, 13);
        std::string row = head + fmt("\tdecV=%zu\tdecT=%zu\tdmin1080=%.4f\tdmin2160=%.4f\tppm1080=%.6g\tppm2160=%.6g\t"
                                     "surfWorst_m=%.6g\tsurfWorstUB_m=%.6g\tsurfP90_m=%.6g\trho_m=%.4g\tsamples=%zu\t"
                                     "pxWorst=%.5f\tpxWorstUB=%.5f\tpxP90=%.5f\tpxWorstUB2160=%.5f\tpxP90_2160=%.5f\t"
                                     "silPx=%.5f\tsilUncovPx2=%.4f\tsilExtraPx2=%.4f\tsilViews=%d\tsilSkipped=%d\tsilVanished=%d\tsilSS=%d\t"
                                     "pxP90_old=%.5f\tpxWorst_old=%.5f",
                                     bs[b].nv(), bs[b].nt(), dmin1080, dmin2160, ppm1080, ppm2160,
                                     sm.worst, sm.worstUB, sm.p90, sm.rho, sm.samples,
                                     sm.worst * ppm1080, sm.worstUB * ppm1080, sm.p90 * ppm1080, sm.worstUB * ppm2160, sm.p90 * ppm2160,
                                     sil.hausPx, sil.uncovPx2, sil.extraPx2, sil.views, sil.skipped, sil.vanished, sil.ssMin,
                                     sm.p90 * ppmOld, sm.worst * ppmOld);
        /* POSED rows */
        if (cfg.posed) {
            double pw = 0.0, pp90 = 0.0, psil = 0.0;
            std::string perPose;
            for (int pose = 1; pose <= 3; ++pose) {
                std::vector<Aff> G;
                buildPalette(pose, piv, G);
                std::vector<double> rp, bp;
                skinPositions(cm.rigVerts, G, rp);
                skinPositions(R.verts, G, bp);
                const Surf pr = surfFrom(cm.rigVerts, cm.idx, &rp);
                const Surf pb = surfFrom(R.verts, R.idx, &bp);
                Bvh bpr, bpb;
                bpr.build(pr);
                bpb.build(pb);
                const SurfMetric pm = surfaceMetric(pr, bpr, pb, bpb, h, cfg.sampleCap);
                const SilResult ps = silhouetteXor(pr, pb, ppm1080, cfg.ss, kDirs7, 7);
                pw = std::max(pw, pm.worstUB * ppm1080);
                pp90 = std::max(pp90, pm.p90 * ppm1080);
                psil = std::max(psil, ps.hausPx);
                perPose += fmt("\tpose_%s=%.5f/%.5f/%.5f", kPoseNames[pose], pm.p90 * ppm1080, pm.worstUB * ppm1080, ps.hausPx);
            }
            row += fmt("\tposedP90=%.5f\tposedWorstUB=%.5f\tposedSil=%.5f\tpivFromMesh=%d", pp90, pw, psil, pivFromMesh) + perPose;
        }
        emit(row);
    }

    /* TRANSITIONS (A9f) + IMAGE DIFF (owner's LOSSLESS definition) */
    const bool has1 = A.band[1].kind != 0, has2 = A.band[2].kind != 0;
    /* geometric band2<->band1 at the stateless switch wr/theta* (whichever meshes are drawn either side) */
    {
        const Surf& s2 = has2 ? bs[2] : ref;
        const Bvh& b2 = has2 ? bb[2] : bref;
        const Surf& s1 = has1 ? bs[1] : (has2 ? bs[2] : ref);
        const Bvh& b1 = has1 ? bb[1] : (has2 ? bb[2] : bref);
        const double dsw = wrDraw / thetaAt(cfg.thetaBase, 1080);
        const double ppm = ppmAt(1080, dsw);
        std::string row = fmt("TRANS\t%s\t%d\t%s\tfrom=%s\tto=%s\tdist1080=%.4f\tppm=%.6g", cfg.arm.c_str(), A.line, A.path.c_str(),
                              has2 ? "band2" : "HIGH", has1 ? "band1" : (has2 ? "band2" : "HIGH"), dsw, ppm);
        if (&s1 != &s2) {
            const SurfMetric tm = surfaceMetric(s2, b2, s1, b1, cfg.spacingPx / ppm, cfg.sampleCap);
            const SilResult ts = silhouetteXor(s2, s1, ppm, cfg.ss, nullptr, 13);
            row += fmt("\tpxP90=%.5f\tpxWorstUB=%.5f\tsilPx=%.5f", tm.p90 * ppm, tm.worstUB * ppm, ts.hausPx);
        } else {
            row += "\tpxP90=0\tpxWorstUB=0\tsilPx=0\tsame=1";
        }
        emit(row);
    }
    if (cfg.image) {
        for (int H : { 1080, 2160 }) {
            const double th1 = thetaAt(cfg.thetaBase, H), th2 = thetaAt(cfg.theta2Base, H);
            struct Case { const char* name; const Surf* a; const Surf* b; double d; };
            std::vector<Case> cases;
            if (has2) {
                cases.push_back({ "b2_vs_high@leave", &ref, &bs[2], wrDraw / (1.25 * th2) });
                cases.push_back({ "b2_vs_high@enter", &ref, &bs[2], wrDraw / th2 });
            }
            if (has1) {
                cases.push_back({ "b1_vs_high@leave", &ref, &bs[1], wrDraw / (1.25 * th1) });
                cases.push_back({ "b1_vs_high@enter", &ref, &bs[1], wrDraw / th1 });
            }
            if (has1 && has2) cases.push_back({ "b1_vs_b2@switch", &bs[2], &bs[1], wrDraw / th1 });
            for (const Case& cs : cases) {
                const ImgRow ir = imageDiff(*cs.a, *cs.b, center, cs.d, H);
                emit(fmt("IMG\t%s\t%d\t%s\tcase=%s\tH=%d\tdist=%.4f\tdiffPx=%ld\tdiff4Px=%ld\tcovPx=%ld\tfootPx=%ld\t"
                         "fracFrame=%.6e\tfracFoot=%.6f\tsumDiffPx=%ld\tviews=%d\tidenticalViews=%d",
                         cfg.arm.c_str(), A.line, A.path.c_str(), cs.name, H, cs.d, ir.diffPx, ir.diff4Px, ir.covPx, ir.footPx,
                         ir.fracFrame, ir.fracFoot, ir.sumDiffPx, ir.views, ir.identicalViews));
            }
        }
    }
}


/* ------------------------------------------------------------------ R3 gate modes (residency design R3): force-level, dolly, posed.
 * Runs after the image3 ladder for the same asset, and uses its certificates. Levels: 0 HIGH, 1 band2, 2 band1.
 *   ship policy  = today's theta rule (band2 enter 24 m / leave 19.2 m, band1 stateless 48 m at 1080p, wr = 3 m)
 *   cert policy  = FAITHFUL: level L drawn only at d >= d_cert(L) (dE2000 >= 1 on 0 px), coarser at 1.1 x d_cert
 * DOLLY: out and back in, 2 % per frame, one oblique view, 1080p (both policies) and 2160p (cert).
 * POSED: 3 canonical poses at each band's certified distance (8 views), ON vs OFF both skinned. */
static void measureR3(const Cfg& cfg, const Asset& A, const Surf& ref, const Surf* bp[3], const double* center, double R,
                      const LadderOut& L) {
    const std::string head = fmt("%s\t%d\t%s", cfg.arm.c_str(), A.line, A.path.c_str());
    const Surf* lv[3] = { &ref, bp[2] ? bp[2] : &ref, bp[1] ? bp[1] : (bp[2] ? bp[2] : &ref) };
    const double wrDraw = drawRadius(true, 0.0);
    LevelPolicy ship = shippingPolicy(wrDraw, cfg.thetaBase, cfg.theta2Base);
    if (!bp[2]) ship.dMin1080[1] = 0.0;
    if (!bp[1]) ship.dMin1080[2] = 0.0;
    LevelPolicy cert;
    cert.dMin1080 = { 0.0, 0.0, 0.0 };
    cert.hyst = { 1.0, 1.1, 1.1 };
    const int bandOfLevel[3] = { 0, 2, 1 };
    for (int l = 1; l <= 2; ++l) {
        const int b = bandOfLevel[l];
        if (!bp[b]) continue;
        const Cert3& c = L.c[b][0];
        const double ppm = c.failed[0] ? c.ppm[0] : L.ppmHi;    /* censored: certified at least at the near end */
        cert.dMin1080[l] = (ppm > 0.0) ? kPpmAt1m1080 / ppm : 0.0;
    }
    struct Run { const char* name; const LevelPolicy* P; int H; };
    const Run runs[3] = { { "ship", &ship, 1080 }, { "cert", &cert, 1080 }, { "cert", &cert, 2160 } };
    for (const Run& run : runs) {
        double lo = 1e300, hi = 0.0;
        for (int l = 1; l <= 2; ++l) {
            const double dm = run.P->dMin1080[l] * run.H / 1080.0;
            if (!(dm > 0.0)) continue;
            lo = std::min(lo, dm);
            hi = std::max(hi, dm * run.P->hyst[l]);
        }
        if (!(hi > 0.0)) { emit("DOLLY\t" + head + fmt("\tpolicy=%s\tH=%d\tnolevels=1", run.name, run.H)); continue; }
        /* sweep through every switch; never nearer than an object radius of 256 px, never farther than 0.5 px */
        const double s = run.H / 1080.0;
        const double dNear = std::max(0.7 * lo, R * kPpmAt1m1080 * s / 256.0);
        const double dFar = std::min(1.3 * hi, R * kPpmAt1m1080 * s / 0.5);
        if (!(dFar > dNear)) { emit("DOLLY\t" + head + fmt("\tpolicy=%s\tH=%d\tsubpixel=1", run.name, run.H)); continue; }
        const DollyResult d = dolly(lv, 3, *run.P, center, dNear, dFar, 0.02, run.H, 4);
        emit("DOLLY\t" + head + fmt("\tpolicy=%s\tH=%d\tdNear=%.3f\tdFar=%.3f\tframes=%d\tswitches=%d\tmaxPop_dE1=%ld\tmaxPop_d1=%ld\t"
                                    "popDist=%.3f\tpopFrom=%d\tpopTo=%d\tmaxOnOff_dE1=%ld\tmaxOnOff_d1=%ld\tlevelsSeen=%d\t"
                                    "dMin1=%.3f\tdMin2=%.3f",
                                    run.name, run.H, dNear, dFar, d.frames, d.switches, d.maxPop[0], d.maxPop[2], d.popDist,
                                    d.popFrom, d.popTo, d.maxOnOff[0], d.maxOnOff[2], d.levelsSeen,
                                    run.P->dMin1080[1] * s, run.P->dMin1080[2] * s));
    }
    /* POSED at each band's certified distance */
    std::vector<double> piv;
    jointPivots(A.cm, piv);
    for (int b = 1; b <= 2; ++b) {
        if (!bp[b]) continue;
        const int l = (b == 2) ? 1 : 2;
        const double d = cert.dMin1080[l];
        if (!(d > 0.0)) { emit("POSED3\t" + head + fmt("\tband=%d\tnever=1", b)); continue; }
        const ObjLev rest = imgCompare3(ref, *bp[b], center, d, 1080);
        std::string row = "POSED3\t" + head + fmt("\tband=%d\tdist=%.4f\trest_dE1=%ld", b, d, rest.lev[0]);
        long worst = rest.lev[0];
        for (int pose = 1; pose <= 3; ++pose) {
            std::vector<Aff> G;
            buildPalette(pose, piv, G);
            const Surf pr = posedSurf(A.cm.rigVerts, A.cm.idx, G);
            const Surf pb = posedSurf(A.band[b].verts, A.band[b].idx, G);
            double pc[3];
            objRadius(pr, pc);
            const ObjLev o = imgCompare3(pr, pb, pc, d, 1080);
            row += fmt("\tpose_%s_dE1=%ld\tpose_%s_d1=%ld", kPoseNames[pose], o.lev[0], kPoseNames[pose], o.lev[2]);
            worst = std::max(worst, o.lev[0]);
        }
        emit(row + fmt("\tworst_dE1=%ld", worst));
    }
}

static void runControlsR3(const Cfg& cfg, Controls& C) {
    (void)cfg;
    Surf sph;
    icosphere(4, 0.5, sph);
    const double center[3] = { 0, 0, 0 };
    {
        const Surf* lv[3] = { &sph, &sph, &sph };
        LevelPolicy P;
        P.dMin1080 = { 0.0, 20.0, 40.0 };
        P.hyst = { 1.0, 1.25, 1.0 };
        const DollyResult d = dolly(lv, 3, P, center, 10.0, 60.0, 0.02, 1080, 4);
        ctrl(C, "dolly_identity_switches", (double)d.switches, 2, 1e9, "the sweep crosses the switches");
        ctrl(C, "dolly_identity_pop_and_onoff", (double)(d.maxPop[0] + d.maxPop[2] + d.maxOnOff[0]), 0, 0, "identical levels never pop");
    }
    {
        Surf big = sph;
        for (size_t i = 0; i < big.v.size(); ++i) big.v[i] *= 1.03;   /* 1.5 cm radial: ~1.2 px at 20 m */
        const Surf* lv[3] = { &sph, &big, &big };
        LevelPolicy P;
        P.dMin1080 = { 0.0, 20.0, 0.0 };
        P.hyst = { 1.0, 1.25, 1.0 };
        const DollyResult d = dolly(lv, 3, P, center, 10.0, 60.0, 0.02, 1080, 4);
        ctrl(C, "dolly_synthetic_pop_dE1", (double)d.maxPop[0], 1, 1e12,
             fmt("a visibly different level must pop at its switch (switches=%d, at %.1f m)", d.switches, d.popDist));
        ctrl(C, "dolly_synthetic_switch_distances", d.popDist, 19.0, 26.0, "the pop is at the switch (enter 25 m / leave 20 m)");
    }
    {
        std::vector<SkinnedPBRVertex> vv(sph.nv());
        for (size_t i = 0; i < vv.size(); ++i) {
            for (int k = 0; k < 3; ++k) { vv[i].pos[k] = (float)sph.v[3 * i + k]; vv[i].normal[k] = sph.n[3 * i + k]; }
            for (int k = 0; k < 2; ++k) vv[i].texCoord[k] = sph.uv[2 * i + k];
            for (int k = 0; k < 4; ++k) vv[i].tangent[k] = sph.tg[4 * i + k];
            vv[i].jointIndices[0] = 0; vv[i].jointIndices[1] = vv[i].jointIndices[2] = vv[i].jointIndices[3] = 0;
            vv[i].jointWeights[0] = 1.0f; vv[i].jointWeights[1] = vv[i].jointWeights[2] = vv[i].jointWeights[3] = 0.0f;
        }
        std::vector<uint16_t> idx(sph.t.begin(), sph.t.end());
        std::vector<Aff> G(kFgSkeletonCount, affIdent());
        const Surf s0 = surfFrom(vv, idx);
        const Surf p0 = posedSurf(vv, idx, G);
        const ObjLev o = imgCompare3(s0, p0, center, 38.4, 1080);
        ctrl(C, "posed_identity_palette_image_dE1_d1", (double)(o.lev[0] + o.lev[2]), 0, 0, "identity palette = rest, pixel-identical");
        const double ax[3] = { 0, 0, 1 }, pv[3] = { 0, 0, 0 };
        G[0] = rotAbout(ax, 40.0, pv);
        const Surf p1 = posedSurf(vv, idx, G);
        const ObjLev o1 = imgCompare3(s0, p1, center, 38.4, 1080);
        ctrl(C, "posed_rotation_is_visible_dE1", (double)o1.lev[0], 1, 1e12, "a 40 deg rotation moves the texture");
        const ObjLev o2 = imgCompare3(p1, posedSurf(vv, idx, G), center, 38.4, 1080);
        ctrl(C, "posed_same_palette_both_sides_dE1", (double)o2.lev[0], 0, 0, "ON and OFF skinned alike = identical");
    }
}

static void measureImage3(const Cfg& cfg, Asset& A) {
    const CpuMesh& cm = A.cm;
    const Surf ref = surfFrom(cm.rigVerts, cm.idx);
    Bvh bref;
    bref.build(ref);
    const double wrDraw = drawRadius(true, 0.0);
    double center[3];
    const double R = objRadius(ref, center);
    Surf bs[3];
    const Surf* bp[3] = { nullptr, nullptr, nullptr };
    for (int b = 1; b <= 2; ++b)
        if (A.band[b].kind != 0) { bs[b] = surfFrom(A.band[b].verts, A.band[b].idx); bp[b] = &bs[b]; }
    const std::string head = fmt("%s\t%d\t%s", cfg.arm.c_str(), A.line, A.path.c_str());
    auto levCols = [](const ObjLev& o) {
        std::string s;
        for (int l = 0; l < kNLev; ++l) s += fmt("\t%s=%ld\t%s_foot=%ld", kLevName[l], o.lev[l], kLevName[l], o.footAt[l]);
        return s + fmt("\tcov=%ld\tfootMax=%ld\tmeanDE=%.4f\tviews=%d", o.cov, o.footMax, o.meanDEmax, o.views);
    };

    /* A: strictness levels at the switch distances, 1080p and 2160p */
    for (int H : { 1080, 2160 }) {
        const double th1 = thetaAt(cfg.thetaBase, H), th2 = thetaAt(cfg.theta2Base, H);
        struct Case { const char* name; const Surf* a; const Surf* b; double d; };
        std::vector<Case> cases;
        if (bp[2]) {
            cases.push_back({ "b2_vs_high@leave", &ref, bp[2], wrDraw / (1.25 * th2) });
            cases.push_back({ "b2_vs_high@enter", &ref, bp[2], wrDraw / th2 });
        }
        if (bp[1]) {
            cases.push_back({ "b1_vs_high@leave", &ref, bp[1], wrDraw / (1.25 * th1) });
            cases.push_back({ "b1_vs_high@enter", &ref, bp[1], wrDraw / th1 });
        }
        if (bp[1] && bp[2]) cases.push_back({ "b1_vs_b2@switch", bp[2], bp[1], wrDraw / th1 });
        for (const Case& cs : cases) {
            const ObjLev o = imgCompare3(*cs.a, *cs.b, center, cs.d, H);
            emit("IMG3\t" + head + fmt("\tcase=%s\tH=%d\tdist=%.4f", cs.name, H, cs.d) + levCols(o));
        }
    }

    /* C: attribute split at each band's nearest drawn distance (1080p) */
    for (int b = 1; b <= 2; ++b) {
        if (!bp[b]) continue;
        const double d = wrDraw / (1.25 * thetaAt(b == 1 ? cfg.thetaBase : cfg.theta2Base, 1080));
        ObjLev o[kNVar];
        attrSplit(ref, bref, bs[b], center, d, 1080, o);
        std::string row = "ATTR\t" + head + fmt("\tband=%d\tdist=%.4f\tfootMax=%ld\tcov=%ld", b, d, o[0].footMax, o[0].cov);
        for (int v = 0; v < kNVar; ++v)
            row += fmt("\t%s_dE1=%ld\t%s_d1=%ld\t%s_meanDE=%.4f", kVarName[v], o[v].lev[0], kVarName[v], o[v].lev[2], kVarName[v], o[v].meanDEmax);
        emit(row);
    }

    /* B: certified distance ladder, then the 2160p verification of the primary certificates */
    LadderOut L;
    certLadder(ref, bp, center, R, cfg.ladderSteps, cfg.ladderRadiusPx, L);
    for (int b = 1; b <= 2; ++b) {
        if (!bp[b]) continue;
        std::string row = "CERT\t" + head + fmt("\tband=%d\tR=%.5f\twrIn=%.5f\trefT=%zu\tdecT=%zu\tsteps=%d\tppmLo=%.6g\tppmHi=%.6g",
                                                b, R, (double)A.band[b].wrInput, ref.nt(), bs[b].nt(), L.steps, L.ppmLo, L.ppmHi);
        for (int l = 0; l < kNLev; ++l)
            for (int t = 0; t < 2; ++t) {
                const Cert3& c = L.c[b][l];
                row += fmt("\t%s_%dpx_ppm=%.6g\t%s_%dpx_cens=%d", kLevName[l], t, c.ppm[t], kLevName[l], t, c.failed[t] ? 0 : 1);
            }
        /* verify the primary (dE1) certificates at 2160p: same pixels-per-metre = twice the distance */
        for (int t = 0; t < 2; ++t) {
            const double ppm = L.c[b][0].ppm[t];
            if (!(ppm > 0.0)) { row += fmt("\tverify2160_dE1_%dpx=na", t); continue; }
            const ObjLev o = imgCompare3(ref, bs[b], center, 2.0 * kPpmAt1m1080 / ppm, 2160);
            row += fmt("\tverify2160_dE1_%dpx=%ld", t, o.lev[0]);
        }
        emit(row);
    }
    if (cfg.r3) measureR3(cfg, A, ref, bp, center, R, L);
}

/* ------------------------------------------------------------------ v3 controls */
static void runControls3(const Cfg& cfg, Controls& C) {
    /* CIEDE2000 against Sharma, Wu & Dalal (2005) test data */
    struct P { double a[3], b[3], de; };
    const P pairs[] = { { { 50, 2.6772, -79.7751 }, { 50, 0, -82.7485 }, 2.0425 },
                        { { 50, 3.1571, -77.2803 }, { 50, 0, -82.7485 }, 2.8615 },
                        { { 50, 2.8361, -74.0200 }, { 50, 0, -82.7485 }, 3.4412 },
                        { { 50, 0, 0 }, { 50, -1, 2 }, 2.3669 },
                        { { 50, 2.5, 0 }, { 73, 25, -18 }, 27.1492 },
                        { { 2.0776, 0.0795, -1.1350 }, { 0.9033, -0.0636, -0.5514 }, 0.9082 } };
    double worstErr = 0.0;
    for (const P& p : pairs) worstErr = std::max(worstErr, std::fabs(deltaE2000(p.a, p.b) - p.de));
    ctrl(C, "ciede2000_sharma_pairs_max_abs_err", worstErr, 0.0, 1e-4, "6 published test pairs");
    {
        const uint8_t w[3] = { 255, 255, 255 };
        double lab[3];
        srgb8ToLab(w, lab);
        ctrl(C, "srgb_white_L", lab[0], 99.99, 100.01, "sRGB white -> L* = 100");
    }
    Surf sph;
    icosphere(4, 0.5, sph);
    Bvh bs;
    bs.build(sph);
    const double center[3] = { 0, 0, 0 };
    const double d = 3.0 / (1.25 * cfg.thetaBase);   /* 38.4 m: band1's nearest drawn distance at 1080p */
    const double ppm = ppmAt(1080, d);
    {
        const ObjLev o = imgCompare3(sph, sph, center, d, 1080);
        long s = 0;
        for (int l = 0; l < kNLev; ++l) s += o.lev[l];
        ctrl(C, "v3_aa_sphere_all_levels", (double)s, 0, 0, "shaded v3 image vs itself");
        Surf rev = sph;
        const size_t nt = rev.nt();
        for (size_t i = 0; i < nt; ++i) for (int j = 0; j < 3; ++j) rev.t[3 * i + j] = sph.t[3 * (nt - 1 - i) + j];
        const ObjLev o2 = imgCompare3(sph, rev, center, d, 1080);
        s = 0;
        for (int l = 0; l < kNLev; ++l) s += o2.lev[l];
        ctrl(C, "v3_reversed_tri_order_all_levels", (double)s, 0, 0, "draw order is not a difference");
    }
    {
        /* displaced silhouette: 0.25 px radial offset -- dE1 must see it (coverage flips count at every level) */
        Surf s2 = sph;
        for (size_t i = 0; i < s2.v.size(); ++i) s2.v[i] *= (0.5 + 0.25 / ppm) / 0.5;
        const ObjLev o = imgCompare3(sph, s2, center, d, 1080);
        ctrl(C, "v3_silhouette_0.25px_dE1", (double)o.lev[0], 1, 1e12, fmt("dE1=%ld of which coverage flips %ld", o.lev[0], o.cov));
    }
    {
        /* dE leniency is by design: a tiny UV shift changes LSBs but is not visible; a larger one is */
        Surf s2 = sph;
        for (size_t i = 0; i < s2.uv.size(); ++i) s2.uv[i] += 1e-4f;
        const ObjLev o = imgCompare3(sph, s2, center, d, 1080);
        ctrl(C, "v3_uv_shift_1e-4_d1", (double)o.lev[2], 1, 1e12, "an invisible UV shift still changes LSBs");
        /* FINDING (first run): 7 of 173 LSB-changed pixels read dE2000 >= 1 for an analytic change <= 0.45 LSB --
         * 8-bit rounding lands some pixels 1-2 LSB apart, and at some colours that step is itself >= 1 dE2000. So
         * dE2000 on 8-bit output is slightly STRICT at quantisation steps, not lenient. The control asserts that dE1
         * still suppresses >= 90 % of the LSB-only changes, and records the count. */
        ctrl(C, "v3_uv_shift_1e-4_dE1_over_d1", o.lev[2] > 0 ? (double)o.lev[0] / (double)o.lev[2] : 0.0, 0.0, 0.10,
             fmt("dE1=%ld of d1=%ld: 8-bit quantisation steps alone can reach dE2000 >= 1", o.lev[0], o.lev[2]));
        Surf s3 = sph;
        for (size_t i = 0; i < s3.uv.size(); ++i) s3.uv[i] += 0.02f;
        const ObjLev o3 = imgCompare3(sph, s3, center, d, 1080);
        ctrl(C, "v3_uv_shift_0.02_dE1", (double)o3.lev[0], 1, 1e12, "a 16 % texture-cycle shift is visible");
    }
    {
        /* attribute split: identity band -> every variant 0; perturbed normals -> only the normal variant moves */
        ObjLev o[kNVar];
        attrSplit(sph, bs, sph, center, d, 1080, o);
        long s = 0;
        for (int v = 0; v < kNVar; ++v) s += o[v].lev[2];
        ctrl(C, "attr_identity_all_variants_d1", (double)s, 0, 0, "band == reference");
        Surf pn = sph;
        for (size_t i = 0; i < pn.nv(); ++i) {
            double n[3] = { pn.n[3 * i] + 0.08 * std::sin(17.0 * i), pn.n[3 * i + 1] + 0.08 * std::cos(11.0 * i), (double)pn.n[3 * i + 2] };
            norm3(n);
            for (int k = 0; k < 3; ++k) pn.n[3 * i + k] = (float)n[k];
        }
        ObjLev q[kNVar];
        attrSplit(sph, bs, pn, center, d, 1080, q);
        ctrl(C, "attr_normals_perturbed_ship_dE1", (double)q[0].lev[0], 1, 1e12, "perturbed normals are visible");
        ctrl(C, "attr_normals_perturbed_nrm_equals_ship", (double)std::labs(q[2].lev[0] - q[0].lev[0]), 0, 0, "the +N variant reproduces it");
        ctrl(C, "attr_normals_perturbed_geo_uv_tan_d1", (double)(q[1].lev[2] + q[3].lev[2] + q[4].lev[2]), 0, 0, "the other variants do not");
    }
    {
        /* ladder: an identical band never fails (censored at the near end) */
        const Surf* bands[3] = { nullptr, &sph, nullptr };
        LadderOut L;
        certLadder(sph, bands, center, 0.5, 2.0, 64.0, L);
        int cens = 0;
        for (int l = 0; l < kNLev; ++l) for (int t = 0; t < 2; ++t) cens += L.c[1][l].failed[t] ? 0 : 1;
        ctrl(C, "ladder_identity_all_censored", (double)cens, 2 * kNLev, 2 * kNLev, "identity never fails");
        Surf s2 = sph;
        for (size_t i = 0; i < s2.v.size(); ++i) s2.v[i] *= 1.02;   /* 1 cm radial offset */
        const Surf* b2[3] = { nullptr, &s2, nullptr };
        LadderOut L2;
        certLadder(sph, b2, center, 0.5, 4.0, 128.0, L2);
        /* a 1 cm offset shifts the outline by 1 px at 100 px/m; coverage flips must appear by then */
        ctrl(C, "ladder_1cm_offset_dE1_0px_cert_ppm", L2.c[1][0].ppm[0], 1.0, 100.0, "certified no nearer than ~1 px of outline shift");
    }
}

/* ------------------------------------------------------------------ io helpers */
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
static std::string manifestPath(const std::string& line0) {
    size_t i = 0;
    while (i < line0.size() && i < 64 && std::isxdigit((unsigned char)line0[i])) ++i;
    if (i == 64 && i < line0.size() && (line0[i] == ' ' || line0[i] == '\t')) {
        while (i < line0.size() && (line0[i] == ' ' || line0[i] == '\t')) ++i;
        return line0.substr(i);
    }
    return line0;
}
static const char* envOr(const char* name, const char* dflt) {
    const char* e = og_getenv(name);
    return (e && e[0]) ? e : dflt;
}
static std::string nowUtc() {
    std::time_t t = std::time(nullptr);
    std::tm tmv;
#if defined(_WIN32)
    gmtime_s(&tmv, &t);
#else
    gmtime_r(&t, &tmv);
#endif
    char buf[64];
    std::strftime(buf, sizeof(buf), "%Y-%m-%dT%H:%M:%SZ", &tmv);
    return std::string(buf);
}

/* ------------------------------------------------------------------ main */
int main(int argc, char** argv) {
    Cfg cfg;
    for (int i = 1; i < argc; ++i) {
        const std::string a = argv[i];
        const char* next = (i + 1 < argc) ? argv[i + 1] : nullptr;
        if (a == "--manifest" && next) cfg.manifest = next, ++i;
        else if (a == "--out" && next) cfg.outPath = next, ++i;
        else if (a == "--json" && next) cfg.jsonPath = next, ++i;
        else if (a == "--arm" && next) cfg.arm = next, ++i;
        else if (a == "--git" && next) cfg.git = next, ++i;
        else if (a == "--ceiling" && next) cfg.ceiling = next, ++i;
        else if (a == "--max-rigged" && next) cfg.maxRigged = std::atoi(next), ++i;
        else if (a == "--threads" && next) cfg.threads = std::max(1, std::atoi(next)), ++i;
        else if (a == "--spacing-px" && next) cfg.spacingPx = std::atof(next), ++i;
        else if (a == "--ss" && next) cfg.ss = std::max(1, std::atoi(next)), ++i;
        else if (a == "--sample-cap" && next) cfg.sampleCap = (size_t)std::atol(next), ++i;
        else if (a == "--no-posed") cfg.posed = false;
        else if (a == "--no-image") cfg.image = false;
        else if (a == "--controls-only") cfg.controlsOnly = true;
        else if (a == "--no-controls") cfg.noControls = true;
        else if (a == "--image3") cfg.image3 = true;
        else if (a == "--r3") { cfg.r3 = true; cfg.image3 = true; }
        else if (a == "--ladder-steps" && next) cfg.ladderSteps = std::max(1.0, std::atof(next)), ++i;
        else if (a == "--ladder-radius-px" && next) cfg.ladderRadiusPx = std::max(4.0, std::atof(next)), ++i;
        else if (a == "--help" || a == "-h") {
            std::printf("usage: %s --manifest <list> --out <rows.tsv> [--json <path>] [--arm name] [--ceiling engine|none|drawpx:<px>]\n"
                        "          [--max-rigged N] [--threads N] [--spacing-px 0.1] [--ss 8] [--no-posed] [--no-image]\n"
                        "          [--controls-only] [--no-controls] [--git sha]\n", argv[0]);
            return 0;
        }
    }
    if (cfg.ceiling.rfind("drawpx:", 0) == 0) cfg.ceilingPx = std::atof(cfg.ceiling.c_str() + 7);
    else if (cfg.ceiling != "engine" && cfg.ceiling != "none") { std::fprintf(stderr, "bad --ceiling\n"); return 2; }
    if (cfg.manifest.empty() || cfg.outPath.empty()) { std::fprintf(stderr, "fidelity-gate: --manifest and --out are required\n"); return 2; }

    cfg.frac1 = r71_genlod_band_frac();
    cfg.frac2 = r71_genlod_band2_frac();
    cfg.thetaBase = r71_genlod_get_theta_base();   /* render height 1080 in a tool: the unscaled base */
    cfg.theta2Base = r71_genlod_theta2();
    cfg.rim1 = std::strcmp(envOr("OPENGIRL_GENLOD_RIM", "1"), "0") != 0;

    /* the engine's 159-joint table, in the order app/OpenGirl.hs installs it */
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }

    g_out.open(cfg.outPath.c_str(), std::ios::binary);
    if (!g_out) { std::fprintf(stderr, "cannot write %s\n", cfg.outPath.c_str()); return 2; }
    emit(fmt("CONFIG\tarm=%s\tgit=%s\tutc=%s\tfrac1=%.4f\tfrac2=%.4f\trim1=%d\tthetaBase=%.5f\ttheta2Base=%.5f\tceiling=%s\t"
             "ERRPX=%s\tERRMM=%s\tDEDUP_VERBATIM=%s\tSEAMWELD=%s\tGENLOD_OP=%s\tspacingPx=%.3f\tss=%d\tsampleCap=%zu\t"
             "wrDraw=%.2f\tskeleton=%u\tposed=%d\timage=%d\timage3=%d\tladderSteps=%.1f\tladderRadiusPx=%.0f",
             cfg.arm.c_str(), cfg.git.c_str(), nowUtc().c_str(), (double)cfg.frac1, (double)cfg.frac2, (int)cfg.rim1,
             cfg.thetaBase, cfg.theta2Base, cfg.ceiling.c_str(), envOr("OPENGIRL_GENLOD_ERRPX", "(unset)"),
             envOr("OPENGIRL_GENLOD_ERRMM", "(unset)"), envOr("OPENGIRL_DEDUP_VERBATIM", "(unset)"),
             envOr("OPENGIRL_MESH_SEAMWELD", "(unset)"), envOr("OPENGIRL_GENLOD_OP", "(unset)"),
             cfg.spacingPx, cfg.ss, cfg.sampleCap, drawRadius(true, 0.0), kFgSkeletonCount, (int)cfg.posed, (int)cfg.image,
             (int)cfg.image3, cfg.ladderSteps, cfg.ladderRadiusPx));

    std::vector<std::string> lines;
    {
        std::ifstream list(cfg.manifest.c_str());
        if (!list) { std::fprintf(stderr, "cannot open manifest %s\n", cfg.manifest.c_str()); return 2; }
        std::string line;
        while (std::getline(list, line)) {
            while (!line.empty() && (line.back() == '\r' || line.back() == '\n' || line.back() == ' ')) line.pop_back();
            lines.push_back(line);
        }
    }

    /* controls use the first rigged asset with >= 2000 triangles as the real-asset case */
    if (!cfg.noControls) {
        CpuMesh real;
        bool haveReal = false;
        for (size_t li = 0; li < lines.size() && !haveReal; ++li) {
            if (lines[li].empty() || lines[li][0] == '#') continue;
            std::vector<unsigned char> bytes;
            if (!readFile(manifestPath(lines[li]), bytes)) continue;
            CpuMesh cm;
            if (!decode_asset_to_cpu(bytes.data(), (unsigned)bytes.size(), LOD_FIRST_AVAILABLE, 0, cm)) continue;
            if (!cm.isRigged || cm.idx.size() / 3 < 2000 || cm.idx.size() / 3 > 20000) continue;
            mesh_seam_weld_for_gate(cm);
            real = cm;
            haveReal = true;
        }
        Controls C = runControls(cfg, haveReal ? &real : nullptr);
        if (cfg.image3) runControls3(cfg, C);
        if (cfg.r3) runControlsR3(cfg, C);
        for (const std::string& s : C.lines) emit(s);
        emit(fmt("CONTROLS\t%s", C.pass ? "PASS" : "FAIL"));
        std::printf("CONTROLS: %s\n", C.pass ? "PASS" : "FAIL");
        if (cfg.controlsOnly) { g_out.close(); return C.pass ? 0 : 1; }
    }

    std::mutex engineMu;
    size_t nextLine = 0;
    int nRigged = 0, nStatic = 0, nDecodeFail = 0, nSkippedBig = 0;
    std::atomic<int> done{0};
    const auto t0 = std::chrono::steady_clock::now();
    auto worker = [&]() {
        for (;;) {
            Asset A;
            {
                std::lock_guard<std::mutex> lk(engineMu);   /* decode + band build are serialised: the operator's
                                                              * stats are a process global (review A12) */
                bool got = false;
                while (nextLine < lines.size() && nRigged < cfg.maxRigged) {
                    const size_t li = nextLine++;
                    const std::string& line = lines[li];
                    if (line.empty() || line[0] == '#') continue;
                    const std::string path = manifestPath(line);
                    std::vector<unsigned char> bytes;
                    if (!readFile(path, bytes)) { ++nDecodeFail; continue; }
                    CpuMesh cm;
                    if (!decode_asset_to_cpu(bytes.data(), (unsigned)bytes.size(), LOD_FIRST_AVAILABLE, 0, cm)) { ++nDecodeFail; continue; }
                    if (!cm.isRigged) { ++nStatic; continue; }   /* no shipping band path for static meshes */
                    if (cm.rigVerts.size() < 4 || cm.idx.size() < 3) { ++nDecodeFail; continue; }
                    if (cm.idx.size() / 3 > 120000) { ++nSkippedBig; continue; }
                    ++nRigged;
                    A.line = (int)li + 1;
                    A.path = path;
                    A.seamWelded = mesh_seam_weld_for_gate(cm);   /* R7.4, default ON, before HIGH and bands */
                    A.cm = std::move(cm);
                    for (int b = 1; b <= 2; ++b) {
                        FgBandRequest rq;
                        rq.frac = (b == 1) ? cfg.frac1 : cfg.frac2;
                        rq.rim = (b == 1) ? cfg.rim1 : false;
                        if (cfg.ceiling == "engine") rq.ceilingMode = 0;
                        else if (cfg.ceiling == "none") rq.ceilingMode = 2;
                        else {
                            rq.ceilingMode = 1;
                            rq.explicitMaxErrWorld = drawCeilingWorld(cfg.ceilingPx, drawRadius(true, 0.0),
                                                                      (b == 1) ? cfg.thetaBase : cfg.theta2Base);
                        }
                        if (rq.frac > 0.0f) mesh_build_band_ex_for_gate(A.cm, rq, A.band[b]);
                    }
                    got = true;
                    break;
                }
                if (!got) return;
            }
            if (cfg.image3) measureImage3(cfg, A);
            else measureAsset(cfg, A);
            const int d = ++done;
            if (d % 10 == 0) {
                const double s = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
                std::fprintf(stderr, "[gate %s] assets=%d elapsed=%.0fs\n", cfg.arm.c_str(), d, s);
                std::fflush(stderr);
            }
        }
    };
    std::vector<std::thread> pool;
    for (int i = 0; i < cfg.threads; ++i) pool.emplace_back(worker);
    for (auto& t : pool) t.join();
    const double secs = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
    emit(fmt("SELECTION\trigged=%d\tstatic_skipped=%d\tdecode_fail=%d\ttoo_big_skipped=%d\tseconds=%.1f", nRigged, nStatic,
             nDecodeFail, nSkippedBig, secs));
    g_out.close();
    std::printf("done: rigged=%d static_skipped=%d decode_fail=%d too_big=%d in %.1f s -> %s\n", nRigged, nStatic, nDecodeFail,
                nSkippedBig, secs, cfg.outPath.c_str());
    return 0;
}
