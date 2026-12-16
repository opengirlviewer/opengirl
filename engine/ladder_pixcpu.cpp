/* ladder_pixcpu.cpp -- see ladder_pixcpu.h. [HYB3 item 3, lane-QD 2026-10-17]
 * Transliterated from lane-QD's desk qd.cpp b699ddac (viewBasis / raster L1224 / Acc L1276 / histBin + histQ / initSuns L1292 /
 * compare L1296 / makeFrame L1334 / the canonical poses L1587-1700) and qdc4.cpp 60db53a0 (project, edgeSpan, raster2, shadeHigh,
 * sameMap, compare2). Our own code. Keep every expression in qd's order and form: this TU is -ffp-contract=off and gate 6c
 * compares it with qd raster() + compare() EXACTLY (Acc field by field). fr:: = the engine's fidelity_raster.h helpers, of
 * which qd's fr_min.h is a verbatim excerpt. */
#include "ladder_pixcpu.h"

#include "fidelity_raster.h"
#include "fidelity_skeleton.h"
#include "ladder_cancel.h"

#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstring>
#include <limits>
#include <map>
#include <memory>
#include <string>
#include <unordered_map>

namespace fr = fidelity_raster;   /* qd's own alias (fr_min.h excerpts these helpers) */
using ladder_cancel::Poll;         /* A2 cancel: ticks at batch boundaries only, never inside an expression (rows stay byte-identical) */

namespace ladder_pixcpu {

namespace {

const double kChord8 = 0.1395;   /* qd: the shipped 8 deg normal chord */
const double kViewDeg[kViews][2] = { { 0, 20 }, { 90, 20 }, { 180, 20 }, { 270, 20 }, { 45, 50 }, { 135, 50 }, { 225, 50 }, { 315, 50 } };

inline double nowMs() { return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now().time_since_epoch()).count(); }

/* ---- qd's raster comparator types ---- */
struct Frame { double r[3], u[3], f[3]; double ox = 0, oy = 0, sPx = 1, ss = 1; int SS = 1, Wpx = 1, Hpx = 1, W = 1, H = 1; };
struct Img { std::vector<float> z, a; std::vector<int> t, face; };
struct Arm { const float* pos; const float* nrm; const float* uv; const int32_t* tri; const uint16_t* face; int nt; };

struct Suns { double s[3][3]; };
const Suns& suns() {   /* qd initSuns(): az 30, el 30 / 60 / 90 */
    static const Suns S = [] {
        Suns x;
        const double az = 30.0 * fr::kPi / 180.0, els[3] = { 30.0, 60.0, 90.0 };
        for (int s = 0; s < 3; ++s) { const double el = els[s] * fr::kPi / 180.0; x.s[s][0] = std::cos(el) * std::cos(az); x.s[s][1] = std::cos(el) * std::sin(az); x.s[s][2] = std::sin(el); }
        return x;
    }();
    return S;
}

void viewBasis(double azDeg, double elDeg, Frame& F) {
    const double az = azDeg * fr::kPi / 180.0, el = elDeg * fr::kPi / 180.0;
    const double c[3] = { std::cos(el) * std::cos(az), std::cos(el) * std::sin(az), std::sin(el) };
    F.f[0] = -c[0]; F.f[1] = -c[1]; F.f[2] = -c[2];
    const double up[3] = { 0, 0, 1 };
    fr::cross3(F.f, up, F.r); fr::norm3(F.r);
    fr::cross3(F.r, F.f, F.u); fr::norm3(F.u);
}
/* qd makeFrame: orthographic, sPx mesh units per px; clipped to 1920 x 1080 around the bbox centre; SS = supersampling */
void makeFrame(const float* pos, int nv, double sPx, int v, Frame& F, Poll& pl) {
    viewBasis(kViewDeg[v][0], kViewDeg[v][1], F);
    double xl = 1e300, xh = -1e300, yl = 1e300, yh = -1e300;
    for (int i = 0; i < nv; ++i) {
        if ((i & 1023) == 1023 && pl.tick(2048)) return;   /* cancelled: F is unusable, every caller checks pl.hit */
        const double p[3] = { pos[3 * (size_t)i], pos[3 * (size_t)i + 1], pos[3 * (size_t)i + 2] };
        const double x = fr::dot3(F.r, p), y = fr::dot3(F.u, p);
        xl = std::min(xl, x); xh = std::max(xh, x); yl = std::min(yl, y); yh = std::max(yh, y);
    }
    F.sPx = sPx;
    F.Wpx = std::min(1920, (int)std::ceil((xh - xl) / sPx) + 2);
    F.Hpx = std::min(1080, (int)std::ceil((yh - yl) / sPx) + 2);
    F.SS = std::max(1, std::min(8, (int)std::ceil(std::sqrt(16384.0 / std::max(1.0, (double)F.Wpx * F.Hpx)))));
    F.ss = sPx / F.SS; F.W = F.Wpx * F.SS; F.H = F.Hpx * F.SS;
    F.ox = 0.5 * (xl + xh) - 0.5 * F.Wpx * sPx; F.oy = 0.5 * (yl + yh) - 0.5 * F.Hpx * sPx;
}

/* bucket 0 = exactly zero; bucket k >= 1 = ((k-1) binW, k binW]; quantile = the bucket's upper edge (conservative) */
inline size_t histBin(double x, double binW) { return x <= 0.0 ? 0 : (size_t)std::min<double>(kHist, 1.0 + std::floor(x / binW)); }
double histQ(const std::vector<double>& h, double binW, double q) {
    double tot = 0; for (double x : h) tot += x;
    if (!(tot > 0)) return 0.0;
    double c = 0;
    for (size_t i = 0; i < h.size(); ++i) { c += h[i]; if (c >= q * tot) return i * binW; }
    return h.size() * binW;
}

/* ---- qdc4 OPT path ---- */
struct Proj { std::vector<double> X, Y, Z; };
void project(const Frame& F, const float* pos, int nv, Proj& P, Poll& pl) {   /* P: every vertex once per frame */
    P.X.resize((size_t)nv); P.Y.resize((size_t)nv); P.Z.resize((size_t)nv);
    for (int i = 0; i < nv; ++i) {
        if ((i & 1023) == 1023 && pl.tick(3072)) return;
        const float* p = &pos[3 * (size_t)i];
        const double pd[3] = { p[0], p[1], p[2] };
        P.X[(size_t)i] = (fr::dot3(F.r, pd) - F.ox) / F.ss; P.Y[(size_t)i] = (fr::dot3(F.u, pd) - F.oy) / F.ss; P.Z[(size_t)i] = fr::dot3(F.f, pd);
    }
}
/* S: tighten [lo, hi] for edge (Xb, Yb) -> (Xb + Ax, Yb + By): b >= 0  <=>  By * (px - Xb) <= Ax * (py - Yb)  (inv > 0) */
inline void edgeSpan(double Ax, double By, double Xb, double Yb, double py, int& lo, int& hi) {
    if (!(std::fabs(By) >= 1e-4)) return;            /* near-horizontal (or NaN): never restrict */
    const double xc = Xb + Ax * (py - Yb) / By;       /* boundary px */
    if (!std::isfinite(xc)) return;
    if (By > 0) { const double h = std::floor(xc - 0.5) + 2.0; if (h < hi) hi = h < (double)lo - 1.0 ? lo - 1 : (int)h; }
    else        { const double l = std::ceil(xc - 0.5) - 2.0; if (l > lo) lo = l > (double)hi + 1.0 ? hi + 1 : (int)l; }
}
/* qd raster() on the per-frame projection, with qdc4's tight range (T) and spans (S): the same per-sample expressions */
void raster2(const Frame& F, const Arm& A, const Proj& P, Img& I, std::vector<float>* jac, Poll& pl) {
    const size_t N = (size_t)F.W * F.H;
    /* the per-raster buffers (up to 2 M samples, ~60 MB) in polled pieces: the same content as assign(N, inf) / assign(N, -1) /
     * resize(5 N) / resize(N) (ladder_cancel::polledResize; with no predicate it is exactly those calls) */
    I.z.clear(); I.t.clear();
    if (!ladder_cancel::polledResize(I.z, N, std::numeric_limits<float>::infinity(), pl) || !ladder_cancel::polledResize(I.t, N, -1, pl) ||
        !ladder_cancel::polledResize(I.a, N * 5, 0.0f, pl) || !ladder_cancel::polledResize(I.face, N, 0, pl))
        return;
    if (jac) jac->assign((size_t)A.nt * 4, std::numeric_limits<float>::quiet_NaN());
    for (int t = 0; t < A.nt; ++t) {
        if (pl.tick(4)) return;   /* the triangle's setup; its rows tick their samples below */
        double X[3], Y[3], Z[3];
        const int w[3] = { A.tri[3 * (size_t)t], A.tri[3 * (size_t)t + 1], A.tri[3 * (size_t)t + 2] };
        for (int k = 0; k < 3; ++k) { X[k] = P.X[(size_t)w[k]]; Y[k] = P.Y[(size_t)w[k]]; Z[k] = P.Z[(size_t)w[k]]; }
        const double area = (X[1] - X[0]) * (Y[2] - Y[0]) - (X[2] - X[0]) * (Y[1] - Y[0]);
        if (!(area > 0.0)) continue;
        if (jac) {
            const float* u0 = &A.uv[2 * (size_t)w[0]]; const float* u1 = &A.uv[2 * (size_t)w[1]]; const float* u2 = &A.uv[2 * (size_t)w[2]];
            const double du1 = (double)u1[0] - u0[0], dv1 = (double)u1[1] - u0[1], du2 = (double)u2[0] - u0[0], dv2 = (double)u2[1] - u0[1];
            const double det = du1 * dv2 - du2 * dv1;
            if (std::fabs(det) > 1e-14) {
                const double dx1 = (X[1] - X[0]) / F.SS, dy1 = (Y[1] - Y[0]) / F.SS, dx2 = (X[2] - X[0]) / F.SS, dy2 = (Y[2] - Y[0]) / F.SS;
                float* S = &(*jac)[4 * (size_t)t];
                S[0] = (float)((dx1 * dv2 - dx2 * dv1) / det); S[1] = (float)((-dx1 * du2 + dx2 * du1) / det);
                S[2] = (float)((dy1 * dv2 - dy2 * dv1) / det); S[3] = (float)((-dy1 * du2 + dy2 * du1) / det);
            }
        }
        const double mnX = std::min(X[0], std::min(X[1], X[2])), mxX = std::max(X[0], std::max(X[1], X[2]));
        const double mnY = std::min(Y[0], std::min(Y[1], Y[2])), mxY = std::max(Y[0], std::max(Y[1], Y[2]));
        int x0 = std::max(0, (int)std::floor(mnX)), x1 = std::min(F.W - 1, (int)std::ceil(mxX));
        int y0 = std::max(0, (int)std::floor(mnY)), y1 = std::min(F.H - 1, (int)std::ceil(mxY));
        if (x0 > x1 || y0 > y1) continue;
        /* T: tight sample range (centre x + 0.5 within [mn - eps, mx + eps]); only when every edge is >= 0.01 sample long */
        {
            auto sq = [](double a, double b) { return a * a + b * b; };
            const double e01 = sq(X[1] - X[0], Y[1] - Y[0]), e12 = sq(X[2] - X[1], Y[2] - Y[1]), e20 = sq(X[0] - X[2], Y[0] - Y[2]);
            if (std::min(e01, std::min(e12, e20)) >= 1e-4) {
                x0 = std::max(x0, (int)std::ceil(mnX - 0.5 - 1e-3)); x1 = std::min(x1, (int)std::floor(mxX - 0.5 + 1e-3));
                y0 = std::max(y0, (int)std::ceil(mnY - 0.5 - 1e-3)); y1 = std::min(y1, (int)std::floor(mxY - 0.5 + 1e-3));
                if (x0 > x1 || y0 > y1) continue;
            }
        }
        const double inv = 1.0 / area;
        const float* n0 = &A.nrm[3 * (size_t)w[0]]; const float* n1 = &A.nrm[3 * (size_t)w[1]]; const float* n2 = &A.nrm[3 * (size_t)w[2]];
        const float* t0 = &A.uv[2 * (size_t)w[0]]; const float* t1 = &A.uv[2 * (size_t)w[1]]; const float* t2 = &A.uv[2 * (size_t)w[2]];
        const bool span = (x1 - x0) >= 4;   /* tiny bboxes: the bound costs more than it saves */
        for (int y = y0; y <= y1; ++y) {
            const double py = y + 0.5;
            int lo = x0, hi = x1;
            if (span) {
                edgeSpan(X[2] - X[1], Y[2] - Y[1], X[1], Y[1], py, lo, hi);   /* b0 */
                edgeSpan(X[0] - X[2], Y[0] - Y[2], X[2], Y[2], py, lo, hi);   /* b1 */
                edgeSpan(X[1] - X[0], Y[1] - Y[0], X[0], Y[0], py, lo, hi);   /* b2 (= 1 - b0 - b1 in exact arithmetic) */
                lo = std::max(lo, x0); hi = std::min(hi, x1);
            }
            if (pl.tick((uint32_t)(hi - lo + 2))) return;
            for (int x = lo; x <= hi; ++x) {
                const double px = x + 0.5;
                const double b0 = ((X[2] - X[1]) * (py - Y[1]) - (Y[2] - Y[1]) * (px - X[1])) * inv;
                const double b1 = ((X[0] - X[2]) * (py - Y[2]) - (Y[0] - Y[2]) * (px - X[2])) * inv;
                const double b2 = 1.0 - b0 - b1;
                if (b0 < 0.0 || b1 < 0.0 || b2 < 0.0) continue;
                const size_t id = (size_t)y * F.W + x;
                const float z = (float)(b0 * Z[0] + b1 * Z[1] + b2 * Z[2]);
                if (!(z < I.z[id])) continue;
                I.z[id] = z; I.t[id] = t; I.face[id] = A.face[t];
                float* o = &I.a[id * 5];
                for (int e = 0; e < 3; ++e) o[e] = (float)(b0 * n0[e] + b1 * n1[e] + b2 * n2[e]);
                o[3] = (float)(b0 * t0[0] + b1 * t1[0] + b2 * t2[0]); o[4] = (float)(b0 * t0[1] + b1 * t1[1] + b2 * t2[1]);
            }
        }
    }
}
/* H: HIGH's normalised normal + 3 Lambert terms, once per frame (compare() computes exactly these per level) */
struct HShade { std::vector<double> n, l; };
void shadeHigh(const Frame& F, const Img& H, HShade& S, Poll& pl) {
    const size_t N = (size_t)F.W * F.H;
    const Suns& sun = suns();
    if (!ladder_cancel::polledResize(S.n, 3 * N, 0.0, pl) || !ladder_cancel::polledResize(S.l, 3 * N, 0.0, pl)) return;   /* = resize(3 N) */
    for (size_t i = 0; i < N; ++i) {
        if ((i & 4095) == 4095 && pl.tick(4096)) return;
        if (H.t[i] < 0) continue;
        const float* ah = &H.a[i * 5];
        double nh[3] = { ah[0], ah[1], ah[2] };
        fr::norm3(nh);
        for (int e = 0; e < 3; ++e) S.n[3 * i + e] = nh[e];
        for (int s = 0; s < 3; ++s) S.l[3 * i + s] = std::max(0.0, fr::dot3(nh, sun.s[s]));
    }
}
/* U's map: m[t_level] = the HIGH triangle with the identical ordered vertex triple, else -1.
 * HIGH's (key, t) pairs sorted ONCE per Ctx (A2: was a per-call hash map whose ~100 K-node teardown was the confirm's longest
 * unpolled stretch, ~6 ms): for one key the first pair holds the smallest t = the triangle the hash map's emplace kept (it was
 * filled in ascending t), so lower_bound finds the same candidate and m is identical. */
using HKey = std::pair<uint64_t, int>;
inline uint64_t triKeyU(const int32_t* w) { return ((uint64_t)(uint32_t)w[0] * 0x9E3779B97F4A7C15ull) ^ ((uint64_t)(uint32_t)w[1] << 21) ^ ((uint64_t)(uint32_t)w[2] << 42) ^ (uint64_t)(uint32_t)w[2]; }
bool highKeys(const Arm& AH, std::vector<HKey>& keys, Poll& pl) {   /* false = cancelled: keys partial, never marked built */
    keys.resize((size_t)AH.nt);
    for (int t = 0; t < AH.nt; ++t) { if ((t & 4095) == 4095 && pl.tick(4096)) return false; keys[(size_t)t] = HKey(triKeyU(&AH.tri[3 * (size_t)t]), t); }
    return ladder_cancel::polledSort(keys, pl);
}
void sameMap(const Arm& AH, const std::vector<HKey>& keys, const Arm& AO, std::vector<int>& m, Poll& pl) {   /* cancelled: m partial */
    m.assign((size_t)AO.nt, -1);
    for (int t = 0; t < AO.nt; ++t) {
        if ((t & 1023) == 1023 && pl.tick(4096)) return;
        const int32_t* w = &AO.tri[3 * (size_t)t];
        const uint64_t k = triKeyU(w);
        auto it = std::lower_bound(keys.begin(), keys.end(), HKey(k, std::numeric_limits<int>::min()));
        if (it == keys.end() || it->first != k) continue;
        const int32_t* v = &AH.tri[3 * (size_t)it->second];
        if (v[0] == w[0] && v[1] == w[1] && v[2] == w[2]) m[(size_t)t] = it->second;
    }
}
/* qd compare() with H and U */
void compare2(const Frame& F, const Img& H, const HShade& S, const std::vector<float>& jacH, const Img& O, const std::vector<int>& same2,
              double ztol, Acc& A, Stats& st, Poll& pl) {
    const size_t N = (size_t)F.W * F.H;
    const Suns& sun = suns();
    for (size_t i = 0; i < N; ++i) {
        if ((i & 2047) == 2047 && pl.tick(4096)) return;
        const bool h = H.t[i] >= 0, o = O.t[i] >= 0;
        if (!h && !o) continue;
        A.covH += h; A.covO += o;
        if (h != o) { A.xr += 1; continue; }
        A.both += 1; ++st.bothSamples;
        if (same2[(size_t)O.t[i]] == H.t[i] && H.face[i] == O.face[i]) {
            /* U: identical triangle + identical inputs -> identical z / attributes: d = 0 for every sun, same, chord 0, du = dv = 0 */
            ++st.uSamples;
            A.same += 1;
            A.chordMax = std::max(A.chordMax, 0.0);
            A.ht[histBin(0.0, 0.25)] += 1;
            const float* Sj = &jacH[4 * (size_t)H.t[i]];
            if (!std::isnan(Sj[0])) { A.hs[histBin(0.0, 0.025)] += 1; A.slideMax = std::max(A.slideMax, 0.0); A.slideN += 1; }
            continue;
        }
        const float* ah = &H.a[i * 5]; const float* ao = &O.a[i * 5];
        const double* nh = &S.n[3 * i];
        double no[3] = { ao[0], ao[1], ao[2] };
        fr::norm3(no);
        for (int s = 0; s < 3; ++s) {
            const double lh = S.l[3 * i + s], lo = std::max(0.0, fr::dot3(no, sun.s[s]));
            const double d = std::fabs(lh - lo);
            if (d > 0.05) A.ch5[s] += 1;
            if (d > 0.10) A.ch10[s] += 1;
        }
        if (std::fabs((double)H.z[i] - O.z[i]) <= ztol && H.face[i] == O.face[i]) {
            A.same += 1;
            const double dn[3] = { nh[0] - no[0], nh[1] - no[1], nh[2] - no[2] };
            const double ch = std::sqrt(fr::dot3(dn, dn));
            A.chordMax = std::max(A.chordMax, ch);
            if (ch > kChord8) A.chordOver += 1;
            const float* Sj = &jacH[4 * (size_t)H.t[i]];
            const double du = (double)ao[3] - ah[3], dv = (double)ao[4] - ah[4];
            const double tx = std::sqrt(du * du + dv * dv) * 1024.0;
            A.ht[histBin(tx, 0.25)] += 1;
            if (!std::isnan(Sj[0])) {
                const double sx = Sj[0] * du + Sj[1] * dv, sy = Sj[2] * du + Sj[3] * dv;
                const double sl = std::sqrt(sx * sx + sy * sy);
                A.hs[histBin(sl, 0.025)] += 1;
                A.slideMax = std::max(A.slideMax, sl); A.slideN += 1;
            }
        }
    }
}

/* ---- lane M's canonical poses (qd.cpp L1587-1700, our code; skeleton = the engine's fidelity_skeleton.h) ---- */
struct QPoseRot { const char* joint; double axis[3]; double deg; };
const QPoseRot kQPose1[] = {   /* arms down + head turn */
    { "mShoulderLeft", { 1, 0, 0 }, -60 }, { "mShoulderRight", { 1, 0, 0 }, 60 },
    { "mNeck", { 0, 0, 1 }, 20 }, { "mHead", { 0, 0, 1 }, 20 }, { "mHead", { 0, 1, 0 }, 10 } };
const QPoseRot kQPose2[] = {   /* elbows, hips, knees bent */
    { "mElbowLeft", { 0, 0, 1 }, -70 }, { "mElbowRight", { 0, 0, 1 }, 70 },
    { "mHipLeft", { 0, 1, 0 }, -45 }, { "mHipRight", { 0, 1, 0 }, -45 },
    { "mKneeLeft", { 0, 1, 0 }, 60 }, { "mKneeRight", { 0, 1, 0 }, 60 } };
const QPoseRot kQPose3[] = {   /* torso twist, chest bend, wrists, ankles, collars */
    { "mTorso", { 0, 0, 1 }, 25 }, { "mChest", { 0, 1, 0 }, 15 },
    { "mWristLeft", { 1, 0, 0 }, 30 }, { "mWristRight", { 1, 0, 0 }, -30 },
    { "mAnkleLeft", { 0, 1, 0 }, 20 }, { "mAnkleRight", { 0, 1, 0 }, -15 },
    { "mCollarLeft", { 1, 0, 0 }, -15 }, { "mCollarRight", { 1, 0, 0 }, 15 } };
struct QAff { double m[12]; };   /* row-major 3x4 [R | t] */
QAff qaffIdent() { QAff a; std::memset(a.m, 0, sizeof(a.m)); a.m[0] = a.m[5] = a.m[10] = 1.0; return a; }
QAff qaffMul(const QAff& A, const QAff& B) {   /* A o B */
    QAff C;
    for (int r = 0; r < 3; ++r) {
        for (int c = 0; c < 3; ++c) C.m[r * 4 + c] = A.m[r * 4] * B.m[c] + A.m[r * 4 + 1] * B.m[4 + c] + A.m[r * 4 + 2] * B.m[8 + c];
        C.m[r * 4 + 3] = A.m[r * 4] * B.m[3] + A.m[r * 4 + 1] * B.m[7] + A.m[r * 4 + 2] * B.m[11] + A.m[r * 4 + 3];
    }
    return C;
}
QAff qrotAbout(const double* axis0, double deg, const double* p) {
    double ax[3] = { axis0[0], axis0[1], axis0[2] };
    const double l = std::sqrt(ax[0] * ax[0] + ax[1] * ax[1] + ax[2] * ax[2]);
    for (int e = 0; e < 3; ++e) ax[e] /= l;
    const double a = deg * fr::kPi / 180.0, c = std::cos(a), s = std::sin(a), t = 1.0 - c;
    QAff R;
    R.m[0] = t * ax[0] * ax[0] + c;         R.m[1] = t * ax[0] * ax[1] - s * ax[2]; R.m[2] = t * ax[0] * ax[2] + s * ax[1];
    R.m[4] = t * ax[0] * ax[1] + s * ax[2]; R.m[5] = t * ax[1] * ax[1] + c;         R.m[6] = t * ax[1] * ax[2] - s * ax[0];
    R.m[8] = t * ax[0] * ax[2] - s * ax[1]; R.m[9] = t * ax[1] * ax[2] + s * ax[0]; R.m[10] = t * ax[2] * ax[2] + c;
    for (int r = 0; r < 3; ++r) R.m[r * 4 + 3] = p[r] - (R.m[r * 4] * p[0] + R.m[r * 4 + 1] * p[1] + R.m[r * 4 + 2] * p[2]);
    return R;
}
const std::map<std::string, int>& qskelIndex() {
    static const std::map<std::string, int> m = [] {
        std::map<std::string, int> mm;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) mm[kFgSkeleton[i].name] = (int)i;   /* last-wins, as the engine */
        return mm;
    }();
    return m;
}
/* palette for pose 1..3 + mesh-local joint -> skeleton index (qd canonPalette) */
void canonPalette(int pose, const std::vector<double>& jo, const std::vector<std::string>& jn, std::vector<QAff>& G, std::vector<int>& j2s) {
    const unsigned N = kFgSkeletonCount;
    std::vector<double> sw(N * 3, 0.0), mp(N * 3, 0.0);
    for (unsigned s = 0; s < N; ++s) {
        const int p = kFgSkeleton[s].parent;
        for (int k = 0; k < 3; ++k) sw[3 * s + k] = (p >= 0 ? sw[3 * (size_t)p + k] : 0.0) + (double)kFgSkeleton[s].rest[k];
    }
    std::vector<int> have(N, 0);
    int nHave = 0;
    const size_t nj = std::min(jn.size(), jo.size() / 3);
    j2s.assign(std::max<size_t>(jn.size(), 1), 0);
    for (size_t k = 0; k < nj; ++k) {
        auto it = qskelIndex().find(jn[k]);
        if (it == qskelIndex().end()) continue;
        j2s[k] = it->second;
        const double* o = &jo[3 * k];
        if (o[0] == 0.0 && o[1] == 0.0 && o[2] == 0.0) continue;   /* singular inverse bind (decoder wrote zeros): skip, as M */
        for (int r = 0; r < 3; ++r) mp[3 * (size_t)it->second + r] = o[r];
        if (!have[(size_t)it->second]) ++nHave;
        have[(size_t)it->second] = 1;
    }
    double off[3] = { 0, 0, 0 };
    if (nHave > 0)
        for (int k = 0; k < 3; ++k) {
            std::vector<double> d;
            for (unsigned s = 0; s < N; ++s) if (have[s]) d.push_back(mp[3 * s + k] - sw[3 * s + k]);
            std::nth_element(d.begin(), d.begin() + d.size() / 2, d.end());
            off[k] = d[d.size() / 2];
        }
    std::vector<double> piv(N * 3);
    for (unsigned s = 0; s < N; ++s) for (int k = 0; k < 3; ++k) piv[3 * s + k] = have[s] ? mp[3 * s + k] : sw[3 * s + k] + off[k];
    std::vector<QAff> L(N, qaffIdent());
    const QPoseRot* rots = pose == 1 ? kQPose1 : pose == 2 ? kQPose2 : kQPose3;
    const size_t nr = pose == 1 ? sizeof(kQPose1) / sizeof(kQPose1[0]) : pose == 2 ? sizeof(kQPose2) / sizeof(kQPose2[0]) : sizeof(kQPose3) / sizeof(kQPose3[0]);
    for (size_t i = 0; i < nr; ++i) {
        auto it = qskelIndex().find(rots[i].joint);
        if (it == qskelIndex().end()) continue;
        L[(size_t)it->second] = qaffMul(L[(size_t)it->second], qrotAbout(rots[i].axis, rots[i].deg, &piv[3 * (size_t)it->second]));
    }
    G.assign(N, qaffIdent());
    for (unsigned s = 0; s < N; ++s) { const int p = kFgSkeleton[s].parent; G[s] = p >= 0 ? qaffMul(G[(size_t)p], L[s]) : L[s]; }
}
/* qd applyCanonPose: linear blend of the palette by the vertex's slots (normalised by their sum), normals re-normalised */
void applyCanonPose(float* pos, float* nrm, int nv, const uint8_t* sj, const float* swt, const std::vector<QAff>& G, const std::vector<int>& j2s,
                    Poll& pl) {
    for (int i = 0; i < nv; ++i) {
        if ((i & 63) == 63 && pl.tick(4096)) return;
        double S[12] = { 0 }, ws = 0;
        for (int x = 0; x < 4; ++x) {
            const int j = sj[4 * (size_t)i + x]; const double w = swt[4 * (size_t)i + x];
            if (j == 255 || !(w > 0)) continue;
            const int s = j < (int)j2s.size() ? j2s[(size_t)j] : 0;
            for (int e = 0; e < 12; ++e) S[e] += w * G[(size_t)s].m[e];
            ws += w;
        }
        if (!(ws > 0)) continue;
        for (int e = 0; e < 12; ++e) S[e] /= ws;
        float* P = &pos[3 * (size_t)i]; float* Nn = &nrm[3 * (size_t)i];
        const double p[3] = { P[0], P[1], P[2] }, n0[3] = { Nn[0], Nn[1], Nn[2] };
        double n[3];
        for (int r = 0; r < 3; ++r) {
            P[r] = (float)(S[r * 4] * p[0] + S[r * 4 + 1] * p[1] + S[r * 4 + 2] * p[2] + S[r * 4 + 3]);
            n[r] = S[r * 4] * n0[0] + S[r * 4 + 1] * n0[1] + S[r * 4 + 2] * n0[2];
        }
        fr::norm3(n);
        for (int r = 0; r < 3; ++r) Nn[r] = (float)n[r];
    }
}

/* one view of HIGH at (pose, band): frame, projection of every vertex, raster + uv Jacobian, shading */
struct ViewHigh { Frame F; Proj P; Img IH; std::vector<float> jac; HShade SH; };

size_t viewBytes(const Frame& F, int nv, int nt) {   /* the cache's accounting: Img 32 B + HShade 48 B per sample, P, jac */
    return (size_t)F.W * F.H * 80 + (size_t)nv * 24 + (size_t)nt * 16;
}
/* the bytes a view's buffers really hold: a reused buffer keeps its capacity (review 10-17n F1). A fresh view built for F holds
 * exactly viewBytes(F) (every buffer is sized once from empty, or reserve(n) on the polled path) */
size_t viewReal(const ViewHigh& V) {
    const auto b = [](const auto& v) { return v.capacity() * sizeof(*v.data()); };
    return b(V.IH.z) + b(V.IH.a) + b(V.IH.t) + b(V.IH.face) + b(V.P.X) + b(V.P.Y) + b(V.P.Z) + b(V.jac) + b(V.SH.n) + b(V.SH.l);
}
size_t imgReal(const Img& I) {   /* [FF F5] the level raster's real bytes (Ctx::IO) */
    const auto b = [](const auto& v) { return v.capacity() * sizeof(*v.data()); };
    return b(I.z) + b(I.a) + b(I.t) + b(I.face);
}

}  // namespace

struct Ctx {
    ladder_hyb::Grid g;
    double px[ladder_hyb::kBands] = {};
    int nPoses = 1;
    size_t cap = 0;
    std::vector<std::vector<float>> posP, nrmP;   /* [pose] for pose >= 1 (index 0 = the Grid's own arrays) */
    std::vector<std::vector<int>> same;            /* [level] U map, built on first use */
    std::vector<char> sameHave;
    std::vector<int> sameHigh;                     /* HIGH vs HIGH (level -1, the control) */
    bool sameHighHave = false;
    std::vector<HKey> hkeys;                       /* HIGH's sorted (key, t): built once, on the first U map */
    bool hkeysHave = false;
    int cBand = -1;                                /* the cached band (LRU of one band: the scheduler walks one band at a time) */
    std::vector<std::vector<ViewHigh>> cache;      /* [pose] HIGH's 8 views at cBand; empty = not cached */
    std::vector<ViewHigh> spare;                   /* A2: earlier bands' views, their buffers reused (never read before a rebuild) */
    size_t spareBytes = 0;                         /* the pool's REAL bytes (viewReal): cache + pool stay within the cap (F1) */
    size_t cacheBytes = 0;
    ViewHigh tmp;
    Img IO;
    int relBand = -1;                              /* [FF F5] cBand once its cached publish released tmp + IO (once per band visit; -1 at a band change) */
    bool bandStreamed = false;                     /* [FF F5] a pose of cBand streamed (it uses tmp legitimately) */
    Stats st;
    Poll pl;                                       /* A2 cancel: sticky; once hit, every acc() / confirm() returns false at once */

    const float* pos(int p) const { return p == 0 ? g.pos : posP[(size_t)p].data(); }
    const float* nrm(int p) const { return p == 0 ? g.nrm : nrmP[(size_t)p].data(); }
    Arm high(int p) const { return Arm{ pos(p), nrm(p), g.uv, g.srcTri, g.srcFace, (int)g.nSrcTri }; }
    Arm level(int p, int l) const { return l < 0 ? high(p) : Arm{ pos(p), nrm(p), g.uv, g.lvTri[l], g.lvFace[l], (int)g.lvNTri[l] }; }
    void spareIn(ViewHigh&& V) { spareBytes += viewReal(V); spare.push_back(std::move(V)); }
    void spareDrop() { spareBytes -= viewReal(spare.back()); spare.pop_back(); ++st.spareDropped; }
    /* an EXACT-fit spare for a view of `need` bytes, else a fresh view: a bigger spare would hold more than the cap counts (F1) */
    ViewHigh spareTake(size_t need) {
        for (size_t i = spare.size(); i-- > 0;) {
            if (viewReal(spare[i]) != need) continue;
            ViewHigh V = std::move(spare[i]);
            if (i + 1 != spare.size()) spare[i] = std::move(spare.back());
            spare.pop_back();
            spareBytes -= need;
            ++st.spareReused;
            return V;
        }
        return ViewHigh();
    }
    bool buildView(int p, int b, int v, ViewHigh& V) {   /* false = cancelled: V is partial (the caller drops it) */
        const double t0 = nowMs();
        makeFrame(pos(p), (int)g.nVerts, px[b], v, V.F, pl);
        if (!pl.hit) project(V.F, pos(p), (int)g.nVerts, V.P, pl);
        if (!pl.hit) raster2(V.F, high(p), V.P, V.IH, &V.jac, pl);
        if (!pl.hit) shadeHigh(V.F, V.IH, V.SH, pl);
        st.msHigh += nowMs() - t0;
        return !pl.hit;
    }
};

Ctx* create(const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands], const ladder_qdcheck::SkinIn* skin, size_t cacheCapBytes,
            bool (*cancel)()) {
    if (!g.pos || !g.nrm || !g.uv || !g.srcTri || !g.srcFace || g.nVerts == 0 || g.nSrcTri == 0 || g.nLevels < 0 || g.nLevels > ladder_hyb::kGridLevels)
        return nullptr;
    std::unique_ptr<Ctx> c(new Ctx());   /* owned until fully built (ON1 review A5): a later allocation that throws frees it */
    c->pl = Poll(cancel);
    c->g = g;
    for (int b = 0; b < ladder_hyb::kBands; ++b) c->px[b] = pxMesh[b];
    c->cap = cacheCapBytes;
    c->same.resize((size_t)g.nLevels); c->sameHave.assign((size_t)g.nLevels, 0);
    if (skin && skin->jointIndex && skin->jointWeight && (skin->nNames > 0 || skin->nPivots > 0)) {
        const double t0 = nowMs();
        std::vector<double> jo(skin->jointPivot, skin->jointPivot + 3 * (size_t)std::max(0, skin->nPivots));
        std::vector<std::string> jn;
        for (int k = 0; k < skin->nNames; ++k) jn.emplace_back(skin->jointName[k] ? skin->jointName[k] : "");
        c->nPoses = 4;
        c->posP.resize(4); c->nrmP.resize(4);
        for (int p = 1; p < 4 && !c->pl.hit; ++p) {
            c->posP[(size_t)p].assign(g.pos, g.pos + 3 * (size_t)g.nVerts);
            c->nrmP[(size_t)p].assign(g.nrm, g.nrm + 3 * (size_t)g.nVerts);
            std::vector<QAff> G; std::vector<int> j2s;
            canonPalette(p, jo, jn, G, j2s);
            applyCanonPose(c->posP[(size_t)p].data(), c->nrmP[(size_t)p].data(), (int)g.nVerts, skin->jointIndex, skin->jointWeight, G, j2s, c->pl);
        }
        c->st.msPose = nowMs() - t0;
    }
    if (c->pl.hit) c->st.cancels = 1;   /* a cancelled Ctx, not nullptr (nullptr = bad input): every acc() / confirm() then fails */
    return c.release();
}

void destroy(Ctx* c) { delete c; }
int poses(const Ctx* c) { return c ? c->nPoses : 0; }
const Stats& stats(const Ctx* c) { return c->st; }
bool cancelled(const Ctx* c) { return c && c->pl.hit; }

/* the A2 cancel: on a hit, *out stays untouched, nothing partial is published (U map, HIGH views), the Ctx stays cancelled */
static bool cancelOut(Ctx* c) { c->st.cancels = 1; return false; }

bool acc(Ctx* c, int pose, int band, int level, Acc* out) {
    if (!c || !out || pose < 0 || pose >= c->nPoses || band < 0 || band >= ladder_hyb::kBands || level < -1 || level >= c->g.nLevels) return false;
    if (c->pl.hit || c->pl.now()) return cancelOut(c);
    Acc a;   /* accumulated here, moved to *out only when complete (the same adds in the same order as before) */
    ++c->st.confirms;
    const Arm AH = c->high(pose), AO = c->level(pose, level);
    /* U map: per level, pose-independent (it compares vertex ids only) */
    const std::vector<int>* sm;
    const bool needMap = level < 0 ? !c->sameHighHave : !c->sameHave[(size_t)level];
    if (needMap && !c->hkeysHave) { if (!highKeys(AH, c->hkeys, c->pl)) return cancelOut(c); c->hkeysHave = true; }
    if (level < 0) {
        if (!c->sameHighHave) { sameMap(AH, c->hkeys, AH, c->sameHigh, c->pl); if (c->pl.hit) return cancelOut(c); c->sameHighHave = true; }
        sm = &c->sameHigh;
    } else {
        if (!c->sameHave[(size_t)level]) { sameMap(AH, c->hkeys, AO, c->same[(size_t)level], c->pl); if (c->pl.hit) return cancelOut(c); c->sameHave[(size_t)level] = 1; }
        sm = &c->same[(size_t)level];
    }
    const double ztol = 3.0 * c->px[band];
    /* HIGH's 8 views per pose at one band: cached while the band's poses fit the cap, else built per view and dropped */
    if (c->cBand != band) {
        /* A2: the previous band's views go to the spare pool (moved, not freed: one ~96 MB release was the confirm's longest
         * unpolled stretch); an exact-fit one is reused below, the rest are released one view between polls. Every buffer is
         * fully rewritten where it is read (the streamed path has always reused c->tmp this way), so the results are unchanged */
        for (auto& pv : c->cache) for (auto& V : pv) c->spareIn(std::move(V));
        c->cache.assign((size_t)c->nPoses, std::vector<ViewHigh>()); c->cacheBytes = 0; c->cBand = band;
        c->bandStreamed = false;
        c->relBand = -1;   /* [FF F5, lane-QD note 1] once per band VISIT: k, j (all streamed), k again must release again */
    }
    bool cached = !c->cache[(size_t)pose].empty();
    if (!cached) {
        size_t need = 0, needV[kViews];
        for (int v = 0; v < kViews; ++v) {
            Frame F; makeFrame(c->pos(pose), (int)c->g.nVerts, c->px[band], v, F, c->pl);
            if (c->pl.hit) return cancelOut(c);
            needV[v] = viewBytes(F, (int)c->g.nVerts, (int)c->g.nSrcTri);
            need += needV[v];
        }
        if (c->cacheBytes + need <= c->cap) {
            /* built privately, published only once all 8 views exist (ON1 review A1): a throw mid-build (an allocation) or a
             * cancel leaves the cache empty, so a finer candidate in the same band rebuilds instead of trusting a partial cache.
             * F1 (review 10-17n): exact-fit spares only (a fresh view is exactly viewBytes, so the cap's count = the real bytes, as
             * before A2), and the pool is trimmed first so cache + pool + this pose never exceed the cap */
            std::vector<ViewHigh> views;
            views.reserve((size_t)kViews);
            for (int v = 0; v < kViews; ++v) views.push_back(c->spareTake(needV[v]));
            while (!c->spare.empty() && c->cacheBytes + need + c->spareBytes > c->cap) {
                c->spareDrop();
                if (c->pl.tick(4096)) { for (auto& V : views) c->spareIn(std::move(V)); return cancelOut(c); }
            }
            for (int v = 0; v < kViews; ++v) {
                if (!c->buildView(pose, band, v, views[(size_t)v])) {   /* cancelled: never published; freed at destroy, not on the way out */
                    for (auto& V : views) c->spareIn(std::move(V));
                    return cancelOut(c);
                }
            }
            c->cache[(size_t)pose] = std::move(views);
            ++c->st.highBuilds;
            c->cacheBytes += need; cached = true;
            c->st.cachePeakBytes = std::max(c->st.cachePeakBytes, c->cacheBytes);
            /* the held peak is now: the pool was trimmed before this build and a view only grows while it is built */
            size_t held = c->spareBytes;
            for (const auto& pv : c->cache) for (const auto& V : pv) held += viewReal(V);
            c->st.viewPeakBytes = std::max(c->st.viewPeakBytes, held);
            /* [FF F5, lane-QD review] a cached band no longer needs the streamed scratch: tmp (one streamed view) and IO (the level
             * raster, sized by the LARGEST frame so far) sat outside the cap at their high-water until destroy. Released for real
             * (swap with an empty object, not shrink_to_fit), one buffer between polls, ONCE per band (the next pose's raster
             * regrows IO to this band's frame: releasing per pose would churn it); raster2 resizes from size 0, so an emptied IO
             * regrows correctly. Rows unchanged = gated (pixcpu6c rows byte-identical to the pre-F5 run), not argued. */
            const size_t scratch = viewReal(c->tmp) + imgReal(c->IO);
            if (scratch > 0 && c->relBand != band) {
                c->relBand = band;
                c->st.scratchPeakBytes = std::max(c->st.scratchPeakBytes, scratch);
                { ViewHigh e; std::swap(c->tmp, e); }
                if (c->pl.tick(4096)) return cancelOut(c);
                { Img e; std::swap(c->IO, e); }
                ++c->st.scratchReleases;
                c->st.scratchAfterReleaseBytes = std::max(c->st.scratchAfterReleaseBytes, viewReal(c->tmp) + imgReal(c->IO));   /* want 0 */
            }
        } else {
            ++c->st.streamedBands;
            c->bandStreamed = true;   /* [FF F5] tmp is in use in this band from here */
            /* streamed: the spare views are not reused this band; release them one view at a time between polls (the old
             * code's band-change release, in pieces) so the streamed peak stays the old one */
            while (!c->spare.empty()) { c->spareDrop(); if (c->pl.tick(4096)) return cancelOut(c); }
        }
    }
    for (int v = 0; v < kViews; ++v) {
        ViewHigh* V = cached ? &c->cache[(size_t)pose][(size_t)v] : &c->tmp;
        if (!cached && !c->buildView(pose, band, v, *V)) return cancelOut(c);
        const double t0 = nowMs();
        raster2(V->F, AO, V->P, c->IO, nullptr, c->pl);
        if (c->pl.hit) return cancelOut(c);
        c->st.scratchPeakBytes = std::max(c->st.scratchPeakBytes, viewReal(c->tmp) + imgReal(c->IO));   /* [FF F5] */
        if (cached && !c->bandStreamed && viewReal(c->tmp) > 0) ++c->st.tmpInCached;   /* [FF F5] the invariant: must stay 0 */
        const double t1 = nowMs();
        compare2(V->F, V->IH, V->SH, V->jac, c->IO, *sm, ztol, a, c->st, c->pl);
        if (c->pl.hit) return cancelOut(c);
        c->st.msLevel += t1 - t0; c->st.msCompare += nowMs() - t1;
        ++c->st.levelRasters;
    }
    *out = std::move(a);
    return true;
}

void to_pix(const Acc& a, ladder_hyb::Pix* out) {
    const double cH = std::max(1.0, a.covH);
    out->covH = a.covH; out->covO = a.covO; out->xorPct = 100.0 * a.xr / cH;
    for (int k = 0; k < 3; ++k) out->b5[k] = 100.0 * a.ch5[k] / cH;
    out->slideP99 = histQ(a.hs, 0.025, 0.99);
}

bool confirm(void* ctx, int band, int level, ladder_hyb::Pix* out) {
    Ctx* c = static_cast<Ctx*>(ctx);
    if (!c || !out || level < 0) return false;
    ladder_hyb::Pix worst;
    for (int p = 0; p < c->nPoses; ++p) {
        Acc a;
        if (!acc(c, p, band, level, &a)) return false;
        ladder_hyb::Pix x; to_pix(a, &x);
        if (p == 0) { worst = x; continue; }
        worst.covH = std::max(worst.covH, x.covH); worst.covO = std::max(worst.covO, x.covO); worst.xorPct = std::max(worst.xorPct, x.xorPct);
        for (int k = 0; k < 3; ++k) worst.b5[k] = std::max(worst.b5[k], x.b5[k]);
        worst.slideP99 = std::max(worst.slideP99, x.slideP99);
    }
    *out = worst;
    return true;
}

}  // namespace ladder_pixcpu
