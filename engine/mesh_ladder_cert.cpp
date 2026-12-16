/* mesh_ladder_cert.cpp -- R1b: see mesh_ladder_cert.h. Uses the fidelity gate's renderer and metric
 * (engine/fidelity_raster.h, header-only, namespace fidelity_raster) so the engine's d_cert and the gate tool's are
 * computed by the same code on the same step grid; this file adds the ladder plumbing: all levels in one sweep, the
 * transition rows, the posed frames, the monotone fold and the write-back into LevelRec. */
#include "mesh_ladder_cert.h"

#include "fidelity_raster.h"
#include "mesh_decode.h"
#include "mesh_simplify.h"   /* [BUDGET] simplify_cancel_poll: the in-session builder's yield */

#include <algorithm>
#include <array>
#include <cstdlib>
#include <chrono>
#include <cmath>
#include <limits>

namespace ladder {

namespace {
/* The sensitivity arm's pixel rule: a coverage flip, or CIEDE2000 >= T. Also splits the differing pixels into coverage
 * flips, 1-LSB shading (max channel difference 1) and larger shading changes. */
struct DECount { long n = 0, cov = 0, lsb1 = 0, shade = 0; };
DECount countDE(const fidelity_raster::Shot& a, const fidelity_raster::Shot& b, double T) {
    namespace fr = fidelity_raster;
    DECount c;
    for (size_t pi = 0; pi < a.rb.tri.size(); ++pi) {
        const bool ca = a.rb.tri[pi] >= 0, cb = b.rb.tri[pi] >= 0;
        if (ca != cb) { ++c.n; ++c.cov; continue; }
        if (!ca) continue;
        const uint8_t* ra = &a.rgb[3 * pi]; const uint8_t* rb = &b.rgb[3 * pi];
        int md = 0;
        for (int k = 0; k < 3; ++k) md = std::max(md, std::abs((int)ra[k] - (int)rb[k]));
        if (md == 0) continue;
        double la[3], lb[3];
        fr::srgb8ToLab(ra, la);
        fr::srgb8ToLab(rb, lb);
        if (fr::deltaE2000(la, lb) < T) continue;
        ++c.n;
        if (md == 1) ++c.lsb1; else ++c.shade;
    }
    return c;
}
}  // namespace

bool ladder_certify(Ladder& L, const CertParams& p, CertInfo* info, const CpuMesh* rig) {
    namespace fr = fidelity_raster;
    const auto t0 = std::chrono::steady_clock::now();
    CertInfo local;
    CertInfo& I = info ? *info : local;
    I = CertInfo();
    const int K = (int)L.levels.size();
    if (K < 1 || L.verts.empty() || L.hdr.vertexFormat != VF_SKINNED_F32) return false;
    I.levels.assign((size_t)K, CertLevelInfo());
    if (K == 1) return true;

    /* surfaces per pose (0 = rest) per level */
    std::vector<std::vector<uint16_t>> idx((size_t)K);
    for (int l = 0; l < K; ++l) {
        const LevelRec& r = L.levels[(size_t)l];
        idx[(size_t)l].assign(L.indices.begin() + r.indexFirst, L.indices.begin() + r.indexFirst + r.indexCount);
    }
    std::vector<std::vector<fr::Surf>> S(1, std::vector<fr::Surf>((size_t)K));
    for (int l = 0; l < K; ++l) S[0][(size_t)l] = fr::surfFrom(L.verts, idx[(size_t)l]);
    if (p.posed && rig && rig->hasInvBind) {
        std::vector<double> piv;
        fr::jointPivots(*rig, piv);
        for (int pose = 1; pose <= 3; ++pose) {
            std::vector<fr::Aff> G;
            fr::buildPalette(pose, piv, G);
            S.emplace_back((size_t)K);
            for (int l = 0; l < K; ++l) S.back()[(size_t)l] = fr::posedSurf(L.verts, idx[(size_t)l], G);
        }
    }
    const int nPose = (int)S.size();
    I.poses = nPose;
    std::vector<std::array<double, 3>> centers((size_t)nPose);
    double R = 0.0;
    for (int q = 0; q < nPose; ++q) {
        double c[3];
        const double r = fr::objRadius(S[(size_t)q][0], c);
        for (int k = 0; k < 3; ++k) centers[(size_t)q][(size_t)k] = c[k];
        if (q == 0) R = r;
    }
    I.R = R;
    for (int k = 0; k < 3; ++k) I.center[k] = centers[0][(size_t)k];
    if (!(R > 0.0)) return false;
    const double ppmLo = 0.25 / R;
    const double ppmHi = std::min(p.radiusPxMax / R, fr::kPpmAt1m1080 / 1.0);   /* never nearer than 1 m */
    I.ppmLo = ppmLo;
    I.ppmHi = ppmHi;
    const double f = std::pow(2.0, 1.0 / p.stepsPerOctave);
    const int  levOf[2] = { p.faithfulLev, p.lossyLev };
    const long limOf[2] = { p.faithfulPx, p.lossyPx };

    /* per level, per rule t (0 FAITHFUL, 1 LOSSY): the FULL rule (vs HIGH + transition, every pose) and the REST-ONLY
     * vs-HIGH certificate (the gate's certLadder quantity, for the oracle) */
    std::vector<double> passFull((size_t)K * 2, 0.0), passRest((size_t)K * 2, 0.0);
    std::vector<char> failFull((size_t)K * 2, 0), failRest((size_t)K * 2, 0);
    std::vector<char> live((size_t)K, 0), need((size_t)K, 0);
    for (double ppm = ppmLo; ppm <= ppmHi * 1.000001; ppm *= f) {
        bool any = false;
        for (int l = 1; l < K; ++l) {
            bool lv = false;
            for (int t = 0; t < 2; ++t) if (!failFull[(size_t)l * 2 + t] || !failRest[(size_t)l * 2 + t]) lv = true;
            live[(size_t)l] = lv;
            any = any || lv;
        }
        if (!any) break;
        need[0] = 1;
        for (int l = 1; l < K; ++l) need[(size_t)l] = live[(size_t)l] || (p.transitions && l + 1 < K && live[(size_t)l + 1]);
        const double d = fr::kPpmAt1m1080 / ppm;
        /* worst over views and poses: vs HIGH (rest only / every pose) and vs L-1 (every pose), per strictness level */
        std::vector<fr::ObjLev> oRest((size_t)K), oAll((size_t)K), oTr((size_t)K);
        std::vector<DECount> wH((size_t)K), wT((size_t)K);   /* sensitivity arm: worst view, vs HIGH / transition */
        const bool custom = p.faithfulDE > 0.0;
        for (int q = 0; q < nPose; ++q) {
            const std::vector<fr::Surf>& SS = S[(size_t)q];
            for (int vi = 0; vi < 8; ++vi) {
                /* level surfaces are subsets of HIGH's vertices (delete-only), so HIGH's screen box frames them all */
                const fr::View3 v = fr::viewFor(SS[0], nullptr, nullptr, centers[(size_t)q].data(), vi, d, 1080);
                if (!v.ok) continue;
                std::vector<fr::Shot> sh((size_t)K);
                for (int l = 0; l < K; ++l) if (need[(size_t)l]) { fr::shoot(SS[(size_t)l], v, sh[(size_t)l]); ++I.renders; }
                for (int l = 1; l < K; ++l) {
                    if (!live[(size_t)l]) continue;
                    const fr::LevStats sH = fr::compareRgb(sh[0].rb, sh[0].rgb, sh[(size_t)l].rb, sh[(size_t)l].rgb);
                    fr::foldView(oAll[(size_t)l], sH);
                    if (q == 0) fr::foldView(oRest[(size_t)l], sH);
                    if (custom) {
                        const DECount cH = countDE(sh[0], sh[(size_t)l], p.faithfulDE);
                        if (cH.n > wH[(size_t)l].n) wH[(size_t)l] = cH;
                        if (p.transitions) {
                            const DECount cT = countDE(sh[(size_t)l - 1], sh[(size_t)l], p.faithfulDE);
                            if (cT.n > wT[(size_t)l].n) wT[(size_t)l] = cT;
                        }
                    }
                    if (p.transitions)
                        fr::foldView(oTr[(size_t)l], fr::compareRgb(sh[(size_t)l - 1].rb, sh[(size_t)l - 1].rgb,
                                                                    sh[(size_t)l].rb, sh[(size_t)l].rgb));
                }
            }
        }
        for (int l = 1; l < K; ++l) {
            if (!live[(size_t)l]) continue;
            for (int t = 0; t < 2; ++t) {
                const size_t k = (size_t)l * 2 + t;
                const int lv = levOf[t];
                if (!failRest[k]) { if (oRest[(size_t)l].lev[lv] <= limOf[t]) passRest[k] = ppm; else failRest[k] = 1; }
                if (!failFull[k]) {
                    bool ok = oAll[(size_t)l].lev[lv] <= limOf[t] && (!p.transitions || oTr[(size_t)l].lev[lv] <= limOf[t]);
                    if (t == 0 && custom) ok = wH[(size_t)l].n <= limOf[t] && (!p.transitions || wT[(size_t)l].n <= limOf[t]);
                    if (ok) passFull[k] = ppm;
                    else {
                        failFull[k] = 1;
                        if (t == 0 && custom) {
                            const DECount& w = (wH[(size_t)l].n > limOf[t]) ? wH[(size_t)l] : wT[(size_t)l];
                            I.levels[(size_t)l].failCov = w.cov; I.levels[(size_t)l].failLsb1 = w.lsb1; I.levels[(size_t)l].failShade = w.shade;
                        }
                    }
                }
            }
        }
        ++I.steps;
    }

    const double kInf = std::numeric_limits<double>::infinity();
    auto dist = [&](double ppm) { return ppm > 0.0 ? fr::kPpmAt1m1080 / ppm : kInf; };
    double prev[2] = { 0.0, 0.0 };
    for (int l = 1; l < K; ++l) {
        CertLevelInfo& ci = I.levels[(size_t)l];
        LevelRec& r = L.levels[(size_t)l];
        double dt[2];
        for (int t = 0; t < 2; ++t) {
            const size_t k = (size_t)l * 2 + t;
            ci.ppmRest[t] = passRest[k];
            ci.censored[t] = !failFull[k];
            dt[t] = std::max(dist(passFull[k]), prev[t]);   /* monotone in L */
            prev[t] = dt[t];
        }
        ci.dFaithful = dist(passFull[(size_t)l * 2 + 0]);
        ci.dLossy = dist(passFull[(size_t)l * 2 + 1]);
        r.dCert[TIER_FAITHFUL] = (r.tierClass <= TIER_FAITHFUL) ? (float)dt[0] : std::numeric_limits<float>::infinity();
        r.dCert[TIER_LOSSY]    = (r.tierClass <= TIER_LOSSY)    ? (float)dt[1] : std::numeric_limits<float>::infinity();
        /* AGGRESSIVE keeps the geometric proxy (4 px); anywhere LOSSY is certified, AGGRESSIVE is legal too */
        if (r.tierClass <= TIER_AGGRESSIVE && r.dCert[TIER_AGGRESSIVE] > r.dCert[TIER_LOSSY])
            r.dCert[TIER_AGGRESSIVE] = r.dCert[TIER_LOSSY];
        r.certSource = 1;
    }
    for (int l = 2; l < K; ++l)   /* AGGRESSIVE stays monotone after the clamp */
        if (L.levels[(size_t)l].dCert[TIER_AGGRESSIVE] < L.levels[(size_t)l - 1].dCert[TIER_AGGRESSIVE])
            L.levels[(size_t)l].dCert[TIER_AGGRESSIVE] = L.levels[(size_t)l - 1].dCert[TIER_AGGRESSIVE];
    L.hdr.certHash = ladder_cert_hash(L);
    I.ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
    return true;
}

bool ladder_cost_curve(Ladder& L, const CurveParams& p, CurveInfo* info, const CpuMesh* rig) {
    namespace fr = fidelity_raster;
    const auto t0 = std::chrono::steady_clock::now();
    CurveInfo local;
    CurveInfo& I = info ? *info : local;
    I = CurveInfo();
    const int K = (int)L.levels.size();
    if (K < 1 || L.verts.empty() || L.hdr.vertexFormat != VF_SKINNED_F32) return false;
    std::vector<std::vector<uint16_t>> idx((size_t)K);
    for (int l = 0; l < K; ++l) {
        const LevelRec& r = L.levels[(size_t)l];
        idx[(size_t)l].assign(L.indices.begin() + r.indexFirst, L.indices.begin() + r.indexFirst + r.indexCount);
    }
    std::vector<std::vector<fr::Surf>> S(1, std::vector<fr::Surf>((size_t)K));
    for (int l = 0; l < K; ++l) S[0][(size_t)l] = fr::surfFrom(L.verts, idx[(size_t)l]);
    if (p.posed && rig && rig->hasInvBind) {
        std::vector<double> piv;
        fr::jointPivots(*rig, piv);
        for (int pose = 1; pose <= 3; ++pose) {
            std::vector<fr::Aff> G;
            fr::buildPalette(pose, piv, G);
            S.emplace_back((size_t)K);
            for (int l = 0; l < K; ++l) S.back()[(size_t)l] = fr::posedSurf(L.verts, idx[(size_t)l], G);
        }
    }
    const int nPose = (int)S.size();
    std::vector<std::array<double, 3>> centers((size_t)nPose);
    double R = 0.0;
    for (int q = 0; q < nPose; ++q) {
        double c[3];
        const double r = fr::objRadius(S[(size_t)q][0], c);
        for (int k = 0; k < 3; ++k) centers[(size_t)q][(size_t)k] = c[k];
        if (q == 0) R = r;
    }
    I.R = R;
    if (!(R > 0.0)) return false;
    const double H = kCurveRefH;
    const double ppmPerM = H / (2.0 * std::tan(0.5 * kCurveVfovRad));   /* ppm at 1 m */
    const double ppm0 = 0.25 / R;
    const double ppmHi = std::min(p.radiusPxMax / R, ppmPerM / p.nearestM);
    const double step = std::pow(2.0, 1.0 / p.stepsPerOctave);
    int M = 1;
    while (M < p.maxPoints && ppm0 * std::pow(step, (double)M) <= ppmHi * 1.000001) ++M;
    std::vector<uint16_t> curve((size_t)K * M, 0);
    std::vector<int> sat((size_t)K, 0);   /* consecutive saturated samples: past 2 the level is not rendered nearer */
    for (int k = 0; k < M; ++k) {
        if (simplify_cancel_poll()) return false;   /* [BUDGET] the in-session builder yields: no curves, the caller retries */
        const double ppm = ppm0 * std::pow(step, (double)k);
        const double d = ppmPerM / ppm;
        std::vector<long> worst((size_t)K, 0);
        bool anyLive = false;
        for (int l = 1; l < K; ++l) anyLive = anyLive || sat[(size_t)l] < 2;
        if (!anyLive) { for (int l = 1; l < K; ++l) curve[(size_t)l * M + k] = 65535; continue; }
        for (int q = 0; q < nPose; ++q) {
            const std::vector<fr::Surf>& SS = S[(size_t)q];
            for (int vi = 0; vi < 8; ++vi) {
                const fr::View3 v = fr::viewFor(SS[0], nullptr, nullptr, centers[(size_t)q].data(), vi, d, (int)H);
                if (!v.ok) continue;
                fr::Shot s0;
                fr::shoot(SS[0], v, s0);
                ++I.renders;
                for (int l = 1; l < K; ++l) {
                    if (sat[(size_t)l] >= 2) continue;
                    fr::Shot sl;
                    fr::shoot(SS[(size_t)l], v, sl);
                    ++I.renders;
                    const fr::LevStats st = fr::compareRgb(s0.rb, s0.rgb, sl.rb, sl.rgb);
                    worst[(size_t)l] = std::max(worst[(size_t)l], st.lev[0]);   /* dE2000 >= 1 or coverage */
                }
            }
        }
        for (int l = 1; l < K; ++l) {
            const long w = (sat[(size_t)l] >= 2) ? 65535 : (worst[(size_t)l] >= p.capPx && sat[(size_t)l] >= 1 ? 65535 : worst[(size_t)l]);
            curve[(size_t)l * M + k] = (uint16_t)std::min<long>(w, 65535);
            sat[(size_t)l] = (w >= 65535 || worst[(size_t)l] >= p.capPx) ? sat[(size_t)l] + 1 : 0;
        }
    }
    L.costCurve.swap(curve);
    L.hdr.curvePoints = (uint16_t)M;
    L.hdr.curveFlags = (uint16_t)(CURVE_WORST_VIEW | (nPose > 1 ? CURVE_POSED : 0));
    L.hdr.curvePpm0 = (float)ppm0;
    L.hdr.curvePpmStep = (float)step;
    L.hdr.curveVersion = kCurveVersion;   /* [CURVEV] */
    L.hdr.certHash = ladder_cert_hash(L);
    I.points = M;
    I.ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
    return true;
}

}  // namespace ladder
