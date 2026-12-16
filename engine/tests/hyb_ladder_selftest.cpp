/* hyb_ladder_selftest.cpp -- (b1) item 5 desk gates on qd's decoded meshes + recorded verdict rows.
 * [lane-OP 2026-10-17; Envy rulings lanes/lane-OP_HYB3_BUILD_RULING_2026-10-17.md 77a8a00a, ITEM5 3dbaa9a2 + addendum 98425733]
 *
 *   6a'  the PRODUCT parameter path (CLM -> CpuMesh -> ladder_hyb_prepare: the engine adapter + kHybMx) == the BENCH path
 *        (qd_operator::build_ladder on the same CLM mesh at mx = kHybMx): tris / floor / level_content_hash per (mesh, level).
 *   6b'  the scheduler THROUGH the product wrappers (ladder_hyb_plan / ladder_hyb_walk + a HybCheck answering from the rows)
 *        == lane-QD's reference picks (previewArm, finalArm) per (mesh, band, tier).
 *   6e   the REAL runtime selection over the assembled blobs: mesh_decode.cpp's attach (the LadderLevelTab of :4271-4280, the
 *        chain lane choice of :4287-4295) + mesh_cache.h's ladder_pressure_pick, at every band's distance, 1080p and 2160p:
 *          - the drawn grid level == the (monotone) pick, inside each band and just nearer than it (the finer band's pick);
 *          - 2160p is finer than or equal to 1080p at the same distance;
 *          - against the reference arms (raw: differs only where the monotone clamp or a floor merge applies; both counted);
 *          - NEG: the same blobs with dCert NOT pre-divided by the runtime px scale must mismatch (tiers M / A).
 *        Also counted: preview / final pairs with the same levels but other bands (Envy's "cert-only" case).
 *        SKIPPED PREVIEWS (the pool publishes no preview whose levels are all HIGH): counted per tier, and each must draw HIGH
 *        at every band and resolution (it has no blob: the mesh stays HIGH, never invisible, until its final lands); their
 *        picks are counted separately in 6b' (skipPicks).
 *
 * PRE-REGISTERED before any 6e data (Envy [dbb114] 10-17, item 5 note 2): the render-thread cert-only update is MATERIAL
 * iff, at MEDIUM (the default walked tier), BOTH
 *   (a) certOnlyPairs >= 1 % of the MEDIUM meshes that publish a preview, AND
 *   (b) the cut they lose this session >= 0.5 % of the MEDIUM final cut, where lost = sum over those pairs and the 4 bands of
 *       (tris drawn with the preview blob - tris drawn with the final blob) at 1080p inside each band, and the final cut = sum
 *       over every MEDIUM (mesh, band) of (source tris - tris drawn with the final blob). Not material -> counted only.
 *
 * Dumps for Envy's own comparator (10-17): <out>.picks.tsv = every product pick (key tier band present, preview / final as
 * picked, as drawn (monotone), skipped-preview flag, clamp flags, the final level's tris in the rows (qd) and in the blob);
 * <out>.drawn.tsv = every 6e selection (key tier which band H in|below drawn). 6b' NEG = the same rows through the product
 * wrappers at margins K = 0 (ladder_hyb::test_set_neg_k0's reading; FF F3: no longer an env var): it must differ from the
 * reference picks somewhere.
 *
 * Run: hyb-ladder-selftest <rows.tsv> <ref_picks.tsv> <bindir> <out.tsv>
 *      rows = qd_gpx6 *_rows.tsv (6b's input); ref = lane-QD's t6_*.md.picks.tsv; bindir/<key>.bin = qd's CLM1 / CLM2 files. */
#include "mesh_ladder.h"
#include "mesh_cache.h"
#include "mesh_decode.h"
#include "ladder_hyb.h"
#include "qd_operator.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <iterator>
#include <limits>
#include <map>
#include <memory>
#include <sstream>
#include <string>
#include <vector>

using namespace ladder_hyb;

namespace {

struct ClmMesh {   /* qd's Mesh, filled exactly as qd.cpp loadMesh (:85) */
    int F = 0; bool skin = false;
    std::vector<float> pos, nrm, uv, sw;
    std::vector<uint8_t> sj;
    std::vector<int> tri, tface;
};
bool loadClm(const std::string& path, ClmMesh& M) {
    std::ifstream f(path, std::ios::binary);
    if (!f) return false;
    std::vector<char> buf((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    size_t o = 0;
    auto rd = [&](void* dst, size_t n) -> bool { if (o + n > buf.size()) return false; std::memcpy(dst, buf.data() + o, n); o += n; return true; };
    char mg[4];
    if (!rd(mg, 4)) return false;
    const bool v2 = std::memcmp(mg, "CLM2", 4) == 0;
    if (!v2 && std::memcmp(mg, "CLM1", 4) != 0) return false;
    uint32_t nF;
    if (!rd(&nF, 4)) return false;
    M.F = (int)nF;
    std::vector<uint32_t> idx;
    for (uint32_t fi = 0; fi < nF; ++fi) {
        uint32_t nv, ni, hn, hs = 0;
        if (!rd(&nv, 4) || !rd(&ni, 4) || !rd(&hn, 4)) return false;
        if (v2 && !rd(&hs, 4)) return false;
        const size_t v0 = M.pos.size() / 3;
        M.pos.resize((v0 + nv) * 3); M.nrm.resize((v0 + nv) * 3); M.uv.resize((v0 + nv) * 2);
        M.sj.resize((v0 + nv) * 4, 255); M.sw.resize((v0 + nv) * 4, 0.0f);
        idx.resize(ni);
        if (!rd(M.pos.data() + v0 * 3, (size_t)nv * 12) || !rd(M.nrm.data() + v0 * 3, (size_t)nv * 12) ||
            !rd(M.uv.data() + v0 * 2, (size_t)nv * 8) || !rd(idx.data(), (size_t)ni * 4)) return false;
        if (hs) {
            M.skin = true;
            if (!rd(M.sj.data() + v0 * 4, (size_t)nv * 4) || !rd(M.sw.data() + v0 * 4, (size_t)nv * 16)) return false;
        }
        for (uint32_t k = 0; k + 2 < ni; k += 3) {
            if (idx[k] >= nv || idx[k + 1] >= nv || idx[k + 2] >= nv) continue;
            M.tri.push_back((int)(v0 + idx[k])); M.tri.push_back((int)(v0 + idx[k + 1])); M.tri.push_back((int)(v0 + idx[k + 2]));
            M.tface.push_back((int)fi);
        }
    }
    return true;
}

/* CLM -> the CpuMesh the decoder would hand the pool: a static as ladder_pool's one-joint wrap (no inverse bind), a skinned
 * mesh rigged with its joints (qd's 255 slots -> the decoder's padding: joint 0, weight 0). One range per face. */
bool clmToCpu(const ClmMesh& M, CpuMesh& c) {
    const size_t n = M.pos.size() / 3;
    if (n > 65535) return false;
    c = CpuMesh();
    c.isRigged = true;
    c.hasInvBind = M.skin;
    c.rigVerts.resize(n);
    for (size_t i = 0; i < n; ++i) {
        SkinnedPBRVertex& v = c.rigVerts[i];
        std::memset(&v, 0, sizeof v);
        std::memcpy(v.pos, &M.pos[3 * i], 12); std::memcpy(v.normal, &M.nrm[3 * i], 12); std::memcpy(v.texCoord, &M.uv[2 * i], 8);
        v.color[0] = v.color[1] = v.color[2] = v.color[3] = 255;
        if (!M.skin) { v.jointWeights[0] = 1.0f; continue; }
        for (int k = 0; k < 4; ++k) {
            const uint8_t j = M.sj[4 * i + k];
            v.jointIndices[k] = j == 255 ? 0u : (uint32_t)j;
            v.jointWeights[k] = j == 255 ? 0.0f : M.sw[4 * i + k];
        }
    }
    int f = 0;
    size_t t = 0;
    const size_t nt = M.tface.size();
    for (f = 0; f < M.F; ++f) {
        const int32_t start = (int32_t)c.idx.size();
        for (; t < nt && M.tface[t] == f; ++t) for (int k = 0; k < 3; ++k) c.idx.push_back((uint16_t)M.tri[3 * t + k]);
        c.ranges.push_back(MeshBuffersRange_C{ start, (int32_t)c.idx.size() - start });
    }
    return t == nt;
}

std::vector<std::string> split(const std::string& line) {
    std::vector<std::string> v; std::stringstream ss(line); std::string x;
    while (std::getline(ss, x, '\t')) v.push_back(x);
    return v;
}
int gridIndex(const std::string& arm) {
    for (int g = 0; g < kGridLevels; ++g) if (arm == kGridLabel[g]) return g;
    return -1;
}
int bandIndex(double b) {
    for (int i = 0; i < kBands; ++i) if (b == kBandM[i]) return i;
    return -1;
}
double num(const std::string& s) { return std::strtod(s.c_str(), nullptr); }

/* the replay mesh (hyb_replay.cpp's model) */
struct Src { Pix c; bool haveC = false; };
struct RowsIn {
    std::string key;
    std::unique_ptr<MeshRows> m;
    Src src[kBands][kGridLevels];
    Geo geoSrc[kGridLevels];
    bool geoSet[kGridLevels] = {};
};
/* the rows answer the product wrappers' HybCheck: the g_ columns are already the screen */
struct ReplayCheck final : ladder::HybCheck {
    RowsIn* r = nullptr;
    bool screen(const ladder::HybBuild&, MeshRows&) override { return true; }
    bool geo(const ladder::HybBuild&, int level, Geo* out) override { if (!r->geoSet[level]) return false; *out = r->geoSrc[level]; return true; }
    bool confirm(const ladder::HybBuild&, int band, int level, Pix* out) override {
        if (!r->src[band][level].haveC) return false;
        *out = r->src[band][level].c;
        return true;
    }
    uint8_t geoTiers() const override { return 7; }   /* the rows' geo = qd certify's (EXACT): every tier */
};

/* mesh_decode.cpp:4271-4280: the attach's level table */
std::shared_ptr<LadderLevelTab> tabOf(const ladder::View& v) {
    auto tab = std::make_shared<LadderLevelTab>();
    tab->nLevels = (uint8_t)std::min<uint32_t>(v.hdr->nLevels, (uint32_t)ladder::kMaxLevels);
    for (uint32_t L = 0; L < tab->nLevels; ++L) {
        const ladder::LevelRec& R = v.levels[L];
        tab->epsColor[L] = R.epsColor; tab->epsPosed[L] = R.epsPosed;
        tab->prefixV[L] = R.prefixV; tab->indexCount[L] = R.indexCount;
        for (int t = 0; t < 3; ++t) {
            tab->dCert[L][t] = L == 0 ? 0.0f : R.dCert[t];
            tab->dLegal[L][t] = L == 0 ? 0.0f : ladder_dlegal(R.dCert[t], R.epsColor, R.epsPosed);
        }
    }
    return tab;
}
/* the drawn grid level (-1 = HIGH) of a mesh at dEff, tier t, present height H, 60 deg: the attach's chain lanes at that
 * distance (mesh_decode.cpp:4287-4295, distMin - slack = dEff), then mesh_cache.h ladder_pressure_pick */
int drawnGrid(const ladder::View& v, const LadderLevelTab& tab, int t, double dEff, double H) {
    const double vfov = ladder::kCurveVfovRad;
    uint8_t ch[ladder::kMaxLevels]; float dl[ladder::kMaxLevels];
    const int n = ladder_level_chain(tab, t, ch, dl);
    if (n <= 0) return -1;
    const double scale = ladder_cert_scale(H, vfov) * ladder_tier_px_scale(t);
    int m = -1;
    for (int i = 0; i < n; ++i) if ((double)dl[i] * scale <= dEff) m = i;
    if (m < 0) m = 0;
    const uint8_t want[2] = { ch[m], (uint8_t)(m < n - 1 ? ch[n - 1] : 0) };
    LadderCurveSet cs;
    cs.tris[0] = tab.indexCount[0] / 3;
    for (int k = 0; k < 2; ++k) {
        const uint8_t L = want[k];
        cs.level[k] = L;
        cs.tris[1 + k] = L ? tab.indexCount[L] / 3 : 0;
        for (int tt = 0; tt < 3; ++tt)   /* mesh_decode.cpp:3339: the lanes' posed-inclusive certificates */
            cs.dCert[1 + k][tt] = L ? ladder_dlegal(tab.dCert[L][tt], tab.epsColor[L], tab.epsPosed[L]) : std::numeric_limits<float>::infinity();
    }
    const int lane = ladder_pressure_pick(cs, t, dEff, H, vfov, -1);
    const int L = lane ? cs.level[lane - 1] : 0;
    return L ? (int)v.levels[L].stepCount - 1 : -1;
}

}  // namespace

int main(int argc, char** argv) {
    if (argc < 5) { std::fprintf(stderr, "hyb-ladder-selftest <rows.tsv> <ref_picks.tsv> <bindir> <out.tsv>\n"); return 2; }
    /* ---- rows (hyb_replay.cpp's parse) ---- */
    std::ifstream f(argv[1]);
    std::string line;
    if (!std::getline(f, line)) { std::fprintf(stderr, "REFUSE: empty rows\n"); return 2; }
    const std::vector<std::string> head = split(line);
    auto col = [&](const char* nm) { for (size_t i = 0; i < head.size(); ++i) if (head[i] == nm) return (int)i; std::fprintf(stderr, "REFUSE: no column %s\n", nm); std::exit(2); return -1; };
    const int cKey = col("key"), cSrc = col("srcTris"), cArm = col("arm"), cFrac = col("frac"), cTris = col("tris"), cBand = col("band"),
              cPx = col("pxMesh"), cEps = col("epsFine"), cFl = col("flips"), cFb = col("flipBase"), cCr = col("cracks"), cAtl = col("atlasRef");
    const char* pn[7] = { "covH", "covO", "xorPct", "b5_30", "b5_60", "b5_90", "slideP99" };
    int cg[7], cc[7];
    for (int i = 0; i < 7; ++i) { cg[i] = col((std::string("g_") + pn[i]).c_str()); cc[i] = col((std::string("c_") + pn[i]).c_str()); }
    std::vector<std::unique_ptr<RowsIn>> meshes;
    std::map<std::string, RowsIn*> byKey;
    while (std::getline(f, line)) {
        if (line.empty()) continue;
        const std::vector<std::string> v = split(line);
        if (v.size() < head.size()) continue;
        const std::string& arm = v[cArm];
        if (arm.empty() || arm[0] != 'L') continue;
        const int l = gridIndex(arm), b = bandIndex(num(v[cBand]));
        if (l < 0 || b < 0) continue;
        RowsIn*& mi = byKey[v[cKey]];
        if (!mi) {
            meshes.emplace_back(new RowsIn()); mi = meshes.back().get();
            mi->key = v[cKey]; mi->m.reset(new MeshRows());
            mi->m->srcTris = (uint32_t)std::strtoul(v[cSrc].c_str(), nullptr, 10);
        }
        MeshRows& m = *mi->m;
        if (l + 1 > m.nLevels) m.nLevels = l + 1;
        m.frac[l] = num(v[cFrac]);
        m.tris[l] = (uint32_t)std::strtoul(v[cTris].c_str(), nullptr, 10);
        m.pxMesh[b] = num(v[cPx]);
        if (!mi->geoSet[l]) {
            Geo g; g.epsFine = num(v[cEps]); g.flips = std::atoi(v[cFl].c_str()); g.flipBase = std::atoi(v[cFb].c_str()); g.cracks = std::atoi(v[cCr].c_str());
            mi->geoSrc[l] = g; mi->geoSet[l] = true;
        }
        Row& r = m.row[b][l];
        double* gp[7] = { &r.g.covH, &r.g.covO, &r.g.xorPct, &r.g.b5[0], &r.g.b5[1], &r.g.b5[2], &r.g.slideP99 };
        Pix c; double* cp[7] = { &c.covH, &c.covO, &c.xorPct, &c.b5[0], &c.b5[1], &c.b5[2], &c.slideP99 };
        for (int i = 0; i < 7; ++i) { *gp[i] = num(v[cg[i]]); *cp[i] = num(v[cc[i]]); }
        r.have |= HAVE_G;
        r.atlasRef = v[cAtl] == "1" ? 1 : 0;
        mi->src[b][l].c = c; mi->src[b][l].haveC = true;
    }
    /* ---- reference picks: key band tier -> (previewArm, finalArm) ---- */
    std::map<std::string, std::pair<std::string, std::string>> ref;
    {
        std::ifstream rf(argv[2]);
        if (!std::getline(rf, line)) { std::fprintf(stderr, "REFUSE: empty ref\n"); return 2; }
        const std::vector<std::string> rh = split(line);
        auto rc = [&](const char* nm) { for (size_t i = 0; i < rh.size(); ++i) if (rh[i] == nm) return (int)i; std::fprintf(stderr, "REFUSE: ref has no %s\n", nm); std::exit(2); return -1; };
        const int k = rc("key"), b = rc("band"), t = rc("tier"), pa = rc("previewArm"), fa = rc("finalArm");
        while (std::getline(rf, line)) {
            const std::vector<std::string> v = split(line);
            if (v.size() < rh.size()) continue;
            ref[v[k] + "|" + v[b] + "|" + v[t]] = { v[pa], v[fa] };
        }
    }
    static const char* kTierName[kTiers] = { "FAITHFUL", "MEDIUM", "AGGRESSIVE" };
    std::ofstream out(argv[4], std::ios::binary);
    std::ofstream dpk(std::string(argv[4]) + ".picks.tsv", std::ios::binary), ddr(std::string(argv[4]) + ".drawn.tsv", std::ios::binary);
    dpk << "key\ttier\tband\tpresent\tpreviewPick\tfinalPick\tpreviewDrawn\tfinalDrawn\tpreviewSkipped\tpreviewClamped\tfinalClamped\tfinalTrisRows\tfinalTrisBlob\n";
    ddr << "key\ttier\twhich\tband\tH\tat\tdrawn\n";
    long b6NegChecks = 0, b6NegFired = 0, hybDegen = 0, hybNoGeo = 0, trisGap = 0;
    double trisGapSum = 0.0;
    out << "kind\tkey\ttier\tband\tH\twhich\texpect\tgot\n";
    auto lab = [](int g) { return g < 0 ? std::string("HIGH") : std::string(kGridLabel[g]); };
    long meshesRun = 0, noBin = 0, tooBig = 0, prepFail = 0;
    long a6Levels = 0, a6Bad = 0, a6Meshes = 0;
    long b6Picks = 0, b6Bad = 0, b6NoRef = 0;
    long e6Checks = 0, e6Bad = 0, e6Res = 0, e6RawBad = 0, e6Clamp = 0, e6Merge = 0, e6Neg = 0, e6NegChecks = 0, certOnly = 0, viewBad = 0;
    long skipPrev[kTiers] = {}, skipPicks = 0, skipBad = 0, pubPrev[kTiers] = {}, certOnlyT[kTiers] = {};
    double cutLostT[kTiers] = {}, finalCutT[kTiers] = {};
    /* the monotone clamp's price, in the rows' own (qd) triangle counts: the FINAL cut of the raw picks vs the drawn (clamped) */
    double rawCutT[kTiers] = {}, clampCutT[kTiers] = {};
    long clampT[kTiers] = {};
    /* [lane-OP 10-17, Envy ruling A condition 2] SHADOW CENSUS per tier, final blobs: the shadow level from the rows' exact
     * epsFine (what B, an exact shadow threshold in THRESH, would store) vs ruling A's clamp max(epsFine, Xmin), Xmin =
     * kBar[t].tauPx x pxMesh[0] (PoolHybCheck::geo). Tris = what a shadow pass would draw (HIGH when there is no level). */
    long shMeshes[kTiers] = {}, shXmin[kTiers] = {}, shB[kTiers] = {}, shA[kTiers] = {}, shDiff[kTiers] = {}, shCoarser[kTiers] = {};
    double shHigh[kTiers] = {}, shTrisB[kTiers] = {}, shTrisA[kTiers] = {};
    for (auto& mp : meshes) {
        RowsIn& R = *mp;
        ClmMesh M;
        if (!loadClm(std::string(argv[3]) + "/" + R.key + ".bin", M)) { ++noBin; continue; }
        CpuMesh cm;
        if (!clmToCpu(M, cm)) { ++tooBig; continue; }
        ladder::HybBuild hb;
        ladder::BuildInfo bi;
        if (ladder::ladder_hyb_prepare(cm, ladder::LadderParams(), hb, &bi) != ladder::BUILD_OK) { ++prepFail; continue; }
        ++meshesRun;
        /* ---- 6a': the bench path on the same mesh ---- */
        {
            qd_operator::Mesh qm;
            qm.pos = M.pos.data(); qm.nrm = M.nrm.data(); qm.uv = M.uv.data(); qm.sj = M.sj.data(); qm.sw = M.sw.data();
            qm.nWedges = (int)(M.pos.size() / 3); qm.skin = M.skin; qm.tri = M.tri.data(); qm.tface = M.tface.data(); qm.nTris = (int)M.tface.size();
            std::vector<qd_operator::Level> lv;
            qd_operator::build_ladder(qm, ladder::kHybMx, kGridFrac, kGridLevels, lv);
            bool bad = lv.size() != hb.lv.size();
            for (size_t g = 0; g < lv.size() && g < hb.lv.size(); ++g) {
                ++a6Levels;
                const bool same = lv[g].tris == hb.lv[g].tris && lv[g].floor == hb.lv[g].floor && lv[g].target == hb.lv[g].target &&
                                  qd_operator::level_content_hash(lv[g]) == qd_operator::level_content_hash(hb.lv[g]);
                if (!same) { ++a6Bad; bad = true; out << "6a\t" << R.key << "\t-\t-\t-\t" << kGridLabel[g] << "\t" << lv[g].tris << "\t" << hb.lv[g].tris << "\n"; }
            }
            if (bad) ++a6Meshes;
        }
        /* ---- 6b': the replay rows through the product wrappers ---- */
        hb.rows = *R.m;   /* the rows' own pxMesh / tris / g columns decide the picks (6b's inputs) */
        ReplayCheck chk; chk.r = &R;
        for (int t = 0; t < kTiers; ++t) {
            const Margins mg;   /* kMarginDefault */
            BandPick plan[kBands];
            ladder::ladder_hyb_plan(hb, &chk, t, mg, plan);
            ladder::ladder_hyb_walk(hb, &chk, t, mg, plan, false);
            int8_t pv[kBands], fn[kBands];
            for (int b = 0; b < kBands; ++b) {
                pv[b] = plan[b].preview; fn[b] = plan[b].done ? plan[b].final_ : (int8_t)-1;
                if (!plan[b].present) continue;
                char bb[32]; std::snprintf(bb, sizeof bb, "%g", kBandM[b]);
                auto it = ref.find(R.key + "|" + bb + "|" + kTierName[t]);
                if (it == ref.end()) { ++b6NoRef; continue; }
                ++b6Picks;
                if (it->second.first != lab(pv[b]) || it->second.second != lab(fn[b])) {
                    ++b6Bad;
                    out << "6b\t" << R.key << "\t" << kTierName[t] << "\t" << b << "\t-\tpreview/final\t" << it->second.first << "/" << it->second.second
                        << "\t" << lab(pv[b]) << "/" << lab(fn[b]) << "\n";
                }
            }
            /* ---- 6e: assemble preview + final, the runtime selection at every band ---- */
            uint64_t lh[2] = { 0, 0 }, chh[2] = { 0, 0 };
            double drawnTris[2][kBands] = {};
            int drawnLv[2][kBands] = { { -1, -1, -1, -1 }, { -1, -1, -1, -1 } };
            bool skippedPv = false;
            for (int which = 0; which < 2; ++which) {
                const int8_t* pk = which == 0 ? pv : fn;
                ladder::Ladder L;
                ladder::BuildInfo ab;
                if (ladder::ladder_hyb_assemble(hb, ladder::LadderParams(), t, pk, which == 0, L, &ab) != ladder::BUILD_OK) { ++viewBad; continue; }
                e6Clamp += ab.hybClamped;
                hybDegen += ab.hybDegenerate; hybNoGeo += ab.hybNoGeo;
                if (which == 0 && L.hdr.nLevels <= 1) skippedPv = true;
                if (which == 0 && L.hdr.nLevels <= 1) {   /* the pool skips this preview: no blob, the mesh draws HIGH */
                    ++skipPrev[t];
                    for (int b = 0; b < kBands; ++b) if (plan[b].present) ++skipPicks;
                } else if (which == 0) ++pubPrev[t];
                lh[which] = L.hdr.ladderHash; chh[which] = L.hdr.certHash;
                if (which == 1) {   /* SHADOW CENSUS (see the counters): assemble's rule, (float) running max <= shadowEpsM */
                    const double xmin = ladder_hyb::kBar[t].tauPx * hb.rows.pxMesh[0];
                    const double sEps = (double)ladder::LadderParams().shadowEpsM;
                    uint32_t sA = 0;
                    double mon = 0.0;
                    for (uint32_t Lx = 1; Lx < L.hdr.nLevels; ++Lx) {
                        mon = std::max(mon, std::max((double)L.levels[Lx].epsRest, xmin));
                        if ((double)(float)mon <= sEps) sA = Lx;
                    }
                    const uint32_t sB = L.hdr.shadowLevel;
                    auto tri = [&](uint32_t Lx) { return (double)L.levels[Lx].indexCount / 3.0; };
                    ++shMeshes[t]; shHigh[t] += tri(0); shTrisB[t] += tri(sB); shTrisA[t] += tri(sA);
                    if (xmin > sEps) ++shXmin[t];
                    if (sB > 0) ++shB[t];
                    if (sA > 0) ++shA[t];
                    if (sA != sB) ++shDiff[t];
                    if (sA > sB) ++shCoarser[t];
                }
                std::vector<uint8_t> blob = ladder::ladder_pack(L);
                std::vector<uint64_t> al((blob.size() + 7) / 8);   /* ladder_view wants 8-byte alignment */
                std::memcpy(al.data(), blob.data(), blob.size());
                ladder::View v;
                if (!ladder::ladder_view((const uint8_t*)al.data(), blob.size(), v, nullptr)) { ++viewBad; continue; }
                /* the expected drawn level per band = the monotone pick (assemble's rule), with floor merges resolved */
                int Pp[kBands];
                for (int b = kBands - 1; b >= 0; --b) {
                    int g = pk[b];
                    if (g < 0 || kGridFrac[g] >= 1.0) g = -1;
                    Pp[b] = (b == kBands - 1) ? g : std::min(g, Pp[b + 1]);
                }
                std::map<int, int> stored;   /* grid level -> the stored level's grid (a floor merge maps to the finer one) */
                for (int b = 0; b < kBands; ++b) if (Pp[b] >= 0 && !stored.count(Pp[b])) {
                    int s = Pp[b];
                    for (uint32_t Lx = 1; Lx < v.hdr->nLevels; ++Lx) {
                        const int gx = (int)v.levels[Lx].stepCount - 1;
                        if (gx == Pp[b]) { s = gx; break; }
                        if (gx < Pp[b] && hb.lv[(size_t)gx].idx == hb.lv[(size_t)Pp[b]].idx && hb.lv[(size_t)gx].face == hb.lv[(size_t)Pp[b]].face) s = gx;
                    }
                    stored[Pp[b]] = s;
                    if (s != Pp[b]) ++e6Merge;
                }
                auto expect = [&](int b) { return b < 0 || Pp[b] < 0 ? -1 : stored[Pp[b]]; };
                if (which == 1) {
                    const MeshRows& RM = *R.m;
                    auto tt = [&](int g) -> double { return g < 0 || RM.frac[g] >= 1.0 ? (double)RM.srcTris : (double)RM.tris[g]; };
                    for (int b = 0; b < kBands; ++b) {
                        const int raw = (pk[b] < 0 || kGridFrac[pk[b]] >= 1.0) ? -1 : pk[b];
                        rawCutT[t] += (double)RM.srcTris - tt(raw);
                        clampCutT[t] += (double)RM.srcTris - tt(Pp[b]);
                        if (Pp[b] != raw) ++clampT[t];
                    }
                }
                const std::shared_ptr<LadderLevelTab> tab = tabOf(v);
                for (int b = 0; b < kBands; ++b) {
                    const double vb = hb.vBand[b];
                    for (int hi = 0; hi < 2; ++hi) {
                        const double H = hi ? 2160.0 : 1080.0, k = H / 1080.0;
                        const int gIn = drawnGrid(v, *tab, t, vb * k * (1.0 + 1e-5), H), gBelow = drawnGrid(v, *tab, t, vb * k * (1.0 - 1e-5), H);
                        e6Checks += 2;
                        ddr << R.key << '\t' << kTierName[t] << '\t' << (which ? "final" : "preview") << '\t' << b << '\t' << H << "\tin\t" << lab(gIn) << '\n';
                        ddr << R.key << '\t' << kTierName[t] << '\t' << (which ? "final" : "preview") << '\t' << b << '\t' << H << "\tbelow\t" << lab(gBelow) << '\n';
                        if (gIn != expect(b)) { ++e6Bad; out << "6e\t" << R.key << "\t" << kTierName[t] << "\t" << b << "\t" << H << "\t" << (which ? "final" : "preview") << "\t" << lab(expect(b)) << "\t" << lab(gIn) << "\n"; }
                        if (gBelow != expect(b - 1)) { ++e6Bad; out << "6e-\t" << R.key << "\t" << kTierName[t] << "\t" << b << "\t" << H << "\t" << (which ? "final" : "preview") << "\t" << lab(expect(b - 1)) << "\t" << lab(gBelow) << "\n"; }
                        if (hi) {   /* 2160p finer-or-equal than 1080p at the same distance */
                            ++e6Res;
                            const int g1080 = drawnGrid(v, *tab, t, vb * 2.0 * (1.0 + 1e-5), 1080.0);
                            if (gIn > g1080) { ++e6Bad; out << "6e-res\t" << R.key << "\t" << kTierName[t] << "\t" << b << "\t2160\t" << (which ? "final" : "preview") << "\t<=" << lab(g1080) << "\t" << lab(gIn) << "\n"; }
                        }
                    }
                    {   /* tris drawn at 1080p inside the band (the cert-only and cut sums) */
                        const int g = drawnGrid(v, *tab, t, vb * (1.0 + 1e-5), 1080.0);
                        uint32_t tr = v.levels[0].indexCount / 3;
                        for (uint32_t Lx = 1; Lx < v.hdr->nLevels; ++Lx) if ((int)v.levels[Lx].stepCount - 1 == g) tr = v.levels[Lx].indexCount / 3;
                        drawnTris[which][b] = (double)tr;
                        drawnLv[which][b] = g;
                        if (which == 0 && v.hdr->nLevels <= 1) { skipBad += (g != -1 || drawnGrid(v, *tab, t, vb * 2.0 * (1.0 + 1e-5), 2160.0) != -1) ? 1 : 0; }
                        if (which == 1) finalCutT[t] += (double)(v.levels[0].indexCount / 3) - (double)tr;
                    }
                    /* raw: the drawn level at 1080p vs the reference arm */
                    char bb[32]; std::snprintf(bb, sizeof bb, "%g", kBandM[b]);
                    auto it = ref.find(R.key + "|" + bb + "|" + kTierName[t]);
                    if (it != ref.end() && plan[b].present) {
                        const std::string want = which == 0 ? it->second.first : it->second.second;
                        if (lab(drawnGrid(v, *tab, t, vb * (1.0 + 1e-5), 1080.0)) != want) ++e6RawBad;
                    }
                }
                /* NEG: the same levels with dCert not pre-divided (tiers M / A only: F's divisor is 1) */
                if (t >= 1) {
                    auto neg = std::make_shared<LadderLevelTab>(*tab);
                    for (uint32_t Lx = 1; Lx < neg->nLevels; ++Lx)
                        for (int tt = 0; tt < 3; ++tt) {
                            neg->dCert[Lx][tt] = (float)((double)neg->dCert[Lx][tt] / ladder::kHybTierPreDiv[tt]);
                            neg->dLegal[Lx][tt] = ladder_dlegal(neg->dCert[Lx][tt], neg->epsColor[Lx], neg->epsPosed[Lx]);
                        }
                    for (int b = 0; b < kBands; ++b) {
                        ++e6NegChecks;
                        if (drawnGrid(v, *neg, t, hb.vBand[b] * (1.0 + 1e-5), 1080.0) != expect(b) ||
                            drawnGrid(v, *neg, t, hb.vBand[b] * (1.0 - 1e-5), 1080.0) != expect(b - 1)) ++e6Neg;
                    }
                }
            }
            for (int b = 0; b < kBands; ++b) {   /* the per-pick dump */
                const MeshRows& RM = *R.m;
                const int fd = drawnLv[1][b];
                const double rowsT = fd < 0 || RM.frac[fd] >= 1.0 ? (double)RM.srcTris : (double)RM.tris[fd];
                if (rowsT != drawnTris[1][b]) { ++trisGap; trisGapSum += drawnTris[1][b] - rowsT; }
                auto rawOf = [&](int8_t g) { return (g < 0 || kGridFrac[g] >= 1.0) ? -1 : (int)g; };
                dpk << R.key << '\t' << kTierName[t] << '\t' << b << '\t' << (int)plan[b].present << '\t' << lab(rawOf(pv[b])) << '\t' << lab(rawOf(fn[b]))
                    << '\t' << lab(drawnLv[0][b]) << '\t' << lab(fd) << '\t' << (skippedPv ? 1 : 0) << '\t' << (drawnLv[0][b] != rawOf(pv[b]) ? 1 : 0)
                    << '\t' << (fd != rawOf(fn[b]) ? 1 : 0) << '\t' << rowsT << '\t' << drawnTris[1][b] << '\n';
            }
            if (lh[0] && lh[0] == lh[1] && chh[0] != chh[1]) {
                ++certOnly; ++certOnlyT[t];
                for (int b = 0; b < kBands; ++b) cutLostT[t] += drawnTris[0][b] - drawnTris[1][b];
            }
        }
    }
    /* ---- 6b' NEG: every mesh again through the product wrappers at K = 0 in every tier ---- */
    for (auto& mp : meshes) {
        RowsIn& R = *mp;
        ladder::HybBuild hb;
        ClmMesh M; CpuMesh cm;
        if (!loadClm(std::string(argv[3]) + "/" + R.key + ".bin", M) || !clmToCpu(M, cm) ||
            ladder::ladder_hyb_prepare(cm, ladder::LadderParams(), hb, nullptr) != ladder::BUILD_OK) continue;
        hb.rows = *R.m;
        ReplayCheck chk; chk.r = &R;
        Margins k0;
        for (double& k : k0.K) k = 0.0;
        for (int t = 0; t < kTiers; ++t) {
            BandPick plan[kBands];
            ladder::ladder_hyb_plan(hb, &chk, t, k0, plan);
            ladder::ladder_hyb_walk(hb, &chk, t, k0, plan, false);
            for (int b = 0; b < kBands; ++b) {
                if (!plan[b].present) continue;
                char bb[32]; std::snprintf(bb, sizeof bb, "%g", kBandM[b]);
                auto it = ref.find(R.key + "|" + bb + "|" + kTierName[t]);
                if (it == ref.end()) continue;
                ++b6NegChecks;
                if (it->second.first != lab(plan[b].preview) || it->second.second != lab(plan[b].done ? plan[b].final_ : (int8_t)-1)) ++b6NegFired;
            }
        }
    }
    std::printf("HYBSELF meshes=%zu run=%ld noBin=%ld tooBig=%ld prepFail=%ld\n", meshes.size(), meshesRun, noBin, tooBig, prepFail);
    if (meshesRun == 0 || a6Levels == 0) { std::printf("REFUSE: zero meshes run\n"); return 2; }   /* zero input never passes */
    std::printf("6a' levels=%ld mismatch=%ld meshesWithMismatch=%ld %s\n", a6Levels, a6Bad, a6Meshes, a6Bad == 0 ? "PASS" : "FAIL");
    std::printf("6b' picks=%ld mismatch=%ld noRef=%ld %s | NEG k0 checks=%ld differ=%ld %s\n", b6Picks, b6Bad, b6NoRef,
                b6Bad == 0 && b6Picks > 0 ? "PASS" : "FAIL", b6NegChecks, b6NegFired, b6NegFired > 0 ? "NEG-FIRES" : "NEG-SILENT");
    std::printf("assemble: degenerate=%ld noGeo=%ld | final drawn tris: blob != rows (qd) on %ld (mesh, tier, band), sum(blob - rows)=%.0f\n",
                hybDegen, hybNoGeo, trisGap, trisGapSum);
    std::printf("6e checks=%ld mismatch=%ld res2160=%ld assembleOrViewFail=%ld %s | raw-vs-ref mismatch=%ld clamped=%ld floorMerged=%ld"
                " | NEG checks=%ld fired=%ld %s | certOnlyPairs=%ld\n",
                e6Checks, e6Bad, e6Res, viewBad, e6Bad == 0 && viewBad == 0 && e6Checks > 0 ? "PASS" : "FAIL", e6RawBad, e6Clamp, e6Merge,
                e6NegChecks, e6Neg, e6Neg > 0 ? "NEG-FIRES" : "NEG-SILENT", certOnly);
    for (int t = 0; t < kTiers; ++t)
        std::printf("6e-%s previewPublished=%ld previewSkipped=%ld certOnlyPairs=%ld cutLost=%.0f finalCut=%.0f%s\n", kTierName[t],
                    pubPrev[t], skipPrev[t], certOnlyT[t], cutLostT[t], finalCutT[t],
                    t == 1 ? ((pubPrev[1] > 0 && certOnlyT[1] >= 0.01 * pubPrev[1] && cutLostT[1] >= 0.005 * finalCutT[1]) ? " CERTONLY-MATERIAL" : " certonly-not-material") : "");
    std::printf("skipped previews: picks=%ld drawnNotHigh=%ld %s\n", skipPicks, skipBad, skipBad == 0 ? "PASS" : "FAIL");
    for (int t = 0; t < kTiers; ++t)
        std::printf("clamp-%s finalPicksClamped=%ld rawFinalCut=%.0f drawnFinalCut=%.0f kept=%.2f%% (qd tris)\n", kTierName[t], clampT[t],
                    rawCutT[t], clampCutT[t], rawCutT[t] > 0 ? 100.0 * clampCutT[t] / rawCutT[t] : 100.0);
    for (int t = 0; t < kTiers; ++t)
        std::printf("shadow-%s finals=%ld xminOverShadowEps=%ld withShadow exact=%ld clamp=%ld differ=%ld clampCoarser=%ld (must be 0)"
                    " | shadowTris exact=%.0f clamp=%.0f lost=%.0f HIGH=%.0f\n", kTierName[t], shMeshes[t], shXmin[t], shB[t], shA[t],
                    shDiff[t], shCoarser[t], shTrisB[t], shTrisA[t], shTrisA[t] - shTrisB[t], shHigh[t]);
    return (a6Bad == 0 && b6Bad == 0 && e6Bad == 0 && viewBad == 0 && e6Neg > 0 && skipBad == 0 && b6NegFired > 0) ? 0 : 1;
}
