/* hyb_replay.cpp -- (b1) term 6b: replay qd's recorded verdict rows (qd_gpx6 *_rows.tsv) through the ENGINE's ladder_hyb
 * scheduler and print its picks in the reference picks layout (lane-QD's t6_*.md.picks.tsv), so hyb_cmp.py can require
 * preview AND final per (mesh, band, tier) to be identical. No GPU: the rows' g_ columns are the screen, the c_ columns
 * answer Hooks::confirm, the geo columns answer Hooks::geo. [lane-OP 2026-10-17; Envy ruling 77a8a00a term 6b]
 *
 * Build: clang++ -O3 -DNDEBUG -std=gnu++17 -ffp-contract=off -static -I.. hyb_replay.cpp ../ladder_hyb.cpp -o hyb-replay.exe
 * Run:   hyb-replay <rows.tsv> <out.tsv> [k0]      (k0 = margins 0: the NEG / hyb2-at-margin-0 reading)
 * Checks it prints (a consistency guard on the per-level / per-band model of ladder_hyb.h): every level's epsFine / flips /
 * flipBase / cracks equal across its bands, every band's pxMesh equal across its levels, one pose, arms known. */
#include "ladder_hyb.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <map>
#include <memory>
#include <sstream>
#include <string>
#include <vector>

using namespace ladder_hyb;

namespace {

struct Src { Pix c; bool haveC = false; };
struct MeshIn {
    std::string key;
    std::unique_ptr<MeshRows> m;
    Src src[kBands][kGridLevels];
    Geo geoSrc[kGridLevels];
    bool geoSet[kGridLevels] = {};
};

bool hookGeo(void* ctx, int level, Geo* out) {
    MeshIn* mi = (MeshIn*)ctx;
    if (!mi->geoSet[level]) return false;
    *out = mi->geoSrc[level];
    return true;
}
bool hookConfirm(void* ctx, int band, int level, Pix* out) {
    MeshIn* mi = (MeshIn*)ctx;
    if (!mi->src[band][level].haveC) return false;
    *out = mi->src[band][level].c;
    return true;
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

}  // namespace

int main(int argc, char** argv) {
    if (argc < 3) { std::fprintf(stderr, "hyb-replay <rows.tsv> <out.tsv> [k0]\n"); return 2; }
    const bool k0 = argc > 3 && std::strcmp(argv[3], "k0") == 0;
    std::ifstream f(argv[1]);
    std::string line;
    if (!std::getline(f, line)) { std::fprintf(stderr, "REFUSE: empty rows\n"); return 2; }
    std::vector<std::string> head;
    { std::stringstream ss(line); std::string x; while (std::getline(ss, x, '\t')) head.push_back(x); }
    /* exact names first; the rows file has both mx and mX, so lookups are case-sensitive */
    auto col = [&](const char* n) { for (size_t i = 0; i < head.size(); ++i) if (head[i] == n) return (int)i; std::fprintf(stderr, "REFUSE: no column %s\n", n); std::exit(2); return -1; };
    const int cKey = col("key"), cSrc = col("srcTris"), cPose = col("pose"), cArm = col("arm"), cFrac = col("frac"), cTris = col("tris"),
              cBand = col("band"), cPx = col("pxMesh"), cEps = col("epsFine"), cFl = col("flips"), cFb = col("flipBase"), cCr = col("cracks"),
              cAtl = col("atlasRef");
    const char* pn[7] = { "covH", "covO", "xorPct", "b5_30", "b5_60", "b5_90", "slideP99" };
    int cg[7], cc[7];
    for (int i = 0; i < 7; ++i) { cg[i] = col((std::string("g_") + pn[i]).c_str()); cc[i] = col((std::string("c_") + pn[i]).c_str()); }
    std::vector<std::unique_ptr<MeshIn>> meshes;
    std::map<std::string, MeshIn*> byKey;
    std::string pose0;
    long rows = 0, geoBad = 0, pxBad = 0, unknownArm = 0, controls = 0;
    while (std::getline(f, line)) {
        if (line.empty()) continue;
        std::vector<std::string> v; { std::stringstream ss(line); std::string x; while (std::getline(ss, x, '\t')) v.push_back(x); }
        if (v.size() < head.size()) continue;
        ++rows;
        if (pose0.empty()) pose0 = v[cPose];
        if (v[cPose] != pose0) { std::fprintf(stderr, "REFUSE: more than one pose\n"); return 2; }
        const std::string& arm = v[cArm];
        if (arm.empty() || arm[0] != 'L') { ++controls; continue; }   /* POS / NEG / NEGX / NEGT controls: not levels */
        const int l = gridIndex(arm), b = bandIndex(num(v[cBand]));
        if (l < 0 || b < 0) { ++unknownArm; continue; }
        MeshIn*& mi = byKey[v[cKey]];
        if (!mi) {
            meshes.emplace_back(new MeshIn()); mi = meshes.back().get();
            mi->key = v[cKey]; mi->m.reset(new MeshRows());
            mi->m->srcTris = (uint32_t)std::strtoul(v[cSrc].c_str(), nullptr, 10);
            for (int bb = 0; bb < kBands; ++bb) mi->m->pxMesh[bb] = -1.0;
        }
        MeshRows& m = *mi->m;
        if (l + 1 > m.nLevels) m.nLevels = l + 1;
        m.frac[l] = num(v[cFrac]);
        m.tris[l] = (uint32_t)std::strtoul(v[cTris].c_str(), nullptr, 10);
        const double px = num(v[cPx]);
        if (m.pxMesh[b] < 0) m.pxMesh[b] = px; else if (m.pxMesh[b] != px) ++pxBad;
        Geo g; g.epsFine = num(v[cEps]); g.flips = std::atoi(v[cFl].c_str()); g.flipBase = std::atoi(v[cFb].c_str()); g.cracks = std::atoi(v[cCr].c_str());
        if (!mi->geoSet[l]) { mi->geoSrc[l] = g; mi->geoSet[l] = true; }
        else if (std::memcmp(&mi->geoSrc[l].epsFine, &g.epsFine, sizeof(double)) != 0 || mi->geoSrc[l].flips != g.flips ||
                 mi->geoSrc[l].flipBase != g.flipBase || mi->geoSrc[l].cracks != g.cracks) ++geoBad;
        Row& r = m.row[b][l];
        double* gp[7] = { &r.g.covH, &r.g.covO, &r.g.xorPct, &r.g.b5[0], &r.g.b5[1], &r.g.b5[2], &r.g.slideP99 };
        Pix c; double* cp[7] = { &c.covH, &c.covO, &c.xorPct, &c.b5[0], &c.b5[1], &c.b5[2], &c.slideP99 };
        for (int i = 0; i < 7; ++i) { *gp[i] = num(v[cg[i]]); *cp[i] = num(v[cc[i]]); }
        r.have |= HAVE_G;
        r.atlasRef = v[cAtl] == "1" ? 1 : 0;
        mi->src[b][l].c = c; mi->src[b][l].haveC = true;
    }
    std::fprintf(stdout, "REPLAY rows=%ld meshes=%zu controls=%ld unknownArm=%ld geoAcrossBandsDiffer=%ld pxAcrossLevelsDiffer=%ld\n",
                 rows, meshes.size(), controls, unknownArm, geoBad, pxBad);
    if (meshes.empty()) { std::fprintf(stderr, "REFUSE: no level rows\n"); return 2; }   /* zero input never passes (lane-QD R1) */
    Margins mg;
    if (k0) for (double& k : mg.K) k = 0.0;
    std::ofstream out(argv[2], std::ios::binary);
    out << "key\tband\ttier\trouted\tgArm\tpreviewArm\tfinalArm\trej\tchk\tpreviewCut\tfinalCut\n";
    static const char* kTierName[kTiers] = { "FAITHFUL", "MEDIUM", "AGGRESSIVE" };
    long picks = 0;
    for (auto& mp : meshes) {   /* the rows file's mesh order */
        MeshIn& mi = *mp;
        Hooks h; h.ctx = &mi; h.geo = hookGeo; h.confirm = hookConfirm;
        for (int b = 0; b < kBands; ++b) {
            for (int t = 0; t < kTiers; ++t) {
                BandPick p = plan_band(*mi.m, b, t, mg, h);
                if (!p.present) continue;
                walk_band(*mi.m, b, t, mg, p, h, false);
                auto lab = [](int l) { return l < 0 ? std::string("HIGH") : std::string(kGridLabel[l]); };
                auto tt = [&](int l) -> long { return l < 0 || mi.m->frac[l] >= 1.0 ? (long)mi.m->srcTris : (long)mi.m->tris[l]; };
                const std::string gArm = p.routed ? std::string("-") : (p.nWalk ? lab(p.walk[0]) : std::string("-"));
                out << mi.key << '\t' << kBandM[b] << '\t' << kTierName[t] << '\t' << (int)p.routed << '\t' << gArm << '\t'
                    << lab(p.preview) << '\t' << lab(p.final_) << '\t' << (int)p.rej << '\t' << (int)p.chk << '\t'
                    << (long)mi.m->srcTris - tt(p.preview) << '\t' << (long)mi.m->srcTris - tt(p.final_) << '\n';
                ++picks;
            }
        }
    }
    std::fprintf(stdout, "REPLAY picks=%ld k0=%d\n", picks, k0 ? 1 : 0);
    if (picks == 0) { std::fprintf(stderr, "REFUSE: zero picks\n"); return 2; }
    return 0;
}
