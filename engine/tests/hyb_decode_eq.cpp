/* hyb_decode_eq.cpp -- (b1) item 5: does the ENGINE's decode give the qd operator the same input as qd's CLM decode?
 * [lane-OP 2026-10-17] 6a / 6a' ran on qd's CLM bins (lane LB's Python decoder); the product runs on decode_asset_to_cpu. Per
 * mesh: the engine decode (LOD_FIRST_AVAILABLE, as ladder_pool; a static wrapped as ladder_pool's one-joint rig) vs the CLM bin,
 * bit for bit on what the operator reads (vertex count, pos, nrm, uv, skin after the product adapter, triangle list), and the
 * operator's output on both (ladder_hyb_prepare on the engine decode vs qd_operator::build_ladder on the CLM mesh at kHybMx:
 * tris / floor / content hash per G24 level). No verdict here: it measures how far 6a's evidence carries to the product input.
 *
 * jodir (optional): lane-QD's av5/jo/<key>.txt (qd_decode.py joint_origins: the translation row of inv(IBM_j), row-major, no
 * BSM): the same from the engine's CpuMesh::invBind, max |diff| per mesh (item 3's posed-confirm input check, lane-QD 10-17).
 *
 * NEG (Envy 10-17: a planted difference the tool must catch): the extra argument `neg` flips the lowest bit of vertex 0's
 * position x (and, rigged, of its first weight) in the ENGINE decode before the compare: every compared mesh must then read
 * input-unequal (NEG fires iff inputBitEqual == 0 with run > 0).
 *
 * Run: hyb-decode-eq <items.tsv: key TAB asset.mesh path> <bindir> <out.tsv> [jodir|-] [neg] */
#include "mesh_ladder.h"
#include "mesh_decode.h"
#include "qd_operator.h"
#include "fidelity_skeleton.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <iterator>
#include <sstream>
#include <string>
#include <vector>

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
void wrapStatic(CpuMesh& m) {   /* ladder_pool.cpp wrapStaticAsOneJointRig, verbatim in effect */
    m.rigVerts.resize(m.staticVerts.size());
    for (size_t i = 0; i < m.staticVerts.size(); ++i) {
        const PBRVertex& s = m.staticVerts[i];
        SkinnedPBRVertex& d = m.rigVerts[i];
        std::memcpy(d.pos, s.pos, sizeof d.pos); std::memcpy(d.normal, s.normal, sizeof d.normal);
        std::memcpy(d.texCoord, s.texCoord, sizeof d.texCoord); std::memcpy(d.tangent, s.tangent, sizeof d.tangent);
        std::memcpy(d.color, s.color, sizeof d.color);
        d.jointIndices[0] = d.jointIndices[1] = d.jointIndices[2] = d.jointIndices[3] = 0;
        d.jointWeights[0] = 1.0f; d.jointWeights[1] = d.jointWeights[2] = d.jointWeights[3] = 0.0f;
    }
    m.staticVerts.clear();
    m.jointNames.assign(1, "mPelvis");
    m.isRigged = true;
}
/* 4x4 inverse (Gauss-Jordan, partial pivoting, double); false = singular */
bool inv4(const double* m, double* r) {
    double a[4][8];
    for (int i = 0; i < 4; ++i) for (int j = 0; j < 8; ++j) a[i][j] = j < 4 ? m[4 * i + j] : (j - 4 == i ? 1.0 : 0.0);
    for (int c = 0; c < 4; ++c) {
        int p = c;
        for (int i = c + 1; i < 4; ++i) if (std::fabs(a[i][c]) > std::fabs(a[p][c])) p = i;
        if (std::fabs(a[p][c]) < 1e-300) return false;
        if (p != c) for (int j = 0; j < 8; ++j) std::swap(a[p][j], a[c][j]);
        const double d = a[c][c];
        for (int j = 0; j < 8; ++j) a[c][j] /= d;
        for (int i = 0; i < 4; ++i) if (i != c) { const double f = a[i][c]; for (int j = 0; j < 8; ++j) a[i][j] -= f * a[c][j]; }
    }
    for (int i = 0; i < 4; ++i) for (int j = 0; j < 4; ++j) r[4 * i + j] = a[i][4 + j];
    return true;
}
double maxAbs(const float* a, const float* b, size_t n, size_t* nDiff) {
    double m = 0.0;
    for (size_t i = 0; i < n; ++i) {
        uint32_t x, y; std::memcpy(&x, &a[i], 4); std::memcpy(&y, &b[i], 4);
        if (x != y) { ++*nDiff; m = std::max(m, (double)std::fabs((double)a[i] - (double)b[i])); }
    }
    return m;
}

}  // namespace

int main(int argc, char** argv) {
    if (argc < 4) { std::fprintf(stderr, "hyb-decode-eq <items.tsv> <bindir> <out.tsv> [jodir]\n"); return 2; }
    const std::string jodir = (argc > 4 && std::strcmp(argv[4], "-") != 0 && std::strcmp(argv[4], "neg") != 0) ? argv[4] : "";
    bool neg = false;
    for (int i = 4; i < argc; ++i) if (std::strcmp(argv[i], "neg") == 0) neg = true;
    {   /* the viewer's skeleton table (app/OpenGirl.hs installs it at startup): without it every rigged decode fails (run2 A5) */
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    long joMeshes = 0, joCountBad = 0;
    double joMax = 0.0;
    std::ifstream li(argv[1]);
    std::ofstream out(argv[3], std::ios::binary);
    out << "key\tclass\tnV_eng\tnV_clm\tnT_eng\tnT_clm\tposDiff\tposMax\tnrmDiff\tnrmMax\tuvDiff\tuvMax\tskinDiff\ttriEq\tlevelsEq\tfirstLevelDiff\tjoN\tjoMax\n";
    std::string line;
    long items = 0, noAsset = 0, decodeFail = 0, noBin = 0, tooBig = 0, inputEq = 0, ladderEq = 0, run = 0;
    while (std::getline(li, line)) {
        if (line.empty() || line[0] == '#') continue;
        std::stringstream ss(line); std::string key, path;
        std::getline(ss, key, '\t'); std::getline(ss, path, '\t');
        while (!path.empty() && (path.back() == '\r' || path.back() == ' ')) path.pop_back();
        ++items;
        std::ifstream af(path, std::ios::binary);
        if (!af) { ++noAsset; continue; }
        std::vector<unsigned char> asset((std::istreambuf_iterator<char>(af)), std::istreambuf_iterator<char>());
        CpuMesh m;
        if (!decode_asset_to_cpu(asset.data(), (unsigned)asset.size(), LOD_FIRST_AVAILABLE, -1, m)) { ++decodeFail; continue; }
        const bool rigged = m.isRigged;
        if (!rigged) wrapStatic(m);
        if (neg && !m.rigVerts.empty()) {   /* the planted difference: one bit */
            uint32_t u; std::memcpy(&u, &m.rigVerts[0].pos[0], 4); u ^= 1u; std::memcpy(&m.rigVerts[0].pos[0], &u, 4);
            if (rigged) { std::memcpy(&u, &m.rigVerts[0].jointWeights[0], 4); u ^= 1u; std::memcpy(&m.rigVerts[0].jointWeights[0], &u, 4); }
        }
        ClmMesh C;
        if (!loadClm(std::string(argv[2]) + "/" + key + ".bin", C)) { ++noBin; continue; }
        ++run;
        const size_t nE = m.rigVerts.size(), nC = C.pos.size() / 3;
        size_t pD = 0, nD = 0, uD = 0, sD = 0;
        double pM = 0, nM = 0, uM = 0;
        bool triEq = false;
        std::vector<int> eTri, eFace;
        for (size_t f = 0; f < m.ranges.size(); ++f)
            for (int32_t k = 0; k + 2 < m.ranges[f].index_count; k += 3) {
                const size_t b = (size_t)m.ranges[f].start_index + k;
                for (int j = 0; j < 3; ++j) eTri.push_back(m.idx[b + j]);
                eFace.push_back((int)f);
            }
        if (nE == nC) {
            std::vector<float> ep(nE * 3), en(nE * 3), eu(nE * 2);
            for (size_t i = 0; i < nE; ++i) {
                std::memcpy(&ep[3 * i], m.rigVerts[i].pos, 12); std::memcpy(&en[3 * i], m.rigVerts[i].normal, 12); std::memcpy(&eu[2 * i], m.rigVerts[i].texCoord, 8);
                if (C.skin) {   /* the product adapter's mapping (mesh_ladder.cpp ladder_hyb_prepare) */
                    for (int k = 0; k < 4; ++k) {
                        const float w = m.rigVerts[i].jointWeights[k];
                        const uint8_t j = w > 0.0f ? (uint8_t)std::min<uint32_t>(m.rigVerts[i].jointIndices[k], 255u) : 255;
                        const float cw = w > 0.0f ? w : 0.0f;
                        uint32_t a, bb; std::memcpy(&a, &cw, 4); std::memcpy(&bb, &C.sw[4 * i + k], 4);
                        if (j != C.sj[4 * i + k] || a != bb) ++sD;
                    }
                }
            }
            pM = maxAbs(ep.data(), C.pos.data(), nE * 3, &pD);
            nM = maxAbs(en.data(), C.nrm.data(), nE * 3, &nD);
            uM = maxAbs(eu.data(), C.uv.data(), nE * 2, &uD);
            triEq = eTri == C.tri && eFace == C.tface;
        }
        const bool inEq = nE == nC && pD == 0 && nD == 0 && uD == 0 && sD == 0 && triEq && rigged == C.skin;
        inputEq += inEq ? 1 : 0;
        /* the operator on both inputs */
        int firstDiff = -1;
        bool levelsEq = false;
        ladder::HybBuild hb;
        if (ladder::ladder_hyb_prepare(m, ladder::LadderParams(), hb, nullptr) != ladder::BUILD_OK) ++tooBig;
        else {
            qd_operator::Mesh qm;
            qm.pos = C.pos.data(); qm.nrm = C.nrm.data(); qm.uv = C.uv.data(); qm.sj = C.sj.data(); qm.sw = C.sw.data();
            qm.nWedges = (int)nC; qm.skin = C.skin; qm.tri = C.tri.data(); qm.tface = C.tface.data(); qm.nTris = (int)C.tface.size();
            std::vector<qd_operator::Level> lv;
            qd_operator::build_ladder(qm, ladder::kHybMx, ladder_hyb::kGridFrac, ladder_hyb::kGridLevels, lv);
            levelsEq = lv.size() == hb.lv.size();
            for (size_t g = 0; g < lv.size() && g < hb.lv.size(); ++g)
                if (lv[g].tris != hb.lv[g].tris || lv[g].floor != hb.lv[g].floor ||
                    qd_operator::level_content_hash(lv[g]) != qd_operator::level_content_hash(hb.lv[g])) { levelsEq = false; firstDiff = (int)g; break; }
            ladderEq += levelsEq ? 1 : 0;
        }
        /* item 3's joint pivots: inv(invBind_j) translation row vs qd's jo file */
        long joN = -1; double joM = -1.0;
        if (!jodir.empty() && rigged && m.hasInvBind) {
            std::ifstream jf(jodir + "/" + key + ".txt");
            std::vector<double> jo; double x;
            while (jf >> x) jo.push_back(x);
            const size_t nj = m.invBind.size() / 16;
            joN = (long)nj; joM = 0.0;
            if (jo.size() != nj * 3) ++joCountBad;
            for (size_t j = 0; j < nj && 3 * j + 2 < jo.size(); ++j) {
                double M[16], B[16];
                for (int k = 0; k < 16; ++k) M[k] = m.invBind[16 * j + k];
                double t[3] = { 0, 0, 0 };
                if (inv4(M, B)) { t[0] = B[12]; t[1] = B[13]; t[2] = B[14]; }
                for (int k = 0; k < 3; ++k) joM = std::max(joM, std::fabs(t[k] - jo[3 * j + k]));
            }
            ++joMeshes; joMax = std::max(joMax, joM);
        }
        out << key << '\t' << (rigged ? "rigged" : "static") << '\t' << nE << '\t' << nC << '\t' << eFace.size() << '\t' << C.tface.size() << '\t'
            << pD << '\t' << pM << '\t' << nD << '\t' << nM << '\t' << uD << '\t' << uM << '\t' << sD << '\t' << (triEq ? 1 : 0) << '\t'
            << (levelsEq ? 1 : 0) << '\t' << firstDiff << '\t' << joN << '\t' << joM << '\n';
    }
    std::printf("DECODE-EQ items=%ld run=%ld noAsset=%ld decodeFail=%ld noBin=%ld refused=%ld inputBitEqual=%ld ladderEqual=%ld\n",
                items, run, noAsset, decodeFail, noBin, tooBig, inputEq, ladderEq);
    if (!jodir.empty()) std::printf("JO meshes=%ld countMismatch=%ld maxAbs=%.3g (m)\n", joMeshes, joCountBad, joMax);
    if (run == 0) { std::printf("REFUSE: zero meshes compared\n"); return 2; }   /* zero input never passes */
    if (neg) { std::printf("NEG %s (planted 1-bit difference: inputBitEqual must be 0)\n", inputEq == 0 ? "FIRES" : "SILENT"); return inputEq == 0 ? 0 : 1; }
    return 0;
}
