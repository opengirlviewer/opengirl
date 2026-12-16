/* hyb_engine_bins.cpp -- (b1) item 5: the reference CLM bins FROM THE ENGINE DECODER (Envy ruling 6bed943e, 10-17).
 * [lane-OP 2026-10-17] Every exact desk gate so far ran on qd's CLM decode (the Python decoder); the product decimates what
 * decode_asset_to_cpu gives it, and a 1-2 ulp position difference moves the ladder (hyb-decode-eq run2: S3b ladders equal on
 * 52/140). So the bins are now written from the product's own operator input: per mesh, decode_asset_to_cpu
 * (LOD_FIRST_AVAILABLE, the skeleton table installed as the viewer does), the pool's class wrap (a static becomes the one-joint
 * rig), then ladder_hyb_prepare; the bin holds hb.pos / nrm / uv / sj / sw / tri / tface, i.e. exactly what qd_operator reads in
 * the product. A mesh the product builds no ladder for (prepare refuses, e.g. > 65,535 vertices) gets no bin. This TU links
 * sl-engine-lib, the static library the engine DLL is linked from: the same mesh_decode.cpp object, the same flags.
 *
 * Checks (all bit for bit):
 *   EXACT  the decode at the LOD that LOD_FIRST_AVAILABLE chose, asked for with LOD_EXACT_LEVEL, equals the FIRST_AVAILABLE
 *          decode (what the DLL check below compares is the production decode).
 *   DLL    --dll <sl-engine-dll.dll>: the SHIPPED binary's exported lod_decode_to_cpu at that level (its own skeleton table
 *          installed through its exported mesh_decode_set_skeleton) equals this exe's decode: vertices, indices, ranges, joint
 *          names, inverse binds. The machine code the viewer runs vs the code that wrote the bins. Needs >= 5 meshes compared.
 *   RT     the written bin, read back with qd's loader (qd.cpp loadMesh, as hyb-decode-eq / qdop-bench), equals the operator
 *          input it was written from.
 *   LAD    qd_operator::build_ladder on the read-back bin (kHybMx) equals the product's levels (tris, floor, content hash).
 *   NEG    --neg: one bit of vertex 0's position flipped in a copy of the decode (vs the DLL) and in the read-back (vs the
 *          operator input): every mesh must then read unequal on both. No bins are written in this mode.
 *
 * Bin = CLM1 (no skin: statics, and a rigged mesh without inverse binds, which the product feeds unskinned) or CLM2 (hs = 1 on
 * every face). Per face: the face's triangles as the product lists them; its vertex block runs from the face's lowest vertex
 * to the next face's (the decoder concatenates the faces; a mesh where that does not hold is refused, `nopart`). hn = 1
 * (CpuMesh keeps no per-face normal flag; every reader ignores it). Rigged normals are the decoder's (not BSM-transformed:
 * the product feeds them so). Rigged meshes also get jo/<key>.txt (the translation row of inv(invBind_j), zeros when
 * singular, one joint per line) and jn/<key>.txt (the raw joint names), as qd_decode's av5\jo / jn.
 *
 * Run: hyb-engine-bins <items.tsv: key TAB asset.mesh> <outdir> [--dll <path>] [--neg]
 *      writes <outdir>/hi/<key>.bin, <outdir>/jo, <outdir>/jn, <outdir>/manifest.tsv. Exit 0 = every check equal (or, --neg,
 *      both NEGs fire); 1 = a check differs; 2 = REFUSE (no bin written, or --dll with < 5 meshes compared). */
#include "mesh_ladder.h"
#include "mesh_decode.h"
#include "qd_operator.h"
#include "fidelity_skeleton.h"

#include <windows.h>

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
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
bool loadClm(const std::vector<char>& buf, ClmMesh& M) {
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
    return o == buf.size();
}
void wrapStatic(CpuMesh& m) {   /* ladder_pool.cpp wrapStaticAsOneJointRig (anonymous namespace there), verbatim in effect */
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
template <class T> bool vecEq(const std::vector<T>& a, const std::vector<T>& b) {
    return a.size() == b.size() && (a.empty() || std::memcmp(a.data(), b.data(), a.size() * sizeof(T)) == 0);
}
/* bit-equal CpuMesh (rigGpu excluded: a packing of rigVerts the async decode may add); "" = equal, else the first field */
std::string cpuDiff(const CpuMesh& a, const CpuMesh& b) {
    if (a.isRigged != b.isRigged) return "isRigged";
    if (!vecEq(a.rigVerts, b.rigVerts)) return "rigVerts";
    if (!vecEq(a.staticVerts, b.staticVerts)) return "staticVerts";
    if (!vecEq(a.idx, b.idx)) return "idx";
    if (!vecEq(a.ranges, b.ranges)) return "ranges";
    if (a.jointNames != b.jointNames) return "jointNames";
    if (a.hasInvBind != b.hasInvBind || !vecEq(a.invBind, b.invBind)) return "invBind";
    if (a.hasAlt != b.hasAlt || !vecEq(a.altInvBind, b.altInvBind)) return "altInvBind";
    return "";
}
void flipPos0(CpuMesh& m) {
    float* p = !m.rigVerts.empty() ? &m.rigVerts[0].pos[0] : (!m.staticVerts.empty() ? &m.staticVerts[0].pos[0] : nullptr);
    if (!p) return;
    uint32_t u; std::memcpy(&u, p, 4); u ^= 1u; std::memcpy(p, &u, 4);
}
uint64_t fnv64(const char* d, size_t n) {
    uint64_t h = 1469598103934665603ull;
    for (size_t i = 0; i < n; ++i) { h ^= (uint8_t)d[i]; h *= 1099511628211ull; }
    return h;
}
template <class T> void put(std::vector<char>& b, const T* p, size_t n) {
    const char* c = reinterpret_cast<const char*>(p);
    b.insert(b.end(), c, c + n * sizeof(T));
}

typedef void* (*PfnLodDecode)(const unsigned char*, uint32_t, int32_t, int32_t*);
typedef void (*PfnSetSkel)(const char* const*, unsigned int);

}  // namespace

int main(int argc, char** argv) {
    if (argc < 3) { std::fprintf(stderr, "hyb-engine-bins <items.tsv> <outdir> [--dll <sl-engine-dll.dll>] [--neg]\n"); return 2; }
    std::string dllPath;
    bool neg = false;
    for (int i = 3; i < argc; ++i) {
        if (std::strcmp(argv[i], "--neg") == 0) neg = true;
        else if (std::strcmp(argv[i], "--dll") == 0 && i + 1 < argc) dllPath = argv[++i];
        else { std::fprintf(stderr, "unknown argument %s\n", argv[i]); return 2; }
    }
    std::vector<const char*> names;
    for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
    mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());   /* the viewer installs the same table at startup */

    PfnLodDecode dllDecode = nullptr;
    if (!dllPath.empty()) {
        HMODULE h = LoadLibraryExA(dllPath.c_str(), nullptr, LOAD_WITH_ALTERED_SEARCH_PATH);
        if (!h) { std::printf("REFUSE: LoadLibrary %s failed (error %lu)\n", dllPath.c_str(), (unsigned long)GetLastError()); return 2; }
        PfnSetSkel dllSkel = reinterpret_cast<PfnSetSkel>(reinterpret_cast<void*>(GetProcAddress(h, "mesh_decode_set_skeleton")));
        dllDecode = reinterpret_cast<PfnLodDecode>(reinterpret_cast<void*>(GetProcAddress(h, "lod_decode_to_cpu")));
        if (!dllSkel || !dllDecode) { std::printf("REFUSE: %s lacks mesh_decode_set_skeleton / lod_decode_to_cpu\n", dllPath.c_str()); return 2; }
        dllSkel(names.data(), (unsigned)names.size());
    }
    const std::filesystem::path out(argv[2]);
    std::error_code ec;
    if (!neg) { std::filesystem::create_directories(out / "hi", ec); std::filesystem::create_directories(out / "jo", ec); std::filesystem::create_directories(out / "jn", ec); }
    else std::filesystem::create_directories(out, ec);
    std::ofstream man(out / (neg ? "manifest_neg.tsv" : "manifest.tsv"), std::ios::binary);
    man << "key\tclass\tlod\tnV\tnTri\tnFace\tskin\tstatus\texact\tdll\tdllDiff\trt\tlad\tbinFnv64\n";

    std::ifstream li(argv[1]);
    std::string line;
    long items = 0, noAsset = 0, decodeFail = 0, exactBad = 0, prepRefused = 0, noPart = 0, written = 0, fallback = 0;
    long dllRun = 0, dllEq = 0, dllNone = 0, rtRun = 0, rtEq = 0, ladRun = 0, ladEq = 0, joWritten = 0;
    while (std::getline(li, line)) {
        if (line.empty() || line[0] == '#') continue;
        std::stringstream ss(line); std::string key, path;
        std::getline(ss, key, '\t'); std::getline(ss, path, '\t');
        while (!key.empty() && (key.back() == '\r' || key.back() == ' ')) key.pop_back();
        while (!path.empty() && (path.back() == '\r' || path.back() == ' ')) path.pop_back();
        ++items;
        auto row = [&](const char* cls, int lod, size_t nV, size_t nT, size_t nF, int skin, const std::string& st, int ex, int dl,
                       const std::string& dd, int rt, int lad, uint64_t fh) {
            char hx[24]; std::snprintf(hx, sizeof hx, "%016llx", (unsigned long long)fh);
            man << key << '\t' << cls << '\t' << lod << '\t' << nV << '\t' << nT << '\t' << nF << '\t' << skin << '\t' << st << '\t'
                << ex << '\t' << dl << '\t' << (dd.empty() ? "-" : dd) << '\t' << rt << '\t' << lad << '\t' << (fh ? hx : "-") << '\n';
        };
        std::ifstream af(path, std::ios::binary);
        if (path.empty() || !af) { ++noAsset; row("-", -1, 0, 0, 0, 0, "noAsset", -1, -1, "", -1, -1, 0); continue; }
        std::vector<unsigned char> asset((std::istreambuf_iterator<char>(af)), std::istreambuf_iterator<char>());
        CpuMesh m;
        if (!decode_asset_to_cpu(asset.data(), (unsigned)asset.size(), LOD_FIRST_AVAILABLE, -1, m)) {
            ++decodeFail; row("-", -1, 0, 0, 0, 0, "decodeFail", -1, -1, "", -1, -1, 0); continue;
        }
        const bool rigged = m.isRigged;
        const char* cls = rigged ? "rigged" : "static";
        /* the level FIRST_AVAILABLE took = the first EXACT level that decodes; it must equal the FIRST_AVAILABLE decode */
        int lod = -1;
        CpuMesh ex;
        for (int L = 0; L < 4 && lod < 0; ++L) { ex = CpuMesh{}; if (decode_asset_to_cpu(asset.data(), (unsigned)asset.size(), LOD_EXACT_LEVEL, L, ex)) lod = L; }
        const bool exactOk = lod >= 0 && cpuDiff(ex, m).empty();
        if (!exactOk) ++exactBad;
        if (lod > 0) ++fallback;
        /* DLL: the shipped binary's decode at that level */
        int dl = -1; std::string dd;
        if (dllDecode && lod >= 0) {
            int32_t st = -1;
            void* p = dllDecode(asset.data(), (uint32_t)asset.size(), lod, &st);
            ++dllRun;
            if (!p || st != 0) { dl = 0; dd = "dllFail:" + std::to_string(st); ++dllNone; }
            else {
                const CpuMesh& d = *static_cast<const CpuMesh*>(p);   /* engine-owned; this process ends soon, never freed here */
                CpuMesh mine = m;
                if (neg) flipPos0(mine);
                dd = cpuDiff(d, mine);
                dl = dd.empty() ? 1 : 0;
                dllEq += dl;
            }
        }
        /* the pool's class wrap, then the product's operator input */
        if (!rigged) wrapStatic(m);
        ladder::HybBuild hb;
        const int32_t pst = ladder::ladder_hyb_prepare(m, ladder::LadderParams(), hb, nullptr);
        const size_t nV = m.rigVerts.size();
        if (pst != ladder::BUILD_OK) {
            ++prepRefused;
            row(cls, lod, nV, 0, m.ranges.size(), 0, "prepRefused:" + std::to_string(pst), exactOk ? 1 : 0, dl, dd, -1, -1, 0);
            continue;
        }
        const size_t nT = hb.tfaceI.size(), F = hb.nFaces;
        /* per-face triangle runs and vertex blocks */
        std::vector<size_t> t0(F + 1, 0);
        for (size_t t = 0; t < nT; ++t) ++t0[(size_t)hb.tfaceI[t] + 1];
        for (size_t f = 0; f < F; ++f) t0[f + 1] += t0[f];
        std::vector<int64_t> lo(F, -1), hi(F, -1);
        for (size_t f = 0; f < F; ++f)
            for (size_t t = t0[f]; t < t0[f + 1]; ++t)
                for (int j = 0; j < 3; ++j) {
                    const int64_t v = hb.tri[3 * t + j];
                    if (lo[f] < 0 || v < lo[f]) lo[f] = v;
                    if (v > hi[f]) hi[f] = v;
                }
        std::vector<int64_t> cut(F + 1, (int64_t)nV);
        for (size_t f = F; f-- > 1;) cut[f] = lo[f] >= 0 ? lo[f] : cut[f + 1];
        if (F) cut[0] = 0;
        bool partOk = true;
        for (size_t f = 0; f < F && partOk; ++f) {
            if (cut[f] > cut[f + 1]) partOk = false;
            if (lo[f] >= 0 && (lo[f] < cut[f] || hi[f] >= cut[f + 1])) partOk = false;
        }
        bool triOrdered = true;   /* the face runs are in face order (the product pushes them so) */
        for (size_t t = 1; t < nT; ++t) if (hb.tfaceI[t] < hb.tfaceI[t - 1]) triOrdered = false;
        if (!partOk || !triOrdered || F == 0) {
            ++noPart; row(cls, lod, nV, nT, F, hb.skin ? 1 : 0, "nopart", exactOk ? 1 : 0, dl, dd, -1, -1, 0); continue;
        }
        /* the bin */
        std::vector<char> bin;
        bin.insert(bin.end(), hb.skin ? "CLM2" : "CLM1", (hb.skin ? "CLM2" : "CLM1") + 4);
        const uint32_t nF32 = (uint32_t)F;
        put(bin, &nF32, 1);
        std::vector<uint32_t> fidx;
        for (size_t f = 0; f < F; ++f) {
            const uint32_t v0 = (uint32_t)cut[f], nv = (uint32_t)(cut[f + 1] - cut[f]);
            fidx.clear();
            for (size_t t = t0[f]; t < t0[f + 1]; ++t) for (int j = 0; j < 3; ++j) fidx.push_back((uint32_t)hb.tri[3 * t + j] - v0);
            const uint32_t ni = (uint32_t)fidx.size(), hn = 1, hs = 1;
            put(bin, &nv, 1); put(bin, &ni, 1); put(bin, &hn, 1);
            if (hb.skin) put(bin, &hs, 1);
            put(bin, hb.pos.data() + 3 * (size_t)v0, 3 * (size_t)nv);
            put(bin, hb.nrm.data() + 3 * (size_t)v0, 3 * (size_t)nv);
            put(bin, hb.uv.data() + 2 * (size_t)v0, 2 * (size_t)nv);
            put(bin, fidx.data(), fidx.size());
            if (hb.skin) { put(bin, hb.sj.data() + 4 * (size_t)v0, 4 * (size_t)nv); put(bin, hb.sw.data() + 4 * (size_t)v0, 4 * (size_t)nv); }
        }
        const uint64_t fh = fnv64(bin.data(), bin.size());
        if (!neg) {
            std::ofstream bf(out / "hi" / (key + ".bin"), std::ios::binary);
            bf.write(bin.data(), (std::streamsize)bin.size());
            if (!bf) { std::printf("REFUSE: cannot write %s.bin\n", key.c_str()); return 2; }
            ++written;
        }
        /* RT: qd's loader on the bytes == the operator input */
        ClmMesh C;
        ++rtRun;
        bool rt = loadClm(bin, C);
        if (rt && neg && !C.pos.empty()) { uint32_t u; std::memcpy(&u, &C.pos[0], 4); u ^= 1u; std::memcpy(&C.pos[0], &u, 4); }
        rt = rt && C.skin == hb.skin && C.pos.size() == (size_t)nV * 3 && vecEq(C.pos, hb.pos) && vecEq(C.nrm, hb.nrm) && vecEq(C.uv, hb.uv) &&
             (!hb.skin || (vecEq(C.sj, hb.sj) && vecEq(C.sw, hb.sw))) && vecEq(C.tface, hb.tfaceI) &&
             C.tri.size() == hb.tri.size() && std::equal(C.tri.begin(), C.tri.end(), hb.tri.begin());
        rtEq += rt ? 1 : 0;
        /* LAD: the operator on the read-back bin == the product's levels */
        int lad = -1;
        if (!neg) {
            qd_operator::Mesh qm;
            qm.pos = C.pos.data(); qm.nrm = C.nrm.data(); qm.uv = C.uv.data();
            qm.sj = C.skin ? C.sj.data() : nullptr; qm.sw = C.skin ? C.sw.data() : nullptr;
            qm.nWedges = (int)(C.pos.size() / 3); qm.skin = C.skin; qm.tri = C.tri.data(); qm.tface = C.tface.data(); qm.nTris = (int)C.tface.size();
            std::vector<qd_operator::Level> lv;
            qd_operator::build_ladder(qm, hb.mx, ladder_hyb::kGridFrac, ladder_hyb::kGridLevels, lv);
            bool eq = lv.size() == hb.lv.size();
            for (size_t g = 0; eq && g < lv.size(); ++g)
                eq = lv[g].tris == hb.lv[g].tris && lv[g].floor == hb.lv[g].floor &&
                     qd_operator::level_content_hash(lv[g]) == qd_operator::level_content_hash(hb.lv[g]);
            lad = eq ? 1 : 0;
            ++ladRun; ladEq += lad;
        }
        /* item 3's joint pivots + names, from the engine's inverse binds (as qd_decode's av5\jo / jn) */
        if (!neg && hb.skin && m.hasInvBind) {
            std::ofstream jo(out / "jo" / (key + ".txt"), std::ios::binary), jn(out / "jn" / (key + ".txt"), std::ios::binary);
            std::vector<double> t;   /* the product's own rule (ladder_pool's confirm calls the same function) */
            ladder::hyb_joint_pivots(m.invBind, t);
            char b[128];
            for (size_t j = 0; 3 * j + 2 < t.size(); ++j) {
                std::snprintf(b, sizeof b, "%.17g %.17g %.17g\n", t[3 * j], t[3 * j + 1], t[3 * j + 2]);
                jo << b;
            }
            for (const std::string& s : m.jointNames) jn << s << '\n';
            ++joWritten;
        }
        row(cls, lod, nV, nT, F, hb.skin ? 1 : 0, "OK", exactOk ? 1 : 0, dl, dd, rt ? 1 : 0, lad, fh);
    }
    std::printf("ENGINE-BINS items=%ld noAsset=%ld decodeFail=%ld exactMismatch=%ld lodFallback=%ld prepRefused=%ld nopart=%ld written=%ld jo=%ld\n",
                items, noAsset, decodeFail, exactBad, fallback, prepRefused, noPart, written, joWritten);
    std::printf("RT run=%ld equal=%ld   LAD run=%ld equal=%ld\n", rtRun, rtEq, ladRun, ladEq);
    if (dllDecode) std::printf("DLL-GATE dll=%s compared=%ld bitEqual=%ld dllFail=%ld\n", dllPath.c_str(), dllRun, dllEq, dllNone);
    if (neg) {
        const bool dllFires = !dllDecode || (dllRun - dllNone > 0 && dllEq == 0);
        const bool rtFires = rtRun > 0 && rtEq == 0;
        std::printf("NEG dll=%s rt=%s (planted 1-bit differences: every compare must read unequal)\n",
                    dllDecode ? (dllFires ? "FIRES" : "SILENT") : "n/a", rtFires ? "FIRES" : "SILENT");
        if (rtRun == 0 || (dllDecode && dllRun - dllNone == 0)) { std::printf("REFUSE: zero meshes compared\n"); return 2; }
        /* [ON1 A6] the DLL side must fire on the WHOLE cohort: a dllFail is not a planted difference that read unequal, and a
         * mesh compared on one side only (prepRefused / nopart after the DLL decode) is not a mesh the NEG covered. */
        if (dllDecode && (dllNone != 0 || dllRun != rtRun || dllRun < 5)) {
            std::printf("REFUSE: the DLL NEG needs dllFail 0, dll compared == rt compared, >= 5 (dll=%ld dllFail=%ld rt=%ld)\n",
                        dllRun, dllNone, rtRun);
            return 2;
        }
        return dllFires && rtFires ? 0 : 1;
    }
    if (written == 0) { std::printf("REFUSE: zero bins written\n"); return 2; }
    if (dllDecode && dllRun - dllNone < 5) { std::printf("REFUSE: the DLL gate needs >= 5 meshes compared\n"); return 2; }
    const bool pass = exactBad == 0 && rtEq == rtRun && ladEq == ladRun && (!dllDecode || (dllNone == 0 && dllEq == dllRun));
    std::printf("ENGINE-BINS %s\n", pass ? "PASS" : "FAIL");
    return pass ? 0 : 1;
}
