/* qdop_bench.cpp -- (b1) item 1, gate 6a: run the ENGINE's qd_operator over qd's decoded meshes and print one row per
 * (mesh, level) in REF_L1_v3's layout (set grid key mx srcTris k frac target tris floor chash), so qdop_cmp.py can compare
 * tris / floor / chash exactly. [lane-OP 2026-10-17; ref = lanes/lane-QD_FMA_RULING_2026-10-17.md, REF_L1_v3 c74b85c1]
 *
 * Build (the engine's decimator flags, literally): clang++ -O3 -DNDEBUG -std=gnu++17 -ffp-contract=off -I.. qdop_bench.cpp
 *   ../qd_operator.cpp -o qdop-bench.exe
 * Run:   qdop-bench <list> <bindir> <set> <grid> <fracs,comma,list> <out.tsv> <threads>
 *   list = qd's item list (key mx tris per line, '#' comments); bindir/<key>.bin = qd's CLM1 / CLM2 mesh files. */
#include "qd_operator.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <iterator>
#include <mutex>
#include <sstream>
#include <string>
#include <thread>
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

struct Item { std::string key; double mx = 1.0; int tris = 0; };
std::vector<Item> loadList(const std::string& path) {
    std::vector<Item> out; std::ifstream f(path); std::string line;
    while (std::getline(f, line)) {
        if (line.empty() || line[0] == '#') continue;
        std::istringstream ss(line); Item it; ss >> it.key >> it.mx >> it.tris;
        if (!it.key.empty()) out.push_back(it);
    }
    return out;
}

}  // namespace

int main(int argc, char** argv) {
    if (argc < 8) { std::fprintf(stderr, "qdop-bench <list> <bindir> <set> <grid> <fracs> <out.tsv> <threads>\n"); return 2; }
    const std::vector<Item> items = loadList(argv[1]);
    const std::string bindir = argv[2], set = argv[3], grid = argv[4];
    std::vector<double> fracs;
    { std::stringstream ss(argv[5]); std::string x; while (std::getline(ss, x, ',')) fracs.push_back(std::strtod(x.c_str(), nullptr)); }
    const int threads = std::max(1, std::atoi(argv[7]));
    std::ofstream out(argv[6], std::ios::binary);
    out << "set\tgrid\tkey\tmx\tsrcTris\tk\tfrac\ttarget\ttris\tfloor\tchash\n";
    std::mutex mu; std::atomic<int> next{ 0 }; std::atomic<int> fails{ 0 };
    const auto t0 = std::chrono::steady_clock::now();
    auto work = [&]() {
        for (;;) {
            const int i = next++;
            if (i >= (int)items.size()) return;
            const Item& it = items[(size_t)i];
            ClmMesh C;
            if (!loadClm(bindir + "/" + it.key + ".bin", C)) { ++fails; std::lock_guard<std::mutex> lk(mu); out << set << '\t' << grid << '\t' << it.key << "\tLOADFAIL\n"; continue; }
            qd_operator::Mesh m;
            m.pos = C.pos.data(); m.nrm = C.nrm.data(); m.uv = C.uv.data(); m.sj = C.sj.data(); m.sw = C.sw.data();
            m.nWedges = (int)(C.pos.size() / 3); m.skin = C.skin;
            m.tri = C.tri.data(); m.tface = C.tface.data(); m.nTris = (int)C.tface.size();
            std::vector<qd_operator::Level> L;
            qd_operator::build_ladder(m, it.mx, fracs.data(), (int)fracs.size(), L);
            std::ostringstream rows;
            for (size_t k = 0; k < L.size(); ++k) {
                char b[64]; std::snprintf(b, sizeof b, "%016llx", (unsigned long long)qd_operator::level_content_hash(L[k]));
                char fr[32]; std::snprintf(fr, sizeof fr, "%.6g", L[k].frac);
                char mx[32]; std::snprintf(mx, sizeof mx, "%.6g", it.mx);
                rows << set << '\t' << grid << '\t' << it.key << '\t' << mx << '\t' << m.nTris << '\t' << k << '\t' << fr << '\t'
                     << L[k].target << '\t' << L[k].tris << '\t' << (L[k].floor ? 1 : 0) << '\t' << b << '\n';
            }
            std::lock_guard<std::mutex> lk(mu);
            out << rows.str();
        }
    };
    std::vector<std::thread> th;
    for (int k = 0; k < threads; ++k) th.emplace_back(work);
    for (auto& x : th) x.join();
    const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
    std::printf("QDOP-BENCH set=%s grid=%s meshes=%zu levels=%zu loadFail=%d threads=%d wallMs=%.0f\n", set.c_str(), grid.c_str(),
                items.size(), fracs.size(), fails.load(), threads, ms);
    return fails.load() ? 1 : 0;
}
