/* ladder_pix_f2_census.cpp -- [F2, lane-OP 10-18] the pixel screen's big-triangle work on real content, host only (no GPU).
 * Per mesh, through the pool's own decode + class wrap + HYB prepare (ladder_pool::f2_census_one): the bbox samples the big
 * passes would scan, per (group, arm); the largest FORCED slice part (a group's HIGH + its largest level tile: what no slice can
 * split, and what the routing bound kRouteBigSamples is judged on); the host time of the count. Sets the bound from data.
 * usage: ladder-pix-f2-census --assets <dir of .mesh | list: a path per line, last tab field> --out <rows.tsv> [--threads N] [--max N] */
#include "mesh_decode.h"
#include "ladder_gpu.h"
#include "ladder_pool.h"
#include "ladder_pixgpu.h"
#include "fidelity_skeleton.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <map>
#include <mutex>
#include <set>
#include <string>
#include <thread>
#include <vector>

namespace {
struct RowOut { std::string name, path; uint64_t bytes = 0, prepareUs = 0; int rc = -1; bool rigged = false; uint32_t srcTris = 0; ladder_pixgpu::BigCensus c; };
uint64_t fnv1a64(const uint8_t* p, size_t n) {   /* the pool's asset hash (ladder_pool.cpp fnv: FNV-1a 64) */
    uint64_t h = 1469598103934665603ull;
    for (size_t i = 0; i < n; ++i) { h ^= p[i]; h *= 1099511628211ull; }
    return h;
}
/* --ldr-join: a ladder cache's .ldr files name their asset by FileHeader (assetHash u64 @16, assetLen u32 @24; magic "LDRC" @0,
 * ladder_pool.cpp :77). Find those assets among the --search dirs (recursive; only files of a wanted length are hashed) and
 * write their paths, one per line, to --out-list (lane-M 10-18: no key -> asset map was kept for static_all / rigged300). */
int ldrJoin(const std::string& ldrDir, const std::vector<std::string>& search, const std::string& outList) {
    std::map<uint32_t, std::set<uint64_t>> want;
    size_t nLdr = 0, bad = 0;
    for (const auto& de : std::filesystem::directory_iterator(ldrDir)) {
        if (!de.is_regular_file() || de.path().extension() != ".ldr") continue;
        uint8_t h[64] = {};
        std::ifstream f(de.path(), std::ios::binary);
        if (!f.read((char*)h, 64)) { ++bad; continue; }
        uint32_t magic, len; uint64_t ah;
        std::memcpy(&magic, h, 4); std::memcpy(&ah, h + 16, 8); std::memcpy(&len, h + 24, 4);
        if (magic != 0x4352444Cu) { ++bad; continue; }
        want[len].insert(ah); ++nLdr;
    }
    std::map<std::pair<uint64_t, uint32_t>, std::string> found;
    size_t scanned = 0, hashed = 0; uint64_t hashedB = 0;
    for (const std::string& s : search) {
        std::error_code ec;
        for (auto it = std::filesystem::recursive_directory_iterator(s, std::filesystem::directory_options::skip_permission_denied, ec);
             it != std::filesystem::recursive_directory_iterator(); it.increment(ec)) {
            if (ec) break;
            if (!it->is_regular_file(ec)) continue;
            ++scanned;
            const uint64_t sz = it->file_size(ec);
            if (ec || sz > 0xFFFFFFFFull) continue;
            const auto w = want.find((uint32_t)sz);
            if (w == want.end()) continue;
            std::ifstream f(it->path(), std::ios::binary);
            const std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
            if (a.size() != sz) continue;
            ++hashed; hashedB += sz;
            const uint64_t ah = fnv1a64(a.data(), a.size());
            if (w->second.count(ah)) found.emplace(std::make_pair(ah, (uint32_t)sz), it->path().string());
        }
    }
    FILE* o = std::fopen(outList.c_str(), "wb");
    if (!o) { std::fprintf(stderr, "cannot write %s\n", outList.c_str()); return 2; }
    for (const auto& kv : found) std::fprintf(o, "%s\n", kv.second.c_str());
    std::fclose(o);
    std::printf("[F2-JOIN] ldr=%zu bad=%zu found=%zu missing=%zu scanned=%zu hashed=%zu hashedMB=%.0f out=%s\n", nLdr, bad, found.size(),
                nLdr - found.size(), scanned, hashed, (double)hashedB / 1048576.0, outList.c_str());
    std::fflush(stdout);
    return 0;
}
template <class T> T q(std::vector<T> v, double p) {
    if (v.empty()) return T();
    std::sort(v.begin(), v.end());
    return v[std::min(v.size() - 1, (size_t)(p * (double)(v.size() - 1) + 0.5))];
}
}  // namespace

int main(int argc, char** argv) {
    std::string dir, out, ldrDir, outList, buildCache; std::vector<std::string> search; int threads = 6, dev = -1; size_t maxN = (size_t)-1;
    bool buildTime = false;
    for (int i = 1; i < argc; ++i) {
        if (!std::strcmp(argv[i], "--build-time")) buildTime = true;
        else if (!std::strcmp(argv[i], "--cache") && i + 1 < argc) buildCache = argv[++i];
        else if (!std::strcmp(argv[i], "--dev") && i + 1 < argc) dev = std::atoi(argv[++i]);
        else if (!std::strcmp(argv[i], "--ldr-join") && i + 1 < argc) ldrDir = argv[++i];
        else if (!std::strcmp(argv[i], "--search") && i + 1 < argc) search.push_back(argv[++i]);
        else if (!std::strcmp(argv[i], "--out-list") && i + 1 < argc) outList = argv[++i];
        else if (!std::strcmp(argv[i], "--assets") && i + 1 < argc) dir = argv[++i];
        else if (!std::strcmp(argv[i], "--out") && i + 1 < argc) out = argv[++i];
        else if (!std::strcmp(argv[i], "--threads") && i + 1 < argc) threads = std::max(1, std::atoi(argv[++i]));
        else if (!std::strcmp(argv[i], "--max") && i + 1 < argc) maxN = (size_t)std::atoll(argv[++i]);
    }
    if (!ldrDir.empty() && !outList.empty() && !search.empty()) return ldrJoin(ldrDir, search, outList);
    if (buildTime) {   /* [B3'] the builds write into a FRESH scratch cache (resolved once by the pool, so set before any pool call) */
        if (buildCache.empty() || std::filesystem::exists(buildCache)) { std::fprintf(stderr, "--build-time needs --cache <new dir>\n"); return 2; }
        std::filesystem::create_directories(buildCache);
        _putenv_s("OPENGIRL_LADDER_CACHE_DIR", buildCache.c_str());
    }
    if (dir.empty() || out.empty()) { std::fprintf(stderr, "usage: ladder-pix-f2-census --assets <dir> --out <rows.tsv> [--threads N] [--max N]\n"
                                                           "   or: ladder-pix-f2-census --ldr-join <dir of .ldr> --search <dir>... --out-list <file>\n"); return 2; }
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    std::vector<std::pair<uintmax_t, std::filesystem::path>> files;
    if (std::filesystem::is_directory(dir)) {
        for (const auto& de : std::filesystem::directory_iterator(dir))
            if (de.is_regular_file() && de.path().extension() == ".mesh") files.push_back({ de.file_size(), de.path() });
    } else {   /* a list: one asset per line, its path = the line's last tab-separated field */
        std::ifstream lf(dir);
        std::string line;
        while (std::getline(lf, line)) {
            if (!line.empty() && line.back() == '\r') line.pop_back();
            const size_t t = line.find_last_of('\t');
            const std::filesystem::path p = t == std::string::npos ? line : line.substr(t + 1);
            std::error_code ec;
            if (!p.empty() && std::filesystem::is_regular_file(p, ec)) files.push_back({ std::filesystem::file_size(p, ec), p });
        }
    }
    std::sort(files.begin(), files.end(), [](const auto& a, const auto& b) { return a.first != b.first ? a.first > b.first : a.second < b.second; });
    if (files.size() > maxN) files.resize(maxN);
    std::vector<RowOut> rows(files.size());
    std::atomic<size_t> next{0};
    const auto t0 = std::chrono::steady_clock::now();
    auto work = [&]() {
        for (;;) {
            const size_t i = next.fetch_add(1);
            if (i >= files.size()) return;
            std::ifstream f(files[i].second, std::ios::binary);
            const std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
            RowOut& r = rows[i];
            r.name = files[i].second.filename().string(); r.path = files[i].second.string(); r.bytes = a.size();
            r.rc = ladder_pool::f2_census_one(a.data(), (uint32_t)a.size(), &r.c, &r.srcTris, &r.rigged, &r.prepareUs);
        }
    };
    std::vector<std::thread> ts;
    for (int t = 0; t < threads; ++t) ts.emplace_back(work);
    for (auto& t : ts) t.join();
    const double wall = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();

    FILE* o = std::fopen(out.c_str(), "wb");
    if (!o) { std::fprintf(stderr, "cannot write %s\n", out.c_str()); return 2; }
    std::fprintf(o, "name\tbytes\trc\trigged\tsrcTris\tgroups\ttiles\tforcedBig\ttileBigMax\tbigSum\thostUs\tprepareUs\trouted\tnaiveUs\tnaiveMismatch\tpath\n");
    uint64_t naiveMis = 0, naiveMeshes = 0, naiveUsSum = 0, phEdge = 0, phProj = 0, phLoop = 0;
    std::vector<uint64_t> fb, hu, huRig, huSta; std::vector<double> usPerKTri;
    uint64_t hostSum[2] = {}, prepSum[2] = {};   /* [Envy B3] per class: 0 static, 1 rigged */
    size_t ok = 0, routed = 0, withBig = 0, rcN[5] = {};
    const RowOut* top = nullptr; const RowOut* slow = nullptr;
    std::vector<const RowOut*> byForced;
    for (const RowOut& r : rows) {
        if (r.rc >= 0 && r.rc < 5) ++rcN[r.rc];
        std::fprintf(o, "%s\t%llu\t%d\t%d\t%u\t%llu\t%llu\t%llu\t%llu\t%llu\t%llu\t%llu\t%d\t%llu\t%llu\t%s\n", r.name.c_str(), (unsigned long long)r.bytes, r.rc,
                     r.rigged ? 1 : 0, r.srcTris, (unsigned long long)r.c.groups, (unsigned long long)r.c.tiles,
                     (unsigned long long)r.c.forcedBigMax, (unsigned long long)r.c.tileBigMax, (unsigned long long)r.c.bigSum,
                     (unsigned long long)r.c.hostUs, (unsigned long long)r.prepareUs, r.c.routed ? 1 : 0,
                     (unsigned long long)r.c.naiveUs, (unsigned long long)r.c.naiveMismatch, r.path.c_str());
        if (r.rc != 0) continue;
        naiveMis += r.c.naiveMismatch; if (r.c.naiveMismatch) ++naiveMeshes; naiveUsSum += r.c.naiveUs;
        phEdge += r.c.edgeUs; phProj += r.c.projUs; phLoop += r.c.loopUs;
        ++ok; if (r.c.routed) ++routed; if (r.c.bigSum) ++withBig;
        hostSum[r.rigged ? 1 : 0] += r.c.hostUs; prepSum[r.rigged ? 1 : 0] += r.prepareUs;
        byForced.push_back(&r);
        fb.push_back(r.c.forcedBigMax); hu.push_back(r.c.hostUs); (r.rigged ? huRig : huSta).push_back(r.c.hostUs);
        if (r.srcTris) usPerKTri.push_back((double)r.c.hostUs * 1000.0 / (double)r.srcTris);
        if (!top || r.c.forcedBigMax > top->c.forcedBigMax) top = &r;
        if (!slow || r.c.hostUs > slow->c.hostUs) slow = &r;
    }
    std::fclose(o);
    const uint64_t bound = top ? top->c.bound : 0;
    std::printf("[F2-CENSUS] files=%zu ok=%zu rc2=%zu rc3=%zu rc4=%zu withBig=%zu routed=%zu bound=%llu threads=%d wall=%.0f s\n",
                files.size(), ok, rcN[2], rcN[3], rcN[4], withBig, routed, (unsigned long long)bound, threads, wall);
    std::printf("[F2-CENSUS] forcedBig p50=%llu p99=%llu p999=%llu max=%llu (%s srcTris=%u) headroom=%.1fx\n",
                (unsigned long long)q(fb, 0.5), (unsigned long long)q(fb, 0.99), (unsigned long long)q(fb, 0.999),
                (unsigned long long)(top ? top->c.forcedBigMax : 0), top ? top->name.c_str() : "-", top ? top->srcTris : 0u,
                top && top->c.forcedBigMax ? (double)bound / (double)top->c.forcedBigMax : 0.0);
    std::printf("[F2-CENSUS] hostUs p50=%llu p99=%llu max=%llu (%s srcTris=%u) rigged p50=%llu static p50=%llu usPerKTri p50=%.1f p99=%.1f\n",
                (unsigned long long)q(hu, 0.5), (unsigned long long)q(hu, 0.99), (unsigned long long)(slow ? slow->c.hostUs : 0),
                slow ? slow->name.c_str() : "-", slow ? slow->srcTris : 0u, (unsigned long long)q(huRig, 0.5),
                (unsigned long long)q(huSta, 0.5), q(usPerKTri, 0.5), q(usPerKTri, 0.99));
    std::printf("[F2-CENSUS] NAIVE fast == naive per-view count: mismatchCells=%llu meshes=%llu of %zu %s (naive ms=%.1f vs fast ms=%.1f)\n",
                (unsigned long long)naiveMis, (unsigned long long)naiveMeshes, ok, naiveMis == 0 ? "MATCH" : "MISMATCH",
                (double)naiveUsSum / 1000.0, (double)(hostSum[0] + hostSum[1]) / 1000.0);
    {
        const double tot = (double)(phEdge + phProj + phLoop);
        std::printf("[F2-CENSUS] PHASES fast count: edgeTest ms=%.1f (%.1f%%) projection ms=%.1f (%.1f%%) candidateLoop ms=%.1f (%.1f%%)"
                    " [candidateLoop = min/max/area + per-band bound + exact floor/ceil count]\n",
                    phEdge / 1000.0, tot > 0 ? 100.0 * phEdge / tot : 0.0, phProj / 1000.0, tot > 0 ? 100.0 * phProj / tot : 0.0,
                    phLoop / 1000.0, tot > 0 ? 100.0 * phLoop / tot : 0.0);
    }
    if (!ladder_pool::kRiggedClass && (prepSum[1] || !huRig.empty()))
        std::printf("[F2-CENSUS] NOTE rigged rows price a FUTURE class: kRiggedClass=false (ladder_pool.h), the product builds no rigged mesh today\n");
    for (int k = 0; k < 2; ++k) {   /* Envy B3: Sigma host count <= 1 % of Sigma prepare (thread time), per class */
        const double pct = prepSum[k] ? 100.0 * (double)hostSum[k] / (double)prepSum[k] : 0.0;
        std::printf("[F2-CENSUS] B3 %s hostMs=%.1f prepareMs=%.1f host/prepare=%.3f%% %s\n", k ? "rigged" : "static",
                    (double)hostSum[k] / 1000.0, (double)prepSum[k] / 1000.0, pct, prepSum[k] == 0 ? "(none)" : pct <= 1.0 ? "PASS" : "FAIL");
    }
    if (buildTime) {   /* [B3', addendum before data] count cost <= 1 % of builder wall, same meshes, same run */
        std::string why;
        ladder_gpu::Service* svc = ladder_gpu::create_standalone(nullptr, dev, &why);
        if (!svc) std::printf("[F2-CENSUS] B3' FAIL create_standalone: %s\n", why.c_str());
        else {
            ladder_pool::test_set_pixel_service(svc);   /* the product's screened HYB path */
            std::vector<const RowOut*> todo;
            size_t riggedSkipped = 0;
            for (const RowOut& r : rows) if (r.rc == 0) { if (r.rigged) ++riggedSkipped; else todo.push_back(&r); }
            std::vector<uint64_t> bUs(todo.size(), 0); std::vector<int> bRc(todo.size(), -1);
            double h0 = 0; ladder_pixgpu::routed_big(&h0, nullptr);   /* the census phase's counts are before this */
            std::atomic<size_t> nb{0};
            auto bw = [&]() {
                for (;;) {
                    const size_t i = nb.fetch_add(1);
                    if (i >= todo.size()) return;
                    std::ifstream f(todo[i]->path, std::ios::binary);
                    const std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
                    const auto t0b = std::chrono::steady_clock::now();
                    bRc[i] = ladder_pool::prewarm_one(a.data(), (uint32_t)a.size(), true);
                    bUs[i] = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - t0b).count();
                }
            };
            std::vector<std::thread> bt;
            for (int t = 0; t < threads; ++t) bt.emplace_back(bw);
            for (auto& t : bt) t.join();
            double h1 = 0; ladder_pixgpu::routed_big(&h1, nullptr);
            ladder_pool::test_set_pixel_service(nullptr);
            ladder_gpu::destroy(svc);
            uint64_t wallUs = 0, censusCountUs = 0; size_t okB = 0, over1 = 0; std::vector<double> ratio;
            for (size_t i = 0; i < todo.size(); ++i) {
                if (bRc[i] != 0) continue;
                ++okB; wallUs += bUs[i]; censusCountUs += todo[i]->c.hostUs;
                const double rr = bUs[i] ? 100.0 * (double)todo[i]->c.hostUs / (double)bUs[i] : 0.0;
                ratio.push_back(rr); if (rr > 1.0) ++over1;
            }
            const double countMs = h1 - h0, pct = wallUs ? 100.0 * countMs * 1000.0 / (double)wallUs : 0.0;
            std::printf("[F2-CENSUS] B3' builds=%zu ok=%zu notOk=%zu riggedNotBuilt=%zu (class off) builderWallMs=%.1f countMs=%.1f"
                        " (in-build counter; census-phase count of the same meshes %.1f ms) count/builderWall=%.3f%% %s\n",
                        todo.size(), okB, todo.size() - okB, riggedSkipped, (double)wallUs / 1000.0, countMs,
                        (double)censusCountUs / 1000.0, pct, okB == 0 ? "(none)" : pct <= 1.0 ? "PASS" : "FAIL");
            std::printf("[F2-CENSUS] B3' per-mesh count/build %% p50=%.3f p99=%.3f max=%.3f meshesOver1%%=%zu\n",
                        q(ratio, 0.5), q(ratio, 0.99), ratio.empty() ? 0.0 : *std::max_element(ratio.begin(), ratio.end()), over1);
        }
    }
    std::sort(byForced.begin(), byForced.end(), [](const RowOut* a, const RowOut* b) { return a->c.forcedBigMax > b->c.forcedBigMax; });
    for (size_t k = 0; k < byForced.size() && k < 10; ++k)   /* Envy B2: the route tool's meshes */
        std::printf("[F2-CENSUS] top%zu forcedBig=%llu rigged=%d srcTris=%u prepareMs=%.1f %s\n", k + 1,
                    (unsigned long long)byForced[k]->c.forcedBigMax, byForced[k]->rigged ? 1 : 0, byForced[k]->srcTris,
                    (double)byForced[k]->prepareUs / 1000.0, byForced[k]->path.c_str());
    std::fflush(stdout);
    return 0;
}
