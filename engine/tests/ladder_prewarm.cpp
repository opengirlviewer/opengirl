/* ladder_prewarm.cpp -- PRE-WARM the ladder + cost-curve cache for a capture's meshes, offline (coordinator 09-23 item 4).
 * The in-session pool builds only in background slack (a foreground CPU pool costs frame time, R1 memo s12-14), so a
 * session starts warm only if its ladders were built beforehand. Entries are content-addressed (asset bytes + builder
 * params + format + operator version): the same build on any machine produces the same keys, so a cache built here can
 * be copied into another kit's cache\ladders.
 * usage: ladder-prewarm --assets <dir of .mesh> --cache <dir> [--threads N] [--max N] [--force]
 * Order: largest asset first (bytes ~ resident bytes), so a partial run covers the most memory. */
#include "mesh_decode.h"
#include "ladder_pool.h"
#include "fidelity_skeleton.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

int main(int argc, char** argv) {
    std::string dir, cache; int threads = 8; size_t maxN = (size_t)-1; bool force = false;
    for (int i = 1; i < argc; ++i) {
        if (!std::strcmp(argv[i], "--assets") && i + 1 < argc) dir = argv[++i];
        else if (!std::strcmp(argv[i], "--cache") && i + 1 < argc) cache = argv[++i];
        else if (!std::strcmp(argv[i], "--threads") && i + 1 < argc) threads = std::max(1, std::atoi(argv[++i]));
        else if (!std::strcmp(argv[i], "--max") && i + 1 < argc) maxN = (size_t)std::atoll(argv[++i]);
        else if (!std::strcmp(argv[i], "--force")) force = true;
    }
    if (dir.empty() || cache.empty()) { std::fprintf(stderr, "usage: ladder-prewarm --assets <dir> --cache <dir> [--threads N] [--max N] [--force]\n"); return 2; }
    _putenv_s("OPENGIRL_LADDER_CACHE_DIR", cache.c_str());
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    std::vector<std::pair<uintmax_t, std::filesystem::path>> files;
    for (const auto& de : std::filesystem::directory_iterator(dir))
        if (de.is_regular_file() && de.path().extension() == ".mesh") files.push_back({ de.file_size(), de.path() });
    std::sort(files.begin(), files.end(), [](const auto& a, const auto& b) { return a.first != b.first ? a.first > b.first : a.second < b.second; });
    if (files.size() > maxN) files.resize(maxN);
    std::atomic<size_t> next{0};
    std::atomic<uint64_t> rc[6] = {};
    std::mutex pm;
    const auto t0 = std::chrono::steady_clock::now();
    auto work = [&]() {
        for (;;) {
            const size_t i = next.fetch_add(1);
            if (i >= files.size()) return;
            std::ifstream f(files[i].second, std::ios::binary);
            std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
            const int r = ladder_pool::prewarm_one(a.data(), (uint32_t)a.size(), force);
            if (r >= 0 && r < 6) ++rc[r];
            if ((i + 1) % 200 == 0) {
                std::lock_guard<std::mutex> lk(pm);
                const double s = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
                std::printf("[PREWARM] %zu/%zu files, written=%llu cached=%llu notRigged=%llu refused=%llu curveFail=%llu writeFail=%llu, %.0f s\n",
                            i + 1, files.size(), (unsigned long long)rc[0].load(), (unsigned long long)rc[1].load(),
                            (unsigned long long)rc[2].load(), (unsigned long long)rc[3].load(), (unsigned long long)rc[4].load(),
                            (unsigned long long)rc[5].load(), s);
                std::fflush(stdout);
            }
        }
    };
    std::vector<std::thread> ts;
    for (int t = 0; t < threads; ++t) ts.emplace_back(work);
    for (auto& t : ts) t.join();
    const double s = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
    std::printf("[PREWARM] DONE files=%zu written=%llu cached=%llu notRigged=%llu refused=%llu curveFail=%llu writeFail=%llu threads=%d wall=%.0f s\n",
                files.size(), (unsigned long long)rc[0].load(), (unsigned long long)rc[1].load(), (unsigned long long)rc[2].load(),
                (unsigned long long)rc[3].load(), (unsigned long long)rc[4].load(), (unsigned long long)rc[5].load(), threads, s);
    ladder_pool::print_summary("prewarm");   /* geoTierRefused SEEN (Envy 10-17) */
    std::fflush(stdout);
    return 0;
}
