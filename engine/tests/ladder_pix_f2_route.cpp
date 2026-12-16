/* ladder_pix_f2_route.cpp -- [F2, lane-OP 10-18, Envy bar B2] a ROUTED mesh gets the same certified result, and its price.
 * Per asset, the pool's own synchronous build (ladder_pool::prewarm_one, force) twice into a scratch cache:
 *   screened  the pixel screen on a standalone service (ladder_pool::test_set_pixel_service), routed_big delta 0
 *   routed    ladder_pixgpu::test_set_force_route(true): start() returns null as if over the bound, routed_big delta 1
 * and compares the final ladderHash + certHash (SAME / DIFF) and the build wall ms of both.
 * usage: ladder-pix-f2-route <new scratch cache dir> [--dev N] <asset.mesh | list (a path per line, last tab field)>...
 * exit 0 = every asset SAME with both arms confirmed; 1 = a DIFF or an unconfirmed arm; 2 = setup. */
#include "mesh_decode.h"
#include "mesh_ladder.h"
#include "ladder_gpu.h"
#include "ladder_pixgpu.h"
#include "ladder_pool.h"
#include "fidelity_skeleton.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <string>
#include <vector>

namespace {
struct Built { int rc = -1; uint64_t ladderHash = 0, certHash = 0; double ms = 0; uint64_t routedDelta = 0; };
Built build(const std::vector<uint8_t>& a) {
    Built b;
    const uint64_t r0 = ladder_pixgpu::routed_big();
    const auto t0 = std::chrono::steady_clock::now();
    b.rc = ladder_pool::prewarm_one(a.data(), (uint32_t)a.size(), true);
    b.ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
    b.routedDelta = ladder_pixgpu::routed_big() - r0;
    std::vector<uint8_t> blob; ladder::View v;
    if (b.rc == 0 && ladder_pool::blob_for_asset(a.data(), (uint32_t)a.size(), blob) && ladder::ladder_view(blob.data(), blob.size(), v, nullptr)) {
        b.ladderHash = v.hdr->ladderHash; b.certHash = v.hdr->certHash;
    }
    return b;
}
void addPath(const std::string& s, std::vector<std::filesystem::path>& out) {
    std::error_code ec;
    if (std::filesystem::path(s).extension() == ".mesh") { out.push_back(s); return; }
    std::ifstream lf(s);
    std::string line;
    while (std::getline(lf, line)) {
        if (!line.empty() && line.back() == '\r') line.pop_back();
        const size_t t = line.find_last_of('\t');
        const std::string p = t == std::string::npos ? line : line.substr(t + 1);
        if (!p.empty() && std::filesystem::is_regular_file(p, ec)) out.push_back(p);
    }
}
}  // namespace

int main(int argc, char** argv) {
    if (argc < 3) { std::fprintf(stderr, "usage: ladder-pix-f2-route <new scratch cache dir> [--dev N] <asset.mesh | list>...\n"); return 2; }
    const std::filesystem::path dir = argv[1];
    if (std::filesystem::exists(dir)) { std::fprintf(stderr, "cache dir exists (give a new one): %s\n", argv[1]); return 2; }
    std::filesystem::create_directories(dir);
    _putenv_s("OPENGIRL_LADDER_CACHE_DIR", dir.string().c_str());
    int dev = -1;
    std::vector<std::filesystem::path> files;
    for (int i = 2; i < argc; ++i) {
        if (!std::strcmp(argv[i], "--dev") && i + 1 < argc) dev = std::atoi(argv[++i]);
        else addPath(argv[i], files);
    }
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    std::string why;
    ladder_gpu::Service* s = ladder_gpu::create_standalone(nullptr, dev, &why);
    if (!s) { std::printf("[F2-ROUTE] FAIL create_standalone: %s\n", why.c_str()); return 2; }
    std::printf("[F2-ROUTE] device: %s bound=%llu assets=%zu\n", ladder_gpu::device_name(s), (unsigned long long)ladder_pixgpu::route_bound(), files.size());
    ladder_pool::test_set_pixel_service(s);
    int bad = 0, same = 0;
    for (const auto& f : files) {
        std::ifstream in(f, std::ios::binary);
        const std::vector<uint8_t> a((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
        ladder_pixgpu::test_set_force_route(false);
        const Built sc = build(a);
        ladder_pixgpu::test_set_force_route(true);
        const Built ro = build(a);
        ladder_pixgpu::test_set_force_route(false);
        const bool armsOk = sc.rc == 0 && ro.rc == 0 && sc.routedDelta == 0 && ro.routedDelta == 1;
        const bool eq = armsOk && sc.ladderHash == ro.ladderHash && sc.certHash == ro.certHash && sc.ladderHash != 0;
        if (eq) ++same; else ++bad;
        std::printf("[F2-ROUTE] %s %s screened rc=%d ladderHash=%016llx cert=%016llx ms=%.1f | routed rc=%d ladderHash=%016llx cert=%016llx"
                    " ms=%.1f routedDelta=%llu/%llu priceMs=%+.1f\n",
                    eq ? "SAME" : (armsOk ? "DIFF" : "ARMS?"), f.filename().string().c_str(), sc.rc, (unsigned long long)sc.ladderHash,
                    (unsigned long long)sc.certHash, sc.ms, ro.rc, (unsigned long long)ro.ladderHash, (unsigned long long)ro.certHash, ro.ms,
                    (unsigned long long)sc.routedDelta, (unsigned long long)ro.routedDelta, ro.ms - sc.ms);
        std::fflush(stdout);
    }
    ladder_pool::test_set_pixel_service(nullptr);
    ladder_gpu::destroy(s);
    std::printf("[F2-ROUTE] %s same=%d bad=%d\n", bad ? "FAIL" : "PASS", same, bad);
    std::fflush(stdout);
    return bad ? 1 : 0;
}
