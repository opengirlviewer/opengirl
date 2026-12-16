/* ladder_occl_check.cpp -- R3 offline oracle: the occlusion filter's LADDER numbering equals the numbering of a mesh
 * created from its ladder (residency review 9.1 folded into R3).
 *
 * For every rigged .mesh asset in --assets that has a valid entry in the ladder cache (OPENGIRL_LADDER_CACHE_DIR):
 *   HIGH  = decode_asset_to_cpu(LOD_FIRST_AVAILABLE)  -- what the occlusion job decodes (LOD_MATCH_IC at IB_0's count)
 *   perm  = ladder_pool::perm_for_asset(...)          -- the occlusion job's remap source
 *   IB_0  = the cached ladder's level-0 index list     -- what the create path uploads as the main slot
 * Checks, per asset:
 *   (1) remap(HIGH.idx) == IB_0 exactly (same triangles, same order, ladder numbering);
 *   (2) mesh_numbering_hash(remap(HIGH.idx), n, ladderVerts) == mesh_numbering_hash(IB_0, n, ladderVerts)
 *       -- the occlusion drain's numberingHashL vs the create path's main_ib_hash: the draw's accept test;
 *   (3) NEGATIVE CONTROL: the raw numbering hash (what an un-remapped filter would carry) differs from main_ib_hash
 *       whenever IB_0 != HIGH.idx -- i.e. the draw REFUSES a filter in the wrong numbering.
 * usage: ladder-occl-check --assets <dir> [--max N]                                                        */
#include "mesh_decode.h"
#include "mesh_ladder.h"
#include "ladder_pool.h"
#include "fidelity_skeleton.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <string>
#include <vector>

int main(int argc, char** argv) {
    std::string dir; size_t maxN = (size_t)-1;
    for (int i = 1; i < argc; ++i) {
        if (!std::strcmp(argv[i], "--assets") && i + 1 < argc) dir = argv[++i];
        else if (!std::strcmp(argv[i], "--max") && i + 1 < argc) maxN = (size_t)std::atoll(argv[++i]);
    }
    if (dir.empty()) { std::fprintf(stderr, "usage: ladder-occl-check --assets <dir> [--max N]\n"); return 2; }
    {   /* the same skeleton table the viewer hands the engine (ladder_probe does the same): rigged decode needs it */
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    size_t files = 0, rigged = 0, cached = 0, eqIdx = 0, eqHash = 0, renumbered = 0, negRefused = 0, bad = 0;
    for (const auto& de : std::filesystem::directory_iterator(dir)) {
        if (files >= maxN) break;
        if (!de.is_regular_file() || de.path().extension() != ".mesh") continue;
        ++files;
        std::ifstream f(de.path(), std::ios::binary);
        std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
        CpuMesh high;
        if (a.empty() || !decode_asset_to_cpu(a.data(), (unsigned)a.size(), LOD_FIRST_AVAILABLE, -1, high) || !high.isRigged) continue;
        ++rigged;
        std::vector<uint8_t> blob;
        std::vector<uint16_t> perm; uint64_t lh = 0; uint32_t lv = 0;
        if (!ladder_pool::blob_for_asset(a.data(), (uint32_t)a.size(), blob)) continue;
        if (!ladder_pool::perm_for_asset(a.data(), (uint32_t)a.size(), (uint32_t)high.rigVerts.size(), perm, lh, lv)) { ++bad; continue; }
        ladder::View v;
        if (!ladder::ladder_view(blob.data(), blob.size(), v, nullptr)) { ++bad; continue; }
        ++cached;
        const ladder::LevelRec& R0 = v.levels[0];
        const uint16_t* ib0 = v.indices + R0.indexFirst;
        const size_t n = high.idx.size();
        std::vector<uint16_t> rem(n);
        bool okp = (R0.indexCount == n);
        for (size_t k = 0; okp && k < n; ++k) { const uint16_t x = high.idx[k]; okp = x < perm.size() && perm[x] != 0xFFFFu; if (okp) rem[k] = perm[x]; }
        if (!okp) { ++bad; std::printf("BAD %s remap/count\n", de.path().filename().string().c_str()); continue; }
        const bool same = std::memcmp(rem.data(), ib0, n * sizeof(uint16_t)) == 0;
        const uint64_t hMain = mesh_numbering_hash(ib0, n, v.hdr->ladderVerts);
        const uint64_t hOccl = mesh_numbering_hash(rem.data(), n, lv);
        const uint64_t hRaw  = mesh_numbering_hash(high.idx.data(), n, high.rigVerts.size());
        const bool differs = std::memcmp(high.idx.data(), ib0, n * sizeof(uint16_t)) != 0 || high.rigVerts.size() != v.hdr->ladderVerts;
        eqIdx += same; eqHash += (hMain == hOccl);
        if (differs) { ++renumbered; negRefused += (hRaw != hMain); }
        if (!same || hMain != hOccl) std::printf("MISMATCH %s same=%d hMain=%016llx hOccl=%016llx\n", de.path().filename().string().c_str(),
                                                 (int)same, (unsigned long long)hMain, (unsigned long long)hOccl);
    }
    std::printf("[LADDER-OCCL-CHECK] files=%zu rigged=%zu cached=%zu remapEqualsIB0=%zu hashAccept=%zu bad=%zu"
                " | negative control: renumbered=%zu rawHashRefused=%zu\n",
                files, rigged, cached, eqIdx, eqHash, bad, renumbered, negRefused);
    return (cached > 0 && eqIdx == cached && eqHash == cached && negRefused == renumbered && bad == 0) ? 0 : 1;
}
