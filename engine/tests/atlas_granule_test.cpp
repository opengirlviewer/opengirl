// atlas_granule_test.cpp -- QC of engine/atlas_granule.h (lane M 10-03, atlas card 1 / P1): the owner box's vertex
// atlas (64 KiB page, stride 52, 32 MiB target) gets 34,078,720 B chunks; 112 of them end at 3640 MiB (the promote reserve
// base); every chunk edge is = 0 mod 52 and = 0 mod page; index (align 4) keeps 32 MiB. NEGCTL: the old 32 MiB granule has
// a misaligned edge at chunk 1 (only multiples of 13 align). Randomized over pages / strides. Prints PASS ..., exits 0.
#include "atlas_granule.h"
#include <cstdio>
#include <random>
#undef NDEBUG
using atlas_granule::chunk_bytes;
int main() {
    const uint64_t MiB = 1048576ull, page = 65536ull;
    const uint64_t v = chunk_bytes(page, 52, 32 * MiB, true);
    if (v != 34078720ull) return 1;
    if (112ull * v != 3640ull * MiB) return 2;                        // ends at the promote-reserve base
    for (uint64_t k = 0; k <= 112; ++k) if ((k * v) % 52 || (k * v) % page) return 3;
    if (chunk_bytes(page, 4, 32 * MiB, true) != 32 * MiB) return 4;   // index unchanged
    const uint64_t old = chunk_bytes(page, 52, 32 * MiB, false);      // NEGCTL: the old granule
    if (old != 32 * MiB) return 5;
    { unsigned aligned = 0; for (uint64_t k = 1; k <= 112; ++k) if ((k * old) % 52 == 0) ++aligned;
      if (aligned != 8 || (1 * old) % 52 == 0) return 6; }            // only k = 13, 26, ... 104 align
    std::mt19937 rng(20261003); unsigned long long checks = 0;
    for (int t = 0; t < 100000; ++t) {
        const uint64_t pg = 4096ull << (rng() % 6), al = 1 + rng() % 256, tgt = (1 + rng() % 64) * MiB;
        const uint64_t c = chunk_bytes(pg, al, tgt, true);
        if (c < tgt || c % pg || (al > 1 && c % al)) return 7;
        if (al > 1 && c - tgt >= atlas_granule::lcm64(pg, al)) return 8;   // smallest such multiple
        ++checks;
    }
    std::printf("PASS vertex=34078720 reserveBase=3640MiB edgesAligned=113 index=32MiB negctl(old32MiB:8/112 aligned)=PASS randomized=%llu\n", checks);
    return 0;
}
