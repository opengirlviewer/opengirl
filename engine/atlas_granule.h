#pragma once
/* atlas_granule.h -- lane M 10-03, atlas card 1 / P1 (Envy ruling on _LANEM_ATLAS_RELEASE_SPEC_2026-10-03): the sparse
 * chunk granule. A chunk edge that is not a multiple of the atlas stride makes every carve widen its placeholder by < one
 * stride into the chunk below, which then can never be carved and is picked by compaction forever. The granule is the
 * smallest multiple of lcm(page, align) that is >= the target (32 MiB): vertex (64 KiB page, stride 52) -> 40 x 851,968 B
 * = 34,078,720 B; index (align 4) -> 32 MiB unchanged. align <= 1 (or the opt-out) = the page-rounded target, as before. */
#include <cstdint>

namespace atlas_granule {
inline uint64_t gcd64(uint64_t a, uint64_t b) { while (b) { const uint64_t t = a % b; a = b; b = t; } return a; }
inline uint64_t lcm64(uint64_t a, uint64_t b) { return (a && b) ? (a / gcd64(a, b)) * b : 0; }
/* page: sparse page size (bytes); align: atlas allocation alignment (stride); target: wanted chunk bytes (0 = none) */
inline uint64_t chunk_bytes(uint64_t page, uint64_t align, uint64_t target, bool alignOn) {
    if (!target || !page) return 0;
    if (!alignOn || align <= 1) return (target / page) * page;          /* the old rule (page-rounded down) */
    const uint64_t g = lcm64(page, align);
    return ((target + g - 1) / g) * g;                                   /* smallest multiple of lcm >= target */
}
}  // namespace atlas_granule
