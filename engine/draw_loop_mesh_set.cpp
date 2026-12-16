#include "draw_loop_mesh_set.h"

#include <algorithm>
#include <cstddef>
#include <cstring>
#include <limits>

static_assert(sizeof(uint32_t) == 4, "Draw-loop index ABI requires 4 bytes");

extern "C" {

DRAWLOOP_API uint32_t drawloop_mesh_set_abi(void) {
    return (1u << 16) | 16u;
}

/* FREE. Serial conversion boundary; parallel sorting is a later measured rung.
 * Sorting only the permutation keeps the render-thread-frozen keys immutable.
 * The comparator is total (key bytes, then descending source index). This is
 * membership canonicalization, not draw/transparent submission ordering.
 */
DRAWLOOP_API uint32_t drawloop_mesh_set_run(
    const uint8_t* keys, uint32_t count,
    uint32_t* outIndices, uint32_t capacity, uint32_t* outCount) {
    if (!outCount) return 0;
    *outCount = 0;
    if (capacity < count) return 0;
    if (count == 0) return 1;
    if (!keys || !outIndices
        || count > std::numeric_limits<size_t>::max() / 16u
        || count > std::numeric_limits<ptrdiff_t>::max() / sizeof(uint32_t)) return 0;

    for (uint32_t i = 0; i < count; ++i) outIndices[i] = i;
    const auto key = [keys](uint32_t i) { return keys + size_t(i) * 16u; };
    std::sort(outIndices, outIndices + count, [&](uint32_t a, uint32_t b) {
        const int c = std::memcmp(key(a), key(b), 16u);
        return c != 0 ? c < 0 : a > b;
    });
    uint32_t n = 0;
    for (uint32_t i = 0; i < count; ++i) {
        const uint32_t index = outIndices[i];
        if (n == 0 || std::memcmp(key(outIndices[n - 1]), key(index), 16u) != 0)
            outIndices[n++] = index;
    }
    *outCount = n;
    return 1;
}

} // extern "C"
