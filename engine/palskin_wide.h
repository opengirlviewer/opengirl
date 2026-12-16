#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <vector>

// PALSKIN C2: only the saturated ES3c full-CPU remainder loses the slice limit.
// PIN_RENDER decides this at a completed A/B/C boundary. No admission, sampling,
// or force-full latch can change when ProbeAuth returns at its capacity check.
inline bool PalSkin_CanWiden(bool enabled, bool es3c, uint32_t slots,
                             uint32_t remaining, uint32_t width) {
    return enabled && es3c && slots == 0u && width > 0u && remaining > width;
}

// Preserve the old serial-cutoff domain. A below-threshold serial row returns on
// an animation miss BEFORE slot insertion; the batched path inserts in PASS A.
// Coalesce only rows that already belonged to batched slices, leaving a short
// serial tail intact. Also honor a harness width below the requested threshold.
inline uint32_t PalSkin_WideRows(bool enabled, bool es3c, uint32_t slots,
                                  uint32_t remaining, uint32_t width, uint32_t threshold) {
    if (!PalSkin_CanWiden(enabled, es3c, slots, remaining, width) || width < threshold)
        return 0u;
    const uint32_t tail = remaining % width;
    const uint32_t rows = tail < threshold ? remaining - tail : remaining;
    return rows > width ? rows : 0u;
}

struct PalSkinWriteRange { uintptr_t begin, end; };

// PIN_RENDER validation before publishing a wider arena. Null mirrors are legal;
// non-null mirrors and existing slot outputs must be pairwise disjoint. Adjacent
// slices are legal. Refuse address wrap instead of making it look disjoint.
inline bool PalSkin_AddRange(std::vector<PalSkinWriteRange>& ranges,
                              const void* p, size_t bytes) {
    if (!p || bytes == 0u) return true;
    const uintptr_t b = reinterpret_cast<uintptr_t>(p);
    if (bytes > (std::numeric_limits<uintptr_t>::max)() - b) return false;
    ranges.push_back({b, b + bytes});
    return true;
}

inline bool PalSkin_DisjointRanges(std::vector<PalSkinWriteRange>& ranges) {
    std::sort(ranges.begin(), ranges.end(), [](const auto& a, const auto& b) {
        return a.begin < b.begin;
    });
    for (size_t i = 1; i < ranges.size(); ++i)
        if (ranges[i].begin < ranges[i - 1].end) return false;
    return true;
}

// FREE byte comparison: EPS=0 includes signed zero, NaN payloads, and miss rows.
inline uint64_t PalSkin_MismatchBytes(const void* a, const void* b, size_t n) {
    const auto* x = static_cast<const uint8_t*>(a);
    const auto* y = static_cast<const uint8_t*>(b);
    uint64_t mism = 0;
    for (size_t i = 0; i < n; ++i) mism += x[i] != y[i];
    return mism;
}
