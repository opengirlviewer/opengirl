#include "collect_infr.h"
#include <algorithm>
#include <cstring>
#include <limits>
#include <vector>

namespace {
struct Uuid { uint8_t bytes[16]; };
struct Occurrence { Uuid uuid; uint32_t position; };
static_assert(sizeof(Uuid) == 16, "dictionary stride");
static_assert(SCENE_MAX_TEX_IDS == 45 && SCENE_MAX_FACES == 16, "row scratch bound");
// RICH2 producer:45 ordinary +16 overrides +32 authored legacy map UUIDs.
constexpr uint32_t maxTexturesPerRow = SCENE_MAX_TEX_IDS + 3 * SCENE_MAX_FACES;
constexpr uint32_t materialSlots = 10;
constexpr uint32_t materialStride = 16 * (1 + materialSlots);
constexpr uint32_t maxRow = maxTexturesPerRow + SCENE_MAX_FACES * materialSlots;
static_assert(maxTexturesPerRow == 93 && maxRow == 253 && materialStride == 176, "complete authored-reference bounds");
struct Scratch {
    std::vector<Occurrence> occurrences;
    std::vector<Uuid> dictionary;
    std::vector<uint32_t> refs, offsets, indices;
};
// PIN_RENDER: one owner, no output survives the next invocation.
Scratch scratch;

bool lessUuid(const Uuid& a, const Uuid& b) {
    return std::memcmp(a.bytes, b.bytes, 16) < 0;
}
bool equalUuid(const Uuid& a, const Uuid& b) {
    return std::memcmp(a.bytes, b.bytes, 16) == 0;
}
bool isZero(const uint8_t* p) {
    static const uint8_t zero[16]{};
    return std::memcmp(p, zero, 16) == 0;
}
template<class T> void reserveFor(std::vector<T>& v, size_t n, uint32_t& grows) {
    if (n <= v.capacity()) return;
    v.reserve(std::max(n, std::max(size_t(256), v.capacity() * 2)));
    ++grows;
}
const uint8_t* materialTextures(const uint8_t* rows, uint32_t n, const uint8_t* key) {
    uint32_t lo = 0, hi = n;
    while (lo < hi) {
        const uint32_t mid = lo + (hi - lo) / 2;
        if (std::memcmp(rows + size_t(mid) * materialStride, key, 16) < 0) lo = mid + 1;
        else hi = mid;
    }
    return lo < n && std::memcmp(rows + size_t(lo) * materialStride, key, 16) == 0
        ? rows + size_t(lo) * materialStride + 16 : nullptr;
}
}

extern "C" {
SCENE_API uint32_t collect_infr_abi() { return (2u << 16) | materialStride; }

SCENE_API uint32_t collect_infr_build(
    const uint8_t* tex, uint32_t texN, const uint16_t* texCounts,
    const uint8_t* mat, uint32_t matN, const uint16_t* matCounts, uint32_t n,
    const uint8_t* materials, uint32_t materialN,
    const uint8_t** dictionary, const uint32_t** refs,
    const uint32_t** offsets, const uint32_t** indices, uint32_t* stats) {
    if (!dictionary || !refs || !offsets || !indices || !stats) return 0;
    *dictionary = nullptr; *refs = nullptr; *offsets = nullptr; *indices = nullptr;
    std::memset(stats, 0, 4 * sizeof(uint32_t));
    if ((texN && !tex) || (matN && !mat) || (n && (!texCounts || !matCounts))
        || (materialN && !materials) || n == UINT32_MAX) return 0;
    const uint64_t bound = std::min(uint64_t(n) * maxRow, uint64_t(texN) + uint64_t(matN) * materialSlots);
    if (bound > UINT32_MAX) return 0;
    for (uint32_t m = 1; m < materialN; ++m)
        if (std::memcmp(materials + size_t(m - 1) * materialStride, materials + size_t(m) * materialStride, 16) >= 0)
            return 0;
    try {
        auto& s = scratch;
        uint32_t grows = 0;
        reserveFor(s.occurrences, size_t(bound), grows);
        reserveFor(s.indices, size_t(bound), grows);
        reserveFor(s.offsets, size_t(n) + 1, grows);
        s.occurrences.clear(); s.dictionary.clear(); s.refs.clear();
        s.offsets.resize(size_t(n) + 1);
        uint32_t tOff = 0, mOff = 0;
        // FREE: no allocation inside the row loop; at most 253 UUID slots.
        for (uint32_t i = 0; i < n; ++i) {
            const uint32_t tc = texCounts[i] == 0xffff ? 0
                : std::min(uint32_t(texCounts[i]), texN - tOff);
            const uint32_t mc = matCounts[i] == 0xffff ? 0
                : std::min(uint32_t(matCounts[i]), matN - mOff);
            if (tc > maxTexturesPerRow || mc > SCENE_MAX_FACES) return 0;
            Uuid row[maxRow]; uint32_t used = 0;
            auto add = [&](const uint8_t* u) {
                if (!isZero(u)) std::memcpy(row[used++].bytes, u, 16);
            };
            for (uint32_t t = 0; t < tc; ++t) add(tex + size_t(tOff + t) * 16);
            for (uint32_t m = 0; m < mc; ++m) {
                const auto* slots = materialTextures(materials, materialN, mat + size_t(mOff + m) * 16);
                if (slots) for (uint32_t k = 0; k < materialSlots; ++k) add(slots + k * 16);
            }
            tOff += tc; mOff += mc;
            std::sort(row, row + used, lessUuid);
            used = uint32_t(std::unique(row, row + used, equalUuid) - row);
            s.offsets[i] = uint32_t(s.occurrences.size());
            for (uint32_t k = 0; k < used; ++k)
                s.occurrences.push_back({row[k], uint32_t(s.occurrences.size())});
        }
        s.offsets[n] = uint32_t(s.occurrences.size());
        s.indices.resize(s.occurrences.size());
        std::sort(s.occurrences.begin(), s.occurrences.end(),
            [](const Occurrence& a, const Occurrence& b) { return lessUuid(a.uuid, b.uuid); });
        // Count the dictionary first: reserve for DISTINCT UUIDs, not occurrences.
        size_t uniqueN = 0;
        for (size_t i = 0; i < s.occurrences.size(); ++i)
            if (!i || !equalUuid(s.occurrences[i - 1].uuid, s.occurrences[i].uuid)) ++uniqueN;
        reserveFor(s.dictionary, uniqueN, grows); reserveFor(s.refs, uniqueN, grows);
        for (const auto& e : s.occurrences) {
            if (s.dictionary.empty() || !equalUuid(s.dictionary.back(), e.uuid)) {
                s.dictionary.push_back(e.uuid); s.refs.push_back(0);
            }
            ++s.refs.back();
            // Scatter preserves the per-row ascending order, including ties
            // across rows. No sort tie can change a contribution or its count.
            s.indices[e.position] = uint32_t(s.dictionary.size() - 1);
        }
        *dictionary = reinterpret_cast<const uint8_t*>(s.dictionary.data());
        *refs = s.refs.data(); *offsets = s.offsets.data(); *indices = s.indices.data();
        stats[0] = uint32_t(s.dictionary.size()); stats[1] = uint32_t(s.indices.size());
        stats[2] = grows;
        stats[3] = uint32_t((s.occurrences.capacity() * sizeof(Occurrence)
            + s.dictionary.capacity() * sizeof(Uuid)
            + (s.refs.capacity() + s.offsets.capacity() + s.indices.capacity()) * sizeof(uint32_t)) / 1024);
        return 1;
    } catch (...) {
        // Allocation/length failures never unwind through the C FFI.
        return 0;
    }
}
}
