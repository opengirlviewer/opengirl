#pragma once
// When the engine's list of materials (g_materialCache, draw_builder.cpp) is swept, and what a sweep takes out of it.
// Pure: no Vulkan and no engine state, so tests/material_sweep_selftest.cpp can run every case.
#include <cstddef>
#include <cstdint>
#include <vector>

namespace matsweep {

// Entries the list may hold before unused ones are looked for. The most measured in a full club is ~25,000. The card's
// pool has room for 131,072 (MAX_MATERIALS, resource_manager.cpp), so ~31,000 stay free for everybody else.
constexpr size_t kCap = 100000;

// Numbers handed to the deferred destroy per frame. 100,000 in one frame would be a visible hitch.
constexpr size_t kFreePerFrame = 512;

// Over the cap, and an eighth of the cap was made new since the last sweep. The second half keeps a scene that really
// uses more than the cap from being swept in every frame.
constexpr bool due(size_t entries, uint64_t madeSinceSweep, size_t cap) {
    return entries > cap && madeSinceSweep >= cap / 8;
}

struct Result {
    size_t before = 0, kept = 0, freed = 0, empty = 0;
};

// Takes out every entry whose material is not in `held`; its number goes to `out`, for the deferred destroy. An entry
// without a material (the pool was full when it was made) goes too, so the next one who asks gets a real one.
// `keepAlways` = the shared fallback material. An entry that stays keeps its number.
template <class Map, class Held>
Result sweep(Map& list, const Held& held, uint64_t keepAlways, std::vector<uint64_t>& out) {
    Result r;
    r.before = list.size();
    for (auto it = list.begin(); it != list.end();) {
        const uint64_t m = it->second.mat;
        if (m == 0) {
            ++r.empty;
            it = list.erase(it);
        } else if (m == keepAlways || held.count(m) != 0) {
            ++it;
        } else {
            out.push_back(m);
            ++r.freed;
            it = list.erase(it);
        }
    }
    r.kept = list.size();
    return r;
}

}  // namespace matsweep
