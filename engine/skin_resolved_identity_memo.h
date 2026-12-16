#pragma once
#include <array>
#include <cstdint>

// One updateSkinnedDraws invocation only. The source job maps are immutable
// during that call; this memo never owns a palette or survives a frame/job.
class SkinResolvedIdentityMemo {
public:
    template<class Lookup>
    const float* resolve(const float* key, Lookup&& lookup, bool oracle = false,
                         bool negative = false) {
        const uintptr_t bits = reinterpret_cast<uintptr_t>(key);
        Entry& e = _entries[((bits >> 4) ^ (bits >> 13)) & 255];
        const float* value;
        if (e.valid && e.key == key) { ++hits; value = e.value; }
        else { ++misses; value = lookup(key); e = {key, value, true}; }
        if (oracle) {
            ++compares;
            // Perturb the comparator's observed result once per invocation.
            // The live pointer remains valid; the independent unit NEGCTL also
            // corrupts a cached return value and must detect that wrong result.
            const bool inject = negative && injections == 0;
            const uintptr_t observed = reinterpret_cast<uintptr_t>(value) ^ (inject ? 4u : 0u);
            if (inject) ++injections;
            if (observed != reinterpret_cast<uintptr_t>(lookup(key))) ++mismatches;
        }
        return value;
    }
    uint64_t hits=0, misses=0, compares=0, mismatches=0, injections=0;
private:
    struct Entry { const float* key=nullptr; const float* value=nullptr; bool valid=false; };
    std::array<Entry,256> _entries{};
    friend struct SkinResolvedIdentityMemoTestAccess;
};
