#include "palframe_chunk.h"
#include "palskin_wide.h"

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <initializer_list>
#include <vector>

namespace {

void require(bool ok, const char* message) {
    if (ok) return;
    std::fprintf(stderr, "PALFRAME-CHUNK selftest FAILED: %s\n", message);
    std::exit(1);
}

std::vector<uint32_t> plan(uint32_t items, uint32_t initiallyFed,
                           uint32_t feedCap = 128u, uint32_t width = 120u) {
    std::vector<uint32_t> out;
    uint32_t fed = initiallyFed < feedCap ? initiallyFed : feedCap;
    uint32_t offset = 0u;
    while (offset < items) {
        const uint32_t slots = feedCap - fed;
        const PalFrameChunkDecision d =
            PalFrame_ChooseChunk(items - offset, width, true, slots);
        require(d.count > 0u && d.count <= width && d.count <= items - offset,
                "planner emitted an invalid slice");
        if (slots > 0u) {
            require(d.count <= slots, "probe-bearing slice exceeded visible feed slots");
            fed += d.count; // worst case: every probe-bearing row is accepted
        } else {
            require(d.capacityFull, "cap-full slice was not labelled full-CPU territory");
        }
        out.push_back(d.count);
        offset += d.count;
    }
    require(offset == items, "slices were not gap-free and total");
    return out;
}

void expect(const std::vector<uint32_t>& got, std::initializer_list<uint32_t> want) {
    require(got.size() == want.size(), "plan length mismatch");
    size_t i = 0u;
    for (uint32_t n : want) require(got[i++] == n, "plan slice mismatch");
}

} // namespace

int main() {
    require(PalFrame_ShouldChunk(220u, 120u, true, true, false, 24u),
            "enabled 220-row cliff did not chunk");
    require(!PalFrame_ShouldChunk(220u, 120u, false, true, false, 24u),
            "opt-out did not preserve one serial call");
    require(!PalFrame_ShouldChunk(120u, 120u, true, true, false, 24u),
            "default <=120 path was not inert");
    expect(plan(121u, 0u), {120u, 1u});
    expect(plan(220u, 0u), {120u, 8u, 92u});
    expect(plan(220u, 5u), {120u, 3u, 97u});
    expect(plan(220u, 128u), {120u, 100u});

    // Synthetic instrument-power shape: the owned captures cannot reach the
    // real 128 boundary. With an effective cap of eight, the first slice is
    // probe-bearing and every later slice is cap-full/full-CPU territory.
    expect(plan(95u, 0u, 8u, 32u), {8u, 32u, 32u, 23u});

    const PalFrameChunkDecision inert = PalFrame_ChooseChunk(95u, 120u, false, 0u);
    require(inert.count == 95u && !inert.capacityTail && !inert.capacityFull,
            "non-ES3c plan should ignore feed capacity");

    // PALSKIN: widen only after the admission prefix has committed. 388 rows
    // become 120,8,240,20 (old plan 120,8,120,120,20). Preserve a short serial
    // tail's miss-before-slot-insert behavior, including in the reduced harness.
    expect(plan(388u, 0u), {120u, 8u, 120u, 120u, 20u});
    require(PalSkin_CanWiden(true, true, 0u, 260u, 120u), "full tail failed to widen");
    require(PalSkin_CanWiden(true, true, 0u, 87u, 32u), "reduced-width witness failed");
    require(!PalSkin_CanWiden(false, true, 0u, 260u, 120u), "opt-out widened");
    require(!PalSkin_CanWiden(true, false, 0u, 260u, 120u), "ES2 widened");
    require(!PalSkin_CanWiden(true, true, 1u, 260u, 120u), "non-full feed widened");
    require(!PalSkin_CanWiden(true, true, 0u, 120u, 120u), "one slice widened");
    require(!PalSkin_CanWiden(true, true, 0u, 0u, 0u), "empty arena widened");
    require(PalSkin_WideRows(true, true, 0u, 260u, 120u, 24u) == 240u,
            "short serial tail was reclassified");
    require(PalSkin_WideRows(true, true, 0u, 87u, 32u, 24u) == 64u,
            "harness serial tail was reclassified");
    require(PalSkin_WideRows(true, true, 0u, 47u, 32u, 24u) == 0u,
            "one batch plus serial tail is not a wider domain");
    require(PalSkin_WideRows(true, true, 0u, 144u, 120u, 24u) == 144u,
            "exact-threshold tail should coalesce");
    require(PalSkin_WideRows(true, true, 0u, 388u, 16u, 24u) == 0u,
            "below-threshold ordinary slices changed lane");

    uint8_t storage[64]{};
    std::vector<PalSkinWriteRange> ranges;
    require(PalSkin_AddRange(ranges, storage, 32u)
            && PalSkin_AddRange(ranges, storage + 32, 32u)
            && PalSkin_AddRange(ranges, nullptr, 64u)
            && PalSkin_DisjointRanges(ranges), "adjacent slices refused");
    require(PalSkin_AddRange(ranges, storage + 31, 2u)
            && !PalSkin_DisjointRanges(ranges), "one-byte overlap missed");
    ranges.clear();
    require(!PalSkin_AddRange(ranges,
            reinterpret_cast<void*>((std::numeric_limits<uintptr_t>::max)() - 1u), 4u),
            "address-wrap accepted");

    // Comparator power for signed zero, payload bits, metadata, and empty bytes.
    const uint32_t bits[] = {0u, 0x80000000u, 0x7fc01234u, 0xffffffffu};
    uint32_t ref[4];
    std::memcpy(ref, bits, sizeof(bits));
    require(PalSkin_MismatchBytes(ref, bits, sizeof(bits)) == 0u, "equal bytes drifted");
    ref[0] ^= 1u;
    require(PalSkin_MismatchBytes(ref, bits, sizeof(bits)) == 1u, "negctl did not fire");
    require(PalSkin_MismatchBytes(nullptr, nullptr, 0u) == 0u, "empty byte compare");

    std::puts("PALFRAME-CHUNK/PALSKIN selftest passed: plans, capacity, aliases, byte negctl");
    return 0;
}
