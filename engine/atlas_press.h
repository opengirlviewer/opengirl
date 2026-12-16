#pragma once
/* atlas_press.h -- lane M 10-03, atlas card 1 / P0 (Envy ruling on _LANEM_ATLAS_RELEASE_SPEC_2026-10-03): BOUND-RELATIVE
 * atlas pressure for every reader outside the engine's own grow / shrink / compact code. The usage gauge counts quarantine
 * placeholders (chunk bytes carved out of the allocator on their way back to the driver) as USED, which is right for
 * placement and wrong for pressure: a released chunk is not capacity. Taking the placeholder bytes q out of BOTH used and
 * capacity keeps the free bytes (cap - used) exact and makes used/cap a live-vs-bound ratio. q == 0 is the identity, so a
 * box with no quarantine (BoxName today) reads byte-identical. */
#include <cstdint>

namespace atlas_press {
struct Pair { uint32_t used; uint32_t cap; };
inline Pair bound_relative(uint32_t used, uint32_t cap, uint64_t quarantined) {
    const uint64_t q = quarantined < used ? quarantined : used;      /* placeholders are inside `used` by construction */
    const uint64_t qc = q < cap ? q : cap;
    return Pair{ static_cast<uint32_t>(used - q), static_cast<uint32_t>(cap - qc) };
}
}  // namespace atlas_press
