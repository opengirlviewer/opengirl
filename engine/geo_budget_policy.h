#pragma once
// ===========================================================================
// [GEOBUDGET] geometry atlas VA reserve from the VRAM budget (Duet item 68, 2026-12-12), as pure functions.
// Header-only so engine/tests/geo_budget_policy_test.cpp drives the same arithmetic the engine runs.
// Design notes: archive/2026-12/_GEOBUDGET_ITEM68_FINDINGS_2026-12-12.md.
//
// LANDED: Rule 1 (the VA reserve) only, split out of duet/geo-atlas-budget-2026-12-12 (36dce169d) by lane-HPFEED,
// 2026-12-13, per Envy's FC68 ruling. Rule 2 (the index borrowing free vertex chunks) is PARKED: no leg has shown an
// index room refusal (lift check 12-12), so none of its code lands here.
//
// What was still FIXED on master f6694d667: the VA reserve (the most an atlas can ever commit). Derived atlases:
// max(1.2x initial, shipped 2048 / 341 MB), SMALL index 640 MB (atlas_va_policy.h). So on a 6 GB card the index atlas
// stops at 460 MB and on an 8 GB card at 729 MB however much budget is left.
//
// VA rule, DEFAULT-ON, opt-out OPENGIRL_ATLAS_VA_FROM_BUDGET=0 = master's reserve. On: a derived atlas's VA reserve is
// also allowed up to what the governor target could ever give it: target x the REPRODUCIBLE budget (heap x 900 per
// mille, the vramscale base, never the allocation-aware live number) minus the OTHER atlas's initial commit. VA is
// address space, not memory: every byte still binds through bindWithinBudget, so the hard rule is untouched. Both
// reserves together must fit the device's sparseAddressSpaceSize, else master's reserve stands.
// No texture is touched.
// ===========================================================================
#include <algorithm>
#include <cstdint>

namespace geobudget {

inline constexpr uint64_t MiB = 1024ull * 1024ull;

// The most one atlas could ever commit under the governor target: target x budget, minus the other atlas's initial
// commit (which is bound from init and never released below its own floors). 0 when there is no budget.
inline uint64_t budgetVaCeilBytes(uint64_t reproBudgetBytes, double targetFrac, uint64_t otherInitialBytes) {
    const uint64_t target = static_cast<uint64_t>(static_cast<double>(reproBudgetBytes) * targetFrac);
    return target > otherInitialBytes ? target - otherInitialBytes : 0ull;
}
enum class VaRule { Master, Budget, OptOut, AddrSpace };
inline const char* vaRuleName(VaRule r) {
    return r == VaRule::Budget ? "budget" : r == VaRule::OptOut ? "optout" : r == VaRule::AddrSpace ? "addrspace" : "master";
}
// One atlas's reserve: never below master's (`masterVa`), raised to the budget ceiling when the size is derived and the
// rule is on, capped at the uint32-offset cap. Rounded down to `pageBytes` so the sparse buffer keeps master's shape.
inline uint64_t vaFromBudget(bool sizeIsDerived, bool on, uint64_t masterVa, uint64_t budgetCeil, uint64_t vaCap,
                             uint64_t pageBytes, VaRule* rule) {
    if (!sizeIsDerived) { *rule = VaRule::Master; return masterVa; }
    if (!on)            { *rule = VaRule::OptOut; return masterVa; }
    uint64_t v = std::min<uint64_t>(vaCap, std::max<uint64_t>(masterVa, budgetCeil));
    if (pageBytes) v = std::max<uint64_t>(masterVa, (v / pageBytes) * pageBytes);
    *rule = v > masterVa ? VaRule::Budget : VaRule::Master;
    return v;
}
// Both reserves must fit the device's sparse address space (0 = unknown -> trust it, as master always has).
inline bool fitsAddressSpace(uint64_t vertexVa, uint64_t indexVa, uint64_t sparseAddressSpace) {
    return sparseAddressSpace == 0 || vertexVa + indexVa <= sparseAddressSpace;
}

}  // namespace geobudget
