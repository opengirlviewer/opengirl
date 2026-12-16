#pragma once
/* ladder_trim_order.h -- lane M 10-03 (Envy 03:2x, rides the M6o visit trim bar): the residency trim pass's candidate ORDER.
 * The visit bar releases for the budget (budgetTight); a released VISIBLE mesh must not be trimmed while an OFF-frustum
 * candidate is still untried in the same pass. So in a budgetTight pass the walk takes off-frustum candidates first, then
 * visible ones, each bucket in map order; otherwise the map order is kept. The pass's 64-request cap applies across both. */
#include <cstddef>
#include <vector>

namespace ladder_trim {
inline std::vector<size_t> pass_order(const std::vector<bool>& visible, bool offFrustumFirst) {
    std::vector<size_t> out;
    out.reserve(visible.size());
    if (!offFrustumFirst) {
        for (size_t i = 0; i < visible.size(); ++i) out.push_back(i);
        return out;
    }
    for (size_t i = 0; i < visible.size(); ++i) if (!visible[i]) out.push_back(i);
    for (size_t i = 0; i < visible.size(); ++i) if (visible[i]) out.push_back(i);
    return out;
}
/* [M6p lane M 10-03] the owner's protected rule (09-28; Envy ruling 05:5x on the stack-leg sF2 HARD FAIL): a mesh in the
 * governor's on-frustum-within-DD set is never trimmed unless the VRAM budget is tight. ruleOn=false is the opt-out /
 * NEGCTL arm (OPENGIRL_LADDER_PROTECT_TRIM=0): the older trim rules alone decide. In a budgetTight pass a protected mesh
 * becomes eligible only AFTER the off-frustum bucket (the caller buckets it late via pass_order). */
inline bool trim_allowed(bool isProtected, bool budgetTight, bool ruleOn) {
    return !ruleOn || !isProtected || budgetTight;
}
}  // namespace ladder_trim
