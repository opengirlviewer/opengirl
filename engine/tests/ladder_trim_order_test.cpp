// ladder_trim_order_test.cpp -- QC of engine/ladder_trim_order.h (lane M 10-03, Envy 03:2x): with the 64-cap shrunk to 1,
// one released VISIBLE mesh and one OFF-frustum candidate, the off-frustum one is picked in a budgetTight pass; NEGCTL: the
// old unordered (map-order) walk picks the visible one. Plus randomized: every off-frustum index precedes every visible one,
// both buckets keep map order, and the order is a permutation. Prints PASS ... and exits 0, else exits nonzero.
#include "ladder_trim_order.h"
#include <cstdio>
#include <random>
#undef NDEBUG
using ladder_trim::pass_order;
int main() {
    {   // cap 1: map order = [visible released mesh, off-frustum candidate]
        const std::vector<bool> vis = {true, false};
        const auto tight = pass_order(vis, true);
        if (tight.empty() || tight[0] != 1) return 1;          // off-frustum picked first
        const auto negctl = pass_order(vis, false);
        if (negctl.empty() || negctl[0] != 0) return 2;        // NEGCTL: the old walk picks the visible mesh
    }
    std::mt19937 rng(20261003); unsigned long long checks = 0;
    for (int t = 0; t < 20000; ++t) {
        const size_t n = rng() % 64;
        std::vector<bool> vis(n);
        for (size_t i = 0; i < n; ++i) vis[i] = rng() & 1;
        const auto o = pass_order(vis, true);
        if (o.size() != n) return 3;
        std::vector<char> seen(n, 0);
        bool inVis = false; size_t lastOff = 0, lastVis = 0; bool anyOff = false, anyVis = false;
        for (size_t k : o) {
            if (k >= n || seen[k]) return 4;
            seen[k] = 1;
            if (vis[k]) { if (anyVis && k < lastVis) return 5; inVis = true; anyVis = true; lastVis = k; }
            else { if (inVis) return 6; if (anyOff && k < lastOff) return 7; anyOff = true; lastOff = k; }
        }
        const auto id = pass_order(vis, false);
        for (size_t i = 0; i < id.size(); ++i) if (id[i] != i) return 8;
        ++checks;
    }
    // [M6p] protected rule: a protected mesh is never trimmed when the budget is not tight; under tight it is eligible, and
    // only AFTER the off-frustum bucket (cap 1: the off-frustum candidate is picked first). NEGCTL: rule off -> trimmed.
    {
        using ladder_trim::trim_allowed;
        if (trim_allowed(true, false, true)) return 9;                   // protected, not tight -> never
        if (!trim_allowed(true, true, true)) return 10;                  // protected, tight -> eligible
        if (!trim_allowed(false, false, true)) return 11;                // unprotected (off-frustum) -> eligible
        if (!trim_allowed(true, false, false)) return 12;                // NEGCTL: the old rules would trim it
        const std::vector<bool> lateBucket = {true, false};              // [protected, off-frustum], cap 1
        const auto o = pass_order(lateBucket, true);
        if (o.empty() || o[0] != 1) return 13;                           // tight: off-frustum first
        unsigned long long pc = 0;
        for (int t = 0; t < 20000; ++t) {
            const bool p = rng() & 1, tight = rng() & 1, on = rng() & 1;
            if (trim_allowed(p, tight, on) != (!on || !p || tight)) return 14;
            if (on && p && !tight && trim_allowed(p, tight, on)) return 15;
            ++pc;
        }
        checks += pc;
    }
    std::printf("PASS cap1(offFrustumFirst)=PASS negctl(mapOrderPicksVisible)=PASS protected(notTight->never,tight->afterOff)=PASS"
                " negctl(ruleOff->trimmed)=PASS randomized=%llu\n", checks);
    return 0;
}
