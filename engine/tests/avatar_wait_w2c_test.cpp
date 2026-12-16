// avatar_wait_w2c_test.cpp -- QC / NEGCTL of the PRESSURE LOADGATE texture rule (engine/avatar_wait_w2c.h), lane M
// 10-03 (Envy 02:5x guards a-c). Prints PASS ... and exits 0, else exits nonzero.
#include "avatar_wait_w2c.h"
#include <cstdio>
#include <random>
#undef NDEBUG
using avwait_w2c::inherits_mesh_deferral;
int main() {
    if (inherits_mesh_deferral(true, {}) != false) return 1;               // no-reason texture on a LOADED mesh -> waitingOther
    if (inherits_mesh_deferral(false, {true}) != true) return 2;           // texture of a budget-deferred mesh -> meshDeferred
    if (inherits_mesh_deferral(false, {false}) != false) return 3;         // texture of a no-reason missing mesh -> waitingOther
    if (inherits_mesh_deferral(true, {true}) != false) return 4;           // shared: one loaded part + one deferred part -> waitingOther
    if (inherits_mesh_deferral(false, {true, false}) != false) return 5;   // two missing meshes, one without a reason -> waitingOther
    if (inherits_mesh_deferral(false, {}) != false) return 6;              // no part at all (orphan) -> waitingOther
    // randomized: inherits iff (!loaded && non-empty && all deferred)
    std::mt19937 rng(20261003); unsigned long long checks = 0, inh = 0;
    for (int t = 0; t < 100000; ++t) {
        const bool loaded = rng() % 4 == 0; std::vector<bool> v(rng() % 5);
        bool all = !v.empty();
        for (size_t i = 0; i < v.size(); ++i) { v[i] = rng() % 5 != 0; all = all && v[i]; }
        const bool want = !loaded && all;
        if (inherits_mesh_deferral(loaded, v) != want) return 7;
        ++checks; inh += want;
    }
    // NEGCTL: the naive rule "any deferred part inherits" would accept the shared case the guard rejects
    { const std::vector<bool> v = {true, false}; bool naive = false; for (bool b : v) naive = naive || b;
      if (!naive || inherits_mesh_deferral(false, v)) return 8; }
    // [M6p] notreqProtected: <= the all-avatar sum, equal when every avatar is protected, 0 when none; NEGCTL: an
    // implementation ignoring the flag (sum of all) differs on a mixed census.
    {
        using avwait_w2c::notreq_protected;
        if (notreq_protected({5, 3}, {true, false}) != 5) return 9;
        if (notreq_protected({5, 3}, {false, false}) != 0) return 10;
        if (notreq_protected({5, 3}, {true, true}) != 8) return 11;
        if (notreq_protected({5, 3}, {true}) != 0) return 12;          // size mismatch: fail closed
        { const std::vector<unsigned> n = {4, 7}; unsigned naive = 0; for (unsigned x : n) naive += x;
          if (naive == notreq_protected(n, {false, true})) return 13; }   // NEGCTL
        for (int t = 0; t < 100000; ++t) {
            const size_t k = rng() % 60; std::vector<unsigned> n(k); std::vector<bool> p(k); unsigned all = 0;
            for (size_t i = 0; i < k; ++i) { n[i] = rng() % 50; p[i] = rng() & 1; all += n[i]; }
            const unsigned s = notreq_protected(n, p);
            if (s > all) return 14;
            std::vector<bool> allP(k, true);
            if (notreq_protected(n, allP) != all) return 15;
            ++checks;
        }
    }
    // [REV3c] SHED class: budget ONLY with a live tombstone AND an off-frustum owner (rank 3); a shed texture whose owner is on
    // frustum is report-only (stays stall-eligible); no tombstone = never shed. Exhaustive over (tomb, rank 0..3) + NEGCTL.
    {
        using avwait_w2c::shed_budget; using avwait_w2c::shed_fp;
        if (shed_budget(true, 3) != true) return 16;                            // NEG1 8a10db43 f600: evicted, owner off -> budget
        if (shed_budget(true, 0) != false || shed_fp(true, 0) != true) return 17;  // f720 tnr=none: shed, on frustum -> eligible
        if (shed_budget(false, 1) != false || shed_fp(false, 1) != false) return 18;  // G2A1 b4e6f187: tnr=mesh, no tombstone
        if (shed_budget(false, 3) != false) return 19;                          // off-frustum, never resident -> notreq_other
        for (unsigned r = 0; r < 4; ++r) for (int t = 0; t < 2; ++t) {
            const bool tb = t != 0;
            if (shed_budget(tb, r) && shed_fp(tb, r)) return 20;                // disjoint
            if ((shed_budget(tb, r) || shed_fp(tb, r)) != tb) return 21;        // together = exactly the tombstoned ones
            if (shed_budget(tb, r) != (tb && r == 3)) return 22;
        }
        // NEGCTL: the rejected rule naive(tb,r) = tb ("every tombstone is budget") must differ from shed_budget on exactly the
        // 3 on-frustum shed cells (tb && r in 0..2, e.g. the f720 case the guard keeps eligible) of the 8
        { unsigned differs = 0;
          for (unsigned r = 0; r < 4; ++r) for (int t = 0; t < 2; ++t) { const bool tb = t != 0; differs += (tb != shed_budget(tb, r)); }
          if (differs != 3) return 23; }
    }
    // [REV3c] all_budget is ALL, not ANY (Envy's (2)): a shed count never exempts an avatar with any non-budget missing asset.
    unsigned long long allChecks = 0, anyDiffers = 0;
    {
        using avwait_w2c::all_budget;
        if (!all_budget(false, 0, 27, 0, 27)) return 24;   // 8a10db43 f600: 27 shed(off), nothing else -> budget-deferred
        if (all_budget(false, 0, 28, 0, 27)) return 25;    // + 1 notreq_other (27 != 28) -> not budget, stall-eligible
        if (all_budget(false, 0, 27, 1, 27)) return 26;    // + a missing bake -> not budget
        if (all_budget(true, 0, 27, 0, 27)) return 27;     // complete by exclusion is its own class
        if (all_budget(false, 0, 0, 0, 0)) return 28;      // nothing missing -> never budget (vacuous)
        for (int t = 0; t < 100000; ++t) {
            const bool cx = rng() % 8 == 0;
            const size_t m = rng() % 4, x = rng() % 40, b = (rng() % 5 == 0) ? 1 : 0;
            const size_t bn = (m + x) ? rng() % (m + x + 1) : 0;
            const bool want = !cx && (m + x) > 0 && b == 0 && bn == m + x;
            if (all_budget(cx, m, x, b, bn) != want) return 29;
            const bool any = !cx && (m + x) > 0 && b == 0 && bn > 0;   // NEGCTL: the ANY reading
            anyDiffers += (any != want);
            ++allChecks;
        }
        if (anyDiffers == 0) return 30;   // the NEGCTL must discriminate
    }
    std::printf("PASS cases=6 randomized=%llu inherited=%llu negctl(anyPartInherits)=PASS notreqProtected(<=all,negctl)=PASS"
                " shed(exhaustive 8, negctl everyTombstone)=PASS allBudget(cases=5 randomized=%llu negctl ANY differs=%llu)=PASS\n",
                checks, inh, allChecks, anyDiffers);
    return 0;
}
