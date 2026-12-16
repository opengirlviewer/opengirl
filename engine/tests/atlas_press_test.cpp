// atlas_press_test.cpp -- QC of engine/atlas_press.h (lane M 10-03, atlas card 1 / P0): bound-relative pressure keeps the
// free bytes exact, never reads HIGHER than the raw ratio, is the identity at q == 0, clamps a q larger than used, and
// NEGCTL: the naive (used - q) / cap (capacity left raw) reads a different, too-low ratio. Prints PASS ..., exits 0.
#include "atlas_press.h"
#include <cstdio>
#include <random>
#undef NDEBUG
using atlas_press::bound_relative;
int main() {
    {   const auto p = bound_relative(900u, 1000u, 0u); if (p.used != 900u || p.cap != 1000u) return 1; }      // identity
    {   const auto p = bound_relative(900u, 1000u, 300u); if (p.used != 600u || p.cap != 700u) return 2; }     // both shrink
    {   const auto p = bound_relative(100u, 1000u, 300u); if (p.used != 0u || p.cap != 900u) return 3; }       // q > used clamps
    {   // NEGCTL: owner-box shape (vertex 1728 bound, 156 live, 1440 placeholder-free chunks sit as q): naive ratio differs
        const uint32_t used = 156u + 1440u, cap = 1728u; const uint64_t q = 1440u;
        const auto p = bound_relative(used, cap, q);
        const double bound = (double)p.used / (double)p.cap, naive = (double)(used - q) / (double)cap;
        if (!(bound > naive)) return 4;
    }
    std::mt19937 rng(20261003); unsigned long long checks = 0;
    for (int t = 0; t < 200000; ++t) {
        const uint32_t cap = 1u + rng() % 4000000u, used = rng() % (cap + 1u); const uint64_t q = rng() % (cap + 1u);
        const auto p = bound_relative(used, cap, q);
        if (p.used > p.cap) return 5;                                                  // never more used than capacity
        if ((uint64_t)(p.cap - p.used) != (uint64_t)(cap - used) && q <= used) return 6;   // free bytes exact
        if (p.cap && cap && (double)p.used / (double)p.cap > (double)used / (double)cap + 1e-12) return 7;   // never higher
        ++checks;
    }
    std::printf("PASS identity=PASS shrinkBoth=PASS clamp=PASS negctl(naiveCapRaw)=PASS randomized=%llu\n", checks);
    return 0;
}
