// atlas_release_policy_test.cpp -- QC of engine/atlas_release_policy.h (lane M 10-03, atlas card 1 / P2). A burst never
// carves past live + Hmin, never more than maxK per tick, one per tick when not under pressure; the vertex idle floor is
// unchanged; the index idle floor drops to max(14 % cap, 2 chunks). NEGCTL: a burst with no floor check (8 carves from the
// owner box's post-quiesce vertex shape) would cut below live. [IDXKEEP lane-CLOUD 10-25] the Index load keep holds at
// most ONE chunk above the old test on any history (NEGCTL: an unbounded keep holds more). Prints PASS ..., exits 0.
#include "atlas_release_policy.h"
#include "atlas_va_policy.h"
#include <algorithm>
#include <cstdio>
#include <random>
#undef NDEBUG
using namespace atlas_release;
int main() {
    const uint64_t ch = 34078720ull, ich = 32 * MiB;
    if (carve_limit(false, 900 * MiB, ch, 8) != 1) return 1;                 // not shedding: one per tick
    if (carve_limit(true, 0, ch, 8) != 1) return 2;                           // shedding, shed 0: at least one
    if (carve_limit(true, 100 * MiB, ch, 8) != 4) return 3;                   // ceil(100 / 32.5) = 4
    if (carve_limit(true, 4000 * MiB, ch, 8) != 8) return 4;                  // capped at 8
    if (hmin(ch, false) != 128 * MiB || hmin(ich, true) != 64 * MiB) return 5;
    // owner box, post-quiesce vertex: resident 3456 MB, live 156 MB -> a burst may carve, never below 156 + 128 MB
    {   uint64_t res = 3456 * MiB; const uint64_t live = 156 * MiB, h = hmin(ch, false); unsigned ticks = 0;
        while (true) {
            const uint32_t k = carve_limit(true, 3000 * MiB, ch, 8); uint32_t n = 0;
            while (n < k && carve_keeps_floor(res, n, ch, live, h)) ++n;
            if (!n) break;
            res -= static_cast<uint64_t>(n) * ch; ++ticks;
            if (res < live + h) return 6;
        }
        if (res >= live + h + ch) return 7;                                   // stopped within one chunk of the floor
        if (ticks > 14) return 8;                                             // ~100 chunks in <= 13 ticks (was ~3 ticks / chunk)
    }
    // NEGCTL: 8 unconditional carves from resident 300 MB / live 156 MB breach the floor; the rule refuses the first
    {   const uint64_t res = 300 * MiB, live = 156 * MiB; if (res >= 8 * ch && res - 8 * ch >= live) return 9;
        if (carve_keeps_floor(res, 0, ch, live, hmin(ch, false))) return 10; }
    // idle floors: vertex unchanged; index max(14 % cap, 2 chunks); opt-out restores 512 MB
    if (idle_floor(3648 * MiB, ch, false, true) != 512 * MiB) return 11;
    if (idle_floor(608 * MiB, ich, true, true) != 64 * MiB + (608 * MiB * 14 / 100 > 64 * MiB ? (608 * MiB * 14 / 100) - 64 * MiB : 0)) return 12;
    if (idle_floor(608 * MiB, ich, true, false) != 512 * MiB) return 13;
    if (idle_live_headroom(ich, true, true) != 64 * MiB || idle_live_headroom(ch, false, true) != 512 * MiB) return 14;
    std::mt19937 rng(20261003); unsigned long long checks = 0;
    for (int t = 0; t < 200000; ++t) {
        const uint64_t chunk = (1 + rng() % 64) * MiB, live = (rng() % 4000) * MiB, res = (rng() % 8000) * MiB;
        const bool idx = rng() & 1; const uint64_t h = hmin(chunk, idx);
        const uint32_t k = carve_limit(rng() & 1, (rng() % 5000) * MiB, chunk, 8);
        if (k < 1 || k > 8) return 15;
        uint32_t n = 0; while (n < k && carve_keeps_floor(res, n, chunk, live, h)) ++n;
        if (n && res - static_cast<uint64_t>(n) * chunk < live + h) return 16;
        ++checks;
    }
    // [ATLAS-1b(b)] unbind hold: over budget always releases; loading holds; quiet releases; NEGCTL rule off releases
    // during load (today's behaviour, the owner-box present-stall train)
    if (hold_unbind(true, true, true)) return 17;                             // over budget: release as today
    if (!hold_unbind(true, true, false)) return 18;                           // loading, under budget: hold
    if (hold_unbind(true, false, false)) return 19;                           // quiet: release
    if (hold_unbind(false, true, false)) return 20;                           // NEGCTL: rule off releases during load
    if (!loading_now(100, 0, 600, false) || loading_now(1300, 0, 600, false)) return 21;     // session start window
    if (!loading_now(5000, 4600, 600, false) || loading_now(5300, 4600, 600, false)) return 22;   // arrival window
    if (!loading_now(9000, 100, 600, true)) return 23;                        // assets in flight
    // [IDXKEEP lane-CLOUD 10-25] carve_within_75 with keepB 0 = the old inline test, exactly
    for (int t = 0; t < 200000; ++t) {
        const uint64_t chunk = (1 + rng() % 64) * MiB, u = (rng() % 4000) * MiB, c = (rng() % 4000) * MiB;
        const uint32_t n = rng() % 4; const uint64_t take = static_cast<uint64_t>(n + 1) * chunk;
        const bool oldRefuse = c <= take || u * 100 > (c - take) * 75;
        if (carve_within_75(u, c, chunk, n, 0) == oldRefuse) return 24;
        ++checks;
    }
    // keep truth table; opt-out (NEGCTL arm) = the old test; over the keep line or no governor reading = the old test
    if (!index_load_keep(true, true, false)) return 25;                       // loading, under the line: keep
    if (index_load_keep(false, true, false)) return 26;                       // opt-out: old test
    if (index_load_keep(true, false, false)) return 27;                       // not loading: old test
    if (index_load_keep(true, true, true)) return 28;                         // over the keep line: old test
    if (!over_keep_line(0, 0, ich)) return 29;                                // no budget reading: yield
    if (over_keep_line(5074, 5187, ich) || !over_keep_line(5156, 5187, ich)) return 30;   // 5074+32 <= 5187; 5156+32 > 5187
    // BoxName f604 shape (sB1): Index bound 384, used 260 MB (pressureAfter 0.761). Old test carves (today's release); kept declines
    if (!carve_within_75(260 * MiB, 384 * MiB, ich, 0, 0)) return 31;
    if (carve_within_75(260 * MiB, 384 * MiB, ich, 0, ich)) return 32;
    // AT MOST ONE CHUNK: random used / loading histories through the one-per-tick shed tick (+ a burst variant with the
    // floor test). The kept pool's bound minus the old pool's bound is always 0 or one chunk, and 0 once loading ends.
    unsigned long long trajSteps = 0, keptOne = 0, keptConverged = 0, keptHeldByOld = 0;
    for (int t = 0; t < 4000; ++t) {
        const uint64_t chunk = (8 + rng() % 57) * MiB, cap = (6 + rng() % 40) * chunk;
        const bool burstMode = rng() & 1; const uint32_t maxK = burstMode ? 1 + rng() % 8 : 1;
        uint64_t rOld = cap, rKeep = cap, live = (rng() % 100) * cap / 100;
        for (int s = 0; s < 300; ++s) {
            const int64_t step = static_cast<int64_t>(rng() % 9) - 4;         // live drifts both ways
            live = static_cast<uint64_t>(std::max<int64_t>(0, static_cast<int64_t>(live) + step * static_cast<int64_t>(chunk) / 4));
            if (live > rKeep) live = rKeep;
            if (live > rOld) live = rOld;
            const bool loading = s < 200 && (rng() % 5);
            const uint64_t h = hmin(chunk, true);
            auto run = [&](uint64_t& r, uint64_t keepB) {
                uint32_t n = 0;
                while (n < maxK && carve_within_75(live, r, chunk, n, keepB) &&
                       (!burstMode || carve_keeps_floor(r, n, chunk, live, h))) ++n;
                r -= static_cast<uint64_t>(n) * chunk;
            };
            run(rOld, 0); run(rKeep, index_load_keep(true, loading, false) ? chunk : 0);
            if (rKeep < rOld || rKeep - rOld > chunk) return 33;
            if (rKeep - rOld == chunk) ++keptOne;
            ++trajSteps;
        }
        // load over: quiet ticks on the same live until neither pool moves. The kept pool either lands where the old one
        // does, or stays one chunk up only because the OLD test itself refuses that carve now (live rose after the old
        // pool's release): still inside the one-chunk bound, and released by the old rule once live allows it
        for (int q = 0; q < 1000; ++q) {
            const uint64_t k0 = rKeep, o0 = rOld, h = hmin(chunk, true);
            for (uint64_t* r : {&rKeep, &rOld}) {
                uint32_t n = 0;
                while (n < maxK && carve_within_75(live, *r, chunk, n, 0) && (!burstMode || carve_keeps_floor(*r, n, chunk, live, h))) ++n;
                *r -= static_cast<uint64_t>(n) * chunk;
            }
            if (rKeep < rOld || rKeep - rOld > chunk) return 33;
            if (rKeep == k0 && rOld == o0) break;
        }
        if (rKeep != rOld && carve_within_75(live, rKeep, chunk, 0, 0)) return 34;
        if (rKeep == rOld) ++keptConverged; else ++keptHeldByOld;
    }
    if (!keptOne) return 35;                                                  // the property was exercised, not vacuous
    // NEGCTL: an UNBOUNDED keep ("skip every Index carve while loading") breaks the one-chunk bound on a falling-live
    // history: the old test gives back 5 chunks of a 384 MB / 32 MB pool at live 150 MB, the unbounded keep none
    {   uint64_t rOld = 384 * MiB; const uint64_t live = 150 * MiB;
        while (carve_within_75(live, rOld, ich, 0, 0)) rOld -= ich;
        if (384 * MiB - rOld <= ich) return 36;                               // unbounded keep holds > 1 chunk: the check fires
        uint64_t rKeep = 384 * MiB; while (carve_within_75(live, rKeep, ich, 0, ich)) rKeep -= ich;
        if (rKeep - rOld != ich) return 37;                                   // the one-chunk keep holds exactly one
    }
    // [F4 lane-GUI 12-20, Muddy's] (a) the index never carves below its initial commit (608 MB on his 8 GB card);
    // NEGCTL: with the floor off, the same idle trajectory falls far below it (his log: 608 -> 128).
    {
        const uint64_t init = 608 * MiB, live = 40 * MiB;
        if (!index_keeps_initial(init + ich, 0, ich, init, true)) return 40;      // one chunk above: one carve allowed
        if (index_keeps_initial(init, 0, ich, init, true)) return 41;             // at the floor: none
        if (index_keeps_initial(init + ich, 1, ich, init, true)) return 42;       // the 2nd carve of a burst would cross it
        if (!index_keeps_initial(init, 0, ich, init, false)) return 43;           // off = 0.7.3: always allowed
        auto settle = [&](bool on) { uint64_t r = init;
            while (r >= ich && r - ich >= live + idle_live_headroom(ich, true, true) && index_keeps_initial(r, 0, ich, init, on)) r -= ich;
            return r; };
        if (settle(true) != init) return 44;
        if (settle(false) > 160 * MiB) return 45;                                 // NEGCTL: the floor is what holds it
    }
    // (b) STEP-A recommit headroom: the governor's texture floor on every card; explicit env still wins.
    // His numbers: budget 6784, used 5275, chunk 32 -> refused with the default (32 + 1696 > 1509), passes with F4 (32 + 384).
    {
        const uint64_t bud = 6784 * MiB, occ = 5275 * MiB, d = 32 * MiB; const char* why = nullptr;
        if (atlaspolicy::recommitHeadroomBytes(0, bud, 384, true) != 384 * MiB) return 46;
        if (atlaspolicy::recommitHeadroomBytes(0, bud, 384, false) != bud / 4) return 47;
        if (atlaspolicy::recommitHeadroomBytes(3000, bud, 384, true) != 3000 * MiB) return 48;   // plant / env wins
        if (atlaspolicy::recommitHeadroomBytes(0, 1024 * MiB, 384, false) != 512 * MiB) return 49;
        if (!atlaspolicy::bindWithinBudget(bud, occ, d, atlaspolicy::recommitHeadroomBytes(0, bud, 384, true), 1.0, &why)) return 50;
        if (atlaspolicy::bindWithinBudget(bud, occ, d, atlaspolicy::recommitHeadroomBytes(0, bud, 384, false), 1.0, &why)) return 51;
    }
    std::printf("PASS carveLimit=PASS floor(owner vertex)=PASS negctl(noFloorBurst)=PASS idleFloors=PASS unbindHold=PASS"
                " negctl(holdOff)=PASS idxKeep(table,f604,atMostOneChunk)=PASS negctl(unboundedKeep)=PASS"
                " f4IndexInitial=PASS negctl(f4FloorOff)=PASS f4RecommitHeadroom(muddy)=PASS"
                " randomized=%llu trajSteps=%llu keptOneSteps=%llu afterLoad(converged=%llu heldByOldTest=%llu)\n",
                checks, trajSteps, keptOne, keptConverged, keptHeldByOld);
    return 0;
}
