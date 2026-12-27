#pragma once
/* atlas_release_policy.h -- lane M 10-03, atlas card 1 / P2 (Envy ruling on _LANEM_ATLAS_RELEASE_SPEC_2026-10-03):
 * the pure rules of release-on-pressure, run by resource_manager.cpp's shrink / compact ticks exactly as written here.
 *   carve_limit       chunks one tick may carve: under pressure K = clamp(ceil(shed / chunk), 1, maxK); otherwise 1.
 *   carve_keeps_floor the (n+1)-th carve of a tick keeps resident-after-release >= live + Hmin (never below live).
 *   hmin              the re-entry headroom: max(2 chunks, 128 MB vertex / 64 MB index).
 *   idle_floor        bound-free bytes the idle lanes keep: vertex max(512 MB, 14 % cap) (unchanged), index
 *                     max(14 % cap, 2 chunks) (the 512 MB term was 85 % of a 600 MB index atlas, not "headroom").
 *   idle_live_headroom the idle carve's resident >= live + this: vertex 512 MB (unchanged), index 2 chunks. */
#include <cstdint>

namespace atlas_release {
constexpr uint64_t MiB = 1048576ull;
inline uint64_t hmin(uint64_t chunk, bool index) {
    const uint64_t a = 2 * chunk, b = (index ? 64 : 128) * MiB;
    return a > b ? a : b;
}
inline uint32_t carve_limit(bool pressure, uint64_t shedBytes, uint64_t chunk, uint32_t maxK) {
    if (!pressure || !chunk || maxK == 0) return 1;
    uint64_t k = (shedBytes + chunk - 1) / chunk;
    if (k < 1) k = 1;
    if (k > maxK) k = maxK;
    return static_cast<uint32_t>(k);
}
/* residentNet: bound bytes minus placeholders already on their way back; carvedSoFar: carves made this tick */
inline bool carve_keeps_floor(uint64_t residentNet, uint32_t carvedSoFar, uint64_t chunk, uint64_t live, uint64_t hminB) {
    const uint64_t take = static_cast<uint64_t>(carvedSoFar + 1) * chunk;
    return residentNet >= take && residentNet - take >= live + hminB;
}
inline uint64_t idle_floor(uint64_t cap, uint64_t chunk, bool index, bool indexFloorOn) {
    const uint64_t pct = (cap * 14ull) / 100ull;
    if (index && indexFloorOn) { const uint64_t c2 = 2 * chunk; return pct > c2 ? pct : c2; }
    const uint64_t m = 512 * MiB; return pct > m ? pct : m;
}
inline uint64_t idle_live_headroom(uint64_t chunk, bool index, bool indexFloorOn) {
    return (index && indexFloorOn) ? 2 * chunk : 512 * MiB;
}
/* [F4 lane-GUI 12-20, Muddy's] true = carving one more chunk (the carvedN+1-th this tick) keeps the index pool's net
 * resident at or above its initial commit. Off = always true (0.7.3 behaviour). */
inline bool index_keeps_initial(uint64_t residentNet, uint32_t carvedN, uint64_t chunk, uint64_t initialCap, bool on) {
    if (!on) return true;
    const uint64_t take = static_cast<uint64_t>(carvedN + 1u) * chunk;
    return residentNet >= take && residentNet - take >= initialCap;
}
/* [ATLAS-1b(b) lane M 10-03, Envy 08:3x] the unbind HOLD. loading = the first `grace` x 2 frames of a session, `grace`
 * frames after the last arrival quiesce, or assets in flight. hold = rule on, loading, and NOT over budget (over budget
 * releases exactly as before). */
inline bool loading_now(uint64_t frame, uint64_t arrivalFrame, uint64_t grace, bool assetsLoading) {
    return frame < 2 * grace || (arrivalFrame != 0 && frame < arrivalFrame + grace) || assetsLoading;
}
inline bool hold_unbind(bool ruleOn, bool loading, bool overBudget) { return ruleOn && loading && !overBudget; }
/* PHASE 2's after-carve test: carving one more chunk (carvedSoFar already carved this tick) keeps bound pressure <= 75 %,
 * with keepB bytes reserved on top (0 = the test as it always was). effUsed / effCap = bound used / bound capacity, both
 * net of quarantined placeholders. */
inline bool carve_within_75(uint64_t effUsed, uint64_t effCap, uint64_t chunk, uint32_t carvedSoFar, uint64_t keepB) {
    const uint64_t take = static_cast<uint64_t>(carvedSoFar + 1) * chunk + keepB;
    return effCap > take && effUsed * 100 <= (effCap - take) * 75;
}
/* [IDXKEEP lane-CLOUD 10-25, Envy [d90ba2] 21:18] while loading, the INDEX pool reserves ONE chunk in the after-carve test
 * (keepB = chunk). A shift of exactly one chunk means: under any (used, loading) history the Index pool stays bound at
 * most one chunk above what the old test leaves (selftest: randomized trajectories, |kept - old| in {0, chunk}). It yields
 * (the old test runs) once used + chunk > budget, or with no governor reading (budget 0). Vertex is untouched.
 * Opt-out OPENGIRL_ATLAS_INDEX_LOAD_KEEP=0. */
inline bool over_keep_line(uint64_t usedMB, uint64_t budgetMB, uint64_t chunk) {
    return budgetMB == 0 || usedMB * MiB + chunk > budgetMB * MiB;
}
inline bool index_load_keep(bool on, bool loading, bool overKeepLine) { return on && loading && !overKeepLine; }
}  // namespace atlas_release
