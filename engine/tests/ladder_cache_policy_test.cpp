// ladder_cache_policy_test.cpp -- QC selftest of engine/ladder_cache_policy.h (lane M 10-03, Envy ruling 01:5x):
// clamp math, eviction order (LRU by last use, not by write order), the session pin, and a NEGCTL that the old policy
// (oldest-WRITTEN first) evicts a just-used ladder this policy keeps. Prints PASS ... and exits 0, else exits nonzero.
#include "ladder_cache_policy.h"
#include <cstdio>
#include <random>
#undef NDEBUG
using namespace ladder_cache;
int main() {
    // (1) clamp math
    if (cap_bytes(1000ull * kGiB, 0) != kDefaultCap) return 1;          // plenty of disk -> 8 GiB
    if (cap_bytes(50ull * kGiB, 0) != 5ull * kGiB) return 2;            // 10 % of 50 GiB
    if (cap_bytes(10ull * kGiB, 0) != 1ull * kGiB) return 3;            // 10 % = 1 GiB: never above free/10 (fix #2 B1)
    if (cap_bytes(0, 0) != kFloor) return 4;                            // unknown free space -> floor
    if (cap_bytes(1000ull * kGiB, 4096) != 4ull * kGiB) return 5;       // explicit env cap
    if (cap_bytes(1000ull * kGiB, 15) != kDefaultCap) return 6;         // env below 16 MiB is ignored
    // (2) eviction order: LRU by last use, down to 90 % of the cap
    std::mt19937 rng(20261003);
    uint64_t orderChecks = 0;
    for (int t = 0; t < 2000; ++t) {
        const size_t n = 2 + rng() % 200;
        std::vector<Entry> es(n);
        uint64_t total = 0;
        for (auto& e : es) { e.lastUse = int64_t(rng() % 1000000); e.bytes = 1 + rng() % 4000000; total += e.bytes; }
        const uint64_t cap = 1 + rng() % (total + total / 2);
        const auto ev = evict_order(es, cap, INT64_MAX);
        uint64_t left = total; int64_t prev = INT64_MIN;
        std::vector<char> gone(n, 0);
        for (size_t i : ev) { if (es[i].lastUse < prev) return 7; prev = es[i].lastUse; left -= es[i].bytes; gone[i] = 1; }
        if (total > cap && left > cap / 10 * 9) return 8;                // the target is met when nothing is pinned
        if (total <= cap && !ev.empty()) return 9;                       // under the cap: nothing evicted
        for (size_t i = 0; i < n; ++i) if (!gone[i]) for (size_t j : ev) if (es[i].lastUse < es[j].lastUse) return 10;   // no kept entry is older than an evicted one
        ++orderChecks;
    }
    // (3) session pin: entries used this session are never evicted, even when the target cannot be met
    {
        std::vector<Entry> es = {{10, 100}, {20, 100}, {500, 100}, {600, 100}};
        const auto ev = evict_order(es, 50, 500);
        if (ev.size() != 2 || ev[0] != 0 || ev[1] != 1) return 11;
    }
    // (4) NEGCTL: ladder A written first but USED last (touched by a hit) is kept; the old oldest-WRITTEN-first policy
    //     would evict it first. Write order 0,1,2; last use: A=3 (hit), B=1, C=2.
    {
        std::vector<Entry> byUse = {{3, 100}, {1, 100}, {2, 100}};
        std::vector<Entry> byWrite = {{0, 100}, {1, 100}, {2, 100}};
        const auto a = evict_order(byUse, 200, INT64_MAX), b = evict_order(byWrite, 200, INT64_MAX);
        if (a.empty() || a[0] != 1) return 12;     // LRU-by-use evicts B first, keeps the just-used A
        if (b.empty() || b[0] != 0) return 13;     // the old policy would have evicted A
    }
    // (5) [N5] mid-session cap: the start pass leaves older sessions' entries up to 90 % of the cap; this session installs
    //     ladders (and hits some old ones, which pins them). Every install past mid_next_at runs the pass. HARD: no entry of
    //     this session is ever evicted; after a pass the total is <= 90 % of the cap unless only this session's entries are
    //     left; the end total is <= max(cap, this session's bytes + kMidStep). NEGCTL: start-only (no mid pass) ends over
    //     the cap in some trials with the same installs.
    uint64_t midPasses = 0, negOver = 0;
    for (int t = 0; t < 500; ++t) {
        const uint64_t cap = (64 + rng() % 4096) * kMiB;
        const int64_t sessionStart = 1000000;
        std::vector<Entry> es;
        std::vector<char> live;
        uint64_t total = 0;
        for (;;) {
            const uint64_t b = 1 + rng() % (2 * kMiB);
            if (total + b > cap / 10 * 9) break;
            es.push_back({int64_t(rng() % sessionStart), b}); live.push_back(1); total += b;
        }
        uint64_t nextAt = cap, startOnly = total;
        const int installs = 1 + int(rng() % 4000);
        for (int k = 0; k < installs; ++k) {
            const uint64_t b = 1 + rng() % (2 * kMiB);
            es.push_back({sessionStart + k, b}); live.push_back(1); total += b; startOnly += b;
            if (rng() % 8 == 0) { const size_t j = rng() % es.size(); if (live[j]) es[j].lastUse = sessionStart + k; }   // a hit
            if (!mid_due(total, nextAt)) continue;
            std::vector<Entry> view; std::vector<size_t> at;
            for (size_t i = 0; i < es.size(); ++i) if (live[i]) { view.push_back(es[i]); at.push_back(i); }
            for (size_t v : evict_order(view, cap, sessionStart)) {
                const size_t i = at[v];
                if (es[i].lastUse >= sessionStart) return 14;                // this session's entry evicted
                live[i] = 0; total -= es[i].bytes;
            }
            bool oldLeft = false;
            for (size_t i = 0; i < es.size(); ++i) if (live[i] && es[i].lastUse < sessionStart) oldLeft = true;
            if (total > cap / 10 * 9 && oldLeft) return 15;                  // over the target with an evictable entry left
            nextAt = mid_next_at(cap, total);
            ++midPasses;
        }
        uint64_t pinned = 0;
        for (size_t i = 0; i < es.size(); ++i) if (live[i] && es[i].lastUse >= sessionStart) pinned += es[i].bytes;
        if (total > std::max(cap, pinned + kMidStep)) return 16;
        if (startOnly > cap) ++negOver;
    }
    if (midPasses == 0 || negOver == 0) return 17;                           // the passes ran; start-only does pass the cap
    // (6) [FF F4 / F8] preview accounting: a PREVIEW is counted at its write; its FINAL takes the preview's bytes off and adds
    //     its own; a refused final drops the preview (off again); some finals never land (stranded). A re-sync scan (count =
    //     disk) may fall before the preview or between it and its fate. HARD: count == disk after every job. NEGCTL: the old
    //     accounting (previews never counted, finals +F) under-counts the disk in some trials (the stranded previews).
    if (uncount(5, 9) != 0 || uncount(9, 5) != 4) return 18;                  // saturating
    uint64_t pvJobs = 0, negUnder = 0;
    for (int t = 0; t < 500; ++t) {
        uint64_t disk = rng() % (64 * kMiB), cnt = disk, oldCnt = disk;
        const int jobs = 1 + int(rng() % 300);
        for (int k = 0; k < jobs; ++k) {
            const uint64_t P = 1 + rng() % (2 * kMiB), F = 1 + rng() % (2 * kMiB);
            if (rng() % 8 == 0) { cnt = disk; oldCnt = disk; }                 // a scan before the preview
            disk += P; cnt += P;                                              // the preview lands, counted at its write
            if (rng() % 4 == 0) { cnt = disk; oldCnt = disk; }                 // a scan between the preview and its fate
            const unsigned fate = rng() % 10;
            if (fate < 7) { disk = disk - P + F; cnt = uncount(cnt, P) + F; oldCnt += F; }   // the final replaces it
            else if (fate < 8) { disk -= P; cnt = uncount(cnt, P); }                         // refused: the preview dropped
            // else stranded: the preview stays on disk, counted
            if (cnt != disk) return 19;
            ++pvJobs;
        }
        if (oldCnt < disk) ++negUnder;
    }
    if (negUnder == 0) return 20;
    // [P2 free-disk guard] the shared reserve rule: max(2 GiB, min(5 % of the volume, 10 GiB)).
    if (disk_reserve_bytes(256ull * kGiB) != 10ull * kGiB) return 21;   // 12.8 GiB -> the 10 GiB clamp
    if (disk_reserve_bytes(120ull * kGiB) != 6ull * kGiB) return 22;    // 5 % of 120 GiB
    if (disk_reserve_bytes(20ull * kGiB) != kFloor) return 23;          // 1 GiB -> the 2 GiB floor
    if (!disk_low(6ull * kGiB - 1, 120ull * kGiB) || disk_low(6ull * kGiB, 120ull * kGiB)) return 24;   // strict "under"
    // [P2 rider] OPENGIRL_CACHE_RESERVE_GB in the engine: the Haskell parseReserveGB rule.
    const ReserveOverride unset = parse_reserve_gb(nullptr);                                     // unset = the volume rule
    if (unset.kind != ReserveOverride::Unset || disk_reserve_bytes(120ull * kGiB, unset) != 6ull * kGiB) return 25;
    if (disk_low(6ull * kGiB - 1, 120ull * kGiB, unset) != disk_low(6ull * kGiB - 1, 120ull * kGiB)) return 25;
    const ReserveOverride off = parse_reserve_gb("0");                                           // 0 = the guard is OFF
    if (off.kind != ReserveOverride::Bytes || off.bytes != 0 || disk_low(0, 120ull * kGiB, off)) return 26;
    const ReserveOverride five = parse_reserve_gb("5");                                          // 5 GiB, volume ignored
    if (five.kind != ReserveOverride::Bytes || disk_reserve_bytes(1000ull * kGiB, five) != 5ull * kGiB) return 27;
    if (!disk_low(5ull * kGiB - 1, 1000ull * kGiB, five) || disk_low(5ull * kGiB, 1000ull * kGiB, five)) return 27;
    const char* malformed[] = {"abc", "-1", "-0.5", "", " ", "5.", ".5", "+5", "5e", "0x10", "Infinity", "NaN", "(5)", "- 0",
                               "5 GB", "1,5", "5GB"};
    int negDrop = 0, nMal = 0;
    for (const char* m : malformed) {                                                            // the rule, never OFF
        const ReserveOverride o = parse_reserve_gb(m);
        if (o.kind != ReserveOverride::Malformed || disk_reserve_bytes(120ull * kGiB, o) != 6ull * kGiB) return 28;
        if (std::atof(m) <= 0) ++negDrop;   // NEGCTL: a naive atof reading turns these into reserve 0 = the guard OFF
        ++nMal;
    }
    if (negDrop == 0) return 28;
    struct Ok { const char* s; uint64_t bytes; };
    const Ok oks[] = {{" 2.5 ", 5ull * kGiB / 2}, {"1e1", 10ull * kGiB}, {"1E+1", 10ull * kGiB}, {"100e-2", kGiB},
                      {"007", 7ull * kGiB}, {"-0", 0}, {"\t3\n", 3ull * kGiB},
                      {"4.656612873077392578125e-10", 0},     // 0.5 byte: ties to even -> 0, as Haskell's round
                      {"1.3969838619232177734375e-9", 2}};    // 1.5 bytes -> 2
    for (const Ok& k : oks) {
        const ReserveOverride o = parse_reserve_gb(k.s);
        if (o.kind != ReserveOverride::Bytes || o.bytes != k.bytes) return 29;
    }
    const ReserveOverride huge = parse_reserve_gb("1e30");                                       // past 2^64 bytes: clamps
    if (huge.kind != ReserveOverride::Bytes || huge.bytes != UINT64_MAX || !disk_low(1000ull * kGiB, 1000ull * kGiB, huge)) return 30;
    std::printf("PASS clamp=6 orderChecks=%llu sessionPin=PASS negctl(writeOrderEvictsUsed)=PASS midSession=PASS midPasses=%llu "
                "negctl(startOnlyOverCap)=%llu/500 previewCount=PASS jobs=%llu negctl(previewsUncounted)=%llu/500 "
                "reserveEnv=PASS negctl(atofDropsGuard)=%d/%d\n",
                (unsigned long long)orderChecks, (unsigned long long)midPasses, (unsigned long long)negOver,
                (unsigned long long)pvJobs, (unsigned long long)negUnder, negDrop, nMal);
    return 0;
}
