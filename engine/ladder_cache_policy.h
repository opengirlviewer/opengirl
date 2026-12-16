#pragma once
/* ladder_cache_policy.h -- lane M 10-03 (Envy ruling 01:5x, M stack): SIZE and EVICTION policy of the ladder disk cache,
 * as pure functions so the QC selftest (tests/ladder_cache_policy_test.cpp) runs the exact code ladder_pool.cpp runs.
 *
 * CAP: 8 GiB by default, clamped at startup to <= 10 % of the cache volume's FREE space (floor min(2 GiB, free/10)). Re-gate 6's
 * warm block measured why: the old fixed 2 GiB cap is smaller than ONE venue's ladder set (TestVenue: 4,817 ladders = 2.57 GB,
 * ~3 GB complete), so every start pruned ~1,300 ladders and every visit rebuilt ~480 of them (~270 s of builder CPU per
 * 5-minute visit). OPENGIRL_LADDER_CACHE_MB (>= 16) sets an explicit cap in MiB.
 * EVICTION: least-recently USED first (every cache hit touches the entry's mtime), down to 90 % of the cap, run at pool
 * start and, [N5] since 10-16, again mid-session whenever installs pass the cap (mid_due / mid_next_at below); an entry used
 * in THIS session (lastUse >= sessionStart) is never evicted, at start or mid-session. */
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <numeric>
#include <string>
#include <vector>

namespace ladder_cache {
constexpr uint64_t kMiB = 1048576ull;
constexpr uint64_t kGiB = 1024ull * kMiB;
constexpr uint64_t kDefaultCap = 8ull * kGiB;
constexpr uint64_t kFloor = 2ull * kGiB;

/* envMB <= 0 = no explicit cap (size-aware default). [SATDEC fix #2, review B1] the cap never exceeds 10 % of the free
 * space: the 2 GiB floor is min(2 GiB, free / 10), so a nearly full disk gets a small cache, never a 2 GiB one. freeDiskBytes
 * 0 = unknown (the space query failed): the 2 GiB floor, as before. The write-time disk floor is ladder_pool.cpp diskLow. */
inline uint64_t cap_bytes(uint64_t freeDiskBytes, int64_t envMB) {
    if (envMB >= 16) return uint64_t(envMB) * kMiB;
    if (freeDiskBytes == 0) return kFloor;
    return std::max(std::min(kDefaultCap, freeDiskBytes / 10), std::min(kFloor, freeDiskBytes / 10));
}
/* [SATDEC fix #2, review B1] pending spills (raw asset bytes awaiting a build) kept at pool start: oldest removed first. */
constexpr uint64_t kPendingCap = 1ull * kGiB;

struct Entry { int64_t lastUse; uint64_t bytes; };

/* The entries to evict, in eviction order (least recently used first), until the total is <= 90 % of the cap. Entries
 * with lastUse >= sessionStart are pinned: never evicted, even if the target cannot be met. Ties keep input order. */
inline std::vector<size_t> evict_order(const std::vector<Entry>& es, uint64_t cap, int64_t sessionStart) {
    uint64_t total = 0;
    for (const Entry& e : es) total += e.bytes;
    std::vector<size_t> out;
    if (total <= cap) return out;
    std::vector<size_t> idx(es.size());
    std::iota(idx.begin(), idx.end(), size_t(0));
    std::stable_sort(idx.begin(), idx.end(), [&es](size_t a, size_t b) { return es[a].lastUse < es[b].lastUse; });
    const uint64_t target = cap / 10 * 9;
    for (size_t i : idx) {
        if (total <= target) break;
        if (es[i].lastUse >= sessionStart) break;   /* sorted by lastUse: every later entry is pinned too */
        out.push_back(i);
        total -= es[i].bytes;
    }
    return out;
}

/* [N5 MID-SESSION CAP, review N5] the writer's trigger: the install that takes the .ldr total past nextAt runs the pass
 * (evict_order, this session pinned). nextAt is the cap; after a pass that could not get under the cap (only this session's
 * entries left) it is kMidStep past what remained, so such a session rescans once per 64 MiB installed, not per install. */
constexpr uint64_t kMidStep = 64ull * kMiB;
inline bool mid_due(uint64_t total, uint64_t nextAt) { return total > nextAt; }
inline uint64_t mid_next_at(uint64_t cap, uint64_t totalAfterPass) {
    return totalAfterPass <= cap ? cap : totalAfterPass + kMidStep;
}
/* [FF F4] bytes leaving the disk in the writer's count: a FINAL replacing its own PREVIEW (counted at its write), or a dropped
 * preview (F8). Saturating: a mid pass may have re-synced the count to a scan in between. On either side of such a scan,
 * preview P then final F nets the count to the disk's change exactly. */
inline uint64_t uncount(uint64_t total, uint64_t bytes) { return total - (bytes < total ? bytes : total); }
/* [P2 free-disk guard] The cache volume's reserve: max(2 GiB, min(5 % of the volume, 10 GiB)) -- the same rule as
 * Viewer.DiskCacheCap.reserveBytesFor on the Haskell side. ladder_pool's write floor and tam_bc7_cache's writer both
 * call it (the BC7 tier is linked without ladder_pool.cpp in the tam-shutdown selftest, so the RULE lives here). */
inline uint64_t disk_reserve_bytes(uint64_t volumeBytes) {
    return std::max<uint64_t>(kFloor, std::min<uint64_t>(volumeBytes / 20, 10ull * kGiB));
}
inline bool disk_low(uint64_t availableBytes, uint64_t volumeBytes) { return availableBytes < disk_reserve_bytes(volumeBytes); }

/* [P2 rider] OPENGIRL_CACHE_RESERVE_GB, the override the Haskell guard reads (Viewer.DiskCacheCap.parseReserveGB), now read
 * by the engine's two writers too. Unset = the volume rule above; a non-negative number of GiB = that many bytes, 0 = the
 * guard is OFF; anything else = the volume rule, said loudly -- never the guard silently removed. The grammar is the decimal
 * subset of Haskell's Double read: surrounding whitespace, optional '-', digits, optional '.' digits, optional e/E [+-]
 * digits ("-0" = 0, as in Haskell). Haskell forms outside it (parentheses, hex, Infinity, "- 0") are malformed here, so
 * they take the volume rule, loudly. Rounding ties to even like Haskell's round; past 2^64 bytes it clamps (always low). */
struct ReserveOverride {
    enum Kind { Unset, Bytes, Malformed } kind;
    uint64_t bytes;   /* Kind Bytes only; 0 = the guard is OFF */
};
inline ReserveOverride parse_reserve_gb(const char* s) {
    const ReserveOverride bad{ReserveOverride::Malformed, 0};
    if (s == nullptr) return ReserveOverride{ReserveOverride::Unset, 0};
    auto ws = [](char c) { return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v'; };
    auto digit = [](char c) { return c >= '0' && c <= '9'; };
    const char* p = s;
    while (ws(*p)) ++p;
    const char* b = p;
    if (*p == '-') ++p;
    if (!digit(*p)) return bad;
    while (digit(*p)) ++p;
    if (*p == '.') { ++p; if (!digit(*p)) return bad; while (digit(*p)) ++p; }
    if (*p == 'e' || *p == 'E') { ++p; if (*p == '+' || *p == '-') ++p; if (!digit(*p)) return bad; while (digit(*p)) ++p; }
    const char* e = p;
    while (ws(*p)) ++p;
    if (*p != '\0') return bad;
    const std::string num(b, e);
    char* end = nullptr;
    const double v = std::strtod(num.c_str(), &end);
    if (end != num.c_str() + num.size()) return bad;   /* a locale without '.' stops strtod early: malformed, loudly */
    if (!(v >= 0)) return bad;
    const double x = std::nearbyint(v * double(kGiB));  /* the default FE_TONEAREST: ties to even */
    if (!(x < 18446744073709551616.0)) return ReserveOverride{ReserveOverride::Bytes, UINT64_MAX};
    return ReserveOverride{ReserveOverride::Bytes, uint64_t(x)};
}
inline uint64_t disk_reserve_bytes(uint64_t volumeBytes, const ReserveOverride& o) {
    return o.kind == ReserveOverride::Bytes ? o.bytes : disk_reserve_bytes(volumeBytes);
}
inline bool disk_low(uint64_t availableBytes, uint64_t volumeBytes, const ReserveOverride& o) {
    return availableBytes < disk_reserve_bytes(volumeBytes, o);
}
/* [PARK] (Envy READ 5BEB3660, 2026-11-21) the CLEAR side of the floor, with hysteresis: cache writes the floor refused and
 * parked come back only once free >= reserve + 256 MiB, so a volume hovering at the reserve does not park / unpark every
 * second. Refusing still uses disk_low above (unchanged). Reserve OFF (0) = always clear. */
constexpr uint64_t kClearHysteresisBytes = 256ull * 1024ull * 1024ull;   /* 256 MiB */
inline bool disk_clear(uint64_t availableBytes, uint64_t volumeBytes, const ReserveOverride& o) {
    const uint64_t r = disk_reserve_bytes(volumeBytes, o);
    if (r == 0) return true;
    return availableBytes >= r && availableBytes - r >= kClearHysteresisBytes;
}
/* The process's override, read ONCE (a thread-safe static shared by both writers) and said in one [CACHE-RESERVE] line,
 * the WARNING first when malformed -- the same wording as the Haskell side's [DISKCAP] lines. */
inline const ReserveOverride& env_reserve_override() {
    static const ReserveOverride s_o = [] {
        const char* raw = og_getenv("OPENGIRL_CACHE_RESERVE_GB");
        const ReserveOverride o = parse_reserve_gb(raw);
        if (o.kind == ReserveOverride::Malformed)
            std::fprintf(stdout, "[CACHE-RESERVE] WARNING: OPENGIRL_CACHE_RESERVE_GB=\"%.64s\" is not a non-negative number - using the"
                         " volume rule. A malformed value must not silently remove the free-disk guard.\n", raw);
        if (o.kind == ReserveOverride::Bytes && o.bytes == 0)
            std::fprintf(stdout, "[CACHE-RESERVE] engine free-disk reserve: OFF (OPENGIRL_CACHE_RESERVE_GB=0)\n");
        else if (o.kind == ReserveOverride::Bytes)
            std::fprintf(stdout, "[CACHE-RESERVE] engine free-disk reserve: %.2f GB (OPENGIRL_CACHE_RESERVE_GB)\n",
                         double(o.bytes) / double(kGiB));
        else
            std::fprintf(stdout, "[CACHE-RESERVE] engine free-disk reserve: max(2 GiB, min(5 %% of the volume, 10 GiB))\n");
        std::fflush(stdout);
        return o;
    }();
    return s_o;
}
}  // namespace ladder_cache
