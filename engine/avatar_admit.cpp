/* AV-ADM (lane-HPSCENE 2026-11-19). Contract, PIN class and row layout: avatar_admit.h. */
#include "avatar_admit.h"
#include "mesh_cache.h"     /* mesh_resolved_mask_impl: the resolved predicate, one g_live_mesh_mutex hold */
#include "draw_builder.h"   /* engine_fp_contains: binary search over g_fpMids (render thread) */
#include <algorithm>
#include <array>
#include <cstring>
#include <vector>

namespace {

using AvUuid = std::array<uint8_t, 16>;   /* bytewise order == Data.Set LLUUID order (ByteString Ord) */

struct AvadmTable {
    std::vector<uint32_t> lids;   /* strictly ascending */
    std::vector<uint32_t> off;    /* lids.size() + 1 offsets into parts */
    std::vector<uint8_t>  parts;  /* 16 B per part, each root's list in pushed order */
};

/* Render-thread-owned (PIN_RENDER). The fixture uses its own local table and scratch. */
AvadmTable            g_table;
std::vector<uint8_t>  g_gather;     /* requested roots' parts, request order, 16 B each */
std::vector<uint32_t> g_gStart;     /* per request: first gathered part index */
std::vector<uint32_t> g_gCount;     /* per request: part count */
std::vector<uint8_t>  g_resBits;
std::vector<uint8_t>  g_fpBits;
uint64_t g_pushes = 0, g_statsCalls = 0, g_partsTestedCum = 0;

/* Parse a push into t. NEGCTL=2 (flags & 2): drop the last part of every root that has parts. */
bool buildTable(AvadmTable& t, const uint32_t* lids, uint32_t nRoots, const uint32_t* counts,
                const uint8_t* parts, uint32_t nParts, uint32_t flags) {
    t.lids.clear(); t.off.clear(); t.parts.clear();
    t.off.push_back(0);
    if (nRoots && (!lids || !counts)) { t.off.assign(1, 0); return false; }
    uint64_t sum = 0;
    for (uint32_t k = 0; k < nRoots; ++k) {
        if (k && lids[k] <= lids[k - 1]) { t.lids.clear(); t.off.assign(1, 0); return false; }
        sum += counts[k];
    }
    if (sum != nParts || (nParts && !parts)) { t.lids.clear(); t.off.assign(1, 0); return false; }
    const bool drop = (flags & 2u) != 0;
    t.lids.assign(lids, lids + nRoots);
    t.parts.reserve(static_cast<size_t>(nParts) * 16);
    size_t src = 0;
    for (uint32_t k = 0; k < nRoots; ++k) {
        const uint32_t c = counts[k];
        const uint32_t keep = (drop && c > 0) ? c - 1 : c;
        if (keep) t.parts.insert(t.parts.end(), parts + src * 16, parts + (src + keep) * 16);
        src += c;
        t.off.push_back(static_cast<uint32_t>(t.parts.size() / 16));
    }
    return true;
}

/* Gather the requested roots' part ranges (request order) into gather / gStart / gCount. Returns the total. */
uint32_t gatherRequest(const AvadmTable& t, const uint32_t* lids, uint32_t n, std::vector<uint8_t>& gather,
                       std::vector<uint32_t>& gStart, std::vector<uint32_t>& gCount) {
    gather.clear(); gStart.assign(n, 0); gCount.assign(n, 0);
    uint32_t total = 0;
    for (uint32_t i = 0; i < n; ++i) {
        gStart[i] = total;
        auto it = std::lower_bound(t.lids.begin(), t.lids.end(), lids[i]);
        if (it == t.lids.end() || *it != lids[i]) continue;
        const size_t k = static_cast<size_t>(it - t.lids.begin());
        const uint32_t a = t.off[k], b = t.off[k + 1];
        gather.insert(gather.end(), t.parts.begin() + static_cast<size_t>(a) * 16,
                      t.parts.begin() + static_cast<size_t>(b) * 16);
        gCount[i] = b - a;
        total += b - a;
    }
    return total;
}

/* The per-root fold Haskell's mkCand does (AvatarResidency.hs, avadmRowRef): count, count resolved, any fp,
 * all fp. NEGCTL=1 (flags & 1): nRes + 1 on the first row with nParts > 0. */
void tally(uint32_t n, const std::vector<uint32_t>& gStart, const std::vector<uint32_t>& gCount,
           const uint8_t* resBits, const uint8_t* fpBits, uint32_t flags, uint32_t* outRows) {
    bool negDone = (flags & 1u) == 0;
    for (uint32_t i = 0; i < n; ++i) {
        const uint32_t s = gStart[i], c = gCount[i];
        uint32_t nRes = 0;
        bool anyFp = false, allFp = true;
        for (uint32_t j = s; j < s + c; ++j) {
            nRes += resBits[j] ? 1u : 0u;
            if (fpBits[j]) anyFp = true; else allFp = false;
        }
        if (!negDone && c > 0) { nRes += 1; negDone = true; }
        outRows[i * 4 + 0] = c;
        outRows[i * 4 + 1] = nRes;
        outRows[i * 4 + 2] = anyFp ? 1u : 0u;
        outRows[i * 4 + 3] = (c > 0 && allFp) ? 1u : 0u;
    }
}

bool inSorted(const std::vector<AvUuid>& set, const uint8_t* u) {
    AvUuid k;
    std::memcpy(k.data(), u, 16);
    return std::binary_search(set.begin(), set.end(), k);
}

std::vector<AvUuid> sortedSet(const uint8_t* keys, uint32_t n) {
    std::vector<AvUuid> v(n);
    for (uint32_t i = 0; i < n; ++i) std::memcpy(v[i].data(), keys + static_cast<size_t>(i) * 16, 16);
    std::sort(v.begin(), v.end());
    v.erase(std::unique(v.begin(), v.end()), v.end());
    return v;
}

}  // namespace

extern "C" {

RENDERER_API uint32_t engine_avadm_push(const uint32_t* lids, uint32_t nRoots, const uint32_t* counts,
                                        const uint8_t* parts, uint32_t nParts, uint32_t flags) {
    ++g_pushes;
    if (!buildTable(g_table, lids, nRoots, counts, parts, nParts, flags)) return 0xFFFFFFFFu;
    return static_cast<uint32_t>(g_table.parts.size() / 16);
}

RENDERER_API uint32_t engine_avadm_stats(const uint32_t* lids, uint32_t n, uint32_t flags, uint32_t* outRows) {
    ++g_statsCalls;
    if (!outRows || n == 0 || !lids) return 0;
    const uint32_t total = gatherRequest(g_table, lids, n, g_gather, g_gStart, g_gCount);
    g_resBits.assign(total, 0);
    g_fpBits.assign(total, 0);
    if (total) {
        mesh_resolved_mask_impl(g_gather.data(), total, g_resBits.data());
        for (uint32_t j = 0; j < total; ++j)
            g_fpBits[j] = engine_fp_contains(g_gather.data() + static_cast<size_t>(j) * 16) ? 1u : 0u;
    }
    tally(n, g_gStart, g_gCount, g_resBits.data(), g_fpBits.data(), flags, outRows);
    g_partsTestedCum += total;
    return total;
}

RENDERER_API uint32_t engine_avadm_part_bits(const uint8_t* uuids, uint32_t n, uint8_t* outBits) {
    if (!uuids || !outBits || n == 0) return 0;
    mesh_resolved_mask_impl(uuids, n, outBits);   /* bit 0 */
    for (uint32_t j = 0; j < n; ++j)
        if (engine_fp_contains(uuids + static_cast<size_t>(j) * 16)) outBits[j] |= 2u;
    return n;
}

RENDERER_API uint32_t engine_avadm_fixture(const uint32_t* lids, uint32_t nRoots, const uint32_t* counts,
                                           const uint8_t* parts, uint32_t nParts,
                                           const uint32_t* reqLids, uint32_t nReq,
                                           const uint8_t* resSet, uint32_t nResSet,
                                           const uint8_t* fpSet, uint32_t nFpSet,
                                           uint32_t flags, uint32_t* outRows) {
    AvadmTable t;
    if (!buildTable(t, lids, nRoots, counts, parts, nParts, flags)) return 0xFFFFFFFFu;
    if (!outRows || nReq == 0 || !reqLids) return 0;
    std::vector<uint8_t> gather;
    std::vector<uint32_t> gStart, gCount;
    const uint32_t total = gatherRequest(t, reqLids, nReq, gather, gStart, gCount);
    const std::vector<AvUuid> res = sortedSet(resSet, resSet ? nResSet : 0);
    const std::vector<AvUuid> fp  = sortedSet(fpSet, fpSet ? nFpSet : 0);
    std::vector<uint8_t> resBits(total, 0), fpBits(total, 0);
    for (uint32_t j = 0; j < total; ++j) {
        const uint8_t* u = gather.data() + static_cast<size_t>(j) * 16;
        resBits[j] = inSorted(res, u) ? 1u : 0u;
        fpBits[j]  = inSorted(fp, u) ? 1u : 0u;
    }
    tally(nReq, gStart, gCount, resBits.data(), fpBits.data(), flags, outRows);
    return total;
}

RENDERER_API void engine_avadm_counters(uint64_t* out4) {
    if (!out4) return;
    out4[0] = g_pushes;
    out4[1] = g_statsCalls;
    out4[2] = g_partsTestedCum;
    out4[3] = g_table.parts.size() / 16;
}

}  // extern "C"
