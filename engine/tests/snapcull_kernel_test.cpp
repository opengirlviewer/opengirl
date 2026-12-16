/* snapcull_kernel_test.cpp — SNAPCULL-MT kernel: standalone correctness harness.
 *
 * Links job_system.cpp with stub ledger symbols (the jobsys_j1_test pattern) — no Vulkan,
 * no engine init. Drives snapCullChunked with synthetic predicates and proves:
 *
 *   T1  COVERAGE: every index in [0,count) is decided EXACTLY once, for every interesting
 *       count (0, 1, cutoff-1, cutoff, cutoff+1, odd/prime sizes, 65535) — i.e. the chunk
 *       partition neither drops nor double-visits an index.
 *   T2  SEQUENCE IDENTITY: the decision array equals a serial loop's byte-for-byte, and the
 *       consumer-style in-order scan (push lid where decision==member) yields the SAME member
 *       sequence as the serial push loop — the ordered-stitch property the in-viewer oracle
 *       relies on ([FRUSTWALK-ORACLE] memcmp).
 *   T3  CUTOFF ARM: counts below the cutoff run the same predicate serially (by construction)
 *       and still satisfy T1/T2.
 *   T4  RE-USE: the decision vector is reused across calls of decreasing/increasing counts
 *       without stale bytes leaking into the scanned prefix (the kernel resizes up only;
 *       the consumer scans exactly [0,count)).
 *
 * Partition independence: the kernel writes disjoint index ranges, so its output does not
 * depend on the worker count — the pool's actual size (pool_sizing) is whatever this box
 * has; T1/T2 hold for any partition by construction and this harness exercises the real
 * partition at the real size.
 *
 * Build (ghcup clang, from the worktree root):
 *   clang++ -O2 -std=gnu++17 -Iengine engine/tests/snapcull_kernel_test.cpp engine/job_system.cpp \
 *           -o engine/build_BoxName/snapcull-kernel-test.exe
 */

#include "../snap_cull_kernel.h"

#include <atomic>
#include <cstdio>
#include <cstring>
#include <vector>

// ---- stub ledger (job_system.cpp references these) ------------------------
void     ThreadLedger_RegisterThisThread(const char*) {}
uint64_t ThreadLedger_ThreadCycles() { return 0; }
void     ThreadLedger_JobAccum(const char*, uint64_t, uint32_t) {}
bool     ThreadLedger_JobAccountingEnabled() { return false; }

static int g_pass = 0, g_fail = 0;
#define CHECK(cond, msg) do { \
    if (cond) { ++g_pass; } \
    else { ++g_fail; std::fprintf(stderr, "  FAIL (line %d): %s\n", __LINE__, msg); } \
} while (0)

/* Synthetic predicate: a cheap integer hash → codes {0 reject, 1 member, 2 undecided, 3 skip}
 * with a member-heavy mix, so the member sequence is long and order-sensitive. */
static inline uint8_t synthDecide(size_t i) {
    uint64_t x = (uint64_t)i * 0x9E3779B97F4A7C15ull;
    x ^= x >> 29; x *= 0xBF58476D1CE4E5B9ull; x ^= x >> 32;
    const unsigned r = (unsigned)(x & 15u);
    if (r < 7)  return 1;        /* member */
    if (r < 13) return 0;        /* reject */
    if (r < 15) return 2;        /* undecided */
    return 3;                    /* skip (avatar) */
}

static void runCase(size_t count, size_t cutoff, std::vector<uint8_t>& dec) {
    /* T1 coverage: count visits per index through an atomic side table (workers only
     * read it in the sense that they increment their own index's slot). */
    std::vector<std::atomic<uint32_t>> visits(count ? count : 1);
    for (auto& v : visits) v.store(0);
    auto decide = [&](size_t i) -> uint8_t {
        visits[i].fetch_add(1, std::memory_order_relaxed);
        return synthDecide(i);
    };
    snapCullChunked(count, dec, decide, "snapcull-test", cutoff);

    bool coverOk = true;
    for (size_t i = 0; i < count; i++) if (visits[i].load() != 1) { coverOk = false; break; }
    CHECK(coverOk, "T1 coverage: every index decided exactly once");

    /* T2 sequence identity vs a serial loop */
    std::vector<uint8_t> ref(count);
    for (size_t i = 0; i < count; i++) ref[i] = synthDecide(i);
    CHECK(dec.size() >= count, "T2 decision vector sized to count");
    CHECK(count == 0 || std::memcmp(dec.data(), ref.data(), count) == 0,
          "T2 decision bytes byte-identical to the serial loop");
    std::vector<uint32_t> memMt, memSer;
    for (size_t i = 0; i < count; i++) { if (dec[i] == 1) memMt.push_back((uint32_t)i); }
    for (size_t i = 0; i < count; i++) { if (ref[i] == 1) memSer.push_back((uint32_t)i); }
    CHECK(memMt.size() == memSer.size() &&
          (memMt.empty() || std::memcmp(memMt.data(), memSer.data(),
                                        memMt.size() * sizeof(uint32_t)) == 0),
          "T2 in-order member scan equals the serial push sequence");
}

int main() {
    std::vector<uint8_t> dec;
    const size_t cutoff = kSnapCullDefaultCutoff;
    const size_t counts[] = { 0, 1, 2, cutoff - 1, cutoff, cutoff + 1, 257, 1000, 1009,
                              4097, 9973, 20000, 30011, 65535 };
    for (size_t c : counts) runCase(c, cutoff, dec);           /* T1/T2/T3 across counts */
    runCase(20000, cutoff, dec);                                /* T4: reuse, large  */
    runCase(300,   cutoff, dec);                                /* T4: reuse, shrink */
    runCase(65535, cutoff, dec);                                /* T4: reuse, grow   */
    runCase(4096, 2, dec);                                      /* cutoff 2: always parallel */
    runCase(4096, 1u << 20, dec);                               /* huge cutoff: serial arm */
    std::printf("snapcull-kernel-test: passed=%d failed=%d\n", g_pass, g_fail);
    return g_fail == 0 ? 0 : 1;
}
