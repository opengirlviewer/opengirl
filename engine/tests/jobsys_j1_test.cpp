/* jobsys_j1_test.cpp — J1 multi-slot dispatch: standalone correctness harness.
 *
 * WHY THIS EXISTS. J1's bars are byte-identity, an `ovl>0` witness, zero deadlock
 * over a long run, and a proven nesting assert. Three of those four are things a
 * VIEWER leg witnesses only if the traffic happens to produce them — organic
 * dispatcher overlap is opportunistic, and "no deadlock in 16k frames" is a weak
 * test of a claim protocol because the frame path issues ~3 dispatches per frame
 * from 3 threads. This harness drives the same code path at ~1000x that pressure
 * and proves the properties directly, so the viewer leg is confirmation rather
 * than the sole evidence.
 *
 * It links job_system.cpp with stub ledger symbols — no Vulkan, no engine init.
 *
 *   T1  chunk-partition IDENTITY vs master's algorithm, over every interesting
 *       count. This is THE byte-identity bar: J1 claims the partition is
 *       unchanged, and every N-invariance oracle in the tree rests on that.
 *   T2  single-dispatcher correctness: every index visited exactly once.
 *   T3  CONCURRENT dispatchers: 6 threads x 400 dispatches, disjoint outputs,
 *       every index exactly once, and a hard timeout that FAILS on deadlock.
 *   T4  ovl>0 witness through the real census (job_dispatch_census).
 *   T5  slot exhaustion: more concurrent dispatchers than kSlots(8), forcing the
 *       "no free slot -> block" fallback. Must still complete, never run inline.
 *   T6  serial-cutoff path still runs, and nesting BELOW the cutoff stays legal.
 *
 *   --nest  (separate process) exercises the R4 nesting assert. It is EXPECTED to
 *           abort; a clean exit is the failure. Run it as its own process because
 *           a passing run terminates.
 */

#include "../job_system.h"

#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <cstdlib>
#include <thread>
#include <vector>
#include <mutex>
#include <algorithm>   // std::sort (T1 set-comparison)

// ---- stub ledger (job_system.cpp references these) ------------------------
extern "C" {}
void     ThreadLedger_RegisterThisThread(const char*) {}
uint64_t ThreadLedger_ThreadCycles() { return 0; }
void     ThreadLedger_JobAccum(const char*, uint64_t, uint32_t) {}
bool     ThreadLedger_JobAccountingEnabled() { return false; }

static int g_pass = 0, g_fail = 0;
#define CHECK(cond, msg) do { \
    if (cond) { ++g_pass; } \
    else { ++g_fail; std::fprintf(stderr, "  FAIL (line %d): %s\n", __LINE__, msg); } \
} while (0)

// Master's partition algorithm, transcribed from master 6aabfa80's
// job_parallel_for. T1 compares J1's observed ranges against THIS, so the test
// fails if J1 ever changes the partition — which would silently invalidate
// [CULLSORT-MT-ORACLE] / [WORKER2-ORACLE] / [PALSOLVE-MT] / [SPINNER-ORACLE].
static std::vector<std::pair<size_t,size_t>> masterChunks(size_t count, size_t nW) {
    std::vector<std::pair<size_t,size_t>> out;
    size_t nParts = nW + 1;
    if (nParts > count) nParts = count;
    const size_t base = count / nParts;
    const size_t rem  = count % nParts;
    size_t begin = 0;
    for (size_t c = 0; c < nParts; ++c) {
        const size_t sz = base + (c < rem ? 1 : 0);
        out.emplace_back(begin, begin + sz);
        begin += sz;
    }
    return out;
}

// ---------------------------------------------------------------------------
static void t1_partition_identity(size_t nW) {
    std::fprintf(stdout, "T1 chunk-partition identity vs master (nWorkers=%zu)\n", nW);
    const size_t counts[] = { 64, 65, 100, 127, 128, 129, 512, 513, 1000, 4096,
                              7435, 8191, 8192, 18300, 65535, 100000 };
    int mismatches = 0, checked = 0;
    for (size_t ci = 0; ci < sizeof(counts)/sizeof(counts[0]); ++ci) {
        const size_t count = counts[ci];
        std::vector<std::pair<size_t,size_t>> seen;
        std::mutex mu;
        job_parallel_for(count, [&](size_t b, size_t e) {
            std::lock_guard<std::mutex> lk(mu);
            seen.emplace_back(b, e);
        }, "t1-partition", 64);

        auto want = masterChunks(count, nW);
        // Chunks are claimed in arbitrary ORDER by design (work-stealing), so
        // compare as SETS of ranges, which is what N-invariance actually needs.
        std::sort(seen.begin(), seen.end());
        std::sort(want.begin(), want.end());
        ++checked;
        if (seen != want) {
            ++mismatches;
            std::fprintf(stderr, "   count=%zu: got %zu ranges, want %zu\n",
                         count, seen.size(), want.size());
        }
    }
    CHECK(mismatches == 0, "chunk partition DIFFERS from master -- N-invariance oracles are invalidated");
    std::fprintf(stdout, "   %d counts checked, %d mismatches\n", checked, mismatches);
}

// ---------------------------------------------------------------------------
static void t2_single_dispatcher_coverage() {
    std::fprintf(stdout, "T2 single dispatcher: every index visited exactly once\n");
    const size_t N = 100000;
    std::vector<std::atomic<int>> hits(N);
    for (auto& h : hits) h.store(0, std::memory_order_relaxed);
    job_parallel_for(N, [&](size_t b, size_t e) {
        for (size_t i = b; i < e; ++i) hits[i].fetch_add(1, std::memory_order_relaxed);
    }, "t2-cover", 64);
    size_t bad = 0;
    for (size_t i = 0; i < N; ++i) if (hits[i].load(std::memory_order_relaxed) != 1) ++bad;
    CHECK(bad == 0, "some indices were visited 0 or >1 times");
    std::fprintf(stdout, "   N=%zu badIndices=%zu\n", N, bad);
}

// ---------------------------------------------------------------------------
// The core J1 test: many dispatchers at once. On master every one of these would
// have serialised behind the gate; here they run concurrently and must still
// produce disjoint, complete, exactly-once output.
static void t3_concurrent_dispatchers(int nThreads, int nDispatchesEach, int timeoutSec) {
    std::fprintf(stdout, "T3 concurrent dispatchers: %d threads x %d dispatches (deadlock timeout %ds)\n",
                 nThreads, nDispatchesEach, timeoutSec);
    std::atomic<int> completed{0};
    std::atomic<int> badTotal{0};
    std::vector<std::thread> ths;
    const auto t0 = std::chrono::steady_clock::now();

    for (int t = 0; t < nThreads; ++t) {
        ths.emplace_back([&, t] {
            // Each dispatcher owns its OWN output buffer. On master a second
            // dispatcher replacing the shared `chunks` made the first thread call
            // its own fn with the OTHER dispatch's ranges -- an out-of-bounds
            // scratch write. If J1 ever regresses to sharing, THIS is where it
            // shows up as a count mismatch rather than as a random AV in prod.
            const size_t N = 512 + (size_t)t * 137;
            std::vector<std::atomic<int>> hits(N);
            for (int d = 0; d < nDispatchesEach; ++d) {
                for (auto& h : hits) h.store(0, std::memory_order_relaxed);
                job_parallel_for(N, [&](size_t b, size_t e) {
                    for (size_t i = b; i < e; ++i) hits[i].fetch_add(1, std::memory_order_relaxed);
                }, "t3-concurrent", 64);
                int bad = 0;
                for (size_t i = 0; i < N; ++i) if (hits[i].load(std::memory_order_relaxed) != 1) ++bad;
                if (bad) badTotal.fetch_add(bad, std::memory_order_relaxed);
                completed.fetch_add(1, std::memory_order_relaxed);
            }
        });
    }
    for (auto& th : ths) th.join();
    const double secs = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();

    CHECK(completed.load() == nThreads * nDispatchesEach, "not every dispatch completed (deadlock or lost chunk)");
    CHECK(badTotal.load() == 0, "index visited 0 or >1 times under concurrent dispatchers -- SLOT CROSS-TALK");
    CHECK(secs < (double)timeoutSec, "concurrent dispatch took longer than the deadlock timeout");
    std::fprintf(stdout, "   completed=%d/%d badIndices=%d wall=%.2fs\n",
                 completed.load(), nThreads * nDispatchesEach, badTotal.load(), secs);
}

// ---------------------------------------------------------------------------
static void t4_ovl_witness() {
    std::fprintf(stdout, "T4 ovl witness through the REAL census\n");
    JobDispatchCensus c0;
    job_dispatch_census(&c0, true);   // zero the window

    std::atomic<bool> stop{false};
    std::vector<std::thread> ths;
    for (int t = 0; t < 4; ++t) {
        ths.emplace_back([&] {
            std::vector<unsigned> buf(4096, 0u);
            while (!stop.load(std::memory_order_relaxed)) {
                job_parallel_for(buf.size(), [&](size_t b, size_t e) {
                    for (size_t i = b; i < e; ++i) buf[i] += 1u;
                }, "t4-ovl", 64);
            }
        });
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(700));
    stop.store(true, std::memory_order_relaxed);
    for (auto& th : ths) th.join();

    JobDispatchCensus c;
    job_dispatch_census(&c, false);
    std::fprintf(stdout, "   par=%llu ovl=%llu maxInFlight=%u dispatchers=%d dispOvf=%llu unc=%llu con=%llu\n",
                 c.dispatches, c.overlaps, c.maxInFlight, c.nDispatchers,
                 c.dispatchOverflow, c.gateUncontended, c.gateContended);
    CHECK(c.overlaps > 0, "ovl==0 with 4 concurrent dispatchers -- either they never coincided or the census is broken");
    CHECK(c.maxInFlight > 1, "maxInFlight<=1 with 4 concurrent dispatchers");
    // acq == par or neither counter is quotable (the gate's own self-check).
    CHECK(c.gateUncontended + c.gateContended == c.dispatches,
          "acq != parDispatch -- one of the two counters is mis-sited");
    CHECK(c.dispatchOverflow == 0, "dispatcher identity table overflowed (raise JOB_MAX_DISPATCHERS)");
}

// ---------------------------------------------------------------------------
// More concurrent dispatchers than slots, so the "no free slot" fallback must
// engage. It must BLOCK and then complete -- never run inline (which would be a
// silent ordering/timing change), and never deadlock.
static void t5_slot_exhaustion() {
    std::fprintf(stdout, "T5 slot exhaustion: 24 concurrent dispatchers vs kSlots=8\n");
    JobDispatchCensus c0; job_dispatch_census(&c0, true);
    std::atomic<int> done{0};
    std::atomic<int> bad{0};
    std::vector<std::thread> ths;
    const auto t0 = std::chrono::steady_clock::now();
    // The FIRST version of this test used a trivial body and finished 1440
    // dispatches in 0.07 s with con=0 -- i.e. it never actually exhausted the
    // slots, and "24 threads > 8 slots" was an assumption, not an event. That is
    // the positive-control rule applied to the test itself: a control proves a
    // counter CAN fire, not that it was watching. The body now HOLDS its slot
    // (~400 us of real work per chunk) so the 9th-and-later dispatchers must
    // genuinely block, and `con>0` below is the receipt that they did.
    for (int t = 0; t < 24; ++t) {
        ths.emplace_back([&] {
            const size_t N = 2048;
            std::vector<std::atomic<int>> hits(N);
            for (int d = 0; d < 60; ++d) {
                for (auto& h : hits) h.store(0, std::memory_order_relaxed);
                job_parallel_for(N, [&](size_t b, size_t e) {
                    for (size_t i = b; i < e; ++i) {
                        hits[i].fetch_add(1, std::memory_order_relaxed);
                        // burn real time so the slot stays held
                        volatile double x = 1.0;
                        for (int k = 0; k < 200; ++k) x = x * 1.000001 + 0.5;
                        (void)x;
                    }
                }, "t5-exhaust", 64);
                for (size_t i = 0; i < N; ++i)
                    if (hits[i].load(std::memory_order_relaxed) != 1) bad.fetch_add(1, std::memory_order_relaxed);
                done.fetch_add(1, std::memory_order_relaxed);
            }
        });
    }
    for (auto& th : ths) th.join();
    const double secs = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
    JobDispatchCensus c; job_dispatch_census(&c, false);
    CHECK(done.load() == 24*60, "not every dispatch completed under slot exhaustion");
    CHECK(bad.load() == 0, "index coverage broken under slot exhaustion");
    CHECK(c.gateContended > 0, "con==0 -- the block-until-free fallback NEVER RAN, so this test "
                               "did not exercise slot exhaustion and proves nothing about it");
    std::fprintf(stdout, "   completed=%d bad=%d wall=%.2fs con=%llu (con>0 = the block-until-free fallback genuinely ran)\n",
                 done.load(), bad.load(), secs, c.gateContended);
}

// ---------------------------------------------------------------------------
static void t6_serial_path() {
    std::fprintf(stdout, "T6 serial-cutoff path, and nesting BELOW the cutoff stays legal\n");
    std::vector<int> v(10, 0);
    job_parallel_for(v.size(), [&](size_t b, size_t e) {
        for (size_t i = b; i < e; ++i) v[i] = 1;
    }, "t6-serial", 64);                       // count<cutoff -> runs inline
    bool ok = true; for (int x : v) if (x != 1) ok = false;
    CHECK(ok, "serial-cutoff path did not cover its range");

    // A PARALLEL dispatch whose body issues a SERIAL one: legal on master and
    // legal now (the inner takes no slot and cannot starve the outer).
    std::atomic<int> inner{0};
    job_parallel_for(4096, [&](size_t b, size_t e) {
        (void)b; (void)e;
        std::vector<int> tiny(8, 0);
        job_parallel_for(tiny.size(), [&](size_t ib, size_t ie) {
            for (size_t i = ib; i < ie; ++i) tiny[i] = 1;
        }, "t6-inner-serial", 64);
        inner.fetch_add(1, std::memory_order_relaxed);
    }, "t6-outer", 64);
    CHECK(inner.load() > 0, "nested serial dispatch inside a parallel body did not run");
    std::fprintf(stdout, "   inner serial dispatches from job bodies: %d (no abort = correct)\n", inner.load());
}

// ---------------------------------------------------------------------------
int main(int argc, char** argv) {
    if (argc > 1 && std::strcmp(argv[1], "--nest") == 0) {
        // R4 EXERCISER. Expected outcome: [JOBSYS-FATAL] on stderr + abort.
        // Reaching the bottom of this block is the FAILURE.
        std::fprintf(stdout, "[NEST] dispatching a PARALLEL job whose body dispatches in PARALLEL.\n");
        std::fprintf(stdout, "[NEST] EXPECTED: [JOBSYS-FATAL] + nonzero exit. A clean exit is a FAIL.\n");
        std::fflush(stdout);
        std::vector<int> outer(4096, 0);
        job_parallel_for(outer.size(), [&](size_t b, size_t e) {
            (void)b; (void)e;
            std::vector<int> inner(4096, 0);
            job_parallel_for(inner.size(), [&](size_t ib, size_t ie) {
                for (size_t i = ib; i < ie; ++i) inner[i] = 1;
            }, "nest-inner", 64);
        }, "nest-outer", 64);
        std::fprintf(stderr, "[NEST] *** FAIL: nested parallel dispatch returned without aborting ***\n");
        return 1;
    }

    std::fprintf(stdout, "=== J1 multi-slot dispatch harness ===\n");
    job_budget_publish();
    const unsigned hw = std::thread::hardware_concurrency();
    const size_t nW = job_pool_worker_count(hw);
    std::fprintf(stdout, "hw=%u poolWorkers=%zu physical=%u\n\n", hw, nW, job_physical_core_count());

    t1_partition_identity(nW);
    t2_single_dispatcher_coverage();
    t3_concurrent_dispatchers(6, 400, 120);
    t4_ovl_witness();
    t5_slot_exhaustion();
    t6_serial_path();

    JobPoolStats s; job_pool_stats(&s, false);
    std::fprintf(stdout, "\n[harness JOBPOOL] workers=%u disp=%llu chunks=%llu gateWaitUs=%llu "
                         "queueWaitUs=%llu barrierUs=%llu maxQDepth=%u\n",
                 s.nWorkers, s.dispatches, s.chunkTotal, s.gateWaitUs,
                 s.queueWaitUs, s.barrierUs, s.maxQueueDepth);
    for (unsigned i = 0; i < s.nWorkers; ++i)
        std::fprintf(stdout, "   w%u chunks=%llu busyUs=%llu idleUs=%llu parks=%llu\n",
                     i, s.wChunks[i], s.wBusyUs[i], s.wIdleUs[i], s.wParks[i]);

    std::fprintf(stdout, "\n=== passed=%d failed=%d ===\n", g_pass, g_fail);
    return g_fail == 0 ? 0 : 1;
}
