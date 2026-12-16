#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "job_system.h"
#include "thread_ledger.h"   // per-job cycle accounting (directive ③ ledger)
#include "engthr_wait.h"     // [ENGTHR-WAIT] long-wait line (2026-12-13)

#include <thread>
#include <mutex>
#include <condition_variable>
#include <atomic>
#include <vector>
#include <cstdio>      // snprintf (thread naming)
#include <cstring>     // memset (census snapshot)
#include <exception>   // std::terminate (loud-abort on a throwing fn)
#include <cstdlib>     // getenv (stats opt-out + J1 positive controls)
#include <chrono>      // synth-ovl prober sleep

#if defined(_WIN32)
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  ifndef NOMINMAX
#    define NOMINMAX
#  endif
#  include <windows.h>   // GetCurrentThreadId, GetLogicalProcessorInformationEx
#endif

namespace {

// L0: dispatcher identity. GetCurrentThreadId() rather than std::this_thread::get_id()
// deliberately — the raw OS tid cross-references the `tid=` column of [THREAD-LEDGER]
// directly, so a dispatcher slot can be named from the same log without a second lookup.
inline unsigned int currentTid() {
#if defined(_WIN32)
    return static_cast<unsigned int>(::GetCurrentThreadId());
#else
    return 0u;
#endif
}

// ---------------------------------------------------------------------------
// L0 dispatcher-identity census (design §2.4).
//
// JOBSYS-1 2026-08-06 — THE CENSUS MOVED UPSTREAM OF THE DISPATCH GATE.
//
// The census used to be written inside the pool mutex (p->m) the dispatch already
// took, which cost nothing. But the dispatch gate added below is acquired BEFORE
// p->m, so leaving the census where it was would make it measure the gate's own
// output instead of the traffic: `g_inFlight` could never exceed 1 and `ovl` could
// never be non-zero, BY CONSTRUCTION. The parresolve report (§5/§8.3) called that
// out as a vacuous oracle and refused to read `ovl=0` as evidence. Rather than
// print the fields with a "(gated)" disclaimer — a number nobody can use — the
// counters now live under their OWN mutex, taken at FUNCTION ENTRY on the parallel
// path, i.e. UPSTREAM of the gate.
//
// WHAT THEY MEAN NOW: the in-flight window spans "arrived at the parallel path"
// through "barrier complete", INCLUDING time spent waiting for the gate. So
// `ovl > 0` means two dispatchers were inside job_parallel_for at the same time —
// which is EXACTLY the condition that would have corrupted the single dispatch
// slot without the gate. The census measures the hazard; the gate prevents it.
// That is the non-vacuous arrangement, and it is why `ovl` is now the evidence
// that the gate is load-bearing rather than decorative.
//
// COST: one extra uncontended mutex acquire/release per PARALLEL dispatch (the
// serial-cutoff path still takes nothing but a relaxed atomic). Parallel dispatches
// already take p->m twice and a condvar wait; one more short critical section is
// not measurable against that, and it buys a census that can still answer its
// question after the gate exists.
// ---------------------------------------------------------------------------
// J0(d): 8 -> 64. The rationale (observed 17 dispatchers, 16-byte slots, hot-path
// scan walks the REAL count not the clamp) is in job_system.h beside the constant.
constexpr int kMaxDispatchers = JOB_MAX_DISPATCHERS;

struct DispatcherSlot {
    unsigned int       tid   = 0;
    unsigned long long count = 0;
};

std::mutex         g_censusMu;               // guards EVERY counter below
DispatcherSlot     g_dispatchers[kMaxDispatchers];
int                g_nDispatchers  = 0;      // written under g_censusMu
unsigned long long g_dispatchTotal = 0;      // written under g_censusMu
unsigned long long g_overlapTotal  = 0;      // written under g_censusMu
unsigned int       g_inFlight      = 0;      // written under g_censusMu
unsigned int       g_maxInFlight   = 0;      // written under g_censusMu
// A bound without an overflow counter is the same silent clamp one size larger.
unsigned long long g_dispatchOverflow = 0;   // written under g_censusMu

// ---------------------------------------------------------------------------
// J0(c) — POOL SELF-MEASUREMENT. Unconditional accumulators; see job_system.h.
// ---------------------------------------------------------------------------

// QPC ticks. Raw ticks on the hot path (no division per chunk); converted to µs
// once, at snapshot time.
inline unsigned long long qpcTicks() {
#if defined(_WIN32)
    LARGE_INTEGER li;
    ::QueryPerformanceCounter(&li);
    return static_cast<unsigned long long>(li.QuadPart);
#else
    return 0ull;
#endif
}

inline double qpcTicksPerUs() {
    static double s_tpu = [] {
#if defined(_WIN32)
        LARGE_INTEGER f;
        if (::QueryPerformanceFrequency(&f) && f.QuadPart > 0)
            return static_cast<double>(f.QuadPart) / 1e6;
#endif
        return 0.0;   // 0 => "unavailable"; the snapshot reports 0 µs, never a fabricated one
    }();
    return s_tpu;
}

inline unsigned long long ticksToUs(unsigned long long t) {
    const double tpu = qpcTicksPerUs();
    return tpu > 0.0 ? static_cast<unsigned long long>(static_cast<double>(t) / tpu) : 0ull;
}

// Opt-OUT (CLAUDE.md: default-on). Its ONE purpose is the instrument-off A/B arm
// that tests J0's own falsifier — same binary, same DLL hash, both arms.
inline bool jobStatsEnabled() {
    static const bool s_on = [] {
        const char* v = og_getenv("OPENGIRL_JOBPOOL_STATS");
        return !(v && v[0] == '0');
    }();
    return s_on;
}

// Relaxed atomics throughout: these are window tallies compared only to each
// other, never a consistent instant, and a seq_cst fence per chunk would be the
// instrument perturbing what it measures (R9).
// alignas(64): FALSE SHARING. Unpadded this struct is 40 bytes, so an array of it
// puts ~1.6 workers' counters in every 64-byte cache line, and eight workers then
// do RMW atomics on lines their neighbours own -- for EVERY chunk, ~11k chunks per
// worker per window. That is the one mechanism that can plausibly cost real frame
// time here; the QPC calls cannot (~100/frame at ~25 ns is ~2 us, three orders
// short of the deltas argued about on 08-06..09).
//
// Landed on FIRST PRINCIPLES, explicitly NOT on leg evidence: the paired falsifier
// legs could not resolve the instrument's cost at all (see the noise-floor section
// of _J1DISPATCH_RESULT). One cache line per runner is free, strictly reduces
// contention, and cannot regress -- but this is a fix for a mechanism that was
// REASONED, not measured, and it is recorded that way.
struct alignas(64) RunnerCounters {
    std::atomic<unsigned long long> busyTicks{0};
    std::atomic<unsigned long long> idleTicks{0};
    std::atomic<unsigned long long> chunks{0};
    std::atomic<unsigned long long> parks{0};
    std::atomic<unsigned long long> wakes{0};
};
static_assert(sizeof(RunnerCounters) == 64, "one runner's counters must own a full cache line");
RunnerCounters g_runner[JOB_MAX_RUNNER_SLOTS];

std::atomic<unsigned long long> g_stDispatches{0};
std::atomic<unsigned long long> g_stDispBusyTicks{0};
std::atomic<unsigned long long> g_stDispChunks{0};
std::atomic<unsigned long long> g_stGateWaitTicks{0};
std::atomic<unsigned long long> g_stQueueWaitTicks{0};
std::atomic<unsigned long long> g_stBarrierTicks{0};
std::atomic<unsigned long long> g_stDispatchTicks{0};
std::atomic<unsigned long long> g_stChunkTotal{0};
std::atomic<unsigned int>       g_stMaxQueueDepth{0};
std::atomic<unsigned long long> g_stWindowStartTicks{0};

inline void bumpMax(std::atomic<unsigned int>& dst, unsigned int v) {
    unsigned int cur = dst.load(std::memory_order_relaxed);
    while (v > cur && !dst.compare_exchange_weak(cur, v, std::memory_order_relaxed)) { /* retry */ }
}

// [JOBSYS-GATE] activation counters. A recovery/robustness path MUST count its
// own activations, or it converts errors into silence: a gate that never reports
// a contended acquisition is indistinguishable from a gate that is not there, and
// a gate that contends constantly is a serialisation bottleneck nobody can see.
// Relaxed atomics — one increment per PARALLEL dispatch, never per chunk.
std::atomic<unsigned long long> g_gateUncontended{0};  // try_lock() succeeded
std::atomic<unsigned long long> g_gateContended{0};    // try_lock() failed -> blocked

std::atomic<unsigned long long> g_serialDispatch{0};   // serial-cutoff path only

// Open/close the census in-flight window. Entry is at the TOP of the parallel path
// (before the gate); exit is after the barrier. RAII so a future early-return or a
// std::terminate-adjacent path cannot leak a permanently-raised g_inFlight, which
// would make every later dispatch read as an overlap.
inline void censusEnter() {
    const unsigned int me = currentTid();
    std::lock_guard<std::mutex> lk(g_censusMu);
    ++g_dispatchTotal;
    int di = -1;
    for (int k = 0; k < g_nDispatchers; ++k) {
        if (g_dispatchers[k].tid == me) { di = k; break; }
    }
    if (di < 0 && g_nDispatchers < kMaxDispatchers) {
        di = g_nDispatchers++;
        g_dispatchers[di].tid   = me;
        g_dispatchers[di].count = 0;
    }
    if (di >= 0) ++g_dispatchers[di].count;
    else         ++g_dispatchOverflow;   // table full: SAY SO, never clamp silently
    // COUNT overlap; do not assert. An abort here would be a new frame-fatal path
    // added by an instrument-only rung — exactly what L0 must not do.
    if (g_inFlight != 0) ++g_overlapTotal;
    ++g_inFlight;
    if (g_inFlight > g_maxInFlight) g_maxInFlight = g_inFlight;
}

inline void censusLeave() {
    std::lock_guard<std::mutex> lk(g_censusMu);
    if (g_inFlight != 0) --g_inFlight;
}

struct CensusWindow {
    CensusWindow()  { censusEnter(); }
    ~CensusWindow() { censusLeave(); }
    CensusWindow(const CensusWindow&)            = delete;
    CensusWindow& operator=(const CensusWindow&) = delete;
};

// ===========================================================================
// J1 (2026-08-06) — MULTI-SLOT DISPATCH. The dispatch gate is DELETED here.
// ===========================================================================
//
// This is the deletion the gate's own comment was written for: "when per-dispatch
// state lands (each dispatcher owning its own fn/chunks/counters), this block is
// what gets deleted, and the census above keeps working unchanged."
//
// WHAT CHANGED: the pool had ONE dispatch slot, so three per-frame dispatchers
// (skBuildSlot-slim from engine-frame, l2r3-lanes from the SDB worker, aunit-solve
// from an RTS thread) took turns behind a process-wide mutex held setup->barrier.
// A dispatch held by the SDB worker BLOCKED the engine frame thread — priority
// inversion on the render path. Each dispatcher now owns its own slot.
//
// WHAT DID NOT CHANGE, deliberately:
//  * CHUNKING ARITHMETIC IS BYTE-FOR-BYTE THE SAME (nParts = min(nWorkers+1,
//    count); base/rem split; ascending ranges). N-invariance is untouched, so
//    [CULLSORT-MT-ORACLE] / [WORKER2-ORACLE] / [PALSOLVE-MT] / [SPINNER-ORACLE]
//    stay exactly as valid as they were. J1 must be byte-identical, and the
//    oracles are how that is proven rather than asserted.
//  * serialCutoff behaviour; std::terminate on a throwing fn (a loud abort beats
//    a deadlocked barrier); ThreadLedger_JobAccum tag accounting; the header's
//    THREAD-LOCALITY CONTRACT; the census at function entry (so `ovl` keeps
//    meaning what it means today).
//  * "no free slot" falls back to TODAY'S EXACT BEHAVIOUR — block until one frees.
//    NEVER "run inline": that would silently change ordering and timing under load
//    in a way that is impossible to reproduce.
//
// ---------------------------------------------------------------------------
// THE CLAIM PROTOCOL, and why it is a packed CAS and not a bare fetch_add.
// ---------------------------------------------------------------------------
// The design said "lock-free nextChunk.fetch_add(1)" plus "per-slot monotonic
// epoch; workers compare epoch before executing a claimed chunk". Implemented
// literally, that has a hole: a worker that fetch_adds and THEN finds the epoch
// moved has already consumed an index belonging to the NEW dispatch. If it bails,
// the new dispatch's barrier waits forever for a chunk nobody will run. If it
// proceeds, it needed a consistent nChunks it did not have.
//
// So the whole decision is packed into ONE 64-bit word:
//
//     cursor = (epoch:32) | (nChunks:16) | (nextIdx:16)
//
//  * PUBLISH is a single release-store of that word, written AFTER fn/chunks/tag.
//    There is therefore no instant at which the cursor advertises work while the
//    payload is half-written — which is precisely the corruption the gate existed
//    to prevent, now gone BY CONSTRUCTION rather than by mutual exclusion.
//  * CLAIM is an acquiring CAS of cursor -> cursor+1. It fails and retries if the
//    epoch advanced, so ABA is impossible: a stale word simply does not match.
//  * A SUCCESSFUL CLAIM PINS THE SLOT. doneChunks cannot reach nChunks until the
//    claimer increments it, the dispatcher cannot leave its barrier until it does,
//    and the slot cannot be re-armed until the dispatcher releases it. So fn,
//    chunks and tag are immutable for exactly as long as the claimer needs them.
//    This single invariant is what makes the whole thing safe, and it is why the
//    worker reads the payload AFTER the claim, never before.
//  * nChunks fits in 16 bits with room to spare: nParts <= nWorkers+1 <= 9.
//  * epoch is 32 bits PER SLOT. At ~3 dispatches/frame across 8 slots at 60 fps
//    that wraps in ~380 years.
// ===========================================================================

// Workload class. Today every dispatch is Frame and the scan order is therefore
// inert — it exists so J4 can add Pipeline/Bulk without touching this protocol.
enum class JobClass : int { Frame = 0, Pipeline = 1, Bulk = 2 };
constexpr int kJobClassCount = 3;

// 8 slots. Rationale: there are FOUR dispatch call sites in the tree
// (skBuildSlot-full, skBuildSlot-slim, l2r3-lanes, aunit-solve), of which three
// can be in flight in one frame; 8 is 2x the call-site count. It is deliberately
// NOT sized off the 17 dispatcher THREADS jobsys1 counted — those are the same
// few logical dispatchers migrating across RTS capabilities, and what a slot must
// cover is CONCURRENT IN-FLIGHT DISPATCHES, not distinct thread identities. If
// this is ever too small the fallback is today's blocking behaviour, so a wrong
// guess degrades to master rather than breaking; `con=` counts it when it happens.
constexpr int kSlots = 8;

inline uint64_t packCursor(uint32_t epoch, uint16_t nChunks, uint16_t idx) {
    return (static_cast<uint64_t>(epoch) << 32)
         | (static_cast<uint64_t>(nChunks) << 16)
         | static_cast<uint64_t>(idx);
}
inline uint16_t cursorNChunks(uint64_t c) { return static_cast<uint16_t>((c >> 16) & 0xFFFFu); }
inline uint16_t cursorIdx(uint64_t c)     { return static_cast<uint16_t>(c & 0xFFFFu); }

struct DispatchSlot {
    // ---- payload: written by the owner BEFORE the release-store to `cursor`,
    //      read by a claimer only AFTER its acquiring CAS on `cursor` succeeds.
    //      `fn` is a POINTER to the dispatcher's own argument, not a copy: the
    //      dispatcher blocks until its barrier, so the referent strictly outlives
    //      every chunk. (Master copied the std::function per dispatch, which is an
    //      allocation on the frame path for no benefit.)
    const std::function<void(size_t, size_t)>* fn = nullptr;
    const char*                                tag = "untagged";
    std::vector<std::pair<size_t, size_t>>     chunks;   // capacity persists across dispatches

    std::atomic<uint64_t> cursor{0};        // (epoch<<32)|(nChunks<<16)|idx  — THE publish word
    std::atomic<size_t>   doneChunks{0};
    std::atomic<bool>     owned{false};     // dispatcher-side ownership; workers never read it
    std::atomic<int>      cls{static_cast<int>(JobClass::Frame)};   // scan-priority hint only
    uint32_t              epoch = 0;        // owner-only

    // J0(c) per-dispatch instrument state (owner-only / one-shot).
    unsigned long long    publishTicks = 0;
    std::atomic<bool>     firstClaimSeen{false};
};

// Fork-join thread pool. Workers block on a condition variable when idle (zero
// CPU) and drain chunks from whichever slots are armed.
struct JobPool {
    std::mutex                    m;         // guards the wake generation + shutdown
    std::condition_variable       cvWork;    // wake workers
    std::condition_variable       cvDone;    // wake dispatchers at their barriers
    std::vector<std::thread>      workers;
    size_t                        nWorkers = 0;
    bool                          shutdown = false;

    // Wake generation. Bumped under `m` on every publish so a worker cannot miss a
    // dispatch that lands between its last scan and its wait (the classic lost
    // wakeup). This is the ONLY per-dispatch mutex acquisition left, it is held for
    // a single increment, and it replaces master's per-chunk-per-runner p->m
    // acquire — 9 runners no longer serialise through one lock to claim work.
    std::atomic<uint64_t>         workGen{0};

    DispatchSlot                  slot[kSlots];

    ~JobPool() {
        {
            std::lock_guard<std::mutex> lk(m);
            shutdown = true;
        }
        cvWork.notify_all();
        for (auto& w : workers) {
            if (w.joinable()) w.join();
        }
    }
};

static JobPool* g_jobPool = nullptr;
static std::once_flag g_jobPoolInit;

// Slot-availability wait. Only touched on the "every slot busy" path, which is
// the fallback that reproduces master's blocking behaviour.
std::mutex              g_slotMu;
std::condition_variable g_slotCv;

// ---------------------------------------------------------------------------
// R4 — NESTING. Today job_parallel_for is documented NON-REENTRANT and the gate
// enforced it by SELF-DEADLOCK: obvious, immediate, impossible to miss. With
// slots a nested dispatch would instead succeed, occupy a slot, and quietly
// consume the very workers the outer dispatch is waiting on — worker starvation
// that looks like a hang with no stack pointing at the cause. So nesting stays
// forbidden and now SAYS SO, loudly, at the exact call that broke the rule.
//
// The counter brackets every fn execution (worker, dispatcher, and the serial
// path), and the check fires only on the PARALLEL path — a nested dispatch below
// serialCutoff runs inline on the calling thread and is as safe today as it was
// on master, so aborting on it would be a new failure mode, not a guard.
// ---------------------------------------------------------------------------
thread_local int t_jobDepth = 0;

struct JobDepthGuard {
    JobDepthGuard()  { ++t_jobDepth; }
    ~JobDepthGuard() { --t_jobDepth; }
    JobDepthGuard(const JobDepthGuard&)            = delete;
    JobDepthGuard& operator=(const JobDepthGuard&) = delete;
};

[[noreturn]] void jobNestingAbort(const char* tag) {
    fprintf(stderr,
        "[JOBSYS-FATAL] NESTED job_parallel_for detected (tag=%s, depth=%d). "
        "job_parallel_for is NON-REENTRANT by contract (job_system.h THREAD-LOCALITY "
        "CONTRACT): a job body must not dispatch. Before J1 this self-deadlocked on the "
        "dispatch gate; with multi-slot dispatch it would instead starve the outer "
        "dispatch's workers and hang with nothing pointing here. Aborting loudly at the "
        "offending call instead.\n", tag ? tag : "?", t_jobDepth);
    fflush(stderr);
    std::terminate();
}

// J0(c): close the publish->first-work latency exactly once per dispatch. Called
// by whoever claims the first chunk — which may be a worker OR the dispatcher
// itself (it work-steals on the same queue), so this measures POOL WAKE LATENCY
// only when the pool actually wins the race. A 0 reading therefore means "the
// dispatcher got there first", which is a real state, not a dead bracket.
inline void noteFirstClaim(DispatchSlot& s, unsigned long long nowTicks) {
    if (s.firstClaimSeen.load(std::memory_order_relaxed)) return;
    bool expected = false;
    if (!s.firstClaimSeen.compare_exchange_strong(expected, true,
                                                  std::memory_order_relaxed)) return;
    const unsigned long long pub = s.publishTicks;
    if (pub && nowTicks > pub)
        g_stQueueWaitTicks.fetch_add(nowTicks - pub, std::memory_order_relaxed);
}

// Claim ONE chunk from `s` and run it. Returns false if the slot has no work.
// `si` is the runner's stats slot; `isDispatcher` routes the counters (the
// dispatcher's own chunk work is billed separately from the pool's).
bool claimAndRunOne(JobPool* p, DispatchSlot& s, size_t si, bool isDispatcher, bool st) {
    uint64_t c = s.cursor.load(std::memory_order_acquire);
    for (;;) {
        const uint16_t nc  = cursorNChunks(c);
        const uint16_t idx = cursorIdx(c);
        if (idx >= nc) return false;                 // drained, or never armed
        // acq_rel: on success we synchronise-with the publisher's release-store,
        // so the payload read below is guaranteed to be THIS epoch's.
        if (s.cursor.compare_exchange_weak(c, c + 1,
                                           std::memory_order_acq_rel,
                                           std::memory_order_acquire)) {
            // ---- THE SLOT IS NOW PINNED (see the protocol note above) ----
            const std::pair<size_t, size_t> chunk = s.chunks[idx];
            const std::function<void(size_t, size_t)>* fn = s.fn;
            const char* jtag = s.tag;

            const bool acc = ThreadLedger_JobAccountingEnabled();
            const uint64_t jc0 = acc ? ThreadLedger_ThreadCycles() : 0;
            const unsigned long long b0 = st ? qpcTicks() : 0;
            if (st) noteFirstClaim(s, b0);
            {
                // EXCEPTION SAFETY: fn must not throw (POD compute). If it does,
                // this chunk never increments doneChunks and the barrier would
                // deadlock, so abort LOUDLY. Unchanged from master.
                JobDepthGuard depth;
                try {
                    (*fn)(chunk.first, chunk.second);
                } catch (const std::exception& e) {
                    fprintf(stderr, "[JOBSYS-FATAL] job body threw std::exception: %s (chunk %zu..%zu)\n",
                            e.what(), (size_t)chunk.first, (size_t)chunk.second);
                    fflush(stderr);
                    std::terminate();
                } catch (...) {
                    fprintf(stderr, "[JOBSYS-FATAL] job body threw a non-std exception (chunk %zu..%zu)\n",
                            (size_t)chunk.first, (size_t)chunk.second);
                    fflush(stderr);
                    std::terminate();
                }
            }
            if (st) {
                const unsigned long long b1 = qpcTicks();
                if (isDispatcher) {
                    g_stDispBusyTicks.fetch_add(b1 - b0, std::memory_order_relaxed);
                    g_stDispChunks.fetch_add(1, std::memory_order_relaxed);
                } else {
                    g_runner[si].busyTicks.fetch_add(b1 - b0, std::memory_order_relaxed);
                    g_runner[si].chunks.fetch_add(1, std::memory_order_relaxed);
                }
            }
            if (acc) {
                const uint64_t jc1 = ThreadLedger_ThreadCycles();
                if (jc0 && jc1 >= jc0) ThreadLedger_JobAccum(jtag, jc1 - jc0, 0);
            }

            // Retire. Compare against the LOCAL nc — never re-read the slot, which
            // the dispatcher may re-arm the instant this increment lands.
            const size_t done = s.doneChunks.fetch_add(1, std::memory_order_acq_rel) + 1;
            if (done == static_cast<size_t>(nc)) {
                std::lock_guard<std::mutex> lk(p->m);
                // notify_ALL, not _one: with concurrent dispatchers the sleeper on
                // cvDone may be a DIFFERENT slot's owner, and waking only that one
                // would leave this slot's owner parked on a completed barrier.
                p->cvDone.notify_all();
            }
            return true;
        }
        // CAS failed: `c` was refreshed. Either a peer claimed, or the epoch moved
        // (slot re-armed) — both are handled by simply re-evaluating the new word.
    }
}

// Scan every armed slot in class-priority order and run one chunk. Frame work is
// taken before Pipeline before Bulk so a background class can never make a thread
// that is blocking the frame wait behind it (this is the shape J4 needs; today
// every dispatch is Frame and the ordering is inert).
//
// WITHIN a class the scan starts at a per-worker ROTATING offset. A fixed scan
// from slot 0 would be correct but unfair: a dispatcher saturating a low slot
// index would soak up every worker, and a dispatcher on a high index would get
// little help. That is not a deadlock — a dispatcher always runs its own slot's
// chunks itself, so it still retires — but it would be a latency cliff that only
// appears under sustained multi-dispatcher load, i.e. exactly the regime J3/J4
// create and exactly the kind of thing that gets discovered as a mystery later.
// Rotating costs one add and one mask.
bool runOneChunkAnySlot(JobPool* p, size_t si, bool st, unsigned& rr) {
    for (int cls = 0; cls < kJobClassCount; ++cls) {
        for (int k = 0; k < kSlots; ++k) {
            const int i = static_cast<int>((rr + static_cast<unsigned>(k)) % kSlots);
            DispatchSlot& s = p->slot[i];
            if (s.cls.load(std::memory_order_relaxed) != cls) continue;
            if (claimAndRunOne(p, s, si, /*isDispatcher=*/false, st)) {
                rr = static_cast<unsigned>(i) + 1u;   // resume past the slot we just served
                return true;
            }
        }
    }
    ++rr;
    return false;
}

// Worker thread main loop. Each worker waits for a NEW dispatch (epoch advanced)
// or shutdown signal, then drains chunks from the shared queue.
static void jobWorkerLoop(JobPool* p, size_t idx) {
    // Name this worker for the thread ledger's Toolhelp snapshot ("job-worker-N").
    {
        char nm[32];
        snprintf(nm, sizeof(nm), "job-worker-%zu", idx);
        ThreadLedger_RegisterThisThread(nm);
    }
    // J0(c): this worker's counter slot. Pool size is clamped to
    // JOB_MAX_RUNNER_SLOTS at creation, so the index is always in range; the
    // min() is belt-and-braces against a future sizing change landing here first.
    const size_t si = idx < JOB_MAX_RUNNER_SLOTS ? idx : (JOB_MAX_RUNNER_SLOTS - 1);
    const bool st = jobStatsEnabled();
    // Rotating scan start (fairness — see runOneChunkAnySlot). Seeded per worker so
    // eight workers do not all begin at slot 0 and pile onto the same dispatch.
    unsigned rr = static_cast<unsigned>(idx);

    for (;;) {
        // Read the wake generation BEFORE scanning. Any publish that lands after
        // this load bumps it, so the predicate below is already true and the wait
        // is skipped — no lost wakeup, and no lock on the scan path.
        const uint64_t gen = p->workGen.load(std::memory_order_acquire);

        if (runOneChunkAnySlot(p, si, st, rr)) continue;   // ran work; look for more

        std::unique_lock<std::mutex> lk(p->m);
        if (p->shutdown) return;
        if (p->workGen.load(std::memory_order_acquire) != gen) continue;  // raced: rescan

        // J0(c) IDLE BRACKET. This is the pool's answer to "were you busy?" —
        // without it, "the pool is saturated" and "the pool sleeps 99% of the
        // frame" print identically (which is the state master is in today).
        const unsigned long long i0 = st ? qpcTicks() : 0;
        if (st) g_runner[si].parks.fetch_add(1, std::memory_order_relaxed);
        p->cvWork.wait(lk, [&] {
            return p->shutdown || p->workGen.load(std::memory_order_acquire) != gen;
        });
        if (st) {
            g_runner[si].idleTicks.fetch_add(qpcTicks() - i0, std::memory_order_relaxed);
            g_runner[si].wakes.fetch_add(1, std::memory_order_relaxed);
        }
        if (p->shutdown) return;
    }
}

}  // namespace

// J0(d): THE single definition of the pool's worker count. job_budget_publish()
// used to carry a SECOND hand-written copy of this clamp — in the same file, in the
// instrument whose entire job is to make mis-sizing visible. Both callers now go
// through here, so the published budget and the live pool cannot disagree.
//
// The line number job_budget_publish prints for this pool is captured by the
// PREPROCESSOR at the anchor immediately below (offset +3, nothing between it and
// the clamp), not transcribed by hand. The old ":112" pointed 113 lines away from
// the live code; this one cannot drift without the anchor moving with it.
namespace { constexpr int kJobPoolSizingLine = __LINE__ + 3; }
unsigned job_pool_worker_count(unsigned hw) {
    if (hw == 0) hw = 2;                       // detection failed
    unsigned n = (hw >= 2) ? (hw - 2) : 1u;    // <-- kJobPoolSizingLine points HERE
    if (n < 2) n = 2;
    if (n > 8) n = 8;
    return n;
}

// ===========================================================================
// C3 — THE POOL-SIZING AUTHORITY. See job_system.h for the full rationale.
// ===========================================================================

namespace {

inline unsigned clampU(unsigned v, unsigned lo, unsigned hi) {
    return v < lo ? lo : (v > hi ? hi : v);
}
// Saturating subtract: every legacy expression in this file guards `hw-2` against
// wrap by hand, differently each time. One helper, one behaviour.
inline unsigned subSat(unsigned a, unsigned b) { return a > b ? a - b : 0u; }

// MT_MAX_WORKERS lives in vk_engine.h, which this TU deliberately does not include
// (job_system is the bottom of the dependency stack). It is a COMPILE-TIME bound on
// _workerCmdState[MAX_FRAMES_IN_FLIGHT][MT_MAX_WORKERS] — raising it is a real change
// to a fixed-size array on a path that cannot bind on any box we own. Mirrored here
// with a static_assert-by-comment: vk_engine.h:681 `MT_MAX_WORKERS = 8`. If that
// changes, this must too — and vk_engine.cpp asserts the two agree at init.
constexpr unsigned kMtMaxWorkersMirror = 8u;

PoolSizing g_poolSizing{};
std::once_flag g_poolSizingInit;

// Fill `ps` from a hypothetical (logical, physical). Split out from the cached
// entry point so OPENGIRL_POOLSIZE_SIMULATE can print another box's table without
// touching the live one.
void deriveInto(PoolSizing& ps, unsigned logical, unsigned physical, int legacy) {
    ps.logical    = logical;
    ps.physical   = physical;
    ps.logicalEff = (logical == 0) ? 2u : logical;
    ps.physEff    = (physical > 0) ? physical
                                   : (ps.logicalEff / 2 > 0 ? ps.logicalEff / 2 : 1u);
    ps.legacy     = legacy;

    const unsigned L = ps.logicalEff;
    const unsigned P = ps.physEff;

    if (legacy) {
        // Every pre-C3 expression, verbatim, including its own fallback. This arm
        // must reproduce master byte-for-byte in behaviour; it is the retreat path
        // and the A/B's control, so it re-implements rather than re-uses.
        // Each site's OWN fallback is reproduced, including the fact that occlusion and
        // laneShards have none (they do signed arithmetic on a raw 0). Fidelity here is
        // not pedantry: this arm is the retreat path and the A/B's control, so a
        // "tidier" legacy is a legacy that does not reproduce master.
        const unsigned hwJob = (logical == 0) ? 2u : logical;   // job_system's fallback
        const unsigned hwOth = (logical == 0) ? 4u : logical;   // j2c's and vk's
        const int      hwRaw = (int)logical;                    // occl + lane: NO fallback
        ps.rtsCaps        = 6u;                                 // the hardcoded -N6
        ps.jobWorkers     = job_pool_worker_count(hwJob);
        ps.vkCmdWorkers   = (hwOth > 1) ? (subSat(hwOth, 1) > kMtMaxWorkersMirror
                                             ? kMtMaxWorkersMirror : hwOth - 1) : 1u;
        { int n = hwRaw - 2; if (n > 4) n = 4; if (n < 1) n = 1;
          ps.occlWorkers = (unsigned)n; }
        ps.j2cThreads     = clampU(subSat(hwOth, 4), 2u, 12u);
        { unsigned n = (logical > 3) ? logical - 2 : 2u;
          if (n < 2) n = 2; if (n > 8) n = 8; ps.laneShards = n; }
        ps.skinWorkers    = (ps.rtsCaps > 3) ? (ps.rtsCaps - 3) : 1u;
        ps.worker2Threads = clampU(subSat(ps.rtsCaps, 3), 1u, 3u);
        // max 2 (nproc - 12) -- NOT (nproc>12 ? nproc-12 : 2): at nproc==13 the first
        // gives 2 and the second gives 1.
        ps.meshLodWorkers = (hwJob > 14) ? (hwJob - 12) : 2u;
        ps.vkCmdDesired   = ps.vkCmdWorkers;
        ps.jobDesired     = ps.jobWorkers;
        return;
    }

    // ---- the authority -----------------------------------------------------
    // Ceiling rule: max(old_constant, P) — equal to the old constant for every
    // P <= it, which is every box the fleet owns. See job_system.h.
    ps.rtsCaps = clampU(P, 2u, 16u);

    const unsigned jobCeil = (P > 8u ? P : 8u) > JOB_MAX_RUNNER_SLOTS
                               ? (unsigned)JOB_MAX_RUNNER_SLOTS
                               : (P > 8u ? P : 8u);
    ps.jobDesired  = clampU(subSat(L, 2), 2u, (P > 8u ? P : 8u));
    ps.jobWorkers  = clampU(subSat(L, 2), 2u, jobCeil);

    ps.vkCmdDesired = clampU(subSat(L, 1), 1u, (P > kMtMaxWorkersMirror ? P : kMtMaxWorkersMirror));
    ps.vkCmdWorkers = clampU(ps.vkCmdDesired, 1u, kMtMaxWorkersMirror);

    ps.occlWorkers  = clampU(subSat(L, 2), 1u, 4u);           // fixed ceiling, by design
    ps.j2cThreads   = clampU(subSat(L, 4), 2u, (P > 12u ? P : 12u));
    ps.laneShards   = ps.jobWorkers;                          // was a 6th copy of the clamp

    const unsigned C = ps.rtsCaps;
    ps.skinWorkers    = subSat(C, 3) > 0 ? subSat(C, 3) : 1u;
    ps.worker2Threads = clampU(subSat(C, 3), 1u, (C / 2 > 3u ? C / 2 : 3u));
    ps.meshLodWorkers = clampU(subSat(C, 4), 2u, 8u);
}

int envIntOr(const char* name, int dflt) {
    if (const char* v = og_getenv(name)) {
        char* end = nullptr;
        long n = std::strtol(v, &end, 10);
        if (end != v) return (int)n;
    }
    return dflt;
}

}  // namespace

int pool_sizing_negctl() {
    static const int s = envIntOr("OPENGIRL_POOLSIZE_NEGCTL", 0);
    return s == 1 ? 1 : 0;
}

const PoolSizing& pool_sizing() {
    std::call_once(g_poolSizingInit, [] {
        int legacy = 0;
        if (const char* m = og_getenv("OPENGIRL_POOL_SIZING")) {
            // Opt-OUT only: anything that is not the literal "legacy" is the
            // authority. A typo must not silently disarm a default-on feature.
            if (std::strcmp(m, "legacy") == 0) legacy = 1;
        }
        unsigned hwL = std::thread::hardware_concurrency();
        unsigned hwP = job_physical_core_count();
#ifdef BG_DEV_TOOLS
        // [FORCE_HW] lane-HPFEED 2026-12-11, DEV FLAVOR ONLY: size every pool as a box with
        // <L> logical / <P> physical processors would. Exists to reproduce a low-thread box
        // (the PARREC secondary shortfall: 4 logical -> 3 vk-cmd workers x 4 = 12 < 14 passes)
        // on a fleet box. Process affinity is NOT a substitute: hardware_concurrency() does
        // not read the affinity mask. Parse mirrors OPENGIRL_POOLSIZE_SIMULATE; unlike
        // SIMULATE, this one is APPLIED, so it prints loud. Never compiled into a user DLL.
        if (const char* fh = og_getenv("OPENGIRL_POOLSIZE_FORCE_HW")) {
            unsigned fl = 0, fp = 0;
            if (sscanf(fh, "%ux%u", &fl, &fp) == 2 && fl >= 1 && fl <= 256 && fp >= 1 && fp <= fl) {
                fprintf(stdout, "[POOLSIZE] ***** FORCE_HW - DIAGNOSTIC ***** OPENGIRL_POOLSIZE_FORCE_HW=%ux%u "
                                "APPLIED (detected %uL/%uP): every pool sizes as that box\n",
                        fl, fp, hwL, hwP);
                hwL = fl;
                hwP = fp;
            } else {
                fprintf(stdout, "[POOLSIZE] FORCE_HW REFUSED: OPENGIRL_POOLSIZE_FORCE_HW=\"%s\" "
                                "is not <logical>x<physical> with 1 <= P <= L <= 256\n", fh);
            }
            fflush(stdout);
        }
#endif
        deriveInto(g_poolSizing, hwL, hwP, legacy);

        // FORCE_CAPS exists to pull the RTS lever on a box where the production
        // derivation is a no-op. It moves rtsCaps and everything downstream of it,
        // exactly as a different box would, so the leg exercises the real path.
        const int forced = envIntOr("OPENGIRL_POOLSIZE_FORCE_CAPS", 0);
        if (forced >= 1 && forced <= 64 && !legacy) {
            g_poolSizing.rtsCaps        = (unsigned)forced;
            const unsigned C            = g_poolSizing.rtsCaps;
            g_poolSizing.skinWorkers    = subSat(C, 3) > 0 ? subSat(C, 3) : 1u;
            g_poolSizing.worker2Threads = clampU(subSat(C, 3), 1u, (C / 2 > 3u ? C / 2 : 3u));
            g_poolSizing.meshLodWorkers = clampU(subSat(C, 4), 2u, 8u);
        }
    });
    return g_poolSizing;
}

void pool_sizing_publish() {
    static std::atomic<bool> s_done{false};
    bool expected = false;
    if (!s_done.compare_exchange_strong(expected, true)) return;

    const PoolSizing& p = pool_sizing();

    char physStr[16];
    if (p.physical) snprintf(physStr, sizeof(physStr), "%u", p.physical);
    else            snprintf(physStr, sizeof(physStr), "?(eff=%u)", p.physEff);

    const unsigned smt = p.physEff ? (p.logicalEff / p.physEff) : 0u;
    // -A256m is PER CAPABILITY (opengirlH.cabal:550). Printed so raising caps can
    // never be a silent multiplication of the nursery.
    const unsigned nurseryMB = p.rtsCaps * 256u;

    fprintf(stdout,
        "[POOLSIZE] mode=%s hw=%uL/%sP(SMT%u) | "
        "rtsCaps=%u[clamp(P,2,16) GHC.Conc.setNumCapabilities <- opengirlH.cabal:550 -N6 bootstrap] "
        "jobWorkers=%u[clamp(L-2,2,max(8,min(P,%d)))] "
        "vkCmd=%u[clamp(L-1,1,MT_MAX_WORKERS=%u)%s] "
        "occl=%u[clamp(L-2,1,4) FIXED-CEIL background] "
        "j2c=%u[clamp(L-4,2,max(12,P)) then env then clamp(1,64)] "
        "laneShards=%u[==jobWorkers] "
        "skin=%u[max(1,caps-3)] worker2=%u[clamp(caps-3,1,max(3,caps/2))] "
        "meshLod=%u[clamp(caps-4,2,8)] "
        "| FIXED: meshFetch=8[io] texFetch=8[io] meshDecodeSem=10[cpu-knee] "
        "texDecodeSem=8[cpu] refit=2[gpu-coupled] "
        "procCpuDenom=%u[LOGICAL raw, NOT a pool] "
        "| nursery=%uMB(=caps x -A256m) negctl=%d\n",
        p.legacy ? "legacy" : "authority",
        p.logicalEff, physStr, smt,
        p.rtsCaps,
        p.jobWorkers, (int)JOB_MAX_RUNNER_SLOTS,
        p.vkCmdWorkers, kMtMaxWorkersMirror,
        (p.vkCmdDesired > p.vkCmdWorkers) ? " CAPPED-BY-MT_MAX_WORKERS" : "",
        p.occlWorkers, p.j2cThreads, p.laneShards,
        p.skinWorkers, p.worker2Threads, p.meshLodWorkers,
        p.logicalEff,
        nurseryMB, pool_sizing_negctl());
    fflush(stdout);

    // SIMULATE: print another box's derivation, and do NOT apply it. Turns the
    // hardware-class table from arithmetic in a document into witnessed output.
    if (const char* sim = og_getenv("OPENGIRL_POOLSIZE_SIMULATE")) {
        unsigned sl = 0, sp = 0;
        if (sscanf(sim, "%ux%u", &sl, &sp) == 2 && sl > 0) {
            PoolSizing s{};
            deriveInto(s, sl, sp, 0);
            PoolSizing lg{};
            deriveInto(lg, sl, sp, 1);
            fprintf(stdout,
                "[POOLSIZE-SIM] hypothetical %uL/%uP NOT APPLIED | "
                "authority: caps=%u job=%u vkCmd=%u(want %u) occl=%u j2c=%u lane=%u "
                "skin=%u worker2=%u meshLod=%u nursery=%uMB || "
                "legacy: caps=%u job=%u vkCmd=%u occl=%u j2c=%u lane=%u "
                "skin=%u worker2=%u meshLod=%u nursery=%uMB\n",
                sl, sp,
                s.rtsCaps, s.jobWorkers, s.vkCmdWorkers, s.vkCmdDesired, s.occlWorkers,
                s.j2cThreads, s.laneShards, s.skinWorkers, s.worker2Threads,
                s.meshLodWorkers, s.rtsCaps * 256u,
                lg.rtsCaps, lg.jobWorkers, lg.vkCmdWorkers, lg.occlWorkers,
                lg.j2cThreads, lg.laneShards, lg.skinWorkers, lg.worker2Threads,
                lg.meshLodWorkers, lg.rtsCaps * 256u);
            fflush(stdout);
        } else {
            fprintf(stdout, "[POOLSIZE-SIM] REFUSED: OPENGIRL_POOLSIZE_SIMULATE=\"%s\" "
                            "is not <logical>x<physical>\n", sim);
            fflush(stdout);
        }
    }
}

// ---- intent vs ACTUAL ------------------------------------------------------
namespace {
// 0xFFFFFFFF = never reported = UNCREATED. Distinct from 0, which would be a pool
// that really did create zero workers.
std::atomic<unsigned> g_psActual[PSR_COUNT] = {};
std::once_flag        g_psActualInit;
inline void psActualInit() {
    std::call_once(g_psActualInit, [] {
        for (int i = 0; i < PSR_COUNT; ++i)
            g_psActual[i].store(0xFFFFFFFFu, std::memory_order_relaxed);
    });
}
const char* kPsRowName[PSR_COUNT] = { "jobWorkers", "vkCmd", "occl", "j2c", "laneShards" };
}  // namespace

void pool_sizing_report_actual(int row, unsigned actual) {
    if (row < 0 || row >= PSR_COUNT) return;
    psActualInit();
    g_psActual[row].store(actual, std::memory_order_relaxed);
}

void pool_sizing_audit() {
    // Bounded at TWO emissions, not one. Every C++ pool here is lazily constructed —
    // the job pool on its first dispatch, occlusion on its first job, j2c on its first
    // decode — so a single early audit can legitimately read UNCREATED for a pool that
    // simply had no work yet, and "UNCREATED forever" and "UNCREATED at frame 900"
    // would print identically. The caller fires it at frame 900 and again at 3000; if a
    // row is still UNCREATED in the second, that is a finding rather than a timing
    // artefact.
    static std::atomic<unsigned> s_emitted{0};
    if (s_emitted.fetch_add(1, std::memory_order_relaxed) >= 2) return;

    psActualInit();
    const PoolSizing& p = pool_sizing();
    const unsigned intent[PSR_COUNT] = {
        p.jobWorkers, p.vkCmdWorkers, p.occlWorkers, p.j2cThreads, p.laneShards
    };

    char buf[512];
    int  off = 0;
    unsigned mismatches = 0, uncreated = 0;
    for (int i = 0; i < PSR_COUNT; ++i) {
        const unsigned a = g_psActual[i].load(std::memory_order_relaxed);
        if (a == 0xFFFFFFFFu) {
            ++uncreated;
            off += snprintf(buf + off, sizeof(buf) - (size_t)off,
                            "%s intent=%u actual=UNCREATED | ", kPsRowName[i], intent[i]);
        } else {
            if (a != intent[i]) ++mismatches;
            off += snprintf(buf + off, sizeof(buf) - (size_t)off,
                            "%s intent=%u actual=%u%s | ",
                            kPsRowName[i], intent[i], a, (a != intent[i]) ? " MISMATCH" : "");
        }
        if (off < 0 || off >= (int)sizeof(buf)) { off = (int)sizeof(buf) - 1; break; }
    }
    fprintf(stdout, "[POOLSIZE-AUDIT-ENG] mode=%s %smismatches=%u uncreated=%u negctl=%d\n",
            p.legacy ? "legacy" : "authority", buf, mismatches, uncreated,
            pool_sizing_negctl());
    fflush(stdout);
}

namespace {

// Initialize the job pool lazily on first use. Pool size = max(2, min(8, hw-2)).
static JobPool* jobPool() {
    std::call_once(g_jobPoolInit, [] {
        JobPool* p = new JobPool();

        // C3: ONE authority. The pre-C3 line was
        //   job_pool_worker_count(std::thread::hardware_concurrency())
        // which pool_sizing() now evaluates for the legacy arm, so this site cannot
        // disagree with the published budget in either mode.
        size_t n = pool_sizing().jobWorkers;
        if (n > JOB_MAX_RUNNER_SLOTS) n = JOB_MAX_RUNNER_SLOTS;  // stats array bound
        // NEGCTL: build one worker short so pool_sizing_audit() MUST report a
        // mismatch. Diagnostic scaffolding, default-off.
        if (pool_sizing_negctl() && n > 1) --n;

        p->nWorkers = n;
        pool_sizing_report_actual(PSR_JOB, (unsigned)n);
        p->workers.reserve(n);
        for (size_t i = 0; i < n; ++i) {
            p->workers.emplace_back(jobWorkerLoop, p, i);
        }

        g_jobPool = p;

        // ---- POSITIVE CONTROLS (throwaway diagnostic scaffolding) -------------
        // The ONE category CLAUDE.md allows to default-OFF. Both exist to prove a
        // counter CAN fire; neither ships enabled, and with them off this block
        // creates no thread and touches nothing, so the flags-off arm is
        // byte-identical.
        //
        // R10, the trivial-zero trap: `ovl=0` reads identically for "no overlap
        // occurred" and "the census is broken". Organic overlap depends on three
        // independent dispatchers happening to coincide, which a short leg may
        // simply never witness. This prober guarantees the path is exercised, so a
        // leg can distinguish the two. NOTE WHAT IT DOES AND DOES NOT PROVE: it
        // proves the counter and the multi-slot path work. It does NOT prove
        // organic overlap happened — that is a separate reading on a flags-off leg.
        if (const char* ov = og_getenv("OPENGIRL_JOBSYS_SYNTH_OVL")) {
            if (ov[0] == '1') {
                fprintf(stdout, "[JOBSYS-SYNTH] ovl prober ARMED "
                                "(OPENGIRL_JOBSYS_SYNTH_OVL=1) -- diagnostic only, "
                                "this arm is NOT a clean measurement arm\n");
                fflush(stdout);
                std::thread([] {
                    // Blocks in jobPool()'s call_once until init completes (a
                    // different thread waiting on an in-progress call_once is
                    // defined behaviour, not the same-thread recursion that is not).
                    for (;;) {
                        static std::vector<unsigned> sink(512, 0u);
                        job_parallel_for(sink.size(), [](size_t b, size_t e) {
                            for (size_t i = b; i < e; ++i) sink[i] = sink[i] + 1u;
                        }, "synth-ovl-probe", 2);
                        std::this_thread::sleep_for(std::chrono::milliseconds(3));
                    }
                }).detach();
            }
        }

        // R4 exerciser: proves the nesting assert FIRES. It is expected to abort
        // the process — that is the pass condition, not a failure.
        if (const char* se = og_getenv("OPENGIRL_JOBSYS_SELFTEST")) {
            if (std::strcmp(se, "nest") == 0) {
                fprintf(stdout, "[JOBSYS-SELFTEST] nest: dispatching a job whose body "
                                "dispatches. EXPECTED RESULT = [JOBSYS-FATAL] + abort. "
                                "A clean return here is the FAILURE.\n");
                fflush(stdout);
                std::thread([] {
                    static std::vector<unsigned> outer(256, 0u);
                    job_parallel_for(outer.size(), [](size_t b, size_t e) {
                        (void)b; (void)e;
                        static std::vector<unsigned> inner(256, 0u);
                        job_parallel_for(inner.size(), [](size_t ib, size_t ie) {
                            for (size_t i = ib; i < ie; ++i) inner[i]++;
                        }, "selftest-inner", 2);
                    }, "selftest-outer", 2);
                    fprintf(stderr, "[JOBSYS-SELFTEST] FAILED: nested dispatch returned "
                                    "without aborting -- the R4 guard is not working.\n");
                    fflush(stderr);
                }).detach();
            }
        }
    });
    return g_jobPool;
}

}  // namespace

void job_parallel_for(size_t count, const std::function<void(size_t, size_t)>& fn,
                      const char* tag, size_t serialCutoff) {
    if (!tag) tag = "untagged";
    if (serialCutoff < 2) serialCutoff = 2;   // count<2 is always trivially serial anyway
    // No-op for empty work.
    if (count == 0) return;

    // Ledger accounting on/off — read ONCE; when off, ZERO added per-frame work below.
    const bool acc = ThreadLedger_JobAccountingEnabled();

    // Serial cutoff: small counts run on the calling thread (dispatch overhead not worth it).
    if (count < serialCutoff) {
        // L0 census: the serial path never touches the pool mutex, so this tally is a
        // relaxed atomic. It answers "how much dispatch traffic never fans out at all",
        // which prices L3 (worker lanes -> the pool) before any code moves.
        g_serialDispatch.fetch_add(1, std::memory_order_relaxed);
        const uint64_t sc0 = acc ? ThreadLedger_ThreadCycles() : 0;
        fn(0, count);
        if (acc) {
            const uint64_t sc1 = ThreadLedger_ThreadCycles();
            ThreadLedger_JobAccum(tag, (sc0 && sc1 >= sc0) ? sc1 - sc0 : 0, 1);
        }
        return;
    }
    
    // ---- R4: NESTING IS FORBIDDEN, AND NOW IT SAYS SO -------------------------
    // Master enforced this by self-deadlocking on the gate. With slots a nested
    // dispatch would succeed and quietly starve the outer one instead. Checked on
    // the PARALLEL path only — a nested dispatch under serialCutoff runs inline on
    // this very thread and is exactly as safe as it is on master.
    if (t_jobDepth > 0) jobNestingAbort(tag);

    // ---- L0 CENSUS: opened HERE, upstream of the slot claim below --------------
    // Must precede the claim, otherwise `ovl`/`maxInFlight` measure the dispatch
    // mechanism rather than the traffic (see the census block at the top of this
    // file). RAII: the window closes when this function returns, however it returns.
    // UNCHANGED BY J1 — `ovl` still means "two threads were inside job_parallel_for
    // at once", which is now the state the pool SUPPORTS rather than the state the
    // gate was preventing.
    CensusWindow censusWin;

    // J0(c): whole-parallel-path wall, opened here so it covers slot-wait too
    // (a dispatcher waiting for a slot is a dispatcher not dispatching).
    const bool st = jobStatsEnabled();
    const unsigned long long dTop = st ? qpcTicks() : 0;
    if (st) {
        g_stDispatches.fetch_add(1, std::memory_order_relaxed);
        // Lazily open the FIRST stats window at the first dispatch. Without this
        // g_stWindowStartTicks stays 0 until the first snapshot, so window 1 printed
        // `win=0ms` and every per-worker busy% divided by it and read 0.00%.
        // On the 08-06 leg that made window 1's "workers 0.00% busy" a VOID reading
        // that was indistinguishable from a true zero -- the trivial-zero trap, in
        // the instrument built to avoid it. Benign race: every racer stores a value
        // within microseconds of the others.
        if (g_stWindowStartTicks.load(std::memory_order_relaxed) == 0)
            g_stWindowStartTicks.store(dTop, std::memory_order_relaxed);
    }

    JobPool* p = jobPool();

    // ---- J1: CLAIM A SLOT (this replaces the deleted dispatch gate) -----------
    // The OOB hazard the gate existed for is gone BY CONSTRUCTION: a dispatcher can
    // no longer read another dispatch's `chunks`, because it no longer shares them.
    //
    // [JOBSYS-GATE]'s counters are RETAINED WITH THEIR EXACT MEANING — `unc` = got a
    // slot with no waiting, `con` = BLOCKED behind another dispatcher, and `conPct`
    // is still "the fraction of dispatches that blocked behind another dispatcher".
    // Deleting them along with the gate would have silently zeroed a live instrument
    // and made "the contention went away" indistinguishable from "the counter went
    // away" — the exact failure the gate's own comment warned about.
    int si = -1;
    for (int i = 0; i < kSlots; ++i) {
        bool expected = false;
        if (p->slot[i].owned.compare_exchange_strong(expected, true,
                                                     std::memory_order_acquire)) { si = i; break; }
    }
    if (si < 0) {
        // NO FREE SLOT -> today's exact behaviour: BLOCK until one frees. Never
        // "run inline": that would change ordering and timing under load in a way
        // no leg could reproduce.
        const unsigned long long g0 = st ? qpcTicks() : 0;
        std::unique_lock<std::mutex> lk(g_slotMu);
        g_slotCv.wait(lk, [&] {
            for (int i = 0; i < kSlots; ++i) {
                bool expected = false;
                if (p->slot[i].owned.compare_exchange_strong(expected, true,
                                                             std::memory_order_acquire)) { si = i; return true; }
            }
            return false;
        });
        if (st) g_stGateWaitTicks.fetch_add(qpcTicks() - g0, std::memory_order_relaxed);
        g_gateContended.fetch_add(1, std::memory_order_relaxed);
    } else {
        g_gateUncontended.fetch_add(1, std::memory_order_relaxed);
    }
    DispatchSlot& slot = p->slot[si];

    // ---- CHUNKING: BYTE-FOR-BYTE IDENTICAL TO MASTER --------------------------
    // Do not "improve" any line in this block. Every N-invariance oracle in the
    // tree ([CULLSORT-MT-ORACLE], [WORKER2-ORACLE], [PALSOLVE-MT], [SPINNER-ORACLE])
    // asserts that output does not depend on the partition, and J1's whole claim to
    // being an enabling rung rather than a behaviour change rests on this partition
    // being the same one master produces.
    const size_t nW = p->nWorkers;
    size_t nParts = nW + 1;
    if (nParts > count) nParts = count;

    const size_t base = count / nParts;
    const size_t rem  = count % nParts;

    // Written in place: the slot's vector keeps its capacity across dispatches, so
    // the steady state allocates nothing here. (Master built a fresh local vector
    // and moved it in, and separately COPIED the std::function — two allocations
    // per dispatch on the frame path.)
    slot.chunks.clear();
    slot.chunks.reserve(nParts);
    size_t begin = 0;
    for (size_t c = 0; c < nParts; ++c) {
        const size_t sz = base + (c < rem ? 1 : 0);
        slot.chunks.emplace_back(begin, begin + sz);
        begin += sz;
    }

    // ---- PUBLISH --------------------------------------------------------------
    // Payload first, then ONE release-store of the packed cursor. Until that store
    // lands the slot advertises no work, so there is no window in which a worker can
    // see a half-written dispatch. `owned` is dispatcher-side bookkeeping only —
    // workers never read it, and the cursor alone decides everything.
    slot.fn  = &fn;
    slot.tag = tag;
    slot.cls.store(static_cast<int>(JobClass::Frame), std::memory_order_relaxed);
    slot.doneChunks.store(0, std::memory_order_relaxed);
    if (st) {
        slot.publishTicks = qpcTicks();
        slot.firstClaimSeen.store(false, std::memory_order_relaxed);
        g_stChunkTotal.fetch_add(nParts, std::memory_order_relaxed);
        bumpMax(g_stMaxQueueDepth, static_cast<unsigned int>(nParts));
    }
    ++slot.epoch;
    slot.cursor.store(packCursor(slot.epoch, static_cast<uint16_t>(nParts), 0),
                      std::memory_order_release);

    // Bump the wake generation under p->m so a worker between its scan and its wait
    // cannot miss this dispatch, then wake the pool. ONE short critical section per
    // dispatch — master took this same mutex once per chunk PER RUNNER.
    {
        std::lock_guard<std::mutex> lk(p->m);
        p->workGen.fetch_add(1, std::memory_order_release);
    }
    p->cvWork.notify_all();

    // ---- The dispatcher runs chunks too — FROM ITS OWN SLOT ONLY --------------
    // It must never help another slot: that would put an unbounded foreign `fn` on
    // a thread that may be the render thread, which is the priority inversion this
    // rung exists to remove, reintroduced from the other direction.
    while (claimAndRunOne(p, slot, /*si=*/0, /*isDispatcher=*/true, st)) { /* drain */ }

    // ---- PER-SLOT BARRIER ------------------------------------------------------
    // [ENGTHR-WAIT] 2026-12-13: the same barrier, timed unconditionally (clock reads
    // only); the line prints after the brace, so p->m is released first.
    const auto ewT0 = std::chrono::steady_clock::now();
    std::chrono::steady_clock::time_point ewT1;
    {
        // J0(c) BARRIER BRACKET: dispatcher time waiting on workers that have not
        // retired yet. Large barrierUs with low busyUs is the load-imbalance
        // signature; ~0 means the dispatcher absorbed the work itself and the pool
        // contributed nothing.
        const unsigned long long w0 = st ? qpcTicks() : 0;
        std::unique_lock<std::mutex> lk(p->m);
        p->cvDone.wait(lk, [&] {
            return slot.doneChunks.load(std::memory_order_acquire) >= nParts;
        });
        if (st) g_stBarrierTicks.fetch_add(qpcTicks() - w0, std::memory_order_relaxed);
        ewT1 = std::chrono::steady_clock::now();
    }
    engthrWaitNote("jobBarrier", tag,
                   std::chrono::duration<double, std::milli>(ewT1 - ewT0).count(), -1, ewT1);

    // ---- RELEASE THE SLOT ------------------------------------------------------
    // Strictly AFTER the barrier, which is what makes `slot.fn = &fn` safe: the
    // referent is the caller's argument and the caller is still inside this call.
    slot.fn = nullptr;
    slot.owned.store(false, std::memory_order_release);
    // Take g_slotMu before notifying so a dispatcher that has evaluated the
    // "no free slot" predicate but not yet parked cannot miss this release.
    { std::lock_guard<std::mutex> lk(g_slotMu); }
    g_slotCv.notify_all();

    // (The census in-flight window closes when `censusWin` destructs on return —
    // i.e. AFTER the slot is released, so the window covers slot-wait time too.
    // `ovl > 0` now means two dispatchers genuinely overlapped, which is the state
    // this rung SUPPORTS rather than the one the gate was preventing.)

    // One invocation-count per dispatch (chunk cycles were accumulated above with
    // count=0). The count column is the redundancy-audit signal in [THREAD-LEDGER-JOBS].
    if (acc) ThreadLedger_JobAccum(tag, 0, 1);
    if (st) g_stDispatchTicks.fetch_add(qpcTicks() - dTop, std::memory_order_relaxed);
}

// ---------------------------------------------------------------------------
// L0 INSTRUMENT-ONLY entry points (JOBSYS design 2026-08-05 §4 L0).
// ---------------------------------------------------------------------------

void job_dispatch_census(JobDispatchCensus* out, bool reset) {
    if (!out) return;
    std::memset(out, 0, sizeof(*out));

    // The serial tally lives outside the pool mutex and survives a never-created pool.
    out->serialDispatch = g_serialDispatch.load(std::memory_order_relaxed);
    if (reset) g_serialDispatch.store(0, std::memory_order_relaxed);

    // [JOBSYS-GATE] activations. Relaxed atomics, read before the census mutex:
    // this snapshot is a window tally, not a consistent instant, and the two
    // counters are only ever compared to each other and to `dispatches`.
    out->gateUncontended = g_gateUncontended.load(std::memory_order_relaxed);
    out->gateContended   = g_gateContended.load(std::memory_order_relaxed);
    if (reset) {
        g_gateUncontended.fetch_sub(out->gateUncontended, std::memory_order_relaxed);
        g_gateContended.fetch_sub(out->gateContended,     std::memory_order_relaxed);
    }

    // JOBSYS-1: the census counters live under their OWN mutex now (upstream of the
    // dispatch gate), so reading them no longer needs the pool to exist. A census
    // taken before the first parallel dispatch reports honest zeroes instead of
    // silently skipping the fields, and it still never CREATES the pool (that would
    // be an instrument with a side effect — 8 threads spawned by a log line).
    std::lock_guard<std::mutex> lk(g_censusMu);
    out->dispatches       = g_dispatchTotal;
    out->overlaps         = g_overlapTotal;
    out->maxInFlight      = g_maxInFlight;
    out->nDispatchers     = g_nDispatchers;
    out->dispatchOverflow = g_dispatchOverflow;
    // `nDispatchers` is CUMULATIVE and the tid population CHURNS (GHC recycles the
    // OS worker behind a blocked `safe` FFI call), so it climbed to 52-58 within
    // five minutes on the 08-06 leg while only ~3 threads dispatched in any given
    // window. Quoting it as "the number of dispatchers" is wrong in the other
    // direction from the old clamp. `nActive` is the honest per-window answer.
    out->nActive = 0;
    for (int i = 0; i < g_nDispatchers && i < JOB_MAX_DISPATCHERS; ++i) {
        out->tid[i]   = g_dispatchers[i].tid;
        out->count[i] = g_dispatchers[i].count;
        if (g_dispatchers[i].count) ++out->nActive;
    }
    if (reset) {
        g_dispatchTotal = 0;
        g_overlapTotal  = 0;
        // NOT reset: it is a whole-run "the table was too small" flag, and a
        // per-window reset would let it flicker to 0 and be read as "fine".
        g_maxInFlight   = g_inFlight;   // NOT 0 — a dispatch may be in flight right now
        for (int i = 0; i < g_nDispatchers; ++i) g_dispatchers[i].count = 0;
        // g_nDispatchers is deliberately NOT reset: a dispatcher that goes quiet for a
        // window must stay visible as a 0-count row, otherwise "only one dispatcher"
        // and "the second dispatcher was idle this window" print identically.
    }
}

// ---------------------------------------------------------------------------
// J0(c) — pool self-measurement snapshot + [JOBPOOL] print.
// ---------------------------------------------------------------------------

void job_pool_stats(JobPoolStats* out, bool reset) {
    if (!out) return;
    std::memset(out, 0, sizeof(*out));

    // Never CREATE the pool from an instrument (8 threads spawned by a log line
    // would be an instrument with a side effect). A stats read before the first
    // parallel dispatch reports honest zeroes with nWorkers=0.
    JobPool* p = g_jobPool;
    out->nWorkers = p ? static_cast<unsigned>(p->nWorkers) : 0u;

    const unsigned long long now = qpcTicks();
    const unsigned long long ws  = g_stWindowStartTicks.load(std::memory_order_relaxed);
    out->windowMs = (ws && now > ws && qpcTicksPerUs() > 0.0)
                  ? static_cast<double>(now - ws) / (qpcTicksPerUs() * 1000.0)
                  : 0.0;

    const unsigned nSlots = out->nWorkers ? out->nWorkers : JOB_MAX_RUNNER_SLOTS;
    for (unsigned i = 0; i < nSlots && i < JOB_MAX_RUNNER_SLOTS; ++i) {
        const unsigned long long b = g_runner[i].busyTicks.load(std::memory_order_relaxed);
        const unsigned long long d = g_runner[i].idleTicks.load(std::memory_order_relaxed);
        out->wBusyUs[i] = ticksToUs(b);
        out->wIdleUs[i] = ticksToUs(d);
        out->wChunks[i] = g_runner[i].chunks.load(std::memory_order_relaxed);
        out->wParks[i]  = g_runner[i].parks.load(std::memory_order_relaxed);
        out->wWakes[i]  = g_runner[i].wakes.load(std::memory_order_relaxed);
        if (reset) {
            g_runner[i].busyTicks.fetch_sub(b, std::memory_order_relaxed);
            g_runner[i].idleTicks.fetch_sub(d, std::memory_order_relaxed);
            g_runner[i].chunks.fetch_sub(out->wChunks[i], std::memory_order_relaxed);
            g_runner[i].parks.fetch_sub(out->wParks[i],   std::memory_order_relaxed);
            g_runner[i].wakes.fetch_sub(out->wWakes[i],   std::memory_order_relaxed);
        }
    }

    // Subtract-what-was-read (not store-0) so a concurrent dispatch's increment
    // between the load and the reset is carried into the next window instead of
    // being silently dropped. The counters are a tally, not an instant.
    auto take = [&](std::atomic<unsigned long long>& a) {
        const unsigned long long v = a.load(std::memory_order_relaxed);
        if (reset) a.fetch_sub(v, std::memory_order_relaxed);
        return v;
    };
    out->dispatches  = take(g_stDispatches);
    out->dBusyUs     = ticksToUs(take(g_stDispBusyTicks));
    out->dChunks     = take(g_stDispChunks);
    out->gateWaitUs  = ticksToUs(take(g_stGateWaitTicks));
    out->queueWaitUs = ticksToUs(take(g_stQueueWaitTicks));
    out->barrierUs   = ticksToUs(take(g_stBarrierTicks));
    out->dispatchUs  = ticksToUs(take(g_stDispatchTicks));
    out->chunkTotal  = take(g_stChunkTotal);
    out->maxQueueDepth = g_stMaxQueueDepth.load(std::memory_order_relaxed);
    if (reset) {
        g_stMaxQueueDepth.store(0, std::memory_order_relaxed);
        g_stWindowStartTicks.store(now, std::memory_order_relaxed);
    }
}

void job_pool_stats_tick(unsigned long long frameCount) {
    if (!jobStatsEnabled()) return;

    // 601 = PRIME. Coprime to 240 / 60 / 30 / 4 (the whole render instrument
    // family) and to 241 (L2-R5's period). It re-coincides with the 600-frame
    // [THREAD-LEDGER] window only every 600*601 = 360,600 frames, so neither
    // instrument can systematically sample the other's boundary frame. Rule 6,
    // the 241 precedent.
    constexpr unsigned long long kPeriod = 601;

    static unsigned long long s_lastPrinted = ~0ull;
    if (frameCount == s_lastPrinted) return;            // multi-path same-frame dedupe
    if (frameCount == 0 || (frameCount % kPeriod) != 0) return;
    s_lastPrinted = frameCount;

    JobPoolStats s;
    job_pool_stats(&s, true);

    // A window that saw no dispatches at all still prints — silence and zero must
    // not look the same (that is the trivial-zero trap this arc caught twice).
    const double wf = (s.windowMs > 0.0) ? (s.windowMs) : 0.0;
    fprintf(stdout,
        "[JOBPOOL] f=%llu win=%.0fms period=601(prime) workers=%u disp=%llu chunks=%llu "
        "qDepthMean=%.1f qDepthMax=%u | perDispatchUs: wall=%.1f gateWait=%.1f queueWait=%.1f barrier=%.1f "
        "| dispatcherRanChunks=%llu busyUs=%llu",
        frameCount, wf, s.nWorkers, s.dispatches, s.chunkTotal,
        s.dispatches ? static_cast<double>(s.chunkTotal) / static_cast<double>(s.dispatches) : 0.0,
        s.maxQueueDepth,
        s.dispatches ? static_cast<double>(s.dispatchUs)  / static_cast<double>(s.dispatches) : 0.0,
        s.dispatches ? static_cast<double>(s.gateWaitUs)  / static_cast<double>(s.dispatches) : 0.0,
        s.dispatches ? static_cast<double>(s.queueWaitUs) / static_cast<double>(s.dispatches) : 0.0,
        s.dispatches ? static_cast<double>(s.barrierUs)   / static_cast<double>(s.dispatches) : 0.0,
        s.dChunks, s.dBusyUs);
    fprintf(stdout, "\n");

    // Per-worker rows. busyPct is against the WINDOW WALL, so it answers the one
    // question the pool could not answer before: "were you busy?" A worker at 2%
    // busy / 98% parked is the pool telling you the fan-out is not the limiter.
    fprintf(stdout, "[JOBPOOL-W] f=%llu", frameCount);
    for (unsigned i = 0; i < s.nWorkers && i < JOB_MAX_RUNNER_SLOTS; ++i) {
        const double busyPct = (wf > 0.0)
            ? 100.0 * (static_cast<double>(s.wBusyUs[i]) / 1000.0) / wf : 0.0;
        fprintf(stdout, " w%u[busy=%.2f%% chunks=%llu idleMs=%.0f parks=%llu wakes=%llu]",
                i, busyPct, s.wChunks[i],
                static_cast<double>(s.wIdleUs[i]) / 1000.0,
                s.wParks[i], s.wWakes[i]);
    }
    fprintf(stdout, "\n");
    fflush(stdout);
}

namespace {

// Physical core count. GetProcAddress'd for MinGW-w64 header independence, same
// discipline as thread_ledger.cpp's counter APIs. Returns 0 when unavailable —
// the caller prints "?" rather than inventing a number.
unsigned physicalCoreCount() {
#if defined(_WIN32)
    // Deliberately the NON-Ex API: it needs only _WIN32_WINNT>=0x0501 (the Ex form
    // needs 0x0601 and this tree sets _WIN32_WINNT nowhere, so the Ex struct may not
    // be declared under some MinGW-w64 header defaults). Its documented limitation —
    // blind above 64 logical processors / multiple processor groups — cannot bite a
    // 12-logical box, and the fallback below is "print ?", never a fabricated number.
    using PFN_GLPI = BOOL (WINAPI*)(PSYSTEM_LOGICAL_PROCESSOR_INFORMATION, PDWORD);
    HMODULE k32 = ::GetModuleHandleW(L"kernel32.dll");
    if (!k32) return 0;
    auto fn = reinterpret_cast<PFN_GLPI>(
        reinterpret_cast<void*>(::GetProcAddress(k32, "GetLogicalProcessorInformation")));
    if (!fn) return 0;

    DWORD len = 0;
    if (fn(nullptr, &len) || ::GetLastError() != ERROR_INSUFFICIENT_BUFFER) return 0;
    const size_t stride = sizeof(SYSTEM_LOGICAL_PROCESSOR_INFORMATION);
    if (len == 0 || (len % stride) != 0) return 0;
    std::vector<SYSTEM_LOGICAL_PROCESSOR_INFORMATION> buf(len / stride);
    if (!fn(buf.data(), &len)) return 0;

    unsigned cores = 0;
    for (const auto& rec : buf) {
        if (rec.Relationship == RelationProcessorCore) ++cores;
    }
    return cores;
#else
    return 0;
#endif
}

}  // namespace

unsigned job_physical_core_count() {
    // Cached: the topology query allocates and cannot change at runtime. 0 stays 0
    // (unavailable), and re-querying a permanently-unavailable API every window
    // would be pure waste. Benign init race — every racer computes the same value.
    static std::atomic<unsigned> s_cached{0xFFFFFFFFu};
    unsigned v = s_cached.load(std::memory_order_relaxed);
    if (v == 0xFFFFFFFFu) {
        v = physicalCoreCount();
        s_cached.store(v, std::memory_order_relaxed);
    }
    return v;
}

void job_budget_publish() {
    static std::atomic<bool> s_done{false};
    bool expected = false;
    if (!s_done.compare_exchange_strong(expected, true)) return;   // once per process

    unsigned hw = std::thread::hardware_concurrency();
    if (hw == 0) hw = 2;
    const unsigned phys = job_physical_core_count();   // one source of truth (see header)

    // Re-derive each pool's size so the line prints correctly BEFORE any pool is
    // lazily created (all four C++ pools are lazy or startup-time, and this runs at
    // engine init).
    //
    // J0(d) 2026-08-06 — THE PROVENANCE STRINGS WERE STALE, AND THIS ONE WAS ALSO A
    // SECOND COPY OF THE CODE IT CITES. Both defects fixed:
    //
    //  (1) job-worker no longer re-implements the clamp — it CALLS
    //      job_pool_worker_count(), the same function jobPool() calls, and prints
    //      the __LINE__ anchored AT that clamp. The old row transcribed the
    //      expression AND cited job_system.cpp:112, which was 113 lines away from
    //      the live sizing (it lives in jobPool()). An instrument whose job is to
    //      make mis-sizing visible was itself a wrong-copy-at-birth.
    //
    //  (2) The other four file:lines were re-verified against master 6aabfa80 and
    //      two were wrong:
    //        vk-cmd-worker  cited vk_engine.cpp:9263  -> ACTUAL :9781
    //                       (VulkanEngine::initWorkerCommandPools; MT_MAX_WORKERS=8
    //                        is vk_engine.h:500, so the min(hw-1,8) shape is right)
    //        j2c-decode     cited j2c_decode.cpp:590  -> ACTUAL :601-609
    //                       (and the printed expression omitted the FINAL
    //                        clamp(...,1,64) applied after the env override — so a
    //                        reader could not reproduce the printed number from the
    //                        printed expression when the env var was set)
    //        occl-worker    cited occlusion.cpp:416   -> CORRECT (occl::pool())
    //        nvj2k-slots    cited nvjpeg2k_decode.cpp:132 -> CORRECT (kPoolSize)
    //                       (row and file both deleted 2026-10-28, NVJ-DELETE)
    //      Function names are printed alongside the lines now: a line number drifts
    //      silently on any edit above it, a symbol does not.
    // C3 2026-08-13 — AND THIS BLOCK WAS ABOUT TO BECOME A LIE.
    //
    // Every line below used to re-derive its own number. That was already the defect
    // J0(d) fixed for ONE row (job-worker) and left standing for the other four; with
    // C3 it becomes actively wrong rather than merely duplicated, because on a box with
    // more than 8 physical cores the authority sizes the job pool to 16 while a local
    // clamp(hw-2,2,8) would still print 8 — an instrument whose entire purpose is to
    // make mis-sizing visible, reporting a mis-size that is not there and hiding one
    // that is. All five rows now read pool_sizing(), the same struct the pools
    // themselves are built from, in BOTH modes.
    const PoolSizing& psz = pool_sizing();
    const unsigned nJob    = psz.jobWorkers;
    const unsigned nParrec = psz.vkCmdWorkers;
    const unsigned nOccl   = psz.occlWorkers;
    int j2c = (int)psz.j2cThreads;
    // j2c applies a second clamp AFTER the env override; reproduce it so the
    // printed number and the printed expression agree even when the env is set.
    if (const char* jv = og_getenv("OPENGIRL_J2C_DECODE_THREADS")) {
        char* e = nullptr; long n = std::strtol(jv, &e, 10);
        if (e != jv) j2c = (int)n;
    }
    if (j2c < 1) j2c = 1; if (j2c > 64) j2c = 64;

    // ONE line. Every C++ pool sizes off hardware_concurrency() = LOGICAL processors;
    // the GHC RTS was deliberately retuned to PHYSICAL (-N6, 2026-07-12 A/B that
    // reverted -N12). If logical != physical below, every pool on this line is sized
    // against a core count the machine does not have.
    char physStr[16];
    if (phys) snprintf(physStr, sizeof(physStr), "%u", phys);
    else      snprintf(physStr, sizeof(physStr), "?");   // never fabricate a core count

    fprintf(stdout,
        "[JOBSYS] cores: logical=%u physical=%s basis=hardware_concurrency(LOGICAL)%s | "
        "pools: job-worker=%u[pool_sizing().jobWorkers job_system.cpp:%d] "
        "vk-cmd-worker=%u[pool_sizing().vkCmdWorkers vk_engine.cpp initWorkerCommandPools()] "
        "j2c-decode=%d[pool_sizing().j2cThreads then env then clamp(1,64) j2c_decode.cpp j2c::pool() env=OPENGIRL_J2C_DECODE_THREADS] "
        "occl-worker=%u[pool_sizing().occlWorkers occlusion.cpp occl::pool()] "
        "| engine-owned OS threads=%u (+1 tam-bc7-writer +1 hang-watchdog +1 engine-frame)\n",
        hw, physStr,
        // C3: the logical/physical split is no longer an accident to be warned about --
        // it is a decision, taken once in pool_sizing() and stated in [POOLSIZE]. The
        // warning is therefore mode-aware: it still fires for the legacy arm, where the
        // disagreement is real and unmanaged, and is retired for the authority.
        (phys && phys != hw)
            ? (psz.legacy ? " <<< MIS-SIZED: pools below are sized off LOGICAL, RTS uses PHYSICAL"
                          : " (C3: native pools LOGICAL, RTS caps PHYSICAL -- deliberate, see [POOLSIZE])")
            : "",
        nJob, kJobPoolSizingLine, nParrec, j2c, nOccl,
        nJob + nParrec + (unsigned)j2c + nOccl + 3u);
    fflush(stdout);
}
