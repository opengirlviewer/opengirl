#pragma once

#include <cstddef>
#include <functional>

// Generic fork-join job system — a reusable thread pool for embarrassingly parallel
// compute (disjoint-indexed scratch writes). This header documents the thread-locality
// contract and usage pattern.
//
// USAGE:
// 1. Define a pure function fn(size_t begin, size_t end) that writes to disjoint
//    (begin..end) indices of a scratch buffer (e.g., a pre-sized vector indexed by
//    input element i). No shared state mutations, no callbacks into non-thread-safe
//    engine systems (TextureManager, SceneGraph, Vulkan).
//
// 2. Call job_parallel_for(count, fn) — it will run fn(i..j) across the pool,
//    partitioning [0, count) into chunks distributed to workers + the calling thread.
//    BLOCKS until all chunks complete (fork-join).
//
// 3. After job_parallel_for returns, the calling thread reads the scratch buffer in
//    serial, applies results to shared state (write out[n], insert maps, etc.).
//
// Two-pass invariant (PROVEN by oracle): parallel compute into disjoint-indexed POD
// scratch → serial in-order apply by the caller on the render thread.
//
// THREAD-LOCALITY CONTRACT:
// - Workers ONLY run fn, which is a PURE function (no side effects on engine state).
// - fn must not call Vulkan, TextureManager, SceneGraph, or any non-thread-safe API.
// - All shared-structure mutations (maps, vectors, GPU commands) happen in the
//   serial apply pass, AFTER job_parallel_for returns.
// - Do NOT use engine-owned state (g_textureCache, g_materialCache, etc.) inside fn.
//   If needed, do a FIND-ONLY read on frozen caches, cache misses in thread-local lists,
//   and drain them serially after the parallel pass.
// - **fn MUST NOT CALL job_parallel_for** (still NON-REENTRANT after J1). Before J1
//   this self-deadlocked on the dispatch gate — obvious and immediate. With
//   multi-slot dispatch a nested call would instead SUCCEED, take a slot, and
//   quietly consume the workers the outer dispatch is waiting on: worker starvation
//   that presents as a hang with nothing pointing at the cause. So a TLS depth
//   counter now aborts loudly at the offending call. Nesting BELOW serialCutoff
//   runs inline on the calling thread and remains legal (it takes no slot).
// - THE SCENE-LOCK RAIL (L2-R1 §3, absolute, unchanged by J1): never hold the scene
//   shared_lock across job_parallel_for. Snapshot to POD under the lock, RELEASE,
//   then shard.

void job_parallel_for(size_t count, const std::function<void(size_t, size_t)>& fn,
                      const char* tag = "untagged", size_t serialCutoff = 64);
// Dispatch fn over [0, count) partitioned into chunks, run on the pool + calling thread,
// BLOCK until all chunks complete.
//
// `serialCutoff` (default 64) is the count below which the dispatch runs SERIALLY on the
// calling thread (dispatch overhead not worth it). Callers whose per-element work is much
// heavier than the generic sub-µs skinned-build record (e.g. PALSOLVE-MT's ~tens-of-µs
// per-avatar eval+solve) may pass a LOWER cutoff to fan out at smaller counts. Existing
// callers omit it and keep the byte-identical 64 behaviour.
//
// `tag` (const char* string literal, default "untagged") names this dispatch for the
// thread ledger's per-window job accounting: each chunk's retired cycles accumulate
// under the tag, and one invocation-count is added per dispatch. Top tags by cycles +
// their invocation counts print in the [THREAD-LEDGER-JOBS] line — same-tag count
// explosion is the redundancy-audit signal (same work done many times).
//
// - count == 0: returns immediately (no-op).
// - count < serialCutoff (default 64): runs serially on the calling thread (avoids
//   dispatch overhead).
// - count >= serialCutoff: partitions [0, count) into ~(nWorkers+1) chunks, dispatches to
//   the pool, calling thread also claims and runs chunks (work-stealing), then waits for
//   all chunks to finish.
//
// Pool size = std::max(2u, std::min(8u, hardware_concurrency()-2)). Workers are persistent
// (created once, lazily on first use) and sleep on a condition variable when idle.
// No lost wakeups: done-counter under mutex, waiter loops on predicate under lock.
//
// J1 2026-08-06 — CONCURRENT DISPATCHERS. The pool holds kSlots=8 INDEPENDENT
// dispatch slots, each owning its own fn / tag / chunks / cursor / done-counter /
// epoch. Dispatchers no longer take turns behind a process-wide mutex, so a
// dispatch issued by the SDB worker can no longer block the engine frame thread.
//   * a dispatcher participates in ITS OWN SLOT ONLY — helping another slot would
//     put an unbounded foreign fn on a frame-critical thread;
//   * NO FREE SLOT falls back to today's exact behaviour (block until one frees).
//     It never runs inline, which would change ordering and timing under load;
//   * CHUNKING ARITHMETIC IS UNCHANGED, so N-invariance is untouched and every
//     existing oracle stays exactly as valid as it was;
//   * `fn` is held BY POINTER, not copied. The dispatcher blocks until its own
//     barrier, so the caller's argument strictly outlives every chunk.
//
// EXCEPTION CONTRACT: fn MUST NOT throw. The intended workload is POD compute (writing
// disjoint scratch elements) which cannot throw. If fn throws anyway, the barrier would
// otherwise deadlock (the throwing chunk never increments the done-counter), so this
// implementation calls std::terminate() — a LOUD abort, never a silent skip / hang.

// ---------------------------------------------------------------------------
// L0 (JOBSYS design 2026-08-05, §4 L0) — INSTRUMENT ONLY. No behaviour change.
// ---------------------------------------------------------------------------
//
// §2.4 named a STRUCTURAL HAZARD and explicitly did not claim it as a bug:
// job_parallel_for keeps ONE dispatch slot in a process-global JobPool (fn,
// chunks, nextChunk, doneChunks, epoch). Two dispatcher threads exist by
// construction — `engine-frame` (draw_builder skBuildSlot-slim) and an arbitrary
// RTS worker (anim_solve aunit-solve, reached through a `safe` FFI import). If two
// dispatches ever OVERLAP in wall time, the second overwrites the first's state and
// both barriers mis-count.
//
// This census COUNTS overlaps rather than asserting on them (per the design: prove
// or kill it in one leg, do not add a new abort path to the frame).
//
// JOBSYS-1 2026-08-06 — CENSUS SITE: **UPSTREAM OF THE DISPATCH GATE**.
//
// job_parallel_for now holds a process-wide gate across the whole parallel dispatch
// (the hazard above is real and its worst case is an out-of-bounds scratch write,
// not a mis-counted barrier). Had the census stayed where it was — inside the pool
// mutex, which the gate now precedes — `overlaps` would be 0 and `maxInFlight` 1
// BY CONSTRUCTION, and reporting them as "no overlap occurred" would be a vacuous
// oracle. So the counters moved to their own mutex taken at FUNCTION ENTRY.
//
// READ THEM THIS WAY:
//   overlaps    > 0  =>  two threads were inside job_parallel_for at once. Without
//                        the gate that IS the corruption window. It does NOT mean
//                        corruption happened — it means the gate was load-bearing.
//   maxInFlight > 1  =>  same, as a high-water mark (2 = one waiter, etc).
//   gateContended    =>  the same event counted at the gate itself. It should track
//                        `overlaps` closely; a large divergence means one of the two
//                        instruments is wrong and neither should be quoted.
//
// The in-flight window spans arrival -> barrier complete, INCLUDING gate-wait time,
// because a dispatcher blocked on the gate is precisely a dispatcher that would
// otherwise have been mutating the shared dispatch slot.

// J0(d) 2026-08-06 — THE DISPATCHER TABLE WAS A CLAMP, NOT A COUNT.
//
// This table was 8 entries and `dispatchers=8` printed as if it were a
// measurement. It is not: it is a saturation, and anyone sizing off it is
// sizing off the clamp.
//
// SIZED OFF A MEASUREMENT, TWICE. The first raise here was 64, justified off
// jobsys1's "17 distinct dispatcher threads". Then the 08-06 leg was actually
// read, and the real number on a 5-minute TestVenue leg is **52-58 distinct
// dispatcher OS threads per window** — three times jobsys1's figure and seven
// times the old clamp. 64 would have had 1.1x headroom, which is not headroom.
// Raised to 256.
//
//   * the dispatcher set is NOT one thread per dispatch SITE. The SDB worker and
//     anim_solve reach job_parallel_for through `safe` FFI from Haskell green
//     threads that migrate across RTS capabilities, and GHC hands a blocked safe
//     call to a fresh OS worker. So the distinct-tid count is a function of RTS
//     WORKER CHURN OVER THE RUN, not of the code — it has no small static bound,
//     which is exactly why a clamp read as a count is dangerous here;
//   * the table is CUMULATIVE by design (`g_nDispatchers` is deliberately never
//     reset, so a dispatcher that goes quiet stays visible as a 0-count row).
//     Cumulative + churning means it grows monotonically for the life of the
//     process. **No fixed size is therefore ever "enough" on a long soak** —
//     which is why `dispatchOverflow` below, not the table size, is the
//     load-bearing signal, and why `dispActive` (rows with count>0 THIS window)
//     is the number a reader actually wants;
//   * a slot is 16 bytes, so 256 slots is 4 KB of static data, and the hot-path
//     scan in censusEnter walks `g_nDispatchers` — the REAL count — never the
//     clamp. An unused slot costs literally nothing.
//
// And because a bound with no overflow counter is the same silent-clamp defect
// one size larger, `dispatchOverflow` counts dispatches whose thread could not
// be seated, and is NOT reset per window (a whole-run flag that flickered to 0
// would be read as "fine").
#define JOB_MAX_DISPATCHERS 256

struct JobDispatchCensus {
    unsigned long long dispatches;     // total job_parallel_for parallel dispatches
    unsigned long long serialDispatch; // dispatches that took the serial-cutoff path
    unsigned long long overlaps;       // dispatches that ARRIVED while another was in flight
    unsigned int       maxInFlight;    // high-water mark of concurrent arrivals (1 = no overlap)
    int                nDispatchers;   // distinct dispatcher OS threads seen EVER (cumulative)
    int                nActive;        // rows with count>0 THIS window -- see below
    unsigned int       tid[JOB_MAX_DISPATCHERS];   // OS thread id per dispatcher slot
    unsigned long long count[JOB_MAX_DISPATCHERS]; // dispatch count per slot
    unsigned long long dispatchOverflow;// dispatches whose thread found no free identity slot
    // [JOBSYS-GATE] — the gate's OWN activation counters. A robustness path that
    // does not count its activations converts errors into silence: without these,
    // "the gate never fired" and "the gate is not there" print identically.
    unsigned long long gateUncontended; // acquired a dispatch slot with NO waiting
    unsigned long long gateContended;   // had to BLOCK behind another dispatcher
};

// Snapshot the dispatcher-identity census. `reset` zeroes the window counters
// (the dispatcher-identity TABLE persists — identities are few and stable, and
// a per-window reset would hide the fact that a dispatcher went quiet).
void job_dispatch_census(JobDispatchCensus* out, bool reset);

// Print the one-line [JOBSYS] sizing budget: logical vs physical cores side by
// side with every C++ pool's size AND the expression that produced it. Every
// engine pool sizes off hardware_concurrency() (LOGICAL), which on a 6-physical
// / 12-logical box is 2x the core count the GHC RTS was deliberately tuned to
// (-N6, "one cap per physical core", opengirlH.cabal). Publishing it makes that
// mis-sizing visible in every future log instead of requiring a code read.
// Idempotent: prints once per process.
void job_budget_publish();

// Physical (not logical) processor core count, or 0 when the Win32 topology query
// is unavailable — callers print "?" rather than inventing a number. Exposed so the
// [BMAP] core-utilisation denominator and the [JOBSYS] budget line read the SAME
// number from the SAME code (a second local copy of this query would be a
// wrong-copy-at-birth waiting to drift). Result is cached after the first call.
unsigned job_physical_core_count();

// The ONE definition of the job pool's worker count. Both jobPool() (which creates
// the threads) and job_budget_publish() (which prints the budget line) call THIS,
// so the published number and the live pool can never disagree. Before J0 these
// were two hand-written copies of the same clamp in the same file — the exact
// wrong-copy-at-birth shape, sitting inside the instrument whose whole job is to
// make mis-sizing visible.
unsigned job_pool_worker_count(unsigned hw);

// ---------------------------------------------------------------------------
// C3 2026-08-13 — THE POOL-SIZING AUTHORITY.
// ---------------------------------------------------------------------------
//
// Rung C3 of _RENDERTHREAD_CAMPAIGN_2026-08-12.md. Before this, SIXTEEN places in
// this process chose a concurrency number and SIX of them independently re-derived
// the same clamp shape off hardware_concurrency(). The RTS was a hardcoded -N6
// against five native pools sized off LOGICAL, and MeshCache budgeted nproc-12
// against capabilities the RTS would never hand it. job_budget_publish() already
// PRINTED that disagreement; this retires it.
//
// ONE derivation, in ONE place, consumed by every site. The governing principle —
// and the reason a whole-viewer A/B of this rung is a null BY CONSTRUCTION on every
// box the fleet owns:
//
//   *** each row keeps its EXISTING expression; only its hard ceiling is replaced,
//       by a physEff-derived ceiling that is EQUAL TO the old constant whenever
//       physEff is at or below it. ***
//
// Every box we own has physEff <= 8, so every row reproduces today's integer here.
// The ceilings lift ONLY above that, which is exactly the 32-thread class the
// campaign names as the binding constraint ("the 8-worker clamp and -N6, not
// Amdahl", §5). Sizing is not monotone in "more": the same incoherent MeshCache
// site is oversized on a 32-thread box (20 Haskell threads onto 6 capabilities)
// and starved on this one, simultaneously.
//
// PHYSICAL vs LOGICAL, decided once and stated (both are used, deliberately):
//   * native worker pools (job, vk-cmd, j2c, laneShards) stay sized off LOGICAL —
//     memcpy/decode/record work, where SMT converts. Unchanged from today.
//   * the GHC capability count is sized off PHYSICAL, because a capability is a
//     Haskell-scheduler slot whose dominant cost when oversubscribed is STW GC
//     sync — precisely what the 2026-07-12 A/B measured when it reverted -N12 to
//     -N6 (opengirlH.cabal:529-544). C3 KEEPS that finding and turns it into a
//     derivation instead of a literal that happens to be right on one box.
//   * occlusion keeps a fixed ceiling of 4: a latency-tolerant background pool.
//     Not everything must scale. The value here is that the decision is stated.
//
// This struct changes HOW MANY workers exist. It never changes WHERE work runs:
// no forkIO is added, no lane is moved, no PIN class is altered (CLAUDE.md §PIN
// TAXONOMY rule 2/3 are not engaged, and this rung makes no SE_max claim).
//
// Opt-OUT only, per CLAUDE.md: OPENGIRL_POOL_SIZING=legacy restores every site's
// pre-C3 expression verbatim and suppresses the setNumCapabilities call. Default
// is the authority.
struct PoolSizing {
    // ---- inputs, as read ---------------------------------------------------
    unsigned logical;        // std::thread::hardware_concurrency(), 0 => detection failed
    unsigned physical;       // job_physical_core_count(), 0 => topology unavailable
    unsigned physEff;        // physical, or max(1, logical/2) when unavailable.
                             // NEVER printed as `physical` — a fallback must not be
                             // mistakable for a measurement.
    unsigned logicalEff;     // logical, or 2 when detection failed. ONE fallback,
                             // replacing three that disagreed (2 / 4 / 4).
    int      legacy;         // 1 = OPENGIRL_POOL_SIZING=legacy

    // ---- derived rows ------------------------------------------------------
    unsigned rtsCaps;        // GHC capabilities            clamp(physEff, 2, 16)
    unsigned jobWorkers;     // job_system pool             clamp(L-2, 2, max(8, min(P,16)))
    unsigned vkCmdWorkers;   // PARREC cmd recording        clamp(L-1, 1, MT_MAX_WORKERS)
    unsigned occlWorkers;    // occlusion                   clamp(L-2, 1, 4)
    unsigned j2cThreads;     // CPU J2C decode              clamp(L-4, 2, max(12, P))
    unsigned laneShards;     // scene_object_manager lanes  == jobWorkers
    unsigned skinWorkers;    // SkinWorkerPool              max(1, caps-3)
    unsigned worker2Threads; // SDB ConsumerPool            clamp(caps-3, 1, max(3, caps/2))
    unsigned meshLodWorkers; // async LOD decode            clamp(caps-4, 2, 8)

    // ---- ceilings that BIND, reported rather than hidden --------------------
    unsigned vkCmdDesired;   // what the derivation wanted before MT_MAX_WORKERS
    unsigned jobDesired;     // what it wanted before JOB_MAX_RUNNER_SLOTS
};

// The authority. Computed once (std::call_once) from hardware_concurrency() and
// job_physical_core_count(); every sizing site in the engine reads THIS.
const PoolSizing& pool_sizing();

// [POOLSIZE] — one line, at engine init: mode, L/P/SMT, every derived row with the
// expression that produced it, every declared-fixed row with its class, and the
// IMPLIED TOTAL NURSERY. The nursery is printed because -A256m is PER CAPABILITY
// and has no runtime setter: raising caps multiplies it (1.5 GB at 6 -> 4 GB at
// 16), and a multiplication nobody can see is the silent-request-replacement
// class. Idempotent.
void pool_sizing_publish();

// The engine rows, in printed order.
enum PoolSizingRow {
    PSR_JOB = 0,    // job_system pool
    PSR_VKCMD,      // PARREC command-recording workers
    PSR_OCCL,       // occlusion pool
    PSR_J2C,        // CPU J2C decode pool
    PSR_LANE,       // scene_object_manager lane shards
    PSR_COUNT
};

// Each pool calls this AT THE MOMENT IT CONSTRUCTS ITS THREADS, with the count it
// actually created — never with the count it intended. That distinction is the
// whole point: this rung's subject is exactly "what was asked for vs what runs",
// and the fleet's request-vs-outcome rule says score the readback, not the request.
// A row that never reports prints UNCREATED, which is a different statement from 0.
void pool_sizing_report_actual(int row, unsigned actual);

// [POOLSIZE-AUDIT-ENG] — intent vs reported-actual for all five engine rows, plus
// mismatches=N. Emitted UNCONDITIONALLY (a gated witness's silence means nothing).
// Idempotent. Call once per process, late enough that the lazy pools exist.
void pool_sizing_audit();

// Diagnostic scaffolding (the ONE category CLAUDE.md allows to default-OFF).
//   OPENGIRL_POOLSIZE_NEGCTL=1     construct exactly one pool one worker short of
//                                  intent, so pool_sizing_audit MUST report a
//                                  mismatch. Armed-and-silent = FAILED: it is what
//                                  gives every mismatches=0 its meaning.
//   OPENGIRL_POOLSIZE_FORCE_CAPS=n force rtsCaps (the production derivation is a
//                                  no-op on a 6-physical box, which would leave the
//                                  RTS lever the 32-thread claim rests on entirely
//                                  unwitnessed — a textbook clean-zero).
//   OPENGIRL_POOLSIZE_SIMULATE=LxP print the derivation for a hypothetical box and
//                                  DO NOT apply it.
int  pool_sizing_negctl();          // 1 when the NEGCTL is armed

// ---------------------------------------------------------------------------
// J0(c) 2026-08-06 — POOL SELF-MEASUREMENT.
// ---------------------------------------------------------------------------
//
// Before this, the pool had NO per-worker counters of any kind: no idle time, no
// chunk tally, no queue depth, no wait time, no per-dispatch wall clock. The only
// pool telemetry was dispatch COUNTS. The pool could not answer "were you busy?",
// which makes every "the pool is saturated" / "the pool is idle" claim in this
// campaign unfalsifiable and makes J1/J3/J4 impossible to price.
//
// RULE 6 COMPLIANCE (the sampler-measures-the-oracle class, L2-R4):
//  * these are UNCONDITIONAL ACCUMULATORS — every chunk, every park, every
//    dispatch is counted. They are NOT 1-in-N spot samples, so no phase-locked
//    collision with a periodic workload is possible;
//  * the PRINT rides a period of 601 frames — PRIME, therefore coprime to the
//    whole render instrument family (240/60/30/4) and to the 241 residue L2-R5
//    shipped. The [THREAD-LEDGER] 600-frame window and this one re-coincide only
//    every 600x601 frames, so neither can systematically sample the other's
//    boundary frame;
//  * NO CONTAINMENT: the bracket wraps `fn` and the condition-variable wait only.
//    It never encloses an oracle, and the print happens on the engine frame tick,
//    outside every oracle's own window.
//
// Opt-OUT only (CLAUDE.md: features ship default-on): OPENGIRL_JOBPOOL_STATS=0
// disables accumulation AND the print. That switch exists for exactly one purpose
// — the instrument-off A/B arm that tests J0's own falsifier ("if the counters
// move any timing, every prior bracket reading is suspect"). Same binary, same
// DLL hash, both arms.
//
// Times are microseconds, converted from QPC ticks at READ time (the hot path
// accumulates raw ticks — no division per chunk).

#define JOB_MAX_RUNNER_SLOTS 16   // pool workers; the pool clamps itself to 8

struct JobPoolStats {
    unsigned           nWorkers;        // live pool worker count (0 = pool never created)
    double             windowMs;        // wall ms this stats window spanned

    // ---- per-worker (index 0 .. nWorkers-1) --------------------------------
    unsigned long long wBusyUs[JOB_MAX_RUNNER_SLOTS];   // inside fn
    unsigned long long wIdleUs[JOB_MAX_RUNNER_SLOTS];   // parked on the work CV
    unsigned long long wChunks[JOB_MAX_RUNNER_SLOTS];   // chunks claimed AND run
    unsigned long long wParks[JOB_MAX_RUNNER_SLOTS];    // CV wait entries
    unsigned long long wWakes[JOB_MAX_RUNNER_SLOTS];    // CV wait exits

    // ---- dispatcher side (summed over every dispatcher thread) -------------
    unsigned long long dispatches;      // parallel dispatches opened this window
    unsigned long long dBusyUs;         // dispatcher time inside fn (it runs chunks too)
    unsigned long long dChunks;         // chunks the dispatchers ran themselves
    unsigned long long gateWaitUs;      // time BLOCKED behind another dispatcher.
                                        // THIS is the priority inversion in ms —
                                        // conPct says how OFTEN, this says how MUCH.
    unsigned long long queueWaitUs;     // publish -> first chunk claimed by anyone
                                        // (pool wake latency; the dispatcher itself
                                        //  can win this race, so 0 is legitimate)
    unsigned long long barrierUs;       // dispatcher time in the done-wait
    unsigned long long dispatchUs;      // whole parallel path, arrival -> return
    unsigned long long chunkTotal;      // chunks published (=> mean queue depth)
    unsigned int       maxQueueDepth;   // high-water chunks published in one dispatch
};

// Snapshot the pool counters. `reset` zeroes the window accumulators.
void job_pool_stats(JobPoolStats* out, bool reset);

// Engine frame tick for the pool's own instrument. Prints [JOBPOOL] every 601
// frames (see the coprimality note above). Call from the SAME site(s) as
// ThreadLedger_FrameTick; it dedupes on frameCount like that one does.
void job_pool_stats_tick(unsigned long long frameCount);
