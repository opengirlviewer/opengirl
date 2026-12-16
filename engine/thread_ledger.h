// thread_ledger.h — process-wide per-thread throughput ledger (v1).
//
// Directive ③ of `_UNIFIED_PERF_ROADMAP_2026-07-07.md` §1: before ANY thread
// fan-out we build the instrumentation that shows per-thread / per-core retired
// work so threading is DIRECTED by measured bottlenecks, not added blindly.
//
// SCOPE (v1, bounded): every process thread is sampled once per
// window (default 600 frames) via Toolhelp32 + QueryThreadCycleTime + GetThreadTimes,
// prints a [THREAD-LEDGER] block + a [THREAD-LEDGER-JOBS] tag line, and exposes a
// tiny FFI pull. Deep block-reason attribution (lock / queue-empty / FFI / GC) is a
// LATER stage — v1 reports RETIRED cycles (so a spinning thread is at least visible
// as user-time with low progress) + kernel/user FILETIME ms (directly wall-comparable).
//
// NOTE: retired cycles != throughput. A thread can burn cycles spinning on a lock.
// v1 makes the burn VISIBLE per named thread; stage-2 attributes WHY.
//
// All entry points are safe no-ops when the ledger is disabled or when the Win32
// counter APIs cannot be resolved (they are GetProcAddress'd for MinGW-w64 header
// independence). Thread-safe: JobAccum / ThreadCycles / RegisterThisThread may be
// called from job-pool workers. FrameTick runs on whichever thread owns the endFrame
// path (see below); SampleSummary / ExportRows may be called from any thread.
//
// ⛔ CORRECTED 2026-08-12 (LG1). THREE comments in this file and one in vk_engine.cpp
// used to say the ledger "runs on the render thread". All four were FALSE at the
// shipping `_engineThreadDepth = 2`, where `endFrameBody()` — which is where
// `ThreadLedger_FrameTick` is called from (`vk_engine.cpp:8616`) — is what the ENGINE
// thread runs. The claim was inherited from depth=0/1 and never revisited; it is the
// wrong-copy-at-birth class. Do not restore it. If you need to know which thread the
// tick ran on, read `tickTid=` off the `[LG1]` line — it is recorded, not asserted.

#pragma once

#include <cstdint>

// Called once per frame from the endFrame path (`vk_engine.cpp` endFrameBody), i.e. on
// the ENGINE frame thread at depth>=1 and on the render thread only at depth=0.
// Drives the window cadence internally (env OPENGIRL_THREAD_LEDGER=0 opt-out;
// OPENGIRL_THREAD_LEDGER_EVERY=N cadence, default 600). Primes baselines on the
// first call, prints on window boundaries. `frameCount` is the engine frame index.
//
// LG1: this call is CHEAP on every frame INCLUDING window boundaries. The per-frame path
// is four comparisons; at a boundary it computes the window's wall/span and hands the
// ~28 ms census (Toolhelp32 snapshot + ~90 thread-time round trips + a sort + ~18 stdio
// lines) to the dedicated `ledger-census` thread. Before LG1 that census ran inline here
// and blew the frame's barrier deadline once per 600 frames (35.15-42.85 ms of body time
// against 11.80 ms for an ordinary frame). Opt out with OPENGIRL_LEDGER_OFFTHREAD=0,
// which restores the inline form exactly and creates no thread.
void ThreadLedger_FrameTick(uint64_t frameCount);

// Stop and JOIN the census thread. Call from engine cleanup BEFORE any teardown, in the
// same position and for the same reason as `HangWatchdog_Shutdown()`: this thread writes
// to stdout, and a printing thread that outlives CRT/engine teardown is the banked
// post-shutdown AV class. Idempotent; a no-op if the thread was never created.
void ThreadLedger_Shutdown(void);

// Current-thread retired cycle count (QueryThreadCycleTime); 0 if unavailable.
// Used by the job system to bracket a chunk's execution.
uint64_t ThreadLedger_ThreadCycles();

// Accumulate job-tag accounting into the per-window table. `cycles` adds retired
// cycles for `tag`; `count` adds a dispatch/invocation count (the redundancy-audit
// signal — same-tag count explosion = duplicate work). Either may be 0.
//
// Hot-path safe: accumulation lands in a THREAD-LOCAL table (no global lock per call);
// the render thread merges every thread's window delta into the shared table once per
// window under a single mutex. A caller registers its thread-local table once (first
// accumulation). No-op (early return) when accounting is disabled.
void ThreadLedger_JobAccum(const char* tag, uint64_t cycles, uint32_t count);

// True iff per-job cycle accounting is enabled (OPENGIRL_THREAD_LEDGER != 0). Cheap
// relaxed-atomic read (primed once from env). The job system checks this BEFORE the
// per-chunk QueryThreadCycleTime brackets so OPENGIRL_THREAD_LEDGER=0 leaves ZERO new
// per-frame work on the parallel path (no cycle queries, no accumulation).
bool ThreadLedger_JobAccountingEnabled();

// Name the CALLING thread (SetThreadDescription). No-op if the API is unavailable.
// The Toolhelp snapshot picks the name up on the next window regardless.
void ThreadLedger_RegisterThisThread(const char* name);

// Role of the CALLING thread from its registered name (lane A [SCENE-COPY] attribution):
// 0 = hs-render/render-main, 1 = engine-frame, 2 = job-worker-N, 3 = other/unregistered.
uint32_t ThreadLedger_ThisThreadRole();

// FFI pull: fills a 6-slot uint32 array with the LAST printed window summary:
//   [0]=totalThreads [1]=procUserMs [2]=procKernelMs [3]=wallMs
//   [4]=impliedCoreUtilPermille (0..1000) [5]=topThreadMcyc
void ThreadLedger_SampleSummary(uint32_t* outMeta);

// [BMAP] machine-readable pull of the LAST printed window (2026-08-05).
//
// WHY a second pull next to SampleSummary: the bottleneck map has to RANK named
// threads against hs-render's phases and the scene worker's stages, and it has to
// tile — so it needs EVERY sampled row (the print stops at top-16, whose tail was
// measured at 3.8-4.5% of process cycles), not a 6-slot digest, and it needs the
// numbers the print rounds away (ms -> centi-ms) plus the physical core count.
//
//   haveSeq  the window sequence the caller already consumed. Returns -1 with
//            NOTHING written when no newer window exists — this is the cheap
//            per-frame poll (a few relaxed loads); the copy happens only on the
//            ~1-in-600 frames that close a window.
//   outNames caller buffer of maxRows*32 bytes; row i's NUL-terminated thread name
//            at outNames + i*32 (truncated to 31 chars).
//   outVals  caller buffer of maxRows*2 uint32; row i = [2i]=cpuCentiMs (user+kern
//            in hundredths of a ms), [2i+1]=Mcyc (retired cycles / 1e6).
//   outMeta  8 uint32 = [windowSeq, rowsTotal, procCpuCentiMs, wallCentiMs,
//                        logicalCoresSpanPacked, physicalCores, windowFrames, totalMcyc]
//            logicalCoresSpanPacked: low 16 bits = logical cores; bits 16-30 =
//            spanWindows-1; bit 31 = carrySaturated. The eight-word layout is unchanged.
//            rowsTotal may exceed the returned count when maxRows is the binding
//            limit; procCpuCentiMs always covers ALL rows, so a caller that drops
//            the tail can still book it as an explicit residual instead of losing it.
//
// Rows are ordered by retired cycles descending (the same order as the print).
// Returns rows written, or -1 when there is nothing new.
//
// ⛔ CORRECTED 2026-08-12 (LG1): this used to say "Render-thread caller (same thread as
// ThreadLedger_FrameTick)". It is called from Haskell every frame (`bmapTick`,
// `OpenGirl.hs:21042` via `renderer_thread_ledger_rows`) and is now genuinely a
// CROSS-THREAD reader: the writer is the `ledger-census` thread. That is safe because the
// window cache was always mutex-guarded with the sequence release-stored last, and LG1
// adds a completeness flag + content digest so a half-built publish is detectable rather
// than merely argued against — on a failure this returns -1 and NOTHING crosses the FFI.
// This function touches only the bmap cache; it must never read the census-owned
// `g_threads` map or the tick-owned cadence state.
int ThreadLedger_ExportRows(uint32_t haveSeq, char* outNames, uint32_t* outVals,
                            int maxRows, uint32_t* outMeta);
