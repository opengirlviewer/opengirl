// thread_ledger.cpp — process-wide per-thread throughput ledger (v1).
// See thread_ledger.h for scope + design. Windows-only (Toolhelp32 + thread-time APIs).

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "thread_ledger.h"
// L0: the dispatcher-identity census is owned by the job system and read here so it
// prints on the ledger's existing window cadence. One-way dependency at the .cpp level
// (job_system.h includes nothing of ours), so no include cycle.
#include "job_system.h"

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <tlhelp32.h>

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>
#include <algorithm>
#include <atomic>
#include <condition_variable>
#include <mutex>
#include <thread>
#include <unordered_map>

// Keep the census bookkeeping and its private scripted seam in this translation unit;
// no production header or exported API is added for the tests.
namespace thread_ledger_detail {

struct CensusSample {
    uint64_t creation100ns = 0;
    uint64_t cycles = 0;
    uint64_t kernel100ns = 0;
    uint64_t user100ns = 0;
};

struct CensusDelta {
    uint64_t cycles = 0;
    uint64_t kernel100ns = 0;
    uint64_t user100ns = 0;
};

inline CensusDelta censusDelta(const CensusSample& current,
                               const CensusSample& previous) noexcept {
    CensusDelta d;
    d.cycles = current.cycles >= previous.cycles
                 ? current.cycles - previous.cycles : 0;
    d.kernel100ns = current.kernel100ns >= previous.kernel100ns
                      ? current.kernel100ns - previous.kernel100ns : 0;
    d.user100ns = current.user100ns >= previous.user100ns
                    ? current.user100ns - previous.user100ns : 0;
    return d;
}

} // namespace thread_ledger_detail

// Private test-seam wire types. They are deliberately declared here and mirrored in
// tests/test_main.cpp rather than becoming a production header or public API.
struct ThreadLedgerCensusTestObject {
    uint32_t tid;
    uint32_t flags;
    uint64_t token;
    uint64_t creation100ns;
    uint64_t cycles;
    uint64_t kernel100ns;
    uint64_t user100ns;
};

struct ThreadLedgerCensusTestSnapshot {
    uint32_t succeeded;
    uint32_t objectCount;
    const ThreadLedgerCensusTestObject* objects;
};

struct ThreadLedgerCensusTestStats {
    uint64_t bornUK100;
    uint64_t diedUK100;
    uint64_t skipped;
    uint64_t published;
    uint32_t bornN;
    uint32_t diedN;
    uint32_t sumUserMs;
    uint32_t sumKernMs;
    uint32_t sumWallMs;
    uint32_t sumUtilPermille;
    uint32_t bmapSeq;
    uint32_t bmapRows;
    uint32_t bmapCpuCentiMs;
    uint32_t bmapWallCentiMs;
    uint32_t bmapLogicalCoresSpanPacked;
    uint32_t bmapWindowFrames;
    uint32_t bmapSpanWindows;
    uint32_t bmapCarrySaturated;
    uint32_t cachedThreads;
    uint32_t primed;
};

namespace {

// ---------------------------------------------------------------------------
// Dynamically resolved Win32 entry points. The engine builds under MinGW-w64
// clang (GHC's bundled toolchain); QueryThreadCycleTime / Get/SetThreadDescription
// may not be declared by the bundled headers, so we GetProcAddress them to stay
// header-independent. Toolhelp32 + GetThreadTimes + OpenThread are standard.
// ---------------------------------------------------------------------------
typedef BOOL    (WINAPI *PFN_QueryThreadCycleTime)(HANDLE, PULONG64);
typedef HRESULT (WINAPI *PFN_GetThreadDescription)(HANDLE, PWSTR*);
typedef HRESULT (WINAPI *PFN_SetThreadDescription)(HANDLE, PCWSTR);

PFN_QueryThreadCycleTime  p_QueryThreadCycleTime  = nullptr;
PFN_GetThreadDescription  p_GetThreadDescription  = nullptr;
PFN_SetThreadDescription  p_SetThreadDescription  = nullptr;

std::once_flag g_apiOnce;

void resolveApi() {
    std::call_once(g_apiOnce, [] {
        HMODULE k32 = GetModuleHandleW(L"kernel32.dll");
        HMODULE kb  = GetModuleHandleW(L"KernelBase.dll");
        auto resolve = [&](const char* name) -> FARPROC {
            FARPROC f = k32 ? GetProcAddress(k32, name) : nullptr;
            if (!f && kb) f = GetProcAddress(kb, name);
            return f;
        };
        p_QueryThreadCycleTime = reinterpret_cast<PFN_QueryThreadCycleTime>(resolve("QueryThreadCycleTime"));
        p_GetThreadDescription = reinterpret_cast<PFN_GetThreadDescription>(resolve("GetThreadDescription"));
        p_SetThreadDescription = reinterpret_cast<PFN_SetThreadDescription>(resolve("SetThreadDescription"));
    });
}

// ---------------------------------------------------------------------------
// Per-thread cache. Handles are cached across windows; departed threads have
// their handles closed and entries erased (handle-churn guarded by the seen flag).
//
// LG1 OWNERSHIP (2026-08-12): `g_threads` is touched by the CENSUS EXECUTOR ONLY —
// `primeBaselines()` and `runCensus()`, nothing else in the process. With
// OPENGIRL_LEDGER_OFFTHREAD=1 (default) that executor is the `ledger-census` thread;
// with =0 it is whichever thread calls FrameTick. Either way it is exactly one thread,
// so the map needs no lock: the state sets of the tick thread and the census executor
// are DISJOINT, which is a stronger property than "guarded". Do not read this map from
// FrameTick, from ExportRows, or from any FFI entry point.
// ---------------------------------------------------------------------------
struct ThreadRec {
    HANDLE                              handle = nullptr;
    thread_ledger_detail::CensusSample last{};
    bool                                canSynchronize = false;
    bool                                primed = false;  // has a baseline to delta against
    bool                                seen = false;    // touched during the current enumeration
};

std::unordered_map<uint32_t, ThreadRec> g_threads;  // keyed by thread id

// ---------------------------------------------------------------------------
// Window state — TICK-THREAD ONLY (the thread that calls FrameTick; at the shipping
// _engineThreadDepth=2 that is `engine-frame`, NOT the render thread — see the header).
// Pure cadence bookkeeping: the census executor never reads or writes any of these.
// ---------------------------------------------------------------------------
int           g_enabled          = -1;   // -1 unknown, 0 off, 1 on
uint32_t      g_everyN           = 600;
bool          g_cadenceStarted   = false;

// CHURN-FIX observability (2026-08-31). These make the correction's SIZE visible instead of
// merely asserting the instrument got better: they accumulate the CPU that the pre-fix code
// discarded at thread birth and death. If these stay ~0 on a workload, the old numbers were
// already fine for that workload; if they are large, every pre-fix busyCores figure for that
// workload was under-reported by roughly this much.
// ⚠ These count recovered USER+KERNEL time (100 ns units), NOT cycles. That is deliberate and
// it matters: `QueryThreadCycleTime` FAILS on an already-terminated thread, so sampleThread()
// leaves cyc=0 for exactly the reaped threads half 2 exists to recover — a cycle-based counter
// would have printed died=0.0 and told me the fix did nothing while it was in fact working.
// busyCores/coreUtil are derived from procUserMs+procKernelMs (see the sumUser/sumKern math),
// so user+kernel IS the quantity the correction moves, and the honest thing to publish.
uint64_t      g_churnBornUK100   = 0;   // user+kernel recovered from threads born mid-window
uint64_t      g_churnDiedUK100   = 0;   // user+kernel recovered from threads reaped mid-window
uint32_t      g_churnBornN       = 0;
uint32_t      g_churnDiedN       = 0;
uint64_t      g_censusSkipped    = 0;   // failed/empty snapshots; cumulative process count
bool          g_censusPrimed     = false; // CENSUS-EXECUTOR ONLY; true only after a good snapshot
double        g_skippedWallMs    = 0.0; // denominator carried across failed window snapshots
uint64_t      g_skippedFrames    = 0;
uint32_t      g_skippedWindows   = 0;
bool          g_carrySaturated   = false;

// A failed census leaves the next successful delta spanning an unknown number of
// ordinary windows. Bound that carried publication to one hour. Frames are admitted
// in the same proportion as wall time; aggregate CPU is separately capped at one hour
// (and at 100% of available logical CPU) before any uint32 metadata conversion.
constexpr double   kMaxCarryWallMs = 60.0 * 60.0 * 1000.0;
constexpr uint64_t kMaxCarryFrames = 0xFFFFFFFFull;
constexpr uint64_t kMaxCarryCpu100ns = 60ull * 60ull * 10000000ull;
constexpr uint32_t kMaxEncodedSpanWindows = 0x8000u;

// Public BMAP meta[4] packing. Keep this as the C++ source of truth for the two public
// contract comments and the Haskell decoder: low 16 bits are logical cores, bits 16-30
// are spanWindows-1, and bit 31 reports saturation of a carried publication.
constexpr uint32_t packBmapLogicalCoresSpan(uint32_t logicalCores,
                                            uint32_t spanWindows,
                                            bool carrySaturated) noexcept {
    return (logicalCores & 0xFFFFu) |
           (((spanWindows - 1u) & 0x7FFFu) << 16) |
           (carrySaturated ? 0x80000000u : 0u);
}
constexpr uint32_t unpackBmapLogicalCores(uint32_t packed) noexcept {
    return packed & 0xFFFFu;
}
constexpr uint32_t unpackBmapSpanWindows(uint32_t packed) noexcept {
    return ((packed >> 16) & 0x7FFFu) + 1u;
}
constexpr bool unpackBmapCarrySaturated(uint32_t packed) noexcept {
    return (packed & 0x80000000u) != 0;
}
constexpr uint32_t kBmapPackingProbe =
    packBmapLogicalCoresSpan(0x1234u, 0x4567u, true);
static_assert(unpackBmapLogicalCores(kBmapPackingProbe) == 0x1234u &&
              unpackBmapSpanWindows(kBmapPackingProbe) == 0x4567u &&
              unpackBmapCarrySaturated(kBmapPackingProbe),
              "BMAP meta[4] packing must round-trip without changing the eight-word ABI");
// Last-published churn values exist only so the private scripted seam can inspect the
// real runCensus result after the per-window counters have been reset.
uint64_t      g_lastBornUK100    = 0;
uint64_t      g_lastDiedUK100    = 0;
uint32_t      g_lastBornN        = 0;
uint32_t      g_lastDiedN        = 0;
uint64_t      g_lastWindowFrame  = 0;
LARGE_INTEGER g_qpcFreq          = {};
LARGE_INTEGER g_windowStartQpc   = {};

// Last printed window summary (for the FFI pull).
//
// LG1: ATOMIC because the writer moved off the reader's thread. `ThreadLedger_SampleSummary`
// is called from Haskell via renderer_thread_ledger_summary while `runCensus` writes these
// on the census thread — six plain uint32 words written by one thread and read by another is
// a torn read, and it was safe before this rung only by the accident of both being the same
// thread. Relaxed is sufficient and correct: each is an independent digest scalar, never
// compared for mutual consistency, and a one-window-stale read was already possible (the
// values only change once per window while the pull happens per frame).
std::atomic<uint32_t> g_sumThreads{0}, g_sumUserMs{0}, g_sumKernMs{0},
                      g_sumWallMs{0},  g_sumUtilPermille{0}, g_sumTopMcyc{0};

// ---------------------------------------------------------------------------
// [BMAP] window cache (2026-08-05) — the machine-readable twin of the print.
//
// The print truncates at 16 rows and rounds to ms; the bottleneck map needs the
// FULL row set (so its accounting closes) at centi-ms. Written once per window by
// the render thread, read once per window by the same thread; the mutex is
// belt-and-braces (a future off-thread reader is free) and is never contended on
// the hot path because nothing here is touched per frame.
// ---------------------------------------------------------------------------
constexpr int kMaxCachedRows = 192;
struct CachedRow { char name[32]; uint32_t cpuCentiMs; uint32_t mcyc; };

std::mutex g_bmapMtx;
CachedRow g_bmapRows[kMaxCachedRows];
uint32_t  g_bmapMeta[8]  = {0, 0, 0, 0, 0, 0, 0, 0};
int       g_bmapRowCount = 0;                    // rows actually cached (<= kMaxCachedRows)
std::atomic<uint32_t> g_bmapSeq{0};              // bumped once per printed window
uint64_t  g_windowStartFrame = 0;                // frame index the open window began at (TICK THREAD ONLY)

// ---------------------------------------------------------------------------
// LG1 (2026-08-12) — publish-completeness + content digest (oracle O2).
//
// The publish protocol was already correct: everything is written under g_bmapMtx and the
// sequence is release-stored LAST, so a reader that observes a new seq is guaranteed the
// matching rows. Moving the writer to another thread does not weaken that — but "it is
// correct by argument" and "a half-built row set is DETECTABLE" are different claims, and
// after this rung the writer really is a different thread, so the second one is worth
// having. `g_bmapComplete` is cleared before the rows are written and set after;
// `g_bmapDigest` is FNV-1a over the front buffer's rows + meta. ExportRows requires both
// and returns -1 rather than let a partial row set cross the FFI. Cost: one hash of
// <=192*40 bytes per WINDOW, and zero per frame (the relaxed seq poll short-circuits first).
// ---------------------------------------------------------------------------
std::atomic<uint32_t> g_bmapComplete{0};
uint32_t              g_bmapDigest    = 0;   // guarded by g_bmapMtx
uint32_t              g_lastTearSeq   = 0;   // guarded by g_bmapMtx (count tears per window, not per poll)
uint32_t              g_lastTruncSeq  = 0;   // guarded by g_bmapMtx
std::atomic<uint32_t> g_tearDetect{0};
std::atomic<uint32_t> g_truncSkip{0};

// FNV-1a over the published front buffer. MUST be called holding g_bmapMtx. Hashes only
// the rows actually cached (rows past g_bmapRowCount are stale and never read), the whole
// 32-byte name field (statically zero-initialised, so every byte is defined), and all 8
// meta words including the sequence itself.
uint32_t bmapDigestLocked() {
    uint32_t h = 2166136261u;
    auto mix = [&h](const void* p, size_t n) {
        const unsigned char* b = static_cast<const unsigned char*>(p);
        for (size_t i = 0; i < n; ++i) { h ^= b[i]; h *= 16777619u; }
    };
    const uint32_t rc = static_cast<uint32_t>(g_bmapRowCount);
    mix(&rc, sizeof(rc));
    for (int i = 0; i < g_bmapRowCount; ++i) {
        mix(g_bmapRows[i].name, sizeof(g_bmapRows[i].name));
        mix(&g_bmapRows[i].cpuCentiMs, sizeof(uint32_t));
        mix(&g_bmapRows[i].mcyc,       sizeof(uint32_t));
    }
    mix(g_bmapMeta, sizeof(g_bmapMeta));
    return h;
}

// ---------------------------------------------------------------------------
// LG1 — the census executor.
//
// WHY THIS EXISTS: the window-boundary census (Toolhelp32 snapshot + ~90 OpenThread /
// QueryThreadCycleTime / GetThreadTimes / GetThreadDescription round trips + a sort + ~18
// stdio lines) measured 35.15-42.85 ms against 11.80 ms for an ordinary frame body —
// a +28.45 ms mean hitch, once per 600 frames, landing on `engine-frame` because
// endFrameBody() is what the engine thread runs at the shipping _engineThreadDepth=2.
// Three separate in-source comments claimed it ran on the render thread; all three were
// false, and all three are corrected in the same commit as this change.
//
// It is NOT a call-site move: moving it to the render thread would relocate the hitch onto
// the critical path. The window body runs on a dedicated below-normal-priority thread that
// owns g_threads exclusively and publishes through the pre-existing release-ordered
// protocol. The cheap per-frame path (four comparisons) stays on the tick thread.
//
// The thread is named `ledger-census`, so from this rung on the ledger's own cost appears
// as a row in its own output instead of being charged to the lane it is measuring. Process
// totals are unchanged — only the attribution moves.
// ---------------------------------------------------------------------------
std::atomic<int> g_offThread{-1};   // -1 unknown, 0 off (inline), 1 on  (OPENGIRL_LEDGER_OFFTHREAD=0 opt-out)
std::atomic<int> g_negctl{-1};      // -1 unknown, 0 off, 1 on (OPENGIRL_LEDGER_NEGCTL=1: positive controls)

struct CensusReq {
    uint64_t frameCount   = 0;
    uint64_t windowFrames = 0;
    double   wallMs       = 0.0;
    bool     window       = false;   // a window boundary is pending
    bool     prime        = false;   // baselines must be taken before the next window
};

std::mutex              g_censusMx;
std::condition_variable g_censusCv;
CensusReq               g_censusReq{};            // single slot, coalescing, never queues
bool                    g_censusStop   = false;
std::thread             g_censusThread;
bool                    g_censusStarted = false;  // TICK THREAD ONLY

// Attribution + integrity counters (the count-based primary bar and oracle O1).
std::atomic<uint32_t> g_censusOnTick{0};      // census bodies that ran ON the FrameTick thread
std::atomic<uint32_t> g_censusOffTick{0};     // ... and off it
std::atomic<uint32_t> g_tickTid{0};
std::atomic<uint32_t> g_censusTid{0};
std::atomic<uint64_t> g_posted{0};            // window boundaries detected (BOTH arms)
std::atomic<uint64_t> g_executed{0};          // census bodies entered
std::atomic<uint64_t> g_published{0};         // row sets published
std::atomic<uint64_t> g_coalesced{0};         // requests replaced before execution (must be 0)
std::atomic<uint32_t> g_frameMism{0};         // executed frame stream not prev+windowFrames
std::atomic<uint64_t> g_lastExecFrame{0};
std::atomic<uint32_t> g_tickUs{0};            // wall inside FrameTick for the last boundary
std::atomic<uint32_t> g_censusUs{0};          // wall of the last census body, wherever it ran

bool offThreadEnabled() {
    int e = g_offThread.load(std::memory_order_relaxed);
    if (e < 0) {
        const char* v = og_getenv("OPENGIRL_LEDGER_OFFTHREAD");
        e = (v && v[0] == '0') ? 0 : 1;   // default ON, opt-out with =0
        g_offThread.store(e, std::memory_order_relaxed);
    }
    return e != 0;
}

bool negctlEnabled() {
    int e = g_negctl.load(std::memory_order_relaxed);
    if (e < 0) {
        const char* v = og_getenv("OPENGIRL_LEDGER_NEGCTL");
        e = (v && v[0] && v[0] != '0') ? 1 : 0;   // default OFF (a control, not a feature)
        g_negctl.store(e, std::memory_order_relaxed);
    }
    return e != 0;
}

// ---------------------------------------------------------------------------
// Job-tag accounting.
//
// The shared table `g_jobTags` is written ONLY by the render thread at the window
// boundary (merge below). Workers never touch it on the hot path — each accumulating
// thread writes its own THREAD-LOCAL table (`t_jobAcc`, lock-free), and the render
// thread merges every registered thread-local delta into g_jobTags once per window
// under g_jobMtx. g_jobMtx therefore guards {g_jobTags, g_tlAccs registry}; it is
// taken once-per-thread (registration) and once-per-window (merge) — NEVER per chunk.
// ---------------------------------------------------------------------------
struct JobTag { const char* tag = nullptr; uint64_t cycles = 0; uint64_t count = 0; };
constexpr int kMaxJobTags = 64;
JobTag     g_jobTags[kMaxJobTags];   // render-thread only (built fresh each window)
int        g_jobTagCount = 0;
std::mutex g_jobMtx;                 // guards g_jobTags AND g_tlAccs

// Per-thread accumulator: written lock-free by its owning thread, read+reset by the
// render thread at the window boundary. Every field the render thread reads is atomic;
// `tag` is published via the release-store of nTags (acquire-load'd by the merger).
struct TLJobTag {
    const char*           tag = nullptr;
    std::atomic<uint64_t> cycles{0};
    std::atomic<uint64_t> count{0};
};
struct TLJobAcc {
    TLJobTag         tags[kMaxJobTags];
    std::atomic<int> nTags{0};
};

thread_local TLJobAcc*   t_jobAcc = nullptr;  // this thread's accumulator (lazily made)
std::vector<TLJobAcc*>   g_tlAccs;            // registry of all accumulators (guarded by g_jobMtx)

// Enabled flag for per-job accounting — primed once from OPENGIRL_THREAD_LEDGER, read
// on the hot path as a relaxed atomic (so =0 skips the QueryThreadCycleTime brackets and
// all accumulation). Distinct from FrameTick's g_enabled (render-thread-only) because
// job workers may accumulate before the first FrameTick primes that one.
std::atomic<int> g_jobAccEnabled{-1};  // -1 unknown, 0 off, 1 on

bool jobAccEnabled() {
    int e = g_jobAccEnabled.load(std::memory_order_relaxed);
    if (e < 0) {
        const char* v = og_getenv("OPENGIRL_THREAD_LEDGER");
        e = (v && v[0] == '0') ? 0 : 1;   // default ON, opt-out with =0
        g_jobAccEnabled.store(e, std::memory_order_relaxed);  // benign init race (same value)
    }
    return e != 0;
}

// Return this thread's accumulator, creating+registering it on first use (the ONLY
// per-thread mutex acquisition; the accumulator itself lives for the process).
TLJobAcc* ensureThreadAcc() {
    TLJobAcc* a = t_jobAcc;
    if (!a) {
        a = new TLJobAcc();
        t_jobAcc = a;
        std::lock_guard<std::mutex> lk(g_jobMtx);
        g_tlAccs.push_back(a);
    }
    return a;
}

// ---------------------------------------------------------------------------
// Helpers.
// ---------------------------------------------------------------------------
uint64_t filetimeToU64(const FILETIME& ft) {
    return (static_cast<uint64_t>(ft.dwHighDateTime) << 32) | static_cast<uint64_t>(ft.dwLowDateTime);
}

// The census goes through this seam. Shipping installs the Win32 implementation below;
// unit tests temporarily install a scripted implementation and still enter primeBaselines
// and runCensus rather than reimplementing their bookkeeping.
struct CensusOps {
    void* context = nullptr;
    bool (*snapshot)(void*, std::vector<uint32_t>&) = nullptr;
    HANDLE (*openThread)(void*, uint32_t, bool) = nullptr;
    void (*closeThread)(void*, HANDLE) = nullptr;
    bool (*sampleThread)(void*, HANDLE, thread_ledger_detail::CensusSample&) = nullptr;
    bool (*retainedIsLiveTid)(void*, HANDLE, uint32_t, bool) = nullptr;
    void (*threadName)(void*, HANDLE, uint32_t, char*, size_t) = nullptr;
};

// Sample a thread's retired cycles + kernel/user times. A false result is only a
// transient sampling failure for this window; callers must not infer death from it.
bool systemSampleThread(void*, HANDLE h, thread_ledger_detail::CensusSample& sample) {
    sample = {};
    if (p_QueryThreadCycleTime) {
        ULONG64 c = 0;
        if (p_QueryThreadCycleTime(h, &c)) sample.cycles = c;
    }
    FILETIME ftC, ftE, ftK, ftU;
    if (GetThreadTimes(h, &ftC, &ftE, &ftK, &ftU)) {
        sample.creation100ns = filetimeToU64(ftC);
        sample.kernel100ns = filetimeToU64(ftK);
        sample.user100ns = filetimeToU64(ftU);
        return true;
    }
    return false;
}

// Fill `out` with the thread's description (ASCII narrowed) or "tid-<id>".
void systemThreadName(void*, HANDLE h, uint32_t tid, char* out, size_t cap) {
    out[0] = '\0';
    if (p_GetThreadDescription && h) {
        PWSTR desc = nullptr;
        if (SUCCEEDED(p_GetThreadDescription(h, &desc)) && desc) {
            size_t i = 0;
            for (; desc[i] && i + 1 < cap; ++i)
                out[i] = (desc[i] < 128) ? static_cast<char>(desc[i]) : '?';
            out[i] = '\0';
            LocalFree(desc);
        }
    }
    if (out[0] == '\0') snprintf(out, cap, "tid-%u", tid);
}

// Enumerate every thread owned by the current process into `out`. A failed,
// incomplete, or empty snapshot is not a census: callers must preserve all
// cached records and perform no sampling for that window.
bool systemCurrentProcessThreads(void*, std::vector<uint32_t>& out) {
    out.clear();
    HANDLE snap = CreateToolhelp32Snapshot(TH32CS_SNAPTHREAD, 0);
    if (snap == INVALID_HANDLE_VALUE) return false;
    const DWORD pid = GetCurrentProcessId();
    THREADENTRY32 te;
    te.dwSize = sizeof(te);
    bool complete = false;
    if (Thread32First(snap, &te)) {
        do {
            if (te.th32OwnerProcessID == pid) out.push_back(te.th32ThreadID);
        } while (Thread32Next(snap, &te));
        complete = GetLastError() == ERROR_NO_MORE_FILES;
    }
    CloseHandle(snap);
    if (!complete || out.empty()) {
        out.clear();
        return false;
    }
    return true;
}

HANDLE systemOpenThread(void*, uint32_t tid, bool synchronize) {
    const DWORD access = THREAD_QUERY_LIMITED_INFORMATION |
                         (synchronize ? SYNCHRONIZE : 0u);
    return OpenThread(access, FALSE, tid);
}

void systemCloseThread(void*, HANDLE h) {
    if (h) CloseHandle(h);
}

// The retained handle was opened for the cached TID. Only a signaled wait proves that
// kernel object has died; GetThreadTimes failure and its live-thread exit FILETIME do not.
// Query-only handles therefore have no independent liveness token beyond enumeration and
// creation time. WAIT_FAILED is likewise uncertainty, not proof of death.
bool systemRetainedIsLiveTid(void*, HANDLE h, uint32_t, bool canSynchronize) {
    if (!h) return false;
    return !canSynchronize || WaitForSingleObject(h, 0) != WAIT_OBJECT_0;
}

const CensusOps g_systemCensusOps{
    nullptr,
    systemCurrentProcessThreads,
    systemOpenThread,
    systemCloseThread,
    systemSampleThread,
    systemRetainedIsLiveTid,
    systemThreadName,
};
const CensusOps* g_censusOps = &g_systemCensusOps;

bool currentProcessThreads(std::vector<uint32_t>& out) {
    return g_censusOps->snapshot(g_censusOps->context, out);
}

HANDLE openCensusThread(uint32_t tid, bool& canSynchronize) {
    canSynchronize = false;
    // Preserve master's minimum-access sampling path first. Only after it succeeds do
    // we ask for SYNCHRONIZE as a separate, optional upgrade.
    HANDLE minimal = g_censusOps->openThread(g_censusOps->context, tid, false);
    if (!minimal) return nullptr;
    HANDLE upgraded = g_censusOps->openThread(g_censusOps->context, tid, true);
    if (!upgraded) return minimal;
    g_censusOps->closeThread(g_censusOps->context, minimal);
    canSynchronize = true;
    return upgraded;
}

void closeCensusThread(HANDLE h) {
    if (h) g_censusOps->closeThread(g_censusOps->context, h);
}

bool sampleThread(HANDLE h, thread_ledger_detail::CensusSample& sample) {
    return h && g_censusOps->sampleThread(g_censusOps->context, h, sample);
}

bool retainedIsLiveTid(HANDLE h, uint32_t tid, bool canSynchronize) {
    return h && g_censusOps->retainedIsLiveTid(
                    g_censusOps->context, h, tid, canSynchronize);
}

void threadName(HANDLE h, uint32_t tid, char* out, size_t cap) {
    g_censusOps->threadName(g_censusOps->context, h, tid, out, cap);
}

void initEnv() {
    if (g_enabled != -1) return;
    const char* e = og_getenv("OPENGIRL_THREAD_LEDGER");
    g_enabled = (e && e[0] == '0') ? 0 : 1;   // default ON, opt-out with =0
    const char* ev = og_getenv("OPENGIRL_THREAD_LEDGER_EVERY");
    if (ev && ev[0]) { int n = std::atoi(ev); if (n > 0) g_everyN = static_cast<uint32_t>(n); }
    QueryPerformanceFrequency(&g_qpcFreq);
    resolveApi();
    // LG1 arm banner, printed once at the first tick. Arm state must be readable from the
    // log even on a leg that never reaches the first window boundary (§7 law 9: arm state
    // is proven from the log, never from the launcher).
    fprintf(stdout, "[LG1] armed offThread=%d negctl=%d everyN=%u (OPENGIRL_LEDGER_OFFTHREAD=0 opts out)\n",
            offThreadEnabled() ? 1 : 0, negctlEnabled() ? 1 : 0, g_everyN);
    fflush(stdout);
}

// Record baselines for all currently-existing threads (no print). A failed/empty
// snapshot is not priming: the executor remains unprimed and the next window retries.
bool primeBaselines() {
    std::vector<uint32_t> tids;
    if (!currentProcessThreads(tids)) {
        ++g_censusSkipped;
        return false;
    }
    for (uint32_t tid : tids) {
        if (g_threads.find(tid) != g_threads.end()) continue;
        ThreadRec r;
        r.handle = openCensusThread(tid, r.canSynchronize);
        r.seen   = true;
        if (r.handle) {
            r.primed = sampleThread(r.handle, r.last);
        }
        g_threads.emplace(tid, r);
    }
    g_censusPrimed = true;
    return true;
}

struct Row {
    uint32_t tid;
    uint64_t dCyc;
    uint64_t dKern100;
    uint64_t dUser100;
    char     name[64];
};

// QPC ticks -> microseconds, saturating. Only used for the two LG1 brackets.
uint32_t qpcToUs(long long ticks) {
    if (ticks <= 0 || g_qpcFreq.QuadPart <= 0) return 0;
    const double us = static_cast<double>(ticks) * 1e6 / static_cast<double>(g_qpcFreq.QuadPart);
    return (us > 4.2e9) ? 0xFFFFFFFFu : static_cast<uint32_t>(us + 0.5);
}

uint64_t saturatingAddU64(uint64_t a, uint64_t b) {
    return b > 0xFFFFFFFFFFFFFFFFull - a ? 0xFFFFFFFFFFFFFFFFull : a + b;
}

// Add a wall/frame interval to a bounded publication span. When the one-hour wall
// bound cuts an interval, admit the same fraction of its frames. Every floating-point
// value is bounded before conversion to an integer.
void appendBoundedSpan(double& totalWallMs, uint64_t& totalFrames,
                       double addWallMs, uint64_t addFrames, bool& saturated) {
    if (!(addWallMs > 0.0)) {
        const uint64_t room = kMaxCarryFrames - totalFrames;
        if (addFrames > room) {
            totalFrames = kMaxCarryFrames;
            saturated = true;
        } else {
            totalFrames += addFrames;
        }
        return;
    }

    const double wallRoom = totalWallMs < kMaxCarryWallMs
                              ? kMaxCarryWallMs - totalWallMs : 0.0;
    const double acceptedWall = addWallMs < wallRoom ? addWallMs : wallRoom;
    if (acceptedWall < addWallMs) saturated = true;
    totalWallMs += acceptedWall;

    uint64_t acceptedFrames = addFrames;
    if (acceptedWall < addWallMs) {
        double proportional = static_cast<double>(addFrames) * acceptedWall / addWallMs;
        if (!(proportional > 0.0)) proportional = 0.0;
        if (proportional >= static_cast<double>(kMaxCarryFrames)) {
            acceptedFrames = kMaxCarryFrames;
        } else {
            acceptedFrames = static_cast<uint64_t>(proportional + 0.5);
        }
    }
    const uint64_t frameRoom = kMaxCarryFrames - totalFrames;
    if (acceptedFrames > frameRoom) {
        totalFrames = kMaxCarryFrames;
        saturated = true;
    } else {
        totalFrames += acceptedFrames;
    }
}

uint32_t roundedCentiMs(double ms) {
    if (!(ms > 0.0)) return 0;
    constexpr double kMax = 4294967295.0;
    if (ms >= (kMax - 0.5) / 100.0) return 0xFFFFFFFFu;
    return static_cast<uint32_t>(ms * 100.0 + 0.5);
}

uint32_t roundedToU32(double value) {
    if (!(value > 0.0)) return 0;
    constexpr double kMax = 4294967295.0;
    if (value >= kMax - 0.5) return 0xFFFFFFFFu;
    return static_cast<uint32_t>(value + 0.5);
}

uint32_t cpu100nsToCentiMs(uint64_t user100ns, uint64_t kernel100ns) {
    constexpr uint64_t kMax100ns = 0xFFFFFFFFull * 100ull;
    const uint64_t user = user100ns < kMax100ns ? user100ns : kMax100ns;
    const uint64_t kernelRoom = kMax100ns - user;
    const uint64_t total = user + (kernel100ns < kernelRoom ? kernel100ns : kernelRoom);
    return static_cast<uint32_t>((total + 50ull) / 100ull);
}

uint32_t dividedToU32(uint64_t value, uint64_t divisor) {
    const uint64_t quotient = value / divisor;
    return quotient < 0xFFFFFFFFull ? static_cast<uint32_t>(quotient) : 0xFFFFFFFFu;
}

// ---------------------------------------------------------------------------
// The window-boundary census. Runs on the `ledger-census` thread by default, or inline on
// the tick thread with OPENGIRL_LEDGER_OFFTHREAD=0. `frameCount`, `windowFrames` and
// `wallMs` are captured at the boundary INSTANT by the tick thread and travel in the
// request, so every log line stays stamped with the boundary frame and the window's wall
// interval is measured between the boundary frames themselves rather than between the
// moments the census happened to start (which is strictly more correct than before).
//
// Owns g_threads outright. Publishes through the pre-existing release-ordered protocol.
// ---------------------------------------------------------------------------
void runCensus(uint64_t frameCount, uint64_t windowFrames, double wallMs) {
    // ---- LG1 attribution: WHICH thread is executing the census. This is the rung's
    // primary bar and it is a count, not a timing: `onTick` must be 0 on the on-arm and
    // equal to the window count on the off-arm. A flag that silently failed to take
    // effect reads onTick==W on the on-arm and cannot pass.
    const uint32_t myTid = GetCurrentThreadId();
    if (myTid == g_tickTid.load(std::memory_order_relaxed))
        g_censusOnTick.fetch_add(1, std::memory_order_relaxed);
    else
        g_censusOffTick.fetch_add(1, std::memory_order_relaxed);
    g_censusTid.store(myTid, std::memory_order_relaxed);
    g_executed.fetch_add(1, std::memory_order_relaxed);
    {   // O1: the executed frame stream must advance by exactly this window's span.
        const uint64_t prev = g_lastExecFrame.exchange(frameCount, std::memory_order_relaxed);
        if (prev != 0 && windowFrames != 0 && frameCount != prev + windowFrames)
            g_frameMism.fetch_add(1, std::memory_order_relaxed);
    }
    LARGE_INTEGER censusStart;
    QueryPerformanceCounter(&censusStart);

    // A window cannot be attributed before a complete baseline exists. If initial
    // priming failed, consume this window's snapshot as the retry baseline and publish
    // nothing; the following window will be the first measured interval.
    if (!g_censusPrimed) {
        primeBaselines();
        LARGE_INTEGER censusEnd;
        QueryPerformanceCounter(&censusEnd);
        g_censusUs.store(qpcToUs(censusEnd.QuadPart - censusStart.QuadPart),
                         std::memory_order_relaxed);
        return;
    }

    std::vector<uint32_t> tids;
    const bool snapshotSucceeded = currentProcessThreads(tids);

    if (!snapshotSucceeded) {
        // This interval's CPU will be present in the next good sample, so its wall and
        // frame denominators must travel with that delta. Bound the carried span while
        // admitting frames proportionally; nothing is published here.
        ++g_censusSkipped;
        if (g_skippedWindows < kMaxEncodedSpanWindows - 1u) {
            ++g_skippedWindows;
        } else {
            g_carrySaturated = true;
        }
        appendBoundedSpan(g_skippedWallMs, g_skippedFrames,
                          wallMs, windowFrames, g_carrySaturated);
        LARGE_INTEGER censusEnd;
        QueryPerformanceCounter(&censusEnd);
        g_censusUs.store(qpcToUs(censusEnd.QuadPart - censusStart.QuadPart),
                         std::memory_order_relaxed);
        return;
    }

    const uint32_t spanWindows = g_skippedWindows + 1u;
    bool carrySaturated = g_carrySaturated;
    // Saturation belongs only to a carried accumulator. A successful one-window census,
    // regardless of cadence length, keeps master's exact wall/frame/CPU formulas.
    if (g_skippedWindows > 0u || g_skippedWallMs > 0.0 || g_skippedFrames > 0u ||
        g_carrySaturated) {
        double boundedWallMs = g_skippedWallMs;
        uint64_t boundedFrames = g_skippedFrames;
        appendBoundedSpan(boundedWallMs, boundedFrames,
                          wallMs, windowFrames, carrySaturated);
        wallMs = boundedWallMs;
        windowFrames = boundedFrames;
    }
    g_skippedWallMs = 0.0;
    g_skippedFrames = 0;
    g_skippedWindows = 0;
    g_carrySaturated = false;

    std::vector<Row> rows;
    uint64_t sumCyc = 0, sumKern = 0, sumUser = 0;

    // At most one row per enumerated thread plus one final row per cached identity
    // (TID reuse can produce both). This prevents churn-triggered vector growth.
    rows.reserve(tids.size() + g_threads.size());
    for (auto& kv : g_threads) kv.second.seen = false;

    auto appendRow = [&](HANDLE handle, uint32_t tid,
                         const thread_ledger_detail::CensusDelta& delta) {
        Row row;
        row.tid = tid;
        row.dCyc = delta.cycles;
        row.dKern100 = delta.kernel100ns;
        row.dUser100 = delta.user100ns;
        threadName(handle, tid, row.name, sizeof(row.name));
        rows.push_back(row);
        sumCyc = saturatingAddU64(sumCyc, delta.cycles);
        sumKern = saturatingAddU64(sumKern, delta.kernel100ns);
        sumUser = saturatingAddU64(sumUser, delta.user100ns);
    };

    auto recoverDeath = [&](uint32_t tid, ThreadRec& dead) {
        if (!dead.handle || !dead.primed) return;
        thread_ledger_detail::CensusSample finalSample;
        if (!sampleThread(dead.handle, finalSample)) return;
        const auto delta = thread_ledger_detail::censusDelta(finalSample, dead.last);
        if (delta.cycles || delta.kernel100ns || delta.user100ns) {
            appendRow(dead.handle, tid, delta);
            g_churnDiedUK100 += delta.kernel100ns + delta.user100ns;
        }
        // `died` is legitimately non-zero: QueryThreadCycleTime may fail after exit,
        // but GetThreadTimes returns final kernel/user time through our retained handle
        // until CloseHandle. The recovery counter intentionally uses that time.
        ++g_churnDiedN;
    };

    for (uint32_t tid : tids) {
        auto it = g_threads.find(tid);
        if (it == g_threads.end()) {
            // CHURN FIX (2026-08-31), half 1 of 2 — BIRTH.
            // Previously: "prime a baseline, no delta row this window", which silently threw
            // away every cycle a thread burned between its creation and this census. On
            // churn-heavy work (job-pool bursts) that is exactly where the CPU is, so
            // busyCores under-reported precisely when it mattered most.
            // Correct baseline for a genuinely-new tid is ZERO: primeBaselines() has already
            // run over every pre-existing thread, so a tid absent from g_threads did not exist
            // at the previous census and its entire accumulated CPU was earned inside this
            // window. Count it.
            ThreadRec r;
            r.handle = openCensusThread(tid, r.canSynchronize);
            r.seen   = true;
            if (r.handle) {
                r.primed = sampleThread(r.handle, r.last);
                if (r.primed) {
                    // Whole-life delta belongs to this window.
                    thread_ledger_detail::CensusDelta born;
                    born.cycles = r.last.cycles;
                    born.kernel100ns = r.last.kernel100ns;
                    born.user100ns = r.last.user100ns;
                    appendRow(r.handle, tid, born);
                    g_churnBornUK100 += born.kernel100ns + born.user100ns;
                    ++g_churnBornN;
                }
            }
            g_threads.emplace(tid, r);
            continue;
        }
        ThreadRec& r = it->second;
        r.seen = true;

        // Identity verification needs a handle opened from THIS enumeration's TID.
        // In inline mode the added work is bounded: one minimum-access OpenThread plus one
        // non-retrying optional synchronization upgrade per cached TID and ledger window.
        bool currentCanSynchronize = false;
        HANDLE currentHandle = openCensusThread(tid, currentCanSynchronize);
        if (!currentHandle) {
            // Access can tighten after priming. A retained handle that still names this live
            // TID remains a valid sampling handle; do not turn a transient OpenThread denial
            // into a missing stable row.
            if (r.handle && r.primed &&
                retainedIsLiveTid(r.handle, tid, r.canSynchronize)) {
                thread_ledger_detail::CensusSample current;
                if (sampleThread(r.handle, current)) {
                    appendRow(r.handle, tid,
                              thread_ledger_detail::censusDelta(current, r.last));
                    r.last = current;
                }
            } else if (r.handle &&
                       !retainedIsLiveTid(r.handle, tid, r.canSynchronize)) {
                // The old object died and the enumerated replacement could not be opened.
                // Recover what is knowable, then leave an unprimed placeholder for the TID.
                recoverDeath(tid, r);
                closeCensusThread(r.handle);
                r = ThreadRec{};
                r.seen = true;
            }
            continue;
        }
        thread_ledger_detail::CensusSample current;
        if (!sampleThread(currentHandle, current)) {
            closeCensusThread(currentHandle);
            continue;
        }

        if (!r.handle) {
            // The prior enumeration saw the TID but could not retain an identity handle.
            // Establish a baseline now; its earlier lifetime cannot safely be called born.
            r.handle = currentHandle;
            r.canSynchronize = currentCanSynchronize;
            r.last = current;
            r.primed = true;
            continue;
        }
        if (!r.primed) {
            // Rare recovery path. If synchronization proves the retained object dead,
            // install the current object without charging unknowable pre-baseline lifetime
            // as a birth. A retained sampling failure is only a skipped row: keep the cache.
            thread_ledger_detail::CensusSample cachedNow;
            if (!retainedIsLiveTid(r.handle, tid, r.canSynchronize)) {
                closeCensusThread(r.handle);
                r.handle = currentHandle;
                r.canSynchronize = currentCanSynchronize;
                r.last = current;
                r.primed = true;
                continue;
            }
            if (!sampleThread(r.handle, cachedNow)) {
                closeCensusThread(currentHandle);
                continue;
            }
            r.last = cachedNow;
            r.primed = true;
        }

        // With SYNCHRONIZE denied, same TID plus same creation FILETIME is Steady,
        // matching master; only a granted-and-signaled wait independently proves death.
        // The same-tick same-TID replacement under a DACL that denies SYNCHRONIZE is an ACCEPTED residual.
        const bool sameIdentity =
            r.last.creation100ns == current.creation100ns &&
            retainedIsLiveTid(r.handle, tid, r.canSynchronize);
        if (!sameIdentity) {
            // Creation time changed, or a synchronization-capable retained handle signaled:
            // the old object and the enumerated current object are distinct identities.
            recoverDeath(tid, r);
            closeCensusThread(r.handle);
            r.handle = currentHandle;
            r.canSynchronize = currentCanSynchronize;
            r.last = current;
            r.primed = true;
            r.seen = true;
            thread_ledger_detail::CensusDelta born;
            born.cycles = current.cycles;
            born.kernel100ns = current.kernel100ns;
            born.user100ns = current.user100ns;
            appendRow(r.handle, tid, born);
            g_churnBornUK100 += born.kernel100ns + born.user100ns;
            ++g_churnBornN;
            continue;
        }

        closeCensusThread(currentHandle);
        const auto delta = thread_ledger_detail::censusDelta(current, r.last);
        appendRow(r.handle, tid, delta);
        r.last = current;
        r.primed = true;
    }

    // Reap departed threads (handle-churn guard: close + erase anything not seen).
    // CHURN FIX (2026-08-31), half 2 of 2 — DEATH.
    // Previously this closed and erased without collecting the thread's FINAL delta, so every
    // cycle burned between the last census and the thread's exit was discarded. An exited
    // retained handle still answers GetThreadTimes even when QueryThreadCycleTime fails,
    // so the final kernel/user delta is recoverable before closing.
    for (auto it = g_threads.begin(); it != g_threads.end(); ) {
        if (!it->second.seen) {
            ThreadRec& d = it->second;
            recoverDeath(it->first, d);
            closeCensusThread(d.handle);
            it = g_threads.erase(it);
        } else {
            ++it;
        }
    }
    SYSTEM_INFO si;
    GetSystemInfo(&si);
    unsigned hw = si.dwNumberOfProcessors ? si.dwNumberOfProcessors : 1;

    // Only carried publications are bounded here; ordinary one-window sums keep the
    // exact master formula. The cap is the smaller of one hour aggregate CPU and 100%
    // of logical capacity over the bounded wall span, so utilization cannot exceed 100%.
    if (spanWindows > 1u || carrySaturated) {
        double wallCpu100ns = wallMs * static_cast<double>(hw) * 10000.0;
        if (!(wallCpu100ns > 0.0)) wallCpu100ns = 0.0;
        const uint64_t wallCpuCap = wallCpu100ns >= static_cast<double>(kMaxCarryCpu100ns)
                                      ? kMaxCarryCpu100ns
                                      : static_cast<uint64_t>(wallCpu100ns + 0.5);
        const uint64_t user = sumUser < wallCpuCap ? sumUser : wallCpuCap;
        const uint64_t kernelRoom = wallCpuCap - user;
        const uint64_t kernel = sumKern < kernelRoom ? sumKern : kernelRoom;
        const bool cpuClamped = user != sumUser || kernel != sumKern;
        if (cpuClamped) {
            carrySaturated = true;
            // Bound every published row as well as the headline while preserving the
            // exact bounded user/kernel totals, so the BMAP tiling remains closed.
            uint64_t userRemaining = user;
            uint64_t kernelRemaining = kernel;
            for (Row& row : rows) {
                const uint64_t rowUser = row.dUser100 < userRemaining
                                           ? row.dUser100 : userRemaining;
                const uint64_t rowKernel = row.dKern100 < kernelRemaining
                                             ? row.dKern100 : kernelRemaining;
                row.dUser100 = rowUser;
                row.dKern100 = rowKernel;
                userRemaining -= rowUser;
                kernelRemaining -= rowKernel;
            }
        }
        sumUser = user;
        sumKern = kernel;
    }

    const uint32_t threadCount = static_cast<uint32_t>(tids.size());
    const double procUserMs = static_cast<double>(sumUser) * 1e-4;   // 100ns -> ms
    const double procKernMs = static_cast<double>(sumKern) * 1e-4;
    const double busyMs     = procUserMs + procKernMs;
    const double coreUtil = (wallMs > 0.0) ? busyMs / (wallMs * static_cast<double>(hw)) : 0.0;

    std::sort(rows.begin(), rows.end(), [](const Row& a, const Row& b) { return a.dCyc > b.dCyc; });

    // Per-thread lines (top 16 by retired cycles).
    const size_t topN = rows.size() < 16 ? rows.size() : 16;
    for (size_t i = 0; i < topN; ++i) {
        const Row& r = rows[i];
        fprintf(stdout,
            "[THREAD-LEDGER] f=%llu #%zu %-20s %.1fMcyc user=%.1fms kern=%.1fms tid=%u\n",
            static_cast<unsigned long long>(frameCount), i, r.name,
            static_cast<double>(r.dCyc) / 1e6,
            static_cast<double>(r.dUser100) * 1e-4,
            static_cast<double>(r.dKern100) * 1e-4,
            r.tid);
    }
    // Summary line. `churn=` reports what the 2026-08-31 churn fix RECOVERED this window --
    // kernel/user time from threads born and threads reaped mid-window, which the instrument
    // discarded. Publishing it makes the correction auditable: churnRecoveredMs against
    // (procUserMs+procKernelMs) IS the size of the old downward bias on this workload.
    fprintf(stdout,
        "[THREAD-LEDGER] SUMMARY f=%llu threads=%u procUserMs=%.1f procKernelMs=%.1f "
        "wallMs=%.1f impliedCoreUtil=%.1f%% hwThreads=%u totalMcyc=%.1f "
        "churnRecoveredMs=%.1f(born=%.1f/%u died=%.1f/%u) censusSkipped=%llu\n",
        static_cast<unsigned long long>(frameCount), threadCount, procUserMs, procKernMs,
        wallMs, coreUtil * 100.0, hw, static_cast<double>(sumCyc) / 1e6,
        static_cast<double>(g_churnBornUK100 + g_churnDiedUK100) * 1e-4,
        static_cast<double>(g_churnBornUK100) * 1e-4, g_churnBornN,
        static_cast<double>(g_churnDiedUK100) * 1e-4, g_churnDiedN,
        static_cast<unsigned long long>(g_censusSkipped));
    // Per-window counters: reset so each line reports THIS window's recovery, matching the
    // per-window semantics of every other field on the line.
    g_lastBornUK100 = g_churnBornUK100;
    g_lastDiedUK100 = g_churnDiedUK100;
    g_lastBornN = g_churnBornN;
    g_lastDiedN = g_churnDiedN;
    g_churnBornUK100 = g_churnDiedUK100 = 0; g_churnBornN = g_churnDiedN = 0;

    // Job-tag line (top 8 by cycles) + reset the table for the next window.
    {
        std::lock_guard<std::mutex> lk(g_jobMtx);
        // Merge every per-thread accumulator's window delta into the shared table.
        // g_jobTags was reset to empty at the end of the previous window, so it is
        // rebuilt fresh here from this window's thread-local exchange(0) deltas.
        for (TLJobAcc* a : g_tlAccs) {
            const int n = a->nTags.load(std::memory_order_acquire);
            for (int i = 0; i < n; ++i) {
                const char* tag = a->tags[i].tag;
                if (!tag) continue;
                const uint64_t c   = a->tags[i].cycles.exchange(0, std::memory_order_relaxed);
                const uint64_t cnt = a->tags[i].count.exchange(0, std::memory_order_relaxed);
                if (c == 0 && cnt == 0) continue;
                int j = 0;
                for (; j < g_jobTagCount; ++j) {
                    if (g_jobTags[j].tag == tag ||
                        (g_jobTags[j].tag && std::strcmp(g_jobTags[j].tag, tag) == 0)) break;
                }
                if (j == g_jobTagCount && g_jobTagCount < kMaxJobTags) {
                    g_jobTags[g_jobTagCount] = JobTag{tag, 0, 0};
                    ++g_jobTagCount;
                }
                if (j < g_jobTagCount) {
                    g_jobTags[j].cycles += c;
                    g_jobTags[j].count  += cnt;
                }
            }
        }
        std::sort(g_jobTags, g_jobTags + g_jobTagCount,
                  [](const JobTag& a, const JobTag& b) { return a.cycles > b.cycles; });
        fprintf(stdout, "[THREAD-LEDGER-JOBS] f=%llu tags=%d",
                static_cast<unsigned long long>(frameCount), g_jobTagCount);
        const int nTop = g_jobTagCount < 8 ? g_jobTagCount : 8;
        for (int i = 0; i < nTop; ++i) {
            fprintf(stdout, " %s=%.1fMcyc/%llux",
                    g_jobTags[i].tag ? g_jobTags[i].tag : "?",
                    static_cast<double>(g_jobTags[i].cycles) / 1e6,
                    static_cast<unsigned long long>(g_jobTags[i].count));
        }
        // ---- L0 dispatcher-identity census (JOBSYS design §2.4) --------------------
        // Appended to the SAME line per the design. `ovl>0` or `maxInFlight>1` PROVES
        // the double-dispatcher hazard is live (two threads sharing job_parallel_for's
        // single global dispatch slot); both at 0 across a full leg KILLS it. `disp[tid]`
        // cross-references the tid= column of the [THREAD-LEDGER] rows above, so the
        // dispatcher can be NAMED (engine-frame vs an RTS worker) from one log.
        //
        // JOBSYS-1: `censusSite=pre-gate` is printed with them and is load-bearing.
        // job_parallel_for holds a dispatch gate; if the census sat DOWNSTREAM of it,
        // `ovl` and `maxInFlight` would be pinned to 0/1 by the gate itself and would
        // be evidence of nothing. The token says which side of the gate produced the
        // numbers, so a future reader never has to guess whether they are vacuous.
        // Field NAMES and value shapes are unchanged, so existing `ovl=(\d+)`-class
        // log parsers keep working.
        JobDispatchCensus jc;
        {
            job_dispatch_census(&jc, true);
            // J0(d): `dispatchers=` was capped at 8 by a census TABLE clamp, so it
            // printed a saturation and was read as a count (jobsys1 measured 17 real
            // dispatcher threads). The table is 64 now and `dispOvf=` reports any
            // dispatch that still could not be seated — a bound with no overflow
            // counter is the same silent clamp one size larger. The identity ROWS
            // stay capped at 16 in the PRINT (a 64-row log line is unreadable);
            // that cap is a print budget, not a measurement, and `dispatchers=`
            // above it is the true distinct count.
            // `dispatchers=` is CUMULATIVE-EVER and the tid population churns (GHC
            // recycles the OS worker behind a blocked `safe` FFI call), so on the
            // 08-06 leg it read 52-58 within five minutes while only ~3 threads
            // dispatched in any window. `dispActive=` is the per-window answer and
            // is the one to quote; `dispatchers=` now means "identities ever seen".
            // Rows printed are only the ACTIVE ones, capped at 12 — the old form
            // printed the first 16 slots by seniority, which after a few minutes of
            // churn was 16 rows of `=0` and no live dispatcher at all.
            fprintf(stdout, " | jobs par=%llu serial=%llu ovl=%llu maxInFlight=%u dispActive=%d dispatchers=%d dispOvf=%llu censusSite=pre-gate",
                    jc.dispatches, jc.serialDispatch, jc.overlaps, jc.maxInFlight,
                    jc.nActive, jc.nDispatchers, jc.dispatchOverflow);
            int nShown = 0;
            for (int i = 0; i < jc.nDispatchers && i < JOB_MAX_DISPATCHERS; ++i) {
                if (!jc.count[i]) continue;
                if (nShown >= 12) break;
                fprintf(stdout, " disp[tid=%u]=%llu", jc.tid[i], jc.count[i]);
                ++nShown;
            }
            if (jc.nActive > nShown)
                fprintf(stdout, " disp[+%d more active]", jc.nActive - nShown);
        }
        fprintf(stdout, "\n");
        // ---- [JOBSYS-GATE] — the gate's activation counters, on their OWN line ----
        // Its own tag rather than a tail on [THREAD-LEDGER-JOBS] so it is greppable
        // as an instrument in its own right: a robustness path must report how often
        // it fired, or a leg cannot distinguish "never contended" from "not compiled
        // in". `con>0` means the gate BLOCKED a second dispatcher — i.e. it prevented
        // a concurrent mutation of the single dispatch slot on that occasion. `acq`
        // must equal the census `par` count; if it does not, one of the two counters
        // is mis-sited and neither should be quoted.
        fprintf(stdout, "[JOBSYS-GATE] f=%llu acq=%llu unc=%llu con=%llu conPct=%.2f parDispatch=%llu ovl=%llu\n",
                static_cast<unsigned long long>(frameCount),
                jc.gateUncontended + jc.gateContended,
                jc.gateUncontended, jc.gateContended,
                (jc.gateUncontended + jc.gateContended)
                    ? 100.0 * static_cast<double>(jc.gateContended)
                        / static_cast<double>(jc.gateUncontended + jc.gateContended)
                    : 0.0,
                jc.dispatches, jc.overlaps);
        for (int i = 0; i < g_jobTagCount; ++i) g_jobTags[i] = JobTag{};
        g_jobTagCount = 0;
    }
    fflush(stdout);

    // ---- [BMAP] window cache: EVERY row, centi-ms, plus the denominators --------
    // Populated from the same `rows` vector the print above walked (already sorted by
    // retired cycles descending), so the map and the printed ledger can never disagree
    // about a row — the tiling proof in the report recomputes one window from the very
    // lines this block mirrors.
    {
        std::lock_guard<std::mutex> lk(g_bmapMtx);
        // O2: declare the front buffer INCOMPLETE for the duration of the write. Setting
        // this only at the end is not enough — a flag that is set and never cleared reads 1
        // forever after the first window and the detector is inert. That defect was in the
        // first build of this rung and its own NEGCTL caught it (tearDetect stayed 0 when
        // the control demanded 1); it is the reason the control exists.
        g_bmapComplete.store(0, std::memory_order_relaxed);
        const int n = static_cast<int>(rows.size() < static_cast<size_t>(kMaxCachedRows)
                                       ? rows.size() : static_cast<size_t>(kMaxCachedRows));
        for (int i = 0; i < n; ++i) {
            const Row& r = rows[i];
            std::snprintf(g_bmapRows[i].name, sizeof(g_bmapRows[i].name), "%s", r.name);
            // 100ns units -> centi-ms is /100 exactly; rounded, never truncated, so a
            // row set of many small rows does not systematically under-sum the total.
            g_bmapRows[i].cpuCentiMs =
                cpu100nsToCentiMs(r.dUser100, r.dKern100);
            g_bmapRows[i].mcyc = dividedToU32(r.dCyc, 1000000ull);
        }
        g_bmapRowCount = n;
        g_bmapMeta[0] = g_bmapSeq.load(std::memory_order_relaxed) + 1u;
        g_bmapMeta[1] = static_cast<uint32_t>(rows.size());
        g_bmapMeta[2] = cpu100nsToCentiMs(sumUser, sumKern);
        g_bmapMeta[3] = roundedCentiMs(wallMs);
        // Preserve the eight-word ABI: logical cores occupy the low 16 bits (Windows
        // reports at most one processor group's count here); the high bits describe
        // only carried spans. A steady one-window word remains bit-identical to master.
        g_bmapMeta[4] = packBmapLogicalCoresSpan(hw, spanWindows, carrySaturated);
        g_bmapMeta[5] = job_physical_core_count();          // 0 == unavailable, never faked
        g_bmapMeta[6] = windowFrames < 0xFFFFFFFFull
                          ? static_cast<uint32_t>(windowFrames) : 0xFFFFFFFFu;
        g_bmapMeta[7] = dividedToU32(sumCyc, 1000000ull);
        // LG1 / O2: stamp the content digest, then declare the publish complete, then
        // release-store the sequence LAST — a reader that observes the new sequence is
        // guaranteed to see the rows/meta that belong to it. The digest and the complete
        // flag make a half-built publish DETECTABLE rather than merely argued against.
        g_bmapDigest = bmapDigestLocked();
        if (!(negctlEnabled() && (g_bmapMeta[0] % 11u) == 0u)) {
            g_bmapComplete.store(1, std::memory_order_relaxed);
        }
        // NEGCTL (positive control for O2): every 11th publish is left flagged INCOMPLETE.
        // 11 is coprime to O1's 7 so the two controls cannot mask one another. ExportRows
        // must then refuse the window and count a tear. Self-healing: the next publish
        // clears and re-sets the flag, so exactly one window is refused.
        g_bmapSeq.store(g_bmapMeta[0], std::memory_order_release);
    }
    g_published.fetch_add(1, std::memory_order_relaxed);

    // Cache the summary for the FFI pull.
    g_sumThreads.store(threadCount, std::memory_order_relaxed);
    g_sumUserMs.store(roundedToU32(procUserMs), std::memory_order_relaxed);
    g_sumKernMs.store(roundedToU32(procKernMs), std::memory_order_relaxed);
    g_sumWallMs.store(roundedToU32(wallMs), std::memory_order_relaxed);
    g_sumUtilPermille.store(roundedToU32(coreUtil * 1000.0), std::memory_order_relaxed);
    g_sumTopMcyc.store(rows.empty() ? 0 : dividedToU32(rows[0].dCyc, 1000000ull),
                       std::memory_order_relaxed);

    LARGE_INTEGER censusEnd;
    QueryPerformanceCounter(&censusEnd);
    g_censusUs.store(qpcToUs(censusEnd.QuadPart - censusStart.QuadPart), std::memory_order_relaxed);
}

// ---------------------------------------------------------------------------
// LG1 instrument line. One line per window; carries the attribution counters (the primary
// bar), both brackets, and every oracle counter, so a leg is scoreable from the log alone
// and arm state is read from the log rather than from the launcher (§7 law 9).
// ---------------------------------------------------------------------------
void emitLG1(uint64_t frameCount) {
    fprintf(stdout,
        "[LG1] f=%llu offThread=%d tickUs=%u censusUs=%u tickTid=%u censusTid=%u "
        "onTick=%u offTick=%u posted=%llu executed=%llu published=%llu coalesced=%llu "
        "frameMism=%u tearDetect=%u truncSkip=%u negctl=%d\n",
        static_cast<unsigned long long>(frameCount),
        offThreadEnabled() ? 1 : 0,
        g_tickUs.load(std::memory_order_relaxed),
        g_censusUs.load(std::memory_order_relaxed),
        g_tickTid.load(std::memory_order_relaxed),
        g_censusTid.load(std::memory_order_relaxed),
        g_censusOnTick.load(std::memory_order_relaxed),
        g_censusOffTick.load(std::memory_order_relaxed),
        static_cast<unsigned long long>(g_posted.load(std::memory_order_relaxed)),
        static_cast<unsigned long long>(g_executed.load(std::memory_order_relaxed)),
        static_cast<unsigned long long>(g_published.load(std::memory_order_relaxed)),
        static_cast<unsigned long long>(g_coalesced.load(std::memory_order_relaxed)),
        g_frameMism.load(std::memory_order_relaxed),
        g_tearDetect.load(std::memory_order_relaxed),
        g_truncSkip.load(std::memory_order_relaxed),
        negctlEnabled() ? 1 : 0);
    fflush(stdout);
}

// ---------------------------------------------------------------------------
// The census thread. Below-normal priority, named so it shows up as a row in its own
// ledger. Drains a pending request on stop so `posted == executed` holds even if a
// boundary lands during teardown.
// ---------------------------------------------------------------------------
void censusLoop() {
    ThreadLedger_RegisterThisThread("ledger-census");
    SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_BELOW_NORMAL);
    for (;;) {
        CensusReq req;
        {
            std::unique_lock<std::mutex> lk(g_censusMx);
            g_censusCv.wait(lk, [] { return g_censusReq.prime || g_censusReq.window || g_censusStop; });
            if (g_censusStop && !g_censusReq.prime && !g_censusReq.window) return;
            req = g_censusReq;
            g_censusReq.prime = g_censusReq.window = false;
        }
        // If prime+window coalesced, runCensus sees the unprimed state, consumes that
        // boundary as the baseline retry, and publishes nothing.
        if (req.window) {
            runCensus(req.frameCount, req.windowFrames, req.wallMs);
            emitLG1(req.frameCount);
        } else if (req.prime) {
            primeBaselines();
        }
    }
}

// Post to the census thread, creating it on first use. Tick thread only.
// The slot is single-entry and COALESCING: it never queues and never blocks the frame.
void postCensus(const CensusReq& req) {
    if (!g_censusStarted) {
        g_censusStarted = true;
        g_censusThread  = std::thread(censusLoop);
    }
    {
        std::lock_guard<std::mutex> lk(g_censusMx);
        // A boundary arriving while the previous census is still pending is impossible at
        // 600 frames (~20 s) against a ~28 ms census — but "impossible" is not a mechanism,
        // so it is counted rather than assumed away. coalesced>0 is a reportable finding.
        if (g_censusReq.window && req.window) g_coalesced.fetch_add(1, std::memory_order_relaxed);
        if (req.window) {
            g_censusReq.frameCount   = req.frameCount;
            g_censusReq.windowFrames = req.windowFrames;
            g_censusReq.wallMs       = req.wallMs;
            g_censusReq.window       = true;
        }
        g_censusReq.prime = g_censusReq.prime || req.prime;
    }
    g_censusCv.notify_one();
}

enum : uint32_t {
    kTestPresent = 1u << 0,
    kTestOpenAllowed = 1u << 1,
    kTestSampleAllowed = 1u << 2,
    kTestAlive = 1u << 3,
    kTestSynchronizeAllowed = 1u << 4,
    // Regression fixture only: an undefined nonzero exit value on a live query-only
    // thread. The corrected identity policy deliberately never consumes this bit.
    kTestUndefinedLiveExitNonzero = 1u << 5,
};

struct ScriptedCensus {
    const ThreadLedgerCensusTestSnapshot* snapshots = nullptr;
    uint32_t count = 0;
    uint32_t next = 0;
    const ThreadLedgerCensusTestSnapshot* current = nullptr;
};

ScriptedCensus g_scriptedCensus;

const ThreadLedgerCensusTestObject* scriptedObjectForToken(uint64_t token) {
    if (!g_scriptedCensus.current) return nullptr;
    for (uint32_t i = 0; i < g_scriptedCensus.current->objectCount; ++i) {
        const auto& object = g_scriptedCensus.current->objects[i];
        if (object.token == token) return &object;
    }
    return nullptr;
}

bool scriptedSnapshot(void*, std::vector<uint32_t>& out) {
    out.clear();
    if (g_scriptedCensus.next >= g_scriptedCensus.count) {
        g_scriptedCensus.current = nullptr;
        return false;
    }
    const auto& snapshot = g_scriptedCensus.snapshots[g_scriptedCensus.next++];
    g_scriptedCensus.current = &snapshot;
    if (!snapshot.succeeded) return false;
    for (uint32_t i = 0; i < snapshot.objectCount; ++i) {
        const auto& object = snapshot.objects[i];
        if (object.flags & kTestPresent) out.push_back(object.tid);
    }
    return !out.empty();
}

HANDLE scriptedOpenThread(void*, uint32_t tid, bool synchronize) {
    if (!g_scriptedCensus.current) return nullptr;
    for (uint32_t i = 0; i < g_scriptedCensus.current->objectCount; ++i) {
        const auto& object = g_scriptedCensus.current->objects[i];
        if (object.tid == tid && (object.flags & kTestPresent) &&
            (object.flags & kTestOpenAllowed) && object.token != 0) {
            if (synchronize && !(object.flags & kTestSynchronizeAllowed)) continue;
            return reinterpret_cast<HANDLE>(static_cast<uintptr_t>(object.token));
        }
    }
    return nullptr;
}

void scriptedCloseThread(void*, HANDLE) {}

bool scriptedSampleThread(void*, HANDLE handle,
                          thread_ledger_detail::CensusSample& sample) {
    const auto* object = scriptedObjectForToken(
        static_cast<uint64_t>(reinterpret_cast<uintptr_t>(handle)));
    if (!object || !(object->flags & kTestSampleAllowed)) return false;
    sample.creation100ns = object->creation100ns;
    sample.cycles = object->cycles;
    sample.kernel100ns = object->kernel100ns;
    sample.user100ns = object->user100ns;
    return true;
}

bool scriptedRetainedIsLiveTid(void*, HANDLE handle, uint32_t tid,
                               bool canSynchronize) {
    const auto* object = scriptedObjectForToken(
        static_cast<uint64_t>(reinterpret_cast<uintptr_t>(handle)));
    return object && object->tid == tid &&
           (!canSynchronize || (object->flags & kTestAlive));
}

void scriptedThreadName(void*, HANDLE, uint32_t tid, char* out, size_t cap) {
    std::snprintf(out, cap, "tid-%u", tid);
}

const CensusOps g_scriptedCensusOps{
    nullptr,
    scriptedSnapshot,
    scriptedOpenThread,
    scriptedCloseThread,
    scriptedSampleThread,
    scriptedRetainedIsLiveTid,
    scriptedThreadName,
};

} // namespace

// Private unit-test seam: intentionally absent from thread_ledger.h and from the DLL's
// exported C API. The test executable links these names directly from sl-engine-lib.
extern "C" void ThreadLedger_TestResetCensus() {
    for (auto& entry : g_threads) closeCensusThread(entry.second.handle);
    g_threads.clear();
    g_censusOps = &g_systemCensusOps;
    g_scriptedCensus = {};
    g_censusPrimed = false;
    g_skippedWallMs = 0.0;
    g_skippedFrames = 0;
    g_skippedWindows = 0;
    g_carrySaturated = false;
    g_churnBornUK100 = g_churnDiedUK100 = 0;
    g_churnBornN = g_churnDiedN = 0;
    g_lastBornUK100 = g_lastDiedUK100 = 0;
    g_lastBornN = g_lastDiedN = 0;
    g_censusSkipped = 0;
    g_published.store(0, std::memory_order_relaxed);
    g_executed.store(0, std::memory_order_relaxed);
    g_lastExecFrame.store(0, std::memory_order_relaxed);
    g_frameMism.store(0, std::memory_order_relaxed);
    g_negctl.store(0, std::memory_order_relaxed);
    g_sumThreads.store(0, std::memory_order_relaxed);
    g_sumUserMs.store(0, std::memory_order_relaxed);
    g_sumKernMs.store(0, std::memory_order_relaxed);
    g_sumWallMs.store(0, std::memory_order_relaxed);
    g_sumUtilPermille.store(0, std::memory_order_relaxed);
    g_sumTopMcyc.store(0, std::memory_order_relaxed);
    {
        std::lock_guard<std::mutex> lock(g_bmapMtx);
        g_bmapRowCount = 0;
        std::memset(g_bmapMeta, 0, sizeof(g_bmapMeta));
        g_bmapDigest = 0;
        g_bmapComplete.store(0, std::memory_order_relaxed);
        g_bmapSeq.store(0, std::memory_order_relaxed);
    }
}

extern "C" void ThreadLedger_TestInstallCensusScript(
    const ThreadLedgerCensusTestSnapshot* snapshots, uint32_t count) {
    g_scriptedCensus.snapshots = snapshots;
    g_scriptedCensus.count = count;
    g_scriptedCensus.next = 0;
    g_scriptedCensus.current = nullptr;
    g_censusOps = &g_scriptedCensusOps;
}

extern "C" int ThreadLedger_TestPrimeCensus() {
    return primeBaselines() ? 1 : 0;
}

extern "C" void ThreadLedger_TestRunCensus(uint64_t frameCount,
                                             uint64_t windowFrames,
                                             double wallMs) {
    runCensus(frameCount, windowFrames, wallMs);
}

extern "C" void ThreadLedger_TestCensusStats(ThreadLedgerCensusTestStats* out) {
    if (!out) return;
    out->bornUK100 = g_lastBornUK100;
    out->diedUK100 = g_lastDiedUK100;
    out->skipped = g_censusSkipped;
    out->published = g_published.load(std::memory_order_relaxed);
    out->bornN = g_lastBornN;
    out->diedN = g_lastDiedN;
    out->sumUserMs = g_sumUserMs.load(std::memory_order_relaxed);
    out->sumKernMs = g_sumKernMs.load(std::memory_order_relaxed);
    out->sumWallMs = g_sumWallMs.load(std::memory_order_relaxed);
    out->sumUtilPermille = g_sumUtilPermille.load(std::memory_order_relaxed);
    out->bmapSeq = g_bmapSeq.load(std::memory_order_relaxed);
    out->bmapRows = g_bmapMeta[1];
    out->bmapCpuCentiMs = g_bmapMeta[2];
    out->bmapWallCentiMs = g_bmapMeta[3];
    out->bmapLogicalCoresSpanPacked = g_bmapMeta[4];
    out->bmapWindowFrames = g_bmapMeta[6];
    out->bmapSpanWindows = unpackBmapSpanWindows(g_bmapMeta[4]);
    out->bmapCarrySaturated = unpackBmapCarrySaturated(g_bmapMeta[4]) ? 1u : 0u;
    out->cachedThreads = static_cast<uint32_t>(g_threads.size());
    out->primed = g_censusPrimed ? 1u : 0u;
}

// ---------------------------------------------------------------------------
// Public API.
// ---------------------------------------------------------------------------

void ThreadLedger_FrameTick(uint64_t frameCount) {
    initEnv();
    if (!g_enabled) return;

    if (!g_cadenceStarted) {
        g_tickTid.store(GetCurrentThreadId(), std::memory_order_relaxed);
        CensusReq req; req.prime = true;
        if (offThreadEnabled()) postCensus(req);   // baselines are census-thread work too:
        else                    primeBaselines();  // g_threads has exactly one owner
        QueryPerformanceCounter(&g_windowStartQpc);
        g_cadenceStarted   = true;
        g_lastWindowFrame  = frameCount;
        g_windowStartFrame = frameCount;
        return;
    }
    if (frameCount == g_lastWindowFrame) return;                 // multi-path same-frame dedupe
    if (g_everyN == 0 || (frameCount % g_everyN) != 0) return;   // not a window boundary
    // ---- Window boundary. Everything below is once per g_everyN frames.
    LARGE_INTEGER tickStart;
    QueryPerformanceCounter(&tickStart);
    g_tickTid.store(GetCurrentThreadId(), std::memory_order_relaxed);
    g_lastWindowFrame = frameCount;
    // Frames this window actually spanned. NOT assumed == g_everyN: the first window
    // after priming is short, and any frame the render loop skipped endFrame on would
    // silently inflate a per-frame divisor derived from the cadence constant.
    const uint64_t windowFrames = (frameCount > g_windowStartFrame)
                                ? (frameCount - g_windowStartFrame) : 1;
    g_windowStartFrame = frameCount;

    LARGE_INTEGER now;
    QueryPerformanceCounter(&now);
    const double wallMs = g_qpcFreq.QuadPart
        ? static_cast<double>(now.QuadPart - g_windowStartQpc.QuadPart) * 1000.0 / static_cast<double>(g_qpcFreq.QuadPart)
        : 0.0;
    g_windowStartQpc = now;   // LG1: window bookkeeping stays on the tick thread

    const uint64_t posted = g_posted.fetch_add(1, std::memory_order_relaxed) + 1;
    // NEGCTL (positive control for O1) — DROPPED-EDGE ROTATION: every 7th boundary is
    // detected, counted as posted, and then deliberately NOT dispatched. O1 must catch it
    // as executed == posted - floor(posted/7) together with a non-zero frameMism. An armed
    // and silent O1 is a FAILED oracle, not a clean one (§7 law 3). Tick-side bookkeeping
    // above is left identical so the only thing the control changes is the dispatch.
    const bool dropEdge = negctlEnabled() && (posted % 7ull) == 0ull;

    const bool offThread = offThreadEnabled();
    if (!dropEdge) {
        if (offThread) {
            CensusReq req;
            req.frameCount = frameCount; req.windowFrames = windowFrames;
            req.wallMs = wallMs; req.window = true;
            postCensus(req);
        } else {
            runCensus(frameCount, windowFrames, wallMs);
        }
    }
    LARGE_INTEGER tickEnd;
    QueryPerformanceCounter(&tickEnd);
    g_tickUs.store(qpcToUs(tickEnd.QuadPart - tickStart.QuadPart), std::memory_order_relaxed);
    // Print-site asymmetry, declared in the pre-registration: on the off-arm (and on a
    // dropped edge) the [LG1] line is emitted here, AFTER the tickUs bracket closes, so it
    // is never inside its own measurement; on the on-arm the census thread emits it. Each
    // arm's bracket therefore spans exactly `entry -> census dispatched/executed`.
    if (!offThread || dropEdge) emitLG1(frameCount);
}

void ThreadLedger_Shutdown() {
    // LG1: a dedicated thread that writes to stdout must not outlive engine/CRT teardown —
    // that is the banked post-shutdown AV class. Stop + notify + JOIN, called from
    // VulkanEngine::cleanup() ahead of every teardown step, the same position and for the
    // same reason as HangWatchdog_Shutdown(). Idempotent; a no-op if the thread was never
    // created (off-arm, or OPENGIRL_THREAD_LEDGER=0).
    if (!g_censusStarted) return;
    {
        std::lock_guard<std::mutex> lk(g_censusMx);
        g_censusStop = true;
    }
    g_censusCv.notify_all();
    if (g_censusThread.joinable()) g_censusThread.join();
    g_censusStarted = false;
}

uint64_t ThreadLedger_ThreadCycles() {
    resolveApi();
    if (!p_QueryThreadCycleTime) return 0;
    ULONG64 c = 0;
    if (p_QueryThreadCycleTime(GetCurrentThread(), &c)) return static_cast<uint64_t>(c);
    return 0;
}

void ThreadLedger_JobAccum(const char* tag, uint64_t cycles, uint32_t count) {
    if (!jobAccEnabled()) return;              // =0: zero work (no table touch, no lock)
    if (!tag) tag = "untagged";
    TLJobAcc* a = ensureThreadAcc();           // lock only on this thread's FIRST call
    const int n = a->nTags.load(std::memory_order_relaxed);  // owner is sole writer of nTags
    for (int i = 0; i < n; ++i) {
        const char* t = a->tags[i].tag;
        if (t == tag || (t && std::strcmp(t, tag) == 0)) {
            a->tags[i].cycles.fetch_add(cycles, std::memory_order_relaxed);
            a->tags[i].count.fetch_add(count,  std::memory_order_relaxed);
            return;
        }
    }
    if (n < kMaxJobTags) {
        a->tags[n].tag = tag;
        a->tags[n].cycles.store(cycles, std::memory_order_relaxed);
        a->tags[n].count.store(count,  std::memory_order_relaxed);
        a->nTags.store(n + 1, std::memory_order_release);   // publish slot to the merger
    }
}

bool ThreadLedger_JobAccountingEnabled() {
    return jobAccEnabled();
}

// Lane A rung #2 [SCENE-COPY]: the calling thread's role, derived from the name it registers.
// 0 = hs-render (the Haskell render thread registers "render-main" at engine init, then
// "hs-render"), 1 = engine-frame, 2 = job-worker-N, 3 = anything else / never registered.
static thread_local uint32_t t_tlRole = 3u;

uint32_t ThreadLedger_ThisThreadRole() {
    return t_tlRole;
}

void ThreadLedger_RegisterThisThread(const char* name) {
    if (name) {
        if (std::strcmp(name, "hs-render") == 0 || std::strcmp(name, "render-main") == 0) t_tlRole = 0u;
        else if (std::strcmp(name, "engine-frame") == 0) t_tlRole = 1u;
        else if (std::strncmp(name, "job-worker-", 11) == 0) t_tlRole = 2u;
        else t_tlRole = 3u;
    }
    resolveApi();
    if (!p_SetThreadDescription || !name) return;
    wchar_t wname[64];
    int i = 0;
    for (; name[i] && i < 63; ++i) wname[i] = static_cast<wchar_t>(static_cast<unsigned char>(name[i]));
    wname[i] = L'\0';
    p_SetThreadDescription(GetCurrentThread(), wname);
}

int ThreadLedger_ExportRows(uint32_t haveSeq, char* outNames, uint32_t* outVals,
                            int maxRows, uint32_t* outMeta) {
    // Cheap poll first: relaxed load, no lock, no copy. This is the per-frame path.
    if (g_bmapSeq.load(std::memory_order_acquire) == haveSeq) return -1;
    if (!outNames || !outVals || !outMeta || maxRows <= 0) return -1;

    std::lock_guard<std::mutex> lk(g_bmapMtx);
    // ---- LG1 oracle O2: the publisher is on another thread now, so verify rather than
    // assume. Requires the publish to be flagged complete AND the front buffer to hash to
    // the digest the publisher stamped. Either failure and NOTHING crosses the FFI — a
    // partial row set silently entering the bottleneck map's accounting is worse than a
    // missing window. Counted once per window sequence, not once per poll, or a refused
    // window would inflate the counter by one per frame until the next window closes.
    const uint32_t seqNow = g_bmapSeq.load(std::memory_order_relaxed);
    if (!g_bmapComplete.load(std::memory_order_relaxed) || bmapDigestLocked() != g_bmapDigest) {
        if (seqNow != g_lastTearSeq) {
            g_lastTearSeq = seqNow;
            g_tearDetect.fetch_add(1, std::memory_order_relaxed);
            fprintf(stdout, "[LG1-ORACLE] seq=%u publish INCOMPLETE or digest MISM -- window refused\n",
                    seqNow);
            fflush(stdout);
        }
        return -1;
    }
    const int n = (g_bmapRowCount < maxRows) ? g_bmapRowCount : maxRows;
    if (n < g_bmapRowCount && seqNow != g_lastTruncSeq) {
        // The caller's buffer bound the copy. meta[1] still reports the true total so the
        // consumer can book the tail as an explicit residual, but the digest check above
        // covered the WHOLE front buffer, so verification is unaffected by truncation.
        g_lastTruncSeq = seqNow;
        g_truncSkip.fetch_add(1, std::memory_order_relaxed);
    }
    for (int i = 0; i < n; ++i) {
        std::snprintf(outNames + static_cast<size_t>(i) * 32u, 32u, "%s", g_bmapRows[i].name);
        outVals[i * 2 + 0] = g_bmapRows[i].cpuCentiMs;
        outVals[i * 2 + 1] = g_bmapRows[i].mcyc;
    }
    for (int i = 0; i < 8; ++i) outMeta[i] = g_bmapMeta[i];
    return n;
}

void ThreadLedger_SampleSummary(uint32_t* outMeta) {
    if (!outMeta) return;
    // LG1: relaxed atomic loads. The writer is the census thread now, so plain uint32
    // reads here would be a torn read on six words (safe before this rung only because
    // writer and reader happened to be the same thread).
    outMeta[0] = g_sumThreads.load(std::memory_order_relaxed);
    outMeta[1] = g_sumUserMs.load(std::memory_order_relaxed);
    outMeta[2] = g_sumKernMs.load(std::memory_order_relaxed);
    outMeta[3] = g_sumWallMs.load(std::memory_order_relaxed);
    outMeta[4] = g_sumUtilPermille.load(std::memory_order_relaxed);
    outMeta[5] = g_sumTopMcyc.load(std::memory_order_relaxed);
}
