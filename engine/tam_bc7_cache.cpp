// tam_bc7_cache.cpp — TAM tier T2, the decoded-form (BC7 block) disk cache for
// avatar bake textures. See tam_bc7_cache.h for the design rationale (why bakes
// are the only class that needs this, why the key carries discardLevel, and why
// a missing or malformed file is only ever a miss).
//
// THREADING, stated as a property rather than an argument:
//   - lookup()  runs on whatever thread is about to decode (render thread at the
//               synchronous FFI entry, or a j2c pool worker). Read-only w.r.t.
//               every structure below except the counters and the oracle stash.
//   - store()   runs on the render thread (it is fed by the fenced block-buffer
//               readback). It only ever MOVES its payload onto a bounded queue.
//   - the writer thread is the ONLY thread that opens a file for writing, the
//     ONLY thread that deletes one, and the ONLY thread that touches the subtree
//     byte counter or the trimmer's file list.
// So the single mutable structure shared across threads is the queue (one mutex)
// plus the oracle stash (one mutex, diagnostic-only). No new lock on the render
// path in the shipped configuration.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tam_bc7_cache.h"
#include "thread_ledger.h"     // L0: name the writer thread (was anonymous tid-N)
#include "ladder_cache_policy.h"   // [P2] free-disk reserve rule (before <windows.h>: its min/max macros)

#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <exception>
#include <filesystem>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_map>
#include <vector>

#if defined(_WIN32)
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  include <windows.h>
#endif

namespace tam {
namespace {

// ---------------------------------------------------------------------------
// Counters
// ---------------------------------------------------------------------------
// Every one of these is read by the [TAM-BAKE] gauge, and the gauge runs in BOTH
// A/B arms. s_bakeCpuDecodes in particular is the PRIMARY METRIC'S DENOMINATOR —
// it must be counted with the tier disabled too, or the control leg has no
// number to be compared against. Hence noteBakeCpuDecode() and reportGauge() are
// deliberately NOT gated on enabled().
std::atomic<uint64_t> s_hits{0};
std::atomic<uint64_t> s_misses{0};
std::atomic<uint64_t> s_writes{0};
std::atomic<uint64_t> s_writesDropped{0};
std::atomic<uint64_t> s_bakeCpuDecodes{0};
std::atomic<uint64_t> s_bytesRead{0};
std::atomic<uint64_t> s_evictions{0};
std::atomic<uint64_t> s_evictedBytes{0};
std::atomic<uint64_t> s_subtreeBytes{0};   // writer-owned writer; gauge reads it
std::atomic<bool>     s_subtreeSeeded{false};   // [DISKCAP-SCOPE] true once seedSubtree() stored the total
std::atomic<uint32_t> s_initCallerTid{0};   // [DISKCAP-SCOPE r3] tid that called startAtInit() (0 = never called)
std::atomic<uint32_t> s_seedTid{0};         // [DISKCAP-SCOPE r3] tid the seed walk ran on (0 = not run)
std::atomic<uint64_t> s_tmpSwept{0};        // [Duet TAM read F3] stale .tmp files the seed walk deleted
std::atomic<uint64_t> s_oracleStashed{0};
std::atomic<uint64_t> s_oracleMatches{0};
std::atomic<uint64_t> s_oracleMismatches{0};
std::atomic<uint64_t> s_gaugeNextReport{1};

// A corrupt header must never drive a multi-gigabyte resize(). The largest thing
// this tier can legitimately hold is a 4096^2 six-mip chain (~21.8MB), so 64MB
// is a generous bound that still makes garbage obviously garbage.
constexpr uint64_t kMaxBlockBytes = 64ull * 1024ull * 1024ull;

// Queue bound. Whichever binds first. A dropped write is only a FUTURE MISS —
// never an error and never a correctness change — which is what licenses
// dropping rather than blocking the render thread behind disk IO.
constexpr size_t   kMaxQueueItems = 64;
constexpr uint64_t kMaxQueueBytes = 128ull * 1024ull * 1024ull;

// Teardown must never trade the current loud joinable-thread fast-fail for an
// indefinite exit hang. The normal path drains the queue and joins.
// [TAM-ABANDON lane-HPFEED 2026-11-27] (paper cc7147c1; default ON, opt-out
// OPENGIRL_TAM_SHUTDOWN_ABANDON=0 = the old drain-all + terminate):
//   (a) BOUNDED DRAIN: kStopDrainMs after shutdown() sets g_stop (the quit), the rest of
//       the queue and the parked writes are DROPPED (s_dropAtStop). It is a cache:
//       a dropped write re-bakes next session.
//   (b) ABANDON, NOT TERMINATE: a writer still stuck in one filesystem call at
//       kShutdownTimeoutMs is DETACHED. Once g_abandoned is set the writer touches
//       no shared structure (g_q / g_files / g_parked / the counters): it returns.
//       Process exit (ExitProcess) ends it before this DLL's static destructors run;
//       sl-engine-dll is a load-time import that nothing FreeLibrary's.
//       writeOne uses CreateFileW / WriteFile, not a CRT FILE*, so a stuck write holds
//       no CRT stream lock that exit()'s stream flush could wait on.
#if defined(TAM_SHUTDOWN_TIMEOUT_MS)
constexpr uint64_t kShutdownTimeoutMs = TAM_SHUTDOWN_TIMEOUT_MS;
#else
constexpr uint64_t kShutdownTimeoutMs = 30000;
#endif
static_assert(kShutdownTimeoutMs > 0, "TAM shutdown timeout must be positive");
constexpr uint64_t kStopDrainMs = kShutdownTimeoutMs / 3;   // [TAM-ABANDON] 10 s of the 30 s
static_assert(kStopDrainMs > 0, "TAM stop-drain cap must be positive");

const char* const kRoot = "cache/textures_bc7";

// ---------------------------------------------------------------------------
// Keys and paths
// ---------------------------------------------------------------------------
uint32_t clampDiscard(int32_t d) {
    if (d < 0) return 0u;
    if (d > 15) return 15u;
    return static_cast<uint32_t>(d);
}

void uuidToHex(const uint8_t uuid[16], char out[33]) {
    static const char* kHex = "0123456789abcdef";
    for (int i = 0; i < 16; ++i) {
        out[i * 2 + 0] = kHex[(uuid[i] >> 4) & 0xF];
        out[i * 2 + 1] = kHex[uuid[i] & 0xF];
    }
    out[32] = '\0';
}

// "<32-hex>_d<N>" — the identity of a cached blob. Used verbatim as the oracle
// stash key and as the filename stem, so the two can never disagree.
std::string cacheKey(const uint8_t uuid[16], int32_t discardLevel) {
    char hex[33];
    uuidToHex(uuid, hex);
    std::string k(hex, 32);
    k += "_d";
    k += std::to_string(clampDiscard(discardLevel));
    return k;
}

std::string shardDir(const uint8_t uuid[16]) {
    char hex[33];
    uuidToHex(uuid, hex);
    std::string d(kRoot);
    d += '/';
    d += hex[0];      // first hex char, mirroring the raw cache/textures/<c>/ layout
    return d;
}

std::string cachePath(const uint8_t uuid[16], int32_t discardLevel) {
    std::string p = shardDir(uuid);
    p += '/';
    p += cacheKey(uuid, discardLevel);
    p += ".bc7";
    return p;
}

// Lazily create a directory, ignoring "already exists". Called on the writer
// thread only.
void ensureDir(const char* path) {
#if defined(_WIN32)
    CreateDirectoryA(path, nullptr);   // ERROR_ALREADY_EXISTS is the normal case
#else
    (void)path;
#endif
}

// ---------------------------------------------------------------------------
// Write queue + writer thread state
// ---------------------------------------------------------------------------
struct WriteItem {
    std::string          path;
    Bc7Header            hdr;
    std::vector<uint8_t> blocks;
};

std::mutex               g_qm;
std::condition_variable  g_qcv;
std::condition_variable  g_exitCv;
std::deque<WriteItem>    g_q;
uint64_t                 g_qBytes = 0;      // guarded by g_qm
bool                     g_stop   = false;  // guarded by g_qm
bool                     g_writerExited = false; // guarded by g_qm
std::thread              g_writer;
std::once_flag           g_writerOnce;
std::atomic<bool>        s_shutdownDone{false};

// [TAM-ABANDON] g_drainUntilNs: the stop drain's deadline (steady_clock ns), stored ONCE by
// shutdown() under g_qm with g_stop (Duet TAM read F4); 0 = no cap (not stopped, or the opt-out).
// Atomic because the writer reads it without g_qm (unparkIfClear's loop).
// g_abandoned: set by shutdown() under g_qm at the timeout, read by the writer after
// every call that can block. g_writerPhase: the writer's current call (string
// literals only), printed on [TAM-BAKE-ABANDON]. s_dropAtStop: writes dropped by the cap.
std::atomic<int64_t>     g_drainUntilNs{0};
std::atomic<bool>        g_abandoned{false};
std::atomic<const char*> g_writerPhase{"not-started"};
std::atomic<uint64_t>    s_dropAtStop{0};
std::atomic<uint64_t>    s_parkLive{0};          // g_parked.size(), mirrored for the abandon line

inline void phase(const char* p) { g_writerPhase.store(p, std::memory_order_relaxed); }
inline bool abandoned() {
#if defined(TAM_SHUTDOWN_SELFTEST)
    // Test-only SABOTAGE, absent from product objects: the writer ignores the abandon
    // (the wake fixture must then FAIL: the woken writer publishes).
    static const bool ignore = [] {
        const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_IGNORE_ABANDON");
        return e != nullptr && e[0] == '1';
    }();
    if (ignore) return false;
#endif
    return g_abandoned.load(std::memory_order_acquire);
}
inline int64_t steadyNs() {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
}
// True once the stop drain's cap has passed (never before stop, never with the opt-out). The cap
// counts from the quit, so an unpark round that was already running at stop sees it too (F4).
inline bool stopDrainExpired() {
    const int64_t until = g_drainUntilNs.load(std::memory_order_acquire);
    return until != 0 && steadyNs() >= until;
}

bool abandonEnabled() {
    static const bool v = [] {
        const char* e = og_getenv("OPENGIRL_TAM_SHUTDOWN_ABANDON");
        return !(e && e[0] == '0');          // opt-OUT, default ON
    }();
    return v;
}

// Oracle stash: cached blocks held back from the caller so the freshly encoded
// blocks can be compared against them at store(). Diagnostic path only — this
// mutex is never taken in the shipped configuration (oracleEnabled() is false).
std::mutex                                             g_stashM;
std::unordered_map<std::string, std::vector<uint8_t>>  g_stash;

// Trimmer's view of the subtree. WRITER THREAD ONLY — no lock, because no other
// thread may touch it. Seeded once by a walk, then maintained incrementally.
struct CachedFile {
    std::string path;
    uint64_t    bytes;
    uint64_t    stamp;   // last-access if the OS tracks it, else last-write
};
std::vector<CachedFile> g_files;
bool                    g_seeded = false;

// ---------------------------------------------------------------------------
// Subtree walk — the cap's seed
// ---------------------------------------------------------------------------
// RULE 3 (no tier ships without cap + evictor + gauge in the same commit) needs
// a byte total that is MEASURED, not estimated. The LOD-swap cache's 175MB cap
// never bound — it held ~924MB — because its size function under-measured what
// was retained. So this counts bytes the OS reports for files that actually
// exist, and thereafter only bytes this writer actually wrote or deleted.
//
// ⚠ STAMP CAVEAT, stated because a cap is only as good as its measurement
// function: Windows ships with NtfsDisableLastAccessUpdate enabled on most
// installs, so ftLastAccessTime frequently EQUALS ftLastWriteTime. When that is
// true this trimmer degrades from least-recently-USED to least-recently-WRITTEN.
// For this subtree those two orders are close (a bake is written the first time
// it is needed), but they are not the same order, and anyone reading an eviction
// count here should know which one they are looking at. [DISKCAP-SCOPE 2026-11-25]
// DiskCacheCap.hs does NOT walk this subtree (its engineTrees): this trim is the only
// bound on it, and diskBytes() hands its total to the viewer's [DISKCAP] line.
uint64_t fileTimeToU64(const void* ft) {
#if defined(_WIN32)
    const FILETIME* f = static_cast<const FILETIME*>(ft);
    return (static_cast<uint64_t>(f->dwHighDateTime) << 32) | f->dwLowDateTime;
#else
    (void)ft;
    return 0;
#endif
}

uint32_t curTid() {
#if defined(_WIN32)
    return static_cast<uint32_t>(GetCurrentThreadId());
#else
    return 0;
#endif
}

// [DISKCAP-SCOPE r3] S5: polled once per file by seedSubtree(). True once shutdown() has
// begun, so a quit during a warm seed stops the walk instead of waiting it out (past
// kShutdownTimeoutMs that wait ends in the [TAM-ABANDON] detach, or std::terminate with the
// opt-out). The walk is then left unseeded.
bool seedStop() {
#if defined(TAM_SHUTDOWN_SELFTEST)
    // Test-only, absent from product objects: a slow-disk surrogate per file, and the
    // SABOTAGE that removes the poll (the stall fixture must then FAIL).
    static const long stallMs = [] {
        const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_SEED_STALL_MS");
        return e ? std::strtol(e, nullptr, 10) : 0L;
    }();
    static const bool noPoll = [] {
        const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_NO_SEED_POLL");
        return e != nullptr && e[0] == '1';
    }();
    if (stallMs > 0) std::this_thread::sleep_for(std::chrono::milliseconds(stallMs));
    if (noPoll) return false;
#endif
    return s_shutdownDone.load(std::memory_order_relaxed);
}

// [Duet TAM read F3] Writer thread only, inside the seed walk. A .tmp is left by an abandoned writer
// (TAM-ABANDON) or a power loss mid-write, and the seed lists *.bc7 only, so it sat outside the cap
// until the same key was written again. Delete each <sub>/*.tmp last written BEFORE this process
// started; a newer one may be another live viewer's write in flight, and is left alone. (One still
// open in another process refuses the delete anyway: its writer's handle has no FILE_SHARE_DELETE.)
// Not subtracted from the total: a .tmp was never counted. True = shutdown began (the walk bails).
// Default ON; opt-out OPENGIRL_TAM_TMP_SWEEP=0 = no sweep, deletes nothing (review CC9627A3 R2).
// [TAM-SEED] tmpSwept= then reads 0.
bool tmpSweepEnabled() {
    static const bool v = [] {
        const char* e = og_getenv("OPENGIRL_TAM_TMP_SWEEP");
        return !(e && e[0] == '0');          // opt-OUT, default ON
    }();
    return v;
}

uint64_t processStartStamp() {
#if defined(_WIN32)
    FILETIME created, exited, kernel, user;
    if (GetProcessTimes(GetCurrentProcess(), &created, &exited, &kernel, &user))
        return fileTimeToU64(&created);
#endif
    return 0;   // unknown: sweep nothing
}

bool sweepStaleTmp(const std::string& sub) {
#if defined(_WIN32)
    if (!tmpSweepEnabled()) return false;   // opt-out: nothing deleted, the walk goes on
    static const uint64_t sessionStart = [] {
        uint64_t t = processStartStamp();
#  if defined(TAM_SHUTDOWN_SELFTEST)
        // Test-only SABOTAGE, absent from product objects: no age filter (the seed fixture's young
        // .tmp is then swept, and the sweep NEG must FAIL).
        const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_TMP_SWEEP_ALL");
        if (e != nullptr && e[0] == '1') t = UINT64_MAX;
#  endif
        return t;
    }();
    if (sessionStart == 0) return false;
    const std::string pat = sub + "/*.tmp";
    WIN32_FIND_DATAA fd;
    HANDLE h = FindFirstFileA(pat.c_str(), &fd);
    if (h == INVALID_HANDLE_VALUE) return false;
    bool bailed = false;
    do {
        if (seedStop() || abandoned()) { bailed = true; break; }
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;
        const size_t n = std::strlen(fd.cFileName);
        if (n < 4 || std::strcmp(fd.cFileName + n - 4, ".tmp") != 0) continue;   // exact suffix only
        if (fileTimeToU64(&fd.ftLastWriteTime) >= sessionStart) continue;     // this session or later
        phase("seed-sweep-tmp");   // [TAM-ABANDON]
        if (DeleteFileA((sub + "/" + fd.cFileName).c_str()))
            s_tmpSwept.fetch_add(1, std::memory_order_relaxed);
        phase("seed");
    } while (FindNextFileA(h, &fd));
    FindClose(h);
    return bailed;
#else
    (void)sub;
    return false;
#endif
}

void seedSubtree() {
    if (g_seeded) return;
    g_seeded = true;
    uint64_t total = 0;
    bool bailed = false;                                    // [DISKCAP-SCOPE r3] S5
    const auto seedT0 = std::chrono::steady_clock::now();   // [DISKCAP-SCOPE r3] ms= on [TAM-SEED]
#if defined(_WIN32)
    // The layout is exactly two levels deep (root/<hexchar>/<stem>.bc7), so this
    // is a two-level walk rather than a general recursion. If the layout ever
    // gains a level, this must gain one too — which is why the shape is spelled
    // out here instead of hidden in a recursive helper.
    std::string pat = std::string(kRoot) + "/*";
    WIN32_FIND_DATAA fd;
    HANDLE h = FindFirstFileA(pat.c_str(), &fd);
    if (h != INVALID_HANDLE_VALUE) {
        do {
            if (!(fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)) continue;
            if (fd.cFileName[0] == '.') continue;
            std::string sub = std::string(kRoot) + "/" + fd.cFileName;
            // [Duet TAM read F3] before the *.bc7 listing, which skips a shard with no .bc7
            if (sweepStaleTmp(sub)) { bailed = true; break; }
            std::string spat = sub + "/*.bc7";
            WIN32_FIND_DATAA fd2;
            HANDLE h2 = FindFirstFileA(spat.c_str(), &fd2);
            if (h2 == INVALID_HANDLE_VALUE) continue;
            do {
                if (seedStop()) { bailed = true; break; }   // [DISKCAP-SCOPE r3] S5
                if (fd2.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;
                CachedFile cf;
                cf.path  = sub + "/" + fd2.cFileName;
                cf.bytes = (static_cast<uint64_t>(fd2.nFileSizeHigh) << 32) | fd2.nFileSizeLow;
                uint64_t at = fileTimeToU64(&fd2.ftLastAccessTime);
                uint64_t wt = fileTimeToU64(&fd2.ftLastWriteTime);
                cf.stamp = at ? at : wt;
                total += cf.bytes;
                g_files.push_back(std::move(cf));
            } while (FindNextFileA(h2, &fd2));
            FindClose(h2);
            if (bailed) break;                          // [DISKCAP-SCOPE r3] S5
        } while (FindNextFileA(h, &fd));
        FindClose(h);
    }
#endif
    // [TAM-ABANDON] a walk call (FindNextFileA / FindClose) that returned after the abandon: no
    // print, no store (a stdout writer must not outlive teardown; ThreadLedger_Shutdown's LG1 note).
    if (abandoned()) return;
    const unsigned long long seedMs = static_cast<unsigned long long>(
        std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - seedT0).count());
    if (bailed) {
        // [DISKCAP-SCOPE r3] S5: shutdown began mid-walk. Left unseeded (the gauge then says
        // 'unseeded'); the writer goes on to its stop drain.
        printf("[TAM-SEED] bail=shutdown files=%zu ms=%llu\n", g_files.size(), seedMs);
        fflush(stdout);
        return;
    }
    s_seedTid.store(curTid(), std::memory_order_relaxed);
    s_subtreeBytes.store(total, std::memory_order_relaxed);
    s_subtreeSeeded.store(true, std::memory_order_release);   // [DISKCAP-SCOPE] after the total
    // [DISKCAP-SCOPE r3] own tagged line (the [TAM-BAKE] seed line below keeps its form).
    // trigger=init: startAtInit() ran before this walk; store: the first store() started it.
    {
        const uint32_t caller = s_initCallerTid.load(std::memory_order_relaxed);
        printf("[TAM-SEED] trigger=%s callerTid=%lu writerTid=%lu files=%zu bytes=%llu ms=%llu tmpSwept=%llu\n",
               caller ? "init" : "store", static_cast<unsigned long>(caller),
               static_cast<unsigned long>(curTid()), g_files.size(),
               static_cast<unsigned long long>(total), seedMs,
               static_cast<unsigned long long>(s_tmpSwept.load(std::memory_order_relaxed)));
    }
    printf("[TAM-BAKE] subtree seed: %zu files, %.1fMB (cap %.0fMB)\n",
           g_files.size(), (double)total / (1024.0 * 1024.0),
           (double)capBytes() / (1024.0 * 1024.0));
    fflush(stdout);
}

uint64_t nowStamp() {
#if defined(_WIN32)
    FILETIME ft;
    GetSystemTimeAsFileTime(&ft);
    return fileTimeToU64(&ft);
#else
    return 0;
#endif
}

// Writer thread only. Deletes oldest-stamp-first until the subtree is back under
// the low-water mark (0.9 x cap, matching DiskCacheCap.hs's low-water frac so
// the two caps trim toward compatible set-points instead of fighting).
void trimToCap() {
    const uint64_t cap = capBytes();
    if (s_subtreeBytes.load(std::memory_order_relaxed) <= cap) return;
    const uint64_t low = static_cast<uint64_t>(0.9 * static_cast<double>(cap));

    std::sort(g_files.begin(), g_files.end(),
              [](const CachedFile& a, const CachedFile& b) { return a.stamp < b.stamp; });

    size_t i = 0;
    while (i < g_files.size() && s_subtreeBytes.load(std::memory_order_relaxed) > low) {
        const CachedFile& cf = g_files[i];
        phase("trim-remove");   // [TAM-ABANDON]
        const bool removed = std::remove(cf.path.c_str()) == 0;
        if (abandoned()) return;   // [TAM-ABANDON] touch nothing after the abandon
        if (removed) {
            // Bytes ACTUALLY deleted, never an estimate.
            uint64_t cur = s_subtreeBytes.load(std::memory_order_relaxed);
            s_subtreeBytes.store(cur > cf.bytes ? cur - cf.bytes : 0, std::memory_order_relaxed);
            s_evictedBytes.fetch_add(cf.bytes, std::memory_order_relaxed);
            s_evictions.fetch_add(1, std::memory_order_relaxed);
        }
        ++i;
    }
    // ptrdiff_t, not long: `long` is 32-bit under this ABI and a silent
    // truncation here would erase the wrong range.
    if (i > 0) g_files.erase(g_files.begin(), g_files.begin() + static_cast<std::ptrdiff_t>(i));
}

// [P2 free-disk guard] Writer thread only. True while the cache volume's free space is under the reserve
// (ladder_cache::disk_low: the same rule as ladder_pool's write floor and the Haskell guard, including its
// OPENGIRL_CACHE_RESERVE_GB override). The volume is read at most once a second; a failed read keeps the last
// answer (initially "not low", the tier's old behaviour).
// [PARK] one volume read feeds both sides: the refuse side (bc7DiskLow, unchanged rule) and the clear side
// (bc7DiskClear: free >= reserve + 256 MiB, ladder_cache::disk_clear), so a parked write never thrashes at the reserve.
std::atomic<bool> s_bc7Low{false}, s_bc7Clear{true};
void bc7DiskRead() {
    static std::atomic<int64_t> s_nextNs{0};
    const int64_t now = std::chrono::duration_cast<std::chrono::nanoseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
    if (now >= s_nextNs.load(std::memory_order_relaxed)) {
        s_nextNs.store(now + 1000000000ll, std::memory_order_relaxed);
        std::error_code ec;
        const auto sp = std::filesystem::space(kRoot, ec);
        if (!ec && sp.capacity > 0) {
            const ladder_cache::ReserveOverride& o = ladder_cache::env_reserve_override();
            s_bc7Low.store(ladder_cache::disk_low((uint64_t)sp.available, (uint64_t)sp.capacity, o),
                           std::memory_order_relaxed);
            s_bc7Clear.store(ladder_cache::disk_clear((uint64_t)sp.available, (uint64_t)sp.capacity, o),
                             std::memory_order_relaxed);
        }
    }
}
bool bc7DiskLow() { bc7DiskRead(); return s_bc7Low.load(std::memory_order_relaxed); }
bool bc7DiskClear() { bc7DiskRead(); return s_bc7Clear.load(std::memory_order_relaxed); }

// [PARK] (Envy READ 5BEB3660, 2026-11-21) writes the floor refused are PARKED (blocks kept in RAM) and written once
// bc7DiskClear(), instead of being dropped for the session: the texture is already on the GPU, so nothing would ask
// again. WRITER THREAD ONLY, no lock (like g_files). Cap OPENGIRL_BC7_PARK_MB (default 64, 0 = off = the old drop);
// over the cap, the old drop. While anything is parked the writer wakes once a second.
std::deque<WriteItem> g_parked;
uint64_t              g_parkBytes = 0;
std::atomic<uint64_t> s_parked{0}, s_requeued{0}, s_parkDropped{0}, s_unparkRounds{0}, s_parkMaxBytes{0};
uint64_t parkCapBytes() {
    static const uint64_t b = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_BC7_PARK_MB");
        if (e == nullptr || *e == '\0') return 64ull << 20;
        char* end = nullptr;
        const long v = std::strtol(e, &end, 10);
        if (end == e || v < 0) return 64ull << 20;
        return (uint64_t)std::min<long>(v, 1L << 16) << 20;
    }();
    return b;
}

// [TAM-ABANDON] writer thread only: g_parked.size(), mirrored for shutdown's abandon line.
inline void parkLiveSync() { s_parkLive.store(g_parked.size(), std::memory_order_relaxed); }

// [TAM-ABANDON] writer thread only, g_qm held, stop seen and the cap passed: drop every queued
// and parked write (counted as drops, like every other refusal; parked ones also as parkDropped).
void dropAtStopLocked() {
    const uint64_t n = g_q.size() + g_parked.size();
    if (n == 0) return;
    s_dropAtStop.fetch_add(n, std::memory_order_relaxed);
    s_writesDropped.fetch_add(n, std::memory_order_relaxed);
    s_parkDropped.fetch_add(g_parked.size(), std::memory_order_relaxed);
    g_q.clear();
    g_qBytes = 0;
    g_parked.clear();
    g_parkBytes = 0;
    parkLiveSync();
}

#if defined(_WIN32)
// [TAM-ABANDON] The cache paths are ASCII by construction (kRoot + hex + "_d<N>.bc7[.tmp]").
std::wstring asciiWide(const std::string& s) { return std::wstring(s.begin(), s.end()); }

// [TAM-ABANDON] hdr + blocks into `tmp` with CreateFileW / WriteFile: no CRT FILE*, so a stuck
// call holds no CRT stream lock (exit()'s stream flush cannot wait on it). True = a complete,
// closed .tmp and not abandoned. A failed write deletes its .tmp, as before; an abandoned one
// leaves it (never read: the seed lists *.bc7 only; the next session's seed walk deletes it, F3).
bool writeTmpFile(const std::wstring& tmp, const WriteItem& item) {
    phase("CreateFileW");
    HANDLE h = CreateFileW(tmp.c_str(), GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr, CREATE_ALWAYS,   // = fopen deny-none
                           FILE_ATTRIBUTE_NORMAL, nullptr);
    if (h == INVALID_HANDLE_VALUE) return false;
#if defined(TAM_SHUTDOWN_SELFTEST)
    // Test-only, absent from product objects: the stuck call WITH THE .tmp HANDLE OPEN (Duet TAM read F1).
    // writeOne's OPENGIRL_TAM_SELFTEST_STALL_MS stalls before any file exists; this one stalls after
    // CreateFileW and before the first WriteFile (the wakeOpen fixture).
    if (const char* d = og_getenv("OPENGIRL_TAM_SELFTEST_STALL_IN_WRITE_MS")) {
        const long ms = std::strtol(d, nullptr, 10);
        phase("selftest-stall-open");
        if (ms > 0) std::this_thread::sleep_for(std::chrono::milliseconds(ms));
    }
    // Test-only SABOTAGE, absent from product objects (review CC9627A3 R1): the regression the
    // wakeOpen fixture guards, an abandon return moved above CloseHandle. The .tmp handle leaks, so
    // the wakeOpen handle NEG (--wake-open-handle-neg-child) must FAIL its handleClosed check.
    static const bool skipCloseOnAbandon = [] {
        const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_SKIP_CLOSE_ON_ABANDON");
        return e != nullptr && e[0] == '1';
    }();
    if (skipCloseOnAbandon && abandoned()) return false;
#endif
    // One call per buffer; a short write is a failure, not a retry. Each buffer fits a DWORD:
    // store() refuses a blob whose length disagrees with hdr.blockBytes (uint32).
    const auto put = [h](const void* p, size_t n, const char* ph) {
        phase(ph);
        DWORD wrote = 0;
        return WriteFile(h, p, static_cast<DWORD>(n), &wrote, nullptr) != 0 && wrote == n;
    };
    bool ok = !abandoned() && put(&item.hdr, sizeof(item.hdr), "WriteFile-hdr");
    if (ok && !item.blocks.empty())
        ok = !abandoned() && put(item.blocks.data(), item.blocks.size(), "WriteFile-blocks");
    phase("CloseHandle");
    if (CloseHandle(h) == 0) ok = false;
    if (abandoned()) return false;
    if (!ok) {
        phase("DeleteFileW-tmp");
        DeleteFileW(tmp.c_str());
    }
    return ok && !abandoned();
}
#endif

// Writer thread only. Publishes via a .tmp sibling + replace, so a torn file is
// never readable — a half-written .bc7 that passed the length check would be
// silent corruption, which is the one failure mode this tier must not have.
// [TAM-ABANDON] After every call that can block: abandoned() = return, touching nothing.
void writeOne(WriteItem& item) {
#if defined(TAM_SHUTDOWN_SELFTEST)
    // Test-only stuck-filesystem surrogate. This branch is absent from product
    // objects and exists solely to power the finite shutdown deadline.
    if (const char* delay = og_getenv("OPENGIRL_TAM_SELFTEST_STALL_MS")) {
        const long ms = std::strtol(delay, nullptr, 10);
        phase("selftest-stall");
        if (ms > 0) std::this_thread::sleep_for(std::chrono::milliseconds(ms));
        if (abandoned()) return;
    }
#endif
    // Directory creation is lazy and unconditional-but-ignored; the alternative
    // (stat first) is two syscalls to save one that already no-ops.
    phase("ensureDir-root");
    ensureDir(kRoot);
    if (abandoned()) return;
    // [P2] free disk under the reserve: refused. [PARK] parked for when space returns; over the cap (or the park off)
    // dropped as before (the tier re-bakes next time), counted with the other drops.
    phase("diskLow-space");
    const bool diskLow = bc7DiskLow();
    if (abandoned()) return;
    if (diskLow) {
        const uint64_t sz = static_cast<uint64_t>(item.blocks.size());
        const uint64_t cap = parkCapBytes();
        if (cap != 0 && g_parkBytes + sz <= cap) {
            g_parkBytes += sz;
            g_parked.push_back(std::move(item));
            parkLiveSync();   // [TAM-ABANDON]
            s_parked.fetch_add(1, std::memory_order_relaxed);
            if (g_parkBytes > s_parkMaxBytes.load(std::memory_order_relaxed))
                s_parkMaxBytes.store(g_parkBytes, std::memory_order_relaxed);
            return;
        }
        if (cap != 0) s_parkDropped.fetch_add(1, std::memory_order_relaxed);
        s_writesDropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }
    {
        const size_t slash = item.path.find_last_of('/');
        if (slash != std::string::npos) {
            phase("ensureDir-sub");
            ensureDir(item.path.substr(0, slash).c_str());
            if (abandoned()) return;
        }
    }

    const std::string tmp = item.path + ".tmp";
#if defined(_WIN32)
    // [TAM-ABANDON] Win32 file calls, not a CRT FILE* (see writeTmpFile). Same bytes, same
    // .tmp-then-replace publish as before.
    const std::wstring wtmp = asciiWide(tmp);
    if (!writeTmpFile(wtmp, item)) {
        if (abandoned()) return;
        s_writesDropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }
    phase("MoveFileExW");
    const bool published =
        MoveFileExW(wtmp.c_str(), asciiWide(item.path).c_str(), MOVEFILE_REPLACE_EXISTING) != 0;
    if (abandoned()) return;
    if (!published) {
        phase("DeleteFileW-tmp");
        DeleteFileW(wtmp.c_str());
        if (abandoned()) return;
        s_writesDropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }
#else
    FILE* f = std::fopen(tmp.c_str(), "wb");
    if (!f) { s_writesDropped.fetch_add(1, std::memory_order_relaxed); return; }

    bool ok = std::fwrite(&item.hdr, 1, sizeof(item.hdr), f) == sizeof(item.hdr);
    if (ok && !item.blocks.empty()) {
        ok = std::fwrite(item.blocks.data(), 1, item.blocks.size(), f) == item.blocks.size();
    }
    std::fclose(f);
    if (!ok) {
        std::remove(tmp.c_str());
        s_writesDropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }

    std::remove(item.path.c_str());
    const bool published = std::rename(tmp.c_str(), item.path.c_str()) == 0;
    if (!published) {
        std::remove(tmp.c_str());
        s_writesDropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }
#endif

    const uint64_t total = sizeof(Bc7Header) + item.blocks.size();
    s_subtreeBytes.fetch_add(total, std::memory_order_relaxed);
    s_writes.fetch_add(1, std::memory_order_relaxed);

    CachedFile cf;
    cf.path  = item.path;
    cf.bytes = total;
    cf.stamp = nowStamp();
    g_files.push_back(std::move(cf));
}

// [PARK] writer thread only, no lock held: once the disk is clear, write every parked item, oldest first (a refusal
// re-parks it into the fresh g_parked). One [TAM-BAKE-PARK] line per round: the gauge line may not print again after.
void unparkIfClear() {
    if (g_parked.empty() || !bc7DiskClear()) return;
    std::deque<WriteItem> p;
    p.swap(g_parked);
    g_parkBytes = 0;
    parkLiveSync();   // [TAM-ABANDON]
    const uint64_t round = s_unparkRounds.fetch_add(1, std::memory_order_relaxed) + 1;
    s_requeued.fetch_add(p.size(), std::memory_order_relaxed);
    const uint64_t w0 = s_writes.load(std::memory_order_relaxed);
    size_t done = 0;
    for (WriteItem& it : p) {
        if (stopDrainExpired()) break;   // [TAM-ABANDON] (a) past the stop-drain cap: the rest are dropped
        writeOne(it);
        if (abandoned()) return;
        ++done;
    }
    if (done < p.size()) {
        const uint64_t n = p.size() - done;
        s_dropAtStop.fetch_add(n, std::memory_order_relaxed);
        s_writesDropped.fetch_add(n, std::memory_order_relaxed);
        s_parkDropped.fetch_add(n, std::memory_order_relaxed);
    }
    trimToCap();
    if (abandoned()) return;
    printf("[TAM-BAKE-PARK] round=%llu requeued=%llu written=%llu reparked=%llu parked=%llu dropped=%llu maxMB=%.1f capMB=%llu\n",
           (unsigned long long)round, (unsigned long long)p.size(),
           (unsigned long long)(s_writes.load(std::memory_order_relaxed) - w0), (unsigned long long)g_parked.size(),
           (unsigned long long)s_parked.load(std::memory_order_relaxed),
           (unsigned long long)s_parkDropped.load(std::memory_order_relaxed),
           (double)s_parkMaxBytes.load(std::memory_order_relaxed) / (1024.0 * 1024.0),
           (unsigned long long)(parkCapBytes() >> 20));
    fflush(stdout);
}

void writerLoop() {
    // L0 (JOBSYS design 2026-08-05 §2.3): the 9th anonymous engine thread. It does
    // disk IO + LRU trim off the frame, but it ranked as `tid-N` like everything else,
    // so a cold-load window could not distinguish its disk burn from a decode worker's.
    ThreadLedger_RegisterThisThread("tam-bc7-writer");

    phase("seed");   // [TAM-ABANDON]
    seedSubtree();
    if (abandoned()) return;   // [TAM-ABANDON]
    for (;;) {
        unparkIfClear();   // [PARK]
        if (abandoned()) return;   // [TAM-ABANDON]
        WriteItem item;
        {
            std::unique_lock<std::mutex> lk(g_qm);
            // [TAM-ABANDON] shutdown sets g_abandoned under g_qm: a writer that took the lock after
            // the abandon sees it here, before it touches g_q.
            if (g_abandoned.load(std::memory_order_relaxed)) return;
            phase("wait");
            const auto ready = [] { return g_stop || !g_q.empty(); };
            if (g_parked.empty()) g_qcv.wait(lk, ready);
            else if (!g_qcv.wait_for(lk, std::chrono::seconds(1), ready)) continue;   // [PARK] the 1 s tick, only while parked
            // [TAM-ABANDON] (a) BOUNDED DRAIN. The cap counts from the quit (shutdown() stores the
            // deadline with g_stop, Duet TAM read F4); a writer still stuck in one call at 30 s is the
            // abandon's case.
            if (g_stop && stopDrainExpired()) dropAtStopLocked();
            // DRAIN on stop, unlike the j2c decode pool which DISCARDS. That pool
            // must discard because every drained job re-enters the renderer and
            // can race a destroyed VkDevice. This thread touches nothing but
            // files, so finishing the queue is both safe and desirable — the
            // whole point is a warm cache next session. The queue is bounded at
            // kMaxQueueBytes, and [TAM-ABANDON] the drain's time at kStopDrainMs
            // (opt-out OPENGIRL_TAM_SHUTDOWN_ABANDON=0: no time cap, as before).
            if (g_q.empty()) {
                // [PARK] at stop: parked writes go out if the disk is clear, else they are dropped (bounded by the
                // cap, never a wait). Producers refuse once g_stop is set, so g_q stays empty while unlocked.
                if (!g_parked.empty()) {
                    lk.unlock();
                    unparkIfClear();
                    if (abandoned()) return;   // [TAM-ABANDON] lk is unlocked: nothing more is touched
                    s_parkDropped.fetch_add(g_parked.size(), std::memory_order_relaxed);
                    s_writesDropped.fetch_add(g_parked.size(), std::memory_order_relaxed);
                    g_parked.clear();
                    g_parkBytes = 0;
                    parkLiveSync();   // [TAM-ABANDON]
                    lk.lock();
                }
                g_writerExited = true; // implies g_stop; publish before notify
                lk.unlock();
                g_exitCv.notify_all();
                return;
            }
            item = std::move(g_q.front());
            g_q.pop_front();
            const uint64_t sz = static_cast<uint64_t>(item.blocks.size());
            g_qBytes = (g_qBytes > sz) ? (g_qBytes - sz) : 0;
        }
        writeOne(item);
        if (abandoned()) return;   // [TAM-ABANDON]
        trimToCap();
        if (abandoned()) return;   // [TAM-ABANDON]
    }
}

// Called only while holding g_qm, after the caller has proved !g_stop: store() with an
// accepted queue item, or (r3) startAtInit() with none, so the writer can start on an
// empty queue (writerLoop then waits on g_stop || !g_q.empty()). Shutdown takes the same
// lock before setting g_stop, so it cannot observe a half-published writer or miss an
// accepted item.
void startWriterOnce() {
    std::call_once(g_writerOnce, [] {
        g_writer = std::thread(writerLoop);
    });
}

} // namespace

// ---------------------------------------------------------------------------
// Knobs — read once into function-local statics (thread-safe init since C++11)
// ---------------------------------------------------------------------------
bool enabled() {
    static const bool v = [] {
        const char* e = og_getenv("OPENGIRL_TAM_BC7");
        return !(e && e[0] == '0');          // opt-OUT, default ON
    }();
    return v;
}

bool oracleEnabled() {
    static const bool v = [] {
        const char* e = og_getenv("OPENGIRL_TAM_BC7_ORACLE");
        return e && e[0] == '1';             // diagnostic, default OFF
    }();
    return v;
}

bool negctlEnabled() {
    static const bool v = [] {
        const char* e = og_getenv("OPENGIRL_TAM_BC7_NEGCTL");
        return e && e[0] == '1';             // default OFF
    }();
    return v;
}

uint64_t capBytes() {
    static const uint64_t v = [] {
        const char* e = og_getenv("OPENGIRL_TAM_BC7_CAP_MB");
        long mb = 1024;
        if (e && *e) {
            char* end = nullptr;
            long n = std::strtol(e, &end, 10);
            if (end != e && n > 0) mb = n;
        }
        return static_cast<uint64_t>(mb) * 1024ull * 1024ull;
    }();
    return v;
}

// ---------------------------------------------------------------------------
// THE ONE FORMULA
// ---------------------------------------------------------------------------
// This mirrors ResourceManager::recordPendingTextureCopiesRange's per-mip block
// arithmetic exactly: mip L has extent max(1, dim >> L), a block is 4x4 texels
// and 16 bytes, and blocks are packed densely across the whole chain. Any
// divergence between this function and that copy pass is silent corruption —
// the file would pass its length check and then be copied into the image with
// the mips at the wrong offsets. That is why the arithmetic exists in exactly
// one place and both sides call it.
uint64_t colorBlockBytesForMipChain(uint32_t width, uint32_t height, uint32_t mipLevels) {
    uint64_t blocks = 0;
    for (uint32_t L = 0; L < mipLevels; ++L) {
        const uint32_t mw = std::max(1u, width  >> L);
        const uint32_t mh = std::max(1u, height >> L);
        blocks += static_cast<uint64_t>((mw + 3u) / 4u) * static_cast<uint64_t>((mh + 3u) / 4u);
    }
    return blocks * 16ull;
}
uint64_t blockBytesForMipChain(uint32_t w,uint32_t h,uint32_t levels) { return 2 * colorBlockBytesForMipChain(w,h,levels); }


// ---------------------------------------------------------------------------
// Read path
// ---------------------------------------------------------------------------
bool lookup(const uint8_t uuid[16], int32_t discardLevel,
            std::vector<uint8_t>& outBlocks,
            uint32_t& outWidth, uint32_t& outHeight, uint32_t& outMipLevels) {
    // THE A/B CONTROL ARM. It returns before touching the disk, so the control
    // leg pays no IO for a subtree that is present and warm but never read —
    // which is exactly the property that makes the same-binary env flip an
    // honest control (design sec 3.8: both arms are the same binary with
    // identical disk state, differing by one env flip).
    if (!enabled()) return false;

    const std::string path = cachePath(uuid, discardLevel);
    FILE* f = std::fopen(path.c_str(), "rb");
    if (!f) {
        s_misses.fetch_add(1, std::memory_order_relaxed);
        reportGauge(false);
        return false;
    }

    // Any validation failure below deletes the file and reports a miss. A
    // malformed .bc7 is never an error: the caller decodes as it always did and
    // the tee rewrites a good one.
    auto rejectAndDelete = [&](FILE* fh) {
        std::fclose(fh);
        std::remove(path.c_str());
        s_misses.fetch_add(1, std::memory_order_relaxed);
        reportGauge(false);
    };

    Bc7Header hdr{};
    if (std::fread(&hdr, 1, sizeof(hdr), f) != sizeof(hdr)) { rejectAndDelete(f); return false; }

    const uint32_t dl = clampDiscard(discardLevel);
    const bool structOk =
        hdr.magic == kMagic &&
        hdr.formatVersion == kFormatVersion &&
        hdr.discardLevel == dl &&
        hdr.mipLevels >= 1u && hdr.mipLevels <= 6u &&
        hdr.width > 0u && hdr.height > 0u &&
        static_cast<uint64_t>(hdr.blockBytes) <= kMaxBlockBytes &&
        static_cast<uint64_t>(hdr.blockBytes) ==
            blockBytesForMipChain(hdr.width, hdr.height, hdr.mipLevels);
    if (!structOk) { rejectAndDelete(f); return false; }

    // The file's ACTUAL length must equal header + payload. Without this a
    // truncated write (power loss mid-.tmp, a full disk) would resize() to the
    // header's claim and copy uninitialised bytes into a texture.
    if (std::fseek(f, 0, SEEK_END) != 0) { rejectAndDelete(f); return false; }
    const long endPos = std::ftell(f);
    if (endPos < 0 ||
        static_cast<uint64_t>(endPos) != sizeof(Bc7Header) + static_cast<uint64_t>(hdr.blockBytes)) {
        rejectAndDelete(f);
        return false;
    }
    if (std::fseek(f, static_cast<long>(sizeof(Bc7Header)), SEEK_SET) != 0) {
        rejectAndDelete(f);
        return false;
    }

    std::vector<uint8_t> blocks(hdr.blockBytes);
    if (!blocks.empty() &&
        std::fread(blocks.data(), 1, blocks.size(), f) != blocks.size()) {
        rejectAndDelete(f);
        return false;
    }
    std::fclose(f);

    s_hits.fetch_add(1, std::memory_order_relaxed);
    s_bytesRead.fetch_add(blocks.size(), std::memory_order_relaxed);

    // ORACLE MODE. The file was there and valid — counted as a hit, because that
    // is what the hit RATE means — but it is withheld from the caller and
    // stashed instead. The caller therefore decodes and encodes as if it had
    // missed, and store() memcmps the fresh GPU output against this stash. That
    // compares the property that actually matters ("what the cache would have
    // served == what the GPU encodes today"), not merely that a file
    // round-trips. `stashed` in the gauge is how an oracle leg is told apart
    // from a production leg.
    if (oracleEnabled()) {
        if (negctlEnabled() && !blocks.empty()) {
            // NEGCTL: a deterministic single-byte perturbation of the STASHED
            // copy. The comparison at store() MUST report a mismatch. If it does
            // not, the oracle is void and the merge is blocked — the R2
            // precedent, where the first NEGCTL did not fire and correctly held
            // the merge a round.
            blocks[blocks.size() / 2] ^= 0xFF;
        }
        {
            std::lock_guard<std::mutex> lk(g_stashM);
            g_stash[cacheKey(uuid, discardLevel)] = std::move(blocks);
        }
        s_oracleStashed.fetch_add(1, std::memory_order_relaxed);
        reportGauge(false);
        return false;
    }

    outBlocks    = std::move(blocks);
    outWidth     = hdr.width;
    outHeight    = hdr.height;
    outMipLevels = hdr.mipLevels;
    reportGauge(false);
    return true;
}

// ---------------------------------------------------------------------------
// Write path
// ---------------------------------------------------------------------------
void store(const uint8_t uuid[16], int32_t discardLevel,
           uint32_t width, uint32_t height, uint32_t mipLevels,
           std::vector<uint8_t>&& blocks) {
    if (!enabled()) return;                      // control arm writes nothing
    if (s_shutdownDone.load(std::memory_order_relaxed)) return;
    if (blocks.empty() || width == 0 || height == 0 || mipLevels == 0) return;

    const std::string key = cacheKey(uuid, discardLevel);

    if (oracleEnabled()) {
        std::vector<uint8_t> cached;
        bool have = false;
        {
            std::lock_guard<std::mutex> lk(g_stashM);
            auto it = g_stash.find(key);
            if (it != g_stash.end()) {
                cached = std::move(it->second);
                g_stash.erase(it);
                have = true;
            }
        }
        if (have) {
            bool match = (cached.size() == blocks.size());
            size_t firstDiff = 0;
            if (match) {
                if (std::memcmp(cached.data(), blocks.data(), blocks.size()) != 0) {
                    match = false;
                    while (firstDiff < blocks.size() && cached[firstDiff] == blocks[firstDiff]) {
                        ++firstDiff;
                    }
                }
            }
            if (match) {
                s_oracleMatches.fetch_add(1, std::memory_order_relaxed);
            } else {
                s_oracleMismatches.fetch_add(1, std::memory_order_relaxed);
                printf("[TAM-ORACLE] MISMATCH uuid=%s d=%u len=%zu/%zu firstDiffByte=%zu\n",
                       key.c_str(), clampDiscard(discardLevel),
                       cached.size(), blocks.size(), firstDiff);
                fflush(stdout);
            }
            // Do NOT rewrite. The file on disk is the thing under test; replacing
            // it with the fresh encode would mask exactly the divergence the
            // oracle exists to catch, and would make a second oracle leg
            // vacuously clean.
            return;
        }
        // No stash entry: this was a genuine miss even in oracle mode, so fall
        // through and write. That is how an oracle leg builds its own cache on
        // the first pass and has something to compare against on the second.
    }

    Bc7Header hdr{};
    hdr.magic         = kMagic;
    hdr.formatVersion = kFormatVersion;
    hdr.width         = width;
    hdr.height        = height;
    hdr.mipLevels     = mipLevels;
    hdr.discardLevel  = clampDiscard(discardLevel);
    hdr.blockBytes    = static_cast<uint32_t>(blocks.size());
    hdr.reserved      = 0;

    // Refuse to write a blob whose length disagrees with the mip arithmetic —
    // it would be rejected on every future read anyway, so writing it would burn
    // disk and produce a permanent miss that looks like a cold cache.
    if (static_cast<uint64_t>(hdr.blockBytes) !=
        blockBytesForMipChain(width, height, mipLevels)) {
        s_writesDropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }

    WriteItem item;
    item.path   = cachePath(uuid, discardLevel);
    item.hdr    = hdr;
    item.blocks = std::move(blocks);
    const uint64_t sz = static_cast<uint64_t>(item.blocks.size());

    {
        std::lock_guard<std::mutex> lk(g_qm);
        if (g_stop || g_q.size() >= kMaxQueueItems || g_qBytes + sz > kMaxQueueBytes) {
            // Dropped, not blocked. The render thread must never wait on disk;
            // a dropped write costs one future decode, which is the cost this
            // tier already pays today on every miss.
            s_writesDropped.fetch_add(1, std::memory_order_relaxed);
            return;
        }
        g_qBytes += sz;
        g_q.push_back(std::move(item));
        // Start under the queue lock so shutdown cannot observe a half-published
        // writer state between the accepted push and std::thread assignment.
        startWriterOnce();
    }
    g_qcv.notify_one();
}

// ---------------------------------------------------------------------------
// Gauge
// ---------------------------------------------------------------------------
// Runs in BOTH arms — with the tier disabled, hits/misses/writes stay 0 and
// bakeCpuDecodes carries the control number. Cadence uses the same CAS-on-a-
// rising-threshold shape as [TEX-NVJPOOL] so concurrent decode workers emit one
// line rather than N. shutdown() force-prints, which is the positive control:
// a session that decoded any bake at all cannot end with this line absent.
void reportGauge(bool force) {
    const uint64_t h = s_hits.load(std::memory_order_relaxed);
    const uint64_t m = s_misses.load(std::memory_order_relaxed);
    const uint64_t tot = h + m;
    if (!force) {
        uint64_t due = s_gaugeNextReport.load(std::memory_order_relaxed);
        if (!(tot >= due && s_gaugeNextReport.compare_exchange_strong(
                                due, tot + 200, std::memory_order_relaxed))) {
            return;
        }
    }
    printf("[TAM-BAKE] hits=%llu misses=%llu writes=%llu dropped=%llu bakeCpuDecodes=%llu "
           "hitPct=%.1f | diskMB=%.1f/%.0f evicted=%llu (%.1fMB) | "
           "oracle: stashed=%llu match=%llu MISMATCH=%llu | "
           "park: parked=%llu requeued=%llu parkDropped=%llu rounds=%llu | stop: dropAtStop=%llu\n",
           (unsigned long long)h,
           (unsigned long long)m,
           (unsigned long long)s_writes.load(std::memory_order_relaxed),
           (unsigned long long)s_writesDropped.load(std::memory_order_relaxed),
           (unsigned long long)s_bakeCpuDecodes.load(std::memory_order_relaxed),
           tot ? (100.0 * (double)h / (double)tot) : 0.0,
           (double)s_subtreeBytes.load(std::memory_order_relaxed) / (1024.0 * 1024.0),
           (double)capBytes() / (1024.0 * 1024.0),
           (unsigned long long)s_evictions.load(std::memory_order_relaxed),
           (double)s_evictedBytes.load(std::memory_order_relaxed) / (1024.0 * 1024.0),
           (unsigned long long)s_oracleStashed.load(std::memory_order_relaxed),
           (unsigned long long)s_oracleMatches.load(std::memory_order_relaxed),
           (unsigned long long)s_oracleMismatches.load(std::memory_order_relaxed),
           (unsigned long long)s_parked.load(std::memory_order_relaxed),      // [PARK]
           (unsigned long long)s_requeued.load(std::memory_order_relaxed),
           (unsigned long long)s_parkDropped.load(std::memory_order_relaxed),
           (unsigned long long)s_unparkRounds.load(std::memory_order_relaxed),
           (unsigned long long)s_dropAtStop.load(std::memory_order_relaxed));   // [TAM-ABANDON]
    fflush(stdout);
}

uint64_t oracleTally(uint64_t* outMatches, uint64_t* outMismatches) {
    const uint64_t mm = s_oracleMismatches.load(std::memory_order_relaxed);
    if (outMatches)    *outMatches    = s_oracleMatches.load(std::memory_order_relaxed);
    if (outMismatches) *outMismatches = mm;
    return mm;
}

// [DISKCAP-SCOPE 2026-11-25] Read-only, any thread, no lock: the subtree total this
// tier keeps (seeded when the writer starts, then moved by every write and trim) and
// whether the seed has run. r3: the writer starts at TAM init (startAtInit), or at the
// first store() if init never ran; until its walk ends the total is 0 and *outSeeded is
// false: a caller must not read that 0 as empty. A walk cut short by shutdown stays unseeded.
uint64_t diskBytes(bool* outSeeded) {
    const bool seeded = s_subtreeSeeded.load(std::memory_order_acquire);
    if (outSeeded) *outSeeded = seeded;
    return s_subtreeBytes.load(std::memory_order_relaxed);
}

// [DISKCAP-SCOPE r3] TAM init (ResourceManager::initBC7ReadbackBuffers). Before r3 the writer,
// and with it the seed walk, started only at the session's first store(): a session whose
// every bc7 lookup hit never seeded, and the [DISKCAP-ENG] sum stayed '(partial)'. The caller
// pays a lock and a thread start; the walk runs on the writer thread. Same order as store():
// g_qm, then startWriterOnce(). No-op when disabled or once shutdown has begun, so no
// thread is started that shutdown() would not join.
void startAtInit() {
    if (!enabled()) return;
    if (s_shutdownDone.load(std::memory_order_relaxed)) return;
#if defined(TAM_SHUTDOWN_SELFTEST)
    // Test-only SABOTAGE, absent from product objects: the r2 behaviour (no start at init);
    // the seed fixture must then FAIL.
    if (const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_NO_INIT_START")) {
        if (e[0] == '1') return;
    }
#endif
    s_initCallerTid.store(curTid(), std::memory_order_relaxed);
    std::lock_guard<std::mutex> lk(g_qm);
    if (g_stop) return;
    startWriterOnce();
}

uint32_t seedThreadId() { return s_seedTid.load(std::memory_order_acquire); }

// NOT gated on enabled(): this is the primary metric's denominator and the
// control arm needs it too.
void noteBakeCpuDecode() {
    s_bakeCpuDecodes.fetch_add(1, std::memory_order_relaxed);
}

uint64_t stopDropCount() { return s_dropAtStop.load(std::memory_order_relaxed); }

// PIN_RENDER lifecycle step ([LOGOUT] 9-engine-shutdown, hs-render); not a frame node.
void shutdown() {
    bool expected = false;
    if (!s_shutdownDone.compare_exchange_strong(expected, true)) return;   // idempotent
    const bool abandon = abandonEnabled();   // [TAM-ABANDON] read here, not on the writer
    {
        std::lock_guard<std::mutex> lk(g_qm);
        g_stop = true;
        // [TAM-ABANDON] (a) the drain deadline, stored once, from the quit (Duet TAM read F4). The
        // opt-out leaves it 0 = drain all.
        if (abandon) {
            int64_t capNs = static_cast<int64_t>(kStopDrainMs) * 1000000;
#if defined(TAM_SHUTDOWN_SELFTEST)
            // Test-only SABOTAGE, absent from product objects: start the drain clock late (the quitClock
            // fixture must then FAIL: a writer stuck at stop gets a second write before the cap).
            if (const char* e = og_getenv("OPENGIRL_TAM_SELFTEST_DRAIN_CLOCK_LATE_MS"))
                capNs += static_cast<int64_t>(std::strtol(e, nullptr, 10)) * 1000000;
#endif
            g_drainUntilNs.store(steadyNs() + capNs, std::memory_order_release);
        }
    }
    g_qcv.notify_all();
    if (g_writer.joinable()) {
        bool exited = false;
        size_t queued = 0;
        uint64_t queuedBytes = 0;
        {
            std::unique_lock<std::mutex> lk(g_qm);
            exited = g_exitCv.wait_for(
                lk, std::chrono::milliseconds(kShutdownTimeoutMs),
                [] { return g_writerExited; });
            if (!exited && abandon) {
                // [TAM-ABANDON] (b) under g_qm, so a writer that takes the lock later sees it.
                g_abandoned.store(true, std::memory_order_release);
                queued = g_q.size();
                queuedBytes = g_qBytes;
            }
        }
        if (!exited && !abandon) {
            std::fprintf(stderr,
                "[TAM-BAKE-FATAL] shutdown writer did not drain within %llums; terminating\n",
                static_cast<unsigned long long>(kShutdownTimeoutMs));
            std::fflush(stderr);
            std::terminate();
        }
        if (!exited) {
            // [TAM-ABANDON] (b) the writer is stuck in one call. Detach, not terminate: once it sees
            // g_abandoned it returns touching nothing, and ExitProcess ends it before this DLL's
            // static destructors run. A .tmp it was writing is never published torn: a writer stuck
            // inside MoveFileExW (call=MoveFileExW) can still finish that rename after the abandon, but
            // the file it publishes is complete and closed.
            std::fprintf(stderr,
                "[TAM-BAKE-ABANDON] shutdown writer did not exit within %llums (stop-drain cap %llums);"
                " detached, not terminated: call=%s queued=%zu queuedMB=%.1f parked=%llu dropAtStop=%llu\n",
                static_cast<unsigned long long>(kShutdownTimeoutMs),
                static_cast<unsigned long long>(kStopDrainMs),
                g_writerPhase.load(std::memory_order_relaxed), queued,
                static_cast<double>(queuedBytes) / (1024.0 * 1024.0),
                static_cast<unsigned long long>(s_parkLive.load(std::memory_order_relaxed)),
                static_cast<unsigned long long>(s_dropAtStop.load(std::memory_order_relaxed)));
            std::fflush(stderr);
            g_writer.detach();
        } else {
            g_writer.join();
        }
    }
    reportGauge(true);
}

} // namespace tam
