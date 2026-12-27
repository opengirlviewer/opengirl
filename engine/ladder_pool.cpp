/* ladder_pool.cpp -- R2: the ladder cache (default-ON) + the background ladder builder. See ladder_pool.h.
 *
 * R2b (2026-09-23, coordinator ruling): THE BUILD QUEUE HOLDS KEYS, NOT BYTES. R2's queue held a copy of every
 * missed asset in RAM under a 256 MB cap and dropped the rest (TestVenue cold: 2,855 of 4,659 lookups dropped). The
 * engine cannot re-fetch an asset by identity (the create path never learns the mesh UUID), so a missed asset is
 * SPILLED once to <cache>\pending\<assetHash>-<len>.ast by a writer thread, and the build queue carries only the
 * (assetHash, len) key. Nothing is dropped; the spill is bounded by disk, not RAM. Pending spills SURVIVE the session:
 * the next pool start re-queues them, so a cold machine's cache keeps filling across sessions instead of re-offering.
 * A spill is deleted when its ladder is written (or refused).
 *
 * R2b: BUILDER THREADS SCALE WITH IDLE CORES. `base` threads (OPENGIRL_LADDER_THREADS, default 2) run at
 * THREAD_PRIORITY_LOWEST; up to `max` (OPENGIRL_LADDER_THREADS_MAX, default logical cores - 2) more run at
 * THREAD_PRIORITY_IDLE, which Windows schedules only when no normal-priority thread (render, decode) wants the core.
 * A governor samples GetSystemTimes every second and admits one more builder while >= 3 cores sit idle, retires one
 * when < 1.5 are idle. A retired builder finishes its current mesh, then parks. OPENGIRL_LADDER_SCALE=0 pins `base`.
 *
 * [LOAD lane-LB 2026-10-10] THE LOAD GATE: inside the LOAD-WINDOW every builder takes this scene's queued builds back to
 * back, longest first (loadGateOn, below). Two queues: FRONT = this scene's misses, BACK = resumed spills + a TP's leftovers
 * (paced only; a re-request promotes). [NEG] refused / undecodable assets leave <key>.neg and are never re-queued. */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "ladder_pool.h"

#include "mesh_decode.h"   /* CpuMesh, decode_asset_to_cpu, LOD_FIRST_AVAILABLE, mesh_decode_operator_version */
#include "mesh_ladder.h"
#include "mesh_ladder_cert.h"   /* ladder_cost_curve: the visible-pixel cost curves (format 2) */
#include "mesh_simplify.h"      /* [BUDGET] simplify_set_cancel: a slack build yields within a frame of a restore */
#include "mesh_cache.h"         /* [M6g] ladder_rt_lock_wait_note: render-thread lock-wait witness */
#include "ladder_cache_policy.h"   /* [M6l] cache size + eviction policy (Envy 10-03 01:5x) */
#include "ladder_gpu.h"            /* [GI2] step 5b on the builder-GPU lane (engine_service) */
#include "ladder_pixgpu.h"         /* (b1) HYB3 item 2: the GPU pixel screen (lane-QD) */
#include "ladder_pixcpu.h"         /* (b1) HYB3 item 3: the CPU confirm (lane-QD) */
#include "ladder_geocert.h"        /* (b1) HYB3 item 3b: the FINE geo certificate (lane-QD) */
#include "prio_gate.h"             /* [P1b] the CPU-token gate (one admission primitive with lane LB's GPU granule) */
#include "pacer_aimd.h"            /* [P1b] the CPU-token controller's AIMD core */

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#ifndef PSAPI_VERSION
#define PSAPI_VERSION 2         /* GetProcessMemoryInfo -> K32GetProcessMemoryInfo (kernel32, no -lpsapi) */
#endif
#include <psapi.h>

#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include <deque>
#include <exception>
#include <filesystem>
#include <limits>
#include <mutex>
#include <stdexcept>
#include <string>
#include <thread>
#include <typeinfo>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace ladder_pool {
namespace {

constexpr uint32_t kFileMagic   = 0x4352444Cu;   /* "LDRC" */
constexpr uint32_t kFileFormat  = 1;
constexpr uint32_t kSpillMagic  = 0x5053444Cu;   /* "LDSP" */
constexpr uint32_t kNegMagic    = 0x474E444Cu;   /* "LDNG" */
constexpr uint32_t kNegFormat   = 1;

#pragma pack(push, 1)
struct FileHeader {          /* 64 bytes, then the ladder blob (ladder::ladder_pack output) */
    uint32_t magic;
    uint32_t format;
    uint64_t key;
    uint64_t assetHash;      /* FNV-1a 64 over the asset bytes */
    uint32_t assetLen;
    uint32_t blobLen;
    uint64_t blobHash;       /* FNV-1a 64 over the blob bytes */
    uint64_t paramsHash;     /* ladder::ladder_params_hash of the builder params */
    uint32_t opVersion;      /* mesh_decode_operator_version() at build time */
    uint32_t reserved[3];
};
struct SpillHeader {         /* 32 bytes, then the raw asset bytes */
    uint32_t magic;
    uint32_t len;
    uint64_t assetHash;
    uint32_t reserved[4];
};
struct NegHeader {           /* [NEG] 48 bytes, the whole <key>.neg file */
    uint32_t magic;
    uint32_t format;
    uint64_t key;
    uint64_t assetHash;
    uint32_t assetLen;
    uint32_t decodeOp;       /* mesh_decode_operator_version() when it failed */
    uint32_t ladderOp;       /* ladder::kOpVersion (+ the NEG-leg bump) when it failed */
    uint32_t status;         /* ladder::BuildStatus of the refusal, or kNegDecodeFail */
    uint32_t walkTier;       /* [REVIEW 10-18 (1)] a build refusal's walk tier + 1; 0 = a decode failure, or a file from before */
    uint32_t reserved[1];
};
#pragma pack(pop)
static_assert(sizeof(FileHeader) == 64, "ladder cache FileHeader ABI");
static_assert(sizeof(SpillHeader) == 32, "ladder spill header ABI");
static_assert(sizeof(NegHeader) == 48, "ladder negative entry ABI");
constexpr uint32_t kNegDecodeFail = 100;

struct Job {                       /* a KEY: the asset bytes live in the spill file */
    uint64_t assetHash = 0;
    uint32_t len = 0;
    bool     verify = false;       /* OPENGIRL_LADDER_VERIFY=1: a cache HIT re-built and compared (the warm == cold gate) */
    uint64_t expectHash = 0;       /* the cached entry's ladderHash */
    uint32_t srcT = 0;             /* [LOAD lane-LB] source triangles (HIGH idx / 3): the load gate builds longest first */
    bool     back = false;         /* [LOAD] on the BACK queue (resumed spill / demoted at a TP): not this scene's wanted set */
    uint64_t key = 0;              /* [FARFIRST] keyOf(assetHash, len), filled lazily by takeJob (0 = not yet) */
    bool     rewalk = false;       /* (b1) a PREVIEW / other-tier cache hit re-queued for its walk (no preview re-published) */
};
struct SpillReq {                  /* decode worker -> writer thread */
    Job job;
    std::vector<uint8_t> bytes;
};

std::atomic<uint64_t> c_lookups{0}, c_hit{0}, c_hitBad{0}, c_queued{0}, c_dropped{0}, c_dupe{0};
std::atomic<uint64_t> c_verifyQueued{0}, c_verifyOk{0}, c_verifyMismatch{0}, c_verifyBlobBad{0};
std::atomic<uint64_t> c_built{0}, c_classOff{0}, c_staticBuilt{0}, c_decodeFail{0}, c_alreadyCached{0}, c_written{0}, c_writeFail{0};
std::atomic<uint64_t> c_buildExc{0};   /* [review #2] builds ended by an exception (job failed, mesh stays un-laddered) */
std::atomic<uint64_t> c_buildExcPreviewDropped{0};   /* [N1] of those, the ones whose unconfirmed preview was removed (F8 parity) */
std::atomic<uint64_t> c_refused[8] = {};
std::atomic<uint64_t> c_buildUs{0}, c_buildUsMax{0}, c_overDeadline{0}, c_levelsSum{0};
std::atomic<uint64_t> c_srcVertsBuilt{0}, c_ladderVertsBuilt{0}, c_writtenBytes{0};
std::atomic<uint64_t> c_spilled{0}, c_spillBytes{0}, c_spillSync{0}, c_spillFail{0}, c_spillMissing{0}, c_spillBad{0};
std::atomic<uint64_t> c_resumed{0}, c_lostAtShutdown{0};
std::atomic<uint64_t> c_curved{0}, c_curveFail{0};
/* (b1) HYB3 B+ (Envy ruling lanes/lane-OP_ITEM5_PREVIEW_FINAL_RULING_2026-10-17.md 3dbaa9a2): previews published / skipped (no
 * level coarser than HIGH: the mesh waits for its final instead), finals written / failed, finals whose ladderHash differs from
 * this session's preview (an attached preview stays: final-deferred), re-walks queued from PREVIEW / other-tier hits, monotone
 * clamps, no-geo picks and degenerate level triangles (the last two must be 0), plan / walk time. */
std::atomic<uint64_t> c_hybPreview{0}, c_hybPreviewSkip{0}, c_hybFinal{0}, c_hybFinalFail{0}, c_hybFinalDiffer{0}, c_hybFinalCertOnly{0}, c_hybRewalk{0},
                      c_hybClamped{0}, c_hybNoGeo{0}, c_hybDegenerate{0}, c_hybPlanUs{0}, c_hybWalkUs{0},
                      c_hybPreviewDropped{0};   /* [FF F8] unconfirmed previews removed after a refused final */
std::atomic<uint64_t> c_gpuBuilds{0}, c_gpuFallback{0};   /* [GI2] step 5b on the GPU / GPU failed -> CPU path (any non-zero = bug) */
/* [lane M 10-02] the visible-pixel cost curves are computed only on request (OPENGIRL_LADDER_CURVES=1): no consumer
 * reads them by default. The budget selector ignores them until real-shading curves are certified (M4;
 * OPENGIRL_LADDER_CURVES_TRUSTED=1 is diagnostic), and the M3 data shows FAITHFUL legality is gated before them anyway
 * (16 / 1,126 FSI ladders have a FAITHFUL-legal level). They were the heaviest part of a build: 8 views x 4 poses
 * rasterised at 3840x2160 per level, in every builder thread. Research legs (M3) set it to 1. */
bool curvesEnabled() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_CURVES"); return e && e[0] == '1' && e[1] == '\0'; }();
    return on;
}
std::atomic<uint64_t> c_writerQBytes{0};
/* [M10] finished builds for the render thread's hot attach (leaf mutex; bounded) */
std::mutex            g_doneMu;
std::vector<uint64_t> g_doneOk, g_doneDead;
std::atomic<uint64_t> c_doneOk{0}, c_doneDead{0}, c_doneOverflow{0};
constexpr size_t      kDoneCap = 1u << 16;
void noteDone(uint64_t key, bool ok) {
    if (!hot_enabled()) return;
    std::lock_guard<std::mutex> lk(g_doneMu);
    std::vector<uint64_t>& v = ok ? g_doneOk : g_doneDead;
    if (v.size() >= kDoneCap) { ++c_doneOverflow; return; }
    v.push_back(key);
    if (ok) ++c_doneOk; else ++c_doneDead;
}
std::atomic<int>      c_activeMax{0}, c_scaleUps{0}, c_scaleDowns{0};

std::mutex               g_mu;          /* build queue + g_seen + lifecycle */
std::condition_variable  g_cv;
std::deque<Job>          g_q;           /* [LOAD] FRONT: this scene's wanted set (on_create misses since the last TP) */
std::deque<Job>          g_qBack;       /* [LOAD] BACK: resumed spills of earlier sessions + jobs demoted at a TP; paced only */
std::unordered_set<uint64_t> g_seen;    /* asset keys queued (or spilled) this session: one build per asset */
std::unordered_set<uint64_t> g_wantedKeys;   /* [LADDER-LOAD] distinct ladder keys looked up this session (under g_mu) */
std::atomic<int>         g_inBuild{0};  /* [LADDER-LOAD] builders inside buildOne on a FRONT job now (L1 waits for these) */
/* [NEG lane-LB 2026-10-10] NEGATIVE CACHE: an asset whose build was refused or did not decode gets <key>.neg, so a later
 * session neither re-queues nor re-builds it (W legs 10-10: 12 dead keys held L1 5-8 s past LOAD-DONE every session). The
 * key is the ladder key (asset content + params + decode op + kFormat + kOpVersion), so an operator fix retries them. */
std::atomic<uint64_t>    c_negHits{0}, c_negWritten{0};
/* [LOAD lane-LB 2026-10-10] builds taken through the load gate (inside the LOAD-WINDOW, unpaced) */
std::atomic<uint64_t>    c_loadBuilds{0}, c_demoted{0}, c_promoted{0};
std::atomic<bool>        g_loadWin{false};   /* [LOAD-WINDOW] open (set on the render thread by loadWindowStep) */
/* [FARFIRST lane M 10-12] per pending ladder key, the largest scale-normalised asset-unit distance v = d / (mx x scale) the
 * static selector reported for any of its instances this scene (under g_mu; cleared, and the epoch bumped, at the startup /
 * TP load edge). takeJob orders by it. */
std::unordered_map<uint64_t, float> g_farV;
std::atomic<uint32_t>    g_farEpoch{1};
/* [RANK SATDEC fix #2] per ladder key: the estimated SAVING per unit of build cost (see takeJob), as the sum over the key's
 * reported instances of demand_weight(v) (static, note_far) or set by note_demand (rigged, lane M). Under g_mu; per scene. */
std::unordered_map<uint64_t, float> g_farW;
std::atomic<uint64_t>    c_rankTaken{0};   /* jobs taken by the saving/cost rank (score > 0) */
std::atomic<uint64_t>    c_farNoted{0}, c_farTaken{0}, c_nearTaken{0};
std::mutex               g_wmu;         /* spill writer queue */
std::condition_variable  g_wcv;
std::deque<SpillReq>     g_wq;
/* Threads are DETACHED and counted, never left joinable: a joinable std::thread destroyed at process exit (a viewer
 * that exits without Renderer_Shutdown) is std::terminate. On Windows ExitProcess ends these threads before the
 * DLL's static destructors run, so a detached worker never sees a destroyed global. */
std::atomic<int>         g_nThreads{0};
std::atomic<int>         g_live{0};     /* builders + writer + governor still running, or RESERVED by the start [STARTUNLOCKED] */
std::atomic<int>         g_active{0};   /* builders allowed to take jobs: workers with index < g_active */
int                      g_base = 2, g_max = 2;
std::atomic<bool>        g_stop{false};
bool                     g_started = false;   /* under g_mu */
std::atomic<bool>        g_shutdown{false};
/* [STARTUNLOCKED lane-HPFEED 11-27] the start's create_directories is done (release, by the claiming decode worker). Until then a
 * decode worker's own backpressure spill (spillAndQueue) creates the directories itself, so it is never refused for a missing dir. */
std::atomic<bool>        g_dirsReady{false};
std::atomic<int>         g_testStartDelayMs{0};   /* TEST ONLY (test_set_start_delay_ms; never an env var): a slow mkdir stand-in */
std::atomic<int>         g_testStartState{0};     /* TEST ONLY witness: 0 not started, 1 phase B running, 2 phase B done */
/* [STARTUNLOCKED F2/F3 lane-HPFEED 11-27] TEST ONLY (never an env var). g_testStartFault: 1 = a throw inside phase B's guarded mkdir
 * block (the F2 fix must catch it), 2 = a throw before it, which nothing in startSpawn catches (the pre-F2 model, the selftest's NEG).
 * g_testStart{Spawned,GivenBack,MkdirThrew}: the claimer's StartPlan at the end of phase B (read after the claimer joined). */
std::atomic<int>         g_testStartFault{0};
std::atomic<int>         g_testStartSpawned{-1}, g_testStartGivenBack{-1};
std::atomic<bool>        g_testStartMkdirThrew{false};

uint64_t fnv(const uint8_t* p, size_t n, uint64_t h = 1469598103934665603ull) {
    for (size_t i = 0; i < n; ++i) { h ^= (uint64_t)p[i]; h *= 1099511628211ull; }
    return h;
}
uint64_t mix(uint64_t h, uint64_t x) { h ^= x; h *= 1099511628211ull; return h; }

const ladder::LadderParams& params() {
    static const ladder::LadderParams p{};   /* the R1 builder defaults; every field is in paramsHash */
    return p;
}
uint64_t paramsHash() {
    static const uint64_t h = ladder::ladder_params_hash(params());
    return h;
}

int envInt(const char* name, int dflt, int lo, int hi) {
    const char* e = og_getenv(name);
    if (!e || !e[0]) return dflt;
    const int v = std::atoi(e);
    return (v >= lo && v <= hi) ? v : dflt;
}
const std::string& cacheDir() {
    static const std::string d = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_CACHE_DIR");
        return (e && e[0]) ? std::string(e) : std::string("cache\\ladders");
    }();
    return d;
}
const std::string& pendingDir() {
    static const std::string d = cacheDir() + "\\pending";
    return d;
}
/* [M6l] size-aware cap (ladder_cache_policy.h): 8 GiB, clamped to <= 10 % of the cache volume's free space, floor 2 GiB;
 * OPENGIRL_LADDER_CACHE_MB (>= 16) = explicit. Resolved once, after prepareDir created the directory. */
const char* g_capSource = "auto";
uint64_t g_capFreeBytes = 0;
uint64_t cacheCapBytes() {
    static const uint64_t cap = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_CACHE_MB");
        const int64_t envMB = (e && e[0]) ? (int64_t)std::atoll(e) : 0;
        std::error_code ec;
        const auto sp = std::filesystem::space(cacheDir(), ec);
        g_capFreeBytes = ec ? 0 : (uint64_t)sp.available;
        if (envMB >= 16) g_capSource = "env";
        return ladder_cache::cap_bytes(g_capFreeBytes, envMB);
    }();
    return cap;
}
/* The writer's in-RAM queue. Over this, the decode worker writes its spill itself (backpressure, never a drop). */
uint64_t writerCapBytes() { return (uint64_t)envInt("OPENGIRL_LADDER_SPILLQ_MB", 128, 8, 1 << 16) * 1048576ull; }
/* [LOADSPILL lane M 10-14] the cold first visit's spill storm (Envy 15:4x item 2). An empty ladder dir made the load window spill
 * ~1 GB as ~5,800 files in ~15 s (34 of them written by decode workers past the 128 MB queue) and the frame loop froze 1.7 + 1.9 s
 * (laneM_avcold_r1 f102-103; the same build with OPENGIRL_LADDER=0: worst load frame 415 ms). While the load window is open the
 * writer writes NOTHING: misses wait in RAM up to OPENGIRL_LADDER_LOADSPILL_MB (default 256), and a miss past that is DEFERRED
 * (not seen, no pending key: re-offered on a later create). Once the window closes the writer drains, paced at
 * OPENGIRL_LADDER_SPILL_MBPS (default 16; 0 = unpaced). The session never needed the storm: cold r1 built 1,019 of the 6,111
 * keys it queued in 11 min. Opt-out OPENGIRL_LADDER_LOADSPILL=0 = the old path. */
bool loadSpillOn() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_LOADSPILL"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
uint64_t loadSpillCapBytes() { static const uint64_t b = (uint64_t)envInt("OPENGIRL_LADDER_LOADSPILL_MB", 256, 8, 1 << 16) * 1048576ull; return b; }
uint32_t spillPaceMBps() { static const uint32_t r = (uint32_t)envInt("OPENGIRL_LADDER_SPILL_MBPS", 16, 0, 1 << 16); return r; }
bool afterLoadOn();   /* below. The hold is for the after-load builder only: an in-window builder needs its spills now */
bool spillHeld() { return loadSpillOn() && afterLoadOn() && g_loadWin.load(std::memory_order_relaxed); }   /* writer holds its queue */
std::atomic<uint64_t> c_spillDeferred{0}, c_spillDeferredBytes{0}, c_spillPaceMs{0};
void loadSpillLine(uint32_t frame, const char* edge) {   /* [LOADSPILL] one line per window edge + at shutdown */
    std::fprintf(stdout, "[LOADSPILL] f=%u qpcMs=%.1f edge=%s on=%d heldMB=%.1f capMB=%llu deferred=%llu deferredMB=%.1f"
                         " paceMBps=%u paceS=%.1f spilled=%llu spillMB=%.1f spillSync=%llu\n",
                 frame, qpc_ms(), edge, loadSpillOn() ? 1 : 0, (double)c_writerQBytes.load() / 1048576.0,
                 (unsigned long long)(loadSpillCapBytes() >> 20), (unsigned long long)c_spillDeferred.load(),
                 (double)c_spillDeferredBytes.load() / 1048576.0, spillPaceMBps(), (double)c_spillPaceMs.load() / 1000.0,
                 (unsigned long long)c_spilled.load(), (double)c_spillBytes.load() / 1048576.0, (unsigned long long)c_spillSync.load());
}

std::string pathFor(uint64_t key, const char* ext) {
    char name[64];
    std::snprintf(name, sizeof(name), "\\%016llx%s", (unsigned long long)key, ext);
    return cacheDir() + name;
}
/* [SATDEC fix #2, review B4] temp files carry this process's id ("<name>.<pid>.tmp" / ".ngt"), so two viewers sharing the
 * cache never truncate each other's half-written file, and the start scan (now concurrent with this session's writes, B2)
 * never deletes one of OURS: it removes only foreign temp files older than 10 minutes (a killed run's torn write). */
const char* pidExt(const char* ext) {   /* ".tmp" -> ".<pid>.tmp"; ".ngt" -> ".<pid>.ngt" */
    static const std::string tmp = "." + std::to_string((unsigned long)GetCurrentProcessId()) + ".tmp";
    static const std::string ngt = "." + std::to_string((unsigned long)GetCurrentProcessId()) + ".ngt";
    return std::strcmp(ext, ".ngt") == 0 ? ngt.c_str() : tmp.c_str();
}
/* [SATDEC fix #2, review B1] WRITE-TIME DISK FLOOR. No cache write (ladder entry, spill, NEG) starts while the cache volume's
 * free space is under max(2 GiB, min(5 % of the volume, 10 GiB)); checked at most once a second, from any thread (a benign
 * race on a cached flag). The 10 GiB clamp on the 5 % term: BoxName's C: (20 GB free of 460 GB = 4.3 %) would otherwise refuse
 * every write and so draw no ladder at all on the gate box. A refused entry write leaves the mesh HIGH and its spill is deleted
 * (frees the disk; a later session's create re-offers the asset); a refused spill is not queued. Counted c_diskFloor. */
std::atomic<uint64_t> c_diskFloor{0};
std::atomic<bool> g_diskLowNow{false}, g_diskClearNow{true};   /* [PARK] the last volume read: the refuse side / the clear side */
void diskRead() {
    static std::atomic<int64_t> s_nextNs{0};
    const int64_t now = std::chrono::duration_cast<std::chrono::nanoseconds>(std::chrono::steady_clock::now().time_since_epoch()).count();
    int64_t next = s_nextNs.load(std::memory_order_relaxed);
    if (now >= next && s_nextNs.compare_exchange_strong(next, now + 1000000000ll, std::memory_order_relaxed)) {
        std::error_code ec;
        const auto sp = std::filesystem::space(cacheDir(), ec);
        if (!ec && sp.capacity > 0) {   /* [P2] the rule itself lives in ladder_cache_policy.h (shared with tam_bc7_cache) */
            const ladder_cache::ReserveOverride& o = ladder_cache::env_reserve_override();   /* OPENGIRL_CACHE_RESERVE_GB */
            /* clear first, low with release: a thread that sees this read's "low" never sees the clear flag from before it */
            g_diskClearNow.store(ladder_cache::disk_clear((uint64_t)sp.available, (uint64_t)sp.capacity, o), std::memory_order_relaxed);
            g_diskLowNow.store(ladder_cache::disk_low((uint64_t)sp.available, (uint64_t)sp.capacity, o), std::memory_order_release);
        }
    }
}
bool diskLow() {   /* a write about to start asks: counted (c_diskFloor) when it is refused */
    diskRead();
    const bool low = g_diskLowNow.load(std::memory_order_acquire);
    if (low) c_diskFloor.fetch_add(1, std::memory_order_relaxed);
    return low;
}
bool diskClear() { diskRead(); return g_diskClearNow.load(std::memory_order_relaxed); }   /* [PARK] the probe: never counted */
thread_local bool t_diskRefused = false;   /* the last writeEntry on this thread was refused by the disk floor */
thread_local bool t_spillRefused = false;  /* [PARK] the last writeSpill on this thread was refused by the disk floor */
/* [M6l] LRU by last USE: a cache hit refreshes the entry's mtime, so the start-of-session prune evicts least-recently
 * USED first (it was oldest-WRITTEN first, which evicted a venue's oldest ladders even while it was the one in use). */
/* [M6l-b] Envy 02:3x: ONCE per entry per session (a session's later hits of the same entry change nothing for the start
 * prune), counted with its time. Runs on the decode worker doing the cache lookup (mesh_create_decode_to_blob_impl ->
 * on_create), never on hs-render. */
std::atomic<uint64_t> c_touches{0}, c_touchNs{0};
std::mutex g_touchMu;
std::unordered_set<uint64_t> g_touched;
void touchEntry(uint64_t key) {
    {
        std::lock_guard<std::mutex> lk(g_touchMu);
        if (!g_touched.insert(key).second) return;
    }
    const auto t0 = std::chrono::steady_clock::now();
    std::error_code ec;
    std::filesystem::last_write_time(pathFor(key, ".ldr"), std::filesystem::file_time_type::clock::now(), ec);
    c_touches.fetch_add(1, std::memory_order_relaxed);
    c_touchNs.fetch_add((uint64_t)std::chrono::duration_cast<std::chrono::nanoseconds>(std::chrono::steady_clock::now() - t0).count(),
                        std::memory_order_relaxed);
}
/* Spill files are named by asset CONTENT (hash + length), not by the ladder key, so a params change re-keys the
 * build without orphaning the spill. */
std::string spillPath(uint64_t assetHash, uint32_t len, const char* ext) {
    char name[80];
    std::snprintf(name, sizeof(name), "\\%016llx-%u%s", (unsigned long long)assetHash, (unsigned)len, ext);
    return pendingDir() + name;
}
uint64_t assetKey(uint64_t assetHash, uint32_t len) { uint64_t k = mix(assetHash, len); return k ? k : 1ull; }

/* The ladder key names the ladder a build would produce: asset CONTENT, builder params (incl. phase params), operator
 * code version (ladder lane note: paramsHash does not cover it), ladder format, cache file format. */
/* [NEG, THROWAWAY: delete after the prereg's NEG leg] OPENGIRL_LADDER_OPV_BUMP=<n> keys the cache as if kOpVersion were
 * kOpVersion + n: the NEG leg shows a negative entry does NOT outlive an operator change (the dead keys are retried).
 * 0 (unset) leaves every key exactly as before. */
uint32_t ladderOpKeyed() {
    static const uint32_t v = [] { const char* e = og_getenv("OPENGIRL_LADDER_OPV_BUMP"); return ladder::kOpVersion + (uint32_t)((e && e[0]) ? std::max(0, std::atoi(e)) : 0); }();
    return v;
}
uint64_t keyOf(uint64_t assetHash, uint32_t len) {
    uint64_t h = 1469598103934665603ull;
    h = mix(h, assetHash); h = mix(h, len); h = mix(h, paramsHash());
    h = mix(h, mesh_decode_operator_version()); h = mix(h, ladder::kFormat); h = mix(h, ladderOpKeyed());
    h = mix(h, kFileFormat);
    h = mix(h, mesh_decode_tangent_convention());   /* [PRIMTAN] own field: the ladder's vertices carry tangent w */
    if (kRiggedClass) h = mix(h, mesh_decode_worn_normal_convention());   /* [WORNNRM] worn meshes only: scenery files stay good */
    return h ? h : 1ull;
}

/* Header-level validation of a cache entry against the HIGH about to be created (cheap: two small reads). */
size_t srcVertCount(const CpuMesh& m) { return m.isRigged ? m.rigVerts.size() : m.staticVerts.size(); }   /* [STATIC] */

bool validEntry(uint64_t key, uint64_t assetHash, uint32_t assetLen, const CpuMesh* high, uint64_t* ladderHashOut,
                uint32_t* hybFlagsOut = nullptr) {
    const std::string p = pathFor(key, ".ldr");
    FILE* f = std::fopen(p.c_str(), "rb");
    if (!f) return false;
    FileHeader fh{};
    ladder::Header lh{};
    bool ok = std::fread(&fh, sizeof(fh), 1, f) == 1 && std::fread(&lh, sizeof(lh), 1, f) == 1;
    std::fclose(f);
    ok = ok && fh.magic == kFileMagic && fh.format == kFileFormat && fh.key == key && fh.assetHash == assetHash &&
         fh.assetLen == assetLen && fh.paramsHash == paramsHash() && fh.opVersion == mesh_decode_operator_version() &&
         fh.blobLen >= sizeof(ladder::Header);
    ok = ok && lh.magic == ladder::kMagic && lh.format == ladder::kFormat && lh.opVersion == ladder::kOpVersion &&
         lh.totalBytes == fh.blobLen && lh.paramsHash == fh.paramsHash;
    if (ok && high) {
        ok = lh.srcVerts == (uint32_t)srcVertCount(*high) && lh.srcIndices == (uint32_t)high->idx.size() &&
             lh.nFaces == (uint32_t)high->ranges.size();
    }
    if (ok && ladderHashOut) *ladderHashOut = lh.ladderHash;
    if (ok && hybFlagsOut) *hybFlagsOut = lh.reserved[0];   /* (b1) HYB flags: PREVIEW bit + walked tier */
    return ok;
}
/* (b1) the tier the walk runs at: the user tier (OFF walks MEDIUM, as ladder_set_thread_hyb). A cache entry that is a PREVIEW,
 * or was walked at another tier, is served (the bars nest, so it is legal at any tier) and its walk re-queued. */
int hybWalkTier() { const int t = ladder_pool::user_tier(); return (t < 0 || t > 2) ? 1 : t; }
bool hybStale(uint32_t f) { return (f & ladder::kHybPreview) != 0 || (int)((f >> 4) & 3u) - 1 != hybWalkTier(); }

/* Full integrity read of an entry: header + blob payload hash + ladder_view structural validation. */
bool readBlobOk(uint64_t key, uint64_t* ladderHashOut) {
    FILE* f = std::fopen(pathFor(key, ".ldr").c_str(), "rb");
    if (!f) return false;
    FileHeader fh{};
    bool ok = std::fread(&fh, sizeof(fh), 1, f) == 1 && fh.magic == kFileMagic && fh.blobLen > 0 && fh.blobLen < (1u << 28);
    std::vector<uint8_t> blob;
    if (ok) { blob.resize(fh.blobLen); ok = std::fread(blob.data(), 1, blob.size(), f) == blob.size(); }
    std::fclose(f);
    ok = ok && fnv(blob.data(), blob.size()) == fh.blobHash;
    ladder::View v;
    ok = ok && ladder::ladder_view(blob.data(), blob.size(), v, nullptr);
    if (ok && ladderHashOut) *ladderHashOut = v.hdr->ladderHash;
    return ok;
}

/* [R3] read an entry's blob (payload hash + structural view checked). [SATDEC fix #2, reviews B4 + C1] a blob is capped at
 * 256 MB before any allocation, and an entry that OPENS but fails any check is deleted: entries are content-addressed, so the
 * next create misses and re-queues it (before, a corrupt payload counted a hit every session, its mtime refreshed by each
 * hit, so LRU never evicted it and the mesh stayed un-laddered on that machine for good). */
std::atomic<uint64_t> c_repaired{0};
bool readBlob(uint64_t key, std::vector<uint8_t>& blob) {
    blob.clear();
    const std::string p = pathFor(key, ".ldr");
    FILE* f = std::fopen(p.c_str(), "rb");
    if (!f) return false;
    FileHeader fh{};
    bool ok = std::fread(&fh, sizeof(fh), 1, f) == 1 && fh.magic == kFileMagic && fh.key == key &&
              fh.blobLen > 0 && fh.blobLen < (1u << 28);
    if (ok) { blob.resize(fh.blobLen); ok = std::fread(blob.data(), 1, blob.size(), f) == blob.size(); }
    std::fclose(f);
    ok = ok && fnv(blob.data(), blob.size()) == fh.blobHash;
    ladder::View v;
    ok = ok && ladder::ladder_view(blob.data(), blob.size(), v, nullptr);
    if (!ok) {
        blob.clear();
        if (std::remove(p.c_str()) == 0) c_repaired.fetch_add(1, std::memory_order_relaxed);
    }
    return ok;
}

bool writeEntry(uint64_t key, uint64_t assetHash, uint32_t assetLen, const std::vector<uint8_t>& blob, bool replace = false) {
    FileHeader fh{};
    fh.magic = kFileMagic; fh.format = kFileFormat; fh.key = key; fh.assetHash = assetHash; fh.assetLen = assetLen;
    fh.blobLen = (uint32_t)blob.size(); fh.blobHash = fnv(blob.data(), blob.size()); fh.paramsHash = paramsHash();
    fh.opVersion = mesh_decode_operator_version();
    t_diskRefused = diskLow();                                 /* [fix #2 B1] */
    if (t_diskRefused) return false;
    const std::string tmp = pathFor(key, pidExt(".tmp")), fin = pathFor(key, ".ldr");
    FILE* f = std::fopen(tmp.c_str(), "wb");
    if (!f) return false;
    const bool ok = std::fwrite(&fh, sizeof(fh), 1, f) == 1 && std::fwrite(blob.data(), 1, blob.size(), f) == blob.size();
    std::fclose(f);
    if (!ok) { std::remove(tmp.c_str()); return false; }
    if (replace) {   /* (b1) a FINAL over its PREVIEW: one atomic replace, no window without an entry; a reader holding the file
                      * open makes it fail, so retry briefly, then keep the preview (its hit re-queues the walk) */
        for (int i = 0; i < 5; ++i) {
            if (MoveFileExA(tmp.c_str(), fin.c_str(), MOVEFILE_REPLACE_EXISTING)) return true;
            std::this_thread::sleep_for(std::chrono::milliseconds(20));
        }
        std::remove(tmp.c_str());
        return false;
    }
    std::remove(fin.c_str());
    if (std::rename(tmp.c_str(), fin.c_str()) != 0) { std::remove(tmp.c_str()); return false; }
    return true;
}

/* [NEG] a refused / undecodable asset: one small file, written like an entry (tmp + rename). */
void writeNeg(uint64_t key, uint64_t assetHash, uint32_t assetLen, uint32_t status, int walkTier = -1) {
    NegHeader nh{};
    nh.magic = kNegMagic; nh.format = kNegFormat; nh.key = key; nh.assetHash = assetHash; nh.assetLen = assetLen;
    nh.decodeOp = mesh_decode_operator_version(); nh.ladderOp = ladderOpKeyed(); nh.status = status;
    nh.walkTier = walkTier >= 0 ? (uint32_t)walkTier + 1u : 0u;
    if (diskLow()) return;                                     /* [fix #2 B1] */
    const std::string tmp = pathFor(key, pidExt(".ngt")), fin = pathFor(key, ".neg");
    FILE* f = std::fopen(tmp.c_str(), "wb");
    if (!f) return;
    const bool ok = std::fwrite(&nh, sizeof(nh), 1, f) == 1;
    std::fclose(f);
    if (!ok) { std::remove(tmp.c_str()); return; }
    std::remove(fin.c_str());
    if (std::rename(tmp.c_str(), fin.c_str()) != 0) { std::remove(tmp.c_str()); return; }
    c_negWritten.fetch_add(1, std::memory_order_relaxed);
}
bool readNeg(uint64_t key, uint64_t assetHash, uint32_t assetLen, NegHeader* out) {
    FILE* f = std::fopen(pathFor(key, ".neg").c_str(), "rb");
    if (!f) return false;
    NegHeader nh{};
    const bool rd = std::fread(&nh, sizeof(nh), 1, f) == 1;
    std::fclose(f);
    const bool ok = rd && nh.magic == kNegMagic && nh.format == kNegFormat && nh.key == key && nh.assetHash == assetHash &&
                    nh.assetLen == assetLen && nh.decodeOp == mesh_decode_operator_version() && nh.ladderOp == ladderOpKeyed();
    if (ok && out) *out = nh;
    return ok;
}
bool validNeg(uint64_t key, uint64_t assetHash, uint32_t assetLen) { return readNeg(key, assetHash, assetLen, nullptr); }
/* [REVIEW 10-18 (1)] a stale HIT whose walk was already refused at this tier under this operator. An other-tier FINAL survives a
 * refused re-walk (N2) and the hit arm runs before the NEG arm, so without this every session decoded + prepared + screened +
 * walked it again, forever (dropPreview's warning, for FINALs). The NEG records the refused tier, so another tier still re-walks
 * once. A PREVIEW always re-walks: it is unconfirmed, and a refused final drops it (F8). Old NEGs (walkTier 0) re-walk once. */
bool rewalkRefusedHere(uint64_t key, uint64_t assetHash, uint32_t assetLen, uint32_t hybFlags) {
    if (hybFlags & ladder::kHybPreview) return false;
    NegHeader nh{};
    return readNeg(key, assetHash, assetLen, &nh) && nh.walkTier == (uint32_t)hybWalkTier() + 1u;
}
std::atomic<uint64_t> c_rewalkNegSkip{0};   /* stale hits served without a re-walk: refused at this tier [REVIEW 10-18 (1)] */

/* ---- spill: asset bytes to disk, key to the queue ---- */
bool writeSpill(const Job& j, const std::vector<uint8_t>& bytes) {
    const std::string fin = spillPath(j.assetHash, j.len, ".ast");
    std::error_code ec;
    t_spillRefused = false;
    if (std::filesystem::exists(fin, ec)) return true;          /* already spilled (an earlier session or verify) */
    t_spillRefused = diskLow();                                 /* [fix #2 B1] */
    if (t_spillRefused) return false;
    const std::string tmp = spillPath(j.assetHash, j.len, pidExt(".tmp"));
    SpillHeader sh{}; sh.magic = kSpillMagic; sh.len = j.len; sh.assetHash = j.assetHash;
    FILE* f = std::fopen(tmp.c_str(), "wb");
    if (!f) return false;
    const bool ok = std::fwrite(&sh, sizeof(sh), 1, f) == 1 && std::fwrite(bytes.data(), 1, bytes.size(), f) == bytes.size();
    std::fclose(f);
    if (!ok) { std::remove(tmp.c_str()); return false; }
    if (std::rename(tmp.c_str(), fin.c_str()) != 0) { std::remove(tmp.c_str()); return std::filesystem::exists(fin, ec); }
    c_spillBytes.fetch_add(bytes.size() + sizeof(sh), std::memory_order_relaxed);
    return true;
}
bool readSpill(const Job& j, std::vector<uint8_t>& bytes) {
    FILE* f = std::fopen(spillPath(j.assetHash, j.len, ".ast").c_str(), "rb");
    if (!f) { ++c_spillMissing; return false; }
    SpillHeader sh{};
    bool ok = std::fread(&sh, sizeof(sh), 1, f) == 1 && sh.magic == kSpillMagic && sh.len == j.len && sh.assetHash == j.assetHash;
    if (ok) { bytes.resize(sh.len); ok = std::fread(bytes.data(), 1, bytes.size(), f) == bytes.size(); }
    std::fclose(f);
    ok = ok && fnv(bytes.data(), bytes.size()) == j.assetHash;
    if (!ok) { ++c_spillBad; std::remove(spillPath(j.assetHash, j.len, ".ast").c_str()); }   /* torn/corrupt: rebuilt on a later create */
    return ok;
}
void removeSpill(const Job& j) { std::remove(spillPath(j.assetHash, j.len, ".ast").c_str()); }

void pushJob(const Job& j) {   /* g_mu NOT held by caller */
    { std::lock_guard<std::mutex> lk(g_mu); (j.back ? g_qBack : g_q).push_back(j); }
    g_cv.notify_one();
}

/* At pool start: prune an over-cap cache (least recently used first; only top-level .ldr / foreign temp files / stale .neg),
 * cap the pending spills, and RE-QUEUE the pending spills left by an earlier session.
 * [SATDEC fix #2, review B2] runs on the WRITER thread before it consumes, WITHOUT g_mu: the scan, the deletes and the reads
 * of .neg headers can take seconds on a full cache / slow disk, and every decode worker's on_create and the render thread's
 * loadFrame take g_mu. g_mu is taken only per resumed spill (splice into g_qBack / g_seen). A lookup before the splice simply
 * misses (a spill already on disk is not rewritten: writeSpill sees it and the job goes to FRONT; the splice then skips it).
 * Every directory walk uses the non-throwing increment (a throw here would end the writer thread's process). */
uint64_t pidOf(const std::filesystem::path& p) {   /* "<x>.<pid>.tmp" -> pid; 0 = an old-format (pre-fix #2) temp file */
    const std::string stem = p.stem().string();
    const size_t dot = stem.rfind('.');
    return dot == std::string::npos ? 0 : (uint64_t)std::strtoull(stem.c_str() + dot + 1, nullptr, 10);
}
bool foreignStaleTmp(const std::filesystem::directory_entry& de, std::error_code& ec) {
    if (pidOf(de.path()) == (uint64_t)GetCurrentProcessId()) return false;            /* ours: a write in progress */
    const auto age = std::filesystem::file_time_type::clock::now() - de.last_write_time(ec);
    return !ec && age > std::chrono::minutes(10);                                        /* another live viewer's, unless old */
}
struct CacheFile { std::filesystem::file_time_type t; uint64_t sz; std::filesystem::path p; };
/* [M6l] ladder_cache::evict_order over scanned .ldr files: least recently used first, to 90 % of the cap; nothing used this
 * session. Returns the bytes removed. */
uint64_t evictLru(const std::vector<CacheFile>& es, std::filesystem::file_time_type sessionT, uint64_t& pruned) {
    std::vector<ladder_cache::Entry> pe;
    pe.reserve(es.size());
    for (const auto& e : es) pe.push_back({ (int64_t)e.t.time_since_epoch().count(), e.sz });
    const int64_t sessionStart = (int64_t)sessionT.time_since_epoch().count();
    uint64_t bytes = 0;
    for (size_t i : ladder_cache::evict_order(pe, cacheCapBytes(), sessionStart)) {
        std::error_code fe;
        const auto t = std::filesystem::last_write_time(es[i].p, fe);   /* [fix #2 B2 / #3 N2] touched since its scan: keep */
        if (fe || t != es[i].t || t >= sessionT) continue;
        if (std::filesystem::remove(es[i].p, fe)) { ++pruned; bytes += es[i].sz; }
    }
    return bytes;
}
/* [N5 MID-SESSION CAP, review N5] the cap held only at pool start, and that prune leaves up to 90 % of it, so ONE new busy
 * place (TestVenue: 1,206 ladders = 650 MB) passed it mid-session. Every install counts its bytes; past the cap the start's LRU
 * pass re-runs over the .ldr files (single-flight), then not again until ladder_cache::mid_next_at. It evicts only OLDER
 * sessions' entries: this session's stay pinned (hot attaches and lane attaches read them back lazily), so a session that
 * alone outgrows the cap stays over it until the next start, bounded by the builder's rate and the write-time disk floor. */
std::atomic<uint64_t> g_ldrBytes{0};           /* .ldr bytes: prepareDir's total after its prune + every install since */
std::atomic<uint64_t> g_midAt{0};              /* the next pass runs once g_ldrBytes passes this */
std::atomic<bool> g_midBusy{false}, g_prepared{false};
/* [STARTUNLOCKED F1 lane-HPFEED 11-27] the session start: written once, in phase A (startLocked, g_mu held), before any lookup can
 * touch an entry. Read by prepareDir (the writer, spawned after phase A) and by the mid pass (only after g_prepared). */
std::filesystem::file_time_type g_sessionT{};
std::atomic<bool> g_testSessionLate{false};    /* TEST ONLY (test_set_session_start_late): prepareDir takes the start itself, as before F1 */
std::atomic<uint64_t> c_midPasses{0};
void noteInstalled(uint64_t bytes) {
    const uint64_t now = g_ldrBytes.fetch_add(bytes, std::memory_order_relaxed) + bytes;
    if (!g_prepared.load(std::memory_order_acquire) || !ladder_cache::mid_due(now, g_midAt.load(std::memory_order_relaxed))) return;
    bool idle = false;
    if (!g_midBusy.compare_exchange_strong(idle, true)) return;
    std::vector<CacheFile> es;
    uint64_t total = 0, pruned = 0;
    std::error_code ec;
    const std::filesystem::directory_iterator dEnd;
    for (std::filesystem::directory_iterator it(cacheDir(), ec); !ec && it != dEnd; it.increment(ec)) {
        std::error_code fe;
        if (!it->is_regular_file(fe) || it->path().extension() != ".ldr") continue;
        const uint64_t sz = (uint64_t)it->file_size(fe);
        es.push_back({ it->last_write_time(fe), sz, it->path() });
        total += sz;
    }
    const uint64_t freed = evictLru(es, g_sessionT, pruned);
    total -= std::min(total, freed);
    g_ldrBytes.store(total, std::memory_order_relaxed);   /* re-synced to the scan (an install racing it is re-counted next pass) */
    g_midAt.store(ladder_cache::mid_next_at(cacheCapBytes(), total), std::memory_order_relaxed);
    const uint64_t n = ++c_midPasses;
    std::fprintf(stdout, "[LADDER-CACHE-MID] pass=%llu entries=%zu MB=%.1f capMB=%.0f pruned=%llu prunedMB=%.1f nextAtMB=%.0f\n",
                 (unsigned long long)n, es.size() - (size_t)pruned, (double)total / 1048576.0, (double)cacheCapBytes() / 1048576.0,
                 (unsigned long long)pruned, (double)freed / 1048576.0, (double)g_midAt.load() / 1048576.0);
    std::fflush(stdout);
    g_midBusy.store(false);
}
/* [FF F4] bytes that left the disk: a FINAL replacing this build's own counted PREVIEW, or a dropped preview (F8). Saturating:
 * a mid pass may have re-synced the counter in between (either order nets the disk change exactly). */
void noteUncounted(uint64_t bytes) {
    uint64_t cur = g_ldrBytes.load(std::memory_order_relaxed);
    while (!g_ldrBytes.compare_exchange_weak(cur, ladder_cache::uncount(cur, bytes), std::memory_order_relaxed)) {}
}
/* [FF F8] a refused FINAL after a PREVIEW of the same key (written by this job, or a re-walked one from an earlier session): the
 * preview was never CPU-confirmed, so it must not outlive the refusal (it would hide the NEG and be re-walked every session). */
bool dropPreview(uint64_t key) {
    std::error_code fe;
    const std::filesystem::path p = pathFor(key, ".ldr");
    const uint64_t sz = (uint64_t)std::filesystem::file_size(p, fe);
    if (!fe && std::filesystem::remove(p, fe)) { noteUncounted(sz); ++c_hybPreviewDropped; return true; }
    return false;
}
void prepareDir() {
    std::error_code ec;
    std::filesystem::create_directories(pendingDir(), ec);
    std::vector<CacheFile> es;
    uint64_t total = 0, negEntries = 0, negPruned = 0;
    /* [fix #3, review N2] the session start is taken BEFORE the scan: a hit during the scan sets its entry's mtime >= this, so the
     * prune below keeps it (taken after the scan, a hit between its file's scan and that point looked older and was pruned).
     * [STARTUNLOCKED F1] It is taken in phase A, not here: lookups run, and their hits touch, during phase B, which ends before this
     * writer exists. Taken here, phase B's hits looked older than the session and were prunable. */
    const auto sessionT = g_testSessionLate.load(std::memory_order_relaxed) ? std::filesystem::file_time_type::clock::now() : g_sessionT;
    const std::filesystem::directory_iterator dEnd;
    for (std::filesystem::directory_iterator it(cacheDir(), ec); !ec && it != dEnd; it.increment(ec)) {
        const auto& de = *it;
        std::error_code fe;
        if (!de.is_regular_file(fe)) continue;
        const auto ext = de.path().extension().string();
        if (ext == ".tmp" || ext == ".ngt") { if (foreignStaleTmp(de, fe)) std::filesystem::remove(de.path(), fe); continue; }   /* a torn write from a killed run */
        if (ext == ".neg") {   /* [NEG] 48 bytes each; [fix #2 B1] one from another operator version can never hit again: pruned */
            NegHeader nh{};
            FILE* f = std::fopen(de.path().string().c_str(), "rb");
            const bool rd = f && std::fread(&nh, sizeof(nh), 1, f) == 1;
            if (f) std::fclose(f);
            if (!rd || nh.magic != kNegMagic || nh.format != kNegFormat || nh.decodeOp != mesh_decode_operator_version() ||
                nh.ladderOp != ladderOpKeyed()) {
                if (std::filesystem::remove(de.path(), fe)) ++negPruned;
            } else ++negEntries;
            continue;
        }
        if (ext != ".ldr") continue;
        const uint64_t sz = (uint64_t)de.file_size(fe);
        es.push_back({ de.last_write_time(fe), sz, de.path() });
        total += sz;
    }
    uint64_t pruned = 0;
    const uint64_t cap = cacheCapBytes();
    const uint64_t prunedBytes = evictLru(es, sessionT, pruned);
    total -= std::min(total, prunedBytes);
    g_sessionT = sessionT;   /* [N5] the mid-session pass pins what this pass pinned */
    g_ldrBytes.fetch_add(total, std::memory_order_relaxed);
    g_midAt.store(cap, std::memory_order_relaxed);
    g_prepared.store(true, std::memory_order_release);
    /* resume: pending spills, oldest first; [fix #2 B1] over kPendingCap the OLDEST go first (not this scene's: a later
     * create re-spills an asset it still wants) */
    std::vector<CacheFile> ps;
    uint64_t pendBytes = 0, pendPruned = 0;
    for (std::filesystem::directory_iterator it(pendingDir(), ec); !ec && it != dEnd; it.increment(ec)) {
        const auto& de = *it;
        std::error_code fe;
        if (!de.is_regular_file(fe)) continue;
        const auto ext = de.path().extension().string();
        if (ext == ".tmp") { if (foreignStaleTmp(de, fe)) std::filesystem::remove(de.path(), fe); continue; }
        if (ext != ".ast") continue;
        const uint64_t sz = (uint64_t)de.file_size(fe);
        ps.push_back({ de.last_write_time(fe), sz, de.path() });
        pendBytes += sz;
    }
    std::sort(ps.begin(), ps.end(), [](const CacheFile& a, const CacheFile& b) { return a.t < b.t; });
    for (const auto& e : ps) {
        unsigned long long h = 0; unsigned len = 0;
        if (std::sscanf(e.p.filename().string().c_str(), "%16llx-%u.ast", &h, &len) != 2) continue;
        Job j; j.assetHash = (uint64_t)h; j.len = (uint32_t)len; j.back = true;   /* [LOAD] not this scene's: paced only */
        bool seen;
        { std::lock_guard<std::mutex> lk(g_mu); seen = g_seen.count(assetKey(j.assetHash, j.len)) != 0; }
        if (seen) continue;                                            /* this session already wants (or queued) it */
        if (pendBytes > ladder_cache::kPendingCap) {                   /* the delete runs with no lock held */
            std::error_code fe;
            if (std::filesystem::remove(e.p, fe)) { pendBytes -= std::min(pendBytes, e.sz); ++pendPruned; }
            continue;
        }
        {
            std::lock_guard<std::mutex> lk(g_mu);
            if (!g_seen.insert(assetKey(j.assetHash, j.len)).second) continue;
            g_qBack.push_back(j);
        }
        ++c_resumed;
    }
    g_cv.notify_all();
    std::fprintf(stdout, "[LADDER-CACHE] dir=%s entries=%zu MB=%.1f capMB=%.0f capSource=%s freeGB=%.1f pruned=%llu prunedMB=%.1f params=%016llx op=%u"
                         " resumedPending=%llu pendingMB=%.1f negEntries=%llu opKeyed=%u negPruned=%llu pendPruned=%llu\n",
                 cacheDir().c_str(), es.size() - (size_t)pruned, (double)total / 1048576.0, (double)cap / 1048576.0,
                 g_capSource, (double)g_capFreeBytes / 1073741824.0, (unsigned long long)pruned, (double)prunedBytes / 1048576.0, (unsigned long long)paramsHash(),
                 (unsigned)mesh_decode_operator_version(), (unsigned long long)c_resumed.load(), (double)pendBytes / 1048576.0,
                 (unsigned long long)negEntries, (unsigned)ladderOpKeyed(), (unsigned long long)negPruned, (unsigned long long)pendPruned);
    std::fflush(stdout);
}

void threadExit() {
    { std::lock_guard<std::mutex> lk(g_mu); g_live.fetch_sub(1); }
    g_cv.notify_all();
}

/* [PARK] (Envy READ 5BEB3660, 2026-11-21) cache work the disk floor refused comes back when space returns, instead of being
 * dropped for the session (its key stayed in g_seen, so no later create re-offered it). A refused SPILL keeps its asset bytes
 * in RAM (key still in g_seen, hot key still pending); a refused FINAL entry keeps its spill on disk and parks the Job (rebuilt
 * from the spill). While anything is parked the writer wakes once a second and hands it all back once diskClear() (reserve +
 * 256 MiB, ladder_cache_policy.h). Cap OPENGIRL_LADDER_PARK_MB (default 64, 0 = off = the old drop). Over the cap: the old
 * drop, plus the key leaves g_seen (a later create re-offers it, the LOADSPILL-defer pattern) and the hot key is reported dead. */
std::deque<SpillReq>  g_wParked;          /* guarded by g_wmu: refused spills, oldest first */
std::deque<Job>       g_jParked;          /* guarded by g_wmu: refused finals (their spills stay on disk) */
uint64_t              g_parkBytes = 0;    /* guarded by g_wmu: g_wParked's asset bytes (a parked Job holds none) */
std::atomic<uint64_t> g_parkedN{0};       /* g_wParked + g_jParked, read without the lock */
std::atomic<uint64_t> c_parked{0}, c_requeued{0}, c_parkDropped{0}, c_unparkRounds{0}, c_parkMaxBytes{0};
constexpr size_t kParkJobsMax = 1u << 16;
uint64_t parkCapBytes() { static const uint64_t b = (uint64_t)envInt("OPENGIRL_LADDER_PARK_MB", 64, 0, 1 << 16) * 1048576ull; return b; }
bool parkOn(const Job& j) { return parkCapBytes() != 0 && !j.verify && !g_stop.load(); }
void reofferLater(const Job& j) {   /* over the cap: a later create of this asset offers it again */
    ++c_parkDropped;
    std::lock_guard<std::mutex> lk(g_mu);
    g_seen.erase(assetKey(j.assetHash, j.len));
}
void parkSpill(SpillReq&& r) {   /* caller: the floor refused r and parkOn(r.job); g_wmu / g_mu NOT held */
    const uint64_t sz = r.bytes.size();
    bool parked = false;
    {
        std::lock_guard<std::mutex> lk(g_wmu);
        if (g_parkBytes + sz <= parkCapBytes()) {
            g_parkBytes += sz;
            g_wParked.push_back(std::move(r));
            ++g_parkedN; ++c_parked; parked = true;
            if (g_parkBytes > c_parkMaxBytes.load(std::memory_order_relaxed)) c_parkMaxBytes.store(g_parkBytes, std::memory_order_relaxed);
        }
    }
    if (parked) { g_wcv.notify_one(); return; }   /* the writer switches to its 1 s tick */
    ++c_spillFail;
    reofferLater(r.job);
    if (!r.job.rewalk) noteDone(keyOf(r.job.assetHash, r.job.len), false);   /* a rewalk's entry is already served */
}
bool parkJob(const Job& j) {   /* caller: the floor refused j's FINAL and parkOn(j); true = parked (keep its spill) */
    {
        std::lock_guard<std::mutex> lk(g_wmu);
        if (g_jParked.size() >= kParkJobsMax) return false;
        g_jParked.push_back(j);
        ++g_parkedN; ++c_parked;
    }
    g_wcv.notify_one();
    return true;
}
void unparkIfClear() {   /* writer thread; no lock held. A no-op unless something is parked and the disk is clear */
    if (g_parkedN.load(std::memory_order_relaxed) == 0 || g_stop.load() || !diskClear()) return;
    std::deque<Job> js;
    uint64_t n = 0;
    {
        std::lock_guard<std::mutex> lk(g_wmu);
        for (auto it = g_wParked.rbegin(); it != g_wParked.rend(); ++it) {   /* ahead of the queue, oldest first */
            it->job.back = true;   /* an earlier scene's miss: paced (BACK), never one the load gate waits for */
            c_writerQBytes.fetch_add(it->bytes.size(), std::memory_order_relaxed);
            g_wq.push_front(std::move(*it));
        }
        n = g_wParked.size() + g_jParked.size();
        g_wParked.clear(); g_parkBytes = 0;
        js.swap(g_jParked);
        g_parkedN.store(0, std::memory_order_relaxed);
    }
    for (Job& j : js) { j.back = true; pushJob(j); }   /* paced; a create of the same asset promotes it to the front */
    c_requeued.fetch_add(n, std::memory_order_relaxed);
    ++c_unparkRounds;
}

/* ---- the spill writer: bytes to disk, then the KEY to the build queue ---- */
void writerThread() {
    SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_BELOW_NORMAL);   /* IO-bound; must keep up with arrival */
    try { prepareDir(); } catch (...) {}   /* [fix #2 B2] off g_mu; a filesystem throw costs the prune / resume, not the process */
    for (;;) {
        unparkIfClear();                          /* [PARK] */
        SpillReq r;
        {
            std::unique_lock<std::mutex> lk(g_wmu);
            const auto ready = [] { return g_stop.load() || (!g_wq.empty() && !spillHeld()); };   /* [LOADSPILL] held in the window */
            const auto parked = [] { return !g_wParked.empty() || !g_jParked.empty(); };
            if (!parked()) g_wcv.wait(lk, [&] { return ready() || parked(); });
            else g_wcv.wait_for(lk, std::chrono::seconds(1), ready);
            if (!ready()) continue;               /* [PARK] a fresh park or the 1 s tick: back to unparkIfClear */
            if (g_wq.empty()) break;              /* stop requested and drained */
            r = std::move(g_wq.front());
            g_wq.pop_front();
        }
        const size_t rBytes = r.bytes.size();
        c_writerQBytes.fetch_sub(rBytes, std::memory_order_relaxed);
        if (writeSpill(r.job, r.bytes)) { ++c_spilled; if (!g_stop.load()) pushJob(r.job); }
        else if (t_spillRefused && parkOn(r.job)) parkSpill(std::move(r));   /* [PARK] */
        else ++c_spillFail;
        if (loadSpillOn() && spillPaceMBps() && !g_stop.load()) {   /* [LOADSPILL] a paced drain: never a write storm */
            const uint64_t us = (uint64_t)rBytes * 1000000ull / ((uint64_t)spillPaceMBps() * 1048576ull);
            if (us) { std::this_thread::sleep_for(std::chrono::microseconds(us)); c_spillPaceMs.fetch_add(us / 1000, std::memory_order_relaxed); }
        }
    }
    threadExit();
}

/* [M6g] [LADDER-MEM] (Envy 17:1x): the memory picture around each build, to tell a paging stall from a hand-off wait
 * (mZ2: one 14.1 s frame while three 20k-50k vertex builds finished). Process-wide figures: with two builders the
 * deltas overlap, so they are a witness, not an attribution. */
int activeNow();   /* below: builders allowed to take jobs after the pool cap */
struct MemSnap { uint32_t availMB = 0; double commitMB = 0.0, peakCommitMB = 0.0; uint32_t pageFaults = 0; };
MemSnap memSnap() {
    MemSnap s;
    MEMORYSTATUSEX ms; ms.dwLength = sizeof(ms);
    if (GlobalMemoryStatusEx(&ms)) s.availMB = (uint32_t)(ms.ullAvailPhys >> 20);
    PROCESS_MEMORY_COUNTERS_EX pmc; pmc.cb = sizeof(pmc);
    if (GetProcessMemoryInfo(GetCurrentProcess(), (PROCESS_MEMORY_COUNTERS*)&pmc, sizeof(pmc))) {
        s.commitMB = (double)pmc.PrivateUsage / 1048576.0;
        s.peakCommitMB = (double)pmc.PeakPagefileUsage / 1048576.0;
        s.pageFaults = (uint32_t)pmc.PageFaultCount;
    }
    return s;
}

/* [BUDGET lane M 10-06] a SLACK build must yield within a frame when the window comes back (owner's 10-05 restore-freeze
 * rule): its operator / curve loops poll slackCancelPred (via simplify_set_cancel); visible = stop, the job goes back to
 * the front of the queue (its spill stays), nothing is written. Witnesses: aborts, the ms from the renderer's restore
 * (note_restore) to the abort, builds still in flight at the first frame after a restore (vk_engine [RESTORE-FF]). */
std::atomic<int>      g_slackInFlight{0};
std::atomic<int64_t>  g_restoreNs{0};
std::atomic<uint64_t> c_slackAborts{0}, c_slackYieldN{0}, c_slackYieldUsMax{0};
thread_local bool     t_slackCancelled = false;
int64_t steadyNs() {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(std::chrono::steady_clock::now().time_since_epoch()).count();
}
bool slackOpen();
/* [SATDEC fix #2, review B5] EVERY build is cancellable by shutdown: the builder installs buildCancelPred for its whole life,
 * true once g_stop is set (OR the slack test for a slack build). Before, only slack builds had a predicate, so quitting
 * during a visible / pressure build blocked Renderer_Shutdown for up to 5 s. A cancel never changes a finished ladder. */
thread_local bool t_slackBuild = false;
bool slackCancelPred();
bool buildCancelPred() {
    if (g_stop.load(std::memory_order_relaxed)) return true;
    return t_slackBuild && slackCancelPred();
}
bool slackCancelPred() {   /* polled every 256 operator iterations / every curve sample; the window test at most every 1 ms */
    if (t_slackCancelled) return true;
    thread_local int64_t last = 0;
    const int64_t t = steadyNs();
    if (t - last < 1000000) return false;
    last = t;
    if (!slackOpen()) t_slackCancelled = true;
    return t_slackCancelled;
}
void slackAbort(const Job& job) {   /* [BUDGET] back to the queue front; the spill stays; nothing reported done or dead */
    if (g_stop.load()) return;   /* [fix #2 B5] cancelled by shutdown: the spill stays and resumes next session */
    c_slackAborts.fetch_add(1, std::memory_order_relaxed);
    const int64_t r = g_restoreNs.load(std::memory_order_relaxed);
    const int64_t now = steadyNs();
    if (r > 0 && now >= r && now - r < 10000000000ll) {   /* a restore the renderer saw in the last 10 s */
        const uint64_t us = (uint64_t)((now - r) / 1000);
        c_slackYieldN.fetch_add(1, std::memory_order_relaxed);
        uint64_t mx = c_slackYieldUsMax.load(std::memory_order_relaxed);
        while (us > mx && !c_slackYieldUsMax.compare_exchange_weak(mx, us, std::memory_order_relaxed)) {}
    }
    std::lock_guard<std::mutex> lk(g_mu);
    (job.back ? g_qBack : g_q).push_front(job);
}

/* [STATIC lane M 10-07] A static mesh enters the builder as a ONE-JOINT RIG: every record keeps its position, normal, uv,
 * tangent and colour verbatim, joint 0 at weight 1. The rest pose is then the only pose (the skin L1 term is 0), and the
 * ladder is the one the desk ceiling built (cert-probe --static-meshes, a13bda0d2: the same wrap, the same builder). The
 * levels reach the live mesh as index lists through the blob's perm (the MIP LANES remap), so the static mesh keeps its
 * own PBRVertex VB and numbering; nothing of this wrap is ever uploaded. */
void wrapStaticAsOneJointRig(CpuMesh& m) {
    m.rigVerts.resize(m.staticVerts.size());
    for (size_t i = 0; i < m.staticVerts.size(); ++i) {
        const PBRVertex& s = m.staticVerts[i];
        SkinnedPBRVertex& d = m.rigVerts[i];
        std::memcpy(d.pos, s.pos, sizeof d.pos); std::memcpy(d.normal, s.normal, sizeof d.normal);
        std::memcpy(d.texCoord, s.texCoord, sizeof d.texCoord); std::memcpy(d.tangent, s.tangent, sizeof d.tangent);
        std::memcpy(d.color, s.color, sizeof d.color);
        d.jointIndices[0] = d.jointIndices[1] = d.jointIndices[2] = d.jointIndices[3] = 0;
        d.jointWeights[0] = 1.0f; d.jointWeights[1] = d.jointWeights[2] = d.jointWeights[3] = 0.0f;
    }
    m.staticVerts.clear();
    m.jointNames.assign(1, "mPelvis");
    m.isRigged = true;
}
/* The pool's input for a decoded mesh: false = its class is off (the class switch, ladder_pool.h); a static mesh is wrapped. */
bool admitClass(CpuMesh& m) {
    if (!class_on(m.isRigged)) return false;
    if (!m.isRigged) wrapStaticAsOneJointRig(m);
    return true;
}

/* [P1b lane M 2026-10-11] CPU TOKENS. Prereg lanes/lane-M_PACER_PREREG_2026-10-11.md §P1b + Envy's 03:4x ruling; default ON,
 * OPENGIRL_LADDER_PACER=0 restores today's free threads (no gate, no controller). In the load the LOAD gate runs every builder
 * back to back, and the render frame grows with the number of builders doing CPU work at once (YB4K 4K load-study: 40-60 s
 * totalMs p50 T4 61 / C 105 / N 125 ms). Builders already run at LOWEST / IDLE priority; the contention is shared hardware
 * (SMT siblings, L3, memory bandwidth), which priority cannot fix. So a builder holds one of k CPU TOKENS only while its job
 * does CPU work: decode, the class wrap, the operator, BVH / lattice / packing, the CPU cert / flip path, curves, ladder_pack.
 * It holds none across IO (validEntry, readSpill, writeEntry, writeNeg, removeSpill) or across a GPU wait: mesh_ladder's
 * ticket waits release and re-acquire through ladder_set_thread_wait_hook. The writer thread is IO only (it writes bytes the
 * decode worker already built), so the IO rule covers it and it takes no token. Attach runs on the render thread.
 * Grant order (pacer::PrioGate, the one gate shared with lane LB's GPU granule): protected first, then a job re-acquiring
 * after a GPU wait (it holds a decoded mesh; the gate's resume class, so aging never puts fresh starts ahead of it, LB F2),
 * then 2 s aging, then arrival. The protected bit is re-read at every acquire, the resume included (LB F6).
 * [The protected bit is lane LB's ADMIT_SPEC §2 note_protected, NOT on this branch: every key is unprotected until it lands.]
 * The controller (k) is tokFrame, in tick. Lock: the gate's mutex is a leaf; no pool lock is held at any gate call. */
constexpr int        kTokMin = 2, kTokStart = 3;   /* Envy 03:4x: k_min 2, start 3 */
constexpr uint64_t    kTokFreshBit = 1ull << 61;   /* lane LB's §2 layout: bit 61 = fresh (CPU tokens only) */
pacer::PrioGate       g_cpuGate{kTokStart, kTokFreshBit};   /* k until the controller's first tick */
std::atomic<uint64_t> g_tokSeq{0};
thread_local int64_t  t_tok = 0;      /* units this builder holds (0 or 1) */
thread_local uint64_t t_tokKey = 0;   /* this builder's job key */
thread_local const Job* t_tokJob = nullptr;   /* the job being built (the protected bit is re-read from it) */
bool pacerOn() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_PACER"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
uint64_t tokProtBit(const Job&) {   /* lane LB's §2 note_protected goes here (0 = protected); until then every job is unprotected */
    return pacer::kUnprotectedBit;
}
uint64_t tokKeyFor(const Job& job) {
    return tokProtBit(job) | kTokFreshBit | (g_tokSeq.fetch_add(1, std::memory_order_relaxed) & (kTokFreshBit - 1));
}
bool tokCancel() { return simplify_cancel_poll(); }   /* a slack build's restore; false for every other build */
bool tokAcquire() {   /* false = the gate closed (shutdown) or a slack build's restore */
    if (!pacerOn() || t_tok > 0) return true;
    if (t_tokJob) t_tokKey = (t_tokKey & ~pacer::kUnprotectedBit) | tokProtBit(*t_tokJob);   /* LB F6: promoted mid-job */
    t_tok = g_cpuGate.acquire(t_tokKey, 1, &tokCancel);
    return t_tok > 0;
}
void tokRelease() {
    if (t_tok > 0) { g_cpuGate.release(t_tok); t_tok = 0; }
}
void tokWaitHook(bool waiting) {   /* mesh_ladder, around a pending GPU ticket */
    if (waiting) { tokRelease(); return; }
    t_tokKey &= ~kTokFreshBit;     /* a resume goes before fresh starts */
    (void)tokAcquire();            /* refused = shutdown / restore: the job is ending (its next cancel poll), unheld */
}

/* ---- one builder ---- */
/* (b1) the per-level check producers for one build, lane-QD's code (ladder_hyb.h items 2 / 3b / 3):
 *   screen  = ladder_pixgpu (the GPU pixel screen, ladder_gpu MODE 3); a held CPU token is released while it waits [P1b];
 *   geo     = ladder_geocert THRESH, verdict-exact on the walk tier's thresholds { kBar[tier].tauPx x pxMesh[b] };
 *   confirm = ladder_pixcpu (qd raster + compare, exact); rigged = max(bind, lane M's 3 poses) from the build's skin slots,
 *             the RAW joint names and hyb_joint_pivots (the rule hyb-engine-bins wrote the reference jo files with).
 * The CPU contexts are made on first use and belong to ONE HybBuild (they keep views of its grid arrays). A producer that
 * cannot run answers false: no screen = every band ROUTED, geo FAIL, confirm REJECT (all safe: the mesh only stays finer). */
struct PoolHybCheck final : ladder::HybCheck {
    ladder_gpu::Service* pix = nullptr;
    int tier = 1;   /* the walk tier (hybWalkTier()): the geo THRESH set */
    ~PoolHybCheck() override { drop(); }
    bool screen(const ladder::HybBuild& hb, ladder_hyb::MeshRows& rows) override {
        bind(hb);
        std::shared_ptr<ladder_pixgpu::Screen> s = ladder_pixgpu::start(pix, hb.grid, rows.pxMesh);
        if (!s) return false;
        struct TokWait {   /* as mesh_ladder's GpuWaitScope: only a token this thread holds */
            bool on = t_tokJob != nullptr && t_tok > 0;
            TokWait() { if (on) tokWaitHook(true); }
            ~TokWait() { if (on) tokWaitHook(false); }
        } wait;
        return ladder_pixgpu::finish(*s, rows);
    }
    /* [ON1 A2] geo / geoAll / confirm poll the build's sticky cancel at entry: a false is a safe reject, and the cancelled build
     * is discarded at the next step boundary (the BUILD_CANCELLED / slackAbort polls), so a cancel never becomes a verdict.
     * The pixcpu / geocert Ctxs get the same predicate and poll it inside their loops (lane-QD c76ecde82). A cancelled Ctx
     * dies with this PoolHybCheck (one per build); decisions read only the sticky predicate, never cancelled() /
     * ctx_cancelled() (their Stats::cancels is a summary counter). */
    bool geo(const ladder::HybBuild& hb, int level, ladder_hyb::Geo* out) override {
        if (simplify_cancel_poll()) return false;
        bind(hb);
        if (!geoTried) { geoTried = true; geoC = makeGeo(hb, ladder_geocert::THRESH); }
        if (geoC == nullptr || !ladder_geocert::geo_hook(geoC, level, out)) return false;
        /* THRESH's epsFine is verdict-exact only: a skipped term is <= max(running max, Xmin), Xmin = the set's smallest
         * threshold (band 0 at the walk tier). assemble stores epsFine as epsRest (LEVEL_SHADOW reads it), so it gets the true
         * upper bound max(epsFine, Xmin): every verdict is unchanged (Xmin is band 0's own threshold, ladder_hyb's geoPass
         * expression) and an epsRest is never low (Envy ruling A 10-17; B = an exact shadow threshold in THRESH, after 6d). */
        const double xmin = ladder_hyb::kBar[tier].tauPx * hb.rows.pxMesh[0];
        if (out->epsFine < xmin) out->epsFine = xmin;
        return true;
    }
    /* the THRESH geo is exact only at the walk tier (geocert review 8227ef03): ladder_hyb refuses it at any other tier and
     * asks geoAll, an EXACT geo (qd certify's values, every tier). Never reached while a build reads its tier once. */
    uint8_t geoTiers() const override { return (uint8_t)(1u << tier); }
    bool geoAll(const ladder::HybBuild& hb, int level, ladder_hyb::Geo* out) override {
        if (simplify_cancel_poll()) return false;
        bind(hb);
        if (!geoAllTried) { geoAllTried = true; geoAllC = makeGeo(hb, ladder_geocert::EXACT); }
        return geoAllC != nullptr && ladder_geocert::geo_hook(geoAllC, level, out);
    }
    bool confirm(const ladder::HybBuild& hb, int band, int level, ladder_hyb::Pix* out) override {
        if (simplify_cancel_poll()) return false;
        bind(hb);
        if (!cpuTried) {
            cpuTried = true;
            const ladder_qdcheck::SkinIn* sk = nullptr;
            if (hb.skin && hb.src != nullptr) {
                ladder::hyb_joint_pivots(hb.src->invBind, jo);
                jn.clear();
                for (const std::string& s : hb.src->jointNames) jn.push_back(s.c_str());
                skin.jointIndex = hb.sj.data();
                skin.jointWeight = hb.sw.data();
                skin.jointName = jn.data();
                skin.nNames = (int)jn.size();
                skin.jointPivot = jo.data();
                skin.nPivots = (int)(jo.size() / 3);
                sk = &skin;
            }
            cpuC = ladder_pixcpu::create(hb.grid, hb.rows.pxMesh, sk, (size_t)96 << 20 /* = create()'s default cap */,
                                         &simplify_cancel_poll);
        }
        return cpuC != nullptr && ladder_pixcpu::confirm(cpuC, band, level, out);
    }
private:
    const ladder::HybBuild* for_ = nullptr;
    ladder_geocert::Ctx* geoC = nullptr;
    ladder_geocert::Ctx* geoAllC = nullptr;
    ladder_pixcpu::Ctx* cpuC = nullptr;
    bool geoTried = false, geoAllTried = false, cpuTried = false;
    std::vector<const char*> jn;
    std::vector<double> jo;
    ladder_qdcheck::SkinIn skin;
    ladder_geocert::Ctx* makeGeo(const ladder::HybBuild& hb, ladder_geocert::Mode mode) const {
        ladder_geocert::Thresholds th;   /* = MeshRows::pxMesh bitwise (geoPass's pxMesh); THRESH: the walk tier's set */
        for (int b = 0; b < ladder_hyb::kBands; ++b) th.pxMesh[b] = hb.rows.pxMesh[b];
        th.tierMask = geoTiers();
        ladder_geocert::Params gp;
        gp.rhoMesh = ladder_geocert::kFineRhoPx * hb.rows.pxMesh[0];   /* 0.25 px at the finest band (qd's rho rule) */
        gp.mode = mode;
        gp.cancel = &simplify_cancel_poll;   /* [ON1 A2] the build's sticky cancel, polled inside ctx_create + geo_hook */
        return ladder_geocert::ctx_create(hb.grid, th, gp);
    }
    void drop() {
        if (geoC) ladder_geocert::ctx_destroy(geoC);
        if (geoAllC) ladder_geocert::ctx_destroy(geoAllC);
        if (cpuC) ladder_pixcpu::destroy(cpuC);
        geoC = geoAllC = nullptr; cpuC = nullptr; geoTried = geoAllTried = cpuTried = false; for_ = nullptr;
    }
    void bind(const ladder::HybBuild& hb) { if (for_ != &hb) { drop(); for_ = &hb; } }
};

/* [N1, Envy ruling: F8 parity] the entry on disk under this job's key is an UNCONFIRMED PREVIEW (never CPU-confirmed): read from
 * the entry's own flags at job start (an earlier session's preview, a re-walk, a slack-aborted retry, a resumed spill), set when
 * this job publishes its preview, cleared once its FINAL replaced it. A refused final and an exception both remove only such an
 * entry; an other-tier FINAL (CPU-confirmed, merely walked at another tier) survives both (N2). */
thread_local bool t_unconfirmedPreview = false;
/* [N1] TEST ONLY (ladder_pool.h test_set_fault; never an env var): 1 = throw after the preview step, 2 = refuse the final. */
std::atomic<int> g_testFault{0};
/* [F2 B2] TEST ONLY (test_set_pixel_service): a harness's standalone service in place of the engine's (null = the engine's). */
std::atomic<ladder_gpu::Service*> g_testPix{nullptr};
ladder_gpu::Service* pixelService() {
    if (ladder_gpu::Service* t = g_testPix.load(std::memory_order_relaxed)) return t;
    return ladder_gpu::engine_pixel_service();
}

void buildOneImpl(const Job& job) {
    struct InBuild {   /* [LADDER-LOAD] front jobs only: a back-queue build is not this scene's L1 */
        bool on; explicit InBuild(bool f) : on(f) { if (on) g_inBuild.fetch_add(1); } ~InBuild() { if (on) g_inBuild.fetch_sub(1); }
    } inBuild(!job.back);
    const uint64_t key = keyOf(job.assetHash, job.len);
    t_unconfirmedPreview = false;
    {
        uint32_t hf = 0;   /* (b1) a PREVIEW / other-tier entry is not done: walk it */
        if (!job.verify && validEntry(key, job.assetHash, job.len, nullptr, nullptr, &hf)) {
            if (!hybStale(hf)) { ++c_alreadyCached; removeSpill(job); noteDone(key, true); return; }
            t_unconfirmedPreview = (hf & ladder::kHybPreview) != 0;   /* [N1] */
        }
    }
    std::vector<uint8_t> asset;
    if (!readSpill(job, asset)) { if (!job.verify) noteDone(key, false); return; }
    const MemSnap mem0 = memSnap();                              /* [M6g] */
    /* [P1b] the CPU part of this build holds a token (the IO above and the writes below do not) */
    t_tokKey = tokKeyFor(job);
    t_tokJob = &job;
    struct TokScope { ~TokScope() { tokRelease(); ladder::ladder_set_thread_wait_hook(nullptr); t_tokJob = nullptr; } } tokScope;
    if (!tokAcquire()) { if (!g_stop.load()) slackAbort(job); return; }   /* closed = shutdown: the spill resumes next session */
    if (pacerOn()) ladder::ladder_set_thread_wait_hook(&tokWaitHook);
    if (simplify_cancel_poll()) { slackAbort(job); return; }     /* [BUDGET] before the (unpolled) decode */
    CpuMesh m;
    if (!decode_asset_to_cpu(asset.data(), (unsigned)asset.size(), LOD_FIRST_AVAILABLE, -1, m)) {
        tokRelease(); ++c_decodeFail; removeSpill(job);
        if (!job.verify) { writeNeg(key, job.assetHash, job.len, kNegDecodeFail); noteDone(key, false); }   /* [NEG] */
        return;
    }
    const bool wasStatic = !m.isRigged;
    if (!admitClass(m)) { tokRelease(); ++c_classOff; removeSpill(job); if (!job.verify) noteDone(key, false); return; }   /* [STATIC] */
    if (simplify_cancel_poll()) { slackAbort(job); return; }     /* [BUDGET] after the decode */
    const auto t0 = std::chrono::steady_clock::now();
    ladder::Ladder L;
    ladder::BuildInfo bi;
    /* (b1) HYB3 B+ (Envy ruling 3dbaa9a2): the qd operator -> G24 -> the GPU screen -> plan (the walk tier's 4 bands) -> the
     * PREVIEW published at once (written as the entry, noteDone) -> the CPU walk on this thread under its CPU token -> the FINAL
     * replaces the entry (one atomic replace) -> noteDone. The attach is one-way: a mesh that took the preview keeps it this
     * session (final-deferred); a later attach, or the next session, reads the FINAL. No lock is held here (as for GI2). */
    ladder_gpu::Service* pixSvc = nullptr;
    try { pixSvc = pixelService(); } catch (const std::exception&) { pixSvc = nullptr; }   /* no screen: ROUTED */
    const int walkTier = hybWalkTier();   /* read once per build; a refusal's NEG records it [REVIEW 10-18 (1)] */
    ladder::HybBuild hb;
    hb.src = &m;
    int32_t st = ladder::ladder_hyb_prepare(m, params(), hb, &bi);
    uint64_t previewHash = 0, previewCert = 0, previewBytes = 0;   /* [FF F4] the preview's counted bytes, until the final replaces it */
    if (st == ladder::BUILD_OK) {
        hb.grid.key = hb.rows.key = key;
        PoolHybCheck chk;
        chk.pix = pixSvc;
        const int tier = walkTier;
        chk.tier = tier;
        const ladder_hyb::Margins mg = ladder_hyb::current_margins();
        ladder_hyb::BandPick plan[ladder_hyb::kBands];
        const auto tp = std::chrono::steady_clock::now();
        ladder::ladder_hyb_plan(hb, &chk, tier, mg, plan);
        c_hybPlanUs.fetch_add((uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - tp).count(),
                              std::memory_order_relaxed);
        if (simplify_cancel_poll()) { slackAbort(job); return; }   /* [BUDGET] step boundary */
        int8_t pick[ladder_hyb::kBands];
        bool coarser = false;
        for (int b = 0; b < ladder_hyb::kBands; ++b) { pick[b] = plan[b].preview; coarser = coarser || pick[b] >= 0; }
        if (!job.verify && !job.rewalk) {   /* verify compares the final; a re-walk's preview is already the entry */
            ladder::Ladder P;
            ladder::BuildInfo pbi;
            if (coarser && ladder::ladder_hyb_assemble(hb, params(), tier, pick, true, P, &pbi) == ladder::BUILD_OK && P.hdr.nLevels > 1) {
                const std::vector<uint8_t> pblob = ladder::ladder_pack(P);
                tokRelease();   /* [P1b] IO */
                if (writeEntry(key, job.assetHash, job.len, pblob, true)) {
                    t_unconfirmedPreview = true;   /* [N1] */
                    ++c_hybPreview; previewHash = P.hdr.ladderHash; previewCert = P.hdr.certHash;
                    previewBytes = pblob.size() + sizeof(FileHeader);
                    noteInstalled(previewBytes);   /* [FF F4] counted at write time: a preview whose final never lands stays counted */
                    noteDone(key, true);
                }
                if (!tokAcquire()) { if (!g_stop.load()) slackAbort(job); return; }   /* the walk is CPU work again */
            } else ++c_hybPreviewSkip;
        }
        if (g_testFault.load(std::memory_order_relaxed) == 1) throw std::runtime_error("test fault: after the preview step");   /* [N1] */
        const auto tw = std::chrono::steady_clock::now();
        ladder::ladder_hyb_walk(hb, &chk, tier, mg, plan, true);
        c_hybWalkUs.fetch_add((uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - tw).count(),
                              std::memory_order_relaxed);
        if (simplify_cancel_poll()) { slackAbort(job); return; }   /* [BUDGET] step boundary */
        for (int b = 0; b < ladder_hyb::kBands; ++b) pick[b] = plan[b].done ? plan[b].final_ : (int8_t)-1;
        st = ladder::ladder_hyb_assemble(hb, params(), tier, pick, false, L, &bi);
        if (st == ladder::BUILD_OK && g_testFault.load(std::memory_order_relaxed) == 2) st = ladder::BUILD_TOPOLOGY;   /* [N1] */
        c_hybClamped.fetch_add(bi.hybClamped, std::memory_order_relaxed);
        c_hybNoGeo.fetch_add(bi.hybNoGeo, std::memory_order_relaxed);
        c_hybDegenerate.fetch_add(bi.hybDegenerate, std::memory_order_relaxed);
    }
    const uint64_t us = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(
                            std::chrono::steady_clock::now() - t0).count();
    c_buildUs.fetch_add(us, std::memory_order_relaxed);
    uint64_t mx = c_buildUsMax.load(std::memory_order_relaxed);
    while (us > mx && !c_buildUsMax.compare_exchange_weak(mx, us, std::memory_order_relaxed)) {}
    if (us > 2000000ull) ++c_overDeadline;   /* the 2 s per-mesh deadline: counted, not enforced (one operator call) */
    if (st == ladder::BUILD_CANCELLED || t_slackCancelled) { slackAbort(job); return; }   /* [BUDGET] yielded: retry later */
    if (st != ladder::BUILD_OK) {
        tokRelease(); ++c_refused[(st >= 0 && st < 8) ? st : 7]; removeSpill(job);
        if (!job.verify) {
            if (t_unconfirmedPreview) dropPreview(key);   /* [FF F8] the unconfirmed preview goes; the NEG decides from now on.
                                                            * [N1/N2] an other-tier FINAL is CPU-confirmed: it stays */
            writeNeg(key, job.assetHash, job.len, (uint32_t)st, walkTier); noteDone(key, false);   /* [NEG] + the refused tier */
        }
        return;
    }
    /* [SELECTOR] the visible-pixel cost curves (format 2) the per-frame budget selector reads; a ladder without them is
     * never drawn coarser than HIGH, so they are part of the build, not an optional extra. */
    if (L.hdr.nLevels > 1 && curvesEnabled()) {
        ladder::CurveInfo ci;
        const bool curvedOk = ladder::ladder_cost_curve(L, ladder::CurveParams{}, &ci, &m);
        if (t_slackCancelled) { slackAbort(job); return; }   /* [BUDGET] a cancelled curve pass never writes a curve-less entry */
        if (curvedOk) ++c_curved; else ++c_curveFail;
    }
    if (job.verify) {   /* warm == cold: this build must reproduce the cached ladder exactly */
        tokRelease();   /* [P1b] the rest is a file read + a compare */
        uint64_t fileHash = 0;
        const bool blobOk = readBlobOk(key, &fileHash);
        if (!blobOk) ++c_verifyBlobBad;
        const bool same = blobOk && fileHash == job.expectHash && L.hdr.ladderHash == job.expectHash;
        if (same) ++c_verifyOk; else ++c_verifyMismatch;
        if (!same || c_verifyOk.load() <= 8) {
            std::fprintf(stdout, "[LADDER-VERIFY] key=%016llx cached=%016llx file=%016llx rebuilt=%016llx blobOk=%d %s\n",
                         (unsigned long long)key, (unsigned long long)job.expectHash, (unsigned long long)fileHash,
                         (unsigned long long)L.hdr.ladderHash, blobOk ? 1 : 0, same ? "SAME" : "MISMATCH");
            std::fflush(stdout);
        }
        removeSpill(job);
        return;
    }
    if (simplify_cancel_poll()) { slackAbort(job); return; }     /* [BUDGET] before the pack + write (the rebuild is the cost) */
    const std::vector<uint8_t> blob = ladder::ladder_pack(L);
    tokRelease();   /* [P1b] the write, the spill delete and the prints below are IO */
    const uint64_t n = ++c_built;
    if (wasStatic) c_staticBuilt.fetch_add(1, std::memory_order_relaxed);   /* [STATIC] */
    c_levelsSum.fetch_add(L.hdr.nLevels, std::memory_order_relaxed);
    c_srcVertsBuilt.fetch_add(L.hdr.srcVerts, std::memory_order_relaxed);
    c_ladderVertsBuilt.fetch_add(L.hdr.ladderVerts, std::memory_order_relaxed);
    if (writeEntry(key, job.assetHash, job.len, blob, true)) {   /* (b1) the FINAL replaces a preview atomically */
        t_unconfirmedPreview = false;   /* [N1] */
        ++c_written; c_writtenBytes.fetch_add(blob.size() + sizeof(FileHeader), std::memory_order_relaxed);
        if (previewBytes) noteUncounted(previewBytes);     /* [FF F4] the final replaced this build's counted preview */
        noteInstalled(blob.size() + sizeof(FileHeader));   /* [N5] the mid-session cap */
        ++c_hybFinal;
        if (previewHash && previewHash != L.hdr.ladderHash) ++c_hybFinalDiffer;
        else if (previewHash && previewCert != L.hdr.certHash) ++c_hybFinalCertOnly;   /* same levels, other bands: kept as the preview this session */
        removeSpill(job);                      /* the spill lives until its ladder is on disk */
        noteDone(key, true);                   /* [M10] after the write: the hot attach reads it back from the cache */
    } else {
        ++c_writeFail; ++c_hybFinalFail;
        if (t_diskRefused && parkOn(job)) {    /* [PARK] keep the spill; rebuilt from it when space returns */
            if (!parkJob(job)) { removeSpill(job); reofferLater(job); noteDone(key, false); }
        } else {
            if (t_diskRefused) removeSpill(job);   /* [fix #2 B1] the disk is low: free it; a later session re-offers the asset */
            noteDone(key, false);
        }
    }
    /* One line per build, unthrottled: the warm==cold ladderHash gate joins these against [LADDER-HIT]. */
    std::fprintf(stdout, "[LADDER-BUILT] n=%llu key=%016llx ladderHash=%016llx srcV=%u weldV=%u levels=%u steps=%u ms=%.1f static=%d\n",
                 (unsigned long long)n, (unsigned long long)key, (unsigned long long)L.hdr.ladderHash,
                 (unsigned)L.hdr.srcVerts, (unsigned)L.hdr.ladderVerts, (unsigned)L.hdr.nLevels,
                 (unsigned)L.hdr.nSteps, (double)us / 1000.0, wasStatic ? 1 : 0);
    const MemSnap mem1 = memSnap();                              /* [M6g] */
    std::fprintf(stdout, "[LADDER-MEM] n=%llu key=%016llx srcV=%u ms=%.1f availMB=%u->%u commitMB=%.0f->%.0f peakCommitMB=%.0f->%.0f"
                         " pageFaults=+%u active=%d\n",
                 (unsigned long long)n, (unsigned long long)key, (unsigned)L.hdr.srcVerts, (double)us / 1000.0,
                 mem0.availMB, mem1.availMB, mem0.commitMB, mem1.commitMB, mem0.peakCommitMB, mem1.peakCommitMB,
                 mem1.pageFaults - mem0.pageFaults, activeNow());
    std::fflush(stdout);
}
/* review #2: the builders are detached threads, so an exception escaping a build is std::terminate (the viewer exits). The
 * GPU path's own exceptions already take the CPU fallback inside ladder_build; anything else (host OOM in the decode, the CPU
 * build, the pack or the write) ends THIS job as failed: the mesh stays un-laddered (HIGH), logged once, counted buildExc.
 * [N1, Envy ruling: F8 parity] an unconfirmed preview of the key (t_unconfirmedPreview) is removed as after a refused final, but
 * NO negative entry is written (an exception is not a verdict on the asset: a later session re-offers it). One [LADDER-FAIL]
 * line per failed job; the dropped count is in the [LADDER-HYB] summary (excPreviewDropped). */
void buildOne(const Job& job) {
    try {
        buildOneImpl(job);
    } catch (const std::exception& e) {
        const uint64_t n = ++c_buildExc;
        const uint64_t key = keyOf(job.assetHash, job.len);
        if (n == 1) {
            std::fprintf(stdout, "[LADDER-BUILD] EXCEPTION n=1 key=%016llx what=%s (job failed: the mesh stays HIGH; later ones counted buildExc)\n",
                         (unsigned long long)key, e.what());
            std::fflush(stdout);
        }
        bool dropped = false;
        try {
            removeSpill(job);
            if (!job.verify) {
                if (t_unconfirmedPreview) dropped = dropPreview(key);
                noteDone(key, false);
            }
        } catch (...) {}
        if (dropped) c_buildExcPreviewDropped.fetch_add(1, std::memory_order_relaxed);
        std::fprintf(stdout, "[LADDER-FAIL] n=%llu key=%016llx kind=%s bytes=%u tier=%d previewDropped=%d what=%s\n",
                     (unsigned long long)n, (unsigned long long)key, typeid(e).name(), (unsigned)job.len, hybWalkTier(),
                     dropped ? 1 : 0, e.what());
        std::fflush(stdout);
    }
    t_unconfirmedPreview = false;
}

/* SLACK GATE (R1 memo s12-14, three measurements on BoxName: even ONE idle-priority build thread costs 2.6-4.6 ms of
 * totalMs p50 in a CPU-bound foreground session). Builders run ONLY while this process does not own the foreground
 * window, or it is minimized: the player alt-tabbed, or the viewer sits behind another window. Everything else in the
 * pool (lookups, spills of misses, the persisted queue) keeps running, so the next slack or the next session resumes
 * the queue. OPENGIRL_LADDER_FG_BUILD=1 lifts the gate (tests only). */
std::atomic<uint64_t> c_gateClosedWaits{0};
std::atomic<int>      g_pressureTier{0};      /* [M7] set by the renderer's atlas-pressure policy */
std::atomic<uint64_t> c_pressureBuilds{0};    /* [M7] builds done in the foreground because of pressure */
std::atomic<uint64_t> c_slackBuilds{0};       /* [BUDGET] builds taken through the slack gate (own window minimized / hidden) */
/* [BUDGET lane M 10-06] this process's main top-level window: visible first, then the largest; cached, re-found if it dies. */
HWND ownWindow() {
    static std::atomic<HWND> s_own{nullptr};
    HWND h = s_own.load(std::memory_order_relaxed);
    if (h && IsWindow(h)) return h;
    struct Ctx { DWORD pid; HWND best; int bestVis; LONG bestArea; } ctx{GetCurrentProcessId(), nullptr, -1, -1};
    EnumWindows([](HWND w, LPARAM lp) -> BOOL {
        Ctx& c = *reinterpret_cast<Ctx*>(lp);
        DWORD pid = 0; GetWindowThreadProcessId(w, &pid);
        if (pid != c.pid || GetWindow(w, GW_OWNER) != nullptr) return TRUE;
        RECT r{}; GetWindowRect(w, &r);
        const LONG area = (r.right - r.left) * (r.bottom - r.top);
        const int vis = IsWindowVisible(w) ? 1 : 0;
        if (vis > c.bestVis || (vis == c.bestVis && area > c.bestArea)) { c.bestVis = vis; c.bestArea = area; c.best = w; }
        return TRUE;
    }, reinterpret_cast<LPARAM>(&ctx));
    if (ctx.best && ctx.bestVis == 1) s_own.store(ctx.best, std::memory_order_relaxed);   /* cache only a visible main window */
    return ctx.best;
}
/* [M7 duty, lane M 10-05] restack gate P priced the back-to-back pressure builder at +9.9 ms mean / +31.6 ms p99 totalMs on
 * BoxName (rsQ1 vs rsQ0, 907 builds in 300 s): idle priority keeps it off a busy CORE, not off the memory bus and caches the
 * memory-bound frame lanes share. Each pressure build of wall time d is followed by a rest of d * (100 - duty) / duty, so the
 * builder occupies at most `duty` % of one core's wall time (default 25; OPENGIRL_LADDER_PRESSURE_DUTY=1..100, 100 = the old
 * back-to-back behaviour). Relief arrives proportionally slower; the rest is cut short by shutdown or by the pressure ending. */
std::atomic<uint64_t> c_pressureRestMs{0};
int pressureDutyPct() {
    static const int p = [] { const char* e = og_getenv("OPENGIRL_LADDER_PRESSURE_DUTY"); const int v = (e && e[0]) ? std::atoi(e) : 25; return std::max(1, std::min(100, v)); }();
    return p;
}
bool pressureBuildOpen(int idx) {               /* [M7] builder 0 only, while the atlas is under pressure */
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_PRESSURE_BUILD"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on && idx == 0 && g_pressureTier.load(std::memory_order_relaxed) >= 2;   /* [M6 fix] top tier only (M6 gate CPU price) */
}
/* [AFTERLOAD lane-OP 2026-10-14] BUILD AFTER THE LOAD, NEVER INSIDE IT (owner order 10-14 06:26: a working decimator in the
 * Saturday kit, load negligible; Envy [6f2742] ruling 10-14, memory/_SATURDAY_DECIMATOR_PLAN_2026-10-17.md). Default ON;
 * OPENGIRL_LADDER_AFTERLOAD=0 opts out (= the [LOAD] gate below: every builder inside the window, which is also the NEG arm
 * of the witness). While the load window is open NO build of any kind STARTS (load, slack, pressure, visible), so the load's
 * CPU is the load's; the GPU builder has no work either (its jobs come from these builds). After the window closes,
 * builder 0 builds back to back at IDLE priority (visDutyPct 100: one thread, paced by the OS scheduler, which runs it only
 * on a core nothing else wants). The window's close rule changes with it (loadWindowStep): the static term plus two
 * consecutive tight-0 avatar censuses, cap 120 s. Builds already in flight at an open (a TP) finish; they are counted.
 * DUTY after the close: 25 % of one core by default (visDutyPct), NOT back to back -- IDLE priority keeps a builder off a busy
 * core but not off the memory bus: M7 priced one back-to-back IDLE builder at +9.9 ms mean / +31.6 ms p99 totalMs on BoxName
 * (see [M7 duty] above), and 25 % is that ruling's duty. OPENGIRL_LADDER_VIS_DUTY=1..100 overrides (100 = back to back).
 * FREE (pool threads: POD flags); the window itself stays PIN_RENDER (loadWindowStep). */
bool afterLoadOn() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_AFTERLOAD"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
bool holdInWindow() { return afterLoadOn() && g_loadWin.load(std::memory_order_relaxed); }
std::atomic<uint64_t> c_holdWaits{0};                                   /* pool waits on an open window (afterLoad) */
std::atomic<uint64_t> c_buildStarts{0}, c_buildStartsInWin{0};          /* every build start / those with the window open */
std::atomic<uint64_t> c_buildEndsInWin{0};                              /* builds that ENDED with the window open */
std::atomic<uint64_t> c_swaps{0}, c_swapsInWin{0};                      /* static selector: swaps TO a lane (note_swap) */
std::atomic<uint64_t> c_refines{0}, c_refinesInWin{0};                  /* static selector: lane -> HIGH (a finer draw) */
std::atomic<uint64_t> c_openMsSum{0};                                   /* total ms the window has been open (closed windows) */
std::atomic<uint64_t> g_censusSeq{0};                                   /* avatar censuses seen (note_avatar_census) */
std::atomic<uint64_t> g_gateHolds{0};                                   /* [AFTERLOAD fix 1] censuses whose PRESSURE LOADGATE held */
std::atomic<uint32_t> g_censusStreak{0}, g_censusV2{UINT32_MAX};        /* consecutive tight-0 censuses; the last v2 count */
/* [MB1 D1] PACED VISIBLE BUILDER (lane M, Envy [f40cf0] GO 2026-10-09; default ON, OPENGIRL_LADDER_VIS_DUTY=0 opts out).
 * The slack gate (below) builds only while our window is minimized / hidden, so a cold visit played visibly built 0 ladders
 * (BoxName s3: queued 731, built 0). Builder 0 now also builds while visible, at IDLE priority, resting so it holds <= duty % of
 * one core's wall time (the M7 rest, 60 s cap). Default 10, 1..100. Slack and pressure take precedence and are unchanged.
 * [AFTERLOAD] with the after-load builder ON the default is 25 (it no longer builds during a load; see [AFTERLOAD]). */
std::atomic<uint64_t> c_visBuilds{0};
std::atomic<uint64_t> c_visMsSum{0};
std::atomic<uint64_t> c_visRestMs{0};
std::atomic<int>      g_visInFlight{0};
std::atomic<int>      g_visSticky{0};   /* a D1 build ran since the last render-thread tick (read + cleared in visFrame) */
int visDutyPct() {
    static const int p = [] { const char* e = og_getenv("OPENGIRL_LADDER_VIS_DUTY"); const int v = (e && e[0]) ? std::atoi(e) : (afterLoadOn() ? 25 : 10); return std::max(0, std::min(100, v)); }();
    return p;
}
bool visBuildOpen(int idx) { return idx == 0 && visDutyPct() > 0; }
/* [M6g] POOL CAP (Envy 17:1x; default ON, OPENGIRL_LADDER_POOL_CAP=0 opts out). mC1 at a forced 512 MB atlas on BoxName
 * (6 cores / 12 threads, 20 GB shared with its iGPU): the off-foreground pool scaled to 10 builders and the viewer
 * crawled to one frame per 24 s; with 2 builders (mZ2) it did not crawl. On a box with <= 12 logical cores, and on ANY
 * box while the atlas sits at pressure tier >= 2 (the session is already short of memory), ONE builder takes jobs:
 * the same ladders, built more slowly. */
std::atomic<uint64_t> c_capHolds{0};   /* governor ticks where the cap held the pool below the scaled count */
/* [M6j] MEMORY GATE (Envy 20:2x; default ON, OPENGIRL_LADDER_MEM_GATE_MB=0 opts out, default 2048). A low-RAM machine
 * must not start a ladder build that can commit ~100-140 MB more: no build STARTS while system available RAM is under the
 * threshold (BoxName M10 hC1: 0.4-2.4 GB available, 60 s paging stalls). Running builds finish; the gate re-checks each second. */
std::atomic<uint64_t> c_memGateWaits{0};
int memGateMB() {
    static const int mb = [] { const char* e = og_getenv("OPENGIRL_LADDER_MEM_GATE_MB"); return (e && e[0]) ? std::max(0, std::atoi(e)) : 2048; }();
    return mb;
}
bool memLow() {
    const int mb = memGateMB();
    if (mb <= 0) return false;
    MEMORYSTATUSEX ms; ms.dwLength = sizeof(ms);
    return GlobalMemoryStatusEx(&ms) && (ms.ullAvailPhys >> 20) < (DWORDLONG)mb;
}
int poolCap() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_POOL_CAP"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    if (!on) return 64;
    static const bool smallBox = std::max(1, (int)std::thread::hardware_concurrency()) <= 12;
    return (smallBox || g_pressureTier.load(std::memory_order_relaxed) >= 2) ? 1 : 64;
}
/* [LOAD lane-LB 2026-10-10] THE LOAD GATE (Envy [da13c8] step-2 GO 17:4x; default ON, OPENGIRL_LADDER_LOAD=0 opts out).
 * The owner's bar (10-09): a busy place fully laddered INSIDE its normal load. Inside the LOAD-WINDOW (startup, a TP, a
 * crossing's new content; closed at L1 or 60 s) every builder takes FRONT jobs back to back - no duty rest, no <= 12-core
 * cap, longest first - at its base priority (LOWEST / IDLE: the load's own threads always win a core). The atlas-pressure
 * cap and the memory gate still bind; BACK jobs wait for the window to close. Outside the window today's policy is
 * unchanged. OPENGIRL_LADDER_LOAD_THREADS=<n> (1..64, default the pool's max) caps the builders the window admits.
 * FREE (pool threads: POD in, files out); the window itself is PIN_RENDER (loadWindowStep). */
bool loadGateOn() {   /* [AFTERLOAD] OFF while the after-load builder is ON: the window then HOLDS builds (holdInWindow) */
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_LOAD"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on && !afterLoadOn();
}
int loadThreads() {
    static const int n = envInt("OPENGIRL_LADDER_LOAD_THREADS", 64, 1, 64);
    return std::min(n, g_max);   /* g_max is set at pool start: never cached here */
}
bool inLoad() { return loadGateOn() && g_loadWin.load(std::memory_order_relaxed); }
int activeNow() {
    if (inLoad()) return std::min(loadThreads(), g_pressureTier.load(std::memory_order_relaxed) >= 2 ? 1 : 64);
    return std::min(g_active.load(), poolCap());
}
bool hasWork() { return !g_q.empty() || (!inLoad() && !g_qBack.empty()); }   /* g_mu held */
/* [FARFIRST lane M 10-12] FAR-FIRST BUILD ORDER (Envy [7866f1] 10-12, owner 10-11 17:06: far-first ORDER in). ORDER ONLY:
 * the same jobs, ladders and uploads; HIGH shows until a ladder lands, exactly as before. A job whose reported v (g_farV,
 * from the static selector) is >= kFarD0[t] (an instance beyond the predicted full-detail band) is taken before every job that is
 * not (FRONT queue, inside the load window and outside it). Within the far class: [T3-S lane M 10-12] the cheapest first (SPT
 * on srcT, ties FIFO) in the window, FIFO outside it (a paced builder must not starve a heavy far mesh behind a trickle of cheap
 * ones): the far set's count percentiles (t_O50 / t_O90) are what the screen waits on, and
 * LPT (V1) held ~90 % of the cheap far keys behind the heaviest meshes (C1 desk memo 1DDAE4AF (3): t_O50 = 63 s in both ON
 * legs; the cheapest 90 % of O = 37 build-s). Within the near class: the largest reported v first (the meshes nearest to
 * crossing the band), then the old rule; a job with no report has v = -1, so with no reports at all the order is exactly
 * the old one. Why: a near mesh draws
 * HIGH at its distance whatever its ladder, so its build changes nothing on screen; a far mesh's build is what the frame
 * uses. The class cut kFarD0[t] = the median certified first-lane distance (scale-normalised) over the FF-census leg's built
 * in-load keys: 120.13 at MEDIUM, 18.46 at AGGRESSIVE (lanes/lane-M_FFCENSUS_PREREG_2026-10-11.md RAW; ff1 replay F0D5B236);
 * FAITHFUL has no static lanes (no reports). Deep-queue replay of that leg (ff1_deepq2 C202A7DA, policy V1): t_O50 / t_O90
 * 0.58 / 0.78 x LPT's, makespan 0.999 x. Default ON; OPENGIRL_LADDER_FARFIRST=0 opts out. FREE (pool threads, g_mu). */
bool farFirstOn() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_FARFIRST"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
float farD0() {
    static constexpr float kFarD0[3] = {std::numeric_limits<float>::infinity(), 120.13f, 18.46f};
    return kFarD0[std::min(2, std::max(0, ladder_pool::user_tier()))];
}
/* g_mu held, hasWork() true. In the load: the longest FRONT job (LPT: the load's makespan); else FIFO, front then back.
 * [FARFIRST] on the FRONT queue: far class first (cheapest first), then the near class by reported v (above). */
/* [RANK SATDEC fix #2] (Envy [85de21] ruling 10-14 07:10, ACCEPTED): with the after-load builder ON, the FRONT queue is taken
 * in order of estimated frame SAVING per unit of build COST = (visible instances x tris removable at their legal level) /
 * srcT. Estimate (pre-build: the real levels need the ladder): the level legal at an instance's v keeps about d0 / v of the
 * triangles (QEM error grows ~ 1 / triangle count, the legal error ~ v), so an instance removes srcT x max(0, 1 - d0 / v)
 * (demand_weight), and the build costs ~ srcT + a fixed per-build part (kRankFixedTris). So score = W x srcT / (srcT +
 * kRankFixedTris), W = the sum of demand_weight over the key's instances (note_far) or lane M's rigged figure (note_demand).
 * Far keys (v > d0) rank first because only they have W > 0; ties (W = 0: the near class) -> the largest v, then FIFO.
 * OPENGIRL_LADDER_AFTERLOAD=0 (the NEG arm) and OPENGIRL_LADDER_FARFIRST=0 keep the old order. 25 % duty: cold TestVenue scenery
 * ~333 CPU-s = ~22 min, so the order decides what the owner's ~10 min check sees. */
constexpr float kRankFixedTris = 1000.0f;
Job takeJob() {
    const bool front = !g_q.empty();
    std::deque<Job>& q = front ? g_q : g_qBack;
    if (front && afterLoadOn() && farFirstOn() && !(g_farV.empty() && g_farW.empty())) {
        auto prep = [&](Job& j) { if (!j.key) j.key = keyOf(j.assetHash, j.len); };
        auto scoreOf = [&](const Job& j) {
            const auto it = g_farW.find(j.key);
            const float w = it == g_farW.end() ? 0.0f : it->second;
            return w > 0.0f ? w * (float)j.srcT / ((float)j.srcT + kRankFixedTris) : 0.0f;
        };
        auto vOfR = [&](const Job& j) { const auto it = g_farV.find(j.key); return it == g_farV.end() ? -1.0f : it->second; };
        size_t best = 0;
        prep(q[0]);
        float bs = scoreOf(q[0]), bv = vOfR(q[0]);
        for (size_t i = 1; i < q.size(); ++i) {
            prep(q[i]);
            const float si = scoreOf(q[i]);
            if (si < bs) continue;
            const float vi = vOfR(q[i]);
            if (si > bs || vi > bv) { best = i; bs = si; bv = vi; }
        }
        if (bs > 0.0f) c_rankTaken.fetch_add(1, std::memory_order_relaxed);
        (bv >= farD0() ? c_farTaken : c_nearTaken).fetch_add(1, std::memory_order_relaxed);
        Job j = q[best];
        q.erase(q.begin() + (std::ptrdiff_t)best);
        return j;
    }
    const bool ff = front && farFirstOn() && !g_farV.empty();
    const bool lpt = inLoad();
    const float d0 = ff ? farD0() : 0.0f;
    auto vOf = [&](Job& j) {
        if (!j.key) j.key = keyOf(j.assetHash, j.len);
        const auto it = g_farV.find(j.key);
        return it == g_farV.end() ? -1.0f : it->second;
    };
    size_t best = 0;
    float bestV = ff ? vOf(q[0]) : -1.0f;
    if (lpt || ff)
        for (size_t i = 1; i < q.size(); ++i) {
            const float vi = ff ? vOf(q[i]) : -1.0f;
            const bool fi = vi >= d0, fb = bestV >= d0;
            bool better;
            if (fi != fb) better = fi;                                   /* class first */
            else if (fi) better = lpt && q[i].srcT < q[best].srcT;       /* [T3-S] far class: cheapest first in the window, FIFO outside */
            else if (vi != bestV) better = vi > bestV;                   /* near class: largest v first */
            else better = lpt && q[i].srcT > q[best].srcT;               /* then LPT in the window, FIFO outside */
            if (better) { best = i; bestV = vi; }
        }
    (ff && bestV >= d0 ? c_farTaken : c_nearTaken).fetch_add(1, std::memory_order_relaxed);
    Job j = q[best];
    q.erase(q.begin() + (std::ptrdiff_t)best);
    return j;
}
bool slackOpen() {
    static const bool fgBuild = [] { const char* e = og_getenv("OPENGIRL_LADDER_FG_BUILD"); return e && e[0] == '1'; }();
    if (fgBuild) return true;
    /* [M6g] OPENGIRL_LADDER_FG_ASSUME=1 (test legs only, disclosed): behave as if the viewer owns the foreground - the
     * player at the screen - because a leg launcher does not reliably hold it (BoxName N built 308 ladders via slack). */
    static const bool fgAssume = [] { const char* e = og_getenv("OPENGIRL_LADDER_FG_ASSUME"); return e && e[0] == '1'; }();
    if (fgAssume) return false;
    /* [BUDGET lane M 10-06] VISIBLE = no slack, focused or not. The DORMANT BoxName block measured the old rule (build whenever
     * another app has the foreground): with the viewer visible but unfocused the builders ran the whole leg (913 builds,
     * msSum 292 s in 300 s, 366 MB written, ~20k page faults per build) and the frame went CPU-bound (procCpu +8.7 pts,
     * gpuBusy 92 -> 82 %, worker / palette / feed +3.6 / +3.6 / +9.5 ms, totalMs +7). A viewer the player can see is a
     * viewer whose frames count. Slack = our top-level window is minimized or hidden (the player cannot see a frame).
     * The pressure builder (tier >= 2, 25 % duty, below) is unchanged. */
    const HWND own = ownWindow();
    if (!own) return false;                          /* no window found yet: treat as visible */
    return IsIconic(own) != 0 || IsWindowVisible(own) == 0;
}

void builderThread(int idx) {
    const int basePrio = idx < g_base ? THREAD_PRIORITY_LOWEST : THREAD_PRIORITY_IDLE;
    SetThreadPriority(GetCurrentThread(), basePrio);
    simplify_set_cancel(&buildCancelPred);   /* [fix #2 B5] thread_local hook: shutdown cancels any build */
    for (;;) {
        Job job;
        bool pressureBuild = false;
        bool slackBuild = false;   /* [BUDGET] */
        bool visBuild = false;     /* [MB1 D1] */
        bool loadBuild = false;    /* [LOAD] */
        {
            std::unique_lock<std::mutex> lk(g_mu);
            for (;;) {
                g_cv.wait_for(lk, std::chrono::seconds(1),
                              [idx] { return g_stop.load() || (hasWork() && idx < activeNow()); });
                if (g_stop.load()) break;
                if (!hasWork() || idx >= activeNow()) continue;   /* [M6g] the pool cap binds at once, not at the next governor tick */
                if (memLow()) {                         /* [M6j] the memory gate: sleep with the lock released */
                    ++c_memGateWaits;
                    lk.unlock();
                    std::this_thread::sleep_for(std::chrono::milliseconds(1000));
                    lk.lock();
                    continue;
                }
                if (holdInWindow()) {                   /* [AFTERLOAD] the load window is open: no build of any kind starts */
                    ++c_holdWaits;
                    g_cv.wait_for(lk, std::chrono::milliseconds(1000), [] { return g_stop.load() || !g_loadWin.load(); });
                    continue;
                }
                if (slackOpen()) { ++c_slackBuilds; slackBuild = true; break; }
                if (inLoad() && !g_q.empty()) { loadBuild = true; break; }       /* [LOAD] in the window: unpaced, every builder */
                if (pressureBuildOpen(idx)) { pressureBuild = true; break; }   /* [M7] foreground, idle priority */
                if (visBuildOpen(idx)) { visBuild = true; break; }               /* [MB1 D1] visible, idle priority, duty-capped */
                ++c_gateClosedWaits;
                /* gate closed with work queued: wait with the lock released. (A predicate on the QUEUE here returns at once --
                 * the queue is non-empty -- and spun holding g_mu, starving on_create on the decode workers and the
                 * render thread's tick: the dcP1 hang at frame 600.) [LOAD] the predicate is the window edge only, so a
                 * load window opening wakes the pool at once (loadWindowStep notifies) and nothing can spin. */
                g_cv.wait_for(lk, std::chrono::milliseconds(1000), [] { return g_stop.load() || inLoad(); });
            }
            if (g_stop.load()) break;
            job = takeJob();
            c_buildStarts.fetch_add(1, std::memory_order_relaxed);                     /* [AFTERLOAD] witness */
            if (g_loadWin.load(std::memory_order_relaxed)) c_buildStartsInWin.fetch_add(1, std::memory_order_relaxed);
        }
        if (pressureBuild) {   /* [M7] one build at IDLE priority (Windows runs it only on a core nothing else wants) */
            SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_IDLE);
            const auto b0 = std::chrono::steady_clock::now();
            buildOne(job);
            const uint64_t buildMs = (uint64_t)std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - b0).count();
            SetThreadPriority(GetCurrentThread(), basePrio);
            c_pressureBuilds.fetch_add(1, std::memory_order_relaxed);
            const int duty = pressureDutyPct();   /* [M7 duty] rest so the builder holds <= duty % of one core's wall time */
            if (duty < 100 && buildMs > 0) {
                const uint64_t restMs = std::min<uint64_t>(buildMs * (uint64_t)(100 - duty) / (uint64_t)duty, 60000);
                c_pressureRestMs.fetch_add(restMs, std::memory_order_relaxed);
                std::unique_lock<std::mutex> lk(g_mu);
                g_cv.wait_for(lk, std::chrono::milliseconds(restMs),
                              [] { return g_stop.load() || g_pressureTier.load(std::memory_order_relaxed) < 2; });
            }
        } else if (slackBuild) {   /* [BUDGET] cancellable: yields the moment the window is visible again */
            g_slackInFlight.fetch_add(1, std::memory_order_relaxed);
            t_slackCancelled = false;
            t_slackBuild = true;    /* [fix #2 B5] buildCancelPred adds the slack test */
            buildOne(job);
            t_slackBuild = false;
            t_slackCancelled = false;
            g_slackInFlight.fetch_sub(1, std::memory_order_relaxed);
        } else if (visBuild) {   /* [MB1 D1] one build at IDLE priority, then rest to hold <= duty % */
            SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_IDLE);
            g_visSticky.store(1, std::memory_order_relaxed);
            g_visInFlight.store(1, std::memory_order_relaxed);
            const auto b0 = std::chrono::steady_clock::now();
            buildOne(job);
            const uint64_t buildMs = (uint64_t)std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - b0).count();
            g_visInFlight.store(0, std::memory_order_relaxed);
            SetThreadPriority(GetCurrentThread(), basePrio);
            c_visBuilds.fetch_add(1, std::memory_order_relaxed);
            c_visMsSum.fetch_add(buildMs, std::memory_order_relaxed);
            const int duty = visDutyPct();
            if (duty < 100) {
                uint64_t restMs = std::min<uint64_t>(std::max<uint64_t>(buildMs, 1) * (uint64_t)(100 - duty) / (uint64_t)duty, 60000);
                c_visRestMs.fetch_add(restMs, std::memory_order_relaxed);
                std::unique_lock<std::mutex> lk(g_mu);
                while (restMs > 0 && !g_stop.load() && !slackOpen() && !pressureBuildOpen(idx) && !inLoad()) {   /* 1 s slices: slack / pressure / load take over */
                    const uint64_t s = std::min<uint64_t>(restMs, 1000);
                    g_cv.wait_for(lk, std::chrono::milliseconds(s), [] { return g_stop.load() || inLoad(); });
                    restMs -= s;
                }
            }
        } else {
            if (loadBuild) c_loadBuilds.fetch_add(1, std::memory_order_relaxed);   /* [LOAD] */
            buildOne(job);
        }
        if (g_loadWin.load(std::memory_order_relaxed)) c_buildEndsInWin.fetch_add(1, std::memory_order_relaxed);   /* [AFTERLOAD] */
    }
    threadExit();
}

/* ---- the idle governor ---- */
uint64_t ft64(const FILETIME& f) { return ((uint64_t)f.dwHighDateTime << 32) | f.dwLowDateTime; }
void governorThread() {
    const int hw = std::max(1, (int)std::thread::hardware_concurrency());
    FILETIME i0, k0, u0;
    GetSystemTimes(&i0, &k0, &u0);
    while (!g_stop.load()) {
        {
            std::unique_lock<std::mutex> lk(g_mu);
            g_cv.wait_for(lk, std::chrono::seconds(1), [] { return g_stop.load(); });
            if (g_stop.load()) break;
        }
        FILETIME i1, k1, u1;
        if (!GetSystemTimes(&i1, &k1, &u1)) continue;
        const uint64_t di = ft64(i1) - ft64(i0), dt = (ft64(k1) - ft64(k0)) + (ft64(u1) - ft64(u0));   /* kernel includes idle */
        i0 = i1; k0 = k1; u0 = u1;
        if (dt == 0) continue;
        const double idleCores = (double)di / (double)dt * (double)hw;
        bool pending;
        { std::lock_guard<std::mutex> lk(g_mu); pending = !g_q.empty(); }
        int a = g_active.load();
        const int cap = poolCap();                               /* [M6g] */
        if (pending && idleCores >= 3.0 && a < std::min(g_max, cap)) { g_active.store(++a); ++c_scaleUps; }
        else if ((idleCores < 1.5 || !pending) && a > g_base) { g_active.store(--a); ++c_scaleDowns; }
        if (pending && idleCores >= 3.0 && a >= cap && cap < g_max) ++c_capHolds;
        const int eff = std::min(a, cap);                        /* activeMax reports builders that could take jobs */
        int m = c_activeMax.load();
        while (eff > m && !c_activeMax.compare_exchange_weak(m, eff)) {}
        g_cv.notify_all();
    }
    threadExit();
}

/* [STARTUNLOCKED lane-HPFEED 11-27, Envy desk item 3a; paper lane-HPFEED_PAPER_STARTLOCKED_FIX_2026-11-27.md] the pool start
 * in two phases. Before, the session's FIRST lookup ran create_directories + every spawn (g_max builders + writer + governor:
 * 12 threads on BoxName) under g_mu, so the render thread's loadFrame / printSum and every other decode worker waited out a
 * slow-disk mkdir (frzE0 f59: 16.05 s, contaminated, n = 1).
 *   Phase A (startLocked, g_mu held, O(1)): the flag, the env reads (g_base / g_max / g_active / c_activeMax stay under g_mu:
 *     no reader sees them half-set) and the RESERVED live count of every thread phase B will start, so shutdown's bounded
 *     g_live == 0 wait also covers threads that do not exist yet.
 *   Phase B (startSpawn, the claimer only): the directories, then the spawns in the old order. g_stop is checked before EACH
 *     spawn; a reservation not spawned (stopped, or std::thread threw) is given back through g_mu as threadExit does.
 * Default ON: phase B runs on the claiming decode worker after it drops g_mu. Lookups meanwhile are misses (validEntry /
 * validNeg fopen a file under a dir that may not exist yet -> false) and their jobs wait in g_q / g_wq for the threads, whose
 * waits check the predicate first. OPENGIRL_LADDER_START_UNLOCKED=0 opts out: phase B under g_mu, as before.
 * PIN: C++ on a decode worker, not a frame node; nothing is re-classed and nothing new nests under g_mu. */
bool startUnlockedOn() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_START_UNLOCKED"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
struct StartPlan {
    bool claim = false;   /* this caller set g_started: it runs phase B */
    int builders = 0;
    bool governor = false;
    int reserved = 0;     /* builders + writer + governor */
    int spawned = 0, givenBack = 0;
    double mkdirMs = 0.0, spawnMs = 0.0;
    bool mkdirThrew = false;   /* [F2] the mkdir block threw (caught): the spawns and the give-back still ran */
};
StartPlan startLocked() {   /* g_mu held: phase A */
    StartPlan p;
    if (g_started) return p;
    g_started = true;
    g_sessionT = std::filesystem::file_time_type::clock::now();   /* [F1] before any touch: every lookup's hit comes after its phase A */
    const int hw = std::max(1, (int)std::thread::hardware_concurrency());
    g_base = envInt("OPENGIRL_LADDER_THREADS", 2, 1, 64);
    const char* sc = og_getenv("OPENGIRL_LADDER_SCALE");
    const bool scale = !(sc && sc[0] == '0' && sc[1] == '\0');
    g_max = scale ? std::max(g_base, envInt("OPENGIRL_LADDER_THREADS_MAX", std::max(2, hw - 2), 1, 64)) : g_base;
    g_active.store(g_base);
    c_activeMax.store(std::min(g_base, poolCap()));
    p.claim = true;
    p.builders = g_max;
    p.governor = g_max > g_base;
    p.reserved = p.builders + 1 + (p.governor ? 1 : 0);
    g_live.fetch_add(p.reserved);   /* RESERVED before any thread exists */
    return p;
}
void startSpawn(StartPlan& p, bool muHeld) {   /* phase B: the claimer only. muHeld = the opt-out path (g_mu held, as before) */
    g_testStartState.store(1, std::memory_order_relaxed);
    if (g_testStartFault.load(std::memory_order_relaxed) == 2) throw std::bad_alloc();   /* TEST ONLY: the pre-F2 model (uncaught here) */
    const auto t0 = std::chrono::steady_clock::now();
    try {   /* the directories exist before the first spill write; the scan / prune / resume run on the writer (fix #2 B2).
             * [STARTUNLOCKED F2] a throw here (bad_alloc in pendingDir's first concat, or in create_directories, whose error_code
             * overload is not noexcept) must not skip the spawns and the give-back below: shutdown would wait its full 5 s for a
             * reservation that never comes back. Caught as writerThread catches around prepareDir. */
        std::error_code ec;
        std::filesystem::create_directories(pendingDir(), ec);
        if (g_testStartFault.load(std::memory_order_relaxed) == 1) throw std::bad_alloc();   /* TEST ONLY: F2's POS */
        if (const int d = g_testStartDelayMs.load(std::memory_order_relaxed)) std::this_thread::sleep_for(std::chrono::milliseconds(d));
    } catch (...) { p.mkdirThrew = true; }
    g_dirsReady.store(true, std::memory_order_release);
    const auto t1 = std::chrono::steady_clock::now();
    const auto spawnOne = [&](auto&& start) {   /* false = not spawned: stopped, or the thread could not be created */
        if (g_stop.load()) return false;
        try { start(); } catch (...) { return false; }   /* a lookup on a decode worker must never throw */
        ++p.spawned;
        return true;
    };
    for (int i = 0; i < p.builders; ++i) {
        g_nThreads.fetch_add(1);
        if (!spawnOne([i] { std::thread(builderThread, i).detach(); })) g_nThreads.fetch_sub(1);
    }
    spawnOne([] { std::thread(writerThread).detach(); });
    if (p.governor) spawnOne([] { std::thread(governorThread).detach(); });
    p.givenBack = p.reserved - p.spawned;
    if (p.givenBack > 0) {   /* as threadExit: the shutdown waiter reads g_live under g_mu */
        if (muHeld) g_live.fetch_sub(p.givenBack);
        else { std::lock_guard<std::mutex> lk(g_mu); g_live.fetch_sub(p.givenBack); }
        g_cv.notify_all();
    }
    const auto t2 = std::chrono::steady_clock::now();
    p.mkdirMs = std::chrono::duration<double, std::milli>(t1 - t0).count();
    p.spawnMs = std::chrono::duration<double, std::milli>(t2 - t1).count();
    g_testStartSpawned.store(p.spawned, std::memory_order_relaxed);
    g_testStartGivenBack.store(p.givenBack, std::memory_order_relaxed);
    g_testStartMkdirThrew.store(p.mkdirThrew, std::memory_order_relaxed);
    g_testStartState.store(2, std::memory_order_relaxed);
}
void printStart(const StartPlan& p) {   /* once per session, by the claimer, after g_mu is dropped */
    std::fprintf(stdout, "[LADDER-START] holderTid=%lu mkdirMs=%.1f spawnMs=%.1f totalMs=%.1f threads=%d base=%d unlocked=%d"
                         " reserved=%d spawned=%d givenBack=%d mkdirThrew=%d\n",
                 (unsigned long)GetCurrentThreadId(), p.mkdirMs, p.spawnMs, p.mkdirMs + p.spawnMs, p.builders, g_base,
                 startUnlockedOn() ? 1 : 0, p.reserved, p.spawned, p.givenBack, p.mkdirThrew ? 1 : 0);
    std::fflush(stdout);
}

void printSum(uint32_t frame, const char* when) {
    uint64_t pend = 0, wq = 0;
    {
        const auto w0 = std::chrono::steady_clock::now();
        std::lock_guard<std::mutex> lk(g_mu);
        ladder_rt_lock_wait_note(w0);                            /* [M6g] RT witness (tick runs on the render thread) */
        pend = g_q.size() + g_qBack.size();                      /* [LOAD] front + back: everything still to build */
    }
    {
        const auto w0 = std::chrono::steady_clock::now();
        std::lock_guard<std::mutex> lk(g_wmu);
        ladder_rt_lock_wait_note(w0);
        wq = g_wq.size();
    }
    const uint64_t built = c_built.load();
    std::fprintf(stdout,
        "[LADDER-BUILD] frame=%u when=%s built=%llu cachehit=%llu queued=%llu sliced=0 deadline=%llu"
        " lookups=%llu hitBad=%llu dropped=%llu dupe=%llu pending=%llu writerQ=%llu writerQMB=%.1f alreadyCached=%llu"
        " classOff=%llu staticBuilt=%llu decodeFail=%llu refused=%llu/%llu/%llu/%llu/%llu written=%llu writtenMB=%.1f writeFail=%llu"
        " msSum=%.0f msMean=%.1f msMax=%.1f levelsMean=%.2f weldVertFrac=%.4f"
        " threads=%d/%d active=%d activeMax=%d scaleUps=%d scaleDowns=%d"
        " spilled=%llu spillMB=%.1f spillSync=%llu spillFail=%llu spillMissing=%llu spillBad=%llu resumed=%llu lostAtShutdown=%llu"
        " verifyQueued=%llu verifyOk=%llu verifyMismatch=%llu verifyBlobBad=%llu curved=%llu curveFail=%llu gateClosedWaits=%llu"
        " pressureTier=%d pressureBuilds=%llu poolCap=%d capHolds=%llu memGateMB=%d memGateWaits=%llu touches=%llu touchMs=%.1f"
        " pressureDuty=%d pressureRestMs=%llu slackBuilds=%llu slackAborts=%llu slackYieldN=%llu slackYieldMsMax=%.2f slackInFlight=%d"
        " visDuty=%d visBuilds=%llu visMsSum=%llu visRestMs=%llu gpu=%llu gpuFallback=%llu gpuRouted=%llu buildExc=%llu diskFloor=%llu repaired=%llu"
        " parked=%llu requeued=%llu parkDropped=%llu unparkRounds=%llu parkMaxMB=%.1f parkCapMB=%llu\n",
        frame, when, (unsigned long long)built, (unsigned long long)c_hit.load(), (unsigned long long)c_queued.load(),
        (unsigned long long)c_overDeadline.load(), (unsigned long long)c_lookups.load(),
        (unsigned long long)c_hitBad.load(), (unsigned long long)c_dropped.load(), (unsigned long long)c_dupe.load(),
        (unsigned long long)pend, (unsigned long long)wq, (double)c_writerQBytes.load() / 1048576.0,
        (unsigned long long)c_alreadyCached.load(),
        (unsigned long long)c_classOff.load(), (unsigned long long)c_staticBuilt.load(), (unsigned long long)c_decodeFail.load(),
        (unsigned long long)c_refused[1].load(), (unsigned long long)c_refused[2].load(),
        (unsigned long long)c_refused[3].load(), (unsigned long long)c_refused[4].load(),
        (unsigned long long)c_refused[5].load(),
        (unsigned long long)c_written.load(), (double)c_writtenBytes.load() / 1048576.0,
        (unsigned long long)c_writeFail.load(), (double)c_buildUs.load() / 1000.0,
        built ? (double)c_buildUs.load() / 1000.0 / (double)built : 0.0, (double)c_buildUsMax.load() / 1000.0,
        built ? (double)c_levelsSum.load() / (double)built : 0.0,
        c_srcVertsBuilt.load() ? (double)c_ladderVertsBuilt.load() / (double)c_srcVertsBuilt.load() : 0.0,
        g_base, g_max, g_active.load(), c_activeMax.load(), c_scaleUps.load(), c_scaleDowns.load(),
        (unsigned long long)c_spilled.load(), (double)c_spillBytes.load() / 1048576.0,
        (unsigned long long)c_spillSync.load(), (unsigned long long)c_spillFail.load(),
        (unsigned long long)c_spillMissing.load(), (unsigned long long)c_spillBad.load(),
        (unsigned long long)c_resumed.load(), (unsigned long long)c_lostAtShutdown.load(),
        (unsigned long long)c_verifyQueued.load(), (unsigned long long)c_verifyOk.load(),
        (unsigned long long)c_verifyMismatch.load(), (unsigned long long)c_verifyBlobBad.load(),
        (unsigned long long)c_curved.load(), (unsigned long long)c_curveFail.load(), (unsigned long long)c_gateClosedWaits.load(),
        g_pressureTier.load(), (unsigned long long)c_pressureBuilds.load(),
        std::min(poolCap(), g_max), (unsigned long long)c_capHolds.load(), memGateMB(), (unsigned long long)c_memGateWaits.load(),
        (unsigned long long)c_touches.load(), (double)c_touchNs.load() / 1e6,
        pressureDutyPct(), (unsigned long long)c_pressureRestMs.load(), (unsigned long long)c_slackBuilds.load(),
        (unsigned long long)c_slackAborts.load(), (unsigned long long)c_slackYieldN.load(), (double)c_slackYieldUsMax.load() / 1000.0,
        g_slackInFlight.load(),
        visDutyPct(), (unsigned long long)c_visBuilds.load(), (unsigned long long)c_visMsSum.load(), (unsigned long long)c_visRestMs.load(),
        (unsigned long long)c_gpuBuilds.load(), (unsigned long long)c_gpuFallback.load(),
        (unsigned long long)ladder::ladder_gpu_routed_faces(), (unsigned long long)c_buildExc.load(),
        (unsigned long long)c_diskFloor.load(), (unsigned long long)c_repaired.load(),
        (unsigned long long)c_parked.load(), (unsigned long long)c_requeued.load(), (unsigned long long)c_parkDropped.load(),   /* [PARK] */
        (unsigned long long)c_unparkRounds.load(), (double)c_parkMaxBytes.load() / 1048576.0, (unsigned long long)(parkCapBytes() >> 20));
    double pixBigMs = 0; uint64_t pixBigMeshes = 0;   /* [F2] */
    const uint64_t pixRoutedBig = ladder_pixgpu::routed_big(&pixBigMs, &pixBigMeshes);
    std::fprintf(stdout, "[LADDER-HYB] frame=%u when=%s preview=%llu previewSkip=%llu final=%llu finalFail=%llu final-deferred=%llu"
                         " certOnly=%llu rewalk=%llu clamped=%llu noGeo=%llu degenerate=%llu planMs=%.0f walkMs=%.0f walkTier=%d"
                         " geoTierRefused=%llu previewDropped=%llu excPreviewDropped=%llu pixRoutedBig=%llu pixBigMs=%.1f pixBigMeshes=%llu"
                         " rewalkNegSkip=%llu\n",
                 frame, when, (unsigned long long)c_hybPreview.load(), (unsigned long long)c_hybPreviewSkip.load(),
                 (unsigned long long)c_hybFinal.load(), (unsigned long long)c_hybFinalFail.load(),
                 (unsigned long long)c_hybFinalDiffer.load(), (unsigned long long)c_hybFinalCertOnly.load(), (unsigned long long)c_hybRewalk.load(),
                 (unsigned long long)c_hybClamped.load(), (unsigned long long)c_hybNoGeo.load(),
                 (unsigned long long)c_hybDegenerate.load(), (double)c_hybPlanUs.load() / 1000.0,
                 (double)c_hybWalkUs.load() / 1000.0, hybWalkTier(),
                 (unsigned long long)ladder_hyb::geo_tier_refused(), (unsigned long long)c_hybPreviewDropped.load(),
                 (unsigned long long)c_buildExcPreviewDropped.load(), (unsigned long long)pixRoutedBig, pixBigMs, (unsigned long long)pixBigMeshes,
                 (unsigned long long)c_rewalkNegSkip.load());
    std::fflush(stdout);
}

/* [P1b lane M 2026-10-11] THE CPU-TOKEN CONTROLLER (PIN_RENDER): tokFrame runs inside tick's existing render-thread node and
 * tokEdge inside loadWindowStep's; C++ only, no Haskell node, no sole-forcer claim. The step itself is pacer::AimdK
 * (pacer_aimd.h: the probe-differential AIMD of prereg §P1b, pure, selftested): a frame's sample is the interval between
 * successive ticks, the frame PERIOD the player sees, not the CSV's totalMs (a control signal, not a bar). k_min 2, start 3
 * (again at every [LOAD-WINDOW] open), k_max = the LOAD gate's thread count. ONE mode: on in play too; k rises only when a
 * token request queued. OPENGIRL_LADDER_PACER_CPU_FORCE_K=<1..64> (DIAGNOSTIC, default absent: the CPU NEG arm) pins k.
 * Witnesses: [PACER-CPU-STEP] once per cycle inside the window (outside it: k changes only); [PACER-CPU] at each window edge
 * (when=load at a close, when=play at an open: the period just ended) and at shutdown. */
int pacerForceK() {
    static const int k = envInt("OPENGIRL_LADDER_PACER_CPU_FORCE_K", 0, 1, 64);
    return k;
}
int tokMax() { return std::max(kTokMin, loadThreads()); }
struct TokCtl {   /* render thread only */
    pacer::AimdK ctl;
    /* the current period's witness (reset at each [PACER-CPU] line) */
    uint64_t cycles = 0, raises = 0, knees = 0, spikes = 0, voids = 0, waitedCycles = 0;
    uint64_t kHist[65] = {};
    int kMaxSeen = 0;
    pacer::PrioGate::Stats st0;
};
TokCtl g_tok;
void tokSummary(uint32_t frame, const char* when) {   /* render thread: a window edge or shutdown */
    if (!pacerOn() || !g_tok.ctl.started) return;
    TokCtl& s = g_tok;
    const pacer::PrioGate::Stats st = g_cpuGate.stats();
    uint64_t h[2][pacer::PrioGate::kBins];
    for (int c = 0; c < 2; ++c)
        for (int b = 0; b < pacer::PrioGate::kBins; ++b) h[c][b] = st.hist[c][b] - s.st0.hist[c][b];
    uint64_t nK = 0, acc = 0;
    int kP50 = 0;
    for (int k = 0; k <= 64; ++k) nK += s.kHist[k];
    for (int k = 0; k <= 64 && nK; ++k) { acc += s.kHist[k]; if (acc * 2 >= nK) { kP50 = k; break; } }
    std::fprintf(stdout, "[PACER-CPU] when=%s f=%u qpcMs=%.1f forceK=%d k=%d kMin=%d kMax=%d cycles=%llu kP50=%d kMaxSeen=%d raises=%llu"
                         " knees=%llu spikes=%llu voids=%llu waitedCycles=%llu fast=%llu queued=%llu cancelled=%llu closedOut=%llu"
                         " waitP50msProt=%.3f waitP99msProt=%.3f waitP50msUnprot=%.3f waitP99msUnprot=%.3f maxWaitersSession=%d"
                         " protectedFirstViolations=%llu\n",
                 when, frame, qpc_ms(), pacerForceK(), s.ctl.k, kTokMin, tokMax(), (unsigned long long)s.cycles, kP50, s.kMaxSeen,
                 (unsigned long long)s.raises, (unsigned long long)s.knees, (unsigned long long)s.spikes, (unsigned long long)s.voids,
                 (unsigned long long)s.waitedCycles, (unsigned long long)(st.fast - s.st0.fast),
                 (unsigned long long)(st.queued - s.st0.queued), (unsigned long long)(st.cancelled - s.st0.cancelled),
                 (unsigned long long)(st.closedOut - s.st0.closedOut),
                 pacer::PrioGate::pct_ms(h[0], 0.5), pacer::PrioGate::pct_ms(h[0], 0.99),
                 pacer::PrioGate::pct_ms(h[1], 0.5), pacer::PrioGate::pct_ms(h[1], 0.99),
                 st.maxWaiters, (unsigned long long)(st.violations - s.st0.violations));
    std::fflush(stdout);
    s.cycles = s.raises = s.knees = s.spikes = s.voids = s.waitedCycles = 0;
    std::memset(s.kHist, 0, sizeof s.kHist);
    s.kMaxSeen = s.ctl.k;
    s.st0 = st;
}
void tokEdge(uint32_t frame, bool open) {   /* loadWindowStep, once per edge */
    if (!pacerOn() || !g_tok.ctl.started) return;
    tokSummary(frame, open ? "play" : "load");
    if (open && !pacerForceK()) {   /* a new load starts conservative and re-learns its reference */
        g_tok.ctl.restart(kTokStart);
        g_cpuGate.set_capacity(g_tok.ctl.k);
        g_tok.kMaxSeen = g_tok.ctl.k;
        (void)g_cpuGate.take_waited();
    }
}
void tokFrame(uint32_t frame) {   /* tick, every frame */
    if (!pacerOn() || g_nThreads.load(std::memory_order_relaxed) == 0) return;   /* the pool has not started */
    TokCtl& s = g_tok;
    const bool first = !s.ctl.started;
    if (first) { s.ctl.kMin = kTokMin; s.ctl.k = kTokStart; s.st0 = g_cpuGate.stats(); }
    const pacer::AimdK::Out o = s.ctl.tick(frame, qpc_ms(), tokMax(), pacerForceK(), [] { return g_cpuGate.take_waited(); });
    if (first || o.kPrev != s.ctl.k) g_cpuGate.set_capacity(s.ctl.k);
    if (first) s.kMaxSeen = s.ctl.k;
    if (o.act == pacer::AimdK::kNone) return;
    switch (o.act) {
        case pacer::AimdK::kVoid:  ++s.voids; break;
        case pacer::AimdK::kSpike: ++s.spikes; break;
        case pacer::AimdK::kKnee:  ++s.knees; break;
        case pacer::AimdK::kRaise: ++s.raises; break;
        default: break;
    }
    if (o.act != pacer::AimdK::kVoid && o.act != pacer::AimdK::kSpike) {   /* a completed cycle */
        ++s.cycles;
        ++s.kHist[std::min(64, std::max(0, o.kPrev))];
        if (o.waited) ++s.waitedCycles;
    }
    s.kMaxSeen = std::max(s.kMaxSeen, s.ctl.k);
    const bool win = g_loadWin.load(std::memory_order_relaxed);
    if (!win && o.kPrev == s.ctl.k) return;   /* outside the window: k changes only */
    const pacer::PrioGate::Now nw = g_cpuGate.now();
    std::fprintf(stdout, "[PACER-CPU-STEP] f=%u qpcMs=%.1f win=%d act=%s k=%d kPrev=%d mOld=%.2f mNew=%.2f delta=%.2f limit=%.2f waited=%d"
                         " waiters=%d protWaiters=%d held=%lld\n",
                 frame, qpc_ms(), win ? 1 : 0, pacer::AimdK::name(o.act), s.ctl.k, o.kPrev, o.mOld, o.mNew, o.delta, o.limit,
                 o.waited ? 1 : 0, nw.waiters, nw.protWaiters, (long long)nw.inUse);
    std::fflush(stdout);
}

/* [LOAD-WINDOW lane-LB 2026-10-10] the edges of the ladder LOAD WINDOW for ladder_gpu's slice (lane M owns the slice and
 * registers the hook; this owns WHEN the viewer is "in load"). Evaluated every 500 ms by loadFrame. OPEN: the first
 * evaluation (startup), a note_load_start() (teleport_clear_engine_state), or a batch of new on-frustum content
 * (mOut >= kLoadWinOpenOut; a region crossing clears no engine state). CLOSE: L1 = outstanding 0 after the static hold
 * (mOut 0 on 2 consecutive evaluations with mFp not growing), only once THIS window has seen work (mOut > 0, a build
 * outstanding, or mFp growing: right after a TP the probe still holds the old region's set, mOut 0), or kLoadWinCapS
 * after opening. Restore from minimize is not a load. One hook call + one [LOAD-WINDOW] line per edge, never per frame.
 * [SETTLE lane M 10-12] (C1 desk memo 1DDAE4AF (1): the ON arm's full settle was a coin flip, +156 s or NEVER, on whether one
 * 500 ms sample caught mOut >= 16 when the capture's late content arrived): OPEN also on "keys" = kLoadWinOpenOut new wanted
 * keys (FRONT jobs queued or promoted) since the last close or the last evaluation with nothing outstanding (so keys the paced
 * builders already finished never add up to a window), a running count no sample can miss; the cap does not close the
 * window while far-class FRONT jobs are queued (farPending, the far-first class), up to kLoadWinFarCapS after opening, with one
 * [LOAD-WINDOW-HOLD] line when the hold starts. PIN_RENDER (inside loadFrame's node). */
constexpr uint32_t kLoadWinOpenOut = 16;
constexpr int kLoadWinCapS = 60, kLoadWinFarCapS = 180;
/* [AFTERLOAD] the window's close rule while builds HOLD in it: L1's "outstanding == 0" can never come true (nothing builds),
 * so the window closes on the STATIC term (mOut 0 on two consecutive evaluations, mFp not growing, after this window saw work)
 * AND two consecutive tight-0 avatar censuses taken after it opened ([AVWAIT-SUM] v2 waiting == 0, which counts reason-atlas;
 * note_avatar_census) -- the in-engine form of LOADGATE v2-tight-B (lgv2.py's offline FP guard is not replicated) -- AND
 * [fix 1, Envy ruling 10-15 21:4x] at least one census since the open whose PRESSURE LOADGATE held (note_load_gate; the
 * startup window's first one is [PRESSURE-LOADGATE-FIRST]), so the window never closes before the load gate. A busy
 * place whose avatars never settle closes at the 120 s cap: the builder then starts with the load still running (by design,
 * reported by why=cap). The cap is the ONLY early exit: with no census at all (OPENGIRL_AVWAIT=0) the window closes at the
 * cap. (The old 10 s no-census fallback closed cold gate cgl2onc 31 s before LOADGATE: the first census is at frame 120,
 * which a slow startup reaches after 10 s.) [fix 1b, Envy ruling 10-15 23:0x] The cap clock starts at the window's FIRST
 * CONTENT (s_seen), not at its open: on a slow box login + the startup lull ran the whole 120 s before any mesh arrived
 * (BoxName smoke fx3A: cap close at f=63, seen=0, then builds started inside the load). A window that never sees content
 * closes at the kAfterUnseenCapS backstop from its open (why=capunseen). capFromSeenS is printed on every edge. Opens: startup,
 * note_load_start (teleport_clear_engine_state: a TP) and new on-frustum content (mOut >= 16: a region crossing); the
 * [SETTLE] "keys" edge is off (a ladder backlog is the after-load builder's work, not a load). */
constexpr int kAfterCapS = 120, kAfterUnseenCapS = 600;
/* [SETTLE] far-class FRONT jobs still queued (takes g_mu; called only past the cap, every 500 ms). */
size_t farPending() {
    if (!farFirstOn()) return 0;
    const float d0 = farD0();
    std::lock_guard<std::mutex> lk(g_mu);
    if (g_farV.empty()) return 0;
    size_t n = 0;
    for (Job& j : g_q) {
        if (!j.key) j.key = keyOf(j.assetHash, j.len);
        const auto it = g_farV.find(j.key);
        if (it != g_farV.end() && it->second >= d0) ++n;
    }
    return n;
}
std::atomic<bool> g_loadStartReq{true};   /* true = the startup edge */
std::atomic<void (*)(bool)> g_loadWinHook{nullptr};
/* [TPMIN lane-ALPHA 2026-11-08] the teleport screen's readiness probe (tp_probe). g_tpStatic latches loadWindowStep's static
 * term (s_seen && s_hold >= 2) once this TP's window reaches it; cleared by the TP's note_load_start and again at the req
 * edge. g_tpOut / g_tpFp / g_tpResDrop = loadFrame's last mesh probe (500 ms cadence). Written on the render thread, read
 * with relaxed loads: four independent POD words, no lock. */
std::atomic<bool> g_tpStatic{false};
std::atomic<uint32_t> g_tpOut{0}, g_tpFp{0}, g_tpResDrop{0};
void loadWindowStep(std::chrono::steady_clock::time_point tNow, uint32_t frame, uint64_t outstanding, uint32_t mOut,
                    uint32_t mFp, uint32_t mFpPrev, uint64_t mCalls) {
    static std::chrono::steady_clock::time_point s_open{};
    static int s_hold = 0;
    static bool s_seen = false, s_farHold = false;
    static std::chrono::steady_clock::time_point s_seenAt{};   /* [AFTERLOAD fix 1b] this window's first content */
    static uint64_t s_keysAtClose = 0;   /* [SETTLE] wanted keys (queued + promoted) at the last close */
    static uint64_t s_seqAtOpen = 0;     /* [AFTERLOAD] avatar censuses seen when this window opened */
    static uint64_t s_gateAtOpen = 0;    /* [AFTERLOAD fix 1] load-gate holds seen when this window opened */
    static uint64_t s_b0 = 0, s_b1 = 0, s_b2 = 0, s_b3 = 0;   /* [AFTERLOAD] witness counters at the open */
    const uint64_t keysNow = c_queued.load(std::memory_order_relaxed) + c_promoted.load(std::memory_order_relaxed);
    const char* why = nullptr;
    const bool req = g_loadStartReq.exchange(false);
    if (req) g_tpStatic.store(false, std::memory_order_relaxed);   /* [TPMIN] a new scene is not static yet */
    if (req) {   /* [FARFIRST] a new scene (startup, TP): far reports are per scene; the selector re-reports on the new epoch */
        std::lock_guard<std::mutex> lk(g_mu);
        g_farV.clear();
        g_farW.clear();   /* [RANK] per scene, like the reports */
        g_farEpoch.fetch_add(1, std::memory_order_relaxed);
    }
    if (req && s_open != std::chrono::steady_clock::time_point{}) {
        /* [LOAD] a TP: the old region's queued builds are no longer this scene's wanted set -> the BACK queue (their spills
         * stay; built paced after the window), so the new region's builds take the window. Front jobs in flight finish. */
        std::lock_guard<std::mutex> lk(g_mu);
        for (Job& j : g_q) { j.back = true; g_qBack.push_back(j); }
        c_demoted.fetch_add(g_q.size(), std::memory_order_relaxed);
        g_q.clear();
    }
    if (!g_loadWin.load()) {
        if (req) why = (s_open == std::chrono::steady_clock::time_point{}) ? "startup" : "note_load_start";
        else if (mOut >= kLoadWinOpenOut) why = "content";
        else if (afterLoadOn()) {}            /* [AFTERLOAD] no "keys" edge (see kAfterCapS) */
        else if (outstanding == 0) s_keysAtClose = keysNow;   /* [SETTLE] keys the paced builders already finished do not count */
        else if (keysNow - s_keysAtClose >= kLoadWinOpenOut) why = "keys";   /* [SETTLE] a backlog of new wanted keys */
        if (!why) return;
        s_b0 = c_buildStartsInWin.load(); s_b1 = c_buildEndsInWin.load(); s_b2 = c_swapsInWin.load(); s_b3 = c_refinesInWin.load();
        s_seqAtOpen = g_censusSeq.load(std::memory_order_relaxed); s_gateAtOpen = g_gateHolds.load(std::memory_order_relaxed);
        g_loadWin.store(true); s_open = tNow; s_hold = 0; s_farHold = false;
        /* [AFTERLOAD] "this window saw work" from the MESH side only: held builds keep `outstanding` > 0 whatever the scene does
         * (and right after a TP it still counts the old region), so it cannot say the new scene has started to stream in. */
        s_seen = mOut > 0 || (!afterLoadOn() && outstanding > 0);
        if (s_seen) s_seenAt = tNow;
    } else {
        if (req) {   /* a TP inside an open window restarts it */
            /* [AFTERLOAD] the restart is an edge too (openS = how long the window had been open); without it the next close's
             * openS is the only trace of the TP */
            std::fprintf(stdout, "[LADDER-AFTERLOAD] f=%u qpcMs=%.1f mode=%s edge=restart why=note_load_start openS=%.1f"
                                 " outstanding=%llu mOut=%u\n",
                         frame, qpc_ms(), afterLoadOn() ? "after" : "inwin", std::chrono::duration<double>(tNow - s_open).count(),
                         (unsigned long long)outstanding, mOut);
            s_open = tNow; s_hold = 0; s_seen = false; s_farHold = false;
            s_seqAtOpen = g_censusSeq.load(std::memory_order_relaxed); s_gateAtOpen = g_gateHolds.load(std::memory_order_relaxed);
        }
        if (mOut > 0 || mFp > mFpPrev || (!afterLoadOn() && outstanding > 0)) {   /* [AFTERLOAD] see the open */
            if (!s_seen) s_seenAt = tNow;   /* [fix 1b] the cap clock starts here */
            s_seen = true;
        }
        const bool held = mCalls > 0 && mOut == 0 && mFp <= mFpPrev;
        s_hold = held ? s_hold + 1 : 0;
        if (s_seen && s_hold >= 2) g_tpStatic.store(true, std::memory_order_relaxed);   /* [TPMIN] latched until the next TP */
        if (afterLoadOn()) {   /* [AFTERLOAD] the static term + two tight-0 censuses + a load-gate hold since the open, else the 120 s cap from the first content */
            const uint64_t seq = g_censusSeq.load(std::memory_order_relaxed);
            const uint64_t since = seq - std::min(seq, s_seqAtOpen);
            const uint64_t streak = g_censusStreak.load(std::memory_order_relaxed);
            const bool gate = g_gateHolds.load(std::memory_order_relaxed) > s_gateAtOpen;   /* [fix 1] never before the load gate */
            if (gate && s_seen && s_hold >= 2 && std::min(streak, since) >= 2) why = "census";
            else if (s_seen && tNow - s_seenAt >= std::chrono::seconds(kAfterCapS)) why = "cap";   /* [fix 1b] from the first content */
            else if (!s_seen && tNow - s_open >= std::chrono::seconds(kAfterUnseenCapS)) why = "capunseen";   /* [fix 1b] backstop */
        } else if (s_seen && s_hold >= 2 && outstanding == 0) why = "L1";
        else if (tNow - s_open >= std::chrono::seconds(kLoadWinCapS)) {
            const size_t nFar = tNow - s_open >= std::chrono::seconds(kLoadWinFarCapS) ? 0 : farPending();   /* [SETTLE] */
            if (nFar == 0) why = "cap";
            else if (!s_farHold) {
                s_farHold = true;
                std::fprintf(stdout, "[LOAD-WINDOW-HOLD] f=%u qpcMs=%.1f farPending=%zu outstanding=%llu limitS=%d\n", frame, qpc_ms(),
                             nFar, (unsigned long long)outstanding, kLoadWinFarCapS);
            }
        }
        if (!why) return;
        g_loadWin.store(false);
        s_keysAtClose = keysNow;
        c_openMsSum.fetch_add((uint64_t)std::chrono::duration_cast<std::chrono::milliseconds>(tNow - s_open).count(), std::memory_order_relaxed);
    }
    const bool open = g_loadWin.load();
    g_cv.notify_all();   /* [LOAD] builders waiting on a closed gate re-check at once (open), or fall back to pacing (close) */
    { std::lock_guard<std::mutex> lk(g_wmu); }   /* [LOADSPILL] order the edge with the writer's predicate (no lost wakeup) */
    g_wcv.notify_all();
    loadSpillLine(frame, open ? "open" : "close");
    if (auto* h = g_loadWinHook.load()) h(open);
    std::fprintf(stdout, "[LOAD-WINDOW] f=%u qpcMs=%.1f %s why=%s outstanding=%llu mOut=%u mFp=%u\n", frame, qpc_ms(),
                 open ? "open" : "close", why, (unsigned long long)outstanding, mOut, mFp);
    /* [AFTERLOAD] the witness, one line per edge in BOTH modes (mode=inwin is the NEG arm: its in-window builds must show).
     * At a close: what this window did while open -- build STARTS (0 with the after-load builder ON), builds that ENDED (in
     * flight at the open, e.g. a TP), static selector drawn-lane changes (0: picks are frozen while open), and how it closed. */
    std::fprintf(stdout, "[LADDER-AFTERLOAD] f=%u qpcMs=%.1f mode=%s edge=%s why=%s openS=%.1f startsInWin=%llu endsInWin=%llu"
                         " swapsInWin=%llu refinesInWin=%llu startsTotal=%llu swapsTotal=%llu refinesTotal=%llu openSumS=%.1f"
                         " censusSince=%llu censusStreak=%u v2=%u hold=%d seen=%d holdWaits=%llu gateSince=%llu capFromSeenS=%.1f\n",
                 frame, qpc_ms(), afterLoadOn() ? "after" : "inwin", open ? "open" : "close", why,
                 open ? 0.0 : std::chrono::duration<double>(tNow - s_open).count(),
                 (unsigned long long)(open ? 0 : c_buildStartsInWin.load() - s_b0), (unsigned long long)(open ? 0 : c_buildEndsInWin.load() - s_b1),
                 (unsigned long long)(open ? 0 : c_swapsInWin.load() - s_b2), (unsigned long long)(open ? 0 : c_refinesInWin.load() - s_b3),
                 (unsigned long long)c_buildStarts.load(), (unsigned long long)c_swaps.load(), (unsigned long long)c_refines.load(),
                 (double)c_openMsSum.load() / 1000.0,
                 (unsigned long long)(g_censusSeq.load() - std::min(g_censusSeq.load(), s_seqAtOpen)), g_censusStreak.load(),
                 g_censusV2.load(), s_hold, s_seen ? 1 : 0, (unsigned long long)c_holdWaits.load(),
                 (unsigned long long)(g_gateHolds.load() - std::min(g_gateHolds.load(), s_gateAtOpen)),
                 s_seen ? std::chrono::duration<double>(tNow - s_seenAt).count() : -1.0);
    {
        size_t nKeys = 0, nFar = 0, nW = 0;
        const float d0 = farD0();
        {
            std::lock_guard<std::mutex> lk(g_mu);
            nKeys = g_farV.size();
            for (const auto& kv : g_farV) if (kv.second >= d0) ++nFar;
            for (const auto& kv : g_farW) if (kv.second > 0.0f) ++nW;   /* [fix 2] keys the saving/cost rank can score */
        }
        std::fprintf(stdout, "[LADDER-FARFIRST] f=%u qpcMs=%.1f on=%d ep=%u d0=%.2f keys=%zu far=%zu noted=%llu takenFar=%llu takenNear=%llu rankTaken=%llu wKeys=%zu\n",
                     frame, qpc_ms(), farFirstOn() ? 1 : 0, g_farEpoch.load(), d0, nKeys, nFar, (unsigned long long)c_farNoted.load(),
                     (unsigned long long)c_farTaken.load(), (unsigned long long)c_nearTaken.load(), (unsigned long long)c_rankTaken.load(), nW);
    }
    tokEdge(frame, open);   /* [P1b] */
}

/* [LADDER-LOAD lane-LB 2026-10-10] the owner-bar measurement line (memory/lanes/lane-LB_PLAN_2026-10-10.md §2). Permanent:
 * TIME-BASED (lbA1/lbA2 10-10: 120 frames was 2.0-5.6 s apart in the load, about the size of the 10-15 % bar):
 * every 500 ms in the load phase (first 120 s after the first line, any build outstanding, mOut > 0, or mFp changed
 * since the previous line, so a TP or crossing re-enters it), else every 10 s.
 *  - L1 "fully laddered" = the first line at or after LOAD-DONE with outstanding = pending + inflight + writerQ = 0
 *    ([LOAD] pending / inflight = the FRONT queue only: this scene's wanted set; back = resumed / demoted, paced).
 *  - neg = negative-cache hits (no queue, no build), negW = negative entries written, lw = load window open, lb = builds
 *    taken through the load gate, prom / dem = jobs promoted from / demoted to the back queue.
 *    [LADDER-LOAD-DONE] marks each 1 -> 0 edge (convenience; the analysis reads the lines).
 *  - LOAD-DONE's static term = mOut 0 on two consecutive lines with mFp not growing (mOut = the mesh pump's in-frustum wanted meshes neither
 *    resident nor dropped, re-probed now; mCalls 0 = the engine filter never ran = void).
 *  - idle / proc = logical cores idle system-wide / busy in this process since the previous line. The line prints with
 *    OPENGIRL_LADDER=0 too (en=0), so arm A's idle is the load's own CPU headroom (M0).
 *  - ms = since process creation (same clock for every line).
 * PIN_RENDER (inside tick's existing render-thread node; no new frame node): g_mu / g_wmu taken briefly as printSum does,
 * the mesh probe after both are released. ~2 syscalls + 2 short locks + one probe per line. */
void loadFrame(uint32_t frame) {
    static uint64_t s_i0 = 0, s_t0 = 0, s_p0 = 0, s_w0 = 0;   /* system idle, system busy+idle, process CPU, wall (100 ns) */
    static uint64_t s_outPrev = 0;
    static uint32_t s_mOutPrev = UINT32_MAX, s_mFpPrev = 0;
    static bool s_mFpMoved = false;
    static std::chrono::steady_clock::time_point s_first{}, s_lastT{}, s_lastPrint{};
    if (frame == 0) return;
    const auto tNow = std::chrono::steady_clock::now();
    if (s_first == std::chrono::steady_clock::time_point{}) s_first = tNow;
    else if (tNow - s_lastT < std::chrono::milliseconds(500)) return;   /* evaluate every 500 ms ([LOAD-WINDOW] edges) */
    s_lastT = tNow;
    const bool loadPhase = tNow - s_first < std::chrono::seconds(120) || s_outPrev > 0
                        || (s_mOutPrev != UINT32_MAX && s_mOutPrev > 0) || s_mFpMoved || g_loadWin.load();
    const bool en = enabled();
    uint64_t pend = 0, wq = 0, wanted = 0, back = 0;
    if (en) {
        {
            const auto w0 = std::chrono::steady_clock::now();
            std::lock_guard<std::mutex> lk(g_mu);
            ladder_rt_lock_wait_note(w0);
            pend = g_q.size(); wanted = g_wantedKeys.size(); back = g_qBack.size();   /* [LOAD] pending = FRONT only */
        }
        {
            const auto w0 = std::chrono::steady_clock::now();
            std::lock_guard<std::mutex> lk(g_wmu);
            ladder_rt_lock_wait_note(w0);
            wq = g_wq.size();
        }
    }
    const int inflight = g_inBuild.load();
    const uint64_t outstanding = pend + wq + (uint64_t)std::max(0, inflight);
    uint32_t mFp = 0, mRes = 0, mDrop = 0; uint64_t mCalls = 0;
    mesh_pump_load_probe_impl(&mFp, &mRes, &mDrop, &mCalls);
    const uint32_t mOut = mFp - std::min(mFp, mRes + mDrop);
    g_tpOut.store(mOut, std::memory_order_relaxed);   /* [TPMIN] tp_probe */
    g_tpFp.store(mFp, std::memory_order_relaxed);
    g_tpResDrop.store(std::min(mFp, mRes + mDrop), std::memory_order_relaxed);
    loadWindowStep(tNow, frame, outstanding, mOut, mFp, s_mFpPrev, mCalls);
    /* out of the load phase the line prints every 10 s; any new work prints at once (the prev values are then unchanged) */
    if (!loadPhase && outstanding == 0 && mOut == 0 && mFp == s_mFpPrev && s_lastPrint != std::chrono::steady_clock::time_point{}
        && tNow - s_lastPrint < std::chrono::seconds(10)) return;
    s_lastPrint = tNow;
    FILETIME fi, fk, fu, pc, pe, pk, pu, now;
    GetSystemTimes(&fi, &fk, &fu);
    GetProcessTimes(GetCurrentProcess(), &pc, &pe, &pk, &pu);
    GetSystemTimeAsFileTime(&now);
    const uint64_t i1 = ft64(fi), t1 = ft64(fk) + ft64(fu), p1 = ft64(pk) + ft64(pu), w1 = ft64(now);
    const int hw = std::max(1, (int)std::thread::hardware_concurrency());
    double idle = -1.0, proc = -1.0;
    if (s_w0 && w1 > s_w0 && t1 > s_t0) {
        idle = (double)(i1 - s_i0) / (double)(t1 - s_t0) * (double)hw;   /* kernel time includes idle */
        proc = (double)(p1 - s_p0) / (double)(w1 - s_w0);
    }
    s_i0 = i1; s_t0 = t1; s_p0 = p1; s_w0 = w1;
    const unsigned long long ms = (unsigned long long)((w1 - std::min(w1, ft64(pc))) / 10000ull);
    const double qpcMs = qpc_ms();   /* the perf CSV's qpcFrameMs clock: joins this line to frame rows */
    uint64_t failed = c_decodeFail.load() + c_classOff.load() + c_writeFail.load();
    for (int i = 0; i < 8; ++i) failed += c_refused[i].load();
    std::fprintf(stdout,
        "[LADDER-LOAD] f=%u ms=%llu qpcMs=%.1f en=%d wanted=%llu hits=%llu queued=%llu built=%llu failed=%llu pending=%llu inflight=%d"
        " writerQ=%llu outstanding=%llu active=%d max=%d idle=%.2f proc=%.2f hw=%d buildS=%.1f"
        " mFp=%u mRes=%u mDrop=%u mOut=%u mCalls=%llu back=%llu neg=%llu negW=%llu lw=%d lb=%llu prom=%llu dem=%llu\n",
        frame, ms, qpcMs, en ? 1 : 0, (unsigned long long)wanted, (unsigned long long)c_hit.load(), (unsigned long long)c_queued.load(),
        (unsigned long long)c_built.load(), (unsigned long long)failed, (unsigned long long)pend, inflight,
        (unsigned long long)wq, (unsigned long long)outstanding, en ? activeNow() : 0, en ? g_max : 0, idle, proc, hw,
        (double)c_buildUs.load() / 1e6, mFp, mRes, mDrop, mOut, (unsigned long long)mCalls,
        (unsigned long long)back, (unsigned long long)c_negHits.load(), (unsigned long long)c_negWritten.load(),
        (afterLoadOn() ? g_loadWin.load() : inLoad()) ? 1 : 0, (unsigned long long)c_loadBuilds.load(), (unsigned long long)c_promoted.load(),
        (unsigned long long)c_demoted.load());
    if (s_outPrev > 0 && outstanding == 0)
        std::fprintf(stdout, "[LADDER-LOAD-DONE] f=%u ms=%llu wanted=%llu built=%llu mOut=%u\n",
                     frame, ms, (unsigned long long)wanted, (unsigned long long)c_built.load(), mOut);
    if (s_mOutPrev != UINT32_MAX && (s_mOutPrev == 0) != (mOut == 0))
        std::fprintf(stdout, "[LADDER-LOAD-MESH] f=%u ms=%llu mOut=%u->%u mFp=%u\n", frame, ms, s_mOutPrev, mOut, mFp);
    s_mFpMoved = mFp != s_mFpPrev; s_mFpPrev = mFp;
    s_outPrev = outstanding; s_mOutPrev = mOut;
    std::fflush(stdout);
}

/* Hand a missed (or verify) asset to the writer; over the writer's RAM cap the caller writes it itself. */
void spillAndQueue(const Job& j, const uint8_t* asset, uint32_t len) {
    const uint64_t cap = loadSpillOn() ? std::max(writerCapBytes(), loadSpillCapBytes()) : writerCapBytes();   /* [LOADSPILL] */
    if (!spillHeld() && c_writerQBytes.load(std::memory_order_relaxed) + len > cap) {   /* held: on_create deferred the overflow */
        ++c_spillSync;                                   /* backpressure: write here, never drop */
        if (!g_dirsReady.load(std::memory_order_acquire)) {   /* [STARTUNLOCKED] the claimer's mkdir is still running */
            std::error_code ec;
            std::filesystem::create_directories(pendingDir(), ec);
        }
        std::vector<uint8_t> b(asset, asset + len);
        if (writeSpill(j, b)) { ++c_spilled; pushJob(j); }
        else if (t_spillRefused && parkOn(j)) parkSpill(SpillReq{j, std::move(b)});   /* [PARK] */
        else ++c_spillFail;
        return;
    }
    SpillReq r; r.job = j; r.bytes.assign(asset, asset + len);
    c_writerQBytes.fetch_add(len, std::memory_order_relaxed);
    { std::lock_guard<std::mutex> lk(g_wmu); g_wq.push_back(std::move(r)); }
    g_wcv.notify_one();
}

}  // namespace

bool curves_usable(const ladder::Header& h) { return curvesEnabled() && h.curveVersion == ladder::kCurveVersion; }

bool enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_LADDER");
        return !(e && e[0] == '0' && e[1] == '\0');   /* DEFAULT ON; OPENGIRL_LADDER=0 opts out */
    }();
    return on;
}

bool static_enabled() {   /* [STATIC lane M 10-07] the static class: DEFAULT ON; OPENGIRL_STATIC_LADDER=0 opts out */
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_STATIC_LADDER");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

bool create_enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_CREATE");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on && enabled() && tier() >= 0;
}
int tier() {
    static const int t = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_TIER");
        if (!e || !e[0]) return 0;
        const int v = std::atoi(e);
        return (v >= -1 && v <= 2) ? v : 0;
    }();
    return t;
}

uint64_t key_for_asset(const uint8_t* asset, uint32_t len) {
    return (asset && len) ? keyOf(fnv(asset, len), len) : 0;
}
bool blob_for_key(uint64_t key, std::vector<uint8_t>& blob) { return key != 0 && readBlob(key, blob); }

int prewarm_one(const uint8_t* asset, uint32_t len, bool force) {
    if (!asset || len == 0) return -1;
    const uint64_t ah = fnv(asset, len);
    const uint64_t key = keyOf(ah, len);
    std::error_code ec;
    std::filesystem::create_directories(cacheDir(), ec);
    uint32_t hybFlags = 0;
    if (!force && validEntry(key, ah, len, nullptr, nullptr, &hybFlags) && !hybStale(hybFlags)) {   /* [FF F7] a PREVIEW is rebuilt here */
        std::vector<uint8_t> b; ladder::View v;
        if (readBlob(key, b) && ladder::ladder_view(b.data(), b.size(), v, nullptr) &&
            ((v.costCurve && curves_usable(*v.hdr)) || !curvesEnabled() || v.hdr->nLevels <= 1)) return 1;
    }
    CpuMesh m;
    if (!decode_asset_to_cpu(asset, len, LOD_FIRST_AVAILABLE, -1, m) || !admitClass(m)) return 2;   /* [STATIC] */
    ladder::Ladder L; ladder::BuildInfo bi;
    PoolHybCheck chk;   /* (b1) the synchronous build: plan + walk on this thread, no preview */
    try { chk.pix = pixelService(); } catch (const std::exception&) { chk.pix = nullptr; }
    chk.tier = hybWalkTier();
    ladder::ladder_set_thread_hyb(&chk, chk.tier);
    struct HybScope { ~HybScope() { ladder::ladder_set_thread_hyb(nullptr, 1); } } hybScope;
    if (ladder::ladder_build(m, params(), L, &bi) != ladder::BUILD_OK) return 3;
    if (L.hdr.nLevels > 1 && curvesEnabled()) { ladder::CurveInfo ci; if (!ladder::ladder_cost_curve(L, ladder::CurveParams{}, &ci, &m)) return 4; }
    return writeEntry(key, ah, len, ladder::ladder_pack(L)) ? 0 : 5;
}

int f2_census_one(const uint8_t* asset, uint32_t len, ladder_pixgpu::BigCensus* out, uint32_t* srcTris, bool* rigged,
                  uint64_t* prepareUs) {
    if (!asset || len == 0 || !out) return -1;
    CpuMesh m;
    if (!decode_asset_to_cpu(asset, len, LOD_FIRST_AVAILABLE, -1, m)) return 2;
    const bool wasRigged = m.isRigged;
    /* the pool's own static wrap; a RIGGED mesh is measured even while kRiggedClass is off (a FUTURE price, labelled by the tool) */
    if (!m.isRigged) { if (!static_enabled()) return 2; wrapStaticAsOneJointRig(m); }
    ladder::HybBuild hb;
    hb.src = &m;
    ladder::BuildInfo bi;
    const auto t0 = std::chrono::steady_clock::now();
    if (ladder::ladder_hyb_prepare(m, params(), hb, &bi) != ladder::BUILD_OK) return 3;
    if (prepareUs) *prepareUs = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - t0).count();
    if (srcTris) *srcTris = hb.grid.nSrcTri;
    if (rigged) *rigged = wasRigged;
    return ladder_pixgpu::big_census(hb.grid, hb.rows.pxMesh, out) ? 0 : 4;
}

/* [N1] TEST ONLY (ladder_pool.h): the pool's own job path, synchronous, for ladder-pool-fail-unit. */
void test_set_fault(int kind) { g_testFault.store(kind, std::memory_order_relaxed); }
void test_set_start_delay_ms(int ms) { g_testStartDelayMs.store(std::max(0, ms), std::memory_order_relaxed); }   /* [STARTUNLOCKED] */
int  test_start_state() { return g_testStartState.load(std::memory_order_relaxed); }
int  test_live() { return g_live.load(); }
void test_set_start_fault(int kind) { g_testStartFault.store(kind, std::memory_order_relaxed); }                    /* [STARTUNLOCKED F2] */
void test_set_session_start_late(bool on) { g_testSessionLate.store(on, std::memory_order_relaxed); }             /* [STARTUNLOCKED F1] */
bool test_prepared() { return g_prepared.load(std::memory_order_acquire); }                                          /* [STARTUNLOCKED F1] */
bool test_start_result(int* spawned, int* givenBack, bool* mkdirThrew) {                                            /* [STARTUNLOCKED F3] */
    if (g_testStartState.load(std::memory_order_relaxed) != 2) return false;
    if (spawned) *spawned = g_testStartSpawned.load(std::memory_order_relaxed);
    if (givenBack) *givenBack = g_testStartGivenBack.load(std::memory_order_relaxed);
    if (mkdirThrew) *mkdirThrew = g_testStartMkdirThrew.load(std::memory_order_relaxed);
    return true;
}
void test_set_pixel_service(ladder_gpu::Service* s) { g_testPix.store(s, std::memory_order_relaxed); }
TestJob test_run_job(const uint8_t* asset, uint32_t len) {
    TestJob r;
    if (!asset || len == 0) return r;
    const uint64_t ah = fnv(asset, len);
    const uint64_t key = keyOf(ah, len);
    std::error_code ec;
    std::filesystem::create_directories(pendingDir(), ec);   /* startLocked's directories, without its threads */
    Job j; j.assetHash = ah; j.len = len;
    uint32_t hf = 0;
    if (validEntry(key, ah, len, nullptr, nullptr, &hf)) {     /* on_create's HIT arm: only a stale entry re-queues its walk */
        if (!hybStale(hf) || rewalkRefusedHere(key, ah, len, hf)) return r;   /* [REVIEW 10-18 (1)] the same predicate */
        j.rewalk = true; j.back = true;
    } else if (validNeg(key, ah, len)) {
        return r;                                              /* on_create's NEG arm: nothing queued */
    }
    if (!writeSpill(j, std::vector<uint8_t>(asset, asset + len))) return r;
    const uint64_t e0 = c_buildExc.load(), d0 = c_hybPreviewDropped.load(), g0 = c_negWritten.load();
    buildOne(j);
    r.ran = true;
    r.threw = c_buildExc.load() != e0;
    r.previewDropped = c_hybPreviewDropped.load() != d0;
    r.negWritten = c_negWritten.load() != g0;
    return r;
}
TestDisk test_disk(const uint8_t* asset, uint32_t len) {
    TestDisk d;
    if (!asset || len == 0) return d;
    const uint64_t ah = fnv(asset, len), key = keyOf(ah, len);
    d.entry = validEntry(key, ah, len, nullptr, nullptr, &d.hybFlags);
    d.neg = validNeg(key, ah, len);
    return d;
}
bool test_set_entry_flags(const uint8_t* asset, uint32_t len, uint32_t hybFlags) {
    if (!asset || len == 0) return false;
    const std::string p = pathFor(keyOf(fnv(asset, len), len), ".ldr");
    std::vector<uint8_t> f;
    {
        FILE* in = std::fopen(p.c_str(), "rb");
        if (!in) return false;
        uint8_t buf[65536]; size_t n;
        while ((n = std::fread(buf, 1, sizeof buf, in)) > 0) f.insert(f.end(), buf, buf + n);
        std::fclose(in);
    }
    if (f.size() < sizeof(FileHeader) + sizeof(ladder::Header)) return false;
    ladder::Header lh; std::memcpy(&lh, f.data() + sizeof(FileHeader), sizeof lh);
    lh.reserved[0] = hybFlags;
    std::memcpy(f.data() + sizeof(FileHeader), &lh, sizeof lh);
    FileHeader fh; std::memcpy(&fh, f.data(), sizeof fh);
    fh.blobHash = fnv(f.data() + sizeof fh, f.size() - sizeof fh);   /* the entry stays self-consistent */
    std::memcpy(f.data(), &fh, sizeof fh);
    FILE* out = std::fopen(p.c_str(), "wb");
    if (!out) return false;
    const bool ok = std::fwrite(f.data(), 1, f.size(), out) == f.size();
    std::fclose(out);
    return ok;
}

bool blob_for_asset(const uint8_t* asset, uint32_t len, std::vector<uint8_t>& blob) {
    blob.clear();
    if (!enabled() || !asset || len == 0) return false;
    const uint64_t ah = fnv(asset, len);
    const uint64_t key = keyOf(ah, len);
    return validEntry(key, ah, len, nullptr, nullptr) && readBlob(key, blob);
}

bool perm_for_asset(const uint8_t* asset, uint32_t len, uint32_t srcVerts,
                    std::vector<uint16_t>& perm, uint64_t& ladderHash, uint32_t& ladderVerts) {
    perm.clear(); ladderHash = 0; ladderVerts = 0;
    if (!create_enabled() || !asset || len == 0) return false;
    const uint64_t ah = fnv(asset, len);
    const uint64_t key = keyOf(ah, len);
    if (!validEntry(key, ah, len, nullptr, nullptr)) return false;
    std::vector<uint8_t> blob;
    if (!readBlob(key, blob)) return false;
    ladder::View v;
    if (!ladder::ladder_view(blob.data(), blob.size(), v, nullptr) || v.hdr->srcVerts != srcVerts || !v.perm) return false;
    perm.assign(v.perm, v.perm + v.hdr->srcVerts);
    ladderHash = v.hdr->ladderHash;
    ladderVerts = v.hdr->ladderVerts;
    return true;
}

bool hot_enabled() {   /* [M10] */
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_HOT"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}
void drain_done(std::vector<uint64_t>& ok, std::vector<uint64_t>& dead) {   /* [M10] render thread */
    const auto w0 = std::chrono::steady_clock::now();
    std::lock_guard<std::mutex> lk(g_doneMu);
    ladder_rt_lock_wait_note(w0);                                /* [M6g] RT witness */
    ok.insert(ok.end(), g_doneOk.begin(), g_doneOk.end());
    dead.insert(dead.end(), g_doneDead.begin(), g_doneDead.end());
    g_doneOk.clear(); g_doneDead.clear();
}

bool on_create(const uint8_t* asset, uint32_t len, const CpuMesh& high, std::vector<uint8_t>* hitBlob, uint64_t* keyOut) {
    if (hitBlob) hitBlob->clear();
    if (keyOut) *keyOut = 0;
    if (!enabled() || g_shutdown.load() || !asset || len == 0 || !class_on(high.isRigged)) return false;   /* [STATIC] */
    if (srcVertCount(high) < 4 || srcVertCount(high) > 65535u || high.idx.size() < 3) return false;   /* R1 refusals */
    if (ladder::ladder_src_refused((uint32_t)srcVertCount(high), (uint64_t)high.idx.size())) return false;   /* [fix #2 C#5] hostile / oversized */
    ++c_lookups;
    const uint64_t ah = fnv(asset, len);
    const uint64_t key = keyOf(ah, len);
    if (keyOut) *keyOut = key;
    StartPlan start;   /* [STARTUNLOCKED] */
    {
        std::lock_guard<std::mutex> lk(g_mu);
        start = startLocked();   /* phase A, O(1) */
        if (start.claim && !startUnlockedOn()) startSpawn(start, true);   /* opt-out: the directories + spawns under g_mu, as before */
        g_wantedKeys.insert(key);   /* [LADDER-LOAD] */
    }
    if (start.claim) {   /* default ON: phase B off g_mu; only this decode worker waits on the disk */
        if (startUnlockedOn()) startSpawn(start, false);
        printStart(start);
    }
    uint64_t lhash = 0;
    uint32_t hybFlags = 0;
    if (validEntry(key, ah, len, &high, &lhash, &hybFlags)) {
        touchEntry(key);                                      /* [M6l] LRU by last use */
        if (hitBlob && !readBlob(key, *hitBlob)) ++c_hitBad;   /* [R3] torn payload: create HIGH this time */
        const uint64_t n = ++c_hit;
        if (n <= 16 || (n % 256) == 0 || og_getenv("OPENGIRL_LADDER_HITLOG")) {
            std::fprintf(stdout, "[LADDER-HIT] n=%llu key=%016llx ladderHash=%016llx srcV=%zu\n",
                         (unsigned long long)n, (unsigned long long)key, (unsigned long long)lhash, srcVertCount(high));
            std::fflush(stdout);
        }
        static const bool verifyOn = [] { const char* e = og_getenv("OPENGIRL_LADDER_VERIFY"); return e && e[0] == '1' && e[1] == '\0'; }();
        if (verifyOn && !hybStale(hybFlags)) {   /* [FF F7] a PREVIEW never equals its rebuild (the final): re-walked below, not verified */
            bool fresh;
            { std::lock_guard<std::mutex> lk(g_mu); fresh = g_seen.insert(assetKey(ah, len)).second; }
            if (fresh) {
                Job j; j.assetHash = ah; j.len = len; j.verify = true; j.expectHash = lhash;
                ++c_verifyQueued;
                spillAndQueue(j, asset, len);
            }
        } else if (hybStale(hybFlags)) {   /* (b1) B+: served now, its walk re-queued on the BACK queue (paced), once per session */
            bool fresh;
            { std::lock_guard<std::mutex> lk(g_mu); fresh = g_seen.insert(assetKey(ah, len)).second; }
            if (fresh && rewalkRefusedHere(key, ah, len, hybFlags)) { ++c_rewalkNegSkip; fresh = false; }   /* [REVIEW 10-18 (1)] */
            if (fresh) {
                Job j; j.assetHash = ah; j.len = len; j.rewalk = true; j.back = true; j.srcT = (uint32_t)(high.idx.size() / 3);
                ++c_hybRewalk;
                spillAndQueue(j, asset, len);
            }
        }
        return true;
    }
    {
        std::error_code ec;   /* the non-throwing overload: a lookup on a decode worker must never throw */
        if (std::filesystem::exists(pathFor(key, ".ldr"), ec)) ++c_hitBad;   /* present but not valid for this HIGH: rebuild */
    }
    if (validNeg(key, ah, len)) {   /* [NEG] refused / undecodable under this operator: HIGH, no key, nothing queued */
        c_negHits.fetch_add(1, std::memory_order_relaxed);
        if (keyOut) *keyOut = 0;    /* no pending hot-attach entry: no ladder will ever be reported for it */
        return false;
    }
    const uint32_t srcT = (uint32_t)(high.idx.size() / 3);
    {
        bool promoted = false;
        {
            std::lock_guard<std::mutex> lk(g_mu);
            if (!g_seen.insert(assetKey(ah, len)).second) {   /* one build per asset per session */
                ++c_dupe;
                /* [LOAD] a dupe waiting on the BACK queue (a resumed spill of an earlier session, or demoted at a TP) is
                 * this scene's wanted set again: it moves to the front, so the load window builds it and L1 waits for it. */
                for (auto it = g_qBack.begin(); it != g_qBack.end(); ++it)
                    if (it->assetHash == ah && it->len == len) {
                        Job p = *it; p.back = false; p.srcT = srcT;
                        g_qBack.erase(it); g_q.push_back(p); promoted = true; ++c_promoted;
                        break;
                    }
                if (!promoted) return false;
            }
        }
        if (promoted) { g_cv.notify_one(); return false; }
    }
    if (spillHeld() && c_writerQBytes.load(std::memory_order_relaxed) + len > loadSpillCapBytes()) {   /* [LOADSPILL] defer */
        { std::lock_guard<std::mutex> lk(g_mu); g_seen.erase(assetKey(ah, len)); }   /* re-offered on a later create */
        c_spillDeferred.fetch_add(1, std::memory_order_relaxed);
        c_spillDeferredBytes.fetch_add(len, std::memory_order_relaxed);
        if (keyOut) *keyOut = 0;    /* no pending key: nothing is built for it this time (as the NEG path) */
        return false;
    }
    Job j; j.assetHash = ah; j.len = len; j.srcT = srcT;
    ++c_queued;
    spillAndQueue(j, asset, len);
    return false;
}

namespace {
std::atomic<uint32_t> g_pW{0}, g_pH{0}, g_rH{0};
std::atomic<bool>     g_rcas{false};
std::atomic<float>    g_projYY{0.0f};
}
void set_pressure(int tier) {   /* [M7] */
    const int was = g_pressureTier.exchange(tier, std::memory_order_relaxed);
    if (was != tier) g_cv.notify_all();
    if (tier >= 1 && was < 1) ladder_gpu::request_trim();   /* [fix #2 B3] atlas pressure: give the builder arena's VRAM back */
}

namespace { std::atomic<int> g_userTier{1}; }   /* [M8] MEDIUM (the default, 10-14) until the viewer's preference arrives */
void set_user_tier(int tier) { g_userTier.store(std::min(2, std::max(-1, tier)), std::memory_order_relaxed); }
int  user_tier() { return g_userTier.load(std::memory_order_relaxed); }
/* [DORMANT lane M 10-06] while the effective tier is 0 (user tier FAITHFUL/OFF and no atlas pressure) a cache hit is NOT
 * created from its ladder: the ladder's level-0 vertex order costs GPU time in the skinned passes (SELFIX BoxName block: skinned
 * gbuffer +1.76 ms, shadow +0.75 ms, fence latency +7.7 ms, palette push waiting +4.6 ms vs no ladder) and at effTier 0 the
 * selector draws level 0 everywhere anyway. The mesh is created as HIGH with its cache key (the M10 pending path) and the
 * key is reported ready, so the hot attach brings the ladder in place the moment a pressure tier arms it. Default ON;
 * OPENGIRL_LADDER_DORMANT=0 = the eager create (every hit from its ladder). Any thread. */
bool dormant() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_DORMANT"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    /* [S5 lane M 10-07] DORMANT at EVERY tier: an eager create built the mesh from its ladder WITH both band lanes, outside any
     * budget (TestVenue BoxName MEDIUM legs: 3,442 eager creates, lane IB ~40 MB, index atlas 354/376 MB -> TIER 2 -> protected
     * arrivals deferred). Every hit is now created HIGH with its key; the hot attach brings the ladder in, and lanes come only
     * through the budgeted lane attach (draw_builder.cpp, kLaneCapIdxP / kLaneShedIdxP). */
    return on;
}
void note_ready(uint64_t key) { if (key) noteDone(key, true); }   /* [DORMANT] a cached ladder is ready for the hot attach */
void note_restore() { g_restoreNs.store(steadyNs(), std::memory_order_relaxed); }   /* [BUDGET] renderer saw a restore */
int  slack_in_flight() { return g_slackInFlight.load(std::memory_order_relaxed); }     /* [BUDGET] */
bool own_window_hidden() {   /* [RESTORE-VIS] the own WORLD window (class OpenGirlWorld, this pid), cached whatever its state */
    static HWND s_world = nullptr;   /* render thread only */
    if (!s_world || !IsWindow(s_world)) {
        s_world = nullptr;
        const DWORD me = GetCurrentProcessId();
        for (HWND w = FindWindowExW(nullptr, nullptr, L"OpenGirlWorld", nullptr); w; w = FindWindowExW(nullptr, w, L"OpenGirlWorld", nullptr)) {
            DWORD pid = 0; GetWindowThreadProcessId(w, &pid);
            if (pid == me) { s_world = w; break; }
        }
        if (!s_world) return false;
    }
    return IsIconic(s_world) != 0 || IsWindowVisible(s_world) == 0;
}

void set_present(uint32_t presentW, uint32_t presentH, uint32_t renderH, bool rcas, float projYY) {
    g_pW.store(presentW, std::memory_order_relaxed); g_pH.store(presentH, std::memory_order_relaxed);
    g_rH.store(renderH, std::memory_order_relaxed); g_rcas.store(rcas, std::memory_order_relaxed);
    g_projYY.store(projYY, std::memory_order_relaxed);
}
PresentState present() {
    PresentState p;
    p.presentW = g_pW.load(std::memory_order_relaxed); p.presentH = g_pH.load(std::memory_order_relaxed);
    p.renderH = g_rH.load(std::memory_order_relaxed); p.rcas = g_rcas.load(std::memory_order_relaxed);
    p.projYY = g_projYY.load(std::memory_order_relaxed);
    return p;
}
static double budgetFrac() {
    static const double f = [] {
        const char* e = og_getenv("OPENGIRL_LADDER_BUDGET_FRAC");
        if (!e || !e[0]) return 5.0e-5;                 /* the owner's FAITHFUL: 0.005 % of the output pixels */
        const double v = std::atof(e);
        return (v >= 0.0 && v <= 0.01) ? v : 5.0e-5;
    }();
    return f;
}
uint32_t frame_budget_px() {
    const PresentState p = present();
    if (!create_enabled() || p.presentW == 0 || p.presentH == 0) return 0;
    return ladder::ladder_frame_budget_px(p.presentW, p.presentH, budgetFrac());
}
const char* selector_budget_note() {
    static thread_local char buf[64];
    const PresentState p = present();
    std::snprintf(buf, sizeof(buf), "%u@%ux%u/r%u%s", frame_budget_px(), p.presentW, p.presentH, p.renderH, p.rcas ? "/RCAS" : "");
    return buf;
}

/* [MB1, THROWAWAY: merge-chore delete] per-frame build-in-flight label for the PRICE row and its controls. One line per change:
 * [LADVIS] f=<frame> busy=<0|1> ph=<0|1>. busy = a D1 build ran during this frame; ph = a phantom 10 % clock (341 of every
 * 3410 ms, no build) = the OFF leg's null label. OPENGIRL_LADDER_VIS_NEGMS=<ms> (NEGCTL P only, default 0) spins the render
 * thread that many ms on every busy frame. Render thread (called from tick). */
void visFrame(uint32_t frame) {
    static const int negMs = [] { const char* e = og_getenv("OPENGIRL_LADDER_VIS_NEGMS"); return (e && e[0]) ? std::max(0, std::min(50, std::atoi(e))) : 0; }();
    static int s_busy = -1, s_ph = -1;
    const int busy = (g_visInFlight.load(std::memory_order_relaxed) | g_visSticky.exchange(0, std::memory_order_relaxed)) ? 1 : 0;
    const auto now = std::chrono::steady_clock::now();
    const long long ms = (long long)std::chrono::duration_cast<std::chrono::milliseconds>(now.time_since_epoch()).count();
    const int ph = (ms % 3410) < 341 ? 1 : 0;
    if (busy != s_busy || ph != s_ph) {
        std::fprintf(stdout, "[LADVIS] f=%u busy=%d ph=%d\n", frame, busy, ph);
        s_busy = busy; s_ph = ph;
    }
    if (negMs > 0 && busy) {
        const auto until = now + std::chrono::milliseconds(negMs);
        while (std::chrono::steady_clock::now() < until) {}
    }
}

void tick(uint32_t frame) {
    loadFrame(frame);  /* [LADDER-LOAD] before the enabled() early-out: arm A (OPENGIRL_LADDER=0) prints it too */
    tokFrame(frame);   /* [P1b] the CPU-token controller (PIN_RENDER; returns at once until the pool has started) */
    visFrame(frame);   /* [MB1, THROWAWAY] */
    /* ELAPSED, not modulo: the refeed does not see every frame number (lane M 10-02, dcS1 printed f600 and f1800 only) */
    static uint32_t s_last = 0;
    if (!enabled() || frame == 0 || frame - s_last < 600u) return;
    s_last = frame;
    printSum(frame, "tick");
}

uint64_t built_count() { return c_built.load(std::memory_order_relaxed); }   /* [M6g] */
int active_builders() { return activeNow(); }
uint32_t page_faults() {
    PROCESS_MEMORY_COUNTERS pmc; pmc.cb = sizeof(pmc);
    return GetProcessMemoryInfo(GetCurrentProcess(), &pmc, sizeof(pmc)) ? (uint32_t)pmc.PageFaultCount : 0u;
}
void note_load_start() {   /* [LOAD-WINDOW] */
    g_tpStatic.store(false, std::memory_order_relaxed);   /* [TPMIN] before the req, so no probe after a TP sees the old scene's latch */
    g_loadStartReq.store(true);
}
void tp_probe(uint32_t* out4) {   /* [TPMIN] */
    if (!out4) return;
    out4[0] = g_tpStatic.load(std::memory_order_relaxed) ? 1u : 0u;
    out4[1] = g_tpOut.load(std::memory_order_relaxed);
    out4[2] = g_tpFp.load(std::memory_order_relaxed);
    out4[3] = g_tpResDrop.load(std::memory_order_relaxed);
}
uint64_t disk_ldr_bytes(bool* outPrepared) {   /* [DISKCAP-SCOPE 2026-11-25] read-only: g_ldrBytes + g_prepared */
    const bool prepared = g_prepared.load(std::memory_order_acquire);
    if (outPrepared) *outPrepared = prepared;
    return g_ldrBytes.load(std::memory_order_relaxed);
}
bool far_first_on() { return farFirstOn(); }   /* [FARFIRST] */
uint32_t far_epoch() { return g_farEpoch.load(std::memory_order_relaxed); }
float demand_weight(float v) {   /* [RANK] the fraction of a mesh's tris an instance at v removes (estimate, see takeJob) */
    const float d0 = farD0();
    return (std::isfinite(d0) && d0 > 0.0f && v > d0) ? 1.0f - d0 / v : 0.0f;
}
void note_far(const uint64_t* keys, const float* v, uint32_t n, const float* vPrev) {
    if (!farFirstOn() || !keys || !v || n == 0) return;
    {
        std::lock_guard<std::mutex> lk(g_mu);
        for (uint32_t i = 0; i < n; ++i) {
            if (!keys[i] || !(v[i] >= 0.0f)) continue;
            const auto r = g_farV.emplace(keys[i], v[i]);
            if (!r.second && v[i] > r.first->second) r.first->second = v[i];
            /* [RANK] one instance's report: a re-report (vPrev > 0, the same instance's v grew) replaces its old weight */
            const float p = (vPrev && vPrev[i] > 0.0f) ? demand_weight(vPrev[i]) : 0.0f;
            float& w = g_farW[keys[i]];
            w = std::max(0.0f, w + demand_weight(v[i]) - p);
        }
    }
    c_farNoted.fetch_add(n, std::memory_order_relaxed);
}
void note_demand(const uint64_t* keys, const float* w, uint32_t n) {   /* [RANK] lane M's rigged demand: SET semantics */
    if (!farFirstOn() || !keys || !w || n == 0) return;
    std::lock_guard<std::mutex> lk(g_mu);
    for (uint32_t i = 0; i < n; ++i)
        if (keys[i] && w[i] >= 0.0f && std::isfinite(w[i])) g_farW[keys[i]] = w[i];
}
void set_load_window_hook(void (*fn)(bool)) { g_loadWinHook.store(fn); }
bool load_window() { return g_loadWin.load(); }
bool after_load_on() { return afterLoadOn(); }
void note_avatar_census(uint64_t frame, uint32_t v2waiting) {   /* [AFTERLOAD] render thread: engine_avatar_wait, per census */
    (void)frame;
    g_censusV2.store(v2waiting, std::memory_order_relaxed);
    g_censusStreak.store(v2waiting == 0 ? g_censusStreak.load(std::memory_order_relaxed) + 1 : 0, std::memory_order_relaxed);
    g_censusSeq.fetch_add(1, std::memory_order_relaxed);
}
void note_load_gate(uint64_t frame, bool holds) {   /* [AFTERLOAD fix 1] render thread: engine_avatar_wait, per census */
    (void)frame;
    if (holds) g_gateHolds.fetch_add(1, std::memory_order_relaxed);
}
void note_swap(bool toLane) {   /* [AFTERLOAD] render thread: the static selector changed an instance's drawn lane */
    const bool win = g_loadWin.load(std::memory_order_relaxed);
    if (toLane) { c_swaps.fetch_add(1, std::memory_order_relaxed); if (win) c_swapsInWin.fetch_add(1, std::memory_order_relaxed); }
    else { c_refines.fetch_add(1, std::memory_order_relaxed); if (win) c_refinesInWin.fetch_add(1, std::memory_order_relaxed); }
}
double qpc_ms() {   /* [LADDER-LOAD] */
    LARGE_INTEGER qf, qc;
    QueryPerformanceFrequency(&qf); QueryPerformanceCounter(&qc);
    return qf.QuadPart ? (double)qc.QuadPart * 1000.0 / (double)qf.QuadPart : 0.0;
}
void mem_witness(uint32_t* availMB, double* commitMB) {
    const MemSnap s = memSnap();
    if (availMB) *availMB = s.availMB;
    if (commitMB) *commitMB = s.commitMB;
}
bool trim_enabled() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_LADDER_TRIM"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    return on;
}

void print_summary(const char* when) { printSum(0, when); }

void shutdown() {
    if (!enabled() || g_shutdown.exchange(true)) return;
    {
        std::lock_guard<std::mutex> lk(g_mu);
        g_stop.store(true);
        g_q.clear();                 /* queued KEYS only: their spills stay on disk and resume next session */
        g_qBack.clear();
    }
    g_cv.notify_all();
    g_cpuGate.close();               /* [P1b] builders waiting for a token return now (no pool lock held here) */
    g_wcv.notify_all();              /* the writer drains what it holds, then exits */
    {   /* wait for in-flight builds and the writer (bounded: never hang shutdown on a pathological mesh) */
        std::unique_lock<std::mutex> lk(g_mu);
        g_cv.wait_for(lk, std::chrono::seconds(5), [] { return g_live.load() == 0; });
    }
    { std::lock_guard<std::mutex> lk(g_wmu); c_lostAtShutdown.store(g_wq.size() + g_wParked.size()); }   /* re-offered on a later create; [PARK] parked RAM spills too (parked finals keep their spills: resumed next session) */
    tokSummary(0, "shutdown");       /* [P1b] */
    printSum(0, "shutdown");
    loadSpillLine(0, "shutdown");   /* [LOADSPILL] */
    size_t nW = 0;   /* [fix 2] the saving/cost rank's witness: the edge lines print rankTaken only when the window opens or
                      * closes, before the after-load builder has taken a job (cold gate 10-15 read rankTaken 0 at every edge) */
    { std::lock_guard<std::mutex> lk(g_mu); for (const auto& kv : g_farW) if (kv.second > 0.0f) ++nW; }
    std::fprintf(stdout, "[LADDER-FARFIRST] f=0 qpcMs=%.1f on=%d ep=%u keys=%zu noted=%llu takenFar=%llu takenNear=%llu rankTaken=%llu"
                         " wKeys=%zu shutdown\n",
                 qpc_ms(), farFirstOn() ? 1 : 0, g_farEpoch.load(), g_farV.size(), (unsigned long long)c_farNoted.load(),
                 (unsigned long long)c_farTaken.load(), (unsigned long long)c_nearTaken.load(), (unsigned long long)c_rankTaken.load(), nW);
    std::fflush(stdout);
}

}  // namespace ladder_pool
