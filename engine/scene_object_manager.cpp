/* scene_object_manager.cpp — C++ scene graph implementation.
 *
 * Owns all scene objects in an unordered_map. Haskell writes via FFI
 * on the UDP thread, reads via FFI on the render thread. Zero GC pressure.
 *
 * Thread safety: std::shared_mutex (shared for reads, exclusive for writes).
 */
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "legacy_reference_index.h"
#include "scene_object_manager.h"
#include "scene_resolve.h"
#include "camera_probe_math.h"

#include <unordered_map>
#include <unordered_set>
#include <array>
#include <set>
#include <vector>
#include <shared_mutex>
#include <atomic>
#include <cstring>
#include <cmath>
#include <algorithm>
#include <chrono>
#include <mutex>
#include <thread>
#include <cstdlib>
#include <string>
#include <cstdio>
#include <cstddef>
#include <functional>
#include <map>
#include "evict_stage.h"
#include "job_system.h"   /* L2-R2: job_parallel_for for the sharded lanes */
#include "scene_gen.h"    /* lane A rung #2: [SCENE-COPY] witness + XformRec mirror */
#include "thread_ledger.h"
#include "tel_phase.h"
#include <intrin.h>       /* __rdtsc for the witness */

/* [FRUSTQ]-decomposition probe (2026-07-06): split getNearbyObjects into the
 * shared-lock WAIT vs the three body phases (root scan / recursive child
 * traversal — which re-scans ALL objects once per child-depth level / output
 * copy). Consumers today all run on the render thread (frameNearbyEnsure C1/C2/C3
 * + the OpenGirl mirror fetch); plain non-atomic accumulators — diagnostic only.
 * Read-and-reset via scene_get_nearby_perf (printed on the [FRUSTQ] window).
 * ⚠ THREADING TRAP: getNearbyObjects takes a shared_lock (designed for concurrent
 * readers). The FIRST worker-thread caller (Path-B threading roadmap) turns these
 * into a C++ data race (UB on paper; torn diagnostics in practice, cannot crash).
 * Make them std::atomic<> with memory_order_relaxed before any such caller lands. */
static double   g_nearbyLockWaitTotMs = 0.0;
static double   g_nearbyLockWaitMaxMs = 0.0;
static double   g_nearbyP1TotMs = 0.0;   /* root distance scan (full _objects walk) */
static double   g_nearbyP2TotMs = 0.0;   /* child traversal (full walk × depth)     */
static double   g_nearbyP3TotMs = 0.0;   /* output struct copy                       */
static double   g_nearbyBodyMaxMs = 0.0;
static uint32_t g_nearbyCalls = 0;

/* ══ M1 (arc1e 2026-08-10): per-site _mutex acquisition census. Contract + cost note live
 * in the header next to the SceneLockSite enum. Atomic because H1 lets job-pool workers
 * take the read lock; relaxed because this is a counter, not a synchroniser. ══ */
static std::atomic<uint64_t> g_sclAcq[SCENE_LOCK_SITE_COUNT];
static thread_local uint32_t t_sclSite = SCENE_LOCK_SITE_OTHER;
static inline void sclBump(uint32_t dflt) {
    const uint32_t s = t_sclSite ? t_sclSite : dflt;
    g_sclAcq[s].fetch_add(1, std::memory_order_relaxed);
}

/* ══ Lane A rung #2 step 0 (2026-09-24): [SCENE-COPY] witness. Contract in scene_gen.h.
 * Counters are PER THREAD (one block per thread, registered once; single writer, so an add is a
 * plain load+store with no lock prefix and no line bouncing) and summed by the window print.
 * Attributed to (site, the calling thread's role at the time of the copy). `cyc` is TSC around
 * the accessor body (lock + find + copy) — what the site pays. Per-row accessors (getObject,
 * getXform) time 1 call in 16 and scale by 16, so the per-call tax is a counter bump. ══ */
struct ScThreadBlock {
    std::atomic<uint64_t> rows[SC_SITE_COUNT][SCR_COUNT];
    std::atomic<uint64_t> bytes[SC_SITE_COUNT][SCR_COUNT];
    std::atomic<uint64_t> cyc[SC_SITE_COUNT][SCR_COUNT];
    std::atomic<uint64_t> xf[SC_SITE_COUNT][SCR_COUNT];            /* mirror-served rows */
    uint32_t sampleTick = 0;
};
static std::mutex g_scRegMu;
static std::vector<ScThreadBlock*> g_scReg;                          /* never shrinks (threads are pooled) */
static thread_local ScThreadBlock* t_scBlock = nullptr;
static thread_local uint32_t t_scSite = 0;                          /* 0 = accessor default */
static ScThreadBlock& scBlock() {
    if (!t_scBlock) {
        ScThreadBlock* b = new ScThreadBlock();
        for (uint32_t s = 0; s < SC_SITE_COUNT; ++s)
            for (uint32_t r = 0; r < SCR_COUNT; ++r) {
                b->rows[s][r].store(0, std::memory_order_relaxed); b->bytes[s][r].store(0, std::memory_order_relaxed);
                b->cyc[s][r].store(0, std::memory_order_relaxed);  b->xf[s][r].store(0, std::memory_order_relaxed);
            }
        std::lock_guard<std::mutex> g(g_scRegMu);
        g_scReg.push_back(b);
        t_scBlock = b;
    }
    return *t_scBlock;
}
static inline void scAdd(std::atomic<uint64_t>& c, uint64_t v) {
    c.store(c.load(std::memory_order_relaxed) + v, std::memory_order_relaxed);   /* single writer */
}
/* 1-in-16 timing sample for per-row accessors; returns the scale (16) or 0 (not sampled). */
static inline uint32_t scSampleScale() { return ((++scBlock().sampleTick) & 15u) == 0u ? 16u : 0u; }

uint32_t sceneCopyThreadRole() {
    const uint32_t r = ThreadLedger_ThisThreadRole();
    return r < SCR_COUNT ? r : (uint32_t)SCR_OTHER;
}
uint32_t sceneCopySiteSet(uint32_t site) {
    const uint32_t prev = t_scSite;
    t_scSite = site < SC_SITE_COUNT ? site : 0u;
    return prev;
}
static inline uint32_t scSiteOr(uint32_t dflt) { return t_scSite ? t_scSite : dflt; }
static inline uint64_t scTsc() { return __rdtsc(); }
void sceneCopyNote(uint32_t site, uint64_t rows, uint64_t bytes, uint64_t cycles) {
    if (site >= SC_SITE_COUNT || rows == 0) return;
    const uint32_t r = sceneCopyThreadRole();
    ScThreadBlock& b = scBlock();
    scAdd(b.rows[site][r], rows);
    scAdd(b.bytes[site][r], bytes);
    if (cycles) scAdd(b.cyc[site][r], cycles);
}
static inline void sceneXformNote(uint32_t site, uint64_t rows, uint64_t cycles) {
    if (site >= SC_SITE_COUNT) return;
    const uint32_t r = sceneCopyThreadRole();
    ScThreadBlock& b = scBlock();
    scAdd(b.xf[site][r], rows);
    if (cycles) scAdd(b.cyc[site][r], cycles);
}
/* Window-print reader: totals over every thread's block (relaxed loads of single-writer counters). */
struct ScTotals { uint64_t rows[SC_SITE_COUNT][SCR_COUNT], bytes[SC_SITE_COUNT][SCR_COUNT],
                  cyc[SC_SITE_COUNT][SCR_COUNT], xf[SC_SITE_COUNT][SCR_COUNT]; };
static void scSnapshot(ScTotals& t) {
    std::memset(&t, 0, sizeof(t));
    std::lock_guard<std::mutex> g(g_scRegMu);
    for (const ScThreadBlock* b : g_scReg)
        for (uint32_t s = 0; s < SC_SITE_COUNT; ++s)
            for (uint32_t r = 0; r < SCR_COUNT; ++r) {
                t.rows[s][r] += b->rows[s][r].load(std::memory_order_relaxed);
                t.bytes[s][r] += b->bytes[s][r].load(std::memory_order_relaxed);
                t.cyc[s][r] += b->cyc[s][r].load(std::memory_order_relaxed);
                t.xf[s][r] += b->xf[s][r].load(std::memory_order_relaxed);
            }
}

/* Opt-outs, read once. OPENGIRL_SCENE_GEN=0 turns the whole rung off (no mirror, no stamps);
 * OPENGIRL_SCENE_GEN_XFORM=0 turns off the mirror and its readers. */
static bool sgEnvOff(const char* name) {
    const char* e = og_getenv(name);
    return e && (e[0] == '0' || std::strcmp(e, "false") == 0);
}
static bool sgEnvOn(const char* name) {
    const char* e = og_getenv(name);
    return e && *e && e[0] != '0' && std::strcmp(e, "false") != 0;
}
static bool sceneGenEnabled() {
    static const bool on = !sgEnvOff("OPENGIRL_SCENE_GEN");
    return on;
}
bool sceneXformEnabled() {
    static const bool on = sceneGenEnabled() && !sgEnvOff("OPENGIRL_SCENE_GEN_XFORM");
    return on;
}
static bool sceneGenOracle() {
    static const bool on = sceneGenEnabled() && sgEnvOn("OPENGIRL_SCENE_GEN_ORACLE");
    return on;
}
static bool sceneGenNegctl() {
    static const bool on = sceneGenEnabled() && sgEnvOn("OPENGIRL_SCENE_GEN_NEGCTL");
    return on;
}
static uint64_t sceneGenNegctlAt() {
    static const uint64_t n = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_SCENE_GEN_NEGCTL_AT");
        const unsigned long long v = e ? std::strtoull(e, nullptr, 10) : 0ull;
        return v ? (uint64_t)v : 2000ull;
    }();
    return n;
}
/* Oracle tallies (relaxed; read by the window print). */
static std::atomic<uint64_t> g_sgoReadCmp{0}, g_sgoReadMism{0};         /* per mirror read   */
static std::atomic<uint64_t> g_sgoAuditRows{0}, g_sgoAuditMism{0};      /* full mirror audit */
static std::atomic<uint64_t> g_sgoAuditExtra{0}, g_sgoAuditMissing{0};  /* presence          */
static std::atomic<uint64_t> g_sgoStampCmp{0}, g_sgoStampMism{0};       /* stamps vs rings   */
static std::atomic<uint64_t> g_sgoAudits{0};
static std::atomic<uint32_t> g_sgNegctlVictim{0};                       /* 0 = not chosen    */
static std::atomic<uint64_t> g_sgNegctlSkips{0};
/* Steps 2-3 (C3 content cache, C1 copy-on-write): switches + oracle tallies. */
bool sceneGenC3Enabled() {
    static const bool on = sceneGenEnabled() && !sgEnvOff("OPENGIRL_SCENE_GEN_C3");
    return on;
}
bool sceneGenC1Enabled() {
    static const bool on = sceneGenEnabled() && !sgEnvOff("OPENGIRL_SCENE_GEN_C1");
    return on;
}
static bool sceneGenC3Negctl() {
    static const bool on = sceneGenEnabled() && sgEnvOn("OPENGIRL_SCENE_GEN_C3_NEGCTL");
    return on;
}
bool sceneGenC1Negctl() {
    static const bool on = sceneGenEnabled() && sgEnvOn("OPENGIRL_SCENE_GEN_C1_NEGCTL");
    return on;
}
bool sceneGenOracleOn() { return sceneGenOracle(); }
static std::atomic<uint64_t> g_sgoC3Cmp{0}, g_sgoC3Mism{0};   /* cache hits vs live rows */
static std::atomic<uint64_t> g_sgoC1Cmp{0}, g_sgoC1Mism{0};   /* aliased C1 iterations   */
void sceneGenC1OracleNote(uint64_t cmp, uint64_t mism) {
    if (cmp) g_sgoC1Cmp.fetch_add(cmp, std::memory_order_relaxed);
    if (mism) g_sgoC1Mism.fetch_add(mism, std::memory_order_relaxed);
}

/* ---- Static assertions on packed struct sizes ---- */
static_assert(sizeof(CTextureEntry) == 74, "CTextureEntry packed size must be 74");
static_assert(sizeof(CVolumeParams) == 23, "CVolumeParams packed size must be 23");
static_assert(sizeof(CAvatarRoot) == 49, "CAvatarRoot packed size must be 49 (Haskell Storable mirrors these offsets)");
/* CSceneObject size computed from field layout — verified at bottom of file */

/* ---- Internal manager ---- */

static constexpr uint8_t PCODE_PRIM   = 9;
static constexpr uint8_t PCODE_AVATAR = 47;
// Public SL ObjectUpdate UpdateFlags / LSL STATUS_PHANTOM: bit 10, NOT bit 4.
static constexpr uint32_t SL_FLAGS_PHANTOM = 0x00000400u;
static std::atomic<float> g_cameraProbeDrawDistance{32.f};
static_assert(sizeof(CameraProbeParams) == 24 && alignof(CameraProbeParams) == 4);
static_assert(offsetof(CameraProbeParams, sizeMetric) == 12 &&
              offsetof(CameraProbeParams, ownAvatarLid) == 16 &&
              offsetof(CameraProbeParams, flags) == 20);
static_assert(sizeof(CameraProbeResult) == 36 && alignof(CameraProbeResult) == 4);
static_assert(offsetof(CameraProbeResult, hitPointX) == 4 &&
              offsetof(CameraProbeResult, hitNormalX) == 16 &&
              offsetof(CameraProbeResult, hitLocalId) == 28 &&
              offsetof(CameraProbeResult, hit) == 32 &&
              offsetof(CameraProbeResult, originInside) == 33);

/* ==========================================================================
 * L2-R2: POD tier for the sharded palPre + spinner lanes. Deliberately tiny
 * (12 B) — this is what the parallel walks touch, so the whole 16.5k-row
 * snapshot is ~200 KB and stays cache-resident. Every field is a membership
 * DECISION input; nothing here is a value the consumers read back.
 * ========================================================================== */
/* L2-R3: what the mirror keeps per row. `angNz` and `isSelf` are GONE:
 *   angNz  - the caller now sends only the angVel-nonzero lids as BFS roots, so
 *            the engine never forms an angVel verdict at all (R2's provenance
 *            fix, in its strongest possible form).
 *   isSelf - derived from fullId, which is the ONE field a quiet same-lid
 *            replace can change without bumping _structGen. Mirroring it would
 *            be a stale-identity hole, and its provenance was wrong anyway (the
 *            Haskell predicate reads the BUNDLE'S fullId, not the store's). The
 *            caller now drops self from the ~800-element output itself.
 * What survives is exactly the set of fields the engine's own mutation sites
 * classify as STRUCTURAL, which is what makes _structGen a sound mirror key. */
struct LaneRow {
    uint32_t lid;
    uint32_t parentId;
    uint8_t  pcode;
};

/* Lane shard count. Sharding is over SHARD INDICES (parresolve shape), so this
 * is the dial. OPENGIRL_L2R2_LANES=0 forces the serial arm (the A/B lever and
 * the oracle's reference); OPENGIRL_L2R2_SHARDS=<n> overrides, clamped to 64.
 * Default is pool_sizing().laneShards (C3, 2026-08-13) — identical to the old
 * local clamp(hw-2,2,8) on every box with <=8 physical cores, and it scales with
 * the job pool above that instead of freezing at 8. The two env overrides above
 * still outrank it. */
static uint32_t laneShards() {
    static uint32_t s_shards = []() -> uint32_t {
        if (const char* off = og_getenv("OPENGIRL_L2R2_LANES"))
            if (off[0] == '0' && off[1] == '\0') return 1;
        if (const char* v = og_getenv("OPENGIRL_L2R2_SHARDS")) {
            long n = std::strtol(v, nullptr, 10);
            if (n > 0) return (uint32_t)(n > 64 ? 64 : n);
        }
        // C3 2026-08-13: sized by the ONE authority (job_system.h PoolSizing).
        // The comment above this block used to say job_physical_cores() "lives only
        // on the unmerged parresolve branch, so this file does its own clamp rather
        // than depend on it." That branch merged; job_physical_core_count() has been
        // in job_system.cpp since A2. The reason for the copy expired and the copy
        // stayed — wrong-copy-at-birth, with its own cause written above it.
        const uint32_t n = (uint32_t)pool_sizing().laneShards;
        pool_sizing_report_actual(PSR_LANE, n);
        return n;
    }();
    return s_shards;
}

/* L2-R2 lane telemetry. The snapshot is SERIAL cost and must never hide inside
 * the caller's bracket, so the three stages are accumulated separately and read
 * back through scene_worker_lanes_perf. */
static std::mutex g_lanePerfMu;
static double     g_laneSnapMs    = 0.0;   /* lock + gen gate, rebuild EXCLUDED */
static double     g_laneMirMs     = 0.0;   /* L2-R3: mirror rebuild only */
static double     g_laneParMs     = 0.0;
static double     g_laneCompactMs = 0.0;
static uint64_t   g_laneCalls     = 0;

/* ==========================================================================
 * L2-R3: THE PERSISTENT MIRROR.
 *
 * Lifetime: process-global, guarded by g_laneMu, which is taken ONLY by
 * scene_worker_lanes and NEVER from inside a job_parallel_for body, so it
 * closes no cycle with the process-wide job gate. (The scene shared_lock rail
 * is separate and unchanged: it is released before any dispatch.)
 *
 * VALIDITY KEY, STATED PLAINLY: (_structGen, clearEpoch). Every mutation site
 * that can change parentId / pcode / existence bumps _structGen - insert() on a
 * new lid, insert() on a same-lid replace whose parentId|state|pcode changed,
 * remove(), removeBatch(), clear(). A mirror tagged with the _structGen it was
 * built at is therefore exactly valid while _structGen holds, and a rebuild
 * replaces the WHOLE mirror, so no per-lid content ever survives a key change.
 * RECYCLED LIDS: a lid can only be recycled through remove()+insert() (two
 * structGen bumps) or a same-lid replace; a replace that changes
 * parentId|state|pcode bumps _structGen, and one that does not leaves every
 * field this mirror stores genuinely identical. fullId is deliberately NOT
 * mirrored - it is the one field a quiet replace can change with no structGen
 * bump, so mirroring it would be exactly the stale-identity hole.
 * clearEpoch is a SECOND, explicit invalidation channel driven by clear() (TP /
 * region change) so that invalidation is a positive counted signal rather than
 * an inference from a generation number.
 * ========================================================================== */
struct LaneMirror {
    bool     valid     = false;
    uint64_t structGen = 0;
    uint64_t epoch     = 0;
    uint32_t n         = 0;

    /* Rows, ASCENDING BY LID. The sort is paid once per rebuild and buys two
     * things on every call: the spinner compact emits ascending by sorting ROW
     * INDICES (row order == lid order), and the attach set comes from a
     * mark-and-sweep over rows instead of an 8.8k std::sort. */
    std::vector<uint32_t> lid;
    std::vector<uint32_t> par;
    std::vector<uint8_t>  pc;
    /* ANIMESH (lane D): 1 = the row is a marked animated-mesh root (scene_animesh_marked). The
     * palPre walk treats a marked attachment root as "no avatar parent" (DrawLoop.hs findAvatarParent).
     * Set at object creation with pcode/parent, so the structGen-keyed rebuild covers it.
     * CLASS HIDE (lane-PET 11-04): bit 1 (2) = DRAW class (scene_animesh_owner_draw); am != 0 == marked. */
    std::vector<uint8_t>  am;

    /* Open-addressed lid -> row index. */
    std::vector<uint32_t> hKey, hVal;
    uint32_t mask = 0;

    /* CSR TRANSPOSE of the parent relation, built from THIS mirror's own `par`
     * values. Deliberately not _childIndex: that index tolerates stale entries
     * by design (phase2Indexed re-validates each against _objects) and a
     * lock-free mirror walk cannot re-validate. Deriving the transpose from the
     * same parentId values the up-walk would read makes down-BFS == up-walk a
     * graph identity instead of an argument about two indices agreeing. */
    std::vector<uint32_t> chOff;   /* n+1 */
    std::vector<uint32_t> chIdx;   /* child ROW indices */

    /* Per-call scratch, resident so no call allocates. Stamped rather than
     * cleared (a 19.5k memset per call is exactly the kind of cost this rung
     * exists to delete). Deliberately NOT thread_local: attRow/attPid are
     * written from the job shards, so a thread_local would hand each worker its
     * own empty vector. g_laneMu is held for the whole call, so plain members
     * are both correct and cheaper. */
    std::vector<uint32_t> stamp;   /* BFS visited */
    std::vector<uint32_t> aStamp;  /* attach mark */
    uint32_t              stampGen  = 0;
    uint32_t              aStampGen = 0;
    std::vector<uint32_t> cur, next, hits;   /* BFS frontiers + output rows */
    std::vector<uint32_t> attRow, attPid;    /* filled by the SHARDED stage */
    std::vector<uint32_t> orphans, merged;   /* attach rare path only */
    uint64_t              nCalls = 0;        /* own counter for the 1-in-N oracle */

    /* Shadow of the previous oracle snapshot, for the honest change rate. */
    std::vector<uint32_t> shLid, shPar;
    std::vector<uint8_t>  shPc;
    bool                  shHave = false;
};

static std::mutex  g_laneMu;
static LaneMirror  g_laneMir;

/* Explicit clear()-driven invalidation channel. Bumped inside clear() (which
 * also bumps _structGen - belt AND braces, because a counted invalidation is
 * the only kind anyone can prove fired; reuInvalidCum=0-forever is the smell
 * this exists to avoid). */
static std::atomic<uint64_t> g_laneClearEpoch{0};

/* Mirror census - every slot is a counter someone can point at. Layout is
 * documented on scene_worker_lanes_census in the header. */
static uint64_t g_mirRebuildCold = 0, g_mirRebuildGen = 0, g_mirReuse = 0;
static uint64_t g_mirDropEmpty   = 0, g_mirDropClear  = 0;
static uint64_t g_mirOraChk      = 0, g_mirOraMism    = 0;
static uint64_t g_mirOraEditSum  = 0, g_mirOraEditN   = 0;
static uint64_t g_mirRootMiss    = 0, g_mirAttOrphan  = 0;
static uint64_t g_mirBfsNodes    = 0, g_mirDepthMax   = 0;
/* Bumped from inside the SHARDED stage, so atomic rather than plain. */
static std::atomic<uint64_t> g_mirVisMiss{0};

/* 1-in-N full-shadow STALENESS ORACLE. The mirror is the thing this rung bets
 * on, so it gets its own comparator: every Nth call re-snapshots the WHOLE
 * store under the same lock and compares it row-for-row against the live
 * mirror. N is the dial; 0 disables (never the default). */
static uint32_t laneOracleEvery() {
    static uint32_t v = []() -> uint32_t {
        if (const char* e = og_getenv("OPENGIRL_L2R3_MIRORACLE")) {
            long n = std::strtol(e, nullptr, 10);
            if (n >= 0) return (uint32_t)n;
        }
        return 240u;
    }();
    return v;
}

/* POSITIVE CONTROL for the staleness oracle: corrupt one mirror row right after
 * a rebuild, so the shadow memcmp MUST report mism >= 1. A comparator nobody
 * has seen fire is not a comparator. */
static bool laneMirNeg() {
    static bool v = []() -> bool {
        const char* e = og_getenv("OPENGIRL_L2R3_MIRNEG");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return v;
}

/* POSITIVE CONTROL for the INVALIDATION CHANNEL. The count==0 edge and the
 * clear()/TP edge are both real code, and in a single-region replay from an
 * already-populated capture NEITHER of them ever occurs — the store is never
 * empty when the SDB calls, and clear() is never reached. That leaves
 * dropEmpty=0 dropClear=0 forever, which is precisely the smell that says
 * "this invalidation has never been observed to work". So: at call #600,
 * OPENGIRL_L2R3_INVNEG=1 bumps g_laneClearEpoch ONCE through the SAME counter
 * clear() bumps, which must produce dropClear=1 plus a rebuild in that window.
 * This proves the observer, the counter and the rebuild path; it does NOT
 * prove a real region change, and the report says so. */
static bool laneInvNeg() {
    static bool v = []() -> bool {
        const char* e = og_getenv("OPENGIRL_L2R3_INVNEG");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return v;
}

/* S3 hash primitives — bit-exact mirrors of the Haskell lanes.
 * uuidHash32 == LLCommon.UUID.getCRC32 (wrapping sum of the 4 LE dwords,
 * 0 -> 1) == draw_builder.cpp uuidToMeshHashCpp (the production hoverHash
 * mirror). Deliberately a third copy to keep this file self-contained; any
 * drift is caught by [S3-FP-ORACLE] (C-fp vs Haskell-fp per lid), never silent. */
static inline uint32_t uuidHash32(const uint8_t u[16]) {
    uint32_t s = 0;
    for (int i = 0; i < 16; i += 4) {
        s += (uint32_t)u[i]
           | ((uint32_t)u[i + 1] << 8)
           | ((uint32_t)u[i + 2] << 16)
           | ((uint32_t)u[i + 3] << 24);
    }
    return s == 0 ? 1u : s;
}

/* DrawLoopParity.hs mixU: (acc `xor` x) * 0x9E3779B97F4A7C15 — u64 wrap. */
static inline uint64_t s3MixU(uint64_t acc, uint64_t x) {
    return (acc ^ x) * 0x9E3779B97F4A7C15ull;
}

/* Haskell hashMap = Map.foldlWithKey' over a Map built by Map.fromList
 * (zip faces uuids): iteration ascending by face key, LAST duplicate wins.
 * Mirror: stable insertion sort of indices by face, fold ascending, and for
 * an equal-face run keep only the LAST original entry. count <= 16. */
static uint64_t s3HashSparseMap(const uint8_t* faces,
                                const uint8_t (*uuids)[16], uint8_t count) {
    int idx[SCENE_MAX_FACES];
    int n = 0;
    for (int i = 0; i < (int)count && i < SCENE_MAX_FACES; ++i) idx[n++] = i;
    for (int i = 1; i < n; ++i) {
        int t = idx[i]; int j = i - 1;
        while (j >= 0 && faces[idx[j]] > faces[t]) { idx[j + 1] = idx[j]; --j; }
        idx[j + 1] = t;
    }
    uint64_t acc = 0;
    for (int i = 0; i < n; ++i) {
        if (i + 1 < n && faces[idx[i + 1]] == faces[idx[i]]) continue; /* last wins */
        acc = s3MixU(acc, (uint64_t)faces[idx[i]]);
        acc = s3MixU(acc, (uint64_t)uuidHash32(uuids[idx[i]]));
    }
    return acc;
}

/* Change log entry for incremental delta queries */
struct ChangeEntry {
    uint64_t gen;
    uint32_t localId;
    uint8_t  action;  /* 0=ADD, 1=REMOVE */
    uint64_t seq;     /* R1 (scSnap): global mutation sequence (_mutSeq), total-orders
                       * content + xform pushes so a seq-ordered fold is deterministic. */
};

static constexpr uint8_t CHANGE_ADD    = 0;
static constexpr uint8_t CHANGE_REMOVE = 1;
static constexpr uint32_t CHANGE_LOG_SIZE = 32768;

/* R1 (scSnap) XFORM ring entry — updateTerse names moved lids (found-and-written
 * only). No action field: every xform entry is a "moved" signal. */
struct XformEntry {
    uint64_t seq;   /* shared _mutSeq — total order across both journals */
    uint32_t lid;
};
static constexpr uint32_t XFORM_LOG_SIZE = 32768;

/* R1 (scSnap) journal-drain return codes (scene_journal_drain / scene_xform_drain). */
static constexpr uint8_t DRAIN_OK       = 1;  /* window written, [sinceOrd+1 .. pushed], oldest-first */
static constexpr uint8_t DRAIN_CAP      = 0;  /* refused: cap < ring size (no state read, no advance) */
static constexpr uint8_t DRAIN_EPOCH    = 2;  /* refused: clear() moved the epoch → caller must full-resync */
static constexpr uint8_t DRAIN_OVERFLOW = 3;  /* refused: pushed − sinceOrd > ring size → caller must full-resync */

/* ==========================================================================
 * R2 (scSnap, 2026-09-04) — THE ONE ROOT PREDICATE (design §3.7).
 *
 * Called by computeNearbySetLocked (the legacy wholesale query), the snapshot's
 * mirror root scan (P2), the non-κ arrival rule (P1), the seam flip test (P5), the
 * independent store chain-walk (A-T) and the mode-4 parity witness. ONE noinline
 * body ⇒ ONE codegen of the float expression, so "the mirror predicate equals the
 * store predicate" is a fact about one function, not two spellings. (This TU carries
 * no -ffp-contract=off and no -march, so no FMA can be emitted regardless — the
 * hazard the blueprint §2 notes is moot on this toolchain; the single body is still
 * the proof.) The runtime witness is mode4ClosureMismatch (must be 0).
 * ========================================================================== */
#if defined(_MSC_VER) && !defined(__clang__)
#  define SCSNAP_NOINLINE __declspec(noinline)
#else
#  define SCSNAP_NOINLINE __attribute__((noinline))
#endif
static SCSNAP_NOINLINE bool rootInRange(float px, float py, float pz,
                                        float sx, float sy, float sz,
                                        float camX, float camY, float camZ,
                                        float drawDist) {
    float dx = px - camX;
    float dy = py - camY;
    float dz = pz - camZ;
    float dist2 = dx*dx + dy*dy + dz*dz;
    /* Half-extent: max(sx,sy,sz) * 0.5 */
    float mx = sx;
    if (sy > mx) mx = sy;
    if (sz > mx) mx = sz;
    float halfExtent = mx * 0.5f;
    float effDist = drawDist + halfExtent;
    return dist2 < effDist * effDist;
}

/* ==========================================================================
 * R2 (scSnap) — PERSISTENT INCREMENTAL SNAPSHOT STATE (file-static, one owner
 * thread; guarded by g_snapMu which is taken ONLY by scene_snapshot_advance and
 * never from inside a job body, so it closes no cycle with the job gate).
 *
 * Row indices are STABLE: a store lid maps to one mirror row for its lifetime
 * (free-list reuse after removal). Everything per-row — topology columns, the
 * committed 2633-B RowStore, membership, per-frame stamps — is indexed by row, so
 * the mirror is patched in O(1) per journal event and never re-sorted. Export
 * order is produced by sorting the (small) emitted set by lid at P7.
 * ========================================================================== */
namespace scsnap {
static constexpr uint32_t NONE = 0xFFFFFFFFu;
static constexpr uint32_t TOMB = 0xFFFFFFFEu;   /* hash slot: deleted */
static constexpr uint8_t  DEAD = 0xFF;          /* pc column: dead row */
enum : uint8_t  { K_NONE = 0, K_ARRIVED = 1, K_FULL = 2, K_XFORM = 3, K_REPLACED = 4 };
enum : uint32_t { MODE_0 = 0, MODE_1 = 1, MODE_2 = 2, MODE_3 = 3, MODE_4 = 4,
                  MODE_5 = 5, MODE_6 = 6, MODE_2P = 7 };
enum : uint8_t  { EV_ADD = 0, EV_REMOVE = 1, EV_XFORM = 2 };
enum : uint8_t  { SEAM_NONE = 0, SEAM_EPOCH = 1, SEAM_OVERFLOW = 2, SEAM_EXISTENCE = 3,
                  SEAM_TOPOLOGY = 4, SEAM_FLIP = 5 };

/* Transform bytes = exactly what the Haskell peekTransformUpdate copies: pos+rot
 * [32,60) and vel+angvel [72,96). Scale [60,72) is NOT transform (legacy classified a
 * scale change as full). Everything else is content. */
static_assert(offsetof(CSceneObject, posX)   == 32, "posX offset");
static_assert(offsetof(CSceneObject, scaleX) == 60, "scaleX offset");
static_assert(offsetof(CSceneObject, velX)   == 72, "velX offset");
static_assert(offsetof(CSceneObject, volume) == 96, "volume offset");
static inline bool xformBytesDiffer(const CSceneObject& a, const CSceneObject& b) {
    const uint8_t* pa = reinterpret_cast<const uint8_t*>(&a);
    const uint8_t* pb = reinterpret_cast<const uint8_t*>(&b);
    return std::memcmp(pa + 32, pb + 32, 28) != 0 || std::memcmp(pa + 72, pb + 72, 24) != 0;
}
static inline bool nonXformBytesDiffer(const CSceneObject& a, const CSceneObject& b) {
    const uint8_t* pa = reinterpret_cast<const uint8_t*>(&a);
    const uint8_t* pb = reinterpret_cast<const uint8_t*>(&b);
    return std::memcmp(pa, pb, 32) != 0
        || std::memcmp(pa + 60, pb + 60, 12) != 0
        || std::memcmp(pa + 96, pb + 96, sizeof(CSceneObject) - 96) != 0;
}

struct Snap {
    /* ---- topology mirror: ALL store rows ---- */
    uint32_t n = 0;        /* rows allocated (live + dead) */
    uint32_t live = 0;
    std::vector<uint32_t> lid, par;
    std::vector<uint8_t>  pc;                  /* DEAD == free row */
    std::vector<float>    px, py, pz, sx, sy, sz;
    std::vector<uint32_t> freeRows;
    std::vector<uint32_t> hKey, hVal;          /* open addressing, linear probe, tombstones */
    uint32_t hMask = 0, hUsed = 0;             /* hUsed counts live keys + tombstones */
    std::vector<uint32_t> chOff, chIdx, prow;  /* CSR of `par` over ROW indices */
    uint64_t csrGen = 0; bool csrValid = false;
    /* ---- committed state (written by COMMIT only, except valid:=false on refusal) ---- */
    std::vector<uint8_t>      member;          /* M, per row */
    std::vector<CSceneObject> rows;            /* RowStore, per row; bytes valid iff member */
    uint32_t nMembers = 0;
    float ax = 0.f, ay = 0.f, az = 0.f, add = 0.f;   /* anchor: cam + drawDist (F3) */
    uint64_t gen = 0, tgen = 0, sgen = 0, epoch = 0, cContent = 0, cXform = 0;
    std::vector<uint32_t> hudFull;             /* sorted unique */
    bool valid = false;
    uint64_t disabledEpoch = ~0ull;
    /* ---- per-frame candidate state ---- */
    uint32_t frameStamp = 0;
    std::vector<uint8_t>  memNew, rootFlag;
    std::vector<uint32_t> candIdx, candStamp, phiStamp, expStamp;
    std::vector<uint8_t>  expectedKind;
    std::vector<CSceneObject> scr;             /* candidate rows (hydrated this frame) */
    std::vector<uint32_t> scrRow; std::vector<uint8_t> scrFound; uint32_t scrUsed = 0;
    std::vector<uint32_t> hudIn, phiLids;
    std::vector<uint64_t> dSeq, xSeq; std::vector<uint32_t> dLid, xLid; std::vector<uint8_t> dAct;
    std::vector<uint64_t> evSeq; std::vector<uint32_t> evLid; std::vector<uint8_t> evKind;
    std::vector<uint32_t> touched, removed, seamTouched, seamRemoved;   /* lids, sorted */
    std::vector<uint32_t> touchedStar, removedStar, enteredStar, leftStar; /* A-T independent */
    std::vector<uint32_t> enteredRows, leftEv, leftDiff, leftAll, roots;
    std::vector<uint64_t> emitKeys; std::vector<uint32_t> emitRow, emitScr; std::vector<uint8_t> emitKind;
    std::vector<uint8_t>  shadowFlag, shadowMem, shadowKind;             /* R3 par oracle */
    std::unordered_map<uint32_t, uint8_t> foldState;
    std::vector<uint32_t> oracleLids; std::vector<uint32_t> expectedRemoved; bool asArmed = false;
    bool buffersReady = false;

    void ensureBuffers() {
        if (buffersReady) return;
        dSeq.resize(CHANGE_LOG_SIZE); dLid.resize(CHANGE_LOG_SIZE); dAct.resize(CHANGE_LOG_SIZE);
        xSeq.resize(XFORM_LOG_SIZE);  xLid.resize(XFORM_LOG_SIZE);
        evSeq.reserve(CHANGE_LOG_SIZE + XFORM_LOG_SIZE);
        evLid.reserve(CHANGE_LOG_SIZE + XFORM_LOG_SIZE);
        evKind.reserve(CHANGE_LOG_SIZE + XFORM_LOG_SIZE);
        buffersReady = true;
    }
    void growRows(uint32_t newN) {
        if (newN <= lid.size()) return;
        lid.resize(newN, NONE); par.resize(newN, 0); pc.resize(newN, DEAD);
        px.resize(newN, 0.f); py.resize(newN, 0.f); pz.resize(newN, 0.f);
        sx.resize(newN, 0.f); sy.resize(newN, 0.f); sz.resize(newN, 0.f);
        member.resize(newN, 0); rows.resize(newN);
        memNew.resize(newN, 0); rootFlag.resize(newN, 0);
        candIdx.resize(newN, NONE); candStamp.resize(newN, 0); phiStamp.resize(newN, 0);
        expStamp.resize(newN, 0); expectedKind.resize(newN, 0);
    }
    void beginFrame() {
        if (++frameStamp == 0) {
            std::fill(candStamp.begin(), candStamp.end(), 0u);
            std::fill(phiStamp.begin(),  phiStamp.end(),  0u);
            std::fill(expStamp.begin(),  expStamp.end(),  0u);
            frameStamp = 1;
        }
        scrUsed = 0;
        touched.clear(); removed.clear(); seamTouched.clear(); seamRemoved.clear();
        touchedStar.clear(); removedStar.clear(); enteredStar.clear(); leftStar.clear();
        enteredRows.clear(); leftEv.clear(); leftDiff.clear(); leftAll.clear(); roots.clear();
        emitKeys.clear(); emitRow.clear(); emitScr.clear(); emitKind.clear();
        phiLids.clear(); oracleLids.clear(); expectedRemoved.clear(); asArmed = false;
    }
    uint32_t find(uint32_t l) const {
        if (hMask == 0) return NONE;
        uint32_t h = (l * 2654435761u) & hMask;
        for (;;) {
            const uint32_t k = hKey[h];
            if (k == NONE) return NONE;
            if (k == l) return hVal[h];
            h = (h + 1) & hMask;
        }
    }
    void rebuildHash() {
        uint32_t cap = 16;
        while (cap < (live + 8u) * 2u) cap <<= 1;
        hKey.assign(cap, NONE); hVal.assign(cap, NONE); hMask = cap - 1; hUsed = 0;
        for (uint32_t r = 0; r < n; ++r) {
            if (pc[r] == DEAD) continue;
            uint32_t h = (lid[r] * 2654435761u) & hMask;
            while (hKey[h] != NONE) h = (h + 1) & hMask;
            hKey[h] = lid[r]; hVal[h] = r; ++hUsed;
        }
    }
    void hInsert(uint32_t l, uint32_t r) {
        if (hMask == 0 || (hUsed + 1u) * 2u > hMask + 1u) rebuildHash();
        uint32_t h = (l * 2654435761u) & hMask;
        while (hKey[h] != NONE && hKey[h] != TOMB) h = (h + 1) & hMask;
        if (hKey[h] == NONE) ++hUsed;
        hKey[h] = l; hVal[h] = r;
    }
    void hErase(uint32_t l) {
        if (hMask == 0) return;
        uint32_t h = (l * 2654435761u) & hMask;
        for (;;) {
            const uint32_t k = hKey[h];
            if (k == NONE) return;
            if (k == l) { hKey[h] = TOMB; hVal[h] = NONE; return; }
            h = (h + 1) & hMask;
        }
    }
    /* Allocate (or reuse) a row for a lid known to be absent from the mirror. */
    uint32_t allocRow(uint32_t l) {
        uint32_t r;
        if (!freeRows.empty()) { r = freeRows.back(); freeRows.pop_back(); }
        else { r = n++; growRows(n); }
        lid[r] = l; par[r] = 0; pc[r] = 0;
        member[r] = 0; memNew[r] = 0; rootFlag[r] = 0;
        candStamp[r] = 0; phiStamp[r] = 0; expStamp[r] = 0;
        ++live; hInsert(l, r); csrValid = false;
        return r;
    }
    void freeRow(uint32_t r) {
        hErase(lid[r]);
        lid[r] = NONE; par[r] = 0; pc[r] = DEAD; member[r] = 0; memNew[r] = 0; rootFlag[r] = 0;
        --live; freeRows.push_back(r); csrValid = false;
    }
    void resetMirror() {
        n = 0; live = 0; freeRows.clear();
        hKey.clear(); hVal.clear(); hMask = 0; hUsed = 0;
        csrValid = false; nMembers = 0;
    }
    /* CSR transpose of `par` over row indices. A row whose parent lid is absent from
     * the mirror contributes no edge (phase2Indexed's "stale entry: child gone"). */
    void rebuildCsr(uint64_t sg) {
        chOff.assign((size_t)n + 1, 0u);
        prow.assign(n, NONE);
        for (uint32_t r = 0; r < n; ++r) {
            if (pc[r] == DEAD || par[r] == 0) continue;
            const uint32_t pi = find(par[r]);
            prow[r] = pi;
            if (pi != NONE) chOff[pi + 1]++;
        }
        for (uint32_t r = 0; r < n; ++r) chOff[r + 1] += chOff[r];
        chIdx.assign(chOff[n], 0u);
        std::vector<uint32_t> fill(chOff.begin(), chOff.end() - 1);
        for (uint32_t r = 0; r < n; ++r)
            if (prow[r] != NONE) chIdx[fill[prow[r]]++] = r;
        csrGen = sg; csrValid = true;
    }
    /* Candidate (scratch) slot for a row, one per row per frame. */
    uint32_t candFor(uint32_t r) {
        if (candStamp[r] == frameStamp) return candIdx[r];
        const uint32_t ci = scrUsed++;
        if (ci >= scr.size()) { scr.resize(ci + 1); scrRow.resize(ci + 1); scrFound.resize(ci + 1); }
        scrRow[ci] = r; scrFound[ci] = 0;
        candIdx[r] = ci; candStamp[r] = frameStamp;
        return ci;
    }
    bool inPhi(uint32_t r) const { return phiStamp[r] == frameStamp; }
};

static std::mutex g_snapMu;
static Snap       g_snap;
static uint64_t   g_scsnapCnt[SCSNAP_COUNT] = {0};
static void     (*g_seamHook)(void) = nullptr;
static std::atomic<uint64_t> g_snapOwnerTid{0};

/* Opt-OUT: OPENGIRL_SCSNAP_THREADS=0 runs P2/P3/P6 serially on the caller (the R3
 * A/B lever and the serial reference). Default ON. */
static bool scsnapThreadsEnabled() {
    static int v = -1;
    if (v == -1) { const char* e = og_getenv("OPENGIRL_SCSNAP_THREADS"); v = (e && *e && e[0] == '0') ? 0 : 1; }
    return v != 0;
}
/* R3 serial-vs-parallel memcmp oracle cadence (frames). 601 = prime, coprime to the
 * render instrument family (see job_system.h J0(c)); 0 disables. */
static uint32_t scsnapParOracleEvery() {
    static uint32_t v = 0xFFFFFFFFu;
    if (v == 0xFFFFFFFFu) {
        const char* e = og_getenv("OPENGIRL_SCSNAP_PAR_ORACLE");
        long nn = e ? std::strtol(e, nullptr, 10) : 601;
        v = nn < 0 ? 0u : (uint32_t)nn;
    }
    return v;
}
} /* namespace scsnap */

/* DRAWBUILD W (lane E 2026-10-01; gated on BoxName as 845c15a8/3ae38b7f, Friday-stack cut). insertLocked's continuity work
 * was O(cache size) per insert: after a re-visit restores ~10k cached attachment rows, drainPendingCacheLocked walked the
 * whole _pendingCache (W1) and the HUD handoff walked the whole _shelterByUuid (W2), ~3 ms per insert under the exclusive
 * lock, and every reader waited behind it. W1 indexes pending rows by parent key; W2 reconciles only the inserted row's
 * subtree. Opt-OUT (default ON): OPENGIRL_INSERT_W=0 restores the pre-W loops. Same lock, no new lock-order edge. */
static bool insWEnabled() {
    static int v = -1;
    if (v == -1) { const char* e = og_getenv("OPENGIRL_INSERT_W"); v = (e && e[0] == '0') ? 0 : 1; }
    return v != 0;
}

class SceneObjectManager {
public:
    /* Write ops — exclusive lock */

    void insert(const CSceneObject* obj) {
        std::unique_lock lock(_mutex);
        insertLocked(obj);
    }

    /* PIN_SEQ(scene publication): the post-loading Haskell cache restore can
     * run AFTER destination ObjectUpdates. Never let a continuity copy evict
     * a live UUID (or duplicate the native SELF shelter). Resolve its parent
     * in the same transaction: that parent may already have a new LocalID.
     * Returns only a newly inserted synthetic ID; zero means no insertion. */
    uint32_t restoreCachedAttachment(const CSceneObject* obj,
                                     const uint8_t parentUuid[16]) {
        std::unique_lock lock(_mutex);
        return restoreCachedAttachmentLocked(*obj, parentUuid);
    }

    uint32_t restoreCachedAttachmentLocked(const CSceneObject& obj,
                                            const uint8_t parentUuid[16]) {
        const std::string key = uuidKey(obj.fullId);
        if (_shelterByUuid.count(key) || _admittedParts.count(key) ||
            _completedCacheParts.count(key)) return 0;
        const uint32_t existing = findByUuidUnsafe(obj.fullId);
        const uint32_t parent = findByUuidUnsafe(parentUuid);
        if (parent == 0) {
            // The loading gate can end before SELF's body/parent arrives.
            // Retain POD by UUID; the arrival transaction drains this queue.
            pendingPutLocked(uuidKey(obj.fullId), obj, uuidKey(parentUuid));   /* W1: map + parent index */
            return 0;
        }
        CSceneObject copy = obj;
        copy.parentId = parent;
        // A received world row has not necessarily reached graph readiness.
        // Keep a separate fallback even when ingress beat the loading gate.
        // HUDs use authoritative face state immediately once ancestry exists.
        const uint8_t attachment = (copy.state >> 4) | (copy.state << 4);
        if (existing && ((attachment >= 31 && attachment <= 38) ||
                         isHudPartLocked(existing) || isHudPartLocked(parent))) return 0;
        const auto retainedParent = _shelterByUuid.find(uuidKey(parentUuid));
        if (retainedParent != _shelterByUuid.end()) copy.parentId = retainedParent->second;
        // Both cache allocators start at 0xFFE00000; the native SELF shelter
        // (or a simulator row) may already own the proposed ID. Skipping here
        // loses this attachment and its descendants for the one-shot restore.
        // Allocate under this same lock; preserve every existing identity.
        if (copy.localId == 0 || _objects.count(copy.localId) != 0)
            copy.localId = allocateSyntheticLidLocked();
        if (copy.localId == 0) return 0;
        const uint64_t nextGen = _generation.load() + 1;
        publishShelterLocked(copy, nextGen);
        _generation++;
        _transformGen++;
        _structGen++;
        _sgInsertNew++;
        _handoffOpenFast.store(true, std::memory_order_release);
        // Cache copies have the SAME provenance/lifetime as native shelter:
        // never enter the authoritative UUID index or orphan-evict at ingress.
        return copy.localId;
    }

    /* Caller holds _mutex exclusively. */
    void insertLocked(const CSceneObject* obj) {
        uint32_t lid = obj->localId;
        if (!_insModeLogged) {   /* once per process: the leg's arm is visible in its stdout */
            _insModeLogged = true;
            std::printf("[INSERT-W] mode=%s\n", insWEnabled() ? "on" : "off(OPENGIRL_INSERT_W=0)");
            std::fflush(stdout);
        }
        // Allocation only proves an ID free NOW. A subsequent wire arrival
        // owns it; move the retained copy and its children before publication.
        const bool relocated = relocateShelterLocked(lid, _generation.load() + 1);

        /* V4 (2026-07-04) structGen classification. A full ObjectUpdate re-arriving
         * for an EXISTING localId (routine appearance/animation) rides this same-lid
         * REPLACE path — the whole-object memcpy below rewrites every field. v3 bumped
         * _structGen unconditionally here, so tolerant snapshot consumers (frameNearbyEnsure
         * structGen-key) never got cross-frame reuse ([FRAMESNAP] missGenStruct ~1/frame,
         * missGenContent=0 — the churn was ALL replace, not content updates). v4 bumps
         * _structGen on a replace ONLY when a structural field changed. */
        bool sameLidReplace   = false;
        bool replaceStructural = relocated;
        uint32_t oldParentId  = 0;   /* child-index: pre-replace parent (0 = root/none) */

        /* Remove old UUID index entry if replacing the SAME localId. */
        auto it = _objects.find(lid);
        if (it != _objects.end()) {
            sameLidReplace = true;
            oldParentId = it->second.parentId;
            /* [SEATKEEP-CNT] a full update on a kept avatar's lid: its own update (same UUID), or a
             * different object reusing the lid (lidReuse, never counted as resolved). */
            if (!_skLive.empty())
                skTouchLocked(lid, std::memcmp(it->second.fullId, obj->fullId, 16) == 0 ? SK_FULL : SK_REUSE);
            /* Capture the OLD structural fields BEFORE the memcpy overwrites them.
             * STRUCTURAL = the fields that gate the avatar/child/nearby set-membership
             * predicates and the C2/C3 parent-chain resolution:
             *   parentId — attach/detach/reparent. resolveAvatarLIDSnap (C3) and C2's
             *              parent resolution walk snapshot parentId chains; a stale
             *              parent here is NOT acceptable, so it MUST refetch.
             *   state    — attachment-point encoding. getChildren gates on state>0
             *              (shelter root-attachment predicate, SelfAvatarShelter.hs:68-70);
             *              a 0<->>0 transition changes child-set membership, and a change
             *              between two >0 points is a re-attach = a linkage change.
             *   pcode    — avatar(47)/prim(9) class. getAvatars gates pcode==47&&parentId==0
             *              and getNearbyObjects gates root/child membership on pcode.
             * state and pcode essentially never change on a replace (only parentId does,
             * on reparent), so including them costs ~0 spurious bumps — but they are
             * classified structural per the "err structural if plausibly structural"
             * safety directive because a stale set-membership mis-classification here is
             * not acceptable.
             *   animesh mark — scene_animesh_marked(isSculpt, sculptType). The avatar-parent
             *              walks (Haskell findAvatarParent / Slim, the C++ resolveAvatarLID
             *              family) answer by the mark, and the Haskell parent memos
             *              (render peParentCacheRef, worker rwParentCache, ReadyIncrState)
             *              are keyed on this gen. A mark that ARRIVES LATE (the EXTENDED_MESH
             *              ExtraParam in a later ObjectUpdate) must clear them, or a stale
             *              "no owner" / "wearer" verdict holds until an unrelated bump
             *              (lane-PET H1, Envy READ 11-04 Q2). Flips ~never, so ~0 bumps.
             *   CLASS HIDE draw bit (SCENE_ANIMESH_DRAW_BIT) needs no term of its own: the parser
             *              derives it from (mark, parentId != 0, state's attach point), all three
             *              compared here already. */
            const CSceneObject& old = it->second;
            replaceStructural = replaceStructural || (old.parentId != obj->parentId) ||
                                (old.state    != obj->state)    ||
                                (old.pcode    != obj->pcode)    ||
                                (scene_animesh_marked(old.isSculpt, old.sculptType) !=
                                 scene_animesh_marked(obj->isSculpt, obj->sculptType));
            removeUuidIndex(it->second.fullId, lid);
        }
        {
            /* BUG-3 leak fix (BoxName-hardening): the same object (same fullId) can
             * re-arrive under a NEW localId (region crossing / localId reassignment
             * WITHOUT a KillObject for the old id). Without this, _objects[oldLid] is
             * orphaned forever — addUuidIndex below overwrites the UUID->localId mapping
             * to the new id, and no remove path ever reaches the old id — so _objects
             * grows unbounded (the documented objectsRaw climb toward the 32768 cap).
             *
             * Consult the HASH INDEX ONLY. Do NOT call findByUuidUnsafe: its O(N)
             * linear-scan fallback would make EVERY genuinely-new-object insert (the
             * common case at a busy region) O(N) = O(N^2) per frame. A 16-byte fullId
             * memcmp guards against a (rare) hash collision erasing a different live
             * object; missing a true-collision orphan is acceptable (strictly better
             * than today, where every reassignment orphans). */
            auto ui = _uuidIndex.find(hashUuid(obj->fullId));
            if (ui != _uuidIndex.end() && ui->second != lid) {
                uint32_t oldLid = ui->second;
                auto orphan = _objects.find(oldLid);
                if (orphan != _objects.end() &&
                    std::memcmp(orphan->second.fullId, obj->fullId, 16) == 0) {
                    replaceStructural = true;
                    if (watchLid() != 0u && oldLid == watchLid()) {
                        std::printf("[SceneWatch] ERASE via insert() orphan-evict oldLid=%u newLid=%u\n",
                                    oldLid, lid);
                        std::fflush(stdout);
                    }
                    /* _assetToLids has exactly the lifetime of _objects. Retire the
                     * orphan's asset associations before erasing its object record. */
                    /* M30/M44a topology rule: a same-UUID/new-LID replacement is
                     * one transaction.  Move direct descendants before retiring
                     * the old identity so no closure snapshot can observe an
                     * absent parent. */
                    reparentChildrenLocked(oldLid, lid,
                                           _generation.load() + 1);
                    indexDelObject(orphan->second);
                    childIndexRemove(orphan->second.parentId, oldLid);
                    _objects.erase(orphan);
                    /* [SEATKEEP-CNT] same UUID under a new lid: a kept row is replaced. */
                    if (!_skLive.empty()) skTouchLocked(oldLid, SK_REPLACE);
                    /* Emit REMOVE for the stale id BEFORE the generation bump so it
                     * shares gen G+1 with the ADD below and lands in the same delta
                     * window (mirrors removeBatch). Do NOT call removeUuidIndex here:
                     * the shared UUID-index bucket is overwritten to the new id by
                     * addUuidIndex below, and erasing it first would just be redone. */
                    pushChange(CHANGE_REMOVE, oldLid, _generation.load() + 1);
                }
            }
        }

        /* [JOURNALFIX] durable index: a same-lid REPLACE rewrites every field, so retire the
         * OLD key set before the memcpy and add the new one after. Same-object churn is the
         * common case here (routine ObjectUpdate), and it is exactly the case that would
         * strand entries if only the add side ran. */
        if (it != _objects.end()) indexDelObject(it->second);

        _objects[lid] = *obj;  /* flat memcpy */
        indexAddObject(_objects[lid]);
        addUuidIndex(obj->fullId, lid);
        /* Child-index maintenance: new-lid insert adds; a same-lid replace touches
         * the index only on an actual reparent (routine appearance replaces skip). */
        if (!sameLidReplace) {
            childIndexAdd(obj->parentId, lid);
        } else if (oldParentId != obj->parentId) {
            childIndexRemove(oldParentId, lid);
            childIndexAdd(obj->parentId, lid);
        }
        /* M44a PIN_ARRIVAL / PIN_SCENE_WRITE: if this is the destination SELF
         * body, publish every retained descendant before the one generation
         * below becomes visible.  No render/palette work occurs under this
         * store lock. */
        const uint32_t shelterInjected = maybeInjectShelterLocked(*obj,
                                          _generation.load() + 1);
        if (shelterInjected != 0) replaceStructural = true;
        _generation++;
        _transformGen++;
        /* V4 structGen classification + churn-source attribution.
         *
         * SAFETY: a quiet replace (the else branch) means a tolerant snapshot consumer
         * (frameNearbyEnsure structGen-key path — C2/C3) may serve up to
         * OPENGIRL_SNAP_STALE_FRAMES (default 3) frames of stale position/scale/rotation
         * for that object. This is the SAME accepted staleness class as the xgen (terse)
         * tolerance — bounded by OPENGIRL_SNAP_STALE_FRAMES and absorbed by C2's ×1.25
         * cull margin / C3's marginScale. Structural fields (parentId/state/pcode) still
         * force an immediate structGen bump, so attach/detach/reparent are never stale. */
        if (!sameLidReplace) {
            /* NEW-lid insert: existence -> always structural (an arrival must refetch;
             * protect-set safety net). Also covers the orphan-evict REMOVE above — the
             * new object always arrives on a new lid, so that departure shares this one
             * structural bump (mirrors the pre-v4 "one bump per op" semantics). */
            _structGen++;
            _sgInsertNew++;
        } else if (replaceStructural || snapReplaceStructMode() == SNAP_REPLACE_V3_ALWAYS) {
            /* Reparent/attach/detach/re-attach (or the v3 ALWAYS-struct safe fallback):
             * structural. In SURGICAL (default) and LEGACY_V4 modes a quiet replace is
             * NOT structural — SURGICAL relies on the draw_builder snapshot content-refresh
             * route (frameNearbyEnsure) to keep record-freshness consumers current instead. */
            _structGen++;
            _sgReplaceReparent++;
        } else {
            /* Quiet replace (v4 savings): position/scale/rotation/texture/material only.
             * Covered by _generation/_transformGen above; structGen held fixed so tolerant
             * consumers keep reusing the shared snapshot across it. */
            _sgReplaceQuiet++;
        }
        pushChange(CHANGE_ADD, lid, _generation.load());

        /* PIN_SEQ(scene publication): HUDs use their own draw list and never
         * reach the world renderer's material-ready shelter admission. Retire
         * the matching HUD copy at authoritative arrival, under this same
         * lock, so its pre-TP face state cannot cover the live button forever.
         * Check the retained ancestry too: children may arrive before parents.
         * World attachments keep their existing material-ready handoff. */
        if (_handoffOpenFast.load(std::memory_order_acquire)) {
            /* Destination children can precede the avatar packet that injects
             * the shelter. Reconcile those already-live HUD rows in this same
             * publication too; otherwise they need an unrelated full update. */
            if (shelterInjected != 0 || (!insWEnabled() && _shelterByUuid.count(uuidKey(obj->fullId)))) {
                /* SELF shelter injection (both modes), or the pre-W shelter-key full loop (OPENGIRL_INSERT_W=0). */
                std::vector<uint32_t> candidates;
                for (const auto& entry : _shelterByUuid)
                    candidates.push_back(findByUuidUnsafe(
                        reinterpret_cast<const uint8_t*>(entry.first.data())));
                for (uint32_t realLid : candidates) admitHudReplacementLocked(realLid);
            } else if (insWEnabled()) {
                /* W2: admitHudReplacementLocked(x) can only newly succeed when x's own row or one of its ancestors
                 * is (re)published -- authoritative ancestry and HUD-ness are functions of x's ancestor chain, and an
                 * admission consumes the shelter key, so a repeat is a no-op. So reconcile the inserted row's subtree
                 * on EVERY insert while the handoff is open (was: only on shelter-key inserts, but then over ALL
                 * ~10k shelter keys). This also admits a live HUD child whose non-cached root arrives later at the
                 * root's arrival instead of at some unrelated later insert. */
                std::vector<uint32_t> candidates;
                hudSubtreeCandidatesLocked(lid, candidates);
                for (uint32_t realLid : candidates) admitHudReplacementLocked(realLid);
            }
        }
        drainPendingCacheLocked(obj->fullId);
    }

    /* W2 candidates: live (non-sheltered) rows in the subtree of `root` (root included, via _childIndex) whose UUID is a
     * shelter key AND whose UUID resolves to that row -- exactly the old loop's candidates, findByUuidUnsafe(shelterKey),
     * restricted to the subtree. Visited-set and node cap guard against a cyclic or runaway child index. */
    void hudSubtreeCandidatesLocked(uint32_t root, std::vector<uint32_t>& out) const {
        if (_shelterByUuid.empty()) return;
        std::vector<uint32_t> queue{root};
        std::unordered_set<uint32_t> seen;
        for (size_t i = 0; i < queue.size() && i < 65536; ++i) {
            const uint32_t d = queue[i];
            if (!seen.insert(d).second) continue;
            const auto oi = _objects.find(d);
            if (oi != _objects.end() && !_sheltered.count(d) &&
                _shelterByUuid.count(uuidKey(oi->second.fullId)) && findByUuidUnsafe(oi->second.fullId) == d)
                out.push_back(d);
            const auto ci = _childIndex.find(d);
            if (ci != _childIndex.end()) queue.insert(queue.end(), ci->second.begin(), ci->second.end());
        }
    }

    /* OPENGIRL_SNAP_REPLACE_STRUCT — 3-way same-lid-replace classifier (read ONCE — same
     * idiom as watchLid). See _V3STRUCT_SURGICAL_FIX_2026-07-12.md §4 for the full story.
     *
     * HISTORY: v4 (2026-07-04) "quiet replace" stopped bumping _structGen on TE-only
     * updates; that made them invisible to structGen-keyed consumers that ALSO read face TE
     * (the C3 skinned snapshot) FOREVER on a stationary session = the frozen-HUD class
     * (capture-proven; eyes-confirmed). 2026-07-11 flipped the default to v3 (ALWAYS-struct)
     * as a correctness-owns-the-default stopgap, but that churns _structGen ~27x at TE-active
     * venues, eroding the parentGenKeyEnabled cache (which relies on _structGen being a CLEAN
     * topology gen).
     *
     * SURGICAL (this fix, the new DEFAULT): keep v4's quiet-replace classification (_structGen
     * stays topology-clean) AND add a snapshot content-refresh route in draw_builder
     * (frameNearbyEnsure) that drains the CHANGE_ADD ring and re-fetches quiet-replaced lids'
     * per-object content in place — so record-freshness consumers re-hydrate within <=K frames
     * without any structGen churn. That route is gated on this SAME env returning SURGICAL.
     *
     * ENV MAP (default = unset = SURGICAL — run.bat needs ZERO env for the whole stack):
     *   unset / "surg" / "2" (and any unrecognised value) -> SNAP_REPLACE_SURGICAL   (DEFAULT)
     *   "1"                                               -> SNAP_REPLACE_V3_ALWAYS  (safe fallback:
     *                                                         every replace bumps _structGen)
     *   "0"                                               -> SNAP_REPLACE_LEGACY_V4  (raw v4, NO
     *                                                         refresh route — the perf-A/B / freeze
     *                                                         bisect lever) */
    enum SnapReplaceMode { SNAP_REPLACE_V3_ALWAYS, SNAP_REPLACE_SURGICAL, SNAP_REPLACE_LEGACY_V4 };
    static SnapReplaceMode snapReplaceStructMode() {
        static SnapReplaceMode v = []() -> SnapReplaceMode {
            const char* e = og_getenv("OPENGIRL_SNAP_REPLACE_STRUCT");
            if (!e) return SNAP_REPLACE_SURGICAL;                 /* default */
            if (std::strcmp(e, "1") == 0) return SNAP_REPLACE_V3_ALWAYS;
            if (std::strcmp(e, "0") == 0) return SNAP_REPLACE_LEGACY_V4;
            return SNAP_REPLACE_SURGICAL;                          /* "surg"/"2"/unknown -> surgical */
        }();
        return v;
    }

    /* [SceneWatch] (2026-06-10, run-13 Mode-B eraser hunt): the brick panel is
     * erased from this mirror mid-session with NO KillObject, NO re-send, and no
     * Haskell-side log. Trace EVERY erase path for one env-watched localId so the
     * next occurrence names its caller. OPENGIRL_WATCH_LID=<lid>, default off. */
    static uint32_t watchLid() {
        static uint32_t v = []() -> uint32_t {
            const char* e = og_getenv("OPENGIRL_WATCH_LID");
            return e ? (uint32_t)std::strtoul(e, nullptr, 10) : 0u;
        }();
        return v;
    }

    void remove(uint32_t localId) {
        std::unique_lock lock(_mutex);
        auto it = _objects.find(localId);
        if (it != _objects.end()) {
            if (watchLid() != 0u && localId == watchLid()) {
                std::printf("[SceneWatch] ERASE via remove() lid=%u\n", localId);
                std::fflush(stdout);
            }
            indexDelObject(it->second);   /* [JOURNALFIX] durable index */
            forgetShelterLocked(it->second);
            removeUuidIndex(it->second.fullId, localId);
            childIndexRemove(it->second.parentId, localId);
            _objects.erase(it);
            if (!_skLive.empty()) skTouchLocked(localId, SK_KILL);   /* [SEATKEEP-CNT] own kill */
            _generation++;
            _transformGen++;
            _structGen++;   /* STRUCTURAL: existence (removal) */
            _sgRemove++;    /* churn-source: one per structGen-bumping remove() call */
            pushChange(CHANGE_REMOVE, localId, _generation.load());
        }
    }

    void removeBatch(const uint32_t* ids, uint32_t count) {
        std::unique_lock lock(_mutex);
        bool any = false;
        if (!_skArmLogged) {   /* [SEATKEEP-CNT] once per process: the leg's arm is in its stdout */
            _skArmLogged = true;
            std::printf("[SEATKEEP-CNT] armed seatKeep=%s\n",
                        seatKeepEnabled() ? "on" : "off(OPENGIRL_SEAT_KEEP=0)");
            std::fflush(stdout);
        }
        /* CASCADE KILL (2026-06-10 — THE mirror ghost-leak fix): LL viewers kill
         * an object's CHILDREN when the parent dies (llviewerobjectlist kill
         * cascade); the sim therefore only lists the roots. We removed exactly
         * the listed lids, so every departing visitor stranded their ~50-object
         * attachment tree as IN-RANGE ghosts at their last position — measured
         * 25k→66,949 mirror entries over a 5.5h TestVenue soak (~12 crowd turnovers
         * × ~3.5k objects), which blows ANY nearby-query cap → hash-order
         * truncation → the morning "scene of loading balls". After the direct
         * erases, sweep for children of killed lids to a fixpoint (attachment
         * trees are 2-3 deep; the sweep is O(N) per BATCH, sub-ms at 30k).
         * A detach-reparent that should survive re-arrives via its own
         * ObjectUpdate and is re-inserted — kill-then-reinsert is the normal
         * SL flow, so cascading is safe. */
        std::unordered_set<uint32_t> killed;
        killed.reserve(count * 2);
        /* [SEATKEEP] lane-BUG 2026-11-17 (Envy READ 45bf0c64 on the 4a RESULT 8F2F794D). A SEATED
         * avatar's parentId is its seat, so the sweep below erased the avatar and its whole
         * attachment tree (HUDs included) when a kill named only the seat (4a: 4/4 erased). An
         * avatar row now leaves only by a kill naming its OWN lid. BEFORE any erase, capture the
         * WORLD transform of every avatar seated anywhere under a killed lid; the sweep then
         * reparents that avatar to 0 at that transform (its attachments stay on it) instead of
         * erasing it. Every seated avatar (crowds), not only ours. Opt-out: OPENGIRL_SEAT_KEEP=0. */
        std::unordered_map<uint32_t, SeatKeep> seatKeep;
        if (seatKeepEnabled()) captureSeatedWorldsLocked(ids, count, seatKeep);
        for (uint32_t i = 0; i < count; i++) {
            // Wire kills name simulator identities. A continuity copy sharing
            // that number is not evidence that the simulator killed its UUID.
            if (_sheltered.count(ids[i])) continue;
            auto it = _objects.find(ids[i]);
            if (it != _objects.end()) {
                expireCachedAttachmentLocked(it->second.fullId, _cacheEpoch);
                if (watchLid() != 0u && ids[i] == watchLid()) {
                    std::printf("[SceneWatch] ERASE via removeBatch() lid=%u (batch n=%u)\n", ids[i], count);
                    std::fflush(stdout);
                }
                indexDelObject(it->second);   /* [JOURNALFIX] durable index */
                forgetShelterLocked(it->second);
                removeUuidIndex(it->second.fullId, ids[i]);
                childIndexRemove(it->second.parentId, ids[i]);
                _objects.erase(it);
                killed.insert(ids[i]);
                if (!_skLive.empty()) skTouchLocked(ids[i], SK_KILL);   /* [SEATKEEP-CNT] own kill */
                any = true;
                pushChange(CHANGE_REMOVE, ids[i], _generation.load() + 1);
            }
        }
        if (!killed.empty()) {
            uint32_t cascaded = 0;
            bool grew = true;
            while (grew) {
                grew = false;
                for (auto it = _objects.begin(); it != _objects.end(); ) {
                    if (it->second.parentId != 0 &&
                        killed.find(it->second.parentId) != killed.end()) {
                        const uint32_t clid = it->first;
                        if (it->second.pcode == PCODE_AVATAR && seatKeepEnabled()) {
                            auto sk = seatKeep.find(clid);
                            if (sk != seatKeep.end()) {
                                keepSeatedAvatarLocked(clid, it->second, sk->second);
                                ++it;
                                continue;   /* not killed: its attachments are not swept */
                            }
                            noteSeatNotKept(clid, it->second.parentId);
                        }
                        if (watchLid() != 0u && clid == watchLid()) {
                            std::printf("[SceneWatch] ERASE via removeBatch() CASCADE lid=%u parent=%u\n",
                                        clid, it->second.parentId);
                            std::fflush(stdout);
                        }
                        indexDelObject(it->second);   /* [JOURNALFIX] durable index */
                        forgetShelterLocked(it->second);
                        removeUuidIndex(it->second.fullId, clid);
                        childIndexRemove(it->second.parentId, clid);
                        killed.insert(clid);
                        pushChange(CHANGE_REMOVE, clid, _generation.load() + 1);
                        it = _objects.erase(it);
                        cascaded++;
                        grew = true;
                    } else {
                        ++it;
                    }
                }
            }
            if (cascaded > 0) {
                /* telemetry: cumulative cascade count, printed sparsely */
                static uint64_t s_cascadeTotal = 0;
                s_cascadeTotal += cascaded;
                if ((s_cascadeTotal / 500) != ((s_cascadeTotal - cascaded) / 500)) {
                    std::printf("[SceneKill] cascade total=%llu (+%u this batch)\n",
                                (unsigned long long)s_cascadeTotal, cascaded);
                    std::fflush(stdout);
                }
            }
        }
        if (any) {
            _generation++;
            _transformGen++;
            _structGen++;   /* STRUCTURAL: existence (batch removal + child cascade) */
            _sgRemove++;    /* churn-source: one per structGen-bumping removeBatch() call
                             * (CALLS, not items/cascades — matches the one _structGen++
                             * per op, so the sgInsertNew+sgReplaceReparent+sgRemove+sgClear
                             * sum equals the structGen window delta). */
        }
    }

    void updateTerse(uint32_t localId,
                     float px, float py, float pz,
                     float vx, float vy, float vz,
                     float rx, float ry, float rz, float rw,
                     float avx, float avy, float avz) {
        std::unique_lock lock(_mutex);
        auto it = _objects.find(localId);
        if (it != _objects.end()) {
            CSceneObject& o = it->second;
            o.posX = px; o.posY = py; o.posZ = pz;
            o.velX = vx; o.velY = vy; o.velZ = vz;
            o.rotX = rx; o.rotY = ry; o.rotZ = rz; o.rotW = rw;
            o.angVelX = avx; o.angVelY = avy; o.angVelZ = avz;
            /* R1 (scSnap): name this moved lid on the XFORM ring. Inside the
             * found-and-written block only — a terse for an absent lid mutates
             * nothing and must push nothing. Before _transformGen++ so a drain
             * that observes the new tgen also finds the entry. */
            pushXform(localId);
            _transformGen++;
            /* Note: _generation NOT bumped — matches Haskell behavior */
            /* [SEATKEEP-CNT] own terse for a kept avatar. Nothing kept = this one empty() check. */
            if (!_skLive.empty()) skTouchLocked(localId, SK_TERSE);
        }
    }

    void updateSound(const uint8_t fullId[16],
                     const uint8_t* soundUUID,
                     float gain, uint8_t flags, float radius) {
        std::unique_lock lock(_mutex);
        uint32_t lid = findByUuidUnsafe(fullId);  /* BUG-A3-002: caller holds unique_lock */
        if (lid == 0) return;
        auto it = _objects.find(lid);
        if (it == _objects.end()) return;
        CSceneObject& o = it->second;
        if (soundUUID) {
            o.hasSoundUUID = 1;
            std::memcpy(o.soundUUID, soundUUID, 16);
        } else {
            o.hasSoundUUID = 0;
            std::memset(o.soundUUID, 0, 16);
        }
        o.soundGain = gain;
        o.soundFlags = flags;
        o.soundRadius = radius;
        _generation++;
        /* CONTENT-ONLY (sound): intentionally NOT _structGen — no existence/parenting
         * change, and no draw-builder snapshot consumer reads sound fields. */
        pushChange(CHANGE_ADD, lid, _generation.load());  /* treated as modify */
    }

    void updateSoundGain(const uint8_t fullId[16], float gain) {
        std::unique_lock lock(_mutex);
        uint32_t lid = findByUuidUnsafe(fullId);  /* BUG-A3-002: caller holds unique_lock */
        if (lid == 0) return;
        auto it = _objects.find(lid);
        if (it == _objects.end()) return;
        it->second.soundGain = gain;
        /* R1b (scSnap): journal the gain write so the snapshot sees it, mirroring
         * updateSound (W9). Legacy left this off-journal (W10) — a stale-forever
         * soundGain row. Ships DEFAULT ON; opt-out OPENGIRL_SCENE_GAIN_JOURNAL=0
         * restores the legacy (no-bump) behavior for A/B only. */
        if (gainJournalEnabled()) {
            _generation++;
            pushChange(CHANGE_ADD, lid, _generation.load());
        }
    }

    void updateTextureIds(const uint8_t fullId[16],
                          const uint8_t* texIds, uint8_t count) {
        std::unique_lock lock(_mutex);
        uint32_t lid = findByUuidUnsafe(fullId);  /* BUG-A3-002: caller holds unique_lock */
        if (lid == 0) return;
        auto it = _objects.find(lid);
        if (it == _objects.end()) return;
        CSceneObject& o = it->second;
        indexDelObject(o);   /* [JOURNALFIX] textureIDs are index keys — retire before rewrite */
        uint8_t n = count < SCENE_MAX_TEX_IDS ? count : SCENE_MAX_TEX_IDS;
        for (uint8_t i = 0; i < n; i++) {
            std::memcpy(o.textureIDs[i], texIds + i * 16, 16);
        }
        o.texIdCount = n;
        indexAddObject(o);   /* [JOURNALFIX] re-index under the new texture set */
        /* Do NOT touch faceCount — it's set by scene_insert for faceData access */
        _generation++;
        /* CONTENT-ONLY (textures): intentionally NOT _structGen. The C3 skinned build
         * DOES read textureIDs from the snapshot (resolveSkinnedFaceMat), so C3 uses a
         * gen-exact key (not structGen) and still refetches on this bump; C2 does not
         * read textures and safely reuses across it via the structGen key. */
        /* Bump _transformGen: texture ID changes affect the visibility classifier
           (isNonSentinel check). Without this, draw cache serves stale classification
           after sentinel→baked swap, causing sdc drops post-TP. */
        _transformGen++;
        pushChange(CHANGE_ADD, lid, _generation.load());
    }

    void updateFaceData(const uint8_t fullId[16],
                        const CTextureEntry* faces, uint8_t count) {
        std::unique_lock lock(_mutex);
        uint32_t lid = findByUuidUnsafe(fullId);  /* BUG-A3-002: caller holds unique_lock */
        if (lid == 0) return;
        auto it = _objects.find(lid);
        if (it == _objects.end()) return;
        CSceneObject& o = it->second;
        indexDelObject(o); // legacy TE material IDs are now owner-index keys
        uint8_t n = count < SCENE_MAX_FACES ? count : SCENE_MAX_FACES;
        for (uint8_t i = 0; i < n; i++) {
            o.faceData[i] = faces[i];
        }
        o.faceCount = n;
        indexAddObject(o);
        _generation++;
        /* CONTENT-ONLY (per-face TE): intentionally NOT _structGen (see updateTextureIds).
         * C3 reads faceData from the snapshot, so it stays gen-exact; C2 does not. */
        /* Do NOT bump _transformGen — the baked texture reapply at the same
           time already bumps it. Double-bumping creates a timing window where
           draw cache rebuilds while dedup is draining, causing AV. Face data
           will be picked up on the next natural cache miss. */
        pushChange(CHANGE_ADD, lid, _generation.load());
    }

    void updateGLTFOverride(uint32_t localId,
                            uint8_t faceIndex,
                            const uint8_t uuid[16]) {
        std::unique_lock lock(_mutex);
        auto it = _objects.find(localId);
        if (it == _objects.end()) return;
        CSceneObject& o = it->second;

        /* Find existing entry for this face, or add new. SINGLE-EXIT so BOTH the
         * update-existing and add-new paths journal the change identically — the old
         * early-return on the update-existing branch left HOLE #8 open (a retained
         * draw whose gltf override UUID changed served the STALE material until an
         * unrelated gen bump / the mod-31 backstop caught it). */
        /* [OVR-MRE] gap 3a (Envy ruling BCCARRY_B2B4): a null uuid = the face's override
         * names no base texture -> drop the face's entry (order kept), so the face falls
         * back to its material's own base texture; journaled like any other change. */
        static const uint8_t kNullUuid[16] = {};
        const bool clearFace = std::memcmp(uuid, kNullUuid, 16) == 0;
        bool changed = false;
        indexDelObject(o);   /* [JOURNALFIX] gltfOverrideUUIDs are index keys */
        for (uint8_t i = 0; i < o.gltfOverrideCount; i++) {
            if (o.gltfOverrideFaces[i] == faceIndex) {
                if (clearFace) {
                    for (uint8_t j = i + 1; j < o.gltfOverrideCount; j++) {
                        o.gltfOverrideFaces[j - 1] = o.gltfOverrideFaces[j];
                        std::memcpy(o.gltfOverrideUUIDs[j - 1], o.gltfOverrideUUIDs[j], 16);
                    }
                    o.gltfOverrideCount--;
                } else {
                    std::memcpy(o.gltfOverrideUUIDs[i], uuid, 16);
                }
                changed = true;
                break;
            }
        }
        if (!changed && !clearFace && o.gltfOverrideCount < SCENE_MAX_FACES) {
            uint8_t idx = o.gltfOverrideCount;
            o.gltfOverrideFaces[idx] = faceIndex;
            std::memcpy(o.gltfOverrideUUIDs[idx], uuid, 16);
            o.gltfOverrideCount++;
            changed = true;
        }
        indexAddObject(o);   /* [JOURNALFIX] unconditional twin of the del above — the
                              * buffer-full no-op path must still restore the old keys */
        if (changed) {
            /* CONTENT-ONLY (gltf override), mirroring updateSound (:345-348): bump
             * _generation ONLY. NOT _structGen (would re-arm the collect WARM->LOADING
             * mega-stall COLLECT_TRIGGER_V2 was built to kill) and NOT _transformGen
             * (gltfOverride does not feed the isNonSentinel visibility classifier). The
             * retained-draw fingerprint already hashes soGLTFOverrides, so the draw side
             * self-heals once the journal carries the change. Closes HOLE #8 (Stage D). */
            _generation++;
            _gltfGenBump.fetch_add(1, std::memory_order_relaxed);
            pushChange(CHANGE_ADD, localId, _generation.load());  /* treated as modify */
        }
        /* buffer-full no-op (face not found AND gltfOverrideCount == SCENE_MAX_FACES)
         * correctly leaves the journal untouched — nothing was written. */
    }

    /* [OVR-BC] per-face override factors (bc / am / ac / ds; [OVR-MRE] + mf / rf / ec). The override message carries
     * the whole override of each face it lists, so each call REPLACES that face's record;
     * mask 0 removes it. Lock order _mutex -> _ovrFactorMutex; the render-side reader takes
     * only _ovrFactorMutex (leaf), never _mutex. A change journals exactly like
     * updateGLTFOverride (content-only _generation bump + CHANGE_ADD), so the lid joins the
     * next delta walk and its faces re-resolve against the new factors. */
    void updateGLTFOverrideFactors(uint32_t localId, uint8_t faceIndex, const COvrFactors& in) {
        std::unique_lock lock(_mutex);
        auto it = _objects.find(localId);
        if (it == _objects.end()) return;
        COvrFactors f = in;
        f.mask &= (SCENE_OVR_BC | SCENE_OVR_AM | SCENE_OVR_AC | SCENE_OVR_DS
                   | SCENE_OVR_MF | SCENE_OVR_RF | SCENE_OVR_EC);
        f.pad = 0;
        if (!(f.mask & SCENE_OVR_BC)) std::memset(f.baseColor, 0, sizeof(f.baseColor));
        if (!(f.mask & SCENE_OVR_AM)) f.alphaMode = 0;
        if (!(f.mask & SCENE_OVR_AC)) f.alphaCutoff = 0.0f;
        if (!(f.mask & SCENE_OVR_DS)) f.doubleSided = 0;
        if (!(f.mask & SCENE_OVR_MF)) f.metallic = 0.0f;
        if (!(f.mask & SCENE_OVR_RF)) f.roughness = 0.0f;
        if (!(f.mask & SCENE_OVR_EC)) std::memset(f.emissive, 0, sizeof(f.emissive));
        bool changed = false;
        {
            std::unique_lock fl(_ovrFactorMutex);
            OvrFactorSet& s = _ovrFactors[localId];
            if (std::memcmp(s.fullId, it->second.fullId, 16) != 0) {   /* new object on this lid */
                changed = s.count != 0;
                std::memcpy(s.fullId, it->second.fullId, 16);
                s.count = 0;
            }
            uint8_t i = 0;
            while (i < s.count && s.face[i] != faceIndex) ++i;
            if (i < s.count) {
                if (f.mask == 0) {
                    s.face[i] = s.face[s.count - 1];
                    s.f[i] = s.f[s.count - 1];
                    --s.count;
                    changed = true;
                } else if (std::memcmp(&s.f[i], &f, sizeof(f)) != 0) {
                    s.f[i] = f;
                    changed = true;
                }
            } else if (f.mask != 0 && s.count < SCENE_MAX_FACES) {
                s.face[s.count] = faceIndex;
                s.f[s.count] = f;
                ++s.count;
                changed = true;
            }
            if (s.count == 0) _ovrFactors.erase(localId);
            _ovrFactorLids.store((uint32_t)_ovrFactors.size(), std::memory_order_relaxed);
        }
        if (changed) {
            _generation++;
            pushChange(CHANGE_ADD, localId, _generation.load());  /* treated as modify */
        }
    }

    bool getGLTFOverrideFactors(uint32_t localId, const uint8_t fullId[16], uint8_t faceIndex,
                                COvrFactors& out) const {
        if (_ovrFactorLids.load(std::memory_order_relaxed) == 0) return false;
        std::shared_lock fl(_ovrFactorMutex);
        auto it = _ovrFactors.find(localId);
        if (it == _ovrFactors.end() || std::memcmp(it->second.fullId, fullId, 16) != 0) return false;
        const OvrFactorSet& s = it->second;
        for (uint8_t i = 0; i < s.count; ++i)
            if (s.face[i] == faceIndex) { out = s.f[i]; return true; }
        return false;
    }

    void clear() {
        std::unique_lock lock(_mutex);
        {
            std::unique_lock fl(_ovrFactorMutex);   /* [OVR-BC] the side store follows the scene */
            _ovrFactors.clear();
            _ovrFactorLids.store(0, std::memory_order_relaxed);
        }
        skClearLocked();   /* [SEATKEEP-CNT] before the rows go: the row lists what this clear drops */
        _objects.clear();
        _assetToLids.clear();   /* [JOURNALFIX] durable index follows the store */
        _uuidIndex.clear();
        _childIndex.clear();
        _sheltered.clear();
        _shelterByUuid.clear();
        _pendingCache.clear();
        _pendingByParent.clear();   /* W1 index follows the map */
        _completedCacheParts.clear();
        ++_cacheEpoch;
        _admittedParts.clear();
        _arrivalActive = false;
        _arrivalRootLid = 0;
        _arrivalBeardState = 0;
        _arrivalLogged = false;
        _handoffOpenFast.store(false, std::memory_order_release);
        _censusOpenFast.store(false, std::memory_order_release);
        _partialOpen = false;
        _partialAccumMs = 0;
        /* refresh() owns the durable high-water.  Only an explicit arm may
         * carry it across this clear; ordinary clears cannot inject stale SELF. */
        _arrivalPending = _shelterArmed && !_stableShelter.empty();
        _shelterArmed = false;
        if (!_arrivalPending) {
            // Logout/new login is not a teleport: don't carry another session's
            // outfit high-water (even if the same account logs in again).
            _stableShelter.clear();
            _stableExpectedParts = 0;
            _stableRootLid = 0;
            _stableMeshHeadParts.clear();
            _knownMeshHeadParts.clear();
            _expectedParts.clear();
        }
        _generation++;
        _transformGen++;
        _structGen++;   /* STRUCTURAL: existence (clear all) */
        _sgClear++;     /* churn-source: one per clear() */
        /* L2-R3: EXPLICIT lane-mirror invalidation on the TP / region edge.
         * _structGen alone would already force a rebuild, but an invalidation
         * nobody counts is one nobody can prove ran - this channel is observed
         * separately and reported as `dropClear`. */
        g_laneClearEpoch.fetch_add(1, std::memory_order_release);
        /* Clear change log — after clear, delta is meaningless */
        _changeLogHead = 0;
        _changeLogCount = 0;
        /* R1 (scSnap): reset the XFORM ring generation to mirror the content ring.
         * The bumped g_laneClearEpoch (above, :797) is the SINGLE epoch (F8) both
         * drains check, so a pre-clear cursor is refused regardless; this reset just
         * keeps the ring aligned. _mutSeq / _contentPushed / _xformPushed are the
         * monotone ordinal counters and are NEVER reset (they survive clear()). */
        _xformHead = 0;
        /* Lane A rung #2: the mirror follows the store; ring entries up to here are pre-clear. */
        _xfSlot.clear(); _xfRows.clear(); _xfStamp.clear(); _xfLid.clear();
        _xfClearSeq = _mutSeq;
    }

    /* Read ops — shared lock */

    /* Mission 44a: continuously retain the largest authoritative SELF closure
     * observed in this session.  A rotating incomplete ingress cohort can grow
     * this high-water but cannot shrink it.  Rows marked as shelter provenance
     * never seed the next high-water. */
    uint32_t refreshPartShelter(const uint8_t rootUuid[16], uint32_t expectedLid) {
        if (!rootUuid) return 0;
        std::unique_lock lock(_mutex);
        if (_arrivalActive && _admittedParts.size() < _expectedParts.size())
            return _stableExpectedParts;
        const uint32_t root = resolveAvatarRootLocked(rootUuid, expectedLid);
        if (root == 0) {
            std::printf("[PART-SHELTER] refresh: root UNRESOLVED expectedLid=%u stable=%u objects=%zu\n",
                        expectedLid, _stableExpectedParts, _objects.size());
            std::fflush(stdout);
            return _stableExpectedParts;
        }
        uint32_t flags = 0, direct = 0;
        std::vector<CSceneObject> rows;
        collectClosureLocked(root, true, rows, direct, flags);
        if (rows.size() <= 1) {
            std::printf("[PART-SHELTER] refresh: root=%u has no closure rows (rows=%zu direct=%u flags=%u) stable=%u\n",
                        root, rows.size(), direct, flags, _stableExpectedParts);
            std::fflush(stdout);
        }
        std::unordered_set<std::string> partIds;
        std::unordered_set<std::string> meshHeadParts;
        for (const CSceneObject& row : rows) {
            if (row.pcode == PCODE_AVATAR) continue;
            const std::string key = uuidKey(row.fullId);
            partIds.insert(key);
            auto mh = _knownMeshHeadParts.find(key);
            if (row.hasMeshID && mh != _knownMeshHeadParts.end()
                && mh->second == uuidKey(row.meshID))
                meshHeadParts.insert(key);
        }
        const uint32_t parts = static_cast<uint32_t>(partIds.size());
        if (rows.empty() || (parts < _stableExpectedParts && !_stableShelter.empty()))
            return _stableExpectedParts;
        _stableShelter.swap(rows);
        _stableMeshHeadParts.swap(meshHeadParts);
        _stableExpectedParts = parts;
        _stableRootLid = root;
        std::memcpy(_stableOwnerUuid, rootUuid, 16);
        return _stableExpectedParts;
    }

    uint32_t armPartShelter(const uint8_t rootUuid[16]) {
        std::unique_lock lock(_mutex);
        _shelterArmed = rootUuid && !_stableShelter.empty()
            && std::memcmp(rootUuid, _stableOwnerUuid, 16) == 0;
        return _shelterArmed ? _stableExpectedParts : 0;
    }

    bool partShelterHandoffOpen() const noexcept {
        return _handoffOpenFast.load(std::memory_order_acquire);
    }

    bool partShelterIsSynthetic(uint32_t lid) const {
        std::shared_lock lock(_mutex);
        return _sheltered.count(lid) != 0;
    }

    uint64_t cachedAttachmentEpoch() const {
        std::shared_lock lock(_mutex);
        return _cacheEpoch;
    }

    uint32_t expireCachedAttachment(const uint8_t uuid[16], uint64_t epoch) {
        std::unique_lock lock(_mutex);
        return expireCachedAttachmentLocked(uuid, epoch);
    }

    uint32_t expireCachedAttachmentLocked(const uint8_t uuid[16], uint64_t epoch) {
        if (epoch != _cacheEpoch) return 0;
        /* 2026-09-13 (owner-account crowded soak): a wire KillObject that names the SELF AVATAR
         * row itself (the sim re-creates the agent object during arrival churn; it is never a
         * "detach") used to be treated as an explicit detach of the whole closure: `relevant`
         * matched the avatar row inside _stableShelter, the fixpoint closed over every part,
         * the on-screen sheltered copies were erased AND the durable high-water was pruned to
         * zero -- so the parts vanished mid-stop and the next teleport could not re-arm
         * ("[PART-SHELTER] refresh: root UNRESOLVED ... stable=0"). The shelter owner is not
         * an attachment; only a part can be explicitly detached. */
        if (std::memcmp(uuid, _stableOwnerUuid, 16) == 0) return 0;
        {
            const uint32_t lid = findByUuidUnsafe(uuid);
            const auto it = _objects.find(lid);
            if (it != _objects.end() && it->second.pcode == PCODE_AVATAR) return 0;
        }
        const std::string rootKey = uuidKey(uuid);
        bool relevant = _shelterByUuid.count(rootKey) || _pendingCache.count(rootKey);
        for (const auto& row : _stableShelter)
            relevant |= uuidKey(row.fullId) == rootKey;
        if (insWEnabled()) relevant |= _pendingByParent.count(rootKey) != 0;   /* W1: == "some pending row names rootKey as parent" */
        else for (const auto& entry : _pendingCache) relevant |= entry.second.parent == rootKey;   /* OPENGIRL_INSERT_W=0 */
        // Ordinary world KillObject bursts should not scan the entire scene
        // per UUID. Only an actual cached subtree needs continuity expiry.
        if (!relevant) {
            const auto ui = _uuidIndex.find(hashUuid(uuid));
            if (ui != _uuidIndex.end()) {
                std::vector<uint32_t> queue{ui->second};
                std::unordered_set<uint32_t> seen;
                for (size_t i=0; i<queue.size() && !relevant; ++i) {
                    if (!seen.insert(queue[i]).second) continue;
                    relevant |= _sheltered.count(queue[i]) != 0;
                    const auto ci = _childIndex.find(queue[i]);
                    if (ci != _childIndex.end()) queue.insert(queue.end(),ci->second.begin(),ci->second.end());
                }
            }
        }
        if (!relevant) return 0;
        std::unordered_set<std::string> expired{rootKey};
        // Close over UUID parents in pending restores and over local parents in
        // the durable source snapshot. An explicit detach must not resurrect
        // either a root or a child on the next teleport.
        bool grew = true;
        while (grew) {
            const size_t before = expired.size();
            for (const auto& entry : _pendingCache)
                if (expired.count(entry.second.parent)) expired.insert(entry.first);
            std::unordered_set<uint32_t> parents;
            for (const auto& row : _stableShelter)
                if (expired.count(uuidKey(row.fullId))) parents.insert(row.localId);
            for (const auto& row : _stableShelter)
                if (parents.count(row.parentId)) expired.insert(uuidKey(row.fullId));
            for (const auto& entry : _objects) {
                const auto p = _objects.find(entry.second.parentId);
                if (p != _objects.end() && expired.count(uuidKey(p->second.fullId)))
                    expired.insert(uuidKey(entry.second.fullId));
            }
            grew = expired.size() != before;
        }
        uint32_t removed = 0;
        const uint64_t gen = _generation.load() + 1;
        for (const auto& key : expired) {
            pendingEraseLocked(key);   /* W1: map + parent index */
            _completedCacheParts.erase(key);
            _expectedParts.erase(key);
            _admittedParts.erase(key);
            _stableMeshHeadParts.erase(key);
            auto si = _shelterByUuid.find(key);
            if (si == _shelterByUuid.end()) continue;
            const uint32_t lid = si->second;
            auto oi = _objects.find(lid);
            if (oi != _objects.end() && _sheltered.count(lid) && uuidKey(oi->second.fullId)==key) {
                indexDelObject(oi->second);
                childIndexRemove(oi->second.parentId, lid);
                _objects.erase(oi);
                pushChange(CHANGE_REMOVE, lid, gen);
                ++removed;
            }
            _sheltered.erase(lid);
            _shelterByUuid.erase(si);
        }
        {
            /* 2026-09-13 diagnostic: the durable high-water must never silently shrink. */
            size_t pruned = 0;
            for (const CSceneObject& row : _stableShelter)
                if (expired.count(uuidKey(row.fullId))) ++pruned;
            if (pruned) {
                char hex[33]; for (int i = 0; i < 16; ++i) std::snprintf(hex + i * 2, 3, "%02x", uuid[i]);
                std::printf("[PART-SHELTER] expire %s prunes %zu of %zu stable rows (expired=%zu removedCopies=%u)\n",
                            hex, pruned, _stableShelter.size(), expired.size(), removed);
                std::fflush(stdout);
            }
        }
        _stableShelter.erase(std::remove_if(_stableShelter.begin(), _stableShelter.end(),
            [&](const CSceneObject& row) { return expired.count(uuidKey(row.fullId)); }),
            _stableShelter.end());
        _stableExpectedParts = static_cast<uint32_t>(std::count_if(
            _stableShelter.begin(), _stableShelter.end(),
            [](const CSceneObject& row) { return row.pcode != PCODE_AVATAR; }));
        if (removed) { _generation++; _transformGen++; _structGen++; _sgRemove++; }
        if (_shelterByUuid.empty() && _admittedParts.size() >= _expectedParts.size())
            _handoffOpenFast.store(false, std::memory_order_release);
        return removed;
    }

    /* Mission 44d, PIN_RENDER producer. The caller has already consumed the
     * unchanged mesh classifier. Persist only identity + mesh identity, and
     * only for an authoritative object in this avatar's attachment closure.
     * A later same-UUID mesh swap cannot inherit the mark accidentally. */
    void notePartMeshHead(uint32_t avatarLid, uint32_t objectLid) {
        if (avatarLid == 0 || objectLid == 0) return;
        std::unique_lock lock(_mutex);
        auto oi = _objects.find(objectLid);
        if (oi == _objects.end() || _sheltered.count(objectLid)
            || !oi->second.hasMeshID) return;
        uint32_t lid = objectLid;
        bool belongs = false;
        for (uint32_t depth = 0; depth < 64 && lid != 0; ++depth) {
            auto it = _objects.find(lid);
            if (it == _objects.end()) break;
            if (it->second.pcode == PCODE_AVATAR) {
                belongs = it->second.localId == avatarLid;
                break;
            }
            lid = it->second.parentId;
        }
        if (!belongs) return;
        _knownMeshHeadParts[uuidKey(oi->second.fullId)] =
            uuidKey(oi->second.meshID);
    }

    bool shelteredPartMeshHead(uint32_t avatarLid) const {
        if (!_handoffOpenFast.load(std::memory_order_acquire)) return false;
        std::shared_lock lock(_mutex);
        if (!_arrivalActive || avatarLid != _arrivalRootLid) return false;
        for (const std::string& key : _stableMeshHeadParts) {
            auto si = _shelterByUuid.find(key);
            if (si != _shelterByUuid.end() && _sheltered.count(si->second))
                return true;
        }
        return false;
    }

    uint32_t avatarClosure(const uint8_t rootUuid[16], uint32_t expectedLid,
                           bool authOnly, CSceneObject* out, uint32_t cap,
                           uint32_t& rootOut, uint32_t& directOut,
                           uint32_t& flagsOut, uint64_t& generationOut) const {
        std::shared_lock lock(_mutex);
        generationOut = _generation.load(std::memory_order_acquire);
        rootOut = rootUuid ? resolveAvatarRootLocked(rootUuid, expectedLid) : 0;
        directOut = 0;
        flagsOut = 0;
        if (rootOut == 0) return 0;
        std::vector<CSceneObject> rows;
        collectClosureLocked(rootOut, authOnly, rows, directOut, flagsOut);
        const uint32_t required = static_cast<uint32_t>(rows.size());
        const uint32_t n = std::min(required, cap);
        if (required > cap) flagsOut |= 4u;
        if (out) for (uint32_t i = 0; i < n; ++i) out[i] = rows[i];
        return required;
    }

    uint32_t shelteredLidForReplacement(uint32_t realLid) const {
        if (!_handoffOpenFast.load(std::memory_order_acquire)) return 0;
        std::shared_lock lock(_mutex);
        auto it = _objects.find(realLid);
        if (it == _objects.end() || _sheltered.count(realLid)) return 0;
        const std::string key = uuidKey(it->second.fullId);
        auto si = _shelterByUuid.find(key);
        return si == _shelterByUuid.end() ? 0 : si->second;
    }

    uint32_t admitPartReplacement(uint32_t realLid) {
        if (!_handoffOpenFast.load(std::memory_order_acquire)) return 0;
        std::unique_lock lock(_mutex);
        return admitPartReplacementLocked(realLid);
    }

    /* Caller holds _mutex exclusively; shared by world draw admission and
     * authoritative HUD arrival. No graphics or palette work occurs here. */
    uint32_t admitPartReplacementLocked(uint32_t realLid) {
        auto real = _objects.find(realLid);
        if (real == _objects.end() || _sheltered.count(realLid)) return 0;
        const std::string key = uuidKey(real->second.fullId);
        if (_expectedParts.count(key)) _admittedParts.insert(key);

        uint32_t syntheticLid = 0;
        auto si = _shelterByUuid.find(key);
        if (si != _shelterByUuid.end()) {
            _completedCacheParts.insert(key);
            syntheticLid = si->second;
            auto syn = _objects.find(syntheticLid);
            // A LocalID is not an identity. Verify both UUID and provenance
            // before erasing; an authoritative arrival must never be retired.
            if (syn != _objects.end() && _sheltered.count(syntheticLid) &&
                std::memcmp(syn->second.fullId, real->second.fullId, 16) == 0) {
                const uint64_t nextGen = _generation.load() + 1;
                reparentChildrenLocked(syntheticLid, realLid, nextGen);
                indexDelObject(syn->second);
                childIndexRemove(syn->second.parentId, syntheticLid);
                _objects.erase(syn);
                _sheltered.erase(syntheticLid);
                pushChange(CHANGE_REMOVE, syntheticLid, nextGen);
                _generation++;
                _transformGen++;
                _structGen++;
                _sgRemove++;
            }
            _shelterByUuid.erase(si);
        }
        closePartialWindowIfCoveredLocked();
        if (_shelterByUuid.empty() && _admittedParts.size() >= _expectedParts.size())
            _handoffOpenFast.store(false, std::memory_order_release);
        return syntheticLid;
    }

    void setPartBeardState(uint32_t avatarLid, uint32_t state) {
        if (!_censusOpenFast.load(std::memory_order_acquire)) return;
        std::unique_lock lock(_mutex);
        if (_arrivalActive && !_arrivalLogged && avatarLid == _arrivalRootLid)
            _arrivalBeardState = state > 2u ? 2u : state;
    }

    /* [SEATKEEP-CNT] ledger totals (the skRowLocked numbers). unresolved = kept lids whose row is
     * still present; a kept lid whose row is gone adds to goneOther here without being moved. */
    void seatKeepCensus(CSeatKeepCensus& out) const {
        std::shared_lock lock(_mutex);
        std::memset(&out, 0, sizeof(out));
        uint32_t live = 0, gone = 0;
        for (const auto& e : _skLive) {
            if (_objects.find(e.first) != _objects.end()) ++live; else ++gone;
        }
        out.kept = _skCnt[SK_KEPT];
        out.full = _skCnt[SK_FULL];
        out.terse = _skCnt[SK_TERSE];
        out.kill = _skCnt[SK_KILL];
        out.replace = _skCnt[SK_REPLACE];
        out.lidReuse = _skCnt[SK_REUSE];
        out.goneOther = _skCnt[SK_GONE] + gone;
        out.clearDropped = _skCnt[SK_CLEAR];
        out.unresolved = live;
        out.enabled = seatKeepEnabled() ? 1u : 0u;
    }

    bool partCensus(CPartAdmissionCensus& out) const {
        std::shared_lock lock(_mutex);
        std::memset(&out, 0, sizeof(out));
        if (!_arrivalActive) return false;
        fillCensusLocked(out, std::chrono::steady_clock::now());
        return true;
    }

    /* One physical line per arrival.  Five seconds is an observation bound,
     * not a retirement deadline: missing replacements remain sheltered after
     * the line and across subsequent frames. */
    void tickPartShelter() {
        std::unique_lock lock(_mutex);
        if (!_arrivalActive || _arrivalLogged) return;
        const auto now = std::chrono::steady_clock::now();
        const auto age = std::chrono::duration_cast<std::chrono::milliseconds>(
                             now - _arrivalStart).count();
        if (age < 5000) return;
        CPartAdmissionCensus c{};
        fillCensusLocked(c, now);
        const char* beard = c.beardState == 1 ? "suppressed"
                           : c.beardState == 2 ? "fail-open" : "system";
        const char* status = c.admittedParts == c.expectedParts ? "complete"
                           : c.shelteredParts != 0 ? "sheltered-persist"
                           : "incomplete";
        std::printf("[PART-ADMISSION] arrival=%u expected=%u admitted=%u "
                    "sheltered=%u partial-window-ms=%u beard-state=%s "
                    "mode=%s status=%s\n",
                    c.arrival, c.expectedParts, c.admittedParts,
                    c.shelteredParts, c.partialWindowMs, beard,
                    c.enabled ? "fixed" : "control", status);
        std::fflush(stdout);
        _arrivalLogged = true;
        _censusOpenFast.store(false, std::memory_order_release);
    }

    uint64_t generation() const {
        return _generation.load(std::memory_order_acquire);
    }

    uint64_t transformGeneration() const {
        return _transformGen.load(std::memory_order_acquire);
    }

    /* lane-HPFEED [FOLLOWGATHER] G1-global: both gens under one shared_lock (scene_get_gens_locked). */
    void gensLocked(uint64_t& g, uint64_t& t) const {
        sclBump(SCENE_LOCK_SITE_FOLLOWGENS);
        std::shared_lock lock(_mutex);
        g = _generation.load(std::memory_order_acquire);
        t = _transformGen.load(std::memory_order_acquire);
    }

    uint64_t structGeneration() const {
        return _structGen.load(std::memory_order_acquire);
    }

    void structGenCounters(uint64_t& insNew, uint64_t& repReparent,
                           uint64_t& repQuiet, uint64_t& rem, uint64_t& clr) const {
        insNew      = _sgInsertNew.load(std::memory_order_acquire);
        repReparent = _sgReplaceReparent.load(std::memory_order_acquire);
        repQuiet    = _sgReplaceQuiet.load(std::memory_order_acquire);
        rem         = _sgRemove.load(std::memory_order_acquire);
        clr         = _sgClear.load(std::memory_order_acquire);
    }

    /* Public numeric accessor for the 3-way replace mode (0=V3_ALWAYS,1=SURGICAL,2=LEGACY_V4)
     * — draw_builder gates its snapshot content-refresh route on ==1 via
     * scene_get_snap_replace_mode(). Forwards to the private read-once classifier. */
    uint32_t snapReplaceModeNum() const { return (uint32_t)snapReplaceStructMode(); }

    uint64_t gltfBumpCount() const {
        return _gltfGenBump.load(std::memory_order_acquire);
    }

    uint32_t count() const {
        std::shared_lock lock(_mutex);
        return static_cast<uint32_t>(_objects.size());
    }

    /* Standing-avatar instrument (2026-08-20): census the authoritative store,
     * not the root-seeded nearby projection.  A retained child whose immediate
     * parent is absent is precisely the class objectsRaw cannot contain. */
    uint32_t getStoreOrphans(CSceneOrphan* outBuf, uint32_t maxOut) const {
        std::shared_lock lock(_mutex);
        uint32_t total = 0;
        for (const auto& [lid, obj] : _objects) {
            if (obj.parentId == 0 || _objects.find(obj.parentId) != _objects.end()) {
                continue;
            }
            if (outBuf && total < maxOut) {
                CSceneOrphan& row = outBuf[total];
                row.childId = lid;
                row.missingParentId = obj.parentId;
                std::memcpy(row.fullId, obj.fullId, 16);
                row.pcode = obj.pcode;
                row.state = obj.state;
                row.hasMeshID = obj.hasMeshID;
                std::memcpy(row.meshID, obj.meshID, 16);
            }
            ++total;
        }
        return total;
    }

    /* SLIM two-tier (2026-07-06): project the ~140 B resident tier from a full struct.
     * SINGLE source of truth — used by getNearbySlim (P3) AND getObjectsSlimBatch (T2
     * partial re-read). Every copied field is listed against its consumer in the SlimObj
     * decl (scene_object_manager.h). Keep in lock-step with that field list. */
    static inline void projectSlim(const CSceneObject& o, SlimObj& s) {
        s.localId  = o.localId;
        std::memcpy(s.fullId, o.fullId, 16);
        s.pcode    = o.pcode;
        s.state    = o.state;
        s.parentId = o.parentId;
        s.posX = o.posX; s.posY = o.posY; s.posZ = o.posZ;
        s.rotX = o.rotX; s.rotY = o.rotY; s.rotZ = o.rotZ; s.rotW = o.rotW;
        s.scaleX = o.scaleX; s.scaleY = o.scaleY; s.scaleZ = o.scaleZ;
        s.angVelX = o.angVelX; s.angVelY = o.angVelY; s.angVelZ = o.angVelZ;
        s.volume = o.volume;
        s.faceCount  = o.faceCount;
        s.texIdCount = o.texIdCount;
        s.hasMeshID = o.hasMeshID;
        std::memcpy(s.meshID, o.meshID, 16);
        s.isSculpt    = o.isSculpt;
        s.hasSculptID = o.hasSculptID;
        std::memcpy(s.sculptID, o.sculptID, 16);
        s.sculptType  = o.sculptType;
    }

    /* Shared nearby-set membership: Phase 1 (root scan) + Phase 2 (child BFS). The FULL
     * (getNearbyObjects) and SLIM (getNearbySlim) paths BOTH call this, so the slim
     * localId set is bit-identical to the full one BY CONSTRUCTION — the "no under-
     * inclusion = ship-fail" invariant is structural, not a duplicated-code promise.
     * Caller holds the shared_lock and passes the post-lock time point (nbT1) for the
     * [FRUSTQ-DECOMP] P1/P2 timing; returns the post-P2 time point for P3 timing. */
    std::chrono::steady_clock::time_point
    computeNearbySetLocked(float camX, float camY, float camZ, float drawDist,
                           std::chrono::steady_clock::time_point nbT1,
                           std::unordered_set<uint32_t>& allNearby) const {
        /* Phase 1: find nearby root objects (parentId==0, valid PCode) */
        std::unordered_set<uint32_t> nearbyRoots;
        nearbyRoots.reserve(512);

        /* R93p SEATED-AVATAR MEMBERSHIP PROBE (2026-09-21; OPENGIRL_NEARBY_MISS=1, default OFF).
         * Line (A) below skips every non-root unconditionally, so a SEATED avatar's own distance is
         * never tested -- it can only enter through its parent's chain. This prints, per skipped
         * avatar, the test that IS consulted (the parent) beside the one that is NOT (itself).
         * selfInRange=1 with parInRange=0 CONFIRMS the mechanism; parInRange=1 REFUTES it. */
        static const int s_nbMissOn = []() {
            const char* e = og_getenv("OPENGIRL_NEARBY_MISS");
            return (e && *e) ? 1 : 0;
        }();
        static uint32_t s_nbMissPrinted = 0;
        for (const auto& [lid, obj] : _objects) {
            if (obj.parentId != 0) {
                if (s_nbMissOn && obj.pcode == PCODE_AVATAR && s_nbMissPrinted < 40u) {
                    ++s_nbMissPrinted;
                    auto pit = _objects.find(obj.parentId);
                    const bool parExists = (pit != _objects.end());
                    const bool selfIn = rootInRange(obj.posX, obj.posY, obj.posZ,
                                                    obj.scaleX, obj.scaleY, obj.scaleZ,
                                                    camX, camY, camZ, drawDist);
                    const bool parIn = parExists && rootInRange(pit->second.posX, pit->second.posY,
                                                    pit->second.posZ, pit->second.scaleX,
                                                    pit->second.scaleY, pit->second.scaleZ,
                                                    camX, camY, camZ, drawDist);
                    std::printf("[NEARBY-MISS] avLID=%u par=%u selfInRange=%d parExists=%d parInRange=%d\n",
                                (unsigned)lid, (unsigned)obj.parentId,
                                selfIn ? 1 : 0, parExists ? 1 : 0, parIn ? 1 : 0);
                    std::fflush(stdout);
                }
                continue;
            }
            if (obj.pcode != PCODE_PRIM && obj.pcode != PCODE_AVATAR) continue;

            /* R2 (scSnap): THE ONE root predicate (rootInRange, noinline, above the
             * class) — the same body the snapshot mirror scan, seam flip test and
             * oracles call, so parity is a property of one function. The body is the
             * verbatim former inline expression (dist2 < (drawDist + max(scale)*0.5)²). */
            if (rootInRange(obj.posX, obj.posY, obj.posZ,
                            obj.scaleX, obj.scaleY, obj.scaleZ,
                            camX, camY, camZ, drawDist)) {
                nearbyRoots.insert(lid);
            }
        }
        auto nbT2 = std::chrono::steady_clock::now();
        g_nearbyP1TotMs += std::chrono::duration<double, std::milli>(nbT2 - nbT1).count();

        /* Phase 2: recursive child traversal. INDEXED (default, 2026-07-06): BFS over
         * _childIndex = O(nearby × avg-children); legacy full-rescan-per-depth was
         * 50-55% of every snapshot refill ([FRUSTQ-DECOMP] nbP2). Opt-out
         * OPENGIRL_NEARBY_CHILD_INDEX=0 restores the legacy walk (A/B lever). Oracle
         * OPENGIRL_NEARBY_CHILD_INDEX_ORACLE=1 runs BOTH and asserts set-equality. */
        allNearby = nearbyRoots;
        if (childIndexEnabled()) {
            phase2Indexed(nearbyRoots, allNearby);
            if (childIndexOracle()) {
                std::unordered_set<uint32_t> legacySet = nearbyRoots;
                phase2Legacy(nearbyRoots, legacySet);
                static uint64_t s_nbIdxCalls = 0, s_nbIdxMism = 0;
                if (s_nbIdxCalls == 0) {
                    /* one-shot armed print: a leg must POSITIVELY see the oracle ran
                     * (cohort rule: never read silence as success) */
                    std::printf("[NBIDX-ORACLE] armed: dual-traversal set-equality active\n");
                    std::fflush(stdout);
                }
                s_nbIdxCalls++;
                uint32_t mism = 0;
                for (uint32_t l : allNearby)  if (!legacySet.count(l)) mism++;
                for (uint32_t l : legacySet)  if (!allNearby.count(l)) mism++;
                if (mism) {
                    s_nbIdxMism += mism;
                    std::printf("[NBIDX-ORACLE] MISMATCH call=%llu mism=%u idx=%zu legacy=%zu\n",
                                (unsigned long long)s_nbIdxCalls, mism,
                                allNearby.size(), legacySet.size());
                    std::fflush(stdout);
                }
                if (s_nbIdxCalls % 64 == 0) {
                    /* heartbeat: proves the oracle RAN (leg asserts >0 lines + mism==0) */
                    std::printf("[NBIDX-ORACLE] calls=%llu cumMism=%llu\n",
                                (unsigned long long)s_nbIdxCalls,
                                (unsigned long long)s_nbIdxMism);
                    std::fflush(stdout);
                }
            }
        } else {
            phase2Legacy(nearbyRoots, allNearby);
        }
        auto nbT3 = std::chrono::steady_clock::now();
        g_nearbyP2TotMs += std::chrono::duration<double, std::milli>(nbT3 - nbT2).count();
        return nbT3;
    }

    uint8_t cameraProbeLocked(const float focusEng[3], const float idealEng[3],
                              const CameraProbeParams& p, CameraProbeResult& out) const {
        using camera_probe::V3;
        // Store is SL. Engine(-y,z,-x) -> SL(-z,-x,y), including normals on return.
        const V3 a = {-focusEng[2],-focusEng[0],focusEng[1]};
        const V3 b = {-idealEng[2],-idealEng[0],idealEng[1]};
        const V3 delta = {b.x-a.x,b.y-a.y,b.z-a.z};
        const float length = std::sqrt(camera_probe::length2(delta));
        out = {};
        out.allowedDist = length;
        const float radius = p.probeRadius+p.buffer;
        const V3 mid = {(a.x+b.x)*.5f,(a.y+b.y)*.5f,(a.z+b.z)*.5f};
        // FREE: POD read, no render/resolve state mutation or off-thread thunks.
        sclBump(SCENE_LOCK_SITE_OTHER);
        std::shared_lock lock(_mutex);
        std::unordered_set<uint32_t> roots;
        const float drawDist = g_cameraProbeDrawDistance.load(std::memory_order_relaxed);
        for (const auto& [lid,obj] : _objects) {
            // Avatar roots and their whole subtrees are excluded, irrespective of owner.
            if (obj.parentId || obj.pcode != PCODE_PRIM) continue;
            if (rootInRange(obj.posX,obj.posY,obj.posZ,obj.scaleX,obj.scaleY,obj.scaleZ,
                            a.x,a.y,a.z,drawDist)) roots.insert(lid);
        }
        std::unordered_set<uint32_t> nearby = roots;
        phase2Indexed(roots,nearby);
        struct World {
            uint32_t lid;
            scene_transform::V3 pos;
            scene_transform::Q rot;
        };
        std::vector<World> work;
        work.reserve(nearby.size());
        for (uint32_t lid : roots) {
            const auto& o = _objects.at(lid);
            work.push_back({lid,{o.posX,o.posY,o.posZ},{o.rotX,o.rotY,o.rotZ,o.rotW}});
        }
        std::unordered_set<uint32_t> visited = roots;
        float nearest = 1.f;
        for (size_t i=0;i<work.size();++i) {
            const World w = work[i]; // vector can grow below; do not keep a reference
            const auto& o = _objects.at(w.lid);
            if (o.pcode != PCODE_PRIM) continue; // also excludes nested avatar subtrees
            // Root-first indexed composition. A small/phantom parent may have solid
            // children, so collider filtering happens AFTER admitting its descendants.
            auto children = _childIndex.find(w.lid);
            if (children != _childIndex.end()) for (uint32_t lid : children->second) {
                if (!nearby.count(lid) || visited.count(lid)) continue;
                const auto child = _objects.find(lid);
                if (child == _objects.end() || child->second.parentId != w.lid) continue;
                const auto& c = child->second;
                if (c.pcode != PCODE_PRIM) continue;
                visited.insert(lid);
                World cw{lid,{},{}};
                scene_transform::childWorldTransform(w.rot,w.pos,{c.posX,c.posY,c.posZ},
                    {c.rotX,c.rotY,c.rotZ,c.rotW},cw.pos,cw.rot);
                work.push_back(cw);
            }
            if (o.updateFlags & SL_FLAGS_PHANTOM) continue;
            const V3 size = {std::abs(o.scaleX),std::abs(o.scaleY),std::abs(o.scaleZ)};
            if (!std::isfinite(size.x+size.y+size.z) ||
                camera_probe::sizeMetric(size,p.sizeMetric) <= p.minObstacle) continue;
            const V3 half = {size.x*.5f,size.y*.5f,size.z*.5f};
            const V3 center = {w.pos.x,w.pos.y,w.pos.z};
            if (!std::isfinite(center.x+center.y+center.z) ||
                !std::isfinite(w.rot.x+w.rot.y+w.rot.z+w.rot.w)) continue;
            const V3 diff = {center.x-mid.x,center.y-mid.y,center.z-mid.z};
            const float bound = .5f*length + std::sqrt(camera_probe::length2(
                {half.x+radius,half.y+radius,half.z+radius}));
            if (camera_probe::length2(diff) > bound*bound) continue;
            const auto h = camera_probe::sweep(a,b,center,
                {w.rot.x,w.rot.y,w.rot.z,w.rot.w},half,radius);
            // Occlusion ON handles the first obstruction anywhere on the boom.
            // OFF still prevents endpoint penetration, but allows a clear eye behind a wall.
            if (!h.hit || (!(p.flags & 1u) && !h.endInside)) continue;
            // 2026-09-13 (yeuph, ALL TEST gate: "perhaps we ignore ceiling
            // structures altogether"): a face whose SL-space normal points DOWN
            // at the boom is a ceiling underside (or the lid of a skybox); it
            // never shortens the boom. Walls (horizontal normals) and floors
            // (upward normals) still do. SL up = -engine x (see the result
            // mapping below). Opt-out: OPENGIRL_CAMWALL_CEILINGS=1 restores the
            // old behaviour. Containment (originInside) is still reported.
            // h.normal is in the SL-space store (z up); the result below maps it to
            // engine space (y up). A hollow/room prim whose OBB CONTAINS the focus
            // (originInside) is a room we are standing in, not a wall: it is
            // reported for diagnostics but never shortens the boom (yeuph, at a private venue:
            // "it keeps me locked at a broken spot" = the room prim's containment
            // zeroed the boom).
            static const bool ceilingsBlock=[]{ const char* e=og_getenv("OPENGIRL_CAMWALL_CEILINGS"); return e && e[0]=='1'; }();
            if (h.originInside) { out.originInside=1; continue; }
            if (!ceilingsBlock && h.normal.z < -0.6f) continue;
            if (h.fraction > nearest ||
                (h.fraction == nearest && out.hit && w.lid >= out.hitLocalId)) continue;
            nearest=h.fraction;
            out.allowedDist=nearest*length;
            out.hit=1;
            out.hitLocalId=w.lid;
            out.hitPointX=focusEng[0]+nearest*(idealEng[0]-focusEng[0]);
            out.hitPointY=focusEng[1]+nearest*(idealEng[1]-focusEng[1]);
            out.hitPointZ=focusEng[2]+nearest*(idealEng[2]-focusEng[2]);
            out.hitNormalX=-h.normal.y; out.hitNormalY=h.normal.z; out.hitNormalZ=-h.normal.x;
        }
        // 2026-09-13: containment no longer zeroes the boom (see the loop above).
        return 1;
    }

    bool reflectionSnapshot(CSceneObject* out, uint32_t capacity, uint32_t& count,
                            uint64_t& generation, uint64_t& transforms) const {
        std::shared_lock lock(_mutex);
        count = 0;
        generation = _generation.load(std::memory_order_acquire);
        transforms = _transformGen.load(std::memory_order_acquire);
        if (!out || _objects.size() > capacity) return false;
        const uint64_t t0 = scTsc();
        for (const auto& row : _objects) out[count++] = row.second;
        sceneCopyNote(scSiteOr(SC_REFLECT), count, (uint64_t)count * sizeof(CSceneObject), scTsc() - t0);
        return true;
    }

    uint32_t getNearbyObjects(float camX, float camY, float camZ,
                              float drawDist,
                              CSceneObject* outBuf, uint32_t maxOut) const {
        sclBump(SCENE_LOCK_SITE_NEARBY);
        auto nbT0 = std::chrono::steady_clock::now();
        std::shared_lock lock(_mutex);
        auto nbT1 = std::chrono::steady_clock::now();
        {
            double lw = std::chrono::duration<double, std::milli>(nbT1 - nbT0).count();
            g_nearbyLockWaitTotMs += lw;
            if (lw > g_nearbyLockWaitMaxMs) g_nearbyLockWaitMaxMs = lw;
            g_nearbyCalls++;
        }
        if (_objects.empty() || maxOut == 0) return 0;

        std::unordered_set<uint32_t> allNearby;
        auto nbT3 = computeNearbySetLocked(camX, camY, camZ, drawDist, nbT1, allNearby);

        /* Phase 3: write results to output buffer */
        uint32_t written = 0;
        const uint64_t scT0 = scTsc();
        for (uint32_t lid : allNearby) {
            if (written >= maxOut) break;
            auto it = _objects.find(lid);
            if (it != _objects.end()) {
                outBuf[written] = it->second;  /* flat memcpy */
                written++;
            }
        }
        sceneCopyNote(scSiteOr(SC_NEARBY_FULL), written, (uint64_t)written * sizeof(CSceneObject),
                      scTsc() - scT0);
        auto nbT4 = std::chrono::steady_clock::now();
        g_nearbyP3TotMs += std::chrono::duration<double, std::milli>(nbT4 - nbT3).count();
        {
            double body = std::chrono::duration<double, std::milli>(nbT4 - nbT1).count();
            if (body > g_nearbyBodyMaxMs) g_nearbyBodyMaxMs = body;
        }
        return written;
    }

    /* SLIM P3: identical membership to getNearbyObjects (shared computeNearbySetLocked),
     * projects SlimObj per member. The [FRUSTQ-DECOMP] nbP3Tot probe now measures this
     * 140 B copy so the ABAB win lands on the same signal. oracleFullBuf (nullable, must
     * be maxOut-sized) receives the full struct per element in the SAME locked pass, for
     * the caller's field-audit oracle (1:1 element correspondence). */
    uint32_t getNearbySlim(float camX, float camY, float camZ, float drawDist,
                           SlimObj* outSlim, uint32_t maxOut,
                           CSceneObject* oracleFullBuf) const {
        sclBump(SCENE_LOCK_SITE_NEARBY);
        auto nbT0 = std::chrono::steady_clock::now();
        std::shared_lock lock(_mutex);
        auto nbT1 = std::chrono::steady_clock::now();
        {
            double lw = std::chrono::duration<double, std::milli>(nbT1 - nbT0).count();
            g_nearbyLockWaitTotMs += lw;
            if (lw > g_nearbyLockWaitMaxMs) g_nearbyLockWaitMaxMs = lw;
            g_nearbyCalls++;
        }
        if (_objects.empty() || maxOut == 0) return 0;

        std::unordered_set<uint32_t> allNearby;
        auto nbT3 = computeNearbySetLocked(camX, camY, camZ, drawDist, nbT1, allNearby);

        /* Phase 3: project the slim tier (+ optional full oracle copy, same element). */
        uint32_t written = 0;
        const uint64_t scT0 = scTsc();
        for (uint32_t lid : allNearby) {
            if (written >= maxOut) break;
            auto it = _objects.find(lid);
            if (it != _objects.end()) {
                projectSlim(it->second, outSlim[written]);
                if (oracleFullBuf) oracleFullBuf[written] = it->second;
                written++;
            }
        }
        sceneCopyNote(scSiteOr(SC_SLIM), written, (uint64_t)written * sizeof(SlimObj), scTsc() - scT0);
        if (oracleFullBuf)
            sceneCopyNote(SC_NEARBY_FULL, written, (uint64_t)written * sizeof(CSceneObject), 0);
        auto nbT4 = std::chrono::steady_clock::now();
        g_nearbyP3TotMs += std::chrono::duration<double, std::milli>(nbT4 - nbT3).count();
        {
            double body = std::chrono::duration<double, std::milli>(nbT4 - nbT1).count();
            if (body > g_nearbyBodyMaxMs) g_nearbyBodyMaxMs = body;
        }
        return written;
    }

    /* `site` = [SCENE-COPY] attribution only (lane A rung #2 step 0); semantics unchanged. */
    bool getObject(uint32_t localId, CSceneObject* out, uint32_t site) const {
        sclBump(SCENE_LOCK_SITE_GETOBJ);
        const uint32_t scale = scSampleScale();
        const uint64_t t0 = scale ? scTsc() : 0;
        bool found = false;
        {
            std::shared_lock lock(_mutex);
            auto it = _objects.find(localId);
            if (it != _objects.end()) { *out = it->second; found = true; }
        }
        if (found) sceneCopyNote(site, 1, sizeof(CSceneObject), scale ? (scTsc() - t0) * scale : 0);
        return found;
    }

    uint32_t getObjectsBatch(const uint32_t* ids, uint32_t count,
                             CSceneObject* outBuf, uint32_t maxOut, uint32_t site) const {
        sclBump(SCENE_LOCK_SITE_BATCH);
        const uint64_t t0 = scTsc();
        uint32_t written = 0;
        {
            std::shared_lock lock(_mutex);
            for (uint32_t i = 0; i < count && written < maxOut; i++) {
                auto it = _objects.find(ids[i]);
                if (it != _objects.end()) {
                    outBuf[written] = it->second;
                    written++;
                }
            }
        }
        sceneCopyNote(site, written, (uint64_t)written * sizeof(CSceneObject), scTsc() - t0);
        return written;
    }

    /* ── Lane A rung #2 step 1: mirror read (scene_gen.h). Shared lock, one 64 B row, no fat
     * copy. The oracle compares the row against the live object's projection under the SAME
     * lock, so a pass means "the mirror equalled the store at the instant it was read". ── */
    bool getXform(uint32_t localId, SceneXformRec* out, uint32_t site) const {
        sclBump(SCENE_LOCK_SITE_GETOBJ);
        const uint32_t scale = scSampleScale();
        const uint64_t t0 = scale ? scTsc() : 0;
        bool found = false;
        {
            std::shared_lock lock(_mutex);
            auto st = _xfSlot.find(localId);
            if (st != _xfSlot.end()) { *out = _xfRows[st->second]; found = true; }
            if (sceneGenOracle()) {
                auto ot = _objects.find(localId);
                bool bad;
                if (ot == _objects.end()) bad = found;
                else if (!found) bad = true;
                else {
                    SceneXformRec p;
                    projectXform(ot->second, p);
                    bad = std::memcmp(&p, out, sizeof(p)) != 0;
                }
                g_sgoReadCmp.fetch_add(1, std::memory_order_relaxed);
                if (bad) g_sgoReadMism.fetch_add(1, std::memory_order_relaxed);
            }
        }
        if (found) sceneXformNote(site, 1, scale ? (scTsc() - t0) * scale : 0);
        return found;
    }

    /* [POPB2] (lane-HP 2026-11-03): getXform for n lids under ONE shared lock, index-aligned: found[i] = 1 iff out[i] is lid
     * ids[i]'s mirror row. For b2's POPIN pre-cull (draw_builder.cpp). No [SCENE-COPY] note, lock-site bump or oracle compare:
     * the per-row getXform keeps those, and [POPB2] prints its own counts and ms. */
    uint32_t getXformsBatch(const uint32_t* ids, uint32_t n, SceneXformRec* out, uint8_t* found) const {
        uint32_t hit = 0;
        std::shared_lock lock(_mutex);
        for (uint32_t i = 0; i < n; ++i) {
            auto st = _xfSlot.find(ids[i]);
            if (st != _xfSlot.end()) { out[i] = _xfRows[st->second]; found[i] = 1; ++hit; }
            else found[i] = 0;
        }
        return hit;
    }

    /* Step 2: the C3 content cache refresh (contract in scene_gen.h). ONE shared lock over the
     * whole candidate list, so every served row is exact as of this instant. */
    void fatCacheRefresh(SceneFatCache& fc, const uint32_t* ids, uint32_t n,
                         const CSceneObject** out, uint8_t* found) const {
        sclBump(SCENE_LOCK_SITE_C3_HYDRATE);
        const bool oracle = sceneGenOracle();
        const bool negctl = sceneGenC3Negctl();
        uint64_t copies = 0, hits = 0, miss = 0, oCmp = 0, oMism = 0;
        const uint64_t t0 = scTsc();
        {
            std::shared_lock lock(_mutex);
            const uint64_t epoch = g_laneClearEpoch.load(std::memory_order_acquire);
            if (epoch != fc.clearEpoch_) { fc.rows_.clear(); fc.clearEpoch_ = epoch; }
            ++fc.build_;
            for (uint32_t i = 0; i < n; ++i) {
                const uint32_t lid = ids[i];
                SceneFatCache::Row& r = fc.rows_[lid];   /* node-stable: pointers survive rehash */
                auto ot = _objects.find(lid);
                if (ot == _objects.end()) {
                    /* Departed: the aligned hydrate's miss row (zeroed, localId kept). */
                    if (!(r.valid && !r.found)) {
                        std::memset(&r.obj, 0, sizeof(CSceneObject));
                        r.obj.localId = lid;
                        r.found = 0; r.valid = 1; r.c = r.x = 0;
                    }
                    ++miss;
                } else {
                    auto st = _xfSlot.find(lid);
                    const bool stamped = (st != _xfSlot.end());
                    const uint64_t c = stamped ? _xfStamp[st->second].c : ~0ull;
                    const uint64_t x = stamped ? _xfStamp[st->second].x : ~0ull;
                    if (r.valid && r.found && stamped && r.c == c && r.x == x) {
                        ++hits;
                        if (oracle) {
                            ++oCmp;
                            if (std::memcmp(&r.obj, &ot->second, sizeof(CSceneObject)) != 0) ++oMism;
                        }
                    } else if (negctl && !fc.negDone_ && fc.build_ > 100 && r.valid && r.found && stamped
                               && std::memcmp(&r.obj, &ot->second, sizeof(CSceneObject)) != 0) {
                        /* NEGCTL: accept the new stamps but keep the stale bytes, once. */
                        fc.negDone_ = true;
                        r.c = c; r.x = x;
                        ++hits;
                        std::printf("[SCENE-GEN-NEGCTL] C3 cache: lid=%u served stale from refresh %llu on\n",
                                    lid, (unsigned long long)fc.build_);
                        std::fflush(stdout);
                    } else {
                        r.obj = ot->second;
                        r.found = 1; r.valid = 1;
                        /* No stamp row (never expected): cache it with impossible stamps so the
                         * next refresh recopies it again -- exact by construction. */
                        r.c = stamped ? c : ~0ull; r.x = stamped ? x : ~0ull;
                        if (!stamped) r.valid = 0;
                        ++copies;
                    }
                }
                r.lastUse = fc.build_;
                out[i] = &r.obj;
                if (found) found[i] = r.found;
            }
        }
        fc.copiesCum += copies; fc.hitsCum += hits; fc.missCum += miss;
        const uint64_t refreshCyc = scTsc() - t0;
        sceneCopyNote(SC_C3_HYDRATE, copies, copies * sizeof(CSceneObject), 0);
        sceneXformNote(SC_C3_HYDRATE, hits, refreshCyc);   /* xfRows = rows served without a copy; ms = the whole refresh */
        if (oCmp) g_sgoC3Cmp.fetch_add(oCmp, std::memory_order_relaxed);
        if (oMism) g_sgoC3Mism.fetch_add(oMism, std::memory_order_relaxed);
    }

    bool getLidSeq(uint32_t localId, uint64_t* c, uint64_t* x) const {
        std::shared_lock lock(_mutex);
        auto st = _xfSlot.find(localId);
        if (st == _xfSlot.end()) return false;
        if (c) *c = _xfStamp[st->second].c;
        if (x) *x = _xfStamp[st->second].x;
        return true;
    }

    /* Oracle full audit (render thread, every 120 frames, oracle legs only). Under ONE shared
     * lock: (1) every live object has a mirror row equal to its projection, and the mirror has
     * no extra rows; (2) the stamps agree with the two rings — for every lid named in the live
     * ring window (post-clear), c == the lid's newest content seq and x >= its newest xform seq
     * (x also moves at row creation, which is a content push). */
    void xfAudit() const {
        if (!sceneGenEnabled()) return;
        std::shared_lock lock(_mutex);
        uint64_t rows = 0, mism = 0, missing = 0;
        for (const auto& kv : _objects) {
            ++rows;
            auto st = _xfSlot.find(kv.first);
            if (st == _xfSlot.end()) { ++missing; continue; }
            SceneXformRec p;
            projectXform(kv.second, p);
            if (std::memcmp(&p, &_xfRows[st->second], sizeof(p)) != 0) ++mism;
        }
        const uint64_t matched = rows - missing;
        const uint64_t extra = _xfSlot.size() > matched ? _xfSlot.size() - matched : 0;
        std::unordered_map<uint32_t, uint64_t> maxC, maxX;
        maxC.reserve(8192); maxX.reserve(8192);
        for (uint32_t i = 0; i < CHANGE_LOG_SIZE; ++i) {
            const ChangeEntry& e = _changeLog[i];
            if (e.seq <= _xfClearSeq) continue;
            uint64_t& m = maxC[e.localId];
            if (e.seq > m) m = e.seq;
        }
        for (uint32_t i = 0; i < XFORM_LOG_SIZE; ++i) {
            const XformEntry& e = _xformLog[i];
            if (e.seq <= _xfClearSeq) continue;
            uint64_t& m = maxX[e.lid];
            if (e.seq > m) m = e.seq;
        }
        uint64_t sCmp = 0, sMism = 0;
        for (const auto& kv : maxC) {
            auto st = _xfSlot.find(kv.first);
            if (st == _xfSlot.end()) continue;
            ++sCmp;
            if (_xfStamp[st->second].c != kv.second) ++sMism;
        }
        for (const auto& kv : maxX) {
            auto st = _xfSlot.find(kv.first);
            if (st == _xfSlot.end()) continue;
            ++sCmp;
            if (_xfStamp[st->second].x < kv.second) ++sMism;
        }
        g_sgoAuditRows.fetch_add(rows, std::memory_order_relaxed);
        g_sgoAuditMism.fetch_add(mism, std::memory_order_relaxed);
        g_sgoAuditMissing.fetch_add(missing, std::memory_order_relaxed);
        g_sgoAuditExtra.fetch_add(extra, std::memory_order_relaxed);
        g_sgoStampCmp.fetch_add(sCmp, std::memory_order_relaxed);
        g_sgoStampMism.fetch_add(sMism, std::memory_order_relaxed);
        g_sgoAudits.fetch_add(1, std::memory_order_relaxed);
    }

    size_t xfRowCount() const {
        std::shared_lock lock(_mutex);
        return _xfRows.size();
    }

    /* FP-RELOCATE rung 1 (2026-09-08): lean index-aligned per-lid mesh-id fold. See the
     * header. ONE shared_lock; copies only hasMeshID + meshID[16] per lid (17 B), never
     * the full ~2.6 KB CSceneObject. Pure reads => safe under the shared_mutex with
     * concurrent readers; called only on the render thread (eviction), holding no other
     * lock, and issuing NO job_parallel_for under the lock (THE RAIL). */
    uint32_t foldMeshIds(const uint32_t* lids, uint32_t count,
                         uint8_t* outHasMesh, uint8_t* outMesh) const {
        sclBump(SCENE_LOCK_SITE_EVICTSTAGE);
        std::shared_lock lock(_mutex);
        uint32_t nFound = 0;
        for (uint32_t i = 0; i < count; i++) {
            auto it = _objects.find(lids[i]);
            if (it != _objects.end()) {
                nFound++;
                if (it->second.hasMeshID) {
                    outHasMesh[i] = 1;
                    std::memcpy(outMesh + (size_t)i * 16, it->second.meshID, 16);
                    continue;
                }
            }
            outHasMesh[i] = 0;   /* not found, or found with no mesh */
        }
        return nFound;
    }

    /* E-2 FRUSTSETS (2026-10-30): foldMeshIds plus the found flag and the RAW meshID of every
     * found lid (the bytes the slim projection carried for the LOD reconcile). See the header. */
    uint32_t foldMeshRows(const uint32_t* lids, uint32_t count, uint8_t* outFound,
                          uint8_t* outHasMesh, uint8_t* outMesh) const {
        sclBump(SCENE_LOCK_SITE_EVICTSTAGE);
        std::shared_lock lock(_mutex);
        uint32_t nFound = 0;
        for (uint32_t i = 0; i < count; i++) {
            auto it = _objects.find(lids[i]);
            if (it != _objects.end()) {
                nFound++;
                outFound[i] = 1;
                outHasMesh[i] = it->second.hasMeshID ? 1 : 0;
                std::memcpy(outMesh + (size_t)i * 16, it->second.meshID, 16);
            } else {
                outFound[i] = 0;
                outHasMesh[i] = 0;
                std::memset(outMesh + (size_t)i * 16, 0, 16);
            }
        }
        return nFound;
    }

    /* [M1-PF lane M 10-03] PROMOTE RANK for the mesh_cache tier drain (re-entry pop-in fix); contract in
     * the header. For every object that carries one of the queried mesh uuids, walk to its top root
     * (parentId == 0, <= 64 hops), note the first pcode==47 ancestor on the way (the avatar), and keep,
     * per uuid, the owner whose top root is NEAREST camSl. A chain that breaks or hits the depth cap
     * leaves that owner out (its position would be parent-local). ONE full _objects walk under ONE
     * shared_lock (the cameraProbeLocked pattern); reads only, no row copy, no other lock. The query is
     * sorted before the lock is taken. Called from the render thread with no lock held. */
    uint32_t meshOwnerRank(const uint8_t* uuids16, uint32_t n, const float camSl[3],
                           uint32_t* outGroup, float* outDistSq, uint8_t* outIsAvatar) const {
        struct RankQ { uint64_t a, b; uint32_t i; };
        const auto qLess = [](const RankQ& x, const RankQ& y) { return x.a != y.a ? x.a < y.a : x.b < y.b; };
        std::vector<RankQ> q(n);
        for (uint32_t i = 0; i < n; ++i) {
            std::memcpy(&q[i].a, uuids16 + static_cast<size_t>(i) * 16u, 8);
            std::memcpy(&q[i].b, uuids16 + static_cast<size_t>(i) * 16u + 8u, 8);
            q[i].i = i;
            outGroup[i] = 0u;
            outDistSq[i] = INFINITY;
            outIsAvatar[i] = 0u;
        }
        std::sort(q.begin(), q.end(), qLess);
        uint32_t ranked = 0u;
        sclBump(SCENE_LOCK_SITE_OTHER);
        std::shared_lock lock(_mutex);
        for (const auto& [lid, obj] : _objects) {
            if (!obj.hasMeshID) continue;
            RankQ key{};
            std::memcpy(&key.a, obj.meshID, 8);
            std::memcpy(&key.b, obj.meshID + 8, 8);
            auto it = std::lower_bound(q.begin(), q.end(), key, qLess);
            if (it == q.end() || it->a != key.a || it->b != key.b) continue;
            uint32_t topLid = lid;
            const CSceneObject* top = &obj;
            uint32_t avatar = (obj.pcode == PCODE_AVATAR) ? lid : 0u;
            for (int hop = 0; hop < 64 && top->parentId != 0u; ++hop) {
                auto pit = _objects.find(top->parentId);
                if (pit == _objects.end()) break;
                topLid = pit->first;
                top = &pit->second;
                if (avatar == 0u && top->pcode == PCODE_AVATAR) avatar = topLid;
            }
            if (top->parentId != 0u) continue;          /* broken chain / depth cap: parent-local position */
            const float dx = top->posX - camSl[0], dy = top->posY - camSl[1], dz = top->posZ - camSl[2];
            const float d2 = dx * dx + dy * dy + dz * dz;
            if (!(d2 < INFINITY)) continue;             /* NaN / inf position */
            for (; it != q.end() && it->a == key.a && it->b == key.b; ++it) {
                const uint32_t i = it->i;
                if (!(outDistSq[i] < INFINITY)) ++ranked;
                if (d2 < outDistSq[i]) {
                    outDistSq[i]   = d2;
                    outGroup[i]    = avatar ? avatar : topLid;
                    outIsAvatar[i] = static_cast<uint8_t>(avatar ? 1u : 0u);
                }
            }
        }
        return ranked;
    }

    /* H1: index-ALIGNED sibling of getObjectsBatch. The ONLY difference is the not-found
     * contract (see the header): out[i] is always written, found[i] says which. One
     * shared_lock for the whole [0,count) range -- the entire point of the rung.
     * SAFE FROM THE JOB POOL: shared_mutex permits concurrent readers, and no path that
     * holds _mutex issues a job_parallel_for (the manager's own L2-R2 dispatch at the
     * bottom of getNearby* runs AFTER the lock is released and says so in its comment).
     * That invariant is now load-bearing -- see the assert in scene_hydrate_batch_aligned. */
    uint32_t hydrateBatchAligned(const uint32_t* ids, uint32_t count,
                                 CSceneObject* out, uint8_t* found) const {
        sclBump(SCENE_LOCK_SITE_C3_HYDRATE);
        const uint64_t t0 = scTsc();
        uint32_t nFound = 0;
        {
            std::shared_lock lock(_mutex);
            for (uint32_t i = 0; i < count; i++) {
                auto it = _objects.find(ids[i]);
                if (it != _objects.end()) {
                    out[i] = it->second;
                    if (found) found[i] = 1;
                    nFound++;
                } else {
                    /* Bit-identical to snapHydrateFat's miss path: zeroed struct, localId kept. */
                    std::memset(&out[i], 0, sizeof(CSceneObject));
                    out[i].localId = ids[i];
                    if (found) found[i] = 0;
                }
            }
        }
        /* [SCENE-COPY]: every slot is written (copy or memset), so rows = count. */
        sceneCopyNote(scSiteOr(SC_C3_HYDRATE), count, (uint64_t)count * sizeof(CSceneObject),
                      scTsc() - t0);
        return nFound;
    }

    /* SLIM analogue of getObjectsBatch — the T2 partial-refill in-place re-read under
     * SLIM re-reads the frozen set as slim (same input-order, skip-not-found semantics
     * as getObjectsBatch, so idx stays valid untouched). */
    /* PIN_RENDER: THE RAIL. Serial slim/parent POD snapshot under ONE shared_lock.
     * No handle/texture lock and no job_parallel_for. Compute only after return. */
    void evictSnapshot(const std::vector<uint32_t>& lids, const std::vector<uint32_t>& self,
                       uint32_t root, bool due, bool bfs, bool alsoParents,
                       EvictSceneSnapshot& out) const {
        out.objects.clear(); out.parents.clear(); out.self_live.clear();
        out.self_bfs.clear(); out.self_bfs_valid = false;
        out.objects.reserve(lids.size()); out.self_live.reserve(self.size());
        sclBump(SCENE_LOCK_SITE_EVICTSTAGE);
        const auto before=std::chrono::steady_clock::now();
        auto acquired=before;
        {
            std::shared_lock lock(_mutex);
            acquired=std::chrono::steady_clock::now();
            for(uint32_t lid:self) if(_objects.find(lid)!=_objects.end()) out.self_live.push_back(lid);
            out.recompute=root && (due || self.empty() || !std::binary_search(self.begin(),self.end(),root)
                                  || out.self_live.size()!=self.size());
            if(out.recompute) {
                /* SELFCLOSURE rung 9: the closure = every live lid whose parent chain reaches
                 * `root` through live parent links. The fixpoint over (lid,parentId) pairs adds
                 * lid when parentId is already in the set; a BFS over _childIndex from root that
                 * re-validates each entry (exists && parentId == parent -- the phase2Indexed
                 * discipline, which makes retained stale entries harmless) enumerates exactly
                 * that set. Sorted unique, the shape evict_build_self's fixpoint produces. */
                if(bfs) {
                    std::vector<uint32_t> frontier{root};
                    out.self_bfs.push_back(root);
                    while(!frontier.empty()) {
                        std::vector<uint32_t> next;
                        for(uint32_t plid:frontier) {
                            auto ci=_childIndex.find(plid);
                            if(ci==_childIndex.end()) continue;
                            for(uint32_t clid:ci->second) {
                                auto ch=_objects.find(clid);
                                if(ch==_objects.end() || ch->second.parentId!=plid) continue;
                                if(std::binary_search(out.self_bfs.begin(),out.self_bfs.end(),clid)) continue;
                                out.self_bfs.push_back(clid); next.push_back(clid);
                                std::sort(out.self_bfs.begin(),out.self_bfs.end());
                            }
                        }
                        frontier.swap(next);
                    }
                    out.self_bfs_valid=true;
                }
                if(alsoParents) {
                    out.parents.reserve(_objects.size());
                    for(const auto& kv:_objects) out.parents.push_back({kv.second.localId,kv.second.parentId});
                }
            }
            /* LODFIX (a) 2026-09-25: the LOD reconciler measures camera distance from these
             * positions, but a CHILD prim's posX/Y/Z is LOCAL to its parent. Every other avatar's
             * rigged attachment child therefore sat near the region origin (~230 m from the
             * camera in Velvet) and was demoted to MEDIUM at any real range; bake-on-mesh bodies
             * and hands ship a degenerate MEDIUM, so they vanished (memo
             * _OPUS55_LANED_CRUMPLED_2026-09-24.md section 4.8). Use the position of the parent
             * chain's top instead: the avatar for an attachment (the seat's root when seated),
             * the linkset root otherwise. The top's own offset to the child is at most a
             * linkset's extent, far below the 12 m near-HIGH floor. A broken chain (parent not
             * in the scene) keeps the old local position. Walked under the same shared_lock.
             * Default ON; opt-out OPENGIRL_LOD_WORLD_DIST=0. */
            static const bool s_worldDist = [](){
                const char* e = og_getenv("OPENGIRL_LOD_WORLD_DIST");
                return !(e && e[0] == '0');
            }();
            for(uint32_t lid:lids) {
                auto it=_objects.find(lid);
                if(it==_objects.end()) continue;
                SlimObj o; projectSlim(it->second,o);
                if(s_worldDist && it->second.parentId!=0) {
                    const CSceneObject* top=&it->second;
                    for(int hop=0; hop<64 && top->parentId!=0; ++hop) {
                        auto pit=_objects.find(top->parentId);
                        if(pit==_objects.end()) { top=nullptr; break; }
                        top=&pit->second;
                    }
                    if(top && top->parentId==0) { o.posX=top->posX; o.posY=top->posY; o.posZ=top->posZ; }
                }
                out.objects.push_back(o);
            }
        } // <-- shared_lock RELEASED. Nothing below touches _objects.
        const auto released=std::chrono::steady_clock::now();
        sceneCopyNote(scSiteOr(SC_SLIM), out.objects.size(), (uint64_t)out.objects.size() * sizeof(SlimObj), 0);
        out.lock_wait_ns=static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::nanoseconds>(acquired-before).count());
        out.lock_hold_ns=static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::nanoseconds>(released-acquired).count());
    }

    uint32_t getObjectsSlimBatch(const uint32_t* ids, uint32_t count,
                                 SlimObj* outSlim, uint32_t maxOut) const {
        sclBump(SCENE_LOCK_SITE_SLIMBATCH);
        const uint64_t scT0 = scTsc();
        uint32_t written = 0;
        {
            std::shared_lock lock(_mutex);
            for (uint32_t i = 0; i < count && written < maxOut; i++) {
                auto it = _objects.find(ids[i]);
                if (it != _objects.end()) {
                    projectSlim(it->second, outSlim[written]);
                    written++;
                }
            }
        }
        sceneCopyNote(scSiteOr(SC_SLIM), written, (uint64_t)written * sizeof(SlimObj), scTsc() - scT0);
        return written;
    }

    /* S2 (off-heap arc): batch avatar-root parent walk. ONE shared_lock for all
     * n walks — writers (UDP thread) hold unique_lock, so every chain read here
     * is point-consistent; this is the property the per-hop re-locking
     * resolveAvatarLIDOwn (draw_builder.cpp) lacks. Semantics are a bit-exact
     * mirror of Haskell findAvatarParent (DrawLoop.hs:219-234): the input's own
     * pcode is never checked; the walk starts at its parentId; the FIRST
     * ancestor with pcode==PCODE_AVATAR is the root (a SEATED avatar has
     * parentId!=0 and must still be a stop — do NOT borrow getAvatars'
     * pcode==47 && parentId==0 root filter, that drops seated avatars);
     * parentId==0, a missing lid mid-chain (children-before-parents is a normal
     * arrival state) and the 64-hop cap (C7 cyclic-chain guard) all yield
     * status=1 = Haskell Nothing. status=0 = input lid absent from the store
     * (oracle arrival-window classification). Root pos/rot are returned RAW —
     * renderZ and the self-avatar predicted-pose override stay Haskell-side.
     * Deliberately does NOT touch the g_nearby* perf accumulators (non-atomic;
     * this accessor may be called from render AND worker threads). */
    uint64_t getAvatarParents(const uint32_t* lids, uint32_t n,
                              CAvatarRoot* out, uint64_t& tgenOut) const {
        sclBump(SCENE_LOCK_SITE_AVPARENTS);
        std::shared_lock lock(_mutex);
        for (uint32_t i = 0; i < n; ++i) {
            CAvatarRoot& r = out[i];
            std::memset(&r, 0, sizeof(CAvatarRoot));
            auto it = _objects.find(lids[i]);
            if (it == _objects.end()) { r.status = 0; continue; }
            const CSceneObject* obj = &it->second;
            r.status = 1;
            /* SKELETON OWNER (lane-PET H1, twin of findAvatarParent goOwn): a non-avatar input whose
             * chain holds a marked root (worn: the hop below the avatar; unattached: the parentId-0
             * end) answers status 2 with THAT root's lid/fullId/pos/rot (raw, like the avatar's).
             * Avatar input / OPENGIRL_ANIMESH_DRAW=0 keep the hide (status 1). */
            const bool own = scene_animesh_draw_enabled() && obj->pcode != PCODE_AVATAR;
            auto setRoot = [&r](const CSceneObject* q) {
                r.status = 2;
                r.rootLid = q->localId;
                std::memcpy(r.rootFullId, q->fullId, 16);
                r.posX = q->posX; r.posY = q->posY; r.posZ = q->posZ;
                r.rotX = q->rotX; r.rotY = q->rotY;
                r.rotZ = q->rotZ; r.rotW = q->rotW;
            };
            for (int d = 64; d > 0; --d) {
                uint32_t pid = obj->parentId;
                if (pid == 0) {
                    /* CLASS HIDE: only a draw-class root owns (lane-PET 11-04). */
                    if (own && scene_animesh_owner_draw(obj->isSculpt, obj->sculptType)) setRoot(obj);
                    break;
                }
                auto pit = _objects.find(pid);
                if (pit == _objects.end()) break;
                const CSceneObject* p = &pit->second;
                if (p->pcode == PCODE_AVATAR) {
                    /* ANIMESH: 'obj' is the attachment root here; a marked root keeps its own
                     * skeleton => status 1 (mirrors findAvatarParent, DrawLoop.hs), or with the
                     * owner rule => status 2 rooted at 'obj' itself. */
                    if (scene_animesh_marked(obj->isSculpt, obj->sculptType)) {
                        if (own && scene_animesh_owner_draw(obj->isSculpt, obj->sculptType)) setRoot(obj);
                        break;
                    }
                    r.status = 2;
                    r.rootLid = p->localId;
                    std::memcpy(r.rootFullId, p->fullId, 16);
                    r.posX = p->posX; r.posY = p->posY; r.posZ = p->posZ;
                    r.rotX = p->rotX; r.rotY = p->rotY;
                    r.rotZ = p->rotZ; r.rotW = p->rotW;
                    break;
                }
                obj = p;
            }
        }
        tgenOut = _transformGen.load();
        return _generation.load();
    }

    /* ======================================================================
     * L2-R3: the palPre + spinner lanes over a PERSISTENT MIRROR. See the
     * header block for the mirror key, the descendant-closure argument that
     * licenses the down-BFS, and the rail.
     * ====================================================================== */

    /* Rebuild the whole mirror from the store. CALLER MUST HOLD the scene
     * shared_lock and g_laneMu. Everything here is serial and is billed to
     * mirMs, never to the gate. */
    void rebuildMirrorLocked(LaneMirror& m, uint64_t sgen, uint64_t epoch) const {
        const size_t n = _objects.size();

        /* One pass over the store, then ONE sort by lid. R2's measured lesson
         * (store-iterate 1.80 ms vs targeted-lookup 1.34 ms) is now worth
         * 0.46 ms x the rebuild RATE, i.e. ~0.001 ms/call — and a mirror needs
         * every row anyway, so the iterate form is the right one here. That is
         * the honest disposal of R2's negative optimisation: not reverted,
         * SUBSUMED, with the arithmetic shown. */
        std::vector<uint64_t> keyed; keyed.reserve(n);
        std::vector<uint32_t> tPar;  tPar.reserve(n);
        std::vector<uint8_t>  tPc;   tPc.reserve(n);
        std::vector<uint8_t>  tAm;   tAm.reserve(n);
        for (const auto& [lid, o] : _objects) {
            keyed.push_back(((uint64_t)lid << 32) | (uint32_t)tPar.size());
            tPar.push_back(o.parentId);
            tPc.push_back(o.pcode);
            /* bit 0 = mark, bit 1 = CLASS HIDE draw class (lane-PET 11-04); am != 0 still == marked */
            tAm.push_back((uint8_t)((scene_animesh_marked(o.isSculpt, o.sculptType) ? 1u : 0u) |
                                    (scene_animesh_owner_draw(o.isSculpt, o.sculptType) ? 2u : 0u)));
        }
        std::sort(keyed.begin(), keyed.end());

        m.lid.clear(); m.par.clear(); m.pc.clear(); m.am.clear();
        m.lid.reserve(n); m.par.reserve(n); m.pc.reserve(n); m.am.reserve(n);
        for (uint64_t k : keyed) {
            uint32_t src = (uint32_t)(k & 0xFFFFFFFFu);
            m.lid.push_back((uint32_t)(k >> 32));
            m.par.push_back(tPar[src]);
            m.pc.push_back(tPc[src]);
            m.am.push_back(tAm[src]);
        }
        m.n = (uint32_t)m.lid.size();

        /* Open-addressed index. */
        uint32_t cap = 16;
        while (cap < (m.n + 8u) * 2u) cap <<= 1;
        m.mask = cap - 1;
        m.hKey.assign(cap, 0xFFFFFFFFu);
        m.hVal.assign(cap, 0xFFFFFFFFu);
        for (uint32_t i = 0; i < m.n; ++i) {
            uint32_t h = (m.lid[i] * 2654435761u) & m.mask;
            while (m.hKey[h] != 0xFFFFFFFFu) h = (h + 1) & m.mask;
            m.hKey[h] = m.lid[i]; m.hVal[h] = i;
        }

        /* CSR transpose (counting sort) of THIS mirror's own parent relation.
         * A row whose parentId is absent from the store contributes no edge —
         * which is exactly the Haskell up-walk's "spine miss => break the
         * chain", expressed once in the graph instead of re-tested per walk. */
        m.chOff.assign((size_t)m.n + 1, 0u);
        std::vector<uint32_t> prow(m.n, 0xFFFFFFFFu);
        for (uint32_t i = 0; i < m.n; ++i) {
            uint32_t p = m.par[i];
            if (p == 0) continue;
            uint32_t h = (p * 2654435761u) & m.mask, pi = 0xFFFFFFFFu;
            while (m.hKey[h] != 0xFFFFFFFFu) {
                if (m.hKey[h] == p) { pi = m.hVal[h]; break; }
                h = (h + 1) & m.mask;
            }
            prow[i] = pi;
            if (pi != 0xFFFFFFFFu) m.chOff[pi + 1]++;
        }
        for (uint32_t i = 0; i < m.n; ++i) m.chOff[i + 1] += m.chOff[i];
        m.chIdx.assign(m.chOff[m.n], 0u);
        {
            std::vector<uint32_t> fill(m.chOff.begin(), m.chOff.end() - 1);
            for (uint32_t i = 0; i < m.n; ++i)
                if (prow[i] != 0xFFFFFFFFu) m.chIdx[fill[prow[i]]++] = i;
        }

        m.stamp.assign(m.n, 0u);  m.stampGen  = 0;
        m.aStamp.assign(m.n, 0u); m.aStampGen = 0;
        m.structGen = sgen;
        m.epoch     = epoch;
        m.valid     = true;

        /* POSITIVE CONTROL (gate-leg only): corrupt one mirror row so the shadow
         * memcmp MUST report mism >= 1. Sited AFTER the build so the mirror is
         * genuinely wrong rather than merely built differently. A comparator
         * nobody has seen fire is not a comparator. */
        if (laneMirNeg() && m.n > 0) m.par[0] ^= 1u;
    }

    /* 1-in-N STALENESS ORACLE. CALLER MUST HOLD the scene shared_lock and
     * g_laneMu. Re-snapshots the whole store and compares row-for-row against
     * the mirror the lanes are ACTUALLY using, and separately reports how many
     * rows changed since the PREVIOUS shadow — the honest change rate this
     * rung's whole premise rests on, measured rather than inherited. */
    void mirrorOracleLocked(LaneMirror& m) const {
        std::vector<uint64_t> keyed; keyed.reserve(_objects.size());
        std::vector<uint32_t> tPar;  tPar.reserve(_objects.size());
        std::vector<uint8_t>  tPc;   tPc.reserve(_objects.size());
        for (const auto& [lid, o] : _objects) {
            keyed.push_back(((uint64_t)lid << 32) | (uint32_t)tPar.size());
            tPar.push_back(o.parentId);
            tPc.push_back(o.pcode);
        }
        std::sort(keyed.begin(), keyed.end());
        std::vector<uint32_t> sLid, sPar; std::vector<uint8_t> sPc;
        sLid.reserve(keyed.size()); sPar.reserve(keyed.size()); sPc.reserve(keyed.size());
        for (uint64_t k : keyed) {
            uint32_t src = (uint32_t)(k & 0xFFFFFFFFu);
            sLid.push_back((uint32_t)(k >> 32));
            sPar.push_back(tPar[src]);
            sPc.push_back(tPc[src]);
        }

        /* (a) mirror vs truth — the staleness gate itself. */
        uint64_t mism = 0;
        if (sLid.size() != m.n)
            mism += (uint64_t)(sLid.size() > m.n ? sLid.size() - m.n : m.n - sLid.size());
        size_t lim = sLid.size() < m.n ? sLid.size() : (size_t)m.n;
        for (size_t i = 0; i < lim; ++i)
            if (sLid[i] != m.lid[i] || sPar[i] != m.par[i] || sPc[i] != m.pc[i]) mism++;
        g_mirOraChk++;
        g_mirOraMism += mism;

        /* (b) shadow vs PREVIOUS shadow — the CHANGE RATE. This is the number
         * that says whether "the universe is 99.96% unchanged" still holds.
         *
         * MERGE-JOIN ON LID, not a positional diff. Both arrays are lid-sorted,
         * so a single insertion at a low lid shifts every subsequent row and a
         * positional compare would report ~n changes for a 1-row edit. The first
         * cut of this oracle did exactly that and printed edit rates in the
         * thousands against a store of 19.5k — a number that looked like a
         * refutation of this rung's premise and was actually an artefact of the
         * comparator. Joining on lid counts what changed: arrivals, departures,
         * and rows whose parentId/pcode moved. */
        if (m.shHave) {
            uint64_t ed = 0;
            size_t i = 0, j = 0;
            while (i < sLid.size() && j < m.shLid.size()) {
                if (sLid[i] < m.shLid[j])      { ed++; ++i; }          /* arrived */
                else if (sLid[i] > m.shLid[j]) { ed++; ++j; }          /* departed */
                else {
                    if (sPar[i] != m.shPar[j] || sPc[i] != m.shPc[j]) ed++;
                    ++i; ++j;
                }
            }
            ed += (uint64_t)(sLid.size() - i) + (uint64_t)(m.shLid.size() - j);
            g_mirOraEditSum += ed;
            g_mirOraEditN++;
        }
        m.shLid.swap(sLid); m.shPar.swap(sPar); m.shPc.swap(sPc);
        m.shHave = true;
    }

    uint64_t workerLanes(const uint32_t* rootLids, uint32_t nRoots,
                         const uint32_t* visLids, uint32_t nVis,
                         uint32_t* outSpinLids, uint32_t maxSpin, uint32_t* outSpinTotal,
                         uint32_t* outAvParent,
                         uint32_t* outAttach, uint32_t maxAttach, uint32_t* outAttachTotal,
                         uint64_t& sgenOut) const {
        using clk = std::chrono::steady_clock;

        /* Serialises lane calls and guards the mirror. Taken ONLY by
         * scene_worker_lanes, never from inside a job body, so it closes no
         * cycle with the process-wide job gate. In practice only the SDB worker
         * calls this, once per bundle, so it is uncontended. */
        std::lock_guard<std::mutex> mg(g_laneMu);
        LaneMirror& m = g_laneMir;
        m.nCalls++;

        auto t0 = clk::now();
        double mirMs = 0.0;
        uint64_t gen;
        /* Single-shot invalidation-channel control (see laneInvNeg). Fired
         * BEFORE the epoch is read, so this call is the one that observes it. */
        if (laneInvNeg() && m.nCalls == 600)
            g_laneClearEpoch.fetch_add(1, std::memory_order_release);
        const uint64_t epochNow = g_laneClearEpoch.load(std::memory_order_acquire);

        /* ---- STAGE 1: the GATE, under ONE shared_lock. On the common path this
         * is two atomic loads and two comparisons; the ~19.5k snapshot happens
         * only when _structGen actually moved. THE RAIL: the lock closes at the
         * brace below, before any BFS, any dispatch, any compact. */
        {
            std::shared_lock lock(_mutex);
            sgenOut = _structGen.load();
            gen     = _generation.load();
            const uint64_t sg = sgenOut;
            const bool storeEmpty = _objects.empty();

            /* EXPLICIT invalidations, counted separately from the gen gate so
             * each can be pointed at rather than inferred. dropEmpty is the
             * count==0 EDGE in either direction (it fires at replay start, when
             * the mirror describes an empty store and the store fills);
             * dropClear is the TP / region channel driven by clear(). */
            if (m.valid && ((m.n == 0) != storeEmpty)) { m.valid = false; g_mirDropEmpty++; }
            if (m.valid && m.epoch != epochNow)        { m.valid = false; g_mirDropClear++; }

            if (!m.valid || m.structGen != sg) {
                auto b0 = clk::now();
                if (m.valid) g_mirRebuildGen++; else g_mirRebuildCold++;
                rebuildMirrorLocked(m, sg, epochNow);
                mirMs = std::chrono::duration<double, std::milli>(clk::now() - b0).count();
            } else {
                g_mirReuse++;
            }

            const uint32_t every = laneOracleEvery();
            if (every && (m.nCalls % every) == 0) mirrorOracleLocked(m);
        }   /* <-- shared_lock RELEASED. Nothing below touches _objects. */

        auto t1 = clk::now();
        auto bill = [&](clk::time_point a, clk::time_point b) {
            return std::chrono::duration<double, std::milli>(b - a).count();
        };

        /* EMPTY STORE => REFUSE, do not "succeed" with an empty answer. The
         * caller's outAvParent buffer is alloca'd and is only written by the
         * sharded stage; returning success here would hand it uninitialised
         * memory as avatar-parent LIDs. Refusing routes the bundle to the
         * verbatim Haskell fold and COUNTS it (refused), which is both correct
         * and visible. This is the pre-login / post-clear window. */
        if (m.n == 0) {
            if (outSpinTotal)   *outSpinTotal   = 0;
            if (outAttachTotal) *outAttachTotal = 0;
            std::lock_guard<std::mutex> lg(g_lanePerfMu);
            g_laneSnapMs += bill(t0, t1) - mirMs;
            g_laneMirMs  += mirMs;
            g_laneCalls++;
            return 0;
        }

        auto findRow = [&](uint32_t lid) -> uint32_t {
            uint32_t h = (lid * 2654435761u) & m.mask;
            while (m.hKey[h] != 0xFFFFFFFFu) {
                if (m.hKey[h] == lid) return m.hVal[h];
                h = (h + 1) & m.mask;
            }
            return 0xFFFFFFFFu;
        };

        /* ---- STAGE 2a: SPINNER LANE — multi-source BFS DOWN. Serial, because
         * it is ~800 roots over a few thousand nodes; R2's 16.4k up-walks and
         * the 2 x 16.4k arrays that fed them are simply gone. Level-synchronous
         * with ONE visited stamp gives MIN depth over all roots, which is
         * exactly what the up-walk's "first angVel ancestor among the 64 nodes
         * tested" computes (goAncS enters with 64 => hops 0..63). */
        m.cur.clear(); m.next.clear(); m.hits.clear();
        if (++m.stampGen == 0) { std::fill(m.stamp.begin(), m.stamp.end(), 0u); m.stampGen = 1; }
        const uint32_t sstamp = m.stampGen;
        for (uint32_t i = 0; i < nRoots; ++i) {
            uint32_t ri = findRow(rootLids[i]);
            if (ri == 0xFFFFFFFFu) { g_mirRootMiss++; continue; }
            if (m.stamp[ri] != sstamp) { m.stamp[ri] = sstamp; m.cur.push_back(ri); }
        }
        uint32_t bfsNodes = 0, depth = 0;
        for (; !m.cur.empty(); ++depth) {
            bfsNodes += (uint32_t)m.cur.size();
            for (uint32_t ri : m.cur)
                if (m.pc[ri] != PCODE_AVATAR) m.hits.push_back(ri);  /* self dropped caller-side */
            if (depth >= 63) break;
            m.next.clear();
            for (uint32_t ri : m.cur) {
                for (uint32_t k = m.chOff[ri]; k < m.chOff[ri + 1]; ++k) {
                    uint32_t ci = m.chIdx[k];
                    /* The SAME pcode filter phase2Indexed applies, which is what
                     * keeps this walk inside the bundle's nearby set (that set
                     * is descendant-closed over exactly this relation). */
                    if (m.pc[ci] != PCODE_PRIM && m.pc[ci] != PCODE_AVATAR) continue;
                    if (m.stamp[ci] != sstamp) { m.stamp[ci] = sstamp; m.next.push_back(ci); }
                }
            }
            m.cur.swap(m.next);
        }
        g_mirBfsNodes = bfsNodes;
        if (depth > g_mirDepthMax) g_mirDepthMax = depth;

        /* Row indices ascend exactly when lids do and the mirror is lid-sorted,
         * so ONE sort of ~800 indices yields the ascending lid output the
         * caller's element-wise oracle compares. */
        std::sort(m.hits.begin(), m.hits.end());
        uint32_t written = 0;
        const uint32_t spinTotal = (uint32_t)m.hits.size();
        for (uint32_t k = 0; k < spinTotal && written < maxSpin; ++k)
            outSpinLids[written++] = m.lid[m.hits[k]];
        if (outSpinTotal) *outSpinTotal = spinTotal;

        auto tB = clk::now();

        /* ---- STAGE 2b: PALPRE LANE — the avatar-parent walk, SHARDED. Pure
         * over the mirror, disjoint output indices, NO LOCK HELD. attRow/attPid
         * are filled in the same pass so the attach compact needs no second
         * probe. Bit-exact with R2, which measured driftN=0 on 7 150 pairs. */
        m.attRow.assign(nVis, 0xFFFFFFFFu);
        m.attPid.assign(nVis, 0u);
        auto avParentAt = [&](uint32_t vi) {
            uint32_t ri = findRow(visLids[vi]);
            if (ri == 0xFFFFFFFFu) {
                outAvParent[vi] = 0;
                g_mirVisMiss.fetch_add(1, std::memory_order_relaxed);
                return;
            }
            m.attPid[vi] = m.par[ri];
            /* SKELETON OWNER (lane-PET H1): a non-avatar input answers the marked root's lid
             * (worn: `node` below the avatar; unattached: the parentId-0 `node`); an avatar input
             * or OPENGIRL_ANIMESH_DRAW=0 keeps the hide (0 = Nothing). */
            const bool own = scene_animesh_draw_enabled() && m.pc[ri] != PCODE_AVATAR;
            uint32_t node = ri;
            for (int nn = 64; nn > 0; --nn) {
                uint32_t pid = m.par[node];
                /* CLASS HIDE: only a draw-class root (am bit 1) owns; a hide-class one = the hide. */
                if (pid == 0) { outAvParent[vi] = (own && (m.am[node] & 2u)) ? m.lid[node] : 0u; return; }
                uint32_t pi = findRow(pid);
                if (pi == 0xFFFFFFFFu) { outAvParent[vi] = 0; return; }
                if (node == ri) m.attRow[vi] = pi;
                /* ANIMESH: `node` is the attachment root here; a marked root => Nothing (or its own
                 * lid under the owner rule). */
                if (m.pc[pi] == PCODE_AVATAR) { outAvParent[vi] = m.am[node] ? ((own && (m.am[node] & 2u)) ? m.lid[node] : 0u) : pid; return; }
                node = pi;
            }
            outAvParent[vi] = 0;   /* depth cap => Nothing */
        };

        const uint32_t nSh = laneShards();
        if (nSh <= 1 || nVis < 512) {
            for (uint32_t j = 0; j < nVis; ++j) avParentAt(j);
        } else {
            /* ⚠ LOAD-BEARING SINCE H1 (arc1e 2026-08-10): this dispatch runs with _mutex
             * RELEASED (the shared_lock scope closed ~110 lines above, at the brace whose
             * comment says "Nothing below touches _objects"). draw_builder's PASS-B fat
             * hydrate now takes _mutex FROM JOB-POOL WORKERS, so "no path holds _mutex
             * while dispatching" stopped being incidental and became the argument that
             * there is no wait cycle. If this dispatch — or any other inside this file —
             * is ever moved inside a lock scope, H1's pool hydrate must be re-argued or
             * dropped to its H1a serial fallback (OPENGIRL_SKHYDPOOL=0).
             *
             * ⚠ R2 (2026-08-10) — RE-CHECKED, AND R2 DOES NOT WIDEN THIS. draw_builder's PASS-A
             * walk is now sharded too, but it deliberately takes NO scene lock from a worker at
             * all: the per-avatar scene_get_object prefetch, the only _mutex acquisition in the
             * PASS-A body, was MOVED OUT of the workers into R2's serial tail precisely so this
             * rail is satisfied by construction rather than by argument. So the reader side of
             * the cycle is still H1's hydrate alone.
             * The standing instruction is unchanged and now covers both rungs: if this dispatch
             * (or any other in this file) moves inside a lock scope, re-argue H1 or drop it to
             * OPENGIRL_SKHYDPOOL=0, and re-argue R2 or drop it to OPENGIRL_SKSHARD=0. */
            job_parallel_for((size_t)nSh, [&](size_t s0, size_t s1) {
                for (size_t s = s0; s < s1; ++s) {
                    uint32_t vlo = (uint32_t)((uint64_t)nVis * s       / nSh);
                    uint32_t vhi = (uint32_t)((uint64_t)nVis * (s + 1) / nSh);
                    for (uint32_t j = vlo; j < vhi; ++j) avParentAt(j);
                }
            }, "l2r3-lanes", 2);
        }

        auto t2 = clk::now();

        /* ---- STAGE 3: SERIAL COMPACT — accP by MARK-AND-SWEEP over the
         * lid-sorted mirror instead of R2's std::sort over 8.8k parentIds; the
         * sweep emits ascending-unique by construction. R2's form pushed the raw
         * parentId even when the parent was absent from the store. That case is
         * COUNTED here (attOrphan) and, if it ever fires, the rare merge path
         * reproduces R2's output exactly rather than silently dropping rows. */
        uint32_t aTotal = 0, aWritten = 0;
        if (outAttach && maxAttach > 0) {
            if (++m.aStampGen == 0) { std::fill(m.aStamp.begin(), m.aStamp.end(), 0u); m.aStampGen = 1; }
            const uint32_t astamp = m.aStampGen;
            m.orphans.clear();
            for (uint32_t j = 0; j < nVis; ++j) {
                uint32_t pid = m.attPid[j];
                if (pid == 0) continue;
                uint32_t pr = m.attRow[j];
                if (pr != 0xFFFFFFFFu) m.aStamp[pr] = astamp;
                else { m.orphans.push_back(pid); g_mirAttOrphan++; }
            }
            if (m.orphans.empty()) {
                for (uint32_t i = 0; i < m.n; ++i) {
                    if (m.aStamp[i] != astamp) continue;
                    ++aTotal;
                    if (aWritten < maxAttach) outAttach[aWritten++] = m.lid[i];
                }
            } else {
                m.merged.clear();
                for (uint32_t i = 0; i < m.n; ++i)
                    if (m.aStamp[i] == astamp) m.merged.push_back(m.lid[i]);
                m.merged.insert(m.merged.end(), m.orphans.begin(), m.orphans.end());
                std::sort(m.merged.begin(), m.merged.end());
                m.merged.erase(std::unique(m.merged.begin(), m.merged.end()), m.merged.end());
                aTotal = (uint32_t)m.merged.size();
                for (uint32_t k = 0; k < aTotal && aWritten < maxAttach; ++k)
                    outAttach[aWritten++] = m.merged[k];
            }
        }
        if (outAttachTotal) *outAttachTotal = aTotal;

        auto t3 = clk::now();
        {
            std::lock_guard<std::mutex> lg(g_lanePerfMu);
            g_laneSnapMs    += bill(t0, t1) - mirMs;
            g_laneMirMs     += mirMs;
            g_laneParMs     += bill(tB, t2);
            g_laneCompactMs += bill(t1, tB) + bill(t2, t3);
            g_laneCalls++;
        }
        return gen;
    }


    /* S3 (off-heap arc): batch material-fingerprint fold under ONE shared_lock.
     * Bit-exact mirror of DrawLoopParity.objectMaterialFingerprint (the FNV
     * offset seed 0xCBF29CE484222325; gltfOverrides map, renderMaterials map,
     * textureIDs list, lodTier*0x100000001B3 — in that mix order). outFound[i]=0
     * for lids absent from the store (fp left 0 — callers/oracle classify, the
     * fp value is meaningless for those). Returns _generation under the lock. */
    uint64_t getMaterialFps(const uint32_t* lids, const uint64_t* lodTiers,
                            uint32_t n, uint64_t* outFps, uint8_t* outFound) const {
        std::shared_lock lock(_mutex);
        for (uint32_t i = 0; i < n; ++i) {
            auto it = _objects.find(lids[i]);
            if (it == _objects.end()) { outFps[i] = 0; outFound[i] = 0; continue; }
            const CSceneObject& o = it->second;
            uint64_t hGltf = s3HashSparseMap(o.gltfOverrideFaces, o.gltfOverrideUUIDs,
                                             o.gltfOverrideCount);
            uint64_t hMats = s3HashSparseMap(o.renderMaterialFaces, o.renderMaterialUUIDs,
                                             o.renderMaterialCount);
            uint64_t hList = 0;
            int tc = (int)o.texIdCount; if (tc > SCENE_MAX_TEX_IDS) tc = SCENE_MAX_TEX_IDS;
            for (int t = 0; t < tc; ++t)
                hList = s3MixU(hList, (uint64_t)uuidHash32(o.textureIDs[t]));
            uint64_t acc = 0xCBF29CE484222325ull;
            acc = s3MixU(acc, hGltf);
            acc = s3MixU(acc, hMats);
            acc = s3MixU(acc, hList);
            acc = s3MixU(acc, lodTiers[i] * 0x100000001B3ull);
            outFps[i] = acc;
            outFound[i] = 1;
        }
        return _generation.load();
    }

    /* S3: batch readiness texsig — XOR over textureIDs of (u64)uuidHash32,
     * order-free (the Haskell foldr/foldl' xor lanes are identical under XOR).
     * Same found/gen semantics as getMaterialFps. */
    uint64_t getTexSigs(const uint32_t* lids, uint32_t n,
                        uint64_t* outSigs, uint8_t* outFound) const {
        std::shared_lock lock(_mutex);
        for (uint32_t i = 0; i < n; ++i) {
            auto it = _objects.find(lids[i]);
            if (it == _objects.end()) { outSigs[i] = 0; outFound[i] = 0; continue; }
            const CSceneObject& o = it->second;
            uint64_t s = 0;
            int tc = (int)o.texIdCount; if (tc > SCENE_MAX_TEX_IDS) tc = SCENE_MAX_TEX_IDS;
            for (int t = 0; t < tc; ++t)
                s ^= (uint64_t)uuidHash32(o.textureIDs[t]);
            outSigs[i] = s;
            outFound[i] = 1;
        }
        return _generation.load();
    }

    /* S4 (off-heap arc): per-lid referenced-asset UUIDs, ONE shared_lock for the
     * batch. Replaces the Haskell texOf folds (MeshEviction.hs:2321 /
     * OpenGirl.hs collect fold) that force soTextureIDs/soGLTFOverrides/
     * soRenderMaterials (pinned-BS storm). Returns TWO tagged flat lists per lid:
     *   outTex = soTextureIDs (all texIdCount) ++ gltfOverride UUIDs (real
     *            textures the consumer null-filters + Set-dedups),
     *   outMat = renderMaterial UUIDs (the consumer resolves→baseColor via its
     *            Haskell efiMatBaseColorTex map — the engine can't see that state).
     * gltfOverride + renderMaterial arrays get LAST-WINS FACE DEDUP to mirror
     * Haskell Map.fromList(zip faces uuids)→Map.elems (a dropped duplicate-face
     * UUID appearing nowhere else would otherwise leak into the consumer's set).
     * soTextureIDs is a plain list (no dedup — the consumer's Set.fromList
     * handles it). Order is irrelevant (consumer Set-wraps). Nulls NOT filtered
     * (the consumer applies texOf's `not isNull` — the oracle compares raw
     * ingredient sets). texCounts[i]/matCounts[i] = per-lid counts;
     * *totalTex/*totalMat = totals needed (caller detects overflow if > maxTex/
     * maxMat — this call writes up to the cap and reports the true total).
     * lid absent from store => texCounts[i]=matCounts[i]=0xFFFF (arrival class).
     * Returns _generation for gen-gated compares. No g_nearby* perf touch
     * (render + worker callers). */
    // PIN_RENDER calls these; _mutex owns the scene/dependency POD. Texture
    // consumers never call the renderer under this lock.
    std::unordered_map<LegacyRefs::UUID,std::array<uint8_t,32>,LegacyRefs::UUIDHash> _legacyTextureMaps;
    void setLegacyTextureMaps(const uint8_t* id, const uint8_t* normal, const uint8_t* spec) {
        std::array<uint8_t,16> key{}; std::memcpy(key.data(),id,16);
        std::array<uint8_t,32> maps{};
        std::memcpy(maps.data(),normal,16); std::memcpy(maps.data()+16,spec,16);
        std::unique_lock lock(_mutex);
        auto prior=_legacyTextureMaps.find(key);
        if(prior!=_legacyTextureMaps.end() && prior->second==maps)return;
        _legacyTextureMaps[key]=maps;
        ++_generation;
        auto owners=_assetToLids.find(assetIndexKey(id));
        if(owners!=_assetToLids.end())for(uint32_t lid:owners->second)
            pushChange(CHANGE_ADD,lid,_generation.load());
    }
    void removeLegacyTextureMaps(const uint8_t* id) {
        std::array<uint8_t,16> key{}; std::memcpy(key.data(),id,16);
        std::unique_lock lock(_mutex);
        if(!_legacyTextureMaps.erase(key))return;
        ++_generation;
        auto owners=_assetToLids.find(assetIndexKey(id));
        if(owners!=_assetToLids.end())for(uint32_t lid:owners->second)
            pushChange(CHANGE_ADD,lid,_generation.load());
    }
    // Separate render-owned index: no mutation of the scene or its existing
    // journals. The TE read, journal cursor and diagnostic full reader are
    // sampled under this one shared lock; no newer-store/stale-oracle seam.
    // Render-owned private index only. No scene writer or worker observes it.
    void legacyReferenceCache(const LegacyRefs::CacheUpdate* p,uint32_t n,bool reset) {
        if(reset){_legacyRefs=LegacyRefs::Index{};_legacyRefsKnown=false;_legacyNativeKnown=false;_legacyNativeKeys.clear();}
        _legacyRefs.cache(p,n);
    }
    uint32_t legacyReferenceCandidates(uint8_t* out,uint32_t capacity) {
        auto ids=_legacyRefs.candidates(std::min(capacity,100u));
        for(size_t i=0;i<ids.size();++i)std::memcpy(out+i*16,ids[i].data(),16);
        return uint32_t(ids.size());
    }
    uint32_t legacyReferenceAdvance(const LegacyRefs::Object* rows,uint32_t n,
        const uint32_t* removed,uint32_t nr,float x,float y,float z,uint32_t depth,
        const LegacyRefs::OldRow* oracle,uint32_t no,uint32_t flags,
        const LegacyRefs::Delta** output,LegacyRefs::Work* work) {
        std::shared_lock lock(_mutex);
        if(flags&2) {_legacyRefs=LegacyRefs::Index{};_legacyRefsKnown=false;}
        const auto epoch=g_laneClearEpoch.load(std::memory_order_acquire);
        bool resync=!_legacyRefsKnown || epoch!=_legacyRefsEpoch ||
            _contentPushed<_legacyRefsCursor || _contentPushed-_legacyRefsCursor>CHANGE_LOG_SIZE;
        std::vector<uint32_t> dirty;
        if(!resync) {
            const uint64_t delta=_contentPushed-_legacyRefsCursor;
            for(uint64_t k=0;k<delta;++k) {
                auto i=uint32_t((uint64_t(_changeLogHead)+CHANGE_LOG_SIZE-delta+k)%CHANGE_LOG_SIZE);
                dirty.push_back(_changeLog[i].localId);
            }
            std::sort(dirty.begin(),dirty.end());
            dirty.erase(std::unique(dirty.begin(),dirty.end()),dirty.end());
        }
        auto faces=[&](uint32_t lid) {
            std::vector<LegacyRefs::UUID> ids;
            auto it=_objects.find(lid);if(it==_objects.end())return ids;
            const auto& o=it->second;
            for(uint32_t f=0;f<std::min<uint32_t>(o.faceCount,SCENE_MAX_FACES);++f) {
                LegacyRefs::UUID id{};std::memcpy(id.data(),o.faceData[f].materialID,16);
                ids.push_back(id);
            }
            return ids;
        };
        _legacyRefs.advance(rows,n,removed,nr,dirty,resync,{x,y,z},depth,faces,oracle,no,(flags&1)!=0);
        _legacyRefsCursor=_contentPushed;_legacyRefsEpoch=epoch;_legacyRefsKnown=true;
        const auto& result=(flags&4)?_legacyRefs.textureChanges:_legacyRefs.changes;
        *output=result.data();*work=_legacyRefs.work;
        return uint32_t(result.size());
    }

    // RICH2 PIN_RENDER: copy geometry from the two native journals under one
    // scene read lock. No Haskell scene enumeration or worker scene pointer.
    uint32_t legacyReferenceNativeAdvance(float x,float y,float z,uint32_t depth,
        const LegacyRefs::Delta** output,LegacyRefs::Work* work) {
        std::shared_lock lock(_mutex);
        const uint64_t epoch=g_laneClearEpoch.load(std::memory_order_acquire);
        const bool resync=!_legacyNativeKnown || epoch!=_legacyNativeEpoch ||
            _contentPushed<_legacyNativeContent || _xformPushed<_legacyNativeXform ||
            _contentPushed-_legacyNativeContent>CHANGE_LOG_SIZE ||
            _xformPushed-_legacyNativeXform>XFORM_LOG_SIZE;
        std::vector<uint32_t> changed,removed,content;
        std::vector<LegacyRefs::Object> rows;
        if(resync) {
            changed.reserve(_objects.size());
            for(const auto& kv:_objects)changed.push_back(kv.first);
            for(uint32_t id:_legacyNativeKeys)if(!_objects.count(id))removed.push_back(id);
        } else {
            const uint64_t nc=_contentPushed-_legacyNativeContent;
            for(uint64_t k=0;k<nc;++k) {
                const auto at=uint32_t((uint64_t(_changeLogHead)+CHANGE_LOG_SIZE-nc+k)%CHANGE_LOG_SIZE);
                content.push_back(_changeLog[at].localId);
            }
            changed=content;
            const uint64_t nx=_xformPushed-_legacyNativeXform;
            for(uint64_t k=0;k<nx;++k) {
                const auto at=uint32_t((uint64_t(_xformHead)+XFORM_LOG_SIZE-nx+k)%XFORM_LOG_SIZE);
                changed.push_back(_xformLog[at].lid);
            }
        }
        std::sort(changed.begin(),changed.end());
        changed.erase(std::unique(changed.begin(),changed.end()),changed.end());
        rows.reserve(changed.size());
        for(uint32_t id:changed) {
            auto it=_objects.find(id);
            if(it==_objects.end()){if(_legacyNativeKeys.count(id))removed.push_back(id);continue;}
            const auto& o=it->second;
            rows.push_back({id,o.localId,o.parentId,o.posX,o.posY,o.posZ,o.scaleX,o.scaleY,o.scaleZ});
        }
        auto faces=[&](uint32_t lid) {
            std::vector<LegacyRefs::UUID> ids;
            auto it=_objects.find(lid);if(it==_objects.end())return ids;
            const auto& o=it->second;
            for(uint32_t f=0;f<std::min<uint32_t>(o.faceCount,SCENE_MAX_FACES);++f) {
                LegacyRefs::UUID id{};std::memcpy(id.data(),o.faceData[f].materialID,16);ids.push_back(id);
            }
            return ids;
        };
        _legacyRefs.advance(rows.data(),uint32_t(rows.size()),removed.data(),uint32_t(removed.size()),
            content,resync,{x,y,z},depth,faces,nullptr,0,false);
        for(uint32_t id:removed)_legacyNativeKeys.erase(id);
        for(const auto& row:rows)_legacyNativeKeys.insert(row.key);
        _legacyNativeKnown=true;_legacyNativeEpoch=epoch;
        _legacyNativeContent=_contentPushed;_legacyNativeXform=_xformPushed;
        *output=_legacyRefs.textureChanges.data();*work=_legacyRefs.work;
        return uint32_t(_legacyRefs.textureChanges.size());
    }

    uint32_t legacyMaterialRefs(const uint32_t* lids, const float* d2, const float* radius,
                               uint32_t n, uint8_t* out, uint32_t capacity) const {
        std::shared_lock lock(_mutex);
        uint32_t total=0;
        for(uint32_t i=0;i<n;++i) {
            auto it=_objects.find(lids[i]); if(it==_objects.end())continue;
            const auto& o=it->second;
            for(uint32_t f=0;f<std::min<uint32_t>(o.faceCount,SCENE_MAX_FACES);++f) {
                const auto* id=o.faceData[f].materialID;
                bool nonnull=false;for(int b=0;b<16;++b)nonnull|=id[b]!=0;
                if(!nonnull)continue;
                if(total<capacity) {
                    auto* row=out+size_t(total)*24;
                    std::memcpy(row,id,16);std::memcpy(row+16,d2+i,4);std::memcpy(row+20,radius+i,4);
                }
                ++total;
            }
        }
        return total;
    }

    uint64_t getReferencedAssetUuids(const uint32_t* lids, uint32_t n,
                                     uint8_t* outTex, uint32_t maxTex, uint16_t* texCounts,
                                     uint8_t* outMat, uint32_t maxMat, uint16_t* matCounts,
                                     uint32_t* totalTex, uint32_t* totalMat, uint16_t* legacyCounts=nullptr) const {
        std::shared_lock lock(_mutex);
        uint32_t tW = 0, mW = 0;   /* written UUID counts */
        uint32_t tT = 0, mT = 0;   /* total needed (overflow detect) */
        for (uint32_t i = 0; i < n; ++i) {
            auto it = _objects.find(lids[i]);
            if(legacyCounts)legacyCounts[i]=0;
            if (it == _objects.end()) { texCounts[i] = 0xFFFF; matCounts[i] = 0xFFFF; continue; }
            const CSceneObject& o = it->second;
            uint16_t tc = 0, mc = 0, lc = 0;
            /* textureIDs: all, no dedup */
            int nt = (int)o.texIdCount; if (nt > SCENE_MAX_TEX_IDS) nt = SCENE_MAX_TEX_IDS;
            for (int t = 0; t < nt; ++t) {
                ++tT;
                if (tW < maxTex) { std::memcpy(outTex + (size_t)tW * 16, o.textureIDs[t], 16); ++tW; }
                ++tc;
            }
            /* gltfOverride UUIDs: last-wins face dedup */
            int ng = (int)o.gltfOverrideCount; if (ng > SCENE_MAX_FACES) ng = SCENE_MAX_FACES;
            for (int g = 0; g < ng; ++g) {
                bool isLast = true;
                for (int h = g + 1; h < ng; ++h)
                    if (o.gltfOverrideFaces[h] == o.gltfOverrideFaces[g]) { isLast = false; break; }
                if (!isLast) continue;
                ++tT;
                if (tW < maxTex) { std::memcpy(outTex + (size_t)tW * 16, o.gltfOverrideUUIDs[g], 16); ++tW; }
                ++tc;
            }
            /* renderMaterial UUIDs: last-wins face dedup */
            int nm = (int)o.renderMaterialCount; if (nm > SCENE_MAX_FACES) nm = SCENE_MAX_FACES;
            for (int rm = 0; rm < nm; ++rm) {
                bool isLast = true;
                for (int h = rm + 1; h < nm; ++h)
                    if (o.renderMaterialFaces[h] == o.renderMaterialFaces[rm]) { isLast = false; break; }
                if (!isLast) continue;
                ++mT;
                if (mW < maxMat) { std::memcpy(outMat + (size_t)mW * 16, o.renderMaterialUUIDs[rm], 16); ++mW; }
                ++mc;
            }
            // Authored legacy maps participate in the existing frustum/texture
            // residency readers. IDs remain in their legacy namespace.
            for(int f=0;f<std::min<int>(o.faceCount,SCENE_MAX_FACES);++f) {
                std::array<uint8_t,16> id{};std::memcpy(id.data(),o.faceData[f].materialID,16);
                if(id==LegacyRefs::UUID{})continue;
                auto lm=_legacyTextureMaps.find(id);if(lm==_legacyTextureMaps.end())continue;
                for(int channel=0;channel<2;++channel) {
                    const auto* tex=lm->second.data()+channel*16;
                    bool nonnull=false;for(int b=0;b<16;++b)nonnull|=tex[b]!=0;
                    if(!nonnull)continue;
                    ++tT;if(tW<maxTex){std::memcpy(outTex+size_t(tW)*16,tex,16);++tW;}++tc;++lc;
                }
            }
            if(legacyCounts)legacyCounts[i]=lc;
            texCounts[i] = tc;
            matCounts[i] = mc;
        }
        if (totalTex) *totalTex = tT;
        if (totalMat) *totalMat = mT;
        return _generation.load();
    }

    uint64_t getVisibleMaterialUuids(const uint32_t* lids, uint32_t n,
                                     uint8_t* outMat, uint32_t maxOut,
                                     uint32_t* total, uint32_t* missing,
                                     uint64_t* setDigest) const {
        std::shared_lock lock(_mutex);
        std::set<std::array<uint8_t, 16>> unique;
        uint32_t miss = 0;
        for (uint32_t i = 0; i < n; ++i) {
            auto it = _objects.find(lids[i]);
            if (it == _objects.end()) { ++miss; continue; }
            const CSceneObject& o = it->second;
            int nm = (int)o.renderMaterialCount;
            if (nm > SCENE_MAX_FACES) nm = SCENE_MAX_FACES;
            for (int rm = 0; rm < nm; ++rm) {
                bool isLast = true;
                for (int h = rm + 1; h < nm; ++h)
                    if (o.renderMaterialFaces[h] == o.renderMaterialFaces[rm]) { isLast = false; break; }
                if (!isLast) continue;
                std::array<uint8_t, 16> u{};
                std::memcpy(u.data(), o.renderMaterialUUIDs[rm], 16);
                bool isNull = true;
                for (uint8_t b : u) if (b != 0) { isNull = false; break; }
                if (!isNull) unique.insert(u);
            }
        }
        uint32_t written = 0;
        uint64_t digest = 0xCBF29CE484222325ull;
        for (const auto& u : unique) {
            for (uint8_t b : u) { digest ^= (uint64_t)b; digest *= 0x100000001B3ull; }
            if (written < maxOut) std::memcpy(outMat + (size_t)written * 16, u.data(), 16);
            ++written;
        }
        if (total) *total = written;
        if (missing) *missing = miss;
        if (setDigest) *setDigest = unique.empty() ? 0 : digest;
        return _generation.load();
    }

    /* ─── [JOURNALFIX] READY-TEXTURE OWNER FAN (2026-08-02, LOWS WAR battle 5) ──────
     * THE HOLE THIS CLOSES. The engine journals two texture-keyed content mutations
     * into the non-rigged ready-UUID carrier (draw_builder.cpp push_mesh_ready_uuid):
     *   (a) the TEXTURE-READY refeed — a face dropped at emit because its texture was
     *       not resident (noteEmitSkipUnresolved) whose texture has now landed, and
     *   (b) the SOFT-ALPHA VERDICT FLIP — LL analyzeAlpha refining on a re-upload,
     *       which flips getOrCreateMaterial's `blend` key => a DIFFERENT MaterialHandle
     *       and (because dc.renderLayer = softA ? 1 : layerForFace) a different
     *       renderLayer for a face on an ALREADY-RETAINED object.
     * Both are keyed by TEXTURE UUID. Haskell resolved texture UUID -> owning localID
     * by folding `soTextureIDs ++ Map.elems soGLTFOverrides` over `visible`
     * (OpenGirl.hs nrReadyLids). That fold went DEAD on 2026-07-17: the S6 slim
     * marshal (157b795f, peekSceneObjectSlim) sets soTextureIDs = [] and
     * soGLTFOverrides = Map.empty for every non-avatar, non-self-HUD object. The
     * journal has been PUBLISHED-AND-DROPPED for world prims ever since — the events
     * still fire, the owners are never named, and the retained DrawCommand keeps a
     * SUPERSEDED material handle until the mod-31 RESYNC silently re-grounds it.
     * That is the un-journaled content-mutation class the [NRDRIFT] two-phase legs
     * have been convicting since 2026-07-10 (measured 2026-08-02 at 0.135
     * fieldMism/1000 compared on master, census `material|renderLayer`).
     *
     * WHY IT LIVES HERE. The manager owns the FAT CSceneObject (textureIDs[45] +
     * gltfOverrideUUIDs[16]); the slim tier deliberately does not marshal them. Doing
     * the fold C-side under ONE shared_lock restores the pre-slim semantics EXACTLY
     * (same two ingredient lists) without re-inflating the marshal that slim exists to
     * kill — and it is strictly CHEAPER than the Haskell fold it restores, which was
     * default-ON and shipped for a week before slim severed it.
     *
     * MATCHING. Keys are the FIRST 8 BYTES of each UUID as a uint64 (LLUUIDs are
     * random there), prefiltered by a 64-bit Bloom word so the overwhelming-majority
     * MISS costs one shift+and. A key collision would name an extra owner, i.e. one
     * spurious delta entry — additive-only, never a dropped heal, so the cheap key is
     * sound for this use. Null texture slots key to 0 and can never match a real
     * ready UUID.
     *
     * WALK SCOPE. The WHOLE store, not the visible set: passing ~10-16k candidate lids
     * per ready frame would cost more than the fold. A named owner that is not visible
     * this frame is HARMLESS — the retain build's g_nrVisibleSet gate skips it — so the
     * scope difference vs the pre-slim fold can only add coverage, never remove it.
     * outTotal reports the true owner count so the caller can see a cap overflow. */
    /* ─── [JOURNALFIX] THE DURABLE FAN (2026-08-02, final round) ──────────────────────────
     * WHAT THIS REPLACES. Every earlier fan WALKED the whole store per drain — O(|store|),
     * ~5.9 ms a call measured, which forced a coalescing cadence, which in turn cost the
     * CATEGORICAL kill of the COUNT/index-range class (a heal landing up to 8 frames late can
     * be sampled mid-flight). The cadence was a workaround for the walk; delete the walk and
     * the cadence goes with it. Nothing here is a knob.
     *
     * THE INDEX. One map from ASSET KEY -> localIDs naming it. The key is the first 8 bytes
     * of a UUID as uint64 (LLUUIDs are random there), and the three asset spaces — textures
     * (textureIDs ++ gltfOverrideUUIDs), geometry (meshID/sculptID), renderMaterials — share
     * ONE map because distinct UUIDs cannot collide across spaces any more than within one.
     * A key collision names an extra owner: one spurious delta re-emit, additive-only, never
     * a dropped heal — the same soundness argument the Bloom version relied on, now the only
     * place it is needed.
     *
     * COST, honestly. Maintenance is O(distinct keys of one object) — ≤45 textures + ≤16 gltf
     * + ≤16 renderMaterial + 2 geometry — on insert/replace/remove/clear and on the two
     * content updates that can change those fields. That is ~80 map ops per object arrival,
     * paid on the UDP/worker path where the object is already being memcpy'd whole (2633 B).
     * Against it: the fan becomes O(|ready|) lookups instead of O(16-33k) probes, i.e. the
     * 2.7 s of per-leg walking measured at cadence 8 goes away entirely. Reverse-index
     * lifetime is exactly the object's, so it cannot leak or go stale independently.
     *
     * WHY NOT AN unordered_multimap: erase-by-value on a multimap is a range scan per key.
     * A vector per key with swap-erase keeps removal O(owners-of-that-key), which is small,
     * and keeps the common single-owner case to one allocation-free slot. */
    // The owner index is a conservative bucket index. Only all 16 zero bytes
    // denote null; a valid UUID with a zero prefix must still name its owners.
    static uint64_t assetIndexKey(const uint8_t* raw) {
        uint64_t prefix, suffix;
        std::memcpy(&prefix, raw, 8);
        std::memcpy(&suffix, raw + 8, 8);
        return prefix ? prefix : suffix;
    }
    /* 2026-09-13: the per-key owner list was a std::vector with a linear idempotency scan on
     * add and a linear erase -- O(run) per object per key, i.e. quadratic for a hot asset
     * (one texture named by thousands of objects at a crowded venue; dump 122614 caught the
     * UDP thread here under the scene lock while hs-render starved). unordered_set keeps
     * insert / erase / membership O(1); consumers only iterate. */
    void indexAddKey(uint64_t k, uint32_t lid) {
        if (k == 0) return;
        _assetToLids[k].insert(lid);   /* idempotent by construction */
    }
    void indexDelKey(uint64_t k, uint32_t lid) {
        if (k == 0) return;
        auto it = _assetToLids.find(k);
        if (it == _assetToLids.end()) return;
        it->second.erase(lid);
        if (it->second.empty()) _assetToLids.erase(it);
    }
    /* Visit every asset key an object names. ONE definition, used by add and remove alike, so
     * the two can never drift out of agreement (the failure mode that would strand entries). */
    template <typename F>
    static void forEachAssetKey(const CSceneObject& o, F&& f) {
        auto key = [](const uint8_t* raw) { return assetIndexKey(raw); };
        int nt = (int)o.texIdCount; if (nt > SCENE_MAX_TEX_IDS) nt = SCENE_MAX_TEX_IDS;
        for (int i = 0; i < nt; ++i) f(key(o.textureIDs[i]));
        int ng = (int)o.gltfOverrideCount; if (ng > SCENE_MAX_FACES) ng = SCENE_MAX_FACES;
        for (int i = 0; i < ng; ++i) f(key(o.gltfOverrideUUIDs[i]));
        int nm = (int)o.renderMaterialCount; if (nm > SCENE_MAX_FACES) nm = SCENE_MAX_FACES;
        for (int i = 0; i < nm; ++i) f(key(o.renderMaterialUUIDs[i]));
        for(int i=0;i<std::min<int>(o.faceCount,SCENE_MAX_FACES);++i)
            f(key(o.faceData[i].materialID)); // legacy definition arrival/normal ready fan
        if (o.hasMeshID)   f(key(o.meshID));
        if (o.hasSculptID) f(key(o.sculptID));
    }
    void indexAddObject(const CSceneObject& o) {
        forEachAssetKey(o, [&](uint64_t k) { indexAddKey(k, o.localId); });
    }
    void indexDelObject(const CSceneObject& o) {
        forEachAssetKey(o, [&](uint64_t k) { indexDelKey(k, o.localId); });
    }

    /* KEY SETS (blocker 1, 2026-08-02). v1 took ONE set and matched it against the object's
     * STORED textureIDs/gltfOverrides. That is not how the builder resolves a face:
     * getFaceTextureUUID applies a precedence (gltfOverride > renderMaterial->baseColorTex >
     * TE), and the whole object may first have had its textureIDs REPLACED by the decoded
     * mesh's face-data fallback. Rather than teach the manager that precedence — which would
     * mean copying fat objects out or calling back under this lock — the caller inverts its
     * OWN tables and hands us the widened owner keys:
     *   texKeys  : ready textures            -> match textureIDs ++ gltfOverrideUUIDs
     *   meshKeys : meshes whose fallback texIDs contain a ready texture -> match meshID/sculptID
     *   matKeys  : renderMaterials whose baseColorTex is a ready texture -> match renderMaterialUUIDs
     * Any set may be empty. Matching stays three flat lookups over fields this store already
     * owns; the manager needs no precedence table and takes no callback. */
    uint32_t fanReadyOwners(const uint8_t* texUuids, uint32_t nTex,
                            const uint8_t* meshUuids, uint32_t nMesh,
                            const uint8_t* matUuids, uint32_t nMat,
                            uint32_t* outLids, uint32_t maxOut,
                            uint32_t* outTotal, bool stopOnOverflow = false) const {
        if (outTotal) *outTotal = 0;
        if (!outLids || maxOut == 0) return 0;
        /* O(|ready|), not O(|store|). The three key spaces share one index (see the block
         * above); the caller still passes them separately because it is the side that knows
         * how to WIDEN a ready texture into the mesh/material keys the builder's effective-UUID
         * precedence can reach, and that inversion stays where the tables live. */
        std::unordered_set<uint32_t> seen;
        uint32_t written = 0, total = 0;
        bool overflow = false;
        std::shared_lock lock(_mutex);
        auto emit = [&](const uint8_t* p, uint32_t n) {
            if (!p || overflow) return;
            for (uint32_t i = 0; i < n; ++i) {
                uint64_t k = assetIndexKey(p + (size_t)i * 16);
                if (k == 0) continue;                 /* null UUID never journals */
                auto it = _assetToLids.find(k);
                if (it == _assetToLids.end()) continue;
                for (uint32_t lid : it->second) {
                    if (!seen.insert(lid).second) continue;   /* an owner names >1 ready asset */
                    ++total;
                    if (written < maxOut) outLids[written++] = lid;
                    else if (stopOnOverflow) { overflow = true; return; }
                }
            }
        };
        emit(texUuids,  nTex);
        emit(meshUuids, nMesh);
        emit(matUuids,  nMat);
        if (outTotal) *outTotal = total;
        return written;
    }

    /* Scene-graph→C++ migration B1: enumerate all ROOT avatars.
     * Mirrors the Haskell snapshotAll avatar predicate exactly
     * (AvatarAttachmentCache.hs:120-123): pcode==PCODE_AVATAR && parentId==0.
     * (The Haskell `notNull (soFullID so)` guard is intentionally NOT mirrored:
     * B1 is the additive read API; the TP-time caller applies its own identity
     * filter where needed, and the oracle compares enumeration sets — a null-id
     * root avatar in the C++ store would also appear in the TVar Map.elems walk,
     * so excluding it here while the TVar includes it would itself diverge.)
     * Same by-value copy under shared_lock as getNearbyObjects' phase-3 write. */
    uint32_t avatarWaitSnapshot(CSceneObject* avatars, uint32_t avatarCap,
            CAvatarWaitPart* parts, uint32_t partCap, uint32_t& avatarCount, uint32_t& partCount) const {
        std::shared_lock lock(_mutex);
        avatarCount = 0; partCount = 0;
        uint32_t errors = 0;
        for (const auto& [lid, obj] : _objects) {
            if (obj.pcode == PCODE_AVATAR) {
                if (avatarCount < avatarCap) avatars[avatarCount] = obj;
                ++avatarCount;
            }
            if (!obj.hasMeshID) continue;
            /* ANIMESH (7th walk, lane D re-gate 2026-10-04): remember whether the hop just below the avatar (the
             * attachment root) is a marked animesh root; such parts are flagged, not attributed silently. */
            bool rootAnimesh = scene_animesh_marked(obj.isSculpt, obj.sculptType) != 0;
            auto parent = _objects.find(obj.parentId);
            unsigned depth = 0;
            while (parent != _objects.end() && parent->second.pcode != PCODE_AVATAR && depth++ < 64) {
                rootAnimesh = scene_animesh_marked(parent->second.isSculpt, parent->second.sculptType) != 0;
                parent = _objects.find(parent->second.parentId);
            }
            if (depth >= 64) { ++errors; continue; }
            if (parent == _objects.end()) continue;
            if (partCount < partCap) {
                auto& p = parts[partCount]; p.avatarLid = parent->second.localId;
                p.animeshHidden = rootAnimesh ? 1u : 0u;
                std::memcpy(p.meshId, obj.meshID, 16);
                p.texIdCount = std::min<unsigned>(obj.texIdCount, SCENE_MAX_TEX_IDS);
                std::memcpy(p.textureIDs, obj.textureIDs, p.texIdCount * 16);
            }
            ++partCount;
        }
        return errors;
    }

    /* [MUDDY P v4 GHOST] scene_filter_present_avatars: keep (in order, in place) the lids that are a PCODE_AVATAR object
     * now. One shared lock for the whole batch; the same find + pcode test as avatarWaitPartsOf below. */
    uint32_t filterPresentAvatars(uint32_t* lids, uint32_t n) const {
        std::shared_lock lock(_mutex);
        uint32_t k = 0;
        for (uint32_t i = 0; i < n; ++i) {
            const auto it = _objects.find(lids[i]);
            if (it != _objects.end() && it->second.pcode == PCODE_AVATAR) lids[k++] = lids[i];
        }
        return k;
    }

    /* [MUDDY P v5 KILLFILTER] scene_present_avatar_pairs: keep[i] = 1 iff lids[i] is a PCODE_AVATAR object NOW whose fullId
     * is uuids[i*16..] (the lid map + the same memcmp as the store's reuse test); returns how many are 1. A lid reused by
     * another avatar is 0 (keyed uuid + lid). One shared lock for the batch. */
    uint32_t presentAvatarPairs(const uint8_t* uuids, const uint32_t* lids, uint32_t n, uint8_t* keep) const {
        std::shared_lock lock(_mutex);
        uint32_t k = 0;
        for (uint32_t i = 0; i < n; ++i) {
            const auto it = _objects.find(lids[i]);
            const bool ok = it != _objects.end() && it->second.pcode == PCODE_AVATAR &&
                            std::memcmp(it->second.fullId, uuids + 16u * i, 16) == 0;
            keep[i] = ok ? 1u : 0u;
            k += ok ? 1u : 0u;
        }
        return k;
    }

    /* [MUDDY P v4 D1] scene_avatar_range_batch: per lid, is that avatar inside the nearby query's set for (cam, drawDist)?
     * The verdict IS snapMemberWalkLocked (the A-T store walk: every chain node exists with pcode PRIM/AVATAR, the top has
     * parentId 0 and rootInRange accepts it), so a seated avatar is judged by its ROOT, as computeNearbySetLocked does. A
     * second walk under the same lock finds the root only to split the "no" verdict and to print the distance:
     * out[i] 1 = in range, 0 = beyond draw distance (a root exists, rootInRange refuses it), 2 = chain broken (a missing or
     * non-PRIM/AVATAR link, a cycle, or > 64 hops: no root reaches it), 3 = not an avatar now. dist[i] = |root - cam| and
     * reach[i] = drawDist + half the root's largest scale (-1 / -1 when no root). One shared lock for the batch.
     * Print-only reader (avatar_wait.cpp v4WitnessFrame). */
    void avatarRangeBatch(const uint32_t* lids, uint32_t n, float camX, float camY, float camZ, float drawDist,
                          uint8_t* out, float* dist, float* reach) const {
        std::shared_lock lock(_mutex);
        for (uint32_t i = 0; i < n; ++i) {
            dist[i] = -1.f; reach[i] = -1.f;
            const auto it = _objects.find(lids[i]);
            if (it == _objects.end() || it->second.pcode != PCODE_AVATAR) { out[i] = 3; continue; }
            const bool member = snapMemberWalkLocked(lids[i], camX, camY, camZ, drawDist);
            const CSceneObject* root = nullptr;
            uint32_t seen[64];
            uint32_t cur = lids[i];
            for (int d = 0; d < 64; ++d) {   /* the same walk rules as snapMemberWalkLocked */
                bool cyc = false;
                for (int k = 0; k < d; ++k) if (seen[k] == cur) { cyc = true; break; }
                if (cyc) break;
                seen[d] = cur;
                const auto ot = _objects.find(cur);
                if (ot == _objects.end()) break;
                const CSceneObject& o = ot->second;
                if (o.pcode != PCODE_PRIM && o.pcode != PCODE_AVATAR) break;
                if (o.parentId == 0) { root = &o; break; }
                cur = o.parentId;
            }
            if (root) {
                const float dx = root->posX - camX, dy = root->posY - camY, dz = root->posZ - camZ;
                float mx = root->scaleX;
                if (root->scaleY > mx) mx = root->scaleY;
                if (root->scaleZ > mx) mx = root->scaleZ;
                dist[i] = std::sqrt(dx*dx + dy*dy + dz*dz);
                reach[i] = drawDist + mx * 0.5f;
            }
            out[i] = member ? 1 : (root ? 0 : 2);
        }
    }

    /* [MUDDY P v3 DROP] ONE avatar's rows of avatarWaitSnapshot above, without walking _objects: a BFS down _childIndex
     * from the avatar (the change-driven cloud-keep drop reads only the kept avatars). The rows are the ones the up-walk
     * attributes to this avatar: a part is a hasMeshID object whose nearest PCODE_AVATAR ancestor is this avatar, with
     * fewer than 64 non-avatar hops between (else an error, as there); the BFS does not descend below another avatar (its
     * parts are that avatar's) but emits that avatar's own row if it has a mesh (the up-walk never tests the part's own
     * pcode). animeshHidden = the mark of the level-1 node (the attachment root), the up-walk's last assignment. Each
     * child is re-checked `parentId == plid` (_childIndex tolerates stale entries). The census oracle in avatar_wait.cpp
     * compares these rows with the snapshot's. Returns 1 and the avatar row when avatarLid is an avatar, else 0. */
    uint8_t avatarWaitPartsOf(uint32_t avatarLid, CSceneObject* avatarOut, CAvatarWaitPart* parts, uint32_t partCap,
                              uint32_t& partCount, uint32_t& errors) const {
        std::shared_lock lock(_mutex);
        partCount = 0; errors = 0;
        const auto av = _objects.find(avatarLid);
        if (av == _objects.end() || av->second.pcode != PCODE_AVATAR) return 0;
        if (avatarOut) *avatarOut = av->second;
        struct Node { uint32_t lid; unsigned level; bool rootAnimesh; };
        std::vector<Node> queue;
        const auto pushChildren = [&](uint32_t plid, unsigned level, bool inherit, bool rootLevel) {
            const auto ci = _childIndex.find(plid);
            if (ci == _childIndex.end()) return;
            for (const uint32_t c : ci->second) {
                const auto o = _objects.find(c);
                if (o == _objects.end() || o->second.parentId != plid) continue;
                const bool mark = rootLevel ? scene_animesh_marked(o->second.isSculpt, o->second.sculptType) != 0 : inherit;
                queue.push_back(Node{c, level, mark});
            }
        };
        pushChildren(avatarLid, 1u, false, true);
        for (size_t i = 0; i < queue.size(); ++i) {
            const Node n = queue[i];
            const auto o = _objects.find(n.lid);
            if (o == _objects.end()) continue;
            const CSceneObject& obj = o->second;
            if (n.level - 1u >= 64u) { if (obj.hasMeshID) ++errors; continue; }
            if (obj.hasMeshID) {
                if (partCount < partCap) {
                    auto& p = parts[partCount]; p.avatarLid = avatarLid;
                    p.animeshHidden = n.rootAnimesh ? 1u : 0u;
                    std::memcpy(p.meshId, obj.meshID, 16);
                    p.texIdCount = std::min<unsigned>(obj.texIdCount, SCENE_MAX_TEX_IDS);
                    std::memcpy(p.textureIDs, obj.textureIDs, p.texIdCount * 16);
                }
                ++partCount;
            }
            if (obj.pcode != PCODE_AVATAR) pushChildren(n.lid, n.level + 1u, n.rootAnimesh, false);
        }
        return 1;
    }

    uint32_t getAvatars(CSceneObject* outBuf, uint32_t maxOut) const {
        std::shared_lock lock(_mutex);
        uint32_t written = 0;
        for (const auto& [lid, obj] : _objects) {
            if (written >= maxOut) break;
            if (obj.pcode == PCODE_AVATAR && obj.parentId == 0) {
                outBuf[written] = obj;  /* flat memcpy */
                written++;
            }
        }
        return written;
    }

    /* Scene-graph→C++ migration B1: BFS the attachment subtree rooted at
     * parentLid. CRITICAL child filter (the scope's flagged trap):
     *   (obj.parentId == parent) AND (obj.state > 0)
     * matching the Haskell shelterSelf root-attachment predicate
     * (SelfAvatarShelter.hs:68-70: soParentID==bodyLID && soState>0). This is
     * NOT the getNearbyObjects child filter (pcode-only, no state gate) — a
     * state==0 object is deliberately EXCLUDED here. The BFS frontier walks one
     * tier at a time (attachment trees are shallow, 2-4 deep); each descendant
     * tier is gated by the SAME state>0 filter against its parent. */
    uint32_t getChildren(uint32_t parentLid,
                         CSceneObject* outBuf, uint32_t maxOut) const {
        std::shared_lock lock(_mutex);
        if (_objects.empty() || maxOut == 0) return 0;

        std::unordered_set<uint32_t> included;
        std::unordered_set<uint32_t> frontier;
        frontier.insert(parentLid);

        while (!frontier.empty()) {
            std::unordered_set<uint32_t> next;
            for (const auto& [lid, obj] : _objects) {
                if (obj.parentId == 0) continue;             /* roots are not children */
                if (included.count(lid)) continue;           /* already included */
                if (lid == parentLid) continue;              /* never the root itself */
                if (frontier.count(obj.parentId) &&
                    obj.state > 0) {                         /* THE state>0 trap */
                    included.insert(lid);
                    next.insert(lid);
                }
            }
            if (next.empty()) break;
            frontier = std::move(next);
        }

        uint32_t written = 0;
        for (uint32_t lid : included) {
            if (written >= maxOut) break;
            auto it = _objects.find(lid);
            if (it != _objects.end()) {
                outBuf[written] = it->second;  /* flat memcpy */
                written++;
            }
        }
        return written;
    }

    /* PIN_SEQ(scene-journal-read): return a COMPLETE delta or false. Never report
     * success with a truncated lane; callers use these IDs to reuse cached bytes. */
    bool getChangesSince(uint64_t sinceGen,
                         uint32_t* addedBuf, uint32_t* removedBuf,
                         uint32_t maxPerType,
                         uint32_t& nAdded, uint32_t& nRemoved) const {
        std::shared_lock lock(_mutex);
        nAdded = 0;
        nRemoved = 0;

        uint64_t curGen = _generation.load(std::memory_order_relaxed);
        if (sinceGen >= curGen) return true;  /* nothing changed */

        /* Check if our log covers this range */
        if (_changeLogCount == 0) return false;

        uint32_t startIdx;
        if (_changeLogCount < CHANGE_LOG_SIZE) {
            startIdx = 0;
        } else {
            startIdx = _changeLogHead;  /* oldest entry */
        }

        /* Check if oldest entry's gen is new enough */
        uint64_t oldestGen = _changeLog[startIdx].gen;
        if (oldestGen > sinceGen + 1) {
            return false;  /* gap — log was overwritten */
        }

        /* Collect changes, dedup: if an ID appears as both ADD+REMOVE,
         * only keep the latest action */
        std::unordered_map<uint32_t, uint8_t> latest;
        for (uint32_t i = 0; i < _changeLogCount; i++) {
            uint32_t idx = (startIdx + i) % CHANGE_LOG_SIZE;
            const ChangeEntry& e = _changeLog[idx];
            if (e.gen > sinceGen) {
                latest[e.localId] = e.action;
            }
        }

        uint32_t wantAdded = 0, wantRemoved = 0;
        for (const auto& entry : latest) {
            if (entry.second == CHANGE_ADD) ++wantAdded;
            else if (entry.second == CHANGE_REMOVE) ++wantRemoved;
        }
        /* Count before writing: on refusal both counts stay zero and the caller's
         * buffers stay untouched. Exactly-full is complete and may succeed. */
        if (wantAdded > maxPerType || wantRemoved > maxPerType) return false;
        for (const auto& [lid, action] : latest) {
            if (action == CHANGE_ADD) {
                addedBuf[nAdded++] = lid;
            } else if (action == CHANGE_REMOVE) {
                removedBuf[nRemoved++] = lid;
            }
        }
        return true;
    }

    /* R1 (scSnap) — seq-ordered CONTENT journal window drain.
     *
     * Ordinals are 1-based content-push counts: _contentPushed after a push == the
     * ordinal of that push; sinceOrd==0 means "have seen nothing". The window
     * returned is ordinals (sinceOrd, pushed], emitted OLDEST-FIRST, with contiguous
     * strictly-increasing seq values.
     *
     * Contract (blueprint F2/F8):
     *   - cap < CHANGE_LOG_SIZE            -> DRAIN_CAP,      no state read, no advance.
     *   - sinceEpoch != g_laneClearEpoch   -> DRAIN_EPOCH,    a clear() intervened; the
     *                                         epoch test PRECEDES any window read, so a
     *                                         pre-clear cursor never yields a plausible
     *                                         partial. Caller must full-resync.
     *   - pushed - sinceOrd > CHANGE_LOG_SIZE -> DRAIN_OVERFLOW, ring wrapped past the
     *                                         cursor. Caller must full-resync.
     *   - else                             -> DRAIN_OK, *nOut = pushed - sinceOrd rows.
     * pushedNow and epochNow are set on every path EXCEPT DRAIN_CAP (which reads no
     * state), so the caller can always re-baseline its (cursor, epoch) after a refusal.
     *
     * Slot map: _changeLogHead is the NEXT-write index, so the newest entry (ordinal
     * `pushed`) is at (head-1). For ordinal `ord`, back = pushed-ord (0 == newest) and
     * idx = (head - 1 - back) mod SIZE. (The blueprint's `(head-(pushed-ord))` assumed
     * head == newest-index; this code's head is next-write, hence the -1. See report.) */
    uint8_t journalDrain(uint64_t sinceOrd, uint64_t sinceEpoch, uint32_t cap,
                         uint64_t* outSeq, uint32_t* outLid, uint8_t* outAction,
                         uint32_t* nOut, uint64_t* pushedNow, uint64_t* epochNow) const {
        if (nOut) *nOut = 0;
        if (cap < CHANGE_LOG_SIZE) return DRAIN_CAP;
        std::shared_lock lock(_mutex);
        uint64_t epoch = g_laneClearEpoch.load(std::memory_order_acquire);
        if (epochNow)  *epochNow  = epoch;
        uint64_t pushed = _contentPushed;
        if (pushedNow) *pushedNow = pushed;
        if (sinceEpoch != epoch) return DRAIN_EPOCH;   /* epoch test precedes window read */
        if (sinceOrd > pushed)   return DRAIN_OVERFLOW; /* cursor ahead of store (impossible same-epoch) */
        uint64_t delta = pushed - sinceOrd;
        if (delta > CHANGE_LOG_SIZE) return DRAIN_OVERFLOW;
        uint32_t head = _changeLogHead;
        for (uint64_t k = 0; k < delta; ++k) {
            uint64_t back = (delta - 1) - k;   /* k=0 -> oldest (back=delta-1); k=delta-1 -> newest */
            uint32_t idx = (uint32_t)(((uint64_t)head + CHANGE_LOG_SIZE - 1 - back) % CHANGE_LOG_SIZE);
            const ChangeEntry& e = _changeLog[idx];
            if (outSeq)    outSeq[k]    = e.seq;
            if (outLid)    outLid[k]    = e.localId;
            if (outAction) outAction[k] = e.action;
        }
        if (nOut) *nOut = (uint32_t)delta;
        return DRAIN_OK;
    }

    /* R1 (scSnap) — seq-ordered XFORM journal window drain. Identical contract to
     * journalDrain over the XFORM ring; entries carry no action (every entry is a
     * "moved" signal). Ordinals are 1-based _xformPushed counts. */
    uint8_t xformDrain(uint64_t sinceOrd, uint64_t sinceEpoch, uint32_t cap,
                       uint64_t* outSeq, uint32_t* outLid,
                       uint32_t* nOut, uint64_t* pushedNow, uint64_t* epochNow) const {
        if (nOut) *nOut = 0;
        if (cap < XFORM_LOG_SIZE) return DRAIN_CAP;
        std::shared_lock lock(_mutex);
        uint64_t epoch = g_laneClearEpoch.load(std::memory_order_acquire);
        if (epochNow)  *epochNow  = epoch;
        uint64_t pushed = _xformPushed;
        if (pushedNow) *pushedNow = pushed;
        if (sinceEpoch != epoch) return DRAIN_EPOCH;
        if (sinceOrd > pushed)   return DRAIN_OVERFLOW;
        uint64_t delta = pushed - sinceOrd;
        if (delta > XFORM_LOG_SIZE) return DRAIN_OVERFLOW;
        uint32_t head = _xformHead;
        for (uint64_t k = 0; k < delta; ++k) {
            uint64_t back = (delta - 1) - k;
            uint32_t idx = (uint32_t)(((uint64_t)head + XFORM_LOG_SIZE - 1 - back) % XFORM_LOG_SIZE);
            const XformEntry& e = _xformLog[idx];
            if (outSeq) outSeq[k] = e.seq;
            if (outLid) outLid[k] = e.lid;
        }
        if (nOut) *nOut = (uint32_t)delta;
        return DRAIN_OK;
    }

    /* ======================================================================
     * R2 (scSnap, 2026-09-04) — scene_snapshot_advance. Design: the incremental
     * C++ snapshot (_SCSNAP_INCREMENTAL_CPP_DESIGN_2026-09-04.md §3) mapped by
     * _SCSNAP_IMPL_BLUEPRINT_2026-09-04.md §3.1 with its findings F1-F8 applied.
     *
     * Phase skeleton (one call per frame, one owner thread):
     *   P0 [no lock]    tag0, φ := hudFull_old △ hudFull_in, selector → mode.
     *                   mode 6 → return; mode 0 → return; mode 5 → §3.3.2 (no store read).
     *   P1 [shared #1]  tag1 + ordinals; ε moved or ring overflow ⇒ replaceAll under
     *                   THIS lock. Drain both rings (o_c, o_x] → merge by seq → §2.5 fold
     *                   → touched/removed. 3-vs-2' decided HERE from |touched ∪ removed|
     *                   (F5). Mirror patch (removed → free row; touched → update/alloc
     *                   columns; members hydrated into scratch). Non-κ: arrival rule at
     *                   this instant, entered hydrated, A-T, A-S half 1; tags := S1.
     *   κ only, lock released:
     *   P2 [pool,FREE]  rootFlag[row] over ALL mirror rows (rootInRange).
     *   P3 [pool,FREE]  per-root subtree BFS over the CSR → memNew[row].
     *   P4 [serial]     entered := memNew ∧ ¬member; leftDiff := member ∧ ¬memNew.
     *   P5 [shared #2]  seam protocol §3.6: drain W=(o1,o2], relevance test; ACCEPT
     *                   (patch W, re-hydrate seamTouched ∩ (M_old ∪ entered) + entered
     *                   at Σ2) or REJECT (serial redo under this lock). A-T κ per-named-
     *                   lid chain walk; A-S half 1; tags := S2.
     *   P6 [pool,FREE]  classify candidates → kind (arrived > full > xform > none).
     *   P7 [serial]     COUNT (refuse ⇒ valid:=false, nothing else) → COMMIT → EXPORT
     *                   lid-ascending; A-S half 2 after export.
     *
     * RAILS: the scene shared_lock is NEVER held across job_parallel_for (dispatches
     * happen strictly between the two κ locks; every other mode is single-lock and
     * serial). g_snapMu is taken only here, never from a job body. No Haskell heap is
     * touched from any pool thread (POD in, POD out).
     *
     * PIN classes: P0/mode-5 FREE · P1 PIN_SEQ(journal-fold) · P2/P3/P6 FREE ·
     * P4 FREE · P5 PIN_SEQ(accepted-state) · P7 PIN_SEQ(delta-order).
     * ====================================================================== */

    /* Drain cores for a caller that ALREADY holds _mutex and has checked the epoch
     * (the public drains take the lock themselves; the advance must not re-lock). */
    uint8_t drainContentCoreLocked(uint64_t sinceOrd, uint64_t* outSeq, uint32_t* outLid,
                                   uint8_t* outAction, uint32_t& n) const {
        n = 0;
        const uint64_t pushed = _contentPushed;
        if (sinceOrd > pushed) return DRAIN_OVERFLOW;
        const uint64_t delta = pushed - sinceOrd;
        if (delta > CHANGE_LOG_SIZE) return DRAIN_OVERFLOW;
        const uint32_t head = _changeLogHead;
        for (uint64_t k = 0; k < delta; ++k) {
            const uint64_t back = (delta - 1) - k;
            const uint32_t idx = (uint32_t)(((uint64_t)head + CHANGE_LOG_SIZE - 1 - back) % CHANGE_LOG_SIZE);
            const ChangeEntry& e = _changeLog[idx];
            outSeq[k] = e.seq; outLid[k] = e.localId; outAction[k] = e.action;
        }
        n = (uint32_t)delta;
        return DRAIN_OK;
    }
    uint8_t drainXformCoreLocked(uint64_t sinceOrd, uint64_t* outSeq, uint32_t* outLid,
                                 uint32_t& n) const {
        n = 0;
        const uint64_t pushed = _xformPushed;
        if (sinceOrd > pushed) return DRAIN_OVERFLOW;
        const uint64_t delta = pushed - sinceOrd;
        if (delta > XFORM_LOG_SIZE) return DRAIN_OVERFLOW;
        const uint32_t head = _xformHead;
        for (uint64_t k = 0; k < delta; ++k) {
            const uint64_t back = (delta - 1) - k;
            const uint32_t idx = (uint32_t)(((uint64_t)head + XFORM_LOG_SIZE - 1 - back) % XFORM_LOG_SIZE);
            const XformEntry& e = _xformLog[idx];
            outSeq[k] = e.seq; outLid[k] = e.lid;
        }
        n = (uint32_t)delta;
        return DRAIN_OK;
    }

    /* Independent store-side membership (A-T, design §5.2 member_Σ): walk UP the
     * parent chain in _objects; member iff every node exists with pcode ∈ {9,47}, the
     * top has parentId==0 and rootInRange accepts it. Reads the STORE, not the mirror,
     * the CSR or the closure code. Caller holds _mutex. */
    bool snapMemberWalkLocked(uint32_t l, float camX, float camY, float camZ, float dd) const {
        uint32_t seen[64];
        uint32_t cur = l;
        for (int d = 0; d < 64; ++d) {
            for (int k = 0; k < d; ++k) if (seen[k] == cur) return false;   /* cycle */
            seen[d] = cur;
            auto it = _objects.find(cur);
            if (it == _objects.end()) return false;
            const CSceneObject& o = it->second;
            if (o.pcode != PCODE_PRIM && o.pcode != PCODE_AVATAR) return false;
            if (o.parentId == 0)
                return rootInRange(o.posX, o.posY, o.posZ, o.scaleX, o.scaleY, o.scaleZ,
                                   camX, camY, camZ, dd);
            cur = o.parentId;
        }
        return false;   /* depth cap */
    }

    uint8_t snapshotAdvance(float camX, float camY, float camZ, float drawDist,
                            bool forceFull, bool slimObjects,
                            const uint32_t* hudIn, uint32_t hudN,
                            CSceneObject* outRows, uint8_t* outKinds, uint32_t rowCap,
                            uint32_t* outRemoved, uint32_t removeCap,
                            CSceneObject* oracleRows, uint32_t oracleCap,
                            CSceneSnapMeta* meta) {
        using namespace scsnap;
        using clk = std::chrono::steady_clock;
        uint64_t* C = g_scsnapCnt;
        auto usBetween = [](clk::time_point a, clk::time_point b) -> uint32_t {
            const long long d = std::chrono::duration_cast<std::chrono::microseconds>(b - a).count();
            return d < 0 ? 0u : (uint32_t)std::min<long long>(d, 0xFFFFFFFFll);
        };
        const auto tStart = clk::now();
        C[SCSNAP_CALLS]++;

        /* ---- F6: owner-thread pin. CAS on first call; a different thread is REFUSED
         * (return 0, base invalidated), never aborted. ---- */
        {
            uint64_t me = (uint64_t)std::hash<std::thread::id>{}(std::this_thread::get_id());
            if (me == 0) me = 1;
            uint64_t expect = 0;
            if (!g_snapOwnerTid.compare_exchange_strong(expect, me) && expect != me) {
                C[SCSNAP_REFUSALS]++; C[SCSNAP_REFUSAL_THREAD]++;
                std::lock_guard<std::mutex> lg(g_snapMu);
                g_snap.valid = false;
                if (meta) { std::memset(meta, 0, sizeof(*meta)); }
                return 0;
            }
        }
        if (!meta) { C[SCSNAP_REFUSALS]++; C[SCSNAP_REFUSAL_ARGS]++; return 0; }
        std::memset(meta, 0, sizeof(*meta));
        if (!outRows || !outKinds || !outRemoved || rowCap == 0) {
            C[SCSNAP_REFUSALS]++; C[SCSNAP_REFUSAL_ARGS]++;
            std::lock_guard<std::mutex> lg(g_snapMu);
            g_snap.valid = false;
            return 0;
        }

        bool contended = false;
        if (!g_snapMu.try_lock()) { contended = true; C[SCSNAP_CONTENTION]++; g_snapMu.lock(); }
        std::lock_guard<std::mutex> lg(g_snapMu, std::adopt_lock);
        Snap& S = g_snap;
        S.ensureBuffers();
        S.beginFrame();
        meta->contention = contended ? 1 : 0;

        auto fillTags = [&]() {
            meta->gen = S.gen; meta->tgen = S.tgen; meta->sgen = S.sgen; meta->epoch = S.epoch;
            meta->cContent = S.cContent; meta->cXform = S.cXform;
            meta->anchorX = S.ax; meta->anchorY = S.ay; meta->anchorZ = S.az;
            meta->nMembers = S.nMembers; meta->nPolicy = (uint32_t)S.phiLids.size();
            meta->totalUs = usBetween(tStart, clk::now());
        };
        auto refuse = [&](int slot) -> uint8_t {
            C[SCSNAP_REFUSALS]++; C[slot]++;
            S.valid = false;
            fillTags();
            return 0;
        };

        /* ═══ P0 [no lock]: epoch, φ, selector ═══ */
        const uint64_t eps0 = g_laneClearEpoch.load(std::memory_order_acquire);
        if (S.disabledEpoch == eps0) {
            C[SCSNAP_MODE6]++; C[SCSNAP_DISABLED_FRAMES]++;
            meta->mode = MODE_6; fillTags();
            return 1;
        }
        /* φ := hudFull_old △ hudFull_in (policy is a selector input; slim off ⇒ H_in = ∅). */
        S.hudIn.clear();
        if (slimObjects && hudIn && hudN) {
            S.hudIn.assign(hudIn, hudIn + hudN);
            std::sort(S.hudIn.begin(), S.hudIn.end());
            S.hudIn.erase(std::unique(S.hudIn.begin(), S.hudIn.end()), S.hudIn.end());
        }
        {
            size_t i = 0, j = 0;
            const auto& A = S.hudFull; const auto& B = S.hudIn;
            while (i < A.size() && j < B.size()) {
                if (A[i] < B[j]) S.phiLids.push_back(A[i++]);
                else if (A[i] > B[j]) S.phiLids.push_back(B[j++]);
                else { ++i; ++j; }
            }
            while (i < A.size()) S.phiLids.push_back(A[i++]);
            while (j < B.size()) S.phiLids.push_back(B[j++]);
            for (uint32_t l : S.phiLids) { const uint32_t r = S.find(l); if (r != NONE) S.phiStamp[r] = S.frameStamp; }
        }
        /* gens: read gen around tgen so a writer landing between the two loads is seen
         * as movement (legacy's frame-top read had the same one-frame race; this
         * narrows it). */
        const uint64_t g0 = _generation.load(std::memory_order_acquire);
        const uint64_t t0 = _transformGen.load(std::memory_order_acquire);
        const uint64_t g1 = _generation.load(std::memory_order_acquire);
        const bool genMoved  = !(g0 == g1 && g0 == S.gen);
        const bool tgenMoved = (t0 != S.tgen);
        const float cdx = camX - S.ax, cdy = camY - S.ay, cdz = camZ - S.az;
        const float camDist2 = cdx*cdx + cdy*cdy + cdz*cdz;
        const bool anchorMoved = camDist2 >= 16.0f || drawDist != S.add;   /* F3: drawDist is an anchor input */
        const bool emptyBase = S.valid && S.nMembers == 0 && !forceFull && eps0 == S.epoch;
        uint32_t mode;
        if (forceFull || !S.valid || eps0 != S.epoch) mode = MODE_4;
        else if (anchorMoved)                          mode = MODE_2;
        /* FREE selector: empty membership is a valid cursor base, but a refill
         * must use the mirror closure (the non-κ touched-child rule could admit
         * a child whose root is still out of range). No wholesale store query. */
        else if (S.nMembers == 0 && (genMoved || tgenMoved)) mode = MODE_2P;
        else if (!genMoved)                            mode = tgenMoved ? MODE_1 : (S.phiLids.empty() ? MODE_0 : MODE_5);
        else                                           mode = MODE_3;   /* provisional; 3 vs 2' inside lock #1 */

        if (mode == MODE_0) {
            C[SCSNAP_MODE0]++;
            meta->mode = MODE_0; fillTags();
            return 1;
        }

        /* ---- shared helpers over the mirror ---- */
        auto parFor = [&](size_t count, const std::function<void(size_t, size_t)>& fn, const char* tag) -> bool {
            if (count == 0) return false;
            if (!scsnapThreadsEnabled() || count < 64) { fn(0, count); return false; }
            job_parallel_for(count, fn, tag, 64);
            return true;
        };
        auto rootScan = [&](size_t b, size_t e) {
            for (size_t r = b; r < e; ++r) {
                const uint8_t p = S.pc[r];
                S.rootFlag[r] = (p != DEAD && S.par[r] == 0 && (p == PCODE_PRIM || p == PCODE_AVATAR)
                                 && rootInRange(S.px[r], S.py[r], S.pz[r], S.sx[r], S.sy[r], S.sz[r],
                                                camX, camY, camZ, drawDist)) ? 1 : 0;
            }
        };
        auto bfsRoots = [&](size_t b, size_t e) {
            thread_local std::vector<uint32_t> fr;
            for (size_t k = b; k < e; ++k) {
                const uint32_t root = S.roots[k];
                fr.clear(); fr.push_back(root); S.memNew[root] = 1;
                for (size_t qi = 0; qi < fr.size(); ++qi) {
                    const uint32_t p = fr[qi];
                    for (uint32_t ei = S.chOff[p]; ei < S.chOff[p + 1]; ++ei) {
                        const uint32_t c = S.chIdx[ei];
                        const uint8_t cp = S.pc[c];
                        if (cp != PCODE_PRIM && cp != PCODE_AVATAR) continue;
                        if (S.memNew[c]) continue;
                        S.memNew[c] = 1; fr.push_back(c);
                    }
                }
            }
        };
        auto compactRoots = [&]() {
            S.roots.clear();
            for (uint32_t r = 0; r < S.n; ++r) if (S.rootFlag[r]) S.roots.push_back(r);
        };
        /* Serial closure over the mirror (mode 4, κ REJECT redo, R3 shadow). */
        auto closureSerial = [&](uint64_t sg) {
            if (!S.csrValid || S.csrGen != sg) { S.rebuildCsr(sg); C[SCSNAP_CSR_REBUILDS]++; }
            std::fill(S.memNew.begin(), S.memNew.begin() + S.n, (uint8_t)0);
            rootScan(0, S.n); compactRoots(); bfsRoots(0, S.roots.size());
        };
        /* Hydrate a live row's scratch slot from Σ (caller holds _mutex). */
        auto hydrateRow = [&](uint32_t r) -> bool {
            auto it = _objects.find(S.lid[r]);
            const uint32_t ci = S.candFor(r);
            if (it == _objects.end()) { S.scrFound[ci] = 0; return false; }
            S.scr[ci] = it->second; S.scrFound[ci] = 1;
            sceneCopyNote(SC_SCSNAP, 1, sizeof(CSceneObject), 0);
            return true;
        };
        /* Mirror patch for one TOUCHED lid (caller holds _mutex). */
        auto patchTouched = [&](uint32_t l, bool hydrateMember) {
            auto it = _objects.find(l);
            uint32_t r = S.find(l);
            if (it == _objects.end()) {
                if (r != NONE) { if (S.member[r]) S.leftEv.push_back(l); S.freeRow(r); C[SCSNAP_TOUCHED_ABSENT]++; }
                else C[SCSNAP_XFORM_ABSENT]++;
                return;
            }
            const CSceneObject& o = it->second;
            if (r == NONE) r = S.allocRow(l);
            else if (S.par[r] != o.parentId) S.csrValid = false;
            S.par[r] = o.parentId; S.pc[r] = o.pcode;
            S.px[r] = o.posX; S.py[r] = o.posY; S.pz[r] = o.posZ;
            S.sx[r] = o.scaleX; S.sy[r] = o.scaleY; S.sz[r] = o.scaleZ;
            if (hydrateMember && S.member[r]) { const uint32_t ci = S.candFor(r); S.scr[ci] = o; S.scrFound[ci] = 1;
                sceneCopyNote(SC_SCSNAP, 1, sizeof(CSceneObject), 0); }
        };
        auto patchRemoved = [&](uint32_t l) {
            const uint32_t r = S.find(l);
            if (r == NONE) return;
            if (S.member[r]) S.leftEv.push_back(l);
            S.freeRow(r);
        };
        /* Drain + merge both rings from (cSince, xSince] into ev*. Caller holds _mutex
         * and has checked the epoch. Returns false on overflow. */
        auto drainMergeLocked = [&](uint64_t cSince, uint64_t xSince) -> bool {
            uint32_t nc = 0, nx = 0;
            if (drainContentCoreLocked(cSince, S.dSeq.data(), S.dLid.data(), S.dAct.data(), nc) != DRAIN_OK) return false;
            if (drainXformCoreLocked(xSince, S.xSeq.data(), S.xLid.data(), nx) != DRAIN_OK) return false;
            S.evSeq.clear(); S.evLid.clear(); S.evKind.clear();
            uint32_t i = 0, j = 0;
            while (i < nc || j < nx) {
                if (j >= nx || (i < nc && S.dSeq[i] < S.xSeq[j])) {
                    S.evSeq.push_back(S.dSeq[i]); S.evLid.push_back(S.dLid[i]);
                    S.evKind.push_back(S.dAct[i] == CHANGE_REMOVE ? EV_REMOVE : EV_ADD); ++i;
                } else {
                    S.evSeq.push_back(S.xSeq[j]); S.evLid.push_back(S.xLid[j]); S.evKind.push_back(EV_XFORM); ++j;
                }
            }
            return true;
        };
        /* §2.5 state machine (production): ∅/TOUCHED/REMOVED per lid over the seq order. */
        auto fold = [&](std::vector<uint32_t>& touchedOut, std::vector<uint32_t>& removedOut) {
            S.foldState.clear(); touchedOut.clear(); removedOut.clear();
            for (size_t i = 0; i < S.evLid.size(); ++i) {
                uint8_t& st = S.foldState[S.evLid[i]];
                switch (S.evKind[i]) {
                    case EV_ADD:    st = 1; break;
                    case EV_REMOVE: st = 2; break;
                    default:        if (st != 2) st = 1; break;   /* XFORM: REMOVED stays REMOVED */
                }
            }
            for (const auto& kv : S.foldState) (kv.second == 1 ? touchedOut : removedOut).push_back(kv.first);
            std::sort(touchedOut.begin(), touchedOut.end());
            std::sort(removedOut.begin(), removedOut.end());
        };
        /* A-T independent fold: closed form — REMOVED iff the LAST content event is a
         * REMOVE (XFORM never revives); TOUCHED iff any event and not REMOVED. */
        auto foldIndependent = [&](std::vector<uint32_t>& touchedOut, std::vector<uint32_t>& removedOut) {
            std::map<uint32_t, uint8_t> lastContent;   /* 0 none, 1 ADD, 2 REMOVE */
            std::map<uint32_t, bool> any;
            for (size_t i = 0; i < S.evLid.size(); ++i) {
                any[S.evLid[i]] = true;
                if (S.evKind[i] == EV_ADD) lastContent[S.evLid[i]] = 1;
                else if (S.evKind[i] == EV_REMOVE) lastContent[S.evLid[i]] = 2;
            }
            touchedOut.clear(); removedOut.clear();
            for (const auto& kv : any) {
                auto lc = lastContent.find(kv.first);
                if (lc != lastContent.end() && lc->second == 2) removedOut.push_back(kv.first);
                else touchedOut.push_back(kv.first);
            }
        };
        auto symDiffCount = [](const std::vector<uint32_t>& a, const std::vector<uint32_t>& b) -> uint64_t {
            uint64_t d = 0; size_t i = 0, j = 0;
            while (i < a.size() && j < b.size()) {
                if (a[i] < b[j]) { ++d; ++i; } else if (a[i] > b[j]) { ++d; ++j; } else { ++i; ++j; }
            }
            return d + (a.size() - i) + (b.size() - j);
        };
        auto finalizeLeft = [&]() {
            S.leftAll.clear();
            S.leftAll.insert(S.leftAll.end(), S.leftEv.begin(), S.leftEv.end());
            S.leftAll.insert(S.leftAll.end(), S.leftDiff.begin(), S.leftDiff.end());
            std::sort(S.leftAll.begin(), S.leftAll.end());
            S.leftAll.erase(std::unique(S.leftAll.begin(), S.leftAll.end()), S.leftAll.end());
        };
        auto candidateRow = [&](uint32_t r) -> const CSceneObject& {
            if (S.candStamp[r] == S.frameStamp && S.scrFound[S.candIdx[r]]) return S.scr[S.candIdx[r]];
            return S.rows[r];
        };

        /* ---- A-S half 1 (design §5.2): inside the frame's FINAL lock, after the
         * decision, before commit. The frozen reference is TRUTH (M*, Σ|M*), never the
         * candidate. `truthMode`: 0 non-κ (M* = M_old ∪ entered* − left*), 1 κ/mode-4
         * (store closure), 2 mode 5 (M_old). Caller holds _mutex. ---- */
        auto asHalf1 = [&](int truthMode, bool isReplaceAll) {
            C[SCSNAP_ORACLE_FRAMES]++;
            S.asArmed = true;
            std::unordered_set<uint32_t> mstar;
            if (truthMode == 1) {
                computeNearbySetLocked(camX, camY, camZ, drawDist, clk::now(), mstar);   /* perturbs g_nearbyP1/P2TotMs (documented) */
            } else {
                for (uint32_t r = 0; r < S.n; ++r) if (S.pc[r] != DEAD && S.member[r]) mstar.insert(S.lid[r]);
                if (truthMode == 0) {
                    for (uint32_t l : S.enteredStar) mstar.insert(l);
                    for (uint32_t l : S.leftStar)    mstar.erase(l);
                }
            }
            uint64_t mm = 0, rm = 0; uint32_t both = 0;
            for (uint32_t r = 0; r < S.n; ++r) {
                if (S.pc[r] == DEAD || !S.memNew[r]) continue;
                if (mstar.count(S.lid[r])) ++both; else ++mm;
                auto it = _objects.find(S.lid[r]);
                if (it == _objects.end()) { ++rm; }
                else if (!isReplaceAll && std::memcmp(&candidateRow(r), &it->second, sizeof(CSceneObject)) != 0) ++rm;
                /* expected export, fixed NOW while RowStore is still the previous commit */
                S.expStamp[r] = S.frameStamp;
                uint8_t ek;
                if (isReplaceAll) ek = K_REPLACED;
                else if (!S.member[r]) ek = K_ARRIVED;
                else {
                    const CSceneObject& cand = candidateRow(r);
                    if (S.inPhi(r) || nonXformBytesDiffer(S.rows[r], cand)) ek = K_FULL;
                    else if (xformBytesDiffer(S.rows[r], cand)) ek = K_XFORM;
                    else ek = K_NONE;
                }
                S.expectedKind[r] = ek;
            }
            mm += (uint64_t)mstar.size() - both;
            C[SCSNAP_MEMBER_MISMATCH] += mm;
            C[SCSNAP_ROW_MISMATCH] += rm;
            S.expectedRemoved.clear();
            if (!isReplaceAll && truthMode != 2) {
                S.expectedRemoved.insert(S.expectedRemoved.end(), S.leftEv.begin(), S.leftEv.end());
                for (uint32_t r = 0; r < S.n; ++r) if (S.pc[r] != DEAD && S.member[r] && !S.memNew[r]) S.expectedRemoved.push_back(S.lid[r]);
                std::sort(S.expectedRemoved.begin(), S.expectedRemoved.end());
                S.expectedRemoved.erase(std::unique(S.expectedRemoved.begin(), S.expectedRemoved.end()), S.expectedRemoved.end());
            }
            /* freeze Σ|M* lid-ascending for tier B */
            S.oracleLids.assign(mstar.begin(), mstar.end());
            std::sort(S.oracleLids.begin(), S.oracleLids.end());
            if (oracleRows && S.oracleLids.size() <= oracleCap) {
                for (size_t k = 0; k < S.oracleLids.size(); ++k) {
                    auto it = _objects.find(S.oracleLids[k]);
                    if (it != _objects.end()) oracleRows[k] = it->second;
                    else { std::memset(&oracleRows[k], 0, sizeof(CSceneObject)); oracleRows[k].localId = S.oracleLids[k]; }
                }
                meta->nOracle = (uint32_t)S.oracleLids.size(); meta->oracleFrame = 1;
            } else { meta->nOracle = 0; meta->oracleFrame = 2; }
        };
        /* ---- A-S half 2: post-commit, post-export, no lock. ---- */
        auto asHalf2 = [&](uint32_t nRowsOut, uint32_t nRemovedOut, bool isReplaceAll) {
            if (!S.asArmed) return;
            uint64_t cm = 0; uint32_t present = 0;
            for (size_t k = 0; k < S.oracleLids.size(); ++k) {
                const uint32_t r = S.find(S.oracleLids[k]);
                if (r == NONE || !S.member[r]) { ++cm; continue; }
                ++present;
                if (meta->oracleFrame == 1 && std::memcmp(&S.rows[r], &oracleRows[k], sizeof(CSceneObject)) != 0) ++cm;
            }
            cm += (uint64_t)S.nMembers - present;   /* committed members outside the truth set */
            C[SCSNAP_COMMITTED_MISMATCH] += cm;
            uint64_t em = 0; uint32_t nExp = 0;
            for (uint32_t r = 0; r < S.n; ++r)
                if (S.pc[r] != DEAD && S.expStamp[r] == S.frameStamp && S.expectedKind[r] != K_NONE) ++nExp;
            for (uint32_t k = 0; k < nRowsOut; ++k) {
                const uint32_t r = S.find(outRows[k].localId);
                const uint8_t ek = (r != NONE && S.expStamp[r] == S.frameStamp) ? S.expectedKind[r] : K_NONE;
                if (ek != outKinds[k]) ++em;
                /* FREE byte check: kinds/counts alone miss a corrupted payload.
                 * RowStore was independently checked against frozen store truth
                 * above; verify the bytes actually handed to the Haskell view. */
                if (r == NONE || !S.member[r]
                    || std::memcmp(&outRows[k], &S.rows[r], sizeof(CSceneObject)) != 0) ++em;
                if (k > 0 && outRows[k - 1].localId >= outRows[k].localId) ++em;   /* lid-ascending, unique */
            }
            if (nExp != nRowsOut) em += (nExp > nRowsOut) ? (nExp - nRowsOut) : (nRowsOut - nExp);
            if ((uint32_t)S.expectedRemoved.size() != nRemovedOut) ++em;
            else for (uint32_t k = 0; k < nRemovedOut; ++k) if (outRemoved[k] != S.expectedRemoved[k]) ++em;
            if ((meta->replaceAll != 0) != isReplaceAll) ++em;
            C[SCSNAP_EXPORT_MISMATCH] += em;
        };

        /* ═══ MODE 4 — replaceAll under ONE shared_lock (design §3.3.1). Caller holds
         * _mutex. Returns 0 on refusal (capacity ⇒ disable for this epoch). ═══ */
        auto replaceAllLocked = [&](uint64_t tagG, uint64_t tagT, uint64_t tagS, uint64_t tagE,
                                    uint64_t oc, uint64_t ox) -> uint8_t {
            C[SCSNAP_MODE4]++;
            S.resetMirror();
            const uint32_t nObj = (uint32_t)_objects.size();
            S.growRows(nObj);
            S.live = nObj;
            {   /* pre-size the hash once, then fill rows in iteration order (row == k) */
                uint32_t cap = 16; while (cap < (nObj + 8u) * 2u) cap <<= 1;
                S.hKey.assign(cap, NONE); S.hVal.assign(cap, NONE); S.hMask = cap - 1; S.hUsed = 0;
            }
            uint32_t k = 0;
            for (const auto& kv : _objects) {
                const CSceneObject& o = kv.second;
                S.lid[k] = kv.first; S.par[k] = o.parentId; S.pc[k] = o.pcode;
                S.px[k] = o.posX; S.py[k] = o.posY; S.pz[k] = o.posZ;
                S.sx[k] = o.scaleX; S.sy[k] = o.scaleY; S.sz[k] = o.scaleZ;
                S.member[k] = 0; S.memNew[k] = 0; S.rootFlag[k] = 0;
                S.candStamp[k] = 0; S.phiStamp[k] = 0; S.expStamp[k] = 0;
                uint32_t h = (kv.first * 2654435761u) & S.hMask;
                while (S.hKey[h] != NONE) h = (h + 1) & S.hMask;
                S.hKey[h] = kv.first; S.hVal[h] = k; ++S.hUsed;
                ++k;
            }
            S.n = nObj;
            for (uint32_t l : S.hudIn) { const uint32_t r = S.find(l); if (r != NONE) S.phiStamp[r] = S.frameStamp; }
            S.csrValid = false;
            closureSerial(tagS);
            uint32_t nNew = 0;
            for (uint32_t r = 0; r < S.n; ++r) if (S.memNew[r]) ++nNew;
            /* parity witness: mirror closure == store closure (must be 0) */
            {
                std::unordered_set<uint32_t> truth;
                computeNearbySetLocked(camX, camY, camZ, drawDist, clk::now(), truth);
                uint64_t mism = 0; uint32_t both = 0;
                for (uint32_t r = 0; r < S.n; ++r) if (S.memNew[r]) { if (truth.count(S.lid[r])) ++both; else ++mism; }
                mism += (uint64_t)truth.size() - both;
                C[SCSNAP_MODE4_CLOSURE_MISMATCH] += mism;
            }
            if (nNew > rowCap) {
                S.disabledEpoch = tagE;
                return refuse(SCSNAP_REFUSAL_MODE4CAP);
            }
            /* hydrate every member straight into the RowStore (COUNT already passed;
             * this call replaces the whole committed state) */
            k = 0;
            for (const auto& kv : _objects) { if (S.memNew[k]) S.rows[k] = kv.second; ++k; }
            /* COMMIT */
            std::memcpy(S.member.data(), S.memNew.data(), S.n);
            S.nMembers = nNew;
            S.ax = camX; S.ay = camY; S.az = camZ; S.add = drawDist;
            S.gen = tagG; S.tgen = tagT; S.sgen = tagS; S.epoch = tagE;
            S.cContent = oc; S.cXform = ox;
            S.hudFull = S.hudIn;
            S.valid = (tagG > 0);   /* empty membership retains the mirror + cursors */
            if (oracleRows) asHalf1(1, true);
            /* EXPORT lid-ascending, kind = replaced */
            S.emitKeys.clear();
            for (uint32_t r = 0; r < S.n; ++r) if (S.memNew[r]) S.emitKeys.push_back(((uint64_t)S.lid[r] << 32) | r);
            std::sort(S.emitKeys.begin(), S.emitKeys.end());
            for (size_t i = 0; i < S.emitKeys.size(); ++i) {
                const uint32_t r = (uint32_t)(S.emitKeys[i] & 0xFFFFFFFFu);
                outRows[i] = S.rows[r]; outKinds[i] = K_REPLACED;
            }
            meta->mode = MODE_4; meta->replaceAll = 1;
            meta->nRows = nNew; meta->nReplaced = nNew; meta->nRemoved = 0;
            C[SCSNAP_EMITTED_ROWS] += nNew;
            return 1;
        };

        /* ═══ MODE 5 — policy-only (design §3.3.2): no store read, no tag movement. ═══ */
        if (mode == MODE_5) {
            C[SCSNAP_MODE5]++;
            std::memcpy(S.memNew.data(), S.member.data(), S.n);
            S.emitKeys.clear(); S.emitRow.clear();
            for (uint32_t l : S.phiLids) {
                const uint32_t r = S.find(l);
                if (r != NONE && S.member[r]) { S.emitKeys.push_back(((uint64_t)l << 32) | r); }
            }
            std::sort(S.emitKeys.begin(), S.emitKeys.end());
            if (S.emitKeys.size() > rowCap) return refuse(SCSNAP_REFUSAL_CAP);
            if (oracleRows) {
                sclBump(SCENE_LOCK_SITE_NEARBY);
                std::shared_lock lock(_mutex);
                asHalf1(2, false);
            }
            S.hudFull = S.hudIn;   /* the ONLY committed field mode 5 writes */
            for (size_t i = 0; i < S.emitKeys.size(); ++i) {
                const uint32_t r = (uint32_t)(S.emitKeys[i] & 0xFFFFFFFFu);
                outRows[i] = S.rows[r]; outKinds[i] = K_FULL;
            }
            meta->mode = MODE_5; meta->nRows = (uint32_t)S.emitKeys.size(); meta->nFull = meta->nRows;
            C[SCSNAP_EMITTED_ROWS] += meta->nRows;
            fillTags();
            asHalf2(meta->nRows, 0, false);
            return 1;
        }

        /* ═══ MODE 4 (selected at P0) ═══ */
        if (mode == MODE_4) {
            sclBump(SCENE_LOCK_SITE_NEARBY);
            const auto tL = clk::now();
            std::shared_lock lock(_mutex);
            const uint64_t tagE = g_laneClearEpoch.load(std::memory_order_acquire);
            const uint8_t rc = replaceAllLocked(_generation.load(), _transformGen.load(), _structGen.load(), tagE,
                                                _contentPushed, _xformPushed);
            meta->lock1Us = usBetween(tL, clk::now());
            fillTags();
            if (rc) asHalf2(meta->nRows, 0, true);
            return rc;
        }

        /* ═══ MODES 1 / 3 / 2 / 2' — LOCK #1 (P1) ═══ */
        bool kappa = (mode == MODE_2 || mode == MODE_2P);
        uint64_t tag1g = 0, tag1t = 0, tag1s = 0, tag1e = 0, o1c = 0, o1x = 0;
        {
            sclBump(SCENE_LOCK_SITE_NEARBY);
            const auto tL1 = clk::now();
            std::shared_lock lock(_mutex);
            tag1e = g_laneClearEpoch.load(std::memory_order_acquire);
            tag1g = _generation.load(std::memory_order_acquire);
            tag1t = _transformGen.load(std::memory_order_acquire);
            tag1s = _structGen.load(std::memory_order_acquire);
            o1c = _contentPushed; o1x = _xformPushed;
            bool replaceNow = false;
            if (tag1e != S.epoch) { replaceNow = true; C[SCSNAP_EPOCH_REPLACEALL]++; }
            else if (!drainMergeLocked(S.cContent, S.cXform)) { replaceNow = true; C[SCSNAP_OVERFLOW_REPLACEALL]++; }
            if (replaceNow) {
                const uint8_t rc = replaceAllLocked(tag1g, tag1t, tag1s, tag1e, o1c, o1x);
                meta->lock1Us = usBetween(tL1, clk::now());
                fillTags();
                if (rc) asHalf2(meta->nRows, 0, true);
                return rc;
            }
            fold(S.touched, S.removed);
            foldIndependent(S.touchedStar, S.removedStar);
            /* left* BEFORE the patch frees rows (M_old is the member[] flag) */
            for (uint32_t l : S.removedStar) { const uint32_t r = S.find(l); if (r != NONE && S.member[r]) S.leftStar.push_back(l); }
            /* F5: 3 vs 2' from the folded UNIQUE set, inside lock #1 */
            if (mode == MODE_3 && S.touched.size() + S.removed.size() >= 200) { mode = MODE_2P; kappa = true; }
            /* mirror patch: removed first, then touched (a REMOVE→ADD re-add is TOUCHED only) */
            for (uint32_t l : S.removed) patchRemoved(l);
            for (uint32_t l : S.touched) patchTouched(l, true);
            if (!kappa) {
                /* non-κ arrival rule AT THIS INSTANT (legacy branch 1/3 Boolean) */
                std::memcpy(S.memNew.data(), S.member.data(), S.n);
                for (uint32_t l : S.touched) {
                    const uint32_t r = S.find(l);
                    if (r == NONE || S.member[r]) continue;
                    if (S.par[r] != 0 || rootInRange(S.px[r], S.py[r], S.pz[r], S.sx[r], S.sy[r], S.sz[r], camX, camY, camZ, drawDist)) {
                        S.memNew[r] = 1; S.enteredRows.push_back(r);
                        if (!hydrateRow(r)) { S.memNew[r] = 0; S.enteredRows.pop_back(); C[SCSNAP_ENTRANT_ABSENT]++; }
                    }
                }
                /* A-T: independent entered* from Σ; compare transitions */
                for (uint32_t l : S.touchedStar) {
                    auto it = _objects.find(l);
                    if (it == _objects.end()) continue;
                    const uint32_t r = S.find(l);
                    if (r != NONE && S.member[r]) continue;
                    const CSceneObject& o = it->second;
                    if (o.parentId != 0 || rootInRange(o.posX, o.posY, o.posZ, o.scaleX, o.scaleY, o.scaleZ, camX, camY, camZ, drawDist))
                        S.enteredStar.push_back(l);
                }
                {
                    std::vector<uint32_t> ent; ent.reserve(S.enteredRows.size());
                    for (uint32_t r : S.enteredRows) ent.push_back(S.lid[r]);
                    std::sort(ent.begin(), ent.end());
                    std::vector<uint32_t> lev(S.leftEv); std::sort(lev.begin(), lev.end());
                    std::sort(S.leftStar.begin(), S.leftStar.end());
                    C[SCSNAP_TRANSITION_MISMATCH] += symDiffCount(ent, S.enteredStar) + symDiffCount(lev, S.leftStar);
                }
                /* final lock for non-κ: tags := S1 */
                S.gen = tag1g; S.tgen = tag1t; S.sgen = tag1s; S.epoch = tag1e; S.cContent = o1c; S.cXform = o1x;
                if (oracleRows) asHalf1(0, false);
            }
            meta->lock1Us = usBetween(tL1, clk::now());
        }   /* ← lock #1 RELEASED. */

        /* ═══ κ: P2 / P3 / P4 with NO lock held, then the seam under lock #2 ═══ */
        if (kappa) {
            const auto tP2 = clk::now();
            if (!S.csrValid || S.csrGen != tag1s) { S.rebuildCsr(tag1s); C[SCSNAP_CSR_REBUILDS]++; }
            std::fill(S.memNew.begin(), S.memNew.begin() + S.n, (uint8_t)0);
            if (parFor(S.n, rootScan, "scsnap-p2")) meta->parallelMask |= 1u;
            compactRoots();
            const auto tP3 = clk::now();
            if (parFor(S.roots.size(), bfsRoots, "scsnap-p3")) meta->parallelMask |= 2u;
            const auto tP4 = clk::now();
            meta->p2Us = usBetween(tP2, tP3); meta->p3Us = usBetween(tP3, tP4);
            /* R3 oracle: serial shadow of P2/P3 on sampled frames (parallel(x) == serial(x)) */
            {
                const uint32_t every = scsnapParOracleEvery();
                if (every && (C[SCSNAP_CALLS] % every) == 0 && (meta->parallelMask & 3u)) {
                    C[SCSNAP_PAR_ORACLE_FRAMES]++;
                    S.shadowFlag.assign(S.rootFlag.begin(), S.rootFlag.begin() + S.n);
                    S.shadowMem.assign(S.memNew.begin(), S.memNew.begin() + S.n);
                    std::fill(S.memNew.begin(), S.memNew.begin() + S.n, (uint8_t)0);
                    rootScan(0, S.n); compactRoots(); bfsRoots(0, S.roots.size());
                    uint64_t d = 0;
                    for (uint32_t r = 0; r < S.n; ++r) d += (S.shadowFlag[r] != S.rootFlag[r]) + (S.shadowMem[r] != S.memNew[r]);
                    C[SCSNAP_PAR_MISMATCH] += d;
                }
            }
            /* P4 */
            S.enteredRows.clear(); S.leftDiff.clear();
            for (uint32_t r = 0; r < S.n; ++r) {
                if (S.pc[r] == DEAD) continue;
                if (S.memNew[r] && !S.member[r]) S.enteredRows.push_back(r);
                else if (!S.memNew[r] && S.member[r]) S.leftDiff.push_back(S.lid[r]);
            }
            if (g_seamHook) g_seamHook();   /* TEST ONLY: mutate the store inside the seam */

            /* ═══ LOCK #2 (P5): the seam protocol ═══ */
            {
                sclBump(SCENE_LOCK_SITE_NEARBY);
                const auto tL2 = clk::now();
                std::shared_lock lock(_mutex);
                const uint64_t tag2e = g_laneClearEpoch.load(std::memory_order_acquire);
                const uint64_t tag2g = _generation.load(std::memory_order_acquire);
                const uint64_t tag2t = _transformGen.load(std::memory_order_acquire);
                const uint64_t tag2s = _structGen.load(std::memory_order_acquire);
                const uint64_t o2c = _contentPushed, o2x = _xformPushed;
                uint8_t seamClass = SEAM_NONE;
                if (tag2e != S.epoch) seamClass = SEAM_EPOCH;
                else if (!drainMergeLocked(o1c, o1x)) seamClass = SEAM_OVERFLOW;
                if (seamClass == SEAM_EPOCH || seamClass == SEAM_OVERFLOW) {
                    C[SCSNAP_SEAM_REJECTS]++; C[seamClass == SEAM_EPOCH ? SCSNAP_REJ_EPOCH : SCSNAP_REJ_OVERFLOW]++;
                    const uint8_t rc = replaceAllLocked(tag2g, tag2t, tag2s, tag2e, o2c, o2x);
                    meta->lock2Us = usBetween(tL2, clk::now());
                    meta->seamClass = seamClass;
                    fillTags();
                    if (rc) asHalf2(meta->nRows, 0, true);
                    return rc;
                }
                fold(S.seamTouched, S.seamRemoved);
                if (!S.evLid.empty()) C[SCSNAP_SEAM_MUTATIONS]++;
                /* relevance test (§3.6) */
                if (!S.seamRemoved.empty()) seamClass = SEAM_EXISTENCE;
                for (size_t i = 0; seamClass == SEAM_NONE && i < S.seamTouched.size(); ++i) {
                    const uint32_t l = S.seamTouched[i];
                    auto it = _objects.find(l);
                    const uint32_t r = S.find(l);
                    if (it == _objects.end() || r == NONE) { seamClass = SEAM_EXISTENCE; break; }
                    const CSceneObject& o = it->second;
                    if (S.par[r] != o.parentId || S.pc[r] != o.pcode) { seamClass = SEAM_TOPOLOGY; break; }
                    if (o.parentId == 0 && (o.pcode == PCODE_PRIM || o.pcode == PCODE_AVATAR)) {
                        const bool oldP = rootInRange(S.px[r], S.py[r], S.pz[r], S.sx[r], S.sy[r], S.sz[r], camX, camY, camZ, drawDist);
                        const bool newP = rootInRange(o.posX, o.posY, o.posZ, o.scaleX, o.scaleY, o.scaleZ, camX, camY, camZ, drawDist);
                        if (oldP != newP) { seamClass = SEAM_FLIP; break; }
                    }
                }
                if (seamClass == SEAM_NONE) {
                    /* ACCEPT: closure(S2) == closure(S1') == memNew */
                    C[SCSNAP_SEAM_ACCEPTS]++;
                    for (uint32_t l : S.seamTouched) {
                        patchTouched(l, false);
                        const uint32_t r = S.find(l);
                        if (r != NONE && (S.member[r] || S.memNew[r])) hydrateRow(r);
                    }
                } else {
                    /* REJECT: fold W into the mirror, redo the closure serially at S2 */
                    C[SCSNAP_SEAM_REJECTS]++;
                    C[seamClass == SEAM_EXISTENCE ? SCSNAP_REJ_EXISTENCE
                      : seamClass == SEAM_TOPOLOGY ? SCSNAP_REJ_TOPOLOGY : SCSNAP_REJ_FLIP]++;
                    for (uint32_t l : S.seamRemoved) patchRemoved(l);
                    for (uint32_t l : S.seamTouched) patchTouched(l, false);
                    closureSerial(tag2s);
                    S.enteredRows.clear(); S.leftDiff.clear();
                    for (uint32_t r = 0; r < S.n; ++r) {
                        if (S.pc[r] == DEAD) continue;
                        if (S.memNew[r] && !S.member[r]) S.enteredRows.push_back(r);
                        else if (!S.memNew[r] && S.member[r]) S.leftDiff.push_back(S.lid[r]);
                    }
                    /* every candidate re-read at Σ2 */
                    for (uint32_t ci = 0; ci < S.scrUsed; ++ci) {
                        const uint32_t r = S.scrRow[ci];
                        if (S.pc[r] == DEAD || S.candStamp[r] != S.frameStamp || S.candIdx[r] != ci) continue;
                        hydrateRow(r);
                    }
                }
                /* entered hydrated at Σ2 (entrantAbsent must be 0) */
                for (size_t i = 0; i < S.enteredRows.size(); ) {
                    const uint32_t r = S.enteredRows[i];
                    const bool have = (S.candStamp[r] == S.frameStamp && S.scrFound[S.candIdx[r]]);
                    if (have || hydrateRow(r)) { ++i; continue; }
                    S.memNew[r] = 0; C[SCSNAP_ENTRANT_ABSENT]++;
                    S.enteredRows[i] = S.enteredRows.back(); S.enteredRows.pop_back();
                }
                /* A-T κ: every lid named by an event this frame, checked against the
                 * independent store chain-walk at S2 (design §5.2 lemma). */
                {
                    uint64_t km = 0, sd = 0;
                    auto checkOne = [&](uint32_t l, bool seam) {
                        const bool truth = snapMemberWalkLocked(l, camX, camY, camZ, drawDist);
                        const uint32_t r = S.find(l);
                        const bool ours = (r != NONE && S.memNew[r] != 0);
                        if (truth != ours) { ++km; if (seam && seamClass == SEAM_NONE) ++sd; }
                    };
                    for (uint32_t l : S.touched)      checkOne(l, false);
                    for (uint32_t l : S.seamTouched)  checkOne(l, true);
                    for (uint32_t l : S.seamRemoved)  checkOne(l, true);
                    C[SCSNAP_KAPPA_MEMBER_MISMATCH] += km;
                    C[SCSNAP_SEAM_ACCEPT_DISAGREEMENT] += sd;
                }
                /* final lock for κ: tags := S2 */
                S.gen = tag2g; S.tgen = tag2t; S.sgen = tag2s; S.epoch = tag2e; S.cContent = o2c; S.cXform = o2x;
                meta->seamClass = seamClass;
                if (oracleRows) asHalf1(1, false);
                meta->lock2Us = usBetween(tL2, clk::now());
            }   /* ← lock #2 RELEASED. */
        }

        /* ═══ P6: classify candidates (pool, FREE) ═══ */
        const auto tP6 = clk::now();
        S.emitRow.clear(); S.emitScr.clear();
        for (uint32_t ci = 0; ci < S.scrUsed; ++ci) {
            const uint32_t r = S.scrRow[ci];
            if (S.pc[r] == DEAD || !S.memNew[r]) continue;
            if (S.candStamp[r] != S.frameStamp || S.candIdx[r] != ci) continue;
            S.emitRow.push_back(r); S.emitScr.push_back(ci);
        }
        for (uint32_t l : S.phiLids) {
            const uint32_t r = S.find(l);
            if (r != NONE && S.pc[r] != DEAD && S.memNew[r] && S.candStamp[r] != S.frameStamp) { S.emitRow.push_back(r); S.emitScr.push_back(NONE); }
        }
        S.emitKind.assign(S.emitRow.size(), K_NONE);
        auto classify = [&](size_t b, size_t e) {
            for (size_t i = b; i < e; ++i) {
                const uint32_t r = S.emitRow[i], ci = S.emitScr[i];
                uint8_t k;
                if (!S.member[r])            k = (ci != NONE && S.scrFound[ci]) ? K_ARRIVED : K_NONE;
                else if (ci == NONE)         k = K_FULL;                 /* φ-only member */
                else if (!S.scrFound[ci])    k = K_NONE;
                else if (S.inPhi(r) || nonXformBytesDiffer(S.rows[r], S.scr[ci])) k = K_FULL;
                else if (xformBytesDiffer(S.rows[r], S.scr[ci]))                   k = K_XFORM;
                else                         k = K_NONE;
                S.emitKind[i] = k;
            }
        };
        if (parFor(S.emitRow.size(), classify, "scsnap-p6")) {
            meta->parallelMask |= 4u;
            const uint32_t every = scsnapParOracleEvery();
            if (every && (C[SCSNAP_CALLS] % every) == 0) {
                S.shadowKind = S.emitKind;
                classify(0, S.emitRow.size());
                uint64_t d = 0;
                for (size_t i = 0; i < S.emitKind.size(); ++i) d += (S.shadowKind[i] != S.emitKind[i]);
                C[SCSNAP_PAR_MISMATCH] += d;
                if (!(meta->parallelMask & 3u)) C[SCSNAP_PAR_ORACLE_FRAMES]++;
            }
        }
        meta->p6Us = usBetween(tP6, clk::now());

        /* ═══ P7: COUNT → COMMIT → EXPORT ═══ */
        S.emitKeys.clear();
        for (size_t i = 0; i < S.emitRow.size(); ++i)
            if (S.emitKind[i] != K_NONE) S.emitKeys.push_back(((uint64_t)S.lid[S.emitRow[i]] << 32) | (uint32_t)i);
        std::sort(S.emitKeys.begin(), S.emitKeys.end());
        finalizeLeft();
        if (S.emitKeys.size() > rowCap || S.leftAll.size() > removeCap) return refuse(SCSNAP_REFUSAL_CAP);
        /* COMMIT */
        for (uint64_t key : S.emitKeys) {
            const uint32_t i = (uint32_t)(key & 0xFFFFFFFFu);
            const uint32_t ci = S.emitScr[i];
            if (ci != NONE) S.rows[S.emitRow[i]] = S.scr[ci];
        }
        std::memcpy(S.member.data(), S.memNew.data(), S.n);
        {
            uint32_t nm = 0;
            for (uint32_t r = 0; r < S.n; ++r) if (S.pc[r] != DEAD && S.member[r]) ++nm;
            S.nMembers = nm;
        }
        if (kappa) { S.ax = camX; S.ay = camY; S.az = camZ; S.add = drawDist; }
        S.hudFull = S.hudIn;
        S.valid = (S.gen > 0);   /* a camera move out of range does not discard the base */
        /* EXPORT lid-ascending */
        uint32_t nA = 0, nF = 0, nX = 0;
        for (size_t k = 0; k < S.emitKeys.size(); ++k) {
            const uint32_t i = (uint32_t)(S.emitKeys[k] & 0xFFFFFFFFu);
            const uint8_t kind = S.emitKind[i];
            outRows[k] = S.rows[S.emitRow[i]]; outKinds[k] = kind;
            if (kind == K_ARRIVED) ++nA; else if (kind == K_FULL) ++nF; else ++nX;
        }
        for (size_t k = 0; k < S.leftAll.size(); ++k) outRemoved[k] = S.leftAll[k];
        meta->mode = mode;
        meta->nRows = (uint32_t)S.emitKeys.size(); meta->nArrived = nA; meta->nFull = nF; meta->nXform = nX;
        meta->nRemoved = (uint32_t)S.leftAll.size();
        C[mode == MODE_1 ? SCSNAP_MODE1 : mode == MODE_2 ? SCSNAP_MODE2 : mode == MODE_3 ? SCSNAP_MODE3 : SCSNAP_MODE2P]++;
        C[SCSNAP_EMITTED_ROWS] += meta->nRows; C[SCSNAP_REMOVED_ROWS] += meta->nRemoved;
        if (emptyBase && kappa) ++C[SCSNAP_EMPTY_BASE_DELTAS];
        /* PIN_SEQ(delta-order), diagnostic only: perturb the REAL exported delta
         * after COMMIT, before A-S half 2 and the caller's tier-B application.
         * Truth/RowStore stay intact. Only arm where a changed byte is guaranteed;
         * a leg with no injected row is inadmissible, never a passing negctl. */
        if (kappa && meta->oracleFrame == 1) {
            static const bool negctl = []() {
                const char* e = og_getenv("OPENGIRL_SCSNAP_NEGCTL");
                return e && e[0] == '1';
            }();
            if (negctl) {
                uint32_t k = 0;
                while (k < meta->nRows && !std::isfinite(outRows[k].posX)) ++k;
                if (k < meta->nRows) {
                    /* A low mantissa bit of a finite Float also changes tier B's
                     * value comparison (different NaN payloads would not). */
                    reinterpret_cast<uint8_t*>(&outRows[k])[offsetof(CSceneObject, posX)] ^= 1u;
                    ++C[SCSNAP_NEGCTL_INJECTED];
                    std::printf("[SCSNAP-NEGCTL] injected=%llu mode=%u lid=%u\n",
                                (unsigned long long)C[SCSNAP_NEGCTL_INJECTED], mode, outRows[k].localId);
                } else {
                    ++C[SCSNAP_NEGCTL_NO_CANDIDATE];
                    std::printf("[SCSNAP-NEGCTL] noCandidate mode=%u (not armed)\n", mode);
                }
                std::fflush(stdout);
            }
        }
        fillTags();
        asHalf2(meta->nRows, meta->nRemoved, false);
        return 1;
    }

    /* Find localId by fullId UUID. Returns 0 if not found.
     * LocalId 0 is never valid (it would be a root without parent).
     *
     * BUG-A3-002: split into a lock-free *Unsafe variant (for internal
     * callers that already hold _mutex via unique_lock) and a public
     * wrapper that acquires shared_lock. Prior single-method form was
     * called both from the FFI export `scene_find_by_uuid` (no lock) and
     * from internal write methods (unique_lock already held), so adding
     * a shared_lock to the original would have deadlocked the internal
     * path. The split makes both paths safe. */
    uint32_t findByUuid(const uint8_t uuid[16]) const {
        std::shared_lock lock(_mutex);
        return findByUuidUnsafe(uuid);
    }

    /* Lock-free body. Caller MUST hold _mutex (shared or unique). */
    uint32_t findByUuidUnsafe(const uint8_t uuid[16]) const {
        auto it = _uuidIndex.find(hashUuid(uuid));
        if (it != _uuidIndex.end()) {
            /* Verify the UUID actually matches (hash collision check) */
            auto objIt = _objects.find(it->second);
            if (objIt != _objects.end() &&
                std::memcmp(objIt->second.fullId, uuid, 16) == 0) {
                return it->second;
            }
            /* 2026-09-13 (second-visit stall, owner-account soak, dump 124155): a slot whose
             * lid is no longer in _objects is a STALE entry, not a collision (the single-slot
             * index is overwritten on insert but a same-UUID/new-LID replacement, orphan
             * evict or shelter relocation can leave it pointing at a retired lid). It used to
             * fall into the O(N) collision scan below on EVERY lookup of that uuid -- and the
             * per-insert drainPendingCacheLocked / restore paths look such uuids up thousands
             * of times per arrival, so the UDP thread held the scene lock for seconds and
             * hs-render starved on lock_shared. Treat it as a miss: fall through to the O(1)
             * shelter lookup. (Erasing here would need a mutable index; the next insert of
             * that uuid overwrites the slot anyway.) */
            if (objIt == _objects.end()) {
                const auto si = _shelterByUuid.find(uuidKey(uuid));
                return si == _shelterByUuid.end() ? 0 : si->second;
            }
            /* Hash HIT but fullId mismatch == a genuine hash COLLISION. ONLY here is the
             * O(N) scan justified (prefer wire identity over continuity). A clean hash
             * MISS must NOT scan: the attachment-restore path (restoreCachedAttachmentLocked
             * / drainPendingCacheLocked, 2026-09-12 forearm work) calls this on
             * not-yet-indexed UUIDs, and an O(N) scan per miss is O(N^2) at a crowded venue
             * -- the 2026-09-13 render-thread SPIN/freeze (HANGWD: one core pegged in this
             * loop, frame never completes). A clean miss falls through to the O(1) shelter
             * lookup below, per the line ~719 "consult the hash index only" guidance. */
            for (const auto& [lid, obj] : _objects) {
                if (!_sheltered.count(lid) && std::memcmp(obj.fullId, uuid, 16) == 0) {
                    return lid;
                }
            }
        }
        const auto si = _shelterByUuid.find(uuidKey(uuid));
        return si == _shelterByUuid.end() ? 0 : si->second;
    }

private:
    using Clock = std::chrono::steady_clock;

    void forgetShelterLocked(const CSceneObject& row) {
        if (!_sheltered.erase(row.localId)) return;
        const auto it = _shelterByUuid.find(uuidKey(row.fullId));
        if (it != _shelterByUuid.end() && it->second == row.localId)
            _shelterByUuid.erase(it);
    }

    // PIN_SEQ(scene publication): all continuity copies, regardless of their
    // producer, use one UUID/provenance registry and the existing render-ready
    // handoff. No palette or GPU operation is performed under the scene lock.
    void publishShelterLocked(const CSceneObject& copy, uint64_t gen) {
        _objects[copy.localId] = copy;
        indexAddObject(copy);
        childIndexAdd(copy.parentId, copy.localId);
        _sheltered.insert(copy.localId);
        _shelterByUuid[uuidKey(copy.fullId)] = copy.localId;
        pushChange(CHANGE_ADD, copy.localId, gen);
    }

    bool relocateShelterLocked(uint32_t lid, uint64_t gen) {
        if (!_sheltered.count(lid)) return false;
        auto old = _objects.find(lid);
        if (old == _objects.end()) return false;
        const uint32_t freeLid = allocateSyntheticLidLocked();
        if (!freeLid) return false;
        CSceneObject copy = old->second;
        copy.localId = freeLid;
        reparentChildrenLocked(lid, freeLid, gen);
        indexDelObject(old->second);
        childIndexRemove(old->second.parentId, lid);
        _objects.erase(old);
        _sheltered.erase(lid);
        pushChange(CHANGE_REMOVE, lid, gen);
        publishShelterLocked(copy, gen);
        return true;
    }

    void drainPendingCacheLocked(const uint8_t arrived[16]) {
        // Only resolve parents named by this publication. Scanning the whole
        // scene for every missing parent on every world arrival is quadratic.
        /* W1: the per-publication match set -- pending rows whose PARENT is the published key, plus the published key's
         * own pending row once its parent resolves -- comes from _pendingByParent + one find, not from a walk of the whole
         * map (whose ~10k nodes each carry a 2633 B CSceneObject). Same matches, same restore + publish cascade. */
        if (_pendingCache.empty()) return;
        std::vector<std::string> published{uuidKey(arrived)};
        if (!insWEnabled()) {
            /* OPENGIRL_INSERT_W=0: the pre-W walk of the whole map per published key (index kept in step). */
            for (size_t i = 0; i < published.size() && !_pendingCache.empty(); ++i) {
                for (auto it = _pendingCache.begin(); it != _pendingCache.end();) {
                    const auto& pending = it->second;
                    const auto* parent = reinterpret_cast<const uint8_t*>(pending.parent.data());
                    if (pending.parent == published[i] ||
                        (it->first == published[i] && findByUuidUnsafe(parent))) {
                        restoreCachedAttachmentLocked(pending.object, parent);
                        published.push_back(it->first);
                        pendingIndexDelLocked(it->second.parent, it->first);
                        it = _pendingCache.erase(it);
                    } else ++it;
                }
            }
            return;
        }
        for (size_t i = 0; i < published.size() && !_pendingCache.empty(); ++i) {
            const std::string key = published[i];   /* copy: published grows below */
            std::vector<std::string> matches;
            const auto pi = _pendingByParent.find(key);
            if (pi != _pendingByParent.end()) matches.assign(pi->second.begin(), pi->second.end());
            const auto self = _pendingCache.find(key);
            if (self != _pendingCache.end() && self->second.parent != key &&
                findByUuidUnsafe(reinterpret_cast<const uint8_t*>(self->second.parent.data())))
                matches.push_back(key);
            for (const std::string& m : matches) {
                const auto it = _pendingCache.find(m);
                if (it == _pendingCache.end()) continue;
                const PendingCache pending = it->second;   /* copy: the restore may re-pend this key */
                restoreCachedAttachmentLocked(pending.object, reinterpret_cast<const uint8_t*>(pending.parent.data()));
                published.push_back(m);
                pendingEraseLocked(m);
            }
        }
    }

    /* W1 map + parent-index maintenance: every _pendingCache write goes through these two (clear() clears both). */
    void pendingPutLocked(const std::string& key, const CSceneObject& obj, const std::string& parentKey) {
        const auto it = _pendingCache.find(key);
        if (it != _pendingCache.end() && it->second.parent != parentKey) pendingIndexDelLocked(it->second.parent, key);
        _pendingCache[key] = {obj, parentKey};
        _pendingByParent[parentKey].insert(key);
    }
    void pendingEraseLocked(const std::string& key) {
        const auto it = _pendingCache.find(key);
        if (it == _pendingCache.end()) return;
        pendingIndexDelLocked(it->second.parent, key);
        _pendingCache.erase(it);
    }
    void pendingIndexDelLocked(const std::string& parentKey, const std::string& key) {
        const auto pi = _pendingByParent.find(parentKey);
        if (pi == _pendingByParent.end()) return;
        pi->second.erase(key);
        if (pi->second.empty()) _pendingByParent.erase(pi);
    }

    bool hasAuthoritativeAncestryLocked(uint32_t lid) const {
        for (uint32_t depth = 0; depth < 64 && lid; ++depth) {
            const auto it = _objects.find(lid);
            if (it == _objects.end() || _sheltered.count(lid)) return false;
            if (it->second.pcode == PCODE_AVATAR) return true;
            lid = it->second.parentId;
        }
        return false;
    }

    void admitHudReplacementLocked(uint32_t lid) {
        const auto real = _objects.find(lid);
        if (real == _objects.end() || !hasAuthoritativeAncestryLocked(lid)) return;
        const auto si = _shelterByUuid.find(uuidKey(real->second.fullId));
        if (si != _shelterByUuid.end() &&
            (isHudPartLocked(lid) || isHudPartLocked(si->second)))
            admitPartReplacementLocked(lid);
    }

    bool isHudPartLocked(uint32_t lid) const {
        for (uint32_t depth = 0; depth < 64 && lid != 0; ++depth) {
            const auto it = _objects.find(lid);
            if (it == _objects.end() || it->second.pcode == PCODE_AVATAR)
                return false;
            const uint8_t state = it->second.state;
            const uint8_t attachment = (state >> 4) | (state << 4);
            if (attachment >= 31 && attachment <= 38) return true;
            lid = it->second.parentId;
        }
        return false;
    }

    /* Mission 44a provenance.  Shelter local IDs are deliberately absent from
     * _uuidIndex: an authoritative destination row with the same UUID must
     * coexist until its retained draw is material-ready. */
    std::vector<CSceneObject> _stableShelter;
    /* Post-classifier outfit provenance. The durable map is keyed by object
     * UUID and stores the mesh UUID seen when the classifier proved the row a
     * mesh head. The stable set is the intersection captured by refresh(). */
    std::unordered_map<std::string, std::string> _knownMeshHeadParts;
    std::unordered_set<std::string> _stableMeshHeadParts;
    uint8_t _stableOwnerUuid[16] = {};
    uint32_t _stableRootLid = 0;
    uint32_t _stableExpectedParts = 0;
    bool _shelterArmed = false;
    bool _arrivalPending = false;
    std::unordered_set<uint32_t> _sheltered;
    std::unordered_map<std::string, uint32_t> _shelterByUuid;
    struct PendingCache { CSceneObject object; std::string parent; };
    std::unordered_map<std::string, PendingCache> _pendingCache;
    /* W1: parent UUID key -> pending child keys; exactly mirrors _pendingCache (pendingPutLocked / pendingEraseLocked /
     * clear). Empty sets are erased, so count(parent) == "some pending row names this parent". */
    std::unordered_map<std::string, std::unordered_set<std::string>> _pendingByParent;
    bool _insModeLogged = false;
    std::unordered_set<std::string> _completedCacheParts;
    uint64_t _cacheEpoch = 0;
    std::unordered_set<std::string> _expectedParts;
    std::unordered_set<std::string> _admittedParts;
    uint32_t _nextSyntheticLid = 0xFFE00000u;
    uint32_t _arrivalSerial = 0;
    uint32_t _arrivalRootLid = 0;
    uint32_t _arrivalBeardState = 0;
    bool _arrivalActive = false;
    bool _arrivalLogged = false;
    std::atomic<bool> _handoffOpenFast{false};
    std::atomic<bool> _censusOpenFast{false};
    Clock::time_point _arrivalStart{};
    bool _partialOpen = false;
    Clock::time_point _partialStart{};
    uint64_t _partialAccumMs = 0;

    static std::string uuidKey(const uint8_t uuid[16]) {
        return std::string(reinterpret_cast<const char*>(uuid), 16);
    }

    static bool partShelterEnabled() {
        static const bool enabled = []() {
            const char* e = og_getenv("OPENGIRL_PART_SHELTER");
            return !(e && (std::strcmp(e, "0") == 0
                        || std::strcmp(e, "false") == 0));
        }();
        return enabled;
    }

    uint32_t resolveAvatarRootLocked(const uint8_t uuid[16],
                                     uint32_t expectedLid) const {
        if (expectedLid != 0) {
            auto it = _objects.find(expectedLid);
            if (it != _objects.end() && it->second.pcode == PCODE_AVATAR
                && std::memcmp(it->second.fullId, uuid, 16) == 0)
                return expectedLid;
        }
        const uint32_t byUuid = findByUuidUnsafe(uuid);
        auto it = _objects.find(byUuid);
        if (it != _objects.end() && it->second.pcode == PCODE_AVATAR
            && std::memcmp(it->second.fullId, uuid, 16) == 0) return byUuid;
        /* 2026-09-13 (self shelter never armed, owner-account soak): shelterSelf resolves the
         * SELF root by UUID with expectedLid=0. Until 0cc01dbf, findByUuidUnsafe's O(N) scan on
         * a hash miss was the silent safety net that found the avatar row when the single-slot
         * _uuidIndex had lost it; the freeze fix removed that scan (correctly), and every TP
         * then logged "[PART-SHELTER] refreshed=0 armed expected=0" -- the whole M44a
         * continuity path was dead, so at a crowded destination nothing held the owner's
         * attachments (6/10 roots, floating shirt). Avatar rows are few (<= ~100), so scanning
         * ONLY avatar rows by fullId is O(#avatars), not O(N), and restores the resolution
         * without the quadratic trap. Also logged once per miss so the index defect stays
         * visible. */
        for (const auto& kv : _objects) {
            if (kv.second.pcode == PCODE_AVATAR
                && std::memcmp(kv.second.fullId, uuid, 16) == 0) {
                std::printf("[PART-SHELTER] root uuid resolved by avatar scan (index miss): lid=%u expectedLid=%u byUuid=%u\n",
                            kv.first, expectedLid, byUuid);
                std::fflush(stdout);
                return kv.first;
            }
        }
        return 0;
    }

    void collectClosureLocked(uint32_t root, bool authOnly,
                              std::vector<CSceneObject>& rows,
                              uint32_t& direct, uint32_t& flags) const {
        rows.clear(); direct = 0; flags = 0;
        std::unordered_set<uint32_t> seen;
        std::vector<uint32_t> queue;
        queue.push_back(root);
        seen.insert(root);
        for (size_t qi = 0; qi < queue.size(); ++qi) {
            const uint32_t lid = queue[qi];
            auto oi = _objects.find(lid);
            if (oi == _objects.end()) { flags |= 2u; continue; }
            if (!authOnly || _sheltered.count(lid) == 0)
                rows.push_back(oi->second);
            auto ci = _childIndex.find(lid);
            if (ci == _childIndex.end()) continue;
            for (uint32_t child : ci->second) {
                auto ch = _objects.find(child);
                if (ch == _objects.end() || ch->second.parentId != lid) {
                    flags |= 2u;
                    continue;
                }
                if (!seen.insert(child).second) { flags |= 1u; continue; }
                queue.push_back(child);
                if (lid == root && (!authOnly || _sheltered.count(child) == 0))
                    ++direct;
            }
        }
        std::sort(rows.begin(), rows.end(), [](const CSceneObject& a,
                                               const CSceneObject& b) {
            return a.localId < b.localId;
        });
    }

    uint32_t allocateSyntheticLidLocked() {
        for (uint64_t probes = 0; probes < 0x10000000ull; ++probes) {
            const uint32_t candidate = _nextSyntheticLid--;
            if (_nextSyntheticLid < 0xF0000000u) _nextSyntheticLid = 0xFFE00000u;
            if (candidate != 0 && _objects.count(candidate) == 0) return candidate;
        }
        return 0;
    }

    uint32_t maybeInjectShelterLocked(const CSceneObject& body,
                                      uint64_t publicationGen) {
        if (!_arrivalPending || body.pcode != PCODE_AVATAR
            || std::memcmp(body.fullId, _stableOwnerUuid, 16) != 0) return 0;

        _arrivalPending = false;
        _arrivalActive = true;
        _arrivalLogged = false;
        _arrivalRootLid = body.localId;
        _arrivalBeardState = 0;
        _arrivalStart = Clock::now();
        _handoffOpenFast.store(true, std::memory_order_release);
        _censusOpenFast.store(true, std::memory_order_release);
        ++_arrivalSerial;
        _expectedParts.clear();
        _admittedParts.clear();
        // Other cached avatars can precede SELF; their continuity registry
        // belongs to the scene epoch, not to this one avatar's census.
        _partialAccumMs = 0;
        _partialOpen = false;

        for (const CSceneObject& row : _stableShelter)
            if (row.pcode != PCODE_AVATAR)
                _expectedParts.insert(uuidKey(row.fullId));

        uint32_t injected = 0;
        if (partShelterEnabled()) {
            std::unordered_map<uint32_t, uint32_t> remap;
            remap.reserve(_stableShelter.size());
            remap[_stableRootLid] = body.localId;
            for (const CSceneObject& row : _stableShelter) {
                if (row.localId == _stableRootLid || row.pcode == PCODE_AVATAR) continue;
                const uint32_t syn = allocateSyntheticLidLocked();
                if (syn != 0) remap[row.localId] = syn;
            }
            for (const CSceneObject& row : _stableShelter) {
                auto ri = remap.find(row.localId);
                if (ri == remap.end() || row.localId == _stableRootLid) continue;
                CSceneObject copy = row;
                copy.localId = ri->second;
                auto pi = remap.find(row.parentId);
                copy.parentId = pi == remap.end() ? body.localId : pi->second;
                publishShelterLocked(copy, publicationGen);
                ++injected;
            }
        }
        /* M44d: shelter publication is itself the admission decision for the
         * arrival's system head-detail class. Record that gate immediately,
         * including the ordering window before a destination beard/brow row
         * or replacement head has entered the renderer input set. */
        for (const std::string& key : _stableMeshHeadParts) {
            auto si = _shelterByUuid.find(key);
            if (si != _shelterByUuid.end() && _sheltered.count(si->second)) {
                _arrivalBeardState = 1;
                break;
            }
        }
        const uint32_t covered = static_cast<uint32_t>(_admittedParts.size()
                                + shelteredExpectedCountLocked());
        if (covered < _expectedParts.size()) {
            _partialOpen = true;
            _partialStart = _arrivalStart;
        }
        if (_expectedParts.empty())
            _handoffOpenFast.store(false, std::memory_order_release);
        return injected;
    }

    uint32_t shelteredExpectedCountLocked() const {
        uint32_t n = 0;
        for (const auto& kv : _shelterByUuid)
            if (_expectedParts.count(kv.first) != 0
                && _admittedParts.count(kv.first) == 0) ++n;
        return n;
    }

    void closePartialWindowIfCoveredLocked() {
        if (!_partialOpen) return;
        const size_t covered = _admittedParts.size() + shelteredExpectedCountLocked();
        if (covered < _expectedParts.size()) return;
        const auto now = Clock::now();
        _partialAccumMs += static_cast<uint64_t>(
            std::chrono::duration_cast<std::chrono::milliseconds>(
                now - _partialStart).count());
        _partialOpen = false;
    }

    void fillCensusLocked(CPartAdmissionCensus& out,
                          Clock::time_point now) const {
        out.arrival = _arrivalSerial;
        out.rootLid = _arrivalRootLid;
        out.expectedParts = static_cast<uint32_t>(_expectedParts.size());
        out.admittedParts = static_cast<uint32_t>(_admittedParts.size());
        out.shelteredParts = shelteredExpectedCountLocked();
        out.coveredParts = out.admittedParts + out.shelteredParts;
        uint64_t partialMs = _partialAccumMs;
        if (_partialOpen)
            partialMs += static_cast<uint64_t>(
                std::chrono::duration_cast<std::chrono::milliseconds>(
                    now - _partialStart).count());
        out.partialWindowMs = static_cast<uint32_t>(
            std::min<uint64_t>(partialMs, 0xFFFFFFFFull));
        out.beardState = _arrivalBeardState;
        out.enabled = partShelterEnabled() ? 1u : 0u;
        out.active = _arrivalActive ? 1u : 0u;
    }

    /* [SEATKEEP] removeBatch's seated-avatar keep (see removeBatch). Default ON. */
    struct SeatKeep {
        scene_transform::V3 pos;
        scene_transform::Q rot;
    };

    static bool seatKeepEnabled() {
        static const bool v = []() {
            const char* e = og_getenv("OPENGIRL_SEAT_KEEP");
            return !(e && std::strcmp(e, "0") == 0);
        }();
        return v;
    }

    /* World transform of a live row through its parent chain: the plain prim compose that
     * draw_builder's resolveWorldTransform applies to a non-attachment child. False when an
     * ancestor is missing, the chain is longer than 32, or it passes through an avatar (an
     * attachment is not a plain compose): nothing is captured under that lid, and its seated
     * avatars are erased as before (noteSeatNotKept counts and prints them). */
    bool rowWorldLocked(uint32_t lid, scene_transform::V3& pos, scene_transform::Q& rot) const {
        const CSceneObject* chain[32];
        int n = 0;
        uint32_t cur = lid;
        for (;;) {
            auto o = _objects.find(cur);
            if (o == _objects.end() || o->second.pcode == PCODE_AVATAR || n == 32) return false;
            chain[n++] = &o->second;
            if (o->second.parentId == 0) break;
            cur = o->second.parentId;
        }
        const CSceneObject* r = chain[n - 1];
        pos = {r->posX, r->posY, r->posZ};
        rot = {r->rotX, r->rotY, r->rotZ, r->rotW};
        for (int i = n - 2; i >= 0; --i) {
            const CSceneObject* c = chain[i];
            scene_transform::V3 p;
            scene_transform::Q q;
            scene_transform::childWorldTransform(rot, pos, {c->posX, c->posY, c->posZ},
                                                 {c->rotX, c->rotY, c->rotZ, c->rotW}, p, q);
            pos = p;
            rot = q;
        }
        return true;
    }

    /* Before removeBatch erases anything: from each lid its direct loop would kill, walk the
     * subtree through _childIndex composing world transforms top-down, and record every avatar
     * child whose own lid this batch does NOT kill. Avatars are not descended into (their
     * children are attachments). Cost: the killed subtrees only; a childless lid is one find. */
    void captureSeatedWorldsLocked(const uint32_t* ids, uint32_t count,
                                   std::unordered_map<uint32_t, SeatKeep>& out) const {
        struct Node {
            uint32_t lid;
            scene_transform::V3 pos;
            scene_transform::Q rot;
        };
        std::vector<Node> work;
        for (uint32_t i = 0; i < count; i++) {
            const uint32_t top = ids[i];
            if (_sheltered.count(top) || _childIndex.find(top) == _childIndex.end()) continue;
            Node n{top, {}, {}};
            if (!rowWorldLocked(top, n.pos, n.rot)) continue;
            work.clear();
            work.push_back(n);
            for (size_t w = 0; w < work.size() && work.size() < 65536; ++w) {
                const Node cur = work[w];   /* work grows below; keep no reference */
                auto ci = _childIndex.find(cur.lid);
                if (ci == _childIndex.end()) continue;
                for (uint32_t clid : ci->second) {
                    auto c = _objects.find(clid);
                    if (c == _objects.end() || c->second.parentId != cur.lid) continue;
                    const CSceneObject& co = c->second;
                    Node cn{clid, {}, {}};
                    scene_transform::childWorldTransform(cur.rot, cur.pos,
                        {co.posX, co.posY, co.posZ}, {co.rotX, co.rotY, co.rotZ, co.rotW},
                        cn.pos, cn.rot);
                    if (co.pcode != PCODE_AVATAR) {
                        work.push_back(cn);
                        continue;
                    }
                    /* Own kill = in this batch and not sheltered (the direct loop's own test). */
                    bool ownKill = false;
                    if (!_sheltered.count(clid))
                        for (uint32_t k = 0; k < count && !ownKill; k++) ownKill = ids[k] == clid;
                    if (!ownKill) out.emplace(clid, SeatKeep{cn.pos, cn.rot});
                }
            }
        }
    }

    /* Reparent a seated avatar to 0 at its captured world transform. Same row: lid, UUID index
     * and its attachments' parentId untouched; child index moved like a replace's reparent; one
     * content ADD at the batch's publication gen (removeBatch's own bump covers _generation,
     * _transformGen and _structGen, so the churn-source sum stays exact). */
    void keepSeatedAvatarLocked(uint32_t lid, CSceneObject& av, const SeatKeep& k) {
        const uint32_t seat = av.parentId;
        childIndexRemove(seat, lid);
        av.parentId = 0;
        av.posX = k.pos.x; av.posY = k.pos.y; av.posZ = k.pos.z;
        av.rotX = k.rot.x; av.rotY = k.rot.y; av.rotZ = k.rot.z; av.rotW = k.rot.w;
        pushChange(CHANGE_ADD, lid, _generation.load() + 1);
        if (watchLid() != 0u && lid == watchLid()) {
            std::printf("[SceneWatch] KEEP via removeBatch() seated avatar lid=%u seat=%u\n", lid, seat);
            std::fflush(stdout);
        }
        static uint64_t s_kept = 0;
        ++s_kept;
        if (s_kept <= 32u || (s_kept % 1000u) == 0u) {
            std::printf("[SceneKill] seated avatar kept lid=%u seat=%u n=%llu\n",
                        lid, seat, (unsigned long long)s_kept);
            std::fflush(stdout);
        }
        skNoteKeptLocked(lid, seat);
    }

    /* [SEATKEEP-CNT] kept-lid ledger (Envy READ AEA6BE2C, land condition (2)). Every avatar row
     * keepSeatedAvatarLocked keeps stays listed until it is RESOLVED: its own update (full with the
     * same UUID, or terse), its own kill (remove / removeBatch naming its lid), or a same-UUID
     * arrival under a new lid (insert's orphan-evict). A full update carrying a DIFFERENT UUID on
     * that lid is lidReuse, a row erased by any other path is goneOther, a scene clear is
     * clearDropped: none of those three counts as resolved. All state under _mutex. A row prints
     * on each of the first 64 ledger events, every 256th after, when the last unresolved lid
     * leaves the list, at least 30 s apart while any stays unresolved (driven by store writes, so
     * a store with no writes prints no beat), and at every clear (TP / logout), zero or not.
     * Cost when nothing is kept: one empty() per full insert / terse / kill. */
    enum SkClass : uint32_t { SK_KEPT = 0, SK_FULL, SK_TERSE, SK_KILL, SK_REPLACE, SK_REUSE,
                              SK_GONE, SK_CLEAR, SK_N };
    struct SkLive {
        uint32_t seat;
        uint64_t keptMs;
    };
    std::unordered_map<uint32_t, SkLive> _skLive;
    uint64_t _skCnt[SK_N] = {};
    uint64_t _skEvents = 0;
    uint64_t _skLastRowMs = 0;
    bool _skArmLogged = false;

    static uint64_t skNowMs() {
        return (uint64_t)std::chrono::duration_cast<std::chrono::milliseconds>(
            std::chrono::steady_clock::now().time_since_epoch()).count();
    }

    /* One row: totals + the first 16 unresolved lids as lid:seat:ageSeconds. A kept lid whose row
     * is gone by a path outside the ledger moves to goneOther first, so it is never listed. */
    void skRowLocked(const char* why) {
        const uint64_t now = skNowMs();
        for (auto it = _skLive.begin(); it != _skLive.end(); ) {
            if (_objects.find(it->first) == _objects.end()) {
                ++_skCnt[SK_GONE];
                it = _skLive.erase(it);
            } else {
                ++it;
            }
        }
        char list[16 * 48 + 1];
        size_t at = 0;
        size_t shown = 0;
        list[0] = '\0';
        for (const auto& e : _skLive) {
            if (shown == 16u) break;
            const int w = std::snprintf(list + at, sizeof(list) - at, "%s%u:%u:%llu", shown ? "," : "",
                                        e.first, e.second.seat,
                                        (unsigned long long)((now - e.second.keptMs) / 1000u));
            if (w < 0 || (size_t)w >= sizeof(list) - at) break;
            at += (size_t)w;
            ++shown;
        }
        const uint64_t resolved = _skCnt[SK_FULL] + _skCnt[SK_TERSE] + _skCnt[SK_KILL] +
                                  _skCnt[SK_REPLACE];
        std::printf("[SEATKEEP-CNT] why=%s kept=%llu resolved=%llu full=%llu terse=%llu kill=%llu "
                    "replace=%llu lidReuse=%llu goneOther=%llu clearDropped=%llu unresolved=%llu "
                    "list=%s more=%llu\n",
                    why, (unsigned long long)_skCnt[SK_KEPT], (unsigned long long)resolved,
                    (unsigned long long)_skCnt[SK_FULL], (unsigned long long)_skCnt[SK_TERSE],
                    (unsigned long long)_skCnt[SK_KILL], (unsigned long long)_skCnt[SK_REPLACE],
                    (unsigned long long)_skCnt[SK_REUSE], (unsigned long long)_skCnt[SK_GONE],
                    (unsigned long long)_skCnt[SK_CLEAR], (unsigned long long)_skLive.size(),
                    shown ? list : "-", (unsigned long long)(_skLive.size() - shown));
        std::fflush(stdout);
        _skLastRowMs = now;
    }

    void skEventLocked(const char* why, bool leaves) {
        ++_skEvents;
        if (_skEvents <= 64u || (_skEvents % 256u) == 0u || (leaves && _skLive.empty()))
            skRowLocked(why);
    }

    void skNoteKeptLocked(uint32_t lid, uint32_t seat) {
        _skLive[lid] = SkLive{seat, skNowMs()};
        ++_skCnt[SK_KEPT];
        skEventLocked("keep", false);
    }

    /* A store write reached `lid` while something is kept (every caller tests !_skLive.empty()
     * first). A kept lid leaves the list under `cls`; any other lid only drives the beat row. */
    void skTouchLocked(uint32_t lid, SkClass cls) {
        static const char* const kWhy[SK_N] = {"keep", "full", "terse", "kill", "replace",
                                               "lidReuse", "goneOther", "clear"};
        auto k = _skLive.find(lid);
        if (k != _skLive.end()) {
            _skLive.erase(k);
            ++_skCnt[cls];
            skEventLocked(kWhy[cls], true);
            return;
        }
        if (skNowMs() - _skLastRowMs >= 30000u) skRowLocked("beat");
    }

    /* clear(): one row always (a leg with a TP shows its zeros); the row lists what it drops. */
    void skClearLocked() {
        skRowLocked("clear");
        _skCnt[SK_CLEAR] += _skLive.size();
        _skLive.clear();
    }

    static void noteSeatNotKept(uint32_t lid, uint32_t seat) {
        static uint64_t s_notKept = 0;
        ++s_notKept;
        if (s_notKept <= 32u || (s_notKept % 1000u) == 0u) {
            std::printf("[SceneKill] seated avatar NOT kept (no world capture) lid=%u seat=%u n=%llu\n",
                        lid, seat, (unsigned long long)s_notKept);
            std::fflush(stdout);
        }
    }

    void reparentChildrenLocked(uint32_t oldParent, uint32_t newParent,
                                uint64_t publicationGen) {
        auto ci = _childIndex.find(oldParent);
        if (ci == _childIndex.end()) return;
        const std::vector<uint32_t> children = ci->second;
        for (uint32_t childLid : children) {
            auto child = _objects.find(childLid);
            if (child == _objects.end() || child->second.parentId != oldParent) continue;
            child->second.parentId = newParent;
            childIndexRemove(oldParent, childLid);
            childIndexAdd(newParent, childLid);
            pushChange(CHANGE_ADD, childLid, publicationGen);
        }
    }

    mutable std::shared_mutex _mutex;
    std::unordered_map<uint32_t, CSceneObject> _objects;
    /* [OVR-BC] per-face override factors, beside (not inside) CSceneObject so the FFI
     * layout and every snapshot copy stay unchanged. Leaf lock; see updateGLTFOverrideFactors. */
    struct OvrFactorSet {
        uint8_t     fullId[16] = {};
        uint8_t     count = 0;
        uint8_t     face[SCENE_MAX_FACES] = {};
        COvrFactors f[SCENE_MAX_FACES] = {};
    };
    mutable std::shared_mutex _ovrFactorMutex;
    std::unordered_map<uint32_t, OvrFactorSet> _ovrFactors;
    std::atomic<uint32_t> _ovrFactorLids{0};
    /* [JOURNALFIX] durable fan index: asset key (first 8 bytes of a UUID) -> localIDs naming
     * it. Textures, geometry and renderMaterials share one map — distinct UUIDs cannot
     * collide across spaces any more than within one, and a collision only names a spurious
     * owner (one extra delta re-emit), never drops a heal. Lifetime is exactly _objects'. */
    std::unordered_map<uint64_t, std::unordered_set<uint32_t>> _assetToLids;
    std::atomic<uint64_t> _generation{0};
    std::atomic<uint64_t> _transformGen{0};
    /* Structural generation — bumps ONLY on existence/parenting changes (see
     * scene_get_struct_generation in the header). Content-only writes leave it fixed. */
    std::atomic<uint64_t> _structGen{0};

    /* V4 churn-source counters (see scene_get_struct_gen_counters). Cumulative, monotonic.
     * Written under the write lock on the UDP thread, read lock-free from the render
     * thread — atomic like the generation counters above, plain-++ to match their style. */
    std::atomic<uint64_t> _sgInsertNew{0};       /* new-lid insert (structural bump)          */
    std::atomic<uint64_t> _sgReplaceReparent{0}; /* same-lid replace that DID bump structGen  */
    std::atomic<uint64_t> _sgReplaceQuiet{0};    /* same-lid replace that no longer bumps (v4) */
    std::atomic<uint64_t> _sgRemove{0};          /* remove()+removeBatch() bumping calls       */
    std::atomic<uint64_t> _sgClear{0};           /* clear() calls                              */

    /* Stage D (2026-07-10) gltf-override journal-bump PROBE. Cumulative, monotonic;
     * incremented in updateGLTFOverride each time the content-only _generation bump
     * fires. Written under the write lock on the UDP thread, read lock-free from the
     * render thread (atomic, plain-relaxed like the churn counters above). Read via
     * scene_get_gltf_bump_count() for the [FRAMESNAP] window print — proves the newly
     * closed gltfOverride journal actually fires at a live venue. */
    std::atomic<uint64_t> _gltfGenBump{0};

    /* Change log ring buffer for incremental delta queries */
    LegacyRefs::Index _legacyRefs; // sole caller/owner: PIN_RENDER
    uint64_t _legacyRefsCursor=0,_legacyRefsEpoch=0;
    bool _legacyRefsKnown=false;
    bool _legacyNativeKnown=false;
    uint64_t _legacyNativeContent=0,_legacyNativeXform=0,_legacyNativeEpoch=0;
    std::unordered_set<uint32_t> _legacyNativeKeys;
    ChangeEntry _changeLog[CHANGE_LOG_SIZE];
    uint32_t _changeLogHead = 0;   /* index of next write */
    uint32_t _changeLogCount = 0;  /* entries used (up to CHANGE_LOG_SIZE) */

    /* R1 (scSnap) ordinal counters. All three are written only under _mutex
     * (unique_lock) at push sites and read only under _mutex (shared_lock) by the
     * drains, so plain uint64_t is sufficient (no atomic). NONE is reset by clear()
     * — they are monotone push ordinals; the g_laneClearEpoch bump is what
     * invalidates a pre-clear cursor. */
    uint64_t _mutSeq = 0;        /* global mutation sequence: ++ on EVERY push (both rings) */
    uint64_t _contentPushed = 0; /* total content-ring pushes ever (ordinal of newest content entry) */

    /* R1 (scSnap) XFORM ring — updateTerse names moved lids. Same shape as the
     * content ring; separate ordinal space (_xformPushed). */
    XformEntry _xformLog[XFORM_LOG_SIZE];
    uint32_t   _xformHead = 0;    /* index of next write */
    uint64_t   _xformPushed = 0;  /* total xform-ring pushes ever (never reset) */

    /* ======================================================================
     * WRITER CONTRACT — every mutator of a stored CSceneObject field, and the
     * ring that names its lid TODAY (post-R1). A row/closure write with no ring
     * entry is a silent-stale-row bug; keep this table honest when adding writers.
     *   W1  insert (new lid)            content ADD              (gen G+1)
     *   W2  insert (same-lid replace)   content ADD
     *   W3  insert (orphan-evict)       content REMOVE old + ADD child ∀
     *   W4  maybeInjectShelterLocked    content ADD syn ∀
     *   W5  remove                      content REMOVE
     *   W6  removeBatch (direct)        content REMOVE × N
     *   W7  removeBatch (cascade)       content REMOVE clid ∀
     *   W7b removeBatch (seat keep)     content ADD avatar ∀ ([SEATKEEP], default ON)
     *   W8  updateTerse                 XFORM ring (R1) — found-and-written only
     *   W9  updateSound                 content ADD
     *   W10 updateSoundGain             content ADD (R1b, default ON) — was NONE
     *   W11 updateTextureIds            content ADD
     *   W11b updateFaceData             content ADD
     *   W11c updateGLTFOverride         content ADD iff changed
     *   W12 reparentChildrenLocked      content ADD child ∀
     *   W13 admitPartReplacement        content ADD child ∀ + REMOVE syn
     *   W14 clear                       ring RESET + g_laneClearEpoch++ (no entries)
     * Invariant relied on by the drains: gens-unchanged ⇒ both rings empty (every
     * _generation++ site pushes content; every content push bumps _generation;
     * every _transformGen++ from updateTerse pushes xform). ==================== */
    void pushChange(uint8_t action, uint32_t localId, uint64_t gen) {
        uint64_t s = ++_mutSeq;
        ++_contentPushed;
        ChangeEntry& e = _changeLog[_changeLogHead];
        e.gen = gen; e.localId = localId; e.action = action; e.seq = s;
        _changeLogHead = (_changeLogHead + 1) % CHANGE_LOG_SIZE;
        if (_changeLogCount < CHANGE_LOG_SIZE) _changeLogCount++;
        xfSync(localId, action == CHANGE_REMOVE, false, s);
    }

    void pushXform(uint32_t lid) {
        uint64_t s = ++_mutSeq;
        ++_xformPushed;
        XformEntry& e = _xformLog[_xformHead];
        e.seq = s; e.lid = lid;
        _xformHead = (_xformHead + 1) % XFORM_LOG_SIZE;
        xfSync(lid, false, true, s);
    }

    /* ══ Lane A rung #2 step 1 (2026-09-24): the XformRec mirror + per-lid stamps (scene_gen.h).
     * Dense 64 B rows (swap-remove) + lid -> slot. Written ONLY by xfSync, which the two push
     * functions above call under the unique lock their callers already hold. The WRITER
     * CONTRACT above is what makes this exact: every mutation of a stored row names its lid on
     * one of the two rings AFTER the write, so re-projecting the row at push time sees the
     * final bytes. A REMOVE always drops the row (one writer, the removeBatch cascade, pushes
     * the REMOVE one statement BEFORE its erase). The oracle audit is the proof that no writer
     * breaks the contract. The stamps: c = _mutSeq of the lid's newest content push, x = of its
     * newest xform push; a newly created row takes the creating push's seq for both. ══ */
    struct LidStamp { uint64_t c, x; };
    std::unordered_map<uint32_t, uint32_t> _xfSlot;   /* lid -> row */
    std::vector<SceneXformRec> _xfRows;
    std::vector<LidStamp>      _xfStamp;
    std::vector<uint32_t>      _xfLid;                /* row -> lid (swap-remove bookkeeping) */
    uint64_t _xfClearSeq = 0;      /* _mutSeq at the last clear(): ring entries <= it are pre-clear */
    uint64_t _xfNegctlPushes = 0;  /* NEGCTL: xform pushes seen before the victim is chosen */

    static void projectXform(const CSceneObject& o, SceneXformRec& r) {
        r.localId = o.localId; r.parentId = o.parentId;
        r.pcode = o.pcode; r.state = o.state; r._pad[1] = 0;
        r._pad[0] = (uint8_t)((scene_animesh_marked(o.isSculpt, o.sculptType) ? SCENE_XF_ANIMESH : 0u) |
                              (scene_animesh_owner_draw(o.isSculpt, o.sculptType) ? SCENE_XF_ANIMESH_DRAW : 0u) |
                              ((o.gltfOverrideCount != 0 || o.renderMaterialCount != 0) ? SCENE_XF_MAYPBR : 0u));   /* ANIMESH mark + CLASS HIDE draw bit + LINKPBR-STEP2 may-PBR bit */
        r.posX = o.posX; r.posY = o.posY; r.posZ = o.posZ;
        r.rotX = o.rotX; r.rotY = o.rotY; r.rotZ = o.rotZ; r.rotW = o.rotW;
        r.scaleX = o.scaleX; r.scaleY = o.scaleY; r.scaleZ = o.scaleZ;
        r.angVelX = o.angVelX; r.angVelY = o.angVelY; r.angVelZ = o.angVelZ;
    }

    void xfEraseRow(uint32_t lid) {
        auto st = _xfSlot.find(lid);
        if (st == _xfSlot.end()) return;
        const uint32_t slot = st->second;
        const uint32_t last = (uint32_t)_xfRows.size() - 1u;
        _xfSlot.erase(st);
        if (slot != last) {
            _xfRows[slot] = _xfRows[last];
            _xfStamp[slot] = _xfStamp[last];
            _xfLid[slot] = _xfLid[last];
            _xfSlot[_xfLid[slot]] = slot;
        }
        _xfRows.pop_back(); _xfStamp.pop_back(); _xfLid.pop_back();
    }

    /* Caller holds _mutex exclusively (every push site does). */
    void xfSync(uint32_t lid, bool remove, bool xform, uint64_t seq) {
        if (!sceneGenEnabled()) return;
        if (sceneGenNegctl()) {
            uint32_t victim = g_sgNegctlVictim.load(std::memory_order_relaxed);
            if (victim == 0 && xform && ++_xfNegctlPushes == sceneGenNegctlAt()) {
                victim = lid;
                g_sgNegctlVictim.store(lid, std::memory_order_relaxed);
                std::printf("[SCENE-GEN-NEGCTL] victim lid=%u chosen at xform push %llu: its mirror row "
                            "and stamps are frozen from now on\n", lid, (unsigned long long)_xfNegctlPushes);
                std::fflush(stdout);
            }
            if (victim != 0 && lid == victim) {
                g_sgNegctlSkips.fetch_add(1, std::memory_order_relaxed);
                return;
            }
        }
        if (remove) { xfEraseRow(lid); return; }
        auto ot = _objects.find(lid);
        if (ot == _objects.end()) { xfEraseRow(lid); return; }
        auto st = _xfSlot.find(lid);
        uint32_t slot;
        if (st == _xfSlot.end()) {
            slot = (uint32_t)_xfRows.size();
            _xfRows.emplace_back();
            _xfStamp.push_back({seq, seq});
            _xfLid.push_back(lid);
            _xfSlot.emplace(lid, slot);
        } else {
            slot = st->second;
            if (xform) _xfStamp[slot].x = seq; else _xfStamp[slot].c = seq;
        }
        projectXform(ot->second, _xfRows[slot]);
    }

    /* UUID index: hash(fullId) -> localId. */
    std::unordered_map<uint64_t, uint32_t> _uuidIndex;

    /* Parent -> children index (2026-07-06 frFfi reduce): getNearbyObjects Phase 2
     * was a full-_objects rescan PER child-depth level — [FRUSTQ-DECOMP] measured it
     * at 50-55% of every snapshot refill (nbP2 0.5-1.3s per 300f window at churn).
     * The index makes Phase 2 O(nearby × avg-children). Maintained under the write
     * lock at every _objects mutation site (insert new-lid / reparent-replace /
     * orphan-evict / remove / removeBatch direct+cascade / clear). SAFETY DIRECTION:
     * the BFS re-checks `parentId == plid` per entry, so a STALE entry (missed
     * removal) is skipped — over-inclusion is impossible; the fatal direction
     * (under-inclusion = invisible objects) requires a missed ADD, and the only add
     * path is insert(). A dead parent's vector is retained deliberately: legacy
     * Phase 2 traverses orphan children if their parent lid RE-ARRIVES (scan matches
     * obj.parentId), so retaining preserves bug-for-bug set equality; entries drain
     * as children are themselves removed. Oracle: OPENGIRL_NEARBY_CHILD_INDEX_ORACLE=1
     * runs BOTH traversals and asserts set-equality ([NBIDX-ORACLE] mism MUST stay 0). */
    std::unordered_map<uint32_t, std::vector<uint32_t>> _childIndex;

    void childIndexAdd(uint32_t parentId, uint32_t lid) {
        if (parentId == 0) return;
        auto& v = _childIndex[parentId];
        for (uint32_t existing : v) if (existing == lid) return;  /* dup guard (stale-entry insurance) */
        v.push_back(lid);
    }

    void childIndexRemove(uint32_t parentId, uint32_t lid) {
        if (parentId == 0) return;
        auto it = _childIndex.find(parentId);
        if (it == _childIndex.end()) return;
        auto& v = it->second;
        for (size_t i = 0; i < v.size(); i++) {
            if (v[i] == lid) { v[i] = v.back(); v.pop_back(); break; }
        }
        if (v.empty()) _childIndex.erase(it);
    }

    /* Phase-2 child traversal, indexed: BFS over _childIndex from the root set.
     * Per-entry re-validation (`exists` + `parentId == plid` + pcode) makes stale
     * index entries harmless. Called under the shared lock (read-only). */
    void phase2Indexed(const std::unordered_set<uint32_t>& roots,
                       std::unordered_set<uint32_t>& allNearby) const {
        std::vector<uint32_t> frontier(roots.begin(), roots.end());
        std::vector<uint32_t> next;
        while (!frontier.empty()) {
            next.clear();
            for (uint32_t plid : frontier) {
                auto ci = _childIndex.find(plid);
                if (ci == _childIndex.end()) continue;
                for (uint32_t clid : ci->second) {
                    if (allNearby.count(clid)) continue;
                    auto ot = _objects.find(clid);
                    if (ot == _objects.end()) continue;         /* stale entry: child gone */
                    if (ot->second.parentId != plid) continue;  /* stale entry: reparented */
                    if (ot->second.pcode == PCODE_PRIM || ot->second.pcode == PCODE_AVATAR) {
                        allNearby.insert(clid);
                        next.push_back(clid);
                    }
                }
            }
            frontier.swap(next);
        }
    }

    /* Phase-2 child traversal, legacy: full _objects rescan per depth level.
     * Retained as the OPENGIRL_NEARBY_CHILD_INDEX=0 opt-out arm + the oracle's
     * ground truth. */
    void phase2Legacy(const std::unordered_set<uint32_t>& roots,
                      std::unordered_set<uint32_t>& allNearby) const {
        std::unordered_set<uint32_t> frontier = roots;
        while (!frontier.empty()) {
            std::unordered_set<uint32_t> newChildren;
            for (const auto& [lid, obj] : _objects) {
                if (obj.parentId == 0) continue;
                if (allNearby.count(lid)) continue;  /* already included */
                if (frontier.count(obj.parentId)) {
                    /* Valid PCode check for children too */
                    if (obj.pcode == PCODE_PRIM || obj.pcode == PCODE_AVATAR) {
                        newChildren.insert(lid);
                    }
                }
            }
            if (newChildren.empty()) break;
            allNearby.insert(newChildren.begin(), newChildren.end());
            frontier = std::move(newChildren);
        }
    }

    static bool childIndexEnabled() {
        static int v = -1;
        if (v == -1) { const char* e = og_getenv("OPENGIRL_NEARBY_CHILD_INDEX"); v = (e && *e && e[0] == '0') ? 0 : 1; }
        return v != 0;
    }
    static bool childIndexOracle() {
        static int v = -1;
        if (v == -1) { const char* e = og_getenv("OPENGIRL_NEARBY_CHILD_INDEX_ORACLE"); v = (e && *e && e[0] != '0') ? 1 : 0; }
        return v != 0;
    }
    /* R1b (scSnap): updateSoundGain content-journaling. DEFAULT ON; opt-out with
     * OPENGIRL_SCENE_GAIN_JOURNAL=0 (A/B only — restores legacy no-bump behavior). */
    static bool gainJournalEnabled() {
        static int v = -1;
        if (v == -1) { const char* e = og_getenv("OPENGIRL_SCENE_GAIN_JOURNAL"); v = (e && *e && e[0] == '0') ? 0 : 1; }
        return v != 0;
    }

    static uint64_t hashUuid(const uint8_t uuid[16]) {
        uint64_t h = 14695981039346656037ULL;
        for (int i = 0; i < 16; i++) {
            h ^= uuid[i];
            h *= 1099511628211ULL;
        }
        return h;
    }

    void addUuidIndex(const uint8_t uuid[16], uint32_t localId) {
        _uuidIndex[hashUuid(uuid)] = localId;
    }

    void removeUuidIndex(const uint8_t uuid[16], uint32_t localId) {
        const auto it = _uuidIndex.find(hashUuid(uuid));
        if (it != _uuidIndex.end() && it->second == localId) _uuidIndex.erase(it);
    }
};

/* ---- Global singleton ---- */
static SceneObjectManager g_sceneManager;

/* ---- C API implementation ---- */

extern "C" {

SCENE_API uint32_t scene_sizeof_object(void) {
    return static_cast<uint32_t>(sizeof(CSceneObject));
}

SCENE_API uint32_t scene_sizeof_texture_entry(void) {
    return static_cast<uint32_t>(sizeof(CTextureEntry));
}

SCENE_API uint32_t scene_sizeof_volume_params(void) {
    return static_cast<uint32_t>(sizeof(CVolumeParams));
}

SCENE_API void scene_insert(const CSceneObject* obj) {
    if (obj) g_sceneManager.insert(obj);
}

SCENE_API uint32_t scene_restore_cached_attachment(const CSceneObject* obj,
                                                   const uint8_t parentUuid[16]) {
    return obj && parentUuid
         ? g_sceneManager.restoreCachedAttachment(obj, parentUuid) : 0;
}

/* [HOVERTEXT] llSetText floating text table (bug batch 2 s2). Written only when an object update
 * carries the Text field (scene_set_hover_text, any thread); erased with the object below; copied
 * once per frame by the renderer's UI pass. g_hoverMutex is a LEAF lock (never held with another). */
static std::mutex g_hoverMutex;
static std::unordered_map<uint32_t, HoverTextEntry> g_hoverText;
static uint64_t g_hoverSets = 0, g_hoverClears = 0;

static void hoverEraseLids(const uint32_t* ids, uint32_t count) {
    std::lock_guard<std::mutex> lk(g_hoverMutex);
    if (g_hoverText.empty()) return;
    for (uint32_t i = 0; i < count; ++i) g_hoverText.erase(ids[i]);
}

SCENE_API void scene_set_hover_text(uint32_t localId, const uint8_t* text, uint32_t len, uint32_t rgba) {
    std::lock_guard<std::mutex> lk(g_hoverMutex);
    if (len == 0 || text == nullptr) {
        if (g_hoverText.erase(localId)) ++g_hoverClears;
        return;
    }
    std::string s(reinterpret_cast<const char*>(text), len);
    auto it = g_hoverText.find(localId);
    if (it != g_hoverText.end() && it->second.rgba == rgba && it->second.text == s) return;  /* unchanged */
    g_hoverText[localId] = HoverTextEntry{localId, rgba, std::move(s)};
    ++g_hoverSets;
}

extern "C++" void scene_hover_text_snapshot(std::vector<HoverTextEntry>& out, uint64_t* sets, uint64_t* clears) {
    std::lock_guard<std::mutex> lk(g_hoverMutex);
    out.clear();
    out.reserve(g_hoverText.size());
    for (const auto& kv : g_hoverText) out.push_back(kv.second);
    if (sets) *sets = g_hoverSets;
    if (clears) *clears = g_hoverClears;
}

SCENE_API void scene_remove(uint32_t localId) {
    g_sceneManager.remove(localId);
    hoverEraseLids(&localId, 1);
}

SCENE_API void scene_remove_batch(const uint32_t* ids, uint32_t count) {
    if (ids && count > 0) { g_sceneManager.removeBatch(ids, count); hoverEraseLids(ids, count); }
}

SCENE_API void scene_update_terse(uint32_t localId,
                                   float px, float py, float pz,
                                   float vx, float vy, float vz,
                                   float rx, float ry, float rz, float rw,
                                   float avx, float avy, float avz) {
    g_sceneManager.updateTerse(localId, px, py, pz, vx, vy, vz,
                               rx, ry, rz, rw, avx, avy, avz);
}

SCENE_API void scene_update_sound(const uint8_t fullId[16],
                                   const uint8_t* soundUUID,
                                   float gain, uint8_t flags, float radius) {
    if (fullId) g_sceneManager.updateSound(fullId, soundUUID, gain, flags, radius);
}

SCENE_API void scene_update_sound_gain(const uint8_t fullId[16], float gain) {
    if (fullId) g_sceneManager.updateSoundGain(fullId, gain);
}

SCENE_API void scene_update_gltf_override(uint32_t localId,
                                           uint8_t faceIndex,
                                           const uint8_t uuid[16]) {
    if (uuid) g_sceneManager.updateGLTFOverride(localId, faceIndex, uuid);
}

SCENE_API void scene_update_gltf_override_factors(uint32_t localId, uint8_t faceIndex,
                                                   uint8_t mask, float r, float g, float b, float a,
                                                   uint8_t alphaMode, float alphaCutoff,
                                                   uint8_t doubleSided, float metallic,
                                                   float roughness, float er, float eg, float eb) {
    COvrFactors f{};
    f.mask = mask;
    f.baseColor[0] = r; f.baseColor[1] = g; f.baseColor[2] = b; f.baseColor[3] = a;
    f.alphaMode = alphaMode;
    f.alphaCutoff = alphaCutoff;
    f.doubleSided = doubleSided;
    f.metallic = metallic;
    f.roughness = roughness;
    f.emissive[0] = er; f.emissive[1] = eg; f.emissive[2] = eb;
    g_sceneManager.updateGLTFOverrideFactors(localId, faceIndex, f);
}

SCENE_API int scene_get_gltf_override_factors(uint32_t localId, const uint8_t fullId[16],
                                              uint8_t faceIndex, COvrFactors* out) {
    if (!fullId || !out) return 0;
    return g_sceneManager.getGLTFOverrideFactors(localId, fullId, faceIndex, *out) ? 1 : 0;
}

SCENE_API void scene_clear(void) {
    g_sceneManager.clear();
    std::lock_guard<std::mutex> lk(g_hoverMutex);
    g_hoverClears += g_hoverText.size();
    g_hoverText.clear();
}

SCENE_API uint32_t scene_find_by_uuid(const uint8_t fullId[16]) {
    return fullId ? g_sceneManager.findByUuid(fullId) : 0;
}

SCENE_API uint32_t scene_get_avatar_closure(const uint8_t rootUuid[16],
                                             uint32_t expectedLid,
                                             uint8_t authOnly,
                                             CSceneObject* out, uint32_t cap,
                                             uint32_t* rootLidOut,
                                             uint32_t* directCountOut,
                                             uint32_t* requiredOut,
                                             uint32_t* flagsOut,
                                             uint64_t* generationOut) {
    uint32_t root = 0, direct = 0, flags = 0;
    uint64_t generation = 0;
    const uint32_t required = rootUuid
        ? g_sceneManager.avatarClosure(rootUuid, expectedLid, authOnly != 0,
                                       out, cap, root, direct, flags, generation)
        : 0;
    if (rootLidOut) *rootLidOut = root;
    if (directCountOut) *directCountOut = direct;
    if (requiredOut) *requiredOut = required;
    if (flagsOut) *flagsOut = flags;
    if (generationOut) *generationOut = generation;
    return required;
}

SCENE_API uint32_t scene_part_shelter_refresh(const uint8_t rootUuid[16],
                                               uint32_t expectedLid) {
    return rootUuid ? g_sceneManager.refreshPartShelter(rootUuid, expectedLid) : 0;
}

SCENE_API uint32_t scene_part_shelter_arm(const uint8_t rootUuid[16]) {
    return rootUuid ? g_sceneManager.armPartShelter(rootUuid) : 0;
}

SCENE_API uint8_t scene_part_shelter_handoff_open(void) {
    return g_sceneManager.partShelterHandoffOpen() ? 1u : 0u;
}

SCENE_API uint8_t scene_part_shelter_is_synthetic(uint32_t lid) {
    return g_sceneManager.partShelterIsSynthetic(lid) ? 1u : 0u;
}

SCENE_API uint64_t scene_cached_attachment_epoch(void) {
    return g_sceneManager.cachedAttachmentEpoch();
}

SCENE_API uint32_t scene_expire_cached_attachment(const uint8_t uuid[16], uint64_t epoch) {
    return uuid ? g_sceneManager.expireCachedAttachment(uuid, epoch) : 0;
}

SCENE_API uint32_t scene_part_shelter_lid_for_replacement(uint32_t realLid) {
    return g_sceneManager.shelteredLidForReplacement(realLid);
}

SCENE_API uint32_t scene_part_shelter_admit(uint32_t realLid) {
    return g_sceneManager.admitPartReplacement(realLid);
}

SCENE_API void scene_part_shelter_note_mesh_head(uint32_t avatarLid,
                                                  uint32_t objectLid) {
    g_sceneManager.notePartMeshHead(avatarLid, objectLid);
}

SCENE_API uint8_t scene_part_shelter_has_mesh_head(uint32_t avatarLid) {
    return g_sceneManager.shelteredPartMeshHead(avatarLid) ? 1u : 0u;
}

SCENE_API void scene_part_shelter_set_beard_state(uint32_t avatarLid,
                                                   uint32_t state) {
    g_sceneManager.setPartBeardState(avatarLid, state);
}

SCENE_API uint8_t scene_part_shelter_census(CPartAdmissionCensus* out) {
    return out && g_sceneManager.partCensus(*out) ? 1u : 0u;
}

SCENE_API void scene_seat_keep_census(CSeatKeepCensus* out) {
    if (out) g_sceneManager.seatKeepCensus(*out);
}

SCENE_API void scene_part_shelter_tick(void) {
    g_sceneManager.tickPartShelter();
}

SCENE_API void scene_update_texture_ids(const uint8_t fullId[16],
                                         const uint8_t* texIds, uint8_t count) {
    if (fullId && texIds) g_sceneManager.updateTextureIds(fullId, texIds, count);
}

SCENE_API void scene_update_face_data(const uint8_t fullId[16],
                                       const CTextureEntry* faces, uint8_t count) {
    if (fullId && faces) g_sceneManager.updateFaceData(fullId, faces, count);
}

SCENE_API uint64_t scene_get_generation(void) {
    return g_sceneManager.generation();
}

SCENE_API uint64_t scene_get_transform_generation(void) {
    return g_sceneManager.transformGeneration();
}

/* lane-HPFEED [FOLLOWGATHER] G1-global (2026-11-28), append-only export: see scene_object_manager.h. */
SCENE_API void scene_get_gens_locked(uint64_t* outGen, uint64_t* outTransformGen) {
    uint64_t g = 0, t = 0;
    g_sceneManager.gensLocked(g, t);
    if (outGen) *outGen = g;
    if (outTransformGen) *outTransformGen = t;
}

SCENE_API uint64_t scene_get_struct_generation(void) {
    return g_sceneManager.structGeneration();
}

SCENE_API uint32_t scene_get_snap_replace_mode(void) {
    return g_sceneManager.snapReplaceModeNum();
}

SCENE_API void scene_get_struct_gen_counters(uint64_t* sgInsertNew,
                                             uint64_t* sgReplaceReparent,
                                             uint64_t* sgReplaceQuiet,
                                             uint64_t* sgRemove,
                                             uint64_t* sgClear) {
    uint64_t insNew = 0, rep = 0, quiet = 0, rem = 0, clr = 0;
    g_sceneManager.structGenCounters(insNew, rep, quiet, rem, clr);
    if (sgInsertNew)       *sgInsertNew       = insNew;
    if (sgReplaceReparent) *sgReplaceReparent = rep;
    if (sgReplaceQuiet)    *sgReplaceQuiet    = quiet;
    if (sgRemove)          *sgRemove          = rem;
    if (sgClear)           *sgClear           = clr;
}

SCENE_API uint64_t scene_get_gltf_bump_count(void) {
    return g_sceneManager.gltfBumpCount();
}

SCENE_API uint32_t scene_get_count(void) {
    return g_sceneManager.count();
}

SCENE_API uint32_t scene_get_store_orphans(CSceneOrphan* outBuf, uint32_t maxOut) {
    return g_sceneManager.getStoreOrphans(outBuf, maxOut);
}

SCENE_API uint32_t scene_get_nearby_objects(float camX, float camY, float camZ,
                                             float drawDist,
                                             CSceneObject* outBuf, uint32_t maxOut) {
    if (!outBuf || maxOut == 0) return 0;
    return g_sceneManager.getNearbyObjects(camX, camY, camZ, drawDist, outBuf, maxOut);
}

/* [FRUSTQ]-decomposition: read-and-reset the getNearbyObjects probe accumulators
 * (window semantics owned by the caller — the [FRUSTQ] print in draw_builder). */
SCENE_API void scene_get_nearby_perf(double* lockWaitTotMs, double* lockWaitMaxMs,
                                     double* p1TotMs, double* p2TotMs, double* p3TotMs,
                                     double* bodyMaxMs, uint32_t* calls) {
    if (lockWaitTotMs) *lockWaitTotMs = g_nearbyLockWaitTotMs;
    if (lockWaitMaxMs) *lockWaitMaxMs = g_nearbyLockWaitMaxMs;
    if (p1TotMs) *p1TotMs = g_nearbyP1TotMs;
    if (p2TotMs) *p2TotMs = g_nearbyP2TotMs;
    if (p3TotMs) *p3TotMs = g_nearbyP3TotMs;
    if (bodyMaxMs) *bodyMaxMs = g_nearbyBodyMaxMs;
    if (calls) *calls = g_nearbyCalls;
    g_nearbyLockWaitTotMs = 0.0; g_nearbyLockWaitMaxMs = 0.0;
    g_nearbyP1TotMs = 0.0; g_nearbyP2TotMs = 0.0; g_nearbyP3TotMs = 0.0;
    g_nearbyBodyMaxMs = 0.0; g_nearbyCalls = 0;
}

SCENE_API uint8_t scene_get_object(uint32_t localId, CSceneObject* out) {
    if (!out) return 0;
    return g_sceneManager.getObject(localId, out, scSiteOr(SC_GETOBJ_OTHER)) ? 1 : 0;
}

/* ── Lane A rung #2 (scene_gen.h): internal, NOT exported; C++ linkage (this region of the file
 * is inside the C API's extern "C" block). ── */
extern "C++" {
uint8_t scene_get_object_at(uint32_t localId, CSceneObject* out, uint32_t site) {
    if (!out) return 0;
    return g_sceneManager.getObject(localId, out, site < SC_SITE_COUNT ? site : 0u) ? 1 : 0;
}

uint32_t scene_get_objects_batch_at(const uint32_t* ids, uint32_t count, CSceneObject* outBuf,
                                    uint32_t maxOut, uint32_t site) {
    if (!ids || !outBuf || count == 0 || maxOut == 0) return 0;
    return g_sceneManager.getObjectsBatch(ids, count, outBuf, maxOut,
                                          site < SC_SITE_COUNT ? site : (uint32_t)SC_BATCH_OTHER);
}

bool scene_get_xform(uint32_t localId, SceneXformRec* out, uint32_t site) {
    if (!out) return false;
    return g_sceneManager.getXform(localId, out, site);
}

/* [POPB2] (lane-HP 2026-11-03): index-aligned batch mirror read for b2's POPIN pre-cull (draw_builder.cpp). */
uint32_t scene_get_xforms_batch(const uint32_t* ids, uint32_t n, SceneXformRec* out, uint8_t* found) {
    if (!ids || !out || !found || n == 0) return 0;
    return g_sceneManager.getXformsBatch(ids, n, out, found);
}

bool scene_get_lid_seq(uint32_t localId, uint64_t* c, uint64_t* x) {
    return g_sceneManager.getLidSeq(localId, c, x);
}

void SceneFatCache::refresh(const uint32_t* ids, uint32_t count, const CSceneObject** out, uint8_t* found) {
    g_sceneManager.fatCacheRefresh(*this, ids, count, out, found);
    /* Drop rows unused for 64 refreshes (outside the store lock; this cache is consumer-owned).
     * Rows used by THIS refresh have lastUse == build_, so no pointer handed out is erased. */
    if ((build_ & 63u) == 0u) {
        for (auto it = rows_.begin(); it != rows_.end(); ) {
            if (it->second.lastUse + 64u < build_) it = rows_.erase(it); else ++it;
        }
    }
}

void sceneGenAuditNow(uint64_t out[8]) {
    g_sceneManager.xfAudit();
    out[0] = g_sgoAuditRows.load(std::memory_order_relaxed);
    out[1] = g_sgoAuditMism.load(std::memory_order_relaxed);
    out[2] = g_sgoAuditMissing.load(std::memory_order_relaxed);
    out[3] = g_sgoAuditExtra.load(std::memory_order_relaxed);
    out[4] = g_sgoStampCmp.load(std::memory_order_relaxed);
    out[5] = g_sgoStampMism.load(std::memory_order_relaxed);
    out[6] = g_sgoReadCmp.load(std::memory_order_relaxed);
    out[7] = g_sgoReadMism.load(std::memory_order_relaxed);
}

/* [SCENE-COPY] window print (render thread, once per frame). Per-frame means over the frames
 * ticked since the previous print; KB/f per role, ms/f from TSC (calibrated against
 * steady_clock over the same window). The oracle audit rides the same window. */
static const char* const kSceneCopySiteName[SC_SITE_COUNT] = {
    "getobj.other", "batch.other", "nearby.full", "slim", "scsnap", "c3.hydrate", "c3.avobj",
    "c3.other", "c1.delta", "c1.resync", "c1.local", "c1.pwalk", "rwt", "nrclass", "avlid",
    "reflect", "headguard", "sk.fbsort", "sk.retappend", "sk.finish", "sk.slotreset", "sk.splice"};
static_assert(sizeof(kSceneCopySiteName) / sizeof(kSceneCopySiteName[0]) == SC_SITE_COUNT,
              "one name per [SCENE-COPY] site");

void sceneCopyWindowTick(uint32_t frameCount) {
    static uint64_t prevRows[SC_SITE_COUNT][SCR_COUNT], prevBytes[SC_SITE_COUNT][SCR_COUNT];
    static uint64_t prevCyc[SC_SITE_COUNT][SCR_COUNT], prevXf[SC_SITE_COUNT][SCR_COUNT];
    static ScTotals tot;
    static uint32_t frames = 0;
    static bool primed = false;
    static uint64_t tscPrev = 0;
    static std::chrono::steady_clock::time_point wallPrev;
    static bool banner = false;
    if (!banner) {
        banner = true;
        std::printf("[SCENE-COPY] witness ON (default; per-site fat-copy rows/bytes/ms per frame, 120-frame "
                    "windows). scene-gen=%s xform-mirror=%s oracle=%s negctl=%s (opt-outs "
                    "OPENGIRL_SCENE_GEN=0 / OPENGIRL_SCENE_GEN_XFORM=0)\n",
                    sceneGenEnabled() ? "ON" : "OFF", sceneXformEnabled() ? "ON" : "OFF",
                    sceneGenOracle() ? "ON" : "off", sceneGenNegctl() ? "ON" : "off");
        std::fflush(stdout);
    }
    if (!primed) {
        primed = true;
        tscPrev = scTsc();
        wallPrev = std::chrono::steady_clock::now();
        scSnapshot(tot);
        std::memcpy(prevRows, tot.rows, sizeof(prevRows)); std::memcpy(prevBytes, tot.bytes, sizeof(prevBytes));
        std::memcpy(prevCyc, tot.cyc, sizeof(prevCyc));    std::memcpy(prevXf, tot.xf, sizeof(prevXf));
        return;
    }
    ++frames;
    if (!telphase::due(120, 86, frameCount)) return;
    const uint64_t tscNow = scTsc();
    const auto wallNow = std::chrono::steady_clock::now();
    const double wallMs = std::chrono::duration<double, std::milli>(wallNow - wallPrev).count();
    const double cycPerMs = (wallMs > 0.0 && tscNow > tscPrev) ? (double)(tscNow - tscPrev) / wallMs : 0.0;
    const double invF = frames ? 1.0 / (double)frames : 0.0;
    double roleKB[SCR_COUNT] = {0, 0, 0, 0}, roleMs[SCR_COUNT] = {0, 0, 0, 0};
    char line[1024];
    scSnapshot(tot);
    for (uint32_t s = 0; s < SC_SITE_COUNT; ++s) {
        uint64_t dRows = 0, dXf = 0;
        double kb[SCR_COUNT], ms[SCR_COUNT], kbT = 0.0, msT = 0.0;
        for (uint32_t r = 0; r < SCR_COUNT; ++r) {
            const uint64_t rows = tot.rows[s][r];
            const uint64_t bytes = tot.bytes[s][r];
            const uint64_t cyc = tot.cyc[s][r];
            const uint64_t xf = tot.xf[s][r];
            dRows += rows - prevRows[s][r];
            dXf += xf - prevXf[s][r];
            kb[r] = (double)(bytes - prevBytes[s][r]) / 1024.0 * invF;
            ms[r] = cycPerMs > 0.0 ? (double)(cyc - prevCyc[s][r]) / cycPerMs * invF : 0.0;
            kbT += kb[r]; msT += ms[r];
            roleKB[r] += kb[r]; roleMs[r] += ms[r];
            prevRows[s][r] = rows; prevBytes[s][r] = bytes; prevCyc[s][r] = cyc; prevXf[s][r] = xf;
        }
        if (dRows == 0 && dXf == 0) continue;
        std::snprintf(line, sizeof(line),
                      "[SCENE-COPY] f=%u site=%s rowsPerF=%.1f KBperF=%.1f msPerF=%.3f xfRowsPerF=%.1f "
                      "KB(hs/ef/jw/ot)=%.1f/%.1f/%.1f/%.1f ms(hs/ef/jw/ot)=%.3f/%.3f/%.3f/%.3f\n",
                      frameCount, kSceneCopySiteName[s], (double)dRows * invF, kbT, msT, (double)dXf * invF,
                      kb[0], kb[1], kb[2], kb[3], ms[0], ms[1], ms[2], ms[3]);
        std::fputs(line, stdout);
    }
    std::printf("[SCENE-COPY-SUM] f=%u frames=%u gen=%d xform=%d mirrorRows=%zu KBperF(hs/ef/jw/ot)=%.1f/%.1f/%.1f/%.1f "
                "msPerF(hs/ef/jw/ot)=%.3f/%.3f/%.3f/%.3f totKBperF=%.1f totMsPerF=%.3f\n",
                frameCount, frames, sceneGenEnabled() ? 1 : 0, sceneXformEnabled() ? 1 : 0,
                g_sceneManager.xfRowCount(), roleKB[0], roleKB[1], roleKB[2], roleKB[3],
                roleMs[0], roleMs[1], roleMs[2], roleMs[3],
                roleKB[0] + roleKB[1] + roleKB[2] + roleKB[3], roleMs[0] + roleMs[1] + roleMs[2] + roleMs[3]);
    if (sceneGenOracle()) {
        g_sceneManager.xfAudit();
        const uint64_t rc = g_sgoReadCmp.load(std::memory_order_relaxed);
        const uint64_t rm = g_sgoReadMism.load(std::memory_order_relaxed);
        const uint64_t ar = g_sgoAuditRows.load(std::memory_order_relaxed);
        const uint64_t am = g_sgoAuditMism.load(std::memory_order_relaxed);
        const uint64_t ax = g_sgoAuditExtra.load(std::memory_order_relaxed);
        const uint64_t ai = g_sgoAuditMissing.load(std::memory_order_relaxed);
        const uint64_t sc = g_sgoStampCmp.load(std::memory_order_relaxed);
        const uint64_t sm = g_sgoStampMism.load(std::memory_order_relaxed);
        const uint64_t c3c = g_sgoC3Cmp.load(std::memory_order_relaxed);
        const uint64_t c3m = g_sgoC3Mism.load(std::memory_order_relaxed);
        const uint64_t c1c = g_sgoC1Cmp.load(std::memory_order_relaxed);
        const uint64_t c1m = g_sgoC1Mism.load(std::memory_order_relaxed);
        const uint64_t mismAll = rm + am + ax + ai + sm + c3m + c1m;
        /* A zero-input oracle REFUSES rather than passing (fleet rule). The step-2/3 comparators
         * must have coverage whenever their feature is on. */
        const bool noCov = (rc == 0 || ar == 0 || sc == 0 || (sceneGenC3Enabled() && c3c == 0)
                            || (sceneGenC1Enabled() && c1c == 0));
        const char* verdict = noCov ? "REFUSE(no-coverage)" : (mismAll == 0 ? "PASS" : "FAIL");
        std::printf("[SCENE-GEN-ORACLE] f=%u c3Cmp=%llu c3Mism=%llu c1Cmp=%llu c1Mism=%llu\n",
                    frameCount, (unsigned long long)c3c, (unsigned long long)c3m,
                    (unsigned long long)c1c, (unsigned long long)c1m);
        std::printf("[SCENE-GEN-ORACLE] f=%u audits=%llu readCmp=%llu readMism=%llu auditRows=%llu auditMism=%llu "
                    "missing=%llu extra=%llu stampCmp=%llu stampMism=%llu mism=%llu negctl=%d victim=%u "
                    "negctlSkips=%llu verdict=%s (cumulative)\n",
                    frameCount, (unsigned long long)g_sgoAudits.load(std::memory_order_relaxed),
                    (unsigned long long)rc, (unsigned long long)rm, (unsigned long long)ar,
                    (unsigned long long)am, (unsigned long long)ai, (unsigned long long)ax,
                    (unsigned long long)sc, (unsigned long long)sm, (unsigned long long)mismAll,
                    sceneGenNegctl() ? 1 : 0, g_sgNegctlVictim.load(std::memory_order_relaxed),
                    (unsigned long long)g_sgNegctlSkips.load(std::memory_order_relaxed), verdict);
    }
    std::fflush(stdout);
    frames = 0;
    tscPrev = tscNow;
    wallPrev = wallNow;
}
}  /* extern "C++" (lane A rung #2) */

SCENE_API void scene_camera_probe_set_draw_distance(float metres) {
    if (std::isfinite(metres) && metres > 0)
        g_cameraProbeDrawDistance.store(metres,std::memory_order_relaxed);
}

SCENE_API uint8_t scene_camera_probe(const float focusEng[3], const float idealCamEng[3],
                                    const CameraProbeParams* p, CameraProbeResult* out) {
    if (out) std::memset(out,0,sizeof(*out));
    if (!focusEng || !idealCamEng || !p || !out) return 0;
    for (int i=0;i<3;++i)
        if (!std::isfinite(focusEng[i]) || !std::isfinite(idealCamEng[i])) return 0;
    if (!std::isfinite(p->probeRadius) || p->probeRadius < 0 ||
        !std::isfinite(p->buffer) || p->buffer < 0 ||
        !std::isfinite(p->minObstacle) || p->minObstacle < 0 ||
        p->sizeMetric < 0 || p->sizeMetric > 3) return 0;
    return g_sceneManager.cameraProbeLocked(focusEng,idealCamEng,*p,*out);
}

SCENE_API uint32_t scene_get_objects_batch(const uint32_t* ids, uint32_t count,
                                            CSceneObject* outBuf, uint32_t maxOut) {
    if (!ids || !outBuf || count == 0 || maxOut == 0) return 0;
    return g_sceneManager.getObjectsBatch(ids, count, outBuf, maxOut, scSiteOr(SC_BATCH_OTHER));
}

/* FP-RELOCATE rung 1: see SceneObjectManager::foldMeshIds + the header. Lean 17 B/lid,
 * index-aligned mesh-id fold under one shared_lock, for the engine-side in-frustum
 * residency (fp) set that the eviction stage now owns. */
SCENE_API uint32_t scene_fold_mesh_ids(const uint32_t* lids, uint32_t count,
                                       uint8_t* outHasMesh, uint8_t* outMesh) {
    if (!lids || !outHasMesh || !outMesh || count == 0) return 0;
    return g_sceneManager.foldMeshIds(lids, count, outHasMesh, outMesh);
}

/* E-2 FRUSTSETS: see SceneObjectManager::foldMeshRows + the header. */
SCENE_API uint32_t scene_fold_mesh_rows(const uint32_t* lids, uint32_t count, uint8_t* outFound,
                                        uint8_t* outHasMesh, uint8_t* outMesh) {
    if (!lids || !outFound || !outHasMesh || !outMesh || count == 0) return 0;
    return g_sceneManager.foldMeshRows(lids, count, outFound, outHasMesh, outMesh);
}

/* [M1-PF lane M 10-03] see SceneObjectManager::meshOwnerRank and the header. */
SCENE_API uint32_t scene_mesh_owner_rank(const uint8_t* uuids16, uint32_t n, const float camSl[3],
                                         uint32_t* outGroup, float* outDistSq, uint8_t* outIsAvatar) {
    if (!uuids16 || !camSl || !outGroup || !outDistSq || !outIsAvatar || n == 0) return 0;
    return g_sceneManager.meshOwnerRank(uuids16, n, camSl, outGroup, outDistSq, outIsAvatar);
}

/* ── M1: per-site _mutex census (see header). ── */
SCENE_API uint32_t scene_lock_site_set(uint32_t site) {
    const uint32_t prev = t_sclSite;
    t_sclSite = (site < (uint32_t)SCENE_LOCK_SITE_COUNT) ? site : (uint32_t)SCENE_LOCK_SITE_OTHER;
    return prev;
}

SCENE_API uint32_t scene_lock_acq_counts(uint64_t* out, uint32_t maxOut) {
    if (!out) return 0;
    const uint32_t n = (maxOut < (uint32_t)SCENE_LOCK_SITE_COUNT)
                     ? maxOut : (uint32_t)SCENE_LOCK_SITE_COUNT;
    for (uint32_t i = 0; i < n; i++) out[i] = g_sclAcq[i].load(std::memory_order_relaxed);
    return n;
}

/* ── H1: index-aligned batch fat hydrate (see header for the semantic gap this closes).
 * Zero-count is a legal no-op, NOT an error: PASS-B can legitimately have 0 candidates
 * on a fully-clean build, and returning early must not be confused with a miss. ── */
SCENE_API uint32_t scene_hydrate_batch_aligned(const uint32_t* ids, uint32_t count,
                                                CSceneObject* out, uint8_t* found) {
    if (!ids || !out || count == 0) return 0;
    return g_sceneManager.hydrateBatchAligned(ids, count, out, found);
}

SCENE_API uint32_t scene_get_nearby_slim(float camX, float camY, float camZ,
                                          float drawDist, SlimObj* outSlim,
                                          uint32_t maxOut, CSceneObject* oracleFullBuf) {
    if (!outSlim || maxOut == 0) return 0;
    return g_sceneManager.getNearbySlim(camX, camY, camZ, drawDist,
                                        outSlim, maxOut, oracleFullBuf);
}

SCENE_API uint32_t scene_get_objects_slim_batch(const uint32_t* ids, uint32_t count,
                                                 SlimObj* outSlim, uint32_t maxOut) {
    if (!ids || !outSlim || count == 0 || maxOut == 0) return 0;
    return g_sceneManager.getObjectsSlimBatch(ids, count, outSlim, maxOut);
}

SCENE_API uint32_t scene_sizeof_avatar_root(void) {
    return (uint32_t)sizeof(CAvatarRoot);
}

SCENE_API uint64_t scene_avatar_parents(const uint32_t* lids, uint32_t n,
                                        CAvatarRoot* out, uint64_t* transformGenOut) {
    if (!lids || !out || n == 0) {
        if (transformGenOut) *transformGenOut = 0;
        return 0;
    }
    uint64_t tg = 0;
    uint64_t g = g_sceneManager.getAvatarParents(lids, n, out, tg);
    if (transformGenOut) *transformGenOut = tg;
    return g;
}

SCENE_API uint64_t scene_object_material_fps(const uint32_t* lids,
                                             const uint64_t* lodTiers, uint32_t n,
                                             uint64_t* outFps, uint8_t* outFound) {
    if (!lids || !lodTiers || !outFps || !outFound || n == 0) return 0;
    return g_sceneManager.getMaterialFps(lids, lodTiers, n, outFps, outFound);
}

SCENE_API uint64_t scene_object_texsigs(const uint32_t* lids, uint32_t n,
                                        uint64_t* outSigs, uint8_t* outFound) {
    if (!lids || !outSigs || !outFound || n == 0) return 0;
    return g_sceneManager.getTexSigs(lids, n, outSigs, outFound);
}

SCENE_API uint64_t scene_referenced_asset_uuids(const uint32_t* lids, uint32_t n,
                                                uint8_t* outTex, uint32_t maxTex, uint16_t* texCounts,
                                                uint8_t* outMat, uint32_t maxMat, uint16_t* matCounts,
                                                uint32_t* totalTex, uint32_t* totalMat) {
    if (totalTex) *totalTex = 0;
    if (totalMat) *totalMat = 0;
    if (!lids || !outTex || !texCounts || !outMat || !matCounts || n == 0) return 0;
    return g_sceneManager.getReferencedAssetUuids(lids, n, outTex, maxTex, texCounts,
                                                  outMat, maxMat, matCounts, totalTex, totalMat);
}

SCENE_API uint32_t scene_legacy_reference_native(float x,float y,float z,uint32_t depth,
    const void** output,uint64_t* work) {
    if(!output||!work)return UINT32_MAX;
    try {
        const LegacyRefs::Delta* result=nullptr;LegacyRefs::Work stats{};
        const auto n=g_sceneManager.legacyReferenceNativeAdvance(x,y,z,depth,&result,&stats);
        *output=result;std::memcpy(work,&stats,sizeof(stats));return n;
    } catch(const std::exception& e) {
        std::fprintf(stderr,"[LEGACY-NATIVE-REFUSED] %s\n",e.what());*output=nullptr;return UINT32_MAX;
    }
}
SCENE_API uint64_t scene_referenced_asset_uuids_legacy(const uint32_t* lids,uint32_t n,
    uint8_t* outTex,uint32_t maxTex,uint16_t* texCounts,
    uint8_t* outMat,uint32_t maxMat,uint16_t* matCounts,
    uint32_t* totalTex,uint32_t* totalMat,uint16_t* legacyCounts) {
    return g_sceneManager.getReferencedAssetUuids(lids,n,outTex,maxTex,texCounts,
        outMat,maxMat,matCounts,totalTex,totalMat,legacyCounts);
}

SCENE_API uint32_t scene_legacy_reference_cache(const void* updates,uint32_t n,uint32_t reset) {
    try {g_sceneManager.legacyReferenceCache(static_cast<const LegacyRefs::CacheUpdate*>(updates),n,reset!=0);return 1;}
    catch(const std::exception& e){std::fprintf(stderr,"[LEGACY-REF-REFUSED] %s\n",e.what());return 0;}
}
SCENE_API uint32_t scene_legacy_reference_candidates(uint8_t* out,uint32_t capacity) {
    try{return g_sceneManager.legacyReferenceCandidates(out,capacity);}
    catch(const std::exception& e){std::fprintf(stderr,"[LEGACY-REF-REFUSED] %s\n",e.what());return UINT32_MAX;}
}
SCENE_API uint32_t scene_legacy_reference_advance(const void* rows,uint32_t n,
    const uint32_t* removed,uint32_t nr,float x,float y,float z,uint32_t depth,
    const void* oracle,uint32_t no,uint32_t flags,const void** output,uint64_t* work) {
    // C++ failures never unwind through GHC's unsafe FFI.
    try {
        const LegacyRefs::Delta* result=nullptr;
        LegacyRefs::Work stats;
        const auto count=g_sceneManager.legacyReferenceAdvance(
            static_cast<const LegacyRefs::Object*>(rows),n,removed,nr,x,y,z,depth,
            static_cast<const LegacyRefs::OldRow*>(oracle),no,flags,&result,&stats);
        *output=result;std::memcpy(work,&stats,sizeof(stats));return count;
    } catch(const std::exception& error) {
        std::fprintf(stderr,"[LEGACY-REF-REFUSED] %s\n",error.what());
        *output=nullptr;return UINT32_MAX;
    }
}
SCENE_API uint32_t scene_legacy_material_refs(const uint32_t* lids,const float* d2,
    const float* radius,uint32_t n,uint8_t* out,uint32_t capacity) {
    if(!lids||!d2||!radius||!out||!capacity)return 0;
    return g_sceneManager.legacyMaterialRefs(lids,d2,radius,n,out,capacity);
}
SCENE_API void scene_set_legacy_texture_maps(const uint8_t id[16],const uint8_t normal[16],
    const uint8_t specular[16]) {
    if(id&&normal&&specular)g_sceneManager.setLegacyTextureMaps(id,normal,specular);
}
SCENE_API void scene_remove_legacy_texture_maps(const uint8_t id[16]) {
    if(id)g_sceneManager.removeLegacyTextureMaps(id);
}

SCENE_API uint64_t scene_visible_material_uuids(const uint32_t* lids, uint32_t n,
                                                uint8_t* outMat, uint32_t maxOut,
                                                uint32_t* total, uint32_t* missing,
                                                uint64_t* setDigest) {
    if (total) *total = 0;
    if (missing) *missing = n;
    if (setDigest) *setDigest = 0;
    if (!lids || !outMat || !total || !missing || !setDigest || n == 0 || maxOut == 0) return 0;
    return g_sceneManager.getVisibleMaterialUuids(lids, n, outMat, maxOut, total, missing, setDigest);
}

/* [JOURNALFIX] see SceneObjectManager::fanReadyOwners. */
SCENE_API uint32_t scene_fan_ready_owners(const uint8_t* texUuids, uint32_t nTex,
                                          const uint8_t* meshUuids, uint32_t nMesh,
                                          const uint8_t* matUuids, uint32_t nMat,
                                          uint32_t* outLids, uint32_t maxOut,
                                          uint32_t* outTotal) {
    return g_sceneManager.fanReadyOwners(texUuids, nTex, meshUuids, nMesh,
                                         matUuids, nMat, outLids, maxOut, outTotal);
}

// Stops at the first excess owner: bounded seen set; outTotal is a lower bound.
SCENE_API uint32_t scene_fan_ready_owners_bounded(const uint8_t* texUuids, uint32_t nTex,
                                          const uint8_t* meshUuids, uint32_t nMesh,
                                          const uint8_t* matUuids, uint32_t nMat,
                                          uint32_t* outLids, uint32_t maxOut,
                                          uint32_t* outTotal) {
    return g_sceneManager.fanReadyOwners(texUuids, nTex, meshUuids, nMesh,
                                         matUuids, nMat, outLids, maxOut, outTotal, true);
}

SCENE_API uint32_t scene_get_avatars(CSceneObject* outBuf, uint32_t maxOut) {
    if (!outBuf || maxOut == 0) return 0;
    return g_sceneManager.getAvatars(outBuf, maxOut);
}

SCENE_API uint32_t scene_avatar_wait_snapshot(CSceneObject* avatars, uint32_t avatarCap,
        CAvatarWaitPart* parts, uint32_t partCap, uint32_t* avatarCount, uint32_t* partCount) {
    if (!avatarCount || !partCount || (!avatars && avatarCap) || (!parts && partCap)) return 1;
    return g_sceneManager.avatarWaitSnapshot(avatars, avatarCap, parts, partCap, *avatarCount, *partCount);
}

SCENE_API uint8_t scene_avatar_wait_parts_of(uint32_t avatarLid, CSceneObject* avatarOut, CAvatarWaitPart* parts,
        uint32_t partCap, uint32_t* partCount, uint32_t* errors) {
    if (!partCount || !errors || (!parts && partCap)) return 0;
    return g_sceneManager.avatarWaitPartsOf(avatarLid, avatarOut, parts, partCap, *partCount, *errors);
}

SCENE_API uint32_t scene_filter_present_avatars(uint32_t* lids, uint32_t n) {
    if (!lids || n == 0) return 0;
    return g_sceneManager.filterPresentAvatars(lids, n);
}

SCENE_API uint32_t scene_present_avatar_pairs(const uint8_t* uuids, const uint32_t* lids, uint32_t n, uint8_t* keep) {
    if (!keep || n == 0) return 0;
    if (!uuids || !lids) { std::memset(keep, 0, n); return 0; }
    return g_sceneManager.presentAvatarPairs(uuids, lids, n, keep);
}

SCENE_API void scene_avatar_range_batch(const uint32_t* lids, uint32_t n, float camX, float camY, float camZ,
                                        float drawDist, uint8_t* out, float* dist, float* reach) {
    if (!lids || !out || !dist || !reach || n == 0) return;
    g_sceneManager.avatarRangeBatch(lids, n, camX, camY, camZ, drawDist, out, dist, reach);
}

SCENE_API uint32_t scene_get_children(uint32_t parentLid,
                                      CSceneObject* outBuf, uint32_t maxOut) {
    if (!outBuf || maxOut == 0) return 0;
    return g_sceneManager.getChildren(parentLid, outBuf, maxOut);
}

SCENE_API uint8_t scene_get_changes_since(uint64_t sinceGen,
                                           uint32_t* addedBuf, uint32_t* removedBuf,
                                           uint32_t maxPerType,
                                           uint32_t* nAdded, uint32_t* nRemoved) {
    if (!addedBuf || !removedBuf || !nAdded || !nRemoved || maxPerType == 0) return 0;
    uint32_t a = 0, r = 0;
    bool ok = g_sceneManager.getChangesSince(sinceGen, addedBuf, removedBuf, maxPerType, a, r);
    *nAdded = a;
    *nRemoved = r;
    return ok ? 1 : 0;
}

/* R1 (scSnap) — seq-ordered journal-window drains. R1 diagnostics / R2 prerequisite;
 * no per-frame consumer yet. See journalDrain/xformDrain for the F2/F8 contract and
 * the DRAIN_* return codes (1=OK, 0=cap-refused, 2=epoch-refused, 3=overflow). */
SCENE_API uint8_t scene_journal_drain(uint64_t sinceOrd, uint64_t sinceEpoch,
                                      uint32_t cap,
                                      uint64_t* outSeq, uint32_t* outLid,
                                      uint8_t* outAction, uint32_t* nOut,
                                      uint64_t* pushedNow, uint64_t* epochNow) {
    return g_sceneManager.journalDrain(sinceOrd, sinceEpoch, cap,
                                       outSeq, outLid, outAction, nOut,
                                       pushedNow, epochNow);
}

SCENE_API uint8_t scene_xform_drain(uint64_t sinceOrd, uint64_t sinceEpoch,
                                    uint32_t cap,
                                    uint64_t* outSeq, uint32_t* outLid,
                                    uint32_t* nOut,
                                    uint64_t* pushedNow, uint64_t* epochNow) {
    return g_sceneManager.xformDrain(sinceOrd, sinceEpoch, cap,
                                     outSeq, outLid, nOut,
                                     pushedNow, epochNow);
}

/* R2 (scSnap): the persistent incremental snapshot. See SceneObjectManager::
 * snapshotAdvance for the phase skeleton, rails and PIN classes. */
static_assert(sizeof(CSceneSnapMeta) == 132, "CSceneSnapMeta packed size must be 132 (Haskell Storable mirrors it)");

SCENE_API uint32_t scene_sizeof_snap_meta(void) {
    return (uint32_t)sizeof(CSceneSnapMeta);
}

SCENE_API uint8_t scene_snapshot_advance(float camX, float camY, float camZ, float drawDist,
                                         uint8_t forceFull, uint8_t slimObjects,
                                         const uint32_t* hudFullLids, uint32_t hudFullCount,
                                         CSceneObject* outRows, uint8_t* outKinds, uint32_t rowCap,
                                         uint32_t* outRemoved, uint32_t removeCap,
                                         CSceneObject* oracleRows, uint32_t oracleCap,
                                         CSceneSnapMeta* meta) {
    return g_sceneManager.snapshotAdvance(camX, camY, camZ, drawDist,
                                          forceFull != 0, slimObjects != 0,
                                          hudFullLids, hudFullCount,
                                          outRows, outKinds, rowCap,
                                          outRemoved, removeCap,
                                          oracleRows, oracleCap, meta);
}

SCENE_API uint32_t scene_snapshot_counters(uint64_t* out, uint32_t maxOut) {
    if (!out) return 0;
    const uint32_t n = maxOut < (uint32_t)SCSNAP_COUNT ? maxOut : (uint32_t)SCSNAP_COUNT;
    for (uint32_t i = 0; i < n; ++i) out[i] = scsnap::g_scsnapCnt[i];
    return n;
}

SCENE_API void scene_snapshot_set_seam_hook(void (*fn)(void)) {
    scsnap::g_seamHook = fn;
}

/* L2-R2: the sharded palPre + spinner lanes. Null-guards mirror the sibling
 * batch accessors — a missing required buffer returns 0 (== "no answer"), which
 * the Haskell caller treats as the recovery path and falls back to the fold. */
SCENE_API uint64_t scene_worker_lanes(const uint32_t* rootLids, uint32_t nRoots,
                                      const uint32_t* visLids, uint32_t nVis,
                                      uint32_t* outSpinLids, uint32_t maxSpin,
                                      uint32_t* outSpinTotal,
                                      uint32_t* outAvParent,
                                      uint32_t* outAttach, uint32_t maxAttach,
                                      uint32_t* outAttachTotal,
                                      uint64_t* structGenOut) {
    /* nRoots MAY be 0 (a bundle with no spinning objects is legitimate and its
     * answer is the empty list) - unlike R2, where nNb==0 meant "no universe"
     * and had to refuse. nVis==0 with nRoots==0 is the genuinely empty call. */
    if (!outSpinLids || !outSpinTotal) return 0;
    if (nRoots > 0 && !rootLids) return 0;
    if (nVis > 0 && (!visLids || !outAvParent)) return 0;
    if (nRoots == 0 && nVis == 0) return 0;
    uint64_t sg = 0;
    uint64_t g = g_sceneManager.workerLanes(rootLids, nRoots, visLids, nVis,
                                            outSpinLids, maxSpin, outSpinTotal,
                                            outAvParent, outAttach, maxAttach,
                                            outAttachTotal, sg);
    if (structGenOut) *structGenOut = sg;
    return g;
}

SCENE_API void scene_worker_lanes_perf(double* outMs, uint32_t nMs,
                                       uint64_t* calls, uint32_t reset) {
    std::lock_guard<std::mutex> lg(g_lanePerfMu);
    const double v[4] = { g_laneSnapMs, g_laneMirMs, g_laneParMs, g_laneCompactMs };
    if (outMs) for (uint32_t i = 0; i < nMs && i < 4; ++i) outMs[i] = v[i];
    if (calls) *calls = g_laneCalls;
    if (reset) {
        g_laneSnapMs = 0.0; g_laneMirMs = 0.0;
        g_laneParMs  = 0.0; g_laneCompactMs = 0.0; g_laneCalls = 0;
    }
}

SCENE_API uint32_t scene_worker_lanes_census(uint64_t* out, uint32_t maxOut,
                                             uint32_t reset) {
    std::lock_guard<std::mutex> mg(g_laneMu);
    const uint64_t v[16] = {
        g_mirRebuildCold, g_mirRebuildGen, g_mirReuse,
        g_mirDropEmpty,   g_mirDropClear,
        g_mirOraChk,      g_mirOraMism,
        g_mirOraEditSum,  g_mirOraEditN,
        g_mirRootMiss,    g_mirVisMiss.load(std::memory_order_relaxed), g_mirAttOrphan,
        (uint64_t)g_laneMir.n, g_mirBfsNodes, g_mirDepthMax,
        (uint64_t)(laneMirNeg() ? 1 : 0)
    };
    uint32_t n = maxOut < 16 ? maxOut : 16;
    if (out) for (uint32_t i = 0; i < n; ++i) out[i] = v[i];
    if (reset) {
        g_mirRebuildCold = 0; g_mirRebuildGen = 0; g_mirReuse = 0;
        g_mirDropEmpty = 0;   g_mirDropClear = 0;
        g_mirOraChk = 0;      g_mirOraMism = 0;
        g_mirOraEditSum = 0;  g_mirOraEditN = 0;
        g_mirRootMiss = 0;    g_mirAttOrphan = 0;
        g_mirVisMiss.store(0, std::memory_order_relaxed);
    }
    return n;
}

} /* extern "C" */

void scene_evict_snapshot(const std::vector<uint32_t>& lids,const std::vector<uint32_t>& self,
    uint32_t root,bool due,bool bfs,bool alsoParents,EvictSceneSnapshot& out) {
    g_sceneManager.evictSnapshot(lids,self,root,due,bfs,alsoParents,out);
}

// Internal native reflection producer: complete loaded scene, independent of
// primary camera membership. Lock is released before geometry/material work.
bool reflectionSceneSnapshot(CSceneObject* out, uint32_t capacity, uint32_t& count,
                             uint64_t& generation, uint64_t& transforms) {
    return g_sceneManager.reflectionSnapshot(out, capacity, count, generation, transforms);
}
