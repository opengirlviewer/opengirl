// s2g_prod.cpp — [S2G-ES v1] PRODUCTION eval+solve on the GPU (SHADOW-FIRST).
//
// _S2G_PRODUCTION_DESIGN_2026-07-07.md, stages ES.0 + ES.1 + ES.2.
//
//   ES.0 — Layer-1-only selector: S2G_ProdSelectOnly (anim_solve.cpp) fills ONLY
//          the discrete per-joint winner table (no curve-sample/nlerp float work);
//          the CPU S1e full eval+solve stays authoritative in v1 shadow-first, so
//          ES.0 lands as the code path READY for the authoritative flip, exercised
//          here by the production feed.
//   ES.1 — device residency: skeleton -> device SSBO (uploaded once from the S0
//          store); anim keyframe blobs -> a DEVICE-LOCAL byte-capped LRU (64 MB,
//          free-list allocator, staging-upload per new blob, evict-LRU by bytes
//          with a MAX_FRAMES_IN_FLIGHT eviction guard so an in-flight frame's blob
//          is never reclaimed); per-avatar sel/dist/ovr + the dispatch table are
//          per-FIF host-visible coherent SSBOs, rewritten each frame.
//   ES.2 — batched dispatch: ONE vkCmdDispatch for all fed avatars, recorded on the
//          frame command buffer immediately before recordSkinnedSSBOUpload. Grid is
//          flattened (gid -> avatarIdx=gid/159, jointIdx=gid%159, local_size_x=64).
//          The shader (anim_unit_batch.comp) writes COL-MAJOR into a device-local
//          SCRATCH buffer sized like the palette region (NOT the real _jointSSBO).
//          The CPU stays authoritative; the oracle deferred-reads a round-robin
//          sample of scratch slots (2-frame-old fence, no render-loop stall) and
//          Frobenius-compares vs the CPU-authoritative slot.worldMats (mapping the
//          col-major GPU element (r,c) at c*4+r against the row-major CPU ref r*4+c).
//
// FLAG: OPENGIRL_S2G — device-conditional default (dGPU ON = the shadow-first
// machinery runs; integrated OFF; env =1/=0 overrides). Independent of the
// prototype's OPENGIRL_S2G_SHADOW. Ship path byte-identical when it resolves OFF:
// every entry point early-returns and no GPU resource is allocated.
//
// Follows the p0_probe / s2g_shadow compute-pipeline + timestamp + fail-soft .spv
// pre-check patterns.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "s2g_prod.h"
#include "vk_context.h"
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)
#include "renderer_api.h"   // Renderer_SkeletonEcho (S0 store echo)

#include <cstdio>
#include <cstdlib>
#include <cstdint>
#include <cstring>
#include <cmath>
#include <fstream>
#include <vector>
#include <algorithm>
#include <unordered_map>
#include <unordered_set>

#include <chrono>               // S2GMEMCPY PROF: TSC<->wall calibration. Deliberately NOT
                                // <windows.h> -- this TU uses std::max, and windows.h's
                                // function-like max() macro would break it.

namespace {

constexpr uint32_t kBones       = 159u;
constexpr uint32_t kDistFloats  = kBones * 3u * 2u;              // 954
constexpr uint32_t kMatFloats   = kBones * 16u;                  // 2544 per avatar
constexpr uint32_t kMaxFed      = 128u;                          // fed-avatar cap / frame
constexpr uint32_t kSample      = 8u;                            // round-robin compare cap / frame
constexpr uint32_t kWindow      = 240u;                          // [S2G-V1] print cadence
constexpr uint32_t kLocalSizeX  = 64u;                           // must match anim_unit_batch.comp
// FIF-arm audit 2026-07-30: was the literal 2u with the constant named only in this
// trailing comment. It sizes ~20 per-frame arrays below AND gates two early-outs
// (`if (fif >= kFif) return;`), so at clock=3 it would not have crashed — the entire
// s2g path would have silently no-op'd on every third frame. A coverage hole that
// presents as intermittent missing shadow work, which is worse than a crash.
constexpr uint32_t kFif         = (uint32_t)kEngineFramesInFlight;  // MAX_FRAMES_IN_FLIGHT
// Fix R (2026-09-15): +128 floats = the 32-slot collision-volume rest-rotation
// quaternion table (w,x,y,z), appended after cvScale. Layout must match
// SkeletonBuf in shaders/anim_unit.comp + anim_unit_batch.comp.
constexpr uint32_t kSkelBytes   = (256u + 768u + 96u + 128u) * 4u;  // 4992
constexpr uint32_t kBlobBytes   = 64u * 1024u * 1024u;           // 64 MB device blob LRU
constexpr uint32_t kBlobStaging = 16u * 1024u * 1024u;           // per-FIF staging ring
constexpr uint32_t kNoOffset    = 0xFFFFFFFFu;
// FIF-arm 2026-07-30: the echo converges the fif that this frame does NOT own. At
// depth 2 that was spelled `1u - fif`; the general form is the next slot round the
// clock, which is identical at kFif==2 and safe at any depth.
static inline uint32_t kEchoOtherFif(uint32_t fif) { return (fif + 1u) % kFif; }
constexpr uint32_t kSampleEs3Def   = 4u;    // ES.3b: Layer-2 sampled avatars per sampling frame
constexpr uint32_t kSampleEveryDef = 16u;   // ES.3b: sampling-frame cadence (240f window => ~60 samples)
constexpr uint32_t kPetWatchMax    = 16u;   // [S2G-PET]: watched owners per frame (pets in view)
constexpr uint32_t kPetWinMax      = 32u;   // [S2G-PET]: distinct owners tracked per 240f window

// std430 mirror of struct GpuSel in anim_unit_batch.comp (32 bytes).
struct GpuSelC {
    int32_t  feedIdx;
    uint32_t rotWordOff;
    int32_t  numRot;
    uint32_t posWordOff;
    int32_t  numPos;
    uint32_t hasPos;
    float    t;
    uint32_t _pad;
};
// std430 mirror of struct Ovr (16 bytes) + DispatchEntry (16 bytes).
struct OvrC   { uint32_t has; float px, py, pz; };
struct TableC { uint32_t outBase, selBase, distBase, ovrBase; };

// 128-bit anim key (same shape as anim_solve.cpp).
struct Key { uint64_t hi, lo; };
struct KeyHash {
    size_t operator()(const Key& k) const {
        uint64_t h = k.hi * 1099511628211ull;
        h ^= (k.lo + 0x9e3779b97f4a7c15ull + (h << 6) + (h >> 2));
        return static_cast<size_t>(h);
    }
};
struct KeyEq { bool operator()(const Key& a, const Key& b) const { return a.hi == b.hi && a.lo == b.lo; } };

struct Buf { VkBuffer buf = VK_NULL_HANDLE; VkDeviceMemory mem = VK_NULL_HANDLE; void* map = nullptr; };

// ---- accumulated fed avatar (copied at feed time — slot ptrs are transient) ----
struct FedAvatar {
    uint64_t     hi, lo;
    uint32_t     paletteId;           // ES.2: resolves to the device _palResident slot
    bool         auth;                // ES.2: authoritative this frame (write _jointSSBO)
    bool         refValid;            // ES.3b: refWM copied this feed (oracle-sampled avatar)
    S2GJointSel  sel[kBones];
    float        refWM[kMatFloats];   // CPU-authoritative worldMats (row-major) = oracle ref;
                                      // ES.3b: valid ONLY when refValid (unsampled feeds skip the copy)
    float        dist[kDistFloats];
    int32_t      ovIdx[kBones];
    float        ovPos[kBones * 3];
    uint32_t     ovCount;
};

// ---- ES.3a echo cache entry (the FedAvatar-shaped inputs to re-dispatch, minus the
// device targeting; refWM retained ONLY for oracle-sampled entries, red-team F6). Keyed
// by paletteId, per fif. Armed ONLY on REAL authoritative dispatches; echo dispatches
// NEVER re-arm (red-team F3, load-bearing for perf + the hold-window convergence). ----
struct EchoEntry {
    S2GJointSel  sel[kBones];
    float        dist[kDistFloats];
    int32_t      ovIdx[kBones];
    float        ovPos[kBones * 3];
    uint32_t     ovCount;
    bool         refValid;            // refWM below is the ORIGINAL frame's oracle ref
    float        refWM[kMatFloats];   // valid ONLY when refValid (F6): ES.3a compare target
};

// ---- ES.3a echo deferred-oracle pending state (echo SCRATCH output vs original refWM) ----
struct EchoPending {
    bool     valid = false;
    uint32_t nSamples = 0;
    float    ref[kSample][kMatFloats] = {};
};

// ---- per-FIF deferred-oracle pending state ----
struct FifPending {
    bool     valid = false;
    uint32_t nFed = 0;
    uint32_t nSamples = 0;
    uint32_t sampleFed[kSample] = {};
    uint32_t cpuCk[kMaxFed] = {};
    float    ref[kSample][kMatFloats] = {};
    // [S2G-PET]: identity of each sample, recorded at sample time (true = a watched owner).
    uint64_t sampleHi[kSample] = {};
    uint64_t sampleLo[kSample] = {};
    bool     samplePet[kSample] = {};
};

// ---- module state ----
VulkanContext* g_ctx        = nullptr;
int            g_armed      = -1;      // -1 unknown, 0 off, 1 on (cached)
int            g_authLever  = -1;      // -1 unknown, 0 shadow (AUTH=0), 1 authoritative (cached)
float          g_eps        = 1.0e-5f;
bool           g_inited     = false;
bool           g_initFailed = false;
bool           g_didAuthWrite = false; // set per-frame in RecordDispatch (>=1 AUTH slot written)

// ES.3 levers (resolved once in S2G_Prod_Armed, default ON when armed — opt-out =0).
int            g_es3EchoShadow = -1;   // OPENGIRL_S2G_ES3_ECHO_SHADOW: 0 off, 1 on
int            g_es3Oracle     = -1;   // OPENGIRL_S2G_ES3_ORACLE: 0 off (every-feed refWM), 1 on (diet)
int            g_es3Flip       = -1;   // OPENGIRL_S2G_ES3 (ES.3c THE FLIP): 0 off (ES.2/3a), 1 on
uint32_t       g_es3SampleN    = kSampleEs3Def;    // OPENGIRL_S2G_SAMPLE_N   (<= kSample)
uint32_t       g_es3SampleEvery= kSampleEveryDef;  // OPENGIRL_S2G_SAMPLE_EVERY
uint32_t       g_es3RrCursor   = 0;    // ES.3b: rotating feed-index base for the sampled window

// ES.3c THE FLIP (Move A/B/C). g_es3Flip is the ONE lever; es3cActive() gates the mini
// lane / device echo / dirty-erase. es3EchoActive() gates the echo INFRA (buffers +
// PrepareEcho + the echo dispatch build) — active under EITHER the echo-shadow scaffolding
// OR the flip (the flip subsumes the shadow scaffolding; routing is decided by es3cActive
// inside RecordDispatch). All resolved by Armed().
// Shadow mutual exclusion (constraint #7): OPENGIRL_S2G_SHADOW=1 forces the full lane, so the
// ENTIRE ES.3c triad (mini / device echo / dirty-erase / probe-skip in FeedAvatar) defers to
// it — es3cActive() is false while the shadow diagnostic is armed. The echo INFRA still runs
// (routing to scratch = the ES.3a shadow echo, harmless beside the P2 shadow).
inline bool es3cActive()      { return g_es3Flip == 1 && g_authLever == 1 && !S2G_Shadow_Armed(); }
inline bool es3EchoActive()   { return (g_es3EchoShadow == 1 || g_es3Flip == 1) && g_authLever == 1; }
inline bool es3OracleActive() { return g_es3Oracle == 1 && g_authLever == 1; }

// ES.3c force-full one-shot set (F1 / restW hygiene): palette ids whose NEXT ProbeAuth must
// refuse (=> full CPU solve + both-FIF dirty). Populated by the echo blob-miss path and the
// exported S2G_Prod_ForceFullNext; consumed (erased) by ProbeAuth. Bounded by the same
// per-avatar EchoClear/TP-clear discipline as the echo cache.
std::unordered_set<uint32_t> g_forceFullNext;
// (es3FullSampleWouldSample is defined below, after g_fed / g_globalFrame.)

VkShaderModule        g_shader = VK_NULL_HANDLE;
VkDescriptorSetLayout g_dsl    = VK_NULL_HANDLE;
VkPipelineLayout      g_pl     = VK_NULL_HANDLE;
VkPipeline            g_pipe   = VK_NULL_HANDLE;
VkDescriptorPool      g_pool   = VK_NULL_HANDLE;
VkDescriptorSet       g_ds[kFif]      = {};
VkQueryPool           g_qpool[kFif]   = {};
bool                  g_haveTs = false;

Buf g_skelBuf, g_skelStaging, g_blobBuf;
Buf g_blobStaging[kFif];
Buf g_sel[kFif], g_dist[kFif], g_ovr[kFif], g_tbl[kFif], g_meta[kFif], g_out[kFif], g_readback[kFif];

// ES.3a echo batch SSBOs (dedicated index space so the echo dispatch can run beside the
// real device dispatch without index/buffer contention — the two share only the read-only
// skeleton + blob buffers). Echo OUTPUT is the v1 scratch g_out (free under the flip). A
// dedicated descriptor set g_dsEcho pins binding-5 to g_out (never re-pointed).
Buf g_echoSel[kFif], g_echoDist[kFif], g_echoOvr[kFif], g_echoTbl[kFif], g_echoMeta[kFif], g_echoReadback[kFif];
VkDescriptorSet g_dsEcho[kFif] = {};

// ES.3c: g_dsEcho binding-5 (OutBuf) starts pinned to g_out (v1 scratch, ES.3a shadow) and
// is re-pointed to the engine device _jointSSBO[fif] under the flip (device echo, Move B) —
// cached per-fif so the re-point only fires on a change (frame fence retired this fif first).
VkBuffer g_boundOutEcho[kFif] = {};

// ES.2: binding-5 (OutBuf) currently bound to g_ds[fif]. Switches between g_out[fif]
// (v1 scratch) and the engine device _jointSSBO[fif] (AUTH) — cached so the per-FIF
// descriptor is re-pointed only on a change (safe: the frame fence retired this fif's
// last submission before this frame records). VK_NULL_HANDLE = never bound yet.
VkBuffer g_boundOut[kFif] = {};

// Skeleton meta (echoed once).
bool     g_skelUploaded = false;
uint32_t g_cvBaseStart  = 133u;
uint32_t g_numCv        = 26u;

// Blob residency (device-local free-list LRU).
struct BlobRec { uint32_t offset; uint32_t size; uint64_t lastUsed; };
std::unordered_map<Key, BlobRec, KeyHash, KeyEq> g_resident;
struct FreeSpan { uint32_t offset; uint32_t size; };
std::vector<FreeSpan> g_freeSpans;       // coalesced, sorted by offset
uint64_t g_residentBytes = 0;
uint32_t g_evictions     = 0;
uint32_t g_stageUsed     = 0;            // per-frame blob-staging cursor (bytes)

// ===========================================================================
// S2GMEMCPY (2026-08-19) — the write-combined-memory access-pattern lane.
// Prereg: _S2GMEMCPY_PREREG_2026-08-19.md. Selected by _TXSPLIT_RESULT §9.
//
// WHY. Every buffer makeHost() allocates (:423) asks for HOST_VISIBLE|HOST_COHERENT
// and NOT HOST_CACHED, so on a discrete NVIDIA part it lands in the uncached
// WRITE-COMBINED system-memory type. WC memory is fast for exactly one access
// shape -- a long sequential streaming run -- and pathological for two:
//   (a) scattered / interleaved partial-line WRITES: each partially-filled WC
//       buffer eviction is its own bus transaction, and the `ensureBlobResident`
//       hash lookup sitting between consecutive selA[j] stores guarantees those
//       evictions happen;
//   (b) READS of any kind: the line is fetched and NOT retained, so N reads
//       inside one 64-byte line cost N transactions rather than one. The
//       Frobenius compare in harvestFif reads Gm[c*4+r] -- four distinct offsets
//       inside each 64-byte matrix -- which is the worst case of this.
// TXSPLIT measured the whole S2G_Prod_RecordDispatch span at 4.09 ms (67 av) /
// 4.66 ms (97 av): SUB-linear, i.e. ~18.9 us/avatar plus ~2.8 ms fixed per frame.
// A large fixed term is what the harvest reads predict (nSamples is capped at
// kSample and does not scale with the crowd) and what no per-avatar story does.
//
// THE FIX, one shape everywhere: assemble (or consume) in ordinary CACHEABLE
// memory and cross the WC boundary exactly once, sequentially.
//
// NOT in scope, deliberately: re-requesting HOST_CACHED for the three host-READ
// buffers. That is an allocation-policy change with a different failure surface
// and belongs in its own rung. This rung applies ONE mechanism.
//
// PIN: no change. Same thread (PIN_ENGINE, engine frame thread inside
// endFrameBody), same function, no vkCmd* reordered, PIN_SEQ untouched. The
// staging arrays below are single-threaded by that pin, which is why they can be
// file-scope statics shared between the real and the echo loop (they run
// sequentially inside one call).
//
// FLAG: OPENGIRL_S2G_MEMCPY, DEFAULT ON, "=0" opts out (project law: opt-OUT
// only). "=0" IS the A/B control arm -- same exe, same DLL, one env var.
// OPENGIRL_S2G_MEMCPY_SHADOW / _SABOTAGE / _PROF are default-OFF diagnostics.
// ===========================================================================
bool g_mcResolved = false;
bool g_mcLane     = true;    // OPENGIRL_S2G_MEMCPY          (default ON)
bool g_mcShadow   = false;   // OPENGIRL_S2G_MEMCPY_SHADOW   (byte-level oracle)
bool g_mcSab      = false;   // OPENGIRL_S2G_MEMCPY_SABOTAGE (proves the oracle fires)
bool g_mcProf     = false;   // OPENGIRL_S2G_MEMCPY_PROF     (per-site rdtsc attribution)

// Cached staging mirrors -- 7.6 KB of sel+ovr (L1-resident) + the tbl batch.
alignas(64) GpuSelC  g_stgSel[kBones];
alignas(64) OvrC     g_stgOvr[kBones];
alignas(64) TableC   g_stgTbl[kMaxFed];
// Cached scratch for the harvest READ side (S6/S7/S8).
alignas(64) uint32_t g_stgMeta[kMaxFed];
alignas(64) float    g_stgRb[(size_t)kSample * kMatFloats];
// Shadow-compare scratch (diagnostic path only; never touched when g_mcShadow==0).
alignas(64) GpuSelC  g_shdSelA[kBones],  g_shdSelB[kBones];
alignas(64) OvrC     g_shdOvrA[kBones],  g_shdOvrB[kBones];
alignas(64) float    g_shdDistA[kDistFloats], g_shdDistB[kDistFloats];

uint64_t g_shdEntities = 0, g_shdDivEntities = 0, g_shdDivBytes = 0, g_shdCkMism = 0, g_shdBmMism = 0;

// Per-site rdtsc accumulators (PROF only). Reset per [S2G-*] window.
uint64_t g_pfSel = 0, g_pfOvr = 0, g_pfDist = 0, g_pfCk = 0, g_pfFlush = 0, g_pfTbl = 0,
         g_pfHMeta = 0, g_pfHRb = 0, g_pfHEcho = 0;
uint64_t g_pfCalTsc = 0; int64_t g_pfCalNs = 0;    // TSC<->wall calibration anchor

inline int64_t wallNs() {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(
               std::chrono::steady_clock::now().time_since_epoch()).count();
}

inline uint64_t profTick() {
#if defined(__x86_64__) || defined(__i386__) || defined(_M_X64) || defined(_M_IX86)
    return __builtin_ia32_rdtsc();
#else
    return 0ull;
#endif
}
inline uint64_t profT() { return g_mcProf ? profTick() : 0ull; }
inline void     profAdd(uint64_t& acc, uint64_t t0) { if (g_mcProf) acc += profTick() - t0; }

inline bool mcEnvOn(const char* name) {
    const char* e = og_getenv(name);
    return e && e[0] == '1' && e[1] == '\0';
}
void memcpyResolve() {
    if (g_mcResolved) return;
    g_mcResolved = true;
    const char* e = og_getenv("OPENGIRL_S2G_MEMCPY");
    g_mcLane   = !(e && e[0] == '0' && e[1] == '\0');       // opt-OUT
    g_mcShadow = mcEnvOn("OPENGIRL_S2G_MEMCPY_SHADOW");
    g_mcSab    = mcEnvOn("OPENGIRL_S2G_MEMCPY_SABOTAGE");
    g_mcProf   = mcEnvOn("OPENGIRL_S2G_MEMCPY_PROF");
    g_pfCalNs  = wallNs();
    g_pfCalTsc = profTick();
    fprintf(stdout, "[S2G-MEMCPY] lane=%u shadow=%u sabotage=%u prof=%u\n",
            g_mcLane ? 1u : 0u, g_mcShadow ? 1u : 0u, g_mcSab ? 1u : 0u, g_mcProf ? 1u : 0u);
    fflush(stdout);
}

// Count differing BYTES between two cached snapshots (never reads WC memory).
inline uint64_t shdDiffBytes(const void* a, const void* b, size_t n) {
    if (std::memcmp(a, b, n) == 0) return 0;                 // fast path
    const uint8_t* pa = static_cast<const uint8_t*>(a);
    const uint8_t* pb = static_cast<const uint8_t*>(b);
    uint64_t d = 0;
    for (size_t i = 0; i < n; ++i) if (pa[i] != pb[i]) ++d;
    return d;
}

// ---- S2GMEMCPY S1: the dispatch table ------------------------------------
// Staged into g_stgTbl and flushed as ONE prefix run. In shadow mode the in-loop
// write still lays the OLD path's bytes down first so the flush can be compared
// against them (same snapshot -> poison -> rewrite -> memcmp discipline as
// emitEntry). g_stgTbl is reused by the real loop and then the echo loop; that is
// safe because the real flush happens before the echo block, single-threaded.
alignas(64) TableC g_shdTblA[kMaxFed], g_shdTblB[kMaxFed];

inline void stageTbl(uint32_t idx, const TableC& v, TableC* mapDst) {
    g_stgTbl[idx] = v;
    if (!g_mcLane || g_mcShadow) mapDst[idx] = v;    // OLD path: straight to WC, in-loop
}
void flushTbl(TableC* mapDst, uint32_t n) {
    if (n == 0) return;
    const size_t bytes = (size_t)n * sizeof(TableC);
    if (g_mcShadow) {
        std::memcpy(g_shdTblA, mapDst, bytes);
        std::memset(mapDst, 0xCD, bytes);
        std::memcpy(mapDst, g_stgTbl, bytes);
        std::memcpy(g_shdTblB, mapDst, bytes);
        const uint64_t dv = shdDiffBytes(g_shdTblA, g_shdTblB, bytes);
        if (dv) { g_shdDivBytes += dv; ++g_shdDivEntities; }
        return;
    }
    if (!g_mcLane) return;                            // already written in-loop
    const uint64_t tt = profT();
    std::memcpy(mapDst, g_stgTbl, bytes);
    profAdd(g_pfTbl, tt);
}

// Fed accumulation + round-robin + frame clock.
} // namespace
struct S2GProdFrameFeed::Impl {
    std::vector<FedAvatar> fed;
    std::vector<uint32_t> echoQueued;
    uint32_t es3FrameSampled = 0;
    bool probeSample = false;
    uint32_t miniMism = 0;
    uint32_t miniRows = 0;
    float miniMaxDiff = 0.0f;
    // [S2G-PET] witness, NOT part of S2G_Prod_FrameFeedHash (report-only): this frame's watch
    // set (copied from g_petWatchCaller) and which watched owners anim_solve handed to the feed.
    std::vector<std::pair<uint64_t, uint64_t>> petWatch;
    uint8_t petSolved[kPetWatchMax] = {};
};
namespace {
S2GProdFrameFeed::Impl g_callerFeed;
thread_local S2GProdFrameFeed::Impl* g_activeFeed = nullptr;
inline S2GProdFrameFeed::Impl& frameFeed() { return g_activeFeed ? *g_activeFeed : g_callerFeed; }
inline std::vector<FedAvatar>& fed() { return frameFeed().fed; }
inline std::vector<uint32_t>& echoQueued() { return frameFeed().echoQueued; }

// Harness-only capacity reducer for C2 instrument power. It is cached once,
// cannot exceed the production cap, and changes no allocation or public ABI.
inline uint32_t effectiveMaxFed() {
    static const uint32_t cap = [] {
        const char* e = og_getenv("OPENGIRL_S2G_TEST_MAX_FED");
        if (!e || !*e) return kMaxFed;
        char* end = nullptr;
        const unsigned long v = std::strtoul(e, &end, 10);
        if (end == e || *end != '\0' || v < 1ul || v > (unsigned long)kMaxFed)
            return kMaxFed;
        std::fprintf(stdout, "[PALFRAME-CHUNK] harness effectiveS2gFeedCap=%lu realCap=%u\n",
                     v, kMaxFed);
        std::fflush(stdout);
        return (uint32_t)v;
    }();
    return cap;
}
FifPending g_pending[kFif];
uint32_t   g_rrCursor    = 0;
uint64_t   g_globalFrame = 0;

// [S2G-PET] witness state. g_petWatchCaller is written by S2G_Prod_PetWatchSet on the feed side
// (render thread, the same thread as every FeedAvatar) and copied into the caller feed each
// frame. The window table below lives on the record side (RecordDispatch / harvestFif /
// maybePrintWindow) like every other g_acc* counter; it only ever sees the detached snapshot.
std::vector<std::pair<uint64_t, uint64_t>> g_petWatchCaller;
struct PetAcc {
    uint64_t hi = 0, lo = 0;
    uint32_t frames = 0;    // frames this owner was watched
    uint32_t solved = 0;    // ... and anim_solve handed it to the S2G feed decision
    uint32_t fed = 0;       // ... and S2G accepted its feed
    uint32_t disp = 0;      // ... and it was dispatched (drawn: its device slot resolved)
    uint32_t sampled = 0;   // Frobenius samples of this owner (harvest side)
    uint64_t within = 0, mats = 0;
};
PetAcc   g_accPet[kPetWinMax];
uint32_t g_accPetN        = 0;
uint32_t g_accPetFrames   = 0;  // frames in this window with a non-empty watch set
uint32_t g_accPetOverflow = 0;  // owner-frames dropped because the window table was full

PetAcc* petAcc(uint64_t hi, uint64_t lo, bool add) {
    for (uint32_t i = 0; i < g_accPetN; ++i)
        if (g_accPet[i].hi == hi && g_accPet[i].lo == lo) return &g_accPet[i];
    if (!add) return nullptr;
    if (g_accPetN >= kPetWinMax) { ++g_accPetOverflow; return nullptr; }
    PetAcc& a = g_accPet[g_accPetN++];
    a = PetAcc{};
    a.hi = hi; a.lo = lo;
    return &a;
}

inline bool petWatched(const S2GProdFrameFeed::Impl& f, uint64_t hi, uint64_t lo) {
    for (const auto& w : f.petWatch) if (w.first == hi && w.second == lo) return true;
    return false;
}

// Record side, top of RecordDispatch (before every early return): fold this snapshot's watch
// set. solved = anim_solve's mark; fed = an accepted FedAvatar with that id (O(W x nFed), only
// when the watch set is non-empty: ~4 pets x <=128 feeds).
void petFoldFrame() {
    const S2GProdFrameFeed::Impl& f = frameFeed();
    if (f.petWatch.empty()) return;
    ++g_accPetFrames;
    for (size_t i = 0; i < f.petWatch.size(); ++i) {
        PetAcc* a = petAcc(f.petWatch[i].first, f.petWatch[i].second, true);
        if (!a) continue;
        ++a->frames;
        if (i < kPetWatchMax && f.petSolved[i]) ++a->solved;
        for (const FedAvatar& fa : f.fed)
            if (fa.hi == a->hi && fa.lo == a->lo) { ++a->fed; break; }
    }
}

// Record side, sample time: remember whose matrices this readback slot holds.
inline void petMarkSample(FifPending& pend, uint32_t s, const FedAvatar& fa) {
    pend.sampleHi[s]  = fa.hi;
    pend.sampleLo[s]  = fa.lo;
    pend.samplePet[s] = !frameFeed().petWatch.empty() && petWatched(frameFeed(), fa.hi, fa.lo);
}

// Record side, inside maybePrintWindow beside [S2G-AUTH]. Silent when no frame of the window had
// a watch set (no pets = no line). owner8 = the first 8 hex digits of the UUID = (hi >> 32), the
// same hi/lo convention as the [S2G-ES3] divergence print (%016llx%016llx = hi then lo).
void petPrintWindow() {
    if (g_accPetFrames == 0) return;
    uint32_t watch = 0, solvedO = 0, fedO = 0, dispO = 0, sampledO = 0;
    uint64_t within = 0, mats = 0;
    char unfed[kPetWinMax * 9 + 1] = {}, unsolved[kPetWinMax * 9 + 1] = {};
    uint32_t nUnfed = 0, nUnsolved = 0;
    size_t uf = 0, us = 0;
    for (uint32_t i = 0; i < g_accPetN; ++i) {
        const PetAcc& a = g_accPet[i];
        if (a.frames == 0) continue;               // a harvest-only entry (window rolled over)
        ++watch;
        if (a.solved)  ++solvedO;
        if (a.fed)     ++fedO;
        if (a.disp)    ++dispO;
        if (a.sampled) ++sampledO;
        within += a.within; mats += a.mats;
        const unsigned o8 = (unsigned)(a.hi >> 32);
        if (a.fed == 0) {
            ++nUnfed;
            uf += (size_t)snprintf(unfed + uf, sizeof(unfed) - uf, "%s%08x", uf ? "," : "", o8);
        }
        if (a.solved == 0) {
            ++nUnsolved;
            us += (size_t)snprintf(unsolved + us, sizeof(unsolved) - us, "%s%08x", us ? "," : "", o8);
        }
    }
    const double pct = mats > 0 ? (100.0 * (double)within / (double)mats) : 0.0;
    fprintf(stdout,
        "[S2G-PET] window=%uf petFrames=%u watch=%u solvedOwners=%u fedOwners=%u dispOwners=%u sampledOwners=%u "
        "petMatsCompared=%llu petWithinBand=%.3f%% unfed=%u[%s] unsolved=%u[%s] overflow=%u\n",
        kWindow, g_accPetFrames, watch, solvedO, fedO, dispO, sampledO,
        (unsigned long long)mats, pct, nUnfed, unfed, nUnsolved, unsolved, g_accPetOverflow);
}

// ES.3c oracle-sample predicate (read-only; the commit ++g_es3FrameSampled happens in the
// FeedAvatar that follows a TRUE probe). Under the flip the sampled subset is a BOUNDED
// rotating window INDEPENDENT of the refWM-diet flag: only a full-solve avatar can produce a
// full refWM, so the sampled set == the full-solve set == the mini-vs-full compare set.
inline bool es3FullSampleWouldSample() {
    const uint32_t feedIdx = (uint32_t)fed().size();   // index the pending feed will take
    return (g_globalFrame % (uint64_t)g_es3SampleEvery) == 0u
        && frameFeed().es3FrameSampled < g_es3SampleN
        && feedIdx >= g_es3RrCursor;
}

// ES.3a echo cache (per fif, keyed by paletteId) + this-frame's queued echo pids (built
// by PrepareEcho, consumed+erased by RecordDispatch) + the echo deferred oracle ring.
std::unordered_map<uint32_t, EchoEntry> g_echoPend[kFif];
EchoPending                             g_echoPending[kFif];

// ES.2 fed->unfed edge tracking (per-window fedTransitions). The set of palette ids
// authoritatively dispatched last frame; an id present last frame but not this frame
// is a fed->unfed transition (the frame the CPU staging path must resume full-range).
std::unordered_set<uint32_t> g_prevFedIds;

// ES.2 blob-miss fallback latch. Palette ids whose GPU anim blob(s) missed device
// residency during an authoritative RecordDispatch (staging ring full, LRU no-room,
// or fetch miss — the CPU had the correct pose but writing rest-pose col-major over
// the live slot would snap the limb). PERSISTENT lifetime tied to blob residency
// (verify RESIDUAL-B): an entry is erased ONLY when its avatar successfully
// dispatches authoritative again — NOT on a fixed 1-frame window, which oscillated
// accept/refuse against the FIF parity and starved the accept-parity FIF under a
// permanent miss. Latched avatars stay CPU-authoritative (both FIFs converge via
// the always-registered dirty marks) and re-probe every 8th REFUSAL — counted per
// avatar, NOT by global frame parity: a cadence-throttled avatar's recompute frames
// all share one g_globalFrame modulus, so a frame-parity cadence would either retry
// every recompute (frozen pose under a permanent miss) or never. A transient miss
// self-heals on its first retry; a permanent one degrades to CPU with a bounded
// single-frame pose hold per 8 recomputes. NOT touched by the frame-start feed
// reset (must survive endFrame->next feed). Stale pids from TP re-mints are inert
// (never fed again); a defensive clamp bounds the map. Value = refusal count.
std::unordered_map<uint32_t, uint32_t> g_authFailPrev;

// 240-frame window accumulators.
uint32_t g_winFrames    = 0;
uint64_t g_accFed       = 0;
uint32_t g_accDispatch  = 0;
uint32_t g_accSampled   = 0;
uint64_t g_accMats      = 0;
uint64_t g_accWithin    = 0;
double   g_accMaxErr    = 0.0;
uint32_t g_accSelMism   = 0;
double   g_accGpuMs     = 0.0;
uint32_t g_accGpuN      = 0;
uint32_t g_accFedTrans  = 0;    // ES.2: fed->unfed edges seen this window (AUTH only)
// ES.3a echo window accumulators + ES.3b oracle-inversion guard.
uint32_t g_accEchoCount    = 0; // echo entries actually dispatched this window
uint32_t g_accEchoBlobMiss = 0; // echo entries dropped on a blob-residency miss (F1)
uint32_t g_accEchoCompared = 0; // echoed avatars Frobenius-compared vs original refWM
uint64_t g_accEchoWithin   = 0; // echo mats within band
uint64_t g_accEchoMats     = 0; // echo mats compared
uint32_t g_accEchoFedSame  = 0; // echoed-and-fed-same-frame (INVARIANT: must be 0)
// ES.3c mini-vs-full oracle (closure-row memcmp of the mini eval-from-sel solve vs the
// full animEvalPoses+solve on the sampled subset). miniVsFullMism MUST be 0.
uint32_t g_accMiniVsFullMism  = 0; // closure rows that diverged mini-vs-full this window
uint32_t g_accMiniVsFullRows  = 0; // closure rows compared this window (context)
double   g_accMiniVsFullMaxDiff = 0.0; // max abs elem diff on a divergence (loud on !=0)

inline uint32_t alignUp16(uint32_t v) { return (v + 15u) & ~15u; }

// FNV-1a over the discrete selection fields — MUST match anim_unit_batch.comp's fold.
uint32_t selChecksumCPU(const GpuSelC* sel) {
    uint32_t h = 2166136261u;
    for (uint32_t j = 0; j < kBones; ++j) {
        uint32_t tb; std::memcpy(&tb, &sel[j].t, 4);
        h = (h ^ (uint32_t)sel[j].feedIdx) * 16777619u;
        h = (h ^ sel[j].rotWordOff)        * 16777619u;
        h = (h ^ (uint32_t)sel[j].numRot)  * 16777619u;
        h = (h ^ sel[j].posWordOff)        * 16777619u;
        h = (h ^ (uint32_t)sel[j].numPos)  * 16777619u;
        h = (h ^ sel[j].hasPos)            * 16777619u;
        h = (h ^ tb)                       * 16777619u;
    }
    return h;
}

// --- device blob free-list allocator -----------------------------------------
void freeListInit() { g_freeSpans.clear(); g_freeSpans.push_back({ 0u, kBlobBytes }); }

// Insert a span, coalescing with adjacent spans; keeps g_freeSpans sorted by offset.
void freeListAdd(uint32_t off, uint32_t size) {
    FreeSpan s{ off, size };
    auto it = std::lower_bound(g_freeSpans.begin(), g_freeSpans.end(), s,
                               [](const FreeSpan& a, const FreeSpan& b){ return a.offset < b.offset; });
    it = g_freeSpans.insert(it, s);
    // coalesce with next
    auto nx = it + 1;
    if (nx != g_freeSpans.end() && it->offset + it->size == nx->offset) { it->size += nx->size; g_freeSpans.erase(nx); }
    // coalesce with prev
    if (it != g_freeSpans.begin()) {
        auto pv = it - 1;
        if (pv->offset + pv->size == it->offset) { pv->size += it->size; g_freeSpans.erase(it); }
    }
}

// First-fit carve. Returns offset or kNoOffset.
uint32_t freeListCarve(uint32_t need) {
    for (auto it = g_freeSpans.begin(); it != g_freeSpans.end(); ++it) {
        if (it->size >= need) {
            uint32_t off = it->offset;
            it->offset += need; it->size -= need;
            if (it->size == 0u) g_freeSpans.erase(it);
            return off;
        }
    }
    return kNoOffset;
}

// Allocate `need` bytes for a blob; evict LRU (respecting the FIF in-flight guard)
// when the free list can't satisfy it. Returns a device byte offset or kNoOffset.
uint32_t blobAlloc(uint32_t need) {
    need = alignUp16(need);
    uint32_t off = freeListCarve(need);
    if (off != kNoOffset) return off;

    // Gather evictable residents (not touched within MAX_FRAMES_IN_FLIGHT frames)
    // and evict oldest-first until a span fits or nothing more is evictable.
    for (;;) {
        Key victimKey{}; uint64_t victimAge = UINT64_MAX; bool found = false;
        for (auto& kv : g_resident) {
            if (g_globalFrame < kFif) break;                            // nothing safely evictable yet
            if (kv.second.lastUsed <= g_globalFrame - kFif) {
                if (!found || kv.second.lastUsed < victimAge) { victimAge = kv.second.lastUsed; victimKey = kv.first; found = true; }
            }
        }
        if (!found) return kNoOffset;
        auto it = g_resident.find(victimKey);
        freeListAdd(it->second.offset, it->second.size);
        g_residentBytes -= it->second.size;
        g_resident.erase(it);
        g_evictions++;
        off = freeListCarve(need);
        if (off != kNoOffset) return off;
    }
}

// tryCreateVkBuffer is the OOM-graceful variant: it returns the error (and null
// handles) on OUT_OF_*_MEMORY instead of abort()ing, so a default-ON S2g fails soft
// (disables itself, ship path resumes) under VRAM pressure rather than crashing the
// viewer. Any OTHER non-success still abort()s (genuine engine bug contract).
bool makeDevice(VkDeviceSize bytes, VkBufferUsageFlags usage, Buf& b) {
    if (g_ctx->tryCreateVkBuffer(bytes, usage, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, b.buf, b.mem) != VK_SUCCESS)
        return false;
    return b.buf != VK_NULL_HANDLE;
}
bool makeHost(VkDeviceSize bytes, VkBufferUsageFlags usage, Buf& b) {
    const VkMemoryPropertyFlags hv = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
    if (g_ctx->tryCreateVkBuffer(bytes, usage, hv, b.buf, b.mem) != VK_SUCCESS)
        return false;
    if (b.buf == VK_NULL_HANDLE) return false;
    return vkMapMemory(g_ctx->device, b.mem, 0, bytes, 0, &b.map) == VK_SUCCESS;
}

bool lazyInit() {
    if (g_initFailed) return false;

    // Fail-soft .spv existence pre-check (p0_probe / s2g_shadow lesson).
    {
        std::ifstream f("shaders/anim_unit_batch.comp.spv", std::ios::binary);
        if (!f.good()) {
            fprintf(stderr, "[S2G-V1] shaders/anim_unit_batch.comp.spv not deployed — S2g disabled\n");
            g_initFailed = true; return false;
        }
    }
    auto code = g_ctx->loadShaderFile("shaders/anim_unit_batch.comp.spv");
    if (code.empty()) {
        fprintf(stderr, "[S2G-V1] shaders/anim_unit_batch.comp.spv not found — S2g disabled\n");
        g_initFailed = true; return false;
    }
    g_shader = g_ctx->createShaderModule(code);

    // Descriptor set layout: 8 storage buffers (bindings 0..7).
    VkDescriptorSetLayoutBinding bindings[8] = {};
    for (uint32_t i = 0; i < 8; ++i) {
        bindings[i].binding = i; bindings[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[i].descriptorCount = 1; bindings[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    }
    VkDescriptorSetLayoutCreateInfo dslCI = {};
    dslCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslCI.bindingCount = 8; dslCI.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(g_ctx->device, &dslCI, nullptr, &g_dsl));

    VkPushConstantRange pcr = {};
    pcr.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT; pcr.offset = 0; pcr.size = 3u * sizeof(uint32_t);
    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plCI.setLayoutCount = 1; plCI.pSetLayouts = &g_dsl;
    plCI.pushConstantRangeCount = 1; plCI.pPushConstantRanges = &pcr;
    VK_CHECK(vkCreatePipelineLayout(g_ctx->device, &plCI, nullptr, &g_pl));

    VkComputePipelineCreateInfo pipeCI = {};
    pipeCI.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    pipeCI.stage.sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    pipeCI.stage.stage  = VK_SHADER_STAGE_COMPUTE_BIT;
    pipeCI.stage.module = g_shader; pipeCI.stage.pName = "main"; pipeCI.layout = g_pl;
    VK_CHECK(vkCreateComputePipelines(g_ctx->device, VK_NULL_HANDLE, 1, &pipeCI, nullptr, &g_pipe));

    // Buffers.
    const bool echoOn = es3EchoActive();   // ES.3a: allocate the echo batch SSBOs + set only when armed
    bool ok = true;
    ok &= makeDevice(kSkelBytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, g_skelBuf);
    ok &= makeHost  (kSkelBytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT, g_skelStaging);
    ok &= makeDevice(kBlobBytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, g_blobBuf);
    for (uint32_t f = 0; f < kFif; ++f) {
        ok &= makeHost  (kBlobStaging,                             VK_BUFFER_USAGE_TRANSFER_SRC_BIT, g_blobStaging[f]);
        ok &= makeHost  ((VkDeviceSize)kMaxFed * kBones * sizeof(GpuSelC), VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_sel[f]);
        ok &= makeHost  ((VkDeviceSize)kMaxFed * kDistFloats * sizeof(float), VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_dist[f]);
        ok &= makeHost  ((VkDeviceSize)kMaxFed * kBones * sizeof(OvrC),    VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_ovr[f]);
        ok &= makeHost  ((VkDeviceSize)kMaxFed * sizeof(TableC),          VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_tbl[f]);
        ok &= makeHost  ((VkDeviceSize)kMaxFed * sizeof(uint32_t),        VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_meta[f]);
        ok &= makeDevice((VkDeviceSize)kMaxFed * kMatFloats * sizeof(float),
                         VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT, g_out[f]);
        ok &= makeHost  ((VkDeviceSize)kSample * kMatFloats * sizeof(float), VK_BUFFER_USAGE_TRANSFER_DST_BIT, g_readback[f]);
        if (echoOn) {
            ok &= makeHost((VkDeviceSize)kMaxFed * kBones * sizeof(GpuSelC),    VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_echoSel[f]);
            ok &= makeHost((VkDeviceSize)kMaxFed * kDistFloats * sizeof(float), VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_echoDist[f]);
            ok &= makeHost((VkDeviceSize)kMaxFed * kBones * sizeof(OvrC),       VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_echoOvr[f]);
            ok &= makeHost((VkDeviceSize)kMaxFed * sizeof(TableC),             VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_echoTbl[f]);
            ok &= makeHost((VkDeviceSize)kMaxFed * sizeof(uint32_t),           VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, g_echoMeta[f]);
            ok &= makeHost((VkDeviceSize)kSample * kMatFloats * sizeof(float), VK_BUFFER_USAGE_TRANSFER_DST_BIT, g_echoReadback[f]);
        }
    }
    if (!ok) { fprintf(stderr, "[S2G-V1] buffer allocation failed — S2g disabled\n"); g_initFailed = true; return false; }

    freeListInit();

    // Descriptor pool + kFif sets (persistent buffers => update once). ES.3a adds a
    // second per-fif set (g_dsEcho) pinned to the echo batch SSBOs + g_out scratch.
    const uint32_t nSets = echoOn ? (2u * kFif) : kFif;
    VkDescriptorPoolSize psz = {}; psz.type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; psz.descriptorCount = 8u * nSets;
    VkDescriptorPoolCreateInfo dpCI = {};
    dpCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpCI.maxSets = nSets; dpCI.poolSizeCount = 1; dpCI.pPoolSizes = &psz;
    VK_CHECK(vkCreateDescriptorPool(g_ctx->device, &dpCI, nullptr, &g_pool));

    for (uint32_t f = 0; f < kFif; ++f) {
        VkDescriptorSetAllocateInfo dsAI = {};
        dsAI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        dsAI.descriptorPool = g_pool; dsAI.descriptorSetCount = 1; dsAI.pSetLayouts = &g_dsl;
        VK_CHECK(vkAllocateDescriptorSets(g_ctx->device, &dsAI, &g_ds[f]));

        VkBuffer bufs[8] = { g_skelBuf.buf, g_blobBuf.buf, g_sel[f].buf, g_dist[f].buf,
                             g_ovr[f].buf, g_out[f].buf, g_meta[f].buf, g_tbl[f].buf };
        VkDescriptorBufferInfo bi[8] = {};
        VkWriteDescriptorSet    wr[8] = {};
        for (uint32_t i = 0; i < 8; ++i) {
            bi[i] = { bufs[i], 0, VK_WHOLE_SIZE };
            wr[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            wr[i].dstSet = g_ds[f]; wr[i].dstBinding = i; wr[i].descriptorCount = 1;
            wr[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wr[i].pBufferInfo = &bi[i];
        }
        vkUpdateDescriptorSets(g_ctx->device, 8, wr, 0, nullptr);
        g_boundOut[f] = g_out[f].buf;   // binding 5 starts on the v1 scratch (ES.2 re-points on the flip)

        if (echoOn) {
            VkDescriptorSetAllocateInfo eAI = {};
            eAI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
            eAI.descriptorPool = g_pool; eAI.descriptorSetCount = 1; eAI.pSetLayouts = &g_dsl;
            VK_CHECK(vkAllocateDescriptorSets(g_ctx->device, &eAI, &g_dsEcho[f]));
            // binding 5 = g_out (echo output STARTS on the v1 scratch — ES.3a shadow). Under the
            // ES.3c flip RecordDispatch re-points it to the device _jointSSBO[f] (Move B), cached
            // by g_boundOutEcho so the re-point fires only on a change (fence-safe, same argument
            // as the real dispatch's g_boundOut).
            VkBuffer ebufs[8] = { g_skelBuf.buf, g_blobBuf.buf, g_echoSel[f].buf, g_echoDist[f].buf,
                                  g_echoOvr[f].buf, g_out[f].buf, g_echoMeta[f].buf, g_echoTbl[f].buf };
            VkDescriptorBufferInfo ebi[8] = {};
            VkWriteDescriptorSet    ewr[8] = {};
            for (uint32_t i = 0; i < 8; ++i) {
                ebi[i] = { ebufs[i], 0, VK_WHOLE_SIZE };
                ewr[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
                ewr[i].dstSet = g_dsEcho[f]; ewr[i].dstBinding = i; ewr[i].descriptorCount = 1;
                ewr[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; ewr[i].pBufferInfo = &ebi[i];
            }
            vkUpdateDescriptorSets(g_ctx->device, 8, ewr, 0, nullptr);
            g_boundOutEcho[f] = g_out[f].buf;
        }
    }

    g_haveTs = g_ctx->timestampsSupported && g_ctx->timestampPeriod > 0.0f;
    if (g_haveTs) {
        for (uint32_t f = 0; f < kFif; ++f) {
            VkQueryPoolCreateInfo qpCI = {};
            qpCI.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
            qpCI.queryType = VK_QUERY_TYPE_TIMESTAMP; qpCI.queryCount = 2;
            VK_CHECK(vkCreateQueryPool(g_ctx->device, &qpCI, nullptr, &g_qpool[f]));
        }
    }

    g_callerFeed.fed.reserve(kMaxFed);
    return true;
}

// Upload the S0 skeleton once (device-local, staged). Returns true iff it recorded
// a copy on `cmd` this frame (so the caller widens the transfer->compute barrier).
bool ensureSkeletonUpload(VkCommandBuffer cmd) {
    if (g_skelUploaded) return false;
    static int32_t parent[256];
    static float   restPos[256 * 3];
    static float   cvScale[32 * 3];
    uint32_t meta[3] = {};
    std::memset(parent, 0, sizeof(parent));
    std::memset(restPos, 0, sizeof(restPos));
    std::memset(cvScale, 0, sizeof(cvScale));
    Renderer_SkeletonEcho(parent, restPos, cvScale, meta);
    if (meta[1] == 0u) return false;   // numBones==0 => not registered yet
    g_cvBaseStart = meta[0]; g_numCv = meta[2];

    uint8_t* dst = static_cast<uint8_t*>(g_skelStaging.map);
    std::memcpy(dst, parent, sizeof(parent));                                       // 1024
    std::memcpy(dst + sizeof(parent), restPos, sizeof(restPos));                    // 3072
    std::memcpy(dst + sizeof(parent) + sizeof(restPos), cvScale, sizeof(cvScale));  // 384
    // Fix R: the same 26 collision-volume rest-rotation quaternions the CPU solve
    // uses (anim_solve.cpp kCvRestRot), so the compute tier cannot drift from it.
    std::memcpy(dst + sizeof(parent) + sizeof(restPos) + sizeof(cvScale),
                Renderer_CvRestRotTable(), 32u * 4u * sizeof(float));               // 512

    VkBufferCopy region{}; region.srcOffset = 0; region.dstOffset = 0; region.size = kSkelBytes;
    vkCmdCopyBuffer(cmd, g_skelStaging.buf, g_skelBuf.buf, 1, &region);
    g_skelUploaded = true;
    return true;
}

// Ensure an anim blob is device-resident; stage + record a copy on `cmd` if new.
// Returns the device byte offset or kNoOffset (fetch miss / staging full / no room).
uint32_t ensureBlobResident(const Key& key, VkCommandBuffer cmd, uint32_t fif, bool* recordedCopies) {
    auto it = g_resident.find(key);
    if (it != g_resident.end()) { it->second.lastUsed = g_globalFrame; return it->second.offset; }

    const uint8_t* p = nullptr; uint32_t len = 0;
    if (!S2G_FetchAnimBlob(key.hi, key.lo, &p, &len) || len == 0 || !p) return kNoOffset;

    const uint32_t stageOff = g_stageUsed;
    if (stageOff + len > kBlobStaging) return kNoOffset;                 // staging ring full this frame

    const uint32_t devOff = blobAlloc(len);
    if (devOff == kNoOffset) return kNoOffset;

    std::memcpy(static_cast<uint8_t*>(g_blobStaging[fif].map) + stageOff, p, len);
    VkBufferCopy region{}; region.srcOffset = stageOff; region.dstOffset = devOff; region.size = len;
    vkCmdCopyBuffer(cmd, g_blobStaging[fif].buf, g_blobBuf.buf, 1, &region);
    g_stageUsed = stageOff + alignUp16(len);

    const uint32_t asize = alignUp16(len);
    g_resident[key] = BlobRec{ devOff, asize, g_globalFrame };
    g_residentBytes += asize;
    if (recordedCopies) *recordedCopies = true;
    return devOff;
}

// ---------------------------------------------------------------------------
// S2GMEMCPY: THE per-entity staging build. Before this rung the real loop
// (:1199-1255) and the echo loop (:1367-1399) were two VERBATIM copies of these
// 35 lines; they are now one function, so a future edit cannot fix one and miss
// the other.
//
//   selDst / ovrDst : the cached staging arrays when the lane is ON, or the
//                     mapped WC slot itself when it is OFF (= today's path).
//   distDst         : ALWAYS the mapped slot. That site was already a single
//                     sequential memcpy, i.e. already the correct shape, and is
//                     deliberately unchanged -- stated here so no result doc can
//                     later claim credit for it.
//
// Field-coverage contract (load-bearing for the shadow oracle's poison step):
// EVERY byte of every GpuSelC (`_pad` included) and every OvrC is written on
// every path through this function, and dist is a full-length copy. Do not add a
// branch that leaves a field untouched without revisiting emitEntry's poison.
//
// Returns true if any animated joint's GPU blob missed device residency.
// ---------------------------------------------------------------------------
bool buildEntry(const S2GJointSel* srcSel, const float* srcDist,
                const int32_t* srcOvIdx, const float* srcOvPos, uint32_t ovCount,
                GpuSelC* selDst, OvrC* ovrDst, float* distDst,
                VkCommandBuffer cmd, uint32_t fif, bool* recordedCopies)
{
    const uint64_t t0 = profT();
    std::memcpy(distDst, srcDist, kDistFloats * sizeof(float));
    profAdd(g_pfDist, t0);

    const uint64_t t1 = profT();
    for (uint32_t j = 0; j < kBones; ++j) {
        ovrDst[j].has = 0u; ovrDst[j].px = ovrDst[j].py = ovrDst[j].pz = 0.0f;
    }
    for (uint32_t k = 0; k < ovCount; ++k) {
        const int32_t idx = srcOvIdx[k];
        if (idx < 0 || idx >= (int32_t)kBones) continue;
        ovrDst[idx].has = 1u;
        ovrDst[idx].px = srcOvPos[k*3+0]; ovrDst[idx].py = srcOvPos[k*3+1]; ovrDst[idx].pz = srcOvPos[k*3+2];
    }
    profAdd(g_pfOvr, t1);

    const uint64_t t2 = profT();
    bool blobMiss = false;   // an animated joint's GPU blob missed device residency
    for (uint32_t j = 0; j < kBones; ++j) {
        GpuSelC& e = selDst[j]; e._pad = 0u;
        const S2GJointSel& s = srcSel[j];
        if (s.feedIdx < 0) {
            // Correctly-selected rest joint (the CPU also rests it) — NOT a blob miss.
            e.feedIdx = -1; e.rotWordOff = 0; e.numRot = 0; e.posWordOff = 0;
            e.numPos = 0; e.hasPos = 0; e.t = 0.0f; continue;
        }
        const Key key{ s.animHi, s.animLo };
        const uint32_t devOff = ensureBlobResident(key, cmd, fif, recordedCopies);
        if (devOff == kNoOffset) {
            // GPU blob NOT resident (staging ring full / LRU no-room / fetch miss).
            // The shader would evaluate this joint as rest pose. Benign in shadow
            // (scratch); under the flip it must NOT write the live slot (see the
            // callers' blob-miss guards).
            e.feedIdx = -1; e.rotWordOff = 0; e.numRot = 0; e.posWordOff = 0;
            e.numPos = 0; e.hasPos = 0; e.t = 0.0f; blobMiss = true; continue;
        }
        e.feedIdx    = s.feedIdx;
        e.rotWordOff = (devOff + s.rotByteOff) / 4u;
        e.numRot     = s.numRot;
        e.posWordOff = (devOff + s.posByteOff) / 4u;
        e.numPos     = s.numPos;
        e.hasPos     = s.hasPos;
        e.t          = s.t;
    }
    profAdd(g_pfSel, t2);
    return blobMiss;
}

// ---------------------------------------------------------------------------
// S2GMEMCPY: build one entity INTO ITS MAPPED SLOT, honouring the lane, the
// shadow comparator and the sabotage arm. `ckOut` (optional) receives
// selChecksumCPU over the bytes that ended up in the mapped slot -- computed
// from the CACHED staging copy when the lane is on, which is the read-side half
// of the fix (it removes 1113 uncached 4-byte loads per avatar per frame).
//
// SHADOW MODE (default OFF, ~3-5x cost, legs not perf-comparable):
//   1. run the OLD scattered path straight into the mapped slot
//   2. snapshot it out to cached memory
//   3. POISON the mapped slot with 0xCD -- agreement must be PRODUCED by the new
//      path, never INHERITED from bytes the old path left behind. Without this
//      step the comparator cannot tell agreement from absence and is worthless.
//   4. run the NEW staged path
//   5. snapshot the mapped slot again and memcmp
// Running the build twice re-enters ensureBlobResident; that is safe -- pass 1
// makes the blob resident so pass 2 takes the g_resident.find hit path with no
// staging-ring consumption and no second vkCmdCopyBuffer, and a kNoOffset miss
// returns kNoOffset both times. The bmOld!=bmNew counter catches it if not.
// ---------------------------------------------------------------------------
bool emitEntry(const S2GJointSel* srcSel, const float* srcDist,
               const int32_t* srcOvIdx, const float* srcOvPos, uint32_t ovCount,
               GpuSelC* selSlot, OvrC* ovrSlot, float* distSlot,
               VkCommandBuffer cmd, uint32_t fif, bool* recordedCopies,
               uint32_t* ckOut)
{
    if (!g_mcShadow) {
        GpuSelC* selD = g_mcLane ? g_stgSel : selSlot;
        OvrC*    ovrD = g_mcLane ? g_stgOvr : ovrSlot;
        const bool bm = buildEntry(srcSel, srcDist, srcOvIdx, srcOvPos, ovCount,
                                   selD, ovrD, distSlot, cmd, fif, recordedCopies);
        if (g_mcLane) {
            const uint64_t tf = profT();
            std::memcpy(selSlot, g_stgSel, kBones * sizeof(GpuSelC));   // ONE sequential run
            std::memcpy(ovrSlot, g_stgOvr, kBones * sizeof(OvrC));      // ONE sequential run
            profAdd(g_pfFlush, tf);
        }
        if (ckOut) { const uint64_t tc = profT(); *ckOut = selChecksumCPU(selD); profAdd(g_pfCk, tc); }
        return bm;
    }

    // ---- SHADOW ORACLE (diagnostic) ----
    const bool bmOld = buildEntry(srcSel, srcDist, srcOvIdx, srcOvPos, ovCount,
                                  selSlot, ovrSlot, distSlot, cmd, fif, recordedCopies);
    const uint32_t ckOld = selChecksumCPU(selSlot);
    std::memcpy(g_shdSelA,  selSlot,  kBones * sizeof(GpuSelC));
    std::memcpy(g_shdOvrA,  ovrSlot,  kBones * sizeof(OvrC));
    std::memcpy(g_shdDistA, distSlot, kDistFloats * sizeof(float));

    std::memset(selSlot,  0xCD, kBones * sizeof(GpuSelC));
    std::memset(ovrSlot,  0xCD, kBones * sizeof(OvrC));
    std::memset(distSlot, 0xCD, kDistFloats * sizeof(float));

    const bool bmNew = buildEntry(srcSel, srcDist, srcOvIdx, srcOvPos, ovCount,
                                  g_stgSel, g_stgOvr, distSlot, cmd, fif, recordedCopies);
    // C-2: one bit, after the build and before the memcpy. If C-1 still reads zero
    // with this armed, C-1 proves nothing and is void.
    if (g_mcSab) g_stgSel[7].numRot ^= 1;
    std::memcpy(selSlot, g_stgSel, kBones * sizeof(GpuSelC));
    std::memcpy(ovrSlot, g_stgOvr, kBones * sizeof(OvrC));
    const uint32_t ckNew = selChecksumCPU(g_stgSel);

    // Compare the MAPPED bytes (what the GPU will actually read), not the staging.
    std::memcpy(g_shdSelB,  selSlot,  kBones * sizeof(GpuSelC));
    std::memcpy(g_shdOvrB,  ovrSlot,  kBones * sizeof(OvrC));
    std::memcpy(g_shdDistB, distSlot, kDistFloats * sizeof(float));

    const uint64_t div = shdDiffBytes(g_shdSelA,  g_shdSelB,  kBones * sizeof(GpuSelC))
                       + shdDiffBytes(g_shdOvrA,  g_shdOvrB,  kBones * sizeof(OvrC))
                       + shdDiffBytes(g_shdDistA, g_shdDistB, kDistFloats * sizeof(float));
    ++g_shdEntities;
    if (div) { g_shdDivBytes += div; ++g_shdDivEntities; }
    if (ckOld != ckNew) ++g_shdCkMism;      // independent arithmetic witness (not memcmp)
    if (bmOld != bmNew) ++g_shdBmMism;      // residency verdict must not depend on the lane
    if (ckOut) *ckOut = ckNew;
    return bmNew;
}

// Deferred harvest of the previous same-FIF submission (its fence was waited by the
// engine at frame start): read timestamps, compare per-avatar checksums (all fed)
// and Frobenius-band the round-robin sampled avatars.
void harvestFif(uint32_t fif) {
    FifPending& p = g_pending[fif];
    if (!p.valid) return;

    if (g_haveTs && g_qpool[fif] != VK_NULL_HANDLE) {
        uint64_t ts[2] = {};
        VkResult qr = vkGetQueryPoolResults(g_ctx->device, g_qpool[fif], 0, 2, sizeof(ts), ts,
                                             sizeof(uint64_t), VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT);
        if (qr == VK_SUCCESS && ts[1] > ts[0]) {
            g_accGpuMs += ((double)(ts[1] - ts[0]) * (double)g_ctx->timestampPeriod) / 1.0e6;
            g_accGpuN++;
        }
    }

    // S2GMEMCPY S6: p.nFed uncached 4-byte loads out of WC -> one sequential run
    // into cached scratch, then the compare. Same bytes, same verdict.
    const uint32_t nMeta = p.nFed < kMaxFed ? p.nFed : kMaxFed;
    const uint32_t* gpuMeta = static_cast<const uint32_t*>(g_meta[fif].map);
    if (g_mcLane && nMeta > 0) {
        const uint64_t tm = profT();
        std::memcpy(g_stgMeta, gpuMeta, (size_t)nMeta * sizeof(uint32_t));
        profAdd(g_pfHMeta, tm);
        gpuMeta = g_stgMeta;
    }
    for (uint32_t a = 0; a < nMeta; ++a) if (gpuMeta[a] != p.cpuCk[a]) g_accSelMism++;
    g_accFed += p.nFed;

    // S2GMEMCPY S7: the Frobenius walk reads Gm[c*4+r] -- four distinct offsets
    // inside each 64-byte matrix -- so on uncached WC every 64-byte line costs 16
    // transactions instead of 1. nSamples is capped at kSample and does NOT scale
    // with the crowd, which is where TXSPLIT's ~2.8 ms FIXED per-frame term lives.
    // Pull the live prefix across in one sequential run and walk the cached copy.
    const float* rb = static_cast<const float*>(g_readback[fif].map);
    if (g_mcLane && p.nSamples > 0) {
        const uint64_t tr = profT();
        std::memcpy(g_stgRb, rb, (size_t)p.nSamples * kMatFloats * sizeof(float));
        profAdd(g_pfHRb, tr);
        rb = g_stgRb;
    }
    for (uint32_t s = 0; s < p.nSamples; ++s) {
        const float* G = rb + (size_t)s * kMatFloats;   // GPU col-major
        const float* C = p.ref[s];                       // CPU row-major
        uint32_t within = 0;
        for (uint32_t j = 0; j < kBones; ++j) {
            const float* Gm = G + (size_t)j * 16;
            const float* Cm = C + (size_t)j * 16;
            double diffSq = 0.0, refSq = 0.0;
            for (uint32_t r = 0; r < 4; ++r)
                for (uint32_t c = 0; c < 4; ++c) {
                    const double g  = (double)Gm[c * 4 + r];   // col-major element (r,c)
                    const double cv = (double)Cm[r * 4 + c];   // row-major element (r,c)
                    const double d = g - cv; diffSq += d * d; refSq += cv * cv;
                }
            const double rel = std::sqrt(diffSq) / (std::sqrt(refSq) + 1.0e-8);
            if (rel <= (double)g_eps) within++;
            if (rel > g_accMaxErr) g_accMaxErr = rel;
        }
        g_accWithin += within;
        g_accMats   += kBones;
        g_accSampled++;
        // [S2G-PET]: attribute the sample to its watched owner (identity recorded at sample time).
        if (p.samplePet[s]) {
            if (PetAcc* a = petAcc(p.sampleHi[s], p.sampleLo[s], true)) {
                ++a->sampled; a->within += within; a->mats += kBones;
            }
        }
    }
    p.valid = false;

    // ES.3a echo oracle: the echo SCRATCH output (col-major, g_echoReadback) vs the
    // ORIGINAL frame's cached refWM (row-major) — a determinism + plumbing proof for the
    // engine echo. Same fence/timing as the main readback (both rode this fif's prior
    // submission). Expect withinBand=100% at eps (identical inputs => identical compute).
    EchoPending& ep = g_echoPending[fif];
    if (ep.valid) {
        // S2GMEMCPY S8: same shape as S7, second copy. g_stgRb is reused -- the
        // real-loop walk above has finished with it (single-threaded, PIN_ENGINE).
        const float* erb = static_cast<const float*>(g_echoReadback[fif].map);
        if (g_mcLane && ep.nSamples > 0) {
            const uint64_t te = profT();
            std::memcpy(g_stgRb, erb, (size_t)ep.nSamples * kMatFloats * sizeof(float));
            profAdd(g_pfHEcho, te);
            erb = g_stgRb;
        }
        for (uint32_t s = 0; s < ep.nSamples; ++s) {
            const float* G = erb + (size_t)s * kMatFloats;   // GPU col-major
            const float* C = ep.ref[s];                       // original refWM row-major
            uint32_t within = 0;
            for (uint32_t j = 0; j < kBones; ++j) {
                const float* Gm = G + (size_t)j * 16;
                const float* Cm = C + (size_t)j * 16;
                double diffSq = 0.0, refSq = 0.0;
                for (uint32_t r = 0; r < 4; ++r)
                    for (uint32_t c = 0; c < 4; ++c) {
                        const double g  = (double)Gm[c * 4 + r];
                        const double cv = (double)Cm[r * 4 + c];
                        const double d = g - cv; diffSq += d * d; refSq += cv * cv;
                    }
                const double rel = std::sqrt(diffSq) / (std::sqrt(refSq) + 1.0e-8);
                if (rel <= (double)g_eps) within++;
            }
            g_accEchoWithin += within;
            g_accEchoMats   += kBones;
            g_accEchoCompared++;
        }
        ep.valid = false;
    }
}

void maybePrintWindow() {
    if (g_winFrames < kWindow) return;
    // Print EVERY completed window while armed — INCLUDING a zero-feed window
    // (fedAvatars=0). maybePrintWindow is only reached from a live RecordDispatch
    // (disarmed/failed frames early-return before here), so an armed-but-not-feeding
    // regression (broken feed wire / always-missCount / empty scene) is now visible
    // instead of being silently indistinguishable from healthy-idle. (blocker-fold #4)
    {
        const double pct   = g_accMats > 0 ? (100.0 * (double)g_accWithin / (double)g_accMats) : 0.0;
        const double gpuMs = g_accGpuN > 0 ? (g_accGpuMs / (double)g_accGpuN) : 0.0;
        // Oracle INVERTS under the flip: [S2G-AUTH] = GPU authoritative, CPU reference,
        // + a fedTransitions counter. [S2G-V1] (AUTH=0) keeps the exact shadow line.
        if (g_authLever == 1) {
            // ES.3b assert counter (no false-green-empty windows): a window with fed
            // avatars but ZERO Frobenius comparisons is a starved oracle (must be 0 —
            // the feed-time sampler is expected to land >=1 sample per settled window).
            const uint32_t compareStarved = (g_accFed > 0 && g_accSampled == 0) ? 1u : 0u;
            fprintf(stdout,
                "[S2G-AUTH] window=%uf es3=%u fedAvatars=%llu dispatches=%u avatarsCompared=%u matsCompared=%llu "
                "withinBand=%.3f%% maxNormErr=%.3e selChecksumMism=%u fedTransitions=%u gpuMs(avg)=%.4f "
                "blobCacheBytes=%llu evictions=%u eps=%.2e compareStarved=%u miniVsFullMism=%u/%u%s\n",
                kWindow, es3cActive() ? 1u : 0u, (unsigned long long)g_accFed, g_accDispatch, g_accSampled,
                (unsigned long long)g_accMats, pct, g_accMaxErr, g_accSelMism, g_accFedTrans, gpuMs,
                (unsigned long long)g_residentBytes, g_evictions, (double)g_eps, compareStarved,
                g_accMiniVsFullMism, g_accMiniVsFullRows,
                g_haveTs ? "" : " [no-ts]");
            // Echo oracle line. ES.3a shadow: scratch determinism proof (echoWithinBand=100%).
            // ES.3c flip (re-land bar #1): the echo-DEVICE oracle — echoDevCompared samples read
            // the LIVE _jointSSBO slot the echo wrote and Frobenius-compare vs the fed-frame refWM.
            // echoDevMism = mats out of band and MUST be 0 (a rest/T-pose device echo write shows
            // here as ~every sampled mat mismatching). echoOracleCompared==0 under the flip was the
            // blind spot that let the far-avatar T-pose ship; this closes it.
            if (es3EchoActive()) {
                const double echoPct = g_accEchoMats > 0
                    ? (100.0 * (double)g_accEchoWithin / (double)g_accEchoMats) : 0.0;
                const unsigned long long echoDevMism =
                    (g_accEchoMats >= g_accEchoWithin) ? (unsigned long long)(g_accEchoMats - g_accEchoWithin) : 0ull;
                fprintf(stdout,
                    "[S2G-ES3A] window=%uf echoCount=%u echoBlobMiss=%u %s=%u "
                    "echoMatsCompared=%llu echoWithinBand=%.3f%% echoDevMism=%llu echoedAndFedSameFrame=%u\n",
                    kWindow, g_accEchoCount, g_accEchoBlobMiss,
                    es3cActive() ? "echoDevCompared" : "echoOracleCompared", g_accEchoCompared,
                    (unsigned long long)g_accEchoMats, echoPct, echoDevMism, g_accEchoFedSame);
            }
        } else {
            fprintf(stdout,
                "[S2G-V1] window=%uf fedAvatars=%llu dispatches=%u avatarsCompared=%u matsCompared=%llu "
                "withinBand=%.3f%% maxNormErr=%.3e selChecksumMism=%u gpuMs(avg)=%.4f "
                "blobCacheBytes=%llu evictions=%u eps=%.2e%s\n",
                kWindow, (unsigned long long)g_accFed, g_accDispatch, g_accSampled,
                (unsigned long long)g_accMats, pct, g_accMaxErr, g_accSelMism, gpuMs,
                (unsigned long long)g_residentBytes, g_evictions, (double)g_eps,
                g_haveTs ? "" : " [no-ts]");
        }
        petPrintWindow();   // [S2G-PET]: silent unless a watch set was pushed this window
        // ---- S2GMEMCPY diagnostics (silent unless a diagnostic flag is armed) ----
        // C-1 bar: divEntities/divBytes MUST be 0. C-2: with _SABOTAGE=1 they MUST NOT be.
        if (g_mcShadow) {
            fprintf(stdout,
                "[S2G-MEMCPY-ORACLE] window=%uf lane=%u sabotage=%u entities=%llu divEntities=%llu "
                "divBytes=%llu ckMism=%llu blobMissMism=%llu\n",
                kWindow, g_mcLane ? 1u : 0u, g_mcSab ? 1u : 0u,
                (unsigned long long)g_shdEntities, (unsigned long long)g_shdDivEntities,
                (unsigned long long)g_shdDivBytes, (unsigned long long)g_shdCkMism,
                (unsigned long long)g_shdBmMism);
        }
        if (g_mcProf) {
            // Calibrate TSC->ms against the steady clock over the whole run so far
            // (long baseline => the ratio is stable even if the TSC is not the clock
            // source). Reported per FRAME so the numbers sit beside txcS2gMs directly.
            double toMs = 0.0;
            const uint64_t dt = profTick() - g_pfCalTsc;
            const double   dw = (double)(wallNs() - g_pfCalNs) / 1.0e6;   // ms elapsed
            if (dt > 0 && dw > 0.0) toMs = dw / (double)dt;               // ms per tick
            const uint32_t wf = kWindow;
            fprintf(stdout,
                "[S2G-MEMCPY-PROF] window=%uf lane=%u perFrameMs sel=%.4f ovr=%.4f dist=%.4f "
                "ck=%.4f flush=%.4f tbl=%.4f hMeta=%.4f hRb=%.4f hEcho=%.4f  sumMs=%.4f\n",
                kWindow, g_mcLane ? 1u : 0u,
                g_pfSel * toMs / wf, g_pfOvr * toMs / wf, g_pfDist * toMs / wf,
                g_pfCk * toMs / wf, g_pfFlush * toMs / wf, g_pfTbl * toMs / wf,
                g_pfHMeta * toMs / wf, g_pfHRb * toMs / wf, g_pfHEcho * toMs / wf,
                (g_pfSel + g_pfOvr + g_pfDist + g_pfCk + g_pfFlush + g_pfTbl
                 + g_pfHMeta + g_pfHRb + g_pfHEcho) * toMs / wf);
            g_pfSel = g_pfOvr = g_pfDist = g_pfCk = g_pfFlush = g_pfTbl = 0;
            g_pfHMeta = g_pfHRb = g_pfHEcho = 0;
        }
        g_shdEntities = g_shdDivEntities = g_shdDivBytes = g_shdCkMism = g_shdBmMism = 0;
        fflush(stdout);
    }
    g_winFrames = 0; g_accFed = 0; g_accDispatch = 0; g_accSampled = 0; g_accMats = 0;
    g_accWithin = 0; g_accMaxErr = 0.0; g_accSelMism = 0; g_accGpuMs = 0.0; g_accGpuN = 0;
    g_accFedTrans = 0;
    g_accEchoCount = 0; g_accEchoBlobMiss = 0; g_accEchoCompared = 0;
    g_accEchoWithin = 0; g_accEchoMats = 0; g_accEchoFedSame = 0;
    g_accMiniVsFullMism = 0; g_accMiniVsFullRows = 0; g_accMiniVsFullMaxDiff = 0.0;
    g_accPetN = 0; g_accPetFrames = 0; g_accPetOverflow = 0;   // [S2G-PET]
}

// ES.3a: drop ALL echo state (both fifs' pending cache + the queued list + the deferred
// oracle ring). Used by the exported EchoClear (TP) and on fail-soft / device-lost.
void echoClearAll() {
    for (uint32_t f = 0; f < kFif; ++f) { g_echoPend[f].clear(); g_echoPending[f].valid = false; }
    echoQueued().clear();
    g_forceFullNext.clear();   // ES.3c: post-TP reused pids must not carry a stale force-full flag
}

} // namespace

S2GProdFrameFeed::S2GProdFrameFeed() : _impl(std::make_unique<Impl>()) {}
S2GProdFrameFeed::~S2GProdFrameFeed() = default;
S2GProdFrameFeed::S2GProdFrameFeed(S2GProdFrameFeed&&) noexcept = default;
S2GProdFrameFeed& S2GProdFrameFeed::operator=(S2GProdFrameFeed&&) noexcept = default;

void S2G_Prod_DetachFrameFeed(S2GProdFrameFeed& out) {
    *out._impl = std::move(g_callerFeed);
    g_callerFeed = {};
    g_callerFeed.fed.reserve(kMaxFed);
    g_callerFeed.petWatch = g_petWatchCaller;   // [S2G-PET]: the next frame watches the same owners
}

// [S2G-PET] feed side (render thread). Replaces the watch set; the caller feed sees it at once,
// with its solved marks cleared (indices may have moved).
void S2G_Prod_PetWatchSet(const uint64_t* hiLo, uint32_t n) {
    if (n > kPetWatchMax) n = kPetWatchMax;
    g_petWatchCaller.clear();
    for (uint32_t i = 0; i < n && hiLo; ++i) g_petWatchCaller.emplace_back(hiLo[2u * i], hiLo[2u * i + 1u]);
    g_callerFeed.petWatch = g_petWatchCaller;
    std::memset(g_callerFeed.petSolved, 0, sizeof(g_callerFeed.petSolved));
    char owners[kPetWatchMax * 9 + 1] = {};
    size_t o = 0;
    for (const auto& w : g_petWatchCaller)
        o += (size_t)snprintf(owners + o, sizeof(owners) - o, "%s%08x", o ? "," : "", (unsigned)(w.first >> 32));
    fprintf(stdout, "[S2G-PET] watch set=%u [%s]\n", (unsigned)g_petWatchCaller.size(), owners);
    fflush(stdout);
}

void S2G_Prod_NotePetSolved(uint64_t avatarHi, uint64_t avatarLo) {
    S2GProdFrameFeed::Impl& f = frameFeed();
    if (f.petWatch.empty()) return;             // no pets: one branch per solved avatar
    for (size_t i = 0; i < f.petWatch.size() && i < kPetWatchMax; ++i)
        if (f.petWatch[i].first == avatarHi && f.petWatch[i].second == avatarLo) { f.petSolved[i] = 1; return; }
}

uint64_t S2G_Prod_FrameFeedHash(const S2GProdFrameFeed& snapshot) {
    const auto& f = *snapshot._impl;
    uint64_t h = 14695981039346656037ull;
    const auto bytes = [&h](const void* p, size_t n) {
        const auto* b = static_cast<const uint8_t*>(p);
        while (n >= sizeof(uint64_t)) {
            uint64_t word;
            memcpy(&word, b, sizeof(word));
            h ^= word; h *= 1099511628211ull;
            b += sizeof(word); n -= sizeof(word);
        }
        while (n--) { h ^= *b++; h *= 1099511628211ull; }
    };
    const uint64_t count = f.fed.size(); bytes(&count, sizeof(count));
    for (const FedAvatar& avatar : f.fed) {
        const FedAvatar* a = &avatar;
        bytes(&a->hi, sizeof(a->hi)); bytes(&a->lo, sizeof(a->lo));
        bytes(&a->paletteId, sizeof(a->paletteId)); bytes(&a->auth, sizeof(a->auth));
        bytes(&a->refValid, sizeof(a->refValid));
        for (const auto& s : a->sel) {
            bytes(&s.feedIdx, sizeof(s.feedIdx)); bytes(&s.animHi, sizeof(s.animHi));
            bytes(&s.animLo, sizeof(s.animLo)); bytes(&s.rotByteOff, sizeof(s.rotByteOff));
            bytes(&s.numRot, sizeof(s.numRot)); bytes(&s.posByteOff, sizeof(s.posByteOff));
            bytes(&s.numPos, sizeof(s.numPos)); bytes(&s.hasPos, sizeof(s.hasPos));
            bytes(&s.t, sizeof(s.t));
        }
        if (a->refValid) bytes(a->refWM, sizeof(a->refWM));
        bytes(a->dist, sizeof(a->dist)); bytes(&a->ovCount, sizeof(a->ovCount));
        bytes(a->ovIdx, a->ovCount * sizeof(a->ovIdx[0]));
        bytes(a->ovPos, a->ovCount * 3u * sizeof(a->ovPos[0]));
    }
    const uint64_t echoCount = f.echoQueued.size(); bytes(&echoCount, sizeof(echoCount));
    if (!f.echoQueued.empty()) bytes(f.echoQueued.data(), f.echoQueued.size() * sizeof(f.echoQueued[0]));
    bytes(&f.es3FrameSampled, sizeof(f.es3FrameSampled));
    bytes(&f.probeSample, sizeof(f.probeSample));
    bytes(&f.miniMism, sizeof(f.miniMism)); bytes(&f.miniRows, sizeof(f.miniRows));
    bytes(&f.miniMaxDiff, sizeof(f.miniMaxDiff));
    return h;
}

uint64_t S2G_Prod_CallerFrameFeedHash() {
    S2GProdFrameFeed view;
    *view._impl = g_callerFeed;
    return S2G_Prod_FrameFeedHash(view);
}

// ============================================================================

void S2G_Prod_Init(VulkanContext* ctx) { g_ctx = ctx; }

bool S2G_Prod_Armed() {
    if (g_armed < 0) {
        int def = 0;
        if (g_ctx && g_ctx->physicalDevice != VK_NULL_HANDLE) {
            VkPhysicalDeviceProperties props = {};
            vkGetPhysicalDeviceProperties(g_ctx->physicalDevice, &props);
            def = (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU) ? 1 : 0;
        }
        const char* e = og_getenv("OPENGIRL_S2G");
        if (e && e[0] == '1')      g_armed = 1;
        else if (e && e[0] == '0') g_armed = 0;
        else                       g_armed = def;    // device-conditional default
        // ES.2 flip lever: opt-OUT (unset or !=0 => authoritative; =0 => v1 shadow).
        // Default-ON when armed per CLAUDE.md (features ship default-on, flags opt-out).
        const char* ea = og_getenv("OPENGIRL_S2G_AUTH");
        g_authLever = (ea && ea[0] == '0') ? 0 : 1;
        // ES.3 levers (opt-OUT, default ON when armed). Echo shadow scaffolding + oracle
        // inversion / refWM diet. OFF (=0) => byte-identical ES.2 (echo) / every-feed
        // refWM copy + dispatch-time sampling (oracle).
        const char* e3e = og_getenv("OPENGIRL_S2G_ES3_ECHO_SHADOW");
        g_es3EchoShadow = (e3e && e3e[0] == '0') ? 0 : 1;
        const char* e3o = og_getenv("OPENGIRL_S2G_ES3_ORACLE");
        g_es3Oracle = (e3o && e3o[0] == '0') ? 0 : 1;
        // ES.3c THE FLIP (OPENGIRL_S2G_ES3, opt-OUT default ON when armed). Gather-ON
        // coupling (recon-1 caveat / design item 6): the mini-solve's attachment-only mirror
        // scope is safe ONLY while the S1a engine gather is ON — with OPENGIRL_PALGATHER_CPP=0
        // the per-frame restW refill becomes a live FULL-range reader of the mirror, which the
        // 63-joint mini never fills. Refuse the flip (keep the full-solve lane) + loud print
        // if gather is opted OFF. Env parse mirrors PaletteEngine.hs (Just "0"/"false" => off).
        const char* e3f = og_getenv("OPENGIRL_S2G_ES3");
        g_es3Flip = (e3f && e3f[0] == '0') ? 0 : 1;
        const char* pg = og_getenv("OPENGIRL_PALGATHER_CPP");
        const bool gatherOn = !(pg && (pg[0] == '0' || pg[0] == 'f'));
        if (g_es3Flip == 1 && g_authLever == 1 && !gatherOn) {
            fprintf(stdout, "[S2G-ES3] REFUSED — OPENGIRL_PALGATHER_CPP=0: mini-solve mirror scope "
                            "needs the S1a gather ON (restW refill would read the full range). "
                            "Keeping the full-solve lane (ES.2 semantics).\n");
            fflush(stdout);
            g_es3Flip = 0;
        }
        const char* esn = og_getenv("OPENGIRL_S2G_SAMPLE_N");
        if (esn && esn[0]) { int v = std::atoi(esn); if (v > 0 && v <= (int)kSample) g_es3SampleN = (uint32_t)v; }
        const char* ese = og_getenv("OPENGIRL_S2G_SAMPLE_EVERY");
        if (ese && ese[0]) { int v = std::atoi(ese); if (v > 0) g_es3SampleEvery = (uint32_t)v; }
        if (g_armed) {
            const char* ee = og_getenv("OPENGIRL_S2G_EPS");
            if (ee && ee[0]) { double v = std::atof(ee); if (v > 0.0) g_eps = (float)v; }
            fprintf(stdout, "[%s] ARMED (OPENGIRL_S2G, %s) eps=%.2e cap=%u/frame sample=%u/frame es3=%d %s\n",
                    (g_authLever == 1 ? "S2G-AUTH" : "S2G-V1"), (e ? "env" : "device-default"),
                    (double)g_eps, kMaxFed, kSample, (g_authLever == 1 ? g_es3Flip : 0),
                    (g_authLever == 1 ? "AUTHORITATIVE (direct device _jointSSBO write, GPU authoritative)"
                                      : "SHADOW-FIRST (scratch write, CPU authoritative)"));
            fflush(stdout);
        }
    }
    // Fail-soft: once init/OOM/device-lost trips g_initFailed the GPU path is DEAD.
    // Report DISARMED so the anim_solve.cpp select+feed (S2G_ProdSelectOnly full
    // blob-parse + ~24KB/avatar FeedAvatar copy — the per-frame CPU tax) also stops,
    // not just the dispatch. Arming (env/device read + banner) still ran once above.
    // (blocker-fold #3)
    return g_armed == 1 && !g_initFailed;
}

bool S2G_Prod_AuthActive() {
    if (!S2G_Prod_Armed()) return false;   // resolves g_armed + g_authLever + banner
    // Ready-gate (warm-up safety): skip the CPU only once the batched dispatch is
    // fully live — inited + skeleton uploaded (both set in a prior RecordDispatch) +
    // not failed. On the first armed frame(s) these are false so the CPU stays
    // authoritative until the GPU path can actually write the slots (no dead palette).
    return g_authLever == 1 && g_inited && g_skelUploaded && !g_initFailed;
}

bool S2G_Prod_DidAuthWrite() { return g_didAuthWrite; }

// Discard any accumulated per-frame feed WITHOUT dispatching. Called from
// Renderer_AnimUnitFrameBoundary (renderer_end_frame) — AFTER endFrame returned,
// NEVER at beginFrame: the Haskell feeds (pokePhase 31) precede beginFrame
// (pokePhase 42) in the same iteration, so a begin-frame reset discards the live
// frame's feed pre-dispatch (the es2auth1 zero-feed regression). Running post-frame
// covers endFrame's early-returns (swapchain out-of-date / surface lost / acquire
// fail — window resize during a crowd is a default-ON trigger) so a bailed frame
// cannot leak fed accumulation into the NEXT frame (stale entries would be re-
// dispatched and double-write a slot, or wrongly keep a non-fed avatar skipped on
// the CPU). Normal frames are a no-op (RecordDispatch already consumed+cleared).
// Clears ONLY the per-frame fed list — leaves g_prevFedIds (fedTransitions),
// g_pending (deferred oracle ring) and g_authFailPrev (blob-miss latch) intact.
void S2G_Prod_ResetFrameFeed() {
    g_callerFeed.fed.clear();
    g_callerFeed.echoQueued.clear();
    g_callerFeed.es3FrameSampled = 0;
    g_callerFeed.probeSample = false;
    g_callerFeed.miniMism = g_callerFeed.miniRows = 0;
    g_callerFeed.miniMaxDiff = 0.0f;
    g_callerFeed.petWatch = g_petWatchCaller;   // [S2G-PET]
    std::memset(g_callerFeed.petSolved, 0, sizeof(g_callerFeed.petSolved));
}

// PALSOLVE-C3 (2026-09-04): the RESERVE half of FeedAvatar — every accept gate, the
// fed-table entry, and its header. Verbatim the old FeedAvatar head; only the payload
// memcpys moved to fillFedEntry / S2G_Prod_FeedAvatarFill below.
int32_t S2G_Prod_FeedAvatarReserve(uint64_t avatarHi, uint64_t avatarLo,
                                   uint32_t paletteId, bool authoritative,
                                   const S2GJointSel* sel, const float* refWorldMats,
                                   uint32_t ovCount) {
    if (!S2G_Prod_Armed()) return -1;
    if (!sel || !refWorldMats) return -1;
    if (fed().size() >= effectiveMaxFed()) return -1; // per-frame cap (dropped => CPU keeps it)
    // ES.3c: under the flip an authoritative feed is ALWAYS preceded by a TRUE ProbeAuth for
    // this pid (probe-first is the sole gatekeeper). The latch increment + fresh-slot gate
    // already ran in the probe — re-running them here would DOUBLE-INCREMENT the ++%8 latch
    // (design Move A). So es3cFeed skips them (idempotent cap/Armed re-checks stay, harmless).
    const bool es3cFeed = es3cActive() && authoritative;
    if (!es3cFeed) {
        // ES.2 / es3c-off blob-miss fallback (item 5): an avatar whose anim blob(s) missed GPU
        // residency on a prior authoritative dispatch stays CPU-authoritative — refuse the
        // authoritative feed (caller keeps the CPU staging path); never leave a dead/rest-
        // pose palette. The latch is PERSISTENT (erased only on a later successful dispatch)
        // and re-probes every 8th refusal (per-avatar count). Shadow feeds (authoritative=false)
        // are unaffected: scratch can safely carry a rest-pose oracle sample.
        if (authoritative && !g_authFailPrev.empty()) {
            auto it = g_authFailPrev.find(paletteId);
            if (it != g_authFailPrev.end() && (++it->second % 8u) != 0u) return -1;
        }
        // ES.2 fresh-slot gate (verify RESIDUAL-A): an authoritative feed whose palette has no
        // ALREADY-resident device slot stays CPU-authoritative this frame (the CPU path mints +
        // cold-fills + full-range-stages the fresh slot). Auth resumes next frame once it exists.
        if (authoritative) {
            uint32_t slotProbe = 0u;
            if (!Renderer_PaletteAuthSlot(paletteId, &slotProbe)) return -1;
        }
    }

    // ES.3b/ES.3c oracle sampling (refWM diet). Under the flip (es3cFeed) the sample decision
    // was made READ-ONLY in ProbeAuth (g_probeSample) so the caller could pick the full-solve
    // lane; commit it here (++g_es3FrameSampled). Off the flip, today's feed-time rotating
    // window: only a <=g_es3SampleN subset copies refWM (the ~10KB/avatar/frame memcpy dies for
    // every unsampled avatar). selChecksum stays FULL coverage (it folds the sel, not refWM).
    bool refValid;
    if (es3cFeed) {
        refValid = frameFeed().probeSample;
        if (refValid) ++frameFeed().es3FrameSampled;   // commit the probe's read-only decision
    } else if (es3OracleActive()) {
        refValid = false;
        const uint32_t feedIdx = (uint32_t)fed().size();   // index this accepted feed will take
        if ((g_globalFrame % (uint64_t)g_es3SampleEvery) == 0u
            && frameFeed().es3FrameSampled < g_es3SampleN
            && feedIdx >= g_es3RrCursor) {
            refValid = true;
            ++frameFeed().es3FrameSampled;
        }
    } else {
        refValid = true;   // oracle diet off => every feed carries refWM (ES.2 behaviour)
    }

    fed().emplace_back();
    FedAvatar& fa = fed().back();
    fa.hi = avatarHi; fa.lo = avatarLo;
    fa.paletteId = paletteId; fa.auth = authoritative;
    fa.refValid = refValid;
    fa.ovCount = ovCount < kBones ? ovCount : kBones;
    return (int32_t)(fed().size() - 1u);
}

namespace {
// The FILL half: the payload memcpys exactly as the old FeedAvatar tail wrote them
// (sel, refWM iff refValid, dist + zero tail, the first ovCount override entries).
// Pure function of its arguments + the entry's header; writes only `fa`.
inline void fillFedEntry(FedAvatar& fa,
                         const S2GJointSel* sel, const float* refWorldMats,
                         const float* distortions, uint32_t distFloatCount,
                         const int32_t* ovIdx, const float* ovPos, uint32_t ovCount) {
    std::memcpy(fa.sel, sel, kBones * sizeof(S2GJointSel));
    if (fa.refValid) std::memcpy(fa.refWM, refWorldMats, kMatFloats * sizeof(float));
    const uint32_t dn = distFloatCount < kDistFloats ? distFloatCount : kDistFloats;
    if (distortions && dn > 0) std::memcpy(fa.dist, distortions, dn * sizeof(float));
    for (uint32_t i = dn; i < kDistFloats; ++i) fa.dist[i] = 0.0f;
    const uint32_t oc = ovCount < kBones ? ovCount : kBones;
    for (uint32_t k = 0; k < oc; ++k) {
        fa.ovIdx[k] = ovIdx ? ovIdx[k] : -1;
        fa.ovPos[k*3+0] = ovPos ? ovPos[k*3+0] : 0.0f;
        fa.ovPos[k*3+1] = ovPos ? ovPos[k*3+1] : 0.0f;
        fa.ovPos[k*3+2] = ovPos ? ovPos[k*3+2] : 0.0f;
    }
}
} // namespace

void* S2G_Prod_FedSlotPtr(uint32_t fedIdx) {
    return fedIdx < fed().size() ? static_cast<void*>(&fed()[fedIdx]) : nullptr;
}

void S2G_Prod_FeedAvatarFill(void* fedSlot,
                             const S2GJointSel* sel, const float* refWorldMats,
                             const float* distortions, uint32_t distFloatCount,
                             const int32_t* ovIdx, const float* ovPos, uint32_t ovCount) {
    if (!fedSlot || !sel || !refWorldMats) return;
    fillFedEntry(*static_cast<FedAvatar*>(fedSlot), sel, refWorldMats,
                 distortions, distFloatCount, ovIdx, ovPos, ovCount);
}

// Serial re-fill of a scratch entry from the SAME inputs, then a byte-compare of every
// region Fill writes. A parallel fill that landed in the wrong entry, tore, or raced a
// reallocation shows here as mismatching bytes. negctl flips one scratch byte first.
uint32_t S2G_Prod_FeedFillOracle(const void* fedSlot,
                                 const S2GJointSel* sel, const float* refWorldMats,
                                 const float* distortions, uint32_t distFloatCount,
                                 const int32_t* ovIdx, const float* ovPos, uint32_t ovCount,
                                 bool negctl) {
    if (!fedSlot || !sel || !refWorldMats) return 0u;
    const FedAvatar& live = *static_cast<const FedAvatar*>(fedSlot);
    static FedAvatar scratch;                       // render-thread only; ~15 KB, keep off-stack
    scratch.refValid = live.refValid;
    scratch.ovCount  = live.ovCount;
    fillFedEntry(scratch, sel, refWorldMats, distortions, distFloatCount, ovIdx, ovPos, ovCount);
    if (negctl) reinterpret_cast<unsigned char*>(scratch.sel)[0] ^= 0x01u;
    auto cmpBytes = [](const void* a, const void* b, size_t n) -> uint32_t {
        const unsigned char* pa = static_cast<const unsigned char*>(a);
        const unsigned char* pb = static_cast<const unsigned char*>(b);
        uint32_t d = 0u;
        for (size_t i = 0; i < n; ++i) d += (pa[i] != pb[i]) ? 1u : 0u;
        return d;
    };
    uint32_t mism = 0u;
    mism += cmpBytes(scratch.sel,  live.sel,  kBones * sizeof(S2GJointSel));
    if (live.refValid) mism += cmpBytes(scratch.refWM, live.refWM, kMatFloats * sizeof(float));
    mism += cmpBytes(scratch.dist, live.dist, kDistFloats * sizeof(float));
    const uint32_t oc = live.ovCount < kBones ? live.ovCount : kBones;
    mism += cmpBytes(scratch.ovIdx, live.ovIdx, oc * sizeof(int32_t));
    mism += cmpBytes(scratch.ovPos, live.ovPos, oc * 3u * sizeof(float));
    return mism;
}

// The original entry point, now Reserve-then-Fill — byte-identical to the pre-split body.
bool S2G_Prod_FeedAvatar(uint64_t avatarHi, uint64_t avatarLo,
                         uint32_t paletteId, bool authoritative,
                         const S2GJointSel* sel,
                         const float* refWorldMats,
                         const float* distortions, uint32_t distFloatCount,
                         const int32_t* ovIdx, const float* ovPos, uint32_t ovCount) {
    const int32_t idx = S2G_Prod_FeedAvatarReserve(avatarHi, avatarLo, paletteId, authoritative,
                                                   sel, refWorldMats, ovCount);
    if (idx < 0) return false;
    fillFedEntry(fed()[(size_t)idx], sel, refWorldMats, distortions, distFloatCount,
                 ovIdx, ovPos, ovCount);
    return true;
}

// ============================================================================
// ES.3c — probe-first + restW hygiene + mini-vs-full oracle sink.
// ============================================================================

bool S2G_Prod_Es3cActive() { return es3cActive(); }

uint32_t S2G_Prod_FeedSlotsRemaining() {
    const uint32_t cap = effectiveMaxFed();
    const size_t n = fed().size();
    return n >= (size_t)cap ? 0u : cap - (uint32_t)n;
}

// PROBE-FIRST (Move A). Folds EXACTLY FeedAvatar's accept checks so refusal is decided
// BEFORE the expensive eval+solve. The latch ++%8 increment lives HERE now (deleted from
// FeedAvatar's es3cFeed path) so it can never double-count. Read-only for the sample
// decision (FeedAvatar commits ++g_es3FrameSampled). Only meaningful under the flip; the
// caller gates the call on S2G_Prod_Es3cActive() && authActive.
bool S2G_Prod_ProbeAuth(uint32_t paletteId, bool* outSample) {
    if (outSample) *outSample = false;
    if (!S2G_Prod_Armed()) return false;
    // == S2G_Prod_AuthActive() body (armed + lever + live GPU path) — the frame-global gate.
    if (!(g_authLever == 1 && g_inited && g_skelUploaded && !g_initFailed)) return false;
    if (!Renderer_S2gAuthUsable()) return false;
    if (fed().size() >= effectiveMaxFed()) return false;    // per-frame cap
    // ES.3c force-full one-shot (F1 / restW hygiene): consume + refuse ONCE so the next
    // frame's full CPU solve + both-FIF dirty restores blob-independent convergence.
    if (!g_forceFullNext.empty()) {
        auto fit = g_forceFullNext.find(paletteId);
        if (fit != g_forceFullNext.end()) { g_forceFullNext.erase(fit); return false; }
    }
    // Blob-miss latch (MOVED here from FeedAvatar): re-probe every 8th refusal (per-avatar
    // count). Refusing keeps the avatar CPU-authoritative; both FIFs converge via the dirty.
    if (!g_authFailPrev.empty()) {
        auto it = g_authFailPrev.find(paletteId);
        if (it != g_authFailPrev.end() && (++it->second % 8u) != 0u) return false;
    }
    // Fresh-slot gate: no ALREADY-resident device slot => CPU-authoritative this frame (the
    // full solve mints + cold-fills the fresh slot). Auth resumes next frame once it exists.
    uint32_t slotProbe = 0u;
    if (!Renderer_PaletteAuthSlot(paletteId, &slotProbe)) return false;
    // Accept. The oracle-sample decision (read-only) picks the full-solve+compare subset.
    frameFeed().probeSample = es3FullSampleWouldSample();
    if (outSample) *outSample = frameFeed().probeSample;
    return true;
}

// F1 / restW hygiene: force this palette's NEXT probe to refuse. One-shot; engine-internal
// callers (echo blob-miss) and the inert Renderer_ wrapper both land here.
void S2G_Prod_ForceFullNext(uint32_t paletteId) { g_forceFullNext.insert(paletteId); }

// ES.3c mini-vs-full oracle sink (called from anim_solve for the sampled subset).
void S2G_Prod_NoteMiniVsFull(uint32_t mismRows, uint32_t rowsCompared, float maxAbsDiff) {
    frameFeed().miniMism += mismRows;
    frameFeed().miniRows += rowsCompared;
    if (maxAbsDiff > frameFeed().miniMaxDiff) frameFeed().miniMaxDiff = maxAbsDiff;
}

void S2G_Prod_RecordDispatch(S2GProdFrameFeed& snapshot, void* cmdV, uint32_t fif,
                             void* jointSSBODevice) {
    struct ActiveScope {
        S2GProdFrameFeed::Impl* previous;
        explicit ActiveScope(S2GProdFrameFeed::Impl* active) : previous(g_activeFeed) { g_activeFeed = active; }
        ~ActiveScope() { g_activeFeed = previous; }
    } active(snapshot._impl.get());
    g_accMiniVsFullMism += frameFeed().miniMism;
    g_accMiniVsFullRows += frameFeed().miniRows;
    g_accMiniVsFullMaxDiff = std::max(g_accMiniVsFullMaxDiff,
                                      static_cast<double>(frameFeed().miniMaxDiff));
    if (!S2G_Prod_Armed()) return;
    memcpyResolve();   // S2GMEMCPY: resolve the lane + diagnostics once, before harvestFif
    // Clear any accumulated feed on a dead/uninitialised path so g_fed can't pin stale
    // FedAvatar entries after a fail-soft. (blocker-fold #3) With the Armed() gate above
    // this is normally unreachable via g_initFailed, but stays defensive for ctx/device
    // teardown where Armed() is still nominally true.
    if (!g_ctx || g_ctx->device == VK_NULL_HANDLE || g_initFailed) { fed().clear(); return; }
    if (fif >= kFif) return;
    VkCommandBuffer cmd = static_cast<VkCommandBuffer>(cmdV);

    g_winFrames++;
    g_didAuthWrite = false;   // per-frame; set true only if the AUTH dispatch writes _jointSSBO
    petFoldFrame();           // [S2G-PET]: no-op on an empty watch set; before every early return below

    // 1) harvest previous same-FIF submission (fence already waited by the engine).
    harvestFif(fif);

    if (g_ctx->deviceLostSeen.load(std::memory_order_acquire)) {
        fprintf(stderr, "[S2G-V1] device lost — disabling S2g\n");
        g_initFailed = true; fed().clear(); echoClearAll(); maybePrintWindow(); return;
    }

    if (!g_inited) {
        if (!lazyInit()) { fed().clear(); echoClearAll(); maybePrintWindow(); return; }
        g_inited = true;
    }

    const uint32_t nFed = (uint32_t)fed().size();
    // ES.3a echo reachability: a lone/sparse throttled avatar recomputes on ONE parity, so
    // its OFF-parity frames have nFed==0 while a held echo IS queued — exactly the scene the
    // echo exists to converge (ES.3c body-break class). Fall through to the shared build so
    // that echo dispatches even with zero real feeds. The real loop runs 0 times (nDisp==0),
    // fedTransitions + globalFrame + window print land on the shared tail, and PrepareEcho
    // already resolved every queued pid's slot. SHADOW: the echo still writes scratch g_out
    // (inert) — this only stops echoCount under-reporting. When echo is off / disarmed the
    // condition below is byte-identical to the ES.2 early return.
    const bool echoQueuedFrame = es3EchoActive() && !echoQueued().empty();
    if (nFed == 0 && !echoQueuedFrame) {
        // No feeds this frame: every previously-fed avatar is a fed->unfed edge (its
        // CPU staging path resumes this frame). Per-frame, never sticky.
        if (g_authLever == 1 && !g_prevFedIds.empty()) {
            g_accFedTrans += (uint32_t)g_prevFedIds.size();
            g_prevFedIds.clear();
        }
        g_globalFrame++; fed().clear(); maybePrintWindow(); return;
    }

    bool recordedCopies = false;
    if (ensureSkeletonUpload(cmd)) recordedCopies = true;
    if (!g_skelUploaded) { g_globalFrame++; fed().clear(); maybePrintWindow(); return; }  // S0 not ready

    // ES.2: frame-global authoritative decision. All fed avatars this frame carry the SAME
    // feed-time S2G_Prod_AuthActive() value (residency/init globals only move between
    // frames), so g_fed[0].auth IS the frame decision — and it matches what the CPU did
    // (skip staging vs keep). Never re-derived post-init for a fed frame, which is what keeps
    // the warm-up frame free of a CPU+GPU double-write to the same slot. An echo-only frame
    // (nFed==0) has no g_fed[0] — derive the identical frame-global decision from
    // S2G_Prod_AuthActive() (equal to this frame's feed-time value; g_inited + g_skelUploaded
    // already hold here, so it resolves true whenever the echo reached this frame).
    const bool authFrame = (g_authLever == 1) && (nFed > 0 ? fed()[0].auth : S2G_Prod_AuthActive());
    VkBuffer   jointDev  = static_cast<VkBuffer>(jointSSBODevice);
    // ES.3c (Move B): route the echo to the DEVICE _jointSSBO (else the v1 scratch g_out). One
    // predicate drives BOTH the per-entry outBase AND the 5b descriptor re-point, so they can
    // never disagree (a device outBase with a scratch binding = OOB scratch write, and vice versa).
    // FOLD blocker (post-demote WW): ALSO gate on S2gAuthUsable. After a persistent-pool
    // exhaustion latch (_palSparseDisabled) the engine falls back to the LEGACY bump path (writes
    // _jointSSBO from offset 0, fed-set ignored) while Renderer_PaletteAuthSlot still resolves
    // STALE _palResident offsets — a device echo there would WW-race the bump upload at
    // overlapping offsets. Neither es3cActive() nor S2G_Prod_AuthActive() folds usability, so fold
    // it here (PrepareEcho also early-returns under the flip when !usable = defense-in-depth).
    const bool echoToDevice = es3cActive() && Renderer_S2gAuthUsable() && (jointDev != VK_NULL_HANDLE);
    // Defensive (should-never-happen: _jointSSBO exists whenever the engine renders):
    // no device target => skip this frame's REAL dispatch cleanly (advance + clear + print).
    // Only the real dispatch needs jointDev; an echo-only frame drives g_out scratch.
    if (nFed > 0 && authFrame && jointDev == VK_NULL_HANDLE) { g_globalFrame++; fed().clear(); maybePrintWindow(); return; }

    // ES.2: re-point binding 5 (OutBuf) for THIS fif to the authoritative device
    // _jointSSBO[fif] (AUTH) or the v1 scratch g_out[fif]. Cached — updated only on a
    // change; safe because the frame fence retired this fif's last submission first.
    // Only the REAL dispatch binds g_ds[fif]; an echo-only frame (nFed==0) drives g_dsEcho
    // (binding-5 pinned to g_out) and never binds g_ds — skip the re-point (avoids pointing
    // g_ds at a null jointDev on the echo-only defensive path).
    if (nFed > 0) {
        VkBuffer want = authFrame ? jointDev : g_out[fif].buf;
        if (g_boundOut[fif] != want) {
            VkDescriptorBufferInfo bi = { want, 0, VK_WHOLE_SIZE };
            VkWriteDescriptorSet wr = {};
            wr.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            wr.dstSet = g_ds[fif]; wr.dstBinding = 5u; wr.descriptorCount = 1;
            wr.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wr.pBufferInfo = &bi;
            vkUpdateDescriptorSets(g_ctx->device, 1, &wr, 0, nullptr);
            g_boundOut[fif] = want;
        }
    }

    // 2)+3) build per-FIF batch SSBOs + resolve blob residency. Under AUTH the fed
    // list is COMPACTED to avatars whose device palette slot resolves this frame (the
    // drawn ones — updateJointSSBO assigned _palResident before this call); a fed-but-
    // undrawn avatar has no slot to write and no reader, so it is dropped from the
    // dispatch. Under v1 shadow no avatar is dropped (d==a, byte-identical to before).
    g_stageUsed = 0;
    GpuSelC* selMap  = static_cast<GpuSelC*>(g_sel[fif].map);
    float*   distMap = static_cast<float*>(g_dist[fif].map);
    OvrC*    ovMap   = static_cast<OvrC*>(g_ovr[fif].map);
    TableC*  tblMap  = static_cast<TableC*>(g_tbl[fif].map);
    FifPending& pend = g_pending[fif];

    uint32_t dispFed[kMaxFed];        // dispatch idx -> source fed idx (oracle refWM)
    uint32_t dispSlotJ[kMaxFed];      // dispatch idx -> device slot joint offset (AUTH readback)
    uint32_t d = 0;                   // compacted dispatch index
    uint32_t tblHigh = 0;             // S2GMEMCPY: high-water of g_stgTbl indices written
    // ES.2 blob-miss latch: PERSISTENT (verify RESIDUAL-B) — entries are erased only
    // on a successful authoritative dispatch of that avatar (below), never by frame
    // count; latched avatars re-probe via the 1-in-8 feed cadence. An unconditional
    // per-frame clear oscillated accept/refuse against the FIF parity under a
    // permanent miss and starved the accept-parity FIF. Defensive clamp only: stale
    // post-TP pid re-mints are inert but unbounded over hours.
    if (g_authFailPrev.size() > 8192u) g_authFailPrev.clear();
    // ES.3a defensive clamp (mirrors the latch clamp): the echo cache is bounded by the
    // per-avatar EchoClear at every departure/free + the TP full clear; a pid-churn leak
    // is inert but unbounded over hours.
    // FIF-arm 2026-07-30: was `g_echoPend[1u - fif]` — binary-only complement. The array
    // is correctly sized by kFif, but `1u - 2u` underflows to 0xFFFFFFFF (the fif>=kFif
    // guard at :1053 now lets fif==2 through), giving a wild unordered_map. The echo
    // target is the NEXT fif, which is the previous form's meaning at depth 2.
    if (es3EchoActive() && g_echoPend[kEchoOtherFif(fif)].size() > 8192u) g_echoPend[kEchoOtherFif(fif)].clear();
    for (uint32_t a = 0; a < nFed; ++a) {
        FedAvatar& fa = fed()[a];

        uint32_t outBase;
        if (authFrame) {
            uint32_t slotJ = 0u;
            if (!Renderer_PaletteAuthSlot(fa.paletteId, &slotJ)) continue;  // undrawn/no slot => drop
            outBase       = slotJ * 16u;   // col-major write straight into the device slot
            dispSlotJ[d]  = slotJ;
        } else {
            outBase       = d * kMatFloats;   // v1 scratch g_out slot (compact)
            dispSlotJ[d]  = 0u;               // unused (shadow reads g_out by dispatch idx)
        }

        const uint32_t selBase  = d * kBones;
        const uint32_t distBase = d * kDistFloats;
        const uint32_t ovrBase  = d * kBones;
        // S2GMEMCPY S1: staged, flushed as one prefix memcpy after the loop. The old
        // path wrote tblMap[d] here and only advanced d on success, so tblMap[k] ends
        // holding the LAST value written at index k; g_stgTbl ends holding exactly the
        // same thing and the flush copies the high-water prefix => byte-identical.
        stageTbl(d, TableC{ outBase, selBase, distBase, ovrBase }, tblMap);
        if (d + 1u > tblHigh) tblHigh = d + 1u;

        uint32_t entryCk = 0u;
        const bool blobMiss = emitEntry(fa.sel, fa.dist, fa.ovIdx, fa.ovPos, fa.ovCount,
                                        selMap + selBase, ovMap + ovrBase, distMap + distBase,
                                        cmd, fif, &recordedCopies, &entryCk);
        // ES.2 blob-miss guard: under the authoritative flip a rest-pose write would land
        // COL-MAJOR straight in the avatar's LIVE device slot (its CPU staging write was
        // already skipped at feed time via the fed mark) = a visible T-pose/limb snap on
        // a drawn avatar. DROP the whole avatar from the AUTH dispatch (do NOT ++d — the
        // next avatar reuses this compacted slot), so its slot keeps last frame's pose,
        // and latch the palette id so S2G_Prod_FeedAvatar keeps it CPU-authoritative NEXT
        // frame (item 5 fail-soft; blocker-1's dirty marks then converge both FIFs). In
        // shadow (authFrame=false) the benign per-joint rest fill stays — the oracle flags
        // the residency gap (withinBand<100%) without any live render harm.
        if (authFrame && blobMiss) { g_authFailPrev.emplace(fa.paletteId, 0u); continue; }
        // Fully-resident authoritative dispatch => release any standing blob-miss latch
        // (the retry succeeded; the avatar returns to GPU-authoritative every frame).
        if (authFrame && !g_authFailPrev.empty()) g_authFailPrev.erase(fa.paletteId);
        // ES.3a: arm the OTHER fif's echo cache with THIS real authoritative dispatch's
        // inputs (red-team F3: ONLY real feeds arm; echo dispatches never re-arm). The
        // held-frame that OWNS 1-fif re-dispatches these identical inputs to converge that
        // fif. refWM retained only for the oracle-sampled subset (F6).
        if (authFrame && es3EchoActive()) {
            EchoEntry& ee = g_echoPend[kEchoOtherFif(fif)][fa.paletteId];   // FIF-arm 2026-07-30: was 1u - fif
            std::memcpy(ee.sel,  fa.sel,  kBones * sizeof(S2GJointSel));
            std::memcpy(ee.dist, fa.dist, kDistFloats * sizeof(float));
            ee.ovCount = fa.ovCount;
            for (uint32_t k = 0; k < fa.ovCount; ++k) {
                ee.ovIdx[k]     = fa.ovIdx[k];
                ee.ovPos[k*3+0] = fa.ovPos[k*3+0];
                ee.ovPos[k*3+1] = fa.ovPos[k*3+1];
                ee.ovPos[k*3+2] = fa.ovPos[k*3+2];
            }
            ee.refValid = fa.refValid;
            if (fa.refValid) std::memcpy(ee.refWM, fa.refWM, kMatFloats * sizeof(float));
            // Stale cross-parity gate: THIS fif's device slot was just written fresher by
            // this real dispatch, so any surviving g_echoPend[fif] entry for this pid is
            // provably stale (a pre-cadence-transition pose armed while the avatar was
            // cadence-1). Left in place it would (ES.3c-latent) overwrite the fresh pose on
            // a later held fif frame AND (ES.3a-live) fire the echo blob-miss path when its
            // OLD anim blobs LRU-evict — latching g_authFailPrev and oscillating the avatar
            // into the FeedAvatar 1-in-8 CPU-refusal lane indefinitely (arms only ever hit
            // the OTHER parity, so parity-locked avatars never overwrite it). Erasing it
            // keeps the invariant "an echo entry is always exactly one real dispatch old"
            // and turns echoBlobMiss into a true anomaly counter.
            g_echoPend[fif].erase(fa.paletteId);
        }
        pend.cpuCk[d] = entryCk;      // S2GMEMCPY S5: folded into emitEntry (cached source)
        dispFed[d]    = a;
        ++d;
    }
    const uint32_t nDisp = d;
    flushTbl(tblMap, tblHigh);   // S2GMEMCPY S1: ONE sequential run for the table
    // [S2G-PET]: dispatched = accepted AND its device slot resolved this frame (drawn).
    if (!frameFeed().petWatch.empty()) {
        for (uint32_t i = 0; i < nDisp; ++i) {
            const FedAvatar& fa = fed()[dispFed[i]];
            if (petWatched(frameFeed(), fa.hi, fa.lo))
                if (PetAcc* a = petAcc(fa.hi, fa.lo, false)) ++a->disp;
        }
    }

    // ES.2 fedTransitions (AUTH only): edges present last frame but not this frame.
    if (authFrame) {
        std::unordered_set<uint32_t> curFedIds;
        curFedIds.reserve(nDisp);
        for (uint32_t i = 0; i < nDisp; ++i) curFedIds.insert(fed()[dispFed[i]].paletteId);
        for (uint32_t id : g_prevFedIds) if (curFedIds.find(id) == curFedIds.end()) g_accFedTrans++;
        g_prevFedIds.swap(curFedIds);
    } else if (g_authLever == 1 && !g_prevFedIds.empty()) {
        g_accFedTrans += (uint32_t)g_prevFedIds.size();   // warm-up / all dropped => all unfed
        g_prevFedIds.clear();
    }

    // ES.3a: build this frame's ECHO batch — the held avatars (fed on the OTHER fif, NOT
    // fed this frame) re-dispatched to converge THIS fif. SHADOW: the echo compute writes
    // the v1 scratch g_out via the dedicated g_dsEcho set (binding 5 pinned to g_out) —
    // never the device slot, no s2gFed mark, no dirty-erase. Built into DEDICATED echo SSBOs
    // (index space [0,nEcho)) so it rides the same command buffer as the real device dispatch
    // with zero buffer/index contention. Echo entries are EXCLUDED from dispFed / g_prevFedIds
    // (red-team F5 — the fedTransitions block above only saw the real dispFed set). Populated
    // only under the flip (authFrame); g_echoQueued is empty otherwise.
    uint32_t nEcho = 0;
    uint32_t echoSampleLocal[kSample]; uint32_t echoNSamp = 0;
    EchoPending& epend = g_echoPending[fif];
    if (authFrame && es3EchoActive() && !echoQueued().empty()) {
        std::unordered_set<uint32_t> fedPidSet;    // echoed-and-fed guard (must stay empty)
        fedPidSet.reserve(nFed);
        for (uint32_t a = 0; a < nFed; ++a) fedPidSet.insert(fed()[a].paletteId);

        GpuSelC* eSelMap  = static_cast<GpuSelC*>(g_echoSel[fif].map);
        float*   eDistMap = static_cast<float*>(g_echoDist[fif].map);
        OvrC*    eOvMap   = static_cast<OvrC*>(g_echoOvr[fif].map);
        TableC*  eTblMap  = static_cast<TableC*>(g_echoTbl[fif].map);
        auto& epMap = g_echoPend[fif];

        for (uint32_t qi = 0; qi < echoQueued().size() && nEcho < kMaxFed; ++qi) {
            const uint32_t pid = echoQueued()[qi];
            auto eit = epMap.find(pid);
            if (eit == epMap.end()) continue;                        // consumed/cleared meanwhile
            if (fedPidSet.count(pid) != 0) { ++g_accEchoFedSame; continue; }  // INVARIANT breach (must be 0)
            uint32_t slotJ = 0u;
            if (!Renderer_PaletteAuthSlot(pid, &slotJ)) {
                // Slot vanished between PrepareEcho and here. Under the flip PrepareEcho ALREADY
                // marked this pid s2gFed (=> updateJointSSBO skipped its CPU staging AND Move C
                // erased its both-FIF dirty), so the other FIF now has NO writer this frame and NO
                // CPU backstop => the held avatar can render a stale/rest pose (the alternate-frame
                // T-pose class). Force its NEXT frame to a full CPU solve + both-FIF dirty
                // (blob-independent recovery, same fold as the echo blob-miss path) and drop the
                // pend entry so a stale cached pose can't fire later. Shadow (es3c off) keeps the
                // original retain-and-retry (its echo write is inert; the CPU dirty still converges).
                if (es3cActive()) { g_forceFullNext.insert(pid); epMap.erase(eit); }
                continue;
            }
            EchoEntry& ee = eit->second;

            const uint32_t e = nEcho;
            // ES.3c (Move B): write the held pose straight into the DEVICE slot (col-major,
            // the same target the real dispatch uses — disjoint pid => disjoint offset, no
            // barrier). ES.3a shadow: the v1 scratch g_out slot (inert). slotJ resolved above.
            const uint32_t outBase  = echoToDevice ? (slotJ * 16u) : (e * kMatFloats);
            const uint32_t selBase  = e * kBones;
            const uint32_t distBase = e * kDistFloats;
            const uint32_t ovrBase  = e * kBones;

            // S2GMEMCPY: same shared build as the real loop (these 35 lines were a
            // verbatim duplicate of :1500-1555 before this rung). No checksum here —
            // the echo batch has no g_meta compare (echo is oracle'd by Frobenius).
            const bool blobMiss = emitEntry(ee.sel, ee.dist, ee.ovIdx, ee.ovPos, ee.ovCount,
                                            eSelMap + selBase, eOvMap + ovrBase, eDistMap + distBase,
                                            cmd, fif, &recordedCopies, nullptr);
            // Echo blob-miss (red-team F1): the held avatar's blob was evicted between its real
            // recompute and this echo. Latch g_authFailPrev so the NEXT real recompute probes FALSE.
            // Under the flip ALSO force-full its NEXT frame AND ERASE the pend entry (FOLD blocker):
            // Move C erased the CPU dirty backstop, so recovery is the force-full full CPU solve
            // (both-FIF dirty). RETAINING the entry would defeat that — the next own-fif PrepareEcho
            // re-queues it, re-marks the pid s2gFed, and Move C then erases the force-full's other-
            // FIF dirty BEFORE it drains: permanent other-FIF starvation under a persistent miss
            // (and a stale cached pose fired over the fresh solve under a transient one). Erasing
            // lets the force-full dirty survive + drain on the next own-fif frame = blob-INDEPENDENT
            // convergence, bounded by next-recompute+1 (the declared residual). ES.3a-shadow keeps
            // the retain (the echo write is inert there, and force-full is not set).
            if (blobMiss) {
                g_authFailPrev.emplace(pid, 0u);
                if (es3cActive()) {
                    g_forceFullNext.insert(pid);
                    epMap.erase(eit);   // loop iterates g_echoQueued (not epMap) => erase is safe
                }
                ++g_accEchoBlobMiss; continue;
            }

            stageTbl(e, TableC{ outBase, selBase, distBase, ovrBase }, eTblMap);
            // Echo oracle sample (red-team F6 + ES.3c ECHO-DEVICE oracle, re-land bar #1). Keep the
            // ORIGINAL fed-frame refWM for the sampled entries + record the readback SOURCE as a
            // FLOAT offset into the buffer the echo just wrote:
            //   * ES.3a shadow  -> g_out scratch @ echo-local e*kMatFloats.
            //   * ES.3c flip     -> the LIVE device _jointSSBO slot @ slotJ*16 (the same bytes the
            //     vertex shader reads). This is the ONLY verification of the re-routed device echo
            //     write. Under the flip the OLD scratch-compare was inert (echoOracleCompared==0),
            //     so the far-avatar T-pose (echo other-FIF write producing rest bytes) shipped
            //     completely blind. The refWM is a FULL 159-joint pose ONLY for oracle-sampled
            //     avatars (they run the full solve, not the mini lane), so the compare is valid
            //     over all 159 rows; a rest/T-pose device write lands ~every mat out of band.
            if (ee.refValid && echoNSamp < kSample) {
                std::memcpy(epend.ref[echoNSamp], ee.refWM, kMatFloats * sizeof(float));
                echoSampleLocal[echoNSamp] = echoToDevice ? (slotJ * 16u) : (e * kMatFloats);
                ++echoNSamp;
            }
            epMap.erase(eit);   // F3: recorded => erase (no re-arm; the held pose now sits on both fifs)
            ++nEcho; ++g_accEchoCount;
        }
        flushTbl(eTblMap, nEcho);   // S2GMEMCPY S1 (echo): contiguous [0,nEcho)
    }
    echoQueued().clear();

    if (nDisp == 0 && nEcho == 0) { g_globalFrame++; fed().clear(); maybePrintWindow(); return; }  // nothing resolvable
    const bool anyReadback = (nDisp > 0) || (echoNSamp > 0);

    // 4) barrier: transfer(copies) -> compute(read). Covers BOTH the real + echo blob copies.
    if (recordedCopies) {
        VkMemoryBarrier mb = {}; mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT; mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                             0, 1, &mb, 0, nullptr, 0, nullptr);
    }

    // 5) THE real batched dispatch (device or v1 scratch). Under AUTH the writes land in
    // disjoint _jointSSBO slots (by _palResident offset); the widened barrier in
    // recordSkinnedSSBOUpload (engine) orders compute-write -> vertex-read.
    if (nDisp > 0) {
        if (g_haveTs) { vkCmdResetQueryPool(cmd, g_qpool[fif], 0, 2);
                        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, g_qpool[fif], 0); }
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, g_pipe);
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, g_pl, 0, 1, &g_ds[fif], 0, nullptr);
        const uint32_t pc[3] = { g_cvBaseStart, g_numCv, nDisp };
        vkCmdPushConstants(cmd, g_pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof(pc), pc);
        const uint32_t groups = (nDisp * kBones + kLocalSizeX - 1u) / kLocalSizeX;
        vkCmdDispatch(cmd, groups, 1, 1);
        if (g_haveTs) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, g_qpool[fif], 1);
        if (authFrame) g_didAuthWrite = true;
    }

    // 5b) echo dispatch via g_dsEcho. ES.3a shadow: -> v1 scratch g_out (binding 5 pinned).
    // ES.3c flip (Move B): -> the DEVICE _jointSSBO[fif] at each held avatar's resolved slot
    // (re-point binding 5 to jointDev, cached like the real dispatch's g_boundOut — the frame
    // fence retired this fif's last submission first). Disjoint output (held vs fed pids =>
    // disjoint device offsets) + disjoint batch buffers => no barrier between the two compute
    // dispatches (they may overlap; both only READ skel+blob). The widened compute->vertex
    // barrier in recordSkinnedSSBOUpload covers the echo's device write too (g_didAuthWrite).
    if (nEcho > 0) {
        const VkBuffer echoOut = echoToDevice ? jointDev : g_out[fif].buf;
        if (g_boundOutEcho[fif] != echoOut) {
            VkDescriptorBufferInfo bi = { echoOut, 0, VK_WHOLE_SIZE };
            VkWriteDescriptorSet wr = {};
            wr.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            wr.dstSet = g_dsEcho[fif]; wr.dstBinding = 5u; wr.descriptorCount = 1;
            wr.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wr.pBufferInfo = &bi;
            vkUpdateDescriptorSets(g_ctx->device, 1, &wr, 0, nullptr);
            g_boundOutEcho[fif] = echoOut;
        }
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, g_pipe);
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, g_pl, 0, 1, &g_dsEcho[fif], 0, nullptr);
        const uint32_t epc[3] = { g_cvBaseStart, g_numCv, nEcho };
        vkCmdPushConstants(cmd, g_pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof(epc), epc);
        const uint32_t egroups = (nEcho * kBones + kLocalSizeX - 1u) / kLocalSizeX;
        vkCmdDispatch(cmd, egroups, 1, 1);
        if (echoToDevice) g_didAuthWrite = true;   // echo wrote the device => widen the barrier
    }

    // 6) barrier: compute-write (real scratch/device + echo scratch) -> transfer-read for
    // the oracle sample copies. (The vertex-read ordering is the engine's widened
    // recordSkinnedSSBOUpload barrier; this one only guards the readbacks.)
    if (anyReadback) {
        VkMemoryBarrier mb = {}; mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        mb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT; mb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                             0, 1, &mb, 0, nullptr, 0, nullptr);
    }

    // 7) real round-robin sample readback (deferred oracle; no render-path stall). AUTH reads
    // the device slot (jointDev @ slotJoint*16); v1 reads scratch g_out (@ dispatchIdx*kMatFloats).
    // GPU element col-major, stored refWM row-major (harvestFif maps scratch[c*4+r] vs cpuRef[r*4+c]).
    if (nDisp > 0) {
        if (es3OracleActive() || es3cActive()) {
            // ES.3b/ES.3c: sample ONLY the feed-time refValid entries (dispatch-time RR removed).
            // Under the flip this is MANDATORY, not just the diet: unsampled feeds carry NO refWM
            // (mini lane never copies it), so the every-feed RR branch would compare garbage.
            uint32_t cmp[kMaxFed]; uint32_t nc = 0;
            for (uint32_t di = 0; di < nDisp; ++di) if (fed()[dispFed[di]].refValid) cmp[nc++] = di;
            const uint32_t nSamp = nc < kSample ? nc : kSample;
            pend.nFed = nDisp; pend.nSamples = nSamp;
            for (uint32_t s = 0; s < nSamp; ++s) {
                const uint32_t di = cmp[(g_rrCursor + s) % nc];
                VkBufferCopy region{};
                region.srcOffset = authFrame ? (VkDeviceSize)dispSlotJ[di] * 16u * sizeof(float)
                                             : (VkDeviceSize)di * kMatFloats * sizeof(float);
                region.dstOffset = (VkDeviceSize)s * kMatFloats * sizeof(float);
                region.size      = (VkDeviceSize)kMatFloats * sizeof(float);
                vkCmdCopyBuffer(cmd, authFrame ? jointDev : g_out[fif].buf, g_readback[fif].buf, 1, &region);
                pend.sampleFed[s] = di;
                std::memcpy(pend.ref[s], fed()[dispFed[di]].refWM, kMatFloats * sizeof(float));
                petMarkSample(pend, s, fed()[dispFed[di]]);
            }
            if (nc > 0) g_rrCursor = (g_rrCursor + nSamp) % nc;
            pend.valid = true;
        } else {
            // ES.3b OFF: today's every-feed refWM + dispatch-time round-robin (byte-identical).
            const uint32_t nSamp = nDisp < kSample ? nDisp : kSample;
            pend.nFed = nDisp; pend.nSamples = nSamp;
            for (uint32_t s = 0; s < nSamp; ++s) {
                const uint32_t di = (g_rrCursor + s) % nDisp;
                VkBufferCopy region{};
                region.srcOffset = authFrame ? (VkDeviceSize)dispSlotJ[di] * 16u * sizeof(float)
                                             : (VkDeviceSize)di * kMatFloats * sizeof(float);
                region.dstOffset = (VkDeviceSize)s * kMatFloats * sizeof(float);
                region.size      = (VkDeviceSize)kMatFloats * sizeof(float);
                vkCmdCopyBuffer(cmd, authFrame ? jointDev : g_out[fif].buf, g_readback[fif].buf, 1, &region);
                pend.sampleFed[s] = di;
                std::memcpy(pend.ref[s], fed()[dispFed[di]].refWM, kMatFloats * sizeof(float));
                petMarkSample(pend, s, fed()[dispFed[di]]);
            }
            g_rrCursor = (g_rrCursor + nSamp) % nDisp;
            pend.valid = true;
        }
    }

    // 7b) echo-device oracle readback (re-land bar #1). Copy the sampled echo outputs into
    // g_echoReadback for the next same-fif harvest (Frobenius-compare vs the cached refWM).
    //   * ES.3c flip  -> read the LIVE device _jointSSBO slot the echo just wrote (jointDev @
    //     slotJ*16) — the actual bytes the vertex shader will consume for the held avatar.
    //   * ES.3a shadow -> the scratch g_out slot (echo-local). echoSampleLocal[] already holds
    //     the FLOAT source offset for whichever buffer applies (device slotJ*16 / scratch
    //     e*kMatFloats). The compute->transfer barrier above (anyReadback) orders the echo's
    //     compute write before this transfer read; disjoint from the real readback's fed slots.
    if (echoNSamp > 0) {
        const VkBuffer echoSrcBuf = echoToDevice ? jointDev : g_out[fif].buf;
        for (uint32_t s = 0; s < echoNSamp; ++s) {
            VkBufferCopy region{};
            region.srcOffset = (VkDeviceSize)echoSampleLocal[s] * sizeof(float);
            region.dstOffset = (VkDeviceSize)s * kMatFloats * sizeof(float);
            region.size      = (VkDeviceSize)kMatFloats * sizeof(float);
            vkCmdCopyBuffer(cmd, echoSrcBuf, g_echoReadback[fif].buf, 1, &region);
        }
        epend.nSamples = echoNSamp;
        epend.valid = true;
    }

    // 8) barrier: (readback transfer-write + meta compute-write) -> host read.
    if (anyReadback) {
        VkMemoryBarrier mb = {}; mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_SHADER_WRITE_BIT;
        mb.dstAccessMask = VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                             VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &mb, 0, nullptr, 0, nullptr);
    }

    // ES.3b/ES.3c: advance the sampled feed-index window across the crowd (rotate on sampling
    // frames only; g_globalFrame is still THIS frame's value — it increments below). Under the
    // flip the rotation MUST run (it drives the full-solve+compare subset) even if the refWM
    // diet lever is off.
    if ((es3OracleActive() || es3cActive()) && (g_globalFrame % (uint64_t)g_es3SampleEvery) == 0u) {
        g_es3RrCursor += g_es3SampleN;
        if (g_es3RrCursor >= nFed) g_es3RrCursor = 0;
    }

    if (nDisp > 0) g_accDispatch++;
    g_globalFrame++;
    fed().clear();
    maybePrintWindow();
}

// ES.3a/ES.3c: called at the TOP of VulkanEngine::updateJointSSBO (all feeds + fed marks are
// complete by then — pokePhase 31 precedes beginFrame). Select the CURRENT fif's echo cache
// entries whose avatar was NOT fed this frame and whose device slot still resolves, and queue
// them for this frame's echo dispatch append (consumed in RecordDispatch). ES.3a shadow: NO
// s2gFed marks (device path stays exact ES.2). ES.3c flip: MARK each queued pid s2gFed here so
// its CPU staging is skipped + its both-FIF dirty erased (the device echo owns its slot). No-op
// unless armed + echo infra on + authoritative lever.
void S2G_Prod_PrepareEcho(S2GProdFrameFeed& snapshot, uint32_t currentFrame) {
    struct ActiveScope {
        S2GProdFrameFeed::Impl* previous;
        explicit ActiveScope(S2GProdFrameFeed::Impl* active) : previous(g_activeFeed) { g_activeFeed = active; }
        ~ActiveScope() { g_activeFeed = previous; }
    } active(snapshot._impl.get());
    if (!S2G_Prod_Armed()) return;         // resolves g_es3EchoShadow / g_authLever
    if (!es3EchoActive()) return;
    // FOLD blocker (post-demote WW): under the flip queued echoes dispatch to the DEVICE joint
    // SSBO. When the auth slot pool is unusable (persistent-pool exhaustion latch => the legacy
    // bump path owns the device buffer from offset 0), queue NOTHING and mark NOTHING — a device
    // echo at a stale _palResident offset would WW-race the bump upload. Shadow echo (es3cActive
    // false, writes the inert scratch) is unaffected.
    if (es3cActive() && !Renderer_S2gAuthUsable()) { echoQueued().clear(); return; }
    if (currentFrame >= kFif) return;
    echoQueued().clear();
    auto& epMap = g_echoPend[currentFrame];
    if (epMap.empty()) return;
    // "not fed this frame" (by paletteId) — a fed avatar's real dispatch converges its fif.
    std::unordered_set<uint32_t> fedPidSet;
    fedPidSet.reserve(fed().size());
    for (const auto& fa : fed()) fedPidSet.insert(fa.paletteId);
    const bool markFed = es3cActive();   // ES.3c: the device echo owns this held palette's slot
    for (const auto& kv : epMap) {
        const uint32_t pid = kv.first;
        if (fedPidSet.count(pid) != 0) continue;
        uint32_t slot = 0u;
        if (!Renderer_PaletteAuthSlot(pid, &slot)) continue;   // departed / no slot => skip (EchoClear at free)
        echoQueued().push_back(pid);
        // ES.3c (Move B/C): mark the held palette s2gFed BEFORE the staging loop so its CPU
        // transpose-gather write is skipped (the device echo writes its slot this frame) and
        // updateJointSSBO erases its lingering both-FIF dirty. A later RecordDispatch drop
        // (blob-miss / slot gone) leaves it 1-frame stale — bounded, healed by force-full.
        if (markFed) Renderer_S2gMarkFedPaletteForBody(pid);
    }
}

// ES.3a echo lifecycle. Full clear = the TP choke point (Renderer_PaletteClear) + fail-soft.
// Per-avatar clear = hooked into Renderer_PaletteGatherClear so every departure / appearance-
// invalidation free site that already drops the gather source also drops the echo cache entry
// (red-team F2: kills the reused-pid wrong-avatar-bytes lineage). Render-thread only.
void S2G_Prod_EchoClear() { echoClearAll(); }
void S2G_Prod_EchoClearPalette(uint32_t paletteId) {
    for (uint32_t f = 0; f < kFif; ++f) g_echoPend[f].erase(paletteId);
}

// [S2G-PET] watch-set queries for the PALSOLVE-MT oracle (render thread, the PetWatchSet thread;
// they read the persistent caller copy, so they answer the same whether S2G is armed or not).
uint32_t S2G_Prod_PetWatchCount() { return (uint32_t)g_petWatchCaller.size(); }
bool S2G_Prod_PetWatched(uint64_t avatarHi, uint64_t avatarLo) {
    for (const auto& w : g_petWatchCaller)
        if (w.first == avatarHi && w.second == avatarLo) return true;
    return false;
}
