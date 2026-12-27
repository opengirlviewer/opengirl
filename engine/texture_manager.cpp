#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tests/material_oracle/joint_recorder_internal.h"
// [HEAPWALK] process-heap probe (OPENGIRL_HEAP_AUDIT=1) needs Win32 Heap* + PSAPI.
// Define NOMINMAX / WIN32_LEAN_AND_MEAN BEFORE any include so the first windows.h
// pull-in (here or transitively) suppresses the min/max macros (std::min/max used
// below via <algorithm>) and trims the header.
#ifdef _WIN32
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  ifndef NOMINMAX
#    define NOMINMAX
#  endif
#  include <windows.h>
#  define PSAPI_VERSION 2       // route GetProcessMemoryInfo -> K32GetProcessMemoryInfo (kernel32, no -lpsapi)
#  include <psapi.h>            // PROCESS_MEMORY_COUNTERS_EX
#endif

/* [NOTMINE-3B] (2026-09-22, step 3b) profile-COVERAGE census counters.
 *
 * Deliberately file-scope globals with external linkage rather than a new renderer_* C
 * export: draw_builder.cpp (where the census prints) is in the SAME DLL, so an `extern`
 * declaration there links directly. That keeps the exe's import table byte-identical, so
 * step 3b needs no exe rebuild and no `.dll.a` copy over engine/build_baseline/Release --
 * the import-lib trap in the brief's section 3 is avoided rather than handled.
 *
 * These count UPLOAD EVENTS (what the texture path did), which is the cause side. The
 * four-way split over FACES (the effect side) lives in draw_builder.cpp; both are printed
 * together so a residual unknown share can be attributed to a cause rather than inferred. */
#include <atomic>
std::atomic<uint64_t> g_nm3bMeasuredQueued{0};      /* decode-path uploads queued (texels or format fact) */
std::atomic<uint64_t> g_nm3bCacheHitQueued{0};      /* TAM T2 cache-hit uploads queued (no texels exist)   */
std::atomic<uint64_t> g_nm3bProfileAdmitted{0};     /* profile writes that landed                          */
std::atomic<uint64_t> g_nm3bAdmittedInexact{0};     /* [3D] profile ADMITTED from an inexact (downscaled) decode */
std::atomic<uint64_t> g_nm3bWithheldUnmeasured{0};  /* no measurement at all -> profile withheld (cache hit)*/

#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "tel_phase.h"     // [TELPHASE R5b] periodic-gate de-clustering (ids 60-89)
#include "texture_manager.h"
#include "texture_role_plan.h"
#include "resource_manager.h"
#include "tam_bc7_cache.h"   // [TPFIX A2] tam::blockBytesForMipChain (malformed-payload test)
#include "renderer_api.h"
#include "vram_scale.h"    // VRAM auto-scale: the derived fallback budget (2026-08-12)
#include "vram_governor.h" // [VRAM-GOV] thresholds shared with the atlas grow/shrink (2026-09-13)
#include "tex_band_policy.h" // [AVDEMAND] F2 (Muddy's fix 2026-12-20): trigger, latch, distance bands
// [AVDEMAND] avatar_wait.cpp: the last census's atlas-held avatar count, and the latch Haskell reads (engine_avdemand_active).
void avatarWaitAtlasHeld(uint64_t& frame, uint32_t& heldAv);
void avDemandSetActive(bool on);

#include <cstdio>
#include <cstring>
#include <cstdlib>
#include <cstdint>
#include <chrono>
#include <thread>
#include <algorithm>

// ============================================================================
// ROUND 3 (2026-09-13): render-thread phase marker + stall watchdog. See the
// header. The watchdog is a detached thread started on the first processQueue;
// it reads two atomics and sleeps -- zero cost on the frame lane.
// ============================================================================
static std::atomic<const char*> s_rtPhase{"boot"};
static std::atomic<uint64_t>    s_rtFrame{0};
static std::atomic<uint64_t>    s_rtPhaseSeq{0};
void rtPhaseSet(const char* phase) {
    s_rtPhase.store(phase, std::memory_order_relaxed);
    s_rtPhaseSeq.fetch_add(1, std::memory_order_relaxed);
}
const char* rtPhaseGet() { return s_rtPhase.load(std::memory_order_relaxed); }
static void rtWatchdogStart() {
    static std::atomic<bool> started{false};
    if (started.exchange(true)) return;
    std::thread([]() {
        uint64_t lastFrame = s_rtFrame.load(std::memory_order_relaxed);
        uint64_t lastSeq   = s_rtPhaseSeq.load(std::memory_order_relaxed);
        int stalledFor = 0;
        for (;;) {
            std::this_thread::sleep_for(std::chrono::seconds(5));
            const uint64_t f = s_rtFrame.load(std::memory_order_relaxed);
            const uint64_t q = s_rtPhaseSeq.load(std::memory_order_relaxed);
            if (f != lastFrame || q != lastSeq) { lastFrame = f; lastSeq = q; stalledFor = 0; continue; }
            stalledFor += 5;
            if (stalledFor >= 10 && (stalledFor % 10) == 0) {
                fprintf(stderr, "[RT-WATCHDOG] STALL %ds: frame=%llu has not advanced, last render-thread phase=%s\n",
                        stalledFor, (unsigned long long)f, s_rtPhase.load(std::memory_order_relaxed));
                fprintf(stdout, "[RT-WATCHDOG] STALL %ds: frame=%llu has not advanced, last render-thread phase=%s\n",
                        stalledFor, (unsigned long long)f, s_rtPhase.load(std::memory_order_relaxed));
                fflush(stderr); fflush(stdout);
            }
        }
    }).detach();
}
#include <utility>

extern "C" void engine_nr_push_ready_uuid(const uint8_t* uuid);

// Objective Fix-1 eviction diagnostic gate (OPENGIRL_TEX_EVICT_DIAG=1). When off
// (default), the always-track of last-visible-frame + the [TexEvictDiag] log are
// skipped — the shipped frustum-aware protection (stampVisibleTextures protect=1
// refreshing the LRU stamp) is unaffected and stays default-ON.
static bool texEvictDiagOn() {
    static const bool v = []{
        const char* e = og_getenv("OPENGIRL_TEX_EVICT_DIAG");
        return e && e[0] == '1';
    }();
    return v;
}

// [BLURFIX] (lane B 2026-10-01; the block before evictResident explains it). Default ON; =0 = exact master behaviour.
static bool blurFixOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_BLURFIX"); return !(e && e[0] == '0'); }();
    return v;
}
// [BLURFIX] leg-only witness gauges (default OFF; deleted at arc close). Runs the bookkeeping in BOTH arms.
static bool blurWitnessOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_BLURFIX_WITNESS"); return e && e[0] == '1'; }();
    return v;
}

// [SENSOR-TRUTH] (lane-BUG 2026-10-19; memo P/lanes/lane-BUG_B0_SENSOR_TRUTH_2026-10-19.md). Default ON; =0 = exact
// master behaviour. ONE switch for both halves:
//   F1  the residency ledger (m_textureSizeBytes / m_liveTextureSizeBytes) books the bytes the image pool really
//       reserved (ledgerBytesFor). Master booked RGBA mip-0 units, 2.63-2.86x the true bytes for BC7 (MEASURED:
//       BoxName FSI, BoxName TestVenue), which held the 0.88 admission ceiling R1 latched while the device sat under target
//       and closed the Haskell sharpen gate at 109-138 % "fast" with textures at 42-52 % of the budget.
//   F2  getDeviceUseFrac: the governor's own drift-corrected device estimate, which the Haskell SHARPEN gate reads
//       instead of the texture-only fraction (demote + pressure floor stay on the texture fraction: a demote frees
//       pool occupancy, not driver commit, so a device-keyed demote can never satisfy itself; MeshEviction.hs 07-04).
static bool sensorTruthOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_TEX_SENSOR_TRUTH"); return !(e && e[0] == '0'); }();
    return v;
}

// Device bytes of one image recomputed from its format + mip chain: BC7 = 16 bytes per 4x4 block, else RGBA8.
// The [BC7-AUDIT] cross-check and the F1 fallback for a slot with no pool size share it.
static uint64_t analyticImageBytes(uint32_t w, uint32_t h, uint32_t mips, bool isBC7) {
    uint64_t an = 0;
    for (uint32_t m = 0; m < mips; ++m) {
        uint64_t mw = w >> m; if (mw == 0) mw = 1;
        uint64_t mh = h >> m; if (mh == 0) mh = 1;
        an += isBC7 ? (((mw + 3) / 4) * ((mh + 3) / 4) * 16ull) : (mw * mh * 4ull);
    }
    return an;
}

// PASS 2: pending uploads must recover when their owner reenters view. The old
// pressure gate only consulted the hint captured before asynchronous decoding.
// Default-ON; =0 is exactly the production admission predicate for same-binary A/B.
static bool texUploadRedriveOn() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_TEX_UPLOAD_REDRIVE");
        return !(e && (std::strcmp(e, "0") == 0 || std::strcmp(e, "false") == 0));
    }();
    return on;
}

// [JOURNALFIX] (2026-08-02, LOWS WAR battle 5) master gate for the retained-set
// content-mutation journal closures. DEFAULT-ON opt-OUT (OPENGIRL_JOURNALFIX=0
// restores the pre-fix behaviour VERBATIM) — this is the A/B arm for the off-tick
// [NRDRIFT] verdict, on ONE exe/DLL. The Haskell-side owner fan reads the same env.
static bool journalFixOn() {
    static const bool v = []{
        const char* e = og_getenv("OPENGIRL_JOURNALFIX");
        return !(e && e[0] == '0');
    }();
    return v;
}

// [MATFLIP] (2026-08-03) MONOTONE SOFT-ALPHA VERDICT — see texture_manager.h for the
// full defect note. DEFAULT-ON opt-OUT (OPENGIRL_SOFTALPHA_MONOTONE=0 restores the
// pre-fix behaviour VERBATIM), so a bench A/B runs on ONE exe + ONE DLL.
static bool softAlphaMonotoneOn() {
    static const bool v = []{
        const char* e = og_getenv("OPENGIRL_SOFTALPHA_MONOTONE");
        return !(e && e[0] == '0');
    }();
    return v;
}

// [NOTMINE-3B] (2026-09-22) The step-3b profile-write gate. DEFAULT ON, like every shipped
// feature here; OPENGIRL_NOTMINE_PROFGATE=0 is an opt-OUT that restores the pre-3b admit
// behaviour exactly (publish the profile unconditionally, defaults and blurred levels
// included). Its purpose is evidence, not configurability: the v3 census counter only exists
// in THIS binary, so without a lever the "before" unknown share could only be inferred from a
// build that cannot print it. With it, before/after is a true A/B on one binary, one kit and
// one capture, which is the standard step 3's subset numbers failed to meet.
static bool notmineProfileGateOn() {
    static const bool v = []{
        const char* e = og_getenv("OPENGIRL_NOTMINE_PROFGATE");
        return !(e && e[0] == '0');
    }();
    return v;
}

// Eager material rebind on texture REPLACEMENT (cross-texture flash fix).
// When a UUID already in m_textureMap gets a new handle (progressive
// refinement in processQueue / re-fit downgrade in processDowngradeQueue),
// materials still reference the OLD handle in their params and the OLD
// VkImageView in their descriptor sets. Default ON (project rule);
// OPENGIRL_TEX_EAGER_REBIND=0 opts out for A/B.
static bool texEagerRebindOn() {
    static const bool v = []{
        const char* e = og_getenv("OPENGIRL_TEX_EAGER_REBIND");
        return !(e && e[0] == '0');
    }();
    return v;
}

// [TEX-REBIND] cumulative counters — render thread only (both writers are
// processQueue/processDowngradeQueue; printed at the [TEX-AUDIT] cadence).
static uint64_t s_rebindReplacements = 0;      // replacement events that ran a rebind scan
static uint64_t s_rebindMaterialsTouched = 0;  // materials re-pointed + descriptors rewritten

// [WHITEDIAG] tombstone heal-on-reupload counters — render thread only (writers
// are destroyByUUID/evictLRU/processQueue/processDowngradeQueue; printed at the
// [TEX-AUDIT] cadence).
static uint64_t s_tombstonesRecorded = 0;  // destroy events that recorded a tombstone
static uint64_t s_tombstoneHeals = 0;      // re-uploads that queued a heal rebind

// Host-RAM churn dampers (2026-07-03). At a pinned VRAM high-water the NVIDIA
// usermode driver accumulates ~64-128KB of host bookkeeping per vkCreateImage
// that never decommits on vkDestroyImage, so texture CHURN (not the live set)
// drives process WS to ~24GB during a TestVenue cold load. Two per-texture knobs curb
// the two churn cycles. Both ship default-ON per the project rule; set the frame
// count to 0 to disable that damper (never blocks anything then).
//   OPENGIRL_TEX_UPGRADE_COOLDOWN_FRAMES (default 900) — refit-oscillation cooldown
//     (CYCLE-2: downgrade 512->256 then re-upload 512 -> pressure -> downgrade)
//   OPENGIRL_TEX_EVICT_MIN_AGE_FRAMES    (default 600) — evict age gate
//     (CYCLE-1: evict resident -> Haskell re-requests visible -> fresh create)
static uint64_t texUpgradeCooldownFrames() {
    static const uint64_t v = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_TEX_UPGRADE_COOLDOWN_FRAMES");
        return (e && *e) ? strtoull(e, nullptr, 10) : 900ull;
    }();
    return v;
}
static uint64_t texEvictMinAgeFrames() {
    static const uint64_t v = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_TEX_EVICT_MIN_AGE_FRAMES");
        return (e && *e) ? strtoull(e, nullptr, 10) : 600ull;
    }();
    return v;
}
// One-line boot banner (printed once, from the render thread at first processQueue).
static void texChurnDamperBanner() {
    static const bool once = []() {
        printf("[TEX-CHURN] upgradeCooldownFrames=%llu evictMinAgeFrames=%llu "
               "(0=off; env OPENGIRL_TEX_UPGRADE_COOLDOWN_FRAMES / OPENGIRL_TEX_EVICT_MIN_AGE_FRAMES)\n",
               (unsigned long long)texUpgradeCooldownFrames(),
               (unsigned long long)texEvictMinAgeFrames());
        fflush(stdout);
        return true;
    }();
    (void)once;
}

// ======================================================================
// Texture Manager — Phase 12A-3
//
// Engine-owned texture management. Ported from shim_texture.cpp and
// shim_context.cpp batch upload/deferred destroy loops.
// ======================================================================

// Helper to convert raw 16-byte UUID to TexUUID
static TexUUID toTexUUID(const uint8_t uuid[16]) {
    TexUUID t;
    memcpy(t.data, uuid, 16);
    return t;
}

// ---------------------------------------------------------------------------
// [BAKE-OVERCAP] row 69 v4 (fix A, 2026-12-18). A texture the VIEWER marked as an avatar bake
// (renderer_texture_mark_bake, called where the Haskell bake gate starts a bake fetch) may take the
// pending-upload HOST backlog up to kMaxPendingUploadBytes + 64 MiB; everything else still stops at
// the cap. Why: off-thread conversion reserves w*h*8, so a 2048 bake needs 32 MiB, and on BoxName
// (ybUG3 chain B) the bake gate released bakes when the scene had already filled the backlog to
// 505 - 508 MiB, so every one of them came back RejectedBacklog (rc 2) and arrived seconds late.
// The viewer meters bakes against the same cap + allowance (it reads the allowance through
// renderer_get_upload_reject_diag), so its gate never sends more bakes than fit. Host RAM only: the
// same bakes reach VRAM either way. Default ON; opt-out OPENGIRL_BAKE_OVERCAP=0 (allowance 0 = the
// plain cap, as before v4).
//
// The mark set is an insert-only, lock-free open-addressed table of 64-bit uuid keys. NO LOCK is
// added, so the texture_manager lock-order DAG is untouched. Writer: hs-render (one CAS per started
// bake). Readers: any upload thread, on the reject paths only. Never cleared, like the Haskell bake-id
// set it mirrors. Full at 3/4 (12288 ids): later marks are dropped and counted, and an unmarked bake
// simply gets the plain cap (the pre-v4 behaviour). PIN class FREE (atomics only, any thread).
//
// [UPLREJECT-SRC] v4 diag, same block: every RejectedBacklog / RejectedCooldown (= rc 2 in Haskell)
// counted by source (cap, the role-pending refinement guard, the downgrade cooldown), each split into
// unmarked / viewer-marked bake; the host backlog peak (an atomic max at every insert); bakes that
// passed the cap check only by the allowance; cache-hit (BC7) cap refusals. Read once at exit.
// ---------------------------------------------------------------------------
namespace {
constexpr size_t   kViewerBakeSlots  = 16384;                    // power of two
constexpr uint64_t kViewerBakeMaxIds = kViewerBakeSlots / 4 * 3;
std::atomic<uint64_t> s_viewerBakeTab[kViewerBakeSlots];          // 0 = empty (static storage: zeroed)
std::atomic<uint64_t> s_viewerBakeIds{0};
std::atomic<uint64_t> s_viewerBakeDrops{0};

std::atomic<uint64_t> s_rejCap[2];        // [0] unmarked, [1] viewer-marked bake
std::atomic<uint64_t> s_rejRole[2];
std::atomic<uint64_t> s_rejCooldown[2];
std::atomic<uint64_t> s_pendingPeak{0};
std::atomic<uint64_t> s_overCapPass{0};
std::atomic<uint64_t> s_bc7CapRefusals{0};

uint64_t viewerBakeKey(const TexUUID& id) {
    uint64_t k = id.hash();
    k ^= k >> 33; k *= 0xff51afd7ed558ccdULL; k ^= k >> 33;     // spread the bits before masking
    return k ? k : 1;                                            // 0 marks an empty slot
}

bool isViewerBake(const TexUUID& id) {
    const uint64_t k = viewerBakeKey(id);
    size_t s = (size_t)k & (kViewerBakeSlots - 1);
    for (size_t i = 0; i < kViewerBakeSlots; ++i, s = (s + 1) & (kViewerBakeSlots - 1)) {
        const uint64_t v = s_viewerBakeTab[s].load(std::memory_order_acquire);
        if (v == k) return true;
        if (v == 0) return false;
    }
    return false;
}

uint64_t bakeOverCapBytes() {
    static const uint64_t v = [] {
        const char* e = og_getenv("OPENGIRL_BAKE_OVERCAP");
        return (e && std::strcmp(e, "0") == 0) ? uint64_t(0) : uint64_t(64) * 1024 * 1024;
    }();
    return v;
}

void notePendingPeak(uint64_t after) {
    uint64_t p = s_pendingPeak.load(std::memory_order_relaxed);
    while (after > p && !s_pendingPeak.compare_exchange_weak(p, after, std::memory_order_relaxed)) {}
}
} // namespace

void TextureManager::markViewerBake(const uint8_t uuid[16]) {
    if (!uuid) return;
    const uint64_t k = viewerBakeKey(toTexUUID(uuid));
    size_t s = (size_t)k & (kViewerBakeSlots - 1);
    for (size_t i = 0; i < kViewerBakeSlots; ++i, s = (s + 1) & (kViewerBakeSlots - 1)) {
        uint64_t v = s_viewerBakeTab[s].load(std::memory_order_acquire);
        if (v == k) return;                                      // already marked
        if (v == 0) {
            if (s_viewerBakeIds.load(std::memory_order_relaxed) >= kViewerBakeMaxIds) break;
            if (s_viewerBakeTab[s].compare_exchange_strong(v, k, std::memory_order_acq_rel)) {
                s_viewerBakeIds.fetch_add(1, std::memory_order_relaxed);
                return;
            }
            if (v == k) return;                                  // a racing writer marked the same id
        }
    }
    s_viewerBakeDrops.fetch_add(1, std::memory_order_relaxed);
}

uint32_t TextureManager::uploadRejectDiag(uint64_t* out, uint32_t n) {
    const uint64_t v[] = {
        s_rejCap[0].load(std::memory_order_relaxed),      s_rejCap[1].load(std::memory_order_relaxed),
        s_rejRole[0].load(std::memory_order_relaxed),     s_rejRole[1].load(std::memory_order_relaxed),
        s_rejCooldown[0].load(std::memory_order_relaxed), s_rejCooldown[1].load(std::memory_order_relaxed),
        s_pendingPeak.load(std::memory_order_relaxed),    s_overCapPass.load(std::memory_order_relaxed),
        s_bc7CapRefusals.load(std::memory_order_relaxed), s_viewerBakeIds.load(std::memory_order_relaxed),
        s_viewerBakeDrops.load(std::memory_order_relaxed), bakeOverCapBytes(),
        (uint64_t)kMaxPendingUploadBytes };
    const uint32_t total = (uint32_t)(sizeof(v) / sizeof(v[0]));
    for (uint32_t i = 0; out && i < n && i < total; ++i) out[i] = v[i];
    return total;
}

bool TextureManager::queueUpload(const uint8_t uuid[16], const uint8_t* data,
                                  uint32_t width, uint32_t height,
                                  uint32_t components, int32_t discardLevel,
                                  float distSq, bool inFrustum, bool allowDowngrade) {
    return queueUploadEx(uuid, data, width, height, components, discardLevel,
                         distSq, inFrustum, allowDowngrade) == UploadResult::Queued;
}

TextureManager::UploadResult
TextureManager::queueUploadEx(const uint8_t uuid[16], const uint8_t* data,
                              uint32_t width, uint32_t height,
                              uint32_t components, int32_t discardLevel,
                              float distSq, bool inFrustum, bool allowDowngrade,
                              bool isBake, bool roleDemandEligible) {
    if (!data || width == 0 || height == 0 || components == 0 || components > 4)
        return UploadResult::RejectedArgs;

    TexUUID id = toTexUUID(uuid);

    // off-thread texconv (June-26 ramp arc, re-landed 2026-07-03 solo): move the
    // per-pixel RGBA convert + dilateRGBA OFF the render thread and onto THIS
    // decode-worker thread. DEFAULT ON; opt-out OPENGIRL_OFFTHREAD_TEXCONV=0
    // (falls back to the old render-thread convert: store raw, preConverted=false).
    static const bool s_offthreadConv = [](){
        const char* v = og_getenv("OPENGIRL_OFFTHREAD_TEXCONV");
        return v == nullptr || std::strcmp(v, "0") != 0;
    }();

    // Copy pixel data for deferred processing on main thread
    uint32_t dataSize = width * height * components;
    // When off-thread conversion runs, the STORED buffer is RGBA (w*h*4), not the
    // raw w*h*components; use that size for BOTH the backlog cap-check and the
    // fetch_add so the byte accounting matches what is actually held in the map.
    const uint32_t reservedSize = s_offthreadConv ? width * height * 8 : dataSize;
    // Memory-runaway fix (task #20): reject when the pending-upload HOST backlog is
    // saturated, BEFORE allocating the RGBA copy. 8 decode workers outrun the 32/frame
    // drain at a crowd cold-load; this map grew to ~13GB. The Haskell caller honors the
    // false return (re-requests later). Downgrades (re-fit, smaller, separately bounded)
    // bypass the cap.
    // [BAKE-OVERCAP] row 69 v4: a viewer-marked bake may go up to cap + bakeOverCapBytes() (block at the top of
    // this file). The mark lookup runs only on this over-cap path and takes no lock.
    if (!allowDowngrade) {
        const uint64_t pend = (uint64_t)m_pendingUploadBytes.load(std::memory_order_relaxed);
        if (pend + reservedSize > (uint64_t)kMaxPendingUploadBytes) {
            const bool bake = isViewerBake(id);
            if (!bake || pend + reservedSize > (uint64_t)kMaxPendingUploadBytes + bakeOverCapBytes()) {
                s_rejCap[bake ? 1 : 0].fetch_add(1, std::memory_order_relaxed);   // [UPLREJECT-SRC]
                return UploadResult::RejectedBacklog;
            }
            s_overCapPass.fetch_add(1, std::memory_order_relaxed);
        }
    }

    // P10E: Skip if we already have this texture at equal or higher resolution on GPU.
    // Progressive refinement sends 64->128->256->512->1024 -- no point re-uploading
    // a 256 if we already have a 512.
    //
    // RATE: UNVERIFIED ESTIMATE. This comment used to read "eliminates ~77% of wasted
    // upload slots" as a bare figure. It was never a measurement -- it was an estimate
    // written here and then quoted onward as an observation, including to the project
    // owner. THIS IS THE ORIGIN THAT MINTED IT; the citations in texture_manager.h,
    // renderer_c_api.h and TextureCache.hs were annotated on 2026-07-26 (1053442b) and
    // this line is the source they point at, which is why the number stays visible
    // here rather than being deleted -- a reader who finds "77%" in git history must
    // land on the correction, not on a bare claim.
    //
    // FIRST ACTUAL MEASUREMENT, 2026-07-26 on BoxName (texResSkipRef, TextureCache.hs):
    // ZERO firings over 5250 decodes across both arms of the Inc-1 A/B, and zero again
    // across the whole gate run, at the TestVenue-class 74-avatar venue. So on that venue
    // this guard is INERT: the MECHANISM is real and correct, every claim about its
    // RATE is withdrawn. Rate on other rigs (NVIDIA, progressive-refinement-heavy
    // scenes, the re-fit path) remains unmeasured. Do not re-quote 77%, or any rate,
    // without a counter behind it.
    //
    // MEMORY ORDER (2026-07-03): this guard runs BEFORE the conversion below so a
    // skipped refinement never allocates/converts a W*H*4 buffer it will discard.
    uint32_t newRes = width * height;
    {
        std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
        auto resIt = m_textureResolution.find(id);
        if (resIt != m_textureResolution.end()) {
            auto role=m_textureRoles.find(id);
            const bool rolePending=role!=m_textureRoles.end() && (role->second.demanded&~role->second.resident)!=0;
            if(!allowDowngrade && rolePending && newRes<resIt->second){
                s_rejRole[isViewerBake(id) ? 1 : 0].fetch_add(1, std::memory_order_relaxed);   // [UPLREJECT-SRC] lock-free
                return UploadResult::RejectedBacklog;
            }
            if (!allowDowngrade && !rolePending && resIt->second >= newRes) {
                return UploadResult::SkippedResolution;  // already have equal or higher res on GPU (normal skip)
            }
            if (allowDowngrade && newRes >= resIt->second) {
                return UploadResult::SkippedResolution;  // re-fit must be STRICTLY smaller, else no-op (defense-in-depth)
            }
            // Refit-oscillation cooldown (CYCLE-2): reaching here with !allowDowngrade
            // means newRes > stored — an UPGRADE of a texture processDowngradeQueue
            // recently shrank under VRAM pressure. Re-uploading the larger res now just
            // re-triggers the pressure that downgraded it -> downgrade again = 2 more
            // vkCreateImage per cycle = the host-RAM churn. Reject the upgrade until the
            // cooldown expires; the Haskell caller re-requests later (same false-return
            // contract as the backlog/res caps — it keeps rejecting until expiry, which
            // is the point). Downgrades (allowDowngrade) are NEVER blocked here. Read
            // under the SAME shared_lock as m_textureResolution (both maps, one lock).
            const uint64_t cooldown = texUpgradeCooldownFrames();
            if (!allowDowngrade && cooldown > 0) {
                auto dgIt = m_textureDowngradeFrame.find(id);
                if (dgIt != m_textureDowngradeFrame.end()) {
                    uint64_t now = m_lastFrameNumber.load(std::memory_order_relaxed);
                    if (now < dgIt->second + cooldown) {
                        s_rejCooldown[isViewerBake(id) ? 1 : 0].fetch_add(1, std::memory_order_relaxed);   // [UPLREJECT-SRC]
                        return UploadResult::RejectedCooldown;  // still cooling down from a recent downgrade
                    }
                }
            }
        }
    }

    // FOLIAGE-ALPHA (2026-07-05): LL LLImageGL::analyzeAlpha — decide whether this
    // texture's alpha channel is SOFT (antialiased/midrange edges) or near-1-bit.
    // Soft-alpha faces are routed to the forward alpha-BLEND pool at draw-build
    // (LLDrawPoolAlpha parity: drawn after the deferred resolve, no SSAO — kills the
    // black silhouette rim on mesh foliage). Semantics mirror LL exactly:
    //   - 16-bucket histogram of quantized alpha, PLUS a 2x2 box-sampled histogram
    //     (weight 4) that mid-skews high-frequency alpha maps (they alias worst as masks)
    //   - soft if midrange (buckets 2..12) > length/48, or all samples clump in one
    //     half of the range without being at the absolute extreme (intentional effect)
    // Runs here on the decode-worker thread against the RAW data (dilateRGBA never
    // touches alpha, so raw is authoritative); components 1/3 have no alpha channel
    // (convert forces 255) -> never soft. Verdict is published to m_textureSoftAlpha
    // in processQueue, i.e. before the texture is resident — draw-build classification
    // only runs on resolved materials, so it always sees the verdict.
    bool softAlpha = false;
    // [AMCENSUS] piggy-backed on the SAME traversal (war-table GPU lever 2 instrumentation).
    // AMC_LO/AMC_HI are the 0..255 encodings of alpha <= 0.02 and alpha >= 0.98; a texel
    // outside (AMC_LO, AMC_HI) is "at an extreme". amcRawN counts RAW per-texel samples ONLY
    // (never the weight-4 box-sum term), so the ratio is a true per-texel binariness measure.
    bool amcHasAlpha = false;
    uint64_t amcRawN = 0, amcRawExtremes = 0, amcRawZero = 0;
    // [ALPHACULL] RUNG D2 (2026-09-15). The EXACT maximum raw texel alpha, tracked in this
    // same traversal (no extra pass, no extra decode). A face whose material's alpha-mask
    // cutoff is strictly above baseColorA * maxAlpha/255 can never produce a passing texel
    // and is dropped from BOTH skinned passes at draw build. 255 is the conservative
    // default: components 1/3 have no alpha channel (convert forces 255), so they are never
    // cullable, and any path that fails to analyse leaves the face drawn.
    uint32_t amcRawMax = 255;
    // [OPAQUEPROOF] exact minimum over the same traversal (no channel => 255, a format fact).
    uint32_t amcRawMin = 255;
    constexpr uint32_t AMC_LO = 5, AMC_HI = 250;
    if (components == 2 || components == 4) {
        amcRawMax = 0;   // real analysis follows; only a measured max may lower it
        amcHasAlpha = true;
        const uint32_t stride = components;
        const uint8_t* aBase  = data + (components - 1);
        uint32_t sample[16] = {0};
        uint64_t alphaTotal = 0;
        uint64_t length = (uint64_t)width * height;
        if (width >= 2 && height >= 2 && (width % 2 == 0) && (height % 2 == 0)) {
            for (uint32_t y = 0; y < height; y += 2) {
                const uint8_t* row = aBase + (uint64_t)y * width * stride;
                for (uint32_t x = 0; x < width; x += 2) {
                    const uint8_t* cur = row + (uint64_t)x * stride;
                    const uint32_t s1 = cur[0];
                    const uint32_t s2 = cur[width * stride];
                    const uint32_t s3 = cur[stride];
                    const uint32_t s4 = cur[stride + width * stride];
                    sample[s1 >> 4]++; sample[s2 >> 4]++;
                    sample[s3 >> 4]++; sample[s4 >> 4]++;
                    const uint32_t asum = s1 + s2 + s3 + s4;
                    alphaTotal += (uint64_t)asum * 2;  // LL adds each sample twice + asum once
                    sample[asum / 64] += 4;            // box-sampled bucket, weight 4
                    amcRawN += 4;
                    amcRawExtremes += (s1 <= AMC_LO || s1 >= AMC_HI) ? 1u : 0u;
                    amcRawExtremes += (s2 <= AMC_LO || s2 >= AMC_HI) ? 1u : 0u;
                    amcRawExtremes += (s3 <= AMC_LO || s3 >= AMC_HI) ? 1u : 0u;
                    amcRawExtremes += (s4 <= AMC_LO || s4 >= AMC_HI) ? 1u : 0u;
                    amcRawZero += (s1 <= AMC_LO) ? 1u : 0u;
                    amcRawZero += (s2 <= AMC_LO) ? 1u : 0u;
                    amcRawZero += (s3 <= AMC_LO) ? 1u : 0u;
                    amcRawZero += (s4 <= AMC_LO) ? 1u : 0u;
                    // [ALPHACULL] every texel of the 2x2 block is visited here (x and y
                    // step by 2 and the block reads all four), so this max is EXACT over
                    // the whole plane -- not a sample of it.
                    if (s1 > amcRawMax) amcRawMax = s1;
                    if (s2 > amcRawMax) amcRawMax = s2;
                    if (s3 > amcRawMax) amcRawMax = s3;
                    if (s4 > amcRawMax) amcRawMax = s4;
                    if (s1 < amcRawMin) amcRawMin = s1;   // [OPAQUEPROOF] exact, as the max
                    if (s2 < amcRawMin) amcRawMin = s2;
                    if (s3 < amcRawMin) amcRawMin = s3;
                    if (s4 < amcRawMin) amcRawMin = s4;
                }
            }
            length *= 2;  // sampled everything twice, essentially
        } else {
            for (uint64_t i = 0; i < length; i++) {
                const uint32_t s1 = aBase[i * stride];
                alphaTotal += s1;
                sample[s1 >> 4]++;
                amcRawN++;
                amcRawExtremes += (s1 <= AMC_LO || s1 >= AMC_HI) ? 1u : 0u;
                amcRawZero     += (s1 <= AMC_LO) ? 1u : 0u;
                if (s1 > amcRawMax) amcRawMax = s1;   // [ALPHACULL] exact: every texel
                if (s1 < amcRawMin) amcRawMin = s1;   // [OPAQUEPROOF] exact: every texel
            }
        }
        uint64_t midrangeTotal = 0, lowerHalf = 0, upperHalf = 0;
        for (int i = 2; i < 13; i++) midrangeTotal += sample[i];
        for (int i = 0; i < 8;  i++) lowerHalf    += sample[i];
        for (int i = 8; i < 16; i++) upperHalf    += sample[i];
        softAlpha = (midrangeTotal > length / 48) ||
                    (lowerHalf == length && alphaTotal != 0) ||
                    (upperHalf == length && alphaTotal != 255 * length);
    }
    const uint8_t amcExtremesPct = amcRawN
        ? (uint8_t)((amcRawExtremes * 100 + amcRawN / 2) / amcRawN) : (uint8_t)0;
    const uint8_t amcZeroPct = amcRawN
        ? (uint8_t)((amcRawZero * 100 + amcRawN / 2) / amcRawN) : (uint8_t)0;

    PendingTextureUpload upload;
    upload.roleDemandEligible=roleDemandEligible;
    upload.id = id;
    upload.width = width;
    upload.height = height;
    upload.components = components;
    upload.discardLevel = discardLevel;
    upload.distSq = distSq;
    upload.inFrustum = inFrustum;
    upload.allowDowngrade = allowDowngrade;
    upload.isBake         = isBake;   // TAM T2: tee this texture's encoded blocks to disk
    upload.softAlpha = softAlpha;
    upload.hasAlphaChan     = amcHasAlpha;      // [AMCENSUS]
    upload.alphaExtremesPct = amcExtremesPct;   // [AMCENSUS]
    upload.alphaZeroPct     = amcZeroPct;       // [AMCENSUS]
    // [ALPHACULL] publish the max ONLY from a full-resolution decode. A reduced level's
    // alpha plane is low-passed, so its max is a LOWER BOUND on the true max -- and culling
    // on a lower bound is exactly how a hole gets made in an avatar. discardLevel > 0 =>
    // inexact => nothing published => the face draws. This is the rung's primary guard.
    upload.alphaMax      = (uint8_t)(amcRawMax > 255 ? 255 : amcRawMax);
    upload.alphaMaxExact = (discardLevel <= 0);
    // [OPAQUEPROOF] proof only with alphaMaxExact; an alpha plane with no texels proves nothing.
    upload.alphaMin      = (amcHasAlpha && amcRawN == 0) ? (uint8_t)0 : (uint8_t)amcRawMin;
    // [NOTMINE-3B] (2026-09-22) This IS the decode path, so the three AMCENSUS fields above are
    // real regardless of which branch produced them: for components 2/4 the texel traversal ran;
    // for components 1/3 "there is no alpha channel" is a FORMAT fact read straight off the
    // codestream at the :328 gate, not an absence of measurement. Both are admissible
    // provenance. The cache-hit path deliberately does NOT set this.
    upload.amcMeasured   = true;
    g_nm3bMeasuredQueued.fetch_add(1, std::memory_order_relaxed);
    if (s_offthreadConv) {
        // Convert to RGBA + dilate HERE on the decode-worker thread (pure CPU, no
        // Vulkan, no shared state -> reentrant). The render-thread path
        // (createTextureExBatch) sees preConverted and skips the convert+dilate.
        ResourceManager::convertAndDilateToRGBA(data, width, height, components, upload.pixels, &upload.linearPixels);
        upload.components   = 4;
        upload.preConverted = true;
    } else {
        upload.pixels.resize(dataSize);
        memcpy(upload.pixels.data(), data, dataSize);
    }

    // Diagnostic callback: QueueUpload event (fires only for enqueues that pass
    // the P10E skip-guard — i.e. entries that actually land in the pending map).
    if (m_diagCallbacks.onTexEvent) {
        m_diagCallbacks.onTexEvent(uuid, 1 /*QueueUpload*/, width, height,
                                    components, discardLevel, INVALID_TEXTURE);
    }

    // Session-37 axis-2: bump per-frame queued counter before insert (we accept
    // the work). Dedup overwrite below is still counted as a queueUpload call —
    // a refinement of the same UUID is a fresh enqueue from the caller's view.
    if (inFrustum) {
        m_queuedInFrustumThisFrame.fetch_add(1, std::memory_order_relaxed);
    } else {
        m_queuedOutOfFrustumThisFrame.fetch_add(1, std::memory_order_relaxed);
    }

    // Map keyed by UUID -- auto-deduplicates concurrent refinements.
    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    // Retired at engine shutdown: drop it. SkippedResolution = "normal, do not retry, do not mark failed".
    if (m_retired.load(std::memory_order_acquire)) { noteLateUpload(); return UploadResult::SkippedResolution; }
    if (allowDowngrade) {
        // RE-FIT (Increment 2): route to the downgrade bucket so the normal 90%
        // upload gate / nearest-first selection never touch it. processDowngradeQueue
        // drains it AFTER the deferred-destroy drain, OOM-bounded by a tiny batch.
        m_pendingDowngrades[id] = std::move(upload);
    } else {
        const size_t storedSize=upload.pixels.size()+upload.linearPixels.size();
        const auto previous=m_pendingUploads.find(id);
        if(previous!=m_pendingUploads.end())m_pendingUploadBytes.fetch_sub(previous->second.pixels.size()+previous->second.linearPixels.size()+previous->second.bc7Blocks.size(),std::memory_order_relaxed);
        m_pendingUploads[id] = std::move(upload);
        notePendingPeak((uint64_t)m_pendingUploadBytes.fetch_add(storedSize, std::memory_order_relaxed) + storedSize);  // task #20; [UPLREJECT-SRC] peak
    }
    return UploadResult::Queued;
}

/* ---------------------------------------------------------------------------
 * TAM T2 CACHE HIT — queue GPU-ready BC7 blocks straight to the upload path.
 *
 * There is deliberately NO resolution skip-guard here. That guard exists to stop
 * progressive refinement re-uploading a 256 over an existing 512; a cache hit is
 * not a refinement, it is the SAME texture at the SAME discard level the caller
 * just asked for (discardLevel is part of the cache key precisely so this holds).
 * Adding the guard would silently drop legitimate re-needs after an eviction,
 * which is the exact cycle this tier exists to make cheap.
 *
 * Nor is there an analyzeAlpha pass: the soft-alpha verdict is derived from RGBA
 * texels that no longer exist at this point. A bake's verdict rides on the
 * texture's first (decoded) admission and is not re-derived per residency cycle
 * -- the same reason `preConverted` items skip the convert loop.
 * ------------------------------------------------------------------------- */
bool TextureManager::queueUploadBC7(const uint8_t uuid[16],
                                    std::vector<uint8_t>&& blocks,
                                    uint32_t width, uint32_t height, uint32_t mipLevels,
                                    int32_t discardLevel, float distSq, bool inFrustum, bool roleDemandEligible) {
    if (blocks.empty() || width == 0 || height == 0 || mipLevels == 0) return false;

    const size_t storedSize = blocks.size();
    // Same admission gate as queueUploadEx: the host backlog cap is what stops 8
    // decode workers outrunning the drain. A cache hit is cheaper to PRODUCE but
    // occupies the same host bytes until it is uploaded, so it must obey it too.
    // [BAKE-OVERCAP] row 69 v4: the same allowance for a viewer-marked bake. A refusal here makes the
    // caller decode normally (queueUploadEx, which reserves w*h*8), so refusing the smaller BC7 copy of a
    // bake the allowance would admit only moves the bake onto the costlier path.
    {
        const uint64_t pend = (uint64_t)m_pendingUploadBytes.load(std::memory_order_relaxed);
        if (pend + storedSize > (uint64_t)kMaxPendingUploadBytes) {
            const TexUUID bid = toTexUUID(uuid);
            if (!isViewerBake(bid) || pend + storedSize > (uint64_t)kMaxPendingUploadBytes + bakeOverCapBytes()) {
                s_bc7CapRefusals.fetch_add(1, std::memory_order_relaxed);   // [UPLREJECT-SRC]
                return false;
            }
            s_overCapPass.fetch_add(1, std::memory_order_relaxed);
        }
    }

    TexUUID id = toTexUUID(uuid);

    {
        std::shared_lock<std::shared_mutex> lock(m_resolutionMutex);
        auto role=m_textureRoles.find(id);auto res=m_textureResolution.find(id);
        if(role!=m_textureRoles.end() && res!=m_textureResolution.end() &&
           (role->second.demanded&~role->second.resident) &&
           uint64_t(width)*height<res->second)return false;
    }
    PendingTextureUpload upload;
    upload.roleDemandEligible=roleDemandEligible;
    upload.id             = id;
    upload.width          = width;
    upload.height         = height;
    upload.components     = 4;            // nominal; nothing reads texels off this path
    upload.discardLevel   = discardLevel;
    upload.distSq         = distSq;
    upload.inFrustum      = inFrustum;
    upload.allowDowngrade = false;
    upload.preConverted   = false;
    upload.isBake         = true;
    upload.bc7MipLevels   = mipLevels;
    upload.bc7Blocks      = std::move(blocks);
    // [NOTMINE-3B] (2026-09-22) amcMeasured stays FALSE here, and that is the whole point of
    // this hunk. The RGBA texels the AMCENSUS pass reads do not exist on a cache hit (see the
    // banner above: "Nor is there an analyzeAlpha pass"), so hasAlphaChan/alphaZeroPct/
    // alphaExtremesPct are still their struct DEFAULTS. Before this change those defaults were
    // admitted verbatim, so every first-admission-via-cache-hit published the positive claim
    // "no alpha channel, no zero-alpha texels" -- which the static NOTMINE cull and the mint
    // classifier both read as authoritative. Now the profile is simply not written and the
    // texture stays UNKNOWN, i.e. it draws. This is design (b) of the two the brief allows;
    // the counter below is what makes the resulting residual blindness a number.
    g_nm3bCacheHitQueued.fetch_add(1, std::memory_order_relaxed);

    if (m_diagCallbacks.onTexEvent) {
        m_diagCallbacks.onTexEvent(uuid, 1 /*QueueUpload*/, width, height,
                                   4, discardLevel, INVALID_TEXTURE);
    }
    if (inFrustum) {
        m_queuedInFrustumThisFrame.fetch_add(1, std::memory_order_relaxed);
    } else {
        m_queuedOutOfFrustumThisFrame.fetch_add(1, std::memory_order_relaxed);
    }

    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    if (m_retired.load(std::memory_order_acquire)) { noteLateUpload(); return false; }   // retired at engine shutdown: drop it
    const auto previous=m_pendingUploads.find(id);
    if(previous!=m_pendingUploads.end())m_pendingUploadBytes.fetch_sub(previous->second.pixels.size()+previous->second.linearPixels.size()+previous->second.bc7Blocks.size(),std::memory_order_relaxed);
    m_pendingUploads[id] = std::move(upload);
    notePendingPeak((uint64_t)m_pendingUploadBytes.fetch_add(storedSize, std::memory_order_relaxed) + storedSize);   // [UPLREJECT-SRC] peak
    return true;
}

// Witness: an upload that reached the manager AFTER engine shutdown. On the old delete-at-shutdown code this exact
// call was the use-after-free, so a line here proves the race happened and was survived. First 3 only.
void TextureManager::noteLateUpload() {
    static std::atomic<int> s_late{0};
    const int n = s_late.fetch_add(1, std::memory_order_relaxed) + 1;
    if (n <= 3) {
        fprintf(stdout, "[TM-RETIRED] late upload #%d after engine shutdown dropped (a worker was still decoding)\n", n);
        fflush(stdout);
    }
}

void TextureManager::retire() {
    // Flag first, then empty the pending maps under the same mutex the upload paths check it under: a writer that
    // got the lock before us inserted and is cleared here; every writer after us sees the flag and drops.
    m_retired.store(true, std::memory_order_release);
    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    m_pendingUploads.clear();
    m_pendingDowngrades.clear();
    m_pendingUploadBytes.store(0, std::memory_order_relaxed);
}

TextureManager::FrustumCounters TextureManager::consumeFrustumCounters() {
    FrustumCounters fc;
    fc.queuedInFrustum       = m_queuedInFrustumThisFrame.exchange(0, std::memory_order_acq_rel);
    fc.queuedOutOfFrustum    = m_queuedOutOfFrustumThisFrame.exchange(0, std::memory_order_acq_rel);
    fc.completedInFrustum    = m_completedInFrustumThisFrame.exchange(0, std::memory_order_acq_rel);
    fc.completedOutOfFrustum = m_completedOutOfFrustumThisFrame.exchange(0, std::memory_order_acq_rel);
    return fc;
}

TextureHandle TextureManager::lookupTexture(const uint8_t uuid[16]) {
    // P12e + BUG-A3-003: parallel geometry extraction calls this from worker
    // threads, while destroyByUUID/clearAll can mutate m_textureMap from the
    // FFI/TP-cleanup paths. Shared_lock for the find(); separate unique_lock
    // for the LRU write. m_lookupHits/Misses/NullId are atomic — no lock.

    // Check for null UUID (no texture assigned)
    static const uint8_t nullUUID[16] = {};
    if (memcmp(uuid, nullUUID, 16) == 0) {
        m_lookupNullId.fetch_add(1, std::memory_order_relaxed);
        return INVALID_TEXTURE;
    }

    TexUUID id = toTexUUID(uuid);
    TextureHandle handle = INVALID_TEXTURE;
    {
        // P0.2: the find() AND the LRU stamp BOTH run inside this single shared_lock
        // scope. Previously the stamp ran in a separate exclusive lock_guard AFTER
        // the shared scope released — a concurrent destroyByUUID/clearAll/evictLRU
        // (which hold the exclusive lock) could erase the entry in that gap, turning
        // the old operator[] into an insert of a dead UUID. Now the stamp is a relaxed
        // atomic store on the already-found AtomicFrame value (no insert, no rehash);
        // erasers can't interleave because they need the exclusive lock this scope
        // holds shared. Multiple shared-lock readers stamping distinct/same atomics
        // is race-free (atomic store). The frame-number read is an acquire load so a
        // future worker thread synchronizes-with processQueue's release store.
        std::shared_lock<std::shared_mutex> rlk(m_lookupMutex, std::defer_lock);
        if (g_rendererParallelMode) rlk.lock();
        auto it = m_textureMap.find(id);
        if (it == m_textureMap.end()) {
            m_lookupMisses.fetch_add(1, std::memory_order_relaxed);
            return INVALID_TEXTURE;
        }
        m_lookupHits.fetch_add(1, std::memory_order_relaxed);
        handle = it->second;
        // LRU stamp: find()+atomic-store, never insert (pre-inserted at upload time).
        // Invariant: every resident m_textureMap UUID has an m_textureLastUsed entry.
        auto luIt = m_textureLastUsed.find(id);
        if (luIt != m_textureLastUsed.end()) {
            luIt->second.store(m_lastFrameNumber.load(std::memory_order_acquire));
        }
    }
    return handle;
}

void TextureManager::creditLookupResult(bool resident,
                                        uint32_t additionalCount) {
    if (additionalCount == 0) return;
    if (resident)
        m_lookupHits.fetch_add(additionalCount, std::memory_order_relaxed);
    else
        m_lookupMisses.fetch_add(additionalCount, std::memory_order_relaxed);
}

void TextureManager::stampVisibleTextures(const uint8_t* uuids, uint32_t count, bool protect) {
    // PIN_RENDER, independent of eviction protection. Include pending/nonresident
    // UUIDs and replace even on an empty stamp; otherwise an old venue can linger.
    // No pendingUploads lock or new lock nesting at this producer.
    if (texUploadRedriveOn()) {
        m_uploadVisible.clear();
        if (uuids) {
            m_uploadVisible.reserve(count);
            for (uint32_t i = 0; i < count; ++i)
                m_uploadVisible.insert(toTexUUID(uuids + static_cast<size_t>(i) * 16));
        }
    }
    if (!uuids || count == 0) return;
    const bool diag = texEvictDiagOn();
    if (!protect && !diag) return;  // nothing to do (fix off + diag off)
    // For each visible RESIDENT texture (find, not insert — ignore pending/non-
    // resident UUIDs): ALWAYS record its last-visible frame (objective eviction
    // diagnostic), and when protect=true ALSO refresh its LRU stamp so evictLRU
    // can't drop an on-screen texture (the fix). protect=false = the baseline.
    std::unique_lock<std::shared_mutex> wlk(m_lookupMutex, std::defer_lock);
    if (g_rendererParallelMode) wlk.lock();
    uint32_t residentN = 0;
    for (uint32_t i = 0; i < count; i++) {
        TexUUID id = toTexUUID(uuids + static_cast<size_t>(i) * 16);
        // VRAM residency arc (P0): a UUID is resident iff it has a GPU handle.
        if (m_textureMap.find(id) != m_textureMap.end()) residentN++;
        if (blurWitnessOn() && m_texGovDrops.count(id)) {   // [BLURFIX] witness: a governor-dropped image back in frustum
            const uint64_t fnow = m_lastFrameNumber.load(std::memory_order_relaxed);
            auto vIt = m_blurVisDroppedSince.find(id);
            if (vIt == m_blurVisDroppedSince.end()) m_blurVisDroppedSince.emplace(id, std::make_pair(fnow, fnow));
            else vIt->second.second = fnow;
        }
        auto it = m_textureLastUsed.find(id);
        if (it == m_textureLastUsed.end()) continue;  // not resident
        // P0.2: m_lastFrameNumber relaxed load (off-by-one frame lag harmless). The
        // protect write is an atomic store on the AtomicFrame value (no insert).
        const uint64_t fn = m_lastFrameNumber.load(std::memory_order_relaxed);
        if (diag) m_textureVisibleFrame[id] = fn;  // diag-only track
        if (protect) it->second.store(fn);         // the fix (default-ON)
        m_textureFrustumFrame[id] = fn;            // ROUND 4: the ground-truth in-frustum stamp
    }
    // VRAM residency arc (P0): publish the in-frustum completeness snapshot
    // (total stamped vs resident-with-handle). Updated whenever the fix path
    // runs (protect=true, the default-ON case); grayN = total - resident.
    m_lastStampInFrustumTotal = count;
    m_lastStampInFrustumResident = residentN;
}

// [WHITEDIAG] tombstone record (white-avatar-bodies fix — see the member comment
// in texture_manager.h). Called at BOTH destroy sites with the dying handle,
// BEFORE the m_textureMap erase invalidates the iterator. Render-thread only;
// no lock (same contract as m_pendingDestroys).
void TextureManager::recordDestroyTombstone(const TexUUID& id, TextureHandle h,
                                            uint64_t frameNumber) {
    if (h == INVALID_TEXTURE) return;
    // Bound: on overflow CLEAR rather than skip-insert — a dropped OLD tombstone
    // only costs a missed heal (the pre-fix status quo, self-limiting: the
    // material stays white until its face re-resolves), while skip-insert would
    // starve exactly the FRESH destroys this fix targets. 8192 outstanding
    // unhealed destroys only happens at TP-scale churn, where clearAll wipes the
    // map anyway.
    if (m_destroyedTombstones.size() > MAX_DESTROY_TOMBSTONES)
        m_destroyedTombstones.clear();
    m_destroyedTombstones[id] = h;
    s_tombstonesRecorded++;
    // [WHITEDIAG-EVICT] destroy-site telemetry, capped at 20 prints/frame
    // (evictLRU churns up to 64+/call under pressure); overflow stays visible as
    // the cumulative recorded count on the [WHITEDIAG] audit line.
    static uint64_t s_printFrame = ~0ull;
    static uint32_t s_printN = 0;
    if (frameNumber != s_printFrame) { s_printFrame = frameNumber; s_printN = 0; }
    if (s_printN < 20) {
        s_printN++;
        const uint8_t* u = id.data;
        printf("[WHITEDIAG-EVICT] %02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x handle=%llu\n",
               u[0], u[1], u[2], u[3], u[4], u[5], u[6], u[7],
               u[8], u[9], u[10], u[11], u[12], u[13], u[14], u[15],
               (unsigned long long)h);
        fflush(stdout);
    }
}

void TextureManager::destroyByUUID(const uint8_t uuid[16]) {
    TexUUID id = toTexUUID(uuid);

    // BUG-A3-003: parallel-mode protection against concurrent lookupTexture
    std::unique_lock<std::shared_mutex> wlk(m_lookupMutex, std::defer_lock);
    if (g_rendererParallelMode) wlk.lock();

    auto it = m_textureMap.find(id);
    if (it != m_textureMap.end()) {
        // Diagnostic callback: Destroy event
        if (m_diagCallbacks.onTexEvent) {
            m_diagCallbacks.onTexEvent(uuid, 3 /*Destroy*/, 0, 0, 0, 0, it->second);
        }
        if (m_diagCallbacks.onDropFullRes) {
            m_diagCallbacks.onDropFullRes(uuid);
        }

        // Defer destruction by 3 frames (> MAX_FRAMES_IN_FLIGHT) to avoid
        // destroying textures still referenced by in-flight command buffers.
        PendingTextureDestroy ptd;
        ptd.handle = it->second;
        ptd.destroyAfterFrame = m_lastFrameNumber.load(std::memory_order_relaxed)
                                + DEFERRED_DESTROY_DELAY_FRAMES;  // P0.2 atomic load
        m_pendingDestroys.push_back(ptd);
        markRetiring(ptd.handle, &id, m_lastFrameNumber.load(std::memory_order_relaxed), 1);   // [UAF-FIX] destroy-by-UUID
        // [WHITEDIAG] tombstone the dying handle so a later re-upload of this
        // UUID can queue the material rebind the REPLACE path would have done
        // (the erase below is exactly why that rebind can never fire here).
        recordDestroyTombstone(id, it->second,
                               m_lastFrameNumber.load(std::memory_order_relaxed));
        m_textureMap.erase(it);
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(auto r=jr::record(JR_TEXTURE);r.data[0]=4;r.data[1]=ptd.handle;memcpy(&r.data[3],uuid,16);r.valid|=JR_V_UUID;jr::emit(r));
#endif


        // Clean up LRU and size tracking
        auto sizeIt = m_textureSizeBytes.find(id);
        if (sizeIt != m_textureSizeBytes.end()) {
            m_liveTextureSizeBytes -= sizeIt->second;
            m_textureSizeBytes.erase(sizeIt);
        }
        m_textureLastUsed.erase(id);
        m_textureVisibleFrame.erase(id);
        m_bakeUUIDs.erase(id);              // [VRAM-GOV]
        m_textureUploadFrame.erase(id);
        m_textureRaiseFrame.erase(id);
        m_textureFrustumFrame.erase(id);    // ROUND 4
        m_textureDistSq.erase(id);
        blurForget(id);                     // [BLURFIX]
        bool wasSoft = false;
        {
            std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
            m_textureResolution.erase(id);
            auto role=m_textureRoles.find(id);
            if(role!=m_textureRoles.end()) {
                if(TextureRolePlan::keepIntentAfterRetire(role->second.demanded))role->second.resident=0;
                else m_textureRoles.erase(role);
            }
            m_textureDowngradeFrame.erase(id);  // keep the cooldown map bounded
            // [JOURNALFIX] erasing the verdict IS a verdict change: isSoftAlpha() then
            // reports false, so every retained face naming this texture re-resolves to
            // the OPAQUE material variant (different handle, different renderLayer).
            // ⭐ [MATFLIP] which is why the erase is now GONE. Residency is a memory-
            // management event; the verdict is a fact about the IMAGE's alpha channel and
            // does not stop being true because the pixels left VRAM. Erasing it made every
            // eviction a false-flip of every owner and every re-upload a true-flip back —
            // the second oscillator behind the `material|renderLayer` residual, running at
            // the club's eviction rate (1.5-2.4k evictions per 420 s leg). The verdict is
            // still recomputed and re-admitted on re-upload through the monotone gate.
            auto saIt = m_textureSoftAlpha.find(id);
            wasSoft = (saIt != m_textureSoftAlpha.end()) && saIt->second;
            if (softAlphaMonotoneOn()) {
                if (saIt != m_textureSoftAlpha.end())
                    m_saEvictKept.fetch_add(1, std::memory_order_relaxed);
                wasSoft = false;                // nothing changed => nothing to publish
            } else {
                m_textureSoftAlpha.erase(id);   // FOLIAGE-ALPHA: recomputed on re-upload
                m_textureAlphaProfile.erase(id);// [AMCENSUS] same lifetime as the verdict
                m_textureAlphaMax.erase(id);    // [ALPHACULL] ditto -- absent == DRAW IT
                m_profileInexact.erase(id); // [NOTMINE-3B] ditto -- the census must
                                                //  call this "unadmitted", not "withheld"
                m_softAlphaRes.erase(id);
            }
        }
        if (wasSoft && journalFixOn()) publishSoftAlphaFlip(id);
        // Residency changed even when the alpha verdict remains monotone.
        engine_nr_push_ready_uuid(id.data);
    }
}

void TextureManager::clearAll() {
    // BUG-A3-003: parallel-mode protection against concurrent lookupTexture
    std::unique_lock<std::shared_mutex> wlk(m_lookupMutex, std::defer_lock);
    if (g_rendererParallelMode) wlk.lock();

    // TP device-lost arc (2026-06-10, THE intermittent post-TP -4): pinned
    // system textures (cloud sprite) survive clearAll. The particle set-2
    // sampler caches the sprite's RAW VkImageView; the old wholesale clear +
    // the TP sync-drain destroyed the image while arriving avatars render AS
    // cloud particles — every particle draw then sampled a destroyed view over
    // ImagePool memory being rebound by the cold-load → driver page fault →
    // VK_ERROR_DEVICE_LOST minutes after the TP, probability scaling with
    // teardown size (matches: deaths followed CLUB teardowns; the club ARRIVAL
    // after a tiny spaceship teardown survived). evictLRU already skips pins
    // for the same reason (the costume-cycling bug); clearAll now does too.
    uint32_t keptPinned = 0;
    uint64_t keptBytes = 0;
    std::unordered_map<TexUUID, TextureHandle, TexUUIDHasher> kept;
    // Queue all existing textures for deferred GPU destruction (except pins)
    for (const auto& [id, handle] : m_textureMap) {
        if (m_pinnedUUIDs.count(id)) {
            kept.emplace(id, handle);
            auto szIt = m_textureSizeBytes.find(id);
            if (szIt != m_textureSizeBytes.end()) keptBytes += szIt->second;
            keptPinned++;
            continue;
        }
        PendingTextureDestroy ptd;
        ptd.handle = handle;
        ptd.destroyAfterFrame = m_lastFrameNumber.load(std::memory_order_relaxed)
                                + DEFERRED_DESTROY_DELAY_FRAMES;  // P0.2 atomic load
        m_pendingDestroys.push_back(ptd);
        markRetiring(handle, &id, m_lastFrameNumber.load(std::memory_order_relaxed), 1);   // [UAF-FIX] clear-all
    }
    uint32_t count = static_cast<uint32_t>(m_textureMap.size()) - keptPinned;
    m_textureMap = std::move(kept);
    {
        std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
        for(auto it=m_textureRoles.begin();it!=m_textureRoles.end();)
            it=m_pinnedUUIDs.count(it->first)?std::next(it):m_textureRoles.erase(it);
        for (auto it = m_textureResolution.begin(); it != m_textureResolution.end(); )
            it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_textureResolution.erase(it);
        // Region change resets churn state — drop all cooldown stamps (pinned
        // textures are never downgrade-tracked, so a full clear is safe).
        m_textureDowngradeFrame.clear();
        // FOLIAGE-ALPHA: same pinned-survival discipline as m_textureResolution
        // (a pinned texture never re-uploads, so clearing its verdict would lose it).
        for (auto it = m_textureSoftAlpha.begin(); it != m_textureSoftAlpha.end(); )
            it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_textureSoftAlpha.erase(it);
        // [AMCENSUS] same pinned-survival discipline as the verdict map above.
        for (auto it = m_textureAlphaProfile.begin(); it != m_textureAlphaProfile.end(); )
            it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_textureAlphaProfile.erase(it);
        // [ALPHACULL] exactly m_textureAlphaProfile's lifetime -- dropping the max only ever
        // turns a cullable face back into a drawn one, which is the safe direction.
        for (auto it = m_textureAlphaMax.begin(); it != m_textureAlphaMax.end(); )
            it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_textureAlphaMax.erase(it);
        // [NOTMINE-3B] same pinned-survival discipline again: after a retention drop the
        // texture is "never analysed in the current map", not "measured and withheld".
        for (auto it = m_profileInexact.begin(); it != m_profileInexact.end(); )
            it = m_pinnedUUIDs.count(*it) ? std::next(it) : m_profileInexact.erase(it);
        // [MATFLIP] the resolution anchor has EXACTLY m_textureSoftAlpha's lifetime — same
        // pinned-survival rule, cleared with it. This is the ONE place the verdict is still
        // dropped, and it is correct: the TP block also flushes g_materialCache
        // (releaseMaterialCache) and the retained records, so nothing survives to disagree.
        for (auto it = m_softAlphaRes.begin(); it != m_softAlphaRes.end(); )
            it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_softAlphaRes.erase(it);
    }
    for (auto it = m_textureLastUsed.begin(); it != m_textureLastUsed.end(); )
        it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_textureLastUsed.erase(it);
    for (auto it = m_textureSizeBytes.begin(); it != m_textureSizeBytes.end(); )
        it = m_pinnedUUIDs.count(it->first) ? std::next(it) : m_textureSizeBytes.erase(it);
    // [WHITEDIAG] TP boundary drops all destroy-tombstones: cross-region heals
    // are meaningless (the material caches flush too), and a stale old-region
    // tombstone would only queue dead->new rebind scans against generation-dead
    // handles — harmless no-ops, but thousands of queued ops on the TP frame is
    // pure waste. (clearAll deliberately records NO tombstones for the textures
    // it tears down, for the same reason.)
    m_destroyedTombstones.clear();
    m_uploadVisible.clear();
    m_liveTextureSizeBytes = keptBytes;
    // [VRAM-GOV] pins are never bakes and never governor victims: full clear is safe.
    m_bakeUUIDs.clear();
    m_textureUploadFrame.clear();
    m_textureRaiseFrame.clear();
    m_textureFrustumFrame.clear();       // ROUND 4
    m_textureDistSq.clear();
    // [BLURFIX] a TP clears Haskell's decoded-level map too (clearTextureCache); nothing to reconcile across it.
    m_texUploadDiscard.clear(); m_texGovDrops.clear(); m_blurEvents.clear(); m_blurResync = false;
    m_blurVisDroppedSince.clear();
    m_flapState.clear();                 // [TEX-FLAP] a TP tear-down is not a cut; counters stay cumulative
    m_govDrainingBlocks.clear();         // the clear drains the pool itself
    m_govCompactBlock = -1;
    m_govArmedByDemand = false;
    m_govAdmitRejSinceReading = 0;
    m_govAdmitRejLastReading = 0;
    {   // [GOV-YARDSTICK] the old region's atlas refusals are not the new region's first refusal delta.
        // Render-thread scalars (as the admission ones above).
        if (m_resourceManager) {
            m_govAtlasRefIdxSeen = m_resourceManager->atlasGrowRefusedCum(true);
            m_govAtlasRefVtxSeen = m_resourceManager->atlasGrowRefusedCum(false);
            m_govAtlasRefCumSeen = m_govAtlasRefIdxSeen + m_govAtlasRefVtxSeen;
        }
        m_govAtlasRefIdxLast = m_govAtlasRefVtxLast = m_govAtlasRefLastReading = 0;
    }
    m_vramShedding = false;              // new region, new episode
    if (m_avdArmed) std::printf("[AVDEMAND] release f=%llu why=clearAll band=%s\n",
                                (unsigned long long)m_lastFrameNumber.load(std::memory_order_relaxed), texband::bandName(m_avdBand));
    m_avdArmed = m_avdNow = false; m_avdFalseRun = 0; m_avdBand = texband::kB0; m_avdBandReadings = 0;   // [AVDEMAND] new episode
    avDemandSetActive(false);
    m_govLastPassReadingFrame = UINT64_MAX;
    m_govRefuseEvt = false;              // [GOV-REFUSE]
    m_govLastRefusePassReading = UINT64_MAX;
    m_govFirstRejFrame = UINT64_MAX;
    m_govQuiesceUntilFrame = m_lastFrameNumber.load(std::memory_order_relaxed) + 600;   // ROUND 3
    // Clear pending uploads (stale data from old sim)
    {
        std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
        m_pendingUploads.clear();
        m_pendingUploadBytes.store(0, std::memory_order_relaxed);  // task #20 reset
        m_pendingDowngrades.clear();  // Increment 2: re-fit bucket, same staleness
    }
    fprintf(stdout, "[TP-TEX] Cleared %u textures (%u pending destroys; %u pinned kept; HUD pin group %zu)\n",
            count, static_cast<uint32_t>(m_pendingDestroys.size()), keptPinned, m_hudPinnedUUIDs.size());
}

// VRAM residency: image free-list opt-out, mirrored from resource_manager.cpp so the
// upload-skip latch only trusts pool reusable-space when the free-list is actually ON
// (with it OFF, freed regions aren't reusable, so occupancy < capacity is not headroom).
static bool textureImageFreeListEnabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* v = og_getenv("OPENGIRL_IMAGE_FREELIST");
        cached = (v && v[0] == '0') ? 0 : 1;
    }
    return cached != 0;
}
// Minimum reusable pool space (capacity - occupancy) for the latch to let uploads through
// at a pinned driver heap: those uploads reuse freed regions without growing the driver.
static constexpr float IMAGE_POOL_REUSE_HEADROOM_MB = 32.0f;

// ============================================================================
// [VRAM-GOV] thresholds (2026-09-13). DEFAULT-ON; these are TUNING knobs, not an
// opt-in — there is no value that disables the governor, only values that move it.
//
//   OPENGIRL_VRAM_TARGET_PCT  (default 90) steady-state ceiling on device `used`.
//   OPENGIRL_VRAM_SHED_PCT    (default 93) arm the corrective shed above this.
//   OPENGIRL_VRAM_TEX_FLOOR_MB(default 384) the allowance never falls below this, so
//                             a non-texture blowout (atlas + 4K framebuffers alone
//                             over target) degrades to a small resident set instead of
//                             evicting the crowd to zero and losing the device — the
//                             failure mode the [POOL-SLACK] note records for the two
//                             earlier eviction shapes.
// Both percentages are read as PERCENT (0-100) and clamped; shed is clamped to >= target
// so the latch can never invert into the single-threshold oscillator.
// ============================================================================
// The three knobs live in vram_governor.h now (2026-09-13) so the atlas grow/shrink in
// resource_manager.cpp steers on the SAME ceiling. Local names kept for the readers.
static float vramTargetPct()  { return vramGovTargetPct(); }
static float vramShedPct()    { return vramGovShedPct(); }
static float vramTexFloorMB() { return vramGovTexFloorMB(); }
// [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1, prereg 12E99DCD). Default ON; OPENGIRL_GOV_ONE_HEAP=0 = the governor and R1
// read the sum of every device-local heap again (master's yardstick; the B arm and the rollback).
static bool govOneHeapOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_GOV_ONE_HEAP"); return !(e && e[0] == '0'); }();
    return v;
}
// [GOV-DRIFT] (lane-CLOUD FIX12 Amendment 2, header 4F05D4EA). Item 3a: the admission base moves only with a reading
// refreshed in the same call (vk_engine.cpp vramFreshBaseOn reads the same switch). Item 3b: usedEst also carries the
// mesh-atlas allocation grown since that reading. Both default ON; =0 = master behaviour (the G1 arms).
static bool govFreshBaseOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_GOV_FRESH_BASE"); return !(e && e[0] == '0'); }();
    return v;
}
static bool govAtlasDriftOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_GOV_ATLAS_DRIFT"); return !(e && e[0] == '0'); }();
    return v;
}
// [VRAM-GOV no-mint, lane M 10-05] The governor's plain mip-drops (stage 1 off-downgrade, stage 3 in-downgrade, a floor copy
// outside a compaction) never mint a new 64 MB pool block (ResourceManager::IMAGE_POOL_NO_MINT): the copy lands in existing
// slack or fails, and the shed moves on to an eviction, which actually frees. Minting while over target raised the driver
// figure the pass exists to lower (restack gate P rsF2: +64 MB per pass, used 5438 > budget 5400). NEGCTL for the gate pin
// only (strip list, never a user opt-out): OPENGIRL_TEX_DOWN_MINT=1 = the old minting behaviour.
static bool govDownMintNegctl() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_TEX_DOWN_MINT"); return e && e[0] == '1'; }();
    return on;
}
/* [MINTBUDGET lane M 10-06] the no-mint rule is bounded by the BUDGET, not the target (owner rule: never exceed the budget).
 * A shed pass may mint up to floor((budget - used - 64 MB) / 64 MB) blocks (max 4) for its mip-drops; past that, no-mint as
 * before. With a flat no-mint, TestVenue on BoxName wedged just over target with ~500 MB of budget room: admission needs headroom vs
 * the target, the mip-drops that would make it were refused (mintRefused ~9.4k), protected avatars never completed (bisect
 * qA3/qC3; TEX_DOWN_MINT=1 arm 0/3). Render thread (set + read inside processQueue's governor pass). NEGCTL
 * OPENGIRL_TEX_MINT_BUDGET=0 = the flat no-mint (gate scaffolding, deleted after the gate). */
static int s_govMintAllowance = 0;
static bool govMintBudgetOn() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_TEX_MINT_BUDGET"); return !(e && e[0] == '0'); }();
    return on;
}
static uint64_t s_govMintAllowedN = 0;   /* [MINTBUDGET] witness: mint allowances spent */
static int32_t govDownAvoid(int32_t avoidBlock) {
    if (avoidBlock >= 0) return avoidBlock;
    if (govDownMintNegctl()) return -1;
    if (s_govMintAllowance > 0) { --s_govMintAllowance; ++s_govMintAllowedN; return -1; }   /* [MINTBUDGET] under budget */
    return ResourceManager::IMAGE_POOL_NO_MINT;
}
// Per-pass quotas for the staged shed (shedPass). Evictions match the count the
// previous gate passed to evictLRU, so the per-pass cost of that stage is unchanged;
// the mip-drop stages are GPU copies riding the frame command buffer, kept small.
static constexpr uint32_t VRAM_SHED_MAX_EVICT      = 64;
static constexpr uint32_t VRAM_SHED_MAX_DOWN_OFF   = 32;
static constexpr uint32_t VRAM_SHED_MAX_DOWN_IN    = 16;
static constexpr uint32_t VRAM_SHED_MAX_EVICT_PROT = 32;
// Block-compaction relocations per pass (GPU image->image copies into existing slack).
static constexpr uint32_t VRAM_SHED_MAX_RELOC      = 48;
// "In frustum" for the shed = stamped visible inside this many frames (the per-frame
// stampVisibleTextures protect stamp + the per-draw lookup stamp both refresh it).
static constexpr uint64_t VRAM_SHED_VISIBLE_WINDOW = 60;
// A texture that landed inside this many frames is never a downgrade victim.
static constexpr uint64_t VRAM_SHED_FRESH_FRAMES   = 120;
// [GOV-RAISE-DWELL] (lane-BUG P1, 2026-11-14): a texture whose last RAISE (a landing that grew it; a first landing
// counts) is inside this many frames is not cut by the off-frustum shed: no stage-1 or compaction mip drop, no floor
// copy, no eviction. Own stamp (m_textureRaiseFrame) and own constant: VRAM_SHED_FRESH_FRAMES also feeds block choice
// and stage 3, which P1 leaves alone. Off in a pass that may take protected textures (used > budget): the budget line
// wins. A held texture still counts as off-frustum left, so stage 3 never starts earlier for it. A hold is counted
// (dwellHeld, once per texture per pass) only where a stage reached the texture and would have cut it; skipFresh
// keeps its census meaning. Opt-out OPENGIRL_GOV_RAISE_DWELL=0.
static constexpr uint64_t VRAM_GOV_RAISE_DWELL_FRAMES = 600;
static bool govRaiseDwellOn() {
    static const bool on = []() {
        const char* v = og_getenv("OPENGIRL_GOV_RAISE_DWELL");
        return v == nullptr || std::strcmp(v, "0") != 0;
    }();
    return on;
}
// Off-frustum tier: longest side is brought down to this (or the chain's floor).
static constexpr uint32_t VRAM_SHED_OFF_TIER_MAX   = 256;
// [TEX-FLOOR] (lane B 2026-09-29, owner 09-29 evening: "keep a lowest-mip FLOOR resident for every texture, even
// off-frustum, so turning around never shows untextured objects or pop-in"; memo
// P/_LANEB_OWNER_BUGS_RESULT_2026-09-29.md 12). Where the shed would EVICT an off-frustum texture it first keeps a
// copy whose longest side is at most this (a 64x64 BC7 chain is ~5 KB), placed like any mip drop and counted in the
// budget like any resident; a texture already at the floor is never an off-frustum eviction victim. Only when the
// floor copy finds no slack does the eviction happen as before. Opt-out OPENGIRL_TEX_FLOOR=0.
static constexpr uint32_t VRAM_TEX_FLOOR_DIM       = 64;
static bool texFloorStampedOn() {   // [TPFIX C] see the stage-2b filter
    static const bool on = []() {
        const char* v = og_getenv("OPENGIRL_TEX_FLOOR_STAMPED");
        return v == nullptr || std::strcmp(v, "0") != 0;
    }();
    return on;
}
static bool texFloorEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_TEX_FLOOR");
        return !(e && e[0] == '0');
    }();
    return on;
}
// In-frustum tier: one level off anything larger than this.
static constexpr uint32_t VRAM_SHED_IN_TIER_MIN    = 512;
// Off-frustum downgrades carry a SHORT upgrade cooldown (the 900-frame refit damper
// would keep a texture that swings back into view blurry for 15 s); in-frustum ones
// carry the full damper, exactly like a re-fit.
static constexpr uint64_t VRAM_SHED_OFF_COOLDOWN   = 120;

// ============================================================================
// [HEAPWALK] / [HEAP-AUDIT] — process-heap ground-truth probe (2026-07-03).
// Gated by env OPENGIRL_HEAP_AUDIT=1 (default OFF — throwaway diagnostic, allowed
// off per repo rules). Render thread ONLY (driven from processQueue). Every ~10s
// wall-clock it HeapLock+HeapWalk's EVERY process heap, histograms the LIVE (BUSY)
// blocks into size buckets, reservoir-samples the dominant 48-144KB class + classifies
// its content, and prints the engine skin/mesh container sizes + process PrivateUsage.
//
// HeapLock SAFETY (the app runs 12+ threads): while a heap is HeapLock'd we do ONLY
// pure memory reads + arithmetic into pre-allocated static buffers — NO printf, NO
// malloc/new/free/realloc, NO std::mutex, NO container ops. ANY allocation or lock
// taken while holding HeapLock can deadlock (a peer thread holding lock L then calling
// malloc blocks on our HeapLock; if we then wait on L => deadlock). Therefore ALL
// container counters + PrivateUsage are read BEFORE the first HeapLock, and ALL printf
// happens AFTER the last HeapUnlock. There is NO early return between HeapLock and its
// matching HeapUnlock, so the lock is always released (a leaked HeapLock deadlocks the
// process). HeapWalk on a 14GB heap can be slow: the walk is timed and, if a pass
// exceeds 3000ms, the cadence auto-degrades to 60s.
// ============================================================================
#ifdef _WIN32
// ============================================================================
// [MEMSTORM-TRIPWIRE] (2026-07-03) — always-on, ~zero-cost host-RAM storm sentinel.
// Every 300 processQueue calls it reads PrivateUsage (one API call, microseconds).
// If private memory exceeds the threshold (default 12288 MB; env
// OPENGIRL_MEMSTORM_TRIP_MB, =0 disables) it prints a loud one-time banner with
// the FULL July-3 chase context (trigger avatars, memo path, repro key). It used to
// FORCE-ENABLE the [HEAPWALK] deep forensics below; since 2026-09-27 it does not (the
// walk is a render-thread hitch every ~10 s). Forensics: OPENGIRL_HEAP_AUDIT=1. Opt-out
// OPENGIRL_MEMSTORM_SENTINEL=0. Background: memory/project_memstorm_tripwire_2026-07-03.md.
// ============================================================================
static bool s_memStormTripped = false;
static void memStormSentinel() {
    static int s_enabled = -1;
    /* 16384 MB: healthy dd64 TestVenue cold-load PRIVATE peaks ~13.5GB (m14/m15 2026-07-03
     * calibration runs); the storm blows through 16GB within ~a minute of ignition on
     * its way past 30GB. 12288 tripped a false-positive on a healthy cold load (m15). */
    static uint64_t s_tripMB = 16384;
    if (s_enabled == -1) {
        const char* e = og_getenv("OPENGIRL_MEMSTORM_SENTINEL");
        s_enabled = (e && e[0] == '0') ? 0 : 1;
        const char* t = og_getenv("OPENGIRL_MEMSTORM_TRIP_MB");
        if (t) { uint64_t v = strtoull(t, nullptr, 10); s_tripMB = v; if (v == 0) s_enabled = 0; }
    }
    if (!s_enabled || s_memStormTripped) return;
    static uint32_t s_calls = 0;
    if (++s_calls % 300 != 0) return;
    PROCESS_MEMORY_COUNTERS_EX pmc; memset(&pmc, 0, sizeof(pmc));
    pmc.cb = sizeof(pmc);
    if (!GetProcessMemoryInfo(GetCurrentProcess(), (PROCESS_MEMORY_COUNTERS*)&pmc, sizeof(pmc)))
        return;
    uint64_t privMB = (uint64_t)(pmc.PrivateUsage / (1024ull * 1024ull));
    if (privMB < s_tripMB) return;
    s_memStormTripped = true;   // one-shot banner; forensics are NOT switched on (see heapAuditEnabled)
    printf("[MEMSTORM-TRIPWIRE] private memory %llu MB crossed the %llu MB sentinel — "
           "[HEAPWALK] forensics NOT auto-enabled (the walk runs on the render thread, 0.3-0.9 s "
           "each); relaunch with OPENGIRL_HEAP_AUDIT=1 to classify whether this is the known "
           "2026-07-03 storm or a NEW leak.\n",
           (unsigned long long)privMB, (unsigned long long)s_tripMB);
    fflush(stdout);
}

/* Signature confirmation — called by heapAuditTick with the walk's sub-1KB LIVE block
 * count. The 2026-07-03 storm's unique fingerprint is MILLIONS of tiny live blocks
 * ({48B+4B} node pairs at ~350K/frame); an ordinary big-texture/VRAM-pressure peak has
 * a tiny-block count in the low hundreds of thousands. Printing the full chase banner
 * only on a fingerprint MATCH keeps future unrelated leaks from masquerading as this one. */
static void memStormConfirm(uint64_t tinyLiveBlocks) {
    static bool s_verdictPrinted = false;
    if (!s_memStormTripped || s_verdictPrinted) return;
    s_verdictPrinted = true;
    if (tinyLiveBlocks > 5000000ull) {
        printf("\n"
            "==================== [MEMSTORM-TRIPWIRE: FINGERPRINT MATCH] ====================\n"
            "%llu tiny LIVE heap blocks — this IS the 2026-07-03 HOST-RAM ALLOCATION STORM.\n"
            "Signature: ~350K tiny LIVE C-heap allocations per FRAME ({48B + 4B} pairs;\n"
            "48B = map-node {next, KEY64, KEY64-echo, hash}; key halves = packed 32-bit\n"
            "pairs / atlas-offset-scale values), monotonic to 24GB+ then page-thrash.\n"
            "CONTENT-TRIGGERED: 2026-07-03 it ignited ONLY when avatars 7396655f / 82087459\n"
            "(TestVenue) were present; healthy otherwise at identical code+env+crowd size.\n"
            "NOT caused by (all A/B-exonerated): texconv, GPU decode, skin-split, loop-delete,\n"
            "MT skin build, atlas-compact, draw distance, env drift, GHC heap, GC budget.\n"
            "CHASE KIT: memory/project_memstorm_tripwire_2026-07-03.md (repo-tracked) —\n"
            "methodology, run matrix, box-protection harness. Watch the [HEAPWALK-48B]/\n"
            "[HEAPWALK-4B]/[HEAPWALK-EXACT]/[HEAPWALK-TINY-HEAPS] lines now printing every\n"
            "~10-60s: the exploding exact-size class + hex samples + [CACHE-CAP] lines name\n"
            "the container. Relevant commits: b52a6b5e (healthy base), 39d2d722/b6c23cf9/\n"
            "6735e88b/551a310f (delta window), this build (tripwire+caps+instrument).\n"
            "================================================================================\n\n",
            (unsigned long long)tinyLiveBlocks);
    } else {
        printf("[MEMSTORM-TRIPWIRE] fingerprint does NOT match the 2026-07-03 storm "
               "(tiny live blocks=%llu, storm needs >5M) — this is a DIFFERENT memory issue. "
               "The [HEAPWALK] lines now printing carry the size-class histogram + content "
               "samples; chase methodology in memory/project_memstorm_tripwire_2026-07-03.md.\n",
               (unsigned long long)tinyLiveBlocks);
    }
    fflush(stdout);
}

static bool heapAuditEnabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* v = og_getenv("OPENGIRL_HEAP_AUDIT");
        cached = (v && v[0] == '1') ? 1 : 0;
    }
    // Opt-in ONLY. A sentinel trip used to force-enable this ("|| s_memStormTripped"), which ran
    // the process-heap walk ON THE RENDER THREAD every ~10 s for the rest of the session: 277-858 ms
    // per walk, ~283 walks over 47 min in the owner's 27b session (log L139885, privMB 16450).
    // That turned a benign high-water mark into the owner's slowdown. The trip now prints its banner
    // only; forensics stay behind OPENGIRL_HEAP_AUDIT=1.
    return cached != 0;
}

// Cross-TU container accessors — same DLL image, extern "C" (no name mangling).
// (definitions: draw_builder.cpp / mesh_cache.cpp / renderer_c_api.cpp)
extern "C" uint32_t engine_rigged_invbind_count(void);
extern "C" uint32_t engine_avatar_skin_state_count(void);
extern "C" uint32_t engine_rigged_decisions_count(void);
extern "C" uint32_t engine_live_mesh_count(void);
extern "C" uint64_t lod_staging_bytes(void);
extern "C" uint64_t mesh_staging_bytes(void);
extern "C" uint32_t mesh_staging_depth(void);
// [NRDRIFT-FIELD material-class close] draw_builder's non-rigged ready-UUID carrier. Plain
// extern "C" (NOT via draw_builder.h) to match the cross-module convention above and avoid a
// dllimport-of-locally-defined-symbol warning (this TU compiles into the static lib). See
// engine_nr_push_ready_uuid in draw_builder.cpp/.h for the soft-alpha verdict-flip journal.
// src⑩d PIN_RENDER publisher. ABI values mirror draw_builder.h without including that
// header here (this TU follows the existing no-dllimport cross-module convention).
extern "C" void engine_sk_material_asset_event(
    uint8_t kind, const uint8_t uuid[16], uint8_t reason);
static constexpr uint8_t SKMA_TEXTURE_LOCAL          = 1;
static constexpr uint8_t SKMR_TEXTURE_RESIDENT_LOCAL = 1u << 0;
static constexpr uint8_t SKMR_TEXTURE_REPLACE_LOCAL  = 1u << 1;
static constexpr uint8_t SKMR_TEXTURE_EVICT_LOCAL    = 1u << 7;   // [BODYCD F3]

static void heapAuditTick() {
    if (!heapAuditEnabled()) return;

    using clock = std::chrono::steady_clock;
    static int  s_intervalSec = 10;
    static bool s_primed = false;
    static clock::time_point s_last;
    clock::time_point now = clock::now();
    if (!s_primed) { s_last = now; s_primed = true; return; }  // first sample ~intervalSec after enable
    if (std::chrono::duration_cast<std::chrono::seconds>(now - s_last).count() < s_intervalSec)
        return;
    s_last = now;

    // ---- (A) read ALL counters + PrivateUsage BEFORE any HeapLock ----
    uint32_t invBindTbl = engine_rigged_invbind_count();
    uint32_t skinState  = engine_avatar_skin_state_count();
    uint32_t riggedDec  = engine_rigged_decisions_count();
    uint32_t liveMesh   = engine_live_mesh_count();          // takes g_live_mesh_mutex (leaf, alone)
    double   lodStgMB   = (double)lod_staging_bytes()  / (1024.0*1024.0);
    uint32_t meshStgN   = mesh_staging_depth();
    double   meshStgMB  = (double)mesh_staging_bytes() / (1024.0*1024.0);

    double privMB = 0.0;
    {
        PROCESS_MEMORY_COUNTERS_EX pmc; memset(&pmc, 0, sizeof(pmc));
        pmc.cb = sizeof(pmc);
        if (GetProcessMemoryInfo(GetCurrentProcess(),
                                 (PROCESS_MEMORY_COUNTERS*)&pmc, sizeof(pmc)))
            privMB = (double)pmc.PrivateUsage / (1024.0*1024.0);
    }

    // ---- (B) histogram + reservoir classification-sampling across ALL heaps ----
    // buckets: <1K 1-16K 16-48K 48-80K 80-144K 144K-1M 1-8M >8M
    uint64_t cnt[8] = {0,0,0,0,0,0,0,0};
    uint64_t byt[8] = {0,0,0,0,0,0,0,0};
    uint64_t totCnt = 0, totByt = 0;

    static uint8_t  s_sample[12][4096];   // 48KB static — reservoir slots (no alloc under HeapLock)
    static uint32_t s_sampleLen[12];
    int      storedCount = 0;
    uint64_t inRange = 0;                 // # of 48-144KB BUSY blocks seen (reservoir denominator)
    uint32_t rng = (uint32_t)(now.time_since_epoch().count()) | 1u;   // local xorshift seed

    // second reservoir: the sub-1KB BUSY class (today's dominant leak class — the 48-144K
    // classifier never samples it). Same Algorithm-R, 16 slots, exact size + ≤32 content bytes.
    static uint8_t  s_tinyBytes[16][32];  // 512B static — first ≤32 bytes of each tiny sample
    static uint32_t s_tinySize[16];       // exact cbData of each tiny sample
    int      tinyStored  = 0;
    uint64_t tinyInRange = 0;             // # of <1K BUSY blocks seen (reservoir denominator)
    uint64_t tinyPerHeap[16] = {0};       // per-heap-index <1K BUSY counts (owner attribution)
    // exact-size counters for the pair-signature (2026-07-03 blowup: 48B+4B storm)
    static const uint32_t kExact[9] = {4, 8, 16, 24, 32, 40, 48, 56, 64};
    uint64_t exactCount[9] = {0};
    // dedicated 48B reservoir (32 samples, full 48 bytes) + 4B value capture
    static uint8_t  s_ex48[32][48];
    int      ex48Stored = 0;  uint64_t ex48Seen = 0;
    static uint32_t s_val4[32];
    int      val4Stored = 0;  uint64_t val4Seen = 0;

    /* [HEAPWALK-COMMIT] (2026-07-30) — the FREE side of the C++ heap.
     * This walk histogrammed BUSY blocks only, i.e. it measured the C++ analogue of
     * ghcLive and never its ghcMem. That is the exact blindfold just removed on the GHC
     * side, where live returns to baseline while committed ratchets (+525MB occupancy-
     * matched, +524MB per-TP-floor). C++ LIVE is likewise bounded in the 22GB death arm
     * (1675.9 -> 1832.7 MB over 218 walks), so committed-above-live is the ONLY place a
     * C++ ratchet can still hide -- and nothing has ever looked there.
     * Raw terms only, deliberately NOT pre-summed into a "committed": report levels and
     * let the analysis combine them (a derived number hides which term moved).
     * HeapLock contract preserved: four uint64 accumulators, pure arithmetic, no alloc,
     * no printf, no lock -- printed after the last HeapUnlock like everything else. */
    uint64_t freeByt = 0, freeCnt = 0, uncommByt = 0, regCommitByt = 0;

    HANDLE heaps[16];
    DWORD  nHeaps    = GetProcessHeaps(16, heaps);
    DWORD  walkHeaps = (nHeaps > 16) ? 16 : nHeaps;

    clock::time_point wstart = clock::now();
    for (DWORD hi = 0; hi < walkHeaps; ++hi) {
        HANDLE h = heaps[hi];
        if (!h) continue;
        if (!HeapLock(h)) continue;                // un-lockable heap: skip (never Unlock what we didn't Lock)
        PROCESS_HEAP_ENTRY e; memset(&e, 0, sizeof(e));   // lpData=NULL before first HeapWalk
        while (HeapWalk(h, &e)) {                   // NO alloc / NO printf / NO lock inside this loop
            if (!(e.wFlags & PROCESS_HEAP_ENTRY_BUSY)) {
                /* [HEAPWALK-COMMIT]: classify the non-BUSY entry instead of discarding it.
                 * UNCOMMITTED_RANGE is reserved-not-committed (does NOT occupy RAM, so it
                 * must stay separate from free); REGION carries the region's committed size
                 * in a union member valid only under that flag; everything else is a FREE
                 * block inside a committed region -- RAM the process holds and is not using,
                 * which is precisely the C++ mirror of RTS slack. */
                if      (e.wFlags & PROCESS_HEAP_UNCOMMITTED_RANGE) uncommByt   += (uint64_t)e.cbData;
                else if (e.wFlags & PROCESS_HEAP_REGION)            regCommitByt += (uint64_t)e.Region.dwCommittedSize;
                else { freeByt += (uint64_t)e.cbData; freeCnt++; }
                continue;
            }
            uint64_t sz = (uint64_t)e.cbData;
            int b;
            if      (sz < 1024)     b = 0;
            else if (sz < 16384)    b = 1;
            else if (sz < 49152)    b = 2;
            else if (sz < 81920)    b = 3;
            else if (sz < 147456)   b = 4;
            else if (sz < 1048576)  b = 5;
            else if (sz < 8388608)  b = 6;
            else                    b = 7;
            cnt[b]++; byt[b] += sz; totCnt++; totByt += sz;

            // reservoir-sample (Algorithm R) the 48-144KB dominant class for content classify
            if (sz >= 49152 && sz < 147456 && e.lpData) {
                inRange++;
                int slot = -1;
                if (storedCount < 12) {
                    slot = storedCount++;
                } else {
                    rng ^= rng << 13; rng ^= rng >> 17; rng ^= rng << 5;   // xorshift32
                    uint64_t j = rng % inRange;
                    if (j < 12) slot = (int)j;
                }
                if (slot >= 0) {
                    uint32_t n = (sz < 4096) ? (uint32_t)sz : 4096u;
                    memcpy(s_sample[slot], e.lpData, n);   // pure copy of BUSY user data — safe under HeapLock
                    s_sampleLen[slot] = n;
                }
            }

            // second reservoir (Algorithm R, 16 samples) over the sub-1KB BUSY class
            if (sz < 1024 && e.lpData) {
                tinyInRange++;
                tinyPerHeap[hi]++;
                for (int x = 0; x < 9; ++x) if (sz == kExact[x]) { exactCount[x]++; break; }
                if (sz == 48) {           // dedicated reservoir over the 48B storm class
                    ex48Seen++;
                    int slot = -1;
                    if (ex48Stored < 32) slot = ex48Stored++;
                    else {
                        rng ^= rng << 13; rng ^= rng >> 17; rng ^= rng << 5;
                        uint64_t j = rng % ex48Seen;
                        if (j < 32) slot = (int)j;
                    }
                    if (slot >= 0) memcpy(s_ex48[slot], e.lpData, 48);
                }
                if (sz == 4) {            // capture raw 4B values
                    val4Seen++;
                    int slot = -1;
                    if (val4Stored < 32) slot = val4Stored++;
                    else {
                        rng ^= rng << 13; rng ^= rng >> 17; rng ^= rng << 5;
                        uint64_t j = rng % val4Seen;
                        if (j < 32) slot = (int)j;
                    }
                    if (slot >= 0) memcpy(&s_val4[slot], e.lpData, 4);
                }
                int tslot = -1;
                if (tinyStored < 16) {
                    tslot = tinyStored++;
                } else {
                    rng ^= rng << 13; rng ^= rng >> 17; rng ^= rng << 5;   // xorshift32
                    uint64_t j = rng % tinyInRange;
                    if (j < 16) tslot = (int)j;
                }
                if (tslot >= 0) {
                    uint32_t n = (sz < 32) ? (uint32_t)sz : 32u;
                    memcpy(s_tinyBytes[tslot], e.lpData, n);   // pure copy — safe under HeapLock
                    s_tinySize[tslot] = (uint32_t)sz;          // exact user size
                }
            }
        }
        HeapUnlock(h);                              // ALWAYS released (single exit for this heap)
    }
    clock::time_point wend = clock::now();
    long long walkMs = std::chrono::duration_cast<std::chrono::milliseconds>(wend - wstart).count();

    // ---- (C) classify sampled blocks (AFTER unlock — pure arithmetic on the copies) ----
    int clsVtx = 0, clsRgba = 0, clsZero = 0, clsOther = 0;
    for (int s = 0; s < storedCount; ++s) {
        uint32_t n  = s_sampleLen[s];
        const uint8_t* d = s_sample[s];
        uint32_t nd = n / 4;                         // dword count
        uint32_t vtx = 0, ff = 0, zeroBytes = 0;
        for (uint32_t k = 0; k < nd; ++k) {
            uint8_t hb = d[k * 4 + 3];               // stride-4 offset-3 = float32 high byte / RGBA alpha
            if (hb >= 0x3a && hb <= 0x44) vtx++;      // world-coord float32 exponent band
            if (hb == 0xff)               ff++;       // opaque alpha
        }
        for (uint32_t k = 0; k < n; ++k) if (d[k] == 0) zeroBytes++;
        double fVtx  = nd ? (double)vtx / nd : 0.0;
        double fFF   = nd ? (double)ff  / nd : 0.0;
        double fZero = n  ? (double)zeroBytes / n : 0.0;
        if      (fVtx  > 0.55) clsVtx++;
        else if (fFF   > 0.85) clsRgba++;
        else if (fZero > 0.85) clsZero++;
        else                   clsOther++;
    }
    char hex[65]; hex[0] = 0;
    if (storedCount > 0) {
        static const char* HEXD = "0123456789abcdef";
        uint32_t n = (s_sampleLen[0] < 32) ? s_sampleLen[0] : 32;
        for (uint32_t k = 0; k < n; ++k) {
            hex[k * 2]     = HEXD[s_sample[0][k] >> 4];
            hex[k * 2 + 1] = HEXD[s_sample[0][k] & 0xf];
        }
        hex[n * 2] = 0;
    }

    // ---- (C-tiny) classify sampled sub-1KB blocks (AFTER unlock — pure arithmetic on copies) ----
    int tClsText = 0, tClsZero = 0, tClsPtr = 0, tClsOther = 0;
    for (int s = 0; s < tinyStored; ++s) {
        uint32_t sz = s_tinySize[s];
        uint32_t m  = (sz < 32) ? sz : 32;           // bytes actually copied
        const uint8_t* d = s_tinyBytes[s];
        uint32_t ascii = 0, zeros = 0;
        for (uint32_t k = 0; k < m; ++k) {
            if (d[k] >= 0x20 && d[k] <= 0x7e) ascii++;   // printable ASCII
            if (d[k] == 0)                    zeros++;
        }
        // pointer-node heuristic: 8-byte-aligned little-endian qword loads
        uint64_t qw[4] = {0,0,0,0};
        uint32_t q = m / 8;
        for (uint32_t k = 0; k < q; ++k) memcpy(&qw[k], d + k * 8, 8);
        bool ptrnode = false;
        for (uint32_t k = 0; k < q; ++k)               // a single module/code pointer (0x00007ff...)
            if (qw[k] >= 0x00007ff000000000ULL && qw[k] <= 0x00007fffffffffffULL) ptrnode = true;
        for (uint32_t k = 0; k + 1 < q; ++k)           // two consecutive in-process heap pointers
            if (qw[k]   >= 0x0000010000000000ULL && qw[k]   <= 0x00007fffffffffffULL &&
                qw[k+1] >= 0x0000010000000000ULL && qw[k+1] <= 0x00007fffffffffffULL) ptrnode = true;
        double fAscii = m ? (double)ascii / m : 0.0;
        if      (fAscii > 0.8)     tClsText++;
        else if (m && zeros == m)  tClsZero++;
        else if (ptrnode)          tClsPtr++;
        else                       tClsOther++;
    }

    // ---- (D) auto-degrade cadence if a walk got expensive ----
    if (walkMs > 3000 && s_intervalSec < 60) {
        s_intervalSec = 60;
        printf("[HEAPWALK] WARNING: walk took %lldms (>3000ms) — degrading cadence to 60s\n", walkMs);
    }

    // ---- (E) print (AFTER the last HeapUnlock) ----
    const double MB = 1024.0 * 1024.0;
    printf("[HEAPWALK] live: <1K=%llu/%.1fMB 1-16K=%llu/%.1fMB 16-48K=%llu/%.1fMB "
           "48-80K=%llu/%.1fMB 80-144K=%llu/%.1fMB 144K-1M=%llu/%.1fMB 1-8M=%llu/%.1fMB "
           ">8M=%llu/%.1fMB total=%llu/%.1fMB heaps=%lu (walk took %lldms)\n",
           (unsigned long long)cnt[0], byt[0]/MB, (unsigned long long)cnt[1], byt[1]/MB,
           (unsigned long long)cnt[2], byt[2]/MB, (unsigned long long)cnt[3], byt[3]/MB,
           (unsigned long long)cnt[4], byt[4]/MB, (unsigned long long)cnt[5], byt[5]/MB,
           (unsigned long long)cnt[6], byt[6]/MB, (unsigned long long)cnt[7], byt[7]/MB,
           (unsigned long long)totCnt, totByt/MB, (unsigned long)walkHeaps, walkMs);
    /* [HEAPWALK-COMMIT] the term nobody has measured. live is the BUSY total above;
     * free is committed-but-unused (the C++ mirror of ghcMem-minus-ghcLive); uncomm is
     * reserved-not-committed and does NOT occupy RAM; regionCommit is the heap manager's
     * own view, printed as an independent cross-check rather than folded into a sum.
     * If free ratchets while live stays bounded, the C++ heap has the same pathology as
     * the GHC heap and the fix direction (kill the churn) serves both. */
    printf("[HEAPWALK-COMMIT] live=%.1fMB free=%.1fMB/%llublk uncomm=%.1fMB regionCommit=%.1fMB "
           "liveShare=%.1f%%\n",
           totByt/MB, freeByt/MB, (unsigned long long)freeCnt, uncommByt/MB, regCommitByt/MB,
           (totByt + freeByt) > 0 ? (100.0 * (double)totByt / (double)(totByt + freeByt)) : 0.0);
    printf("[HEAPWALK-CLS] 48-144K sample: vertexlike=%d rgba=%d zero=%d other=%d firstBytes=%s\n",
           clsVtx, clsRgba, clsZero, clsOther, (storedCount > 0) ? hex : "<none>");
    // sub-1KB reservoir: size list + content classification (the dominant leak class)
    char tsizes[256]; tsizes[0] = 0;
    {
        int off = 0;
        for (int s = 0; s < tinyStored && off < (int)sizeof(tsizes) - 12; ++s)
            off += snprintf(tsizes + off, sizeof(tsizes) - off, "%s%u",
                            (s == 0) ? "" : ",", s_tinySize[s]);
    }
    printf("[HEAPWALK-TINY] n=%d sizes=%s cls=text:%d/zero:%d/ptrnode:%d/other:%d\n",
           tinyStored, (tinyStored > 0) ? tsizes : "<none>",
           tClsText, tClsZero, tClsPtr, tClsOther);
    {
        char perHeap[256]; int off = 0;
        for (DWORD hpi = 0; hpi < walkHeaps && off < (int)sizeof(perHeap) - 24; ++hpi)
            off += snprintf(perHeap + off, sizeof(perHeap) - off, "%s%u:%llu",
                            (hpi == 0) ? "" : " ", (unsigned)hpi,
                            (unsigned long long)tinyPerHeap[hpi]);
        printf("[HEAPWALK-TINY-HEAPS] %s\n", perHeap);
    }
    memStormConfirm(tinyInRange);   // one-shot storm-fingerprint verdict after a sentinel trip
    {   // exact-size storm profile
        char ex[256]; int off = 0;
        for (int x = 0; x < 9; ++x)
            off += snprintf(ex + off, sizeof(ex) - off, "%s%u:%llu",
                            (x == 0) ? "" : " ", kExact[x], (unsigned long long)exactCount[x]);
        printf("[HEAPWALK-EXACT] %s (48B seen=%llu, 4B seen=%llu)\n",
               ex, (unsigned long long)ex48Seen, (unsigned long long)val4Seen);
    }
    if (ex48Stored > 0) {   // 48B structure analysis: {qw0,qw1,qw2,qw3,qw4,qw5}
        int ptrHeads = 0, ptrTails = 0, qwEq = 0;
        char dbls[512]; int off = 0;
        for (int s = 0; s < ex48Stored; ++s) {
            uint64_t qw[6];
            memcpy(qw, s_ex48[s], 48);
            if (qw[0] >= 0x0000010000000000ULL && qw[0] <= 0x00007fffffffffffULL) ptrHeads++;
            if (qw[3] >= 0x0000010000000000ULL && qw[3] <= 0x00007fffffffffffULL) ptrTails++;
            if (qw[1] == qw[2]) qwEq++;
            double d; memcpy(&d, &qw[1], 8);
            if (s < 12 && off < (int)sizeof(dbls) - 24)
                off += snprintf(dbls + off, sizeof(dbls) - off, "%s%.4g", (s == 0) ? "" : ",", d);
        }
        printf("[HEAPWALK-48B] n=%d ptrHead=%d ptrTail=%d qw1==qw2=%d qw1-as-double=[%s]\n",
               ex48Stored, ptrHeads, ptrTails, qwEq, dbls);
        // full hex of two samples for offline structure matching
        static const char* HEXD2 = "0123456789abcdef";
        for (int s = 0; s < ((ex48Stored < 2) ? ex48Stored : 2); ++s) {
            char fh[97];
            for (int k = 0; k < 48; ++k) { fh[k*2] = HEXD2[s_ex48[s][k] >> 4]; fh[k*2+1] = HEXD2[s_ex48[s][k] & 0xf]; }
            fh[96] = 0;
            printf("[HEAPWALK-48B-HEX] %s\n", fh);
        }
    }
    if (val4Stored > 0) {   // 4B value distribution
        char vs[256]; int off = 0;
        for (int s = 0; s < val4Stored && off < (int)sizeof(vs) - 12; ++s)
            off += snprintf(vs + off, sizeof(vs) - off, "%s%u", (s == 0) ? "" : ",", s_val4[s]);
        printf("[HEAPWALK-4B] n=%d values=[%s]\n", val4Stored, vs);
    }
    {
        static const char* HEXD = "0123456789abcdef";
        int nShow = (tinyStored < 4) ? tinyStored : 4;
        for (int s = 0; s < nShow; ++s) {
            char thex[65];
            uint32_t m = (s_tinySize[s] < 32) ? s_tinySize[s] : 32;
            for (uint32_t k = 0; k < m; ++k) {
                thex[k * 2]     = HEXD[s_tinyBytes[s][k] >> 4];
                thex[k * 2 + 1] = HEXD[s_tinyBytes[s][k] & 0xf];
            }
            thex[m * 2] = 0;
            printf("[HEAPWALK-TINY-HEX] sz=%u bytes=%s\n", s_tinySize[s], thex);
        }
    }
    printf("[HEAP-AUDIT] privMB=%.1f invBindTbl=%u skinState=%u riggedDec=%u liveMesh=%u "
           "lodStgMB=%.1f meshStgN=%u meshStgMB=%.1f\n",
           privMB, invBindTbl, skinState, riggedDec, liveMesh, lodStgMB, meshStgN, meshStgMB);
    fflush(stdout);
}
#else
static void heapAuditTick() {}
static void memStormSentinel() {}
#endif

// [HUDPIN] Swap the posted HUD texture set into the HUD pin group (render thread). No-op
// unless Haskell posted a new set, which it does only when the set changes.
void TextureManager::applyPendingHudPins() {
    std::vector<TexUUID> next;
    {
        std::lock_guard<std::mutex> lk(m_hudPinPostMutex);
        if (!m_hudPinPostedValid) return;
        next = std::move(m_hudPinPosted);
        m_hudPinPosted.clear();
        m_hudPinPostedValid = false;
    }
    std::unordered_set<TexUUID, TexUUIDHasher> nextSet(next.begin(), next.end());
    uint32_t added = 0, removed = 0;
    for (const TexUUID& u : m_hudPinnedUUIDs) {
        if (nextSet.count(u)) continue;
        if (!m_systemPinnedUUIDs.count(u)) m_pinnedUUIDs.erase(u);
        ++removed;
    }
    for (const TexUUID& u : nextSet) {
        if (m_hudPinnedUUIDs.count(u)) continue;
        m_pinnedUUIDs.insert(u);
        ++added;
    }
    m_hudPinnedUUIDs = std::move(nextSet);
    printf("[TEXPIN-ENGINE] HUD pin group=%zu (+%u -%u) totalPinned=%zu\n",
           m_hudPinnedUUIDs.size(), added, removed, m_pinnedUUIDs.size());
    fflush(stdout);
}

uint32_t TextureManager::processQueue(uint64_t frameNumber, uint32_t maxCount) {
    // ROUND 3: heartbeat + watchdog. Cheap: two relaxed stores per frame.
    rtWatchdogStart();
    s_rtFrame.store(frameNumber, std::memory_order_relaxed);
    rtPhaseSet("processQueue:entry");
    applyPendingHudPins();   // [HUDPIN] change-driven: returns at once unless a new set was posted
    // [TELPHASE R5b] site 81, P=300 (was residue 0).
    if (telphase::due(300, 81, frameNumber)) {
        printf("[RT-HEARTBEAT] f=%llu phase=%s resident=%zu pendingDestroy=%zu shedding=%d quiescedUntil=%llu poolBlocks=%u\n",
               (unsigned long long)frameNumber, rtPhaseGet(), m_textureMap.size(), m_pendingDestroys.size(),
               m_vramShedding ? 1 : 0, (unsigned long long)m_govQuiesceUntilFrame, Renderer_ImagePoolBlockCount());
        fflush(stdout);
    }
    m_lastFrameNumber.store(frameNumber, std::memory_order_release);  // P0.2: release store
    texChurnDamperBanner();  // host-RAM churn-damper knobs, printed once
    if (maxCount == 0) maxCount = DEFAULT_MAX_TEXTURES_PER_FRAME;

    // [TEX-AUDIT] zombie/duplicate audit (read-only, every ~300 frames, always
    // on at this rate). images = live VkImage-owning texture-pool slots
    // (ResourceManager::_textureAllocCount — incremented at the actual image
    // creation sites in createTextureBatch/Sync/font paths, decremented in
    // destroyTexture next to its vkDestroyImage); mapped = m_textureMap UUID
    // entries; pendingDestroy = deferred-destroy queue depth. zombies =
    // images - mapped - pendingDestroy. The steady baseline is the non-UUID
    // image set (fonts, UI, default/terrain textures, in-flight batch handles
    // not yet mapped); SUSTAINED GROWTH of zombies = leaked duplicates
    // (handles dropped from the map without a destroy enqueue). pendingDestroy
    // is also the live both-resident duplicate count (old+new image for the
    // same UUID awaiting the deferred destroy).
    // [TELPHASE R5b] site 82, P=300 (was residue 0). Independent of site 81: neither
    // block resets state the other reads, so distinct ids are correct.
    if (frameNumber > 0 && telphase::due(300, 82, frameNumber) && m_resourceManager) {
        long long images   = (long long)m_resourceManager->getTextureCount();
        long long mapped   = (long long)m_textureMap.size();
        long long pendingD = (long long)m_pendingDestroys.size();
        // created = cumulative vkCreateImage count (monotonic). images stays
        // bounded while created climbs = texture CHURN (each create leaks NVIDIA
        // usermode host bookkeeping that never decommits) — the host-RAM leak
        // instrument. The churn dampers below hold created's growth rate down.
        unsigned long long created = (unsigned long long)m_resourceManager->getTextureCreateCumulative();
        printf("[TEX-AUDIT] images=%lld mapped=%lld pendingDestroy=%lld zombies=%lld created=%llu\n",
               images, mapped, pendingD, images - mapped - pendingD, created);
        size_t roleRows4396=0,residentRows4396=0;uint64_t pairCap4396=0,pairResident4396=0,demandRefused4396=0;
        {std::shared_lock<std::shared_mutex> roleLock4396(m_resolutionMutex);
         roleRows4396=m_textureRoles.size();residentRows4396=m_textureResolution.size();
         pairCap4396=m_rolePairCapacity4396;pairResident4396=m_rolePairResident4396;demandRefused4396=m_roleDemandRefused4396;}
        // Copy scalar counters, then release before any log I/O. No new lock order.
        printf("[TEX-ROLE4396] frame=%llu tracked=%zu resident=%zu reserve=%zu pairCapacity=%llu pairResident=%llu demandRefused=%llu policy=resident-credit\n",
               (unsigned long long)frameNumber,roleRows4396,residentRows4396,ROLE_STATE_CAP1176,
               (unsigned long long)pairCap4396,(unsigned long long)pairResident4396,(unsigned long long)demandRefused4396);
        if (texEagerRebindOn()) {
            printf("[TEX-REBIND] rebinds=%llu materialsTouched=%llu\n",
                   (unsigned long long)s_rebindReplacements,
                   (unsigned long long)s_rebindMaterialsTouched);
        }
        // [WHITEDIAG] tombstone heal-on-reupload state: outstanding = destroyed
        // UUIDs whose materials are still stranded on a dead handle (heal fires
        // when/if they re-upload); heals = rebinds queued by the fix.
        printf("[WHITEDIAG] tombstones=%zu recorded=%llu heals=%llu\n",
               m_destroyedTombstones.size(),
               (unsigned long long)s_tombstonesRecorded,
               (unsigned long long)s_tombstoneHeals);
        // [TEX-FLAP] cumulative per-texture cut / raise witness (flapNote). Sources: up = a coarser re-upload on the
        // normal route, dem = refit demote, gov = governor mip drop, ev = eviction. flaps = sum(cutAfterRaise) +
        // raiseAfterCut; a gate leg reads the delta across its still window. sensorTruth = the [SENSOR-TRUTH] arm.
        {
            const uint64_t* c = m_flapCuts; const uint64_t* r = m_flapCutAfterRaise;
            const uint64_t flaps = r[1] + r[2] + r[3] + r[4] + m_flapRaiseAfterCut;
            printf("[TEX-FLAP] f=%llu sensorTruth=%d window=%llu tracked=%zu lands=%llu raises=%llu"
                   " cuts(up/dem/gov/ev)=%llu/%llu/%llu/%llu flaps=%llu cutAfterRaise(up/dem/gov/ev)=%llu/%llu/%llu/%llu"
                   " raiseAfterCut=%llu flapTex=%llu cyclers=%llu\n",
                   (unsigned long long)frameNumber, sensorTruthOn() ? 1 : 0,
                   (unsigned long long)FLAP_WINDOW_FRAMES, m_flapState.size(),
                   (unsigned long long)m_flapLands, (unsigned long long)m_flapRaises,
                   (unsigned long long)c[1], (unsigned long long)c[2], (unsigned long long)c[3],
                   (unsigned long long)c[4], (unsigned long long)flaps,
                   (unsigned long long)r[1], (unsigned long long)r[2], (unsigned long long)r[3],
                   (unsigned long long)r[4], (unsigned long long)m_flapRaiseAfterCut,
                   (unsigned long long)m_flapTex, (unsigned long long)m_flapCyclers);
        }
        // [BC7-AUDIT] TAM INC-0: is the residency ledger in the wrong units?
        // ([SENSOR-TRUTH] F1, 2026-10-19: the ledger now books the true bytes, so with the switch ON `ratio`
        // reads ~1.00 -- this line is F1's own witness. The history below is master's booking.)
        // m_textureSizeBytes records w*h*4 (RGBA) at the upload site below (~:1539),
        // but the format decision (useBC7) is made LATER and ELSEWHERE, in
        // ResourceManager::createTextureBatch — TextureManager never learns the image
        // became VK_FORMAT_BC7_SRGB_BLOCK. If the resident set is mostly BC7 then
        // m_liveTextureSizeBytes — the numerator behind the 0.80 evict fast-confirm
        // (:1247), the 0.88 admission ceiling (:1292) and evictLRU's freedMB credit
        // (:2308) — is inflated ~3x, which would make the trigger fire too often and
        // the pass free too little. This block is READ-ONLY: it walks m_textureMap
        // and compares, and writes NOTHING. It does not touch the ledger, any
        // threshold, or any eviction decision. Same thread + same cadence as the
        // [TEX-AUDIT] line above, so it inherits its locking discipline (m_textureMap
        // is main/render-thread-only) and its ~zero cost.
        //   claimed  = the ledger under audit (m_textureSizeBytes)
        //   true     = InternalTexture::imagePoolSize == reqs.size from
        //              vkGetImageMemoryRequirements: the bytes the image pool actually
        //              reserved (real format, real mip chain, alignment padding)
        //   analytic = the same footprint recomputed independently here from
        //              (w,h,mipLevels,isBC7). It exists to cross-check `true`: a large
        //              analytic-vs-true gap means padding/alignment, not format, and
        //              the ratio would then be an allocator story, not a BC7 story.
        if (m_resourceManager) {
            uint64_t claimedB = 0, trueB = 0, analyticB = 0;
            uint64_t bc7ClaimB = 0, bc7TrueB = 0, rgbaClaimB = 0, rgbaTrueB = 0;
            long long nBC7 = 0, nRGBA = 0, nStale = 0, nUnpooled = 0, nNoClaim = 0;
            for (const auto& kv : m_textureMap) {
                uint64_t tb = 0; bool isBC7 = false;
                uint32_t w = 0, h = 0, mips = 1;
                if (!m_resourceManager->getTextureAllocInfo(kv.second, tb, isBC7, w, h, mips)) {
                    ++nStale;          // handle no longer names a live pool slot
                    continue;
                }
                uint64_t cb = 0;
                auto cIt = m_textureSizeBytes.find(kv.first);
                if (cIt != m_textureSizeBytes.end()) cb = (uint64_t)cIt->second;
                else ++nNoClaim;       // resident but absent from the ledger it drives
                // independent recompute of the true footprint from format + mip chain
                const uint64_t an = analyticImageBytes(w, h, mips, isBC7);
                if (tb == 0) { ++nUnpooled; tb = an; }  // non-pooled slot: fall back to analytic
                claimedB += cb; trueB += tb; analyticB += an;
                if (isBC7) { ++nBC7;  bc7ClaimB  += cb; bc7TrueB  += tb; }
                else       { ++nRGBA; rgbaClaimB += cb; rgbaTrueB += tb; }
            }
            const double MB = 1024.0 * 1024.0;
            printf("[BC7-AUDIT] claimedMB=%.1f trueMB=%.1f ratio=%.2f analyticMB=%.1f"
                   " ledgerLiveMB=%.1f n=%lld bc7=%lld rgba=%lld stale=%lld"
                   " unpooled=%lld noClaim=%lld\n",
                   claimedB / MB, trueB / MB,
                   (trueB > 0 ? (double)claimedB / (double)trueB : 0.0),
                   analyticB / MB,
                   (double)m_liveTextureSizeBytes / MB,
                   nBC7 + nRGBA, nBC7, nRGBA, nStale, nUnpooled, nNoClaim);
            printf("[BC7-AUDIT-MIX] bc7ClaimMB=%.1f bc7TrueMB=%.1f bc7Ratio=%.2f"
                   " rgbaClaimMB=%.1f rgbaTrueMB=%.1f rgbaRatio=%.2f\n",
                   bc7ClaimB / MB, bc7TrueB / MB,
                   (bc7TrueB  > 0 ? (double)bc7ClaimB  / (double)bc7TrueB  : 0.0),
                   rgbaClaimB / MB, rgbaTrueB / MB,
                   (rgbaTrueB > 0 ? (double)rgbaClaimB / (double)rgbaTrueB : 0.0));

            // ================== [POOL-SLACK] — THE nonTex SPLIT ==================
            // The vramtruth arc (parked 2026-08-04) measured nonTexMB = 3100-3800MB,
            // 62-70% of everything the process holds on this 6GB card, and could not
            // say what it IS. Two eviction shapes died against it for one shared
            // reason: the image pool returns a 64MB block to the driver only when the
            // block fully empties, so driver-used is a high-water mark that eviction
            // cannot pull down. Evict less and VRAM ratchets past the cliff (+68%
            // frame time); evict more and the pass cannot move the number it regulates,
            // so it evicts everything and the device is lost. No policy written against
            // m_cachedVramUsedMB can be stable until the pool can give blocks back.
            //
            // Whether POOL COMPACTION is worth building is exactly the question "how
            // much of nonTex is slack", so this line answers it directly, in three
            // buckets that must sum to nonTex:
            //   imgSlack   = image-pool capacity - occupancy. COMPACTION-ADDRESSABLE:
            //                relocating live sub-allocations to empty whole blocks
            //                would hand these bytes back to the driver.
            //   atlasCmt   = the vertex+index DEVICE_LOCAL atlas allocations, committed
            //                in full at startup (createAtlas -> createVkBuffer with the
            //                whole VERTEX_ATLAS_SIZE / INDEX_ATLAS_SIZE). Resident from
            //                frame one regardless of occupancy. Their own slack is a
            //                RESERVATION-SIZING lever, not a compaction one, so it is
            //                printed but held apart from imgSlack.
            //   residual   = what is left: framebuffers, depth, shadow maps, swapchain,
            //                descriptor/UBO memory, driver overhead. Genuine, and the
            //                floor under any VRAM plan.
            //
            // CROSS-CHECK, and it is the reason imgLive is printed next to trueMB:
            // textures are the image pool's only tenant, so imgLive should track the
            // authoritative walk above (trueB). A large gap means one of the two is
            // wrong and this whole split is void — read it before trusting a verdict.
            //
            // m_cachedVramUsedMB is the lagged driver sensor and is refreshed BELOW
            // this block, so it is up to one query interval (~0.5s) stale here. That
            // is the same vintage the eviction gates themselves read, which is what
            // makes the arithmetic comparable to their behaviour. Read-only.
            {
                ResourceManager::PoolSlackStats ps = m_resourceManager->getPoolSlackStats();
                const double imgSlack  = (double)ps.imgCapMB - (double)ps.imgLiveMB;
                const double vtxSlack  = (double)ps.vtxAtlasCapMB - (double)ps.vtxAtlasLiveMB;
                const double idxSlack  = (double)ps.idxAtlasCapMB - (double)ps.idxAtlasLiveMB;
                const double atlasCmt  = (double)ps.vtxAtlasCapMB + (double)ps.idxAtlasCapMB;
                const double trueMB    = (double)trueB / MB;
                double nonTexMB = (double)m_cachedVramUsedMB - trueMB;
                if (nonTexMB < 0.0) nonTexMB = 0.0;   // lagged sensor can read stale-low
                const double residual  = nonTexMB - imgSlack - atlasCmt;
                printf("[POOL-SLACK] imgCap=%.0f imgLive=%.0f imgSlack=%.0f blocks=%u empty=%u"
                       " | vtxCap=%.0f vtxLive=%.0f vtxSlack=%.0f"
                       " | idxCap=%.0f idxLive=%.0f idxSlack=%.0f"
                       " | devSlack=%.0f\n",
                       (double)ps.imgCapMB, (double)ps.imgLiveMB, imgSlack,
                       ps.imgBlocks, ps.imgEmptyBlocks,
                       (double)ps.vtxAtlasCapMB, (double)ps.vtxAtlasLiveMB, vtxSlack,
                       (double)ps.idxAtlasCapMB, (double)ps.idxAtlasLiveMB, idxSlack,
                       imgSlack + vtxSlack + idxSlack);
                printf("[POOL-SPLIT] usedMB=%.0f budgetMB=%.0f vramP=%.0f%% texTrueMB=%.0f"
                       " nonTexMB=%.0f = imgSlack=%.0f + atlasCmt=%.0f + residual=%.0f\n",
                       (double)m_cachedVramUsedMB, (double)m_cachedVramBudgetMB,
                       (m_cachedVramBudgetMB > 0.0f
                           ? (m_cachedVramUsedMB / m_cachedVramBudgetMB) * 100.0f : 0.0f),
                       trueMB, nonTexMB, imgSlack, atlasCmt, residual);
                printf("[POOL-SLACK-HOST] hostVtxCap=%.0f hostVtxLive=%.0f"
                       " hostIdxCap=%.0f hostIdxLive=%.0f bufPoolCap=%.0f\n",
                       (double)ps.hostVtxCapMB, (double)ps.hostVtxLiveMB,
                       (double)ps.hostIdxCapMB, (double)ps.hostIdxLiveMB,
                       (double)ps.bufPoolCapMB);

                // ============ [VRAM-LEDGER] — SPLITTING THE RESIDUAL ============
                // [POOL-SPLIT] above ends at `residual`, which measured 1309MB at
                // settled — 40% of everything non-texture this process holds, and
                // the largest unaudited block on this 6GB card. It is unaudited
                // because it is a SUBTRACTION: nothing enumerates what is inside
                // it, so every candidate named in the war table (the mesh cache,
                // the staging slots, UBO/descriptor pools, the G-buffer and shadow
                // attachments, the swapchain, driver overhead) was a guess.
                //
                // The ledger answers it by attribution rather than by subtraction:
                // it interposes on vkAllocateMemory/vkFreeMemory, so every device
                // allocation this engine makes is billed to the source line that
                // asked for it, and what remains after ALL of them is the driver's
                // own overhead. See vram_ledger.h for the mechanism and — equally
                // important — for the three things it structurally cannot see
                // (swapchain, which is recorded analytically instead; vendored
                // imgui; and driver-internal memory such as the descriptor pool's
                // backing store, which is the term this audit is trying to size).
                //
                // Same 300-frame cadence, same thread, same read-only discipline
                // as every line above it. It is passed the SAME lagged
                // m_cachedVramUsedMB the [POOL-SPLIT] arithmetic uses, so the two
                // residuals are directly comparable rather than one interval apart.
                slVramLedgerReport(m_cachedVramUsedMB, m_cachedVramBudgetMB,
                                   (float)(trueB / MB));

                // [DESC-POOL] the one device allocation in this engine that the
                // ledger structurally CANNOT see. vkCreateDescriptorPool commits
                // its backing store inside the driver; no VkDeviceMemory is ever
                // handed to us, so those bytes are part of the closing residual
                // by construction and no accessor can extract them.
                //
                // What CAN be read is how far the pool is oversized, and that is
                // the actionable half. initDescriptorPool sizes everything off
                // one constant, MAX_MATERIALS = 131072 (resource_manager.cpp),
                // whose own comment records it as "Session-23 buffer-doubling
                // diagnostic: 2x (65536 -> 131072) for bifurcation hypothesis"
                // and estimates the 65536 tier at ~200MB. So the live-vs-max
                // ratio below is what says whether that doubling is still paid
                // for, and it is printed next to the residual it is suspected of
                // dominating. Two const scalar reads; decides nothing.
                printf("[DESC-POOL] setsLive=%u setsMax=%u created=%llu destroyed=%llu"
                       " headroomX=%.1f\n",
                       m_resourceManager->getDescriptorSetCount(),
                       m_resourceManager->getDescriptorSetMax(),
                       (unsigned long long)m_resourceManager->getDescriptorSetCreatedTotal(),
                       (unsigned long long)m_resourceManager->getDescriptorSetDestroyedTotal(),
                       (m_resourceManager->getDescriptorSetCount() > 0
                            ? (double)m_resourceManager->getDescriptorSetMax() /
                              (double)m_resourceManager->getDescriptorSetCount()
                            : 0.0));

                // [BC7-SCRATCH] CLIFF-HEADROOM: the 64MB DEVICE_LOCAL block scratch
                // the ledger bills to resource_manager.cpp:111, re-priced against
                // what a batch actually uses now that TAM INC-1's bake cache serves
                // hits from staging and consumes none of it. `usedPct` is the
                // fraction of the RESERVED bytes that the worst batch ever needed;
                // `idle` counts batches that touched none of it at all. Read-only --
                // shrinking on this evidence is a separate, pre-registered change.
                {
                    uint64_t capB = 0, perB = 0, hwB = 0, batches = 0, idle = 0, ovf = 0;
                    uint32_t nbuf = 0;
                    m_resourceManager->getBC7ScratchStats(capB, perB, nbuf, hwB,
                                                          batches, idle, ovf);
                    printf("[BC7-SCRATCH] capMB=%.1f (%u x %.1fMB) highWaterMB=%.2f "
                           "usedPct=%.1f%% batches=%llu idleBatches=%llu overflows=%llu\n",
                           (double)capB / (1024.0 * 1024.0), nbuf,
                           (double)perB / (1024.0 * 1024.0),
                           (double)hwB / (1024.0 * 1024.0),
                           (perB > 0 ? 100.0 * (double)hwB / (double)perB : 0.0),
                           (unsigned long long)batches,
                           (unsigned long long)idle,
                           (unsigned long long)ovf);
                    uint64_t chains = 0, r1skip = 0, numOnly = 0;
                    m_resourceManager->getBC7RoleStats(chains, r1skip, numOnly);
                    uint64_t colourDrops = 0, colourPromotions = 0;
                    {std::shared_lock<std::shared_mutex> roleLock(m_resolutionMutex);
                     colourDrops = m_roleColourDropsMat1; colourPromotions = m_roleColourPromotionsMat1;}
                    printf("[BC7-ROLES] chainsEncoded=%llu role1Skipped=%llu numericOnlyImages=%llu "
                           "uploads colour=%llu pair=%llu numeric=%llu assumedColourDrops=%llu colourPromotions=%llu\n",
                           (unsigned long long)chains, (unsigned long long)r1skip, (unsigned long long)numOnly,
                           (unsigned long long)m_roleUploadsMat1[0], (unsigned long long)m_roleUploadsMat1[1],
                           (unsigned long long)m_roleUploadsMat1[2],
                           (unsigned long long)colourDrops, (unsigned long long)colourPromotions);
                }
            }
        }
        fflush(stdout);
    }

    // [MEMSTORM-TRIPWIRE] always-on sentinel (1 PrivateUsage read / 300 calls —
    // ~zero cost). On trip it prints the July-3 chase banner and force-enables
    // the [HEAPWALK] forensics below for the rest of the session.
    memStormSentinel();

    // [HEAPWALK]/[HEAP-AUDIT] process-heap ground-truth probe (render thread; env-gated,
    // default OFF — auto-enabled when the memstorm sentinel trips). Self-throttled to
    // ~10s via an internal steady_clock timer.
    heapAuditTick();

    // Throttled VRAM query (~every 0.5s instead of every frame, avoids 10-50ms DXGI cost)
    // LIVENESS (FIX12 Amendment 2, Envy condition 1): nothing in processQueue returns before this block, and
    // processQueue runs every main-loop frame (OpenGirl.hs, tpTexSkipRef is never set above 0) and every TP
    // loading-loop iteration. The pre-session menu (PreSession.hs drawMenuFrameWith) does not call it: the engine's
    // 120-frame fallback covers that state.
    if (m_diagCallbacks.getVramBudget &&
        (frameNumber - m_vramQueryFrame) >= VRAM_QUERY_INTERVAL_FRAMES) {
        const VramRefreshStats rs0 = Renderer_GetVramRefreshStats();
        float used = 0.0f, budget = 0.0f;
        const bool gotReading = m_diagCallbacks.getVramBudget(used, budget);
        if (gotReading) {
            m_cachedVramUsedMB = used;
            m_cachedVramBudgetMB = budget;
        }
        m_vramQueryFrame = frameNumber;
        refreshGovYardstick(frameNumber);   // [GOV-YARDSTICK] the atlas heap, same throttle, same engine reading
        // [VRAM-GOV] the pool commit (and, item 3b, the atlas allocation) this reading corresponds to. Everything
        // minted after this instant is invisible to the lagged sensor until the next reading, so the admission gate
        // adds (now - this) to `used`. Item 3a: moved only with a reading refreshed in this call.
        govDriftQuery(frameNumber, rs0, gotReading);
    }

    // Fallback: if no VRAM budget callback is registered, use internal texture
    // Fallback: if no VRAM budget callback is registered, query actual
    // ImagePool allocation instead of the old 1.5x estimate (which badly
    // underestimated fragmentation).  ImagePool blocks are 64MB each and
    // were never freed before this fix, so actual VRAM could be 3-5x the
    // live texture bytes.
    if (m_cachedVramBudgetMB <= 0.0f) {
        if (m_resourceManager) {
            m_cachedVramUsedMB = m_resourceManager->getImagePoolUsedMB();
        } else {
            m_cachedVramUsedMB = (m_liveTextureSizeBytes / (1024.0f * 1024.0f)) * 1.5f;
        }
        // [VRAM-GOV] this "reading" IS the live pool commit: no drift to add.
        m_govTexCommitAtReading = m_resourceManager ? m_cachedVramUsedMB : 0.0f;
        m_govAtlasAtReadingMB = Renderer_AtlasAllocatedMB();   // [GOV-DRIFT] 3b: the atlas is not in this reading at all
        // FALLBACK BUDGET — corrected 2026-08-04. Was 6144.0f, commented "6 GB texture
        // budget (~75% of 8GB RTX 3070)". That hardware assumption is wrong for this
        // box and the number is wrong in the dangerous direction: this is an RTX 2060
        // with SIX GB, whose measured device-local budget is ~5400MB, so 6144 is ~113%
        // of the real budget — the evict@80% / skip@90% gates keyed on it could not
        // bite until the driver was already past OOM. A fallback that over-states the
        // budget silently DISABLES the governor it exists to feed.
        // 4096 is a conservative floor: below the real budget of any card this viewer
        // targets, so the gates stay live wherever this path engages.
        // THIS IS A FALLBACK AND SHOULD NORMALLY BE DEAD. The real budget comes from
        // engineDefaultGetVramBudget (renderer_api.cpp) reading
        // VkPhysicalDeviceMemoryBudgetPropertiesEXT; this constant engages only when
        // that declines — no VK_EXT_memory_budget, or at startup before the first
        // allocation makes devUsed nonzero. Thresholds and gate structure unchanged.
        //
        // VRAM AUTO-SCALE (2026-08-12): no longer a bare 4096. vramscale::get() derives
        // it as two thirds of the device-local heap SIZE, floored at 4096 so this can
        // only ever move UP from the audited value — a fallback that UNDER-states the
        // budget is merely conservative, while one that OVER-states it silently disables
        // the governor it exists to feed (which is exactly the 6144-on-a-6GB-card defect
        // corrected here on 2026-08-04). 6144*2/3 = 4096 exactly, so on the card this was
        // tuned against the number is unchanged. See engine/vram_scale.h.
        // [TEXFB-HEAP] 2026-10-29: the 4096 floor itself over-stated on cards under ~5.95 GB of heap (~100 %
        // of a 4 GB card), so it no longer lifts the value above 688 per mille of the heap (vram_scale.cpp).
        m_cachedVramBudgetMB = static_cast<float>(vramscale::get().texFallbackMB);
    }

    // HISTORY OF THIS SITE (the gate that stood here until 2026-09-13 -- "evict LRU
    // textures when VRAM > 80% budget, confirmed by the synchronous live-byte counter").
    // The refuted experiments below are still binding on whatever stands here; the
    // replacement is the [VRAM-GOV] block at the end of this comment.
    // R2c (2026-06-09 decay-loop fix): the driver-heap read is a HIGH-WATER MARK --
    // once the heap saturates it stays pinned (~86-88%) even after demotes shrink the
    // live set, so this gate alone evicts FOREVER (observed: liveTex ground 4GB->2GB
    // over a settled session while re-uploads struggled -> evict-everything/upload-
    // nothing death spiral, the late-session gray decay). Require the SYNCHRONOUS
    // live-byte counter to ALSO show real texture pressure: if live textures are
    // small, evicting them frees nothing physical (free-list regions, not driver
    // memory) and just destroys the resident set. OPENGIRL_TEX_EVICT_FAST_GATE=0
    // restores the legacy lagged-only gate (A/B).
    //
    // ⛔ RE-ARM HYSTERESIS WAS BUILT HERE AND IS REFUTED. DO NOT RE-PROPOSE IT
    // WITHOUT READING THIS. (2026-08-03, evictfix branch, n=2 interleaved pairs on
    // the club bench, one exe + one DLL on an env flip.)
    //
    // The premise was sound and the measurement killed it. The fast gate's trigger
    // and release are the SAME 0.80 threshold, which is an oscillator by
    // construction, and the eviction bursts do cluster exactly as that predicts
    // (34 passes in 11,559 frames arriving in four episodes whose within-episode
    // gaps are 4-75 frames against between-episode gaps of 346/2471/7679). Adding
    // the missing second threshold -- disarm after a pass that freed something,
    // re-arm on bytes<0.70 / 120 frames / 0.88 severe -- made EVERY metric worse,
    // both pairs, monotonically:
    //
    //            thrash%   recorded  evictBursts   med     deaths@840  refitDecodes
    //   c1/f1   88.1/92.1  1216/2751    19/45   21.23/23.06  1199/3018     54/921
    //   c2/f2   91.2/95.5  2021/4032    40/65   22.23/24.55  1679/3172    353/1683
    //
    // WHY, and this is the transferable part: EVICTION IS THE CHEAP RELEASE VALVE.
    // Suppressing it keeps live bytes high, sustained high vramP drives the
    // adaptive discard-level machinery into DEMOTING resident textures, and every
    // demote is a disk re-read plus a full re-decode plus an upload on the re-fit
    // path -- strictly more expensive than the eviction it avoided. Re-fit decodes
    // went 17x and 4.8x. Total decode volume rose 3000->5500 and 4500->7000. The
    // pressure did not go away; it got routed into the expensive path.
    //
    // AND THE TRIGGER CADENCE WAS NEVER THE DISEASE. The gauge below reports
    // agedPasses 2-5 against wedgePasses 17-63 across all four legs: 89-97% of
    // eviction passes fall through the WEDGE GUARD, i.e. MIN_AGE_FRAMES leaves zero
    // aged candidates and eviction is selecting from actively-used textures every
    // time. That is why the thrash rate sits at ~90% and does not care when the
    // trigger fires. The next attack belongs in VICTIM SELECTION, not in timing.
    //
    // ==================== [VRAM-GOV] THE HARD CEILING (2026-09-13) ====================
    // WHY THE OLD GATE COULD NOT HOLD THE LINE (owner report, RTX 3070 8GB @ 3840x2160,
    // Muddys Music Cafe, 20k objects / 57 avatars in frustum): BOTH conditions it tested
    // were fractions of the WHOLE DEVICE budget applied to a TEXTURE-ONLY quantity, which
    // is a category error on any box where textures are a minority tenant. His ledger:
    //     [POOL-SPLIT] usedMB=6732 budgetMB=6756 vramP=100% texTrueMB=1629
    //                  nonTexMB=5103 = imgSlack 163 + atlasCmt 2762 + residual 2178
    // The texture set's own ceiling at that venue is ~1.7GB = 25% of budget, so the
    // 0.80-of-budget confirm (= 5.4GB of textures) was UNREACHABLE BY CONSTRUCTION: the
    // evict pass never ran once, while the driver sat at 101% of budget and paged device
    // memory over PCIe at 1.5 fps until he relogged. The old AIM was unreachable too --
    // evictLRU(0.75) asks for used - 0.75*budget = 1665MB from a 1629MB resident set,
    // i.e. "evict everything and still miss", exactly the "evict more and the device is
    // lost" shape the [POOL-SLACK] note above records for the two earlier eviction shapes.
    //
    // The governor replaces both with numbers recomputed from LIVE readings on every
    // call, with non-texture device memory subtracted FIRST (the residual included --
    // and it grows mid-session, 1480 -> 2178MB in his log, which is why a snapshot
    // allowance cannot work). Derivation: VramGovernor in texture_manager.h.
    //
    // The arm/release pair is 93/90 -- two DIFFERENT thresholds, so this is genuine
    // hysteresis and NOT the single-threshold oscillator refuted on 2026-08-03 in the
    // block above. And the aim is gov.shedMB, which is bounded by what the texture side
    // can actually give, so the pass cannot spiral into evicting the resident set to zero.
    const VramGovernor gov = computeVramGovernor();
    const uint64_t readingFrame = m_diagCallbacks.getVramBudget
        ? m_vramQueryFrame
        : (frameNumber / VRAM_QUERY_INTERVAL_FRAMES) * VRAM_QUERY_INTERVAL_FRAMES;
    const bool newReading = readingFrame != m_govLastReadingSeen;   // [GOV-YARDSTICK] witness cadence
    if (readingFrame != m_govLastReadingSeen) {   // one admission-demand snapshot per reading
        m_govLastReadingSeen = readingFrame;
        m_govAdmitRejLastReading = m_govAdmitRejSinceReading;
        m_govAdmitRejSinceReading = 0;
        // [GOV-YARDSTICK] the atlas growths refused since the previous reading (a witness, not demand: FIX12
        // Amendment 3 deleted item 2). Per pool; each counter is monotonic on its own, so neither delta can underflow.
        const uint64_t refIdx = m_resourceManager ? m_resourceManager->atlasGrowRefusedCum(true) : 0;
        const uint64_t refVtx = m_resourceManager ? m_resourceManager->atlasGrowRefusedCum(false) : 0;
        m_govAtlasRefIdxLast = refIdx - m_govAtlasRefIdxSeen; m_govAtlasRefIdxSeen = refIdx;
        m_govAtlasRefVtxLast = refVtx - m_govAtlasRefVtxSeen; m_govAtlasRefVtxSeen = refVtx;
        m_govAtlasRefLastReading = m_govAtlasRefIdxLast + m_govAtlasRefVtxLast;
        m_govAtlasRefCumSeen = refIdx + refVtx;
        // [AVDEMAND] F2 (Muddy's fix; engine/tex_band_policy.h). A refusal alone is still not demand (the note above):
        // avDemand needs the refusal AND >= 1 avatar the last census found waiting on atlasPause / atlasFull. The latch
        // is NOT m_vramShedding, so an avDemand-only episode leaves Renderer_AtlasShedRequest false (the mesh atlas must
        // not hand chunks back to textures) and admission unchanged. Opt-out OPENGIRL_TEX_AVDEMAND=0 = today's governor.
        static const bool s_avDemandOn = [] { const char* e = og_getenv("OPENGIRL_TEX_AVDEMAND"); return !(e && e[0] == '0'); }();
        if (s_avDemandOn) {
            uint64_t censusF = 0; uint32_t heldAv = 0;
            avatarWaitAtlasHeld(censusF, heldAv);
            m_avdHeldAv = heldAv;
            m_avdNow = texband::avDemandNow(heldAv, m_govAtlasRefLastReading);
            texband::Latch l{m_avdArmed, m_avdFalseRun};
            bool armE = false, relE = false;
            texband::latchStep(l, m_avdNow, armE, relE);
            m_avdArmed = l.armed; m_avdFalseRun = l.falseRun;
            if (armE) {
                m_avdBand = texband::kB0; m_avdBandReadings = 0; ++m_avdEpisodes;
                std::printf("[AVDEMAND] arm f=%llu episode=%u heldAv=%u refused=%llu refusedCum=%llu censusF=%llu\n",
                            (unsigned long long)frameNumber, m_avdEpisodes, heldAv, (unsigned long long)m_govAtlasRefLastReading,
                            (unsigned long long)m_govAtlasRefCumSeen, (unsigned long long)censusF);
            }
            if (relE) std::printf("[AVDEMAND] release f=%llu why=no_demand_x%u band=%s heldAv=%u\n", (unsigned long long)frameNumber,
                                  texband::kReleaseReadings, texband::bandName(m_avdBand), heldAv);
            avDemandSetActive(m_avdArmed);
        }
    }
    // ROUND 4 (2026-09-13). The 93/90 pair was inverted against the admission gate:
    // admission stops minting blocks at TARGET (90), so texture growth can never reach
    // the 93 arm -- the governor sat in (target, shedTrip] rejecting every new block
    // (admitRej +23k per sample on BoxName run_hang5e) and shedding nothing, which is
    // the "world stuck at low tier" the owner saw. Now:
    //   ARM     used > target (over the line is the bug, shed at once), or
    //           admission rejected uploads on the previous reading AND used > lowWater
    //           (demand: something wants in and only shedding can make the room);
    //   RELEASE used <= lowWater (target - ~3 blocks), so the episode leaves room.
    // Still two different thresholds (the 2026-08-03 single-threshold oscillator is
    // not re-armed); the band is what admission refills between episodes, and the
    // refill is by construction nearest-first in-frustum work while the shed is
    // off-frustum-first, so the churn is the LRU turnover the venue demands.
    // A refused atlas growth is NOT demand (FIX12 Amendment 3 deleted item 2: 1 arm in 5 legs, and it bought no room).
    // Residual band, named: a refusal at used in (growLimit, target] with no admission demand arms nothing; the
    // forced [GOV-YARDSTICK] line below is its witness.
    const bool demand = m_govAdmitRejLastReading > 0;
    const bool wasShedding = m_vramShedding;
    if (gov.valid) {
        if (!m_vramShedding) {
            if (gov.usedMB > gov.targetMB || gov.usedMB > gov.shedTripMB) {
                m_vramShedding = true; m_govShedPasses = 0; m_govArmedByDemand = false;
            } else if (demand && gov.usedMB > gov.lowWaterMB) {
                m_vramShedding = true; m_govShedPasses = 0; m_govArmedByDemand = true;
            }
        } else if (gov.usedMB <= gov.lowWaterMB || gov.texCommitMB <= vramTexFloorMB()) {
            // Under the low-water mark: episode over. Or the texture side is at its
            // FLOOR (the one sanctioned exception: a non-texture blowout) and can give
            // nothing more -- a latch with nothing to act on is not an episode; the
            // demand arm re-opens one the moment room is asked for again.
            m_vramShedding = false;
            m_govArmedByDemand = false;
        }
    } else {
        m_vramShedding = false;   // budget unknown -> no governor, no latched shed
    }
    // [GOV-YARDSTICK] every reading that carried an atlas refusal while the governor is NOT shedding (the residual
    // band's witness) and the reading that armed; while shedding with refusals, every 600 frames; otherwise every
    // 3,600. A shedding governor does not re-print the same refusal run each reading.
    if (newReading && m_govYardSeen) {
        const bool refused = m_govAtlasRefLastReading > 0;
        const bool force = refused && (!m_vramShedding || !wasShedding);
        logGovYardstick(frameNumber, gov, demand, force, refused ? 600 : 3600);
    }
    logGovFidelity(frameNumber);                                                         // [GOV-FIDELITY] A2
    // ONE PASS PER DRIVER READING, and NOTHING ELSE bounds the episode (2026-09-13).
    // The 8-passes-per-episode cap that stood here is what the owner's 3070 log shows:
    //     [VRAM-GOV] ... shedMB=447 evicted=0 ... shedding=1 pass=8/8 evictedTotal=512
    // identical on every tick. The first eight passes evicted 8x64 scattered LRU
    // textures, credited in the CLAIMED ledger (width*height*4 -- 4x the true BC7
    // bytes, so each pass stopped early), none of which emptied a 64 MB pool block,
    // so `used` did not move; the cap then switched the governor OFF for the rest of
    // the session while the driver paged. `evicted=0` was not a pass finding nothing
    // -- no pass was running. The bound that actually prevents an evict-everything
    // spiral is the allowance FLOOR (shedMB is recomputed from live numbers and is
    // zero once texCommit is at the floor) plus the per-stage op caps inside shedPass;
    // the pass re-arms on every fresh reading while `used` is still over the line.
    // A pass that finds nothing to shed (cand histogram all skips) costs one walk of
    // the resident set per 30 frames -- cheap, and it is the witness that matters.
    bool passRan = false;
    // ROUND 3 QUIESCE: no shed pass in the first 600 frames of a session or for 600
    // frames after a clearAll (login arrival / teleport). The arm/release latch
    // above still tracks the numbers; only the ACTION waits.
    const bool govQuiesced = frameNumber < m_govQuiesceUntilFrame;
    if (m_vramShedding && !govQuiesced && readingFrame != m_govLastPassReadingFrame) {
        rtPhaseSet("gov:shedPass");
        m_govLastPassReadingFrame = readingFrame;
        // OPENGIRL_TEX_EVICT_FAST_GATE keeps its historical meaning: ON (default) =
        // aim at the live texture allowance; =0 = aim at the lagged device reading
        // alone, for A/B only.
        static const bool s_evictFastGate = []() {
            const char* v = og_getenv("OPENGIRL_TEX_EVICT_FAST_GATE");
            return v == nullptr || std::strcmp(v, "0") != 0;
        }();
        float needMB;
        if (s_evictFastGate) {
            // ROUND 4: aim at the LOW-WATER mark (not the target: a demand-armed
            // episode starts under target, where shedMB is 0 by construction),
            // bounded by what the texture side can give above its floor.
            needMB = gov.usedMB - gov.lowWaterMB;
            const float givable = gov.texCommitMB - vramTexFloorMB();
            if (needMB > givable) needMB = givable;
            if (needMB < gov.shedMB) needMB = gov.shedMB;
        } else {
            needMB = gov.usedMB - gov.targetMB;
        }
        if (needMB > 0.0f) {
            m_govShedFrame = frameNumber;
            m_govShedPasses++;
            m_govPassesTotal++;
            // Stage 4 (the protected set) is reachable ONLY while the device is
            // genuinely over budget -- i.e. the driver is paging -- never for the
            // 93% arm. Below budget the atlas shrink and stages 1-3 are the levers.
            const bool allowProtected = gov.usedMB > gov.budgetMB;
            const float poolPreMB = m_resourceManager ? m_resourceManager->getImagePoolUsedMB() : 0.0f;   // [no-mint oracle]
            {   /* [MINTBUDGET] this pass's mint allowance: whole 64 MB blocks that keep used + 64 MB guard under the BUDGET */
                const float roomMB = gov.budgetMB - gov.usedMB - 64.0f;
                s_govMintAllowance = (govMintBudgetOn() && roomMB >= 64.0f) ? std::min(4, (int)(roomMB / 64.0f)) : 0;
            }
            m_govLastStats = shedPass(frameNumber, needMB, allowProtected);
            s_govMintAllowance = 0;
            if (m_resourceManager) {
                const float poolPostMB = m_resourceManager->getImagePoolUsedMB();
                if (poolPostMB > poolPreMB) { ++m_govShedGrewN; m_govShedGrewMB += poolPostMB - poolPreMB; }
            }
            m_govEvictions  += m_govLastStats.evictOff + m_govLastStats.evictProt;
            m_govDowngrades += m_govLastStats.downOff + m_govLastStats.downIn;
            m_govVisDownTotal += m_govLastStats.visDown; m_govVisEvictTotal += m_govLastStats.visEvict;   // [GOV-FIDELITY]
            passRan = true;
        }
    }
    // [GOV-REFUSE] (lane M 2026-10-10, Envy GO (A); prereg lanes/lane-M_VRAMGOV_REFUSE_SHED_PREREG_2026-10-10.md). The quiesce
    // above holds EVERY pass for 600 frames, so an upload refused during load waited for f600 (BoxName eep G1: 23 / 32 refused at
    // headroom 13, LD stretched ~20 s, then the f600 pass overshot to used 4911 > target 4860). A refusal is now an event: while
    // quiesced, ONE off-frustum-only pass per driver reading (stages 1 / 2 / 2b on off-frustum residents only; nothing visible
    // or protected is moved, tiered or evicted; no stage 3 / 4; no mint allowance, so the shed never grows the pool). Same
    // demand condition as the ROUND-4 arm (used > lowWater): under it a refusal is one frame's batch of new blocks, not
    // pressure. Outside the quiesce the normal demand arm acts. PIN_RENDER (render thread, the existing shedPass site, before
    // the pendingUploads lock: no new lock). Opt-out OPENGIRL_VRAM_REFUSE_SHED=0.
    static const bool s_refuseShedOn = []() {
        const char* v = og_getenv("OPENGIRL_VRAM_REFUSE_SHED");
        return v == nullptr || std::strcmp(v, "0") != 0;
    }();
    bool refusePass = false;
    if (m_govRefuseEvt && (!s_refuseShedOn || !govQuiesced || !gov.valid || gov.usedMB <= gov.lowWaterMB))
        m_govRefuseEvt = false;
    if (m_govRefuseEvt && !passRan && readingFrame != m_govLastRefusePassReading) {
        m_govRefuseEvt = false;
        m_govLastRefusePassReading = readingFrame;
        float needMB = gov.usedMB - gov.lowWaterMB;   // the normal pass's fast-gate aim
        const float givable = gov.texCommitMB - vramTexFloorMB();
        if (needMB > givable) needMB = givable;
        if (needMB < gov.shedMB) needMB = gov.shedMB;
        if (needMB > 0.0f) {
            rtPhaseSet("gov:refusePass");
            m_govShedFrame = frameNumber;
            m_govPassesTotal++;
            m_govRefusePasses++;
            const float poolPreMB = m_resourceManager ? m_resourceManager->getImagePoolUsedMB() : 0.0f;   // [no-mint oracle]
            m_govLastStats = shedPass(frameNumber, needMB, /*allowProtected*/ false, /*offFrustumOnly*/ true);
            if (m_resourceManager) {
                const float poolPostMB = m_resourceManager->getImagePoolUsedMB();
                if (poolPostMB > poolPreMB) { ++m_govShedGrewN; m_govShedGrewMB += poolPostMB - poolPreMB; }
            }
            m_govEvictions  += m_govLastStats.evictOff + m_govLastStats.evictProt;
            m_govDowngrades += m_govLastStats.downOff + m_govLastStats.downIn;
            m_govVisDownTotal += m_govLastStats.visDown; m_govVisEvictTotal += m_govLastStats.visEvict;   // [GOV-FIDELITY]
            passRan = true;
            refusePass = true;
        }
    }
    // [AVDEMAND] F2: one B0 + band step per driver reading while the latch is armed AND this reading carries demand
    // (a band "has run N readings with avDemand still true" counts only those). Never while quiesced. PIN_RENDER.
    if (m_avdArmed && newReading && gov.valid) {
        if (m_avdNow && !govQuiesced) {
            rtPhaseSet("gov:avdemand");
            if (avDemandPass(frameNumber, gov, passRan)) passRan = true;
        } else {
            std::printf("[AVDEMAND] f=%llu band=%s n=0 freedMB=0.0 heldAv=%u refusedCum=%llu demand=%d quiesced=%d falseRun=%u\n",
                        (unsigned long long)frameNumber, texband::bandName(m_avdBand), m_avdHeldAv,
                        (unsigned long long)m_govAtlasRefCumSeen, m_avdNow ? 1 : 0, govQuiesced ? 1 : 0, m_avdFalseRun);
        }
    }
    // The atlas is the other tenant: tell its tick (engine thread) whether we are
    // shedding so it releases free chunks in step ([ATLAS-SHRINK]).
    rtPhaseSet("gov:atlasShedRequest");
    // ROUND 4: the atlas hears "over target" even when the texture latch has released
    // at its floor -- on the 4K/3070 shape the atlas commit IS the tenant to shrink.
    Renderer_AtlasShedRequest(gov.valid && !govQuiesced && (m_vramShedding || gov.usedMB > gov.targetMB), gov.shedMB);
    /* [ATLAS-P2b lane M 10-03] witness only (Envy): the request above armed by TEXTURE DEMAND, used still under target */
    Renderer_AtlasShedDemand(gov.valid && !govQuiesced && m_vramShedding && m_govArmedByDemand && !(gov.usedMB > gov.targetMB));
    /* [ATLAS-1b(b) lane M 10-03] the atlas unbind hold: assets in flight + the device over its TARGET (Envy 11:4x: yielding
     * at the budget let hF1 cross it on the reaction lag; owner rule = never exceed the budget). NEGCTL arm
     * OPENGIRL_ATLAS_HOLD_YIELD_AT_BUDGET=1 = the old budget yield. [ATLAS-HOLD] reason=over_budget now means over target. */
    static const bool s_holdYieldAtBudget = [] { const char* e = og_getenv("OPENGIRL_ATLAS_HOLD_YIELD_AT_BUDGET"); return e && e[0] == '1'; }();
    /* [STARVE lane M 10-06] the hold also yields while texture uploads STARVE (pending backlog >= 90 % of its cap). The hold
     * counted the starving textures as "assets loading", so on TestVenue at used ~30 MB under target it never ended: the atlas
     * could not shrink, admission had no room for a 64 MB block, the backlog sat at the cap and protected avatars never
     * completed (BoxName uG1r/uG2r: admitRej 28,300, [ATLAS-HOLD] start f=668 with no end). Master has no hold, so yielding here is
     * never worse than master. NEGCTL OPENGIRL_ATLAS_HOLD_STARVE=0 = the old hold (gate scaffolding, deleted after the gate). */
    static const bool s_holdStarveYield = [] { const char* e = og_getenv("OPENGIRL_ATLAS_HOLD_STARVE"); return !(e && e[0] == '0'); }();
    const bool texStarved = s_holdStarveYield &&
        m_pendingUploadBytes.load(std::memory_order_relaxed) >= (kMaxPendingUploadBytes / 10) * 9;
    {   /* [STARVE] witness: one line per rising edge */
        static bool s_wasStarved = false; static uint64_t s_starveEdges = 0;
        if (texStarved && !s_wasStarved)
            std::printf("[ATLAS-HOLD-STARVE] f=%llu edge=%llu pendingMB=%.0f used=%.0f target=%.0f\n", (unsigned long long)frameNumber,
                        (unsigned long long)++s_starveEdges, (double)m_pendingUploadBytes.load(std::memory_order_relaxed) / 1048576.0,
                        gov.usedMB, gov.targetMB);
        s_wasStarved = texStarved;
    }
    Renderer_AtlasLoadState(gov.valid && ((s_holdYieldAtBudget ? gov.usedMB > gov.budgetMB : gov.usedMB > gov.targetMB) || texStarved),
                            frameNumber);
    /* [IDXKEEP lane-CLOUD 10-25] the Index pool's load keep yields on the BUDGET (used + chunk > budget), not the target */
    if (m_resourceManager) m_resourceManager->atlasGovUsedBudget(gov.valid, gov.usedMB, gov.budgetMB, gov.targetMB);
    rtPhaseSet("gov:log");
    // ONE throttled witness line, so the behaviour is checkable in opengirl_run.log:
    // printed on every pass, whenever the governor is at or over target, and
    // otherwise once per ~600 frames so a healthy session still proves its numbers.
    if (gov.valid && (passRan || ((frameNumber - m_govLogFrame) >= 60 &&
        (m_vramShedding || gov.usedMB > gov.targetMB || (frameNumber % 600) < 60)))) {
        m_govLogFrame = frameNumber;
        static const char* kStage[5] = {"none", "1:off-downgrade", "2:off-evict", "3:in-downgrade", "4:protected"};
        const ShedStats& s = m_govLastStats;
        printf("[VRAM-GOV] used=%.0f budget=%.0f target=%.0f shedMB=%.0f stage=%s pass=%d"
               " | cand=%u skipPinned=%u skipVisible=%u skipProt=%u skipNoInfo=%u skipMinRes=%u"
               " skipCooldown=%u skipFresh=%u skipOther=%u"
               " | downOff=%u/%.0fMB evictOff=%u/%.0fMB relocOff=%u downIn=%u/%.0fMB relocIn=%u evictProt=%u/%.0fMB"
               " blkTried=%u blocksEmptied=%u blkStuckVisible=%u blkStuckProt=%u blkStuckPinned=%u blkStuckUnknown=%u"
               " blkDraining=%u drainFreed=%u drainCleared=%u visStamp=%u visLookupOnly=%u visDrawnOnly=%u nearFloor=%u"
               " freedMB=%.0f slackFreedMB=%.0f"
               " | texCommit=%.0f allow=%.0f nonTex=%.0f reuse=%.0f slackMB=%.0f newBlocksNeeded=%u atlasRes=%.0f shedding=%d"
               " lowWater=%.0f armDemand=%d rejLastReading=%llu"
               " passes=%u admitFit=%llu admitNew=%llu admitRej=%llu evictedTotal=%llu downTotal=%llu evictHold=%d/%u"
               " texFloor=%d floorOff=%u/%.0fMB floorMiss=%u skipUnstamped=%u dwellHeld=%u"
               " shedGrewN=%u shedGrewMB=%.0f mintRefused=%llu downMint=%d mintBudgetAllowed=%llu"
               " refuseShed=%d refuse=%d refusePasses=%u f=%llu quiesceUntil=%llu firstRejF=%lld"
               " visSkinnedOnly=%u protected=%u protectedMB=%.0f downInS3=%u stage3Passes=%u\n",   // [GOV-SKIN-STAMP] A1: END of row
               gov.usedMB, gov.budgetMB, gov.targetMB, gov.shedMB,
               kStage[s.stageActed <= 4 ? s.stageActed : 0], passRan ? 1 : 0,
               s.cand, s.skipPinned, s.skipVisible, s.skipProtected, s.skipNoInfo, s.skipMinRes,
               s.skipCooldown, s.skipFresh, s.skipOther,
               s.downOff, s.freedOffDownMB, s.evictOff, s.freedOffEvictMB, s.relocOff,
               s.downIn, s.freedInDownMB, s.relocIn, s.evictProt, s.freedProtMB,
               s.blkTried, s.blocksEmptied, s.blkStuckVisible, s.blkStuckProt, s.blkStuckPinned, s.blkStuckUnknown,
               s.blkDraining, s.drainFreed, s.drainCleared, s.visStamp, s.visLookupOnly, s.visDrawnOnly, s.skipNearFloor,
               s.freedMB, s.freedSlackMB,
               gov.texCommitMB, gov.allowanceMB, gov.nonTexMB, gov.reusableMB, gov.reusableMB, m_govNewBlocksNeeded,
               Renderer_AtlasResidentMB(), m_vramShedding ? 1 : 0,
               gov.lowWaterMB, m_govArmedByDemand ? 1 : 0, (unsigned long long)m_govAdmitRejLastReading,
               m_govShedPasses, (unsigned long long)m_govAdmitFit, (unsigned long long)m_govAdmitNew,
               (unsigned long long)m_govAdmitRejected,
               (unsigned long long)m_govEvictions, (unsigned long long)m_govDowngrades,
               evictHoldEnabled() ? 1 : 0, m_evictHoldNotes,
               texFloorEnabled() ? 1 : 0, s.floorOff, s.freedFloorMB, s.floorMiss, s.skipUnstamped, s.dwellHeld,
               m_govShedGrewN, m_govShedGrewMB,
               (unsigned long long)(m_resourceManager ? m_resourceManager->getImagePoolMintRefused() : 0ull),
               govDownMintNegctl() ? 1 : 0, (unsigned long long)s_govMintAllowedN,
               s_refuseShedOn ? 1 : 0, refusePass ? 1 : 0, m_govRefusePasses, (unsigned long long)frameNumber,
               (unsigned long long)m_govQuiesceUntilFrame,
               m_govFirstRejFrame == UINT64_MAX ? -1ll : (long long)m_govFirstRejFrame,
               s.visSkinnedOnly, s.protectedN, s.protectedMB, s.downInS3, m_govStage3Passes);
        if (blurWitnessOn()) {   // [BLURFIX] leg-only witness, same cadence as the governor line
            uint32_t visNow = 0; uint64_t oldest = 0;
            for (const auto& kv : m_blurVisDroppedSince)
                if (frameNumber - kv.second.second <= 300) { visNow++; oldest = std::max<uint64_t>(oldest, frameNumber - kv.second.first); }
            std::vector<uint32_t> r = m_blurRestoreFrames;
            std::sort(r.begin(), r.end());
            auto q = [&](double f) -> uint32_t { return r.empty() ? 0u : r[std::min(r.size() - 1, (size_t)(f * (double)(r.size() - 1) + 0.5))]; };
            printf("[BLURFIX] fix=%d events=%llu delivered=%llu stale=%llu overflows=%u distUpd=%llu govDropped=%zu"
                   " visDroppedNow=%u oldestF=%llu restores=%zu restoreP50F=%u restoreP90F=%u restoreMaxF=%u"
                   " inDrops=%llu nearInDrops=%llu\n",
                   blurFixOn() ? 1 : 0, (unsigned long long)m_blurEventsTotal, (unsigned long long)m_blurDelivered,
                   (unsigned long long)m_blurStale, m_blurOverflows, (unsigned long long)m_blurDistUpdates,
                   m_texGovDrops.size(), visNow, (unsigned long long)oldest, r.size(), q(0.5), q(0.9), r.empty() ? 0u : r.back(),
                   (unsigned long long)m_blurInDrops, (unsigned long long)m_blurNearInDrops);
        }
        fflush(stdout);
    }

    // VRAM budget gate -- restrict uploads when VRAM > 90% budget to prevent thrashing.
    // VRAM residency: the driver heap is a HIGH-WATER MARK that does NOT drop when a demote
    // frees texture bytes (the image pool only returns a whole 64MB block to the driver when
    // it fully empties). With the image free-list ON, freed regions are REUSABLE, so when the
    // pool has reusable space (capacity - occupancy >= headroom) we let uploads proceed even
    // at a pinned driver heap -- they reuse freed space without growing the driver, and the
    // new-block path fails GRACEFULLY on a true OOM (returns -1 -> upload skipped, no crash).
    // Without reusable space (or free-list OFF) the latch engages -- but since the 2026-06-09
    // breach fix it no longer returns 0 wholesale: see latchPressure below (in-frustum trickle).
    //
    // [VRAM-GOV] 2026-09-13: the trigger is now the texture ALLOWANCE rather than a bare
    // 0.90-of-budget test on `used`. While the allowance floor is not binding the two are
    // ALGEBRAICALLY THE SAME TEST (texCommit > target - nonTex  <=>  used > target), so
    // this is not a tightening; what changes is that the allowance is what the shed above
    // and the admission here now agree on, and that the reuse escape is qualified.
    //
    // THE ESCAPE IS WHY `used` COULD REACH 101%: at Muddys the pool always had
    // imgSlack 115-187MB >= the 32MB headroom, so `reusable` was true on every tick and
    // the latch NEVER engaged, all the way past 100% of budget. Refilling freed in-pool
    // regions genuinely does not grow the driver, so the escape is kept -- but above the
    // shed line the driver is already paging and nothing may add pressure of any kind.
    bool latchPressure = false;
    if (gov.valid && gov.texCommitMB >= gov.allowanceMB) {
        bool reusable = false;
        if (textureImageFreeListEnabled() && m_resourceManager) {
            reusable = gov.reusableMB >= IMAGE_POOL_REUSE_HEADROOM_MB;
        }
        if (!reusable || gov.usedMB > gov.shedTripMB) {
            latchPressure = true;  // over the allowance, and no honest way to add bytes
        }
        // else: reusable freed space exists and we are under the shed line -> allow
        // uploads to reuse it (no driver growth)
    }

    // R1 (2026-06-09 101%-breach fix): FAST admission ceiling. m_liveTextureSizeBytes
    // updates SYNCHRONOUSLY on every upload/destroy/demote, while m_cachedVramUsedMB
    // above lags ~0.5s behind the driver (and the driver query itself is frame-cached
    // upstream). The breach admitted ~5.6GB in ~120 frames while the lagged sensor
    // still read 60% -- the fast counter saw 138% in real time. While the fast counter
    // is over the ceiling, bulk admission pauses; demotes/evicts (which decrement the
    // counter the same frame) reopen it. Same accounting units as the Haskell
    // set-point loop (0.82) and its pressure bands (0.86/0.90), so 0.88 sits between
    // the set-point and the severe band. OPENGIRL_TEX_FAST_CEILING overrides; 0 disables.
    static const float s_fastCeilFrac = []() {
        const char* v = og_getenv("OPENGIRL_TEX_FAST_CEILING");
        return v ? (float)std::atof(v) : 0.88f;
    }();
    // [GOV-YARDSTICK] R1's ceiling is a fraction of the governor's budget, so it follows the same yardstick -- only with
    // F1's true ledger (A5, review #6): the heap budget against master's RGBA claims is the "item 1 without F1" state
    // the prereg forbids (sec 2), so OPENGIRL_TEX_SENSOR_TRUTH=0 alone puts R1 back on the device-local sum.
    const float r1BudMB = sensorTruthOn() ? govBudgetMB() : m_cachedVramBudgetMB;
    if (!latchPressure && s_fastCeilFrac > 0.0f && r1BudMB > 0.0f) {
        double liveMB = (double)m_liveTextureSizeBytes / (1024.0 * 1024.0);
        if (liveMB > (double)r1BudMB * s_fastCeilFrac) {
            latchPressure = true;
        }
    }

    // R2 (2026-06-09 101%-breach fix): under EITHER latch, in-frustum uploads keep
    // flowing on a small trickle budget instead of a wholesale return-0. Breach
    // forensics: in-frustum completions died at the latch (16/369 vs 901/1059
    // out-of-frustum) and the visible crowd stayed gray even after pressure receded.
    // The nearest-first selection below orders the trickle by distance, so the few
    // slots go to the closest visible textures. OPENGIRL_TEX_PRESSURE_TRICKLE
    // overrides; 0 restores the legacy skip-all behaviour (A/B baseline).
    static const uint32_t s_pressureTrickle = []() {
        const char* v = og_getenv("OPENGIRL_TEX_PRESSURE_TRICKLE");
        return v ? (uint32_t)std::strtoul(v, nullptr, 10) : 4u;
    }();
    if (latchPressure) {
        if (s_pressureTrickle == 0) return 0;  // legacy wholesale skip
        if (maxCount > s_pressureTrickle) maxCount = s_pressureTrickle;
    }

    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    auto& pending = m_pendingUploads;
    rtPhaseSet("upload:pending-locked");
    m_bdHeldLatch.clear(); m_bdHeldAdmit.clear(); m_bdHeldFrame = frameNumber;   // [M6k-W2 lane M 10-02] witness: this call's budget holds
    // ROUND 3: while anything is pending the pool keeps its last block instead of
    // freeing it and minting another for the very next upload.
    Renderer_ImagePoolKeepLastBlock(!pending.empty());

    // Memory-runaway fix (task #20): recompute the authoritative pending host-byte sum
    // each frame (lock held) so queueUpload's lock-free cap check cannot drift from
    // dedup-overwrites or multi-site erases. O(pending), itself bounded by the cap.
    {
        size_t pendBytes = 0;
        /* TAM T2: bc7Blocks counts too. A cache hit occupies host bytes in this
         * map exactly like a decoded RGBA upload does, and the whole point of
         * this recompute is that the cap cannot drift from what is actually
         * held. Summing only `pixels` would have made every cache hit INVISIBLE
         * to the 512MB admission gate -- the same shape as the LOD-swap cap whose
         * measurement function under-counted and so never bound. */
        for (const auto& kv : pending) pendBytes += kv.second.pixels.size() + kv.second.linearPixels.size() + kv.second.bc7Blocks.size();
        m_pendingUploadBytes.store(pendBytes, std::memory_order_relaxed);
        // task #20 verify telemetry: prove the cap holds (should plateau <= 512 MB).
        static uint64_t s_backlogTick = 0;
        if (++s_backlogTick % 120 == 0) {
            printf("[TEX-BACKLOG] pendingMB=%.0f entries=%zu capMB=%zu\n",
                   (double)pendBytes / (1024.0 * 1024.0), pending.size(),
                   (size_t)(kMaxPendingUploadBytes / (1024 * 1024)));
            // [MATFLIP] verdict-stability witnesses on the same 120-frame cadence.
            // rejectedLowRes + evictKept ARE the fix's yield: each one is an oscillation
            // of getOrCreateMaterial's `blend` key that master would have taken, i.e. a
            // second live material + a renderLayer move + a fan re-emit of every owner.
            // Sustained 0 on both = this fix is inert at this venue and the residual has
            // another writer. verdicts = the anchored population (memory witness).
            {
                size_t nVerdicts;
                { std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
                  nVerdicts = m_textureSoftAlpha.size(); }
                printf("[MATFLIP] monotone=%d verdicts=%zu admitted=%llu rejectedLowRes=%llu "
                       "flips=%llu evictKept=%llu\n",
                       softAlphaMonotoneOn() ? 1 : 0, nVerdicts,
                       (unsigned long long)m_saAdmitted.load(std::memory_order_relaxed),
                       (unsigned long long)m_saRejectedLowRes.load(std::memory_order_relaxed),
                       (unsigned long long)m_saFlips.load(std::memory_order_relaxed),
                       (unsigned long long)m_saEvictKept.load(std::memory_order_relaxed));
                size_t nProof, nDown;
                { std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
                  nProof = m_opaqueProof.size(); nDown = m_all255Down.size(); }
                // [OPAQUEPROOF] downLiars = a downscaled "all 255" later contradicted by a
                // larger level: the back-flip a resolution-relative rule would have needed.
                printf("[OPAQUEPROOF-TEX] proven=%zu down255=%zu downLiars=%llu\n", nProof, nDown,
                       (unsigned long long)m_opDownLiars.load(std::memory_order_relaxed));
            }
            fflush(stdout);
        }
    }

    // [TELPHASE R5b] site 83, P=120 (was residue 0).
    if (latchPressure && telphase::due(120, 83, frameNumber)) {
        // budMB stays the device-local sum (comparable with master's logs); r1BudMB is the budget R1 latched on (A5, review #10).
        printf("[TEX-LATCH] mode=inFrustumOnly trickle=%u liveMB=%.0f lagUsedMB=%.0f budMB=%.0f pending=%zu r1BudMB=%.0f\n",
               s_pressureTrickle,
               (double)m_liveTextureSizeBytes / (1024.0 * 1024.0),
               (double)m_cachedVramUsedMB, (double)m_cachedVramBudgetMB,
               pending.size(), (double)r1BudMB);
        fflush(stdout);
    }

    // Build distance-sorted index for nearest-first selection (Slot 3, session-33).
    // partial_sort top-K of typically ~hundreds-pending: O(n log k) per frame.
    // Under latchPressure only in-frustum entries are admissible (R2) -- the few
    // trickle slots must go to the visible set, never the background.
    std::vector<std::pair<float, TexUUID>> sortedKeys;
    sortedKeys.reserve(pending.size());
    uint32_t rescuedPending = 0;
    const bool uploadRedrive = texUploadRedriveOn();
    for (auto& kv : pending) {
        // PIN_RENDER, pendingUploads lock already held. Once a pending upload is
        // observed in view, keep that admission until it completes or is replaced.
        // Fast camera exits must not repeatedly revoke its chance to finish. This
        // changes neither the pressure latch nor maxCount (four under pressure).
        if (uploadRedrive && !kv.second.inFrustum && !kv.second.restampedVisible
                && m_uploadVisible.count(kv.first)) {
            kv.second.restampedVisible = true;
            ++m_uploadRedriveRestamped;
        }
        const bool rescued = uploadRedrive && kv.second.restampedVisible;
        if (rescued && !kv.second.inFrustum) ++rescuedPending;
        if (latchPressure && !kv.second.inFrustum && !rescued) { m_bdHeldLatch.push_back(kv.first); continue; }   // [M6k-W2] a budget hold
        sortedKeys.emplace_back(kv.second.distSq, kv.first);
    }

    // [TELPHASE R5b] site 84, P=120 (was residue 0).
    if (telphase::due(120, 84, frameNumber)) {
        printf("[TEX-UPLOAD-REDRIVE] f=%llu on=%d pressure=%d stamped=%zu pending=%zu "
               "eligible=%zu rescuedPending=%u restamped=%llu completed=%llu budget=%u\n",
               (unsigned long long)frameNumber, uploadRedrive ? 1 : 0,
               latchPressure ? 1 : 0, m_uploadVisible.size(), pending.size(),
               sortedKeys.size(), rescuedPending,
               (unsigned long long)m_uploadRedriveRestamped,
               (unsigned long long)m_uploadRedriveCompleted, maxCount);
        fflush(stdout);
    }

    uint32_t uploadCount = static_cast<uint32_t>(
        sortedKeys.size() < maxCount ? sortedKeys.size() : maxCount);

    // ROUND 4: never leave a stale phase. An idle scene returned here every frame and the
    // RT-WATCHDOG then named "upload:pending-locked" for stalls that were nowhere near the
    // texture manager (the owner's exit hang, BoxName's 55 s disk-read stall).
    if (uploadCount == 0) { rtPhaseSet("processQueue:exit-idle"); return 0; }

    // Collect entries to process (map has no positional access)
    std::vector<TexUUID> processedKeys;
    processedKeys.reserve(uploadCount);

    std::vector<TextureExBatchItem> batchItems(uploadCount);
    std::vector<const void*> linearPointers(uploadCount,nullptr);
    std::vector<uint8_t> companions(uploadCount,1);
    std::vector<const uint8_t*> roleUUIDs(uploadCount,nullptr);
    // Keep references to pixel data alive during batch upload
    std::vector<const PendingTextureUpload*> uploadPtrs;
    uploadPtrs.reserve(uploadCount);
    std::partial_sort(
        sortedKeys.begin(),
        sortedKeys.begin() + uploadCount,
        sortedKeys.end(),
        [](const std::pair<float, TexUUID>& a,
           const std::pair<float, TexUUID>& b) {
            return a.first < b.first;
        });

    // ==================== [VRAM-GOV] THE HARD ADMISSION GATE (2026-09-13) ============
    // Owner rule: `used` must never exceed the budget -- crossing it is a bug, not a
    // state to recover from. So BEFORE any image is created, every upload is priced
    // and admitted only while the projected device use stays under target:
    //     usedEst  = lagged driver reading + (pool commit now - pool commit at reading)
    //                (the pool is the only thing this thread grows between readings)
    //     headroom = target - usedEst, never below (floor - texCommit) -- the allowance
    //                floor is the ONE sanctioned exception, so a non-texture blowout
    //                still leaves a small resident set instead of an invisible world --
    //                plus the pool's reusable slack (a refill of freed in-block space
    //                does not grow the driver).
    // Priced conservatively in the pool's own units: BC7 = 1 byte/texel x 4/3 for the
    // mip chain (a cache hit is priced at its exact block length); RGBA x4. Rejected
    // items stay pending in nearest-first order and retry next frame, after the shed
    // above has made room. Counted (admitRej) on the [VRAM-GOV] line.
    // ROUND 2 (owner's 3070, Blue Moon Bay: admitRej=25809 with reuse=590 MB): an
    // upload that lands in EXISTING pool space does not raise the driver figure, so
    // it is admitted regardless of used-vs-target. The engine simulates first-fit
    // against the pool's free state (Renderer_ImagePoolPlanFit); only uploads that
    // would mint a NEW 64 MB block meet the ceiling, priced at the block they mint.
    std::vector<TexUUID> admitted;
    admitted.reserve(uploadCount);
    {
        std::vector<uint64_t> sizes(uploadCount, 0);
        std::vector<uint8_t>  fits(uploadCount, 0);
        for (uint32_t idx = 0; idx < uploadCount; ++idx) {
            const PendingTextureUpload& up = pending.find(sortedKeys[idx].second)->second;
            double bytes;
            if (!up.bc7Blocks.empty())               bytes = (double)up.bc7Blocks.size();
            else if (up.width >= 4 && up.height >= 4) bytes = (double)up.width * up.height * (4.0 / 3.0);
            else                                      bytes = (double)up.width * up.height * 4.0 * (4.0 / 3.0);
            sizes[idx] = static_cast<uint64_t>(bytes * 1.1) + 65536u;   // vkGetImageMemoryRequirements padding
        }
        rtPhaseSet("admit:planfit");
        if (gov.valid) Renderer_ImagePoolPlanFit(sizes.data(), uploadCount, fits.data());
        rtPhaseSet("admit:gate");
        float headroomMB = 3.4e38f;   // new-block budget; no budget known -> no gate
        if (gov.valid) {
            const float commitNow = m_resourceManager ? m_resourceManager->getImagePoolUsedMB() : gov.texCommitMB;
            const float drift = commitNow - m_govTexCommitAtReading;
            const float usedEst = gov.usedMB + (drift > 0.0f ? drift : 0.0f) + govAtlasDriftMB();   // [GOV-DRIFT] 3b
            headroomMB = gov.targetMB - usedEst;
            const float floorRoom = vramTexFloorMB() - commitNow;   // the one sanctioned exception
            if (floorRoom > headroomMB) headroomMB = floorRoom;
            if (headroomMB < 0.0f) headroomMB = 0.0f;
        }
        constexpr float BLOCK_MB = 64.0f;
        float plannedNewMB = 0.0f;
        uint32_t admitFit = 0, admitNew = 0, rejected = 0, newBlocksNeeded = 0;
        for (uint32_t idx = 0; idx < uploadCount; ++idx) {
            const TexUUID& key = sortedKeys[idx].second;
            if (!gov.valid || fits[idx]) { admitted.push_back(key); ++admitFit; continue; }
            ++newBlocksNeeded;
            const float blockMB = std::max(BLOCK_MB, (float)sizes[idx] / (1024.0f * 1024.0f));
            if (plannedNewMB + blockMB <= headroomMB) { plannedNewMB += blockMB; admitted.push_back(key); ++admitNew; }
            else { ++rejected; m_bdHeldAdmit.push_back(key); }   // [M6k-W2] a budget hold
        }
        m_govAdmitRejected += rejected;
        m_govAdmitRejSinceReading += rejected;   // ROUND 4: demand witness for the arm
        if (rejected) {                          // [GOV-REFUSE] the event (acted on by the next call's governor tick)
            m_govRefuseEvt = true;
            if (m_govFirstRejFrame == UINT64_MAX) m_govFirstRejFrame = frameNumber;
        }
        m_govAdmitFit += admitFit;
        m_govAdmitNew += admitNew;
        m_govNewBlocksNeeded = newBlocksNeeded;
        // [TELPHASE R5b] site 85, P=120 (was residue 0).
        if (rejected && telphase::due(120, 85, frameNumber)) {
            printf("[VRAM-GOV] admit: fit=%u newBlock=%u rejected=%u newBlocksNeeded=%u headroomMB=%.0f slackMB=%.0f used=%.0f target=%.0f\n",
                   admitFit, admitNew, rejected, newBlocksNeeded, headroomMB, gov.reusableMB, gov.usedMB, gov.targetMB);
            fflush(stdout);
        }
    }
    uploadCount = static_cast<uint32_t>(admitted.size());
    if (uploadCount == 0) { rtPhaseSet("processQueue:exit-rejected"); return 0; }   // ROUND 4: admission refused everything
    batchItems.resize(uploadCount);

    for (uint32_t idx = 0; idx < uploadCount; ++idx) {
        auto it = pending.find(admitted[idx]);
        // safe: key derived from pending under mutex — find always succeeds
        const PendingTextureUpload& up = it->second;
        batchItems[idx].width      = up.width;
        batchItems[idx].height     = up.height;
        batchItems[idx].components = up.components;
        batchItems[idx].pixels     = up.pixels.data();
        batchItems[idx].flipY      = false;  // LLImageRaw bottom-up matches Vulkan UV convention
        linearPointers[idx] = up.linearPixels.empty() ? nullptr : up.linearPixels.data();
        companions[idx] = TextureRolePlan::roleBatchCode(up.roleDemandEligible ? uploadRoleMask(it->first.data) : uint8_t(3), up.isBake);
        ++m_roleUploadsMat1[companions[idx]];
        batchItems[idx].allSizes = !up.isBake && wantsAllSizes(it->first.data);
        roleUUIDs[idx]=up.id.data;
        batchItems[idx].preConverted = up.preConverted;  // off-thread texconv: skip re-convert
        /* TAM T2: `up` is owned by the pending map and outlives this batch (the
         * keys are erased only after the upload is recorded), so pointing at its
         * block storage is the same lifetime guarantee `pixels` already relies
         * on. bakeUuid non-null is what tells the recording pass to tee. */
        if (!up.bc7Blocks.empty()) {
            batchItems[idx].bc7Blocks     = up.bc7Blocks.data();
            batchItems[idx].bc7BlockBytes = static_cast<uint32_t>(up.bc7Blocks.size());
            batchItems[idx].bc7MipLevels  = up.bc7MipLevels;
        }
        if (up.isBake) {
            batchItems[idx].bakeUuid         = it->first.data;
            batchItems[idx].bakeDiscardLevel = up.discardLevel;
        }
        processedKeys.push_back(it->first);
        uploadPtrs.push_back(&up);
    }

    // ONE batched GPU submission for all textures in this frame
    std::vector<TextureHandle> handles(uploadCount);
    rtPhaseSet("upload:createBatch");
    Renderer_CreateTextureDemandBatch(batchItems.data(), uploadCount, handles.data(),linearPointers.data(),companions.data(),roleUUIDs.data());
    rtPhaseSet("upload:accounting");

    // Session-37 axis-2: bump per-frame completed counters split by the
    // inFrustum flag captured at queue time. Counts only successful uploads
    // (handle != INVALID_TEXTURE); failed uploads count as neither completed
    // nor still-queued (they fall out of m_pendingUploads on the post-loop
    // erase below).
    for (uint32_t i = 0; i < uploadCount; i++) {
        if (handles[i] != INVALID_TEXTURE) {
            if (uploadRedrive && uploadPtrs[i]->restampedVisible
                    && !uploadPtrs[i]->inFrustum) {
                ++m_uploadRedriveCompleted;
                // Keep enqueue-time telemetry intact, but wake the draw cache for
                // a newly resident texture admitted by the subsequent visibility.
                m_drawGateVisibleUploads.fetch_add(1, std::memory_order_relaxed);
            }
            if (uploadPtrs[i]->inFrustum) {
                m_completedInFrustumThisFrame.fetch_add(1, std::memory_order_relaxed);
                m_drawGateVisibleUploads.fetch_add(1, std::memory_order_relaxed);
            } else {
                m_completedOutOfFrustumThisFrame.fetch_add(1, std::memory_order_relaxed);
            }
        }
    }

    // Update texture map with results
    for (uint32_t i = 0; i < uploadCount; i++) {
        if (handles[i] != INVALID_TEXTURE) {
            auto texIt = m_textureMap.find(processedKeys[i]);
            const bool hadOldHandle = texIt != m_textureMap.end();
            const TextureHandle oldHandle = hadOldHandle ? texIt->second : INVALID_TEXTURE;
            if (texIt != m_textureMap.end()) {
                // REPLACEMENT: eagerly re-point every material referencing the
                // OLD handle to the NEW one + rewrite both FIF descriptor sets
                // (cross-texture flash fix), BEFORE the old handle enters the
                // deferred-destroy queue. New handle's VkImageView already
                // exists (createTextureBatch Phase 4 creates views immediately;
                // the copy barrier in recordPendingTextureCopies orders content
                // before any fragment read — same guarantee new materials get).
                if (texEagerRebindOn() && texIt->second != handles[i]) {
                    s_rebindMaterialsTouched +=
                        Renderer_RebindMaterialsForTexture(texIt->second, handles[i]);
                    s_rebindReplacements++;
                }
                // Defer destruction of old texture
                PendingTextureDestroy ptd;
                ptd.handle = texIt->second;
                ptd.destroyAfterFrame = frameNumber + DEFERRED_DESTROY_DELAY_FRAMES;
                m_pendingDestroys.push_back(ptd);
                markRetiring(ptd.handle, &texIt->first, frameNumber, 2);   // [UAF-FIX] REPLACE: rebound above
                // [WHITEDIAG] tombstone coherence: the resident REPLACE was
                // rebound above, so any stale tombstone for this UUID is
                // obsolete — drop it so a LATER fresh insert can't queue a
                // rebind from a long-dead handle.
                if (!m_destroyedTombstones.empty())
                    m_destroyedTombstones.erase(processedKeys[i]);
            } else {
                // [WHITEDIAG] TOMBSTONE HEAL-ON-REUPLOAD (white-avatar-bodies
                // fix): this UUID was destroyed/evicted (m_textureMap erased
                // first), so the REPLACE-path rebind above could not fire and
                // live materials still hold the DEAD old handle. Queue the SAME
                // deferred rebind the REPLACE path uses (drained fence-safely
                // via drainQueuedMaterialOperations -> rebindMaterialsForTexture)
                // to re-point them at the fresh handle. Unconditional (NOT
                // gated on texEagerRebindOn — that opt-out A/Bs the cross-
                // texture-flash fix; leaving a material on a dead handle is
                // never a valid baseline).
                auto tombIt = m_destroyedTombstones.find(processedKeys[i]);
                if (tombIt != m_destroyedTombstones.end()) {
                    if (tombIt->second != handles[i]) {
                        Renderer_RebindMaterialsForTexture(tombIt->second, handles[i]);
                        s_tombstoneHeals++;
                    }
                    m_destroyedTombstones.erase(tombIt);
                }
            }
            m_textureMap[processedKeys[i]] = handles[i];
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(auto r=jr::record(JR_TEXTURE);r.data[0]=5;r.data[1]=handles[i];memcpy(&r.data[3],processedKeys[i].data,16);r.valid|=JR_V_UUID;jr::emit(r));
#endif


            // C1 review-fix (MAJOR 2): an upload that lands clears any stale
            // permanent-drop record (a force-FULL refetch can succeed where the
            // truncated/pressured prior attempts failed). Now-resolved → the render
            // filter excludes it via the resolved set, not the drop set.
            {
                std::lock_guard<std::mutex> lk(m_permanentDropMutex);
                if (!m_permanentlyDropped.empty())
                    m_permanentlyDropped.erase(processedKeys[i]);
            }

            // C4-regression fix (2026-06-20): an upload that lands clears the terminal
            // FAILED record too, mirroring the perm-drop erase above. The pre-C1 self-heal
            // was CEUploaded overwriting CEFailed in the one tcEntries map; C4 moved failure
            // truth here (m_failedTextures) and dropped the per-success erase, so a transient
            // cold-load 403 permanently stranded the texture (snapshotFailed only grew until
            // TP, and the draw-gate's failed->resolved union force-released the avatar WHITE).
            // Fires only on a real upload so it cannot mask a still-failing texture. Own
            // mutex (distinct from m_textureMap's), separate scoped block after the perm-drop
            // block (no lock nesting) -> AV-safe vs the off-thread decode workers.
            {
                std::lock_guard<std::mutex> lk(m_failedMutex);
                if (!m_failedTextures.empty())
                    m_failedTextures.erase(processedKeys[i]);
            }

            // Track uploaded resolution to skip future lower-res re-uploads
            bool govRaised = false;   // [GOV-RAISE-DWELL] this landing grew the texture (no prior size = grew)
            {
                std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
                uint32_t& resPx = m_textureResolution[processedKeys[i]];
                const uint32_t newPx = uploadPtrs[i]->width * uploadPtrs[i]->height;
                govRaised = resPx < newPx;
                resPx = newPx;
                auto role=m_textureRoles.find(processedKeys[i]);
                if(role!=m_textureRoles.end()){role->second.resident=TextureRolePlan::residentRolesFor(companions[i]);role->second.discard=uploadPtrs[i]->discardLevel;}
                // FOLIAGE-ALPHA: publish the queueUpload-computed soft-alpha verdict
                // (last admitted refinement wins; higher res = more accurate histogram).
                // On a verdict CHANGE vs an earlier level, queue the UUID for the
                // draw-builder's verdict-flip refeed (emitted faces keep their pool
                // until re-emitted — without this they stay blend-stuck as ghosts).
                // [JOURNALFIX] FIRST-SET-TO-TRUE was invisible here. The original guard
                // required a PRIOR entry, but both eviction paths ERASED the entry
                // (destroyByUUID / evictLRU), so an evict→re-upload of a soft-alpha
                // texture landed on the absent-entry branch and published NOTHING —
                // while the effective verdict went false→true, flipping `blend` (and
                // therefore the material handle AND dc.renderLayer) for every retained
                // face that names it. Absent is now treated as false, and under
                // [MATFLIP] the eviction erase is gone entirely.
                // [MATFLIP] the verdict + profile are admitted through the monotone gate
                // (see admitSoftAlphaVerdict); `changed` means the caller must publish.
                // [NRDRIFT-FIELD material-class close] a flip changes this texture's
                // getOrCreateMaterial `blend` key => a different resolved material handle
                // for its faces with NO journal event on the owning objects. Route the
                // UUID into the non-rigged ready-UUID carrier so the retained set
                // re-resolves via the DELTA path instead of drifting until the RESYNC.
                if (admitSoftAlphaVerdict(
                        processedKeys[i], (bool)uploadPtrs[i]->softAlpha,
                        (uploadPtrs[i]->hasAlphaChan ? 0x10000u : 0u)
                            | ((uint32_t)uploadPtrs[i]->alphaZeroPct << 8)
                            | (uint32_t)uploadPtrs[i]->alphaExtremesPct,
                        uploadPtrs[i]->width * uploadPtrs[i]->height,
                        uploadPtrs[i]->alphaMax, uploadPtrs[i]->alphaMaxExact,
                        // [NOTMINE-3B] provenance of the packed profile above. amcMeasured is
                        // FALSE on the TAM T2 cache-hit path (defaults, not data); alphaMaxExact
                        // doubles as the profile's exactness because it IS (discardLevel <= 0),
                        // the same property that decides whether the alpha plane was low-passed.
                        uploadPtrs[i]->amcMeasured, uploadPtrs[i]->alphaMaxExact)) {
                    publishSoftAlphaFlip(processedKeys[i]);
                }
                // [OPAQUEPROOF] same measurement, same lock; see admitOpaqueProof.
                admitOpaqueProof(processedKeys[i], uploadPtrs[i]->hasAlphaChan,
                                 uploadPtrs[i]->alphaMin, uploadPtrs[i]->alphaMaxExact,
                                 uploadPtrs[i]->amcMeasured);
            }

            // src⑩d PIN_RENDER: no TextureManager lock is held here. The texture map,
            // resolution, and alpha authority are committed before the event is visible.
            engine_sk_material_asset_event(
                SKMA_TEXTURE_LOCAL, processedKeys[i].data,
                hadOldHandle && oldHandle != handles[i]
                    ? SKMR_TEXTURE_REPLACE_LOCAL : SKMR_TEXTURE_RESIDENT_LOCAL);
            engine_nr_push_ready_uuid(processedKeys[i].data);

            // Track VRAM byte size for eviction budgeting ([SENSOR-TRUTH] F1: the pool's true bytes)
            const uint32_t texBytes = ledgerBytesFor(handles[i], uploadPtrs[i]->width, uploadPtrs[i]->height);
            flapNote(processedKeys[i], uploadPtrs[i]->width * uploadPtrs[i]->height,
                     hadOldHandle ? FLAP_SRC_UPLOAD : FLAP_SRC_FRESH, frameNumber);   // [TEX-FLAP]
            auto sizeIt = m_textureSizeBytes.find(processedKeys[i]);
            if (sizeIt != m_textureSizeBytes.end()) {
                m_liveTextureSizeBytes -= sizeIt->second;  // subtract old size
                sizeIt->second = texBytes;
            } else {
                m_textureSizeBytes[processedKeys[i]] = texBytes;
            }
            m_liveTextureSizeBytes += texBytes;
            // P0.2 PRE-INSERTION: this is the upload site that establishes the
            // invariant "every resident m_textureMap UUID has an m_textureLastUsed
            // entry". try_emplace inserts a fresh AtomicFrame(frameNumber) on first
            // upload; on re-upload it stores into the existing atomic (no rehash).
            // The hot path (lookupTexture) then only ever find()s — never inserts.
            {
                auto [luIt, inserted] = m_textureLastUsed.try_emplace(processedKeys[i], frameNumber);
                if (!inserted) luIt->second.store(frameNumber);
            }
            // [VRAM-GOV] bake class + landing frame for the staged shed.
            if (uploadPtrs[i]->isBake) m_bakeUUIDs.insert(processedKeys[i]);
            else                       m_bakeUUIDs.erase(processedKeys[i]);
            m_textureUploadFrame[processedKeys[i]] = frameNumber;
            if (govRaised) m_textureRaiseFrame[processedKeys[i]] = frameNumber;   // [GOV-RAISE-DWELL] last raise
            m_textureDistSq[processedKeys[i]].dsq = uploadPtrs[i]->distSq;   // ROUND 4: the tier its distance needs
            blurNoteLanding(processedKeys[i], handles[i],
                            (uint32_t)std::max<int32_t>(0, uploadPtrs[i]->discardLevel), frameNumber);   // [BLURFIX]

            // Diagnostic callbacks: thumbnail + full-res
            if (m_diagCallbacks.onThumbnailData) {
                m_diagCallbacks.onThumbnailData(processedKeys[i].data,
                                                 uploadPtrs[i]->pixels.data(),
                                                 uploadPtrs[i]->width,
                                                 uploadPtrs[i]->height,
                                                 uploadPtrs[i]->components);
            }
            if (m_diagCallbacks.isWatched && m_diagCallbacks.onFullResData) {
                if (m_diagCallbacks.isWatched(processedKeys[i].data)) {
                    m_diagCallbacks.onFullResData(processedKeys[i].data,
                                                   uploadPtrs[i]->pixels.data(),
                                                   uploadPtrs[i]->width,
                                                   uploadPtrs[i]->height,
                                                   uploadPtrs[i]->components);
                }
            }
        }
    }

    // Fix A (2026-06-03 — blank-texture root cause): do NOT erase uploads the
    // batch DROPPED (handles[i] == INVALID_TEXTURE — the staging-cap / VRAM /
    // pool-failure paths in Renderer_CreateTextureExBatch). A dropped item was
    // never inserted into m_textureMap (gate above), yet the Haskell side marks
    // the entry CEUploaded on queue-success and never re-requests it — so erasing
    // here strands the texture FOREVER (rendererLookupTexture stays INVALID →
    // geometry binds the untextured fallback every frame, never recovers, camera
    // spin doesn't help). Instead keep dropped items in `pending` so they retry
    // next frame; the nearest-first re-selection means transient drops self-heal
    // as the backlog drains. Bounded by a per-key attempt cap so a genuinely-bad
    // texture can't loop forever. Diagnostic counters confirm the mechanism live.
    auto& s_uploadAttempts = m_uploadAttempts;   // [TPFIX A2] a member now: the TP reset clears it
    static uint64_t s_totalDropped = 0, s_permanentDrops = 0;
    static const bool s_retryDrops = []() {
        const char* v = og_getenv("OPENGIRL_TEX_UPLOAD_RETRY");
        return v == nullptr || std::strcmp(v, "0") != 0;  // default ON; "0" disables
    }();
    // [TPFIX A2] bounded drop set (see m_dropExpiry). Opt-out OPENGIRL_TEX_DROP_BOUND=0 = the old permanent drop.
    static const bool s_dropBound = []() {
        const char* v = og_getenv("OPENGIRL_TEX_DROP_BOUND");
        return v == nullptr || std::strcmp(v, "0") != 0;
    }();
    constexpr uint32_t MAX_UPLOAD_ATTEMPTS = 16;
    // Wall time, not frames (Envy review 09-30: 600 frames is ~170 s at 3.5 fps): an in-use bake is re-requested
    // at most this often, so "another avatar's bake faces absent > 30 s" can be zero at any frame rate.
    constexpr uint64_t BAKE_DROP_COOLDOWN_MS = 10000;
    const uint64_t nowMs = static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count());
    if (s_dropBound && !m_dropExpiry.empty()) {   // expire bake drops -> the render publish-filter re-requests them
        std::lock_guard<std::mutex> lk(m_permanentDropMutex);
        for (auto it = m_dropExpiry.begin(); it != m_dropExpiry.end(); ) {
            if (nowMs >= it->second) { m_permanentlyDropped.erase(it->first); ++m_dropExpired; it = m_dropExpiry.erase(it); }
            else ++it;
        }
    }
    // [TPFIX A2] the batch create can fail ONE item on its own only for a malformed payload (no pixels and no
    // blocks, a zero extent, a block payload whose size disagrees with its mip chain); every other INVALID is the
    // batch's (resource_manager createTextureBatch: staging-defer break, staging slot busy, BC7 buffer full,
    // texture pool exhausted, VRAM role allocation, staging buffer create). Only the former is the texture's fault.
    auto malformed = [](const PendingTextureUpload* u) {
        if (u->width == 0 || u->height == 0) return true;
        if (!u->bc7Blocks.empty())
            return u->bc7MipLevels == 0 || u->bc7MipLevels > 6u   /* ResourceManager::MAX_BC7_MIPS (private) */
                || u->bc7Blocks.size() != tam::blockBytesForMipChain(u->width, u->height, u->bc7MipLevels);
        return u->pixels.empty();
    };
    uint32_t droppedThisFrame = 0, keptThisFrame = 0;
    for (uint32_t i = 0; i < uploadCount; ++i) {
        if (handles[i] != INVALID_TEXTURE) {
            pending.erase(processedKeys[i]);
            s_uploadAttempts.erase(processedKeys[i]);
        } else {
            ++droppedThisFrame;
            if (s_retryDrops) {
                uint32_t& att = s_uploadAttempts[processedKeys[i]];
                // R2a (2026-06-09 101%-breach fix): capacity failures under an
                // engaged latch do NOT accrue attempts. The breach burned all 16
                // attempts against a full pool and then PERMANENTLY dropped the
                // visible set's uploads (the Haskell side marks CEUploaded at
                // queue time and never re-requests -- the exact stranding Fix A
                // exists to prevent). Pressure is the system's fault, not the
                // texture's; a genuinely-bad texture still burns its attempts
                // once pressure clears.
                // [TPFIX A2] (Envy review 09-30) a batch-level failure no longer accrues an attempt for ANY texture,
                // bake or not: on the owner's run the give-ups were capacity failures, not bad textures.
                const bool selfFault = !s_dropBound || malformed(uploadPtrs[i]);
                if (!selfFault) ++m_dropBatchLevel;
                if (!latchPressure && selfFault) ++att;
                // [TPFIX A2] a PINNED texture (HUD, the self bakes) is never given up on: its failures are the
                // batch's (staging slot busy / pool full / BC7 buffer full), and giving up left his own Bakes-on-Mesh
                // faces absent until a relaunch. Reset and keep it pending.
                if (s_dropBound && att >= MAX_UPLOAD_ATTEMPTS && m_pinnedUUIDs.count(processedKeys[i])) {
                    att = 0; ++m_dropPinnedRetries; ++keptThisFrame;
                } else if (att >= MAX_UPLOAD_ATTEMPTS) {
                    pending.erase(processedKeys[i]);      // give up — likely malformed
                    s_uploadAttempts.erase(processedKeys[i]);
                    // C1 review-fix (MAJOR 2): record the give-up so the render
                    // publish-filter STOPS re-publishing this uuid (else it re-fetch+
                    // re-decode churns forever — never resolved, never in-flight,
                    // never CEFailed). Restores the pre-C1 quiet-permanent-strand.
                    markPermanentlyDropped(processedKeys[i].data);
                    ++s_permanentDrops;
                    // [TPFIX A2] a BAKE's give-up is time-boxed, not permanent: still in use => re-requested after
                    // the cooldown (bounded churn: one retry burst per BAKE_DROP_COOLDOWN_MS per bake).
                    if (s_dropBound && uploadPtrs[i]->isBake) {
                        std::lock_guard<std::mutex> lk(m_permanentDropMutex);
                        m_dropExpiry[processedKeys[i]] = nowMs + BAKE_DROP_COOLDOWN_MS;
                        ++m_dropBakeCooldowns;
                    }
                } else {
                    ++keptThisFrame;                      // keep pending → retry next frame
                }
            } else {
                pending.erase(processedKeys[i]);          // legacy: drop = lost (A/B baseline)
            }
        }
    }
    if (droppedThisFrame > 0) {
        s_totalDropped += droppedThisFrame;
        printf("[TEX-DROP] dropped=%u kept=%u thisFrame totalDropped=%llu permanentDrops=%llu pending=%zu retry=%d"
               " bound=%d pinnedRetries=%llu bakeCooldowns=%llu expired=%llu batchLevel=%llu\n",
               droppedThisFrame, keptThisFrame,
               (unsigned long long)s_totalDropped, (unsigned long long)s_permanentDrops,
               pending.size(), s_retryDrops ? 1 : 0, s_dropBound ? 1 : 0,
               (unsigned long long)m_dropPinnedRetries, (unsigned long long)m_dropBakeCooldowns,
               (unsigned long long)m_dropExpired, (unsigned long long)m_dropBatchLevel);
        fflush(stdout);
    }

    rtPhaseSet("processQueue:exit");   // ROUND 4: a stall reported with this phase is OUTSIDE the texture manager
    return uploadCount;
}

uint32_t TextureManager::drainAllPendingDestroysImmediate() {
    if (m_pendingDestroys.empty()) return 0;
    uint32_t count = 0;
    bool first = true;
    for (auto& entry : m_pendingDestroys) {
        if (entry.handle == INVALID_TEXTURE) continue;
        // First destroy: gpuIdle=false → one vkDeviceWaitIdle inside ResourceManager.
        // Rest: gpuIdle=true → GPU is idle, skip per-call wait.
        Renderer_DestroyTexture(entry.handle, !first);
        first = false;
        count++;
    }
    m_pendingDestroys.clear();
    return count;
}

uint32_t TextureManager::processDeferredDestroys(uint64_t frameNumber, uint32_t maxPerFrame) {
    // P0.2: release store of the global frame counter for subsequent queries (e.g.
    // stampVisibleTextures). The destroy gate below uses the caller-supplied
    // frameNumber, NOT m_lastFrameNumber, so it can't see a stale read.
    m_lastFrameNumber.store(frameNumber, std::memory_order_release);

    // Rate-limit defaults — textures heavier than buffers but still fast
    static constexpr uint32_t DEFAULT_BUDGET        = 128;
    static constexpr uint32_t EMERGENCY_BUDGET       = 1024;
    static constexpr uint32_t EMERGENCY_QUEUE_THRESHOLD = 2000;

    uint32_t budget = maxPerFrame > 0 ? maxPerFrame : DEFAULT_BUDGET;

    // Emergency drain: if queue is dangerously large, increase budget
    if (m_pendingDestroys.size() > EMERGENCY_QUEUE_THRESHOLD) {
        budget = EMERGENCY_BUDGET;
    }

    uint32_t destroyCount = 0;
    for (auto& entry : m_pendingDestroys) {
        // [UAF-FIX] the caller-frame delay is a floor; the memory goes only once the GPU
        // has retired every frame that recorded a use of the texture.
        if (frameNumber < entry.destroyAfterFrame) continue;
        // [UAF-FIX r2] the floor is where master destroyed the texture: unpublish HERE (not at the request), so
        // an in-view texture is on screen exactly as long as on master; then free once the GPU has retired it.
        if (!entry.unpublished) {
            Renderer_MarkTextureRetiring(entry.handle, entry.retireVis | (static_cast<uint32_t>(entry.retireKind) << 4));
            entry.unpublished = true;
        }
        if (Renderer_TextureRetireReady(entry.handle)) {
            if (destroyCount >= budget) break;  // rate-limit reached
            Renderer_DestroyTexture(entry.handle, true /*gpuIdle -- deferred by 3 frames*/);
            entry.handle = INVALID_TEXTURE; // mark for removal
            destroyCount++;
        }
    }
    m_pendingDestroys.erase(
        std::remove_if(m_pendingDestroys.begin(), m_pendingDestroys.end(),
            [](const PendingTextureDestroy& e) { return e.handle == INVALID_TEXTURE; }),
        m_pendingDestroys.end());
    return destroyCount;
}

uint32_t TextureManager::processDowngradeQueue(uint64_t frameNumber) {
    // Increment 2 (adaptive-texture re-fit). Drains the allowDowngrade bucket with a
    // tiny, OOM-bounded batch. MUST be called AFTER processDeferredDestroys so the
    // deferred-destroy backlog (read below WITHOUT a lock — render-thread-only, same
    // as processDeferredDestroys) is at its frame minimum.
    m_lastFrameNumber.store(frameNumber, std::memory_order_release);  // P0.2: release store

    // RE-FIT batch budget (env-tunable). The tiny batch IS the OOM-safety guarantee:
    // each re-fit defers one old (big) destroy, so up to BATCH big+small pairs coexist
    // for DEFERRED_DESTROY_DELAY_FRAMES. 0 / unset → default 4; never unbounded.
    static const uint32_t REFIT_BATCH = []() {
        const char* v = og_getenv("OPENGIRL_REFIT_BATCH");
        uint32_t n = (v && *v) ? static_cast<uint32_t>(atoi(v)) : 4u;
        return n == 0 ? 4u : n;
    }();
    // Headroom gate: skip re-fit while the deferred-destroy backlog is still large
    // after the frame's drain — proceeding would grow the both-resident transient.
    static constexpr size_t REFIT_DESTROY_HEADROOM = 256;
    if (m_pendingDestroys.size() >= REFIT_DESTROY_HEADROOM) return 0;

    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    auto& pending = m_pendingDowngrades;
    if (pending.empty()) return 0;

    uint32_t uploadCount = static_cast<uint32_t>(
        pending.size() < REFIT_BATCH ? pending.size() : REFIT_BATCH);

    // Nearest-first selection (parity with processQueue). The Haskell re-fit policy
    // already throttles what it queues, so the bucket is normally tiny.
    std::vector<std::pair<float, TexUUID>> sortedKeys;
    sortedKeys.reserve(pending.size());
    for (const auto& kv : pending) {
        sortedKeys.emplace_back(kv.second.distSq, kv.first);
    }
    std::partial_sort(
        sortedKeys.begin(), sortedKeys.begin() + uploadCount, sortedKeys.end(),
        [](const std::pair<float, TexUUID>& a, const std::pair<float, TexUUID>& b) {
            return a.first < b.first;
        });

    std::vector<TexUUID> processedKeys;
    processedKeys.reserve(uploadCount);
    std::vector<TextureExBatchItem> batchItems(uploadCount);
    std::vector<const void*> linearPointers(uploadCount,nullptr);
    std::vector<uint8_t> companions(uploadCount,1);
    std::vector<const uint8_t*> roleUUIDs(uploadCount,nullptr);
    std::vector<const PendingTextureUpload*> uploadPtrs;
    uploadPtrs.reserve(uploadCount);
    for (uint32_t idx = 0; idx < uploadCount; ++idx) {
        auto it = pending.find(sortedKeys[idx].second);
        const PendingTextureUpload& up = it->second;
        batchItems[idx].width      = up.width;
        batchItems[idx].height     = up.height;
        batchItems[idx].components = up.components;
        batchItems[idx].pixels     = up.pixels.data();
        batchItems[idx].flipY      = false;
        linearPointers[idx] = up.linearPixels.empty() ? nullptr : up.linearPixels.data();
        companions[idx] = TextureRolePlan::roleBatchCode(up.roleDemandEligible ? uploadRoleMask(it->first.data) : uint8_t(3), up.isBake);
        ++m_roleUploadsMat1[companions[idx]];
        batchItems[idx].allSizes = !up.isBake && wantsAllSizes(it->first.data);
        roleUUIDs[idx]=up.id.data;
        batchItems[idx].preConverted = up.preConverted;  // off-thread texconv: skip re-convert
        if (!up.bc7Blocks.empty()) {                     // TAM T2 (see the twin above)
            batchItems[idx].bc7Blocks     = up.bc7Blocks.data();
            batchItems[idx].bc7BlockBytes = static_cast<uint32_t>(up.bc7Blocks.size());
            batchItems[idx].bc7MipLevels  = up.bc7MipLevels;
        }
        if (up.isBake) {
            batchItems[idx].bakeUuid         = it->first.data;
            batchItems[idx].bakeDiscardLevel = up.discardLevel;
        }
        processedKeys.push_back(it->first);
        uploadPtrs.push_back(&up);
    }

    std::vector<TextureHandle> handles(uploadCount);
    Renderer_CreateTextureDemandBatch(batchItems.data(), uploadCount, handles.data(),linearPointers.data(),companions.data(),roleUUIDs.data());

    // Accounting block — MUST mirror processQueue's success path (lines ~305-334)
    // so eviction/VRAM budgeting stays correct: defer-destroy old, swap textureMap,
    // update resolution + size bytes + LRU stamp.
    uint32_t refitCount = 0;
    for (uint32_t i = 0; i < uploadCount; i++) {
        if (handles[i] != INVALID_TEXTURE) {
            auto texIt = m_textureMap.find(processedKeys[i]);
            const bool hadOldHandle = texIt != m_textureMap.end();
            const TextureHandle oldHandle = hadOldHandle ? texIt->second : INVALID_TEXTURE;
            if (texIt != m_textureMap.end()) {
                // RE-FIT REPLACEMENT: same eager material rebind as processQueue
                // (cross-texture flash fix) — re-point materials to the new
                // (smaller) image BEFORE the old handle is queued for deferred
                // destroy. This is the path the live symptom rides (re-fit
                // downgrades at vramP>=~78%).
                if (texEagerRebindOn() && texIt->second != handles[i]) {
                    s_rebindMaterialsTouched +=
                        Renderer_RebindMaterialsForTexture(texIt->second, handles[i]);
                    s_rebindReplacements++;
                }
                PendingTextureDestroy ptd;
                ptd.handle = texIt->second;
                ptd.destroyAfterFrame = frameNumber + DEFERRED_DESTROY_DELAY_FRAMES;
                m_pendingDestroys.push_back(ptd);
                markRetiring(ptd.handle, &texIt->first, frameNumber, 2);   // [UAF-FIX] REPLACE: rebound above
                // [WHITEDIAG] tombstone coherence — same as processQueue: a
                // resident REPLACE was rebound above; drop any obsolete tombstone.
                if (!m_destroyedTombstones.empty())
                    m_destroyedTombstones.erase(processedKeys[i]);
            } else {
                // [WHITEDIAG] TOMBSTONE HEAL-ON-REUPLOAD — same as processQueue:
                // the UUID was evicted between queue and re-fit, so this insert
                // is the destroy-then-reupload path; heal via the same deferred
                // rebind queue (see the processQueue site for the full rationale).
                auto tombIt = m_destroyedTombstones.find(processedKeys[i]);
                if (tombIt != m_destroyedTombstones.end()) {
                    if (tombIt->second != handles[i]) {
                        Renderer_RebindMaterialsForTexture(tombIt->second, handles[i]);
                        s_tombstoneHeals++;
                    }
                    m_destroyedTombstones.erase(tombIt);
                }
            }
            m_textureMap[processedKeys[i]] = handles[i];
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(auto r=jr::record(JR_TEXTURE);r.data[0]=5;r.data[1]=handles[i];memcpy(&r.data[3],processedKeys[i].data,16);r.valid|=JR_V_UUID;jr::emit(r));
#endif


            bool govRaised = false;   // [GOV-RAISE-DWELL] this landing grew the texture (no prior size = grew)
            {
                std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
                uint32_t& resPx = m_textureResolution[processedKeys[i]];
                const uint32_t newPx = uploadPtrs[i]->width * uploadPtrs[i]->height;
                govRaised = resPx < newPx;
                resPx = newPx;
                auto role=m_textureRoles.find(processedKeys[i]);
                if(role!=m_textureRoles.end()){role->second.resident=TextureRolePlan::residentRolesFor(companions[i]);role->second.discard=uploadPtrs[i]->discardLevel;}
                // Refit-oscillation cooldown: stamp the downgrade frame so queueUpload
                // rejects an UPGRADE of this UUID for OPENGIRL_TEX_UPGRADE_COOLDOWN_FRAMES.
                m_textureDowngradeFrame[processedKeys[i]] = frameNumber;
                // FOLIAGE-ALPHA: keep the verdict in sync on downgrade re-uploads too
                // (flip-queue on change, same as the upload path).
                // ⭐ [MATFLIP] THIS IS THE PRIMARY OSCILLATOR. Before the monotone gate this
                // site overwrote a full-resolution verdict with one computed from a STRICTLY
                // SMALLER level, whose box-sum histogram term is biased toward "soft" — so a
                // re-fit downgrade could turn a hard-cutout face alpha-BLEND, mint a second
                // material for it, move it to render layer 1, and then flip it all back on the
                // next upgrade. admitSoftAlphaVerdict now DROPS the low-res verdict (and
                // counts it in rejectedLowRes, which is exactly this fix's yield).
                if (admitSoftAlphaVerdict(
                        processedKeys[i], (bool)uploadPtrs[i]->softAlpha,
                        (uploadPtrs[i]->hasAlphaChan ? 0x10000u : 0u)
                            | ((uint32_t)uploadPtrs[i]->alphaZeroPct << 8)
                            | (uint32_t)uploadPtrs[i]->alphaExtremesPct,
                        uploadPtrs[i]->width * uploadPtrs[i]->height,
                        uploadPtrs[i]->alphaMax, uploadPtrs[i]->alphaMaxExact,
                        // [NOTMINE-3B] provenance of the packed profile above. amcMeasured is
                        // FALSE on the TAM T2 cache-hit path (defaults, not data); alphaMaxExact
                        // doubles as the profile's exactness because it IS (discardLevel <= 0),
                        // the same property that decides whether the alpha plane was low-passed.
                        uploadPtrs[i]->amcMeasured, uploadPtrs[i]->alphaMaxExact)) {
                    publishSoftAlphaFlip(processedKeys[i]);
                }
                // [OPAQUEPROOF] same measurement, same lock; see admitOpaqueProof.
                admitOpaqueProof(processedKeys[i], uploadPtrs[i]->hasAlphaChan,
                                 uploadPtrs[i]->alphaMin, uploadPtrs[i]->alphaMaxExact,
                                 uploadPtrs[i]->amcMeasured);
            }

            // src⑩d PIN_RENDER: publish only after the new map/resolution/alpha state
            // is authoritative and after m_resolutionMutex has left scope.
            engine_sk_material_asset_event(
                SKMA_TEXTURE_LOCAL, processedKeys[i].data,
                hadOldHandle && oldHandle != handles[i]
                    ? SKMR_TEXTURE_REPLACE_LOCAL : SKMR_TEXTURE_RESIDENT_LOCAL);
            engine_nr_push_ready_uuid(processedKeys[i].data);

            const uint32_t texBytes = ledgerBytesFor(handles[i], uploadPtrs[i]->width, uploadPtrs[i]->height);   // [SENSOR-TRUTH] F1
            flapNote(processedKeys[i], uploadPtrs[i]->width * uploadPtrs[i]->height,
                     hadOldHandle ? FLAP_SRC_DEMOTE : FLAP_SRC_FRESH, frameNumber);   // [TEX-FLAP]
            auto sizeIt = m_textureSizeBytes.find(processedKeys[i]);
            if (sizeIt != m_textureSizeBytes.end()) {
                m_liveTextureSizeBytes -= sizeIt->second;  // subtract old (larger) size
                sizeIt->second = texBytes;
            } else {
                m_textureSizeBytes[processedKeys[i]] = texBytes;
            }
            m_liveTextureSizeBytes += texBytes;
            // P0.2: re-fit UUIDs were already in m_textureMap (the re-fit guard at the
            // top of this loop requires m_textureMap.find != end), so they were
            // pre-inserted into m_textureLastUsed at first upload (processQueue line
            // ~603). Use the same try_emplace pattern defensively: a phantom UUID (e.g.
            // a TP clearAll erase racing a queued downgrade) lands as a fresh insert
            // rather than silently misbehaving; the common path stores into the existing
            // atomic (no rehash).
            {
                auto [luIt, inserted] = m_textureLastUsed.try_emplace(processedKeys[i], frameNumber);
                if (!inserted) luIt->second.store(frameNumber);
            }
            m_textureUploadFrame[processedKeys[i]] = frameNumber;   // [VRAM-GOV] landing frame
            if (govRaised) m_textureRaiseFrame[processedKeys[i]] = frameNumber;   // [GOV-RAISE-DWELL] last raise
            m_textureDistSq[processedKeys[i]].dsq = uploadPtrs[i]->distSq; // ROUND 4
            blurNoteLanding(processedKeys[i], handles[i],
                            (uint32_t)std::max<int32_t>(0, uploadPtrs[i]->discardLevel), frameNumber);   // [BLURFIX]
            ++refitCount;
        }
    }

    // Re-fit is best-effort: erase every attempted key regardless of success. A dropped
    // re-fit leaves the texture at its current (larger) res — the next pass re-queues
    // it if pressure persists. No retry loop (unlike processQueue) — the Haskell policy
    // owns re-fit cadence + per-uuid cooldown.
    for (uint32_t i = 0; i < uploadCount; ++i) {
        pending.erase(processedKeys[i]);
    }

    if (refitCount > 0) {
        printf("[TEX-REFIT] refit=%u dropped=%u destroyQueue=%zu liveTexMB=%.1f\n",
               refitCount, uploadCount - refitCount,
               m_pendingDestroys.size(),
               m_liveTextureSizeBytes / (1024.0 * 1024.0));
        fflush(stdout);
    }
    return refitCount;
}

uint32_t TextureManager::getTextureUUIDCount() const {
    return static_cast<uint32_t>(m_textureMap.size());
}

uint32_t TextureManager::getTextureResolution(const uint8_t uuid[16]) const {
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    auto it = m_textureResolution.find(id);
    if (it != m_textureResolution.end()) return it->second;
    return 0;
}

// FOLIAGE-ALPHA: soft-alpha verdict for draw-build classification. Absent -> false
// (texture not yet uploaded; the emit sites skip unresolved-material faces anyway,
// so by the time a face actually emits, its texture is resident and the verdict is
// present — queueUpload computes it strictly before residency).
bool TextureManager::isSoftAlpha(const uint8_t uuid[16]) const {
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    auto it = m_textureSoftAlpha.find(id);
    return it != m_textureSoftAlpha.end() && it->second;
}

// [AMCENSUS] alpha-content profile (see header). Absent -> 0 = UNKNOWN, which the census
// scores into its own bucket: an absent analysis is NOT evidence of eligibility OR of
// ineligibility. Same lock + same map lifetime as isSoftAlpha.
uint32_t TextureManager::alphaProfile(const uint8_t uuid[16]) const {
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    auto it = m_textureAlphaProfile.find(id);
    if (it != m_textureAlphaProfile.end()) {
        // [NOTMINE-3D] 0x2000000 now rides a PRESENT profile and means "this one came from a
        // downscaled decode". Still READ-TIME ONLY -- never stored, exactly like the 0x1000000
        // known-bit beside it -- and deliberately OUTSIDE every field any consumer masks:
        //   nmTextureIsAllZero  tests 0x1000000, then 0x10000 and (prof >> 8) & 0xFF
        //   amcNoteMaterialMint tests 0x1000000, then 0x10000, (prof >> 8) & 0xFF, prof & 0xFF
        // so an inexact profile behaves identically to an exact one for both of them, which is
        // the intent of the 3d ruling (a downscaled zeroPct is a lower bound; see
        // admitSoftAlphaVerdict). Only the acceptance census reads the marker, to report how
        // much of the profiled mass is downscaled.
        return 0x1000000u | it->second | (m_profileInexact.count(id) ? 0x2000000u : 0u);
    }
    // Absent = UNKNOWN = the caller must DRAW. Under 3d the only way to land here is guard (a):
    // the texture has never been through a MEASURED upload (overwhelmingly TAM T2 cache hits,
    // whose RGBA texels no longer exist). Measured-but-downscaled no longer reaches this path.
    return 0u;
}

// [ALPHACULL] RUNG D2 (2026-09-15). Absent -> 0 = UNKNOWN, and UNKNOWN means the caller
// must DRAW the face. Same lock + same map lifetime as alphaProfile/isSoftAlpha.
uint32_t TextureManager::alphaMax(const uint8_t uuid[16]) const {
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    auto it = m_textureAlphaMax.find(id);
    if (it == m_textureAlphaMax.end()) return 0;
    return it->second;
}

// [OPAQUEPROOF] (lane-MAT 2026-10-19). 1 = proven; 2 = CENSUS ONLY: a downscaled level read
// all 255 (not a proof); 0 = neither. Only 1 may route anything.
uint32_t TextureManager::opaqueProof(const uint8_t uuid[16]) const {
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    if (m_opaqueProof.count(id)) return 1u;
    return m_all255Down.count(id) ? 2u : 0u;
}

// Caller holds m_resolutionMutex for WRITE (the admitSoftAlphaVerdict sites). Proof needs a
// MEASURED decode (never TAM T2 cache-hit defaults) and either no alpha plane at all (format
// fact, true at every discard level) or an exact full-resolution plane with min 255. A reduced
// level's min is a low-passed statistic and proves nothing. Insert-only: never revoked.
void TextureManager::admitOpaqueProof(const TexUUID& id, bool hasAlphaChan, uint8_t aMin,
                                      bool exact, bool measured) {
    if (!measured) return;
    if (hasAlphaChan && !(exact && aMin == 255)) {
        // CENSUS ONLY (never routes): size a resolution-relative rule and its back-flips.
        if (aMin == 255 && !exact) {
            if (m_all255Down.size() < (1u << 17)) m_all255Down.insert(id);
        } else if (aMin < 255 && m_all255Down.erase(id)) {
            m_opDownLiars.fetch_add(1, std::memory_order_relaxed);
        }
        return;
    }
    if (m_opaqueProof.size() >= (1u << 17)) return;
    m_opaqueProof.insert(id);
}

// [MATFLIP] (see the header note) admit a freshly computed verdict only from a level at
// least as large as the one that produced the current verdict. Returns true iff the stored
// verdict CHANGED VALUE, i.e. the caller must publish a flip. Caller holds
// m_resolutionMutex for WRITE.
//
// The profile rides the same gate deliberately: it is the same measurement of the same
// pixels, so admitting a profile whose verdict was rejected would leave the [AMCENSUS]
// readout describing a level the verdict does not come from.
//
// OFF (OPENGIRL_SOFTALPHA_MONOTONE=0) reproduces master exactly: unconditional overwrite,
// `changed` computed against the previous value with absent == false (the journalfix
// hardening), and no anchor written.
bool TextureManager::admitSoftAlphaVerdict(const TexUUID& id, bool verdict,
                                           uint32_t profile, uint32_t res,
                                           uint8_t aMax, bool aMaxExact,
                                           bool profileMeasured, bool profileExact) {
    // [NOTMINE-3B] (2026-09-22, step 3b) GATE THE PROFILE WRITE, NOT THE ADMIT.
    //
    // Step 3 gave the static lane a texture-content cull, and it measured as inert: 91 % of
    // the candidate faces on the owner's box had NO profile at all, and `unknown => draw`
    // means the hidden states kept rendering. Step 3b closes that gap from the producing end
    // -- it makes `unknown` rare for faces that reach a draw -- WITHOUT touching the cull,
    // the 0.01 blend threshold, or the verdict's own monotone gate below.
    //
    // Two things may NOT become a stored profile:
    //
    //  (1) UNMEASURED (profileMeasured == false). The TAM T2 cache-hit path carries struct
    //      defaults, not data. Admitting them manufactures a "no alpha, no zero texels"
    //      verdict out of nothing, and alphaProfile() stamps it with the 0x1000000 known-bit,
    //      so the safety default never fires. Strictly worse than unknown.
    //
    //  (2) MEASURED BUT INEXACT (discardLevel > 0). A reduced level's alpha plane is
    //      low-passed, so its zeroPct is a blurred statistic of the true plane -- the same
    //      class of error that alphaMax already guards with alphaMaxExact at :412-413
    //      ("only an EXACT decode may publish"). The profile had no such guard: the monotone
    //      RES anchor below only rejects a LATER downgrade, and on the very first admit for a
    //      UUID there is no anchor to compare against (the check sits inside `if (haveEntry)`),
    //      so a first-sight low-res profile was published and the static cull read it.
    //      Worse, with OPENGIRL_SOFTALPHA_MONOTONE=0 the path below overwrites the profile
    //      UNCONDITIONALLY and never writes m_softAlphaRes, so a low-res re-upload could
    //      replace an EXACT full-res profile with a blurred one.
    //
    // Gating the WRITE fixes both on BOTH paths at once, and needs no new stored field, no new
    // bit in the packed value, and no change in any consumer: an exact profile can never be
    // replaced by an inexact one, a first-inexact admit leaves the map ABSENT (unknown =>
    // draw), and the read-time 0x1000000 known-bit keeps exactly the meaning it had.
    //
    // EXCEPTION, and it is the hunk that actually moves the unknown share: a profile whose
    // hasAlphaChan bit is CLEAR is a FORMAT fact (components 1/3 have no alpha plane at all),
    // true at every discard level, so resolution cannot blur it. It is admissible even when
    // inexact. It can never license a cull either -- nmTextureIsAllZero requires hasAlphaChan
    // (draw_builder.cpp:5195-5205) and amcNoteMaterialMint routes !hasAlphaChan to
    // AMC_CONTAGION (:1912) -- so this moves opaque textures out of the unknown bucket at
    // zero cull risk, which is precisely what an acceptance census needs to distinguish.
    // ───────────────────────────────────────────────────────────────────────────────────────
    // [NOTMINE-3D] (2026-09-22, ruling on record) THE TWO GUARDS ARE SPLIT. Do not re-merge.
    //
    // 3b bundled two very different guards behind one behaviour and measured their combined
    // cost. Separated and priced on a steady-state BoxName matched pair (f=1500-1800 window):
    //
    //   (a) never admit UNMEASURED  -- cost 1.3 % of faces reaching a draw   -> STAYS ON
    //   (b) never admit INEXACT     -- cost 71.9 % of faces reaching a draw  -> TURNED OFF
    //
    // (a) is the correctness fix and is nearly free: the TAM T2 cache-hit path carries struct
    // DEFAULTS, and admitting those publishes a fabricated positive "no alpha channel, no
    // zero-alpha texels" verdict that alphaProfile() then stamps with the known-bit, so
    // `unknown => draw` can never fire on it. Strictly worse than unknown. It stays.
    //
    // (b) was removed because it is NOT needed for safety, and it cost the cull everything:
    // only 4.0 % of uploads (182 of ~4,563 on the TestVenue capture) ever reach a discardLevel <= 0
    // decode -- discard levels are distance- and VRAM-capped, so most of a scene is never
    // requested at full resolution. Withholding on inexactness therefore withheld most of the
    // scene PERMANENTLY, and the step-3 cull's yield went to exactly zero (texAllZero 745 -> 0).
    //
    // WHY AN INEXACT PROFILE IS SAFE FOR THIS CONSUMER -- the reason, so nobody "restores" (b):
    // box-filtering an alpha plane can only turn a zero texel into a non-zero one where it is
    // averaged against non-zero neighbours; it can never manufacture a zero where the full-res
    // plane had none. So a downscaled plane's `alphaZeroPct` is a LOWER BOUND on the true one,
    // and a cull thresholded at >= 98 % zero can only ever UNDER-cull. The failure direction is
    // "we drew something we could have dropped", which is the direction this whole class is
    // already biased toward (`unknown => draw`).
    //   Nuance, stated rather than glossed: the census counts a texel as zero at alpha <= 5
    // (AMC_LO), not at exactly 0, so the bound is "lower bound up to the <=5 quantisation"
    // rather than mathematically strict. It does not change the direction.
    //   This reasoning is specific to a ZERO-fraction threshold. It does NOT transfer to
    // alphaMax, which is why m_textureAlphaMax keeps its own exactness gate untouched above:
    // a downscaled max UNDER-states the true max, so culling on it over-culls. Same file,
    // opposite direction, deliberately different rules.
    //
    // The soft-alpha VERDICT's monotone/res machinery below is untouched by all of this.
    // ───────────────────────────────────────────────────────────────────────────────────────
    const bool profileFormatDerived = profileMeasured && ((profile & 0x10000u) == 0);
    const bool profileAdmissible    = profileMeasured;   // (b) off; (a) is this very condition
    // One writer for both branches below, so the two paths cannot drift apart again (the
    // monotone-OFF branch drifting from the monotone-ON one is what produced hazard (2)).
    // Caller holds m_resolutionMutex for WRITE, so the map + set edits are atomic together.
    auto writeProfile = [&]() {
        if (!notmineProfileGateOn()) {
            // Pre-3b behaviour, byte-for-byte: publish whatever the record holds. Kept only as
            // the measurement's control arm -- see notmineProfileGateOn().
            m_textureAlphaProfile[id] = profile;
            g_nm3bProfileAdmitted.fetch_add(1, std::memory_order_relaxed);
            return;
        }
        if (profileAdmissible) {
            m_textureAlphaProfile[id] = profile;
            // [NOTMINE-3D] the profile is published either way; the set now records WHICH kind
            // was published, so the census can still price the ruling. An exact admit clears
            // the mark (it supersedes a downscaled one); an inexact admit sets it. Both are
            // unconditional on the current contents, because the map entry is being replaced
            // right here and the mark must describe the entry that ends up in it.
            if (profileExact || profileFormatDerived) {
                m_profileInexact.erase(id);
                g_nm3bProfileAdmitted.fetch_add(1, std::memory_order_relaxed);
            } else {
                m_profileInexact.insert(id);
                g_nm3bAdmittedInexact.fetch_add(1, std::memory_order_relaxed);
            }
        } else {
            // Guard (a): no measurement at all (TAM T2 cache-hit defaults). Never published.
            g_nm3bWithheldUnmeasured.fetch_add(1, std::memory_order_relaxed);
        }
    };
    // [ALPHACULL] RUNG D2. Admitted on its OWN terms, before and independently of the
    // soft-alpha monotone gate below: only an EXACT (full-resolution) decode may publish,
    // and only UPWARD. Deliberately NOT subject to the verdict's early `return false`
    // paths -- a rejected low-res VERDICT says nothing about a higher max we just measured,
    // and every path here moves the published max toward "draw it", never toward a cull.
    if (aMaxExact) {
        auto amIt = m_textureAlphaMax.find(id);
        const uint32_t prev = (amIt == m_textureAlphaMax.end()) ? 0u : (amIt->second & 0xFFu);
        const bool     had  = (amIt != m_textureAlphaMax.end());
        const uint32_t next = (had && prev > (uint32_t)aMax) ? prev : (uint32_t)aMax;
        m_textureAlphaMax[id] = 0x100u | next;
    }
    auto saIt = m_textureSoftAlpha.find(id);
    const bool prevVerdict = (saIt != m_textureSoftAlpha.end()) && saIt->second;
    const bool haveEntry   = (saIt != m_textureSoftAlpha.end());

    if (!softAlphaMonotoneOn()) {
        const bool changed = journalFixOn() ? (prevVerdict != verdict)
                                            : (haveEntry && saIt->second != verdict);
        m_textureSoftAlpha[id]    = verdict;
        writeProfile();   // [NOTMINE-3B] the verdict admit is unchanged; only the profile is gated
        return changed;
    }

    if (haveEntry) {
        auto rIt = m_softAlphaRes.find(id);
        // No anchor on an existing entry can only mean the entry predates this build's
        // first admit for that UUID; treat it as res 0 so the next level always wins.
        const uint32_t anchor = (rIt == m_softAlphaRes.end()) ? 0u : rIt->second;
        if (res < anchor) {
            // A re-fit DOWNGRADE. Its histogram is box-blur biased toward "soft" (see the
            // header note), so it is not merely staler -- it is wrong more often. Drop it
            // and keep the higher-resolution verdict. This is the whole fix.
            m_saRejectedLowRes.fetch_add(1, std::memory_order_relaxed);
            return false;
        }
    }
    const bool changed = (prevVerdict != verdict);
    m_textureSoftAlpha[id]    = verdict;
    writeProfile();   // [NOTMINE-3B] the verdict admit is unchanged; only the profile is gated
    m_softAlphaRes[id]        = res;
    m_saAdmitted.fetch_add(1, std::memory_order_relaxed);
    if (changed) m_saFlips.fetch_add(1, std::memory_order_relaxed);
    return changed;
}

// [JOURNALFIX] (see header) — one verdict-change event for a texture. Both consumers:
// the flip queue the draw builder drains each frame, and the direct ready-UUID carrier
// bridge (belt-and-suspenders, mirrors the 2026-07-05 site's own pairing).
void TextureManager::publishSoftAlphaFlip(const TexUUID& id) {
    {
        std::lock_guard<std::mutex> flk(m_softAlphaFlipMutex);
        if (m_softAlphaFlips.size() < 4096) m_softAlphaFlips.push_back(id);
    }
    engine_nr_push_ready_uuid(id.data);
}

// FOLIAGE-REPEAT (see header).
void TextureManager::noteMaxRepeat(const uint8_t uuid[16], float repeat) {
    TexUUID id = toTexUUID(uuid);
    std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
    auto it = m_texMaxRepeat.find(id);
    if (it == m_texMaxRepeat.end()) m_texMaxRepeat[id] = repeat;
    else if (repeat > it->second)   it->second = repeat;
}

float TextureManager::maxRepeat(const uint8_t uuid[16]) const {
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    auto it = m_texMaxRepeat.find(id);
    return it != m_texMaxRepeat.end() ? it->second : 0.0f;
}

uint32_t TextureManager::snapshotMaxRepeats(uint8_t* out, uint32_t maxOut) const {
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    uint32_t total = (uint32_t)m_texMaxRepeat.size();
    uint32_t n = 0;
    for (const auto& kv : m_texMaxRepeat) {
        if (n >= maxOut) break;
        uint8_t* rec = out + (size_t)n * 20;
        memcpy(rec, kv.first.data, 16);
        memcpy(rec + 16, &kv.second, 4);
        n++;
    }
    return total;
}

// FOLIAGE-ALPHA verdict-flip drain (see header). Render-thread caller.
uint32_t TextureManager::drainSoftAlphaFlips(uint8_t* out, uint32_t maxCount) {
    std::lock_guard<std::mutex> lk(m_softAlphaFlipMutex);
    uint32_t n = (uint32_t)m_softAlphaFlips.size();
    if (n > maxCount) n = maxCount;
    for (uint32_t i = 0; i < n; i++)
        memcpy(out + (size_t)i * 16, m_softAlphaFlips[i].data, 16);
    m_softAlphaFlips.clear();
    return n;
}

uint32_t TextureManager::getPendingUploadCount() {
    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    return static_cast<uint32_t>(m_pendingUploads.size());
}

// C0 (cache-lineage migration): engine-authoritative resolved-state queries.
// Both read m_textureMap (UUID -> resident GPU handle), the SAME authoritative
// structure lookupTexture serves draws from. UPLOADED == "has a resident GPU
// handle" — exactly the residency the don't-show-untextured gate already tested
// via lookupTexture, but as a pure query (no LRU stamp write). Lock-safe: mirror
// lookupTexture's shared_lock-only-in-parallel-mode pattern over m_lookupMutex
// (mutable shared_mutex; readers acquire shared, mutators acquire unique).
TextureManager::TextureState TextureManager::getTextureState(const uint8_t uuid[16]) const {
    // Null UUID = no texture assigned (parity with lookupTexture).
    static const uint8_t nullUUID[16] = {};
    if (memcmp(uuid, nullUUID, 16) == 0) return TextureState::ABSENT;
    TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_lookupMutex, std::defer_lock);
    if (g_rendererParallelMode) rlk.lock();
    return (m_textureMap.find(id) != m_textureMap.end())
               ? TextureState::UPLOADED
               : TextureState::ABSENT;
}

uint32_t TextureManager::snapshotResolved(uint8_t* outBuf, uint32_t maxOut) const {
    std::shared_lock<std::shared_mutex> rlk(m_lookupMutex, std::defer_lock);
    if (g_rendererParallelMode) rlk.lock();
    std::shared_lock<std::shared_mutex> roles(m_resolutionMutex);
    uint32_t written = 0,total=0;
    for (const auto& kv : m_textureMap) {
        if (!resolvedRoleOk(kv.first)) continue;   /* [MUDDY P v3 DROP] the clause isResolved shares */
        ++total;
        if (outBuf && written < maxOut) {
            memcpy(outBuf + static_cast<size_t>(written) * 16, kv.first.data, 16);
            ++written;
        }
    }
    // Return the TOTAL resident count (== m_textureMap.size()); written is capped
    // at maxOut. Caller resizes+retries if total > maxOut (live set is bounded,
    // so the Haskell-side cap is generous and this never normally truncates).
    return total;
}

// C1 (cache-lineage migration): engine-owned worker-claim / in-flight set.
// tryClaim claims PURELY under m_claimMutex and NEVER reads m_textureMap — so the
// 8 fetch worker threads do NOT race the unlocked render-thread m_textureMap
// insert/erase (the inverse-AV the C0 reads avoid only by thread-locality). The
// render filter already drops resolved UUIDs before publishing, so a worker only
// claims genuinely-not-resolved ones; the rare redundant fetch of a just-completed
// texture is dropped by queueUpload's P10E resolution skip-guard.
bool TextureManager::tryClaim(const uint8_t uuid[16]) {
    static const uint8_t nullUUID[16] = {};
    if (memcmp(uuid, nullUUID, 16) == 0) return false;  // never claim the null UUID
    TexUUID id = toTexUUID(uuid);
    std::lock_guard<std::mutex> clk(m_claimMutex);
    return m_claimedTextures.insert(id).second;  // true iff not already claimed
}

void TextureManager::releaseClaim(const uint8_t uuid[16]) {
    std::lock_guard<std::mutex> clk(m_claimMutex);
    m_claimedTextures.erase(toTexUUID(uuid));
}

void TextureManager::clearClaims() {
    {
        std::lock_guard<std::mutex> clk(m_claimMutex);
        m_claimedTextures.clear();
    }
    // C1 review-fix (MAJOR 2): a TP is a fresh start — clear the permanent-drop set
    // so the new region re-attempts any uuid the old region gave up on (it may be
    // fine under the new region's pressure / a different asset state). Separate mutex
    // (acquired after releasing m_claimMutex — no inversion).
    {
        std::lock_guard<std::mutex> lk(m_permanentDropMutex);
        m_permanentlyDropped.clear();
        m_dropExpiry.clear();   // [TPFIX A2]
    }
    m_uploadAttempts.clear();   // [TPFIX A2] attempts no longer carry across a TP (render thread, like processQueue)
}

uint32_t TextureManager::snapshotInFlight(uint8_t* outBuf, uint32_t maxOut) const {
    // Lock order: claim → pendingUploads (consistent everywhere — no other path
    // takes both, so no inversion). m_pendingUploads + m_pendingDowngrades share
    // m_pendingUploadsMutex. Emit the union of all three sources (the Haskell side
    // Set.fromList dedups any overlap, so emitting all keys is correct).
    std::lock_guard<std::mutex> clk(m_claimMutex);
    std::lock_guard<std::mutex> pul(m_pendingUploadsMutex);
    uint32_t written = 0;
    auto emit = [&](const TexUUID& id) {
        if (outBuf && written < maxOut) {
            memcpy(outBuf + static_cast<size_t>(written) * 16, id.data, 16);
            ++written;
        }
    };
    for (const auto& id : m_claimedTextures) emit(id);
    for (const auto& kv : m_pendingUploads) emit(kv.first);
    for (const auto& kv : m_pendingDowngrades) emit(kv.first);
    return written;
}

std::vector<TextureManager::WaitUpload> TextureManager::snapshotWaitUploads() const {
    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    std::vector<WaitUpload> out;
    out.reserve(m_pendingUploads.size());
    for (const auto& kv : m_pendingUploads)
        out.push_back({kv.first, kv.second.inFrustum});
    return out;
}

// [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: the last processQueue call's budget holds (see the header).
void TextureManager::snapshotBudgetHeld(uint64_t& frame, std::vector<TexUUID>& latch, std::vector<TexUUID>& admit) const {
    std::lock_guard<std::mutex> lock(m_pendingUploadsMutex);
    frame = m_bdHeldFrame;
    latch = m_bdHeldLatch;
    admit = m_bdHeldAdmit;
}

// C1 review-fix (MAJOR 1): BULK resolution snapshot — ONE shared_lock over the
// whole m_textureResolution map, vs the per-uuid getTextureResolution() find()+lock
// the render-thread refit/gauge passes folded over the resident set. Record layout:
// uuid[16] then resolution(uint32 width*height, native byte order). Caller resizes +
// retries when total > maxOut (mirrors snapshotResolved). Pure read.
uint32_t TextureManager::snapshotResolution(uint8_t* outBuf, uint32_t maxOut) const {
    std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
    uint32_t written = 0;
    for (const auto& kv : m_textureResolution) {
        if (outBuf && written < maxOut) {
            uint8_t* rec = outBuf + static_cast<size_t>(written) * 20;
            memcpy(rec, kv.first.data, 16);
            uint32_t res = kv.second;
            memcpy(rec + 16, &res, 4);
            ++written;
        }
    }
    return static_cast<uint32_t>(m_textureResolution.size());
}

// C1 review-fix (MAJOR 2): record a uuid the upload pipeline permanently gave up on.
void TextureManager::markPermanentlyDropped(const uint8_t uuid[16]) {
    static const uint8_t nullUUID[16] = {};
    if (memcmp(uuid, nullUUID, 16) == 0) return;
    std::lock_guard<std::mutex> lk(m_permanentDropMutex);
    m_permanentlyDropped.insert(toTexUUID(uuid));
}

// C1 review-fix (MAJOR 2): bulk snapshot of the permanent-drop set (raw 16-byte
// UUIDs). The render publish-filter subtracts this just like resolved/in-flight.
uint32_t TextureManager::snapshotPermanentlyDropped(uint8_t* outBuf, uint32_t maxOut) const {
    std::lock_guard<std::mutex> lk(m_permanentDropMutex);
    uint32_t written = 0;
    for (const auto& id : m_permanentlyDropped) {
        if (outBuf && written < maxOut) {
            memcpy(outBuf + static_cast<size_t>(written) * 16, id.data, 16);
            ++written;
        }
    }
    return static_cast<uint32_t>(m_permanentlyDropped.size());
}

// C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) set. The
// Haskell worker records a download/decode terminal failure here so the render
// thread's failed-EXEMPTION reads it instead of the retired tcEntries CEFailed map.
// DISTINCT set + DISTINCT mutex from m_permanentlyDropped (the upload give-up).
void TextureManager::markFailed(const uint8_t uuid[16]) {
    static const uint8_t nullUUID[16] = {};
    if (memcmp(uuid, nullUUID, 16) == 0) return;
    std::lock_guard<std::mutex> lk(m_failedMutex);
    m_failedTextures.insert(toTexUUID(uuid));
}

uint32_t TextureManager::snapshotFailed(uint8_t* outBuf, uint32_t maxOut) const {
    std::lock_guard<std::mutex> lk(m_failedMutex);
    uint32_t written = 0;
    for (const auto& id : m_failedTextures) {
        if (outBuf && written < maxOut) {
            memcpy(outBuf + static_cast<size_t>(written) * 16, id.data, 16);
            ++written;
        }
    }
    return static_cast<uint32_t>(m_failedTextures.size());
}

void TextureManager::clearFailed() {
    std::lock_guard<std::mutex> lk(m_failedMutex);
    m_failedTextures.clear();
}

// [MUDDY P v3 DROP] per-uuid forms of snapshotResolved / snapshotFailed / snapshotPermanentlyDropped (see the header).
bool TextureManager::isResolved(const uint8_t uuid[16]) const {
    const TexUUID id = toTexUUID(uuid);
    std::shared_lock<std::shared_mutex> rlk(m_lookupMutex, std::defer_lock);
    if (g_rendererParallelMode) rlk.lock();
    std::shared_lock<std::shared_mutex> roles(m_resolutionMutex);
    return m_textureMap.find(id) != m_textureMap.end() && resolvedRoleOk(id);
}

bool TextureManager::isFailed(const uint8_t uuid[16]) const {
    std::lock_guard<std::mutex> lk(m_failedMutex);
    return m_failedTextures.count(toTexUUID(uuid)) != 0;
}

bool TextureManager::isPermanentlyDropped(const uint8_t uuid[16]) const {
    std::lock_guard<std::mutex> lk(m_permanentDropMutex);
    return m_permanentlyDropped.count(toTexUUID(uuid)) != 0;
}

void TextureManager::getLookupStats(uint32_t& hits, uint32_t& misses, uint32_t& nullIds) {
    hits = m_lookupHits.exchange(0);
    misses = m_lookupMisses.exchange(0);
    nullIds = m_lookupNullId.exchange(0);
}

void TextureManager::setDiagCallbacks(const TextureDiagCallbacks& cb) {
    m_diagCallbacks = cb;
}

// ======================================================================
// LRU Texture Eviction
//
// When VRAM exceeds the target budget, evict the least-recently-used
// textures to free memory. Textures used in the last MIN_AGE_FRAMES
// are never evicted (they're actively being rendered).
// ======================================================================

// [VRAM-GOV] the live residency split. Read-only; two scalar pool reads (the same two
// the upload latch already performed every frame before this existed, so no new cost
// and no new access class). Render thread. See VramGovernor in the header.
TextureManager::VramGovernor TextureManager::computeVramGovernor() const {
    VramGovernor g;
    // [GOV-YARDSTICK] the atlas heap when in force, else m_cachedVram* (the device-local sum / its fallbacks).
    if (govBudgetMB() <= 0.0f) return g;   // valid=false: no budget, no governor
    g.valid      = true;
    g.budgetMB   = govBudgetMB();
    g.usedMB     = govUsedMB();
    g.targetMB   = g.budgetMB * vramTargetPct();
    g.shedTripMB = g.budgetMB * vramShedPct();
    // ROUND 4: the release / demand-arm mark -- a band of ~3 pool blocks under target
    // (3% of budget, never under 192 MB), so an episode ends with room for the
    // uploads that were waiting on it instead of exactly on the admission line.
    {
        float band = g.budgetMB * 0.03f;
        if (band < 192.0f) band = 192.0f;
        g.lowWaterMB = g.targetMB - band;
    }
    if (m_resourceManager) {
        g.texCommitMB = m_resourceManager->getImagePoolUsedMB();      // block capacity
        g.texLiveMB   = m_resourceManager->getImagePoolOccupiedMB();  // block occupancy
    }
    g.reusableMB = g.texCommitMB - g.texLiveMB;
    if (g.reusableMB < 0.0f) g.reusableMB = 0.0f;
    // Everything the driver bills us for that is NOT the texture pool: atlas commit,
    // framebuffers/Hi-Z/shadow, swapchain, descriptor backing, driver overhead. The
    // lagged sensor can read stale-low against a fresh pool walk, hence the clamp.
    g.nonTexMB = g.usedMB - g.texCommitMB;
    if (g.nonTexMB < 0.0f) g.nonTexMB = 0.0f;
    g.allowanceMB = g.targetMB - g.nonTexMB;
    const float floorMB = vramTexFloorMB();
    if (g.allowanceMB < floorMB) g.allowanceMB = floorMB;   // never negative, never zero
    g.shedMB = g.texCommitMB - g.allowanceMB;
    if (g.shedMB < 0.0f) g.shedMB = 0.0f;
    return g;
}

// [SENSOR-TRUTH] F2. The device fraction the Haskell SHARPEN gate reads, in the governor's own terms: the lagged
// driver reading plus the pool commit minted since it (exactly the admission gate's usedEst in processQueue), over
// the budget; and the governor's RELEASE line (lowWater) over the budget. Sharpen holds under min(its ceiling,
// release), so a raise never enters the band where the governor arms (used > lowWater with refused admission, or
// used > target): no raise / shed fight by construction, and [TEX-FLAP] measures it. PIN_RENDER: the same
// render-thread scalars the governor reads; Haskell calls it from the eviction pass on hs-render.
bool TextureManager::getDeviceUseFrac(float& usedFrac, float& releaseFrac) const {
    if (!sensorTruthOn()) return false;
    const VramGovernor g = computeVramGovernor();
    if (!g.valid || g.budgetMB <= 0.0f) return false;
    const float drift = g.texCommitMB - m_govTexCommitAtReading;
    const float usedEst = g.usedMB + (drift > 0.0f ? drift : 0.0f) + govAtlasDriftMB();   // [GOV-DRIFT] 3b
    usedFrac    = usedEst / g.budgetMB;
    releaseFrac = g.lowWaterMB / g.budgetMB;
    return true;
}

// [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1, prereg 12E99DCD). Called with the m_cachedVram* refresh, same throttle.
// The reading is taken in BOTH arms (the A3 peaks and the B arm's NEGCTL need it); only m_govYardValid, which puts it
// in force, depends on the switch. A heap mismatch keeps the sum: the premise is false on that box (sec 6: STOP).
void TextureManager::refreshGovYardstick(uint64_t frameNumber) {
    if (m_resourceManager) {
        m_govHeapAtlas  = m_resourceManager->atlasHeapIndex(true);
        m_govHeapVertex = m_resourceManager->atlasHeapIndex(false);
        m_govHeapPool   = m_resourceManager->imagePoolHeapIndex();
    }
    const bool wasMismatch = m_govHeapMismatch;
    m_govHeapMismatch = m_govHeapAtlas != UINT32_MAX &&
        ((m_govHeapPool != UINT32_MAX && m_govHeapPool != m_govHeapAtlas) ||
         (m_govHeapVertex != UINT32_MAX && m_govHeapVertex != m_govHeapAtlas));
    VramHeapReading r;
    const bool ok = m_diagCallbacks.getVramHeapReading && m_govHeapAtlas != UINT32_MAX &&
                    m_diagCallbacks.getVramHeapReading(m_govHeapAtlas, r);
    if (ok) {
        m_govYard = r;
        m_govYardSeen = true;
        if (r.heapUsedMB > m_govPeakHeapUsedMB) {
            m_govPeakHeapUsedMB = r.heapUsedMB; m_govPeakHeapBudgetMB = r.heapBudgetMB; m_govPeakHeapFrame = frameNumber;
        }
        if (r.sumUsedMB > m_govPeakSumUsedMB) { m_govPeakSumUsedMB = r.sumUsedMB; m_govPeakSumBudgetMB = r.sumBudgetMB; }
        const int32_t room = (int32_t)r.heapBudgetMB - (int32_t)r.heapUsedMB;
        if (room < m_govMinHeapRoomMB) m_govMinHeapRoomMB = room;
        if (room < 0) ++m_govOverHeapReadings;
    }
    m_govYardValid = ok && govOneHeapOn() && !m_govHeapMismatch;
    if (m_govHeapMismatch && !wasMismatch) {
        printf("[GOV-YARDSTICK] STOP f=%llu heapAtlas=%d heapVertex=%d heapPool=%d: the atlas and the texture pool are not"
               " on one heap here; the sum yardstick is kept (prereg 12E99DCD sec 6 -> BLOCKED to Envy)\n",
               (unsigned long long)frameNumber, (int)m_govHeapAtlas,
               m_govHeapVertex == UINT32_MAX ? -1 : (int)m_govHeapVertex,
               m_govHeapPool == UINT32_MAX ? -1 : (int)m_govHeapPool);
        fflush(stdout);
    }
}

// [GOV-DRIFT] item 3b: the atlas allocation minted since the reading the base pairs with. Same thread as the base.
float TextureManager::govAtlasDriftMB() const {
    if (!govAtlasDriftOn()) return 0.0f;
    const float d = Renderer_AtlasAllocatedMB() - m_govAtlasAtReadingMB;
    return d > 0.0f ? d : 0.0f;
}

// [GOV-DRIFT] item 3a (ii) + oracle Z4, once per 30-frame query, right after the engine reading and the yardstick.
// rs0 = the engine's refresh counters BEFORE this call's getVramBudget: refreshedHere = this call refreshed the cache.
// Fresh base (default): the pool + atlas bases move only when this call refreshed the reading, so base and reading are
// one instant. No live reading (no VK_EXT_memory_budget, or no usage yet) or the opt-out = master: move every query.
// usedEstOld = the G1 formula at this instant (its base was just reset here, so pool drift 0, no atlas term);
// usedEstNew = the estimate admission uses now. untracked (new-serial lines) = heap growth the pool and atlas
// counters do not explain since the previous new-serial line.
void TextureManager::govDriftQuery(uint64_t frameNumber, const VramRefreshStats& rs0, bool gotReading) {
    const VramRefreshStats rs1 = Renderer_GetVramRefreshStats();
    const float poolNow  = m_resourceManager ? m_resourceManager->getImagePoolUsedMB() : 0.0f;
    const float atlasNow = Renderer_AtlasAllocatedMB();
    const bool refreshedHere = rs1.tmRefreshCum != rs0.tmRefreshCum;
    const bool newSerial = rs1.serial != m_govDriftPrevSerial;
    const bool fresh = govFreshBaseOn() && gotReading && rs1.liveBudget;
    if (!fresh || refreshedHere) {
        if (!newSerial) ++m_govStaleMovesCum;
        m_govTexCommitAtReading = poolNow;
        m_govAtlasAtReadingMB   = atlasNow;
    }
    const uint32_t heapUsed = m_govYardSeen ? m_govYard.heapUsedMB : 0u;
    const float usedEstOld = govUsedMB();
    const float poolDrift  = poolNow - m_govTexCommitAtReading;
    const float usedEstNew = govUsedMB() + (poolDrift > 0.0f ? poolDrift : 0.0f) + govAtlasDriftMB();
    char untracked[32] = "-";
    if (newSerial) {
        if (m_govDriftHavePrev && m_govYardSeen)
            std::snprintf(untracked, sizeof untracked, "%.1f",
                          (double)heapUsed - (double)m_govDriftPrevHeapUsed
                          - ((double)poolNow - (double)m_govDriftPrevPool)
                          - ((double)atlasNow - (double)m_govDriftPrevAtlas));
        m_govDriftPrevSerial = rs1.serial;
        m_govDriftPrevHeapUsed = heapUsed;
        m_govDriftPrevPool = poolNow;
        m_govDriftPrevAtlas = atlasNow;
        m_govDriftHavePrev = true;
    }
    char queryUs[24] = "-";
    if (refreshedHere) std::snprintf(queryUs, sizeof queryUs, "%llu", (unsigned long long)rs1.lastRefreshUs);
    printf("[GOV-DRIFT] f=%llu serial=%llu newSerial=%d refreshedHere=%d heapUsed=%u poolBase=%.1f atlasBase=%.1f"
           " poolNow=%.1f atlasNow=%.1f usedEstOld=%.1f usedEstNew=%.1f untracked=%s queryUs=%s staleMovesCum=%llu"
           " otherRefreshCum=%llu fallbackRefreshCum=%llu preOwnRefreshCum=%llu freshBase=%d atlasDrift=%d\n",
           (unsigned long long)frameNumber, (unsigned long long)rs1.serial, newSerial ? 1 : 0, refreshedHere ? 1 : 0,
           heapUsed, (double)m_govTexCommitAtReading, (double)m_govAtlasAtReadingMB, (double)poolNow, (double)atlasNow,
           (double)usedEstOld, (double)usedEstNew, untracked, queryUs, (unsigned long long)m_govStaleMovesCum,
           (unsigned long long)rs1.otherRefreshCum, (unsigned long long)rs1.fallbackRefreshCum,
           (unsigned long long)rs1.preOwnRefreshCum, fresh ? 1 : 0, govAtlasDriftOn() ? 1 : 0);
    fflush(stdout);
}

// One line per driver reading when forced, else every `cadence` frames. oldArm = master's arm rule on the device-local
// sum of THIS reading; newArm = the rule that runs, on the yardstick in force; shedding = the latch after this reading.
// atlasRefused* / refIdx / refVtx = the atlas growths refused since the previous reading (witness only, never demand).
void TextureManager::logGovYardstick(uint64_t frameNumber, const VramGovernor& gov, bool demand, bool force,
                                     uint64_t cadence) {
    if (!force && m_govYardLogFrame != 0 && frameNumber - m_govYardLogFrame < cadence) return;
    m_govYardLogFrame = frameNumber ? frameNumber : 1;
    const VramHeapReading& r = m_govYard;
    auto lowWaterOf = [](float budget, float target) { float band = budget * 0.03f; if (band < 192.0f) band = 192.0f; return target - band; };
    const float oB = (float)r.sumBudgetMB, oU = (float)r.sumUsedMB, nB = (float)r.heapBudgetMB;
    const float oT = oB * vramTargetPct(), oL = lowWaterOf(oB, oT);
    const float nT = nB * vramTargetPct(), nL = lowWaterOf(nB, nT);
    const bool oldArm = oU > oT || oU > oB * vramShedPct() || (m_govAdmitRejLastReading > 0 && oU > oL);
    const bool newArm = gov.valid && (gov.usedMB > gov.targetMB || gov.usedMB > gov.shedTripMB ||
                                      (demand && gov.usedMB > gov.lowWaterMB));
    auto idx = [](uint32_t h) { return h == UINT32_MAX ? -1 : (int)h; };
    printf("[GOV-YARDSTICK] f=%llu serial=%llu oneHeap=%d inForce=%d heapAtlas=%d heapVertex=%d heapPool=%d mismatch=%d"
           " heaps=%u devLocal=%u sumUsed=%u sumBudget=%u heapUsed=%u heapBudget=%u"
           " oldTarget=%.0f oldLowWater=%.0f newTarget=%.0f newLowWater=%.0f growLimit=%.0f"
           " admitRej=%llu oldArm=%d newArm=%d shedding=%d armDemand=%d"
           " | A3 peakHeapUsed=%u peakHeapBudget=%u peakHeapF=%llu minHeapRoom=%d overHeapReadings=%llu"
           " peakSumUsed=%u peakSumBudget=%u"
           " | atlasRefusedDelta=%llu atlasRefusedCum=%llu refIdx=%llu refVtx=%llu\n",
           (unsigned long long)frameNumber, (unsigned long long)r.serial, govOneHeapOn() ? 1 : 0, m_govYardValid ? 1 : 0,
           idx(m_govHeapAtlas), idx(m_govHeapVertex), idx(m_govHeapPool), m_govHeapMismatch ? 1 : 0,
           r.heapCount, r.deviceLocalHeaps, r.sumUsedMB, r.sumBudgetMB, r.heapUsedMB, r.heapBudgetMB,
           oT, oL, nT, nL, m_resourceManager ? m_resourceManager->atlasGrowLimitMB(nB) : -1.0f,
           (unsigned long long)m_govAdmitRejLastReading, oldArm ? 1 : 0, newArm ? 1 : 0, m_vramShedding ? 1 : 0,
           m_govArmedByDemand ? 1 : 0,
           m_govPeakHeapUsedMB, m_govPeakHeapBudgetMB, (unsigned long long)m_govPeakHeapFrame,
           m_govMinHeapRoomMB == INT32_MAX ? 0 : m_govMinHeapRoomMB, (unsigned long long)m_govOverHeapReadings,
           m_govPeakSumUsedMB, m_govPeakSumBudgetMB,
           (unsigned long long)m_govAtlasRefLastReading, (unsigned long long)m_govAtlasRefCumSeen,
           (unsigned long long)m_govAtlasRefIdxLast, (unsigned long long)m_govAtlasRefVtxLast);
    fflush(stdout);
}

// [GOV-FIDELITY] (prereg 12E99DCD amendment A2: on-frustum within DD is protected). Every 600 frames: the governor's
// cumulative downgrades / evictions of frustum-stamped textures (the stamp is the texture set of the frame's culled
// draw set, OpenGirl.hs stampVisibleTextures, so stamped = in frustum and drawn, i.e. within draw distance), and the
// mean resolution tier of the in-frustum residents: tier = the discard level the image landed at + the mips the
// governor dropped since ([BLURFIX] state, default ON; blurTrack=0 = no tier data, the bar must REFUSE). Render thread,
// render-thread-only maps, no lock (the shedPass snapshot reads the same maps the same way).
void TextureManager::logGovFidelity(uint64_t frameNumber) {
    if (m_govFidelityLogFrame != 0 && frameNumber - m_govFidelityLogFrame < 600) return;
    m_govFidelityLogFrame = frameNumber ? frameNumber : 1;
    uint32_t inF = 0, tracked = 0, hist[4] = {0, 0, 0, 0};
    uint64_t tierSum = 0;
    for (const auto& kv : m_textureFrustumFrame) {
        if (kv.second == 0 || frameNumber - kv.second > VRAM_SHED_VISIBLE_WINDOW) continue;
        if (m_textureMap.find(kv.first) == m_textureMap.end()) continue;   // resident only
        ++inF;
        auto up = m_texUploadDiscard.find(kv.first);
        if (up == m_texUploadDiscard.end()) continue;   // landed before tracking began
        auto dr = m_texGovDrops.find(kv.first);
        const uint32_t tier = (uint32_t)up->second + (dr != m_texGovDrops.end() ? (uint32_t)dr->second : 0u);
        ++tracked; tierSum += tier; ++hist[tier < 3 ? tier : 3];
    }
    printf("[GOV-FIDELITY] f=%llu visDownCum=%llu visEvictCum=%llu inFrustumResident=%u tierTracked=%u meanTier=%.3f"
           " tier0=%u tier1=%u tier2=%u tier3p=%u blurTrack=%d\n",
           (unsigned long long)frameNumber, (unsigned long long)m_govVisDownTotal, (unsigned long long)m_govVisEvictTotal,
           inF, tracked, tracked ? (double)tierSum / (double)tracked : -1.0, hist[0], hist[1], hist[2], hist[3],
           (blurFixOn() || blurWitnessOn()) ? 1 : 0);
    fflush(stdout);
}

// [SENSOR-TRUTH] F1. The ledger's bytes for one resident image. ON: the pool's own reservation (reqs.size: real
// format, real mip chain, padding); a slot with no pool size -> the analytic footprint of its format + mips; no
// alloc info at all -> w*h*4. OFF: master's max(w*h*4, reservation) at the upload sites.
uint32_t TextureManager::ledgerBytesFor(TextureHandle h, uint32_t w, uint32_t hgt) const {
    const uint64_t rgba = (uint64_t)w * hgt * 4ull;
    uint64_t ab = 0; bool bc7 = false; uint32_t aw = 0, ah = 0, am = 1;
    if (!m_resourceManager || !m_resourceManager->getTextureAllocInfo(h, ab, bc7, aw, ah, am))
        return (uint32_t)std::min<uint64_t>(UINT32_MAX, rgba);
    if (!sensorTruthOn())
        return (uint32_t)std::min<uint64_t>(UINT32_MAX, std::max<uint64_t>(rgba, ab));
    if (ab == 0) ab = analyticImageBytes(aw, ah, am, bc7);
    if (ab == 0) ab = rgba;
    return (uint32_t)std::min<uint64_t>(UINT32_MAX, ab);
}

// ======================================================================
// [TEX-FLAP] (lane-BUG 2026-10-19; condition (a) of the [SENSOR-TRUTH] GO). A per-texture cut / raise counter.
// A FLAP is a direction reversal on one texture within FLAP_WINDOW_FRAMES: raised then cut (cutAfterRaise, by the
// cutting source) or cut then raised (raiseAfterCut). The bar is 0 flaps on a still camera after settle; a leg
// takes the delta of these cumulative counters across its still window. A fresh landing sets the baseline and is
// never a raise; an eviction is a cut to 0 and the re-upload after it is a raise; a relocation (same size) is no
// event; a destroy by UUID (object gone) is not tracked, and its next landing re-baselines. Independent of the
// switch, so both arms of a leg count the same way. Always on: one hash probe per landing / cut, on paths that
// already do ~10. PIN_RENDER, no lock: every caller (processQueue / processDowngradeQueue landings, applyMipDrop,
// evictResident, clearAll) runs on the render thread, the same discipline as [BLURFIX].
// ======================================================================
void TextureManager::flapNote(const TexUUID& id, uint32_t newPx, uint8_t src, uint64_t frameNumber, uint8_t govStage) {
    auto it = m_flapState.find(id);
    if (it == m_flapState.end() || (src == FLAP_SRC_FRESH && it->second.px != 0)) {
        // baseline: a first landing, a landing after an untracked destroy, or a pinned TP survivor
        if (newPx == 0) return;
        m_flapState[id] = FlapState{frameNumber, newPx, 0, 0};
        ++m_flapLands;
        return;
    }
    FlapState& s = it->second;
    if (newPx == s.px) return;
    const int8_t dir = newPx > s.px ? 1 : -1;
    if (dir < 0 && newPx != 0) texCutNote(id, s.px, newPx, src, govStage, frameNumber);   // [TEX-CUT] (P-a)
    if (dir > 0) ++m_flapRaises; else ++m_flapCuts[src];
    if (s.dir != 0 && dir != s.dir && frameNumber - s.frame <= FLAP_WINDOW_FRAMES) {
        if (dir < 0) ++m_flapCutAfterRaise[src]; else ++m_flapRaiseAfterCut;
        if (s.revs < 255) ++s.revs;
        if (s.revs == 1) ++m_flapTex;
        else if (s.revs == 2) ++m_flapCyclers;
    }
    s.frame = frameNumber; s.px = newPx; s.dir = dir;
}

// ======================================================================
// [TEX-CUT] (lane-BUG (P-a), 2026-11-17; Envy READ d2ec9793 add (1)). ONE line per resolution CUT that leaves the
// texture resident (an eviction is not a downgrade: not printed), from every writer that reaches flapNote.
// writer=stage3: governor stage 3 (shedPass STAGE 3, in-frustum one tier down). writer=demote: a refit DEMOTE landing
// (processDowngradeQueue). writer=other: any other governor mip drop (src=gov) or a coarser normal-route re-upload
// (src=up). px = w*h before -> after (flapNote's unit). dsq = the engine's CURRENT distance^2 (m_textureDistSq: the
// last published key value, else the upload hint, which is 0.0 for a texture uploaded with no key, TextureCache.hs
// rawDistSqF findWithDefault 0.0). key=1: in the LATEST published distance map (the map DEMOTE keys on); key=0: not
// (lag = publishes since it last was; never = not since it landed); key=-1: no map published yet. vis = the Haskell
// frustum stamp inside VRAM_SHED_VISIBLE_WINDOW (the governor's own visible also ORs the engine drawn stamp).
// n(s3/dem/oth) = exact totals INCLUDING suppressed cuts; sup = cuts not printed. Cap: <= 64 lines per WRITER per
// 600-frame window, and a per-WRITER session cap of 2000 stage3 / 1000 demote / 1000 other (sum 4000 = the bug-zip
// size): one counter pair per writer, so writer=other lines cannot crowd out stage3 (run tcC1 named 1 of 71 stage-3
// cuts under the old shared counters). Not seen: a cut on a texture with no flapNote baseline (a TP-pinned survivor
// after clearAll).
// Default ON; OPENGIRL_TEX_CUT=0 = silent (totals still count). PIN_RENDER, no lock: flapNote's discipline.
// ======================================================================
static constexpr uint64_t TEX_CUT_WIN_FRAMES = 600;
static constexpr uint32_t TEX_CUT_PER_WIN    = 64;     // per writer per window
static constexpr uint64_t TEX_CUT_MAX_LINES[3] = {2000, 1000, 1000};   // per writer a session: stage3 / demote / other
void TextureManager::texCutNote(const TexUUID& id, uint32_t fromPx, uint32_t toPx, uint8_t src, uint8_t govStage,
                                uint64_t frameNumber) {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_TEX_CUT"); return !(e && e[0] == '0'); }();
    const int w = (src == FLAP_SRC_DEMOTE) ? 1 : (src == FLAP_SRC_GOV && govStage == 3) ? 0 : 2;
    ++m_texCutN[w];
    if (!on) return;
    if (frameNumber >= m_texCutWinF + TEX_CUT_WIN_FRAMES) {
        m_texCutWinF = frameNumber; m_texCutWinN[0] = m_texCutWinN[1] = m_texCutWinN[2] = 0;
    }
    if (m_texCutWinN[w] >= TEX_CUT_PER_WIN || m_texCutPrinted[w] >= TEX_CUT_MAX_LINES[w]) { ++m_texCutSup; return; }
    ++m_texCutWinN[w]; ++m_texCutPrinted[w];
    const auto ds = m_textureDistSq.find(id);
    const bool hasD = ds != m_textureDistSq.end();
    char keyS[32];
    if (m_distPubSer == 0) {
        std::snprintf(keyS, sizeof keyS, "-1 lag=-");
    } else {
        const uint32_t ks = hasD ? ds->second.keySer : 0u;
        if (ks == m_distPubSer)  std::snprintf(keyS, sizeof keyS, "1 lag=0");
        else if (ks == 0)        std::snprintf(keyS, sizeof keyS, "0 lag=never");
        else                     std::snprintf(keyS, sizeof keyS, "0 lag=%u", m_distPubSer - ks);
    }
    const auto ff = m_textureFrustumFrame.find(id);
    const int vis = (ff != m_textureFrustumFrame.end() && ff->second != 0
                     && frameNumber - ff->second <= VRAM_SHED_VISIBLE_WINDOW) ? 1 : 0;
    static const char* const WN[3] = {"stage3", "demote", "other"};
    static const char* const SN[FLAP_SRC_N] = {"fresh", "up", "dem", "gov", "ev"};
    const uint8_t* u = id.data;
    printf("[TEX-CUT] f=%llu writer=%s src=%s tex=%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x"
           " px=%u->%u dsq=%.2f key=%s vis=%d n(s3/dem/oth)=%llu/%llu/%llu sup=%llu\n",
           (unsigned long long)frameNumber, WN[w], SN[src < FLAP_SRC_N ? src : 0],
           u[0], u[1], u[2], u[3], u[4], u[5], u[6], u[7], u[8], u[9], u[10], u[11], u[12], u[13], u[14], u[15],
           fromPx, toPx, hasD ? (double)ds->second.dsq : -1.0, keyS, vis,
           (unsigned long long)m_texCutN[0], (unsigned long long)m_texCutN[1], (unsigned long long)m_texCutN[2],
           (unsigned long long)m_texCutSup);
    fflush(stdout);
}

uint32_t TextureManager::evictLRU(uint64_t frameNumber, float targetVramPct, uint32_t maxEvict) {
    if (m_cachedVramBudgetMB <= 0.0f) return 0;

    float targetMB = m_cachedVramBudgetMB * targetVramPct;
    if (m_cachedVramUsedMB <= targetMB) return 0;

    return evictLRUBytes(frameNumber, m_cachedVramUsedMB - targetMB, maxEvict);
}

// THE ONE DESTROY-AND-FORGET SITE (2026-09-13: factored out of evictLRUBytes so the
// staged shed shares it byte-for-byte). Erases `id` from every ledger, queues the
// deferred destroy, tombstones the handle. Render thread only. Returns the CLAIMED
// byte figure (m_textureSizeBytes) for legacy callers; 0 if not resident.
// ======================================================================
// [BLURFIX] (lane B 2026-10-01, owner bug: vendor board stuck at the 64 px TEX-FLOOR copy at 85 % of budget; memo
// P/_LANEB_BLURFIX_2026-10-01.md). Render thread only (applyMipDrop, the processQueue / processDowngradeQueue
// landings, evict/destroy, the refit-pass drain and the distance push all run there); NO lock is taken and nothing is
// added under an existing lock (lock audit _TEXMGR_LOCK_AUDIT_2026-08-10.md: lookup < claim < pendingUploads <
// resolution). Opt-out OPENGIRL_BLURFIX=0 = exact master behaviour (no events, no distance refresh, compaction drops
// a visible texture's mip again). Witness OPENGIRL_BLURFIX_WITNESS=1 (leg-only, default OFF).
// ======================================================================
static constexpr size_t BLUR_EVENT_CAP = 16384;   // bounded: overflow -> clear + full resync from resident state

void TextureManager::blurPushEvent(const TexUUID& id, TextureHandle h, uint8_t level) {
    if (m_blurEvents.size() >= BLUR_EVENT_CAP) {   // refit not draining (e.g. a long TP): resync instead of growing
        m_blurEvents.clear();
        m_blurResync = true;
        m_blurOverflows++;
    }
    if (!m_blurResync) m_blurEvents.push_back(BlurEvent{id, h, level});
    m_blurEventsTotal++;
}

// A governor drop of `drop` mips; newH is the image now resident.
void TextureManager::blurNoteDrop(const TexUUID& id, TextureHandle newH, uint32_t drop) {
    // Bookkeeping runs with the fix OR the witness on (the OFF arm must show the stuck floor with the same gauges);
    // only the fix delivers events to the refit pass.
    if ((!blurFixOn() && !blurWitnessOn()) || drop == 0) return;
    auto up = m_texUploadDiscard.find(id);
    if (up == m_texUploadDiscard.end()) return;   // landed before tracking began (or pinned survivor): no level to report
    uint8_t& d = m_texGovDrops[id];
    d = (uint8_t)std::min<uint32_t>(15u, (uint32_t)d + drop);
    if (blurFixOn()) blurPushEvent(id, newH, (uint8_t)std::min<uint32_t>(15u, (uint32_t)up->second + d));
}

// An upload landed: the image is exactly `discardLevel`. If the governor had dropped the PREVIOUS image, re-assert the
// new level after the drop events (render order), so the refit pass never keeps a stale coarser value.
void TextureManager::blurNoteLanding(const TexUUID& id, TextureHandle h, uint32_t discardLevel, uint64_t frameNumber) {
    if (!blurFixOn() && !blurWitnessOn()) return;
    m_texUploadDiscard[id] = (uint8_t)std::min<uint32_t>(15u, discardLevel);
    auto dIt = m_texGovDrops.find(id);
    if (dIt != m_texGovDrops.end()) {
        m_texGovDrops.erase(dIt);
        if (blurFixOn()) blurPushEvent(id, h, (uint8_t)std::min<uint32_t>(15u, discardLevel));
    }
    if (blurWitnessOn()) {
        auto vIt = m_blurVisDroppedSince.find(id);
        if (vIt != m_blurVisDroppedSince.end()) {
            m_blurRestoreFrames.push_back((uint32_t)std::min<uint64_t>(UINT32_MAX, frameNumber - vIt->second.first));
            m_blurVisDroppedSince.erase(vIt);
        }
    }
}

void TextureManager::blurForget(const TexUUID& id) {
    m_texUploadDiscard.erase(id);
    m_texGovDrops.erase(id);
    m_blurVisDroppedSince.erase(id);
}

uint32_t TextureManager::drainDiscardEvents(uint8_t* uuidsOut, uint8_t* levelsOut, uint32_t cap) {
    if (!blurFixOn() || !uuidsOut || !levelsOut || cap == 0) return 0;
    if (m_blurResync) {   // re-derive one event per resident texture from the authoritative state
        m_blurResync = false;
        m_blurEvents.clear();
        for (const auto& kv : m_texUploadDiscard) {
            auto mIt = m_textureMap.find(kv.first);
            if (mIt == m_textureMap.end()) continue;
            auto dIt = m_texGovDrops.find(kv.first);
            const uint32_t lvl = (uint32_t)kv.second + (dIt != m_texGovDrops.end() ? dIt->second : 0u);
            m_blurEvents.push_back(BlurEvent{kv.first, mIt->second, (uint8_t)std::min<uint32_t>(15u, lvl)});
        }
    }
    uint32_t n = 0;
    size_t i = 0;
    for (; i < m_blurEvents.size() && n < cap; ++i) {
        const BlurEvent& e = m_blurEvents[i];
        auto mIt = m_textureMap.find(e.id);
        // Keyed by handle (+generation, encoded in it): an event for an image that is no longer the resident one
        // (evicted, destroyed, replaced by a later upload) is stale and dropped.
        if (mIt == m_textureMap.end() || mIt->second != e.h) { m_blurStale++; continue; }
        std::memcpy(uuidsOut + 16u * n, e.id.data, 16);
        levelsOut[n] = e.level;
        ++n;
    }
    m_blurEvents.erase(m_blurEvents.begin(), m_blurEvents.begin() + (ptrdiff_t)i);
    m_blurDelivered += n;
    return n;
}

void TextureManager::updateDistances(const uint8_t* uuids, const float* distSq, uint32_t count) {
    if (!blurFixOn() || !uuids || !distSq) return;
    // [TEX-CUT] one call = one publish of the WHOLE published map (TextureCache.hs pushTextureDistances, OpenGirl.hs
    // distMapPub, the same map DEMOTE keys on), so "stamped by the latest publish" = keyed now.
    if (++m_distPubSer == 0) m_distPubSer = 1;
    for (uint32_t i = 0; i < count; ++i) {
        const TexUUID id = toTexUUID(uuids + static_cast<size_t>(i) * 16);
        auto it = m_textureDistSq.find(id);   // resident textures only (the entry exists from landing to eviction)
        if (it == m_textureDistSq.end()) continue;
        it->second.dsq = distSq[i];
        it->second.keySer = m_distPubSer;
        m_blurDistUpdates++;
    }
}

uint32_t TextureManager::evictResident(const TexUUID& id, uint64_t frameNumber, bool diag) {
    auto mapIt = m_textureMap.find(id);
    if (mapIt == m_textureMap.end()) return 0;
    auto sizeIt = m_textureSizeBytes.find(id);
    const uint32_t texBytes = (sizeIt != m_textureSizeBytes.end()) ? sizeIt->second : 0;

    if (m_diagCallbacks.onDropFullRes) {
        m_diagCallbacks.onDropFullRes(id.data);
    }

    PendingTextureDestroy ptd;
    ptd.handle = mapIt->second;
    ptd.destroyAfterFrame = frameNumber + DEFERRED_DESTROY_DELAY_FRAMES;
    m_pendingDestroys.push_back(ptd);
    markRetiring(ptd.handle, &id, frameNumber, 1);   // [UAF-FIX] evict; before the frustum ledger is erased
    // [WHITEDIAG] tombstone the dying handle (white-avatar-bodies fix):
    // this eviction erases m_textureMap below, so when VRAM pressure
    // recedes and the texture re-uploads, the REPLACE-path rebind can't
    // fire — the tombstone lets processQueue heal the stranded materials.
    recordDestroyTombstone(id, mapIt->second, frameNumber);
    m_textureMap.erase(mapIt);
    flapNote(id, 0, FLAP_SRC_EVICT, frameNumber);   // [TEX-FLAP] a cut to nothing
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(auto r=jr::record(JR_TEXTURE);r.data[0]=4;r.data[1]=ptd.handle;memcpy(&r.data[3],id.data,16);r.valid|=JR_V_UUID;jr::emit(r));
#endif
    // [EVICT-HOLD] (renderer_types.h): the material cache learns of the death NOW, while the handle is still
    // alive for DEFERRED_DESTROY_DELAY_FRAMES, and every retained owner is re-fed, so a face naming this
    // texture drops to the per-face skip instead of binding the white default once the handle dies. The
    // later destroy notes the same handle again; the drain is idempotent for it.
    if (evictHoldEnabled()) {
        noteTextureDestroyed(ptd.handle);
        engine_nr_push_ready_uuid(id.data);
        // [BODYCD F3] (duet item 20, 2026-12-01) the skinned twin of the re-feed above. The death note
        // changes what a skinned REBUILD resolves for every face naming this texture (the drain flags
        // its materials, the repair answers the fallback), but nothing dirtied a skipped avatar, so it
        // kept serving the dead material until the backstop. Same carrier and fan as the upload
        // landings above (REPLACE/RESIDENT); its own reason bit so the [SRC10D] reasons column and the
        // L5 bypass (draw_builder.cpp, BODYCD F3) can tell it apart. Inside the EVICT-HOLD block on
        // purpose: with EVICT-HOLD=0 the cache learns the death only at the pool free and the repair
        // answers the old material, so a rebuild's answer does not change here and no event is due.
        engine_sk_material_asset_event(SKMA_TEXTURE_LOCAL, id.data, SKMR_TEXTURE_EVICT_LOCAL);
        m_evictHoldNotes++;
    }

    if (sizeIt != m_textureSizeBytes.end()) {
        m_liveTextureSizeBytes -= sizeIt->second;
        m_textureSizeBytes.erase(sizeIt);
    }
    m_textureLastUsed.erase(id);
    m_bakeUUIDs.erase(id);
    m_textureUploadFrame.erase(id);
    m_textureRaiseFrame.erase(id);
    m_textureFrustumFrame.erase(id);    // ROUND 4
    m_textureDistSq.erase(id);
    blurForget(id);                     // [BLURFIX]
    // Objective Fix-1 metric (diag-only): if this evicted texture was
    // VISIBLE within the last few frames, it's a wrongly-evicted on-screen
    // texture (the bug the fix prevents). Tally + clean up its entry.
    if (diag) {
        auto vfIt = m_textureVisibleFrame.find(id);
        if (vfIt != m_textureVisibleFrame.end()) {
            if (frameNumber <= vfIt->second + 5) m_visibleEvictionsTotal++;
            m_textureVisibleFrame.erase(vfIt);
        }
    }
    bool wasSoft = false;
    {
        std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
        m_textureResolution.erase(id);
        // PBR role pair (1176): nothing of either role is resident any more.
        auto role=m_textureRoles.find(id);
            if(role!=m_textureRoles.end()) {
                if(TextureRolePlan::keepIntentAfterRetire(role->second.demanded))role->second.resident=0;
                else m_textureRoles.erase(role);
            }
        m_textureDowngradeFrame.erase(id);  // keep the cooldown map bounded
        // [JOURNALFIX] see the destroyByUUID twin: the erase flips the effective
        // verdict to false for every retained face naming this texture.
        // ⭐ [MATFLIP] see the destroyByUUID twin — the erase is gone: an eviction
        // is not a change of fact about the image's alpha channel.
        auto saIt = m_textureSoftAlpha.find(id);
        wasSoft = (saIt != m_textureSoftAlpha.end()) && saIt->second;
        if (softAlphaMonotoneOn()) {
            if (saIt != m_textureSoftAlpha.end())
                m_saEvictKept.fetch_add(1, std::memory_order_relaxed);
            wasSoft = false;                // nothing changed => nothing to publish
        } else {
            m_textureSoftAlpha.erase(id);   // FOLIAGE-ALPHA: recomputed on re-upload
            m_textureAlphaProfile.erase(id);// [AMCENSUS] same lifetime as the verdict
            m_profileInexact.erase(id); // [NOTMINE-3B] same lifetime (see :775)
            m_softAlphaRes.erase(id);
        }
    }
    if (wasSoft && journalFixOn()) publishSoftAlphaFlip(id);
    m_totalEvictions++;
    return texBytes;
}

// The pass itself, aimed by an absolute MB figure. Split out of evictLRU 2026-09-13 with
// NO change to victim selection, protection, destroy path or locking — only the aim moved
// from "a fraction of the device budget" to "this many megabytes". Since the staged
// governor landed this is the LEGACY oldest-first shape (evictLRU's callers); the
// governor itself runs shedPass below.
uint32_t TextureManager::evictLRUBytes(uint64_t frameNumber, float neededMB, uint32_t maxEvict) {
    if (neededMB <= 0.0f || maxEvict == 0) return 0;

    const bool diag = texEvictDiagOn();  // gates the visible-eviction counter + log

    // Don't evict textures used in the last MIN_AGE_FRAMES frames — protects
    // actively-rendered textures from thrashing. Raised from 120 to a default 600
    // (env OPENGIRL_TEX_EVICT_MIN_AGE_FRAMES) to dampen CYCLE-1 (evict resident ->
    // Haskell re-requests visible -> fresh vkCreateImage -> host-RAM churn). The
    // wedge guard below keeps the higher gate from ever starving the upload latch.
    const uint64_t MIN_AGE_FRAMES = texEvictMinAgeFrames();

    // P0.2 THREADING CONTRACT: evictLRU MUST run single-threaded on the render thread
    // between frame boundaries (no concurrent lookupTexture writing m_textureLastUsed,
    // and it holds the structural invariant by being the only erase site here). The
    // frameNumber parameter is stable for the whole scan (captured at processQueue time,
    // never updated mid-frame by a worker — workers only update per-entry AtomicFrame
    // values, not frameNumber), so stale frame-number comparisons are impossible.
    // The per-entry read is an explicit relaxed atomic load (AtomicFrame::load).
    // Build candidate list: (lastUsedFrame, uuid) sorted oldest-first
    std::vector<std::pair<uint64_t, TexUUID>> candidates;
    candidates.reserve(m_textureLastUsed.size());
    for (const auto& entry : m_textureLastUsed) {
        uint64_t lastUsed = entry.second.load();
        if (frameNumber > lastUsed + MIN_AGE_FRAMES) {
            // Pinned system textures (cloud sprite etc.) are never stamped
            // visible, so age alone would always evict them -> dangling
            // particle-sampler view -> the costume-cycling bug. Skip.
            if (m_pinnedUUIDs.count(entry.first)) continue;
            candidates.push_back({lastUsed, entry.first});
        }
    }

    // Wedge guard: reaching here means the caller asked for neededMB > 0, so the upload
    // latch is engaged and NEEDS something freed. If the (higher)
    // age gate left zero candidates — every resident texture is younger than
    // MIN_AGE_FRAMES — fall back to an UN-aged pass over all non-pinned textures
    // (oldest-first via the sort below). Never let the age gate wedge the latch shut:
    // a stale grey-crowd regression is worse than the host-RAM churn this gate dampens.
    if (candidates.empty()) {
        m_evictWedgePasses++;   // gauge (2026-08-03): thrash-by-construction path
        for (const auto& entry : m_textureLastUsed) {
            if (m_pinnedUUIDs.count(entry.first)) continue;  // pins never evict (dangling sampler)
            candidates.push_back({entry.second.load(), entry.first});
        }
    } else {
        m_evictAgedPasses++;
    }

    if (candidates.empty()) return 0;  // nothing non-pinned resident — nothing to free

    // Sort by lastUsedFrame ascending (oldest first = evict first)
    std::sort(candidates.begin(), candidates.end(),
        [](const std::pair<uint64_t, TexUUID>& a, const std::pair<uint64_t, TexUUID>& b) {
            return a.first < b.first;
        });

    uint32_t evicted = 0;
    float freedMB = 0.0f;   // credited in the CLAIMED ledger's units (see [BC7-AUDIT]:
                            // claimed can exceed true bytes, so this pass stops EARLY
                            // rather than over-freeing — the conservative direction;
                            // [SENSOR-TRUTH] ON: claimed == true bytes)

    for (const auto& c : candidates) {
        if (evicted >= maxEvict || freedMB >= neededMB) break;
        if (m_textureMap.find(c.second) == m_textureMap.end()) continue;
        const uint32_t texBytes = evictResident(c.second, frameNumber, diag);
        freedMB += texBytes / (1024.0f * 1024.0f);
        evicted++;
    }

    if (diag && evicted > 0) {
        fprintf(stdout,
                "[TexEvictDiag] evicted=%u visibleEvictedTotal=%llu vramP=%.0f%% frame=%llu"
                " liveMB=%.0f agedPasses=%llu wedgePasses=%llu\n",
                evicted, static_cast<unsigned long long>(m_visibleEvictionsTotal),
                (m_cachedVramBudgetMB > 0.0f
                    ? (m_cachedVramUsedMB / m_cachedVramBudgetMB) * 100.0f : 0.0f),
                static_cast<unsigned long long>(frameNumber),
                (double)m_liveTextureSizeBytes / (1024.0 * 1024.0),
                static_cast<unsigned long long>(m_evictAgedPasses),
                static_cast<unsigned long long>(m_evictWedgePasses));
        fflush(stdout);
    }
    return evicted;
}

// Swap a UUID onto its mip-dropped (or relocated, drop==0) twin. Mirrors
// processDowngradeQueue's REPLACE accounting exactly: rebind materials to the new
// handle BEFORE the old one enters the deferred-destroy ring, swap the map entry,
// re-stamp resolution + size (+ the upgrade cooldown when the tier actually
// dropped), publish the replacement so retained faces re-resolve. The LRU stamp is
// deliberately NOT refreshed: an off-frustum texture stays old so a later pass can
// still reach it.
void TextureManager::markRetiring(TextureHandle h, const TexUUID* id, uint64_t frameNumber, uint8_t kind) {
    uint32_t vis = 0;
    if (id) {
        auto ff = m_textureFrustumFrame.find(*id);
        if (ff != m_textureFrustumFrame.end() && ff->second != 0) {
            const uint64_t age = frameNumber > ff->second ? frameNumber - ff->second : 0;
            vis = age <= 2 ? 2u : (age <= VRAM_SHED_VISIBLE_WINDOW ? 1u : 0u);
        }
    }
    // [UAF-FIX r2] every call site pushes the entry just before calling here. With the floor mode ON,
    // only record the class and the kind; processDeferredDestroys applies the mark at the floor.
    if (retireAtFloorEnabled() && !m_pendingDestroys.empty() && m_pendingDestroys.back().handle == h) {
        m_pendingDestroys.back().retireVis = static_cast<uint8_t>(vis);
        m_pendingDestroys.back().retireKind = kind;
        return;
    }
    Renderer_MarkTextureRetiring(h, vis | (static_cast<uint32_t>(kind) << 4));
    if (!m_pendingDestroys.empty() && m_pendingDestroys.back().handle == h) m_pendingDestroys.back().unpublished = true;
}

void TextureManager::applyMipDrop(const TexUUID& id, TextureHandle oldH, TextureHandle newH,
                                  uint32_t newW, uint32_t newH_, uint64_t frameNumber,
                                  uint64_t cooldownStamp, bool stampCooldown, uint8_t govStage) {
    if (oldH != newH) Renderer_RebindMaterialsForTexture(oldH, newH);
    PendingTextureDestroy ptd;
    ptd.handle = oldH;
    ptd.destroyAfterFrame = frameNumber + DEFERRED_DESTROY_DELAY_FRAMES;
    m_pendingDestroys.push_back(ptd);
    markRetiring(oldH, &id, frameNumber, 2);   // [UAF-FIX] mip-drop: replaced by newH
    if (!m_destroyedTombstones.empty()) m_destroyedTombstones.erase(id);
    m_textureMap[id] = newH;
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(auto r=jr::record(JR_TEXTURE);r.data[0]=5;r.data[1]=newH;memcpy(&r.data[3],id.data,16);r.valid|=JR_V_UUID;jr::emit(r));
#endif
    uint32_t oldPixels = 0;   // [BLURFIX] the dropped mip count is derived from the resolution change
    {
        std::unique_lock<std::shared_mutex> wlk(m_resolutionMutex);
        auto rIt = m_textureResolution.find(id);
        if (rIt != m_textureResolution.end()) oldPixels = rIt->second;
        m_textureResolution[id] = newW * newH_;
        if (stampCooldown) m_textureDowngradeFrame[id] = cooldownStamp;
        // [MATFLIP] the alpha verdict is a fact about the image, untouched by a
        // residency change (same rule as evictResident / destroyByUUID).
    }
    {
        uint32_t drop = 0;
        for (uint64_t px = newW * (uint64_t)newH_; px > 0 && px * 4 <= oldPixels; px *= 4) ++drop;
        blurNoteDrop(id, newH, drop);   // [BLURFIX] after the lock: render-thread state, no lock of its own
    }
    engine_sk_material_asset_event(SKMA_TEXTURE_LOCAL, id.data, SKMR_TEXTURE_REPLACE_LOCAL);
    engine_nr_push_ready_uuid(id.data);
    // [SENSOR-TRUTH] F1: rebook from the allocator (master: newW*newH*4, RGBA mip-0 units).
    const uint32_t texBytes = sensorTruthOn() ? ledgerBytesFor(newH, newW, newH_) : newW * newH_ * 4;
    flapNote(id, newW * newH_, FLAP_SRC_GOV, frameNumber, govStage);   // [TEX-FLAP] (a relocation keeps its size: no event)
    auto sizeIt = m_textureSizeBytes.find(id);
    if (sizeIt != m_textureSizeBytes.end()) {
        m_liveTextureSizeBytes -= sizeIt->second;
        sizeIt->second = texBytes;
    } else {
        m_textureSizeBytes[id] = texBytes;
    }
    m_liveTextureSizeBytes += texBytes;
    m_textureUploadFrame[id] = frameNumber;
}

// ======================================================================
// [VRAM-GOV] the staged shed pass. Render thread only, one call per driver reading.
//
// ROUND 2 (2026-09-13, owner's 3070 @ 4K, Blue Moon Bay, 61 avatars): the first
// version shed 1722 textures and texTrue fell 1196 -> 636 MB, yet `used` did not
// move, because scattered evictions only turn occupancy into POOL SLACK inside
// 64 MB blocks that never fully empty (blocksEmptied=0 pass after pass). The only
// event that lowers the driver figure is imagePoolFree returning a whole block, so
// the pass is now organised around BLOCKS:
//
//   STAGE 2 = BLOCK COMPACTION. Take the pool block with the fewest live bytes and
//   move EVERY resident out of it in one pass: off-frustum residents go to the
//   off-frustum mip tier (or are relocated as-is if already there), visible ones
//   are relocated (one tier down if large and not a bake), protected bakes are
//   relocated untouched. Every move is a GPU image->image copy into ANOTHER block's
//   existing slack (avoidBlock + no-new-block), so nothing grows; when the deferred
//   destroys drain the block hits refCount 0 and returns to the driver. A block
//   whose residents cannot all be moved (pinned, or no slack anywhere to receive a
//   visible/protected one) is skipped and counted: blkStuckPinned / blkStuckVisible /
//   blkStuckProt / blkStuckUnknown (a live sub-allocation we do not own).
//   STAGE 2b = when no block could be emptied, plain off-frustum eviction, oldest
//   first -- this MAKES the slack the next pass's relocations need. Credited as
//   slack (freedSlackMB), never as a `used` gain.
//   STAGE 1 (owner's order: off-frustum mip tier first) still runs first, capped
//   small; it too makes slack, and the tier it leaves is what stage 2 relocates.
//   STAGE 3 = in-frustum one tier down (bakes excluded); STAGE 4 = protected set,
//   only while `used` is genuinely over BUDGET.
// ======================================================================
TextureManager::ShedStats TextureManager::shedPass(uint64_t frameNumber, float neededMB,
                                                   bool allowProtected, bool offFrustumOnly) {
    ShedStats st;
    if (neededMB <= 0.0f) return st;
    const bool diag = texEvictDiagOn();
    constexpr float MBf = 1024.0f * 1024.0f;
    const uint64_t cooldown = texUpgradeCooldownFrames();
    const uint64_t bakeWindow = texEvictMinAgeFrames();   // a bake seen inside this = protected
    const bool dwellOn = govRaiseDwellOn() && !allowProtected;   // [GOV-RAISE-DWELL] over budget: the budget line wins

    // ---- snapshot the resident set + the engine's residency record -----------------
    struct Cand {
        TexUUID id; TextureHandle h; uint64_t lastUsed; uint64_t landed; uint64_t frustum; float distSq;
        TextureResidencyInfoC info; bool bake, visible, visLookup, prot, cooling, fresh, pinned;
        bool dwell = false, dwellCounted = false;   // [GOV-RAISE-DWELL] raised inside D; already in dwellHeld this pass
        bool visDrawn;   // [GOV-DRAWN-STAMP] visible only by the engine's committed-draw stamp
        bool visSkin = false;   // [GOV-SKIN-STAMP] visible ONLY by the engine's committed SKINNED-draw stamp (A1)
    };
    std::vector<Cand> cands;
    std::vector<TextureHandle> handles;
    cands.reserve(m_textureMap.size());
    handles.reserve(m_textureMap.size());
    for (const auto& kv : m_textureMap) {
        Cand c;
        c.id = kv.first; c.h = kv.second;
        c.pinned = m_pinnedUUIDs.count(kv.first) != 0;
        if (c.pinned) st.skipPinned++;
        auto lu = m_textureLastUsed.find(kv.first);
        c.lastUsed = (lu != m_textureLastUsed.end()) ? lu->second.load() : 0;
        auto uf = m_textureUploadFrame.find(kv.first);
        c.landed = (uf != m_textureUploadFrame.end()) ? uf->second : 0;
        c.info = TextureResidencyInfoC{};
        c.bake = m_bakeUUIDs.count(kv.first) != 0;
        // ROUND 4: "in frustum" is the Haskell frustum stamp, not the lookup stamp --
        // the lookup stamp is refreshed by every readiness probe and made the whole
        // resident set "visible". The bake protection keeps the wider of the two
        // (a self bake in mouselook is never stamped in-frustum).
        auto ff = m_textureFrustumFrame.find(kv.first);
        c.frustum = (ff != m_textureFrustumFrame.end()) ? ff->second : 0;
        auto ds = m_textureDistSq.find(kv.first);
        c.distSq = (ds != m_textureDistSq.end()) ? ds->second.dsq : 1.0e12f;
        c.visLookup = (frameNumber - c.lastUsed) <= VRAM_SHED_VISIBLE_WINDOW;
        c.visible = c.frustum != 0 && (frameNumber - c.frustum) <= VRAM_SHED_VISIBLE_WINDOW;
        c.visDrawn = false;
        const uint64_t seen = c.frustum > c.lastUsed ? c.frustum : c.lastUsed;
        c.prot = c.bake && (frameNumber - seen) <= bakeWindow;
        c.fresh = (frameNumber - c.landed) <= VRAM_SHED_FRESH_FRAMES;
        if (dwellOn) {   // [GOV-RAISE-DWELL]
            auto rf = m_textureRaiseFrame.find(kv.first);
            c.dwell = rf != m_textureRaiseFrame.end() && (frameNumber - rf->second) <= VRAM_GOV_RAISE_DWELL_FRAMES;
        }
        c.cooling = false;
        cands.push_back(c);
        handles.push_back(kv.second);
    }
    if (!cands.empty()) {
        std::vector<TextureResidencyInfoC> infos(cands.size());
        rtPhaseSet("gov:residencyInfo");
        Renderer_TextureResidencyInfo(handles.data(), static_cast<uint32_t>(handles.size()), infos.data());
        for (size_t i = 0; i < cands.size(); i++) cands[i].info = infos[i];
        // [GOV-DRAWN-STAMP] rung S (lane-CLOUD 10-25; Envy ruled 10-25 18:0x, memo 78DFEA99 sec 4). "Visible" is
        // ALSO true when this frame's committed static draws sample the handle in frustum (strict) within draw
        // distance, pre-Hi-Z (engine stamp, same 60-frame window). A union: it can only protect more. Census
        // 10-25: 948 drawn, in-frustum textures were shed by the OFF-frustum stages because the Haskell stamp set
        // had dropped them. Opt-out OPENGIRL_GOV_DRAWN_STAMP=0 (the Haskell stamp alone, as before).
        if (ResourceManager::govDrawnStampEnabled()) {
            for (auto& c : cands) {
                if (c.visible || !c.info.drawnValid || c.info.drawnAge > VRAM_SHED_VISIBLE_WINDOW) continue;
                c.visible = true;
                c.visDrawn = true;
            }
            // [GOV-SKIN-STAMP] A1 (lane-HP 11-20, note 0ee8ab21; Envy GO): ALSO visible when this frame's committed
            // SKINNED draws sample the handle in frustum within DD (engine stamp, same 60-frame window). Checked
            // after the static stamp, so visSkin = skinned-ONLY (never Haskell, never static). A union: it can only
            // protect more. Opt-out OPENGIRL_GOV_SKIN_STAMP=0.
            if (ResourceManager::govSkinStampEnabled()) {
                for (auto& c : cands) {
                    if (c.visible || !c.info.skinValid || c.info.skinAge > VRAM_SHED_VISIBLE_WINDOW) continue;
                    c.visible = true;
                    c.visSkin = true;
                }
            }
        }
        std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
        for (auto& c : cands) {
            auto dg = m_textureDowngradeFrame.find(c.id);
            c.cooling = cooldown > 0 && dg != m_textureDowngradeFrame.end() && frameNumber < dg->second + cooldown;
        }
    }
    // Handles already in the destroy ring still hold their block's refCount; a block
    // is emptyable when refs == ours + these (they free themselves within the ring).
    std::unordered_map<int32_t, uint32_t> pendingPerBlock;
    if (!m_pendingDestroys.empty()) {
        std::vector<TextureHandle> ph;
        ph.reserve(m_pendingDestroys.size());
        for (const auto& p : m_pendingDestroys) if (p.handle != INVALID_TEXTURE) ph.push_back(p.handle);
        std::vector<TextureResidencyInfoC> pi(ph.size());
        if (!ph.empty()) Renderer_TextureResidencyInfo(ph.data(), static_cast<uint32_t>(ph.size()), pi.data());
        for (const auto& i : pi) if (i.valid && i.block >= 0) pendingPerBlock[i.block]++;
    }
    st.cand = static_cast<uint32_t>(cands.size());
    // ROUND 4: settle the draining ledger. A block emptied by an earlier pass is
    // refCount-released by the destroy ring a few frames later and freed by the pool;
    // one that never frees (a sub-allocation we do not own, or a destroy that never
    // drained) gets its mark lifted after a bounded wait so the pool can use it again.
    constexpr uint64_t DRAIN_TIMEOUT_FRAMES = 600;
    for (auto it = m_govDrainingBlocks.begin(); it != m_govDrainingBlocks.end(); ) {
        uint64_t cap = 0, live = 0; uint32_t refs = 0;
        if (!Renderer_ImagePoolBlockInfo(it->first, &cap, &live, &refs)) {
            if (it->first == m_govCompactBlock) { m_govCompactBlock = -1; st.blocksEmptied++; }   // gone before this pass could count it
            st.drainFreed++; it = m_govDrainingBlocks.erase(it);           // the pool returned it
        } else if (frameNumber - it->second > DRAIN_TIMEOUT_FRAMES) {
            Renderer_ImagePoolSetDraining(it->first, false);
            if (it->first == m_govCompactBlock) m_govCompactBlock = -1;   // give it up: something we do not own holds it
            st.drainCleared++; it = m_govDrainingBlocks.erase(it);
        } else ++it;
    }
    float freedMB = 0.0f;         // credited `used` gain (whole blocks) -- what stops the pass
    auto need = [&]() { return freedMB < neededMB; };
    auto maxDim = [](const Cand& c) { return c.info.width > c.info.height ? c.info.width : c.info.height; };
    // ROUND 4: the tier a texture's camera distance needs (owner: "use TAM to keep
    // off-frustum items at a lower mip" -- and never below what the distance needs).
    //   off-frustum tier: 512 inside 16 m (it is one camera turn from view), 256 beyond;
    //   in-frustum floor: 1024 inside 8 m, else the 512 minimum -- a close texture is
    //   never taken below the tier its screen coverage needs.
    auto offTierMax = [](const Cand& c) -> uint32_t { return c.distSq < 16.0f * 16.0f ? 512u : VRAM_SHED_OFF_TIER_MAX; };
    auto inTierFloor = [](const Cand& c) -> uint32_t { return c.distSq < 8.0f * 8.0f ? 1024u : VRAM_SHED_IN_TIER_MIN; };
    auto offTierDrop = [&](const Cand& c) {
        uint32_t drop = 0;
        const uint32_t tier = offTierMax(c);
        for (uint32_t d = maxDim(c); d > tier && drop + 1 < c.info.mipLevels; d >>= 1) ++drop;
        return drop;
    };
    const uint64_t offStamp = (cooldown > VRAM_SHED_OFF_COOLDOWN)
        ? (frameNumber + VRAM_SHED_OFF_COOLDOWN - cooldown) : frameNumber;
    // [TEX-FLOOR] (see VRAM_TEX_FLOOR_DIM): mips to drop so the longest side is <= the floor.
    auto floorDrop = [&](const Cand& c) {
        uint32_t drop = 0;
        for (uint32_t d = maxDim(c); d > VRAM_TEX_FLOOR_DIM && drop + 1 < c.info.mipLevels; d >>= 1) ++drop;
        return drop;
    };
    auto atFloor = [&](const Cand& c) { return texFloorEnabled() && maxDim(c) <= VRAM_TEX_FLOOR_DIM; };
    // Keep `c` resident at the floor instead of evicting it (outside `avoidBlock`); false = no floor copy made
    // (opt-out, a single-level chain above the floor, or no slack), and the caller evicts exactly as before.
    auto tryFloor = [&](Cand* c, int32_t avoidBlock) -> bool {
        if (!texFloorEnabled()) return false;
        const uint32_t drop = floorDrop(*c);
        if (drop == 0 && maxDim(*c) > VRAM_TEX_FLOOR_DIM) return false;
        const TextureHandle nh = Renderer_DowngradeTextureMips(c->h, drop, govDownAvoid(avoidBlock));
        if (nh == INVALID_TEXTURE) { st.floorMiss++; return false; }
        const uint32_t nw = c->info.width  >> drop ? c->info.width  >> drop : 1u;
        const uint32_t nhh = c->info.height >> drop ? c->info.height >> drop : 1u;
        applyMipDrop(c->id, c->h, nh, nw, nhh, frameNumber, offStamp, drop > 0);
        const float saved = (float)c->info.bytes * (1.0f - 1.0f / (float)(1u << (2 * drop))) / MBf;
        st.floorOff++; st.freedFloorMB += saved; st.freedOffDownMB += saved;
        return true;
    };
    auto noteDwell = [&](Cand& c) { if (!c.dwellCounted) { c.dwellCounted = true; st.dwellHeld++; } };   // [GOV-RAISE-DWELL]

    // ---- reason histogram, from the OFF-frustum stages' point of view --------------
    for (const auto& c : cands) {
        if (c.pinned) continue;
        if (c.visible) {   // visStamp = the Haskell stamp alone; visSkinnedOnly = the skinned drawn stamp alone (A1)
            if (c.visDrawn) st.visDrawnOnly++; else if (c.visSkin) st.visSkinnedOnly++; else st.visStamp++;
        }
        else if (c.visLookup) st.visLookupOnly++;
        if (!c.info.valid || c.info.block < 0) { st.skipNoInfo++; continue; }
        // [GOV-SKIN-STAMP] A1 G2: protected this pass = UNPINNED residents WITH info and a pool block that are
        // prot || visible (stages 1/2 skip them); pinned and no-info / no-block residents are not counted.
        if (c.prot || c.visible) { st.protectedN++; st.protectedMB += (float)c.info.bytes / MBf; }
        if (c.prot)    { st.skipProtected++; continue; }
        if (c.visible) { st.skipVisible++; continue; }
        if (c.info.mipLevels <= 1 || maxDim(c) <= offTierMax(c)) st.skipMinRes++;
        else if (c.cooling) st.skipCooldown++;
        else if (c.fresh)   st.skipFresh++;
    }

    // ---- STAGE 1: off-frustum -> lower MIP tier (small cap: makes slack) --------------
    {
        rtPhaseSet("gov:stage1-mipdrop");
        std::vector<Cand*> v;
        for (auto& c : cands) {
            if (c.pinned || !c.info.valid || c.info.block < 0 || c.prot || c.visible) continue;
            if (c.info.mipLevels <= 1 || maxDim(c) <= offTierMax(c)) continue;
            if (c.cooling || c.fresh) continue;
            v.push_back(&c);
        }
        std::sort(v.begin(), v.end(), [](const Cand* a, const Cand* b) {
            // ROUND 4: oldest FRUSTUM stamp first (never stamped = oldest); the lookup
            // stamp is the tiebreak only, since probes refresh it for what they poll.
            if (a->frustum != b->frustum) return a->frustum < b->frustum;
            return a->lastUsed < b->lastUsed;
        });
        uint32_t ops = 0;
        for (Cand* c : v) {
            if (ops >= VRAM_SHED_MAX_DOWN_OFF || st.freedSlackMB >= neededMB) break;
            const uint32_t drop = offTierDrop(*c);
            if (drop == 0) continue;
            if (c->dwell) { noteDwell(*c); continue; }   // [GOV-RAISE-DWELL] the cut goes to the next victim
            const TextureHandle nh = Renderer_DowngradeTextureMips(c->h, drop, govDownAvoid(-1));
            if (nh == INVALID_TEXTURE) { st.skipOther++; continue; }
            const uint32_t nw = c->info.width  >> drop ? c->info.width  >> drop : 1u;
            const uint32_t nhh = c->info.height >> drop ? c->info.height >> drop : 1u;
            applyMipDrop(c->id, c->h, nh, nw, nhh, frameNumber, offStamp, true);
            const float saved = (float)c->info.bytes * (1.0f - 1.0f / (float)(1u << (2 * drop))) / MBf;
            st.freedOffDownMB += saved; st.freedSlackMB += saved;
            st.downOff++; ops++;
            c->info.valid = false;   // handled: no later stage touches it this pass
        }
        if (st.downOff) st.stageActed = 1;
    }

    // ---- STAGE 2: BLOCK COMPACTION -- the only stage that lowers `used` --------------
    // ROUND 3: needs at least two resident pool blocks (a relocation must have
    // somewhere else to land; with one block there is nothing to compact into).
    // ROUND 4: the target block PERSISTS across passes. A 64 MB block of avatar-sized
    // textures holds several hundred residents and one pass may move at most
    // VRAM_SHED_MAX_RELOC + VRAM_SHED_MAX_EVICT of them; the round-3 pass gave up on any
    // block it could not empty in one go, so a block of small textures never emptied
    // (BoxName TestVenue: blkTried=253, blocksEmptied=6, 10,460 scattered evictions that only
    // made slack). Now the block is chosen by FEWEST residents, marked draining the
    // moment it is chosen (nothing new lands in it), and worked pass after pass until no
    // resident is left; the pool frees it when the destroy ring drains (drainFreed).
    if (need() && Renderer_ImagePoolBlockCount() >= 2) {
        rtPhaseSet("gov:compaction");
        struct BlockPlan { int32_t block; uint64_t cap, live; uint32_t refs; std::vector<Cand*> members; };
        std::unordered_map<int32_t, size_t> byBlock;
        std::vector<BlockPlan> plans;
        for (auto& c : cands) {
            if (!c.info.valid || c.info.block < 0) continue;
            auto it = byBlock.find(c.info.block);
            if (it == byBlock.end()) {
                BlockPlan p; p.block = c.info.block; p.cap = p.live = 0; p.refs = 0;
                Renderer_ImagePoolBlockInfo(p.block, &p.cap, &p.live, &p.refs);
                byBlock.emplace(p.block, plans.size());
                plans.push_back(std::move(p));
                it = byBlock.find(c.info.block);
            }
            plans[it->second].members.push_back(&c);
        }
        // A carried target with no resident left is emptied (the drain ledger frees it).
        if (m_govCompactBlock >= 0 && !byBlock.count(m_govCompactBlock)) {
            uint64_t cap = 0, live = 0; uint32_t refs = 0;
            const float gain = Renderer_ImagePoolBlockInfo(m_govCompactBlock, &cap, &live, &refs)
                               ? (float)cap / MBf : 64.0f;
            st.blocksEmptied++; freedMB += gain; st.freedMB += gain;
            m_govCompactBlock = -1;
        }
        // Fewest residents first (cheapest to empty in passes), then fewest live bytes.
        std::sort(plans.begin(), plans.end(), [](const BlockPlan& a, const BlockPlan& b) {
            if (a.members.size() != b.members.size()) return a.members.size() < b.members.size();
            return a.live < b.live;
        });
        uint32_t relocOps = 0, evictOps = 0;
        // Work one block: relocate what must stay (visible / protected), tier or evict the
        // rest, within this pass's caps. Returns true when every resident is out.
        auto workBlock = [&](BlockPlan& p) -> bool {
            std::vector<Cand*> mustMove, mayEvict;
            for (Cand* c : p.members) if (c->info.valid) ((c->visible || c->prot) ? mustMove : mayEvict).push_back(c);
            uint32_t left = 0;
            for (Cand* c : mustMove) {
                if (relocOps >= VRAM_SHED_MAX_RELOC) { left++; continue; }
                // [BLURFIX] (b): a VISIBLE texture is relocated WITHOUT a mip drop (on-frustum within DD is protected;
                // the in-frustum tier is stage 3's job, ranked by current distance). OPENGIRL_BLURFIX=0 = the old drop.
                const bool dropOne = !blurFixOn() && c->visible && !c->bake && !c->cooling && !c->fresh && c->info.mipLevels > 1
                                     && maxDim(*c) > inTierFloor(*c);
                const uint32_t drop = dropOne ? 1u : 0u;
                const TextureHandle nh = Renderer_DowngradeTextureMips(c->h, drop, p.block);
                if (nh == INVALID_TEXTURE) {   // no slack elsewhere yet: stage 2b makes it, next pass
                    if (c->prot) st.blkStuckProt++; else st.blkStuckVisible++;
                    left++; continue;
                }
                const uint32_t nw = c->info.width  >> drop ? c->info.width  >> drop : 1u;
                const uint32_t nhh = c->info.height >> drop ? c->info.height >> drop : 1u;
                applyMipDrop(c->id, c->h, nh, nw, nhh, frameNumber, frameNumber, drop > 0);
                if (drop) { st.downIn++; st.freedInDownMB += (float)c->info.bytes * 0.75f / MBf;
                            if (c->visible) st.visDown++;   // [GOV-FIDELITY] A2
                            m_blurInDrops++; if (c->distSq < 8.0f * 8.0f) m_blurNearInDrops++; }   // [BLURFIX] witness
                else       st.relocIn++;
                c->info.valid = false;
                relocOps++;
            }
            for (Cand* c : mayEvict) {
                // Off-frustum: to the off tier (a relocation if already there); if no
                // slack will take it, evict -- the block must empty either way.
                const uint32_t dropA = (c->cooling || c->fresh || c->info.mipLevels <= 1) ? 0u : offTierDrop(*c);
                const uint32_t drop = c->dwell ? 0u : dropA;   // [GOV-RAISE-DWELL] a dwelling texture is only moved
                TextureHandle nh = INVALID_TEXTURE;
                if (relocOps < VRAM_SHED_MAX_RELOC) nh = Renderer_DowngradeTextureMips(c->h, drop, p.block);
                if (nh != INVALID_TEXTURE) {
                    const uint32_t nw = c->info.width  >> drop ? c->info.width  >> drop : 1u;
                    const uint32_t nhh = c->info.height >> drop ? c->info.height >> drop : 1u;
                    applyMipDrop(c->id, c->h, nh, nw, nhh, frameNumber, offStamp, drop > 0);
                    if (dropA && !drop) noteDwell(*c);   // [GOV-RAISE-DWELL] moved instead of cut
                    if (drop) { st.downOff++; st.freedOffDownMB += (float)c->info.bytes * (1.0f - 1.0f / (float)(1u << (2 * drop))) / MBf; }
                    else       st.relocOff++;
                    relocOps++;
                } else if (evictOps < VRAM_SHED_MAX_EVICT) {
                    if (c->dwell) { noteDwell(*c); left++; continue; }   // [GOV-RAISE-DWELL] no floor / evict inside D
                    // [TEX-FLOOR] the block still empties: the floor copy lands outside it.
                    if (!tryFloor(c, p.block)) {
                        evictResident(c->id, frameNumber, diag);
                        st.evictOff++; st.freedOffEvictMB += (float)c->info.bytes / MBf;
                    }
                    evictOps++;
                } else { left++; continue; }
                c->info.valid = false;
            }
            return left == 0;
        };
        for (auto& p : plans) {
            if (!need()) break;
            if (relocOps >= VRAM_SHED_MAX_RELOC && evictOps >= VRAM_SHED_MAX_EVICT) break;
            const bool carried = (p.block == m_govCompactBlock);
            if (offFrustumOnly) {   // [GOV-REFUSE] only a block with NO visible / protected resident (nothing to relocate)
                bool held = false;
                for (const Cand* c : p.members) if (c->info.valid && (c->visible || c->prot)) { held = true; break; }
                if (held) {
                    st.blkStuckVisible++;
                    if (carried) break;   // one target at a time: the carried block waits for the normal pass
                    continue;
                }
            }
            if (!carried) {
                if (m_govCompactBlock >= 0) continue;                       // one target at a time
                if (m_govDrainingBlocks.count(p.block)) { st.blkDraining++; continue; }
                const uint32_t pendingHere = pendingPerBlock.count(p.block) ? pendingPerBlock[p.block] : 0;
                if (p.refs != p.members.size() + pendingHere) { st.blkStuckUnknown++; continue; }
                bool pinnedHere = false, freshHere = false;
                for (const Cand* c : p.members) { if (c->pinned) pinnedHere = true; if (c->fresh) freshHere = true; }
                if (pinnedHere) { st.blkStuckPinned++; continue; }
                // A block that received an upload in the last VRAM_SHED_FRESH_FRAMES is
                // still being filled by the upload path -- not this pass's choice.
                if (freshHere) { st.blkStuckUnknown++; continue; }
                // Chosen: draining from this instant, nothing new lands in it.
                m_govCompactBlock = p.block;
                Renderer_ImagePoolSetDraining(p.block, true);
                m_govDrainingBlocks[p.block] = frameNumber;
            }
            st.blkTried++;
            if (workBlock(p)) {
                // Every resident is out (or scheduled out): the whole block comes back.
                st.blocksEmptied++;
                const float gain = (float)p.cap / MBf;
                freedMB += gain; st.freedMB += gain;
                m_govCompactBlock = -1;
            }
        }
        if (st.blocksEmptied || relocOps || evictOps) st.stageActed = 2;
    }

    // ---- STAGE 2b: nothing could be emptied -> make slack for the next pass -----------
    // ROUND 4: only when compaction had nothing to work, or its relocations found no
    // slack to land in (2b is what makes that slack) -- not while a target block is
    // being emptied pass by pass, or the scattered evictions become the churn.
    // ROUND 4 (2nd revision, owner's gate on the 3070: "NO stage-3 in-frustum downgrades while
    // off-frustum candidates exist"): 2b runs whenever the pass still needs bytes after
    // compaction, and stage 3 is reached ONLY when no off-frustum resident is left to
    // evict -- the owner's order is off-frustum first, in-frustum last, not "cheapest first".
    uint32_t offFrustumLeft = 0;
    if (need()) {
        std::vector<Cand*> v;
        for (auto& c : cands) {
            if (c.pinned || !c.info.valid || c.info.block < 0 || c.prot || c.visible) continue;
            if (atFloor(c)) continue;   // [TEX-FLOOR] at the floor: kept, and not "off-frustum left to shed"
            // [TPFIX C] (lane B 2026-09-30, owner bug P/_LANEB_WED_TP_TEXLOSS_2026-09-30.md) floor / evict here only a
            // texture KNOWN to be off-frustum: its in-frustum stamp aged out, or it has been resident a whole fresh
            // window (120 frames, two 60-frame stamp publishes) without one. A texture that landed after its last
            // stamp and is still fresh has not had a chance to be stamped (the stamp writer only stamps RESIDENT
            // textures), so "no stamp" says nothing yet: the 2b loop used to floor it on the next pass. Stage 1 and
            // compaction already hold fresh textures out of their mip drops. Opt-out OPENGIRL_TEX_FLOOR_STAMPED=0.
            if (texFloorStampedOn() && c.frustum < c.landed && c.fresh) { st.skipUnstamped++; continue; }
            v.push_back(&c);
        }
        offFrustumLeft = static_cast<uint32_t>(v.size());   // [GOV-RAISE-DWELL] dwelling ones stay in v: they count
        std::sort(v.begin(), v.end(), [](const Cand* a, const Cand* b) {
            // ROUND 4: oldest FRUSTUM stamp first (never stamped = oldest); the lookup
            // stamp is the tiebreak only, since probes refresh it for what they poll.
            if (a->frustum != b->frustum) return a->frustum < b->frustum;
            return a->lastUsed < b->lastUsed;
        });
        uint32_t ops = 0; float slack = 0.0f;
        for (Cand* c : v) {
            if (ops >= VRAM_SHED_MAX_EVICT || slack >= neededMB) break;
            if (c->dwell) { noteDwell(*c); continue; }   // [GOV-RAISE-DWELL] unconditional, not only when unstamped
            const float before = st.freedFloorMB;
            if (tryFloor(c, -1)) {   // [TEX-FLOOR] keep the floor copy; the freed remainder is the slack
                c->info.valid = false;
                const float mb = st.freedFloorMB - before;
                slack += mb; st.freedSlackMB += mb; ops++;
                continue;
            }
            evictResident(c->id, frameNumber, diag);
            c->info.valid = false;
            const float mb = (float)c->info.bytes / MBf;
            slack += mb; st.freedOffEvictMB += mb; st.freedSlackMB += mb;
            st.evictOff++; ops++;
        }
        if (ops && st.stageActed < 2) st.stageActed = 2;
        if (ops < offFrustumLeft) offFrustumLeft -= ops; else offFrustumLeft = 0;
    }

    // ---- STAGE 3: in-frustum -> one MIP tier down (bakes excluded) ---------------------
    // Only when nothing off-frustum is left (the cap above may leave some for the next pass).
    if (need() && offFrustumLeft == 0 && !offFrustumOnly) {   // [GOV-REFUSE] never in an off-frustum-only pass
        rtPhaseSet("gov:stage3-mipdrop");
        std::vector<Cand*> v;
        for (auto& c : cands) {
            if (c.pinned || !c.info.valid || c.info.block < 0 || c.bake) continue;
            if (c.info.mipLevels <= 1 || maxDim(c) <= VRAM_SHED_IN_TIER_MIN) continue;
            if (c.cooling || c.fresh) continue;
            if (maxDim(c) <= inTierFloor(c)) { st.skipNearFloor++; continue; }   // ROUND 4: the camera needs this tier
            v.push_back(&c);
        }
        // ROUND 4: FARTHEST first (the tier a far texture loses is the one its screen
        // coverage was not using), largest bytes as the tiebreak.
        std::sort(v.begin(), v.end(), [](const Cand* a, const Cand* b) {
            if (a->distSq != b->distSq) return a->distSq > b->distSq;
            return a->info.bytes > b->info.bytes;
        });
        uint32_t ops = 0;
        for (Cand* c : v) {
            if (ops >= VRAM_SHED_MAX_DOWN_IN || st.freedSlackMB >= neededMB) break;
            const TextureHandle nh = Renderer_DowngradeTextureMips(c->h, 1, govDownAvoid(-1));
            if (nh == INVALID_TEXTURE) { st.skipOther++; continue; }
            const uint32_t nw = c->info.width  >> 1 ? c->info.width  >> 1 : 1u;
            const uint32_t nhh = c->info.height >> 1 ? c->info.height >> 1 : 1u;
            applyMipDrop(c->id, c->h, nh, nw, nhh, frameNumber, frameNumber, true, 3);   // full re-fit damper; 3 = [TEX-CUT] stage3
            const float saved = (float)c->info.bytes * 0.75f / MBf;
            st.freedInDownMB += saved; st.freedSlackMB += saved;
            st.downIn++; ops++;
            if (c->visible) st.visDown++;   // [GOV-FIDELITY] A2 (stage 3 also takes non-stamped residents)
            m_blurInDrops++; if (c->distSq < 8.0f * 8.0f) m_blurNearInDrops++;   // [BLURFIX] witness
            c->info.valid = false;
        }
        st.downInS3 = ops;                     // [GOV-SKIN-STAMP] A1 G4: stage-3 drops this pass
        if (ops) m_govStage3Passes++;          // [GOV-SKIN-STAMP] A1 G4: passes in which stage 3 dropped >= 1
        if (st.downIn && st.stageActed < 3) st.stageActed = 3;
    }

    // ---- STAGE 4: the protected set, oldest first, only while truly over budget ------
    if (need() && allowProtected && !offFrustumOnly) {
        std::vector<Cand*> v;
        for (auto& c : cands) {
            if (c.pinned || !c.info.valid) continue;
            v.push_back(&c);
        }
        std::sort(v.begin(), v.end(), [](const Cand* a, const Cand* b) {
            // ROUND 4: oldest FRUSTUM stamp first (never stamped = oldest); the lookup
            // stamp is the tiebreak only, since probes refresh it for what they poll.
            if (a->frustum != b->frustum) return a->frustum < b->frustum;
            return a->lastUsed < b->lastUsed;
        });
        uint32_t ops = 0;
        for (Cand* c : v) {
            if (ops >= VRAM_SHED_MAX_EVICT_PROT) break;
            evictResident(c->id, frameNumber, diag);
            c->info.valid = false;
            const float mb = (float)c->info.bytes / MBf;
            st.freedProtMB += mb; st.freedSlackMB += mb;
            st.evictProt++; ops++;
            if (c->visible) st.visEvict++;   // [GOV-FIDELITY] A2
        }
        if (st.evictProt) st.stageActed = 4;
    }

    return st;
}

// ======================================================================
// [AVDEMAND] F2 of Muddy's fix (lane-GUI 2026-12-20; owner ruling "avatar demand owns room, textures give in distance
// bands"; policy + its tests: engine/tex_band_policy.h). PIN_RENDER: processQueue's governor block, once per driver
// reading while the avDemand latch is armed and the reading carries demand, never while quiesced. No new lock: the
// render-thread maps shedPass reads, and m_resolutionMutex taken shared exactly as shedPass takes it (released before
// any drop). Mip drops never mint a pool block (s_govMintAllowance is 0 outside the normal pass), so a band can only
// lower the device figure the mesh atlas is waiting on.
// ======================================================================
bool TextureManager::avDemandPass(uint64_t frameNumber, const VramGovernor& gov, bool shedRan) {
    // The aim: what `used` must lose for the refused pool's next growth to bind, plus one block.
    float limit = 0.0f;
    if (m_resourceManager) {
        if (m_govAtlasRefIdxLast > 0) limit = m_resourceManager->atlasGrowLimitMB(gov.budgetMB, true);
        if (m_govAtlasRefVtxLast > 0) {
            const float lv = m_resourceManager->atlasGrowLimitMB(gov.budgetMB, false);
            limit = (m_govAtlasRefIdxLast > 0) ? std::min(limit, lv) : lv;
        }
    }
    const float aim = texband::aimMB(gov.usedMB, limit);
    const float poolPre = m_resourceManager ? m_resourceManager->getImagePoolUsedMB() : 0.0f;
    bool ran = false;
    // B0, every demand reading: the existing off-frustum stages (1 / 2 / 2b on off-frustum residents only; nothing
    // visible or protected is moved). Skipped when the normal or the refuse pass already ran on this reading.
    uint32_t b0Ops = 0; float b0SlackMB = 0.0f, b0BlockMB = 0.0f;
    if (!shedRan) {
        const ShedStats s = shedPass(frameNumber, aim, /*allowProtected*/ false, /*offFrustumOnly*/ true);
        b0Ops = s.downOff + s.evictOff + s.relocOff + s.floorOff;
        b0SlackMB = s.freedSlackMB; b0BlockMB = s.freedMB;
        if (b0Ops) {
            m_govShedFrame = frameNumber; m_govPassesTotal++; m_govLastStats = s;
            m_govEvictions += s.evictOff + s.evictProt; m_govDowngrades += s.downOff + s.downIn;
            m_govVisDownTotal += s.visDown; m_govVisEvictTotal += s.visEvict;
            ran = true;
        }
        m_avdDropsCum[0] += b0Ops; m_avdFreedCumMB[0] += b0SlackMB;
    }
    // The open band (B1..B3): one-mip drops, farthest first.
    const uint8_t band = m_avdBand;
    const bool banded = band >= texband::kB1Far && band <= texband::kB3MedClose;
    uint32_t drops = 0, left = 0, unkeyed = 0, never = 0; float bandMB = 0.0f;
    if (banded) {
        avDemandBandStage(frameNumber, band, aim, drops, bandMB, left, unkeyed, never);
        m_avdDropsCum[band] += drops; m_avdFreedCumMB[band] += bandMB; m_avdNeverCum += never;
        if (drops) { m_govShedFrame = frameNumber; ran = true; }
    } else if (band == texband::kB0) {
        left = (shedRan || b0Ops) ? 1u : 0u;   // a B0 reading that shed nothing has nothing left above its floor
    }
    const uint32_t readingNo = m_avdBandReadings + 1;
    texband::BandState bs{m_avdBand, m_avdBandReadings};
    const bool opened = texband::afterReading(bs, left);
    m_avdBand = bs.band; m_avdBandReadings = bs.readings;
    const float poolDelta = (m_resourceManager ? m_resourceManager->getImagePoolUsedMB() : 0.0f) - poolPre;
    // EVERY SHED PRINTS ITS BAND (Envy's condition): B0's line on each reading it ran, the open band's on each reading.
    if (!shedRan)
        std::printf("[AVDEMAND] f=%llu band=B0 n=%u freedMB=%.1f heldAv=%u refusedCum=%llu demand=1 aimMB=%.0f used=%.0f"
                    " limit=%.0f blockMB=%.1f poolDeltaMB=%.1f open=%s cumN=%llu cumMB=%.1f\n",
                    (unsigned long long)frameNumber, b0Ops, b0SlackMB, m_avdHeldAv, (unsigned long long)m_govAtlasRefCumSeen,
                    aim, gov.usedMB, limit, b0BlockMB, poolDelta, texband::bandName(band),
                    (unsigned long long)m_avdDropsCum[0], m_avdFreedCumMB[0]);
    if (banded)
        std::printf("[AVDEMAND] f=%llu band=%s n=%u freedMB=%.1f heldAv=%u refusedCum=%llu demand=1 aimMB=%.0f used=%.0f"
                    " left=%u reading=%u unkeyed=%u never=%u neverCum=%llu poolDeltaMB=%.1f cumN=%llu cumMB=%.1f\n",
                    (unsigned long long)frameNumber, texband::bandName(band), drops, bandMB, m_avdHeldAv,
                    (unsigned long long)m_govAtlasRefCumSeen, aim, gov.usedMB, left, readingNo, unkeyed, never,
                    (unsigned long long)m_avdNeverCum, poolDelta, (unsigned long long)m_avdDropsCum[band], m_avdFreedCumMB[band]);
    if (shedRan && !banded)
        std::printf("[AVDEMAND] f=%llu band=%s n=0 freedMB=0.0 heldAv=%u refusedCum=%llu demand=1 shedRan=1\n",
                    (unsigned long long)frameNumber, texband::bandName(band), m_avdHeldAv, (unsigned long long)m_govAtlasRefCumSeen);
    if (opened) {
        std::printf("[AVDEMAND] band-open f=%llu from=%s to=%s why=%s readings=%u\n", (unsigned long long)frameNumber,
                    texband::bandName(band), texband::bandName(m_avdBand), left == 0 ? "nothing_left" : "readings", readingNo);
        if (m_avdBand == texband::kExhausted)   // F3's trigger witness (F3 is not built: owner, only after the bands run out)
            std::printf("[AVDEMAND] bands-exhausted f=%llu episode=%u heldAv=%u refusedCum=%llu cumN=B0:%llu,B1:%llu,B2:%llu,B3:%llu"
                        " cumMB=B0:%.0f,B1:%.0f,B2:%.0f,B3:%.0f neverCum=%llu\n", (unsigned long long)frameNumber, m_avdEpisodes,
                        m_avdHeldAv, (unsigned long long)m_govAtlasRefCumSeen,
                        (unsigned long long)m_avdDropsCum[0], (unsigned long long)m_avdDropsCum[1],
                        (unsigned long long)m_avdDropsCum[2], (unsigned long long)m_avdDropsCum[3],
                        m_avdFreedCumMB[0], m_avdFreedCumMB[1], m_avdFreedCumMB[2], m_avdFreedCumMB[3],
                        (unsigned long long)m_avdNeverCum);
    }
    std::fflush(stdout);
    return ran;
}

void TextureManager::avDemandBandStage(uint64_t frameNumber, uint8_t band, float aimMB, uint32_t& drops, float& freedMB,
                                       uint32_t& left, uint32_t& unkeyed, uint32_t& never) {
    drops = left = unkeyed = never = 0; freedMB = 0.0f;
    constexpr float MBf = 1024.0f * 1024.0f;
    const uint64_t cooldown = texUpgradeCooldownFrames();
    struct C { TexUUID id; TextureHandle h; float distSq; uint64_t frustum, landed; TextureResidencyInfoC info; };
    std::vector<C> cs;
    std::vector<TextureHandle> hs;
    cs.reserve(m_textureMap.size()); hs.reserve(m_textureMap.size());
    for (const auto& kv : m_textureMap) {
        if (m_pinnedUUIDs.count(kv.first) || m_bakeUUIDs.count(kv.first)) continue;   // NEVER: pinned (HUD / system), bakes
        C c; c.id = kv.first; c.h = kv.second; c.info = TextureResidencyInfoC{};
        auto ff = m_textureFrustumFrame.find(kv.first); c.frustum = ff != m_textureFrustumFrame.end() ? ff->second : 0;
        auto uf = m_textureUploadFrame.find(kv.first);  c.landed = uf != m_textureUploadFrame.end() ? uf->second : 0;
        auto ds = m_textureDistSq.find(kv.first);       c.distSq = ds != m_textureDistSq.end() ? ds->second.dsq : 1.0e12f;
        cs.push_back(c); hs.push_back(kv.second);
    }
    if (cs.empty()) return;
    {
        std::vector<TextureResidencyInfoC> infos(cs.size());
        Renderer_TextureResidencyInfo(hs.data(), static_cast<uint32_t>(hs.size()), infos.data());
        for (size_t i = 0; i < cs.size(); i++) cs[i].info = infos[i];
    }
    // In-frustum = shedPass's union: the Haskell frustum stamp, the committed static-draw stamp, the committed
    // skinned-draw stamp (each with its own opt-out), inside the same 60-frame window.
    auto visible = [&](const C& c) {
        if (c.frustum != 0 && (frameNumber - c.frustum) <= VRAM_SHED_VISIBLE_WINDOW) return true;
        if (!ResourceManager::govDrawnStampEnabled()) return false;
        if (c.info.drawnValid && c.info.drawnAge <= VRAM_SHED_VISIBLE_WINDOW) return true;
        return ResourceManager::govSkinStampEnabled() && c.info.skinValid && c.info.skinAge <= VRAM_SHED_VISIBLE_WINDOW;
    };
    auto maxDim = [](uint32_t w, uint32_t h) { return w > h ? w : h; };
    std::vector<C*> v;
    {
        std::shared_lock<std::shared_mutex> rlk(m_resolutionMutex);
        for (auto& c : cs) {
            if (!c.info.valid || c.info.block < 0 || !visible(c)) continue;
            if (c.distSq >= texband::kNoDistSq) { ++unkeyed; continue; }   // no distance key: NEVER (it may be close)
            if (texband::bandOf(c.distSq) != band) continue;
            if (!texband::canDrop(band, maxDim(c.info.width, c.info.height), c.info.mipLevels)) continue;
            if ((frameNumber - c.landed) <= VRAM_SHED_FRESH_FRAMES) continue;   // fresh
            auto dg = m_textureDowngradeFrame.find(c.id);
            if (cooldown > 0 && dg != m_textureDowngradeFrame.end() && frameNumber < dg->second + cooldown) continue;   // cooling
            v.push_back(&c);
        }
    }
    std::sort(v.begin(), v.end(), [](const C* a, const C* b) {   // farthest first, largest bytes as the tiebreak
        if (a->distSq != b->distSq) return a->distSq > b->distSq;
        return a->info.bytes > b->info.bytes;
    });
    left = static_cast<uint32_t>(v.size());
    for (C* c : v) {
        if (drops >= VRAM_SHED_MAX_DOWN_IN || freedMB >= aimMB) break;
        const TextureHandle nh = Renderer_DowngradeTextureMips(c->h, 1, govDownAvoid(-1));
        if (nh == INVALID_TEXTURE) continue;   // no slack to land in (no mint): the texture keeps its tier
        const uint32_t nw = c->info.width  >> 1 ? c->info.width  >> 1 : 1u;
        const uint32_t nhh = c->info.height >> 1 ? c->info.height >> 1 : 1u;
        applyMipDrop(c->id, c->h, nh, nw, nhh, frameNumber, frameNumber, true);   // full re-fit damper, as stage 3
        freedMB += (float)c->info.bytes * 0.75f / MBf;
        ++drops;
        // The NEVER witness, recounted from raw thresholds (not bandOf): < 8 m or no key. 0 by construction.
        if (c->distSq < texband::kNearM * texband::kNearM || c->distSq >= texband::kNoDistSq) ++never;
        if (!texband::canDrop(band, maxDim(nw, nhh), c->info.mipLevels - 1) && left) --left;   // reached its floor
    }
}

// Sprite admission uses the current UUID ownership map, not the deferred GPU pool.
// THREAD SAFETY (this and publishedTextureHandles): the caller is the ENGINE thread (prepareSprites inside
// endFrameBody), while processQueue / processDowngradeQueue / evictResident / applyMipDrop write m_textureMap
// WITHOUT m_lookupMutex (audit C-1). The read is safe only because every writer is reached through a
// renderer_api export that calls callerMutationBarrier() first, which joins the in-flight engine job; the
// job is kicked only in endFrame. ANY NEW m_textureMap WRITER EXPORT MUST CALL callerMutationBarrier FIRST.
// Do NOT add m_lookupMutex to the writers instead (audit C-2: ABBA vs clearAll). Paper 09baaac4, 2026-11-16.
bool TextureManager::isPublishedTextureHandle(TextureHandle handle) const {
    if (handle == INVALID_TEXTURE) return false;
    std::shared_lock<std::shared_mutex> lock(m_lookupMutex);
    for (const auto& entry : m_textureMap)
        if (entry.second == handle) return true;
    return false;
}

// [C1] One lock + one map pass for a batch; answers identical to isPublishedTextureHandle per handle.
// Engine-thread reader: safe only by the callerMutationBarrier contract above (new writer exports MUST call it).
void TextureManager::publishedTextureHandles(const TextureHandle* handles, size_t n, bool* out) const {
    for (size_t i = 0; i < n; ++i) out[i] = false;
    if (n > kPublishedBatchMax) {   // defined fallback: today's per-handle walk, never a skip
        for (size_t i = 0; i < n; ++i) out[i] = isPublishedTextureHandle(handles[i]);
        return;
    }
    std::pair<TextureHandle, uint32_t> q[kPublishedBatchMax];   // (handle, index), sorted by handle
    size_t m = 0;
    for (size_t i = 0; i < n; ++i)
        if (handles[i] != INVALID_TEXTURE) q[m++] = {handles[i], (uint32_t)i};
    if (m == 0) return;
    std::sort(q, q + m);
    size_t left = m;   // queries not yet answered; the pass stops once all are
    std::shared_lock<std::shared_mutex> lock(m_lookupMutex);
    for (const auto& entry : m_textureMap) {
        auto it = std::lower_bound(q, q + m, std::make_pair(entry.second, (uint32_t)0));
        for (; it != q + m && it->first == entry.second; ++it)
            if (!out[it->second]) { out[it->second] = true; --left; }
        if (left == 0) break;
    }
}

uint8_t TextureManager::uploadRoleMask(const uint8_t uuid[16]) {
    const auto id=toTexUUID(uuid);
    std::unique_lock<std::shared_mutex> lock(m_resolutionMutex);
    auto it=m_textureRoles.find(id);
    if(it!=m_textureRoles.end())return it->second.demanded;
    // Untracked uploads stay paired. Never discard an existing tracked demand.
    if(m_textureResolution.count(id)){++m_rolePairResident4396;return 3;}
    if(!TextureRolePlan::canTrackState(m_textureRoles.size(),m_textureResolution.size(),ROLE_STATE_CAP1176)){++m_rolePairCapacity4396;return 3;}
    return m_textureRoles.emplace(id,RoleState1176{}).first->second.demanded;
}
void TextureManager::demandNumericRole(const uint8_t uuid[16], bool allSizes) {
    static const uint8_t zero[16]={};if(!uuid || !std::memcmp(uuid,zero,16))return;
    const auto id=toTexUUID(uuid);
    std::unique_lock<std::shared_mutex> lock(m_resolutionMutex);
    auto it=m_textureRoles.find(id);
    if(it==m_textureRoles.end()) {
        if(!TextureRolePlan::canTrackState(m_textureRoles.size(),m_textureResolution.size(),ROLE_STATE_CAP1176)){++m_roleDemandRefused4396;return;} // untracked admissions are paired
        // RICH2 MAT1: first named as a map -> numeric role only; nothing declared a colour use.
        RoleState1176 s;s.demanded=2;s.allSizes=allSizes;
        if(m_textureResolution.count(id))s.resident=3;  // an untracked resident upload was paired
        m_textureRoles.emplace(id,s);
        return;
    }
    // Drop only an ASSUMED colour bit. A resident colour-only image then reads as role-
    // pending, is re-requested and replaced by ONE numeric image (was: a colour+numeric
    // pair whose sRGB colour copy the authored-map shaders never sample).
    auto& s=it->second;
    if(allSizes)s.allSizes=1;
    if(!s.colourExplicit && (s.demanded&1))++m_roleColourDropsMat1;
    s.demanded=s.colourExplicit ? uint8_t(s.demanded|2) : uint8_t((s.demanded&~1)|2);
}
bool TextureManager::wantsAllSizes(const uint8_t uuid[16]) const {
    std::shared_lock<std::shared_mutex> lock(m_resolutionMutex);
    const auto it=m_textureRoles.find(toTexUUID(uuid));
    return it!=m_textureRoles.end() && it->second.allSizes;
}
void TextureManager::demandColourRole(const uint8_t uuid[16]) {
    static const uint8_t zero[16]={};if(!uuid || !std::memcmp(uuid,zero,16))return;
    const auto id=toTexUUID(uuid);
    {   // Fast path (material create/update): already declared.
        std::shared_lock<std::shared_mutex> rlock(m_resolutionMutex);
        auto it=m_textureRoles.find(id);
        if(it!=m_textureRoles.end() && it->second.colourExplicit)return;
    }
    std::unique_lock<std::shared_mutex> lock(m_resolutionMutex);
    auto it=m_textureRoles.find(id);
    if(it==m_textureRoles.end()) {
        // No row = colour by default. Record the declared use while there is room, so a
        // later numeric demand on the same UUID keeps the pair instead of going numeric-only.
        if(!TextureRolePlan::canTrackState(m_textureRoles.size(),m_textureResolution.size(),ROLE_STATE_CAP1176))return;
        RoleState1176 s;s.colourExplicit=1;
        if(m_textureResolution.count(id))s.resident=3;
        m_textureRoles.emplace(id,s);
        return;
    }
    it->second.colourExplicit=1;
    if(!(it->second.demanded&1))++m_roleColourPromotionsMat1;
    it->second.demanded|=1;   // a numeric-only resident image becomes role-pending -> paired re-upload
}
TextureHandle TextureManager::lookupNumericTexture(const uint8_t uuid[16]) {
    demandNumericRole(uuid);
    const auto handle=lookupTexture(uuid);
    std::shared_lock<std::shared_mutex> lock(m_resolutionMutex);
    auto it=m_textureRoles.find(toTexUUID(uuid));
    return it==m_textureRoles.end() || (it->second.resident&2) ? handle : INVALID_TEXTURE;
}
// MATQ F-cut (lane-MAT 2026-10-29): lookupNumericTexture's last two steps, verbatim, with no
// demand. Same answer whenever a role row exists. With no row, demand would first add one
// (resident=3 only if m_textureResolution holds the uuid), so the two can differ only for a
// mapped image with neither row nor resolution record; the build counts any cut != live.
TextureHandle TextureManager::peekNumericTexture(const uint8_t uuid[16]) {
    const auto handle=lookupTexture(uuid);
    std::shared_lock<std::shared_mutex> lock(m_resolutionMutex);
    auto it=m_textureRoles.find(toTexUUID(uuid));
    return it==m_textureRoles.end() || (it->second.resident&2) ? handle : INVALID_TEXTURE;
}
int32_t TextureManager::roleUpgradeDiscard(const uint8_t uuid[16],int32_t requested,bool downgrade) const {
    if(downgrade)return requested;
    std::shared_lock<std::shared_mutex> lock(m_resolutionMutex);
    auto it=m_textureRoles.find(toTexUUID(uuid));
    if(it!=m_textureRoles.end() && it->second.resident &&
       (it->second.demanded&~it->second.resident))return std::min(requested,it->second.discard);
    return requested;
}
void TextureManager::demandNumericMaterial(const MaterialParams& p) {
    if(!p.isPBR)return;
    const TextureHandle hs[]={p.normalTexture,p.metallicRoughnessTexture,p.clearcoatTexture,
      p.clearcoatRoughnessTexture,p.clearcoatNormalTexture,p.transmissionTexture,p.thicknessTexture};
    // Owner-side immutable origin survives replacement until handle retirement.
    // No UUID-map scan and no lookup-lock re-entry from resource publication.
    if(!m_resourceManager)return;
    for(auto h:hs)if(h) {
        uint8_t uuid[16];
        if(m_resourceManager->textureRoleUUID1176(h,uuid))demandNumericRole(uuid);
    }
}
