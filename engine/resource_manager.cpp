#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "legacy_specular_contract.h"
#include "gpu_forensics.h"   // [GQWIT] step-0 marks on the chunked upload submits
#include "texture_atlas_material.h"
#include "scene_descriptor_budget.h"
#include "reflection_bindings.h"
#ifdef JOINT_NATIVE_RECORDER
#define JR_QUEUED_BARRIER jr::resourcePreludeBarrier
#else
#define JR_QUEUED_BARRIER vkCmdPipelineBarrier
#endif
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateDescriptorSetLayout jr::resourceCreateSetLayout
#define vkDestroyDescriptorSetLayout jr::resourceDestroySetLayout
#define vkCreatePipelineLayout jr::resourceCreatePipelineLayout
#define vkDestroyPipelineLayout jr::resourceDestroyPipelineLayout
#define vkCreateSampler jr::objectCreateSampler
#define vkDestroySampler jr::objectDestroySampler
#endif
#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/joint_ownership.h"
#define vkDestroyDescriptorPool jr::materialDestroyPool
#define vkResetDescriptorPool jr::materialResetPool
#endif
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateImage jr::objectCreateImage
#endif
#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/j7_shader.h"
#endif
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkCreateBuffer jr::objectCreateBuffer
#define JR_vkDestroyBuffer jr::objectDestroyBuffer
#define JR_vkDestroyImage jr::objectDestroyImage
#define JR_vkDestroyImageView jr::objectDestroyView
#define JR_vkCmdCopyBuffer jr::objectBufferCopy
#else
#define JR_vkCreateBuffer vkCreateBuffer
#define JR_vkDestroyBuffer vkDestroyBuffer
#define JR_vkDestroyImage vkDestroyImage
#define JR_vkDestroyImageView vkDestroyImageView
#define JR_vkCmdCopyBuffer vkCmdCopyBuffer
#endif
#include "tests/material_oracle/joint_transform.h"
#include "tests/material_oracle/joint_resource_prelude.h"
#include "tests/material_oracle/joint_recorder_vulkan.h"
#include "tests/material_oracle/joint_ownership.h"
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "resource_manager.h"
#include "bc7_encoder.h"   // M1b-1: full def needed (recordEncodeBatch, BC7EncodeItem)
#include "tam_bc7_cache.h" // TAM T2: bake decoded-cache (tee on encode, read on re-need)
#include "build_stamp.h"   // [LINEAGE] bghGitSha() for the init-time provenance line
#include "submit_census.h" // V1-f: aux vkQueueSubmit census (board 2026-08-10  4.1)
#include "txsplit.h"      // TXSPLIT: crTexCopyMs attribution instrument (2026-08-19, FREE)
#include "chunkasync.h"   // CHUNKASYNC: async chunk upload + bake-content oracle (rung 2b)
#include "vram_scale.h"    // VRAM auto-scale: the derived atlas sizes (2026-08-12)
#include "vram_governor.h" // [VRAM-GOV] the one device ceiling the atlas grow/shrink obey (2026-09-13)
#include "atlas_release_policy.h" // [ATLAS-P2] release-on-pressure rules (pure; QC selftest)
#include "atlas_va_policy.h"      // [ATLAS-VA-SHIPPED] VA reserve + growth budget test (pure; selftest)
#include "geo_budget_policy.h"    // [GEOBUDGET] VA reserve from the reproducible budget (Duet item 68, Rule 1; pure; selftest)
#include <atomic>                 // [ATLAS-SMALL] g_atlasSmall / g_atlasGrowTexHeadroomMB
#include <cstring>                // [ATLAS-SMALL] strcmp for the yield env, parsed as MeshEviction.hs parses it
/* [ATLAS-P2 lane M 10-03] release-on-pressure switches + witnesses, per pool (0 vertex, 1 index). The shrink / grow /
 * compact ticks run on the one engine lane (PIN_ENGINE), so these are single-threaded. */
static bool atlasEnvOn(const char* name) { const char* e=og_getenv(name); return !(e && e[0]=='0' && e[1]=='\0'); }
static bool atlasReleaseBurstOn()   { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_RELEASE_BURST"); return on; }
static bool atlasCompactOnShedOn()  { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_COMPACT_ON_SHED"); return on; }
static bool atlasIndexFloorOn()     { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_INDEX_FLOOR"); return on; }
/* [F4 lane-GUI 12-20, Muddy's] Index is never carved below its initial commit (idle or shed), and a quarantined-chunk
 * recommit uses the governor's texture floor as headroom on every card. Both default ON; "0" opts out. */
static bool atlasIndexKeepInitialOn()   { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_INDEX_KEEP_INITIAL"); return on; }
static bool atlasRecommitGovFloorOn()   { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_RECOMMIT_GOVFLOOR"); return on; }
static bool atlasRecommitOnFullOn() { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_RECOMMIT_ON_FULL"); return on; }
/* [ATLAS-P2c lane M 10-03, Envy 08:2x] the release burst needs the dedicated sparse queue + semaphore (card 1b): more
 * unbinds per tick on the GRAPHICS queue are ruled out (owner-box present-stall train on the release cycle). Until that
 * queue exists this returns false and the shrink lane keeps today's unbind rate exactly. */
static bool atlasSparseOwnQueue() { return false; }
/* [ATLAS-1b(b) lane M 10-03, Envy 08:3x] unbind HOLD during load / arrival unless over budget. */
static bool atlasUnbindHoldOn() { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_UNBIND_HOLD"); return on; }
/* [IDXKEEP lane-CLOUD 10-25] the Index pool keeps one chunk while loading (atlas_release::index_load_keep). Default ON. */
static bool atlasIndexLoadKeepOn() { static const bool on=atlasEnvOn("OPENGIRL_ATLAS_INDEX_LOAD_KEEP"); return on; }
static uint64_t g_idxKeepLines=0, g_idxKeepTicks=0, g_idxKeepCarveTicks=0;   /* [IDX-KEEP] witness counters (engine lane) */
static uint64_t g_atlasArrivalFrame=0;                 /* last shrink tick that saw an arrival quiesce */
static bool     g_atlasHolding=false;
static uint64_t g_atlasHoldSince=0, g_atlasHoldMaxFrames=0, g_atlasHoldEvents=0, g_atlasHoldTicks=0;
static uint64_t g_atlasBurstSubmits[2]={0,0}, g_atlasBurstDone[2]={0,0}, g_atlasBurstCarves[2]={0,0};
static uint64_t g_atlasLiveInUnbound[2]={0,0}, g_atlasCompactShedPasses[2]={0,0}, g_atlasRecommitOnFull[2]={0,0};
static uint64_t g_atlasLastFullSeen[2]={0,0};
static uint64_t g_atlasBurstDemandCarves[2]={0,0}, g_atlasBurstDemandDone[2]={0,0};   /* [ATLAS-P2b] texture-demand witness */
/* [ATLAS-SMALL lane-PUMP 10-19] the small-card class and the H rule's growth headroom, decided ONCE in initAtlasBuffers (after
 * vramscale::detect; atlas_va_policy.h). growAtlasIfNeeded reads the headroom; Renderer_GetVramScale publishes the class as
 * flags bit 0x40 for the Haskell eviction's pause-yield. Written at init, read afterwards: atomics only for the cross-thread read. */
static std::atomic<bool>     g_atlasSmall{false};
static std::atomic<uint64_t> g_atlasGrowTexHeadroomMB{0};   /* 0 = growAtlasIfNeeded's default max(512 MB, budget/4) */
bool ResourceManager::atlasSmallClass() { return g_atlasSmall.load(std::memory_order_acquire); }
/* [GOV-YARDSTICK lane-CLOUD FIX12] every budget-refused atlas growth (counted on every refusal, not on the throttled
 * print), per pool (0 vertex, 1 index); a refused STEP-A recommit counts like a refused append. FREE: relaxed monotonic
 * counters that publish no other data. The texture governor (render thread) prints the delta per driver reading as a
 * witness, never as demand (Amendment 3 deleted item 2); the atlas side never calls TextureManager (lock audit P2). */
static std::atomic<uint64_t> g_atlasGrowRefusedCum[2];   // static storage: zero-initialised
uint64_t ResourceManager::atlasGrowRefusedCum() const { return atlasGrowRefusedCum(false) + atlasGrowRefusedCum(true); }
uint64_t ResourceManager::atlasGrowRefusedCum(bool index) const { return g_atlasGrowRefusedCum[index?1:0].load(std::memory_order_relaxed); }
static double   g_atlasReleaseSubmitMsMax[2]={0.0,0.0};
/* [ATLAS-P1 lane M 10-03] compaction witnesses, per pool (0 vertex, 1 index); the compact tick is single-threaded. */
static uint64_t g_atlasSliverSkips[2] = {0, 0};
static uint64_t g_atlasWastedPasses[2] = {0, 0};
#include <chrono>          // [ATLAS-SHRINK] once-per-10 s skipped-reason witness
#include "mesh_create_profile.h" // R47 Stage-1 sub-cost instrument (2026-08-18)
#include "engthr_wait.h"         // [ENGTHR-WAIT] long-wait line (2026-12-13)
#include "uv_transform_matrix.h" // exact CPU-packed legacy/KHR UV affine matrices
#include "pbr_ior.h"       // KHR_materials_ior deferred F0/material-flag packing
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */

#include <cmath>
#include <cstddef>   // [TEXANIM] offsetof(MaterialUBOData, ...)
#include <cstdio>
#include <cstdlib>   // BoxName-hardening BUG-1: std::getenv for the graceful-buffer flag
#include <cstring>
#include <algorithm>
#include <vector>
#include <unordered_set>   // atlas relocation: pending-upload exclusion set

// BoxName-hardening BUG-1 (VRAM out-of-device-memory soft landing): when enabled, the
// per-frame MESH buffer upload path (createBuffer staging + the unbounded poolAllocate
// 32MB-block fallback) returns INVALID_BUFFER on an OOM-class allocation failure instead
// of abort()ing the whole viewer. Default ON (opt-OUT) per the ship-default-ON rule;
// set OPENGIRL_VRAM_GRACEFUL_BUFFER=0 to restore the prior abort() behavior (the known
// state). Every fresh mesh-buffer-handle consumer already tolerates handle 0
// (engine create/swap impls guard vb==0/ib==0; the draw path skips !vb||!ib), so a
// skipped mesh upload becomes a dropped draw that retries, never a crash -- PROVIDED the
// failure currency is a LITERAL INVALID_BUFFER with full bookkeeping unwind (never a live
// handle wrapping a dataless buffer), which the createBuffer unwind below guarantees.
static bool gracefulBufferAlloc() {
    static int cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_VRAM_GRACEFUL_BUFFER");
        // Default OFF (opt-IN via =1). Flipping it ON exposed an UNGUARDED null-buffer
        // path in the dense cross-region TP-load (AV "reading 0x0" right after
        // [TP-CPP] complete, 2026-06-14 isolation-confirmed): a true VRAM-OOM returns
        // INVALID_BUFFER(0) which some downstream consumer derefs. Stays opt-in until
        // ALL createBuffer-result consumers are 0-guarded; THEN flip to default-ON
        // per the ship-default-ON rule. (The selectLODBuffers null-guard fix A is the
        // separate, validated cold-load crash fix and ships default-ON.)
        cached = (e && e[0] == '1') ? 1 : 0;
    }
    return cached != 0;
}
static inline bool resIsOOM(VkResult r) {
    return r == VK_ERROR_OUT_OF_DEVICE_MEMORY || r == VK_ERROR_OUT_OF_HOST_MEMORY;
}

// ===========================================================================
// R47 Stage-1 instrument + Fix-B mesh staging pool (2026-08-18)
// _STAGINGPOOL_PREREG_2026-08-18.md
// ===========================================================================

// Thread-local sub-cost accumulator (declared extern in mesh_create_profile.h).
thread_local MeshCreateProfile g_meshCreateProfile{};

// Single QPC millisecond clock definition (windows.h already transitively
// included -- QueryPerformanceCounter is used elsewhere in this TU).
double mcpNowMs() {
    static LARGE_INTEGER freq = []() { LARGE_INTEGER f; QueryPerformanceFrequency(&f); return f; }();
    LARGE_INTEGER c;
    QueryPerformanceCounter(&c);
    return static_cast<double>(c.QuadPart) * 1000.0 / static_cast<double>(freq.QuadPart);
}

// OPENGIRL_STAGING_POOL: default ON (opt-OUT per ship-default-on). =0 disables
// the pool -> every mesh staging buffer is freshly allocated + destroyed exactly
// as before (the A/B control arm; also the safety kill switch).
bool ResourceManager::meshStagingPoolEnabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_STAGING_POOL");
        cached = (e && e[0] == '0') ? 0 : 1;   // default ON
    }
    return cached != 0;
}

// Power-of-two bucket capacity for a request. Min 64KB (the small tail-spiking
// meshes are 5-14KB; bucketing them together is where the reuse lives). 0 =>
// oversize (> 64MB): not pooled, allocated exact, destroyed on release. Big
// meshes are rare and decode-bound (Fix A territory); leaving them unpooled
// keeps retention bounded.
uint32_t ResourceManager::meshStagingBucket(uint32_t size) {
    static constexpr uint32_t kMinBucket = 64u * 1024u;
    static constexpr uint32_t kMaxBucket = 64u * 1024u * 1024u;
    if (size == 0) return kMinBucket;
    if (size > kMaxBucket) return 0;   // oversize sentinel
    uint32_t cap = kMinBucket;
    while (cap < size) cap <<= 1;       // next power of two >= size, >= 64KB
    return cap;
}

// Acquire a HOST_VISIBLE|HOST_COHERENT transfer-src staging buffer of at least
// `size` bytes. Serves from the free-list when possible (wasPooled=true, no
// vkAllocateMemory); otherwise allocates a fresh one at the bucket capacity
// (wasPooled=false). Returns VK_SUCCESS, or the OOM VkResult of tryCreateVkBuffer.
// SAFETY: every buffer on the free-list was returned AFTER a vkQueueWaitIdle
// (processPendingAtlasCopies), so its prior upload is complete -- reuse is safe
// with no fence. The LEAF _meshStagingPoolMutex guards only the vector.
VkResult ResourceManager::meshStagingAcquire(uint32_t size, VkBuffer& buffer,
                                             VkDeviceMemory& memory,
                                             uint32_t& capacity, bool& wasPooled) {
    buffer = VK_NULL_HANDLE;
    memory = VK_NULL_HANDLE;
    capacity = 0;
    wasPooled = false;

    // bucket != 0 <=> this buffer is poolable (pool ON, and size within the top bucket).
    // When the pool is OFF or the mesh is oversize, bucket==0 => allocate the EXACT `size`
    // and never pool it -- byte-identical to the pre-pool master path (the A/B control arm).
    const uint32_t bucket = meshStagingPoolEnabled() ? meshStagingBucket(size) : 0u;
    const uint32_t allocSize = (bucket == 0) ? size : bucket;

    if (bucket != 0) {
        // Best-fit over the free-list: smallest capacity >= size. n is small
        // (bounded by peak concurrent checkout of one frame's arrivals).
        std::lock_guard<std::mutex> lk(_meshStagingPoolMutex);
        int best = -1;
        for (size_t i = 0; i < _meshStagingFree.size(); ++i) {
            if (_meshStagingFree[i].capacity >= size &&
                (best < 0 || _meshStagingFree[i].capacity < _meshStagingFree[best].capacity)) {
                best = static_cast<int>(i);
            }
        }
        if (best >= 0) {
            MeshStagingBuf b = _meshStagingFree[static_cast<size_t>(best)];
            _meshStagingFree[static_cast<size_t>(best)] = _meshStagingFree.back();
            _meshStagingFree.pop_back();
            if (_meshStagingPoolBytes >= b.capacity) _meshStagingPoolBytes -= b.capacity;
            _meshStagingHits++;
            buffer = b.buffer; memory = b.memory; capacity = b.capacity;
            wasPooled = true;
            return VK_SUCCESS;
        }
    }

    // Miss (or pool disabled, or oversize): pay a real vkAllocateMemory.
    VkResult r = _ctx->tryCreateVkBuffer(allocSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
        buffer, memory);
    if (r == VK_SUCCESS) {
        capacity = (bucket == 0) ? 0 : allocSize;   // cap 0 => oversize/pool-off, never pooled on release
        if (bucket != 0) {   // a true pool MISS (poolable size, no free-list fit). Pool OFF takes NO lock.
            std::lock_guard<std::mutex> lk(_meshStagingPoolMutex);
            _meshStagingMisses++;
        }
    }
    return r;
}

// Return a staging buffer whose upload has completed (called from
// processPendingAtlasCopies, post-vkQueueWaitIdle). Pools it when the pool is
// enabled, it is bucket-sized (capacity != 0), and total retained free bytes
// stay under OPENGIRL_MESH_STAGING_POOL_MB (default 256). Otherwise destroys it.
void ResourceManager::meshStagingRelease(VkBuffer buffer, VkDeviceMemory memory,
                                         uint32_t capacity) {
    if (buffer == VK_NULL_HANDLE) return;
    static const VkDeviceSize sPoolCapBytes = []() -> VkDeviceSize {
        const char* e = og_getenv("OPENGIRL_MESH_STAGING_POOL_MB");
        long mb = e ? atol(e) : 256;
        if (mb < 0) mb = 0;
        return static_cast<VkDeviceSize>(mb) * 1024ull * 1024ull;
    }();

    if (meshStagingPoolEnabled() && capacity != 0) {
        bool pooled = false;
        {
            std::lock_guard<std::mutex> lk(_meshStagingPoolMutex);
            if (_meshStagingPoolBytes + capacity <= sPoolCapBytes) {
                _meshStagingFree.push_back({buffer, memory, capacity});
                _meshStagingPoolBytes += capacity;
                _meshStagingReturned++;
                pooled = true;
            } else {
                _meshStagingDestroyed++;
            }
        }
        if (pooled) return;   // Vulkan destroy happens OUTSIDE the lock, below, only if not pooled
    }
    // Not pooled: destroy (over cap, oversize, or pool disabled). No lock held.
    // (capacity==0 => pool-off/oversize => this is the byte-identical master destroy path.)
    JR_vkDestroyBuffer(_ctx->device, buffer, nullptr);
    vkFreeMemory(_ctx->device, memory, nullptr);
}

// Destroy all retained free-list buffers. Called from cleanup() and must also be
// called before device teardown/recreation (a pooled VkBuffer is device-bound).
void ResourceManager::cleanupMeshStagingPool() {
    std::vector<MeshStagingBuf> toFree;
    {
        std::lock_guard<std::mutex> lk(_meshStagingPoolMutex);
        toFree.swap(_meshStagingFree);
        _meshStagingPoolBytes = 0;
    }
    for (auto& b : toFree) {
        if (b.buffer != VK_NULL_HANDLE) JR_vkDestroyBuffer(_ctx->device, b.buffer, nullptr);
        if (b.memory != VK_NULL_HANDLE) vkFreeMemory(_ctx->device, b.memory, nullptr);
    }
}

// Leak-fix (2026-06-25) Step 1 — host-atlas spill toggle. When the device atlas
// is full, createBuffer spills the cold-load mesh/LOD buffer into the BOUNDED,
// free-listed, evictable host atlas (HOST_VISIBLE + persistently mapped =>
// direct memcpy, no staging) instead of the unbounded 32MB bump pool. This is
// the primary leak fix: a host-backed suballoc is isAtlasSuballoc=true => it
// frees per-mesh via destroyBuffer->hostAtlasFree and is evictable via
// evictWarmOldest, so leaving a region actually reclaims memory.
// Default ON (opt-OUT per the ship-default-ON rule); set OPENGIRL_HOST_SPILL=0
// to restore the prior straight-to-bump-pool behavior. Cached like
// gracefulBufferAlloc().
static bool spillToHostAtlas() {
    static int cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_HOST_SPILL");
        // Opt-OUT: only an explicit "0" disables. Anything else (incl. unset)
        // keeps the spill ON.
        cached = (e && e[0] == '0') ? 0 : 1;
    }
    return cached != 0;
}

// COMMIT-2 (warm-tier async rework): device-atlas promote-RESERVE hit counter —
// incremented when a promote alloc fell through the normal region and was served
// from the reserve. Read by the [TAM-WARM-TIER] telemetry in mesh_cache.cpp via
// an extern. File-scope (external linkage) so the other TU can see it.
std::atomic<uint64_t> g_tier_reserve_hits{0};

// BUG-A2-005 legacy defense: serialize descriptor writes while parallel mode
// is enabled. Caller material updates now funnel through the engine-thread
// queue, but immediate internal ResourceManager paths retain this guard until
// Step 5 completes and audits all pool/descriptor ownership under true overlap.
extern bool g_rendererParallelMode;
static std::mutex g_descriptorWriteMutex;

// ---------------------------------------------------------------------------
// Init / Cleanup
// ---------------------------------------------------------------------------

void ResourceManager::init(VulkanContext* ctx) {
    _ctx = ctx;
    initDescriptorSetLayouts();
    initDefaultTextures();
    initSceneUBO();
    initLightSSBO();
    initTransformSSBO();
    initJointSSBO();
    initJointOffsetSSBO();
    initInvBindSSBO();        // OPENGIRL_GPU_SKIN_SPLIT (binding 10)
    initInvBindOffsetSSBO();  // OPENGIRL_GPU_SKIN_SPLIT (binding 11)
    initUuidHashSSBO();  // v2 Phase 2A.2
    initXmatSSBOs();     // [SKMERGE-XMAT]
    initHoverPixelCounterSSBO();  // v2 Phase 2A.4
    initHoverSetSSBO();           // 2026-09-13 whole-avatar hover set
    initIndirectBuffer();
    initDescriptorPool();
    initStagingPool();
    initUBOPool();
    initAtlasBuffers();
    initHostAtlasBuffers();   // Session-42 TAM Warm-tier S2 (must follow initAtlasBuffers)
    initBC7BlockBuffers();    // M1b-1: per-frame DEVICE_LOCAL BC7 block scratch buffers
    initBC7ReadbackBuffers(); // TAM T2: HOST_VISIBLE mirrors for the bake write tee
    initChunkTimeline();      // CHUNKASYNC rung 2b: async chunk-upload timeline
}

/* =====================================================================
 * CHUNKASYNC (2026-08-19, R73 / TXSPLIT rung 2b) — the timeline + its gate
 * =====================================================================
 * Replaces the per-chunk synchronous vkWaitForFences at flushPendingUploadsChunked
 * with a monotonic TIMELINE semaphore. Why a timeline and not the per-chunk
 * VkFences that were already there: the completion signal has to be readable from
 * hs-render (the staging-pool recycle and the readback drain both live there),
 * and a per-chunk fence would then be destroyed by the engine thread while the
 * render thread might be waiting on it. A timeline is created once, destroyed
 * once at shutdown, and vkWaitSemaphores/vkGetSemaphoreCounterValue require no
 * external synchronisation — the lifetime race simply does not exist.
 * -------------------------------------------------------------------- */
void ResourceManager::initChunkTimeline() {
#ifdef JOINT_NATIVE_RECORDER
    jr::ResourcePreludeScope chunkTimelineScope(4);
#endif
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _chunkTimelineTarget[i].store(0, std::memory_order_relaxed);
        _bc7BlockUsed[i] = 0;
    }
    _chunkAsyncLive = false;
    if (!chunkasync::wanted()) {
        fprintf(stdout, "[CHUNKASYNC] OFF (OPENGIRL_CHUNK_ASYNC=0) — per-chunk fence waits retained\n");
        fflush(stdout);
        txsplit::setAsyncLive(false);
        return;
    }
    if (!_ctx || !_ctx->timelineSemaphoreEnabled) {
        fprintf(stdout, "[CHUNKASYNC] AUTO-OFF — device did not enable timelineSemaphore; "
                        "per-chunk fence waits retained\n");
        fflush(stdout);
        txsplit::setAsyncLive(false);
        return;
    }
    VkSemaphoreTypeCreateInfo tci = {};
    tci.sType = VK_STRUCTURE_TYPE_SEMAPHORE_TYPE_CREATE_INFO;
    tci.semaphoreType = VK_SEMAPHORE_TYPE_TIMELINE;
    tci.initialValue = 0;
    VkSemaphoreCreateInfo sci = {};
    sci.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
    sci.pNext = &tci;
    const auto createResult=vkCreateSemaphore(_ctx->device, &sci, nullptr, &_chunkTimeline);
#ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeTimeline(_chunkTimeline,&sci,createResult);
#endif
    if (createResult != VK_SUCCESS) {
        _chunkTimeline = VK_NULL_HANDLE;
        fprintf(stdout, "[CHUNKASYNC] AUTO-OFF — vkCreateSemaphore(TIMELINE) failed\n");
        fflush(stdout);
        txsplit::setAsyncLive(false);
        return;
    }
    _chunkTimelineNext = 0;
    _chunkAsyncLive = true;
    txsplit::setAsyncLive(true);
    fprintf(stdout, "[CHUNKASYNC] ON — chunk uploads submit without a per-chunk CPU fence wait "
                    "(chunk size + per-chunk submit UNCHANGED: the 2026-06-10 TDR packet bound)%s\n",
            chunkasync::sabotage() ? "  ** SABOTAGE ARMED: per-chunk block-cursor reset restored **" : "");
    fflush(stdout);
}

void ResourceManager::cleanupChunkTimeline() {
    /* Shutdown: the device has been idled by the caller's teardown path, so every
     * outstanding chunk command buffer is complete. Free them all unconditionally
     * (a check-not-wait drain here could leak the pool's buffers at exit). */
    for (auto& e : _chunkRetire) {
        if (e.cmd != VK_NULL_HANDLE)
            vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &e.cmd);
    }
    _chunkRetire.clear();
    if (_chunkTimeline != VK_NULL_HANDLE) {
#ifdef JOINT_NATIVE_RECORDER
        jr::resourceQueuedClose(2,jr::bits(_chunkTimeline));
#endif
        vkDestroySemaphore(_ctx->device, _chunkTimeline, nullptr);
        _chunkTimeline = VK_NULL_HANDLE;
    }
    _chunkAsyncLive = false;
}

/* PIN_SEQ(chunk-retire). Entries are pushed in ascending timeline value, so a
 * front-to-back scan that stops at the first unreached value is exact. Nothing
 * here waits — that is the point; the completion is guaranteed elsewhere by
 * awaitChunkUploads(), and this is only reclaiming the command buffers. */
void ResourceManager::retireChunkUploads() {
    if (_chunkRetire.empty() || _chunkTimeline == VK_NULL_HANDLE) return;
    uint64_t done = 0;
    const auto queryResult=vkGetSemaphoreCounterValue(_ctx->device, _chunkTimeline, &done);
#ifdef JOINT_NATIVE_RECORDER
    jr::resourceQueuedCompletion(1,jr::bits(_chunkTimeline),done,queryResult);
#endif
    if (queryResult != VK_SUCCESS) return;
    size_t k = 0;
    while (k < _chunkRetire.size() && _chunkRetire[k].value <= done) {
        if (_chunkRetire[k].cmd != VK_NULL_HANDLE)
            vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &_chunkRetire[k].cmd);
        ++k;
    }
    if (k) _chunkRetire.erase(_chunkRetire.begin(), _chunkRetire.begin() + k);
}

/* PIN_RENDER. The guarantee the deleted fence used to provide for the CONSUMER
 * side: nothing recycles or frees a resource a chunk upload is still reading.
 * Steady state this is one vkGetSemaphoreCounterValue and an integer compare —
 * FRAMES_IN_FLIGHT frames have elapsed since the submit. Every real block is
 * counted into txcLateWaitN so "the stall relocated" is a measurable claim, not
 * an argument. */
void ResourceManager::awaitChunkUploads(int frameIndex) {
    if (!_chunkAsyncLive || _chunkTimeline == VK_NULL_HANDLE) return;
    if (frameIndex < 0) return;
    const uint32_t fi = static_cast<uint32_t>(frameIndex) % FRAMES_IN_FLIGHT;
    const uint64_t target = _chunkTimelineTarget[fi].load(std::memory_order_acquire);
    if (target == 0) return;
    uint64_t done = 0;
    const auto queryResult=vkGetSemaphoreCounterValue(_ctx->device, _chunkTimeline, &done);
#ifdef JOINT_NATIVE_RECORDER
    jr::resourceQueuedCompletion(1,jr::bits(_chunkTimeline),done,queryResult);
#endif
    if (queryResult == VK_SUCCESS && done >= target) {
        return;   // the common case, and it costs one query
    }
    const int64_t t0 = txsplit::enabled() ? txsplit::now() : 0;
    VkSemaphoreWaitInfo wi = {};
    wi.sType = VK_STRUCTURE_TYPE_SEMAPHORE_WAIT_INFO;
    wi.semaphoreCount = 1;
    wi.pSemaphores = &_chunkTimeline;
    wi.pValues = &target;
    // Same 10s bound the removed per-chunk wait carried, same meaning: a transfer
    // chunk that cannot finish in 10s means the device is hung/resetting.
    const VkResult wr = vkWaitSemaphores(_ctx->device, &wi, 10ull * 1000000000ull);
#ifdef JOINT_NATIVE_RECORDER
    jr::resourceQueuedCompletion(2,jr::bits(_chunkTimeline),target,wr);
#endif
    if (txsplit::enabled()) txsplit::addLateWait(t0, txsplit::now());
    if (wr == VK_ERROR_DEVICE_LOST || wr == VK_TIMEOUT) {
        _ctx->deviceLostSeen.store(true, std::memory_order_release);
        fprintf(stderr, "[DEVICE-LOST] chunk-upload timeline wait returned %d (slot %u target %llu)\n",
                (int)wr, fi, (unsigned long long)target);
        fflush(stderr);
    }
}

// M1b-1: per-frame DEVICE_LOCAL scratch buffers for BC7 compute output. Each is
// a STORAGE (compute write) + TRANSFER_SRC (copy → image) buffer. Always created
// (~16MB each); the BC7 path only uses them when an encoder is wired in.
void ResourceManager::initBC7BlockBuffers() {
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _ctx->createVkBuffer(
            BC7_BLOCK_BUFFER_BYTES,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
            _bc7BlockBuffers[i], _bc7BlockMemory[i]);
    }
}

void ResourceManager::cleanupBC7BlockBuffers() {
    VkDevice device = _ctx->device;
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        if (_bc7BlockBuffers[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _bc7BlockBuffers[i], nullptr);
            _bc7BlockBuffers[i] = VK_NULL_HANDLE;
        }
        if (_bc7BlockMemory[i] != VK_NULL_HANDLE) {
            vkFreeMemory(device, _bc7BlockMemory[i], nullptr);
            _bc7BlockMemory[i] = VK_NULL_HANDLE;
        }
    }
}

/* ---------------------------------------------------------------------------
 * TAM T2 WRITE TEE — HOST_VISIBLE mirrors of the block scratch.
 *
 * Created only when the tier is enabled, so the A/B control arm
 * (OPENGIRL_TAM_BC7=0) does not even pay the host-visible allocation. Same
 * 32MB bound as the DEVICE_LOCAL scratch it mirrors, persistently mapped
 * (the memory is HOST_COHERENT, so no explicit invalidate is needed on the
 * drain side).
 * ------------------------------------------------------------------------- */
void ResourceManager::initBC7ReadbackBuffers() {
    if (!tam::enabled()) return;
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _ctx->createVkBuffer(
            BC7_BLOCK_BUFFER_BYTES,
            VK_BUFFER_USAGE_TRANSFER_DST_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _bc7ReadbackBuffers[i], _bc7ReadbackMemory[i]);
        if (_bc7ReadbackMemory[i] != VK_NULL_HANDLE) {
            if (vkMapMemory(_ctx->device, _bc7ReadbackMemory[i], 0, BC7_BLOCK_BUFFER_BYTES,
                            0, &_bc7ReadbackMapped[i]) != VK_SUCCESS) {
                _bc7ReadbackMapped[i] = nullptr;
            }
        }
        _bc7ReadbackPending[i].clear();
    }
    fprintf(stdout, "[TAM-BAKE] readback ring up: %d x %.0fMB host-visible (tier ENABLED)\n",
            (int)FRAMES_IN_FLIGHT, (double)BC7_BLOCK_BUFFER_BYTES / (1024.0 * 1024.0));
    fflush(stdout);
    // [DISKCAP-SCOPE r3] Start the bc7 writer now: its first act, the subtree seed walk, then runs
    // at startup on the writer thread, not at the first bake write (a fully-cached session never
    // seeded before, so the [DISKCAP-ENG] sum stayed '(partial)').
    tam::startAtInit();
}

void ResourceManager::cleanupBC7ReadbackBuffers() {
    VkDevice device = _ctx->device;
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _bc7ReadbackPending[i].clear();
        if (_bc7ReadbackMapped[i]) {
            vkUnmapMemory(device, _bc7ReadbackMemory[i]);
            _bc7ReadbackMapped[i] = nullptr;
        }
        if (_bc7ReadbackBuffers[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _bc7ReadbackBuffers[i], nullptr);
            _bc7ReadbackBuffers[i] = VK_NULL_HANDLE;
        }
        if (_bc7ReadbackMemory[i] != VK_NULL_HANDLE) {
            vkFreeMemory(device, _bc7ReadbackMemory[i], nullptr);
            _bc7ReadbackMemory[i] = VK_NULL_HANDLE;
        }
    }
}

/* Drain slot `fi`'s teed blocks into the writer thread.
 *
 * ORDERING, AND WHY THERE IS NO NEW FENCE: this is called at the top of
 * createTextureBatch for _currentFrame, which the staging pool's own comment
 * already establishes as a point where "the pool buffer for _currentFrame is
 * guaranteed free (fence was waited on)". The copy that filled this slot was
 * recorded FRAMES_IN_FLIGHT frames ago into the same slot, so that fence wait
 * covers it. Reusing a proven invariant beats adding a second one.
 *
 * Render-thread only. The bytes are memcpy'd out of the mapped mirror here so
 * the slot is immediately reusable and the writer thread never races the GPU.
 */
void ResourceManager::drainBC7Readback(uint32_t fi) {
    if (fi >= (uint32_t)FRAMES_IN_FLIGHT) return;
    /* CHUNKASYNC G4b — the bytes below were written by the tee's vkCmdCopyBuffer
     * inside the CHUNK command buffers. The comment above inherits the staging
     * pool's "the fence was waited on" argument; with async chunk uploads that
     * argument needs its own gate rather than the frame fence's. Near-free
     * (one counter query) and idempotent with the one in cleanupStagingBuffers. */
    awaitChunkUploads(static_cast<int>(fi));
    auto& pend = _bc7ReadbackPending[fi];
    // Reset the slot cursor here and ONLY here: this is the point at which the
    // previous cycle's bytes have been consumed and the mirror is reusable.
    _bc7ReadbackUsed[fi] = 0;
    if (pend.empty()) return;
    const uint8_t* base = static_cast<const uint8_t*>(_bc7ReadbackMapped[fi]);
    if (base) {
        for (const auto& e : pend) {
            if (e.byteLen == 0 || e.byteOffset + e.byteLen > BC7_BLOCK_BUFFER_BYTES) continue;
            std::vector<uint8_t> blocks(e.byteLen);
            memcpy(blocks.data(), base + e.byteOffset, e.byteLen);
            tam::store(e.uuid, e.discardLevel, e.width, e.height, e.mipLevels,
                       std::move(blocks));
        }
    }
    pend.clear();
}

void ResourceManager::cleanup() {
    skinPosition16.cleanup();
    VkDevice device = _ctx->device;

    // Destroy material pool resources (individual UBO buffers + memory)
    _materialPool.forEach([&](InternalMaterial& mat) {
        if (mat.uboBuffer != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, mat.uboBuffer, nullptr);
            if (mat.uboMemory != VK_NULL_HANDLE)
                vkFreeMemory(device, mat.uboMemory, nullptr);
        }
    });
    _materialPool.clear();

    // Destroy texture pool resources (VkImages only — pool memory freed below)
    _texturePool.forEach([&](InternalTexture& tex) { releaseTextureRoles(tex); });
    _texturePool.clear();
    _reflectionRevision.fetch_add(1,std::memory_order_release);

    // Free atlas VkBuffers first — frees atlas handle entries and destroys shared VkBuffers.
    // Must happen BEFORE buffer pool forEach to avoid double-destroy.
    cleanupAtlasBuffers();
    cleanupHostAtlasBuffers();   // Session-42 TAM Warm-tier S2 (independent of device atlas)

    // Destroy remaining buffer pool resources (VkBuffers only — pool memory freed below)
    // Skip atlas suballocations — their shared VkBuffer was already destroyed above.
    _bufferPool.forEach([&](InternalBuffer& buf) {
        if (buf.isAtlasSuballoc) return;
        if (buf.buffer != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, buf.buffer, nullptr);
            if (buf.poolBlockIndex < 0 && buf.memory != VK_NULL_HANDLE)
                vkFreeMemory(device, buf.memory, nullptr);  // non-pooled only
        }
    });
    _bufferPool.clear();
    cleanupBufferMemPool();
    cleanupImageMemPool();
    cleanupStagingPool();
    cleanupMeshStagingPool();   // R47 Fix B: free the recycled mesh staging buffers
    // [ATLAS-ASYNC-STAGING W2] free staging buffers still held by the async ride-along
    // (staged / inflight / FIF-release ring). Device is idle here; these buffers were
    // never returned to the pool, so destroy them directly.
    {
        auto destroyAtlasStaging = [&](std::vector<PendingStagingCopy>& v) {
            for (auto& c : v) {
                if (c.staging != VK_NULL_HANDLE)    JR_vkDestroyBuffer(device, c.staging, nullptr);
                if (c.stagingMem != VK_NULL_HANDLE) vkFreeMemory(device, c.stagingMem, nullptr);
            }
            v.clear();
        };
        destroyAtlasStaging(_pendingAtlasStagingCopies);
        destroyAtlasStaging(_inflightAtlasStagingCopies);
        for (auto& r : _atlasStagingRelease) destroyAtlasStaging(r);
    }
    cleanupUBOPool();
    cleanupBC7ReadbackBuffers();// TAM T2: unmap + free the readback ring BEFORE its scratch
    cleanupBC7BlockBuffers();   // M1b-1: per-frame BC7 block scratch buffers
    cleanupChunkTimeline();     // CHUNKASYNC: free retained chunk cmd buffers + the timeline

    // P10E: Clean up any remaining staging buffers from async texture uploads
    for (int i = 0; i < STAGING_FRAMES; i++)
        cleanupStagingBuffers(i);
    if (_pendingUpload.stagingBuffer != VK_NULL_HANDLE) {
        JR_vkDestroyBuffer(device, _pendingUpload.stagingBuffer, nullptr);
        vkFreeMemory(device, _pendingUpload.stagingMemory, nullptr);
        _pendingUpload.stagingBuffer = VK_NULL_HANDLE;
        _pendingUpload.stagingMemory = VK_NULL_HANDLE;
    }
    _hasPendingUpload = false;

    // Destroy IBL default textures (BRDF, cubemap)
    if (_defaultBRDFView != VK_NULL_HANDLE)
        JR_vkDestroyImageView(device, _defaultBRDFView, nullptr);
    if (_defaultBRDFImage != VK_NULL_HANDLE) {
        JR_vkDestroyImage(device, _defaultBRDFImage, nullptr);
        vkFreeMemory(device, _defaultBRDFMemory, nullptr);
    }

    if (_defaultCubemapView != VK_NULL_HANDLE)
        JR_vkDestroyImageView(device, _defaultCubemapView, nullptr);
    if (_defaultCubemapImage != VK_NULL_HANDLE) {
        JR_vkDestroyImage(device, _defaultCubemapImage, nullptr);
        vkFreeMemory(device, _defaultCubemapMemory, nullptr);
    }

    // G4-C sampler variants are immutable and own codes 1..107. Code zero is
    // the historical default sampler and is destroyed once below.
    for (uint8_t code = 1; code < PBR_SAMPLER_CODE_COUNT; ++code) {
        if (_pbrSamplers[code] != VK_NULL_HANDLE)
            vkDestroySampler(device, _pbrSamplers[code], nullptr);
        _pbrSamplers[code] = VK_NULL_HANDLE;
    }

    // Destroy MR, normal, white default textures + sampler
    if (_defaultSampler != VK_NULL_HANDLE)
        vkDestroySampler(device, _defaultSampler, nullptr);
    _pbrSamplers[0] = VK_NULL_HANDLE;

    auto destroyTex = [&](VkImageView& view, VkImage& img, VkDeviceMemory& mem) {
        if (view != VK_NULL_HANDLE) JR_vkDestroyImageView(device, view, nullptr);
        if (img != VK_NULL_HANDLE) {
            JR_vkDestroyImage(device, img, nullptr);
            vkFreeMemory(device, mem, nullptr);
        }
        view = VK_NULL_HANDLE; img = VK_NULL_HANDLE; mem = VK_NULL_HANDLE;
    };
    destroyTex(_defaultWhiteView, _defaultWhiteImage, _defaultWhiteMemory);
    destroyTex(_defaultNormalView, _defaultNormalImage, _defaultNormalMemory);
    destroyTex(_defaultDataNormalView,_defaultDataNormalImage,_defaultDataNormalMemory);
    destroyTex(_defaultMRView, _defaultMRImage, _defaultMRMemory);

    // Destroy double-buffered scene UBO, SSBOs, indirect buffer
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        if (_sceneUBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _sceneUBO[i], nullptr);
            vkFreeMemory(device, _sceneUBOMemory[i], nullptr);
        }
        if (_lightSSBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _lightSSBO[i], nullptr);
            vkFreeMemory(device, _lightSSBOMemory[i], nullptr);
        }
        if (_transformSSBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _transformSSBO[i], nullptr);
            vkFreeMemory(device, _transformSSBOMemory[i], nullptr);
        }
        if (_jointSSBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _jointSSBO[i], nullptr);
            vkFreeMemory(device, _jointSSBOMemory[i], nullptr);
        }
        if (_jointOffsetSSBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _jointOffsetSSBO[i], nullptr);
            vkFreeMemory(device, _jointOffsetSSBOMemory[i], nullptr);
        }
        if (_invBindSSBO[i] != VK_NULL_HANDLE) {  // OPENGIRL_GPU_SKIN_SPLIT
            JR_vkDestroyBuffer(device, _invBindSSBO[i], nullptr);
            vkFreeMemory(device, _invBindSSBOMemory[i], nullptr);
        }
        if (_invBindOffsetSSBO[i] != VK_NULL_HANDLE) {  // OPENGIRL_GPU_SKIN_SPLIT
            JR_vkDestroyBuffer(device, _invBindOffsetSSBO[i], nullptr);
            vkFreeMemory(device, _invBindOffsetSSBOMemory[i], nullptr);
        }
        if (_uuidHashSSBO[i] != VK_NULL_HANDLE) {  // v2 Phase 2A.2
            JR_vkDestroyBuffer(device, _uuidHashSSBO[i], nullptr);
            vkFreeMemory(device, _uuidHashSSBOMemory[i], nullptr);
        }
        if (_indirectBuffer[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _indirectBuffer[i], nullptr);
            vkFreeMemory(device, _indirectBufferMemory[i], nullptr);
        }
        // 60-FPS arc: staging pairs for the device-local skinned SSBOs
        if (_transformSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _transformSSBOStaging[i], nullptr);
            vkFreeMemory(device, _transformSSBOStagingMemory[i], nullptr);
        }
        if (_jointSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _jointSSBOStaging[i], nullptr);
            vkFreeMemory(device, _jointSSBOStagingMemory[i], nullptr);
        }
        if (_jointOffsetSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _jointOffsetSSBOStaging[i], nullptr);
            vkFreeMemory(device, _jointOffsetSSBOStagingMemory[i], nullptr);
        }
        if (_uuidHashSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _uuidHashSSBOStaging[i], nullptr);
            vkFreeMemory(device, _uuidHashSSBOStagingMemory[i], nullptr);
        }
        // [SKMERGE-XMAT] matIndex + matTable staged pairs
        if (_matIndexSSBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _matIndexSSBO[i], nullptr);
            vkFreeMemory(device, _matIndexSSBOMemory[i], nullptr);
        }
        if (_matIndexSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _matIndexSSBOStaging[i], nullptr);
            vkFreeMemory(device, _matIndexSSBOStagingMemory[i], nullptr);
        }
        if (_matTableSSBO[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _matTableSSBO[i], nullptr);
            vkFreeMemory(device, _matTableSSBOMemory[i], nullptr);
        }
        if (_matTableSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _matTableSSBOStaging[i], nullptr);
            vkFreeMemory(device, _matTableSSBOStagingMemory[i], nullptr);
        }
        if (_invBindSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _invBindSSBOStaging[i], nullptr);
            vkFreeMemory(device, _invBindSSBOStagingMemory[i], nullptr);
        }
        if (_invBindOffsetSSBOStaging[i] != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, _invBindOffsetSSBOStaging[i], nullptr);
            vkFreeMemory(device, _invBindOffsetSSBOStagingMemory[i], nullptr);
        }
    }
    // v2 Phase 2A.4: single hover-pixel counter (not FIF) — destroy outside FIF loop.
    if (_hoverPixelCounterSSBO != VK_NULL_HANDLE) {
        JR_vkDestroyBuffer(device, _hoverPixelCounterSSBO, nullptr);
        vkFreeMemory(device, _hoverPixelCounterMemory, nullptr);
        _hoverPixelCounterSSBO = VK_NULL_HANDLE;
    }
    // 2026-09-13: whole-avatar hover set (single, not FIF) — same shape.
    if (_hoverSetSSBO != VK_NULL_HANDLE) {
        JR_vkDestroyBuffer(device, _hoverSetSSBO, nullptr);
        vkFreeMemory(device, _hoverSetMemory, nullptr);
        _hoverSetSSBO = VK_NULL_HANDLE;
        _hoverSetMapped = nullptr;
    }
    // 2026-07-02: persistent invBind pool (single, not FIF) — destroy outside FIF loop.
    if (_invBindPool != VK_NULL_HANDLE) {
        JR_vkDestroyBuffer(device, _invBindPool, nullptr);
        vkFreeMemory(device, _invBindPoolMemory, nullptr);
        _invBindPool = VK_NULL_HANDLE;
    }
    if (_invBindPoolStaging != VK_NULL_HANDLE) {
        JR_vkDestroyBuffer(device, _invBindPoolStaging, nullptr);
        vkFreeMemory(device, _invBindPoolStagingMemory, nullptr);
        _invBindPoolStaging = VK_NULL_HANDLE;
        _invBindPoolStagingMapped = nullptr;
    }

    // Destroy descriptor pool (frees all descriptor sets allocated from it)
    if (_descriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(device, _descriptorPool, nullptr);

    // Destroy descriptor set layouts
    if (_materialDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _materialDescSetLayout, nullptr);
    if (_sceneDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _sceneDescSetLayout, nullptr);
}

// ---------------------------------------------------------------------------
// Descriptor Set Layouts
// ---------------------------------------------------------------------------

void ResourceManager::initDescriptorSetLayouts() {
    // Set 0: Scene (per-frame) -- UBO + shadow map + IBL textures (M10) + light SSBO (P3) + transform SSBO (P4) + joint SSBO (P5b) + uuid-hash SSBO (v2 Phase 2A.2)
    {
        VkDescriptorSetLayoutBinding bindings[SCENE_LAYOUT_BINDING_COUNT+1] = {};

        // Binding 0: Scene UBO
        bindings[0].binding = 0;
        bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
        bindings[0].descriptorCount = 1;
        bindings[0].stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;

        // Binding 1: Shadow map sampler (M4)
        bindings[1].binding = 1;
        bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[1].descriptorCount = 1;
        bindings[1].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        // Binding 2: Irradiance cubemap (M10)
        bindings[2].binding = 2;
        bindings[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[2].descriptorCount = 1;
        bindings[2].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        // Binding 3: Pre-filtered environment cubemap (M10)
        bindings[3].binding = 3;
        bindings[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[3].descriptorCount = 1;
        bindings[3].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        // Binding 4: BRDF LUT (M10)
        bindings[4].binding = 4;
        bindings[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[4].descriptorCount = 1;
        bindings[4].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        // Binding 5: Light SSBO (P3)
        bindings[5].binding = 5;
        bindings[5].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[5].descriptorCount = 1;
        bindings[5].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        // Binding 6: Transform SSBO (P4)
        bindings[6].binding = 6;
        bindings[6].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[6].descriptorCount = 1;
        bindings[6].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;

        // Binding 7: Joint palette SSBO (P5b)
        bindings[7].binding = 7;
        bindings[7].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[7].descriptorCount = 1;
        bindings[7].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;

        // Binding 8: Joint offset SSBO (maps transform index → joint palette offset)
        bindings[8].binding = 8;
        bindings[8].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[8].descriptorCount = 1;
        bindings[8].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;

        // v2 Phase 2A.2 — Binding 9: Mesh UUID-hash SSBO (per-draw, vertex-stage)
        bindings[9].binding = 9;
        bindings[9].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[9].descriptorCount = 1;
        bindings[9].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;

        // OPENGIRL_GPU_SKIN_SPLIT — Binding 10: per-mesh invBind palette SSBO
        bindings[10].binding = 10;
        bindings[10].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[10].descriptorCount = 1;
        bindings[10].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;
        // OPENGIRL_GPU_SKIN_SPLIT — Binding 11: per-draw invBind-palette offset SSBO
        bindings[11].binding = 11;
        bindings[11].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[11].descriptorCount = 1;
        bindings[11].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;

        // M46 parcel EEP: binding 12 is a fixed celestial texture pair:
        // [0] moon (bundled fallback/custom EEP), [1] custom EEP sun.
        // [2] a region's own wave picture (water.frag, water_high.vert + .frag).
        bindings[12].binding = 12;
        bindings[12].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[12].descriptorCount = 3;
        bindings[12].stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;

        // [SKMERGE-XMAT] — Binding 13: per-draw material-table index SSBO
        // (vertex-stage, gl_InstanceIndex channel, exact uuidHash clone).
        bindings[13].binding = 13;
        bindings[13].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[13].descriptorCount = 1;
        bindings[13].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;
        // [SKMERGE-XMAT] — Binding 14: material-record table SSBO (fragment-stage).
        bindings[14].binding = 14;
        bindings[14].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[14].descriptorCount = 1;
        bindings[14].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        // [SKMERGE-XMAT] — Binding 15: texture-view array (fragment-stage,
        // FIXED size — no descriptor-indexing flags on purpose: the per-FIF set
        // is fully valid every frame (default views fill unused slots at init;
        // used slots re-resolved + rewritten each frame at the fence boundary),
        // so no UPDATE_AFTER_BIND / PARTIALLY_BOUND machinery is needed.
        bindings[15].binding = 15;
        bindings[15].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[15].descriptorCount = XMAT_TEX_ARRAY_SIZE;
        bindings[15].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        bindings[RP977_SELECTION_BINDING] = {RP977_SELECTION_BINDING,VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,1,VK_SHADER_STAGE_FRAGMENT_BIT,nullptr};
        bindings[RP977_IRRADIANCE_BINDING] = {RP977_IRRADIANCE_BINDING,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,16,VK_SHADER_STAGE_FRAGMENT_BIT,nullptr};
        bindings[RP977_PREFILTER_BINDING] = {RP977_PREFILTER_BINDING,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,16,VK_SHADER_STAGE_FRAGMENT_BIT,nullptr};

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        // GPU-A: combined matrices, per-draw offsets and sampled oracle counters.
        for (uint32_t b = 16; b < 19; ++b) {
            bindings[b].binding = b;
            bindings[b].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
            bindings[b].descriptorCount = 1;
            bindings[b].stageFlags = VK_SHADER_STAGE_VERTEX_BIT;
        }
        appendSkinPositionBindings(bindings);
        bindings[SCENE_LAYOUT_BINDING_COUNT] = {29,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,1,VK_SHADER_STAGE_FRAGMENT_BIT,nullptr};
        ci.bindingCount = SCENE_LAYOUT_BINDING_COUNT+1;
        ci.pBindings = bindings;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_sceneDescSetLayout));
        // PIN_RENDER/initialization: retain the exact layout passed to Vulkan.
        // Capture pool sizing reads only descriptorType/count, never sampler pointers.
        _sceneDescriptorBindings.assign(ci.pBindings, ci.pBindings + ci.bindingCount);
        for(auto& binding:_sceneDescriptorBindings)binding.pImmutableSamplers=nullptr;
    }

    // Set 1: Material (per-material) -- UBO + 9 texture samplers
    {
        VkDescriptorSetLayoutBinding bindings[10] = {};

        bindings[0].binding = 0;
        bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
        bindings[0].descriptorCount = 1;
        bindings[0].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        bindings[1].binding = 1;
        bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[1].descriptorCount = 1;
        bindings[1].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        bindings[2].binding = 2;
        bindings[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[2].descriptorCount = 1;
        bindings[2].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        bindings[3].binding = 3;
        bindings[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[3].descriptorCount = 1;
        bindings[3].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        bindings[4].binding = 4;
        bindings[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[4].descriptorCount = 1;
        bindings[4].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        for (uint32_t i = 5; i < 10; ++i) {
            bindings[i].binding = i;
            bindings[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            bindings[i].descriptorCount = 1;
            bindings[i].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        }

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 10;
        ci.pBindings = bindings;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_materialDescSetLayout));
    }
}

// ---------------------------------------------------------------------------
// Default Textures
// ---------------------------------------------------------------------------

void ResourceManager::initDefaultTextures() {
#ifdef JOINT_NATIVE_RECORDER
    jr::ResourcePreludeScope defaultContentScope(2);
#endif
    // S54: Default white (albedo fallback) uses SRGB — hardware decode gives linear 1.0
    const uint8_t white[] = {255, 255, 255, 255};
    _ctx->create1x1Texture(white, VK_FORMAT_R8G8B8A8_SRGB,
                     _defaultWhiteImage, _defaultWhiteMemory, _defaultWhiteView);

    // S54: Default normal uses SRGB — shader pow(1/2.2) undo gives back (0.502, 0.502, 1.0)
    // which maps to flat normal (0,0,1) after * 2.0 - 1.0
    const uint8_t flatNormal[] = {128, 128, 255, 255};
    _ctx->create1x1Texture(flatNormal, VK_FORMAT_R8G8B8A8_SRGB,
                     _defaultNormalImage, _defaultNormalMemory, _defaultNormalView);
    _ctx->create1x1Texture(flatNormal,VK_FORMAT_R8G8B8A8_UNORM,
        _defaultDataNormalImage,_defaultDataNormalMemory,_defaultDataNormalView);

    // S54: Default MR uses SRGB — shader pow(1/2.2) undo gives back (1.0, 1.0, 1.0)
    const uint8_t neutralMR[] = {255, 255, 255, 255};
    _ctx->create1x1Texture(neutralMR, VK_FORMAT_R8G8B8A8_SRGB,
                     _defaultMRImage, _defaultMRMemory, _defaultMRView);

    VkSamplerCreateInfo sampCI = {};
    sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    sampCI.magFilter = VK_FILTER_LINEAR;
    sampCI.minFilter = VK_FILTER_LINEAR;
    sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_REPEAT;
    sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_REPEAT;
    sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_REPEAT;
    sampCI.anisotropyEnable = VK_TRUE;
    sampCI.maxAnisotropy = 16.0f;
    sampCI.borderColor = VK_BORDER_COLOR_INT_OPAQUE_BLACK;
    sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_LINEAR;
    sampCI.maxLod = VK_LOD_CLAMP_NONE;
    VK_CHECK(vkCreateSampler(_ctx->device, &sampCI, nullptr, &_defaultSampler));
#ifdef JOINT_NATIVE_RECORDER
    jr::j7SamplerCreated(0,_defaultSampler,sampCI);
#endif
    _pbrSamplers[0] = _defaultSampler;

    /* G4-C: create the complete immutable sampler table at resource init. The
     * material/frame paths only perform a bounded code lookup. */
    auto addressMode = [](uint32_t wrap) {
        switch (wrap) {
            case 33071u: return VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
            case 33648u: return VK_SAMPLER_ADDRESS_MODE_MIRRORED_REPEAT;
            default: return VK_SAMPLER_ADDRESS_MODE_REPEAT;
        }
    };
    for (uint8_t code = 1; code < PBR_SAMPLER_CODE_COUNT; ++code) {
        PbrSamplerState state{};
        if (!pbrSamplerDecode(code, state)) continue;
        VkSamplerCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        ci.magFilter = state.magFilter == 9728u ? VK_FILTER_NEAREST : VK_FILTER_LINEAR;
        ci.minFilter = pbrSamplerMinLinear(state.minFilter)
            ? VK_FILTER_LINEAR : VK_FILTER_NEAREST;
        ci.mipmapMode = pbrSamplerMipLinear(state.minFilter)
            ? VK_SAMPLER_MIPMAP_MODE_LINEAR : VK_SAMPLER_MIPMAP_MODE_NEAREST;
        ci.addressModeU = addressMode(state.wrapS);
        ci.addressModeV = addressMode(state.wrapT);
        ci.addressModeW = VK_SAMPLER_ADDRESS_MODE_REPEAT;
        ci.anisotropyEnable = VK_FALSE;
        ci.maxAnisotropy = 1.0f;
        ci.borderColor = VK_BORDER_COLOR_INT_OPAQUE_BLACK;
        ci.minLod = 0.0f;
        ci.maxLod = pbrSamplerUsesMipmaps(state.minFilter)
            ? VK_LOD_CLAMP_NONE : 0.0f;
        VK_CHECK(vkCreateSampler(_ctx->device, &ci, nullptr, &_pbrSamplers[code]));
#ifdef JOINT_NATIVE_RECORDER
        jr::j7SamplerCreated(code,_pbrSamplers[code],ci);
#endif
    }

    // M10: Default cubemap fallback (1x1 black per face, for IBL placeholders)
    {
        _ctx->createCubemapImage(1, 1, VK_FORMAT_R8G8B8A8_UNORM,
                           VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                           _defaultCubemapImage, _defaultCubemapMemory);

        const uint8_t black[4] = {0, 0, 0, 255};
        VkDeviceSize faceSize = 4;
        VkDeviceSize totalSize = faceSize * 6;

        VkBuffer staging;
        VkDeviceMemory stagingMem;
        _ctx->createVkBuffer(totalSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                     staging, stagingMem);
        void* mapped;
        #ifdef JOINT_NATIVE_RECORDER
        VK_CHECK(jr::resourcePreludeMap(_ctx->device, stagingMem, 0, totalSize, 0, &mapped));
#else
        VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, totalSize, 0, &mapped));
#endif
        uint8_t* dst = static_cast<uint8_t*>(mapped);
        for (int face = 0; face < 6; face++) {
            memcpy(dst + face * faceSize, black, 4);
        }
#ifdef JOINT_NATIVE_RECORDER
        jr::resourcePreludeUpload(staging, stagingMem, 0, totalSize, mapped);
        jr::resourcePreludeUnmap(_ctx->device, stagingMem);
#else
        ::vkUnmapMemory(_ctx->device, stagingMem);
#endif

        VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
        VulkanContext::transitionImageLayout(cmd, _defaultCubemapImage,
                              VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 6, 1);

        for (uint32_t face = 0; face < 6; face++) {
            VkBufferImageCopy region = {};
            region.bufferOffset = face * faceSize;
            region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
            region.imageSubresource.mipLevel = 0;
            region.imageSubresource.baseArrayLayer = face;
            region.imageSubresource.layerCount = 1;
            region.imageExtent = {1, 1, 1};
#ifdef JOINT_NATIVE_RECORDER
            jr::resourcePreludeCopy(cmd, staging, _defaultCubemapImage,
#else
            vkCmdCopyBufferToImage(cmd, staging, _defaultCubemapImage,
#endif
                                    VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);
        }

        VulkanContext::transitionImageLayout(cmd, _defaultCubemapImage,
                              VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, 6, 1);
        _ctx->endSingleTimeCommands(cmd);

        JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
        vkFreeMemory(_ctx->device, stagingMem, nullptr);

        _defaultCubemapView = _ctx->createCubemapView(_defaultCubemapImage, VK_FORMAT_R8G8B8A8_UNORM, 1);
    }

    // M10: Default BRDF LUT fallback (1x1, RG16F with (1.0, 0.0))
    {
        _ctx->createImage(1, 1, VK_FORMAT_R16G16_SFLOAT, VK_IMAGE_TILING_OPTIMAL,
                    VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, _defaultBRDFImage, _defaultBRDFMemory);

        // R16G16: 4 bytes total (half-float 1.0 = 0x3C00, 0.0 = 0x0000)
        uint16_t brdfData[2] = {0x3C00, 0x0000};
        VkDeviceSize dataSize = 4;

        VkBuffer staging;
        VkDeviceMemory stagingMem;
        _ctx->createVkBuffer(dataSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                     staging, stagingMem);
        void* mapped;
        #ifdef JOINT_NATIVE_RECORDER
        VK_CHECK(jr::resourcePreludeMap(_ctx->device, stagingMem, 0, dataSize, 0, &mapped));
#else
        VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, dataSize, 0, &mapped));
#endif
        memcpy(mapped, brdfData, dataSize);
#ifdef JOINT_NATIVE_RECORDER
        jr::resourcePreludeUpload(staging, stagingMem, 0, dataSize, mapped);
        jr::resourcePreludeUnmap(_ctx->device, stagingMem);
#else
        vkUnmapMemory(_ctx->device, stagingMem);
#endif

        _ctx->transitionImageLayout(_defaultBRDFImage, VK_FORMAT_R16G16_SFLOAT,
                              VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
        _ctx->copyBufferToImage(staging, _defaultBRDFImage, 1, 1);
        _ctx->transitionImageLayout(_defaultBRDFImage, VK_FORMAT_R16G16_SFLOAT,
                              VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);

        JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
        vkFreeMemory(_ctx->device, stagingMem, nullptr);

        _defaultBRDFView = _ctx->createImageView(_defaultBRDFImage, VK_FORMAT_R16G16_SFLOAT, VK_IMAGE_ASPECT_COLOR_BIT);
    }

    fprintf(stdout, "Default textures created (including IBL fallbacks).\n");
}

// ---------------------------------------------------------------------------
// Scene UBO
// ---------------------------------------------------------------------------

void ResourceManager::initSceneUBO() {
    VkDeviceSize size = sizeof(SceneUBOData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _ctx->createVkBuffer(size, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,
                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                     _sceneUBO[i], _sceneUBOMemory[i]);
        VK_CHECK(vkMapMemory(_ctx->device, _sceneUBOMemory[i], 0, size, 0, &_sceneUBOMapped[i]));
    }
}

// ---------------------------------------------------------------------------
// Light SSBO (P3)
// ---------------------------------------------------------------------------

void ResourceManager::initLightSSBO() {
    VkDeviceSize size = sizeof(LightBufferData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _ctx->createVkBuffer(size, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                     _lightSSBO[i], _lightSSBOMemory[i]);
        VK_CHECK(vkMapMemory(_ctx->device, _lightSSBOMemory[i], 0, size, 0, &_lightSSBOMapped[i]));
        memset(_lightSSBOMapped[i], 0, static_cast<size_t>(size));
    }
}

// ---------------------------------------------------------------------------
// Transform SSBO (P4)
// ---------------------------------------------------------------------------

// 60-FPS arc (2026-06-11): the skinned/per-draw SSBOs (transform/joint/
// jointOffset/uuidHash) were HOST_VISIBLE and read DIRECTLY by the vertex
// shaders — at a 65-avatar crowd that is ~80M scattered palette reads over
// PCIe per frame: SMs starve, the driver downclocks to P5 (735/2100MHz
// measured live), and gbufSkinned stretched to 78.7ms of an 84.6ms frame at
// 8% GPU utilization. Primaries are now DEVICE_LOCAL; the *Mapped pointers
// map HOST staging pairs uploaded once per frame (live ranges only) by
// recordSkinnedSSBOUpload. OPENGIRL_SSBO_DEVICE_LOCAL=0 restores the legacy
// direct-read layout (the A/B measurement gate).
static bool ssboDeviceLocalEnabled() {
    static const bool v = []() {
        const char* e = og_getenv("OPENGIRL_SSBO_DEVICE_LOCAL");
        return !(e && e[0] == '0');
    }();
    return v;
}

static void createStagedSSBO(VulkanContext* ctx, VkDeviceSize size,
                             VkBuffer& devBuf, VkDeviceMemory& devMem,
                             VkBuffer& stgBuf, VkDeviceMemory& stgMem,
                             void** mapped,
                             VkBufferUsageFlags extraDevUsage = 0) {
    // extraDevUsage: caller-requested extra usage bits on the DEVICE buffer only (the
    // joint SSBO passes TRANSFER_SRC so the S2g-ES.2 oracle can device->host copy the
    // authoritatively-written palette slots; a pure capability flag, zero cost).
    if (ssboDeviceLocalEnabled()) {
        ctx->createVkBuffer(size,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT | extraDevUsage,
            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, devBuf, devMem);
        // [SSBO-ZERO] The DEVICE buffer is what the shaders read; the memset at the end of this function
        // reaches only the host staging mirror. Vulkan leaves newly bound memory undefined, so define it once
        // here: a row no upload has reached yet then reads 0 on every run and every driver (in the invBind pool only
        // until it is first emptied; a frame that never reached the card empties it again), which is what the
        // callers' comments already assume ("binding 10/11 stay zero-init", "memset-0 is correct"). A zero
        // palette row collapses its vertices to a point: nothing rasterised. Init-time only: one single-time
        // submit per buffer, no per-frame cost, no layout or usage change (TRANSFER_DST is already set).
        // VK_WHOLE_SIZE rounds a size that is not a multiple of 4 down, so any size is legal. Not a frame node.
        {
            VkCommandBuffer zc = ctx->beginSingleTimeCommands();
            vkCmdFillBuffer(zc, devBuf, 0, VK_WHOLE_SIZE, 0u);
            ctx->endSingleTimeCommands(zc);
        }
        ctx->createVkBuffer(size, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            stgBuf, stgMem);
        VK_CHECK(vkMapMemory(ctx->device, stgMem, 0, size, 0, mapped));
    } else {
        ctx->createVkBuffer(size, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            devBuf, devMem);
        VK_CHECK(vkMapMemory(ctx->device, devMem, 0, size, 0, mapped));
    }
    memset(*mapped, 0, static_cast<size_t>(size));
}

// Split-mode capacity (2026-06-11 VRAM-pressure fix): under the GPU skin
// split the joint SSBO holds ONE deduped 159-joint palette per avatar
// (measured 8,428/1,048,576 at a 53-avatar club) — the 64MB legacy sizing
// pushed device VRAM to 79% of budget and tipped the texture system into
// its demote/sharpen oscillation (yeuph's "textures popping in and out").
// 128k joints = headroom for ~800 avatars' palettes + legacy-sentinel draws
// while saving ~115MB per frame-in-flight. Legacy mode (split=0) keeps the
// full 1M sizing (it really does store per-(mesh,avatar) baked palettes).
static bool gpuSkinSplitOnRM() {
    static const bool v = []() {
        const char* e = og_getenv("OPENGIRL_GPU_SKIN_SPLIT");
        return !(e && e[0] == '0');   /* DEFAULT ON — MUST match deferred_renderer/
            shadow_system/vk_engine (all default-ON since the 2026-06-20 flip,
            opt-out =0). That flip MISSED this site (it stayed opt-in from the
            06-12 park): env-UNSET launches ran split shaders over LEGACY
            allocations — the invBind persistent pool was never created, the
            accessors fell back to per-FIF buffers, and the pool-era fill
            (b6c23cf9, append-once + resident-map) landed each mesh's invBinds
            in only ONE frame-in-flight's buffer -> per-frame COMPLEMENTARY
            avatar blinking everywhere (2026-07-03 incident; mirror of the
            2026-06-12 FSI blinking, same four-site disagreement with polarity
            reversed). All FOUR env reads must agree — keep in lockstep. */
    }();
    return v;
}

VkDeviceSize ResourceManager::jointSSBOAllocSize() const {
    return gpuSkinSplitOnRM()
        ? static_cast<VkDeviceSize>(131072) * 16 * sizeof(float)  /* 128k joints = 8MB */
        : sizeof(JointBufferData);                                /* legacy 1M = 64MB */
}

VkDeviceSize ResourceManager::invBindSSBOAllocSizeImpl() {
    /* PER-MESH capacity (mutation-regression fix): joints x 64B under split;
     * legacy-off keeps the struct size (binding 10 is never read there).
     * 2026-07-02 (TestVenue white-mass class root): the engine self-build draws the
     * FULL frustum rigged set (~11-12k meshes at a dense venue) — the old 512k
     * (32MB, ~3,300 meshes x 159) overflowed EVERY frame and the overflow path
     * rendered restW-only = sim-scale masses for far-bind-space content (the
     * 2026-06-11 "giant mutation" mechanism, back at higher volume). Default is
     * now 2M joints = 128MB (~13,100 meshes); OPENGIRL_INVBIND_POOL_MB
     * overrides for smaller cards. Overflow now SKIPS the draw (vk_engine)
     * instead of exploding it, so undersizing degrades to invisible + counted. */
    static VkDeviceSize s_split_size = 0;
    if (s_split_size == 0) {
        uint64_t mb = 128;
        const char* e = og_getenv("OPENGIRL_INVBIND_POOL_MB");
        if (e && *e) {
            char* end = nullptr;
            uint64_t v = std::strtoull(e, &end, 10);
            if (end != e && v >= 8 && v <= 1024) mb = v;
        }
        s_split_size = static_cast<VkDeviceSize>(mb) * 1024ull * 1024ull;
    }
    return gpuSkinSplitOnRM()
        ? s_split_size
        : sizeof(InvBindBufferData);
}

VkDeviceSize ResourceManager::invBindSSBOSize() const {
    return invBindSSBOAllocSizeImpl();
}

void ResourceManager::initTransformSSBO() {
    _ssboDeviceLocal = ssboDeviceLocalEnabled();
    std::fprintf(stdout, "[SSBO] skinned SSBOs %s (joint alloc %.0fMB)\n",
                 _ssboDeviceLocal ? "DEVICE_LOCAL + per-frame staged upload"
                                  : "host-visible direct-read (legacy, OPENGIRL_SSBO_DEVICE_LOCAL=0)",
                 jointSSBOAllocSize() / (1024.0 * 1024.0));
    /* [LINEAGE] Which commit is this binary? (2026-08-01) Printed here, once, beside the
     * capacity stamp: same reason and same cost. Until now the only way to tell which engine
     * a run log came from was a dllSha or a file timestamp — both of which a deploy-copy can
     * make lie, and neither of which maps back to a commit without someone hashing candidates
     * by hand. "unknown" is a legitimate value (unstamped/tarball build), not an error. */
    std::fprintf(stdout, "[LINEAGE] engine=%s\n", bghGitSha());
    /* [DEVTOOLS] flavor witness (CMake option BG_DEV_TOOLS). The dev string carries the canary
     * BG_DEVTOOLS_ENGINE, which tools/devtools_absence_scan.ps1 requires in a dev DLL and forbids
     * in a user DLL, so the flavor is provable from the bytes alone. */
#ifdef BG_DEV_TOOLS
    std::fprintf(stdout, "[BUILD] engine flavor=dev canary=BG_DEVTOOLS_ENGINE\n");
#else
    std::fprintf(stdout, "[BUILD] engine flavor=user\n");
#endif
    /* [SSBO-CAPS] Self-documenting capacity stamp (2026-07-31). A cap is a CONSTANT, so it
     * belongs in provenance, not a per-frame column — and printing it HERE costs one line and
     * zero ABI, where routing it into the CSV's [PROV] header would need a new FFI export plus
     * an import-lib regen (the 0xC0000139 landmine) for a value that never changes within a run.
     * Every run log now states the cap AND what it costs, so a future reader never has to infer
     * either from a dllSha or trust a comment — the 1048576 bump survived five weeks precisely
     * because its only record was prose. transformsUsed is witnessed live in [JointSkip]. */
    {
        const double perCopyMB = (double)(sizeof(TransformBufferData) + sizeof(IndirectBufferData)
                                        + sizeof(JointOffsetBufferData) + sizeof(UuidHashBufferData)
                                        + sizeof(MatIndexBufferData)) / (1024.0 * 1024.0);
        std::fprintf(stdout,
            "[SSBO-CAPS] maxTransforms=%u maxJointMatrices=%u framesInFlight=%d "
            "transformFamily=%.1fMB/copy (device+staging x FIF => ~%.0fMB total)\n",
            (unsigned)MAX_TRANSFORMS, (unsigned)MAX_JOINT_MATRICES, (int)FRAMES_IN_FLIGHT,
            perCopyMB, perCopyMB * 2.0 * (double)FRAMES_IN_FLIGHT);
    }
    std::fflush(stdout);
    VkDeviceSize size = sizeof(TransformBufferData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        createStagedSSBO(_ctx, size, _transformSSBO[i], _transformSSBOMemory[i],
                         _transformSSBOStaging[i], _transformSSBOStagingMemory[i],
                         &_transformSSBOMapped[i]);
    }
}

void ResourceManager::recordSkinnedSSBOUpload(VkCommandBuffer cmd, int frame,
                                              uint32_t jointCount, uint32_t transformCount,
                                              uint32_t invBindCount,
                                              const std::vector<std::pair<uint32_t, uint32_t>>* invBindAppends,
                                              const std::vector<std::pair<uint32_t, uint32_t>>* jointUploadRanges,
                                              bool s2gAuthWriters,
                                              uint32_t xmatTableCount) {
    if (!_ssboDeviceLocal) {
#ifdef JOINT_NATIVE_RECORDER
        JR_HOOK(jr::transformUpload(cmd,frame,jr::bits(_transformSSBO[frame]),jr::bits(_transformSSBO[frame]),
            static_cast<uint64_t>(transformCount)*64,_transformSSBOMapped[frame],false));
        JR_HOOK(jr::transformHashUpload(cmd,frame,jr::bits(_uuidHashSSBO[frame]),jr::bits(_uuidHashSSBO[frame]),
            static_cast<uint64_t>(transformCount)*4,_uuidHashSSBOMapped[frame],false));
#endif
        return;
    }
    if (jointCount == 0 && transformCount == 0) return;
    auto copy = [&](VkBuffer src, VkBuffer dst, VkDeviceSize bytes) {
        if (bytes == 0) return;
        VkBufferCopy r{};
        r.srcOffset = 0; r.dstOffset = 0; r.size = bytes;
        JR_vkCmdCopyBuffer(cmd, src, dst, 1, &r);
    };
    // OPENGIRL_PAL_SPARSE_PUSH: sparse joint upload — copy only this frame's dirty
    // ranges (identical src/dst offsets, like the invBind appends below). nullptr =
    // legacy full [0, jointCount) copy (byte-identical to the pre-sparse path).
    if (jointUploadRanges) {
        for (const auto& r : *jointUploadRanges) {
            VkBufferCopy c{};
            c.srcOffset = static_cast<VkDeviceSize>(r.first) * 16u * sizeof(float);
            c.dstOffset = c.srcOffset;
            c.size      = static_cast<VkDeviceSize>(r.second) * 16u * sizeof(float);
            JR_vkCmdCopyBuffer(cmd, _jointSSBOStaging[frame], _jointSSBO[frame], 1, &c);
        }
    } else {
    copy(_jointSSBOStaging[frame],       _jointSSBO[frame],
         static_cast<VkDeviceSize>(jointCount) * 16u * sizeof(float));
    }
    copy(_transformSSBOStaging[frame],   _transformSSBO[frame],
         static_cast<VkDeviceSize>(transformCount) * 16u * sizeof(float));
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::transformUpload(cmd,frame,jr::bits(_transformSSBOStaging[frame]),jr::bits(_transformSSBO[frame]),
        static_cast<uint64_t>(transformCount)*64,_transformSSBOMapped[frame],true));
#endif
    copy(_jointOffsetSSBOStaging[frame], _jointOffsetSSBO[frame],
         static_cast<VkDeviceSize>(transformCount) * sizeof(uint32_t));
    copy(_uuidHashSSBOStaging[frame],    _uuidHashSSBO[frame],
         static_cast<VkDeviceSize>(transformCount) * sizeof(uint32_t));
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::transformHashUpload(cmd,frame,jr::bits(_uuidHashSSBOStaging[frame]),jr::bits(_uuidHashSSBO[frame]),
        static_cast<uint64_t>(transformCount)*4,_uuidHashSSBOMapped[frame],true));
#endif
    // [SKMERGE-XMAT] per-draw index + material-record table. The fragment stage
    // reads the table, but the transfer→shader barrier below only covers
    // VERTEX_SHADER dst — widened to FRAGMENT when xmat uploads ride this frame.
    if (xmatTableCount > 0) {
        copy(_matIndexSSBOStaging[frame], _matIndexSSBO[frame],
             static_cast<VkDeviceSize>(transformCount) * sizeof(uint32_t));
        copy(_matTableSSBOStaging[frame], _matTableSSBO[frame],
             static_cast<VkDeviceSize>(xmatTableCount) * sizeof(MaterialTableRec));
    }
    /* GPU skin split (binding 10/11): binding 10 is the PERSISTENT pool — copy
     * ONLY this frame's NEW appends (staging mirrors the pool layout, so src/dst
     * offsets are identical; steady state = zero copies, was a full-pool
     * re-upload every frame). Binding 11 offsets stay per-frame. */
    if (_invBindPool != VK_NULL_HANDLE && invBindAppends) {
        for (const auto& ap : *invBindAppends) {
            VkBufferCopy r{};
            r.srcOffset = static_cast<VkDeviceSize>(ap.first) * 16u * sizeof(float);
            r.dstOffset = r.srcOffset;
            r.size      = static_cast<VkDeviceSize>(ap.second) * 16u * sizeof(float);
            JR_vkCmdCopyBuffer(cmd, _invBindPoolStaging, _invBindPool, 1, &r);
        }
    } else if (_invBindPool == VK_NULL_HANDLE) {
        copy(_invBindSSBOStaging[frame],       _invBindSSBO[frame],
             static_cast<VkDeviceSize>(invBindCount) * 16u * sizeof(float));
    }
    copy(_invBindOffsetSSBOStaging[frame], _invBindOffsetSSBO[frame],
         static_cast<VkDeviceSize>(transformCount) * sizeof(uint32_t));
    VkMemoryBarrier mb{};
    mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    mb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    VkPipelineStageFlags srcStage = VK_PIPELINE_STAGE_TRANSFER_BIT;
    // S2g-ES.2 authoritative flip: the batched compute wrote the fed avatars' palette
    // slots straight into _jointSSBO[frame] this frame (disjoint from the transfer-
    // written non-fed slots by _palResident offset). Widen this ONE barrier to also
    // order that compute-write before the vertex read — one barrier covers both
    // writer classes (design Q2). dst (vertex/attribute read) is unchanged.
    if (s2gAuthWriters) {
        srcStage |= VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
        mb.srcAccessMask |= VK_ACCESS_SHADER_WRITE_BIT;
    }
    // [SKMERGE-XMAT] matTable is read by the FRAGMENT stage — widen dst when live.
    VkPipelineStageFlags dstStage = VK_PIPELINE_STAGE_VERTEX_SHADER_BIT;
    if (xmatTableCount > 0) dstStage |= VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
    vkCmdPipelineBarrier(cmd, srcStage,
                         dstStage, 0,
                         1, &mb, 0, nullptr, 0, nullptr);
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::transformBarrier(cmd,srcStage,dstStage,mb));
#endif
}

// ---------------------------------------------------------------------------
// v2 Phase 2A.2: Mesh UUID-hash SSBO (per-draw, uint32 indexed by gl_InstanceIndex)
// ---------------------------------------------------------------------------

void ResourceManager::initUuidHashSSBO() {
    VkDeviceSize size = sizeof(UuidHashBufferData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        createStagedSSBO(_ctx, size, _uuidHashSSBO[i], _uuidHashSSBOMemory[i],
                         _uuidHashSSBOStaging[i], _uuidHashSSBOStagingMemory[i],
                         &_uuidHashSSBOMapped[i]);
    }
}

// ---------------------------------------------------------------------------
// [SKMERGE-XMAT]: per-draw material-table index (binding 13, uuidHash clone)
// + material-record table (binding 14). Always created (small: 4MB + 4.5MB per
// FIF) so the scene-set descriptor writes are unconditionally valid; the xmat
// path being OFF just means nothing reads them.
// ---------------------------------------------------------------------------

void ResourceManager::initXmatSSBOs() {
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        createStagedSSBO(_ctx, sizeof(MatIndexBufferData),
                         _matIndexSSBO[i], _matIndexSSBOMemory[i],
                         _matIndexSSBOStaging[i], _matIndexSSBOStagingMemory[i],
                         &_matIndexSSBOMapped[i]);
        createStagedSSBO(_ctx, sizeof(MatTableBufferData),
                         _matTableSSBO[i], _matTableSSBOMemory[i],
                         _matTableSSBOStaging[i], _matTableSSBOStagingMemory[i],
                         &_matTableSSBOMapped[i]);
    }
}

// ---------------------------------------------------------------------------
// v2 Phase 2A.4: Hover-pixel atomic counter (single uint32_t, harness-driven)
// ---------------------------------------------------------------------------

void ResourceManager::initHoverPixelCounterSSBO() {
    VkDeviceSize size = sizeof(uint32_t);
    _ctx->createVkBuffer(size, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
                 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                 _hoverPixelCounterSSBO, _hoverPixelCounterMemory);
    VK_CHECK(vkMapMemory(_ctx->device, _hoverPixelCounterMemory, 0, size, 0, &_hoverPixelCounterMapped));
    *static_cast<uint32_t*>(_hoverPixelCounterMapped) = 0u;
}

// ---------------------------------------------------------------------------
// 2026-09-13: whole-avatar hover set. The composite pass reads this to decide
// membership, so the gold outline traces the union's outer silhouette instead
// of one mesh. Starts empty: count==0 means "single hash only", the behaviour
// every pre-existing caller gets for free.
// ---------------------------------------------------------------------------

void ResourceManager::initHoverSetSSBO() {
    VkDeviceSize size = sizeof(HoverSetData);
    _ctx->createVkBuffer(size, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
                 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                 _hoverSetSSBO, _hoverSetMemory);
    VK_CHECK(vkMapMemory(_ctx->device, _hoverSetMemory, 0, size, 0, &_hoverSetMapped));
    std::memset(_hoverSetMapped, 0, static_cast<size_t>(size));
}

// ---------------------------------------------------------------------------
// Joint Palette SSBO (P5b)
// ---------------------------------------------------------------------------

void ResourceManager::initJointSSBO() {
    VkDeviceSize size = jointSSBOAllocSize();   /* mode-sized: 8MB split / 64MB legacy */
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        // TRANSFER_SRC: the S2g-ES.2 authoritative flip has the compute write fed
        // palettes into this device buffer, then the deferred oracle device->host
        // copies the sampled slots back for the Frobenius band (see s2g_prod.cpp).
        createStagedSSBO(_ctx, size, _jointSSBO[i], _jointSSBOMemory[i],
                         _jointSSBOStaging[i], _jointSSBOStagingMemory[i],
                         &_jointSSBOMapped[i], VK_BUFFER_USAGE_TRANSFER_SRC_BIT);
    }
}

// ---------------------------------------------------------------------------
// Joint Offset SSBO (maps transform index → joint palette offset)
// ---------------------------------------------------------------------------

void ResourceManager::initJointOffsetSSBO() {
    VkDeviceSize size = sizeof(JointOffsetBufferData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        createStagedSSBO(_ctx, size, _jointOffsetSSBO[i], _jointOffsetSSBOMemory[i],
                         _jointOffsetSSBOStaging[i], _jointOffsetSSBOStagingMemory[i],
                         &_jointOffsetSSBOMapped[i]);
    }
}

// ---------------------------------------------------------------------------
// OPENGIRL_GPU_SKIN_SPLIT — invBind palette SSBO (binding 10) + offset (binding 11)
// memset-0 is correct: the 0xFFFFFFFF sentinel invBindOffset (written by
// updateJointSSBO for any nullptr-invBind draw OR on overflow) routes the shader
// to the legacy jointPalette-only read, so the *contents* of unwritten invBind
// slots (incl. slot 0) are never dereferenced — no identity-init needed.
// ---------------------------------------------------------------------------

void ResourceManager::initInvBindSSBO() {
    /* Split-ON makes binding 10 a PER-VERTEX shader read — staged device-local
     * like the joint SSBO (host-visible here re-creates the PCIe stall).
     * 2026-07-02 PERSISTENT POOL: under split, ONE pool + ONE staging mirror
     * (invBind content is immutable per mesh — entries upload once, append-only until
     * VulkanEngine::emptyInvBindPoolIfDue empties it after waiting for the frames in flight;
     * every FIF descriptor points at the same pool). The FIF arenas remain only
     * for legacy-off (tiny struct-sized allocation, binding never read). */
    VkDeviceSize size = invBindSSBOSize();
    if (gpuSkinSplitOnRM()) {
        createStagedSSBO(_ctx, size, _invBindPool, _invBindPoolMemory,
                         _invBindPoolStaging, _invBindPoolStagingMemory,
                         &_invBindPoolStagingMapped);
        std::fprintf(stdout, "[SSBO] invBind PERSISTENT pool %.0fMB (%u joints, ~%u meshes)\n",
                     size / (1024.0 * 1024.0),
                     static_cast<unsigned>(size / (16 * sizeof(float))),
                     static_cast<unsigned>(size / (16 * sizeof(float)) / 159u));
        std::fflush(stdout);
        return;
    }
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        createStagedSSBO(_ctx, size, _invBindSSBO[i], _invBindSSBOMemory[i],
                         _invBindSSBOStaging[i], _invBindSSBOStagingMemory[i],
                         &_invBindSSBOMapped[i]);
    }
}

void ResourceManager::initInvBindOffsetSSBO() {
    VkDeviceSize size = sizeof(InvBindOffsetBufferData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        createStagedSSBO(_ctx, size, _invBindOffsetSSBO[i], _invBindOffsetSSBOMemory[i],
                         _invBindOffsetSSBOStaging[i], _invBindOffsetSSBOStagingMemory[i],
                         &_invBindOffsetSSBOMapped[i]);
    }
}

// ---------------------------------------------------------------------------
// Indirect Command Buffer (P4b)
// ---------------------------------------------------------------------------

void ResourceManager::initIndirectBuffer() {
    VkDeviceSize size = sizeof(IndirectBufferData);
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        _ctx->createVkBuffer(size,
                     VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
                     VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                     _indirectBuffer[i], _indirectBufferMemory[i]);
        VK_CHECK(vkMapMemory(_ctx->device, _indirectBufferMemory[i], 0, size, 0, &_indirectBufferMapped[i]));
        memset(_indirectBufferMapped[i], 0, static_cast<size_t>(size));
    }
}

// ---------------------------------------------------------------------------
// Descriptor Pool
// ---------------------------------------------------------------------------

void ResourceManager::initDescriptorPool() {
    // T1 (session-16): 32768 → 65536 — session-15 Fix#4 trial exhausted 32768 at 826s
    // DD=64 FSI. 2× headroom for retention-accumulation race-window; non-regressive on
    // combo (was pool-clean at 32768). Radeon 680M VRAM ~8GB → descriptor-pool memory
    // cost ~200 MB additional at 65536, negligible. Parametric cascade below (sizes[*]
    // + maxSets) scales linearly from this constant.
    // Session-23 buffer-doubling diagnostic: 2× (65536 → 131072) for bifurcation hypothesis
    constexpr uint32_t MAX_MATERIALS = 131072;

    VkDescriptorPoolSize sizes[3] = {};
    sizes[0].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
    sizes[0].descriptorCount = 4 * FRAMES_IN_FLIGHT + MAX_MATERIALS * FRAMES_IN_FLIGHT;  // scene UBOs + 2× material UBOs
    sizes[1].type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    // [POOLFULL] The sets that are made once (scene + HUD for every frame slot, one lighting set) are counted from the
    // scene layout itself. This sum was written out by hand and had been 13 too small since the two probe arrays of 16
    // joined the scene layout: the last material never fitted. A driver that counts exactly (AMD) then said "full" one
    // material BEFORE the guard in createMaterial, and the viewer closed (BoxName, 2026-07-27, 131070/131072).
    constexpr uint32_t LIGHTING_SET_SAMPLERS = 6;   // DeferredRenderer::initLightingPipeline, set 1
    sizes[1].descriptorCount = MAX_MATERIALS * FRAMES_IN_FLIGHT * 9 + LIGHTING_SET_SAMPLERS
                             + layoutDescriptorCount(_sceneDescriptorBindings.data(), _sceneDescriptorBindings.size(),
                                                     VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER) * 2 * FRAMES_IN_FLIGHT;
    // P3: light SSBO + P4: transform SSBO + P5b: joint SSBO + joint offset SSBO — each double-buffered
    // P-HUD: ×2 for HUD descriptor sets (same layout, different UBO)
    // v2 Phase 2A.2: +uuidHashSSBO → 5 SSBOs × 2 sets (scene + HUD) = 10 per frame.
    // OPENGIRL_GPU_SKIN_SPLIT: +invBind +invBindOffset → 7 storage SSBOs (bindings
    //   5,6,7,8,9,10,11) × 2 set-types (scene + HUD) = 14 per frame. The scene+HUD
    //   sets are the ONLY ones allocated from _sceneDescSetLayout (2 sites ×
    //   FRAMES_IN_FLIGHT = 4 sets); 7 × 4 = 28 == 14 * FRAMES_IN_FLIGHT. Under-sizing
    //   here (e.g. 12) fails vkAllocateDescriptorSets at init in BOTH OFF and ON modes.
    // [SKMERGE-XMAT]: +matIndex +matTable (bindings 13,14) → 9 × 2 set-types = 18.
    sizes[2].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    sizes[2].descriptorCount = sceneStorageDescriptorBudget(2 * FRAMES_IN_FLIGHT); // complete scene and HUD layouts

    VkDescriptorPoolCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    ci.flags = VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT;
    ci.poolSizeCount = 3;
    ci.pPoolSizes = sizes;
    ci.maxSets = 1 + 2 * FRAMES_IN_FLIGHT + MAX_MATERIALS * FRAMES_IN_FLIGHT;  // 1 lighting + 2 scene + 2 HUD + 2× materials
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &ci, nullptr, &_descriptorPool));

    // P8a-2/P8b-3: Track pool capacity
    _descriptorSetMax = MAX_MATERIALS;
}

// ---------------------------------------------------------------------------
// Session-17 Option E: material-destroy queue for render-thread-safe bulk destruction
//
// Fixes the intentional-leak workaround at TP cache-clear (OpenGirl.hs:2845 comment
// "DO NOT call rendererResetAllResources — AMD driver crashes on bulk vkDestroy*").
// Replaces bulk-destroy-on-UDP-thread with queue-drain-on-render-thread pattern,
// mirroring paletteInvalidQueueRef discipline. FIF-deferred free guarantees no
// UAF on in-flight command buffers.
// ---------------------------------------------------------------------------

void ResourceManager::queueMaterialDestroy(MaterialHandle handle) {
    if (handle == INVALID_MATERIAL) return;
    std::lock_guard<std::mutex> lock(_matDestroyQueueMutex);
    _pendingMaterialDestroy.push_back({handle, _destroyQueueFrameIdx + FRAMES_IN_FLIGHT});
}

void ResourceManager::queueMaterialDestroyBatch(const MaterialHandle* handles, uint32_t count) {
    if (!handles || count == 0) return;
    std::lock_guard<std::mutex> lock(_matDestroyQueueMutex);
    _pendingMaterialDestroy.reserve(_pendingMaterialDestroy.size() + count);
    const uint32_t notBefore = _destroyQueueFrameIdx + FRAMES_IN_FLIGHT;
    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] == INVALID_MATERIAL) continue;
        _pendingMaterialDestroy.push_back({handles[i], notBefore});
    }
    // A2 overflow alert: log (not drop) when queue grows suspiciously large.
    if (_pendingMaterialDestroy.size() > 100000) {
        fprintf(stderr, "[WARN] material destroy queue at %zu entries — investigate drain rate\n",
                _pendingMaterialDestroy.size());
    }
}

void ResourceManager::advanceFrameForDestroyQueue() {
    // Render-thread-only: call once per frame before drainPendingMaterialDestroy.
    _destroyQueueFrameIdx++;
}

void ResourceManager::drainPendingMaterialDestroy() {
    // Render-thread-only. Called at frame-boundary AFTER vkWaitForFences guarantees
    // FIF-N-1 frame is GPU-done. Drain entries whose notBeforeFrameIdx <= current.
    std::vector<PendingMaterialDestroy> readyEntries;
    std::vector<PendingMaterialDestroy> heldEntries;
    {
        std::lock_guard<std::mutex> lock(_matDestroyQueueMutex);
        if (_pendingMaterialDestroy.empty()) return;
        readyEntries.reserve(_pendingMaterialDestroy.size());
        heldEntries.reserve(_pendingMaterialDestroy.size());
        for (const auto& e : _pendingMaterialDestroy) {
            if (e.notBeforeFrameIdx <= _destroyQueueFrameIdx) {
                readyEntries.push_back(e);
            } else {
                heldEntries.push_back(e);
            }
        }
        _pendingMaterialDestroy.swap(heldEntries);
    }

    // Release materials outside the mutex; destroyMaterial acquires no additional lock,
    // but keeping work outside the queue mutex minimizes contention with UDP-side enqueue.
    for (const auto& e : readyEntries) {
        // Use gpuIdle=true: FIF-deferred window already guarantees GPU not in-flight.
        destroyMaterial(e.handle, /*gpuIdle=*/true);
    }
}

// ---------------------------------------------------------------------------
// P10E: Buffer memory pool — sub-allocate from large blocks to avoid
// exceeding maxMemoryAllocationCount (~4096). Each 32MB block holds
// hundreds of VBs/IBs with a single vkAllocateMemory call.
// ---------------------------------------------------------------------------

// Leak-fix (2026-06-25) Step 2 — env-cached residual bump-pool cap (bytes).
// Default BUFFER_POOL_DEFAULT_CAP_BYTES (1024MB); override with
// OPENGIRL_BUFFER_POOL_CAP_MB (megabytes). A value of 0 means "no cap" (restore
// the prior unbounded behavior). Cached on first read.
uint64_t ResourceManager::bufferPoolMaxBytes() const {
    static int64_t cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_BUFFER_POOL_CAP_MB");
        if (e && e[0]) {
            char* end = nullptr;
            unsigned long mb = std::strtoul(e, &end, 10);
            cached = static_cast<int64_t>(mb) * 1024 * 1024;  // 0 => uncapped
        } else {
            cached = static_cast<int64_t>(BUFFER_POOL_DEFAULT_CAP_BYTES);
        }
    }
    return static_cast<uint64_t>(cached);
}

int32_t ResourceManager::poolAllocate(uint32_t size, uint32_t alignment, uint32_t& outOffset) {
    // Try to find space in an existing LIVE block (skip dead/reclaimed slots,
    // whose VkDeviceMemory was freed back to the OS by poolFree). A dead slot has
    // memory == VK_NULL_HANDLE; we never bump-allocate into it.
    int32_t deadSlot = -1;  // first reclaimable index to reuse for a new block
    for (int32_t i = 0; i < static_cast<int32_t>(_bufferMemPool.size()); i++) {
        auto& block = _bufferMemPool[i];
        if (block.memory == VK_NULL_HANDLE) {     // reclaimed slot: not a live block
            if (deadSlot < 0) deadSlot = i;
            continue;
        }
        uint32_t aligned = (block.offset + alignment - 1) & ~(alignment - 1);
        if (aligned + size <= block.capacity) {
            outOffset = aligned;
            block.offset = aligned + size;
            block.refCount++;
            return i;
        }
    }

    // Need a new block
    uint32_t blockSize = BUFFER_POOL_BLOCK_SIZE;
    if (size > blockSize) blockSize = size;  // oversized buffer gets its own block

    // Leak-fix (2026-06-25) Step 2 — residual bump-pool hard CEILING. Before
    // minting a brand-new never-bounded 32MB+ HOST_VISIBLE block, refuse if it
    // would push the pool past BUFFER_POOL_MAX_BYTES. Surfaces as the SAME -1
    // currency the createBuffer unwind already handles cleanly (the consumer
    // audit proved every Renderer_CreateBuffer consumer 0-guards it => a skipped
    // mesh upload that retries next frame, never a 0-deref). With the host-atlas
    // spill (Step 1) in front, this should fire essentially never at DD128.
    {
        const uint64_t cap = bufferPoolMaxBytes();
        if (cap != 0 && _bufferMemPoolLiveBytes + blockSize > cap) {
            fprintf(stderr,
                "[VRAM-SKIP] poolAllocate refused new %u MB block: pool cap reached "
                "(live %llu MB + %u MB > cap %llu MB)\n",
                blockSize / (1024*1024),
                (unsigned long long)(_bufferMemPoolLiveBytes / (1024*1024)),
                blockSize / (1024*1024),
                (unsigned long long)(cap / (1024*1024)));
            return -1;
        }
    }

    MemoryPoolBlock block;
    block.capacity = blockSize;

    VkBufferCreateInfo bci = {};
    bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bci.size = blockSize;
    bci.usage = VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_INDEX_BUFFER_BIT;
    bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

    // Create a temporary buffer to query memory type (only needed once)
    if (_bufferMemPoolType == UINT32_MAX) {
        VkBuffer tmpBuf;
        VK_CHECK(JR_vkCreateBuffer(_ctx->device, &bci, nullptr, &tmpBuf));
        VkMemoryRequirements reqs;
        vkGetBufferMemoryRequirements(_ctx->device, tmpBuf, &reqs);
        _bufferMemPoolType = _ctx->findMemoryType(reqs.memoryTypeBits,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
        JR_vkDestroyBuffer(_ctx->device, tmpBuf, nullptr);
    }

    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = blockSize;
    ai.memoryTypeIndex = _bufferMemPoolType;
    // BUG-1 graceful (BoxName-hardening): this new-block vkAllocateMemory is the UNBOUNDED
    // 32MB-block fallback that grows until VRAM is exhausted -> a prime TestVenue OOM site. With
    // the graceful flag on, return -1 (alloc failure) instead of abort; the block is NOT
    // pushed to _bufferMemPool (no half-initialized block) and the caller unwinds + returns
    // INVALID_BUFFER. Flag off OR a non-OOM result keeps the original abort contract.
    {
        VkResult ar = vkAllocateMemory(_ctx->device, &ai, nullptr, &block.memory);
        if (ar != VK_SUCCESS) {
            fprintf(stderr,
                "[VRAM-SKIP] poolAllocate new %u MB block FAILED res=%d (total blocks: %zu)\n",
                blockSize / (1024*1024), (int)ar, _bufferMemPool.size());
            if (!gracefulBufferAlloc() || !resIsOOM(ar)) { VK_CHECK(ar); }
            return -1;
        }
    }
    {
        VkResult mr = vkMapMemory(_ctx->device, block.memory, 0, blockSize, 0, &block.mapped);
        if (mr != VK_SUCCESS) {
            if (!gracefulBufferAlloc() || !resIsOOM(mr)) { VK_CHECK(mr); }
            vkFreeMemory(_ctx->device, block.memory, nullptr);  // unwind the just-made alloc
            return -1;
        }
    }

    uint32_t aligned = 0;  // first allocation in block starts at 0
    outOffset = aligned;
    block.offset = aligned + size;
    block.refCount = 1;

    // Reuse a reclaimed (dead) slot if one exists, so the vector does not grow in
    // slot-count across the session. poolBlockIndex values stored on InternalBuffers
    // stay stable because we overwrite a slot in place rather than erase + shift.
    int32_t idx;
    if (deadSlot >= 0) {
        idx = deadSlot;
        _bufferMemPool[idx] = block;
    } else {
        idx = static_cast<int32_t>(_bufferMemPool.size());
        _bufferMemPool.push_back(block);
    }

    // Leak-fix (2026-06-25) Step 2 — account the just-minted block against the
    // cap. Decremented in poolFree's vkFreeMemory branch when the block drains.
    _bufferMemPoolLiveBytes += blockSize;

    fprintf(stdout, "[MemPool] New block #%d: %u MB (live blocks now, total slots: %zu, poolLive: %llu MB)\n",
            idx, blockSize / (1024*1024), _bufferMemPool.size(),
            (unsigned long long)(_bufferMemPoolLiveBytes / (1024*1024)));
    return idx;
}

void ResourceManager::poolFree(int32_t blockIndex) {
    if (blockIndex < 0 || blockIndex >= static_cast<int32_t>(_bufferMemPool.size())) return;
    auto& block = _bufferMemPool[blockIndex];
    if (block.refCount > 0) block.refCount--;
    // When a block fully drains, RELEASE its VkDeviceMemory back to the OS instead of
    // only resetting the bump pointer. This is the per-LOD-swap host leak fix: previously
    // these 32MB HOST_VISIBLE blocks were retained for the whole session (freed only in
    // cleanupBufferMemPool at shutdown), so the bump-only allocator's high-water mark was
    // the cumulative-ever total, not the concurrent-live working set. Under heavy LOD churn
    // a single still-live suballoc would pin each block, so blocks almost never reset and
    // every fall-through that did not fit minted a brand-new never-reclaimed block — the
    // ~34GB untracked HOST_VISIBLE growth (45GB+ private bytes; working set only ~2GB as
    // the cold mapped pages paged out). Marking memory == VK_NULL_HANDLE retires the slot;
    // poolAllocate skips dead slots when scanning and reuses the index for a future block,
    // keeping stored poolBlockIndex values stable (no vector erase/shift).
    if (block.refCount == 0 && block.memory != VK_NULL_HANDLE) {
        if (block.mapped) vkUnmapMemory(_ctx->device, block.memory);
        vkFreeMemory(_ctx->device, block.memory, nullptr);
        // Leak-fix (2026-06-25) Step 2 — release this block's bytes from the cap
        // accounting (mirrors the += on mint in poolAllocate). Guard against
        // underflow in case of any double-free.
        if (_bufferMemPoolLiveBytes >= block.capacity) _bufferMemPoolLiveBytes -= block.capacity;
        else                                           _bufferMemPoolLiveBytes = 0;
        block.memory = VK_NULL_HANDLE;
        block.mapped = nullptr;
        block.offset = 0;
        block.capacity = 0;
    }
}

void ResourceManager::cleanupBufferMemPool() {
    for (auto& block : _bufferMemPool) {
        if (block.memory != VK_NULL_HANDLE) {
            vkUnmapMemory(_ctx->device, block.memory);
            vkFreeMemory(_ctx->device, block.memory, nullptr);
        }
    }
    _bufferMemPool.clear();
}

// ---------------------------------------------------------------------------
// Static batching: Vertex/Index buffer atlas
// All VB/IB suballocate from large shared VkBuffers so draw call batching
// collapses 13K+ draws into ~300-500 indirect groups (one per material).
// ---------------------------------------------------------------------------

void ResourceManager::initAtlasBuffers() {
    // COMMIT-2: device-atlas promote-reserve size (MB). Default 8; =0 disables
    // (reserveCapacity=0 => reserveBase=capacity => byte-identical to commit-1).
    // Env-tunable so the live TestVenue gate can size it empirically against the
    // observed promoteStarved churn without a rebuild.
    uint32_t reserveMB = 8u;
    if (const char* env = og_getenv("OPENGIRL_TIER_RESERVE_MB")) {
        char* end = nullptr;
        unsigned long v = std::strtoul(env, &end, 10);
        if (end != env) reserveMB = static_cast<uint32_t>(v);
    }

    // [ATLAS-VA-SHIPPED] (lane-PUMP 2026-10-17; engine/atlas_va_policy.h). A DERIVED atlas size
    // (vramscale, no test knob, no explicit size dial) reserves VA up to the shipped size, so a small
    // card keeps growing under the unchanged budget gate. Init-time only: no frame node (growth stays
    // PIN_ENGINE in growAtlasIfNeeded). Opt-out OPENGIRL_ATLAS_DERIVED_MAX_SHIPPED=0 = the 1.2x reserve.
    const bool vaShippedOn = atlasEnvOn("OPENGIRL_ATLAS_DERIVED_MAX_SHIPPED");
    const auto envDialSet = [](const char* var) {   // a size atlasEnvSizeMB() would accept
        const char* e = og_getenv(var);
        if (!e || !e[0]) return false;
        char* end = nullptr;
        const unsigned long v = std::strtoul(e, &end, 10);
        return !(end == e || v == 0ul || v > 4095ul);
    };
    const bool testKnob = atlasTestMB() != 0u;
    const uint64_t vaFloorVertex = atlaspolicy::shippedFloorBytes(
        !testKnob && !envDialSet("OPENGIRL_VERTEX_ATLAS_MB"), vaShippedOn,
        static_cast<uint64_t>(vramscale::SHIPPED_VERTEX_ATLAS_MB) * 1024ull * 1024ull);
    const uint64_t vaFloorIndexShipped = atlaspolicy::shippedFloorBytes(
        !testKnob && !envDialSet("OPENGIRL_INDEX_ATLAS_MB"), vaShippedOn,
        static_cast<uint64_t>(vramscale::SHIPPED_INDEX_ATLAS_MB) * 1024ull * 1024ull);

    // [ATLAS-SMALL] (lane-PUMP 2026-10-19; atlas_va_policy.h): the small-card class and its H / V rules, decided here once.
    // Init-time only: no frame node. growAtlasIfNeeded reads the headroom (still PIN_ENGINE); the class reaches the Haskell
    // eviction through Renderer_GetVramScale's flags (0x40). Opt-outs: OPENGIRL_ATLAS_SMALL_TEX_HEADROOM=0 (H),
    // OPENGIRL_ATLAS_SMALL_INDEX_VA=0 (V), OPENGIRL_EVICT_HEADROOM_PAUSE_YIELD=0 (the eviction yield, read in Haskell).
    const uint32_t derivedVertexMB = vramscale::get().vertexAtlasMB;
    // (Not named `small`: the Windows SDK's rpcndr.h #defines small as char.)
    const bool smallCard = atlaspolicy::isSmall(
        !testKnob && !envDialSet("OPENGIRL_VERTEX_ATLAS_MB") && !envDialSet("OPENGIRL_INDEX_ATLAS_MB"),
        vaShippedOn, derivedVertexMB, vramscale::SHIPPED_VERTEX_ATLAS_MB);
    atlaspolicy::IndexRule indexRule = atlaspolicy::IndexRule::Shipped;
    const uint64_t vaFloorIndex = atlaspolicy::indexVaFloorBytes(smallCard, atlasEnvOn("OPENGIRL_ATLAS_SMALL_INDEX_VA"),
        vaFloorIndexShipped, atlaspolicy::virtualMaxBytes(vertexAtlasSize(), vaFloorVertex), &indexRule);
    // The growth headroom env is read here now (was growAtlasIfNeeded's own static): an explicit value wins exactly as before.
    const char* texEnv = og_getenv("OPENGIRL_ATLAS_GROW_TEX_HEADROOM_MB");
    const bool texEnvSet = texEnv && texEnv[0];
    atlaspolicy::TexRule texRule = atlaspolicy::TexRule::Default;
    const uint64_t texHeadroomMB = atlaspolicy::growTexHeadroomMB(texEnvSet,
        texEnvSet ? static_cast<uint64_t>(std::strtoull(texEnv, nullptr, 10)) : 0ull,
        smallCard, atlasEnvOn("OPENGIRL_ATLAS_SMALL_TEX_HEADROOM"), static_cast<uint64_t>(vramGovTexFloorMB()), &texRule);
    g_atlasGrowTexHeadroomMB.store(texHeadroomMB, std::memory_order_relaxed);
    g_atlasSmall.store(smallCard, std::memory_order_release);

    // [GEOBUDGET] VA rule (Duet item 68, Rule 1; engine/geo_budget_policy.h). A derived atlas's VA reserve may also reach what
    // the governor target could ever give it (target x the reproducible budget, heap x 900 per mille, minus the other atlas's
    // initial commit). VA only bounds growNext; every byte still binds through atlasBindWithinBudget. Init-time only, no
    // frame node. Both reserves must fit sparseAddressSpaceSize, else master's stand. Opt-out OPENGIRL_ATLAS_VA_FROM_BUDGET=0.
    uint64_t vaFloorVertexEff = vaFloorVertex, vaFloorIndexEff = vaFloorIndex;
    {
        const bool vDerived = !testKnob && !envDialSet("OPENGIRL_VERTEX_ATLAS_MB");
        const bool iDerived = !testKnob && !envDialSet("OPENGIRL_INDEX_ATLAS_MB");
        const bool vaOn = atlasEnvOn("OPENGIRL_ATLAS_VA_FROM_BUDGET");
        const uint64_t reproBudget = (static_cast<uint64_t>(vramscale::get().mainHeapMB) * vramscale::BUDGET_PERMILLE / 1000ull)
                                     * geobudget::MiB;
        const uint64_t vInit = vertexAtlasSize(), iInit = indexAtlasSize();
        const uint64_t vMaster = atlaspolicy::virtualMaxBytes(vInit, vaFloorVertex);
        const uint64_t iMaster = atlaspolicy::virtualMaxBytes(iInit, vaFloorIndex);
        constexpr uint64_t kVaGrain = 64ull * 1024ull;   // the sparse page on every fixture card; sparse.init rounds again
        geobudget::VaRule vRule = geobudget::VaRule::Master, iRule = geobudget::VaRule::Master;
        uint64_t vVa = geobudget::vaFromBudget(vDerived, vaOn, vMaster,
            geobudget::budgetVaCeilBytes(reproBudget, vramGovTargetPct(), iInit), atlaspolicy::kVaCapBytes, kVaGrain, &vRule);
        uint64_t iVa = geobudget::vaFromBudget(iDerived, vaOn, iMaster,
            geobudget::budgetVaCeilBytes(reproBudget, vramGovTargetPct(), vInit), atlaspolicy::kVaCapBytes, kVaGrain, &iRule);
        uint64_t addrSpace = 0;
        if (_ctx && _ctx->physicalDevice != VK_NULL_HANDLE) {
            VkPhysicalDeviceProperties pr{};
            vkGetPhysicalDeviceProperties(_ctx->physicalDevice, &pr);
            addrSpace = static_cast<uint64_t>(pr.limits.sparseAddressSpaceSize);
        }
        if (!geobudget::fitsAddressSpace(vVa, iVa, addrSpace) && (vVa != vMaster || iVa != iMaster)) {
            vVa = vMaster; iVa = iMaster;
            vRule = iRule = geobudget::VaRule::AddrSpace;
        }
        vaFloorVertexEff = vVa;   // virtualMaxBytes(size, vVa) == vVa: vVa >= the 1.2x reserve and <= the cap
        vaFloorIndexEff = iVa;
        fprintf(stdout, "[GEOBUDGET] INIT vaVertexMB=%llu (master %llu) vaIndexMB=%llu (master %llu) vRule=%s iRule=%s"
                " reproBudgetMB=%llu targetPct=%.0f sparseAddrSpaceMB=%llu (OPENGIRL_ATLAS_VA_FROM_BUDGET=0 opts out)\n",
            static_cast<unsigned long long>(vVa / geobudget::MiB), static_cast<unsigned long long>(vMaster / geobudget::MiB),
            static_cast<unsigned long long>(iVa / geobudget::MiB), static_cast<unsigned long long>(iMaster / geobudget::MiB),
            geobudget::vaRuleName(vRule), geobudget::vaRuleName(iRule),
            static_cast<unsigned long long>(reproBudget / geobudget::MiB), vramGovTargetPct() * 100.0f,
            static_cast<unsigned long long>(addrSpace / geobudget::MiB));
    }
    const char* yieldEnv = og_getenv("OPENGIRL_EVICT_HEADROOM_PAUSE_YIELD");   // parsed as MeshEviction.hs parses it
    const bool yieldOn = smallCard && !(yieldEnv && (std::strcmp(yieldEnv, "0") == 0 || std::strcmp(yieldEnv, "false") == 0));
    fprintf(stdout, "[ATLAS-SMALL] small=%d derivedVertexMB=%u texHeadroomMB=%llu texRule=%s indexVaFloorMB=%llu indexRule=%s yield=%s\n",
        smallCard ? 1 : 0, derivedVertexMB,
        static_cast<unsigned long long>(texHeadroomMB ? texHeadroomMB
            : std::max<uint64_t>(512ull, vramscale::get().budgetMB / 4u)),
        atlaspolicy::texRuleName(texRule),
        static_cast<unsigned long long>(vaFloorIndex / (1024ull * 1024ull)), atlaspolicy::indexRuleName(indexRule),
        yieldOn ? "small" : "off");

    auto createAtlas = [this, reserveMB](AtlasBuffer& atlas, uint32_t size, uint32_t align,
                              VkBufferUsageFlags usage, const char* name, uint64_t vaFloor) {
        atlas.capacity = size;
        atlas.initialCapacity = size;
        atlas.growth = {};
        atlas.nextOffset = 0;
        atlas.allocCount = 0;
        atlas.alignment = align;
        atlas.mapped = nullptr;

        // Carve the promote reserve off the TOP of the atlas, base aligned DOWN to
        // `align` so the normal region's bump ceiling is alignment-consistent and
        // no normal alloc ever crosses into the reserve. Refuse an absurd reserve
        // (>= half the atlas) -> disabled. reserveBase==capacity when disabled.
        uint64_t reserveBytes = static_cast<uint64_t>(reserveMB) * 1024u * 1024u;
        if (reserveBytes >= static_cast<uint64_t>(size) / 2u) reserveBytes = 0u;
        if (reserveBytes > 0u) {
            uint32_t rbase = static_cast<uint32_t>(
                ((static_cast<uint64_t>(size) - reserveBytes) / align) * align);
            atlas.reserveBase = rbase;
            atlas.reserveCapacity = size - rbase;   // >= reserveBytes (base rounded down)
        } else {
            atlas.reserveBase = size;
            atlas.reserveCapacity = 0;
        }
        atlas.reserveNextOffset = atlas.reserveBase;

        // SIZE-CLASS SLABS (2026-06-16): tile the normal region [0, reserveBase) into
        // 4 contiguous, disjoint size-class zones. maxBytes thresholds are shared
        // across both atlases; the per-zone BYTE BUDGET differs by atlas (measured
        // from the TestVenue [AtlasHist] distribution): the VERTEX atlas skews large
        // (building meshes dominate the bytes — SMALL ~5% / MED ~9% / LARGE ~26% /
        // HUGE ~60%), the INDEX atlas skews small (index meshes are individually
        // smaller — SMALL ~18% / MED ~30% / LARGE ~32% / HUGE the remainder, but a
        // real HUGE/LARGE building-index reservoir is kept so a big building's index
        // alloc still gets a contiguous slot). Each zone's base AND ceiling are
        // rounded UP to `align` (PBR_VERTEX_STRIDE=52 is NOT a power of two) so no
        // allocation ever straddles a zone boundary; the last zone's ceiling is
        // exactly reserveBase. classes[i].nextOffset starts at classes[i].base.
        const bool isVertex = (align == PBR_VERTEX_STRIDE);
        // maxBytes per class (shared): SMALL<=64K, MED<=256K, LARGE<=1M, HUGE=rest.
        const uint32_t classMax[ATLAS_NUM_CLASSES] = {
            64u * 1024u, 256u * 1024u, 1024u * 1024u, UINT32_MAX };
        // Byte-budget fractions of [0, reserveBase), per atlas. HUGE = remainder
        // (the last zone always runs to reserveBase regardless of its fraction, so
        // 0.60 / 0.20 here are documentary — the explicit last-zone branch wins).
        const std::array<double, ATLAS_NUM_CLASSES> frac = isVertex
            ? std::array<double, ATLAS_NUM_CLASSES>{ 0.05, 0.09, 0.26, 0.60 }
            : std::array<double, ATLAS_NUM_CLASSES>{ 0.18, 0.30, 0.32, 0.20 };
        auto alignUp = [align](uint64_t v) -> uint32_t {
            return static_cast<uint32_t>(((v + align - 1) / align) * align);
        };
        // FORCING LANE (2026-07-25 contiguity arc) — throwaway TEST scaffolding,
        // DEFAULT-OFF, delete when the arc closes. OPENGIRL_ATLAS_TESTCAP_MB=N
        // tiles the size-class zones over only the first N MB, leaving the
        // VkBuffer itself at full size. That reproduces the crowded-venue
        // contiguity failure (allocator saturates, holes fragment, class-3 allocs
        // fail) at a QUIET venue in seconds, so relocation can be proven — and
        // negative-controlled with OPENGIRL_ATLAS_RELOCATE=0 — without needing a
        // 70-avatar crowd. Required for gate 4's injection lane, and it is the
        // only way BoxName can exercise this at all on demand.
        // Off (0/unset) => byte-identical to before.
        uint32_t normalEnd = atlas.reserveBase; // first byte NOT in the zones
        {
            static const uint32_t sTestCapMB = []() -> uint32_t {
                const char* e = og_getenv("OPENGIRL_ATLAS_TESTCAP_MB");
                if (!e) return 0u;
                long v = std::atol(e);
                return (v > 0 && v < 65536) ? static_cast<uint32_t>(v) : 0u;
            }();
            if (sTestCapMB != 0u) {
                uint64_t capBytes = static_cast<uint64_t>(sTestCapMB) * 1024ull * 1024ull;
                if (capBytes < normalEnd) {
                    normalEnd = alignUp(capBytes);
                    fprintf(stdout,
                        "[Atlas] %s TEST CAP ACTIVE: zones tiled over %u MB of %u MB "
                        "(OPENGIRL_ATLAS_TESTCAP_MB) — DIAGNOSTIC BUILD, not a shipping config\n",
                        name, sTestCapMB, size / (1024u * 1024u));
                }
            }
        }
        // frac[] are PER-ZONE byte budgets (they sum to 1.0), so the ceiling of zone i
        // is the CUMULATIVE partial-sum boundary alignUp((frac[0]+..+frac[i]) * normalEnd).
        // Using frac[i] directly (non-cumulative) would give each zone only
        // frac[i]-frac[i-1] of the space, collapsing MED/LARGE far below their budget.
        uint32_t cursor = 0;
        double cumFrac = 0.0;
        for (uint32_t i = 0; i < ATLAS_NUM_CLASSES; ++i) {
            uint32_t base = alignUp(cursor);
            uint32_t ceiling;
            cumFrac += frac[i];
            if (i + 1 == ATLAS_NUM_CLASSES) {
                ceiling = normalEnd; // last zone runs exactly to reserveBase
            } else {
                uint64_t want = static_cast<uint64_t>(cumFrac * static_cast<double>(normalEnd));
                ceiling = alignUp(want);
            }
            // Clamp so zones stay ordered + disjoint even under rounding pressure.
            if (base > normalEnd) base = normalEnd;
            if (ceiling < base) ceiling = base;
            if (ceiling > normalEnd) ceiling = normalEnd;
            atlas.classes[i].base = base;
            atlas.classes[i].ceiling = ceiling;
            atlas.classes[i].nextOffset = base;
            atlas.classes[i].topOffset = ceiling; // R2 two-ended: top cursor starts at the ceiling
            atlas.classes[i].maxBytes = classMax[i];
            atlas.classes[i].freeList.clear();
            cursor = ceiling;
        }

        // The VA reserve. Was min(UINT32_MAX-65535, size + size/5) for every atlas: on the 4 GB AMD
        // iGPU that capped the derived 896/149 MB atlases at 1,075/178.75 MB with the budget gate
        // still open. [ATLAS-VA-SHIPPED] raises a derived atlas's reserve to the shipped size.
        const VkDeviceSize virtualMax=static_cast<VkDeviceSize>(
            atlaspolicy::virtualMaxBytes(static_cast<uint64_t>(size),vaFloor));
        // [ATLAS-SHRINK] commit in releasable chunks: 32 MB vertex / 32 MB index, the
        // same granule growAtlasIfNeeded appends in. A chunk whose whole range is
        // free in the allocator can then be handed back to the driver on its own.
        // ROUND 4d (2026-09-14, owner's 3070 @ 4K in a busy region after round 4c): the vertex granule
        // was 128 MB and the 1.8 GB of free atlas was FRAGMENTED -- 23 live regions across
        // 29 chunks, maxContig 240 MB, `no_fully_free_chunk` every 10 s, 17 chunks refused.
        // At 32 MB most of that free space lies in whole chunks. Cost: ~114 VkDeviceMemory
        // objects for a 3.6 GB vertex atlas instead of 29 (limit 4096), the init append is
        // still ONE batched sparse submit, carve/release stays one chunk per tick, and a
        // recommit-on-growth moves 32 MB per grow tick (burst mode on).
        const VkDeviceSize shrinkChunk=32ull*1024ull*1024ull;
        /* [ATLAS-P1 lane M 10-03] the granule is a multiple of lcm(page, align) (vertex 32.5 MiB, index 32 MiB): a 32 MiB
         * vertex granule left 104 of 112 chunk edges off the 52-byte stride, every carve stranded a sliver in the chunk
         * below, and compaction looped on those chunks (owner FRI 4K: 45 / 54 resident chunks held no mesh). Opt-out
         * OPENGIRL_ATLAS_GRANULE_ALIGN=0 = the old 32 MiB granule. */
        static const bool s_granuleAlign=[] { const char* e=og_getenv("OPENGIRL_ATLAS_GRANULE_ALIGN"); return !(e && e[0]=='0' && e[1]=='\0'); }();
        if (_ctx->sparseAtlasSupported && virtualMax>size &&
                atlas.sparse.init(_ctx,size,virtualMax,usage,shrinkChunk,s_granuleAlign?align:0)) {
            fprintf(stdout,"[ATLAS-GRANULE] pool=%s chunkBytes=%llu pageBytes=%llu align=%u granuleAlign=%d edgeAligned=%d\n",
                name,(unsigned long long)atlas.sparse.chunkBytes(),(unsigned long long)atlas.sparse.pageSize(),align,
                s_granuleAlign?1:0,(align<=1 || atlas.sparse.chunkBytes()%align==0)?1:0);
            atlas.buffer=atlas.sparse.buffer();atlas.memory=VK_NULL_HANDLE;
            atlas.growth.base=static_cast<uint32_t>(((static_cast<uint64_t>(size)+align-1)/align)*align);
            atlas.growth.nextOffset=atlas.growth.base;
            atlas.growth.ceiling=atlas.growth.base;atlas.growth.topOffset=atlas.growth.base;
            fprintf(stdout,"[ATLAS-GROW] pool=%s sparse=1 initialMB=%.3f maximumMB=%.3f pageKB=%.0f\n",
                name,size/1048576.0,atlas.sparse.maximum()/1048576.0,atlas.sparse.pageSize()/1024.0);
            fprintf(stdout,"[ATLAS-VA] pool=%s shippedFloorMB=%.0f reserve=%s maximumMB=%.3f (OPENGIRL_ATLAS_DERIVED_MAX_SHIPPED=0 = 1.2x)\n",
                name,vaFloor/1048576.0,
                virtualMax>static_cast<VkDeviceSize>(size)+size/5ull?"shipped":"1.2x",
                atlas.sparse.maximum()/1048576.0);
        } else {
            _ctx->createVkBuffer(size, usage | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                atlas.buffer, atlas.memory);
        }

        fprintf(stdout, "[Atlas] %s: %u MB DEVICE_LOCAL, alignment %u bytes, "
                "promote-reserve %u MB (base %u)\n",
                name, size / (1024 * 1024), align,
                atlas.reserveCapacity / (1024 * 1024), atlas.reserveBase);
        fprintf(stdout, "[Atlas] %s slab zones: "
                "SMALL[%u,%u)=%uMB MED[%u,%u)=%uMB LARGE[%u,%u)=%uMB HUGE[%u,%u)=%uMB\n",
                name,
                atlas.classes[0].base, atlas.classes[0].ceiling,
                (atlas.classes[0].ceiling - atlas.classes[0].base) / (1024 * 1024),
                atlas.classes[1].base, atlas.classes[1].ceiling,
                (atlas.classes[1].ceiling - atlas.classes[1].base) / (1024 * 1024),
                atlas.classes[2].base, atlas.classes[2].ceiling,
                (atlas.classes[2].ceiling - atlas.classes[2].base) / (1024 * 1024),
                atlas.classes[3].base, atlas.classes[3].ceiling,
                (atlas.classes[3].ceiling - atlas.classes[3].base) / (1024 * 1024));
    };

    // ATLAS RAILS: vertexAtlasSize()/indexAtlasSize() return the shipped constants
    // unless OPENGIRL_ATLAS_TEST_MB is set (synthetic low-ceiling witness demo).
    createAtlas(_vertexAtlas, vertexAtlasSize(), PBR_VERTEX_STRIDE,
                VK_BUFFER_USAGE_VERTEX_BUFFER_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, "Vertex", vaFloorVertexEff);
    createAtlas(_indexAtlas, indexAtlasSize(), INDEX_ALIGNMENT,
                VK_BUFFER_USAGE_INDEX_BUFFER_BIT, "Index", vaFloorIndexEff);

    // Allocate handle pool entries so atlas VkBuffers can be referenced by DrawBatch
    _vertexAtlasHandle = _bufferPool.allocate();
    auto* vEntry = _bufferPool.get(_vertexAtlasHandle);
    if (vEntry) {
        vEntry->buffer = _vertexAtlas.buffer;
        vEntry->size = vertexAtlasSize();
        vEntry->isAtlasSuballoc = false;  // this IS the atlas, not a suballoc
    }

    _indexAtlasHandle = _bufferPool.allocate();
    auto* iEntry = _bufferPool.get(_indexAtlasHandle);
    if (iEntry) {
        iEntry->buffer = _indexAtlas.buffer;
        iEntry->size = indexAtlasSize();
        iEntry->isAtlasSuballoc = false;
    }
    bumpBufferLayoutGen();   // [JSSBO-CD] atlas (re)created
}

// [ATLAS-GROW]/[ATLAS-SHRINK] the one budget test both directions obey (2026-09-13).
// `delta` is the device bytes about to be bound. Refuses when the driver has no
// budget, when the heap is already over it, when the existing 25%-of-budget texture
// headroom would not survive, and -- THE HARD RULE -- when the bind would put the
// heap over the governor target (OPENGIRL_VRAM_TARGET_PCT of budget). Crossing the
// target is treated as a bug, not a state to recover from, so no bind may cause it.
// [ATLAS-VA-SHIPPED] the body now lives in atlas_va_policy.h (unchanged) so the selftest runs it.
static bool atlasBindWithinBudget(VkDeviceSize budget, VkDeviceSize occupied,
                                  VkDeviceSize delta, VkDeviceSize headroom,
                                  const char** why) {
    return atlaspolicy::bindWithinBudget(budget, occupied, delta, headroom, vramGovTargetPct(), why);
}

// [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1). _ctx->sparseAtlasSupported and each atlas's heap are fixed at init.
uint32_t ResourceManager::atlasHeapIndex(bool index) const {
    const AtlasBuffer& a = index ? _indexAtlas : _vertexAtlas;
    if (!_ctx || !_ctx->sparseAtlasSupported || !a.sparse.buffer()) return UINT32_MAX;
    return a.sparse.heapIndex();
}

// growAtlasIfNeeded's test for the next step of one pool, solved for `occupied`: the same budget clamp, headroom and
// target the gate uses. Steps per atlaspolicy::growNext: Index 32 MB, Vertex 128 MB. Witness arithmetic only, no state.
float ResourceManager::atlasGrowLimitMB(float heapBudgetMB, bool index) const {
    const double budget = std::min<double>(heapBudgetMB, static_cast<double>(vramscale::get().budgetMB));
    const double hr = static_cast<double>(g_atlasGrowTexHeadroomMB.load(std::memory_order_relaxed));
    const double headroom = hr > 0.0 ? hr : std::max(512.0, budget / 4.0);
    const double reqMB = index ? 32.0 : 128.0;
    return static_cast<float>(std::min(budget - headroom - reqMB, budget * vramGovTargetPct() - reqMB));
}

void ResourceManager::growAtlasIfNeeded(uint64_t frame) {
    // Preserve headroom for the existing <0.80 avatar admission band before
    // the unchanged0.92 protection valve /0.93 mesh pump stop are reached.
    if (!_ctx->sparseAtlasSupported || frame%8) return;
    // PIN_ENGINE: finish catch-up before the next Haskell admission decision.
    // One chunk per check let a loading burst cross the 0.92 release valve
    // while more authorized, budgeted capacity was still available.
    static const bool burst=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_GROW_BURST");
        return !e || e[0]!='0';
    }();
    constexpr VkDeviceSize MB=1024ull*1024ull;
    // 2026-09-13 (owner's RTX 3070 @ 4K: 101% VRAM, 43 MB of real textures resident,
    // 7 fps on an EMPTY sim after one crowded stop): the growth gate kept only 128 MB
    // of headroom, so the atlas grew until the card was full and the texture
    // governor was left nothing -- every pass then paid the driver's PCIe paging
    // (bloom 46 ms, gbuffer 32 ms for 114 draws). The atlas may grow only while at
    // least a quarter of the budget (never less than 512 MB) would STILL be free for
    // textures / framebuffers after the growth. Resolution-aware by construction:
    // the 4K residual is already inside `occupied`. Env override for A/B.
    // [ATLAS-SMALL] (lane-PUMP 2026-10-19): the env is read once in initAtlasBuffers now (atlaspolicy::growTexHeadroomMB),
    // with the same parse; an explicit OPENGIRL_ATLAS_GROW_TEX_HEADROOM_MB still wins. On a SMALL card the default is the
    // governor's texture floor (the H rule). 0 = the max(512 MB, budget/4) default below, as before.
    const VkDeviceSize texHeadroomMB=g_atlasGrowTexHeadroomMB.load(std::memory_order_relaxed);
    auto readBudget=[&](const AtlasBuffer& a, VkDeviceSize& budget, VkDeviceSize& occupied) {
        VkPhysicalDeviceMemoryBudgetPropertiesEXT bud{VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_BUDGET_PROPERTIES_EXT};
        VkPhysicalDeviceMemoryProperties2 props{VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_PROPERTIES_2};
        props.pNext=&bud;vkGetPhysicalDeviceMemoryProperties2(_ctx->physicalDevice,&props);
        const uint32_t heap=a.sparse.heapIndex();
        budget=std::min(bud.heapBudget[heap],static_cast<VkDeviceSize>(vramscale::get().budgetMB)*MB);
        occupied=bud.heapUsage[heap];
    };
    for (uint32_t which=0;which<2;++which) {
        AtlasBuffer& a=which?_indexAtlas:_vertexAtlas;
        /* [ATLAS-P2] RECOMMIT ON DEMAND: an allocation failure since the last tick (fullCount advanced) with a quarantined
         * chunk in hand arms STEP A below 80 % too -- a contiguity failure is answered by a recommit, not a host spill. A
         * recommit already in flight keeps it armed until it lands. Budget-gated exactly as before. */
        bool demandArm=false;
        {
            const uint64_t fc=a.fullCount.load(std::memory_order_relaxed);
            demandArm=atlasRecommitOnFullOn() && fc!=g_atlasLastFullSeen[which?1:0] && !a.quarantine.empty();
            g_atlasLastFullSeen[which?1:0]=fc;
        }
        for (;;) {
            const auto usage=getAtlasUsageStats();
            const uint32_t used=which?usage.indexUsedBytes:usage.vertexUsedBytes;
            const uint32_t allocCap=which?usage.indexCapacity:usage.vertexCapacity;
            // ROUND 5: arm on BOUND pressure. `used`/`allocCap` both count quarantine
            // placeholders, so once the shrink lane has returned a few hundred MB the
            // ratio reads >= 80% permanently and STEP A would recommit every tick --
            // the shrink and grow lanes would pump against each other forever
            // (recommitTotal climbing with nothing asking for space). Subtracting the
            // placeholders from both sides asks the real question: is the space that is
            // actually BOUND running out? If it is, STEP A's recommit is exactly right.
            const uint64_t quarB=atlasQuarantinedBytes(a);
            const uint64_t effUsed=used>quarB?static_cast<uint64_t>(used)-quarB:0;
            const uint64_t effCap =allocCap>quarB?static_cast<uint64_t>(allocCap)-quarB:0;
            const bool recommitInFlight=!a.quarantine.empty() &&
                a.sparse.chunk(a.quarantine.back().chunk).state==SparseAtlasStorage::ChunkState::Binding;
            if (!a.sparse.buffer() || !allocCap || !effCap || (effUsed*100<effCap*80 && !demandArm && !recommitInFlight))break;
            if (demandArm && effUsed*100<effCap*80) { ++g_atlasRecommitOnFull[which?1:0]; demandArm=false; }
            VkDeviceSize budget=0,occupied=0;
            readBudget(a,budget,occupied);
            const VkDeviceSize headroom=texHeadroomMB?texHeadroomMB*MB:std::max<VkDeviceSize>(512*MB,budget/4);
            /* [F4] STEP A only (the append below keeps `headroom`): an explicit env / the small-card rule still wins. */
            const VkDeviceSize recommitHeadroom=atlaspolicy::recommitHeadroomBytes(texHeadroomMB,budget,
                static_cast<uint64_t>(vramGovTexFloorMB()),atlasRecommitGovFloorOn());
            const char* why="ok";
            // [ATLAS-SHRINK] STEP A: a quarantined chunk is capacity we already own the
            // address range for -- recommit it (LIFO) before appending anything new.
            // While the quarantine is non-empty no append may run: an append raises
            // growth.ceiling over a carved growth chunk and would expose unbound pages.
            if (!a.quarantine.empty()) {
                if (_atlasQuiesceTicks.load(std::memory_order_relaxed)>0) break;   // ROUND 3: hands off after a clear
                AtlasBuffer::Quarantine& q=a.quarantine.back();
                using CS=SparseAtlasStorage::ChunkState;
                const CS st=a.sparse.chunk(q.chunk).state;
                if (st==CS::Unbinding) break;                       // release still in flight: next tick
                if (st==CS::Released) {
                    // ROUND 3: SUBMIT the bind now, hand the range back on a later tick
                    // once poll() reports it resident. Never a fence wait on this lane.
                    const VkDeviceSize delta=q.hi-q.lo;
                    if (!atlasBindWithinBudget(budget,occupied,delta,recommitHeadroom,&why)) {
                        // [GOV-YARDSTICK] with a chunk in quarantine a recommit is this pool's only way to grow
                        // (no append may run), so its refusal counts like a refused append.
                        g_atlasGrowRefusedCum[which?1:0].fetch_add(1,std::memory_order_relaxed);
                        if (frame%120==0)std::printf("[ATLAS-SHRINK] f=%llu pool=%s recommit=refused why=%s chunkMB=%.0f usedMB=%.0f budgetMB=%.0f\n",
                            static_cast<unsigned long long>(frame),which?"Index":"Vertex",why,delta/double(MB),occupied/double(MB),budget/double(MB));
                        break;
                    }
                    if (!a.sparse.recommit(q.chunk)) {
                        std::fprintf(stderr,"[ATLAS-SHRINK] f=%llu pool=%s recommit=submit_failed vk=%d chunk=%u\n",
                            static_cast<unsigned long long>(frame),which?"Index":"Vertex",a.sparse.lastResult(),q.chunk);
                    }
                    break;
                }
                if (st==CS::Binding) {
                    if (!a.sparse.poll(q.chunk)) break;             // fence not yet signalled
                    if (a.sparse.chunk(q.chunk).state!=CS::Resident) {
                        std::fprintf(stderr,"[ATLAS-SHRINK] f=%llu pool=%s recommit=failed vk=%d chunk=%u\n",
                            static_cast<unsigned long long>(frame),which?"Index":"Vertex",a.sparse.lastResult(),q.chunk);
                        break;
                    }
                }
                // Resident: either the bind just completed, or the placeholder was never
                // released -- either way the range can go back to the allocator now.
                const uint32_t chunkIdx=q.chunk;const uint32_t lo=q.lo,hi=q.hi;const bool wasReleased=q.released;
                atlasRestoreQuarantineTop(a);   // pops q -- do not touch it after this
                a.shrinkLastRecommitFrame=frame;
                if (wasReleased) a.shrinkRecommitTotalMB+=(hi-lo)/MB;
                std::printf("[ATLAS-SHRINK] f=%llu pool=%s recommit=%s chunk=%u rangeMB=%.0f-%.0f residentMB=%.0f committedMB=%.0f pressure=%.3f quarantined=%zu\n",
                    static_cast<unsigned long long>(frame),which?"Index":"Vertex",wasReleased?"bound":"restored",chunkIdx,
                    lo/double(MB),hi/double(MB),a.sparse.resident()/double(MB),a.sparse.committed()/double(MB),
                    used/double(allocCap),a.quarantine.size());
                std::fflush(stdout);
                continue;   // re-sample pressure with the restored capacity
            }
            const VkDeviceSize old=a.sparse.committed();
            const VkDeviceSize next=atlaspolicy::growNext(old,a.sparse.maximum(),a.sparse.pageSize(),which!=0);
            if (next<=old)break;
            if (!atlasBindWithinBudget(budget,occupied,next-old,headroom,&why)) {
                g_atlasGrowRefusedCum[which?1:0].fetch_add(1,std::memory_order_relaxed);   // [GOV-YARDSTICK] witness
                if (frame%120==0)std::printf("[ATLAS-GROW] f=%llu pool=%s result=budget_refused why=%s beforeMB=%.3f requestMB=%.3f usedMB=%.3f budgetMB=%.3f texHeadroomMB=%.0f targetPct=%.0f\n",
                    static_cast<unsigned long long>(frame),which?"Index":"Vertex",why,old/double(MB),(next-old)/double(MB),occupied/double(MB),budget/double(MB),headroom/double(MB),vramGovTargetPct()*100.0f);
                break;
            }
            // No atlas/scene/mesh lock spans an allocation or queue operation. Workers
            // continue to see the old allocator ceiling until the bind fence completes.
            if (!a.sparse.append(next)) {
                std::fprintf(stderr,"[ATLAS-GROW] f=%llu pool=%s result=append_failed vk=%d\n",
                    static_cast<unsigned long long>(frame),which?"Index":"Vertex",a.sparse.lastResult());
                break;
            }
            {
                std::lock_guard<std::mutex> lock(a.mutex);
                a.capacity=static_cast<uint32_t>(next);
                a.growth.ceiling=static_cast<uint32_t>((next/a.alignment)*a.alignment);
                a.growth.topOffset=a.growth.ceiling;
            }
            // prepareFrame has completed the prior engine handoff. The global handle
            // keeps its VkBuffer identity; only its truthful committed size advances.
            auto* handle=_bufferPool.get(which?_indexAtlasHandle:_vertexAtlasHandle);
            if (handle)handle->size=next;
            bumpBufferLayoutGen();   // [JSSBO-CD] atlas committed size changed (DRAWRANGE capacity)
            std::printf("[ATLAS-GROW] f=%llu pool=%s result=bound beforeMB=%.3f afterMB=%.3f deltaMB=%.3f usedMB=%.3f budgetMB=%.3f pressureBefore=%.6f identity=stable_buffer_offsets\n",
                static_cast<unsigned long long>(frame),which?"Index":"Vertex",old/double(MB),next/double(MB),(next-old)/double(MB),occupied/double(MB),budget/double(MB),used/double(allocCap));
            std::fflush(stdout);
            if (!burst) break; // Exact previous one-chunk policy for the OFF arm.
            // Each iteration strictly increases committed capacity, bounded by the
            // original maximum. Re-sample allocation pressure and driver budget.
        }
    }
}

// ===========================================================================
// [ATLAS-SHRINK] (2026-09-13) -- give free atlas pages back to the driver.
//
// THE PROBLEM IT CLOSES (owner's RTX 3070 8 GB @ 4K, club with 10 avatars):
//   [POOL-SPLIT] usedMB=6521 budgetMB=6749 vramP=97% texTrue=1645 atlasCmt=2762
//   [ATLAS-TRIGGER] ... freeMB=1796.9 regions=72
// 1.8 GB of FREE space inside a 2.76 GB atlas commit that could never be returned:
// the commit was one allocation and the atlas only ever grew. The texture governor
// evicted the crowd for nothing while the driver paged over PCIe.
//
// MECHANISM. The sparse atlas is now committed in chunks (128 MB vertex / 32 MB
// index, one VkDeviceMemory each). A chunk whose WHOLE range is free in the
// allocator -- the tail of a zone's virgin gap, the tail of the growth region, or
// the inside of one coalesced free-list hole -- is carved out as a PLACEHOLDER
// allocation (tick N: nothing can be placed there from that instant), then on the
// NEXT tick its pages are unbound and the allocation freed (tick N+1). The one-tick
// quarantine sits on top of the FIF-deferred frees that already guarantee no
// submitted command references a freed region: by tick N+1 (>= 8 frames later,
// every in-flight fence waited) nothing on the GPU can read the range. Reads of an
// unbound sparse page are defined to return zero on residency-capable devices, so
// even a stale reference could not fault; there are none by construction.
//
// SAFETY / HYSTERESIS.
//   * Never touches a page holding a live region: eligibility is decided under
//     atlas.mutex against the same free-list / cursor state the allocator uses.
//   * At most ONE chunk released per tick (one page-batch), one carve per tick.
//   * Only while the texture governor is SHEDDING (used > 93% of budget), and only
//     while the atlas would still be >= 25% free AFTER the carve (the placeholder
//     counts as used, so this is measured on the number the mesh pump reads). The
//     grow gate arms at >= 80% used. 75% vs 80% + chunk granularity + a recommit
//     cooldown = the two cannot alternate on one reading. The mesh pump's own
//     valves (0.88 throttle / 0.93 stop) sit above both, so a shrink can never
//     re-arm the two-valve pump/eviction deadlock (band memo, 2026-09-08).
//   * Recommit is the first thing growth does (LIFO), gated by the same budget
//     test as an append, so a released chunk comes back before the atlas asks the
//     driver for anything new.
// ===========================================================================
void ResourceManager::shrinkAtlasIfNeeded(uint64_t frame) {
    if (!_ctx->sparseAtlasSupported || (frame%8)!=4) return;   // interleaved with the grow tick
    static const bool enabled=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_SHRINK");   // opt-OUT only
        return !e || e[0]!='0';
    }();
    if (!enabled) return;
    constexpr VkDeviceSize MB=1024ull*1024ull;
    constexpr uint64_t RECOMMIT_COOLDOWN_FRAMES=600;   // ~10 s at 60 fps: no carve soon after a recommit
    // ROUND 3 QUIESCE: after engine init and after every TextureClearAll (login arrival,
    // teleport) this lane keeps its hands off the atlas for ~600 frames. In-flight
    // fences are still polled above nothing else runs.
    if (_atlasQuiesceTicks.load(std::memory_order_relaxed)>0) {
        g_atlasArrivalFrame=frame;   /* [ATLAS-1b(b)] an arrival (login / TP clear / init): the hold window restarts */
        _atlasQuiesceTicks.fetch_sub(1,std::memory_order_relaxed);
        // ROUND 5: a quiesce means a clear or an init, so any published compaction
        // window names a chunk whose contents are gone. Abandon it -- the render lane
        // checks the state before it walks, so nothing is left half-handed-over.
        for (AtlasBuffer* a:{&_vertexAtlas,&_indexAtlas}) {
            a->compactTarget.store(0,std::memory_order_release);
            a->compactState.store(0,std::memory_order_release);
            a->compactWaitTicks=0;a->compactPassesOnChunk=0;a->compactLastChunk=UINT32_MAX;
            a->compactSkip.clear();
        }
        return;
    }
    const bool shedding=_atlasShedding.load(std::memory_order_relaxed);
    /* [ATLAS-1b(b) lane M 10-03, Envy 08:3x] every sparse UNBIND submit on the graphics queue costs the owner a 150-444 ms
     * present block while loading (42 / 42 load stalls on the submit tick). Hold unbind submits AND carves while loading
     * (arrival window or assets in flight) unless the device is over budget; in-flight unbinds are still polled. */
    const bool assetsLoading=_atlasAssetsLoading.load(std::memory_order_relaxed);
    const bool overBudget=_atlasOverBudget.load(std::memory_order_relaxed);
    const bool loadingNow=atlas_release::loading_now(frame,g_atlasArrivalFrame,600,assetsLoading);
    const bool holdUnbind=atlas_release::hold_unbind(atlasUnbindHoldOn(),loadingNow,overBudget);
    if (holdUnbind!=g_atlasHolding) {
        if (holdUnbind) { g_atlasHoldSince=frame; ++g_atlasHoldEvents; }
        else { const uint64_t held=frame-g_atlasHoldSince; if (held>g_atlasHoldMaxFrames) g_atlasHoldMaxFrames=held; }
        std::printf("[ATLAS-HOLD] %s f=%llu reason=%s overBudget=%d heldFrames=%llu holdTicks=%llu events=%llu"
                    " vResidentMB=%.0f iResidentMB=%.0f\n",
            holdUnbind?"start":"end",static_cast<unsigned long long>(frame),
            holdUnbind?(assetsLoading?"assets":"arrival"):(overBudget?"over_budget":"loaded"),overBudget?1:0,
            static_cast<unsigned long long>(holdUnbind?0:frame-g_atlasHoldSince),(unsigned long long)g_atlasHoldTicks,
            (unsigned long long)g_atlasHoldEvents,_vertexAtlas.sparse.resident()/double(MB),_indexAtlas.sparse.resident()/double(MB));
        std::fflush(stdout);
        g_atlasHolding=holdUnbind;
    }
    if (holdUnbind) ++g_atlasHoldTicks;
    const uint64_t govUB=_atlasGovUsedBudget.load(std::memory_order_relaxed);   /* [IDXKEEP] one read per tick */
    const uint64_t govUsedMB=govUB>>32, govBudgetMB=govUB&0xFFFFFFFFull;
    {   static bool s_idxKeepModeSaid=false;
        if (!s_idxKeepModeSaid) {
            s_idxKeepModeSaid=true;
            std::printf("[IDX-KEEP] mode=%s (OPENGIRL_ATLAS_INDEX_LOAD_KEEP=0 = the old carve test) f=%llu\n",
                atlasIndexLoadKeepOn()?"ON":"OFF",static_cast<unsigned long long>(frame));
            std::fflush(stdout);
        }
    }
    for (uint32_t which=0;which<2;++which) {
        AtlasBuffer& a=which?_indexAtlas:_vertexAtlas;
        if (!a.sparse.buffer() || !a.sparse.chunkBytes()) continue;
        const char* name=which?"Index":"Vertex";
        // ROUND 5 [ATLAS-COMPACT]: pack the emptiest resident chunk so the carve
        // below has a fully-free chunk to take. Enqueue-only on this thread; the
        // render lane executes and this tick closes the pass.
        atlasCompactTick(which,a,frame,shedding);
        // PHASE 1: release a placeholder carved on an EARLIER tick (one per tick).
        // ROUND 3: the release is SUBMITTED on one tick and its fence POLLED on later
        // ticks -- this lane never blocks on the GPU. One chunk in flight per atlas.
        /* [ATLAS-P2 lane M 10-03] RELEASE BURST under pressure: while the governor sheds, every placeholder carved on an
         * earlier tick is SUBMITTED and every in-flight unbind POLLED this tick (each its own bind + fence; still never a
         * fence wait on this lane). Not shedding: the old one-per-tick pacing. Opt-out OPENGIRL_ATLAS_RELEASE_BURST=0. */
        const bool burst=shedding && atlasReleaseBurstOn() && atlasSparseOwnQueue();   /* [ATLAS-P2c] */
        if (shedding && atlasReleaseBurstOn() && !atlasSparseOwnQueue()) {
            static bool s_burstOffSaid=false;
            if (!s_burstOffSaid) {
                s_burstOffSaid=true;
                std::printf("[ATLAS-P2] releaseBurst=OFF reason=no_sparse_queue (Envy 08:2x: no more unbinds on the graphics queue; today's rate kept) f=%llu\n",
                    static_cast<unsigned long long>(frame));
                std::fflush(stdout);
            }
        }
        bool releasedThisTick=false;
        uint32_t burstSubmits=0,burstDone=0;
        for (auto& q:a.quarantine) {
            if (q.released || q.frame>=frame) continue;
            using CS=SparseAtlasStorage::ChunkState;
            const CS st=a.sparse.chunk(q.chunk).state;
            if (st==CS::Resident) {
                if (holdUnbind) { releasedThisTick=true; break; }   /* [ATLAS-1b(b)] no unbind submit while loading */
                const auto relT0=std::chrono::steady_clock::now();
                const bool relOk=a.sparse.release(q.chunk);
                const double relMs=std::chrono::duration<double,std::milli>(std::chrono::steady_clock::now()-relT0).count();
                if (relMs>g_atlasReleaseSubmitMsMax[which?1:0]) g_atlasReleaseSubmitMsMax[which?1:0]=relMs;
                if (!relOk) {
                    std::fprintf(stderr,"[ATLAS-SHRINK] pool=%s release=submit_failed vk=%d chunk=%u f=%llu\n",
                        name,a.sparse.lastResult(),q.chunk,static_cast<unsigned long long>(frame));
                    // leave it quarantined-but-bound: still a valid placeholder, retried next tick
                } else if (burst) { ++burstSubmits; ++g_atlasBurstSubmits[which?1:0]; }
                releasedThisTick=true;
                if (burst) continue;
                break;
            }
            if (st==CS::Unbinding) {
                if (!a.sparse.poll(q.chunk)) { releasedThisTick=true; if (burst) continue; break; }   // fence not yet signalled
                if (a.sparse.chunk(q.chunk).state!=CS::Released) {
                    std::fprintf(stderr,"[ATLAS-SHRINK] pool=%s release=failed vk=%d chunk=%u f=%llu\n",
                        name,a.sparse.lastResult(),q.chunk,static_cast<unsigned long long>(frame));
                    releasedThisTick=true;
                    if (burst) continue;
                    break;
                }
            }
            if (a.sparse.chunk(q.chunk).state==CS::Released) {
                q.released=true;
                if (burst) { ++burstDone; ++g_atlasBurstDone[which?1:0];
                             if (_atlasShedByDemand.load(std::memory_order_relaxed)) ++g_atlasBurstDemandDone[which?1:0]; }
                {   /* [ATLAS-P2] MUST-BE-0: an UNBOUND chunk carries no live bytes -- its placeholder portions cover it whole */
                    const auto& rc=a.sparse.chunk(q.chunk);
                    const uint64_t clo=rc.offset,chi=rc.offset+rc.size;uint64_t cov=0;
                    for (const auto& p:q.portions) {
                        const uint64_t l=std::max<uint64_t>(clo,p.lo),h=std::min<uint64_t>(chi,p.hi);
                        if (h>l) cov+=h-l;
                    }
                    if (cov<chi-clo) {
                        ++g_atlasLiveInUnbound[which?1:0];
                        std::fprintf(stderr,"[ATLAS-P2] LIVE-IN-UNBOUND pool=%s chunk=%u coveredMB=%.3f chunkMB=%.3f f=%llu\n",
                            name,q.chunk,cov/double(MB),(chi-clo)/double(MB),static_cast<unsigned long long>(frame));
                    }
                }
                a.shrinkReleasedTotalMB+=(q.hi-q.lo)/MB;
                const auto usage=getAtlasUsageStats();
                const uint32_t used=which?usage.indexUsedBytes:usage.vertexUsedBytes;
                const uint32_t cap=which?usage.indexCapacity:usage.vertexCapacity;
                uint64_t freeTotal=0;atlasGauge(which,nullptr,&freeTotal,nullptr);
                std::printf("[ATLAS-SHRINK] pool=%s releasedMB=%.0f committedMB=%.0f freeMB=%.0f residentMB=%.0f pressure=%.3f quarantined=%zu releasedTotalMB=%llu recommitTotalMB=%llu f=%llu\n",
                    name,(q.hi-q.lo)/double(MB),a.sparse.committed()/double(MB),freeTotal/double(MB),
                    a.sparse.resident()/double(MB),cap?used/double(cap):0.0,a.quarantine.size(),
                    (unsigned long long)a.shrinkReleasedTotalMB,(unsigned long long)a.shrinkRecommitTotalMB,
                    static_cast<unsigned long long>(frame));
                std::fflush(stdout);
            }
            releasedThisTick=true;
            if (burst) continue;
            break;
        }
        // ROUND 4c (2026-09-14, owner: "no need to keep 1.8 GB of unused VRAM"; 3070 @ 4K, a busy region:
        // vertex atlas committed 3648 / resident 2560 / free 1943 MB with the shrinker idle
        // because the governor's shed request is armed only while used > target). IDLE CARVE:
        // when not shedding, still give a fully-free chunk back while
        //   free >= max(512 MB, 25% of capacity)  AND  pressure < 0.6  AND
        //   resident-after-carve >= live + 512 MB (a re-entry's growth stays a cheap recommit)
        // rate-limited to one chunk per IDLE_CARVE_INTERVAL_FRAMES. DEFAULT-ON; opt-out
        // OPENGIRL_ATLAS_IDLE_SHRINK=0. Every other guard of this phase (75% after carve,
        // recommit cooldown, quarantine, the budget test on recommit) is unchanged.
        static const bool idleOn=[] {
            const char* e=og_getenv("OPENGIRL_ATLAS_IDLE_SHRINK");
            return !e || e[0]!='0';
        }();
        constexpr uint64_t IDLE_CARVE_INTERVAL_FRAMES=300;
        constexpr VkDeviceSize IDLE_FLOOR_MB=512;
        const auto usage=getAtlasUsageStats();
        const uint32_t used=which?usage.indexUsedBytes:usage.vertexUsedBytes;
        const uint32_t cap=which?usage.indexCapacity:usage.vertexCapacity;
        const VkDeviceSize chunk=a.sparse.chunkBytes();
        bool idle=false;
        uint64_t liveB=0;
        // ROUND 5: every test here is BOUND-RELATIVE. `used`/`cap` count quarantine
        // placeholders -- correct for the mesh pump, which must not place in them, and
        // wrong for "is there room": a released chunk is not capacity. Round 4c's
        // `freeB >= max(512MB, cap/4)` and `used/cap < 0.6` were therefore
        // SELF-LIMITING -- each chunk carved raised `used`, so on the owner's 3070 the
        // lane would have stopped at ~22 of the ~36 chunks it can return, with 900 MB
        // still bound. Subtracting the placeholders from BOTH sides turns them into
        // live-vs-bound, which is what both questions actually ask.
        const uint64_t quarantinedB=atlasQuarantinedBytes(a);
        const uint64_t effUsed=used>quarantinedB?static_cast<uint64_t>(used)-quarantinedB:0;
        const uint64_t effCap =cap >quarantinedB?static_cast<uint64_t>(cap) -quarantinedB:0;
        if (!shedding && idleOn && cap && chunk) {
            const uint64_t freeB=cap>used?static_cast<uint64_t>(cap)-used:0;   // == bound free
            liveB=effUsed;
            // 14% of capacity keeps the pump's placeholder-counting used/cap ratio at
            // or below 0.86, i.e. under its 0.88 throttle, at every atlas size.
            const uint64_t minFree=atlas_release::idle_floor(cap,chunk,which==1,atlasIndexFloorOn());   /* [ATLAS-P2] index floor */
            const bool pressureOk=effCap && effUsed*10<effCap*6;
            const VkDeviceSize res=a.sparse.resident();
            const bool floorOk=res>=chunk && (res-chunk)>=liveB+atlas_release::idle_live_headroom(chunk,which==1,atlasIndexFloorOn())
                && (which!=1 || atlas_release::index_keeps_initial(res,0,chunk,a.initialCapacity,atlasIndexKeepInitialOn()));   /* [F4] */
            const bool rateOk=frame-a.shrinkLastIdleCarveFrame>=IDLE_CARVE_INTERVAL_FRAMES;
            idle=freeB>=minFree+chunk && pressureOk && floorOk && rateOk;
        }
        if ((releasedThisTick && !burst) || (!shedding && !idle) || holdUnbind) continue;   /* [ATLAS-1b(b)] no carve while loading */
        // PHASE 2: carve one more placeholder, only if the atlas stays >= 25% free.
        // ROUND 2: every way this phase can decline is named, and a decline while the
        // governor is shedding with >= 25% free prints once per 10 s -- the first
        // version of this tick was silent for a whole session on the owner's 3070.
        const char* reason=nullptr;
        uint32_t refused=0,quarantined=0;
        /* [IDXKEEP lane-CLOUD 10-25] Index only: while loading and under the keep line, the after-carve test reserves one
         * chunk (keepB). Same-tick oracle: one [IDX-KEEP] line on every tick where the old OR the new test lets a carve
         * run, both evaluated here on the same inputs (first 400 lines; ticks / carveTicks keep counting). */
        uint64_t keepB=0;
        if (which==1) {
            const bool keepOn=atlasIndexLoadKeepOn();
            const bool overLine=atlas_release::over_keep_line(govUsedMB,govBudgetMB,chunk);
            const bool keep=atlas_release::index_load_keep(keepOn,loadingNow,overLine);
            if (keep) keepB=chunk;
            const bool gateOk=cap && !(frame-a.shrinkLastRecommitFrame<RECOMMIT_COOLDOWN_FRAMES && a.shrinkLastRecommitFrame);
            const bool oldCarve=gateOk && atlas_release::carve_within_75(effUsed,effCap,chunk,0,0);
            const bool newCarve=gateOk && atlas_release::carve_within_75(effUsed,effCap,chunk,0,keepB);
            if (oldCarve || newCarve) {
                ++g_idxKeepTicks; if (newCarve) ++g_idxKeepCarveTicks;
                if (g_idxKeepLines<400) {
                    ++g_idxKeepLines;
                    std::printf("[IDX-KEEP] f=%llu used=%llu target=%u budget=%llu liveMB=%.1f boundMB=%.1f residentMB=%.0f"
                                " chunkMB=%.0f loading=%d shedding=%d idle=%d old=%s new=%s why=%s ticks=%llu carveTicks=%llu\n",
                        static_cast<unsigned long long>(frame),(unsigned long long)govUsedMB,
                        _atlasGovTargetMB.load(std::memory_order_relaxed),(unsigned long long)govBudgetMB,
                        effUsed/double(MB),effCap/double(MB),a.sparse.resident()/double(MB),chunk/double(MB),
                        loadingNow?1:0,shedding?1:0,idle?1:0,oldCarve?"carve":"keep",newCarve?"carve":"keep",
                        keep?"loading":(!keepOn?"optout":(!loadingNow?"not_loading":"over_keep_line")),
                        (unsigned long long)g_idxKeepTicks,(unsigned long long)g_idxKeepCarveTicks);
                    std::fflush(stdout);
                }
            }
        }
        if (frame-a.shrinkLastRecommitFrame<RECOMMIT_COOLDOWN_FRAMES && a.shrinkLastRecommitFrame) reason="recommit_cooldown";
        else if (!cap) reason="no_capacity";
        // ROUND 5: bound-relative, same reason as the idle gate above. The hazard this
        // guards is "the allocator is running out of BOUND room", and a placeholder is
        // not bound room on either side of the ratio.
        else if (!atlas_release::carve_within_75(effUsed,effCap,chunk,0,keepB))
            reason=(keepB && atlas_release::carve_within_75(effUsed,effCap,chunk,0,0))?"idx_load_keep":"pressure_after_carve_gt_75pct";
        else {
            // Highest-offset chunk first: the tops of the zones are where the virgin gaps
            // are, and taking from the top keeps each zone's live set packed low.
            bool carved=false;
            /* [ATLAS-P2] under pressure up to K chunks this tick, each keeping resident-after-release >= live + Hmin and
             * the 75 %-bound guard; otherwise exactly one (carveMax 1, no extra test). */
            const uint32_t carveMax=burst?atlas_release::carve_limit(true,static_cast<uint64_t>(_atlasShedMB.load(std::memory_order_relaxed))*MB,chunk,8u):1u;
            uint64_t pendingB=0;
            for (const auto& q:a.quarantine) if (!q.released) pendingB+=static_cast<uint64_t>(q.hi)-q.lo;
            const uint64_t residentNet=a.sparse.resident()>pendingB?a.sparse.resident()-pendingB:0;
            const uint64_t hminB=atlas_release::hmin(chunk,which==1);
            uint32_t carvedN=0;
            for (size_t i=a.sparse.chunkCount();i-- >0;) {
                bool taken=false;
                for (const auto& q:a.quarantine) if (q.chunk==i) { taken=true; break; }
                if (taken) { ++quarantined; continue; }
                if (which==1 && !atlas_release::index_keeps_initial(residentNet,carvedN,chunk,a.initialCapacity,atlasIndexKeepInitialOn())) {
                    if (!carvedN) reason="index_initial_floor"; break;   /* [F4] */
                }
                if (burst && !atlas_release::carve_keeps_floor(residentNet,carvedN,chunk,effUsed,hminB)) { if (!carvedN) reason="shed_floor"; break; }
                if (burst && carvedN && !atlas_release::carve_within_75(effUsed,effCap,chunk,carvedN,keepB)) break;
                if (atlasQuarantineChunk(a,static_cast<uint32_t>(i),frame)) {
                    const auto& q=a.quarantine.back();
                    if (idle) a.shrinkLastIdleCarveFrame=frame;
                    std::printf("[ATLAS-SHRINK] %spool=%s carve chunk=%u rangeMB=%.0f-%.0f pressureAfter=%.3f quarantined=%zu liveMB=%.0f residentMB=%.0f f=%llu\n",
                        idle?"idle ":"",name,q.chunk,q.lo/double(MB),q.hi/double(MB),
                        (static_cast<double>(used)+chunk)/cap,a.quarantine.size(),liveB/double(MB),a.sparse.resident()/double(MB),
                        static_cast<unsigned long long>(frame));
                    std::fflush(stdout);
                    carved=true;
                    if (burst) { ++g_atlasBurstCarves[which?1:0];
                                 if (_atlasShedByDemand.load(std::memory_order_relaxed)) ++g_atlasBurstDemandCarves[which?1:0];
                                 if (++carvedN<carveMax) continue; }
                    break;
                }
                ++refused;
            }
            if (!carved && !reason) reason=quarantined && !refused ? "all_free_chunks_quarantined" : "no_fully_free_chunk";
            if (burst && (carvedN || burstSubmits || burstDone)) {   /* [ATLAS-P2] burst witness, <= 1 line / s / pool */
                static std::chrono::steady_clock::time_point s_lastBurst[2]{};
                const auto nowB=std::chrono::steady_clock::now();
                if (s_lastBurst[which]==std::chrono::steady_clock::time_point{} ||
                        std::chrono::duration<double>(nowB-s_lastBurst[which]).count()>=1.0) {
                    s_lastBurst[which]=nowB;
                    std::printf("[ATLAS-RELEASE] pool=%s carved=%u carveMax=%u shedMB=%u residentNetMB=%.0f liveMB=%.0f hminMB=%.0f"
                                " submits=%u done=%u submitMsMax=%.3f liveInUnbound=%llu demand=%d f=%llu\n",
                        name,carvedN,carveMax,_atlasShedMB.load(std::memory_order_relaxed),residentNet/double(MB),effUsed/double(MB),
                        hminB/double(MB),burstSubmits,burstDone,g_atlasReleaseSubmitMsMax[which?1:0],
                        (unsigned long long)g_atlasLiveInUnbound[which?1:0],_atlasShedByDemand.load(std::memory_order_relaxed)?1:0,
                        static_cast<unsigned long long>(frame));
                    std::fflush(stdout);
                }
            }
        }
        if (reason) {
            static std::chrono::steady_clock::time_point s_lastSkip[2]{};
            const auto now=std::chrono::steady_clock::now();
            // ROUND 5: bound-relative here too, or the witness goes SILENT exactly as
            // the lane starts working -- every carve raises `used`, so the old
            // 25%-of-cap test would stop printing while 900 MB was still reclaimable.
            const bool freeEnough=effCap && static_cast<uint64_t>(cap-std::min(cap,used))*100>=effCap*25;
            if (freeEnough && (s_lastSkip[which]==std::chrono::steady_clock::time_point{} ||
                    std::chrono::duration<double>(now-s_lastSkip[which]).count()>=10.0)) {
                s_lastSkip[which]=now;
                uint64_t freeTotal=0;uint32_t regions=0;
                const uint32_t maxContig=atlasGauge(which,nullptr,&freeTotal,&regions);
                std::printf("[ATLAS-SHRINK] skipped pool=%s reason=%s chunks=%zu refused=%u quarantined=%u usedMB=%.0f capMB=%.0f freeMB=%.0f maxContigMB=%.0f regions=%u residentMB=%.0f committedMB=%.0f f=%llu\n",
                    name,reason,a.sparse.chunkCount(),refused,quarantined,used/double(MB),cap/double(MB),
                    freeTotal/double(MB),maxContig/double(MB),regions,a.sparse.resident()/double(MB),
                    a.sparse.committed()/double(MB),static_cast<unsigned long long>(frame));
                std::fflush(stdout);
            }
        }
    }
}

// Carve chunk `chunkIdx` of `a` out of the allocator as a placeholder. Every byte of
// the chunk must be FREE: the tail of a zone's virgin gap [nextOffset, topOffset)
// (top carve), its head (bottom carve), the tail of the growth region (ceiling
// carve), or the inside of ONE coalesced free-list hole (split). A chunk touching
// the promote reserve, or lying in the interior of a virgin gap, is not eligible --
// the next tick's top-down scan reaches the interior once the chunk above is gone.
/* --- [ATLAS-REFUSE] 2026-09-21 (dC) --------------------------------------------------------
 * COUNTERS ONLY, NO BEHAVIOUR CHANGE. Naming WHY the release primitive refuses a chunk, because the
 * owner's regime is: compactor gauge says live==0, primitive says no, chunk gets parked, and 1.6 GB of
 * free space stays stranded. The classification loop below runs ONLY on the already-decided `return false`
 * path, so the accept/reject decision is bit-identical to before this block existed.
 * See memory/_DC_ATLAS_CHUNK_PLACEMENT_2026-09-21.md. (std::atomic is already used in this file.) */
static std::atomic<uint64_t> g_atlasRefuseCalls{0};
static std::atomic<uint64_t> g_atlasQuarantineOk{0};
static std::atomic<uint64_t> g_atlasRefuseLive{0};
static std::atomic<uint64_t> g_atlasRefuseMultiHole{0};
static std::atomic<uint64_t> g_atlasRefuseMixed{0};
static std::atomic<uint64_t> g_atlasParkEvents{0};
static std::atomic<uint64_t> g_atlasParkRefill{0};
static std::atomic<uint64_t> g_atlasParkMaxPass{0};

static void atlasRefuseTick(uint64_t frame) {
    const uint64_t calls=g_atlasRefuseCalls.load(std::memory_order_relaxed);
    const uint64_t ok=g_atlasQuarantineOk.load(std::memory_order_relaxed);
    const uint64_t refused=calls>ok?calls-ok:0ull;
    const bool due=(calls<=8ull)||(refused<=8ull)||((calls%64ull)==0ull)||
                   (frame!=0ull&&(frame%600ull)==0ull);
    if (!due) return;
    const uint64_t live=g_atlasRefuseLive.load(std::memory_order_relaxed);
    const uint64_t multi=g_atlasRefuseMultiHole.load(std::memory_order_relaxed);
    const uint64_t mixed=g_atlasRefuseMixed.load(std::memory_order_relaxed);
    const uint64_t other=(calls>ok+live+multi+mixed)?calls-ok-live-multi-mixed:0ull;
    std::printf("[ATLAS-REFUSE] f=%llu calls=%llu ok=%llu live=%llu multiHole=%llu mixed=%llu other=%llu"
                " | parked=%llu (refill=%llu maxPass=%llu)\n",
                (unsigned long long)frame,(unsigned long long)calls,(unsigned long long)ok,
                (unsigned long long)live,(unsigned long long)multi,(unsigned long long)mixed,
                (unsigned long long)other,
                (unsigned long long)g_atlasParkEvents.load(std::memory_order_relaxed),
                (unsigned long long)g_atlasParkRefill.load(std::memory_order_relaxed),
                (unsigned long long)g_atlasParkMaxPass.load(std::memory_order_relaxed));
    std::fflush(stdout);
}

bool ResourceManager::atlasQuarantineChunk(AtlasBuffer& a, uint32_t chunkIdx, uint64_t frame) {
    if (chunkIdx>=a.sparse.chunkCount()) return false;
    const auto& c=a.sparse.chunk(chunkIdx);
    if (c.memory==VK_NULL_HANDLE) return false;
    const uint64_t lo64=c.offset,hi64=c.offset+c.size;
    if (hi64>UINT32_MAX) return false;
    return atlasQuarantineRange(a,chunkIdx,static_cast<uint32_t>(lo64),static_cast<uint32_t>(hi64),frame);
}

bool ResourceManager::atlasQuarantineRange(AtlasBuffer& a, uint32_t chunkIdx, uint32_t lo, uint32_t hi, uint64_t frame) {
    ++g_atlasRefuseCalls;          /* [ATLAS-REFUSE] counters only */
    atlasRefuseTick(frame);        /* [ATLAS-REFUSE] prints the first 8 calls, then every 64th */
    if (hi<=lo) return false;
    std::lock_guard<std::mutex> lock(a.mutex);
    std::vector<AtlasBuffer::QuarantinePortion> portions;
    uint64_t covered=0;
    const uint32_t al=a.alignment;
    // ROUND 2 (2026-09-13, owner's 3070: no [ATLAS-SHRINK] ever fired on a 2762 MB
    // STARTUP commit with 1.8 GB free). The topmost chunk holds the 8 MB promote
    // reserve and was refused outright; every chunk below it then failed the
    // "touches the top cursor" test and was refused as INTERIOR. Two new portion
    // modes close that: 5 = interior virgin-gap carve (the cursor drops to the
    // chunk's floor and the bytes above it become an ordinary free-list hole -- a
    // hole above topOffset is a legal allocator state: atlasZoneFit/FitTop search
    // holes by value, and the LIFO restore re-merges hole + placeholder and
    // retreats the cursor exactly), 6 = reserve-slice carve (the promote reserve's
    // own virgin bump, bumped past the chunk; its bytes are never live at a quiet
    // moment). The sub-stride slop [initialCapacity, growth.base) is trivially free.
    auto classify=[&](AtlasBuffer::SizeClass& z, uint8_t zone, uint32_t zceil, bool growthZone)->bool {
        const uint32_t plo=std::max(lo,z.base),phi=std::min(hi,zceil);
        if (phi<=plo) return true;   // no overlap with this zone
        AtlasBuffer::QuarantinePortion p;p.zone=zone;p.lo=plo;p.hi=phi;
        const uint32_t gapTop=growthZone?zceil:z.topOffset;
        if (plo>=z.nextOffset && phi<=gapTop) {
            // CURSOR CARVES LAND ON STRIDE-ALIGNED OFFSETS. A sparse chunk edge is a
            // page multiple, not a stride multiple; leaving a cursor on an unaligned
            // byte makes every placement against it align away and strand sub-stride
            // slop the retreat can never cross, so the restore would land in the
            // free-list instead of retreating the cursor. Widen the placeholder by
            // < one stride (those bytes stay bound, they are merely unallocatable
            // while quarantined) so the cursor stays where the allocator expects.
            if (phi==gapTop) {
                p.mode=growthZone?3:1;
                if (!growthZone) { p.lo=(plo/al)*al; if (p.lo<z.nextOffset) return false; }
            } else if (plo==z.nextOffset) {
                p.mode=2;
                p.hi=((phi+al-1)/al)*al; if (p.hi>gapTop) return false;
            } else if (!growthZone) {
                p.mode=5;                          // interior of the virgin gap
                p.lo=(plo/al)*al; if (p.lo<z.nextOffset) return false;
            } else return false;                   // growth interior: taken top-down instead
        } else {
            bool inHole=false;
            for (const auto& [off,sz]:z.freeList) {
                if (off<=plo && off+sz>=phi) { inHole=true; break; }
                if (off>plo) break;
            }
            if (!inHole) {
                /* [ATLAS-REFUSE] CLASSIFY ONLY -- reached exactly when the old code returned false, and
                 * still returns false, so nothing about placement or release changes. Splits the old
                 * "live bytes (or two holes)" comment into the three cases it conflated. */
                uint64_t coveredB=0;
                for (const auto& [hoff,hsz]:z.freeList) {
                    if (hoff>=phi) break;
                    const uint64_t hs=std::max<uint64_t>(hoff,plo),he=std::min<uint64_t>(hoff+hsz,phi);
                    if (he>hs) coveredB+=he-hs;
                }
                const uint64_t span=static_cast<uint64_t>(phi)-plo;
                if (coveredB==0ull) ++g_atlasRefuseLive;
                else if (coveredB>=span) ++g_atlasRefuseMultiHole;
                else ++g_atlasRefuseMixed;
                return false;                  // live bytes (or two holes) in range
            }
            p.mode=0;
        }
        covered+=phi-plo;
        portions.push_back(p);
        return true;
    };
    for (uint32_t k=0;k<ATLAS_NUM_CLASSES;++k)
        if (!classify(a.classes[k],static_cast<uint8_t>(k),a.classes[k].ceiling,false)) return false;
    // Promote reserve [reserveBase, initialCapacity): only its virgin bump is carvable.
    if (a.initialCapacity>a.reserveBase) {
        const uint32_t plo=std::max(lo,a.reserveBase),phi=std::min(hi,a.initialCapacity);
        if (phi>plo) {
            if (plo<a.reserveNextOffset) return false;   // live promote slots below
            AtlasBuffer::QuarantinePortion p;p.zone=5;p.mode=6;p.lo=plo;p.hi=phi;
            covered+=phi-plo;
            portions.push_back(p);
        }
    }
    // Alignment slop between the reserve and the growth base: nothing can live there.
    if (a.growth.base>a.initialCapacity) {
        const uint32_t plo=std::max(lo,a.initialCapacity),phi=std::min(hi,a.growth.base);
        if (phi>plo) covered+=phi-plo;
    }
    if (a.growth.ceiling>a.growth.base && !classify(a.growth,4,a.growth.ceiling,true)) return false;
    if (covered!=static_cast<uint64_t>(hi-lo)) return false;   // a byte outside every zone
    if (portions.empty()) return false;
    // Apply. Each portion becomes an allocation the allocator can never hand out.
    for (const auto& p:portions) {
        if (p.mode==6) {
            const uint32_t oldNext=a.reserveNextOffset;
            a.reserveNextOffset=p.hi;
            if (p.lo>oldNext) a.reserveFreeList[oldNext]=p.lo-oldNext;
            a.allocCount++;
            continue;
        }
        AtlasBuffer::SizeClass& z=(p.zone==4)?a.growth:a.classes[p.zone];
        switch (p.mode) {
            case 0: {
                auto it=z.freeList.upper_bound(p.lo);
                --it;   // the hole found above: it->first <= p.lo
                const uint32_t off=it->first,sz=it->second;
                z.freeList.erase(it);
                if (p.lo>off) z.freeList[off]=p.lo-off;
                if (off+sz>p.hi) z.freeList[p.hi]=off+sz-p.hi;
                a.allocCount++;
                break;
            }
            case 1: z.topOffset=p.lo; a.allocCount++; break;
            case 2: z.nextOffset=p.hi; a.allocCount++; break;
            case 3: z.ceiling=p.lo; z.topOffset=p.lo; break;   // growth: capacity itself shrinks
            case 5: {
                const uint32_t oldTop=z.topOffset;
                z.topOffset=p.lo;
                if (oldTop>p.hi) z.freeList[p.hi]=oldTop-p.hi;   // the bytes above the chunk stay free
                a.allocCount++;
                break;
            }
        }
    }
    AtlasBuffer::Quarantine q;
    q.chunk=chunkIdx;q.lo=lo;q.hi=hi;q.frame=frame;q.released=false;q.portions=std::move(portions);
    a.quarantine.push_back(std::move(q));
    ++g_atlasQuarantineOk;             /* [ATLAS-REFUSE] counters only */
    return true;
}

// LIFO restore of the most recent placeholder. Modes 0-2 go back through atlasFree
// (coalescing + bump/top retreat), which takes a.mutex itself; mode 3 raises the
// growth ceiling back under the mutex. Caller has already recommitted the chunk.
void ResourceManager::atlasRestoreQuarantineTop(AtlasBuffer& a) {
    AtlasBuffer::Quarantine q;
    {
        std::lock_guard<std::mutex> lock(a.mutex);
        if (a.quarantine.empty()) return;
        q=std::move(a.quarantine.back());
        a.quarantine.pop_back();
        for (const auto& p:q.portions) {
            if (p.mode!=3) continue;
            a.growth.ceiling=p.hi;a.growth.topOffset=p.hi;
        }
    }
    for (const auto& p:q.portions) {
        if (p.mode==3) continue;
        atlasFree(a,p.lo,p.hi-p.lo);
    }
}

// ===========================================================================
// ROUND 5 [ATLAS-COMPACT] -- idle sparse-atlas compaction (2026-09-14).
//
// WHAT ROUND 4d LEFT ON THE TABLE (owner's RTX 3070 @ 4K, a busy region, 10-min hold):
//   [ATLAS-SHRINK] skipped pool=Vertex reason=no_fully_free_chunk chunks=114
//   refused=60 quarantined=54 usedMB=1978 freeMB=1662 maxContigMB=63 regions=56
//   residentMB=1920
// 54 chunks are already back with the driver. The remaining 60 resident chunks hold
// 250 MB of live vertex data in 56 regions -- roughly ONE live region per 32 MB
// chunk. Not one chunk is fully free, so the 4c idle carve can never take another
// one, and 1.66 GB stays bound-but-free forever. Shrinking harder cannot fix that;
// the live set has to be PACKED first.
//
// MECHANISM. The 2026-07-25 relocation primitive already moves a mesh's atlas range
// (atlasEnqueueRelocate / processPendingRelocations): device-local vkCmdCopyBuffer
// plus one InternalBuffer::atlasOffset write. Round 5 aims it at a CHUNK instead of
// a carve window: pick the resident chunk with the fewest live bytes, relocate its
// live ranges into holes in fuller chunks (the primitive's avoid-window keeps the
// destination out of the chunk being emptied), <= 8 MB per pass, one pass per
// ~30 frames, and only while the box is idle. When the chunk reaches zero live
// bytes the EXISTING carve takes it (atlasQuarantineChunk) and the existing
// release/unbind path hands its 32 MB back to the driver.
//
// THE HANDOFF, EXACTLY (this is the part a reviewer must be able to check):
//   * A draw NEVER reads a stored offset. vk_engine.cpp re-derives
//     vertexOffset = firstVertex + atlasOffset/52 and firstIndex += atlasOffset/
//     elemSize from InternalBuffer::atlasOffset every frame, and IndirectGroups are
//     rebuilt every frame even on the batch-cache fast path. So "invalidating the
//     draws" is not a thing that has to happen -- there is nothing to invalidate.
//   * The move is recorded into a single-time command buffer and
//     endSingleTimeCommands does vkQueueSubmit AND vkQueueWaitIdle. When it
//     returns the GPU is IDLE: every previously submitted frame that referenced
//     the OLD offset has retired, and no frame referencing the NEW one has been
//     recorded yet.
//   * ONLY THEN, on the same (render) thread that builds draws, is
//     buf->atlasOffset overwritten and the old slot handed to atlasFree. No draw
//     build can interleave, because the build and this commit are the same thread.
//   * PIN CLASS: PIN_RENDER for the enqueue walk (mesh registry + handle pool) and
//     for the drain (GPU work + allocator commit); PIN_ENGINE for the tick that
//     picks the chunk and carves it (allocator/chunk/quarantine state). The two
//     never touch each other's containers -- see the atomics block in the header.
//   * PIN_SEQ(atlas-compact): publish -> take -> enqueue -> drain -> close -> carve.
//     Closing before the relocation queue drains would carve a chunk whose moves
//     have not executed, so the close waits on an EMPTY queue, not on a frame count.
// ===========================================================================

bool ResourceManager::atlasCompactIsEnabled() {
    static const bool on=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_COMPACT");   // opt-OUT only
        return !e || e[0]!='0';
    }();
    return on;
}

// Bytes of [lo,hi) that are FREE in the allocator. Caller holds a.mutex.
uint64_t ResourceManager::atlasFreeBytesInRangeLocked(const AtlasBuffer& a,
                                                      uint32_t lo, uint32_t hi) {
    uint64_t f=0;
    auto clip=[&](uint64_t s,uint64_t e) {
        const uint64_t s2=std::max<uint64_t>(s,lo),e2=std::min<uint64_t>(e,hi);
        if (e2>s2) f+=e2-s2;
    };
    auto zone=[&](const AtlasBuffer::SizeClass& z, uint32_t gapTop) {
        for (const auto& p:z.freeList) clip(p.first,static_cast<uint64_t>(p.first)+p.second);
        if (gapTop>z.nextOffset) clip(z.nextOffset,gapTop);   // virgin two-ended gap
    };
    for (uint32_t c=0;c<ATLAS_NUM_CLASSES;++c) zone(a.classes[c],a.classes[c].topOffset);
    zone(a.growth,a.growth.ceiling);
    for (const auto& p:a.reserveFreeList) clip(p.first,static_cast<uint64_t>(p.first)+p.second);
    if (a.initialCapacity>a.reserveNextOffset) clip(a.reserveNextOffset,a.initialCapacity);
    if (a.growth.base>a.initialCapacity) clip(a.initialCapacity,a.growth.base);   // stride slop
    if (a.capacity>a.growth.ceiling) clip(a.growth.ceiling,a.capacity);           // carved-away tail
    return f;
}


// Placeholder bytes the getAtlasUsageStats gauge counts as USED. A growth-ceiling
// carve (mode 3) lowers growth.ceiling instead -- it removes allocatable CAPACITY,
// so subtracting it from `used` as well would double-count it -- and a reserve carve
// (mode 6) lies outside the zone tiling the gauge walks at all.
uint64_t ResourceManager::atlasQuarantinedBytes(const AtlasBuffer& a) {
    uint64_t b=0;
    for (const auto& q:a.quarantine)
        for (const auto& p:q.portions)
            if (p.mode==0||p.mode==1||p.mode==2||p.mode==5)
                b+=static_cast<uint64_t>(p.hi)-p.lo;
    return b;
}

// [ATLAS-P0 lane M 10-03] the bound-relative pressure bridge's input (Renderer_GetAtlasUsageStats); see atlas_press.h.
void ResourceManager::atlasQuarantinedPair(uint64_t& vertexQ, uint64_t& indexQ) {
    { std::lock_guard<std::mutex> lk(_vertexAtlas.mutex); vertexQ = atlasQuarantinedBytes(_vertexAtlas); }
    { std::lock_guard<std::mutex> lk(_indexAtlas.mutex);  indexQ  = atlasQuarantinedBytes(_indexAtlas); }
}

// PIN_RENDER. mesh_cache takes the published window; see the header handshake.
bool ResourceManager::atlasCompactTake(uint32_t which, uint32_t& lo, uint32_t& hi,
                                       uint32_t& budgetBytes) {
    AtlasBuffer& a=which?_indexAtlas:_vertexAtlas;
    uint32_t expect=1;
    if (!a.compactState.compare_exchange_strong(expect,2,std::memory_order_acq_rel))
        return false;
    const uint64_t packed=a.compactTarget.load(std::memory_order_acquire);
    lo=static_cast<uint32_t>(packed&0xffffffffu);
    hi=static_cast<uint32_t>(packed>>32);
    budgetBytes=a.compactBudget.load(std::memory_order_relaxed);
    if (hi<=lo) { a.compactState.store(3,std::memory_order_release); return false; }
    return true;
}

void ResourceManager::atlasCompactDone(uint32_t which, uint32_t enqueued,
                                        uint64_t enqueuedBytes) {
    AtlasBuffer& a=which?_indexAtlas:_vertexAtlas;
    a.compactEnqueued.store(enqueued,std::memory_order_relaxed);
    a.compactEnqBytes.store(enqueuedBytes,std::memory_order_relaxed);
    a.compactState.store(3,std::memory_order_release);   // draining: the engine tick closes it
}

// PIN_ENGINE. One tick of the compaction state machine; called from
// shrinkAtlasIfNeeded (frame%8==4) after the quiesce check.
void ResourceManager::atlasCompactTick(uint32_t which, AtlasBuffer& a,
                                        uint64_t frame, bool shedding) {
    constexpr uint64_t MB=1024ull*1024ull;
    // Ticks the render lane may take to pick up / finish a published pass before the
    // engine gives up on it (mesh cache disabled, UMA warm path, a TP mid-pass).
    constexpr uint32_t TAKE_TICKS=32;       // 32 ticks == 256 frames
    constexpr uint32_t DRAIN_TICKS=256;     // ~2048 frames: a stuck drain must not wedge the lane
    constexpr uint32_t MAX_PASSES_PER_CHUNK=6;
    static const uint64_t intervalFrames=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_COMPACT_INTERVAL");
        const uint64_t v=e&&e[0]?std::strtoull(e,nullptr,10):0ull;
        return v?v:30ull;
    }();
    static const uint64_t budgetBytes=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_COMPACT_MB");
        const uint64_t v=e&&e[0]?std::strtoull(e,nullptr,10):0ull;
        return (v?v:8ull)*1024ull*1024ull;
    }();
    if (!atlasCompactIsEnabled() || !atlasRelocateIsEnabled()) return;
    if (a.compactDisabled.load(std::memory_order_relaxed)) return;
    if (!a.sparse.buffer() || !a.sparse.chunkBytes()) return;
    const char* name=which?"Index":"Vertex";
    const uint32_t state=a.compactState.load(std::memory_order_acquire);

    if (state==1) {                                  // published, nobody took it
        if (++a.compactWaitTicks>TAKE_TICKS) {
            a.compactTarget.store(0,std::memory_order_release);
            a.compactState.store(0,std::memory_order_release);
            a.compactWaitTicks=0;
            a.compactLastPassFrame=frame;
        }
        return;
    }
    if (state==2) {                                  // render lane is walking
        if (++a.compactWaitTicks>TAKE_TICKS) {
            a.compactTarget.store(0,std::memory_order_release);
            a.compactState.store(0,std::memory_order_release);
            a.compactWaitTicks=0;
            a.compactLastPassFrame=frame;
        }
        return;
    }
    if (state==3) {                                  // enqueued: wait out the drain
        // "Finished" is an EMPTY queue AND no drain holding a taken batch: the drain
        // erases its batch from _pendingRelocations before it records a single copy,
        // so the queue alone reads empty while the moves are still in flight.
        bool draining=_relocDrainActive.load(std::memory_order_acquire)!=0;
        if (!draining) {
            std::lock_guard<std::mutex> lk(_pendingRelocMutex);
            draining=!_pendingRelocations.empty();
        }
        if (draining && ++a.compactWaitTicks<=DRAIN_TICKS) return;
        a.compactWaitTicks=0;
        const uint32_t chunkIdx=a.compactTargetChunk.load(std::memory_order_relaxed);
        const uint64_t movedB=a.compactMovedBytes.load(std::memory_order_relaxed);
        const uint32_t regions=a.compactMovedRegions.load(std::memory_order_relaxed);
        const uint32_t enq=a.compactEnqueued.load(std::memory_order_relaxed);
        uint64_t liveB=0,lo=0,hi=0;
        if (chunkIdx<a.sparse.chunkCount()) {
            const auto& c=a.sparse.chunk(chunkIdx);
            lo=c.offset;hi=c.offset+c.size;
            std::lock_guard<std::mutex> lk(a.mutex);
            const uint64_t freeB=atlasFreeBytesInRangeLocked(a,static_cast<uint32_t>(lo),
                                                             static_cast<uint32_t>(hi));
            liveB=(hi-lo)>freeB?(hi-lo)-freeB:0;
        }
        // (c) RELEASE THROUGH THE EXISTING CARVE PATH. atlasQuarantineChunk is the
        // same primitive the 4c idle carve uses: the chunk becomes a placeholder
        // allocation now and shrinkAtlasIfNeeded's PHASE 1 unbinds it on a later
        // tick, so the >= 1-tick quarantine on top of the FIF-deferred frees is
        // unchanged. Nothing here shortcuts it.
        uint32_t chunkFreed=0;
        if (liveB==0 && chunkIdx<a.sparse.chunkCount() &&
                a.sparse.chunk(chunkIdx).state==SparseAtlasStorage::ChunkState::Resident &&
                atlasQuarantineChunk(a,chunkIdx,frame)) {
            chunkFreed=1;
            ++a.compactChunksFreed;
        }
        if (chunkIdx==a.compactLastChunk) ++a.compactPassesOnChunk; else a.compactPassesOnChunk=1;
        a.compactLastChunk=chunkIdx;
        // REFILL GUARD (2026-09-14, second FORCE leg). The avoid-window only constrains
        // RELOCATION destinations; it cannot stop ordinary createBuffer traffic landing
        // in the window, and a bottom-up first-fit allocator will put new meshes in the
        // lowest holes -- which, when the only eligible chunk is a low one, IS the chunk
        // being emptied. Measured: chunk=2 liveInChunkMB 14.83 -> 19.66 across 32 passes
        // while `[AtlasReloc] avoid=1007 noSlot=0 retries=16114`. Evacuating a chunk the
        // allocator is refilling is unwinnable, so park it on the FIRST pass that ends
        // with more live bytes than it started with, rather than burning MAX_PASSES on it.
        const bool refilled = liveB > a.compactTargetLiveAtOpen;
        if (!chunkFreed && (refilled || a.compactPassesOnChunk>=MAX_PASSES_PER_CHUNK)) {
            // Something in this chunk is not a relocatable mesh slot (a non-mesh
            // suballoc, a handle the drain keeps refusing). Park it and move on
            // rather than burning every pass on the same chunk forever.
            a.compactSkip.push_back(chunkIdx);
            ++g_atlasParkEvents;                       /* [ATLAS-REFUSE] the compactor giving up */
            if (refilled) ++g_atlasParkRefill; else ++g_atlasParkMaxPass;
            if (a.compactSkip.size()==1) a.compactSkipClearedFrame=frame;
            a.compactPassesOnChunk=0;
        }
        a.compactMovedTotalBytes+=movedB;
        if (movedB==0 && !chunkFreed) ++g_atlasWastedPasses[which?1:0];   /* [ATLAS-P1] a pass that moved and freed nothing */
        uint64_t freeTotal=0;
        atlasGauge(which,nullptr,&freeTotal,nullptr);
        std::printf("[ATLAS-COMPACT] pass=%llu pool=%s chunk=%u movedMB=%.2f regions=%u "
                    "enq=%u chunkFreed=%u liveInChunkMB=%.2f residentMB=%.0f freeMB=%.0f "
                    "chunksFreedTotal=%llu movedTotalMB=%llu oracle chk=%llu mism=%llu skip=%llu "
                    "parked=%zu parkEv=%llu parkRefill=%llu wasted=%llu f=%llu\n",
            (unsigned long long)a.compactPassNo,name,chunkIdx,movedB/double(MB),regions,enq,
            chunkFreed,liveB/double(MB),a.sparse.resident()/double(MB),freeTotal/double(MB),
            (unsigned long long)a.compactChunksFreed,(unsigned long long)(a.compactMovedTotalBytes/MB),
            (unsigned long long)_relocOracleChecked,(unsigned long long)_relocOracleMism,
            (unsigned long long)_relocOracleSkipped,a.compactSkip.size(),
            (unsigned long long)g_atlasParkEvents.load(std::memory_order_relaxed),
            (unsigned long long)g_atlasParkRefill.load(std::memory_order_relaxed),
            (unsigned long long)g_atlasWastedPasses[which?1:0],
            (unsigned long long)frame);
        std::fflush(stdout);
        a.compactTarget.store(0,std::memory_order_release);
        a.compactMovedBytes.store(0,std::memory_order_relaxed);
        a.compactMovedRegions.store(0,std::memory_order_relaxed);
        a.compactEnqueued.store(0,std::memory_order_relaxed);
        a.compactEnqBytes.store(0,std::memory_order_relaxed);
        a.compactLastPassFrame=frame;
        a.compactState.store(0,std::memory_order_release);
        return;
    }

    // ---- state 0: open a pass, but ONLY when the box is idle --------------------
    // EVERY WAY THIS DECLINES IS NAMED (2026-09-14, first night: the vertex lane
    // silently never opened on one of three legs and the log could not say which gate
    // refused it, so the negative control never got a move to corrupt. Same
    // silent-diagnostics lesson [ATLAS-SHRINK] round 2 learned). Throttled to one line
    // per pool per 10 s, and only while there is bound-free space worth reclaiming.
    const char* declineReason=nullptr;
    uint64_t dBoundFree=0,dEffUsed=0,dEffCap=0;uint32_t dCands=0;
    auto declineWitness=[&]() {
        if (!declineReason) return;
        static std::chrono::steady_clock::time_point s_last[2]{};
        const auto now=std::chrono::steady_clock::now();
        if (s_last[which]!=std::chrono::steady_clock::time_point{} &&
            std::chrono::duration<double>(now-s_last[which]).count()<10.0) return;
        s_last[which]=now;
        std::printf("[ATLAS-COMPACT] skipped pool=%s reason=%s boundFreeMB=%.0f liveMB=%.0f "
                    "boundCapMB=%.0f residentMB=%.0f cands=%u parked=%zu sliverSkips=%llu wasted=%llu"
                    " shedPasses=%llu burstSubmits=%llu burstDone=%llu burstCarves=%llu recommitOnFull=%llu liveInUnbound=%llu"
                    " burstDemandCarves=%llu burstDemandDone=%llu holdTicks=%llu holdEvents=%llu holdMaxFrames=%llu f=%llu\n",
            name,declineReason,dBoundFree/double(MB),dEffUsed/double(MB),dEffCap/double(MB),
            a.sparse.resident()/double(MB),dCands,a.compactSkip.size(),
            (unsigned long long)g_atlasSliverSkips[which?1:0],(unsigned long long)g_atlasWastedPasses[which?1:0],
            (unsigned long long)g_atlasCompactShedPasses[which?1:0],(unsigned long long)g_atlasBurstSubmits[which?1:0],
            (unsigned long long)g_atlasBurstDone[which?1:0],(unsigned long long)g_atlasBurstCarves[which?1:0],
            (unsigned long long)g_atlasRecommitOnFull[which?1:0],(unsigned long long)g_atlasLiveInUnbound[which?1:0],
            (unsigned long long)g_atlasBurstDemandCarves[which?1:0],(unsigned long long)g_atlasBurstDemandDone[which?1:0],
            (unsigned long long)g_atlasHoldTicks,(unsigned long long)g_atlasHoldEvents,(unsigned long long)g_atlasHoldMaxFrames,
            static_cast<unsigned long long>(frame));
        std::fflush(stdout);
    };
    /* [ATLAS-P2 lane M 10-03] the decline guarded FRAME TIME (each relocation flush waits for queue idle), not
     * correctness: under pressure a pass may open, at a slower cadence. Opt-out OPENGIRL_ATLAS_COMPACT_ON_SHED=0. */
    constexpr uint64_t SHED_INTERVAL_FRAMES=120;
    if (shedding && !atlasCompactOnShedOn()) { declineReason="governor_shedding"; declineWitness(); return; }
    if (shedding && a.compactLastPassFrame && frame-a.compactLastPassFrame<SHED_INTERVAL_FRAMES) return;   // rate limit: not a decline
    if (frame-a.compactLastPassFrame<intervalFrames && a.compactLastPassFrame) return;  // rate limit: not a decline
    {   // no upload burst in flight (a small floor, not zero: there is always dribble)
        // [ATLAS-COPY-FENCE lane M 2026-10-11] + the last body's late-flushed copies (they left this
        // queue a frame early); this probe runs before prepareFrame's drain consumes the count.
        // Read before the leaf lock: the flag's first call runs a getenv, which stays outside it.
        const size_t lateN = atlasCopyFenceEnabled() ? _atlasLateDrained.load(std::memory_order_relaxed) : 0u;
        std::lock_guard<std::mutex> lk(_pendingAtlasMutex);
        if (_pendingAtlasCopies.size() + lateN > 8) { declineReason="uploads_pending"; }
    }
    if (declineReason) { declineWitness(); return; }
    // (_pendingAtlasStagingCopies / _inflightAtlasStagingCopies are render-thread-only
    // containers and are deliberately NOT read here -- an idleness heuristic is not
    // worth a cross-thread vector read. Correctness for those blocks is enforced by
    // identity inside the drain's `pendingUpload` set, not by this gate.)
    {   // the carve lane owns the relocation queue when it is non-empty
        std::lock_guard<std::mutex> lk(_pendingRelocMutex);
        if (!_pendingRelocations.empty()) { declineReason="reloc_queue_busy"; }
    }
    if (declineReason) { declineWitness(); return; }
    const auto usage=getAtlasUsageStats();
    const uint32_t used=which?usage.indexUsedBytes:usage.vertexUsedBytes;
    const uint32_t cap =which?usage.indexCapacity :usage.vertexCapacity;
    if (!cap) return;
    const VkDeviceSize chunk=a.sparse.chunkBytes();
    const uint64_t quar=atlasQuarantinedBytes(a);
    // BOUND-RELATIVE PRESSURE. `used`/`cap` count quarantine placeholders, which is
    // right for the mesh pump (it must not place there) and WRONG for every decision
    // about whether more space is needed: a released chunk is not capacity. Subtract
    // the placeholders from both and the two numbers become live-vs-bound.
    const uint64_t effUsed=used>quar?used-quar:0;                 // live bytes
    const uint64_t effCap =cap >quar?static_cast<uint64_t>(cap)-quar:0;  // bound allocatable
    const uint64_t boundFree=effCap>effUsed?effCap-effUsed:0;     // == resident - live
    // STOP FLOOR. Leave at least this much BOUND free space so a re-entry allocates
    // instead of waiting for a recommit, and so the pump's used/capacity ratio (which
    // still counts placeholders) can never climb into its 0.88 throttle: with the
    // floor at 14% of capacity, used/cap tops out at 86%.
    // FORCING LEVER (diagnostic, default OFF -- the same shape as the governor's
    // OPENGIRL_VRAM_TARGET_PCT arm). A 6 GB box at TestVenue runs the vertex atlas at 93%
    // of a 2304 MB cap with 162 MB free, so the idle gates below correctly never open
    // there and the lane cannot be exercised end-to-end on the bench. =1 drops the
    // floor to two chunks and the pressure gate to 99% so a proof leg can run it.
    static const bool force=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_COMPACT_FORCE");
        return e && e[0]=='1';
    }();
    const uint64_t floorB=force?chunk
        :atlas_release::idle_floor(cap,chunk,which==1,atlasIndexFloorOn());   /* [ATLAS-P2] index floor; vertex unchanged */
    dBoundFree=boundFree;dEffUsed=effUsed;dEffCap=effCap;
    if (boundFree<floorB+chunk) { declineReason="at_resident_floor"; declineWitness(); return; }
    if (effCap && effUsed*100>=effCap*(force?99ull:60ull)) { declineReason="bound_pressure"; declineWitness(); return; }

    // ===== CHUNK SELECTION IS TOP-DOWN, AND THAT IS THE WHOLE FIX (2026-09-14) =====
    // The first version picked the resident chunk with the FEWEST live bytes. That is
    // self-defeating, and the first FORCE leg measured it exactly:
    //   [ATLAS-COMPACT] chunk=3 liveInChunkMB=0.79 enq=5 movedMB=0.00 chunkFreed=0
    //   [AtlasReloc] committed=161 bytesMB=17 noSlot=0 skipped=220 avoid=220 retries=3623
    // `noSlot=0` with `avoid=220`: the allocator NEVER failed to find a slot -- it kept
    // returning slots INSIDE the window being vacated, 16 retries deep, until the block
    // was skipped. The reason is that the emptiest chunk is by construction the one
    // holding the most free space, `atlasZoneFit` walks an address-ordered free list
    // from the LOW end, and the chunks it picked (3 and 9 of 72) were near the BOTTOM of
    // the atlas -- so first-fit offered that window first, every time. Evacuation
    // stalled at 0.79 MB and no chunk was ever freed.
    //
    // Taking the HIGHEST-offset eligible chunk instead makes the two halves cooperate
    // rather than fight: a bottom-up first-fit allocator structurally prefers holes
    // BELOW the window, so the avoid-window is satisfied on the first attempt instead
    // of after 16 held rejects. It is also the same top-down rule the 4c carve already
    // uses ("the tops of the zones are where the virgin gaps are, and taking from the
    // top keeps each zone's live set packed low"), so the chunk this lane empties is
    // exactly the chunk the carve's top-down scan reaches first.
    //
    // This is the allocation-side fix in effect: rather than thread an exclusion
    // parameter through atlasZoneFit's hot path, place the window where first-fit will
    // not go. Half-live or fuller is still refused -- that is a copy cost cap, not a
    // selection rule.
    uint32_t bestIdx=UINT32_MAX;uint64_t bestLo=0,bestHi=0,bestLive=0;
    {
        std::lock_guard<std::mutex> lk(a.mutex);
        for (size_t i=a.sparse.chunkCount();i-- >0;) {
            const auto& c=a.sparse.chunk(i);
            if (c.state!=SparseAtlasStorage::ChunkState::Resident || c.memory==VK_NULL_HANDLE) continue;
            if (c.offset+c.size>a.capacity) continue;
            bool parked=false;
            for (uint32_t s:a.compactSkip) if (s==static_cast<uint32_t>(i)) { parked=true; break; }
            if (parked) continue;
            ++dCands;
            const uint32_t lo=static_cast<uint32_t>(c.offset),hi=static_cast<uint32_t>(c.offset+c.size);
            const uint64_t freeB=atlasFreeBytesInRangeLocked(a,lo,hi);
            const uint64_t live=(hi-lo)>freeB?(hi-lo)-freeB:0;
            if (live==0 || live*2>c.size) continue;   // empty = the carve's job; >half live = too dear
            /* [ATLAS-P1] defence in depth: a chunk whose only "live" bytes are below one stride holds a carve sliver,
             * not a mesh -- nothing to move. Counted (sliverSkips); with the aligned granule it must stay ~0. */
            if (live<a.alignment) { ++g_atlasSliverSkips[which?1:0]; continue; }
            bestIdx=static_cast<uint32_t>(i);bestLo=lo;bestHi=hi;bestLive=live;
            break;                                   // highest-offset eligible chunk wins
        }
    }
    if (bestIdx==UINT32_MAX) {
        // Nothing eligible. If every candidate is parked, unpark and let the next
        // pass re-measure -- the live set moves, and a chunk that refused once can
        // become emptiable after its neighbours are packed.
        declineReason=a.compactSkip.empty()?"no_eligible_chunk":"all_parked";
        declineWitness();
        // Unparking used to happen the moment nothing was eligible, which turned a
        // single un-emptiable chunk into a retry livelock: park -> nothing eligible ->
        // unpark -> pick the same chunk -> 16 held allocator retries per block, 16,114
        // in one measured leg, all under a.mutex on the render thread. Unpark on a long
        // cooldown instead; a TP/clear quiesce still resets it immediately.
        constexpr uint64_t UNPARK_COOLDOWN_FRAMES=3600;
        if (!a.compactSkip.empty() && frame-a.compactSkipClearedFrame>=UNPARK_COOLDOWN_FRAMES) {
            a.compactSkip.clear();
            a.compactSkipClearedFrame=frame;
        }
        a.compactLastPassFrame=frame;
        return;
    }
    a.compactTargetLiveAtOpen=bestLive;
    a.compactTargetChunk.store(bestIdx,std::memory_order_relaxed);
    a.compactBudget.store(static_cast<uint32_t>(std::min<uint64_t>(budgetBytes,UINT32_MAX)),
                          std::memory_order_relaxed);
    a.compactMovedBytes.store(0,std::memory_order_relaxed);
    a.compactMovedRegions.store(0,std::memory_order_relaxed);
    a.compactEnqueued.store(0,std::memory_order_relaxed);
    a.compactEnqBytes.store(0,std::memory_order_relaxed);
    a.compactWaitTicks=0;
    ++a.compactPassNo;
    if (shedding) ++g_atlasCompactShedPasses[which?1:0];   /* [ATLAS-P2] a pass opened under pressure */
    a.compactTarget.store((static_cast<uint64_t>(bestHi)<<32)|bestLo,std::memory_order_release);
    a.compactState.store(1,std::memory_order_release);   // publish LAST
}

float ResourceManager::atlasResidentMB() const {
    constexpr float MBf=1024.0f*1024.0f;
    float r=0.0f;
    for (const AtlasBuffer* a:{&_vertexAtlas,&_indexAtlas}) {
        if (a->sparse.buffer()) r+=static_cast<float>(a->sparse.resident())/MBf;
        else r+=static_cast<float>(a->capacity)/MBf;
    }
    return r;
}

float ResourceManager::atlasAllocatedMB() const {
    constexpr float MBf=1024.0f*1024.0f;
    float r=0.0f;
    for (const AtlasBuffer* a:{&_vertexAtlas,&_indexAtlas}) {
        if (a->sparse.buffer()) r+=static_cast<float>(a->sparse.allocatedBytes())/MBf;
        else r+=static_cast<float>(a->capacity)/MBf;
    }
    return r;
}

void ResourceManager::cleanupAtlasBuffers() {
    VkDevice device = _ctx->device;

    // ROUND 5: the relocation move-oracle readback buffer. Same idle-device lifetime
    // as the atlases it reads from.
    if (_relocOracleBuf != VK_NULL_HANDLE) {
        if (_relocOracleMapped) { vkUnmapMemory(device, _relocOracleMem); _relocOracleMapped = nullptr; }
        JR_vkDestroyBuffer(device, _relocOracleBuf, nullptr);
        vkFreeMemory(device, _relocOracleMem, nullptr);
        _relocOracleBuf = VK_NULL_HANDLE; _relocOracleMem = VK_NULL_HANDLE; _relocOracleCap = 0;
    }

    // Free atlas handle pool entries (don't destroy VkBuffer — we do that below)
    bumpBufferLayoutGen();   // [JSSBO-CD] atlas cleanup
    if (_vertexAtlasHandle != INVALID_BUFFER) {
        _bufferPool.free(_vertexAtlasHandle);
        _vertexAtlasHandle = INVALID_BUFFER;
    }
    if (_indexAtlasHandle != INVALID_BUFFER) {
        _bufferPool.free(_indexAtlasHandle);
        _indexAtlasHandle = INVALID_BUFFER;
    }

    auto destroyAtlas = [device](AtlasBuffer& atlas) {
        if (atlas.sparse.buffer()) {
            atlas.sparse.cleanup();atlas.buffer=VK_NULL_HANDLE;atlas.memory=VK_NULL_HANDLE;
            return;
        }
        if (atlas.mapped) {
            vkUnmapMemory(device, atlas.memory);
            atlas.mapped = nullptr;
        }
        if (atlas.buffer != VK_NULL_HANDLE) {
            JR_vkDestroyBuffer(device, atlas.buffer, nullptr);
            atlas.buffer = VK_NULL_HANDLE;
        }
        if (atlas.memory != VK_NULL_HANDLE) {
            vkFreeMemory(device, atlas.memory, nullptr);
            atlas.memory = VK_NULL_HANDLE;
        }
    };

    destroyAtlas(_vertexAtlas);
    destroyAtlas(_indexAtlas);
}

// ---------------------------------------------------------------------------
// Session-42 TAM Warm-tier S2: Host atlas init / cleanup / usage snapshot.
//
// The host atlas pair lives parallel to the existing DEVICE_LOCAL atlases.
// On UMA paths a memory type with both DEVICE_LOCAL_BIT and HOST_VISIBLE_BIT
// is reused for unified-region backing; on discrete the host atlases sit in
// pinned system RAM (HOST_VISIBLE+HOST_COHERENT). Both paths persistently map.
//
// Path detection happens once at init and is reported to mesh_cache.cpp via
// the public C API (mesh_cache_set_warm_tier_path / _impl) so the demote/
// promote functions can branch correctly.
// ---------------------------------------------------------------------------

void ResourceManager::initHostAtlasBuffers() {
    _umaMemoryTypeIndex = hostAtlasDetectUmaMemoryType(
        _ctx, &_warmTierPath, &_umaHeapBytesDetected);

    // Forward path to mesh_cache TU (separate translation unit). Public C API
    // wrapper lives in renderer_c_api.cpp; calling the _impl directly here
    // avoids needing renderer_c_api.h in resource_manager.cpp.
    extern void mesh_cache_set_warm_tier_path_impl(uint32_t);
    mesh_cache_set_warm_tier_path_impl(static_cast<uint32_t>(_warmTierPath));

    hostAtlasInit(
        _ctx,
        _hostVertexAtlas,
        HOST_VERTEX_ATLAS_SIZE,
        PBR_VERTEX_STRIDE,
        VK_BUFFER_USAGE_VERTEX_BUFFER_BIT,
        _warmTierPath,
        _umaMemoryTypeIndex,
        "HostVertex");

    hostAtlasInit(
        _ctx,
        _hostIndexAtlas,
        HOST_INDEX_ATLAS_SIZE,
        INDEX_ALIGNMENT,
        VK_BUFFER_USAGE_INDEX_BUFFER_BIT,
        _warmTierPath,
        _umaMemoryTypeIndex,
        "HostIndex");

    /* T12FREEZE ARM A (2026-08-18) — pay the 2.5 GB here, not mid-flight.
     *
     * hostAtlasInit above deliberately allocates NOTHING; the first
     * hostAtlasSuballocate materializes. In a live session that first
     * suballoc is the per-frame tier drain on the render thread inside an
     * `unsafe` FFI call, and it froze 69/69 demoting legs exactly once
     * (p50 209 ms, max 2,913 ms — `_T12FREEZE_DIAGNOSIS_2026-08-18.md`).
     *
     * initHostAtlasBuffers runs from ResourceManager::init — engine startup,
     * before the world is drawable — so the same wall-clock cost lands where
     * a user reads it as load time. hostAtlasEnsureMaterialized is idempotent
     * and double-checked-locked, so the later suballoc paths degrade to one
     * relaxed atomic load. */
    if (hostAtlasPrewarmMode() == HOST_ATLAS_PREWARM_INIT) {
        hostAtlasEnsureBothOrNone(_hostVertexAtlas, _hostIndexAtlas);
    }
}

/* T12FREEZE ARM A′ (2026-08-18) — the login-complete payment point.
 *
 * Same two idempotent calls as Arm A, reached from the render thread at the
 * login-complete boundary instead of at engine init. Exists so a session that
 * never logs in (menu-sitting, smoke test) never commits the 2.5 GB. No-op
 * unless OPENGIRL_HOST_ATLAS_PREWARM=login selected this arm, and a no-op by
 * construction under Arm A (already materialized → one atomic load).
 *
 * PIN_RENDER: this creates and maps Vulkan buffers. Render thread only. */
void ResourceManager::prewarmHostAtlasBuffers() {
    if (hostAtlasPrewarmMode() != HOST_ATLAS_PREWARM_LOGIN) return;
    hostAtlasEnsureMaterialized(_hostVertexAtlas);
    hostAtlasEnsureMaterialized(_hostIndexAtlas);
}

void ResourceManager::cleanupHostAtlasBuffers() {
    hostAtlasCleanup(_ctx, _hostVertexAtlas);
    hostAtlasCleanup(_ctx, _hostIndexAtlas);
    _warmTierPath = HOST_ATLAS_PATH_UNINITIALIZED;
    _umaMemoryTypeIndex = UINT32_MAX;
    _umaHeapBytesDetected = 0;
}

ResourceManager::HostAtlasUsageSnapshot ResourceManager::getHostAtlasUsageStats() {
    HostAtlasUsageSnapshot snap = {};
    {
        const HostAtlasUsageStats v = hostAtlasGetUsage(_hostVertexAtlas);
        snap.hostVertexUsedBytes = v.usedBytes;
        snap.hostVertexCapacity = v.capacity;
        snap.hostVertexLargestFreeContiguous = v.largestFreeContiguous;
    }
    {
        const HostAtlasUsageStats i = hostAtlasGetUsage(_hostIndexAtlas);
        snap.hostIndexUsedBytes = i.usedBytes;
        snap.hostIndexCapacity = i.capacity;
        snap.hostIndexLargestFreeContiguous = i.largestFreeContiguous;
    }
    return snap;
}

// Leak-fix (2026-06-25) Step 3 — bump-pool + host-spill telemetry. Sums the
// LIVE blocks in _bufferMemPool (a dead/reclaimed slot has memory ==
// VK_NULL_HANDLE) × their capacity, and reports the cumulative host-spill
// volume. Cheap O(_bufferMemPool.size()) walk; called once per perf-trace
// frame. NOTE: not separately mutexed — the C-API entry point that forwards to
// this runs under g_engineResourceMutex (same lock as the pool mutators), so
// the read is consistent with the createBuffer/poolFree writers.
void ResourceManager::getMemPoolStats(uint64_t& liveBytes, uint32_t& liveBlocks, uint64_t& hostSpillBytes) {
    uint64_t bytes = 0;
    uint32_t blocks = 0;
    for (const auto& block : _bufferMemPool) {
        if (block.memory != VK_NULL_HANDLE) {
            bytes += block.capacity;
            blocks++;
        }
    }
    liveBytes = bytes;
    liveBlocks = blocks;
    hostSpillBytes = _hostSpillBytes;
}

// R3 atlas-fragmentation PREVENTION (2026-07-06, design _ATLAS_FRAG_R3). Two
// independent opt-out gates, read once (C++11 magic-static => thread-safe; the
// file's s_twoEndedEnabled idiom). Default ON; "0" => byte-identical legacy path.
//   OPENGIRL_ATLAS_BUCKET  -- size-bucket rounding (atlasBucketRound below).
//   OPENGIRL_ATLAS_BESTFIT -- smallest-fitting reuse in atlasZoneFit/atlasZoneFitTop.
static inline bool atlasBucketEnabled() {
    static const bool v = []() {
        const char* e = og_getenv("OPENGIRL_ATLAS_BUCKET");
        return !(e && e[0] == '0');
    }();
    return v;
}
static inline bool atlasBestFitEnabled() {
    static const bool v = []() {
        const char* e = og_getenv("OPENGIRL_ATLAS_BESTFIT");
        return !(e && e[0] == '0');
    }();
    return v;
}

// R3 PREVENTION Step 1 -- size-bucket rounding. Round an atlas reservation UP to a
// coarse per-size-class grid so freed holes land on that grid and a same-bucket
// alloc reuses a freed slot EXACTLY (no split, no remainder sliver) -- the
// segregated-fit cure for external fragmentation, CPU-only, zero data movement.
// The GPU data copy still uses the caller's REAL byte size (the trailing pad is
// never written and never drawn: the draw build derives vertexOffset =
// atlasOffset/stride from real vertex/index counts, so the pad bytes are inert).
//
// LADDERS (bytes), indexed by startClass {0=SMALL<=64K, 1=MED<=256K, 2=LARGE<=1M,
// 3=HUGE}. *** VERTEX steps MUST be multiples of 52 (== PBR_VERTEX_STRIDE) ***: a
// rounded slot is then itself a 52-multiple, so when it is freed and a same-bucket
// alloc reuses it the 52-aligned start lands with prePadding==0 and the atlasZoneFit
// split does NOT re-emit a sub-52 sliver (the whole point -- red-team BLOCKER #1).
// Steps chosen near a power-of-two KB target, rounded to a 52-multiple:
//   SMALL   78*52 =   4056 (~3.96 KB)    MED   308*52 =  16016 (~15.6 KB)
//   LARGE 1260*52 =  65520 (~64.0 KB)    HUGE 2521*52 = 131092 (~128.0 KB)
// Worst-case INTERNAL waste = (step-1) bytes: SMALL <3.96KB, MED <15.6KB, LARGE
// <64KB, HUGE <128KB. The HUGE step is deliberately CONSERVATIVE (128KB, not the
// design's 256KB) so a ~1MB HUGE wastes <=12.8% and a 4MB HUGE <=3.2% -- keeping
// HUGE FULLs from rising (the ABAB guardrail metric; most HUGE allocs are 1-4MB per
// the recon histogram). INDEX steps use align=4 (a plain power-of-two grid, already
// sliver-safe): 2/8/32/128 KB. Ladders are compile-time constants (no runtime _KB
// tunable) so the load-bearing 52-multiple invariant can never be broken by env typo.
static inline uint32_t atlasBucketRound(uint32_t size, uint32_t startClass, bool isVertex) {
    if (!atlasBucketEnabled()) return size;      // opt-out => byte-identical legacy sizing
    if (startClass >= 4u) return size;           // 4 == ATLAS_NUM_CLASSES; defensive bound
    static const uint32_t vtxStep[4] = { 78u*52u, 308u*52u, 1260u*52u, 2521u*52u };  // all 52-multiples
    static const uint32_t idxStep[4] = { 2u*1024u, 8u*1024u, 32u*1024u, 128u*1024u };
    const uint32_t step = isVertex ? vtxStep[startClass] : idxStep[startClass];
    if (step == 0u) return size;
    uint32_t rounded = ((size + step - 1u) / step) * step;
    return (rounded < size) ? size : rounded;    // uint32 overflow guard (never at atlas sizes)
}

// First-fit-then-bump within ONE size-class zone (or the reserve). Returns the
// alloc offset or UINT32_MAX on no-fit. Caller holds atlas.mutex. `freeList`,
// `bumpOffset`, and `bumpCeiling` select the region (a slab zone, or the reserve);
// this is the EXACT same first-fit + bump logic the single-region path used —
// pre/post padding re-enters the SAME free-list, preserving every reclaimed byte.
// R3 Step 2: OPENGIRL_ATLAS_BESTFIT (default ON) switches the free-list scan from
// first-fit to BEST-fit (smallest region that fits) -- with Step-1 bucketing this
// becomes an exact-bucket match when a same-bucket hole exists (zero split), so the
// region count collapses. "0" => first-fit == byte-identical legacy (break on first
// fit; identical region chosen + identical split).
static uint32_t atlasZoneFit(std::map<uint32_t, uint32_t>& freeList,
                             uint32_t& bumpOffset, uint32_t bumpCeiling,
                             uint32_t alignment, uint32_t size,
                             uint32_t& outAllocCount) {
    const bool bestFit = atlasBestFitEnabled();
    auto chosen = freeList.end();
    uint32_t chosenSize = UINT32_MAX;
    for (auto it = freeList.begin(); it != freeList.end(); ++it) {
        uint32_t regionOffset = it->first;
        uint32_t regionSize   = it->second;
        uint32_t alignedStart = ((regionOffset + alignment - 1) / alignment) * alignment;
        uint32_t prePadding   = alignedStart - regionOffset;
        if (prePadding + size <= regionSize) {
            if (!bestFit) { chosen = it; break; }        // first-fit (legacy): first fitting region
            if (regionSize < chosenSize) {               // best-fit: smallest fitting region
                chosen = it;
                chosenSize = regionSize;
            }
        }
    }
    if (chosen != freeList.end()) {
        uint32_t regionOffset = chosen->first;
        uint32_t regionSize   = chosen->second;
        uint32_t alignedStart = ((regionOffset + alignment - 1) / alignment) * alignment;
        uint32_t prePadding   = alignedStart - regionOffset;
        uint32_t allocOffset  = alignedStart;
        uint32_t allocEnd     = allocOffset + size;
        uint32_t regionEnd    = regionOffset + regionSize;
        freeList.erase(chosen);
        if (prePadding > 0) {
            freeList[regionOffset] = prePadding;
        }
        if (allocEnd < regionEnd) {
            freeList[allocEnd] = regionEnd - allocEnd;
        }
        outAllocCount++;
        return allocOffset;
    }
    // No free-list fit: bump pointer within this region.
    uint32_t aligned = ((bumpOffset + alignment - 1) / alignment) * alignment;
    if (aligned + size > bumpCeiling) {
        return UINT32_MAX;
    }
    bumpOffset = aligned + size;
    outAllocCount++;
    return aligned;
}

// R2 two-ended bump (2026-07-03). The TOP-DOWN mirror of atlasZoneFit, used for
// every SPILL placement so foreign (cross-class) allocs pack against a zone's
// ceiling while the zone's own native allocs pack against its base — the virgin
// gap [nextOffset, topOffset) is the shrinking no-man's-land between the two
// cursors. `topOffset` is the ceiling-down bump cursor; `floor` is the zone's
// bottom cursor (nextOffset) that the top bump must never cross. Descending
// first-fit prefers the HIGHEST free hole, then bumps DOWN from topOffset.
// ALIGNMENT IS LOAD-BEARING: the chosen start is aligned DOWN to a multiple of
// `alignment` (vk_engine derives vertexOffset = atlasOffset/stride and
// firstIndex = atlasOffset/elemSize — a misaligned start renders black shards).
// Caller holds atlas.mutex. Implemented as a forward scan collecting the
// highest-offset fitting hole (behaviorally identical to a reverse first-fit,
// but avoids the reverse_iterator .base() erase footgun — per design note).
static uint32_t atlasZoneFitTop(std::map<uint32_t, uint32_t>& freeList,
                                uint32_t& topOffset, uint32_t floor,
                                uint32_t alignment, uint32_t size,
                                uint32_t& outAllocCount) {
    // Descending first-fit: prefer the HIGHEST free hole that fits. std::map is
    // ascending by offset, so scan forward and keep the last (highest) candidate
    // whose down-aligned start stays inside the hole.
    // R3 Step 2: OPENGIRL_ATLAS_BESTFIT (default ON) instead keeps the SMALLEST
    // fitting hole (best-fit) so bucketed spill lands in an exact-bucket hole and
    // stops splitting big holes. "0" => keep the highest fitting hole == byte-identical.
    const bool bestFit = atlasBestFitEnabled();
    auto best = freeList.end();
    uint32_t bestSize = UINT32_MAX;
    for (auto it = freeList.begin(); it != freeList.end(); ++it) {
        uint32_t regionOffset = it->first;
        uint32_t regionSize   = it->second;
        if (regionSize < size) continue;
        uint32_t regionEnd    = regionOffset + regionSize;
        uint32_t alignedStart = ((regionEnd - size) / alignment) * alignment;
        if (alignedStart < regionOffset) continue; // alignment fell below the hole
        if (!bestFit) {
            best = it;                              // legacy: keep the HIGHEST fitting (last wins)
        } else if (regionSize < bestSize) {
            best = it;                              // best-fit: keep the SMALLEST fitting hole
            bestSize = regionSize;
        }
    }
    if (best != freeList.end()) {
        uint32_t regionOffset = best->first;
        uint32_t regionSize   = best->second;
        uint32_t regionEnd    = regionOffset + regionSize;
        uint32_t alignedStart = ((regionEnd - size) / alignment) * alignment;
        freeList.erase(best);
        // Re-insert the low remainder (pre-gap) and the high remainder (post-gap).
        if (alignedStart > regionOffset) freeList[regionOffset] = alignedStart - regionOffset;
        uint32_t allocEnd = alignedStart + size;
        if (allocEnd < regionEnd) freeList[allocEnd] = regionEnd - allocEnd;
        outAllocCount++;
        return alignedStart;
    }
    // No free-list hole: bump DOWN from topOffset with floor = the zone's bottom
    // bump (nextOffset). Refuse rather than cross the native region.
    if (topOffset < size) return UINT32_MAX;
    uint32_t aligned = ((topOffset - size) / alignment) * alignment;
    if (aligned < floor) return UINT32_MAX;
    topOffset = aligned;
    outAllocCount++;
    return aligned;
}

// ===========================================================================
// ATLAS RAILS (2026-08-04, cliffroom arc)
// ===========================================================================
//
// WHAT WAS MISSING. The vertex/index atlas is a startup reservation — by far the
// largest single thing this engine holds.
// ⚠ THE NUMBERS BELOW ARE HISTORICAL. This paragraph said "a fixed 1536MB/256MB
// reservation — 1792MB of a 6GB card" long after the shipped constants became
// 2048/341 (2389MB), and as of 2026-08-12 the sizes are not fixed at all: they are
// DERIVED per-launch from the device heap by vram_scale.cpp (2048/341 on the 6GB card
// this was written against, more on a bigger one). Left in place because the argument
// that follows is still exactly right; corrected here because a comment that names a
// stale constant AND a since-deleted "fixed" is how the next reader gets misled twice.
// Re-sizing it is the obvious headroom lever and it has been
// PARKED for months, correctly: the header's own history records a 2048MB bump
// that cost -58% fps, and shrinking risks atlas-FULL, whose documented symptom
// is black shards. The blocker was never the arithmetic. It was that we could
// not SEE the failure coming, so any sizing change was a one-way bet.
//
// These rails make it a reversible experiment, which is the deliverable — not a
// size change. Three things, all default-ON, none of which touch a policy:
//
//   1. AN APPROACH WITNESS. atlasWatchClass fires at 95% and again at 99% of a
//      ZONE (not of the whole atlas — a saturated SMALL zone spilling into LARGE
//      is invisible in a global occupancy number, and it is the per-zone
//      saturation that actually drives spill). Latched with 90% re-arm.
//
//   2. A CONSEQUENCE WITNESS. When the device atlas refuses an allocation there
//      are three very different outcomes and the allocator cannot distinguish
//      them, because the decision is made by its CALLER: the host-atlas spill
//      absorbs it (bounded, LRU, fine), the bump pool absorbs it (device memory
//      OUTSIDE the atlas — headroom silently moves rather than being saved), or
//      nothing absorbs it and the geometry is never uploaded. That last case is
//      the black shard, and it was the only genuinely SILENT one. atlasFullWitness
//      names the tier.
//
//   3. A SYNTHETIC PROOF. OPENGIRL_ATLAS_TEST_MB shrinks the atlas to an absurd
//      ceiling so both witnesses can be demonstrated firing on demand instead of
//      being taken on faith until the next dense-region emergency.
//
// The pre-existing detailed `[Atlas] %s atlas FULL` line is deliberately left
// BYTE-IDENTICAL. Analysis scripts count it, and the instrument-defect rule says
// a fix-forward that silently changes what an oracle emits voids the verdicts
// banked against it. The new alarm is an ADDITION beside it.

// Effective atlas sizes. The constants, unless the synthetic-test knob is set.
// OPENGIRL_ATLAS_TEST_MB is test-only scaffolding: it exists so the witnesses
// above can be shown firing, and it announces itself loudly because a run with a
// 64MB atlas is not a run whose frame times mean anything.
uint32_t ResourceManager::atlasTestMB() {
    static const uint32_t s_mb = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_TEST_MB");
        if (!e || !e[0]) return 0u;
        char* end = nullptr;
        const unsigned long v = std::strtoul(e, &end, 10);
        // UPPER BOUND IS 4095, NOT 4096, AND THAT IS THE WHOLE POINT (2026-08-10).
        // vertexAtlasSize() computes `mb * 1024u * 1024u` in uint32. At mb=4096 that
        // is 4294967296, which wraps to ZERO -- a "4GB atlas" request would have
        // silently produced a 0-byte atlas. 4095MB = 4293918720 is the largest value
        // the uint32 expression can hold, so the range check is the guard.
        if (end == e || v == 0ul || v > 4095ul) {
            fprintf(stderr, "[ATLAS-TEST] OPENGIRL_ATLAS_TEST_MB=\"%s\" is not a size in "
                            "1..4095 — ignored, using the shipped atlas sizes\n", e);
            return 0u;
        }
        fprintf(stderr,
            "[ATLAS-TEST] ***** SYNTHETIC LOW-CEILING ATLAS: %lu MB vertex / %lu MB index "
            "(shipped: %u / %u MB) — THIS RUN'S PERFORMANCE NUMBERS ARE MEANINGLESS. "
            "This knob exists only to demonstrate the [ATLAS-FULL] witnesses. *****\n",
            v, (v / 6ul) < 8ul ? 8ul : (v / 6ul),
            ResourceManager::VERTEX_ATLAS_SIZE / (1024u * 1024u),
            ResourceManager::INDEX_ATLAS_SIZE / (1024u * 1024u));
        return static_cast<uint32_t>(v);
    }();
    return s_mb;
}

// REAL (non-test) shipped-size dial, 2026-08-10. The project rule is that a feature
// ships default-ON and any flag is an opt-OUT; OPENGIRL_ATLAS_TEST_MB cannot serve as
// that opt-out because it prints "PERFORMANCE NUMBERS ARE MEANINGLESS" and is
// documented as synthetic scaffolding. So the shipped constants get their own dial,
// which changes the size WITHOUT invalidating the run.
//
// Same 1..4095 bound as the test knob, for the same uint32 reason. Callers cache the
// result in a function-local static: vertexAtlasSize() is read per-frame by the
// stats path (vtxAtlasCapMB), and og_getenv() per frame is not acceptable there.
static uint32_t atlasEnvSizeMB(const char* var, uint32_t shippedMB) {
    const char* e = og_getenv(var);
    if (!e || !e[0]) return shippedMB;
    char* end = nullptr;
    const unsigned long v = std::strtoul(e, &end, 10);
    if (end == e || v == 0ul || v > 4095ul) {
        fprintf(stderr, "[ATLAS-SIZE] %s=\"%s\" is not a size in 1..4095 - ignored, "
                        "using the shipped %u MB\n", var, e, shippedMB);
        return shippedMB;
    }
    fprintf(stderr, "[ATLAS-SIZE] %s=%lu MB (shipped default %u MB)\n",
            var, v, shippedMB);
    return static_cast<uint32_t>(v);
}

// VRAM AUTO-SCALE (2026-08-12; atlas sizing v2 2026-09-07). The `shipped default` these
// two resolve against is no longer the compile-time constant — it is vramscale::get(),
// derived once at init from the device's device-local heap SIZE. v2 grows the atlas to
// the real VRAM headroom (safe budget minus a fixed texture/FB reserve): on the 6GB
// bench card the derivation returns ~2304/384 (was 2048/341), and ~3648/608 on an 8GB
// card. The compile-time VERTEX_ATLAS_SIZE/INDEX_ATLAS_SIZE constants below are now the
// autoscale-OFF pin (OPENGIRL_VRAM_AUTOSCALE=0), not the live size. See engine/vram_scale.h.
//
// PRECEDENCE IS UNCHANGED AND DELIBERATE:
//     OPENGIRL_ATLAS_TEST_MB  >  OPENGIRL_VERTEX_ATLAS_MB / _INDEX_ATLAS_MB
//                             >  auto-scale  >  shipped constants
// An explicit operator dial must never be overridden by a derivation — a knob the
// operator set and the engine ignored is the collapsed-state bug. atlasEnvSizeMB()
// already returns its `shippedMB` argument untouched when the var is unset, so passing
// the derived value in is the whole change: the dial keeps winning when present.
uint32_t ResourceManager::vertexAtlasSize() {
    const uint32_t testMB = atlasTestMB();          // synthetic knob wins if set
    if (testMB) return testMB * 1024u * 1024u;
    static const uint32_t s_mb =
        atlasEnvSizeMB("OPENGIRL_VERTEX_ATLAS_MB", vramscale::get().vertexAtlasMB);
    return s_mb * 1024u * 1024u;
}

uint32_t ResourceManager::indexAtlasSize() {
    const uint32_t testMB = atlasTestMB();
    if (testMB) {
        // Keep roughly the shipped 6:1 vertex:index ratio, with a floor so the index
        // atlas cannot be squeezed below one HUGE allocation and fail for the wrong reason.
        const uint32_t imb = (testMB / 6u) < 8u ? 8u : (testMB / 6u);
        return imb * 1024u * 1024u;
    }
    static const uint32_t s_mb =
        atlasEnvSizeMB("OPENGIRL_INDEX_ATLAS_MB", vramscale::get().indexAtlasMB);
    return s_mb * 1024u * 1024u;
}

// Approach witness. Called under atlas.mutex immediately after a successful
// allocation lands in zone `c`.
//
// COST. The fast path is three integer compares and a subtraction. `virginGap`
// (the untouched span between the zone's bottom bump cursor and its top cursor) is
// an EXACT upper bound on free bytes: everything outside it is either allocated or
// already on the free-list. So while virginGap exceeds 10% of the zone, occupancy
// is provably under 90% and we return without walking anything. The free-list walk
// only runs once a zone is genuinely near its ceiling, which is exactly when we
// want to pay for an accurate number.
void ResourceManager::atlasWatchClass(AtlasBuffer& atlas, uint32_t c, const char* atlasName) {
    if (c >= ATLAS_NUM_CLASSES) return;
    AtlasBuffer::SizeClass& zc = atlas.classes[c];
    const uint32_t zoneBytes = (zc.ceiling > zc.base) ? (zc.ceiling - zc.base) : 0u;
    if (zoneBytes == 0u) return;

    const uint32_t alignedNext =
        ((zc.nextOffset + atlas.alignment - 1u) / atlas.alignment) * atlas.alignment;
    const uint32_t virginGap = (zc.topOffset > alignedNext) ? (zc.topOffset - alignedNext) : 0u;

    // O(1) exit: >10% virgin => occupancy < 90% => below the re-arm line.
    if (static_cast<uint64_t>(virginGap) * 10u > static_cast<uint64_t>(zoneBytes)) {
        zc.witnessLatch = 0;
        return;
    }

    uint64_t freeBytes = virginGap;
    uint32_t maxContig = virginGap;
    for (const auto& [off, sz] : zc.freeList) {
        (void)off;
        freeBytes += sz;
        if (sz > maxContig) maxContig = sz;
    }
    const double occ = 1.0 - (static_cast<double>(freeBytes) / static_cast<double>(zoneBytes));

    if (occ < 0.90) { zc.witnessLatch = 0; return; }

    const uint8_t want = (occ >= 0.99) ? 0x3u : (occ >= 0.95 ? 0x1u : 0x0u);
    const uint8_t fire = static_cast<uint8_t>(want & ~zc.witnessLatch);
    if (!fire) return;
    zc.witnessLatch |= want;

    // NOTE, learned the hard way on this instrument's own first run: do NOT write the
    // other witness's tag into this message. The first draft ended with "see the
    // [ATLAS-FULL] EXHAUSTED lines" as a helpful cross-reference, and every grep for
    // the EXHAUSTED line then matched all 40 APPROACHING lines too — an instrument
    // that silently corrupts the count of its own sibling. Each witness line must be
    // uniquely greppable by its own tag.
    fprintf(stderr,
        "[ATLAS-FULL] APPROACHING — %s atlas zone %s is %.1f%% full "
        "(zone %uMB, free %lluKB in %zu regions, maxContig %uKB, virginGap %uKB). "
        "Beyond ~99%% this zone spills into its neighbours, then out of the atlas "
        "entirely.\n",
        atlasName, atlasClassName(c), occ * 100.0,
        zoneBytes / (1024u * 1024u),
        static_cast<unsigned long long>(freeBytes / 1024u),
        zc.freeList.size(), maxContig / 1024u, virginGap / 1024u);
    fflush(stderr);
}

// Consequence witness. Rate-limited: the first 8 events, then powers of two, then
// every 1024th. A dense-region cold load produces thousands of these in one burst
// (measured: 1,996 inside a single login window, 16,259 in a bad soak) and an
// un-throttled alarm at that rate is indistinguishable from no alarm at all.
void ResourceManager::atlasFullWitness(AtlasBuffer& atlas, const char* atlasName,
                                       uint32_t startClass, uint32_t size,
                                       const char* tier) {
    uint64_t n;
    {
        std::lock_guard<std::mutex> lock(atlas.mutex);
        n = ++atlas.witnessFullSeen;
    }
    const bool print = (n <= 8ull) || ((n & (n - 1ull)) == 0ull) || (n % 1024ull == 0ull);
    if (!print) return;

    fprintf(stderr,
        "[ATLAS-FULL] EXHAUSTED #%llu — %s atlas refused a %uKB %s allocation; "
        "ABSORBED BY: %s\n",
        static_cast<unsigned long long>(n), atlasName, size / 1024u,
        atlasClassName(startClass), tier);
    fflush(stderr);
}

/* [ATLAS-FULL-RL] (2026-12-01, lane-DEVTOOLS F3) -- rate limit for the "[Atlas] ... atlas FULL"
 * line in atlasSuballocate. In a storm-class leg the same tier-promote is refused on every retry,
 * and that line printed once per refusal (thousands per leg), each one paying a full zone
 * free-list walk that exists only to build the line. LOG-ONLY: fullCount and failedDemandMax
 * (the values the eviction tiers and the carve read) are still bumped on EVERY refusal, before
 * this gate. At most one line per atlas per period; the printed line ends in suppressed=<n> =
 * refusals of that atlas NOT printed since its previous line, so events = lines + sum(suppressed).
 * The sibling [ATLAS-FULL] EXHAUSTED witness keeps its own count-based limit (atlasFullWitness).
 * Default ON, 1000 ms. Opt-out OPENGIRL_ATLAS_FULL_LOG_MS=0 = every refusal prints (the old
 * behaviour; suppressed= stays 0). A non-numeric or negative value keeps the default.
 * Lock-free: the vertex and index atlases hold different mutexes. PIN class FREE (any lane). */
static uint32_t atlas_full_log_period_ms() {
    static const uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_FULL_LOG_MS");
        if (!e || !e[0]) return 1000u;
        char* end = nullptr;
        const long v = std::strtol(e, &end, 10);
        if (end == e || *end != '\0' || v < 0) return 1000u;
        return static_cast<uint32_t>(v);
    }();
    return cached;
}
static std::atomic<int64_t>  g_atlasFullLogLastMs[2]     = { {INT64_MIN}, {INT64_MIN} };
static std::atomic<uint64_t> g_atlasFullLogSuppressed[2] = { {0u}, {0u} };

/* true = print this refusal; *outSuppressed = refusals skipped since this atlas's last line. */
static bool atlas_full_log_take(uint32_t which, uint64_t* outSuppressed) {
    *outSuppressed = 0u;
    const uint32_t periodMs = atlas_full_log_period_ms();
    if (periodMs == 0u) return true;
    const int64_t nowMs = std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
    int64_t last = g_atlasFullLogLastMs[which].load(std::memory_order_relaxed);
    if ((last != INT64_MIN && nowMs - last < static_cast<int64_t>(periodMs)) ||
        !g_atlasFullLogLastMs[which].compare_exchange_strong(last, nowMs,
                                                             std::memory_order_relaxed)) {
        g_atlasFullLogSuppressed[which].fetch_add(1u, std::memory_order_relaxed);
        return false;
    }
    *outSuppressed = g_atlasFullLogSuppressed[which].exchange(0u, std::memory_order_relaxed);
    return true;
}

uint32_t ResourceManager::atlasSuballocate(AtlasBuffer& atlas, uint32_t size, bool fromReserve,
                                           uint32_t* outReservedSize, bool quietOnFull) {
    std::lock_guard<std::mutex> lock(atlas.mutex);

    // COMMIT-2 RESERVE PATH (UNCHANGED): fromReserve is ONLY ever true on the promote
    // retry (allocAtlasSlotForTier device branch). The reserve [reserveBase, capacity)
    // is a single disjoint top slice — the size-class slabs do NOT touch it. When the
    // reserve is disabled, reserveBase==capacity => reserveNextOffset==capacity =>
    // empty reserveFreeList => immediate UINT32_MAX (silent promote fall-through).
    if (fromReserve) {
        return atlasZoneFit(atlas.reserveFreeList, atlas.reserveNextOffset,
                            atlas.initialCapacity, atlas.alignment, size, atlas.allocCount);
    }

    // R2 two-ended bump (2026-07-03): SPILL placements bump DOWN from a zone's
    // ceiling while native allocs bump UP from its base, keeping each zone's own
    // size class contiguous at the bottom under cross-zone spill. Default ON
    // (opt-out OPENGIRL_ATLAS_TWOENDED=0 => byte-identical single-ended behavior:
    // bottom-up atlasZoneFit with ceiling=zc.ceiling everywhere). Read once.
    static const bool s_twoEndedEnabled = []() {
        const char* v = og_getenv("OPENGIRL_ATLAS_TWOENDED");
        return !(v && v[0] == '0');
    }();

    // SIZE-CLASS SLAB ROUTING (2026-06-16). startClass = first class whose
    // maxBytes >= size (HUGE.maxBytes == UINT32_MAX so every size resolves).
    uint32_t startClass = 0;
    while (startClass + 1 < ATLAS_NUM_CLASSES && atlas.classes[startClass].maxBytes < size) {
        ++startClass;
    }
    // R3 PREVENTION Step 1 (2026-07-06): bucket-round the reservation to a coarse
    // per-class 52-multiple grid so freed holes become interchangeable slots and a
    // same-bucket alloc reuses one EXACTLY (no split -> no sliver). DEVICE createBuffer
    // path ONLY -- gated on outReservedSize != nullptr; the promote-reserve + tier
    // callers pass nullptr and stay byte-identical (the host/device tier copy-size
    // hazard is out of scope this increment). OPENGIRL_ATLAS_BUCKET=0 => returns size
    // => byte-identical. startClass is from the RAW size (grid step = raw class); all
    // downstream routing/spill/HUGE-floor + the FULL-branch demand record then operate
    // on the rounded size. Boundary note: an alloc within `step` of a class ceiling can
    // round just past it and spill forward one zone (rare, harmless -- atlasFree routes
    // by offset regardless). The caller keeps the RAW size for the staging copy.
    if (outReservedSize) {
        size = atlasBucketRound(size, startClass,
                                atlas.alignment == PBR_VERTEX_STRIDE);
        *outReservedSize = size;
    }
    // R1: record the session high-water of native-HUGE demand — feeds the
    // adaptive spill floor below so spill can't starve the class that owns
    // the reservoir.
    if (startClass == ATLAS_NUM_CLASSES - 1) {
        uint32_t hw = atlas.hugeDemandHW.load(std::memory_order_relaxed);
        while (hw < size && !atlas.hugeDemandHW.compare_exchange_weak(
                   hw, size, std::memory_order_relaxed)) {}
    }
    // ROUTING + GUARDED SPILL (2026-06-16 TP-regression fix; hardened per adversarial
    // review). The size-class ROUTING is preserved (try the size-appropriate zone
    // FIRST). When NO zone is saturated — the common cold-load state — every alloc
    // lands in its own zone and the slab separation that cured the cold-load crowd
    // checkerboard holds. It is NOT, however, a "zero spill" guarantee: fall-forward
    // fires per-ZONE, so a SMALL/MED zone that saturates mid-burst (many small avatar
    // meshes arriving before the few large building meshes finish) CAN spill its
    // overflow into a larger zone even while the atlas as a whole is far from full.
    // The honest invariant is therefore: spill happens ONLY after the alloc's own zone
    // genuinely saturates, and the resulting fragmentation is STRICTLY LESS than the
    // pre-slab single region (which interleaved every alloc from frame 1) — plus the
    // HUGE building reservoir is FLOOR-PROTECTED below so a late-arriving cold-load
    // building always still finds a contiguous slot.
    //
    // The earlier HARD CLAMP (`endClass = (startClass>=2)?lastClass:startClass`) is
    // REMOVED. It rejected SMALL/MED allocs whenever their own zone was full EVEN WHEN
    // larger zones had free space — on the first dense-region TP the live telemetry
    // showed 34MB stranded in larger INDEX zones while ~20KB SMALL allocs were rejected,
    // re-requested, and thrashed forever (29313 churn lines) so the destination region
    // never loaded. The pre-slab single region had no clamp and used ANY free space.
    //
    // Under pressure we now degrade toward that single-region behaviour, in two phases
    // that keep the size-separation bias and floor-protect the building reservoir:
    //   Phase 1 FALL-FORWARD: own zone, then every LARGER zone — BUT a sub-HUGE alloc
    //           (startClass < lastClass) may consume the HUGE building reservoir only
    //           when, after this alloc, HUGE still retains >= HUGE_RESERVE_FLOOR of
    //           contiguous room (so cold-load buildings always get a slot; small meshes
    //           pack into LARGE first and only nibble HUGE's surplus tail).
    //   Phase 2 FALL-BACKWARD: as a LAST RESORT, every SMALLER zone in descending order
    //           (a big mesh consumes accumulated small holes rather than be rejected;
    //           rare, since LARGE/HUGE already reached the top in phase 1).
    // An alloc's atlasOffset never changes once assigned and atlasFree routes a block
    // back to whichever physical zone owns it by offset (atlasFree below), so an alloc
    // placed in ANY zone frees correctly — this is pure CPU, zero data movement, zero
    // device-lost surface (the draw build recomputes vertexOffset=atlasOffset/stride
    // fresh every frame).
    const uint32_t lastClass = ATLAS_NUM_CLASSES - 1;
    // HUGE building-reservoir floor: a sub-HUGE alloc may only spill into the HUGE
    // (last) zone if, after placing it, HUGE still has at least one building-sized
    // contiguous hole free. Keeps cold-load building meshes (and late-arriving big
    // index allocs) from being checkerboarded out of their reservoir by small spill.
    // HUGE allocs themselves (startClass == lastClass) bypass the floor — it is THEIR
    // reservoir, they are entitled to consume it.
    constexpr uint32_t HUGE_RESERVE_FLOOR = 4u * 1024u * 1024u; // ~4 building slots
    // Atlas carve (2026-07-01): while the carve pass is manufacturing a hole for
    // a failed big alloc, raise the sub-HUGE spill floor to that alloc's size so
    // spill cannot shave the hole below the waiter before its retry lands.
    const uint32_t carveGuard = atlas.carveGuardBytes.load(std::memory_order_relaxed);
    // R1: fold in the persistent native-HUGE demand high-water (adaptive floor).
    const uint32_t demandHW = atlas.hugeDemandHW.load(std::memory_order_relaxed);
    uint32_t hugeFloor = HUGE_RESERVE_FLOOR;
    if (carveGuard > hugeFloor) hugeFloor = carveGuard;
    if (demandHW > hugeFloor)  hugeFloor = demandHW;
    // Largest contiguous free hole currently available in a zone (bump-tail OR the
    // biggest coalesced free-list region). Used to enforce the HUGE floor.
    auto zoneLargestContig = [](const AtlasBuffer::SizeClass& zc, uint32_t align) -> uint32_t {
        uint32_t aligned = ((zc.nextOffset + align - 1u) / align) * align;
        // R2: the virgin gap runs from the bottom cursor up to the TOP cursor
        // (== ceiling when the feature is off / no spill has landed in this zone).
        uint32_t best = (zc.topOffset > aligned) ? (zc.topOffset - aligned) : 0u;
        for (const auto& [off, sz] : zc.freeList) {
            (void)off;
            if (sz > best) best = sz;
        }
        return best;
    };
    // Phase 1: own zone, then forward through all larger zones (HUGE floor-guarded).
    for (uint32_t c = startClass; c <= lastClass; ++c) {
        AtlasBuffer::SizeClass& zc = atlas.classes[c];
        // Floor guard: only when a SUB-HUGE alloc is about to spill INTO the HUGE
        // reservoir (c == lastClass && startClass < lastClass). Refuse unless HUGE
        // would still hold a building-sized hole after this alloc.
        if (c == lastClass && startClass < lastClass) {
            uint32_t contig = zoneLargestContig(zc, atlas.alignment);
            if (contig < size || (contig - size) < hugeFloor) {
                continue; // protect the building reservoir; fall through to Phase 2
            }
        }
        // R2 two-ended: the NATIVE zone (c == startClass) bumps UP, ceiling-clamped
        // to zc.topOffset so it can never climb into spill territory; every FORWARD
        // spill (c != startClass) bumps DOWN from zc.topOffset floored at nextOffset.
        // Feature off => bottom-up with ceiling=zc.ceiling everywhere (as before).
        uint32_t off;
        if (!s_twoEndedEnabled) {
            off = atlasZoneFit(zc.freeList, zc.nextOffset, zc.ceiling,
                               atlas.alignment, size, atlas.allocCount);
        } else if (c == startClass) {
            off = atlasZoneFit(zc.freeList, zc.nextOffset, zc.topOffset,
                               atlas.alignment, size, atlas.allocCount);
        } else {
            off = atlasZoneFitTop(zc.freeList, zc.topOffset, /*floor=*/zc.nextOffset,
                                  atlas.alignment, size, atlas.allocCount);
        }
        if (off != UINT32_MAX) {
            if (c != startClass)   // R0: phase-1 forward-spill landing
                atlas.spillFwd.fetch_add(1, std::memory_order_relaxed);
            // ATLAS RAILS: watch the zone this alloc actually landed in.
            atlasWatchClass(atlas, c,
                            (atlas.alignment == PBR_VERTEX_STRIDE) ? "Vertex" : "Index");
            return off;
        }
    }
    // Phase 2: last resort — backward through smaller zones (descending), so a freed
    // hole anywhere in the normal region can satisfy this alloc before we reject it.
    for (uint32_t c = startClass; c-- > 0; ) {
        AtlasBuffer::SizeClass& zc = atlas.classes[c];
        // R2: backward spill is ALWAYS foreign — bump DOWN (feature off => bottom-up).
        uint32_t off;
        if (!s_twoEndedEnabled) {
            off = atlasZoneFit(zc.freeList, zc.nextOffset, zc.ceiling,
                               atlas.alignment, size, atlas.allocCount);
        } else {
            off = atlasZoneFitTop(zc.freeList, zc.topOffset, /*floor=*/zc.nextOffset,
                                  atlas.alignment, size, atlas.allocCount);
        }
        if (off != UINT32_MAX) {
            atlas.spillBack.fetch_add(1, std::memory_order_relaxed);   // R0
            atlasWatchClass(atlas, c,   // ATLAS RAILS
                            (atlas.alignment == PBR_VERTEX_STRIDE) ? "Vertex" : "Index");
            return off;
        }
    }
    // Final fall-back: if Phase 1 skipped the HUGE reservoir purely to honor the floor
    // AND every smaller zone is also full, a sub-HUGE alloc would otherwise be REJECTED
    // (re-request thrash — the exact failure this whole fix exists to kill) while HUGE
    // still has room. The floor is a soft anti-fragmentation bias, NOT a hard rejection:
    // when nothing else fits, spend the reservoir rather than thrash. (HUGE allocs never
    // reach here — they already tried HUGE unguarded in Phase 1.)
    if (startClass < lastClass) {
        AtlasBuffer::SizeClass& hz = atlas.classes[lastClass];
        // R2: the unguarded-HUGE bypass is a sub-HUGE alloc spilling into HUGE ->
        // foreign -> bump DOWN (feature off => bottom-up, as before).
        uint32_t off;
        if (!s_twoEndedEnabled) {
            off = atlasZoneFit(hz.freeList, hz.nextOffset, hz.ceiling,
                               atlas.alignment, size, atlas.allocCount);
        } else {
            off = atlasZoneFitTop(hz.freeList, hz.topOffset, /*floor=*/hz.nextOffset,
                                  atlas.alignment, size, atlas.allocCount);
        }
        if (off != UINT32_MAX) {
            atlas.spillHugeBypass.fetch_add(1, std::memory_order_relaxed);   // R0
            atlasWatchClass(atlas, lastClass,   // ATLAS RAILS
                            (atlas.alignment == PBR_VERTEX_STRIDE) ? "Vertex" : "Index");
            return off;
        }
    }

    // Appended committed pages are a separate coalescing overflow region. The
    // original four slabs and promote reserve are never moved or retiled.
    if (atlas.growth.ceiling>atlas.growth.base) {
        auto& g=atlas.growth;
        const uint32_t off=atlasZoneFit(g.freeList,g.nextOffset,g.ceiling,
                                       atlas.alignment,size,atlas.allocCount);
        if (off!=UINT32_MAX)return off;
    }

    // Search exhausted across the WHOLE normal region — no zone, larger or smaller,
    // has a contiguous hole >= size. Two distinct regimes share this exit (2026-07-01
    // _7soak evidence): genuine exhaustion (cold-load: 0 free regions) and
    // FRAGMENTATION (steady-state churn: ~640MB free across ~4.4k sub-3MB holes while
    // 3-5MB rigged vertex allocs fail at 57-59% live occupancy). Drive the eviction
    // signal, record the unmet size for the carve pass (which manufactures a
    // contiguous hole by demoting the cheapest window of stale meshes — see
    // mesh_cache_run_atlas_compaction_impl), and log BOTH free-bytes total and the
    // largest contiguous hole so the two regimes are distinguishable in one line.
    // A relocation probe that finds no destination is NOT unmet demand: nothing is
    // waiting on it and the mesh stays exactly where it is. Counting it would
    // inflate atlasFullCt (gate 3's own metric) and re-arm the carve against
    // phantom demand — i.e. the fix would corrupt its own measurement.
    if (quietOnFull) return UINT32_MAX;
    atlas.fullCount.fetch_add(1, std::memory_order_relaxed);
    uint32_t prevDemand = atlas.failedDemandMax.load(std::memory_order_relaxed);
    while (prevDemand < size &&
           !atlas.failedDemandMax.compare_exchange_weak(prevDemand, size,
                                                        std::memory_order_relaxed)) {}
    /* [ATLAS-FULL-RL] log-only gate: fullCount + failedDemandMax above ran for this refusal;
     * a suppressed refusal skips only the zone walk below and the line it builds. */
    uint64_t fullLogSuppressed = 0u;
    if (!atlas_full_log_take(atlas.alignment == PBR_VERTEX_STRIDE ? 0u : 1u, &fullLogSuppressed))
        return UINT32_MAX;
    const char* name = (atlas.alignment == PBR_VERTEX_STRIDE) ? "Vertex" : "Index";
    size_t totalFree = 0;
    uint64_t freeBytes = 0;
    uint32_t maxContig = 0;
    uint32_t zContig[ATLAS_NUM_CLASSES];   // R0: per-zone largest hole for the log
    uint32_t zGapKB[ATLAS_NUM_CLASSES];    // R2: per-zone virgin two-ended gap (KB)
    // S1 (2026-07-25 atlas-fix step 0): per-zone FREE BYTES + per-zone REGION COUNT.
    // Until now this line printed a GLOBAL region count and a GLOBAL free total beside
    // PER-ZONE contiguity, so "76MB free in 1295 regions" could not be attributed to a
    // zone: an unusable 60KB-mean hole spray in HUGE reads identically to healthy slack
    // in SMALL. zFreeKB/zReg close that. They are also the fragmentation oracle for the
    // relocation compactor — freeKB/regions IS the mean hole size, and the compactor's
    // whole job is to drive regions DOWN at constant freeKB.
    uint32_t zFreeKB[ATLAS_NUM_CLASSES];   // per-zone free bytes (KB), holes + virgin tail
    uint32_t zReg[ATLAS_NUM_CLASSES];      // per-zone free-region count
    for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
        AtlasBuffer::SizeClass& zc = atlas.classes[c];
        totalFree += zc.freeList.size();
        uint64_t zFree = 0;
        zReg[c] = static_cast<uint32_t>(zc.freeList.size());
        for (const auto& [off, sz] : zc.freeList) {
            (void)off;
            freeBytes += sz;
            zFree += sz;
            if (sz > maxContig) maxContig = sz;
        }
        // R2: the virgin free tail is [nextOffset, topOffset) (== ceiling when off).
        if (zc.topOffset > zc.nextOffset) {
            uint32_t tail = zc.topOffset - zc.nextOffset;
            freeBytes += tail;
            zFree += tail;
            if (tail > maxContig) maxContig = tail;
        }
        zFreeKB[c] = static_cast<uint32_t>(zFree / 1024u);
        zContig[c] = zoneLargestContig(zc, atlas.alignment);
        uint32_t alignedNext = ((zc.nextOffset + atlas.alignment - 1u) / atlas.alignment) * atlas.alignment;
        zGapKB[c] = (zc.topOffset > alignedNext) ? (zc.topOffset - alignedNext) / 1024u : 0u;
    }
    // R3 (2026-07-06): demandZoneContigKB = largest contig hole in the ZONE the failed
    // alloc demanded (zContig[startClass]) -- the UN-ALIASED oracle. getAtlasUsageStats'
    // largestFreeContiguous is a MAX over zones and can report a virgin LARGE gap while
    // the demanded zone is starved; this field (+ the `free regions` count above) is the
    // ABAB primary. The bucket/best-fit win shows as `free regions` collapsing.
    fprintf(stderr, "[Atlas] %s atlas FULL (all zones exhausted): start class %u, "
            "size %u, %u allocs, %zu free regions, %lluKB free total, maxContig %uKB, "
            "base ceiling %u MB | zContigKB=%u/%u/%u/%u floor=%uKB "
            "spill f/b/x=%u/%u/%u zGapKB=%u/%u/%u/%u topRet=%u demandZoneContigKB=%u "
            "zFreeKB=%u/%u/%u/%u zReg=%u/%u/%u/%u suppressed=%llu\n",
            name, startClass, size, atlas.allocCount, totalFree,
            static_cast<unsigned long long>(freeBytes / 1024u),
            maxContig / 1024u,
            atlas.reserveBase / (1024*1024),
            zContig[0] / 1024u, zContig[1] / 1024u, zContig[2] / 1024u,
            zContig[3] / 1024u, hugeFloor / 1024u,
            atlas.spillFwd.load(std::memory_order_relaxed),
            atlas.spillBack.load(std::memory_order_relaxed),
            atlas.spillHugeBypass.load(std::memory_order_relaxed),
            zGapKB[0], zGapKB[1], zGapKB[2], zGapKB[3],
            atlas.topRetreatCount.load(std::memory_order_relaxed),
            zContig[startClass] / 1024u,
            zFreeKB[0], zFreeKB[1], zFreeKB[2], zFreeKB[3],
            zReg[0], zReg[1], zReg[2], zReg[3],
            static_cast<unsigned long long>(fullLogSuppressed));
    return UINT32_MAX;
}

void ResourceManager::atlasFree(AtlasBuffer& atlas, uint32_t offset, uint32_t size) {
    std::lock_guard<std::mutex> lock(atlas.mutex);
    if (atlas.allocCount > 0) atlas.allocCount--;
    if (size == 0) return;

    // Bad-free guard (mirror of hostAtlasFree's): offset==UINT32_MAX is the FULL
    // sentinel leaking back in; out-of-range offset/size is a foreign region (mis-
    // dispatched destroyBuffer / torn InternalBuffer field swap). Either poisons a
    // zone or reserve free-list and later suballocations hand out offsets past the
    // atlas — on this DEVICE atlas that surfaces as corrupt copies/GPU faults.
    // Reject + log; the values name the culprit caller during a repro soak.
    if (offset == UINT32_MAX ||
        static_cast<uint64_t>(offset) + size > atlas.capacity) {
        std::fprintf(stderr,
            "[ATLAS-BADFREE] off=%u size=%u cap=%u allocCount=%u — REJECTED\n",
            offset, size, atlas.capacity, atlas.allocCount);
        std::fflush(stderr);
        return;
    }

    // COMMIT-2: the reserve check stays FIRST and unchanged — a promote-reserve free
    // (offset >= reserveBase) MUST route to reserveFreeList, never to a slab zone, or
    // reserved bytes leak to cold-load. The reserve is the disjoint top slice
    // [reserveBase, capacity); allocations never straddle reserveBase.
    //
    // SIZE-CLASS SLABS (2026-06-16): a NORMAL-region free (offset < reserveBase) goes
    // back into the OWNING zone's freeList. The zones tile [0, reserveBase)
    // contiguously + disjointly and no allocation straddles a zone boundary, so the
    // block lies WHOLLY in exactly one zone — coalescing (below) stays within that
    // zone's free-list. Find the zone whose [base, ceiling) contains offset.
    std::map<uint32_t, uint32_t>* freeListPtr = nullptr;
    if (offset >= atlas.growth.base && offset < atlas.growth.ceiling) {
        freeListPtr = &atlas.growth.freeList;
    } else if (offset >= atlas.reserveBase) {
        freeListPtr = &atlas.reserveFreeList;
    } else {
        for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
            AtlasBuffer::SizeClass& zc = atlas.classes[c];
            if (offset >= zc.base && offset < zc.ceiling) {
                freeListPtr = &zc.freeList;
                break;
            }
        }
        // Defensive: a non-empty zone set always covers [0, reserveBase), so this
        // never fires under the invariant. If it somehow did (zero-width zones),
        // fall back to the last zone's free-list rather than drop the block.
        if (!freeListPtr) freeListPtr = &atlas.classes[ATLAS_NUM_CLASSES - 1].freeList;
    }
    std::map<uint32_t, uint32_t>& freeList = *freeListPtr;

    // Phase A: insert (offset, size) into free-list with O(log n) coalescing.
    // upper_bound returns first region with key strictly greater than offset.
    auto it = freeList.upper_bound(offset);

    // Try coalesce with predecessor: prev->first + prev->second == offset
    if (it != freeList.begin()) {
        auto prev = std::prev(it);
        if (prev->first + prev->second == offset) {
            offset = prev->first;
            size += prev->second;
            freeList.erase(prev);
            it = freeList.upper_bound(offset);
        }
    }

    // Try coalesce with successor: offset + size == it->first
    if (it != freeList.end() && offset + size == it->first) {
        size += it->second;
        freeList.erase(it);
    }

    // Bump-retreat coalescing (2026-07-01 atlas-carve arc): when the (fully
    // coalesced) freed region ends exactly at the owning region's bump
    // pointer, RETREAT the bump instead of inserting — the zone's natural
    // tail hole grows back under eviction instead of staying permanently
    // fenced at its high-water mark (pre-fix, _7soak steady state: 26KB bump
    // tails with ~640MB of freed shards fenced below them; the tail could
    // only ever shrink). Safe because everything >= nextOffset is virgin by
    // construction, the prev/succ coalescing above already absorbed every
    // adjacent free region (so one end==bump check suffices), and no free
    // region can exist above the bump. The retreat also lets a carve window
    // that reaches the tail merge into ONE allocatable hole.
    // OPENGIRL_ATLAS_BUMPRETREAT=0 opts out (isolation lever — the retreat
    // makes just-freed tail offsets immediately re-allocatable via the bump
    // path, which accelerates offset reuse under churn).
    static int s_retreatEnabled = -1;
    if (s_retreatEnabled < 0) {
        const char* e = og_getenv("OPENGIRL_ATLAS_BUMPRETREAT");
        s_retreatEnabled = (e && e[0] == '0' && e[1] == '\0') ? 0 : 1;
    }
    uint32_t* bumpPtr = nullptr;
    uint32_t* topPtr = nullptr;   // R2 two-ended: the owning zone's top cursor
    if (s_retreatEnabled == 0) {
        // BUMPRETREAT=0 opts out of BOTH retreats (same feature class): everything
        // goes to freeList, exactly as before the two-ended change.
        freeList[offset] = size;
        return;
    }
    if (offset >= atlas.growth.base && offset < atlas.growth.ceiling) {
        bumpPtr = &atlas.growth.nextOffset;
    } else if (offset >= atlas.reserveBase) {
        bumpPtr = &atlas.reserveNextOffset;   // reserve is single-ended (topPtr stays null)
    } else {
        for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
            AtlasBuffer::SizeClass& zc = atlas.classes[c];
            if (offset >= zc.base && offset < zc.ceiling) {
                bumpPtr = &zc.nextOffset;
                topPtr  = &zc.topOffset;
                break;
            }
        }
    }
    // The prev/succ coalesce above already ran, so a successor-coalesce has absorbed
    // any adjacent HIGHER hole — the top-retreat below therefore exposes the merged
    // region in one step. Bottom retreat (block ends at nextOffset) is tried first;
    // top retreat fires when a freed SPILL block sits exactly at topOffset, growing
    // the virgin gap back upward. When two-ended is off, topOffset==ceiling and a
    // live block never starts at ceiling, so the top branch is inert.
    if (bumpPtr && offset + size == *bumpPtr) {
        *bumpPtr = offset;
    } else if (topPtr && offset == *topPtr) {
        *topPtr = offset + size;
        atlas.topRetreatCount.fetch_add(1, std::memory_order_relaxed);
    } else {
        freeList[offset] = size;
    }
}

// Session-30 V1: atlas usage snapshot for Haskell preemptive eviction trigger.
// Returns live-byte usage (nextOffset minus coalesced free-list bytes) and
// largest contiguous free region per atlas. Two mutex acquisitions (V + I);
// independent atlases, no cross-atlas atomicity needed.
ResourceManager::AtlasUsageStats ResourceManager::getAtlasUsageStats() {
    AtlasUsageStats stats = {};
    // CAPACITY IS THE ALLOCATABLE REGION, NOT THE COMPILE-TIME SIZE (2026-07-31).
    // These two read VERTEX_ATLAS_SIZE / INDEX_ATLAS_SIZE. That is wrong twice, and
    // the second one is the damaging one:
    //   1. The promote reserve [reserveBase, capacity) (default 8MB, createAtlas
    //      :1313-1324) is NOT part of the size-class zones, so a normal alloc can
    //      never reach it. Reporting it as capacity overstates the usable region on
    //      every run.
    //   2. OPENGIRL_ATLAS_TESTCAP_MB (:1361-1379) bounds the zone tiling at
    //      `normalEnd` while leaving atlas.capacity AND the constant at the full
    //      1536MB. Under the forcing lane the allocator saturates at N MB while
    //      this reported 1536 — so swapping the constant for atlas.capacity would
    //      have looked like a fix and changed nothing (they are numerically equal).
    // The consumer that makes this matter is the Haskell eviction trigger
    // (MeshEviction.hs: usedRatio = used / capacity): an inflated denominator holds
    // usedRatio below the threshold, so PREEMPTIVE EVICTION NEVER ARMS while the
    // atlas is genuinely exhausted. An atlas telemetry field that lies in the safe
    // direction is worse than one that is absent.
    // The zones tile [0, normalEnd) contiguously and disjointly, so the sum of the
    // zone extents IS the allocatable capacity under every combination of reserve,
    // TESTCAP and two-ended spill.
    auto allocatableCapacity = [](AtlasBuffer& a) -> uint32_t {
        std::lock_guard<std::mutex> lock(a.mutex);
        uint64_t cap = 0;
        for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c)
            cap += (a.classes[c].ceiling - a.classes[c].base);
        cap += a.growth.ceiling-a.growth.base;
        return static_cast<uint32_t>(cap);
    };
    stats.vertexCapacity = allocatableCapacity(_vertexAtlas);
    stats.indexCapacity  = allocatableCapacity(_indexAtlas);

    // SIZE-CLASS SLABS (2026-06-16): used-bytes + largest-contiguous now aggregate
    // across the 4 zones tiling [0, reserveBase). usedBytes = sum over zones of
    // (committed = nextOffset-base) minus that zone's reclaimed free bytes.
    // largestFreeContiguous = MAX over all zones of (zone bump-tail ceiling-nextOffset)
    // and every zone freeList region — this feeds the eviction trigger (a building
    // mesh needs the LARGEST single contiguous hole, which is now per-zone, so a full
    // SMALL zone can't mask the empty HUGE building reservoir or vice-versa).
    // 2026-06-16 (adversarial-review fix #3): also detect SMALL/MED-zone saturation,
    // which the per-zone MAX (largestFree) structurally hides behind the empty HUGE
    // reservoir. smallZoneStarved = 1 when the LARGEST contiguous hole in EITHER the
    // SMALL or MED zone has dropped below a small-mesh slot (SMALL_MESH_SLOT) — i.e.
    // the size-appropriate zone for avatar/index allocs can no longer place a typical
    // mesh without spilling. Feeds the Haskell eviction trigger so a WARM/post-TP
    // atlas reclaims small-zone space rather than relying on cross-zone spill.
    constexpr uint32_t SMALL_MESH_SLOT = 64u * 1024u; // == SMALL zone maxBytes
    auto zoneLargestHole = [](AtlasBuffer::SizeClass& zc, uint32_t align) -> uint32_t {
        uint32_t aligned = ((zc.nextOffset + align - 1u) / align) * align;
        // R2: virgin gap runs to the top cursor (== ceiling when off / no spill).
        uint32_t best = (zc.topOffset > aligned) ? (zc.topOffset - aligned) : 0u;
        for (auto& [offset, size] : zc.freeList) {
            (void)offset;
            if (size > best) best = size;
        }
        return best;
    };
    auto aggregateZones = [&zoneLargestHole](AtlasBuffer& atlas,
                             uint32_t& outUsed, uint32_t& outMaxRegion,
                             uint32_t& outSmallStarved) {
        uint64_t committed = 0;
        uint64_t freeBytes = 0;
        uint32_t maxRegion = 0;
        for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
            AtlasBuffer::SizeClass& zc = atlas.classes[c];
            committed += (zc.nextOffset >= zc.base) ? (zc.nextOffset - zc.base) : 0u;
            // R2 two-ended: the top-down spill region [topOffset, ceiling) is also
            // committed (spill allocs bump DOWN from the ceiling). Zero when off.
            committed += (zc.ceiling > zc.topOffset) ? (zc.ceiling - zc.topOffset) : 0u;
            // The free tail is now the virgin gap [nextOffset, topOffset) (was ceiling).
            uint32_t tail = (zc.topOffset > zc.nextOffset) ? (zc.topOffset - zc.nextOffset) : 0u;
            if (tail > maxRegion) maxRegion = tail;
            for (auto& [offset, size] : zc.freeList) {
                (void)offset;
                freeBytes += size;
                if (size > maxRegion) maxRegion = size;
            }
        }
        const auto& g=atlas.growth;
        committed += g.nextOffset-g.base;
        maxRegion=std::max(maxRegion,g.ceiling-g.nextOffset);
        for (const auto& p:g.freeList) {
            freeBytes+=p.second;maxRegion=std::max(maxRegion,p.second);
        }
        uint64_t used = committed >= freeBytes ? (committed - freeBytes) : 0u;
        outUsed = used > UINT32_MAX ? UINT32_MAX : static_cast<uint32_t>(used);
        outMaxRegion = maxRegion;
        // SMALL (class 0) and MED (class 1) are the size-appropriate zones for the
        // numerous avatar/index allocs that saturate first under crowd pressure.
        uint32_t smallHole = zoneLargestHole(atlas.classes[0], atlas.alignment);
        uint32_t medHole   = (ATLAS_NUM_CLASSES > 1)
            ? zoneLargestHole(atlas.classes[1], atlas.alignment) : UINT32_MAX;
        const uint32_t growthHole=zoneLargestHole(atlas.growth,atlas.alignment);
        outSmallStarved = growthHole<SMALL_MESH_SLOT && (smallHole < SMALL_MESH_SLOT || medHole < SMALL_MESH_SLOT)
            ? 1u : 0u;
    };

    {
        std::lock_guard<std::mutex> lock(_vertexAtlas.mutex);
        aggregateZones(_vertexAtlas, stats.vertexUsedBytes,
                       stats.vertexLargestFreeContiguous, stats.vertexSmallZoneStarved);
    }

    {
        std::lock_guard<std::mutex> lock(_indexAtlas.mutex);
        aggregateZones(_indexAtlas, stats.indexUsedBytes,
                       stats.indexLargestFreeContiguous, stats.indexSmallZoneStarved);
    }

    // R3 telemetry (2026-07-06): periodic free-REGION-count + per-zone contig gauge so
    // the bucket/best-fit ABAB can watch the region count collapse EACH WINDOW even
    // when the atlas is not FULL (the [Atlas] FULL line only fires on a failed suballoc;
    // if bucketing works the ON arm may rarely go FULL). Throttled ~1/256 calls (a few
    // Hz) and prints AFTER releasing the atlas mutex (fprintf is never held under lock).
    // printf-only -- no FFI-struct change (leg greps stdout). Grep tag: [AtlasGauge].
    {
        static std::atomic<uint32_t> s_gaugeTick{0};
        if ((s_gaugeTick.fetch_add(1, std::memory_order_relaxed) & 0xFFu) == 0u) {
            uint32_t vReg = 0u, iReg = 0u;
            uint32_t vC[ATLAS_NUM_CLASSES] = {0u}, iC[ATLAS_NUM_CLASSES] = {0u};
            // S1 (2026-07-25 atlas-fix step 0): per-zone free KB + per-zone region count.
            // The pre-existing line gave a GLOBAL region count next to PER-ZONE contiguity,
            // which cannot answer "which zone is the hole spray in". zFreeKB[c]/zReg[c] is
            // the mean-hole-size series per zone; sampled ~1/256 calls it is also the
            // time-series probe for the ~10-min 60<->104ms wave (fences forming/releasing
            // show up as zReg climbing at flat zFreeKB, then collapsing).
            uint32_t vF[ATLAS_NUM_CLASSES] = {0u}, iF[ATLAS_NUM_CLASSES] = {0u};
            uint32_t vR[ATLAS_NUM_CLASSES] = {0u}, iR[ATLAS_NUM_CLASSES] = {0u};
            auto walk = [](AtlasBuffer& a, uint32_t& reg, uint32_t* zc,
                           uint32_t* zFreeKB, uint32_t* zReg) {
                std::lock_guard<std::mutex> lk(a.mutex);
                for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
                    AtlasBuffer::SizeClass& z = a.classes[c];
                    reg += static_cast<uint32_t>(z.freeList.size());
                    zReg[c] = static_cast<uint32_t>(z.freeList.size());
                    uint32_t al = ((z.nextOffset + a.alignment - 1u) / a.alignment) * a.alignment;
                    uint32_t best = (z.topOffset > al) ? (z.topOffset - al) : 0u;
                    uint64_t zFree = best;   // virgin two-ended gap counts as free
                    for (const auto& kv : z.freeList) {
                        zFree += kv.second;
                        if (kv.second > best) best = kv.second;
                    }
                    zc[c] = best;
                    zFreeKB[c] = static_cast<uint32_t>(zFree / 1024u);
                }
            };
            walk(_vertexAtlas, vReg, vC, vF, vR);
            walk(_indexAtlas, iReg, iC, iF, iR);
            fprintf(stdout, "[AtlasGauge] V regions=%u zContigKB=%u/%u/%u/%u "
                            "zFreeKB=%u/%u/%u/%u zReg=%u/%u/%u/%u | "
                            "I regions=%u zContigKB=%u/%u/%u/%u "
                            "zFreeKB=%u/%u/%u/%u zReg=%u/%u/%u/%u\n",
                    vReg, vC[0] / 1024u, vC[1] / 1024u, vC[2] / 1024u, vC[3] / 1024u,
                    vF[0], vF[1], vF[2], vF[3], vR[0], vR[1], vR[2], vR[3],
                    iReg, iC[0] / 1024u, iC[1] / 1024u, iC[2] / 1024u, iC[3] / 1024u,
                    iF[0], iF[1], iF[2], iF[3], iR[0], iR[1], iR[2], iR[3]);
            fflush(stdout);
        }
    }

    return stats;
}

// Atlas carve (2026-07-01, demand-driven compaction redesign) -----------------
// Consume-and-clear the largest failed NORMAL-region suballoc size. Called once
// per frame by the carve pass (render thread); writers are the FULL branch of
// atlasSuballocate (any thread, under atlas.mutex).
uint32_t ResourceManager::atlasConsumeFailedDemand(uint32_t which) {
    AtlasBuffer& atlas = (which == 0u) ? _vertexAtlas : _indexAtlas;
    return atlas.failedDemandMax.exchange(0u, std::memory_order_relaxed);
}

void ResourceManager::atlasSetCarveGuard(uint32_t which, uint32_t bytes) {
    AtlasBuffer& atlas = (which == 0u) ? _vertexAtlas : _indexAtlas;
    atlas.carveGuardBytes.store(bytes, std::memory_order_relaxed);
}

// Snapshot every free region of the NORMAL region (per-zone freeList entries +
// each zone's bump tail) + the zone bounds. Under atlas.mutex, so the snapshot
// is internally consistent; it can race allocations that land after it — the
// carve pass tolerates that (a stale window self-heals on the next demand).
uint32_t ResourceManager::atlasSnapshotFreeRegions(uint32_t which, uint32_t* outOffsets,
        uint32_t* outSizes, uint32_t cap, uint32_t* outZoneBases,
        uint32_t* outZoneCeilings) {
    AtlasBuffer& atlas = (which == 0u) ? _vertexAtlas : _indexAtlas;
    std::lock_guard<std::mutex> lock(atlas.mutex);
    uint32_t n = 0;
    for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
        AtlasBuffer::SizeClass& zc = atlas.classes[c];
        if (outZoneBases)    outZoneBases[c]    = zc.base;
        if (outZoneCeilings) outZoneCeilings[c] = zc.ceiling;
        for (const auto& [off, sz] : zc.freeList) {
            if (n < cap) { outOffsets[n] = off; outSizes[n] = sz; }
            ++n;
        }
        // R2 two-ended: emit ONLY the virgin gap [nextOffset, topOffset) as the free
        // tail — the top-down spill region [topOffset, ceiling) is occupied, so
        // emitting up to ceiling would let the carve pass self-satisfy on live spill
        // space and starve (design risk R2-2). topOffset==ceiling when off.
        if (zc.topOffset > zc.nextOffset) {
            if (n < cap) {
                outOffsets[n] = zc.nextOffset;
                outSizes[n]   = zc.topOffset - zc.nextOffset;
            }
            ++n;
        }
    }
    return n;
}

// LEADING-TRIGGER GAUGE (2026-07-31 unleash arc). The carve arms only on
// failedDemandMax, i.e. only AFTER an allocation has already failed. That is a
// trailing trigger and the eyes7 dense-club log shows exactly what it costs:
// the carve sat at 100% `nodemand` for the ~2300 pass-calls BEFORE the phase
// transition (fragmenting unopposed through the quiet frames) and for the last
// ~3000 pass-calls AFTER it (atlas wrecked at atlasFullCt=16,259, nothing new
// failing at a size that CASes, so the repair never re-engages).
//
// This returns the largest allocatable contiguous run so the pass can arm on the
// GAUGE crossing down through a threshold instead of on a failure. Same
// accounting as the [Atlas] FULL line's maxContig and as atlasSnapshotFreeRegions
// (free-list regions + the virgin [nextOffset, topOffset) tail only — never the
// occupied top-down spill region, or the trigger would self-satisfy on live
// space, design risk R2-2). O(free regions) under atlas.mutex with no copy; the
// FULL line already pays this walk per failure event, and the caller throttles.
uint32_t ResourceManager::atlasGauge(uint32_t which, uint64_t* outFullCt,
                                     uint64_t* outFreeTotal, uint32_t* outRegions) {
    AtlasBuffer& atlas = (which == 0u) ? _vertexAtlas : _indexAtlas;
    if (outFullCt) *outFullCt = atlas.fullCount.load(std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(atlas.mutex);
    uint32_t maxContig = 0u, regions = 0u;
    uint64_t freeTotal = 0u;
    for (uint32_t c = 0; c < ATLAS_NUM_CLASSES; ++c) {
        AtlasBuffer::SizeClass& zc = atlas.classes[c];
        for (const auto& [off, sz] : zc.freeList) {
            (void)off;
            if (sz > maxContig) maxContig = sz;
            freeTotal += sz;
            ++regions;
        }
        if (zc.topOffset > zc.nextOffset) {
            const uint32_t tail = zc.topOffset - zc.nextOffset;
            if (tail > maxContig) maxContig = tail;
            freeTotal += tail;
            ++regions;
        }
    }
    const auto& growth=atlas.growth;
    for (const auto& p:growth.freeList) {
        maxContig=std::max(maxContig,p.second);freeTotal+=p.second;++regions;
    }
    if (growth.ceiling>growth.nextOffset) {
        const uint32_t tail=growth.ceiling-growth.nextOffset;
        maxContig=std::max(maxContig,tail);freeTotal+=tail;++regions;
    }
    if (outFreeTotal) *outFreeTotal = freeTotal;
    if (outRegions)   *outRegions   = regions;
    return maxContig;
}

// Atlas compaction (TP-chain residency arc, 2026-06-11): device-atlas suballoc
// classification for the mesh_cache compaction candidate walk. Same
// VkBuffer-pointer identification as destroyBuffer's atlas-suballoc branch.
// No atlas mutex needed: atlas.buffer is set once at initAtlasBuffers and the
// InternalBuffer fields read here are immutable for the handle's lifetime.
bool ResourceManager::getDeviceAtlasSuballocInfo(BufferHandle handle, uint32_t& outWhich,
                                                 uint32_t& outOffset, uint32_t& outSize) {
    if (handle == _vertexAtlasHandle || handle == _indexAtlasHandle) return false;
    auto* buf = _bufferPool.get(handle);
    if (!buf || !buf->isAtlasSuballoc) return false;
    if (buf->buffer == _vertexAtlas.buffer)     outWhich = 0u;
    else if (buf->buffer == _indexAtlas.buffer) outWhich = 1u;
    else return false;  // host-atlas (Warm-tier) suballoc — not a device slot
    outOffset = buf->atlasOffset;
    // R3 (2026-07-06): report the reserved SLOT size (== size unless bucket-rounded).
    // The carve pass abutment test (mesh_cache.cpp: p.off + p.size == next.off) needs
    // the physical footprint or adjacent bucketed slots read as non-contiguous (a pad
    // gap) and no multi-mesh carve window is ever found. The freed hole on demote is
    // also slotSize (destroyBuffer frees slotSize), so coverage matches the free.
    outSize   = buf->slotSize;
    return true;
}

void ResourceManager::processPendingAtlasCopies() {
    std::vector<PendingStagingCopy> copies;
    {
        std::lock_guard<std::mutex> lock(_pendingAtlasMutex);
        copies.swap(_pendingAtlasCopies);
    }
    // ⚠ processPendingRelocations() RE-ACQUIRES _pendingAtlasMutex (to build the
    // pending-upload exclusion set), so it must NEVER be called inside the scope
    // above. It was, for one commit, and the render thread self-deadlocked on the
    // first frame that had relocations queued with an empty copy queue — the
    // process stayed alive and the UDP thread kept logging, so it read as a
    // healthy run right up until you noticed no [Atlas*] line had printed since.
    // Two prior soaks and ~15k atlas-FULL events never tripped it because
    // relocation had no eligible candidates until the step-2 exemptions landed.
    //
    // [ATLAS-COPY-FENCE lane M 2026-10-11] copies the last body flushed late (fence ON) are the
    // traffic the =0 arm's swap would hold here, so they keep the =0 relocation cadence. Consumed
    // every frame, so the count never goes stale; always 0 with the fence off.
    const uint32_t lateN = atlasCopyFenceEnabled()
        ? _atlasLateDrained.exchange(0u, std::memory_order_relaxed) : 0u;
    if (copies.empty() && lateN > 0) {
        _relocNoFlushFrames = 0;   // as the non-empty arm below
        processPendingRelocations();
        return;
    }
    if (copies.empty()) {
        // ⚠ 2026-08-01 SCHEDULING FIX — DO NOT MINT A FLUSH FOR RELOCATION ALONE.
        //
        // This used to call processPendingRelocations() unconditionally, and that
        // drain ends in endSingleTimeCommands => vkQueueSubmit + vkQueueWaitIdle.
        // processPendingAtlasCopies runs EVERY frame from prepareFrame, so a
        // non-empty relocation queue with no staging traffic manufactured a
        // full queue-idle stall on the render thread every single frame until it
        // drained — a flush that would not otherwise have happened.
        //
        // The 2026-07-25 design (project_atlas_contiguity_arc, "the sync seam —
        // designed OUT, not managed") is explicit that relocation is supposed to
        // PIGGYBACK the wait staging copies already pay. Riding a flush that
        // exists is free; minting one is not. So relocations now WAIT for the
        // next natural flush.
        //
        // With a starvation escape, because "wait for staging traffic" is not a
        // liveness guarantee: a scene that goes quiet with a queue outstanding
        // would hold those blocks forever, and the carve's avoid-windows with
        // them. After sStandaloneAfter consecutive no-staging frames we pay one
        // standalone flush anyway. Default 8 frames = ~130ms at 60fps, and the
        // regime this feature targets (a churning atlas) essentially never
        // reaches it.
        //
        // LOCK DISCIPLINE (c9cc3a79, preserved): the emptiness probe takes
        // _pendingRelocMutex and RELEASES it before processPendingRelocations()
        // re-acquires it — and it must never be taken while _pendingAtlasMutex is
        // held. The scope above has already closed, so both invariants hold.
        bool relocQueued = false;
        {
            std::lock_guard<std::mutex> lock(_pendingRelocMutex);
            relocQueued = !_pendingRelocations.empty();
        }
        if (relocQueued) {
            if (++_relocNoFlushFrames >= atlasRelocStandaloneAfter()) {
                _relocNoFlushFrames = 0;
                _relocStandaloneFlushes++;
                processPendingRelocations();
            } else {
                _relocDeferredFlush++;
            }
        } else {
            _relocNoFlushFrames = 0;
        }
        return;
    }
    _relocNoFlushFrames = 0;   // a natural flush is happening below

    // [ATLAS-ASYNC-STAGING W2 2026-09-07] map intervention #2: ride the staging->atlas
    // drain on the per-frame command buffer instead of the per-chunk vkQueueWaitIdle.
    //
    // Move the swapped copies onto the render-thread-only staged list; the frame's
    // recordPendingAtlasStagingCopies (endFrame) folds them onto this frame's command
    // buffer (owner-validated there, exactly as the sync loop validates before each
    // vkCmdCopyBuffer), the frame's EXISTING submit/fence executes them, and the
    // staging buffers are released FIF frames later once the recording slot's fence
    // retires (releaseRetiredAtlasStaging) — the same completion guarantee the sync
    // path got from vkQueueWaitIdle, deferred not removed.
    //
    // CORRECTNESS: processPendingRelocations below rebuilds its exclusion from
    // _pendingAtlasCopies (now empty) — so it MUST also see these in-flight copies or
    // it could relocate a slot whose async copy has not executed (mesh_cache.cpp:3325
    // relies on this identity to exempt the min-slot-age check). Its exclusion set is
    // extended to read _pendingAtlasStagingCopies + _inflightAtlasStagingCopies.
    // On device-lost, fall through to the sync path (its loop breaks immediately and
    // destroys the tail correctly; the async lists are freed at cleanup()).
    if (atlasAsyncStagingEnabled() &&
        !_ctx->deviceLostSeen.load(std::memory_order_acquire)) {
        _pendingAtlasStagingCopies.insert(_pendingAtlasStagingCopies.end(),
                                          copies.begin(), copies.end());
        // Relocations still ride the natural flush cadence; the copies just staged are
        // excluded from this drain's relocation via the extended exclusion set.
        processPendingRelocations();
        return;
    }

    // TP device-lost arc (audit bench #2): this was the most frequent
    // single-time submitter on the cold-load path and drained UNBOUNDED —
    // every queued mesh staging→atlas copy in ONE submission (a mass region
    // arrival can queue hundreds of MB). Chunk by bytes so no single GPU
    // packet can grow with scene size; each endSingleTimeCommands waits the
    // queue idle exactly as before, so per-slice semantics are unchanged.
    // OPENGIRL_ATLAS_COPY_CHUNK_MB (default 64; 0 = legacy single submit).
    static const VkDeviceSize sChunkBytes = []() -> VkDeviceSize {
        const char* e = og_getenv("OPENGIRL_ATLAS_COPY_CHUNK_MB");
        long mb = e ? atol(e) : 64;
        return mb <= 0 ? 0 : static_cast<VkDeviceSize>(mb) * 1024ull * 1024ull;
    }();

    // [ATLAS-STAGE-LEDGER W1 2026-09-06] map intervention #2 W1: price this synchronous
    // staging drain by splitting it into record / submit / vkQueueWaitIdle / release (plus
    // the piggybacked reloc call), to isolate the REMOVABLE wait fraction before converting
    // the drain onto the existing async ride-along (recordPendingTierCopies). Default OFF;
    // measurement-only, additive — touches no drain/lock/reloc behavior.
    static const bool sStageLedger = []{ const char* e = og_getenv("OPENGIRL_ATLAS_STAGE_LEDGER"); return e && std::atoi(e) > 0; }();
    LARGE_INTEGER _slFreq; if (sStageLedger) QueryPerformanceFrequency(&_slFreq);
    const double _slToMs = sStageLedger ? 1000.0 / (double)_slFreq.QuadPart : 0.0;
    double _drRecordMs = 0.0, _drSubmitMs = 0.0, _drWaitMs = 0.0, _drReleaseMs = 0.0, _drRelocMs = 0.0;
    uint64_t _drBytes = 0; uint32_t _drCopies = 0, _drChunks = 0;

    size_t i = 0;
    const size_t n = copies.size();
    while (i < n) {
        // On a lost device, stop submitting — just release the host staging
        // memory below (endSingleTimeCommands flagged deviceLostSeen; the
        // engine's bounded recovery policy decides what happens next).
        if (_ctx->deviceLostSeen.load(std::memory_order_acquire)) break;
        size_t end = i;
        VkDeviceSize sliceBytes = 0;
        // Always take at least one copy per slice (a single copy larger than
        // the budget still goes alone — it can't be split).
        do {
            sliceBytes += copies[end].size;
            end++;
        } while (end < n && (sChunkBytes == 0 || sliceBytes + copies[end].size <= sChunkBytes));

        LARGE_INTEGER _slRecA; if (sStageLedger) QueryPerformanceCounter(&_slRecA);
        VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
        for (size_t k = i; k < end; k++) {
            // A paired mesh allocation can fail after this VB/IB queued its copy.
            // Its handle is then freed and the atlas slot may be recycled before
            // this drain. Never let stale deferred work overwrite the new owner.
            const InternalBuffer* owner = _bufferPool.get(copies[k].owner);
            if (!owner || !owner->isAtlasSuballoc ||
                owner->buffer != copies[k].dstBuffer ||
                owner->atlasOffset != copies[k].dstOffset ||
                owner->size != copies[k].size) {
                continue;
            }
            VkBufferCopy region = {};
            region.dstOffset = copies[k].dstOffset;
            region.size = copies[k].size;
            JR_vkCmdCopyBuffer(cmd, copies[k].staging, copies[k].dstBuffer, 1, &region);
            if (sStageLedger) { _drBytes += copies[k].size; _drCopies++; }
        }
        VkMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,
            0, 1, &barrier, 0, nullptr, 0, nullptr);
        JR_HOOK(jr::transformBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,barrier));
        if (sStageLedger) { LARGE_INTEGER _slRecB; QueryPerformanceCounter(&_slRecB);
            _drRecordMs += (double)(_slRecB.QuadPart - _slRecA.QuadPart) * _slToMs; }
        double _slSub = 0.0, _slWait = 0.0;
        _ctx->endSingleTimeCommands(cmd, sStageLedger ? &_slSub : nullptr, sStageLedger ? &_slWait : nullptr);
        if (sStageLedger) { _drSubmitMs += _slSub; _drWaitMs += _slWait; _drChunks++; }
        i = end;
    }

    // R47 Fix B: every copy above was flushed through endSingleTimeCommands, which
    // vkQueueWaitIdle'd (vk_context.cpp:328) -- so each staging buffer's upload is
    // COMPLETE here. This is the exact point the old code destroyed them; instead
    // return them to the fenced-by-wait-idle free-list (or destroy if over cap /
    // oversize / pool disabled). Recycle-safety == the old destroy's safety.
    // ⚠ On device-lost the loop above BROKE early, so the un-flushed tail was NOT
    // wait-idle'd; do NOT pool then -- destroy exactly as the old code did (and the
    // pool is torn down by cleanup() during recovery anyway).
    LARGE_INTEGER _slRelA; if (sStageLedger) QueryPerformanceCounter(&_slRelA);
    const bool _devLost = _ctx->deviceLostSeen.load(std::memory_order_acquire);
    for (const auto& c : copies) {
        if (_devLost) {
            JR_vkDestroyBuffer(_ctx->device, c.staging, nullptr);
            vkFreeMemory(_ctx->device, c.stagingMem, nullptr);
        } else {
            meshStagingRelease(c.staging, c.stagingMem, c.stagingCap);
        }
    }
    if (sStageLedger) { LARGE_INTEGER _slRelB; QueryPerformanceCounter(&_slRelB);
        _drReleaseMs = (double)(_slRelB.QuadPart - _slRelA.QuadPart) * _slToMs; }
    // [MESHPOOL] witness: pool hit-rate + retention, throttled to ~1/300 flushes.
    if ((++_meshStagingFlushLogN % 300u) == 0u) {
        uint64_t hits, misses, ret, destr; size_t freeBufs; VkDeviceSize freeBytes;
        {   // snapshot under the LEAF lock (stats may be written from a worker); print outside
            std::lock_guard<std::mutex> lk(_meshStagingPoolMutex);
            hits = _meshStagingHits; misses = _meshStagingMisses;
            ret = _meshStagingReturned; destr = _meshStagingDestroyed;
            freeBufs = _meshStagingFree.size(); freeBytes = _meshStagingPoolBytes;
        }
        const uint64_t acq = hits + misses;
        fprintf(stdout,
            "[MESHPOOL] acquires=%llu hits=%llu (%.1f%%) misses=%llu returned=%llu "
            "destroyed=%llu freeBufs=%zu freeMB=%.1f\n",
            (unsigned long long)acq, (unsigned long long)hits,
            acq ? 100.0 * (double)hits / (double)acq : 0.0,
            (unsigned long long)misses, (unsigned long long)ret,
            (unsigned long long)destr, freeBufs,
            (double)freeBytes / (1024.0 * 1024.0));
        std::fflush(stdout);
    }

    // Relocations run AFTER the staging loop, never before: every copy in this
    // batch has already executed (each slice's endSingleTimeCommands waited), so
    // a block that was mid-upload when we swapped the queue now holds real bytes
    // and is safe to move. Running first would let us copy an unwritten slot.
    LARGE_INTEGER _slRlcA; if (sStageLedger) QueryPerformanceCounter(&_slRlcA);
    processPendingRelocations();
    if (sStageLedger) { LARGE_INTEGER _slRlcB; QueryPerformanceCounter(&_slRlcB);
        _drRelocMs = (double)(_slRlcB.QuadPart - _slRlcA.QuadPart) * _slToMs; }

    // [ATLAS-STAGE-LEDGER W1] accumulate this drain + emit a cumulative line every 32 drains.
    // stagingTot = record+submit+wait; movableFrac = wait / stagingTot (the vkQueueWaitIdle is
    // what the async ride-along removes; record folds onto the frame cmd buffer, submit rides
    // the frame's existing submit). release + reloc are reported for fspanAtlas reconciliation.
    if (sStageLedger) {
        static uint64_t sDrains = 0, sCopies = 0, sBytes = 0, sChunks = 0;
        static double sRecordMs = 0.0, sSubmitMs = 0.0, sWaitMs = 0.0, sReleaseMs = 0.0, sRelocMs = 0.0;
        sDrains++; sCopies += _drCopies; sBytes += _drBytes; sChunks += _drChunks;
        sRecordMs += _drRecordMs; sSubmitMs += _drSubmitMs; sWaitMs += _drWaitMs;
        sReleaseMs += _drReleaseMs; sRelocMs += _drRelocMs;
        if ((sDrains % 32ull) == 0ull) {
            const double stagingTot = sRecordMs + sSubmitMs + sWaitMs;
            const double dd = (double)sDrains;
            std::fprintf(stdout,
                "[ATLAS-STAGE-LEDGER] drains=%llu copies=%llu bytesMB=%.1f chunks=%llu | "
                "perDrainMs: record=%.4f submit=%.4f waitIdle=%.4f release=%.4f reloc=%.4f | "
                "movableFrac(wait/stagingTot)=%.3f stagingTotPerDrain=%.4f\n",
                (unsigned long long)sDrains, (unsigned long long)sCopies,
                (double)sBytes / (1024.0 * 1024.0), (unsigned long long)sChunks,
                sRecordMs / dd, sSubmitMs / dd, sWaitMs / dd, sReleaseMs / dd, sRelocMs / dd,
                stagingTot > 0.0 ? sWaitMs / stagingTot : 0.0, stagingTot / dd);
            std::fflush(stdout);
        }
    }
}

// ---------------------------------------------------------------------------
// ATLAS RELOCATION (2026-07-25 contiguity arc)
//
// WHY: BoxName's crowded-venue [Atlas] FULL line reads
//   "size 4850404, 1295 free regions, 78345KB free total, maxContig 2289KB"
// — 76.5MB free in 1295 pieces (mean 60KB) against a 4.85MB rigged-avatar VB,
// with the four zones' largest holes summing to 3.55MB. That is a CONTIGUITY
// failure at ~95% occupancy, not a capacity shortfall, so growing the atlas is
// not the lever (and would re-run the falsified s40 2048MB -58% paging cliff,
// resource_manager.h:804). The 76.5MB has to be made usable instead.
//
// The pre-existing "compaction" (mesh_cache_run_atlas_compaction_impl) is not
// compaction: its only mutation is a demote, i.e. an EVICTION, so every byte it
// reclaims costs a network refetch + J2C decode, it can never move a mesh that
// is currently drawn, and it manufactures exactly one just-big-enough hole then
// stops. Measured on this rig: 9 rounds, 8 NO-WINDOW, 1 success, against 861
// FULL events.
//
// This is the missing primitive: MOVE the geometry instead of dropping it.
//
// WHY IT IS CHEAP: the draw build re-derives position from InternalBuffer::
// atlasOffset every frame (vk_engine.cpp: vertexOffset = firstVertex +
// atlasOffset/52; firstIndex += atlasOffset/elemSize), and IndirectGroups are
// rebuilt every frame even on the batch-cache fast path. So a move is a
// device-local vkCmdCopyBuffer plus one uint32 write — tens of microseconds for
// a 5MB block — and nothing downstream needs invalidating.
//
// WHY THERE IS NO FRAMES-IN-FLIGHT SEAM: endSingleTimeCommands does
// vkQueueSubmit AND vkQueueWaitIdle (vk_context.cpp:277-293). When it returns
// the GPU is idle, so no recorded frame can still be reading the vacated slot
// and it is safe to free immediately. We deliberately reuse that idiom rather
// than riding the frame command buffer with an FIF-deferred free: the deferred
// scheme is faster but it is exactly the seam where relocation can corrupt, and
// this function already runs inside processPendingAtlasCopies, which pays the
// same wait whenever staging copies are pending.
// ---------------------------------------------------------------------------

/* Ships default-ON; OPENGIRL_ATLAS_RELOCATE=0 is the opt-OUT (project rule:
 * features ship default-on, flags are opt-out only). Inert when nothing is
 * queued, and the carve pass only queues under real unmet demand. */
static bool atlasRelocateEnabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* e = og_getenv("OPENGIRL_ATLAS_RELOCATE");
        cached = (e && e[0] == '0' && e[1] == '\0') ? 0 : 1;
        if (cached == 0) {
            std::fprintf(stdout, "[AtlasReloc] disabled (OPENGIRL_ATLAS_RELOCATE=0)\n");
            std::fflush(stdout);
        }
    }
    return cached != 0;
}

bool ResourceManager::atlasRelocateIsEnabled() { return atlasRelocateEnabled(); }

/* ROUND 5 MOVE ORACLE (2026-09-14). Bytes per sample, and the per-move stride in the
 * readback buffer: [src head][src tail][dst head][dst tail]. */
static constexpr uint32_t RELOC_ORACLE_SAMPLE = 64u;
static constexpr uint32_t RELOC_ORACLE_STRIDE = RELOC_ORACLE_SAMPLE * 4u;

/* Ships default-ON (project rule). OPENGIRL_ATLAS_RELOC_ORACLE=0 is the opt-out.
 * Cost is 4 x 64-byte device->host copies per move recorded into the command buffer
 * the move already uses -- no extra submit, no extra queue-idle wait. */
static bool relocOracleEnabled() {
    static const bool on=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_RELOC_ORACLE");
        return !e || e[0]!='0';
    }();
    return on;
}

/* NEGATIVE CONTROL. =1 corrupts the first dword of ONE moved range, once per
 * session, so the oracle can be PROVEN to fire rather than assumed to. Diagnostic
 * scaffolding: default OFF, and it damages one mesh's geometry until that mesh is
 * re-uploaded. Never ship a leg with this set. */
static bool relocOracleNegCtl() {
    static const bool on=[] {
        const char* e=og_getenv("OPENGIRL_ATLAS_COMPACT_NEGCTL");
        return e && e[0]=='1';
    }();
    return on;
}

bool ResourceManager::relocOracleEnsure(uint32_t bytes) {
    if (!bytes) return false;
    if (_relocOracleBuf!=VK_NULL_HANDLE && _relocOracleCap>=bytes && _relocOracleMapped) return true;
    if (_relocOracleBuf!=VK_NULL_HANDLE) {
        if (_relocOracleMapped) { vkUnmapMemory(_ctx->device,_relocOracleMem); _relocOracleMapped=nullptr; }
        JR_vkDestroyBuffer(_ctx->device,_relocOracleBuf,nullptr);
        vkFreeMemory(_ctx->device,_relocOracleMem,nullptr);
        _relocOracleBuf=VK_NULL_HANDLE;_relocOracleMem=VK_NULL_HANDLE;_relocOracleCap=0;
    }
    const VkResult r=_ctx->tryCreateVkBuffer(bytes,VK_BUFFER_USAGE_TRANSFER_DST_BIT,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
        _relocOracleBuf,_relocOracleMem);
    if (r!=VK_SUCCESS || _relocOracleBuf==VK_NULL_HANDLE) {
        _relocOracleBuf=VK_NULL_HANDLE;_relocOracleMem=VK_NULL_HANDLE;return false;
    }
    if (vkMapMemory(_ctx->device,_relocOracleMem,0,bytes,0,&_relocOracleMapped)!=VK_SUCCESS) {
        JR_vkDestroyBuffer(_ctx->device,_relocOracleBuf,nullptr);
        vkFreeMemory(_ctx->device,_relocOracleMem,nullptr);
        _relocOracleBuf=VK_NULL_HANDLE;_relocOracleMem=VK_NULL_HANDLE;_relocOracleMapped=nullptr;
        return false;
    }
    _relocOracleCap=bytes;
    return true;
}

/* Consecutive no-staging frames a queued relocation batch waits for a natural
 * flush before it is allowed to mint one of its own. See the scheduling-fix
 * comment in processPendingAtlasCopies. OPENGIRL_ATLAS_RELOC_STANDALONE_AFTER
 * (default 8; 0 = never defer, i.e. the pre-2026-08-01 behaviour). */
uint32_t ResourceManager::atlasRelocStandaloneAfter() {
    static const uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_RELOC_STANDALONE_AFTER");
        if (e) {
            long v = std::atol(e);
            if (v >= 0 && v < 4096) return static_cast<uint32_t>(v);
        }
        return 8u;
    }();
    return cached;
}

/* Blocks moved per drain. The ADDED cost this feature charges to a flush is
 * bounded here regardless of whether the flush was already required: each move
 * costs up to sDestTries+1 atlasSuballocate calls under atlas.mutex plus a
 * device-local vkCmdCopyBuffer, and the queue holds up to 256. Draining all of
 * them into one submission is how a piggybacked wait turns into a stall of its
 * own. The remainder STAYS QUEUED and drains on the next flush — deferral, not
 * loss. OPENGIRL_ATLAS_RELOC_MOVES_PER_FLUSH (default 16; 0 = unbounded). */
static uint32_t atlasRelocMovesPerFlush() {
    static const uint32_t cached = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_RELOC_MOVES_PER_FLUSH");
        if (e) {
            long v = std::atol(e);
            if (v >= 0 && v < 4096) return static_cast<uint32_t>(v);
        }
        return 16u;
    }();
    return cached;
}

void ResourceManager::atlasEnqueueRelocate(BufferHandle handle,
                                           uint32_t avoidStart, uint32_t avoidEnd) {
    if (handle == INVALID_BUFFER || !atlasRelocateEnabled()) return;
    std::lock_guard<std::mutex> lock(_pendingRelocMutex);
    /* Bound the queue: the drain is one submission, and a runaway producer must
     * not turn it into an unbounded stall. Dropping is safe — the selector
     * re-picks the same blocks next round. */
    if (_pendingRelocations.size() >= 256u) return;
    _pendingRelocations.push_back({ handle, avoidStart, avoidEnd });
}

uint32_t ResourceManager::processPendingRelocations() {
    if (!atlasRelocateEnabled()) return 0;

    /* ROUND 5: publish drain liveness for the compaction tick (see the member
     * comment). RAII so every early return clears it. */
    struct DrainMark {
        std::atomic<uint32_t>& n;
        explicit DrainMark(std::atomic<uint32_t>& a) : n(a) { n.fetch_add(1); }
        ~DrainMark() { n.fetch_sub(1); }
    } drainMark{ _relocDrainActive };

    /* PER-FLUSH CAP WITH CARRY (2026-08-01). Was `batch.swap(_pendingRelocations)`
     * — the whole queue (up to 256 blocks) into one submission behind one
     * vkQueueWaitIdle. Take a bounded prefix instead and LEAVE the rest queued;
     * the next flush picks it up. Nothing is dropped and the queue order is
     * preserved, so a block can only be delayed, never starved by a later one. */
    std::vector<PendingRelocation> batch;
    size_t leftQueued = 0;
    {
        std::lock_guard<std::mutex> lock(_pendingRelocMutex);
        if (_pendingRelocations.empty()) return 0;
        const uint32_t cap = atlasRelocMovesPerFlush();
        const size_t take = (cap == 0u || _pendingRelocations.size() <= cap)
                          ? _pendingRelocations.size() : static_cast<size_t>(cap);
        batch.assign(_pendingRelocations.begin(), _pendingRelocations.begin() + take);
        _pendingRelocations.erase(_pendingRelocations.begin(),
                                  _pendingRelocations.begin() + take);
        leftQueued = _pendingRelocations.size();
    }
    _relocCarried += leftQueued;
    /* On a lost device, drop the batch rather than submit into a dead queue —
     * and drop whatever the per-flush cap left behind with it, so a dead device
     * does not leave a queue draining 16-at-a-time for the rest of the run. */
    if (_ctx->deviceLostSeen.load(std::memory_order_acquire)) {
        size_t dropped = batch.size();
        if (leftQueued > 0) {
            std::lock_guard<std::mutex> lock(_pendingRelocMutex);
            dropped += _pendingRelocations.size();
            _pendingRelocations.clear();
        }
        _relocSkipped   += dropped;
        _relocSkDevLost += dropped;
        return 0;
    }

    /* DESTINATION RETRY BUDGET (2026-07-31 unleash arc). See the hold-and-retry
     * block below. 0 = legacy single-shot (give up on the first in-window hit). */
    static const uint32_t sDestTries = []() -> uint32_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_RELOC_TRIES");
        if (!e) return 16u;
        long v = atol(e);
        return (v < 0) ? 16u : (v > 64) ? 64u : static_cast<uint32_t>(v);
    }();
    /* HOLD BUDGET. A held reject is real atlas space withheld from every other
     * allocator client for the duration of this drain, and decode workers call
     * createBuffer concurrently — so an unbounded hold set would manufacture the
     * exhaustion this whole arc exists to remove. Cap the bytes we are willing to
     * withhold at once; on reaching it the block degrades to the legacy skip
     * rather than pressuring the atlas. Sized well under the ~86MB of free-but-
     * fragmented space the eyes7 regime carries. */
    static const uint64_t sHoldCapBytes = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_ATLAS_RELOC_HOLD_MB");
        long mb = e ? atol(e) : 24;
        if (mb < 0) mb = 24;
        return static_cast<uint64_t>(mb) * 1024ull * 1024ull;
    }();
    uint64_t heldBytes = 0;

    /* EXCLUSION (correctness, not optimization): a block whose staging->atlas
     * upload has not executed yet must never move. processPendingAtlasCopies
     * validates owner->atlasOffset == copies[k].dstOffset before copying and
     * SKIPS on mismatch, so relocating such a block would silently leave the
     * mesh's bytes unwritten — garbage geometry rather than a missed move. */
    std::unordered_set<BufferHandle> pendingUpload;
    {
        std::lock_guard<std::mutex> lock(_pendingAtlasMutex);
        for (const auto& c : _pendingAtlasCopies) pendingUpload.insert(c.owner);
    }
    // [ATLAS-ASYNC-STAGING W2] when the async ride-along is active the swapped copies
    // are no longer in _pendingAtlasCopies — they are staged (awaiting record) or
    // inflight (recorded, awaiting the frame fence). A block whose async copy has not
    // executed must NOT move: record-time owner validation would then SKIP its copy
    // (owner->atlasOffset != captured dstOffset) and leave the mesh's bytes unwritten.
    // This restores the exact identity mesh_cache.cpp:3302 depends on to exempt the
    // relocation min-slot-age check. Both lists are render-thread-only (empty unless
    // OPENGIRL_ATLAS_ASYNC_STAGING); this drain runs on the render thread.
    for (const auto& c : _pendingAtlasStagingCopies)  pendingUpload.insert(c.owner);
    for (const auto& c : _inflightAtlasStagingCopies) pendingUpload.insert(c.owner);
    // [RELOC-RING] onAtlasStagingCopiesSubmitted clears the inflight list at SUBMIT, not at the fence:
    // a copy recorded into the frame just submitted (still running on the GPU; prepareFrame only proved
    // the frame before it retired) now sits in the release ring and is in neither list above. Its block
    // may move. The head barrier recorded below orders the move after that copy; this set only counts it.
    std::unordered_set<BufferHandle> ringOwners;
    for (const auto& rel : _atlasStagingRelease)
        for (const auto& c : rel) ringOwners.insert(c.owner);
    uint64_t ringHitsThisPass = 0;

    /* SECOND EXCLUSION: tier copies capture (VkBuffer, offset) BY VALUE and are
     * recorded into the frame command buffer later (endFrame), i.e. AFTER this
     * drain. Relocating a block named by a staged-or-inflight tier copy would
     * leave that copy reading/writing the vacated slot. The HOT + not-recently-
     * promoted filter upstream makes this unlikely, not impossible — so key on
     * the offsets themselves rather than trusting the filter. */
    std::unordered_set<uint64_t> tierBusy;   // (bufferPtr ^ offset) pairs, both ends
    {
        auto addTier = [&tierBusy](const std::vector<PendingTierCopy>& v) {
            for (const auto& t : v) {
                tierBusy.insert(reinterpret_cast<uint64_t>(t.src) ^ (uint64_t)t.srcOffset << 1);
                tierBusy.insert(reinterpret_cast<uint64_t>(t.dst) ^ (uint64_t)t.dstOffset << 1);
            }
        };
        std::lock_guard<std::mutex> lock(_pendingTierMutex);
        addTier(_pendingTierCopies);
        addTier(_inflightTierCopies);
    }

    struct Move {
        AtlasBuffer* atlas;
        BufferHandle handle;
        uint32_t oldOffset;
        uint32_t newOffset;
        uint32_t slotSize;
        uint32_t bytes;
    };
    std::vector<Move> moves;
    moves.reserve(batch.size());
    VkCommandBuffer cmd = VK_NULL_HANDLE;

    /* ROUND 5 MOVE ORACLE. One readback buffer for the whole batch; a failure to get
     * one is COUNTED, not silently ignored (silent-diagnostics law). */
    const bool oracleOn = relocOracleEnabled() &&
        relocOracleEnsure(static_cast<uint32_t>(batch.size()) * RELOC_ORACLE_STRIDE);
    if (relocOracleEnabled() && !oracleOn) _relocOracleSkipped += batch.size();

    /* ROUND 5 [ATLAS-COMPACT] crediting: a move whose SOURCE lies inside the window
     * the compaction tick published is that pass's work, and only that. Read the two
     * windows once, up front -- the engine tick can only clear them between passes. */
    struct CompactWin { AtlasBuffer* atlas; uint32_t lo, hi; };
    CompactWin cwin[2] = { { &_vertexAtlas, 0u, 0u }, { &_indexAtlas, 0u, 0u } };
    for (uint32_t w = 0; w < 2u; ++w) {
        const uint64_t p = cwin[w].atlas->compactTarget.load(std::memory_order_acquire);
        cwin[w].lo = static_cast<uint32_t>(p & 0xffffffffu);
        cwin[w].hi = static_cast<uint32_t>(p >> 32);
    }

    /* HELD REJECTS (2026-07-31). Destinations that landed inside a vacated window,
     * kept OUT of the free list for the whole batch so the allocator cannot keep
     * re-offering them — see the hold-and-retry block below. Released once, after
     * the selection loop, on every exit path. */
    struct HeldSlot { AtlasBuffer* atlas; uint32_t off; uint32_t size; };
    std::vector<HeldSlot> heldRejects;

    for (const PendingRelocation& req : batch) {
        const BufferHandle h = req.handle;
        if (isShadowBufferPinned(h) || pendingUpload.find(h) != pendingUpload.end()) {
            _relocSkipped++; _relocSkPendingUp++; continue;
        }
        InternalBuffer* buf = _bufferPool.get(h);
        if (!buf || !buf->isAtlasSuballoc || buf->size == 0 || buf->slotSize == 0) {
            _relocSkipped++; _relocSkStale++; continue;
        }
        /* DEVICE atlases only. A host-atlas suballoc is also isAtlasSuballoc=true
         * (2026-06-25 regression) — discriminate by the actual VkBuffer, exactly
         * as destroyBuffer and the draw-time canonicalization do. */
        AtlasBuffer* atlas = (buf->buffer == _vertexAtlas.buffer) ? &_vertexAtlas
                           : (buf->buffer == _indexAtlas.buffer) ? &_indexAtlas
                           : nullptr;
        if (!atlas) { _relocSkipped++; _relocSkNotDev++; continue; }

        const uint32_t oldOffset = buf->atlasOffset;
        const uint32_t slotSize  = buf->slotSize;
        const uint32_t bytes     = buf->size;

        if (!tierBusy.empty() &&
            tierBusy.find(reinterpret_cast<uint64_t>(buf->buffer) ^ (uint64_t)oldOffset << 1)
                != tierBusy.end()) {
            _relocSkipped++;
            _relocSkTier++;
            continue;
        }

        /* Reserve the destination BEFORE recording anything. Ask for the same
         * slotSize (already bucket-rounded) so size-class routing lands the move
         * in the same zone class it came from. outReservedSize=nullptr keeps the
         * bucket path off — slotSize is already the rounded footprint.
         *
         * HOLD-AND-RETRY (2026-07-31 unleash arc) — this was THE binding ceiling.
         * The single-shot version asked ONCE and, if the destination landed inside
         * the window being vacated, freed it and gave up on that block. That is a
         * fight the carve cannot win, because the two halves work against each
         * other BY CONSTRUCTION: the carve deliberately selects the CHEAPEST window
         * (min live bytes), i.e. the run that is MOSTLY FREE, so the window's
         * interior is exactly where the free list has room — and atlasZoneFit walks
         * an address-ordered std::map from the low end, so it keeps offering the
         * very holes we are trying to empty.
         *
         * Measured, eyes7 dense-club 65av: skipped=857 vs committed=65. 116 carve
         * rounds each found a window (ZERO NO-WINDOW all session) and enqueued 1006
         * blocks; 65 moved. That is 0.56 blocks moved per window against ~8.7
         * selected — so not one window was ever fully vacated, maxContig could not
         * rise, and maxFreeV sat at 2-6MB while atlasFullCt ran to 16,259.
         *
         * The fix is to keep asking. Each rejected candidate is HELD (not freed), so
         * atlasZoneFit has erased it from the free list and the next call must
         * return a different region — progress is structural, not probabilistic.
         * Rejects are held for the WHOLE batch, so blocks later in the same window
         * do not re-walk the holes an earlier block already ruled out, and are
         * released in one sweep after the selection loop. Nothing reads or writes a
         * held slot, so the release point is not ordering-sensitive.
         * OPENGIRL_ATLAS_RELOC_TRIES=0 restores the single-shot behaviour. */
        uint32_t newOffset = UINT32_MAX;
        bool     destFull  = false;
        uint32_t dodged    = 0u;   /* in-window candidates held on THIS block */
        for (uint32_t attempt = 0u; attempt <= sDestTries; ++attempt) {
            if (attempt > 0u) _relocDestRetries++;
            const uint32_t cand = atlasSuballocate(*atlas, slotSize, /*fromReserve=*/false,
                                                   /*outReservedSize=*/nullptr,
                                                   /*quietOnFull=*/true);
            if (cand == UINT32_MAX) { destFull = true; break; }
            const bool inAvoid = (req.avoidEnd > req.avoidStart &&
                                  cand < req.avoidEnd &&
                                  cand + slotSize > req.avoidStart);
            if (!inAvoid) { newOffset = cand; break; }
            /* Keep it out of the free list rather than handing it straight back —
             * returning it here is what made every retry draw the same hole.
             * Unless the hold budget is spent, in which case give it back and take
             * the skip: withholding more space than this would starve the decode
             * workers allocating against the same atlas right now. */
            if (heldBytes + slotSize > sHoldCapBytes) {
                atlasFree(*atlas, cand, slotSize);
                break;
            }
            heldRejects.push_back({ atlas, cand, slotSize });
            heldBytes += slotSize;
            ++dodged;
        }
        if (newOffset == UINT32_MAX) {
            /* `destFull` AFTER dodging is not an exhausted atlas — it means every
             * remaining hole is inside the window. Attribute it to the avoid class
             * so `noSlot` keeps meaning what it meant before (genuine exhaustion),
             * which is the signal the arc uses to separate the two rigs' regimes. */
            if (destFull && dodged == 0u) _relocNoSlot++;
            else { _relocSkipped++; _relocSkAvoid++; }
            continue;
        }
        /* The source slot is still allocated, so the allocator cannot have handed
         * us an overlapping region — vkCmdCopyBuffer same-buffer requires
         * non-overlapping regions and this is what guarantees it. Assert the
         * disjointness anyway rather than trust it silently. */
        const bool disjoint = (newOffset + slotSize <= oldOffset) ||
                              (oldOffset + slotSize <= newOffset);
        if (!disjoint) {
            std::fprintf(stderr,
                "[AtlasReloc] BUG: overlapping dst off=%u src=%u slot=%u — refusing\n",
                newOffset, oldOffset, slotSize);
            std::fflush(stderr);
            atlasFree(*atlas, newOffset, slotSize);
            _relocSkipped++;
            _relocSkOverlap++;
            continue;
        }

        if (cmd == VK_NULL_HANDLE) {
            cmd = _ctx->beginSingleTimeCommands();
            /* [RELOC-RING] head barrier. This command buffer is a separate submission with no
             * semaphore against the frame just submitted, whose async staging copies may still be
             * writing the very slots we are about to read (see the ringOwners note above). A
             * pipeline barrier's first scope covers every earlier command in submission order on
             * this queue, so TRANSFER_WRITE -> TRANSFER_READ|WRITE here makes those uploads land
             * before any move reads its source. One barrier per pass, on a path that already ends
             * in vkQueueWaitIdle. */
            VkMemoryBarrier head = {};
            head.sType         = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
            head.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
            head.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
            vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT,
                VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 1, &head, 0, nullptr, 0, nullptr);
        }
        if (ringOwners.count(h)) { ++ringHitsThisPass; ++_relocRingHits; }
        /* ORACLE PRE-READ. Recorded ahead of the move, in the same command buffer, so
         * it captures the SOURCE bytes as the copy will see them. No barrier is owed
         * between the two: both only READ the source, and nothing in this batch writes
         * it (destinations are freshly allocated slots, sources are still-live ones,
         * and the disjointness assertion below refuses any overlap). */
        const uint32_t oIdx = static_cast<uint32_t>(moves.size());
        if (oracleOn) {
            const uint32_t s = (bytes < RELOC_ORACLE_SAMPLE) ? bytes : RELOC_ORACLE_SAMPLE;
            VkBufferCopy pre[2] = {};
            pre[0].srcOffset = oldOffset;
            pre[0].dstOffset = oIdx * RELOC_ORACLE_STRIDE;
            pre[0].size      = s;
            pre[1].srcOffset = oldOffset + bytes - s;
            pre[1].dstOffset = oIdx * RELOC_ORACLE_STRIDE + RELOC_ORACLE_SAMPLE;
            pre[1].size      = s;
            JR_vkCmdCopyBuffer(cmd, atlas->buffer, _relocOracleBuf, 2, pre);
        }
        VkBufferCopy region = {};
        region.srcOffset = oldOffset;
        region.dstOffset = newOffset;
        region.size      = bytes;          // real payload, not the rounded slot
        JR_vkCmdCopyBuffer(cmd, atlas->buffer, atlas->buffer, 1, &region);
        moves.push_back({ atlas, h, oldOffset, newOffset, slotSize, bytes });
    }

    /* Release every held reject in one sweep. These are slots we reserved purely to
     * stop the allocator re-offering them; no copy names them as a source or a
     * destination, so this is safe here and equally safe on the early-return path
     * below (it runs before both). */
    for (const HeldSlot& hs : heldRejects) atlasFree(*hs.atlas, hs.off, hs.size);
    heldRejects.clear();

    /* SILENCE IS NOT A STATE. The original gate printed only when something
     * committed, so the single most diagnostic outcome — "45 handles arrived and
     * every one failed to find a destination" — looked identical to "the feature
     * never ran". Report whenever a batch was drained, whatever happened to it. */
    if (cmd == VK_NULL_HANDLE) {
        std::fprintf(stdout,
            "[AtlasReloc] batch=%zu moved=0 (nothing recordable) | "
            "queued=%zu carried=%llu defFlush=%llu soloFlush=%llu | "
            "cum noSlot=%llu skipped=%llu aborted=%llu committed=%llu | "
            "skip: pendUp=%llu stale=%llu notDev=%llu tier=%llu avoid=%llu "
            "overlap=%llu devLost=%llu retries=%llu\n",
            batch.size(), leftQueued,
            static_cast<unsigned long long>(_relocCarried),
            static_cast<unsigned long long>(_relocDeferredFlush),
            static_cast<unsigned long long>(_relocStandaloneFlushes),
            static_cast<unsigned long long>(_relocNoSlot),
            static_cast<unsigned long long>(_relocSkipped),
            static_cast<unsigned long long>(_relocAborted),
            static_cast<unsigned long long>(_relocCommitted),
            static_cast<unsigned long long>(_relocSkPendingUp),
            static_cast<unsigned long long>(_relocSkStale),
            static_cast<unsigned long long>(_relocSkNotDev),
            static_cast<unsigned long long>(_relocSkTier),
            static_cast<unsigned long long>(_relocSkAvoid),
            static_cast<unsigned long long>(_relocSkOverlap),
            static_cast<unsigned long long>(_relocSkDevLost),
            static_cast<unsigned long long>(_relocDestRetries));
        std::fflush(stdout);
        return 0;
    }

    /* ORACLE POST-READ. The moves have all been recorded; make their writes visible to
     * the transfer reads below, optionally corrupt one of them (negative control), then
     * read the DESTINATION head/tail of every move. Three barriers on a path that
     * already pays a vkQueueWaitIdle. */
    if (oracleOn && !moves.empty()) {
        VkMemoryBarrier tb = {};
        tb.sType         = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        tb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        tb.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT,
            VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 1, &tb, 0, nullptr, 0, nullptr);
        static bool s_negFired = false;
        if (relocOracleNegCtl() && !s_negFired) {
            s_negFired = true;
            /* One dword of ONE landed range, at the destination, AFTER the copy: the
             * oracle must report mism=1 for exactly this move. */
            vkCmdFillBuffer(cmd, moves[0].atlas->buffer, moves[0].newOffset, 4u, 0xA5A5A5A5u);
            std::fprintf(stdout,
                "[ATLAS-COMPACT] oracle NEGCTL armed: corrupted dword at dst off=%u "
                "(handle=%llu bytes=%u) -- the next oracle line MUST report mism>=1\n",
                moves[0].newOffset, (unsigned long long)moves[0].handle, moves[0].bytes);
            std::fflush(stdout);
            vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT,
                VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 1, &tb, 0, nullptr, 0, nullptr);
        }
        for (size_t k = 0; k < moves.size(); ++k) {
            const Move& m = moves[k];
            const uint32_t s = (m.bytes < RELOC_ORACLE_SAMPLE) ? m.bytes : RELOC_ORACLE_SAMPLE;
            VkBufferCopy post[2] = {};
            post[0].srcOffset = m.newOffset;
            post[0].dstOffset = static_cast<uint32_t>(k) * RELOC_ORACLE_STRIDE + RELOC_ORACLE_SAMPLE * 2u;
            post[0].size      = s;
            post[1].srcOffset = m.newOffset + m.bytes - s;
            post[1].dstOffset = static_cast<uint32_t>(k) * RELOC_ORACLE_STRIDE + RELOC_ORACLE_SAMPLE * 3u;
            post[1].size      = s;
            JR_vkCmdCopyBuffer(cmd, m.atlas->buffer, _relocOracleBuf, 2, post);
        }
        VkMemoryBarrier hb = {};
        hb.sType         = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        hb.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        hb.dstAccessMask = VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT,
            VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &hb, 0, nullptr, 0, nullptr);
    }

    if (ringHitsThisPass > 0) {
        // Default on, prints only when it fires: a move whose source was uploaded by a frame
        // that had not been proven retired. Before the head barrier this was the stale-read window.
        std::fprintf(stdout, "[RELOC-RING] hits=%llu total=%llu moves=%zu (head barrier orders them)\n",
                     static_cast<unsigned long long>(ringHitsThisPass),
                     static_cast<unsigned long long>(_relocRingHits), moves.size());
        std::fflush(stdout);
    }
    VkMemoryBarrier barrier = {};
    barrier.sType         = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    barrier.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,
        0, 1, &barrier, 0, nullptr, 0, nullptr);
    _ctx->endSingleTimeCommands(cmd);   // submit + vkQueueWaitIdle => GPU idle below

    /* ORACLE COMPARE -- BEFORE a single source slot is freed below. The readback is
     * HOST_COHERENT and the queue is idle, so the mapped bytes are the ones the GPU
     * wrote. A mismatch means a move landed wrong: report it loudly, name the move,
     * and LATCH THE COMPACTION LANE OFF (the carve lane's relocations predate this
     * arc and are not what the latch is about). */
    uint32_t oracleMismThisBatch = 0;
    if (oracleOn && !moves.empty() && _relocOracleMapped) {
        const uint8_t* base = static_cast<const uint8_t*>(_relocOracleMapped);
        for (size_t k = 0; k < moves.size(); ++k) {
            const Move& m = moves[k];
            const uint32_t s = (m.bytes < RELOC_ORACLE_SAMPLE) ? m.bytes : RELOC_ORACLE_SAMPLE;
            const uint8_t* src = base + k * RELOC_ORACLE_STRIDE;
            const uint8_t* dst = src + RELOC_ORACLE_SAMPLE * 2u;
            ++_relocOracleChecked;
            bool ok = true;
            for (uint32_t i = 0; i < s && ok; ++i) ok = (src[i] == dst[i]);
            for (uint32_t i = 0; i < s && ok; ++i)
                ok = (src[RELOC_ORACLE_SAMPLE + i] == dst[RELOC_ORACLE_SAMPLE + i]);
            if (ok) continue;
            ++_relocOracleMism;
            ++oracleMismThisBatch;
            std::fprintf(stderr,
                "[ATLAS-COMPACT] oracle MISMATCH move=%zu handle=%llu src=%u dst=%u "
                "bytes=%u sample=%u cumMism=%llu checked=%llu\n",
                k, (unsigned long long)m.handle, m.oldOffset, m.newOffset, m.bytes, s,
                (unsigned long long)_relocOracleMism,
                (unsigned long long)_relocOracleChecked);
            std::fflush(stderr);
        }
        if (oracleMismThisBatch && !relocOracleNegCtl()) {
            _vertexAtlas.compactDisabled.store(1, std::memory_order_relaxed);
            _indexAtlas.compactDisabled.store(1, std::memory_order_relaxed);
            std::fprintf(stderr, "[ATLAS-COMPACT] LATCHED OFF after %u oracle mismatches\n",
                oracleMismThisBatch);
            std::fflush(stderr);
        }
    }

    /* COMMIT. The GPU is idle, so both slots hold identical bytes and nothing is
     * mid-read. Re-resolve every handle: _bufferPool has no mutex and the wait we
     * just performed is a wide window in which another thread can destroy the
     * buffer, so a pointer captured before the submission would be a use-after-
     * free. get() validates the generation, which makes a destroyed handle
     * detectable rather than silently reused. */
    uint32_t committed = 0;
    for (const auto& m : moves) {
        InternalBuffer* buf = _bufferPool.get(m.handle);
        if (!buf || !buf->isAtlasSuballoc || buf->atlasOffset != m.oldOffset ||
            buf->buffer != m.atlas->buffer) {
            /* Destroyed or moved underneath us during the wait. destroyBuffer
             * already freed the OLD slot in that case, so freeing it again would
             * be a double-free; release the destination we reserved instead. */
            atlasFree(*m.atlas, m.newOffset, m.slotSize);
            _relocAborted++;
            continue;
        }
        buf->atlasOffset = m.newOffset;
        bumpBufferLayoutGen();   // [JSSBO-CD] an existing handle moved inside its atlas
#ifdef JOINT_NATIVE_RECORDER
        JR_HOOK(auto r=jr::record(40);r.data[0]=2;r.data[1]=21;r.data[2]=m.handle;r.data[3]=jr::bits(buf->buffer);r.data[4]=m.oldOffset;r.data[5]=m.newOffset;r.data[6]=m.bytes;jr::emit(r));
#endif
        atlasFree(*m.atlas, m.oldOffset, m.slotSize);
        _relocCommitted++;
        _relocBytes += m.bytes;
        committed++;
        /* [ATLAS-COMPACT] credit: the source left the published window, so this is a
         * byte the compaction pass actually reclaimed from that chunk. */
        for (uint32_t w = 0; w < 2u; ++w) {
            if (cwin[w].atlas != m.atlas || cwin[w].hi <= cwin[w].lo) continue;
            if (m.oldOffset < cwin[w].lo || m.oldOffset >= cwin[w].hi) continue;
            cwin[w].atlas->compactMovedBytes.fetch_add(m.bytes, std::memory_order_relaxed);
            cwin[w].atlas->compactMovedRegions.fetch_add(1u, std::memory_order_relaxed);
        }
    }

    if (committed > 0 || _relocAborted > 0) {
        std::fprintf(stdout,
            "[AtlasReloc] moved=%u batch=%zu | queued=%zu carried=%llu "
            "defFlush=%llu soloFlush=%llu | cum committed=%llu bytesMB=%llu "
            "noSlot=%llu skipped=%llu aborted=%llu | "
            "skip: pendUp=%llu stale=%llu notDev=%llu tier=%llu avoid=%llu "
            "overlap=%llu devLost=%llu retries=%llu\n",
            committed, batch.size(), leftQueued,
            static_cast<unsigned long long>(_relocCarried),
            static_cast<unsigned long long>(_relocDeferredFlush),
            static_cast<unsigned long long>(_relocStandaloneFlushes),
            static_cast<unsigned long long>(_relocCommitted),
            static_cast<unsigned long long>(_relocBytes / (1024ull * 1024ull)),
            static_cast<unsigned long long>(_relocNoSlot),
            static_cast<unsigned long long>(_relocSkipped),
            static_cast<unsigned long long>(_relocAborted),
            static_cast<unsigned long long>(_relocSkPendingUp),
            static_cast<unsigned long long>(_relocSkStale),
            static_cast<unsigned long long>(_relocSkNotDev),
            static_cast<unsigned long long>(_relocSkTier),
            static_cast<unsigned long long>(_relocSkAvoid),
            static_cast<unsigned long long>(_relocSkOverlap),
            static_cast<unsigned long long>(_relocSkDevLost),
            static_cast<unsigned long long>(_relocDestRetries));
        std::fflush(stdout);
    }
    return committed;
}

// ---------------------------------------------------------------------------
// Warm-tier async rework (2026-06-07): device<->host tier copies ride the
// per-frame command buffer (recordPendingTierCopies, called from endFrame right
// after recordPendingTextureCopies) instead of a synchronous vkQueueWaitIdle.
// ---------------------------------------------------------------------------
void ResourceManager::enqueueTierCopy(VkBuffer src, uint32_t srcOffset,
                                      VkBuffer dst, uint32_t dstOffset, uint32_t size) {
    std::lock_guard<std::mutex> lock(_pendingTierMutex);
    _pendingTierCopies.push_back({ src, srcOffset, dst, dstOffset, size });
}

void ResourceManager::recordPendingTierCopies(VkCommandBuffer cmd, int /*frameIndex*/) {
    std::vector<PendingTierCopy> batch;
    {
        std::lock_guard<std::mutex> lock(_pendingTierMutex);
        // Bail-recovery: copies recorded into a command buffer that was never
        // submitted last frame (early-bail before vkQueueSubmit) are still in
        // _inflightTierCopies. Move them back to pending so they re-record into
        // THIS frame's buffer. (The matching finalize records stayed un-stamped,
        // so nothing fired for the un-executed copies.)
        if (!_inflightTierCopies.empty()) {
            _pendingTierCopies.insert(_pendingTierCopies.begin(),
                                      _inflightTierCopies.begin(), _inflightTierCopies.end());
            _inflightTierCopies.clear();
        }
        if (_pendingTierCopies.empty()) return;
        // Move pending -> inflight (recorded this frame, awaiting submit).
        _inflightTierCopies.swap(_pendingTierCopies);
        batch = _inflightTierCopies;
    }
    for (const auto& c : batch) {
        VkBufferCopy region = {};
        region.srcOffset = c.srcOffset;
        region.dstOffset = c.dstOffset;
        region.size = c.size;
        JR_vkCmdCopyBuffer(cmd, c.src, c.dst, 1, &region);
    }
    VkMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    barrier.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,
        0, 1, &barrier, 0, nullptr, 0, nullptr);
}

void ResourceManager::onTierCopiesSubmitted() {
    std::lock_guard<std::mutex> lock(_pendingTierMutex);
    _inflightTierCopies.clear();  // submitted -> the finalize records may now commit
}

void ResourceManager::flushTierCopiesSync() {
    // Teleport boundary: no open per-frame command buffer exists. Synchronously
    // record + submit + wait any staged/in-flight tier copies (the OLD sync path
    // is acceptable here — the caller follows with a vkDeviceWaitIdle). The
    // vkQueueWaitIdle inside endSingleTimeCommands also drains prior-frame tier
    // copies, so the caller's subsequent force-finalize is safe.
    std::vector<PendingTierCopy> all;
    {
        std::lock_guard<std::mutex> lock(_pendingTierMutex);
        all.insert(all.end(), _inflightTierCopies.begin(), _inflightTierCopies.end());
        all.insert(all.end(), _pendingTierCopies.begin(), _pendingTierCopies.end());
        _inflightTierCopies.clear();
        _pendingTierCopies.clear();
    }
    if (!all.empty()) {
        VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
        for (const auto& c : all) {
            VkBufferCopy region = {};
            region.srcOffset = c.srcOffset;
            region.dstOffset = c.dstOffset;
            region.size = c.size;
            JR_vkCmdCopyBuffer(cmd, c.src, c.dst, 1, &region);
        }
        VkMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,
            0, 1, &barrier, 0, nullptr, 0, nullptr);
        _ctx->endSingleTimeCommands(cmd);
    } else {
        _ctx->withQueue([&] { return vkQueueWaitIdle(_ctx->graphicsQueue); });
    }
}

// [ATLAS-COPY-FENCE lane M 2026-10-11] OPENGIRL_ATLAS_COPY_FENCE (default ON; opt out with =0), read
// once, cloned from atlasAsyncStagingEnabled below. ON: recordPendingAtlasStagingCopies also records the
// copies pushed after prepareFrame's stage point, which were otherwise drawn unwritten for one frame.
bool ResourceManager::atlasCopyFenceEnabled() {
    static const bool sOn = []{
        const char* e = og_getenv("OPENGIRL_ATLAS_COPY_FENCE");
        return !(e && std::atoi(e) == 0);  // default ON; explicit =0 opts out
    }();
    return sOn;
}

// ---------------------------------------------------------------------------
// Async atlas staging (map intervention #2 W2, 2026-09-07). The staging->atlas
// drain rides the per-frame command buffer instead of a per-chunk vkQueueWaitIdle,
// mirroring the warm-tier path above but carrying host staging-buffer ownership
// that is released FIF frames later once the recording slot's fence retires.
// OPENGIRL_ATLAS_ASYNC_STAGING (default ON; opt out with =0). Validated
// 2026-09-07: byte-identical (READY-MEMOHASH mism=0), 0 crashes / 12 legs on
// the fully-loaded TestVenue scene, load-parity OFF vs ON, fspanAtlas -39% CPU,
// not-slower. Owner-approved trade; VRAM-stress is the named recovery.
// ---------------------------------------------------------------------------
bool ResourceManager::atlasAsyncStagingEnabled() {
    static const bool sOn = []{
        const char* e = og_getenv("OPENGIRL_ATLAS_ASYNC_STAGING");
        return !(e && std::atoi(e) == 0);  // default ON; explicit =0 opts out
    }();
    return sOn;
}

void ResourceManager::recordPendingAtlasStagingCopies(VkCommandBuffer cmd, int /*frameIndex*/) {
    // Bail-recovery (mirrors recordPendingTierCopies): copies recorded into a command
    // buffer that was never submitted last frame are still in the inflight list. Move
    // them back to the FRONT of pending so they re-record into THIS frame's buffer.
    // Their staging buffers were never released (release happens only on submit).
    if (!_inflightAtlasStagingCopies.empty()) {
        _pendingAtlasStagingCopies.insert(_pendingAtlasStagingCopies.begin(),
                                          _inflightAtlasStagingCopies.begin(),
                                          _inflightAtlasStagingCopies.end());
        _inflightAtlasStagingCopies.clear();
    }
    // [ATLAS-COPY-FENCE lane M 2026-10-11] late flush, PIN_ENGINE (record step). Copies pushed after
    // prepareFrame's stage point (a ladder attach / LOD swap later in the same R frame) were drawn
    // unwritten for one frame. The draw lists are final here: take them now (leaf lock, O(1) swap),
    // FIFO behind the staged ones; the loop below records them with the same owner check + barrier.
    // Async staging only: the sync arm (ASYNC_STAGING=0) stays exactly as before.
    if (atlasCopyFenceEnabled() && atlasAsyncStagingEnabled() &&
        !_ctx->deviceLostSeen.load(std::memory_order_acquire)) {
        std::vector<PendingStagingCopy> late;
        {
            std::lock_guard<std::mutex> lock(_pendingAtlasMutex);
            late.swap(_pendingAtlasCopies);
        }
        if (!late.empty()) {
            _atlasLateDrained.fetch_add(static_cast<uint32_t>(late.size()), std::memory_order_relaxed);
            _pendingAtlasStagingCopies.insert(_pendingAtlasStagingCopies.end(),
                                              late.begin(), late.end());
        }
    }
    if (_pendingAtlasStagingCopies.empty()) return;
    // Move pending -> inflight (recorded this frame, awaiting submit). ALL entries move
    // (even ones skipped below) so their staging buffers are released on submit.
    _inflightAtlasStagingCopies.swap(_pendingAtlasStagingCopies);
    bool anyRecorded = false;
    for (const auto& c : _inflightAtlasStagingCopies) {
        // Same stale-owner guard the sync drain applies before each vkCmdCopyBuffer:
        // a paired mesh allocation can fail after this VB/IB queued its copy; the
        // handle is then freed and the atlas slot may be recycled before this frame.
        // Never let stale deferred work overwrite the new owner — skip (the staging
        // buffer is still released on submit, exactly as the sync path releases the
        // whole batch regardless of per-copy skips).
        const InternalBuffer* owner = _bufferPool.get(c.owner);
        if (!owner || !owner->isAtlasSuballoc ||
            owner->buffer != c.dstBuffer ||
            owner->atlasOffset != c.dstOffset ||
            owner->size != c.size) {
            continue;
        }
        VkBufferCopy region = {};
        region.dstOffset = c.dstOffset;
        region.size = c.size;
        JR_vkCmdCopyBuffer(cmd, c.staging, c.dstBuffer, 1, &region);
        anyRecorded = true;
    }
    if (anyRecorded) {
        VkMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,
            0, 1, &barrier, 0, nullptr, 0, nullptr);
        JR_HOOK(jr::transformBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,barrier));
    }
}

void ResourceManager::onAtlasStagingCopiesSubmitted(int frameIndex) {
    if (_inflightAtlasStagingCopies.empty()) return;
    // The recorded copies now ride _inFlightFences[frameIndex]; hold their staging
    // buffers until that fence next retires (releaseRetiredAtlasStaging at the next
    // prepareFrame for this slot, FRAMES_IN_FLIGHT frames later).
    auto& rel = _atlasStagingRelease[static_cast<size_t>(frameIndex) % FRAMES_IN_FLIGHT];
    rel.insert(rel.end(),
               _inflightAtlasStagingCopies.begin(), _inflightAtlasStagingCopies.end());
    _inflightAtlasStagingCopies.clear();
}

void ResourceManager::releaseRetiredAtlasStaging(int frameIndex) {
    auto& rel = _atlasStagingRelease[static_cast<size_t>(frameIndex) % FRAMES_IN_FLIGHT];
    if (rel.empty()) return;
    // The caller (prepareFrame) waited this slot's fence immediately above, so every
    // copy recorded FRAMES_IN_FLIGHT frames ago into this slot has executed — the
    // staging buffer's last upload is provably complete and meshStagingRelease's
    // no-fence free-list is safe, EXACTLY as it was after the sync path's wait-idle.
    const bool devLost = _ctx->deviceLostSeen.load(std::memory_order_acquire);
    for (const auto& c : rel) {
        if (devLost) {
            JR_vkDestroyBuffer(_ctx->device, c.staging, nullptr);
            vkFreeMemory(_ctx->device, c.stagingMem, nullptr);
        } else {
            meshStagingRelease(c.staging, c.stagingMem, c.stagingCap);
        }
    }
    rel.clear();
}

void ResourceManager::flushAtlasStagingSync() {
    // Teleport / clear-state boundary: no open per-frame command buffer exists. Drain
    // any staged/inflight (un-submitted) atlas staging copies synchronously so no atlas
    // slot is freed by the mesh destroy drain / clearMeshCache that follows with a copy
    // still pending. Mirrors flushTierCopiesSync. Already-submitted copies sit in the
    // release ring and retire through the normal frame loop after the boundary, so they
    // are not touched here. No-op (and NO added wait) when nothing is un-submitted.
    std::vector<PendingStagingCopy> all;
    all.insert(all.end(),
               _inflightAtlasStagingCopies.begin(), _inflightAtlasStagingCopies.end());
    all.insert(all.end(),
               _pendingAtlasStagingCopies.begin(), _pendingAtlasStagingCopies.end());
    _inflightAtlasStagingCopies.clear();
    _pendingAtlasStagingCopies.clear();
    if (all.empty()) return;
    const bool devLost = _ctx->deviceLostSeen.load(std::memory_order_acquire);
    if (!devLost) {
        VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
        for (const auto& c : all) {
            const InternalBuffer* owner = _bufferPool.get(c.owner);
            if (!owner || !owner->isAtlasSuballoc ||
                owner->buffer != c.dstBuffer ||
                owner->atlasOffset != c.dstOffset ||
                owner->size != c.size) {
                continue;
            }
            VkBufferCopy region = {};
            region.dstOffset = c.dstOffset;
            region.size = c.size;
            JR_vkCmdCopyBuffer(cmd, c.staging, c.dstBuffer, 1, &region);
        }
        VkMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT | VK_ACCESS_INDEX_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,
            0, 1, &barrier, 0, nullptr, 0, nullptr);
        JR_HOOK(jr::transformBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,barrier));
        _ctx->endSingleTimeCommands(cmd);   // submit + vkQueueWaitIdle — copies complete
    }
    // Device idle after endSingleTimeCommands (or the caller's ImagePool wait on
    // device-lost) proves every copy executed; release the staging buffers.
    for (const auto& c : all) {
        if (devLost) {
            JR_vkDestroyBuffer(_ctx->device, c.staging, nullptr);
            vkFreeMemory(_ctx->device, c.stagingMem, nullptr);
        } else {
            meshStagingRelease(c.staging, c.stagingMem, c.stagingCap);
        }
    }
}

// ---------------------------------------------------------------------------
// P10E: Image memory pool — sub-allocate device-local memory for textures
// to avoid per-texture vkAllocateMemory (~10ms each on Windows).
// Same bump-allocator design as buffer pool but for device-local memory.
// ---------------------------------------------------------------------------

// VRAM residency: image free-list opt-out (default ON, per the features-ship-default-on
// rule). OPENGIRL_IMAGE_FREELIST=0 reverts to pure tail bump-allocation (the prior
// behaviour: freed sub-regions are never reused, so demotes can't reclaim space) for a
// clean A/B. Read once.
static bool imageFreeListEnabled() {
    static int cached = -1;
    if (cached < 0) {
        const char* v = og_getenv("OPENGIRL_IMAGE_FREELIST");
        cached = (v && v[0] == '0') ? 0 : 1;
    }
    return cached != 0;
}

int32_t ResourceManager::imagePoolAllocate(VkDeviceSize size, VkDeviceSize alignment, VkDeviceSize& outOffset) {
    const bool freeList = imageFreeListEnabled();
    // Pass 1 (FREE-LIST): reuse a previously-freed hole so a demote's smaller replacement
    // and subsequent cold-loads actually reclaim space instead of only bumping the tail
    // forward. Without this the 64MB-block bump allocator never reused freed regions, so
    // freeing texture bytes never lowered the driver heap and the 90% upload latch never
    // cleared (the TestVenue gray-crowd root cause). First-fit, alignment-correct, splits the
    // head/tail remainders back into the list.
    if (freeList) {
        for (int32_t i = 0; i < static_cast<int32_t>(_imageMemPool.size()); i++) {
            auto& block = _imageMemPool[i];
            if (block.memory == VK_NULL_HANDLE) continue;
            if (i == _imagePoolAvoidBlock) continue;   // [VRAM-GOV] block being emptied
            if (block.draining) continue;              // [VRAM-GOV] round 4: emptied, on its way back
            for (size_t r = 0; r < block.freeRegions.size(); r++) {
                FreeRegion reg = block.freeRegions[r];
                VkDeviceSize aligned = (reg.offset + alignment - 1) & ~(alignment - 1);
                VkDeviceSize regEnd = reg.offset + reg.size;
                if (aligned + size <= regEnd) {
                    block.freeRegions.erase(block.freeRegions.begin() + r);
                    VkDeviceSize headSize  = aligned - reg.offset;
                    VkDeviceSize tailStart = aligned + size;
                    VkDeviceSize tailSize  = regEnd - tailStart;
                    // Re-file remainders large enough to hold a future aligned allocation;
                    // sub-alignment slivers are dropped (negligible, < alignment bytes).
                    if (headSize >= alignment) block.freeRegions.push_back({reg.offset, headSize});
                    if (tailSize >= alignment) block.freeRegions.push_back({tailStart, tailSize});
                    outOffset = aligned;
                    block.refCount++;
                    block.liveBytes += size;
                    return i;
                }
            }
        }
    }

    // Pass 2 (TAIL BUMP): find a block with room remaining at the bump pointer.
    for (int32_t i = 0; i < static_cast<int32_t>(_imageMemPool.size()); i++) {
        auto& block = _imageMemPool[i];
        if (block.memory == VK_NULL_HANDLE) continue;  // skip freed blocks
        if (i == _imagePoolAvoidBlock) continue;       // [VRAM-GOV] block being emptied
        if (block.draining) continue;                  // [VRAM-GOV] round 4: emptied, on its way back
        VkDeviceSize aligned = (block.offset + alignment - 1) & ~(alignment - 1);
        if (aligned + size <= block.capacity) {
            outOffset = aligned;
            block.offset = aligned + size;
            block.refCount++;
            block.liveBytes += size;
            return i;
        }
    }

    // Need a new block
    // [VRAM-GOV] a relocation / mip-drop out of a block being emptied must land in
    // EXISTING slack -- minting a block would raise the driver figure the compaction
    // exists to lower. The avoid-block hint doubles as that refusal; IMAGE_POOL_NO_MINT
    // (the governor's plain mip-drops, lane M 10-05) refuses without avoiding a block.
    if (_imagePoolAvoidBlock != -1) {
        if (_imagePoolAvoidBlock == IMAGE_POOL_NO_MINT) ++_imagePoolMintRefused;
        return -1;
    }
    VkDeviceSize blockSize = IMAGE_POOL_BLOCK_SIZE;
    if (size > blockSize) blockSize = size;  // oversized texture gets its own block

    ImagePoolBlock block;
    block.capacity = blockSize;

    // Determine memory type on first allocation
    if (_imageMemPoolType == UINT32_MAX) {
        // Create a temporary 1x1 image to query memory requirements
        VkImageCreateInfo tmpCI = {};
        tmpCI.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        tmpCI.imageType = VK_IMAGE_TYPE_2D;
        tmpCI.extent.width = 1;
        tmpCI.extent.height = 1;
        tmpCI.extent.depth = 1;
        tmpCI.mipLevels = 1;
        tmpCI.arrayLayers = 1;
        tmpCI.format = VK_FORMAT_R8G8B8A8_UNORM;
        tmpCI.tiling = VK_IMAGE_TILING_OPTIMAL;
        tmpCI.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        tmpCI.usage = VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT;
        tmpCI.samples = VK_SAMPLE_COUNT_1_BIT;
        tmpCI.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

        VkImage tmpImg;
        VK_CHECK(vkCreateImage(_ctx->device, &tmpCI, nullptr, &tmpImg));
        VkMemoryRequirements reqs;
        vkGetImageMemoryRequirements(_ctx->device, tmpImg, &reqs);
        _imageMemPoolType = _ctx->findMemoryType(reqs.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
        JR_vkDestroyImage(_ctx->device, tmpImg, nullptr);
        {   // [GOV-YARDSTICK] the pool's heap, for the governor's one-heap premise check (once per session)
            VkPhysicalDeviceMemoryProperties mp{};
            vkGetPhysicalDeviceMemoryProperties(_ctx->physicalDevice, &mp);
            if (_imageMemPoolType < mp.memoryTypeCount)
                _imagePoolHeapIdx.store(mp.memoryTypes[_imageMemPoolType].heapIndex, std::memory_order_relaxed);
        }
    }

    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = blockSize;
    ai.memoryTypeIndex = _imageMemPoolType;
    VkResult err = vkAllocateMemory(_ctx->device, &ai, nullptr, &block.memory);
    if (err != VK_SUCCESS) {
        fprintf(stderr, "[ImagePool] Failed to allocate %llu MB block\n",
                (unsigned long long)(blockSize / (1024*1024)));
        return -1;
    }

    outOffset = 0;
    block.offset = size;
    block.refCount = 1;
    block.liveBytes = size;

    int32_t idx = static_cast<int32_t>(_imageMemPool.size());
    _imageMemPool.push_back(block);

    fprintf(stdout, "[ImagePool] New block #%d: %llu MB (total blocks: %zu)\n",
            idx, (unsigned long long)(blockSize / (1024*1024)), _imageMemPool.size());
    return idx;
}

void ResourceManager::imagePoolFree(int32_t blockIndex, VkDeviceSize offset, VkDeviceSize size) {
    if (blockIndex < 0 || blockIndex >= static_cast<int32_t>(_imageMemPool.size())) return;
    auto& block = _imageMemPool[blockIndex];
    if (block.refCount > 0) block.refCount--;
    block.liveBytes = (block.liveBytes >= size) ? (block.liveBytes - size) : 0;
    if (block.refCount == 0) {
        // Actually free the VkDeviceMemory when all textures in this block
        // are gone.  The block slot stays in the vector (indices are stable)
        // but with memory=NULL so imagePoolAllocate skips it.
        // New blocks are created on demand when needed. This is the ONLY path that
        // lowers the driver heap; the free-list (below) lets reuse keep the pool from
        // GROWING so this empties more often.
        // ROUND 3 (2026-09-13): the LAST resident block is RETAINED (reset to empty)
        // while the texture manager has uploads pending -- freeing it only to mint a
        // new one for the next upload is a free/allocate pair the driver pays for on
        // the frame lane, for nothing.
        if (block.memory != VK_NULL_HANDLE && _keepLastPoolBlock.load(std::memory_order_relaxed)
            && getImagePoolBlockCount() == 1) {
            block.offset = 0;
            block.liveBytes = 0;
            block.freeRegions.clear();
            block.draining = false;
            block.uafMaxLastUse = 0;
            block.uafRiskResidents = 0;
            fprintf(stdout, "[ImagePool] block #%d emptied, RETAINED (last block, uploads pending)\n", blockIndex);
            return;
        }
        if (block.memory != VK_NULL_HANDLE) {
            if (uafWitnessEnabled()) uafNoteBlockFree(blockIndex, block);
            block.uafMaxLastUse = 0;
            block.uafRiskResidents = 0;
            vkFreeMemory(_ctx->device, block.memory, nullptr);
            block.memory = VK_NULL_HANDLE;
            block.capacity = 0;
            block.offset = 0;
            block.liveBytes = 0;
            block.freeRegions.clear();
            block.draining = false;
            fprintf(stdout, "[ImagePool] Freed block #%d (remaining: %u blocks with memory)\n",
                    blockIndex, getImagePoolBlockCount());
        }
        return;
    }
    if (!imageFreeListEnabled() || size == 0) return;  // bump-only mode: no reuse list
    // Coalesce the freed [offset,offset+size) region with any adjacent free regions so
    // the list doesn't fragment into unusably-small slivers under churn.
    VkDeviceSize lo = offset, hi = offset + size;
    bool merged = true;
    while (merged) {
        merged = false;
        for (size_t r = 0; r < block.freeRegions.size(); r++) {
            FreeRegion& fr = block.freeRegions[r];
            if (fr.offset + fr.size == lo) { lo = fr.offset; block.freeRegions.erase(block.freeRegions.begin()+r); merged = true; break; }
            if (fr.offset == hi)           { hi = fr.offset + fr.size; block.freeRegions.erase(block.freeRegions.begin()+r); merged = true; break; }
        }
    }
    // If the coalesced region runs up to the tail bump pointer, recede the pointer instead
    // of holding a free-list entry — that returns the space to the general tail pool (usable
    // for ANY size, not just <= this hole) and keeps the bump allocator self-defragmenting.
    if (hi == block.offset) {
        block.offset = lo;
    } else {
        block.freeRegions.push_back({lo, hi - lo});
    }
}

// ---------------------------------------------------------------------------
// [UAF-WIT] image-pool use-after-free witness (2026-09-24). Counts, never acts.
// A destroy (or a block free) is a near-miss when the newest frame that recorded a use
// of the texture has not been seen retired by its fence. The completed stamp is polled
// from the fences once before a near-miss is counted, so "not yet waited" is not
// mistaken for "still running".
// ---------------------------------------------------------------------------
static void uafUuidHex(const uint8_t* u, char out[33]) {
    static const char* hx = "0123456789abcdef";
    for (int i = 0; i < 16; ++i) { out[2 * i] = hx[u[i] >> 4]; out[2 * i + 1] = hx[u[i] & 15]; }
    out[32] = '\0';
}

uint64_t ResourceManager::uafCompletedNow(uint64_t lastUse) {
    uint64_t c = g_gpuCompletedStamp.load(std::memory_order_acquire);
    if (lastUse > c && g_uafPollCompleted) {
        // One fence poll per recorded frame: a destroy pass with many not-yet-retired
        // entries asks the driver once, not once per entry (destroy path, render thread).
        static uint64_t s_polledAt = 0;
        const uint64_t rec = g_gpuRecordStamp.load(std::memory_order_acquire);
        if (rec != s_polledAt) {
            s_polledAt = rec;
            g_uafPollCompleted();
            c = g_gpuCompletedStamp.load(std::memory_order_acquire);
        }
    }
    return c;
}

void ResourceManager::uafNoteDestroy(TextureHandle handle, InternalTexture& tex) {
    const uint64_t lastUse = __atomic_load_n(&tex.uafLastUse, __ATOMIC_RELAXED);
    const uint64_t completed = uafCompletedNow(lastUse);
    const uint64_t record = g_gpuRecordStamp.load(std::memory_order_acquire);
    const bool risk = lastUse > completed;
    _uafTexDestroyed.fetch_add(1, std::memory_order_relaxed);
    uint64_t nearMiss = _uafNearMissTex.load(std::memory_order_relaxed);
    if (risk) {
        nearMiss = _uafNearMissTex.fetch_add(1, std::memory_order_relaxed) + 1;
        if (tex.uafRelocSrc) _uafNearMissReloc.fetch_add(1, std::memory_order_relaxed);
    }
    const uint64_t lag = record > completed ? record - completed : 0;
    for (uint64_t prev = _uafMaxLag.load(std::memory_order_relaxed);
         lag > prev && !_uafMaxLag.compare_exchange_weak(prev, lag, std::memory_order_relaxed); ) {}
    if (tex.imagePoolBlockIndex >= 0 && tex.imagePoolBlockIndex < static_cast<int32_t>(_imageMemPool.size())) {
        auto& b = _imageMemPool[tex.imagePoolBlockIndex];
        if (lastUse > b.uafMaxLastUse) b.uafMaxLastUse = lastUse;
        if (risk) b.uafRiskResidents++;
    }
    UafDeath d;
    d.image = reinterpret_cast<uint64_t>(tex.image);
    d.dataImage = reinterpret_cast<uint64_t>(tex.dataImage);
    d.handle = handle;
    d.lastUse = lastUse; d.record = record; d.completed = completed;
    d.callerFrame = g_uafCallerFrame.load(std::memory_order_relaxed);
    if (tex.hasRoleUUID) std::memcpy(d.uuid, tex.roleUUID, 16);
    d.block = tex.imagePoolBlockIndex;
    d.reloc = tex.uafRelocSrc;
    d.risk = risk;
    {
        std::lock_guard<std::mutex> lk(_uafMx);
        if (_uafDeaths.empty()) _uafDeaths.resize(kUafDeathRing);
        _uafDeaths[_uafDeathHead] = d;
        _uafDeathHead = (_uafDeathHead + 1) % kUafDeathRing;
    }
    if (risk && (nearMiss <= 20 || nearMiss % 100 == 0)) {
        char hex[33]; uafUuidHex(d.uuid, hex);
        fprintf(stdout, "[UAF-RISK] tex handle=0x%llx uuid=%s block=%d reloc=%d lastUse=%llu completed=%llu "
                        "record=%llu callerF=%llu nearMissTex=%llu\n",
                (unsigned long long)handle, hex, d.block, (int)d.reloc,
                (unsigned long long)lastUse, (unsigned long long)completed,
                (unsigned long long)record, (unsigned long long)d.callerFrame,
                (unsigned long long)nearMiss);
    }
}

void ResourceManager::uafNoteBlockFree(int32_t blockIndex, ImagePoolBlock& block) {
    const uint64_t completed = uafCompletedNow(block.uafMaxLastUse);
    UafBlockFree e;
    e.memory = reinterpret_cast<uint64_t>(block.memory);
    e.callerFrame = g_uafCallerFrame.load(std::memory_order_relaxed);
    e.record = g_gpuRecordStamp.load(std::memory_order_acquire);
    e.completed = completed;
    e.maxLastUse = block.uafMaxLastUse;
    e.block = blockIndex;
    e.riskResidents = block.uafRiskResidents;
    e.risk = block.uafMaxLastUse > completed;
    _uafBlockFreed.fetch_add(1, std::memory_order_relaxed);
    const uint64_t nearMissBlock = e.risk
        ? _uafNearMissBlock.fetch_add(1, std::memory_order_relaxed) + 1
        : _uafNearMissBlock.load(std::memory_order_relaxed);
    {
        std::lock_guard<std::mutex> lk(_uafMx);
        if (_uafBlockFrees.empty()) _uafBlockFrees.resize(kUafBlockFreeRing);
        _uafBlockFrees[_uafBlockFreeHead] = e;
        _uafBlockFreeHead = (_uafBlockFreeHead + 1) % kUafBlockFreeRing;
    }
    fprintf(stdout, "[UAF-BLOCKFREE] block=#%d mem=0x%llx callerF=%llu record=%llu completed=%llu "
                    "maxLastUse=%llu riskResidents=%u RISK=%d nearMissBlock=%llu\n",
            blockIndex, (unsigned long long)e.memory, (unsigned long long)e.callerFrame,
            (unsigned long long)e.record, (unsigned long long)completed,
            (unsigned long long)e.maxLastUse, e.riskResidents, (int)e.risk,
            (unsigned long long)nearMissBlock);
}

// [UAF-FIX] a RETIRING (unpublished, not yet freed) texture is being bound, so the frame
// gets the fallback. Stage 2 evicts only off-frustum textures: a bind of one that was in
// frustum at its request is the visible early-white the ruling says must be 0.
void ResourceManager::noteRetireFallback(TextureHandle handle) {
    const auto* rt = _texturePool.get(handle);
    if (!rt || !rt->uafRetiring) return;
    _retireFallbackBinds.fetch_add(1, std::memory_order_relaxed);
    if (rt->uafRetireVis >= 1) _retireFallbackVis60.fetch_add(1, std::memory_order_relaxed);
    if (rt->uafRetireVis < 2) return;
    const uint64_t n = _retireFallbackVisStrict.fetch_add(1, std::memory_order_relaxed) + 1;
    (rt->uafRetireKind == 2 ? _retireFallbackVisStrictRepl : _retireFallbackVisStrictEvict).fetch_add(1, std::memory_order_relaxed);
    if (n <= 10 || n % 1000 == 0) {
        char hex[33] = {};
        if (rt->hasRoleUUID) uafUuidHex(rt->roleUUID, hex);
        fprintf(stdout, "[RETIRE-VISIBLE] fallback bind of a texture in frustum at its destroy request: "
                        "handle=0x%llx uuid=%s n=%llu kind=%s\n",
                (unsigned long long)handle, hex, (unsigned long long)n, rt->uafRetireKind == 2 ? "replaced" : "evict");
    }
}

void ResourceManager::markTextureRetiring(TextureHandle handle, uint8_t vis) {
    if (!retireGateEnabled()) return;
    auto* tex = _texturePool.get(handle);
    if (!tex || tex->uafRetiring) return;
    tex->uafRetiring = true;
    tex->uafRetireVis = static_cast<uint8_t>(vis & 0x3);          // [UAF-FIX r2] low bits: frustum class
    tex->uafRetireKind = static_cast<uint8_t>((vis >> 4) & 0x3);  // [UAF-FIX r2] high bits: kind
    _retireMarked.fetch_add(1, std::memory_order_relaxed);
}

bool ResourceManager::textureRetireReady(TextureHandle handle) {
    if (!retireGateEnabled()) return true;
    auto* tex = _texturePool.get(handle);
    if (!tex) return true;
    const uint64_t lastUse = __atomic_load_n(&tex->uafLastUse, __ATOMIC_RELAXED);
    if (lastUse <= uafCompletedNow(lastUse)) return true;
    _retireDeferred.fetch_add(1, std::memory_order_relaxed);
    // Nothing stamps a retiring texture except a real GPU copy, so this ends within a
    // frame or two. One that does not is a reader that bypasses the unpublish: say so,
    // and keep holding the memory (never free what an unretired frame may read).
    if (++tex->uafRetireDefers == 600) {
        _retireStuck.fetch_add(1, std::memory_order_relaxed);
        fprintf(stdout, "[RETIRE-STUCK] handle=0x%llx lastUse=%llu completed=%llu record=%llu: still stamped "
                        "600 checks after its destroy request\n",
                (unsigned long long)handle, (unsigned long long)lastUse,
                (unsigned long long)g_gpuCompletedStamp.load(std::memory_order_relaxed),
                (unsigned long long)g_gpuRecordStamp.load(std::memory_order_relaxed));
    }
    return false;
}

void ResourceManager::uafReport(uint64_t callerFrame) {
    g_uafCallerFrame.store(callerFrame, std::memory_order_relaxed);
    if (!uafWitnessEnabled()) return;
    static uint64_t s_last = 0;
    if (callerFrame < s_last + 600) return;
    s_last = callerFrame;
    if (retireGateEnabled())
        fprintf(stdout, "[UAF-FIX] f=%llu retireMarked=%llu retireDeferred=%llu fallbackBinds=%llu "
                        "fallbackVisStrict=%llu fallbackVis60=%llu stuck=%llu visStrictEvict=%llu visStrictRepl=%llu retireAtFloor=%d\n",
                (unsigned long long)callerFrame,
                (unsigned long long)_retireMarked.load(std::memory_order_relaxed),
                (unsigned long long)_retireDeferred.load(std::memory_order_relaxed),
                (unsigned long long)_retireFallbackBinds.load(std::memory_order_relaxed),
                (unsigned long long)_retireFallbackVisStrict.load(std::memory_order_relaxed),
                (unsigned long long)_retireFallbackVis60.load(std::memory_order_relaxed),
                (unsigned long long)_retireStuck.load(std::memory_order_relaxed),
                (unsigned long long)_retireFallbackVisStrictEvict.load(std::memory_order_relaxed),
                (unsigned long long)_retireFallbackVisStrictRepl.load(std::memory_order_relaxed),
                retireAtFloorEnabled() ? 1 : 0);
    fprintf(stdout, "[UAF-WIT] f=%llu texDestroyed=%llu nearMissTex=%llu nearMissReloc=%llu blockFrees=%llu "
                    "nearMissBlock=%llu maxLag=%llu record=%llu completed=%llu\n",
            (unsigned long long)callerFrame,
            (unsigned long long)_uafTexDestroyed.load(std::memory_order_relaxed),
            (unsigned long long)_uafNearMissTex.load(std::memory_order_relaxed),
            (unsigned long long)_uafNearMissReloc.load(std::memory_order_relaxed),
            (unsigned long long)_uafBlockFreed.load(std::memory_order_relaxed),
            (unsigned long long)_uafNearMissBlock.load(std::memory_order_relaxed),
            (unsigned long long)_uafMaxLag.load(std::memory_order_relaxed),
            (unsigned long long)g_gpuRecordStamp.load(std::memory_order_relaxed),
            (unsigned long long)g_gpuCompletedStamp.load(std::memory_order_relaxed));
}

void ResourceManager::uafDumpAtFault(uint64_t faultMemory) {
    if (!uafWitnessEnabled()) return;
    std::lock_guard<std::mutex> lk(_uafMx);
    for (FILE* out : {stderr, stdout}) {
        fprintf(out, "[UAF-WIT] AT FAULT faultMem=0x%llx record=%llu completed=%llu texDestroyed=%llu "
                     "nearMissTex=%llu nearMissReloc=%llu blockFrees=%llu nearMissBlock=%llu maxLag=%llu\n",
                (unsigned long long)faultMemory,
                (unsigned long long)g_gpuRecordStamp.load(std::memory_order_relaxed),
                (unsigned long long)g_gpuCompletedStamp.load(std::memory_order_relaxed),
                (unsigned long long)_uafTexDestroyed.load(std::memory_order_relaxed),
                (unsigned long long)_uafNearMissTex.load(std::memory_order_relaxed),
                (unsigned long long)_uafNearMissReloc.load(std::memory_order_relaxed),
                (unsigned long long)_uafBlockFreed.load(std::memory_order_relaxed),
                (unsigned long long)_uafNearMissBlock.load(std::memory_order_relaxed),
                (unsigned long long)_uafMaxLag.load(std::memory_order_relaxed));
        fflush(out);
    }
    // The block-free ledger, newest first; the entry whose memory the GPU read is marked.
    const UafBlockFree* hit = nullptr;
    for (size_t k = 0; k < _uafBlockFrees.size(); ++k) {
        const auto& e = _uafBlockFrees[(_uafBlockFreeHead + _uafBlockFrees.size() - 1 - k) % _uafBlockFrees.size()];
        if (e.block < 0) continue;
        const bool match = faultMemory != 0 && e.memory == faultMemory;
        if (match && !hit) hit = &e;
        if (k >= 16 && !match) continue;
        for (FILE* out : {stderr, stdout}) {
            fprintf(out, "[UAF-WIT]   blockfree #%d mem=0x%llx callerF=%llu record=%llu completed=%llu maxLastUse=%llu "
                         "riskResidents=%u RISK=%d%s\n",
                    e.block, (unsigned long long)e.memory, (unsigned long long)e.callerFrame,
                    (unsigned long long)e.record, (unsigned long long)e.completed,
                    (unsigned long long)e.maxLastUse, e.riskResidents, (int)e.risk,
                    match ? "  <== THE FAULTING BLOCK" : "");
            fflush(out);
        }
    }
    if (!hit) return;
    // Its last residents: identity, last recorded use against the completed stamp, and
    // every live material that still names one of them.
    std::vector<uint64_t> handles;
    for (size_t k = 0; k < _uafDeaths.size() && handles.size() < 64; ++k) {
        const auto& d = _uafDeaths[(_uafDeathHead + _uafDeaths.size() - 1 - k) % _uafDeaths.size()];
        if (d.handle == 0 || d.block != hit->block || d.record > hit->record || d.record + 600 < hit->record) continue;
        handles.push_back(d.handle);
        char hex[33]; uafUuidHex(d.uuid, hex);
        for (FILE* out : {stderr, stdout}) {
            fprintf(out, "[UAF-WIT]     resident handle=0x%llx image=0x%llx data=0x%llx uuid=%s reloc=%d lastUse=%llu "
                         "completedAtDestroy=%llu recordAtDestroy=%llu callerF=%llu risk=%d\n",
                    (unsigned long long)d.handle, (unsigned long long)d.image, (unsigned long long)d.dataImage,
                    hex, (int)d.reloc, (unsigned long long)d.lastUse, (unsigned long long)d.completed,
                    (unsigned long long)d.record, (unsigned long long)d.callerFrame, (int)d.risk);
            fflush(out);
        }
    }
    uint32_t named = 0;
    _materialPool.forEach([&](InternalMaterial& mat) {
        const auto& p = mat.params;
        const TextureHandle hs[] = {p.albedoTexture, p.normalTexture, p.metallicRoughnessTexture, p.emissiveTexture,
                                    p.clearcoatTexture, p.clearcoatRoughnessTexture, p.clearcoatNormalTexture,
                                    p.transmissionTexture, p.thicknessTexture};
        for (int b = 0; b < 9; ++b) {
            if (hs[b] == INVALID_TEXTURE || std::find(handles.begin(), handles.end(), hs[b]) == handles.end()) continue;
            if (++named <= 32) {
                for (FILE* out : {stderr, stdout}) {
                    fprintf(out, "[UAF-WIT]     still named: material set=%p binding=%d handle=0x%llx pending=%d/%d\n",
                            (void*)mat.descriptorSet[0], b + 1, (unsigned long long)hs[b],
                            (int)mat.descRewritePending[0], (int)mat.descRewritePending[FRAMES_IN_FLIGHT - 1]);
                    fflush(out);
                }
            }
        }
    });
    for (FILE* out : {stderr, stdout}) {
        fprintf(out, "[UAF-WIT]   residents=%zu stillNamedByMaterials=%u\n", handles.size(), named);
        fflush(out);
    }
}

float ResourceManager::getImagePoolUsedMB() const {
    VkDeviceSize totalBytes = 0;
    for (const auto& block : _imageMemPool) {
        if (block.memory != VK_NULL_HANDLE) {
            totalBytes += block.capacity;
        }
    }
    return static_cast<float>(totalBytes) / (1024.0f * 1024.0f);
}

// VRAM residency: actual occupancy = sum of live sub-allocation sizes (vs capacity = the
// allocated high-water mark). reusable-within-pool = getImagePoolUsedMB - this. The
// upload-skip latch uses it so a demote that frees reusable space clears the latch even
// while the driver heap stays at its high-water mark.
float ResourceManager::getImagePoolOccupiedMB() const {
    VkDeviceSize totalBytes = 0;
    for (const auto& block : _imageMemPool) {
        if (block.memory != VK_NULL_HANDLE) {
            totalBytes += block.liveBytes;
        }
    }
    return static_cast<float>(totalBytes) / (1024.0f * 1024.0f);
}

uint32_t ResourceManager::getImagePoolBlockCount() const {
    uint32_t count = 0;
    for (const auto& block : _imageMemPool) {
        if (block.memory != VK_NULL_HANDLE) count++;
    }
    return count;
}

uint32_t ResourceManager::getImagePoolEmptyBlockCount() const {
    uint32_t count = 0;
    for (const auto& block : _imageMemPool) {
        if (block.memory != VK_NULL_HANDLE && block.refCount == 0) count++;
    }
    return count;
}

// [POOL-SLACK] capacity-vs-live snapshot across every pool that mints memory from
// the driver. See the PoolSlackStats declaration in the header for what each field
// means and why the atlas rows are kept apart from the image row.
//
// LOCKING, per pool, deliberately unequal because the pools are unequal:
//   _imageMemPool  — walked WITHOUT a lock, matching the shipping precedent: the
//                    upload-skip latch in TextureManager::processQueue reads
//                    getImagePoolUsedMB/getImagePoolOccupiedMB EVERY FRAME on this
//                    same thread (texture_manager.cpp, the reusable-headroom test).
//                    This adds no new access class, only a lower-frequency one.
//   atlases        — via getAtlasUsageStats(), which takes each AtlasBuffer::mutex.
//   host atlases   — via hostAtlasGetUsage(), which takes the host atlas mutex.
//   buffer pool    — NOT walked. Scalar read of the maintained live-bytes counter.
// Cost is one O(blocks) walk plus three short mutex sections, at a 300-frame cadence.
ResourceManager::PoolSlackStats ResourceManager::getPoolSlackStats() {
    PoolSlackStats s;
    constexpr float MBf = 1024.0f * 1024.0f;

    VkDeviceSize imgCap = 0, imgLive = 0;
    for (const auto& block : _imageMemPool) {
        if (block.memory == VK_NULL_HANDLE) continue;
        imgCap  += block.capacity;
        imgLive += block.liveBytes;
        s.imgBlocks++;
        if (block.refCount == 0) s.imgEmptyBlocks++;
    }
    s.imgCapMB  = static_cast<float>(imgCap)  / MBf;
    s.imgLiveMB = static_cast<float>(imgLive) / MBf;

    // Atlas CAPACITY is the committed device allocation, not the allocatable region.
    // [ATLAS-SHRINK] for a sparse atlas that is the RESIDENT byte count -- released
    // chunks are no longer billed by the driver and must not show as commit here.
    AtlasUsageStats au = getAtlasUsageStats();
    s.vtxAtlasCapMB  = _vertexAtlas.sparse.buffer()
        ? static_cast<float>(_vertexAtlas.sparse.resident()) / MBf
        : static_cast<float>(_vertexAtlas.capacity) / MBf;
    s.vtxAtlasLiveMB = static_cast<float>(au.vertexUsedBytes) / MBf;
    s.idxAtlasCapMB  = _indexAtlas.sparse.buffer()
        ? static_cast<float>(_indexAtlas.sparse.resident()) / MBf
        : static_cast<float>(_indexAtlas.capacity)  / MBf;
    s.idxAtlasLiveMB = static_cast<float>(au.indexUsedBytes)  / MBf;

    HostAtlasUsageStats hv = hostAtlasGetUsage(_hostVertexAtlas);
    HostAtlasUsageStats hi = hostAtlasGetUsage(_hostIndexAtlas);
    s.hostVtxCapMB  = static_cast<float>(hv.capacity)  / MBf;
    s.hostVtxLiveMB = static_cast<float>(hv.usedBytes) / MBf;
    s.hostIdxCapMB  = static_cast<float>(hi.capacity)  / MBf;
    s.hostIdxLiveMB = static_cast<float>(hi.usedBytes) / MBf;

    s.bufPoolCapMB = static_cast<float>(_bufferMemPoolLiveBytes) / MBf;
    return s;
}

void ResourceManager::cleanupImageMemPool() {
    for (auto& block : _imageMemPool) {
        if (block.memory != VK_NULL_HANDLE) {
            vkFreeMemory(_ctx->device, block.memory, nullptr);
        }
    }
    _imageMemPool.clear();
}

// ---------------------------------------------------------------------------
// P10E-S20: Persistent staging buffer pool — eliminates per-batch
// vkAllocateMemory (~10ms) during texture upload. Double-buffered
// (one per frame-in-flight) so CPU writes to one while GPU reads the other.
// ---------------------------------------------------------------------------

void ResourceManager::initStagingPool() {
#ifdef JOINT_NATIVE_RECORDER
    jr::ResourcePreludeScope persistentStagingScope(3);
#endif
    _stagingBudgetBytes=0;
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        auto& slot = _stagingPool[i];
        slot.capacity = STAGING_POOL_SIZE;
        slot.offset = 0;

        VkBufferCreateInfo bci = {};
        bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
        bci.size = STAGING_POOL_SIZE;
        bci.usage = VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT;
        bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
        VK_CHECK(JR_vkCreateBuffer(_ctx->device, &bci, nullptr, &slot.buffer));

        VkMemoryRequirements reqs;
        vkGetBufferMemoryRequirements(_ctx->device, slot.buffer, &reqs);

        VkMemoryAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
        ai.allocationSize = reqs.size;
        slot.allocatedBytes=reqs.size;_stagingBudgetBytes+=reqs.size;
        ai.memoryTypeIndex = _ctx->findMemoryType(reqs.memoryTypeBits,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
        VK_CHECK(vkAllocateMemory(_ctx->device, &ai, nullptr, &slot.memory));
        VK_CHECK(vkBindBufferMemory(_ctx->device, slot.buffer, slot.memory, 0));
#ifdef JOINT_NATIVE_RECORDER
        jr::resourcePreludeMemory(slot.buffer,slot.memory,ai.allocationSize,ai.memoryTypeIndex,0);
        VK_CHECK(jr::resourcePreludeMap(_ctx->device, slot.memory, 0, STAGING_POOL_SIZE, 0, &slot.mapped));
#else
        VK_CHECK(vkMapMemory(_ctx->device, slot.memory, 0, STAGING_POOL_SIZE, 0, &slot.mapped));
#endif
    }
    fprintf(stdout, "[StagingPool] Initialized %d x %llu MB persistent staging buffers\n",
            FRAMES_IN_FLIGHT, (unsigned long long)(STAGING_POOL_SIZE / (1024*1024)));
}

void ResourceManager::releaseStagingSlot(StagingPoolBuffer& slot) {
    if(slot.mapped) {
#ifdef JOINT_NATIVE_RECORDER
        jr::resourceQueuedClose(1,jr::bits(slot.memory));
#endif
        vkUnmapMemory(_ctx->device,slot.memory);
    }
    if(slot.buffer)JR_vkDestroyBuffer(_ctx->device,slot.buffer,nullptr);
    if(slot.memory)vkFreeMemory(_ctx->device,slot.memory,nullptr);
    slot={};
}

bool ResourceManager::acquireStagingSlot(VkDeviceSize bytes) {
    // A large undilated/dilated pair may borrow capacity, never an in-flight
    // buffer. This changes allocation distribution, not the total host budget.
    auto& dst=_stagingPool[_currentFrame];
    if(dst.inFlight || bytes==0 || bytes>STAGING_POOL_SIZE*FRAMES_IN_FLIGHT)return false;
    if(dst.mapped && dst.capacity==std::max(bytes,STAGING_POOL_SIZE))return true;
    VkBufferCreateInfo ci{VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO};
    ci.size=std::max(bytes,STAGING_POOL_SIZE);
    ci.usage=VK_BUFFER_USAGE_TRANSFER_SRC_BIT|VK_BUFFER_USAGE_STORAGE_BUFFER_BIT;
    ci.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
    VkBuffer buffer=VK_NULL_HANDLE;
    if(JR_vkCreateBuffer(_ctx->device,&ci,nullptr,&buffer)!=VK_SUCCESS)return false;
    VkMemoryRequirements req{};vkGetBufferMemoryRequirements(_ctx->device,buffer,&req);
    VkDeviceSize held=0,total=0;
    for(const auto& x:_stagingPool){total+=x.allocatedBytes;if(x.inFlight)held+=x.allocatedBytes;}
    if(req.size>_stagingBudgetBytes || held>_stagingBudgetBytes-req.size) {
        JR_vkDestroyBuffer(_ctx->device,buffer,nullptr);return false;
    }
    total-=dst.allocatedBytes;releaseStagingSlot(dst);
    for(auto& x:_stagingPool) {
        if(total<=_stagingBudgetBytes-req.size)break;
        if(&x!=&dst && !x.inFlight){total-=x.allocatedBytes;releaseStagingSlot(x);}
    }
    VkMemoryAllocateInfo ai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};
    ai.allocationSize=req.size;
    ai.memoryTypeIndex=_ctx->findMemoryType(req.memoryTypeBits,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
    dst.buffer=buffer;dst.capacity=ci.size;
    if(vkAllocateMemory(_ctx->device,&ai,nullptr,&dst.memory)!=VK_SUCCESS) {releaseStagingSlot(dst);return false;}
    dst.allocatedBytes=req.size;
    if(vkBindBufferMemory(_ctx->device,dst.buffer,dst.memory,0)!=VK_SUCCESS) {releaseStagingSlot(dst);return false;}
#ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeMemory(dst.buffer,dst.memory,ai.allocationSize,ai.memoryTypeIndex,0);
    const auto mapped=jr::resourcePreludeMap(_ctx->device,dst.memory,0,dst.capacity,0,&dst.mapped);
#else
    const auto mapped=vkMapMemory(_ctx->device,dst.memory,0,dst.capacity,0,&dst.mapped);
#endif
    if(mapped!=VK_SUCCESS){releaseStagingSlot(dst);return false;}
    return true;
}

void ResourceManager::cleanupStagingPool() {
    for(auto& slot:_stagingPool)releaseStagingSlot(slot);
    _stagingBudgetBytes=0;
}

// ---------------------------------------------------------------------------
// P10E-S21: Material UBO MEMORY pool — pools VkDeviceMemory (the expensive
// alloc ~10ms each) into 4MB blocks. Each material creates its own cheap
// VkBuffer and binds it to pooled memory at the sub-allocated offset.
// Descriptor always uses offset=0 since each buffer occupies its own memory
// region. This avoids a regression where shared-buffer + non-zero descriptor
// offsets caused material corruption on some drivers.
// ---------------------------------------------------------------------------

void ResourceManager::initUBOPool() {
    // Query minUniformBufferOffsetAlignment from physical device
    VkPhysicalDeviceProperties props;
    vkGetPhysicalDeviceProperties(_ctx->physicalDevice, &props);
    VkDeviceSize descAlignment = props.limits.minUniformBufferOffsetAlignment;
    if (descAlignment < 1) descAlignment = 256;

    // Query VkMemoryRequirements::alignment for a UBO-sized buffer.
    // vkBindBufferMemory requires memoryOffset to be a multiple of this.
    VkBufferCreateInfo bci = {};
    bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bci.size = sizeof(MaterialUBOData);
    bci.usage = VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT;
    bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    VkBuffer tmpBuf;
    VK_CHECK(JR_vkCreateBuffer(_ctx->device, &bci, nullptr, &tmpBuf));
    VkMemoryRequirements reqs;
    vkGetBufferMemoryRequirements(_ctx->device, tmpBuf, &reqs);
    VkDeviceSize bindAlignment = reqs.alignment;
    _uboMemoryType = _ctx->findMemoryType(reqs.memoryTypeBits,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
    JR_vkDestroyBuffer(_ctx->device, tmpBuf, nullptr);

    // Use the stricter of the two alignments, and ensure slot size >= reqs.size
    _uboAlignment = (descAlignment > bindAlignment) ? descAlignment : bindAlignment;
    _uboSlotSize = reqs.size;  // actual memory footprint per buffer (may be > sizeof(MaterialUBOData))
    // Ensure slot size is at least aligned
    if (_uboSlotSize < _uboAlignment) _uboSlotSize = _uboAlignment;
    // Round up to alignment
    _uboSlotSize = (_uboSlotSize + _uboAlignment - 1) & ~(_uboAlignment - 1);
    fprintf(stdout, "[UBOPool] alignment=%llu, slotSize=%llu (reqs.size=%llu, desc=%llu, bind=%llu), memType=%u\n",
            (unsigned long long)_uboAlignment,
            (unsigned long long)_uboSlotSize,
            (unsigned long long)reqs.size,
            (unsigned long long)descAlignment,
            (unsigned long long)bindAlignment,
            _uboMemoryType);
}

int32_t ResourceManager::uboPoolAllocate(VkDeviceSize& outOffset,
                                          void* (&outMapped)[FRAMES_IN_FLIGHT]) {
    VkDeviceSize alignedSize = _uboSlotSize;  // already aligned in initUBOPool

    // Try to find space in an existing block (all frames have identical layout)
    for (int32_t i = 0; i < static_cast<int32_t>(_uboMemPool[0].size()); i++) {
        auto& block0 = _uboMemPool[0][i];
        VkDeviceSize aligned = (block0.offset + _uboAlignment - 1) & ~(_uboAlignment - 1);
        if (aligned + alignedSize <= block0.capacity) {
            outOffset = aligned;
            // FIF-arm audit 2026-07-30: was frames 0 and 1 only, unrolled. The bump and
            // the refCount must advance on EVERY frame's block or the parallel arrays
            // desynchronise (frame 2's block kept offset 0 while 0/1 advanced, and its
            // refCount never rose, so uboPoolFree would reset a block still in use).
            for (int f = 0; f < FRAMES_IN_FLIGHT; f++) {
                auto& block = _uboMemPool[f][i];
                outMapped[f] = static_cast<uint8_t*>(block.mapped) + aligned;
                block.offset = aligned + alignedSize;
                block.refCount++;
            }
            return i;
        }
    }

    // Need a new block — create VkBuffer + VkDeviceMemory for BOTH frames
    VkDeviceSize blockSize = UBO_POOL_BLOCK_SIZE;
    int32_t idx = static_cast<int32_t>(_uboMemPool[0].size());

    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) {
        UBOPoolBlock block;
        block.capacity = blockSize;
        _ctx->createVkBuffer(blockSize, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,
                             VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                             block.buffer, block.memory);
        VK_CHECK(vkMapMemory(_ctx->device, block.memory, 0, blockSize, 0, &block.mapped));
        block.offset = alignedSize;
        block.refCount = 1;
        _uboMemPool[f].push_back(block);
    }

    outOffset = 0;
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++)
        outMapped[f] = _uboMemPool[f][idx].mapped;

    fprintf(stdout, "[UBOPool] New block #%d: %llu MB x%d frames (total blocks: %zu per frame)\n",
            idx, (unsigned long long)(blockSize / (1024*1024)), FRAMES_IN_FLIGHT,
            _uboMemPool[0].size());
    return idx;
}

void ResourceManager::uboPoolFree(int32_t blockIndex) {
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) {
        if (blockIndex < 0 || blockIndex >= static_cast<int32_t>(_uboMemPool[f].size())) return;
        auto& block = _uboMemPool[f][blockIndex];
        if (block.refCount > 0) block.refCount--;
        if (block.refCount == 0) {
            block.offset = 0;  // reset for reuse
        }
    }
}

void ResourceManager::cleanupUBOPool() {
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) {
        for (auto& block : _uboMemPool[f]) {
            if (block.mapped) vkUnmapMemory(_ctx->device, block.memory);
            if (block.buffer != VK_NULL_HANDLE) JR_vkDestroyBuffer(_ctx->device, block.buffer, nullptr);
            if (block.memory != VK_NULL_HANDLE) vkFreeMemory(_ctx->device, block.memory, nullptr);
        }
        _uboMemPool[f].clear();
    }
}

// ---------------------------------------------------------------------------
// Buffer CRUD
// ---------------------------------------------------------------------------

// VQUANT (2026-09-22): THE upload chokepoint for rigged vertex data. `data` is always the
// decoded 84 B SkinnedPBRVertex record; what lands in GPU memory is this process's skinned
// GPU record (skin_vertex_gpu.h), packed straight into the upload destination by
// packSkinnedVerticesForGpu in place of the memcpy -- once per upload, never per frame.
BufferHandle ResourceManager::createSkinnedBuffer(uint32_t count, const SkinnedPBRVertex* data) {
    if (!data || count == 0) return INVALID_BUFFER;
    if (skinPos16Enabled()) {   // opt-in 80 B position16 record; forces the legacy base format
        SkinPositionRecord bounds{};
        std::vector<SkinnedPBRVertex16> packed;
        BufferHandle h;
        uint32_t bytes;
        if (!skinPos16Pack(data,count,bounds,packed)) {
            bytes=count*uint32_t(sizeof(SkinnedPBRVertex));
            h=createBuffer(BufferType::Vertex,bytes,data);
        } else {
            bytes=count*uint32_t(sizeof(SkinnedPBRVertex16));
            h=createBuffer(BufferType::Vertex,bytes,packed.data());
            if(h!=INVALID_BUFFER){skinPosition16.retain(data,count,bounds);getBuffer(h)->position16=bounds;}
        }
        if(h!=INVALID_BUFFER) skinVqNoteLive(h,count,bytes);
        return h;
    }
    const uint64_t bytes64 = uint64_t(count) * skinnedGpuStride();
    if (bytes64 > UINT32_MAX) return INVALID_BUFFER;
    struct Ctx { const SkinnedPBRVertex* src; uint32_t count; uint64_t ns; } ctx{data, count, 0};
    const BufferFill fill{[](void* dst, const void* c, uint32_t) {
        auto* x = static_cast<Ctx*>(const_cast<void*>(c));
        const auto t0 = std::chrono::steady_clock::now();
        packSkinnedVerticesForGpu(x->src, x->count, dst);
        x->ns += uint64_t(std::chrono::duration_cast<std::chrono::nanoseconds>(
            std::chrono::steady_clock::now() - t0).count());
    }, &ctx};
    const BufferHandle h = createBufferFilled(BufferType::Vertex, uint32_t(bytes64), data, &fill);
    if (h != INVALID_BUFFER) {
        skinVqNoteLive(h, count, uint32_t(bytes64));
        skinVqPackNs.fetch_add(ctx.ns, std::memory_order_relaxed);
        if (skinVqProbeEnabled()) {   // diagnostic twin: the legacy records, CPU side
            auto twin = std::make_shared<const std::vector<SkinnedPBRVertex>>(data, data + count);
            std::lock_guard<std::mutex> lock(_skinVqTwinMutex);
            _skinVqTwins[h] = std::move(twin);
        }
    }
    return h;
}

BufferHandle ResourceManager::createSkinnedBufferPacked(uint32_t count, const void* records) {
    if (!records || count == 0 || skinPos16Enabled()) return INVALID_BUFFER;
    const uint64_t bytes64 = uint64_t(count) * skinnedGpuStride();
    if (bytes64 > UINT32_MAX) return INVALID_BUFFER;
    const BufferHandle h = createBuffer(BufferType::Vertex, uint32_t(bytes64), records);
    if (h != INVALID_BUFFER) { skinVqNoteLive(h, count, uint32_t(bytes64)); skinVqPrepackedBuffers.fetch_add(1, std::memory_order_relaxed); }
    return h;
}

ResourceManager::SkinVqTwin ResourceManager::skinVqTwin(BufferHandle h) {
    std::lock_guard<std::mutex> lock(_skinVqTwinMutex);
    auto it = _skinVqTwins.find(h);
    return it == _skinVqTwins.end() ? SkinVqTwin{} : it->second;
}

void ResourceManager::skinVqShareTwin(BufferHandle from, BufferHandle to) {
    if (!skinVqProbeEnabled()) return;
    std::lock_guard<std::mutex> lock(_skinVqTwinMutex);
    auto it = _skinVqTwins.find(from);
    if (it != _skinVqTwins.end()) _skinVqTwins[to] = it->second;
}

void ResourceManager::skinVqNoteLive(BufferHandle h, uint32_t verts, uint32_t bytes) {
    auto* b = _bufferPool.get(h);
    if (!b || verts == 0 || b->skinnedVerts != 0) return;
    b->skinnedVerts = verts;
    skinVqLiveBuffers.fetch_add(1, std::memory_order_relaxed);
    skinVqLiveVerts.fetch_add(verts, std::memory_order_relaxed);
    skinVqLiveBytes.fetch_add(bytes, std::memory_order_relaxed);
    skinVqCreatedBuffers.fetch_add(1, std::memory_order_relaxed);
    skinVqCreatedVerts.fetch_add(verts, std::memory_order_relaxed);
}

BufferHandle ResourceManager::createBuffer(BufferType type, uint32_t size, const void* data) {
    return createBufferFilled(type, size, data, nullptr);
}

BufferHandle ResourceManager::createBufferFilled(BufferType type, uint32_t size, const void* data,
                                                 const BufferFill* fill) {
    // VQUANT: every upload write below goes through this; plain callers keep memcpy.
    const auto writeUpload = [&](void* dst) {
        if (fill) fill->write(dst, fill->ctx, size); else memcpy(dst, data, size);
    };
    // Try atlas suballocation first — all atlas-backed draws share one VkBuffer,
    // enabling massive draw call reduction via multi-draw indirect grouping.
    AtlasBuffer& atlas = (type == BufferType::Vertex) ? _vertexAtlas : _indexAtlas;
    const char* const atlasName = (type == BufferType::Vertex) ? "Vertex" : "Index";

    // ATLAS RAILS (2026-08-04): the device atlas declining an allocation is not by
    // itself a user-visible event — three different things can happen next, and only
    // this function knows which. Latch the refusal here and name the absorbing tier at
    // whichever exit we reach. See atlasFullWitness.
    bool atlasRefused = false;
    uint32_t refusedClass = 0;
    if (size > 0) {
        while (refusedClass + 1 < ATLAS_NUM_CLASSES &&
               atlas.classes[refusedClass].maxBytes < size) ++refusedClass;
    }
    // A mesh bigger than the entire atlas never even reaches the allocator. That is a
    // different failure (and the one a synthetic low-ceiling run hits first), so say so
    // rather than letting it look like exhaustion.
    if (atlas.buffer != VK_NULL_HANDLE && size > atlas.capacity) {
        atlasRefused = true;
        atlasFullWitness(atlas, atlasName, refusedClass, size,
                         "nothing in the atlas — the allocation is LARGER THAN THE WHOLE "
                         "ATLAS (capacity exceeded outright, not exhaustion)");
    }

    if (atlas.buffer != VK_NULL_HANDLE && size > 0 && size <= atlas.capacity) {
        // R3 (2026-07-06): slotSize receives the bucket-ROUNDED reservation (== size when
        // OPENGIRL_ATLAS_BUCKET=0). frees (below + destroyBuffer) use slotSize so the whole
        // slot is returned; the staging alloc / memcpy / pending-copy keep the RAW `size`.
        uint32_t slotSize = size;
        const double _mcSubA = mcpNowMs();   // R47 instrument: atlas suballoc span
        uint32_t offset = atlasSuballocate(atlas, size, /*fromReserve=*/false, &slotSize);
        g_meshCreateProfile.suballocMs += mcpNowMs() - _mcSubA;
        if (offset != UINT32_MAX) {
            // Atlas suballocation succeeded
            BufferHandle handle = _bufferPool.allocate();
            auto* buf = _bufferPool.get(handle);
            if (!buf) return INVALID_BUFFER;
            _bufferAllocCount++;

            buf->buffer = atlas.buffer;         // shared atlas VkBuffer
            buf->memory = VK_NULL_HANDLE;       // atlas-managed
            buf->size = size;                   // RAW data bytes (staging/memcpy/tier-copy)
            buf->slotSize = slotSize;           // rounded reservation (atlasFree/carve span)
            buf->poolBlockIndex = -1;           // not in buffer mem pool
            buf->atlasOffset = offset;
            buf->isAtlasSuballoc = true;

            // Queue staging copy — render thread flushes in processPendingAtlasCopies
            if (data) {
                VkBuffer staging;
                VkDeviceMemory stagingMem;
                uint32_t stagingCap = 0;
                bool wasPooled = false;
                // BUG-1 graceful (BoxName-hardening): the atlas region is ALREADY reserved
                // (atlasSuballocate above) and the handle allocated. If the staging buffer
                // OOMs we MUST fully unwind (atlasFree the reserved region + free the handle +
                // dec alloc-count) and return a LITERAL INVALID_BUFFER -- otherwise the handle
                // would reference an atlas region whose data is never copied (staging push
                // skipped) = silent garbage geometry, strictly worse than the abort. Flag off
                // => VK_CHECK aborts, byte-identical to the prior createVkBuffer.
                // R47 Fix B: acquire from the fenced staging pool (recycle-after-wait-idle),
                // paying vkAllocateMemory only on a pool MISS. On a HIT sres is always
                // VK_SUCCESS (only a fresh alloc can OOM), so the unwind below is unchanged.
                const double _mcAllocA = mcpNowMs();   // R47 instrument: staging acquire span
                VkResult sres = meshStagingAcquire(size, staging, stagingMem, stagingCap, wasPooled);
                g_meshCreateProfile.allocMs += mcpNowMs() - _mcAllocA;
                if (wasPooled) g_meshCreateProfile.poolHits++; else g_meshCreateProfile.allocCalls++;
                if (size > g_meshCreateProfile.bytes) g_meshCreateProfile.bytes = size;
                if (sres != VK_SUCCESS) {
                    if (!gracefulBufferAlloc()) { VK_CHECK(sres); }
                    atlasFree(atlas, offset, slotSize);   // R3: free the ROUNDED slot, not raw
                    _bufferPool.free(handle);
                    if (_bufferAllocCount > 0) _bufferAllocCount--;
                    return INVALID_BUFFER;
                }
                const double _mcCopyA = mcpNowMs();    // R47 instrument: map + memcpy + unmap span
                void* mapped;
                VkResult mr = vkMapMemory(_ctx->device, stagingMem, 0, size, 0, &mapped);
                if (mr != VK_SUCCESS) {
                    if (!gracefulBufferAlloc() || !resIsOOM(mr)) { VK_CHECK(mr); }
                    // Map failed (OOM class): destroy this buffer directly (release host
                    // memory under pressure) rather than returning it to the pool.
                    JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
                    vkFreeMemory(_ctx->device, stagingMem, nullptr);
                    atlasFree(atlas, offset, slotSize);   // R3: free the ROUNDED slot, not raw
                    _bufferPool.free(handle);
                    if (_bufferAllocCount > 0) _bufferAllocCount--;
                    return INVALID_BUFFER;
                }
                writeUpload(mapped);
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::objectGeometryWrite(handle,static_cast<uint64_t>(type),jr::bits(staging),jr::bits(atlas.buffer),0,offset,size,mapped,true));
#endif
                vkUnmapMemory(_ctx->device, stagingMem);
                g_meshCreateProfile.mapCopyMs += mcpNowMs() - _mcCopyA;

                // [ENGTHR-WAIT] 2026-12-13: time the acquire; print after the lock is released.
                double _ewAtlasMs = 0.0;
                {
                    const double _ewMx = mcpNowMs();
                    std::lock_guard<std::mutex> lock(_pendingAtlasMutex);
                    _ewAtlasMs = mcpNowMs() - _ewMx;
                    _pendingAtlasCopies.push_back({staging, stagingMem, handle,
                                                   atlas.buffer, offset, size, stagingCap});
                }
                engthrWaitNote("pendingAtlasMutex", "createBuffer", _ewAtlasMs);
            }

            return handle;
        }
        // Atlas full — fall through to individual allocation
        atlasRefused = true;   // ATLAS RAILS: the tier is named at the exits below
    }

    // ------------------------------------------------------------------
    // Leak-fix (2026-06-25) Step 1 — (A) host-atlas spill.
    // Device atlas full ⇒ try the BOUNDED host atlas before the unbounded bump
    // pool. The host atlas is HOST_VISIBLE + persistently mapped ⇒ direct
    // memcpy, no staging buffer, no render-thread copy queue (unlike the device
    // atlas, which is DEVICE_LOCAL and needs the staging path above). A host-
    // -backed suballoc is isAtlasSuballoc=true ⇒ it frees per-mesh via
    // destroyBuffer→hostAtlasFree (the existing dispatch keys on
    // buf->buffer == _hostVertexAtlas.buffer) AND is evictable via
    // evictWarmOldest. This converts the previously-unbounded spill into a
    // bounded, free-listed, LRU-evictable second tier. Default ON, opt-out
    // OPENGIRL_HOST_SPILL=0.
    if (spillToHostAtlas() && size > 0) {
        HostAtlasBuffer& hatlas = (type == BufferType::Vertex) ? _hostVertexAtlas : _hostIndexAtlas;
        // Idempotent first-spill materialization (double-checked-lock on
        // atlas.mutex). Same Vulkan-resource-creation context as the bump
        // pool's poolAllocate (under g_engineResourceMutex, possibly off the
        // render thread) — an established, shipped pattern; no lock-order cycle
        // (createBuffer holds g_engineResourceMutex then takes atlas.mutex;
        // nothing takes them in reverse).
        hostAtlasEnsureMaterialized(hatlas);
        if (hatlas.buffer != VK_NULL_HANDLE && size <= hatlas.capacity) {
            uint32_t hoff = hostAtlasSuballocate(hatlas, size);  // UINT32_MAX when full (bounded)
            if (hoff != UINT32_MAX) {
                BufferHandle hHandle = _bufferPool.allocate();
                auto* hbuf = _bufferPool.get(hHandle);
                if (!hbuf) {
                    // Pool exhausted — return the just-taken host region and fall
                    // through to the bump-pool path below (no leak).
                    hostAtlasFree(hatlas, hoff, size);
                } else {
                    _bufferAllocCount++;
                    hbuf->buffer         = hatlas.buffer;   // shared host-atlas VkBuffer
                    hbuf->memory         = VK_NULL_HANDLE;  // atlas-managed
                    hbuf->size           = size;
                    hbuf->slotSize       = size;            // R3: host spill is NOT bucket-rounded
                    hbuf->poolBlockIndex = -1;              // NOT in bump pool
                    hbuf->atlasOffset    = hoff;
                    hbuf->isAtlasSuballoc = true;           // ⇒ destroyBuffer routes to hostAtlasFree
                    if (data) {
                        // Direct write — host memory is HOST_VISIBLE|HOST_COHERENT
                        // and persistently mapped (same memory class as the bump
                        // pool's mapped memcpy). The suballoc is brand-new +
                        // unreferenced by any draw, so this write before the handle
                        // is returned cannot race the GPU. Coherent ⇒ no flush.
                        writeUpload(static_cast<uint8_t*>(hatlas.mapped) + hoff);
#ifdef JOINT_NATIVE_RECORDER
                        JR_HOOK(jr::objectGeometryWrite(hHandle,static_cast<uint64_t>(type),jr::bits(hatlas.buffer),jr::bits(hatlas.buffer),hoff,hoff,size,static_cast<uint8_t*>(hatlas.mapped)+hoff,false));
#endif
                    }
                    _hostSpillBytes += size;                // Step 3 telemetry
                    if (atlasRefused)   // ATLAS RAILS
                        atlasFullWitness(atlas, atlasName, refusedClass, size,
                                         "HOST-ATLAS spill (bounded + LRU-evictable; "
                                         "geometry intact, reads cross PCIe)");
                    return hHandle;
                }
            }
            // host atlas full → fall through to the bump pool (now capped, Step 2)
        }
    }

    // Individual allocation path (legacy — used when atlas is full or unavailable)
    BufferHandle handle = _bufferPool.allocate();
    auto* buf = _bufferPool.get(handle);
    if (!buf) {
        // ATLAS RAILS: THIS is the black shard. Nothing absorbed the geometry, the
        // caller gets INVALID_BUFFER, and until now the only trace was a mesh that
        // never appeared. Say it out loud.
        if (atlasRefused)
            atlasFullWitness(atlas, atlasName, refusedClass, size,
                             "NOTHING — buffer-handle pool exhausted. GEOMETRY DROPPED "
                             "(this is the black-shard failure mode)");
        return INVALID_BUFFER;
    }
    _bufferAllocCount++;

    VkBufferUsageFlags usage = (type == BufferType::Vertex)
        ? VK_BUFFER_USAGE_VERTEX_BUFFER_BIT
        : VK_BUFFER_USAGE_INDEX_BUFFER_BIT;

    // Create VkBuffer object (cheap — no memory allocation)
    VkBufferCreateInfo bci = {};
    bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bci.size = size;
    bci.usage = usage;
    bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    VK_CHECK(JR_vkCreateBuffer(_ctx->device, &bci, nullptr, &buf->buffer));

    // Query alignment requirement
    VkMemoryRequirements reqs;
    vkGetBufferMemoryRequirements(_ctx->device, buf->buffer, &reqs);

    // Sub-allocate from memory pool (one vkAllocateMemory per 32MB block)
    uint32_t poolOffset = 0;
    buf->poolBlockIndex = poolAllocate(static_cast<uint32_t>(reqs.size),
                                        static_cast<uint32_t>(reqs.alignment), poolOffset);
    // BUG-1 graceful (BoxName-hardening): poolAllocate returns -1 on an OOM-class failure
    // (graceful flag on). Unwind the VkBuffer created above + the handle and return a
    // LITERAL INVALID_BUFFER -- never a live handle to an unbound buffer (the draw path's
    // getBuffer would then bind VK_NULL_HANDLE = the crash we are avoiding). Mirrors
    // destroyBuffer's individual-path cleanup.
    if (buf->poolBlockIndex < 0) {
        JR_vkDestroyBuffer(_ctx->device, buf->buffer, nullptr);
        buf->buffer = VK_NULL_HANDLE;
        _bufferPool.free(handle);
        if (_bufferAllocCount > 0) _bufferAllocCount--;
        // ATLAS RAILS: the second black-shard exit — device memory itself ran out
        // after the atlas had already refused. Loudest case on the list.
        if (atlasRefused)
            atlasFullWitness(atlas, atlasName, refusedClass, size,
                             "NOTHING — the device bump pool is out of memory too. "
                             "GEOMETRY DROPPED (black-shard failure mode, under genuine "
                             "VRAM exhaustion)");
        return INVALID_BUFFER;
    }
    buf->memory = VK_NULL_HANDLE;  // pool-managed, not individually freed
    buf->size = size;
    buf->slotSize = size;          // R3: bump-pool buffer (not an atlas suballoc); slotSize unused

    auto& block = _bufferMemPool[buf->poolBlockIndex];
    VK_CHECK(vkBindBufferMemory(_ctx->device, buf->buffer, block.memory, poolOffset));

    // Copy data directly into persistently mapped pool memory (no map/unmap overhead)
    if (data) {
        uint8_t* dst = static_cast<uint8_t*>(block.mapped) + poolOffset;
        writeUpload(dst);
#ifdef JOINT_NATIVE_RECORDER
        JR_HOOK(jr::objectGeometryWrite(handle,static_cast<uint64_t>(type),jr::bits(buf->buffer),jr::bits(buf->buffer),0,0,size,dst,false));
#endif
    }

    // ATLAS RAILS: geometry survives, but it now lives in a 32MB-block DEVICE bump
    // pool OUTSIDE the atlas. Two consequences the reader needs: the headroom was not
    // saved, it MOVED (still device memory, just billed to a different row of the
    // [VRAM-LEDGER]), and this buffer can no longer be batched into the atlas's
    // multi-draw-indirect groups, so it costs its own draw call.
    if (atlasRefused)
        atlasFullWitness(atlas, atlasName, refusedClass, size,
                         "DEVICE BUMP POOL, outside the atlas (geometry intact; VRAM not "
                         "saved — it moved; loses atlas draw-call batching)");

    return handle;
}

bool ResourceManager::pinShadowBuffer(BufferHandle h) {
    auto* b=_bufferPool.get(h);
    if (!b || b->shadowOwner.destroyPending || b->shadowOwner.pins == UINT32_MAX) return false;
    return b->shadowOwner.pin();
}
void ResourceManager::unpinShadowBuffer(BufferHandle h) {
    auto* b=_bufferPool.get(h);
    if (!b) return;
    bool idle=false;
    if (b->shadowOwner.release(idle)) { destroyBuffer(h);
    }
}
void ResourceManager::destroyBuffer(BufferHandle handle) {
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(auto* b=_bufferPool.get(handle);if(b){auto r=jr::record(40);r.data[0]=2;r.data[1]=20;r.data[2]=handle;r.data[3]=jr::bits(b->buffer);r.data[4]=b->atlasOffset;r.data[5]=b->size;jr::emit(r);});
#endif
    // Don't destroy the atlas handle entries themselves
    if (handle == _vertexAtlasHandle || handle == _indexAtlasHandle) return;

    auto* buf = _bufferPool.get(handle);
    if (!buf) return;
    if (buf->shadowOwner.requestDestroy(false)) { _shadowResourceRevision.fetch_add(1,std::memory_order_release); return; }
    // VQUANT live ledger: AFTER the shadow-owner deferral, so a deferred destroy (re-entered from
    // unpinShadowBuffer) is counted once, at the real release.
    if (buf->skinnedVerts) {
        skinVqLiveBuffers.fetch_sub(1, std::memory_order_relaxed);
        skinVqLiveVerts.fetch_sub(buf->skinnedVerts, std::memory_order_relaxed);
        skinVqLiveBytes.fetch_sub(buf->size, std::memory_order_relaxed);
        if (skinVqProbeEnabled()) { std::lock_guard<std::mutex> lock(_skinVqTwinMutex); _skinVqTwins.erase(handle); }
    }
    // [JSSBO-CD] a real release (after the shadow-owner deferral) bumps bufferLayoutGen AFTER the free, on both paths
    // below: a replay must never reuse addressing cached for a handle that is now dead, even if an upstream bug left
    // it in the feed. Frees trail the feed change by the FIF deferral, so this costs at most one extra full-path
    // frame per release burst (the witness leg reports the bump rate).
    if (buf->isAtlasSuballoc) {
        // Phase A C3: caller paths (vb_manager 3-frame ring + mesh_cache
        // 2-frame deferred queue) both FIF-defer before reaching destroyBuffer,
        // so the BufferHandle's last GPU read is past. Reclaim the pool slot
        // alongside the atlas region — was leaked under the prior "keep handle
        // alive" comment, which over-conservatively retained the slot for the
        // entire session and exhausted _bufferPool on long-running sessions.
        // Session-42 TAM Warm-tier S3.5: extended to release host-atlas slots
        // back to hostAtlasFree when the suballoc came from the Warm-tier
        // host atlas. Identification by VkBuffer-pointer compare (matches the
        // existing pattern for device-atlas vs index-atlas).
        // R3 (2026-07-06): free the reserved SLOT size (== size unless bucket-rounded),
        // else the rounded slot under-frees by (slotSize-size) and orphans/corrupts the
        // free-list. slotSize is set at every atlas-suballoc creation site.
        if (buf->buffer == _vertexAtlas.buffer)          atlasFree(_vertexAtlas,           buf->atlasOffset, buf->slotSize);
        else if (buf->buffer == _indexAtlas.buffer)      atlasFree(_indexAtlas,            buf->atlasOffset, buf->slotSize);
        else if (buf->buffer == _hostVertexAtlas.buffer) hostAtlasFree(_hostVertexAtlas,  buf->atlasOffset, buf->slotSize);
        else if (buf->buffer == _hostIndexAtlas.buffer)  hostAtlasFree(_hostIndexAtlas,   buf->atlasOffset, buf->slotSize);
        _bufferPool.free(handle);
        bumpBufferLayoutGen();   // [JSSBO-CD] after the free
        if (_bufferAllocCount > 0) _bufferAllocCount--;
        return;
    }

    JR_vkDestroyBuffer(_ctx->device, buf->buffer, nullptr);
    if (buf->poolBlockIndex >= 0) {
        poolFree(buf->poolBlockIndex);
    } else {
        if (buf->memory != VK_NULL_HANDLE)
            vkFreeMemory(_ctx->device, buf->memory, nullptr);
    }

    _bufferPool.free(handle);
    bumpBufferLayoutGen();   // [JSSBO-CD] after the free
    if (_bufferAllocCount > 0) _bufferAllocCount--;
}

// ---------------------------------------------------------------------------
// Session-42 TAM Warm-tier S3.5: tier-transition slot allocator.
//
// Allocates a fresh atlas suballoc slot in either the device atlas (Hot-tier
// destination, useHostAtlas=false) or the host atlas (Warm-tier destination,
// useHostAtlas=true). Mirrors the atlas-suballoc-success path in createBuffer
// but does NOT enqueue a staging copy — caller is VulkanEngine::tierProcessTransitions (records the
// device↔host copy); after its fence, mesh_cache_drain_pending_tier_finalize_impl points the mesh at this
// NEW handle (a handle swap, never an in-place InternalBuffer rewrite) and FIF-defers destroyBuffer of the
// old slot, which bumps bufferLayoutGen(). [JSSBO-CD] any in-place change to a LIVE handle's addressing
// (buffer, atlasOffset, isAtlasSuballoc, position16) must call bumpBufferLayoutGen() (stale replay otherwise).
//
// Returns INVALID_BUFFER on full atlas / pool-exhausted / size-overcap. Caller
// must check + bail (the tier-transition is rejected for that mesh; entry
// keeps its current state with no copy fired).
// ---------------------------------------------------------------------------
BufferHandle ResourceManager::allocAtlasSlotForTier(BufferType type, uint32_t size, bool useHostAtlas) {
    if (size == 0) return INVALID_BUFFER;

    if (useHostAtlas) {
        HostAtlasBuffer& hatlas = (type == BufferType::Vertex) ? _hostVertexAtlas : _hostIndexAtlas;
        /* Session-43 TAM α-deep Item 1 fix-up (S2 cohort 1 finding): trigger
         * lazy materialization before the VK_NULL_HANDLE check. The deferred-
         * init atlas has buffer=VK_NULL_HANDLE pre-first-suballoc, which
         * pre-empts the suballoc path and starves every demote attempt
         * (S2-cohort-1 evidence: demoteDone=0, demoteStarved=19,305,986 over
         * 30 min). ensure_materialized is idempotent + thread-safe via
         * double-checked-lock; subsequent calls are a single atomic load. */
        hostAtlasEnsureMaterialized(hatlas);
        if (hatlas.buffer == VK_NULL_HANDLE || size > hatlas.capacity) return INVALID_BUFFER;
        uint32_t offset = hostAtlasSuballocate(hatlas, size);
        if (offset == UINT32_MAX) return INVALID_BUFFER;

        BufferHandle handle = _bufferPool.allocate();
        auto* buf = _bufferPool.get(handle);
        if (!buf) {
            hostAtlasFree(hatlas, offset, size);
            return INVALID_BUFFER;
        }
        _bufferAllocCount++;

        buf->buffer = hatlas.buffer;
        buf->memory = VK_NULL_HANDLE;
        buf->size = size;
        buf->slotSize = size;   // R3: tier path is NOT bucket-rounded (out of scope) => byte-identical
        buf->poolBlockIndex = -1;
        buf->atlasOffset = offset;
        buf->isAtlasSuballoc = true;
        return handle;
    }

    AtlasBuffer& atlas = (type == BufferType::Vertex) ? _vertexAtlas : _indexAtlas;
    if (atlas.buffer == VK_NULL_HANDLE || size > atlas.capacity) return INVALID_BUFFER;
    // COMMIT-2: this is the PROMOTE path (device atlas, useHostAtlas=false). Try the
    // NORMAL region first; if it's full, retry into the promote RESERVE so a turn-
    // back re-promote into a 95%-full atlas isn't starved waiting on the just-freed
    // (FIF-deferred) normal slot. Cold-load createBuffer never does this retry, so
    // the reserve is promote-only. (Reserve disabled => the retry returns UINT32_MAX
    // immediately => identical to commit-1's single-attempt behavior.)
    uint32_t offset = atlasSuballocate(atlas, size, /*fromReserve=*/false);
    if (offset == UINT32_MAX) {
        offset = atlasSuballocate(atlas, size, /*fromReserve=*/true);
        if (offset != UINT32_MAX) {
            g_tier_reserve_hits.fetch_add(1, std::memory_order_relaxed);
        }
    }
    if (offset == UINT32_MAX) return INVALID_BUFFER;

    BufferHandle handle = _bufferPool.allocate();
    auto* buf = _bufferPool.get(handle);
    if (!buf) {
        atlasFree(atlas, offset, size);
        return INVALID_BUFFER;
    }
    _bufferAllocCount++;

    buf->buffer = atlas.buffer;
    buf->memory = VK_NULL_HANDLE;
    buf->size = size;
    buf->slotSize = size;   // R3: tier path is NOT bucket-rounded (out of scope) => byte-identical
    buf->poolBlockIndex = -1;
    buf->atlasOffset = offset;
    buf->isAtlasSuballoc = true;
    return handle;
}

// ---------------------------------------------------------------------------
// Texture CRUD
// ---------------------------------------------------------------------------


// One lifetime/allocation owns both immutable roles. Distinct image formats
// make filtering semantics explicit; no reinterpretation of color mips.
bool ResourceManager::allocateTextureRoles(InternalTexture* tex, VkImageCreateInfo ci, bool companion,
                                           bool numericOnly) {
    const bool bc7Role = ci.format == VK_FORMAT_BC7_SRGB_BLOCK || ci.format == VK_FORMAT_BC7_UNORM_BLOCK;
    const VkFormat dataFormat = bc7Role ? VK_FORMAT_BC7_UNORM_BLOCK : VK_FORMAT_R8G8B8A8_UNORM;
    if (ci.format != VK_FORMAT_BC7_SRGB_BLOCK &&
        ci.format != VK_FORMAT_R8G8B8A8_SRGB &&
        ci.format != VK_FORMAT_R8G8B8A8_UNORM &&
        !(numericOnly && ci.format == VK_FORMAT_BC7_UNORM_BLOCK)) return false;
    // RICH2 MAT1: a numeric-only texture is ONE image in the numeric format. MUTABLE
    // lets the colour view alias it (same block/texel class) instead of a second copy.
    tex->numericOnly = numericOnly;
    if (numericOnly) { ci.format = dataFormat; ci.flags |= VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT; companion = false; }
    if (vkCreateImage(_ctx->device,&ci,nullptr,&tex->image)!=VK_SUCCESS) { tex->numericOnly = false; return false; }
    VkMemoryRequirements a{},b{};
    vkGetImageMemoryRequirements(_ctx->device,tex->image,&a);
    const bool distinct=companion && ci.format!=dataFormat;
    if (distinct) {
        ci.format=dataFormat;
        if(vkCreateImage(_ctx->device,&ci,nullptr,&tex->dataImage)!=VK_SUCCESS) {
            JR_vkDestroyImage(_ctx->device,tex->image,nullptr);tex->image=VK_NULL_HANDLE;return false;
        }
        vkGetImageMemoryRequirements(_ctx->device,tex->dataImage,&b);
        if (a.memoryTypeBits!=b.memoryTypeBits) {
            JR_vkDestroyImage(_ctx->device,tex->dataImage,nullptr);
            JR_vkDestroyImage(_ctx->device,tex->image,nullptr);
            tex->image=tex->dataImage=VK_NULL_HANDLE;return false;
        }
    }
    const VkDeviceSize alignment=std::max(a.alignment,b.alignment);
    const VkDeviceSize dataOffset=distinct ? (a.size+alignment-1)/alignment*alignment : 0;
    const VkDeviceSize bytes=distinct ? dataOffset+b.size : a.size;
    VkDeviceSize offset=0;
    const int block=imagePoolAllocate(bytes,alignment,offset);
    if(block<0) {
        if(tex->dataImage)JR_vkDestroyImage(_ctx->device,tex->dataImage,nullptr);
        JR_vkDestroyImage(_ctx->device,tex->image,nullptr);
        tex->image=tex->dataImage=VK_NULL_HANDLE;return false;
    }
    auto memory=_imageMemPool[block].memory;
    bool ok=vkBindImageMemory(_ctx->device,tex->image,memory,offset)==VK_SUCCESS;
    if(ok && distinct)ok=vkBindImageMemory(_ctx->device,tex->dataImage,memory,offset+dataOffset)==VK_SUCCESS;
    if(!ok) {
        if(tex->dataImage)JR_vkDestroyImage(_ctx->device,tex->dataImage,nullptr);
        JR_vkDestroyImage(_ctx->device,tex->image,nullptr);
        imagePoolFree(block,offset,bytes);tex->image=tex->dataImage=VK_NULL_HANDLE;return false;
    }
    tex->imagePoolBlockIndex=block;tex->imagePoolOffset=offset;tex->imagePoolSize=bytes;
    tex->memory=VK_NULL_HANDLE;
    return true;
}
void ResourceManager::releaseTextureRoles(InternalTexture& tex) {
    if(tex.dataView && tex.dataView!=tex.view)JR_vkDestroyImageView(_ctx->device,tex.dataView,nullptr);
    if(tex.view)JR_vkDestroyImageView(_ctx->device,tex.view,nullptr);
    if(tex.dataImage)JR_vkDestroyImage(_ctx->device,tex.dataImage,nullptr);
    if(tex.image)JR_vkDestroyImage(_ctx->device,tex.image,nullptr);
    if(tex.imagePoolBlockIndex>=0)imagePoolFree(tex.imagePoolBlockIndex,tex.imagePoolOffset,tex.imagePoolSize);
    else if(tex.memory)vkFreeMemory(_ctx->device,tex.memory,nullptr);
    tex.image=tex.dataImage=VK_NULL_HANDLE;tex.view=tex.dataView=VK_NULL_HANDLE;
    tex.imagePoolBlockIndex=-1;tex.imagePoolSize=0;tex.memory=VK_NULL_HANDLE;
}
TextureHandle ResourceManager::createTexture(uint32_t width, uint32_t height, const void* rgbaPixels, VkFormat format, const void* linearPixels) {
    TextureHandle handle = _texturePool.allocate();
    _reflectionRevision.fetch_add(1,std::memory_order_release);
    auto* tex = _texturePool.get(handle);
    if (!tex) return INVALID_TEXTURE;
    _textureAllocCount++;
    _textureCreateCumulative.fetch_add(1, std::memory_order_relaxed);

    tex->width = width;
    tex->height = height;

    // Calculate full mip chain for proper minification filtering
    uint32_t mipLevels = static_cast<uint32_t>(std::floor(std::log2(std::max(width, height)))) + 1;
    tex->mipLevels = mipLevels;
    fprintf(stdout, "[MIP] createTexture %dx%d mipLevels=%d\n", width, height, mipLevels);
    fflush(stdout);

    VkDeviceSize imageSize = static_cast<VkDeviceSize>(width) * height * 4;
    const bool distinct = format == VK_FORMAT_R8G8B8A8_SRGB;
    const bool separatePixels = distinct && linearPixels;

    // Staging buffer
    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx->createVkBuffer(imageSize * (separatePixels ? 2 : 1), VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                   VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                   staging, stagingMem);
    void* mapped;
    VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, imageSize * (separatePixels ? 2 : 1), 0, &mapped));
    memcpy(mapped, rgbaPixels, static_cast<size_t>(imageSize));
    if(separatePixels)memcpy(static_cast<uint8_t*>(mapped)+imageSize,linearPixels,static_cast<size_t>(imageSize));
    vkUnmapMemory(_ctx->device, stagingMem);

    // S54: Create device-local image (SRGB for world textures; UNORM for
    // UI-drawn textures — the ImGui pass renders via a UNORM view, so UI images
    // must NOT sample-decode or they display too dark) with full mip chain.
    // TRANSFER_SRC needed for vkCmdBlitImage mipmap generation
    {
        VkImageCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        ci.imageType = VK_IMAGE_TYPE_2D;
        ci.extent = {width, height, 1};
        ci.mipLevels = mipLevels;
        ci.arrayLayers = 1;
        ci.format = format;
        ci.tiling = VK_IMAGE_TILING_OPTIMAL;
        ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        ci.usage = VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_SAMPLED_BIT;
        ci.samples = VK_SAMPLE_COUNT_1_BIT;
        ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
        if(!allocateTextureRoles(tex,ci)) {
            JR_vkDestroyBuffer(_ctx->device,staging,nullptr);vkFreeMemory(_ctx->device,stagingMem,nullptr);
            _texturePool.free(handle);if(_textureAllocCount)--_textureAllocCount;
            return INVALID_TEXTURE;
        }
    }

    // Upload base mip and generate mip chain in a single command buffer
    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();

    for(unsigned role=0;role<(distinct?2u:1u);++role) {
    const VkImage roleImage=role ? tex->dataImage : tex->image;
    // Transition ALL mip levels to TRANSFER_DST
    {
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.image = roleImage;
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.baseMipLevel = 0;
        barrier.subresourceRange.levelCount = mipLevels;
        barrier.subresourceRange.baseArrayLayer = 0;
        barrier.subresourceRange.layerCount = 1;
        barrier.srcAccessMask = 0;
        barrier.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0,
            0, nullptr, 0, nullptr, 1, &barrier);
    }

    // Copy staging buffer to mip level 0
    VkBufferImageCopy region = {};
    region.bufferOffset=(role && separatePixels) ? imageSize : 0;
    region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    region.imageSubresource.layerCount = 1;
    region.imageExtent = {width, height, 1};
    vkCmdCopyBufferToImage(cmd, staging, roleImage,
                            VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);

    // Generate mipmaps via blit chain
    int32_t mipWidth = static_cast<int32_t>(width);
    int32_t mipHeight = static_cast<int32_t>(height);

    for (uint32_t mip = 1; mip < mipLevels; mip++) {
        // Transition mip-1 from TRANSFER_DST → TRANSFER_SRC
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.image = roleImage;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.baseMipLevel = mip - 1;
        barrier.subresourceRange.levelCount = 1;
        barrier.subresourceRange.baseArrayLayer = 0;
        barrier.subresourceRange.layerCount = 1;
        barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0,
            0, nullptr, 0, nullptr, 1, &barrier);

        // Blit mip-1 → mip (half size)
        int32_t nextWidth = mipWidth > 1 ? mipWidth / 2 : 1;
        int32_t nextHeight = mipHeight > 1 ? mipHeight / 2 : 1;

        VkImageBlit blit = {};
        blit.srcOffsets[0] = {0, 0, 0};
        blit.srcOffsets[1] = {mipWidth, mipHeight, 1};
        blit.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        blit.srcSubresource.mipLevel = mip - 1;
        blit.srcSubresource.baseArrayLayer = 0;
        blit.srcSubresource.layerCount = 1;
        blit.dstOffsets[0] = {0, 0, 0};
        blit.dstOffsets[1] = {nextWidth, nextHeight, 1};
        blit.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        blit.dstSubresource.mipLevel = mip;
        blit.dstSubresource.baseArrayLayer = 0;
        blit.dstSubresource.layerCount = 1;

        vkCmdBlitImage(cmd,
            roleImage, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
            roleImage, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
            1, &blit, VK_FILTER_LINEAR);

        // Transition mip-1 from TRANSFER_SRC → SHADER_READ_ONLY
        barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0,
            0, nullptr, 0, nullptr, 1, &barrier);

        mipWidth = nextWidth;
        mipHeight = nextHeight;
    }

    // Transition last mip level from TRANSFER_DST → SHADER_READ_ONLY
    {
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.image = roleImage;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.baseMipLevel = mipLevels - 1;
        barrier.subresourceRange.levelCount = 1;
        barrier.subresourceRange.baseArrayLayer = 0;
        barrier.subresourceRange.layerCount = 1;
        barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0,
            0, nullptr, 0, nullptr, 1, &barrier);
    }

    }
    _ctx->endSingleTimeCommands(cmd);

    JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
    vkFreeMemory(_ctx->device, stagingMem, nullptr);

    tex->view = _ctx->createImageView(tex->image, format, VK_IMAGE_ASPECT_COLOR_BIT, mipLevels);
    tex->dataView=distinct ? _ctx->createImageView(tex->dataImage,VK_FORMAT_R8G8B8A8_UNORM,VK_IMAGE_ASPECT_COLOR_BIT,mipLevels) : tex->view;

    return handle;
}

// ---------------------------------------------------------------------------
// Batched Texture Upload — reduces 3N GPU stalls to 1 per batch
// ---------------------------------------------------------------------------

/* [STAGING-DEFER] Default-ON per the ship-default-on rule. OPENGIRL_STAGING_DEFER=0 restores
 * the legacy continue-and-drop, so this increment keeps its own revert lever while several
 * tags stack in one session — an opt-OUT, never an opt-in. */
static bool stagingDeferEnabled() {
    static int s = -1;
    if (s == -1) {
        const char* e = og_getenv("OPENGIRL_STAGING_DEFER");
        s = (e && e[0] == '0') ? 0 : 1;
    }
    return s != 0;
}
std::vector<TextureHandle> ResourceManager::createTextureBatch(
    const TextureBatchItem* items, uint32_t count) {

    std::vector<TextureHandle> handles(count);
    if(_stagingPool[_currentFrame].inFlight)return handles;
    /* [PENDGUARD] Never start a batch while an earlier one is still un-flushed. The line above is keyed by the
     * staging SLOT, not by the pending state, and it was the only guard. When the engine body returns before the
     * upload flush (acquire OUT_OF_DATE / surface lost / acquire error at depth 2, a begin-command-buffer error)
     * the frame slot does not advance, the next prepareFrame() clears this slot's inFlight in
     * cleanupStagingBuffers(), and the next batch then cleared _pendingUpload.handles below and overwrote the
     * staged bytes: the earlier batch's textures had already been returned as valid handles (views exist,
     * TextureManager mapped them) but were never copied and never left VK_IMAGE_LAYOUT_UNDEFINED.
     * All-INVALID is the existing "batch busy" answer: TextureManager keeps every item pending and accrues no
     * attempt; the un-flushed batch is flushed by this frame's body, under the slot it was staged in.
     * PIN_RENDER. _hasPendingUpload is written by the engine body only behind the frame-job join (every caller
     * comes through callerMutationBarrier), the same protection the inFlight read above relies on. */
    if (_hasPendingUpload) return handles;
    /* [SKIPTEX] No batch on a caller frame that prepareFrame() skipped (depth 2). Such a frame selected no slot
     * here, so a batch made now is staged in the PREVIOUS frame's staging slot and later flushed under another
     * frame slot: that staging slot is then recycled (cleanupStagingBuffers) on a fence and a chunk timeline that
     * do not cover its readers = wrong texels. With [PENDGUARD] alone that batch would be kept, and flushed that
     * way. Refusing only the BATCH keeps the deferred destroys, the re-fit queue, the governor pass and the
     * avatar wait on their cadence (they are in Renderer_ProcessTextureQueue, not here). On master a skipped
     * stretch already refuses every batch after its first (the slot stays inFlight): this refuses the first too.
     * PIN_RENDER (flag written by prepareFrame on this thread). */
    if (_callerFrameSkipped) return handles;
    /* TAM T2: hand the PREVIOUS cycle's teed blocks (this same slot, recorded
     * FRAMES_IN_FLIGHT frames ago) to the writer thread. Deliberately here and
     * not in the recording pass: this is the documented point at which the
     * fence for _currentFrame has been waited on, so it needs no fence of its
     * own. Costs one memcpy per teed bake, on a path that is already copying
     * megabytes into staging. */
    drainBC7Readback(static_cast<uint32_t>(_currentFrame));
    if (count == 0) return handles;

    // off-thread texconv: the per-texture [MIP-BATCH] stdout+fflush in this hot
    // path is gated behind OPENGIRL_MIP_DEBUG (default OFF) — 32 synchronous
    // stdout flushes per frame during cold-load, slow especially to a console.
    static const bool s_mipDebug = [](){ const char* v = og_getenv("OPENGIRL_MIP_DEBUG"); return v && v[0]=='1'; }();

    // Safety cap: limit total staging size to 64 MB to avoid allocation failures
    /* [STAGING-LINK] (2026-07-31) DERIVED, not coincidentally equal. This batch clamp and
     * StagingPoolBuffer's STAGING_POOL_SIZE were two independent 64MB literals in two files
     * with nothing tying them together — so raising the pool alone would have left the clamp
     * at 64MB and the high-water censored at exactly the old value, i.e. a measurement that
     * silently answers the old question. Same prose-encoded-relationship class as the FIF
     * destroy-ring and the BC7 scratch. The assert makes divergence a compile error. */
    static constexpr VkDeviceSize MAX_STAGING_BYTES = STAGING_POOL_SIZE;
    static_assert(MAX_STAGING_BYTES == STAGING_POOL_SIZE,
                  "batch clamp must equal the staging slot it is clamping to");

    // Phase 1: Calculate total staging size, allocate handles, create device images
    // Uses inline Vulkan calls (NOT VK_CHECK) so allocation failures are handled
    // gracefully instead of calling abort().
    VkDeviceSize totalStagingSize = 0;
    uint32_t     stagingSkippedN = 0;      /* [STAGING-SKIP] textures dropped from this batch */
    VkDeviceSize stagingSkippedBytes = 0;
    uint32_t     stagingDeferredN = 0;      /* [STAGING-DEFER] images pushed to the next batch */
    double       stagingDeferBlockMB = 0.0; /* size of the image that ended the batch */
    std::vector<VkDeviceSize> offsets(count, 0), dataOffsets(count,0);
    std::vector<uint8_t> stageModes(count, 0);   // RICH2 MAT1: 0 colour, 1 colour+linear, 2 linear only
    VkDeviceSize encodeBytes=0;
    uint32_t successCount = 0;

    for (uint32_t i = 0; i < count; i++) {
        const auto& item = items[i];
        /* TAM T2: a pre-encoded item carries BC7 blocks instead of RGBA, so
         * rgbaPixels is legitimately null for it. Validate whichever payload it
         * actually has. */
        const bool preEncoded = (item.bc7Blocks != nullptr) && item.bc7BlockBytes > 0 &&
                                item.bc7MipLevels > 0 && item.bc7MipLevels <= ResourceManager::MAX_BC7_MIPS;
        if (preEncoded && item.bc7BlockBytes != tam::blockBytesForMipChain(item.width,item.height,item.bc7MipLevels)) continue;
        if ((!item.rgbaPixels && !preEncoded) || item.width == 0 || item.height == 0) {
            handles[i] = INVALID_TEXTURE;
            continue;
        }

        /* Staging cost is the payload we will actually memcpy: block bytes for a
         * pre-encoded item (~1/3 of RGBA at the same extent), w*h*4 otherwise.
         * Using w*h*4 for both would over-reserve the batch and make cache hits
         * LOOK more expensive than misses in [STAGING-HW]. */
        /* RICH2 MAT1: stage only the payloads the allocated roles read. A colour-only
         * item never reads the undilated copy (bakes keep it: the TAM tee caches both
         * chains); a numeric-only item reads ONLY it, staged at offsets[i]. */
        const bool numOnly = item.numericOnly && !item.bakeUuid;
        const bool stageBoth = !numOnly && item.linearPixels && (item.dataCompanion || item.bakeUuid);
        VkDeviceSize imageSize = preEncoded
            ? static_cast<VkDeviceSize>(item.bc7BlockBytes)
            : static_cast<VkDeviceSize>(item.width) * item.height * 4 * (stageBoth ? 2 : 1);
        const bool largePair = !preEncoded && stageBoth && successCount==0 &&
            imageSize>MAX_STAGING_BYTES && imageSize<=MAX_STAGING_BYTES*2 &&
            imageSize<=MAX_STAGING_BYTES*FRAMES_IN_FLIGHT;
        if (!largePair && totalStagingSize + imageSize > MAX_STAGING_BYTES) {
            /* [STAGING-SKIP] These textures are NOT split across frames and NOT deferred —
             * they are dropped from this batch outright and must be re-requested. That is the
             * candidate mechanism behind the standing orbit-loading complaint: an orbit sweeps
             * new textures continuously, batches hit the clamp, over-cap textures are skipped
             * and re-requested, and visible load-in stalls exactly under camera motion.
             * Counted rather than inferred — `pending=0` downstream only proves they came back
             * eventually, not how much work the round trip cost. */
            /* ─── ORDER-PRESERVING DEFERRAL (2026-07-31) ───────────────────────────────
             * `continue` here was the bug, and it is worse than starvation: the batch is fed
             * in DISTANCE-SORTED order (texture_manager.cpp partial_sorts by distSq, nearest
             * first, and builds batchItems from that). Skipping a non-fitting image and
             * scanning on means a NEAR, LARGE texture is dropped while FARTHER, SMALLER ones
             * are packed into the remainder — the upload path actively INVERTS the priority
             * order the sort just established. Near+large is exactly what an orbiting camera
             * sweeps in, which is the standing orbit-loading complaint's shape.
             * Measured on BoxName (6-min club leg): 57 batches dropped 398 imgs / 3,491.6GB-
             * scale re-request churn, e.g. "dropped 1 imgs / 16.00MB (uploaded 31 / 123.44MB)"
             * — one near 16MB texture losing to 31 smaller ones.
             * BREAK instead: end the batch at the first image that does not fit; everything
             * from here goes to the NEXT batch in the same distance order. Nothing can
             * overtake a blocked image, so starvation is structurally impossible and a
             * head-blocked near texture delays only images FARTHER than itself, by one batch.
             * `handles` is value-initialised to INVALID_TEXTURE (0), so the tail is already
             * correctly marked for re-request — break needs no extra bookkeeping.
             * ⚠ EMPTY-BATCH GUARD: if nothing has been added yet and this single image alone
             * exceeds the cap, breaking would defer it forever. Fall through to the legacy
             * drop instead, which routes it to the per-batch fallback alloc — the branch that
             * the clamp had rendered unreachable now has its actual purpose back. */
            if (stagingDeferEnabled() && successCount > 0) {
                stagingDeferredN     = count - i;
                stagingDeferBlockMB  = (double)imageSize / (1024.0 * 1024.0);
                break;
            }
            ++stagingSkippedN;
            stagingSkippedBytes += imageSize;
            handles[i] = INVALID_TEXTURE;
            continue;  // legacy drop-and-rescan (OPENGIRL_STAGING_DEFER=0), or oversized single
        }

        // Admission precedes image creation. Busy borrowed storage causes ordinary
        // retry, without exposing a partial role pair or adding a caller wait.
        if(successCount==0 && !acquireStagingSlot(largePair?imageSize:MAX_STAGING_BYTES))break;
        const uint32_t candidateMips=std::min(MAX_BC7_MIPS,
            static_cast<uint32_t>(std::floor(std::log2(std::max(item.width,item.height))))+1);
        // RICH2 MAT1: price the chains the encode pass will actually write (see
        // bc7EncodeRoles): role 0 always, role 1 only for a real companion or a bake.
        // Before, every item was priced (and encoded) as a pair, even colour-only ones.
        const uint32_t encodeChains = 1u + (((!numOnly && item.dataCompanion) || item.bakeUuid) ? 1u : 0u);
        const VkDeviceSize pairBlocks=tam::colorBlockBytesForMipChain(item.width,item.height,candidateMips)*encodeChains;
        const bool encodePair=!preEncoded && !item.allSizes && _bc7Encoder && item.width>=4 && item.height>=4 &&
            pairBlocks<=BC7_BLOCK_BUFFER_BYTES;
        if(encodePair && encodeBytes+pairBlocks>BC7_BLOCK_BUFFER_BYTES)break;
        TextureHandle handle = _texturePool.allocate();
        _reflectionRevision.fetch_add(1,std::memory_order_release);
        auto* tex = _texturePool.get(handle);
        if (!tex) {
            handles[i] = INVALID_TEXTURE;
            continue;
        }
        handles[i] = handle;
        tex->width = item.width;
        tex->height = item.height;
        if(item.roleUUID){std::memcpy(tex->roleUUID,item.roleUUID,16);tex->hasRoleUUID=true;}

        // M1b-1: route eligible items through the GPU BC7 encode path. Requires a
        // wired-in encoder and >=4x4 (BC7 is a 4x4-block format). Otherwise the
        // existing RGBA path is used unchanged. A batch may MIX BC7 + RGBA items.
        /* TAM T2: a pre-encoded item IS BC7 by definition -- the blocks on disk
         * are the output of this same encoder. It does not need _bc7Encoder to
         * be present (nothing will be encoded), only the copy path below. */
        const bool useBC7 = preEncoded ||
                            encodePair;

        // S54: Create device-local image as SRGB
        // mipLevels stored after VkImage creation below — hardware sRGB→linear decode replaces shader pow(2.2)
        // Calculate full mip chain for proper minification filtering.
        // M1b-2: BC7 path now builds a CAPPED mip chain (each mip encoded directly
        // from mip-0 RGBA in the shader; no blit). Cap at MAX_BC7_MIPS to bound the
        // shader's per-invocation box-downsample loop.
        uint32_t fullMipLevels =
            static_cast<uint32_t>(std::floor(std::log2(std::max(item.width, item.height)))) + 1;
        /* TAM T2: a pre-encoded item's mip count is DICTATED by the blocks on
         * disk, not recomputed. If the cached chain were shorter than what this
         * formula would pick, the copy pass would leave the tail mips undefined
         * -- so the header's value wins, and tam::lookup() has already checked
         * it against blockBytesForMipChain(). */
        uint32_t mipLevels = preEncoded
            ? item.bc7MipLevels
            : (useBC7 ? std::min(fullMipLevels, ResourceManager::MAX_BC7_MIPS)
                      : fullMipLevels);
        if (s_mipDebug) {
            fprintf(stdout, "[MIP-BATCH] %dx%d mipLevels=%d%s\n", item.width, item.height, mipLevels,
                    useBC7 ? " (BC7)" : "");
            fflush(stdout);
        }

        VkImageCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        ci.imageType = VK_IMAGE_TYPE_2D;
        ci.extent.width = item.width;      // texel dims; Vulkan rounds to BC7 4x4 blocks internally
        ci.extent.height = item.height;
        ci.extent.depth = 1;
        ci.mipLevels = mipLevels;
        ci.arrayLayers = 1;
        // M1b-1: BC7_SRGB_BLOCK destination reproduces the prior R8G8B8A8_SRGB
        // hardware sRGB→linear decode exactly (encoder copies raw sRGB bytes).
        ci.format = useBC7 ? VK_FORMAT_BC7_SRGB_BLOCK : VK_FORMAT_R8G8B8A8_SRGB;
        ci.tiling = VK_IMAGE_TILING_OPTIMAL;
        ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        // RGBA path: TRANSFER_SRC needed for vkCmdBlitImage mipmap generation.
        // BC7 path: no blit (mip0-only) → TRANSFER_DST + SAMPLED only -- plus
        // TRANSFER_SRC when the format supports it ([VRAM-GOV] 2026-09-13: the
        // governor's lower-mip-tier downgrade copies mips [drop,n) of a resident
        // image into a smaller one GPU-side, which needs the source readable by
        // vkCmdCopyImage). A usage bit on an optimal-tiled image costs nothing.
        ci.usage = useBC7
            ? (VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT
               | (bc7TransferSrcSupported() ? VK_IMAGE_USAGE_TRANSFER_SRC_BIT : 0))
            : (VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_SAMPLED_BIT);
        ci.samples = VK_SAMPLE_COUNT_1_BIT;
        ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

        if(!allocateTextureRoles(tex,ci,item.dataCompanion,numOnly)) {
            _texturePool.free(handle);_reflectionRevision.fetch_add(1,std::memory_order_release);
            handles[i]=INVALID_TEXTURE;continue;
        }
        tex->mipLevels=mipLevels;tex->isBC7=useBC7;
        tex->format = !numOnly ? ci.format                                  // [VRAM-GOV] mip-drop twin format
            : (useBC7 ? VK_FORMAT_BC7_UNORM_BLOCK : VK_FORMAT_R8G8B8A8_UNORM);
        tex->transferSrc = (ci.usage & VK_IMAGE_USAGE_TRANSFER_SRC_BIT) != 0;

        _textureAllocCount++;
        _textureCreateCumulative.fetch_add(1, std::memory_order_relaxed);
        offsets[i] = totalStagingSize;
        // numeric-only: its single payload sits at offsets[i] and is read as role-1 data.
        dataOffsets[i]=totalStagingSize + ((!preEncoded && stageBoth) ? static_cast<VkDeviceSize>(item.width)*item.height*4 : 0);
        stageModes[i] = numOnly ? 2 : (stageBoth ? 1 : 0);
        if (numOnly) _numericOnlyCreated.fetch_add(1, std::memory_order_relaxed);
        if(encodePair)encodeBytes+=pairBlocks;
        totalStagingSize += imageSize;
        successCount++;
        if(largePair)break;
    }

    if (totalStagingSize == 0 || successCount == 0) return handles;

    /* [STAGING-HW] (2026-07-31) The staging pool is 64MB x FRAMES_IN_FLIGHT = 128MB of the
     * host-visible ledger and had NO usage instrument — unlike MAX_TRANSFORMS ([JointSkip]
     * transformsUsed) and invBind (invBindUsed), both of which already existed and decided
     * their caps. Per measure-before-cap a pool nobody has measured is not one you may
     * shrink, so this supplies the number rather than an inference.
     * ⚠ FIRST ATTEMPT INSTRUMENTED THE WRONG FIELD: StagingPoolBuffer::offset is VESTIGIAL —
     * nothing in the engine ever advances it (grep: no `offset +=` on a staging slot), it is
     * only ever reset. Reading it produced a confident, permanent ZERO from a live leg that
     * uploaded 687 textures. Caught by the positive control: a texture-loading run cannot
     * have zero staging traffic, so the probe was wrong rather than the pool being idle.
     * `totalStagingSize` is the real per-batch figure — the same value the capacity check
     * below tests against. Prints only on a NEW maximum, so a settled scene is silent by
     * construction rather than by a mod-N gate that could straddle the peak. */
    if (totalStagingSize > _stagingHighWater) {
        _stagingHighWater = totalStagingSize;
        std::fprintf(stdout, "[STAGING-HW] new peak %.2fMB / %.0fMB slot (%.1f%%) batch=%u imgs\n",
                     (double)totalStagingSize / (1024.0 * 1024.0),
                     (double)STAGING_POOL_SIZE / (1024.0 * 1024.0),
                     100.0 * (double)totalStagingSize / (double)STAGING_POOL_SIZE,
                     (unsigned)successCount);
        std::fflush(stdout);
    }
    /* [STAGING-SKIP] EVERY batch that skips, not only new maxima — the high-water is a level
     * and this is a RATE, and the rate is the load-in cost. Cumulative totals ride along so a
     * long interactive session yields a single readable number without needing the whole log.
     * Silent by construction when nothing is skipped, which is the healthy case. */
    /* [STAGING-DEFER] SEPARATE WITNESS FROM [STAGING-SKIP] ON PURPOSE. Deferral and dropping
     * are different events with different costs, and reading yesterday's drop counts against
     * today's deferral counts would compare a re-upload against a reorder. DEFER = pushed to
     * the next batch in distance order, costs one batch of latency, no bytes re-sent.
     * SKIP survives only for the oversized-single-image path that break cannot serve. */
    /* [STAGING-BATCH] (2026-08-01) SUBMIT COUNT — the discriminating number this arc named at
     * commit time and never logged. The deferral commit's own stated trade was "batches end
     * early ... so more submits per unit work", and when the smoothness AB produced a median
     * regression there was no way to tell whether the cost was the extra SUBMITS I added or
     * the CHURN BYTES I removed: two mechanisms, one observation, and the number that
     * separates them did not exist. It does now.
     *   churn-bytes hypothesis  -> defer ON should win the tail (fewer re-request storms)
     *   submit-count hypothesis -> defer ON should lose the median (more sync batches)
     * createTextureBatchSync is SYNCHRONOUS, so batch count lands on render-thread time
     * directly. Counted in BOTH arms — this is above the defer branch, so an A/B reads it
     * symmetrically. Low cadence: the last line of a leg IS that leg's total, which is what
     * an A/B table wants; every-batch printing would bury it. */
    _stagingBatchCount  += 1;
    _stagingUploadCount += successCount;
    _stagingUploadBytes += totalStagingSize;
    /* Cadence: mod-25, not mod-250. The first version could not fire on a test-length leg
     * (~50 batches) and printed NOTHING — a threshold above the phenomenon is the same
     * powerless-probe shape as a gauge nobody writes, just spelled as a modulus. mod-25
     * gives 2 lines on a 200s smoke and ~100 across a 90-min club arm: visible at both ends. */
    if ((_stagingBatchCount % 25) == 0) {
        std::fprintf(stdout, "[STAGING-BATCH] batches=%llu uploads=%llu bytes=%.1fMB "
                             "deferred=%llu skipped=%llu (cumulative; %.1f imgs/batch)\n",
                     (unsigned long long)_stagingBatchCount,
                     (unsigned long long)_stagingUploadCount,
                     (double)_stagingUploadBytes / (1024.0 * 1024.0),
                     (unsigned long long)_stagingDeferTotalN,
                     (unsigned long long)_stagingSkipTotalN,
                     (double)_stagingUploadCount / (double)_stagingBatchCount);
        std::fflush(stdout);
    }
    if (stagingDeferredN > 0) {
        _stagingDeferTotalN += stagingDeferredN;
        std::fprintf(stdout, "[STAGING-DEFER] batch ended early: %u imgs -> next batch "
                             "(blocked by %.2fMB; uploaded %u / %.2fMB of %.0fMB slot); "
                             "cumulative deferred %llu imgs\n",
                     (unsigned)stagingDeferredN, stagingDeferBlockMB,
                     (unsigned)successCount, (double)totalStagingSize / (1024.0 * 1024.0),
                     (double)STAGING_POOL_SIZE / (1024.0 * 1024.0),
                     (unsigned long long)_stagingDeferTotalN);
        std::fflush(stdout);
    }
    if (stagingSkippedN > 0) {
        _stagingSkipTotalN     += stagingSkippedN;
        _stagingSkipTotalBytes += stagingSkippedBytes;
        std::fprintf(stdout, "[STAGING-SKIP] batch dropped %u imgs / %.2fMB (uploaded %u / %.2fMB, "
                             "slot %.0fMB) — OVERSIZED SINGLE or defer disabled; re-request "
                             "required; cumulative %llu imgs / %.1fMB\n",
                     (unsigned)stagingSkippedN, (double)stagingSkippedBytes / (1024.0 * 1024.0),
                     (unsigned)successCount, (double)totalStagingSize / (1024.0 * 1024.0),
                     (double)STAGING_POOL_SIZE / (1024.0 * 1024.0),
                     (unsigned long long)_stagingSkipTotalN,
                     (double)_stagingSkipTotalBytes / (1024.0 * 1024.0));
        std::fflush(stdout);
    }

    _stagingPool[_currentFrame].inFlight=true;

    // Phase 2: P10E-S20 — Use persistent staging buffer pool instead of per-batch alloc.
    // The pool buffer for _currentFrame is guaranteed free (fence was waited on).
    // This eliminates ~10ms vkAllocateMemory per batch.
    auto& stagingSlot = _stagingPool[_currentFrame];
    if (totalStagingSize > stagingSlot.capacity || !stagingSlot.mapped) {
        // Batch exceeds pool capacity — shouldn't happen with 64MB cap matching pool size,
        // but fall back to per-batch alloc for safety.
        fprintf(stderr, "[StagingPool] Batch %llu bytes exceeds pool %llu bytes — fallback alloc\n",
                (unsigned long long)totalStagingSize, (unsigned long long)stagingSlot.capacity);
        /* [STAGING-FALLBACK] (2026-07-31) Same event, on STDOUT beside [STAGING-HW], and
         * carrying what a bump decision needs: the OVERFLOW MAGNITUDE and the batch size.
         * The stderr line above says only "it happened" — enough to notice, not enough to
         * size the fix, which would have cost a second arm to recover. Measured context: a
         * QUIET leg already peaked 61.75MB of this 64MB slot (96.5%), so this path is much
         * closer than its own comment assumes. It is not free: the fallback does a per-batch
         * vkAllocateMemory (~10ms on Windows, the very cost the persistent pool exists to
         * avoid), so each occurrence is a frame-time SPIKE rather than a failure — which is
         * exactly why it can run unnoticed in an interactive session. Kept on stdout so a
         * hitch report and this line land in one stream. */
        /* ⚠ TWO reasons reach this branch and only ONE is an overflow: the size test, and
         * `!stagingSlot.mapped`. The unmapped case fires with a batch SMALLER than capacity,
         * so an unguarded (totalStagingSize - capacity) UNDERFLOWS the unsigned subtraction
         * and prints ~1.76e13 MB. Found by the positive control that lowered the threshold —
         * the control exercised the size branch with a small batch and produced exactly that
         * garbage, which is what the unmapped path would have printed in production, in the
         * middle of somebody debugging a real hitch. Report the reason, not a computed
         * difference that only one of the two reasons can support. */
        if (totalStagingSize > stagingSlot.capacity) {
            fprintf(stdout, "[STAGING-FALLBACK] OVERFLOW batch %.2fMB > slot %.0fMB by %.2fMB (%u imgs) "
                            "— per-batch vkAllocateMemory (~10ms spike); pool needs >= %.0fMB\n",
                    (double)totalStagingSize / (1024.0 * 1024.0),
                    (double)stagingSlot.capacity / (1024.0 * 1024.0),
                    (double)(totalStagingSize - stagingSlot.capacity) / (1024.0 * 1024.0),
                    (unsigned)successCount,
                    std::ceil((double)totalStagingSize / (1024.0 * 1024.0)));
        } else {
            fprintf(stdout, "[STAGING-FALLBACK] UNMAPPED slot (batch %.2fMB, slot %.0fMB, %u imgs) "
                            "— pool buffer has no mapped pointer; per-batch vkAllocateMemory "
                            "(~10ms spike). This is NOT a capacity problem.\n",
                    (double)totalStagingSize / (1024.0 * 1024.0),
                    (double)stagingSlot.capacity / (1024.0 * 1024.0),
                    (unsigned)successCount);
        }
        fflush(stdout);
        VkBuffer staging = VK_NULL_HANDLE;
        VkDeviceMemory stagingMem = VK_NULL_HANDLE;
        {
            VkBufferCreateInfo bci = {};
            bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
            bci.size = totalStagingSize;
            bci.usage = VK_BUFFER_USAGE_TRANSFER_SRC_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT;
            bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
            VkResult res = JR_vkCreateBuffer(_ctx->device, &bci, nullptr, &staging);
            if (res != VK_SUCCESS) {
                for (uint32_t i = 0; i < count; i++) {
                    if (handles[i] == INVALID_TEXTURE) continue;
                    auto* tex = _texturePool.get(handles[i]);
                    if (tex) {
                        releaseTextureRoles(*tex);
                    }
                    _texturePool.free(handles[i]);
                    _reflectionRevision.fetch_add(1,std::memory_order_release);
                    _textureAllocCount--;
                    handles[i] = INVALID_TEXTURE;
                }
                return handles;
            }
            VkMemoryRequirements reqs;
            vkGetBufferMemoryRequirements(_ctx->device, staging, &reqs);
            VkMemoryAllocateInfo mai = {};
            mai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
            mai.allocationSize = reqs.size;
            mai.memoryTypeIndex = _ctx->findMemoryType(reqs.memoryTypeBits,
                VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
            res = vkAllocateMemory(_ctx->device, &mai, nullptr, &stagingMem);
            if (res != VK_SUCCESS) {
                JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
                for (uint32_t i = 0; i < count; i++) {
                    if (handles[i] == INVALID_TEXTURE) continue;
                    auto* tex = _texturePool.get(handles[i]);
                    if (tex) {
                        releaseTextureRoles(*tex);
                    }
                    _texturePool.free(handles[i]);
                    _reflectionRevision.fetch_add(1,std::memory_order_release);
                    _textureAllocCount--;
                    handles[i] = INVALID_TEXTURE;
                }
                return handles;
            }
        }
        VK_CHECK(vkBindBufferMemory(_ctx->device, staging, stagingMem, 0));
        void* fallbackMapped;
        VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, totalStagingSize, 0, &fallbackMapped));
        for (uint32_t i = 0; i < count; i++) {
            if (handles[i] == INVALID_TEXTURE) continue;
            /* TAM T2: stage the BLOCKS for a pre-encoded item. Same offsets[] the
             * size pass computed, so the two must agree on which payload it is. */
            if (items[i].bc7Blocks && items[i].bc7BlockBytes > 0) {
                memcpy(static_cast<uint8_t*>(fallbackMapped) + offsets[i], items[i].bc7Blocks,
                       static_cast<size_t>(items[i].bc7BlockBytes));
                continue;
            }
            VkDeviceSize imageSize = static_cast<VkDeviceSize>(items[i].width) * items[i].height * 4;
            // RICH2 MAT1: stageModes[i] (set by the size pass) decides the payload(s).
            const void* firstPayload = (stageModes[i]==2 && items[i].linearPixels) ? items[i].linearPixels : items[i].rgbaPixels;
            memcpy(static_cast<uint8_t*>(fallbackMapped) + offsets[i], firstPayload,
                   static_cast<size_t>(imageSize));
            if(stageModes[i]==1)memcpy(static_cast<uint8_t*>(fallbackMapped)+dataOffsets[i],items[i].linearPixels,static_cast<size_t>(imageSize));
        }
        vkUnmapMemory(_ctx->device, stagingMem);
        _pendingUpload.stagingBuffer = staging;
        _pendingUpload.stagingMemory = stagingMem;
        _pendingUpload.usesPooledStaging = false;
    } else {
        // Fast path: copy directly into persistently-mapped pool buffer (zero alloc cost)
        for (uint32_t i = 0; i < count; i++) {
            if (handles[i] == INVALID_TEXTURE) continue;
            if (items[i].bc7Blocks && items[i].bc7BlockBytes > 0) {   // TAM T2: blocks, not pixels
                memcpy(static_cast<uint8_t*>(stagingSlot.mapped) + offsets[i], items[i].bc7Blocks,
                       static_cast<size_t>(items[i].bc7BlockBytes));
                continue;
            }
            VkDeviceSize imageSize = static_cast<VkDeviceSize>(items[i].width) * items[i].height * 4;
            const void* firstPayload = (stageModes[i]==2 && items[i].linearPixels) ? items[i].linearPixels : items[i].rgbaPixels;
            memcpy(static_cast<uint8_t*>(stagingSlot.mapped) + offsets[i], firstPayload,
                   static_cast<size_t>(imageSize));
            if(stageModes[i]==1)memcpy(static_cast<uint8_t*>(stagingSlot.mapped)+dataOffsets[i],items[i].linearPixels,static_cast<size_t>(imageSize));
        }
#ifdef JOINT_NATIVE_RECORDER
        for(uint32_t i=0;i<count;i++)if(handles[i]!=INVALID_TEXTURE){
            const auto* tex=_texturePool.get(handles[i]);
            if(tex)jr::resourceQueuedWrite(handles[i],stagingSlot.buffer,stagingSlot.memory,stagingSlot.mapped,stagingSlot.capacity,offsets[i],tex->image,tex->width,tex->height,tex->mipLevels,tex->isBC7,true);
        }
#endif
        _pendingUpload.stagingBuffer = stagingSlot.buffer;
        _pendingUpload.stagingMemory = stagingSlot.memory;
        _pendingUpload.usesPooledStaging = true;
    }
    _pendingUpload.handles.clear();
    _pendingUpload.offsets.clear();
    _pendingUpload.dataOffsets.clear();
    _pendingUpload.tam.clear();
    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] != INVALID_TEXTURE) {
            _pendingUpload.handles.push_back(handles[i]);
            _pendingUpload.offsets.push_back(offsets[i]);
            _pendingUpload.dataOffsets.push_back(dataOffsets[i]);
            /* TAM T2: carry the per-item class/provenance to the recording pass,
             * which is where both the tee (bake ⇒ read the encoded blocks back)
             * and the pre-encoded copy (blocks already in staging ⇒ do not
             * encode) have to act. Default-constructed for every ordinary item. */
            PendingTextureUpload::PerItemTAM t;
            t.preEncoded   = (items[i].bc7Blocks != nullptr) && items[i].bc7BlockBytes > 0;
            t.bc7MipLevels = items[i].bc7MipLevels;
            t.bc7ByteLen   = items[i].bc7BlockBytes;
            t.isBake       = (items[i].bakeUuid != nullptr);
            t.discardLevel = items[i].bakeDiscardLevel;
            if (items[i].bakeUuid) memcpy(t.uuid, items[i].bakeUuid, 16);
            _pendingUpload.tam.push_back(t);
        }
    }
    _hasPendingUpload = true;

    // Phase 4: Create image views immediately (VkImageView doesn't need content copied).
    // Materials created this frame can reference these views; the copy barrier in
    // recordPendingTextureCopies() ensures data is ready before fragment shader reads.
    // S54: Use SRGB format matching the image created above
    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] == INVALID_TEXTURE) continue;
        auto* tex = _texturePool.get(handles[i]);
        // M1b-1: view format must match the image format (BC7 vs RGBA).
        VkFormat viewFormat = tex->isBC7 ? VK_FORMAT_BC7_SRGB_BLOCK : VK_FORMAT_R8G8B8A8_SRGB;
        tex->view = _ctx->createImageView(tex->image, viewFormat,
                                           VK_IMAGE_ASPECT_COLOR_BIT, tex->mipLevels);
        const VkImage dataSource = tex->numericOnly ? tex->image : tex->dataImage;   // RICH2 MAT1
        tex->dataView=dataSource ? _ctx->createImageView(dataSource,tex->isBC7 ? VK_FORMAT_BC7_UNORM_BLOCK : VK_FORMAT_R8G8B8A8_UNORM,VK_IMAGE_ASPECT_COLOR_BIT,tex->mipLevels) : VK_NULL_HANDLE;
    }

    return handles;
}

// ---------------------------------------------------------------------------
// Synchronous Batch Texture Upload — ONE command buffer + ONE vkQueueWaitIdle
// Used for font textures during llrenderBridgeBeginFrame() where the deferred
// path can't be used (scene command buffer already recorded).
// ---------------------------------------------------------------------------
std::vector<TextureHandle> ResourceManager::createTextureBatchSync(
    const TextureBatchItem* items, uint32_t count) {

    std::vector<TextureHandle> handles(count, INVALID_TEXTURE);
    if (count == 0) return handles;

#ifdef _WIN32
    LARGE_INTEGER bsFreq, bsT0, bsT1, bsT2, bsT3, bsT4;
    QueryPerformanceFrequency(&bsFreq);
    float bsToMs = 1000.0f / static_cast<float>(bsFreq.QuadPart);
    QueryPerformanceCounter(&bsT0);
#endif

    // Phase 1: Create VkImages and allocate memory
    VkDeviceSize totalStagingSize = 0;
    std::vector<VkDeviceSize> offsets(count, 0);

    for (uint32_t i = 0; i < count; i++) {
        const auto& item = items[i];
        if (!item.rgbaPixels || item.width == 0 || item.height == 0) continue;

        TextureHandle handle = _texturePool.allocate();
        _reflectionRevision.fetch_add(1,std::memory_order_release);
        auto* tex = _texturePool.get(handle);
        if (!tex) continue;

        handles[i] = handle;
        tex->width = item.width;
        tex->height = item.height;

        // Font-only one-mip uploads have identical numeric/color bytes.
        // Mutable compatible views share mip0; each view filters in its own space.
        VkImageCreateInfo fontCI{};fontCI.sType=VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        fontCI.flags=VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT;fontCI.imageType=VK_IMAGE_TYPE_2D;
        fontCI.extent={item.width,item.height,1};fontCI.mipLevels=1;fontCI.arrayLayers=1;
        fontCI.format=VK_FORMAT_R8G8B8A8_SRGB;fontCI.tiling=VK_IMAGE_TILING_OPTIMAL;
        fontCI.usage=VK_IMAGE_USAGE_TRANSFER_DST_BIT|VK_IMAGE_USAGE_SAMPLED_BIT;
        fontCI.samples=VK_SAMPLE_COUNT_1_BIT;fontCI.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
        if(!allocateTextureRoles(tex,fontCI,false)){_texturePool.free(handle);handles[i]=INVALID_TEXTURE;continue;}

        offsets[i] = totalStagingSize;
        totalStagingSize += static_cast<VkDeviceSize>(item.width) * item.height * 4;
        _textureAllocCount++;
        _textureCreateCumulative.fetch_add(1, std::memory_order_relaxed);
    }

    if (totalStagingSize == 0) return handles;

#ifdef _WIN32
    QueryPerformanceCounter(&bsT1); // after Phase 1
#endif

    // Phase 2: Create ONE staging buffer, copy ALL pixel data
    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx->createVkBuffer(totalStagingSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                         VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                         staging, stagingMem);
    void* mapped;
    VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, totalStagingSize, 0, &mapped));
    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] == INVALID_TEXTURE) continue;
        VkDeviceSize imageSize = static_cast<VkDeviceSize>(items[i].width) * items[i].height * 4;
        memcpy(static_cast<uint8_t*>(mapped) + offsets[i], items[i].rgbaPixels,
               static_cast<size_t>(imageSize));
    }
    vkUnmapMemory(_ctx->device, stagingMem);

    // Phase 3: ONE command buffer with ALL transitions and copies
    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();

    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] == INVALID_TEXTURE) continue;
        auto* tex = _texturePool.get(handles[i]);

        // Transition UNDEFINED → TRANSFER_DST
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.image = tex->image;
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.levelCount = 1;
        barrier.subresourceRange.layerCount = 1;
        barrier.srcAccessMask = 0;
        barrier.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;

        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
            0, 0, nullptr, 0, nullptr, 1, &barrier);

        // Copy staging → image
        VkBufferImageCopy region = {};
        region.bufferOffset = offsets[i];
        region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        region.imageSubresource.layerCount = 1;
        region.imageExtent = { items[i].width, items[i].height, 1 };

        vkCmdCopyBufferToImage(cmd, staging, tex->image,
                               VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);

        // Transition TRANSFER_DST → SHADER_READ_ONLY
        barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;

        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
            0, 0, nullptr, 0, nullptr, 1, &barrier);
    }


#ifdef _WIN32
    QueryPerformanceCounter(&bsT2); // before submit+fence
#endif

    // Submit with fence (NOT vkQueueWaitIdle which waits for ALL GPU work)
    const uint32_t oqSeq = _ctx->oneShotWitnessEnd(cmd);   // [OQWIT] begun by beginSingleTimeCommands, ended here
    VK_CHECK(vkEndCommandBuffer(cmd));
    VkFenceCreateInfo fci = {};
    fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
    VkFence uploadFence;
    VK_CHECK(vkCreateFence(_ctx->device, &fci, nullptr, &uploadFence));
    VkSubmitInfo si = {};
    si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
    si.commandBufferCount = 1;
    si.pCommandBuffers = &cmd;

#ifdef _WIN32
    LARGE_INTEGER bsSubmitA, bsSubmitB;
    QueryPerformanceCounter(&bsSubmitA);
#endif
    // TP device-lost arc: -4 here used to abort() via VK_CHECK. Flag + bail
    // (textures stay content-less; the recovery policy decides exit vs retry).
    // V1-f: aux queue-submit census (createTextureBatch). Named, not lumped --
    // this is exactly the mid-frame CPU-dependency class board  1.3.1's guard
    // exists to catch, and a lumped counter would fail bar P7 for the wrong reason.
    submitcensus::noteAuxSubmit();
    VkResult batchSr = _ctx->withQueue([&] {
        return vkQueueSubmit(_ctx->graphicsQueue, 1, &si, uploadFence);
    });
#ifdef _WIN32
    QueryPerformanceCounter(&bsSubmitB);
#endif
    if (batchSr == VK_ERROR_DEVICE_LOST) {
        _ctx->deviceLostSeen.store(true, std::memory_order_release);
        fprintf(stderr, "[DEVICE-LOST] vkQueueSubmit (createTextureBatch) returned -4\n");
        fflush(stderr);
        vkDestroyFence(_ctx->device, uploadFence, nullptr);
        vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &cmd);
        JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
        vkFreeMemory(_ctx->device, stagingMem, nullptr);
        return handles;
    }
    VK_CHECK(batchSr);
    _ctx->oneShotWitnessSubmitted(oqSeq);   // [OQWIT] host stamp
    // TXSPLIT: the SECOND synchronous stall of the same family, on the OTHER thread. This
    // one is PIN_RENDER (hs-render, under Renderer_ProcessTextureQueue) and surfaces today
    // only as the shipped gpTexQMs column. UINT64_MAX -- no bound at all, unlike the chunk
    // path's 10 s. The bsT2/bsSubmitA/bsSubmitB brackets below already measured it and threw
    // it away except on a >50 ms / count>4 log line; publish it per frame instead.
    const int64_t txBW0 = txsplit::enabled() ? txsplit::now() : 0;
    VkResult batchWr = vkWaitForFences(_ctx->device, 1, &uploadFence, VK_TRUE, UINT64_MAX);
    if (txsplit::enabled()) txsplit::addBatchWait(txBW0, txsplit::now());
    if (batchWr == VK_ERROR_DEVICE_LOST) {
        _ctx->deviceLostSeen.store(true, std::memory_order_release);
        fprintf(stderr, "[DEVICE-LOST] vkWaitForFences (createTextureBatch) returned -4\n");
        fflush(stderr);
        vkDestroyFence(_ctx->device, uploadFence, nullptr);
        vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &cmd);
        JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
        vkFreeMemory(_ctx->device, stagingMem, nullptr);
        return handles;
    }
    VK_CHECK(batchWr);
    vkDestroyFence(_ctx->device, uploadFence, nullptr);
    vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &cmd);

#ifdef _WIN32
    QueryPerformanceCounter(&bsT3); // after fence wait
    float submitOnlyMs = (bsSubmitB.QuadPart - bsSubmitA.QuadPart) * bsToMs;
#endif

    // Phase 4: Cleanup staging + create image views
    JR_vkDestroyBuffer(_ctx->device, staging, nullptr);
    vkFreeMemory(_ctx->device, stagingMem, nullptr);

    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] == INVALID_TEXTURE) continue;
        auto* tex = _texturePool.get(handles[i]);
        tex->view = _ctx->createImageView(tex->image, VK_FORMAT_R8G8B8A8_SRGB, VK_IMAGE_ASPECT_COLOR_BIT);
        tex->dataView=_ctx->createImageView(tex->image,VK_FORMAT_R8G8B8A8_UNORM,VK_IMAGE_ASPECT_COLOR_BIT);
    }

#ifdef _WIN32
    QueryPerformanceCounter(&bsT4);
    float p1 = (bsT1.QuadPart - bsT0.QuadPart) * bsToMs;
    float p2 = (bsT2.QuadPart - bsT1.QuadPart) * bsToMs;
    float p3 = (bsT3.QuadPart - bsT2.QuadPart) * bsToMs;
    float p4 = (bsT4.QuadPart - bsT3.QuadPart) * bsToMs;
    float total = (bsT4.QuadPart - bsT0.QuadPart) * bsToMs;
    // Diagnostic default-OFF (owner directive 2026-09-07; diagnostics never ship
    // default-on). This was ungated: an fopen("a")/fprintf/fclose per batch-sync
    // whenever count>4 (nearly every texture batch) or total>50ms — per-occurrence
    // file I/O and a hitch suspect on a busy/full disk. Opt-IN: OPENGIRL_BATCHSYNC_LOG=1.
    static const bool bsLogOn = [](){ const char* e = og_getenv("OPENGIRL_BATCHSYNC_LOG"); return e && e[0] == '1'; }();
    if (bsLogOn && (total > 50.0f || count > 4)) {
        float fenceWaitMs = p3 - submitOnlyMs;
        FILE* f = fopen("batch_sync_timing.log", "a");
        if (f) {
            fprintf(f, "BATCH-SYNC count=%u total=%.1f createImages=%.1f staging+copy=%.1f submit=%.1f fenceWait=%.1f cleanup=%.1f staging=%llu\n",
                count, total, p1, p2, submitOnlyMs, fenceWaitMs, p4, (unsigned long long)totalStagingSize);
            fclose(f);
        }
    }
#endif

    return handles;
}

// ---------------------------------------------------------------------------
// Deferred font texture upload — CPU-only preparation, no GPU submission.
// Creates VkImages and staging buffer, stores pending copies.
// Call recordPendingFontCopies() to record GPU commands into the scene cmd buffer.
// ---------------------------------------------------------------------------
std::vector<TextureHandle> ResourceManager::prepareFontTextureBatch(
    const TextureBatchItem* items, uint32_t count) {

    std::vector<TextureHandle> handles(count, INVALID_TEXTURE);
    if (count == 0) return handles;

    // Phase 1: Create VkImages and allocate memory
    VkDeviceSize totalStagingSize = 0;
    std::vector<VkDeviceSize> offsets(count, 0);

    for (uint32_t i = 0; i < count; i++) {
        const auto& item = items[i];
        if (!item.rgbaPixels || item.width == 0 || item.height == 0) continue;

        TextureHandle handle = _texturePool.allocate();
        _reflectionRevision.fetch_add(1,std::memory_order_release);
        auto* tex = _texturePool.get(handle);
        if (!tex) continue;

        handles[i] = handle;
        tex->width = item.width;
        tex->height = item.height;

        // Font-only one-mip uploads have identical numeric/color bytes.
        // Mutable compatible views share mip0; each view filters in its own space.
        VkImageCreateInfo fontCI{};fontCI.sType=VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        fontCI.flags=VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT;fontCI.imageType=VK_IMAGE_TYPE_2D;
        fontCI.extent={item.width,item.height,1};fontCI.mipLevels=1;fontCI.arrayLayers=1;
        fontCI.format=VK_FORMAT_R8G8B8A8_SRGB;fontCI.tiling=VK_IMAGE_TILING_OPTIMAL;
        fontCI.usage=VK_IMAGE_USAGE_TRANSFER_DST_BIT|VK_IMAGE_USAGE_SAMPLED_BIT;
        fontCI.samples=VK_SAMPLE_COUNT_1_BIT;fontCI.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
        if(!allocateTextureRoles(tex,fontCI,false)){_texturePool.free(handle);handles[i]=INVALID_TEXTURE;continue;}

        offsets[i] = totalStagingSize;
        totalStagingSize += static_cast<VkDeviceSize>(item.width) * item.height * 4;
        _textureAllocCount++;
        _textureCreateCumulative.fetch_add(1, std::memory_order_relaxed);
    }

    if (totalStagingSize == 0) return handles;

    // Phase 2: Create staging buffer, copy ALL pixel data
    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx->createVkBuffer(totalStagingSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                         VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                         staging, stagingMem);
    void* mapped;
    VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, totalStagingSize, 0, &mapped));
    for (uint32_t i = 0; i < count; i++) {
        if (handles[i] == INVALID_TEXTURE) continue;
        VkDeviceSize imageSize = static_cast<VkDeviceSize>(items[i].width) * items[i].height * 4;
        memcpy(static_cast<uint8_t*>(mapped) + offsets[i], items[i].rgbaPixels,
               static_cast<size_t>(imageSize));
    }
    vkUnmapMemory(_ctx->device, stagingMem);

    // Phase 3: Store pending upload for later recording into the scene command buffer
    _pendingFontUpload.stagingBuffer = staging;
    _pendingFontUpload.stagingMemory = stagingMem;
    _pendingFontUpload.handles = std::move(handles);
    _pendingFontUpload.offsets = std::move(offsets);
    _pendingFontUpload.usesPooledStaging = false;
    _hasPendingFontUpload = true;

    // Create image views immediately (they don't need GPU data to exist)
    for (uint32_t i = 0; i < count; i++) {
        if (_pendingFontUpload.handles[i] == INVALID_TEXTURE) continue;
        auto* tex = _texturePool.get(_pendingFontUpload.handles[i]);
        tex->view = _ctx->createImageView(tex->image, VK_FORMAT_R8G8B8A8_SRGB, VK_IMAGE_ASPECT_COLOR_BIT);
        tex->dataView=_ctx->createImageView(tex->image,VK_FORMAT_R8G8B8A8_UNORM,VK_IMAGE_ASPECT_COLOR_BIT);
    }

    return _pendingFontUpload.handles;
}

void ResourceManager::recordPendingFontCopies(VkCommandBuffer cmd, int frameIndex) {
    if (!_hasPendingFontUpload) return;

    // Transition: UNDEFINED → TRANSFER_DST
    for (size_t i = 0; i < _pendingFontUpload.handles.size(); i++) {
        auto* tex = _texturePool.get(_pendingFontUpload.handles[i]);
        if (!tex) continue;
        VulkanContext::transitionImageLayout(cmd, tex->image,
            VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, 1);
    }

    // Copy staging → images
    for (size_t i = 0; i < _pendingFontUpload.handles.size(); i++) {
        auto* tex = _texturePool.get(_pendingFontUpload.handles[i]);
        if (!tex) continue;
        VkBufferImageCopy region = {};
        region.bufferOffset = _pendingFontUpload.offsets[i];
        region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        region.imageSubresource.layerCount = 1;
        region.imageExtent = { tex->width, tex->height, 1 };
        vkCmdCopyBufferToImage(cmd, _pendingFontUpload.stagingBuffer, tex->image,
                                VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);
    }

    // Transition: TRANSFER_DST → SHADER_READ_ONLY
    for (size_t i = 0; i < _pendingFontUpload.handles.size(); i++) {
        auto* tex = _texturePool.get(_pendingFontUpload.handles[i]);
        if (!tex) continue;
        VulkanContext::transitionImageLayout(cmd, tex->image,
            VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, 1, 1);
    }

    // Global barrier: ensure copies complete before fragment shader reads
    VkMemoryBarrier memBarrier = {};
    memBarrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    memBarrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    memBarrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT,
        VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
        0, 1, &memBarrier, 0, nullptr, 0, nullptr);

    // Queue staging buffer for deferred cleanup
    _stagingCleanup[frameIndex % STAGING_FRAMES].push_back(
        {_pendingFontUpload.stagingBuffer, _pendingFontUpload.stagingMemory});
    _pendingFontUpload.stagingBuffer = VK_NULL_HANDLE;
    _pendingFontUpload.stagingMemory = VK_NULL_HANDLE;
    _pendingFontUpload.handles.clear();
    _pendingFontUpload.offsets.clear();
    _hasPendingFontUpload = false;
}

// Spread opaque RGB outward into transparent (alpha==0) texels so that mip
// generation — a plain box average (BC7 encode compute shader) or a
// VK_FILTER_LINEAR blit, NEITHER of which is alpha-weighted — does not bleed the
// texture's black transparent-region RGB into the kept (alpha >= cutoff) edge
// texels. That bleed is the "black halo / outline" on alpha-cutout foliage
// (leaves, flowers, clover, grass). Only RGB is changed; alpha is left untouched
// so the alpha-mask cutout in gbuffer.frag is unaffected. A few passes spread the
// colour a few texels deep — enough to cover the mip footprints used at view
// distance. No-op for fully-opaque or fully-transparent textures.
static void dilateRGBA(std::vector<uint8_t>& px, uint32_t w, uint32_t h) {
    const size_t n = static_cast<size_t>(w) * h;
    if (w == 0 || h == 0 || px.size() < n * 4) return;

    std::vector<uint8_t> valid(n);
    bool anyTransparent = false, anyOpaque = false;
    for (size_t i = 0; i < n; ++i) {
        bool op = px[i * 4 + 3] != 0;
        valid[i] = op ? 1 : 0;
        anyOpaque      = anyOpaque || op;
        anyTransparent = anyTransparent || !op;
    }
    if (!anyTransparent || !anyOpaque) return;  // nothing to dilate

    // (off-thread texconv: stripped the [EDGE] foliage-investigation diagnostic —
    // a full extra per-pixel edge-analysis pass + stdout fflush per texture. Pure
    // measurement, no functional effect. This function now also runs on the 8
    // decode workers, where per-texture stdout would 8-way-serialize on the lock.)

    const int MAX_PASSES = 8;  // dilation depth in texels
    std::vector<uint8_t> nextValid = valid;
    for (int pass = 0; pass < MAX_PASSES; ++pass) {
        bool filledAny = false;
        for (uint32_t y = 0; y < h; ++y) {
            for (uint32_t x = 0; x < w; ++x) {
                size_t i = static_cast<size_t>(y) * w + x;
                if (valid[i]) continue;
                int rs = 0, gs = 0, bs = 0, cnt = 0;
                for (int dy = -1; dy <= 1; ++dy) {
                    int ny = static_cast<int>(y) + dy;
                    if (ny < 0 || ny >= static_cast<int>(h)) continue;
                    for (int dx = -1; dx <= 1; ++dx) {
                        if (dx == 0 && dy == 0) continue;
                        int nx = static_cast<int>(x) + dx;
                        if (nx < 0 || nx >= static_cast<int>(w)) continue;
                        size_t j = static_cast<size_t>(ny) * w + nx;
                        if (!valid[j]) continue;  // sample only prior-pass-valid texels
                        rs += px[j * 4 + 0];
                        gs += px[j * 4 + 1];
                        bs += px[j * 4 + 2];
                        ++cnt;
                    }
                }
                if (cnt > 0) {
                    px[i * 4 + 0] = static_cast<uint8_t>(rs / cnt);
                    px[i * 4 + 1] = static_cast<uint8_t>(gs / cnt);
                    px[i * 4 + 2] = static_cast<uint8_t>(bs / cnt);
                    // alpha (px[i*4+3]) intentionally left unchanged
                    nextValid[i] = 1;
                    filledAny = true;
                }
            }
        }
        if (!filledAny) break;
        valid = nextValid;
    }
}

// off-thread texconv: the EXACT per-pixel convert (components 1/2/3/4 -> RGBA) +
// dilateRGBA that createTextureExBatch used to run on the render thread, factored
// out so the decode workers (TextureManager::queueUpload) can run it instead.
// flipY is ALWAYS false on this path (LLImageRaw bottom-up matches the Vulkan UV
// convention), so there is NO Y-flip here. Pure CPU, no Vulkan, no shared state ->
// reentrant / safe to call from any of the 8 decode worker threads.
void ResourceManager::convertAndDilateToRGBA(const uint8_t* data, uint32_t width,
                                             uint32_t height, uint32_t components,
                                             std::vector<uint8_t>& outRGBA, std::vector<uint8_t>* outLinear) {
    outRGBA.resize(static_cast<size_t>(width) * height * 4);
    const uint32_t srcRowBytes = width * components;
    const uint32_t dstRowBytes = width * 4;
    for (uint32_t y = 0; y < height; y++) {
        const uint8_t* srcRow = data + static_cast<size_t>(y) * srcRowBytes;  // no flip
        uint8_t* dstRow = outRGBA.data() + static_cast<size_t>(y) * dstRowBytes;
        for (uint32_t x = 0; x < width; x++) {
            const uint8_t* sp = srcRow + x * components;
            uint8_t* dp = dstRow + x * 4;
            switch (components) {
                case 4:
                    dp[0] = sp[0]; dp[1] = sp[1]; dp[2] = sp[2]; dp[3] = sp[3];
                    break;
                case 3:
                    dp[0] = sp[0]; dp[1] = sp[1]; dp[2] = sp[2]; dp[3] = 255;
                    break;
                case 2:
                    dp[0] = sp[0]; dp[1] = sp[0]; dp[2] = sp[0]; dp[3] = sp[1];
                    break;
                case 1:
                    dp[0] = sp[0]; dp[1] = sp[0]; dp[2] = sp[0]; dp[3] = 255;
                    break;
            }
        }
    }
    // Same dilation createTextureExBatch applied (foliage black-halo fix), now done
    // on the worker thread.
    if(outLinear)*outLinear=outRGBA;
    dilateRGBA(outRGBA, width, height);
    if(outLinear && *outLinear==outRGBA)std::vector<uint8_t>().swap(*outLinear);
}

std::vector<TextureHandle> ResourceManager::createTextureExBatch(
    const TextureExBatchItem* items, uint32_t count) {

    // Convert each item to RGBA with optional Y-flip, then delegate to createTextureBatch
    std::vector<std::vector<uint8_t>> rgbaBuffers(count), linearBuffers(count);
    std::vector<TextureBatchItem> batchItems(count);

    for (uint32_t i = 0; i < count; i++) {
        const auto& item = items[i];
        /* TAM T2: class + provenance ride along on EVERY item (nullptr for the
         * ordinary ones), because the recording pass needs to know which uploads
         * are bakes whether or not they came from the cache. */
        batchItems[i].roleUUID         = item.roleUUID;
        batchItems[i].dataCompanion    = item.dataCompanion;
        batchItems[i].numericOnly      = item.numericOnly;
        batchItems[i].allSizes         = item.allSizes;
        batchItems[i].bakeUuid         = item.bakeUuid;
        batchItems[i].bakeDiscardLevel = item.bakeDiscardLevel;

        /* TAM T2 HIT: the payload is compressed blocks, so there is nothing to
         * convert and nothing to dilate. Hand them straight through -- this is
         * the entire CPU cost of a cache hit on the render thread. */
        if (item.bc7Blocks && item.bc7BlockBytes > 0 && item.bc7MipLevels > 0) {
            batchItems[i].width         = item.width;
            batchItems[i].height        = item.height;
            batchItems[i].rgbaPixels    = nullptr;
            batchItems[i].bc7Blocks     = item.bc7Blocks;
            batchItems[i].bc7BlockBytes = item.bc7BlockBytes;
            batchItems[i].bc7MipLevels  = item.bc7MipLevels;
            continue;
        }

        if (!item.pixels || item.components == 0 || item.components > 4 ||
            item.width == 0 || item.height == 0) {
            batchItems[i].width = 0;
            batchItems[i].height = 0;
            batchItems[i].rgbaPixels = nullptr;
            continue;
        }

        // off-thread texconv: the decode worker already produced RGBA+dilated pixels
        // (components==4). Skip the per-pixel convert loop AND dilateRGBA and point
        // straight at the worker's buffer — avoids a double-dilate and the redundant
        // rgbaBuffers copy. (Lifetime of item.pixels across the batch is the same
        // guarantee the non-preConverted src read already relies on.)
        if (item.preConverted) {
            batchItems[i].width = item.width;
            batchItems[i].height = item.height;
            batchItems[i].rgbaPixels = item.pixels;
            batchItems[i].linearPixels = item.linearPixels;
            continue;
        }

        const uint8_t* src = static_cast<const uint8_t*>(item.pixels);
        uint32_t srcRowBytes = item.width * item.components;
        uint32_t dstRowBytes = item.width * 4;

        rgbaBuffers[i].resize(static_cast<size_t>(item.width) * item.height * 4);

        for (uint32_t y = 0; y < item.height; y++) {
            uint32_t srcY = item.flipY ? (item.height - 1 - y) : y;
            const uint8_t* srcRow = src + srcY * srcRowBytes;
            uint8_t* dstRow = rgbaBuffers[i].data() + y * dstRowBytes;

            for (uint32_t x = 0; x < item.width; x++) {
                const uint8_t* sp = srcRow + x * item.components;
                uint8_t* dp = dstRow + x * 4;

                switch (item.components) {
                    case 4:
                        dp[0] = sp[0]; dp[1] = sp[1]; dp[2] = sp[2]; dp[3] = sp[3];
                        break;
                    case 3:
                        dp[0] = sp[0]; dp[1] = sp[1]; dp[2] = sp[2]; dp[3] = 255;
                        break;
                    case 2:
                        dp[0] = sp[0]; dp[1] = sp[0]; dp[2] = sp[0]; dp[3] = sp[1];
                        break;
                    case 1:
                        dp[0] = sp[0]; dp[1] = sp[0]; dp[2] = sp[0]; dp[3] = 255;
                        break;
                }
            }
        }

        // Dilate opaque RGB into transparent texels so mip-gen doesn't bleed
        // black into alpha-cutout edges (foliage "black halo" fix).
        // RICH2 MAT1: a numeric-only item reads only the undilated pixels (no dilate);
        // a colour-only, non-bake item never reads them (no copy, no compare).
        const bool wantLinear = item.dataCompanion || item.bakeUuid;
        if (item.numericOnly && !item.bakeUuid) {
            batchItems[i].linearPixels = nullptr;
        } else {
        if (wantLinear) linearBuffers[i]=rgbaBuffers[i];
        dilateRGBA(rgbaBuffers[i], item.width, item.height);
        if(wantLinear && linearBuffers[i]==rgbaBuffers[i])linearBuffers[i].clear();
        batchItems[i].linearPixels=linearBuffers[i].empty() ? nullptr : linearBuffers[i].data();
        }

        batchItems[i].width = item.width;
        batchItems[i].height = item.height;
        batchItems[i].rgbaPixels = rgbaBuffers[i].data();
    }

    return createTextureBatch(batchItems.data(), count);
}

// P10E: Record deferred texture copy commands into the main frame command buffer.
// Called from VulkanEngine::endFrame() BEFORE the render graph, so the copies
// complete (via barrier) before any fragment shader reads the new textures.
void ResourceManager::recordPendingTextureCopies(VkCommandBuffer cmd, int frameIndex) {
    if (!_hasPendingUpload) return;
    // CHUNKASYNC G1: the per-slot BC7 block cursor is reset EXACTLY ONCE per frame,
    // here and at flushPendingUploadsChunked entry. This path records the whole batch
    // in one call, so the cursor behaves exactly as the old function-local did.
    if (frameIndex >= 0) _bc7BlockUsed[static_cast<uint32_t>(frameIndex) % FRAMES_IN_FLIGHT] = 0;
    ++_chunkOracleFlush; _chunkOracleSeq = 0;
    recordPendingTextureCopiesRange(cmd, frameIndex, 0, _pendingUpload.handles.size());
    finishPendingUpload(frameIndex);
}

// TP device-lost arc (2026-06-10): submit the pending upload in bounded chunks,
// each in its own command buffer. Keeps every GPU submission far below the ~2s
// Windows TDR window — the un-chunked path put up to 128 textures × mip-blit
// chains + BC7 encodes INTO THE FRAME SUBMISSION next to a 300ms cold-load
// render (the TDR packet). ⚠ THE PACKET BOUND IS THE CHUNK SIZE AND THE
// PER-CHUNK SUBMIT. It was never the CPU wait, which is why CHUNKASYNC could
// delete the wait without touching the TDR fix.
//
// CHUNKASYNC (2026-08-19, R73 / rung 2b): this comment used to end
// "each ... completed (fence-waited) before the next records. CPU fence-waits
// before the frame submits ⇒ full ordering". Both clauses named real
// guarantees, and both have been re-provided rather than dropped:
//   - "before the next RECORDS" was the cross-chunk WAR on _bc7BlockBuffers[fi]
//     (runningBlocks was a function-local restarting at 0 every chunk). Now
//     structural: the per-slot cumulative cursor _bc7BlockUsed[fi].
//   - "before the frame submits ⇒ full ordering" is provided by the barrier
//     that closes every chunk command buffer, whose second synchronization
//     scope covers all LATER-SUBMITTED commands on the same queue — the frame
//     submit among them. The extra ALL_COMMANDS barrier below makes that
//     unconditional.
// Consumer-side recycles (staging pool, deferred staging destroy, readback
// mirror) are gated by awaitChunkUploads(). OPENGIRL_CHUNK_ASYNC=0 restores the
// synchronous per-chunk waits exactly.
//
// Retention note: retireChunkUploads() runs at flush ENTRY, so on a long settled
// stretch with no uploads the last burst's command buffers stay allocated until
// the next flush (or cleanup()). Bounded by one flush's chunk count (<=8 for a
// 128-texture batch) — retention, not a leak, and freeing them from anywhere
// else would move a command-pool operation off the engine thread.
void ResourceManager::flushPendingUploadsChunked(int frameIndex, uint32_t maxPerSubmit) {
    if (!_hasPendingUpload) return;
    const size_t n = _pendingUpload.handles.size();
    if (maxPerSubmit == 0) maxPerSubmit = n ? static_cast<uint32_t>(n) : 1;
    // CHUNKASYNC G1: reset the per-slot BC7 block cursor ONCE per frame, before any
    // chunk records. Every chunk of this frame then claims a DISJOINT block range —
    // which is the guarantee the removed per-chunk fence used to provide by
    // serialisation. PIN_SEQ(bc7-block-cursor): resetting this per chunk is the bug.
    const uint32_t slot = (frameIndex >= 0)
        ? (static_cast<uint32_t>(frameIndex) % FRAMES_IN_FLIGHT) : 0u;
    if (frameIndex >= 0) _bc7BlockUsed[slot] = 0;
    ++_chunkOracleFlush; _chunkOracleSeq = 0;
    const bool async = _chunkAsyncLive;
    // Reclaim command buffers whose chunk has completed. Check-not-wait: this never
    // blocks, and the completion it is reading was already guaranteed by the
    // render-thread gate a full frame-in-flight cycle ago.
    if (async) retireChunkUploads();
    for (size_t begin = 0; begin < n; begin += maxPerSubmit) {
        const size_t end = std::min(n, begin + static_cast<size_t>(maxPerSubmit));

        VkCommandBufferAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
        ai.commandPool = _ctx->commandPool;
        ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
        ai.commandBufferCount = 1;
        VkCommandBuffer cmd = VK_NULL_HANDLE;
        VK_CHECK(vkAllocateCommandBuffers(_ctx->device, &ai, &cmd));
        VkCommandBufferBeginInfo bi = {};
        bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
        bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
#ifdef JOINT_NATIVE_RECORDER
        VK_CHECK(jr::vkBegin(cmd, &bi));
#else
        VK_CHECK(vkBeginCommandBuffer(cmd, &bi));
#endif

        // TXSPLIT: record wall (:5661). Includes vkEndCommandBuffer below because that is
        // where the driver actually closes out the recorded chain -- excluding it would
        // silently push real record cost into txcChunkResidMs.
        const int64_t txRec0 = txsplit::enabled() ? txsplit::now() : 0;
        // [GQWIT 2026-12-04] chunked uploads (BC7 encode inside) are their own graphics-queue submits AHEAD of this
        // frame's primary = step 0. BEGIN on every chunk, END only after the LAST chunk: an earlier chunk's END would
        // mask a later chunk's hang.
        const uint32_t gqF = static_cast<uint32_t>(g_gpuRecordStamp.load(std::memory_order_relaxed));
        gpufx::gqwitMark(cmd, static_cast<uint32_t>(frameIndex), gqF, gpufx::kGqUploadChunks, false, "uploadChunks(bc7)");
        recordPendingTextureCopiesRange(cmd, frameIndex, begin, end);
        if (end >= n) gpufx::gqwitMark(cmd, static_cast<uint32_t>(frameIndex), gqF, gpufx::kGqUploadChunks, true, "uploadChunks(bc7)");

        /* CHUNKASYNC G2 belt. recordPendingTextureCopiesRange already closes with a
         * TRANSFER_WRITE -> SHADER_READ barrier at TRANSFER -> FRAGMENT_SHADER, and a
         * pipeline barrier's SECOND synchronization scope covers every command that
         * occurs LATER IN SUBMISSION ORDER on the same queue — including this frame's
         * own submit, which goes to the same _ctx->graphicsQueue strictly afterwards.
         * That is already enough for the fragment reads. This extra barrier widens the
         * destination scope to ALL_COMMANDS so the guarantee does not quietly depend on
         * "every frame happens to contain fragment work". One barrier per chunk, ~117
         * chunks per leg. Async only: the OFF arm must stay byte-identical. */
        if (async) {
            VkMemoryBarrier vis = {};
            vis.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
            vis.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
            vis.dstAccessMask = VK_ACCESS_MEMORY_READ_BIT;
            vkCmdPipelineBarrier(cmd,
                VK_PIPELINE_STAGE_TRANSFER_BIT,
                VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,
                0, 1, &vis, 0, nullptr, 0, nullptr);
        }

#ifdef JOINT_NATIVE_RECORDER
        VK_CHECK(jr::vkEnd(cmd));
#else
        VK_CHECK(vkEndCommandBuffer(cmd));
#endif
        if (txsplit::enabled()) txsplit::addChunkRec(txRec0, txsplit::now());
        VkFence fence = VK_NULL_HANDLE;
        if (!async) {
            VkFenceCreateInfo fci = {};
            fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
            VK_CHECK(vkCreateFence(_ctx->device, &fci, nullptr, &fence));
        }
        // CHUNKASYNC: one monotonic timeline value per chunk. Ascending by
        // construction, which is what makes the PIN_SEQ(chunk-retire) scan exact.
        const uint64_t sigValue = async ? ++_chunkTimelineNext : 0;
        VkTimelineSemaphoreSubmitInfo tsi = {};
        tsi.sType = VK_STRUCTURE_TYPE_TIMELINE_SEMAPHORE_SUBMIT_INFO;
        tsi.signalSemaphoreValueCount = 1;
        tsi.pSignalSemaphoreValues = &sigValue;
        VkSubmitInfo si = {};
        si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
        si.commandBufferCount = 1;
        si.pCommandBuffers = &cmd;
        if (async) {
            si.pNext = &tsi;
            si.signalSemaphoreCount = 1;
            si.pSignalSemaphores = &_chunkTimeline;
        }
        submitcensus::noteAuxSubmit();   // V1-f: aux census (upload-chunk path)
        // TXSPLIT: submit wall. withQueue() takes the queue mutex, so this span includes
        // any contention against hs-render's createTextureBatch submit -- which is the
        // honest accounting: that contention IS engine-thread stall time.
        const int64_t txSub0 = txsplit::enabled() ? txsplit::now() : 0;
        VkResult sr = _ctx->withQueue([&] {
#ifdef JOINT_NATIVE_RECORDER
            const auto result=jr::submit(_ctx->graphicsQueue,1,&si,fence,4,slot,0);
            jr::resourceQueuedSubmission(_ctx->graphicsQueue,&si,fence,result);
            return result;
#else
            return vkQueueSubmit(_ctx->graphicsQueue, 1, &si, fence);
#endif
        });
        if (txsplit::enabled()) txsplit::addChunkSub(txSub0, txsplit::now());
        if (sr == VK_ERROR_DEVICE_LOST) {
            _ctx->deviceLostSeen.store(true, std::memory_order_release);
            fprintf(stderr, "[DEVICE-LOST] upload-chunk submit returned -4 (chunk %zu..%zu of %zu)\n",
                    begin, end, n);
            fflush(stderr);
            if (fence != VK_NULL_HANDLE) vkDestroyFence(_ctx->device, fence, nullptr);
            vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &cmd);
            break;
        }
        VK_CHECK(sr);

        if (async) {
            /* ***THE RUNG***. The synchronous vkWaitForFences that used to stand here
             * was 93.61 % of txcPendMs on chunked frames (TXSPLIT, 1 912 ms per
             * TestVenue_repair leg) and was pure CPU round-trip latency: chunkWait
             * regressed on texture count, mip count and chunk count all give NEGATIVE
             * slopes with R^2 < 0.03, so there was no GPU work hiding behind it.
             *
             * What it protected, and where each guarantee went (full table in
             * _CHUNKASYNC_RESULT_2026-08-19.md):
             *   G1 cross-chunk WAR on _bc7BlockBuffers[fi]  -> _bc7BlockUsed[fi], the
             *      per-slot cumulative block cursor: chunks no longer alias at all.
             *   G2 texels resident before this frame's reads -> the in-command-buffer
             *      barrier + the ALL_COMMANDS widening above (submission-order scope).
             *   G3 pooled staging slot recycle              -> awaitChunkUploads() at
             *   G4 non-pooled staging destroy                  cleanupStagingBuffers().
             *   G4b readback-mirror drain                   -> awaitChunkUploads() at
             *                                                  drainBC7Readback().
             *   G5 TDR packet bound                         -> the chunk size and the
             *      per-chunk submit, both untouched. THIS IS NOT WHAT THE WAIT DID.
             *   G6 device-lost / 10s hang bound             -> the submit check above
             *      plus the same 10s bound on the timeline wait.
             *   G7 command-buffer lifetime                  -> _chunkRetire, drained
             *      check-not-wait on the ENGINE thread (the command pool has no mutex;
             *      the free must not move lanes).
             * The txsplit chunk-wait stamp is deliberately NOT emitted here: the
             * column must read 0 in this arm, and txcLateWaitMs must carry anything
             * that merely relocated. */
            _chunkRetire.push_back({cmd, sigValue});
            _chunkTimelineTarget[slot].store(sigValue, std::memory_order_release);
            continue;
        }

        // 10s bound: a ≤maxPerSubmit-texture transfer chunk that can't finish in
        // 10s means the device is hung/resetting — treat as device loss rather
        // than blocking the render thread forever.
        // TXSPLIT: ***THE READ***. This synchronous CPU stall on the ENGINE FRAME THREAD,
        // inside endFrameBody, is what the render thread is parked on in engineThreadHandoff
        // (vk_engine.cpp:9407, CV wait :9417) via callerMutationBarrier. P-2 = the share of
        // crTexCopyMs that lands here, and it selected this rung.
        const int64_t txWait0 = txsplit::enabled() ? txsplit::now() : 0;
        VkResult wr = vkWaitForFences(_ctx->device, 1, &fence, VK_TRUE, 10ull * 1000000000ull);
#ifdef JOINT_NATIVE_RECORDER
        jr::resourceQueuedCompletion(3,jr::bits(fence),1,wr);
#endif
        if (txsplit::enabled()) txsplit::addChunkWait(txWait0, txsplit::now());
        vkDestroyFence(_ctx->device, fence, nullptr);
        vkFreeCommandBuffers(_ctx->device, _ctx->commandPool, 1, &cmd);
        if (wr == VK_ERROR_DEVICE_LOST || wr == VK_TIMEOUT) {
            _ctx->deviceLostSeen.store(true, std::memory_order_release);
            fprintf(stderr, "[DEVICE-LOST] upload-chunk fence wait returned %d (chunk %zu..%zu of %zu)\n",
                    (int)wr, begin, end, n);
            fflush(stderr);
            break;
        }
    }
    finishPendingUpload(frameIndex);
}

// Body of the deferred-upload recording, restricted to _pendingUpload entries
// [begin,end). All four RGBA passes + the BC7 block iterate the same slice.
void ResourceManager::recordPendingTextureCopiesRange(VkCommandBuffer cmd, int frameIndex,
                                                      size_t begin, size_t end) {
    // TXSPLIT: textures flushed this frame. Counted HERE, not in the chunk loop, so the
    // count covers BOTH the chunked and the in-frame branch of vk_engine.cpp:8356 -- which
    // is what makes oracle 3 (Sum txcTexN == Sum texUpDoneInFr) a real cross-check rather
    // than a check of one path against itself.
    if (txsplit::enabled()) txsplit::addTex(static_cast<uint32_t>(end - begin));

    for(unsigned role=0;role<2;++role) {
    // Transition ALL mip levels: UNDEFINED → TRANSFER_DST
    // M1b-1: BC7 handles are handled in their own block below (their staging bytes
    // are first consumed by the compute encoder, NOT copied straight to the image).
    for (size_t i = begin; i < end; i++) {
        auto* source = _texturePool.get(_pendingUpload.handles[i]);
        if(!source || (role && !source->dataImage))continue;
        InternalTexture roleTexture=*source;
        if(role)roleTexture.image=source->dataImage;
        auto* tex=&roleTexture;
        if (!tex || tex->isBC7) continue;
        if (tex->image == VK_NULL_HANDLE || tex->width == 0 || tex->height == 0 || tex->mipLevels == 0 || tex->mipLevels > 14) {
            if (tex) fprintf(stdout, "[MIP-BLIT] SKIPPED invalid handle idx=%zu (image=%p w=%u h=%u mips=%u)\n",
                             i, (void*)tex->image, tex->width, tex->height, tex->mipLevels);
            continue;
        }
        VulkanContext::transitionImageLayout(cmd, tex->image,
            VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, tex->mipLevels);
    }

    // Copy staging → mip level 0
    for (size_t i = begin; i < end; i++) {
        auto* source = _texturePool.get(_pendingUpload.handles[i]);
        if(!source || (role && !source->dataImage))continue;
        InternalTexture roleTexture=*source;
        if(role)roleTexture.image=source->dataImage;
        auto* tex=&roleTexture;
        if (!tex || tex->isBC7) continue;  // M1b-1: BC7 copied from block buffer below
        if (tex->image == VK_NULL_HANDLE || tex->width == 0 || tex->height == 0) continue;

        VkBufferImageCopy region = {};
        region.bufferOffset = role ? _pendingUpload.dataOffsets[i] : _pendingUpload.offsets[i];
        region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        region.imageSubresource.mipLevel = 0;
        region.imageSubresource.baseArrayLayer = 0;
        region.imageSubresource.layerCount = 1;
        region.imageExtent.width = tex->width;
        region.imageExtent.height = tex->height;
        region.imageExtent.depth = 1;
#ifdef JOINT_NATIVE_RECORDER
        jr::resourceQueuedCopy(cmd, _pendingUpload.stagingBuffer, tex->image,
#else
        vkCmdCopyBufferToImage(cmd, _pendingUpload.stagingBuffer, tex->image,
#endif
                                VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);
    }

    // Generate mipmaps via blit chain for each texture
    // LOGQ R1 (2026-10-30): the per-chunk "[MIP-BLIT] generating mips" print + fflush that sat
    // here is deleted (886-924 lines a leg, a frame-path diagnostic shipped default-on).
    uint32_t txMipBlits = 0;   // TXSPLIT: exact vkCmdBlitImage count, plain local (no atomics in the loop)
    for (size_t i = begin; i < end; i++) {
        auto* source = _texturePool.get(_pendingUpload.handles[i]);
        if(!source || (role && !source->dataImage))continue;
        InternalTexture roleTexture=*source;
        if(role)roleTexture.image=source->dataImage;
        auto* tex=&roleTexture;
        if (!tex || tex->isBC7) continue;  // M1b-1: BC7 is mip0-only, no blit chain
        if (tex->mipLevels <= 1) continue;
        if (tex->image == VK_NULL_HANDLE || tex->width == 0 || tex->height == 0 || tex->mipLevels > 14) {
            fprintf(stdout, "[MIP-BLIT] SKIPPED invalid handle idx=%zu (image=%p w=%u h=%u mips=%u)\n",
                    i, (void*)tex->image, tex->width, tex->height, tex->mipLevels);
            fflush(stdout);
            continue;
        }

        int32_t mipWidth = static_cast<int32_t>(tex->width);
        int32_t mipHeight = static_cast<int32_t>(tex->height);

        for (uint32_t mip = 1; mip < tex->mipLevels; mip++) {
            // Transition mip-1 from TRANSFER_DST → TRANSFER_SRC (source for blit)
            VkImageMemoryBarrier barrier = {};
            barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
            barrier.image = tex->image;
            barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
            barrier.subresourceRange.baseMipLevel = mip - 1;
            barrier.subresourceRange.levelCount = 1;
            barrier.subresourceRange.baseArrayLayer = 0;
            barrier.subresourceRange.layerCount = 1;
            barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
            barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
            barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
            barrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;

            JR_QUEUED_BARRIER(cmd,
                VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0,
                0, nullptr, 0, nullptr, 1, &barrier);

            // Blit mip-1 → mip (half size)
            int32_t nextWidth = mipWidth > 1 ? mipWidth / 2 : 1;
            int32_t nextHeight = mipHeight > 1 ? mipHeight / 2 : 1;

            VkImageBlit blit = {};
            blit.srcOffsets[0] = {0, 0, 0};
            blit.srcOffsets[1] = {mipWidth, mipHeight, 1};
            blit.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
            blit.srcSubresource.mipLevel = mip - 1;
            blit.srcSubresource.baseArrayLayer = 0;
            blit.srcSubresource.layerCount = 1;
            blit.dstOffsets[0] = {0, 0, 0};
            blit.dstOffsets[1] = {nextWidth, nextHeight, 1};
            blit.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
            blit.dstSubresource.mipLevel = mip;
            blit.dstSubresource.baseArrayLayer = 0;
            blit.dstSubresource.layerCount = 1;

            vkCmdBlitImage(cmd,
                tex->image, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                tex->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                1, &blit, VK_FILTER_LINEAR);
            ++txMipBlits;   // TXSPLIT

            // Transition mip-1 from TRANSFER_SRC → SHADER_READ_ONLY (done with it)
            barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
            barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
            barrier.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
            barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;

            JR_QUEUED_BARRIER(cmd,
                VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0,
                0, nullptr, 0, nullptr, 1, &barrier);

            mipWidth = nextWidth;
            mipHeight = nextHeight;
        }

        // Transition the last mip level from TRANSFER_DST → SHADER_READ_ONLY
        VkImageMemoryBarrier lastBarrier = {};
        lastBarrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        lastBarrier.image = tex->image;
        lastBarrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        lastBarrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        lastBarrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        lastBarrier.subresourceRange.baseMipLevel = tex->mipLevels - 1;
        lastBarrier.subresourceRange.levelCount = 1;
        lastBarrier.subresourceRange.baseArrayLayer = 0;
        lastBarrier.subresourceRange.layerCount = 1;
        lastBarrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        lastBarrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        lastBarrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        lastBarrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;

        JR_QUEUED_BARRIER(cmd,
            VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0,
            0, nullptr, 0, nullptr, 1, &lastBarrier);
    }

    if (txsplit::enabled()) txsplit::addMips(txMipBlits);   // TXSPLIT: one atomic per range, not per blit

    // Handle textures with mipLevels == 1 (shouldn't happen with normal RGBA textures, but safety)
    // M1b-1: skip BC7 — its single-mip image is transitioned inside the BC7 block below.
    for (size_t i = begin; i < end; i++) {
        auto* source = _texturePool.get(_pendingUpload.handles[i]);
        if(!source || (role && !source->dataImage))continue;
        InternalTexture roleTexture=*source;
        if(role)roleTexture.image=source->dataImage;
        auto* tex=&roleTexture;
        if (!tex || tex->isBC7) continue;
        if (tex->mipLevels > 1) continue;
        VulkanContext::transitionImageLayout(cmd, tex->image,
            VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, 1, 1);
    }

    }
    // -----------------------------------------------------------------------
    // M1b-1: GPU BC7 encode + block→image copy block. Clearly separated from the
    // RGBA path above so that path is byte-for-byte unchanged when no BC7 items
    // are present. All barriers for this block are recorded here (the encoder
    // owns NONE — see bc7_encoder.h contract).
    // -----------------------------------------------------------------------
    /* TAM T2: the block below used to be reachable only with a live encoder,
     * because encoding was the only reason to enter it. A CACHE HIT enters it
     * with nothing to encode -- its blocks are already in the staging buffer and
     * only need copying to the image. So the gate is now "is there BC7 work",
     * and the encoder check moved down onto the encode step itself. Without this
     * split a hit on a box whose encoder failed to initialise would create a BC7
     * image and never fill it. */
    bool tamHasPreEncoded = false;
    for (size_t i = begin; i < end && i < _pendingUpload.tam.size(); i++) {
        if (_pendingUpload.tam[i].preEncoded) { tamHasPreEncoded = true; break; }
    }
    const bool bc7EncoderLive = (_bc7Encoder != nullptr) && _bc7Encoder->ready();
    if (bc7EncoderLive || tamHasPreEncoded) {
        // Pass 1: collect BC7 encode items — one per (texture, mipLevel). Each mip is
        // encoded directly from the texture's mip-0 RGBA (footprint=2^L box-downsample
        // in the shader). Block offsets are packed densely across all mips of all
        // textures. A parallel bc7Copies records where each mip's blocks must land.
        std::vector<BC7EncodeItem> bc7Items;
        struct BC7CopyTarget {
            unsigned role=0;
            TextureHandle handle;
            uint32_t level;
            uint32_t mw, mh;        // this mip's texel extent (output)
            uint32_t dstBlocks;     // this mip's block start in the block buffer
            /* TAM T2: which buffer this mip's blocks live in. Pre-encoded mips
             * are sourced from the STAGING buffer at an absolute byte offset;
             * freshly encoded ones from _bc7BlockBuffers[fi] at dstBlocks*16.
             * Carrying the source per-copy (instead of branching in the copy
             * loop on a second lookup) keeps the copy pass a straight walk. */
            bool         fromStaging = false;
            VkDeviceSize srcByteOffset = 0;
        };
        std::vector<BC7CopyTarget> bc7Copies;
        /* CHUNKASYNC G1 — THE CURSOR THAT USED TO BE A FUNCTION-LOCAL ZERO.
         * flushPendingUploadsChunked calls this function once PER CHUNK for the same
         * frame slot. With `runningBlocks = 0` here, chunk k+1's compute encode wrote
         * block 0 straight over chunk k's blocks in _bc7BlockBuffers[fi] — safe only
         * because chunk k had been fence-waited to completion first. That fence is
         * gone, so the cursor is now cumulative per slot and chunks claim DISJOINT
         * ranges. The 32MB scratch was sized for exactly this whole-batch bound
         * (MAX_STAGING_BYTES 64MB => mip0 blocks <= 16MB, +1/3 for the chain ~21.3MB);
         * the overflow guard below is the pre-registered oracle O-1 for that claim.
         * SYNCHRONOUS ARM IS BYTE-IDENTICAL: !_chunkAsyncLive still starts at 0. */
        const uint32_t bcSlot = (frameIndex >= 0)
            ? (static_cast<uint32_t>(frameIndex) % FRAMES_IN_FLIGHT) : 0u;
        const bool bcCumulative = _chunkAsyncLive && !chunkasync::sabotage();
        uint32_t runningBlocks = bcCumulative ? _bc7BlockUsed[bcSlot] : 0u;
        const uint32_t bcRangeStart = runningBlocks;   // oracle O-2: this call's claim
        bool overflowed = false;
        for (size_t i = begin; i < end; i++) {
            auto* tex = _texturePool.get(_pendingUpload.handles[i]);
            if (!tex || !tex->isBC7) continue;
            if (tex->image == VK_NULL_HANDLE || tex->width == 0 || tex->height == 0) continue;

            /* TAM T2 HIT: no encode item, no block-buffer space consumed. Walk the
             * same mip chain and point each level at its slice of the staged
             * payload. The offset arithmetic is IDENTICAL to the encode path's
             * (dense 16-byte blocks, ceil(mw/4) x ceil(mh/4) per level) because
             * tam::blockBytesForMipChain() is the one formula that produced the
             * file -- if these ever diverge the image is silently corrupt, which
             * is exactly what the pixel oracle is for. */
            const bool itemPreEncoded =
                (i < _pendingUpload.tam.size()) && _pendingUpload.tam[i].preEncoded;
            if (itemPreEncoded) {
                VkDeviceSize rel = 0;
                for(unsigned role=0;role<2;++role) for (uint32_t L = 0; L < tex->mipLevels; L++) {
                    const uint32_t mw = std::max(1u, tex->width  >> L);
                    const uint32_t mh = std::max(1u, tex->height >> L);
                    const uint32_t blockCount = ((mw + 3u) / 4u) * ((mh + 3u) / 4u);
                    // RICH2 MAT1: a numeric-only image takes the payload's linear-data
                    // chain (the second one) into its single image (copy role 0).
                    if (tex->numericOnly && role == 0) { rel += static_cast<VkDeviceSize>(blockCount) * 16u; continue; }
                    BC7CopyTarget ct;
                    ct.handle        = _pendingUpload.handles[i];
                    ct.role = tex->numericOnly ? 0u : role;
                    ct.level         = L;
                    ct.mw            = mw;
                    ct.mh            = mh;
                    ct.dstBlocks     = 0;                       // unused when fromStaging
                    ct.fromStaging   = true;
                    ct.srcByteOffset = _pendingUpload.offsets[i] + rel;
                    bc7Copies.push_back(ct);
                    rel += static_cast<VkDeviceSize>(blockCount) * 16u;
                }
                continue;
            }
            if (!bc7EncoderLive) continue;   // nothing can encode this item

            const uint32_t srcOffsetTexels =
                static_cast<uint32_t>(_pendingUpload.offsets[i] / 4); // bytes → texels (uints)
            /* RICH2 MAT1 (bc7EncodeRoles): encode only chains something reads. Role 1
             * has a destination only when a companion image exists; a BAKE keeps it
             * because the TAM tee caches the full colour+linear payload. Since 6677de103
             * every colour-only texture still encoded a role-1 chain into the scratch
             * that no copy ever read -- half the encoder's work and scratch space. A
             * numeric-only texture encodes ONE chain, numeric-averaged from the
             * undilated payload, into its single (UNORM) image as role 0. The
             * createTextureBatch admission prices exactly these chains. */
            const bool itemBake = (i < _pendingUpload.tam.size()) && _pendingUpload.tam[i].isBake;

            for(unsigned role=0;role<2;++role) for (uint32_t L = 0; L < tex->mipLevels; L++) {
                if (role == 1 && tex->dataImage == VK_NULL_HANDLE && !itemBake) {
                    _bc7Role1Skipped.fetch_add(1, std::memory_order_relaxed);
                    break;
                }
                if (L == 0) _bc7ChainsEncoded.fetch_add(1, std::memory_order_relaxed);
                const uint32_t mw = std::max(1u, tex->width  >> L);
                const uint32_t mh = std::max(1u, tex->height >> L);
                const uint32_t blocksX = (mw + 3u) / 4u;
                const uint32_t blocksY = (mh + 3u) / 4u;
                const uint32_t blockCount = blocksX * blocksY;

                // Guard: never exceed the per-frame block buffer. With the 32MB buffer
                // this should not fire for a 64MB staging batch (mip chain ~+1/3 over
                // mip0's <=16MB). If it ever does, stop adding items and log once.
                if ((static_cast<VkDeviceSize>(runningBlocks) + blockCount) * 16u > BC7_BLOCK_BUFFER_BYTES) {
                    if (!overflowed) {
                        fprintf(stderr, "[BC7] block buffer overflow (running=%u +%u blocks, cap=%llu bytes) — stopping at item idx=%zu level=%u\n",
                                runningBlocks, blockCount,
                                (unsigned long long)BC7_BLOCK_BUFFER_BYTES, i, L);
                        fflush(stderr);
                        overflowed = true;
                    }
                    break;  // stop this texture's remaining mips
                }

                BC7EncodeItem it;
                const bool linearChain = role != 0 || tex->numericOnly;
                it.srcOffsetTexels = linearChain ? static_cast<uint32_t>(_pendingUpload.dataOffsets[i]/4) : srcOffsetTexels;
                it.linearData=linearChain ? 1u : 0u;
                it.dstOffsetBlocks = runningBlocks;
                it.mip0Width  = tex->width;
                it.mip0Height = tex->height;
                it.mipWidth   = mw;
                it.mipHeight  = mh;
                it.footprint  = (1u << L);
                bc7Items.push_back(it);

                BC7CopyTarget ct;
                ct.handle    = _pendingUpload.handles[i];
                ct.role = role;
                ct.level     = L;
                ct.mw        = mw;
                ct.mh        = mh;
                ct.dstBlocks = runningBlocks;
                bc7Copies.push_back(ct);

                runningBlocks += blockCount;
            }
            if (overflowed) break;  // do not start another texture once the buffer is full
        }

        /* [BC7-SCRATCH] CLIFF-HEADROOM (2026-08-04, cliffroom arc): re-pricing the
         * 64MB of DEVICE_LOCAL block scratch (2 x BC7_BLOCK_BUFFER_BYTES) that the
         * [VRAM-LEDGER] residual audit billed to resource_manager.cpp:111.
         *
         * The 32MB figure was chosen against a bound the comment on the overflow
         * guard above states explicitly: a 64MB staging batch whose mip chain adds
         * ~1/3 over a <=16MB mip0, i.e. ~21MB worst case. TAM INC-1's bake cache has
         * since changed the traffic these buffers carry -- a cache HIT takes the
         * `itemPreEncoded` path, which copies from STAGING and consumes ZERO block-
         * buffer space. So the question "how much of this 32MB does a warm session
         * actually touch" now has a different answer than when the size was set, and
         * nothing measures it.
         *
         * This is the measurement, and it is the whole of it: a high-water mark of
         * bytes actually used, a batch count, and a count of batches that used none
         * (pure cache hits). Read-only -- it does not resize anything. A shrink is a
         * SEPARATE change that must be pre-registered against these numbers, because
         * under-sizing this buffer does not fail loudly, it truncates a texture's mip
         * chain via the overflow guard above. */
        // CHUNKASYNC G1: publish the cursor for the next chunk of this same frame.
        // PIN_SEQ(bc7-block-cursor) — write it here, after the collection loop, and
        // reset it ONLY at flush entry. (Under SABOTAGE this is deliberately not
        // published, which restores the aliasing that oracle O-2 must detect.)
        if (bcCumulative) _bc7BlockUsed[bcSlot] = runningBlocks;

        /* CHUNKASYNC oracle O-2: the block-range ledger. One row per recording
         * call; overlapping [start,end) within one flushId is the defect. Under
         * SABOTAGE every chunk restarts at 0 and the overlaps appear, which is
         * the proof the check discriminates. */
        chunkasync::rangeRow(_chunkOracleFlush, bcSlot, _chunkOracleSeq++,
                             bcRangeStart, runningBlocks,
                             static_cast<uint32_t>(end - begin), overflowed ? 1u : 0u);

        {
            const uint64_t usedBytes = static_cast<uint64_t>(runningBlocks) * 16ull;
            uint64_t hw = _bc7ScratchHighWater.load(std::memory_order_relaxed);
            while (hw < usedBytes &&
                   !_bc7ScratchHighWater.compare_exchange_weak(hw, usedBytes,
                                                               std::memory_order_relaxed)) {}
            _bc7ScratchBatches.fetch_add(1, std::memory_order_relaxed);
            if (runningBlocks == 0)
                _bc7ScratchIdleBatches.fetch_add(1, std::memory_order_relaxed);
            if (overflowed)
                _bc7ScratchOverflows.fetch_add(1, std::memory_order_relaxed);
        }

        /* TAM T2: gate on COPIES, not on encode items. A batch of pure cache hits
         * has zero encode items and N copies; the old `!bc7Items.empty()` test
         * would have skipped every barrier and every copy for it, leaving the
         * images in UNDEFINED layout with no content -- a black-avatar bug that
         * only appears once the cache is warm. */
        if (!bc7Copies.empty()) {
            const uint32_t fi = static_cast<uint32_t>(frameIndex);
            const bool doEncode = bc7EncoderLive && !bc7Items.empty();

            // (a) Barrier staging buffer: HOST/TRANSFER write → COMPUTE shader read.
            //     TAM T2: pre-encoded blocks are ALSO read from the staging buffer,
            //     but by the TRANSFER stage rather than COMPUTE. The barrier below
            //     covers the encode case; the extra dst scope for the copy case is
            //     added here so a hits-only batch is still correctly ordered
            //     against the host writes that filled staging.
            VkBufferMemoryBarrier srcBarrier = {};
            srcBarrier.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
            srcBarrier.srcAccessMask = VK_ACCESS_HOST_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
            srcBarrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_TRANSFER_READ_BIT;
            srcBarrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            srcBarrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            srcBarrier.buffer = _pendingUpload.stagingBuffer;
            srcBarrier.offset = 0;
            srcBarrier.size   = VK_WHOLE_SIZE;
            JR_QUEUED_BARRIER(cmd,
                VK_PIPELINE_STAGE_HOST_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
                VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT,
                0, 0, nullptr, 1, &srcBarrier, 0, nullptr);

            if (doEncode) {
                // (b) Encode: staging RGBA (src) → per-frame BC7 block buffer (dst).
                _bc7Encoder->recordEncodeBatch(cmd, fi,
                    _pendingUpload.stagingBuffer, _bc7BlockBuffers[fi],
                    bc7Items.data(), static_cast<uint32_t>(bc7Items.size()));

                // (c) Barrier block buffer: COMPUTE shader write → TRANSFER read (copy → image).
                //     TAM T2 adds a second TRANSFER reader of this buffer (the tee's
                //     readback copy), which this same barrier covers.
                VkBufferMemoryBarrier dstBarrier = {};
                dstBarrier.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
                dstBarrier.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
                dstBarrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
                dstBarrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
                dstBarrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
                dstBarrier.buffer = _bc7BlockBuffers[fi];
                dstBarrier.offset = 0;
                dstBarrier.size   = VK_WHOLE_SIZE;
                JR_QUEUED_BARRIER(cmd,
                    VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                    VK_PIPELINE_STAGE_TRANSFER_BIT,
                    0, 0, nullptr, 1, &dstBarrier, 0, nullptr);

                /* ---------------------------------------------------------------
                 * (b2) TAM T2 WRITE TEE. For each BAKE that was just encoded,
                 * copy its slice of the block buffer into the HOST_VISIBLE
                 * readback mirror and remember who owns it. This is the entire
                 * write side: no re-encode, no CPU compression, no extra decode.
                 * Per-bake ranges only -- copying the whole 32MB scratch would
                 * cost PCIe bandwidth for the ~95% of blocks that are not bakes.
                 * Drained FRAMES_IN_FLIGHT frames later (see drainBC7Readback).
                 * ------------------------------------------------------------- */
                if (tam::enabled() && _bc7ReadbackBuffers[fi] != VK_NULL_HANDLE) {
                    // Per-SLOT cursor (see _bc7ReadbackUsed): chunked recording
                    // calls this many times for one frame index, and each chunk
                    // must claim fresh bytes rather than restart at zero.
                    VkDeviceSize rbOffset = _bc7ReadbackUsed[fi];
                    std::vector<VkBufferCopy> rbCopies;
                    for (size_t i = begin; i < end && i < _pendingUpload.tam.size(); i++) {
                        const auto& ti = _pendingUpload.tam[i];
                        if (!ti.isBake || ti.preEncoded) continue;   // hits are already on disk
                        auto* tex = _texturePool.get(_pendingUpload.handles[i]);
                        if (!tex || !tex->isBC7 || tex->image == VK_NULL_HANDLE) continue;

                        // Find this texture's block range: its level-0 copy target
                        // gives the start, and the chain length is the one formula.
                        uint32_t startBlocks = 0; bool found = false;
                        for (size_t k = 0; k < bc7Copies.size(); k++) {
                            if (bc7Copies[k].handle == _pendingUpload.handles[i] &&
                                bc7Copies[k].level == 0 && !bc7Copies[k].fromStaging) {
                                startBlocks = bc7Copies[k].dstBlocks; found = true; break;
                            }
                        }
                        if (!found) continue;   // overflowed out of this batch; just a future miss
                        const uint64_t len =
                            tam::blockBytesForMipChain(tex->width, tex->height, tex->mipLevels);
                        const VkDeviceSize srcOff = static_cast<VkDeviceSize>(startBlocks) * 16u;
                        /* BOTH ends bounded. The SOURCE guard is not redundant:
                         * when the encode loop hit the block-buffer overflow it
                         * `break`s mid-texture, so this texture's full mip chain
                         * was never encoded and srcOff+len can run past the 32MB
                         * scratch -- a GPU out-of-bounds READ, which is what a
                         * READ-INVALID DeviceFault looks like. */
                        if (len == 0 ||
                            rbOffset + len > BC7_BLOCK_BUFFER_BYTES ||
                            srcOff   + len > BC7_BLOCK_BUFFER_BYTES) continue;

                        VkBufferCopy c{};
                        c.srcOffset = srcOff;
                        c.dstOffset = rbOffset;
                        c.size      = len;
                        rbCopies.push_back(c);

                        BC7ReadbackEntry e{};
                        memcpy(e.uuid, ti.uuid, 16);
                        e.discardLevel = ti.discardLevel;
                        e.width = tex->width; e.height = tex->height; e.mipLevels = tex->mipLevels;
                        e.byteOffset = rbOffset;
                        e.byteLen = static_cast<uint32_t>(len);
                        _bc7ReadbackPending[fi].push_back(e);
                        rbOffset += len;
                    }
                    _bc7ReadbackUsed[fi] = rbOffset;   // publish the cursor for the next chunk
                    if (!rbCopies.empty()) {
                        JR_vkCmdCopyBuffer(cmd, _bc7BlockBuffers[fi], _bc7ReadbackBuffers[fi],
                                        static_cast<uint32_t>(rbCopies.size()), rbCopies.data());
                    }
                }
            }

            // (d) Batched: all BC7 images UNDEFINED→TRANSFER_DST (ALL mips) in one
            //     barrier, then all per-mip copies, then all TRANSFER_DST→SHADER_READ
            //     (ALL mips) in one barrier. Mirrors the grouped RGBA path above —
            //     avoids 2N serialized transfer→fragment barriers. The toDst/toRead
            //     passes iterate UNIQUE textures (one barrier covering levelCount =
            //     tex->mipLevels); the copy pass iterates per (texture, mip).

            // PASS 1: batch UNDEFINED → TRANSFER_DST for every valid BC7 image, all mips.
            // Iterate copy targets at level 0 so each texture is emitted exactly once.
            std::vector<VkImageMemoryBarrier> toDst;
            toDst.reserve(bc7Copies.size());
            for (size_t k = 0; k < bc7Copies.size(); k++) {
                if (bc7Copies[k].level != 0) continue;  // one barrier per texture
                auto* source = _texturePool.get(bc7Copies[k].handle);
                if(!source)continue;
                InternalTexture roleTexture=*source;
                if(bc7Copies[k].role)roleTexture.image=source->dataImage;
                auto* tex=&roleTexture;
                if (!tex || tex->image == VK_NULL_HANDLE) continue;

                VkImageMemoryBarrier barrier = {};
                barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
                barrier.image = tex->image;
                barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
                barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
                barrier.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
                barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
                barrier.srcAccessMask = 0;
                barrier.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
                barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
                barrier.subresourceRange.baseMipLevel = 0;
                barrier.subresourceRange.levelCount = tex->mipLevels;
                barrier.subresourceRange.baseArrayLayer = 0;
                barrier.subresourceRange.layerCount = 1;
                toDst.push_back(barrier);
            }
            if (!toDst.empty()) {
                JR_QUEUED_BARRIER(cmd,
                    VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0,
                    0, nullptr, 0, nullptr,
                    static_cast<uint32_t>(toDst.size()), toDst.data());
            }

            // PASS 2: copy blocks into each BC7 image mip (no barriers between copies).
            // One copy per (texture, mip): bufferOffset = that mip's dstBlocks * 16,
            // imageSubresource.mipLevel = L, imageExtent = this mip's texel extent.
            for (size_t k = 0; k < bc7Copies.size(); k++) {
                auto* source = _texturePool.get(bc7Copies[k].handle);
                if(!source)continue;
                InternalTexture roleTexture=*source;
                if(bc7Copies[k].role)roleTexture.image=source->dataImage;
                auto* tex=&roleTexture;
                if (!tex || tex->image == VK_NULL_HANDLE) continue;

                /* TAM T2: a pre-encoded mip's blocks were memcpy'd into the
                 * STAGING buffer by createTextureBatch, so that is its source and
                 * srcByteOffset is already absolute. A freshly encoded mip comes
                 * from the per-frame block scratch at dstBlocks*16, as before. */
                const bool fromStaging = bc7Copies[k].fromStaging;
                VkBufferImageCopy region = {};
                region.bufferOffset = fromStaging
                    ? bc7Copies[k].srcByteOffset
                    : static_cast<VkDeviceSize>(bc7Copies[k].dstBlocks) * 16u; // 16 bytes/block
                region.bufferRowLength = 0;    // tightly packed
                region.bufferImageHeight = 0;
                region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
                region.imageSubresource.mipLevel = bc7Copies[k].level;
                region.imageSubresource.baseArrayLayer = 0;
                region.imageSubresource.layerCount = 1;
                region.imageExtent.width  = bc7Copies[k].mw;   // this mip's texel extent
                region.imageExtent.height = bc7Copies[k].mh;
                region.imageExtent.depth  = 1;
#ifdef JOINT_NATIVE_RECORDER
                jr::resourceQueuedCopy(cmd,
#else
                vkCmdCopyBufferToImage(cmd,
#endif
                    fromStaging ? _pendingUpload.stagingBuffer : _bc7BlockBuffers[fi],
                    tex->image, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);
            }

            // PASS 3: batch TRANSFER_DST → SHADER_READ for every valid BC7 image, all mips.
            std::vector<VkImageMemoryBarrier> toRead;
            toRead.reserve(bc7Copies.size());
            for (size_t k = 0; k < bc7Copies.size(); k++) {
                if (bc7Copies[k].level != 0) continue;  // one barrier per texture
                auto* source = _texturePool.get(bc7Copies[k].handle);
                if(!source)continue;
                InternalTexture roleTexture=*source;
                if(bc7Copies[k].role)roleTexture.image=source->dataImage;
                auto* tex=&roleTexture;
                if (!tex || tex->image == VK_NULL_HANDLE) continue;

                VkImageMemoryBarrier barrier = {};
                barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
                barrier.image = tex->image;
                barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
                barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
                barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
                barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
                barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
                barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
                barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
                barrier.subresourceRange.baseMipLevel = 0;
                barrier.subresourceRange.levelCount = tex->mipLevels;
                barrier.subresourceRange.baseArrayLayer = 0;
                barrier.subresourceRange.layerCount = 1;
                toRead.push_back(barrier);
            }
            if (!toRead.empty()) {
                JR_QUEUED_BARRIER(cmd,
                    VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0,
                    0, nullptr, 0, nullptr,
                    static_cast<uint32_t>(toRead.size()), toRead.data());
            }
        }
    }

    // Global barrier: ensure all transfer writes are visible to fragment shader reads.
    // This is simpler than per-image barriers and covers all uploaded textures.
    VkMemoryBarrier memBarrier = {};
    memBarrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    memBarrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    memBarrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    JR_QUEUED_BARRIER(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT,
        VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
        0, 1, &memBarrier, 0, nullptr, 0, nullptr);
}

// Epilogue shared by the in-frame and chunked paths: runs ONCE per pending
// upload, after all ranges are recorded/submitted.
void ResourceManager::finishPendingUpload(int frameIndex) {
    // P10E-S20: Only queue non-pooled staging buffers for deferred cleanup.
    // Pooled staging buffers are persistent — they get reused next frame.
    if (!_pendingUpload.usesPooledStaging) {
        _stagingCleanup[frameIndex % STAGING_FRAMES].push_back(
            {_pendingUpload.stagingBuffer, _pendingUpload.stagingMemory});
    }
    _pendingUpload.stagingBuffer = VK_NULL_HANDLE;
    _pendingUpload.stagingMemory = VK_NULL_HANDLE;
    _pendingUpload.usesPooledStaging = false;
    _pendingUpload.handles.clear();
    _pendingUpload.offsets.clear();
    _hasPendingUpload = false;
}

// P10E: Free staging buffers from a completed frame.
// Called after vkWaitForFences confirms the frame's command buffer has finished.
void ResourceManager::cleanupStagingBuffers(int frameIndex) {
    /* CHUNKASYNC G3+G4 — the gate, ahead of BOTH consumer-side recycles below.
     * The frame fence waited immediately above this call (vk_engine.cpp:6107)
     * covers the FRAME's command buffer. With async chunk uploads there is other
     * work on the same queue that this slot's staging bytes are still being read
     * by, so the guarantee is made explicit rather than inherited. Expected cost:
     * one vkGetSemaphoreCounterValue — FRAMES_IN_FLIGHT frames of slack. */
    awaitChunkUploads(frameIndex);
    auto& list = _stagingCleanup[frameIndex % STAGING_FRAMES];
    for (auto& sc : list) {
        if (sc.buf != VK_NULL_HANDLE) JR_vkDestroyBuffer(_ctx->device, sc.buf, nullptr);
        if (sc.mem != VK_NULL_HANDLE) vkFreeMemory(_ctx->device, sc.mem, nullptr);
    }
    list.clear();
    // Reset persistent staging pool offset for this frame's slot.
    // The fence we just waited on guarantees GPU finished reading from it.
    _stagingPool[frameIndex % FRAMES_IN_FLIGHT].offset = 0;
    _stagingPool[frameIndex % FRAMES_IN_FLIGHT].inFlight = false;
}

// P6a: Extended texture creation — handles 1-4 component input with optional Y-flip
TextureHandle ResourceManager::createTextureEx(uint32_t width, uint32_t height,
                                                const void* pixels, uint32_t components, bool flipY) {
    if (!pixels || components == 0 || components > 4 || width == 0 || height == 0)
        return INVALID_TEXTURE;

    const uint8_t* src = static_cast<const uint8_t*>(pixels);
    uint32_t srcRowBytes = width * components;
    uint32_t dstRowBytes = width * 4;

    // Convert to RGBA with optional Y-flip
    std::vector<uint8_t> rgba(static_cast<size_t>(width) * height * 4);

    for (uint32_t y = 0; y < height; y++) {
        uint32_t srcY = flipY ? (height - 1 - y) : y;
        const uint8_t* srcRow = src + srcY * srcRowBytes;
        uint8_t* dstRow = rgba.data() + y * dstRowBytes;

        for (uint32_t x = 0; x < width; x++) {
            const uint8_t* sp = srcRow + x * components;
            uint8_t* dp = dstRow + x * 4;

            switch (components) {
                case 4:
                    dp[0] = sp[0]; dp[1] = sp[1]; dp[2] = sp[2]; dp[3] = sp[3];
                    break;
                case 3:
                    dp[0] = sp[0]; dp[1] = sp[1]; dp[2] = sp[2]; dp[3] = 255;
                    break;
                case 2: // LA → RGBA
                    dp[0] = sp[0]; dp[1] = sp[0]; dp[2] = sp[0]; dp[3] = sp[1];
                    break;
                case 1: // L → RGBA
                    dp[0] = sp[0]; dp[1] = sp[0]; dp[2] = sp[0]; dp[3] = 255;
                    break;
            }
        }
    }

    // Dilate opaque RGB into transparent texels so mip-gen doesn't bleed black
    // into alpha-cutout edges (foliage "black halo" fix). Single-texture path.
    const auto linear=rgba;
    dilateRGBA(rgba, width, height);

    return createTexture(width, height, rgba.data(),VK_FORMAT_R8G8B8A8_SRGB,linear==rgba ? nullptr : linear.data());
}

bool ResourceManager::pinShadowTexture(TextureHandle h) {
    if (h == INVALID_TEXTURE) return true;
    auto* t=_texturePool.get(h);
    if (!t || t->shadowOwner.destroyPending || t->shadowOwner.pins == UINT32_MAX) return false;
    return t->shadowOwner.pin();
}
void ResourceManager::unpinShadowTexture(TextureHandle h) {
    if (h == INVALID_TEXTURE) return;
    auto* t=_texturePool.get(h);
    if (!t) return;
    bool idle=false;
    if (t->shadowOwner.release(idle)) { destroyTexture(h,idle);
    }
}
void ResourceManager::destroyTexture(TextureHandle handle, bool gpuIdle) {
    auto* tex = _texturePool.get(handle);
    if (!tex) return;
    if (tex->shadowOwner.requestDestroy(gpuIdle)) {
        _shadowResourceRevision.fetch_add(1,std::memory_order_release);
        return;
    }

    // gpuIdle=true when caller has already ensured GPU is done (deferred destruction).
    // gpuIdle=false (default) does a full pipeline stall for safety.
    if (!gpuIdle) ladder_gpu::device_wait_idle(_ctx->device);


#ifdef JOINT_NATIVE_RECORDER
    bool jointHold=false;
    JR_HOOK(jointHold=jr::holdTexture(handle,jr::bits(tex->view)));
    if(jointHold){jointHeldTexture=*tex;jointHeldTextureValid=true;jointHeldHandle=handle;}
    if(!jointHold) {
#endif
    if (uafWitnessEnabled()) uafNoteDestroy(handle, *tex);
    releaseTextureRoles(*tex);

#ifdef JOINT_NATIVE_RECORDER
    }
    JR_HOOK(jr::textureRetired(handle,jr::bits(tex->view)));
#endif
    _texturePool.free(handle);
    _reflectionRevision.fetch_add(1,std::memory_order_release);
    if (_textureAllocCount > 0) _textureAllocCount--;
    // #65 white-flash: the pool free above generation-invalidates `handle`. From this
    // instant every material whose params still name it resolves to _defaultWhiteView
    // (resolveTextureView -> _texturePool.get() == nullptr -> fallback) and renders opaque
    // white. Publish the death so draw_builder's material cache can flag the entries that
    // just went stale instead of serving them forever. Published ONLY here: the other
    // _texturePool.free sites (createTextureBatch failure paths, resource_manager.cpp:4122/
    // 4138/4148/4314/4338) free handles that were never returned to a caller, never entered
    // m_textureMap, and can therefore be named by no material.
    noteTextureDestroyed(handle);
}

// ===========================================================================
// [VRAM-GOV] texture residency queries + the lower-mip-tier downgrade (2026-09-13)
// ===========================================================================

// BC7_SRGB optimal-tiling images can be a vkCmdCopyImage source on every desktop
// part this viewer targets, but the mip-drop must never assume it: decided once.
bool ResourceManager::bc7TransferSrcSupported() {
    if (_bc7TransferSrc < 0) {
        // Both roles: the colour image is BC7_SRGB, the PBR numeric companion BC7_UNORM.
        VkFormatProperties fp{}, fpData{};
        vkGetPhysicalDeviceFormatProperties(_ctx->physicalDevice, VK_FORMAT_BC7_SRGB_BLOCK, &fp);
        vkGetPhysicalDeviceFormatProperties(_ctx->physicalDevice, VK_FORMAT_BC7_UNORM_BLOCK, &fpData);
        const VkFormatFeatureFlags need = VK_FORMAT_FEATURE_TRANSFER_SRC_BIT | VK_FORMAT_FEATURE_TRANSFER_DST_BIT;
        _bc7TransferSrc = (((fp.optimalTilingFeatures & need) == need) &&
                           ((fpData.optimalTilingFeatures & need) == need)) ? 1 : 0;
        fprintf(stdout, "[VRAM-GOV] BC7 transfer-src %s -> mip-tier downgrade of BC7 textures %s\n",
                _bc7TransferSrc ? "supported" : "UNSUPPORTED",
                _bc7TransferSrc ? "enabled" : "disabled (RGBA only)");
        fflush(stdout);
    }
    return _bc7TransferSrc == 1;
}

void ResourceManager::textureResidencyInfo(const TextureHandle* handles, uint32_t count,
                                           TextureResidencyInfo* out) const {
    for (uint32_t i = 0; i < count; i++) {
        TextureResidencyInfo& o = out[i];
        o = TextureResidencyInfo{};
        const auto* tex = _texturePool.get(handles[i]);
        if (!tex || tex->image == VK_NULL_HANDLE) continue;
        o.valid     = true;
        o.bc7       = tex->isBC7;
        o.block     = tex->imagePoolBlockIndex;
        o.width     = tex->width;
        o.height    = tex->height;
        o.mipLevels = tex->mipLevels;
        o.bytes     = tex->imagePoolBlockIndex >= 0 ? tex->imagePoolSize : 0;
        o.govDrawnStamp = tex->govDrawnStamp;
        o.govSkinDrawnStamp = tex->govSkinDrawnStamp;
    }
}

// [GOV-DRAWN-STAMP] rung S (lane-CLOUD 10-25; Envy ruled 10-25 18:0x on memo 78DFEA99 sec 4). Default ON, opt-out
// OPENGIRL_GOV_DRAWN_STAMP=0. The mode is printed once, so every leg log says which arm it ran.
bool ResourceManager::govDrawnStampEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GOV_DRAWN_STAMP");
        const bool v = !(e && e[0] == '0');
        std::printf("[GOV-DRAWN-STAMP] %s (governor visible = Haskell frustum stamp OR this frame's committed static "
                    "draws in frustum within DD, pre-Hi-Z; opt-out OPENGIRL_GOV_DRAWN_STAMP=0)\n", v ? "ON" : "OFF");
        std::fflush(stdout);
        return v;
    }();
    return on;
}

// [GOV-SKIN-STAMP] A1 (lane-HP 11-20, note 0ee8ab21; Envy GO). Default ON, opt-out OPENGIRL_GOV_SKIN_STAMP=0. The mode
// is printed once, so every leg log says which arm it ran.
bool ResourceManager::govSkinStampEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GOV_SKIN_STAMP");
        const bool v = !(e && e[0] == '0');
        std::printf("[GOV-SKIN-STAMP] %s (governor visible ALSO = this frame's committed skinned draws in frustum within "
                    "DD, centre = modelMatrix translation, radius %.1f m; needs GOV-DRAWN-STAMP ON; opt-out "
                    "OPENGIRL_GOV_SKIN_STAMP=0)\n", v ? "ON" : "OFF", (double)RIG_CULL_MIN_RADIUS_M);
        std::fflush(stdout);
        return v;
    }();
    return on;
}

// Engine body only (PIN_ENGINE): the materials and textures are not mutated while it runs (every render-thread
// create / destroy / rebind passes callerMutationBarrier first), so plain stores suffice.
uint32_t ResourceManager::govStampMaterialTextures(MaterialHandle m, uint64_t stamp, bool skinned) {
    InternalMaterial* im = _materialPool.get(m);
    if (!im) return 0;
    uint64_t& mine = skinned ? im->govSkinDrawnStamp : im->govDrawnStamp;   // one dedupe per walk
    if (mine == stamp) return 0;
    mine = stamp;
    const MaterialParams& p = im->params;
    const TextureHandle hs[] = {p.albedoTexture, p.normalTexture, p.metallicRoughnessTexture, p.emissiveTexture,
                                p.clearcoatTexture, p.clearcoatRoughnessTexture, p.clearcoatNormalTexture,
                                p.transmissionTexture, p.thicknessTexture};
    uint32_t n = 0;
    for (const TextureHandle h : hs) {
        if (h == INVALID_TEXTURE) continue;
        if (InternalTexture* t = _texturePool.get(h)) {
            if (skinned) t->govSkinDrawnStamp = stamp; else t->govDrawnStamp = stamp;
            ++n;
        }
    }
    return n;
}

// [VRAM-GOV] admission dry run (round 2): would these sizes, allocated in order, all
// land in EXISTING pool space (free-list holes + block tails), or would some need a
// new block? Simulates imagePoolAllocate's two reuse passes on a copy of the free
// state -- nothing is reserved. `fits[i]` = 1 when it lands in slack. Alignment is
// taken pessimistically (64 KB, the largest optimal-tiling requirement seen).
uint32_t ResourceManager::imagePoolPlanFit(const uint64_t* sizes, uint32_t count, uint8_t* fits) const {
    struct Sim { std::vector<FreeRegion> regions; VkDeviceSize offset, capacity; };
    std::vector<Sim> sim;
    sim.reserve(_imageMemPool.size());
    for (const auto& b : _imageMemPool) {
        if (b.memory == VK_NULL_HANDLE || b.draining) continue;   // round 4: a draining block takes nothing
        sim.push_back({b.freeRegions, b.offset, b.capacity});
    }
    const bool freeList = imageFreeListEnabled();
    constexpr VkDeviceSize alignment = 64 * 1024;
    uint32_t fitCount = 0;
    for (uint32_t i = 0; i < count; i++) {
        const VkDeviceSize size = sizes[i];
        bool placed = false;
        if (freeList) {
            for (auto& s : sim) {
                for (size_t r = 0; r < s.regions.size() && !placed; r++) {
                    FreeRegion reg = s.regions[r];
                    const VkDeviceSize aligned = (reg.offset + alignment - 1) & ~(alignment - 1);
                    const VkDeviceSize regEnd = reg.offset + reg.size;
                    if (aligned + size <= regEnd) {
                        s.regions.erase(s.regions.begin() + r);
                        if (aligned - reg.offset >= alignment) s.regions.push_back({reg.offset, aligned - reg.offset});
                        if (regEnd - (aligned + size) >= alignment) s.regions.push_back({aligned + size, regEnd - (aligned + size)});
                        placed = true;
                    }
                }
                if (placed) break;
            }
        }
        if (!placed) {
            for (auto& s : sim) {
                const VkDeviceSize aligned = (s.offset + alignment - 1) & ~(alignment - 1);
                if (aligned + size <= s.capacity) { s.offset = aligned + size; placed = true; break; }
            }
        }
        fits[i] = placed ? 1 : 0;
        if (placed) fitCount++;
    }
    return fitCount;
}

void ResourceManager::setImagePoolDraining(int32_t block, bool draining) {
    if (block < 0 || block >= static_cast<int32_t>(_imageMemPool.size())) return;
    auto& b = _imageMemPool[block];
    if (b.memory == VK_NULL_HANDLE) return;
    b.draining = draining;
}

bool ResourceManager::imagePoolBlockInfo(int32_t block, uint64_t& capacity, uint64_t& liveBytes,
                                         uint32_t& refCount) const {
    if (block < 0 || block >= static_cast<int32_t>(_imageMemPool.size())) return false;
    const auto& b = _imageMemPool[block];
    if (b.memory == VK_NULL_HANDLE) return false;
    capacity  = b.capacity;
    liveBytes = b.liveBytes;
    refCount  = b.refCount;
    return true;
}

// The governor's "lower MIP tier" without a re-decode: a new, smaller image holding
// mips [drop, n) of `src`, filled by vkCmdCopyImage in this frame's command buffer
// (recordPendingMipDrops). Same format, same usage. Pool-allocated with `avoidBlock`
// skipped so a block the governor is emptying is not refilled by its own downgrade.
TextureHandle ResourceManager::downgradeTextureMips(TextureHandle srcH, uint32_t drop, int32_t avoidBlock) {
    auto* src = _texturePool.get(srcH);
    if (!src || src->image == VK_NULL_HANDLE) return INVALID_TEXTURE;
    // drop == 0 is a RELOCATION (block compaction, round 2): same shape, copied into
    // another block's slack. Only meaningful with an avoidBlock; refused otherwise.
    if ((drop == 0 && avoidBlock < 0) || src->mipLevels <= drop) return INVALID_TEXTURE;
    if (src->format == VK_FORMAT_UNDEFINED || !src->transferSrc) return INVALID_TEXTURE;
    if (src->isBC7 && !bc7TransferSrcSupported()) return INVALID_TEXTURE;

    const uint32_t w = std::max(1u, src->width  >> drop);
    const uint32_t h = std::max(1u, src->height >> drop);
    const uint32_t mips = src->mipLevels - drop;
    if (src->isBC7 && (w < 4 || h < 4)) return INVALID_TEXTURE;   // below one BC7 block: not worth a copy

    VkImageCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
    ci.imageType = VK_IMAGE_TYPE_2D;
    ci.extent.width = w;
    ci.extent.height = h;
    ci.extent.depth = 1;
    ci.mipLevels = mips;
    ci.arrayLayers = 1;
    ci.format = src->format;
    ci.tiling = VK_IMAGE_TILING_OPTIMAL;
    ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    ci.usage = VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT | VK_IMAGE_USAGE_SAMPLED_BIT;
    ci.samples = VK_SAMPLE_COUNT_1_BIT;
    ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;

    // PBR role pair (1176): the twin carries the same roles as the source -- colour
    // image plus, when the source has one, the numeric-data companion -- in ONE pool
    // allocation, exactly as allocateTextureRoles lays out a fresh upload. Both
    // images get copied by recordPendingMipDrops.
    const bool companion = src->dataImage != VK_NULL_HANDLE;
    const bool sharedDataView = !companion && src->dataView != VK_NULL_HANDLE && src->dataView == src->view;
    TextureHandle handle = _texturePool.allocate();
    _reflectionRevision.fetch_add(1, std::memory_order_release);
    auto* tex = _texturePool.get(handle);
    src = _texturePool.get(srcH);   // the pool may have grown: re-resolve
    if (!tex || !src) { if (tex) _texturePool.free(handle); return INVALID_TEXTURE; }
    _imagePoolAvoidBlock = avoidBlock;
    const bool numericOnly = src->numericOnly;   // RICH2 MAT1: the twin keeps the single numeric image
    const bool allocated = allocateTextureRoles(tex, ci, companion, numericOnly);
    _imagePoolAvoidBlock = -1;
    if (!allocated) {
        _texturePool.free(handle);
        _reflectionRevision.fetch_add(1, std::memory_order_release);
        return INVALID_TEXTURE;
    }
    if (companion && tex->dataImage == VK_NULL_HANDLE) {   // the pair did not materialise: refuse, never a half twin
        releaseTextureRoles(*tex);
        _texturePool.free(handle);
        _reflectionRevision.fetch_add(1, std::memory_order_release);
        return INVALID_TEXTURE;
    }
    tex->width = w;
    tex->height = h;
    tex->mipLevels = mips;
    tex->isBC7 = src->isBC7;
    tex->format = src->format;
    tex->transferSrc = true;
    if (src->hasRoleUUID) { std::memcpy(tex->roleUUID, src->roleUUID, 16); tex->hasRoleUUID = true; }
    const VkFormat dataFmt = tex->isBC7 ? VK_FORMAT_BC7_UNORM_BLOCK : VK_FORMAT_R8G8B8A8_UNORM;
    if (numericOnly) {
        tex->view = _ctx->createImageView(tex->image, tex->isBC7 ? VK_FORMAT_BC7_SRGB_BLOCK : VK_FORMAT_R8G8B8A8_SRGB,
                                          VK_IMAGE_ASPECT_COLOR_BIT, mips);
        tex->dataView = _ctx->createImageView(tex->image, dataFmt, VK_IMAGE_ASPECT_COLOR_BIT, mips);
    } else {
    tex->view = _ctx->createImageView(tex->image, ci.format, VK_IMAGE_ASPECT_COLOR_BIT, mips);
    tex->dataView = tex->dataImage
        ? _ctx->createImageView(tex->dataImage, dataFmt, VK_IMAGE_ASPECT_COLOR_BIT, mips)
        : (sharedDataView ? tex->view : VK_NULL_HANDLE);
    }
    _textureAllocCount++;
    _textureCreateCumulative.fetch_add(1, std::memory_order_relaxed);
    src->uafRelocSrc = true;   // [UAF-WIT] its destroy follows this copy through the ring
    _pendingMipDrops.push_back({srcH, handle, drop, src->image, tex->image});
    return handle;
}

// Engine thread, recorded into the frame command buffer right after the upload
// copies and before any draw. Barriers are batched: all sources to TRANSFER_SRC and
// all destinations to TRANSFER_DST in one call, the per-mip copies, then everything
// back to SHADER_READ_ONLY in one call. The source's first sync scope is ALL_COMMANDS:
// earlier frames may still be sampling it, and a barrier's first scope covers every
// command earlier in submission order on this queue.
void ResourceManager::recordPendingMipDrops(VkCommandBuffer cmd) {
    if (_pendingMipDrops.empty()) return;
    std::vector<VkImageMemoryBarrier> pre, post;
    pre.reserve(_pendingMipDrops.size() * 2);
    post.reserve(_pendingMipDrops.size() * 2);
    struct Copy { VkImage src, dst; std::vector<VkImageCopy> regions; };
    std::vector<Copy> copies;
    copies.reserve(_pendingMipDrops.size());
    for (const auto& d : _pendingMipDrops) {
      auto* src = _texturePool.get(d.src);
      auto* dst = _texturePool.get(d.dst);
      if (!dst || dst->image == VK_NULL_HANDLE) continue;
      // ROUND 4: either handle re-issued since the pass queued this copy -> not ours any more.
      if (!src || src->image != d.srcImage || dst->image != d.dstImage) continue;
      if (uafStampsEnabled()) { uafStampTextureForce(d.src); uafStampTextureForce(d.dst); }   // [UAF-WIT] the copy reads src
      // PBR role pair (1176): role 0 = colour image, role 1 = numeric companion.
      for (unsigned role = 0; role < 2; ++role) {
        const VkImage dstImage = role ? dst->dataImage : dst->image;
        const VkImage srcImage = (src && role) ? src->dataImage : (src ? src->image : VK_NULL_HANDLE);
        if (dstImage == VK_NULL_HANDLE) continue;
        VkImageMemoryBarrier b = {};
        b.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        b.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        b.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        b.subresourceRange.baseArrayLayer = 0;
        b.subresourceRange.layerCount = 1;
        // destination: UNDEFINED -> TRANSFER_DST (all mips), later -> SHADER_READ
        b.image = dstImage;
        b.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        b.newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        b.srcAccessMask = 0;
        b.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        b.subresourceRange.baseMipLevel = 0;
        b.subresourceRange.levelCount = dst->mipLevels;
        pre.push_back(b);
        b.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
        b.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        b.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        b.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        post.push_back(b);
        if (!src || srcImage == VK_NULL_HANDLE || src->mipLevels <= d.drop) continue;   // dst stays valid, content undefined
        // source: SHADER_READ -> TRANSFER_SRC for mips [drop, n), restored afterwards
        b.image = srcImage;
        b.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        b.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        b.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
        b.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        b.subresourceRange.baseMipLevel = d.drop;
        b.subresourceRange.levelCount = src->mipLevels - d.drop;
        pre.push_back(b);
        b.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        b.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        b.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        b.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        post.push_back(b);
        Copy c;
        c.src = srcImage;
        c.dst = dstImage;
        const uint32_t n = std::min(dst->mipLevels, src->mipLevels - d.drop);
        for (uint32_t i = 0; i < n; i++) {
            VkImageCopy r = {};
            r.srcSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, d.drop + i, 0, 1};
            r.dstSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, i, 0, 1};
            r.extent.width  = std::max(1u, src->width  >> (d.drop + i));
            r.extent.height = std::max(1u, src->height >> (d.drop + i));
            r.extent.depth  = 1;
            c.regions.push_back(r);
        }
        copies.push_back(std::move(c));
      }
    }
    _pendingMipDrops.clear();
    if (pre.empty()) return;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0,
                         0, nullptr, 0, nullptr, static_cast<uint32_t>(pre.size()), pre.data());
    for (const auto& c : copies) {
        vkCmdCopyImage(cmd, c.src, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                       c.dst, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                       static_cast<uint32_t>(c.regions.size()), c.regions.data());
    }
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, 0,
                         0, nullptr, 0, nullptr, static_cast<uint32_t>(post.size()), post.data());
}

// ---------------------------------------------------------------------------
// Material CRUD
// ---------------------------------------------------------------------------

extern void Renderer_RequestNumericMaterialRoles(const MaterialParams&);
bool ResourceManager::missingNumericCompanion1176(const MaterialParams& p) const {
    if(!p.isPBR && !legacySpecularContract(p))return false;
    const TextureHandle hs[]={p.normalTexture,p.metallicRoughnessTexture,p.clearcoatTexture,
      p.clearcoatRoughnessTexture,p.clearcoatNormalTexture,p.transmissionTexture,p.thicknessTexture};
    for(unsigned i=0;i<7;++i)if(p.isPBR || legacyNeedsNumericSlot(p,i+1)) {
        auto h=hs[i];if(h){const auto* t=_texturePool.get(h);if(t && !t->dataView)return true;}
    }
    return false;
}
bool ResourceManager::pendingMaterialReady1176(const MaterialParams& p) const {
    const TextureHandle hs[]={p.albedoTexture,p.normalTexture,p.metallicRoughnessTexture,p.emissiveTexture,
      p.clearcoatTexture,p.clearcoatRoughnessTexture,p.clearcoatNormalTexture,p.transmissionTexture,p.thicknessTexture};
    for(unsigned i=0;i<9;++i)if(hs[i]) {
        const auto* t=_texturePool.get(hs[i]);
        if(!t || !t->view || (((p.isPBR && i!=0 && i!=3) || legacyNeedsNumericSlot(p,i)) && !t->dataView))return false;
    }
    return true;
}
// [POOLFULL] The pool of materials has no room: the caller gets "none", the part is not drawn, and it asks again when
// there is room. ONE line when it begins; the next one only after a tenth of those materials was freed in between.
void ResourceManager::noteMaterialRefused(VkResult answer) {
    ++_materialRefusedTotal;
    _materialRefusedAtCount = _descriptorSetAllocCount;
    if (_poolFullSaidAt != 0) return;
    _poolFullSaidAt = std::max(1u, _descriptorSetAllocCount);
    _materialRefusedAtLine = _materialRefusedTotal - 1;
    fprintf(stderr, "[POOLFULL] no room for another material (%u of %u used, driver said %d): new parts stay invisible "
                    "until some are freed. This line comes once per filling.\n",
            _descriptorSetAllocCount, _descriptorSetMax, (int)answer);
}

MaterialHandle ResourceManager::createMaterial(const MaterialParams& params, float legacyFaceSign) {
    Renderer_RequestNumericMaterialRoles(params);
    if(missingNumericCompanion1176(params))return INVALID_MATERIAL;

    // P8b-3: Descriptor pool exhaustion guard
    if (isDescriptorPoolFull()) {
        noteMaterialRefused(VK_SUCCESS);   // our own count, the driver was not asked
        return INVALID_MATERIAL;
    }
    const bool nearFull = isDescriptorPoolNearFull();
    if (nearFull && !_poolNearSaid)
        fprintf(stderr, "P8b-3: Descriptor pool 90%% full (%u/%u)\n", _descriptorSetAllocCount, _descriptorSetMax);
    _poolNearSaid = nearFull;
    // 90 % of the count at the refusal, not of our maximum: a driver that says "full" early would bring both lines each time.
    if (_descriptorSetAllocCount < _poolFullSaidAt * 9 / 10) {
        fprintf(stderr, "[POOLFULL] room again (%u of %u used); %llu requests were refused meanwhile.\n",
                _descriptorSetAllocCount, _descriptorSetMax,
                (unsigned long long)(_materialRefusedTotal - _materialRefusedAtLine));
        _poolFullSaidAt = 0;
    }

    // [POOLFULL] ALL per-frame descriptor sets come FIRST. If the driver says the pool is full, nothing has been taken
    // yet that would have to be given back: no slot (each free of a slot wears its 16-bit use count), no place in the
    // uniform buffers (they are only handed out forward), no count. The guard above should make this answer impossible;
    // a driver may still give it early (a pool cut into pieces).
    // FIF-arm audit 2026-07-30: the brace-initializer here listed the layout exactly
    // TWICE while descriptorSetCount is FRAMES_IN_FLIGHT. At clock=3 layouts[2] was
    // value-initialized to VK_NULL_HANDLE and handed to vkAllocateDescriptorSets as a
    // real layout — invalid handle, on every single material creation. A literal-2 grep
    // would never have found it: the 2 is the initializer's LENGTH, not a token.
    VkDescriptorSetLayout layouts[FRAMES_IN_FLIGHT];
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) layouts[f] = _materialDescSetLayout;
    VkDescriptorSet sets[FRAMES_IN_FLIGHT] = {};
    VkDescriptorSetAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    ai.descriptorPool = _descriptorPool;
    ai.descriptorSetCount = FRAMES_IN_FLIGHT;
    ai.pSetLayouts = layouts;
#ifdef JOINT_NATIVE_RECORDER
    const VkResult vkAllocateMaterialSets = jr::materialAllocateSets(_ctx->device, &ai, sets, _materialPool.peekNext());
#else
    const VkResult vkAllocateMaterialSets = vkAllocateDescriptorSets(_ctx->device, &ai, sets);
#endif
    if (descriptorPoolSaysFull(vkAllocateMaterialSets)) {
        noteMaterialRefused(vkAllocateMaterialSets);
        return INVALID_MATERIAL;
    }
    VK_CHECK(vkAllocateMaterialSets);

    MaterialHandle handle = _materialPool.allocate();
    auto* mat = _materialPool.get(handle);
    if (!mat) {
        vkFreeDescriptorSets(_ctx->device, _descriptorPool, FRAMES_IN_FLIGHT, sets);
        return INVALID_MATERIAL;
    }
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) mat->descriptorSet[f] = sets[f];

#ifdef JOINT_NATIVE_RECORDER
    mat->jointHandle=handle;
#endif
    _materialAllocCount++;
    _descriptorSetAllocCount++;
    _descriptorSetCreatedTotal++;  // Session-17 Option E: cumulative create counter

    mat->params = params;
    mat->publishSerial = ++_publishSerialNext;
    // [LEGACY-FACE-SIGN] always written (a pooled slot is reused); only +-1 survive, anything else = 0.
    mat->legacyFaceSign = legacyFaceSign > 0.5f ? 1.0f : legacyFaceSign < -0.5f ? -1.0f : 0.0f;

    // S22: Double-buffered shared-buffer UBO pool — one shared VkBuffer per pool block
    // per frame. Descriptor offsets address individual materials within the shared buffer.
    // This eliminates CPU/GPU race on shared mapped memory that caused material corruption.
    // FIF-arm audit 2026-07-30: this block was written for exactly two frames — the
    // allocate returned (mapped0, mapped1), only uboMapped[0..1] were assigned, and only
    // those two were memcpy'd. At clock=3 uboMapped[2] stayed nullptr and frame 2 read an
    // UNWRITTEN uniform buffer for every material. Now loops the frame clock.
    VkDeviceSize offset;
    void* mapped[FRAMES_IN_FLIGHT] = {};
    mat->uboPoolBlockIndex = uboPoolAllocate(offset, mapped);
    mat->uboOffset = offset;
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++)
        mat->uboMapped[f] = mapped[f];
    mat->uboBuffer = VK_NULL_HANDLE;   // not used when pooled
    mat->uboMemory = VK_NULL_HANDLE;   // not used when pooled

    // Write UBO data to EVERY frame (identical data)
    MaterialUBOData ubo;
    packMaterialGpuRecord(*mat, params, ubo);   // [LEGACY-FACE-SIGN] pack site 1 of 4
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++)
        memcpy(mat->uboMapped[f], &ubo, sizeof(ubo));

    // Write descriptors for BOTH frames
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++)
        writeMaterialDescriptors(mat, f);

    _reflectionRevision.fetch_add(1,std::memory_order_release);
    return handle;
}

// THE single MaterialParams -> 368-byte GPU record packing (byte-identical to the
// former createMaterial/updateMaterial inline duplicates; the [SKMERGE-XMAT] table
// fill + oracle recompute call it too, so table records provably match UBO bytes).
void ResourceManager::packMaterialUBOData(const MaterialParams& params, MaterialUBOData& ubo) {
    memset(&ubo, 0, sizeof(ubo));
    ubo.albedoFactor[0] = params.baseColor[0];
    ubo.albedoFactor[1] = params.baseColor[1];
    ubo.albedoFactor[2] = params.baseColor[2];
    ubo.albedoFactor[3] = params.baseColor[3];
    ubo.params[0] = params.metallic;
    ubo.params[1] = params.roughness;
    ubo.params[2] = params.alphaCutoff;
    ubo.params[3] = static_cast<float>(static_cast<uint32_t>(params.alphaMode));
    ubo.emissiveFactor[0] = params.emissiveFactor[0];
    ubo.emissiveFactor[1] = params.emissiveFactor[1];
    ubo.emissiveFactor[2] = params.emissiveFactor[2];
    // P10E-S17 + KHR_materials_ior: 0.0=Legacy, 1.0=fullbright.  PBR
    // stays inside (0.25,0.75) while carrying its dielectric F0; default IOR
    // 1.5 remains exactly the historical 0.5 bit pattern.
    ubo.emissiveFactor[3] = params.fullbright ? 1.0f
        : (params.isPBR ? pbrIorMaterialFlag(params.ior) : 0.0f);
    // P5a: UV transforms per channel
    for (int i = 0; i < 4; i++) {
        float* dst = (i == 0) ? ubo.uvXform0 : (i == 1) ? ubo.uvXform1 : (i == 2) ? ubo.uvXform2 : ubo.uvXform3;
        packUvTransformMatrix(params.uvTransform[i].scale[0],
                              params.uvTransform[i].scale[1],
                              params.uvTransform[i].rotation,
                              params.uvTransformIsKHR[i], dst);
        ubo.uvOffsetX[i] = params.uvTransform[i].offset[0];
        ubo.uvOffsetY[i] = params.uvTransform[i].offset[1];
    }
    ubo.pbrScalars[0] = params.normalScale;
    ubo.pbrScalars[1] = params.occlusionStrength;
    ubo.pbrScalars[2] = (params.legacyAuthored ? 2.0f : 0.0f)
        + (params.normalTexture != INVALID_TEXTURE ? 1.0f : 0.0f);
    ubo.pbrScalars[3] = params.legacyAuthored && params.legacyAuthored<=4
        ? float(params.legacyAuthored+1) : (params.hasOcclusionTexture ? 1.0f : 0.0f);
    ubo.clearcoatFactors[0] = params.clearcoatFactor;
    ubo.clearcoatFactors[1] = params.clearcoatRoughness;
    ubo.clearcoatFactors[2] = params.clearcoatNormalScale;
    ubo.clearcoatFactors[3] = params.clearcoat ? 1.0f : 0.0f;
    ubo.clearcoatTextureFlags[0] = params.hasClearcoatTexture ? 1.0f : 0.0f;
    ubo.clearcoatTextureFlags[1] = params.hasClearcoatRoughnessTexture ? 1.0f : 0.0f;
    ubo.clearcoatTextureFlags[2] = params.hasClearcoatNormalTexture ? 1.0f : 0.0f;
    // Coverage identity is independent of the lit/fullbright emissive encoding.
    ubo.clearcoatTextureFlags[3] = params.isPBR ? 1.0f : 0.0f;
    for (int i = 0; i < 3; ++i) {
        float* dst = i == 0 ? ubo.clearcoatUvXform0
                   : i == 1 ? ubo.clearcoatUvXform1
                            : ubo.clearcoatUvXform2;
        packUvTransformMatrix(params.clearcoatUvTransform[i].scale[0],
                              params.clearcoatUvTransform[i].scale[1],
                              params.clearcoatUvTransform[i].rotation,
                              params.clearcoatUvTransformIsKHR[i], dst);
        ubo.clearcoatUvOffsetX[i] = params.clearcoatUvTransform[i].offset[0];
        ubo.clearcoatUvOffsetY[i] = params.clearcoatUvTransform[i].offset[1];
    }
    ubo.transmissionFactors[0] = params.transmissionFactor;
    ubo.transmissionFactors[1] = params.thicknessFactor;
    ubo.transmissionFactors[2] = std::isfinite(params.attenuationDistance)
        ? params.attenuationDistance : 0.0f;
    ubo.transmissionFactors[3] = params.ior;
    ubo.attenuationColor[0] = params.attenuationColor[0];
    ubo.attenuationColor[1] = params.attenuationColor[1];
    ubo.attenuationColor[2] = params.attenuationColor[2];
    ubo.attenuationColor[3] = params.volume ? 1.0f : 0.0f;
    ubo.transmissionTextureFlags[0] = params.hasTransmissionTexture ? 1.0f : 0.0f;
    ubo.transmissionTextureFlags[1] = params.hasThicknessTexture ? 1.0f : 0.0f;
    ubo.transmissionTextureFlags[2] = params.transmission ? 1.0f : 0.0f;
    packUvTransformMatrix(params.transmissionUvTransform.scale[0],
                          params.transmissionUvTransform.scale[1],
                          params.transmissionUvTransform.rotation,
                          params.transmissionUvTransformIsKHR,
                          ubo.transmissionUvXform);
    packUvTransformMatrix(params.thicknessUvTransform.scale[0],
                          params.thicknessUvTransform.scale[1],
                          params.thicknessUvTransform.rotation,
                          params.thicknessUvTransformIsKHR,
                          ubo.thicknessUvXform);
    ubo.transmissionUvOffsets[0] = params.transmissionUvTransform.offset[0];
    ubo.transmissionUvOffsets[1] = params.transmissionUvTransform.offset[1];
    ubo.transmissionUvOffsets[2] = params.thicknessUvTransform.offset[0];
    ubo.transmissionUvOffsets[3] = params.thicknessUvTransform.offset[1];
    packLegacySpecular(params,ubo);
}

// [LEGACY-FACE-SIGN] (b') NEON back-face fix (lane-MAT 2026-11-06): the ONE choke point (header comment).
// The params packer leaves transmissionTextureFlags[3] at the memset 0 (only [0..2] are written above),
// so a material whose s is 0 is byte-identical to the plain packer.
void ResourceManager::packMaterialGpuRecord(const InternalMaterial& mat, const MaterialParams& params, MaterialUBOData& ubo) {
    packMaterialUBOData(params, ubo);
    ubo.transmissionTextureFlags[3] = mat.legacyFaceSign;
}

void ResourceManager::updateMaterial(MaterialHandle handle, const MaterialParams& params) {
    auto* mat = _materialPool.get(handle);
    if (!mat) return;
    Renderer_RequestNumericMaterialRoles(params);
    if(missingNumericCompanion1176(params)) {
        mat->pendingParams1176=params;mat->pendingRoles1176=true;return;
    }
    mat->pendingRoles1176=false;
    publishMaterialParams1179(mat,params);
}

// Owner-thread publication only: caller establishes ready texture/role state.
// UV-only operations may publish the usable state without cancelling desired resources.
void ResourceManager::publishMaterialParams1179(InternalMaterial* mat,const MaterialParams& params) {
    // [LEGACY-FACE-SIGN] this compare packs params alone on BOTH sides: s is the same material's on both, so
    // it cannot change the verdict. Not a UBO write, so not one of the 4 choke-point sites.
    MaterialUBOData reflectionNext{},reflectionPrevious{};packMaterialUBOData(params,reflectionNext);packMaterialUBOData(mat->params,reflectionPrevious);
    const TextureHandle nextTextures[]={params.albedoTexture,params.normalTexture,params.metallicRoughnessTexture,params.emissiveTexture,params.clearcoatTexture,params.clearcoatRoughnessTexture,params.clearcoatNormalTexture,params.transmissionTexture,params.thicknessTexture};
    const auto& old=mat->params;
    const TextureHandle oldTextures[]={old.albedoTexture,old.normalTexture,old.metallicRoughnessTexture,old.emissiveTexture,old.clearcoatTexture,old.clearcoatRoughnessTexture,old.clearcoatNormalTexture,old.transmissionTexture,old.thicknessTexture};
    const bool reflectionChanged=std::memcmp(&reflectionNext,&reflectionPrevious,sizeof(reflectionNext))!=0
      ||std::memcmp(nextTextures,oldTextures,sizeof(nextTextures))!=0
      ||std::memcmp(params.samplerCodes,old.samplerCodes,sizeof(params.samplerCodes))!=0
      ||std::memcmp(params.clearcoatSamplerCodes,old.clearcoatSamplerCodes,sizeof(params.clearcoatSamplerCodes))!=0
      ||params.transmissionSamplerCode!=old.transmissionSamplerCode||params.thicknessSamplerCode!=old.thicknessSamplerCode;
    if(reflectionChanged) _shadowResourceRevision.fetch_add(1,std::memory_order_release);
    if(reflectionChanged && mat->staticReflectionSource)_reflectionRevision.fetch_add(1,std::memory_order_release);
    mat->params = params;
    mat->publishSerial = ++_publishSerialNext;

    MaterialUBOData ubo;
    packMaterialGpuRecord(*mat, params, ubo);   // [LEGACY-FACE-SIGN] pack site 2 of 4 (updateMaterial)
    // Only the current slot's fence has retired. The other slot can still be
    // consumed by the GPU and is refreshed at its next fence boundary.
    memcpy(mat->uboMapped[_currentFrame], &ubo, sizeof(ubo));

    // Always re-write descriptors: even if texture handle integers haven't
    // changed, the underlying VkImageView may have been destroyed and
    // re-created during progressive refinement (RT-2c).
    //
    // TP device-lost arc (audit #2): only the CURRENT slot is written now —
    // its fence was waited in prepareFrame, so its prior command buffer
    // retired. Writing the OTHER slot here raced its still-executing frame
    // (vkUpdateDescriptorSets on a set referenced by in-flight work; no
    // UPDATE_AFTER_BIND on these pools) — a fault that storms during post-TP
    // cold-load refinement. The other slot is flagged and rewritten by
    // drainPendingDescriptorRewrites right after ITS fence wait; params are
    // re-pointed above, so the deferred write picks up the latest state.
    writeMaterialDescriptors(mat, _currentFrame);
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++)
        if (f != _currentFrame) {
            mat->descRewritePending[f] = true;
#ifdef JOINT_NATIVE_RECORDER
            JR_HOOK(jr::pending(mat->jointHandle,jr::bits(mat->descriptorSet[f]),f,1));
#endif
        }
}

void ResourceManager::queueMaterialUpdate(MaterialHandle handle,
                                          const MaterialParams& params) {
    MaterialOperation op;
    op.type = MaterialOperationType::Update;
    op.material = handle;
    op.params = params;
    std::lock_guard<std::mutex> lock(_materialOperationMutex);
    _materialOperations.push_back(op);
}

void ResourceManager::queueMaterialsRebind(TextureHandle oldHandle,
                                           TextureHandle newHandle) {
    MaterialOperation op;
    op.type = MaterialOperationType::Rebind;
    op.oldTexture = oldHandle;
    op.newTexture = newHandle;
    std::lock_guard<std::mutex> lock(_materialOperationMutex);
    _materialOperations.push_back(op);
}

MaterialFrameHook g_materialFrameHook = nullptr;

bool ResourceManager::writeMaterialUvTransforms(MaterialHandle handle, const TextureTransform uv[4]) {
    auto* mat = _materialPool.get(handle);
    if (!mat || !mat->uboMapped[_currentFrame]) return false;
    // uvXform0..3 then uvOffsetX[4], uvOffsetY[4]: one contiguous 96-byte run of MaterialUBOData.
    struct { float xf[4][4]; float ox[4]; float oy[4]; } run;
    static_assert(sizeof(run) == 96, "uv run");
    static_assert(offsetof(MaterialUBOData, uvOffsetY) + 16 - offsetof(MaterialUBOData, uvXform0) == 96, "uv run layout");
    for (int i = 0; i < 4; ++i) {
        mat->params.uvTransform[i] = uv[i];
        if (mat->pendingRoles1176) mat->pendingParams1176.uvTransform[i] = uv[i];
        packUvTransformMatrix(uv[i].scale[0], uv[i].scale[1], uv[i].rotation, mat->params.uvTransformIsKHR[i], run.xf[i]);
        run.ox[i] = uv[i].offset[0]; run.oy[i] = uv[i].offset[1];
    }
    std::memcpy(static_cast<char*>(mat->uboMapped[_currentFrame]) + offsetof(MaterialUBOData, uvXform0), &run, sizeof(run));
    return true;
}

void ResourceManager::drainQueuedMaterialOperations() {
    std::vector<MaterialOperation> operations;
    {
        std::lock_guard<std::mutex> lock(_materialOperationMutex);
        operations.swap(_materialOperations);
    }
    for (const MaterialOperation& op : operations) {
        if (op.type == MaterialOperationType::Update)
            updateMaterial(op.material, op.params);
        else
            rebindMaterialsForTexture(op.oldTexture, op.newTexture);
    }
}

// Eager material rebind on texture REPLACEMENT (cross-texture flash fix).
// When TextureManager replaces a UUID's texture (progressive refinement or
// re-fit downgrade gives the UUID a NEW VkImage/handle), every material that
// referenced the texture keeps TWO stale references:
//   (a) the OLD TextureHandle in mat->params.{albedo,normal,mr,emissive}Texture
//   (b) the OLD VkImageView baked into both per-frame descriptor sets at the
//       last writeMaterialDescriptors call.
// Until the old handle's deferred destroy runs, the material keeps sampling
// the OLD image (stale pixels + the SAME texture resident twice in VRAM);
// after the destroy, validateMaterialTextures only downgrades the binding to
// the fallback view — it has no UUID→handle knowledge, so it can never find
// the new image, and the freed pool region's reuse is what produces the
// cross-texture flash. This re-points (a), rewrites the retired current slot,
// and defers every other slot to its own fence boundary. Queued caller updates
// and rebinds reach this function in FIFO order.
// Cost: O(alive materials) scan per replaced texture (4 handle compares per
// slot) — there is no reverse texture→material index; replacement events are
// small per-frame batches, and [TEX-REBIND] telemetry tracks the volume.
uint32_t ResourceManager::rebindMaterialsForTexture(TextureHandle oldHandle,
                                                    TextureHandle newHandle) {
    if (oldHandle == INVALID_TEXTURE || newHandle == INVALID_TEXTURE ||
        oldHandle == newHandle)
        return 0;
    uint32_t touched = 0;
    _materialPool.forEach([&](InternalMaterial& mat) {
        if(mat.pendingRoles1176) {
            auto& p=mat.pendingParams1176;
            TextureHandle* hs[]={&p.albedoTexture,&p.normalTexture,&p.metallicRoughnessTexture,
              &p.emissiveTexture,&p.clearcoatTexture,&p.clearcoatRoughnessTexture,
              &p.clearcoatNormalTexture,&p.transmissionTexture,&p.thicknessTexture};
            for(auto h:hs)if(*h==oldHandle)*h=newHandle;
            if(pendingMaterialReady1176(p)) {
                const auto desired=p;
                // No new TM demand/lock here: every desired role was registered
                // before staging; updateMaterial below would re-enter a TM lock.
                mat.pendingRoles1176=false;
                MaterialUBOData ubo;packMaterialGpuRecord(mat,desired,ubo);   // [LEGACY-FACE-SIGN] pack site 3 of 4
                mat.params=desired;
                std::memcpy(mat.uboMapped[_currentFrame],&ubo,sizeof(ubo));
                writeMaterialDescriptors(&mat,_currentFrame);
                for(int f=0;f<FRAMES_IN_FLIGHT;++f)if(f!=_currentFrame)mat.descRewritePending[f]=true;
                if(mat.staticReflectionSource)_reflectionRevision.fetch_add(1,std::memory_order_release);
                ++touched;
            }
        }
        bool refs = false;
        if (mat.params.albedoTexture == oldHandle) {
            mat.params.albedoTexture = newHandle; refs = true;
        }
        if (mat.params.normalTexture == oldHandle) {
            mat.params.normalTexture = newHandle; refs = true;
        }
        if (mat.params.metallicRoughnessTexture == oldHandle) {
            mat.params.metallicRoughnessTexture = newHandle; refs = true;
        }
        if (mat.params.emissiveTexture == oldHandle) {
            mat.params.emissiveTexture = newHandle; refs = true;
        }
        if (mat.params.clearcoatTexture == oldHandle) {
            mat.params.clearcoatTexture = newHandle; refs = true;
        }
        if (mat.params.clearcoatRoughnessTexture == oldHandle) {
            mat.params.clearcoatRoughnessTexture = newHandle; refs = true;
        }
        if (mat.params.clearcoatNormalTexture == oldHandle) {
            mat.params.clearcoatNormalTexture = newHandle; refs = true;
        }
        if (mat.params.transmissionTexture == oldHandle) {
            mat.params.transmissionTexture = newHandle; refs = true;
        }
        if (mat.params.thicknessTexture == oldHandle) {
            mat.params.thicknessTexture = newHandle; refs = true;
        }
        if (!refs) return;
        // Defensive: createMaterial VK_CHECKs descriptor allocation, so alive
        // materials always have both sets; guard anyway (params are already
        // re-pointed above, which is strictly more correct either way).
        if (mat.descriptorSet[0] == VK_NULL_HANDLE) return;
        // TP device-lost arc (audit #2): current slot now, other slot at its
        // fence boundary — same rationale as updateMaterial above.
        writeMaterialDescriptors(&mat, _currentFrame);
        for (int f = 0; f < FRAMES_IN_FLIGHT; f++)
            if (f != _currentFrame) {
                mat.descRewritePending[f] = true;
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::pending(mat.jointHandle,jr::bits(mat.descriptorSet[f]),f,1));
#endif
            }
        touched++;
    });
    return touched;
}

// TP device-lost arc (audit #2): frame-boundary drain. Called from prepareFrame
// right after setCurrentFrame(), i.e. immediately after this slot's fence wait:
// the slot's prior command buffer has fully retired, so rewriting its
// descriptor sets is legal. O(alive materials) flag scan per frame (~µs);
// last-write-wins: copy the latest logical params into this slot before its
// descriptor is rewritten.
void ResourceManager::drainPendingDescriptorRewrites() {
    const int f = _currentFrame;
    _materialPool.forEach([&](InternalMaterial& mat) {
        if (!mat.descRewritePending[f]) return;
        mat.descRewritePending[f] = false;
        if (mat.descriptorSet[f] == VK_NULL_HANDLE) return;
        MaterialUBOData ubo;
        packMaterialGpuRecord(mat, mat.params, ubo);   // [LEGACY-FACE-SIGN] pack site 4 of 4
        memcpy(mat.uboMapped[f], &ubo, sizeof(ubo));

#ifdef JOINT_NATIVE_RECORDER
        JR_HOOK(jr::pending(mat.jointHandle,jr::bits(mat.descriptorSet[f]),f,2));
        mat.jointDeferred=true;
#endif
        writeMaterialDescriptors(&mat, f);
#ifdef JOINT_NATIVE_RECORDER
        mat.jointDeferred=false;
#endif

    });
}

bool ResourceManager::pinShadowMaterial(MaterialHandle h) {
    auto* m=_materialPool.get(h);
    if (!m || m->shadowOwner.destroyPending || m->shadowOwner.pins == UINT32_MAX) return false;
    return m->shadowOwner.pin();
}
void ResourceManager::unpinShadowMaterial(MaterialHandle h) {
    auto* m=_materialPool.get(h);
    if (!m) return;
    bool idle=false;
    if (m->shadowOwner.release(idle)) { destroyMaterial(h,idle);
    }
}
void ResourceManager::destroyMaterial(MaterialHandle handle, bool gpuIdle) {
    auto* mat = _materialPool.get(handle);
    if (!mat) return;
    if (mat->shadowOwner.requestDestroy(gpuIdle)) {
        _shadowResourceRevision.fetch_add(1,std::memory_order_release);
        return;
    }

    // gpuIdle=true when caller has already ensured GPU is done (deferred destruction).
    // gpuIdle=false (default) does a full pipeline stall for safety.
    if (!gpuIdle) ladder_gpu::device_wait_idle(_ctx->device);

    // Free BOTH per-frame descriptor sets
    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) {
        if (mat->descriptorSet[f] != VK_NULL_HANDLE) {
#ifdef JOINT_NATIVE_RECORDER
            VkResult res = jr::materialFreeSet(_ctx->device, _descriptorPool, &mat->descriptorSet[f], handle, f);
#else
            VkResult res = vkFreeDescriptorSets(_ctx->device, _descriptorPool, 1, &mat->descriptorSet[f]);
#endif

            if (res != VK_SUCCESS) {
                // Session-17 Option E A4: log-and-continue on free errors (leak telemetry)
                fprintf(stderr, "[WARN] vkFreeDescriptorSets returned %d for handle %llu (frame %d)\n",
                        (int)res, (unsigned long long)handle, f);
                _descriptorDestroyFailureCount++;
            }
        }
    }
    if (_descriptorSetAllocCount > 0) _descriptorSetAllocCount--;
    _descriptorSetDestroyedTotal++;  // Session-17 Option E: cumulative destroy counter (counts material-level, matches createMaterial counter)

    // Free pool allocation (decrements refcount on both frame pools)
    if (mat->uboPoolBlockIndex >= 0) {
        uboPoolFree(mat->uboPoolBlockIndex);
    }
    // Fallback: individual buffer (shouldn't happen with pool active)
    if (mat->uboBuffer != VK_NULL_HANDLE) {
        JR_vkDestroyBuffer(_ctx->device, mat->uboBuffer, nullptr);
        if (mat->uboMemory != VK_NULL_HANDLE)
            vkFreeMemory(_ctx->device, mat->uboMemory, nullptr);
    }
    _materialPool.free(handle);
    _reflectionRevision.fetch_add(1,std::memory_order_release);
    if (_materialAllocCount > 0) _materialAllocCount--;
}

// ---------------------------------------------------------------------------
// Material Helpers
// ---------------------------------------------------------------------------

VkImageView ResourceManager::resolveTextureView(TextureHandle handle, VkImageView fallback) {
    if (handle == INVALID_TEXTURE) return fallback;
    auto* tex = _texturePool.get(handle);
    // [UAF-FIX] a retiring texture is unpublished: nothing new may point at its view.
    return (tex && !tex->uafRetiring && tex->view != VK_NULL_HANDLE) ? tex->view : fallback;
}

VkImageView ResourceManager::resolveDataTextureView(TextureHandle handle,VkImageView fallback) {
    const auto* tex=_texturePool.get(handle);
    return tex && !tex->uafRetiring && tex->dataView ? tex->dataView : fallback;
}

bool ResourceManager::validateMaterialTextures(InternalMaterial* mat, int frame) {
    if (!mat) return false;
    // [UAF-WIT] every bind site runs this, so it is where a material's textures are
    // known to be used by the frame being recorded.
    if (uafStampsEnabled()) {
        const auto& p = mat->params;
        for (TextureHandle h : {p.albedoTexture, p.normalTexture, p.metallicRoughnessTexture,
                                p.emissiveTexture, p.clearcoatTexture, p.clearcoatRoughnessTexture,
                                p.clearcoatNormalTexture, p.transmissionTexture, p.thicknessTexture})
            if (h != INVALID_TEXTURE) uafStampTexture(h);
    }
    const TextureHandle staleH = staleMaterialTexture(mat);
    if (staleH != INVALID_TEXTURE) {
        noteRetireFallback(staleH);   // [UAF-FIX] counts only if it is retiring
        static uint32_t sCount = 0;
        sCount++;
        if (sCount <= 10 || (sCount % 1000) == 0) {
            fprintf(stdout, "[DESC-VALIDATE] Rewrote stale material descriptors (total=%u staleHandle=%llu)\n",
                    sCount, (unsigned long long)staleH);
            fflush(stdout);
        }
        writeMaterialDescriptors(mat, frame);
        return true;
    }
    return false;
}

void ResourceManager::writeMaterialDescriptors(InternalMaterial* mat, int frame) {
    // S22: Use pool block's shared buffer with material's offset as descriptor offset
    VkDescriptorBufferInfo bufInfo = {};
    bufInfo.buffer = _uboMemPool[frame][mat->uboPoolBlockIndex].buffer;
    bufInfo.offset = mat->uboOffset;
    bufInfo.range = sizeof(MaterialUBOData);

    VkDescriptorImageInfo albedoInfo = {};
    albedoInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    albedoInfo.imageView = resolveTextureView(mat->params.albedoTexture, _defaultWhiteView);
    albedoInfo.sampler = pbrSampler(mat->params.samplerCodes[0]);

    VkDescriptorImageInfo normalInfo = {};
    normalInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    normalInfo.imageView = ((mat->params.isPBR || mat->params.legacyAuthored) ? resolveDataTextureView(mat->params.normalTexture, _defaultDataNormalView) : resolveTextureView(mat->params.normalTexture, _defaultNormalView));
    normalInfo.sampler = pbrSampler(mat->params.samplerCodes[1]);

    VkDescriptorImageInfo mrInfo = {};
    mrInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    mrInfo.imageView = ((mat->params.isPBR || legacySpecularContract(mat->params)) ? resolveDataTextureView(mat->params.metallicRoughnessTexture, _defaultMRView) : resolveTextureView(mat->params.metallicRoughnessTexture, _defaultMRView));
    mrInfo.sampler = pbrSampler(mat->params.samplerCodes[2]);

    VkDescriptorImageInfo emissiveInfo = {};
    emissiveInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    emissiveInfo.imageView = resolveTextureView(mat->params.emissiveTexture, _defaultWhiteView);
    emissiveInfo.sampler = pbrSampler(mat->params.samplerCodes[3]);

    VkDescriptorImageInfo clearcoatInfo = {};
    clearcoatInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    clearcoatInfo.imageView = resolveDataTextureView(mat->params.clearcoatTexture, _defaultWhiteView);
    clearcoatInfo.sampler = pbrSampler(mat->params.clearcoatSamplerCodes[0]);
    VkDescriptorImageInfo clearcoatRoughnessInfo = {};
    clearcoatRoughnessInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    clearcoatRoughnessInfo.imageView = resolveDataTextureView(mat->params.clearcoatRoughnessTexture, _defaultWhiteView);
    clearcoatRoughnessInfo.sampler = pbrSampler(mat->params.clearcoatSamplerCodes[1]);
    VkDescriptorImageInfo clearcoatNormalInfo = {};
    clearcoatNormalInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    clearcoatNormalInfo.imageView = resolveDataTextureView(mat->params.clearcoatNormalTexture, _defaultDataNormalView);
    clearcoatNormalInfo.sampler = pbrSampler(mat->params.clearcoatSamplerCodes[2]);

    VkDescriptorImageInfo transmissionInfo = {};
    transmissionInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    transmissionInfo.imageView = resolveDataTextureView(mat->params.transmissionTexture, _defaultWhiteView);
    transmissionInfo.sampler = pbrSampler(mat->params.transmissionSamplerCode);
    VkDescriptorImageInfo thicknessInfo = {};
    thicknessInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    thicknessInfo.imageView = resolveDataTextureView(mat->params.thicknessTexture, _defaultWhiteView);
    thicknessInfo.sampler = pbrSampler(mat->params.thicknessSamplerCode);

    VkWriteDescriptorSet writes[10] = {};

    writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[0].dstSet = mat->descriptorSet[frame];
    writes[0].dstBinding = 0;
    writes[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
    writes[0].descriptorCount = 1;
    writes[0].pBufferInfo = &bufInfo;

    writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[1].dstSet = mat->descriptorSet[frame];
    writes[1].dstBinding = 1;
    writes[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[1].descriptorCount = 1;
    writes[1].pImageInfo = &albedoInfo;

    writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[2].dstSet = mat->descriptorSet[frame];
    writes[2].dstBinding = 2;
    writes[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[2].descriptorCount = 1;
    writes[2].pImageInfo = &normalInfo;

    writes[3].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[3].dstSet = mat->descriptorSet[frame];
    writes[3].dstBinding = 3;
    writes[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[3].descriptorCount = 1;
    writes[3].pImageInfo = &mrInfo;

    writes[4].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[4].dstSet = mat->descriptorSet[frame];
    writes[4].dstBinding = 4;
    writes[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[4].descriptorCount = 1;
    writes[4].pImageInfo = &emissiveInfo;

    VkDescriptorImageInfo* clearcoatInfos[3] = {
        &clearcoatInfo, &clearcoatRoughnessInfo, &clearcoatNormalInfo
    };
    for (uint32_t i = 0; i < 3; ++i) {
        writes[5 + i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[5 + i].dstSet = mat->descriptorSet[frame];
        writes[5 + i].dstBinding = 5 + i;
        writes[5 + i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[5 + i].descriptorCount = 1;
        writes[5 + i].pImageInfo = clearcoatInfos[i];
    }
    VkDescriptorImageInfo* transmissionInfos[2] = {
        &transmissionInfo, &thicknessInfo
    };
    for (uint32_t i = 0; i < 2; ++i) {
        writes[8 + i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[8 + i].dstSet = mat->descriptorSet[frame];
        writes[8 + i].dstBinding = 8 + i;
        writes[8 + i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[8 + i].descriptorCount = 1;
        writes[8 + i].pImageInfo = transmissionInfos[i];
    }


#ifdef JOINT_NATIVE_RECORDER
    const uint64_t jointTextures[10]={0,mat->params.albedoTexture,mat->params.normalTexture,
        mat->params.metallicRoughnessTexture,mat->params.emissiveTexture,mat->params.clearcoatTexture,
        mat->params.clearcoatRoughnessTexture,mat->params.clearcoatNormalTexture,
        mat->params.transmissionTexture,mat->params.thicknessTexture};
    auto jointFinal=[&](uint64_t branch)->uint64_t {
        for(uint32_t i=5;jr::enabled() && i<10;i++){
            auto* image=const_cast<VkDescriptorImageInfo*>(writes[i].pImageInfo);
            uint64_t view=jr::bits(image->imageView);
            if(jr::substitute(mat->jointHandle,frame,i,jointTextures[i],view,mat->jointDeferred))
                image->imageView=(VkImageView)view;
        }
        return jr::writes(_ctx->device,10,writes,mat->jointHandle,frame,mat->uboMapped[frame],
            sizeof(MaterialUBOData),jointTextures,branch);
    };

#endif
    // BUG-A2-005: parallel-mode external sync per Vulkan spec
    if (g_rendererParallelMode) {
        std::lock_guard<std::mutex> lock(g_descriptorWriteMutex);

#ifdef JOINT_NATIVE_RECORDER
        uint64_t jointCall=jointFinal(1);
#endif
        vkUpdateDescriptorSets(_ctx->device, 10, writes, 0, nullptr);
#ifdef JOINT_NATIVE_RECORDER
        jr::ownershipWriteComplete(jointCall,mat->jointHandle,frame);
#endif
    } else {

#ifdef JOINT_NATIVE_RECORDER
        uint64_t jointCall=jointFinal(2);
#endif
        vkUpdateDescriptorSets(_ctx->device, 10, writes, 0, nullptr);
#ifdef JOINT_NATIVE_RECORDER
        jr::ownershipWriteComplete(jointCall,mat->jointHandle,frame);
#endif
    }
}

#ifdef JOINT_NATIVE_RECORDER
void ResourceManager::jointReleaseTextureLease() {
    // Caller has completed the recorded measurement and proved device idle.
    if(!jointHeldTextureValid)return;
    auto& tex=jointHeldTexture;
    const auto retiredView=tex.view;
    releaseTextureRoles(tex);
    JR_HOOK(auto r=jr::record(JR_TEXTURE);r.data[0]=3;r.data[1]=jointHeldHandle;r.data[2]=jr::bits(retiredView);jr::emit(r));
    jointHeldTexture={};jointHeldTextureValid=false;jr::releaseLease();
}

#endif
