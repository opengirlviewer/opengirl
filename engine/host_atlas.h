/* host_atlas.h — Host-visible parallel allocator for TAM Warm-tier (Session-42 S2).
 *
 * Provides a parallel buffer atlas backed by HOST_VISIBLE memory, distinct from
 * the existing DEVICE_LOCAL atlas in resource_manager. Used as the secondary
 * residency for the Warm tier of the TAM Warm-tier mesh-cache architecture
 * (see memory/project_tam_warm_tier_design.md §2 Option B + §3 Vulkan memory
 * mechanics).
 *
 * Two memory-architecture paths:
 *   - UMA_UNIFIED:        DEVICE_LOCAL + HOST_VISIBLE combined memory type, ≥2 GB
 *                         heap. Used on UMA iGPU systems (e.g., AMD Radeon 680M
 *                         with 64 GB shared system RAM). Demote/promote becomes
 *                         metadata-only: same physical backing, different LRU
 *                         policy.
 *   - DISCRETE_SEPARATE:  HOST_VISIBLE + HOST_COHERENT region in pinned system
 *                         RAM (NOT BAR-mapped — BAR is typically ~256 MB on
 *                         discrete). Used on discrete-GPU systems (e.g., RTX
 *                         3070 8 GB). Demote requires real DEVICE→HOST DMA copy
 *                         + slot reallocation; promote requires HOST→DEVICE
 *                         copy.
 *
 * Path is detected at engine init via hostAtlasDetectUmaMemoryType().
 *
 * Allocator semantics mirror ResourceManager::atlasSuballocate / atlasFree
 * (resource_manager.cpp:730-801) exactly: first-fit free-list scan with
 * bump-pointer fallback; neighbor-coalescing free.
 *
 * SCOPE (Session-42 S2 build-only):
 *   - This header declares the API; implementations are in host_atlas.cpp.
 *   - Per-frame demote/promote queue infrastructure lives in mesh_cache.cpp
 *     (uses this module's allocator for slot management).
 *   - Haskell-side wiring (CEWarm constructor, FFI, V2.0 evictOldest demote-
 *     branch, lookupMesh CEWarm-handling) deferred to S3.
 *   - Cohort validation deferred to S4.
 */
#ifndef HOST_ATLAS_H
#define HOST_ATLAS_H

#include "vk_context.h"

#include <atomic>
#include <cstdint>
#include <map>
#include <mutex>

/* Memory-architecture path. Set once at engine init by
 * hostAtlasDetectUmaMemoryType() and immutable thereafter. Consumers branch on
 * this to decide whether demote/promote needs a real DMA copy. */
typedef enum {
    HOST_ATLAS_PATH_UNINITIALIZED      = 0,
    HOST_ATLAS_PATH_UMA_UNIFIED        = 1, /* single backing, metadata-only tier */
    HOST_ATLAS_PATH_DISCRETE_SEPARATE  = 2  /* separate HOST_VISIBLE region, real DMA */
} HostAtlasPath_t;

/* Parallel to ResourceManager::AtlasBuffer (resource_manager.h:330-348) but
 * backed by HOST_VISIBLE memory. Persistently mapped via vkMapMemory at init
 * for zero-cost CPU writes; both paths support this. */
struct HostAtlasBuffer {
    VkBuffer       buffer       = VK_NULL_HANDLE;
    VkDeviceMemory memory       = VK_NULL_HANDLE;
    void*          mapped       = nullptr;  /* persistently mapped */
    uint32_t       capacity     = 0;
    uint32_t       nextOffset   = 0;
    uint32_t       allocCount   = 0;
    uint32_t       alignment    = 1;
    /* Free-list of reclaimed regions, ordered by offset for O(log n) coalescing.
     * Populated by hostAtlasFree on slot release; scanned first by
     * hostAtlasSuballocate before bump-pointer fall-through. */
    std::map<uint32_t, uint32_t> freeList; /* offset -> size */
    std::mutex     mutex;                  /* protects nextOffset, allocCount, freeList */
    /* Monotonic count of UINT32_MAX returns (allocator-full events). Polled by
     * Haskell mesh-cache for host-tier eviction back-pressure. */
    std::atomic<uint64_t> fullCount{0};

    /* Session-43 Phase 1b a2 PRIMARY discriminators: classify each successful
     * suballoc as either free-list reuse (defragmenting an earlier free) or
     * bump-pointer allocation (extending nextOffset). Ratio + delta correlated
     * with corruption-onset frames per Phase 1a spec §2 a2 row 1. */
    std::atomic<uint64_t> freelistReuses{0};
    std::atomic<uint64_t> bumpAllocs{0};

    /* Session-43 TAM α-deep Item 1 — lazy materialization.
     * hostAtlasInit() records config into these fields and returns WITHOUT
     * allocating Vulkan resources; the first hostAtlasSuballocate() call
     * triggers hostAtlasEnsureMaterialized() which performs the actual
     * vkCreateBuffer + vkAllocateMemory + vkMapMemory. Eliminates the
     * always-on baseline 2.5 GB committed-memory contribution under
     * low-pressure regimes where no demote ever fires; pays one-time alloc
     * cost (sub-ms to a few ms) on first demote. Per dispatch on TAM
     * α-deep-minus-Bug1 arc Session-43. */
    std::atomic<bool>   materialized{false};
    /* The driver said no to this much memory. The viewer goes on without this atlas; nobody asks again. */
    std::atomic<bool>   refused{false};
    VulkanContext*      deferredCtx           = nullptr;
    VkBufferUsageFlags  deferredUsage         = 0;
    HostAtlasPath_t     deferredPath          = HOST_ATLAS_PATH_UNINITIALIZED;
    uint32_t            deferredUmaTypeIndex  = UINT32_MAX;
    char                deferredName[32]      = {0};
};

/* Detect whether this device exposes a memory type with BOTH DEVICE_LOCAL_BIT
 * AND HOST_VISIBLE_BIT set, on a heap large enough to back a Warm-tier atlas
 * (≥ 2 GB threshold), AND whether the device is INTEGRATED ([UMA-DEVTYPE]
 * 2026-10-29: with resizable BAR a discrete card passes the size test; see
 * host_atlas_uma_policy.h). Both must hold for UMA_UNIFIED.
 *
 * Returns the memoryTypeIndex on success; UINT32_MAX if no eligible type
 * exists (in which case caller falls back to DISCRETE_SEPARATE path).
 * Always fills *out_path:
 *   - HOST_ATLAS_PATH_UMA_UNIFIED        on success
 *   - HOST_ATLAS_PATH_DISCRETE_SEPARATE  on no-eligible-type
 * On success, also fills *out_heap_size_bytes with the heap's reported size.
 *
 * NOTE: This is a one-shot scan called at engine init; result is cached in
 * ResourceManager. Per-frame queries would be wasteful per
 * `feedback_vk_memory_budget_query_per_frame_cost.md`. */
uint32_t hostAtlasDetectUmaMemoryType(VulkanContext* ctx,
                                       HostAtlasPath_t* out_path,
                                       VkDeviceSize* out_heap_size_bytes);

/* Configure a host atlas backing buffer (lazy variant — Session-43 TAM α-deep
 * Item 1). Records the config in the HostAtlasBuffer's deferred-init fields
 * and returns WITHOUT allocating any Vulkan resources. The first
 * hostAtlasSuballocate() call triggers hostAtlasEnsureMaterialized() which
 * performs:
 *   - UMA path:      vkCreateBuffer + vkAllocateMemory with
 *                    DEVICE_LOCAL+HOST_VISIBLE+HOST_COHERENT via
 *                    uma_memory_type_index (from detection), persistently
 *                    mapped.
 *   - DISCRETE path: vkCreateBuffer + vkAllocateMemory with
 *                    HOST_VISIBLE+HOST_COHERENT via
 *                    VulkanContext::findMemoryType (uma_memory_type_index
 *                    ignored), persistently mapped.
 * Aborts on Vulkan error (matches engine convention) when materialization
 * eventually fires. */
void hostAtlasInit(VulkanContext*    ctx,
                   HostAtlasBuffer&  atlas,
                   uint32_t          size,
                   uint32_t          alignment,
                   VkBufferUsageFlags usage,
                   HostAtlasPath_t   path,
                   uint32_t          uma_memory_type_index,
                   const char*       name);

/* Idempotent. Performs the actual VkBuffer + VkDeviceMemory allocation +
 * persistent map — the work that hostAtlasInit() now defers (Session-43 TAM
 * α-deep Item 1). Triggered automatically by the first hostAtlasSuballocate()
 * call (first-demote-fire); subsequent calls are no-ops. Thread-safe via a
 * double-checked-lock on atlas.mutex.
 *
 * When the driver refuses, `materialized` stays false, `buffer` stays VK_NULL_HANDLE and hostAtlasSuballocate() returns
 * UINT32_MAX, as for a full atlas. */
void hostAtlasEnsureMaterialized(HostAtlasBuffer& atlas);

/* Both atlases, or none: a mesh moves with its vertices and its indices, and a card that has no room for one of the two needs
 * the other one's memory for its textures. Only at the start, on one thread: nothing may be in either of them yet. */
void hostAtlasEnsureBothOrNone(HostAtlasBuffer& vertex, HostAtlasBuffer& index);

/* Tear down a host atlas. Unmaps + destroys VkBuffer + frees VkDeviceMemory.
 * Caller must guarantee no outstanding suballocs reference this atlas. No-op
 * when hostAtlasEnsureMaterialized() never fired (lazy atlases that were never
 * touched). */
void hostAtlasCleanup(VulkanContext* ctx, HostAtlasBuffer& atlas);

/* First-fit free-list scan with bump-pointer fall-through. Returns suballoc
 * offset on success; UINT32_MAX (with fullCount incremented) on full.
 * Mirrors ResourceManager::atlasSuballocate exactly. */
uint32_t hostAtlasSuballocate(HostAtlasBuffer& atlas, uint32_t size);

/* Insert (offset, size) into freeList with O(log n) neighbor coalescing.
 * Mirrors ResourceManager::atlasFree exactly. */
void hostAtlasFree(HostAtlasBuffer& atlas, uint32_t offset, uint32_t size);

/* Snapshot for telemetry: live-byte usage + largest contiguous free region.
 * Single mutex acquisition; safe to call from any thread. */
struct HostAtlasUsageStats {
    uint32_t usedBytes;
    uint32_t capacity;
    uint32_t largestFreeContiguous;
};
HostAtlasUsageStats hostAtlasGetUsage(HostAtlasBuffer& atlas);

/* Session-43 Phase 1b a2 telemetry accessor: read freelist-reuse vs bump-alloc
 * counts + atlas-FULL count (matches HostAtlasBuffer atomics). Single relaxed
 * loads; lock-free; safe from any thread. */
void hostAtlasGetReuseStats(HostAtlasBuffer& atlas,
                            uint64_t* out_freelist_reuses,
                            uint64_t* out_bump_allocs,
                            uint64_t* out_full_count);

/* ---------------------------------------------------------------------------
 * T12FREEZE PREWARM (2026-08-18) — where the 2.5 GB is paid.
 *
 * The lazy materialization above (Session-43 TAM α-deep Item 1) moved the
 * 2048+512 MB HOST_VISIBLE vkCreateBuffer/vkAllocateMemory/vkMapMemory off
 * engine init and onto "whoever suballocates first". In a live session that
 * caller turned out to be the per-frame tier drain, ON THE RENDER THREAD,
 * inside an `unsafe` FFI call: 69 of 69 legs that ever demoted froze exactly
 * once, p50 209 ms, max 2,913 ms (`_T12FREEZE_DIAGNOSIS_2026-08-18.md`).
 *
 * The allocation itself is not the defect — WHERE IT IS PAID is. These modes
 * select the payment point. Default is INIT (the freeze cannot occur).
 *
 *   OPENGIRL_HOST_ATLAS_PREWARM = init | 1   (DEFAULT) pay at engine init
 *                               = login | 2            pay at login-complete
 *                               = off  | 0             lazy — PRE-FIX BEHAVIOUR,
 *                                                      control arm only
 *
 * This is an opt-OUT knob (CLAUDE.md "features ship default-on"): unset ==
 * fixed. `off` exists so a control leg can be run from the same binary as the
 * fix legs, which is the only way to hold the DLL byte-identical across arms.
 * ------------------------------------------------------------------------- */
enum HostAtlasPrewarmMode_t {
    HOST_ATLAS_PREWARM_OFF   = 0,
    HOST_ATLAS_PREWARM_INIT  = 1,
    HOST_ATLAS_PREWARM_LOGIN = 2
};

/* Parsed once from the environment on first call, then cached (the value is
 * read from both the init path and the render thread). */
int hostAtlasPrewarmMode(void);

#endif /* HOST_ATLAS_H */
