#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateBuffer jr::objectCreateBuffer
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
/* host_atlas.cpp — Host-visible parallel allocator implementation.
 *
 * See host_atlas.h for design rationale. This file mirrors the structure of
 * resource_manager.cpp's atlasSuballocate / atlasFree (lines 730-801) for the
 * suballocator portion; the init/cleanup paths use VulkanContext helpers that
 * already exist (createVkBuffer, findMemoryType).
 *
 * Scope: Session-42 S2 build-only. Allocator semantics correct + Vulkan plumb
 * end-to-end so engine boots cleanly with a host atlas; the Haskell-side
 * demote/promote consumers land in S3.
 */

#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "host_atlas.h"
#include "host_atlas_uma_policy.h"   // [UMA-DEVTYPE] the pure UMA decision (selftested)

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <chrono>

/* T12FREEZE prewarm mode (2026-08-18). See host_atlas.h for the full rationale.
 * Parsed once; the value is consulted from engine init AND from the render
 * thread, so it must not re-read the environment on a hot path. */
int hostAtlasPrewarmMode(void) {
    static int cached = -1;
    if (cached >= 0) return cached;

    const char* e = og_getenv("OPENGIRL_HOST_ATLAS_PREWARM");
    int mode = HOST_ATLAS_PREWARM_INIT;   /* DEFAULT — the fix is on */
    if (e && *e) {
        if (std::strcmp(e, "0") == 0 || std::strcmp(e, "off") == 0) {
            mode = HOST_ATLAS_PREWARM_OFF;
        } else if (std::strcmp(e, "2") == 0 || std::strcmp(e, "login") == 0) {
            mode = HOST_ATLAS_PREWARM_LOGIN;
        } else {
            mode = HOST_ATLAS_PREWARM_INIT;
        }
    }
    cached = mode;

    const char* name = (mode == HOST_ATLAS_PREWARM_OFF)   ? "off (LAZY — pre-fix control arm)"
                     : (mode == HOST_ATLAS_PREWARM_LOGIN) ? "login (materialize at login-complete)"
                                                          : "init (materialize at engine init)";
    std::fprintf(stdout, "[host_atlas] Prewarm mode: %s\n", name);
    std::fflush(stdout);
    return cached;
}

/* Helper for VkResult check (mirror resource_manager.cpp's VK_CHECK). The
 * existing VK_CHECK macro lives in vk_context.h. */
#ifndef VK_CHECK
#  define VK_CHECK(expr) do { VkResult r = (expr); if (r != VK_SUCCESS) { \
        std::fprintf(stderr, "[host_atlas] VK_CHECK failed: %s = %d\n", #expr, r); \
        std::abort(); \
    } } while (0)
#endif

uint32_t hostAtlasDetectUmaMemoryType(VulkanContext* ctx,
                                       HostAtlasPath_t* out_path,
                                       VkDeviceSize* out_heap_size_bytes) {
    /* 2 GB threshold matches design memo §3 + §9: BAR-mapped memory on discrete
     * GPUs is typically ~256 MB, far below this floor. [UMA-DEVTYPE] 2026-10-29: that
     * assumption fails with resizable BAR (the whole VRAM heap is then HOST_VISIBLE), so
     * the size test alone no longer proves UMA; the device must ALSO be integrated. The
     * decision lives in host_atlas_uma_policy.h (pure, selftested); this function feeds it
     * and prints. */
    static_assert(umapolicy::kDeviceLocalBit == VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, "umapolicy flag mirror");
    static_assert(umapolicy::kHostVisibleBit == VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT, "umapolicy flag mirror");
    static_assert(umapolicy::kDeviceTypeIntegrated == VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU, "umapolicy type mirror");

    VkPhysicalDeviceMemoryProperties memProps;
    vkGetPhysicalDeviceMemoryProperties(ctx->physicalDevice, &memProps);

    /* Session-42 P2 diagnostic: full memoryHeaps[] + memoryTypes[] enumeration
     * BEFORE the 2 GB threshold filter, for cross-platform UMA-detection
     * diagnosis. Banked use case (per A/'s 3-way classification framework):
     * discriminate between
     *   State 1 — NO DEVICE_LOCAL+HOST_VISIBLE type exists at all
     *             → driver-semantics class (Vulkan exposure rejects UMA fast-path)
     *   State 2 — type exists but heap < 2 GB
     *             → threshold-tunable; A/ recommends ≥ atlas-fit-size ≈ 1.28 GB
     *   State 3 — multiple eligible types with varying heaps
     *             → enables per-platform optimal threshold tuning
     * Logging stays in production binary (small, one-shot at boot, useful for
     * future cross-platform diagnostics). fflush right after the enumeration
     * block guarantees the lines are captured even on short smoke runs (per
     * <auto-memory>/feedback_amd_smoke_capture_window.md). */
    std::fprintf(stdout,
        "[host_atlas] memoryTypes enumeration begin (typeCount=%u, heapCount=%u)\n",
        memProps.memoryTypeCount, memProps.memoryHeapCount);
    for (uint32_t h = 0; h < memProps.memoryHeapCount; ++h) {
        const VkMemoryHeap& mh = memProps.memoryHeaps[h];
        std::fprintf(stdout,
            "[host_atlas]   heap[%u] size=%.2f GB heapFlags=0x%08x%s%s\n",
            h,
            static_cast<double>(mh.size) / (1024.0 * 1024.0 * 1024.0),
            mh.flags,
            (mh.flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) ? " DEVICE_LOCAL" : "",
            (mh.flags & VK_MEMORY_HEAP_MULTI_INSTANCE_BIT) ? " MULTI_INSTANCE" : "");
    }
    for (uint32_t i = 0; i < memProps.memoryTypeCount; ++i) {
        const VkMemoryType& mt = memProps.memoryTypes[i];
        const VkDeviceSize heapBytes = (mt.heapIndex < memProps.memoryHeapCount)
            ? memProps.memoryHeaps[mt.heapIndex].size
            : 0;
        std::fprintf(stdout,
            "[host_atlas]   type[%u] heap[%u] heap_size=%.2f GB flags=0x%08x%s%s%s%s%s%s\n",
            i, mt.heapIndex,
            static_cast<double>(heapBytes) / (1024.0 * 1024.0 * 1024.0),
            mt.propertyFlags,
            (mt.propertyFlags & VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT)     ? " DEVICE_LOCAL"     : "",
            (mt.propertyFlags & VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT)     ? " HOST_VISIBLE"     : "",
            (mt.propertyFlags & VK_MEMORY_PROPERTY_HOST_COHERENT_BIT)    ? " HOST_COHERENT"    : "",
            (mt.propertyFlags & VK_MEMORY_PROPERTY_HOST_CACHED_BIT)      ? " HOST_CACHED"      : "",
            (mt.propertyFlags & VK_MEMORY_PROPERTY_LAZILY_ALLOCATED_BIT) ? " LAZILY_ALLOCATED" : "",
            (mt.propertyFlags & VK_MEMORY_PROPERTY_PROTECTED_BIT)        ? " PROTECTED"        : "");
    }
    std::fprintf(stdout, "[host_atlas] memoryTypes enumeration end\n");
    std::fflush(stdout);

    /* [UMA-DEVTYPE] DEFAULT-ON; OPENGIRL_HOST_ATLAS_UMA_DEVTYPE=0 = master's size-only rule. */
    const char* devTypeEnv = og_getenv("OPENGIRL_HOST_ATLAS_UMA_DEVTYPE");
    const bool devTypeOn = !(devTypeEnv && devTypeEnv[0] == '0');
    VkPhysicalDeviceProperties devProps = {};
    vkGetPhysicalDeviceProperties(ctx->physicalDevice, &devProps);

    umapolicy::MemType types[VK_MAX_MEMORY_TYPES];
    uint64_t heapSizes[VK_MAX_MEMORY_HEAPS];
    for (uint32_t i = 0; i < memProps.memoryTypeCount; ++i)
        types[i] = { memProps.memoryTypes[i].propertyFlags, memProps.memoryTypes[i].heapIndex };
    for (uint32_t h = 0; h < memProps.memoryHeapCount; ++h)
        heapSizes[h] = memProps.memoryHeaps[h].size;
    const umapolicy::Decision dec = umapolicy::decide(
        types, memProps.memoryTypeCount, heapSizes, memProps.memoryHeapCount,
        static_cast<uint32_t>(devProps.deviceType), devTypeOn);
    std::fprintf(stdout,
        "[host_atlas] UMA rule: deviceType=%d (%s) devTypeGate=%s sizeEligible=%d\n",
        static_cast<int>(devProps.deviceType),
        devProps.deviceType == VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU ? "integrated"
            : devProps.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU ? "discrete" : "other",
        devTypeOn ? "on" : "off(OPENGIRL_HOST_ATLAS_UMA_DEVTYPE=0)",
        dec.sizeEligible ? 1 : 0);

    const uint32_t bestTypeIdx = dec.typeIdx;
    const VkDeviceSize bestHeapBytes = dec.heapBytes;

    if (dec.devTypeRefused) {
        if (out_path) *out_path = HOST_ATLAS_PATH_DISCRETE_SEPARATE;
        if (out_heap_size_bytes) *out_heap_size_bytes = 0;
        std::fprintf(stdout,
            "[host_atlas] UMA detection: a DEVICE_LOCAL+HOST_VISIBLE type with heap >= 2 GB exists but the "
            "device is not integrated (deviceType=%d; resizable BAR on a discrete GPU?). Path=DISCRETE_SEPARATE.\n",
            static_cast<int>(devProps.deviceType));
        return UINT32_MAX;
    }

    if (bestTypeIdx == UINT32_MAX) {
        if (out_path) *out_path = HOST_ATLAS_PATH_DISCRETE_SEPARATE;
        if (out_heap_size_bytes) *out_heap_size_bytes = 0;
        std::fprintf(stdout,
            "[host_atlas] UMA detection: NO eligible DEVICE_LOCAL+HOST_VISIBLE type "
            "with heap >= 2 GB (typeCount=%u, heapCount=%u). Path=DISCRETE_SEPARATE.\n",
            memProps.memoryTypeCount, memProps.memoryHeapCount);
        return UINT32_MAX;
    }

    if (out_path) *out_path = HOST_ATLAS_PATH_UMA_UNIFIED;
    if (out_heap_size_bytes) *out_heap_size_bytes = bestHeapBytes;
    std::fprintf(stdout,
        "[host_atlas] UMA detection: typeIdx=%u heapBytes=%llu (%.2f GB). Path=UMA_UNIFIED.\n",
        bestTypeIdx,
        static_cast<unsigned long long>(bestHeapBytes),
        static_cast<double>(bestHeapBytes) / (1024.0 * 1024.0 * 1024.0));
    return bestTypeIdx;
}

void hostAtlasInit(VulkanContext*    ctx,
                   HostAtlasBuffer&  atlas,
                   uint32_t          size,
                   uint32_t          alignment,
                   VkBufferUsageFlags usage,
                   HostAtlasPath_t   path,
                   uint32_t          uma_memory_type_index,
                   const char*       name) {
    /* Session-43 TAM α-deep Item 1: record config; defer all Vulkan-resource
     * allocation to first hostAtlasSuballocate() call (first-demote-fire). See
     * host_atlas.h HostAtlasBuffer comment for rationale. */
    atlas.capacity            = size;
    atlas.nextOffset          = 0;
    atlas.allocCount          = 0;
    atlas.alignment           = alignment;
    atlas.mapped              = nullptr;
    atlas.buffer              = VK_NULL_HANDLE;
    atlas.memory              = VK_NULL_HANDLE;
    atlas.fullCount.store(0, std::memory_order_relaxed);
    atlas.materialized.store(false, std::memory_order_relaxed);
    atlas.refused.store(false, std::memory_order_relaxed);
    atlas.deferredCtx          = ctx;
    atlas.deferredUsage        = usage;
    atlas.deferredPath         = path;
    atlas.deferredUmaTypeIndex = uma_memory_type_index;
    if (name) {
        std::snprintf(atlas.deferredName, sizeof(atlas.deferredName), "%s", name);
    } else {
        atlas.deferredName[0] = '\0';
    }

    const char* pathName = (path == HOST_ATLAS_PATH_UMA_UNIFIED) ? "UMA"
                         : (path == HOST_ATLAS_PATH_DISCRETE_SEPARATE) ? "DISCRETE"
                         : "UNINIT";
    std::fprintf(stdout,
        "[host_atlas] Deferred-init configured for %s: %u MB %s, alignment %u bytes; "
        "lazy-materialize on first demote-suballoc.\n",
        atlas.deferredName, size / (1024u * 1024u), pathName, alignment);
    std::fflush(stdout);
}

/* A request to an atlas the driver refused counts like one to a full atlas. MeshCache.hs watches that number and drops its
 * oldest warm meshes when it grows: on an integrated card the only way that memory for new objects comes back. */
static bool refusedBefore(HostAtlasBuffer& atlas) {
    if (!atlas.refused.load(std::memory_order_acquire)) return false;
    atlas.fullCount.fetch_add(1, std::memory_order_relaxed);
    return true;
}

void hostAtlasEnsureMaterialized(HostAtlasBuffer& atlas) {
    /* Fast-path: already materialized. Single atomic load, lock-free. */
    if (atlas.materialized.load(std::memory_order_acquire)) return;
    if (refusedBefore(atlas)) return;

    /* Slow-path: take mutex, double-check, then perform actual allocation.
     * The mutex acquisition order is: EnsureMaterialized() → atlas.mutex
     * (released before suballoc's own atlas.mutex acquisition). No nested
     * locking; suballoc is guaranteed to see materialized==true by the
     * release/acquire pair. */
    std::lock_guard<std::mutex> lock(atlas.mutex);
    if (atlas.materialized.load(std::memory_order_relaxed)) return;
    if (refusedBefore(atlas)) return;

    VulkanContext* const     ctx        = atlas.deferredCtx;
    const VkBufferUsageFlags usage      = atlas.deferredUsage;
    const HostAtlasPath_t    path       = atlas.deferredPath;
    const uint32_t           umaTypeIdx = atlas.deferredUmaTypeIndex;
    const uint32_t           size       = atlas.capacity;

    if (!ctx) {
        std::fprintf(stderr,
            "[host_atlas] EnsureMaterialized: deferredCtx is null for %s — "
            "hostAtlasInit was not called. Aborting materialize.\n",
            atlas.deferredName);
        std::fflush(stderr);
        return;
    }

    /* T12FREEZE (2026-08-18): time the allocation itself. This is the number
     * the prewarm arms MOVE — they do not remove it — so the trade table needs
     * it measured, not inferred from a frame-time column that only sees it when
     * it lands mid-flight. */
    const auto materializeStart = std::chrono::steady_clock::now();

    /* An integrated card with a small shared heap may refuse this much. That is no reason to end the viewer: both callers
     * in resource_manager.cpp take a missing atlas like a full one. The atlas gets the handles when all four calls said yes. */
    VkBuffer       buffer = VK_NULL_HANDLE;
    VkDeviceMemory memory = VK_NULL_HANDLE;
    void*          mapped = nullptr;
    const auto refuse = [&](const char* call, VkResult result) {
        if (buffer != VK_NULL_HANDLE) vkDestroyBuffer(ctx->device, buffer, nullptr);
        if (memory != VK_NULL_HANDLE) vkFreeMemory(ctx->device, memory, nullptr);
        atlas.refused.store(true, std::memory_order_release);
        std::fprintf(stdout, "[host_atlas] %s refused for %s, %u MB (Vulkan error %d). Going on without this atlas.\n",
                     call, atlas.deferredName, size / (1024u * 1024u), static_cast<int>(result));
        std::fflush(stdout);
    };

    VkBufferCreateInfo bci = {};
    bci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bci.size  = size;
    /* TRANSFER_SRC is needed for promote-path (HOST→DEVICE copy from the host
     * atlas back into the device atlas). TRANSFER_DST is needed for demote-
     * path (DEVICE→HOST copy into the host atlas). Both required regardless of
     * UMA path because the queue ops still issue the copies on discrete; on
     * UMA the writes simply land in the same backing memory. */
    bci.usage = usage | VK_BUFFER_USAGE_TRANSFER_SRC_BIT
                      | VK_BUFFER_USAGE_TRANSFER_DST_BIT;
    bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    VkResult result = vkCreateBuffer(ctx->device, &bci, nullptr, &buffer);
    if (result != VK_SUCCESS) {
        buffer = VK_NULL_HANDLE;   // undefined after a refusal
        refuse("vkCreateBuffer", result);
        return;
    }

    VkMemoryRequirements reqs;
    vkGetBufferMemoryRequirements(ctx->device, buffer, &reqs);

    uint32_t memoryTypeIndex;
    if (path == HOST_ATLAS_PATH_UMA_UNIFIED &&
        umaTypeIdx != UINT32_MAX &&
        (reqs.memoryTypeBits & (1u << umaTypeIdx)) != 0u) {
        memoryTypeIndex = umaTypeIdx;
    } else {
        memoryTypeIndex = ctx->findMemoryType(
            reqs.memoryTypeBits,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
            VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
    }

    VkMemoryAllocateInfo ai = {};
    ai.sType           = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize  = reqs.size;
    ai.memoryTypeIndex = memoryTypeIndex;
    result = vkAllocateMemory(ctx->device, &ai, nullptr, &memory);
    if (result != VK_SUCCESS) {
        memory = VK_NULL_HANDLE;   // undefined after a refusal
        refuse("vkAllocateMemory", result);
        return;
    }
    result = vkBindBufferMemory(ctx->device, buffer, memory, 0);
    if (result != VK_SUCCESS) { refuse("vkBindBufferMemory", result); return; }
    result = vkMapMemory(ctx->device, memory, 0, reqs.size, 0, &mapped);
    if (result != VK_SUCCESS) { refuse("vkMapMemory", result); return; }
    atlas.buffer = buffer;
    atlas.memory = memory;
    atlas.mapped = mapped;

    /* Publish materialized flag last with release semantics — ensures the
     * buffer/memory/mapped writes are visible to other threads that perform
     * the matching atomic-acquire load in the EnsureMaterialized fast-path. */
    atlas.materialized.store(true, std::memory_order_release);

    const double materializeMs =
        std::chrono::duration<double, std::milli>(
            std::chrono::steady_clock::now() - materializeStart).count();

    const char* pathName = (path == HOST_ATLAS_PATH_UMA_UNIFIED) ? "UMA"
                         : (path == HOST_ATLAS_PATH_DISCRETE_SEPARATE) ? "DISCRETE"
                         : "UNINIT";
    /* `mode` is the CONFIGURED payment point, not proof of the actual trigger:
     * under init/login a cold-load host-spill suballoc can still get here
     * first. Correlate with the stdout position (before/after the first frame)
     * to identify the caller. */
    const char* modeName = (hostAtlasPrewarmMode() == HOST_ATLAS_PREWARM_OFF)   ? "off-lazy"
                         : (hostAtlasPrewarmMode() == HOST_ATLAS_PREWARM_LOGIN) ? "login"
                                                                                : "init";
    std::fprintf(stdout,
        "[host_atlas] Lazy-materialize fired for %s: %u MB %s, alignment %u bytes, "
        "memTypeIdx %u, mapped=%p | mode=%s materializeMs=%.2f\n",
        atlas.deferredName, size / (1024u * 1024u), pathName,
        atlas.alignment, memoryTypeIndex, atlas.mapped,
        modeName, materializeMs);
    std::fflush(stdout);
}

void hostAtlasEnsureBothOrNone(HostAtlasBuffer& vertex, HostAtlasBuffer& index) {
    hostAtlasEnsureMaterialized(vertex);
    hostAtlasEnsureMaterialized(index);
    HostAtlasBuffer* alone = nullptr;
    if (index.refused.load(std::memory_order_acquire) && vertex.materialized.load(std::memory_order_acquire)) alone = &vertex;
    if (vertex.refused.load(std::memory_order_acquire) && index.materialized.load(std::memory_order_acquire)) alone = &index;
    if (!alone) return;
    std::fprintf(stdout, "[host_atlas] The other atlas was refused: %s is given back.\n", alone->deferredName);
    std::fflush(stdout);
    hostAtlasCleanup(alone->deferredCtx, *alone);
    alone->refused.store(true, std::memory_order_release);
}

void hostAtlasCleanup(VulkanContext* ctx, HostAtlasBuffer& atlas) {
    /* Session-43 TAM α-deep Item 1: skip Vulkan teardown if the atlas was
     * never materialized (no resources to free). Reset all metadata so the
     * struct is usable for a future re-init. */
    if (!atlas.materialized.load(std::memory_order_acquire)) {
        atlas.deferredCtx = nullptr;
        atlas.capacity    = 0;
        atlas.nextOffset  = 0;
        atlas.allocCount  = 0;
        atlas.freeList.clear();
        return;
    }

    if (atlas.mapped) {
        vkUnmapMemory(ctx->device, atlas.memory);
        atlas.mapped = nullptr;
    }
    if (atlas.buffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(ctx->device, atlas.buffer, nullptr);
        atlas.buffer = VK_NULL_HANDLE;
    }
    if (atlas.memory != VK_NULL_HANDLE) {
        vkFreeMemory(ctx->device, atlas.memory, nullptr);
        atlas.memory = VK_NULL_HANDLE;
    }
    atlas.freeList.clear();
    atlas.capacity = 0;
    atlas.nextOffset = 0;
    atlas.allocCount = 0;
    atlas.materialized.store(false, std::memory_order_release);
    atlas.deferredCtx = nullptr;
}

uint32_t hostAtlasSuballocate(HostAtlasBuffer& atlas, uint32_t size) {
    /* Session-43 TAM α-deep Item 1: lazy materialize on first call (one-time
     * VkBuffer + VkDeviceMemory + vkMapMemory cost, deferred from engine init
     * to first-demote-fire). Fast-path is a single atomic load on subsequent
     * calls. No locks held across the call. */
    hostAtlasEnsureMaterialized(atlas);
    if (atlas.refused.load(std::memory_order_acquire)) return UINT32_MAX;

    std::lock_guard<std::mutex> lock(atlas.mutex);

    /* First-fit scan of free-list. Mirrors resource_manager.cpp:738-757. */
    for (auto it = atlas.freeList.begin(); it != atlas.freeList.end(); ) {
        const uint32_t regionOffset = it->first;
        const uint32_t regionSize   = it->second;
        const uint32_t alignedStart = ((regionOffset + atlas.alignment - 1u) / atlas.alignment) * atlas.alignment;
        /* Poison guard: every free-list region must lie inside the mapped range
         * and the alignment round-up must not wrap. A violating region means a
         * bad hostAtlasFree corrupted the list (wrong size / double free /
         * foreign offset); satisfying an allocation from it would hand out an
         * offset past the mapping and the caller's memcpy would scribble
         * adjacent process memory. Drop the region, log loudly, keep scanning. */
        if (alignedStart < regionOffset ||
            static_cast<uint64_t>(regionOffset) + regionSize > atlas.capacity) {
            std::fprintf(stderr,
                "[HOSTATLAS-POISON] %s free-list region off=%u size=%u cap=%u — DROPPED\n",
                atlas.deferredName, regionOffset, regionSize, atlas.capacity);
            std::fflush(stderr);
            it = atlas.freeList.erase(it);
            continue;
        }
        const uint32_t prePadding   = alignedStart - regionOffset;
        if (static_cast<uint64_t>(prePadding) + size <= regionSize) {
            const uint32_t allocOffset = alignedStart;
            const uint32_t allocEnd    = allocOffset + size;
            const uint32_t regionEnd   = regionOffset + regionSize;
            atlas.freeList.erase(it);
            if (prePadding > 0u) {
                atlas.freeList[regionOffset] = prePadding;
            }
            if (allocEnd < regionEnd) {
                atlas.freeList[allocEnd] = regionEnd - allocEnd;
            }
            atlas.allocCount++;
            atlas.freelistReuses.fetch_add(1, std::memory_order_relaxed);
            return allocOffset;
        }
        ++it;
    }

    /* Bump-pointer fall-through. Mirrors resource_manager.cpp:759-771. */
    const uint32_t aligned = ((atlas.nextOffset + atlas.alignment - 1u) / atlas.alignment) * atlas.alignment;
    if (aligned + size > atlas.capacity) {
        atlas.fullCount.fetch_add(1, std::memory_order_relaxed);
        std::fprintf(stderr,
            "[host_atlas] FULL: %u/%u MB, %u allocs, %zu free regions, rejected %u bytes\n",
            atlas.nextOffset / (1024u * 1024u), atlas.capacity / (1024u * 1024u),
            atlas.allocCount, atlas.freeList.size(), size);
        return UINT32_MAX;
    }
    atlas.nextOffset = aligned + size;
    atlas.allocCount++;
    const uint64_t bumpCount = atlas.bumpAllocs.fetch_add(1, std::memory_order_relaxed) + 1u;
    /* Session-43 Phase 1b a2 PRIMARY: periodic emit per-atlas reuse-vs-bump
     * stats. Cohort grep [TAM-A2-HOSTATLAS]. Cadence: every 1000 successful
     * suballocs per atlas. Detects free-list-fragmentation regimes where
     * reuses dominate (drain-rate vs alloc-rate imbalance signature). */
    if ((bumpCount % 1000u) == 0u) {
        std::fprintf(stdout,
            "[TAM-A2-HOSTATLAS] %s reuses=%llu bumps=%llu fullCount=%llu used=%uMB cap=%uMB\n",
            atlas.deferredName,
            static_cast<unsigned long long>(atlas.freelistReuses.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(bumpCount),
            static_cast<unsigned long long>(atlas.fullCount.load(std::memory_order_relaxed)),
            atlas.nextOffset / (1024u * 1024u),
            atlas.capacity   / (1024u * 1024u));
        std::fflush(stdout);
    }
    return aligned;
}

void hostAtlasGetReuseStats(HostAtlasBuffer& atlas,
                            uint64_t* out_freelist_reuses,
                            uint64_t* out_bump_allocs,
                            uint64_t* out_full_count) {
    if (out_freelist_reuses) *out_freelist_reuses = atlas.freelistReuses.load(std::memory_order_relaxed);
    if (out_bump_allocs)     *out_bump_allocs     = atlas.bumpAllocs.load(std::memory_order_relaxed);
    if (out_full_count)      *out_full_count      = atlas.fullCount.load(std::memory_order_relaxed);
}

void hostAtlasFree(HostAtlasBuffer& atlas, uint32_t offset, uint32_t size) {
    std::lock_guard<std::mutex> lock(atlas.mutex);
    if (atlas.allocCount > 0u) atlas.allocCount--;
    if (size == 0u) return;

    /* Bad-free guard: a free must lie inside the mapped range. offset==UINT32_MAX
     * is the FULL sentinel leaking back in; out-of-range offset/size means the
     * caller handed us a foreign region (e.g. a device-atlas offset via a
     * mis-dispatched destroyBuffer, or a torn InternalBuffer field swap). Either
     * would poison the free list and a later suballocate would hand out an
     * offset past the mapping. Reject + log the caller's values — this line
     * NAMES the culprit during a repro soak. */
    if (offset == UINT32_MAX ||
        static_cast<uint64_t>(offset) + size > atlas.capacity) {
        std::fprintf(stderr,
            "[HOSTATLAS-BADFREE] %s off=%u size=%u cap=%u allocCount=%u — REJECTED\n",
            atlas.deferredName, offset, size, atlas.capacity, atlas.allocCount);
        std::fflush(stderr);
        return;
    }

    /* Insert + neighbor-coalesce. Mirrors resource_manager.cpp:781-800. */
    auto it = atlas.freeList.upper_bound(offset);

    if (it != atlas.freeList.begin()) {
        auto prev = std::prev(it);
        if (prev->first + prev->second == offset) {
            offset = prev->first;
            size += prev->second;
            atlas.freeList.erase(prev);
            it = atlas.freeList.upper_bound(offset);
        }
    }

    if (it != atlas.freeList.end() && offset + size == it->first) {
        size += it->second;
        atlas.freeList.erase(it);
    }

    atlas.freeList[offset] = size;
}

HostAtlasUsageStats hostAtlasGetUsage(HostAtlasBuffer& atlas) {
    HostAtlasUsageStats stats = {};
    stats.capacity = atlas.capacity;

    /* Session-43 TAM α-deep Item 1: unmaterialized atlas reports zero usage
     * with full capacity advertised as the largest free contiguous region —
     * matches the semantic that the atlas LOGICALLY exists at full capacity
     * but no Vulkan resources are committed. Telemetry consumers see the
     * pre-materialize state cleanly. */
    if (!atlas.materialized.load(std::memory_order_acquire)) {
        stats.usedBytes              = 0u;
        stats.largestFreeContiguous  = atlas.capacity;
        return stats;
    }

    std::lock_guard<std::mutex> lock(atlas.mutex);
    uint32_t freeBytes = 0u;
    uint32_t maxRegion = (atlas.capacity > atlas.nextOffset)
        ? (atlas.capacity - atlas.nextOffset) : 0u;
    for (auto& [offset, size] : atlas.freeList) {
        (void)offset;
        freeBytes += size;
        if (size > maxRegion) maxRegion = size;
    }
    stats.usedBytes = atlas.nextOffset >= freeBytes
        ? (atlas.nextOffset - freeBytes) : 0u;
    stats.largestFreeContiguous = maxRegion;
    return stats;
}
