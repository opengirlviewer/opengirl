#pragma once

// ======================================================================
// VB Manager -- Phase 12A-4
//
// Engine-owned vertex buffer management. Replaces shim_vertex_buffer.h/cpp.
// Owns VB cache, vertex conversion, draw command recording, LRU eviction,
// deferred buffer destruction.
//
// All operations are main-thread only -- no mutex needed.
// ======================================================================

#include "renderer_types.h"

#include <atomic>
#include <cstdint>
#include <mutex>
#include <shared_mutex>
#include <unordered_map>
#include <vector>

// --- Viewer attribute type bitmask (matches LLVertexBuffer type enum) ---

namespace VBAttrType {
    constexpr uint32_t VERTEX    = (1 << 0);   // TYPE_VERTEX
    constexpr uint32_t NORMAL    = (1 << 1);   // TYPE_NORMAL
    constexpr uint32_t TEXCOORD0 = (1 << 2);   // TYPE_TEXCOORD0
    constexpr uint32_t TEXCOORD1 = (1 << 3);   // TYPE_TEXCOORD1
    constexpr uint32_t TEXCOORD2 = (1 << 4);   // TYPE_TEXCOORD2
    constexpr uint32_t TEXCOORD3 = (1 << 5);   // TYPE_TEXCOORD3
    constexpr uint32_t COLOR     = (1 << 6);   // TYPE_COLOR
    constexpr uint32_t EMISSIVE  = (1 << 7);   // TYPE_EMISSIVE
    constexpr uint32_t TANGENT   = (1 << 8);   // TYPE_TANGENT
    constexpr uint32_t WEIGHT    = (1 << 9);   // TYPE_WEIGHT
    constexpr uint32_t WEIGHT4   = (1 << 10);  // TYPE_WEIGHT4
    constexpr uint32_t CLOTHWT   = (1 << 11);  // TYPE_CLOTHWEIGHT
    constexpr uint32_t JOINT     = (1 << 12);  // TYPE_JOINT
    constexpr uint32_t TEX_INDEX = (1 << 13);  // TYPE_TEXTURE_INDEX
};

// Maximum viewer attribute types
constexpr uint32_t VB_TYPE_MAX = 14;

// --- VB cache entry ---

struct VBCacheEntry {
    BufferHandle vertexBuffer    = INVALID_BUFFER;
    BufferHandle indexBuffer     = INVALID_BUFFER;
    uint32_t     vertexCount     = 0;
    uint32_t     indexCount      = 0;
    uint64_t     generation      = 0;  // dirty tracking (legacy, secondary)
    uint64_t     lastUsedFrame   = 0;  // LRU eviction tracking
    uint64_t     dataFingerprint = 0;  // content-based change detection
    bool         index32         = false; // true if uint32 indices
    float        localCenter[3]  = {};    // vertex centroid in object/region-local space
    float        localRadius     = 0.0f;  // bounding radius from centroid
};

// --- VB set result (returned from Renderer_SetBuffer) ---

struct VBSetResult {
    BufferHandle vertexBuffer;
    BufferHandle indexBuffer;
    uint32_t vertexCount;
    uint32_t indexCount;
    bool index32;
    float localCenter[3];
    float localRadius;
};

// --- Diagnostic callbacks (optional, for SL_DIAG builds) ---

struct VBDiagCallbacks {
    void (*onStoreVertexData)(BufferHandle vbHandle,
                              const uint8_t* mappedData,
                              const uint32_t offsets[],
                              uint32_t typeMask, uint32_t numVerts,
                              const void* convertedVerts, bool isSkinned,
                              const uint16_t* indices, uint32_t numIndices) = nullptr;
    void (*onDropVertexData)(BufferHandle vbHandle) = nullptr;
};

// --- VBManager class ---

class VBManager {
public:
    VBManager() = default;
    ~VBManager() = default;

    // Set frame number (called by shim each frame)
    // P0.2: release store / acquire load so a future geometry-extraction worker's
    // setBuffer read of m_frameNumber synchronizes-with the render thread's set.
    void setFrameNumber(uint64_t frame) { m_frameNumber.store(frame, std::memory_order_release); }
    uint64_t getFrameNumber() const { return m_frameNumber.load(std::memory_order_acquire); }

    // --- Vertex conversion ---

    static void convertVertices(const uint8_t* mappedData,
                                const uint32_t offsets[VB_TYPE_MAX],
                                uint32_t typeMask,
                                uint32_t numVerts,
                                PBRVertex* outVertices);

    static void convertSkinnedVertices(const uint8_t* mappedData,
                                       const uint32_t offsets[VB_TYPE_MAX],
                                       uint32_t typeMask,
                                       uint32_t numVerts,
                                       SkinnedPBRVertex* outVertices);

    // --- Buffer management ---

    // Creates or updates a cached VB entry. Returns false if context not ready.
    bool setBuffer(uintptr_t vbPtr,
                   uint32_t typeMask,
                   const uint8_t* mappedData,
                   const uint32_t offsets[VB_TYPE_MAX],
                   uint32_t numVerts,
                   const void* mappedIndices,
                   uint32_t numIndices,
                   uint32_t indicesStride,
                   uint64_t generation,
                   bool isSkinned,
                   VBSetResult* outResult);

    // Destroys a cached VB entry and defers destruction of its Vulkan buffers.
    void destroyBuffer(uintptr_t vbPtr);

    // --- Cache queries ---

    uint32_t getCacheCount() const { return static_cast<uint32_t>(m_vbCache.size()); }

    // Lookup a VB cache entry by pointer (returns nullptr if not found)
    const VBCacheEntry* lookupEntry(uintptr_t vbPtr) const;

    // --- Deferred buffer destruction ---

    void deferBufferDestroy(BufferHandle handle);

    // Process deferred buffer destroys with per-frame budget.
    // maxPerFrame=0 means unlimited (legacy behavior).
    // Returns number of buffers actually destroyed this call.
    uint32_t processDeferredDestroys(uint32_t maxPerFrame = 0);

    // Deferred destroy queue size (for profiling) — sum across all ring buffer slots
    uint32_t getDeferredDestroyQueueSize() const {
        uint32_t total = 0;
        for (uint32_t i = 0; i < NUM_DESTROY_SLOTS; i++)
            total += static_cast<uint32_t>(m_destroySlots[i].size());
        return total;
    }

    // --- LRU eviction ---

    // Two-tier eviction: Tier 1 (>4096, age>300), Tier 2 (>32768, not-used-last-frame)
    // Returns number of entries evicted.
    uint32_t processEviction();

    // --- Diagnostic callbacks ---

    void setDiagCallbacks(const VBDiagCallbacks& cb) { m_diagCallbacks = cb; }

    // --- Thread safety (P12e) ---
    // Lock for concurrent setBuffer access from multiple geometry extraction threads.
    // Uses shared_mutex: read-shared for cache hit (hot path), exclusive for insert/update.
    std::shared_mutex& getCacheMutex() { return m_cacheMutex; }

private:
    // Content fingerprint for VB cache invalidation
    static uint64_t computeFingerprint(const uint8_t* mappedData,
                                        uint32_t typeMask,
                                        uint32_t numVerts,
                                        uint32_t numIndices,
                                        uint32_t indicesStride);

    // INDEPENDENT RING (classified 2026-07-29). The "> MAX_FRAMES_IN_FLIGHT = 2" relation
    // used to live ONLY in this comment, with the literal 3 hardcoded beside it — so a
    // 2->3 frame-clock bump would have made delay == clock and silently removed the margin.
    // Derived now, and the assertion below is the promotion of that comment to a check.
    static constexpr uint64_t DEFERRED_DESTROY_DELAY = kDeferredDestroyRing;
    static_assert(DEFERRED_DESTROY_DELAY > (uint64_t)kEngineFramesInFlight,
                  "deferred-destroy delay must exceed the engine frame clock");

    // --- State ---
    std::unordered_map<uintptr_t, VBCacheEntry> m_vbCache;
    // Ring buffer of per-frame destroy lists. Slot = frame % NUM_DESTROY_SLOTS.
    // deferBufferDestroy() pushes to the future slot; processDeferredDestroys()
    // drains only the current slot. O(1) per non-ready entry (they're never visited).
    static constexpr uint32_t NUM_DESTROY_SLOTS = static_cast<uint32_t>(DEFERRED_DESTROY_DELAY) + 1; // 4
    std::vector<BufferHandle> m_destroySlots[NUM_DESTROY_SLOTS];
    // P0.2: atomic so a concurrent geometry-extraction worker's setBuffer read
    // (lastUsedFrame stamp) and the render thread's setFrameNumber stay synchronized
    // without imposing lock cost on the serial path. Monotonic; relaxed reads at the
    // stamp sites, release/acquire in the setter/getter.
    std::atomic<uint64_t> m_frameNumber{0};

    // P12e: Thread-safety mutex for concurrent geometry extraction
    std::shared_mutex m_cacheMutex;

    // --- LRU eviction constants ---
    static constexpr uint32_t EVICT_THRESHOLD    = 4096;
    static constexpr uint64_t MAX_AGE_FRAMES     = 300;    // ~10 seconds at 30 FPS
    static constexpr uint32_t EVICT_BATCH_SIZE   = 512;
    static constexpr uint32_t HARD_CAP           = 32768;

    // --- Diagnostic callbacks ---
    VBDiagCallbacks m_diagCallbacks;
};
