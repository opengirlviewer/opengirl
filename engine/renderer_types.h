#pragma once

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include <vector>
#include <atomic>
#include <mutex>

// ======================================================================
// Renderer Types ??? Milestone 6
//
// Public types for the renderer API. Zero Vulkan dependencies.
// ======================================================================

// ---- Constants ----

constexpr float RT_PI = 3.14159265358979323846f;

// ????????? FRAMES IN FLIGHT ??? THE SINGLE SOURCE OF TRUTH (2026-07-29) ??????????????????????????????????????????????????????????????????
// WHY THIS EXISTS. This value was previously declared SEVEN times under THREE different
// names across six files, with nothing enforcing agreement and 206 references depending on
// it: vk_engine.h (MAX_FRAMES_IN_FLIGHT=2), resource_manager.h / gpu_culling.h /
// hi_z_system.h / indirect_draw.h (FRAMES_IN_FLIGHT=2), mesh_cache.cpp
// (MESH_CACHE_FRAMES_IN_FLIGHT=3), vb_manager.h (DEFERRED_DESTROY_DELAY=3, with the
// relationship encoded only in a COMMENT). Changing the frame depth therefore meant editing
// five files by hand; miss one and subsystems index per-frame GPU resources with different
// moduli ??? a silent wrong-buffer read, NOT a compile error. Entry gate for any FIF 2->3
// experiment, per the 2026-07-29 agreement: unify first, experiment after.
//
// TWO DISTINCT CLASSES, deliberately kept separate rather than collapsed into one number:
//
//   kEngineFramesInFlight ??? THE FRAME CLOCK. How many frames may be recorded/submitted
//     before the oldest must complete. Sizes every per-frame GPU resource selected by
//     VulkanEngine::_currentFrame (command buffers, per-frame descriptor sets, culling and
//     indirect-draw buffers, Hi-Z readback staging). Every one of these MUST agree ??? they
//     are indexing the same clock.
//
//   kDeferredDestroyRing ??? A RETIREMENT RING, and it is NOT the same quantity. Subsystems
//     that defer GPU-object destruction hold a resource for STRICTLY MORE frames than the
//     deepest frame that could still reference it. It is therefore frame-clock + 1, and
//     mesh_cache/vb_manager were RIGHT to use 3 while the clock is 2.
//
// ??? THE LIVE HAZARD THIS FIXES: both rings hardcoded the literal 3. On a 2->3 frame-clock
// bump they would have stayed 3 ??? i.e. EQUAL to the clock, margin silently gone, a
// use-after-free window opened by a change that looked unrelated. Deriving the ring and
// asserting the inequality at each consumer makes that a compile error instead.
//
// NOTE this same clock governs material retirement: ResourceManager::queueMaterialDestroy
// stamps notBeforeFrameIdx = current + FRAMES_IN_FLIGHT, and destroyMaterial frees
// descriptorSet[FRAMES_IN_FLIGHT]. The retirement grace window moves with this value.
// ??? EXPERIMENT 2026-07-30 (branch fif3-2026-07-30): flipped 2 -> 3 for the FIF A/B.
// This is the ONLY intended lever on this branch. kDeferredDestroyRing derives to 4.
// KNOWN COST: +1 frame of present latency. Does NOT merge on its own ??? A/B gates it.
// ??? CROSS-LANGUAGE MIRROR: the Haskell side has its own copy of this value in
// src/Renderer/FFI.hs (engineFramesInFlight). There is no compile-time link between
// them ??? if you change this, change that. See that binding's comment.
constexpr int      kEngineFramesInFlight = 2;
constexpr uint64_t kDeferredDestroyRing  = (uint64_t)kEngineFramesInFlight + 1u;

// ---- Handle system ----
//
// Handle encoding: [16-bit generation | 16-bit type tag | 32-bit index]
// Type tag prevents cross-type misuse. Generation catches use-after-free.

using BufferHandle   = uint64_t;
using TextureHandle  = uint64_t;
using MaterialHandle = uint64_t;

constexpr BufferHandle   INVALID_BUFFER   = 0;
constexpr TextureHandle  INVALID_TEXTURE  = 0;
constexpr MaterialHandle INVALID_MATERIAL = 0;

enum class HandleType : uint16_t {
    Buffer   = 1,
    Texture  = 2,
    Material = 3,
};

// ---- Texture-death notification sink (#65 white-flash fix, 2026-08-02) ----
//
// ResourceManager::destroyTexture publishes EVERY freed texture handle here. That free is
// the exact instant the handle becomes generation-invalid, i.e. the instant every material
// whose params still name it starts resolving to the 1x1 _defaultWhiteView and rendering
// OPAQUE WHITE (resolveTextureView -> _texturePool.get() == nullptr -> fallback).
// draw_builder's material cache drains this list once per frame and flags exactly the
// cached entries that just went stale. See MatCacheEnt in draw_builder.cpp.
//
// WHY PUSH AND NOT PROBE. The obvious design is "on each material-cache hit, ask whether the
// bound texture is still alive". It is unusable here: the only liveness probe on the API is
// Renderer_ResolveTextureView, and every Renderer_* entry point runs callerMutationBarrier()
// FIRST — which, at the default engine-thread depth 2, forces an engineThreadHandoff() and
// collapses the one-frame caller/engine overlap. Calling that on a path taken ~5-10k times
// per frame would trade a rendering bug for a frame-pacing catastrophe. Pushing the dying
// handle costs one mutex push per destroy (a few hundred per frame at worst) and leaves the
// hot path with a single byte compare.
//
// WHY THESE LIVE IN THIS HEADER. Zero-Vulkan-dependency types header already included by
// both the producer (resource_manager.cpp) and the consumer (draw_builder.cpp), and
// everything under engine/ links into one sl-engine-dll — so C++17 inline globals give a
// direct memory link with no new TU, no export, and no barrier.
inline std::atomic<uint64_t> g_textureDeathEpoch{0};   // bumped per destroy; the cheap "anything changed?" flag
inline std::mutex                 g_textureDeathMx;
inline std::vector<TextureHandle> g_textureDeathList;
inline std::atomic<bool>          g_textureDeathOverflow{false};

// Cap: a mass destroy (Renderer_TextureClearAll at a teleport) can enqueue thousands. If the
// consumer has not drained by then we drop the detail and raise the overflow flag, which
// makes the consumer invalidate its whole cache instead of specific entries — strictly safe,
// never a missed invalidation.
constexpr size_t kTextureDeathListCap = 65536;

inline void noteTextureDestroyed(TextureHandle h) {
    if (h == INVALID_TEXTURE) return;
    {
        std::lock_guard<std::mutex> lk(g_textureDeathMx);
        if (g_textureDeathList.size() >= kTextureDeathListCap) {
            g_textureDeathList.clear();
            g_textureDeathOverflow.store(true, std::memory_order_relaxed);
        } else {
            g_textureDeathList.push_back(h);
        }
    }
    // Bumped AFTER the push: a consumer that observes a moved epoch is guaranteed to find
    // the handle once it takes the mutex. (The reverse order could let it drain, then see
    // the new epoch, and record itself as up to date having missed this handle.)
    g_textureDeathEpoch.fetch_add(1, std::memory_order_release);
}

inline void drainTextureDeaths(std::vector<TextureHandle>& out, bool& outOverflow) {
    std::lock_guard<std::mutex> lk(g_textureDeathMx);
    out.clear();
    out.swap(g_textureDeathList);
    outOverflow = g_textureDeathOverflow.exchange(false, std::memory_order_relaxed);
}

// ---- [UAF-WIT] image-pool use-after-free witness (2026-09-24) ----
// Both DEVICE-LOST legs on main read a 64 MB image-pool block whose VkDeviceMemory the
// governor's stage-2 compaction had freed ~2 frames earlier. The deferred-destroy ring
// counts CALLER frames; nothing checks that the GPU actually retired the work that used
// a texture before its memory goes. This clock lets the destroy path ask exactly that:
//   g_gpuRecordStamp    stamp of the engine frame being RECORDED (advanced at each submit)
//   g_gpuCompletedStamp highest stamp whose fence the host has seen signalled
// A texture whose last recorded use (InternalTexture::uafLastUse) is newer than the
// completed stamp is still referenced by GPU work in flight. Destroying it then -- or
// freeing its block -- is the use-after-free window. The witness COUNTS these per leg;
// it changes no behaviour. Opt-out OPENGIRL_UAF_WITNESS=0.
inline std::atomic<uint64_t> g_gpuRecordStamp{1};
inline std::atomic<uint64_t> g_gpuCompletedStamp{0};
inline std::atomic<uint64_t> g_uafCallerFrame{0};   // TextureManager frame of the last queue pass
// Set by the engine: refresh g_gpuCompletedStamp from the frame fences without waiting.
// Called only on the destroy path, where the engine body is idle (callerMutationBarrier).
inline void (*g_uafPollCompleted)() = nullptr;
inline bool uafWitnessEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_UAF_WITNESS");
        return !(e && e[0] == '0');
    }();
    return on;
}
// [UAF-FIX] retire-gated destroy (coordinator ruling 16:3x, option B): a texture queued for
// destroy is UNPUBLISHED at the request (every resolve / bind-validation treats it as dead
// from the next recording), and its memory is freed only once g_gpuCompletedStamp covers
// its last recorded use -- gated on the GPU stamp, not on a count of caller frames.
// Opt-out OPENGIRL_TEX_RETIRE_GATE=0 restores the old caller-frame ring exactly.
inline bool retireGateEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_TEX_RETIRE_GATE");
        return !(e && e[0] == '0');
    }();
    return on;
}
// The last-use stamps feed both the witness and the gate.
inline bool uafStampsEnabled() { return uafWitnessEnabled() || retireGateEnabled(); }
// [UAF-FIX r2] WHEN the unpublish happens (2026-09-26, after the 4K main gate showed visible fallbacks):
// ON (default) = at the old caller-frame floor, exactly where master destroyed the texture, so an in-view
// texture stays visible as long as it does on master; then the memory is freed once the GPU has retired it.
// Opt-out OPENGIRL_TEX_RETIRE_AT_FLOOR=0 = unpublish at the destroy request (the first version).
inline bool retireAtFloorEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_TEX_RETIRE_AT_FLOOR");
        return !(e && e[0] == '0');
    }();
    return on;
}

// [EVICT-HOLD] (lane B 2026-09-29, owner rule 06-27 "nothing shows unless it has a texture"; memo
// P/_LANEB_OWNER_BUGS_RESULT_2026-09-29.md 12). An EVICTED texture must make its faces ABSENT, not white:
// evictResident notes the death at once (not frames later at the destroy) and re-feeds the retained owners,
// the material-cache repair serves the fallback (= the per-face skip) while the texture is not resident, and
// the UUID->handle memo validates against the manager's map. Opt-out OPENGIRL_EVICT_HOLD=0 (the white face).
inline bool evictHoldEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_EVICT_HOLD");
        return !(e && e[0] == '0');
    }();
    return on;
}

inline uint64_t encodeHandle(uint16_t generation, HandleType type, uint32_t index) {
    return (static_cast<uint64_t>(generation) << 48) |
           (static_cast<uint64_t>(static_cast<uint16_t>(type)) << 32) |
           static_cast<uint64_t>(index);
}

inline void decodeHandle(uint64_t handle, uint16_t& generation, HandleType& type, uint32_t& index) {
    generation = static_cast<uint16_t>(handle >> 48);
    type       = static_cast<HandleType>(static_cast<uint16_t>(handle >> 32));
    index      = static_cast<uint32_t>(handle & 0xFFFFFFFF);
}

// ---- Texture UUID (16-byte wrapper for engine-side texture tracking) ----

struct TexUUID {
    uint8_t data[16];

    TexUUID() { memset(data, 0, 16); }

    bool operator==(const TexUUID& o) const { return memcmp(data, o.data, 16) == 0; }
    bool operator!=(const TexUUID& o) const { return !(*this == o); }

    bool isNull() const {
        for (int i = 0; i < 16; i++) {
            if (data[i] != 0) return false;
        }
        return true;
    }

    uint64_t hash() const {
        uint64_t h;
        memcpy(&h, data, 8);
        uint64_t h2;
        memcpy(&h2, data + 8, 8);
        h ^= h2 * 0x9E3779B97F4A7C15ULL;
        return h;
    }
};

struct TexUUIDHasher {
    size_t operator()(const TexUUID& u) const {
        return static_cast<size_t>(u.hash());
    }
};

// ---- Texture diagnostic callbacks (optional, for SL_DIAG builds) ----

// [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1, 2026-10-23, prereg 12E99DCD): one driver reading, two yardsticks.
// sum* = every DEVICE_LOCAL heap (the governor's input before this; every other reader keeps it); heap* = the ONE
// heap asked for (the mesh atlas's). Both come from the same cached VK_EXT_memory_budget reading
// (VulkanEngine::queryVRAMHeap); equal serials = the same reading.
struct VramHeapReading {
    uint32_t sumUsedMB   = 0, sumBudgetMB  = 0;
    uint32_t heapUsedMB  = 0, heapBudgetMB = 0;
    uint32_t heapCount   = 0, deviceLocalHeaps = 0;
    uint64_t serial      = 0;
};

// [GOV-DRIFT] (lane-CLOUD FIX12 Amendment 2 item 3a, header 4F05D4EA): who refreshed the engine's cached driver
// reading. Once the texture manager has queried it (its 30-frame processQueue query), it OWNS the refresh: other
// readers (the overlay, the frame-stats getter) get the cached values, except the 120-frame fallback. Before that
// first query (pre-session menu frames) every caller refreshes as master does. Opt-out OPENGIRL_GOV_FRESH_BASE=0.
// Written and read on hs-render only (sec 7 of the amendment): plain members, no lock.
struct VramRefreshStats {
    uint64_t serial             = 0;   // live VK_EXT_memory_budget readings taken (the cache's serial)
    uint64_t tmRefreshCum       = 0;   // refreshes made by the texture manager's own call
    uint64_t otherRefreshCum    = 0;   // refreshes by any other caller after the texture manager's first query
    uint64_t fallbackRefreshCum = 0;   // refreshes by another caller because the cache was > 120 frames old
    uint64_t preOwnRefreshCum   = 0;   // refreshes before the texture manager's first query (master behaviour)
    uint64_t lastRefreshUs      = 0;   // QPC duration of the last refresh (driver call + heap loop)
    bool     liveBudget         = false;   // VK_EXT_memory_budget: the serial is meaningful
    bool     tmOwns             = false;   // the texture manager owns the refresh now
};

struct TextureDiagCallbacks {
    void (*onTexEvent)(const uint8_t uuid[16], uint8_t event,
                       uint32_t w, uint32_t h, uint32_t comp,
                       int32_t discard, TextureHandle handle) = nullptr;
    void (*onThumbnailData)(const uint8_t uuid[16], const uint8_t* data,
                            uint32_t w, uint32_t h, uint32_t comp) = nullptr;
    bool (*isWatched)(const uint8_t uuid[16]) = nullptr;
    void (*onFullResData)(const uint8_t uuid[16], const uint8_t* data,
                          uint32_t w, uint32_t h, uint32_t comp) = nullptr;
    void (*onDropFullRes)(const uint8_t uuid[16]) = nullptr;
    bool (*getVramBudget)(float& usedMB, float& budgetMB) = nullptr;
    // [GOV-YARDSTICK] one heap's own reading. False = no live per-heap data (no VK_EXT_memory_budget, index out of
    // range, or no usage yet): the governor then stays on getVramBudget.
    bool (*getVramHeapReading)(uint32_t heapIndex, VramHeapReading& out) = nullptr;
};

// ---- Enums ----

enum class RenderLayer : uint32_t {
    Opaque      = 0,
    Transparent = 1,
};

// P5a: Alpha mode for PBR materials (cite: INT-MAT-001)
enum class AlphaMode : uint32_t {
    Opaque = 0,
    Blend  = 1,
    Mask   = 2,
};

enum class BufferType : uint32_t {
    Vertex = 0,
    Index  = 1,
};

// ---- Vertex format ----

struct PBRVertex {
    float pos[3];
    float normal[3];
    float texCoord[2];
    float tangent[4];  // xyz = tangent direction, w = bitangent handedness (+1 or -1)
    uint8_t color[4] = {255, 255, 255, 255};  // S28: RGBA vertex color (R8G8B8A8_UNORM)
};

// P5b: Skinned vertex format (cite: INT-AVA-001)
struct SkinnedPBRVertex {
    float pos[3];             // 12 bytes, location 0
    float normal[3];          // 12 bytes, location 1
    float texCoord[2];        //  8 bytes, location 2
    float tangent[4];         // 16 bytes, location 3
    uint8_t color[4] = {255, 255, 255, 255};  //  4 bytes, location 4 (S28: vertex color)
    uint32_t jointIndices[4]; // 16 bytes, location 5 (uvec4)
    float jointWeights[4];    // 16 bytes, location 6 (vec4)
};  // Total: 84 bytes

// ---- P5a: Per-channel UV transform (cite: INT-MAT-001) ----

struct TextureTransform {
    float offset[2]  = {0.0f, 0.0f};
    float scale[2]   = {1.0f, 1.0f};
    float rotation    = 0.0f;
};

// ---- Material parameters ----

struct MaterialParams {
    float baseColor[4] = {1.0f, 1.0f, 1.0f, 1.0f};
    float metallic     = 0.0f;
    float roughness    = 0.5f;
    float emissiveFactor[3] = {0.0f, 0.0f, 0.0f};
    TextureHandle albedoTexture            = INVALID_TEXTURE;
    TextureHandle normalTexture            = INVALID_TEXTURE;
    TextureHandle metallicRoughnessTexture = INVALID_TEXTURE;
    TextureHandle emissiveTexture          = INVALID_TEXTURE;

    // P5a: Alpha mode, cutoff, double-sided, UV transforms (cite: INT-MAT-001)
    AlphaMode alphaMode      = AlphaMode::Opaque;
    float     alphaCutoff    = 0.5f;
    bool      doubleSided    = false;
    bool      fullbright     = false; // P10E: bypass PBR lighting (emissive-only)
    bool      isPBR          = false; // P10E-S17: true for GLTF materials (uses /PI), false for Legacy
    uint8_t   legacyAuthored = 0; // decoded legacy alpha mode +1; ABI padding byte83
    TextureTransform uvTransform[4]; // [0]=baseColor, [1]=normal, [2]=MR, [3]=emissive
    // PBR phase-2 channel scalars. Appended to keep every existing field offset stable.
    float     normalScale       = 1.0f;
    float     occlusionStrength = 1.0f;
    bool      hasOcclusionTexture = false;
    /* Per-slot operation order. false preserves legacy rotate-then-scale;
     * true applies glTF KHR_texture_transform scale-then-rotate exactly. */
    bool      uvTransformIsKHR[4] = {};
    /* G4-C: effective glTF sampler code per shader slot. Appended into the
     * existing ABI tail padding; zero preserves the historical sampler. */
    uint8_t   samplerCodes[4] = {};
    uint8_t   legacySpecularPresent = 0; // former ABI padding181
    uint8_t   legacyNormalPresent = 0;   // former ABI padding182
    uint8_t   legacySpecularContract = 0;// former ABI padding183
    // KHR_materials_clearcoat. Appended so every established C/Haskell
    // offset remains stable. Texture order is factor(R), roughness(G), normal.
    TextureHandle clearcoatTexture          = INVALID_TEXTURE;
    TextureHandle clearcoatRoughnessTexture = INVALID_TEXTURE;
    TextureHandle clearcoatNormalTexture    = INVALID_TEXTURE;
    float     clearcoatFactor          = 0.0f;
    float     clearcoatRoughness        = 0.0f;
    float     clearcoatNormalScale      = 1.0f;
    bool      hasClearcoatTexture          = false;
    bool      hasClearcoatRoughnessTexture = false;
    bool      hasClearcoatNormalTexture    = false;
    bool      clearcoat                    = false;
    TextureTransform clearcoatUvTransform[3];
    bool      clearcoatUvTransformIsKHR[3] = {};
    uint8_t   clearcoatSamplerCodes[3] = {};
    // KHR_materials_transmission / volume, append-only after clearcoat.
    TextureHandle transmissionTexture = INVALID_TEXTURE; // R channel
    TextureHandle thicknessTexture    = INVALID_TEXTURE; // G channel
    float     transmissionFactor = 0.0f;
    float     thicknessFactor = 0.0f;
    float     attenuationDistance = INFINITY;
    float     attenuationColor[3] = {1.0f, 1.0f, 1.0f};
    float     ior = 1.5f;
    bool      hasTransmissionTexture = false;
    bool      hasThicknessTexture = false;
    bool      transmission = false;
    bool      volume = false;
    TextureTransform transmissionUvTransform;
    TextureTransform thicknessUvTransform;
    bool      transmissionUvTransformIsKHR = false;
    bool      thicknessUvTransformIsKHR = false;
    uint8_t   transmissionSamplerCode = 0;
    uint8_t   thicknessSamplerCode = 0;
};

// G2B-B: visible static-world PBR cull selection. Keep this pure so direct and
// MDI recorders, plus the locked replay oracle, share one exact decision.
// Legacy material winding remains untrusted even when the arm is enabled.
inline bool materialUsesPbrBackfaceCull(const MaterialParams& material,
                                        bool armEnabled) noexcept {
    return armEnabled && material.isPBR && !material.doubleSided;
}

// ---- Camera parameters ----

struct CameraParams {
    float viewMatrix[16] = {};
    float projMatrix[16] = {};
    float position[3]    = {};
};

// ---- Environment parameters ----

struct EnvironmentParams {
    float sunDirection[3]   = {0.5f, 1.0f, 0.3f};
    float sunColor[3]       = {3.0f, 2.8f, 2.5f};
    float ambientIntensity  = 0.3f;
};

// ---- Draw command ----

struct DrawCommand {
    BufferHandle   vertexBuffer = INVALID_BUFFER;
    BufferHandle   indexBuffer  = INVALID_BUFFER;
    uint32_t       firstVertex  = 0;
    uint32_t       vertexCount  = 0;
    uint32_t       firstIndex   = 0;
    uint32_t       indexCount   = 0;
    MaterialHandle material     = INVALID_MATERIAL;
    float          modelMatrix[16] = {};
    float          worldCenter[3]  = {};   // S43: world-space vertex centroid for distance culling
    float          worldRadius     = 0.0f;  // S44: world-space bounding radius for occlusion culling
    RenderLayer    renderLayer  = RenderLayer::Opaque;
    bool           index32      = false;  // S28: true for uint32 indices
};

// [NRDRIFT-FIELD] which structural DrawCommand component diverged in a retained-vs-
// rebuilt struct-mismatch (SceneGraph::nrdriftCompare == 2). One bit per field the
// drift gate compares (the transform block is deliberately excluded ??? see
// nrdriftStructEqual). NRDF_COUNT / NRDF_HOVERHASH are OBJECT-LEVEL (faceIdx reports
// the NRDF_OBJLEVEL_FACE sentinel); the rest are PER-FACE. Naming the field names the
// mutation class that escaped the delta journal.
enum NrdriftFieldBit : uint32_t {
    NRDF_COUNT        = 1u << 0,   // draws.size() (retained) != count (rebuilt)   [object-level]
    NRDF_HOVERHASH    = 1u << 1,   // hoverHash change-guard signature differs      [object-level]
    NRDF_VERTEXBUFFER = 1u << 2,   // per-face DrawCommand.vertexBuffer
    NRDF_INDEXBUFFER  = 1u << 3,   // per-face DrawCommand.indexBuffer
    NRDF_FIRSTVERTEX  = 1u << 4,   // per-face DrawCommand.firstVertex
    NRDF_VERTEXCOUNT  = 1u << 5,   // per-face DrawCommand.vertexCount
    NRDF_FIRSTINDEX   = 1u << 6,   // per-face DrawCommand.firstIndex
    NRDF_INDEXCOUNT   = 1u << 7,   // per-face DrawCommand.indexCount
    NRDF_MATERIAL     = 1u << 8,   // per-face DrawCommand.material
    NRDF_RENDERLAYER  = 1u << 9,   // per-face DrawCommand.renderLayer
    NRDF_INDEX32      = 1u << 10,  // per-face DrawCommand.index32
};
static const uint32_t NRDF_OBJLEVEL_FACE = 0xFFFFFFFFu;  // faceIdx sentinel for object-level bits

// Optional out-param for nrdriftCompare: `mask` is the OR of every diverging bit across
// all faces; `faceIdx` is the FIRST divergent face (NRDF_OBJLEVEL_FACE if the first
// divergence is an object-level count/hoverHash bit); {retainedVal,rebuiltVal} is the
// value pair of the FIRST diverging field in field order. POD ??? the oracle snapshots it
// by value at capture (pure-by-construction, no live pointers retained).
struct NrdriftFieldInfo {
    uint32_t mask        = 0;
    uint32_t faceIdx     = 0;
    uint64_t retainedVal = 0;
    uint64_t rebuiltVal  = 0;
};

// [GOV-SKIN-STAMP] A1 (lane-HP 11-20, note 0ee8ab21): the rigged frustum cull's minimum world radius, in metres.
// ONE shared constant: draw_builder.cpp's [RIGCULL] floor (ATTACHMENT_MIN_RADIUS) and the engine's skinned drawn
// stamp (VulkanEngine::govStampDrawnInFrustum) both read it, so the two bounds cannot drift apart.
inline constexpr float RIG_CULL_MIN_RADIUS_M = 3.0f;

// P5b: Skinned draw command (cite: INT-AVA-001)
struct SkinnedDrawCommand {
    BufferHandle   vertexBuffer = INVALID_BUFFER;
    BufferHandle   indexBuffer  = INVALID_BUFFER;
    uint32_t       firstVertex  = 0;
    uint32_t       vertexCount  = 0;
    uint32_t       firstIndex   = 0;
    uint32_t       indexCount   = 0;
    MaterialHandle material     = INVALID_MATERIAL;
    float          modelMatrix[16] = {};
    RenderLayer    renderLayer  = RenderLayer::Opaque;
    bool           index32      = false;  // S28: true for uint32 indices
    uint32_t       jointCount   = 0;           // number of joints in this mesh's palette
    const float*   jointMatrices = nullptr;     // jointCount * 16 floats (mat4 each)
    // OPENGIRL_GPU_SKIN_SPLIT: per-mesh invBind palette (the GPU multiplies
    // restW ?? invBind when split ON). nullptr ??? legacy pre-baked path: the engine
    // writes a 0xFFFFFFFF sentinel invBindOffset and the shader reads jointMatrices
    // directly (no invBind multiply). So split + legacy-baked draws coexist under
    // one ON pipeline; byte-for-byte the legacy layout when split is OFF.
    const float*   invBindMatrices = nullptr;   // jointCount * 16 floats (mat4 each), col-major
};
static_assert(sizeof(SkinnedDrawCommand) == 136,
              "SkinnedDrawCommand must be 136B to match Haskell Renderer.Types Storable");

// ---- Frame statistics ----

// [GPU-TS] 2026-09-13. The "not available this frame" value for every GPU timing field
// below. Timestamp queries for a render-graph pass that did not record its brackets are
// UNAVAILABLE, not zero and not partial: VUID-vkGetQueryPoolResults-queryType-09439
// forbids VK_QUERY_RESULT_PARTIAL_BIT on VK_QUERY_TYPE_TIMESTAMP precisely because there
// is no meaningful intermediate value for a timestamp. readTimestampResults() reads with
// VK_QUERY_RESULT_WITH_AVAILABILITY_BIT and writes this sentinel wherever a bracket was
// never written. Every field it can land in is a DURATION, so a negative value is
// unambiguous — bubbleMs is the one exception and carries its own note at the write site.
inline constexpr float GPU_TS_NA = -1.0f;

// P8a-1: GPU per-pass timing (milliseconds)
struct GPUTimingStats {
    float shadowMs     = 0.0f;
    float gbufferMs    = 0.0f;
    float lightingMs   = 0.0f;
    float forwardMs    = 0.0f;
    float bloomMs      = 0.0f;
    float compositeMs  = 0.0f;
    float totalGpuMs   = 0.0f;
    bool  valid        = false;  // false until first full readback
    // Step 0c: gbuffer + shadow sub-pass attribution (sums to parent pass ??tiny GPU overhead).
    float gbufStaticMs   = 0.0f; // static-opaque gbuf draws (drawIndirectGroupList/_opaqueIndirectGroups or _opaqueBatches)
    float gbufSkinnedMs  = 0.0f; // skinned-opaque gbuf draws (_skinnedOpaqueBatches/_skinnedOpaqueIndirectGroups)
    float gbufTerrainMs  = 0.0f; // terrain gbuf draws (_terrainBatches)
    float shadowStaticMs = 0.0f; // static shadow draws (_shadowBatches/_shadowIndirectGroups)
    float shadowSkinnedMs= 0.0f; // skinned shadow draws (_skinnedShadowBatches)
    float shadowTerrainMs= 0.0f; // terrain shadow draws (_terrainShadowBatches)
    // ------------------------------------------------------------------
    // V1-f (board 2026-08-10  4.1 row V1-f, bar P7) -- FIX 2026-08-10 post-leg.
    // ------------------------------------------------------------------
    // These four live HERE, inside GPUTimingStats, for one reason and it is not
    // taxonomy: they must travel in the SAME `stats.gpuTiming = _gpuTiming` copy
    // that feeds the overlay mirror (vk_engine.cpp:8063/8742), because that mirror
    // is what Renderer_GetFrameStats() returns and therefore what CSV columns
    // 23-29 are read from.
    //
    // The first cut kept them as live VulkanEngine members read through a separate
    // export. The v1 leg matrix caught it: |engineBubble - recomputed from cols
    // 24-29| was 1.81 ms mean / 17.36 ms max over 6 034 rows, and
    // |gpuShadow(gated) - gpShadowRaw| was 1.24 ms mean on dirty frames -- two
    // reads of the SAME quantity disagreeing, because the two FFI calls straddled
    // an engine-thread readTimestampResults(). Bar P7's bubble half was unscoreable
    // as a result (see _V1_LEG_RESULTS_2026-08-10.md, "TWO DEFECTS").
    //
    // Riding the shared snapshot makes the skew structurally impossible rather than
    // unlikely. frameSubmits/auxSubmits are integers and were never observed torn,
    // but they ride along for the same reason: one provenance, or none.
    float    shadowRawMs = 0.0f; // UNGATED ts[1]-ts[0]; the sibling shadowMs above stays gated
    float    bubbleMs    = 0.0f; // totalGpuMs - sum(6 passes), RAW shadow term; negative is healthy
    uint32_t frameSubmits = 0;   // frame command-buffer vkQueueSubmit calls (bar P7: == 1)
    uint32_t auxSubmits   = 0;   // upload-path one-shot submits on the same queue
    // [SUBMITLAT-SNAPSHOT] Internal-only fields; FrameStats_C stays unchanged.
    // The standalone C ABI getter reads these through getFrameStats().
    double submitToStartMs = -1.0;
    double execMs          = -1.0;
    double endToFenceMs    = -1.0;
    double cpuToFenceMs    = -1.0;
    double maxDevMs        = -1.0;
    double qpcFrameMs      = -1.0;
    // [VOLUMETRIC V1 2026-10-03] Internal-only, like the [SUBMITLAT-SNAPSHOT] fields:
    // FrameStats_C stays unchanged; the standalone getter reads it via getFrameStats().
    // ts[19]-ts[18]; 0 when the pass is off (not recorded), GPU_TS_NA when unavailable.
    float  volumetricMs    = 0.0f;
    // [GBSPAN] lane-HP 11-21 (GBUF paper sec 5): G-buffer static / skinned SUBMITTED index sums
    // (indexCount x instanceCount, CPU at record time) and draw counts of the SAME frame as
    // gbufStaticMs / gbufSkinnedMs (copied at the same readback). -1 = not counted.
    double gbufStaticIdx    = -1.0;
    double gbufStaticDraws  = -1.0;
    double gbufSkinnedIdx   = -1.0;
    double gbufSkinnedDraws = -1.0;
};

// P8b-1: Per-frame engine warnings
struct EngineWarnings {
    bool  transformOverflow = false;
    bool  jointOverflow     = false;
    bool  lightOverflow     = false;
    bool  descriptorPoolLow = false;
    bool  descriptorPoolFull = false;
    uint32_t transformsUsed  = 0;
    uint32_t jointsUsed      = 0;
    uint32_t lightsUsed      = 0;
};

// P8a-2: Live resource counters
struct ResourceStats {
    uint32_t buffersAllocated    = 0;
    uint32_t texturesAllocated   = 0;
    uint32_t materialsAllocated  = 0;
    uint32_t descriptorSetsUsed  = 0;
    uint32_t descriptorSetsMax   = 0;
    float    transformSSBOPct    = 0.0f;  // fill percentage [0..100]
    float    jointSSBOPct        = 0.0f;
    float    lightSSBOPct        = 0.0f;
};

// P10E: CPU timing breakdown (overlay diagnostic)
struct CpuTiming {
    float fenceWaitMs   = 0.0f;  // vkWaitForFences
    float ssboUpdateMs  = 0.0f;  // SSBO writes (transforms, joints, lights)
    float cmdRecordMs   = 0.0f;  // render graph execute + submit + present
    float totalEngineMs = 0.0f;  // total endFrame() CPU time
    float shimBeginMs   = 0.0f;  // Shim_BeginFrame (texture uploads, eviction)
    float shimSubmitMs  = 0.0f;  // viewer submitDraw loop
    float shimEndMs     = 0.0f;  // Shim_EndFrame (convert + submit draws)
    float viewerLoopMs  = 0.0f;  // S50: time viewer spends outside our code (between EndFrame???BeginFrame)
    float wallClockMs   = 0.0f;  // S50: wall-clock frame-to-frame time
    // S50: Shim_BeginFrame sub-timings (where the 364ms goes)
    float shimPrepareMs = 0.0f;  // fence wait + staging cleanup
    float shimTexUploadMs = 0.0f; // texture upload batch
    float shimMatResolveMs = 0.0f; // material texture resolution
    float shimEvictionMs = 0.0f;  // material + VB cache eviction
    float shimDiagMs     = 0.0f;  // diagnostics overhead
    // P12e-mt: Multi-threaded command recording timing
    float mtCmdRecordSerialMs   = 0.0f;  // serial path render graph execute time
    float mtCmdRecordParallelMs = 0.0f;  // parallel path render graph execute time
    bool  mtEnabled     = false; // whether parallel path was used this frame
    // P12e-perf: Sub-breakdown of cmdRecordMs to find the 1340ms bottleneck
    float renderGraphBuildMs  = 0.0f;  // render graph pass setup + compile
    float textureCopyMs       = 0.0f;  // recordPendingTextureCopies
    float parallelOverheadMs  = 0.0f;  // barrier insertion + secondary execution (excludes MT recording)
    float imguiMs             = 0.0f;  // ImGui overlay emit + render
    // [IN1] rung B3 2026-08-12: the FIFTH sub-span, added because the tiling bar caught
    // its absence. cmdRecordMs runs cpuEnd - _cpuAfterSSBOSaved, but the four spans above
    // stop at _cpuAfterImguiSaved -- so everything after ImGui was structurally
    // unattributable. Measured ~0.28 ms, a consistent 5.6%% of cmdRecordMs. With this the
    // five spans tile cmdRecordMs by CONSTRUCTION, not by luck.
    float cmdRecordTailMs     = 0.0f;  // cpuEnd - _cpuAfterImguiSaved (post-ImGui tail)
    float uiPassMs            = 0.0f;  // UI render pass in submitAndPresent
    float acquireMs            = 0.0f;  // vkAcquireNextImageKHR wall time
    float queueSubmitMs       = 0.0f;  // vkQueueSubmit wall time
    float queuePresentMs      = 0.0f;  // vkQueuePresentKHR wall time
    // P12e-perf: Resource growth tracking (leak detection)
    uint32_t occlusionHistorySize = 0;  // _occlusionHistory map size
    bool  valid         = false;
};

struct FrameStats {
    float    frameTimeMs;
    float    fps;
    uint32_t drawCallsOpaque;
    uint32_t drawCallsTransparent;
    uint32_t drawCallsSkinned;       // P5b
    uint32_t drawCallsTerrain;       // P5c
    uint32_t drawCallsWater;         // P7d
    uint32_t batchCountOpaque;
    uint32_t batchCountShadow;
    uint32_t indirectGroupsOpaque;
    uint32_t indirectGroupsShadow;
    uint32_t hizCulled;             // S46: draws culled by Hi-Z occlusion
    uint32_t hizCulledTerrain;      // S50: terrain draws culled by Hi-Z
    uint32_t hizCulledTransparent;  // S50: transparent draws culled by Hi-Z
    // S49: Hi-Z debug counters
    uint32_t hizTested;
    uint32_t hizSkipNoData;
    uint32_t hizSkipTinyRadius;
    uint32_t hizSkipBehindCamera;
    uint32_t hizSkipOffscreen;
    uint32_t hizSkipTooClose;
    uint32_t hizSkipSkyTile;
    uint32_t hizSkipNearTile;
    uint32_t hizSkipNearDist;
    uint32_t hizFailThreshold;
    uint32_t hizOccludedRaw;        // S49: testOcclusion returned true (before hysteresis)
    uint32_t hizHistorySize;        // S49: _occlusionHistory map size
    uint32_t hizHistoryMaxCount;    // S49: max consecutive count in history
    bool     usingIndirectDraw;
    uint64_t frameNumber;

    // S40 Phase 3 RCA: VRAM budget snapshot via VK_EXT_memory_budget
    // (or fallback to vkGetPhysicalDeviceMemoryProperties heap sizes).
    // Goal: empirically distinguish whether 2GB-atlas regression is driver
    // VRAM exhaustion ??? paging vs heap fragmentation vs unrelated bottleneck.
    uint32_t vramUsageDeviceMB = 0;   // sum live usage across DEVICE_LOCAL heaps
    uint32_t vramBudgetDeviceMB = 0;  // sum reported budget across DEVICE_LOCAL heaps (or heap.size if no extension)
    uint32_t vramUsageHostMB = 0;     // sum live usage across non-DEVICE_LOCAL heaps
    uint32_t vramHeapCount = 0;       // total memory heap count

    // P8a-1: GPU timing
    GPUTimingStats gpuTiming;

    // P8b-1: Warnings
    EngineWarnings warnings;

    // P8a-2: Resource stats
    ResourceStats resources;

    // P10E: CPU timing breakdown
    CpuTiming cpuTiming;
};

// ---- Bloom settings (M9) ----

struct BloomSettings {
    bool  enabled    = true;
    float threshold  = 1.0f;  // S57: lowered from 1.5 (SUN=2.0 produces less HDR range). FLIP 0.4812.
    float intensity  = 2.5f;  // S30: raised from 1.0 ??? bloom was imperceptible at 1.0
};

// ---- Light types (P3: Multi-light support) ----

enum class LightType : uint32_t {
    Directional = 0,
    Point       = 1,
};

// [LLAW 2026-10-01] 72 bytes, mirrored by LightData_C and the Haskell Storable
// (Renderer/Types.hs) in lock-step. Point lights carry AUTHORED SL values:
// intensity is the wire byte /255 (no gain; the legacy law's x2 is applied in
// updateLightSSBO), falloff is the authored LIGHT falloff, and the projector
// fields come from the LIGHT_IMAGE extra param (public: light along the prim's
// local -Z, FOV = full cone angle, ambiance = fill inside the cone).
struct LightData {
    LightType type = LightType::Directional;
    float direction[3] = {0.0f, -1.0f, 0.0f};
    float position[3]  = {0.0f, 0.0f, 0.0f};
    float color[3]     = {1.0f, 1.0f, 1.0f};
    float intensity    = 1.0f;
    float radius       = 10.0f;
    float falloff      = 0.0f;   // authored LIGHT falloff (0-2); carried for calibration
    float ambiance     = 0.0f;   // projector ambiance (0 when not a projector)
    float coneCos      = -2.0f;  // projector cos(FOV/2); <= -1.5 = not a projector (omni)
    float axis[3]      = {0.0f, -1.0f, 0.0f};  // projector emission direction, engine space, unit
};

constexpr uint32_t MAX_LIGHTS = 256;

// P5c: Terrain constants (cite: INT-ENV-001)
constexpr uint32_t TERRAIN_GRIDS_PER_EDGE = 257;
constexpr uint32_t TERRAIN_PATCH_SIZE = 16;
constexpr uint32_t TERRAIN_PATCHES_PER_EDGE = 16;  // 256 / 16
constexpr uint32_t TERRAIN_TOTAL_PATCHES = TERRAIN_PATCHES_PER_EDGE * TERRAIN_PATCHES_PER_EDGE;  // 256
constexpr uint32_t TERRAIN_LOD_LEVELS = 5;  // strides: 1, 2, 4, 8, 16

// ---- P7a: EEP Sky parameters (cite: INT-ENV-001) ----

struct SkyParams {
    float sunDirection[3]   = {0.5f, 1.0f, 0.3f};
    float moonDirection[3]  = {-0.5f, -0.3f, 0.2f};
    float sunlightColor[3]  = {3.0f, 2.8f, 2.5f};
    float ambientColor[3]   = {0.15f, 0.18f, 0.25f};

    float blueDensity[3]    = {0.18f, 0.32f, 0.62f};   // Rayleigh scatter (zenith tint)
    float blueHorizon[3]    = {0.55f, 0.65f, 0.82f};   // horizon color
    float hazeDensity       = 0.7f;
    float hazeHorizon       = 0.2f;

    float cloudColor[3]     = {0.9f, 0.9f, 0.9f};
    float cloudShadow       = 0.3f;
    float cloudScale        = 0.42f;

    float sunScale          = 1.0f;    // sun disc angular size
    float gamma             = 1.0f;    // gamma correction
    float glow[3]           = {5.0f, 0.0f, -0.48f};  // x=halo falloff, y=unused, z=glow intensity
    float maxY              = 1.2f;    // max sky brightness
    float densityMultiplier = 1.0f;
    float distanceMultiplier = 1.0f;

    float moonBrightness    = 0.5f;
    float starBrightness    = 0.0f;

    // bug-fsi-cloudy-sky 2026-05-17: procedural cloud coverage scalar (0..1).
    // Parsed by EEPParser from SL cloud_pos_density1.b channel. Default 0.5 =
    // matches prior fixed-coverage shader behavior; sunny sims override to ~0.1-0.3,
    // cloudy sims override to ~0.7-1.0. Uploaded via SceneUBOData::skyParam9[0].
    float cloudDensity      = 0.5f;

    // M46: parcel EEP celestial rendering. UUIDs are resolved through the
    // engine texture manager after the current frame slot's fence retires.
    float moonScale         = 1.0f;
    TexUUID sunTextureId;
    TexUUID moonTextureId;
};

// ---- P7d: Water parameters (cite: INT-ENV-001) ----
//
// Water-arc Phase 1 extension: byte layout matches Haskell Storable
// `WaterParams` in src/Renderer/Types.hs and SceneUBOData waterParam0..4
// vec4 slots in vk_context.h. 19 used floats + 1 explicit pad = 80 bytes
// (5 vec4), then a texture id: 96 bytes. Defaults track FSGW "Sparkling Depths" reference EEP.

struct WaterParams {
    float waterHeight      = 20.0f;
    float fogColor[3]      = {0.05f, 0.18f, 0.27f};
    float fogDensity       = 1.07f;
    float normalScale[3]   = {0.0f, 4.3f, 4.4f};
    float fresnelScale     = 1.0f;
    float fresnelOffset    = 0.48f;
    float phaseTime        = 0.0f;
    float blurMultiplier   = 0.04f;
    float waveDir1[2]      = {-1.61f, 0.57f};
    float waveDir2[2]      = {1.14f, -1.56f};
    float scaleAbove       = 0.38f;
    float scaleBelow       = 0.15f;
    float underwaterFogMod = 0.0f;
    float _pad             = 0.0f;
    TexUUID waveTextureId;             // the region's own wave picture (a creator's normal map), zeros = it uses the standard one
};

// ---- Renderer config ----

struct RendererConfig {
    void*    windowHandle = nullptr;
    uint32_t width        = 1280;
    uint32_t height       = 720;

    // P6a: Viewer integration ??? use pre-created VkSurfaceKHR instead of creating from HWND
    bool  useExternalSurface = false;
    void* vkSurfaceKHR       = nullptr;  // cast of VkSurfaceKHR when useExternalSurface==true
};

// ======================================================================
// Geometry utility functions (inline, used by main.cpp scene setup)
// ======================================================================

inline void generateSphere(float radius, int rings, int sectors,
                           std::vector<PBRVertex>& vertices,
                           std::vector<uint16_t>& indices) {
    for (int r = 0; r <= rings; r++) {
        float phi = RT_PI * static_cast<float>(r) / static_cast<float>(rings);
        float sinPhi = sinf(phi);
        float cosPhi = cosf(phi);

        for (int s = 0; s <= sectors; s++) {
            float theta = 2.0f * RT_PI * static_cast<float>(s) / static_cast<float>(sectors);
            float sinTheta = sinf(theta);
            float cosTheta = cosf(theta);

            float x = sinPhi * cosTheta;
            float y = cosPhi;
            float z = sinPhi * sinTheta;

            // Tangent = dP/dTheta normalized = (-sinTheta, 0, cosTheta)
            float tx = -sinTheta;
            float ty = 0.0f;
            float tz = cosTheta;
            float tLen = sqrtf(tx*tx + ty*ty + tz*tz);
            if (tLen > 1e-6f) { tx /= tLen; ty /= tLen; tz /= tLen; }
            else { tx = 1.0f; ty = 0.0f; tz = 0.0f; }

            PBRVertex v;
            v.pos[0] = x * radius;
            v.pos[1] = y * radius;
            v.pos[2] = z * radius;
            v.normal[0] = x;
            v.normal[1] = y;
            v.normal[2] = z;
            v.texCoord[0] = static_cast<float>(s) / static_cast<float>(sectors);
            v.texCoord[1] = static_cast<float>(r) / static_cast<float>(rings);
            v.tangent[0] = tx;
            v.tangent[1] = ty;
            v.tangent[2] = tz;
            v.tangent[3] = 1.0f;
            vertices.push_back(v);
        }
    }

    for (int r = 0; r < rings; r++) {
        for (int s = 0; s < sectors; s++) {
            uint16_t cur  = static_cast<uint16_t>(r * (sectors + 1) + s);
            uint16_t next = static_cast<uint16_t>(cur + sectors + 1);

            indices.push_back(cur);
            indices.push_back(next);
            indices.push_back(static_cast<uint16_t>(cur + 1));

            indices.push_back(static_cast<uint16_t>(cur + 1));
            indices.push_back(next);
            indices.push_back(static_cast<uint16_t>(next + 1));
        }
    }
}

// P12e: Cylinder proxy mesh (radius 0.5, height 1.0, centered at origin, Y-up)
// sectors = number of radial segments around circumference
inline void generateCylinder(int sectors,
                             std::vector<PBRVertex>& vertices,
                             std::vector<uint16_t>& indices) {
    const float radius = 0.5f;
    const float halfH  = 0.5f;

    // --- Side wall ---
    uint16_t sideBase = static_cast<uint16_t>(vertices.size());
    for (int s = 0; s <= sectors; s++) {
        float theta = 2.0f * RT_PI * static_cast<float>(s) / static_cast<float>(sectors);
        float cs = cosf(theta);
        float sn = sinf(theta);
        float nx = cs, nz = sn;
        float u = static_cast<float>(s) / static_cast<float>(sectors);

        // Tangent is along the circumference direction
        float tx = -sn, tz = cs;

        PBRVertex vBot;
        vBot.pos[0] = cs * radius; vBot.pos[1] = -halfH; vBot.pos[2] = sn * radius;
        vBot.normal[0] = nx; vBot.normal[1] = 0; vBot.normal[2] = nz;
        vBot.texCoord[0] = u; vBot.texCoord[1] = 0;
        vBot.tangent[0] = tx; vBot.tangent[1] = 0; vBot.tangent[2] = tz; vBot.tangent[3] = 1.0f;
        vertices.push_back(vBot);

        PBRVertex vTop;
        vTop.pos[0] = cs * radius; vTop.pos[1] = halfH; vTop.pos[2] = sn * radius;
        vTop.normal[0] = nx; vTop.normal[1] = 0; vTop.normal[2] = nz;
        vTop.texCoord[0] = u; vTop.texCoord[1] = 1;
        vTop.tangent[0] = tx; vTop.tangent[1] = 0; vTop.tangent[2] = tz; vTop.tangent[3] = 1.0f;
        vertices.push_back(vTop);
    }
    for (int s = 0; s < sectors; s++) {
        uint16_t b = sideBase + static_cast<uint16_t>(s * 2);
        indices.push_back(b);
        indices.push_back(static_cast<uint16_t>(b + 2));
        indices.push_back(static_cast<uint16_t>(b + 1));
        indices.push_back(static_cast<uint16_t>(b + 1));
        indices.push_back(static_cast<uint16_t>(b + 2));
        indices.push_back(static_cast<uint16_t>(b + 3));
    }

    // --- Top cap (normal +Y) ---
    uint16_t topCenter = static_cast<uint16_t>(vertices.size());
    {
        PBRVertex vc;
        vc.pos[0] = 0; vc.pos[1] = halfH; vc.pos[2] = 0;
        vc.normal[0] = 0; vc.normal[1] = 1; vc.normal[2] = 0;
        vc.texCoord[0] = 0.5f; vc.texCoord[1] = 0.5f;
        vc.tangent[0] = 1; vc.tangent[1] = 0; vc.tangent[2] = 0; vc.tangent[3] = 1.0f;
        vertices.push_back(vc);
    }
    uint16_t topRingBase = static_cast<uint16_t>(vertices.size());
    for (int s = 0; s <= sectors; s++) {
        float theta = 2.0f * RT_PI * static_cast<float>(s) / static_cast<float>(sectors);
        float cs = cosf(theta), sn = sinf(theta);
        PBRVertex v;
        v.pos[0] = cs * radius; v.pos[1] = halfH; v.pos[2] = sn * radius;
        v.normal[0] = 0; v.normal[1] = 1; v.normal[2] = 0;
        v.texCoord[0] = cs * 0.5f + 0.5f; v.texCoord[1] = sn * 0.5f + 0.5f;
        v.tangent[0] = 1; v.tangent[1] = 0; v.tangent[2] = 0; v.tangent[3] = 1.0f;
        vertices.push_back(v);
    }
    for (int s = 0; s < sectors; s++) {
        indices.push_back(topCenter);
        indices.push_back(static_cast<uint16_t>(topRingBase + s));
        indices.push_back(static_cast<uint16_t>(topRingBase + s + 1));
    }

    // --- Bottom cap (normal -Y) ---
    uint16_t botCenter = static_cast<uint16_t>(vertices.size());
    {
        PBRVertex vc;
        vc.pos[0] = 0; vc.pos[1] = -halfH; vc.pos[2] = 0;
        vc.normal[0] = 0; vc.normal[1] = -1; vc.normal[2] = 0;
        vc.texCoord[0] = 0.5f; vc.texCoord[1] = 0.5f;
        vc.tangent[0] = 1; vc.tangent[1] = 0; vc.tangent[2] = 0; vc.tangent[3] = 1.0f;
        vertices.push_back(vc);
    }
    uint16_t botRingBase = static_cast<uint16_t>(vertices.size());
    for (int s = 0; s <= sectors; s++) {
        float theta = 2.0f * RT_PI * static_cast<float>(s) / static_cast<float>(sectors);
        float cs = cosf(theta), sn = sinf(theta);
        PBRVertex v;
        v.pos[0] = cs * radius; v.pos[1] = -halfH; v.pos[2] = sn * radius;
        v.normal[0] = 0; v.normal[1] = -1; v.normal[2] = 0;
        v.texCoord[0] = cs * 0.5f + 0.5f; v.texCoord[1] = sn * 0.5f + 0.5f;
        v.tangent[0] = 1; v.tangent[1] = 0; v.tangent[2] = 0; v.tangent[3] = 1.0f;
        vertices.push_back(v);
    }
    for (int s = 0; s < sectors; s++) {
        indices.push_back(botCenter);
        indices.push_back(static_cast<uint16_t>(botRingBase + s + 1));
        indices.push_back(static_cast<uint16_t>(botRingBase + s));
    }
}

// P12e: Torus proxy mesh (major radius 0.35, minor radius 0.15, centered at origin, Y-up)
// rings = number of segments around the major circle, sides = segments around the tube cross-section
inline void generateTorus(int rings, int sides,
                          std::vector<PBRVertex>& vertices,
                          std::vector<uint16_t>& indices) {
    const float R = 0.35f;  // major radius (center of tube)
    const float r = 0.15f;  // minor radius (tube thickness)

    for (int i = 0; i <= rings; i++) {
        float u = static_cast<float>(i) / static_cast<float>(rings);
        float theta = 2.0f * RT_PI * u;
        float cosT = cosf(theta), sinT = sinf(theta);

        for (int j = 0; j <= sides; j++) {
            float v = static_cast<float>(j) / static_cast<float>(sides);
            float phi = 2.0f * RT_PI * v;
            float cosP = cosf(phi), sinP = sinf(phi);

            // Position on torus surface
            float px = (R + r * cosP) * cosT;
            float py = r * sinP;
            float pz = (R + r * cosP) * sinT;

            // Normal = direction from tube center to surface point
            // Tube center for this ring segment: (R*cosT, 0, R*sinT)
            float nx = cosP * cosT;
            float ny = sinP;
            float nz = cosP * sinT;

            // Tangent along the major circle direction
            float tx = -sinT;
            float tz = cosT;

            PBRVertex vert;
            vert.pos[0] = px; vert.pos[1] = py; vert.pos[2] = pz;
            vert.normal[0] = nx; vert.normal[1] = ny; vert.normal[2] = nz;
            vert.texCoord[0] = u; vert.texCoord[1] = v;
            vert.tangent[0] = tx; vert.tangent[1] = 0; vert.tangent[2] = tz; vert.tangent[3] = 1.0f;
            vertices.push_back(vert);
        }
    }

    for (int i = 0; i < rings; i++) {
        for (int j = 0; j < sides; j++) {
            uint16_t cur  = static_cast<uint16_t>(i * (sides + 1) + j);
            uint16_t next = static_cast<uint16_t>(cur + sides + 1);

            indices.push_back(cur);
            indices.push_back(next);
            indices.push_back(static_cast<uint16_t>(cur + 1));

            indices.push_back(static_cast<uint16_t>(cur + 1));
            indices.push_back(next);
            indices.push_back(static_cast<uint16_t>(next + 1));
        }
    }
}

// P12e: Prism/wedge proxy mesh (triangular cross-section extruded along Y, fits in unit cube)
inline void generatePrism(std::vector<PBRVertex>& vertices,
                          std::vector<uint16_t>& indices) {
    // Triangle cross-section: 3 vertices centered at origin in XZ plane
    // Equilateral triangle with circumradius ~0.5 (fits in unit cube)
    const float h = 0.5f;  // half-height
    const float s30 = 0.25f;  // sin(30) * 0.5
    const float c30 = 0.433f; // cos(30) * 0.5

    // Triangle vertices (XZ): front = (0, 0, -0.5), back-left = (-c30, 0, s30), back-right = (c30, 0, s30)
    float triX[3] = {0.0f, -c30, c30};
    float triZ[3] = {-0.5f, s30, s30};

    // 5 faces: 3 rectangular sides + 2 triangular caps
    // Face 0: front-left side (tri[0] to tri[1])
    // Face 1: back side (tri[1] to tri[2])
    // Face 2: front-right side (tri[2] to tri[0])
    // Face 3: top cap (+Y)
    // Face 4: bottom cap (-Y)

    for (int face = 0; face < 3; face++) {
        int i0 = face;
        int i1 = (face + 1) % 3;

        // Edge direction
        float edgeX = triX[i1] - triX[i0];
        float edgeZ = triZ[i1] - triZ[i0];
        // Outward normal = perpendicular to edge in XZ plane (rotated 90 degrees)
        float nx = edgeZ, nz = -edgeX;
        float nLen = sqrtf(nx*nx + nz*nz);
        if (nLen > 1e-6f) { nx /= nLen; nz /= nLen; }

        uint16_t base = static_cast<uint16_t>(vertices.size());

        PBRVertex v0, v1, v2, v3;
        v0.pos[0] = triX[i0]; v0.pos[1] = -h; v0.pos[2] = triZ[i0];
        v1.pos[0] = triX[i1]; v1.pos[1] = -h; v1.pos[2] = triZ[i1];
        v2.pos[0] = triX[i1]; v2.pos[1] =  h; v2.pos[2] = triZ[i1];
        v3.pos[0] = triX[i0]; v3.pos[1] =  h; v3.pos[2] = triZ[i0];

        for (auto* vp : {&v0, &v1, &v2, &v3}) {
            vp->normal[0] = nx; vp->normal[1] = 0; vp->normal[2] = nz;
            vp->tangent[0] = edgeX/nLen; vp->tangent[1] = 0; vp->tangent[2] = edgeZ/nLen; vp->tangent[3] = 1.0f;
        }
        v0.texCoord[0] = 0; v0.texCoord[1] = 0;
        v1.texCoord[0] = 1; v1.texCoord[1] = 0;
        v2.texCoord[0] = 1; v2.texCoord[1] = 1;
        v3.texCoord[0] = 0; v3.texCoord[1] = 1;

        vertices.push_back(v0);
        vertices.push_back(v1);
        vertices.push_back(v2);
        vertices.push_back(v3);

        indices.push_back(base);
        indices.push_back(static_cast<uint16_t>(base + 1));
        indices.push_back(static_cast<uint16_t>(base + 2));
        indices.push_back(base);
        indices.push_back(static_cast<uint16_t>(base + 2));
        indices.push_back(static_cast<uint16_t>(base + 3));
    }

    // Top cap (+Y) ??? triangle
    {
        uint16_t base = static_cast<uint16_t>(vertices.size());
        for (int i = 0; i < 3; i++) {
            PBRVertex v;
            v.pos[0] = triX[i]; v.pos[1] = h; v.pos[2] = triZ[i];
            v.normal[0] = 0; v.normal[1] = 1; v.normal[2] = 0;
            v.texCoord[0] = (triX[i] + 0.5f); v.texCoord[1] = (triZ[i] + 0.5f);
            v.tangent[0] = 1; v.tangent[1] = 0; v.tangent[2] = 0; v.tangent[3] = 1.0f;
            vertices.push_back(v);
        }
        indices.push_back(base);
        indices.push_back(static_cast<uint16_t>(base + 1));
        indices.push_back(static_cast<uint16_t>(base + 2));
    }

    // Bottom cap (-Y) ??? triangle (reversed winding)
    {
        uint16_t base = static_cast<uint16_t>(vertices.size());
        for (int i = 0; i < 3; i++) {
            PBRVertex v;
            v.pos[0] = triX[i]; v.pos[1] = -h; v.pos[2] = triZ[i];
            v.normal[0] = 0; v.normal[1] = -1; v.normal[2] = 0;
            v.texCoord[0] = (triX[i] + 0.5f); v.texCoord[1] = (triZ[i] + 0.5f);
            v.tangent[0] = 1; v.tangent[1] = 0; v.tangent[2] = 0; v.tangent[3] = 1.0f;
            vertices.push_back(v);
        }
        indices.push_back(base);
        indices.push_back(static_cast<uint16_t>(base + 2));
        indices.push_back(static_cast<uint16_t>(base + 1));
    }
}

inline void generateGroundPlane(float halfSize, float y,
                                std::vector<PBRVertex>& vertices,
                                std::vector<uint16_t>& indices) {
    // Ground plane: normal = +Y, tangent = +X, bitangent = +Z
    PBRVertex v0; v0.pos[0] = -halfSize; v0.pos[1] = y; v0.pos[2] = -halfSize;
    v0.normal[0] = 0; v0.normal[1] = 1; v0.normal[2] = 0;
    v0.texCoord[0] = 0; v0.texCoord[1] = 0;
    v0.tangent[0] = 1; v0.tangent[1] = 0; v0.tangent[2] = 0; v0.tangent[3] = 1;

    PBRVertex v1; v1.pos[0] =  halfSize; v1.pos[1] = y; v1.pos[2] = -halfSize;
    v1.normal[0] = 0; v1.normal[1] = 1; v1.normal[2] = 0;
    v1.texCoord[0] = 1; v1.texCoord[1] = 0;
    v1.tangent[0] = 1; v1.tangent[1] = 0; v1.tangent[2] = 0; v1.tangent[3] = 1;

    PBRVertex v2; v2.pos[0] =  halfSize; v2.pos[1] = y; v2.pos[2] =  halfSize;
    v2.normal[0] = 0; v2.normal[1] = 1; v2.normal[2] = 0;
    v2.texCoord[0] = 1; v2.texCoord[1] = 1;
    v2.tangent[0] = 1; v2.tangent[1] = 0; v2.tangent[2] = 0; v2.tangent[3] = 1;

    PBRVertex v3; v3.pos[0] = -halfSize; v3.pos[1] = y; v3.pos[2] =  halfSize;
    v3.normal[0] = 0; v3.normal[1] = 1; v3.normal[2] = 0;
    v3.texCoord[0] = 0; v3.texCoord[1] = 1;
    v3.tangent[0] = 1; v3.tangent[1] = 0; v3.tangent[2] = 0; v3.tangent[3] = 1;

    vertices.push_back(v0);
    vertices.push_back(v1);
    vertices.push_back(v2);
    vertices.push_back(v3);

    indices.push_back(0);
    indices.push_back(1);
    indices.push_back(2);
    indices.push_back(0);
    indices.push_back(2);
    indices.push_back(3);
}

