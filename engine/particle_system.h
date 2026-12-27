#pragma once

#include "vk_context.h"
#include "renderer_types.h"
#include "particle_wire.h"

#include <vector>
#include <cstdint>
#include <unordered_map>

// ======================================================================
// ParticleSystem -- GPU compute particle simulation + billboard rendering
//
// 100K particle capacity. SL PartSysData-compatible parameters.
// Simulation runs in a compute shader; rendering uses camera-facing
// billboards expanded in the vertex shader from point positions.
// ======================================================================

// SL-compatible particle source parameters (matches PartSysData layout)
struct ParticleSourceParams {
    float position[3];       // emitter world position
    float velocity[3];       // initial velocity direction
    float acceleration[3];   // gravity / wind
    float startColor[4];     // RGBA at birth
    float endColor[4];       // RGBA at death
    float startSize;         // billboard size at birth
    float endSize;           // billboard size at death
    float lifetime;          // seconds per particle
    float burstRate;         // particles per second
    float burstRadius;       // spawn radius around position
    float burstSpeedMin;     // min initial speed
    float burstSpeedMax;     // max initial speed
    float windWeight;        // 0..1 susceptibility to wind
    TextureHandle texture;   // Published texture handle; invalid/unready general sprites do not draw.
    uint32_t maxParticles;   // per-source cap (clamped to global max)
    uint32_t flags;          // bit 0: additive blend, bit 1: follow source, bit 2: ribbon
};

// Opaque handle for a particle source
using ParticleSourceHandle = uint32_t;
constexpr ParticleSourceHandle INVALID_PARTICLE_SOURCE = 0xFFFFFFFF;

// GPU-side particle data (std430, 80 bytes per particle)
struct GPUParticle {
    float position[3];
    float age;              // current age in seconds
    float velocity[3];
    float lifetime;         // total lifetime
    float startColor[4];
    float endColor[4];
    float startSize;
    float endSize;
    uint32_t generation;
    uint32_t wireMarker;
};

// GPU-side emitter parameters (pushed via SSBO)
struct GPUEmitterParams {
    float position[4];       // xyz + pad
    float velocity[4];       // xyz + pad
    float acceleration[4];   // xyz + pad
    float startColor[4];
    float endColor[4];
    float startSize;
    float endSize;
    float lifetime;
    float burstRate;
    float burstRadius;
    float burstSpeedMin;
    float burstSpeedMax;
    float windWeight;
    uint32_t baseIndex;      // offset into global particle buffer
    uint32_t maxParticles;
    uint32_t activeCount;    // current live particle count
    uint32_t flags;
    uint32_t generation, wirePattern, lastBurst, burstCount;
    float burstAge, burstPeriod, particleLifetime, wireAlive;
    float scales[4];
    float rotation[4];       // wire v2: unit (w,x,y,z), emitter local -> engine world; identity for v1/non-wire
    float cone[4];           // ANGLE_CONE band as cosines: x = cos(nearer edge), y = cos(farther edge); zw pad
};
static_assert(sizeof(GPUEmitterParams) == 208, "GPUEmitterParams must match particle_sim.comp Emitter (std430)");

// Compute push constants
struct ParticleSimPushConstants {
    float deltaTime;
    float totalTime;
    uint32_t emitterCount;
    uint32_t _pad;
};

// Per-source CPU tracking
struct ParticleSource {
    ParticleSourceParams params;
    uint32_t baseIndex;       // offset into global particle buffer
    float emitAccum;          // fractional particle accumulation
    uint32_t activeCount;     // live particles for this source
    bool active;
    uint32_t generation = 0;
    bool wire = false;
    ParticleWireV1 wireParams{};
    double wireAge = 0;
    int32_t wireStatus = PW_OK;
    bool cloud; // Explicit avatar-cloud route; never inferred from an invalid texture.
};

static constexpr uint32_t MAX_PARTICLES      = 100000;
static constexpr uint32_t MAX_PARTICLE_SOURCES = 256;
// One in-world source shows at most this many squares at once: as many as Linden's viewer draws by default for ALL
// sources together (settings.xml RenderMaxPartCount). A source that asks for more is thinned (thinWire), not refused.
static constexpr uint32_t MAX_WIRE_PARTICLES = 4096;
// All in-world sources together show about this many at most, the highest that Linden's viewer can be set to
// (llviewerpartsim.cpp:57). Over it every source shows the same share of its squares (stepWireShare), but never fewer
// than about MIN_WIRE_SHOWN: the glow of a lamp or a sign of a few squares must not go dark in a crowd.
static constexpr uint32_t MAX_WIRE_DRAWN = 8192;
static constexpr uint32_t MIN_WIRE_SHOWN = 16;
// Existing generic/avatar per-source cap; wire ranges use explicit bounded admission.
static constexpr uint32_t PARTICLES_PER_SOURCE = MAX_PARTICLES / MAX_PARTICLE_SOURCES;
// Per-frame buffering depth — MUST match VulkanEngine::MAX_FRAMES_IN_FLIGHT.
// FIF-arm audit 2026-07-30: this was the literal 2 while its own comment stated the
// invariant it was about to violate. vk_engine.cpp passes _currentFrame in RAW — no
// modulo, no bounds guard (see ParticleSystem::update / recordCompute call sites) — so
// at clock=3 every indexing site (_computeDescSet, _particleBuffer,
// _emitterStagingMapped, ...) writes one past the end of a 2-element array. This was
// the most likely immediate crash on the bump. Now derived, and the invariant is a
// compile error instead of a comment.
static constexpr uint32_t PARTICLE_FRAMES = (uint32_t)kEngineFramesInFlight;
static_assert(PARTICLE_FRAMES == (uint32_t)kEngineFramesInFlight,
              "particle per-frame arrays are indexed by the RAW engine frame index "
              "(no modulo at the call site) — they MUST be sized by the frame clock");

class ResourceManager;
class TextureManager;

class ParticleSystem {
public:
    // forwardPass: the engine's forward render pass — the render pipeline is built
    // against IT (not a throwaway pass) so it is render-pass-compatible at draw time.
    void init(VulkanContext* ctx, VkDescriptorSetLayout sceneDescLayout, VkRenderPass forwardPass);

    // Bind the existing avatar-cloud sprite only; general sources use their own sets.
    // Pass an engine VkImageView + VkSampler (resolved from a TextureHandle by the caller).
    // Safe to call once after the texture finishes uploading.
    void setCloudTexture(VkImageView view, VkSampler sampler);

    void cleanup();

    // Source management
    ParticleSourceHandle createSource(const ParticleSourceParams& params);
    ParticleSourceHandle createCloudSource(const ParticleSourceParams& params);
    // Engine thread, after this slot fence and texture upload recording, before pass recording.
    void prepareSprites(ResourceManager& resources, TextureManager& textures, uint32_t frameIndex);
    void updateSource(ParticleSourceHandle handle, const ParticleSourceParams& params);
    void destroySource(ParticleSourceHandle handle);
    int32_t createWire(const ParticleWireV1*, uint64_t*);
    int32_t destroyWire(uint64_t);
    int32_t wireStatus(uint64_t) const;
    static int32_t validateWire(const ParticleWireV1&, uint32_t& required);
    static double wireBursts(const ParticleWireV1&, int spare = 1);
    static void thinWire(ParticleWireV1&);
    double wireLiving() const;
    void stepWireShare(float deltaTime);
    static bool hasShareRule(const std::vector<uint32_t>& spirv);
    // Emitter pose + ANGLE_CONE band for the upload (identity / whole sphere unless a v2 wire).
    static void packWirePose(const ParticleSource& src, GPUEmitterParams& d);

    // Per-frame update: runs compute dispatch + records render commands.
    // frameIndex (0..PARTICLE_FRAMES-1, == engine _currentFrame) selects the
    // per-frame buffer set so there is no cross-frame host/device race under
    // MAX_FRAMES_IN_FLIGHT submission overlap.
    void update(float deltaTime, float totalTime, uint32_t frameIndex);
    void recordCompute(VkCommandBuffer cmd, float deltaTime, float totalTime, uint32_t frameIndex);
    void recordRender(VkCommandBuffer cmd, VkDescriptorSet sceneDescSet,
                      const float* viewMatrix, const float* projMatrix,
                      const float* cameraPos, uint32_t frameIndex);

    uint32_t getActiveParticleCount() const { return _totalActiveParticles; }
    uint32_t getSourceCount() const;

private:
    VulkanContext* _ctx = nullptr;
    float _wireShare = 1.0f, _wireShareHold = 0.0f, _wireShareQuiet = 0.0f;   // stepWireShare

    // Compute pipeline
    VkPipeline _computePipeline = VK_NULL_HANDLE;
    VkPipelineLayout _computePipelineLayout = VK_NULL_HANDLE;
    VkDescriptorSetLayout _computeDescLayout = VK_NULL_HANDLE;
    VkDescriptorPool _descriptorPool = VK_NULL_HANDLE;
    VkDescriptorSet _computeDescSet[PARTICLE_FRAMES] = {};  // one per frame-in-flight

    // Render pipeline
    VkPipeline _renderPipeline = VK_NULL_HANDLE;
    VkPipelineLayout _renderPipelineLayout = VK_NULL_HANDLE;
    VkRenderPass _forwardPass = VK_NULL_HANDLE;  // engine forward pass (not owned)

    // Avatar-cloud sprite texture (set 2, binding 0) — shared across all sources.
    VkDescriptorSetLayout _texDescLayout = VK_NULL_HANDLE;
    VkDescriptorSet _texDescSet = VK_NULL_HANDLE;   // allocated from _descriptorPool
    VkImageView _cloudView = VK_NULL_HANDLE;        // not owned
    VkSampler _cloudSampler = VK_NULL_HANDLE;       // not owned
    bool _cloudTextureBound = false;
    // Fixed source/slot descriptors. Only the fence-retired current slot is rewritten.
    VkDescriptorSet _spriteSets[PARTICLE_FRAMES][MAX_PARTICLE_SOURCES] = {};
    bool _spriteReady[PARTICLE_FRAMES][MAX_PARTICLE_SOURCES] = {};
    // [C1] witness line (i) "[PARTICLE] sprites ready=<r> of <n>": change-driven, at most 5 prints
    // per (r,n) value. Engine thread only (prepareSprites).
    uint32_t _spritesReadyLastKey = UINT32_MAX;
    std::unordered_map<uint32_t, uint8_t> _spritesReadyPrints;

    // GPU buffers — DOUBLE-BUFFERED per frame-in-flight. Indexing by frameIndex
    // (== engine _currentFrame, whose per-frame fence is already waited at frame
    // start) guarantees frame N's writes never overlap the in-flight frame N-1's
    // reads of the SAME buffer (it last used frame N-2, which the fence proved done).
    VkBuffer _particleBuffer[PARTICLE_FRAMES] = {};          // GPUParticle[MAX_PARTICLES]
    VkDeviceMemory _particleBufferMemory[PARTICLE_FRAMES] = {};
    VkBuffer _emitterBuffer[PARTICLE_FRAMES] = {};           // GPUEmitterParams[MAX_PARTICLE_SOURCES]
    VkDeviceMemory _emitterBufferMemory[PARTICLE_FRAMES] = {};

    // Staging buffer for emitter param upload (host-visible, persistently mapped) — per frame.
    VkBuffer _emitterStagingBuffer[PARTICLE_FRAMES] = {};
    VkDeviceMemory _emitterStagingMemory[PARTICLE_FRAMES] = {};
    void* _emitterStagingMapped[PARTICLE_FRAMES] = {};

    // CPU-side source tracking. _sources is pre-sized to MAX_PARTICLE_SOURCES at init;
    // the handle IS the slot index (stable across the source's lifetime). _freeSlots is
    // a stack of reclaimable slot indices (push on destroy, pop on create) — this is the
    // free-list that fixes the churn-exhaustion (review Issue 4). _activeSourceCount is an
    // O(1) live-source count (the pre-sized vector makes _sources.empty() always false).
    std::vector<ParticleSource> _sources;
    std::vector<uint32_t> _freeSlots;
    uint32_t _activeSourceCount = 0;
    uint32_t _totalActiveParticles = 0;
    uint32_t _nextGeneration = 1; // never wrap: fail before mutation
    uint32_t _computedGeneration[PARTICLE_FRAMES][MAX_PARTICLE_SOURCES] = {};
    bool findRange(uint32_t count, uint32_t& base) const;

    // Pipeline creation helpers
    void createComputePipeline();
    void createRenderPipeline(VkDescriptorSetLayout sceneDescLayout);
    void createTexDescriptors();   // set-2 sampler layout + set + default write
    void createBuffers();
    void createDescriptors();
    void uploadEmitterParams(uint32_t frameIndex);
};
