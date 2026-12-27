#include "legacy_specular_contract.h"
#pragma once
#include "shadow_owner_state.h"

#include "vk_context.h"
#include "renderer_types.h"
#include "skin_pos16_gpu.h"
#include "skin_vertex_gpu.h"
#include "handle_pool.h"
#include "host_atlas.h"   // Session-42 TAM Warm-tier S2: parallel HOST_VISIBLE atlas
#include "pbr_sampler_policy.h"
#include "sparse_atlas.h"

// M1b-1: GPU BC7 encoder (defined in bc7_encoder.h). Forward-declared here; the
// .cpp includes the full header. Wired in by VulkanEngine::init via setBC7Encoder.
class BC7Encoder;
struct BC7EncodeItem;

#include <vector>
#include <map>
#include <utility>
#include <array>
#include <mutex>
#include <atomic>
#include <memory>
#include <unordered_map>
#include <cstdint>
#include <mutex>

class ResourceManager {
    friend struct AtlasGrowTest;
public:
    // Double-buffered SSBO frame tracking (matches MAX_FRAMES_IN_FLIGHT)
    static constexpr int FRAMES_IN_FLIGHT = kEngineFramesInFlight;  // SHARED-CLOCK alias
    void setCurrentFrame(int frame) { _currentFrame = frame; }
    // [SKIPTEX] true while the caller frame in progress was SKIPPED by prepareFrame() (depth 2: minimized /
    // surface lost / swapchain rebuild pending). Such a frame waited no fence, ran no cleanupStagingBuffers()
    // and did not select a slot here, so createTextureBatch refuses to start a batch on it. PIN_RENDER: written
    // by prepareFrame() and read by createTextureBatch(), both on the render thread.
    void setCallerFrameSkipped(bool v) { _callerFrameSkipped = v; }

    // M1b-1: wire in the GPU BC7 encoder (owned by VulkanEngine). When non-null
    // AND ready(), createTextureBatch routes eligible items through BC7; when null,
    // the texture path is unchanged RGBA. Set once at engine init.
    void setBC7Encoder(BC7Encoder* e) { _bc7Encoder = e; }

    void init(VulkanContext* ctx);
    void cleanup();

    // Descriptor set layouts (needed by pipeline creation)
    VkDescriptorSetLayout sceneDescSetLayout() const { return _sceneDescSetLayout; }
    const std::vector<VkDescriptorSetLayoutBinding>& sceneDescriptorBindings() const { return _sceneDescriptorBindings; }
    VkDescriptorSetLayout materialDescSetLayout() const { return _materialDescSetLayout; }

    // Descriptor pool (shared, needed by scene/lighting descriptor set alloc)
    VkDescriptorPool descriptorPool() const { return _descriptorPool; }
    uint64_t reflectionRevision() const { return _reflectionRevision.load(std::memory_order_acquire); }
    uint64_t shadowResourceRevision() const { return _shadowResourceRevision.load(std::memory_order_acquire); }

    // Scene UBO (buffer + mapped pointer for VulkanEngine::updateSceneUBO)
    VkBuffer sceneUBO() const { return _sceneUBO[_currentFrame]; }
    void* sceneUBOMapped() const { return _sceneUBOMapped[_currentFrame]; }

    // P3: Light SSBO (buffer + mapped pointer for multi-light support)
    VkBuffer lightSSBO() const { return _lightSSBO[_currentFrame]; }
    void* lightSSBOMapped() const { return _lightSSBOMapped[_currentFrame]; }
    VkDeviceSize lightSSBOSize() const { return sizeof(LightBufferData); }

    // P4: Transform SSBO (model matrices indexed by gl_InstanceIndex)
    VkBuffer transformSSBO() const { return _transformSSBO[_currentFrame]; }
    void* transformSSBOMapped() const { return _transformSSBOMapped[_currentFrame]; }
    VkDeviceSize transformSSBOSize() const { return sizeof(TransformBufferData); }
#ifdef JOINT_NATIVE_RECORDER
    VkBuffer jointTransformSource(int f) const { return _ssboDeviceLocal ? _transformSSBOStaging[f] : _transformSSBO[f]; }
    VkBuffer jointTransformDestination(int f) const { return _transformSSBO[f]; }
    bool jointTransformStaged() const { return _ssboDeviceLocal; }
#endif

    // P4b: Indirect command buffer
    VkBuffer indirectBuffer() const { return _indirectBuffer[_currentFrame]; }
    void* indirectBufferMapped() const { return _indirectBufferMapped[_currentFrame]; }

    // P5b: Joint palette SSBO (skinning matrices). Allocation is MODE-SIZED
    // (2026-06-11): 128k joints (8MB) under the GPU skin split (one deduped
    // palette per avatar — measured 8.4k joints at a 53-av club) vs the
    // legacy 1M (64MB) for per-(mesh,avatar) baked palettes. Descriptor
    // ranges and the engine overflow check must use these, not the struct.
    VkBuffer jointSSBO() const { return _jointSSBO[_currentFrame]; }
    void* jointSSBOMapped() const { return _jointSSBOMapped[_currentFrame]; }
    VkDeviceSize jointSSBOAllocSize() const;
    VkDeviceSize jointSSBOSize() const { return jointSSBOAllocSize(); }
    uint32_t jointCapacity() const { return static_cast<uint32_t>(jointSSBOAllocSize() / (16 * sizeof(float))); }

    // Joint offset SSBO (maps transform index → joint palette offset)
    VkBuffer jointOffsetSSBO() const { return _jointOffsetSSBO[_currentFrame]; }
    void* jointOffsetSSBOMapped() const { return _jointOffsetSSBOMapped[_currentFrame]; }
    VkDeviceSize jointOffsetSSBOSize() const { return sizeof(JointOffsetBufferData); }

    // v2 Phase 2A.2: Per-draw mesh-UUID-hash SSBO (uint per gl_InstanceIndex)
    VkBuffer uuidHashSSBO() const { return _uuidHashSSBO[_currentFrame]; }
    void* uuidHashSSBOMapped() const { return _uuidHashSSBOMapped[_currentFrame]; }
    VkDeviceSize uuidHashSSBOSize() const { return sizeof(UuidHashBufferData); }

    // [SKMERGE-XMAT] per-draw material-table index (binding 13, uuidHash clone)
    // + material-record table (binding 14). Staged like the other skinned SSBOs.
    VkBuffer matIndexSSBO() const { return _matIndexSSBO[_currentFrame]; }
    void* matIndexSSBOMapped() const { return _matIndexSSBOMapped[_currentFrame]; }
    VkDeviceSize matIndexSSBOSize() const { return sizeof(MatIndexBufferData); }
    VkBuffer matTableSSBO() const { return _matTableSSBO[_currentFrame]; }
    void* matTableSSBOMapped() const { return _matTableSSBOMapped[_currentFrame]; }
    VkDeviceSize matTableSSBOSize() const { return sizeof(MatTableBufferData); }
    // Pack the CPU MaterialParams into the 160-byte GPU record - THE single
    // definition (createMaterial/updateMaterial byte-parity + the xmat table
    // fill + the xmat oracle's expected-record recompute all call this).
    static void packMaterialUBOData(const MaterialParams& params, MaterialUBOData& out);

    // OPENGIRL_GPU_SKIN_SPLIT: per-mesh invBind palette SSBO (binding 10).
    // 2026-07-02 PERSISTENT POOL: under split this is now ONE long-lived
    // DEVICE_LOCAL pool + ONE full-size staging mirror (was FIF-indexed
    // per-frame arenas re-uploaded whole every frame + carry-memcpy'd on
    // cache-hit frames). invBind content is immutable per mesh, so entries
    // upload once (append-only until vk_engine, which owns the resident map, empties it: emptyInvBindPoolIfDue).
    // invBind capacity is PER-MESH, not per-avatar: every distinct rigged
    // mesh contributes 159 mat4s. History: 128k overflowed at ~800 meshes
    // (2026-06-11 "giant mutation"); 512k (32MB ≈ 3,300 meshes) overflowed at
    // TestVenue (722k joints demanded = the white-mass class, 2026-07-02). Now
    // 128MB default (~13,100 meshes, session-cumulative under the persistent
    // pool), OPENGIRL_INVBIND_POOL_MB overrides.
    VkBuffer invBindSSBO() const { return _invBindPool != VK_NULL_HANDLE ? _invBindPool : _invBindSSBO[_currentFrame]; }
    void* invBindSSBOMapped() const { return _invBindPoolStagingMapped ? _invBindPoolStagingMapped : _invBindSSBOMapped[_currentFrame]; }
    VkDeviceSize invBindSSBOSize() const;
    static VkDeviceSize invBindSSBOAllocSizeImpl();
    uint32_t invBindCapacity() const { return static_cast<uint32_t>(invBindSSBOSize() / (16 * sizeof(float))); }
    // per-draw invBind offset SSBO (binding 11)
    VkBuffer invBindOffsetSSBO() const { return _invBindOffsetSSBO[_currentFrame]; }
    void* invBindOffsetSSBOMapped() const { return _invBindOffsetSSBOMapped[_currentFrame]; }
    VkDeviceSize invBindOffsetSSBOSize() const { return sizeof(InvBindOffsetBufferData); }

    // 60-FPS arc: record the per-frame staging→device copies for the skinned
    // SSBOs (transform/joint/jointOffset/uuidHash) into the frame command
    // buffer, sized to the LIVE counts, followed by one transfer→vertex-shader
    // barrier. No-op when OPENGIRL_SSBO_DEVICE_LOCAL=0 (legacy direct-read).
    // invBindAppends: NEW persistent-pool entries this frame ((jointOffset,
    // jointCount) pairs) — copied staging→pool at identical offsets; steady
    // state is empty (nullptr ok).
    // jointUploadRanges (OPENGIRL_PAL_SPARSE_PUSH): when non-null, upload ONLY
    // these ((jointOffset, jointCount) in joints) dirty ranges staging→device at
    // identical offsets (persistent-slot sparse push), instead of the full
    // [0, jointCount) copy. nullptr = legacy full copy (byte-identical).
    // xmatTableCount ([SKMERGE-XMAT]): live material-record count — uploads the
    // matIndex range [0,transformCount) + matTable range [0,xmatTableCount).
    // 0 = xmat off, no copies (byte-identical to the pre-xmat upload).
    void recordSkinnedSSBOUpload(VkCommandBuffer cmd, int frame,
                                 uint32_t jointCount, uint32_t transformCount,
                                 uint32_t invBindCount,
                                 const std::vector<std::pair<uint32_t, uint32_t>>* invBindAppends = nullptr,
                                 const std::vector<std::pair<uint32_t, uint32_t>>* jointUploadRanges = nullptr,
                                 bool s2gAuthWriters = false,
                                 uint32_t xmatTableCount = 0);

    // v2 Phase 2A.4: hover-pixel atomic counter for verification harness.
    // Single 4-byte uint32_t, host-visible-coherent. NOT FIF-indexed — harness
    // ensures phase-transition reads happen after the in-flight composite passes
    // have completed by waiting `phaseLength + FRAMES_IN_FLIGHT` engine frames
    // (FIF settle delay) before reading the mapped pointer. Correct-by-construction
    // for FRAMES_IN_FLIGHT=2: by the time the harness reads, all prior phase
    // submissions have presented and the GPU writes are visible to the host
    // through HOST_COHERENT memory.
    VkBuffer hoverPixelCounterSSBO() const { return _hoverPixelCounterSSBO; }
    void* hoverPixelCounterMapped() const { return _hoverPixelCounterMapped; }
    VkDeviceSize hoverPixelCounterSize() const { return sizeof(uint32_t); }

    // 2026-09-13: whole-avatar hover set. 4 header words + 1024 mesh hashes,
    // host-visible-coherent and persistently mapped, written straight from the
    // render thread on the frames where the hovered thing changes. NOT FIF-indexed
    // for the same reason the counter above is not: the content is cosmetic (which
    // pixels get a gold edge), so a write landing between a frame's submit and its
    // composite can at worst show one frame of the previous set.
    struct HoverSetData {
        uint32_t count;              // members present, 0..kHoverSetMax
        uint32_t pad0, pad1, pad2;
        uint32_t hashes[1024];
    };
    static constexpr uint32_t kHoverSetMax = 1024u;
    VkBuffer hoverSetSSBO() const { return _hoverSetSSBO; }
    void* hoverSetMapped() const { return _hoverSetMapped; }
    VkDeviceSize hoverSetSize() const { return sizeof(HoverSetData); }

    // Per-frame buffer accessors for descriptor set init (need ALL frames' buffers)
    VkBuffer sceneUBOForFrame(int f) const { return _sceneUBO[f]; }
    VkBuffer lightSSBOForFrame(int f) const { return _lightSSBO[f]; }
    VkBuffer transformSSBOForFrame(int f) const { return _transformSSBO[f]; }
    void* transformSSBOMappedForFrame(int f) const { return _transformSSBOMapped[f]; }
    VkBuffer jointSSBOForFrame(int f) const { return _jointSSBO[f]; }
    void* jointSSBOMappedForFrame(int f) const { return _jointSSBOMapped[f]; }
    VkBuffer jointOffsetSSBOForFrame(int f) const { return _jointOffsetSSBO[f]; }
    void* jointOffsetSSBOMappedForFrame(int f) const { return _jointOffsetSSBOMapped[f]; }
    VkBuffer uuidHashSSBOForFrame(int f) const { return _uuidHashSSBO[f]; }
    void* uuidHashSSBOMappedForFrame(int f) const { return _uuidHashSSBOMapped[f]; }
    VkBuffer matIndexSSBOForFrame(int f) const { return _matIndexSSBO[f]; }
    void* matIndexSSBOMappedForFrame(int f) const { return _matIndexSSBOMapped[f]; }
    VkBuffer matTableSSBOForFrame(int f) const { return _matTableSSBO[f]; }
    void* matTableSSBOMappedForFrame(int f) const { return _matTableSSBOMapped[f]; }
    // S2g-ES.2 precondition: true iff the skinned SSBOs are in the DEVICE_LOCAL + per-frame
    // staged-upload mode (OPENGIRL_SSBO_DEVICE_LOCAL!=0). The authoritative flip REQUIRES
    // it — under legacy host-visible direct-read mode recordSkinnedSSBOUpload early-returns
    // (no compute->vertex barrier is recorded) and _jointSSBO carries no TRANSFER_SRC (the
    // oracle device->host readback would be a valid-usage violation). VulkanEngine folds
    // this into s2gAuthUsable so the flip cleanly stays CPU-authoritative in legacy mode.
    bool ssboStagedDeviceLocal() const { return _ssboDeviceLocal; }
    // OPENGIRL_GPU_SKIN_SPLIT (binding 10/11). Persistent pool: every frame's
    // descriptor points at the SAME pool buffer (content immutable, offsets
    // append-only ⇒ FIF-safe without per-frame copies).
    VkBuffer invBindSSBOForFrame(int f) const { return _invBindPool != VK_NULL_HANDLE ? _invBindPool : _invBindSSBO[f]; }
    void* invBindSSBOMappedForFrame(int f) const { return _invBindPoolStagingMapped ? _invBindPoolStagingMapped : _invBindSSBOMapped[f]; }
    VkBuffer invBindOffsetSSBOForFrame(int f) const { return _invBindOffsetSSBO[f]; }
    void* invBindOffsetSSBOMappedForFrame(int f) const { return _invBindOffsetSSBOMapped[f]; }

    // Default views for material descriptor writing
    VkImageView defaultWhiteView() const { return _defaultWhiteView; }
    VkImageView defaultNormalView() const { return _defaultNormalView; }
    VkImageView defaultDataNormalView() const { return _defaultDataNormalView; }
    VkImageView defaultMRView() const { return _defaultMRView; }
    VkImageView defaultCubemapView() const { return _defaultCubemapView; }
    VkImageView defaultBRDFView() const { return _defaultBRDFView; }
    VkSampler defaultSampler() const { return _defaultSampler; }
    VkSampler pbrSampler(uint8_t code) const {
        return code < PBR_SAMPLER_CODE_COUNT && _pbrSamplers[code] != VK_NULL_HANDLE
            ? _pbrSamplers[code] : _defaultSampler;
    }

    // Phase B: monotonic count of atlas-full events (vertex + index combined).
    // Haskell mesh-cache compares this to its last-seen value each frame; on
    // increase, runs LRU eviction to release oldest CEReady entries.
    uint64_t atlasFullCount() const {
        return _vertexAtlas.fullCount.load(std::memory_order_relaxed)
             + _indexAtlas.fullCount.load(std::memory_order_relaxed);
    }

    // Session-30 V1 atlas eviction telemetry (preemptive high-water mark).
    // Per-atlas snapshot of live-byte usage + largest contiguous free region.
    // Read once per render frame from Haskell preemptive eviction trigger.
    // O(freeList.size()) under each atlas's mutex; <0.1 ms/frame at FSI density.
    struct AtlasUsageStats {
        uint32_t vertexUsedBytes;
        uint32_t vertexCapacity;
        uint32_t indexUsedBytes;
        uint32_t indexCapacity;
        uint32_t vertexLargestFreeContiguous;
        uint32_t indexLargestFreeContiguous;
        // 2026-06-16 TP-regression hardening (adversarial-review fix #3). The
        // LargestFreeContiguous fields above are a per-zone MAX — dominated by the
        // empty HUGE building reservoir, so they CANNOT see a saturated SMALL/MED
        // (avatar/index) zone. These two fields are the MIN largest-contiguous-hole
        // across the size-appropriate SMALL+MED zones (1 = starved, that zone's
        // biggest hole is below a small-mesh slot; 0 = not starved). They let the
        // Haskell eviction trigger fire to reclaim small-zone space on a WARM/post-TP
        // atlas BEFORE the allocator has to spill small meshes into the building
        // reservoir, complementing the C++-side HUGE floor (the cold-load defense).
        uint32_t vertexSmallZoneStarved;
        uint32_t indexSmallZoneStarved;
    };
    AtlasUsageStats getAtlasUsageStats();
    /* [ATLAS-P0 lane M 10-03] quarantine placeholder bytes per atlas (the bytes getAtlasUsageStats counts as USED that are
     * on their way back to the driver), each read under its atlas mutex. For the bound-relative pressure bridge only. */
    void atlasQuarantinedPair(uint64_t& vertexQ, uint64_t& indexQ);
    void growAtlasIfNeeded(uint64_t frame); // PIN_RENDER, append committed capacity before new work
    // [ATLAS-SHRINK] (2026-09-13). Same thread and cadence as growAtlasIfNeeded. While
    // the texture governor is shedding (atlasShedRequest) and an atlas would still be
    // >= 25% free AFTERWARDS, carve one fully-free sparse chunk out of the allocator
    // as a placeholder (tick N) and release its device memory (tick N+1). Released
    // chunks are the FIRST thing growAtlasIfNeeded recommits when the atlas fills
    // again, before any new append. Hysteresis vs the grow gate: grow arms at
    // used >= 80% of allocatable, shrink stops at 75% (the placeholder counts as
    // used), plus a recommit cooldown -- so the two cannot alternate on one reading.
    void shrinkAtlasIfNeeded(uint64_t frame);
    // Cross-thread signal from the texture governor (render thread) to the atlas
    // tick (engine thread): shedding state + how many MB it wants back. Atomics only.
    void atlasShedRequest(bool shedding, float shedMB) {
        _atlasShedding.store(shedding, std::memory_order_relaxed);
        _atlasShedMB.store(shedMB > 0.0f ? static_cast<uint32_t>(shedMB) : 0u, std::memory_order_relaxed);
    }
    /* [ATLAS-P2b lane M 10-03] witness only: the current request was armed by TEXTURE DEMAND (governor latch armed by
     * admission demand, used still <= target). Render thread writes, engine lane reads; an atomic, no lock. */
    void atlasShedDemand(bool byDemand) { _atlasShedByDemand.store(byDemand, std::memory_order_relaxed); }
    /* [ATLAS-1b(b) lane M 10-03] load state for the unbind hold: assets in flight (with hysteresis, computed by the
     * bridge) and the governor's used > budget. Render thread writes, engine lane reads; atomics, no lock. */
    void atlasLoadState(bool assetsLoading, bool overBudget) {
        _atlasAssetsLoading.store(assetsLoading, std::memory_order_relaxed);
        _atlasOverBudget.store(overBudget, std::memory_order_relaxed);
    }
    /* [IDXKEEP lane-CLOUD 10-25] the governor's used / budget (MB, packed so the pair is read together; 0 = no reading)
     * and target (witness only), for the Index pool's load keep. Render thread writes, engine lane reads; no lock. */
    void atlasGovUsedBudget(bool valid, float usedMB, float budgetMB, float targetMB) {
        const uint64_t u = (valid && usedMB > 0.0f) ? static_cast<uint64_t>(usedMB) : 0u;
        const uint64_t b = (valid && budgetMB > 0.0f) ? static_cast<uint64_t>(budgetMB) : 0u;
        _atlasGovUsedBudget.store((u << 32) | (b & 0xFFFFFFFFull), std::memory_order_relaxed);
        _atlasGovTargetMB.store((valid && targetMB > 0.0f) ? static_cast<uint32_t>(targetMB) : 0u, std::memory_order_relaxed);
    }
    // [M6g lane M] the decimator's residency policy reads the same signal: while the governor is over its VRAM target
    // the anti-thrash bars on off-frustum sheds yield (owner rule: never over budget; shed off-frustum first).
    bool atlasShedding() const { return _atlasShedding.load(std::memory_order_relaxed); }
    // Device bytes the sparse atlases actually hold (resident chunks), for the
    // [POOL-SPLIT] / governor split. Falls back to capacity for a non-sparse atlas.
    float atlasResidentMB() const;
    // [GOV-DRIFT] (FIX12 Amendment 2 item 3b) what the driver bills both atlases (SparseAtlasStorage::allocatedBytes,
    // Binding chunks included; capacity for a non-sparse atlas). No chunk walk: one atomic load per atlas.
    float atlasAllocatedMB() const;
    // ROUND 3: hold shrink/recommit off for `ticks` shrink ticks (TextureClearAll).
    void atlasQuiesce(uint32_t ticks) { _atlasQuiesceTicks.store(ticks, std::memory_order_relaxed); }

    // ---- ROUND 5 [ATLAS-COMPACT] render-thread handshake -------------------------
    // PIN_RENDER. mesh_cache owns the live-mesh registry, so the walk that decides
    // WHICH handles sit in the target chunk has to happen there; the engine tick
    // publishes the window and consumes the result. Take returns false unless a
    // window is published and untaken. `which` is 0=vertex, 1=index.
    bool atlasCompactTake(uint32_t which, uint32_t& lo, uint32_t& hi, uint32_t& budgetBytes);
    void atlasCompactDone(uint32_t which, uint32_t enqueued, uint64_t enqueuedBytes);
    static bool atlasCompactIsEnabled();
    void keepLastPoolBlock(bool keep) { _keepLastPoolBlock.store(keep, std::memory_order_relaxed); }

    // ---- [VRAM-GOV] texture residency queries (render thread) ---------------------
    // What the driver is actually billed for per texture: the image-pool
    // sub-allocation size (vkGetImageMemoryRequirements -- BC7 + mips, NOT the
    // width*height*4 "claimed" figure), the pool block it lives in, and its mip shape.
    struct TextureResidencyInfo {
        bool     valid  = false;
        bool     bc7    = false;
        int32_t  block  = -1;      // image-pool block index (-1 = individually allocated)
        uint32_t width  = 0, height = 0, mipLevels = 0;
        uint64_t bytes  = 0;       // imagePoolSize (or 0 when individually allocated)
        uint64_t govDrawnStamp = 0;   // [GOV-DRAWN-STAMP] InternalTexture::govDrawnStamp (0 = never)
        uint64_t govSkinDrawnStamp = 0;   // [GOV-SKIN-STAMP] InternalTexture::govSkinDrawnStamp (0 = never)
    };
    void textureResidencyInfo(const TextureHandle* handles, uint32_t count,
                              TextureResidencyInfo* out) const;
    // [GOV-DRAWN-STAMP] rung S: default ON, opt-out OPENGIRL_GOV_DRAWN_STAMP=0 (read once; prints its mode once).
    static bool govDrawnStampEnabled();
    // [GOV-SKIN-STAMP] A1: default ON, opt-out OPENGIRL_GOV_SKIN_STAMP=0 (read once; prints its mode once). Only
    // consulted when govDrawnStampEnabled(): OPENGIRL_GOV_DRAWN_STAMP=0 turns both drawn stamps off.
    static bool govSkinStampEnabled();
    // Engine body only: stamp every texture slot of material `m` with `stamp` (= engine frame + 1), once per
    // material per frame. Returns the number of texture slots stamped (0 when already stamped this frame).
    // skinned = false: the static drawn stamp (rung S); true: the separate skinned drawn stamp (A1), with its own
    // per-material dedupe, so the two walks never mask each other.
    uint32_t govStampMaterialTextures(MaterialHandle m, uint64_t stamp, bool skinned = false);
    // One image-pool block's capacity / live bytes / live sub-allocation count.
    bool imagePoolBlockInfo(int32_t block, uint64_t& capacity, uint64_t& liveBytes,
                            uint32_t& refCount) const;
    // Admission dry run: which of these sizes (in order) land in existing pool slack.
    uint32_t imagePoolPlanFit(const uint64_t* sizes, uint32_t count, uint8_t* fits) const;
    // [VRAM-GOV] round 4: mark / unmark a block as draining (render thread).
    void setImagePoolDraining(int32_t block, bool draining);
    // [VRAM-GOV] stage-1/3 "lower mip tier" (TAM downgrade without a re-decode): a
    // NEW image holding mips [drop, n) of `src`, copied GPU-side in this frame's
    // command buffer (recordPendingMipDrops), same format/usage, pool-allocated with
    // `avoidBlock` skipped so a block being emptied is not refilled. Returns the new
    // handle (view created, content lands with this frame's upload copies -- the same
    // guarantee a fresh upload gets) or INVALID_TEXTURE when it cannot (drop leaves <1
    // mip, format lacks TRANSFER_SRC, pool full). The caller rebinds materials and
    // defer-destroys `src` exactly as the REPLACE upload path does.
    // avoidBlock = IMAGE_POOL_NO_MINT (lane M 10-05): skip no block, but NEVER mint a new pool block -- the copy lands in
    // existing slack or the call returns INVALID_TEXTURE (the governor's shed then moves on to an eviction, which frees).
    // A mip-drop that mints a 64 MB block while the device is over target RAISES the driver figure it exists to lower:
    // rsF2 (restack gate P, BoxName 10-05) grew texCommit 1216 -> 1408 MB, one block per shed pass, and crossed the budget.
    static constexpr int32_t IMAGE_POOL_NO_MINT = -2;
    TextureHandle downgradeTextureMips(TextureHandle src, uint32_t drop, int32_t avoidBlock);
    void recordPendingMipDrops(VkCommandBuffer cmd);   // engine thread, before the draws
    size_t pendingMipDropCount() const { return _pendingMipDrops.size(); }

    // Atlas compaction (TP-chain residency arc, 2026-06-11): classify a
    // BufferHandle as a live DEVICE-atlas suballoc. Returns true + fills
    // outWhich (0 = vertex atlas, 1 = index atlas) / outOffset / outSize when
    // the handle is a suballoc of one of the two DEVICE_LOCAL atlases. False
    // for invalid handles, the atlas handles themselves, individual buffers,
    // and HOST-atlas (Warm-tier) suballocs. Identification mirrors
    // destroyBuffer's VkBuffer-pointer compare. Render thread only.
    bool getDeviceAtlasSuballocInfo(BufferHandle handle, uint32_t& outWhich,
                                    uint32_t& outOffset, uint32_t& outSize);

    // Atlas carve (2026-07-01, demand-driven compaction redesign — see
    // mesh_cache_run_atlas_compaction_impl). Consume-and-clear the largest
    // failed NORMAL-region suballoc size since the last consume (0 = none).
    // which: 0 = vertex atlas, 1 = index atlas.
    uint32_t atlasConsumeFailedDemand(uint32_t which);
    // TTL'd spill guard maintained by the carve pass (see AtlasBuffer::
    // carveGuardBytes). 0 clears.
    void atlasSetCarveGuard(uint32_t which, uint32_t bytes);
    // Snapshot every free region of the NORMAL region (per-zone freeList
    // entries + each zone's bump tail) plus the 4 zone [base, ceiling) bounds.
    // Returns the TOTAL region count — when it exceeds cap, only cap entries
    // were written and the caller must treat the snapshot as truncated.
    uint32_t atlasSnapshotFreeRegions(uint32_t which, uint32_t* outOffsets,
                                      uint32_t* outSizes, uint32_t cap,
                                      uint32_t* outZoneBases,
                                      uint32_t* outZoneCeilings);

    // Largest allocatable contiguous free run, for the leading (gauge-crossing)
    // carve trigger. Same accounting as the [Atlas] FULL line's maxContig.
    // Returns maxContig bytes; optional outs report the cumulative FULL count
    // (so the trigger can be timed AGAINST it — the arc's pre-registered
    // falsifier), total free bytes and free-region count.
    uint32_t atlasGauge(uint32_t which, uint64_t* outFullCt = nullptr,
                        uint64_t* outFreeTotal = nullptr,
                        uint32_t* outRegions = nullptr);

    // ATLAS RELOCATION (2026-07-25 contiguity arc) --------------------------
    // Queue a live DEVICE-atlas suballoc to be MOVED to a different slot in the
    // same atlas. This is real compaction: the geometry survives, unlike the
    // carve's demote-to-manufacture-a-hole (which costs a refetch per byte).
    //
    // The BufferHandle is DELIBERATELY unchanged — only InternalBuffer::
    // atlasOffset moves. Consumers derive position from it (vk_engine.cpp:
    // vertexOffset = firstVertex + atlasOffset/52, firstIndex += atlasOffset/elemSize),
    // but since [JSSBO-CD] (2026-10-13) IndirectGroups are NOT rebuilt every frame:
    // updateJointSSBO replays a previous frame's groups (bind offsets, vertexOffset)
    // while bufferLayoutGen() is unchanged. The move is picked up ONLY because the
    // relocation commit calls bumpBufferLayoutGen() after writing atlasOffset
    // (resource_manager.cpp, processPendingRelocations). RULE: any in-place change
    // to a LIVE handle's addressing (buffer, atlasOffset, isAtlasSuballoc,
    // position16) must call bumpBufferLayoutGen(); without it a replayed group
    // keeps the old address. With the bump there is still no handle churn, no
    // descriptor churn, and no Haskell invalidation. Keeping
    // the handle also keeps draw_builder's gate 2b quiet: that gate skips a draw
    // when the skinned registry's COPY of vb/ib disagrees with the live handle's
    // — which is precisely the "an atlas defrag can mint NEW vb/ib inside the
    // same handle" case it was written for. We never mint, so nothing blinks.
    //
    // Safe to call for a VISIBLE mesh — that is the whole point. Eviction cannot
    // touch a drawn mesh (the data would vanish); relocation can, because the
    // data is preserved and the offset updates before the next draw is built.
    //
    // Enqueue is thread-safe (own mutex); the carve calls it after releasing
    // g_live_mesh_mutex. Execution is render-thread, in processPendingAtlasCopies.
    //
    // The queue holds HANDLES, and the commit phase re-resolves each one and
    // checks (isAtlasSuballoc, atlasOffset, atlas VkBuffer) before writing. That
    // triple is a reliable identity test for one specific reason: the OLD slot is
    // not freed until commit, so no other allocation can be sitting at that
    // offset. Freeing early would break the test, not just leak.
    // avoidStart/avoidEnd (when avoidEnd > avoidStart) reject a destination that
    // lands inside that byte range. Required when the caller is vacating a
    // window: the window is a run of {free ∪ live}, so without this the
    // allocator can hand back a hole INSIDE the window being cleared and the
    // move nets zero contiguity. Best-fit (default-ON) normally picks a snug
    // hole elsewhere, which is exactly the fragmentation-consuming choice; this
    // just makes the degenerate case impossible instead of unlikely.
    void     atlasEnqueueRelocate(BufferHandle handle,
                                  uint32_t avoidStart = 0, uint32_t avoidEnd = 0);
    // Render-thread only. Executes queued relocations on a single-time command
    // buffer; endSingleTimeCommands submits AND vkQueueWaitIdles, so when it
    // returns the GPU is idle and the vacated slot can be freed immediately —
    // there is no frames-in-flight window to get wrong. Returns moves committed.
    uint32_t processPendingRelocations();
    // Consecutive no-staging frames a queued relocation batch waits for a natural
    // flush before it may mint one of its own (2026-08-01 scheduling fix).
    static uint32_t atlasRelocStandaloneAfter();
    // OPENGIRL_ATLAS_RELOCATE=0 opts out. The selector queries this so the
    // opt-out restores the byte-identical pre-2026-07-25 demote behaviour — a
    // proper NEGCTL arm for the A/B, not just a disabled feature.
    static bool atlasRelocateIsEnabled();

    // Resource CRUD
    BufferHandle   createBuffer(BufferType type, uint32_t size, const void* data);
    // VQUANT: `fill`, when given, writes the `size` upload bytes in place of memcpy(data).
    // It runs once, on the upload destination (staging / host atlas / bump pool).
    struct BufferFill { void (*write)(void* dst, const void* ctx, uint32_t size); const void* ctx; };
    BufferHandle   createBufferFilled(BufferType type, uint32_t size, const void* data, const BufferFill* fill);
    void           destroyBuffer(BufferHandle handle);
    bool pinShadowBuffer(BufferHandle handle);
    void unpinShadowBuffer(BufferHandle handle);

    // Session-42 TAM Warm-tier S3.5: tier-transition slot allocator. Allocates
    // a suballoc slot in the device atlas (useHostAtlas=false) or host atlas
    // (useHostAtlas=true), returning a fresh BufferHandle that references the
    // chosen atlas via an InternalBuffer entry. Does NOT upload data — caller
    // (VulkanEngine::tierProcessTransitions, on render thread) records
    // vkCmdCopyBuffer to populate it. Returns INVALID_BUFFER on full / overcap /
    // pool-exhausted. tierProcessTransitions records the copy into the new slot;
    // once its fence passes, mesh_cache_drain_pending_tier_finalize_impl points the
    // mesh's draw handle at the NEW BufferHandle (a handle swap, not an in-place
    // InternalBuffer field swap) and FIF-defers free of the old slot via
    // destroyBuffer (extended in S3.5 to release host-atlas slots back to
    // hostAtlasFree as well as the existing device-atlas atlasFree path), which
    // bumps bufferLayoutGen(). Do NOT rewrite a live handle's InternalBuffer
    // addressing in place instead: under [JSSBO-CD] any in-place change to a live
    // handle's addressing (buffer, atlasOffset, isAtlasSuballoc, position16) must
    // call bumpBufferLayoutGen(), or replayed IndirectGroups keep the old address.
    BufferHandle   allocAtlasSlotForTier(BufferType type, uint32_t size, bool useHostAtlas);

    TextureHandle  createTexture(uint32_t width, uint32_t height, const void* rgbaPixels,
                                 VkFormat format = VK_FORMAT_R8G8B8A8_SRGB, const void* linearPixels = nullptr);
    TextureHandle  createTextureEx(uint32_t width, uint32_t height,
                                   const void* pixels, uint32_t components, bool flipY);
    void           destroyTexture(TextureHandle handle, bool gpuIdle = false);
    bool pinShadowTexture(TextureHandle handle);
    void unpinShadowTexture(TextureHandle handle);

    // Batched texture upload (reduces 3N GPU stalls to 1 per batch)
    struct TextureBatchItem {
        uint32_t width, height;
        const void* rgbaPixels;  // caller-owned color RGBA
        const uint8_t* roleUUID=nullptr; // borrowed only across creation; copied into resource
        bool dataCompanion = true; // 1176 explicit caller demand; legacy APIs remain paired
        // RICH2 MAT1: only the numeric role is demanded (authored normal/specular, PBR
        // data maps). ONE UNORM image from the undilated pixels; dataCompanion ignored.
        bool numericOnly = false;
        bool allSizes = false;     // every smaller copy down to one point: such an item is never packed
        const void* linearPixels = nullptr; // optional undilated numeric RGBA; null means identical
        /* TAM T2 (bake decoded-cache): PRE-ENCODED BC7 BLOCKS instead of RGBA.
         * When bc7Blocks != nullptr this item skips the GPU encode entirely --
         * the blocks are staged and copied straight to the image. rgbaPixels is
         * then ignored, `width`/`height` are still the mip0 TEXEL extent, and
         * bc7MipLevels MUST equal the mip count the blocks were encoded for
         * (the copy pass derives per-mip offsets from the same arithmetic, so a
         * disagreement is a corruption bug -- tam::blockBytesForMipChain is the
         * single formula both sides use). */
        const void* bc7Blocks   = nullptr;  // caller-owned, 16 bytes/block, mips packed densely
        uint32_t    bc7BlockBytes = 0;
        uint32_t    bc7MipLevels  = 0;
        /* TAM T2 WRITE TEE: non-null marks this item as a BAKE, i.e. a member of
         * the CPU-decode class this tier exists for. The tee is scoped to bakes
         * deliberately -- every other class already decodes on the GPU and would
         * pay disk for nothing. Points at 16 caller-owned bytes that must outlive
         * the createTextureBatch call (they are copied into the readback entry). */
        const uint8_t* bakeUuid  = nullptr;
        int32_t     bakeDiscardLevel = 0;
    };
    std::vector<TextureHandle> createTextureBatch(const TextureBatchItem* items, uint32_t count);

    struct TextureExBatchItem {
        uint32_t width, height, components;
        const void* pixels;
        bool flipY;
        // off-thread texconv: pixels already RGBA+dilated on the decode worker;
        // createTextureExBatch then skips the per-pixel convert + dilateRGBA.
        bool preConverted = false;
        const uint8_t* roleUUID=nullptr; // borrowed only across creation; copied into resource
        bool dataCompanion = true; // 1176 explicit caller demand; legacy APIs remain paired
        bool numericOnly = false;  // RICH2 MAT1: see TextureBatchItem::numericOnly
        bool allSizes = false;     // see TextureBatchItem::allSizes
        const void* linearPixels = nullptr;
        /* TAM T2: pass-through to TextureBatchItem. When set, createTextureExBatch
         * does NO conversion and NO dilation (there are no pixels to convert --
         * the payload is already compressed blocks). */
        const void* bc7Blocks     = nullptr;
        uint32_t    bc7BlockBytes = 0;
        uint32_t    bc7MipLevels  = 0;
        const uint8_t* bakeUuid   = nullptr;   // non-null ⇒ BAKE, tee its encoded blocks
        int32_t     bakeDiscardLevel = 0;
    };
    std::vector<TextureHandle> createTextureExBatch(const TextureExBatchItem* items, uint32_t count);

    // off-thread texconv: the per-pixel RGBA conversion (components 1/2/3/4 -> RGBA,
    // NO Y-flip) + dilateRGBA that createTextureExBatch used to run on the render
    // thread, factored out so the decode workers can run it (TextureManager::
    // queueUpload). Pure CPU, no Vulkan, no shared state -> worker-thread safe.
    static void convertAndDilateToRGBA(const uint8_t* data, uint32_t width, uint32_t height,
                                       uint32_t components, std::vector<uint8_t>& outRGBA,
                                       std::vector<uint8_t>* outLinear = nullptr);

    // Synchronous batch texture creation — ONE command buffer + ONE vkQueueWaitIdle
    // for all textures. Used for font textures that can't use the deferred path.
    std::vector<TextureHandle> createTextureBatchSync(const TextureBatchItem* items, uint32_t count);

    // Deferred font texture upload — creates VkImages and staging buffer (CPU only),
    // stores pending copies for recording into the scene command buffer later.
    // Call recordPendingFontCopies() to record the GPU commands before the UI pass.
    std::vector<TextureHandle> prepareFontTextureBatch(const TextureBatchItem* items, uint32_t count);
    void recordPendingFontCopies(VkCommandBuffer cmd, int frameIndex);
    bool hasPendingFontCopies() const { return _hasPendingFontUpload; }

    // legacyFaceSign = [LEGACY-FACE-SIGN] s of a single-sided legacy prim face (+1 / -1; anything else = 0).
    MaterialHandle createMaterial(const MaterialParams& params, float legacyFaceSign = 0.0f);
    // Caller-to-engine material operations. Producers only append complete
    // logical operations; the engine thread applies them in FIFO order after
    // the target frame slot's fence has retired.
    void           queueMaterialUpdate(MaterialHandle handle, const MaterialParams& params);
    void           queueMaterialsRebind(TextureHandle oldHandle, TextureHandle newHandle);
    // [TEXANIM] owner thread, after the slot fence: write only the four UV transforms of the CURRENT slot's UBO
    // (no descriptor rewrite, no shadow/reflection revision). params/pending params follow, so a later full
    // publish or deferred slot rewrite carries the same values. False for a dead handle.
    bool           writeMaterialUvTransforms(MaterialHandle handle, const TextureTransform uv[4]);
    int            currentFrameSlot() const { return _currentFrame; }
    void           drainQueuedMaterialOperations();  // engine-thread only

    // Immediate engine-thread path. The current slot must already be retired.
    void           updateMaterial(MaterialHandle handle, const MaterialParams& params);
    void           destroyMaterial(MaterialHandle handle, bool gpuIdle = false);
    bool pinShadowMaterial(MaterialHandle handle);
    void unpinShadowMaterial(MaterialHandle handle);

    // P10E: Async texture upload — record pending copies into main command buffer.
    // frameIndex is used to queue staging buffer for deferred cleanup.
    void recordPendingTextureCopies(VkCommandBuffer cmd, int frameIndex);
    // TP device-lost arc (2026-06-10): submit the pending upload in bounded
    // chunks (own command buffers + fences) INSTEAD of riding the frame command
    // buffer. A TP cold-load batch (up to 128 textures × full mip-blit chains +
    // BC7 encodes) recorded into the same submission as a 300ms cold-load render
    // forms a >2s GPU packet → Windows TDR → VK_ERROR_DEVICE_LOST (4 deaths
    // 2026-06-10, nvlddmkm errors at each).
    //
    // ⚠ CHUNKASYNC (2026-08-19, R73/TXSPLIT rung 2b) — the sentence that used to
    // finish this comment ("Each chunk fence-completes before the next records, so
    // the per-frame BC7 block buffer is safely reused") named a REAL and load-bearing
    // guarantee: recordPendingTextureCopiesRange declares `runningBlocks` as a
    // FUNCTION-LOCAL, so chunk k+1's compute encode used to rewrite block 0 straight
    // over chunk k's blocks, and only the fence wait kept that from being a race —
    // on the TAM T2 write-tee's source region, no less. The fence is now gone and
    // that guarantee is provided STRUCTURALLY instead, by the per-slot cumulative
    // cursor _bc7BlockUsed[fi] (chunks claim disjoint block ranges). Anyone
    // reintroducing a per-call reset re-creates the race. The CHUNK SIZE and the
    // per-chunk submit are the TDR fix and are untouched — this rung removed the
    // WAITING, never the chunking. OPENGIRL_CHUNK_ASYNC=0 restores the old waits.
    void flushPendingUploadsChunked(int frameIndex, uint32_t maxPerSubmit);
    /* CHUNKASYNC gate — PIN_RENDER. Blocks (bounded 10s) until every chunk upload
     * submitted for frame slot `frameIndex` has completed on the GPU. Placed AHEAD
     * of the two consumer-side recycle points of chunk-read resources:
     *   - cleanupStagingBuffers(): _stagingPool[fi].offset = 0 + the non-pooled
     *     staging destroy loop (both would otherwise write over / free a live read);
     *   - drainBC7Readback(): the memcpy out of the HOST_VISIBLE readback mirror.
     * Expected to be a no-op: FRAMES_IN_FLIGHT frames of slack have elapsed. It is
     * INSTRUMENTED (txcLateWaitN/txcLateWaitMs) so a stall that merely relocated
     * from PIN_ENGINE to PIN_RENDER cannot hide. No-op when async is not live. */
    void awaitChunkUploads(int frameIndex);
    // Number of textures in the pending deferred upload (0 when none).
    size_t pendingUploadCount() const { return _hasPendingUpload ? _pendingUpload.handles.size() : 0; }
    // P10E: Free staging buffers from completed frame
    void cleanupStagingBuffers(int frameIndex);

    // Warm-tier async rework: device<->host tier copy plumbing (mirrors the
    // recordPendingTextureCopies deferred-copy pattern). enqueueTierCopy stages a
    // copy (Phase 1); recordPendingTierCopies records staged copies into the frame
    // command buffer (Phase 2); onTierCopiesSubmitted clears them after submit;
    // flushTierCopiesSync synchronously completes any in-flight/staged copies at the
    // teleport boundary (no open frame command buffer there).
    void enqueueTierCopy(VkBuffer src, uint32_t srcOffset, VkBuffer dst, uint32_t dstOffset, uint32_t size);
    void recordPendingTierCopies(VkCommandBuffer cmd, int frameIndex);
    void onTierCopiesSubmitted();
    void flushTierCopiesSync();

    // [ATLAS-ASYNC-STAGING W2 2026-09-07] async staging->atlas ride-along (map
    // intervention #2), gated behind OPENGIRL_ATLAS_ASYNC_STAGING (default OFF).
    // Called from the frame lifecycle in vk_engine.cpp / renderer_api.cpp; data
    // members + the flag reader live in the private section below. No-op unless armed.
    void recordPendingAtlasStagingCopies(VkCommandBuffer cmd, int frameIndex);
    void onAtlasStagingCopiesSubmitted(int frameIndex);
    void releaseRetiredAtlasStaging(int frameIndex);
    void flushAtlasStagingSync();

    // Internal resource structs (public for drawCommandList access)
    SkinPosition16 skinPosition16;
    BufferHandle createSkinnedBuffer(uint32_t count, const SkinnedPBRVertex* data);
    // VQUANT: records already packed off the render thread (skinnedGpuStride() bytes each).
    BufferHandle createSkinnedBufferPacked(uint32_t count, const void* records);
    // VQUANT live ledger of skinned GPU records: buffers, vertices, bytes actually resident,
    // and what the same vertices would occupy at the legacy 84 B record. Written under the
    // resource lock (create / tier copy / destroy); read by the periodic [SKIN-VQ] line.
    std::atomic<uint64_t> skinVqLiveBuffers{0}, skinVqLiveVerts{0}, skinVqLiveBytes{0};
    std::atomic<uint64_t> skinVqCreatedBuffers{0}, skinVqCreatedVerts{0}, skinVqPackNs{0}, skinVqPrepackedBuffers{0};
    void skinVqNoteLive(BufferHandle h, uint32_t verts, uint32_t bytes);
    // VQ pixel probe (diagnostic, OPENGIRL_SKIN_VQ_PROBE=1 only): the decoded 84 B records of every
    // live skinned VB, kept in CPU memory (never in the atlas, so probe legs carry production
    // atlas pressure). Shared across tier copies of the same mesh; dropped with the last handle.
    using SkinVqTwin = std::shared_ptr<const std::vector<SkinnedPBRVertex>>;
    SkinVqTwin skinVqTwin(BufferHandle h);
    void skinVqShareTwin(BufferHandle from, BufferHandle to);
    std::mutex _skinVqTwinMutex;
    std::unordered_map<BufferHandle, SkinVqTwin> _skinVqTwins;
    struct InternalBuffer {
        ShadowOwnerState shadowOwner{};
        SkinPositionRecord position16{};
        // Skinned VBs only (the stride the skinned pipelines read): 80 = the position16
        // opt-in's record, else this process's skinned GPU record (skin_vertex_gpu.h).
        uint32_t vertexStride() const { return position16.reference[3] ? 80u : skinnedGpuStride(); }
        // VQUANT: vertex count when this buffer holds skinned GPU records (0 otherwise). Set by
        // createSkinnedBuffer and carried across tier copies; drives the live [SKIN-VQ] counters.
        uint32_t skinnedVerts = 0;
        VkBuffer buffer = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;  // VK_NULL_HANDLE if using memory pool
        uint32_t size = 0;            // REAL data byte count (staging alloc / memcpy / tier-copy).
        uint32_t slotSize = 0;        // R3 (2026-07-06): reserved atlas-slot bytes. == size unless
                                      // OPENGIRL_ATLAS_BUCKET rounded the reservation UP (device
                                      // createBuffer path). atlasFree + carve-coverage use THIS so
                                      // the whole slot is returned; the GPU copy uses `size`.
        int32_t poolBlockIndex = -1;  // >=0 = pooled allocation, -1 = individual
        uint32_t atlasOffset = 0;     // byte offset within atlas buffer (if atlas suballoc)
        bool isAtlasSuballoc = false; // true = buffer points to shared atlas, don't vkDestroyBuffer
    };

    // Session-42 TAM Warm-tier S3.5: read-through accessor for the
    // VulkanEngine::tierProcessTransitions implementation. Returns the
    // InternalBuffer pointer for a given BufferHandle (nullptr if invalid /
    // out-of-bounds). Borrowed pointer; valid for the immediate caller's
    // synchronous use only — the buffer pool may move/reuse entries on
    // subsequent allocate/free. Defined inline after the InternalBuffer
    // struct so the return-type resolves correctly without forward decl.
    // The pointer is MUTABLE (as is getBuffer's): [JSSBO-CD] any in-place change
    // made through it to a LIVE handle's addressing (buffer, atlasOffset,
    // isAtlasSuballoc, position16) must call bumpBufferLayoutGen(), or replayed
    // IndirectGroups keep the old VkBuffer / bind offset / vertexOffset.
    InternalBuffer* getInternalBuffer(BufferHandle handle) { return _bufferPool.get(handle); }

    // Leak-fix (2026-06-25) Step 4 — host→host demote skip-guard helper. Returns
    // true iff `b` is the host vertex OR host index atlas's shared VkBuffer (a
    // cold-load-spilled or already-demoted mesh lives there). tierProcessTransitions
    // uses this to skip a wasted/incorrect host→host vkCmdCopyBuffer when demoting
    // a mesh whose geometry is ALREADY on the host atlas (CAS HOT→WARM is then
    // metadata-only, the same shape as the UMA path). Cheap pointer compares;
    // the host atlas buffers are stable once materialized.
    bool isHostAtlasBuffer(VkBuffer b) const {
        return b != VK_NULL_HANDLE &&
               (b == _hostVertexAtlas.buffer || b == _hostIndexAtlas.buffer);
    }

    // Dirty-set Stage 4 (eviction delta) freed-buffer oracle: true iff the handle still
    // names a live pool slot. The handle pool bumps the slot generation on free
    // (handle_pool.h:68), so a stale handle (the buffer was freed) fails _bufferPool.get()
    // → returns false. Used by engine_committed_handles_validate to prove no committed draw
    // ever references a destroyed buffer. Borrowed-pointer caveats do not apply (we only
    // test for nullptr). Render-thread / immediate-caller use only.
    bool isBufferHandleValid(BufferHandle handle) { return _bufferPool.get(handle) != nullptr; }
    bool isShadowBufferPinned(BufferHandle handle) const {
        const auto* b=_bufferPool.get(handle); return b && b->shadowOwner.pins != 0;
    }

    struct InternalTexture {
        ShadowOwnerState shadowOwner{};
        uint8_t roleUUID[16]={};
        bool hasRoleUUID=false;
        VkImage image = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;  // VK_NULL_HANDLE if using image pool
        VkImageView view = VK_NULL_HANDLE;
        VkImage dataImage = VK_NULL_HANDLE;
        VkImageView dataView = VK_NULL_HANDLE;
        // RICH2 MAT1: `image` is the numeric role itself (UNORM, MUTABLE_FORMAT, filled
        // from the undilated pixels with numeric mip averaging); dataImage stays null.
        // dataView = UNORM view; view = sRGB view of the SAME image, so a colour use
        // nobody declared still samples the authored texels until a colour demand pairs it.
        bool numericOnly = false;
        uint32_t width = 0;
        uint32_t height = 0;
        uint32_t mipLevels = 1;
        int32_t imagePoolBlockIndex = -1;  // >=0 = pooled allocation, -1 = individual
        VkDeviceSize imagePoolOffset = 0;  // sub-allocation offset within the block (for free-list return)
        VkDeviceSize imagePoolSize = 0;    // sub-allocation size (reqs.size) — what to return to the free-list
        bool isBC7 = false;                // M1b-1: image is VK_FORMAT_BC7_SRGB_BLOCK (encoded on GPU)
        // [VRAM-GOV] what downgradeTextureMips needs to know: the exact format to
        // create the smaller twin in, and whether the image can be a copy source.
        // Set only by createTextureBatch; other creation paths leave UNDEFINED, which
        // makes the texture ineligible for the mip-drop (never guessed).
        VkFormat format = VK_FORMAT_UNDEFINED;
        bool transferSrc = false;
        // [UAF-WIT] g_gpuRecordStamp of the last engine frame that recorded a use of this
        // texture (material bind, xmat slot, mip-drop copy). Relaxed stores from the
        // recording workers, read on the destroy path.
        uint64_t uafLastUse = 0;
        bool uafRelocSrc = false;   // [UAF-WIT] a governor mip-drop / relocation copied out of it
        // [UAF-FIX] queued for destroy: unpublished (resolves and validates as dead), freed
        // once the completed stamp covers uafLastUse. uafRetireVis: 2 = in frustum within
        // 2 frames of the request, 1 = within the governor's 60-frame window, 0 = neither.
        bool uafRetiring = false;
        uint8_t uafRetireVis = 0;
        uint8_t uafRetireKind = 0;   // [UAF-FIX r2] 1 = evict / destroy, 2 = replaced by a successor handle
        uint32_t uafRetireDefers = 0;
        // [GOV-DRAWN-STAMP] engine frame + 1 of the last frame a committed static draw sampled this texture in
        // frustum within draw distance (0 = never). Engine body writes, the governor reads behind the barrier.
        uint64_t govDrawnStamp = 0;
        // [GOV-SKIN-STAMP] A1: the same, for a committed SKINNED draw (centre = its modelMatrix translation, radius
        // RIG_CULL_MIN_RADIUS_M). Separate from govDrawnStamp so the governor can count skinned-only protection.
        uint64_t govSkinDrawnStamp = 0;
    };

    struct InternalMaterial {
        ShadowOwnerState shadowOwner{};
#ifdef JOINT_NATIVE_RECORDER
        uint64_t jointHandle=0;
        bool jointDeferred=false;
#endif

        // Private main-view animation clones are never selected by the static
        // capture builder. Reset by HandlePool::free/default construction.
        bool staticReflectionSource = true;
        bool pendingRoles1176=false;
        MaterialParams pendingParams1176={}; // latest desired update; old usable params remain published
        // [TEXANIM] process-unique stamp of the last create/full publish; an animated copy re-derives from its
        // base when the base's stamp moves (a reused handle can never repeat a stamp).
        uint64_t publishSerial=0;
        // [TEXANIM] a per-face animated copy: its UV moves every frame, so the shadow alpha-coverage signature skips
        // its UV (shadows still refresh on every other trigger and the periodic animation rebuild).
        bool texanimCopy=false;

        MaterialParams params = {};
        uint64_t govDrawnStamp = 0;   // [GOV-DRAWN-STAMP] per-frame dedupe: this material's textures already stamped
        uint64_t govSkinDrawnStamp = 0;   // [GOV-SKIN-STAMP] the same dedupe for the skinned walk
        VkBuffer uboBuffer = VK_NULL_HANDLE;       // unused when pooled (kept for fallback)
        VkDeviceMemory uboMemory = VK_NULL_HANDLE;  // VK_NULL_HANDLE if pooled
        void* uboMapped[FRAMES_IN_FLIGHT] = {};     // per-frame mapped pointers into pool
        VkDeviceSize uboOffset = 0;                  // offset within pool block (descriptor offset)
        int32_t uboPoolBlockIndex = -1;               // >=0 = pooled, -1 = individual
        VkDescriptorSet descriptorSet[FRAMES_IN_FLIGHT] = {};  // per-frame descriptor sets
        // TP device-lost arc (audit #2): slot needs a descriptor rewrite at its
        // next fence boundary (updateMaterial/rebindMaterialsForTexture only
        // write the fence-waited CURRENT slot immediately — writing the other
        // slot races its still-executing frame; no UPDATE_AFTER_BIND here).
        bool descRewritePending[FRAMES_IN_FLIGHT] = {};
        // [LEGACY-FACE-SIGN] (b') NEON back-face fix: the legacy face sign s (+1 / -1 / 0) of a single-sided
        // legacy PRIM face material. Set ONLY by createMaterial (always written; a TEXANIM copy inherits its
        // base's), never part of MaterialParams, so a params update keeps it. 0 = no test = today's look.
        float legacyFaceSign = 0.0f;
    };

    // [LEGACY-FACE-SIGN] THE choke point for every set-1 UBO write of a material: the params packer, then the
    // material's own s into transmissionTextureFlags[3]. Called by all 4 UBO-write sites: createMaterial,
    // publishMaterialParams1179 (updateMaterial), rebindMaterialsForTexture's pending publish and
    // drainPendingDescriptorRewrites. (The xmat table fill + its oracle and the reflection scene pack from
    // params alone: skinned / reflection draws are never s-carrying prim faces, so they keep s 0.)
    static void packMaterialGpuRecord(const InternalMaterial& mat, const MaterialParams& params, MaterialUBOData& out);


#ifdef JOINT_NATIVE_RECORDER
    InternalTexture jointHeldTexture{};
    bool jointHeldTextureValid=false;
    uint64_t jointHeldHandle=0;
    void jointReleaseTextureLease();
#endif
    // Direct pool access (for drawCommandList)
    InternalBuffer* getBuffer(BufferHandle h) { return _bufferPool.get(h); }

    // [JSSBO-CD] lane-LB 2026-10-13: buffer-LAYOUT generation. Bumped whenever an EXISTING handle's
    // GPU addressing can change: an atlas (re)creation / cleanup, an atlas committed-size growth, a
    // compaction move of a suballocation's atlasOffset, and every real buffer release (destroyBuffer after
    // the shadow-owner deferral: a dead handle must never keep cached addressing). New handles (allocate)
    // do not bump: a new handle has a different handle value, which the change key already covers.
    // updateJointSSBO's change-driven path replays retained per-batch addressing only while this is
    // unchanged; any bump forces today's full path for that frame.
    uint64_t bufferLayoutGen() const { return _bufferLayoutGen.load(std::memory_order_acquire); }
    void bumpBufferLayoutGen() { _bufferLayoutGen.fetch_add(1, std::memory_order_acq_rel); }

    // [DRAWRANGE] dC 2026-09-21: the byte capacity a draw may validly address through this handle.
    // Returns false for a stale/freed handle. `outJudged` is false when no SOUND bound exists (the
    // host-atlas case) -- the caller must then COUNT the draw, not skip it: an unsound bound is what
    // produced the 71%/70%/36% false-skip legs on the decimator line (see the guard's memo).
    bool getBufferRange(BufferHandle h, uint64_t& outBytes, bool& outJudged) {
        const InternalBuffer* b = _bufferPool.get(h);
        outBytes = 0; outJudged = false;
        if (!b) return false;
        const uint64_t own = (uint64_t)(b->size > b->slotSize ? b->size : b->slotSize);
        if (!b->isAtlasSuballoc) { outBytes = own; outJudged = true; return true; }
        const InternalBuffer* va = _bufferPool.get(_vertexAtlasHandle);
        const InternalBuffer* ia = _bufferPool.get(_indexAtlasHandle);
        const InternalBuffer* at = nullptr;
        if (va && va->buffer == b->buffer) at = va;
        else if (ia && ia->buffer == b->buffer) at = ia;
        if (at && at->size > b->atlasOffset) {
            outBytes = (uint64_t)at->size - (uint64_t)b->atlasOffset;
            outJudged = true;
        }
        return true;
    }
    InternalMaterial* getMaterial(MaterialHandle h) { return _materialPool.get(h); }

    // [BC7-SCRATCH] CLIFF-HEADROOM: read-only re-pricing counters for the 2 x 32MB
    // DEVICE_LOCAL block scratch. `capBytes` is what is reserved; `highWater` is the
    // most any single batch has ever needed. The gap between them is the candidate
    // reclaim — but see the comment at the write site: under-sizing this buffer
    // truncates mip chains via the overflow guard rather than failing loudly, so a
    // shrink needs its own pre-registration, not just a ratio.
    void getBC7ScratchStats(uint64_t& capBytes, uint64_t& perBufBytes, uint32_t& buffers,
                            uint64_t& highWater, uint64_t& batches,
                            uint64_t& idleBatches, uint64_t& overflows) const {
        perBufBytes = (uint64_t)BC7_BLOCK_BUFFER_BYTES;
        buffers     = (uint32_t)FRAMES_IN_FLIGHT;
        capBytes    = perBufBytes * (uint64_t)buffers;
        highWater   = _bc7ScratchHighWater.load(std::memory_order_relaxed);
        batches     = _bc7ScratchBatches.load(std::memory_order_relaxed);
        idleBatches = _bc7ScratchIdleBatches.load(std::memory_order_relaxed);
        overflows   = _bc7ScratchOverflows.load(std::memory_order_relaxed);
    }
    void getBC7RoleStats(uint64_t& chains, uint64_t& role1Skipped, uint64_t& numericOnly) const {
        chains = _bc7ChainsEncoded.load(std::memory_order_relaxed);
        role1Skipped = _bc7Role1Skipped.load(std::memory_order_relaxed);
        numericOnly = _numericOnlyCreated.load(std::memory_order_relaxed);
    }

    // [BC7-AUDIT / TAM INC-0] read-only truth accessor for the texture residency ledger.
    // `imagePoolSize` is `reqs.size` straight out of vkGetImageMemoryRequirements at
    // VkImage creation (createTextureBatch) — the ACTUAL device bytes reserved for this
    // image: real format (BC7 vs RGBA), real mip count (BC7 caps at MAX_BC7_MIPS), and
    // alignment padding. TextureManager::processQueue records w*h*4 at a site that never
    // learns the image became BC7, so this is the ground truth its claimed ledger is
    // audited against. Returns false on a stale/freed handle (generation-bumped slot).
    // Render-thread / immediate-caller only — borrowed pool pointer, nothing retained.
    bool getTextureAllocInfo(TextureHandle h, uint64_t& outBytes, bool& outIsBC7,
                             uint32_t& outW, uint32_t& outH, uint32_t& outMips) const {
        const InternalTexture* t = _texturePool.get(h);   // const overload: pure read
        if (!t) return false;
        outBytes  = (uint64_t)t->imagePoolSize;
        outIsBC7  = t->isBC7;
        outW      = t->width;
        outH      = t->height;
        outMips   = t->mipLevels;
        return true;
    }

    // Pool iteration (for cleanup)
    template<typename Fn> void forEachBuffer(Fn fn) { _bufferPool.forEach(fn); }
    template<typename Fn> void forEachTexture(Fn fn) { _texturePool.forEach(fn); }
    template<typename Fn> void forEachMaterial(Fn fn) { _materialPool.forEach(fn); }

    // P8a-2: Resource counting
    uint32_t getBufferCount() const { return _bufferAllocCount; }
    uint32_t getTextureCount() const { return _textureAllocCount; }
    // Host-RAM churn instrument (2026-07-03): cumulative vkCreateImage count,
    // monotonic (never decremented) — unlike getTextureCount() which is a LIVE
    // count. Validates the churn dampers ([TEX-AUDIT] prints it as created=N).
    uint64_t getTextureCreateCumulative() const {
        return _textureCreateCumulative.load(std::memory_order_relaxed);
    }
    uint32_t getMaterialCount() const { return _materialAllocCount; }
    uint32_t getDescriptorSetCount() const { return _descriptorSetAllocCount; }
    uint32_t getDescriptorSetMax() const { return _descriptorSetMax; }

    // P8b-3: Descriptor pool fullness check
    bool isDescriptorPoolNearFull() const { return _descriptorSetAllocCount >= (_descriptorSetMax * 9 / 10); }
    bool isDescriptorPoolFull() const { return _descriptorSetAllocCount >= _descriptorSetMax; }
    // [POOLFULL] materials that were refused because the pool had no room, since the start.
    uint64_t getMaterialRefusedTotal() const { return _materialRefusedTotal; }
    // [POOLFULL] something was freed since the last refusal: whoever got "none" may ask again. Not "below the maximum":
    // a driver may say "full" before our own count does, and then everybody would ask in every frame. True once: the next
    // refusal arms it again.
    bool takeMaterialRoomAgain() {
        if (_descriptorSetAllocCount >= _materialRefusedAtCount) return false;
        _materialRefusedAtCount = 0;
        return true;
    }
    // [POOLFULL] places taken in the uniform buffers of the materials (= materials alive, or one leaks).
    uint64_t getMaterialUniformPlaces() const {
        uint64_t n = 0;
        for (const auto& block : _uboMemPool[0]) n += block.refCount;
        return n;
    }

    // Session-17 Option E: material-destroy queue for render-thread-safe bulk destruction.
    // Thread-safe enqueue (UDP/FFI/render thread); render-thread-only drain with
    // FIF-deferred safety (destroy fires N+FRAMES_IN_FLIGHT frames after enqueue).
    void queueMaterialDestroy(MaterialHandle handle);
    void queueMaterialDestroyBatch(const MaterialHandle* handles, uint32_t count);
    void drainPendingMaterialDestroy();           // render-thread only, call at frame boundary
    void advanceFrameForDestroyQueue();           // render-thread only, call once per frame
    // Rewrite descriptor sets flagged descRewritePending for the CURRENT frame
    // slot. Call after drainQueuedMaterialOperations at the frame boundary;
    // this slot's fence has signaled, so its prior command buffer is retired.
    void drainPendingDescriptorRewrites();        // engine-thread only

    // Session-17 telemetry counters
    uint64_t getDescriptorSetCreatedTotal() const { return _descriptorSetCreatedTotal; }
    uint64_t getDescriptorSetDestroyedTotal() const { return _descriptorSetDestroyedTotal; }
    uint32_t getDescriptorDestroyFailureCount() const { return _descriptorDestroyFailureCount; }

    // Static batching: atlas buffer handles for draw-time VkBuffer comparison
    BufferHandle vertexAtlasHandle() const { return _vertexAtlasHandle; }
    BufferHandle indexAtlasHandle() const { return _indexAtlasHandle; }

    // P11: Texture view resolution for UI bridge
    VkImageView resolveTextureView(TextureHandle handle, VkImageView fallback);
    VkImageView resolveDataTextureView(TextureHandle handle, VkImageView fallback);
    bool allocateTextureRoles(InternalTexture* tex, VkImageCreateInfo ci, bool companion=true,
                              bool numericOnly=false);
    void releaseTextureRoles(InternalTexture& tex);

    // Draw-time descriptor validation: if any texture handle in a material is stale
    // (freed/evicted), rewrite the descriptor set with fallback views.
    // Returns true if descriptors were rewritten.
    bool validateMaterialTextures(InternalMaterial* mat, int frame);

    bool missingNumericCompanion1176(const MaterialParams& params) const;
    bool pendingMaterialReady1176(const MaterialParams& params) const;
    bool textureRoleUUID1176(TextureHandle handle,uint8_t out[16]) const {
        const auto* t=_texturePool.get(handle);
        if(!t || !t->hasRoleUUID)return false;
        std::memcpy(out,t->roleUUID,16);return true;
    }
    // Read-only half of draw-time validation. Never rewrites a descriptor.
    TextureHandle staleMaterialTexture(const InternalMaterial* mat) const {
        if (!mat) return INVALID_TEXTURE;
        const auto& p = mat->params;
        const TextureHandle handles[] = {p.albedoTexture, p.normalTexture,
            p.metallicRoughnessTexture, p.emissiveTexture, p.clearcoatTexture,
            p.clearcoatRoughnessTexture, p.clearcoatNormalTexture,
            p.transmissionTexture, p.thicknessTexture};
        for (size_t i=0;i<9;++i) {
            const auto h=handles[i];
            if(h==INVALID_TEXTURE)continue;
            const auto* tex=_texturePool.get(h);
            if(!tex || tex->uafRetiring || (((p.isPBR && i!=0 && i!=3) || legacyNeedsNumericSlot(p,i)) && !tex->dataView))return h;
        }
        return INVALID_TEXTURE;
    }


    // Immediate engine-thread rebind. Re-points every alive material whose
    // logical params reference oldHandle, rewrites only the retired current
    // slot, and marks the other slots pending. O(alive materials); returns the
    // number of materials touched.
    uint32_t rebindMaterialsForTexture(TextureHandle oldHandle, TextureHandle newHandle);

    // [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1, prereg 12E99DCD): the heaps the texture governor's yardstick must
    // agree on. UINT32_MAX = not known (no sparse atlas / no image-pool block minted yet). Constant once known.
    uint32_t atlasHeapIndex(bool index) const;
    uint32_t imagePoolHeapIndex() const { return _imagePoolHeapIdx.load(std::memory_order_relaxed); }
    // The growth gate's refusal line for one pool's next step (Index 32 MB, Vertex 128 MB) on a heap budget of
    // `heapBudgetMB` (bindWithinBudget: the tighter of budget - headroom - request and budget*target - request).
    // Witness arithmetic only.
    float atlasGrowLimitMB(float heapBudgetMB, bool index = true) const;
    // [GOV-YARDSTICK] (FIX12): cumulative budget-refused atlas growths (appends and STEP-A recommits), both pools or
    // one pool. A witness for the texture governor's yardstick line, never demand.
    uint64_t atlasGrowRefusedCum() const;
    uint64_t atlasGrowRefusedCum(bool index) const;

    // ImagePool VRAM queries (for TextureManager eviction)
    float getImagePoolUsedMB() const;       // sum of block.capacity (allocated high-water)
    uint64_t getImagePoolMintRefused() const { return _imagePoolMintRefused; }   // [VRAM-GOV no-mint] oracle counter
    float getImagePoolOccupiedMB() const;   // sum of block.liveBytes (actual occupancy; reusable = used - occupied)
    uint32_t getImagePoolBlockCount() const;
    uint32_t getImagePoolEmptyBlockCount() const;

    // [POOL-SLACK] (2026-08-04) — the instrument the vramtruth arc parked without.
    // That arc measured nonTexMB (driver device-local used MINUS honest live texture
    // bytes) at 3100-3800MB = 62-70% of everything the process holds on a 6GB card,
    // and could not say how much of it is GENUINE (mesh atlas / framebuffers) versus
    // POOL SLACK (capacity minted from the driver but not currently occupied). Both
    // eviction shapes it tried failed on the same root: the image pool only returns a
    // 64MB block to the driver when the block fully empties, so driver-used is a
    // high-water mark eviction cannot pull down. Whether POOL COMPACTION is the lever
    // that unblocks it is a question about slack, and this struct is the answer.
    //
    // CAPACITY vs LIVE, per pool. slack = capacity - live.
    //   DEVICE_LOCAL (real VRAM, counts against the DXGI budget):
    //     img*      — the texture image pool. cap = sum of live block capacities
    //                 (64MB granularity); live = sum of allocated sub-region sizes.
    //                 Its slack is the compaction-addressable number.
    //     vtxAtlas* / idxAtlas* — cap is the COMMITTED VkDeviceMemory (the full
    //                 VERTEX_ATLAS_SIZE / INDEX_ATLAS_SIZE handed to createVkBuffer at
    //                 startup), NOT getAtlasUsageStats' allocatable region. Those bytes
    //                 are resident from the first frame whether or not a mesh ever lands
    //                 in them, so an empty atlas is still full-price VRAM. live is the
    //                 zone-aggregated used bytes. This slack is NOT compaction-
    //                 addressable — it is a RESERVATION-SIZING question, a different
    //                 lever — so it is reported separately and never folded into img.
    //   HOST_VISIBLE (system RAM; reported for completeness, NOT part of the VRAM story):
    //     hostVtx* / hostIdx* — the bounded warm spill atlases (host_atlas.cpp).
    //     bufPoolCapMB        — the 32MB-block bump pool's live-block capacity, read
    //                 from the maintained _bufferMemPoolLiveBytes counter (a scalar
    //                 read, NOT a vector walk: that pool has no internal mutex and is
    //                 serialised externally, so walking it from here would be a race).
    //                 No occupancy twin exists for it — it is a bump allocator whose
    //                 offset never retreats — hence no bufPoolLive field rather than a
    //                 misleading one.
    // Read-only; writes nothing; called at the [TEX-AUDIT] 300-frame cadence.
    struct PoolSlackStats {
        float    imgCapMB = 0.0f,       imgLiveMB = 0.0f;
        uint32_t imgBlocks = 0,         imgEmptyBlocks = 0;
        float    vtxAtlasCapMB = 0.0f,  vtxAtlasLiveMB = 0.0f;
        float    idxAtlasCapMB = 0.0f,  idxAtlasLiveMB = 0.0f;
        float    hostVtxCapMB = 0.0f,   hostVtxLiveMB = 0.0f;
        float    hostIdxCapMB = 0.0f,   hostIdxLiveMB = 0.0f;
        float    bufPoolCapMB = 0.0f;
    };
    PoolSlackStats getPoolSlackStats();

private:
    void publishMaterialParams1179(InternalMaterial* mat,const MaterialParams& params);
    VulkanContext* _ctx = nullptr;

    // Descriptor set layouts
    VkDescriptorSetLayout _sceneDescSetLayout = VK_NULL_HANDLE;
    std::vector<VkDescriptorSetLayoutBinding> _sceneDescriptorBindings; // immutable type/count metadata after init
    VkDescriptorSetLayout _materialDescSetLayout = VK_NULL_HANDLE;

    // Descriptor pool
    VkDescriptorPool _descriptorPool = VK_NULL_HANDLE;
    std::atomic<uint64_t> _reflectionRevision{1};
    std::atomic<uint64_t> _shadowResourceRevision{1};

    // Double-buffered frame index
    int _currentFrame = 0;
    std::atomic<uint64_t> _publishSerialNext{0};   // [TEXANIM] InternalMaterial::publishSerial source

    // Scene UBO (double-buffered to prevent CPU-GPU race)
    VkBuffer _sceneUBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _sceneUBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _sceneUBOMapped[FRAMES_IN_FLIGHT] = {};

    // P3: Light SSBO (double-buffered)
    VkBuffer _lightSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _lightSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _lightSSBOMapped[FRAMES_IN_FLIGHT] = {};

    // P4: Transform SSBO (double-buffered)
    VkBuffer _transformSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _transformSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _transformSSBOMapped[FRAMES_IN_FLIGHT] = {};

    // P4b: Indirect command buffer (double-buffered)
    VkBuffer _indirectBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _indirectBufferMemory[FRAMES_IN_FLIGHT] = {};
    void* _indirectBufferMapped[FRAMES_IN_FLIGHT] = {};

    // P5b: Joint palette SSBO (double-buffered)
    VkBuffer _jointSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _jointSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _jointSSBOMapped[FRAMES_IN_FLIGHT] = {};

    // Joint offset SSBO (maps transform index → joint palette offset, double-buffered)
    VkBuffer _jointOffsetSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _jointOffsetSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _jointOffsetSSBOMapped[FRAMES_IN_FLIGHT] = {};

    // v2 Phase 2A.2: Mesh UUID-hash SSBO (per-draw, double-buffered)
    VkBuffer _uuidHashSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _uuidHashSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _uuidHashSSBOMapped[FRAMES_IN_FLIGHT] = {};
    // [SKMERGE-XMAT] matIndex (binding 13) + matTable (binding 14), staged pairs
    VkBuffer _matIndexSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _matIndexSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _matIndexSSBOMapped[FRAMES_IN_FLIGHT] = {};
    VkBuffer _matIndexSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _matIndexSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};
    VkBuffer _matTableSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _matTableSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _matTableSSBOMapped[FRAMES_IN_FLIGHT] = {};
    VkBuffer _matTableSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _matTableSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};

    // OPENGIRL_GPU_SKIN_SPLIT: invBind SSBO (binding 10) + invBindOffset SSBO (binding 11)
    VkBuffer _invBindSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _invBindSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _invBindSSBOMapped[FRAMES_IN_FLIGHT] = {};
    // PERSISTENT invBind pool (2026-07-02, split-mode): ONE device-local pool +
    // ONE full-size host-visible staging mirror replace the FIF arenas above
    // (which remain only for the legacy-off tiny allocation). Append-only.
    VkBuffer _invBindPool = VK_NULL_HANDLE;
    VkDeviceMemory _invBindPoolMemory = VK_NULL_HANDLE;
    VkBuffer _invBindPoolStaging = VK_NULL_HANDLE;
    VkDeviceMemory _invBindPoolStagingMemory = VK_NULL_HANDLE;
    void* _invBindPoolStagingMapped = nullptr;
    VkBuffer _invBindOffsetSSBO[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _invBindOffsetSSBOMemory[FRAMES_IN_FLIGHT] = {};
    void* _invBindOffsetSSBOMapped[FRAMES_IN_FLIGHT] = {};

    // DEVICE-LOCAL skinned SSBOs (60-FPS arc, 2026-06-11): transform/joint/
    // jointOffset/uuidHash primaries live in VRAM; the *Mapped pointers map
    // HOST-VISIBLE STAGING pairs, uploaded once per frame via
    // recordSkinnedSSBOUpload (live ranges only + one transfer→vertex barrier).
    // Previously the shaders read these host-visible buffers DIRECTLY — at a
    // 65-avatar crowd that is ~80M scattered 64-byte palette reads over PCIe
    // per frame: SMs starve, driver downclocks to P5 (735/2100MHz measured),
    // gbufSkinned read 78.7ms of an 84.6ms frame at 8% GPU utilization.
    // OPENGIRL_SSBO_DEVICE_LOCAL=0 opts out (A/B gate: legacy direct-read).
    bool _ssboDeviceLocal = true;
    VkBuffer _transformSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _transformSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};
    VkBuffer _jointSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _jointSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};
    VkBuffer _jointOffsetSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _jointOffsetSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};
    VkBuffer _uuidHashSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _uuidHashSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};
    VkBuffer _invBindSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _invBindSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};
    VkBuffer _invBindOffsetSSBOStaging[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _invBindOffsetSSBOStagingMemory[FRAMES_IN_FLIGHT] = {};

    // v2 Phase 2A.4: hover-pixel atomic counter (single uint32_t, NOT FIF — harness
    // drains GPU between phase reads). Host-visible-coherent for direct mmap r/w.
    VkBuffer _hoverPixelCounterSSBO = VK_NULL_HANDLE;
    VkDeviceMemory _hoverPixelCounterMemory = VK_NULL_HANDLE;
    void* _hoverPixelCounterMapped = nullptr;

    // 2026-09-13: whole-avatar hover set (single, NOT FIF — cosmetic content).
    VkBuffer _hoverSetSSBO = VK_NULL_HANDLE;
    VkDeviceMemory _hoverSetMemory = VK_NULL_HANDLE;
    void* _hoverSetMapped = nullptr;

    // Default textures
    VkImage _defaultWhiteImage = VK_NULL_HANDLE;
    VkDeviceMemory _defaultWhiteMemory = VK_NULL_HANDLE;
    VkImageView _defaultWhiteView = VK_NULL_HANDLE;

    VkImage _defaultNormalImage = VK_NULL_HANDLE;
    VkDeviceMemory _defaultNormalMemory = VK_NULL_HANDLE;
    VkImageView _defaultNormalView = VK_NULL_HANDLE;
    VkImage _defaultDataNormalImage=VK_NULL_HANDLE;
    VkDeviceMemory _defaultDataNormalMemory=VK_NULL_HANDLE;
    VkImageView _defaultDataNormalView=VK_NULL_HANDLE;

    VkImage _defaultMRImage = VK_NULL_HANDLE;
    VkDeviceMemory _defaultMRMemory = VK_NULL_HANDLE;
    VkImageView _defaultMRView = VK_NULL_HANDLE;

    VkImage _defaultCubemapImage = VK_NULL_HANDLE;
    VkDeviceMemory _defaultCubemapMemory = VK_NULL_HANDLE;
    VkImageView _defaultCubemapView = VK_NULL_HANDLE;

    VkImage _defaultBRDFImage = VK_NULL_HANDLE;
    VkDeviceMemory _defaultBRDFMemory = VK_NULL_HANDLE;
    VkImageView _defaultBRDFView = VK_NULL_HANDLE;

    VkSampler _defaultSampler = VK_NULL_HANDLE;
    std::array<VkSampler, PBR_SAMPLER_CODE_COUNT> _pbrSamplers = {};

    // Handle pools
    HandlePool<InternalBuffer, HandleType::Buffer> _bufferPool;
    std::atomic<uint64_t> _bufferLayoutGen{1};   // [JSSBO-CD] see bufferLayoutGen()
    HandlePool<InternalTexture, HandleType::Texture> _texturePool;
    HandlePool<InternalMaterial, HandleType::Material> _materialPool;

    enum class MaterialOperationType : uint8_t { Update, Rebind };
    struct MaterialOperation {
        MaterialOperationType type = MaterialOperationType::Update;
        MaterialHandle material = INVALID_MATERIAL;
        MaterialParams params = {};
        TextureHandle oldTexture = INVALID_TEXTURE;
        TextureHandle newTexture = INVALID_TEXTURE;
    };
    // The mutex protects producer append and drain swap only. Pool access and
    // Vulkan work happen after the engine thread releases it.
    std::mutex _materialOperationMutex;
    std::vector<MaterialOperation> _materialOperations;

    // P8a-2: Resource counters
    uint32_t _bufferAllocCount = 0;
    uint32_t _textureAllocCount = 0;
    uint32_t _materialAllocCount = 0;
    uint32_t _descriptorSetAllocCount = 0;
    uint32_t _descriptorSetMax = 0;
    // [POOLFULL] one line per filling of the pool, not one per part (createMaterial, under its caller's lock).
    uint64_t _materialRefusedTotal = 0;
    uint64_t _materialRefusedAtLine = 0;
    uint32_t _materialRefusedAtCount = 0;   // materials alive at the last refusal, 0 = nobody waits
    bool     _poolNearSaid = false;
    uint32_t _poolFullSaidAt = 0;           // materials alive when the "no room" line was printed, 0 = not printed
    void     noteMaterialRefused(VkResult answer);
    // Host-RAM churn instrument (2026-07-03): monotonic cumulative image-create
    // counter. Bumped alongside every _textureAllocCount++ create site; NEVER
    // decremented. atomic — createTextureBatch runs off the render thread.
    std::atomic<uint64_t> _textureCreateCumulative{0};

    // Session-17 Option E: material-destroy queue state
    struct PendingMaterialDestroy {
        MaterialHandle handle;
        uint32_t notBeforeFrameIdx;  // destroy only when _destroyQueueFrameIdx >= this
    };
    std::mutex _matDestroyQueueMutex;
    std::vector<PendingMaterialDestroy> _pendingMaterialDestroy;
    uint32_t _destroyQueueFrameIdx = 0;
    uint64_t _descriptorSetCreatedTotal = 0;
    uint64_t _descriptorSetDestroyedTotal = 0;
    uint32_t _descriptorDestroyFailureCount = 0;

    // P10E: Buffer memory pool — reduces vkAllocateMemory from 8K+ to ~10
    struct MemoryPoolBlock {
        VkDeviceMemory memory = VK_NULL_HANDLE;
        uint32_t capacity = 0;
        uint32_t offset = 0;       // next free byte (linear bump allocator)
        uint32_t refCount = 0;     // live buffers using this block
        void* mapped = nullptr;    // persistently mapped
    };
    static constexpr uint32_t BUFFER_POOL_BLOCK_SIZE = 32 * 1024 * 1024; // 32MB per block
    std::vector<MemoryPoolBlock> _bufferMemPool;
    uint32_t _bufferMemPoolType = UINT32_MAX; // memory type index, set on first alloc

    // Leak-fix (2026-06-25) Step 2 — residual bump-pool hard CEILING. The bump
    // pool (poolAllocate) historically minted new 32MB HOST_VISIBLE blocks with
    // NO total-bytes cap, the root of the DRAW_DIST=128 dense-TestVenue ~33GB untracked
    // HOST_VISIBLE growth. With the host-atlas spill (Step 1) in front of it, the
    // bump pool should now see near-zero traffic; this cap is the belt-and-
    // -suspenders safety net for genuinely-oversized single buffers (size > host
    // atlas capacity) or both-atlases-full. On cap, poolAllocate returns -1 (the
    // already-audited graceful INVALID_BUFFER currency; every consumer 0-guards,
    // mesh upload simply retries next frame). Env-tunable via
    // OPENGIRL_BUFFER_POOL_CAP_MB (default 1024MB).
    static constexpr uint64_t BUFFER_POOL_DEFAULT_CAP_BYTES = 1024ull * 1024 * 1024; // 1024MB
    uint64_t _bufferMemPoolLiveBytes = 0;  // sum of live-block capacities (minted, not yet freed)
    uint64_t bufferPoolMaxBytes() const;   // env-cached BUFFER_POOL_MAX_BYTES (see .cpp)

    // Leak-fix (2026-06-25) Step 3 — telemetry. Cumulative bytes routed into the
    // bounded host atlas by the createBuffer spill (Step 1). Distinguishes
    // "spill went to the bounded host atlas (good)" from "spill fell to the
    // unbounded bump pool (leak)" in the eyes-free soak.
    uint64_t _hostSpillBytes = 0;

    int32_t poolAllocate(uint32_t size, uint32_t alignment, uint32_t& outOffset);
    void poolFree(int32_t blockIndex);
    void cleanupBufferMemPool();

    // Static batching: vertex/index buffer atlas
    // Suballocates from large shared VkBuffers so all scene draws share
    // the same VB/IB binding, enabling draw call reduction via multi-draw indirect.
    struct AtlasBuffer {
        VkBuffer buffer = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;
        void* mapped = nullptr;
        uint32_t capacity = 0;
        uint32_t initialCapacity = 0; // original reserve ceiling; never moves when growth appends
        SparseAtlasStorage sparse;
        uint32_t nextOffset = 0;   // bump allocator next free byte
        uint32_t allocCount = 0;   // live allocations (reset when 0)
        uint32_t alignment = 1;    // per-allocation byte alignment
        // Phase A: free-list of reclaimed regions, ordered by offset for O(log n)
        // coalescing. Populated by atlasFree on destroyBuffer; scanned first by
        // atlasSuballocate before bump-pointer fall-through.
        std::map<uint32_t, uint32_t> freeList; // offset -> size
        std::mutex mutex;                      // protects nextOffset, allocCount, freeList
        // Phase B trigger signal: monotonic count of UINT32_MAX returns from
        // atlasSuballocate. Polled by Haskell mesh-cache LRU each frame; when
        // it ticks up, eviction action runs to release oldest entries via
        // c_mesh_buffers_release.
        std::atomic<uint64_t> fullCount{0};
        // Atlas carve (2026-07-01, demand-driven compaction redesign): the LARGEST
        // suballoc size that failed the NORMAL-region search since the carve pass
        // last consumed it (atlasConsumeFailedDemand, exchange-0). Written in
        // atlasSuballocate's FULL branch under atlas.mutex; atomic because the
        // carve pass consumes lock-free from the render thread while decode
        // workers fail allocs concurrently.
        std::atomic<uint32_t> failedDemandMax{0};
        // Carve-hole spill guard: while the carve pass is manufacturing a hole of
        // N bytes (set by mesh_cache_run_atlas_compaction_impl, TTL-cleared there),
        // the sub-HUGE spill floor is raised to max(HUGE_RESERVE_FLOOR, N) so a
        // small spill alloc cannot nibble the hole below the waiting alloc's size
        // before its retry lands (observed class: 5.2MB rigged vb vs 4MB floor).
        std::atomic<uint32_t> carveGuardBytes{0};
        // R1 (2026-07-03 fragmentation repair): persistent demand-adaptive HUGE
        // floor — session high-water of the largest NATIVE-HUGE (startClass==
        // lastClass) alloc size. The sub-HUGE spill floor becomes
        // max(HUGE_RESERVE_FLOOR, carveGuard, hugeDemandHW) so steady-state
        // spill can never shave HUGE's largest hole below the largest alloc
        // class that actually lives there (observed dd=64: 5.2MB rigged vb vs
        // the fixed 4MB floor = maxContig pinned 3-7MB, FULL-forever regime,
        // 13k evictions/1600f + the 2Hz item-blink).
        std::atomic<uint32_t> hugeDemandHW{0};
        // R0 (2026-07-03): spill-path landing counters for FULL-line telemetry —
        // decomposes cross-zone pollution (fwd = phase-1 into a larger zone,
        // back = phase-2 into a smaller zone, bypass = final unguarded HUGE).
        std::atomic<uint32_t> spillFwd{0};
        std::atomic<uint32_t> spillBack{0};
        std::atomic<uint32_t> spillHugeBypass{0};
        // R2 (2026-07-03 two-ended bump): count of top-cursor retreats — a freed
        // top-down SPILL block that sat exactly at topOffset grows the virgin gap
        // back upward (mirror of the bottom bump-retreat). FULL-line telemetry.
        std::atomic<uint32_t> topRetreatCount{0};
        // Warm-tier async rework COMMIT-2 (2026-06-07): device-atlas PROMOTE
        // RESERVE. A contiguous slice carved off the TOP of the atlas at init
        // [reserveBase, capacity) that the COLD-LOAD suballoc path (createBuffer /
        // allocAtlasSlotForTier useHostAtlas=false NORMAL call) can NEVER touch —
        // only the promote retry path draws from it (atlasSuballocate
        // fromReserve=true). Refilled by FIF-deferred demote frees routed back into
        // reserveFreeList by atlasFree (offset >= reserveBase). So a turn-back
        // re-promote into a 95%-full atlas need not wait on the just-freed (FIF-
        // deferred, not-yet-available-this-frame) NORMAL slot. Env
        // OPENGIRL_TIER_RESERVE_MB (default 8; =0 => reserveCapacity=0 =>
        // reserveBase=capacity => normal bump ceiling=capacity => all frees route
        // to the normal freeList => BYTE-IDENTICAL to commit-1). Allocations never
        // straddle reserveBase (normal ceiling==reserveBase, reserve floor==
        // reserveBase, reserveBase is alignment-aligned) so the two regions and
        // their free-lists are disjoint and never coalesce across the boundary.
        uint32_t reserveCapacity = 0;   // bytes in the reserve region (0 = disabled)
        uint32_t reserveBase = 0;       // first byte of the reserve (== capacity when disabled)
        uint32_t reserveNextOffset = 0; // bump pointer within the reserve
        std::map<uint32_t, uint32_t> reserveFreeList; // offset -> size, reserve region only

        // SIZE-CLASS SLAB ZONES (2026-06-16, atlas-fragmentation fix). The normal
        // region [0, reserveBase) is tiled into 4 contiguous + disjoint size-class
        // zones so a building (LARGE/HUGE) mesh always finds a contiguous slot and
        // can NEVER be checkerboard-fragmented by small (avatar) allocations. A mesh
        // of size s allocates from the FIRST class whose maxBytes >= s; a freed slot
        // returns ONLY to its own zone's freeList (the disjoint-zone invariant — base
        // and ceiling are alignment-aligned and a block lies wholly in one zone — keeps
        // coalescing within-zone, exactly like the reserve split). Allocs ROUTE to
        // their size-appropriate zone FIRST, so while no zone is saturated the slab
        // separation that cured the cold-load crowd checkerboard holds. This is NOT a
        // "zero-spill" guarantee (an earlier comment overstated it): fall-forward fires
        // per-ZONE, so a SMALL/MED zone that saturates mid-burst CAN spill into a larger
        // zone even while the atlas as a whole is far from full. The honest invariant is
        // (1) spill happens ONLY after the alloc's own zone genuinely saturates, (2) the
        // result is STRICTLY LESS fragmentation than the pre-slab single region, and
        // (3) the HUGE building reservoir is FLOOR-PROTECTED (atlasSuballocate) so a
        // late-arriving cold-load building always still finds a contiguous slot. Under
        // pressure an alloc falls FORWARD through larger zones (HUGE floor-guarded),
        // then as a last resort BACKWARD through smaller zones, then unguarded into HUGE
        // rather than thrash (2026-06-16 TP-regression fix: the earlier hard clamp
        // rejected SMALL/MED allocs while larger zones had free space, stranding ~34MB on
        // the first dense-region TP and thrashing the cache forever so the destination
        // never loaded). The reserve slice [reserveBase, capacity) is untouched by zones.
        // Risk-identical to the reserve split: an alloc's atlasOffset never changes,
        // so this is a CPU-only allocator-strategy change with ZERO data movement and
        // ZERO device-lost surface (the draw build recomputes vertexOffset =
        // atlasOffset/stride fresh every frame).
        struct SizeClass {
            uint32_t base = 0;       // first byte of this zone (alignment-aligned)
            uint32_t ceiling = 0;    // one-past-last byte (== next zone's base)
            uint32_t nextOffset = 0; // bump pointer within the zone
            uint32_t topOffset = 0;  // ceiling-down cursor for SPILL allocs (== ceiling when no spill / feature off)
            std::map<uint32_t, uint32_t> freeList; // offset -> size, this zone only
            uint32_t maxBytes = 0;   // a mesh of size s picks the first class maxBytes >= s
            // ATLAS RAILS (2026-08-04, cliffroom arc): per-zone APPROACH-witness latch.
            // bit0 = the 95% line has been reported, bit1 = the 99% line has been
            // reported. Both clear when the zone falls back below 90% (hysteresis), so a
            // zone that oscillates across a threshold reports once per genuine crossing
            // instead of once per allocation. Guarded by AtlasBuffer::mutex like every
            // other SizeClass field.
            uint8_t witnessLatch = 0;
        };
        std::array<SizeClass, 4> classes;
        SizeClass growth; // disjoint appended region; original slabs/reserve stay at their addresses
        // [ATLAS-SHRINK] (2026-09-13) quarantined sparse chunks. A chunk whose whole
        // range is FREE in this allocator is carved out as a PLACEHOLDER allocation
        // (so nothing can be placed there), aged one shrink tick, then its device
        // memory is released back to the driver. LIFO: the most recently carved
        // placeholder is always the one restored first, so top-cursor carves retreat
        // cleanly. Each portion records how it was carved so restore is exact.
        struct QuarantinePortion {
            uint8_t  zone = 0;      // 0-3 = size class, 4 = growth
            uint8_t  mode = 0;      // 0 = free-list split, 1 = top-cursor carve,
                                    // 2 = bottom-cursor carve, 3 = growth ceiling carve
            uint32_t lo = 0, hi = 0;
        };
        struct Quarantine {
            uint32_t chunk = 0;             // SparseAtlasStorage chunk index
            uint32_t lo = 0, hi = 0;        // the chunk's byte range
            uint64_t frame = 0;             // tick it was carved
            bool     released = false;      // device memory returned to the driver
            std::vector<QuarantinePortion> portions;
        };
        std::vector<Quarantine> quarantine;  // guarded by AtlasBuffer::mutex for the
                                             // allocator half; the release/recommit
                                             // half is engine-thread only
        uint64_t shrinkLastRecommitFrame = 0;  // hysteresis: no release soon after a recommit
        uint64_t shrinkReleasedTotalMB = 0;    // witness counters
        uint64_t shrinkRecommitTotalMB = 0;
        uint64_t shrinkLastIdleCarveFrame = 0; // ROUND 4c: idle carve rate limit (one chunk per ~5 s)
        // ===== ROUND 5 [ATLAS-COMPACT] idle sparse-atlas compaction (2026-09-14) =====
        // After round 4d the owner's 3070 holds 60 resident 32 MB chunks for 250 MB of
        // live vertex data: no chunk is ever FULLY free, so the 4c idle carve can never
        // take one and 1.66 GB stays bound-but-free. Round 5 MOVES the few live ranges
        // out of the emptiest resident chunk (the 2026-07-25 relocation primitive) until
        // that chunk IS fully free, and then the 4c carve takes it.
        //
        // THE THREAD SPLIT IS THE WHOLE DESIGN. The allocator/chunk/quarantine state is
        // engine-thread-owned (PIN_ENGINE: shrinkAtlasIfNeeded); the live-mesh registry
        // and the relocation drain are render-thread-owned (PIN_RENDER: mesh_cache +
        // processPendingRelocations). Neither may touch the other's containers, so the
        // handshake is these atomics and nothing else:
        //   engine  : picks a target chunk, publishes [lo,hi) in `compactTarget`, state=1
        //   render  : takes the target (state 1->2, compactTarget cleared), walks
        //             g_live_meshes, enqueues relocations, reports enqueued/bytes
        //   render  : processPendingRelocations executes them and credits
        //             compactMovedBytes/Regions for every move OUT of [lo,hi)
        //   engine  : when the relocation queue is empty again, closes the pass, prints
        //             the witness, and hands an emptied chunk to the existing carve.
        std::atomic<uint64_t> compactTarget{0};        // (lo | uint64(hi)<<32); 0 = none published
        std::atomic<uint32_t> compactTargetChunk{UINT32_MAX};
        std::atomic<uint32_t> compactState{0};         // 0 idle, 1 published, 2 draining
        std::atomic<uint32_t> compactBudget{0};        // bytes the render pass may enqueue
        std::atomic<uint32_t> compactEnqueued{0};      // regions handed to the reloc queue
        std::atomic<uint64_t> compactEnqBytes{0};
        std::atomic<uint64_t> compactMovedBytes{0};    // bytes moved OUT of the window
        std::atomic<uint32_t> compactMovedRegions{0};
        std::atomic<uint32_t> compactDisabled{0};      // latched by an oracle mismatch
        uint64_t compactPassNo = 0;                    // engine thread only, below here
        uint64_t compactLastPassFrame = 0;
        uint32_t compactWaitTicks = 0;                 // ticks the published target went untaken
        uint32_t compactPassesOnChunk = 0;             // consecutive passes on the same chunk
        uint32_t compactLastChunk = UINT32_MAX;
        uint64_t compactChunksFreed = 0;
        uint64_t compactMovedTotalBytes = 0;
        uint64_t compactTargetLiveAtOpen = 0;          // to detect the allocator REFILLING it
        uint64_t compactSkipClearedFrame = 0;
        std::vector<uint32_t> compactSkip;             // chunks that refused to empty
        // ATLAS RAILS: how many times the exhaustion exit has fired since the last
        // [ATLAS-FULL] alarm was printed. The pre-existing detailed `[Atlas] ... FULL`
        // line is left exactly as it was (analysis scripts parse and COUNT it), but at
        // 16,259 events in one soak it is forensics, not an alarm. This drives a
        // separate, rate-limited, unmissable line. Written under atlas.mutex.
        uint64_t witnessFullSeen = 0;
    };
    // ATLAS RAILS: human-readable zone names for the witness lines. A witness that
    // says "class 2" makes the reader go and look up the tiling; one that says LARGE
    // does not.
    static const char* atlasClassName(uint32_t c) {
        static const char* kNames[4] = {"SMALL", "MED", "LARGE", "HUGE"};
        return (c < 4) ? kNames[c] : "?";
    }
    // ATLAS RAILS: fires the approach witness for one zone after a successful
    // allocation. O(1) in the common case — the virgin bump gap is an exact upper
    // bound on how full the zone can be, so while it exceeds 10% of the zone the
    // function returns immediately without touching the free-list. Must be called
    // with atlas.mutex HELD.
    void atlasWatchClass(AtlasBuffer& atlas, uint32_t c, const char* atlasName);
    // ATLAS RAILS: the rate-limited [ATLAS-FULL] alarm. `tier` names what absorbed the
    // allocation after the device atlas refused it — this is the half the allocator
    // itself cannot know, and the half that decides whether the user sees anything.
    void atlasFullWitness(AtlasBuffer& atlas, const char* atlasName,
                          uint32_t startClass, uint32_t size, const char* tier);
    // ATLAS RAILS: effective atlas sizes. Normally the VERTEX_ATLAS_SIZE /
    // INDEX_ATLAS_SIZE constants; overridden by OPENGIRL_ATLAS_TEST_MB, which exists
    // ONLY so the witnesses above can be demonstrated firing on a synthetic
    // low-ceiling run without waiting for a genuine dense-region exhaustion.
    //
    // 2026-08-10: there are now TWO override paths, and they are not the same thing.
    //   OPENGIRL_VERTEX_ATLAS_MB / OPENGIRL_INDEX_ATLAS_MB = REAL operator dials
    //     (opt-OUT of the shipped constants; no banner, numbers stay meaningful).
    //   OPENGIRL_ATLAS_TEST_MB                              = the synthetic-witness
    //     knob; still wins over both, still prints the "PERFORMANCE NUMBERS ARE
    //     MEANINGLESS" banner. Never ship a measurement taken under it.
    static uint32_t vertexAtlasSize();
    static uint32_t indexAtlasSize();
    // Resolves OPENGIRL_ATLAS_TEST_MB once (0 = not set = ship the constants). A member
    // rather than a file-static so its banner can name the shipped sizes it replaces.
    static uint32_t atlasTestMB();
    // [ATLAS-SMALL] (lane-PUMP 2026-10-19; atlas_va_policy.h isSmall): the small-card class, decided once in
    // initAtlasBuffers. false before the atlases exist. Published as Renderer_GetVramScale flags bit 0x40, so it
    // is PUBLIC (renderer_api.cpp reads it); the members around it keep their access.
public:
    static bool atlasSmallClass();
private:
    // Slab zone count + max-bytes thresholds (a mesh of size s goes to the first
    // class whose maxBytes >= s). Same thresholds for both atlases; the per-atlas
    // byte BUDGET (how much of [0,reserveBase) each zone gets) differs — see
    // createAtlas (vertex skews large, index skews small).
    static constexpr uint32_t ATLAS_NUM_CLASSES = 4;
    // !! NOT FINAL (2026-08-10, ship-retention branch) -- STAGED, NOT GATED.
    // 1536 -> 2048MB is the arm-B half of the B+C retention package measured
    // 2026-08-09 (_VRAMSPEND_RESULT.md). Arm B ALONE is worthless (frame time flat,
    // treadmill null); arm C alone (frustum grace at the stock atlas) is actively
    // HARMFUL (atlasFullCt 702 vs a control 76-142, the 0.92 valve firing 1345x).
    // They ship together or not at all. The 20s-grace configuration then FAILED its
    // soak -- the -15.2% frame win decays to -8.3% by 13k frames as the atlas climbs
    // toward the self-disarm valve -- so this constant is staged behind the E1 (10s
    // grace) verdict. IF E1 FAILS, REVERT THIS LINE, INDEX_ATLAS_SIZE BELOW, THE
    // mesh_cache.cpp DEMOTE_PICK_PROMOTE_GRACE_DEFAULT, AND THE MeshEviction.hs
    // grace/visHistoryK DEFAULTS AS ONE UNIT.
    //
    // Measured cost: +597MB device commit together with INDEX_ATLAS_SIZE=341 --
    // 66.5% -> 78.5% of the 5400MB DRIVER budget (not 6144: the card reserves
    // ~744MB). Safe ceiling 85% = 4590MB; DEVICE-LOST band starts at 90.6%.
    // Four legs at this size: vramPct max 76.7-78.6%, 0 TDR, 0 geometry dropped.
    // Runtime opt-out: OPENGIRL_VERTEX_ATLAS_MB=1536 restores the old value.
    //
    // HISTORY CARRIED FORWARD FROM THE 1536 CONSTANT (do not lose this):
    // 2026-06-02 bump 1024->1536 = the s40 "1.5GB middle-ground"; frustum-residency
    // + visHistoryK=8 cut the working set but fast movement through dense FSI @
    // DD=128 still hit v=94% -> BYPASS = black shards; nvJPEG2000 freed ~2.6GB VRAM
    // so +512MB was paging-safe. ((b)-balanced 2x.) s40 Phase 2 attempted THIS SAME
    // 2048MB bump to eliminate eviction-churn and hit a VRAM-paging cliff at 8GB
    // GPUs (-58% wall fps despite atlas-FULL->0 + churn->0); reverted. That cliff
    // was measured on a machine carrying ~1.1GB of texture bytes; the INC-2b clamp
    // has since cut texTrueMB to ~768, which is why the 2026-08-09 re-measurement
    // was legitimate rather than a repeat of a settled question.
    static constexpr uint32_t VERTEX_ATLAS_SIZE = 2048u * 1024u * 1024u; // 2048MB DEVICE_LOCAL. Value history + revert conditions: the block above.
    // !! NOT FINAL with VERTEX_ATLAS_SIZE above -- same unit, same revert.
    // 256 -> 341MB is not a free choice: the gated arm reached 2048MB vertex via
    // OPENGIRL_ATLAS_TEST_MB=2048, whose index size is derived as mb/6 = 341MB.
    // Shipping 2048/256 would ship a ratio nobody measured. The +597MB ceiling
    // arithmetic already includes this 85MB.
    // Runtime opt-out: OPENGIRL_INDEX_ATLAS_MB=256.
    static constexpr uint32_t INDEX_ATLAS_SIZE  =  341u * 1024u * 1024u; // 341MB DEVICE_LOCAL ((b)-balanced 4x per index-bottleneck)
    static constexpr uint32_t PBR_VERTEX_STRIDE = 52;  // sizeof(PBRVertex)
    static constexpr uint32_t INDEX_ALIGNMENT   = 4;   // covers both uint16 and uint32

    AtlasBuffer _vertexAtlas;
    AtlasBuffer _indexAtlas;
    BufferHandle _vertexAtlasHandle = INVALID_BUFFER;
    BufferHandle _indexAtlasHandle = INVALID_BUFFER;

    struct PendingStagingCopy {
        VkBuffer staging;
        VkDeviceMemory stagingMem;
        BufferHandle owner;
        VkBuffer dstBuffer;
        uint32_t dstOffset;
        uint32_t size;
        uint32_t stagingCap;   // R47 Fix B: allocated capacity of `staging` (bucket size);
                               // 0 = not pooled (oversize) => destroy on release
    };
    std::vector<PendingStagingCopy> _pendingAtlasCopies;
    std::mutex _pendingAtlasMutex;

    // ---- Mesh staging buffer pool (R47 Fix B, 2026-08-18) -------------------
    // Recycle the per-mesh HOST_VISIBLE transfer-src staging buffer instead of
    // paying vkCreateBuffer + vkAllocateMemory + vkBindBufferMemory PER MESH
    // (the size-independent arrival-burst tail cost, MESHCREATE §1.1). The
    // recycle point is processPendingAtlasCopies' existing destroy site, which
    // runs AFTER endSingleTimeCommands' vkQueueWaitIdle (vk_context.cpp:328) --
    // so a returned buffer's last upload is provably complete and a plain
    // free-list is safe with NO VkFence (the wait-idle IS the completion
    // barrier). See _STAGINGPOOL_PREREG_2026-08-18.md §2. Distinct resource
    // class from both the texture _stagingPool ring and the atlas blocks.
    struct MeshStagingBuf {
        VkBuffer buffer;
        VkDeviceMemory memory;
        uint32_t capacity;   // bucket-rounded allocated size
    };
    std::mutex _meshStagingPoolMutex;              // LEAF lock: no other lock held while it is
    std::vector<MeshStagingBuf> _meshStagingFree;  // idle recyclable buffers
    VkDeviceSize _meshStagingPoolBytes = 0;        // retained FREE bytes (kept under the cap)
    uint64_t _meshStagingHits = 0;                 // acquire served from the pool
    uint64_t _meshStagingMisses = 0;               // acquire needed a fresh vkAllocateMemory
    uint64_t _meshStagingReturned = 0;             // release -> pool
    uint64_t _meshStagingDestroyed = 0;            // release -> destroyed (over cap / oversize)
    uint64_t _meshStagingFlushLogN = 0;            // [MESHPOOL] witness cadence counter
    // acquire: buffer/memory set from the pool (wasPooled=true) or freshly
    // allocated via tryCreateVkBuffer (wasPooled=false). Returns VK_SUCCESS, or
    // the OOM VkResult of tryCreateVkBuffer on a fresh-alloc failure (caller
    // unwinds exactly as it did for the raw tryCreateVkBuffer).
    VkResult meshStagingAcquire(uint32_t size, VkBuffer& buffer, VkDeviceMemory& memory,
                                uint32_t& capacity, bool& wasPooled);
    // release: return to the free-list if under cap; else (cap==0 or over budget) destroy.
    void meshStagingRelease(VkBuffer buffer, VkDeviceMemory memory, uint32_t capacity);
    void cleanupMeshStagingPool();
    static uint32_t meshStagingBucket(uint32_t size);   // power-of-two bucket cap; 0 = oversize
    static bool meshStagingPoolEnabled();               // OPENGIRL_STAGING_POOL (default ON)

    // Atlas relocation queue (2026-07-25 contiguity arc). Handles only — the
    // InternalBuffer* is re-resolved on the render thread after the queue-idle
    // wait, because _bufferPool has NO mutex and decode workers call allocate()
    // concurrently, so a raw pointer must never be held across a submission.
    struct PendingRelocation {
        BufferHandle handle;
        uint32_t     avoidStart;   // reject a destination in [avoidStart, avoidEnd)
        uint32_t     avoidEnd;     // avoidEnd <= avoidStart => no constraint
    };
    std::vector<PendingRelocation> _pendingRelocations;
    std::mutex _pendingRelocMutex;
    uint64_t _relocCommitted = 0;   // moves that landed
    uint64_t _relocBytes     = 0;   // bytes copied device->device
    uint64_t _relocNoSlot    = 0;   // no destination hole (atlas genuinely full)
    uint64_t _relocSkipped   = 0;   // excluded: pending upload / stale / not device-atlas
    uint64_t _relocAborted   = 0;   // handle died or moved during the submission

    // PER-REASON SKIP BREAKDOWN (2026-07-31 unleash arc). `_relocSkipped` is a SUM
    // over seven distinct exits and the eyes7 club log made that unreadable:
    // `skipped=857 committed=65` — 85% of every selected block refused to move, and
    // the single counter could not say which of the seven did it, so the binding
    // ceiling could not be ranked without another arm. Same instrument-the-CONSUMER
    // rule that found ATLAS_CARVE_PROMOTE_EXCLUDE on its first run: one counter per
    // reason, printed on the line that already exists.
    uint64_t _relocSkPendingUp = 0;  // block's staging->atlas upload has not executed
    uint64_t _relocSkStale     = 0;  // handle died / no longer an atlas suballoc
    uint64_t _relocSkNotDev    = 0;  // host-atlas (Warm) suballoc, not a device slot
    uint64_t _relocSkTier      = 0;  // named by a staged/inflight tier copy
    uint64_t _relocSkAvoid     = 0;  // every destination landed inside the vacated window
    uint64_t _relocSkOverlap   = 0;  // disjointness assertion refused the move (bug guard)
    uint64_t _relocRingHits    = 0;  // [RELOC-RING] moves whose source upload rode a not-yet-retired frame
    // ROUND 5 MOVE ORACLE. Every relocation reads back 64 bytes of the head and 64 of
    // the tail of the payload from BOTH the source (before the copy executes) and the
    // destination (after it does), in the SAME command buffer as the move, and compares
    // them on the host after the queue-idle wait and BEFORE the source slot is freed.
    // `mism` must stay 0; OPENGIRL_ATLAS_COMPACT_NEGCTL=1 corrupts one moved dword so
    // the arm can be proven to fire.
    uint64_t _relocOracleChecked = 0;
    uint64_t _relocOracleMism    = 0;
    // A drain that has TAKEN its batch has already emptied _pendingRelocations while
    // its moves are still in flight. The compaction tick must not read "queue empty"
    // as "pass finished" in that window, so the drain publishes its own liveness.
    std::atomic<uint32_t> _relocDrainActive{0};
    uint64_t _relocOracleSkipped = 0;   // readback buffer unavailable
    VkBuffer       _relocOracleBuf    = VK_NULL_HANDLE;
    VkDeviceMemory _relocOracleMem    = VK_NULL_HANDLE;
    void*          _relocOracleMapped = nullptr;
    uint32_t       _relocOracleCap    = 0;   // bytes
    bool relocOracleEnsure(uint32_t bytes);  // render thread
    uint64_t _relocSkDevLost   = 0;  // batch dropped, device lost
    uint64_t _relocDestRetries = 0;  // extra suballocate calls spent dodging the window

    // BUDGET/SCHEDULING WITNESSES (2026-08-01 carve-budget fix). The drain used to
    // take the WHOLE queue behind one vkQueueWaitIdle, and used to pay a
    // standalone wait on every frame the staging queue happened to be empty.
    // Both are now bounded; these are how you tell the bound apart from silence.
    uint64_t _relocCarried          = 0;  // cum blocks left queued by the per-flush cap
    uint64_t _relocDeferredFlush    = 0;  // frames a batch waited for a NATURAL flush
    uint64_t _relocStandaloneFlushes= 0;  // starvation-escape flushes actually minted
    uint32_t _relocNoFlushFrames    = 0;  // consecutive no-staging frames, current run

    // Warm-tier async rework (2026-06-07): device<->host tier copies recorded into
    // the per-frame command buffer (NO synchronous vkQueueWaitIdle). Enqueued by
    // VulkanEngine::tierProcessTransitions (Phase 1), recorded by recordPendingTierCopies
    // (Phase 2), cleared on submit (onTierCopiesSubmitted) or re-recorded after a
    // mid-frame bail. PendingTierCopy stores raw VkBuffer (the atlas's stable handle),
    // NOT InternalBuffer* (the buffer pool reallocs and dangles interior pointers).
    struct PendingTierCopy {
        VkBuffer src;
        uint32_t srcOffset;
        VkBuffer dst;
        uint32_t dstOffset;
        uint32_t size;
    };
    std::vector<PendingTierCopy> _pendingTierCopies;   // staged at drain, not yet recorded
    std::vector<PendingTierCopy> _inflightTierCopies;  // recorded into the current frame, awaiting submit
    std::mutex _pendingTierMutex;

    // ---- Async atlas staging (map intervention #2 W2, 2026-09-07) --------------
    // The staging->atlas drain (processPendingAtlasCopies) can ride the per-frame
    // command buffer instead of paying a per-64MB-chunk vkQueueWaitIdle, exactly
    // like the warm-tier copies above. Gated behind OPENGIRL_ATLAS_ASYNC_STAGING
    // (default OFF => the proven synchronous path). Unlike PendingTierCopy, each
    // entry OWNS a host staging buffer that must be released ONLY after the frame
    // fence retires (the copy has executed): on submit the entry moves to a
    // per-frame-slot release ring drained at the next prepareFrame fence wait for
    // that slot (releaseRetiredAtlasStaging), where meshStagingRelease is then as
    // safe as the sync path's post-vkQueueWaitIdle release. These three vectors are
    // RENDER-THREAD-ONLY (staged in processPendingAtlasCopies, recorded/submitted/
    // released in the frame lifecycle — all render thread); no mutex needed, and
    // processPendingRelocations (render thread) reads _pendingAtlasStagingCopies /
    // _inflightAtlasStagingCopies in its exclusion set without one.
    // Reuses PendingStagingCopy (defined above) verbatim — same {staging, stagingMem,
    // owner, dstBuffer, dstOffset, size, stagingCap} the sync queue carries.
    std::vector<PendingStagingCopy> _pendingAtlasStagingCopies;   // validated-at-record, awaiting record
    std::vector<PendingStagingCopy> _inflightAtlasStagingCopies;  // recorded into current frame, awaiting submit
    std::array<std::vector<PendingStagingCopy>, FRAMES_IN_FLIGHT> _atlasStagingRelease;  // FIF-deferred staging release, keyed by recording slot
    static bool atlasAsyncStagingEnabled();   // OPENGIRL_ATLAS_ASYNC_STAGING (default OFF), read once
    // [ATLAS-COPY-FENCE lane M 2026-10-11] late flush of copies pushed after prepareFrame's stage point
    // (otherwise drawn unwritten for one frame). OPENGIRL_ATLAS_COPY_FENCE, default ON, =0 off.
    static bool atlasCopyFenceEnabled();
    // Copies the late flush took: written by the engine thread in the body, read by the render
    // thread after the handoff join (prepareFrame: compaction probe, relocation cadence).
    std::atomic<uint32_t> _atlasLateDrained{0};
    // NOTE: the record / submit / release / flush methods for this path are declared
    // in the PUBLIC section (near recordPendingTierCopies) — they are called from the
    // frame lifecycle in vk_engine.cpp and renderer_api.cpp.

    void initAtlasBuffers();
    void cleanupAtlasBuffers();
    // fromReserve=true draws from the device-atlas PROMOTE RESERVE region
    // (COMMIT-2). ONLY the promote retry path (allocAtlasSlotForTier device
    // branch) passes true; cold-load createBuffer always uses the default false.
    // R3 (2026-07-06): outReservedSize (device createBuffer path only) receives the
    // bucket-ROUNDED slot size and TRIGGERS the rounding; when nullptr (promote-reserve
    // + tier callers) no rounding happens => byte-identical legacy sizing.
    // quietOnFull=true suppresses the exhaustion exit's SIDE EFFECTS (fullCount++,
    // failedDemandMax CAS, the [Atlas] FULL line) while still returning
    // UINT32_MAX. Required for RELOCATION probes: a relocation that finds no
    // destination is not an unmet allocation — counting it would inflate
    // atlasFullCt (which is gate 3's own success metric) and re-arm the carve on
    // demand that no caller is actually waiting for.
    uint32_t atlasSuballocate(AtlasBuffer& atlas, uint32_t size, bool fromReserve = false,
                              uint32_t* outReservedSize = nullptr,
                              bool quietOnFull = false);
    void atlasFree(AtlasBuffer& atlas, uint32_t offset, uint32_t size);

    // Session-42 TAM Warm-tier S2: parallel HOST_VISIBLE atlas pair backing
    // the Warm tier of the mesh-cache architecture. See engine/host_atlas.h
    // + memory/project_tam_warm_tier_design.md §2 Option B + §3.
    //
    // Detected at init via hostAtlasDetectUmaMemoryType:
    //   - UMA_UNIFIED on integrated GPUs with shared system RAM (e.g., AMD
    //     Radeon 680M + 64 GB) → demote/promote becomes metadata-only
    //   - DISCRETE_SEPARATE on discrete GPUs (e.g., RTX 3070 8 GB) → real
    //     DEVICE→HOST DMA on demote, HOST→DEVICE on promote
    //
    // Sizes locked at 2 GB vertex / 512 MB index for S2 (both paths). UMA
    // bump to 4 GB / 1 GB is an A/-§10 refinement (5) for S3+ pending yeuph
    // per-refinement application call.
    static constexpr uint32_t HOST_VERTEX_ATLAS_SIZE = 2u * 1024u * 1024u * 1024u; // 2 GB HOST_VISIBLE
    static constexpr uint32_t HOST_INDEX_ATLAS_SIZE  =  512u * 1024u * 1024u;       // 512 MB HOST_VISIBLE
    HostAtlasBuffer  _hostVertexAtlas;
    HostAtlasBuffer  _hostIndexAtlas;
    HostAtlasPath_t  _warmTierPath          = HOST_ATLAS_PATH_UNINITIALIZED;
    uint32_t         _umaMemoryTypeIndex    = UINT32_MAX;   // valid iff path == UMA_UNIFIED
    VkDeviceSize     _umaHeapBytesDetected  = 0;            // diagnostic, valid iff UMA detected

    void initHostAtlasBuffers();
    void cleanupHostAtlasBuffers();
public:
    // T12FREEZE ARM A′ (2026-08-18): materialize both host atlases now, from
    // the login-complete boundary on the render thread. No-op unless
    // OPENGIRL_HOST_ATLAS_PREWARM=login. Idempotent.
    // PIN_RENDER — creates + maps Vulkan buffers.
    void prewarmHostAtlasBuffers();

    // Diagnostic: which Warm-tier path engine init landed on (0=uninit,
    // 1=UMA_UNIFIED, 2=DISCRETE_SEPARATE). Used by mesh_cache via the C API.
    HostAtlasPath_t getWarmTierPath() const { return _warmTierPath; }

    // Detected UMA heap size in bytes (0 if not UMA). Diagnostic for boot
    // logging + cohort harness assertions.
    VkDeviceSize getUmaHeapBytesDetected() const { return _umaHeapBytesDetected; }

    // Session-42 V2.0-style usage telemetry for the host atlases. Parallel to
    // getAtlasUsageStats; cohort harness will read both for tier-balance
    // verification at S4. O(freeList.size()) under each atlas's mutex.
    struct HostAtlasUsageSnapshot {
        uint32_t hostVertexUsedBytes;
        uint32_t hostVertexCapacity;
        uint32_t hostVertexLargestFreeContiguous;
        uint32_t hostIndexUsedBytes;
        uint32_t hostIndexCapacity;
        uint32_t hostIndexLargestFreeContiguous;
    };
    HostAtlasUsageSnapshot getHostAtlasUsageStats();
    // [TPFIX B] cumulative host-atlas allocations refused for room (vertex + index; the "[host_atlas] FULL" lines).
    // The WARM-eviction trigger and TP_SHED read its growth: FULL is a per-atlas bump/fragmentation fact that the
    // summed net-bytes usage (Trigger B's old signal) cannot see.
    uint64_t hostAtlasFullCount() const {
        return _hostVertexAtlas.fullCount.load(std::memory_order_relaxed)
             + _hostIndexAtlas.fullCount.load(std::memory_order_relaxed);
    }

    // Leak-fix (2026-06-25) Step 3 — bump-pool + host-spill telemetry. Sums the
    // live (memory != VK_NULL_HANDLE) blocks in _bufferMemPool × their capacity
    // (liveBytes/liveBlocks) and reports the cumulative host-spill volume
    // (hostSpillBytes). The single new signal that proves the fix in the soak:
    // "(A) working" = hostSpillBytes climbs + host-atlas evict fires + liveBytes
    // stays ≈ 0; "still leaking" = liveBlocks climbs unbounded.
    void getMemPoolStats(uint64_t& liveBytes, uint32_t& liveBlocks, uint64_t& hostSpillBytes);

    void processPendingAtlasCopies();
private:

    // P10E: Image memory pool — reduces per-texture vkAllocateMemory (~10ms each) to zero
    // VRAM residency: a freed sub-allocation region within a block, reusable by a
    // later allocate (without bumping the tail / growing the driver heap).
    struct FreeRegion { VkDeviceSize offset; VkDeviceSize size; };
    struct ImagePoolBlock {
        VkDeviceMemory memory = VK_NULL_HANDLE;
        VkDeviceSize capacity = 0;
        VkDeviceSize offset = 0;       // next free byte at the TAIL (bump pointer)
        uint32_t refCount = 0;         // live images using this block
        VkDeviceSize liveBytes = 0;    // sum of currently-allocated sub-region sizes (occupancy)
        std::vector<FreeRegion> freeRegions;  // reclaimed holes available for reuse (kept offset-sorted)
        bool draining = false;         // [VRAM-GOV] round 4: emptied by compaction, no new allocation
                                       // lands here until the destroy ring frees it (or the mark is lifted)
        uint64_t uafMaxLastUse = 0;    // [UAF-WIT] newest uafLastUse among residents released into it
        uint32_t uafRiskResidents = 0; // [UAF-WIT] residents released while unretired work still used them
    };
    static constexpr VkDeviceSize IMAGE_POOL_BLOCK_SIZE = 64 * 1024 * 1024; // 64MB per block
    std::vector<ImagePoolBlock> _imageMemPool;
    uint32_t _imageMemPoolType = UINT32_MAX; // memory type index, set on first alloc
    std::atomic<uint32_t> _imagePoolHeapIdx{UINT32_MAX};   // [GOV-YARDSTICK] its heap, published once with it
    int32_t imagePoolAllocate(VkDeviceSize size, VkDeviceSize alignment, VkDeviceSize& outOffset);
    void imagePoolFree(int32_t blockIndex, VkDeviceSize offset, VkDeviceSize size);
    void cleanupImageMemPool();

    // [UAF-WIT] destroy-path ledger. Written on the destroy path (render thread, engine
    // body idle); read by the per-window report and the device-lost dump.
    struct UafDeath {
        uint64_t image = 0, dataImage = 0, handle = 0, lastUse = 0, record = 0, completed = 0, callerFrame = 0;
        uint8_t uuid[16] = {};
        int32_t block = -1;
        bool reloc = false, risk = false;
    };
    struct UafBlockFree {
        uint64_t memory = 0, callerFrame = 0, record = 0, completed = 0, maxLastUse = 0;
        int32_t block = -1;
        uint32_t riskResidents = 0;
        bool risk = false;
    };
    static constexpr size_t kUafDeathRing = 4096;
    static constexpr size_t kUafBlockFreeRing = 64;
    std::mutex _uafMx;
    std::vector<UafDeath> _uafDeaths;
    size_t _uafDeathHead = 0;
    std::vector<UafBlockFree> _uafBlockFrees;
    size_t _uafBlockFreeHead = 0;
    std::atomic<uint64_t> _uafTexDestroyed{0}, _uafNearMissTex{0}, _uafNearMissReloc{0},
                          _uafBlockFreed{0}, _uafNearMissBlock{0}, _uafMaxLag{0};
    // [UAF-FIX] gate counters: marked, deferral checks that said "not yet", fallback binds of
    // retiring textures (all / in frustum <=2 frames before the request / within 60), stuck.
    std::atomic<uint64_t> _retireMarked{0}, _retireDeferred{0}, _retireFallbackBinds{0},
                          _retireFallbackVisStrict{0}, _retireFallbackVis60{0}, _retireStuck{0},
                          _retireFallbackVisStrictEvict{0}, _retireFallbackVisStrictRepl{0};   // [UAF-FIX r2] strict, by kind
    uint64_t uafCompletedNow(uint64_t lastUse);   // completed stamp, polled once when lastUse is newer
    void uafNoteDestroy(TextureHandle handle, InternalTexture& tex);
    void uafNoteBlockFree(int32_t blockIndex, ImagePoolBlock& block);
public:
    // [UAF-WIT] stamp a texture as used by the frame being recorded (engine thread). A
    // retiring texture is not stamped: every bind of it now samples the fallback.
    void uafStampTexture(TextureHandle handle) {
        if (auto* t = _texturePool.get(handle); t && !t->uafRetiring)
            __atomic_store_n(&t->uafLastUse, g_gpuRecordStamp.load(std::memory_order_relaxed), __ATOMIC_RELAXED);
    }
    // A GPU copy that really reads the image (mip-drop / relocation source): stamped even
    // when retiring, so the gate holds the memory until the copy's frame retires.
    void uafStampTextureForce(TextureHandle handle) {
        if (auto* t = _texturePool.get(handle))
            __atomic_store_n(&t->uafLastUse, g_gpuRecordStamp.load(std::memory_order_relaxed), __ATOMIC_RELAXED);
    }
    // [UAF-FIX] unpublish at the destroy request (render thread, engine body idle).
    void markTextureRetiring(TextureHandle handle, uint8_t vis);
    // [UAF-FIX] true once the completed stamp covers the texture's last recorded use.
    bool textureRetireReady(TextureHandle handle);
    // [UAF-FIX] a bind resolved this handle to the fallback: counted if it is retiring.
    void noteRetireFallback(TextureHandle handle);
    void uafReport(uint64_t callerFrame);          // per-window [UAF-WIT] counts line
    void uafDumpAtFault(uint64_t faultMemory);     // device-lost: ledger + residents of the faulting block
private:

    // P10E-S21: Material UBO MEMORY pool — pools VkDeviceMemory (the expensive alloc),
    // each material creates its own cheap VkBuffer bound to the pooled memory.
    // This avoids per-material vkAllocateMemory (~10ms) while keeping descriptor offset = 0.
    struct UBOPoolBlock {
        VkBuffer buffer = VK_NULL_HANDLE;      // shared buffer for all materials in block
        VkDeviceMemory memory = VK_NULL_HANDLE;
        void* mapped = nullptr;            // persistently mapped
        VkDeviceSize capacity = 0;
        VkDeviceSize offset = 0;           // next free byte (linear bump allocator)
        uint32_t refCount = 0;             // live materials using this block
    };
    static constexpr VkDeviceSize UBO_POOL_BLOCK_SIZE = 4 * 1024 * 1024;  // 4MB per block
    std::vector<UBOPoolBlock> _uboMemPool[FRAMES_IN_FLIGHT];
    VkDeviceSize _uboAlignment = 256;  // max(minUniformBufferOffsetAlignment, buffer memReqs.alignment)
    VkDeviceSize _uboSlotSize = 256;   // buffer memReqs.size — actual memory footprint per UBO
    uint32_t _uboMemoryType = UINT32_MAX; // compatible memory type, queried at init
    // FIF-arm audit 2026-07-30: was `(outOffset, outBuffer0, outMapped0, outBuffer1,
    // outMapped1)` — a TWO-FRAME signature. The pool STORAGE was already parameterized
    // (_uboMemPool[FRAMES_IN_FLIGHT], and the new-block path loops over FIF), but the
    // out-params could only ever hand back 2 mapped pointers, so at clock=3
    // InternalMaterial::uboMapped[2] stayed nullptr and frame 2 rendered every material
    // from an unwritten UBO. Now fills the whole per-frame array. The VkBuffer outs are
    // dropped: they were never read (writeMaterialDescriptors reads the pool block
    // directly, which is correctly parameterized).
    int32_t uboPoolAllocate(VkDeviceSize& outOffset, void* (&outMapped)[FRAMES_IN_FLIGHT]);
    void uboPoolFree(int32_t blockIndex);
    void initUBOPool();
    void cleanupUBOPool();

    // P10E: Async texture upload state
    struct PendingTextureUpload {
        VkBuffer stagingBuffer = VK_NULL_HANDLE;
        VkDeviceMemory stagingMemory = VK_NULL_HANDLE;
        std::vector<TextureHandle> handles;
        std::vector<VkDeviceSize> offsets;
        std::vector<VkDeviceSize> dataOffsets;
        bool usesPooledStaging = false;  // true = staging buffer is from persistent pool (don't free)
        /* TAM T2 per-item state, parallel to handles/offsets. Kept as its own
         * vector rather than fields on the texture so that a batch with no bakes
         * and no cache hits is byte-for-byte the old path (the vector is sized
         * but every entry is the zero default, and both consumers early-out on
         * `!isBake && !preEncoded`). */
        struct PerItemTAM {
            bool     isBake = false;      // tee this item's GPU-encoded blocks to disk
            bool     preEncoded = false;  // blocks came FROM disk: skip encode, copy from staging
            uint32_t bc7MipLevels = 0;    // only meaningful when preEncoded
            uint32_t bc7ByteLen = 0;      // payload length in the staging slot
            uint8_t  uuid[16] = {};
            int32_t  discardLevel = 0;
        };
        std::vector<PerItemTAM> tam;
    };
    PendingTextureUpload _pendingUpload;
    bool _hasPendingUpload = false;
    bool _callerFrameSkipped = false;   // [SKIPTEX] see setCallerFrameSkipped (PIN_RENDER)

    // [VRAM-GOV] mip-drop copies queued by downgradeTextureMips, recorded into the
    // frame command buffer by recordPendingMipDrops (engine thread) right after the
    // upload copies. src is still alive (the texture manager defer-destroys it).
    // ROUND 4: the VkImages are captured at queue time and re-checked at record time, so a
    // handle destroyed and RE-ISSUED in between (TP clear: 3,154 destroys, then the new
    // region's uploads take the same slots) is never copied through -- that was the
    // device loss at TP#2 on BoxName (run_vram4fix4: fault at a never-bound address).
    struct PendingMipDrop { TextureHandle src = INVALID_TEXTURE, dst = INVALID_TEXTURE; uint32_t drop = 0;
                            VkImage srcImage = VK_NULL_HANDLE, dstImage = VK_NULL_HANDLE; };
    std::vector<PendingMipDrop> _pendingMipDrops;
public:
    // TP / logout clear: every queued copy names images the drain is about to destroy.
    void clearPendingMipDrops() { _pendingMipDrops.clear(); }
private:
    int32_t _imagePoolAvoidBlock = -1;   // imagePoolAllocate skips this block while >= 0
    uint64_t _imagePoolMintRefused = 0;  // [VRAM-GOV no-mint, lane M 10-05] allocations refused a NEW block (IMAGE_POOL_NO_MINT)
    int8_t  _bc7TransferSrc = -1;        // -1 unknown, 0 no, 1 yes: BC7_SRGB optimal-tiling TRANSFER_SRC
    bool    bc7TransferSrcSupported();
    // [ATLAS-SHRINK] cross-thread shed signal (set by the texture governor).
    std::atomic<bool>     _atlasShedding{false};
    std::atomic<uint32_t> _atlasShedMB{0};
    std::atomic<bool> _atlasShedByDemand{false};   /* [ATLAS-P2b] the request is armed by texture demand, used <= target */
    std::atomic<bool> _atlasAssetsLoading{false};  /* [ATLAS-1b(b)] assets in flight (bridge, with hysteresis) */
    std::atomic<bool> _atlasOverBudget{false};     /* [ATLAS-1b(b)] governor used > budget: release as before */
    std::atomic<uint64_t> _atlasGovUsedBudget{0};  /* [IDXKEEP] (usedMB << 32) | budgetMB; 0 = no governor reading */
    std::atomic<uint32_t> _atlasGovTargetMB{0};    /* [IDXKEEP] witness only */
    // ROUND 3: shrink/recommit hold off for this many shrink ticks (8 frames each)
    // after init and after every TextureClearAll. 75 ticks ~= 600 frames.
    std::atomic<uint32_t> _atlasQuiesceTicks{75};
    // ROUND 3: the texture manager sets this while uploads are pending so the pool
    // never frees its last resident block only to mint another next frame.
    std::atomic<bool>     _keepLastPoolBlock{false};
    // Carve sparse chunk `chunkIdx` out of `a` as a placeholder if its whole range is
    // free. Under a.mutex inside. Returns false (no change) when any byte is live.
    bool atlasQuarantineChunk(AtlasBuffer& a, uint32_t chunkIdx, uint64_t frame);
    // The allocator half of the above on an explicit byte range (the self-test drives
    // it without a device). Under a.mutex inside.
    bool atlasQuarantineRange(AtlasBuffer& a, uint32_t chunkIdx, uint32_t lo, uint32_t hi, uint64_t frame);
    // Give the most recent placeholder back to the allocator (LIFO). Under a.mutex.
    void atlasRestoreQuarantineTop(AtlasBuffer& a);
    // ROUND 5 helpers, engine thread. Bytes of [lo,hi) that are FREE in the allocator
    // (free-list holes, virgin gaps, the reserve tail, alignment slop). Everything else
    // is an allocation -- a real slot or a quarantine placeholder -- which is exactly
    // the "live" the compaction picker must not place into. Caller holds a.mutex.
    static uint64_t atlasFreeBytesInRangeLocked(const AtlasBuffer& a, uint32_t lo, uint32_t hi);
    // Sum of the quarantine placeholders (engine thread owns the vector).
    static uint64_t atlasQuarantinedBytes(const AtlasBuffer& a);
    // One idle-compaction tick for `a`: close a finished pass, then maybe open one.
    void atlasCompactTick(uint32_t which, AtlasBuffer& a, uint64_t frame, bool shedding);
    // TP device-lost arc: record commands for _pendingUpload entries [begin,end)
    // into cmd (transitions + copies + mip blits + BC7 encode for that slice).
    // recordPendingTextureCopies = full range + finishPendingUpload.
    void recordPendingTextureCopiesRange(VkCommandBuffer cmd, int frameIndex,
                                         size_t begin, size_t end);
    // Epilogue: queue non-pooled staging for deferred cleanup + clear pending state.
    void finishPendingUpload(int frameIndex);

    // Font texture deferred upload (same pattern as _pendingUpload but separate)
    PendingTextureUpload _pendingFontUpload;
    bool _hasPendingFontUpload = false;

    // P10E-S20: Persistent staging buffer pool — eliminates per-batch vkAllocateMemory (~10ms)
    // Double-buffered (one per frame-in-flight) so CPU can write to one while GPU reads the other.
    struct StagingPoolBuffer {
        VkBuffer buffer = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;
        void* mapped = nullptr;          // persistently mapped
        VkDeviceSize capacity = 0;
        VkDeviceSize offset = 0;         // reset each frame after fence signals
        VkDeviceSize allocatedBytes = 0;
        bool inFlight = false; // cleared only by the existing frame/chunk retirement
    };
    /* [STAGING-MEASUREMENT] 2026-07-31: 64 -> 128MB DELIBERATELY AS AN INSTRUMENT, not as a
     * tuning. Both boxes pinned the high-water at exactly 64.00/64MB, which is the batch clamp
     * (MAX_STAGING_BYTES, derived from this) refusing to exceed the slot -- so the reading was
     * CENSORED and true demand was invisible. 128MB uncensors it; the permanent value gets set
     * from the uncensored peak plus headroom math, and this comment goes with it. Costs +64MB
     * host-visible against the 175MB reclaimed from MAX_TRANSFORMS today. */
    static constexpr VkDeviceSize STAGING_POOL_SIZE = 64 * 1024 * 1024;   // 64MB per slot
    StagingPoolBuffer _stagingPool[FRAMES_IN_FLIGHT];
    /* [STAGING-HW] peak bytes ever used in a single frame slot; render-thread only. */
    VkDeviceSize _stagingHighWater = 0;
    /* [STAGING-SKIP] cumulative textures dropped for want of staging space; render-thread only. */
    uint64_t     _stagingSkipTotalN = 0;
    uint64_t     _stagingDeferTotalN = 0;   /* [STAGING-DEFER] cumulative images pushed to a later batch */
    /* [STAGING-BATCH] submit-count witness: the discriminator between the churn-bytes and
     * submit-count hypotheses for the smoothness trade. Counted in BOTH arms. */
    uint64_t     _stagingBatchCount = 0;
    uint64_t     _stagingUploadCount = 0;
    VkDeviceSize _stagingUploadBytes = 0;
    VkDeviceSize _stagingSkipTotalBytes = 0;
    VkDeviceSize _stagingBudgetBytes = 0; // original pool allocation sum, never expanded
    bool acquireStagingSlot(VkDeviceSize bytes);
    void releaseStagingSlot(StagingPoolBuffer& slot);
    void initStagingPool();
    void cleanupStagingPool();
    // cleanupMeshStagingPool() declared with the mesh staging pool members above.

    // M1b-1: GPU BC7 encoder + per-frame DEVICE_LOCAL block scratch buffers. The
    // encoder writes BC7 blocks here (compute), then we copy blocks → BC7 images.
    // A batch's total blocks <= staging/4 <= 16MB (staging cap = 64MB,
    // RGBA texel→BC7 block = 4 bytes → 1 block per 4 texels = ¼ size), so 16MB is
    // a safe per-frame ceiling. Created in init(), destroyed in cleanup().
    BC7Encoder* _bc7Encoder = nullptr;
    // M1b-2: mip CHAIN adds ~1/3 over mip0 blocks, so bump the per-frame block
    // scratch to 32MB (mip0-only needed <=16MB for a 64MB staging batch).
    static constexpr VkDeviceSize BC7_BLOCK_BUFFER_BYTES = 32u * 1024u * 1024u; // 32MB
    // M1b-2: cap BC7 mip chain to 6 levels (footprint <= 2^5 = 32) so the encode
    // shader's per-invocation box-downsample loop (16 * footprint^2 reads) stays
    // bounded. Mips beyond this are dropped (tiny tail; minor minification only).
    static constexpr uint32_t MAX_BC7_MIPS = 6u;
    VkBuffer       _bc7BlockBuffers[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _bc7BlockMemory[FRAMES_IN_FLIGHT]  = {};
    void initBC7BlockBuffers();
    void cleanupBC7BlockBuffers();

    /* [BC7-SCRATCH] CLIFF-HEADROOM (2026-08-04): re-pricing the 64MB of DEVICE_LOCAL
     * block scratch after TAM INC-1's bake cache changed the encode traffic. Written
     * once per recorded batch in createTextureBatch; read on the [TEX-AUDIT] cadence.
     * Atomic because recording can run off the render thread. Read-only telemetry --
     * no sizing decision reads these. */
    std::atomic<uint64_t> _bc7ScratchHighWater{0};    // peak bytes of one batch
    std::atomic<uint64_t> _bc7ScratchBatches{0};      // batches that reached the guard
    std::atomic<uint64_t> _bc7ScratchIdleBatches{0};  // ... of which used ZERO scratch
    std::atomic<uint64_t> _bc7ScratchOverflows{0};    // ... of which hit the cap
    // RICH2 MAT1 [BC7-ROLES]: chains encoded vs role-1 chains no longer encoded for
    // a texture with no companion image (pre-MAT1 these were encoded and dropped).
    std::atomic<uint64_t> _bc7ChainsEncoded{0}, _bc7Role1Skipped{0}, _numericOnlyCreated{0};

    /* ---------------------------------------------------------------------
     * TAM T2 WRITE TEE — the readback ring.
     *
     * _bc7BlockBuffers is DEVICE_LOCAL, so the encoded blocks cannot be read
     * from the CPU. The tee records one vkCmdCopyBuffer per BAKE texture (NOT
     * the whole 32MB buffer -- bakes are a small subset of any batch, and
     * copying the whole scratch every frame would be a pointless PCIe cost)
     * into a HOST_VISIBLE mirror, and remembers which uuid owns which byte
     * range.
     *
     * FENCE ORDERING WITHOUT A NEW FENCE. Slot `fi` is drained at the TOP of
     * the next recording pass for that same slot, i.e. FRAMES_IN_FLIGHT frames
     * later. That is exactly the invariant _stagingPool already relies on
     * ("the pool buffer for _currentFrame is guaranteed free -- fence was
     * waited on"), so the tee inherits a proven ordering rather than inventing
     * one. Render-thread only; the writer thread never touches these.
     * --------------------------------------------------------------------- */
    struct BC7ReadbackEntry {
        uint8_t  uuid[16];
        int32_t  discardLevel;
        uint32_t width, height, mipLevels;
        VkDeviceSize byteOffset;   // into the readback slot
        uint32_t byteLen;
    };
    VkBuffer       _bc7ReadbackBuffers[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _bc7ReadbackMemory[FRAMES_IN_FLIGHT]  = {};
    void*          _bc7ReadbackMapped[FRAMES_IN_FLIGHT]  = {};  // persistently mapped
    std::vector<BC7ReadbackEntry> _bc7ReadbackPending[FRAMES_IN_FLIGHT];
    /* ⚠ HIGH-WATER PER SLOT, NOT PER CALL. recordPendingTextureCopiesRange is
     * called REPEATEDLY for one frame index by flushPendingUploadsChunked, each
     * chunk in its own fence-waited command buffer. A per-call offset restarting
     * at 0 makes chunk 2 overwrite chunk 1's readback bytes while chunk 1's
     * entries still point at those offsets -- the blocks then written to disk
     * belong to a different texture. That produced exactly one corrupted file in
     * 883 on the first oracle leg. Reset only in drainBC7Readback. */
    VkDeviceSize _bc7ReadbackUsed[FRAMES_IN_FLIGHT] = {};
    void initBC7ReadbackBuffers();
    void cleanupBC7ReadbackBuffers();
    // Drain slot `fi`'s entries from the PREVIOUS cycle into tam::store().
    void drainBC7Readback(uint32_t fi);

    /* =================================================================
     * CHUNKASYNC (2026-08-19, R73 / TXSPLIT rung 2b)
     * =================================================================
     * State for the async chunk-upload path. Prereg + guarantee mapping:
     * _CHUNKASYNC_PREREG_2026-08-19.md / _CHUNKASYNC_RESULT_2026-08-19.md.
     *
     * PIN classes, declared:
     *   - the chunk record/submit/signal path stays PIN_ENGINE (lane UNCHANGED;
     *     the wait is DELETED, not moved off-thread — no Haskell node changes
     *     lane, so PIN_SOLE_FORCER is not engaged);
     *   - awaitChunkUploads() is PIN_RENDER;
     *   - _chunkRetire arming→draining is PIN_SEQ(chunk-retire): entries are
     *     pushed in ascending timeline value and may be freed ONLY while
     *     value <= the semaphore's completed counter, ascending. A missed member
     *     is a command buffer freed while the GPU is still executing it;
     *   - _bc7BlockUsed[] is PIN_SEQ(bc7-block-cursor): monotonic within a frame,
     *     reset EXACTLY ONCE per frame at flush entry. Resetting it per chunk is
     *     the removed fence's old job and re-creates the WAR race.
     *
     * ⚠ _ctx->commandPool has NO mutex (VulkanContext carries only queueMx) and is
     * already touched by hs-render (createTextureBatch) and the engine thread. So
     * every chunk command buffer allocate AND free stays on the ENGINE thread,
     * exactly as before this rung. Do not move the free to the render thread. */
    VkSemaphore _chunkTimeline = VK_NULL_HANDLE;   // timeline; persistent, never destroyed mid-session
    uint64_t    _chunkTimelineNext = 0;            // engine-thread only, monotonic
    std::atomic<uint64_t> _chunkTimelineTarget[FRAMES_IN_FLIGHT];  // engine writes, hs-render reads
    bool        _chunkAsyncLive = false;           // flag AND device support
    struct ChunkRetire { VkCommandBuffer cmd; uint64_t value; };
    std::vector<ChunkRetire> _chunkRetire;         // engine-thread only, ascending by value
    /* G1: per-SLOT cumulative BC7 block cursor. Replaces the function-local
     * `runningBlocks = 0` that made chunk k+1 alias chunk k's blocks. Reset once
     * per frame at flush entry; only consulted when async is live, so the
     * OPENGIRL_CHUNK_ASYNC=0 arm is byte-identical to the pre-rung path. */
    uint32_t    _bc7BlockUsed[FRAMES_IN_FLIGHT] = {};
    /* Oracle O-2 grouping keys (engine-thread only; OPENGIRL_CHUNK_ORACLE=1).
     * _chunkOracleFlush increments once per flush = once per frame's upload, so
     * rows sharing a flushId are the chunks that must claim DISJOINT block
     * ranges. frameIndex is the FIF slot, not a frame number, which is why this
     * counter exists rather than reusing it. */
    uint64_t    _chunkOracleFlush = 0;
    uint32_t    _chunkOracleSeq = 0;
    void initChunkTimeline();
    void cleanupChunkTimeline();
    void retireChunkUploads();                     // engine-thread, check-not-wait

    // Staging buffers awaiting GPU completion before cleanup (legacy, kept for non-persistent path)
    struct StagingCleanup { VkBuffer buf; VkDeviceMemory mem; };
    // FIF-arm audit 2026-07-30: this was a HARDCODED 2 whose own comment claimed it
    // "matches MAX_FRAMES_IN_FLIGHT" — the unification's classify pass scoped it out
    // because it is spelled STAGING_FRAMES, not FRAMES_IN_FLIGHT. It is indexed by
    // `frameIndex % STAGING_FRAMES` where frameIndex is _currentFrame (the wrapped
    // engine slot), and drained in cleanupStagingBuffers() right after that slot's
    // fence wait. At clock=3 with the literal 2 the moduli disagree: slot 2's pushes
    // land in bucket 0 and are destroyed at slot 0's fence — one frame BEFORE slot 2
    // retires. Use-after-free on staging buffers. SHARED-CLOCK quantity; aliased.
    static constexpr int STAGING_FRAMES = kEngineFramesInFlight;
    static_assert(STAGING_FRAMES == kEngineFramesInFlight,
                  "staging cleanup ring is indexed by the engine frame slot and drained "
                  "under that slot's fence — it MUST equal the frame clock");
    std::vector<StagingCleanup> _stagingCleanup[STAGING_FRAMES];

    // Init helpers
    void initDescriptorSetLayouts();
    void initDefaultTextures();
    void initSceneUBO();
    void initLightSSBO();
    void initTransformSSBO();
    void initUuidHashSSBO();  // v2 Phase 2A.2
    void initXmatSSBOs();     // [SKMERGE-XMAT] matIndex + matTable staged pairs
    void initHoverPixelCounterSSBO();  // v2 Phase 2A.4
    void initHoverSetSSBO();           // 2026-09-13 whole-avatar hover set
    void initJointSSBO();
    void initJointOffsetSSBO();
    void initInvBindSSBO();        // OPENGIRL_GPU_SKIN_SPLIT (binding 10)
    void initInvBindOffsetSSBO();  // OPENGIRL_GPU_SKIN_SPLIT (binding 11)
    void initIndirectBuffer();
    void initDescriptorPool();

    // Material helpers
    void writeMaterialDescriptors(InternalMaterial* mat, int frame);
};

// [TEXANIM] once per frame on the owner thread, after the slot fence, the queued material drain and the deferred
// descriptor rewrites, before recording. Set by the draw builder (sl-engine-dll); null in library-only tests.
using MaterialFrameHook = void (*)();
extern MaterialFrameHook g_materialFrameHook;

