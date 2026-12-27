#pragma once

#include "renderer_types.h"
#include "vk_context.h"
#include "resource_manager.h"
#include "sl_ground_mix.h"

#include <vector>
#include <cstdint>
#include <cstddef>
#include <mutex>
#include <atomic>

// P5c: Heightmap terrain system with LOD and 4-layer splatting (cite: INT-ENV-001)
class TerrainSystem {
public:
    void init(VulkanContext* ctx, ResourceManager* resources);
    void cleanup();

    // Load heightmap data (gridsPerEdge x gridsPerEdge float array).
    // [TERRAIN-RETIRE] FREE, any caller thread: copies into a latest-wins pending slot only (no pool access,
    // no engine call). The VB/IBs are built on hs-render by applyPending at the next terrain update.
    void loadHeightmap(const float* data, uint32_t gridsPerEdge);

    // [TERRAIN-RETIRE] PIN_RENDER (hs-render, after the frame barrier, before updateLOD).
    // Steady state = one acquire load + one empty(): no lock, no allocation.
    bool hasPendingWork() const {
        return _pendingFlag.load(std::memory_order_acquire) || _paramsPendingFlag.load(std::memory_order_acquire)
            || _mixPendingFlag.load(std::memory_order_acquire) || !_retireWait.empty();
    }
    // Builds the newest pending heightmap (old set -> retire list) and frees retired sets whose freeAt passed.
    void applyPending(uint64_t frameNumber);

    // Set 4 terrain layer textures and create material
    void setTerrainTextures(TextureHandle layer0, TextureHandle layer1,
                            TextureHandle layer2, TextureHandle layer3);

    // Set terrain splatting parameters.
    // [TERRAIN-OFFTHREAD] FREE, any caller thread (Haskell's UDP receive thread calls it on RegionHandshake
    // and on the 256/256 LayerData fill): stores into the latest-wins pending slot only. The material write
    // (UBO + descriptor set of the current slot) happens in applyPending on hs-render, after prepareFrame's
    // fence wait, where updateMaterial's "current slot has retired" precondition actually holds.
    void setTerrainParams(float startHeight, float heightRange, float detailScale);

    // Set world-space translation applied to every terrain draw. Heightmap
    // geometry is built centered at (0,0,0); this offset is injected into
    // each DrawCommand.modelMatrix + worldCenter at updateLOD time so the
    // terrain can be positioned over an arbitrary SL region box without
    // rebuilding the vertex buffer.
    // [TERRAIN-OFFTHREAD] FREE, any caller thread: pending slot, applied in applyPending before updateLOD.
    void setTerrainOrigin(float x, float y, float z);

    // [SL-GROUND] The region's ground settings (8 corner values of the RegionHandshake) + its place on the grid:
    // from now on the four pictures lie where Second Life shows them (sl_ground_mix.h). FREE, any caller thread: the
    // noise (once per region) is computed HERE, on the caller's thread; hs-render only takes the finished table and
    // rebuilds the vertices in applyPending. OPENGIRL_SL_GROUND=0 = the old straight mix.
    void setGroundMix(const slground::Region& region);

    // Update LOD based on camera position, emit draw commands
    void updateLOD(const float cameraPos[3]);

    // Get draw commands for submission
    const DrawCommand* getDrawCommands() const { return _drawCommands.data(); }
    uint32_t getDrawCommandCount() const { return static_cast<uint32_t>(_drawCommands.size()); }

    // Debug info
    uint32_t getPatchCount() const { return TERRAIN_TOTAL_PATCHES; }
    const uint32_t* getLODDistribution() const { return _lodDistribution; }

    // Accessors
    MaterialHandle terrainMaterial() const { return _material; }

private:
    // [TERRAIN-OFFTHREAD] PIN_RENDER: writes the material (applyPending only).
    void applyTerrainParams(float startHeight, float heightRange, float detailScale);
    // [SL-GROUND] PIN_RENDER: does the ground on the GPU carry the Second Life mix? Then write what the shader needs.
    bool groundMixLive() const { return _mixOn && _mixSet && _gridsPerEdge == static_cast<uint32_t>(slground::kPoints); }
    void fillMaterialParams(MaterialParams& mp) const;

    VulkanContext* _ctx = nullptr;
    ResourceManager* _resources = nullptr;

    // Heightmap
    std::vector<float> _heightmap;
    uint32_t _gridsPerEdge = 0;

    // GPU resources
    BufferHandle _vertexBuffer = INVALID_BUFFER;
    BufferHandle _indexBuffers[TERRAIN_LOD_LEVELS] = {};
    uint32_t _indicesPerPatch[TERRAIN_LOD_LEVELS] = {};
    uint32_t _totalIndices[TERRAIN_LOD_LEVELS] = {};

    // Material
    MaterialHandle _material = INVALID_MATERIAL;

    // Per-frame draw commands
    std::vector<DrawCommand> _drawCommands;

    // Terrain params for material UBO
    float _startHeight = 0.0f;
    float _heightRange = 40.0f;
    float _detailScale = 1.0f / 16.0f;

    // World-space translation applied at updateLOD (Stage C coord-frame).
    float _worldOrigin[3] = {0.0f, 0.0f, 0.0f};

    // LOD per patch
    uint32_t _patchLOD[TERRAIN_TOTAL_PATCHES] = {};
    uint32_t _lodDistribution[TERRAIN_LOD_LEVELS] = {};

    // S51: per-patch min/max terrain elevation (engine Y), computed once at
    // heightmap load. Used to build a HEIGHT-CORRECT Hi-Z occlusion bounding
    // sphere per patch — see updateLOD. The original S50 sphere pinned the
    // vertical center to the flat region base Y (=0) with a horizontal-only
    // radius, so it never enclosed a hilly patch's geometry; the projected
    // center landed underground behind foreground occluders and the patch was
    // false-culled on small camera rotations (terrain blink-out, ocean below
    // showing through). These bounds re-center the tested point onto the patch.
    float _patchMinH[TERRAIN_TOTAL_PATCHES] = {};
    float _patchMaxH[TERRAIN_TOTAL_PATCHES] = {};

    // [TERRAIN-RETIRE] pending slot: written by loadHeightmap on any caller thread, taken by applyPending
    // on hs-render. _pendingMx is a LEAF lock: it guards only the _pending* fields below and nothing else
    // is called while it is held (the copy is made before the lock; the lock covers a swap + 3 scalars).
    std::mutex _pendingMx;
    std::vector<float> _pendingData;          // latest wins; swapped with _heightmap at apply
    uint32_t _pendingGrids = 0;
    uint32_t _pendingCalls = 0;               // calls folded into this pending copy (coalescing)
    std::atomic<bool> _pendingFlag{false};
    std::atomic<uint64_t> _loadCalls{0};      // cumulative loadHeightmap calls (any thread)
    // [TERRAIN-OFFTHREAD] params / origin pending slot, same LEAF lock (_pendingMx), latest wins.
    float _pendingParams[3] = {0.0f, 40.0f, 1.0f / 16.0f};
    float _pendingOrigin[3] = {0.0f, 0.0f, 0.0f};
    bool _pendingParamsSet = false;
    bool _pendingOriginSet = false;
    std::atomic<bool> _paramsPendingFlag{false};
    std::atomic<uint64_t> _paramCallsOffThread{0};   // setTerrainParams/Origin calls seen (any thread)

    // [SL-GROUND] pending slot, same LEAF lock (_pendingMx), latest wins.
    slground::Region _pendingMix;
    std::vector<slground::Cell> _pendingCells;   // empty = the place on the grid is still the last one handed in
    bool _pendingMixSet = false;
    double _pendingCellsMs = 0.0;                // time the caller's thread spent on the table, for the log line
    bool _cellsMade = false;                     // _cellsX / _cellsY hold the last place handed in
    uint32_t _cellsX = 0, _cellsY = 0;
    std::atomic<bool> _mixPendingFlag{false};
    // hs-render only (PIN_RENDER): what the vertices are built from.
    slground::Region _mix;
    std::vector<slground::Cell> _mixCells;
    bool _mixSet = false;
    bool _mixInMaterial = false;                 // the material says "Second Life mix" (follows groundMixLive())
    bool _mixOn = true;                          // OPENGIRL_SL_GROUND=0 turns it off (read once in init)

    // hs-render only (PIN_RENDER): retired sets wait kDeferredDestroyRing frames for in-flight frames.
    struct RetiredBuf { BufferHandle h; uint32_t bytes; uint64_t freeAt; };
    std::vector<RetiredBuf> _retireWait;
    uint64_t _loadBuilds = 0;                 // cumulative builds
    uint64_t _liveBytes = 0;                  // current set + retired-not-yet-freed
    uint32_t _vbBytes = 0;
    uint32_t _ibBytes[TERRAIN_LOD_LEVELS] = {};
    uint32_t _ibGrids = 0;                    // grid the IBs were built for (0 = never built); IB topology depends on it only

    // Private helpers
    void buildFromPending(uint32_t gridsPerEdge, uint32_t calls, uint64_t frameNumber);
    void drainRetired(uint64_t frameNumber);
    uint64_t currentSetBytes() const;
    void buildVertexBuffer();
    void buildLODIndexBuffers();
    void computePatchHeightBounds();  // S51: fill _patchMinH/_patchMaxH from heightmap
    float sampleHeight(uint32_t x, uint32_t z) const;
};
