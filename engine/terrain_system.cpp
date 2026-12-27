#include "terrain_system.h"
#include "opengirl_env.h"   // og_getenv

#include <cstdio>
#include <cstring>
#include <cmath>
#include <chrono>

// P5c: Heightmap terrain with LOD and 4-layer splatting (cite: INT-ENV-001)

void TerrainSystem::init(VulkanContext* ctx, ResourceManager* resources) {
    _ctx = ctx;
    _resources = resources;
    // [SL-GROUND] on by default; 0 = the old straight mix by height (16 m pictures, rock on steep ground).
    const char* e = og_getenv("OPENGIRL_SL_GROUND");
    _mixOn = !(e && e[0] == '0');
    std::printf("[SL-GROUND] %s\n", _mixOn ? "on: ground pictures as in Second Life" : "off (OPENGIRL_SL_GROUND=0): the old mix");
}

void TerrainSystem::cleanup() {
    if (_material != INVALID_MATERIAL) {
        _resources->destroyMaterial(_material);
        _material = INVALID_MATERIAL;
    }
    for (uint32_t i = 0; i < TERRAIN_LOD_LEVELS; i++) {
        if (_indexBuffers[i] != INVALID_BUFFER) {
            _resources->destroyBuffer(_indexBuffers[i]);
            _indexBuffers[i] = INVALID_BUFFER;
        }
    }
    if (_vertexBuffer != INVALID_BUFFER) {
        _resources->destroyBuffer(_vertexBuffer);
        _vertexBuffer = INVALID_BUFFER;
    }
    // [TERRAIN-RETIRE] shutdown: free every retired set (any freeAt) and drop an unapplied pending copy.
    for (const RetiredBuf& r : _retireWait) _resources->destroyBuffer(r.h);
    _retireWait.clear();
    _liveBytes = 0;
    _vbBytes = 0;
    for (uint32_t i = 0; i < TERRAIN_LOD_LEVELS; i++) _ibBytes[i] = 0;
    _ibGrids = 0;
    {
        std::lock_guard<std::mutex> lock(_pendingMx);
        std::vector<float>().swap(_pendingData);
        _pendingCalls = 0;
        _pendingFlag.store(false, std::memory_order_relaxed);
        std::vector<slground::Cell>().swap(_pendingCells);   // [SL-GROUND]
        _pendingMixSet = false;
        _cellsMade = false;
        _mixPendingFlag.store(false, std::memory_order_relaxed);
    }
    std::vector<slground::Cell>().swap(_mixCells);
    _mixSet = false;
}

float TerrainSystem::sampleHeight(uint32_t x, uint32_t z) const {
    if (x >= _gridsPerEdge) x = _gridsPerEdge - 1;
    if (z >= _gridsPerEdge) z = _gridsPerEdge - 1;
    // Stage-C.5 Fix B (2026-05-20 22:52 EDT): read with engine-vs-SL-coord
    // convention adjustment. Engine VB convention reads via (x, z) where
    // x=engine_X col, z=engine_Z row. Fix-A populated heightmap in FS-data
    // convention heightmap[SL_Y][SL_X] = elev at SL(X, Y). slToEnginePos
    // (SL→engine) gives engine_X = -SL_Y, engine_Z = -SL_X, so for vertex
    // at engine col=x, row=z to render SL(SL_X, SL_Y) elevation correctly,
    // engine must read heightmap[(N-1-x)][(N-1-z)]. End-to-end trace verified
    // at avatar SL(109, 132) -> reads heightmap[132][109] -> elev at SL(109, 132). ✓
    // Q2 BG-vs-FS data bit-exact preserved (Haskell side unchanged).
    return _heightmap[(_gridsPerEdge - 1 - x) * _gridsPerEdge + (_gridsPerEdge - 1 - z)];
}

void TerrainSystem::loadHeightmap(const float* data, uint32_t gridsPerEdge) {
    // P8b-2: Guard against null heightmap or zero grid size
    if (!data || gridsPerEdge < 3) {
        fprintf(stderr, "P8b-2: Invalid heightmap (data=%p, gridsPerEdge=%u)\n",
                (const void*)data, gridsPerEdge);
        return;
    }
    // [TERRAIN-RETIRE] FREE: the caller's thread (Haskell's UDP thread for region loads) only copies the
    // data into the latest-wins pending slot. Building on this thread raced hs-render's buffer pool use and
    // overwrote the old VB/IB handles without a free (one leaked set per load). applyPending builds on hs-render.
    std::vector<float> copy(data, data + static_cast<size_t>(gridsPerEdge) * gridsPerEdge);
    _loadCalls.fetch_add(1, std::memory_order_relaxed);
    {
        std::lock_guard<std::mutex> lock(_pendingMx);   // LEAF: swap + 3 scalars, nothing called
        _pendingData.swap(copy);
        _pendingGrids = gridsPerEdge;
        ++_pendingCalls;
        _pendingFlag.store(true, std::memory_order_release);
    }
    // `copy` now holds the previous (applied or coalesced) buffer and is freed here, outside the lock.
}

void TerrainSystem::applyPending(uint64_t frameNumber) {
    // [TERRAIN-OFFTHREAD] params / origin first, so a heightmap built in this call and the updateLOD that
    // follows both see the newest values. PIN_RENDER: hs-render, between prepareFrame and endFrame.
    if (_paramsPendingFlag.load(std::memory_order_acquire)) {
        float params[3] = {}, origin[3] = {};
        bool paramsSet = false, originSet = false;
        {
            std::lock_guard<std::mutex> lock(_pendingMx);   // LEAF: copies only
            paramsSet = _pendingParamsSet;
            originSet = _pendingOriginSet;
            for (int i = 0; i < 3; i++) { params[i] = _pendingParams[i]; origin[i] = _pendingOrigin[i]; }
            _pendingParamsSet = false;
            _pendingOriginSet = false;
            _paramsPendingFlag.store(false, std::memory_order_relaxed);
        }
        if (originSet)
            for (int i = 0; i < 3; i++) _worldOrigin[i] = origin[i];
        if (paramsSet) applyTerrainParams(params[0], params[1], params[2]);
        // Rare (region handshake, LayerData fill, init): one line per apply, so a field log shows the
        // queued writes landing on hs-render. calls counts every setTerrainParams/Origin since start.
        std::printf("[TERRAIN-OFFTHREAD] applied params=%d origin=%d calls=%llu frame=%llu\n",
                    int(paramsSet), int(originSet),
                    static_cast<unsigned long long>(_paramCallsOffThread.load(std::memory_order_relaxed)),
                    static_cast<unsigned long long>(frameNumber));
        std::fflush(stdout);
    }
    // [SL-GROUND] new ground settings or a new region: take them before the heights, so one rebuild serves both.
    bool mixNew = false;
    double tableMs = 0.0;
    if (_mixPendingFlag.load(std::memory_order_acquire)) {
        std::lock_guard<std::mutex> lock(_pendingMx);   // LEAF: a swap + one small copy
        if (_pendingMixSet) {
            _mix = _pendingMix;
            if (!_pendingCells.empty()) _mixCells.swap(_pendingCells);
            _pendingCells.clear();
            _pendingMixSet = false;
            tableMs = _pendingCellsMs;
            _pendingCellsMs = 0.0;
            _mixSet = _mixCells.size() == static_cast<size_t>(slground::kPoints) * slground::kPoints;
            mixNew = _mixOn && _mixSet;
        }
        _mixPendingFlag.store(false, std::memory_order_relaxed);
    }
    if (mixNew) {
        std::printf("[SL-GROUND] region at %u/%u start %.2f %.2f %.2f %.2f range %.2f %.2f %.2f %.2f table=%.1f ms frame=%llu\n",
                    _mix.globalX / 256u, _mix.globalY / 256u, _mix.start[0], _mix.start[1], _mix.start[2], _mix.start[3],
                    _mix.range[0], _mix.range[1], _mix.range[2], _mix.range[3], tableMs,
                    static_cast<unsigned long long>(frameNumber));
        std::fflush(stdout);
    }
    if (mixNew && !_pendingFlag.load(std::memory_order_acquire) && _vertexBuffer != INVALID_BUFFER)
        buildFromPending(_gridsPerEdge, 0, frameNumber);   // same heights, new mix: vertices only, index buffers stay
    if (_pendingFlag.load(std::memory_order_acquire)) {
        uint32_t grids = 0;
        uint32_t calls = 0;
        {
            std::lock_guard<std::mutex> lock(_pendingMx);   // LEAF: swap + 3 scalars, nothing called
            _heightmap.swap(_pendingData);
            grids = _pendingGrids;
            calls = _pendingCalls;
            _pendingCalls = 0;
            _pendingFlag.store(false, std::memory_order_relaxed);
        }
        buildFromPending(grids, calls, frameNumber);
    }
    // [SL-GROUND] The shader reads the vertices' new meaning only with this: written after the build, before the
    // frame's ground draws are made, so vertices and settings always change in the same frame.
    if (_material != INVALID_MATERIAL && (mixNew || _mixInMaterial != groundMixLive())) {
        if (auto* mat = _resources->getMaterial(_material)) {
            MaterialParams mp = mat->params;
            fillMaterialParams(mp);
            _resources->updateMaterial(_material, mp);
            _mixInMaterial = groundMixLive();
        }
    }
    if (!_retireWait.empty()) drainRetired(frameNumber);
}

// [SL-GROUND] FREE: see the header. Usually called twice per region at most (handshake, region handle).
void TerrainSystem::setGroundMix(const slground::Region& region) {
    if (!_mixOn) return;
    std::vector<slground::Cell> cells;
    double cellsMs = 0.0;
    for (;;) {
        {
            // LEAF: two numbers, a swap, one small copy. Asked and handed in under ONE lock, so with two callers at
            // once a table can never end up beside the settings of another region.
            std::lock_guard<std::mutex> lock(_pendingMx);
            const bool same = _cellsMade && _cellsX == region.globalX && _cellsY == region.globalY;
            if (same || !cells.empty()) {
                if (!same) {
                    _pendingCells.swap(cells);
                    _pendingCellsMs = cellsMs;
                    _cellsMade = true;
                    _cellsX = region.globalX;
                    _cellsY = region.globalY;
                }
                _pendingMix = region;
                _pendingMixSet = true;
                _mixPendingFlag.store(true, std::memory_order_release);
                return;
            }
        }
        const auto t0 = std::chrono::steady_clock::now();
        slground::buildCells(region.globalX, region.globalY, cells);   // about 66000 points, outside the lock
        cellsMs = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
    }
}

// [SL-GROUND] PIN_RENDER. Shader side: terrain_gbuffer.frag.
void TerrainSystem::fillMaterialParams(MaterialParams& mp) const {
    const bool live = groundMixLive();
    mp.baseColor[0] = _startHeight;
    mp.baseColor[1] = _heightRange;
    mp.baseColor[2] = live ? 1.0f / static_cast<float>(slground::kPictureMeters) : _detailScale;
    mp.baseColor[3] = 1.0f;
    float offset[2] = {0.0f, 0.0f};
    if (live) slground::pictureOffset(_mix, offset);
    mp.emissiveFactor[0] = offset[0];
    mp.emissiveFactor[1] = offset[1];
    mp.emissiveFactor[2] = live ? 1.0f : 0.0f;
}

uint64_t TerrainSystem::currentSetBytes() const {
    uint64_t b = _vbBytes;
    for (uint32_t i = 0; i < TERRAIN_LOD_LEVELS; i++) b += _ibBytes[i];
    return b;
}

void TerrainSystem::buildFromPending(uint32_t gridsPerEdge, uint32_t calls, uint64_t frameNumber) {
    if (gridsPerEdge < 3 || _heightmap.size() != static_cast<size_t>(gridsPerEdge) * gridsPerEdge) {
        fprintf(stderr, "[TERRAIN-RETIRE] skip: bad pending heightmap (grids=%u size=%zu)\n",
                gridsPerEdge, _heightmap.size());
        return;
    }
    const auto t0 = std::chrono::steady_clock::now();
    // Frames recorded before this point may still use the old set (at most kEngineFramesInFlight behind);
    // it is freed by drainRetired once frameNumber reaches freeAt.
    const uint64_t freeAt = frameNumber + kDeferredDestroyRing;
    // IB topology depends only on the grid size: rebuild (and retire) the 5 IBs only when the grid
    // changed or one is missing. Otherwise only the VB is rebuilt and retired.
    bool ibBuild = (_ibGrids != gridsPerEdge);
    for (uint32_t i = 0; i < TERRAIN_LOD_LEVELS && !ibBuild; i++) {
        if (_indexBuffers[i] == INVALID_BUFFER) ibBuild = true;
    }
    if (_vertexBuffer != INVALID_BUFFER) {
        _retireWait.push_back({_vertexBuffer, _vbBytes, freeAt});
        _vertexBuffer = INVALID_BUFFER;
        _vbBytes = 0;
    }
    if (ibBuild && _ibGrids != 0) {
        for (uint32_t i = 0; i < TERRAIN_LOD_LEVELS; i++) {
            if (_indexBuffers[i] != INVALID_BUFFER) {
                _retireWait.push_back({_indexBuffers[i], _ibBytes[i], freeAt});
            }
            _indexBuffers[i] = INVALID_BUFFER;
            _ibBytes[i] = 0;
        }
    }
    _gridsPerEdge = gridsPerEdge;
    computePatchHeightBounds();  // S51: per-patch elevation bounds for the Hi-Z sphere (before any updateLOD)
    buildVertexBuffer();
    _liveBytes += _vbBytes;
    if (ibBuild) {
        buildLODIndexBuffers();
        _ibGrids = gridsPerEdge;
        for (uint32_t i = 0; i < TERRAIN_LOD_LEVELS; i++) _liveBytes += _ibBytes[i];
    }
    ++_loadBuilds;
    const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
    fprintf(stdout, "P5c: Heightmap loaded: %ux%u grid\n", gridsPerEdge, gridsPerEdge);
    fprintf(stdout, "[TERRAIN-RETIRE] load f=%llu calls=%llu builds=%llu coalesced=%u ib=%s set=%llu live=%llu waiting=%zu ms=%.2f\n",
            (unsigned long long)frameNumber,
            (unsigned long long)_loadCalls.load(std::memory_order_relaxed),
            (unsigned long long)_loadBuilds, calls > 0 ? calls - 1 : 0u, ibBuild ? "build" : "reuse",
            (unsigned long long)currentSetBytes(), (unsigned long long)_liveBytes, _retireWait.size(), ms);
}

void TerrainSystem::drainRetired(uint64_t frameNumber) {
    uint32_t freed = 0;
    for (size_t i = 0; i < _retireWait.size();) {
        if (_retireWait[i].freeAt <= frameNumber) {
            _resources->destroyBuffer(_retireWait[i].h);
            _liveBytes -= _retireWait[i].bytes;
            _retireWait[i] = _retireWait.back();
            _retireWait.pop_back();
            ++freed;
        } else {
            ++i;
        }
    }
    if (freed > 0) {
        fprintf(stdout, "[TERRAIN-RETIRE] freed f=%llu n=%u set=%llu live=%llu waiting=%zu\n",
                (unsigned long long)frameNumber, freed, (unsigned long long)currentSetBytes(),
                (unsigned long long)_liveBytes, _retireWait.size());
    }
}

// S51: Compute per-patch min/max terrain elevation once at heightmap load.
// Each patch (px,pz) spans grid columns x in [px*16 .. px*16+16] and rows
// z in [pz*16 .. pz*16+16] INCLUSIVE — patches share their edge vertices
// (17 verts per 16-quad edge). We scan sampleHeight(x,z) over exactly that
// range; sampleHeight is the SAME accessor buildVertexBuffer uses to set each
// vertex's pos[1], so these bounds reflect the patch's true rendered geometry
// regardless of sampleHeight's internal index convention. The inclusive +16
// upper bound only reaches _gridsPerEdge-1 for the canonical 257 grid (=256
// quads = 16 patches of 16); if a non-standard grid is ever loaded,
// sampleHeight clamps (lines 32-33) so the scan stays in-bounds. Cost is one
// extra full traversal per heightmap load (negligible — matches the order of
// sampleHeight calls buildVertexBuffer already does), zero per-frame cost.
void TerrainSystem::computePatchHeightBounds() {
    // Dead under the current call path: loadHeightmap early-returns on
    // gridsPerEdge < 3 before reaching here. Kept as cheap defensive code.
    if (_gridsPerEdge < 2) {
        for (uint32_t i = 0; i < TERRAIN_TOTAL_PATCHES; i++) { _patchMinH[i] = 0.0f; _patchMaxH[i] = 0.0f; }
        return;
    }
    for (uint32_t pz = 0; pz < TERRAIN_PATCHES_PER_EDGE; pz++) {
        for (uint32_t px = 0; px < TERRAIN_PATCHES_PER_EDGE; px++) {
            uint32_t patchIdx = pz * TERRAIN_PATCHES_PER_EDGE + px;
            float minH = sampleHeight(px * TERRAIN_PATCH_SIZE, pz * TERRAIN_PATCH_SIZE);
            float maxH = minH;
            for (uint32_t z = pz * TERRAIN_PATCH_SIZE; z <= pz * TERRAIN_PATCH_SIZE + TERRAIN_PATCH_SIZE; z++) {
                for (uint32_t x = px * TERRAIN_PATCH_SIZE; x <= px * TERRAIN_PATCH_SIZE + TERRAIN_PATCH_SIZE; x++) {
                    float h = sampleHeight(x, z);
                    if (h < minH) minH = h;
                    if (h > maxH) maxH = h;
                }
            }
            _patchMinH[patchIdx] = minH;
            _patchMaxH[patchIdx] = maxH;
        }
    }
}

void TerrainSystem::buildVertexBuffer() {
    uint32_t vertCount = _gridsPerEdge * _gridsPerEdge;
    std::vector<PBRVertex> vertices(vertCount);
    const bool mix = groundMixLive();   // [SL-GROUND]

    float halfSize = static_cast<float>(_gridsPerEdge - 1) * 0.5f;

    for (uint32_t z = 0; z < _gridsPerEdge; z++) {
        for (uint32_t x = 0; x < _gridsPerEdge; x++) {
            float h = sampleHeight(x, z);
            float worldX = static_cast<float>(x) - halfSize;
            float worldZ = static_cast<float>(z) - halfSize;

            PBRVertex& v = vertices[z * _gridsPerEdge + x];
            v.pos[0] = worldX;
            v.pos[1] = h;
            v.pos[2] = worldZ;

            // Normal from finite differences
            float hL = (x > 0) ? sampleHeight(x - 1, z) : h;
            float hR = (x < _gridsPerEdge - 1) ? sampleHeight(x + 1, z) : h;
            float hD = (z > 0) ? sampleHeight(x, z - 1) : h;
            float hU = (z < _gridsPerEdge - 1) ? sampleHeight(x, z + 1) : h;

            float nx = hL - hR;
            float ny = 2.0f;
            float nz = hD - hU;
            float nLen = sqrtf(nx * nx + ny * ny + nz * nz);
            if (nLen > 1e-6f) { nx /= nLen; ny /= nLen; nz /= nLen; }
            v.normal[0] = nx;
            v.normal[1] = ny;
            v.normal[2] = nz;

            // UV: normalized 0..1 across entire terrain
            v.texCoord[0] = static_cast<float>(x) / static_cast<float>(_gridsPerEdge - 1);
            v.texCoord[1] = static_cast<float>(z) / static_cast<float>(_gridsPerEdge - 1);
            // [SL-GROUND] instead: where this point stands between the four pictures + the shape of the soft edge.
            if (mix) slground::vertexMix(_mix, _mixCells, static_cast<int>(x), static_cast<int>(z), h, v.texCoord, v.color);

            // Tangent: dP/dx direction
            float tx = 1.0f;
            float ty = (hR - hL) * 0.5f;
            float tz = 0.0f;
            float tLen = sqrtf(tx * tx + ty * ty + tz * tz);
            if (tLen > 1e-6f) { tx /= tLen; ty /= tLen; tz /= tLen; }
            v.tangent[0] = tx;
            v.tangent[1] = ty;
            v.tangent[2] = tz;
            v.tangent[3] = 1.0f;
        }
    }

    _vertexBuffer = _resources->createBuffer(BufferType::Vertex,
        static_cast<uint32_t>(vertCount * sizeof(PBRVertex)), vertices.data());
    _vbBytes = (_vertexBuffer != INVALID_BUFFER) ? static_cast<uint32_t>(vertCount * sizeof(PBRVertex)) : 0;

    fprintf(stdout, "P5c: Terrain VB: %u vertices (%.1f KB)\n",
            vertCount, static_cast<float>(vertCount * sizeof(PBRVertex)) / 1024.0f);
}

void TerrainSystem::buildLODIndexBuffers() {
    // LOD levels: stride 1, 2, 4, 8, 16
    uint32_t strides[TERRAIN_LOD_LEVELS] = {1, 2, 4, 8, 16};

    for (uint32_t lod = 0; lod < TERRAIN_LOD_LEVELS; lod++) {
        uint32_t stride = strides[lod];
        uint32_t patchGrids = TERRAIN_PATCH_SIZE / stride; // quads per patch edge at this LOD

        // Indices per patch: patchGrids * patchGrids * 6 (2 tris per quad)
        _indicesPerPatch[lod] = patchGrids * patchGrids * 6;
        _totalIndices[lod] = _indicesPerPatch[lod] * TERRAIN_TOTAL_PATCHES;

        std::vector<uint32_t> indices;
        indices.reserve(_totalIndices[lod]);

        for (uint32_t pz = 0; pz < TERRAIN_PATCHES_PER_EDGE; pz++) {
            for (uint32_t px = 0; px < TERRAIN_PATCHES_PER_EDGE; px++) {
                uint32_t baseX = px * TERRAIN_PATCH_SIZE;
                uint32_t baseZ = pz * TERRAIN_PATCH_SIZE;

                for (uint32_t qz = 0; qz < patchGrids; qz++) {
                    for (uint32_t qx = 0; qx < patchGrids; qx++) {
                        uint32_t x0 = baseX + qx * stride;
                        uint32_t z0 = baseZ + qz * stride;
                        uint32_t x1 = x0 + stride;
                        uint32_t z1 = z0 + stride;

                        uint32_t i00 = z0 * _gridsPerEdge + x0;
                        uint32_t i10 = z0 * _gridsPerEdge + x1;
                        uint32_t i01 = z1 * _gridsPerEdge + x0;
                        uint32_t i11 = z1 * _gridsPerEdge + x1;

                        // Two triangles per quad
                        indices.push_back(i00);
                        indices.push_back(i01);
                        indices.push_back(i10);

                        indices.push_back(i10);
                        indices.push_back(i01);
                        indices.push_back(i11);
                    }
                }
            }
        }

        _indexBuffers[lod] = _resources->createBuffer(BufferType::Index,
            static_cast<uint32_t>(indices.size() * sizeof(uint32_t)), indices.data());
        _ibBytes[lod] = (_indexBuffers[lod] != INVALID_BUFFER)
            ? static_cast<uint32_t>(indices.size() * sizeof(uint32_t)) : 0;

        fprintf(stdout, "P5c: Terrain IB LOD%u (stride %u): %u indices, %u/patch\n",
                lod, stride, static_cast<uint32_t>(indices.size()), _indicesPerPatch[lod]);
    }
}

void TerrainSystem::setTerrainTextures(TextureHandle layer0, TextureHandle layer1,
                                        TextureHandle layer2, TextureHandle layer3) {
    MaterialParams mp;
    // Encode terrain params into albedoFactor (used as terrainParams in shader)
    fillMaterialParams(mp);
    _mixInMaterial = groundMixLive();
    mp.metallic = 0.0f;
    mp.roughness = 0.8f;

    // 4 terrain layer textures mapped to material sampler slots
    mp.albedoTexture = layer0;
    mp.normalTexture = layer1;
    mp.metallicRoughnessTexture = layer2;
    mp.emissiveTexture = layer3;

    if (_material != INVALID_MATERIAL) {
        _resources->updateMaterial(_material, mp);
    } else {
        _material = _resources->createMaterial(mp);
    }
}

void TerrainSystem::setTerrainParams(float startHeight, float heightRange, float detailScale) {
    // [TERRAIN-OFFTHREAD] was a direct updateMaterial on the caller's thread. From the UDP receive thread
    // that wrote the CURRENT slot's UBO + descriptor set while the frame that last bound them could still be
    // executing (callerMutationBarrier joins the CPU body, not the GPU), and it ran with no exclusion against
    // hs-render's prepareFrame drains or the next body's validateMaterialTextures.
    {
        std::lock_guard<std::mutex> lock(_pendingMx);   // LEAF: 3 scalars
        _pendingParams[0] = startHeight;
        _pendingParams[1] = heightRange;
        _pendingParams[2] = detailScale;
        _pendingParamsSet = true;
        _paramsPendingFlag.store(true, std::memory_order_release);
    }
    _paramCallsOffThread.fetch_add(1, std::memory_order_relaxed);
}

// [TERRAIN-OFFTHREAD] PIN_RENDER: the old body of setTerrainParams, now only reached from applyPending.
void TerrainSystem::applyTerrainParams(float startHeight, float heightRange, float detailScale) {
    _startHeight = startHeight;
    _heightRange = heightRange;
    _detailScale = detailScale;

    // Update material UBO if already created
    if (_material != INVALID_MATERIAL) {
        auto* mat = _resources->getMaterial(_material);
        if (mat) {
            MaterialParams mp = mat->params;
            fillMaterialParams(mp);
            _resources->updateMaterial(_material, mp);
        }
    }
}

void TerrainSystem::setTerrainOrigin(float x, float y, float z) {
    // [TERRAIN-OFFTHREAD] the UDP thread calls this on region change; updateLOD (hs-render) reads it.
    std::lock_guard<std::mutex> lock(_pendingMx);   // LEAF: 3 scalars
    _pendingOrigin[0] = x;
    _pendingOrigin[1] = y;
    _pendingOrigin[2] = z;
    _pendingOriginSet = true;
    _paramsPendingFlag.store(true, std::memory_order_release);
    _paramCallsOffThread.fetch_add(1, std::memory_order_relaxed);
}

void TerrainSystem::updateLOD(const float cameraPos[3]) {
    _drawCommands.clear();
    memset(_lodDistribution, 0, sizeof(_lodDistribution));

    if (_vertexBuffer == INVALID_BUFFER || _material == INVALID_MATERIAL) return;

    float halfSize = static_cast<float>(_gridsPerEdge - 1) * 0.5f;

    // LOD distance thresholds
    float lodDistances[TERRAIN_LOD_LEVELS] = {50.0f, 100.0f, 200.0f, 350.0f, 1000.0f};

    for (uint32_t pz = 0; pz < TERRAIN_PATCHES_PER_EDGE; pz++) {
        for (uint32_t px = 0; px < TERRAIN_PATCHES_PER_EDGE; px++) {
            uint32_t patchIdx = pz * TERRAIN_PATCHES_PER_EDGE + px;

            // Patch center in world space
            float centerX = (static_cast<float>(px) * TERRAIN_PATCH_SIZE + TERRAIN_PATCH_SIZE * 0.5f) - halfSize;
            float centerZ = (static_cast<float>(pz) * TERRAIN_PATCH_SIZE + TERRAIN_PATCH_SIZE * 0.5f) - halfSize;

            float dx = cameraPos[0] - centerX;
            float dz = cameraPos[2] - centerZ;
            float dist = sqrtf(dx * dx + dz * dz);

            // Select LOD — forced to LOD 0 (max resolution) for debugging
            uint32_t lod = 0;
            (void)dist; // LOD selection disabled for now
            _patchLOD[patchIdx] = lod;
            _lodDistribution[lod]++;

            // Emit draw command
            DrawCommand dc;
            dc.vertexBuffer = _vertexBuffer;
            dc.indexBuffer = _indexBuffers[lod];
            dc.firstIndex = patchIdx * _indicesPerPatch[lod];
            dc.indexCount = _indicesPerPatch[lod];
            dc.firstVertex = 0;
            dc.index32 = true;  // terrain IB is uint32 (buildLODIndexBuffers writes std::vector<uint32_t>); required for sortAndBatchDrawList atlas-offset elemSize math at vk_engine.cpp:739
            dc.material = _material;
            // Translation-only model matrix (scale = 1, rotation = identity).
            // The VB is built centered at (0,0,0); _worldOrigin shifts every
            // patch into the owning SL region's box in engine space. Column-
            // major GLM: tx/ty/tz live at slots 12/13/14.
            dc.modelMatrix[0] = 1.0f; dc.modelMatrix[5] = 1.0f;
            dc.modelMatrix[10] = 1.0f; dc.modelMatrix[15] = 1.0f;
            dc.modelMatrix[12] = _worldOrigin[0];
            dc.modelMatrix[13] = _worldOrigin[1];
            dc.modelMatrix[14] = _worldOrigin[2];
            dc.renderLayer = RenderLayer::Opaque;
            // S50/S51: Set worldCenter/worldRadius for Hi-Z occlusion culling.
            // Patch center in world space = VB-space center + world origin.
            // S51 (terrain blink-out fix): the vertical center now follows the
            // patch's actual mid-elevation and the radius encloses the full
            // min->max height range, so the bounding sphere contains the patch's
            // real geometry. The previous S50 sphere pinned worldCenter[1] to
            // the flat base Y (=0) with a horizontal-only 11.4 radius; for a
            // hilly patch the sphere never reached the surface, so testOcclusion
            // (which projects only the sphere CENTER point — hi_z_system.cpp)
            // sampled a point sitting underground behind nearer occluders and
            // false-culled the patch on small camera rotations, letting the
            // ocean plane show through. Re-centering the tested point onto the
            // patch surface is the load-bearing change. NOTE the consumer tests
            // only the single center point (radius only picks a Hi-Z mip), so if
            // any residual blink remains on very hilly patches the next step is
            // a multi-point occlusion test, not a further bound tweak.
            float minH = _patchMinH[patchIdx];
            float maxH = _patchMaxH[patchIdx];
            float vHalf = (maxH - minH) * 0.5f;
            dc.worldCenter[0] = centerX + _worldOrigin[0];
            dc.worldCenter[1] = _worldOrigin[1] + (minH + maxH) * 0.5f;
            dc.worldCenter[2] = centerZ + _worldOrigin[2];
            // sqrt(8^2 + 8^2)=11.3137 horizontal half-diagonal of a 16x16 patch,
            // combined with the vertical half-range so the sphere encloses the
            // patch min->max elevation. Flat patch -> ~11.31 (was 11.4).
            dc.worldRadius = sqrtf(11.3137085f * 11.3137085f + vHalf * vHalf);
            _drawCommands.push_back(dc);
        }
    }
}
