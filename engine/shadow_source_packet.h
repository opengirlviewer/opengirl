#pragma once
#include "renderer_types.h"
#include <cstdint>
#include <memory>
#include <vector>

// A1 handoff owns only compact draw rows and copied palette bytes. The reusable
// scene POD snapshot stays in draw_builder; the underlying GPU allocations are
// pinned separately by ResourceManager when VulkanEngine accepts this packet.
struct ShadowSourcePacket {
    uint64_t sceneGeneration=0, transformGeneration=0, poseGeneration=0;
    uint64_t resourceRevision=0, geometryRevision=0;
    std::shared_ptr<void> ownerLease; // holds real ResourceManager pins across reuse and in-flight tickets
    float objectReach=0, avatarReach=0;
    uint32_t sourceFrame=0, gaps=0, scanned=0, missing=0;
    float cameraPosition[3]{};
    std::vector<DrawCommand> staticDraws;
    std::vector<DrawCommand> alphaDraws;
    std::vector<DrawCommand> terrainDraws;
    std::vector<SkinnedDrawCommand> skinnedDraws;
    std::vector<float> jointStorage;
    std::vector<float> invBindStorage;
    // Temporary offsets in floats; fix pointers only after all storage growth.
    std::vector<uint32_t> jointOffsets, invBindOffsets;
    bool current(uint64_t scene,uint64_t transform,uint64_t pose,uint64_t resource,
                 uint64_t geometry,float object,float avatar) const {
        return sceneGeneration==scene && transformGeneration==transform
            && poseGeneration==pose && resourceRevision==resource
            && geometryRevision==geometry && objectReach==object && avatarReach==avatar;
    }
    size_t copiedBytes() const {
        return (staticDraws.size()+alphaDraws.size()+terrainDraws.size())*sizeof(DrawCommand)
            + skinnedDraws.size()*sizeof(SkinnedDrawCommand)
            + (jointStorage.size()+invBindStorage.size())*sizeof(float)
            + (jointOffsets.size()+invBindOffsets.size())*sizeof(uint32_t);
    }
    void fixPalettePointers() {
        for (size_t i=0;i<skinnedDraws.size();++i) {
            skinnedDraws[i].jointMatrices=jointStorage.data()+jointOffsets[i];
            skinnedDraws[i].invBindMatrices=invBindOffsets[i]==UINT32_MAX ? nullptr
                : invBindStorage.data()+invBindOffsets[i];
        }
    }
};
