#pragma once

#include "vk_context.h"
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)
#include <cstdint>
#include <vector>

// Indirect draw command buffer management for GPU-driven rendering.
// Manages a GPU buffer of VkDrawIndexedIndirectCommand entries and an
// atomic draw-count buffer. After GPU culling, only visible draws remain
// in the compacted command list.

struct IndirectDrawCommand {
    uint32_t indexCount;
    uint32_t instanceCount;
    uint32_t firstIndex;
    int32_t  vertexOffset;
    uint32_t firstInstance;  // index into transform SSBO
};

class IndirectDrawManager {
public:
    void init(VulkanContext* ctx, uint32_t maxDraws);
    void cleanup();

    // Upload draw commands for this frame (all potential draws before culling).
    void updateDrawCommands(const IndirectDrawCommand* commands, uint32_t count, uint32_t frameIndex);

    // Build a compacted indirect command buffer from visible indices.
    // visibleIndices: GPU buffer of uint32_t draw indices (from GPUCulling output).
    // visibleCount: number of visible draws (from GPUCulling counter).
    void buildCompactedCommands(const uint32_t* visibleIndices, uint32_t visibleCount,
                                uint32_t frameIndex);

    // Get the indirect command buffer for vkCmdDrawIndexedIndirect.
    VkBuffer commandBuffer(uint32_t frameIndex) const { return _commandBuffer[frameIndex]; }

    // Get the draw count buffer for vkCmdDrawIndexedIndirectCount.
    VkBuffer drawCountBuffer(uint32_t frameIndex) const { return _drawCountBuffer[frameIndex]; }

    // CPU-side accessors
    uint32_t drawCount(uint32_t frameIndex) const { return _drawCount[frameIndex]; }
    uint32_t maxDraws() const { return _maxDraws; }

    // Direct access to mapped command buffer for CPU-side writes
    VkDrawIndexedIndirectCommand* mappedCommands(uint32_t frameIndex) const {
        return static_cast<VkDrawIndexedIndirectCommand*>(_commandMapped[frameIndex]);
    }

    // Update draw count on CPU side
    void setDrawCount(uint32_t count, uint32_t frameIndex);

private:
    VulkanContext* _ctx = nullptr;
    uint32_t _maxDraws = 0;

    static constexpr int FRAMES_IN_FLIGHT = kEngineFramesInFlight;  // SHARED-CLOCK alias

    // Indirect command buffer (host-visible for CPU writes, device-local for GPU reads)
    VkBuffer       _commandBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _commandMemory[FRAMES_IN_FLIGHT] = {};
    void*          _commandMapped[FRAMES_IN_FLIGHT] = {};

    // Draw count buffer (for vkCmdDrawIndexedIndirectCount)
    VkBuffer       _drawCountBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _drawCountMemory[FRAMES_IN_FLIGHT] = {};
    void*          _drawCountMapped[FRAMES_IN_FLIGHT] = {};

    // CPU-side draw count tracking
    uint32_t _drawCount[FRAMES_IN_FLIGHT] = {};

    // Source commands (kept for compaction reference)
    VkBuffer       _sourceCommandBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _sourceCommandMemory[FRAMES_IN_FLIGHT] = {};
    void*          _sourceCommandMapped[FRAMES_IN_FLIGHT] = {};

    void createBuffers();
};
