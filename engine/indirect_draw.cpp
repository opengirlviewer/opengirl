#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "indirect_draw.h"

#include <cstdio>
#include <cstring>
#include <algorithm>

// ======================================================================
// IndirectDrawManager — GPU indirect draw command buffer management
//
// Manages double-buffered indirect command buffers for GPU-driven rendering.
// Stores all potential draw commands, then supports compaction based on
// GPU culling results to produce a minimal draw call list.
// ======================================================================

void IndirectDrawManager::init(VulkanContext* ctx, uint32_t maxDraws) {
    _ctx = ctx;
    _maxDraws = maxDraws;

    createBuffers();

    fprintf(stdout, "IndirectDrawManager: initialized (max %u draws)\n", maxDraws);
}

void IndirectDrawManager::cleanup() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;

    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        if (_commandBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _commandBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _commandMemory[i], nullptr);
        }
        if (_drawCountBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _drawCountBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _drawCountMemory[i], nullptr);
        }
        if (_sourceCommandBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _sourceCommandBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _sourceCommandMemory[i], nullptr);
        }
    }

    _ctx = nullptr;
}

void IndirectDrawManager::createBuffers() {
    VkDeviceSize cmdBufSize = sizeof(VkDrawIndexedIndirectCommand) * _maxDraws;
    VkDeviceSize countBufSize = sizeof(uint32_t);

    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        // Indirect command buffer (host-visible for CPU writes, also indirect-draw readable)
        _ctx->createVkBuffer(cmdBufSize,
            VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _commandBuffer[i], _commandMemory[i]);
        vkMapMemory(_ctx->device, _commandMemory[i], 0, cmdBufSize, 0, &_commandMapped[i]);

        // Draw count buffer (host-visible for CPU update + indirect count read)
        _ctx->createVkBuffer(countBufSize,
            VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _drawCountBuffer[i], _drawCountMemory[i]);
        vkMapMemory(_ctx->device, _drawCountMemory[i], 0, countBufSize, 0, &_drawCountMapped[i]);

        // Source command buffer (keeps original uncompacted commands)
        _ctx->createVkBuffer(cmdBufSize,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _sourceCommandBuffer[i], _sourceCommandMemory[i]);
        vkMapMemory(_ctx->device, _sourceCommandMemory[i], 0, cmdBufSize, 0, &_sourceCommandMapped[i]);
    }
}

void IndirectDrawManager::updateDrawCommands(const IndirectDrawCommand* commands, uint32_t count,
                                              uint32_t frameIndex) {
    uint32_t copyCount = std::min(count, _maxDraws);

    auto* dst = static_cast<VkDrawIndexedIndirectCommand*>(_sourceCommandMapped[frameIndex]);
    for (uint32_t i = 0; i < copyCount; i++) {
        dst[i].indexCount = commands[i].indexCount;
        dst[i].instanceCount = commands[i].instanceCount;
        dst[i].firstIndex = commands[i].firstIndex;
        dst[i].vertexOffset = commands[i].vertexOffset;
        dst[i].firstInstance = commands[i].firstInstance;
    }

    _drawCount[frameIndex] = copyCount;
}

void IndirectDrawManager::buildCompactedCommands(const uint32_t* visibleIndices, uint32_t visibleCount,
                                                  uint32_t frameIndex) {
    uint32_t compactCount = std::min(visibleCount, _maxDraws);

    auto* src = static_cast<const VkDrawIndexedIndirectCommand*>(_sourceCommandMapped[frameIndex]);
    auto* dst = static_cast<VkDrawIndexedIndirectCommand*>(_commandMapped[frameIndex]);

    for (uint32_t i = 0; i < compactCount; i++) {
        uint32_t srcIdx = visibleIndices[i];
        if (srcIdx < _drawCount[frameIndex]) {
            dst[i] = src[srcIdx];
        }
    }

    // Update draw count
    _drawCount[frameIndex] = compactCount;
    memcpy(_drawCountMapped[frameIndex], &compactCount, sizeof(uint32_t));
}

void IndirectDrawManager::setDrawCount(uint32_t count, uint32_t frameIndex) {
    _drawCount[frameIndex] = std::min(count, _maxDraws);
    memcpy(_drawCountMapped[frameIndex], &_drawCount[frameIndex], sizeof(uint32_t));
}
