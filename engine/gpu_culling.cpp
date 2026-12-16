#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "gpu_culling.h"

#include <cstdio>
#include <cstring>
#include <algorithm>

// ======================================================================
// GPUCulling — Compute-based frustum + occlusion culling
//
// Dispatches a compute shader that tests each object's bounding sphere
// against 6 frustum planes. Visible objects have their draw index
// atomically appended to an output buffer for indirect rendering.
// ======================================================================

void GPUCulling::init(VulkanContext* ctx, uint32_t maxObjects) {
    _ctx = ctx;
    _maxObjects = maxObjects;

    createBuffers();
    createComputePipeline();
    createDescriptors();

    fprintf(stdout, "GPUCulling: initialized (max %u objects)\n", maxObjects);
}

void GPUCulling::cleanup() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;

    if (_pipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _pipeline, nullptr);
    if (_pipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _pipelineLayout, nullptr);
    if (_descPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(_ctx->device, _descPool, nullptr);
    if (_descSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(_ctx->device, _descSetLayout, nullptr);

    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        if (_objectBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _objectBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _objectMemory[i], nullptr);
        }
        if (_paramsBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _paramsBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _paramsMemory[i], nullptr);
        }
        if (_visibleIndexBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _visibleIndexBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _visibleIndexMemory[i], nullptr);
        }
        if (_counterBuffer[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _counterBuffer[i], nullptr);
            vkFreeMemory(_ctx->device, _counterMemory[i], nullptr);
        }
    }

    _pipeline = VK_NULL_HANDLE;
    _pipelineLayout = VK_NULL_HANDLE;
    _descPool = VK_NULL_HANDLE;
    _descSetLayout = VK_NULL_HANDLE;
    _ctx = nullptr;
}

void GPUCulling::createBuffers() {
    VkDeviceSize objectBufSize = sizeof(GPUCullObjectData) * _maxObjects;
    VkDeviceSize paramsBufSize = sizeof(GPUCullParams);
    VkDeviceSize visibleBufSize = sizeof(uint32_t) * _maxObjects;
    VkDeviceSize counterBufSize = sizeof(uint32_t);

    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        // Object data SSBO (host-visible for CPU upload)
        _ctx->createVkBuffer(objectBufSize,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _objectBuffer[i], _objectMemory[i]);
        vkMapMemory(_ctx->device, _objectMemory[i], 0, objectBufSize, 0, &_objectMapped[i]);

        // Params UBO (host-visible)
        _ctx->createVkBuffer(paramsBufSize,
            VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _paramsBuffer[i], _paramsMemory[i]);
        vkMapMemory(_ctx->device, _paramsMemory[i], 0, paramsBufSize, 0, &_paramsMapped[i]);

        // Visible index output SSBO (device-local, used by compute + indirect draw)
        _ctx->createVkBuffer(visibleBufSize,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
            _visibleIndexBuffer[i], _visibleIndexMemory[i]);

        // Atomic counter buffer (host-visible for CPU readback)
        _ctx->createVkBuffer(counterBufSize,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _counterBuffer[i], _counterMemory[i]);
        vkMapMemory(_ctx->device, _counterMemory[i], 0, counterBufSize, 0, &_counterMapped[i]);
    }
}

void GPUCulling::createComputePipeline() {
    // Descriptor set layout: 5 bindings
    // binding 0: object data SSBO (read)
    // binding 1: cull params UBO (read)
    // binding 2: visible index SSBO (write)
    // binding 3: atomic counter SSBO (read/write)
    // binding 4: indirect draw command SSBO (read/write — instanceCount zeroing)
    VkDescriptorSetLayoutBinding bindings[5] = {};

    bindings[0].binding = 0;
    bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[0].descriptorCount = 1;
    bindings[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    bindings[1].binding = 1;
    bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
    bindings[1].descriptorCount = 1;
    bindings[1].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    bindings[2].binding = 2;
    bindings[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[2].descriptorCount = 1;
    bindings[2].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    bindings[3].binding = 3;
    bindings[3].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[3].descriptorCount = 1;
    bindings[3].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    bindings[4].binding = 4;
    bindings[4].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[4].descriptorCount = 1;
    bindings[4].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    VkDescriptorSetLayoutCreateInfo layoutCI = {};
    layoutCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    layoutCI.bindingCount = 5;
    layoutCI.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &layoutCI, nullptr, &_descSetLayout));

    // Pipeline layout
    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plCI.setLayoutCount = 1;
    plCI.pSetLayouts = &_descSetLayout;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &plCI, nullptr, &_pipelineLayout));

    // Load compute shader (may not exist at compile time; pipeline creation
    // is deferred until the shader is available)
    auto code = _ctx->loadShaderFile("shaders/gpu_cull.comp.spv");
    if (code.empty()) {
        fprintf(stderr, "GPUCulling: gpu_cull.comp.spv not found, pipeline deferred\n");
        return;
    }

    VkShaderModule shaderModule = _ctx->createShaderModule(code);

    VkComputePipelineCreateInfo pipeCI = {};
    pipeCI.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    pipeCI.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    pipeCI.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
    pipeCI.stage.module = shaderModule;
    pipeCI.stage.pName = "main";
    pipeCI.layout = _pipelineLayout;

    VK_CHECK(vkCreateComputePipelines(_ctx->device, VK_NULL_HANDLE, 1, &pipeCI, nullptr, &_pipeline));

    vkDestroyShaderModule(_ctx->device, shaderModule, nullptr);
}

void GPUCulling::createDescriptors() {
    // Descriptor pool
    VkDescriptorPoolSize poolSizes[2] = {};
    poolSizes[0].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    poolSizes[0].descriptorCount = 4 * FRAMES_IN_FLIGHT;  // object + visible + counter + indirect
    poolSizes[1].type = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
    poolSizes[1].descriptorCount = 1 * FRAMES_IN_FLIGHT;  // params

    VkDescriptorPoolCreateInfo poolCI = {};
    poolCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    poolCI.maxSets = FRAMES_IN_FLIGHT;
    poolCI.poolSizeCount = 2;
    poolCI.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &poolCI, nullptr, &_descPool));

    // Allocate descriptor sets
    VkDescriptorSetLayout layouts[FRAMES_IN_FLIGHT];
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++)
        layouts[i] = _descSetLayout;

    VkDescriptorSetAllocateInfo allocInfo = {};
    allocInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    allocInfo.descriptorPool = _descPool;
    allocInfo.descriptorSetCount = FRAMES_IN_FLIGHT;
    allocInfo.pSetLayouts = layouts;
    VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &allocInfo, _descSets));

    // Update descriptor sets
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        VkDescriptorBufferInfo objectInfo = {};
        objectInfo.buffer = _objectBuffer[i];
        objectInfo.offset = 0;
        objectInfo.range = sizeof(GPUCullObjectData) * _maxObjects;

        VkDescriptorBufferInfo paramsInfo = {};
        paramsInfo.buffer = _paramsBuffer[i];
        paramsInfo.offset = 0;
        paramsInfo.range = sizeof(GPUCullParams);

        VkDescriptorBufferInfo visibleInfo = {};
        visibleInfo.buffer = _visibleIndexBuffer[i];
        visibleInfo.offset = 0;
        visibleInfo.range = sizeof(uint32_t) * _maxObjects;

        VkDescriptorBufferInfo counterInfo = {};
        counterInfo.buffer = _counterBuffer[i];
        counterInfo.offset = 0;
        counterInfo.range = sizeof(uint32_t);

        VkWriteDescriptorSet writes[4] = {};

        writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[0].dstSet = _descSets[i];
        writes[0].dstBinding = 0;
        writes[0].descriptorCount = 1;
        writes[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        writes[0].pBufferInfo = &objectInfo;

        writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[1].dstSet = _descSets[i];
        writes[1].dstBinding = 1;
        writes[1].descriptorCount = 1;
        writes[1].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
        writes[1].pBufferInfo = &paramsInfo;

        writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[2].dstSet = _descSets[i];
        writes[2].dstBinding = 2;
        writes[2].descriptorCount = 1;
        writes[2].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        writes[2].pBufferInfo = &visibleInfo;

        writes[3].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[3].dstSet = _descSets[i];
        writes[3].dstBinding = 3;
        writes[3].descriptorCount = 1;
        writes[3].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        writes[3].pBufferInfo = &counterInfo;

        vkUpdateDescriptorSets(_ctx->device, 4, writes, 0, nullptr);
    }
}

void GPUCulling::updateObjectData(const GPUCullObjectData* objects, uint32_t count, uint32_t frameIndex) {
    uint32_t copyCount = std::min(count, _maxObjects);
    memcpy(_objectMapped[frameIndex], objects, sizeof(GPUCullObjectData) * copyCount);
}

void GPUCulling::updateParams(const GPUCullParams& params, uint32_t frameIndex) {
    memcpy(_paramsMapped[frameIndex], &params, sizeof(GPUCullParams));
}

void GPUCulling::recordDispatch(VkCommandBuffer cmd, uint32_t objectCount, uint32_t frameIndex) {
    if (_pipeline == VK_NULL_HANDLE) return;  // shader not loaded

    // Reset atomic counter to 0
    uint32_t zero = 0;
    vkCmdFillBuffer(cmd, _counterBuffer[frameIndex], 0, sizeof(uint32_t), zero);

    // Barrier: ensure counter reset is visible to compute
    VkMemoryBarrier memBarrier = {};
    memBarrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    memBarrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    memBarrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT,
        VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
        0, 1, &memBarrier, 0, nullptr, 0, nullptr);

    // Bind pipeline and descriptors
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipeline);
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE,
        _pipelineLayout, 0, 1, &_descSets[frameIndex], 0, nullptr);

    // Dispatch: 64 threads per workgroup
    uint32_t groupCount = (objectCount + 63) / 64;
    vkCmdDispatch(cmd, groupCount, 1, 1);

    // Barrier: ensure compute writes are visible to indirect draw / CPU readback
    VkMemoryBarrier computeBarrier = {};
    computeBarrier.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    computeBarrier.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
    computeBarrier.dstAccessMask = VK_ACCESS_INDIRECT_COMMAND_READ_BIT | VK_ACCESS_HOST_READ_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
        VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT | VK_PIPELINE_STAGE_HOST_BIT,
        0, 1, &computeBarrier, 0, nullptr, 0, nullptr);
}

uint32_t GPUCulling::readVisibleCount(uint32_t frameIndex) const {
    if (!_counterMapped[frameIndex]) return 0;
    uint32_t count = 0;
    memcpy(&count, _counterMapped[frameIndex], sizeof(uint32_t));
    return std::min(count, _maxObjects);
}

void GPUCulling::setIndirectBuffer(VkBuffer indirectBuf, VkDeviceSize size, uint32_t frameIndex) {
    if (!_ctx || _descSets[frameIndex] == VK_NULL_HANDLE) return;

    VkDescriptorBufferInfo indirectInfo = {};
    indirectInfo.buffer = indirectBuf;
    indirectInfo.offset = 0;
    indirectInfo.range = size;

    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = _descSets[frameIndex];
    write.dstBinding = 4;
    write.descriptorCount = 1;
    write.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    write.pBufferInfo = &indirectInfo;

    vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
}
