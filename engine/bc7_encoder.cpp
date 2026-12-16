#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/joint_resource_prelude.h"
#define vkCreateDescriptorSetLayout jr::resourceCreateSetLayout
#define vkDestroyDescriptorSetLayout jr::resourceDestroySetLayout
#define vkCreatePipelineLayout jr::resourceCreatePipelineLayout
#define vkDestroyPipelineLayout jr::resourceDestroyPipelineLayout
#define vkDestroyShaderModule jr::resourceDestroyShader
#define vkAllocateDescriptorSets jr::objectAllocateSets
#define vkUpdateDescriptorSets jr::objectDescriptors
#define vkDestroyDescriptorPool jr::objectDestroyPool
#define vkCmdBindPipeline jr::resourceQueuedPipeline
#define vkCmdBindDescriptorSets jr::resourceQueuedBind
#define vkCmdPushConstants jr::resourceQueuedPush
#define vkCmdDispatch jr::resourceQueuedDispatch
#endif
#include "bc7_encoder.h"
#include "vk_context.h"

#include <cstdio>
#include <vector>

// ======================================================================
// BC7Encoder — GPU BC7 (mode 6) encode compute pass.
//
// One compute dispatch grid per image; one invocation per 4x4 block.
// Reads an RGBA8 source storage buffer (one uint per texel) and writes a
// BC7 block storage buffer (one uvec4/128-bit block per element). Mirrors
// the HiZSystem compute-pipeline lifecycle and borrows GPUCulling's two
// idioms: (a) the defensive shader load (a missing .spv disables the
// encoder instead of aborting, so it degrades to the RGBA fallback), and
// (b) the storage-buffer descriptor-write pattern (the descriptor sets are
// (re)pointed at each batch's buffers in recordEncodeBatch).
// ======================================================================

// Push constants matching shaders/bc7_encode.comp's PC block (28 bytes, 7 uints).
// Field order EXACTLY matches the shader's layout(push_constant) PC block.
struct BC7PushConstants {
    uint32_t mip0Width;
    uint32_t mip0Height;
    uint32_t mipWidth;
    uint32_t mipHeight;
    uint32_t footprint;
    uint32_t srcOffset;
    uint32_t dstOffset;
    uint32_t linearData;
};

bool BC7Encoder::init(VulkanContext* ctx, uint32_t framesInFlight) {
    _ctx = ctx;
    _framesInFlight = framesInFlight;

    // Defensive: createPipeline() leaves _pipeline == VK_NULL_HANDLE if the
    // shader .spv is missing. Only build descriptors when the pipeline exists.
    createPipeline();
    if (_pipeline == VK_NULL_HANDLE) {
        return false;  // ready()==false; degrade to RGBA fallback
    }

    createDescriptors();

    fprintf(stdout, "BC7Encoder: initialized (%u frames in flight)\n", framesInFlight);
    return ready();
}

void BC7Encoder::cleanup() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;
    VkDevice dev = _ctx->device;

    // Destroy in reverse order of creation.
    if (_descPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(dev, _descPool, nullptr);
    if (_descSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(dev, _descSetLayout, nullptr);
    if (_pipeline != VK_NULL_HANDLE) {
#ifdef JOINT_NATIVE_RECORDER
        jr::objectRetire(12,jr::bits(_pipeline));
#endif
        vkDestroyPipeline(dev, _pipeline, nullptr);
    }
    if (_pipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(dev, _pipelineLayout, nullptr);

    delete[] _descSets;

    _descPool       = VK_NULL_HANDLE;
    _descSetLayout  = VK_NULL_HANDLE;
    _pipeline       = VK_NULL_HANDLE;
    _pipelineLayout = VK_NULL_HANDLE;
    _descSets       = nullptr;
    _framesInFlight = 0;
    _ctx            = nullptr;
}

// ======================================================================
// Internal: Compute Pipeline
// ======================================================================

void BC7Encoder::createPipeline() {
    VkDevice dev = _ctx->device;

    // Descriptor set layout: binding 0 = readonly source RGBA8 SSBO,
    //                        binding 1 = writeonly destination BC7-block SSBO.
    // Matches bc7_encode.comp's set=0 bindings 0/1 (both std430 storage buffers).
    VkDescriptorSetLayoutBinding bindings[2] = {};
    bindings[0].binding = 0;
    bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[0].descriptorCount = 1;
    bindings[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    bindings[1].binding = 1;
    bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[1].descriptorCount = 1;
    bindings[1].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    VkDescriptorSetLayoutCreateInfo dslci = {};
    dslci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslci.bindingCount = 2;
    dslci.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(dev, &dslci, nullptr, &_descSetLayout));

    // Push constants: { uint mip0Width, mip0Height, mipWidth, mipHeight,
    //                   footprint, srcOffset, dstOffset } == 28 bytes.
    VkPushConstantRange pcRange = {};
    pcRange.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    pcRange.offset = 0;
    pcRange.size = sizeof(BC7PushConstants);  // 28 bytes

    VkPipelineLayoutCreateInfo plci = {};
    plci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plci.setLayoutCount = 1;
    plci.pSetLayouts = &_descSetLayout;
    plci.pushConstantRangeCount = 1;
    plci.pPushConstantRanges = &pcRange;
    VK_CHECK(vkCreatePipelineLayout(dev, &plci, nullptr, &_pipelineLayout));

    // Defensive shader load (GPUCulling idiom): if the .spv is missing, warn
    // and return WITHOUT creating the pipeline so ready()==false and the
    // caller degrades to the uncompressed RGBA path instead of aborting.
    auto code = _ctx->loadShaderFile("shaders/bc7_encode.comp.spv");
    if (code.empty()) {
        fprintf(stderr, "BC7Encoder: bc7_encode.comp.spv not found, encoder disabled\n");
        return;  // _pipeline stays VK_NULL_HANDLE
    }

    VkShaderModule module = _ctx->createShaderModule(code);

    VkComputePipelineCreateInfo cpci = {};
    cpci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    cpci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    cpci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
    cpci.stage.module = module;
    cpci.stage.pName = "main";
    cpci.layout = _pipelineLayout;
    const auto pipelineResult=vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &cpci, nullptr, &_pipeline);
#ifdef JOINT_NATIVE_RECORDER
    jr::resourceComputePipelineCreated(cpci,_pipeline,pipelineResult);
#endif
    VK_CHECK(pipelineResult);

    vkDestroyShaderModule(dev, module, nullptr);
}

// ======================================================================
// Internal: Descriptors
//
// Allocate one descriptor set per frame in flight. The actual buffer
// bindings change per batch, so the descriptors are (re)written in
// recordEncodeBatch — not here.
// ======================================================================

void BC7Encoder::createDescriptors() {
    VkDevice dev = _ctx->device;

    // Pool: _framesInFlight sets, each holding 2 STORAGE_BUFFER descriptors.
    VkDescriptorPoolSize poolSize = {};
    poolSize.type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    poolSize.descriptorCount = 2 * _framesInFlight;

    VkDescriptorPoolCreateInfo dpci = {};
    dpci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpci.maxSets = _framesInFlight;
    dpci.poolSizeCount = 1;
    dpci.pPoolSizes = &poolSize;
    VK_CHECK(vkCreateDescriptorPool(dev, &dpci, nullptr, &_descPool));

    _descSets = new VkDescriptorSet[_framesInFlight];
    std::vector<VkDescriptorSetLayout> layouts(_framesInFlight, _descSetLayout);
    VkDescriptorSetAllocateInfo dsai = {};
    dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    dsai.descriptorPool = _descPool;
    dsai.descriptorSetCount = _framesInFlight;
    dsai.pSetLayouts = layouts.data();
    VK_CHECK(vkAllocateDescriptorSets(dev, &dsai, _descSets));
    // Descriptors are written per batch in recordEncodeBatch (buffers vary).
}

// ======================================================================
// GPU: Record an encode batch
// ======================================================================

void BC7Encoder::recordEncodeBatch(VkCommandBuffer cmd, uint32_t frameIndex,
                                   VkBuffer srcBuffer, VkBuffer dstBuffer,
                                   const BC7EncodeItem* items, uint32_t count) {
    if (!ready() || count == 0) return;
    if (frameIndex >= _framesInFlight) frameIndex = 0;  // guard

    VkDevice dev = _ctx->device;

    // (a) (Re)point this frame's descriptor set at the batch's buffers.
    //     GPUCulling storage-buffer write pattern: { buffer, 0, VK_WHOLE_SIZE }.
    VkDescriptorBufferInfo srcInfo = {};
    srcInfo.buffer = srcBuffer;
    srcInfo.offset = 0;
    srcInfo.range = VK_WHOLE_SIZE;

    VkDescriptorBufferInfo dstInfo = {};
    dstInfo.buffer = dstBuffer;
    dstInfo.offset = 0;
    dstInfo.range = VK_WHOLE_SIZE;

    VkWriteDescriptorSet writes[2] = {};
    writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[0].dstSet = _descSets[frameIndex];
    writes[0].dstBinding = 0;
    writes[0].descriptorCount = 1;
    writes[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[0].pBufferInfo = &srcInfo;

    writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[1].dstSet = _descSets[frameIndex];
    writes[1].dstBinding = 1;
    writes[1].descriptorCount = 1;
    writes[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[1].pBufferInfo = &dstInfo;

    vkUpdateDescriptorSets(dev, 2, writes, 0, nullptr);

    // (b) Bind pipeline.
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipeline);

    // (c) Bind the frame's descriptor set.
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE,
                            _pipelineLayout, 0, 1, &_descSets[frameIndex], 0, nullptr);

    // (d) One dispatch per (image, mip) item; one workgroup covers an 8x8 grid of
    //     4x4 blocks. Dispatch grid is sized to THIS mip's block count.
    for (uint32_t i = 0; i < count; i++) {
        const BC7EncodeItem& it = items[i];

        BC7PushConstants pc;
        pc.mip0Width  = it.mip0Width;
        pc.mip0Height = it.mip0Height;
        pc.mipWidth   = it.mipWidth;
        pc.mipHeight  = it.mipHeight;
        pc.footprint  = it.footprint;
        pc.srcOffset  = it.srcOffsetTexels;
        pc.dstOffset  = it.dstOffsetBlocks;
        pc.linearData = it.linearData;
        vkCmdPushConstants(cmd, _pipelineLayout, VK_SHADER_STAGE_COMPUTE_BIT,
                           0, sizeof(BC7PushConstants), &pc);

        uint32_t blocksX = (it.mipWidth  + 3u) / 4u;
        uint32_t blocksY = (it.mipHeight + 3u) / 4u;
        vkCmdDispatch(cmd, (blocksX + 7u) / 8u, (blocksY + 7u) / 8u, 1u);
    }
}
