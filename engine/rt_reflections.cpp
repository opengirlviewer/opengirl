#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateBuffer jr::objectCreateBuffer
#define vkDestroyBuffer jr::objectDestroyBuffer
#define vkDestroyImage jr::objectDestroyImage
#define vkDestroyImageView jr::objectDestroyView
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "rt_reflections.h"
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */
#include <cstring>
#include <cstdio>
#include <vector>
#include <algorithm>

// ======================================================================
// RTReflections -- Ray-traced reflections for glossy surfaces
//
// Traces single-bounce reflection rays. Only processes surfaces with
// roughness below threshold. Output: RGBA16F reflection texture.
// ======================================================================

void RTReflections::init(VulkanContext* ctx, RTAccel* accel, uint32_t width, uint32_t height) {
    _ctx = ctx;
    _accel = accel;
    _width = width;
    _height = height;

    if (!accel || !accel->isSupported()) {
        fprintf(stdout, "[RT-REFLECT] RT not supported — reflections disabled\n");
        return;
    }

    createReflectionImage(width, height);
    createDescriptors();
    createPipeline();
    createSBT();

    fprintf(stdout, "[RT-REFLECT] Initialized %ux%u reflection buffer\n", width, height);
}

void RTReflections::cleanup() {
    if (!_ctx) return;

    ladder_gpu::device_wait_idle(_ctx->device);

    if (_sbtBuffer != VK_NULL_HANDLE) {
        vkDestroyBuffer(_ctx->device, _sbtBuffer, nullptr);
        vkFreeMemory(_ctx->device, _sbtMemory, nullptr);
        _sbtBuffer = VK_NULL_HANDLE;
    }

    if (_rtPipeline != VK_NULL_HANDLE) {
        vkDestroyPipeline(_ctx->device, _rtPipeline, nullptr);
        _rtPipeline = VK_NULL_HANDLE;
    }
    if (_rtPipelineLayout != VK_NULL_HANDLE) {
        vkDestroyPipelineLayout(_ctx->device, _rtPipelineLayout, nullptr);
        _rtPipelineLayout = VK_NULL_HANDLE;
    }

    if (_descriptorPool != VK_NULL_HANDLE) {
        vkDestroyDescriptorPool(_ctx->device, _descriptorPool, nullptr);
        _descriptorPool = VK_NULL_HANDLE;
    }
    if (_descriptorSetLayout != VK_NULL_HANDLE) {
        vkDestroyDescriptorSetLayout(_ctx->device, _descriptorSetLayout, nullptr);
        _descriptorSetLayout = VK_NULL_HANDLE;
    }

    destroyReflectionImage();
}

void RTReflections::recreateOnResize(uint32_t width, uint32_t height) {
    if (!_accel || !_accel->isSupported()) return;
    if (width == _width && height == _height) return;

    _width = width;
    _height = height;

    ladder_gpu::device_wait_idle(_ctx->device);
    destroyReflectionImage();
    createReflectionImage(width, height);

    if (_descriptorPool != VK_NULL_HANDLE) {
        vkDestroyDescriptorPool(_ctx->device, _descriptorPool, nullptr);
        _descriptorPool = VK_NULL_HANDLE;
    }
    if (_descriptorSetLayout != VK_NULL_HANDLE) {
        vkDestroyDescriptorSetLayout(_ctx->device, _descriptorSetLayout, nullptr);
        _descriptorSetLayout = VK_NULL_HANDLE;
    }
    createDescriptors();
}

void RTReflections::createReflectionImage(uint32_t width, uint32_t height) {
    // Reflection buffer: RGBA16F storage image
    _ctx->createImage(width, height, VK_FORMAT_R16G16B16A16_SFLOAT,
                      VK_IMAGE_TILING_OPTIMAL,
                      VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                      VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                      _reflectionImage, _reflectionMemory);

    _reflectionView = _ctx->createImageView(_reflectionImage, VK_FORMAT_R16G16B16A16_SFLOAT,
                                             VK_IMAGE_ASPECT_COLOR_BIT);

    _ctx->transitionImageLayout(_reflectionImage, VK_FORMAT_R16G16B16A16_SFLOAT,
                                VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_GENERAL);

    if (_reflectionSampler == VK_NULL_HANDLE) {
        VkSamplerCreateInfo samplerInfo = {};
        samplerInfo.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        samplerInfo.magFilter = VK_FILTER_LINEAR;
        samplerInfo.minFilter = VK_FILTER_LINEAR;
        samplerInfo.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        samplerInfo.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        samplerInfo.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        samplerInfo.maxAnisotropy = 1.0f;
        VK_CHECK(vkCreateSampler(_ctx->device, &samplerInfo, nullptr, &_reflectionSampler));
    }
}

void RTReflections::destroyReflectionImage() {
    if (_reflectionView != VK_NULL_HANDLE) {
        vkDestroyImageView(_ctx->device, _reflectionView, nullptr);
        _reflectionView = VK_NULL_HANDLE;
    }
    if (_reflectionImage != VK_NULL_HANDLE) {
        vkDestroyImage(_ctx->device, _reflectionImage, nullptr);
        vkFreeMemory(_ctx->device, _reflectionMemory, nullptr);
        _reflectionImage = VK_NULL_HANDLE;
    }
    if (_reflectionSampler != VK_NULL_HANDLE) {
        vkDestroySampler(_ctx->device, _reflectionSampler, nullptr);
        _reflectionSampler = VK_NULL_HANDLE;
    }
}

void RTReflections::createDescriptors() {
    // Bindings:
    // 0: acceleration structure (TLAS)
    // 1: storage image (reflection output)
    // 2: sampled image (G-buffer position)
    // 3: sampled image (G-buffer normal)
    // 4: sampled image (G-buffer albedo — for hit color)
    VkDescriptorSetLayoutBinding bindings[5] = {};

    bindings[0].binding = 0;
    bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_ACCELERATION_STRUCTURE_KHR;
    bindings[0].descriptorCount = 1;
    bindings[0].stageFlags = VK_SHADER_STAGE_RAYGEN_BIT_KHR | VK_SHADER_STAGE_CLOSEST_HIT_BIT_KHR;

    bindings[1].binding = 1;
    bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
    bindings[1].descriptorCount = 1;
    bindings[1].stageFlags = VK_SHADER_STAGE_RAYGEN_BIT_KHR;

    bindings[2].binding = 2;
    bindings[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    bindings[2].descriptorCount = 1;
    bindings[2].stageFlags = VK_SHADER_STAGE_RAYGEN_BIT_KHR;

    bindings[3].binding = 3;
    bindings[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    bindings[3].descriptorCount = 1;
    bindings[3].stageFlags = VK_SHADER_STAGE_RAYGEN_BIT_KHR;

    bindings[4].binding = 4;
    bindings[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    bindings[4].descriptorCount = 1;
    bindings[4].stageFlags = VK_SHADER_STAGE_RAYGEN_BIT_KHR | VK_SHADER_STAGE_CLOSEST_HIT_BIT_KHR;

    VkDescriptorSetLayoutCreateInfo layoutInfo = {};
    layoutInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    layoutInfo.bindingCount = 5;
    layoutInfo.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &layoutInfo, nullptr, &_descriptorSetLayout));

    VkDescriptorPoolSize poolSizes[] = {
        { VK_DESCRIPTOR_TYPE_ACCELERATION_STRUCTURE_KHR, 1 },
        { VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, 1 },
        { VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 3 },
    };

    VkDescriptorPoolCreateInfo poolInfo = {};
    poolInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    poolInfo.maxSets = 1;
    poolInfo.poolSizeCount = 3;
    poolInfo.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &poolInfo, nullptr, &_descriptorPool));

    VkDescriptorSetAllocateInfo allocInfo = {};
    allocInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    allocInfo.descriptorPool = _descriptorPool;
    allocInfo.descriptorSetCount = 1;
    allocInfo.pSetLayouts = &_descriptorSetLayout;
    VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &allocInfo, &_descriptorSet));
}

void RTReflections::updateDescriptors(VkAccelerationStructureKHR tlas,
                                       VkImageView positionView, VkImageView normalView,
                                       VkImageView albedoView) {
    VkWriteDescriptorSetAccelerationStructureKHR accelWrite = {};
    accelWrite.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET_ACCELERATION_STRUCTURE_KHR;
    accelWrite.accelerationStructureCount = 1;
    accelWrite.pAccelerationStructures = &tlas;

    VkDescriptorImageInfo reflImageInfo = {};
    reflImageInfo.imageView = _reflectionView;
    reflImageInfo.imageLayout = VK_IMAGE_LAYOUT_GENERAL;

    VkDescriptorImageInfo posImageInfo = {};
    posImageInfo.imageView = positionView;
    posImageInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    posImageInfo.sampler = _reflectionSampler;

    VkDescriptorImageInfo normalImageInfo = {};
    normalImageInfo.imageView = normalView;
    normalImageInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    normalImageInfo.sampler = _reflectionSampler;

    VkDescriptorImageInfo albedoImageInfo = {};
    albedoImageInfo.imageView = albedoView;
    albedoImageInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    albedoImageInfo.sampler = _reflectionSampler;

    VkWriteDescriptorSet writes[5] = {};

    writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[0].dstSet = _descriptorSet;
    writes[0].dstBinding = 0;
    writes[0].descriptorCount = 1;
    writes[0].descriptorType = VK_DESCRIPTOR_TYPE_ACCELERATION_STRUCTURE_KHR;
    writes[0].pNext = &accelWrite;

    writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[1].dstSet = _descriptorSet;
    writes[1].dstBinding = 1;
    writes[1].descriptorCount = 1;
    writes[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
    writes[1].pImageInfo = &reflImageInfo;

    writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[2].dstSet = _descriptorSet;
    writes[2].dstBinding = 2;
    writes[2].descriptorCount = 1;
    writes[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[2].pImageInfo = &posImageInfo;

    writes[3].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[3].dstSet = _descriptorSet;
    writes[3].dstBinding = 3;
    writes[3].descriptorCount = 1;
    writes[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[3].pImageInfo = &normalImageInfo;

    writes[4].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[4].dstSet = _descriptorSet;
    writes[4].dstBinding = 4;
    writes[4].descriptorCount = 1;
    writes[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[4].pImageInfo = &albedoImageInfo;

    vkUpdateDescriptorSets(_ctx->device, 5, writes, 0, nullptr);
}

void RTReflections::createPipeline() {
    if (!_accel || !_accel->vkCreateRayTracingPipelinesKHR) return;

    VkPushConstantRange pushRange = {};
    pushRange.stageFlags = VK_SHADER_STAGE_RAYGEN_BIT_KHR;
    pushRange.offset = 0;
    pushRange.size = sizeof(RTReflectionPushConstants);

    VkPipelineLayoutCreateInfo layoutInfo = {};
    layoutInfo.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    layoutInfo.setLayoutCount = 1;
    layoutInfo.pSetLayouts = &_descriptorSetLayout;
    layoutInfo.pushConstantRangeCount = 1;
    layoutInfo.pPushConstantRanges = &pushRange;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &layoutInfo, nullptr, &_rtPipelineLayout));

    std::string shaderDir = getExeDir() + "shaders/";
    auto rgenCode = _ctx->loadShaderFile((shaderDir + "rt_reflect.rgen.spv").c_str());
    auto rmissCode = _ctx->loadShaderFile((shaderDir + "rt_reflect.rmiss.spv").c_str());
    auto rchitCode = _ctx->loadShaderFile((shaderDir + "rt_reflect.rchit.spv").c_str());

    if (rgenCode.empty() || rmissCode.empty() || rchitCode.empty()) {
        fprintf(stdout, "[RT-REFLECT] Shader SPV files not found — pipeline creation deferred\n");
        return;
    }

    VkShaderModule rgenModule = _ctx->createShaderModule(rgenCode);
    VkShaderModule rmissModule = _ctx->createShaderModule(rmissCode);
    VkShaderModule rchitModule = _ctx->createShaderModule(rchitCode);

    VkPipelineShaderStageCreateInfo stages[3] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_RAYGEN_BIT_KHR;
    stages[0].module = rgenModule;
    stages[0].pName = "main";

    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_MISS_BIT_KHR;
    stages[1].module = rmissModule;
    stages[1].pName = "main";

    stages[2].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[2].stage = VK_SHADER_STAGE_CLOSEST_HIT_BIT_KHR;
    stages[2].module = rchitModule;
    stages[2].pName = "main";

    VkRayTracingShaderGroupCreateInfoKHR groups[3] = {};
    groups[0].sType = VK_STRUCTURE_TYPE_RAY_TRACING_SHADER_GROUP_CREATE_INFO_KHR;
    groups[0].type = VK_RAY_TRACING_SHADER_GROUP_TYPE_GENERAL_KHR;
    groups[0].generalShader = 0;
    groups[0].closestHitShader = VK_SHADER_UNUSED_KHR;
    groups[0].anyHitShader = VK_SHADER_UNUSED_KHR;
    groups[0].intersectionShader = VK_SHADER_UNUSED_KHR;

    groups[1].sType = VK_STRUCTURE_TYPE_RAY_TRACING_SHADER_GROUP_CREATE_INFO_KHR;
    groups[1].type = VK_RAY_TRACING_SHADER_GROUP_TYPE_GENERAL_KHR;
    groups[1].generalShader = 1;
    groups[1].closestHitShader = VK_SHADER_UNUSED_KHR;
    groups[1].anyHitShader = VK_SHADER_UNUSED_KHR;
    groups[1].intersectionShader = VK_SHADER_UNUSED_KHR;

    groups[2].sType = VK_STRUCTURE_TYPE_RAY_TRACING_SHADER_GROUP_CREATE_INFO_KHR;
    groups[2].type = VK_RAY_TRACING_SHADER_GROUP_TYPE_TRIANGLES_HIT_GROUP_KHR;
    groups[2].generalShader = VK_SHADER_UNUSED_KHR;
    groups[2].closestHitShader = 2;
    groups[2].anyHitShader = VK_SHADER_UNUSED_KHR;
    groups[2].intersectionShader = VK_SHADER_UNUSED_KHR;

    VkRayTracingPipelineCreateInfoKHR pipelineInfo = {};
    pipelineInfo.sType = VK_STRUCTURE_TYPE_RAY_TRACING_PIPELINE_CREATE_INFO_KHR;
    pipelineInfo.stageCount = 3;
    pipelineInfo.pStages = stages;
    pipelineInfo.groupCount = 3;
    pipelineInfo.pGroups = groups;
    pipelineInfo.maxPipelineRayRecursionDepth = 1;
    pipelineInfo.layout = _rtPipelineLayout;

    VkResult result = _accel->vkCreateRayTracingPipelinesKHR(
        _ctx->device, VK_NULL_HANDLE, VK_NULL_HANDLE, 1, &pipelineInfo, nullptr, &_rtPipeline);

    vkDestroyShaderModule(_ctx->device, rgenModule, nullptr);
    vkDestroyShaderModule(_ctx->device, rmissModule, nullptr);
    vkDestroyShaderModule(_ctx->device, rchitModule, nullptr);

    if (result != VK_SUCCESS) {
        fprintf(stderr, "[RT-REFLECT] Pipeline creation failed: %d\n", result);
        _rtPipeline = VK_NULL_HANDLE;
    }
}

void RTReflections::createSBT() {
    if (!_accel || !_rtPipeline) return;

    uint32_t handleSize = _accel->shaderGroupHandleSize();
    uint32_t handleAlignment = _accel->shaderGroupHandleAlignment();
    uint32_t baseAlignment = _accel->shaderGroupBaseAlignment();
    uint32_t handleSizeAligned = (handleSize + handleAlignment - 1) & ~(handleAlignment - 1);
    // H19: space SBT groups by baseStride so each region's device address is a multiple of
    // shaderGroupBaseAlignment (VUID-vkCmdTraceRaysKHR-pRayGenShaderBindingTable-03682 etc.).
    // handleSizeAligned only rounds to shaderGroupHandleAlignment, leaving miss/hit misaligned.
    uint32_t baseStride = (handleSizeAligned + baseAlignment - 1) & ~(baseAlignment - 1);
    uint32_t groupCount = 3;
    uint32_t sbtSize = groupCount * baseStride;

    std::vector<uint8_t> handleData(groupCount * handleSize);
    VK_CHECK(_accel->vkGetRayTracingShaderGroupHandlesKHR(
        _ctx->device, _rtPipeline, 0, groupCount,
        handleData.size(), handleData.data()));

    VkBufferCreateInfo bufInfo = {};
    bufInfo.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bufInfo.size = sbtSize;
    bufInfo.usage = VK_BUFFER_USAGE_SHADER_BINDING_TABLE_BIT_KHR |
                    VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT;
    VK_CHECK(vkCreateBuffer(_ctx->device, &bufInfo, nullptr, &_sbtBuffer));

    VkMemoryRequirements memReqs;
    vkGetBufferMemoryRequirements(_ctx->device, _sbtBuffer, &memReqs);

    VkMemoryAllocateFlagsInfo allocFlags = {};
    allocFlags.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_FLAGS_INFO;
    allocFlags.flags = VK_MEMORY_ALLOCATE_DEVICE_ADDRESS_BIT;

    VkMemoryAllocateInfo allocInfo = {};
    allocInfo.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    allocInfo.pNext = &allocFlags;
    allocInfo.allocationSize = memReqs.size;
    allocInfo.memoryTypeIndex = _ctx->findMemoryType(memReqs.memoryTypeBits,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
    VK_CHECK(vkAllocateMemory(_ctx->device, &allocInfo, nullptr, &_sbtMemory));
    VK_CHECK(vkBindBufferMemory(_ctx->device, _sbtBuffer, _sbtMemory, 0));

    void* mapped = nullptr;
    VK_CHECK(vkMapMemory(_ctx->device, _sbtMemory, 0, sbtSize, 0, &mapped));
    uint8_t* pDst = static_cast<uint8_t*>(mapped);
    for (uint32_t i = 0; i < groupCount; i++) {
        memcpy(pDst + i * baseStride,
               handleData.data() + i * handleSize,
               handleSize);
    }
    vkUnmapMemory(_ctx->device, _sbtMemory);

    VkDeviceAddress sbtAddr = _accel->getBufferDeviceAddress(_sbtBuffer);

    // H19: regions spaced by baseStride so each deviceAddress is shaderGroupBaseAlignment-
    // aligned. rgen requires size == stride (VUID-03681); miss/hit stride need only be a
    // multiple of shaderGroupHandleAlignment, so they keep handleSizeAligned.
    _rgenRegion.deviceAddress = sbtAddr;
    _rgenRegion.stride = baseStride;
    _rgenRegion.size = baseStride;

    _missRegion.deviceAddress = sbtAddr + baseStride;
    _missRegion.stride = handleSizeAligned;
    _missRegion.size = handleSizeAligned;

    _hitRegion.deviceAddress = sbtAddr + 2 * baseStride;
    _hitRegion.stride = handleSizeAligned;
    _hitRegion.size = handleSizeAligned;

    _callRegion = {};
}

void RTReflections::traceRays(VkCommandBuffer cmd, VkAccelerationStructureKHR tlas,
                               VkImageView positionView, VkImageView normalView,
                               VkImageView albedoView,
                               const float cameraPos[3], const float invViewProj[16],
                               uint32_t frameIndex) {
    if (!_rtPipeline || !_accel || _quality == RTReflectionQuality::Off) return;

    updateDescriptors(tlas, positionView, normalView, albedoView);

    RTReflectionPushConstants push = {};
    memcpy(push.cameraPos, cameraPos, sizeof(float) * 3);
    push.cameraPos[3] = 256.0f;  // max reflection distance
    memcpy(push.invViewProj, invViewProj, sizeof(float) * 16);
    push.width = _width;
    push.height = _height;
    push.frameIndex = frameIndex;
    push.roughnessThreshold = _roughnessThreshold;

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_RAY_TRACING_KHR, _rtPipeline);
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_RAY_TRACING_KHR,
                             _rtPipelineLayout, 0, 1, &_descriptorSet, 0, nullptr);
    vkCmdPushConstants(cmd, _rtPipelineLayout, VK_SHADER_STAGE_RAYGEN_BIT_KHR,
                        0, sizeof(push), &push);

    _accel->vkCmdTraceRaysKHR(cmd,
        &_rgenRegion, &_missRegion, &_hitRegion, &_callRegion,
        _width, _height, 1);

    // Barrier: storage write -> shader read
    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
    barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    barrier.oldLayout = VK_IMAGE_LAYOUT_GENERAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_GENERAL;
    barrier.image = _reflectionImage;
    barrier.subresourceRange = { VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1 };

    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_RAY_TRACING_SHADER_BIT_KHR,
        VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
        0, 0, nullptr, 0, nullptr, 1, &barrier);
}
