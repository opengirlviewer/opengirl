#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateImage jr::objectCreateImage
#define vkCreateImageView jr::objectCreateView
#define vkDestroyBuffer jr::objectDestroyBuffer
#define vkDestroyImage jr::objectDestroyImage
#define vkDestroyImageView jr::objectDestroyView
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "hi_z_system.h"
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */

#include <cstdio>
#include <cstring>
#include <cmath>
#include <algorithm>

// ======================================================================
// S44: Hi-Z Occlusion Culling System
// ======================================================================

static uint32_t calcMipCount(uint32_t w, uint32_t h) {
    uint32_t levels = 1;
    while (w > 1 || h > 1) { w >>= 1; h >>= 1; levels++; }
    return levels;
}

void HiZSystem::init(VulkanContext* ctx, uint32_t width, uint32_t height) {
    _ctx = ctx;
    _pyramidWidth = width;
    _pyramidHeight = height;
    _mipCount = calcMipCount(width, height);

    createPyramidImage();
    createComputePipeline();
    createStagingBuffers();

    fprintf(stdout, "[HiZ] Initialized: %ux%u, %u mips, readback mips %u-%u\n",
            width, height, _mipCount, FIRST_READBACK_MIP, _mipCount - 1);
}

void HiZSystem::cleanup() {
    if (!_ctx) return;
    VkDevice dev = _ctx->device;

    destroyPyramid();

    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        if (_staging[i].buffer != VK_NULL_HANDLE) {
            vkDestroyBuffer(dev, _staging[i].buffer, nullptr);
            vkFreeMemory(dev, _staging[i].memory, nullptr);
        }
        _staging[i] = {};
    }

    if (_pipeline != VK_NULL_HANDLE) vkDestroyPipeline(dev, _pipeline, nullptr);
    if (_pipelineLayout != VK_NULL_HANDLE) vkDestroyPipelineLayout(dev, _pipelineLayout, nullptr);
    if (_descSetLayout != VK_NULL_HANDLE) vkDestroyDescriptorSetLayout(dev, _descSetLayout, nullptr);
    if (_descPool != VK_NULL_HANDLE) vkDestroyDescriptorPool(dev, _descPool, nullptr);

    _pipeline = VK_NULL_HANDLE;
    _pipelineLayout = VK_NULL_HANDLE;
    _descSetLayout = VK_NULL_HANDLE;
    _descPool = VK_NULL_HANDLE;
    _ctx = nullptr;
}

void HiZSystem::recreateOnResize(uint32_t width, uint32_t height) {
    if (!_ctx) return;
    ladder_gpu::device_wait_idle(_ctx->device);

    destroyPyramid();

    // Recreate staging (size may change)
    VkDevice dev = _ctx->device;
    for (int i = 0; i < FRAMES_IN_FLIGHT; i++) {
        if (_staging[i].buffer != VK_NULL_HANDLE) {
            vkDestroyBuffer(dev, _staging[i].buffer, nullptr);
            vkFreeMemory(dev, _staging[i].memory, nullptr);
        }
        _staging[i] = {};
    }

    _pyramidWidth = width;
    _pyramidHeight = height;
    _mipCount = calcMipCount(width, height);

    createPyramidImage();
    createStagingBuffers();

    _descriptorsCreated = false;
}

// ======================================================================
// Internal: Pyramid Image
// ======================================================================

void HiZSystem::createPyramidImage() {
    VkDevice dev = _ctx->device;

    // Create image with full mip chain
    VkImageCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
    ci.imageType = VK_IMAGE_TYPE_2D;
    ci.format = VK_FORMAT_R32_SFLOAT;
    ci.extent = { _pyramidWidth, _pyramidHeight, 1 };
    ci.mipLevels = _mipCount;
    ci.arrayLayers = 1;
    ci.samples = VK_SAMPLE_COUNT_1_BIT;
    ci.tiling = VK_IMAGE_TILING_OPTIMAL;
    ci.usage = VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
    ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    VK_CHECK(vkCreateImage(dev, &ci, nullptr, &_pyramidImage));

    VkMemoryRequirements reqs;
    vkGetImageMemoryRequirements(dev, _pyramidImage, &reqs);
    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = reqs.size;
    ai.memoryTypeIndex = _ctx->findMemoryType(reqs.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
    VK_CHECK(vkAllocateMemory(dev, &ai, nullptr, &_pyramidMemory));
    VK_CHECK(vkBindImageMemory(dev, _pyramidImage, _pyramidMemory, 0));

    // Per-mip views
    _mipViews = new VkImageView[_mipCount];
    for (uint32_t i = 0; i < _mipCount; i++) {
        VkImageViewCreateInfo vci = {};
        vci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
        vci.image = _pyramidImage;
        vci.viewType = VK_IMAGE_VIEW_TYPE_2D;
        vci.format = VK_FORMAT_R32_SFLOAT;
        vci.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        vci.subresourceRange.baseMipLevel = i;
        vci.subresourceRange.levelCount = 1;
        vci.subresourceRange.layerCount = 1;
        VK_CHECK(vkCreateImageView(dev, &vci, nullptr, &_mipViews[i]));
    }

    // Nearest sampler (no filtering — we want exact depth values)
    VkSamplerCreateInfo si = {};
    si.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    si.magFilter = VK_FILTER_NEAREST;
    si.minFilter = VK_FILTER_NEAREST;
    si.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
    si.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.maxLod = static_cast<float>(_mipCount);
    VK_CHECK(vkCreateSampler(dev, &si, nullptr, &_sampler));

    // Compute mip layout info
    _mipInfos = new MipInfo[_mipCount];
    uint32_t stagingOffset = 0;
    _readbackMipCount = 0;
    for (uint32_t i = 0; i < _mipCount; i++) {
        uint32_t mw = std::max(1u, _pyramidWidth >> i);
        uint32_t mh = std::max(1u, _pyramidHeight >> i);
        _mipInfos[i].width = mw;
        _mipInfos[i].height = mh;
        if (i >= FIRST_READBACK_MIP) {
            _mipInfos[i].stagingOffset = stagingOffset;
            stagingOffset += mw * mh * sizeof(float);
            _readbackMipCount++;
        } else {
            _mipInfos[i].stagingOffset = 0;
        }
    }
}

void HiZSystem::destroyPyramid() {
    if (!_ctx) return;
    VkDevice dev = _ctx->device;

    if (_depthInputView != VK_NULL_HANDLE) {
        vkDestroyImageView(dev, _depthInputView, nullptr);
        _depthInputView = VK_NULL_HANDLE;
    }
    _lastDepthImage = VK_NULL_HANDLE;

    if (_mipViews) {
        for (uint32_t i = 0; i < _mipCount; i++) {
            if (_mipViews[i] != VK_NULL_HANDLE)
                vkDestroyImageView(dev, _mipViews[i], nullptr);
        }
        delete[] _mipViews;
        _mipViews = nullptr;
    }

    if (_sampler != VK_NULL_HANDLE) {
        vkDestroySampler(dev, _sampler, nullptr);
        _sampler = VK_NULL_HANDLE;
    }

    if (_pyramidImage != VK_NULL_HANDLE) {
        vkDestroyImage(dev, _pyramidImage, nullptr);
        vkFreeMemory(dev, _pyramidMemory, nullptr);
        _pyramidImage = VK_NULL_HANDLE;
        _pyramidMemory = VK_NULL_HANDLE;
    }

    delete[] _mipInfos;
    _mipInfos = nullptr;

    _descriptorsCreated = false;
}

// ======================================================================
// Internal: Compute Pipeline
// ======================================================================

void HiZSystem::createComputePipeline() {
    VkDevice dev = _ctx->device;

    // Descriptor set layout: binding 0 = combined image sampler, binding 1 = storage image
    VkDescriptorSetLayoutBinding bindings[2] = {};
    bindings[0].binding = 0;
    bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    bindings[0].descriptorCount = 1;
    bindings[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    bindings[1].binding = 1;
    bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
    bindings[1].descriptorCount = 1;
    bindings[1].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    VkDescriptorSetLayoutCreateInfo dslci = {};
    dslci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslci.bindingCount = 2;
    dslci.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(dev, &dslci, nullptr, &_descSetLayout));

    // Push constants: ivec2 outputSize (8 bytes)
    VkPushConstantRange pcRange = {};
    pcRange.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    pcRange.offset = 0;
    // [WALLSFIX 2026-08-17] third int = the mode (0 = 1:1 copy for mip 0, 1 = 2x2 reduce).
    pcRange.size = sizeof(int32_t) * 3;

    VkPipelineLayoutCreateInfo plci = {};
    plci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plci.setLayoutCount = 1;
    plci.pSetLayouts = &_descSetLayout;
    plci.pushConstantRangeCount = 1;
    plci.pPushConstantRanges = &pcRange;
    VK_CHECK(vkCreatePipelineLayout(dev, &plci, nullptr, &_pipelineLayout));

    // Load shader
    auto code = _ctx->loadShaderFile("shaders/hiz_downsample.comp.spv");
    VkShaderModule module = _ctx->createShaderModule(code);

    VkComputePipelineCreateInfo cpci = {};
    cpci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    cpci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    cpci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
    cpci.stage.module = module;
    cpci.stage.pName = "main";
    cpci.layout = _pipelineLayout;
    VK_CHECK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &cpci, nullptr, &_pipeline));

    vkDestroyShaderModule(dev, module, nullptr);
}

// ======================================================================
// Internal: Staging Buffers
// ======================================================================

void HiZSystem::createStagingBuffers() {
    // Calculate total staging size (mips 3+)
    uint32_t totalSize = 0;
    for (uint32_t i = FIRST_READBACK_MIP; i < _mipCount; i++) {
        totalSize += _mipInfos[i].width * _mipInfos[i].height * sizeof(float);
    }
    if (totalSize == 0) totalSize = 4;  // minimum

    for (int f = 0; f < FRAMES_IN_FLIGHT; f++) {
        _staging[f].totalSize = totalSize;
        // P12e-perf: HOST_CACHED_BIT is critical — without it, reads from
        // write-combined memory cost ~500-1000ns each. With caching, ~5-30ns.
        // For 10K draws × 4 reads each, this is the difference between 20-40ms and 0.5-1ms.
        // Probe for HOST_CACHED support first; fall back to uncached if unavailable.
        VkMemoryPropertyFlags memFlags =
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
            VK_MEMORY_PROPERTY_HOST_CACHED_BIT;
        {
            VkPhysicalDeviceMemoryProperties memProps;
            vkGetPhysicalDeviceMemoryProperties(_ctx->physicalDevice, &memProps);
            bool hasCached = false;
            for (uint32_t m = 0; m < memProps.memoryTypeCount; m++) {
                if ((memProps.memoryTypes[m].propertyFlags & memFlags) == memFlags) {
                    hasCached = true;
                    break;
                }
            }
            if (!hasCached) {
                memFlags = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
                fprintf(stderr, "Hi-Z: HOST_CACHED not available, falling back to uncached staging\n");
            }
        }
        _ctx->createVkBuffer(totalSize,
                             VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                             memFlags,
                             _staging[f].buffer, _staging[f].memory);
        vkMapMemory(_ctx->device, _staging[f].memory, 0, totalSize, 0, &_staging[f].mapped);
        // Initialize to 0.0f (far plane in reversed-Z: near=1, far=0).
        // testOcclusion() returns false for pyramidDepth <= 0.001, so no false culling.
        memset(_staging[f].mapped, 0, totalSize);
        _staging[f].readable = false;
    }
}

// ======================================================================
// Internal: Descriptors (deferred — created on first use)
// ======================================================================

void HiZSystem::createDescriptors(VkImage depthImage) {
    VkDevice dev = _ctx->device;

    // Create depth input view if needed
    if (_lastDepthImage != depthImage) {
        if (_depthInputView != VK_NULL_HANDLE)
            vkDestroyImageView(dev, _depthInputView, nullptr);

        VkImageViewCreateInfo vci = {};
        vci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
        vci.image = depthImage;
        vci.viewType = VK_IMAGE_VIEW_TYPE_2D;
        vci.format = _ctx->depthFormat;
        vci.subresourceRange.aspectMask = VK_IMAGE_ASPECT_DEPTH_BIT;
        vci.subresourceRange.levelCount = 1;
        vci.subresourceRange.layerCount = 1;
        VK_CHECK(vkCreateImageView(dev, &vci, nullptr, &_depthInputView));
        _lastDepthImage = depthImage;
    }

    // Recreate pool + sets
    if (_descPool != VK_NULL_HANDLE) {
        vkDestroyDescriptorPool(dev, _descPool, nullptr);
        _descPool = VK_NULL_HANDLE;
    }
    delete[] _descSets;

    VkDescriptorPoolSize poolSizes[2] = {};
    poolSizes[0].type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    poolSizes[0].descriptorCount = _mipCount;
    poolSizes[1].type = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
    poolSizes[1].descriptorCount = _mipCount;

    VkDescriptorPoolCreateInfo dpci = {};
    dpci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpci.maxSets = _mipCount;
    dpci.poolSizeCount = 2;
    dpci.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(dev, &dpci, nullptr, &_descPool));

    _descSets = new VkDescriptorSet[_mipCount];
    std::vector<VkDescriptorSetLayout> layouts(_mipCount, _descSetLayout);
    VkDescriptorSetAllocateInfo dsai = {};
    dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    dsai.descriptorPool = _descPool;
    dsai.descriptorSetCount = _mipCount;
    dsai.pSetLayouts = layouts.data();
    VK_CHECK(vkAllocateDescriptorSets(dev, &dsai, _descSets));

    // Write descriptors: set[i] reads from source → writes to mip[i]
    for (uint32_t i = 0; i < _mipCount; i++) {
        VkDescriptorImageInfo inputInfo = {};
        inputInfo.sampler = _sampler;
        // Mip 0 reads from depth buffer; mip N reads from pyramid mip N-1
        inputInfo.imageView = (i == 0) ? _depthInputView : _mipViews[i - 1];
        inputInfo.imageLayout = (i == 0)
            ? VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL
            : VK_IMAGE_LAYOUT_GENERAL;

        VkDescriptorImageInfo outputInfo = {};
        outputInfo.imageView = _mipViews[i];
        outputInfo.imageLayout = VK_IMAGE_LAYOUT_GENERAL;

        VkWriteDescriptorSet writes[2] = {};
        writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[0].dstSet = _descSets[i];
        writes[0].dstBinding = 0;
        writes[0].descriptorCount = 1;
        writes[0].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[0].pImageInfo = &inputInfo;

        writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[1].dstSet = _descSets[i];
        writes[1].dstBinding = 1;
        writes[1].descriptorCount = 1;
        writes[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_IMAGE;
        writes[1].pImageInfo = &outputInfo;

        vkUpdateDescriptorSets(dev, 2, writes, 0, nullptr);
    }

    _descriptorsCreated = true;
}

// ======================================================================
// GPU: Build pyramid + copy to staging
// ======================================================================

void HiZSystem::recordBuildAndCopy(VkCommandBuffer cmd, VkImage depthImage, uint32_t frameIndex, bool drawnFrom) {
    if (!_ctx || _mipCount == 0) return;

    // Deferred descriptor creation (avoids init ordering issues)
    if (!_descriptorsCreated || _lastDepthImage != depthImage) {
        createDescriptors(depthImage);
    }

    // Transition entire pyramid to GENERAL for compute writes
    {
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.srcAccessMask = 0;
        barrier.dstAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
        barrier.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        barrier.newLayout = VK_IMAGE_LAYOUT_GENERAL;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.image = _pyramidImage;
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.levelCount = _mipCount;
        barrier.subresourceRange.layerCount = 1;
        vkCmdPipelineBarrier(cmd,
            drawnFrom ? VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT : VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
            VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
            0, 0, nullptr, 0, nullptr, 1, &barrier);
    }

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipeline);

    // Dispatch per mip level
    for (uint32_t i = 0; i < _mipCount; i++) {
        uint32_t mw = _mipInfos[i].width;
        uint32_t mh = _mipInfos[i].height;

        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE,
                                _pipelineLayout, 0, 1, &_descSets[i], 0, nullptr);

        // [WALLSFIX 2026-08-17] mip 0 is the SAME SIZE as the depth buffer it reads, so the
        // 2x2 reduce belongs at mip 1 and up. Running it at mip 0 stored a 2x downsample at
        // 1x indices and shifted every subsequent level's screen registration by a factor of
        // 2 — see the shader header and _WALLSFIX_PREREG_2026-08-17.md §1.
        // Default-ON; OPENGIRL_HIZ_MIP0=0 retreats to the old (mis-registered) behaviour.
        const int32_t mode = (i == 0 && _mip0Copy) ? 0 : 1;
        int32_t pc[3] = { static_cast<int32_t>(mw), static_cast<int32_t>(mh), mode };
        vkCmdPushConstants(cmd, _pipelineLayout, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof(pc), pc);

        vkCmdDispatch(cmd, (mw + 7) / 8, (mh + 7) / 8, 1);

        // Barrier: this mip must finish before it's read as input for the next mip
        if (i + 1 < _mipCount) {
            VkImageMemoryBarrier barrier = {};
            barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
            barrier.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
            barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
            barrier.oldLayout = VK_IMAGE_LAYOUT_GENERAL;
            barrier.newLayout = VK_IMAGE_LAYOUT_GENERAL;
            barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            barrier.image = _pyramidImage;
            barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
            barrier.subresourceRange.baseMipLevel = i;
            barrier.subresourceRange.levelCount = 1;
            barrier.subresourceRange.layerCount = 1;
            vkCmdPipelineBarrier(cmd,
                VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                0, 0, nullptr, 0, nullptr, 1, &barrier);
        }
    }

    // Copy mips 3+ to staging buffer
    if (_readbackMipCount > 0) {
        // Barrier: compute writes → transfer reads
        VkImageMemoryBarrier transferBarrier = {};
        transferBarrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        transferBarrier.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
        transferBarrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        transferBarrier.oldLayout = VK_IMAGE_LAYOUT_GENERAL;
        transferBarrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        transferBarrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        transferBarrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        transferBarrier.image = _pyramidImage;
        transferBarrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        transferBarrier.subresourceRange.baseMipLevel = FIRST_READBACK_MIP;
        transferBarrier.subresourceRange.levelCount = _readbackMipCount;
        transferBarrier.subresourceRange.layerCount = 1;
        vkCmdPipelineBarrier(cmd,
            VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
            0, 0, nullptr, 0, nullptr, 1, &transferBarrier);

        uint32_t fi = frameIndex % FRAMES_IN_FLIGHT;
        for (uint32_t i = FIRST_READBACK_MIP; i < _mipCount; i++) {
            VkBufferImageCopy region = {};
            region.bufferOffset = _mipInfos[i].stagingOffset;
            region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
            region.imageSubresource.mipLevel = i;
            region.imageSubresource.layerCount = 1;
            region.imageExtent = { _mipInfos[i].width, _mipInfos[i].height, 1 };

            vkCmdCopyImageToBuffer(cmd, _pyramidImage, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                                   _staging[fi].buffer, 1, &region);
        }
    }
}

void HiZSystem::markStagingReadable(uint32_t frameIndex) {
    uint32_t fi = frameIndex % FRAMES_IN_FLIGHT;
    _staging[fi].readable = true;
}

// ======================================================================
// CPU: raw point query against the readback pyramid (name-tag occlusion)
// ======================================================================
//
// Deliberately NOT testOcclusion(): that test is a production CULLING test and
// carries three guards that are correct for draws and wrong for a label — a hard
// `dist < 15 m` keep, a `5x farther than the occluder` threshold (K = 0.20), and a
// near-occluder guard. A name tag must vanish the moment a wall is in front of it at
// ANY distance. So this returns the raw tile depth and lets the caller do the compare
// with its own epsilon.
//
// Read-only. Touches only the persistently-mapped staging buffer and the mip table.
float HiZSystem::sampleReadbackNDC(float ndcX, float ndcY, uint32_t frameIndex) const {
    if (_readbackMipCount == 0 || _mipInfos == nullptr) return -1.0f;
    if (ndcX < -1.0f || ndcX > 1.0f || ndcY < -1.0f || ndcY > 1.0f) return -1.0f;

    const uint32_t fi = frameIndex % FRAMES_IN_FLIGHT;
    if (!_staging[fi].readable || !_staging[fi].mapped) return -1.0f;

    uint32_t mip = FIRST_READBACK_MIP;
    if (mip >= _mipCount) return -1.0f;

    const uint32_t mw = _mipInfos[mip].width;
    const uint32_t mh = _mipInfos[mip].height;
    if (mw == 0 || mh == 0) return -1.0f;

    // Centred 2x2. Centring (rather than master's floor(u) anchor) is the [HIZTILE]
    // lesson applied here: a +u/+v biased window jumps a whole texel as u crosses an
    // integer, which for a label reads as a flicker on a small camera rotation.
    const float u = (ndcX * 0.5f + 0.5f) * static_cast<float>(mw);
    const float v = (ndcY * 0.5f + 0.5f) * static_cast<float>(mh);
    const int32_t x0 = static_cast<int32_t>(std::floor(u - 0.5f));
    const int32_t y0 = static_cast<int32_t>(std::floor(v - 0.5f));

    const float* mipData = reinterpret_cast<const float*>(
        static_cast<const uint8_t*>(_staging[fi].mapped) + _mipInfos[mip].stagingOffset);

    float best = 1.0f;
    for (int dy = 0; dy <= 1; dy++) {
        for (int dx = 0; dx <= 1; dx++) {
            const int32_t sx = std::max(0, std::min(x0 + dx, static_cast<int32_t>(mw) - 1));
            const int32_t sy = std::max(0, std::min(y0 + dy, static_cast<int32_t>(mh) - 1));
            const float d = mipData[static_cast<size_t>(sy) * mw + sx];
            if (d < best) best = d;
        }
    }
    return best;
}

// ======================================================================
// CPU: Occlusion test
// ======================================================================

bool HiZSystem::testOcclusion(const float worldCenter[3], float worldRadius,
                               const float viewProj[16], const float cameraPos[3],
                               uint32_t frameIndex, NearPointOracle* oracle) const {
    _dbg.tested++;

    uint32_t fi = frameIndex % FRAMES_IN_FLIGHT;
    if (!_staging[fi].readable || !_staging[fi].mapped || _readbackMipCount == 0) {
        _dbg.skip_no_data++;
        return false;  // no data yet — don't cull
    }

    // Skip tiny or zero-radius objects (can't reliably test)
    if (worldRadius < 0.01f) { _dbg.skip_tiny_radius++; return false; }

    // Project sphere center to clip space: clipPos = viewProj * worldCenter
    float cx = worldCenter[0], cy = worldCenter[1], cz = worldCenter[2];
    float clipX = viewProj[0]*cx + viewProj[4]*cy + viewProj[8]*cz  + viewProj[12];
    float clipY = viewProj[1]*cx + viewProj[5]*cy + viewProj[9]*cz  + viewProj[13];
    float clipZ = viewProj[2]*cx + viewProj[6]*cy + viewProj[10]*cz + viewProj[14];
    float clipW = viewProj[3]*cx + viewProj[7]*cy + viewProj[11]*cz + viewProj[15];

    // Behind camera — don't cull (could be partially visible)
    if (clipW <= 0.0f) { _dbg.skip_behind_camera++; return false; }

    float invW = 1.0f / clipW;
    float ndcX = clipX * invW;
    float ndcY = clipY * invW;
    float ndcZ = clipZ * invW;  // reversed-Z: 1=near, 0=far

    // Off-screen — don't cull (frustum culling handles this)
    if (ndcX < -1.3f || ndcX > 1.3f || ndcY < -1.3f || ndcY > 1.3f) {
        _dbg.skip_offscreen++;
        return false;
    }

    // Compute screen-space radius (in pixels) for mip level selection
    float dist = sqrtf(
        (cx - cameraPos[0]) * (cx - cameraPos[0]) +
        (cy - cameraPos[1]) * (cy - cameraPos[1]) +
        (cz - cameraPos[2]) * (cz - cameraPos[2]));
    if (dist < 0.1f) { _dbg.skip_too_close++; return false; }

    // Approximate screen radius: project radius using perspective
    float screenRadius = (worldRadius / dist) * (_pyramidHeight * 0.5f);

    // Pick mip level: we want a mip where the sphere covers ~1 texel.
    // Add +1 for conservatism (coarser tile = more likely to contain object's true depth).
    float screenDiameter = screenRadius * 2.0f;
    if (screenDiameter < 1.0f) screenDiameter = 1.0f;
    uint32_t mipLevel = static_cast<uint32_t>(log2f(screenDiameter)) + 1;
    if (mipLevel < FIRST_READBACK_MIP) mipLevel = FIRST_READBACK_MIP;
    if (mipLevel >= _mipCount) mipLevel = _mipCount - 1;

    // Convert NDC to mip UV coordinates
    uint32_t mw = _mipInfos[mipLevel].width;
    uint32_t mh = _mipInfos[mipLevel].height;
    float u = (ndcX * 0.5f + 0.5f) * static_cast<float>(mw);
    float v = (ndcY * 0.5f + 0.5f) * static_cast<float>(mh);

    int32_t px = static_cast<int32_t>(u);
    int32_t py = static_cast<int32_t>(v);

    const float* mipData = reinterpret_cast<const float*>(
        static_cast<const uint8_t*>(_staging[fi].mapped) + _mipInfos[mipLevel].stagingOffset);

    // Master's window: the 2x2 at [px, px+1] x [py, py+1], MIN for reversed-Z (farthest
    // = smallest value). RETAINED — it is the retreat arm, it is the near-tile guard's
    // input below, and it is the [HIZTILE] oracle's baseline.
    float pyrCentre = 1.0f;
    for (int dy = 0; dy <= 1; dy++) {
        for (int dx = 0; dx <= 1; dx++) {
            int32_t sx = std::max(0, std::min(px + dx, static_cast<int32_t>(mw) - 1));
            int32_t sy = std::max(0, std::min(py + dy, static_cast<int32_t>(mh) - 1));
            float d = mipData[sy * mw + sx];
            if (d < pyrCentre) pyrCentre = d;
        }
    }

    // ── [HIZTILE] CONSERVATIVE FOOTPRINT WINDOW — THE FIX (2026-08-11, default-ON) ──
    // The residual left open by #7a (_HIZNP_FIX_RESULT_2026-08-10.md §4/§6) and the
    // owner's 2026-08-10 detail: at 17-21 m, a couple of DEGREES of camera rotation
    // flips objects in and out; a couple of METRES closer stabilises them permanently.
    //
    // Two independent defects in the window above, both fixed here:
    //
    //  (1) HALF-TEXEL ANCHOR BIAS. `px = (int)u` truncates and the window then extends
    //      only in the +u/+v direction, so it is NOT centred on the projected position.
    //      As `u` crosses an integer the entire window jumps one texel and pyramidDepth
    //      steps discontinuously — the verdict flips from an arbitrarily small rotation.
    //      THIS IS THE "COUPLE OF DEGREES" MECHANISM.
    //
    //  (2) THE WINDOW DOES NOT COVER THE OBJECT. A conservative occlusion test must find
    //      the FARTHEST depth anywhere in the object's screen footprint (reversed-Z: the
    //      MIN). The mip is picked so the sphere spans ~1 texel, but a 1-texel footprint
    //      straddling a boundary occupies 2x2 texels of which the biased window sees part.
    //
    // NOT DONE, and deliberately: sampling at the NEAR POINT's projected position. The
    // near point N = C + r*normalize(P-C) lies on the segment from the centre toward the
    // eye, i.e. ON the projection ray through C — and every point on a ray through the eye
    // projects to the SAME screen position. ndcX/ndcY are identical for N and C up to
    // float rounding. #7a correctly moved the DEPTH to the near point; there is no screen
    // position to move. The anchor and the footprint are the load-bearing things.
    //
    // PROOF THAT THIS CAN ONLY UN-CULL (same shape as the near-point proof in the header):
    //   for any h >= 0.5,  floor(u-h) <= floor(u)  and  ceil(u+h) >= floor(u)+1,
    //   so the new box is a superset of master's [floor(u), floor(u)+1].
    //   A MIN over a superset is <= the MIN over the subset => pyrFootprint <= pyrCentre.
    //   The cull test `ndcZ < pyr*K` is monotone increasing in pyr, so anything the new
    //   window culls, master's window also culled. STRICT SUBSET: no draw master kept can
    //   be removed by this change, so it cannot create a new disappearance anywhere.
    //
    // ⚠ AND IT IS AIRTIGHT BY CONSTRUCTION, NOT ONLY BY THAT ARGUMENT — LOAD-BEARING:
    // pyrFootprint is SEEDED WITH pyrCentre and the loop below only ever lowers it, so
    // pyrFootprint <= pyrCentre holds unconditionally. That matters because the argument
    // above assumes px == floor(u), and it is NOT: `static_cast<int32_t>(u)` truncates
    // TOWARD ZERO, and u can be negative here — the off-screen guard admits ndcX in
    // [-1.3, 1.3], so u ranges over [-0.15*mw, 1.15*mw]. For u in (-1, 0) master's px is
    // 0 while floor(u) is -1, and after clamping the box could be NARROWER than master's
    // 2x2 at a screen edge. The seed makes the effective window the UNION of master's 2x2
    // and the footprint box, which is a superset in every case — truncation semantics,
    // border clamping, and mip clamping included. Do not "optimise away" the seed.
    //
    // Cost: mipLevel = floor(log2(screenDiameter)) + 1 puts rTexels in [0.25, 0.5) whenever
    // the mip is not clamped, so h = 0.5 and the window is 2x2 or 3x3. The h = 4 cap binds
    // only for screen-filling objects whose mip clamped to _mipCount-1.
    //
    // ⚠ BE HONEST ABOUT WHICH HALF DOES THE WORK: because rTexels < 0.5 whenever the mip
    // is not clamped, the 0.5 floor binds almost always and the footprint term is nearly
    // inert. The dominant effect of this change is defect (1), the CENTRING — which is
    // also the one that matches the owner's scale. Worked example at his band: a piece of
    // worldRadius ~2 m at 20 m gives screenRadius ~54 px => mip 7, where the whole screen
    // is ~15x8 texels and ONE TEXEL IS ~128 SCREEN PIXELS. A couple of degrees of yaw at
    // ~60 deg FOV moves u by ~0.5 texel — exactly one boundary crossing of master's biased
    // window. That is the mechanism, at his numbers.
    //
    // REGISTERED NEXT LEVER (do not pre-empt it, and do not tune it blind): if the P2
    // owner's-band bar fails while P1 passes, raise the floor on h (0.5 -> 1.0) before
    // looking for a fourth defect. It buys stability at a real cull-rate cost, which is
    // why it is not taken speculatively here.
    float pyrFootprint = pyrCentre;
    if (_tileAnchor && !_tileNegCtl) {
        const float texel   = static_cast<float>(1u << mipLevel);
        const float rTexels = screenRadius / texel;
        const float h       = rTexels < 0.5f ? 0.5f : (rTexels > 4.0f ? 4.0f : rTexels);

        int32_t x0 = static_cast<int32_t>(std::floor(u - h));
        int32_t x1 = static_cast<int32_t>(std::ceil (u + h));
        int32_t y0 = static_cast<int32_t>(std::floor(v - h));
        int32_t y1 = static_cast<int32_t>(std::ceil (v + h));
        x0 = std::max(0, std::min(x0, static_cast<int32_t>(mw) - 1));
        x1 = std::max(0, std::min(x1, static_cast<int32_t>(mw) - 1));
        y0 = std::max(0, std::min(y0, static_cast<int32_t>(mh) - 1));
        y1 = std::max(0, std::min(y1, static_cast<int32_t>(mh) - 1));

        for (int32_t sy = y0; sy <= y1; sy++) {
            const float* row = mipData + static_cast<size_t>(sy) * mw;
            for (int32_t sx = x0; sx <= x1; sx++) {
                const float d = row[sx];
                if (d < pyrFootprint) pyrFootprint = d;
            }
        }
    }

    // Don't cull against background/sky tiles (depth ~0.0 in reversed-Z) — no reliable
    // occluder. Evaluated on the FOOTPRINT depth: it is <= pyrCentre, so this guard fires
    // at least as often as master's — the conservative direction, subset property intact.
    if (pyrFootprint <= 0.001f) { _dbg.skip_sky_tile++; return false; }

    // Don't cull against very near geometry. Camera near walls (or its own avatar, or a
    // passing one) produces near-depth tiles that falsely cull the rest of the room.
    //
    // ⚠ THE CONSTANT WAS WRONG BY ~50x AND THE GUARD WAS INERT (fixed 2026-08-17).
    // It read `pyrCentre > 0.70f` with a comment claiming that meant "< ~7m from camera".
    // Under this projection (reversed-Z, mat4Perspective fov aspect 0.1 1000 —
    // src/Viewer/Camera.hs:691) ndcZ = m14/D - m10 = 0.10001/D - 0.0001, so depth 0.70 is
    // D = 0.143 m — INSIDE the 0.1 m near plane's immediate neighbourhood. Nothing in a
    // depth buffer is ever 14 cm from the eye, so the guard never fired once.
    //
    // What that cost: the cull test `ndcZ < pyr*0.20` reduces to "cull iff d_object >
    // 5*d_occluder", so an occluder at 1 m culls everything past 5 m. With the guard dead,
    // every near object in the tile — the camera's own avatar at ~1 m, a passing avatar,
    // a pillar — silently removed the room behind it. MEASURED at Blue Moon after the
    // mip-0 registration fix: all 304 surviving culled rows across a 300 s leg were culled
    // against an occluder at 0.90-4.51 m. NOT ONE was a legitimate far occluder.
    //
    // The threshold is now DERIVED FROM THE PROJECTION at runtime rather than hardcoded as
    // a depth (setNearGuardDepth, called per frame from vk_engine.cpp with the live
    // projMatrix), because a hardcoded reversed-Z constant is exactly what went wrong here.
    // Semantics restored to the documented intent: an occluder nearer than
    // HIZ_NEAR_GUARD_METRES is not a reliable occluder, so KEEP the draw.
    //
    // This does not disable Hi-Z. With K = 0.20 a draw is only culled when it is 5x farther
    // than the occluder, so genuine long-range occlusion (a 150 m object behind a 20 m
    // ridge) still fires. It removes the regime in which the test could only be wrong.
    //
    // ⚠ EVALUATED ON pyrCentre, NOT pyrFootprint, AND THAT IS LOAD-BEARING. This guard
    // KEEPS a draw when the tile is near; a lower pyrFootprint would make it fire LESS,
    // which is the one place a wider window could remove a draw master kept and break the
    // subset proof above. Feeding it master's own 2x2 gives a bit-identical firing set.
    // It is also the semantically right input: the question is whether the camera is up
    // against a wall at THIS pixel, not anywhere in the object's footprint.
    if (pyrCentre > _nearGuardDepth) { _dbg.skip_near_tile++; return false; }

    const float pyramidDepth = pyrFootprint;

    // Don't cull nearby objects (within 15m) — room-scale geometry must stay visible.
    // S47: Reduced from 30m after fixing transparent depth test — base scene is now correct.
    if (dist < 15.0f) { _dbg.skip_near_dist++; return false; }

    // Reversed-Z: object depth < pyramid depth means object is behind all geometry in this tile.
    // Depth ≈ near/distance (non-linear), so K must be very conservative.
    // S47: K=0.20 means object must be ~5x farther than occluder to be culled.
    // Raised from 0.15 after fixing transparent depth test — base scene verified correct.
    // [HIZTILE] Both window verdicts on the CENTRE depth. `…Win` = master's biased 2x2,
    // retained as the retreat arm and the oracle baseline. pyrFootprint <= pyrCentre, so
    // centreOcc => centreOccWin: the centre-window gate is a SUPERSET, which is why it is
    // the gate for computing the near point below — every draw whose near point either
    // arm needs is covered, at exactly master's evaluation rate (master's gate WAS this).
    const bool centreOcc    = ndcZ < pyramidDepth * 0.20f;   // production (footprint)
    const bool centreOccWin = ndcZ < pyrCentre    * 0.20f;   // master's window

    // ── [HIZNP] NEAR-POINT CONSERVATISM — THE FIX (2026-08-10, default-ON) ──────────
    // The verdict is taken at the sphere's NEAREST point toward the camera, which is
    // what a conservative occlusion test is required to compare. ONLY the depth compared
    // here moves; the mip selection stays on the centre. (2026-08-11: the tile WINDOW is
    // now footprint-sized and centred — see [HIZTILE] above — but the anchor is still the
    // centre's projected position, and provably must be: the near point lies on the
    // projection ray through the centre and so projects to the same screen position.)
    //
    // Computed only when the centre already said "occluded": ndcZNear >= ndcZ always
    // (see hi_z_system.h), so a centre PASS implies a near-point pass and there is
    // nothing to compute. That also makes the fix a strict subset of master's culling.
    //
    // This is the arithmetic the hizg1-probes oracle used verbatim, and it is the
    // replacement that vk_engine.cpp's 2026-06-18 terrain-exemption note demands
    // before this test can be trusted ("DO NOT re-enable terrain occlusion culling
    // without first replacing the single-point sphere-center test").
    bool  nearOcc    = false;
    bool  nearOccWin = false;
    float ndcZNear   = ndcZ;
    if (centreOccWin) {
        const float r = _npNegCtl ? 0.0f : worldRadius;
        const float invDist = 1.0f / dist;                 // dist >= 15 here (guard above)
        const float nx = cx + r * (cameraPos[0] - cx) * invDist;
        const float ny = cy + r * (cameraPos[1] - cy) * invDist;
        const float nz = cz + r * (cameraPos[2] - cz) * invDist;

        const float nClipZ = viewProj[2]*nx + viewProj[6]*ny + viewProj[10]*nz + viewProj[14];
        const float nClipW = viewProj[3]*nx + viewProj[7]*ny + viewProj[11]*nz + viewProj[15];

        if (nClipW <= 0.0f) {
            // The near point is behind the camera: the sphere straddles the near plane
            // and must never be culled. Conservative, and the correct answer.
            ndcZNear   = 1.0f;
            nearOcc    = false;
            nearOccWin = false;
        } else {
            ndcZNear   = nClipZ * (1.0f / nClipW);
            nearOcc    = (ndcZNear < pyramidDepth * 0.20f);
            nearOccWin = (ndcZNear < pyrCentre    * 0.20f);
        }
    }

    const bool result = _npFix ? nearOcc : centreOcc;

    // [HIZTILE] The counterfactual verdict under MASTER'S window, taken on the SAME depth
    // production uses — the two fixes are kept in lockstep so this isolates the window and
    // nothing else. `tileSaved` is the population Fix B saves; by the subset proof it can
    // never be negative (there is no "resultWin false, result true" case).
    const bool resultWin = _npFix ? nearOccWin : centreOccWin;

    // Standing oracle: the false-occlusion class (centre culled it, near point keeps it).
    // On the fixed arm this is the population the fix SAVES; on the retreat arm it is
    // the live defect. Read-only — it never touches `result`.
    // Gated on centreOcc (the PRODUCTION window) so the [HIZNP] counters stay in lockstep
    // with the shipped verdict; `tileSaved` below carries master's-window comparison and
    // is filled on the wider centreOccWin gate so Fix B's own population is not truncated.
    // ── [HIZIDX] REGISTRATION ORACLE (leg-only, OPENGIRL_HIZIDX=1) ──────────────────────
    // Re-take the SAME footprint window at HALF the coordinate. Under the mis-registered
    // pyramid (mip 0 built with the 2x2 reduce at 1x indices) the content describing this
    // draw's true screen position lives at (u/2, v/2): mip-L texel q covers screen
    // 2^(L+1)*q, and we want 2^(L+1)*q == f*W, i.e. q = f*(W>>L)/2 = u/2.
    // A large `idxSaved` population on the RETREAT arm, concentrated in the 20-45 m band
    // and in the right/bottom half of the screen, convicts the shift. Near-zero falsifies
    // it and Rung 1 is dead as specified (_WALLSFIX_PREREG_2026-08-17.md §1.3).
    if (oracle && _idxOracle && centreOccWin) {
        const float uh = u * 0.5f, vh = v * 0.5f;
        float pyrHalf = 1.0f;
        const float texel   = static_cast<float>(1u << mipLevel);
        const float rTexels = screenRadius / texel;
        const float h       = rTexels < 0.5f ? 0.5f : (rTexels > 4.0f ? 4.0f : rTexels);
        int32_t hx0 = std::max(0, std::min(static_cast<int32_t>(std::floor(uh - h)), static_cast<int32_t>(mw) - 1));
        int32_t hx1 = std::max(0, std::min(static_cast<int32_t>(std::ceil (uh + h)), static_cast<int32_t>(mw) - 1));
        int32_t hy0 = std::max(0, std::min(static_cast<int32_t>(std::floor(vh - h)), static_cast<int32_t>(mh) - 1));
        int32_t hy1 = std::max(0, std::min(static_cast<int32_t>(std::ceil (vh + h)), static_cast<int32_t>(mh) - 1));
        for (int32_t sy = hy0; sy <= hy1; sy++) {
            const float* row = mipData + static_cast<size_t>(sy) * mw;
            for (int32_t sx = hx0; sx <= hx1; sx++) {
                const float d = row[sx];
                if (d < pyrHalf) pyrHalf = d;
            }
        }
        // Same verdict arithmetic production uses, on the halved-index depth.
        const bool halfOcc = (_npFix ? ndcZNear : ndcZ) < pyrHalf * 0.20f;
        oracle->idxEvaluated = true;
        oracle->pyrHalf      = pyrHalf;
        oracle->idxSaved     = result && !halfOcc;
        oracle->screenX      = (ndcX * 0.5f + 0.5f) * static_cast<float>(_pyramidWidth);
        oracle->screenY      = (ndcY * 0.5f + 0.5f) * static_cast<float>(_pyramidHeight);
    }

    if (oracle && centreOccWin) {
        oracle->evaluated      = centreOcc;
        oracle->centreOccluded = centreOcc;
        oracle->nearVisible    = !nearOcc;
        oracle->dist           = dist;
        oracle->radius         = worldRadius;
        oracle->ndcZ           = ndcZ;
        oracle->ndcZNear       = ndcZNear;
        oracle->pyramidDepth   = pyramidDepth;
        oracle->mipLevel       = mipLevel;
        oracle->pyrCentre      = pyrCentre;
        oracle->tileEvaluated  = true;
        oracle->tileSaved      = resultWin && !result;
    }

    if (result) {
        _dbg.culled++;
    } else {
        _dbg.fail_threshold++;
    }
    return result;
}
