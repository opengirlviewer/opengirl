#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/joint_inputs.h"
#include "tests/material_oracle/joint_resource_prelude.h"
#define vkCreateGraphicsPipelines jr::inputCreatePipelines
#define vkDestroyPipeline jr::inputDestroyPipeline
#define vkAllocateDescriptorSets jr::objectAllocateSets
#define vkUpdateDescriptorSets jr::objectDescriptors
#define vkDestroyDescriptorPool jr::objectDestroyPool
#define vkCmdBeginRenderPass jr::objectBeginPass
#define vkCmdEndRenderPass jr::objectEndPass
#define vkCmdBindPipeline jr::vkPipeline
#define vkCmdBindDescriptorSets jr::vkBind
#define vkCmdSetViewport jr::inputViewport
#define vkCmdSetScissor jr::inputScissor
#define vkCmdPushConstants jr::inputPush
#define vkCmdDraw jr::inputDraw
#define vkMapMemory jr::resourcePreludeMap
#define vkUnmapMemory jr::resourcePreludeUnmap
#endif
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateDescriptorSetLayout jr::resourceCreateSetLayout
#define vkDestroyDescriptorSetLayout jr::resourceDestroySetLayout
#define vkCreatePipelineLayout jr::resourceCreatePipelineLayout
#define vkDestroyPipelineLayout jr::resourceDestroyPipelineLayout
#define vkDestroyShaderModule jr::resourceDestroyShader
#define vkCreateSampler jr::objectCreateSampler
#define vkDestroySampler jr::objectDestroySampler
#endif
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#define vkDestroyImage jr::objectDestroyImage
#define vkDestroyImageView jr::objectDestroyView
#define vkCreateRenderPass jr::objectCreateRenderPass
#define vkDestroyRenderPass jr::objectDestroyRenderPass
#define vkCreateFramebuffer jr::objectCreateFramebuffer
#define vkDestroyFramebuffer jr::objectDestroyFramebuffer
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "ssao_system.h"

#include <cstdio>
#include <cstring>
#include <cmath>
#include <cstdlib>
#include <array>

// ======================================================================
// SSAOSystem — HBAO+ quarter-resolution ambient occlusion
// ======================================================================

void SSAOSystem::init(VulkanContext* ctx, uint32_t fullWidth, uint32_t fullHeight) {
    _ctx = ctx;
    initResources(fullWidth, fullHeight);
    {
#ifdef JOINT_NATIVE_RECORDER
        jr::ResourcePreludeScope ssaoInitialization(5);
#endif
        initNoiseTexture();
        initRenderPasses();
    }
    initFramebuffers();
    initDescriptorPool();
    initSSAOPipeline();
    initBlurPipeline();
    initDescriptorSets();
    fprintf(stdout, "SSAO system initialized (%ux%u quarter-res)\n", _aoWidth, _aoHeight);
}

void SSAOSystem::cleanup() {
    if (!_ctx) return;
    VkDevice device = _ctx->device;

    cleanupResources();

    // Pipelines
    if (_ssaoPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _ssaoPipeline, nullptr);
    if (_ssaoPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _ssaoPipelineLayout, nullptr);
    if (_blurPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _blurPipeline, nullptr);
    if (_blurPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _blurPipelineLayout, nullptr);

    // Descriptor layouts
    if (_ssaoDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _ssaoDescSetLayout, nullptr);
    if (_blurDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _blurDescSetLayout, nullptr);

    // Render passes
    if (_ssaoRenderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(device, _ssaoRenderPass, nullptr);
    if (_blurRenderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(device, _blurRenderPass, nullptr);

    // Noise texture
    if (_noiseView != VK_NULL_HANDLE)
        vkDestroyImageView(device, _noiseView, nullptr);
    if (_noiseImage != VK_NULL_HANDLE)
        vkDestroyImage(device, _noiseImage, nullptr);
    if (_noiseMemory != VK_NULL_HANDLE)
        vkFreeMemory(device, _noiseMemory, nullptr);

    // Descriptor pool
    if (_descriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(device, _descriptorPool, nullptr);

    // Sampler
    if (_aoSampler != VK_NULL_HANDLE)
        vkDestroySampler(device, _aoSampler, nullptr);

    _ssaoDescSets.fill(VK_NULL_HANDLE);
    _blurDescSets.fill(VK_NULL_HANDLE);
    _descriptorPool = VK_NULL_HANDLE;
    _ctx = nullptr;
    fprintf(stdout, "SSAO system cleaned up\n");
}

void SSAOSystem::recreateOnResize(uint32_t fullWidth, uint32_t fullHeight) {
    cleanupResources();
    initResources(fullWidth, fullHeight);
    initFramebuffers();
    // PIN_ENGINE: Keep the lifetime-allocated descriptor sets across resize.
    // recordSSAOPass rewrites every extent-bound image view before binding them;
    // allocating replacement pairs here would exhaust the fixed per-slot pool.
    fprintf(stdout, "SSAO system resized (%ux%u quarter-res)\n", _aoWidth, _aoHeight);
}

// ======================================================================
// Resource creation / cleanup
// ======================================================================

void SSAOSystem::initResources(uint32_t fullWidth, uint32_t fullHeight) {
    _aoWidth = (fullWidth + 1) / 2;    // quarter-res = half dimensions
    _aoHeight = (fullHeight + 1) / 2;
    if (_aoWidth == 0) _aoWidth = 1;
    if (_aoHeight == 0) _aoHeight = 1;

    // R8_UNORM for AO factor (0 = fully occluded, 1 = no occlusion)
    VkFormat aoFormat = VK_FORMAT_R8_UNORM;

    // Raw SSAO output
    _ctx->createImage(_aoWidth, _aoHeight,
                      aoFormat, VK_IMAGE_TILING_OPTIMAL,
                      VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                      VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                      _aoImage, _aoMemory);
    _aoView = _ctx->createImageView(_aoImage, aoFormat, VK_IMAGE_ASPECT_COLOR_BIT);

    // Blurred AO output
    _ctx->createImage(_aoWidth, _aoHeight,
                      aoFormat, VK_IMAGE_TILING_OPTIMAL,
                      VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                      VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                      _aoBlurredImage, _aoBlurredMemory);
    _aoBlurredView = _ctx->createImageView(_aoBlurredImage, aoFormat, VK_IMAGE_ASPECT_COLOR_BIT);

    // Sampler for AO textures (linear, clamp-to-edge)
    if (_aoSampler == VK_NULL_HANDLE) {
        VkSamplerCreateInfo si = {};
        si.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        si.magFilter = VK_FILTER_LINEAR;
        si.minFilter = VK_FILTER_LINEAR;
        si.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
        si.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        si.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        si.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        si.maxLod = 0.0f;
        VK_CHECK(vkCreateSampler(_ctx->device, &si, nullptr, &_aoSampler));
    }
}

void SSAOSystem::cleanupResources() {
    if (!_ctx) return;
    VkDevice device = _ctx->device;

    // Framebuffers
    if (_ssaoFramebuffer != VK_NULL_HANDLE) {
        vkDestroyFramebuffer(device, _ssaoFramebuffer, nullptr);
        _ssaoFramebuffer = VK_NULL_HANDLE;
    }
    if (_blurFramebuffer != VK_NULL_HANDLE) {
        vkDestroyFramebuffer(device, _blurFramebuffer, nullptr);
        _blurFramebuffer = VK_NULL_HANDLE;
    }

    // AO images
    if (_aoView != VK_NULL_HANDLE) {
        vkDestroyImageView(device, _aoView, nullptr);
        _aoView = VK_NULL_HANDLE;
    }
    if (_aoImage != VK_NULL_HANDLE) {
        vkDestroyImage(device, _aoImage, nullptr);
        _aoImage = VK_NULL_HANDLE;
    }
    if (_aoMemory != VK_NULL_HANDLE) {
        vkFreeMemory(device, _aoMemory, nullptr);
        _aoMemory = VK_NULL_HANDLE;
    }

    // Blurred AO images
    if (_aoBlurredView != VK_NULL_HANDLE) {
        vkDestroyImageView(device, _aoBlurredView, nullptr);
        _aoBlurredView = VK_NULL_HANDLE;
    }
    if (_aoBlurredImage != VK_NULL_HANDLE) {
        vkDestroyImage(device, _aoBlurredImage, nullptr);
        _aoBlurredImage = VK_NULL_HANDLE;
    }
    if (_aoBlurredMemory != VK_NULL_HANDLE) {
        vkFreeMemory(device, _aoBlurredMemory, nullptr);
        _aoBlurredMemory = VK_NULL_HANDLE;
    }
}

// ======================================================================
// 4x4 noise texture for HBAO+ random rotation
// ======================================================================

void SSAOSystem::initNoiseTexture() {
    // 4x4 random rotation vectors in tangent space
    // Each texel = (cos(angle), sin(angle), 0, 0) packed as R8G8B8A8_UNORM
    constexpr int NOISE_DIM = 4;
    uint8_t noiseData[NOISE_DIM * NOISE_DIM * 4];

    // Deterministic pseudo-random angles for reproducibility
    static const float angles[16] = {
        0.0f, 2.094f, 4.189f, 1.047f,
        3.142f, 5.236f, 0.524f, 2.618f,
        4.712f, 0.785f, 2.356f, 3.927f,
        5.498f, 1.309f, 3.665f, 5.890f
    };

    for (int i = 0; i < NOISE_DIM * NOISE_DIM; i++) {
        float cosA = cosf(angles[i]);
        float sinA = sinf(angles[i]);
        // Map [-1,1] to [0,255]
        noiseData[i * 4 + 0] = static_cast<uint8_t>((cosA * 0.5f + 0.5f) * 255.0f);
        noiseData[i * 4 + 1] = static_cast<uint8_t>((sinA * 0.5f + 0.5f) * 255.0f);
        noiseData[i * 4 + 2] = 0;
        noiseData[i * 4 + 3] = 255;
    }

    // Create image
    _ctx->createImage(NOISE_DIM, NOISE_DIM,
                      VK_FORMAT_R8G8B8A8_UNORM, VK_IMAGE_TILING_OPTIMAL,
                      VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                      VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                      _noiseImage, _noiseMemory);
    _noiseView = _ctx->createImageView(_noiseImage, VK_FORMAT_R8G8B8A8_UNORM, VK_IMAGE_ASPECT_COLOR_BIT);

    // Upload noise data
    VkDeviceSize imageSize = NOISE_DIM * NOISE_DIM * 4;
    VkBuffer stagingBuffer;
    VkDeviceMemory stagingMemory;
    _ctx->createVkBuffer(imageSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                         VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                         stagingBuffer, stagingMemory);

    void* mapped;
    VK_CHECK(vkMapMemory(_ctx->device, stagingMemory, 0, imageSize, 0, &mapped));
    memcpy(mapped, noiseData, imageSize);
#ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeUpload(stagingBuffer, stagingMemory, 0, imageSize, mapped);
#endif
    vkUnmapMemory(_ctx->device, stagingMemory);

    _ctx->transitionImageLayout(_noiseImage, VK_FORMAT_R8G8B8A8_UNORM,
                                VK_IMAGE_LAYOUT_UNDEFINED,
                                VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    _ctx->copyBufferToImage(stagingBuffer, _noiseImage, NOISE_DIM, NOISE_DIM);
    _ctx->transitionImageLayout(_noiseImage, VK_FORMAT_R8G8B8A8_UNORM,
                                VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                                VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);

    vkDestroyBuffer(_ctx->device, stagingBuffer, nullptr);
    vkFreeMemory(_ctx->device, stagingMemory, nullptr);
}

// ======================================================================
// Render passes
// ======================================================================

void SSAOSystem::initRenderPasses() {
    // SSAO render pass: single R8_UNORM color attachment
    {
        VkAttachmentDescription att = {};
        att.format = VK_FORMAT_R8_UNORM;
        att.samples = VK_SAMPLE_COUNT_1_BIT;
        att.loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
        att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
        att.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
        att.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
        att.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        att.finalLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

        VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};

        VkSubpassDescription subpass = {};
        subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
        subpass.colorAttachmentCount = 1;
        subpass.pColorAttachments = &colorRef;

        VkSubpassDependency deps[2] = {};
        auto& dep = deps[0];
        dep.srcSubpass = VK_SUBPASS_EXTERNAL;
        dep.dstSubpass = 0;
        dep.srcStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        dep.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
        dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        // Full-image external scope: blur samples neighboring pixels, so this
        // must not be a framebuffer-local BY_REGION dependency.
        deps[1].srcSubpass = 0;
        deps[1].dstSubpass = VK_SUBPASS_EXTERNAL;
        deps[1].srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[1].dstStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        deps[1].srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        deps[1].dstAccessMask = VK_ACCESS_SHADER_READ_BIT;

        VkRenderPassCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
        ci.attachmentCount = 1;
        ci.pAttachments = &att;
        ci.subpassCount = 1;
        ci.pSubpasses = &subpass;
        ci.dependencyCount = 2;
        ci.pDependencies = deps;
        VK_CHECK(vkCreateRenderPass(_ctx->device, &ci, nullptr, &_ssaoRenderPass));
    }

    // Blur render pass: identical layout, separate pass
    {
        VkAttachmentDescription att = {};
        att.format = VK_FORMAT_R8_UNORM;
        att.samples = VK_SAMPLE_COUNT_1_BIT;
        att.loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
        att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
        att.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
        att.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
        att.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        att.finalLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

        VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};

        VkSubpassDescription subpass = {};
        subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
        subpass.colorAttachmentCount = 1;
        subpass.pColorAttachments = &colorRef;

        VkSubpassDependency deps[2] = {};
        auto& dep = deps[0];
        dep.srcSubpass = VK_SUBPASS_EXTERNAL;
        dep.dstSubpass = 0;
        dep.srcStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        dep.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
        dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        // Full-image external scope: blur samples neighboring pixels, so this
        // must not be a framebuffer-local BY_REGION dependency.
        deps[1].srcSubpass = 0;
        deps[1].dstSubpass = VK_SUBPASS_EXTERNAL;
        deps[1].srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[1].dstStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        deps[1].srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        deps[1].dstAccessMask = VK_ACCESS_SHADER_READ_BIT;

        VkRenderPassCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
        ci.attachmentCount = 1;
        ci.pAttachments = &att;
        ci.subpassCount = 1;
        ci.pSubpasses = &subpass;
        ci.dependencyCount = 2;
        ci.pDependencies = deps;
        VK_CHECK(vkCreateRenderPass(_ctx->device, &ci, nullptr, &_blurRenderPass));
    }
}

// ======================================================================
// Framebuffers
// ======================================================================

void SSAOSystem::initFramebuffers() {
    // SSAO framebuffer (writes raw AO)
    {
        VkImageView attachments[] = {_aoView};
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _ssaoRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = attachments;
        ci.width = _aoWidth;
        ci.height = _aoHeight;
        ci.layers = 1;
        VK_CHECK(vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_ssaoFramebuffer));
    }

    // Blur framebuffer (writes blurred AO)
    {
        VkImageView attachments[] = {_aoBlurredView};
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _blurRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = attachments;
        ci.width = _aoWidth;
        ci.height = _aoHeight;
        ci.layers = 1;
        VK_CHECK(vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_blurFramebuffer));
    }
}

// ======================================================================
// Descriptor pool, layouts, and pipeline creation
// ======================================================================

void SSAOSystem::initDescriptorPool() {
    VkDescriptorPoolSize poolSizes[] = {
        {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 5 * kEngineFramesInFlight}  // three SSAO + two blur per slot
    };

    VkDescriptorPoolCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    ci.maxSets = 2 * kEngineFramesInFlight;  // one SSAO/blur pair per engine slot
    ci.poolSizeCount = 1;
    ci.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &ci, nullptr, &_descriptorPool));
}

void SSAOSystem::initSSAOPipeline() {
    // SSAO descriptor set layout:
    //   binding 0: depth texture (combined image sampler)
    //   binding 1: normal texture (combined image sampler)
    //   binding 2: noise texture (combined image sampler)
    {
        VkDescriptorSetLayoutBinding bindings[3] = {};
        for (int i = 0; i < 3; i++) {
            bindings[i].binding = static_cast<uint32_t>(i);
            bindings[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            bindings[i].descriptorCount = 1;
            bindings[i].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        }

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 3;
        ci.pBindings = bindings;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_ssaoDescSetLayout));
    }

    // SSAO pipeline layout: set 0 = scene (for view/proj matrices), set 1 = SSAO inputs
    // Push constants for SSAO parameters
    {
        VkPushConstantRange pushRange = {};
        pushRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        pushRange.offset = 0;
        pushRange.size = sizeof(SSAOPushConstants);

        VkDescriptorSetLayout layouts[] = {_ssaoDescSetLayout};

        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 1;
        ci.pSetLayouts = layouts;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &pushRange;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_ssaoPipelineLayout));
    }

    // SSAO pipeline (fullscreen triangle)
    auto vertCode = _ctx->loadShaderFile("shaders/lighting.vert.spv");  // reuse fullscreen vert
    auto fragCode = _ctx->loadShaderFile("shaders/ssao.frag.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);
    VkShaderModule fragMod = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertMod;
    stages[0].pName = "main";
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragMod;
    stages[1].pName = "main";

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

    VkPipelineInputAssemblyStateCreateInfo ia = {};
    ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    VkPipelineViewportStateCreateInfo vp = {};
    vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    vp.viewportCount = 1;
    vp.scissorCount = 1;

    VkPipelineRasterizationStateCreateInfo rast = {};
    rast.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rast.polygonMode = VK_POLYGON_MODE_FILL;
    rast.lineWidth = 1.0f;
    rast.cullMode = VK_CULL_MODE_NONE;
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_FALSE;
    ds.depthWriteEnable = VK_FALSE;

    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT;

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 1;
    blend.pAttachments = &blendAtt;

    VkDynamicState dynStates[] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
    VkPipelineDynamicStateCreateInfo dyn = {};
    dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dyn.dynamicStateCount = 2;
    dyn.pDynamicStates = dynStates;

    VkGraphicsPipelineCreateInfo pci = {};
    pci.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pci.stageCount = 2;
    pci.pStages = stages;
    pci.pVertexInputState = &vertInput;
    pci.pInputAssemblyState = &ia;
    pci.pViewportState = &vp;
    pci.pRasterizationState = &rast;
    pci.pMultisampleState = &ms;
    pci.pDepthStencilState = &ds;
    pci.pColorBlendState = &blend;
    pci.pDynamicState = &dyn;
    pci.layout = _ssaoPipelineLayout;
    pci.renderPass = _ssaoRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_ssaoPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "SSAO pipeline created.\n");
}

void SSAOSystem::initBlurPipeline() {
    // Blur descriptor set layout:
    //   binding 0: raw AO texture (combined image sampler)
    //   binding 1: depth texture (for bilateral weighting)
    {
        VkDescriptorSetLayoutBinding bindings[2] = {};
        for (int i = 0; i < 2; i++) {
            bindings[i].binding = static_cast<uint32_t>(i);
            bindings[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            bindings[i].descriptorCount = 1;
            bindings[i].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        }

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 2;
        ci.pBindings = bindings;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_blurDescSetLayout));
    }

    // Blur pipeline layout: set 0 = blur inputs, push constants for texel size
    {
        VkPushConstantRange pushRange = {};
        pushRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        pushRange.offset = 0;
        pushRange.size = sizeof(BlurPushConstants);

        VkDescriptorSetLayout layouts[] = {_blurDescSetLayout};

        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 1;
        ci.pSetLayouts = layouts;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &pushRange;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_blurPipelineLayout));
    }

    // Blur pipeline (fullscreen triangle)
    auto vertCode = _ctx->loadShaderFile("shaders/lighting.vert.spv");  // reuse fullscreen vert
    auto fragCode = _ctx->loadShaderFile("shaders/ssao_blur.frag.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);
    VkShaderModule fragMod = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertMod;
    stages[0].pName = "main";
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragMod;
    stages[1].pName = "main";

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

    VkPipelineInputAssemblyStateCreateInfo ia = {};
    ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    VkPipelineViewportStateCreateInfo vp = {};
    vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    vp.viewportCount = 1;
    vp.scissorCount = 1;

    VkPipelineRasterizationStateCreateInfo rast = {};
    rast.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rast.polygonMode = VK_POLYGON_MODE_FILL;
    rast.lineWidth = 1.0f;
    rast.cullMode = VK_CULL_MODE_NONE;
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_FALSE;
    ds.depthWriteEnable = VK_FALSE;

    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT;

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 1;
    blend.pAttachments = &blendAtt;

    VkDynamicState dynStates[] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
    VkPipelineDynamicStateCreateInfo dyn = {};
    dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dyn.dynamicStateCount = 2;
    dyn.pDynamicStates = dynStates;

    VkGraphicsPipelineCreateInfo pci = {};
    pci.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pci.stageCount = 2;
    pci.pStages = stages;
    pci.pVertexInputState = &vertInput;
    pci.pInputAssemblyState = &ia;
    pci.pViewportState = &vp;
    pci.pRasterizationState = &rast;
    pci.pMultisampleState = &ms;
    pci.pDepthStencilState = &ds;
    pci.pColorBlendState = &blend;
    pci.pDynamicState = &dyn;
    pci.layout = _blurPipelineLayout;
    pci.renderPass = _blurRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_blurPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "SSAO blur pipeline created.\n");
}

void SSAOSystem::initDescriptorSets() {
    for (uint32_t frameSlot = 0; frameSlot < kEngineFramesInFlight; ++frameSlot) {
    // Allocate SSAO descriptor set
    {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _descriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_ssaoDescSetLayout;
        VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &ai, &_ssaoDescSets.at(frameSlot)));
    }

    // Allocate blur descriptor set
    {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _descriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_blurDescSetLayout;
        VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &ai, &_blurDescSets.at(frameSlot)));
    }
    }
}

void SSAOSystem::updateDescriptorSets(uint32_t frameSlot, VkImageView depthView, VkImageView normalView) {
    const VkDescriptorSet ssaoSet = _ssaoDescSets.at(frameSlot);
    const VkDescriptorSet blurSet = _blurDescSets.at(frameSlot);
    // SSAO descriptor set: depth (0), normal (1), noise (2)
    VkDescriptorImageInfo imageInfos[3] = {};
    imageInfos[0].imageLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL;
    imageInfos[0].imageView = depthView;
    imageInfos[0].sampler = _aoSampler;

    imageInfos[1].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[1].imageView = normalView;
    imageInfos[1].sampler = _aoSampler;

    imageInfos[2].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[2].imageView = _noiseView;
    imageInfos[2].sampler = _aoSampler;

    VkWriteDescriptorSet writes[3] = {};
    for (int i = 0; i < 3; i++) {
        writes[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[i].dstSet = ssaoSet;
        writes[i].dstBinding = static_cast<uint32_t>(i);
        writes[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[i].descriptorCount = 1;
        writes[i].pImageInfo = &imageInfos[i];
    }
    vkUpdateDescriptorSets(_ctx->device, 3, writes, 0, nullptr);

    // Blur descriptor set: raw AO (0), depth (1)
    VkDescriptorImageInfo blurInfos[2] = {};
    blurInfos[0].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    blurInfos[0].imageView = _aoView;
    blurInfos[0].sampler = _aoSampler;

    blurInfos[1].imageLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL;
    blurInfos[1].imageView = depthView;
    blurInfos[1].sampler = _aoSampler;

    VkWriteDescriptorSet blurWrites[2] = {};
    for (int i = 0; i < 2; i++) {
        blurWrites[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        blurWrites[i].dstSet = blurSet;
        blurWrites[i].dstBinding = static_cast<uint32_t>(i);
        blurWrites[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        blurWrites[i].descriptorCount = 1;
        blurWrites[i].pImageInfo = &blurInfos[i];
    }
    vkUpdateDescriptorSets(_ctx->device, 2, blurWrites, 0, nullptr);
}

// ======================================================================
// Recording
// ======================================================================

void SSAOSystem::recordSSAOPass(VkCommandBuffer cmd, uint32_t frameSlot, VkDescriptorSet sceneDescSet,
                                 VkImageView depthView, VkImageView normalView,
                                 uint32_t fullWidth, uint32_t fullHeight) {
    if (!_enabled) return;

    // Update descriptor sets with current G-buffer views
    updateDescriptorSets(frameSlot, depthView, normalView);

    // Begin SSAO render pass
    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _ssaoRenderPass;
    rpInfo.framebuffer = _ssaoFramebuffer;
    rpInfo.renderArea.extent = {_aoWidth, _aoHeight};
    VkClearValue clearVal = {};
    clearVal.color = {{1.0f, 1.0f, 1.0f, 1.0f}};  // default = no occlusion
    rpInfo.clearValueCount = 1;
    rpInfo.pClearValues = &clearVal;

    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _ssaoPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_aoWidth);
    viewport.height = static_cast<float>(_aoHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);

    VkRect2D scissor = {};
    scissor.extent = {_aoWidth, _aoHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    // Bind SSAO descriptor set
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _ssaoPipelineLayout, 0, 1, &_ssaoDescSets.at(frameSlot), 0, nullptr);

    // Push constants
    uint32_t sampleCounts[] = {4, 8, 16};
    SSAOPushConstants pc = {};
    pc.radius = _radius;
    pc.intensity = _intensity;
    pc.bias = _bias;
    pc.sampleCount = sampleCounts[_quality];
    pc.invWidth = 1.0f / static_cast<float>(_aoWidth);
    pc.invHeight = 1.0f / static_cast<float>(_aoHeight);
    pc.nearPlane = 0.1f;
    pc.farPlane = 1000.0f;
    vkCmdPushConstants(cmd, _ssaoPipelineLayout, VK_SHADER_STAGE_FRAGMENT_BIT,
                       0, sizeof(SSAOPushConstants), &pc);

    vkCmdDraw(cmd, 3, 1, 0, 0);

    vkCmdEndRenderPass(cmd);
}

void SSAOSystem::recordBlurPass(VkCommandBuffer cmd, uint32_t frameSlot, uint32_t fullWidth, uint32_t fullHeight) {
    if (!_enabled) return;
    const VkDescriptorSet blurSet = _blurDescSets.at(frameSlot);

    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _blurRenderPass;
    rpInfo.framebuffer = _blurFramebuffer;
    rpInfo.renderArea.extent = {_aoWidth, _aoHeight};
    VkClearValue clearVal = {};
    clearVal.color = {{1.0f, 1.0f, 1.0f, 1.0f}};
    rpInfo.clearValueCount = 1;
    rpInfo.pClearValues = &clearVal;

    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _blurPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_aoWidth);
    viewport.height = static_cast<float>(_aoHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);

    VkRect2D scissor = {};
    scissor.extent = {_aoWidth, _aoHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    // Bind blur descriptor set
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _blurPipelineLayout, 0, 1, &blurSet, 0, nullptr);

    // Push constants
    BlurPushConstants pc = {};
    pc.invWidth = 1.0f / static_cast<float>(_aoWidth);
    pc.invHeight = 1.0f / static_cast<float>(_aoHeight);
    pc.depthThreshold = 0.05f;  // bilateral depth sensitivity
    pc.pad = 0.0f;
    vkCmdPushConstants(cmd, _blurPipelineLayout, VK_SHADER_STAGE_FRAGMENT_BIT,
                       0, sizeof(BlurPushConstants), &pc);

    vkCmdDraw(cmd, 3, 1, 0, 0);

    vkCmdEndRenderPass(cmd);
}
