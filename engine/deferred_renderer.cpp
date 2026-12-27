#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "gbuffer_capture_contract.h"
#include "position_format_policy.h"
#include "skin_combined.h"
#include "reflection_selector_specialization.h"
#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/j7_surface.h"
#endif
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkAllocateDescriptorSets jr::objectAllocateSets
#else
#define JR_vkAllocateDescriptorSets vkAllocateDescriptorSets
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
#define JR_vkCreateFramebuffer jr::objectCreateFramebuffer
#define JR_vkDestroyFramebuffer jr::objectDestroyFramebuffer
#define JR_vkCreateRenderPass jr::objectCreateRenderPass
#define JR_vkDestroyRenderPass jr::objectDestroyRenderPass
#define JR_vkDestroyImage jr::objectDestroyImage
#define JR_vkDestroyImageView jr::objectDestroyView
#else
#define JR_vkCreateFramebuffer vkCreateFramebuffer
#define JR_vkDestroyFramebuffer vkDestroyFramebuffer
#define JR_vkCreateRenderPass vkCreateRenderPass
#define JR_vkDestroyRenderPass vkDestroyRenderPass
#define JR_vkDestroyImage vkDestroyImage
#define JR_vkDestroyImageView vkDestroyImageView
#endif
#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/joint_inputs.h"
#define vkCreateGraphicsPipelines jr::inputCreatePipelines
#define vkDestroyPipeline jr::inputDestroyPipeline
#endif
#include "skin_pos16_pipeline.h"
#include "skin_vertex_gpu_input.h"
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "deferred_renderer.h"

#include <cstdio>
#include <cstring>
#include <cstdlib>   // OPENGIRL_GPU_SKIN_SPLIT: std::getenv for the spec-constant value

// OPENGIRL_GPU_SKIN_SPLIT: spec-constant value for the skinned vertex pipelines,
// read ONCE from env (file-static so VkSpecializationInfo.pData stays valid through
// vkCreateGraphicsPipelines). Must match vk_engine.cpp's _gpuSkinSplit env read and
// shadow_system.cpp so all three skinned pipelines + the fill agree.
static const uint32_t kGpuSkinSplitSpec = []{
    const char* e = og_getenv("OPENGIRL_GPU_SKIN_SPLIT");
    return (e && e[0] == '0') ? 0u : 1u;   /* DEFAULT ON (2026-06-20 yeuph flip: +23%); opt-out =0. #18 TP-mutation engine-side clean (invBind mirror), live-verified spaceship+FSI TP. */
}();

void DeferredRenderer::init(VulkanContext* ctx, ResourceManager* resources,
                             VkExtent2D extent, VkImageView depthView) {
    _ctx = ctx;
    _resources = resources;
    // Owner-verified self-shadow precision: RGBA32F is the default. Keep an exact
    // diagnostic opt-out for matched RGBA16F cost comparisons on the same DLL.
    // Choose once so resize cannot silently change the render-pass ABI.
    const char* position32 = og_getenv("OPENGIRL_DIAG_GBUF_POSITION32");
    _gbufPositionFormat = position_format::select(position32);
    if (_gbufPositionFormat == VK_FORMAT_R32G32B32A32_SFLOAT) {
        VkFormatProperties props{};
        vkGetPhysicalDeviceFormatProperties(_ctx->physicalDevice, _gbufPositionFormat, &props);
        constexpr VkFormatFeatureFlags needed = VK_FORMAT_FEATURE_COLOR_ATTACHMENT_BIT |
            VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT | VK_FORMAT_FEATURE_TRANSFER_SRC_BIT;
        if ((props.optimalTilingFeatures & needed) != needed) {
            fprintf(stderr, "[POSFMT] REFUSE unsupported RGBA32F features=%u needed=%u\n",
                    unsigned(props.optimalTilingFeatures), unsigned(needed));
            startfail::beforeAbort(VK_ERROR_FORMAT_NOT_SUPPORTED);
            throw std::runtime_error("RGBA32F position format unsupported");
        }
    }

    initGBufferResources(extent);
    initGBufferRenderPass();
    initGBufferFramebuffer(depthView, extent);
    initLightingRenderPass();
    initForwardRenderPass();
    transitionMeshHashPrevForFirstUse();
}

void DeferredRenderer::cleanup() {
    VkDevice device = _ctx->device;

    // G-buffer sampler
    if (_gbufSampler != VK_NULL_HANDLE)
        vkDestroySampler(device, _gbufSampler, nullptr);
    if (_gbufRenderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(device, _gbufRenderPass, nullptr);
    if (_gbufPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _gbufPipeline, nullptr);
    if (_gbufCullPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _gbufCullPipeline, nullptr);

    // Lighting
    if (_lightingRenderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(device, _lightingRenderPass, nullptr);
    if (_lightingPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _lightingPipeline, nullptr);
    if (_lightingPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _lightingPipelineLayout, nullptr);
    if (_lightingDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _lightingDescSetLayout, nullptr);

    // Forward transparent pass
    if (_forwardRenderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(device, _forwardRenderPass, nullptr);
    for (auto& pipeline : _reflectionPipelines) {
        if (pipeline) vkDestroyPipeline(device, pipeline, nullptr);
        pipeline = VK_NULL_HANDLE;
    }
    if (_forwardPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _forwardPipeline, nullptr);
    if (_forwardCullPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _forwardCullPipeline, nullptr);

    // P5b: Skinned pipelines
    if (_skinnedGbufPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _skinnedGbufPipeline, nullptr);
    if(_skinnedGbufPipeline16) vkDestroyPipeline(device,_skinnedGbufPipeline16,nullptr);
    if(_skinnedGbufPipelineRef) vkDestroyPipeline(device,_skinnedGbufPipelineRef,nullptr);
    if(_skinnedGbufPipelineXmatRef) vkDestroyPipeline(device,_skinnedGbufPipelineXmatRef,nullptr);
    if(_skinnedForwardPipelineRef) vkDestroyPipeline(device,_skinnedForwardPipelineRef,nullptr);
    if (_skinnedGbufPipelineXmat != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _skinnedGbufPipelineXmat, nullptr);
    if(_skinnedGbufPipelineXmat16) vkDestroyPipeline(device,_skinnedGbufPipelineXmat16,nullptr);
    if (_skinnedForwardPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _skinnedForwardPipeline, nullptr);
    if(_skinnedForwardPipeline16) vkDestroyPipeline(device,_skinnedForwardPipeline16,nullptr);
    if (_skinnedPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _skinnedPipelineLayout, nullptr);

    // P5c: Terrain pipeline
    if (_terrainGbufPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _terrainGbufPipeline, nullptr);

    // P7d: Water pipeline
    if (_waterPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _waterPipeline, nullptr);

    // P-HUD: Simple HUD pipeline
    if (_hudPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _hudPipeline, nullptr);

    // Pipeline layouts (shared by gbuffer/forward/skinned)
    if (_pipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _pipelineLayout, nullptr);
    if (_renderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(device, _renderPass, nullptr);

    // Legacy framebuffers
    releaseLegacyFramebuffers();

    // G-buffer images
    cleanupGBuffer();
}

void DeferredRenderer::recreateOnResize(VkExtent2D extent, VkImageView depthView) {
    cleanupGBuffer();
    initGBufferResources(extent);
    initGBufferFramebuffer(depthView, extent);
    updateLightingDescriptorSet();
    transitionMeshHashPrevForFirstUse();
}

void DeferredRenderer::releaseLegacyFramebuffers() {
    if (!_ctx) return;
    for (auto fb : _framebuffers) {
        if (fb != VK_NULL_HANDLE) JR_vkDestroyFramebuffer(_ctx->device, fb, nullptr);
    }
    _framebuffers.clear();
}

void DeferredRenderer::transitionMeshHashPrevForFirstUse() {
    // F5 prev-mirror is allocated UNDEFINED. The per-frame blit pass takes
    // it UNDEFINED→TRANSFER_DST→SHADER_READ_ONLY so the *next* frame's
    // composite can sample it. The very first composite after init/resize
    // would otherwise read UNDEFINED — this one-shot transition closes that
    // gap. Symmetric for init() and recreateOnResize() per BUG-A2-003.
    if (_gbufMeshHashImagePrev == VK_NULL_HANDLE) return;
    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
    VkImageMemoryBarrier bar = {};
    bar.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    bar.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    bar.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    bar.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    bar.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    bar.image = _gbufMeshHashImagePrev;
    bar.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
    bar.srcAccessMask = 0;
    bar.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd,
                         VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
                         VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                         0, 0, nullptr, 0, nullptr, 1, &bar);
    _ctx->endSingleTimeCommands(cmd);
}

// ======================================================================
// G-buffer
// ======================================================================

void DeferredRenderer::initGBufferResources(VkExtent2D extent) {
    // RT0: albedo (RGB) + metallic (A) -- 8-bit SRGB for mid-tone precision
    _ctx->createImage(extent.width, extent.height,
                gbuffer_capture::albedoFormat, VK_IMAGE_TILING_OPTIMAL,
                gbuffer_capture::colorUsage,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufAlbedoImage, _gbufAlbedoMemory);
    _gbufAlbedoView = _ctx->createImageView(_gbufAlbedoImage, gbuffer_capture::albedoFormat,
                                       VK_IMAGE_ASPECT_COLOR_BIT);

    // RT1: normal (RGB) + roughness (A) -- 16-bit float
    _ctx->createImage(extent.width, extent.height,
                gbuffer_capture::vectorFormat, VK_IMAGE_TILING_OPTIMAL,
                gbuffer_capture::colorUsage,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufNormalImage, _gbufNormalMemory);
    _gbufNormalView = _ctx->createImageView(_gbufNormalImage, gbuffer_capture::vectorFormat,
                                       VK_IMAGE_ASPECT_COLOR_BIT);

    // RT2: position only; all other G-buffer formats stay fixed.
    _ctx->createImage(extent.width, extent.height,
                _gbufPositionFormat, VK_IMAGE_TILING_OPTIMAL,
                gbuffer_capture::colorUsage,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufPositionImage, _gbufPositionMemory);
    _gbufPositionView = _ctx->createImageView(_gbufPositionImage, _gbufPositionFormat,
                                         VK_IMAGE_ASPECT_COLOR_BIT);
    VkMemoryRequirements posReq{};
    vkGetImageMemoryRequirements(_ctx->device, _gbufPositionImage, &posReq);
    const uint64_t nominal = uint64_t(extent.width) * extent.height *
        (_gbufPositionFormat == VK_FORMAT_R32G32B32A32_SFLOAT ? 16u : 8u);
    fprintf(stdout, "[POSFMT] format=%u width=%u height=%u images=1 nominalBytes=%llu allocatedBytes=%llu\n",
            unsigned(_gbufPositionFormat), extent.width, extent.height,
            (unsigned long long)nominal, (unsigned long long)posReq.size);

    // RT3: emissive (RGB) -- 16-bit float for HDR glow values (S48: was R8G8B8A8_UNORM)
    _ctx->createImage(extent.width, extent.height,
                gbuffer_capture::vectorFormat, VK_IMAGE_TILING_OPTIMAL,
                gbuffer_capture::colorUsage,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufEmissiveImage, _gbufEmissiveMemory);
    _gbufEmissiveView = _ctx->createImageView(_gbufEmissiveImage, gbuffer_capture::vectorFormat,
                                         VK_IMAGE_ASPECT_COLOR_BIT);

    // RT4: KHR_materials_clearcoat oct-normal.xy, factor, roughness.
    _ctx->createImage(extent.width, extent.height,
                VK_FORMAT_R16G16B16A16_SFLOAT, VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufClearcoatImage, _gbufClearcoatMemory);
    _gbufClearcoatView = _ctx->createImageView(_gbufClearcoatImage,
                VK_FORMAT_R16G16B16A16_SFLOAT, VK_IMAGE_ASPECT_COLOR_BIT);

    // RT5: mesh UUID-hash (R32_UINT). v2 Phase 2A: per-pixel hover-pick + outline source.
    // TRANSFER_SRC enables Phase 2A.2 Renderer_ReadUuidAt readback path.
    _ctx->createImage(extent.width, extent.height,
                VK_FORMAT_R32_UINT, VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufMeshHashImage, _gbufMeshHashMemory);
    _gbufMeshHashView = _ctx->createImageView(_gbufMeshHashImage, VK_FORMAT_R32_UINT,
                                         VK_IMAGE_ASPECT_COLOR_BIT);

    // F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): previous-frame
    // mirror. Same format + dimensions, but TRANSFER_DST instead of
    // COLOR_ATTACHMENT — we only blit into it after the gbuffer pass + sample
    // from it in composite + sampleMeshHashAt. Lives alongside the primary
    // mesh-hash image so resize/recreate paths handle both atomically.
    _ctx->createImage(extent.width, extent.height,
                VK_FORMAT_R32_UINT, VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _gbufMeshHashImagePrev, _gbufMeshHashMemoryPrev);
    _gbufMeshHashViewPrev = _ctx->createImageView(_gbufMeshHashImagePrev, VK_FORMAT_R32_UINT,
                                         VK_IMAGE_ASPECT_COLOR_BIT);

    // Nearest-filter sampler for reading G-buffer in lighting pass
    if (_gbufSampler == VK_NULL_HANDLE) {
        VkSamplerCreateInfo sampCI = {};
        sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        sampCI.magFilter = VK_FILTER_NEAREST;
        sampCI.minFilter = VK_FILTER_NEAREST;
        sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
        VK_CHECK(vkCreateSampler(_ctx->device, &sampCI, nullptr, &_gbufSampler));
    }

    fprintf(stdout, "G-buffer created: %ux%u (6 RTs + depth)\n", extent.width, extent.height);
}

void DeferredRenderer::initGBufferRenderPass() {
    // Six color attachments plus depth.
    VkAttachmentDescription attachments[7] = {};

    // RT0: albedo+metallic (SRGB for mid-tone precision)
    attachments[0].format = VK_FORMAT_R8G8B8A8_SRGB;
    attachments[0].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[0].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[0].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[0].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[0].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[0].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[0].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // RT1: normal+roughness
    attachments[1].format = VK_FORMAT_R16G16B16A16_SFLOAT;
    attachments[1].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[1].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[1].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[1].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[1].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[1].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[1].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // RT2: position
    attachments[2].format = _gbufPositionFormat;
    attachments[2].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[2].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[2].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[2].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[2].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[2].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[2].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // RT3: emissive (M7f, S48: upgraded to float16 for HDR glow)
    attachments[3].format = VK_FORMAT_R16G16B16A16_SFLOAT;
    attachments[3].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[3].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[3].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[3].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[3].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[3].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[3].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // RT4: clearcoat data.
    attachments[4].format = VK_FORMAT_R16G16B16A16_SFLOAT;
    attachments[4].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[4].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[4].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[4].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[4].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[4].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[4].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // RT5: mesh UUID-hash (R32_UINT). v2 Phase 2A.1 = attachment infra only; pipeline
    // colorWriteMask=0 so fragment shader does not write yet. Phase 2A.2 wires gbuffer.frag.
    attachments[5].format = VK_FORMAT_R32_UINT;
    attachments[5].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[5].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[5].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[5].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[5].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[5].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[5].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // Depth (slot 6; clearcoat and mesh-hash occupy slots 4 and 5).
    attachments[6].format = _ctx->depthFormat;
    attachments[6].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[6].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[6].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[6].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[6].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[6].initialLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
    attachments[6].finalLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;

    VkAttachmentReference colorRefs[6] = {
        {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL},
        {1, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL},
        {2, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL},
        {3, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL},
        {4, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL},
        {5, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL}
    };
    VkAttachmentReference depthRef = {6, VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL};

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 6;
    subpass.pColorAttachments = colorRefs;
    subpass.pDepthStencilAttachment = &depthRef;

    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT |
                       VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
    dep.srcAccessMask = 0;
    dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT |
                       VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
    dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT |
                        VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;

    VkRenderPassCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    ci.attachmentCount = 7;
    ci.pAttachments = attachments;
    ci.subpassCount = 1;
    ci.pSubpasses = &subpass;
    ci.dependencyCount = 1;
    ci.pDependencies = &dep;

    VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_gbufRenderPass));
    fprintf(stdout, "G-buffer render pass created (6 color + depth).\n");
}

void DeferredRenderer::initGBufferFramebuffer(VkImageView depthView, VkExtent2D extent) {
    // Six color attachments plus depth; clearcoat precedes mesh-hash.
    VkImageView attachments[] = {
        _gbufAlbedoView, _gbufNormalView, _gbufPositionView, _gbufEmissiveView,
        _gbufClearcoatView, _gbufMeshHashView, depthView
    };

    VkFramebufferCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
    ci.renderPass = _gbufRenderPass;
    ci.attachmentCount = 7;
    ci.pAttachments = attachments;
    ci.width = extent.width;
    ci.height = extent.height;
    ci.layers = 1;
    VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_gbufFramebuffer));
}

void DeferredRenderer::initGBufferPipeline() {
    auto vertCode = _ctx->loadShaderFile("shaders/gbuffer.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/gbuffer.frag.spv");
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

    VkVertexInputBindingDescription binding = {};
    binding.stride = sizeof(PBRVertex);
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

    VkVertexInputAttributeDescription attrs[5] = {};
    attrs[0].location = 0;
    attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[0].offset = offsetof(PBRVertex, pos);
    attrs[1].location = 1;
    attrs[1].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[1].offset = offsetof(PBRVertex, normal);
    attrs[2].location = 2;
    attrs[2].format = VK_FORMAT_R32G32_SFLOAT;
    attrs[2].offset = offsetof(PBRVertex, texCoord);
    attrs[3].location = 3;
    attrs[3].format = VK_FORMAT_R32G32B32A32_SFLOAT;
    attrs[3].offset = offsetof(PBRVertex, tangent);
    attrs[4].location = 4;                              // S28: vertex color
    attrs[4].format = VK_FORMAT_R8G8B8A8_UNORM;
    attrs[4].offset = offsetof(PBRVertex, color);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 5;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    rast.cullMode = VK_CULL_MODE_NONE;  // S59: SL content has inconsistent winding — backface culling kills floors/walls. Must stay NONE.
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;
    rast.depthBiasEnable = VK_TRUE;           // Fix Z-fighting on coplanar surfaces (flags, decals, overlapping faces)
    rast.depthBiasConstantFactor = -0.5f;     // Small constant offset — won't affect non-coplanar geometry
    rast.depthBiasSlopeFactor = -1.0f;        // Slope-scaled for angled surfaces

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;
    ds.depthWriteEnable = VK_TRUE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER;

    // Six color blend attachments (no blending, just write mask) -- must match subpass.
    // v2 Phase 2A.2: slot 5 (mesh-hash, R32_UINT) is unmasked with R-bit only.
    VkPipelineColorBlendAttachmentState blendAtts[6] = {};
    for (int i = 0; i < 5; i++) {
        blendAtts[i].colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                                      VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    }
    blendAtts[5].colorWriteMask = VK_COLOR_COMPONENT_R_BIT;  // R32_UINT — only R channel exists

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 6;
    blend.pAttachments = blendAtts;

    VkDynamicState dynStates[] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
    VkPipelineDynamicStateCreateInfo dyn = {};
    dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dyn.dynamicStateCount = 2;
    dyn.pDynamicStates = dynStates;

    // Reuse _pipelineLayout (set 0 scene + set 1 material + push constants)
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
    pci.layout = _pipelineLayout;
    pci.renderPass = _gbufRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_gbufPipeline));
#ifdef JOINT_NATIVE_RECORDER
    jr::j7SurfaceCreated(1,_gbufPipeline,pci,vertMod,vertCode.data(),vertCode.size()*sizeof(uint32_t),fragMod,fragCode.data(),fragCode.size()*sizeof(uint32_t));
#endif
    rast.cullMode = VK_CULL_MODE_BACK_BIT;
    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_gbufCullPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "G-buffer pipelines created (no-cull + PBR back-cull).\n");
}

void DeferredRenderer::cleanupGBuffer() {
    if (_gbufFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _gbufFramebuffer, nullptr);
    _gbufFramebuffer = VK_NULL_HANDLE;

    auto destroyRT = [&](VkImageView& view, VkImage& img, VkDeviceMemory& mem) {
        if (view != VK_NULL_HANDLE) JR_vkDestroyImageView(_ctx->device, view, nullptr);
        if (img != VK_NULL_HANDLE) {
            JR_vkDestroyImage(_ctx->device, img, nullptr);
            vkFreeMemory(_ctx->device, mem, nullptr);
        }
        view = VK_NULL_HANDLE; img = VK_NULL_HANDLE; mem = VK_NULL_HANDLE;
    };
    destroyRT(_gbufAlbedoView, _gbufAlbedoImage, _gbufAlbedoMemory);
    destroyRT(_gbufNormalView, _gbufNormalImage, _gbufNormalMemory);
    destroyRT(_gbufPositionView, _gbufPositionImage, _gbufPositionMemory);
    destroyRT(_gbufEmissiveView, _gbufEmissiveImage, _gbufEmissiveMemory);
    destroyRT(_gbufClearcoatView, _gbufClearcoatImage, _gbufClearcoatMemory);
    destroyRT(_gbufMeshHashView, _gbufMeshHashImage, _gbufMeshHashMemory);
    destroyRT(_gbufMeshHashViewPrev, _gbufMeshHashImagePrev, _gbufMeshHashMemoryPrev);
}

// ======================================================================
// Lighting pass
// ======================================================================

void DeferredRenderer::initLightingRenderPass() {
    // Single color attachment (M9: HDR format instead of swapchain)
    VkAttachmentDescription att = {};
    att.format = VK_FORMAT_R16G16B16A16_SFLOAT;
    att.samples = VK_SAMPLE_COUNT_1_BIT;
    att.loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    att.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    att.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    att.initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    att.finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 1;
    subpass.pColorAttachments = &colorRef;

    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    dep.srcAccessMask = 0;
    dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;

    VkRenderPassCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    ci.attachmentCount = 1;
    ci.pAttachments = &att;
    ci.subpassCount = 1;
    ci.pSubpasses = &subpass;
    ci.dependencyCount = 1;
    ci.pDependencies = &dep;

    VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_lightingRenderPass));
    fprintf(stdout, "Lighting render pass created.\n");
}

// [LLAW 2026-10-01] Fragment specialization shared by the lighting and forward
// pipelines: the RP977 probe-selector constants (31, 32) plus constant 33 =
// LLAW_DIAG (local_light.glsl). OPENGIRL_LIGHT_DIAG=incident sets it for a
// diagnostic readback; production pipelines get 0, so the driver compiles the
// diagnostic out entirely. Constant 34 = ATM_HOISTED ([ATM-HOIST], default ON):
// the frame-uniform atmosphere terms come from SceneUBO.frameAtm instead of three
// per-fragment atmSunTau calls; opt-out OPENGIRL_ATM_HOIST=0 restores them. Constant
// 35 = RIGGED ([PBR-FACE-SIDE], forward.frag + gbuffer.frag): true in the rigged pipelines,
// whose front face is counter-clockwise as in Second Life, so gl_FrontFacing tells the back of
// a PBR face there. The reflection pipelines are counter-clockwise, too, and leave it false.
namespace {
struct LitFragSpecialization {
    rp977::SelectorSpecialization probe;
    uint32_t data[5];
    VkSpecializationMapEntry entries[5];
    VkSpecializationInfo info;
    explicit LitFragSpecialization(bool rigged = false) {
        const char* d = og_getenv("OPENGIRL_LIGHT_DIAG");
        const char* atm = og_getenv("OPENGIRL_ATM_HOIST");
        data[0] = probe.data[0];
        data[1] = probe.data[1];
        data[2] = (d && std::strcmp(d, "incident") == 0) ? 1u : 0u;
        data[3] = (atm && std::strcmp(atm, "0") == 0) ? 0u : 1u;
        data[4] = rigged ? 1u : 0u;
        entries[0] = {31, 0, sizeof(uint32_t)};
        entries[1] = {32, sizeof(uint32_t), sizeof(uint32_t)};
        entries[2] = {33, 2 * sizeof(uint32_t), sizeof(uint32_t)};
        entries[3] = {34, 3 * sizeof(uint32_t), sizeof(uint32_t)};
        entries[4] = {35, 4 * sizeof(uint32_t), sizeof(uint32_t)};
        info = {5, entries, sizeof(data), data};
    }
    LitFragSpecialization(const LitFragSpecialization&) = delete;
    LitFragSpecialization& operator=(const LitFragSpecialization&) = delete;
};
}

void DeferredRenderer::initLightingPipeline() {
    LitFragSpecialization litSpec;
    rp977::SelectorSpecialization& probeSpec = litSpec.probe;
    if (litSpec.data[2]) std::fprintf(stdout, "[LLAW-DIAG] lighting pass outputs local incident (diagnostic)\n");
    std::fprintf(stdout, "[ATM-HOIST] hoisted=%u optOut=OPENGIRL_ATM_HOIST=0\n", litSpec.data[3]);
    std::fprintf(stdout,"[PBR-PROBE-SELECTOR] fullScan=%u skipZeroClearcoat=%u optOut=OPENGIRL_PBR_PROBE_FASTPATH=0 localOptIn=OPENGIRL_LOCAL_PROBES=1\n",probeSpec.enabled,probeSpec.data[1]);
    // Lighting descriptor set layout: 4 base G-buffer samplers, SSAO, clearcoat.
    {
        VkDescriptorSetLayoutBinding bindings[6] = {};
        for (int i = 0; i < 6; i++) {
            bindings[i].binding = static_cast<uint32_t>(i);
            bindings[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            bindings[i].descriptorCount = 1;
            bindings[i].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        }

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 6;
        ci.pBindings = bindings;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_lightingDescSetLayout));
    }

    // Lighting pipeline layout: set 0 = scene, set 1 = G-buffer, no push constants
    {
        VkDescriptorSetLayout setLayouts[] = {_resources->sceneDescSetLayout(), _lightingDescSetLayout};

        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 2;
        ci.pSetLayouts = setLayouts;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_lightingPipelineLayout));
    }

    // Pipeline
    auto vertCode = _ctx->loadShaderFile("shaders/lighting.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/lighting.frag.spv");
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

    stages[1].pSpecializationInfo = &litSpec.info;
    // No vertex input (fullscreen triangle from gl_VertexIndex)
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
    // No depth bias — lighting pass is a fullscreen quad

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    // No depth test for fullscreen lighting pass
    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_FALSE;
    ds.depthWriteEnable = VK_FALSE;

    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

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
    pci.layout = _lightingPipelineLayout;
    pci.renderPass = _lightingRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_lightingPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "Lighting pipeline created.\n");
}

void DeferredRenderer::initLightingDescriptorSet() {
    VkDescriptorSetAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    ai.descriptorPool = _resources->descriptorPool();
    ai.descriptorSetCount = 1;
    ai.pSetLayouts = &_lightingDescSetLayout;
    VK_CHECK(JR_vkAllocateDescriptorSets(_ctx->device, &ai, &_lightingDescSet));

    updateLightingDescriptorSet();
}

void DeferredRenderer::updateLightingDescriptorSet() {
    VkDescriptorImageInfo imageInfos[6] = {};

    imageInfos[0].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[0].imageView = _gbufAlbedoView;
    imageInfos[0].sampler = _gbufSampler;

    imageInfos[1].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[1].imageView = _gbufNormalView;
    imageInfos[1].sampler = _gbufSampler;

    imageInfos[2].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[2].imageView = _gbufPositionView;
    imageInfos[2].sampler = _gbufSampler;

    imageInfos[3].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[3].imageView = _gbufEmissiveView;
    imageInfos[3].sampler = _gbufSampler;

    // Binding 4: SSAO AO texture (defaults to white = no occlusion)
    imageInfos[4].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[4].imageView = _ssaoView ? _ssaoView : _resources->defaultWhiteView();
    imageInfos[4].sampler = _gbufSampler;

    imageInfos[5].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[5].imageView = _gbufClearcoatView;
    imageInfos[5].sampler = _gbufSampler;

    VkWriteDescriptorSet writes[6] = {};
    for (int i = 0; i < 6; i++) {
        writes[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[i].dstSet = _lightingDescSet;
        writes[i].dstBinding = static_cast<uint32_t>(i);
        writes[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[i].descriptorCount = 1;
        writes[i].pImageInfo = &imageInfos[i];
    }
    #ifdef JOINT_NATIVE_RECORDER
    jr::objectDescriptors(_ctx->device, 6, writes, 0, nullptr);
#else
    vkUpdateDescriptorSets(_ctx->device, 6, writes, 0, nullptr);
#endif
}

void DeferredRenderer::setSSAOView(VkImageView view) {
    _ssaoView = view;
    if (_lightingDescSet != VK_NULL_HANDLE) {
        updateLightingDescriptorSet();
    }
}

// ======================================================================
// Forward transparent pass
// ======================================================================

void DeferredRenderer::initForwardRenderPass() {
    VkAttachmentDescription attachments[2] = {};

    // Color: M9 -- HDR format, LOAD from lighting pass, STORE result
    attachments[0].format = VK_FORMAT_R16G16B16A16_SFLOAT;
    attachments[0].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[0].loadOp = VK_ATTACHMENT_LOAD_OP_LOAD;
    attachments[0].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[0].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[0].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[0].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[0].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    // Depth: LOAD from G-buffer pass (read-only depth test)
    attachments[1].format = _ctx->depthFormat;
    attachments[1].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[1].loadOp = VK_ATTACHMENT_LOAD_OP_LOAD;
    attachments[1].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[1].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[1].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[1].initialLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
    attachments[1].finalLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;

    VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};
    VkAttachmentReference depthRef = {1, VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL};

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 1;
    subpass.pColorAttachments = &colorRef;
    subpass.pDepthStencilAttachment = &depthRef;

    // Wait for lighting pass color writes and gbuffer depth writes
    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT |
                       VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
    dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT |
                       VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
    dep.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT |
                        VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
    dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT |
                        VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT |
                        VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT;

    VkRenderPassCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    ci.attachmentCount = 2;
    ci.pAttachments = attachments;
    ci.subpassCount = 1;
    ci.pSubpasses = &subpass;
    ci.dependencyCount = 1;
    ci.pDependencies = &dep;
    VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_forwardRenderPass));
    fprintf(stdout, "Forward transparent render pass created.\n");
}

void DeferredRenderer::initForwardPipeline() {
    LitFragSpecialization litSpec;
    auto vertCode = _ctx->loadShaderFile("shaders/pbr.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/forward.frag.spv");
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

    stages[1].pSpecializationInfo = &litSpec.info;
    VkVertexInputBindingDescription binding = {};
    binding.stride = sizeof(PBRVertex);
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

    VkVertexInputAttributeDescription attrs[5] = {};
    attrs[0].location = 0;
    attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[0].offset = offsetof(PBRVertex, pos);
    attrs[1].location = 1;
    attrs[1].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[1].offset = offsetof(PBRVertex, normal);
    attrs[2].location = 2;
    attrs[2].format = VK_FORMAT_R32G32_SFLOAT;
    attrs[2].offset = offsetof(PBRVertex, texCoord);
    attrs[3].location = 3;
    attrs[3].format = VK_FORMAT_R32G32B32A32_SFLOAT;
    attrs[3].offset = offsetof(PBRVertex, tangent);
    attrs[4].location = 4;                              // S28: vertex color
    attrs[4].format = VK_FORMAT_R8G8B8A8_UNORM;
    attrs[4].offset = offsetof(PBRVertex, color);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 5;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    rast.depthBiasEnable = VK_FALSE;  // No bias on forward pass — G-buffer's -0.5 bias makes forward fragments closer

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;    // S47: Enable depth test — transparent geometry must be occluded by opaque
    ds.depthWriteEnable = VK_FALSE;  // No depth write — standard for alpha-blended geometry
    ds.depthCompareOp = VK_COMPARE_OP_GREATER_OR_EQUAL;  // Reversed-Z LEQUAL: coplanar overlays pass

    // Alpha blending: src_alpha / one_minus_src_alpha
    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.blendEnable = VK_TRUE;
    blendAtt.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
    blendAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    blendAtt.colorBlendOp = VK_BLEND_OP_ADD;
    blendAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
    blendAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
    blendAtt.alphaBlendOp = VK_BLEND_OP_ADD;
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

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
    pci.layout = _pipelineLayout;
    pci.renderPass = _forwardRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_forwardPipeline));
#ifdef JOINT_NATIVE_RECORDER
    jr::j7SurfaceCreated(2,_forwardPipeline,pci,vertMod,vertCode.data(),vertCode.size()*sizeof(uint32_t),fragMod,fragCode.data(),fragCode.size()*sizeof(uint32_t));
#endif
    rast.cullMode = VK_CULL_MODE_BACK_BIT;
    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_forwardCullPipeline));

    // Same actual material shader, vertex format and layout; independent
    // cubemap winding and opaque depth-write state. Main pipelines unchanged.
    rast.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;
    for (unsigned variant = 0; variant < 4; ++variant) {
        const bool blended = (variant & 2) != 0;
        rast.cullMode = (variant & 1) ? VK_CULL_MODE_BACK_BIT : VK_CULL_MODE_NONE;
        ds.depthWriteEnable = blended ? VK_FALSE : VK_TRUE;
        blendAtt.blendEnable = blended ? VK_TRUE : VK_FALSE;
        VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci,
                                          nullptr, &_reflectionPipelines[variant]));
    }

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "Forward transparent pipelines created (no-cull + PBR back-cull).\n");
}

// ======================================================================
// P5b: Skinned pipeline variants
// ======================================================================

void DeferredRenderer::initSkinnedGBufferPipeline() {
    auto vertCode = _ctx->loadShaderFile(skinnedVertSpv("skinned_gbuffer").c_str());
    auto fragCode = _ctx->loadShaderFile("shaders/gbuffer.frag.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);
    VkShaderModule fragMod = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertMod;
    stages[0].pName = "main";
    // OPENGIRL_GPU_SKIN_SPLIT: spec constant id 0 on the skinned VERTEX stage only.
    const uint32_t skinSpec[4] = {kGpuSkinSplitSpec, skinCombinedEnabled() ? 1u : 0u, skinCombinedOracle() ? 1u : 0u, skinPos16Oracle() ? 1u : 0u};
    const VkSpecializationMapEntry skinEntries[4] = {{0,0,4}, {1,4,4}, {2,8,4}, {3,12,4}};
    VkSpecializationInfo splitSpecInfo{}; splitSpecInfo.mapEntryCount = 4; splitSpecInfo.pMapEntries = skinEntries;
    splitSpecInfo.dataSize = sizeof(skinSpec); splitSpecInfo.pData = skinSpec;
    stages[0].pSpecializationInfo = &splitSpecInfo;
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragMod;
    stages[1].pName = "main";
    // [PBR-FACE-SIDE] constant 35 = RIGGED, see LitFragSpecialization (the merged variant below has no such constant).
    const uint32_t riggedSpec = 1;
    const VkSpecializationMapEntry riggedEntry = {35, 0, sizeof(riggedSpec)};
    const VkSpecializationInfo riggedSpecInfo = {1, &riggedEntry, sizeof(riggedSpec), &riggedSpec};
    stages[1].pSpecializationInfo = &riggedSpecInfo;

    // VQUANT: the one skinned vertex-input description (skin_vertex_gpu_input.h).
    VkVertexInputBindingDescription binding = {};
    VkVertexInputAttributeDescription attrs[7] = {};
    skinnedVertexInput(binding, attrs);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 7;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    // BACKCULL (2026-07-31): default BACK. Unlike the static G-buffer pipeline at :385,
    // every draw that reaches here is a decoded SL rigged-mesh asset (_skinnedOpaqueBatches)
    // — one authoring provenance, so one winding is correct for all of it. The static
    // pipeline mixes engine-generated prim geometry with decoded mesh assets and stays NONE.
    // frontFace is left exactly as master had it; see vk_context.h for why that is the
    // default arm, the evidence conflict behind it, and the =2 discriminator.
    // NOTE: `pci.pRasterizationState` aliases `rast`, so this covers BOTH the plain
    // pipeline and the xmat variant created from the same `pci` at the end of this fn
    // (the xmat lane is the live one — vk_engine.cpp:5909).
    rast.cullMode = opengirlSkinnedCullMode();
    rast.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;  // S60: SL meshes use CCW (OpenGL convention)
    rast.depthBiasEnable = VK_TRUE;
    rast.depthBiasConstantFactor = -0.5f;
    rast.depthBiasSlopeFactor = -1.0f;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;
    ds.depthWriteEnable = VK_TRUE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER;

    // Six blend attachments; slot 5 (mesh-hash, R32_UINT) is unmasked R-bit
    // — skinned_gbuffer.vert emits vsMeshHash; gbuffer.frag writes outMeshHash.
    VkPipelineColorBlendAttachmentState blendAtts[6] = {};
    for (int i = 0; i < 5; i++) {
        blendAtts[i].colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                                      VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    }
    blendAtts[5].colorWriteMask = VK_COLOR_COMPONENT_R_BIT;

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 6;
    blend.pAttachments = blendAtts;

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
    pci.layout = _skinnedPipelineLayout;
    pci.renderPass = _gbufRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_skinnedGbufPipeline));
    createSkinPos16Pipeline(_ctx,pci,stages[0],binding,attrs,"shaders/skinned_gbuffer_pos16.vert.spv",_skinnedGbufPipeline16);
    createSkinVqRefPipeline(_ctx,pci,stages[0],binding,attrs,"shaders/skinned_gbuffer.vert.spv",_skinnedGbufPipelineRef);

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "Skinned G-buffer pipeline created.\n");
    fprintf(stdout, "[BACKCULL] skinned G-buffer cullMode=%s frontFace=CCW "
                    "(default ON; OPENGIRL_BACKFACE_CULL=0 to disable, =2 for the inverted arm)\n",
            opengirlSkinnedCullModeName());

    // [SKMERGE-XMAT] cross-material variant: same layout/state, variant shaders
    // (per-draw material record from set 0 instead of per-material set 1).
    // _xmatVariant: 0 = off (pipeline not created), 1 = plain-dynamic floor,
    // 2 = nonuniformEXT primary. Set by the engine BEFORE pipeline init from
    // OPENGIRL_SKMERGE_XMAT + the queried device features.
    if (_xmatVariant != 0) {
        const char* fragPath = (_xmatVariant == 2) ? "shaders/gbuffer_xmat_nu.frag.spv"
                                                   : "shaders/gbuffer_xmat_dyn.frag.spv";
        auto vertCodeX = _ctx->loadShaderFile(skinnedVertSpv("skinned_gbuffer_xmat").c_str());
        auto fragCodeX = _ctx->loadShaderFile(fragPath);
        VkShaderModule vertModX = _ctx->createShaderModule(vertCodeX);
        VkShaderModule fragModX = _ctx->createShaderModule(fragCodeX);
        stages[0].module = vertModX;   // keeps the GPU_SKIN_SPLIT spec constant
        stages[1].module = fragModX;
        VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_skinnedGbufPipelineXmat));
    createSkinPos16Pipeline(_ctx,pci,stages[0],binding,attrs,"shaders/skinned_gbuffer_xmat_pos16.vert.spv",_skinnedGbufPipelineXmat16);
    createSkinVqRefPipeline(_ctx,pci,stages[0],binding,attrs,"shaders/skinned_gbuffer_xmat.vert.spv",_skinnedGbufPipelineXmatRef);
        vkDestroyShaderModule(_ctx->device, vertModX, nullptr);
        vkDestroyShaderModule(_ctx->device, fragModX, nullptr);
        fprintf(stdout, "[SKMERGE-XMAT] skinned G-buffer xmat pipeline created (variant=%s).\n",
                (_xmatVariant == 2) ? "nonuniformEXT" : "dynamic-index");
    }
}

void DeferredRenderer::initSkinnedForwardPipeline() {
    LitFragSpecialization litSpec(true);
    auto vertCode = _ctx->loadShaderFile(skinnedVertSpv("skinned_pbr").c_str());
    auto fragCode = _ctx->loadShaderFile("shaders/forward.frag.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);
    VkShaderModule fragMod = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertMod;
    stages[0].pName = "main";
    // OPENGIRL_GPU_SKIN_SPLIT: spec constant id 0 on the skinned VERTEX stage only.
    const uint32_t skinSpec[4] = {kGpuSkinSplitSpec, skinCombinedEnabled() ? 1u : 0u, skinCombinedOracle() ? 1u : 0u, skinPos16Oracle() ? 1u : 0u};
    const VkSpecializationMapEntry skinEntries[4] = {{0,0,4}, {1,4,4}, {2,8,4}, {3,12,4}};
    VkSpecializationInfo splitSpecInfo{}; splitSpecInfo.mapEntryCount = 4; splitSpecInfo.pMapEntries = skinEntries;
    splitSpecInfo.dataSize = sizeof(skinSpec); splitSpecInfo.pData = skinSpec;
    stages[0].pSpecializationInfo = &splitSpecInfo;
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragMod;
    stages[1].pName = "main";
    stages[1].pSpecializationInfo = &litSpec.info;

    // VQUANT: the one skinned vertex-input description (skin_vertex_gpu_input.h).
    VkVertexInputBindingDescription binding = {};
    VkVertexInputAttributeDescription attrs[7] = {};
    skinnedVertexInput(binding, attrs);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 7;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    rast.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;  // S60: SL meshes use CCW (OpenGL convention)
    rast.depthBiasEnable = VK_FALSE;  // No bias on forward pass — G-buffer's -0.5 bias makes forward fragments closer

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;
    ds.depthWriteEnable = VK_FALSE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER_OR_EQUAL;  // Reversed-Z LEQUAL: same-depth overlays pass

    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.blendEnable = VK_TRUE;
    blendAtt.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
    blendAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    blendAtt.colorBlendOp = VK_BLEND_OP_ADD;
    blendAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
    blendAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
    blendAtt.alphaBlendOp = VK_BLEND_OP_ADD;
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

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
    pci.layout = _skinnedPipelineLayout;
    pci.renderPass = _forwardRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_skinnedForwardPipeline));
    createSkinPos16Pipeline(_ctx,pci,stages[0],binding,attrs,"shaders/skinned_pbr_pos16.vert.spv",_skinnedForwardPipeline16);
    createSkinVqRefPipeline(_ctx,pci,stages[0],binding,attrs,"shaders/skinned_pbr.vert.spv",_skinnedForwardPipelineRef);

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "Skinned forward pipeline created.\n");
}

// ======================================================================
// P5c: Terrain G-buffer pipeline (same vertex input as gbuffer, terrain_gbuffer.frag)
// ======================================================================

void DeferredRenderer::initTerrainGBufferPipeline() {
    auto vertCode = _ctx->loadShaderFile("shaders/gbuffer.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/terrain_gbuffer.frag.spv");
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

    VkVertexInputBindingDescription binding = {};
    binding.stride = sizeof(PBRVertex);
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

    VkVertexInputAttributeDescription attrs[5] = {};
    attrs[0].location = 0;
    attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[0].offset = offsetof(PBRVertex, pos);
    attrs[1].location = 1;
    attrs[1].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[1].offset = offsetof(PBRVertex, normal);
    attrs[2].location = 2;
    attrs[2].format = VK_FORMAT_R32G32_SFLOAT;
    attrs[2].offset = offsetof(PBRVertex, texCoord);
    attrs[3].location = 3;
    attrs[3].format = VK_FORMAT_R32G32B32A32_SFLOAT;
    attrs[3].offset = offsetof(PBRVertex, tangent);
    attrs[4].location = 4;                              // S28: vertex color
    attrs[4].format = VK_FORMAT_R8G8B8A8_UNORM;
    attrs[4].offset = offsetof(PBRVertex, color);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 5;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    rast.cullMode = VK_CULL_MODE_NONE;  // S59: terrain winding may also be inconsistent — keep NONE for safety
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;
    rast.depthBiasEnable = VK_TRUE;
    rast.depthBiasConstantFactor = -0.5f;
    rast.depthBiasSlopeFactor = -1.0f;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;
    ds.depthWriteEnable = VK_TRUE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER;

    // Six blend attachments; slot 5 (mesh-hash) defaults to colorWriteMask=0.
    VkPipelineColorBlendAttachmentState blendAtts[6] = {};
    for (int i = 0; i < 5; i++) {
        blendAtts[i].colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                                      VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    }

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 6;
    blend.pAttachments = blendAtts;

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
    pci.layout = _pipelineLayout;
    pci.renderPass = _gbufRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_terrainGbufPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "Terrain G-buffer pipeline created.\n");
}

// ======================================================================
// P7d: Water pipeline (forward pass with alpha blending, no material set)
// ======================================================================

void DeferredRenderer::initWaterPipeline() {
    auto vertCode = _ctx->loadShaderFile("shaders/water.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/water.frag.spv");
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

    VkVertexInputBindingDescription binding = {};
    binding.stride = sizeof(PBRVertex);
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

    // Water shader only consumes locations 0-3 (no vertex color)
    VkVertexInputAttributeDescription attrs[4] = {};
    attrs[0].location = 0;
    attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[0].offset = offsetof(PBRVertex, pos);
    attrs[1].location = 1;
    attrs[1].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[1].offset = offsetof(PBRVertex, normal);
    attrs[2].location = 2;
    attrs[2].format = VK_FORMAT_R32G32_SFLOAT;
    attrs[2].offset = offsetof(PBRVertex, texCoord);
    attrs[3].location = 3;
    attrs[3].format = VK_FORMAT_R32G32B32A32_SFLOAT;
    attrs[3].offset = offsetof(PBRVertex, tangent);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 4;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    rast.depthBiasEnable = VK_TRUE;
    rast.depthBiasConstantFactor = -0.5f;
    rast.depthBiasSlopeFactor = -1.0f;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;
    // FOLIAGE-ALPHA horizon fix (2026-07-05, yeuph-found): water WRITES depth and
    // draws BEFORE the alpha pool (LL parity). The alpha pool then depth-tests
    // against the surface: blended foliage beyond the water clips at the waterline,
    // foliage in front composites over it. With no depth write, whichever of
    // water/foliage drew LAST stomped the other — water-after-transparent painted
    // the horizon stripe straight through every tree canopy.
    ds.depthWriteEnable = VK_TRUE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER;

    // Alpha blending: src_alpha / one_minus_src_alpha
    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.blendEnable = VK_TRUE;
    blendAtt.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
    blendAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    blendAtt.colorBlendOp = VK_BLEND_OP_ADD;
    blendAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
    blendAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
    blendAtt.alphaBlendOp = VK_BLEND_OP_ADD;
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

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
    pci.layout = _pipelineLayout;       // Set 0 (scene) + Set 1 (material, unused by water shader)
    pci.renderPass = _forwardRenderPass; // HDR target + depth, load existing content
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_waterPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "P7d: Water pipeline created.\n");
}

// ======================================================================
// P-HUD: Simple HUD pipeline (fullbright, no lighting — 4x faster recording)
// ======================================================================

void DeferredRenderer::initHudPipeline() {
    auto vertCode = _ctx->loadShaderFile("shaders/hud.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/hud.frag.spv");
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

    // HUD shader consumes locations 0 (pos), 2 (texCoord), 4 (color)
    VkVertexInputBindingDescription binding = {};
    binding.stride = sizeof(PBRVertex);
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

    VkVertexInputAttributeDescription attrs[3] = {};
    attrs[0].location = 0;
    attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[0].offset = offsetof(PBRVertex, pos);
    attrs[1].location = 2;
    attrs[1].format = VK_FORMAT_R32G32_SFLOAT;
    attrs[1].offset = offsetof(PBRVertex, texCoord);
    attrs[2].location = 4;
    attrs[2].format = VK_FORMAT_R8G8B8A8_UNORM;
    attrs[2].offset = offsetof(PBRVertex, color);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 3;
    vertInput.pVertexAttributeDescriptions = attrs;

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
    rast.depthBiasEnable = VK_FALSE;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    /* HUD always-on-top fix (2026-07-10, yeuph report: HUDs occlude behind
     * world buildings). The HUD pass depth attachment LOADs the scene depth
     * (the 06-20 orbit-pick fix preserves it for readDepthAt), so with the
     * test enabled the reversed-Z GEQUAL compare rejects HUD fragments behind
     * nearby world geometry — a screen-space HUD must ignore world depth
     * entirely. depthWrite was already FALSE, so the test never provided
     * HUD-internal layering (prims can't see each other's depth); internal
     * order is draw-list order, unchanged. Test OFF = always-on-top, and the
     * LOAD+STORE scene-depth preserve stays intact for the pick readback. */
    ds.depthTestEnable = VK_FALSE;
    ds.depthWriteEnable = VK_FALSE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER_OR_EQUAL;  // Reversed-Z LEQUAL (unused: test off)

    // Alpha blending: src_alpha / one_minus_src_alpha
    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.blendEnable = VK_TRUE;
    blendAtt.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
    blendAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    blendAtt.colorBlendOp = VK_BLEND_OP_ADD;
    blendAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
    blendAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
    blendAtt.alphaBlendOp = VK_BLEND_OP_ADD;
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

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
    pci.layout = _pipelineLayout;
    pci.renderPass = _forwardRenderPass;  // Compatible with _hudRenderPass (same formats)
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_hudPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    fprintf(stdout, "P-HUD: Simple HUD pipeline created (fullbright, no PBR).\n");
}

// ======================================================================
// Legacy render pass + PBR pipeline (creates _pipelineLayout used by gbuffer/forward)
// ======================================================================

void DeferredRenderer::initRenderPass(VkFormat swapchainFormat) {
    VkAttachmentDescription attachments[2] = {};

    attachments[0].format = swapchainFormat;
    attachments[0].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[0].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[0].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    attachments[0].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[0].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[0].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    attachments[0].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    attachments[1].format = _ctx->depthFormat;
    attachments[1].samples = VK_SAMPLE_COUNT_1_BIT;
    attachments[1].loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    attachments[1].storeOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[1].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    attachments[1].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    attachments[1].initialLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
    attachments[1].finalLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;

    VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};
    VkAttachmentReference depthRef = {1, VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL};

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 1;
    subpass.pColorAttachments = &colorRef;
    subpass.pDepthStencilAttachment = &depthRef;

    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT |
                       VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
    dep.srcAccessMask = 0;
    dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT |
                       VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
    dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT |
                        VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;

    VkRenderPassCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    ci.attachmentCount = 2;
    ci.pAttachments = attachments;
    ci.subpassCount = 1;
    ci.pSubpasses = &subpass;
    ci.dependencyCount = 1;
    ci.pDependencies = &dep;

    VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_renderPass));
}

void DeferredRenderer::initPBRPipeline() {
    // S53: pbr.frag pipeline deleted (dead code — never bound in any render pass).
    // Only the pipeline layouts survive — shared by gbuffer, forward, skinned pipelines.

    VkDescriptorSetLayout setLayouts[] = {_resources->sceneDescSetLayout(), _resources->materialDescSetLayout()};

    VkPipelineLayoutCreateInfo layoutCI = {};
    layoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    layoutCI.setLayoutCount = 2;
    layoutCI.pSetLayouts = setLayouts;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &layoutCI, nullptr, &_pipelineLayout));

    // Skinned pipeline layout — same as opaque (jointOffset moved to SSBO binding 8)
    VkPipelineLayoutCreateInfo skinnedLayoutCI = {};
    skinnedLayoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    skinnedLayoutCI.setLayoutCount = 2;
    skinnedLayoutCI.pSetLayouts = setLayouts;
    skinnedLayoutCI.pushConstantRangeCount = 0;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &skinnedLayoutCI, nullptr, &_skinnedPipelineLayout));
}

void DeferredRenderer::initFramebuffers(const std::vector<VkImageView>& swapchainImageViews,
                                         VkImageView depthView, VkExtent2D extent) {
    _framebuffers.resize(swapchainImageViews.size());
    for (size_t i = 0; i < swapchainImageViews.size(); i++) {
        VkImageView attachments[] = {swapchainImageViews[i], depthView};

        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _renderPass;
        ci.attachmentCount = 2;
        ci.pAttachments = attachments;
        ci.width = extent.width;
        ci.height = extent.height;
        ci.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_framebuffers[i]));
    }
}

void DeferredRenderer::allocateSceneDescriptorSet(VkDescriptorSet& outDescSet,
                                                    VkImageView shadowView, VkSampler shadowSampler,
                                                    VkImageView defaultCubemapView, VkSampler defaultSampler,
                                                    VkImageView defaultBRDFView,
                                                    VkBuffer lightSSBO, VkDeviceSize lightSSBOSize,
                                                    VkBuffer transformSSBO, VkDeviceSize transformSSBOSize,
                                                    VkBuffer jointSSBO, VkDeviceSize jointSSBOSize,
                                                    VkBuffer jointOffsetSSBO, VkDeviceSize jointOffsetSSBOSize,
                                                    VkBuffer uuidHashSSBO, VkDeviceSize uuidHashSSBOSize,
                                                    VkBuffer invBindSSBO, VkDeviceSize invBindSSBOSize,
                                                    VkBuffer invBindOffsetSSBO, VkDeviceSize invBindOffsetSSBOSize,
                                                    VkBuffer sceneUBO) {
    VkDescriptorSetLayout sceneLayout = _resources->sceneDescSetLayout();
    VkDescriptorSetAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    ai.descriptorPool = _resources->descriptorPool();
    ai.descriptorSetCount = 1;
    ai.pSetLayouts = &sceneLayout;
    VK_CHECK(JR_vkAllocateDescriptorSets(_ctx->device, &ai, &outDescSet));

    VkDescriptorBufferInfo bufInfo = {};
    bufInfo.buffer = sceneUBO;
    bufInfo.offset = 0;
    bufInfo.range = sizeof(SceneUBOData);

    VkDescriptorImageInfo shadowInfo = {};
    shadowInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    shadowInfo.imageView = shadowView;
    shadowInfo.sampler = shadowSampler;

    VkDescriptorImageInfo irradianceInfo = {};
    irradianceInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    irradianceInfo.imageView = defaultCubemapView;
    irradianceInfo.sampler = defaultSampler;

    VkDescriptorImageInfo prefilteredInfo = {};
    prefilteredInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    prefilteredInfo.imageView = defaultCubemapView;
    prefilteredInfo.sampler = defaultSampler;

    VkDescriptorImageInfo brdfInfo = {};
    brdfInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    brdfInfo.imageView = defaultBRDFView;
    brdfInfo.sampler = defaultSampler;

    // P3: Light SSBO buffer info
    VkDescriptorBufferInfo lightBufInfo = {};
    lightBufInfo.buffer = lightSSBO;
    lightBufInfo.offset = 0;
    lightBufInfo.range = lightSSBOSize;

    // P4: Transform SSBO buffer info
    VkDescriptorBufferInfo transformBufInfo = {};
    transformBufInfo.buffer = transformSSBO;
    transformBufInfo.offset = 0;
    transformBufInfo.range = transformSSBOSize;

    // P5b: Joint palette SSBO buffer info
    VkDescriptorBufferInfo jointBufInfo = {};
    jointBufInfo.buffer = jointSSBO;
    jointBufInfo.offset = 0;
    jointBufInfo.range = jointSSBOSize;

    // Joint offset SSBO buffer info
    VkDescriptorBufferInfo jointOffsetBufInfo = {};
    jointOffsetBufInfo.buffer = jointOffsetSSBO;
    jointOffsetBufInfo.offset = 0;
    jointOffsetBufInfo.range = jointOffsetSSBOSize;

    // v2 Phase 2A.2: UUID-hash SSBO buffer info
    VkDescriptorBufferInfo uuidHashBufInfo = {};
    uuidHashBufInfo.buffer = uuidHashSSBO;
    uuidHashBufInfo.offset = 0;
    uuidHashBufInfo.range = uuidHashSSBOSize;

    // OPENGIRL_GPU_SKIN_SPLIT: invBind SSBO (binding 10) + invBindOffset SSBO (binding 11)
    VkDescriptorBufferInfo invBindBufInfo = {};
    invBindBufInfo.buffer = invBindSSBO;
    invBindBufInfo.offset = 0;
    invBindBufInfo.range = invBindSSBOSize;
    VkDescriptorBufferInfo invBindOffsetBufInfo = {};
    invBindOffsetBufInfo.buffer = invBindOffsetSSBO;
    invBindOffsetBufInfo.offset = 0;
    invBindOffsetBufInfo.range = invBindOffsetSSBOSize;

    VkWriteDescriptorSet writes[12] = {};

    writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[0].dstSet = outDescSet;
    writes[0].dstBinding = 0;
    writes[0].descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
    writes[0].descriptorCount = 1;
    writes[0].pBufferInfo = &bufInfo;

    writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[1].dstSet = outDescSet;
    writes[1].dstBinding = 1;
    writes[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[1].descriptorCount = 1;
    writes[1].pImageInfo = &shadowInfo;

    writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[2].dstSet = outDescSet;
    writes[2].dstBinding = 2;
    writes[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[2].descriptorCount = 1;
    writes[2].pImageInfo = &irradianceInfo;

    writes[3].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[3].dstSet = outDescSet;
    writes[3].dstBinding = 3;
    writes[3].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[3].descriptorCount = 1;
    writes[3].pImageInfo = &prefilteredInfo;

    writes[4].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[4].dstSet = outDescSet;
    writes[4].dstBinding = 4;
    writes[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[4].descriptorCount = 1;
    writes[4].pImageInfo = &brdfInfo;

    // P3: Binding 5 — Light SSBO
    writes[5].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[5].dstSet = outDescSet;
    writes[5].dstBinding = 5;
    writes[5].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[5].descriptorCount = 1;
    writes[5].pBufferInfo = &lightBufInfo;

    // P4: Binding 6 — Transform SSBO
    writes[6].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[6].dstSet = outDescSet;
    writes[6].dstBinding = 6;
    writes[6].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[6].descriptorCount = 1;
    writes[6].pBufferInfo = &transformBufInfo;

    // P5b: Binding 7 — Joint palette SSBO
    writes[7].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[7].dstSet = outDescSet;
    writes[7].dstBinding = 7;
    writes[7].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[7].descriptorCount = 1;
    writes[7].pBufferInfo = &jointBufInfo;

    // Binding 8 — Joint offset SSBO (maps transform index → joint palette offset)
    writes[8].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[8].dstSet = outDescSet;
    writes[8].dstBinding = 8;
    writes[8].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[8].descriptorCount = 1;
    writes[8].pBufferInfo = &jointOffsetBufInfo;

    // v2 Phase 2A.2 — Binding 9: Mesh UUID-hash SSBO
    writes[9].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[9].dstSet = outDescSet;
    writes[9].dstBinding = 9;
    writes[9].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[9].descriptorCount = 1;
    writes[9].pBufferInfo = &uuidHashBufInfo;

    // OPENGIRL_GPU_SKIN_SPLIT — Binding 10: per-mesh invBind palette SSBO
    writes[10].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[10].dstSet = outDescSet;
    writes[10].dstBinding = 10;
    writes[10].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[10].descriptorCount = 1;
    writes[10].pBufferInfo = &invBindBufInfo;

    // OPENGIRL_GPU_SKIN_SPLIT — Binding 11: per-draw invBind-palette offset SSBO
    writes[11].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[11].dstSet = outDescSet;
    writes[11].dstBinding = 11;
    writes[11].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[11].descriptorCount = 1;
    writes[11].pBufferInfo = &invBindOffsetBufInfo;

#ifdef JOINT_NATIVE_RECORDER
    jr::inputSceneDescriptors(_ctx->device,12,writes);
#else
    vkUpdateDescriptorSets(_ctx->device,12,writes,0,nullptr);
#endif
}
