#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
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
#define vkDestroyDescriptorPool jr::objectDestroyPool
#endif
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkAllocateDescriptorSets jr::objectAllocateSets
#else
#define JR_vkAllocateDescriptorSets vkAllocateDescriptorSets
#endif
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkCreateFramebuffer jr::objectCreateFramebuffer
#define JR_vkDestroyFramebuffer jr::objectDestroyFramebuffer
#define JR_vkCreateRenderPass jr::objectCreateRenderPass
#define JR_vkDestroyRenderPass jr::objectDestroyRenderPass
#define JR_vkDestroyImage jr::objectDestroyImage
#define JR_vkDestroyImageView jr::objectDestroyView
#define JR_vkUpdateDescriptorSets jr::objectDescriptors
#else
#define JR_vkCreateFramebuffer vkCreateFramebuffer
#define JR_vkDestroyFramebuffer vkDestroyFramebuffer
#define JR_vkCreateRenderPass vkCreateRenderPass
#define JR_vkDestroyRenderPass vkDestroyRenderPass
#define JR_vkDestroyImage vkDestroyImage
#define JR_vkDestroyImageView vkDestroyImageView
#define JR_vkUpdateDescriptorSets vkUpdateDescriptorSets
#endif
#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/joint_inputs.h"
#define vkCreateGraphicsPipelines jr::inputCreatePipelines
#define vkDestroyPipeline jr::inputDestroyPipeline
#define vkCmdBindPipeline jr::vkPipeline
#define vkCmdBindDescriptorSets jr::vkBind
#define vkCmdSetViewport jr::inputViewport
#define vkCmdSetScissor jr::inputScissor
#define vkCmdPushConstants jr::inputPush
#define vkCmdDraw jr::inputDraw
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "post_processing.h"

#include <cstdio>
#include <cstdlib>  // getenv for the FXAA opt-out
#include <cstring>  // v2 Phase 2A.3: memcpy for push-constant float→uint pack

void PostProcessing::init(VulkanContext* ctx, VkExtent2D renderExtent, VkExtent2D presentExtent,
                           VkFormat swapchainFormat,
                           VkImageView depthView,
                           const std::vector<VkImageView>& swapchainImageViews,
                           VkRenderPass lightingRenderPass, VkRenderPass forwardRenderPass) {
    _ctx = ctx;
    _swapchainFormat = swapchainFormat;
    _scaledPresent = renderExtent.width != presentExtent.width ||
                     renderExtent.height != presentExtent.height;

    // FXAA ships default-ON (CLAUDE.md hard rule). Opt-OUT only: OPENGIRL_FXAA=0.
    // Any other value (or unset) leaves FXAA enabled.
    {
        const char* e = og_getenv("OPENGIRL_FXAA");
        _fxaaEnabled = !(e && e[0] == '0' && e[1] == '\0');
        fprintf(stdout, "FXAA post-process: %s\n", _fxaaEnabled ? "ON" : "OFF (OPENGIRL_FXAA=0)");
    }

    initResources(renderExtent);
    initRenderPasses(swapchainFormat);
    initPipelines();
    initDescriptors();
    initFramebuffers(renderExtent, depthView, swapchainImageViews,
                     lightingRenderPass, forwardRenderPass);
}

void PostProcessing::recreateOnResize(VkExtent2D renderExtent, VkExtent2D presentExtent,
                                       VkImageView depthView,
                                       const std::vector<VkImageView>& swapchainImageViews,
                                       VkRenderPass lightingRenderPass, VkRenderPass forwardRenderPass) {
    cleanupResizeable();
    _scaledPresent = renderExtent.width != presentExtent.width ||
                     renderExtent.height != presentExtent.height;
    initResources(renderExtent);
    initFramebuffers(renderExtent, depthView, swapchainImageViews,
                     lightingRenderPass, forwardRenderPass);
    updateDescriptors();
}

void PostProcessing::cleanupResizeable() {
    // Framebuffers
    if (_hdrFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _hdrFramebuffer, nullptr);
    _hdrFramebuffer = VK_NULL_HANDLE;

    if (_hdrForwardFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _hdrForwardFramebuffer, nullptr);
    _hdrForwardFramebuffer = VK_NULL_HANDLE;

    for (int i = 0; i < 2; i++) {
        if (_bloomFramebuffers[i] != VK_NULL_HANDLE)
            JR_vkDestroyFramebuffer(_ctx->device, _bloomFramebuffers[i], nullptr);
        _bloomFramebuffers[i] = VK_NULL_HANDLE;
    }

    for (auto fb : _compositeFramebuffers)
        JR_vkDestroyFramebuffer(_ctx->device, fb, nullptr);
    _compositeFramebuffers.clear();

    if (_compositeLdrFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _compositeLdrFramebuffer, nullptr);
    _compositeLdrFramebuffer = VK_NULL_HANDLE;

    if (_upscaleInputFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _upscaleInputFramebuffer, nullptr);
    _upscaleInputFramebuffer = VK_NULL_HANDLE;

    // Images
    auto destroyRT = [&](VkImageView& view, VkImage& img, VkDeviceMemory& mem) {
        if (view != VK_NULL_HANDLE) JR_vkDestroyImageView(_ctx->device, view, nullptr);
        if (img != VK_NULL_HANDLE) {
            JR_vkDestroyImage(_ctx->device, img, nullptr);
            vkFreeMemory(_ctx->device, mem, nullptr);
        }
        view = VK_NULL_HANDLE; img = VK_NULL_HANDLE; mem = VK_NULL_HANDLE;
    };

    destroyRT(_hdrView, _hdrImage, _hdrMemory);
    for (int i = 0; i < 2; i++) {
        destroyRT(_bloomViews[i], _bloomImages[i], _bloomMemory[i]);
    }
    destroyRT(_ldrView, _ldrImage, _ldrMemory);
    destroyRT(_upscaleInputView, _upscaleInputImage, _upscaleInputMemory);
}

void PostProcessing::cleanup() {
    if (!_ctx) return;

    cleanupResizeable();

    // Sampler
    if (_bloomSampler != VK_NULL_HANDLE)
        vkDestroySampler(_ctx->device, _bloomSampler, nullptr);
    _bloomSampler = VK_NULL_HANDLE;
    if (_meshHashSampler != VK_NULL_HANDLE)
        vkDestroySampler(_ctx->device, _meshHashSampler, nullptr);
    _meshHashSampler = VK_NULL_HANDLE;

    // Render passes
    if (_bloomRenderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(_ctx->device, _bloomRenderPass, nullptr);
    _bloomRenderPass = VK_NULL_HANDLE;
    if (_compositeRenderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(_ctx->device, _compositeRenderPass, nullptr);
    _compositeRenderPass = VK_NULL_HANDLE;

    // Pipelines
    if (_bloomExtractPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _bloomExtractPipeline, nullptr);
    _bloomExtractPipeline = VK_NULL_HANDLE;
    if (_bloomBlurPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _bloomBlurPipeline, nullptr);
    _bloomBlurPipeline = VK_NULL_HANDLE;
    if (_compositePipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _compositePipeline, nullptr);
    _compositePipeline = VK_NULL_HANDLE;
    if (_fxaaPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _fxaaPipeline, nullptr);
    _fxaaPipeline = VK_NULL_HANDLE;

    // Pipeline layouts
    if (_bloomPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _bloomPipelineLayout, nullptr);
    _bloomPipelineLayout = VK_NULL_HANDLE;
    if (_compositePipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _compositePipelineLayout, nullptr);
    _compositePipelineLayout = VK_NULL_HANDLE;
    if (_fxaaPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _fxaaPipelineLayout, nullptr);
    _fxaaPipelineLayout = VK_NULL_HANDLE;

    // Descriptor set layouts
    if (_bloomDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(_ctx->device, _bloomDescSetLayout, nullptr);
    _bloomDescSetLayout = VK_NULL_HANDLE;
    if (_compositeDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(_ctx->device, _compositeDescSetLayout, nullptr);
    _compositeDescSetLayout = VK_NULL_HANDLE;
    if (_fxaaDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(_ctx->device, _fxaaDescSetLayout, nullptr);
    _fxaaDescSetLayout = VK_NULL_HANDLE;

    // Descriptor pool
    if (_bloomDescriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(_ctx->device, _bloomDescriptorPool, nullptr);
    _bloomDescriptorPool = VK_NULL_HANDLE;

    _ctx = nullptr;
}

// ======================================================================
// Resource creation
// ======================================================================

void PostProcessing::initResources(VkExtent2D renderExtent) {
    _bloomWidth = renderExtent.width / 2;
    _bloomHeight = renderExtent.height / 2;
    if (_bloomWidth < 1) _bloomWidth = 1;
    if (_bloomHeight < 1) _bloomHeight = 1;

    // Full-res HDR render target
    _ctx->createImage(renderExtent.width, renderExtent.height,
                VK_FORMAT_R16G16B16A16_SFLOAT, VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT
                    | (hdrCaptureEnabled() ? VK_IMAGE_USAGE_TRANSFER_SRC_BIT : 0u),
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _hdrImage, _hdrMemory);
    _hdrView = _ctx->createImageView(_hdrImage, VK_FORMAT_R16G16B16A16_SFLOAT, VK_IMAGE_ASPECT_COLOR_BIT);

    // Half-res bloom ping-pong targets
    for (int i = 0; i < 2; i++) {
        _ctx->createImage(_bloomWidth, _bloomHeight,
                    VK_FORMAT_R16G16B16A16_SFLOAT, VK_IMAGE_TILING_OPTIMAL,
                    VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                    _bloomImages[i], _bloomMemory[i]);
        _bloomViews[i] = _ctx->createImageView(_bloomImages[i], VK_FORMAT_R16G16B16A16_SFLOAT, VK_IMAGE_ASPECT_COLOR_BIT);
    }

    // FXAA LDR intermediate (full-res, swapchain format). Composite writes here,
    // FXAA samples it. COLOR_ATTACHMENT (composite target) + SAMPLED (FXAA input).
    if (_fxaaEnabled) {
        _ctx->createImage(renderExtent.width, renderExtent.height,
                    _swapchainFormat, VK_IMAGE_TILING_OPTIMAL,
                    VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                    _ldrImage, _ldrMemory);
        _ldrView = _ctx->createImageView(_ldrImage, _swapchainFormat, VK_IMAGE_ASPECT_COLOR_BIT);
    }

    // Sub-native mode renders the final scene (including HUD attachments) here.
    // Native mode deliberately keeps the historical direct-to-swapchain path.
    if (_scaledPresent) {
        _ctx->createImage(renderExtent.width, renderExtent.height,
                    _swapchainFormat, VK_IMAGE_TILING_OPTIMAL,
                    VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
                    VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
                    VK_IMAGE_USAGE_SAMPLED_BIT,
                    VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                    _upscaleInputImage, _upscaleInputMemory);
        _upscaleInputView = _ctx->createImageView(
            _upscaleInputImage, _swapchainFormat, VK_IMAGE_ASPECT_COLOR_BIT);
    }

    // Linear sampler for bloom (shared, only created once)
    // v2 Phase 2A.3: NEAREST sampler for R32_UINT mesh-hash texture (LINEAR is
    // invalid on integer formats, and texelFetch in composite.frag bypasses
    // filtering anyway — the sampler is just required to fill the COMBINED_IMAGE_SAMPLER
    // descriptor slot).
    if (_meshHashSampler == VK_NULL_HANDLE) {
        VkSamplerCreateInfo sampCI = {};
        sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        sampCI.magFilter = VK_FILTER_NEAREST;
        sampCI.minFilter = VK_FILTER_NEAREST;
        sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
        VK_CHECK(vkCreateSampler(_ctx->device, &sampCI, nullptr, &_meshHashSampler));
    }
    if (_bloomSampler == VK_NULL_HANDLE) {
        VkSamplerCreateInfo sampCI = {};
        sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        sampCI.magFilter = VK_FILTER_LINEAR;
        sampCI.minFilter = VK_FILTER_LINEAR;
        sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_LINEAR;
        VK_CHECK(vkCreateSampler(_ctx->device, &sampCI, nullptr, &_bloomSampler));
    }

    fprintf(stdout, "HDR + bloom resources created: render=%ux%u bloom=%ux%u upscaleInput=%s\n",
            renderExtent.width, renderExtent.height, _bloomWidth, _bloomHeight,
            _scaledPresent ? "yes" : "native-direct");
}

void PostProcessing::initRenderPasses(VkFormat swapchainFormat) {
    // Bloom render pass: R16G16B16A16_SFLOAT, DONT_CARE load (fullscreen overwrite)
    {
        VkAttachmentDescription att = {};
        att.format = VK_FORMAT_R16G16B16A16_SFLOAT;
        att.samples = VK_SAMPLE_COUNT_1_BIT;
        att.loadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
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
        dep.srcStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        dep.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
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
        VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_bloomRenderPass));
    }

    // Composite render pass: swapchain format, DONT_CARE load (fullscreen overwrite)
    {
        VkAttachmentDescription att = {};
        att.format = swapchainFormat;
        att.samples = VK_SAMPLE_COUNT_1_BIT;
        att.loadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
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
        dep.srcStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        dep.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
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
        VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_compositeRenderPass));
    }

    fprintf(stdout, "Bloom + composite render passes created.\n");
}

void PostProcessing::initPipelines() {
    // --- Descriptor set layouts ---
    // Bloom: 1 sampler
    {
        VkDescriptorSetLayoutBinding binding = {};
        binding.binding = 0;
        binding.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        binding.descriptorCount = 1;
        binding.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 1;
        ci.pBindings = &binding;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_bloomDescSetLayout));
    }
    // Composite: 4 samplers + 2 storage-buffers.
    //   binding 0 = HDR (v2 Phase 2A.3)
    //   binding 1 = bloom[0]
    //   binding 2 = meshHashTex live (v2 Phase 2A.3)
    //   binding 3 = hover-pixel atomic counter SSBO (v2 Phase 2A.4)
    //   binding 4 = meshHashTexPrev (F5 2026-05-16 — previous-frame fallback)
    //   binding 5 = whole-avatar hover set SSBO (2026-09-13)
    {
        VkDescriptorSetLayoutBinding bindings[6] = {};
        bindings[0].binding = 0;
        bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[0].descriptorCount = 1;
        bindings[0].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        bindings[1].binding = 1;
        bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[1].descriptorCount = 1;
        bindings[1].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        // v2 Phase 2A.3 — Binding 2: per-pixel mesh-UUID-hash (R32_UINT, sampled as usampler2D)
        bindings[2].binding = 2;
        bindings[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[2].descriptorCount = 1;
        bindings[2].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        // v2 Phase 2A.4 — Binding 3: hover-pixel atomic counter (uint32_t storage buffer)
        bindings[3].binding = 3;
        bindings[3].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[3].descriptorCount = 1;
        bindings[3].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        // F5 — Binding 4: previous-frame meshHashTex fallback
        bindings[4].binding = 4;
        bindings[4].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        bindings[4].descriptorCount = 1;
        bindings[4].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        // 2026-09-13 — Binding 5: the hovered thing's mesh-hash set (whole avatar)
        bindings[5].binding = 5;
        bindings[5].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[5].descriptorCount = 1;
        bindings[5].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 6;
        ci.pBindings = bindings;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_compositeDescSetLayout));
    }
    // FXAA: 1 sampler (the LDR intermediate).
    if (_fxaaEnabled) {
        VkDescriptorSetLayoutBinding binding = {};
        binding.binding = 0;
        binding.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        binding.descriptorCount = 1;
        binding.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 1;
        ci.pBindings = &binding;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_fxaaDescSetLayout));
    }

    // --- Pipeline layouts (with push constants) ---
    // Bloom: 16 bytes push constant + 1 desc set
    {
        VkPushConstantRange pcRange = {};
        pcRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        pcRange.offset = 0;
        pcRange.size = 16; // 4 floats

        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 1;
        ci.pSetLayouts = &_bloomDescSetLayout;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &pcRange;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_bloomPipelineLayout));
    }
    // Composite: 16 bytes push constant + 1 desc set
    {
        VkPushConstantRange pcRange = {};
        pcRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        pcRange.offset = 0;
        pcRange.size = 16;

        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 1;
        ci.pSetLayouts = &_compositeDescSetLayout;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &pcRange;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_compositePipelineLayout));
    }
    // FXAA: 16 bytes push constant { vec2 rcpFrame; float subpix; float edgeThreshold; }
    if (_fxaaEnabled) {
        VkPushConstantRange pcRange = {};
        pcRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        pcRange.offset = 0;
        pcRange.size = 16;

        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 1;
        ci.pSetLayouts = &_fxaaDescSetLayout;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &pcRange;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_fxaaPipelineLayout));
    }

    // --- Shared pipeline state for fullscreen passes ---
    auto vertCode = _ctx->loadShaderFile("shaders/lighting.vert.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);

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

    // Helper to create a fullscreen pipeline
    auto createFullscreenPipeline = [&](const char* fragFile, VkPipelineLayout layout,
                                        VkRenderPass renderPass, VkPipeline& outPipeline) {
        auto fragCode = _ctx->loadShaderFile(fragFile);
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
        pci.layout = layout;
        pci.renderPass = renderPass;
        pci.subpass = 0;

        VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &outPipeline));
        vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    };

    createFullscreenPipeline("shaders/bloom_extract.frag.spv", _bloomPipelineLayout, _bloomRenderPass, _bloomExtractPipeline);
    createFullscreenPipeline("shaders/bloom_blur.frag.spv", _bloomPipelineLayout, _bloomRenderPass, _bloomBlurPipeline);
    createFullscreenPipeline("shaders/composite.frag.spv", _compositePipelineLayout, _compositeRenderPass, _compositePipeline);
    // FXAA reuses the composite render pass (same swapchain format, same DONT_CARE
    // load / STORE) — it just writes the swapchain from the LDR intermediate.
    if (_fxaaEnabled) {
        createFullscreenPipeline("shaders/fxaa.frag.spv", _fxaaPipelineLayout, _compositeRenderPass, _fxaaPipeline);
    }

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    fprintf(stdout, "Bloom extract, blur, composite%s pipelines created.\n",
            _fxaaEnabled ? ", FXAA" : "");
}

void PostProcessing::initDescriptors() {
    // Descriptor pool: 10 samplers + 1 storage-buffer (v2 Phase 2A.4 counter),
    // 5 sets (extract, blur[0], blur[1], composite, spare).
    // v2 Phase 2A.3: composite went from 2 → 3 bindings.
    // v2 Phase 2A.4: composite +1 storage buffer binding for atomic counter.
    // +1 set + 1 sampler for the FXAA pass (LDR intermediate input).
    VkDescriptorPoolSize poolSizes[2] = {};
    poolSizes[0].type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    poolSizes[0].descriptorCount = 12;
    poolSizes[1].type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    poolSizes[1].descriptorCount = 2;  // 2026-09-13: +1 for the hover-set buffer

    VkDescriptorPoolCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    ci.flags = VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT;
    ci.poolSizeCount = 2;
    ci.pPoolSizes = poolSizes;
    ci.maxSets = 6;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &ci, nullptr, &_bloomDescriptorPool));

    // Allocate descriptor sets
    {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _bloomDescriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_bloomDescSetLayout;
        VK_CHECK(JR_vkAllocateDescriptorSets(_ctx->device, &ai, &_bloomExtractDescSet));
    }
    for (int i = 0; i < 2; i++) {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _bloomDescriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_bloomDescSetLayout;
        VK_CHECK(JR_vkAllocateDescriptorSets(_ctx->device, &ai, &_bloomBlurDescSets[i]));
    }
    {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _bloomDescriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_compositeDescSetLayout;
        VK_CHECK(JR_vkAllocateDescriptorSets(_ctx->device, &ai, &_compositeDescSet));
    }
    if (_fxaaEnabled) {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _bloomDescriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_fxaaDescSetLayout;
        VK_CHECK(JR_vkAllocateDescriptorSets(_ctx->device, &ai, &_fxaaDescSet));
    }

    updateDescriptors();
    fprintf(stdout, "Bloom descriptor sets allocated.\n");
}

void PostProcessing::updateDescriptors() {
    // Extract: reads HDR image
    {
        VkDescriptorImageInfo imgInfo = {};
        imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfo.imageView = _hdrView;
        imgInfo.sampler = _bloomSampler;

        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _bloomExtractDescSet;
        write.dstBinding = 0;
        write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        write.descriptorCount = 1;
        write.pImageInfo = &imgInfo;
        JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
    }

    // Blur[0]: reads bloom[0]
    // Blur[1]: reads bloom[1]
    for (int i = 0; i < 2; i++) {
        VkDescriptorImageInfo imgInfo = {};
        imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfo.imageView = _bloomViews[i];
        imgInfo.sampler = _bloomSampler;

        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _bloomBlurDescSets[i];
        write.dstBinding = 0;
        write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        write.descriptorCount = 1;
        write.pImageInfo = &imgInfo;
        JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
    }

    // Composite: reads HDR (binding 0) + bloom[0] (binding 1) + mesh-hash (binding 2 — v2 Phase 2A.3)
    // + hover-pixel counter (binding 3 — v2 Phase 2A.4) + mesh-hash-prev (binding 4 — F5 2026-05-16)
    {
        // If setMeshHashView hasn't been called yet (early-boot), fall back to the
        // HDR view so the descriptor write is valid; setMeshHashView re-writes
        // binding 2 with the real R32_UINT view as soon as it's known.
        VkImageView hashView = (_meshHashView != VK_NULL_HANDLE) ? _meshHashView : _hdrView;
        VkSampler   hashSamp = (_meshHashView != VK_NULL_HANDLE) ? _meshHashSampler : _bloomSampler;
        // F5: same fallback semantics for prev view; setMeshHashViewPrev rewrites
        // binding 4 once the deferred renderer's prev image is ready.
        VkImageView hashViewPrev = (_meshHashViewPrev != VK_NULL_HANDLE) ? _meshHashViewPrev : hashView;
        VkSampler   hashSampPrev = (_meshHashViewPrev != VK_NULL_HANDLE) ? _meshHashSampler : hashSamp;

        VkDescriptorImageInfo imgInfos[4] = {};
        imgInfos[0].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfos[0].imageView = _hdrView;
        imgInfos[0].sampler = _bloomSampler;
        imgInfos[1].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfos[1].imageView = _bloomViews[0];
        imgInfos[1].sampler = _bloomSampler;
        imgInfos[2].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfos[2].imageView = hashView;
        imgInfos[2].sampler = hashSamp;
        imgInfos[3].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfos[3].imageView = hashViewPrev;
        imgInfos[3].sampler = hashSampPrev;

        // v2 Phase 2A.4: binding 3 = hover-pixel counter SSBO. If setHoverPixelCounterBuffer
        // hasn't run yet, skip the binding-3 write — it'll be rewritten when the buffer is bound.
        const bool hasCounter = (_hoverPixelCounterBuf != VK_NULL_HANDLE);
        VkDescriptorBufferInfo counterInfo = {};
        if (hasCounter) {
            counterInfo.buffer = _hoverPixelCounterBuf;
            counterInfo.offset = 0;
            counterInfo.range = sizeof(uint32_t);
        }
        // 2026-09-13: binding 5 = whole-avatar hover set. Same "skip until bound"
        // rule as the counter above.
        const bool hasHoverSet = (_hoverSetBuf != VK_NULL_HANDLE);
        VkDescriptorBufferInfo hoverSetInfo = {};
        if (hasHoverSet) {
            hoverSetInfo.buffer = _hoverSetBuf;
            hoverSetInfo.offset = 0;
            hoverSetInfo.range = _hoverSetRange;
        }

        VkWriteDescriptorSet writes[6] = {};
        writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[0].dstSet = _compositeDescSet;
        writes[0].dstBinding = 0;
        writes[0].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[0].descriptorCount = 1;
        writes[0].pImageInfo = &imgInfos[0];
        writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[1].dstSet = _compositeDescSet;
        writes[1].dstBinding = 1;
        writes[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[1].descriptorCount = 1;
        writes[1].pImageInfo = &imgInfos[1];
        writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[2].dstSet = _compositeDescSet;
        writes[2].dstBinding = 2;
        writes[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[2].descriptorCount = 1;
        writes[2].pImageInfo = &imgInfos[2];
        uint32_t writeCount = 3;
        if (hasCounter) {
            writes[writeCount].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            writes[writeCount].dstSet = _compositeDescSet;
            writes[writeCount].dstBinding = 3;
            writes[writeCount].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
            writes[writeCount].descriptorCount = 1;
            writes[writeCount].pBufferInfo = &counterInfo;
            ++writeCount;
        }
        // F5: binding 4 — meshHashTexPrev. Always written (uses hashView/Sampler
        // fallback when the prev view isn't bound yet, so the descriptor is valid
        // from the very first frame).
        writes[writeCount].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[writeCount].dstSet = _compositeDescSet;
        writes[writeCount].dstBinding = 4;
        writes[writeCount].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[writeCount].descriptorCount = 1;
        writes[writeCount].pImageInfo = &imgInfos[3];
        ++writeCount;
        if (hasHoverSet) {
            writes[writeCount].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            writes[writeCount].dstSet = _compositeDescSet;
            writes[writeCount].dstBinding = 5;
            writes[writeCount].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
            writes[writeCount].descriptorCount = 1;
            writes[writeCount].pBufferInfo = &hoverSetInfo;
            ++writeCount;
        }
        JR_vkUpdateDescriptorSets(_ctx->device, writeCount, writes, 0, nullptr);
    }

    // FXAA: reads the LDR intermediate (rebound here so the new _ldrView is
    // picked up after recreate-on-resize). Linear+clamp sampler reused from bloom.
    if (_fxaaEnabled && _fxaaDescSet != VK_NULL_HANDLE && _ldrView != VK_NULL_HANDLE) {
        VkDescriptorImageInfo imgInfo = {};
        imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        imgInfo.imageView = _ldrView;
        imgInfo.sampler = _bloomSampler;

        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _fxaaDescSet;
        write.dstBinding = 0;
        write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        write.descriptorCount = 1;
        write.pImageInfo = &imgInfo;
        JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
    }
}

void PostProcessing::setHoverSetBuffer(VkBuffer setBuf, VkDeviceSize range) {
    _hoverSetBuf = setBuf;
    _hoverSetRange = range;
    if (_compositeDescSet != VK_NULL_HANDLE && setBuf != VK_NULL_HANDLE) {
        VkDescriptorBufferInfo bufInfo = {};
        bufInfo.buffer = setBuf;
        bufInfo.offset = 0;
        bufInfo.range = range;
        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _compositeDescSet;
        write.dstBinding = 5;
        write.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        write.descriptorCount = 1;
        write.pBufferInfo = &bufInfo;
        JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
    }
}

void PostProcessing::setHoverPixelCounterBuffer(VkBuffer counterBuf) {
    _hoverPixelCounterBuf = counterBuf;
    if (_compositeDescSet != VK_NULL_HANDLE && counterBuf != VK_NULL_HANDLE) {
        VkDescriptorBufferInfo bufInfo = {};
        bufInfo.buffer = counterBuf;
        bufInfo.offset = 0;
        bufInfo.range = sizeof(uint32_t);
        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _compositeDescSet;
        write.dstBinding = 3;
        write.descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        write.descriptorCount = 1;
        write.pBufferInfo = &bufInfo;
        JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
    }
}

void PostProcessing::initFramebuffers(VkExtent2D renderExtent, VkImageView depthView,
                                       const std::vector<VkImageView>& swapchainImageViews,
                                       VkRenderPass lightingRenderPass, VkRenderPass forwardRenderPass) {
    // HDR framebuffer for lighting pass (single, not per-swapchain)
    {
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = lightingRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = &_hdrView;
        ci.width = renderExtent.width;
        ci.height = renderExtent.height;
        ci.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_hdrFramebuffer));
    }

    // HDR + depth framebuffer for forward pass
    {
        VkImageView views[] = {_hdrView, depthView};
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = forwardRenderPass;
        ci.attachmentCount = 2;
        ci.pAttachments = views;
        ci.width = renderExtent.width;
        ci.height = renderExtent.height;
        ci.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_hdrForwardFramebuffer));
    }

    // Bloom framebuffers (half-res, one per ping-pong target)
    for (int i = 0; i < 2; i++) {
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _bloomRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = &_bloomViews[i];
        ci.width = _bloomWidth;
        ci.height = _bloomHeight;
        ci.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_bloomFramebuffers[i]));
    }

    // Final composite/FXAA target. Native mode keeps the historical per-swapchain
    // targets. Sub-native mode writes one render-resolution image which the named
    // UpscalePass hook scales to the native swapchain before ImGui.
    if (_scaledPresent) {
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _compositeRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = &_upscaleInputView;
        ci.width = renderExtent.width;
        ci.height = renderExtent.height;
        ci.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_upscaleInputFramebuffer));
    } else {
        _compositeFramebuffers.resize(swapchainImageViews.size());
        for (size_t i = 0; i < swapchainImageViews.size(); i++) {
            VkFramebufferCreateInfo ci = {};
            ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
            ci.renderPass = _compositeRenderPass;
            ci.attachmentCount = 1;
            ci.pAttachments = &swapchainImageViews[i];
            ci.width = renderExtent.width;
            ci.height = renderExtent.height;
            ci.layers = 1;
            VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_compositeFramebuffers[i]));
        }
    }

    // FXAA: composite's LDR target (single, full-res, swapchain format). Reuses
    // _compositeRenderPass (format-compatible). FXAA then samples _ldrView.
    if (_fxaaEnabled) {
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _compositeRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = &_ldrView;
        ci.width = renderExtent.width;
        ci.height = renderExtent.height;
        ci.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_compositeLdrFramebuffer));
    }
}

// ======================================================================
// Per-pass recording methods (called from render graph execute callbacks)
// No barriers or render pass begin/end — the render graph handles those.
// ======================================================================

void PostProcessing::recordExtract(VkCommandBuffer cmd) {
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _bloomExtractPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_bloomWidth);
    viewport.height = static_cast<float>(_bloomHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);
    VkRect2D scissor = {};
    scissor.extent = {_bloomWidth, _bloomHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _bloomPipelineLayout, 0, 1, &_bloomExtractDescSet, 0, nullptr);
    float extractPC[4] = {_bloomSettings.threshold, 0.0f, 0.0f, 0.0f};
    vkCmdPushConstants(cmd, _bloomPipelineLayout,
                       VK_SHADER_STAGE_FRAGMENT_BIT, 0, 16, extractPC);
    vkCmdDraw(cmd, 3, 1, 0, 0);
}

void PostProcessing::recordBlurH(VkCommandBuffer cmd) {
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _bloomBlurPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_bloomWidth);
    viewport.height = static_cast<float>(_bloomHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);
    VkRect2D scissor = {};
    scissor.extent = {_bloomWidth, _bloomHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _bloomPipelineLayout, 0, 1, &_bloomBlurDescSets[0], 0, nullptr);
    float blurPC[4] = {1.0f / static_cast<float>(_bloomWidth), 0.0f, 0.0f, 0.0f};
    vkCmdPushConstants(cmd, _bloomPipelineLayout,
                       VK_SHADER_STAGE_FRAGMENT_BIT, 0, 16, blurPC);
    vkCmdDraw(cmd, 3, 1, 0, 0);
}

void PostProcessing::recordBlurV(VkCommandBuffer cmd) {
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _bloomBlurPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_bloomWidth);
    viewport.height = static_cast<float>(_bloomHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);
    VkRect2D scissor = {};
    scissor.extent = {_bloomWidth, _bloomHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _bloomPipelineLayout, 0, 1, &_bloomBlurDescSets[1], 0, nullptr);
    float blurPC[4] = {0.0f, 1.0f / static_cast<float>(_bloomHeight), 0.0f, 0.0f};
    vkCmdPushConstants(cmd, _bloomPipelineLayout,
                       VK_SHADER_STAGE_FRAGMENT_BIT, 0, 16, blurPC);
    vkCmdDraw(cmd, 3, 1, 0, 0);
}

void PostProcessing::recordComposite(VkCommandBuffer cmd, VkExtent2D swapchainExtent) {
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _compositePipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(swapchainExtent.width);
    viewport.height = static_cast<float>(swapchainExtent.height);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);
    VkRect2D scissor = {};
    scissor.extent = swapchainExtent;
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _compositePipelineLayout, 0, 1, &_compositeDescSet, 0, nullptr);
    // v2 Phase 2A.3: push-constant layout is now { float bloomIntensity; float exposure;
    // uint hoverHash; uint hoverEnable; } — bit-pattern-packed into the same 16 bytes via
    // a uint32 alias of the trailing two slots. Pack as raw uint32 array to side-step
    // float reinterpretation.
    uint32_t compositePC[4];
    float bloomIntensity = _bloomSettings.enabled ? _bloomSettings.intensity : 0.0f;
    memcpy(&compositePC[0], &bloomIntensity, 4);
    memcpy(&compositePC[1], &_exposure, 4);
    compositePC[2] = _hoverHash;
    compositePC[3] = _hoverEnable;
    vkCmdPushConstants(cmd, _compositePipelineLayout,
                       VK_SHADER_STAGE_FRAGMENT_BIT, 0, 16, compositePC);
    vkCmdDraw(cmd, 3, 1, 0, 0);
}

void PostProcessing::recordFxaa(VkCommandBuffer cmd, VkExtent2D swapchainExtent) {
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _fxaaPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(swapchainExtent.width);
    viewport.height = static_cast<float>(swapchainExtent.height);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);
    VkRect2D scissor = {};
    scissor.extent = swapchainExtent;
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _fxaaPipelineLayout, 0, 1, &_fxaaDescSet, 0, nullptr);
    // Push constants: { vec2 rcpFrame; float subpix; float edgeThreshold; }
    //   rcpFrame      = 1/extent (texel size for neighbour fetches / edge walk)
    //   subpix        = sub-pixel aliasing removal; higher = SOFTER (0..1)
    //   edgeThreshold = relative luma threshold; LOWER = more edges caught = softer
    // Env-tunable for live dial-in WITHOUT a rebuild (yeuph asked for "a little softer"):
    //   OPENGIRL_FXAA_SUBPIX (default 1.00 = max sub-pixel softening)
    //   OPENGIRL_FXAA_EDGE   (default 0.083 = catches more edges than the 0.125 Lottes default)
    static float s_subpix = -1.0f, s_edge = -1.0f;
    if (s_subpix < 0.0f) {
        const char* sp = og_getenv("OPENGIRL_FXAA_SUBPIX");
        s_subpix = (sp && sp[0]) ? static_cast<float>(atof(sp)) : 1.00f;
        if (s_subpix < 0.0f) s_subpix = 0.0f;
        if (s_subpix > 1.0f) s_subpix = 1.0f;
        const char* eg = og_getenv("OPENGIRL_FXAA_EDGE");
        s_edge = (eg && eg[0]) ? static_cast<float>(atof(eg)) : 0.083f;
        if (s_edge < 0.01f) s_edge = 0.01f;
        if (s_edge > 0.50f) s_edge = 0.50f;
        fprintf(stdout, "FXAA tuning: subpix=%.3f edge=%.3f\n", s_subpix, s_edge);
    }
    float fxaaPC[4] = {
        1.0f / static_cast<float>(swapchainExtent.width),
        1.0f / static_cast<float>(swapchainExtent.height),
        s_subpix,
        s_edge,
    };
    vkCmdPushConstants(cmd, _fxaaPipelineLayout,
                       VK_SHADER_STAGE_FRAGMENT_BIT, 0, 16, fxaaPC);
    vkCmdDraw(cmd, 3, 1, 0, 0);
}

void PostProcessing::setMeshHashView(VkImageView meshHashView) {
    // v2 Phase 2A.3: rebind composite-pass binding 2 to the live R32_UINT mesh-hash
    // attachment. Called once after init + after every recreateOnResize (the underlying
    // image gets destroyed/recreated on swapchain resize).
    _meshHashView = meshHashView;

    if (_compositeDescSet == VK_NULL_HANDLE || _meshHashSampler == VK_NULL_HANDLE) {
        // Descriptor set not yet allocated; updateDescriptors will pick this up later.
        return;
    }

    VkDescriptorImageInfo imgInfo = {};
    imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imgInfo.imageView = meshHashView;
    imgInfo.sampler = _meshHashSampler;

    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = _compositeDescSet;
    write.dstBinding = 2;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = 1;
    write.pImageInfo = &imgInfo;
    JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
}

void PostProcessing::setMeshHashViewPrev(VkImageView meshHashViewPrev) {
    // F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): rebind composite-pass
    // binding 4 to the prev-frame mesh-hash mirror. Same recreate-on-resize semantics
    // as setMeshHashView. Re-uses _meshHashSampler (NEAREST R32_UINT).
    _meshHashViewPrev = meshHashViewPrev;

    if (_compositeDescSet == VK_NULL_HANDLE || _meshHashSampler == VK_NULL_HANDLE) {
        return;
    }

    VkDescriptorImageInfo imgInfo = {};
    imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imgInfo.imageView = meshHashViewPrev;
    imgInfo.sampler = _meshHashSampler;

    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = _compositeDescSet;
    write.dstBinding = 4;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = 1;
    write.pImageInfo = &imgInfo;
    JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
}

void PostProcessing::setBloomSourceView(VkImageView emissiveView) {
    // S48: Rebind bloom extraction to read emissive G-buffer instead of HDR scene.
    // Only emissive/glow objects contribute to bloom — regular lit surfaces don't.
    VkDescriptorImageInfo imgInfo = {};
    imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imgInfo.imageView = emissiveView;
    imgInfo.sampler = _bloomSampler;

    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = _bloomExtractDescSet;
    write.dstBinding = 0;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = 1;
    write.pImageInfo = &imgInfo;
    JR_vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
}
