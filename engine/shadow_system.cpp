#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "skin_combined.h"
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
#include "tests/material_oracle/j7_shader.h"
#define vkCreateGraphicsPipelines jr::inputCreatePipelines
#define vkDestroyPipeline jr::inputDestroyPipeline
#endif
#include "skin_pos16_pipeline.h"
#include "skin_vertex_gpu_input.h"
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "shadow_system.h"
#include "renderer_types.h"

#include <cstdio>
#include <cstdlib>   // OPENGIRL_GPU_SKIN_SPLIT: std::getenv for the spec-constant value
#include <atomic>    // SHADOW-QUALITY SLIDER: runtime-mutable shadow map tier

// OPENGIRL_GPU_SKIN_SPLIT: spec-constant value for the skinned SHADOW pipeline — must
// match deferred_renderer.cpp + vk_engine.cpp so the shadow silhouette skins exactly
// like the gbuffer/forward passes (else detached/desynced shadows when split is ON).
static const uint32_t kGpuSkinSplitSpecShadow = []{
    const char* e = og_getenv("OPENGIRL_GPU_SKIN_SPLIT");
    return (e && e[0] == '0') ? 0u : 1u;   /* DEFAULT ON (2026-06-20 yeuph flip: +23%); opt-out =0. Must match deferred_renderer + vk_engine. */
}();

// S2 SHADOW-RES (2026-08-01): resolve the tier once. See shadow_system.h for the
// texel-density / cost table. Unknown or non-tier values fall back to the default
// LOUDLY rather than silently accepting an arbitrary size — an off-tier value like
// 1500 would still allocate fine, so a silent accept would be an invisible footgun.
// SHADOW-QUALITY SLIDER (2026-08-04): the tier is now a mutable slot rather than a
// resolve-once constant, so the graphics panel can re-tier at runtime. The env var
// still SEEDS it (evaluated exactly once, on first read), which is what keeps a
// no-GUI-interaction launch bit-identical to the pre-slider behaviour.
//
// Note the deliberate asymmetry: the ENV path accepts only 1024|2048|4096 — the
// three sizes Vulkan guarantees on any conformant device, so it needs no limits
// query and cannot fail at an awkward moment. The GUI path may additionally request
// 8192, but only through VulkanEngine::setShadowQuality(), which clamps against the
// real maxImageDimension2D / maxFramebufferWidth|Height first.
static std::atomic<uint32_t>& shadowSizeSlot() {
    static std::atomic<uint32_t> s_size{[]() -> uint32_t {
        const uint32_t kDefault = 2048;
        const char* e = og_getenv("OPENGIRL_SHADOW_RES");
        if (!e || !e[0]) return kDefault;
        const long v = std::strtol(e, nullptr, 10);
        if (v == 1024 || v == 2048 || v == 4096) return static_cast<uint32_t>(v);
        fprintf(stderr, "[SHADOW-RES] OPENGIRL_SHADOW_RES=\"%s\" is not a tier "
                        "(allowed: 1024|2048|4096) — using default %u\n", e, kDefault);
        return kDefault;
    }()};
    return s_size;
}

uint32_t opengirlShadowMapSize() {
    return shadowSizeSlot().load(std::memory_order_relaxed);
}

bool opengirlSetShadowMapSize(uint32_t newSize) {
    if (newSize != 1024 && newSize != 2048 && newSize != 4096 && newSize != 8192) {
        fprintf(stderr, "[SHADOW-RES] rejected off-tier request %u "
                        "(allowed: 1024|2048|4096|8192)\n", newSize);
        return false;
    }
    auto& slot = shadowSizeSlot();
    const uint32_t prev = slot.exchange(newSize, std::memory_order_relaxed);
    return prev != newSize;   // false => no-op, caller can skip the recreate entirely
}

// CLIFF-HEADROOM (2026-08-04, cliffroom arc): the shadow map's STENCIL HALF is dead
// weight. `_ctx->depthFormat` is D32_SFLOAT_S8_UINT — "stencil-capable for mesh
// clipping" (vk_context.h:306) — which is what the SWAPCHAIN depth buffer needs, but
// the shadow map is depth-ONLY on every one of its three surfaces:
//   * the view is created with VK_IMAGE_ASPECT_DEPTH_BIT (initResources below),
//   * the render pass sets stencilLoadOp/stencilStoreOp = DONT_CARE (initRenderPass),
//   * all three shadow pipelines leave stencilTestEnable at its VK_FALSE default
//     (initPipeline's single shared `ds` — depthTest/depthWrite/compareOp only).
// So the stencil plane is allocated, never written and never read. At the default
// 2048 tier that is 16MB of a 6GB card held for nothing (D32_S8 bills 8 B/px on this
// driver — the [VRAM-LEDGER] residual audit measured the row at 32.0MB).
//
// DEPTH PRECISION IS UNCHANGED: both formats carry a 32-bit float depth plane, so the
// rendered shadow is bit-identical, not "close enough". The only thing that goes away
// is the untouched stencil plane.
//
// FLEET-PORTABLE BY QUERY, not by assumption. This engine runs on a 6GB 2060 here and
// on integrated GPUs elsewhere, so the swap is CONDITIONAL on the physical device
// actually advertising every feature this image uses in optimal tiling:
//   DEPTH_STENCIL_ATTACHMENT (it is a render target),
//   SAMPLED_IMAGE           (lighting.frag/forward.frag sample it),
//   SAMPLED_IMAGE_FILTER_LINEAR (the PCF sampler below is VK_FILTER_LINEAR — the one
//     feature Vulkan does NOT mandate for depth formats).
// If any is missing we keep `_ctx->depthFormat` and print WHY. Resolved once; the
// chosen format is then used consistently by the image, the view, the render-pass
// attachment and the render-graph import (vk_engine.cpp), so no site can disagree
// about the aspect mask.
VkFormat opengirlShadowDepthFormat(VulkanContext* ctx) {
    static VkFormat s_fmt = VK_FORMAT_UNDEFINED;
    if (s_fmt != VK_FORMAT_UNDEFINED) return s_fmt;

    const VkFormatFeatureFlags need =
        VK_FORMAT_FEATURE_DEPTH_STENCIL_ATTACHMENT_BIT |
        VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT |
        VK_FORMAT_FEATURE_SAMPLED_IMAGE_FILTER_LINEAR_BIT;

    VkFormatProperties fp = {};
    vkGetPhysicalDeviceFormatProperties(ctx->physicalDevice, VK_FORMAT_D32_SFLOAT, &fp);
    const bool ok = ((fp.optimalTilingFeatures & need) == need);

    s_fmt = ok ? VK_FORMAT_D32_SFLOAT : ctx->depthFormat;
    const uint32_t sz = opengirlShadowMapSize();
    if (ok) {
        fprintf(stdout, "[SHADOW-FMT] D32_SFLOAT (depth-only) — stencil plane dropped; "
                        "%ux%u costs %.1fMB instead of %.1fMB\n",
                sz, sz, (double)sz * sz * 4.0 / (1024.0 * 1024.0),
                        (double)sz * sz * 8.0 / (1024.0 * 1024.0));
    } else {
        fprintf(stderr, "[SHADOW-FMT] D32_SFLOAT lacks required optimalTilingFeatures "
                        "(have 0x%08x, need 0x%08x) — keeping the stencil-capable depth "
                        "format; the 16MB stencil reclaim does NOT apply on this device\n",
                (unsigned)fp.optimalTilingFeatures, (unsigned)need);
    }
    return s_fmt;
}

void ShadowSystem::init(VulkanContext* ctx, VkDescriptorSetLayout sceneDescSetLayout,
                        VkDescriptorSetLayout materialDescSetLayout) {
    _ctx = ctx;
    initResources();
    initRenderPass();
    initFramebuffer();
    initPipeline(sceneDescSetLayout, materialDescSetLayout);
}

void ShadowSystem::initResources() {
    const uint32_t sz = mapSize();
    // CLIFF-HEADROOM: depth-only when the device supports it (see opengirlShadowDepthFormat).
    _depthFormat = opengirlShadowDepthFormat(_ctx);
    _ctx->createImage(sz, sz, _depthFormat,
                VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT
#ifdef MATERIAL_ORACLE_DEPTH
                | VK_IMAGE_USAGE_TRANSFER_SRC_BIT
#endif
                ,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _shadowImage, _shadowMemory);
    _shadowView = _ctx->createImageView(_shadowImage, _depthFormat, VK_IMAGE_ASPECT_DEPTH_BIT);

    VkSamplerCreateInfo sampCI = {};
    sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    sampCI.magFilter = VK_FILTER_LINEAR;
    sampCI.minFilter = VK_FILTER_LINEAR;
    sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_BORDER;
    sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_BORDER;
    sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_BORDER;
    sampCI.borderColor = VK_BORDER_COLOR_FLOAT_OPAQUE_WHITE;
    sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
    VK_CHECK(vkCreateSampler(_ctx->device, &sampCI, nullptr, &_shadowSampler));

    // S2: log the tier + the derived ground texel density (frustum is +/-48m per side)
    // so a launch log alone answers "which tier am I actually running".
    fprintf(stdout, "[SHADOW-RES] Shadow map created: %ux%u (%.2f cm/texel over the 96m "
                    "ortho frustum; default 2048, OPENGIRL_SHADOW_RES=1024|2048|4096)\n",
            sz, sz, (96.0f / static_cast<float>(sz)) * 100.0f);
}

void ShadowSystem::initRenderPass() {
    VkAttachmentDescription depthAtt = {};
    // CLIFF-HEADROOM: must match the image the framebuffer binds, not the swapchain's.
    depthAtt.format = _depthFormat;
    depthAtt.samples = VK_SAMPLE_COUNT_1_BIT;
    depthAtt.loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
    depthAtt.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    depthAtt.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    depthAtt.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    depthAtt.initialLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
    depthAtt.finalLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;

    VkAttachmentReference depthRef = {0, VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL};

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 0;
    subpass.pDepthStencilAttachment = &depthRef;

    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
    dep.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
    dep.dstStageMask = VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
    dep.dstAccessMask = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;

    VkRenderPassCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    ci.attachmentCount = 1;
    ci.pAttachments = &depthAtt;
    ci.subpassCount = 1;
    ci.pSubpasses = &subpass;
    ci.dependencyCount = 1;
    ci.pDependencies = &dep;

    VK_CHECK(JR_vkCreateRenderPass(_ctx->device, &ci, nullptr, &_shadowRenderPass));
}

void ShadowSystem::initFramebuffer() {
    VkFramebufferCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
    ci.renderPass = _shadowRenderPass;
    ci.attachmentCount = 1;
    ci.pAttachments = &_shadowView;
    ci.width = mapSize();
    ci.height = mapSize();
    ci.layers = 1;
    VK_CHECK(JR_vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_shadowFramebuffer));
}

void ShadowSystem::initPipeline(VkDescriptorSetLayout sceneDescSetLayout,
                                VkDescriptorSetLayout materialDescSetLayout) {
    auto vertCode = _ctx->loadShaderFile("shaders/shadow.vert.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);

    VkPipelineShaderStageCreateInfo stage = {};
    stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stage.stage = VK_SHADER_STAGE_VERTEX_BIT;
    stage.module = vertMod;
    stage.pName = "main";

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
    attrs[4].location = 4;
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
    // BACKCULL: this `rast` is SHARED by all three shadow pipelines created below
    // (static, skinned, alpha) because `pci.pRasterizationState` aliases it. The
    // STATIC shadow pipeline keeps NONE — it carries the same mixed-provenance
    // geometry as the static G-buffer. Only the skinned block below overrides it,
    // and the alpha block restores it. Do not hoist that override up here.
    rast.cullMode = VK_CULL_MODE_NONE;
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;
    rast.depthBiasEnable = VK_TRUE;
    rast.depthBiasConstantFactor = -1.25f;
    rast.depthBiasSlopeFactor = -1.5f;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_TRUE;
    ds.depthWriteEnable = VK_TRUE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER;

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 0;

    VkDynamicState dynStates[] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
    VkPipelineDynamicStateCreateInfo dyn = {};
    dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dyn.dynamicStateCount = 2;
    dyn.pDynamicStates = dynStates;

    // P4: Push constants removed — model matrix now in Transform SSBO (binding 6)
    VkPipelineLayoutCreateInfo layoutCI = {};
    layoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    layoutCI.setLayoutCount = 1;
    layoutCI.pSetLayouts = &sceneDescSetLayout;
    VkPushConstantRange vpPush{VK_SHADER_STAGE_VERTEX_BIT,0,sizeof(float)*16};
    layoutCI.pushConstantRangeCount = 1;
    layoutCI.pPushConstantRanges = &vpPush;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &layoutCI, nullptr, &_shadowPipelineLayout));

    VkGraphicsPipelineCreateInfo pci = {};
    pci.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pci.stageCount = 1;
    pci.pStages = &stage;
    pci.pVertexInputState = &vertInput;
    pci.pInputAssemblyState = &ia;
    pci.pViewportState = &vp;
    pci.pRasterizationState = &rast;
    pci.pMultisampleState = &ms;
    pci.pDepthStencilState = &ds;
    pci.pColorBlendState = &blend;
    pci.pDynamicState = &dyn;
    pci.layout = _shadowPipelineLayout;
    pci.renderPass = _shadowRenderPass;
    pci.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_shadowPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    fprintf(stdout, "Shadow pipeline created.\n");

    // P5b: Skinned shadow pipeline
    auto skinnedVertCode = _ctx->loadShaderFile(skinnedVertSpv("skinned_shadow").c_str());
    VkShaderModule skinnedVertMod = _ctx->createShaderModule(skinnedVertCode);

    stage.module = skinnedVertMod;
    // OPENGIRL_GPU_SKIN_SPLIT: gate the skinned shadow VERTEX stage via spec constant
    // id 0. `stage` is reused from the (already-created) non-skinned shadow pipeline,
    // whose shadow.vert does not declare USE_SPLIT — setting it here affects only the
    // skinned shadow pipeline created below. Structs live until vkCreateGraphicsPipelines.
    const uint32_t skinSpec[4] = {kGpuSkinSplitSpecShadow, skinCombinedEnabled() ? 1u : 0u, skinCombinedOracle() ? 1u : 0u, skinPos16Oracle() ? 1u : 0u};
    const VkSpecializationMapEntry skinEntries[4] = {{0,0,4}, {1,4,4}, {2,8,4}, {3,12,4}};
    VkSpecializationInfo shadowSplitInfo{}; shadowSplitInfo.mapEntryCount = 4; shadowSplitInfo.pMapEntries = skinEntries;
    shadowSplitInfo.dataSize = sizeof(skinSpec); shadowSplitInfo.pData = skinSpec;
    stage.pSpecializationInfo = &shadowSplitInfo;

    // VQUANT: the one skinned vertex-input description (skin_vertex_gpu_input.h).
    VkVertexInputAttributeDescription skinnedAttrs[7] = {};
    skinnedVertexInput(binding, skinnedAttrs);

    vertInput.vertexAttributeDescriptionCount = 7;
    vertInput.pVertexAttributeDescriptions = skinnedAttrs;

    // Skinned shadow layout — no push constants (jointOffset moved to SSBO binding 8)
    VkPipelineLayoutCreateInfo skinnedLayoutCI = {};
    skinnedLayoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    skinnedLayoutCI.setLayoutCount = 1;
    skinnedLayoutCI.pSetLayouts = &sceneDescSetLayout;
    skinnedLayoutCI.pushConstantRangeCount = 1;
    skinnedLayoutCI.pPushConstantRanges = &vpPush;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &skinnedLayoutCI, nullptr, &_skinnedShadowPipelineLayout));

    pci.layout = _skinnedShadowPipelineLayout;

    // BACKCULL (2026-07-31): the skinned shadow pipeline draws EXACTLY the geometry
    // the skinned G-buffer draws — `_skinnedShadowBatches` is copied from
    // `_skinnedOpaqueBatches` (vk_engine.cpp:3777/3788) with the material dropped.
    // Same single rigged-mesh provenance, so the same cull decision applies.
    //
    // frontFace stays CLOCKWISE here, deliberately OPPOSITE the skinned G-buffer's
    // CCW: this pass projects through `mat4Ortho` (no Y-flip) while the G-buffer
    // projects through `mat4Perspective` (Y-flip, math_types.h:126). The flip
    // reverses projected orientation, so identical source geometry must be declared
    // with opposite winding in the two passes.
    //
    // This is the SAFER of the two passes by construction. The map is depth-only
    // with reversed-Z GREATER, so for a closed mesh the light-facing face already
    // wins the depth test and the back face contributes nothing — culling it is
    // output-identical, pure saved raster. The only geometry whose output changes
    // is a surface the light sees only from behind, which loses its shadow. Worst
    // case is a missing or thinner shadow; this pass cannot punch a hole in a body.
    rast.cullMode = opengirlSkinnedCullMode();

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_skinnedShadowPipeline));
    createSkinPos16Pipeline(_ctx,pci,stage,binding,skinnedAttrs,"shaders/skinned_shadow_pos16.vert.spv",_skinnedShadowPipeline16);
    createSkinVqRefPipeline(_ctx,pci,stage,binding,skinnedAttrs,"shaders/skinned_shadow.vert.spv",_skinnedShadowPipelineRef);

    vkDestroyShaderModule(_ctx->device, skinnedVertMod, nullptr);
    fprintf(stdout, "Skinned shadow pipeline created.\n");
    fprintf(stdout, "[BACKCULL] skinned shadow cullMode=%s frontFace=CW "
                    "(default ON; OPENGIRL_BACKFACE_CULL=0 to disable, =2 for the inverted arm)\n",
            opengirlSkinnedCullModeName());

    // FOLIAGE-ALPHA shadow v2 (2026-07-05): alpha-tested shadow pipeline for the
    // transparent pool. Same fixed state as the static shadow pipeline (depth bias,
    // GREATER, cull NONE, depth-only), but with a fragment stage that samples the
    // material's albedo alpha (set 1) and discards < 0.5 — LL parity: blended
    // foliage casts leaf-shaped shadows instead of none.
    auto alphaVertCode = _ctx->loadShaderFile("shaders/shadow_alpha.vert.spv");
    auto alphaFragCode = _ctx->loadShaderFile("shaders/shadow_alpha.frag.spv");
    VkShaderModule alphaVertMod = _ctx->createShaderModule(alphaVertCode);
    VkShaderModule alphaFragMod = _ctx->createShaderModule(alphaFragCode);

    VkPipelineShaderStageCreateInfo alphaStages[2] = {};
    alphaStages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    alphaStages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    alphaStages[0].module = alphaVertMod;
    alphaStages[0].pName = "main";
    alphaStages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    alphaStages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    alphaStages[1].module = alphaFragMod;
    alphaStages[1].pName = "main";

    // Restore the PBRVertex input layout (the skinned block above rebound these).
    binding.stride = sizeof(PBRVertex);
    vertInput.vertexAttributeDescriptionCount = 5;
    vertInput.pVertexAttributeDescriptions = attrs;

    // BACKCULL: restore NONE — the alpha shadow pipeline feeds `_transparentBatches`,
    // the STATIC foliage pool (vk_engine.cpp:5824). Leaves/flags/fronds are
    // legitimately two-sided and this pass exists so they cast leaf-shaped shadows.
    rast.cullMode = VK_CULL_MODE_NONE;

    VkDescriptorSetLayout alphaSetLayouts[] = { sceneDescSetLayout, materialDescSetLayout };
    VkPipelineLayoutCreateInfo alphaLayoutCI = {};
    alphaLayoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    alphaLayoutCI.setLayoutCount = 2;
    alphaLayoutCI.pSetLayouts = alphaSetLayouts;
    alphaLayoutCI.pushConstantRangeCount = 1;
    alphaLayoutCI.pPushConstantRanges = &vpPush;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &alphaLayoutCI, nullptr, &_shadowAlphaPipelineLayout));

    pci.stageCount = 2;
    pci.pStages = alphaStages;
    pci.layout = _shadowAlphaPipelineLayout;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &_shadowAlphaPipeline));
#ifdef JOINT_NATIVE_RECORDER
    jr::j7ShadowCreated(_shadowAlphaPipeline,pci,alphaVertMod,alphaVertCode.data(),alphaVertCode.size(),
        alphaFragMod,alphaFragCode.data(),alphaFragCode.size());
#endif

    vkDestroyShaderModule(_ctx->device, alphaVertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, alphaFragMod, nullptr);
    fprintf(stdout, "Alpha-tested shadow pipeline created.\n");
}

// SHADOW-QUALITY SLIDER (2026-08-04): live re-tier. See the header for why the
// render pass and the three pipelines survive untouched.
//
// Destruction order mirrors cleanup(): framebuffer first (it references the view),
// then view, then image+memory, then sampler. Recreation then goes through the exact
// same initResources()/initFramebuffer() the constructor path uses, so there is one
// creation code path and no chance of the two drifting apart — and initResources()'s
// [SHADOW-RES] log line fires again, so the log records every live tier change.
void ShadowSystem::recreateOnResize() {
    if (!_ctx) return;

    if (_shadowFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _shadowFramebuffer, nullptr);
    _shadowFramebuffer = VK_NULL_HANDLE;

    if (_shadowView != VK_NULL_HANDLE)
        JR_vkDestroyImageView(_ctx->device, _shadowView, nullptr);
    if (_shadowImage != VK_NULL_HANDLE) {
        JR_vkDestroyImage(_ctx->device, _shadowImage, nullptr);
        vkFreeMemory(_ctx->device, _shadowMemory, nullptr);
    }
    _shadowView = VK_NULL_HANDLE;
    _shadowImage = VK_NULL_HANDLE;
    _shadowMemory = VK_NULL_HANDLE;

    if (_shadowSampler != VK_NULL_HANDLE)
        vkDestroySampler(_ctx->device, _shadowSampler, nullptr);
    _shadowSampler = VK_NULL_HANDLE;

    initResources();
    initFramebuffer();
}

void ShadowSystem::cleanup() {
    if (!_ctx) return;

    if (_shadowSampler != VK_NULL_HANDLE)
        vkDestroySampler(_ctx->device, _shadowSampler, nullptr);
    _shadowSampler = VK_NULL_HANDLE;

    if (_shadowView != VK_NULL_HANDLE)
        JR_vkDestroyImageView(_ctx->device, _shadowView, nullptr);
    if (_shadowImage != VK_NULL_HANDLE) {
        JR_vkDestroyImage(_ctx->device, _shadowImage, nullptr);
        vkFreeMemory(_ctx->device, _shadowMemory, nullptr);
    }
    _shadowView = VK_NULL_HANDLE;
    _shadowImage = VK_NULL_HANDLE;
    _shadowMemory = VK_NULL_HANDLE;

    if (_shadowFramebuffer != VK_NULL_HANDLE)
        JR_vkDestroyFramebuffer(_ctx->device, _shadowFramebuffer, nullptr);
    _shadowFramebuffer = VK_NULL_HANDLE;

    if (_shadowRenderPass != VK_NULL_HANDLE)
        JR_vkDestroyRenderPass(_ctx->device, _shadowRenderPass, nullptr);
    _shadowRenderPass = VK_NULL_HANDLE;

    if (_shadowPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _shadowPipeline, nullptr);
    _shadowPipeline = VK_NULL_HANDLE;

    if (_shadowPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _shadowPipelineLayout, nullptr);
    _shadowPipelineLayout = VK_NULL_HANDLE;

    // P5b: Skinned shadow
    if (_skinnedShadowPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _skinnedShadowPipeline, nullptr);
    if(_skinnedShadowPipeline16) vkDestroyPipeline(_ctx->device,_skinnedShadowPipeline16,nullptr);
    if(_skinnedShadowPipelineRef) { vkDestroyPipeline(_ctx->device,_skinnedShadowPipelineRef,nullptr); _skinnedShadowPipelineRef = VK_NULL_HANDLE; }
    _skinnedShadowPipeline = VK_NULL_HANDLE;

    if (_skinnedShadowPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _skinnedShadowPipelineLayout, nullptr);
    _skinnedShadowPipelineLayout = VK_NULL_HANDLE;

    // FOLIAGE-ALPHA shadow v2
    if (_shadowAlphaPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _shadowAlphaPipeline, nullptr);
    _shadowAlphaPipeline = VK_NULL_HANDLE;

    if (_shadowAlphaPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _shadowAlphaPipelineLayout, nullptr);
    _shadowAlphaPipelineLayout = VK_NULL_HANDLE;
}
