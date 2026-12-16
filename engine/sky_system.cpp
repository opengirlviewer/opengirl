#include "sky_system.h"

#include <cstdio>
#include <cstring>
#include <vector>

// ======================================================================
// SkySystem -- Procedural atmosphere with Rayleigh/Mie scattering
//
// Draws a fullscreen triangle with the sky fragment shader that
// reads EEP sky parameters from the scene UBO (skyParam0..skyParam8).
// The vertex shader generates clip-space positions with depth = 0.0
// (reversed-Z far plane) so sky only fills uncovered pixels.
// ======================================================================

void SkySystem::init(VulkanContext* ctx, VkRenderPass renderPass,
                     VkDescriptorSetLayout sceneDescSetLayout) {
    _ctx = ctx;
    _renderPass = renderPass;
    _sceneDescSetLayout = sceneDescSetLayout;
    initPipeline();
    fprintf(stdout, "SkySystem initialized (procedural atmosphere)\n");
}

void SkySystem::cleanup() {
    if (_pipeline != VK_NULL_HANDLE) {
        vkDestroyPipeline(_ctx->device, _pipeline, nullptr);
        _pipeline = VK_NULL_HANDLE;
    }
    if (_celestialPipeline != VK_NULL_HANDLE) {
        vkDestroyPipeline(_ctx->device, _celestialPipeline, nullptr);
        _celestialPipeline = VK_NULL_HANDLE;
    }
    if (_pipelineLayout != VK_NULL_HANDLE) {
        vkDestroyPipelineLayout(_ctx->device, _pipelineLayout, nullptr);
        _pipelineLayout = VK_NULL_HANDLE;
    }
}

void SkySystem::recreateOnResize(VkRenderPass renderPass) {
    _renderPass = renderPass;
    if (_pipeline != VK_NULL_HANDLE) {
        vkDestroyPipeline(_ctx->device, _pipeline, nullptr);
        _pipeline = VK_NULL_HANDLE;
    }
    if (_celestialPipeline != VK_NULL_HANDLE) {
        vkDestroyPipeline(_ctx->device, _celestialPipeline, nullptr);
        _celestialPipeline = VK_NULL_HANDLE;
    }
    initPipeline();
}

void SkySystem::record(VkCommandBuffer cmd, VkDescriptorSet sceneDescSet,
                       VkExtent2D extent, bool celestialEnvironment) {
    // PIN_ENGINE: this is a per-frame command-recording choice over POD state.
    // Specialization removes the parcel celestial branch from the ordinary sky
    // pipeline instead of paying a uniform branch over every sky pixel.
    VkPipeline selectedPipeline = celestialEnvironment
        ? _celestialPipeline : _pipeline;
    if (selectedPipeline == VK_NULL_HANDLE) return;

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, selectedPipeline);
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _pipelineLayout, 0, 1, &sceneDescSet, 0, nullptr);

    // Set viewport + scissor dynamically
    VkViewport vp = {};
    vp.x = 0.0f;
    vp.y = 0.0f;
    vp.width = static_cast<float>(extent.width);
    vp.height = static_cast<float>(extent.height);
    vp.minDepth = 0.0f;
    vp.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &vp);

    VkRect2D scissor = {};
    scissor.offset = {0, 0};
    scissor.extent = extent;
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    // Draw fullscreen triangle (3 vertices, no vertex buffer)
    vkCmdDraw(cmd, 3, 1, 0, 0);
}

void SkySystem::initPipeline() {
    // --- Pipeline layout: scene descriptor set + push constants ---
    VkPushConstantRange pushRange = {};
    pushRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
    pushRange.offset = 0;
    pushRange.size = sizeof(SkyPushConstants);

    VkPipelineLayoutCreateInfo layoutInfo = {};
    layoutInfo.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    layoutInfo.setLayoutCount = 1;
    layoutInfo.pSetLayouts = &_sceneDescSetLayout;
    layoutInfo.pushConstantRangeCount = 1;
    layoutInfo.pPushConstantRanges = &pushRange;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &layoutInfo, nullptr, &_pipelineLayout));

    // --- Shader modules ---
    auto vertCode = _ctx->loadShaderFile("shaders/sky.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/sky.frag.spv");

    // If shaders not compiled yet, skip pipeline creation (build-time only)
    if (vertCode.empty() || fragCode.empty()) {
        fprintf(stderr, "SkySystem: shader SPV files not found, pipeline deferred\n");
        return;
    }

    VkShaderModule vertModule = _ctx->createShaderModule(vertCode);
    VkShaderModule fragModule = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertModule;
    stages[0].pName = "main";
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragModule;
    stages[1].pName = "main";

    // --- Vertex input: none (fullscreen triangle generated in shader) ---
    VkPipelineVertexInputStateCreateInfo vertexInput = {};
    vertexInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

    VkPipelineInputAssemblyStateCreateInfo inputAssembly = {};
    inputAssembly.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    inputAssembly.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    // --- Dynamic viewport + scissor ---
    VkDynamicState dynStates[] = { VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR };
    VkPipelineDynamicStateCreateInfo dynamicState = {};
    dynamicState.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dynamicState.dynamicStateCount = 2;
    dynamicState.pDynamicStates = dynStates;

    VkPipelineViewportStateCreateInfo viewportState = {};
    viewportState.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    viewportState.viewportCount = 1;
    viewportState.scissorCount = 1;

    // --- Rasterizer: back-face culling disabled for fullscreen tri ---
    VkPipelineRasterizationStateCreateInfo rasterizer = {};
    rasterizer.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rasterizer.polygonMode = VK_POLYGON_MODE_FILL;
    rasterizer.lineWidth = 1.0f;
    rasterizer.cullMode = VK_CULL_MODE_NONE;
    rasterizer.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;

    // --- Multisampling: off ---
    VkPipelineMultisampleStateCreateInfo multisample = {};
    multisample.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    multisample.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    // --- Depth: no write, test GREATER_OR_EQUAL so sky at depth 0.0 only fills
    //     pixels where depth buffer is still 0.0 (cleared far plane, no geometry) ---
    VkPipelineDepthStencilStateCreateInfo depthStencil = {};
    depthStencil.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    depthStencil.depthTestEnable = VK_TRUE;
    depthStencil.depthWriteEnable = VK_FALSE;
    // Reversed-Z: geometry depth > 0.0 (closer), cleared depth = 0.0 (far).
    // Sky at 0.0 passes GREATER_OR_EQUAL only where buffer is 0.0 (no geometry).
    depthStencil.depthCompareOp = VK_COMPARE_OP_GREATER_OR_EQUAL;

    // --- Color blending: opaque write ---
    VkPipelineColorBlendAttachmentState colorBlendAtt = {};
    colorBlendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT
                                 | VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    colorBlendAtt.blendEnable = VK_FALSE;

    VkPipelineColorBlendStateCreateInfo colorBlend = {};
    colorBlend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    colorBlend.attachmentCount = 1;
    colorBlend.pAttachments = &colorBlendAtt;

    // --- Graphics pipeline ---
    VkGraphicsPipelineCreateInfo pipeInfo = {};
    pipeInfo.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pipeInfo.stageCount = 2;
    pipeInfo.pStages = stages;
    pipeInfo.pVertexInputState = &vertexInput;
    pipeInfo.pInputAssemblyState = &inputAssembly;
    pipeInfo.pViewportState = &viewportState;
    pipeInfo.pRasterizationState = &rasterizer;
    pipeInfo.pMultisampleState = &multisample;
    pipeInfo.pDepthStencilState = &depthStencil;
    pipeInfo.pColorBlendState = &colorBlend;
    pipeInfo.pDynamicState = &dynamicState;
    pipeInfo.layout = _pipelineLayout;
    pipeInfo.renderPass = _renderPass;
    pipeInfo.subpass = 0;

    VkSpecializationMapEntry celestialEntry = {};
    celestialEntry.constantID = 0;
    celestialEntry.offset = 0;
    celestialEntry.size = sizeof(uint32_t);
    uint32_t celestialEnabled = 0;
    VkSpecializationInfo celestialSpec = {};
    celestialSpec.mapEntryCount = 1;
    celestialSpec.pMapEntries = &celestialEntry;
    celestialSpec.dataSize = sizeof(celestialEnabled);
    celestialSpec.pData = &celestialEnabled;
    stages[1].pSpecializationInfo = &celestialSpec;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE,
                                       1, &pipeInfo, nullptr, &_pipeline));
    celestialEnabled = 1;
    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE,
                                       1, &pipeInfo, nullptr, &_celestialPipeline));

    vkDestroyShaderModule(_ctx->device, vertModule, nullptr);
    vkDestroyShaderModule(_ctx->device, fragModule, nullptr);

    fprintf(stdout, "SkySystem: default and parcel-celestial pipelines created\n");
}
