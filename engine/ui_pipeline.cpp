#include "ui_pipeline.h"

#include <cstdio>
#include <cstring>

// ======================================================================
// UIPipelineManager implementation
// ======================================================================

void UIPipelineManager::init(VulkanContext* ctx, VkRenderPass renderPass, uint32_t subpass) {
    m_ctx = ctx;
    m_renderPass = renderPass;
    m_subpass = subpass;

    // --- Load shader modules ---
    auto vertCode = m_ctx->loadShaderFile("shaders/ui.vert.spv");
    auto fragCode = m_ctx->loadShaderFile("shaders/ui.frag.spv");
    m_vertModule = m_ctx->createShaderModule(vertCode);
    m_fragModule = m_ctx->createShaderModule(fragCode);

    // --- Descriptor set layout: set 0 binding 0 = combined image sampler ---
    VkDescriptorSetLayoutBinding samplerBinding = {};
    samplerBinding.binding = 0;
    samplerBinding.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    samplerBinding.descriptorCount = 1;
    samplerBinding.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
    samplerBinding.pImmutableSamplers = nullptr;

    VkDescriptorSetLayoutCreateInfo dslCI = {};
    dslCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslCI.bindingCount = 1;
    dslCI.pBindings = &samplerBinding;
    VK_CHECK(vkCreateDescriptorSetLayout(m_ctx->device, &dslCI, nullptr, &m_descSetLayout));

    // --- Push constant range: mat4 MVP (64) + uint hasTexture (4) = 68 bytes ---
    VkPushConstantRange pushRange = {};
    pushRange.stageFlags = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT;
    pushRange.offset = 0;
    pushRange.size = sizeof(UIPushConstants);

    // --- Pipeline layout ---
    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plCI.setLayoutCount = 1;
    plCI.pSetLayouts = &m_descSetLayout;
    plCI.pushConstantRangeCount = 1;
    plCI.pPushConstantRanges = &pushRange;
    VK_CHECK(vkCreatePipelineLayout(m_ctx->device, &plCI, nullptr, &m_layout));

    fprintf(stdout, "UIPipelineManager initialized (shaders loaded, layout created).\n");
}

void UIPipelineManager::shutdown() {
    if (!m_ctx) return;

    // Destroy all cached pipelines
    for (auto& kv : m_pipelines) {
        if (kv.second != VK_NULL_HANDLE) {
            vkDestroyPipeline(m_ctx->device, kv.second, nullptr);
        }
    }
    m_pipelines.clear();

    if (m_layout != VK_NULL_HANDLE) {
        vkDestroyPipelineLayout(m_ctx->device, m_layout, nullptr);
        m_layout = VK_NULL_HANDLE;
    }

    if (m_descSetLayout != VK_NULL_HANDLE) {
        vkDestroyDescriptorSetLayout(m_ctx->device, m_descSetLayout, nullptr);
        m_descSetLayout = VK_NULL_HANDLE;
    }

    if (m_vertModule != VK_NULL_HANDLE) {
        vkDestroyShaderModule(m_ctx->device, m_vertModule, nullptr);
        m_vertModule = VK_NULL_HANDLE;
    }

    if (m_fragModule != VK_NULL_HANDLE) {
        vkDestroyShaderModule(m_ctx->device, m_fragModule, nullptr);
        m_fragModule = VK_NULL_HANDLE;
    }

    m_ctx = nullptr;
    fprintf(stdout, "UIPipelineManager shut down.\n");
}

VkPipeline UIPipelineManager::getPipeline(const UIDrawCmd& cmd) {
    uint32_t key = makeKey(cmd.blendEnabled, cmd.depthTest, cmd.topology);

    auto it = m_pipelines.find(key);
    if (it != m_pipelines.end()) {
        return it->second;
    }

    // Cache miss -- create a new pipeline variant
    VkPipeline pipeline = createPipeline(cmd.blendEnabled, cmd.depthTest, cmd.topology);
    m_pipelines[key] = pipeline;
    return pipeline;
}

uint32_t UIPipelineManager::makeKey(bool blendEnabled, bool depthTestEnabled,
                                     VkPrimitiveTopology topology) {
    // Pack into a uint32_t:
    // bits 0:     blend enabled
    // bits 1:     depth test enabled
    // bits 2-7:   topology enum (VkPrimitiveTopology fits in 6 bits)
    uint32_t key = 0;
    if (blendEnabled)    key |= (1u << 0);
    if (depthTestEnabled) key |= (1u << 1);
    key |= (static_cast<uint32_t>(topology) & 0x3Fu) << 2;
    return key;
}

VkPipeline UIPipelineManager::createPipeline(bool blendEnabled, bool depthTestEnabled,
                                              VkPrimitiveTopology topology) {
    // --- Shader stages ---
    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = m_vertModule;
    stages[0].pName = "main";
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = m_fragModule;
    stages[1].pName = "main";

    // --- Vertex input: UIVertex layout ---
    // UIVertex: float pos[3] (12B) + float color[4] (16B) + float uv[2] (8B) = 36 bytes
    VkVertexInputBindingDescription binding = {};
    binding.binding = 0;
    binding.stride = sizeof(UIVertex); // 36 bytes
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;

    VkVertexInputAttributeDescription attrs[3] = {};
    // location 0: pos (vec3, offset 0)
    attrs[0].location = 0;
    attrs[0].binding = 0;
    attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;
    attrs[0].offset = offsetof(UIVertex, pos);
    // location 1: color (vec4, offset 12)
    attrs[1].location = 1;
    attrs[1].binding = 0;
    attrs[1].format = VK_FORMAT_R32G32B32A32_SFLOAT;
    attrs[1].offset = offsetof(UIVertex, color);
    // location 2: uv (vec2, offset 28)
    attrs[2].location = 2;
    attrs[2].binding = 0;
    attrs[2].format = VK_FORMAT_R32G32_SFLOAT;
    attrs[2].offset = offsetof(UIVertex, uv);

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    vertInput.vertexBindingDescriptionCount = 1;
    vertInput.pVertexBindingDescriptions = &binding;
    vertInput.vertexAttributeDescriptionCount = 3;
    vertInput.pVertexAttributeDescriptions = attrs;

    // --- Input assembly ---
    VkPipelineInputAssemblyStateCreateInfo ia = {};
    ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    ia.topology = topology;
    ia.primitiveRestartEnable = VK_FALSE;

    // --- Viewport / scissor (dynamic) ---
    VkPipelineViewportStateCreateInfo vp = {};
    vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    vp.viewportCount = 1;
    vp.scissorCount = 1;

    // --- Rasterization ---
    VkPipelineRasterizationStateCreateInfo rast = {};
    rast.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rast.depthClampEnable = VK_FALSE;
    rast.rasterizerDiscardEnable = VK_FALSE;
    rast.polygonMode = VK_POLYGON_MODE_FILL;
    rast.lineWidth = 1.0f;
    rast.cullMode = VK_CULL_MODE_NONE; // UI never culls
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;
    rast.depthBiasEnable = VK_FALSE;

    // --- Multisample ---
    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;
    ms.sampleShadingEnable = VK_FALSE;

    // --- Depth/stencil ---
    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = depthTestEnabled ? VK_TRUE : VK_FALSE;
    ds.depthWriteEnable = depthTestEnabled ? VK_TRUE : VK_FALSE;
    ds.depthCompareOp = VK_COMPARE_OP_LESS_OR_EQUAL;
    ds.depthBoundsTestEnable = VK_FALSE;
    ds.stencilTestEnable = VK_FALSE;

    // --- Color blend ---
    VkPipelineColorBlendAttachmentState blendAtt = {};
    blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    if (blendEnabled) {
        blendAtt.blendEnable = VK_TRUE;
        // Standard alpha blending: srcColor * srcAlpha + dstColor * (1 - srcAlpha)
        // The actual blend factors per-draw are set here as default (SRC_ALPHA, ONE_MINUS_SRC_ALPHA).
        // UIDrawCmd stores per-draw blend factors, but creating a pipeline variant per
        // unique blend func pair would explode the cache. Instead, we use the most common
        // UI blend mode. If more blend modes are needed later, we can extend the key.
        blendAtt.srcColorBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
        blendAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
        blendAtt.colorBlendOp = VK_BLEND_OP_ADD;
        blendAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_SRC_ALPHA;
        blendAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
        blendAtt.alphaBlendOp = VK_BLEND_OP_ADD;
    } else {
        blendAtt.blendEnable = VK_FALSE;
    }

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.logicOpEnable = VK_FALSE;
    blend.attachmentCount = 1;
    blend.pAttachments = &blendAtt;

    // --- Dynamic state: viewport, scissor, line width ---
    VkDynamicState dynStates[] = {
        VK_DYNAMIC_STATE_VIEWPORT,
        VK_DYNAMIC_STATE_SCISSOR,
        VK_DYNAMIC_STATE_LINE_WIDTH
    };
    VkPipelineDynamicStateCreateInfo dyn = {};
    dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dyn.dynamicStateCount = 3;
    dyn.pDynamicStates = dynStates;

    // --- Graphics pipeline ---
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
    pci.layout = m_layout;
    pci.renderPass = m_renderPass;
    pci.subpass = m_subpass;
    pci.basePipelineHandle = VK_NULL_HANDLE;
    pci.basePipelineIndex = -1;

    VkPipeline pipeline = VK_NULL_HANDLE;
    VK_CHECK(vkCreateGraphicsPipelines(m_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &pipeline));

    const char* topoName = "unknown";
    switch (topology) {
        case VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST:  topoName = "triangles"; break;
        case VK_PRIMITIVE_TOPOLOGY_LINE_LIST:      topoName = "lines"; break;
        case VK_PRIMITIVE_TOPOLOGY_POINT_LIST:     topoName = "points"; break;
        case VK_PRIMITIVE_TOPOLOGY_LINE_STRIP:     topoName = "line_strip"; break;
        case VK_PRIMITIVE_TOPOLOGY_TRIANGLE_STRIP: topoName = "tri_strip"; break;
        case VK_PRIMITIVE_TOPOLOGY_TRIANGLE_FAN:   topoName = "tri_fan"; break;
        default: break;
    }
    fprintf(stdout, "UI pipeline created: blend=%d depth=%d topo=%s\n",
            (int)blendEnabled, (int)depthTestEnabled, topoName);

    return pipeline;
}
