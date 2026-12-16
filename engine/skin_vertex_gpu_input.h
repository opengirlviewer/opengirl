// engine/skin_vertex_gpu_input.h -- the ONE vertex-input description for skinned pipelines.
// Used by the gbuffer, gbuffer_xmat, forward and shadow skinned pipelines, so the four can
// never disagree with each other or with skin_vertex_gpu.h. The position16 clone
// (skin_pos16_pipeline.h) edits a copy of this legacy description.
#pragma once

#include "skin_vertex_gpu.h"
#include "vk_context.h"
#include <cstring>
#include <string>
#include <vulkan/vulkan.h>

inline void skinnedVertexInputFor(bool quantised, VkVertexInputBindingDescription& binding,
                                  VkVertexInputAttributeDescription (&attrs)[7]) {
    binding = {};
    binding.binding = 0;
    binding.inputRate = VK_VERTEX_INPUT_RATE_VERTEX;
    for (uint32_t i = 0; i < 7; ++i) { attrs[i] = {}; attrs[i].location = i; attrs[i].binding = 0; }
    if (quantised) {   // format 3 -- keep in step with shaders/skin_vertex_input.glsl
        binding.stride    = sizeof(SkinnedVertexGpu);
        attrs[0].format = VK_FORMAT_R32G32_UINT;         attrs[0].offset = offsetof(SkinnedVertexGpu, posQ);
        attrs[1].format = VK_FORMAT_R16G16_SNORM;        attrs[1].offset = offsetof(SkinnedVertexGpu, normalOct);
        attrs[2].format = VK_FORMAT_R32G32_SFLOAT;       attrs[2].offset = offsetof(SkinnedVertexGpu, texCoord);
        attrs[3].format = VK_FORMAT_R16G16_SNORM;        attrs[3].offset = offsetof(SkinnedVertexGpu, tangentOct);
        attrs[4].format = VK_FORMAT_R8G8B8A8_UNORM;      attrs[4].offset = offsetof(SkinnedVertexGpu, color);
        attrs[5].format = VK_FORMAT_R8G8B8A8_UINT;       attrs[5].offset = offsetof(SkinnedVertexGpu, joints);
        attrs[6].format = VK_FORMAT_R16G16B16A16_UINT;   attrs[6].offset = offsetof(SkinnedVertexGpu, weights);
    } else {
        binding.stride    = sizeof(SkinnedPBRVertex);
        attrs[0].format = VK_FORMAT_R32G32B32_SFLOAT;    attrs[0].offset = offsetof(SkinnedPBRVertex, pos);
        attrs[1].format = VK_FORMAT_R32G32B32_SFLOAT;    attrs[1].offset = offsetof(SkinnedPBRVertex, normal);
        attrs[2].format = VK_FORMAT_R32G32_SFLOAT;       attrs[2].offset = offsetof(SkinnedPBRVertex, texCoord);
        attrs[3].format = VK_FORMAT_R32G32B32A32_SFLOAT; attrs[3].offset = offsetof(SkinnedPBRVertex, tangent);
        attrs[4].format = VK_FORMAT_R8G8B8A8_UNORM;      attrs[4].offset = offsetof(SkinnedPBRVertex, color);
        attrs[5].format = VK_FORMAT_R32G32B32A32_UINT;   attrs[5].offset = offsetof(SkinnedPBRVertex, jointIndices);
        attrs[6].format = VK_FORMAT_R32G32B32A32_SFLOAT; attrs[6].offset = offsetof(SkinnedPBRVertex, jointWeights);
    }
}

// The vertex module a skinned pipeline loads: "shaders/<name>_vq.vert.spv" (compiled with
// -DOPENGIRL_SKIN_VQ=<format>, reading SkinnedVertexGpu through skin_vertex_input.glsl) when the
// quantised record is on, else the legacy "shaders/<name>.vert.spv" (84 B record; also the
// base of the position16 variants and the probe's reference clones).
inline std::string skinnedVertSpv(const char* name, bool quantised = skinVertexQuantEnabled()) {
    return std::string("shaders/") + name + (quantised ? "_vq" : "") + ".vert.spv";
}

// This process's skinned vertex input (the production pipelines).
inline void skinnedVertexInput(VkVertexInputBindingDescription& binding,
                               VkVertexInputAttributeDescription (&attrs)[7]) {
    skinnedVertexInputFor(skinVertexQuantEnabled(), binding, attrs);
}

// VQ pixel probe (diagnostic; a no-op unless OPENGIRL_SKIN_VQ_PROBE=1): clone the pipeline
// described by `pci` with the LEGACY 84 B vertex input, for the reference re-render that reads
// the probe's twin records. `legacyVertSpv` names the legacy vertex module (skinnedVertSpv's
// legacy name). Every mutated field is restored before returning, as createSkinPos16Pipeline does.
inline void createSkinVqRefPipeline(VulkanContext* ctx, VkGraphicsPipelineCreateInfo& pci,
                                    VkPipelineShaderStageCreateInfo& vertStage,
                                    VkVertexInputBindingDescription& binding,
                                    VkVertexInputAttributeDescription (&attrs)[7],
                                    const char* legacyVertSpv, VkPipeline& out) {
    out = VK_NULL_HANDLE;
    if (!skinVqProbeEnabled()) return;
    const VkPipelineShaderStageCreateInfo savedStage = vertStage;
    const VkVertexInputBindingDescription savedBinding = binding;
    VkVertexInputAttributeDescription saved[7];
    std::memcpy(saved, attrs, sizeof(saved));
    VkShaderModule module = VK_NULL_HANDLE;
    if (legacyVertSpv) {
        module = ctx->createShaderModule(ctx->loadShaderFile(legacyVertSpv));
        vertStage.module = module;
    }
    skinnedVertexInputFor(false, binding, attrs);
    VK_CHECK(vkCreateGraphicsPipelines(ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &out));
    vertStage = savedStage;
    binding = savedBinding;
    std::memcpy(attrs, saved, sizeof(saved));
    if (module) vkDestroyShaderModule(ctx->device, module, nullptr);
}

// Pipeline selector for the probe: the reference (legacy 84 B input) clone in the reference mode (1) and in the
// NEGCTL mode (2, the same twins bound one record late). With the probe off the clone is VK_NULL_HANDLE and this is
// a single compare.
inline VkPipeline skinVqSelect(VkPipeline production, VkPipeline reference) {
    const int mode = skinVqProbeMode().load(std::memory_order_relaxed);
    return (reference != VK_NULL_HANDLE && (mode == 1 || mode == 2)) ? reference : production;
}
