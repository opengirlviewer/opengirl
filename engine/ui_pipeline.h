#pragma once

// ======================================================================
// UIPipelineManager -- Phase 11 Vulkan Pipeline Variants for UI
//
// Manages a small cache of graphics pipelines for UI rendering.
// Pipeline variants are keyed by: blend on/off, depth test on/off,
// and primitive topology (triangles, lines, points).
//
// Dynamic state: viewport, scissor, line width (avoids more variants).
// Push constants: mat4 MVP (64 bytes) + uint hasTexture (4 bytes) = 68 bytes.
// Descriptor set 0, binding 0: combined image sampler (texture).
// Vertex input: UIVertex (pos=0, color=1, uv=2), stride=36 bytes.
//
// Thread safety: Main thread only. No mutex needed.
// ======================================================================

#include "vk_context.h"
#include "ui_render.h"

#include <unordered_map>
#include <cstdint>

// Push constant layout matching ui.vert + ui.frag
struct UIPushConstants {
    float mvp[16];       // 64 bytes: column-major MVP matrix
    uint32_t hasTexture; //  4 bytes: 0 = vertex color only, 1 = sample texture
};

class UIPipelineManager {
public:
    UIPipelineManager() = default;
    ~UIPipelineManager() = default;

    // Initialize shader modules, descriptor set layout, pipeline layout.
    // renderPass must be compatible with the pass where UI draws will be recorded.
    void init(VulkanContext* ctx, VkRenderPass renderPass, uint32_t subpass = 0);

    // Destroy all cached pipelines, layouts, and shader modules.
    void shutdown();

    // Get (or create) the pipeline for a given draw command's state.
    VkPipeline getPipeline(const UIDrawCmd& cmd);

    VkPipelineLayout getPipelineLayout() const { return m_layout; }
    VkDescriptorSetLayout getDescriptorSetLayout() const { return m_descSetLayout; }

private:
    VulkanContext* m_ctx = nullptr;
    VkRenderPass m_renderPass = VK_NULL_HANDLE;
    uint32_t m_subpass = 0;

    VkPipelineLayout m_layout = VK_NULL_HANDLE;
    VkDescriptorSetLayout m_descSetLayout = VK_NULL_HANDLE;

    // Shader modules (kept alive for pipeline creation)
    VkShaderModule m_vertModule = VK_NULL_HANDLE;
    VkShaderModule m_fragModule = VK_NULL_HANDLE;

    // Pipeline cache keyed by packed state bits
    std::unordered_map<uint32_t, VkPipeline> m_pipelines;

    // Build a pipeline for the given state combination.
    VkPipeline createPipeline(bool blendEnabled, bool depthTestEnabled,
                              VkPrimitiveTopology topology);

    // Pack state into a uint32_t key for the cache map.
    static uint32_t makeKey(bool blendEnabled, bool depthTestEnabled,
                            VkPrimitiveTopology topology);
};
