#pragma once

#include "vk_context.h"
#include "renderer_types.h"

// ======================================================================
// SkySystem -- Procedural sky dome with Rayleigh/Mie atmospheric
// scattering, sun/moon disc rendering, and procedural stars.
//
// Renders a fullscreen triangle into the G-buffer lighting pass
// (or a dedicated sky render pass) using the EEP SkyParams already
// uploaded in the scene UBO (skyParam0..skyParam8).
//
// The sky is drawn at max depth (reversed-Z = 0.0) so it only
// fills pixels not covered by geometry.
// ======================================================================

class SkySystem {
public:
    void init(VulkanContext* ctx, VkRenderPass renderPass,
              VkDescriptorSetLayout sceneDescSetLayout);
    void cleanup();

    // Record sky draw commands into the given command buffer.
    // Binds the sky pipeline and issues a fullscreen triangle draw.
    // PIN_ENGINE: pipeline selection and command recording stay on the engine
    // frame lane.  The default specialization contains no parcel-EEP shader
    // work; the celestial specialization is selected only for custom assets or
    // moon scaling.
    void record(VkCommandBuffer cmd, VkDescriptorSet sceneDescSet,
                VkExtent2D extent, bool celestialEnvironment);

    // Recreate pipeline on swapchain resize (render pass may change)
    void recreateOnResize(VkRenderPass renderPass);

    VkPipeline pipeline() const { return _pipeline; }
    VkPipelineLayout pipelineLayout() const { return _pipelineLayout; }

private:
    VulkanContext* _ctx = nullptr;

    VkPipeline _pipeline = VK_NULL_HANDLE;
    VkPipeline _celestialPipeline = VK_NULL_HANDLE;
    VkPipelineLayout _pipelineLayout = VK_NULL_HANDLE;
    VkDescriptorSetLayout _sceneDescSetLayout = VK_NULL_HANDLE;
    VkRenderPass _renderPass = VK_NULL_HANDLE;

    // Push constants for per-frame sky parameters not in UBO
    struct SkyPushConstants {
        float totalTime;       // elapsed time for star twinkle
        float _pad[3];
    };

    void initPipeline();
};
