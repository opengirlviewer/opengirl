#pragma once

#include "vk_context.h"
#include "resource_manager.h"
#include "skin_vertex_gpu_input.h"   // VQUANT probe pipeline selector

#include <vector>
#include <cstdint>

class DeferredRenderer {
public:
    void init(VulkanContext* ctx, ResourceManager* resources, VkExtent2D extent, VkImageView depthView);
    void cleanup();
    void recreateOnResize(VkExtent2D extent, VkImageView depthView);

    // Allocate and write lighting descriptor set (call after G-buffer resources created)
    void initLightingDescriptorSet();
    void updateLightingDescriptorSet();
    void setSSAOView(VkImageView view);

    // Allocate scene descriptor set into caller-provided handle
    void allocateSceneDescriptorSet(VkDescriptorSet& outDescSet,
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
                                     VkBuffer sceneUBO);

    // Getters for render passes
    VkRenderPass gbufRenderPass() const { return _gbufRenderPass; }
    VkRenderPass lightingRenderPass() const { return _lightingRenderPass; }
    VkRenderPass forwardRenderPass() const { return _forwardRenderPass; }
    VkRenderPass legacyRenderPass() const { return _renderPass; }

    // Getters for pipelines
    VkPipeline gbufPipeline() const { return _gbufPipeline; }
    VkPipeline gbufCullPipeline() const { return _gbufCullPipeline; }
    VkPipeline lightingPipeline() const { return _lightingPipeline; }
    VkPipeline forwardPipeline() const { return _forwardPipeline; }
    // Probe capture uses a positive-Y cubemap projection and its own depth.
    VkPipeline reflectionPipeline(bool blended, bool backCull) const {
        return _reflectionPipelines[(blended ? 2 : 0) + (backCull ? 1 : 0)];
    }
    VkPipeline forwardCullPipeline() const { return _forwardCullPipeline; }

    // Getters for pipeline layouts
    VkPipelineLayout pipelineLayout() const { return _pipelineLayout; }
    VkPipelineLayout lightingPipelineLayout() const { return _lightingPipelineLayout; }
    VkPipelineLayout skinnedPipelineLayout() const { return _skinnedPipelineLayout; }

    // P5b: Skinned pipeline variants
    VkPipeline skinnedGbufPipeline() const { return skinVqSelect(_skinnedGbufPipeline, _skinnedGbufPipelineRef); }
    VkPipeline skinnedGbufPipeline16() const { return _skinnedGbufPipeline16; }
    VkPipeline skinnedForwardPipeline() const { return skinVqSelect(_skinnedForwardPipeline, _skinnedForwardPipelineRef); }
    VkPipeline skinnedForwardPipeline16() const { return _skinnedForwardPipeline16; }
    // [SKMERGE-XMAT] cross-material variant (VK_NULL_HANDLE when variant==0)
    VkPipeline skinnedGbufPipelineXmat() const { return skinVqSelect(_skinnedGbufPipelineXmat, _skinnedGbufPipelineXmatRef); }
    VkPipeline skinnedGbufPipelineXmat16() const { return _skinnedGbufPipelineXmat16; }
    void setXmatVariant(int v) { _xmatVariant = v; }   // call BEFORE pipeline init

    // P5c: Terrain pipeline
    VkPipeline terrainGbufPipeline() const { return _terrainGbufPipeline; }

    // P7d: Water pipeline
    VkPipeline waterPipeline() const { return _waterPipeline; }

    // P-HUD: Simple HUD pipeline (fullbright, no PBR — 4x faster recording)
    VkPipeline hudPipeline() const { return _hudPipeline; }

    // Getters for framebuffers
    VkFramebuffer gbufFramebuffer() const { return _gbufFramebuffer; }
    const std::vector<VkFramebuffer>& legacyFramebuffers() const { return _framebuffers; }

    // Getters for descriptor sets
    VkDescriptorSet lightingDescSet() const { return _lightingDescSet; }

    // Getters for G-buffer images/views (needed by render graph)
    VkImage gbufAlbedoImage() const { return _gbufAlbedoImage; }
    VkImageView gbufAlbedoView() const { return _gbufAlbedoView; }
    VkImage gbufNormalImage() const { return _gbufNormalImage; }
    VkImageView gbufNormalView() const { return _gbufNormalView; }
    VkImage gbufPositionImage() const { return _gbufPositionImage; }
    VkImageView gbufPositionView() const { return _gbufPositionView; }
    VkFormat gbufPositionFormat() const { return _gbufPositionFormat; }
    VkImage gbufEmissiveImage() const { return _gbufEmissiveImage; }
    VkImageView gbufEmissiveView() const { return _gbufEmissiveView; }
    VkImage gbufClearcoatImage() const { return _gbufClearcoatImage; }
    VkImageView gbufClearcoatView() const { return _gbufClearcoatView; }
    VkImage gbufMeshHashImage() const { return _gbufMeshHashImage; }
    VkImageView gbufMeshHashView() const { return _gbufMeshHashView; }
    // F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): previous-frame
    // copy of the mesh-hash G-buffer, blitted at end of each gbuffer pass.
    // Composite + hover-pick read this as 0-fallback to bridge single-frame
    // draw drops under atlas-eviction churn.
    VkImage gbufMeshHashImagePrev() const { return _gbufMeshHashImagePrev; }
    VkImageView gbufMeshHashViewPrev() const { return _gbufMeshHashViewPrev; }

    // Initialization steps (called individually from VulkanEngine::init)
    void initRenderPass(VkFormat swapchainFormat);
    void initPBRPipeline();
    void initFramebuffers(const std::vector<VkImageView>& swapchainImageViews,
                          VkImageView depthView, VkExtent2D extent);
    void initGBufferPipeline();
    void initLightingPipeline();
    void initForwardPipeline();
    void initSkinnedGBufferPipeline();
    void initSkinnedForwardPipeline();
    void initTerrainGBufferPipeline();
    void initWaterPipeline();
    void initHudPipeline();
    void cleanupGBuffer();
    void releaseLegacyFramebuffers();

private:
    VulkanContext* _ctx = nullptr;
    ResourceManager* _resources = nullptr;

    // Legacy render pass (kept for framebuffer compatibility)
    VkRenderPass _renderPass = VK_NULL_HANDLE;
    VkPipelineLayout _pipelineLayout = VK_NULL_HANDLE;  // shared by gbuffer/forward/skinned
    std::vector<VkFramebuffer> _framebuffers;

    // G-buffer (M5: deferred renderer)
    VkImage _gbufAlbedoImage = VK_NULL_HANDLE;
    VkDeviceMemory _gbufAlbedoMemory = VK_NULL_HANDLE;
    VkImageView _gbufAlbedoView = VK_NULL_HANDLE;

    VkImage _gbufNormalImage = VK_NULL_HANDLE;
    VkDeviceMemory _gbufNormalMemory = VK_NULL_HANDLE;
    VkImageView _gbufNormalView = VK_NULL_HANDLE;

    VkImage _gbufPositionImage = VK_NULL_HANDLE;
    VkDeviceMemory _gbufPositionMemory = VK_NULL_HANDLE;
    VkImageView _gbufPositionView = VK_NULL_HANDLE;
    VkFormat _gbufPositionFormat = VK_FORMAT_R16G16B16A16_SFLOAT;

    VkImage _gbufEmissiveImage = VK_NULL_HANDLE;
    VkDeviceMemory _gbufEmissiveMemory = VK_NULL_HANDLE;
    VkImageView _gbufEmissiveView = VK_NULL_HANDLE;

    VkImage _gbufClearcoatImage = VK_NULL_HANDLE;
    VkDeviceMemory _gbufClearcoatMemory = VK_NULL_HANDLE;
    VkImageView _gbufClearcoatView = VK_NULL_HANDLE;

    // v2 Phase 2A: per-pixel mesh-UUID-hash buffer (R32_UINT). Phase 2A.1 lands attachment
    // infrastructure only — fragment shader does not write yet; colorWriteMask=0 in pipelines.
    VkImage _gbufMeshHashImage = VK_NULL_HANDLE;
    VkDeviceMemory _gbufMeshHashMemory = VK_NULL_HANDLE;
    VkImageView _gbufMeshHashView = VK_NULL_HANDLE;
    // F5: previous-frame copy (TRANSFER_DST + SAMPLED + TRANSFER_SRC). Not an
    // attachment — only blitted into and sampled from. Layout managed
    // explicitly in vk_engine.cpp around the per-frame copy command.
    VkImage _gbufMeshHashImagePrev = VK_NULL_HANDLE;
    VkDeviceMemory _gbufMeshHashMemoryPrev = VK_NULL_HANDLE;
    VkImageView _gbufMeshHashViewPrev = VK_NULL_HANDLE;

    VkImageView _ssaoView = VK_NULL_HANDLE;  // binding 4, defaults to white

    VkSampler _gbufSampler = VK_NULL_HANDLE;
    VkRenderPass _gbufRenderPass = VK_NULL_HANDLE;
    VkFramebuffer _gbufFramebuffer = VK_NULL_HANDLE;
    VkPipeline _gbufPipeline = VK_NULL_HANDLE;
    VkPipeline _gbufCullPipeline = VK_NULL_HANDLE;

    // Lighting pass (M5)
    VkRenderPass _lightingRenderPass = VK_NULL_HANDLE;
    VkDescriptorSetLayout _lightingDescSetLayout = VK_NULL_HANDLE;
    VkDescriptorSet _lightingDescSet = VK_NULL_HANDLE;
    VkPipelineLayout _lightingPipelineLayout = VK_NULL_HANDLE;
    VkPipeline _lightingPipeline = VK_NULL_HANDLE;

    // M7c: Forward transparent pass
    VkRenderPass _forwardRenderPass = VK_NULL_HANDLE;
    VkPipeline _forwardPipeline = VK_NULL_HANDLE;
    VkPipeline _reflectionPipelines[4] = {};
    VkPipeline _forwardCullPipeline = VK_NULL_HANDLE;

    // P5b: Skinned pipeline variants
    VkPipelineLayout _skinnedPipelineLayout = VK_NULL_HANDLE;
    VkPipeline _skinnedGbufPipeline16 = VK_NULL_HANDLE;
    VkPipeline _skinnedGbufPipeline = VK_NULL_HANDLE;
    VkPipeline _skinnedForwardPipeline16 = VK_NULL_HANDLE;
    VkPipeline _skinnedForwardPipeline = VK_NULL_HANDLE;
    VkPipeline _skinnedGbufPipelineXmat16 = VK_NULL_HANDLE;
    VkPipeline _skinnedGbufPipelineXmat = VK_NULL_HANDLE;  // [SKMERGE-XMAT]
    // VQUANT probe reference clones (legacy 84 B input); VK_NULL_HANDLE unless OPENGIRL_SKIN_VQ_PROBE=1.
    VkPipeline _skinnedGbufPipelineRef = VK_NULL_HANDLE;
    VkPipeline _skinnedGbufPipelineXmatRef = VK_NULL_HANDLE;
    VkPipeline _skinnedForwardPipelineRef = VK_NULL_HANDLE;
    int _xmatVariant = 0;                                   // 0 off / 1 dyn / 2 nu

    // P5c: Terrain G-buffer pipeline (same vertex input as gbuffer, different frag shader)
    VkPipeline _terrainGbufPipeline = VK_NULL_HANDLE;

    // P7d: Water pipeline (forward pass with alpha blending, no material set)
    VkPipeline _waterPipeline = VK_NULL_HANDLE;

    // P-HUD: Simple HUD pipeline (fullbright, no lighting — replaces forwardPipeline for HUD)
    VkPipeline _hudPipeline = VK_NULL_HANDLE;

    // Private initialization helpers
    void initGBufferResources(VkExtent2D extent);
    void initGBufferRenderPass();
    void initGBufferFramebuffer(VkImageView depthView, VkExtent2D extent);
    void initLightingRenderPass();
    void initForwardRenderPass();
    // BUG-A2-003: replay the F5 prev-mirror UNDEFINED→SHADER_READ_ONLY
    // transition. Called from both init() and recreateOnResize() since the
    // image is destroyed+recreated on swapchain resize and the first
    // composite-pass sample after recreate would otherwise hit UNDEFINED.
    void transitionMeshHashPrevForFirstUse();
};
