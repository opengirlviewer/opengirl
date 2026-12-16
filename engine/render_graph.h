#pragma once

#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef VK_USE_PLATFORM_WIN32_KHR
#define VK_USE_PLATFORM_WIN32_KHR
#endif
#include <vulkan/vulkan.h>
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)

#include <vector>
#include <string>
#include <functional>
#include <cstdint>
#include <unordered_map>

// ======================================================================
// Render Graph — Milestone 4
//
// Declarative frame rendering with automatic pass ordering and
// barrier insertion. Passes declare resource reads/writes, and the
// graph resolves execution order via topological sort and inserts
// VkImageMemoryBarriers for layout transitions.
// ======================================================================

using RGHandle = uint32_t;
static constexpr RGHandle RG_INVALID = UINT32_MAX;

// Description for a graph-managed texture
struct RGTextureDesc {
    uint32_t width = 0;
    uint32_t height = 0;
    VkFormat format = VK_FORMAT_UNDEFINED;
    VkImageUsageFlags usage = 0;
    VkImageAspectFlags aspect = VK_IMAGE_ASPECT_COLOR_BIT;
};

// How a pass uses a resource
struct RGPassAttachment {
    RGHandle texture = RG_INVALID;
    VkImageLayout requiredLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    VkAccessFlags accessMask = 0;
    VkPipelineStageFlags stageMask = 0;
    VkAccessFlags plannedReadAccess = 0;
    VkPipelineStageFlags plannedReadStages = 0;
};

class RenderGraph {
public:
    void init(VkDevice device, VkPhysicalDevice physDevice, uint32_t graphicsQueueFamily = 0);
    void cleanup();

    // --- Resource registration ---

    // Import an externally-owned texture (e.g. swapchain image)
    RGHandle importTexture(const char* name, VkImage image, VkImageView view,
                           VkFormat format, uint32_t width, uint32_t height,
                           VkImageLayout currentLayout);

    // Create a graph-managed texture (persists across frames until cleanup)
    RGHandle createTexture(const char* name, const RGTextureDesc& desc);

    // --- Resource access ---
    VkImageView getView(RGHandle handle) const;
    VkImage getImage(RGHandle handle) const;

    // --- Pass definition (builder pattern) ---

    class PassBuilder {
    public:
        PassBuilder& read(RGHandle texture, VkImageLayout layout,
                          VkAccessFlags access, VkPipelineStageFlags stage);
        PassBuilder& write(RGHandle texture, VkImageLayout layout,
                           VkAccessFlags access, VkPipelineStageFlags stage);
        PassBuilder& setRenderPass(VkRenderPass rp);
        PassBuilder& setFramebuffer(VkFramebuffer fb);
        PassBuilder& setExtent(uint32_t width, uint32_t height);
        PassBuilder& setClearValues(const std::vector<VkClearValue>& values);
        PassBuilder& setExecute(std::function<void(VkCommandBuffer)> fn);
        // Fresh per-frame suffix, never stored in the scene secondary.
        PassBuilder& setDynamicSuffix(std::function<void(VkCommandBuffer)> fn);

    private:
        friend class RenderGraph;
        PassBuilder(RenderGraph* graph, uint32_t passIndex)
            : _graph(graph), _passIndex(passIndex) {}
        RenderGraph* _graph;
        uint32_t _passIndex;
    };

    PassBuilder addPass(const char* name);

    // --- Frame operations ---

    // Topological sort + compute barriers
    void compile();

    // Record barriers, render passes, and execute callbacks into cmd
    void execute(VkCommandBuffer cmd);

    // P12e-mt: Info for a pass, used by parallel command recording
    struct PassExecInfo {
        uint32_t passIndex;       // index into _passes
        VkRenderPass renderPass;
        VkFramebuffer framebuffer;
        VkExtent2D extent;
        std::vector<VkClearValue> clearValues;
        std::function<void(VkCommandBuffer)> callback; // the pass execute lambda
        bool hasRenderPass;       // true if renderPass+framebuffer are valid
        // TDR-HUNT 2026-08-04: carried so the recorder can stamp a GPU
        // checkpoint per pass. std::string (not const char*) because the
        // owning Pass is recycled every frame; the marker the driver keeps
        // is interned separately in gpu_forensics.
        std::string name;
    };

    // P12e-mt: Get sorted pass list without recording anything.
    // Returns ordered list of passes. Call insertBarriersForPass() before each.
    std::vector<PassExecInfo> getPassesForParallelExec();

    // P12e-mt: Insert barriers for a specific pass on primary command buffer.
    // Must be called in sorted order before beginning each pass's render pass.
    void insertBarriersForPass(VkCommandBuffer cmd, uint32_t sortedIndex);

    // Clear passes for next frame (resources and their tracked layouts persist)
    void reset();

private:
    struct Texture {
        std::string name;
        RGTextureDesc desc;
        bool imported = false;
        bool managed = false;       // Created by the graph
        VkImage image = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;
        VkImageView view = VK_NULL_HANDLE;
        VkImageLayout currentLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        VkAccessFlags visibleReadAccess = 0, pendingWriteAccess = 0;
        VkPipelineStageFlags visibleReadStages = 0, pendingWriteStages = 0;
    };

    // FIF-arm audit 2026-07-30: was the literal 2. _currentFrame is fed straight from
    // the engine clock (VulkanEngine calls _renderGraph.setCurrentFrame(_currentFrame))
    // and indexes SecondaryCache::cmdBuf/valid below, so at clock=3 this overran.
    static constexpr int RG_MAX_FRAMES = kEngineFramesInFlight;
    static_assert(RG_MAX_FRAMES == kEngineFramesInFlight,
                  "secondary-cmd-buffer cache is indexed by the engine frame slot");

    struct Pass {
        std::string name;
        std::vector<RGPassAttachment> inputs;
        std::vector<RGPassAttachment> outputs;
        VkRenderPass renderPass = VK_NULL_HANDLE;
        VkFramebuffer framebuffer = VK_NULL_HANDLE;
        VkExtent2D extent = {};
        std::vector<VkClearValue> clearValues;
        std::function<void(VkCommandBuffer)> execute;
        std::function<void(VkCommandBuffer)> dynamicSuffix;
    };

    VkDevice _device = VK_NULL_HANDLE;
    VkPhysicalDevice _physDevice = VK_NULL_HANDLE;

    // Scene secondary cmd buf caching (persists across reset() — keyed by pass name)
    struct SecondaryCache {
        VkCommandBuffer cmdBuf[RG_MAX_FRAMES] = {};
        VkCommandBuffer dynamicBuf[RG_MAX_FRAMES] = {};
        bool valid[RG_MAX_FRAMES] = {};
    };
    std::unordered_map<std::string, SecondaryCache> _secondaryCache;
    VkCommandPool _secondaryPool = VK_NULL_HANDLE;
    uint32_t _graphicsQueueFamily = 0;
    int _currentFrame = 0;
    bool _reuseScene = false;
public:
    void setCurrentFrame(int frame) { _currentFrame = frame; }
    void setReuseScene(bool reuse) { _reuseScene = reuse; }
    bool reuseSceneRequested() const { return _reuseScene; }
    void invalidateSecondaries();  // call when scene data changes
private:

    std::vector<Texture> _textures;
    std::vector<Pass> _passes;
    std::vector<uint32_t> _sortedOrder;
    bool _compiled = false;

    void topologicalSort();
    void planReadScopes();
    void insertBarriers(VkCommandBuffer cmd, uint32_t passIndex);
    uint32_t findMemoryType(uint32_t typeFilter, VkMemoryPropertyFlags properties);
    void createManagedResources();
};
