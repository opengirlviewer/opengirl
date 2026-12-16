#pragma once

// ======================================================================
// UIRenderer -- Phase 11 Top-Level UI Render Pass Integration
//
// Owns UIRenderBackend (immediate-mode recording) and UIPipelineManager
// (pipeline cache). Provides a simple API for the rest of the engine:
//
//   1. init()        — Create resources (VBO ring, pipelines, descriptors)
//   2. beginFrame()  — Reset per-frame state
//   3. getBackend()  — Record draws via begin/vertex/end
//   4. recordCommands() — Replay all draws into a Vulkan command buffer
//   5. shutdown()    — Release all resources
//
// Descriptor pool is reset each frame (no individual free needed).
// A 1x1 white texture stands in for untextured draws so that all
// draws use the same descriptor set layout (combined image sampler).
//
// Thread safety: Main thread only. No mutex needed.
// ======================================================================

#include "vk_context.h"
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)
#include "ui_render.h"
#include "ui_pipeline.h"

#include <unordered_map>

class UIRenderer {
public:
    UIRenderer() = default;
    ~UIRenderer() = default;

    // --- Lifecycle ---

    // Initialize all subsystems. renderPass must be the pass where UI
    // draws will be recorded. ctx must remain valid for the renderer's lifetime.
    void init(VulkanContext* ctx, VkRenderPass renderPass, uint32_t subpass = 0);

    // Destroy all Vulkan resources.
    void shutdown();

    // --- Per-frame ---

    // Reset ring buffer, draw list, and descriptor pool for this frame slot.
    // frameIndex selects which double-buffered pool to reset (must match
    // VulkanEngine's _currentFrame so previous frame's descriptors stay valid).
    // Call at the start of each frame before any begin/vertex/end calls.
    void beginFrame(uint32_t frameIndex);

    // --- Immediate-mode passthrough ---

    // Access the backend to record draws via begin/vertex/end.
    UIRenderBackend& getBackend() { return m_backend; }

    // --- Command recording ---

    // Record all UI draw commands into the given command buffer.
    // Call this AFTER all begin/vertex/end calls are done (typically
    // after getBackend().endFrame() would be called internally).
    // viewportWidth/Height are used to set the Vulkan viewport and
    // default scissor rect.
    void recordCommands(VkCommandBuffer cmd, uint32_t viewportWidth, uint32_t viewportHeight);

    // --- Texture descriptor allocation ---

    // Allocate a descriptor set for a texture binding. The returned set
    // is valid until the next beginFrame() call (pool reset).
    VkDescriptorSet allocateTextureDescriptor(VkImageView view, VkSampler sampler);

    // --- Accessors ---

    UIPipelineManager& getPipelineManager() { return m_pipeline; }
    VkDescriptorSet getWhiteTextureDescriptor() const { return m_whiteTextureDescriptor[m_currentFrame]; }
    VkSampler getDefaultSampler() const { return m_defaultSampler; }

private:
    VulkanContext* m_ctx = nullptr;
    UIRenderBackend m_backend;
    UIPipelineManager m_pipeline;

    // Descriptor pool for per-frame texture bindings (one per frame, reset each frame).
    // FIF-arm audit 2026-07-30: was the literal 2. beginFrame does
    // `m_currentFrame = frameIndex % MAX_FRAMES` so it never overran — but at clock=3
    // engine frames 0 and 2 aliased onto pool 0, and beginFrame vkResetDescriptorPool's
    // it while frame 0's command buffer is still in flight. Silent UI descriptor
    // corruption; the modulo made it quieter than an OOB, not safer.
    static constexpr uint32_t MAX_FRAMES = (uint32_t)kEngineFramesInFlight;
    VkDescriptorPool m_descriptorPool[MAX_FRAMES] = {};
    uint32_t m_currentFrame = 0;
    uint32_t m_maxDescriptorSets = 1024;

    // Default 1x1 white texture for untextured draws
    VkImage m_whiteTexture = VK_NULL_HANDLE;
    VkDeviceMemory m_whiteTextureMemory = VK_NULL_HANDLE;
    VkImageView m_whiteTextureView = VK_NULL_HANDLE;
    VkSampler m_defaultSampler = VK_NULL_HANDLE;
    VkDescriptorSet m_whiteTextureDescriptor[MAX_FRAMES] = {};

    void createWhiteTexture();
    void createDefaultSampler();
    void createDescriptorPool();

    // Per-frame descriptor set cache keyed by {VkImageView, VkSampler}.
    // Cleared each frame in beginFrame() (pool reset invalidates old sets).
    std::unordered_map<uint64_t, VkDescriptorSet> m_descriptorCache;
};
