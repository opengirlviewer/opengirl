#pragma once

#include "vk_context.h"
#include "renderer_types.h"
#include "imgui_login.h"
#include "ui_frost.h"

#include <vector>
#include <cstdint>
#include <memory>
#include <mutex>

struct ImDrawData;

// Immutable, context-detached ImGui output. The implementation owns ImDrawData and
// every command/index/vertex buffer referenced by it.
class OverlayDrawData {
public:
    ~OverlayDrawData();
    OverlayDrawData(const OverlayDrawData&) = delete;
    OverlayDrawData& operator=(const OverlayDrawData&) = delete;

private:
    friend class OverlaySystem;
    OverlayDrawData();
    struct Impl;
    std::unique_ptr<Impl> _impl;
};

class OverlaySystem {
public:
    void init(VulkanContext* ctx, VkFormat swapchainFormat,
              const std::vector<VkImageView>& swapchainImageViews,
              VkExtent2D swapchainExtent, void* windowHandle);
    void cleanup();

    void recreateFramebuffers(const std::vector<VkImageView>& swapchainImageViews,
                              VkExtent2D swapchainExtent);
    void releaseFramebuffers();

    // Called at the start of each frame (ImGui::NewFrame)
    void beginFrame();

    // Emit ImGui content (FPS, draw counts, resource stats)
    // Call between beginFrame() and render().
    void emitContent();

    // Records ImGui render pass into the command buffer (also caches secondary)
    void render(VkCommandBuffer cmd, uint32_t imageIndex, VkExtent2D swapchainExtent, VkImage image, VkFormat format, uint32_t frameSlot);

    // Caller-thread finalization for threaded depth-1. Returns a deep, context-free
    // snapshot, or null after explicitly rejecting an arbitrary user callback.
    std::shared_ptr<OverlayDrawData> finishAndClone();

    // Engine-thread Vulkan-only replay. frameSlot selects buffers whose lifetime is
    // protected by that FIF slot's fence; this never consults an ImGui context.
    void renderDetached(const std::shared_ptr<OverlayDrawData>& drawData,
                        VkCommandBuffer cmd, uint32_t imageIndex,
                        VkExtent2D swapchainExtent, uint32_t frameSlot, VkImage image, VkFormat format);

    // Replay cached overlay secondary (skips ImGui entirely — call EndFrame first)
    void renderCached(VkCommandBuffer cmd, uint32_t imageIndex, VkExtent2D swapchainExtent);

    // True if a cached secondary is available for the given frame index
    bool hasCachedOverlay(uint32_t frameIndex) const { return _secondaryValid[frameIndex]; }

    // Called when overlay is disabled but NewFrame was called (ImGui::EndFrame)
    void endFrameNoRender();

    // PIN_RENDER: a fresh login/session must not inherit a debug-on state.
    // Explicit F1/Engine checkbox changes remain available after initialization.
    void resetDebugForSession() { _enabled = false; }
    void setEnabled(bool enabled) { _enabled = enabled; }
    bool isEnabled() const { return _enabled; }
    bool isInitialized() const { return _initialized; }

    // The OS cursor remains visible/moving without an overlay pass.
    bool shouldRender() const { return _enabled || ImGuiLogin_IsVisible() || _hasExternalUI; }

    // Set by renderer_submit_ui to force rendering when external UI is present
    void setHasExternalUI(bool v) { _hasExternalUI = v; }

    // P11 Step 5: Expose render pass and framebuffers for UIRenderer reuse
    VkRenderPass renderPass() const { return _renderPass; }
    VkFramebuffer framebuffer(uint32_t imageIndex) const { return _framebuffers[imageIndex]; }

    void setFrameStats(const FrameStats& stats) {
        std::lock_guard<std::mutex> lock(_frameStatsMutex);
        _frameStats = stats;
    }
    FrameStats getFrameStats() const {
        std::lock_guard<std::mutex> lock(_frameStatsMutex);
        return _frameStats;
    }

    // Record frame time for percentile computation
    void recordFrameTime(float frameTimeMs);

    int64_t getPerfFrequency() const { return _perfFrequency; }
    int64_t getLastPerfCounter() const { return _lastPerfCounter; }
    void setLastPerfCounter(int64_t counter) { _lastPerfCounter = counter; }

private:
    VulkanContext* _ctx = nullptr;
    UiFrostPass _frost;
    bool prepareFrost(ImDrawData*,VkCommandBuffer,VkImage,VkFormat,VkExtent2D,uint32_t,float);

    VkRenderPass _renderPass = VK_NULL_HANDLE;
    VkDescriptorPool _descriptorPool = VK_NULL_HANDLE;
    std::vector<VkFramebuffer> _framebuffers;
    bool _initialized = false;
    bool _enabled = false;
    bool _hasExternalUI = false;
    void* _detachedBackendState = nullptr;
    std::mutex _backendMutex;
    mutable std::mutex _frameStatsMutex;
    FrameStats _frameStats = {};
    int64_t _perfFrequency = 0;
    int64_t _lastPerfCounter = 0;

    // FPS percentile ring buffer
    static constexpr uint32_t FPS_HISTORY_SIZE = 600;
    float _frameTimeHistory[FPS_HISTORY_SIZE] = {};
    uint32_t _fpsHistoryHead = 0;
    uint32_t _fpsHistoryCount = 0;

    // Overlay secondary command buffer caching (per frame-in-flight).
    // FIF-arm audit 2026-07-30: was the literal 2, which under-provisions the secondary
    // allocation at clock=3 (allocCI.commandBufferCount = MAX_OVERLAY_FRAMES). Derived
    // now. SEPARATE PRE-EXISTING DEFECT, deliberately NOT fixed on this experiment
    // branch: renderCached() indexes these with `imageIndex % MAX_OVERLAY_FRAMES` —
    // the SWAPCHAIN IMAGE index, not the frame slot. Those are different quantities and
    // aliasing them is wrong at any depth. It is inert today because renderCached() has
    // no callers (dead code). Delete it or fix the index basis; do not wake it up.
    static constexpr uint32_t MAX_OVERLAY_FRAMES = (uint32_t)kEngineFramesInFlight;
    VkCommandPool _secondaryPool = VK_NULL_HANDLE;
    VkCommandBuffer _secondaryCmdBuf[MAX_OVERLAY_FRAMES] = {};
    bool _secondaryValid[MAX_OVERLAY_FRAMES] = {};

    void initFramebuffers(const std::vector<VkImageView>& swapchainImageViews,
                          VkExtent2D swapchainExtent);
};
