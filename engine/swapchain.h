#pragma once

#include "vk_context.h"

#include <vector>
#include <cstdint>

class SwapchainManager {
public:
    // The WSI swapchain always follows the native window/client extent.  The
    // depth target follows the independently selected scene-render extent.
    // PIN_ENGINE: create/destroy/recreate is render-thread-only.
    void init(VulkanContext* ctx,
              uint32_t presentWidth, uint32_t presentHeight,
              uint32_t renderWidth, uint32_t renderHeight);
    void cleanup();
    void recreate(uint32_t presentWidth, uint32_t presentHeight,
                  uint32_t renderWidth, uint32_t renderHeight);
    bool tryRecreate(uint32_t presentWidth, uint32_t presentHeight,
                     uint32_t renderWidth, uint32_t renderHeight);  // KVM-safe: returns false on failure instead of abort

    // Getters
    VkSwapchainKHR swapchain() const { return _swapchain; }
    VkFormat format() const { return _swapchainFormat; }
    // Historical alias retained for existing presentation/UI call sites.
    VkExtent2D extent() const { return _swapchainExtent; }
    VkExtent2D presentExtent() const { return _swapchainExtent; }
    VkExtent2D renderExtent() const { return _renderExtent; }
    const std::vector<VkImage>& images() const { return _swapchainImages; }
    const std::vector<VkImageView>& imageViews() const { return _swapchainImageViews; }
    VkImage depthImage() const { return _depthImage; }
    VkImageView depthImageView() const { return _depthImageView; }

    // UI gamma fix (2026-07-03): the ImGui overlay must render through a UNORM
    // view of the sRGB swapchain image, or its sRGB-authored colors get
    // hardware-encoded a second time (washed-out UI, no true blacks possible).
    // When the mutable-format swapchain is available these return the UNORM
    // aliases; otherwise they fall back to the regular views/format (the old,
    // double-encoding behavior — logged loudly at device init).
    VkFormat overlayFormat() const { return _overlayFormat; }
    const std::vector<VkImageView>& overlayViews() const {
        return _overlayViews.empty() ? _swapchainImageViews : _overlayViews;
    }

private:
    VulkanContext* _ctx = nullptr;

    VkSwapchainKHR _swapchain = VK_NULL_HANDLE;
    VkFormat _swapchainFormat = VK_FORMAT_UNDEFINED;
    VkExtent2D _swapchainExtent = {};
    VkExtent2D _renderExtent = {};
    std::vector<VkImage> _swapchainImages;
    std::vector<VkImageView> _swapchainImageViews;

    // UNORM aliases of the swapchain images for the overlay pass (empty when
    // the mutable-format path is unavailable).
    VkFormat _overlayFormat = VK_FORMAT_UNDEFINED;
    std::vector<VkImageView> _overlayViews;

    VkImage _depthImage = VK_NULL_HANDLE;
    VkDeviceMemory _depthImageMemory = VK_NULL_HANDLE;
    VkImageView _depthImageView = VK_NULL_HANDLE;

    void initSwapchain(uint32_t width, uint32_t height);
    bool tryInitSwapchain(uint32_t width, uint32_t height);  // KVM-safe version
    void initImageViews();
    void initDepthResources();
};
