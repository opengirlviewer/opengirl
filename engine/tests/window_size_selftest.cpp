// window-size-selftest: the real swapchain.cpp over stand-ins for the few Vulkan calls it makes (no card, no window, no driver).
// A new window size waits for the next frame. When the window has no area any more by then (minimized, or its bottom edge dragged up
// to the title bar), recreate() destroyed the old swapchain, made none, and went on to make image views from the DESTROYED one's
// images. Rows: a rebuild without an area leaves nothing behind that points into the old swapchain, and the next one works again.
// And the drawn size for a chosen render resolution: the window's proportions, never wider than the card can make or than 8:1.
#include "swapchain.h"
#include "mesh_decimate.h"
#include "render_extent.h"
#include "vram_ledger.h"

#include <cstdio>
#include <map>
#include <set>
#include <vector>

// ---- the stand-in card -------------------------------------------------------------------------------------------------------------
static VkExtent2D g_area = {800, 600};                         // what the window's surface reports
static uint64_t g_last = 100;                                  // last handle given out
static std::map<uint64_t, std::vector<uint64_t>> g_swapchains; // living swapchains and their images
static std::set<uint64_t> g_views;                             // living views
static int g_deadViews = 0;                                    // views asked for from an image that no longer exists
static int g_badDestroys = 0;                                  // destroys of something that is not alive
static std::set<uint64_t> g_depth;                             // living depth images and their memory
static bool g_surfaceGone = false;                             // the window's surface no longer answers

template <typename H> static uint64_t num(H h) { return static_cast<uint64_t>(reinterpret_cast<uintptr_t>(h)); }
template <typename H> static H handle(uint64_t n) { return reinterpret_cast<H>(static_cast<uintptr_t>(n)); }

extern "C" {
VKAPI_ATTR VkResult VKAPI_CALL vkGetPhysicalDeviceSurfaceCapabilitiesKHR(VkPhysicalDevice, VkSurfaceKHR, VkSurfaceCapabilitiesKHR* c) {
    *c = {};
    if (g_surfaceGone) return VK_ERROR_SURFACE_LOST_KHR;
    c->minImageCount = 2;
    c->maxImageCount = 8;
    c->currentExtent = c->minImageExtent = c->maxImageExtent = g_area;   // as Windows does: always the window's own size
    c->maxImageArrayLayers = 1;
    c->supportedTransforms = c->currentTransform = VK_SURFACE_TRANSFORM_IDENTITY_BIT_KHR;
    c->supportedCompositeAlpha = VK_COMPOSITE_ALPHA_OPAQUE_BIT_KHR;
    c->supportedUsageFlags = 0xFFFFFFFFu;
    return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkGetPhysicalDeviceSurfaceFormatsKHR(VkPhysicalDevice, VkSurfaceKHR, uint32_t* n, VkSurfaceFormatKHR* f) {
    if (f) f[0] = {VK_FORMAT_B8G8R8A8_SRGB, VK_COLOR_SPACE_SRGB_NONLINEAR_KHR};
    *n = 1;
    return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkGetPhysicalDeviceSurfacePresentModesKHR(VkPhysicalDevice, VkSurfaceKHR, uint32_t* n, VkPresentModeKHR* m) {
    if (m) m[0] = VK_PRESENT_MODE_FIFO_KHR;
    *n = 1;
    return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkCreateSwapchainKHR(VkDevice, const VkSwapchainCreateInfoKHR* ci, const VkAllocationCallbacks*, VkSwapchainKHR* out) {
    if (ci->imageExtent.width == 0 || ci->imageExtent.height == 0) return VK_ERROR_INITIALIZATION_FAILED;
    const uint64_t s = ++g_last;
    for (uint32_t i = 0; i < ci->minImageCount; i++) g_swapchains[s].push_back(++g_last);
    *out = handle<VkSwapchainKHR>(s);
    return VK_SUCCESS;
}
VKAPI_ATTR void VKAPI_CALL vkDestroySwapchainKHR(VkDevice, VkSwapchainKHR s, const VkAllocationCallbacks*) {
    if (s != VK_NULL_HANDLE && g_swapchains.erase(num(s)) == 0) g_badDestroys++;
}
VKAPI_ATTR VkResult VKAPI_CALL vkGetSwapchainImagesKHR(VkDevice, VkSwapchainKHR s, uint32_t* n, VkImage* out) {
    const std::vector<uint64_t>& images = g_swapchains[num(s)];
    if (out) for (uint32_t i = 0; i < *n && i < images.size(); i++) out[i] = handle<VkImage>(images[i]);
    *n = static_cast<uint32_t>(images.size());
    return VK_SUCCESS;
}
VKAPI_ATTR void VKAPI_CALL vkDestroyImageView(VkDevice, VkImageView v, const VkAllocationCallbacks*) {
    if (v != VK_NULL_HANDLE && g_views.erase(num(v)) == 0) g_badDestroys++;
}
VKAPI_ATTR void VKAPI_CALL vkDestroyImage(VkDevice, VkImage i, const VkAllocationCallbacks*) {
    if (g_depth.erase(num(i)) == 0) g_badDestroys++;
}
}

void VulkanContext::createImage(uint32_t, uint32_t, VkFormat, VkImageTiling, VkImageUsageFlags, VkMemoryPropertyFlags,
                                VkImage& image, VkDeviceMemory& memory, const char*, int) {
    g_depth.insert(++g_last);
    image = handle<VkImage>(g_last);
    g_depth.insert(++g_last);
    memory = handle<VkDeviceMemory>(g_last);
}
VkImageView VulkanContext::createImageView(VkImage image, VkFormat, VkImageAspectFlags) {
    bool alive = g_depth.count(num(image)) != 0;
    for (const auto& s : g_swapchains)
        for (uint64_t i : s.second) alive = alive || i == num(image);
    if (!alive) g_deadViews++;
    g_views.insert(++g_last);
    return handle<VkImageView>(g_last);
}
void slVramLedgerNoteSwapchain(uint32_t, uint32_t, uint32_t, VkFormat) {}
void slVramLedgerFree(VkDevice, VkDeviceMemory m, const VkAllocationCallbacks*) {   // vram_ledger.h sends vkFreeMemory here
    if (g_depth.erase(num(m)) == 0) g_badDestroys++;
}
void r71_genlod_set_render_height(uint32_t) {}

// ---- the rows ----------------------------------------------------------------------------------------------------------------------
static int g_checks = 0, g_bad = 0;
static void check(bool ok, const char* what) {
    g_checks++;
    if (!ok) g_bad++;
    std::printf("[WINDOW-SIZE] %s %s\n", ok ? "ok  " : "FAIL", what);
}

// Nothing may point into a swapchain that is gone: no old images in the list and, after a rebuild, no views made from dead images.
static void checkNoSwapchain(const SwapchainManager& s, const char* where, bool afterRecreate) {
    char b[160];
    std::snprintf(b, sizeof(b), "%s: no swapchain is left or made", where);
    check(s.swapchain() == VK_NULL_HANDLE && g_swapchains.empty(), b);
    if (afterRecreate) {   // tryRecreate and cleanup make no views without a swapchain
        std::snprintf(b, sizeof(b), "%s: no view is made from an image of the destroyed swapchain (made: %d)", where, g_deadViews);
        check(g_deadViews == 0, b);
    }
    std::snprintf(b, sizeof(b), "%s: the image lists are empty", where);
    check(s.images().empty() && s.imageViews().empty() && s.overlayViews().empty(), b);
    g_deadViews = 0;
}
static void checkSwapchain(const SwapchainManager& s, uint32_t w, uint32_t h, const char* where) {
    char b[160];
    std::snprintf(b, sizeof(b), "%s: one swapchain of %ux%u, one view for each image", where, w, h);
    check(s.swapchain() != VK_NULL_HANDLE && g_swapchains.size() == 1 && s.presentExtent().width == w && s.presentExtent().height == h &&
          s.images().size() >= 2 && s.imageViews().size() == s.images().size() && g_deadViews == 0, b);
    g_deadViews = 0;
}

int main() {
    VulkanContext ctx;
    ctx.device = handle<VkDevice>(1);
    ctx.physicalDevice = handle<VkPhysicalDevice>(2);
    ctx.surface = handle<VkSurfaceKHR>(3);
    SwapchainManager s;
    s.init(&ctx, 800, 600, 800, 600);
    checkSwapchain(s, 800, 600, "start");

    g_area = {1024, 700};
    s.recreate(1024, 700, 1024, 700);
    checkSwapchain(s, 1024, 700, "a new size");

    g_area = {0, 0};                                  // minimized before the frame that uses the queued size
    s.recreate(900, 650, 900, 650);
    checkNoSwapchain(s, "minimized", true);

    g_area = {900, 650};
    check(s.tryRecreate(900, 650, 900, 650), "back from minimized: the rebuild works");
    checkSwapchain(s, 900, 650, "back from minimized");

    g_area = {900, 0};                                // only the title bar is left
    s.recreate(900, 3, 900, 3);
    checkNoSwapchain(s, "dragged up to the title bar", true);
    check(!s.tryRecreate(900, 3, 900, 3), "still only the title bar: the careful rebuild says no");

    g_area = {900, 400};
    s.recreate(900, 400, 900, 400);
    checkSwapchain(s, 900, 400, "dragged down again");

    g_surfaceGone = true;                             // the screen was switched away
    check(!s.tryRecreate(900, 650, 900, 650), "a surface that does not answer: the careful rebuild says no");
    checkNoSwapchain(s, "a surface that does not answer", false);
    g_surfaceGone = false;
    g_area = {900, 650};
    check(s.tryRecreate(900, 650, 997, 720), "a new surface: the rebuild works");
    checkSwapchain(s, 900, 650, "a new surface");
    check(s.renderExtent().width == 997 && s.renderExtent().height == 720, "a new surface: the scene is drawn at the size that was asked for");

    s.cleanup();
    checkNoSwapchain(s, "the end", false);
    check(g_views.empty() && g_depth.empty() && g_badDestroys == 0, "every view, depth image and its memory given back once, nothing twice");

    // A chosen render resolution: that height with the window's proportions.
    const auto is = [](RenderExtent e, uint32_t w, uint32_t h) { return e.width == w && e.height == h; };
    check(is(renderExtentFor(2560, 1440, 1080, 16384), 1920, 1080), "2560x1440 at 1080p is drawn at 1920x1080");
    check(is(renderExtentFor(3440, 1440, 1080, 16384), 2580, 1080), "3440x1440 at 1080p is drawn at 2580x1080");
    check(is(renderExtentFor(1920, 40, 0, 16384), 1920, 40), "Native = the window's own size");
    check(is(renderExtentFor(5760, 1080, 1440, 16384), 7680, 1440), "three screens side by side at 1440p are drawn at 7680x1440");
    // A strip: 1920x40 at 1080p would be 51,840 wide, 1920x85 at 1440p 47 million pixels.
    check(is(renderExtentFor(1920, 40, 1080, 32768), 8640, 180), "a strip of 1920x40 at 1080p stops at 8 times the height, same proportions");
    check(is(renderExtentFor(1920, 300, 1080, 4096), 4096, 640), "a card that stops at 4,096: 1920x300 at 1080p is drawn at 4096x640");
    check(is(renderExtentFor(1920, 40, 1080, 0), 8640, 180), "no limit known: 8 times the height still holds");
    bool within = true, shape = true;
    for (uint32_t chosen : {720u, 1080u, 1440u})
        for (uint32_t w : {1u, 640u, 1920u, 3840u, 7680u})
            for (uint32_t h = 1; h <= 2200; h++) {
                const RenderExtent e = renderExtentFor(w, h, chosen, 8192);
                within = within && e.width >= 1 && e.width <= 8192 && e.width <= 8 * chosen && e.height >= 1 && e.height <= chosen;
                // One side is at its limit and the other follows the window to within one pixel.
                const double off = e.height == chosen ? e.width - static_cast<double>(w) * chosen / h
                                                      : e.height - static_cast<double>(h) * e.width / w;
                shape = shape && (e.height == chosen || e.width == 8192 || e.width == 8 * chosen) && off > -1.0 && off < 1.0;
            }
    check(within, "33,000 window sizes: never wider than the card or 8:1, never higher than chosen, never empty");
    check(shape, "33,000 window sizes: as big as allowed, with the window's proportions");

    std::printf("WINDOW-SIZE-SELFTEST %s (%d checks, %d failed)\n", g_bad == 0 ? "PASS" : "FAIL", g_checks, g_bad);
    return g_bad == 0 ? 0 : 1;
}
