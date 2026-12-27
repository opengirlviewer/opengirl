#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkDestroyImage jr::objectDestroyImage
#define JR_vkDestroyImageView jr::objectDestroyView
#else
#define JR_vkDestroyImage vkDestroyImage
#define JR_vkDestroyImageView vkDestroyImageView
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "swapchain.h"
#include "mesh_decimate.h"  /* r71_genlod_set_render_height */
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)

#include <cstdio>
#include <algorithm>
#include <windows.h>

// Swapchain create / recreate log line. [ALPHA MUST R6] (lane-HP 2026-11-06, Envy [769606]): this runs on the
// render thread on every swapchain create / recreate (window-mode switch, resize, surface recovery); it used to
// fopen + fflush + fclose vulkan_init.log there, ungated. stderr is LOGQ's pipe (a writer thread owns the file), so
// the line still reaches the session log and the render thread never waits on the disk.
static void scLog(const char* msg) {
    fprintf(stderr, "[SWAPCHAIN] %s\n", msg);
    fflush(stderr);
    OutputDebugStringA(msg);
    OutputDebugStringA("\n");
}

// ---- present-path selectors (STALL348 rung #11b) --------------------------------
//
// WHY THESE EXIST. SUBMITLAT convicted the stall as PRE-EXECUTION: 98.9% of severe
// events sit between vkQueueSubmit returning and the GPU starting the command buffer
// (354 ms mean), with execution normal and post-execution ~0.5 ms. Phase 1 then
// refuted every measurable form of the paging explanation. WDDM will not schedule a
// DMA packet until its queue-level dependencies are satisfied, and for a windowed
// swapchain that includes the flip/present dependency -- which is exactly where the
// 354 ms would land. H4 was falsified INSIDE the command buffer; it was never tested
// at the packet-scheduling level. These two selectors make that testable without a
// recompile per arm.
//
// Both are SELECTORS whose default reproduces existing behaviour byte-for-byte, not
// features hidden behind a flag: unset => the historic IMMEDIATE-then-MAILBOX-then-FIFO
// preference and the historic caps.minImageCount+1 floor.
static VkPresentModeKHR scChoosePresentMode(const std::vector<VkPresentModeKHR>& pms) {
    auto has = [&](VkPresentModeKHR m) {
        for (auto pm : pms) if (pm == m) return true;
        return false;
    };
    const char* want = og_getenv("OPENGIRL_PRESENT_MODE");
    if (want && *want) {
        VkPresentModeKHR req = VK_PRESENT_MODE_MAX_ENUM_KHR;
        if (!_stricmp(want, "fifo"))          req = VK_PRESENT_MODE_FIFO_KHR;
        else if (!_stricmp(want, "mailbox"))  req = VK_PRESENT_MODE_MAILBOX_KHR;
        else if (!_stricmp(want, "immediate") || !_stricmp(want, "imm"))
                                              req = VK_PRESENT_MODE_IMMEDIATE_KHR;
        else if (!_stricmp(want, "fiforelaxed")) req = VK_PRESENT_MODE_FIFO_RELAXED_KHR;
        if (req != VK_PRESENT_MODE_MAX_ENUM_KHR && has(req)) {
            char b[160]; snprintf(b, sizeof(b), "[Swapchain] OPENGIRL_PRESENT_MODE=%s honoured", want);
            scLog(b); fprintf(stdout, "%s\n", b); fflush(stdout);
            return req;
        }
        char b[192];
        snprintf(b, sizeof(b), "[Swapchain] OPENGIRL_PRESENT_MODE=%s NOT AVAILABLE on this surface -- falling back to default preference", want);
        scLog(b); fprintf(stdout, "%s\n", b); fflush(stdout);
    }
    // Historic default: IMMEDIATE, then MAILBOX, then FIFO (always available).
    if (has(VK_PRESENT_MODE_IMMEDIATE_KHR)) return VK_PRESENT_MODE_IMMEDIATE_KHR;
    if (has(VK_PRESENT_MODE_MAILBOX_KHR))   return VK_PRESENT_MODE_MAILBOX_KHR;
    return VK_PRESENT_MODE_FIFO_KHR;
}

static uint32_t scChooseImageCount(const VkSurfaceCapabilitiesKHR& caps) {
    const uint32_t kMinImages = (uint32_t)kEngineFramesInFlight + 1u;
    uint32_t imgCount = caps.minImageCount + 1;
    if (imgCount < kMinImages) imgCount = kMinImages;
    /* PRESENT-SLACK (rung 12, 2026-09-09): on a hybrid-GPU laptop (panel on the iGPU, Vulkan on the dGPU)
     * the presentation engine holds swapchain images for 180-350 ms at a time (measured: mailbox ->
     * vkAcquire 179 ms; immediate -> the acquire semaphore stalls the frame submit 300 ms; FIFO -> 165
     * ms/frame). Nothing else moved it (GPU-preference exports, per-app Windows preference, the NVIDIA
     * DXGI-layered present method: all null); images did, dose-response: 3 -> 6 -> 8 cut >150 ms frames 32-48 -> 25/16 -> 11,
     * p99 204-276 -> 149/124 -> 116 on TestVenue 95-av. Extra images cost VRAM only (1080p RGBA8 = 8 MB each) and are
     * byte-identical in behaviour where the presentation engine returns images promptly (desktop).
     * OPENGIRL_SWAP_IMAGES still overrides (never below the floor); maxImageCount still clamps. */
    const uint32_t kPresentSlack = (uint32_t)kEngineFramesInFlight + 6u;
    if (imgCount < kPresentSlack) imgCount = kPresentSlack;

    if (const char* want = og_getenv("OPENGIRL_SWAP_IMAGES")) {
        long req = strtol(want, nullptr, 10);
        // REFUSE to go below kEngineFramesInFlight+1. At imgCount ==
        // kEngineFramesInFlight the one-frame acquire slack disappears and the
        // documented per-frame-vs-per-image _renderFinishedSemaphores race goes live
        // (VUID-vkQueuePresentKHR-pWaitSemaphores-01294, see the FIF-arm audit note
        // below). An experiment must not silently arm a known defect and then report
        // whatever numbers fall out; the downward arm is unavailable until that
        // semaphore defect is actually fixed.
        if (req > 0 && (uint32_t)req < kMinImages) {
            char b[224];
            snprintf(b, sizeof(b), "[Swapchain] OPENGIRL_SWAP_IMAGES=%ld REFUSED: below the clock+1 floor of %u would arm the known VUID-01294 semaphore race; keeping %u",
                     req, kMinImages, imgCount);
            scLog(b); fprintf(stdout, "%s\n", b); fflush(stdout);
        } else if (req > 0) {
            imgCount = (uint32_t)req;
            char b[160]; snprintf(b, sizeof(b), "[Swapchain] OPENGIRL_SWAP_IMAGES=%ld honoured", req);
            scLog(b); fprintf(stdout, "%s\n", b); fflush(stdout);
        }
    }
    if (caps.maxImageCount > 0 && imgCount > caps.maxImageCount) imgCount = caps.maxImageCount;
    return imgCount;
}

void SwapchainManager::init(VulkanContext* ctx,
                            uint32_t presentWidth, uint32_t presentHeight,
                            uint32_t renderWidth, uint32_t renderHeight) {
    _ctx = ctx;
    _renderExtent = {renderWidth, renderHeight};
    initSwapchain(presentWidth, presentHeight);
    // [STARTUP-RENDER-EXTENT] (lane-BUG 2026-11-18, Envy READ 80EBB5DB F1). A native request (render == present, as
    // VulkanEngine::init passes the config size twice) means "render at the present size". initSwapchain clamps the
    // PRESENT extent to the surface (a live launch's windowed-load window is smaller than the monitor-sized config);
    // the render extent follows that clamp here, before the depth image and every render-sized target are made.
    // A 0x0 transient (no swapchain made) keeps the request. Startup only: recreate / tryRecreate already pass
    // desiredRenderExtent(present), which is the present size for Native.
    if (renderWidth == presentWidth && renderHeight == presentHeight &&
        _swapchainExtent.width > 0 && _swapchainExtent.height > 0 &&
        (_swapchainExtent.width != renderWidth || _swapchainExtent.height != renderHeight)) {
        char buf[160];
        snprintf(buf, sizeof(buf), "[STARTUP-RENDER-EXTENT] render follows present: requested=%ux%u render=%ux%u",
                 renderWidth, renderHeight, _swapchainExtent.width, _swapchainExtent.height);
        scLog(buf);
        _renderExtent = _swapchainExtent;
    }
    r71_genlod_set_render_height(_renderExtent.height);   // after the clamp: theta* scales with the height drawn
    initImageViews();
    initDepthResources();
}

void SwapchainManager::cleanup() {
    VkDevice device = _ctx->device;

    if (_depthImageView != VK_NULL_HANDLE)
        JR_vkDestroyImageView(device, _depthImageView, nullptr);
    _depthImageView = VK_NULL_HANDLE;
    if (_depthImage != VK_NULL_HANDLE) {
        JR_vkDestroyImage(device, _depthImage, nullptr);
        vkFreeMemory(device, _depthImageMemory, nullptr);
    }
    _depthImage = VK_NULL_HANDLE;
    _depthImageMemory = VK_NULL_HANDLE;

    for (auto iv : _swapchainImageViews)
        JR_vkDestroyImageView(device, iv, nullptr);
    _swapchainImageViews.clear();

    for (auto iv : _overlayViews)
        JR_vkDestroyImageView(device, iv, nullptr);
    _overlayViews.clear();

    if (_swapchain != VK_NULL_HANDLE)
        #ifdef JOINT_NATIVE_RECORDER
        jr::objectRetireSwapchain(jr::bits(_swapchain));
#endif
        vkDestroySwapchainKHR(device, _swapchain, nullptr);
    _swapchain = VK_NULL_HANDLE;
    // Its images went with it. A rebuild that makes no swapchain (the window has no area) goes on to
    // initImageViews, which must not find them.
    _swapchainImages.clear();
}

void SwapchainManager::recreate(uint32_t presentWidth, uint32_t presentHeight,
                                uint32_t renderWidth, uint32_t renderHeight) {
    cleanup();
    _renderExtent = {renderWidth, renderHeight};
    r71_genlod_set_render_height(renderHeight);
    initSwapchain(presentWidth, presentHeight);
    initImageViews();
    initDepthResources();
}

bool SwapchainManager::tryRecreate(uint32_t presentWidth, uint32_t presentHeight,
                                   uint32_t renderWidth, uint32_t renderHeight) {
    cleanup();
    _renderExtent = {renderWidth, renderHeight};
    r71_genlod_set_render_height(renderHeight);
    if (!tryInitSwapchain(presentWidth, presentHeight)) {
        scLog("[Swapchain] tryRecreate: tryInitSwapchain failed, staying in lost state");
        return false;
    }
    initImageViews();
    initDepthResources();
    return true;
}

bool SwapchainManager::tryInitSwapchain(uint32_t width, uint32_t height) {
    // KVM-safe version of initSwapchain: returns false on Vulkan errors instead of aborting.
    scLog("[Swapchain-KVM] Querying surface capabilities...");

    VkSurfaceCapabilitiesKHR caps;
    VkResult r = vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx->physicalDevice, _ctx->surface, &caps);
    if (r != VK_SUCCESS) {
        char buf[128]; snprintf(buf, sizeof(buf), "[Swapchain-KVM] surface caps failed: %d", (int)r);
        scLog(buf);
        return false;
    }

    uint32_t fmtCount = 0;
    r = vkGetPhysicalDeviceSurfaceFormatsKHR(_ctx->physicalDevice, _ctx->surface, &fmtCount, nullptr);
    if (r != VK_SUCCESS || fmtCount == 0) {
        char buf[128]; snprintf(buf, sizeof(buf), "[Swapchain-KVM] surface formats query failed: %d count=%u", (int)r, fmtCount);
        scLog(buf);
        return false;
    }

    std::vector<VkSurfaceFormatKHR> formats(fmtCount);
    r = vkGetPhysicalDeviceSurfaceFormatsKHR(_ctx->physicalDevice, _ctx->surface, &fmtCount, formats.data());
    if (r != VK_SUCCESS) {
        char buf[128]; snprintf(buf, sizeof(buf), "[Swapchain-KVM] surface formats fetch failed: %d", (int)r);
        scLog(buf);
        return false;
    }

    VkSurfaceFormatKHR chosenFmt = formats[0];
    for (auto& f : formats) {
        if (f.format == VK_FORMAT_B8G8R8A8_SRGB && f.colorSpace == VK_COLOR_SPACE_SRGB_NONLINEAR_KHR) {
            chosenFmt = f; break;
        }
    }

    uint32_t pmCount = 0;
    r = vkGetPhysicalDeviceSurfacePresentModesKHR(_ctx->physicalDevice, _ctx->surface, &pmCount, nullptr);
    if (r != VK_SUCCESS) {
        char buf[128]; snprintf(buf, sizeof(buf), "[Swapchain-KVM] present modes query failed: %d", (int)r);
        scLog(buf);
        return false;
    }

    std::vector<VkPresentModeKHR> pms(pmCount);
    r = vkGetPhysicalDeviceSurfacePresentModesKHR(_ctx->physicalDevice, _ctx->surface, &pmCount, pms.data());
    if (r != VK_SUCCESS) {
        char buf[128]; snprintf(buf, sizeof(buf), "[Swapchain-KVM] present modes fetch failed: %d", (int)r);
        scLog(buf);
        return false;
    }
    // P12e-perf: Try IMMEDIATE first (eliminates vsync/WDDM fence stalls),
    // then MAILBOX, then fall back to FIFO (guaranteed available).
    // Default preference unchanged; now overridable -- see scChoosePresentMode.
    VkPresentModeKHR chosenPM = scChoosePresentMode(pms);

    // Use requested dimensions clamped to surface limits (ignore caps.currentExtent
    // which may report a smaller size due to DPI scaling or compositor quirks).
    VkExtent2D extent;
    extent.width  = std::max(caps.minImageExtent.width,  std::min(caps.maxImageExtent.width,  width));
    extent.height = std::max(caps.minImageExtent.height, std::min(caps.maxImageExtent.height, height));

    // Guard against 0x0 extent (can happen during refresh rate transitions)
    if (extent.width == 0 || extent.height == 0) {
        scLog("[Swapchain-KVM] Extent is 0x0 — skipping creation (transient surface state)");
        return false;
    }

    // P12d-perf: Request at least one more image than the engine has frames in flight,
    // to prevent present-queue back-pressure that causes vkQueueSubmit stalls on WDDM.
    //
    // FIF-arm audit 2026-07-30: this floor was the literal 3, chosen when the clock was
    // 2. Image count and frame clock ARE different quantities, so the literal was not
    // itself wrong — but at clock=3 it made imageCount == kEngineFramesInFlight exactly,
    // which removes the one-frame acquire slack that currently masks a real defect:
    // _renderFinishedSemaphores is sized and indexed PER FRAME SLOT while it is waited
    // on by vkQueuePresentKHR, whose completion is tied to the IMAGE. With slack, the
    // acquire throttle makes reuse of a semaphore slot safe in practice; without it the
    // signal/wait race is live (VUID-vkQueuePresentKHR-pWaitSemaphores-01294).
    // Deriving the floor as clock+1 keeps the existing relationship at ANY depth and is
    // byte-identical at clock=2 (2+1 == 3). The underlying per-frame-vs-per-image
    // semaphore defect is NOT fixed here — see the commit message; it wants
    // _renderFinishedSemaphores sized by swapchain image count and indexed by
    // acquiredImageIndex, which is a real change and not an experiment-branch lever.
    // Floor and clamp unchanged; now overridable upward -- see scChooseImageCount.
    uint32_t imgCount = scChooseImageCount(caps);

    {
        char buf[256];
        snprintf(buf, sizeof(buf), "[Swapchain-KVM] Creating: extent=%ux%u imgCount=%u presentMode=%d (0=IMM,1=MBOX,2=FIFO)",
                extent.width, extent.height, imgCount, (int)chosenPM);
        scLog(buf);
        // C1 instrument fix (2026-07-29): the scLog line above goes to vulkan_init.log on a
        // SECOND FILE* while vk_engine.cpp's g_initLog holds the same file open "w" -- the
        // independent file positions mean g_initLog's later buffered writes overwrite it, so
        // no presentMode witness has ever survived to any run log. Print to stdout too.
        fprintf(stdout, "[Swapchain-KVM] presentMode=%s extent=%ux%u imgCount=%u\n",
                chosenPM == VK_PRESENT_MODE_IMMEDIATE_KHR ? "IMMEDIATE" :
                chosenPM == VK_PRESENT_MODE_MAILBOX_KHR   ? "MAILBOX"   :
                chosenPM == VK_PRESENT_MODE_FIFO_KHR      ? "FIFO"      : "OTHER",
                extent.width, extent.height, imgCount);
        fflush(stdout);
    }

    VkSwapchainCreateInfoKHR ci = {};
    ci.sType = VK_STRUCTURE_TYPE_SWAPCHAIN_CREATE_INFO_KHR;
    ci.surface = _ctx->surface;
    ci.minImageCount = imgCount;
    ci.imageFormat = chosenFmt.format;
    ci.imageColorSpace = chosenFmt.colorSpace;
    ci.imageExtent = extent;
    ci.imageArrayLayers = 1;
    ci.imageUsage = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
                    VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
                    VK_IMAGE_USAGE_TRANSFER_DST_BIT;
    ci.imageSharingMode = VK_SHARING_MODE_EXCLUSIVE;
    ci.preTransform = caps.currentTransform;
    ci.compositeAlpha = VK_COMPOSITE_ALPHA_OPAQUE_BIT_KHR;
    ci.presentMode = chosenPM;
    ci.clipped = VK_TRUE;

    // UI gamma fix: mutable-format swapchain so the ImGui overlay can render
    // through a UNORM alias of the sRGB image (no double sRGB-encode).
    VkFormat viewFormats[2] = { VK_FORMAT_B8G8R8A8_SRGB, VK_FORMAT_B8G8R8A8_UNORM };
    VkImageFormatListCreateInfo fmtList = {};
    if (_ctx->swapchainMutableFormat && chosenFmt.format == VK_FORMAT_B8G8R8A8_SRGB) {
        ci.flags |= VK_SWAPCHAIN_CREATE_MUTABLE_FORMAT_BIT_KHR;
        fmtList.sType = VK_STRUCTURE_TYPE_IMAGE_FORMAT_LIST_CREATE_INFO;
        fmtList.viewFormatCount = 2;
        fmtList.pViewFormats = viewFormats;
        ci.pNext = &fmtList;
        _overlayFormat = VK_FORMAT_B8G8R8A8_UNORM;
        scLog("[Swapchain-KVM] mutable-format ON: overlay renders via B8G8R8A8_UNORM view");
    } else {
        _overlayFormat = chosenFmt.format;
    }

    VkResult scResult = vkCreateSwapchainKHR(_ctx->device, &ci, nullptr, &_swapchain);
    if (scResult != VK_SUCCESS) {
        char buf[128]; snprintf(buf, sizeof(buf), "[Swapchain-KVM] vkCreateSwapchainKHR failed: %d", (int)scResult);
        scLog(buf);
        _swapchain = VK_NULL_HANDLE;
        return false;
    }
    _swapchainFormat = chosenFmt.format;
    _swapchainExtent = extent;

    uint32_t scImgCount = 0;
    vkGetSwapchainImagesKHR(_ctx->device, _swapchain, &scImgCount, nullptr);
    _swapchainImages.resize(scImgCount);
    #ifdef JOINT_NATIVE_RECORDER
    auto jrImagesResult=vkGetSwapchainImagesKHR(_ctx->device, _swapchain, &scImgCount, _swapchainImages.data());
    jr::objectSwapchainImages(jr::bits(_swapchain),jrImagesResult,scImgCount,_swapchainImages.data(),_swapchainFormat,_swapchainExtent);
#else
    vkGetSwapchainImagesKHR(_ctx->device, _swapchain, &scImgCount, _swapchainImages.data());
#endif

    {
        char buf[256];
        snprintf(buf, sizeof(buf), "[Swapchain-KVM] Created: %ux%u, %u images, format=%d",
                extent.width, extent.height, scImgCount, chosenFmt.format);
        scLog(buf);
    }
    // [VRAM-LEDGER] swapchain images are allocated by the DRIVER inside
    // vkCreateSwapchainKHR and are never handed to us as a VkDeviceMemory, so
    // the ledger's interposition cannot see them — yet they are real bytes
    // against the same device budget. Record the analytic footprint so they are
    // a NAMED row instead of silently inflating the closing residual.
    slVramLedgerNoteSwapchain(scImgCount, extent.width, extent.height, chosenFmt.format);
    return true;
}

void SwapchainManager::initSwapchain(uint32_t width, uint32_t height) {
    scLog("[Swapchain] Querying surface capabilities...");

    VkSurfaceCapabilitiesKHR caps;
    VK_CHECK(vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx->physicalDevice, _ctx->surface, &caps));

    {
        char buf[256];
        snprintf(buf, sizeof(buf), "[Swapchain] caps: minImg=%u maxImg=%u curExtent=%ux%u",
                caps.minImageCount, caps.maxImageCount,
                caps.currentExtent.width, caps.currentExtent.height);
        scLog(buf);
    }

    uint32_t fmtCount = 0;
    VK_CHECK(vkGetPhysicalDeviceSurfaceFormatsKHR(_ctx->physicalDevice, _ctx->surface, &fmtCount, nullptr));

    {
        char buf[128];
        snprintf(buf, sizeof(buf), "[Swapchain] %u surface formats available", fmtCount);
        scLog(buf);
    }

    if (fmtCount == 0) {
        scLog("[Swapchain] FATAL: No surface formats!");
        startfail::beforeAbort(VK_ERROR_FORMAT_NOT_SUPPORTED);
        abort();
    }

    std::vector<VkSurfaceFormatKHR> formats(fmtCount);
    VK_CHECK(vkGetPhysicalDeviceSurfaceFormatsKHR(_ctx->physicalDevice, _ctx->surface, &fmtCount, formats.data()));

    VkSurfaceFormatKHR chosenFmt = formats[0];
    for (auto& f : formats) {
        if (f.format == VK_FORMAT_B8G8R8A8_SRGB && f.colorSpace == VK_COLOR_SPACE_SRGB_NONLINEAR_KHR) {
            chosenFmt = f; break;
        }
    }

    {
        char buf[128];
        snprintf(buf, sizeof(buf), "[Swapchain] Chosen format=%d colorSpace=%d", chosenFmt.format, chosenFmt.colorSpace);
        scLog(buf);
    }

    uint32_t pmCount = 0;
    VK_CHECK(vkGetPhysicalDeviceSurfacePresentModesKHR(_ctx->physicalDevice, _ctx->surface, &pmCount, nullptr));

    std::vector<VkPresentModeKHR> pms(pmCount);
    VK_CHECK(vkGetPhysicalDeviceSurfacePresentModesKHR(_ctx->physicalDevice, _ctx->surface, &pmCount, pms.data()));
    // P12e-perf: Try IMMEDIATE first (eliminates vsync/WDDM fence stalls),
    // then MAILBOX, then fall back to FIFO (guaranteed available).
    // Default preference unchanged; now overridable -- see scChoosePresentMode.
    VkPresentModeKHR chosenPM = scChoosePresentMode(pms);

    // Use requested dimensions clamped to surface limits (ignore caps.currentExtent
    // which may report a smaller size due to DPI scaling or compositor quirks).
    VkExtent2D extent;
    extent.width  = std::max(caps.minImageExtent.width,  std::min(caps.maxImageExtent.width,  width));
    extent.height = std::max(caps.minImageExtent.height, std::min(caps.maxImageExtent.height, height));

    // Guard against 0x0 extent (can happen during refresh rate transitions)
    if (extent.width == 0 || extent.height == 0) {
        scLog("[Swapchain] Extent is 0x0 — skipping creation (transient surface state)");
        return;
    }

    // P12d-perf: Request at least one more image than the engine has frames in flight,
    // to prevent present-queue back-pressure that causes vkQueueSubmit stalls on WDDM.
    //
    // FIF-arm audit 2026-07-30: this floor was the literal 3, chosen when the clock was
    // 2. Image count and frame clock ARE different quantities, so the literal was not
    // itself wrong — but at clock=3 it made imageCount == kEngineFramesInFlight exactly,
    // which removes the one-frame acquire slack that currently masks a real defect:
    // _renderFinishedSemaphores is sized and indexed PER FRAME SLOT while it is waited
    // on by vkQueuePresentKHR, whose completion is tied to the IMAGE. With slack, the
    // acquire throttle makes reuse of a semaphore slot safe in practice; without it the
    // signal/wait race is live (VUID-vkQueuePresentKHR-pWaitSemaphores-01294).
    // Deriving the floor as clock+1 keeps the existing relationship at ANY depth and is
    // byte-identical at clock=2 (2+1 == 3). The underlying per-frame-vs-per-image
    // semaphore defect is NOT fixed here — see the commit message; it wants
    // _renderFinishedSemaphores sized by swapchain image count and indexed by
    // acquiredImageIndex, which is a real change and not an experiment-branch lever.
    // Floor and clamp unchanged; now overridable upward -- see scChooseImageCount.
    uint32_t imgCount = scChooseImageCount(caps);

    {
        char buf[256];
        snprintf(buf, sizeof(buf), "[Swapchain] Creating: extent=%ux%u imgCount=%u presentMode=%d (0=IMM,1=MBOX,2=FIFO)",
                extent.width, extent.height, imgCount, (int)chosenPM);
        scLog(buf);
        // C1 instrument fix (2026-07-29): same overwrite hazard as the KVM path above --
        // vulkan_init.log is opened "w" by g_initLog and "a" by scLog, so this witness never
        // survived. stdout is the run log the drivers actually capture and grep.
        fprintf(stdout, "[Swapchain] presentMode=%s extent=%ux%u imgCount=%u\n",
                chosenPM == VK_PRESENT_MODE_IMMEDIATE_KHR ? "IMMEDIATE" :
                chosenPM == VK_PRESENT_MODE_MAILBOX_KHR   ? "MAILBOX"   :
                chosenPM == VK_PRESENT_MODE_FIFO_KHR      ? "FIFO"      : "OTHER",
                extent.width, extent.height, imgCount);
        fflush(stdout);
    }

    VkSwapchainCreateInfoKHR ci = {};
    ci.sType = VK_STRUCTURE_TYPE_SWAPCHAIN_CREATE_INFO_KHR;
    ci.surface = _ctx->surface;
    ci.minImageCount = imgCount;
    ci.imageFormat = chosenFmt.format;
    ci.imageColorSpace = chosenFmt.colorSpace;
    ci.imageExtent = extent;
    ci.imageArrayLayers = 1;
    ci.imageUsage = VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT |
                    VK_IMAGE_USAGE_TRANSFER_SRC_BIT |
                    VK_IMAGE_USAGE_TRANSFER_DST_BIT;
    ci.imageSharingMode = VK_SHARING_MODE_EXCLUSIVE;
    ci.preTransform = caps.currentTransform;
    ci.compositeAlpha = VK_COMPOSITE_ALPHA_OPAQUE_BIT_KHR;
    ci.presentMode = chosenPM;
    ci.clipped = VK_TRUE;

    // UI gamma fix: mutable-format swapchain so the ImGui overlay can render
    // through a UNORM alias of the sRGB image (no double sRGB-encode).
    VkFormat viewFormats[2] = { VK_FORMAT_B8G8R8A8_SRGB, VK_FORMAT_B8G8R8A8_UNORM };
    VkImageFormatListCreateInfo fmtList = {};
    if (_ctx->swapchainMutableFormat && chosenFmt.format == VK_FORMAT_B8G8R8A8_SRGB) {
        ci.flags |= VK_SWAPCHAIN_CREATE_MUTABLE_FORMAT_BIT_KHR;
        fmtList.sType = VK_STRUCTURE_TYPE_IMAGE_FORMAT_LIST_CREATE_INFO;
        fmtList.viewFormatCount = 2;
        fmtList.pViewFormats = viewFormats;
        ci.pNext = &fmtList;
        _overlayFormat = VK_FORMAT_B8G8R8A8_UNORM;
        scLog("[Swapchain] mutable-format ON: overlay renders via B8G8R8A8_UNORM view");
    } else {
        _overlayFormat = chosenFmt.format;
    }

    VkResult scResult = vkCreateSwapchainKHR(_ctx->device, &ci, nullptr, &_swapchain);
    {
        char buf[128];
        snprintf(buf, sizeof(buf), "[Swapchain] vkCreateSwapchainKHR returned %d", (int)scResult);
        scLog(buf);
    }
    VK_CHECK(scResult);  // abort if not VK_SUCCESS
    _swapchainFormat = chosenFmt.format;
    _swapchainExtent = extent;

    uint32_t scImgCount = 0;
    vkGetSwapchainImagesKHR(_ctx->device, _swapchain, &scImgCount, nullptr);
    _swapchainImages.resize(scImgCount);
    #ifdef JOINT_NATIVE_RECORDER
    auto jrImagesResult=vkGetSwapchainImagesKHR(_ctx->device, _swapchain, &scImgCount, _swapchainImages.data());
    jr::objectSwapchainImages(jr::bits(_swapchain),jrImagesResult,scImgCount,_swapchainImages.data(),_swapchainFormat,_swapchainExtent);
#else
    vkGetSwapchainImagesKHR(_ctx->device, _swapchain, &scImgCount, _swapchainImages.data());
#endif

    {
        char buf[128];
        snprintf(buf, sizeof(buf), "[Swapchain] Created: %ux%u, %u images, format=%d",
                extent.width, extent.height, scImgCount, chosenFmt.format);
        scLog(buf);
    }
    // [VRAM-LEDGER] the engine has TWO swapchain-creation paths and either can
    // be the live one, so both record. The ledger stores (not accumulates) this
    // value, so a recreate on resize replaces the old footprint rather than
    // double-counting it.
    slVramLedgerNoteSwapchain(scImgCount, extent.width, extent.height, chosenFmt.format);
}

void SwapchainManager::initImageViews() {
    _swapchainImageViews.resize(_swapchainImages.size());
    for (size_t i = 0; i < _swapchainImages.size(); i++) {
        _swapchainImageViews[i] = _ctx->createImageView(_swapchainImages[i], _swapchainFormat,
                                                   VK_IMAGE_ASPECT_COLOR_BIT);
    }
    // UI gamma fix: UNORM aliases for the overlay pass (mutable-format only).
    _overlayViews.clear();
    if (_overlayFormat != VK_FORMAT_UNDEFINED && _overlayFormat != _swapchainFormat) {
        _overlayViews.resize(_swapchainImages.size());
        for (size_t i = 0; i < _swapchainImages.size(); i++) {
            _overlayViews[i] = _ctx->createImageView(_swapchainImages[i], _overlayFormat,
                                                     VK_IMAGE_ASPECT_COLOR_BIT);
        }
    }
}

void SwapchainManager::initDepthResources() {
    _ctx->createImage(_renderExtent.width, _renderExtent.height, _ctx->depthFormat,
                VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_DEPTH_STENCIL_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                _depthImage, _depthImageMemory);
    _depthImageView = _ctx->createImageView(_depthImage, _ctx->depthFormat, VK_IMAGE_ASPECT_DEPTH_BIT);
}
