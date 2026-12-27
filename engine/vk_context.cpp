#ifdef JOINT_NATIVE_RECORDER
#define JR_vkQueueWaitIdle jr::objectQueueIdle
#else
#define JR_vkQueueWaitIdle vkQueueWaitIdle
#endif
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkBeginCommandBuffer jr::vkBegin
#define JR_vkEndCommandBuffer jr::vkEnd
#define JR_vkQueueSubmit jr::objectTransferSubmit
#define JR_vkWaitForFences jr::objectTransferWait
#else
#define JR_vkBeginCommandBuffer vkBeginCommandBuffer
#define JR_vkEndCommandBuffer vkEndCommandBuffer
#define JR_vkQueueSubmit vkQueueSubmit
#define JR_vkWaitForFences vkWaitForFences
#endif
#include "tests/material_oracle/joint_objects.h"
#include "tests/material_oracle/joint_resource_prelude.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCmdPipelineBarrier jr::resourcePreludeBarrier
#endif
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateShaderModule jr::resourceCreateShader
#endif
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkCreateBuffer jr::objectCreateBuffer
#define JR_vkCreateImage jr::objectCreateImage
#define JR_vkCreateImageView jr::objectCreateView
#define JR_vkDestroyBuffer jr::objectDestroyBuffer
#define JR_vkDestroyImage jr::objectDestroyImage
#define JR_vkDestroyImageView jr::objectDestroyView
#else
#define JR_vkCreateBuffer vkCreateBuffer
#define JR_vkCreateImage vkCreateImage
#define JR_vkCreateImageView vkCreateImageView
#define JR_vkDestroyBuffer vkDestroyBuffer
#define JR_vkDestroyImage vkDestroyImage
#define JR_vkDestroyImageView vkDestroyImageView
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "vk_context.h"
#include "gpu_forensics.h" // TDR-HUNT: address-binding reports arrive on the debug callback
#include "submit_census.h" // V1-f: aux vkQueueSubmit census (board 2026-08-10  4.1)

#include <windows.h>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include <fstream>
#include <algorithm>
#include <atomic>
#include "log_mask.h"
#include "user_paths.h"

static std::atomic<uint32_t> g_validationErrorCount{0};

// ======================================================================
// Free functions
// ======================================================================

std::string getExeDir() {
    wchar_t path[MAX_PATH];
    const DWORD n = GetModuleFileNameW(nullptr, path, MAX_PATH);
    std::string s = bgPathFromWide(std::wstring(path, n));
    auto pos = s.find_last_of("\\/");
    return (pos != std::string::npos) ? s.substr(0, pos) : ".";
}

bool isLayerAvailable(const char* layerName) {
    uint32_t count = 0;
    vkEnumerateInstanceLayerProperties(&count, nullptr);
    std::vector<VkLayerProperties> layers(count);
    vkEnumerateInstanceLayerProperties(&count, layers.data());
    for (auto& l : layers) {
        if (strcmp(l.layerName, layerName) == 0) return true;
    }
    return false;
}

VKAPI_ATTR VkBool32 VKAPI_CALL vulkanDebugCallback(
    VkDebugUtilsMessageSeverityFlagBitsEXT severity,
    VkDebugUtilsMessageTypeFlagsEXT type,
    const VkDebugUtilsMessengerCallbackDataEXT* data,
    void* /*userData*/)
{
    // TDR-HUNT 2026-08-04: address-binding reports ride this same callback under
    // their own message type at INFO severity. They are DATA, not diagnostics —
    // record them into the ring and return immediately so they neither print nor
    // count as validation errors. Everything else behaves exactly as before.
    if (type & VK_DEBUG_UTILS_MESSAGE_TYPE_DEVICE_ADDRESS_BINDING_BIT_EXT) {
        gpufx::recordAddressBinding(data);
        return VK_FALSE;
    }
    if (severity >= VK_DEBUG_UTILS_MESSAGE_SEVERITY_WARNING_BIT_EXT) {
        fprintf(stderr, "[Vulkan] %s\n", data->pMessage);
        g_validationErrorCount.fetch_add(1, std::memory_order_relaxed);
    }
    return VK_FALSE;
}

uint32_t getValidationErrorCount() { return g_validationErrorCount.load(std::memory_order_relaxed); }
void resetValidationErrorCount() { g_validationErrorCount.store(0, std::memory_order_relaxed); }

// ======================================================================
// VulkanContext helper methods
// ======================================================================

uint32_t VulkanContext::findMemoryType(uint32_t typeFilter, VkMemoryPropertyFlags properties) {
    // [VRAM-LEDGER] hand the ledger the memory-type table it needs to classify
    // each recorded allocation as DEVICE_LOCAL or host. Done here because every
    // allocation path in the engine resolves its memory type through this
    // function first, so the table is bound before it can ever be needed. The
    // call is idempotent and returns immediately after the first time; there is
    // no ordering hazard either way, since the ledger stores raw memory-type
    // indices and resolves the DEVICE_LOCAL split at report time.
    slVramLedgerBindPhysicalDevice(physicalDevice);

    VkPhysicalDeviceMemoryProperties memProps;
    vkGetPhysicalDeviceMemoryProperties(physicalDevice, &memProps);
    for (uint32_t i = 0; i < memProps.memoryTypeCount; i++) {
        if ((typeFilter & (1 << i)) &&
            (memProps.memoryTypes[i].propertyFlags & properties) == properties) {
#ifdef JOINT_NATIVE_RECORDER
            jr::resourcePreludeMemoryType(i,memProps.memoryTypes[i].propertyFlags);
#endif
            return i;
        }
    }
    fprintf(stderr, "Failed to find suitable memory type.\n");
    startfail::beforeAbort(VK_ERROR_FEATURE_NOT_PRESENT);
    abort();
}

void VulkanContext::createVkBuffer(VkDeviceSize size, VkBufferUsageFlags usage,
                                   VkMemoryPropertyFlags properties,
                                   VkBuffer& buffer, VkDeviceMemory& memory,
                                   const char* _vlFile, int _vlLine) {
    VkBufferCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    ci.size = size;
    ci.usage = usage;
    ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    VK_CHECK(JR_vkCreateBuffer(device, &ci, nullptr, &buffer));

    VkMemoryRequirements reqs;
    vkGetBufferMemoryRequirements(device, buffer, &reqs);

    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = reqs.size;
    ai.memoryTypeIndex = findMemoryType(reqs.memoryTypeBits, properties);
    // BUG-1 instrumentation (BoxName-hardening): on an allocation failure the bare
    // VK_CHECK abort()s with only "vk_context.cpp:87", which does not say WHICH
    // logical buffer ran out of memory at peak density. Log the logical allocation
    // (size / usage / memory-property flags) just before aborting so the TestVenue OOM is
    // pinpointed at runtime (mesh VB/IB staging = TRANSFER_SRC+HOST_VISIBLE, an SSBO =
    // STORAGE_BUFFER, a pool/atlas block = large size, etc.). Zero behavior change on
    // success; one diagnostic line on the (currently fatal) failure path.
    {
        VkResult _allocRes = vkAllocateMemory(device, &ai, nullptr, &memory);
        if (_allocRes != VK_SUCCESS) {
            fprintf(stderr,
                "[VkAlloc-OOM] createVkBuffer FAILED res=%d reqSize=%llu reqBytes=%llu "
                "usage=0x%08x props=0x%08x memTypeIdx=%u\n",
                (int)_allocRes,
                (unsigned long long)size, (unsigned long long)reqs.size,
                (unsigned)usage, (unsigned)properties, ai.memoryTypeIndex);
        }
        VK_CHECK(_allocRes);
    }
    // [VRAM-LEDGER] re-bill from this chokepoint to whichever line asked for the
    // buffer. Conserves cumulative bytes; see vram_ledger.h.
    slVramLedgerReattribute(memory, _vlFile, _vlLine);
    VK_CHECK(vkBindBufferMemory(device, buffer, memory, 0));
#ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeMemory(buffer,memory,ai.allocationSize,ai.memoryTypeIndex,0);
#endif
}

// BoxName-hardening BUG-1: OOM-graceful buffer create. See header comment. Mirrors
// createVkBuffer's SUCCESS path exactly (same create-info / findMemoryType / bind) so a
// caller that aborts on failure (the flag-off path) is byte-equivalent to createVkBuffer;
// the only divergence is that an OUT_OF_*_MEMORY result is returned (with full cleanup)
// rather than aborted.
static inline bool vkIsOOM(VkResult r) {
    return r == VK_ERROR_OUT_OF_DEVICE_MEMORY || r == VK_ERROR_OUT_OF_HOST_MEMORY;
}

VkResult VulkanContext::tryCreateVkBuffer(VkDeviceSize size, VkBufferUsageFlags usage,
                                          VkMemoryPropertyFlags properties,
                                          VkBuffer& buffer, VkDeviceMemory& memory,
                                          const char* _vlFile, int _vlLine) {
    buffer = VK_NULL_HANDLE;
    memory = VK_NULL_HANDLE;

    VkBufferCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    ci.size = size;
    ci.usage = usage;
    ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    VkResult cr = JR_vkCreateBuffer(device, &ci, nullptr, &buffer);
    if (cr != VK_SUCCESS) {
        buffer = VK_NULL_HANDLE;
        if (vkIsOOM(cr)) return cr;
        VK_CHECK(cr);  // non-OOM => fatal, abort (matches createVkBuffer)
    }

    VkMemoryRequirements reqs;
    vkGetBufferMemoryRequirements(device, buffer, &reqs);

    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = reqs.size;
    ai.memoryTypeIndex = findMemoryType(reqs.memoryTypeBits, properties);
    VkResult ar = vkAllocateMemory(device, &ai, nullptr, &memory);
    if (ar != VK_SUCCESS) {
        fprintf(stderr,
            "[VkAlloc-OOM] tryCreateVkBuffer FAILED res=%d reqSize=%llu reqBytes=%llu "
            "usage=0x%08x props=0x%08x memTypeIdx=%u\n",
            (int)ar, (unsigned long long)size, (unsigned long long)reqs.size,
            (unsigned)usage, (unsigned)properties, ai.memoryTypeIndex);
        JR_vkDestroyBuffer(device, buffer, nullptr);
        buffer = VK_NULL_HANDLE;
        memory = VK_NULL_HANDLE;
        if (vkIsOOM(ar)) return ar;
        VK_CHECK(ar);
    }
    // [VRAM-LEDGER] re-bill to the caller (see createVkBuffer above).
    slVramLedgerReattribute(memory, _vlFile, _vlLine);

    VkResult br = vkBindBufferMemory(device, buffer, memory, 0);
    if (br != VK_SUCCESS) {
        vkFreeMemory(device, memory, nullptr);
        JR_vkDestroyBuffer(device, buffer, nullptr);
        buffer = VK_NULL_HANDLE;
        memory = VK_NULL_HANDLE;
        if (vkIsOOM(br)) return br;
        VK_CHECK(br);
    }
    return VK_SUCCESS;
}

void VulkanContext::createImage(uint32_t width, uint32_t height, VkFormat format,
                                VkImageTiling tiling, VkImageUsageFlags usage,
                                VkMemoryPropertyFlags properties,
                                VkImage& image, VkDeviceMemory& memory,
                                const char* _vlFile, int _vlLine) {
    VkImageCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
    ci.imageType = VK_IMAGE_TYPE_2D;
    ci.extent = {width, height, 1};
    ci.mipLevels = 1;
    ci.arrayLayers = 1;
    ci.format = format;
    ci.tiling = tiling;
    ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    ci.usage = usage;
    ci.samples = VK_SAMPLE_COUNT_1_BIT;
    ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    VK_CHECK(JR_vkCreateImage(device, &ci, nullptr, &image));

    VkMemoryRequirements reqs;
    vkGetImageMemoryRequirements(device, image, &reqs);

    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = reqs.size;
    ai.memoryTypeIndex = findMemoryType(reqs.memoryTypeBits, properties);
    VK_CHECK(vkAllocateMemory(device, &ai, nullptr, &memory));
    // [VRAM-LEDGER] re-bill to the caller. This is the single line through which
    // every offscreen render target in the engine is allocated — G-buffer, depth,
    // shadow map, HDR/bloom, SSAO, Hi-Z — so without this the whole attachment
    // family would collapse into one unreadable row.
    slVramLedgerReattribute(memory, _vlFile, _vlLine);
    VK_CHECK(vkBindImageMemory(device, image, memory, 0));
}

VkImageView VulkanContext::createImageView(VkImage image, VkFormat format,
                                           VkImageAspectFlags aspect) {
    VkImageViewCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
    ci.image = image;
    ci.viewType = VK_IMAGE_VIEW_TYPE_2D;
    ci.format = format;
    ci.subresourceRange.aspectMask = aspect;
    ci.subresourceRange.levelCount = 1;
    ci.subresourceRange.layerCount = 1;
    VkImageView view;
    VK_CHECK(JR_vkCreateImageView(device, &ci, nullptr, &view));
    return view;
}

VkImageView VulkanContext::createImageView(VkImage image, VkFormat format,
                                           VkImageAspectFlags aspect, uint32_t mipLevels) {
    VkImageViewCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
    ci.image = image;
    ci.viewType = VK_IMAGE_VIEW_TYPE_2D;
    ci.format = format;
    ci.subresourceRange.aspectMask = aspect;
    ci.subresourceRange.baseMipLevel = 0;
    ci.subresourceRange.levelCount = mipLevels;
    ci.subresourceRange.baseArrayLayer = 0;
    ci.subresourceRange.layerCount = 1;
    VkImageView view;
    VK_CHECK(JR_vkCreateImageView(device, &ci, nullptr, &view));
    return view;
}

VkShaderModule VulkanContext::createShaderModule(const std::vector<uint32_t>& code) {
    VkShaderModuleCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO;
    ci.codeSize = code.size() * sizeof(uint32_t);
    ci.pCode = code.data();
    VkShaderModule mod;
    VK_CHECK(vkCreateShaderModule(device, &ci, nullptr, &mod));
    return mod;
}

std::vector<uint32_t> VulkanContext::loadShaderFile(const char* filename) {
    std::string path = getExeDir() + "/" + filename;
    std::ifstream file(bgWidePath(path).c_str(), std::ios::ate | std::ios::binary);
    if (!file.is_open()) {
        // Write to log file since stderr may be lost in GUI apps
#pragma warning(suppress: 4996)
        FILE* errLog = fopen("vulkan_init.log", "a");
        if (errLog) {
            fprintf(errLog, "  [FATAL] Failed to open shader: %s\n", bgMaskUserPath(path).c_str());
            fflush(errLog); fclose(errLog);
        }
        fprintf(stderr, "Failed to open shader: %s\n", bgMaskUserPath(path).c_str());
        startfail::beforeAbort(0, filename);
        abort();
    }
    size_t fileSize = static_cast<size_t>(file.tellg());
    std::vector<uint32_t> buf(fileSize / sizeof(uint32_t));
    file.seekg(0);
    file.read(reinterpret_cast<char*>(buf.data()), fileSize);
    return buf;
}

// [OQWIT 2026-12-15] one-shot lane seqs by command buffer, per thread (begin + end run on one thread). A slot a caller
// never ends through us is overwritten in turn; its seq then reads ENDLESS in the dump (no claim), never INFLIGHT.
namespace {
struct OneShotSeq { VkCommandBuffer cmd; uint32_t seq; };
thread_local OneShotSeq t_oneShot[8] = {};
thread_local uint32_t   t_oneShotNext = 0;
uint32_t oneShotTake(VkCommandBuffer cmd) {
    for (OneShotSeq& s : t_oneShot)
        if (s.cmd == cmd && s.seq) { const uint32_t q = s.seq; s = OneShotSeq{}; return q; }
    return 0;
}
} // namespace

uint32_t VulkanContext::oneShotWitnessEnd(VkCommandBuffer cmd) {
    const uint32_t seq = oneShotTake(cmd);
    gpufx::oqwitEnd(cmd, gpufx::kOqOneShot, seq);
    return seq;
}
void VulkanContext::oneShotWitnessSubmitted(uint32_t seq) { gpufx::oqwitSubmitted(gpufx::kOqOneShot, seq); }

VkCommandBuffer VulkanContext::beginSingleTimeCommands(const char* site, int line) {
    VkCommandBufferAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
    ai.commandPool = commandPool;
    ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
    ai.commandBufferCount = 1;
    VkCommandBuffer cmd;
    VK_CHECK(vkAllocateCommandBuffers(device, &ai, &cmd));

    VkCommandBufferBeginInfo bi = {};
    bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
    bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
    VK_CHECK(JR_vkBeginCommandBuffer(cmd, &bi));
    if (const uint32_t seq = gpufx::oqwitBegin(device, cmd, gpufx::kOqOneShot, site, line)) {   // [OQWIT]
        t_oneShot[t_oneShotNext++ % 8] = OneShotSeq{ cmd, seq };
    }
    return cmd;
}

void VulkanContext::endSingleTimeCommands(VkCommandBuffer cmd, double* outSubmitMs, double* outWaitMs) {
    const uint32_t oqSeq = oneShotWitnessEnd(cmd);   // [OQWIT] END mark: the last command in the buffer
    VK_CHECK(JR_vkEndCommandBuffer(cmd));

    VkSubmitInfo si = {};
    si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
    si.commandBufferCount = 1;
    si.pCommandBuffers = &cmd;
    // TP device-lost arc: -4 here used to abort() the whole process via
    // VK_CHECK (session-killer during TP cold-load TDRs). Flag it instead and
    // let VulkanEngine's recovery policy decide (bounded retry → probe → exit).
    VkResult sr = VK_SUCCESS;
    VkResult wr = VK_SUCCESS;
    // V1-f: aux queue-submit census (endSingleTimeCommands). This one also
    // vkQueueWaitIdle's, so it is the heaviest of the three aux dependencies.
    submitcensus::noteAuxSubmit();
    // [ATLAS-STAGE-LEDGER W1] split submit from the vkQueueWaitIdle drain when a caller asks
    // (out-params non-null); every other caller passes nullptr and pays nothing.
    const bool _measure = (outSubmitMs || outWaitMs);
    LARGE_INTEGER _tA{}, _tB{}, _tC{}; double _qpcToMs = 0.0;
    if (_measure) { LARGE_INTEGER _lf; QueryPerformanceFrequency(&_lf); _qpcToMs = 1000.0 / (double)_lf.QuadPart; }
    withQueue([&] {
        if (_measure) QueryPerformanceCounter(&_tA);
        sr = JR_vkQueueSubmit(graphicsQueue, 1, &si, VK_NULL_HANDLE);
        if (_measure) QueryPerformanceCounter(&_tB);
        if (sr == VK_SUCCESS) {
            oneShotWitnessSubmitted(oqSeq);   // [OQWIT] host stamp
            wr = JR_vkQueueWaitIdle(graphicsQueue);
        }
        if (_measure) QueryPerformanceCounter(&_tC);
    });
    if (outSubmitMs) *outSubmitMs = _measure ? (double)(_tB.QuadPart - _tA.QuadPart) * _qpcToMs : 0.0;
    if (outWaitMs)   *outWaitMs   = _measure ? (double)(_tC.QuadPart - _tB.QuadPart) * _qpcToMs : 0.0;
    if (sr == VK_ERROR_DEVICE_LOST) {
        deviceLostSeen.store(true, std::memory_order_release);
        fprintf(stderr, "[DEVICE-LOST] vkQueueSubmit (endSingleTimeCommands) returned -4\n");
        fflush(stderr);
        vkFreeCommandBuffers(device, commandPool, 1, &cmd);
        return;
    }
    VK_CHECK(sr);
    if (wr == VK_ERROR_DEVICE_LOST) {
        deviceLostSeen.store(true, std::memory_order_release);
        fprintf(stderr, "[DEVICE-LOST] vkQueueWaitIdle (endSingleTimeCommands) returned -4\n");
        fflush(stderr);
    }

    vkFreeCommandBuffers(device, commandPool, 1, &cmd);
}

void VulkanContext::transitionImageLayout(VkImage image, VkFormat /*format*/,
                                          VkImageLayout oldLayout, VkImageLayout newLayout) {
    VkCommandBuffer cmd = beginSingleTimeCommands();

    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.oldLayout = oldLayout;
    barrier.newLayout = newLayout;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.image = image;
    barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    barrier.subresourceRange.levelCount = 1;
    barrier.subresourceRange.layerCount = 1;

    VkPipelineStageFlags srcStage, dstStage;

    if (oldLayout == VK_IMAGE_LAYOUT_UNDEFINED &&
        newLayout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL) {
        barrier.srcAccessMask = 0;
        barrier.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        srcStage = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT;
        dstStage = VK_PIPELINE_STAGE_TRANSFER_BIT;
    } else if (oldLayout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL &&
               newLayout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL) {
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        srcStage = VK_PIPELINE_STAGE_TRANSFER_BIT;
        dstStage = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
    } else {
        fprintf(stderr, "Unsupported layout transition.\n");
        abort();
    }

    vkCmdPipelineBarrier(cmd, srcStage, dstStage, 0,
                         0, nullptr, 0, nullptr, 1, &barrier);

    endSingleTimeCommands(cmd);
}

void VulkanContext::transitionImageLayout(VkCommandBuffer cmd, VkImage image,
                                          VkImageLayout oldLayout, VkImageLayout newLayout,
                                          uint32_t layerCount, uint32_t levelCount) {
    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.oldLayout = oldLayout;
    barrier.newLayout = newLayout;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.image = image;
    barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    barrier.subresourceRange.baseMipLevel = 0;
    barrier.subresourceRange.levelCount = levelCount;
    barrier.subresourceRange.baseArrayLayer = 0;
    barrier.subresourceRange.layerCount = layerCount;

    VkPipelineStageFlags srcStage, dstStage;

    if (oldLayout == VK_IMAGE_LAYOUT_UNDEFINED &&
        newLayout == VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL) {
        barrier.srcAccessMask = 0;
        barrier.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        srcStage = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT;
        dstStage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    } else if (oldLayout == VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL &&
               newLayout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL) {
        barrier.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        srcStage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        dstStage = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
    } else if (oldLayout == VK_IMAGE_LAYOUT_UNDEFINED &&
               newLayout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL) {
        barrier.srcAccessMask = 0;
        barrier.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        srcStage = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT;
        dstStage = VK_PIPELINE_STAGE_TRANSFER_BIT;
    } else if (oldLayout == VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL &&
               newLayout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL) {
        barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        srcStage = VK_PIPELINE_STAGE_TRANSFER_BIT;
        dstStage = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
    } else if (oldLayout == VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL &&
               newLayout == VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL) {
        barrier.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
        barrier.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        srcStage = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        dstStage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    } else {
        barrier.srcAccessMask = VK_ACCESS_MEMORY_WRITE_BIT;
        barrier.dstAccessMask = VK_ACCESS_MEMORY_READ_BIT;
        srcStage = VK_PIPELINE_STAGE_ALL_COMMANDS_BIT;
        dstStage = VK_PIPELINE_STAGE_ALL_COMMANDS_BIT;
    }

    vkCmdPipelineBarrier(cmd, srcStage, dstStage, 0,
                         0, nullptr, 0, nullptr, 1, &barrier);
}

void VulkanContext::copyBufferToImage(VkBuffer buffer, VkImage image,
                                      uint32_t width, uint32_t height) {
    VkCommandBuffer cmd = beginSingleTimeCommands();

    VkBufferImageCopy region = {};
    region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    region.imageSubresource.layerCount = 1;
    region.imageExtent = {width, height, 1};

    #ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeCopy(cmd, buffer, image,
    #else
    vkCmdCopyBufferToImage(cmd, buffer, image,
    #endif
                           VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);

    endSingleTimeCommands(cmd);
}

void VulkanContext::create1x1Texture(const uint8_t rgba[4], VkFormat format,
                                     VkImage& image, VkDeviceMemory& memory,
                                     VkImageView& view) {
    VkDeviceSize imageSize = 4;

    VkBuffer staging;
    VkDeviceMemory stagingMem;
    createVkBuffer(imageSize, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                 staging, stagingMem);
    void* mapped;
    #ifdef JOINT_NATIVE_RECORDER
    VK_CHECK(jr::resourcePreludeMap(device, stagingMem, 0, imageSize, 0, &mapped));
    #else
    VK_CHECK(vkMapMemory(device, stagingMem, 0, imageSize, 0, &mapped));
    #endif
    memcpy(mapped, rgba, 4);
    #ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeUpload(staging, stagingMem, 0, imageSize, mapped);
    jr::resourcePreludeUnmap(device, stagingMem);
    #else
    vkUnmapMemory(device, stagingMem);
    #endif

    createImage(1, 1, format, VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, image, memory);

    transitionImageLayout(image, format,
                          VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    copyBufferToImage(staging, image, 1, 1);
    transitionImageLayout(image, format,
                          VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);

    JR_vkDestroyBuffer(device, staging, nullptr);
    vkFreeMemory(device, stagingMem, nullptr);

    view = createImageView(image, format, VK_IMAGE_ASPECT_COLOR_BIT);
}

void VulkanContext::createCubemapImage(uint32_t size, uint32_t mipLevels, VkFormat format,
                                       VkImageUsageFlags usage,
                                       VkImage& image, VkDeviceMemory& memory,
                                       const char* _vlFile, int _vlLine) {
    VkImageCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
    ci.imageType = VK_IMAGE_TYPE_2D;
    ci.extent = {size, size, 1};
    ci.mipLevels = mipLevels;
    ci.arrayLayers = 6;
    ci.format = format;
    ci.tiling = VK_IMAGE_TILING_OPTIMAL;
    ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    ci.usage = usage;
    ci.samples = VK_SAMPLE_COUNT_1_BIT;
    ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    ci.flags = VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT;
    VK_CHECK(JR_vkCreateImage(device, &ci, nullptr, &image));

    VkMemoryRequirements reqs;
    vkGetImageMemoryRequirements(device, image, &reqs);

    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = reqs.size;
    ai.memoryTypeIndex = findMemoryType(reqs.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
    VK_CHECK(vkAllocateMemory(device, &ai, nullptr, &memory));
    // [VRAM-LEDGER] re-bill to the caller (IBL env / irradiance / prefiltered).
    slVramLedgerReattribute(memory, _vlFile, _vlLine);
    VK_CHECK(vkBindImageMemory(device, image, memory, 0));
}

VkImageView VulkanContext::createCubemapView(VkImage image, VkFormat format, uint32_t mipLevels) {
    VkImageViewCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
    ci.image = image;
    ci.viewType = VK_IMAGE_VIEW_TYPE_CUBE;
    ci.format = format;
    ci.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    ci.subresourceRange.baseMipLevel = 0;
    ci.subresourceRange.levelCount = mipLevels;
    ci.subresourceRange.baseArrayLayer = 0;
    ci.subresourceRange.layerCount = 6;
    VkImageView view;
    VK_CHECK(JR_vkCreateImageView(device, &ci, nullptr, &view));
    return view;
}

VkImageView VulkanContext::createCubemapFaceView(VkImage image, VkFormat format,
                                                  uint32_t face, uint32_t mipLevel) {
    VkImageViewCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
    ci.image = image;
    ci.viewType = VK_IMAGE_VIEW_TYPE_2D;
    ci.format = format;
    ci.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    ci.subresourceRange.baseMipLevel = mipLevel;
    ci.subresourceRange.levelCount = 1;
    ci.subresourceRange.baseArrayLayer = face;
    ci.subresourceRange.layerCount = 1;
    VkImageView view;
    VK_CHECK(JR_vkCreateImageView(device, &ci, nullptr, &view));
    return view;
}
