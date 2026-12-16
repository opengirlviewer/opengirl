#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateBuffer jr::objectCreateBuffer
#define vkCreateImage jr::objectCreateImage
#define vkDestroyBuffer jr::objectDestroyBuffer
#define vkDestroyImage jr::objectDestroyImage
#endif
// blink_catcher.cpp — see blink_catcher.h and _BLINKCATCHER_DESIGN_2026-08-17.md
//
// Capture path (D3): the blit is appended to the EXISTING frame command buffer, so there is
// no extra submit and no stall. Staging is per frame-in-flight slot; the harvest for slot S
// happens on the next frame that uses S, at which point prepareFrame has already waited
// _inFlightFences[S] — so the copy is provably complete with zero added synchronization.

#include "blink_catcher.h"
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */

#include <imgui.h>

#include <windows.h>

#include <atomic>
#include <cfloat>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

namespace blink {
namespace {

// ---------------------------------------------------------------------------
// Configuration
// ---------------------------------------------------------------------------

constexpr uint32_t kCapW      = 640;   // D4: 640x360 RGBA8 x 100 = 92.16 MB
constexpr uint32_t kCapH      = 360;
constexpr uint32_t kMaxSlots  = 8;     // frames-in-flight ceiling
constexpr int      kDumpKey   = VK_F12; // D1: spacebar and F9 are both taken

int envInt(const char* name, int fallback) {
    const char* v = og_getenv(name);
    if (!v || !*v) return fallback;
    char* end = nullptr;
    long n = strtol(v, &end, 10);
    if (end == v) return fallback;
    return (int)n;
}

// ⚠ DEFAULT-OFF, AND THIS IS THE OWNER'S EXPLICIT EXCEPTION TO THE DEFAULT-ON LAW.
// CLAUDE.md: "FEATURES SHIP DEFAULT-ON", with the one carve-out for debug/diagnostic
// scaffolding. The blink-catcher IS that scaffolding — a 100-frame screenshot ring plus an
// F12 dump. It ships MERGED but DORMANT: it costs ~0.2% of frame time and writes BMPs to
// the Desktop, neither of which belongs in a normal session. Opt IN with OPENGIRL_BLINK=1.
// Owner-authorised 2026-08-17 as a merge requirement. Do not "fix" this to default-on.
bool g_enabled    = false;
bool g_overlayEnabled = true;
int  g_everyN     = 1;
int  g_ringCap    = 100;
long long g_testDumpAt = -1;   // OPENGIRL_BLINK_TEST_DUMP_AT
std::string g_dumpParent;      // OPENGIRL_BLINK_DIR override, else the Desktop

// RecordFrame runs on the recording thread and DrawOverlay on whichever thread builds the
// ImGui frame (detached-overlay mode makes those different), so config init must be
// once-only across threads -- a torn std::string assign would be UB.
std::once_flag g_configOnce;

void readConfigOnce() {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B7 blink catcher: dev flavor only (owner ruling 2026-11-10)
    // OPT-IN (see the g_enabled declaration): armed only by OPENGIRL_BLINK=1.
    const char* on = og_getenv("OPENGIRL_BLINK");
    g_enabled = (on && strcmp(on, "0") != 0 && on[0] != '\0');
    const char* overlay = og_getenv("OPENGIRL_BLINK_OVERLAY");
    g_overlayEnabled = !(overlay && strcmp(overlay, "0") == 0);
    g_everyN  = envInt("OPENGIRL_BLINK_EVERY", 1);
    if (g_everyN < 1) g_everyN = 1;
    g_ringCap = envInt("OPENGIRL_BLINK_RING", 100);
    if (g_ringCap < 2)    g_ringCap = 2;
    if (g_ringCap > 1000) g_ringCap = 1000;
    const char* t = og_getenv("OPENGIRL_BLINK_TEST_DUMP_AT");
    if (t && *t) g_testDumpAt = strtoll(t, nullptr, 10);
    const char* d = og_getenv("OPENGIRL_BLINK_DIR");
    if (d && *d) {
        g_dumpParent = d;
    } else {
        const char* up = og_getenv("USERPROFILE");
        g_dumpParent = up && *up ? (std::string(up) + "\\Desktop") : std::string(".");
    }
    if (g_enabled) {
        fprintf(stderr, "[BLINK] armed: ring=%d res=%ux%u every=%d key=F12 dumpDir=%s\n",
                g_ringCap, kCapW, kCapH, g_everyN, g_dumpParent.c_str());
        fflush(stderr);
    }
#else
    g_enabled = false;   /* user flavor: the blink catcher is never armed, no env read */
#endif
}

inline void readConfig() { std::call_once(g_configOnce, readConfigOnce); }

// ---------------------------------------------------------------------------
// Ring
// ---------------------------------------------------------------------------

struct Entry {
    uint64_t             hsFrame     = 0;
    uint64_t             engineFrame = 0;
    long long            unixMs      = 0;
    std::vector<uint8_t> px;          // kCapW*kCapH*4, source-format channel order
};

// One native-resolution frame, recorded only when a dump trigger is accepted. The mapped
// Vulkan buffer is the sole pixel store: the dump worker reads it only after the owning
// frame-slot fence has completed, and g_dumpInFlight prevents it from being overwritten.
// This keeps the added resident payload to WxHx4 rather than making a second CPU copy.
struct DetailEntry {
    uint64_t       hsFrame     = 0;
    uint64_t       engineFrame = 0;
    long long      unixMs      = 0;
    uint32_t       width       = 0;
    uint32_t       height      = 0;
    size_t         rgbaBytes   = 0;
    const uint8_t* px          = nullptr;
    bool           bgra        = true;
    double         triggerCpuMs = 0.0;
    double         readyCpuMs   = 0.0;
};

std::mutex          g_ringMx;
std::vector<Entry>  g_ring;
int                 g_ringHead   = 0;   // next slot to write (guarded by g_ringMx)
// Atomic so DrawOverlay can read the fill level without contending the harvest lock on
// whatever thread builds the ImGui frame.
std::atomic<int>    g_ringFilled{0};
std::atomic<bool>   g_dumpInFlight{false};
std::atomic<bool>   g_detailWorkerReading{false};
std::atomic<uint64_t> g_hsFrame{0};
// Set the first time Haskell publishes. If it NEVER does -- a stale opengirl.exe running
// against a new DLL -- every stamp would be 0, every filename would collide, and the dump
// would be silently worthless. Fall back to the engine counter and say so, in the log AND
// in the manifest, so nobody mistakes engine frames for the replayable f=N.
std::atomic<bool>   g_hsPublished{false};

// captured-but-not-yet-harvested, per frame-in-flight slot
struct Slot {
    VkImage        dstImage  = VK_NULL_HANDLE;
    VkDeviceMemory dstMem    = VK_NULL_HANDLE;
    VkBuffer       buf       = VK_NULL_HANDLE;
    VkDeviceMemory bufMem    = VK_NULL_HANDLE;
    void*          mapped    = nullptr;
    bool           pending   = false;
    uint64_t       hsFrame     = 0;
    uint64_t       engineFrame = 0;
    long long      unixMs      = 0;
};

Slot      g_slots[kMaxSlots];
// Per-slot Haskell-frame latch, taken at engine-frame start on the render thread (see
// LatchFrame in the header). RecordFrame stamps THIS, never the live counter.
std::atomic<uint64_t> g_slotLatch[kMaxSlots];
uint64_t  g_lastStamped = UINT64_MAX;   // dedupe guard: never two ring entries for one frame
bool      g_gpuReady   = false;
bool      g_gpuFailed  = false;
VkFormat  g_dstFormat  = VK_FORMAT_UNDEFINED;
bool      g_srcIsBGRA  = true;
uint64_t  g_capturedTotal = 0;
double    g_harvestMsAccum = 0.0;
int       g_harvestSamples = 0;

// Exactly one full-resolution readback buffer, allocated lazily on the first trigger.
// Unlike the low-resolution ring staging, this is not per frame-in-flight slot.
struct DetailCapture {
    VkBuffer       buf       = VK_NULL_HANDLE;
    VkDeviceMemory bufMem    = VK_NULL_HANDLE;
    void*          mapped    = nullptr;
    VkDeviceSize   capacity  = 0;
    bool           pending   = false;
    uint32_t       slot      = 0;
    DetailEntry    entry;
};

DetailCapture      g_detail;
std::vector<Entry> g_pendingDumpFrames;
std::string        g_pendingDumpTrigger;

// On-screen dump status. The owner does NOT read the terminal, so "it worked, and here is
// where it went" has to be visible in the window or the tool is unusable to him.
std::mutex  g_msgMx;
std::string g_dumpMsg;
long long   g_dumpMsgUntilMs = 0;

long long nowUnixMs();

void setDumpMsg(const std::string& m, int holdSec) {
    std::lock_guard<std::mutex> lk(g_msgMx);
    g_dumpMsg = m;
    g_dumpMsgUntilMs = nowUnixMs() + (long long)holdSec * 1000;
}

long long nowUnixMs() {
    using namespace std::chrono;
    return duration_cast<milliseconds>(system_clock::now().time_since_epoch()).count();
}

double qpcMs(const LARGE_INTEGER& a, const LARGE_INTEGER& b) {
    static LARGE_INTEGER freq = [] { LARGE_INTEGER f; QueryPerformanceFrequency(&f); return f; }();
    return (double)(b.QuadPart - a.QuadPart) * 1000.0 / (double)freq.QuadPart;
}

// ---------------------------------------------------------------------------
// Vulkan setup
// ---------------------------------------------------------------------------

uint32_t findMemType(VkPhysicalDevice pd, uint32_t typeBits, VkMemoryPropertyFlags want) {
    VkPhysicalDeviceMemoryProperties mp;
    vkGetPhysicalDeviceMemoryProperties(pd, &mp);
    for (uint32_t i = 0; i < mp.memoryTypeCount; ++i)
        if ((typeBits & (1u << i)) && (mp.memoryTypes[i].propertyFlags & want) == want)
            return i;
    return UINT32_MAX;
}

void destroyDetailBuffer(VkDevice device) {
    if (g_detail.mapped) {
        vkUnmapMemory(device, g_detail.bufMem);
        g_detail.mapped = nullptr;
    }
    if (g_detail.buf) {
        vkDestroyBuffer(device, g_detail.buf, nullptr);
        g_detail.buf = VK_NULL_HANDLE;
    }
    if (g_detail.bufMem) {
        vkFreeMemory(device, g_detail.bufMem, nullptr);
        g_detail.bufMem = VK_NULL_HANDLE;
    }
    g_detail.capacity = 0;
    g_detail.pending = false;
    g_detail.entry = DetailEntry{};
}

bool ensureDetailBuffer(const FrameHook& h, VkDeviceSize bytes) {
    if (g_detail.buf != VK_NULL_HANDLE && g_detail.capacity >= bytes) return true;
    if (g_detail.buf != VK_NULL_HANDLE) destroyDetailBuffer(h.device);

    VkBufferCreateInfo bci{};
    bci.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bci.size        = bytes;
    bci.usage       = VK_BUFFER_USAGE_TRANSFER_DST_BIT;
    bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
    if (vkCreateBuffer(h.device, &bci, nullptr, &g_detail.buf) != VK_SUCCESS) return false;

    VkMemoryRequirements mr{};
    vkGetBufferMemoryRequirements(h.device, g_detail.buf, &mr);
    uint32_t mt = findMemType(h.physicalDevice, mr.memoryTypeBits,
                              VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                              VK_MEMORY_PROPERTY_HOST_COHERENT_BIT |
                              VK_MEMORY_PROPERTY_HOST_CACHED_BIT);
    if (mt == UINT32_MAX)
        mt = findMemType(h.physicalDevice, mr.memoryTypeBits,
                         VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                         VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
    if (mt == UINT32_MAX) {
        destroyDetailBuffer(h.device);
        return false;
    }

    VkMemoryAllocateInfo mai{};
    mai.sType           = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    mai.allocationSize  = mr.size;
    mai.memoryTypeIndex = mt;
    if (vkAllocateMemory(h.device, &mai, nullptr, &g_detail.bufMem) != VK_SUCCESS) {
        destroyDetailBuffer(h.device);
        return false;
    }
    if (vkBindBufferMemory(h.device, g_detail.buf, g_detail.bufMem, 0) != VK_SUCCESS ||
        vkMapMemory(h.device, g_detail.bufMem, 0, bytes, 0, &g_detail.mapped) != VK_SUCCESS) {
        destroyDetailBuffer(h.device);
        return false;
    }
    g_detail.capacity = bytes;
    return true;
}

void destroyGpu(VkDevice device) {
    // Slots can still be referenced by submitted command buffers (format change mid-flight,
    // or shutdown). This path is rare enough that the stall is free and the alternative is
    // a use-after-free on a live staging image.
    if (device != VK_NULL_HANDLE) ladder_gpu::device_wait_idle(device);
    for (uint32_t i = 0; i < kMaxSlots; ++i) {
        Slot& s = g_slots[i];
        if (s.mapped)   { vkUnmapMemory(device, s.bufMem); s.mapped = nullptr; }
        if (s.buf)      { vkDestroyBuffer(device, s.buf, nullptr); s.buf = VK_NULL_HANDLE; }
        if (s.bufMem)   { vkFreeMemory(device, s.bufMem, nullptr); s.bufMem = VK_NULL_HANDLE; }
        if (s.dstImage) { vkDestroyImage(device, s.dstImage, nullptr); s.dstImage = VK_NULL_HANDLE; }
        if (s.dstMem)   { vkFreeMemory(device, s.dstMem, nullptr); s.dstMem = VK_NULL_HANDLE; }
        s.pending = false;
    }
    g_gpuReady = false;
}

bool initGpu(const FrameHook& h) {
    const VkDeviceSize bytes = (VkDeviceSize)kCapW * kCapH * 4;

    // The blit needs BLIT_SRC on the swapchain format and BLIT_DST on ours (same format,
    // so one probe covers both). If the driver says no, disable rather than guess.
    VkFormatProperties fp{};
    vkGetPhysicalDeviceFormatProperties(h.physicalDevice, h.srcFormat, &fp);
    if (!(fp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_SRC_BIT) ||
        !(fp.optimalTilingFeatures & VK_FORMAT_FEATURE_BLIT_DST_BIT)) {
        fprintf(stderr, "[BLINK] DISABLED: format %d lacks BLIT_SRC/BLIT_DST\n", (int)h.srcFormat);
        fflush(stderr);
        return false;
    }

    for (uint32_t i = 0; i < kMaxSlots; ++i) {
        Slot& s = g_slots[i];

        VkImageCreateInfo ici{};
        ici.sType         = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        ici.imageType     = VK_IMAGE_TYPE_2D;
        ici.format        = h.srcFormat;
        ici.extent        = { kCapW, kCapH, 1 };
        ici.mipLevels     = 1;
        ici.arrayLayers   = 1;
        ici.samples       = VK_SAMPLE_COUNT_1_BIT;
        ici.tiling        = VK_IMAGE_TILING_OPTIMAL;
        ici.usage         = VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
        ici.sharingMode   = VK_SHARING_MODE_EXCLUSIVE;
        ici.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        if (vkCreateImage(h.device, &ici, nullptr, &s.dstImage) != VK_SUCCESS) return false;

        VkMemoryRequirements mr{};
        vkGetImageMemoryRequirements(h.device, s.dstImage, &mr);
        uint32_t mt = findMemType(h.physicalDevice, mr.memoryTypeBits,
                                  VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
        if (mt == UINT32_MAX) return false;
        VkMemoryAllocateInfo mai{};
        mai.sType           = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
        mai.allocationSize  = mr.size;
        mai.memoryTypeIndex = mt;
        if (vkAllocateMemory(h.device, &mai, nullptr, &s.dstMem) != VK_SUCCESS) return false;
        vkBindImageMemory(h.device, s.dstImage, s.dstMem, 0);

        VkBufferCreateInfo bci{};
        bci.sType       = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
        bci.size        = bytes;
        bci.usage       = VK_BUFFER_USAGE_TRANSFER_DST_BIT;
        bci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
        if (vkCreateBuffer(h.device, &bci, nullptr, &s.buf) != VK_SUCCESS) return false;

        VkMemoryRequirements bmr{};
        vkGetBufferMemoryRequirements(h.device, s.buf, &bmr);
        // D4: prefer HOST_CACHED so the per-frame harvest memcpy reads cached memory
        // (write-combined readback is an order of magnitude slower).
        uint32_t bt = findMemType(h.physicalDevice, bmr.memoryTypeBits,
                                  VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                                  VK_MEMORY_PROPERTY_HOST_COHERENT_BIT |
                                  VK_MEMORY_PROPERTY_HOST_CACHED_BIT);
        if (bt == UINT32_MAX)
            bt = findMemType(h.physicalDevice, bmr.memoryTypeBits,
                             VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT |
                             VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
        if (bt == UINT32_MAX) return false;
        VkMemoryAllocateInfo bai{};
        bai.sType           = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
        bai.allocationSize  = bmr.size;
        bai.memoryTypeIndex = bt;
        if (vkAllocateMemory(h.device, &bai, nullptr, &s.bufMem) != VK_SUCCESS) return false;
        vkBindBufferMemory(h.device, s.buf, s.bufMem, 0);
        if (vkMapMemory(h.device, s.bufMem, 0, bytes, 0, &s.mapped) != VK_SUCCESS) return false;
    }

    // BMP wants B,G,R. A B8G8R8A8 source is already in that byte order; R8G8B8A8 needs a swap.
    g_srcIsBGRA = (h.srcFormat == VK_FORMAT_B8G8R8A8_UNORM ||
                   h.srcFormat == VK_FORMAT_B8G8R8A8_SRGB  ||
                   h.srcFormat == VK_FORMAT_B8G8R8A8_SNORM);
    g_dstFormat = h.srcFormat;

    {
        std::lock_guard<std::mutex> lk(g_ringMx);
        g_ring.assign((size_t)g_ringCap, Entry{});
        g_ringHead = 0;
        g_ringFilled.store(0);
    }

    fprintf(stderr, "[BLINK] ring ready: %d x %ux%u RGBA (%.1f MB), src=%dx%d fmt=%d bgra=%d\n",
            g_ringCap, kCapW, kCapH,
            (double)g_ringCap * (double)bytes / (1024.0 * 1024.0),
            (int)h.srcExtent.width, (int)h.srcExtent.height, (int)h.srcFormat, (int)g_srcIsBGRA);
    fflush(stderr);
    return true;
}

// ---------------------------------------------------------------------------
// BMP writer (D5 — Explorer must show thumbnails; .ppm cannot be previewed on Windows)
// ---------------------------------------------------------------------------

bool writeBMP24(const char* path, uint32_t w, uint32_t h, const uint8_t* rgba, bool bgra) {
    const uint32_t rowStride = ((w * 3u + 3u) / 4u) * 4u;
    const uint32_t pixBytes  = rowStride * h;

    FILE* f = fopen(path, "wb");
    if (!f) return false;

    uint8_t fileHdr[14] = {};
    uint8_t infoHdr[40] = {};
    const uint32_t offBits  = 14 + 40;
    const uint32_t fileSize = offBits + pixBytes;
    auto put32 = [](uint8_t* p, uint32_t v) {
        p[0] = (uint8_t)(v); p[1] = (uint8_t)(v >> 8);
        p[2] = (uint8_t)(v >> 16); p[3] = (uint8_t)(v >> 24);
    };
    auto put16 = [](uint8_t* p, uint16_t v) {
        p[0] = (uint8_t)(v); p[1] = (uint8_t)(v >> 8);
    };
    fileHdr[0] = 'B'; fileHdr[1] = 'M';
    put32(fileHdr + 2, fileSize);
    put32(fileHdr + 10, offBits);
    put32(infoHdr + 0, 40);
    put32(infoHdr + 4, w);
    put32(infoHdr + 8, h);            // positive height = bottom-up rows
    put16(infoHdr + 12, 1);
    put16(infoHdr + 14, 24);
    put32(infoHdr + 20, pixBytes);
    fwrite(fileHdr, 1, 14, f);
    fwrite(infoHdr, 1, 40, f);

    std::vector<uint8_t> row(rowStride, 0);
    for (int y = (int)h - 1; y >= 0; --y) {          // bottom-up
        const uint8_t* src = rgba + (size_t)y * w * 4;
        uint8_t* dst = row.data();
        if (bgra) {
            for (uint32_t x = 0; x < w; ++x, src += 4, dst += 3) {
                dst[0] = src[0]; dst[1] = src[1]; dst[2] = src[2];
            }
        } else {
            for (uint32_t x = 0; x < w; ++x, src += 4, dst += 3) {
                dst[0] = src[2]; dst[1] = src[1]; dst[2] = src[0];
            }
        }
        fwrite(row.data(), 1, rowStride, f);
    }
    fclose(f);
    return true;
}

// ---------------------------------------------------------------------------
// Dump  (FREE — POD byte vectors in, files out; own thread)
// ---------------------------------------------------------------------------

void dumpWorker(std::vector<Entry> frames, DetailEntry detail, std::string trigger) {
    long long nowMs = nowUnixMs();
    time_t tt = (time_t)(nowMs / 1000);
    struct tm lt;
    localtime_s(&lt, &tt);
    char stamp[32];
    snprintf(stamp, sizeof(stamp), "%04d%02d%02d_%02d%02d%02d",
             lt.tm_year + 1900, lt.tm_mon + 1, lt.tm_mday, lt.tm_hour, lt.tm_min, lt.tm_sec);

    std::string dir = g_dumpParent + "\\blinkdump_" + stamp;
    CreateDirectoryA(g_dumpParent.c_str(), nullptr);   // harmless if it exists
    if (!CreateDirectoryA(dir.c_str(), nullptr) && GetLastError() != ERROR_ALREADY_EXISTS) {
        fprintf(stderr, "[BLINK] DUMP FAILED: cannot create %s (err %lu)\n", dir.c_str(), GetLastError());
        fflush(stderr);
        setDumpMsg("BLINK DUMP FAILED: cannot create " + dir, 20);
        g_detailWorkerReading.store(false);
        g_dumpInFlight.store(false);
        return;
    }

    // Write the detail first: it is the only file backed by mapped Vulkan memory. Once the
    // writer returns, Shutdown may safely release that buffer while the CPU-owned ring BMPs
    // continue encoding.
    char detailName[192] = {};
    bool detailWritten = false;
    uint64_t detailBmpBytes = 0;
    if (detail.px && detail.width && detail.height) {
        snprintf(detailName, sizeof(detailName), "blink_FULLRES_detail_%010llu_%ux%u.bmp",
                 (unsigned long long)detail.hsFrame, detail.width, detail.height);
        std::string detailPath = dir + "\\" + detailName;
        detailWritten = writeBMP24(detailPath.c_str(), detail.width, detail.height,
                                   detail.px, detail.bgra);
        const uint64_t rowStride = (((uint64_t)detail.width * 3u + 3u) / 4u) * 4u;
        detailBmpBytes = 54u + rowStride * detail.height;
        if (!detailWritten) {
            fprintf(stderr, "[BLINK] FULLRES WRITE FAILED: frame=%llu path=%s\n",
                    (unsigned long long)detail.hsFrame, detailPath.c_str());
            fflush(stderr);
        }
    }
    g_detailWorkerReading.store(false);

    std::string manifest;
    manifest.reserve(64 * 1024);
    char buf[512];
    manifest += "{\n";
    manifest += "  \"tool\": \"blink-catcher\",\n  \"version\": 1,\n";
    snprintf(buf, sizeof(buf), "  \"trigger\": \"%s\",\n", trigger.c_str());   manifest += buf;
    snprintf(buf, sizeof(buf), "  \"dumped_at_unix_ms\": %lld,\n", nowMs);     manifest += buf;
    snprintf(buf, sizeof(buf), "  \"dumped_at_local\": \"%04d-%02d-%02d %02d:%02d:%02d\",\n",
             lt.tm_year + 1900, lt.tm_mon + 1, lt.tm_mday, lt.tm_hour, lt.tm_min, lt.tm_sec);
    manifest += buf;
    snprintf(buf, sizeof(buf), "  \"capture_width\": %u,\n  \"capture_height\": %u,\n", kCapW, kCapH);
    manifest += buf;
    if (detailWritten) {
        snprintf(buf, sizeof(buf),
                 "  \"detail_frame\": {\"file\": \"%s\", \"role\": \"trigger-frame-full-resolution\", "
                 "\"frame\": %llu, \"engine_frame\": %llu, \"unix_ms\": %lld, "
                 "\"width\": %u, \"height\": %u, \"rgba_bytes\": %llu, \"bmp_bytes\": %llu, "
                 "\"trigger_cpu_ms\": %.3f, \"ready_cpu_ms\": %.3f},\n",
                 detailName, (unsigned long long)detail.hsFrame,
                 (unsigned long long)detail.engineFrame, detail.unixMs,
                 detail.width, detail.height, (unsigned long long)detail.rgbaBytes,
                 (unsigned long long)detailBmpBytes, detail.triggerCpuMs, detail.readyCpuMs);
        manifest += buf;
    } else {
        manifest += "  \"detail_frame\": null,\n";
    }
    snprintf(buf, sizeof(buf), "  \"every_n\": %d,\n  \"ring_capacity\": %d,\n", g_everyN, g_ringCap);
    manifest += buf;
    manifest += g_hsPublished.load()
        ? "  \"frame_number_source\": \"haskell frameCountRef (the f=N in every witness line) -- REPLAYABLE\",\n"
        : "  \"frame_number_source\": \"ENGINE _frameCount FALLBACK -- Haskell never published; these are NOT the replayable f=N\",\n";
    manifest += "  \"frames\": [\n";

    int written = 0;
    long long prevMs = 0;
    for (size_t i = 0; i < frames.size(); ++i) {
        const Entry& e = frames[i];
        if (e.px.empty()) continue;
        char name[128];
        snprintf(name, sizeof(name), "blink_%010llu.bmp", (unsigned long long)e.hsFrame);
        std::string path = dir + "\\" + name;
        if (!writeBMP24(path.c_str(), kCapW, kCapH, e.px.data(), g_srcIsBGRA)) continue;

        if (written) manifest += ",\n";
        double dt = prevMs ? (double)(e.unixMs - prevMs) : 0.0;
        snprintf(buf, sizeof(buf),
                 "    {\"file\": \"%s\", \"frame\": %llu, \"engine_frame\": %llu, "
                 "\"unix_ms\": %lld, \"dt_ms_from_prev\": %.1f}",
                 name, (unsigned long long)e.hsFrame, (unsigned long long)e.engineFrame,
                 e.unixMs, dt);
        manifest += buf;
        prevMs = e.unixMs;
        ++written;
    }
    manifest += "\n  ],\n";
    snprintf(buf, sizeof(buf), "  \"frames_written\": %d\n}\n", written);
    manifest += buf;

    std::string mpath = dir + "\\manifest.json";
    if (FILE* mf = fopen(mpath.c_str(), "wb")) {
        fwrite(manifest.data(), 1, manifest.size(), mf);
        fclose(mf);
    }

    uint64_t lo = 0, hi = 0;
    for (const Entry& e : frames)
        if (!e.px.empty()) { if (!lo || e.hsFrame < lo) lo = e.hsFrame; if (e.hsFrame > hi) hi = e.hsFrame; }

    fprintf(stderr, "[BLINK] DUMP COMPLETE: %d images frames %llu-%llu -> %s\n",
            written, (unsigned long long)lo, (unsigned long long)hi, dir.c_str());
    fflush(stderr);
    printf("[BLINK] DUMP COMPLETE: %d images frames %llu-%llu -> %s\n",
           written, (unsigned long long)lo, (unsigned long long)hi, dir.c_str());
    fflush(stdout);
    if (detailWritten) {
        fprintf(stderr, "[BLINK] FULLRES COMPLETE: frame=%llu %ux%u bmp=%llu bytes file=%s\n",
                (unsigned long long)detail.hsFrame, detail.width, detail.height,
                (unsigned long long)detailBmpBytes, detailName);
        fflush(stderr);
    }

    {
        char m[512];
        if (detailWritten) {
            snprintf(m, sizeof(m), "BLINK DUMPED  %d context + FULLRES f=%llu  ->  blinkdump_%s",
                     written, (unsigned long long)detail.hsFrame, stamp);
        } else {
            snprintf(m, sizeof(m), "BLINK DUMPED  %d frames  %llu-%llu  ->  blinkdump_%s  (on your Desktop)",
                     written, (unsigned long long)lo, (unsigned long long)hi, stamp);
        }
        setDumpMsg(m, 25);   // long hold: he needs time to read it and go find the folder
    }

    g_dumpInFlight.store(false);
}

void dispatchPendingDump(DetailEntry detail) {
    std::vector<Entry> frames = std::move(g_pendingDumpFrames);
    std::string trigger = std::move(g_pendingDumpTrigger);
    g_pendingDumpFrames.clear();
    g_pendingDumpTrigger.clear();
    g_detailWorkerReading.store(detail.px != nullptr);
    std::thread(dumpWorker, std::move(frames), detail, std::move(trigger)).detach();
}

// Freeze the ring and hold it until the trigger frame's native-resolution readback is ready.
// The render thread pays pointer moves, never a 92 MB copy.
bool triggerDump(const char* trigger) {
    bool expected = false;
    if (!g_dumpInFlight.compare_exchange_strong(expected, true)) return false;  // one at a time

    {
        std::lock_guard<std::mutex> lk(g_ringMx);
        // Reorder oldest-first so the dump reads chronologically.
        g_pendingDumpFrames.clear();
        g_pendingDumpFrames.reserve(g_ring.size());
        int n = g_ringFilled.load();
        int start = (n == (int)g_ring.size()) ? g_ringHead : 0;
        for (int i = 0; i < n; ++i)
            g_pendingDumpFrames.push_back(std::move(g_ring[(start + i) % (int)g_ring.size()]));
        // Entries are now empty; RecordFrame re-grows them one per frame (D4).
        g_ring.assign(g_ring.size(), Entry{});
        g_ringHead = 0;
        g_ringFilled.store(0);
    }
    g_pendingDumpTrigger = trigger;

    fprintf(stderr, "[BLINK] TRIGGER (%s) — freezing %d frames, capturing trigger detail\n",
            trigger, (int)g_pendingDumpFrames.size());
    fflush(stderr);
    {
        char m[256];
        snprintf(m, sizeof(m), "BLINK: freezing %d frames + FULLRES detail...",
                 (int)g_pendingDumpFrames.size());
        setDumpMsg(m, 60);   // superseded by the COMPLETE message the moment encoding ends
    }

    return true;
}

// PIN_RENDER. This is deliberately a separate PRESENT->TRANSFER->PRESENT bracket before the
// existing low-res path, so ring decimation/dedupe and the proven blit remain byte-for-byte
// unchanged. It runs once per accepted trigger, including when that frame is decimated.
bool recordDetailFrame(const FrameHook& h, uint64_t hsFrame) {
    const uint64_t rgbaBytes64 = (uint64_t)h.srcExtent.width * h.srcExtent.height * 4u;
    if (rgbaBytes64 == 0 || rgbaBytes64 > (uint64_t)SIZE_MAX) return false;
    const VkDeviceSize rgbaBytes = (VkDeviceSize)rgbaBytes64;

    LARGE_INTEGER t0, t1;
    QueryPerformanceCounter(&t0);
    if (!ensureDetailBuffer(h, rgbaBytes)) {
        QueryPerformanceCounter(&t1);
        fprintf(stderr, "[BLINK] FULLRES FAILED: buffer setup frame=%llu %ux%u cpu=%.3fms dumpDir=%s\n",
                (unsigned long long)hsFrame, h.srcExtent.width, h.srcExtent.height,
                qpcMs(t0, t1), g_dumpParent.c_str());
        fflush(stderr);
        return false;
    }

    VkImageMemoryBarrier pre{};
    pre.sType                       = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    pre.srcQueueFamilyIndex         = VK_QUEUE_FAMILY_IGNORED;
    pre.dstQueueFamilyIndex         = VK_QUEUE_FAMILY_IGNORED;
    pre.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    pre.subresourceRange.levelCount = 1;
    pre.subresourceRange.layerCount = 1;
    pre.image         = h.srcImage;
    pre.oldLayout     = VK_IMAGE_LAYOUT_PRESENT_SRC_KHR;
    pre.newLayout     = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    pre.srcAccessMask = 0;
    pre.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    vkCmdPipelineBarrier(h.cmd, VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                         VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 0, nullptr, 0, nullptr, 1, &pre);

    VkBufferImageCopy region{};
    region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    region.imageSubresource.layerCount = 1;
    region.imageExtent = { h.srcExtent.width, h.srcExtent.height, 1 };
    vkCmdCopyImageToBuffer(h.cmd, h.srcImage, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                           g_detail.buf, 1, &region);

    VkImageMemoryBarrier post = pre;
    post.oldLayout     = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    post.newLayout     = VK_IMAGE_LAYOUT_PRESENT_SRC_KHR;
    post.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    post.dstAccessMask = 0;
    vkCmdPipelineBarrier(h.cmd, VK_PIPELINE_STAGE_TRANSFER_BIT,
                         VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, 0,
                         0, nullptr, 0, nullptr, 1, &post);

    QueryPerformanceCounter(&t1);
    g_detail.pending = true;
    g_detail.slot = h.slot % kMaxSlots;
    g_detail.entry = DetailEntry{};
    g_detail.entry.hsFrame = hsFrame;
    g_detail.entry.engineFrame = h.engineFrame;
    g_detail.entry.unixMs = nowUnixMs();
    g_detail.entry.width = h.srcExtent.width;
    g_detail.entry.height = h.srcExtent.height;
    g_detail.entry.rgbaBytes = (size_t)rgbaBytes64;
    g_detail.entry.px = static_cast<const uint8_t*>(g_detail.mapped);
    g_detail.entry.bgra = g_srcIsBGRA;
    g_detail.entry.triggerCpuMs = qpcMs(t0, t1);

    fprintf(stderr, "[BLINK] FULLRES queued: frame=%llu %ux%u rgba=%llu bytes trigger_cpu=%.3fms dumpDir=%s\n",
            (unsigned long long)hsFrame, h.srcExtent.width, h.srcExtent.height,
            (unsigned long long)rgbaBytes64, g_detail.entry.triggerCpuMs, g_dumpParent.c_str());
    fflush(stderr);
    return true;
}

void harvestDetailFrame(uint32_t slot) {
    if (!g_detail.pending || g_detail.slot != slot) return;
    LARGE_INTEGER t0, t1;
    QueryPerformanceCounter(&t0);
    DetailEntry detail = g_detail.entry;
    g_detail.pending = false;
    QueryPerformanceCounter(&t1);
    detail.readyCpuMs = qpcMs(t0, t1);
    fprintf(stderr, "[BLINK] FULLRES ready: frame=%llu %ux%u ready_cpu=%.3fms; encoding off-thread\n",
            (unsigned long long)detail.hsFrame, detail.width, detail.height, detail.readyCpuMs);
    fflush(stderr);
    dispatchPendingDump(detail);
}

// F12 edge-detect, restricted to our own foreground window so a browser devtools F12
// cannot fire a dump behind our back.
bool dumpKeyPressed() {
    static bool wasDown = false;
    bool down = (GetAsyncKeyState(kDumpKey) & 0x8000) != 0;
    if (down) {
        DWORD pid = 0;
        GetWindowThreadProcessId(GetForegroundWindow(), &pid);
        if (pid != GetCurrentProcessId()) down = false;
    }
    bool edge = down && !wasDown;
    wasDown = down;
    return edge;
}

} // namespace

// ---------------------------------------------------------------------------
// Public entry points
// ---------------------------------------------------------------------------

bool Enabled() {
    readConfig();
    return g_enabled && !g_gpuFailed;
}

void LatchFrame(uint32_t slot) {
    readConfig();
    if (!g_enabled || g_gpuFailed) return;
    g_slotLatch[slot % kMaxSlots].store(g_hsFrame.load(std::memory_order_relaxed),
                                        std::memory_order_relaxed);
}

void SetHaskellFrame(uint64_t f) {
    g_hsFrame.store(f, std::memory_order_relaxed);
    if (!g_hsPublished.load(std::memory_order_relaxed))
        g_hsPublished.store(true, std::memory_order_relaxed);
}
uint64_t CurrentFrame()          { return g_hsFrame.load(std::memory_order_relaxed); }

void RecordFrame(const FrameHook& h) {
    readConfig();
    if (!g_enabled || g_gpuFailed) return;
    if (!h.cmd || !h.srcImage || h.srcExtent.width == 0 || h.srcExtent.height == 0) return;

    if (g_gpuReady && g_dstFormat != h.srcFormat) {   // swapchain rebuilt with a new format
        destroyGpu(h.device);
    }
    if (!g_gpuReady) {
        if (!initGpu(h)) {
            destroyGpu(h.device);
            g_gpuFailed = true;
            fprintf(stderr, "[BLINK] DISABLED: GPU resource setup failed\n");
            fflush(stderr);
            return;
        }
        g_gpuReady = true;
    }

    const uint32_t slot = h.slot % kMaxSlots;
    Slot& s = g_slots[slot];
    const size_t bytes = (size_t)kCapW * kCapH * 4;

    // The owning frame-slot fence was waited before this hook, exactly like the low-res
    // staging harvest below. The detail buffer itself is not copied: the dump worker reads
    // its one mapped native-resolution payload after this handoff.
    harvestDetailFrame(slot);

    // --- harvest: the previous capture into THIS slot is complete (its fence was waited
    // in prepareFrame before we got here — see D3), so the mapped memory is readable now.
    if (s.pending) {
        LARGE_INTEGER t0, t1;
        QueryPerformanceCounter(&t0);
        std::lock_guard<std::mutex> lk(g_ringMx);
        if (!g_ring.empty()) {
            Entry& e = g_ring[g_ringHead];
            if (e.px.size() != bytes) e.px.resize(bytes);
            memcpy(e.px.data(), s.mapped, bytes);
            e.hsFrame     = s.hsFrame;
            e.engineFrame = s.engineFrame;
            e.unixMs      = s.unixMs;
            g_ringHead = (g_ringHead + 1) % (int)g_ring.size();
            if (g_ringFilled.load() < (int)g_ring.size()) g_ringFilled.fetch_add(1);
        }
        s.pending = false;
        QueryPerformanceCounter(&t1);
        g_harvestMsAccum += qpcMs(t0, t1);
        ++g_harvestSamples;
    }

    // The number burned into THIS image, latched at engine-frame start on the render thread.
    // Falls back to the live counter only before the first latch has been taken.
    uint64_t hsFrame = g_slotLatch[slot].load(std::memory_order_relaxed);
    if (hsFrame == 0) hsFrame = g_hsFrame.load(std::memory_order_relaxed);
    if (!g_hsPublished.load(std::memory_order_relaxed)) {
        hsFrame = h.engineFrame;                 // stale-exe fallback -- see g_hsPublished
        static bool warned = false;
        if (!warned && h.engineFrame > 120) {
            warned = true;
            fprintf(stderr, "[BLINK] WARNING: Haskell never called renderer_blink_frame -- "
                            "stamping ENGINE frame numbers, which are NOT the f=N you replay to. "
                            "Rebuild the viewer (cabal build opengirl).\n");
            fflush(stderr);
            setDumpMsg("BLINK WARNING: engine frame numbers (stale exe) - NOT replayable f=N", 30);
        }
    }

    // --- dump triggers (key, or the headless test hook)
    bool detailTrigger = false;
    if (dumpKeyPressed()) detailTrigger = triggerDump("F12");
    if (g_testDumpAt >= 0 && (long long)hsFrame == g_testDumpAt)
        detailTrigger = triggerDump("test-dump") || detailTrigger;
    if (detailTrigger && !recordDetailFrame(h, hsFrame)) {
        fprintf(stderr, "[BLINK] FULLRES unavailable: dumping low-res context only\n");
        fflush(stderr);
        dispatchPendingDump(DetailEntry{});
    }

    // --- decimation
    if (g_everyN > 1 && (hsFrame % (uint64_t)g_everyN) != 0) return;

    // --- dedupe: one ring entry per Haskell frame. Without this a repeated stamp writes two
    // ring entries that collapse to ONE file on dump, so the manifest claims N rows while
    // N-1 images exist -- a diagnostic that miscounts itself is worse than none.
    if (hsFrame == g_lastStamped) return;
    g_lastStamped = hsFrame;

    // --- record this frame's blit into the frame command buffer (no extra submit)
    VkImageMemoryBarrier b{};
    b.sType                       = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    b.srcQueueFamilyIndex         = VK_QUEUE_FAMILY_IGNORED;
    b.dstQueueFamilyIndex         = VK_QUEUE_FAMILY_IGNORED;
    b.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    b.subresourceRange.levelCount = 1;
    b.subresourceRange.layerCount = 1;

    VkImageMemoryBarrier pre[2] = {b, b};
    pre[0].image         = h.srcImage;
    pre[0].oldLayout     = VK_IMAGE_LAYOUT_PRESENT_SRC_KHR;
    pre[0].newLayout     = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    pre[0].srcAccessMask = 0;
    pre[0].dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    pre[1].image         = s.dstImage;
    pre[1].oldLayout     = VK_IMAGE_LAYOUT_UNDEFINED;
    pre[1].newLayout     = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
    pre[1].srcAccessMask = 0;
    pre[1].dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    vkCmdPipelineBarrier(h.cmd, VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                         VK_PIPELINE_STAGE_TRANSFER_BIT, 0, 0, nullptr, 0, nullptr, 2, pre);

    VkImageBlit blit{};
    blit.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    blit.srcSubresource.layerCount = 1;
    blit.srcOffsets[1] = { (int32_t)h.srcExtent.width, (int32_t)h.srcExtent.height, 1 };
    blit.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    blit.dstSubresource.layerCount = 1;
    blit.dstOffsets[1] = { (int32_t)kCapW, (int32_t)kCapH, 1 };
    vkCmdBlitImage(h.cmd,
                   h.srcImage, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                   s.dstImage, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                   1, &blit, VK_FILTER_LINEAR);

    VkImageMemoryBarrier mid = b;
    mid.image         = s.dstImage;
    mid.oldLayout     = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
    mid.newLayout     = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    mid.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    mid.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    vkCmdPipelineBarrier(h.cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                         0, 0, nullptr, 0, nullptr, 1, &mid);

    VkBufferImageCopy region{};
    region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    region.imageSubresource.layerCount = 1;
    region.imageExtent = { kCapW, kCapH, 1 };
    vkCmdCopyImageToBuffer(h.cmd, s.dstImage, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                           s.buf, 1, &region);

    // restore the swapchain image for presentation
    VkImageMemoryBarrier post = b;
    post.image         = h.srcImage;
    post.oldLayout     = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    post.newLayout     = VK_IMAGE_LAYOUT_PRESENT_SRC_KHR;
    post.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    post.dstAccessMask = 0;
    vkCmdPipelineBarrier(h.cmd, VK_PIPELINE_STAGE_TRANSFER_BIT,
                         VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, 0, 0, nullptr, 0, nullptr, 1, &post);

    s.pending     = true;
    s.hsFrame     = hsFrame;
    s.engineFrame = h.engineFrame;
    s.unixMs      = nowUnixMs();
    ++g_capturedTotal;

    if ((g_capturedTotal % 300) == 0) {
        double avg = g_harvestSamples ? (g_harvestMsAccum / g_harvestSamples) : 0.0;
        fprintf(stderr, "[BLINK] f=%llu captured=%llu ring=%d/%d res=%ux%u harvest=%.3fms key=F12\n",
                (unsigned long long)hsFrame, (unsigned long long)g_capturedTotal,
                g_ringFilled.load(), g_ringCap, kCapW, kCapH, avg);
        fflush(stderr);
        g_harvestMsAccum = 0.0;
        g_harvestSamples = 0;
    }
}

void DrawOverlay() {
    readConfig();
    if (!g_enabled || !g_overlayEnabled || g_gpuFailed) return;
    ImDrawList* dl = ImGui::GetForegroundDrawList();
    if (!dl) return;
    char txt[160];
    const int filled = g_ringFilled.load(std::memory_order_relaxed);
    snprintf(txt, sizeof(txt), "BLINK f=%llu  ring=%d/%d  [F12] dump",
             (unsigned long long)g_hsFrame.load(std::memory_order_relaxed), filled, g_ringCap);

    // The capture is a 1/3 downscale (1920 -> 640), so the default ~13px font would land at
    // ~4px in the dumped image and be unreadable -- the frame number would be lost exactly
    // where it matters. Draw at 34px so it survives the blit at ~11px. Placed below the
    // menu + status bar (~90px at uiScale 1.5) with an opaque plate behind it, so it stays
    // legible over any world content and does not fight the Haskell status bar.
    ImFont* font = ImGui::GetFont();
    const float sz = 34.0f;
    const ImVec2 pos(14.0f, 96.0f);
    const ImVec2 ext = font->CalcTextSizeA(sz, FLT_MAX, 0.0f, txt);
    dl->AddRectFilled(ImVec2(pos.x - 6.0f, pos.y - 4.0f),
                      ImVec2(pos.x + ext.x + 6.0f, pos.y + ext.y + 4.0f),
                      IM_COL32(0, 0, 0, 170), 4.0f);
    dl->AddText(font, sz, pos, IM_COL32(255, 235, 90, 255), txt);

    // Dump status, right under the counter. This is the ONLY confirmation the owner gets
    // that a dump landed and where it went -- he does not read the terminal.
    std::string msg;
    {
        std::lock_guard<std::mutex> lk(g_msgMx);
        if (!g_dumpMsg.empty() && nowUnixMs() < g_dumpMsgUntilMs) msg = g_dumpMsg;
    }
    if (!msg.empty()) {
        const ImVec2 mpos(pos.x, pos.y + ext.y + 12.0f);
        const ImVec2 mext = font->CalcTextSizeA(sz, FLT_MAX, 0.0f, msg.c_str());
        dl->AddRectFilled(ImVec2(mpos.x - 6.0f, mpos.y - 4.0f),
                          ImVec2(mpos.x + mext.x + 6.0f, mpos.y + mext.y + 4.0f),
                          IM_COL32(10, 40, 10, 210), 4.0f);
        dl->AddText(font, sz, mpos, IM_COL32(140, 255, 140, 255), msg.c_str());
    }
}

// ── ARM LABEL ────────────────────────────────────────────────────────────────────────
// One line naming every arm that is NOT at its shipped default, so the owner's live
// gating is arm-aware. Silent when everything is default. See the header for the incident.
void DrawArmLabel() {
    // Env is read once: arms are latched at init everywhere else, so re-reading would be
    // the only place in the engine where an arm could appear to change mid-session.
    static bool  s_init = false;
    static std::string s_label;
    if (!s_init) {
        s_init = true;
        struct Arm { const char* env; const char* off; const char* name; };
        // `off` is the value that means "NOT the shipped default".
        static const Arm arms[] = {
            { "OPENGIRL_HIZ_MIP0",         "0",    "mip0reg=OFF(control)" },
            { "OPENGIRL_HIZ_NEARGUARD",    "0",    "nearGuard=OFF(control)" },
            { "OPENGIRL_HIZ_AGEEVICT",     "0",    "ageEvict=OFF(control)" },
            { "OPENGIRL_HIZ_NEARPOINT",    "0",    "nearPoint=OFF(control)" },
            { "OPENGIRL_HIZ_TILE_ANCHOR",  "0",    "tileAnchor=OFF(control)" },
        };
        for (const auto& a : arms) {
            const char* v = og_getenv(a.env);
            if (v && v[0] == a.off[0]) {
                if (!s_label.empty()) s_label += "  ";
                s_label += a.name;
            }
        }
        // The transparent comparator is a 3-way selector, not a boolean.
        if (const char* o = og_getenv("OPENGIRL_TRNORDER")) {
            if (o[0] == 'n' || o[0] == 'N') {
                if (!s_label.empty()) s_label += "  ";
                s_label += "comparator=OFF(control)";
            } else if (o[0] == 'a' || o[0] == 'A') {
                if (!s_label.empty()) s_label += "  ";
                s_label += "faceOrder=ASC";
            }
        }
        if (!s_label.empty()) s_label = "ARM: " + s_label;
    }
    if (s_label.empty()) return;   // everything default — say nothing

    ImDrawList* dl = ImGui::GetForegroundDrawList();
    if (!dl) return;
    ImFont* font = ImGui::GetFont();
    if (!font) return;
    const float sz = 34.0f;
    // Top-right, clear of the blink counter (top-left) and the Haskell status bar.
    const ImVec2 ext = font->CalcTextSizeA(sz, FLT_MAX, 0.0f, s_label.c_str());
    const ImVec2 pos(ImGui::GetIO().DisplaySize.x - ext.x - 20.0f, 96.0f);
    dl->AddRectFilled(ImVec2(pos.x - 6.0f, pos.y - 4.0f),
                      ImVec2(pos.x + ext.x + 6.0f, pos.y + ext.y + 4.0f),
                      IM_COL32(60, 0, 0, 210), 4.0f);
    dl->AddText(font, sz, pos, IM_COL32(255, 140, 140, 255), s_label.c_str());
}

void Shutdown(VkDevice device) {
    // The detail BMP reads mapped Vulkan memory directly. Usually it finishes long before
    // shutdown; if the user closes during that one write, do not free under the worker.
    while (g_detailWorkerReading.load()) Sleep(1);
    if (device != VK_NULL_HANDLE && g_gpuReady) destroyGpu(device);
    if (device != VK_NULL_HANDLE && g_detail.buf != VK_NULL_HANDLE) destroyDetailBuffer(device);
}

} // namespace blink
