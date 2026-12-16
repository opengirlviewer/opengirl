// [VRAM-LEDGER] implementation — see vram_ledger.h for what this is and why the
// interposition is done with macros rather than with per-subsystem accessors.
//
// NOTE ON THIS FILE'S OWN INCLUDES: it must reach the REAL vkAllocateMemory /
// vkFreeMemory, so it deliberately does NOT let the macros from vram_ledger.h
// apply to its forwarding calls. Every forward uses the parenthesized form
// `(vkAllocateMemory)(...)`, which suppresses function-like macro expansion.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"

#include <cstdio>
#include <cstring>
#include <mutex>
#include <unordered_map>
#include <vector>
#include <algorithm>

namespace {

// One record per SOURCE LINE that has ever allocated device memory. Bounded and
// tiny: the whole engine has ~25 such lines outside vendored code. Cumulative
// counters live here; LIVE bytes are derived from the handle map at report time
// (see reportLocked) so that a site which mixes memory types is still split
// correctly between DEVICE_LOCAL and host without per-site bucket bookkeeping.
struct Site {
    const char* file  = nullptr;   // as given by __FILE__ / __builtin_FILE()
    int         line  = 0;
    uint64_t    allocB = 0;        // cumulative bytes ever allocated here
    uint64_t    freeB  = 0;        // cumulative bytes ever freed from here
    uint32_t    nAlloc = 0;
    uint32_t    nFree  = 0;
};

// What we remember about one live VkDeviceMemory handle.
struct Rec {
    uint16_t site  = 0;
    uint32_t memType = 0;
    uint64_t bytes = 0;
};

constexpr size_t MAX_SITES = 192;

std::mutex                             g_mu;
Site                                   g_sites[MAX_SITES];
size_t                                 g_siteCount = 0;
std::unordered_map<uint64_t, Rec>      g_live;

bool                                   g_memPropsBound = false;
VkPhysicalDeviceMemoryProperties       g_memProps{};

// Swapchain footprint — driver-side, never a VkDeviceMemory we own.
uint64_t g_swapchainBytes = 0;
uint32_t g_swapchainImages = 0;
uint32_t g_swapchainW = 0, g_swapchainH = 0;

// Drift guard: allocations the driver satisfied that we somehow failed to
// record, and frees of handles we never saw. Both should be exactly zero; if
// either is nonzero the tiling below is void and the report says so.
uint64_t g_untrackedFrees = 0;

// Basename of a __FILE__, so the report is readable regardless of how the build
// system spelled the path.
const char* baseName(const char* p) {
    if (!p) return "?";
    const char* b = p;
    for (const char* s = p; *s; ++s)
        if (*s == '/' || *s == '\\') b = s + 1;
    return b;
}

// Find-or-create the record for a source line. Compared by basename+line rather
// than by pointer identity, so an allocation inside an inline function in a
// HEADER (host_atlas.h has one) merges into a single row instead of appearing
// once per translation unit that included it.
uint16_t siteIndexLocked(const char* file, int line) {
    const char* fb = baseName(file);
    for (size_t i = 0; i < g_siteCount; ++i)
        if (g_sites[i].line == line && std::strcmp(baseName(g_sites[i].file), fb) == 0)
            return static_cast<uint16_t>(i);
    if (g_siteCount >= MAX_SITES) return 0;   // saturate into row 0 rather than grow
    g_sites[g_siteCount].file = file;
    g_sites[g_siteCount].line = line;
    return static_cast<uint16_t>(g_siteCount++);
}

bool isDeviceLocalLocked(uint32_t memType) {
    if (!g_memPropsBound || memType >= g_memProps.memoryTypeCount) return false;
    return (g_memProps.memoryTypes[memType].propertyFlags &
            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT) != 0;
}

// Bytes per pixel for the handful of swapchain-eligible formats. Only used for
// the analytic swapchain estimate, which is labelled as an estimate wherever it
// is printed.
uint32_t bppForFormat(VkFormat f) {
    switch (f) {
        case VK_FORMAT_R8G8B8A8_UNORM:
        case VK_FORMAT_R8G8B8A8_SRGB:
        case VK_FORMAT_B8G8R8A8_UNORM:
        case VK_FORMAT_B8G8R8A8_SRGB:
        case VK_FORMAT_A2B10G10R10_UNORM_PACK32:
        case VK_FORMAT_A2R10G10B10_UNORM_PACK32:
            return 4;
        case VK_FORMAT_R16G16B16A16_SFLOAT:
            return 8;
        default:
            return 4;
    }
}

constexpr double MB = 1024.0 * 1024.0;

}  // namespace

// ---------------------------------------------------------------------------

VkResult slVramLedgerAlloc(VkDevice device,
                           const VkMemoryAllocateInfo* pAllocateInfo,
                           const VkAllocationCallbacks* pAllocator,
                           VkDeviceMemory* pMemory,
                           const char* file, int line) {
    // Forward FIRST and unconditionally. The ledger must never change whether
    // an allocation succeeds, nor what the caller's OOM path sees.
    const double dq0 = slDiagWaitOn() ? slDiagQpcMs() : 0.0;   /* [r8 DIAG] */
    VkResult r = (vkAllocateMemory)(device, pAllocateInfo, pAllocator, pMemory);
    if (slDiagWaitOn()) slDiagNoteMs("vkAllocateMemory", dq0, file, line);
    if (r != VK_SUCCESS || !pAllocateInfo || !pMemory || *pMemory == VK_NULL_HANDLE)
        return r;

    std::lock_guard<std::mutex> lk(g_mu);
    uint16_t si = siteIndexLocked(file, line);
    g_sites[si].allocB += pAllocateInfo->allocationSize;
    g_sites[si].nAlloc += 1;
    Rec rec;
    rec.site    = si;
    rec.memType = pAllocateInfo->memoryTypeIndex;
    rec.bytes   = pAllocateInfo->allocationSize;
    g_live[reinterpret_cast<uint64_t>(*pMemory)] = rec;
    return r;
}

void slVramLedgerFree(VkDevice device,
                      VkDeviceMemory memory,
                      const VkAllocationCallbacks* pAllocator) {
    if (memory != VK_NULL_HANDLE) {
        std::lock_guard<std::mutex> lk(g_mu);
        auto it = g_live.find(reinterpret_cast<uint64_t>(memory));
        if (it != g_live.end()) {
            g_sites[it->second.site].freeB += it->second.bytes;
            g_sites[it->second.site].nFree += 1;
            g_live.erase(it);
        } else {
            // A handle we never recorded. Either it was allocated from a
            // translation unit that does not include vram_ledger.h, or the
            // ledger is broken. Counted, printed, never silently swallowed.
            ++g_untrackedFrees;
        }
    }
    const double dq0 = slDiagWaitOn() ? slDiagQpcMs() : 0.0;   /* [r8 DIAG] */
    (vkFreeMemory)(device, memory, pAllocator);
    if (slDiagWaitOn()) slDiagNoteMs("vkFreeMemory", dq0, "vram_ledger.cpp(free)", 0);
}

void slVramLedgerReattribute(VkDeviceMemory memory, const char* file, int line) {
    if (memory == VK_NULL_HANDLE || !file) return;
    std::lock_guard<std::mutex> lk(g_mu);
    auto it = g_live.find(reinterpret_cast<uint64_t>(memory));
    if (it == g_live.end()) return;
    uint16_t oldSite = it->second.site;
    uint16_t newSite = siteIndexLocked(file, line);
    if (newSite == oldSite) return;
    // Undo the chokepoint's booking and re-book it against the real caller, so
    // cumulative alloc bytes stay conserved across the move.
    g_sites[oldSite].allocB -= it->second.bytes;
    g_sites[oldSite].nAlloc -= 1;
    g_sites[newSite].allocB += it->second.bytes;
    g_sites[newSite].nAlloc += 1;
    it->second.site = newSite;
}

void slVramLedgerBindPhysicalDevice(VkPhysicalDevice phys) {
    if (phys == VK_NULL_HANDLE) return;
    std::lock_guard<std::mutex> lk(g_mu);
    if (g_memPropsBound) return;
    vkGetPhysicalDeviceMemoryProperties(phys, &g_memProps);
    g_memPropsBound = true;
}

void slVramLedgerNoteSwapchain(uint32_t imageCount, uint32_t width,
                               uint32_t height, VkFormat format) {
    std::lock_guard<std::mutex> lk(g_mu);
    g_swapchainImages = imageCount;
    g_swapchainW = width;
    g_swapchainH = height;
    g_swapchainBytes = (uint64_t)imageCount * (uint64_t)width *
                       (uint64_t)height * (uint64_t)bppForFormat(format);
}

void slVramLedgerReport(float driverUsedMB, float driverBudgetMB, float texTrueMB) {
    std::lock_guard<std::mutex> lk(g_mu);

    // LIVE bytes are derived here, from the handle map rather than from running
    // per-site counters. That is deliberate: it is the only form that stays
    // correct when one site allocates from more than one memory type, and it
    // cannot drift away from the set of handles actually outstanding.
    std::vector<uint64_t> devLive(g_siteCount, 0), hostLive(g_siteCount, 0);
    std::vector<uint32_t> devN(g_siteCount, 0), hostN(g_siteCount, 0);
    uint64_t totDev = 0, totHost = 0;
    for (const auto& kv : g_live) {
        const Rec& r = kv.second;
        if (r.site >= g_siteCount) continue;
        if (isDeviceLocalLocked(r.memType)) {
            devLive[r.site] += r.bytes; devN[r.site] += 1; totDev += r.bytes;
        } else {
            hostLive[r.site] += r.bytes; hostN[r.site] += 1; totHost += r.bytes;
        }
    }

    // Named = everything the ledger can attribute, plus the analytic swapchain.
    // Closing residual = the driver's own number minus all of that. It is what
    // the audit is FOR, so it is computed one way only and never nudged.
    const double namedDevMB   = (double)totDev / MB + (double)g_swapchainBytes / MB;
    const double closingMB    = (double)driverUsedMB - namedDevMB;

    printf("[VRAM-LEDGER] devLiveMB=%.1f hostLiveMB=%.1f swapchainMB=%.1f(est) "
           "namedDevMB=%.1f | usedMB=%.0f budgetMB=%.0f vramP=%.1f%% "
           "| closingResidualMB=%.1f (%.1f%% of used)\n",
           (double)totDev / MB, (double)totHost / MB,
           (double)g_swapchainBytes / MB, namedDevMB,
           (double)driverUsedMB, (double)driverBudgetMB,
           (driverBudgetMB > 0.0f ? (driverUsedMB / driverBudgetMB) * 100.0f : 0.0f),
           closingMB,
           (driverUsedMB > 0.0f ? (closingMB / (double)driverUsedMB) * 100.0 : 0.0));

    // Health of the ledger itself, printed next to the number that depends on
    // it. liveHandles is the map depth; untrackedFrees > 0 means some TU frees
    // memory this ledger never saw allocated, which would make devLive an
    // OVER-count and voids the tiling.
    printf("[VRAM-LEDGER-HEALTH] sites=%zu liveHandles=%zu untrackedFrees=%llu "
           "memPropsBound=%d texTrueMB=%.1f swapImages=%u swapExtent=%ux%u\n",
           g_siteCount, g_live.size(), (unsigned long long)g_untrackedFrees,
           g_memPropsBound ? 1 : 0, (double)texTrueMB,
           g_swapchainImages, g_swapchainW, g_swapchainH);

    // Per-site rows, DEVICE_LOCAL descending. Only sites holding something are
    // printed; a site that allocated and fully released is visible through its
    // cumulative counters on the churn line below rather than as a zero row.
    std::vector<size_t> order(g_siteCount);
    for (size_t i = 0; i < g_siteCount; ++i) order[i] = i;
    std::sort(order.begin(), order.end(),
              [&](size_t a, size_t b) { return devLive[a] > devLive[b]; });

    int rank = 0;
    for (size_t idx : order) {
        if (devLive[idx] == 0 && hostLive[idx] == 0) continue;
        printf("[VRAM-SITE] rank=%d devMB=%.1f hostMB=%.1f n=%u allocMB=%.1f "
               "freeMB=%.1f nAlloc=%u nFree=%u src=%s:%d\n",
               ++rank,
               (double)devLive[idx] / MB, (double)hostLive[idx] / MB,
               devN[idx] + hostN[idx],
               (double)g_sites[idx].allocB / MB, (double)g_sites[idx].freeB / MB,
               g_sites[idx].nAlloc, g_sites[idx].nFree,
               baseName(g_sites[idx].file), g_sites[idx].line);
    }
    fflush(stdout);
}

// ---------------------------------------------------------------------------
// [GI2 r8 DIAG, lane M 2026-10-10] THROWAWAY: the diag_waits.h blocking-call trace (OPENGIRL_LADDER_GPU_TRACE=1 only).
// Forwards use the parenthesized form, so diag_waits.h's macros do not apply here.
// ---------------------------------------------------------------------------
#include <atomic>
#include <cstdlib>
#include "thread_ledger.h"   /* [r8 DIAG] ThreadLedger_ThisThreadRole: 0 render, 1 engine-frame, 2 job-worker, 3 other */

bool slDiagWaitOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_LADDER_GPU_TRACE"); return e && e[0] == '1'; }();
    return v;
}
double slDiagQpcMs() {
    static const double f = [] { LARGE_INTEGER q; QueryPerformanceFrequency(&q); return (double)q.QuadPart; }();
    LARGE_INTEGER c; QueryPerformanceCounter(&c);
    return f > 0 ? (double)c.QuadPart * 1000.0 / f : 0.0;
}
namespace {
struct DiagSmall { unsigned long long n = 0; double sum = 0, q0 = 0; };
thread_local DiagSmall t_diagSmall;
std::atomic<unsigned long long> g_diagLines{ 0 };
}  // namespace
bool slDiagLineOk() {
    const unsigned long long n = g_diagLines.fetch_add(1, std::memory_order_relaxed);
    if (n == 400000ull) std::fprintf(stdout, "[DIAG-WAIT] CAP reached: 400000 trace lines, the trace stops here\n");
    return n < 400000ull;
}
void slDiagNoteMs(const char* fn, double q0, const char* file, int line) {
    const double ms = slDiagQpcMs() - q0;
    if (ms >= 1.0) {
        if (!slDiagLineOk()) return;
        std::fprintf(stdout, "[DIAG-WAIT] fn=%s tid=%lu role=%u qpcMs=%.1f ms=%.2f site=%s:%d\n", fn, (unsigned long)GetCurrentThreadId(),
                     ThreadLedger_ThisThreadRole(), q0, ms,
                     baseName(file ? file : "?"), line);
        return;
    }
    DiagSmall& s = t_diagSmall;
    if (s.n == 0) s.q0 = q0;
    ++s.n; s.sum += ms;
    if (s.sum >= 50.0) {
        if (slDiagLineOk()) std::fprintf(stdout, "[DIAG-WAIT] fn=small tid=%lu role=%u qpcMs=%.1f toQpcMs=%.1f n=%llu ms=%.2f\n", (unsigned long)GetCurrentThreadId(),
                     ThreadLedger_ThisThreadRole(), s.q0,
                     q0 + ms, s.n, s.sum);
        s = DiagSmall();
    }
}
VkResult slDiagWaitForFences(VkDevice d, uint32_t n, const VkFence* f, VkBool32 all, uint64_t timeout, const char* file, int line) {
    if (!slDiagWaitOn()) return (vkWaitForFences)(d, n, f, all, timeout);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkWaitForFences)(d, n, f, all, timeout);
    slDiagNoteMs("vkWaitForFences", q0, file, line);
    return r;
}
VkResult slDiagQueueWaitIdle(VkQueue q, const char* file, int line) {
    if (!slDiagWaitOn()) return (vkQueueWaitIdle)(q);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkQueueWaitIdle)(q);
    slDiagNoteMs("vkQueueWaitIdle", q0, file, line);
    return r;
}
VkResult slDiagDeviceWaitIdle(VkDevice d, const char* file, int line) {
    if (!slDiagWaitOn()) return (vkDeviceWaitIdle)(d);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkDeviceWaitIdle)(d);
    slDiagNoteMs("vkDeviceWaitIdle", q0, file, line);
    return r;
}
VkResult slDiagQueueSubmit(VkQueue q, uint32_t n, const VkSubmitInfo* si, VkFence f, const char* file, int line) {
    if (!slDiagWaitOn()) return (vkQueueSubmit)(q, n, si, f);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkQueueSubmit)(q, n, si, f);
    slDiagNoteMs("vkQueueSubmit", q0, file, line);
    return r;
}
VkResult slDiagAcquireNextImageKHR(VkDevice d, VkSwapchainKHR sc, uint64_t timeout, VkSemaphore s, VkFence f, uint32_t* idx,
                                   const char* file, int line) {
    if (!slDiagWaitOn()) return (vkAcquireNextImageKHR)(d, sc, timeout, s, f, idx);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkAcquireNextImageKHR)(d, sc, timeout, s, f, idx);
    slDiagNoteMs("vkAcquireNextImageKHR", q0, file, line);
    return r;
}
VkResult slDiagQueuePresentKHR(VkQueue q, const VkPresentInfoKHR* pi, const char* file, int line) {
    if (!slDiagWaitOn()) return (vkQueuePresentKHR)(q, pi);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkQueuePresentKHR)(q, pi);
    slDiagNoteMs("vkQueuePresentKHR", q0, file, line);
    return r;
}
VkResult slDiagWaitSemaphores(VkDevice d, const VkSemaphoreWaitInfo* wi, uint64_t timeout, const char* file, int line) {
    if (!slDiagWaitOn()) return (vkWaitSemaphores)(d, wi, timeout);
    const double q0 = slDiagQpcMs();
    const VkResult r = (vkWaitSemaphores)(d, wi, timeout);
    slDiagNoteMs("vkWaitSemaphores", q0, file, line);
    return r;
}
