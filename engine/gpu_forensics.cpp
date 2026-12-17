// TDR-HUNT 2026-08-04 — see gpu_forensics.h for the class this exists to name.
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "gpu_forensics.h"

#include <algorithm>
#include <atomic>
#include <mutex>
#include <string>
#include <unordered_map>
#include <vector>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
#endif

namespace gpufx {
namespace {

// --- shared -----------------------------------------------------------------

bool envOptOut(const char* name) {
    const char* v = og_getenv(name);
    return (v && v[0] == '0' && v[1] == '\0');
}

double nowMs() {
#ifdef _WIN32
    static LARGE_INTEGER freq = []() { LARGE_INTEGER f; QueryPerformanceFrequency(&f); return f; }();
    LARGE_INTEGER c; QueryPerformanceCounter(&c);
    return freq.QuadPart ? (double)c.QuadPart * 1000.0 / (double)freq.QuadPart : 0.0;
#else
    return 0.0;
#endif
}

// --- checkpoints ------------------------------------------------------------

std::atomic<bool>              g_cpArmed{false};
PFN_vkCmdSetCheckpointNV       g_pfnCmdSetCheckpoint = nullptr;
PFN_vkGetQueueCheckpointDataNV g_pfnGetQueueCheckpointData = nullptr;

// Interned marker strings. Never freed by design: the driver keeps the raw
// pointer and hands it back to us after the device is already lost, so these
// must outlive every other subsystem. Bounded by distinct pass-name count.
std::mutex                                  g_markerMutex;
std::unordered_map<std::string, const char*> g_markers;

const char* stageName(VkPipelineStageFlags s) {
    // The driver reports the checkpoint at the stage where it was retired. In
    // practice NVIDIA reports TOP_OF_PIPE for "the GPU has started this" and
    // BOTTOM_OF_PIPE for "the GPU has finished this" — so the pass that is
    // named by TOP but not by BOTTOM is the one that was still executing.
    if (s & VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT) return "BOTTOM_OF_PIPE(finished)";
    if (s & VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT)    return "TOP_OF_PIPE(started)";
    if (s & VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT) return "COMPUTE";
    if (s & VK_PIPELINE_STAGE_ALL_GRAPHICS_BIT)   return "ALL_GRAPHICS";
    if (s & VK_PIPELINE_STAGE_TRANSFER_BIT)       return "TRANSFER";
    return "other";
}

// --- address binding ring ---------------------------------------------------

struct BindEvent {
    uint64_t base;
    uint64_t size;
    uint64_t objectHandle;
    uint64_t seq;
    double   tMs;
    uint32_t objectType;   // VkObjectType
    uint32_t bindingType;  // VkDeviceAddressBindingTypeEXT
    uint32_t internalObj;  // 1 = driver-internal allocation
};

constexpr size_t kRingSize = 16384;

std::atomic<bool>      g_abArmed{false};
std::mutex             g_ringMutex;
std::vector<BindEvent> g_ring;
size_t                 g_ringHead  = 0;   // next write slot
uint64_t               g_ringSeq   = 0;   // monotonic event counter
uint64_t               g_ringWraps = 0;

const char* objTypeName(uint32_t t) {
    switch ((VkObjectType)t) {
        case VK_OBJECT_TYPE_BUFFER:            return "VkBuffer";
        case VK_OBJECT_TYPE_IMAGE:             return "VkImage";
        case VK_OBJECT_TYPE_DEVICE_MEMORY:     return "VkDeviceMemory";
        case VK_OBJECT_TYPE_PIPELINE:          return "VkPipeline";
        case VK_OBJECT_TYPE_SHADER_MODULE:     return "VkShaderModule";
        case VK_OBJECT_TYPE_COMMAND_BUFFER:    return "VkCommandBuffer";
        case VK_OBJECT_TYPE_DESCRIPTOR_SET:    return "VkDescriptorSet";
        case VK_OBJECT_TYPE_UNKNOWN:           return "unknown";
        default:                               return "other";
    }
}

} // namespace

// ============================================================================
// env
// ============================================================================

bool checkpointsWanted() {
    static const bool want = !envOptOut("OPENGIRL_GPU_CHECKPOINTS");
    return want;
}

bool addrBindingWanted() {
    static const bool want = !envOptOut("OPENGIRL_ADDR_BINDING");
    return want;
}

// ============================================================================
// VK_NV_device_diagnostic_checkpoints
// ============================================================================

void initCheckpoints(VkDevice device, bool supported) {
    if (!supported || !checkpointsWanted() || device == VK_NULL_HANDLE) {
        fprintf(stdout, "[GPUFX] checkpoints NOT armed (%s)\n",
                !supported ? "extension unsupported" :
                !checkpointsWanted() ? "OPENGIRL_GPU_CHECKPOINTS=0" : "no device");
        return;
    }
    g_pfnCmdSetCheckpoint = reinterpret_cast<PFN_vkCmdSetCheckpointNV>(
        vkGetDeviceProcAddr(device, "vkCmdSetCheckpointNV"));
    g_pfnGetQueueCheckpointData = reinterpret_cast<PFN_vkGetQueueCheckpointDataNV>(
        vkGetDeviceProcAddr(device, "vkGetQueueCheckpointDataNV"));
    if (!g_pfnCmdSetCheckpoint || !g_pfnGetQueueCheckpointData) {
        fprintf(stdout, "[GPUFX] checkpoints NOT armed (entrypoints unresolvable)\n");
        return;
    }
    g_cpArmed.store(true, std::memory_order_release);
    fprintf(stdout, "[GPUFX] VK_NV_device_diagnostic_checkpoints ARMED — "
                    "the faulting pass will name itself on the next device loss\n");
}

bool checkpointsArmed() { return g_cpArmed.load(std::memory_order_acquire); }

const void* internMarker(const char* name) {
    if (!name) return nullptr;
    std::lock_guard<std::mutex> lk(g_markerMutex);
    auto it = g_markers.find(name);
    if (it != g_markers.end()) return it->second;
    // strdup: deliberately never freed (see header).
    char* copy = _strdup(name);
    g_markers.emplace(std::string(name), copy);
    return copy;
}

void setCheckpoint(VkCommandBuffer cmd, const char* name) {
    if (!g_cpArmed.load(std::memory_order_acquire) || cmd == VK_NULL_HANDLE) return;
    const void* marker = internMarker(name);
    if (marker) g_pfnCmdSetCheckpoint(cmd, marker);
}

void dumpCheckpoints(VkQueue queue) {
    if (!g_cpArmed.load(std::memory_order_acquire) || queue == VK_NULL_HANDLE) {
        fprintf(stderr, "[GPUFX] no checkpoint data (not armed)\n");
        fprintf(stdout, "[GPUFX] no checkpoint data (not armed)\n");
        return;
    }
    uint32_t count = 0;
    g_pfnGetQueueCheckpointData(queue, &count, nullptr);
    if (count == 0) {
        fprintf(stderr, "[GPUFX] checkpoint query returned 0 markers\n");
        fprintf(stdout, "[GPUFX] checkpoint query returned 0 markers\n");
        return;
    }
    std::vector<VkCheckpointDataNV> data(count);
    for (auto& d : data) { d = {}; d.sType = VK_STRUCTURE_TYPE_CHECKPOINT_DATA_NV; }
    g_pfnGetQueueCheckpointData(queue, &count, data.data());

    // Both streams: the launcher captures them in separate files, and the
    // stderr copy is the one that survives a truncated stdout.
    for (FILE* out : {stderr, stdout}) {
        fprintf(out, "[GPUFX] ==== GPU CHECKPOINTS (%u) — last markers retired per stage ====\n", count);
        fprintf(out, "[GPUFX] the pass named by TOP_OF_PIPE but NOT by BOTTOM_OF_PIPE was in flight\n");
        for (uint32_t i = 0; i < count; i++) {
            const char* marker = data[i].pCheckpointMarker
                               ? reinterpret_cast<const char*>(data[i].pCheckpointMarker) : "(null)";
            fprintf(out, "[GPUFX]   [%u] stage=%s (0x%x) marker=\"%s\"\n",
                    i, stageName(data[i].stage), (unsigned)data[i].stage, marker);
        }
        fflush(out);
    }
}

// ============================================================================
// VK_EXT_device_address_binding_report
// ============================================================================

void initAddressBinding(bool supported) {
    if (!supported || !addrBindingWanted()) {
        fprintf(stdout, "[GPUFX] address-binding report NOT armed (%s)\n",
                !supported ? "extension unsupported" : "OPENGIRL_ADDR_BINDING=0");
        return;
    }
    {
        std::lock_guard<std::mutex> lk(g_ringMutex);
        g_ring.assign(kRingSize, BindEvent{});
        g_ringHead = 0; g_ringSeq = 0; g_ringWraps = 0;
    }
    g_abArmed.store(true, std::memory_order_release);
    fprintf(stdout, "[GPUFX] VK_EXT_device_address_binding_report ARMED — "
                    "%zu-entry VA ring; a READ-INVALID will name the object it used to be\n",
            kRingSize);
}

bool addrBindingArmed() { return g_abArmed.load(std::memory_order_acquire); }

void recordAddressBinding(const VkDebugUtilsMessengerCallbackDataEXT* data) {
    if (!g_abArmed.load(std::memory_order_acquire) || !data) return;

    // The binding payload rides the messenger callback data in pNext.
    const VkDeviceAddressBindingCallbackDataEXT* bind = nullptr;
    for (const VkBaseInStructure* p = reinterpret_cast<const VkBaseInStructure*>(data->pNext);
         p != nullptr; p = p->pNext) {
        if (p->sType == VK_STRUCTURE_TYPE_DEVICE_ADDRESS_BINDING_CALLBACK_DATA_EXT) {
            bind = reinterpret_cast<const VkDeviceAddressBindingCallbackDataEXT*>(p);
            break;
        }
    }
    if (!bind) return;

    BindEvent e{};
    e.base         = (uint64_t)bind->baseAddress;
    e.size         = (uint64_t)bind->size;
    e.bindingType  = (uint32_t)bind->bindingType;
    e.internalObj  = (bind->flags & VK_DEVICE_ADDRESS_BINDING_INTERNAL_OBJECT_BIT_EXT) ? 1u : 0u;
    e.objectType   = (data->objectCount > 0) ? (uint32_t)data->pObjects[0].objectType
                                             : (uint32_t)VK_OBJECT_TYPE_UNKNOWN;
    e.objectHandle = (data->objectCount > 0) ? data->pObjects[0].objectHandle : 0ull;
    e.tMs          = nowMs();

    std::lock_guard<std::mutex> lk(g_ringMutex);
    if (g_ring.size() != kRingSize) return;  // not initialised / torn down
    e.seq = ++g_ringSeq;
    g_ring[g_ringHead] = e;
    g_ringHead = (g_ringHead + 1) % kRingSize;
    if (g_ringHead == 0) g_ringWraps++;
}

void dumpAddressBindingSummary() {
    if (!g_abArmed.load(std::memory_order_acquire)) {
        fprintf(stderr, "[GPUFX] address-binding ring not armed\n");
        fprintf(stdout, "[GPUFX] address-binding ring not armed\n");
        return;
    }
    std::lock_guard<std::mutex> lk(g_ringMutex);
    for (FILE* out : {stderr, stdout}) {
        fprintf(out, "[GPUFX] address-binding ring: events=%llu wraps=%llu capacity=%zu\n",
                (unsigned long long)g_ringSeq, (unsigned long long)g_ringWraps, kRingSize);
        fflush(out);
    }
}

void oqwitPlantTick(uint64_t frame);   // [OQWIT PLANT] must-fire test, defined with OQWIT below
void heartbeat() {
    static uint64_t frame = 0;
    oqwitPlantTick(++frame);
    if ((frame % 1800ull) != 0ull) return;
    uint64_t seq = 0, wraps = 0;
    size_t markers = 0;
    {
        std::lock_guard<std::mutex> lk(g_ringMutex);
        seq = g_ringSeq; wraps = g_ringWraps;
    }
    {
        std::lock_guard<std::mutex> lk(g_markerMutex);
        markers = g_markers.size();
    }
    fprintf(stdout, "[GPUFX-HB] f=%llu checkpoints=%s markers=%zu | addrBinding=%s "
                    "bindEvents=%llu ringWraps=%llu\n",
            (unsigned long long)frame,
            g_cpArmed.load(std::memory_order_acquire) ? "ARMED" : "off",
            markers,
            g_abArmed.load(std::memory_order_acquire) ? "ARMED" : "off",
            (unsigned long long)seq, (unsigned long long)wraps);
    fflush(stdout);
}

uint64_t dumpAddressBindingsFor(uint64_t faultAddr, uint64_t precision) {
    if (!g_abArmed.load(std::memory_order_acquire)) return 0;

    // The reported address is only accurate to `precision` bytes, so widen the
    // probe to that granule rather than demanding an exact containment hit.
    const uint64_t gran = precision ? precision : 1ull;
    const uint64_t lo   = faultAddr & ~(gran - 1ull);
    const uint64_t hi   = lo + gran;

    std::vector<BindEvent> hits;
    double newest = 0.0;
    {
        std::lock_guard<std::mutex> lk(g_ringMutex);
        if (g_ring.size() != kRingSize) return 0;
        for (const auto& e : g_ring) {
            if (e.seq == 0) continue;              // never written
            if (e.size == 0) continue;
            const uint64_t end = e.base + e.size;
            if (e.base < hi && lo < end) hits.push_back(e);
            if (e.tMs > newest) newest = e.tMs;
        }
    }
    const double dumpMs = nowMs();

    if (hits.empty()) {
        for (FILE* out : {stderr, stdout}) {
            fprintf(out, "[GPUFX]   0x%llx: NO binding-ring hit "
                         "(address never bound in the retained window, or ring wrapped past it)\n",
                    (unsigned long long)faultAddr);
            fflush(out);
        }
        return 0;
    }
    // [UAF-WIT] 2026-09-24: order by SEQ. This used to walk the ring by array index,
    // which stops being chronological once the ring wraps -- after a wrap the "newest"
    // line and the USE-AFTER-FREE verdict named an event ~93 s old while the real last
    // event (a VkDeviceMemory UNBIND ~2 frames before the fault) printed far down the list.
    std::sort(hits.begin(), hits.end(),
              [](const BindEvent& a, const BindEvent& b) { return a.seq > b.seq; });
    constexpr size_t kPrintMax = 48;
    for (FILE* out : {stderr, stdout}) {
        fprintf(out, "[GPUFX]   0x%llx: %zu binding-ring hit(s), newest first BY SEQ "
                     "(ageRing = ms before the newest ring event, ageDump = ms before this dump):\n",
                (unsigned long long)faultAddr, hits.size());
    }
    for (size_t i = 0; i < hits.size() && i < kPrintMax; ++i) {
        const BindEvent& e = hits[i];
        const bool unbind = (e.bindingType == (uint32_t)VK_DEVICE_ADDRESS_BINDING_TYPE_UNBIND_EXT);
        for (FILE* out : {stderr, stdout}) {
            fprintf(out, "[GPUFX]     %-6s %s handle=0x%llx range=[0x%llx,0x%llx) size=%llu "
                         "ageRing=%.1fms ageDump=%.1fms seq=%llu%s\n",
                    unbind ? "UNBIND" : "BIND",
                    objTypeName(e.objectType),
                    (unsigned long long)e.objectHandle,
                    (unsigned long long)e.base,
                    (unsigned long long)(e.base + e.size),
                    (unsigned long long)e.size,
                    newest > 0.0 ? (newest - e.tMs) : 0.0,
                    dumpMs > 0.0 ? (dumpMs - e.tMs) : 0.0,
                    (unsigned long long)e.seq,
                    e.internalObj ? " [driver-internal]" : "");
            fflush(out);
        }
    }
    if (hits.size() > kPrintMax) {
        for (FILE* out : {stderr, stdout}) {
            fprintf(out, "[GPUFX]     ... %zu older hit(s) omitted\n", hits.size() - kPrintMax);
            fflush(out);
        }
    }
    // The verdict this whole instrument exists to deliver: the NEWEST event on the VA.
    const BindEvent& last = hits.front();
    if (last.bindingType == (uint32_t)VK_DEVICE_ADDRESS_BINDING_TYPE_UNBIND_EXT) {
        for (FILE* out : {stderr, stdout}) {
            fprintf(out, "[GPUFX]     ^^ USE-AFTER-FREE: the newest event on this VA is an UNBIND of %s 0x%llx, "
                         "%.1f ms before this dump. That is our bug, not the driver's.\n",
                    objTypeName(last.objectType), (unsigned long long)last.objectHandle,
                    dumpMs > 0.0 ? (dumpMs - last.tMs) : 0.0);
            fflush(out);
        }
    }
    // The memory object behind the VA: returned when its newest event is an UNBIND
    // (the block was freed), so the caller can name that block's last residents.
    for (const BindEvent& e : hits) {
        if (e.objectType != (uint32_t)VK_OBJECT_TYPE_DEVICE_MEMORY) continue;
        return e.bindingType == (uint32_t)VK_DEVICE_ADDRESS_BINDING_TYPE_UNBIND_EXT ? e.objectHandle : 0;
    }
    return 0;
}

// ============================================================================
// [GQWIT 2026-12-04] graphics-queue step witness in SYSTEM RAM (see the header)
// ============================================================================
namespace {
struct GqWords {   // one 4 KB buffer, mapped once; the GPU writes it, the host reads it only in dumpGqwit
    uint32_t begin[kGqSlots][kGqSteps];
    uint32_t end[kGqSlots][kGqSteps];
    uint32_t oqBegin[kOqLanes];   // [OQWIT] per lane: the newest seq whose first command began (TOP_OF_PIPE)
    uint32_t oqEnd[kOqLanes];     // [OQWIT] per lane: the newest seq whose last command retired (BOTTOM_OF_PIPE)
    uint32_t spare[kGqSlots * kGqSteps * 2 - kOqLanes * 2];
};
static_assert(sizeof(GqWords) == 4096, "GQWIT words = one 4 KB buffer");
std::atomic<bool>             g_gqArmed{false};
bool                          g_gqOffered = false;
PFN_vkCmdWriteBufferMarkerAMD g_pfnWriteMarker = nullptr;   // null = fill-buffer fallback
VkDevice                      g_gqDevice = VK_NULL_HANDLE;
VkBuffer                      g_gqBuf = VK_NULL_HANDLE;
VkDeviceMemory                g_gqMem = VK_NULL_HANDLE;
volatile GqWords*             g_gqWords = nullptr;
char                          g_gqNames[kGqSteps][32] = {};  // render thread writes at BEGIN marks; a torn read = a garbled name only
// [GQWIT land 2026-12-04] host side: which steps the render thread RECORDED a BEGIN mark for, for the newest frame it
// marked on each slot. Every gqwitMark caller is the render thread (endFrameBody / submitAndPresent; the chunked upload
// is called from endFrameBody), so one writer; dumpGqwit reads it relaxed. Lets the range rule drop steps that were
// never recorded this frame (a legal skip: particles off, no chunked upload, skinPos16 off) from the candidates.
struct GqRec { std::atomic<uint32_t> frame{0}; std::atomic<uint64_t> mask{0}; };
GqRec                         g_gqRec[kGqSlots];

// [OQWIT] host side, per lane: the seq counter + a ring of the newest recorded submissions. An entry's fields are
// written before its seq (release); the dump reads seq (acquire) and trusts the entry only when it still matches.
constexpr uint32_t kOqRing = 8;
struct OqEnt {
    std::atomic<uint32_t>    seq{0};
    std::atomic<const char*> site{nullptr};
    std::atomic<int>         line{0};
    std::atomic<double>      recMs{0.0};
    std::atomic<double>      subMs{0.0};      // 0 = not (yet) submitted
    std::atomic<bool>        ended{false};    // the host recorded this seq's END mark
};
struct OqLane { std::atomic<uint32_t> next{0}; OqEnt ring[kOqRing]; };
OqLane                        g_oq[kOqLanes];
// [OQWIT PLANT] must-fire test state per lane: 0 idle, 1 armed (the lane's next END is written STALE = seq-1),
// 2 planted (the lane stays quiet, oqwitBegin returns 0, so no later submission overwrites the planted words).
std::atomic<int>              g_oqPlant[kOqLanes];   // static storage: zero = idle
std::atomic<bool>             g_oqProbe{false};      // [OQWIT PLANT] one probe one-shot owed (set at arm, taken once)

void gqNotArmed(const char* why) { fprintf(stdout, "[GQWIT] NOT armed (%s)\n", why); fflush(stdout); }

// One word write into the witness page: BEGIN at TOP_OF_PIPE, END at BOTTOM_OF_PIPE (an END lands only after every
// earlier command on that queue retired). Fallback without VK_AMD_buffer_marker: a full barrier, then a fill.
void gqWriteWord(VkCommandBuffer cmd, VkDeviceSize off, uint32_t value, bool end) {
    if (g_pfnWriteMarker) {
        g_pfnWriteMarker(cmd, end ? VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT : VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
                         g_gqBuf, off, value);
        return;
    }
    if (end) {
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, 0,
                             0, nullptr, 0, nullptr, 0, nullptr);
    }
    vkCmdFillBuffer(cmd, g_gqBuf, off, sizeof(uint32_t), value);
}
uint32_t oqLaneClamp(uint32_t lane) { return lane < kOqLanes ? lane : kOqLanes - 1; }
} // namespace

bool gqwitWanted() {
    static const bool want = !envOptOut("OPENGIRL_GQWIT");
    return want;
}
// [OQWIT] opt-out, default ON: OPENGIRL_OQWIT=0 turns the out-of-frame submit witness off and leaves GQWIT as it was
// before OQWIT (no lane marks, the words buffer EXCLUSIVE to the graphics family). For an A/B and as a user fallback.
static bool oqwitWanted() {
    static const bool want = !envOptOut("OPENGIRL_OQWIT");
    return want;
}
void gqwitNoteOffered(const char* extName) {
    if (extName && strcmp(extName, VK_AMD_BUFFER_MARKER_EXTENSION_NAME) == 0) g_gqOffered = true;
}
bool gqwitEnableMarkerExt() { return g_gqOffered && gqwitWanted(); }
bool gqwitArmed() { return g_gqArmed.load(std::memory_order_acquire); }

void initGqwit(VkPhysicalDevice phys, VkDevice device, const uint32_t* queueFamilies, uint32_t familyCount) {
    if (!gqwitWanted()) { gqNotArmed("OPENGIRL_GQWIT=0"); return; }
    if (phys == VK_NULL_HANDLE || device == VK_NULL_HANDLE) { gqNotArmed("no device"); return; }
    if (g_gqOffered) {
        g_pfnWriteMarker = reinterpret_cast<PFN_vkCmdWriteBufferMarkerAMD>(
            vkGetDeviceProcAddr(device, "vkCmdWriteBufferMarkerAMD"));
    }
    // [OQWIT] the distinct marking families (UINT32_MAX = absent, e.g. no builder queue).
    uint32_t fams[4] = {}, nf = 0;
    for (uint32_t i = 0; oqwitWanted() && queueFamilies && i < familyCount; i++) {
        const uint32_t f = queueFamilies[i];
        if (f == UINT32_MAX || std::find(fams, fams + nf, f) != fams + nf || nf == 4) continue;
        fams[nf++] = f;
    }
    VkBufferCreateInfo bi = {};
    bi.sType = VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO;
    bi.size = sizeof(GqWords);
    bi.usage = VK_BUFFER_USAGE_TRANSFER_DST_BIT | VK_BUFFER_USAGE_STORAGE_BUFFER_BIT;
    bi.sharingMode = nf > 1 ? VK_SHARING_MODE_CONCURRENT : VK_SHARING_MODE_EXCLUSIVE;
    bi.queueFamilyIndexCount = nf > 1 ? nf : 0;
    bi.pQueueFamilyIndices = nf > 1 ? fams : nullptr;
    VkBuffer buf = VK_NULL_HANDLE;
    if (vkCreateBuffer(device, &bi, nullptr, &buf) != VK_SUCCESS) { gqNotArmed("vkCreateBuffer"); return; }
    VkMemoryRequirements req = {};
    vkGetBufferMemoryRequirements(device, buf, &req);
    VkPhysicalDeviceMemoryProperties mp = {};
    vkGetPhysicalDeviceMemoryProperties(phys, &mp);
    const VkMemoryPropertyFlags need = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
    uint32_t type = UINT32_MAX;
    // Pass 0: system RAM only (a GPU reset cannot touch it). Pass 1: UMA devices offer host-visible types only as
    // device-local; take one and say so.
    for (int pass = 0; pass < 2 && type == UINT32_MAX; pass++) {
        for (uint32_t i = 0; i < mp.memoryTypeCount; i++) {
            const VkMemoryPropertyFlags f = mp.memoryTypes[i].propertyFlags;
            if (!(req.memoryTypeBits & (1u << i)) || (f & need) != need) continue;
            if (pass == 0 && (f & VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT)) continue;
            type = i;
            break;
        }
    }
    if (type == UINT32_MAX) { vkDestroyBuffer(device, buf, nullptr); gqNotArmed("no host-coherent memory type"); return; }
    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = req.size;
    ai.memoryTypeIndex = type;
    VkDeviceMemory mem = VK_NULL_HANDLE;
    void* mapped = nullptr;
    if (vkAllocateMemory(device, &ai, nullptr, &mem) != VK_SUCCESS) {
        vkDestroyBuffer(device, buf, nullptr); gqNotArmed("vkAllocateMemory"); return;
    }
    if (vkBindBufferMemory(device, buf, mem, 0) != VK_SUCCESS ||
        vkMapMemory(device, mem, 0, VK_WHOLE_SIZE, 0, &mapped) != VK_SUCCESS || !mapped) {
        vkDestroyBuffer(device, buf, nullptr); vkFreeMemory(device, mem, nullptr); gqNotArmed("bind/map"); return;
    }
    memset(mapped, 0, sizeof(GqWords));
    g_gqDevice = device; g_gqBuf = buf; g_gqMem = mem;
    g_gqWords = static_cast<volatile GqWords*>(mapped);
    g_gqArmed.store(true, std::memory_order_release);
    const bool devLocal = (mp.memoryTypes[type].propertyFlags & VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT) != 0;
    fprintf(stdout, "[GQWIT] ARMED via %s, memType=%u %s: a lost frame names its unretired graphics-queue step\n",
            g_pfnWriteMarker ? "VK_AMD_buffer_marker" : "vkCmdFillBuffer FALLBACK (+barrier per END mark)",
            type, devLocal ? "(device-local: UMA)" : "(system RAM)");
    if (oqwitWanted())
        fprintf(stdout, "[OQWIT] ARMED lanes=%u sharing=%s families=%u: a loss names each out-of-frame submit lane's "
                        "unretired submission\n", (unsigned)kOqLanes, nf > 1 ? "CONCURRENT" : "EXCLUSIVE", nf);
    else
        fprintf(stdout, "[OQWIT] OFF reason=OPENGIRL_OQWIT=0 (GQWIT unchanged)\n");
    fflush(stdout);
}

void gqwitMark(VkCommandBuffer cmd, uint32_t slot, uint32_t frame, uint32_t step, bool end, const char* name) {
    if (!g_gqArmed.load(std::memory_order_acquire) || cmd == VK_NULL_HANDLE || slot >= kGqSlots || step >= kGqSteps) return;
    if (!end && name && strncmp(g_gqNames[step], name, sizeof(g_gqNames[step]) - 1) != 0) {
        strncpy(g_gqNames[step], name, sizeof(g_gqNames[step]) - 1);   // [31] stays NUL
    }
    // [GQWIT land] the host record of this frame's recorded steps. Single writer: the frame-body thread (the engine
    // thread by default; the render thread under OPENGIRL_ENGINE_THREAD=0; never both). The mask update is a plain
    // load|store, not an atomic OR: a second marking thread (see Renderer_SubmitAndPresent) needs fetch_or first.
    if (!end) {
        GqRec& r = g_gqRec[slot];
        if (r.frame.load(std::memory_order_relaxed) != frame) {
            r.mask.store(0, std::memory_order_relaxed);
            r.frame.store(frame, std::memory_order_relaxed);
        }
        r.mask.store(r.mask.load(std::memory_order_relaxed) | (1ull << step), std::memory_order_relaxed);
    }
    const VkDeviceSize off = (end ? offsetof(GqWords, end) : offsetof(GqWords, begin)) +
                             (VkDeviceSize)(slot * kGqSteps + step) * sizeof(uint32_t);
    gqWriteWord(cmd, off, frame, end);
}

uint32_t oqwitBegin(VkDevice dev, VkCommandBuffer cmd, uint32_t lane, const char* site, int line) {
    // g_gqDevice is written before g_gqArmed's release store: the acquire load makes the compare safe.
    if (!g_gqArmed.load(std::memory_order_acquire) || cmd == VK_NULL_HANDLE || dev != g_gqDevice) return 0;
    if (!oqwitWanted()) return 0;   // seq 0 = not marked: oqwitEnd / oqwitSubmitted then do nothing
    lane = oqLaneClamp(lane);
    if (g_oqPlant[lane].load(std::memory_order_acquire) == 2) return 0;   // [OQWIT PLANT] lane held for the dump
    OqLane& L = g_oq[lane];
    uint32_t seq = L.next.fetch_add(1, std::memory_order_relaxed) + 1;
    if (seq == 0) seq = L.next.fetch_add(1, std::memory_order_relaxed) + 1;   // 0 = "never", skip it on wrap
    OqEnt& e = L.ring[seq % kOqRing];
    e.seq.store(0, std::memory_order_relaxed);
    e.site.store(site, std::memory_order_relaxed);
    e.line.store(line, std::memory_order_relaxed);
    e.recMs.store(nowMs(), std::memory_order_relaxed);
    e.subMs.store(0.0, std::memory_order_relaxed);
    e.ended.store(false, std::memory_order_relaxed);
    e.seq.store(seq, std::memory_order_release);
    gqWriteWord(cmd, offsetof(GqWords, oqBegin) + (VkDeviceSize)lane * sizeof(uint32_t), seq, false);
    return seq;
}

void oqwitEnd(VkCommandBuffer cmd, uint32_t lane, uint32_t seq) {
    if (seq == 0 || cmd == VK_NULL_HANDLE || !g_gqArmed.load(std::memory_order_acquire)) return;
    lane = oqLaneClamp(lane);
    int armed = 1;
    const bool plant = g_oqPlant[lane].compare_exchange_strong(armed, 2, std::memory_order_acq_rel);
    gqWriteWord(cmd, offsetof(GqWords, oqEnd) + (VkDeviceSize)lane * sizeof(uint32_t), plant ? seq - 1 : seq, true);
    OqEnt& e = g_oq[lane].ring[seq % kOqRing];
    if (e.seq.load(std::memory_order_acquire) == seq) e.ended.store(true, std::memory_order_relaxed);
    if (plant) {
        fprintf(stdout, "[OQWIT] PLANT lane=%u seq=%u: END written as %u (stale); lane held until the PLANT dump\n",
                lane, seq, seq - 1);
        fflush(stdout);
    }
}

// [OQWIT PLANT] must-fire test, DIAG ONLY: OPENGIRL_OQWIT_PLANT=<frame> (unset = off; never set in a user build). At that
// heartbeat frame every lane is armed; each lane's next END is written stale, so its real GPU-written BEGIN word stands
// alone, exactly as a submission that never retired. 600 frames later dumpGqwit("OQWIT-PLANT") must print INFLIGHT for
// every lane that ran in the window (and IDLE for the rest): a lane that cannot be shown to fire is a dead witness.
void oqwitPlantTick(uint64_t frame) {
    static const uint64_t at = []() -> uint64_t {
        const char* v = og_getenv("OPENGIRL_OQWIT_PLANT");
        return v ? strtoull(v, nullptr, 10) : 0;
    }();
    if (at == 0 || (frame != at && frame != at + 600)) return;
    if (!g_gqArmed.load(std::memory_order_acquire)) {
        if (frame == at) { fprintf(stdout, "[OQWIT] PLANT skipped at frame %llu (not armed)\n", (unsigned long long)frame); fflush(stdout); }
        return;
    }
    if (frame == at) {
        for (uint32_t l = 0; l < kOqLanes; l++) g_oqPlant[l].store(1, std::memory_order_release);
        g_oqProbe.store(true, std::memory_order_release);   // prepareFrame submits one probe one-shot (lane 0 must fire)
        fprintf(stdout, "[OQWIT] PLANT armed at frame %llu: every lane's next END goes stale; probe one-shot owed\n",
                (unsigned long long)frame);
        fflush(stdout);
        return;
    }
    uint32_t planted = 0;
    for (uint32_t l = 0; l < kOqLanes; l++) planted += g_oqPlant[l].load(std::memory_order_acquire) == 2 ? 1u : 0u;
    char why[64];
    snprintf(why, sizeof why, "OQWIT-PLANT planted=%u", planted);
    dumpGqwit(why);
    for (uint32_t l = 0; l < kOqLanes; l++) g_oqPlant[l].store(0, std::memory_order_release);
    fprintf(stdout, "[OQWIT] PLANT done at frame %llu: planted=%u lanes released\n", (unsigned long long)frame, planted);
    fflush(stdout);
}

bool oqwitPlantProbeDue() {
    if (!g_oqProbe.load(std::memory_order_relaxed)) return false;   // every frame, env unset: one relaxed load
    return g_oqProbe.exchange(false, std::memory_order_acq_rel);
}

void oqwitSubmitted(uint32_t lane, uint32_t seq) {
    if (seq == 0) return;
    OqEnt& e = g_oq[oqLaneClamp(lane)].ring[seq % kOqRing];
    if (e.seq.load(std::memory_order_acquire) == seq) e.subMs.store(nowMs(), std::memory_order_relaxed);
}

void dumpGqwit(const char* why) {
    if (!g_gqArmed.load(std::memory_order_acquire) || !g_gqWords) {
        fprintf(stderr, "[GQWIT] no witness at %s (not armed)\n", why ? why : "?");
        fprintf(stdout, "[GQWIT] no witness at %s (not armed)\n", why ? why : "?");
        return;
    }
    // Snapshot first: the words are live, GPU-written system RAM.
    uint32_t b[kGqSlots][kGqSteps], e[kGqSlots][kGqSteps];
    char names[kGqSteps][32];
    for (uint32_t s = 0; s < kGqSlots; s++)
        for (uint32_t k = 0; k < kGqSteps; k++) { b[s][k] = g_gqWords->begin[s][k]; e[s][k] = g_gqWords->end[s][k]; }
    for (uint32_t k = 0; k < kGqSteps; k++) { memcpy(names[k], g_gqNames[k], 32); names[k][31] = '\0'; }
    uint32_t recF[kGqSlots]; uint64_t recM[kGqSlots];
    for (uint32_t s = 0; s < kGqSlots; s++) {
        recF[s] = g_gqRec[s].frame.load(std::memory_order_relaxed);
        recM[s] = g_gqRec[s].mask.load(std::memory_order_relaxed);
    }
    uint32_t oqB[kOqLanes], oqE[kOqLanes];   // [OQWIT] the lane words, same snapshot
    for (uint32_t l = 0; l < kOqLanes; l++) { oqB[l] = g_gqWords->oqBegin[l]; oqE[l] = g_gqWords->oqEnd[l]; }
    const double dumpMs = nowMs();
    // Per slot, F = the newest frame that began a step on that slot.
    uint32_t order[kGqSlots], F[kGqSlots], n = 0;
    for (uint32_t s = 0; s < kGqSlots; s++) {
        uint32_t f = 0;
        for (uint32_t k = 0; k < kGqSteps; k++) f = std::max(f, b[s][k]);
        F[s] = f;
        if (f) order[n++] = s;
    }
    std::sort(order, order + n, [&](uint32_t x, uint32_t y) { return F[x] < F[y]; });
    for (FILE* out : {stderr, stdout}) {
        fprintf(out, "[GQWIT] ==== graphics-queue step witness at %s (%s) ====\n", why ? why : "?",
                g_pfnWriteMarker ? "buffer_marker" : "fill fallback");
        if (n == 0) fprintf(out, "[GQWIT] no step was ever marked\n");
        for (uint32_t i = 0; i < n; i++) {
            const uint32_t s = order[i], f = F[s];
            int inflight = -1, lastDone = -1, lastBegun = -1, begun = 0, done = 0, skipped = 0;
            char map[kGqSteps * 6 + 1]; size_t mlen = 0; map[0] = '\0';
            for (uint32_t k = 0; k < kGqSteps; k++) {
                const bool B = b[s][k] == f, E = e[s][k] == f;
                if (B) { lastBegun = (int)k; begun++; }
                if (E) { lastDone = (int)k; done++; }
                if (B && !E && inflight < 0) inflight = (int)k;
                if (B || E) mlen += (size_t)snprintf(map + mlen, sizeof(map) - mlen, " %u%s%s", k, B ? "B" : "", E ? "E" : "");
            }
            for (int k = 0; k < lastBegun; k++) if (b[s][k] != f) skipped++;
            // [GQWIT range rule, land 2026-12-04] An END word (BOTTOM_OF_PIPE) lands only after every earlier command
            // retired, so it is trusted. A BEGIN word (TOP_OF_PIPE) can run ahead of a stuck step, and a stuck step's own
            // BEGIN can fail to land (mock M2: begins 11..14 arrived, gpuCulling's never did). So the lowest begun-but-
            // not-ended step k names the hang only when no other candidate sits between it and h, the highest retired
            // step below it. A candidate = a step in h+1..k the render thread RECORDED for frame F (host record); with no
            // host record for F, every step in h+1..k is one. One candidate (k) = CONTIG k; more = RANGE a..k, a = the
            // lowest candidate: never one step.
            int h = -1;
            for (int k = 0; k < inflight; k++) if (e[s][k] == f) h = k;
            const bool rec = recF[s] == f;
            int a = inflight, cands = 0;
            for (int k = h + 1; k <= inflight; k++)
                if (k == inflight || !rec || ((recM[s] >> k) & 1ull)) { if (k < a) a = k; cands++; }
            char verdict[128];
            if (inflight < 0)
                snprintf(verdict, sizeof verdict, "NONE(every begun step retired)");
            else if (cands == 1)
                snprintf(verdict, sizeof verdict, "CONTIG %d(%s)", inflight, names[inflight]);
            else
                snprintf(verdict, sizeof verdict, "RANGE %d..%d(one of %d: %s..%s)", a, inflight, cands,
                         names[a][0] ? names[a] : "-", names[inflight]);
            fprintf(out, "[GQWIT] slot=%u F=%u INFLIGHT=%s lastDone=%d(%s) lastBegun=%d(%s) begun=%d done=%d skipped=%d"
                         " hostRec=%s\n",
                    s, f, verdict,
                    lastDone, lastDone >= 0 ? names[lastDone] : "-", lastBegun, lastBegun >= 0 ? names[lastBegun] : "-",
                    begun, done, skipped, rec ? "F" : "none");
            fprintf(out, "[GQWIT]   slot=%u F=%u map:%s\n", s, f, map);
        }
        // [OQWIT] one line per lane that ever recorded. B / E = the GPU words (newest seq begun / retired). The END word
        // lands in queue order, so on one lane the oldest begun-not-retired seq (E+1) is the one the queue sat in; a
        // BEGIN (TOP_OF_PIPE) can run ahead, so B > E+1 = RANGE E+1..B, never one seq named past its evidence.
        for (uint32_t l = 0; l < kOqLanes; l++) {
            const OqLane& L = g_oq[l];
            const uint32_t newest = L.next.load(std::memory_order_relaxed);
            if (newest == 0) continue;
            const uint32_t B = oqB[l], E = oqE[l];
            auto ent = [&](uint32_t s, char* buf, size_t cap) {   // "site:line rec=-Xms sub=-Yms END=rec|none" or "?"
                const OqEnt& e = L.ring[s % kOqRing];
                if (s == 0 || e.seq.load(std::memory_order_acquire) != s) { snprintf(buf, cap, "seq %u (out of ring)", s); return false; }
                const char* site = e.site.load(std::memory_order_relaxed);
                const char* bs = site ? site : "?";
                for (const char* p = bs; *p; p++) if (*p == '/' || *p == '\\') bs = p + 1;
                const double sub = e.subMs.load(std::memory_order_relaxed);
                char subTxt[32];
                if (sub > 0.0) snprintf(subTxt, sizeof subTxt, "-%.0fms", dumpMs - sub); else snprintf(subTxt, sizeof subTxt, "none");
                snprintf(buf, cap, "seq %u %s:%d rec=-%.0fms sub=%s END=%s", s, bs, e.line.load(std::memory_order_relaxed),
                         dumpMs - e.recMs.load(std::memory_order_relaxed), subTxt,
                         e.ended.load(std::memory_order_relaxed) ? "rec" : "none");
                return e.ended.load(std::memory_order_relaxed);
            };
            char a[192], b[192];
            if (B != 0 && B != E) {
                const uint32_t first = E + 1;
                const bool firstEnded = ent(first, a, sizeof a);
                if (B == first && !firstEnded && L.ring[first % kOqRing].seq.load(std::memory_order_acquire) == first)
                    fprintf(out, "[OQWIT] lane=%u ENDLESS %s (no END recorded on the host: no claim) newest=%u\n", l, a, newest);
                else if (B == first)
                    fprintf(out, "[OQWIT] lane=%u INFLIGHT %s newest=%u\n", l, a, newest);
                else {
                    ent(B, b, sizeof b);
                    fprintf(out, "[OQWIT] lane=%u INFLIGHT=RANGE %u..%u oldest={%s} newestBegun={%s} newest=%u\n",
                            l, first, B, a, b, newest);
                }
            } else {
                // Nothing on the GPU for this lane: a recorded + submitted seq past E never began = QUEUED.
                uint32_t q = 0;
                for (uint32_t s = E + 1; s != 0 && s <= newest && s - E <= kOqRing; s++) {
                    const OqEnt& e = L.ring[s % kOqRing];
                    if (e.seq.load(std::memory_order_acquire) == s && e.subMs.load(std::memory_order_relaxed) > 0.0) { q = s; break; }
                }
                if (q) { ent(q, a, sizeof a); fprintf(out, "[OQWIT] lane=%u QUEUED %s (BEGIN never landed) retired=%u newest=%u\n", l, a, E, newest); }
                else if (B == 0 && E == 0) fprintf(out, "[OQWIT] lane=%u NOWORD newest=%u (no GPU word ever landed: a dead lane unless nothing was submitted)\n", l, newest);
                else fprintf(out, "[OQWIT] lane=%u IDLE retired=%u newest=%u\n", l, E, newest);
            }
        }
        fflush(out);
    }
}

void shutdownGqwit() {
    if (!g_gqArmed.exchange(false, std::memory_order_acq_rel)) return;
    if (oqwitWanted()) {   // [OQWIT] one line per run: marked submissions per lane (the witness's own cost denominator)
        unsigned long long tot = 0;
        fprintf(stdout, "[OQWIT] COUNTS");
        for (uint32_t l = 0; l < kOqLanes; l++) {
            const uint32_t n = g_oq[l].next.load(std::memory_order_relaxed);
            tot += n;
            fprintf(stdout, " lane%u=%u", l, n);
        }
        fprintf(stdout, " total=%llu\n", tot);
        fflush(stdout);
    }
    vkUnmapMemory(g_gqDevice, g_gqMem);
    vkDestroyBuffer(g_gqDevice, g_gqBuf, nullptr);
    vkFreeMemory(g_gqDevice, g_gqMem, nullptr);
    g_gqWords = nullptr; g_gqBuf = VK_NULL_HANDLE; g_gqMem = VK_NULL_HANDLE; g_gqDevice = VK_NULL_HANDLE;
}

} // namespace gpufx
