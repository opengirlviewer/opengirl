#include "j2c_decode.h"
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "legacy_specular_contract.h"
#include "texture_atlas_material.h"
#include "renderer_api.h"
#include "texture_animation.h"
#include "renderer_c_api.h"  // RENDERER_TEXUP_* wire codes (Renderer_QueueTextureUploadEx)
#include "texture_manager.h"
class SceneGraph;
void engine_avatar_wait(uint64_t frame, TextureManager& textures, const SceneGraph* scene);
void engine_avatar_wait_clouds(const uint8_t* uuids, uint32_t count);
#include "vb_manager.h"
#include "vk_engine.h"
#include "vk_context.h"
#include "ui_pictures.h"
#include "s2g_prod.h"    // S2g-ES.3a echo lifecycle hooks (EchoClear / EchoClearPalette)
#include "ladder_pool.h"  // [R2] ladder pool shutdown
#include "ladder_gpu.h"   // [lane M GI2] close the builder-GPU lane before the device goes
#include "mesh_cache.h"  // Session-43 Phase 1b a1 — pendingDemote/Promote queue snapshot
#include "job_system.h"  // A2 [PROV] topology — job_physical_core_count(), the ONE query
#include "vram_scale.h"  // VRAM auto-scale [PROV] — the ONE derivation authority
#include "mesh_create_profile.h" // R47 Stage-1: g_engineResourceMutex wait span
#include "atlas_press.h"         // [ATLAS-P0] bound-relative atlas pressure (pure; QC selftest)
#include <imgui_impl_vulkan.h>

#include <atomic>        // Inc-2a: lock-free fast path on the TextureManager singleton
#include <chrono>        // Session-43 Phase 1b a1 — entry/exit microsecond timestamps
#include <cstdio>
#include <cstdlib>       // BoxName-hardening BUG-1: std::getenv for the VRAM-budget opt-out
#include <mutex>
#include <thread>        // A2 [PROV] topology — std::thread::hardware_concurrency()

// ======================================================================
// Renderer API — Milestone 6
//
// Thin dispatch layer wrapping the VulkanEngine singleton.
// ======================================================================

static VulkanEngine* gEngine = nullptr;
static void callerMutationBarrierAt(const char* site) {
    if (gEngine) gEngine->callerMutationBarrier(site);
}
#define callerMutationBarrier() callerMutationBarrierAt(__func__)

// S40 Phase 3 RCA: cross-TU VRAM query bridge for renderer_c_api.cpp's
// FrameStats_C population. File-static gEngine stays here; the bridge
// just forwards to VulkanEngine::queryVRAMStats so renderer_c_api.cpp
// doesn't need to peek file-scope gEngine.
void Renderer_QueryVRAMStats(uint32_t* outDeviceUsageMB,
                             uint32_t* outDeviceBudgetMB,
                             uint32_t* outHostUsageMB,
                             uint32_t* outHeapCount) {
    if (!gEngine) {
        if (outDeviceUsageMB)  *outDeviceUsageMB  = 0;
        if (outDeviceBudgetMB) *outDeviceBudgetMB = 0;
        if (outHostUsageMB)    *outHostUsageMB    = 0;
        if (outHeapCount)      *outHeapCount      = 0;
        return;
    }
    gEngine->queryVRAMStats(outDeviceUsageMB, outDeviceBudgetMB,
                            outHostUsageMB, outHeapCount);
}

// P12e: Global parallel mode flag — when false, skip all thread-safety mutexes
// to avoid ~12ms/frame overhead from 11K+ unnecessary lock/unlock cycles in serial mode.
bool g_rendererParallelMode = false;

// P0 (parallel-safety brick): real implementation behind the C-API export
// renderer_set_parallel_mode (renderer_c_api.cpp). This REPLACES the cbits no-op
// stub (cbits/imgui_stubs.c) — the FFI now resolves to the DLL export, which routes
// here. This brick leaves the flag FALSE (P0.3: never flipped globally); a later
// brick scopes it on. Single assignment; no engine pointer needed.
void Renderer_SetParallelMode(bool enabled) {
    g_rendererParallelMode = enabled;
}

// P12e: Global mutex for Vulkan resource creation/destruction APIs.
// Protects createBuffer, createMaterial, updateMaterial, destroyBuffer from
// concurrent calls during multi-threaded geometry extraction.
std::recursive_mutex g_engineResourceMutex;

// 2026-09-13: std::terminate used to print only "libc++abi: terminating" and abort
// (0xc0000409 in ucrtbase), leaving no dump and no clue (owner's AVATARS kit, frame
// 1912, VRAM at 111%). This handler names the in-flight exception (type + what()), the
// thread, and the crash-poke phase, flushes, and then aborts as before. Installed once
// from Renderer_Init; process-wide (Haskell threads that call into the engine included).
// [TERMDUMP] 2026-11-23: name= (thread description) and phase= (the crash-crumb phase cell) are now printed
// as that sentence says, and a SMALL opengirl_<pid>_terminate.dmp is written before the abort (newest 2 kept).
#include <exception>
#include <typeinfo>
#include <cxxabi.h>
#include <cstring>
#include <windows.h>
#include "hang_watchdog.h"   // [TERMDUMP] HangWatchdog_PhaseNow + HangWatchdog_WriteTermDump
#include "thread_ledger.h"   // [TERMDUMP] the DEV plant names its thread
// [TERMDUMP] The calling thread's description (GetThreadDescription, resolved at run time as thread_ledger
// does: the bundled MinGW headers may not declare it) as UTF-8, capped at 64 bytes on a character boundary.
// "(none)" when the API is missing or the thread is unnamed.
static void terminateThreadName(char* out, size_t cap) {
    snprintf(out, cap, "(none)");
    typedef HRESULT (WINAPI *PFN_GetThreadDescription)(HANDLE, PWSTR*);
    HMODULE k32 = GetModuleHandleW(L"kernel32.dll");
    HMODULE kb  = GetModuleHandleW(L"KernelBase.dll");
    FARPROC f = k32 ? GetProcAddress(k32, "GetThreadDescription") : nullptr;
    if (!f && kb) f = GetProcAddress(kb, "GetThreadDescription");
    if (!f) return;
    PWSTR desc = nullptr;
    if (FAILED(reinterpret_cast<PFN_GetThreadDescription>(reinterpret_cast<void*>(f))(GetCurrentThread(), &desc))
        || !desc) return;
    int wl = 0;
    while (desc[wl] && wl < 64) ++wl;   // 64 UTF-16 units -> at most 192 UTF-8 bytes
    char buf[200];
    const int n = wl ? WideCharToMultiByte(CP_UTF8, 0, desc, wl, buf, (int)sizeof(buf), nullptr, nullptr) : 0;
    LocalFree(desc);
    if (n <= 0) return;
    size_t len = static_cast<size_t>(n);
    if (len > 64) {                     // cap, then back off a split multi-byte character
        len = 64;
        while (len > 0 && (static_cast<unsigned char>(buf[len]) & 0xC0) == 0x80) --len;
    }
    if (len >= cap) len = cap - 1;
    memcpy(out, buf, len);
    out[len] = '\0';
}
static void opengirlTerminateHandler() {
    static std::atomic<bool> once{false};
    if (!once.exchange(true)) {
        const char* tname = "(no active exception)";
        std::string what;
        if (std::type_info* t = abi::__cxa_current_exception_type()) {
            tname = t->name();
            try { throw; }
            catch (const std::exception& e) { what = e.what(); }
            catch (...) { what = "(non-std exception)"; }
        }
        char thr[72];
        terminateThreadName(thr, sizeof(thr));
        char phase[32];
        const long long ph = HangWatchdog_PhaseNow();
        if (ph == kHangWatchdogPhaseUnset) snprintf(phase, sizeof(phase), "(unset)");
        else snprintf(phase, sizeof(phase), "%lld", ph);
        fprintf(stderr, "[TERMINATE] std::terminate on tid=%lu name=%s phase=%s type=%s what=%s\n",
                (unsigned long)GetCurrentThreadId(), thr, phase, tname, what.c_str());
        fprintf(stdout, "[TERMINATE] std::terminate on tid=%lu name=%s phase=%s type=%s what=%s\n",
                (unsigned long)GetCurrentThreadId(), thr, phase, tname, what.c_str());
        fflush(stderr); fflush(stdout);
        // [TERMDUMP] Order = line (flushed above) -> dump -> prune, so a fault later in this handler loses
        // nothing printed earlier. SMALL dump, DEFAULT ON; opt-out OPENGIRL_TERMDUMP=0 / OPENGIRL_AUTODUMP=0.
        HangWatchdog_WriteTermDump();
    }
    abort();
}

// Between Renderer_CleanupSingletons and the next Renderer_Init the texture pipeline is CLOSED: getTextureManager()
// hands out the retired manager (see there) instead of constructing a fresh one for a straggling worker.
static std::atomic<bool> g_texturePipelineClosed{false};

void Renderer_Init(const RendererConfig& config) {
    std::set_terminate(opengirlTerminateHandler);
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] [TERMDUMP] plant: dev flavor only (Envy 11-23: the USER absence scan must show it gone)
    // OPENGIRL_TERMDUMP_PLANT=<s>: a thread named termdump-plant calls std::terminate() after <s> s, to prove
    // the [TERMINATE] line, the terminate dump and its prune on a live process. Unset / not > 0 = nothing.
    {
        static std::atomic<bool> planted{false};
        const char* ps = og_getenv("OPENGIRL_TERMDUMP_PLANT");
        const long plantSec = (ps && *ps) ? strtol(ps, nullptr, 10) : 0;
        if (plantSec > 0 && !planted.exchange(true)) {
            fprintf(stdout, "[TERMDUMP] PLANT armed: std::terminate in %ld s on thread termdump-plant\n", plantSec);
            fflush(stdout);
            std::thread([plantSec] {
                ThreadLedger_RegisterThisThread("termdump-plant");
                Sleep(static_cast<DWORD>(plantSec) * 1000u);
                std::terminate();
            }).detach();
        }
    }
#endif  // BG_DEV_TOOLS
    if (gEngine) {
        fprintf(stderr, "Renderer_Init: already initialized\n");
        return;
    }
    g_texturePipelineClosed.store(false, std::memory_order_release);   // a new session gets a fresh manager
    ::j2c::reopen();                                                   // and may decode again
    gEngine = new VulkanEngine();
    gEngine->init(config);
}

extern "C" void lod_cheapmed_emit_final();   /* [LOD-CHEAP-MED FIX3] draw_builder.cpp, not exported */

void Renderer_Shutdown() {
    if (!gEngine) return;
    dedup_emit_sum_final();   /* [DEDUP C2] leg-end token block, while the allocator can still size buffers */
    ladder_yield_emit_final(); /* [CHG3] leg-end [LADDER-YIELD] line (the whole-leg brake witness) */
    lod_cheapmed_emit_final(); /* [LOD-CHEAP-MED] the one per-session [LOD-CHEAP-MED] line (final=1) */
    ladder_pool::shutdown();  /* [R2] join the background ladder builders; final [LADDER-BUILD] line */
    ladder_gpu::engine_close();   /* [lane M GI2] builder-GPU lane: fail queued jobs (CPU path), join, idle + free its objects */
    gEngine->cleanup();
    texture_animation_forget_after_cleanup();
    delete gEngine;
    gEngine = nullptr;
}

// Forward declarations for manager singletons (defined below, near texture/VB API)
static TextureManager& getTextureManager();
static VBManager& getVBManager();
static bool engineDefaultGetVramBudget(float& usedMB, float& budgetMB);  // BoxName-hardening BUG-1
static bool engineDefaultGetVramHeapReading(uint32_t heapIndex, VramHeapReading& out);  // [GOV-YARDSTICK]

void Renderer_ResetAllResources() {
    if (!gEngine) return;

    // 1. Clear engine draw lists
    gEngine->clearDrawLists();

    // TODO: resetAllResources / texture+VB manager reset not yet implemented

    fprintf(stdout, "[TP-RESET] Renderer_ResetAllResources complete (soft reset)\n");
}

BufferHandle Renderer_CreateBuffer(BufferType type, uint32_t size, const void* data) {
    if (!gEngine) return INVALID_BUFFER;
    callerMutationBarrier();
    if (g_rendererParallelMode) {
        // R47 Stage-1 instrument: bracket the g_engineResourceMutex acquire so a mesh
        // create's mutex-WAIT (blocked behind other allocators) is separable from its
        // OWN alloc time (MESHCREATE §1.2's open question). Read only inside the
        // mesh-create window (reset per create); other callers' adds are inert there.
        const double _mcMx = mcpNowMs();
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        g_meshCreateProfile.mutexWaitMs += mcpNowMs() - _mcMx;
        return gEngine->createBuffer(type, size, data);
    }
    return gEngine->createBuffer(type, size, data);
}

BufferHandle Renderer_CreateSkinnedBuffer(uint32_t count, const SkinnedPBRVertex* data) {
    if(!gEngine)return INVALID_BUFFER;
    callerMutationBarrier();
    if(g_rendererParallelMode){
        // R47 bracket, as Renderer_CreateBuffer (2026-12-13: the rigged create's VB comes
        // through here; its g_engineResourceMutex wait was untimed and sat in "other").
        const double _mcMx = mcpNowMs();
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        g_meshCreateProfile.mutexWaitMs += mcpNowMs() - _mcMx;
        return gEngine->createSkinnedBuffer(count,data);
    }
    return gEngine->createSkinnedBuffer(count,data);
}

BufferHandle Renderer_CreateSkinnedBufferPacked(uint32_t count, const void* records) {
    if(!gEngine)return INVALID_BUFFER;
    callerMutationBarrier();
    if(g_rendererParallelMode){
        // R47 bracket, as Renderer_CreateSkinnedBuffer above (2026-12-13).
        const double _mcMx = mcpNowMs();
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        g_meshCreateProfile.mutexWaitMs += mcpNowMs() - _mcMx;
        return gEngine->createSkinnedBufferPacked(count,records);
    }
    return gEngine->createSkinnedBufferPacked(count,records);
}

void Renderer_DestroyBuffer(BufferHandle handle) {
    if (!gEngine) return;
    callerMutationBarrier();
    if (g_rendererParallelMode) {
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        gEngine->destroyBuffer(handle);
        return;
    }
    gEngine->destroyBuffer(handle);
}

TextureHandle Renderer_CreateTexture(uint32_t width, uint32_t height, const void* rgbaPixels) {
    if (!gEngine) return INVALID_TEXTURE;
    callerMutationBarrier();
    return gEngine->createTexture(width, height, rgbaPixels);
}

// UI-drawn textures: UNORM storage — see renderer_api.h. (UI gamma fix follow-up.)
TextureHandle Renderer_CreateTextureUI(uint32_t width, uint32_t height, const void* rgbaPixels) {
    if (!gEngine) return INVALID_TEXTURE;
    callerMutationBarrier();
    return gEngine->createTexture(width, height, rgbaPixels, VK_FORMAT_R8G8B8A8_UNORM);
}

static UiPictures g_uiPictures;   // PIN_RENDER

void Renderer_DestroyTexture(TextureHandle handle, bool gpuIdle) {
    if (!gEngine) return;
    callerMutationBarrier();
    // A UI picture is not drawn from here on, and freeUiPictures() frees it. After the barrier the record stamp is that
    // of the frame being built, the last one whose draw list can hold the picture.
    if (g_uiPictures.retire(handle, g_gpuRecordStamp.load(std::memory_order_acquire))) return;
    gEngine->destroyTexture(handle, gpuIdle);
}

// Once per frame: up to 20 destroyed UI pictures the GPU has finished with, without a device wait.
static void freeUiPictures() {
    if (!g_uiPictures.waiting()) return;
    static uint32_t s_freed = 0, s_frames = 0;
    static double s_slowestMs = 0.0;
    const double t0 = mcpNowMs();
    const uint32_t n = g_uiPictures.freeFinished(g_gpuCompletedStamp.load(std::memory_order_acquire), 20,
                                                 [](TextureHandle h) { gEngine->destroyTexture(h, true); });
    if (n == 0) return;
    s_freed += n;
    ++s_frames;
    s_slowestMs = std::max(s_slowestMs, mcpNowMs() - t0);
    if (g_uiPictures.waiting()) return;
    printf("[UITEX] freed %u pictures in %u frames, slowest frame %.2f ms, %zu pictures left\n",
           s_freed, s_frames, s_slowestMs, g_uiPictures.live());
    fflush(stdout);
    s_freed = s_frames = 0;
    s_slowestMs = 0.0;
}

// P6a: Extended texture creation (1-4 component input, optional Y-flip)
TextureHandle Renderer_CreateTextureEx(uint32_t width, uint32_t height,
                                        const void* pixels, uint32_t components, bool flipY) {
    if (!gEngine) return INVALID_TEXTURE;
    callerMutationBarrier();
    return gEngine->createTextureEx(width, height, pixels, components, flipY);
}

// Batched texture creation (1 GPU stall per batch instead of 3N)
void Renderer_CreateTextureExBatch(const TextureExBatchItem* items, uint32_t count,
                                   TextureHandle* outHandles) {
    Renderer_CreateTextureRolesBatch(items,count,outHandles,nullptr);
}
void Renderer_CreateTextureRolesBatch(const TextureExBatchItem* items,uint32_t count,
                                     TextureHandle* outHandles,const void* const* linearPixels) {
    Renderer_CreateTextureDemandBatch(items,count,outHandles,linearPixels,nullptr,nullptr);
}
void Renderer_CreateTextureDemandBatch(const TextureExBatchItem* items,uint32_t count,
                                     TextureHandle* outHandles,const void* const* linearPixels,
                                     const uint8_t* dataCompanions,const uint8_t* const* roleUUIDs) {
    if (!gEngine || count == 0) {
        for (uint32_t i = 0; i < count; i++) outHandles[i] = INVALID_TEXTURE;
        return;
    }
    callerMutationBarrier();
    /* Convert API struct to ResourceManager struct.
     * ⚠ "identical layout" (the old wording here) was never load-bearing and is
     * actively misleading: this is a FIELD-BY-FIELD copy, so a field added to one
     * struct and not the other compiles clean and is silently dropped at this
     * line. TAM T2's first build failed exactly that way. Every field below must
     * have a twin in engine/renderer_api.h's TextureExBatchItem. */
    std::vector<ResourceManager::TextureExBatchItem> rmItems(count);
    for (uint32_t i = 0; i < count; i++) {
        rmItems[i].width = items[i].width;
        rmItems[i].height = items[i].height;
        rmItems[i].components = items[i].components;
        rmItems[i].pixels = items[i].pixels;
        rmItems[i].flipY = items[i].flipY;
        rmItems[i].linearPixels = linearPixels ? linearPixels[i] : nullptr;
        // dataCompanions[i]: 0 colour only, 1 colour + numeric pair, 2 numeric only (RICH2 MAT1).
        rmItems[i].dataCompanion = !dataCompanions || dataCompanions[i]!=0;
        rmItems[i].numericOnly = dataCompanions && dataCompanions[i]==2;
        rmItems[i].roleUUID=roleUUIDs ? roleUUIDs[i] : nullptr;
        rmItems[i].preConverted = items[i].preConverted;  // off-thread texconv
        rmItems[i].bc7Blocks        = items[i].bc7Blocks;        // TAM T2 cache hit
        rmItems[i].bc7BlockBytes    = items[i].bc7BlockBytes;
        rmItems[i].bc7MipLevels     = items[i].bc7MipLevels;
        rmItems[i].allSizes         = items[i].allSizes;
        rmItems[i].bakeUuid         = items[i].bakeUuid;         // TAM T2 write tee
        rmItems[i].bakeDiscardLevel = items[i].bakeDiscardLevel;
    }
    auto handles = gEngine->createTextureExBatch(rmItems.data(), count);
    for (uint32_t i = 0; i < count; i++)
        outHandles[i] = (i < handles.size()) ? handles[i] : INVALID_TEXTURE;
}

void Renderer_CreateTextureBatchSync(const TextureBatchSyncItem* items, uint32_t count,
                                     TextureHandle* outHandles) {
    if (!gEngine || count == 0) {
        for (uint32_t i = 0; i < count; i++) outHandles[i] = INVALID_TEXTURE;
        return;
    }
    callerMutationBarrier();
    std::vector<ResourceManager::TextureBatchItem> rmItems(count);
    for (uint32_t i = 0; i < count; i++) {
        rmItems[i].width = items[i].width;
        rmItems[i].height = items[i].height;
        rmItems[i].rgbaPixels = items[i].rgbaPixels;
    }
    auto handles = gEngine->createTextureBatchSync(rmItems.data(), count);
    for (uint32_t i = 0; i < count; i++)
        outHandles[i] = (i < handles.size()) ? handles[i] : INVALID_TEXTURE;
}

void Renderer_PrepareFontTextureBatch(const TextureBatchSyncItem* items, uint32_t count,
                                       TextureHandle* outHandles) {
    if (!gEngine || count == 0) {
        for (uint32_t i = 0; i < count; i++) outHandles[i] = INVALID_TEXTURE;
        return;
    }
    callerMutationBarrier();
    std::vector<ResourceManager::TextureBatchItem> rmItems(count);
    for (uint32_t i = 0; i < count; i++) {
        rmItems[i].width = items[i].width;
        rmItems[i].height = items[i].height;
        rmItems[i].rgbaPixels = items[i].rgbaPixels;
    }
    auto handles = gEngine->prepareFontTextureBatch(rmItems.data(), count);
    for (uint32_t i = 0; i < count; i++)
        outHandles[i] = (i < handles.size()) ? handles[i] : INVALID_TEXTURE;
}

MaterialHandle Renderer_CreateMaterial(const MaterialParams& params, float legacyFaceSign) {
    if (!gEngine) return INVALID_MATERIAL;
    callerMutationBarrier();
    if (g_rendererParallelMode) {
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        return gEngine->createMaterial(params, legacyFaceSign);
    }
    return gEngine->createMaterial(params, legacyFaceSign);
}


void Renderer_UpdateMaterial(MaterialHandle handle, const MaterialParams& params) {
    if (!gEngine) return;
    // MaterialParams is copied into the ResourceManager operation queue. The
    // engine thread applies it after the target slot's fence wait.
    gEngine->getResources().queueMaterialUpdate(handle, params);
}

void Renderer_DestroyMaterial(MaterialHandle handle, bool gpuIdle) {
    if (!gEngine) return;
    callerMutationBarrier();
    if (g_rendererParallelMode) {
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        gEngine->destroyMaterial(handle, gpuIdle);
        return;
    }
    gEngine->destroyMaterial(handle, gpuIdle);
}

// S25: Wait fence + set frame index before texture uploads / material resolution
void Renderer_PrepareFrame() {
    if (!gEngine) return;
    gEngine->prepareFrame();
}

void Renderer_CallerMutationBarrier(const char* site) {
    callerMutationBarrierAt(site ? site : "Renderer_CallerMutationBarrier");
}

int Renderer_EngineThreadDepth() {
    return gEngine ? gEngine->engineThreadDepth() : 0;
}

// I-FB1 (2026-08-13). OBSERVATIONAL — this is NOT a barrier. It records when the caller
// first reaches a writer of the skinned build's read set, so FB1 can be priced against the
// deadline it would actually get rather than against the deadline the EXISTING barriers
// happen to give. Call sites are the two entry points that write that read set ahead of
// every existing barrier: C2's g_frameSnap fill and the occlusion drain's g_occlFiltered
// write. Adding a real barrier at either would move the deadline; this measures what that
// would cost BEFORE anyone pays it. See _FB1_RESULT_2026-08-13.md.
void Renderer_NoteEarliestJoinCandidate(const char* site) {
    if (gEngine) gEngine->noteEarliestJoinCandidate(site);
}

#ifdef BG_DEV_TOOLS
// [DEVTOOLS] OPENGIRL_WATER_TOUR="1500:q2+2400:s1000x700+2600:s0x0+2900:q1": from frame N on, draw that water (q1 Standard, q2 High) or give
// the window that size (s0x0 = the one it had), the way a click or a drag does it, for replays nobody sits at. Dev flavor only.
static void waterTour() {
    struct Step { unsigned long long at; char what; unsigned a, b; };
    static const std::vector<Step> steps = [] {
        std::vector<Step> v;
        const char* e = std::getenv("OPENGIRL_WATER_TOUR");
        for (const char* p = e; p && *p;) {
            Step s{0, 0, 0, 0};
            if (std::sscanf(p, "%llu:%c%ux%u", &s.at, &s.what, &s.a, &s.b) < 3 || (s.what != 'q' && s.what != 's')) {
                std::fprintf(stdout, "[WATER-TOUR] can't read \"%s\": no tour\n", p);
                return std::vector<Step>{};
            }
            v.push_back(s);
            p = std::strchr(p, '+');
            if (p) ++p;
        }
        return v;
    }();
    static unsigned long long frame = 0;
    static size_t next = 0;
    ++frame;
    for (; next < steps.size() && frame >= steps[next].at; ++next) {
        const Step& s = steps[next];
        if (s.what == 'q') Renderer_SetWaterQuality(s.a);
        else gEngine->devResizeWindow(s.a, s.b);
        std::fprintf(stdout, "[WATER-TOUR] frame %llu: %c%u %u, water drawn: %u\n", frame, s.what, s.a, s.b, Renderer_GetWaterQuality());
        std::fflush(stdout);
    }
}
#endif

void Renderer_BeginFrame() {
    if (!gEngine) return;
#ifdef BG_DEV_TOOLS
    waterTour();
#endif
    gEngine->beginFrame();
}

// P12e: Explicit draw list clear — call before submitting new draws.
// Separated from BeginFrame so that frames with no new draws retain
// the previous frame's draw lists (prevents blank flashes).
void Renderer_ClearDraws() {
    if (!gEngine) return;
    gEngine->clearDrawLists();
}

void Renderer_EndFrame() {
    if (!gEngine) return;
    gEngine->endFrame();
}

// P11 Step 5: Split frame support
void Renderer_RecordScene() {
    if (!gEngine) return;
    gEngine->recordScene();
}

// [GQWIT] No Haskell caller today (the rendererSubmitAndPresent FFI import is unused). submitAndPresent() places 2
// GQWIT marks, and gqwitMark's host record (g_gqRec mask, gpu_forensics.cpp) is a plain load|store that assumes ONE
// marking thread per process. Wiring a split-frame path that calls this from another thread must first make that
// mask an atomic fetch_or.
void Renderer_SubmitAndPresent() {
    if (!gEngine) return;
    gEngine->submitAndPresent();
}

void* Renderer_GetUIRenderer() {
    if (!gEngine) return nullptr;
    return &gEngine->getUIRenderer();
}

bool Renderer_HasCurrentShadowSource(uint64_t scene,uint64_t transform,uint64_t pose,float object,float avatar) {
    if (!gEngine) return false;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
    return gEngine->hasCurrentShadowSource(scene,transform,pose,object,avatar);
}

bool Renderer_StageShadowSourcePacket(ShadowSourcePacket&& packet) {
    if (!gEngine) return false;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
    return gEngine->stageShadowSourcePacket(std::move(packet));
}

void Renderer_SubmitDraws(const DrawCommand* commands, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitDraws(commands, count);
}

void Renderer_SubmitDrawsWithHashes(const DrawCommand* commands, const uint32_t* hashes, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitDrawsWithHashes(commands, hashes, count);
}

void Renderer_SetCamera(const CameraParams& camera) {
    if (!gEngine) return;
    gEngine->setCamera(camera);
}

// P6a: Camera from raw matrices (viewer integration)
void Renderer_SetCameraMatrices(const float view[16], const float proj[16], const float pos[3]) {
    if (!gEngine) return;
    gEngine->setCameraMatrices(view, proj, pos);
}

// Terrain distance cull (yeuph 2026-06-18): store the Haskell-configured draw distance.
void Renderer_SetTerrainDrawDistance(float meters) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setTerrainDrawDistance(meters);
}

void Renderer_SetIndoorBoxes(uint32_t count, const float* boxes, float kSky, float kHemi) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setIndoorBoxes(count, boxes, kSky, kHemi);
}

// SHADOW-QUALITY SLIDER (2026-08-04). The mutation barrier matters more here than
// for most setters: this one can idle the device and destroy the shadow image, so it
// must not run concurrently with the engine frame thread recording against it.
void Renderer_SetShadowQuality(uint32_t sizeTexels) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setShadowQuality(sizeTexels);
}

// Same barrier, same reason: it idles the device and makes or destroys what the frame thread records against.
void Renderer_SetWaterQuality(uint32_t quality) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setWaterQuality(quality);
}

uint32_t Renderer_GetWaterQuality(void) {
    return gEngine && gEngine->waterHighOn() ? 2u : 1u;
}

// [SHADOWS-OFF] (2026-11-18): one bool store read by the engine frame thread, so it takes the same caller
// mutation barrier as the other live graphics setters: the write lands between frames, never inside one.
void Renderer_SetShadowsOff(int32_t off) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setShadowsOff(off != 0);
}

// ADVANCED GRAPHICS > SHADOWS (2026-09-14). Two float stores, but they are read by
// the engine frame thread while it builds the shadow batch lists, so the same caller
// mutation barrier the other live graphics setters use applies here: the write lands
// between frames, never inside one.
void Renderer_SetShadowCasterDistance(float avatarMeters, float objectMeters) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setShadowCasterDistances(avatarMeters, objectMeters);
}

void Renderer_GetEffectiveShadowCasterDistances(float* avatarMeters, float* objectMeters) {
    if (!gEngine) {
        if (avatarMeters) *avatarMeters = 0;
        if (objectMeters) *objectMeters = 0;
        return;
    }
    gEngine->getEffectiveShadowCasterDistances(avatarMeters, objectMeters);
}

uint32_t Renderer_GetShadowQuality(void) {
    if (!gEngine) return 0;
    return gEngine->shadowMapSize();
}

void Renderer_SetRenderResolution(uint32_t targetHeight) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setRenderResolution(targetHeight);
}

bool Renderer_SetWindowed(bool windowed) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->setWindowed(windowed);
}

bool Renderer_IsWindowed() {
    return gEngine && gEngine->isWindowed();
}

// P10D: Get current camera state (for diagnostic transform chain)
void Renderer_GetCamera(float outView[16], float outProj[16], float outPos[3]) {
    if (!gEngine) return;
    const CameraParams& cam = gEngine->getCamera();
    memcpy(outView, cam.viewMatrix, sizeof(float) * 16);
    memcpy(outProj, cam.projMatrix, sizeof(float) * 16);
    memcpy(outPos, cam.position, sizeof(float) * 3);
}

void Renderer_SetEnvironment(const EnvironmentParams& env) {
    if (!gEngine) return;
    gEngine->setEnvironment(env);
}

void Renderer_NotifyResize(uint32_t width, uint32_t height) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->notifyResize(width, height);
}

void Renderer_ToggleImGui() {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setImGuiEnabled(!gEngine->isImGuiEnabled());
}

// GUI-6 FIX (2026-09-20, dC -- owner's gate on MASTER CAND 2): the Panels panel's Engine checkbox
// writes the SAME flag F1 toggles, so the two controls cannot disagree ("no second bool gating the
// Engine panel; either control alone shows/hides it").
void Renderer_SetImGuiEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setImGuiEnabled(enabled);
}

bool Renderer_IsImGuiEnabled() {
    if (!gEngine) return false;
    return gEngine->isImGuiEnabled();
}

void Renderer_SetHasExternalUI(bool v) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->overlay().setHasExternalUI(v);
}

FrameStats Renderer_GetFrameStats() {
    if (!gEngine) return {};
    return gEngine->getFrameStats();
}

void Renderer_SetLights(const LightData* lights, uint32_t count) {
    if (!gEngine) return;
    gEngine->setLights(lights, count);
}

void Renderer_SetBloomSettings(const BloomSettings& settings) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setBloomSettings(settings);
}

BloomSettings Renderer_GetBloomSettings() {
    if (!gEngine) return {};
    return gEngine->getBloomSettings();
}

void Renderer_SetExposure(float exposure) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setExposure(exposure);
}

float Renderer_GetExposure() {
    if (!gEngine) return 1.0f;
    return gEngine->getExposure();
}

void Renderer_SubmitSkinnedDraws(const SkinnedDrawCommand* commands, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitSkinnedDraws(commands, count);
}

void Renderer_SubmitSkinnedDrawsWithHashes(const SkinnedDrawCommand* commands, const uint32_t* hashes, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitSkinnedDrawsWithHashes(commands, hashes, count);
}

void Renderer_SubmitTerrainDraws(const DrawCommand* commands, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitTerrainDraws(commands, count);
}

void Renderer_LoadTerrainHeightmap(const float* data, uint32_t gridsPerEdge) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->terrain().loadHeightmap(data, gridsPerEdge);
}

void Renderer_SetTerrainTextures(TextureHandle layer0, TextureHandle layer1,
                                  TextureHandle layer2, TextureHandle layer3) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->terrain().setTerrainTextures(layer0, layer1, layer2, layer3);
}

void Renderer_SetTerrainParams(float startHeight, float heightRange, float detailScale) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->terrain().setTerrainParams(startHeight, heightRange, detailScale);
}

void Renderer_SetTerrainOrigin(float x, float y, float z) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->terrain().setTerrainOrigin(x, y, z);
}

// [SL-GROUND] No callerMutationBarrier here, unlike the older setters above: the call only fills TerrainSystem's
// pending slot under that slot's own lock, and hs-render takes it in applyPending. Nothing a running engine body reads.
void Renderer_SetTerrainGroundMix(const float start[4], const float range[4], uint32_t globalX, uint32_t globalY) {
    if (!gEngine) return;
    slground::Region region;
    for (int i = 0; i < 4; i++) { region.start[i] = start[i]; region.range[i] = range[i]; }
    region.globalX = globalX;
    region.globalY = globalY;
    gEngine->terrain().setGroundMix(region);
}

void Renderer_UpdateTerrainLOD(const float cameraPos[3]) {
    if (!gEngine) return;
    callerMutationBarrier();
    // [TERRAIN-RETIRE] PIN_RENDER: build a pending heightmap + free retired sets here (hs-render, after the
    // barrier, before updateLOD). Steady state = one acquire load + one empty(); no lock, no frame-stats read.
    TerrainSystem& terrain = gEngine->terrain();
    if (terrain.hasPendingWork()) terrain.applyPending(gEngine->getFrameStats().frameNumber);
    terrain.updateLOD(cameraPos);
}

const DrawCommand* Renderer_GetTerrainDrawCommands(uint32_t* outCount) {
    if (!gEngine) { *outCount = 0; return nullptr; }
    *outCount = gEngine->terrain().getDrawCommandCount();
    return gEngine->terrain().getDrawCommands();
}

// P12A-6: Store last-set sky params for diagnostic access
static SkyParams s_lastSkyParams;

void Renderer_SetSkyParams(const SkyParams& sky) {
    s_lastSkyParams = sky;
    if (!gEngine) return;
    gEngine->setSkyParams(sky);
}

const SkyParams& Renderer_GetLastSkyParams() {
    return s_lastSkyParams;
}

void Renderer_SetWaterParams(const WaterParams& water) {
    if (!gEngine) return;
    gEngine->setWaterParams(water);
}

void Renderer_SubmitWaterDraws(const DrawCommand* commands, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitWaterDraws(commands, count);
}

void Renderer_SubmitHudDraws(const DrawCommand* commands, uint32_t count) {
    if (!gEngine) return;
    gEngine->submitHudDraws(commands, count);
}

void Renderer_SetHudCamera(const float view[16], const float proj[16], const float pos[3]) {
    if (!gEngine) return;
    gEngine->setHudCamera(view, proj, pos);
}

void Renderer_SkipHudRebuild() {
    if (!gEngine) return;
    gEngine->skipHudRebuild();
}

void Renderer_InvalidateHudCache() {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->invalidateHudCache();
}

void Renderer_SkipSceneRebuild() {
    if (!gEngine) return;
    gEngine->skipSceneRebuild();
}

void Renderer_SkipOverlayRebuild() {
    if (!gEngine) return;
    gEngine->skipOverlayRebuild();
}

// GPU-driven Phase 1: Surgical transform SSBO updates
void Renderer_UpdateTransform(uint32_t transformIndex, const float modelMatrix[16]) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->updateTransform(transformIndex, modelMatrix);
}

void Renderer_UpdateTransformsBatch(const uint32_t* indices, const float* matrices, uint32_t count) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->updateTransformsBatch(indices, matrices, count);
}

uint32_t Renderer_GetDrawTransformMap(uint32_t* outIndices, uint32_t maxCount) {
    if (!gEngine) return 0;
    return gEngine->getDrawTransformMap(outIndices, maxCount);
}

void Renderer_SetGpuCullingEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setGpuCullingEnabled(enabled);
}

uint32_t Renderer_GetGpuCullVisibleCount() {
    if (!gEngine) return 0;
    return gEngine->getGpuCullVisibleCount();
}

uint32_t Renderer_GetGpuVendorId() {
    if (!gEngine) return 0;
    return gEngine->getGpuVendorId();
}

ResourceStats Renderer_GetResourceStats() {
    if (!gEngine) return {};
    return gEngine->getResourceStats();
}

void Renderer_SetCpuTiming(float shimBeginMs, float submitMs, float shimEndMs,
                           float viewerLoopMs, float wallClockMs,
                           uint32_t viewerDrawCount) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setCpuTiming(shimBeginMs, submitMs, shimEndMs, viewerLoopMs, wallClockMs,
                          viewerDrawCount);
}

void Renderer_SetDisplayTimings(float geomUpdateMs, float updateCullMs,
                                 float stateSortMs, float imageUpdateMs) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setDisplayTimings(geomUpdateMs, updateCullMs, stateSortMs, imageUpdateMs);
}

void Renderer_SetDisplayGeomSubTimings(float createObjMs, float partitionQMs,
                                        float updateGeomMs, float rebuildPoolsMs) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setDisplayGeomSubTimings(createObjMs, partitionQMs, updateGeomMs, rebuildPoolsMs);
}

void Renderer_SetIdleSubTimings(float coroutineMs, float networkMs, float updateUIMs,
                                 float objectUpdateMs, float pipelineMoveMs,
                                 float terrainMs, float otherMs) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setIdleSubTimings(coroutineMs, networkMs, updateUIMs, objectUpdateMs,
                                pipelineMoveMs, terrainMs, otherMs);
}

void Renderer_SetDrawExtractionSubTimings(float passCollectMs, float jointInitMs,
                                           float submitDrawMs, float jointFixupMs,
                                           float engineSubmitMs, float recordSceneMs,
                                           uint32_t opaqueDraws, uint32_t transparentDraws,
                                           uint32_t skinnedOpaqueDraws, uint32_t skinnedTransDraws,
                                           uint32_t riggedInitCount) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setDrawExtractionSubTimings(passCollectMs, jointInitMs, submitDrawMs, jointFixupMs,
                                          engineSubmitMs, recordSceneMs,
                                          opaqueDraws, transparentDraws,
                                          skinnedOpaqueDraws, skinnedTransDraws, riggedInitCount);
}

void Renderer_SetBeginFrameSubTimings(float prepareMs, float texUploadMs,
                                       float matResolveMs, float evictionMs, float diagMs) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->setBeginFrameSubTimings(prepareMs, texUploadMs, matResolveMs, evictionMs, diagMs);
}

uint32_t Renderer_GetValidationErrorCount() {
    return getValidationErrorCount();
}

void Renderer_ResetValidationErrorCount() {
    resetValidationErrorCount();
}

// ======================================================================
// Phase 12A-3: Engine-owned texture pipeline
// ======================================================================

static std::atomic<TextureManager*> g_textureManager{nullptr};
static std::mutex                   g_textureManagerMutex;
// The manager Renderer_CleanupSingletons RETIRED (never deleted; see there). While the pipeline is closed,
// getTextureManager() returns it, so a thread the engine does not own that calls in after shutdown touches a live,
// inert object instead of constructing a new manager against a destroyed device.
static std::atomic<TextureManager*> g_retiredTextureManager{nullptr};

// Lazily initialize the TextureManager (created on first use, lives until shutdown).
//
// INC-2a THREAD SAFETY. This was a bare check-then-create. That is harmless while
// the render thread is effectively the only caller, and it stops being harmless
// the moment the J2C decode pool goes live: up to 12 workers become
// FIRST-callers, two can both observe the null, and both construct. One manager
// is leaked, and -- far worse -- uploads split across two of them, so a texture
// is "resident" in a manager nothing else reads. That is the white-bodies class
// with a new cause, and it would appear only under load, only sometimes.
//
// The SECOND race here was subtler and is also fixed: the old code published the
// pointer (`g_textureManager = new TextureManager()`) and only THEN installed the
// diag callbacks, so a concurrent reader could obtain a manager whose
// VRAM-budget probe was not yet attached -- i.e. running the evict@80%/skip@90%
// governor against the dormant fallback. The release store below happens AFTER
// setDiagCallbacks, so a non-null pointer is always a fully configured one.
//
// Double-checked rather than call_once or a function-local static because
// Renderer_CleanupSingletons() deliberately RESETS this to null and a later call
// must be able to reconstruct; a once_flag cannot be re-armed and would hand back
// a dangling pointer after teardown. Double-checked also keeps the fast path
// lock-free, which matters: TextureManager::isSoftAlpha runs per FACE in
// draw_builder (two call sites), not per upload.
static TextureManager& getTextureManager() {
    TextureManager* tm = g_textureManager.load(std::memory_order_acquire);
    if (tm) return *tm;

    std::lock_guard<std::mutex> lk(g_textureManagerMutex);
    tm = g_textureManager.load(std::memory_order_relaxed);
    if (!tm && g_texturePipelineClosed.load(std::memory_order_acquire)) {
        if (TextureManager* retired = g_retiredTextureManager.load(std::memory_order_acquire)) return *retired;
    }
    if (!tm) {
        tm = new TextureManager();
        // BUG-1 (BoxName-hardening): no caller ever sets the texture diag callbacks, so
        // install the real-VRAM-budget probe by default here -- otherwise the
        // evict@80%/skip@90% governor runs on the dormant 6144MB fallback and never
        // engages before the TestVenue OOM. engineDefaultGetVramBudget returns false until the
        // engine is initialized (gEngine null -> budget 0), so this is safe pre-init.
        // Env opt-out OPENGIRL_VRAM_REAL_BUDGET=0 restores the old fallback for A/B.
        TextureDiagCallbacks dc;  // all-null member defaults
        const char* optOut = og_getenv("OPENGIRL_VRAM_REAL_BUDGET");
        if (!(optOut && optOut[0] == '0')) {
            dc.getVramBudget = &engineDefaultGetVramBudget;
            dc.getVramHeapReading = &engineDefaultGetVramHeapReading;   // [GOV-YARDSTICK] same opt-out
        }
        tm->setDiagCallbacks(dc);
        // PUBLISH LAST. Everything above must be visible to a thread that sees a
        // non-null pointer, which is what the release store buys.
        g_textureManager.store(tm, std::memory_order_release);
    }
    return *tm;
}

bool Renderer_QueueTextureUpload(const uint8_t uuid[16], const uint8_t* data,
                                  uint32_t width, uint32_t height,
                                  uint32_t components, int32_t discardLevel,
                                  float distSq, bool inFrustum, bool allowDowngrade) {
    return getTextureManager().queueUpload(uuid, data, width, height, components, discardLevel, distSq, inFrustum, allowDowngrade);
}

uint8_t Renderer_QueueTextureUploadEx(const uint8_t uuid[16], const uint8_t* data,
                                       uint32_t width, uint32_t height,
                                       uint32_t components, int32_t discardLevel,
                                       float distSq, bool inFrustum, bool allowDowngrade,
                                       bool isBake) {
    using UR = TextureManager::UploadResult;
    const UR r = getTextureManager().queueUploadEx(uuid, data, width, height, components,
                                                   discardLevel, distSq, inFrustum, allowDowngrade,
                                                   isBake);
    switch (r) {
        case UR::Queued:            return RENDERER_TEXUP_OK;
        case UR::RejectedBacklog:   return RENDERER_TEXUP_BACKPRESSURE;
        case UR::RejectedCooldown:  return RENDERER_TEXUP_BACKPRESSURE;
        case UR::SkippedResolution: return RENDERER_TEXUP_SKIPPED_RES;
        // RejectedArgs means the decoded pixels were degenerate -- not a transient
        // condition and not retryable, so it belongs with decode failure. It is
        // unreachable from the J2C path (components is hardcoded 4 and w/h come
        // from a decode that already succeeded), but mapping it to BACKPRESSURE
        // would be an infinite retry on data that can never succeed.
        case UR::RejectedArgs:      return RENDERER_TEXUP_DECODE_FAILED;
    }
    return RENDERER_TEXUP_DECODE_FAILED;  // unreachable; keeps every compiler quiet
}

uint8_t Renderer_QueueTextureUploadRoleEx(const uint8_t uuid[16], const uint8_t* data,
                                       uint32_t width, uint32_t height,
                                       uint32_t components, int32_t discardLevel,
                                       float distSq, bool inFrustum, bool allowDowngrade,
                                       bool isBake) {
    using UR = TextureManager::UploadResult;
    const UR r = getTextureManager().queueUploadEx(uuid, data, width, height, components,
                                                   discardLevel, distSq, inFrustum, allowDowngrade,
                                                   isBake,true);
    switch (r) {
        case UR::Queued:            return RENDERER_TEXUP_OK;
        case UR::RejectedBacklog:   return RENDERER_TEXUP_BACKPRESSURE;
        case UR::RejectedCooldown:  return RENDERER_TEXUP_BACKPRESSURE;
        case UR::SkippedResolution: return RENDERER_TEXUP_SKIPPED_RES;
        // RejectedArgs means the decoded pixels were degenerate -- not a transient
        // condition and not retryable, so it belongs with decode failure. It is
        // unreachable from the J2C path (components is hardcoded 4 and w/h come
        // from a decode that already succeeded), but mapping it to BACKPRESSURE
        // would be an infinite retry on data that can never succeed.
        case UR::RejectedArgs:      return RENDERER_TEXUP_DECODE_FAILED;
    }
    return RENDERER_TEXUP_DECODE_FAILED;  // unreachable; keeps every compiler quiet
}

/* TAM T2 cache hit. Deliberately maps a queue refusal to BACKPRESSURE rather
 * than to failure: the caller's correct response is to decode normally, and
 * treating a cache-tier refusal as a decode failure would gate the texture out
 * of `needed` entirely -- the documented white-bodies conflation, one tier down. */
uint8_t Renderer_QueueTextureUploadBC7(const uint8_t uuid[16], const uint8_t* blocks,
                                       uint32_t blockBytes, uint32_t width, uint32_t height,
                                       uint32_t mipLevels, int32_t discardLevel,
                                       float distSq, bool inFrustum) {
    if (!blocks || blockBytes == 0) return RENDERER_TEXUP_DECODE_FAILED;
    std::vector<uint8_t> owned(blocks, blocks + blockBytes);
    const bool ok = getTextureManager().queueUploadBC7(uuid, std::move(owned),
                                                       width, height, mipLevels,
                                                       discardLevel, distSq, inFrustum);
    return ok ? RENDERER_TEXUP_OK : RENDERER_TEXUP_BACKPRESSURE;
}
uint8_t Renderer_QueueTextureUploadRoleBC7(const uint8_t uuid[16], const uint8_t* blocks,
                                       uint32_t blockBytes, uint32_t width, uint32_t height,
                                       uint32_t mipLevels, int32_t discardLevel,
                                       float distSq, bool inFrustum) {
    if (!blocks || blockBytes == 0) return RENDERER_TEXUP_DECODE_FAILED;
    std::vector<uint8_t> owned(blocks, blocks + blockBytes);
    const bool ok = getTextureManager().queueUploadBC7(uuid, std::move(owned),
                                                       width, height, mipLevels,
                                                       discardLevel, distSq, inFrustum,true);
    return ok ? RENDERER_TEXUP_OK : RENDERER_TEXUP_BACKPRESSURE;
}

void Renderer_ConsumeTextureFrustumCounters(uint32_t* queuedInFrustum,
                                             uint32_t* queuedOutOfFrustum,
                                             uint32_t* completedInFrustum,
                                             uint32_t* completedOutOfFrustum) {
    auto fc = getTextureManager().consumeFrustumCounters();
    if (queuedInFrustum)        *queuedInFrustum        = fc.queuedInFrustum;
    if (queuedOutOfFrustum)     *queuedOutOfFrustum     = fc.queuedOutOfFrustum;
    if (completedInFrustum)     *completedInFrustum     = fc.completedInFrustum;
    if (completedOutOfFrustum)  *completedOutOfFrustum  = fc.completedOutOfFrustum;
}

// CPU-FPS draw-cache arc (Stage 1): drain the dedicated in-frustum completed-
// upload counter for the draw-cache gate (own consumer; does NOT touch the
// PerfTrace frustum counters above).
uint32_t Renderer_ConsumeDrawGateVisibleUploads() {
    return getTextureManager().consumeDrawGateVisibleUploads();
}

TextureHandle Renderer_LookupTexture(const uint8_t uuid[16]) {
    return getTextureManager().lookupTexture(uuid);
}

void Renderer_CreditTextureLookup(bool resident, uint32_t additionalCount) {
    getTextureManager().creditLookupResult(resident, additionalCount);
}

uint64_t Renderer_TextureLookupFrameNumber() {
    return getTextureManager().lookupFrameNumber();
}

// FOLIAGE-ALPHA: LL analyzeAlpha verdict (see TextureManager::isSoftAlpha).
bool Renderer_TextureIsSoftAlpha(const uint8_t uuid[16]) {
    return getTextureManager().isSoftAlpha(uuid);
}

// FOLIAGE-ALPHA: verdict-flip drain (see TextureManager::drainSoftAlphaFlips).
uint32_t Renderer_DrainSoftAlphaFlips(uint8_t* out, uint32_t maxCount) {
    return getTextureManager().drainSoftAlphaFlips(out, maxCount);
}

// [AMCENSUS] alpha-content profile (see TextureManager::alphaProfile).
uint32_t Renderer_TextureAlphaProfile(const uint8_t uuid[16]) {
    return getTextureManager().alphaProfile(uuid);
}

// [ALPHACULL] RUNG D2 (see TextureManager::alphaMax). 0 = UNKNOWN = draw the face.
uint32_t Renderer_TextureAlphaMax(const uint8_t uuid[16]) {
    return getTextureManager().alphaMax(uuid);
}

// [OPAQUEPROOF] (see TextureManager::opaqueProof). 1 = proven; 2 = census-only downscaled
// all-255 (NOT a proof); 0 = neither. Only 1 may route anything.
uint32_t Renderer_TextureOpaqueProof(const uint8_t uuid[16]) {
    return getTextureManager().opaqueProof(uuid);
}

// FOLIAGE-REPEAT (see TextureManager::noteMaxRepeat/maxRepeat).
void Renderer_TextureNoteRepeat(const uint8_t uuid[16], float repeat) {
    getTextureManager().noteMaxRepeat(uuid, repeat);
}
float Renderer_TextureMaxRepeat(const uint8_t uuid[16]) {
    return getTextureManager().maxRepeat(uuid);
}
uint32_t Renderer_SnapshotMaxRepeats(uint8_t* out, uint32_t maxOut) {
    return getTextureManager().snapshotMaxRepeats(out, maxOut);
}

// EVICTION-TEST (2026-06-27, yeuph): hard-pin a resident texture so evictLRU can
// never reclaim it (m_pinnedUUIDs). Used to prove the cobblestone-floor void is an
// eviction problem — pin every drawn world texture and see if the floor stays up.
void Renderer_PinTexture(TextureHandle handle) {
    if (handle == INVALID_TEXTURE) return;
    getTextureManager().pinTextureByHandle(handle);
}

void Renderer_PinWaterTexture(const uint8_t uuid[16], bool on) {
    TexUUID id;
    memcpy(id.data, uuid, 16);
    getTextureManager().pinWaterTexture(id, on);
}

// [HUDPIN] Post the HUD texture pin group (applied on the render thread at the next processQueue).
void Renderer_SetHudPinnedTextures(const uint8_t* uuids, uint32_t count) {
    if (count > 0 && uuids == nullptr) return;
    getTextureManager().postHudPinnedUUIDs(uuids, count);
}

void Renderer_StampVisibleTextures(const uint8_t* uuids, uint32_t count, bool protect) {
    getTextureManager().stampVisibleTextures(uuids, count, protect);
}

// [BLURFIX] (lane B 2026-10-01): render thread only, see TextureManager::drainDiscardEvents / updateDistances.
uint32_t Renderer_DrainTextureDiscardEvents(uint8_t* uuidsOut, uint8_t* levelsOut, uint32_t cap) {
    return getTextureManager().drainDiscardEvents(uuidsOut, levelsOut, cap);
}
void Renderer_UpdateTextureDistances(const uint8_t* uuids, const float* distSq, uint32_t count) {
    getTextureManager().updateDistances(uuids, distSq, count);
}

// VRAM residency arc (P0): fast synchronous texture-byte sensor + in-frustum
// completeness snapshot. (getTextureManager() is file-static here, so these
// Renderer_* shims are the public surface, mirroring the frustum-counter shim.)
uint64_t Renderer_GetLiveTextureSizeBytes() {
    return getTextureManager().getLiveTextureSizeBytes();
}

// [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19): the governor's drift-corrected device fraction + its release line.
// Render thread only (PIN_RENDER), see TextureManager::getDeviceUseFrac.
int32_t Renderer_GetTextureDeviceFrac(float* outUsedFrac, float* outReleaseFrac) {
    float used = 0.0f, release = 0.0f;
    const bool ok = getTextureManager().getDeviceUseFrac(used, release);
    if (outUsedFrac)    *outUsedFrac    = ok ? used : 0.0f;
    if (outReleaseFrac) *outReleaseFrac = ok ? release : 0.0f;
    return ok ? 1 : 0;
}

void Renderer_GetTextureResidency(uint32_t* outInFrustumTotal,
                                  uint32_t* outInFrustumResident) {
    uint32_t total = 0, resident = 0;
    getTextureManager().getInFrustumResidency(total, resident);
    if (outInFrustumTotal)    *outInFrustumTotal = total;
    if (outInFrustumResident) *outInFrustumResident = resident;
}

// V1-f (board _NEXTRUNG_BOARD_2026-08-10.md  4.1 row V1-f, bar P7).
// Standalone accessor -- deliberately NOT FrameStats_C fields, so that struct's
// fixed 200-byte layout and its hand-mirrored Haskell peek offsets stay untouched.
void Renderer_GetGpuSpanIntegrity(uint32_t* frameSubmits, uint32_t* auxSubmits,
                                  double* gpuBubbleMs, double* gpuShadowRawMs) {
    if (frameSubmits)   *frameSubmits   = 0;
    if (auxSubmits)     *auxSubmits     = 0;
    if (gpuBubbleMs)    *gpuBubbleMs    = 0.0;
    if (gpuShadowRawMs) *gpuShadowRawMs = 0.0;
    if (!gEngine) return;
    gEngine->getGpuSpanIntegrity(frameSubmits, auxSubmits, gpuBubbleMs, gpuShadowRawMs);
}

// [VOLUMETRIC V1 2026-10-03] Standalone accessor, same posture as the one above.
void Renderer_GetGpuVolumetricMs(double* volumetricMs) {
    if (volumetricMs) *volumetricMs = 0.0;
    if (!gEngine) return;
    gEngine->getGpuVolumetricMs(volumetricMs);
}

// [GBSPAN] lane-HP 11-21: standalone accessor, same posture as the one above (-1 = not counted).
void Renderer_GetGbufSpanCounts(double* stIdx, double* stDraws, double* skIdx, double* skDraws) {
    if (stIdx)   *stIdx   = -1.0;
    if (stDraws) *stDraws = -1.0;
    if (skIdx)   *skIdx   = -1.0;
    if (skDraws) *skDraws = -1.0;
    if (!gEngine) return;
    gEngine->getGbufSpanCounts(stIdx, stDraws, skIdx, skDraws);
}

void Renderer_GetFenceSpans(double* handoffMs, double* fenceOnlyMs,
                            double* atlasDrainMs, double* prepOtherMs) {
    if (handoffMs)    *handoffMs    = 0.0;
    if (fenceOnlyMs)  *fenceOnlyMs  = 0.0;
    if (atlasDrainMs) *atlasDrainMs = 0.0;
    if (prepOtherMs)  *prepOtherMs  = 0.0;
    if (!gEngine) return;
    gEngine->getFenceSpans(handoffMs, fenceOnlyMs, atlasDrainMs, prepOtherMs);
}

// [JOINWAIT] 2026-10-30. Zero-init before the gEngine check, same discipline as above.
void Renderer_TakeJoinWaitMs(double* joinWaitMs) {
    if (joinWaitMs) *joinWaitMs = 0.0;
    if (!gEngine) return;
    gEngine->takeJoinWaitMs(joinWaitMs);
}

// [BODYVIEW] 2026-11-01. Zero-init before the gEngine check, same discipline as above.
void Renderer_TakeBodyView(double* bodyMs, double* bodyBuildMs, double* wakeMs,
                           double* doneWakeMs, double* bodyMcyc, double* bodyCpuMs) {
    if (bodyMs)      *bodyMs      = 0.0;
    if (bodyBuildMs) *bodyBuildMs = 0.0;
    if (wakeMs)      *wakeMs      = 0.0;
    if (doneWakeMs)  *doneWakeMs  = 0.0;
    if (bodyMcyc)    *bodyMcyc    = 0.0;
    if (bodyCpuMs)   *bodyCpuMs   = 0.0;
    if (!gEngine) return;
    gEngine->takeBodyView(bodyMs, bodyBuildMs, wakeMs, doneWakeMs, bodyMcyc, bodyCpuMs);
}

// [SUBMITLAT] 2026-08-11 (STALL348 Phase 2). Zero-init BEFORE the gEngine check so a
// pre-engine call leaves defined values rather than whatever was on the Haskell stack.
// -1.0, not 0.0: zero is a legal measurement (a submit that executed immediately) and
// must not be indistinguishable from "no engine yet".
void Renderer_GetSubmitLatency(double* preMs, double* execMs, double* postMs,
                               double* cpuToFenceMs, double* maxDevMs,
                               double* qpcFrameMs) {
    if (preMs)        *preMs        = -1.0;
    if (execMs)       *execMs       = -1.0;
    if (postMs)       *postMs       = -1.0;
    if (cpuToFenceMs) *cpuToFenceMs = -1.0;
    if (maxDevMs)     *maxDevMs     = -1.0;
    if (qpcFrameMs)   *qpcFrameMs   = -1.0;
    if (!gEngine) return;
    gEngine->getSubmitLatency(preMs, execMs, postMs, cpuToFenceMs, maxDevMs, qpcFrameMs);
}

// [PROV] host topology + achieved render extent. See renderer_api.h.
// Zero-init BEFORE the gEngine check, same discipline as the two getters above: a
// pre-engine call must leave defined values, not whatever was on the Haskell stack.
//
// The physical count is job_physical_core_count() and NOTHING ELSE. job_system.h:194-199
// makes the reason explicit -- the [BMAP] denominator and the [JOBSYS] budget line already
// read that one function precisely so a second copy cannot drift from it. A provenance
// stamp that disagreed with the denominator it is meant to explain would be worse than no
// stamp at all. 0 propagates as 0: unavailable, never invented.
void Renderer_GetHostTopology(uint32_t* outLogical, uint32_t* outPhysical,
                              uint32_t* outSwapW, uint32_t* outSwapH) {
    if (outLogical)  *outLogical  = std::thread::hardware_concurrency();
    if (outPhysical) *outPhysical = job_physical_core_count();
    if (outSwapW)    *outSwapW    = 0u;
    if (outSwapH)    *outSwapH    = 0u;
    if (!gEngine) return;
    const VkExtent2D ext = gEngine->_swapchain.renderExtent();
    if (outSwapW) *outSwapW = ext.width;
    if (outSwapH) *outSwapH = ext.height;
}

void Renderer_GetPresentExtent(uint32_t* outPresentW, uint32_t* outPresentH) {
    if (outPresentW) *outPresentW = 0u;
    if (outPresentH) *outPresentH = 0u;
    if (!gEngine) return;
    const VkExtent2D ext = gEngine->_swapchain.presentExtent();
    if (outPresentW) *outPresentW = ext.width;
    if (outPresentH) *outPresentH = ext.height;
}

// C3 POOL-SIZING (2026-08-13). Forwards job_system.h's PoolSizing so the Haskell pools
// and the GHC capability count are derived by the SAME authority as the five engine
// pools. Field order is documented once, in renderer_c_api.h, and must not be reordered:
// this is a positional array by deliberate choice (see the header for why).
//
// No gEngine check: pool_sizing() depends only on hardware_concurrency() and
// job_physical_core_count(), and Haskell calls this at the top of main -- before the
// engine exists and before any pool CAF can be forced. That ordering is load-bearing.
uint32_t Renderer_GetPoolSizing(uint32_t* out, uint32_t n) {
    // ZERO-INIT THE WHOLE CALLER ARRAY FIRST -- same discipline as
    // Renderer_GetHostTopology above, and for the same reason: whatever this does not
    // write must be a defined value, not whatever was on the Haskell stack. It matters
    // precisely in the case the length check exists for (an exe expecting more fields
    // than this DLL has), which is the one case where a garbage read would be silent.
    if (out) for (uint32_t i = 0; i < n; ++i) out[i] = 0u;
    const PoolSizing& p = pool_sizing();
    const uint32_t vals[] = {
        p.logicalEff, p.physical, p.physEff, (uint32_t)p.legacy,
        p.rtsCaps, p.jobWorkers, p.vkCmdWorkers,
        p.occlWorkers, p.j2cThreads, p.laneShards,
        p.skinWorkers, p.worker2Threads, p.meshLodWorkers,
        p.vkCmdDesired, (uint32_t)pool_sizing_negctl()
    };
    const uint32_t have = (uint32_t)(sizeof(vals) / sizeof(vals[0]));
    if (out) {
        const uint32_t w = (n < have) ? n : have;
        for (uint32_t i = 0; i < w; ++i) out[i] = vals[i];
    }
    return have;   // caller compares against its own n; a short read is DETECTABLE
}

void Renderer_PoolSizingAudit(void) {
    pool_sizing_audit();
}

// VRAM AUTO-SCALE provenance (2026-08-12). Same shape and same discipline as
// Renderer_GetHostTopology above: zero-init before any early return, forwarded from the
// derivation authority (vramscale::get()). BOTH atlas fields are read back from
// ResourceManager because an explicit operator override (OPENGIRL_VERTEX_ATLAS_MB /
// OPENGIRL_INDEX_ATLAS_MB) has higher precedence than the derivation.
//
// [PROV-IDX] (lane-YN 2026-10-31): until this fix the index field forwarded the DERIVED
// r.indexAtlasMB, so a dialed leg stamped the wrong size: BoxName F1 ran
// OPENGIRL_INDEX_ATLAS_MB=608 and its [PROV] said idxAtlasMB=384 beside stdout's
// "[Atlas] Index: 608 MB". Without a dial derived == actual, which is why it was silent.
//
// Needs no gEngine check — vramscale caches its result at init and get() is valid
// afterwards for the life of the process. If called before detect() it returns the
// shipped constants and raises the [VRAMSCALE] WARN, which is the documented behaviour.
void Renderer_GetVramScale(uint32_t* outTotalMB, uint32_t* outBudgetMB,
                           uint32_t* outVertexAtlasMB, uint32_t* outIndexAtlasMB,
                           uint32_t* outFlags) {
    const vramscale::Result& r = vramscale::get();
    // The SCALE BASE (largest device-local heap), not the sum of device-local heaps.
    // The sum is what the first build used and it was wrong by the BAR window — a CSV
    // recording the sum would record a number the derivation does not use.
    if (outTotalMB)       *outTotalMB       = r.mainHeapMB;
    if (outBudgetMB)      *outBudgetMB      = r.budgetMB;
    // One slack walk serves both fields. Callers: the [PROV] stamp (once per fresh CSV) and
    // AvatarResidency's readVramScale (cached after its first non-zero read; it ignores the
    // index field). MeshEviction's atlasSmallClass reads the flags only.
    if (outVertexAtlasMB || outIndexAtlasMB) {
        uint32_t vtxMB = r.vertexAtlasMB, idxMB = r.indexAtlasMB;
        if (gEngine) {
            const auto ps = gEngine->getResources().getPoolSlackStats();
            vtxMB = static_cast<uint32_t>(ps.vtxAtlasCapMB);
            idxMB = static_cast<uint32_t>(ps.idxAtlasCapMB);
        }
        if (outVertexAtlasMB) *outVertexAtlasMB = vtxMB;
        if (outIndexAtlasMB)  *outIndexAtlasMB  = idxMB;
    }
    // Bit-packed so the CSV can distinguish "2048 because the card is 6GB" from
    // "2048 because someone pinned it" — two identical numbers with different meanings
    // is precisely the collapsed state a provenance stamp exists to prevent.
    if (outFlags) {
        *outFlags = (r.autoscale    ? 0x1u : 0u)
                  | (r.forced       ? 0x2u : 0u)
                  | (r.guardCeil    ? 0x4u : 0u)
                  | (r.guardFloor   ? 0x8u : 0u)
                  | (r.guardSafe    ? 0x10u : 0u)
                  | (r.memBudgetExt ? 0x20u : 0u)
                  // [ATLAS-SMALL] (lane-PUMP 2026-10-19) the small-card class (atlas_va_policy.h isSmall), decided in
                  // initAtlasBuffers; 0 before the atlases exist. MeshEviction.hs scopes its pause-yield to it.
                  | (ResourceManager::atlasSmallClass() ? 0x40u : 0u);
    }
}

void Renderer_DestroyTextureByUUID(const uint8_t uuid[16]) {
    callerMutationBarrier();
    getTextureManager().destroyByUUID(uuid);
}

uint32_t Renderer_ProcessTextureQueue(uint32_t maxCount) {
    callerMutationBarrier();
    // frameNumber is needed -- we get it from the engine's frame stats
    uint64_t frameNumber = 0;
    if (gEngine) {
        frameNumber = gEngine->getFrameStats().frameNumber;
        gEngine->getResources().uafReport(frameNumber);   // [UAF-WIT] caller frame + per-window counts
        // Wire ResourceManager link on first call (lazy init)
        auto& tm = getTextureManager();
        static bool rmLinked = false;
        if (!rmLinked) {
            tm.setResourceManager(&gEngine->getResources());
            rmLinked = true;
        }
    }

    // Process deferred destroys first
    getTextureManager().processDeferredDestroys(frameNumber);
    if (gEngine) freeUiPictures();

    // RE-FIT downgrade pass (Increment 2): drain a tiny batch of downgrade uploads now
    // that the deferred-destroy backlog is at its frame minimum. No-op unless the
    // Haskell re-fit policy (OPENGIRL_TEX_REFIT, Increment 3) has queued any.
    getTextureManager().processDowngradeQueue(frameNumber);

    // Process upload queue
    const uint32_t uploaded = getTextureManager().processQueue(frameNumber, maxCount);
    // callerMutationBarrier above completed the previous engine body. Observe
    // committed draws and cloud membership at this same safe handoff.
    engine_avatar_wait(frameNumber, getTextureManager(), gEngine ? &gEngine->sceneGraph() : nullptr);
    return uploaded;
}

void Renderer_TextureClearAll() {
    rtPhaseSet("tp:clear:barrier");
    callerMutationBarrier();
    rtPhaseSet("tp:clear");
    Renderer_AtlasQuiesce();   // ROUND 3: no atlas shrink/recommit for ~600 frames after a clear
    if (gEngine) gEngine->noteTeleportForInvBindPool();   // [INVBIND-REFILL] a good moment to empty it when half full
    /* Session-43 Phase 1b a1 + Session-35 ImagePool fix combined.
     * a1 [TAM-A1] log SURROUNDS the ImagePool sync-drain (per Phase 1a spec §2
     * a1 row): pendingDemotes/Promotes at entry + drain dur_us captures the
     * vkDeviceWaitIdle-induced stall × storm-fix tier-transition queue interaction
     * (Hyp A merge-interaction surface). */
    auto& tm = getTextureManager();

    /* Phase 1b a1: storm-fix queue snapshot at entry + start timestamp. */
    const uint64_t pendDem  = mesh_cache_get_pending_demote_count_impl();
    const uint64_t pendProm = mesh_cache_get_pending_promote_count_impl();
    auto t0 = std::chrono::steady_clock::now();

    // Session-35 ImagePool fix: capture pre-drain pool stats for diagnostic.
    uint32_t blocksBefore = 0;
    float    mbBefore     = 0.0f;
    uint32_t emptyBefore  = 0;
    if (gEngine) {
        auto& rm = gEngine->getResources();
        blocksBefore = rm.getImagePoolBlockCount();
        mbBefore     = rm.getImagePoolUsedMB();
        emptyBefore  = rm.getImagePoolEmptyBlockCount();
    }

    if (gEngine) gEngine->getResources().clearPendingMipDrops();   // ROUND 4: queued copies name images the drain destroys
    tm.clearAll();

    // C1 (cache-lineage migration): clear the engine-owned texture worker-claim set
    // at the TP boundary. A stale old-region claim must not block the new region's
    // fetch (the slab-clamp-class TP regression the memo warns about). Idempotent +
    // cheap (clears a small set under m_claimMutex); paired with the Haskell-side
    // rendererTextureClearClaims so a future non-Haskell TP path stays covered too.
    tm.clearClaims();

    // C4 (cache-lineage migration): clear the engine-owned terminal-FAILED set on TP
    // (the new region re-attempts any texture the old region's download/decode gave up
    // on). Replaces the Haskell tcEntries CEFailed wholesale-clear on TP. Idempotent.
    tm.clearFailed();

    /* Session-43 a1-1 drain-ordering fix: drain pending tier transitions
     * (storm-fix demote/promote queues, including a2-1 FIF=3 deferred destroys)
     * BEFORE the ImagePool sync-drain stalls the render thread via
     * vkDeviceWaitIdle. Eliminates the a1 race-window evidenced on AMD Phase 1c
     * (TP3 stall 1.0s with pendingPromotes=259 queued behind ImagePool wait).
     * UINT32_MAX = drain entire queue (no per-frame budget; queues must be
     * empty before the stall). */
    mesh_cache_drain_pending_tier_transitions_impl(UINT32_MAX, UINT32_MAX);

    /* Warm-tier async rework: the drain above only ENQUEUED the device<->host tier
     * copies (no open per-frame command buffer exists at the TP boundary). Flush them
     * synchronously + force-finalize so no source slot is freed (by the mesh destroy
     * drain / clearMeshCache) with a copy still pending — else the cross-region AV
     * class returns. flushTierCopiesSync's vkQueueWaitIdle also drains prior-frame
     * tier copies, so force_finalize_all applies every record safely (device idle). */
    if (gEngine) gEngine->getResources().flushTierCopiesSync();
    // [ATLAS-ASYNC-STAGING W2] same boundary hazard for the async staging->atlas
    // ride-along: any staged/inflight (un-submitted) staging copy must be drained +
    // released before an atlas slot it targets is freed below. No-op (and no added
    // wait) unless OPENGIRL_ATLAS_ASYNC_STAGING has left copies outstanding.
    if (gEngine) gEngine->getResources().flushAtlasStagingSync();
    mesh_cache_force_finalize_all_impl();

    // Session-35 ImagePool fix: synchronously drain m_pendingDestroys before
    // returning. clearAll has just queued every live texture for deferred
    // destruction (3-frame delay). Without this drain, the new region's
    // cold-load runs imagePoolAllocate while the old textures still hold
    // refCounts on filled blocks (offset==capacity) → those blocks get
    // skipped during scan → new blocks pile on top → peak alive blocks =
    // old + new instead of max(old, new). Drain at TP boundary stalls the
    // GPU once (~tens of ms, dwarfed by TP latency) and frees old blocks
    // before the new region's first imagePoolAllocate runs.
    uint32_t drained = tm.drainAllPendingDestroysImmediate();

    // Post-drain stats for verification.
    uint32_t blocksAfter = 0;
    float    mbAfter     = 0.0f;
    uint32_t emptyAfter  = 0;
    if (gEngine) {
        auto& rm = gEngine->getResources();
        blocksAfter = rm.getImagePoolBlockCount();
        mbAfter     = rm.getImagePoolUsedMB();
        emptyAfter  = rm.getImagePoolEmptyBlockCount();
    }

    auto t1 = std::chrono::steady_clock::now();
    const long long us = std::chrono::duration_cast<std::chrono::microseconds>(t1 - t0).count();

    fprintf(stdout,
            "[TP-TEX] Sync-drain: destroyed=%u | ImagePool %.1fMB->%.1fMB "
            "blocks=%u->%u empty=%u->%u\n",
            drained, mbBefore, mbAfter,
            blocksBefore, blocksAfter, emptyBefore, emptyAfter);
    /* Phase 1b a1: full discriminator emit including drain duration + pending
     * queue snapshot at entry. Cohort grep [TAM-A1]; non-zero pendingDemotes
     * or pendingPromotes during high dur_us → ImagePool stall × storm-fix
     * race-window confirmed per Phase 1a spec §2 a1 row. */
    std::fprintf(stdout,
        "[TAM-A1] TextureClearAll dur_us=%lld pendingDemotes=%llu pendingPromotes=%llu drained=%u\n",
        us,
        static_cast<unsigned long long>(pendDem),
        static_cast<unsigned long long>(pendProm),
        drained);
    fflush(stdout);
}

uint32_t Renderer_GetTextureUUIDCount() {
    return getTextureManager().getTextureUUIDCount();
}

uint32_t Renderer_GetTextureResolution(const uint8_t uuid[16]) {
    return getTextureManager().getTextureResolution(uuid);
}

// C0 (cache-lineage migration): engine-authoritative texture resolved-state.
// Returns 1 (UPLOADED) iff the uuid has a resident GPU handle in m_textureMap,
// else 0 (ABSENT). getTextureManager() is file-static, so this Renderer_* shim is
// the public surface (mirrors the resolution/residency shims above).
uint8_t Renderer_GetTextureState(const uint8_t uuid[16]) {
    return static_cast<uint8_t>(getTextureManager().getTextureState(uuid));
}

// C0: bulk snapshot of the resolved-UUID set. Writes up to maxOut raw 16-byte
// UUIDs into outBuf; returns the TOTAL resident count (>= written when capped).
uint32_t Renderer_SnapshotResolvedTextures(uint8_t* outBuf, uint32_t maxOut) {
    return getTextureManager().snapshotResolved(outBuf, maxOut);
}

// C1 (cache-lineage migration): engine-owned worker-claim / in-flight set shims.
// tryClaim returns 1 iff the uuid was NOT already claimed (the worker de-dup).
uint8_t Renderer_TextureTryClaim(const uint8_t uuid[16]) {
    return getTextureManager().tryClaim(uuid) ? 1 : 0;
}

void Renderer_TextureReleaseClaim(const uint8_t uuid[16]) {
    getTextureManager().releaseClaim(uuid);
}

void Renderer_TextureClearClaims() {
    getTextureManager().clearClaims();
}

uint32_t Renderer_SnapshotInFlightTextures(uint8_t* outBuf, uint32_t maxOut) {
    return getTextureManager().snapshotInFlight(outBuf, maxOut);
}

// C1 review-fix (MAJOR 1): bulk resolution snapshot (uuid[16]+res:u32 = 20B records).
uint32_t Renderer_SnapshotResolution(uint8_t* outBuf, uint32_t maxOut) {
    return getTextureManager().snapshotResolution(outBuf, maxOut);
}

// C1 review-fix (MAJOR 2): bulk permanent-drop snapshot (raw 16-byte UUIDs).
uint32_t Renderer_SnapshotPermanentlyDropped(uint8_t* outBuf, uint32_t maxOut) {
    return getTextureManager().snapshotPermanentlyDropped(outBuf, maxOut);
}

// C4 (cache-lineage migration): engine-owned terminal-FAILED set shims (DISTINCT
// from the upload-give-up permanent-drop set). The worker records a download/decode
// terminal failure; the render reads the bulk snapshot as the failed-exemption.
void Renderer_TextureMarkFailed(const uint8_t uuid[16]) {
    getTextureManager().markFailed(uuid);
}
uint32_t Renderer_SnapshotFailedTextures(uint8_t* outBuf, uint32_t maxOut) {
    return getTextureManager().snapshotFailed(outBuf, maxOut);
}
void Renderer_TextureClearFailed() {
    getTextureManager().clearFailed();
}

uint32_t Renderer_GetPendingTextureUploadCount() {
    return getTextureManager().getPendingUploadCount();
}
// [UPLGATE row 69] one relaxed load of m_pendingUploadBytes; takes no texture_manager lock.
uint64_t Renderer_GetPendingTextureUploadBytes() {
    return getTextureManager().getPendingUploadBytes();
}
uint64_t Renderer_GetPendingTextureUploadBytesCap() {
    return TextureManager::pendingUploadBytesCap();
}
// [BAKE-OVERCAP] / [UPLREJECT-SRC] row 69 v4: static, lock-free; no texture_manager lock.
void Renderer_MarkTextureBake(const uint8_t uuid[16]) {
    TextureManager::markViewerBake(uuid);
}
uint32_t Renderer_GetUploadRejectDiag(uint64_t* out, uint32_t n) {
    return TextureManager::uploadRejectDiag(out, n);
}

// BUG-1 VRAM-OOM mitigation (BoxName-hardening): default the texture governor's
// VRAM-budget probe to the REAL device-local heap budget/usage. The TextureManager's
// evict@80% / skip-upload@90% gate is keyed on m_cachedVramBudgetMB, but the
// getVramBudget callback was never assigned by ANY caller, so processQueue fell back to
// a hardcoded 6144MB ("~75% of 8GB") that, on a 6GB card, ~= the whole card AND only
// counted ImagePool bytes (not the 1.75GB atlas + the mesh/UBO buffers) -- so the gate
// NEVER engaged before the driver OOM-aborted (the TestVenue crash). Wiring it to the real
// VkPhysicalDeviceMemoryBudgetPropertiesEXT data (already cached + throttled every 60
// frames inside VulkanEngine::queryVRAMStats) makes the gate finally bite under true
// total-VRAM pressure -> evict LRU textures @80%, skip uploads @90% (deferred via the
// existing [TEX-DROP] retry, not lost). This CHANGES rendered quality under pressure
// (textures may evict/defer) and is yeuph-visual-gated; env opt-out
// OPENGIRL_VRAM_REAL_BUDGET=0 restores the old dormant fallback for A/B.
static bool engineDefaultGetVramBudget(float& usedMB, float& budgetMB) {
    uint32_t devUsed = 0, devBudget = 0, hostUsed = 0, heaps = 0;
    // [GOV-DRIFT] item 3a: the texture manager's own call (the cache refresh it owns), not the shared bridge.
    if (!gEngine) return false;
    gEngine->queryVRAMStats(&devUsed, &devBudget, &hostUsed, &heaps, VulkanEngine::VramQueryCaller::TextureManager);
    // Keep the old ImagePool-based fallback (return false) unless we have BOTH a real budget
    // AND a real live-usage figure. On a GPU WITHOUT VK_EXT_memory_budget, queryVRAMStats
    // reports devUsage=0 with budget=heap-size (nonzero); returning true there would pin
    // used=0 -> the evict@80%/skip@90% gates could NEVER fire AND the ImagePool fallback
    // would be bypassed = the governor silently DISABLED. Gating on devUsed!=0 keeps the
    // fallback engaged on such hardware (and transiently at startup before any allocation).
    if (devBudget == 0 || devUsed == 0) return false;
    usedMB   = static_cast<float>(devUsed);
    budgetMB = static_cast<float>(devBudget);
    return true;
}

// [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1, prereg 12E99DCD): the texture governor's second yardstick, the mesh
// atlas's own heap, from the same cached reading as the sum above (VulkanEngine::queryVRAMHeap). The governor asks
// for the heap index; this adds no driver query. Same opt-out as its twin (OPENGIRL_VRAM_REAL_BUDGET=0 = neither).
static bool engineDefaultGetVramHeapReading(uint32_t heapIndex, VramHeapReading& out) {
    if (!gEngine) return false;
    return gEngine->queryVRAMHeap(heapIndex, &out, VulkanEngine::VramQueryCaller::TextureManager);
}

// [GOV-DRIFT] (FIX12 Amendment 2 item 3a): the cache's serial + who refreshed it. hs-render.
VramRefreshStats Renderer_GetVramRefreshStats() {
    if (!gEngine) return VramRefreshStats{};
    return gEngine->vramRefreshStats();
}

void Renderer_SetTextureDiagCallbacks(const TextureDiagCallbacks& cb) {
    TextureDiagCallbacks merged = cb;
    const char* optOut = og_getenv("OPENGIRL_VRAM_REAL_BUDGET");
    const bool realBudget = !(optOut && optOut[0] == '0');
    if (!merged.getVramBudget && realBudget) merged.getVramBudget = &engineDefaultGetVramBudget;
    if (!merged.getVramHeapReading && realBudget) merged.getVramHeapReading = &engineDefaultGetVramHeapReading;
    getTextureManager().setDiagCallbacks(merged);
}

void Renderer_GetTextureLookupStats(uint32_t& hits, uint32_t& misses, uint32_t& nullIds) {
    getTextureManager().getLookupStats(hits, misses, nullIds);
}

uint32_t Renderer_GetTextureDestroyQueueSize() {
    return getTextureManager().getDestroyQueueSize();
}

// Eager material rebind on texture REPLACEMENT (cross-texture flash fix).
// Caller-side replacement requests join the same FIFO as explicit material
// updates. The exact touched-material count is known only when the engine thread
// applies the operation; current callers use it for diagnostics only, so the
// non-blocking deferred API returns 0 rather than inspecting the material pool.
void Renderer_MarkTextureRetiring(TextureHandle handle, uint32_t vis) {
    if (!gEngine || handle == INVALID_TEXTURE) return;
    callerMutationBarrier();
    gEngine->getResources().markTextureRetiring(handle, static_cast<uint8_t>(vis));
}

bool Renderer_TextureRetireReady(TextureHandle handle) {
    if (!gEngine || handle == INVALID_TEXTURE) return true;
    callerMutationBarrier();
    return gEngine->getResources().textureRetireReady(handle);
}

uint32_t Renderer_RebindMaterialsForTexture(TextureHandle oldHandle, TextureHandle newHandle) {
    if (!gEngine) return 0;
    if (oldHandle == INVALID_TEXTURE || newHandle == INVALID_TEXTURE || oldHandle == newHandle)
        return 0;
    gEngine->getResources().queueMaterialsRebind(oldHandle, newHandle);
    return 0;
}

uint32_t Renderer_GetTextureMapSize() {
    return getTextureManager().getTextureUUIDCount();
}

void Renderer_EnumerateTextures(void (*callback)(const uint8_t uuid[16], TextureHandle handle, void* userData),
                                 void* userData) {
    if (!callback) return;
    const auto& texMap = getTextureManager().getTextureMap();
    for (const auto& pair : texMap) {
        callback(pair.first.data, pair.second, userData);
    }
}

uint64_t Renderer_ResolveTextureView(TextureHandle handle) {
    if (!gEngine || handle == INVALID_TEXTURE) return 0;
    callerMutationBarrier();
    // Access the resource manager's texture pool to get the VkImageView
    VkImageView view = gEngine->getResources().resolveTextureView(handle, VK_NULL_HANDLE);
    // VkImageView is a pointer type on 64-bit platforms (non-dispatchable handle)
    uint64_t result = 0;
    static_assert(sizeof(view) <= sizeof(result), "VkImageView must fit in uint64_t");
    memcpy(&result, &view, sizeof(view));
    return result;
}

uint64_t Renderer_TextureToImGuiId(TextureHandle handle) {
    if (!gEngine || handle == INVALID_TEXTURE) return 0;
    callerMutationBarrier();
    if (!gEngine->getResources().resolveTextureView(handle, VK_NULL_HANDLE)) return 0;
    g_uiPictures.add(handle);
    return handle;   // UI_DRAW_IMAGE turns it into a descriptor set (ui_pictures.h)
}

uint64_t Renderer_UiPictureSet(uint64_t id) {
    if (!gEngine) return 0;
    auto& rm = gEngine->getResources();
    return (uint64_t)g_uiPictures.setFor(id, rm.resolveTextureView(id, VK_NULL_HANDLE), rm.defaultSampler(),
                                         g_gpuRecordStamp.load(std::memory_order_acquire));
}

// ======================================================================
// Phase 12A-4: Engine-owned VB pipeline
// ======================================================================

static VBManager* g_vbManager = nullptr;

static VBManager& getVBManager() {
    if (!g_vbManager) {
        g_vbManager = new VBManager();
    }
    return *g_vbManager;
}

// Vector 1 (a) singleton-cleanup hygiene. Called from VulkanEngine::cleanup()
// right after vkDeviceWaitIdle, before _resources.cleanup() and vkDestroyDevice.
// Order matters:
//  - setResourceManager(nullptr) severs TextureManager's RM pointer before
//    ResourceManager itself is destroyed by _resources.cleanup() (dangling
//    pointer insurance per A/'s folded item #1).
//  - VBManager::processDeferredDestroys(UINT32_MAX) drains the deferred queue
//    while VkDevice is still alive (folded item #2).
void Renderer_CleanupSingletons() {
    // INC-2a: take the same mutex getTextureManager() uses, so a concurrent
    // first-caller cannot be midway through construction while we delete.
    //
    // ⚠ ORDERING CONSTRAINT THIS FUNCTION IMPOSES ON THE J2C POOL: every decode
    // worker must be STOPPED before we get here. A worker that outlives this call
    // reaches Renderer_QueueTextureUpload -> getTextureManager(), which will
    // happily construct a BRAND NEW TextureManager against an already-destroyed
    // VkDevice. That is why j2c::shutdown() is called at the top of
    // Renderer_Shutdown() and why its workers must DISCARD their queue rather
    // than drain it -- draining means decoding, and decoding means arriving here.
    std::lock_guard<std::mutex> lk(g_textureManagerMutex);
    //
    // RETIRE, DO NOT DELETE (2026-09-30, lane D; post-shutdown AV BoxName 09:01 leg yO1r rc=11 at
    // sl-engine-dll+0x1f7e54 = m_pendingUploads.find after the destructor ran). The J2C pool is joined above, but the
    // Haskell texture workers are not: they call in through safe FFI, and one that was decoding INLINE when the pool was
    // stopped (none starts after that, j2c::stopped()) reaches queueUploadEx on its own thread, holding the bare reference the lock-free fast path of
    // getTextureManager() gave them. So the manager stays alive, inert: retire() drops every later upload and frees
    // the pending maps, and getTextureManager() returns this husk until the next Renderer_Init. It owns no GPU
    // objects (the ResourceManager pointer is severed first), so leaking the husk costs a few empty maps.
    g_uiPictures.clear();
    g_texturePipelineClosed.store(true, std::memory_order_release);
    if (TextureManager* tm = g_textureManager.load(std::memory_order_acquire)) {
        tm->setResourceManager(nullptr);
        tm->retire();
        g_retiredTextureManager.store(tm, std::memory_order_release);
        g_textureManager.store(nullptr, std::memory_order_release);
        fprintf(stdout, "[TM-CLEANUP] TextureManager singleton retired (kept alive for late worker calls)\n");
    }
    if (g_vbManager) {
        g_vbManager->processDeferredDestroys(UINT32_MAX);
        delete g_vbManager;
        g_vbManager = nullptr;
        fprintf(stdout, "[VB-CLEANUP] VBManager singleton destroyed (deferred queue drained)\n");
    }
    fflush(stdout);
}

bool Renderer_SetBuffer(uintptr_t vbPtr, uint32_t typeMask,
    const uint8_t* mappedData, const uint8_t* mappedIndices,
    const uint32_t offsets[15], uint32_t numVerts,
    uint32_t numIndices, uint32_t indicesStride,
    uint64_t generation, bool isSkinned, VBSetResult* outResult) {
    callerMutationBarrier();
    return getVBManager().setBuffer(vbPtr, typeMask, mappedData, offsets,
                                     numVerts, mappedIndices, numIndices,
                                     indicesStride, generation, isSkinned, outResult);
}

void Renderer_VBDestroyBuffer(uintptr_t vbPtr) {
    callerMutationBarrier();
    getVBManager().destroyBuffer(vbPtr);
}

void Renderer_DeferDestroyBuffer(BufferHandle handle) {
    getVBManager().deferBufferDestroy(handle);
}

uint32_t Renderer_ProcessBufferEviction() {
    callerMutationBarrier();
    return getVBManager().processEviction();
}

uint32_t Renderer_ProcessDeferredBufferDestroys() {
    callerMutationBarrier();
    return getVBManager().processDeferredDestroys();
}

uint32_t Renderer_GetVBCacheCount() {
    return getVBManager().getCacheCount();
}

uint32_t Renderer_GetDeferredBufferDestroyQueueSize() {
    return getVBManager().getDeferredDestroyQueueSize();
}

const VBCacheEntry* Renderer_LookupVBEntry(uintptr_t vbPtr) {
    return getVBManager().lookupEntry(vbPtr);
}

void Renderer_SetVBFrameNumber(uint64_t frame) {
    getVBManager().setFrameNumber(frame);
}

uint64_t Renderer_GetAtlasFullCount() {
    if (!gEngine) return 0;
    return gEngine->getResources().atlasFullCount();
}

// Session-30 V1 atlas-eviction telemetry (preemptive high-water mark).
void Renderer_GetAtlasUsageStats(uint32_t* outVertexUsed, uint32_t* outVertexCap,
                                 uint32_t* outIndexUsed,  uint32_t* outIndexCap,
                                 uint32_t* outVertexMaxFree, uint32_t* outIndexMaxFree,
                                 uint32_t* outVertexSmallStarved,
                                 uint32_t* outIndexSmallStarved) {
    if (!gEngine) {
        if (outVertexUsed)         *outVertexUsed = 0;
        if (outVertexCap)          *outVertexCap = 0;
        if (outIndexUsed)          *outIndexUsed = 0;
        if (outIndexCap)           *outIndexCap = 0;
        if (outVertexMaxFree)      *outVertexMaxFree = 0;
        if (outIndexMaxFree)       *outIndexMaxFree = 0;
        if (outVertexSmallStarved) *outVertexSmallStarved = 0;
        if (outIndexSmallStarved)  *outIndexSmallStarved = 0;
        return;
    }
    auto stats = gEngine->getResources().getAtlasUsageStats();
    if (outVertexUsed)         *outVertexUsed         = stats.vertexUsedBytes;
    if (outVertexCap)          *outVertexCap          = stats.vertexCapacity;
    if (outIndexUsed)          *outIndexUsed          = stats.indexUsedBytes;
    if (outIndexCap)           *outIndexCap           = stats.indexCapacity;
    if (outVertexMaxFree)      *outVertexMaxFree      = stats.vertexLargestFreeContiguous;
    if (outIndexMaxFree)       *outIndexMaxFree       = stats.indexLargestFreeContiguous;
    if (outVertexSmallStarved) *outVertexSmallStarved = stats.vertexSmallZoneStarved;
    if (outIndexSmallStarved)  *outIndexSmallStarved  = stats.indexSmallZoneStarved;
    /* [ATLAS-P0 lane M 10-03] BOUND-RELATIVE PRESSURE for every reader of this bridge (Haskell pump / eviction / residency /
     * TP shed / perf trace, and the decimator): quarantine placeholders leave used AND capacity, so free bytes stay exact
     * and the ratio is live-vs-bound. The engine's own grow / shrink / compact read getAtlasUsageStats directly and keep the
     * raw meaning. OPENGIRL_ATLAS_PRESS_BOUND=0 = raw (the old gauge). Witness [ATLAS-PRESS] at most every 10 s. */
    static const bool s_bound = [] { const char* e = og_getenv("OPENGIRL_ATLAS_PRESS_BOUND"); return !(e && e[0] == '0' && e[1] == '\0'); }();
    uint64_t vq = 0, iq = 0;
    gEngine->getResources().atlasQuarantinedPair(vq, iq);
    const auto vb = atlas_press::bound_relative(stats.vertexUsedBytes, stats.vertexCapacity, vq);
    const auto ib = atlas_press::bound_relative(stats.indexUsedBytes, stats.indexCapacity, iq);
    if (s_bound) {
        if (outVertexUsed) *outVertexUsed = vb.used;
        if (outVertexCap)  *outVertexCap  = vb.cap;
        if (outIndexUsed)  *outIndexUsed  = ib.used;
        if (outIndexCap)   *outIndexCap   = ib.cap;
    }
    /* [CHG3 lane M 10-07] LANES YIELD TO THE SCENE (ladder_lane_atlas_hook, mesh_cache.h): on the render thread the decimator's
     * lanes are detached first when the index atlas reaches the lane shed line or the pump's pause condition holds, and every
     * reader is told the index used WITHOUT them (live lanes + lanes pending the deferred free), so no scene decision (pump
     * brake / taper, scene eviction, lodBias, residency, TP shed) is ever taken because of a lane. */
    {
        const uint64_t iUsedR = s_bound ? ib.used : stats.indexUsedBytes, iCapR = s_bound ? ib.cap : stats.indexCapacity;
        const uint64_t vUsedR = s_bound ? vb.used : stats.vertexUsedBytes, vCapR = s_bound ? vb.cap : stats.vertexCapacity;
        const uint64_t laneB = ladder_lane_atlas_hook(iUsedR, iCapR, vUsedR, vCapR);
        if (outIndexUsed) *outIndexUsed = (uint32_t)(iUsedR > laneB ? iUsedR - laneB : 0ull);
    }
    static std::atomic<uint64_t> s_calls{0}, s_moved{0};
    static std::atomic<int64_t> s_lastMs{0};
    ++s_calls;
    if (vq || iq) ++s_moved;
    const int64_t nowMs = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now().time_since_epoch()).count();
    int64_t last = s_lastMs.load(std::memory_order_relaxed);
    if (nowMs - last >= 10000 && s_lastMs.compare_exchange_strong(last, nowMs)) {
        const double MBd = 1048576.0;
        std::printf("[ATLAS-PRESS] boundRel=%d vQuarMB=%.1f iQuarMB=%.1f vRaw=%.3f vBound=%.3f iRaw=%.3f iBound=%.3f calls=%llu callsWithQuar=%llu\n",
                    s_bound ? 1 : 0, (double)vq / MBd, (double)iq / MBd,
                    stats.vertexCapacity ? (double)stats.vertexUsedBytes / (double)stats.vertexCapacity : 0.0,
                    vb.cap ? (double)vb.used / (double)vb.cap : 0.0,
                    stats.indexCapacity ? (double)stats.indexUsedBytes / (double)stats.indexCapacity : 0.0,
                    ib.cap ? (double)ib.used / (double)ib.cap : 0.0,
                    (unsigned long long)s_calls.load(), (unsigned long long)s_moved.load());
        std::fflush(stdout);
    }
}

// Host-tier eviction (2026-06-12, the 2GB host wall at soak hop 84): HOST
// atlas usage rollup for the Haskell warm-drop trigger ("Trigger B").
uint64_t Renderer_GetHostAtlasFullCount() {   // [TPFIX B]
    return gEngine ? gEngine->getResources().hostAtlasFullCount() : 0u;
}

void Renderer_GetHostAtlasUsage(uint32_t* outUsed, uint32_t* outCap) {
    if (!gEngine) {
        if (outUsed) *outUsed = 0;
        if (outCap)  *outCap = 0;
        return;
    }
    auto snap = gEngine->getResources().getHostAtlasUsageStats();
    if (outUsed) *outUsed = snap.hostVertexUsedBytes + snap.hostIndexUsedBytes;
    if (outCap)  *outCap  = snap.hostVertexCapacity + snap.hostIndexCapacity;
}

// T12FREEZE ARM A′ (2026-08-18). The lazy host-atlas materialization pays
// 2048+512 MB of HOST_VISIBLE vkCreateBuffer/vkAllocateMemory/vkMapMemory
// wherever the first tier demote happens to land — which in a live session is
// the render thread, mid-flight, inside an `unsafe` FFI call. Arm A moves that
// to engine init; this is Arm A′, which moves it to login-complete instead so
// a session that never logs in never commits the memory.
// No-op unless OPENGIRL_HOST_ATLAS_PREWARM=login. PIN_RENDER.
void Renderer_PrewarmHostAtlas(void) {
    if (!gEngine) return;
    gEngine->getResources().prewarmHostAtlasBuffers();
}

// Leak-fix (2026-06-25) Step 3: residual bump-pool live bytes/blocks + the
// cumulative host-spill volume. Mirrors Renderer_GetHostAtlasUsage's exposure
// of a ResourceManager telemetry getter.
void Renderer_GetMemPoolStats(uint64_t* outLiveBytes, uint32_t* outLiveBlocks,
                              uint64_t* outHostSpillBytes) {
    if (!gEngine) {
        if (outLiveBytes)      *outLiveBytes      = 0;
        if (outLiveBlocks)     *outLiveBlocks     = 0;
        if (outHostSpillBytes) *outHostSpillBytes = 0;
        return;
    }
    uint64_t liveBytes = 0, hostSpillBytes = 0;
    uint32_t liveBlocks = 0;
    gEngine->getResources().getMemPoolStats(liveBytes, liveBlocks, hostSpillBytes);
    if (outLiveBytes)      *outLiveBytes      = liveBytes;
    if (outLiveBlocks)     *outLiveBlocks     = liveBlocks;
    if (outHostSpillBytes) *outHostSpillBytes = hostSpillBytes;
}

// Atlas compaction (2026-06-11): device-atlas suballoc classification for the
// mesh_cache compaction candidate walk. Forwards to ResourceManager (which
// owns the VkBuffer-pointer-compare identification used by destroyBuffer).
int32_t Renderer_GetDeviceAtlasSuballoc(BufferHandle handle, uint32_t* outWhich,
                                        uint32_t* outOffset, uint32_t* outSize) {
    if (!gEngine || !outWhich || !outOffset || !outSize) return 0;
    return gEngine->getResources().getDeviceAtlasSuballocInfo(
               handle, *outWhich, *outOffset, *outSize) ? 1 : 0;
}

// Atlas carve (2026-07-01): demand + free-region plumbing for the mesh_cache
// carve pass. Forwards to ResourceManager.
uint32_t Renderer_AtlasConsumeFailedDemand(uint32_t which) {
    if (!gEngine) return 0;
    return gEngine->getResources().atlasConsumeFailedDemand(which);
}

void Renderer_AtlasSetCarveGuard(uint32_t which, uint32_t bytes) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->getResources().atlasSetCarveGuard(which, bytes);
}

// Atlas relocation (2026-07-25 contiguity arc): queue-only, no GPU work here.
// The drain runs on the render thread in processPendingAtlasCopies.
void Renderer_AtlasEnqueueRelocate(BufferHandle handle,
                                   uint32_t avoidStart, uint32_t avoidEnd) {
    if (!gEngine) return;
    gEngine->getResources().atlasEnqueueRelocate(handle, avoidStart, avoidEnd);
}

int32_t Renderer_AtlasRelocateEnabled(void) {
    return ResourceManager::atlasRelocateIsEnabled() ? 1 : 0;
}

// ROUND 5 [ATLAS-COMPACT]. PIN_RENDER both — queue-only, no GPU work here.
int32_t Renderer_AtlasCompactTake(uint32_t which, uint32_t* outLo, uint32_t* outHi,
                                  uint32_t* outBudgetBytes) {
    if (!gEngine || !outLo || !outHi || !outBudgetBytes || which > 1u) return 0;
    if (!ResourceManager::atlasCompactIsEnabled()) return 0;
    return gEngine->getResources().atlasCompactTake(which, *outLo, *outHi, *outBudgetBytes) ? 1 : 0;
}

void Renderer_AtlasCompactDone(uint32_t which, uint32_t enqueued, uint64_t enqueuedBytes) {
    if (!gEngine || which > 1u) return;
    gEngine->getResources().atlasCompactDone(which, enqueued, enqueuedBytes);
}

uint32_t Renderer_AtlasSnapshotFreeRegions(uint32_t which, uint32_t* outOffsets,
                                           uint32_t* outSizes, uint32_t cap,
                                           uint32_t* outZoneBases,
                                           uint32_t* outZoneCeilings) {
    if (!gEngine || !outOffsets || !outSizes) return 0;
    return gEngine->getResources().atlasSnapshotFreeRegions(
               which, outOffsets, outSizes, cap, outZoneBases, outZoneCeilings);
}

// Leading-trigger gauge (2026-07-31): largest allocatable contiguous free run,
// plus the cumulative FULL count so the carve's proactive arm can be timed
// against it (the arc's pre-registered falsifier: a trigger that only ever fires
// after fullCt moves is reactive and starved).
uint32_t Renderer_AtlasGauge(uint32_t which, uint64_t* outFullCt,
                             uint64_t* outFreeTotal, uint32_t* outRegions) {
    if (!gEngine) return 0;
    return gEngine->getResources().atlasGauge(which, outFullCt, outFreeTotal, outRegions);
}

// [VRAM-GOV] texture-governor bridge (2026-09-13). Same render-thread contract as
// Renderer_DestroyTexture / Renderer_CreateTextureExBatch (one mutation barrier
// per CALL, not per texture -- the residency walk is bulk on purpose).
void Renderer_TextureResidencyInfo(const TextureHandle* handles, uint32_t count,
                                   TextureResidencyInfoC* out) {
    if (!out || count == 0) return;
    if (!gEngine) { for (uint32_t i = 0; i < count; i++) out[i] = TextureResidencyInfoC{}; return; }
    callerMutationBarrier();
    std::vector<ResourceManager::TextureResidencyInfo> tmp(count);
    gEngine->getResources().textureResidencyInfo(handles, count, tmp.data());
    // [GOV-DRAWN-STAMP] the age is taken in the ENGINE frame domain the stamp was written in (stamp = engine frame
    // + 1 of the stamping body), so it never mixes with the caller's frame counter.
    const uint64_t engNow = gEngine->engineFrameCount() + 1;
    for (uint32_t i = 0; i < count; i++) {
        out[i].valid     = tmp[i].valid ? 1 : 0;
        out[i].bc7       = tmp[i].bc7 ? 1 : 0;
        out[i].block     = tmp[i].block;
        out[i].width     = tmp[i].width;
        out[i].height    = tmp[i].height;
        out[i].mipLevels = tmp[i].mipLevels;
        out[i].bytes     = tmp[i].bytes;
        const uint64_t s = tmp[i].govDrawnStamp;
        out[i].drawnValid = s != 0 ? 1 : 0;
        const uint64_t age = (s != 0 && engNow > s) ? engNow - s : 0;
        out[i].drawnAge  = age > 0xFFFFFFFFull ? 0xFFFFFFFFu : (uint32_t)age;
        const uint64_t ss = tmp[i].govSkinDrawnStamp;   // [GOV-SKIN-STAMP] A1, same engine frame domain
        out[i].skinValid = ss != 0 ? 1 : 0;
        const uint64_t sage = (ss != 0 && engNow > ss) ? engNow - ss : 0;
        out[i].skinAge   = sage > 0xFFFFFFFFull ? 0xFFFFFFFFu : (uint32_t)sage;
    }
}

bool Renderer_ImagePoolBlockInfo(int32_t block, uint64_t* outCapacity,
                                 uint64_t* outLiveBytes, uint32_t* outRefCount) {
    if (!gEngine) return false;
    uint64_t cap = 0, live = 0; uint32_t refs = 0;
    if (!gEngine->getResources().imagePoolBlockInfo(block, cap, live, refs)) return false;
    if (outCapacity)  *outCapacity  = cap;
    if (outLiveBytes) *outLiveBytes = live;
    if (outRefCount)  *outRefCount  = refs;
    return true;
}

uint32_t Renderer_ImagePoolPlanFit(const uint64_t* sizes, uint32_t count, uint8_t* outFits) {
    if (!sizes || !outFits || count == 0) return 0;
    if (!gEngine) { for (uint32_t i = 0; i < count; i++) outFits[i] = 0; return 0; }
    return gEngine->getResources().imagePoolPlanFit(sizes, count, outFits);
}

TextureHandle Renderer_DowngradeTextureMips(TextureHandle src, uint32_t drop, int32_t avoidBlock) {
    if (!gEngine || src == INVALID_TEXTURE) return INVALID_TEXTURE;
    callerMutationBarrier();
    return gEngine->getResources().downgradeTextureMips(src, drop, avoidBlock);
}

void Renderer_AtlasShedRequest(bool shedding, float shedMB) {
    if (!gEngine) return;
    gEngine->getResources().atlasShedRequest(shedding, shedMB);
}

void Renderer_AtlasShedDemand(bool byDemand) {   /* [ATLAS-P2b] witness only */
    if (!gEngine) return;
    gEngine->getResources().atlasShedDemand(byDemand);
}

/* [ATLAS-1b(b) lane M 10-03, Envy 08:3x] the atlas unbind hold's inputs: ASSETS IN FLIGHT = claimed meshes + staged meshes
 * + the J2C decode queue >= 8 (both mesh counts are the existing snapshot calls with no buffer: their size only), held for
 * 120 frames after the last busy frame; and the governor's used > budget. Render thread (the governor's reading). */
void Renderer_AtlasLoadState(bool overBudget, uint64_t frame) {
    if (!gEngine) return;
    static uint64_t s_lastBusy = 0;
    uint32_t texQ = 0;
    renderer_j2c_stats(nullptr, &texQ, nullptr, nullptr, nullptr, nullptr);
    const uint64_t inflight = static_cast<uint64_t>(mesh_snapshot_inflight_impl(nullptr, 0)) +
                              static_cast<uint64_t>(mesh_staging_snapshot_uuids_impl(nullptr, 0)) + texQ;
    if (inflight >= 8) s_lastBusy = frame;
    const bool loading = s_lastBusy != 0 && frame < s_lastBusy + 120;
    gEngine->getResources().atlasLoadState(loading, overBudget);
}

bool Renderer_AtlasShedding() {
    if (!gEngine) return false;
    return gEngine->getResources().atlasShedding();
}

float Renderer_AtlasResidentMB() {
    if (!gEngine) return 0.0f;
    return gEngine->getResources().atlasResidentMB();
}

float Renderer_AtlasAllocatedMB() {
    if (!gEngine) return 0.0f;
    return gEngine->getResources().atlasAllocatedMB();
}

uint32_t Renderer_ImagePoolBlockCount() {
    if (!gEngine) return 0;
    return gEngine->getResources().getImagePoolBlockCount();
}

void Renderer_ImagePoolKeepLastBlock(bool keep) {
    if (!gEngine) return;
    gEngine->getResources().keepLastPoolBlock(keep);
}

void Renderer_ImagePoolSetDraining(int32_t block, bool draining) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->getResources().setImagePoolDraining(block, draining);
}

void Renderer_AtlasQuiesce() {
    if (!gEngine) return;
    gEngine->getResources().atlasQuiesce(75);
}

void Renderer_SetVBDiagCallbacks(const VBDiagCallbacks& cb) {
    getVBManager().setDiagCallbacks(cb);
}

void Renderer_CaptureGBuffer(const char* outputDir) {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] C4 G-buffer capture (Shift+F9 / WM_APP+0x6B9 / test mode): dev flavor only (Envy READ 11-13)
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->captureGBuffer(outputDir);
#else
    (void)outputDir;  // user flavor: no-op; the export stays so the exe's import table is unchanged
#endif
}

void Renderer_CaptureScreenshot(const char* path) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->captureScreenshot(path);
}

void Renderer_ReadWorldPosition(int x, int y, float* outXYZ) {
    if (!gEngine) { outXYZ[0] = outXYZ[1] = outXYZ[2] = 0; return; }
    callerMutationBarrier();
    gEngine->readWorldPosition(x, y, outXYZ);
}

float Renderer_ReadDepthAt(int x, int y) {
    if (!gEngine) return 0.0f;
    callerMutationBarrier();
    return gEngine->readDepthAt(x, y);
}

float Renderer_HiZDepthAtNDC(float ndcX, float ndcY) {
    /* No callerMutationBarrier: this reads already-published readback memory and
     * mutates nothing, so it has no ordering requirement against caller writes. */
    if (!gEngine) return -1.0f;
    return gEngine->hizDepthAtNDC(ndcX, ndcY);
}

void Renderer_SetHoverHash(uint32_t hash, uint32_t enable) {
    if (!gEngine) return;
    gEngine->setHoverHash(hash, enable);
}

// 2026-09-13: whole-avatar outline. Must be called AFTER Renderer_SetHoverHash —
// that call resets the set so every existing single-mesh caller keeps its old
// behaviour without being touched.
void Renderer_SetHoverHashSet(const uint32_t* hashes, uint32_t count) {
    if (!gEngine) return;
    gEngine->setHoverHashSet(hashes, count);
}

// v2 Phase 2A.4: verification-harness atomic counter API.
void Renderer_ResetHoverPixelCount(void) {
    if (!gEngine) return;
    gEngine->resetHoverPixelCount();
}

uint32_t Renderer_GetHoverPixelCount(void) {
    if (!gEngine) return 0u;
    return gEngine->getHoverPixelCount();
}

void Renderer_GetVisibleMeshHashes(uint32_t* outHashes, float* outScreenAreas,
                                    uint32_t* outCount, uint32_t maxCount) {
    if (outCount) *outCount = 0;
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->getVisibleMeshHashes(outHashes, outScreenAreas, outCount, maxCount);
}

uint64_t Renderer_GetEngineFrameCount(void) {
    if (!gEngine) return 0u;
    return gEngine->engineFrameCount();
}

uint32_t Renderer_SampleMeshHashAt(int x, int y) {
    if (!gEngine) return 0u;
    callerMutationBarrier();
    return gEngine->sampleMeshHashAt(x, y);
}

int Renderer_ReadbackGBufferPositionHash(float* posOut, uint32_t* hashOut,
                                          int* outWidth, int* outHeight) {
    if (!gEngine || !outWidth || !outHeight) return 1;
    callerMutationBarrier();
    return gEngine->readGBufferPositionHash(posOut, hashOut, outWidth, outHeight);
}

// ======================================================================
// New subsystem APIs
// ======================================================================

void Renderer_SetSSAOEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_ssaoEnabled = enabled;
    gEngine->_ssao.setEnabled(enabled);
    if (enabled) {
        gEngine->_deferred.setSSAOView(gEngine->_ssao.aoOutputView());
    } else {
        gEngine->_deferred.setSSAOView(VK_NULL_HANDLE);  // falls back to white
    }
}

void Renderer_SetSSAOQuality(uint32_t quality) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_ssao.setQuality(quality);
}

// OPENGIRL_GPU_SKIN_SPLIT: runtime toggle for the updateJointSSBO FILL path. NOTE:
// the pipeline spec constant is baked at init from env and cannot follow a runtime
// flip, so Haskell calls this ONCE at init with the same env-derived value to keep
// the fill in lockstep with the spec constant. Do not flip it mid-run.
void Renderer_SetGpuSkinSplit(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_gpuSkinSplit = enabled;
}

uint32_t Renderer_CreateParticleSource(const ParticleSourceParams& params) {
    if (!gEngine) return 0xFFFFFFFF;
    callerMutationBarrier();
    return gEngine->particles().createSource(params);
}

void Renderer_UpdateParticleSource(uint32_t handle, const ParticleSourceParams& params) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->particles().updateSource(handle, params);
}

void Renderer_DestroyParticleSource(uint32_t handle) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->particles().destroySource(handle);
}

uint32_t Renderer_GetActiveParticleCount() {
    if (!gEngine) return 0;
    return gEngine->particles().getActiveParticleCount();
}

uint32_t Renderer_GetParticleSourceCount() {
    if (!gEngine) return 0;
    return gEngine->particles().getSourceCount();
}

// Bind the shared cloud sprite texture into the particle system's set-2 sampler.
// Resolves a TextureHandle (uploaded under a synthetic UUID by Haskell) to its
// engine VkImageView + the default sampler. Returns false until the texture is
// GPU-resident, so the Haskell caller retries until it returns true.
bool Renderer_SetCloudParticleTexture(TextureHandle handle) {
    if (!gEngine || handle == INVALID_TEXTURE) return false;
    callerMutationBarrier();
    auto& rm = gEngine->getResources();
    VkImageView view = rm.resolveTextureView(handle, VK_NULL_HANDLE);
    if (view == VK_NULL_HANDLE) return false;       // not resident yet — caller retries
    gEngine->particles().setCloudTexture(view, rm.defaultSampler());
    // 2026-06-09 cloud-sprite fix: the particle set-2 sampler caches this raw
    // view, and nothing ever stamps the sprite visible -> the LRU evicted it
    // under pressure -> dangling view -> pool reuse -> random textures cycling
    // on the cloud placeholders. Pin it for the session.
    getTextureManager().pinTextureByHandle(handle);
    return true;
}

// Reconcile the held-avatar set into stable per-UUID cloud particle sources. uuids is
// count*16 raw bytes; positions is count*3 floats (avatar world XYZ). See
// VulkanEngine::syncCloudParticleSources for the create/reposition/destroy diff.
void Renderer_SyncCloudParticleSources(const uint8_t* uuids, const float* positions, uint32_t count) {
    if (!gEngine) return;
    if (count > 0 && (uuids == nullptr || positions == nullptr)) return;
    callerMutationBarrier();
    gEngine->syncCloudParticleSources(uuids, positions, count);
    static std::vector<uint8_t> acceptedClouds;
    gEngine->snapshotCloudParticleUuids(acceptedClouds);
    engine_avatar_wait_clouds(acceptedClouds.data(), static_cast<uint32_t>(acceptedClouds.size() / 16));
}

uint32_t Renderer_CreatePortal(float x, float y, float z, float dx, float dy, float dz) {
    if (!gEngine) return 0xFFFFFFFF;
    callerMutationBarrier();
    // Portal API: (x,y,z, radius, r,g,b) — map positional args
    return gEngine->_portalEffect.createPortal(x, y, z, dx, dy, dz, 1.0f);
}

void Renderer_UpdatePortal(uint32_t id, float deltaTime) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_portalEffect.updatePortal(id, deltaTime);
}

void Renderer_DestroyPortal(uint32_t id) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_portalEffect.destroyPortal(id);
}

uint32_t Renderer_GetPortalState(uint32_t id) {
    if (!gEngine) return 0;
    return static_cast<uint32_t>(gEngine->_portalEffect.getPortalState(id));
}

bool Renderer_RTSupported() {
    if (!gEngine) return false;
    return gEngine->_rtAccel.isSupported();
}

void Renderer_SetRTShadowsEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    if (enabled && !gEngine->_rtShadows.isEnabled()) {
        gEngine->_rtShadows.init(&gEngine->_ctx, &gEngine->_rtAccel,
                                  gEngine->_swapchain.renderExtent().width,
                                  gEngine->_swapchain.renderExtent().height);
    }
    gEngine->_rtShadows.setQuality(enabled ? RTShadowQuality::Medium : RTShadowQuality::Off);
}

void Renderer_SetRTReflectionsEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    if (enabled && !gEngine->_rtReflections.isEnabled()) {
        gEngine->_rtReflections.init(&gEngine->_ctx, &gEngine->_rtAccel,
                                      gEngine->_swapchain.renderExtent().width,
                                      gEngine->_swapchain.renderExtent().height);
    }
    gEngine->_rtReflections.setQuality(enabled ? RTReflectionQuality::Medium : RTReflectionQuality::Off);
}

void Renderer_SetRTShadowQuality(uint32_t quality) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_rtShadows.setQuality(static_cast<RTShadowQuality>(quality));
}

void Renderer_SetRTReflectionQuality(uint32_t quality) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_rtReflections.setQuality(static_cast<RTReflectionQuality>(quality));
}

void Renderer_SetUpscaleEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_upscale.setEnabled(enabled);
}

void Renderer_SetUpscaleSharpness(float sharpness) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->_upscale.setSharpness(sharpness);
}

// ======================================================================
// Engine Scene Graph
// ======================================================================

bool Renderer_SceneAdd(uint32_t objectId, const DrawCommand* cmd) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().add(objectId, cmd);
}

bool Renderer_SceneAddMulti(uint32_t objectId, const DrawCommand* cmds, uint32_t count) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addMulti(objectId, cmds, count);
}

bool Renderer_SceneAddMultiWithHash(uint32_t objectId, const DrawCommand* cmds,
                                    uint32_t count, uint32_t hoverHash) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addMultiWithHash(objectId, cmds, count, hoverHash);
}

void Renderer_SceneUpdateTransform(uint32_t objectId, const float modelMatrix[16]) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().updateTransform(objectId, modelMatrix);
}

bool Renderer_SceneGetObjectTransform(uint32_t objectId, float modelMatrixOut[16]) {
    if (!gEngine) return false;
    return gEngine->sceneGraph().getObjectTransform(objectId, modelMatrixOut);
}

void Renderer_SceneUpdateTransformsBatch(const uint32_t* objectIds,
                                         const float* matrices, uint32_t count) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().updateTransformsBatch(objectIds, matrices, count);
}

uint32_t Renderer_SceneUpdateTransformsFromLookupIfChanged(
    const uint32_t* objectIds, uint32_t count, RendererSceneTransformLookup lookup,
    uint32_t* missingOut, uint32_t* committedDirectOut, uint32_t* deferredOut) {
    if (missingOut) *missingOut = 0;
    if (committedDirectOut) *committedDirectOut = 0;
    if (deferredOut) *deferredOut = 0;
    if (!gEngine) return 0;
    callerMutationBarrier();
    return gEngine->sceneGraph().updateTransformsFromLookupIfChanged(
        objectIds, count, lookup, missingOut, committedDirectOut, deferredOut);
}

void Renderer_SceneUpdateMaterial(uint32_t objectId, uint32_t faceIndex, MaterialHandle material) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().updateMaterial(objectId, faceIndex, material);
}

void Renderer_SceneRemove(uint32_t objectId) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().remove(objectId);
}

// [NRDRIFT] retained-set drift oracle probes — read-only, no graph mutation.
int Renderer_SceneNrdriftCompare(uint32_t objectId, const DrawCommand* cmds,
                                 uint32_t count, uint32_t hoverHash,
                                 NrdriftFieldInfo* outField) {
    if (!gEngine) return 1;  // no engine => treat as absent (harmless; oracle prints)
    return gEngine->sceneGraph().nrdriftCompare(objectId, cmds, count, hoverHash, outField);
}

uint32_t Renderer_SceneSnapshotObjectIds(uint32_t* outIds, uint8_t* outEngineOwned,
                                         uint32_t cap) {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().snapshotObjectIds(outIds, outEngineOwned, cap);
}

uint32_t Renderer_SceneSnapshotCommittedObjectIds(uint32_t* outIds, uint32_t cap) {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().snapshotCommittedObjectIds(outIds, cap);
}

/* [MOVEFIX lane M 10-08] internal (not a DLL export): draw_builder's static ladder selector drains the moved-object
 * queue at the head of the production retain build. Render thread (the scene graph's own). */
uint32_t renderer_scene_drain_sel_moved(uint32_t (*apply)(uint32_t, uint32_t, const float[3], void*), void* user) {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().drainSelMoved(apply, user);
}
// [MB5 MVFAST K1 / CERTFIX, lane M 10-09; THROWAWAY DIAG] internal, not exported: the queue pointer check, and whether an
// object id is in the scene graph now (the census's pb).
void renderer_scene_certv_selq_check(uint64_t out[3]) {
    out[0] = out[1] = out[2] = 0;
    if (gEngine) gEngine->sceneGraph().certvSelQCheck(out);
}
bool renderer_scene_has_object(uint32_t objectId) {
    return gEngine && gEngine->sceneGraph().hasObject(objectId);
}

// [MB5 CERTV B, lane M 10-08; THROWAWAY DIAG] the census CERTV line's scene-graph fields (draw_builder.cpp). Internal: not exported.
int renderer_scene_certv_probe(uint32_t objectId, const float cwc[3], const float swc[3], char* buf, int cap) {
    if (!gEngine || !buf || cap <= 0) return 0;
    return gEngine->sceneGraph().certvProbe(objectId, cwc, swc, buf, cap);
}

void Renderer_ForEachDrawnMaterial(void (*fn)(void* ctx, MaterialHandle m), void* ctx) {
    if (gEngine && fn) gEngine->forEachDrawnMaterial(fn, ctx);
}

uint32_t Renderer_CountDeadDrawnMaterials(uint32_t* looked, MaterialHandle* firstDead) {
    struct Count { ResourceManager* rm; uint32_t looked, dead; MaterialHandle first; };
    Count c{ gEngine ? &gEngine->getResources() : nullptr, 0, 0, INVALID_MATERIAL };
    if (gEngine) gEngine->forEachDrawnMaterial([](void* p, MaterialHandle m) {
        Count& n = *static_cast<Count*>(p);
        if (m == INVALID_MATERIAL) return;   // shadow-only and depth-only draws carry none
        ++n.looked;
        if (n.rm->getMaterial(m)) return;
        if (!n.dead++) n.first = m;
    }, &c);
    if (looked) *looked = c.looked;
    if (firstDead) *firstDead = c.first;
    return c.dead;
}

uint32_t Renderer_SceneCensusCommitted(int transparent, const DrawCommand** outCmds,
                                       const uint32_t** outLids) {
    *outCmds = nullptr; *outLids = nullptr;
    if (!gEngine) return 0;
    const SceneGraph& sg = gEngine->sceneGraph();
    const std::vector<DrawCommand>& c = transparent ? sg.committedTransparent() : sg.committedOpaque();
    const std::vector<uint32_t>& l = transparent ? sg.committedTransparentLids() : sg.committedOpaqueLids();
    if (c.size() != l.size()) return 0;   /* parallel arrays out of step: refuse, never guess */
    *outCmds = c.data(); *outLids = l.data();
    return (uint32_t)c.size();
}

bool Renderer_SceneCompareCommittedObjectTransform(
    uint32_t objectId, const float expected[16], float firstActualOut[16],
    uint32_t* facesOut, uint32_t* mismatchedFacesOut, float* maxAbsOut) {
    if (!gEngine) return false;
    return gEngine->sceneGraph().compareCommittedObjectTransform(
        objectId, expected, firstActualOut, facesOut, mismatchedFacesOut, maxAbsOut);
}

/* ADD-TO-GRAPH CHANGE-GUARD invalidation hooks (2026-07-02, draw_builder.cpp).
 * Every committed-skinned-record erase path below must drop the guard's
 * signature entries, or an unchanged signature would skip the re-add forever. */
extern "C" void engine_drawbuilder_skinadd_invalidate_all(void);
extern "C" void engine_drawbuilder_skinadd_invalidate_avatar(uint32_t avatarLID);
// FB1S M-5: record a just-retired skinned buffer handle so the next splice drops any
// pending record naming it (hazard H-B). Defined in draw_builder.cpp.
extern "C" void engine_drawbuilder_note_retired_buffers(uint64_t oldVb, uint64_t oldIb);
extern "C" void engine_drawbuilder_skinadd_invalidate_range(uint32_t avatarLID,
                                                            uint32_t meshIdBase,
                                                            uint32_t count);

void Renderer_SceneClear() {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().clear();
    engine_drawbuilder_skinadd_invalidate_all();
}

bool Renderer_SceneAddSkinned(uint32_t avatarId, uint32_t meshId, const SkinnedDrawCommand* cmd) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addSkinned(avatarId, meshId, cmd);
}

void Renderer_SceneUpdateSkinnedTransform(uint32_t avatarId, const float modelMatrix[16]) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().updateSkinnedTransform(avatarId, modelMatrix);
}

uint32_t Renderer_SceneUpdateSkinnedTransformsIfChanged(const uint32_t* avatarIds, const float* modelMatrices,
                                                        uint32_t n) {
    if (!gEngine || !avatarIds || !modelMatrices || n == 0) return 0;
    callerMutationBarrier();
    uint32_t changed = 0;
    for (uint32_t i = 0; i < n; ++i)
        if (gEngine->sceneGraph().updateSkinnedTransformIfChanged(avatarIds[i], modelMatrices + (size_t)i * 16))
            ++changed;
    return changed;
}

void Renderer_SceneUpdateSkinnedMeshTransform(uint32_t avatarId, uint32_t meshId, const float modelMatrix[16]) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().updateSkinnedMeshTransform(avatarId, meshId, modelMatrix);
}

void Renderer_SceneUpdateJoints(uint32_t avatarId, const float* jointMatrices, uint32_t jointCount) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().updateJoints(avatarId, jointMatrices, jointCount);
}

void Renderer_SceneRemoveSkinned(uint32_t avatarId) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().removeSkinned(avatarId);
    engine_drawbuilder_skinadd_invalidate_avatar(avatarId);
}

void Renderer_SceneRemoveSkinnedMeshRange(uint32_t avatarId, uint32_t meshIdBase, uint32_t count) {
    if (!gEngine) return;
    callerMutationBarrier();
    gEngine->sceneGraph().removeSkinnedMeshRange(avatarId, meshIdBase, count);
    engine_drawbuilder_skinadd_invalidate_range(avatarId, meshIdBase, count);
}

// Stage-4 freed-buffer FIX (2026-06-21). Remove every committed SkinnedMesh still naming
// a just-retired buffer handle (old_vb / old_ib), filling outAvatars with up to maxAvatars
// of the touched avatar ids and returning the number of records erased. Called from the
// mesh_cache.cpp retire chokepoints (LOD swap + warm release) the same frame the old GPU
// buffers are FIF-queued for destroy. extern "C" so mesh_cache.cpp's forward decl links
// without name mangling (and so it can be exported via renderer_c_api.h's extern "C" block).
extern "C" uint32_t engine_scene_remove_skinned_by_buffer(BufferHandle_C old_vb,
                                                          BufferHandle_C old_ib,
                                                          uint32_t* outAvatars,
                                                          uint32_t maxAvatars) {
    if (!gEngine) return 0;
    callerMutationBarrier();
    std::vector<uint32_t> touched;
    uint32_t erased = gEngine->sceneGraph().removeSkinnedByBuffer(old_vb, old_ib, &touched);
    /* CHANGE-GUARD: records were erased by handle — drop the touched avatars'
     * signature entries (demote/re-promote reuses handle VALUES, so a signature
     * false-match here would leave those avatars invisible forever). */
    for (uint32_t av : touched) engine_drawbuilder_skinadd_invalidate_avatar(av);
    /* ★ FB1S M-5 (hazard H-B). Under the lag-1 pipeline a record built at frame N-1 can be
     * added at frame N AFTER its buffer was retired here — the G2 re-mint invariant ("any
     * re-mint marks the avatar dirty => it rebuilds") detects one frame too late. Record the
     * handle; the splice drops any pending record naming it. Deliberately the SAME chokepoint
     * as the add-guard invalidation above, so a retire path cannot be missed here without
     * also being missed there — one site, two consumers. */
    engine_drawbuilder_note_retired_buffers((uint64_t)old_vb, (uint64_t)old_ib);
    if (outAvatars && maxAvatars > 0) {
        const uint32_t n = (static_cast<uint32_t>(touched.size()) < maxAvatars)
                         ? static_cast<uint32_t>(touched.size()) : maxAvatars;
        for (uint32_t i = 0; i < n; ++i) outAvatars[i] = touched[i];
    }
    return erased;
}

// Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling of the skinned remove above.
// Erase every committed non-rigged object still naming a just-retired buffer handle, copying
// the touched object LIDs into outLids and returning the number of objects erased. Called from
// the mesh_cache.cpp generic-release chokepoints (warm-release + tier-finalize + TP-finalize —
// NOT the rigged-only LOD swap). extern "C" so mesh_cache.cpp's forward decl links without
// name mangling. Mirrors engine_scene_remove_skinned_by_buffer.
extern "C" uint32_t engine_scene_remove_nonrigged_by_buffer(BufferHandle_C old_vb,
                                                            BufferHandle_C old_ib,
                                                            uint32_t* outLids,
                                                            uint32_t maxLids) {
    if (!gEngine) return 0;
    callerMutationBarrier();
    std::vector<uint32_t> touched;
    uint32_t erased = gEngine->sceneGraph().removeNonRiggedByBuffer(old_vb, old_ib, &touched);
    if (outLids && maxLids > 0) {
        const uint32_t n = (static_cast<uint32_t>(touched.size()) < maxLids)
                         ? static_cast<uint32_t>(touched.size()) : maxLids;
        for (uint32_t i = 0; i < n; ++i) outLids[i] = touched[i];
    }
    return erased;
}

void Renderer_SceneSetEnabled(bool enabled) {
    if (!gEngine) return;
    callerMutationBarrier();
    bool wasActive = gEngine->sceneGraph().isActive();
    gEngine->sceneGraph().setActive(enabled);
    if (wasActive && !enabled) {
        // Transition active→inactive: clear scene draws to prevent duplicates.
        // clearDrawLists() already ran (truncated, preserving scene data).
        // submitDraws() will append fresh data — must start from empty.
        gEngine->clearSceneDraws();
    }
}

bool Renderer_SceneIsEnabled() {
    if (!gEngine) return false;
    return gEngine->sceneGraph().isActive();
}

uint32_t Renderer_SceneGetObjectCount() {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().objectCount();
}

uint32_t Renderer_SceneGetSkinnedCount() {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().skinnedCount();
}

// A3 retain verification: is the skinned committed list dirty (will rebuild next
// commit)? Read after the per-frame skinned add to confirm retention.
uint8_t Renderer_SceneSkinnedDirty() {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().isSkinnedDirty() ? 1u : 0u;
}

// A3 retain verification: count of committed skinned draws (opaque + transparent).
uint32_t Renderer_SceneCommittedSkinnedCount() {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().committedSkinnedCount();
}

uint32_t Renderer_SceneSnapshotCommittedSkinnedBodyAvatarIds(uint32_t* out, uint32_t cap) {
    if (!gEngine) return 0;
    callerMutationBarrier();
    return gEngine->sceneGraph().snapshotCommittedSkinnedBodyAvatarIds(out, cap);
}

uint32_t Renderer_SceneSnapshotCommittedSkinnedAvatarIds(uint32_t* out,
                                                         uint32_t cap) {
    if (!gEngine) return 0;
    callerMutationBarrier();
    return gEngine->sceneGraph().snapshotCommittedSkinnedAvatarIds(out, cap);
}

uint32_t Renderer_SceneSnapshotCommittedSkinnedHighlightAvatarIds(
        uint32_t* out, uint32_t cap) {
    if (!gEngine) return 0;
    return gEngine->sceneGraph().snapshotCommittedSkinnedHighlightAvatarIds(out, cap);
}

// Dirty-set Stage 4 (eviction delta) freed-buffer oracle: walk ALL FOUR committed draw
// lists (opaque / transparent / skinnedOpaque / skinnedTransparent) and count every
// vertex/index BufferHandle that no longer names a live pool slot (i.e. the buffer was
// freed but a committed draw still references it = a latent device-lost). INVALID_BUFFER
// (0) is skipped (an intentionally-absent slot, not a stale handle). On the first stale
// handle found, *firstBadIdxOut = the list-local draw index and *badLaneOut = the lane
// (0=opaque, 1=transparent, 2=skinnedOpaque, 3=skinnedTransparent). Returns the TOTAL
// stale-handle count across all lists. Read AFTER the engine commit + destroy-drain
// (i.e. after rendererEndFrame): a green result proves the committed lists never outlive
// their buffers across the FIF horizon. Render-thread only.
uint32_t Renderer_CommittedHandlesValidate(uint32_t* firstBadIdxOut, uint32_t* badLaneOut) {
    if (firstBadIdxOut) *firstBadIdxOut = 0xFFFFFFFFu;
    if (badLaneOut)     *badLaneOut     = 0xFFFFFFFFu;
    if (!gEngine) return 0;
    auto& sg  = gEngine->sceneGraph();
    auto& res = gEngine->getResources();
    uint32_t bad = 0;
    auto check = [&](BufferHandle h, uint32_t idx, uint32_t lane) {
        if (h == INVALID_BUFFER) return;
        if (!res.isBufferHandleValid(h)) {
            if (bad == 0u) {
                if (firstBadIdxOut) *firstBadIdxOut = idx;
                if (badLaneOut)     *badLaneOut     = lane;
            }
            ++bad;
        }
    };
    {
        const auto& list = sg.committedOpaque();
        for (uint32_t i = 0; i < list.size(); ++i) {
            check(list[i].vertexBuffer, i, 0u);
            check(list[i].indexBuffer,  i, 0u);
        }
    }
    {
        const auto& list = sg.committedTransparent();
        for (uint32_t i = 0; i < list.size(); ++i) {
            check(list[i].vertexBuffer, i, 1u);
            check(list[i].indexBuffer,  i, 1u);
        }
    }
    {
        const auto& list = sg.committedSkinnedOpaque();
        for (uint32_t i = 0; i < list.size(); ++i) {
            check(list[i].vertexBuffer, i, 2u);
            check(list[i].indexBuffer,  i, 2u);
        }
    }
    {
        const auto& list = sg.committedSkinnedTransparent();
        for (uint32_t i = 0; i < list.size(); ++i) {
            check(list[i].vertexBuffer, i, 3u);
            check(list[i].indexBuffer,  i, 3u);
        }
    }
    return bad;
}

bool Renderer_SceneAddSkinnedWithPalette(uint32_t avatarId, uint32_t meshId,
                                          const SkinnedDrawCommand* cmd, uint32_t paletteId) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addSkinnedWithPalette(avatarId, meshId, cmd, paletteId);
}

bool Renderer_SceneAddSkinnedWithPaletteHash(uint32_t avatarId, uint32_t meshId,
                                              const SkinnedDrawCommand* cmd,
                                              uint32_t paletteId, uint32_t hoverHash) {
    if (!gEngine) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addSkinnedWithPalette(avatarId, meshId, cmd, paletteId, hoverHash);
}

bool Renderer_SceneAddSkinnedWithPaletteHashObject(uint32_t avatarId, uint32_t meshId,
                                                    const SkinnedDrawCommand* cmd,
                                                    uint32_t paletteId, uint32_t hoverHash,
                                                    uint32_t objectLocalId) {
    if (!gEngine || !cmd) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addSkinnedWithPalette(
        avatarId, meshId, cmd, paletteId, hoverHash, objectLocalId);
}

bool Renderer_SceneHasReadySkinnedRange(uint32_t avatarId, uint32_t meshIdBase,
                                        uint32_t meshIdCount, uint32_t expectedDrawCount,
                                        uint32_t attributionId,
                                        uint64_t excludedMaterial) {
    if (!gEngine) return false;
    return gEngine->sceneGraph().hasReadySkinnedRange(
        avatarId, meshIdBase, meshIdCount, expectedDrawCount, attributionId,
        excludedMaterial,
        &gEngine->paletteManager());
}

bool Renderer_SceneAddSkinnedHighlightWithPaletteHashObject(
        uint32_t avatarId, uint32_t meshId, const SkinnedDrawCommand* cmd,
        uint32_t paletteId, uint32_t hoverHash, uint32_t objectLocalId) {
    if (!gEngine || !cmd) return false;
    callerMutationBarrier();
    return gEngine->sceneGraph().addSkinnedWithPalette(
        avatarId, meshId, cmd, paletteId, hoverHash, objectLocalId,
        /*diagnosticHighlight=*/true);
}

void Renderer_SceneSetSkinnedHighlightBias(const float bias[3]) {
    if (!gEngine || !bias) return;
    callerMutationBarrier();
    gEngine->sceneGraph().setSkinnedHighlightBias(bias);
}

// ======================================================================
// Palette Manager
// ======================================================================

uint32_t Renderer_PaletteRegister(const float* joints, uint32_t jointCount) {
    if (!gEngine) return 0;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    return gEngine->paletteManager().registerPalette(joints, jointCount);
}

bool Renderer_PaletteStructurallyReady(uint32_t paletteId) {
    if (!gEngine || paletteId == 0) return false;
    return gEngine->paletteManager().getPalettePtr(paletteId) != nullptr
        && gEngine->paletteManager().getJointCount(paletteId) > 0;
}

void Renderer_PaletteUpdate(uint32_t paletteId, const float* joints, uint32_t jointCount) {
    if (!gEngine) return;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    gEngine->paletteManager().updatePalette(paletteId, joints, jointCount);
    // OPENGIRL_PAL_SPARSE_PUSH: mark the whole palette dirty so the persistent
    // joint-SSBO slot re-uploads on its next draw (no-op when sparse mode is off).
    gEngine->markPaletteDirty(paletteId, 0, jointCount);
    gEngine->notePaletteHeapWritten(paletteId, 0, jointCount);   // S1a oracle: heap fresh this frame
}

void Renderer_PaletteUpdateRange(uint32_t paletteId, const float* joints,
                                 uint32_t firstJoint, uint32_t count) {
    if (!gEngine) return;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    gEngine->paletteManager().updatePaletteRange(paletteId, joints, firstJoint, count);
    gEngine->markPaletteDirty(paletteId, firstJoint, count);
    gEngine->notePaletteHeapWritten(paletteId, firstJoint, count);   // S1a oracle: heap fresh this frame
}

// S1a: register a ROW-MAJOR worldMats source for a palette's SSBO staging slot.
// The engine DEEP-COPIES [firstJoint,count) of `worldMats` into engine-owned
// storage at record time (general UAF fix 2026-07-16 — the caller's ptr is not
// retained past this call, so no free path can leave a dangling gather source),
// then transposes the owned copy→col-major into staging at fill time
// (updateJointSSBO), replacing the Haskell transpose bake + the heap memcpy. The
// slot key is the palette's stable data ptr (== dc.jointMatrices at commit). Marks
// [firstJoint,count) dirty so the resident slot re-uploads that range.
void Renderer_PaletteUpdateGather(uint32_t paletteId, const float* worldMatsRowMajor,
                                  uint32_t firstJoint, uint32_t count) {
    if (!gEngine) return;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    const float* slotKey = gEngine->paletteManager().getPalettePtr(paletteId);
    if (!slotKey || !worldMatsRowMajor) return;
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B5 joint-matrix dump: dev flavor only (owner ruling 2026-11-10)
    // [ANIMDUMP] Backwards-head diagnosis 2026-08-21. The commit-time
    // jointMatrices buffer is restW and provably static (359 commits, delta 0),
    // so the POSE lives here — these are the animated world matrices. Dumps
    // [firstJoint,count) for palette ids named in OPENGIRL_ANIMDUMP_PALS.
    // Diagnostic scaffolding: default-OFF, delete when the bug is closed.
    {
        static const char* dumpPath = og_getenv("OPENGIRL_ANIMDUMP_OUT");
        static const char* dumpPals = og_getenv("OPENGIRL_ANIMDUMP_PALS");
        if (dumpPath && dumpPals) {
            char key[24];
            std::snprintf(key, sizeof(key), "%u", paletteId);
            // comma-delimited exact match so "3" does not match "32"
            char pat[26];
            std::snprintf(pat, sizeof(pat), ",%s,", key);
            char hay[512];
            std::snprintf(hay, sizeof(hay), ",%s,", dumpPals);
            if (std::strstr(hay, pat)) {
                static FILE* af = std::fopen(dumpPath, "w");
                if (af) {
                    for (uint32_t j = 0; j < count; ++j) {
                        std::fprintf(af, "WM pal=%u j=%u", paletteId, firstJoint + j);
                        for (int k = 0; k < 16; ++k)
                            std::fprintf(af, " %.6f", worldMatsRowMajor[j * 16 + k]);
                        std::fprintf(af, "\n");
                    }
                    std::fflush(af);
                }
            }
        }
    }
#endif  // BG_DEV_TOOLS
    gEngine->setPaletteGatherSrc(slotKey, worldMatsRowMajor, firstJoint, count);
    gEngine->markPaletteDirty(paletteId, firstJoint, count);
}

// S1a: erase a palette's gather source on avatar departure / appearance-
// invalidation. Since the 2026-07-16 general fix the stored source is an
// engine-owned deep copy, so a missed clear can no longer read freed memory —
// this is now aliasing hygiene (a reused slot ptr must not resurrect the old
// avatar's matrices) + frees the owned copy. Keyed by the palette's
// still-valid slot ptr (the PaletteManager slot is never individually freed).
void Renderer_PaletteGatherClear(uint32_t paletteId) {
    if (!gEngine) return;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    const float* slotKey = gEngine->paletteManager().getPalettePtr(paletteId);
    if (slotKey) gEngine->clearPaletteGatherSrc(slotKey);
    // S2g-ES.3a (red-team F2): every per-avatar gather-free site (departure / appearance-
    // invalidation) also drops the echo cache entry so a reused pid can't re-dispatch the
    // OLD avatar's cached inputs. Engine-side hook => no Haskell change at the free sites.
    S2G_Prod_EchoClearPalette(paletteId);
}

// S2g-ES.2: engine-side fed-set + slot resolution (thin gEngine wrappers so s2g_prod
// stays out of the VulkanEngine internals; the fed-set is keyed by the stable slot
// ptr, resolved here from the palette id).
void Renderer_S2gMarkFedPalette(uint32_t paletteId) {
    if (!gEngine) return;
    gEngine->markS2gFedPalette(paletteId);
}
void Renderer_S2gMarkFedPaletteForBody(uint32_t paletteId) {
    if (gEngine) gEngine->markS2gFedPaletteForBody(paletteId);
}

bool Renderer_PaletteAuthSlot(uint32_t paletteId, uint32_t* outJointOffset) {
    if (!gEngine || !outJointOffset) return false;
    return gEngine->paletteAuthSlot(paletteId, outJointOffset);
}

bool Renderer_S2gAuthUsable() {
    return gEngine && gEngine->s2gAuthUsable();
}

void Renderer_S2gFedMarksClear() {
    if (!gEngine) return;
    gEngine->clearS2gFedPalettes();
}

// S2g-ES.3c restW hygiene (design item 6). Inert thin wrapper — the engine-internal echo
// blob-miss path already reaches g_forceFullNext directly; this exists so a future Haskell
// hook can force a one-shot full solve without any other plumbing. No FFI caller today.
void Renderer_S2gForceFullNext(uint32_t paletteId) {
    callerMutationBarrier();
    S2G_Prod_ForceFullNext(paletteId);
}

// [S2G-PET] witness watch set (report-only). Same caller-side discipline as ForceFullNext.
void Renderer_S2gPetWatch(const uint64_t* hiLo, uint32_t n) {
    callerMutationBarrier();
    S2G_Prod_PetWatchSet(hiLo, n);
}

void Renderer_PaletteClear() {
    if (!gEngine) return;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    gEngine->paletteManager().clear();
    // OPENGIRL_PAL_SPARSE_PUSH: the resident-slot map is keyed on entry.data ptrs
    // that clear() just freed — reset it (and the exhaustion latch) so a
    // re-registered palette reusing a freed address can't alias a stale slot.
    gEngine->resetPalettePool();
    // S1b (design _PALETTE_S1D_RECON line 715): TP is a mass departure — drop all
    // per-avatar appearance slots so no stale old-region slot survives into the
    // new region. The anim asset registry (S1c) persists across TP (region-
    // agnostic). This is the LIVE TP choke point (TeleportHandler.hs:379); byte-
    // inert today, hardens the S1e substrate. Render-thread only.
    Renderer_AvatarSlotClearAll();
    // S2g-ES.3a: TP is the echo choke point — drop ALL cached echo inputs so no old-region
    // pid re-dispatches a stale pose into a reused slot post-teleport.
    S2G_Prod_EchoClear();
}

uint32_t Renderer_PaletteCount() {
    if (!gEngine) return 0;
    callerMutationBarrier();
    std::lock_guard<std::recursive_mutex> lock(gEngine->paletteStateMutex());
    return gEngine->paletteManager().count();
}

// ---------------------------------------------------------------------------
// Descriptor Pool Telemetry (session-16 T1+FFI)
// ---------------------------------------------------------------------------

uint32_t Renderer_GetDescriptorSetCount() {
    if (!gEngine) return 0;
    return gEngine->getResources().getDescriptorSetCount();
}

uint32_t Renderer_GetDescriptorSetMax() {
    if (!gEngine) return 0;
    return gEngine->getResources().getDescriptorSetMax();
}

bool Renderer_TakeMaterialRoomAgain() {
    if (!gEngine) return false;
    return gEngine->getResources().takeMaterialRoomAgain();
}

void Renderer_MaterialPoolCounts(uint64_t out[4]) {
    out[0] = out[1] = out[2] = out[3] = 0;
    if (!gEngine) return;
    const ResourceManager& r = gEngine->getResources();
    out[0] = r.getMaterialCount();
    out[1] = r.getDescriptorSetCount();
    out[2] = r.getMaterialUniformPlaces();
    out[3] = r.getMaterialRefusedTotal();
}

bool Renderer_IsDescriptorPoolNearFull() {
    if (!gEngine) return false;
    return gEngine->getResources().isDescriptorPoolNearFull();
}

bool Renderer_IsDescriptorPoolFull() {
    if (!gEngine) return false;
    return gEngine->getResources().isDescriptorPoolFull();
}

// Session-36 Item 5: ImagePool state log for TP-disconnect leak verification.
void Renderer_LogImagePoolState(const char* label) {
    if (!gEngine) return;
    auto& rm = gEngine->getResources();
    uint32_t blocks = rm.getImagePoolBlockCount();
    uint32_t empty  = rm.getImagePoolEmptyBlockCount();
    float    mb     = rm.getImagePoolUsedMB();
    fprintf(stdout, "[ImagePool] %s blocks=%u usedMB=%.0f empty=%u\n",
            label ? label : "(null)", blocks, mb, empty);
    fflush(stdout);
}

// ---------------------------------------------------------------------------
// Material-Destroy Queue (session-17 Option E)
// ---------------------------------------------------------------------------

uint64_t Renderer_GetDescriptorSetCreatedTotal() {
    if (!gEngine) return 0;
    return gEngine->getResources().getDescriptorSetCreatedTotal();
}

uint64_t Renderer_GetDescriptorSetDestroyedTotal() {
    if (!gEngine) return 0;
    return gEngine->getResources().getDescriptorSetDestroyedTotal();
}

void Renderer_QueueMaterialDestroyBatch(const MaterialHandle* handles, uint32_t count) {
    if (!gEngine) return;
    gEngine->getResources().queueMaterialDestroyBatch(handles, count);
}

uint32_t Renderer_GetDescriptorDestroyFailureCount() {
    if (!gEngine) return 0;
    return gEngine->getResources().getDescriptorDestroyFailureCount();
}

// Session-42 TAM Warm-tier S3.5: tier-transition copy batch driver (forwarder).
// Render-thread-only callee; mesh_cache.cpp's drain function invokes this as
// part of per-frame demote/promote draining.
void Renderer_TierProcessTransitions(TierTransitionEntry_RAW* entries, uint32_t count) {
    if (!entries || count == 0) return;
    if (!gEngine) {
        // Sentinel contract (renderer_api.h): result is written on EVERY entry
        // handed in. Returning with the caller's -2 seed intact reads as "never
        // passed in" and mesh_cache front-requeues the batch forever.
        for (uint32_t i = 0; i < count; ++i) entries[i].result = -1;
        return;
    }
    callerMutationBarrier();
    gEngine->tierProcessTransitions(entries, count);
}

// [M1-PF lane M 10-03] The tier drain's own caller-mutation barrier, hoisted out of its first
// Renderer_TierProcessTransitions call so mesh_cache can keep the engine-thread JOIN out of the
// transition budget. The join was being charged as if it were transition cost (measured 0-19 ms on
// frames where the drain is the first mutation site, leaving one transition per pass). It uses the same
// site string as Renderer_TierProcessTransitions on purpose: the join happens at the same point of the
// frame for the same caller, so the [ENGTHR-BARRIER] first=/second= attribution and the I-2/I-3 slack
// and gap books are unchanged. The transition's own barrier then returns at once (job Free, same site,
// so no second-site report). Render-thread only, like its caller.
void Renderer_TierDrainJoin() {
    if (!gEngine) return;
    callerMutationBarrierAt("Renderer_TierProcessTransitions");
}

void Renderer_PrepareParticleSprites(uint32_t frameIndex) {
    if (!gEngine) return;
    gEngine->particles().prepareSprites(gEngine->getResources(), getTextureManager(), frameIndex);
}

extern "C" __declspec(dllexport) int32_t renderer_particle_wire_create_v1(const ParticleWireV1* p, uint64_t* h) {
    if (!p || !h) return PW_INVALID;
    uint32_t required=0; auto status=ParticleSystem::validateWire(*p,required);
    if(status!=PW_OK)return status; // WIND rejected before barrier/mutation
    if(!gEngine)return PW_NOT_INITIALIZED;
    callerMutationBarrier(); return gEngine->particles().createWire(p,h);
}
extern "C" __declspec(dllexport) int32_t renderer_particle_wire_destroy_v1(uint64_t h) {
    if(!gEngine)return PW_NOT_INITIALIZED;
    callerMutationBarrier(); return gEngine->particles().destroyWire(h);
}
extern "C" __declspec(dllexport) int32_t renderer_particle_wire_status_v1(uint64_t h) {
    if(!gEngine)return PW_NOT_INITIALIZED;
    callerMutationBarrier(); return gEngine->particles().wireStatus(h);
}

// [TEXANIM] animated material copies. The texanim leaf lock is never held across these calls.
bool Renderer_TexAnimReadBase(MaterialHandle base, TexAnimBaseInfo* out) {
 if(!gEngine || !out)return false;
 auto read=[&]() {
  auto* m=gEngine->getResources().getMaterial(base);
  if(!m)return false;
  for(int i=0;i<4;++i){out->uv[i]=m->params.uvTransform[i];out->khr[i]=m->params.uvTransformIsKHR[i];}
  out->pbr=m->params.isPBR;out->publishSerial=m->publishSerial;return true;
 };
 if(g_rendererParallelMode){std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);return read();}
 return read();
}
MaterialHandle Renderer_TexAnimCreateCopy(MaterialHandle base, const TextureTransform uv[4]) {
 if(!gEngine || !uv)return INVALID_MATERIAL;
 callerMutationBarrier();
 auto clone=[&]() {
  auto* m=gEngine->getResources().getMaterial(base);
  if(!m)return INVALID_MATERIAL;
  auto params=m->params;
  for(int i=0;i<4;++i)params.uvTransform[i]=uv[i];
  // [LEGACY-FACE-SIGN] the copy inherits the base's s (animated sign faces draw through copies); a later
  // Renderer_TexAnimRefreshCopy updateMaterial keeps the copy's own s.
  const auto copy=gEngine->createMaterial(params,m->legacyFaceSign);
  // A private per-face copy: the static reflection builder never selects it.
  if(auto* created=gEngine->getResources().getMaterial(copy)){
   created->staticReflectionSource=false;created->texanimCopy=true;
  }
  return copy;
 };
 if(g_rendererParallelMode){std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);return clone();}
 return clone();
}
bool Renderer_TexAnimRefreshCopy(MaterialHandle copy, MaterialHandle base, const TextureTransform uv[4]) {
 if(!gEngine || !uv)return false;
 auto& rm=gEngine->getResources();
 auto* m=rm.getMaterial(base);
 if(!m || !rm.getMaterial(copy))return false;
 auto params=m->params;
 for(int i=0;i<4;++i)params.uvTransform[i]=uv[i];
 rm.updateMaterial(copy,params);   // owner thread, slot retired: full publish of the new base look
 return true;
}
bool Renderer_TexAnimWriteUV(MaterialHandle copy, const TextureTransform uv[4]) {
 return gEngine && uv && gEngine->getResources().writeMaterialUvTransforms(copy,uv);
}
int Renderer_TexAnimCurrentSlot() { return gEngine ? gEngine->getResources().currentFrameSlot() : -1; }

// Bounded target-only CPU material observation; not GPU submission/readiness.
void Renderer_ObserveAtlasMaterial(MaterialHandle base,unsigned sample) {
 if(!gEngine)return;
 callerMutationBarrier();
 auto observe=[&]() {
  auto* m=gEngine->getResources().getMaterial(base);
  if(!m){printf("[ATLAS-INPUT1115] sample=%u handle=%llu exists=0\n",sample,(unsigned long long)base);return;}
  const auto& p=m->params;
  printf("[ATLAS-INPUT1115] sample=%u handle=%llu exists=1 pbr=%u supported=%u alpha=%u color=(%.9g,%.9g,%.9g,%.9g) tex=(%llu,%llu,%llu,%llu) emissive=(%.9g,%.9g,%.9g) uv=",sample,(unsigned long long)base,unsigned(p.isPBR),unsigned(textureAtlasMaterialSupported(p)),unsigned(p.alphaMode),p.baseColor[0],p.baseColor[1],p.baseColor[2],p.baseColor[3],(unsigned long long)p.albedoTexture,(unsigned long long)p.normalTexture,(unsigned long long)p.metallicRoughnessTexture,(unsigned long long)p.emissiveTexture,p.emissiveFactor[0],p.emissiveFactor[1],p.emissiveFactor[2]);
  for(const auto& t:p.uvTransform)printf("(%.9g,%.9g,%.9g,%.9g,%.9g)",t.offset[0],t.offset[1],t.scale[0],t.scale[1],t.rotation);
  printf("\n");
 };
 if(g_rendererParallelMode){std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);observe();}else observe();
}

TextureHandle Renderer_LookupNumericTexture(const uint8_t uuid[16]) {return getTextureManager().lookupNumericTexture(uuid);}
TextureHandle Renderer_PeekNumericTexture(const uint8_t uuid[16]) {return getTextureManager().peekNumericTexture(uuid);}
void Renderer_RequestNumericMaterialRoles(const MaterialParams& p) {
    // RICH2 MAT1: declare the material's colour uses first, so a UUID that is also
    // somebody's authored map keeps (or regains) its colour image and is paired.
    if(gEngine)for(auto h:{p.albedoTexture,p.emissiveTexture})if(h) {
        uint8_t id[16];
        if(gEngine->getResources().textureRoleUUID1176(h,id))
            getTextureManager().demandColourRole(id);
    }
    if(p.isPBR){getTextureManager().demandNumericMaterial(p);return;}
    if(!gEngine || !p.legacyAuthored || p.fullbright)return;
    // PIN_ENGINE/material publication: explicit authored numeric UUID demand.
    // Master's TextureManager remains unchanged and owns upload/redrive admission.
    const TextureHandle maps[]={p.normalTexture,
        legacySpecularContract(p)?p.metallicRoughnessTexture:INVALID_TEXTURE};
    for(auto h:maps)if(h) {
        uint8_t id[16];
        if(gEngine->getResources().textureRoleUUID1176(h,id))
            getTextureManager().demandNumericRole(id);
    }
}
int32_t Renderer_TextureRoleUpgradeDiscard(const uint8_t uuid[16],int32_t r,bool down) {return getTextureManager().roleUpgradeDiscard(uuid,r,down);}

void Renderer_DemandNumericTexture(const uint8_t uuid[16]) {getTextureManager().demandNumericRole(uuid);}
void Renderer_DemandWaveTexture(const uint8_t uuid[16]) {getTextureManager().demandNumericRole(uuid, true);}
