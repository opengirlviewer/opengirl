#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "legacy_specular_contract.h"
#include "log_mask.h"
#include "reflection_lifetime_trace.h"
#include "reflection_demand_store.h"
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#define vkDestroyImage jr::objectDestroyImage
#define vkDestroyImageView jr::objectDestroyView
#define vkCreateRenderPass jr::objectCreateRenderPass
#define vkDestroyRenderPass jr::objectDestroyRenderPass
#endif
#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/j7_clock.h"
#endif
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkCreateFramebuffer jr::objectCreateFramebuffer
#define JR_vkDestroyFramebuffer jr::objectDestroyFramebuffer
#define JR_vkCmdBeginRenderPass jr::objectBeginPass
#define JR_vkCmdEndRenderPass jr::objectEndPass
#else
#define JR_vkCreateFramebuffer vkCreateFramebuffer
#define JR_vkDestroyFramebuffer vkDestroyFramebuffer
#define JR_vkCmdBeginRenderPass vkCmdBeginRenderPass
#define JR_vkCmdEndRenderPass vkCmdEndRenderPass
#endif
#include "tests/material_oracle/joint_transform.h"
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "tel_phase.h"     // [TELPHASE R5b] periodic-gate de-clustering (ids 60-89)
#include "vk_engine.h"
#include "engthr_wait.h"   // [ENGTHR-WAIT] long-wait line (2026-12-13)
#include "ladder_pool.h"   /* [SELECTOR] set_present */
#include "skin_resolved_identity_memo.h"
// [SSBO-SPLIT] 2026-09-09: ssboUpdateMs (fence -> after the SSBO writes) is 6.7 ms/frame mean on BoxName
// (TestVenue 95-av) with no per-part column. Split it: 0 sync, 1 timestamps, 2 mesh-cache drains, 3 xform,
// 4 joint, 5 light, 6 ubo, 7 celestial. Means printed every 120 frames.
namespace {
// Diagnostic only: keep the visible terrain and all non-terrain casters unchanged.
const bool g_terrainShadowCasterDiagOff = [] {
    const char* e = og_getenv("OPENGIRL_DIAG_TERRAIN_CASTER_OFF");
    return e && e[0] == '1';
}();
std::atomic<bool> g_terrainCasterNearLogged{false};
std::atomic<bool> g_terrainCasterFarLogged{false};
double g_ssboSplitMs[8] = {0,0,0,0,0,0,0,0};
uint32_t g_ssboSplitN = 0;
double g_skFillMs[3] = {0,0,0};
// [SKLASTKEY] rung 15a: one-entry last-key memo in the skinned draw loop (see the loop).
const bool skLastKeyOn     = [] { const char* e = og_getenv("OPENGIRL_SKLASTKEY"); return !(e && e[0] == '0'); }();
const bool skLastKeyOracle = [] { const char* e = og_getenv("OPENGIRL_SKLASTKEY_ORACLE"); return e && e[0] == '1'; }();
const bool skLastKeyNegCtl = [] { const char* e = og_getenv("OPENGIRL_SKLASTKEY_NEGCTL"); return e && e[0] == '1'; }();
uint64_t skLkHitPal = 0, skLkHitIb = 0, skLkHitMat = 0, skLkHitBuf = 0, skLkMism = 0, skLkDraws = 0;
const bool g_skFillOn = [] { const char* e = og_getenv("OPENGIRL_SKFILL_SPLIT"); return e && e[0] == '1'; }();
// [SSB-MEMO] SSB-1b: per-draw inverse-bind row memo (see VulkanEngine::_ssbIbRows). Default ON;
// OPENGIRL_SSB_MEMO=0 = opt-out.
const bool ssbMemoOn     = [] { const char* e = og_getenv("OPENGIRL_SSB_MEMO"); return !(e && e[0] == '0'); }();
uint64_t ssbHit = 0, ssbFill = 0;                                    // per print window
uint64_t ssbDropCum = 0;                                             // cumulative
// [SSB-CHG] o1 change-driven opaque rows (see VulkanEngine::_ssbChgShadow). Default ON; OPENGIRL_SSB_CHG=0 = opt-out.
// Counters are per 120-frame print window, report-only. fail: 0 none, 1 stand-down, 2 mapped ptr, 3 len, 4 key.
const bool ssbChgOn = [] { const char* e = og_getenv("OPENGIRL_SSB_CHG"); return !(e && e[0] == '0'); }();
uint64_t ssbChgReplay = 0, ssbChgFill = 0, ssbChgDraws = 0, ssbChgPalRep = 0, ssbChgMatRep = 0, ssbChgPalShort = 0,
         ssbChgMatShort = 0, ssbChgIbHit = 0, ssbChgRgHit = 0, ssbChgRowsStored = 0, ssbChgGenBumps = 0,
         ssbChgInval = 0, ssbChgGrow = 0;
uint32_t ssbChgFirstFail = 0;
uint64_t ssbChgLastGen = 0;
inline double skNowMs() { LARGE_INTEGER c; QueryPerformanceCounter(&c); static const double k = [] { LARGE_INTEGER f; QueryPerformanceFrequency(&f); return 1000.0 / (double)f.QuadPart; }(); return (double)c.QuadPart * k; }
inline double ssboNowMs() { LARGE_INTEGER c, f; QueryPerformanceCounter(&c); QueryPerformanceFrequency(&f); return 1000.0 * (double)c.QuadPart / (double)f.QuadPart; }
}
#define SSBO_SPLIT(idx, call) do { const double _t0 = ssboNowMs(); call; g_ssboSplitMs[idx] += ssboNowMs() - _t0; } while (0)
// [RUNG 3b] per-face centroid lookup for the transparent sort (draw_builder.cpp).
extern "C" const float* dbLookupFaceCentroid(uint64_t ib, uint32_t firstIndex);
/* [CHG5 lane M 10-07, Envy C4 ruling (A)] perf.csv ladLaneDraws / ladSsboN: written once per frame here, read-and-reset by
 * engine_ladder_cost_frame (draw_builder.cpp). */
std::atomic<uint64_t> g_ladLaneDrawsFrame{0};
std::atomic<uint32_t> g_ladJointsUsedFrame{0};
#include "math_types.h"
#include "mesh_cache.h"  // Session-22 Variant B: mesh-buffer destroy queue frame hooks
#include "renderer_api.h" // Session-42 TAM Warm-tier S3.5: TierTransitionEntry_RAW struct
#include "scene_object_manager.h" // object-attribution side table: local ID -> UUID/assets
#include "vendor/stb/stb_image.h"  // Moon-texture arc (2026-07-05): stbi_load for moon.png
#include "distance_shadow_candidate.h"
#include "shadow_trigger.h" // V1-b/V1-e/[SHADOW-VP] pure decision logic (board 2026-08-10  4)
#include "submit_census.h"  // V1-f: aux vkQueueSubmit census
#include "txsplit.h"        // TXSPLIT: crTexCopyMs attribution instrument (2026-08-19, FREE)
#include "chunkasync.h"     // CHUNKASYNC: async chunk-upload flag (rung 2b, 2026-08-19)
#include "vram_scale.h"     // VRAM auto-scale: detect the card, derive the budgets

#include <windows.h>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include <algorithm>
#include <thread>
#include <mutex>
#include <condition_variable>
#include <atomic>
#include <cassert>
#include <chrono>
#include <functional>
#include <numeric>
#include <type_traits>
#include <filesystem>
#include <map>
#include <set>
#include <unordered_set> // [SKMERGE-XMAT-DIAG] distinct-tuple prospect counting
#include "renderdoc_app.h"  // in-app capture trigger (OPENGIRL_RDCAPTURE_FRAME) — THROWAWAY diag
#include "thread_ledger.h"  // directive ③ per-thread throughput ledger (default-ON, mod-N print)
#include "job_system.h"     // L0: job_budget_publish() — the one-line [JOBSYS] sizing budget
#include "hang_watchdog.h"  // hotfix C: engine-side hang watchdog (default-ON, 15 s)
#include "tam_bc7_cache.h"  // bounded drain/join before ledger + renderer teardown
#include "blink_catcher.h"  // BLINK-CATCHER: rolling low-res frame ring + F12 dump (default-ON)
#include "gpu_forensics.h"  // TDR-HUNT: GPU checkpoints + VA bind/unbind ring
#include "p0_probe.h"       // morphism-P0 [P0-DISPATCH] eval+solve headroom probe (opt-in)
#include "s2g_shadow.h"     // morphism-P2 [S2G-SHADOW] GPU eval+solve shadow (opt-in)
#include "s2g_prod.h"       // [S2G-ES v1] production batched eval+solve (shadow-first)
#include "ladder_gpu.h"     // [lane M GI2] the ladder builder's private queue -> engine_publish

#include "tests/material_oracle/joint_recorder_vulkan.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkBeginCommandBuffer jr::vkBegin
#define vkEndCommandBuffer jr::vkEnd
#define vkCmdExecuteCommands jr::vkExecute
#define vkCmdBindDescriptorSets jr::vkBind
#define vkCmdBindPipeline jr::vkPipeline
#define vkCmdBindVertexBuffers jr::vkVertex
#define vkCmdBindIndexBuffer jr::vkIndex
#define vkCmdDrawIndexed jr::vkDraw
#define vkCmdDrawIndexedIndirect jr::vkIndirect
#define vkQueuePresentKHR jr::present
#include "tests/material_oracle/joint_inputs.h"
static_assert(sizeof(SceneUBOData)==832 && sizeof(LightBufferData)==12304,"joint input layouts");
#define vkCmdSetViewport jr::inputViewport
#define vkCmdSetScissor jr::inputScissor
#define vkCmdDraw jr::inputDraw
#endif

// Diagnostic file logging: set to 1 for debugging, 0 for clean perf measurements
#define DIAG_ENABLED 0

namespace {
thread_local bool g_isEngineFrameThread = false;
// [ATM-HOIST] defined beside updateSceneUBO; the HUD UBO write (earlier in this file) uses them too.
float atmHoistFill(SceneUBOData& ubo, const float* light0Dir);
void atmHoistCensus(const char* source, const SceneUBOData& ubo, float cosChiSun, uint64_t& writes);
// FB1S: the body-side skinned build + its stats/oracle ticks (draw_builder.cpp).
extern "C" double engine_skinned_body_build_tick(void);
extern "C" void engine_skinned_body_print_stats(unsigned long long frame);
// [FB1S-OVL F1.1] count-only note for callerMutationBarrier's engine-lane early return (draw_builder.cpp).
extern "C" void engine_skinned_body_ovl_ef_note(const char* site);
// [F2] the overlap flag (draw_builder.cpp fbOvlEnabled; no depth term): the init witness calls it, not the env.
extern "C" int  engine_skinned_body_ovl_enabled(void);

// [INVBIND-IMMUT] FNV-1a over a float run — the mutation tripwire for the
// never-written-after-publication invBind buffers INC-1 stops copying. Word-at-a-time,
// same constants as CopysetHasher; 10 KB costs ~1 us and runs once per buffer at first
// sight plus once per 240 frames on one round-robin entry.
uint64_t fnv1a64Floats(const float* p, size_t floatCount) {
    uint64_t value = 14695981039346656037ull;
    const auto* b = reinterpret_cast<const uint8_t*>(p);
    size_t size = floatCount * sizeof(float);
    while (size >= sizeof(uint64_t)) {
        uint64_t word;
        memcpy(&word, b, sizeof(word));
        value ^= word;
        value *= 1099511628211ull;
        b += sizeof(word);
        size -= sizeof(word);
    }
    while (size--) {
        value ^= *b++;
        value *= 1099511628211ull;
    }
    return value;
}

struct CopysetHasher {
    uint64_t value = 14695981039346656037ull;

    void bytes(const void* data, size_t size) {
        const auto* p = static_cast<const uint8_t*>(data);
        while (size >= sizeof(uint64_t)) {
            uint64_t word;
            memcpy(&word, p, sizeof(word));
            value ^= word;
            value *= 1099511628211ull;
            p += sizeof(word);
            size -= sizeof(word);
        }
        while (size--) {
            value ^= *p++;
            value *= 1099511628211ull;
        }
    }
    template <typename T> void scalar(const T& v) { bytes(&v, sizeof(v)); }
    void boolean(bool v) { const uint8_t b = v ? 1u : 0u; scalar(b); }
    void floats(const float* v, size_t count) { bytes(v, count * sizeof(float)); }
    void camera(const CameraParams& v) {
        floats(v.viewMatrix, 16); floats(v.projMatrix, 16); floats(v.position, 3);
    }
    void environment(const EnvironmentParams& v) {
        floats(v.sunDirection, 3); floats(v.sunColor, 3); scalar(v.ambientIntensity);
    }
    void sky(const SkyParams& v) {
        // PIN_ENGINE: strict frame-copy hashing; the new fields are POD bytes
        // in the same engine-owned snapshot as the existing sky scalars.
        floats(v.sunDirection, 3); floats(v.moonDirection, 3); floats(v.sunlightColor, 3);
        floats(v.ambientColor, 3); floats(v.blueDensity, 3); floats(v.blueHorizon, 3);
        scalar(v.hazeDensity); scalar(v.hazeHorizon); floats(v.cloudColor, 3);
        scalar(v.cloudShadow); scalar(v.cloudScale); scalar(v.sunScale); scalar(v.gamma);
        floats(v.glow, 3); scalar(v.maxY); scalar(v.densityMultiplier);
        scalar(v.distanceMultiplier); scalar(v.moonBrightness); scalar(v.starBrightness);
        scalar(v.cloudDensity); scalar(v.moonScale);
        bytes(v.sunTextureId.data, 16); bytes(v.moonTextureId.data, 16);
    }
    void water(const WaterParams& v) {
        scalar(v.waterHeight); floats(v.fogColor, 3); scalar(v.fogDensity);
        floats(v.normalScale, 3); scalar(v.fresnelScale); scalar(v.fresnelOffset);
        scalar(v.phaseTime); scalar(v.blurMultiplier); floats(v.waveDir1, 2);
        floats(v.waveDir2, 2); scalar(v.scaleAbove); scalar(v.scaleBelow);
        scalar(v.underwaterFogMod); scalar(v._pad);
    }
    void light(const LightData& v) {
        const uint32_t type = static_cast<uint32_t>(v.type);
        scalar(type); floats(v.direction, 3); floats(v.position, 3); floats(v.color, 3);
        scalar(v.intensity); scalar(v.radius);
        scalar(v.falloff); scalar(v.ambiance); scalar(v.coneCos); floats(v.axis, 3);
    }
    void draw(const DrawCommand& v) {
        scalar(v.vertexBuffer); scalar(v.indexBuffer); scalar(v.firstVertex);
        scalar(v.vertexCount); scalar(v.firstIndex); scalar(v.indexCount); scalar(v.material);
        floats(v.modelMatrix, 16); floats(v.worldCenter, 3); scalar(v.worldRadius);
        const uint32_t layer = static_cast<uint32_t>(v.renderLayer);
        scalar(layer); boolean(v.index32);
    }
    void skinnedDraw(const SkinnedDrawCommand& v) {
        scalar(v.vertexBuffer); scalar(v.indexBuffer); scalar(v.firstVertex);
        scalar(v.vertexCount); scalar(v.firstIndex); scalar(v.indexCount); scalar(v.material);
        floats(v.modelMatrix, 16);
        const uint32_t layer = static_cast<uint32_t>(v.renderLayer);
        scalar(layer); boolean(v.index32); scalar(v.jointCount);
        boolean(v.jointMatrices != nullptr);
        boolean(v.invBindMatrices != nullptr);
    }
    template <typename T, typename Fn>
    void vector(const std::vector<T>& values, Fn hashOne) {
        const uint64_t count = static_cast<uint64_t>(values.size());
        scalar(count);
        for (const auto& value : values) hashOne(value);
    }
    void uintVector(const std::vector<uint32_t>& values) {
        const uint64_t count = static_cast<uint64_t>(values.size());
        scalar(count);
        for (uint32_t value : values) scalar(value);
    }
    void paletteRanges(const std::unordered_map<const float*, std::pair<uint32_t, uint32_t>>& values) {
        std::vector<std::pair<uintptr_t, std::pair<uint32_t, uint32_t>>> ordered;
        ordered.reserve(values.size());
        for (const auto& entry : values)
            ordered.push_back({reinterpret_cast<uintptr_t>(entry.first), entry.second});
        std::sort(ordered.begin(), ordered.end(), [](const auto& a, const auto& b) {
            return a.first < b.first;
        });
        scalar(static_cast<uint64_t>(ordered.size()));
        for (const auto& entry : ordered) {
            scalar(entry.first); scalar(entry.second.first); scalar(entry.second.second);
        }
    }
    void pointerSet(const std::unordered_set<const float*>& values) {
        std::vector<uintptr_t> ordered;
        ordered.reserve(values.size());
        for (const float* value : values) ordered.push_back(reinterpret_cast<uintptr_t>(value));
        std::sort(ordered.begin(), ordered.end());
        scalar(static_cast<uint64_t>(ordered.size()));
        for (uintptr_t value : ordered) scalar(value);
    }
};
}

// Validation layers add significant overhead (~10x slower). Debug builds: always
// on. Release: runtime opt-in via OPENGIRL_VK_VALIDATION=1 (TP device-lost arc —
// lets a release build run instrumented without a rebuild; silently no-op when
// the Khronos layer isn't installed thanks to the isLayerAvailable guard).
static bool validationRequested() {
#ifndef NDEBUG
    return true;
#else
    static const bool v = []() {
        const char* e = og_getenv("OPENGIRL_VK_VALIDATION");
        return e != nullptr && e[0] == '1';
    }();
    return v;
#endif
}
#define ENABLE_VALIDATION validationRequested()

// Debug/diagnostic instrumentation, deliberately default-OFF under CLAUDE.md's
// diagnostic exception. The object-attribution dump shares this established
// RenderDoc capture convention rather than introducing a second frame clock.
// An unset OPENGIRL_RDCAPTURE_FRAME/_SEC leaves the shipping mesh-hash target,
// allocations, bandwidth, and readbacks unchanged.
static bool objectAttributionCaptureArmed() {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B2/B3 capture arming: dev flavor only (owner ruling 2026-11-10)
    static const bool armed = [] {
        const char* frame = og_getenv("OPENGIRL_RDCAPTURE_FRAME");
        const char* sec = og_getenv("OPENGIRL_RDCAPTURE_SEC");
        return (frame && *frame) || (sec && *sec);
    }();
    return armed;
#else
    return false;   /* user flavor: object-id capture never armed */
#endif
}

// THROWAWAY DIAGNOSTIC (2026-06-23): RenderDoc in-app capture trigger. When the
// RenderDoc Vulkan layer is loaded (launch with VK_LAYER_PATH=<renderdoc dir> +
// VK_INSTANCE_LAYERS=VK_LAYER_RENDERDOC_Capture), renderdoc.dll is in-process; we
// lazily fetch its API and TriggerCapture() at present #OPENGIRL_RDCAPTURE_FRAME so
// an automated replay snapshots the frozen color-grid frame to a .rdc for offline
// (qrenderdoc) inspection of the actual GPU-fed data (bound albedo image + vertex
// UVs + descriptor) — the GPU-side divergence the CPU oracle can't see. Off by
// default (env unset OR layer absent = no-op). Delete after the diagnosis.
// Returns the 1-based present number when our own object-attribution dump must
// be taken after vkQueuePresentKHR has released the queue mutex; otherwise 0.
static uint32_t rdocMaybeCapture() {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B3 RenderDoc trigger: dev flavor only (owner ruling 2026-11-10)
    static int s_target = -2;            // -2 uninit, -1 disabled
    static RENDERDOC_API_1_4_0* s_api = nullptr;
    static int s_present = 0;
    // Wall-clock capture mode (OPENGIRL_RDCAPTURE_SEC): more robust than present#
    // for post-cold-load captures, where FPS varies wildly so a present# can't be
    // timed in advance. Fires once, s_secTarget seconds after the first present.
    static double s_secTarget = -2.0;
    static unsigned long long s_startTick = 0;
    static bool s_secFired = false;
    static int s_dumpRemaining = 0;
    static int s_nFrames = -1;
    if (s_target == -2) {
        const char* e = og_getenv("OPENGIRL_RDCAPTURE_FRAME");
        s_target = (e && *e) ? atoi(e) : -1;
        const char* es = og_getenv("OPENGIRL_RDCAPTURE_SEC");
        s_secTarget = (es && *es) ? atof(es) : -1.0;
        if (s_target >= 0 || s_secTarget >= 0.0) {
            HMODULE m = GetModuleHandleA("renderdoc.dll");
            if (m) {
                pRENDERDOC_GetAPI getApi = (pRENDERDOC_GetAPI)GetProcAddress(m, "RENDERDOC_GetAPI");
                if (getApi) getApi(eRENDERDOC_API_Version_1_4_0, (void**)&s_api);
            }
            if (s_api) {
                const char* p = og_getenv("OPENGIRL_RDCAPTURE_PATH");
                s_api->SetCaptureFilePathTemplate((p && *p) ? p : "LocalDir\\_rdcap");
                printf("[RDCAPTURE] armed: frame#%d sec=%.1f (api ok, object-ID attribution active)\n", s_target, s_secTarget);
            } else {
                printf("[RDCAPTURE] env set but renderdoc.dll/API NOT loaded; object-ID attribution remains active\n");
            }
            fflush(stdout);
        }
    }
    if (s_target >= 0 || s_secTarget >= 0.0) {
        s_present++;
        if (s_nFrames == -1) {
            const char* nf = og_getenv("OPENGIRL_RDCAPTURE_NFRAMES");
            s_nFrames = (nf && *nf) ? atoi(nf) : 1;
            if (s_nFrames < 1) s_nFrames = 1;
        }
        if (s_target >= 0 && s_present == s_target) {
            if (s_api) {
                if (s_nFrames >= 2) s_api->TriggerMultiFrameCapture((uint32_t)s_nFrames);
                else                s_api->TriggerCapture();
            }
            s_dumpRemaining = s_nFrames;
            printf("[RDCAPTURE] trigger fired at present #%d nframes=%d api=%s\n",
                   s_present, s_nFrames, s_api ? "ok" : "absent");
            fflush(stdout);
        }
        if (s_secTarget >= 0.0 && !s_secFired) {
            unsigned long long now = GetTickCount64();
            if (s_startTick == 0) s_startTick = now;
            if ((double)(now - s_startTick) / 1000.0 >= s_secTarget) {
                /* OPENGIRL_RDCAPTURE_NFRAMES>=2 (2026-07-03 blinking diag): capture N
                 * CONSECUTIVE frames — the per-frame-parity alternation can't be caught
                 * by two manual F12s (50-50 same-parity, per yeuph). */
                if (s_api) {
                    if (s_nFrames >= 2) s_api->TriggerMultiFrameCapture((uint32_t)s_nFrames);
                    else                s_api->TriggerCapture();
                }
                s_dumpRemaining = s_nFrames;
                s_secFired = true;
                printf("[RDCAPTURE] trigger fired at %.1fs (present #%d) nframes=%d api=%s\n",
                       s_secTarget, s_present, s_nFrames, s_api ? "ok" : "absent");
                fflush(stdout);
            }
        }
        if (s_dumpRemaining > 0) {
            s_dumpRemaining--;
            return static_cast<uint32_t>(s_present);
        }
    }
    return 0;
#else
    return 0;   /* user flavor: no RenderDoc trigger, no object-id dump */
#endif
}

// --- G-buffer capture at an exact frame (default OFF) ------------------------
// OPENGIRL_CAPTURE_AT_FRAME=N fires ONE G-buffer capture -- the same 5 layers plus
// the gbuf_capture.json marker that F9 writes, via the same unchanged
// VulkanEngine::captureGBuffer() -- when the frame counter reaches N.
// OPENGIRL_CAPTURE_DIR selects the base output dir (default "LocalDir/oracle",
// F9's own default); each capture lands in <base>/frame_%06u so two builds or two
// settings of one build cannot overwrite each other. OPENGIRL_RDCAPTURE_GBUF_FRAME is
// accepted as an alias, following the existing OPENGIRL_RDCAPTURE_* family. Unset or
// N <= 0 is default-OFF: one cached int compare per frame and nothing else -- no
// readback, no allocation, no output, so the shipping path is unchanged.
static void gbufCaptureAtFrameTick(VulkanEngine& engine);

// --- Frame-rate cap (default OFF) -------------------------------------------
// OPENGIRL_FPS_CAP=N paces the render loop to at most N frames/second, so that the
// wall-clock-driven replay advances the same amount per frame index in every arm.
// Measured 2026-09-18: without it, three legs of one 260 s replay produced 5866 /
// 5886 / 7060 frames and the scene at frame 2000 differed by up to 2.0 m of camera
// eye movement - so "capture frame N" compared different moments across configs.
// FIDELITY CAPTURES ONLY: this limits fps by design, so under it every timing and
// fps column is meaningless. Unset or out of range is default-OFF.
static void r71FramePace(uint64_t engineFrame);
// FIDELITY CAPTURES ONLY - this limits fps by design, so every timing and fps
// column in a leg's perf CSV is meaningless under it. It exists so that two
// configurations advance the wall-clock-driven replay identically per frame index.



// ======================================================================
// Public interface
// ======================================================================

// Helper: write to persistent init log (survives crash)
static FILE* g_initLog = nullptr;
static void initLog(const char* msg) {
    if (!g_initLog) {
#pragma warning(suppress: 4996) // fopen is fine here
        g_initLog = fopen("vulkan_init.log", "w");
    }
    if (g_initLog) {
        fprintf(g_initLog, "%s\n", msg);
        fflush(g_initLog);
    }
    fprintf(stdout, "%s\n", msg);
    fflush(stdout);
    OutputDebugStringA(msg);
    OutputDebugStringA("\n");
}

void VulkanEngine::init(const RendererConfig& config) {
    initLog("[VkInit 1/20] Creating VkInstance...");
    initInstance();

    initLog("[VkInit 2/20] Creating debug messenger...");
    // TDR-HUNT: the messenger is also the delivery channel for address-binding
    // reports, so it must exist even with validation off.
    if (ENABLE_VALIDATION || gpufx::addrBindingWanted()) initDebugMessenger();

    // P6a: External surface support for viewer integration
    if (config.useExternalSurface && config.vkSurfaceKHR) {
        initLog("[VkInit 3/20] Using external VkSurface...");
        _ctx.surface = static_cast<VkSurfaceKHR>(config.vkSurfaceKHR);
    } else {
        char buf[256];
        snprintf(buf, sizeof(buf), "[VkInit 3/20] Creating Win32 surface from HWND=%p...", config.windowHandle);
        initLog(buf);
        initSurface(config.windowHandle);
    }

    initLog("[VkInit 4/20] Selecting physical device...");
    initPhysicalDevice();

    initLog("[VkInit 5/20] Creating logical device...");
    initLogicalDevice();
    _windowHandle = config.windowHandle;

    // VRAM AUTO-SCALE (2026-08-12) — owner directive: size the budgets to the card
    // Vulkan detects at launch, instead of to the 6GB box this project was tuned on.
    //
    // ⛔ THIS CALL'S POSITION IS THE WHOLE CORRECTNESS ARGUMENT, on both sides:
    //   AFTER  initLogicalDevice() — VK_EXT_memory_budget must be ENABLED, not merely
    //          supported, for heapBudget to carry meaning. Before this line it is
    //          detected (:8562) but the device does not exist yet.
    //   BEFORE _resources.init() (VkInit 10/20) — ResourceManager::vertexAtlasSize()
    //          latches its answer in a function-local static on FIRST call. One read
    //          ahead of this point pins the shipped constant for the entire session and
    //          the auto-scale is silently inert. vramscale::get() prints a loud
    //          [VRAMSCALE] WARN if that ever happens, so the ordering is not merely
    //          assumed — it is instrumented.
    // Nothing between these two lines may touch an atlas size.
    vramscale::detect(&_ctx, _memoryBudgetSupported);
    // [lane-QD 10-17m, memory lever L1] the builder service's slot rule (1 or 2 slots, 5 % arena cap) reads the viewer's own
    // vramBudgetMB (Envy A1: the [VRAMSCALE] / [VRAM-GOV] budget, BoxName 3,891) before the service is decided (lazily, first ask).
    ladder_gpu::set_vram_budget_mb(vramscale::get().budgetMB);

    {
        char buf[256];
        snprintf(buf, sizeof(buf), "[VkInit 6/20] Creating swapchain (%ux%u)...", config.width, config.height);
        initLog(buf);
    }
    _swapchain.init(&_ctx, config.width, config.height, config.width, config.height);

    initLog("[VkInit 7/20] Creating command pool...");
    initCommandPool();

    initLog("[VkInit 8/20] Allocating command buffers...");
    initCommandBuffer();

    initLog("[VkInit 9/20] Creating sync objects...");
    initSyncObjects();

    initLog("[VkInit 10/20] Initializing resource manager...");
    _resources.init(&_ctx);

    // M1b-1: GPU BC7 encoder. Device + _supportsBC7 are established by
    // initLogicalDevice (above). init() returns false (ready()==false) if the
    // encode .spv is absent → we leave the encoder unwired and the texture path
    // falls back to RGBA. Only wire it into _resources when BOTH the hardware
    // supports BC7 sampling AND the compute pipeline came up.
    _bc7.init(&_ctx, MAX_FRAMES_IN_FLIGHT);
    if (_supportsBC7 && _bc7.ready()) {
        _resources.setBC7Encoder(&_bc7);
        fprintf(stdout, "[BC7] encode path ENABLED.\n");
    } else {
        fprintf(stdout, "[BC7] encode path disabled (supportsBC7=%d ready=%d) -> RGBA.\n",
                (int)_supportsBC7, (int)_bc7.ready());
    }
    fflush(stdout);

    initLog("[VkInit 11/20] Initializing deferred renderer...");
    _deferred.init(&_ctx, &_resources, _swapchain.renderExtent(), _swapchain.depthImageView());

    initLog("[VkInit 12/20] Initializing shadow system...");
    _shadow.init(&_ctx, _resources.sceneDescSetLayout(), _resources.materialDescSetLayout());
    _farShadow.init(&_ctx, _resources.sceneDescSetLayout(), _resources.materialDescSetLayout());

    initLog("[VkInit 12b/20] Particle system init deferred until forward pass exists...");
    // NOTE: real init happens at the post-deferred site below, once forwardRenderPass()
    // is valid. The early no-pass call is intentionally a guarded no-op.
    _particles.init(&_ctx, _resources.sceneDescSetLayout(), VK_NULL_HANDLE);

    initLog("[VkInit 13/20] Creating render passes and pipelines...");
    { const char* e = og_getenv("OPENGIRL_PBR_CULL");
      _pbrCullEnabled = e && e[0] == '1';
      fprintf(stdout, "[PBR-CULL] static visible arm %s%s\n",
              _pbrCullEnabled ? "ENABLED" : "disabled",
              _pbrCullEnabled ? " (OPENGIRL_PBR_CULL=1)" : " (default)");
      fflush(stdout); }
    _deferred.initRenderPass(_swapchain.format());
    _deferred.initPBRPipeline();
    _deferred.initFramebuffers(_swapchain.imageViews(), _swapchain.depthImageView(), _swapchain.renderExtent());
    _deferred.initGBufferPipeline();
    _deferred.initLightingPipeline();
    _deferred.initForwardPipeline();

    initLog("[VkInit 14/20] Creating skinned pipelines...");
    // [SKMERGE-XMAT] resolve the final state BEFORE pipeline init (needs the xmat
    // pipeline variant): env opt-out × queried features × MDI. FORCE_FLOOR picks
    // the plain-dynamic variant on feature-rich hardware for the eyes-on A/B leg.
    {
        const char* e = og_getenv("OPENGIRL_SKMERGE_XMAT");
        const bool want = !(e && e[0] == '0');
        int variant = 0;
        if (want && _supportsMultiDrawIndirect) {
            if (_xmatNonUniformSupported)      variant = 2;
            else if (_xmatDynIndexSupported)   variant = 1;
            if (variant == 2 && og_getenv("OPENGIRL_SKMERGE_XMAT_FORCE_FLOOR") && _xmatDynIndexSupported)
                variant = 1;
        }
        // Slot-scale rung (2026-07-12): 1024 slots saturated at club density (BoxName
        // parity leg: texN 1021/1024, slotOvfMats≈425 ⇒ majority-overflow, the merge win
        // partially evaporated at the target venue). The array is now XMAT_TEX_ARRAY_SIZE
        // = 4096 (shader literal must match) — gate on the queried per-stage sampled-image
        // limit with slack for the material sets/G-buffer reads; below it ⇒ auto-OFF
        // (legacy path), never a smaller array (the shader size is fixed at compile time).
        if (variant != 0) {
            VkPhysicalDeviceProperties xp = {};
            vkGetPhysicalDeviceProperties(_ctx.physicalDevice, &xp);
            const uint32_t need = XMAT_TEX_ARRAY_SIZE + 64;
            if (xp.limits.maxPerStageDescriptorSampledImages < need) {
                fprintf(stdout, "[SKMERGE-XMAT] AUTO-OFF: maxPerStageDescriptorSampledImages=%u < %u\n",
                        xp.limits.maxPerStageDescriptorSampledImages, need);
                variant = 0;
            }
        }
        _xmatVariant = variant;
        _skMergeXmat = (variant != 0);
        _xmatNegctl = og_getenv("OPENGIRL_SKMERGE_XMAT_NEGCTL") != nullptr;
        _deferred.setXmatVariant(variant);
        fprintf(stdout, "[SKMERGE-XMAT] cross-material merge %s (variant=%s%s%s)\n",
                _skMergeXmat ? "ENABLED (default; OPENGIRL_SKMERGE_XMAT=0 to disable)"
                             : (want ? "AUTO-OFF (device lacks MDI or sampler-array indexing)"
                                     : "DISABLED (OPENGIRL_SKMERGE_XMAT=0)"),
                variant == 2 ? "nonuniformEXT" : variant == 1 ? "dynamic-floor" : "none",
                (variant == 1 && _xmatNonUniformSupported) ? " FORCE_FLOOR" : "",
                _xmatNegctl ? " NEGCTL-armed" : "");
        fflush(stdout);
    }
    _deferred.initSkinnedGBufferPipeline();
    _deferred.initSkinnedForwardPipeline();

    initLog("[VkInit 15/20] Creating terrain + water + HUD pipelines...");
    _deferred.initTerrainGBufferPipeline();
    _deferred.initWaterPipeline();
    _deferred.initHudPipeline();

    initLog("[VkInit 16/20] Allocating scene descriptor sets (per-frame)...");
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        _deferred.allocateSceneDescriptorSet(_sceneDescSet[i],
            _shadow.shadowView(), _shadow.shadowSampler(),
            _resources.defaultCubemapView(), _resources.defaultSampler(),
            _resources.defaultBRDFView(),
            _resources.lightSSBOForFrame(i), _resources.lightSSBOSize(),
            _resources.transformSSBOForFrame(i), _resources.transformSSBOSize(),
            _resources.jointSSBOForFrame(i), _resources.jointSSBOSize(),
            _resources.jointOffsetSSBOForFrame(i), _resources.jointOffsetSSBOSize(),
            _resources.uuidHashSSBOForFrame(i), _resources.uuidHashSSBOSize(),
            _resources.invBindSSBOForFrame(i), _resources.invBindSSBOSize(),
            _resources.invBindOffsetSSBOForFrame(i), _resources.invBindOffsetSSBOSize(),
            _resources.sceneUBOForFrame(i));
    }
    // [SKMERGE-XMAT] one-time writes the allocate call doesn't know about (moon
    // pattern): bindings 13 (matIndex) + 14 (matTable) buffer infos, and a FULL
    // default-white fill of the binding-15 texture array so every slot is valid
    // from frame 0 (the per-frame writer only refreshes [0, liveCount)).
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++)
        writeXmatSceneBindings(_sceneDescSet[i], i);
    writeFarShadowDescriptors();
    _deferred.initLightingDescriptorSet();

    // P-HUD: Create HUD render pass, framebuffers, UBO, and descriptor sets
    {
        // --- HUD render pass: color LOAD_OP_LOAD (preserve composite), depth LOAD_OP_CLEAR ---
        VkAttachmentDescription atts[2] = {};
        // Color (swapchain)
        atts[0].format = _swapchain.format();
        atts[0].samples = VK_SAMPLE_COUNT_1_BIT;
        atts[0].loadOp = VK_ATTACHMENT_LOAD_OP_LOAD;
        atts[0].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
        atts[0].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
        atts[0].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
        atts[0].initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
        atts[0].finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
        // Orbit-pick fix (BoxName 2026-06-20): was loadOp=CLEAR + storeOp=DONT_CARE,
        // which wiped the scene geometry depth every frame (AMD surfaced it: the
        // double-click depth readback read 0 → "No geometry"; NVIDIA masked it).
        // PRESERVE the scene depth (LOAD + STORE) so readDepthAt sees real geometry.
        // initialLayout = READ_ONLY: the render graph leaves the depth there (hi-Z +
        // SSAO are its last consumers) at the HUD pass start.
        atts[1].format = _ctx.depthFormat;
        atts[1].samples = VK_SAMPLE_COUNT_1_BIT;
        atts[1].loadOp = VK_ATTACHMENT_LOAD_OP_LOAD;
        atts[1].storeOp = VK_ATTACHMENT_STORE_OP_STORE;
        atts[1].stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
        atts[1].stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
        atts[1].initialLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL;
        atts[1].finalLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;

        VkAttachmentReference colorRef = { 0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL };
        VkAttachmentReference depthRef = { 1, VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL };

        VkSubpassDescription subpass = {};
        subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
        subpass.colorAttachmentCount = 1;
        subpass.pColorAttachments = &colorRef;
        subpass.pDepthStencilAttachment = &depthRef;

        VkSubpassDependency dep = {};
        dep.srcSubpass = VK_SUBPASS_EXTERNAL;
        dep.dstSubpass = 0;
        dep.srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
        dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT | VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT;
        dep.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
        dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT | VK_ACCESS_COLOR_ATTACHMENT_READ_BIT
                          | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT | VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT;

        VkRenderPassCreateInfo rpInfo = {};
        rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
        rpInfo.attachmentCount = 2;
        rpInfo.pAttachments = atts;
        rpInfo.subpassCount = 1;
        rpInfo.pSubpasses = &subpass;
        rpInfo.dependencyCount = 1;
        rpInfo.pDependencies = &dep;
        VK_CHECK(vkCreateRenderPass(_ctx.device, &rpInfo, nullptr, &_hudRenderPass));

        // --- HUD scene UBO (per-frame, persistently mapped) ---
        VkDeviceSize uboSize = sizeof(SceneUBOData);
        for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
            _ctx.createVkBuffer(uboSize, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT,
                         VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                         _hudSceneUBO[i], _hudSceneUBOMemory[i]);
            VK_CHECK(vkMapMemory(_ctx.device, _hudSceneUBOMemory[i], 0, uboSize, 0, &_hudSceneUBOMapped[i]));
        }

        // --- HUD descriptor sets (same layout as scene, different UBO) ---
        for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
            _deferred.allocateSceneDescriptorSet(_hudDescSet[i],
                _shadow.shadowView(), _shadow.shadowSampler(),
                _resources.defaultCubemapView(), _resources.defaultSampler(),
                _resources.defaultBRDFView(),
                _resources.lightSSBOForFrame(i), _resources.lightSSBOSize(),
                _resources.transformSSBOForFrame(i), _resources.transformSSBOSize(),
                _resources.jointSSBOForFrame(i), _resources.jointSSBOSize(),
                _resources.jointOffsetSSBOForFrame(i), _resources.jointOffsetSSBOSize(),
                _resources.uuidHashSSBOForFrame(i), _resources.uuidHashSSBOSize(),
                _resources.invBindSSBOForFrame(i), _resources.invBindSSBOSize(),
                _resources.invBindOffsetSSBOForFrame(i), _resources.invBindOffsetSSBOSize(),
                _hudSceneUBO[i]);  // HUD UBO instead of scene UBO
        }
        // [SKMERGE-XMAT] same one-time 13/14/15 writes as the scene sets — HUD
        // pipelines never read them, but the HUD sets share _sceneDescSetLayout
        // and fully-written sets keep validation quiet everywhere.
        for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++)
            writeXmatSceneBindings(_hudDescSet[i], i);

        writeFarShadowDescriptors();
        fprintf(stdout, "P-HUD: HUD render pass + UBO + desc sets initialized\n");
    }

    initLog("[VkInit 17/20] Initializing IBL...");
    _ibl.init(&_ctx, _sceneDescSet, MAX_FRAMES_IN_FLIGHT);
    _reflectionSelection.init(&_ctx, _sceneDescSet, _hudDescSet);

    // Moon-texture arc (2026-07-05): load the moon photo and bind it to
    // scene-set binding 12 for sky.frag. Falls back to a 1x1 transparent
    // texture (alpha 0) when moon.png is absent — the shader then renders
    // its procedural moon instead.
    initMoonTexture();

    initLog("[VkInit 18/20] Initializing post-processing...");
    _postProcess.init(&_ctx, _swapchain.renderExtent(), _swapchain.presentExtent(),
                      _swapchain.format(), _swapchain.depthImageView(),
                      _swapchain.imageViews(), _deferred.lightingRenderPass(), _deferred.forwardRenderPass());
    // S48: Bloom from emissive G-buffer only (not HDR scene) — prevents lit surfaces from blooming
    _postProcess.setBloomSourceView(_deferred.gbufEmissiveView());
    _postProcess.setMeshHashView(_deferred.gbufMeshHashView());  // v2 Phase 2A Pivot B
    _postProcess.setMeshHashViewPrev(_deferred.gbufMeshHashViewPrev());  // F5 retention fallback
    _postProcess.setHoverPixelCounterBuffer(_resources.hoverPixelCounterSSBO());  // v2 Phase 2A.4
    _postProcess.setHoverSetBuffer(_resources.hoverSetSSBO(),
                                   _resources.hoverSetSize());  // 2026-09-13 whole-avatar outline
    recreateHudFramebuffers();

    // BUG-A2-003 (2026-05-17): F5 prev-mirror layout transition moved into
    // DeferredRenderer::transitionMeshHashPrevForFirstUse(), called from both
    // init() and recreateOnResize() so swapchain rebuilds also replay it.

    initRenderGraph();

    initLog("[VkInit 19/20] Initializing ImGui overlay...");
    // UI gamma fix: the overlay renders via the UNORM alias views so ImGui's
    // sRGB-authored colors are not sRGB-encoded a second time on write.
    _overlay.init(&_ctx, _swapchain.overlayFormat(), _swapchain.overlayViews(),
                  _swapchain.presentExtent(), _windowHandle);

    initLog("[VkInit 20/20] Initializing terrain + timestamps...");
    _terrain.init(&_ctx, &_resources);
    initTimestampQueries();

    // P11 Step 5: Initialize UI renderer — reuses overlay render pass (LOAD_OP_LOAD on swapchain)
    initLog("[VkInit 20.5/20] Initializing UI renderer...");
    _uiRenderer.init(&_ctx, _overlay.renderPass(), 0);
    // NOTE: llrenderBridgeInit is called from vulkan_renderer_init() in llvulkanrender.cpp
    // after Renderer_Init() returns. Do NOT call it here — duplicate init resets bridge state.

    // S44: Hi-Z occlusion culling
    _hiZ.init(&_ctx, _swapchain.renderExtent().width, _swapchain.renderExtent().height);
    // [SATDEC fix #2, reviews A5 + B6] the R7.1 GPU grid weld is NOT initialised: grid_weld.comp declares the Int64
    // capability, initLogicalDevice never enables shaderInt64 (VUID-VkShaderModuleCreateInfo-pCode-08740), and init's
    // VK_CHECKs would abort at launch on a strict driver or a kit without the .spv. The path has no default caller (the
    // decode-time R7.x bands were deleted); registered uninitialised, available() is false and every caller takes the CPU
    // weld. Re-enable only together with shaderInt64 at device creation.
    r71_gpu_decimate_register(&_gpuDecimate);  // publish to the worker hand-off (unavailable)

    // Particle system — built against the forward render pass (compatible depth format).
    _particles.init(&_ctx, _resources.sceneDescSetLayout(), _deferred.forwardRenderPass());

    // Sky system
    _sky.init(&_ctx, _deferred.forwardRenderPass(), _resources.sceneDescSetLayout());

    // Portal effect
    _portalEffect.init(&_ctx);

    // GPU culling + indirect draw (disabled by default, 64K max objects)
    // Session-23 buffer-doubling diagnostic: 2× (65536 → 131072) for bifurcation hypothesis
    _gpuCulling.init(&_ctx, 131072);
    _skinCombined.init(&_ctx, _resources, _sceneDescSet, _hudDescSet);
    _resources.skinPosition16.init(&_ctx, _sceneDescSet, _hudDescSet);
    _indirectDraw.init(&_ctx, 131072);

    // Explicit render-to-present seam. Native is a zero-cost direct path; scaled
    // modes use the named spatial hook immediately before native UI/present.
    _upscale.init(&_ctx, _swapchain.renderExtent(), _swapchain.presentExtent(),
                  _swapchain.format());

    // SSAO
    _ssao.init(&_ctx, _swapchain.renderExtent().width, _swapchain.renderExtent().height);
    _ssaoEnabled = true;  // TODO: remove hardcode after Haskell wiring
    _ssao.setEnabled(true);
    _deferred.setSSAOView(_ssao.aoOutputView());

    // [VOLUMETRIC V1 2026-10-03] Volumetric light beams: default-ON, opt-out
    // OPENGIRL_VOLUMETRIC=0 (config() prints the one [VOLUMETRIC] line). OFF never
    // initialises the system, so its graph pass is never added and the frame is the
    // base frame. Needs the HDR view (post-processing, above) and the scene set layout.
    if (VolumetricSystem::config().enabled) {
        _volumetric.init(&_ctx, _resources.sceneDescSetLayout(),
                         _swapchain.renderExtent().width, _swapchain.renderExtent().height,
                         _postProcess.hdrView(), _swapchain.depthImageView());
    }

    // OPENGIRL_GPU_SKIN_SPLIT: read the fill-path gate from env ONCE at init so it
    // matches the pipeline spec constant (deferred_renderer / shadow_system also read
    // this env at pipeline build). Haskell additionally calls renderer_set_gpu_skin_split
    // with the same env-derived value; all readers must agree (set env before launch).
    { const char* e = og_getenv("OPENGIRL_GPU_SKIN_SPLIT");
      _gpuSkinSplit = !(e && e[0] == '0');   /* DEFAULT ON (2026-06-20 yeuph flip: +23%); opt-out =0. #18 TP-mutation engine-side clean (invBind mirror @ :1462), live-verified spaceship+FSI TP. */
      if (_gpuSkinSplit) fprintf(stdout, "[GpuSkinSplit] engine fill path ENABLED (binding 10/11)\n"); }

    // OPENGIRL_PAL_SPARSE_PUSH: persistent per-palette joint-SSBO slots + per-FIF
    // dirty-range upload (replaces the per-frame bump in updateJointSSBO). DEFAULT
    // ON (opt-out =0 → byte-identical legacy bump path). Read once at init.
    // Honor BOTH "0" and "false" as opt-out so this coupled flag agrees byte-for-byte
    // with the Haskell CAF (PaletteEngine.palSparsePushEnabled, which maps "0"/"false"→OFF).
    // The two readers MUST decide the same way or Haskell would route the plain-update
    // entrypoint while the engine ran the persistent path (renders correct via the shared
    // markPaletteDirty coupling, but violates the opt-out contract).
    { const char* e = og_getenv("OPENGIRL_PAL_SPARSE_PUSH");   _palSparse = !(e && (e[0] == '0' || e[0] == 'f'));
      if (_palSparse) fprintf(stdout, "[PalSparse] persistent joint-SSBO slot path ENABLED (dirty-range upload)\n"); }
    // OPENGIRL_PAL_SPARSE_ORACLE: shadow A/B byte-compare (opt-IN =1). Prints
    // [PALSPARSE-ORACLE] diffN per frame; diffN must be 0.
    { const char* e = og_getenv("OPENGIRL_PAL_SPARSE_ORACLE"); _palSparseOracle = (e && e[0] == '1');
      if (_palSparseOracle) fprintf(stdout, "[PalSparse] ORACLE shadow A/B ENABLED (OPENGIRL_PAL_SPARSE_ORACLE=1)\n"); }
    // S1a: OPENGIRL_PALGATHER_ORACLE (opt-IN =1). Engine transpose-gather vs Haskell
    // heap-transpose byte-compare — prints [PALGATHER-ORACLE] driftN/maxAbsDiff; both
    // must be 0 (pure byte-permutation). The default-ON gather itself needs no engine
    // env read: presence of a _palGatherSrc entry (fed by Renderer_PaletteUpdateGather)
    // is the per-palette switch, so gather-OFF Haskell simply never feeds the map.
    { const char* e = og_getenv("OPENGIRL_PALGATHER_ORACLE"); _palGatherOracle = (e && e[0] == '1');
      if (_palGatherOracle) fprintf(stdout, "[PalGather] ORACLE engine-transpose vs heap compare ENABLED (OPENGIRL_PALGATHER_ORACLE=1)\n"); }
    // [MATREUSE] 2026-07-31 — INC-1 (stop copying invBind) + INC-2 (skip the joint
    // copy when a gather source owns the live bytes). Both DEFAULT-ON; each env var
    // is an opt-OUT kill switch that restores exactly the copy it deletes, so a
    // regression can be bisected to one increment without a rebuild. The design-doc
    // spellings (OPENGIRL_SNAP_IBCOPY / OPENGIRL_SNAP_JMCOPY) are accepted as
    // aliases; =0 on EITHER name disables the increment.
    { const char* e1 = og_getenv("OPENGIRL_MATREUSE_INVBIND");
      const char* e2 = og_getenv("OPENGIRL_SNAP_IBCOPY");
      _matReuseInvBind = !((e1 && e1[0] == '0') || (e2 && e2[0] == '0')); }
    { const char* e1 = og_getenv("OPENGIRL_MATREUSE_JOINTGATHER");
      const char* e2 = og_getenv("OPENGIRL_SNAP_JMCOPY");
      _matReuseJointGather = !((e1 && e1[0] == '0') || (e2 && e2[0] == '0')); }
    { const char* e = og_getenv("OPENGIRL_INVBIND_IMMUT"); _invBindImmutOn = !(e && e[0] == '0'); }
    fprintf(stdout, "[MATREUSE] invBindCopyElided=%d jointGatherCopyElided=%d invBindImmutWitness=%d"
                    "  (opt-out: OPENGIRL_MATREUSE_INVBIND=0 / OPENGIRL_MATREUSE_JOINTGATHER=0)\n",
            _matReuseInvBind ? 1 : 0, _matReuseJointGather ? 1 : 0, _invBindImmutOn ? 1 : 0);
    // [ENGTHR-SNAPSHOT] legend, printed once so the witness columns cannot be
    // misread after the increments land: the *Uniq/ibBytes columns are what is STILL
    // COPIED (near-zero by design when MATREUSE is on), NOT what is referenced.
    fprintf(stdout, "[ENGTHR-SNAPSHOT] LEGEND jmUniq/ibUniq/ibBytes = palettes STILL DEEP-COPIED by ownMatrices "
                    "this frame (MATREUSE ON => near-zero BY DESIGN); jmRef/ibRef/ibRefBytes = palettes REFERENCED "
                    "by the draws (the pre-change volume), sampled on frame refF (frameStamp%%120==59), NOT this frame; "
                    "jcMism = draws whose jointCount exceeded the first-seen extent for their palette ptr (expect 0)\n");
    // [SKDRAW-STAGE0] OPENGIRL_SKIN_FORCE1MAT: throwaway draw-merge diagnostic (opt-IN
    // =1, DEFAULT-OFF, DELETE once the bound-type is banked). When on, the opaque-skinned
    // gbuffer pass collapses to a SINGLE material bind so the ABAB (=0/=1) isolates
    // material state-change cost from vertex/fill cost. Opaque-skinned only; transparent
    // + shadow + static paths are untouched.
    { const char* e = og_getenv("OPENGIRL_SKIN_FORCE1MAT"); _skinForce1Mat = (e && e[0] == '1');
      if (_skinForce1Mat) fprintf(stdout, "[SKDRAW-STAGE0] OPENGIRL_SKIN_FORCE1MAT=1 — opaque-skinned material binds COLLAPSED to 1 (diagnostic)\n"); }
    // [SKMERGE] Lane C skinned draw-merge — DEFAULT-ON opt-out (OPENGIRL_SKMERGE=0 disables,
    // leaving feed order ⇒ the legacy per-draw group build, byte-identical output).
    // [SKMERGE] ORACLE gate (2026-09-22, opus55-diagoff): the 1/240 byte-equality oracle below
    // (pre-sort tuple fold + post-collapse compare) was tied to _skMerge itself, so it ran on every
    // default leg and in the owner's play; on main its firing frame took the SSBO update to 92-103 ms
    // (memory/_OPUS55_CPU_ARC_AUDIT_2026-09-22.md s2 row 14). It is a diagnostic: DEFAULT-OFF,
    // opt-IN OPENGIRL_SKMERGE_ORACLE=1. The merge itself stays default-ON and is untouched.
    { const char* e = og_getenv("OPENGIRL_SKMERGE_ORACLE"); _skMergeOracle = (e && e[0] == '1'); }
    { const char* e = og_getenv("OPENGIRL_SKMERGE"); _skMerge = !(e && e[0] == '0');
      fprintf(stdout, "[SKMERGE] skinned draw-merge (sort-then-collapse) %s\n",
              _skMerge ? "ENABLED (default; OPENGIRL_SKMERGE=0 to disable)" : "DISABLED (OPENGIRL_SKMERGE=0)"); }
    // Cross-handle atlas merge. Skinned vertices are vertexStride() bytes (the skinned GPU
    // record, skin_vertex_gpu.h: 72 B by default, 84 B legacy) while both vertex atlases
    // are 52B-aligned, so groups retain atlasOffset%stride as their bind offset and fold
    // only the exact quotient into vertexOffset. OPENGIRL_VBMERGE=0 is the legacy path.
    fprintf(stdout, "[SKIN-VQ] skinned GPU record format=%u stride=%u %s\n",
            skinVertexQuantEnabled() ? kSkinGpuFormat : 0u, skinnedGpuStride(),
            skinVertexQuantEnabled() ? "ENABLED (default; OPENGIRL_SKIN_VQ=0 to disable)"
                                     : "DISABLED (OPENGIRL_SKIN_VQ=0 or OPENGIRL_SKIN_POS16=1): legacy 84 B record");
    { const char* e = og_getenv("OPENGIRL_VBMERGE"); _vbMerge = !(e && e[0] == '0');
      if (skinVqProbeEnabled() && _vbMerge) {   // a bind offset alone must select each mesh's twin
          _vbMerge = false;
          fprintf(stdout, "[VQ-PROBE] armed: OPENGIRL_VBMERGE forced 0 for the probe run (both arms render unmerged)\n");
      }
      fprintf(stdout, "[VBMERGE] real-atlas-buffer merge %s\n",
              _vbMerge ? "ENABLED (default; OPENGIRL_VBMERGE=0 to disable)"
                       : "DISABLED (OPENGIRL_VBMERGE=0)"); }
    { const char* e = og_getenv("OPENGIRL_SKSORT_INCR"); _skSortIncr = !(e && e[0] == '0');
      _skSortIncrNegctl = og_getenv("OPENGIRL_SKSORT_INCR_NEGCTL") != nullptr;
      { const char* g = og_getenv("OPENGIRL_SKSORT_INCR_NEGSLOT"); _skSortPlaceNegslot = g && g[0] == '1'; }   // [SKSORT-PLACE] NEG
      fprintf(stdout, "[SKSORT-INCR] cached skinned-sort permutation %s%s%s\n",
              _skSortIncr ? "ENABLED (default; OPENGIRL_SKSORT_INCR=0 to disable)"
                          : "DISABLED (OPENGIRL_SKSORT_INCR=0)",
              _skSortIncrNegctl ? " [NEGCTL armed]" : "", _skSortPlaceNegslot ? " [NEGSLOT armed]" : "");
      if (_skSortPlaceNegslot && !_skMergeOracle)   // the NEG arms on oracle frames only: without them it can never fire
          fprintf(stdout, "[SKSORT-PLACE] WARN OPENGIRL_SKSORT_INCR_NEGSLOT=1 but OPENGIRL_SKMERGE_ORACLE is off: the NEG never arms\n"); }
    { const char* e = og_getenv("OPENGIRL_GRPBUILD_NOCOPY");
      _grpBuildNoCopy = !(e && e[0] == '0');
      _grpBuildNoCopyNegctl = og_getenv("OPENGIRL_GRPBUILD_NOCOPY_NEGCTL") != nullptr;
      fprintf(stdout, "[GRPBUILD-NOCOPY] direct skinned group build %s%s\n",
              _grpBuildNoCopy ? "ENABLED (default; OPENGIRL_GRPBUILD_NOCOPY=0 to disable)"
                              : "DISABLED (OPENGIRL_GRPBUILD_NOCOPY=0)",
              _grpBuildNoCopyNegctl ? " [NEGCTL armed]" : ""); }
    { const char* e = og_getenv("OPENGIRL_TSHADOW_GRP");
      _terrainShadowGroup = !(e && e[0] == '0');
      _terrainShadowGroupNegctl = og_getenv("OPENGIRL_TSHADOW_GRP_NEGCTL") != nullptr;
      fprintf(stdout, "[TSHADOW-GRP] terrain shadow indirect grouping %s%s\n",
              _terrainShadowGroup ? "ENABLED (default; OPENGIRL_TSHADOW_GRP=0 to disable)"
                                  : "DISABLED (OPENGIRL_TSHADOW_GRP=0)",
              _terrainShadowGroupNegctl ? " [NEGCTL armed]" : ""); }
    setShadowCasterDistances(0.0f,0.0f);
    fprintf(stdout,"[SHADOW-DIST] object/avatar caster reach follows live draw distance\n");
    // [ENGTHR] Inc-1 Step 5: explicit depth ladder. Invalid values are visible and
    // use the overlap default rather than silently weakening ownership guarantees.
    { const char* e = og_getenv("OPENGIRL_ENGINE_THREAD");
      _engineThreadDepth = !e ? 2 : strcmp(e, "0") == 0 ? 0 : strcmp(e, "1") == 0 ? 1 :
                           strcmp(e, "2") == 0 ? 2 : -1;
      if (_engineThreadDepth < 0) {
          fprintf(stderr, "[ENGTHR] invalid OPENGIRL_ENGINE_THREAD='%s'; using depth=1\n", e);
          _engineThreadDepth = 1;
      }
      const char* animUnit = og_getenv("OPENGIRL_ANIMUNIT");
      const char* palGather = og_getenv("OPENGIRL_PALGATHER_CPP");
      const bool animUnitOff = animUnit &&
          (strcmp(animUnit, "0") == 0 || strcmp(animUnit, "false") == 0);
      const bool palGatherOn = !(palGather && (palGather[0] == '0' || palGather[0] == 'f'));
      if (_engineThreadDepth == 2 && animUnitOff && palGatherOn) {
          fprintf(stderr, "[ENGTHR] depth=2 DEMOTED to depth=1: OPENGIRL_ANIMUNIT disabled with OPENGIRL_PALGATHER_CPP enabled is not overlap-safe\n");
          _engineThreadDepth = 1;
      }
      _engineThreadEnabled = _engineThreadDepth != 0;
      _engNegctl = og_getenv("OPENGIRL_ENGINE_THREAD_NEGCTL") != nullptr;
      _engCopysetNegctl = og_getenv("OPENGIRL_ENGINE_COPYSET_NEGCTL") != nullptr;
      fprintf(stdout, "[ENGTHR] engine frame thread depth=%d %s%s%s\n", _engineThreadDepth,
               _engineThreadDepth == 2 ? "one-frame overlap (default)" :
               _engineThreadDepth == 1 ? "same-frame kick+join" : "inline body",
               _engNegctl ? " [sequence NEGCTL armed]" : "",
               _engCopysetNegctl ? " [copyset NEGCTL armed]" : "");
      if (_engineThreadDepth == 2) {
          g_rendererParallelMode = true;
          fprintf(stdout, "[ENGTHR] depth=2 resource parallel guards ENABLED\n");
      }
      // [FB1S-OVL] arm witness, one line per session. [F2] It calls the flag's one reader (draw_builder.cpp
      // fbOvlEnabled) instead of re-parsing the env, and adds the depth term the flag does not carry.
      { const bool ovl = _engineThreadDepth == 2 && engine_skinned_body_ovl_enabled() != 0;
        fprintf(stdout, "[FB1S-OVL] skinned body build front half overlaps the frame part: %s\n",
                ovl ? "ENABLED (default; OPENGIRL_FB1S_OVL=0 = serial tail build)"
                    : "DISABLED (OPENGIRL_FB1S_OVL=0, OPENGIRL_FB1S=0 or engine depth != 2)"); }
      if (_engineThreadEnabled) engineThreadStart(); }
    // Rung 1c (2026-07-11 bottleneck report) — DEFAULT-ON opt-out: gate the skinned-shadow
    // batch derive on _shadowDirty (shadows render 1-in-60; the derive was every-frame).
    { const char* e = og_getenv("OPENGIRL_SHADOW_DERIVE_GATE"); _shadowDeriveGate = !(e && e[0] == '0');
      fprintf(stdout, "[SHADOW-DERIVE-GATE] skinned-shadow derive %s\n",
              _shadowDeriveGate ? "GATED on _shadowDirty (default; OPENGIRL_SHADOW_DERIVE_GATE=0 = every-frame)"
                                : "EVERY-FRAME (OPENGIRL_SHADOW_DERIVE_GATE=0)"); }
    { const char* e = og_getenv("OPENGIRL_GDIST_XLATE"); _gdistXlate = !(e && e[0] == '0');
      const char* o = og_getenv("OPENGIRL_GDIST_ORACLE"); _gdistOracle = o && o[0] == '1';
      const char* g = og_getenv("OPENGIRL_GDIST_ORACLE_NEG"); _gdistOracleNeg = g && g[0] == '1';
      fprintf(stdout, "[GDIST-XLATE] skinned shadow distance from the carried translation %s%s%s\n",
              _gdistXlate ? "ENABLED (default; OPENGIRL_GDIST_XLATE=0 = SSBO read-back)" : "DISABLED (OPENGIRL_GDIST_XLATE=0)",
              _gdistOracle ? " [ORACLE armed, every 60th derive]" : "", _gdistOracleNeg ? " [NEG armed, alternate oracle frames]" : "");
      if (_gdistOracleNeg && !_gdistOracle)
          fprintf(stdout, "[GDIST-XLATE] WARN OPENGIRL_GDIST_ORACLE_NEG=1 but OPENGIRL_GDIST_ORACLE is off: the NEG never arms\n"); }
    // [JSSBO-CD] lane-LB 2026-10-13: change-driven updateJointSSBO. DEFAULT ON, opt-out OPENGIRL_JSSBO_CD=0.
    { const char* e = og_getenv("OPENGIRL_JSSBO_CD");        _jcdOn = !(e && e[0] == '0');
      const char* o = og_getenv("OPENGIRL_JSSBO_CD_ORACLE"); _jcdOracle = _jcdOn && o && o[0] == '1';
      const char* c = og_getenv("OPENGIRL_JSSBO_CD_COUNT");  _jcdCount = c && c[0] == '1';
      const int neg = jcd::parseNeg(og_getenv("OPENGIRL_JSSBO_CD_NEG"));
      _jcdNeg = _jcdOracle ? neg : 0;
      fprintf(stdout, "[JSSBO-CD] change-driven skinned joint/group build %s%s%s%s\n",
              _jcdOn ? "ENABLED (default; OPENGIRL_JSSBO_CD=0 = today's full path)" : "DISABLED (OPENGIRL_JSSBO_CD=0)",
              _jcdOracle ? " [ORACLE armed, EVERY frame]" : "", _jcdNeg ? " [NEG armed]" : "",
              _jcdCount ? " [COUNT witness: keys only]" : "");
      if (neg && !_jcdOracle)
          fprintf(stdout, "[JSSBO-CD] WARN OPENGIRL_JSSBO_CD_NEG is set but the oracle is off: the NEG never arms\n");
      if (_jcdCount && _jcdOn)
          fprintf(stdout, "[JSSBO-CD] WARN OPENGIRL_JSSBO_CD_COUNT=1 is a witness for OPENGIRL_JSSBO_CD=0 legs; with CD on it only adds counters\n"); }

    // Ray tracing — probe hardware only, defer pipeline creation until user enables RT
    _rtAccel.init(&_ctx);

    // P12e-mt: Worker command pools for parallel command buffer recording
    initLog("[VkInit 20.7/20] Initializing worker command pools...");
    initWorkerCommandPools();

    // morphism-P0 headroom probe (opt-in OPENGIRL_P0_DISPATCH=1): one-shot synthetic
    // eval+solve compute dispatch, timed + printed, then torn down. Runs here — device
    // + graphics queue + command pool are up and the main loop hasn't started — right
    // alongside the other one-shot GPU setup (gpu_cull/particle/bc7 init above).
    P0Probe_RunOnce(&_ctx);
    // [fix #2] r71_gpu_decimate_probe (the R7.1 oracle gate) dropped with the init above: it only probed that dead path.

    // morphism-P2 [S2G-SHADOW] (opt-in OPENGIRL_S2G_SHADOW=1): store the context so
    // the GPU eval+solve shadow can lazily build its compute pipeline on the first
    // armed avatar recompute (inside Renderer_AnimUnitRun). No GPU resources created
    // here — a flag-off run allocates nothing.
    S2G_Shadow_Init(&_ctx);

    // [S2G-ES v1] production batched eval+solve (opt-out OPENGIRL_S2G, device-
    // conditional default): store the context so the batched compute path can lazily
    // build its pipeline/buffers on the first armed frame (inside
    // S2G_Prod_RecordDispatch). No GPU resources here — a flag-off run allocates none.
    S2G_Prod_Init(&_ctx);

    initLog("[VkInit COMPLETE] Vulkan engine initialized successfully.");
    if (g_initLog) { fclose(g_initLog); g_initLog = nullptr; }
}

bool VulkanEngine::isWindowed() const {
    return _windowHandle &&
        (GetWindowLongPtrW(static_cast<HWND>(_windowHandle), GWL_STYLE) & WS_POPUP) == 0;
}

bool VulkanEngine::setWindowed(bool windowed) {
    // PIN_RENDER: the HWND owner calls through a safe FFI after
    // callerMutationBarrier. SetWindowPos can synchronously reenter WM_SIZE.
    // Only queue recreation here; PIN_ENGINE consumes it at recoverFrameBoundary.
    const HWND hwnd = static_cast<HWND>(_windowHandle);
    if (!hwnd || !IsWindow(hwnd)) return false;
    if (isWindowed() == windowed) return true;

    MONITORINFO monitor{};
    monitor.cbSize = sizeof(monitor);
    if (!GetMonitorInfoW(MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST), &monitor))
        return false;
    RECT oldRect{};
    WINDOWPLACEMENT oldPlacement{};
    oldPlacement.length = sizeof(oldPlacement);
    if (!GetWindowRect(hwnd, &oldRect) || !GetWindowPlacement(hwnd, &oldPlacement))
        return false;
    const LONG_PTR oldStyle = GetWindowLongPtrW(hwnd, GWL_STYLE);
    if (!windowed) {
        RECT normal = oldRect;
        if (IsZoomed(hwnd) || IsIconic(hwnd)) {
            normal = oldPlacement.rcNormalPosition;
            // WINDOWPLACEMENT uses workspace coordinates for normal top-level windows.
            OffsetRect(&normal, monitor.rcWork.left - monitor.rcMonitor.left,
                       monitor.rcWork.top - monitor.rcMonitor.top);
        }
        _windowedRect[0] = normal.left; _windowedRect[1] = normal.top;
        _windowedRect[2] = normal.right; _windowedRect[3] = normal.bottom;
        _windowedRectValid = true;
        // [Z113] Keep the maximized state too (minimized counts when it restores to maximized).
        _windowedMaximized = IsZoomed(hwnd) ||
            (IsIconic(hwnd) && (oldPlacement.flags & WPF_RESTORETOMAXIMIZED) != 0);
    }

    RECT target = monitor.rcMonitor;
    if (windowed) {
        const RECT& work = monitor.rcWork;
        const LONG workW = work.right - work.left, workH = work.bottom - work.top;
        // First use: a normal bordered window occupying 80% of the work area.
        // Later toggles restore its last normal size, clamped to the current monitor.
        const LONG w = _windowedRectValid
            ? std::clamp<LONG>(_windowedRect[2] - _windowedRect[0], 1, workW) : workW * 4 / 5;
        const LONG h = _windowedRectValid
            ? std::clamp<LONG>(_windowedRect[3] - _windowedRect[1], 1, workH) : workH * 4 / 5;
        target.left = _windowedRectValid
            ? std::clamp<LONG>(_windowedRect[0], work.left, work.right - w) : work.left + (workW - w) / 2;
        target.top = _windowedRectValid
            ? std::clamp<LONG>(_windowedRect[1], work.top, work.bottom - h) : work.top + (workH - h) / 2;
        target.right = target.left + w; target.bottom = target.top + h;
    }

    if (IsZoomed(hwnd) || IsIconic(hwnd)) ShowWindow(hwnd, SW_RESTORE);
    const LONG_PTR style = (oldStyle & ~(static_cast<LONG_PTR>(WS_POPUP) |
        WS_OVERLAPPEDWINDOW | WS_MAXIMIZE | WS_MINIMIZE)) |
        (windowed ? WS_OVERLAPPEDWINDOW : WS_POPUP);
    SetLastError(0);
    const LONG_PTR previous = SetWindowLongPtrW(hwnd, GWL_STYLE, style);
    const DWORD styleError = previous == 0 ? GetLastError() : 0;
    if (styleError || !SetWindowPos(hwnd, nullptr, target.left, target.top,
            target.right - target.left, target.bottom - target.top,
            SWP_FRAMECHANGED | SWP_NOZORDER | SWP_NOACTIVATE)) {
        const DWORD error = styleError ? styleError : GetLastError();
        SetWindowLongPtrW(hwnd, GWL_STYLE, oldStyle);
        SetWindowPlacement(hwnd, &oldPlacement);
        SetWindowPos(hwnd, nullptr, 0, 0, 0, 0,
            SWP_FRAMECHANGED | SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE);
        fprintf(stderr, "[WINDOW-MODE] change failed: Win32 error=%lu\n", error);
        return false;
    }
    // [Z113] The normal rect is placed above, so a later un-maximize returns to it.
    if (windowed && _windowedMaximized) ShowWindow(hwnd, SW_MAXIMIZE);
    RECT client{};
    if (!GetClientRect(hwnd, &client)) return false;
    // WM_SIZE normally requests this too. Read back the final client extent so
    // intermediate restore/frame-change messages cannot leave a stale size queued.
    notifyResize(client.right - client.left, client.bottom - client.top);
    _pendingWidth = client.right - client.left;
    _pendingHeight = client.bottom - client.top;
    _windowModeDirty = true; // also rebuild for a style change with identical extent
    _framebufferResized = true;
    fprintf(stdout, "[WINDOW-MODE] mode=%s client=%ux%u style=0x%08lx apply=render-thread-recreate\n",
        windowed ? "windowed" : "fullscreen", _pendingWidth, _pendingHeight,
        static_cast<unsigned long>(GetWindowLongPtrW(hwnd, GWL_STYLE)));
    fflush(stdout);
    return true;
}

void VulkanEngine::notifyResize(uint32_t width, uint32_t height) {
    // P8b-2: Guard against zero-size window
    if (width == 0 || height == 0) return;
    // A return to the current extent must replace an older pending resize too.
    if (!_framebufferResized && width == _swapchain.presentExtent().width && height == _swapchain.presentExtent().height) return;
    // Deduplicate: ignore if same as already-pending size
    if (_framebufferResized && width == _pendingWidth && height == _pendingHeight) return;
    _framebufferResized = true;
    _pendingWidth = width;
    _pendingHeight = height;
}

VkExtent2D VulkanEngine::desiredRenderExtent(uint32_t presentWidth,
                                             uint32_t presentHeight) const {
    if (_renderResolutionHeight == 0 || presentHeight == 0) {
        return {presentWidth, presentHeight};
    }
    // Preserve the achieved display aspect using integer round-to-nearest. This
    // yields 2560x1440 / 1920x1080 on 16:9 and remains correct on ultrawide panels.
    const uint64_t scaledWidth =
        (static_cast<uint64_t>(presentWidth) * _renderResolutionHeight +
         presentHeight / 2u) / presentHeight;
    return {static_cast<uint32_t>(scaledWidth > 0 ? scaledWidth : 1u),
            _renderResolutionHeight};
}

bool VulkanEngine::mapPresentPointToRender(int& x, int& y) const {
    const VkExtent2D present = _swapchain.presentExtent();
    const VkExtent2D render = _swapchain.renderExtent();
    if (x < 0 || y < 0 || x >= static_cast<int>(present.width) ||
        y >= static_cast<int>(present.height) || present.width == 0 ||
        present.height == 0 || render.width == 0 || render.height == 0) {
        return false;
    }
    x = static_cast<int>((static_cast<uint64_t>(x) * render.width) / present.width);
    y = static_cast<int>((static_cast<uint64_t>(y) * render.height) / present.height);
    if (x >= static_cast<int>(render.width)) x = static_cast<int>(render.width) - 1;
    if (y >= static_cast<int>(render.height)) y = static_cast<int>(render.height) - 1;
    return true;
}

void VulkanEngine::setRenderResolution(uint32_t targetHeight) {
    if (targetHeight != 0 && targetHeight != 1440 && targetHeight != 1080 && targetHeight != 720) {
        fprintf(stderr, "[RENDER-RES] rejected unsupported height=%u\n", targetHeight);
        return;
    }
    if (_renderResolutionHeight == targetHeight) return;

    _renderResolutionHeight = targetHeight;
    const VkExtent2D present = _swapchain.presentExtent();
    const VkExtent2D wanted = desiredRenderExtent(present.width, present.height);
    _pendingWidth = present.width;
    _pendingHeight = present.height;
    _renderResolutionDirty =
        wanted.width != _swapchain.renderExtent().width ||
        wanted.height != _swapchain.renderExtent().height;
    _framebufferResized = _framebufferResized || _renderResolutionDirty;
    fprintf(stdout,
            "[RENDER-RES] selected=%s requested=%ux%u present=%ux%u apply=%s\n",
            targetHeight == 0 ? "Native" : targetHeight == 1440 ? "1440p" : targetHeight == 1080 ? "1080p" : "720p",
            wanted.width, wanted.height, present.width, present.height,
            _renderResolutionDirty ? "render-thread-recreate" : "no-op");
    fflush(stdout);
}

void VulkanEngine::recreateHudFramebuffers() {
    for (auto& fb : _hudFramebuffers) {
        if (fb != VK_NULL_HANDLE) JR_vkDestroyFramebuffer(_ctx.device, fb, nullptr);
    }
    _hudFramebuffers.clear();
    if (_hudRenderPass == VK_NULL_HANDLE) return;

    const auto& swapViews = _swapchain.imageViews();
    _hudFramebuffers.resize(swapViews.size(), VK_NULL_HANDLE);
    const VkExtent2D render = _swapchain.renderExtent();
    for (size_t i = 0; i < swapViews.size(); ++i) {
        VkImageView colorView = _postProcess.scaledPresent()
            ? _postProcess.upscaleInputView() : swapViews[i];
        VkImageView attachments[2] = {colorView, _swapchain.depthImageView()};
        VkFramebufferCreateInfo fbInfo = {};
        fbInfo.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        fbInfo.renderPass = _hudRenderPass;
        fbInfo.attachmentCount = 2;
        fbInfo.pAttachments = attachments;
        fbInfo.width = render.width;
        fbInfo.height = render.height;
        fbInfo.layers = 1;
        VK_CHECK(JR_vkCreateFramebuffer(_ctx.device, &fbInfo, nullptr, &_hudFramebuffers[i]));
    }
    fprintf(stdout, "P-HUD: %zu framebuffers render=%ux%u target=%s\n",
            _hudFramebuffers.size(), render.width, render.height,
            _postProcess.scaledPresent() ? "upscale-input" : "swapchain-direct");
}

void VulkanEngine::cleanupSwapchain() {
    // Framebuffers must die before any image views they reference.
    for (auto& fb : _hudFramebuffers) {
        if (fb != VK_NULL_HANDLE) JR_vkDestroyFramebuffer(_ctx.device, fb, nullptr);
    }
    _hudFramebuffers.clear();
    _postProcess.releaseResizeTargets();
    if (_overlay.isInitialized()) _overlay.releaseFramebuffers();
    _deferred.releaseLegacyFramebuffers();
    _deferred.cleanupGBuffer();

    _swapchain.cleanup();
}

// [GQWIT 2026-12-04] mark one graphics-queue frame step (gpu_forensics.h). frame = the [UAF-WIT] record stamp this
// frame submits under (uafNoteSubmitted advances it after every successful frame submit), so GQWIT F values and the
// "[UAF-WIT] AT FAULT record=/completed=" line share one numbering. One branch when not armed.
static inline void gqMark(VkCommandBuffer cmd, uint32_t slot, uint32_t step, bool end, const char* name) {
    if (!gpufx::gqwitArmed()) return;
    gpufx::gqwitMark(cmd, slot, static_cast<uint32_t>(g_gpuRecordStamp.load(std::memory_order_relaxed)), step, end, name);
}

// TP device-lost arc (2026-06-10): see vk_engine.h. First -4 sighting stamps
// the clock and routes into the surface-recovery loop (KVM-compatible).
void VulkanEngine::noteDeviceLost(const char* site) {
    if (!_deviceLost) {
        _deviceLost = true;
        _deviceLostSinceMs = GetTickCount64();
        _deviceLostSite = site;
        fprintf(stderr, "[DEVICE-LOST] first -4 at %s — bounded recovery armed\n", site);
        fflush(stderr);
        // [UAF-WIT] read the checkpoints NOW. At the FATAL dump (8 s later, after the
        // probe submits) both main crashes returned 0 markers.
        gpufx::dumpCheckpoints(_ctx.graphicsQueue);
        // [GQWIT] the system-RAM step words: the in-flight graphics-queue step per slot, TDR or not.
        gpufx::dumpGqwit("first -4");
        // [PIXUNION] the builder (compute) queue's side of the same loss: per-slot in-flight stamps ([LADDER-GPU-LOST] lines)
        ladder_gpu::note_device_lost();
        _resources.uafDumpAtFault(0);
        // [FAULTWIT 2026-12-03] the fault address(es) + type + vendor codes + the VA binding-ring lookup (UNBIND hit = freed
        // block, named) NOW, not only at the FATAL exit ~8 s later (where both main crashes' checkpoint reads came back empty).
        // [PIXUNION] the fault record only: the checkpoint dump + the builder slot lines already ran just above, the binding
        // summary runs at FATAL.
        fprintf(stderr, "[DeviceFault] read at the first -4 (%s)\n", site);
        fprintf(stdout, "[DeviceFault] read at the first -4 (%s)\n", site);
        dumpDeviceFaultInfo(false);
    }
    _surfaceLost = true;  // funnel into the existing recovery loop
}

// [UAF-WIT] the frame just submitted on this slot carries the current record stamp;
// the next frame records under the next one.
void VulkanEngine::uafNoteSubmitted() {
    _uafSlotStamp[_currentFrame].store(g_gpuRecordStamp.fetch_add(1, std::memory_order_acq_rel),
                                       std::memory_order_release);
}

// [UAF-WIT] destroy path only (engine body idle behind callerMutationBarrier, so no
// concurrent reset/submit on these fences). A slot whose stamp is unchanged across the
// status read and whose fence is signalled has retired that stamp.
void VulkanEngine::uafPollFences() {
    if (_ctx.device == VK_NULL_HANDLE) return;
    for (int f = 0; f < MAX_FRAMES_IN_FLIGHT; ++f) {
        if (_inFlightFences[f] == VK_NULL_HANDLE) continue;
        const uint64_t s1 = _uafSlotStamp[f].load(std::memory_order_acquire);
        const VkResult st = vkGetFenceStatus(_ctx.device, _inFlightFences[f]);
        const uint64_t s2 = _uafSlotStamp[f].load(std::memory_order_acquire);
        if (st != VK_SUCCESS || s1 != s2) continue;
        for (uint64_t c = g_gpuCompletedStamp.load(std::memory_order_relaxed);
             s1 > c && !g_gpuCompletedStamp.compare_exchange_weak(c, s1, std::memory_order_acq_rel); ) {}
    }
}
static VulkanEngine* s_uafEngine = nullptr;
static void uafPollCompletedThunk() { if (s_uafEngine) s_uafEngine->uafPollFences(); }

// Fence-only submits discriminate a live device (KVM-transient -4s) from a
// truly lost one (TDR): on a lost VkDevice EVERY submit returns -4 instantly.
bool VulkanEngine::probeDeviceAlive() {
    for (int attempt = 0; attempt < 3; attempt++) {
        VkFenceCreateInfo fci = {};
        fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
        VkFence f = VK_NULL_HANDLE;
        if (vkCreateFence(_ctx.device, &fci, nullptr, &f) != VK_SUCCESS) return false;
        VkResult sr = _ctx.withQueue([&] {
            return vkQueueSubmit(_ctx.graphicsQueue, 0, nullptr, f);
        });
        VkResult wr = (sr == VK_SUCCESS)
            ? vkWaitForFences(_ctx.device, 1, &f, VK_TRUE, 250ull * 1000000ull)
            : sr;
        vkDestroyFence(_ctx.device, f, nullptr);
        if (sr == VK_SUCCESS && wr == VK_SUCCESS) return true;
        Sleep(300);
    }
    return false;
}

void VulkanEngine::checkDeviceLostPolicy() {
    if (!_deviceLost) return;
    static const uint64_t graceMs = []() -> uint64_t {
        const char* e = og_getenv("OPENGIRL_DEVICE_LOST_GRACE_MS");
        long v = e ? atol(e) : 8000;
        return static_cast<uint64_t>(v > 0 ? v : 8000);
    }();
    const uint64_t elapsed = GetTickCount64() - _deviceLostSinceMs;
    if (elapsed < graceMs) return;
    fprintf(stderr, "[DEVICE-LOST] grace expired (%.1fs since first -4 at %s) — probing device\n",
            elapsed / 1000.0, _deviceLostSite);
    fflush(stderr);
    if (probeDeviceAlive()) {
        fprintf(stderr, "[DEVICE-LOST] probe OK — device alive (KVM-transient); surface recovery continues\n");
        fflush(stderr);
        _deviceLostSinceMs = GetTickCount64();  // re-arm the grace window
        return;
    }
    // Both streams: the launcher captures them in separate files.
    const char* banner =
        "[DEVICE-LOST] FATAL: VkDevice is gone (first -4 at %s, %.1fs ago; GPU TDR/reset — "
        "see nvlddmkm in the System event log). Exiting cleanly instead of freezing; relaunch the viewer.\n";
    fprintf(stdout, banner, _deviceLostSite, elapsed / 1000.0);
    fprintf(stderr, banner, _deviceLostSite, elapsed / 1000.0);
    dumpDeviceFaultInfo();  // VK_EXT_device_fault: name the killer if the driver knows it
    fflush(stdout);
    fflush(stderr);
    // TerminateProcess (not exit/abort): atexit/DLL-detach paths touch the dead
    // device and can hang — the freeze this fix exists to remove.
    TerminateProcess(GetCurrentProcess(), 0xDE);
}

// TP device-lost arc: query VK_EXT_device_fault after a confirmed device loss.
// Distinguishes the two root classes this arc is chasing: a page fault
// (use-after-free → address + addressPrecision) vs a hang/TDR (fault counts
// often zero, vendor description says timeout). Valid to call ONLY once the
// device is lost; zero overhead the rest of the time.
void VulkanEngine::dumpDeviceFaultInfo(bool tail) {
    if (!_deviceFaultSupported || _ctx.device == VK_NULL_HANDLE) {   // [FAULTWIT 2026-12-03] say so: a silent return was a mute instrument
        for (FILE* out : {stderr, stdout})
            fprintf(out, "[DeviceFault] no fault info: %s\n", !_deviceFaultSupported ? "VK_EXT_device_fault not offered by this driver" : "no device");
        return;
    }
    auto pfnGetFault = reinterpret_cast<PFN_vkGetDeviceFaultInfoEXT>(
        vkGetDeviceProcAddr(_ctx.device, "vkGetDeviceFaultInfoEXT"));
    if (!pfnGetFault) {
        fprintf(stderr, "[DeviceFault] vkGetDeviceFaultInfoEXT not resolvable\n");
        return;
    }
    VkDeviceFaultCountsEXT counts = {};
    counts.sType = VK_STRUCTURE_TYPE_DEVICE_FAULT_COUNTS_EXT;
    if (pfnGetFault(_ctx.device, &counts, nullptr) < VK_SUCCESS) {
        fprintf(stderr, "[DeviceFault] count query failed\n");
        return;
    }
    std::vector<VkDeviceFaultAddressInfoEXT> addrs(counts.addressInfoCount);
    std::vector<VkDeviceFaultVendorInfoEXT> vendors(counts.vendorInfoCount);
    VkDeviceFaultInfoEXT info = {};
    info.sType = VK_STRUCTURE_TYPE_DEVICE_FAULT_INFO_EXT;
    info.pAddressInfos = addrs.empty() ? nullptr : addrs.data();
    info.pVendorInfos = vendors.empty() ? nullptr : vendors.data();
    counts.vendorBinarySize = 0;  // skip the opaque vendor blob
    if (pfnGetFault(_ctx.device, &counts, &info) < VK_SUCCESS) {
        fprintf(stderr, "[DeviceFault] info query failed\n");
        return;
    }
    fprintf(stderr, "[DeviceFault] description: %s | addressInfos=%u vendorInfos=%u\n",
            info.description, counts.addressInfoCount, counts.vendorInfoCount);
    fprintf(stdout, "[DeviceFault] description: %s | addressInfos=%u vendorInfos=%u\n",
            info.description, counts.addressInfoCount, counts.vendorInfoCount);
    uint64_t faultMemory = 0;
    for (uint32_t i = 0; i < counts.addressInfoCount; i++) {
        const auto& a = addrs[i];
        const char* kind = "?";
        switch (a.addressType) {
            case VK_DEVICE_FAULT_ADDRESS_TYPE_NONE_EXT: kind = "none"; break;
            case VK_DEVICE_FAULT_ADDRESS_TYPE_READ_INVALID_EXT: kind = "READ-INVALID"; break;
            case VK_DEVICE_FAULT_ADDRESS_TYPE_WRITE_INVALID_EXT: kind = "WRITE-INVALID"; break;
            case VK_DEVICE_FAULT_ADDRESS_TYPE_EXECUTE_INVALID_EXT: kind = "EXEC-INVALID"; break;
            case VK_DEVICE_FAULT_ADDRESS_TYPE_INSTRUCTION_POINTER_UNKNOWN_EXT: kind = "IP-UNKNOWN"; break;
            case VK_DEVICE_FAULT_ADDRESS_TYPE_INSTRUCTION_POINTER_INVALID_EXT: kind = "IP-INVALID"; break;
            case VK_DEVICE_FAULT_ADDRESS_TYPE_INSTRUCTION_POINTER_FAULT_EXT: kind = "IP-FAULT"; break;
            default: break;
        }
        fprintf(stderr, "[DeviceFault]   addr[%u]: %s at 0x%llx (precision 0x%llx)\n",
                i, kind, (unsigned long long)a.reportedAddress, (unsigned long long)a.addressPrecision);
        fprintf(stdout, "[DeviceFault]   addr[%u]: %s at 0x%llx (precision 0x%llx)\n",
                i, kind, (unsigned long long)a.reportedAddress, (unsigned long long)a.addressPrecision);
        // TDR-HUNT 2026-08-04: resolve the address against the VA binding ring.
        // An UNBIND hit on a READ-INVALID is the use-after-free, named.
        const uint64_t freedMem = gpufx::dumpAddressBindingsFor((uint64_t)a.reportedAddress,
                                                                (uint64_t)a.addressPrecision);
        if (freedMem && !faultMemory) faultMemory = freedMem;
    }
    // [UAF-WIT] name the freed block's last residents and whoever still names them.
    // [PIXUNION] at the first -4 (tail=false) noteDeviceLost already ran uafDumpAtFault(0): only a named block adds anything.
    if (tail || faultMemory) _resources.uafDumpAtFault(faultMemory);
    for (uint32_t i = 0; i < counts.vendorInfoCount; i++) {
        fprintf(stderr, "[DeviceFault]   vendor[%u]: %s (code 0x%llx data 0x%llx)\n",
                i, vendors[i].description,
                (unsigned long long)vendors[i].vendorFaultCode,
                (unsigned long long)vendors[i].vendorFaultData);
        fprintf(stdout, "[DeviceFault]   vendor[%u]: %s (code 0x%llx data 0x%llx)\n",
                i, vendors[i].description,
                (unsigned long long)vendors[i].vendorFaultCode,
                (unsigned long long)vendors[i].vendorFaultData);
    }

    // TDR-HUNT 2026-08-04: the other half of the answer. device_fault says WHERE
    // the GPU was and WHAT it touched; checkpoints say WHICH PASS was running.
    if (!tail) return;   // [PIXUNION] first -4: noteDeviceLost printed the checkpoint dump already
    gpufx::dumpAddressBindingSummary();
    gpufx::dumpCheckpoints(_ctx.graphicsQueue);
    gpufx::dumpGqwit("FATAL");
}

void VulkanEngine::recreateSurface() {
    // KVM recovery: destroy old surface and create a new one from stored HWND.
    // Called when vkAcquireNextImageKHR or vkQueuePresentKHR returns
    // VK_ERROR_SURFACE_LOST_KHR (display device changed, e.g. KVM switch).
    // Returns with _surfaceLost still true if recovery fails (will retry next frame).
    checkDeviceLostPolicy();  // TP device-lost arc: bounded — never spins forever
    if (!_windowHandle) {
        fprintf(stderr, "KVM recovery: no stored HWND, cannot recreate surface\n");
        return;  // _surfaceLost stays true, but no HWND means we can never recover
    }
    fprintf(stdout, "KVM recovery: recreating VkSurfaceKHR from HWND=%p\n", _windowHandle);

    // vkDeviceWaitIdle can return VK_ERROR_DEVICE_LOST during KVM — don't abort
    VkResult waitResult = ladder_gpu::device_wait_idle(_ctx.device);
    if (waitResult != VK_SUCCESS) {
        fprintf(stderr, "KVM recovery: vkDeviceWaitIdle returned %d — retrying next frame\n", (int)waitResult);
        if (waitResult == VK_ERROR_DEVICE_LOST) noteDeviceLost("recreateSurface/vkDeviceWaitIdle");
        return;  // _surfaceLost stays true, retry next frame
    }

    _shadowTickets.idle(true);
    // Tear down everything that depends on the surface
    cleanupSwapchain();
    if (_ctx.surface != VK_NULL_HANDLE) {
        vkDestroySurfaceKHR(_ctx.instance, _ctx.surface, nullptr);
        _ctx.surface = VK_NULL_HANDLE;
    }

    // Create fresh surface from the same child HWND — NOT using initSurface() because
    // that uses VK_CHECK which calls abort(). We need graceful failure here.
    VkWin32SurfaceCreateInfoKHR surfCI = {};
    surfCI.sType = VK_STRUCTURE_TYPE_WIN32_SURFACE_CREATE_INFO_KHR;
    surfCI.hwnd = static_cast<HWND>(_windowHandle);
    surfCI.hinstance = GetModuleHandle(nullptr);
    VkResult surfResult = vkCreateWin32SurfaceKHR(_ctx.instance, &surfCI, nullptr, &_ctx.surface);
    if (surfResult != VK_SUCCESS) {
        fprintf(stderr, "KVM recovery: vkCreateWin32SurfaceKHR returned %d — retrying next frame\n", (int)surfResult);
        _ctx.surface = VK_NULL_HANDLE;
        return;  // _surfaceLost stays true, retry next frame
    }

    // Figure out dimensions for swapchain recreation
    _pendingWidth = _swapchain.presentExtent().width;
    _pendingHeight = _swapchain.presentExtent().height;
    if (_pendingWidth == 0 || _pendingHeight == 0) {
        // Swapchain was cleaned up, use fallback from window rect
        RECT rc;
        if (GetClientRect(static_cast<HWND>(_windowHandle), &rc)) {
            _pendingWidth = static_cast<uint32_t>(rc.right - rc.left);
            _pendingHeight = static_cast<uint32_t>(rc.bottom - rc.top);
        }
    }
    _surfaceLost = false;
}

void VulkanEngine::recreateSwapchain() {
    if (_pendingWidth == 0 || _pendingHeight == 0) return;
    const VkResult shadowIdle=ladder_gpu::device_wait_idle(_ctx.device);
    _shadowTickets.idle(shadowIdle==VK_SUCCESS);
    if (shadowIdle!=VK_SUCCESS) { noteDeviceLost("recreateSwapchain idle"); return; }
    cleanupSwapchain();
    const VkExtent2D wanted = desiredRenderExtent(_pendingWidth, _pendingHeight);
    _swapchain.recreate(_pendingWidth, _pendingHeight, wanted.width, wanted.height);
    ensureRenderFinishedPerImage();   /* image count may have changed; device is idle here */

    // Recreate G-buffer at new size (also updates lighting descriptor set)
    _deferred.recreateOnResize(_swapchain.renderExtent(), _swapchain.depthImageView());
    _deferred.initFramebuffers(_swapchain.imageViews(), _swapchain.depthImageView(),
                               _swapchain.renderExtent());

    // Refresh borrowed G-buffer views before recreateOnResize rewrites descriptors.
    // cleanupGBuffer destroyed the old views; using them even briefly in a
    // descriptor update crashes the NVIDIA driver on the first window resize.
    _postProcess.setMeshHashView(_deferred.gbufMeshHashView());
    _postProcess.setMeshHashViewPrev(_deferred.gbufMeshHashViewPrev());
    // M9: Recreate HDR + bloom resources at new size
    _postProcess.recreateOnResize(_swapchain.renderExtent(), _swapchain.presentExtent(),
                                   _swapchain.depthImageView(),
                                   _swapchain.imageViews(), _deferred.lightingRenderPass(), _deferred.forwardRenderPass());
    _postProcess.setBloomSourceView(_deferred.gbufEmissiveView());

    // S44: Hi-Z occlusion culling resize
    _hiZ.recreateOnResize(_swapchain.renderExtent().width, _swapchain.renderExtent().height);

    _ssao.recreateOnResize(_swapchain.renderExtent().width, _swapchain.renderExtent().height);
    _deferred.setSSAOView(_ssao.aoOutputView());
    // [VOLUMETRIC V1] after _postProcess.recreateOnResize: it replaced the HDR view.
    if (_volumetric.isReady()) {
        _volumetric.recreateOnResize(_swapchain.renderExtent().width, _swapchain.renderExtent().height,
                                     _postProcess.hdrView(), _swapchain.depthImageView());
    }
    _upscale.recreateOnResize(_swapchain.renderExtent(), _swapchain.presentExtent());

    if (_overlay.isInitialized()) _overlay.recreateFramebuffers(
        _swapchain.overlayViews(), _swapchain.presentExtent());

    recreateHudFramebuffers();
    // PIN_ENGINE: cached secondary command buffers bake viewport/scissor state.
    // A live render-extent change must force their next use to re-record.
    _renderGraph.invalidateSecondaries();
    invalidateHudCache();
    _renderResolutionDirty = false;
    fprintf(stdout,
            "[RENDER-RES] achieved render=%ux%u present=%ux%u filter=%s "
            "motionVectors=absent jitter=absent\n",
            _swapchain.renderExtent().width, _swapchain.renderExtent().height,
            _swapchain.presentExtent().width, _swapchain.presentExtent().height,
            _upscale.filterName());
}

// SHADOW-QUALITY SLIDER (2026-08-04, yeuph feature request): live shadow-map re-tier.
//
// Why this can be a LIVE apply rather than apply-on-restart: every per-frame consumer
// of the shadow size already reads ShadowSystem::mapSize() at record time, not at
// init time — the render-graph pass extent, the importTexture width/height, and the
// viewport/scissor (which are DYNAMIC state, vkCmdSetViewport/vkCmdSetScissor). The
// PCF kernels in lighting.frag/forward.frag derive their texel step from
// textureSize(shadowMap, 0), so they follow automatically with no shader recompile.
// That leaves only four objects that are genuinely bound to the old size — image,
// memory, view, framebuffer — plus the descriptor writes that point at the view.
void VulkanEngine::setShadowQuality(uint32_t requestedSize) {
    if (_ctx.physicalDevice == VK_NULL_HANDLE || _ctx.device == VK_NULL_HANDLE) return;

    // Clamp against what the device can actually back. Vulkan guarantees 4096, so
    // only the 8192 "Ultra" tier can ever be clamped here; halve until it fits so an
    // unsupported request degrades to the next real tier instead of failing to create.
    VkPhysicalDeviceProperties props = {};
    vkGetPhysicalDeviceProperties(_ctx.physicalDevice, &props);
    uint32_t cap = props.limits.maxImageDimension2D;
    if (props.limits.maxFramebufferWidth  < cap) cap = props.limits.maxFramebufferWidth;
    if (props.limits.maxFramebufferHeight < cap) cap = props.limits.maxFramebufferHeight;

    uint32_t sz = requestedSize;
    while (sz > 1024 && sz > cap) sz /= 2;
    if (sz != requestedSize) {
        fprintf(stdout, "[SHADOW-RES] requested %u exceeds device cap %u — clamped to %u\n",
                requestedSize, cap, sz);
    }

    // No-op fast path: this is called on every slider notch AND once at startup, so
    // the common case must not idle the device.
    const uint32_t prevSize = ShadowSystem::mapSize();
    if (sz == prevSize) return;
    if (!opengirlSetShadowMapSize(sz)) return;   // off-tier / unchanged

    // The recreate destroys objects the in-flight frames may still be reading.
    const VkResult shadowIdle=ladder_gpu::device_wait_idle(_ctx.device);
    _shadowTickets.idle(shadowIdle==VK_SUCCESS);
    if (shadowIdle!=VK_SUCCESS) { noteDeviceLost("shadow-map resize idle"); return; }
    _shadow.recreateOnResize();
    _farShadow.recreateOnResize();
    _farShadowMapValid=false;

    // Re-point every descriptor that sampled the old shadow view/sampler. Binding 1
    // of the scene descriptor set layout is the shadow COMBINED_IMAGE_SAMPLER (see
    // DeferredRenderer::allocateSceneDescriptorSet). The HUD sets share that layout,
    // so they carry the same stale handle and must be rewritten too — missing them
    // would leave the HUD pass sampling a destroyed view.
    VkDescriptorImageInfo shadowInfo = {};
    shadowInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    shadowInfo.imageView   = _shadow.shadowView();
    shadowInfo.sampler     = _shadow.shadowSampler();

    VkWriteDescriptorSet writes[MAX_FRAMES_IN_FLIGHT * 2] = {};
    uint32_t n = 0;
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        const VkDescriptorSet sets[2] = { _sceneDescSet[i], _hudDescSet[i] };
        for (int s = 0; s < 2; s++) {
            if (sets[s] == VK_NULL_HANDLE) continue;
            writes[n].sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            writes[n].dstSet          = sets[s];
            writes[n].dstBinding      = 1;
            writes[n].descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            writes[n].descriptorCount = 1;
            writes[n].pImageInfo      = &shadowInfo;
            n++;
        }
    }
    if (n) vkUpdateDescriptorSets(_ctx.device, n, writes, 0, nullptr);
#ifdef JOINT_NATIVE_RECORDER
    if(n)jr::objectRecordDescriptors(_ctx.device,n,writes,0,nullptr);
#endif
    writeFarShadowDescriptors();

    // The new image is in UNDEFINED layout and holds no depth yet. Clearing this
    // makes the next frame import it as UNDEFINED and re-render the pass, instead of
    // promising the lighting pass a valid SHADER_READ_ONLY map that does not exist.
    _shadowMapValid = false;
    _farShadowMapValid = false;

    // MANDATORY, and subtle: the render graph keeps per-pass SECONDARY command
    // buffers keyed by pass name and replays them when scene reuse is on. The cached
    // "shadow" secondary has the OLD viewport/scissor baked into it (they are dynamic
    // state recorded into that buffer, not pipeline state). Replaying it against the
    // new, larger framebuffer would rasterise into only the old sub-rectangle — a
    // silently WRONG shadow map rather than a crash, which is exactly the kind of bug
    // that survives a smoke test. Force a re-record.
    _renderGraph.invalidateSecondaries();

    fprintf(stdout, "[SHADOW-RES] live re-tier complete: %u -> %u (%u descriptor writes)\n",
            prevSize, sz, n);
}

bool VulkanEngine::tryRecreateSwapchain() {
    // KVM-safe version: returns false on failure instead of calling abort().
    if (_pendingWidth == 0 || _pendingHeight == 0) return false;

    VkResult waitResult = ladder_gpu::device_wait_idle(_ctx.device);
    if (waitResult != VK_SUCCESS) {
        fprintf(stderr, "KVM recovery: vkDeviceWaitIdle failed in tryRecreateSwapchain: %d\n", (int)waitResult);
        return false;
    }

    _shadowTickets.idle(true);
    // cleanupSwapchain does cleanup only (no Vulkan calls that can fail fatally)
    cleanupSwapchain();

    // Use tryRecreate which returns false on failure instead of aborting
    const VkExtent2D wanted = desiredRenderExtent(_pendingWidth, _pendingHeight);
    if (!_swapchain.tryRecreate(_pendingWidth, _pendingHeight,
                                wanted.width, wanted.height)) {
        fprintf(stderr, "KVM recovery: swapchain tryRecreate failed\n");
        return false;
    }

    // Recreate G-buffer at new size (also updates lighting descriptor set)
    _deferred.recreateOnResize(_swapchain.renderExtent(), _swapchain.depthImageView());
    _deferred.initFramebuffers(_swapchain.imageViews(), _swapchain.depthImageView(),
                               _swapchain.renderExtent());

    // As in recreateSwapchain, replace borrowed views before descriptor updates.
    _postProcess.setMeshHashView(_deferred.gbufMeshHashView());
    _postProcess.setMeshHashViewPrev(_deferred.gbufMeshHashViewPrev());
    // M9: Recreate HDR + bloom resources at new size
    _postProcess.recreateOnResize(_swapchain.renderExtent(), _swapchain.presentExtent(),
                                   _swapchain.depthImageView(),
                                   _swapchain.imageViews(), _deferred.lightingRenderPass(), _deferred.forwardRenderPass());
    _postProcess.setBloomSourceView(_deferred.gbufEmissiveView());

    // S44: Hi-Z occlusion culling resize
    _hiZ.recreateOnResize(_swapchain.renderExtent().width, _swapchain.renderExtent().height);

    _ssao.recreateOnResize(_swapchain.renderExtent().width, _swapchain.renderExtent().height);
    _deferred.setSSAOView(_ssao.aoOutputView());
    // [VOLUMETRIC V1] after _postProcess.recreateOnResize: it replaced the HDR view.
    if (_volumetric.isReady()) {
        _volumetric.recreateOnResize(_swapchain.renderExtent().width, _swapchain.renderExtent().height,
                                     _postProcess.hdrView(), _swapchain.depthImageView());
    }
    _upscale.recreateOnResize(_swapchain.renderExtent(), _swapchain.presentExtent());

    if (_overlay.isInitialized()) _overlay.recreateFramebuffers(
        _swapchain.overlayViews(), _swapchain.presentExtent());

    recreateHudFramebuffers();
    _renderGraph.invalidateSecondaries();
    invalidateHudCache();
    _renderResolutionDirty = false;

    fprintf(stdout,
            "KVM recovery: targets successfully recreated render=%ux%u present=%ux%u\n",
            _swapchain.renderExtent().width, _swapchain.renderExtent().height,
            _swapchain.presentExtent().width, _swapchain.presentExtent().height);
    return true;
}

// ======================================================================
// M6: Frame submission API
// ======================================================================

void VulkanEngine::setImGuiEnabled(bool enabled) { _overlay.setEnabled(enabled); }
bool VulkanEngine::isImGuiEnabled() const { return _overlay.isEnabled(); }
FrameStats VulkanEngine::getFrameStats() const { return _overlay.getFrameStats(); }

// v2 Phase 2A.4: verification-harness atomic counter API.
// Host-coherent mmap — host writes/reads land directly on the GPU-visible buffer
// without explicit barriers, provided the caller has drained pending frames
// (vkDeviceWaitIdle) before reading.
void VulkanEngine::resetHoverPixelCount() {
    void* mapped = _resources.hoverPixelCounterMapped();
    if (mapped) *static_cast<uint32_t*>(mapped) = 0u;
}

uint32_t VulkanEngine::getHoverPixelCount() const {
    const void* mapped = _resources.hoverPixelCounterMapped();
    return mapped ? *static_cast<const uint32_t*>(mapped) : 0u;
}

// Walk the parallel hash vectors (post-submit, pre-cull-by-sortAndBatchDrawList).
// For each non-zero hash, project worldCenter to NDC and approximate screen-space
// area from worldRadius. Plain pinhole-projection approximation — sufficient for
// "largest near center" selection in the harness.
void VulkanEngine::getVisibleMeshHashes(uint32_t* outHashes, float* outScreenAreas,
                                         uint32_t* outCount, uint32_t maxCount) const {
    if (!outHashes || !outScreenAreas || !outCount) return;
    *outCount = 0;
    if (maxCount == 0) return;

    // proj[0][0] is the (0,0) entry of the projection matrix = f / aspect where
    // f = 1/tan(fov/2); proj[1][1] is f. View matrix transforms world → camera.
    auto projectArea = [this](float wx, float wy, float wz, float r,
                              float* outAreaApprox, float* outNdcX, float* outNdcY) -> bool {
        const float* view = _frameCamera.viewMatrix;
        const float* proj = _frameCamera.projMatrix;
        // world → camera (column-major view matrix; (V*p).w == 1 for affine)
        float cx = view[0]*wx + view[4]*wy + view[8] *wz + view[12];
        float cy = view[1]*wx + view[5]*wy + view[9] *wz + view[13];
        float cz = view[2]*wx + view[6]*wy + view[10]*wz + view[14];
        float depth = -cz;  // camera looks down -Z
        if (depth < 0.05f) return false;  // behind near plane
        // camera → clip (projection-space)
        float clipX = proj[0]*cx + proj[4]*cy + proj[8] *cz + proj[12];
        float clipY = proj[1]*cx + proj[5]*cy + proj[9] *cz + proj[13];
        float clipW = proj[3]*cx + proj[7]*cy + proj[11]*cz + proj[15];
        if (clipW <= 0.0f) return false;
        *outNdcX = clipX / clipW;
        *outNdcY = clipY / clipW;
        // screen-space radius ≈ proj[1][1] * r / depth; area ≈ π r_ss²
        float radiusNdc = proj[5] * r / depth;
        *outAreaApprox = 3.14159f * radiusNdc * radiusNdc;
        return true;
    };

    auto consider = [&](uint32_t hash, float wcx, float wcy, float wcz, float wr) {
        if (hash == 0u) return;
        if (*outCount >= maxCount) return;
        float area = 0.0f, ndcX = 0.0f, ndcY = 0.0f;
        if (!projectArea(wcx, wcy, wcz, wr, &area, &ndcX, &ndcY)) return;
        // Filter: must be inside the NDC center region |x|,|y|<0.8 — gives a
        // visually-prominent hover target away from screen edges.
        if (ndcX < -0.8f || ndcX > 0.8f || ndcY < -0.8f || ndcY > 0.8f) return;
        outHashes[*outCount] = hash;
        outScreenAreas[*outCount] = area;
        (*outCount)++;
    };

    // Opaque
    for (size_t i = 0; i < _opaqueDrawList.size() && i < _opaqueDrawHashes.size(); ++i) {
        const auto& dc = _opaqueDrawList[i];
        consider(_opaqueDrawHashes[i], dc.worldCenter[0], dc.worldCenter[1], dc.worldCenter[2], dc.worldRadius);
    }
    // Skinned opaque (avatars + rigged meshes — likely yeuph's primary hover targets)
    for (size_t i = 0; i < _skinnedOpaqueDrawList.size() && i < _skinnedOpaqueDrawHashes.size(); ++i) {
        const auto& sdc = _skinnedOpaqueDrawList[i];
        // SkinnedDrawCommand has modelMatrix but no explicit worldCenter — use the
        // model-matrix translation column + a conservative radius estimate.
        float tx = sdc.modelMatrix[12];
        float ty = sdc.modelMatrix[13];
        float tz = sdc.modelMatrix[14];
        const float skinnedRadiusEstimate = 1.5f;  // ~SL avatar bounding-sphere scale
        consider(_skinnedOpaqueDrawHashes[i], tx, ty, tz, skinnedRadiusEstimate);
    }
}

// [GOV-DRIFT] (lane-CLOUD FIX12 Amendment 2 item 3a, header 4F05D4EA). Default ON; OPENGIRL_GOV_FRESH_BASE=0 = master
// (any caller refreshes the cache on the 60-frame throttle; the texture manager resets its admission base on every
// 30-frame query). Same switch as texture_manager.cpp's govFreshBaseOn.
static bool vramFreshBaseOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_GOV_FRESH_BASE"); return !(e && e[0] == '0'); }();
    return v;
}

// S40 Phase 3 RCA: VRAM budget snapshot. Live driver-tracked usage + budget
// per heap when VK_EXT_memory_budget is enabled; falls back to heap.size
// (constant per-device) for budget when extension unavailable. Output MB.
//
// α-fix (per A/ checkpoint #3 ruling, 2026-04-30): throttled to once per 60
// frames + cached values returned between live queries. The first
// per-frame call to vkGetPhysicalDeviceMemoryProperties2 was costing
// ~hundreds of ms on NVIDIA kernel-mode → 62 % wall-fps regression at
// per-frame cadence. Cached staleness (≤ 60 frames) is acceptable since
// VRAM changes on second-scale, not frame-scale; trace CSV resolution
// for batch comparison is unaffected.
void VulkanEngine::queryVRAMStats(uint32_t* outDeviceUsageMB,
                                  uint32_t* outDeviceBudgetMB,
                                  uint32_t* outHostUsageMB,
                                  uint32_t* outHeapCount,
                                  VramQueryCaller caller) {
    if (_ctx.physicalDevice == VK_NULL_HANDLE) {
        if (outDeviceUsageMB)  *outDeviceUsageMB  = 0;
        if (outDeviceBudgetMB) *outDeviceBudgetMB = 0;
        if (outHostUsageMB)    *outHostUsageMB    = 0;
        if (outHeapCount)      *outHeapCount      = 0;
        return;
    }

    // S40 Phase 3 γ-probe gate: env var S40_DISABLE_VRAM_QUERY=1 makes the
    // function a pure no-op (zeros emitted to CSV stays stable, no Vulkan
    // call). Used to attribute residual α-fix overhead to Step 1 vs Step 1.5.
    {
        const char* gate = og_getenv("S40_DISABLE_VRAM_QUERY");
        if (gate && gate[0] == '1') {
            if (outDeviceUsageMB)  *outDeviceUsageMB  = 0;
            if (outDeviceBudgetMB) *outDeviceBudgetMB = 0;
            if (outHostUsageMB)    *outHostUsageMB    = 0;
            if (outHeapCount)      *outHeapCount      = 0;
            return;
        }
    }

    constexpr uint64_t QUERY_INTERVAL_FRAMES = 60;
    bool firstCall = (_vramCachedHeapCount == 0);
    const uint64_t frameCount = _frameCount.load(std::memory_order_relaxed);
    bool intervalElapsed = (frameCount >= _vramLastQueryFrame + QUERY_INTERVAL_FRAMES);

    // [GOV-DRIFT] item 3a (i). Once the texture manager has queried, it owns the refresh: its admission base is taken
    // in the same call as the reading, so a reading refreshed by the overlay or the frame-stats getter in between
    // would pair a newer pool with an older reading (the G1 stale base). Other callers read the cache, except the
    // fallback: a cache older than 120 frames (the TM is not running processQueue, e.g. the pre-session menu after a
    // logout) is refreshed by the next reader, still on hs-render, and counted apart. Cadence unchanged: the TM asks
    // every 30 frames, the cache refreshes on the 60-frame throttle as before.
    constexpr uint64_t FALLBACK_FRAMES = 120;
    // The TM's FIRST query refreshes too, so its first admission base pairs with a reading of the same instant (the
    // cache may hold a pre-session reading from up to 60 frames earlier).
    const bool isTm = caller == VramQueryCaller::TextureManager;
    if (isTm && !_vramTmSeen && vramFreshBaseOn()) intervalElapsed = true;
    if (isTm) _vramTmSeen = true;
    const bool tmOwns = _vramTmSeen && vramFreshBaseOn();
    bool fallback = false;
    if (!firstCall && !isTm && tmOwns) {
        fallback = frameCount >= _vramLastQueryFrame + FALLBACK_FRAMES;
        intervalElapsed = fallback;
    }

    if (firstCall || intervalElapsed) {
        const double tRefresh0 = skNowMs();
        if (_memoryBudgetSupported) {
            VkPhysicalDeviceMemoryBudgetPropertiesEXT budget = {};
            budget.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_BUDGET_PROPERTIES_EXT;
            VkPhysicalDeviceMemoryProperties2 props2 = {};
            props2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_PROPERTIES_2;
            props2.pNext = &budget;
            vkGetPhysicalDeviceMemoryProperties2(_ctx.physicalDevice, &props2);

            uint64_t devUse = 0, devBud = 0, hostUse = 0;
            uint32_t devMask = 0;
            for (uint32_t i = 0; i < props2.memoryProperties.memoryHeapCount; i++) {
                bool isDev = (props2.memoryProperties.memoryHeaps[i].flags
                              & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) != 0;
                if (isDev) {
                    devUse += budget.heapUsage[i];
                    devBud += budget.heapBudget[i];
                    devMask |= 1u << i;
                } else {
                    hostUse += budget.heapUsage[i];
                }
                // [GOV-YARDSTICK] the same reading, per heap (heap count <= VK_MAX_MEMORY_HEAPS by spec).
                _vramCachedHeapUsageMB[i]  = static_cast<uint32_t>(budget.heapUsage[i]  / (1024 * 1024));
                _vramCachedHeapBudgetMB[i] = static_cast<uint32_t>(budget.heapBudget[i] / (1024 * 1024));
            }
            _vramCachedDeviceUsageMB  = static_cast<uint32_t>(devUse  / (1024 * 1024));
            _vramCachedDeviceBudgetMB = static_cast<uint32_t>(devBud  / (1024 * 1024));
            _vramCachedHostUsageMB    = static_cast<uint32_t>(hostUse / (1024 * 1024));
            _vramCachedHeapCount      = props2.memoryProperties.memoryHeapCount;
            _vramCachedDeviceLocalMask = devMask;
            ++_vramCachedSerial;
        } else {
            // Fallback: heap.size only (no live usage from driver).
            VkPhysicalDeviceMemoryProperties props = {};
            vkGetPhysicalDeviceMemoryProperties(_ctx.physicalDevice, &props);
            uint64_t devSize = 0;
            for (uint32_t i = 0; i < props.memoryHeapCount; i++) {
                if (props.memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) {
                    devSize += props.memoryHeaps[i].size;
                }
            }
            _vramCachedDeviceUsageMB  = 0;
            _vramCachedDeviceBudgetMB = static_cast<uint32_t>(devSize / (1024 * 1024));
            _vramCachedHostUsageMB    = 0;
            _vramCachedHeapCount      = props.memoryHeapCount;
        }
        _vramLastQueryFrame = frameCount;
        _vramLastRefreshUs = static_cast<uint64_t>((skNowMs() - tRefresh0) * 1000.0 + 0.5);
        if (isTm)                ++_vramRefreshTmCum;
        else if (fallback)       ++_vramRefreshFallbackCum;
        else if (_vramTmSeen)    ++_vramRefreshOtherCum;    // only reachable with the opt-out (NEG)
        else                     ++_vramRefreshPreOwnCum;
    }

    if (outDeviceUsageMB)  *outDeviceUsageMB  = _vramCachedDeviceUsageMB;
    if (outDeviceBudgetMB) *outDeviceBudgetMB = _vramCachedDeviceBudgetMB;
    if (outHostUsageMB)    *outHostUsageMB    = _vramCachedHostUsageMB;
    if (outHeapCount)      *outHeapCount      = _vramCachedHeapCount;
}

// [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1). One call, one cached reading: the sums are queryVRAMStats' own outputs
// and the per-heap pair was filled in the same refresh loop, so old and new yardsticks can never come from two
// different driver readings. Adds no driver query (the throttle above decides when one happens).
bool VulkanEngine::queryVRAMHeap(uint32_t heapIndex, VramHeapReading* out, VramQueryCaller caller) {
    if (!out) return false;
    uint32_t sumU = 0, sumB = 0, heaps = 0;
    queryVRAMStats(&sumU, &sumB, nullptr, &heaps, caller);
    if (!_memoryBudgetSupported || heapIndex >= heaps || heapIndex >= VK_MAX_MEMORY_HEAPS) return false;
    out->sumUsedMB    = sumU;
    out->sumBudgetMB  = sumB;
    out->heapUsedMB   = _vramCachedHeapUsageMB[heapIndex];
    out->heapBudgetMB = _vramCachedHeapBudgetMB[heapIndex];
    out->heapCount    = heaps;
    uint32_t n = 0;
    for (uint32_t m = _vramCachedDeviceLocalMask; m; m &= m - 1) ++n;
    out->deviceLocalHeaps = n;
    out->serial = _vramCachedSerial;
    // Same rule as engineDefaultGetVramBudget: no live usage yet = no reading.
    return out->heapBudgetMB != 0 && out->heapUsedMB != 0;
}

VramRefreshStats VulkanEngine::vramRefreshStats() const {
    VramRefreshStats s;
    s.serial             = _vramCachedSerial;
    s.tmRefreshCum       = _vramRefreshTmCum;
    s.otherRefreshCum    = _vramRefreshOtherCum;
    s.fallbackRefreshCum = _vramRefreshFallbackCum;
    s.preOwnRefreshCum   = _vramRefreshPreOwnCum;
    s.lastRefreshUs      = _vramLastRefreshUs;
    s.liveBudget         = _memoryBudgetSupported;
    s.tmOwns             = _vramTmSeen && vramFreshBaseOn();
    return s;
}

void VulkanEngine::logVRAMSpotSample(const char* label) {
    if (_ctx.physicalDevice == VK_NULL_HANDLE) return;
    uint32_t devUseMB = 0, devBudMB = 0, hostUseMB = 0, heapCt = 0;

    if (_memoryBudgetSupported) {
        VkPhysicalDeviceMemoryBudgetPropertiesEXT budget = {};
        budget.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_BUDGET_PROPERTIES_EXT;
        VkPhysicalDeviceMemoryProperties2 props2 = {};
        props2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_PROPERTIES_2;
        props2.pNext = &budget;
        vkGetPhysicalDeviceMemoryProperties2(_ctx.physicalDevice, &props2);

        uint64_t devUse = 0, devBud = 0, hostUse = 0;
        for (uint32_t i = 0; i < props2.memoryProperties.memoryHeapCount; i++) {
            bool isDev = (props2.memoryProperties.memoryHeaps[i].flags
                          & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) != 0;
            if (isDev) {
                devUse += budget.heapUsage[i];
                devBud += budget.heapBudget[i];
            } else {
                hostUse += budget.heapUsage[i];
            }
        }
        devUseMB  = static_cast<uint32_t>(devUse  / (1024 * 1024));
        devBudMB  = static_cast<uint32_t>(devBud  / (1024 * 1024));
        hostUseMB = static_cast<uint32_t>(hostUse / (1024 * 1024));
        heapCt    = props2.memoryProperties.memoryHeapCount;
    } else {
        VkPhysicalDeviceMemoryProperties props = {};
        vkGetPhysicalDeviceMemoryProperties(_ctx.physicalDevice, &props);
        uint64_t devSize = 0;
        for (uint32_t i = 0; i < props.memoryHeapCount; i++) {
            if (props.memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) {
                devSize += props.memoryHeaps[i].size;
            }
        }
        devBudMB = static_cast<uint32_t>(devSize / (1024 * 1024));
        heapCt   = props.memoryHeapCount;
    }
    fprintf(stdout,
            "[S40-VRAM-SPOT-%s] frame=%llu devUseMB=%u devBudMB=%u hostUseMB=%u heapCt=%u\n",
            label ? label : "?", static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
            devUseMB, devBudMB, hostUseMB, heapCt);
    fflush(stdout);
}

void VulkanEngine::beginFrame() {
    // P12e: Draw list clearing moved to clearDrawLists() — called explicitly
    // by the app layer only when new draws are available. This prevents blank
    // flashes when submitScene() has no objects for a frame (network tick gap).
    if (_engineThreadDepth == 2) _callerFrameInputs.cameraSet = false;
    else _cameraSet = false;
    _frameWarnings = {};  // P8b-1: Reset warnings

    // S2g-ES.2 NOTE: the per-frame fed-set reset does NOT live here. The Haskell frame
    // feeds (Renderer_AnimUnitRun, pokePhase 31) run BEFORE beginFrame (pokePhase 42)
    // in the same iteration — a reset here wipes the whole frame's feed accumulation
    // pre-dispatch (the es2auth1 zero-feed regression). The reset lives in
    // Renderer_AnimUnitFrameBoundary (renderer_end_frame), which runs once per frame
    // AFTER endFrame returns — covering the early-return paths (swapchain recreate /
    // surface lost / acquire fail) that would otherwise leak stale feeds/marks.

    // P12c: Reset UIRenderer draw list here (before bridge capture window),
    // not in submitAndPresent (after bridge capture). The fence wait in
    // prepareFrame() — always called before beginFrame — ensures the
    // descriptor pool for this frame slot is safe to reset.
    _uiRenderer.beginFrame(_currentFrame);

    // BLINK-CATCHER: latch the Haskell frame number for this slot HERE, on the render
    // thread, immediately before the ImGui NewFrame that burns it into the image. The
    // capture hook in submitAndPresent runs on the ENGINE thread, up to one Haskell
    // iteration later, so it must stamp this latch and not the live counter. PIN_RENDER.
    blink::LatchFrame((uint32_t)_currentFrame);

    // M8: ImGui new frame
    _overlay.beginFrame();
}

// ---------------------------------------------------------------------------
// Session-42 TAM Warm-tier S3.5: tier-transition copy batch driver.
//
// Render-thread-only. Called from mesh_cache.cpp's drain function after it
// pulls up to (demote_budget + promote_budget) entries from the tier
// transition queues. Allocates target slots in the destination atlas + records
// device↔host vkCmdCopyBuffer for each in a single-time command buffer batch
// (mirrors ResourceManager::processPendingAtlasCopies pattern in style + safety
// at resource_manager.cpp:916). One queue submit + one wait per drain; cost
// dominated by the wait (~1-3ms typical), bounded by the per-frame budget
// (default 8 demotes + 4 promotes = 24 vkCmdCopyBuffer records max per call).
//
// Per-entry semantics:
//   - Look up source InternalBuffer via _resources.getInternalBuffer; require
//     isAtlasSuballoc (TAM Warm-tier only operates on atlas-backed meshes).
//   - Allocate destination slot via _resources.allocAtlasSlotForTier with
//     same size + the host/device flag matching the transition direction.
//   - Append vkCmdCopyBuffer descriptor (src_buf, src_off, dst_buf, dst_off,
//     size) to the batch list.
//   - On allocation failure, set result = -1 + out handles INVALID_BUFFER;
//     caller skips swap for that mesh (it stays in IN_TRANSIT until the next
//     drain tries again with hopefully-freed atlas headroom).
//
// After single-time-commands completes (all copies done), caller swaps each
// MeshBuffersC's vb/ib to the new handles + FIF-defers free of the old ones
// via Renderer_DestroyBuffer + finalizes tier_state to the target state.
// ---------------------------------------------------------------------------
void VulkanEngine::tierProcessTransitions(TierTransitionEntry_RAW* entries, uint32_t count) {
    if (count == 0 || !entries) return;

    /* ASYNC REWORK (2026-06-07): no longer records/submits a copy here. Per entry
     * this allocates the dst atlas slot and ENQUEUES the device<->host copy into
     * ResourceManager::_pendingTierCopies. The copy is recorded into the per-frame
     * command buffer (recordPendingTierCopies, called from endFrame) and rides the
     * frame submit; the mesh-cache drain defers the handle-swap + tier finalize to
     * the FIF-gated finalize drain. No vkQueueWaitIdle (the old full-queue stall). */
    for (uint32_t i = 0; i < count; ++i) {
        TierTransitionEntry_RAW& e = entries[i];
        e.result = -1;
        e.vertex_buffer_out = INVALID_BUFFER;
        e.index_buffer_out = INVALID_BUFFER;

        auto* vbSrc = _resources.getInternalBuffer(e.vertex_buffer_in);
        auto* ibSrc = _resources.getInternalBuffer(e.index_buffer_in);
        if (!vbSrc || !ibSrc) continue;
        if (!vbSrc->isAtlasSuballoc || !ibSrc->isAtlasSuballoc) continue;

        /* Capture src VkBuffer + offset + size BY VALUE before allocAtlasSlotForTier:
         * the alloc can push_back-realloc the buffer pool and dangle vbSrc/ibSrc, and
         * the copy descriptor now OUTLIVES this call (it sits in _pendingTierCopies
         * until the next endFrame). Store the atlas's own stable VkBuffer, never an
         * InternalBuffer*-derived value read after a realloc. */
        const VkBuffer vbSrcBuf = vbSrc->buffer;
        const uint32_t vbSrcOff = vbSrc->atlasOffset;
        const uint32_t vbSize   = vbSrc->size;
        const SkinPositionRecord position16 = vbSrc->position16;
        const uint32_t skinnedVerts = vbSrc->skinnedVerts;   // VQUANT ledger rides the copy
        const VkBuffer ibSrcBuf = ibSrc->buffer;
        const uint32_t ibSrcOff = ibSrc->atlasOffset;
        const uint32_t ibSize   = ibSrc->size;

        const bool toHost = (e.to_host != 0);

        // Leak-fix (2026-06-25) Step 4 — host→host demote skip-guard. A cold-load-
        // spilled mesh (resource_manager.cpp Step 1) is born on the HOST atlas yet
        // tier_state=HOT. When device-atlas pressure later ages it out, a HOT→WARM
        // demote (toHost=true) would try to copy host→host into a fresh host slot —
        // a wasted (and slot-doubling) self-copy. If the source already lives on the
        // host atlas, the demote is pure metadata: keep the SAME handle (no new
        // slot, no vkCmdCopyBuffer) and report success so the caller CASes the
        // tier_state HOT→WARM, identical to the UMA metadata-only path. This is the
        // one genuinely-new bit of logic the spill design calls for (Step 4).
        if (toHost && _resources.isHostAtlasBuffer(vbSrcBuf) &&
                      _resources.isHostAtlasBuffer(ibSrcBuf)) {
            e.vertex_buffer_out = e.vertex_buffer_in;   // unchanged — already host-resident
            e.index_buffer_out  = e.index_buffer_in;
            e.result = 0;                               // success: metadata-only demote
            continue;
        }

        BufferHandle vbDst = _resources.allocAtlasSlotForTier(BufferType::Vertex, vbSize, toHost);
        if (vbDst == INVALID_BUFFER) continue;
        BufferHandle ibDst = _resources.allocAtlasSlotForTier(BufferType::Index, ibSize, toHost);
        if (ibDst == INVALID_BUFFER) {
            // Vertex slot allocated but index failed — return vertex slot so we
            // don't leak under partial-alloc.
            _resources.destroyBuffer(vbDst);
            continue;
        }

        // Resolve dst AFTER both allocs (so no further alloc dangles them) and use
        // immediately — enqueueTierCopy captures the VkBuffer/offsets by value.
        auto* vbDstBuf = _resources.getInternalBuffer(vbDst);
        auto* ibDstBuf = _resources.getInternalBuffer(ibDst);
        if (!vbDstBuf || !ibDstBuf) {
            _resources.destroyBuffer(vbDst);
            _resources.destroyBuffer(ibDst);
            continue;
        }

        vbDstBuf->position16 = position16;
        if (skinnedVerts) { _resources.skinVqNoteLive(vbDst, skinnedVerts, vbSize); _resources.skinVqShareTwin(e.vertex_buffer_in, vbDst); }
        _resources.enqueueTierCopy(vbSrcBuf, vbSrcOff, vbDstBuf->buffer, vbDstBuf->atlasOffset, vbSize);
        _resources.enqueueTierCopy(ibSrcBuf, ibSrcOff, ibDstBuf->buffer, ibDstBuf->atlasOffset, ibSize);

        e.vertex_buffer_out = vbDst;
        e.index_buffer_out  = ibDst;
        e.result = 0;
    }
}

void VulkanEngine::clearDrawLists() {
    EngineFrameJob* input = _engineThreadDepth == 2 ? &_callerFrameInputs : nullptr;
    auto& opaque = input ? input->opaqueDrawList : _opaqueDrawList;
    auto& transparent = input ? input->transparentDrawList : _transparentDrawList;
    auto& skinnedOpaque = input ? input->skinnedOpaqueDrawList : _skinnedOpaqueDrawList;
    auto& skinnedTransparent = input ? input->skinnedTransparentDrawList : _skinnedTransparentDrawList;
    auto& opaqueHashes = input ? input->opaqueDrawHashes : _opaqueDrawHashes;
    auto& transparentHashes = input ? input->transparentDrawHashes : _transparentDrawHashes;
    auto& skinnedOpaqueHashes = input ? input->skinnedOpaqueDrawHashes : _skinnedOpaqueDrawHashes;
    auto& skinnedTransparentHashes = input ? input->skinnedTransparentDrawHashes : _skinnedTransparentDrawHashes;
    // When scene graph is active + committed, preserve scene draws in the
    // engine lists. Only strip manually-appended draws (ground plane, etc.)
    // by truncating to committed counts. Saves ~0.1ms memcpy on clean frames
    // where endFrame() can skip the re-insert entirely.
    if (_engineThreadDepth != 2 && _sceneGraph.isActive() && _sceneGraph.isCommitted()) {
        opaque.resize(_sceneGraph.committedOpaque().size());
        transparent.resize(_sceneGraph.committedTransparent().size());
        skinnedOpaque.resize(_sceneGraph.committedSkinnedOpaque().size());
        skinnedTransparent.resize(_sceneGraph.committedSkinnedTransparent().size());
        // v2 Phase 2A Pivot B: keep hash vectors parallel to draw vectors.
        opaqueHashes.resize(opaque.size(), 0u);
        transparentHashes.resize(transparent.size(), 0u);
        skinnedOpaqueHashes.resize(skinnedOpaque.size(), 0u);
        skinnedTransparentHashes.resize(skinnedTransparent.size(), 0u);
    } else {
        opaque.clear(); transparent.clear(); skinnedOpaque.clear(); skinnedTransparent.clear();
        opaqueHashes.clear(); transparentHashes.clear();
        skinnedOpaqueHashes.clear(); skinnedTransparentHashes.clear();
    }
    // Always clear non-scene lists (resubmitted every frame)
    (input ? input->terrainDrawList : _terrainDrawList).clear();
    (input ? input->waterDrawList : _waterDrawList).clear();
    (input ? input->hudDrawList : _hudDrawList).clear();
    (input ? input->frameLights : _frameLights).clear();
    if (input) input->hudCameraSet = false; else _hudCameraSet = false;
    // Reset reuse flags — Haskell must explicitly request reuse each frame
    if (input) { input->reuseScene = false; input->hudReuseRequested = false; }
    else { _renderGraph.setReuseScene(false); _hudReuseRequested = false; }
}

void VulkanEngine::clearSceneDraws() {
    if (_engineThreadDepth == 2) {
        auto& b = _callerFrameInputs;
        b.opaqueDrawList.clear(); b.transparentDrawList.clear();
        b.skinnedOpaqueDrawList.clear(); b.skinnedTransparentDrawList.clear();
        b.opaqueDrawHashes.clear(); b.transparentDrawHashes.clear();
        b.skinnedOpaqueDrawHashes.clear(); b.skinnedTransparentDrawHashes.clear();
        b.invalidateBatchCache = true;
        return;
    }
    _opaqueDrawList.clear();
    _transparentDrawList.clear();
    _skinnedOpaqueDrawList.clear();
    _skinnedTransparentDrawList.clear();
    _opaqueDrawHashes.clear();
    _transparentDrawHashes.clear();
    _skinnedOpaqueDrawHashes.clear();
    _skinnedTransparentDrawHashes.clear();
    _batchCacheValid = false;
}

extern std::recursive_mutex g_engineResourceMutex;
namespace {
struct ShadowPinnedOwners {
    ResourceManager& rm;
    std::vector<BufferHandle> buffers;
    std::vector<MaterialHandle> materials;
    std::vector<TextureHandle> textures;
    std::unordered_set<BufferHandle> seenBuffers;
    std::unordered_set<MaterialHandle> seenMaterials;
    std::unordered_set<MaterialHandle> invalidMaterials;
    std::unordered_set<TextureHandle> seenTextures;
    explicit ShadowPinnedOwners(ResourceManager& r):rm(r){}
    ~ShadowPinnedOwners() {
        std::lock_guard<std::recursive_mutex> lock(g_engineResourceMutex);
        // The allocation owner, not a copied handle, is retained until this
        // destructor runs after the submitted slot's successful fence/idle.
        for (auto h:textures) rm.unpinShadowTexture(h);
        for (auto h:materials) rm.unpinShadowMaterial(h);
        for (auto h:buffers) rm.unpinShadowBuffer(h);
    }
    bool buffer(BufferHandle h) {
        if (h==INVALID_BUFFER) return false;
        if (seenBuffers.count(h)) return true;
        if (!rm.pinShadowBuffer(h)) return false;
        seenBuffers.insert(h); buffers.push_back(h); return true;
    }
    bool texture(TextureHandle h) {
        if (h==INVALID_TEXTURE) return true;
        if (seenTextures.count(h)) return true;
        if (!rm.pinShadowTexture(h)) return false;
        seenTextures.insert(h); textures.push_back(h); return true;
    }
    bool material(MaterialHandle h) {
        if (h==INVALID_MATERIAL) return false;
        if (invalidMaterials.count(h)) return false;
        if (seenMaterials.count(h)) return true;
        if (!rm.pinShadowMaterial(h)) return false;
        seenMaterials.insert(h); materials.push_back(h);
        auto* m=rm.getMaterial(h);
        if (!m) { invalidMaterials.insert(h); return false; }
        const auto& p=m->params;
        const TextureHandle tex[] = {
            p.albedoTexture,p.normalTexture,p.metallicRoughnessTexture,p.emissiveTexture,
            p.clearcoatTexture,p.clearcoatRoughnessTexture,p.clearcoatNormalTexture,
            p.transmissionTexture,p.thicknessTexture
        };
        for (auto t:tex) if (!texture(t)) { invalidMaterials.insert(h); return false; }
        return true;
    }
    bool draw(const DrawCommand& d) {
        return buffer(d.vertexBuffer) && buffer(d.indexBuffer) && material(d.material);
    }
    bool draw(const SkinnedDrawCommand& d) {
        return buffer(d.vertexBuffer) && buffer(d.indexBuffer) && material(d.material)
            && d.jointCount>0 && d.jointMatrices!=nullptr;
    }
};
}
extern "C" uint64_t engine_shadow_pose_generation_native();
extern "C" uint64_t engine_shadow_geometry_generation_native();
bool VulkanEngine::hasCurrentShadowSource(uint64_t scene,uint64_t transform,uint64_t pose,float object,float avatar) const {
    return _shadowCurrentSource && _shadowCurrentSource->current(
        scene,transform,pose,_resources.shadowResourceRevision(),
        engine_shadow_geometry_generation_native(),object,avatar);
}
extern "C" void engine_build_shadow_source_native(const CameraParams*,uint32_t);
const ShadowSourcePacket* VulkanEngine::shadowSourceForPreparation() {
    auto current=[this](const ShadowSourcePacket* p) {
        return p && p->current(scene_get_generation(),scene_get_transform_generation(),
                               engine_shadow_pose_generation_native(),
                               _resources.shadowResourceRevision(),
                               engine_shadow_geometry_generation_native(),
                               _shadowRangePolicy.objectEffective,
                               _shadowRangePolicy.avatarEffective)
            && std::memcmp(p->cameraPosition,_frameCamera.position,
                           sizeof(p->cameraPosition))==0;
    };
    if (!current(_shadowCurrentSource.get())) {
        _shadowCurrentSource.reset();
        _shadowTickets.cancelUnrecorded();
        return nullptr;
    }
    if (!_shadowTickets.hasPending()) {
        auto ticket=std::make_unique<ShadowTicketLifecycle<MAX_FRAMES_IN_FLIGHT>::Ticket>();
        ticket->sourceGeneration=_shadowCurrentSource->sceneGeneration;
        ticket->source=_shadowCurrentSource;
        if (!_shadowTickets.stage(std::move(ticket))) return nullptr;
    }
    const auto* p=_shadowTickets.peekPending();
    if (!current(p)) {
        _shadowTickets.cancelUnrecorded();
        return nullptr;
    }
    return _shadowTickets.peekPending();
}
const ShadowSourcePacket* VulkanEngine::shadowSourceForRecording() {
    return shadowSourceForPreparation() ? _shadowTickets.sourceForRecord() : nullptr;
}
bool VulkanEngine::stageShadowSourcePacket(ShadowSourcePacket&& packet) {
    if (_shadowTickets.uncertain()) return false;
    if (packet.geometryRevision!=engine_shadow_geometry_generation_native()) return false;
    if (_shadowTickets.hasPending() && !_shadowTickets.cancelUnrecorded()) return false;
    // CallerMutationBarrier serializes this native-only handoff against the
    // engine frame lane. The source already checks scene/xform/pose revisions.
    auto source=std::make_shared<ShadowSourcePacket>(std::move(packet));
    source->fixPalettePointers();
    source->resourceRevision=_resources.shadowResourceRevision();
    auto owners=std::make_shared<ShadowPinnedOwners>(_resources);
    auto retainReady=[&](auto& draws) {
        const auto oldSize=draws.size();
        draws.erase(std::remove_if(draws.begin(),draws.end(),
            [&](const auto& d){ return !owners->draw(d); }),draws.end());
        source->gaps += static_cast<uint32_t>(oldSize-draws.size());
        source->missing += static_cast<uint32_t>(oldSize-draws.size());
    };
    retainReady(source->staticDraws);
    retainReady(source->alphaDraws);
    retainReady(source->skinnedDraws);
    retainReady(source->terrainDraws);
    source->ownerLease=owners;
    // No ticket exists until a dirty map actually records. Source replacements
    // between shadow frames cannot strand a pending, unrecorded ticket.
    _shadowCurrentSource=source;
    return true;
}

void VulkanEngine::submitDraws(const DrawCommand* commands, uint32_t count) {
    auto& opaque = _engineThreadDepth == 2 ? _callerFrameInputs.opaqueDrawList : _opaqueDrawList;
    auto& transparent = _engineThreadDepth == 2 ? _callerFrameInputs.transparentDrawList : _transparentDrawList;
    auto& opaqueHashes = _engineThreadDepth == 2 ? _callerFrameInputs.opaqueDrawHashes : _opaqueDrawHashes;
    auto& transparentHashes = _engineThreadDepth == 2 ? _callerFrameInputs.transparentDrawHashes : _transparentDrawHashes;
    for (uint32_t i = 0; i < count; i++) {
        if (commands[i].renderLayer == RenderLayer::Transparent) {
            transparent.push_back(commands[i]); transparentHashes.push_back(0u);
        } else {
            opaque.push_back(commands[i]); opaqueHashes.push_back(0u);
        }
    }
    if (_engineThreadDepth == 2) _callerFrameInputs.invalidateBatchCache = true;
    else _batchCacheValid = false;
    // (reuseScene is reset in clearDrawLists; skipSceneRebuild sets it true)
}

// v2 Phase 2A Pivot B (2026-05-13): parallel hash array variant.
// hashes[i] corresponds to commands[i] 1:1. Split by renderLayer keeps both arrays parallel.
void VulkanEngine::submitDrawsWithHashes(const DrawCommand* commands, const uint32_t* hashes, uint32_t count) {
    auto& opaque = _engineThreadDepth == 2 ? _callerFrameInputs.opaqueDrawList : _opaqueDrawList;
    auto& transparent = _engineThreadDepth == 2 ? _callerFrameInputs.transparentDrawList : _transparentDrawList;
    auto& opaqueHashes = _engineThreadDepth == 2 ? _callerFrameInputs.opaqueDrawHashes : _opaqueDrawHashes;
    auto& transparentHashes = _engineThreadDepth == 2 ? _callerFrameInputs.transparentDrawHashes : _transparentDrawHashes;
    for (uint32_t i = 0; i < count; i++) {
        uint32_t h = hashes ? hashes[i] : 0u;
        if (commands[i].renderLayer == RenderLayer::Transparent) {
            transparent.push_back(commands[i]); transparentHashes.push_back(h);
        } else {
            opaque.push_back(commands[i]); opaqueHashes.push_back(h);
        }
    }
    if (_engineThreadDepth == 2) _callerFrameInputs.invalidateBatchCache = true;
    else _batchCacheValid = false;
}

void VulkanEngine::submitSkinnedDraws(const SkinnedDrawCommand* commands, uint32_t count) {
    auto& opaque = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedOpaqueDrawList : _skinnedOpaqueDrawList;
    auto& transparent = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedTransparentDrawList : _skinnedTransparentDrawList;
    auto& opaqueHashes = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedOpaqueDrawHashes : _skinnedOpaqueDrawHashes;
    auto& transparentHashes = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedTransparentDrawHashes : _skinnedTransparentDrawHashes;
    for (uint32_t i = 0; i < count; i++) {
        if (commands[i].renderLayer == RenderLayer::Transparent) {
            transparent.push_back(commands[i]); transparentHashes.push_back(0u);
        } else {
            opaque.push_back(commands[i]); opaqueHashes.push_back(0u);
        }
    }
}

// v2 Phase 2A Pivot B: parallel hash array variant for skinned.
void VulkanEngine::submitSkinnedDrawsWithHashes(const SkinnedDrawCommand* commands, const uint32_t* hashes, uint32_t count) {
    auto& opaque = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedOpaqueDrawList : _skinnedOpaqueDrawList;
    auto& transparent = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedTransparentDrawList : _skinnedTransparentDrawList;
    auto& opaqueHashes = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedOpaqueDrawHashes : _skinnedOpaqueDrawHashes;
    auto& transparentHashes = _engineThreadDepth == 2 ? _callerFrameInputs.skinnedTransparentDrawHashes : _skinnedTransparentDrawHashes;
    for (uint32_t i = 0; i < count; i++) {
        uint32_t h = hashes ? hashes[i] : 0u;
        if (commands[i].renderLayer == RenderLayer::Transparent) {
            transparent.push_back(commands[i]); transparentHashes.push_back(h);
        } else {
            opaque.push_back(commands[i]); opaqueHashes.push_back(h);
        }
    }
}

void VulkanEngine::submitTerrainDraws(const DrawCommand* commands, uint32_t count) {
    auto& terrain = _engineThreadDepth == 2 ? _callerFrameInputs.terrainDrawList : _terrainDrawList;
    const CameraParams& camera = _engineThreadDepth == 2 ? _callerFrameInputs.frameCamera : _frameCamera;
    const bool cameraSet = _engineThreadDepth == 2 ? _callerFrameInputs.cameraSet : _cameraSet;
    // Terrain distance cull (yeuph 2026-06-18): drop patches beyond the Haskell-configured
    // draw distance (gsDrawDistance, pushed per frame via setTerrainDrawDistance). This is the
    // SINGLE per-frame cull point — _terrainDrawList is cleared each frame (clearDrawLists) and
    // refilled here, so both the cache-hit fast path (updateTransformSSBO) and the full rebuild
    // see the filtered set. The cull is distSq-only = ANGLE-INDEPENDENT, so it can NEVER cause
    // the rotation blink (do NOT re-add the single-point Hi-Z terrain occlusion test).
    // Before the first camera set (frame 0), draw everything so terrain is never all-culled.
    if (!cameraSet) {
        for (uint32_t i = 0; i < count; i++) {
            terrain.push_back(commands[i]);
        }
        return;
    }
    const float cx = camera.position[0];
    const float cy = camera.position[1];
    const float cz = camera.position[2];
    const float ddSq = _terrainDrawDistance * _terrainDrawDistance;
    for (uint32_t i = 0; i < count; i++) {
        const float dx = commands[i].worldCenter[0] - cx;
        const float dy = commands[i].worldCenter[1] - cy;
        const float dz = commands[i].worldCenter[2] - cz;
        if (dx * dx + dy * dy + dz * dz <= ddSq) {
            terrain.push_back(commands[i]);
        }
    }
}

void VulkanEngine::submitWaterDraws(const DrawCommand* commands, uint32_t count) {
    auto& draws = _engineThreadDepth == 2 ? _callerFrameInputs.waterDrawList : _waterDrawList;
    for (uint32_t i = 0; i < count; i++) {
        draws.push_back(commands[i]);
    }
}

void VulkanEngine::submitHudDraws(const DrawCommand* commands, uint32_t count) {
    auto& draws = _engineThreadDepth == 2 ? _callerFrameInputs.hudDrawList : _hudDrawList;
    for (uint32_t i = 0; i < count; i++) {
        draws.push_back(commands[i]);
    }
    // (HUD reuse flags reset in clearDrawLists; skipHudRebuild sets them)
}

void VulkanEngine::skipHudRebuild() {
    if (_engineThreadDepth == 2) {
        _callerFrameInputs.hudReuseRequested = true;
        _callerFrameInputs.hudCameraSet = true;
        return;
    }
    _hudReuseRequested = true;
    _hudCameraSet = true;
}

void VulkanEngine::invalidateHudCache() {
    // [NFLIGHT-2026-08-11] same class as RenderGraph::invalidateSecondaries --
    // the declaration was derived (= {}) but this reset stayed unrolled 0/1.
    // Dead today (canReuse is hardcoded false and _hudSecondaryValid is never
    // read) but it would rot silently at clock=3. Byte-identical at clock=2.
    for (int f = 0; f < MAX_FRAMES_IN_FLIGHT; ++f) _hudSecondaryValid[f] = false;
}

void VulkanEngine::skipSceneRebuild() {
    // Request reuse of cached render graph secondary command buffers.
    // Draw lists stay empty (cleared by clearDrawLists); the engine will
    // re-execute previously recorded per-pass secondaries with current UBOs.
    if (_engineThreadDepth == 2) _callerFrameInputs.reuseScene = true;
    else _renderGraph.setReuseScene(true);
}

void VulkanEngine::skipOverlayRebuild() {
    if (_engineThreadDepth == 2) _callerFrameInputs.skipOverlay = true;
    else _skipOverlay = true;
}

// ======================================================================
// GPU-driven Phase 1: Surgical transform SSBO updates
// ======================================================================

void VulkanEngine::updateTransform(uint32_t transformIndex, const float modelMatrix[16]) {
    if (transformIndex >= _transformCount || transformIndex >= MAX_TRANSFORMS) return;
    float* ssboData = static_cast<float*>(_resources.transformSSBOMapped());
    memcpy(&ssboData[transformIndex * 16], modelMatrix, sizeof(float) * 16);
    if (transformIndex >= _ssbChgLo[_currentFrame] && transformIndex < _ssbChgHi[_currentFrame])
        _ssbChgHi[_currentFrame] = 0;   // [SSB-CHG] a foreign write inside the shadowed rows: shadow f is void
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::transformWrite(_currentFrame,jr::bits(_resources.jointTransformSource(_currentFrame)),
        jr::bits(_resources.jointTransformDestination(_currentFrame)),transformIndex,modelMatrix,1));
#endif
}

void VulkanEngine::updateTransformsBatch(const uint32_t* indices, const float* matrices, uint32_t count) {
    float* ssboData = static_cast<float*>(_resources.transformSSBOMapped());
    for (uint32_t i = 0; i < count; i++) {
        uint32_t idx = indices[i];
        if (idx >= _transformCount || idx >= MAX_TRANSFORMS) continue;
        memcpy(&ssboData[idx * 16], &matrices[i * 16], sizeof(float) * 16);
        if (idx >= _ssbChgLo[_currentFrame] && idx < _ssbChgHi[_currentFrame])
            _ssbChgHi[_currentFrame] = 0;   // [SSB-CHG] see updateTransform
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::transformWrite(_currentFrame,jr::bits(_resources.jointTransformSource(_currentFrame)),
        jr::bits(_resources.jointTransformDestination(_currentFrame)),idx,&matrices[i * 16],1));
#endif
    }
}

uint32_t VulkanEngine::getDrawTransformMap(uint32_t* outIndices, uint32_t maxCount) const {
    uint32_t count = static_cast<uint32_t>(_drawToTransformMap.size());
    if (count > maxCount) count = maxCount;
    if (count > 0) {
        memcpy(outIndices, _drawToTransformMap.data(), count * sizeof(uint32_t));
    }
    return count;
}

void VulkanEngine::setHudCamera(const float view[16], const float proj[16], const float pos[3]) {
    CameraParams& camera = _engineThreadDepth == 2 ? _callerFrameInputs.hudCamera : _hudCamera;
    memcpy(camera.viewMatrix, view, sizeof(float) * 16);
    memcpy(camera.projMatrix, proj, sizeof(float) * 16);
    memcpy(camera.position, pos, sizeof(float) * 3);
    if (_engineThreadDepth == 2) _callerFrameInputs.hudCameraSet = true;
    else _hudCameraSet = true;
}

void VulkanEngine::setCamera(const CameraParams& camera) {
    /* [SELECTOR 09-23] the ladder budget selector's view of the presented frame (output size, render height, the
     * RCAS sharpen, proj[1][1] = 1/tan(vfov/2)); relaxed atomics, read by the draw builder's selector. */
    ladder_pool::set_present(_swapchain.presentExtent().width, _swapchain.presentExtent().height,
                             _swapchain.renderExtent().height, _upscale.isEnabled(), camera.projMatrix[5]);
    if (_engineThreadDepth == 2) {
        _callerFrameInputs.frameCamera = camera;
        _callerFrameInputs.cameraSet = true;
    } else {
        _frameCamera = camera;
        _cameraSet = true;
    }
}

const CameraParams& VulkanEngine::getCamera() const {
    return _engineThreadDepth == 2 ? _callerFrameInputs.frameCamera : _frameCamera;
}

void VulkanEngine::setHoverHash(uint32_t hash, uint32_t enable) {
    if (_engineThreadDepth == 2) {
        _callerFrameInputs.hoverHash = hash;
        _callerFrameInputs.hoverEnable = enable;
    } else {
        _postProcess.setHoverHash(hash, enable);
    }
    // 2026-09-13: every caller that sets a single hover hash means "just this one".
    // Clearing here makes single-mesh the default for the annotation tool, the
    // verification harness, the picture tour and the env-var highlighter without
    // touching any of them; the whole-avatar path re-arms the set right after.
    setHoverHashSet(nullptr, 0u);
}

// 2026-09-13 (yeuph gate): the hovered thing is a SET of mesh hashes — an avatar
// plus everything it wears — and the composite pass outlines the union's outer
// silhouette. Written straight into the persistently-mapped, host-coherent buffer:
// the content only decides which pixels get a gold edge, so a write that lands
// beside an in-flight composite costs at most one frame of the previous outline.
//
// The array MUST arrive ASCENDING AND UNIQUE — the shader binary-searches it, which
// is what keeps the per-pixel cost flat while the set grows large enough to hold
// everything a heavily attached avatar owns. The producer builds it from a Set, so
// order is a property of construction rather than a step that can be forgotten.
void VulkanEngine::setHoverHashSet(const uint32_t* hashes, uint32_t count) {
    void* mapped = _resources.hoverSetMapped();
    if (!mapped) return;
    auto* data = static_cast<ResourceManager::HoverSetData*>(mapped);
    const uint32_t n = (hashes == nullptr) ? 0u
                     : (count < ResourceManager::kHoverSetMax ? count
                                                              : ResourceManager::kHoverSetMax);
    for (uint32_t i = 0; i < n; ++i) data->hashes[i] = hashes[i];
    data->count = n;
}

void VulkanEngine::setEnvironment(const EnvironmentParams& env) {
    if (_engineThreadDepth == 2) _callerFrameInputs.frameEnv = env; else _frameEnv = env;
}

void VulkanEngine::setSkyParams(const SkyParams& sky) {
    if (_engineThreadDepth == 2) _callerFrameInputs.frameSky = sky; else _frameSky = sky;
}

void VulkanEngine::setWaterParams(const WaterParams& water) {
    if (_engineThreadDepth == 2) _callerFrameInputs.frameWater = water; else _frameWater = water;
}

void VulkanEngine::setCpuTiming(float shimBeginMs, float submitMs, float shimEndMs,
                                float viewerLoopMs, float wallClockMs,
                                uint32_t viewerDrawCount) {
    _viewerCpuTiming.shimBeginMs = shimBeginMs;
    _viewerCpuTiming.shimSubmitMs = submitMs;
    _viewerCpuTiming.shimEndMs = shimEndMs;
    _viewerCpuTiming.viewerLoopMs = viewerLoopMs;
    _viewerCpuTiming.wallClockMs = wallClockMs;
    _viewerDrawCount = viewerDrawCount;
}

void VulkanEngine::setDisplayTimings(float geomUpdateMs, float updateCullMs,
                                     float stateSortMs, float imageUpdateMs) {
    _dispGeomUpdateMs = geomUpdateMs;
    _dispUpdateCullMs = updateCullMs;
    _dispStateSortMs  = stateSortMs;
    _dispImageUpdateMs = imageUpdateMs;
}

void VulkanEngine::setBeginFrameSubTimings(float prepareMs, float texUploadMs,
                                            float matResolveMs, float evictionMs, float diagMs) {
    _viewerCpuTiming.shimPrepareMs   = prepareMs;
    _viewerCpuTiming.shimTexUploadMs = texUploadMs;
    _viewerCpuTiming.shimMatResolveMs = matResolveMs;
    _viewerCpuTiming.shimEvictionMs  = evictionMs;
    _viewerCpuTiming.shimDiagMs      = diagMs;
}

void VulkanEngine::setDisplayGeomSubTimings(float createObjMs, float partitionQMs,
                                             float updateGeomMs, float rebuildPoolsMs) {
    _dispCreateObjMs    = createObjMs;
    _dispPartitionQMs   = partitionQMs;
    _dispUpdateGeomMs   = updateGeomMs;
    _dispRebuildPoolsMs = rebuildPoolsMs;
}

void VulkanEngine::setIdleSubTimings(float coroutineMs, float networkMs, float updateUIMs,
                                      float objectUpdateMs, float pipelineMoveMs,
                                      float terrainMs, float otherMs) {
    _idleCoroutineMs    = coroutineMs;
    _idleNetworkMs      = networkMs;
    _idleUpdateUIMs     = updateUIMs;
    _idleObjectUpdateMs = objectUpdateMs;
    _idlePipelineMoveMs = pipelineMoveMs;
    _idleTerrainMs      = terrainMs;
    _idleOtherMs        = otherMs;
}

void VulkanEngine::setDrawExtractionSubTimings(float passCollectMs, float jointInitMs,
                                                float submitDrawMs, float jointFixupMs,
                                                float engineSubmitMs, float recordSceneMs,
                                                uint32_t opaqueDraws, uint32_t transparentDraws,
                                                uint32_t skinnedOpaqueDraws, uint32_t skinnedTransDraws,
                                                uint32_t riggedInitCount) {
    _drawPassCollectMs    = passCollectMs;
    _drawJointInitMs      = jointInitMs;
    _drawSubmitDrawMs     = submitDrawMs;
    _drawJointFixupMs     = jointFixupMs;
    _drawEngineSubmitMs   = engineSubmitMs;
    _drawRecordSceneMs    = recordSceneMs;
    _drawOpaqueCount      = opaqueDraws;
    _drawTransparentCount = transparentDraws;
    _drawSkinnedOpaqueCount = skinnedOpaqueDraws;
    _drawSkinnedTransCount  = skinnedTransDraws;
    _drawRiggedInitCount    = riggedInitCount;
}


/* ============================ [DRAWRANGE] guard (MC line) ====================================
 * 2026-09-21 (dC). Owner's shard report -> BoxName's order: judge every emitted draw's range against
 * the live allocation AND an object-level extent sanity check, one line per offender, SKIP the draw,
 * default ON, opt-OUT OPENGIRL_DRAWRANGE_GUARD=0, cost stated in the memo.
 *
 * The four lanes are covered at the two places where a draw's geometry becomes a GPU batch and the
 * live InternalBuffer is already resolved: sortAndBatchDrawList's resolve loop (static-opaque,
 * static-transparent, terrain, water, hud) and the skinned lane's processList batch fill
 * (skinned + [SKMERGE-XMAT]).
 *
 * WHY IT SKIPS ONLY WHAT IT CAN PROVE: the first cut on the decimator line skipped 71.6 % of draws on
 * a NULL handle and 69.6 %/36.4 % on `size`/`slotSize` used as an atlas suballocation's capacity --
 * all false. A hole is better than a shard, but a false hole is worse than both. So: null handles,
 * host-atlas suballocs and any unresolvable allocation are COUNTED and never skipped; only a range
 * that overruns a bound we can defend (a non-atlas buffer's own byte count, or the end of the device
 * atlas) is skipped.
 * ========================================================================================== */
static inline bool drawRangeGuardOn() {
    static int s = -1;
    if (s < 0) {
        const char* e = og_getenv("OPENGIRL_DRAWRANGE_GUARD");
        s = (e && (strcmp(e, "0") == 0 || strcmp(e, "false") == 0)) ? 0 : 1;   /* default ON, opt-out */
    }
    return s != 0;
}
static std::atomic<uint64_t> g_drgChecked{0}, g_drgSkippedRange{0}, g_drgSkippedExtent{0}, g_drgLogged{0};
static std::atomic<uint64_t> g_drgNullVB{0}, g_drgNullIB{0}, g_drgUnjudged{0};
static std::unordered_set<uint64_t> g_drgSeen;

static inline bool drgLogOnce(uint64_t key) {
    if (g_drgSeen.size() >= 4096u) return false;
    return g_drgSeen.insert(key).second;
}
/* kind=extent: object-level sanity the engine can see without new data. */
static inline bool drgExtentBad(const float* modelMatrix, float wr) {
    if (!drawRangeGuardOn()) return false;
    if (!(wr > 0.0f) || !std::isfinite(wr)) return true;
    if (modelMatrix) {
        for (int i = 0; i < 16; ++i) if (!std::isfinite(modelMatrix[i])) return true;
    }
    return false;
}
static inline void drgNoteExtent(const char* lane, uint32_t lid, uint64_t meshKey, float wr) {
    g_drgSkippedExtent.fetch_add(1, std::memory_order_relaxed);
    if (drgLogOnce(meshKey ^ 0x5bf03635ull)) {
        g_drgLogged.fetch_add(1, std::memory_order_relaxed);
        std::fprintf(stderr, "[DRAWRANGE] kind=extent lane=%s lid=%u mesh=%016llx extent=nonfinite bound=%.3f\n",
                     lane, (unsigned)lid, (unsigned long long)meshKey, (double)wr);
        std::fflush(stderr);
    }
}
static void drgMaybeSummary(uint64_t frame) {
    if (!drawRangeGuardOn()) return;
    static uint64_t s_last = ~0ull;
    if (s_last == frame) return;
    s_last = frame;
    if ((frame % 120ull) != 0ull) return;
    std::fprintf(stderr,
        "[DRAWRANGE-SUM] frame=%llu checked=%llu skippedRange=%llu skippedExtent=%llu"
        " | nullVB=%llu nullIB=%llu unjudged=%llu meshesLogged=%llu\n",
        (unsigned long long)frame,
        (unsigned long long)g_drgChecked.load(std::memory_order_relaxed),
        (unsigned long long)g_drgSkippedRange.load(std::memory_order_relaxed),
        (unsigned long long)g_drgSkippedExtent.load(std::memory_order_relaxed),
        (unsigned long long)g_drgNullVB.load(std::memory_order_relaxed),
        (unsigned long long)g_drgNullIB.load(std::memory_order_relaxed),
        (unsigned long long)g_drgUnjudged.load(std::memory_order_relaxed),
        (unsigned long long)g_drgLogged.load(std::memory_order_relaxed));
    std::fflush(stderr);
}

// P4: Sort draw list by (material, VB, IB), write transforms to SSBO, merge identical draws into batches
void VulkanEngine::sortAndBatchDrawList(const std::vector<DrawCommand>& drawList,
                                         std::vector<DrawBatch>& outBatches,
                                         uint32_t& transformOffset,
                                         bool allowInstancing,
                                         std::vector<uint32_t>* outTransformMap,
                                         bool collectDrawBounds,
                                         const std::vector<uint32_t>* drawHashes) {
    outBatches.clear();
    if (drawList.empty()) return;

    uint32_t count = static_cast<uint32_t>(drawList.size());

    // GPU-driven Phase 1B: Initialize transform map if requested
    if (outTransformMap) {
        outTransformMap->assign(count, UINT32_MAX);
    }

    // Static batching: pre-compute atlas-resolved sort keys — O(n) lookups here,
    // zero during O(n log n) sort. Atlas-backed draws share canonical handles so
    // the sort groups them together, enabling massive draw call reduction.
    struct ResolvedDraw {
        BufferHandle canonVB;     // atlas handle or original handle
        BufferHandle canonIB;
        int32_t vertexOffset;     // adjusted for atlas position (PBRVertex units)
        uint32_t firstIndex;      // adjusted for atlas position (index units)
        bool drgSkip = false;     // [DRAWRANGE] this draw did not pass the guard
    };
    const char* drgLane = (&drawList == &_opaqueDrawList)      ? "static-opaque"
                        : (&drawList == &_transparentDrawList) ? "static-transparent"
                        : (&drawList == &_terrainDrawList)     ? "static-terrain"
                        : (&drawList == &_waterDrawList)       ? "static-water"
                        : (&drawList == &_hudDrawList)         ? "hud" : "unknown";
    const std::vector<uint32_t>* drgLids = (&drawList == &_opaqueDrawList)      ? &_opaqueDrawLids
                                         : (&drawList == &_transparentDrawList) ? &_transparentDrawLids
                                         : nullptr;
    drgMaybeSummary(_frameCount.load(std::memory_order_relaxed));
    std::vector<ResolvedDraw> resolved(count);

    BufferHandle vAtlasH = _resources.vertexAtlasHandle();
    BufferHandle iAtlasH = _resources.indexAtlasHandle();
    // Host-spill regression fix (2026-06-25): a host-atlas-spilled mesh buffer (commit
    // 1b4a425e) is ALSO isAtlasSuballoc=true, but its data lives in the HOST atlas VkBuffer,
    // NOT the device atlas. Canonicalizing it to the device atlas handle (vAtlasH/iAtlasH)
    // bound the device atlas and read it at the host offset -> garbage geometry (shards) +
    // black surfaces, but ONLY under VRAM pressure (the only time a mesh spills to the host
    // atlas). Discriminate by the actual VkBuffer: canonicalize to the device atlas ONLY when
    // the suballoc lives in it; otherwise keep the mesh's own handle so every bind site
    // (drawBatchList/drawIndirectGroupList) binds vb->buffer at vb->atlasOffset -- exactly what
    // the proven skinned path does (see ~2277 "skinned VBs keep individual handles"). The byte
    // address is identical either way: device canon binds at 0 with atlasOffset/52 folded into
    // vertexOffset; host keeps its handle and the bind adds atlasOffset, with vertexOffset raw.
    auto* vAtlasBuf = _resources.getBuffer(vAtlasH);
    auto* iAtlasBuf = _resources.getBuffer(iAtlasH);
    VkBuffer devVAtlas = vAtlasBuf ? vAtlasBuf->buffer : VK_NULL_HANDLE;
    VkBuffer devIAtlas = iAtlasBuf ? iAtlasBuf->buffer : VK_NULL_HANDLE;

    for (uint32_t i = 0; i < count; i++) {
        const auto& dc = drawList[i];
        auto* vb = _resources.getBuffer(dc.vertexBuffer);
        auto* ib = _resources.getBuffer(dc.indexBuffer);
        auto& r = resolved[i];

        // VERTEX: only DEVICE-atlas suballocs canonicalize to the shared device atlas handle
        // (bound at offset 0, position folded into vertexOffset) so they batch under MDI. A
        // host-atlas suballoc keeps its own handle; the bind site supplies vb->atlasOffset as
        // the bind offset, so vertexOffset stays the raw firstVertex (no fold).
        if (vb && vb->isAtlasSuballoc && vb->buffer == devVAtlas) {
            r.vertexOffset = static_cast<int32_t>(dc.firstVertex) +
                             static_cast<int32_t>(vb->atlasOffset / 52);  // sizeof(PBRVertex)
            r.canonVB = vAtlasH;
        } else {
            r.vertexOffset = static_cast<int32_t>(dc.firstVertex);
            r.canonVB = dc.vertexBuffer;
        }

        // INDEX: every bind site binds the index buffer at byte-offset 0, so firstIndex must
        // carry the suballoc offset for ANY atlas suballoc (device OR host). Only the canonical
        // handle differs: device suballocs share iAtlasH (MDI batching); host suballocs keep
        // their own handle so the bind targets the host index atlas VkBuffer.
        if (ib && ib->isAtlasSuballoc) {
            uint32_t elemSize = dc.index32 ? 4 : 2;
            r.firstIndex = dc.firstIndex + ib->atlasOffset / elemSize;
            r.canonIB = (ib->buffer == devIAtlas) ? iAtlasH : dc.indexBuffer;
        } else {
            r.firstIndex = dc.firstIndex;
            r.canonIB = dc.indexBuffer;
        }

        /* [DRAWRANGE] kind=range + kind=extent for this draw. */
        {
            const uint32_t lid = (drgLids && i < drgLids->size()) ? (*drgLids)[i] : 0xFFFFFFFFu;
            const uint64_t meshKey = ((uint64_t)dc.vertexBuffer << 32) ^ (uint64_t)dc.indexBuffer;
            if (drgExtentBad(dc.modelMatrix, dc.worldRadius)) {
                drgNoteExtent(drgLane, lid, meshKey, dc.worldRadius);
                r.drgSkip = true;
            } else if (drawRangeGuardOn()) {
                g_drgChecked.fetch_add(1, std::memory_order_relaxed);
                if (!vb) g_drgNullVB.fetch_add(1, std::memory_order_relaxed);
                if (!ib) g_drgNullIB.fetch_add(1, std::memory_order_relaxed);
                const uint32_t vtxStride = 52u;   /* PBRVertex, the stride this loop folds at :2306 */
                const uint32_t elemSize  = dc.index32 ? 4u : 2u;
                const uint64_t vEnd = (uint64_t)(dc.firstVertex + dc.vertexCount) * vtxStride;
                const uint64_t iEnd = (uint64_t)(dc.firstIndex + dc.indexCount) * elemSize;
                uint64_t vbCap = 0, ibCap = 0; bool vbJudge = false, ibJudge = false;
                if (vb) _resources.getBufferRange(dc.vertexBuffer, vbCap, vbJudge);
                if (ib) _resources.getBufferRange(dc.indexBuffer, ibCap, ibJudge);
                if (!vbJudge || !ibJudge) g_drgUnjudged.fetch_add(1, std::memory_order_relaxed);
                const bool badV = vbJudge && (vEnd > vbCap);
                const bool badI = ibJudge && (iEnd > ibCap);
                if (badV || badI) {
                    g_drgSkippedRange.fetch_add(1, std::memory_order_relaxed);
                    if (drgLogOnce(meshKey)) {
                        g_drgLogged.fetch_add(1, std::memory_order_relaxed);
                        std::fprintf(stderr,
                            "[DRAWRANGE] kind=range lane=%s lid=%u mesh=%016llx alloc=[vb=%llu j=%d ib=%llu j=%d]"
                            " draw=[fv=%u vc=%u fi=%u ic=%u stride=%u elem=%u]\n",
                            drgLane, (unsigned)lid, (unsigned long long)meshKey,
                            (unsigned long long)vbCap, vbJudge ? 1 : 0,
                            (unsigned long long)ibCap, ibJudge ? 1 : 0,
                            (unsigned)dc.firstVertex, (unsigned)dc.vertexCount,
                            (unsigned)dc.firstIndex, (unsigned)dc.indexCount,
                            (unsigned)vtxStride, (unsigned)elemSize);
                        std::fflush(stderr);
                    }
                    r.drgSkip = true;
                }
            }
        }
    }

    // Build sorted index array — sort by (material, canonVB, canonIB, index32)
    // With atlas, most draws share one VB+IB → sort key is effectively (material, index32)
    std::vector<uint32_t> sortedIndices(count);
    for (uint32_t i = 0; i < count; i++) sortedIndices[i] = i;

    if (allowInstancing) {
        std::sort(sortedIndices.begin(), sortedIndices.end(),
            [&drawList, &resolved](uint32_t a, uint32_t b) {
                const auto& da = drawList[a]; const auto& ra = resolved[a];
                const auto& db = drawList[b]; const auto& rb = resolved[b];
                if (da.material != db.material) return da.material < db.material;
                if (ra.canonVB != rb.canonVB) return ra.canonVB < rb.canonVB;
                if (ra.canonIB != rb.canonIB) return ra.canonIB < rb.canonIB;
                if (da.index32 != db.index32) return da.index32 < db.index32;
                if (ra.firstIndex != rb.firstIndex) return ra.firstIndex < rb.firstIndex;
                if (da.indexCount != db.indexCount) return da.indexCount < db.indexCount;
                return ra.vertexOffset < rb.vertexOffset;
            });
    }

    // Write transforms and build batches
    float* ssboData = static_cast<float*>(_resources.transformSSBOMapped());
    // v2 Phase 2A.2: parallel per-draw UUID-hash SSBO (one uint32 per transform slot).
    uint32_t* uuidHashData = static_cast<uint32_t*>(_resources.uuidHashSSBOMapped());

    for (uint32_t i = 0; i < count; i++) {
        uint32_t idx = sortedIndices[i];
        const DrawCommand& dc = drawList[idx];
        const ResolvedDraw& rd = resolved[idx];

        if (rd.drgSkip) continue;   /* [DRAWRANGE] hole beats shard */
        if (transformOffset >= MAX_TRANSFORMS) break;

        // Write model matrix to SSBO
        memcpy(&ssboData[transformOffset * 16], dc.modelMatrix, sizeof(float) * 16);
#ifdef JOINT_NATIVE_RECORDER
        JR_HOOK(
            const std::vector<uint32_t>* lids=nullptr;
            if(&drawList==&_opaqueDrawList)lids=&_opaqueDrawLids;
            if(&drawList==&_transparentDrawList)lids=&_transparentDrawLids;
            auto r=jr::record(JR_DRAW_OWNER);r.material=dc.material;r.valid|=JR_V_MATERIAL;
            r.data[0]=idx;r.data[1]=transformOffset;r.data[2]=1;
            if(lids && lids->size()==drawList.size()){r.data[3]=(*lids)[idx];r.valid|=JR_V_OWNER;}
            r.data[4]=dc.firstIndex;r.data[5]=dc.indexCount;
            r.data[24]=dc.vertexBuffer;r.data[25]=dc.indexBuffer;
            r.data[26]=dc.index32?1:0;r.data[27]=dc.firstVertex;
            memcpy(&r.data[8],dc.modelMatrix,64);
            jr::transformOwner(r,jr::bits(_resources.jointTransformSource(_currentFrame)),
                jr::bits(_resources.jointTransformDestination(_currentFrame)),_resources.transformSSBOSize(),_resources.jointTransformStaged()));
#endif

        // v2 Phase 2A Pivot B: write the draw's mesh-UUID hash from the parallel hash array
        // (kept separate from DrawCommand to avoid the AMD-iGPU TDR with 136-byte struct).
        if (drawHashes && idx < drawHashes->size()) {
            uuidHashData[transformOffset] = (*drawHashes)[idx];
        } else {
            uuidHashData[transformOffset] = 0u;
        }

        // GPU-driven Phase 1B: Record original draw index → SSBO slot mapping
        if (outTransformMap) {
            (*outTransformMap)[idx] = transformOffset;
        }

        // Try to merge with previous batch (same geometry + material = instancing)
        if (allowInstancing && !outBatches.empty()) {
            DrawBatch& prev = outBatches.back();
            if (prev.vertexBuffer == rd.canonVB &&
                prev.indexBuffer == rd.canonIB &&
                prev.material == dc.material &&
                prev.firstIndex == rd.firstIndex &&
                prev.indexCount == dc.indexCount &&
                prev.vertexOffset == rd.vertexOffset &&
                prev.index32 == dc.index32 &&
                prev.firstInstance + prev.instanceCount == transformOffset) {
                prev.instanceCount++;
                // GPU-driven Phase 2: Expand existing bounds to include merged draw
                if (collectDrawBounds && !_indirectDrawBounds.empty()) {
                    DrawBounds& existing = _indirectDrawBounds.back();
                    float dx = dc.worldCenter[0] - existing.center[0];
                    float dy = dc.worldCenter[1] - existing.center[1];
                    float dz = dc.worldCenter[2] - existing.center[2];
                    float dist = sqrtf(dx*dx + dy*dy + dz*dz);
                    float nr = dc.worldRadius;
                    if (dist + nr > existing.radius) {
                        if (dist + existing.radius <= nr) {
                            existing.center[0] = dc.worldCenter[0];
                            existing.center[1] = dc.worldCenter[1];
                            existing.center[2] = dc.worldCenter[2];
                            existing.radius = nr;
                        } else if (dist > 1e-6f) {
                            float newR = (dist + existing.radius + nr) * 0.5f;
                            float t = (newR - existing.radius) / dist;
                            existing.center[0] += dx * t;
                            existing.center[1] += dy * t;
                            existing.center[2] += dz * t;
                            existing.radius = newR;
                        }
                    }
                }
                transformOffset++;
                continue;
            }
        }

        // New batch — uses canonical handles and atlas-adjusted offsets
        DrawBatch batch;
        batch.vertexBuffer = rd.canonVB;
        batch.indexBuffer = rd.canonIB;
        batch.material = dc.material;
        batch.firstIndex = rd.firstIndex;
        batch.indexCount = dc.indexCount;
        batch.vertexOffset = rd.vertexOffset;
        batch.firstInstance = transformOffset;
        batch.instanceCount = 1;
        batch.index32 = dc.index32;
        outBatches.push_back(batch);

        // GPU-driven Phase 2: Store world bounds for GPU culling (opaque draws only)
        if (collectDrawBounds) {
            DrawBounds db;
            db.center[0] = dc.worldCenter[0];
            db.center[1] = dc.worldCenter[1];
            db.center[2] = dc.worldCenter[2];
            db.radius = dc.worldRadius;
            _indirectDrawBounds.push_back(db);
        }

        transformOffset++;
    }
}

/* [STATIC step 3, lane M 10-07, THROWAWAY with the census] the static lane index handles published at the census tick */
std::shared_ptr<const std::unordered_set<uint64_t>> scensus_lane_ibs();
static std::atomic<uint64_t> s_scensusShTick{0};   /* armed by [SCENSUS-REC]; read + cleared by the next shadow feed */
static void scensusLaneCount(const std::vector<DrawCommand>& v, const std::unordered_set<uint64_t>* lanes, uint64_t& n, uint64_t& t) {
    n = 0; t = 0;
    if (!lanes) return;
    for (const DrawCommand& dc : v) if (lanes->count((uint64_t)dc.indexBuffer)) { ++n; t += dc.indexCount / 3u; }
}
static uint64_t scensusTris(const std::vector<DrawCommand>& v) { uint64_t t = 0; for (const DrawCommand& dc : v) t += dc.indexCount / 3u; return t; }

void VulkanEngine::appendShadowFeedStaticBatches() {
    _shadowFeedBatches.clear();
    _shadowFeedMaskBatches.clear();
    _shadowFeedTerrainBatches.clear();
    if (!_shadowDirty || !_shadowFeedCapacityOK) return;
    const auto* source=shadowSourceForPreparation();
    if (!source) return;
    if (s_scensusShTick.load(std::memory_order_relaxed)) {   /* [STATIC step 3] per-list proof: the shadow feed's static lists */
        if (const uint64_t tk = s_scensusShTick.exchange(0, std::memory_order_acq_rel)) {
            const auto lanes = scensus_lane_ibs();
            uint64_t sn, st, an, at;
            scensusLaneCount(source->staticDraws, lanes.get(), sn, st);
            scensusLaneCount(source->alphaDraws, lanes.get(), an, at);
            fprintf(stdout, "[SCENSUS-RECSH] tick=%llu eng=%llu src=%u st=%zu/%llu lane=%llu/%llu al=%zu/%llu laneAl=%llu/%llu\n",
                    (unsigned long long)tk, (unsigned long long)_frameCount.load(std::memory_order_relaxed), source->sourceFrame,
                    source->staticDraws.size(), (unsigned long long)scensusTris(source->staticDraws), (unsigned long long)sn,
                    (unsigned long long)st, source->alphaDraws.size(), (unsigned long long)scensusTris(source->alphaDraws),
                    (unsigned long long)an, (unsigned long long)at);
        }
    }
    std::vector<DrawBatch> sourced;
    sortAndBatchDrawList(source->staticDraws,sourced,_transformCount,true);
    for (const auto& batch:sourced) {
        const auto* material=_resources.getMaterial(batch.material);
        if (material && material->params.isPBR &&
            material->params.alphaMode==AlphaMode::Mask) {
            _shadowFeedMaskBatches.push_back(batch);
        } else {
            auto plain=batch; plain.material=INVALID_MATERIAL;
            _shadowFeedBatches.push_back(plain);
        }
    }
    std::vector<DrawBatch> alphaBatches;
    sortAndBatchDrawList(source->alphaDraws,alphaBatches,_transformCount,false);
    _shadowFeedMaskBatches.insert(_shadowFeedMaskBatches.end(),
                                  alphaBatches.begin(),alphaBatches.end());
    sortAndBatchDrawList(source->terrainDraws,_shadowFeedTerrainBatches,
                         _transformCount,true);
    for (auto& batch:_shadowFeedTerrainBatches) batch.material=INVALID_MATERIAL;
}

extern std::atomic<int> g_scensusRecArm;        /* [STATIC-CENSUS v3] defined in draw_builder.cpp (THROWAWAY) */
extern std::atomic<uint64_t> g_scensusRecTick;

// [GOV-DRAWN-STAMP] rung S (see vk_engine.h). The full path calls govStampCaptureStatic() on the committed static
// lists BEFORE the Hi-Z cull (an occluded draw is still on frustum: the owner's rule is on-frustum, not on-screen).
void VulkanEngine::govStampCaptureStatic() {
    _govStampStatic.clear();
    _govStampStatic.reserve(_opaqueDrawList.size() + _transparentDrawList.size());
    for (const auto* list : {&_opaqueDrawList, &_transparentDrawList})
        for (const DrawCommand& d : *list)
            _govStampStatic.push_back(GovStampDraw{d.material, {d.worldCenter[0], d.worldCenter[1], d.worldCenter[2]},
                                                   d.worldRadius});
}

// Every frame (full and cached path): stamp the textures of every committed static draw (and this frame's terrain)
// whose bounding sphere is in the CURRENT camera's frustum (strict: no margin) and reaches inside the draw distance.
// Witness [GOV-DRAWN-STAMP] every 600 engine frames: draws tested, in frustum, materials and texture slots stamped,
// and the cost of this frame's pass.
void VulkanEngine::govStampDrawnInFrustum() {
    if (!_cameraSet) return;
    LARGE_INTEGER q0, q1;
    QueryPerformanceCounter(&q0);
    const float* V = _frameCamera.viewMatrix;
    const float* P = _frameCamera.projMatrix;
    float vp[16], pl[6][4];
    for (int c = 0; c < 4; c++)
        for (int r = 0; r < 4; r++)
            vp[c*4+r] = P[0*4+r]*V[c*4+0] + P[1*4+r]*V[c*4+1] + P[2*4+r]*V[c*4+2] + P[3*4+r]*V[c*4+3];
    for (int i = 0; i < 6; i++) {   // Gribb-Hartmann on P*V, exactly as the [DRAWBUDGET] protect test builds them
        const int sign = (i % 2 == 0) ? 1 : -1, row = i / 2;
        float a = vp[0*4+3] + sign * vp[0*4+row], b = vp[1*4+3] + sign * vp[1*4+row];
        float c = vp[2*4+3] + sign * vp[2*4+row], d = vp[3*4+3] + sign * vp[3*4+row];
        const float len = sqrtf(a*a + b*b + c*c);
        if (len > 0.0f) { a /= len; b /= len; c /= len; d /= len; }
        pl[i][0] = a; pl[i][1] = b; pl[i][2] = c; pl[i][3] = d;
    }
    const float cx = _frameCamera.position[0], cy = _frameCamera.position[1], cz = _frameCamera.position[2];
    const float dd = _terrainDrawDistance;   // the live draw distance Haskell pushes every frame (1e9 = unset)
    const bool ddOn = std::isfinite(dd) && dd > 0.0f && dd < 1.0e8f;
    const auto inFrustumWithinDD = [&](const float* wc, float wr) {
        const float r = wr > 0.0f ? wr : 0.0f;
        for (int i = 0; i < 6; i++)
            if (pl[i][0]*wc[0] + pl[i][1]*wc[1] + pl[i][2]*wc[2] + pl[i][3] < -r) return false;
        if (ddOn) {
            const float dx = wc[0] - cx, dy = wc[1] - cy, dz = wc[2] - cz, reach = dd + r;
            if (dx*dx + dy*dy + dz*dz > reach * reach) return false;
        }
        return true;
    };
    const uint64_t stamp = _frameCount.load(std::memory_order_relaxed) + 1;   // 0 = never stamped
    uint32_t inF = 0, mats = 0, slots = 0;
    for (const GovStampDraw& d : _govStampStatic) {
        if (!inFrustumWithinDD(d.wc, d.wr)) continue;
        ++inF;
        const uint32_t n = _resources.govStampMaterialTextures(d.material, stamp);
        if (n) { ++mats; slots += n; }
    }
    for (const DrawCommand& d : _terrainDrawList) {
        if (!inFrustumWithinDD(d.worldCenter, d.worldRadius)) continue;
        ++inF;
        const uint32_t n = _resources.govStampMaterialTextures(d.material, stamp);
        if (n) { ++mats; slots += n; }
    }
    // [GOV-SKIN-STAMP] A1 (lane-HP 11-20, note 0ee8ab21; Envy GO). The frame's COMMITTED skinned draws (the lists
    // swapped in from the frame job before this body runs), same strict test, same 60-frame window, a SEPARATE
    // per-texture stamp. Centre = the draw's own modelMatrix translation (the avatar root for rigged skin, re-stamped
    // every frame), radius = RIG_CULL_MIN_RADIUS_M (the [RIGCULL] floor). Off-screen avatars (drawn + skinned on
    // purpose) fail the test and get no stamp (skinOut). A non-finite or exactly (0,0,0) translation is never
    // stamped and is counted (skinBadMM; must stay 0). The counters run with the stamp opted out too (no stamp then).
    // Witness: skin..skinSlots are the LOGGING frame's values (every 600 f), not sums; only skinBadMMCum sums.
    // Bound = root translation + 3 m: a skinned part > 3 m from its root, on screen while the root is not, gets no
    // stamp (no new protection for it; before A1 none had any).
    uint32_t skin = 0, skinInF = 0, skinOut = 0, skinBadMM = 0, skinMats = 0, skinSlots = 0;
    const bool skinStampOn = ResourceManager::govSkinStampEnabled();
    const auto stampSkinned = [&](const std::vector<SkinnedDrawCommand>& list) {
        for (const SkinnedDrawCommand& d : list) {
            ++skin;
            const float* wc = &d.modelMatrix[12];
            if (!std::isfinite(wc[0]) || !std::isfinite(wc[1]) || !std::isfinite(wc[2]) ||
                (wc[0] == 0.0f && wc[1] == 0.0f && wc[2] == 0.0f)) { ++skinBadMM; continue; }
            if (!inFrustumWithinDD(wc, RIG_CULL_MIN_RADIUS_M)) { ++skinOut; continue; }
            ++skinInF;
            if (!skinStampOn) continue;
            const uint32_t n = _resources.govStampMaterialTextures(d.material, stamp, true);
            if (n) { ++skinMats; skinSlots += n; }
        }
    };
    stampSkinned(_skinnedOpaqueDrawList);
    stampSkinned(_skinnedTransparentDrawList);
    static uint64_t s_skinBadMMCum = 0;
    s_skinBadMMCum += skinBadMM;
    QueryPerformanceCounter(&q1);
    static uint64_t s_lastLog = 0;
    if (s_lastLog == 0 || stamp - s_lastLog >= 600) {
        s_lastLog = stamp;
        LARGE_INTEGER fq; QueryPerformanceFrequency(&fq);
        printf("[GOV-DRAWN-STAMP] f=%llu static=%zu terrain=%zu inFrustum=%u mats=%u texSlots=%u dd=%.0f ms=%.3f"
               " skinOn=%d skin=%u skinInF=%u skinOut=%u skinBadMM=%u skinBadMMCum=%llu skinMats=%u skinSlots=%u\n",
               (unsigned long long)(stamp - 1), _govStampStatic.size(), _terrainDrawList.size(), inF, mats, slots,
               ddOn ? dd : -1.0f, (double)(q1.QuadPart - q0.QuadPart) * 1000.0 / (double)fq.QuadPart,
               skinStampOn ? 1 : 0, skin, skinInF, skinOut, skinBadMM, (unsigned long long)s_skinBadMMCum,
               skinMats, skinSlots);
        fflush(stdout);
    }
}

void VulkanEngine::updateTransformSSBO() {
    // Every path below rebuilds indirect commands into the same mapped arena. The
    // cached early-return path must reset it too, or command offsets grow every frame.
    _indirectCommandCount = 0;

    /* [STATIC-CENSUS v3 lane M 10-07, THROWAWAY diag, never merged] independent record-side reconcile for the static census:
     * the static (non-rigged) draws this frame is about to record, counted on entry (before any budget trim / HiZ), printed
     * once per census-armed tick (OPENGIRL_STATIC_CENSUS=1 only). Reads only. */
    if (g_scensusRecArm.load(std::memory_order_relaxed) && g_scensusRecArm.exchange(0, std::memory_order_acq_rel)) {
        uint64_t to = 0, tt = 0;
        for (const DrawCommand& dc : _opaqueDrawList) to += dc.indexCount / 3u;
        for (const DrawCommand& dc : _transparentDrawList) tt += dc.indexCount / 3u;
        fprintf(stdout, "[SCENSUS-REC] tick=%llu eng=%llu cmds=%zu tris=%llu opq=%zu/%llu trn=%zu/%llu\n",
                (unsigned long long)g_scensusRecTick.load(std::memory_order_relaxed),
                (unsigned long long)_frameCount.load(std::memory_order_relaxed),
                _opaqueDrawList.size() + _transparentDrawList.size(), (unsigned long long)(to + tt),
                _opaqueDrawList.size(), (unsigned long long)to, _transparentDrawList.size(), (unsigned long long)tt);
        /* [STATIC step 3] per-list lane draws (same frame); arms the shadow feed's count */
        const auto lanes = scensus_lane_ibs();
        uint64_t on, ot, tn, tt2;
        scensusLaneCount(_opaqueDrawList, lanes.get(), on, ot);
        scensusLaneCount(_transparentDrawList, lanes.get(), tn, tt2);
        fprintf(stdout, "[SCENSUS-RECLN] tick=%llu laneSet=%zu laneOpq=%llu/%llu laneTrn=%llu/%llu\n",
                (unsigned long long)g_scensusRecTick.load(std::memory_order_relaxed), lanes ? lanes->size() : (size_t)0,
                (unsigned long long)on, (unsigned long long)ot, (unsigned long long)tn, (unsigned long long)tt2);
        s_scensusShTick.store(g_scensusRecTick.load(std::memory_order_relaxed), std::memory_order_release);
    }

    // Static batch caching: when scene graph is clean (no object changes),
    // reuse previous frame's batches + SSBO data. Only rebuild terrain/water/HUD.
    // This skips the O(n log n) material sort and transform writes for ~2000+ scene draws.
    bool reuseStaticBatches = _batchCacheValid && _bodySceneGraphActive && !_bodySceneCommitDirty;
#ifdef MATERIAL_ORACLE_DEPTH
    _oracleStaticActive = _bodySceneGraphActive;
    _oracleStaticDirty = _bodySceneCommitDirty;
    _oracleStaticValid = _batchCacheValid;
    _oracleStaticForced = _oracleForceStaticReuse > 0 && _bodySceneGraphActive;
    if (_oracleStaticForced) { reuseStaticBatches = true; --_oracleForceStaticReuse; }
    _oracleStaticHit = reuseStaticBatches;
    if (reuseStaticBatches) ++_oracleStaticHits; else ++_oracleStaticRebuilds;
#endif
    if (reuseStaticBatches) {
        // Copy scene transform data from previous frame's SSBO to current frame's
        int prevFrame = 1 - static_cast<int>(_currentFrame);
        size_t sceneBytes = static_cast<size_t>(_cachedSceneTransformEnd) * 16 * sizeof(float);
        if (sceneBytes > 0) {
            memcpy(_resources.transformSSBOMapped(),
                   _resources.transformSSBOMappedForFrame(prevFrame),
                   sceneBytes);
#ifdef JOINT_NATIVE_RECORDER
            JR_HOOK(jr::transformCopy(_currentFrame,prevFrame,jr::bits(_resources.jointTransformSource(prevFrame)),
                jr::bits(_resources.jointTransformSource(_currentFrame)),jr::bits(_resources.jointTransformDestination(_currentFrame)),sceneBytes,_resources.transformSSBOMapped()));
#endif
            // v2 Phase 2A.2: mirror the uuidHash SSBO so the cached batch path retains
            // hover-pick correctness on reuse frames (no draw reload happens this frame).
            size_t hashBytes = static_cast<size_t>(_cachedSceneTransformEnd) * sizeof(uint32_t);
            memcpy(_resources.uuidHashSSBOMapped(),
                   _resources.uuidHashSSBOMappedForFrame(prevFrame),
                   hashBytes);
        }
        // Scene batches (_opaqueBatches, _transparentBatches, _shadowBatches,
        // _skinnedOpaqueBatches, _skinnedTransparentBatches) are vectors that
        // persist across frames — they reference SSBO offsets that match both buffers.
        _transformCount = _cachedSceneTransformEnd;

        // Also copy joint + joint offset SSBO data for skinned draws
        if (_cachedJointCount > 0) {
            // OPENGIRL_PAL_SPARSE_PUSH: under the persistent path _jointSSBOStaging[f]
            // is a per-FIF persistent mirror touched ONLY by our dirty-range writes —
            // carrying the OTHER fif's staging over it would clobber the slots AND
            // break the oracle. The device slots are persistent, so no carry is needed;
            // updateJointSSBO (runs right after, every frame) re-uploads any dirty range.
            // (=0 legacy: carry runs exactly as before — updateJointSSBO overwrites it.)
            if (!(_palSparse && !_palSparseDisabled)) {
                size_t jointBytes = static_cast<size_t>(_cachedJointCount) * 16 * sizeof(float);
                memcpy(_resources.jointSSBOMapped(),
                       _resources.jointSSBOMappedForFrame(prevFrame),
                       jointBytes);
            }
            // Copy joint offset data (maps transform index → joint palette offset)
            _resources.skinPosition16.carry(_currentFrame,prevFrame,_cachedSceneTransformEnd);
            size_t jointOffsetBytes = static_cast<size_t>(_cachedSceneTransformEnd) * sizeof(uint32_t);
            memcpy(_resources.jointOffsetSSBOMapped(),
                   _resources.jointOffsetSSBOMappedForFrame(prevFrame),
                   jointOffsetBytes);
            // GPU skin split: the per-instance invBindOFFSET array is per-FIF and
            // must mirror like jointOffset above. The invBind DATA carry is GONE
            // (2026-07-02 persistent pool): every frame's descriptor points at the
            // SAME pool with ONE layout, so cached batches' offsets are valid on
            // every FIF slot by construction — the 2026-06-11 "oscillating giant
            // mutations" hazard that forced the old full-arena memcpy (46MB/frame
            // at TestVenue demand) no longer exists.
            if (_gpuSkinSplit && _invBindCountLast > 0) {
                size_t invBindOffBytes = static_cast<size_t>(_cachedSceneTransformEnd) * sizeof(uint32_t);
                memcpy(_resources.invBindOffsetSSBOMapped(),
                       _resources.invBindOffsetSSBOMappedForFrame(prevFrame),
                       invBindOffBytes);
            }
            _jointCount = _cachedJointCount;
        }

        // Still need to rebuild terrain/water/HUD (submitted fresh each frame)
        LARGE_INTEGER qpcSortStart, qpcSortEnd;
        QueryPerformanceCounter(&qpcSortStart);

        sortAndBatchDrawList(_terrainDrawList, _terrainBatches, _transformCount, true);
        _terrainShadowBatches.clear();
        _terrainShadowBatches.reserve(_terrainBatches.size());
        for (const auto& batch : _terrainBatches) {
            DrawBatch shadowBatch = batch;
            shadowBatch.material = INVALID_MATERIAL;
            _terrainShadowBatches.push_back(shadowBatch);
        }
        sortAndBatchDrawList(_waterDrawList, _waterBatches, _transformCount, false);
        sortAndBatchDrawList(_hudDrawList, _hudBatches, _transformCount, false);

        if (_supportsMultiDrawIndirect) {
            buildIndirectGroups(_opaqueBatches, _opaqueIndirectGroups);
            buildIndirectGroups(_shadowBatches, _shadowIndirectGroups);
            buildIndirectGroups(_hudBatches, _hudIndirectGroups);
        }

        QueryPerformanceCounter(&qpcSortEnd);
        LARGE_INTEGER freq;
        QueryPerformanceFrequency(&freq);
        float toMs = 1000.0f / static_cast<float>(freq.QuadPart);
        _xformHizMs = 0.0f;
        _xformSortMs = static_cast<float>(qpcSortEnd.QuadPart - qpcSortStart.QuadPart) * toMs;
        // [GOV-DRAWN-STAMP] the committed static set is unchanged on this path; re-test it against this camera.
        if (ResourceManager::govDrawnStampEnabled()) govStampDrawnInFrustum();
        return;
    }

    _transformCount = 0;
    _indirectDrawBounds.clear();

    // S43: Distance-prioritized draw budget using world-space vertex centroids.
    // worldCenter is computed from actual vertex positions transformed by the model
    // matrix, so it's correct even for region-origin matrices (S37/S39 finding).
    static constexpr uint32_t OPAQUE_DRAW_BUDGET = 5000;
    // [HIZNP §5, MEASURED 2026-08-10] this rank cut NEVER BINDS at Blue Moon / DD=128:
    // the pre-cut list peaks around 2 400 against a 5 000 budget, so the leg-only
    // [HIZGATE] probe recorded budgetDropped = 0 on all four legs. The renderband hunt
    // ranked this as "the second defect that surfaces once the Hi-Z one is fixed" — it
    // is dormant at this venue. See _HIZNP_FIX_RESULT_2026-08-10.md §6.
    //
    // [DRAWBUDGET] 2026-09-28 (owner, 19:05 Blue Moon Bay, 59 avatars: "Draws: 5000 opaque"
    // exactly, a far wall missing; "bad design from a long time ago"). IT BINDS NOW. The
    // owner's rule: on-frustum and within draw distance is PROTECTED, never dropped. This
    // list is the scene graph's committed set, which is DD-limited (the nearby snapshot)
    // but NOT frustum-filtered (kept off-frustum objects stay in the graph). So the budget
    // now spends only on UNPROTECTED draws: every draw whose bounding sphere touches the
    // view frustum is kept, however many; off-frustum draws fill whatever budget is left,
    // nearest first. Order-preserving compaction keeps _opaqueDrawHashes/_opaqueDrawLids
    // aligned (the legacy nth_element below reorders the list alone). Opt-out
    // OPENGIRL_DRAWBUDGET_PROTECT=0 restores the legacy nearest-5000 cut (the gate's OFF arm).
    // Witness [DRAWBUDGET] every 120 frames: frames where the list exceeded the budget, the
    // largest pre-cut list, draws dropped, and dropProt = protected draws dropped (the OFF
    // arm's harm; must stay 0 on this arm).
    static const bool drawBudgetProtect = [] {
        const char* e = og_getenv("OPENGIRL_DRAWBUDGET_PROTECT");
        return !(e && e[0] == '0');
    }();
    static uint64_t dbFrames = 0, dbBound = 0, dbDropped = 0, dbDropProt = 0;
    static size_t   dbMaxPre = 0, dbMaxProt = 0;
    dbFrames++;
    const size_t dbPre = _opaqueDrawList.size();
    if (dbPre > dbMaxPre) dbMaxPre = dbPre;
    if (dbPre > OPAQUE_DRAW_BUDGET && _cameraSet) {
        dbBound++;
        /* Frustum planes exactly as the GPU-cull setup builds them (Gribb-Hartmann on P*V). */
        const float* V = _frameCamera.viewMatrix;
        const float* P = _frameCamera.projMatrix;
        float vp[16], pl[6][4];
        for (int c = 0; c < 4; c++)
            for (int r = 0; r < 4; r++)
                vp[c*4+r] = P[0*4+r]*V[c*4+0] + P[1*4+r]*V[c*4+1] + P[2*4+r]*V[c*4+2] + P[3*4+r]*V[c*4+3];
        for (int i = 0; i < 6; i++) {
            const int sign = (i % 2 == 0) ? 1 : -1, row = i / 2;
            float a = vp[0*4+3] + sign * vp[0*4+row], b = vp[1*4+3] + sign * vp[1*4+row];
            float c = vp[2*4+3] + sign * vp[2*4+row], d = vp[3*4+3] + sign * vp[3*4+row];
            const float len = sqrtf(a*a + b*b + c*c);
            if (len > 0.0f) { a /= len; b /= len; c /= len; d /= len; }
            pl[i][0] = a; pl[i][1] = b; pl[i][2] = c; pl[i][3] = d;
        }
        const float cx = _frameCamera.position[0], cy = _frameCamera.position[1], cz = _frameCamera.position[2];
        auto onFrustum = [&pl](const DrawCommand& d) {
            const float r = d.worldRadius > 0.0f ? d.worldRadius : 0.0f;
            for (int i = 0; i < 6; i++)
                if (pl[i][0]*d.worldCenter[0] + pl[i][1]*d.worldCenter[1] + pl[i][2]*d.worldCenter[2] + pl[i][3] < -r) return false;
            return true;
        };
        auto dist2 = [cx, cy, cz](const DrawCommand& d) {
            const float dx = d.worldCenter[0] - cx, dy = d.worldCenter[1] - cy, dz = d.worldCenter[2] - cz;
            return dx*dx + dy*dy + dz*dz;
        };
        std::vector<uint8_t> keep(dbPre, 1);
        std::vector<uint32_t> unprot;
        for (size_t i = 0; i < dbPre; i++) if (!onFrustum(_opaqueDrawList[i])) unprot.push_back(static_cast<uint32_t>(i));
        const size_t nProt = dbPre - unprot.size();
        if (nProt > dbMaxProt) dbMaxProt = nProt;
        if (drawBudgetProtect) {
            const size_t room = OPAQUE_DRAW_BUDGET > nProt ? OPAQUE_DRAW_BUDGET - nProt : 0;
            if (unprot.size() > room) {
                std::nth_element(unprot.begin(), unprot.begin() + room, unprot.end(),
                    [&](uint32_t a, uint32_t b) { return dist2(_opaqueDrawList[a]) < dist2(_opaqueDrawList[b]); });
                for (size_t k = room; k < unprot.size(); k++) keep[unprot[k]] = 0;
                dbDropped += unprot.size() - room;
                const size_t n = dbPre;
                const bool haveHashes = (_opaqueDrawHashes.size() == n);
                const bool haveLids   = (_opaqueDrawLids.size()   == n);
                size_t w = 0;
                for (size_t r = 0; r < n; r++) {
                    if (!keep[r]) continue;
                    if (w != r) {
                        _opaqueDrawList[w] = _opaqueDrawList[r];
                        if (haveHashes) _opaqueDrawHashes[w] = _opaqueDrawHashes[r];
                        if (haveLids)   _opaqueDrawLids[w]   = _opaqueDrawLids[r];
                    }
                    w++;
                }
                _opaqueDrawList.resize(w);
                if (haveHashes) _opaqueDrawHashes.resize(w);
                if (haveLids)   _opaqueDrawLids.resize(w);
            }
        } else {
            /* OFF arm witness only: how many protected draws the legacy cut is about to drop. */
            std::vector<float> dd(dbPre);
            for (size_t i = 0; i < dbPre; i++) dd[i] = dist2(_opaqueDrawList[i]);
            std::vector<float> sorted(dd);
            std::nth_element(sorted.begin(), sorted.begin() + OPAQUE_DRAW_BUDGET, sorted.end());
            const float thr = sorted[OPAQUE_DRAW_BUDGET];
            for (size_t i = 0; i < dbPre; i++)
                if (dd[i] >= thr && onFrustum(_opaqueDrawList[i])) dbDropProt++;
            dbDropped += dbPre - OPAQUE_DRAW_BUDGET;
        }
    }
    if (dbFrames % 120 == 0) {
        printf("[DRAWBUDGET] frames=%llu bound=%llu maxPre=%llu maxProt=%llu dropped=%llu dropProt=%llu budget=%u protect=%d\n",
               (unsigned long long)dbFrames, (unsigned long long)dbBound, (unsigned long long)dbMaxPre, (unsigned long long)dbMaxProt,
               (unsigned long long)dbDropped, (unsigned long long)dbDropProt, OPAQUE_DRAW_BUDGET, drawBudgetProtect ? 1 : 0);
        dbMaxPre = 0; dbMaxProt = 0;
    }
    if (!drawBudgetProtect && _opaqueDrawList.size() > OPAQUE_DRAW_BUDGET && _cameraSet) {
        const float cx = _frameCamera.position[0];
        const float cy = _frameCamera.position[1];
        const float cz = _frameCamera.position[2];

        std::nth_element(_opaqueDrawList.begin(),
                         _opaqueDrawList.begin() + OPAQUE_DRAW_BUDGET,
                         _opaqueDrawList.end(),
            [cx, cy, cz](const DrawCommand& a, const DrawCommand& b) {
                float dx = a.worldCenter[0] - cx, dy = a.worldCenter[1] - cy, dz = a.worldCenter[2] - cz;
                float distA = dx*dx + dy*dy + dz*dz;
                dx = b.worldCenter[0] - cx; dy = b.worldCenter[1] - cy; dz = b.worldCenter[2] - cz;
                float distB = dx*dx + dy*dy + dz*dz;
                return distA < distB;
            });
        _opaqueDrawList.resize(OPAQUE_DRAW_BUDGET);
    }

    // P12e-perf: Sub-timing for xform spike diagnosis
    LARGE_INTEGER qpcHizStart, qpcHizEnd, qpcSortStart, qpcSortEnd;
    QueryPerformanceCounter(&qpcHizStart);

    // S46: Hi-Z occlusion culling with temporal hysteresis.
    // Only cull draws that have been consistently occluded for 3+ consecutive frames,
    // preventing the feedback loop where culled objects stay culled forever.
    //
    // P12e: Skip Hi-Z culling when draw count is well under budget. The feedback loop
    // between "culled objects don't write depth" and "stale depth pyramid used for next
    // frame's culling" causes false positive culling (visible objects briefly disappear).
    // With <2500 opaque draws, there's no performance need for occlusion culling, and
    // the flickering it causes is more harmful than the draws it saves.
    // [DRAWBUDGET] 2026-09-28: a LITERAL 2500, deliberately decoupled from OPAQUE_DRAW_BUDGET
    // so the draw-budget change cannot move the Hi-Z switch point (a separate question).
    static constexpr uint32_t HIZ_CULL_THRESHOLD = 2500;

    // ── [HIZFLIP] REFUTED 2026-08-11 — DO NOT RE-PROPOSE HYSTERESIS HERE ───────────
    // The renderband hunt's #2 "ringing amplifier" and _HIZNP_FIX_RESULT_2026-08-10.md §6
    // both said this whole-scene switch "toggles on and off roughly every other frame" at
    // Blue Moon. IT DOES NOT. Measured directly on the blinkband CFFC block (6 legs, one
    // binary, _BLINKBAND_RESULT_2026-08-11.md §2): master's bare flip transitions
    // **15 times in 180 s — once every ~13 seconds**.
    //
    // ★ THE RULE THIS BANKS: **A DUTY CYCLE IS NOT A TRANSITION RATE.** The "OFF on 47 % of
    // frames" figure was an aggregate, and a 47 % duty cycle reached by SLOW switching is
    // indistinguishable in aggregate from fast oscillation. #7a §6 inferred oscillation
    // from that aggregate and was wrong; measure the transitions, never infer them.
    //
    // A toggle firing once per 13 s cannot be the owner's "turning the camera a couple of
    // degrees flips objects in and out". Hysteresis + dwell WAS built and measured here:
    // it cut transitions only 0.078 -> 0.050/s (bar was 20x, missed by 13x) and it moved
    // the owner's band keptRate **NEGATIVE** (-0.85 pp), because keeping Hi-Z armed on more
    // frames leaves more culling to survive. It was dropped, not re-tuned.
    //
    // WHAT IS STILL OPEN HERE is the DUTY CYCLE, not the edge: Hi-Z is off on 43-47 % of
    // frames, i.e. the scene alternates between two different visible sets on a ~13 s
    // timescale. Whether this switch should exist at all — always-on vs always-off (the
    // 2026-06-18 terrain-exemption play applied to opaque geometry) — is an OWNER-GATED
    // design decision on his queue, not an agent's to take. `opqPre`/`skip` are logged on
    // the [HIZNP] line to serve that decision.
    const size_t opqPre = _opaqueDrawList.size();
    bool skipHiZCulling = (opqPre < HIZ_CULL_THRESHOLD);

    // [GOV-DRAWN-STAMP] rung S: the frame's committed static set, captured BEFORE the Hi-Z cull below, then stamped.
    if (ResourceManager::govDrawnStampEnabled()) {
        govStampCaptureStatic();
        govStampDrawnInFrustum();
    }

    if (_cameraSet) {
        // Compute viewProj = proj * view (column-major)
        float viewProj[16];
        const float* V = _frameCamera.viewMatrix;
        const float* P = _frameCamera.projMatrix;
        for (int c = 0; c < 4; c++) {
            for (int r = 0; r < 4; r++) {
                viewProj[c * 4 + r] =
                    P[0 * 4 + r] * V[c * 4 + 0] +
                    P[1 * 4 + r] * V[c * 4 + 1] +
                    P[2 * 4 + r] * V[c * 4 + 2] +
                    P[3 * 4 + r] * V[c * 4 + 3];
            }
        }

        const float* camPos = _frameCamera.position;
        static constexpr uint8_t HYSTERESIS_FRAMES = 3;
        _hizCulledThisFrame = 0;
        _hiZ.resetDebugCounters();
        // [WALLSFIX RUNG 2] the eviction clock for the occlusion latches. 32-bit and
        // unsigned on purpose: `now - lastSeen` is correct across wraparound.
        const uint32_t frameNow =
            static_cast<uint32_t>(_frameCount.load(std::memory_order_relaxed));

        // ── [WALLSFIX] NEAR-OCCLUDER GUARD: derive the depth from the LIVE projection ──
        // The guard used to be a hardcoded `pyrCentre > 0.70f` documented as "~7m". Under
        // the shipped projection 0.70 is 0.143 m, so it never fired, and "cull iff
        // d_object > 5*d_occluder" let a 1 m occluder (the camera's own avatar) delete the
        // room. Deriving it here from projMatrix is the point: a hardcoded reversed-Z
        // constant is exactly the defect. ndcZ(D) = m14/D - m10 for this projection.
        // Default-ON; OPENGIRL_HIZ_NEARGUARD=0 restores the inert 0.70f.
        if (!_hizNearGuardInit) {
            _hizNearGuardInit = true;
            const char* gOff = og_getenv("OPENGIRL_HIZ_NEARGUARD");
            _hizNearGuard = !(gOff && gOff[0] == '0');
            fprintf(stdout, "[WALLSFIX] INIT nearGuard=%d metres=%.1f — never cull against "
                    "an occluder nearer than this (nearGuard=0 restores the inert 0.70f "
                    "depth constant, which fired at 0.143 m and so never fired at all)\n",
                    _hizNearGuard ? 1 : 0, HIZ_NEAR_GUARD_METRES);
            fflush(stdout);
        }
        _hiZ.setNearGuardDepth(_hizNearGuard
            ? (P[14] / HIZ_NEAR_GUARD_METRES - P[10])
            : 0.70f);

        // ── [WALLSFIX RUNG 2] arm age-based eviction. Own init block, per [HIZTILE]. ──
        if (!_hizAgeEvictInit) {
            _hizAgeEvictInit = true;
            const char* aOff = og_getenv("OPENGIRL_HIZ_AGEEVICT");
            _hizAgeEvict = !(aOff && aOff[0] == '0');
            fprintf(stdout, "[WALLSFIX] INIT ageEvict=%d stale=%u sweep=%u — occlusion "
                    "latches are evicted by AGE, never wiped wholesale (ageEvict=0 "
                    "restores the every-600-frame clear)\n",
                    _hizAgeEvict ? 1 : 0, OCCL_STALE_FRAMES, OCCL_SWEEP_PERIOD);
            fflush(stdout);
        }

        // ── [HIZNP] arm the fix + its oracle ────────────────────────────────────
        // The FIX ships default-ON (OPENGIRL_HIZ_NEARPOINT=0 is the opt-OUT retreat).
        // The oracle is LEG-ONLY, default OFF (OPENGIRL_HIZNP=1 arms it). Its arm state is
        // resolved in initLogicalDevice; re-reading the same env here is the same value.
        if (!_hizNPInit) {
            _hizNPInit = true;
            const char* fixOff = og_getenv("OPENGIRL_HIZ_NEARPOINT");
            _hizNPFix = !(fixOff && fixOff[0] == '0');
            _hiZ.setNearPointFix(_hizNPFix);
            const char* arm = og_getenv("OPENGIRL_HIZNP");
            _hizNPArmed = (arm && arm[0] == '1');
            const char* neg = og_getenv("OPENGIRL_HIZNP_NEGCTL");
            _hiZ.setNearPointNegCtl(neg && neg[0] == '1');
            fprintf(stdout, "[HIZNP] INIT fix=%d oracle=%d negctl=%d — occlusion "
                    "verdict at the sphere's NEAR point (fix=0 retreats to the centre test)\n",
                    _hizNPFix ? 1 : 0, _hizNPArmed ? 1 : 0,
                    _hiZ.nearPointNegCtl() ? 1 : 0);
            fflush(stdout);
        }

        // ── [HIZTILE] arm the window fix + its NEGCTL ───────────────────────────
        // ⚠ ITS OWN INIT BLOCK, DELIBERATELY. On 2026-08-11 this arming briefly shared
        // the (now-deleted) [HIZFLIP] init block, and stripping the refuted Fix A took
        // the tile opt-out and NEGCTL with it — the fix stayed default-ON via the header
        // initialiser, so nothing looked broken, but OPENGIRL_HIZ_TILE_ANCHOR=0 and
        // OPENGIRL_HIZ_TILE_NEGCTL=1 were silently dead. Caught only by grepping the
        // flag strings out of the built DLL. Never nest one feature's arming inside
        // another's init.
        if (!_hizTileInit) {
            _hizTileInit = true;
            const char* tOff = og_getenv("OPENGIRL_HIZ_TILE_ANCHOR");
            _hizTileAnchor = !(tOff && tOff[0] == '0');
            const char* tNeg = og_getenv("OPENGIRL_HIZ_TILE_NEGCTL");
            _hizTileNegCtl = (tNeg && tNeg[0] == '1');
            _hiZ.setTileAnchor(_hizTileAnchor);
            _hiZ.setTileNegCtl(_hizTileNegCtl);
            fprintf(stdout, "[HIZTILE] INIT anchor=%d negctl=%d — pyramid lookup uses a "
                    "window CENTRED on the projected position and sized to the sphere's "
                    "screen footprint (anchor=0 retreats to master's biased 2x2)\n",
                    _hizTileAnchor ? 1 : 0, _hizTileNegCtl ? 1 : 0);
            fflush(stdout);
        }
        // ── [WALLSFIX] arm the mip-0 registration fix + the [HIZIDX] oracle ─────────
        // Its OWN init block, per the [HIZTILE] lesson above. The FIX is default-ON
        // (OPENGIRL_HIZ_MIP0=0 is the opt-OUT retreat and the A/B control arm); the
        // ORACLE is default-OFF leg-only scaffolding (OPENGIRL_HIZIDX=1).
        if (!_hizMip0Init) {
            _hizMip0Init = true;
            const char* mOff = og_getenv("OPENGIRL_HIZ_MIP0");
            _hizMip0Copy = !(mOff && mOff[0] == '0');
            _hiZ.setMip0Copy(_hizMip0Copy);
            const char* ix = og_getenv("OPENGIRL_HIZIDX");
            _hizIdxArmed = (ix && ix[0] == '1');
            _hiZ.setIdxOracle(_hizIdxArmed);
            fprintf(stdout, "[WALLSFIX] INIT mip0copy=%d idxoracle=%d — pyramid mip 0 is a "
                    "1:1 copy of the depth buffer so mip-L texel p covers screen 2^L*p "
                    "(mip0copy=0 retreats to the 2x-shifted registration)\n",
                    _hizMip0Copy ? 1 : 0, _hizIdxArmed ? 1 : 0);
            fflush(stdout);
        }
        _hizIdxTests = 0; _hizIdxSaved = 0; _hizIdxRight = 0; _hizIdxLeft = 0;
        for (int i = 0; i < 4; i++) _hizIdxBin[i] = 0;

        _hizNPTests = 0; _hizNPOccl = 0; _hizNPDis = 0; _hizNPSav = 0; _hizNPSavCull = 0;
        for (int i = 0; i < 4; i++) { _hizNPBin[i] = 0; _hizNPCBin[i] = 0; }
        _hizTileSav = 0; _hizTileSavCull = 0;
        for (int i = 0; i < 4; i++) _hizTileBin[i] = 0;

        // ── [HIZBAND] owner's-band presence — pass 1 of 2. LEG-ONLY, DEFAULT OFF ─────
        // Counted BEFORE the cull and on EVERY frame including skip frames, because
        // keptRate is only honest if the denominator includes the frames where nothing
        // was culled. Throwaway scaffolding; delete with the specimen.
        if (!_hizBandInit) {
            _hizBandInit = true;
            const char* b = og_getenv("OPENGIRL_HIZBAND");
            _hizBandArmed = (b && b[0] == '1');
            if (_hizBandArmed) {
                fprintf(stdout, "[HIZBAND] INIT armed — per-key present/kept at 15-25 m "
                        "(owner's 17-21 m band, widened). LEG-ONLY diagnostic.\n");
                fflush(stdout);
            }
        }
        // ── [BLINKSET] arm. LEG-ONLY, DEFAULT OFF. See vk_engine.h for the mechanism. ──
        if (!_blinkSetInit) {
            _blinkSetInit = true;
            const char* b = og_getenv("OPENGIRL_BLINKSET");
            _blinkSetArmed = (b && b[0] == '1');
            if (_blinkSetArmed) {
                fprintf(stdout, "[BLINKSET] INIT armed — dumps the Hi-Z-culled set on the frame "
                        "BEFORE each 600-frame occlusion-history wipe (frame %% 600 == 599). "
                        "That set is exactly what pops in on the following +2/+3 frames.\n");
                fflush(stdout);
            }
        }
        const uint64_t blinkFrame = _frameCount.load(std::memory_order_relaxed);
        const bool blinkCapture = _blinkSetArmed && (blinkFrame % 600) == 599;
        if (blinkCapture) { _blinkOpaqueRecs.clear(); _blinkTransparentRecs.clear(); }

        if (_hizBandArmed) {
            _hizBandScratch.clear();
            if (_hizBand.size() > 200000) { _hizBand.clear(); _hizBandCleared++; }
            for (const auto& cmd : _opaqueDrawList) {
                const float dx = cmd.worldCenter[0] - camPos[0];
                const float dy = cmd.worldCenter[1] - camPos[1];
                const float dz = cmd.worldCenter[2] - camPos[2];
                const float d2 = dx*dx + dy*dy + dz*dz;
                if (d2 < 225.0f || d2 >= 625.0f) continue;   // [15, 25) m
                uint32_t bx, by, bz;
                memcpy(&bx, &cmd.worldCenter[0], 4);
                memcpy(&by, &cmd.worldCenter[1], 4);
                memcpy(&bz, &cmd.worldCenter[2], 4);
                const uint64_t k = static_cast<uint64_t>(bx) * 0x9e3779b97f4a7c15ULL
                                 ^ static_cast<uint64_t>(by) * 0x517cc1b727220a95ULL
                                 ^ static_cast<uint64_t>(bz)
                                 ^ (static_cast<uint64_t>(cmd.firstIndex) << 32)
                                 ^ static_cast<uint64_t>(cmd.indexCount);
                auto& e = _hizBand[k];
                e.present++;
                e.lastPresentFrame = _frameCount.load(std::memory_order_relaxed);
                e.lastDist = sqrtf(d2);
                _hizBandScratch.push_back(k);
            }
        }

        if (!skipHiZCulling) {
        // ── [WALLSFIX SIDE FIX] the cull predicate, and a LOCK-STEP compaction ────────
        // `_opaqueDrawHashes` (and `_opaqueDrawLids`) are built parallel to the PRE-Hi-Z
        // opaque list. The old `remove_if` + `erase` compacted `_opaqueDrawList` and left
        // those arrays at their original length, after which sortAndBatchDrawList indexes
        // `drawHashes` by the POST-cull index when writing uuidHashSSBO — so every opaque
        // draw after the first culled one received another object's hover hash, and the
        // skew changed at exactly the wipe frames. Banked in
        // _BLINK_3601_IDENT_2026-08-17.md §6; fixed here by compacting all three together.
        //
        // The explicit read/write loop below is exactly equivalent to remove_if + erase for
        // the draw list (same predicate, same order, called once per element at its
        // ORIGINAL index — which is what `&cmd - data()` inside the predicate and
        // blinkSetNote both already depend on). Because `w <= r` always, position `r` is
        // never overwritten before the predicate has read it.
        auto hizCullPred =
            [&](const DrawCommand& cmd) -> bool {
                uint32_t cx_bits, cy_bits, cz_bits;
                memcpy(&cx_bits, &cmd.worldCenter[0], 4);
                memcpy(&cy_bits, &cmd.worldCenter[1], 4);
                memcpy(&cz_bits, &cmd.worldCenter[2], 4);
                uint64_t key = static_cast<uint64_t>(cx_bits) * 0x9e3779b97f4a7c15ULL
                             ^ static_cast<uint64_t>(cy_bits) * 0x517cc1b727220a95ULL
                             ^ static_cast<uint64_t>(cz_bits)
                             ^ (static_cast<uint64_t>(cmd.firstIndex) << 32)
                             ^ static_cast<uint64_t>(cmd.indexCount);

                // [HIZNP] oracle attached only while armed; the verdict is the fix's.
                // [HIZIDX] rides the same struct and the same call — attach for it too.
                HiZSystem::NearPointOracle npo;
                bool occluded = _hiZ.testOcclusion(cmd.worldCenter, cmd.worldRadius,
                                                    viewProj, camPos, _currentFrame,
                                                    (_hizNPArmed || _hizIdxArmed) ? &npo : nullptr);
                hizIdxRecord(npo);
                if (_hizNPArmed) {
                    _hizNPTests++;
                    if (npo.evaluated) _hizNPOccl++;
                    if (npo.evaluated && npo.nearVisible) {
                        // The false-occlusion class. Maintain master's 3-frame rule on
                        // the CENTRE verdict so savCull is reportable on the fixed arm,
                        // where the real history never matures (the draw is not culled
                        // there, so the real map erases the key every frame).
                        if (_hizNPSavHistory.size() > 500000) _hizNPSavHistory.clear();
                        auto& sc = _hizNPSavHistory[key];
                        sc.lastSeen = frameNow;
                        if (sc.count < 255) sc.count++;
                        hizNPRecord(key, npo, sc.count >= HYSTERESIS_FRAMES);
                    } else if (npo.evaluated) {
                        // centre AND near point agree it is occluded: not a saved draw
                        _hizNPSavHistory.erase(key);
                    } else {
                        _hizNPSavHistory.erase(key);
                    }
                    if (occluded && npo.evaluated && npo.nearVisible) _hizNPDis++;
                    // [HIZTILE] the window fix's own population: master's biased 2x2 would
                    // have culled this draw, the footprint window keeps it. Same 3-frame
                    // shadow rule as sav/savCull, and COUNTERFACTUAL in the same way — the
                    // fixed arm's pyramid is not master's, because it draws more.
                    if (npo.tileEvaluated && npo.tileSaved) {
                        _hizTileSav++;
                        _hizTileSavCum++;
                        const int tb = (npo.dist < 20.0f) ? 0 : (npo.dist < 50.0f) ? 1
                                     : (npo.dist < 128.0f) ? 2 : 3;
                        _hizTileBin[tb]++;
                        // SHADOW history, for the same reason [HIZNP] keeps one: the REAL
                        // `_occlusionHistory` erases this key every frame (production keeps
                        // the draw), so reading it here would make savCull ~0 by
                        // construction. This map applies master's 3-frame rule to the
                        // counterfactual centre-window verdict instead.
                        if (_hizTileSavHistory.size() > 500000) _hizTileSavHistory.clear();
                        auto& tc = _hizTileSavHistory[key];
                        if (tc < 255) tc++;
                        if (tc >= HYSTERESIS_FRAMES) _hizTileSavCull++;
                    } else {
                        _hizTileSavHistory.erase(key);
                    }
                }
                if (!occluded) {
                    _occlusionHistory.erase(key);
                    return false;
                }

                /* [CACHE-CAP] 2026-07-03 memstorm defense: draw-key churn can grow this
                 * unboundedly; clearing only resets hysteresis (conservative re-test). */
                if (_occlusionHistory.size() > 500000) {
                    printf("[CACHE-CAP] _occlusionHistory size=%zu > cap=500000 — CLEARED "
                           "(memory/project_memstorm_tripwire_2026-07-03.md)\n", _occlusionHistory.size());
                    fflush(stdout);
                    _occlusionHistory.clear();
                }
                auto& latch = _occlusionHistory[key];
                latch.lastSeen = frameNow;
                if (latch.count < 255) latch.count++;

                if (latch.count >= HYSTERESIS_FRAMES) {
                    _hizCulledThisFrame++;
                    if (blinkCapture)
                        blinkSetNote(_blinkOpaqueRecs, cmd,
                                     static_cast<size_t>(&cmd - _opaqueDrawList.data()),
                                     _opaqueDrawLids, _opaqueDrawHashes, viewProj, camPos, npo);
                    return true;
                }
                return false;  // keep — not enough consecutive frames yet
            };

        {
            const size_t n = _opaqueDrawList.size();
            const bool haveHashes = (_opaqueDrawHashes.size() == n);
            const bool haveLids   = (_opaqueDrawLids.size()   == n);
            size_t w = 0;
            for (size_t r = 0; r < n; r++) {
                if (hizCullPred(_opaqueDrawList[r])) continue;   // culled — drop it
                if (w != r) {
                    _opaqueDrawList[w] = _opaqueDrawList[r];
                    if (haveHashes) _opaqueDrawHashes[w] = _opaqueDrawHashes[r];
                    if (haveLids)   _opaqueDrawLids[w]   = _opaqueDrawLids[r];
                }
                w++;
            }
            _opaqueDrawList.resize(w);
            if (haveHashes) _opaqueDrawHashes.resize(w);
            if (haveLids)   _opaqueDrawLids.resize(w);
        }
        } // !skipHiZCulling

        // ── [HIZBAND] pass 2 of 2: which of the in-band keys SURVIVED. LEG-ONLY. ────
        // Walks the post-cull survivors and credits `kept` for keys pass 1 offered. On a
        // skip frame every offered key survives, which is exactly what keptRate should
        // record. O(n) with an n-element scratch; throwaway, delete with the specimen.
        if (_hizBandArmed && !_hizBandScratch.empty()) {
            for (const auto& cmd : _opaqueDrawList) {
                uint32_t bx, by, bz;
                memcpy(&bx, &cmd.worldCenter[0], 4);
                memcpy(&by, &cmd.worldCenter[1], 4);
                memcpy(&bz, &cmd.worldCenter[2], 4);
                const uint64_t k = static_cast<uint64_t>(bx) * 0x9e3779b97f4a7c15ULL
                                 ^ static_cast<uint64_t>(by) * 0x517cc1b727220a95ULL
                                 ^ static_cast<uint64_t>(bz)
                                 ^ (static_cast<uint64_t>(cmd.firstIndex) << 32)
                                 ^ static_cast<uint64_t>(cmd.indexCount);
                auto it = _hizBand.find(k);
                if (it != _hizBand.end()
                    && it->second.lastPresentFrame == _frameCount.load(std::memory_order_relaxed)
                    && it->second.kept < it->second.present) it->second.kept++;
            }
        }

        // S50: Terrain distance budget. KEPT as a non-blinking safety cap (see below).
        // 4242 terrain+terrain_shadow draws were the #1 remaining bottleneck.
        // This budget is DISTANCE-based, not angle-based, so it does NOT cause the
        // rotation blink — it deterministically keeps the nearest TERRAIN_DRAW_BUDGET
        // patches and protects the transform SSBO from overflow in multi-region views.
        static constexpr uint32_t TERRAIN_DRAW_BUDGET = 1500;
        if (_terrainDrawList.size() > TERRAIN_DRAW_BUDGET) {
            const float tcx = camPos[0], tcy = camPos[1], tcz = camPos[2];
            std::nth_element(_terrainDrawList.begin(),
                             _terrainDrawList.begin() + TERRAIN_DRAW_BUDGET,
                             _terrainDrawList.end(),
                [tcx, tcy, tcz](const DrawCommand& a, const DrawCommand& b) {
                    float dx = a.worldCenter[0] - tcx, dy = a.worldCenter[1] - tcy, dz = a.worldCenter[2] - tcz;
                    float distA = dx*dx + dy*dy + dz*dz;
                    dx = b.worldCenter[0] - tcx; dy = b.worldCenter[1] - tcy; dz = b.worldCenter[2] - tcz;
                    float distB = dx*dx + dy*dy + dz*dz;
                    return distA < distB;
                });
            _terrainDrawList.resize(TERRAIN_DRAW_BUDGET);
        }

        // TERRAIN OCCLUSION CULL REMOVED — yeuph decision 2026-06-18 (voice, authoritative):
        // "completely exempt terrain from culling. It's low vertex, the textures tile, you
        // get a lot of bang for your buck. We should just completely exempt terrain."
        // MECHANISM of the bug this removal fixes: the Hi-Z testOcclusion uses a SINGLE-point
        // sphere-center depth test (hi_z_system.cpp). When opaque draws cross the
        // HIZ_CULL_THRESHOLD (2500) on a few degrees of camera rotation, this terrain pass
        // toggles on/off and the single-point test FALSE-OCCLUDES large terrain patches →
        // ocean water shows through, trees float (the "terrain blink"). eb2131d4 fixed the
        // per-patch sphere height (kept), but the single-point test is fundamentally fragile.
        // Terrain is cheap → ALWAYS DRAW it. DO NOT re-enable terrain occlusion culling
        // without first replacing the single-point sphere-center test with a robust
        // (multi-sample / AABB-projected) occlusion test, or the blink returns by construction.
        _hizCulledTerrainThisFrame = 0;

        // S50: Transparent distance budget + Hi-Z culling (separate history, NO hysteresis).
        // S49 transparent Hi-Z with shared map caused 4.5x regression. Using separate map
        // and immediate culling (no hysteresis) to avoid cross-talk and map size explosion.
        static constexpr uint32_t TRANSPARENT_DRAW_BUDGET = 1500;
        if (_transparentDrawList.size() > TRANSPARENT_DRAW_BUDGET) {
            const float txcx = camPos[0], txcy = camPos[1], txcz = camPos[2];
            std::nth_element(_transparentDrawList.begin(),
                             _transparentDrawList.begin() + TRANSPARENT_DRAW_BUDGET,
                             _transparentDrawList.end(),
                [txcx, txcy, txcz](const DrawCommand& a, const DrawCommand& b) {
                    float dx = a.worldCenter[0] - txcx, dy = a.worldCenter[1] - txcy, dz = a.worldCenter[2] - txcz;
                    float distA = dx*dx + dy*dy + dz*dz;
                    dx = b.worldCenter[0] - txcx; dy = b.worldCenter[1] - txcy; dz = b.worldCenter[2] - txcz;
                    float distB = dx*dx + dy*dy + dz*dz;
                    return distA < distB;
                });
            _transparentDrawList.resize(TRANSPARENT_DRAW_BUDGET);
        }

        // S53: Transparent Hi-Z re-enabled. S50 disabled this due to 4.5x regression,
        // but that was caused by VB thrashing + O(n^2) deferred destroy — both fixed in S50.
        // S52 also removed the GL depth pre-pass (~40ms savings), so budget is available.
        _hizCulledTransparentThisFrame = 0;
        if (!skipHiZCulling) {
            auto trnCullPred =
                [&](const DrawCommand& cmd) -> bool {
                    uint32_t tcx_bits, tcy_bits, tcz_bits;
                    memcpy(&tcx_bits, &cmd.worldCenter[0], 4);
                    memcpy(&tcy_bits, &cmd.worldCenter[1], 4);
                    memcpy(&tcz_bits, &cmd.worldCenter[2], 4);
                    uint64_t key = static_cast<uint64_t>(tcx_bits) * 0x9e3779b97f4a7c15ULL
                                 ^ static_cast<uint64_t>(tcy_bits) * 0x517cc1b727220a95ULL
                                 ^ static_cast<uint64_t>(tcz_bits)
                                 ^ (static_cast<uint64_t>(cmd.firstIndex) << 32)
                                 ^ static_cast<uint64_t>(cmd.indexCount);

                    // [HIZNP] the transparent lane rides the same test and the same fix.
                    // [HIZIDX] likewise.
                    HiZSystem::NearPointOracle npo;
                    bool occluded = _hiZ.testOcclusion(cmd.worldCenter, cmd.worldRadius,
                                                        viewProj, camPos, _currentFrame,
                                                        (_hizNPArmed || _hizIdxArmed) ? &npo : nullptr);
                    hizIdxRecord(npo);
                    if (_hizNPArmed) {
                        _hizNPTests++;
                        if (npo.evaluated) _hizNPOccl++;
                        if (npo.evaluated && npo.nearVisible) {
                            // No hysteresis on this lane in master, so the counterfactual
                            // "would have been culled" is immediate.
                            hizNPRecord(key, npo, true);
                            if (occluded) _hizNPDis++;
                        }
                        // [HIZTILE] same fix, same lane. No hysteresis here either, so
                        // every save is immediately a savCull.
                        if (npo.tileEvaluated && npo.tileSaved) {
                            _hizTileSav++;
                            _hizTileSavCum++;
                            _hizTileSavCull++;
                            const int tb = (npo.dist < 20.0f) ? 0 : (npo.dist < 50.0f) ? 1
                                         : (npo.dist < 128.0f) ? 2 : 3;
                            _hizTileBin[tb]++;
                        }
                    }
                    if (!occluded) {
                        _transparentOcclusionHistory.erase(key);
                        return false;
                    }
                    /* [CACHE-CAP] — see _occlusionHistory cap above. */
                    if (_transparentOcclusionHistory.size() > 500000) {
                        printf("[CACHE-CAP] _transparentOcclusionHistory size=%zu > cap=500000 — CLEARED "
                               "(memory/project_memstorm_tripwire_2026-07-03.md)\n", _transparentOcclusionHistory.size());
                        fflush(stdout);
                        _transparentOcclusionHistory.clear();
                    }
                    auto& latch = _transparentOcclusionHistory[key];
                    latch.lastSeen = frameNow;
                    if (latch.count < 255) latch.count++;
                    if (latch.count >= HYSTERESIS_FRAMES) {
                        _hizCulledTransparentThisFrame++;
                        if (blinkCapture)
                            blinkSetNote(_blinkTransparentRecs, cmd,
                                         static_cast<size_t>(&cmd - _transparentDrawList.data()),
                                         _transparentDrawLids, _transparentDrawHashes, viewProj, camPos, npo);
                        return true;
                    }
                    return false;
                };

            // Lock-step compaction, same reason as the opaque lane above: the hash and lid
            // arrays are parallel to the PRE-cull list, and an in-place erase left them at
            // their original length. Equivalent to remove_if + erase for the draw list
            // (same predicate, once per element, at its original index — which
            // `&cmd - data()` inside the predicate and blinkSetNote both depend on).
            {
                const size_t n = _transparentDrawList.size();
                const bool haveHashes = (_transparentDrawHashes.size() == n);
                const bool haveLids   = (_transparentDrawLids.size()   == n);
                size_t w = 0;
                for (size_t r = 0; r < n; r++) {
                    if (trnCullPred(_transparentDrawList[r])) continue;
                    if (w != r) {
                        _transparentDrawList[w] = _transparentDrawList[r];
                        if (haveHashes) _transparentDrawHashes[w] = _transparentDrawHashes[r];
                        if (haveLids)   _transparentDrawLids[w]   = _transparentDrawLids[r];
                    }
                    w++;
                }
                _transparentDrawList.resize(w);
                if (haveHashes) _transparentDrawHashes.resize(w);
                if (haveLids)   _transparentDrawLids.resize(w);
            }
        } // !skipHiZCulling

        // ── [BLINKSET] the dump + the wipe-window summary. LEG-ONLY. ──────────────────
        // Printed here, AFTER both lanes' erase and BEFORE the wipe below, so the record
        // set is exactly "what the last fully-culling frame removed" — i.e. the set the
        // next two frames will admit.
        if (_blinkSetArmed) {
            const uint64_t m = blinkFrame % 600;
            if (m >= 597 || m <= 4) {
                fprintf(stdout, "[BLINKSUM] f=%llu m600=%llu opqPost=%zu trnPost=%zu terrPost=%zu "
                        "hizCullOpq=%u hizCullTrn=%u hizCullTerr=%u histOpq=%zu histTrn=%zu histTerr=%zu skip=%d\n",
                        static_cast<unsigned long long>(blinkFrame),
                        static_cast<unsigned long long>(m),
                        _opaqueDrawList.size(), _transparentDrawList.size(), _terrainDrawList.size(),
                        _hizCulledThisFrame, _hizCulledTransparentThisFrame, _hizCulledTerrainThisFrame,
                        _occlusionHistory.size(), _transparentOcclusionHistory.size(),
                        _terrainOcclusionHistory.size(), skipHiZCulling ? 1 : 0);
                fflush(stdout);
            }
            if (blinkCapture) {
                fprintf(stdout, "[BLINKSET] f=%llu DUMP opaqueCulled=%zu transparentCulled=%zu "
                        "extent=%ux%u camPos=%.2f,%.2f,%.2f lidsOpq=%zu lidsTrn=%zu (0 lids => "
                        "SceneGraph inactive or legacy addMulti path)\n",
                        static_cast<unsigned long long>(blinkFrame),
                        _blinkOpaqueRecs.size(), _blinkTransparentRecs.size(),
                        _swapchain.renderExtent().width, _swapchain.renderExtent().height,
                        camPos[0], camPos[1], camPos[2],
                        _opaqueDrawLids.size(), _transparentDrawLids.size());
                const auto emit = [&](const char* lane, const std::vector<BlinkRec>& v) {
                    for (const auto& r : v)
                        // occD = the distance the compared pyramid depth corresponds to, under
                        // this projection (reversed-Z, near=0.1, far=1000): d = 0.10001/(z+1e-4).
                        // A row is a GENUINE cull iff there really is geometry at occD covering
                        // the object's screen footprint.
                        fprintf(stdout, "[BLINKROW] %s lid=%u hash=%08x idx=%u d=%.2f r=%.2f "
                                "wc=%.2f,%.2f,%.2f px=%.1f py=%.1f pr=%.1f mat=%u idxCt=%u "
                                "mip=%u ndcZ=%.6f near=%.6f pyrC=%.6f pyr=%.6f occD=%.2f\n",
                                lane, r.lid, r.hash, r.idx, r.dist, r.radius,
                                r.wc[0], r.wc[1], r.wc[2], r.px, r.py, r.pr, r.material, r.indexCount,
                                r.mip, r.ndcZ, r.ndcZNear, r.pyrCentre, r.pyrDepth,
                                r.pyrDepth > 1e-6f ? 0.10001f / (r.pyrDepth + 1e-4f) : -1.0f);
                };
                emit("OPQ", _blinkOpaqueRecs);
                emit("TRN", _blinkTransparentRecs);
                fflush(stdout);
            }
        }

        // ── [WALLSFIX RUNG 2] Periodic cleanup, BY AGE — never by wholesale wipe ───────
        // This block used to `clear()` all four maps every 600 frames. The hygiene goal was
        // right (drop keys for draws no longer submitted) but the instrument was a
        // sledgehammer: HYSTERESIS_FRAMES = 3, so the two frames after a wipe had every
        // live key back at count 1 then 2 and culled NOTHING. That is the owner's 2-frame
        // blink at every 600-boundary, convicted in _BLINK_3601_IDENT_2026-08-17.md.
        //
        // Age-based eviction achieves the same hygiene with none of the collapse: a key is
        // already erased outright the frame its draw stops being occluded, so an entry can
        // only go stale by its draw ceasing to be submitted at all. Evicting entries
        // untouched for OCCL_STALE_FRAMES leaves every live latch standing.
        // Same cadence, same amortised O(n)/600-frames cost the clear() had.
        // Default-ON; OPENGIRL_HIZ_AGEEVICT=0 restores the wholesale wipe (the control arm).
        if (frameNow % OCCL_SWEEP_PERIOD == 0) {
            if (_hizAgeEvict) {
                _occlEvictedCum += occlEvictStale(_occlusionHistory, frameNow);
                _occlEvictedCum += occlEvictStale(_terrainOcclusionHistory, frameNow);
                _occlEvictedCum += occlEvictStale(_transparentOcclusionHistory, frameNow);
                // The counterfactual map follows the real one's policy so it stays
                // comparable with the map it is imitating.
                _occlEvictedCum += occlEvictStale(_hizNPSavHistory, frameNow);
            } else {
                _occlusionHistory.clear();
                _terrainOcclusionHistory.clear();
                _transparentOcclusionHistory.clear();
                _hizNPSavHistory.clear();
            }
        }
    }

    QueryPerformanceCounter(&qpcHizEnd);

    {   /* [TRI-SCENE lane M 10-06, MEDIUM measurement witness; deleted after the MEDIUM block] WHOLE-SCENE triangles in this
         * frame's recorded lists (after HiZ), every 600 frames, per camera-distance band: static meshes + prims (opaque +
         * transparent DrawCommand, worldCenter) and skinned (opaque + transparent, modelMatrix translation). Terrain / water /
         * HUD are reported as totals only. */
        static uint64_t s_triLast = 0; static bool s_triInit = false;
        const uint64_t fNow = _frameCount.load(std::memory_order_relaxed);
        if (!s_triInit || fNow - s_triLast >= 600u) {
            s_triLast = fNow; s_triInit = true;
            const float cx = _frameCamera.position[0], cy = _frameCamera.position[1], cz = _frameCamera.position[2];
            auto bandOf = [&](float x, float y, float z) {
                const float d = std::sqrt((x - cx) * (x - cx) + (y - cy) * (y - cy) + (z - cz) * (z - cz));
                return d < 16.0f ? 0 : d < 32.0f ? 1 : d < 64.0f ? 2 : d < 128.0f ? 3 : 4;
            };
            uint64_t st[5] = {}, sk[5] = {}, other = 0;
            for (const auto* lst : { &_opaqueDrawList, &_transparentDrawList })
                for (const DrawCommand& dc : *lst) st[bandOf(dc.worldCenter[0], dc.worldCenter[1], dc.worldCenter[2])] += dc.indexCount / 3u;
            for (const auto* lst : { &_skinnedOpaqueDrawList, &_skinnedTransparentDrawList })
                for (const SkinnedDrawCommand& sc : *lst) sk[bandOf(sc.modelMatrix[12], sc.modelMatrix[13], sc.modelMatrix[14])] += sc.indexCount / 3u;
            for (const auto* lst : { &_terrainDrawList, &_waterDrawList, &_hudDrawList })
                for (const DrawCommand& dc : *lst) other += dc.indexCount / 3u;
            fprintf(stdout, "[TRI-SCENE] f=%llu static:0-16=%llu,16-32=%llu,32-64=%llu,64-128=%llu,128+=%llu"
                            " skinned:0-16=%llu,16-32=%llu,32-64=%llu,64-128=%llu,128+=%llu terrainWaterHud=%llu draws=%zu/%zu\n",
                    (unsigned long long)fNow, (unsigned long long)st[0], (unsigned long long)st[1], (unsigned long long)st[2],
                    (unsigned long long)st[3], (unsigned long long)st[4], (unsigned long long)sk[0], (unsigned long long)sk[1],
                    (unsigned long long)sk[2], (unsigned long long)sk[3], (unsigned long long)sk[4], (unsigned long long)other,
                    _opaqueDrawList.size() + _transparentDrawList.size(), _skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size());
            /* [TRI-DRAWN lane M 10-07, Envy [bb9c12] chg4 C1; deleted with the gate scaffolding] the SAME frame's recorded skinned
             * lists (after HiZ), per band by the modelMatrix translation (TRI-SCENE's population and basis): drawn triangles vs
             * the HIGH-equivalent of the same commands. A command whose index buffer is a live ladder lane is priced at its
             * HIGH face (matched by the face's local start + count; a whole-lane command at the HIGH total); every other
             * command is its own HIGH-equivalent. unmatched = lane commands no face explains (priced as drawn: saving 0).
             * Controls: on a lane-free leg drawn == high in every band, and the high sum equals TRI-SCENE's skinned sum. */
            std::unordered_map<uint64_t, LadderLaneHigh> laneHigh;
            mesh_cache_ladder_lane_high_map(laneHigh);
            uint64_t dr[5] = {}, hi[5] = {}, laneCmds = 0, unmatched = 0;
            for (const auto* lst : { &_skinnedOpaqueDrawList, &_skinnedTransparentDrawList })
                for (const SkinnedDrawCommand& sc : *lst) {
                    const int b = bandOf(sc.modelMatrix[12], sc.modelMatrix[13], sc.modelMatrix[14]);
                    uint64_t hEq = sc.indexCount;
                    auto it = laneHigh.find((uint64_t)sc.indexBuffer);
                    if (it != laneHigh.end()) {
                        ++laneCmds;
                        const LadderLaneHigh& L = it->second;
                        bool hit = false;
                        if (sc.firstIndex == 0 && sc.indexCount == L.laneTotal) { hEq = L.highTotal; hit = true; }
                        else for (const LadderLaneHighFace& f : L.faces)
                            if (f.laneStart == sc.firstIndex && f.laneCount == sc.indexCount) { hEq = f.highCount; hit = true; break; }
                        if (!hit) ++unmatched;
                    }
                    dr[b] += sc.indexCount / 3u; hi[b] += hEq / 3u;
                }
            fprintf(stdout, "[TRI-DRAWN] f=%llu 0-16:drawn=%llu,high=%llu 16-32:drawn=%llu,high=%llu 32-64:drawn=%llu,high=%llu"
                            " 64-128:drawn=%llu,high=%llu 128+:drawn=%llu,high=%llu laneCmds=%llu unmatched=%llu laneIbs=%zu\n",
                    (unsigned long long)fNow, (unsigned long long)dr[0], (unsigned long long)hi[0], (unsigned long long)dr[1],
                    (unsigned long long)hi[1], (unsigned long long)dr[2], (unsigned long long)hi[2], (unsigned long long)dr[3],
                    (unsigned long long)hi[3], (unsigned long long)dr[4], (unsigned long long)hi[4], (unsigned long long)laneCmds,
                    (unsigned long long)unmatched, laneHigh.size());
        }
    }
    {   /* [CHG5 lane M 10-07, Envy C4 ruling (A)] perf.csv ladLaneDraws: this frame's recorded skinned commands (after HiZ)
         * whose index buffer is a live ladder lane. The sorted lane-IB list is re-read when a lane attaches / detaches /
         * re-levels (mesh_cache_ladder_lane_gen) and every 300 frames (a destroyed mesh's recycled handle); an empty list
         * (no lanes, e.g. the O arm) skips the walk. */
        static uint64_t s_ladGen = 0, s_ladAt = 0;
        static std::vector<uint64_t> s_ladIbs;
        const uint64_t fNowL = _frameCount.load(std::memory_order_relaxed);
        const uint64_t gen = mesh_cache_ladder_lane_gen();
        if (gen != s_ladGen || fNowL - s_ladAt >= 300u) {
            s_ladGen = gen; s_ladAt = fNowL;
            mesh_cache_ladder_lane_ibs(s_ladIbs);
            std::sort(s_ladIbs.begin(), s_ladIbs.end());
        }
        uint64_t n = 0;
        if (!s_ladIbs.empty())
            for (const auto* lst : { &_skinnedOpaqueDrawList, &_skinnedTransparentDrawList })
                for (const SkinnedDrawCommand& sc : *lst)
                    if (std::binary_search(s_ladIbs.begin(), s_ladIbs.end(), (uint64_t)sc.indexBuffer)) ++n;
        g_ladLaneDrawsFrame.store(n, std::memory_order_relaxed);
    }
    // P8b-1: Pre-check total draw count for overflow warning
    uint32_t totalDraws = static_cast<uint32_t>(_opaqueDrawList.size() + _transparentDrawList.size()
        + _terrainDrawList.size() + _waterDrawList.size() + _hudDrawList.size()
        + _skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size());
    if (totalDraws > MAX_TRANSFORMS) {
        _frameWarnings.transformOverflow = true;
        fprintf(stderr, "P8b-1: Transform SSBO overflow! %u draws > %u max (excess draws will be dropped)\n",
                totalDraws, MAX_TRANSFORMS);
    }

    QueryPerformanceCounter(&qpcSortStart);

    // P-HUD: HUD batches FIRST — must always start at SSBO offset 0 so that
    // cached secondary command buffers reference stable transform indices.
    // Scene object count varies (frustum culling) but HUD is stable.
    sortAndBatchDrawList(_hudDrawList, _hudBatches, _transformCount, false);

    // Opaque: sort by material for state-change minimization + instancing
    // v2 Phase 2A Pivot B: pass parallel hash array so the SSBO write loop can populate uuidHashSSBO.
    sortAndBatchDrawList(_opaqueDrawList, _opaqueBatches, _transformCount, true, &_drawToTransformMap, true, &_opaqueDrawHashes);

    // Transparent: sort back-to-front by distance from camera, then batch without instancing.
    // This ensures correct alpha blending when transparent objects overlap.
    if (!_trnOrderInit) {
        _trnOrderInit = true;
        const char* o = og_getenv("OPENGIRL_TRNORDER");
        _trnOrderMode = 2;                                          // desc = default
        if (o && (o[0] == 'a' || o[0] == 'A')) _trnOrderMode = 1;   // asc
        if (o && (o[0] == 'n' || o[0] == 'N')) _trnOrderMode = 0;   // none = RETREAT
        _trnOrderDesc = (_trnOrderMode == 2);
        const char* fc = og_getenv("OPENGIRL_TRNFACECTR");
        _trnFaceCentroid = (fc && fc[0] == '1');   // PARKED EXPERIMENT — opt-IN only
        fprintf(stdout, "[WALLSFIX] INIT trnFaceCentroid=%d — PARKED EXPERIMENT, opt-in "
                "OPENGIRL_TRNFACECTR=1 (per-FACE centroid as the transparent sort's primary "
                "key; unproven, one ambiguous leg — see _WALLSFIX_RESULT §4ter)\n",
                _trnFaceCentroid ? 1 : 0);
        fprintf(stdout, "[WALLSFIX] INIT trnOrder=%s — intra-object transparent face order "
                "(owner gated 'asc' as the wrong appearance 2026-08-17; 'none' is the "
                "pre-fix untied comparator and the [LAMPORD] power control)\n",
                _trnOrderMode == 0 ? "none" : (_trnOrderMode == 1 ? "asc" : "desc"));
        fflush(stdout);
    }
    if (_cameraSet && _transparentDrawList.size() > 1) {
        const float cx = _frameCamera.position[0];
        const float cy = _frameCamera.position[1];
        const float cz = _frameCamera.position[2];
        // ── [WALLSFIX RUNG 3] THE LAMP. This comparator must be a TOTAL order. ────────
        // `worldCenter` is per-OBJECT, so every face of one object is an EXACT distance
        // tie. With distance as the only term the comparator is a strict weak ordering but
        // NOT a total one, and std::sort (introsort) resolves ties in an order that depends
        // on the input permutation AND on the container's size — pivot selection and the
        // insertion-sort cutoff are both functions of n. So any change to the transparent
        // set (an avatar or attachment entering or leaving) reshuffled the tied faces of
        // every multi-face transparent object, changing their blend order. On the owner's
        // stained-glass lamp that reads as the pattern flipping between two fixed
        // appearances — the "UV jitter". It is not UV, and it is not R2: it is per-face
        // draw order inside one object (_BLINK_3601_IDENT_2026-08-17.md §4).
        //
        // std::stable_sort alone is NOT sufficient: it preserves the INPUT order, and the
        // input order itself changes when the list is rebuilt. The tiebreak has to be on
        // values that do not depend on n. `indexBuffer` + `firstIndex` is the structural
        // (object, face) pair carried by DrawCommand — stable frame to frame — and the
        // remaining terms make the order total over any set of distinct draws.
        //
        // CLAUDE.md PIN_SEQ declares "transparent feed order" an order-carrying chain; a
        // comparator that is not total breaks that chain by construction. This is the fix.
        // ── [WALLSFIX RUNG 3b] PER-FACE centroid as the PRIMARY key (2026-08-17) ─────
        // The owner falsified the normal-inversion reading with a precise observation: on
        // the bad quadrant the shade's INNER surface composites ON TOP OF the outer one,
        // while the outer face still correctly occludes the world behind the lamp. That is
        // not a normal flip — it is an INTRA-OBJECT translucent ORDER error.
        //
        // `worldCenter` is per-OBJECT, so an object's own faces tie exactly and can only be
        // ordered by a fixed, view-INDEPENDENT rule. Correct alpha compositing on a
        // two-layer shell needs them back-to-front PER VIEW: inner-then-outer seen from
        // outside, reversed from inside. Any fixed order is therefore right for exactly
        // half the sphere — his "whole inside fine, half the outside fine, one quadrant
        // wrong", exactly.
        //
        // Fix: sort on the per-FACE centroid, transformed to world by this draw's own
        // modelMatrix. The index tiebreak below is retained but demoted to EXACT centroid
        // ties only, so the comparator stays TOTAL and Rung 3's determinism bar still holds.
        //
        // Sorted as a PERMUTATION rather than in place, so `_transparentDrawHashes` and
        // `_transparentDrawLids` travel with their draws. They did not before: the sort
        // reordered the draw list while the parallel arrays stayed put, so every
        // transparent hover hash written to uuidHashSSBO belonged to another face. Same
        // family as the opaque cull-erase skew, and fixed here for the same reason.
        const size_t tn = _transparentDrawList.size();
        _trnFaceCtr.resize(tn);
        for (size_t i = 0; i < tn; i++) {
            const DrawCommand& d = _transparentDrawList[i];
            const float* lc = _trnFaceCentroid
                ? dbLookupFaceCentroid(d.indexBuffer, d.firstIndex) : nullptr;
            if (lc) {
                // world = modelMatrix * local (column-major, as everywhere else here)
                const float* M = d.modelMatrix;
                _trnFaceCtr[i][0] = M[0]*lc[0] + M[4]*lc[1] + M[8] *lc[2] + M[12];
                _trnFaceCtr[i][1] = M[1]*lc[0] + M[5]*lc[1] + M[9] *lc[2] + M[13];
                _trnFaceCtr[i][2] = M[2]*lc[0] + M[6]*lc[1] + M[10]*lc[2] + M[14];
            } else {
                // No registered centroid (meshes, sculpts, fallbacks): per-object centre,
                // which is exactly today's behaviour for those draws.
                _trnFaceCtr[i][0] = d.worldCenter[0];
                _trnFaceCtr[i][1] = d.worldCenter[1];
                _trnFaceCtr[i][2] = d.worldCenter[2];
            }
        }
        _trnPerm.resize(tn);
        for (size_t i = 0; i < tn; i++) _trnPerm[i] = i;

        std::sort(_trnPerm.begin(), _trnPerm.end(),
            [&](size_t ia, size_t ib_) {
                const DrawCommand& a = _transparentDrawList[ia];
                const DrawCommand& b = _transparentDrawList[ib_];
                const auto& fa = _trnFaceCtr[ia];
                const auto& fb = _trnFaceCtr[ib_];
                float dx = fa[0] - cx, dy = fa[1] - cy, dz = fa[2] - cz;
                const float distA = dx*dx + dy*dy + dz*dz;
                dx = fb[0] - cx; dy = fb[1] - cy; dz = fb[2] - cz;
                const float distB = dx*dx + dy*dy + dz*dz;
                return transparentOrderLess(distA, a, distB, b, _trnOrderMode);
            });

        applyTransparentPermutation();

        // ── [LAMPORD] bar B9: did any object's face ORDER change since last frame? ─────
        if (!_lampOrdInit) {
            _lampOrdInit = true;
            const char* l = og_getenv("OPENGIRL_LAMPORD");
            _lampOrdArmed = (l && l[0] == '1');
            if (_lampOrdArmed) {
                fprintf(stdout, "[LAMPORD] INIT armed — per-object transparent face-order "
                        "hash, compared frame to frame. Total order => changed=0 always.\n");
                fflush(stdout);
            }
        }
        if (_lampOrdArmed) {
            _lampOrdCur.clear();
            for (const auto& c : _transparentDrawList) {
                uint32_t bx, by, bz;
                memcpy(&bx, &c.worldCenter[0], 4);
                memcpy(&by, &c.worldCenter[1], 4);
                memcpy(&bz, &c.worldCenter[2], 4);
                const uint64_t okey = static_cast<uint64_t>(bx) * 0x9e3779b97f4a7c15ULL
                                    ^ static_cast<uint64_t>(by) * 0x517cc1b727220a95ULL
                                    ^ static_cast<uint64_t>(bz) ^ c.indexBuffer;
                uint64_t& h = _lampOrdCur[okey];
                h = h * 0x100000001b3ULL ^ static_cast<uint64_t>(c.firstIndex);
            }
            size_t common = 0, changed = 0, multi = 0;
            for (const auto& kv : _lampOrdCur) {
                auto it = _lampOrdPrev.find(kv.first);
                if (it == _lampOrdPrev.end()) continue;
                common++;
                if (it->second != kv.second) changed++;
            }
            _lampOrdChangedCum += changed;
            fprintf(stdout, "[LAMPORD] f=%llu objs=%zu common=%zu changed=%zu changedCum=%llu "
                    "trnList=%zu\n",
                    static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                    _lampOrdCur.size(), common, changed,
                    static_cast<unsigned long long>(_lampOrdChangedCum),
                    _transparentDrawList.size());
            fflush(stdout);
            (void)multi;
            _lampOrdPrev.swap(_lampOrdCur);
        }
    }
    // v2 Phase 2A Pivot B: pass parallel hash array for transparent draws too.
    sortAndBatchDrawList(_transparentDrawList, _transparentBatches, _transformCount, false, nullptr, false, &_transparentDrawHashes);

    // Shadow: distance-limited subset of opaque batches.
    // Only objects within SHADOW_DISTANCE cast shadows — distant objects don't
    // contribute visible shadows and represent pure GPU overhead.
    // Uses per-batch bounds from sortAndBatchDrawList (collectDrawBounds=true).
    _shadowBatches.clear();
    _shadowBatches.reserve(_opaqueBatches.size());
    _pbrMaskShadowBatches.clear();
    auto appendStaticShadow = [this](const DrawBatch& batch) {
        const auto* material = _resources.getMaterial(batch.material);
        if (material && material->params.isPBR && material->params.alphaMode == AlphaMode::Mask) {
            _pbrMaskShadowBatches.push_back(batch);
        } else {
            DrawBatch shadowBatch = batch;
            shadowBatch.material = INVALID_MATERIAL;
            _shadowBatches.push_back(shadowBatch);
        }
    };
    if (_cameraSet) {
        const float scx = _frameCamera.position[0];
        const float scy = _frameCamera.position[1];
        const float scz = _frameCamera.position[2];
        for (size_t i = 0; i < _opaqueBatches.size(); i++) {
            bool include = true;
            if (i < _indirectDrawBounds.size()) {
                const auto& db = _indirectDrawBounds[i];
                float dx = db.center[0] - scx;
                float dy = db.center[1] - scy;
                float dz = db.center[2] - scz;
                if (dx*dx + dy*dy + dz*dz > _shadowDistanceSq) include = false;
            }
            if (include) {
                appendStaticShadow(_opaqueBatches[i]);
            }
        }
    } else {
        for (const auto& batch : _opaqueBatches) {
            appendStaticShadow(batch);
        }
    }

    // P5c: Terrain batches (separate draw path for uint32 indices)
    sortAndBatchDrawList(_terrainDrawList, _terrainBatches, _transformCount, true);
    // Terrain shadow batches — reuse terrain batches with material stripped (P10E)
    _terrainShadowBatches.clear();
    _terrainShadowBatches.reserve(_terrainBatches.size());
    for (const auto& batch : _terrainBatches) {
        DrawBatch shadowBatch = batch;
        shadowBatch.material = INVALID_MATERIAL;
        _terrainShadowBatches.push_back(shadowBatch);
    }

    // P7d: Water batches (transparent, rendered in forward pass)
    sortAndBatchDrawList(_waterDrawList, _waterBatches, _transformCount, false);

    // P4b: Build indirect command groups if supported
    if (_supportsMultiDrawIndirect) {
        _opaqueIndirectStart = _indirectCommandCount;
        buildIndirectGroups(_opaqueBatches, _opaqueIndirectGroups);
        buildIndirectGroups(_shadowBatches, _shadowIndirectGroups);
        buildIndirectGroups(_hudBatches, _hudIndirectGroups);
    }

    // Update batch cache state for next frame
    _cachedSceneTransformEnd = _transformCount;
    _batchCacheValid = _bodySceneGraphActive;

    QueryPerformanceCounter(&qpcSortEnd);

    // P12e-perf: Store sub-timings for engine_timing.log
    {
        LARGE_INTEGER freq;
        QueryPerformanceFrequency(&freq);
        float toMs = 1000.0f / static_cast<float>(freq.QuadPart);
        _xformHizMs  = static_cast<float>(qpcHizEnd.QuadPart - qpcHizStart.QuadPart) * toMs;
        _xformSortMs = static_cast<float>(qpcSortEnd.QuadPart - qpcSortStart.QuadPart) * toMs;
    }

    // ── [HIZNP] per-frame heartbeat. LEG-ONLY (OPENGIRL_HIZNP=1), DEFAULT OFF. ─────
    //   ARM STATE IS ON EVERY LINE.
    //   sav     = centre test would have culled it, the near point keeps it = the
    //             population the FIX saves. Non-tautological on both arms.
    //   savCull = of those, the ones master's 3-frame hysteresis would have matured.
    //             ⚠ COUNTERFACTUAL on fix=1 (this arm's pyramid is not master's).
    //   dis     = production verdict occluded AND near point visible. On fix=1 this is
    //             0 BY CONSTRUCTION (the production verdict IS the near point) and is
    //             the wiring proof; on fix=0 it equals sav and is the live defect.
    //   bins/cbins by camera distance [0,20) [20,50) [50,128) [128,inf) — the owner's
    //             band is bin 1.

    // ── [HIZBAND] owner's-band keptRate. LEG-ONLY (OPENGIRL_HIZBAND=1), DEFAULT OFF ──
    // The owner's-band metric: for the recurring keys at 15-25 m, the share of offered
    // frames on which the draw actually survived Hi-Z. Sorted by `present` so the top
    // entries are the stable, long-lived pieces — the ones his eyes are on.
    // [TELPHASE R5b] site 60, P=120 (was residue 0).
    if (_hizBandArmed && telphase::due(120, 60, _frameCount.load(std::memory_order_relaxed))
        && !_hizBand.empty()) {
        std::vector<std::pair<uint64_t, HizBandKey>> b(_hizBand.begin(), _hizBand.end());
        const size_t k = std::min<size_t>(12, b.size());
        std::partial_sort(b.begin(), b.begin() + k, b.end(),
            [](const auto& a, const auto& c) { return a.second.present > c.second.present; });
        uint64_t totPres = 0, totKept = 0;
        for (const auto& e : b) { totPres += e.second.present; totKept += e.second.kept; }
        fprintf(stdout, "[HIZBAND] f=%llu keys=%zu cleared=%llu aggKept=%.4f",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                _hizBand.size(), static_cast<unsigned long long>(_hizBandCleared),
                totPres ? static_cast<double>(totKept) / static_cast<double>(totPres) : 0.0);
        for (size_t i = 0; i < k; i++) {
            fprintf(stdout, " | %016llx d=%.1f pres=%u kept=%u r=%.3f",
                    static_cast<unsigned long long>(b[i].first), b[i].second.lastDist,
                    b[i].second.present, b[i].second.kept,
                    b[i].second.present ? static_cast<double>(b[i].second.kept)
                                        / static_cast<double>(b[i].second.present) : 0.0);
        }
        fprintf(stdout, "\n");
        fflush(stdout);
    }

    // [HIZIDX] the registration oracle's per-frame line. Leg-only.
    if (_hizIdxArmed) {
        _hizIdxSavCum += _hizIdxSaved;
        fprintf(stdout,
            "[HIZIDX] f=%llu mip0copy=%d tests=%llu saved=%llu right=%llu left=%llu "
            "bins=%llu/%llu/%llu/%llu savCum=%llu opqPost=%zu hizCull=%u\n",
            static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
            _hizMip0Copy ? 1 : 0,
            static_cast<unsigned long long>(_hizIdxTests),
            static_cast<unsigned long long>(_hizIdxSaved),
            static_cast<unsigned long long>(_hizIdxRight),
            static_cast<unsigned long long>(_hizIdxLeft),
            static_cast<unsigned long long>(_hizIdxBin[0]), static_cast<unsigned long long>(_hizIdxBin[1]),
            static_cast<unsigned long long>(_hizIdxBin[2]), static_cast<unsigned long long>(_hizIdxBin[3]),
            static_cast<unsigned long long>(_hizIdxSavCum),
            _opaqueDrawList.size(), _hizCulledThisFrame);
        fflush(stdout);
    }

    if (_hizNPArmed) {
        _hizNPDisCum += _hizNPDis;
        _hizNPSavCum += _hizNPSav;
        fprintf(stdout,
            "[HIZNP] f=%llu fix=%d negctl=%d tests=%llu occl=%llu sav=%llu savCull=%llu "
            "dis=%llu bins=%llu/%llu/%llu/%llu cbins=%llu/%llu/%llu/%llu "
            "savCum=%llu disCum=%llu keys=%zu opqPre=%zu skip=%d tileSav=%llu "
            "tileSavCull=%llu tbins=%llu/%llu/%llu/%llu tileSavCum=%llu "
            "opqPost=%zu hizCull=%u hizMs=%.3f\n",
            static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
            _hizNPFix ? 1 : 0, _hiZ.nearPointNegCtl() ? 1 : 0,
            static_cast<unsigned long long>(_hizNPTests),
            static_cast<unsigned long long>(_hizNPOccl),
            static_cast<unsigned long long>(_hizNPSav),
            static_cast<unsigned long long>(_hizNPSavCull),
            static_cast<unsigned long long>(_hizNPDis),
            static_cast<unsigned long long>(_hizNPBin[0]), static_cast<unsigned long long>(_hizNPBin[1]),
            static_cast<unsigned long long>(_hizNPBin[2]), static_cast<unsigned long long>(_hizNPBin[3]),
            static_cast<unsigned long long>(_hizNPCBin[0]), static_cast<unsigned long long>(_hizNPCBin[1]),
            static_cast<unsigned long long>(_hizNPCBin[2]), static_cast<unsigned long long>(_hizNPCBin[3]),
            static_cast<unsigned long long>(_hizNPSavCum),
            static_cast<unsigned long long>(_hizNPDisCum), _hizNPRecur.size(),
            opqPre, skipHiZCulling ? 1 : 0,
            static_cast<unsigned long long>(_hizTileSav),
            static_cast<unsigned long long>(_hizTileSavCull),
            static_cast<unsigned long long>(_hizTileBin[0]), static_cast<unsigned long long>(_hizTileBin[1]),
            static_cast<unsigned long long>(_hizTileBin[2]), static_cast<unsigned long long>(_hizTileBin[3]),
            static_cast<unsigned long long>(_hizTileSavCum),
            _opaqueDrawList.size(), _hizCulledThisFrame, _xformHizMs);

        // [TELPHASE R5b] site 61, P=120 (was residue 0).
        if (telphase::due(120, 61, _frameCount.load(std::memory_order_relaxed)) && !_hizNPRecur.empty()) {
            std::vector<std::pair<uint64_t, HizNPRecur>> top(_hizNPRecur.begin(), _hizNPRecur.end());
            const size_t k = std::min<size_t>(10, top.size());
            std::partial_sort(top.begin(), top.begin() + k, top.end(),
                [](const auto& a, const auto& b) { return a.second.frames > b.second.frames; });
            fprintf(stdout, "[HIZNP-TOP] f=%llu fix=%d keys=%zu cleared=%llu",
                    static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                    _hizNPFix ? 1 : 0, _hizNPRecur.size(),
                    static_cast<unsigned long long>(_hizNPRecurCleared));
            for (size_t i = 0; i < k; i++) {
                fprintf(stdout, " | %016llx n=%u cull=%u d=%.1f ndcZ=%.5f near=%.5f pyr=%.5f",
                        static_cast<unsigned long long>(top[i].first), top[i].second.frames,
                        top[i].second.culledFrames, top[i].second.lastDist,
                        top[i].second.lastNdcZ, top[i].second.lastNdcZNear, top[i].second.lastPyr);
            }
            fprintf(stdout, "\n");
        }
        fflush(stdout);
    }

    // Static batching: periodic stats log (every 300 frames ≈ 5 seconds)
    // [TELPHASE R5b] site 62, P=300 (was residue 0).
    if (telphase::due(300, 62, _frameCount.load(std::memory_order_relaxed))) {
        uint32_t opaqueDraws = static_cast<uint32_t>(_opaqueDrawList.size());
        uint32_t opaqueBatches = static_cast<uint32_t>(_opaqueBatches.size());
        uint32_t opaqueGroups = static_cast<uint32_t>(_opaqueIndirectGroups.size());
        fprintf(stdout, "[Atlas] opaque: %u draws → %u batches → %u indirect groups (%.0fx reduction)\n",
                opaqueDraws, opaqueBatches, opaqueGroups,
                opaqueGroups > 0 ? static_cast<float>(opaqueDraws) / static_cast<float>(opaqueGroups) : 0.0f);
    }
    // [SKIN-VQ] VQUANT live ledger, every 600 frames (site 90). Resident skinned GPU records vs
    // what the same vertices would occupy at the legacy 84 B record; the difference is the rung's
    // VRAM saving, measured rather than modelled. Four relaxed loads; no per-frame work otherwise.
    if (telphase::due(600, 90, _frameCount.load(std::memory_order_relaxed))) {
        const double MB = 1024.0 * 1024.0;
        const uint64_t verts = _resources.skinVqLiveVerts.load(std::memory_order_relaxed);
        const uint64_t bytes = _resources.skinVqLiveBytes.load(std::memory_order_relaxed);
        const double legacyMB = double(verts) * double(sizeof(SkinnedPBRVertex)) / MB;
        fprintf(stdout, "[SKIN-VQ] f=%llu fmt=%u stride=%u liveBuffers=%llu liveVerts=%llu liveMB=%.1f "
                        "legacy84MB=%.1f savedMB=%.1f created=%llu createdVerts=%llu prepacked=%llu renderPackMs=%.1f jointOverflow=%llu "
                        "normalZero=%llu tangentZero=%llu weightsDegenerate=%llu tangentWNonUnit=%llu posNonFinite=%llu foreignSkinnedDraws=%llu\n",
                (unsigned long long)_frameCount.load(std::memory_order_relaxed),
                skinVertexQuantEnabled() ? kSkinGpuFormat : 0u, skinnedGpuStride(),
                (unsigned long long)_resources.skinVqLiveBuffers.load(std::memory_order_relaxed),
                (unsigned long long)verts, double(bytes) / MB, legacyMB, legacyMB - double(bytes) / MB,
                (unsigned long long)_resources.skinVqCreatedBuffers.load(std::memory_order_relaxed),
                (unsigned long long)_resources.skinVqCreatedVerts.load(std::memory_order_relaxed),
                (unsigned long long)_resources.skinVqPrepackedBuffers.load(std::memory_order_relaxed),
                double(_resources.skinVqPackNs.load(std::memory_order_relaxed)) / 1e6,
                (unsigned long long)skinPackCounters().jointOverflow.load(std::memory_order_relaxed),
                (unsigned long long)skinPackCounters().normalZero.load(std::memory_order_relaxed),
                (unsigned long long)skinPackCounters().tangentZero.load(std::memory_order_relaxed),
                (unsigned long long)skinPackCounters().weightsDegenerate.load(std::memory_order_relaxed),
                (unsigned long long)skinPackCounters().tangentWNonUnit.load(std::memory_order_relaxed),
                (unsigned long long)skinPackCounters().posNonFinite.load(std::memory_order_relaxed),
                (unsigned long long)_vqForeignSkinnedDraws.load(std::memory_order_relaxed));
    }
}

// P4: Draw batched commands with state-change skipping
// Atlas-aware: canonical handles ensure atlas-backed draws don't trigger rebinding.
// Index type tracked to handle mixed uint16/uint32 in same atlas IB.
void VulkanEngine::drawBatchList(VkCommandBuffer cmd, VkPipelineLayout layout,
                                  const std::vector<DrawBatch>& batches, bool bindMaterials,
                                  VkPipeline noCullPipeline, VkPipeline backCullPipeline) {
    BufferHandle lastVB = INVALID_BUFFER;
    BufferHandle lastIB = INVALID_BUFFER;
    MaterialHandle lastMat = INVALID_MATERIAL;
    bool lastIndex32 = false;
    VkPipeline lastPipeline = noCullPipeline;

    for (const auto& batch : batches) {
        auto* vb = _resources.getBuffer(batch.vertexBuffer);
        auto* ib = _resources.getBuffer(batch.indexBuffer);
        if (!vb || !ib) continue;

        // OPENGIRL_EOD_NRRETAIN device-lost fix (2026-06-15): same set-1-unbound
        // guard as drawIndirectGroupList — when materials are bound, skip any batch
        // whose material is invalid (INVALID_MATERIAL / not-yet-resident NRRETAIN
        // face) or lacks a per-frame descriptor; otherwise the static set-1 pipeline
        // draws with set 1 unbound => GPU fault. Legacy/skinned materials are always
        // valid so they are never skipped. (Non-multi-draw-indirect fallback path.)
        auto* bm = bindMaterials ? _resources.getMaterial(batch.material) : nullptr;
        if (bindMaterials) {
            if (!bm || bm->descriptorSet[_currentFrame] == VK_NULL_HANDLE)
                continue;
        }

        // G2B-B: select at the existing material/batch boundary only. This does
        // not sort, split, or mutate the list, so transparent and opaque feed
        // order remain byte-for-byte the caller's order.
        if (bm && noCullPipeline != VK_NULL_HANDLE && backCullPipeline != VK_NULL_HANDLE) {
            const VkPipeline wanted = materialUsesPbrBackfaceCull(
                bm->params, _pbrCullEnabled) ? backCullPipeline : noCullPipeline;
            if (wanted != lastPipeline) {
                vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, wanted);
                lastPipeline = wanted;
            }
            if (bm->params.isPBR) {
                auto& population = bm->params.doubleSided
                    ? _pbrCullDoubleCum : _pbrCullSingleCum;
                population.fetch_add(batch.instanceCount, std::memory_order_relaxed);
            }
        }

        if (batch.vertexBuffer != lastVB) {
            // Atlas suballocations use offset 0 (vertexOffset encodes position);
            // individual buffers also use offset 0 (they own the full VkBuffer).
            VkDeviceSize offset = (vb->isAtlasSuballoc) ?
                static_cast<VkDeviceSize>(vb->atlasOffset) : 0;
            vkCmdBindVertexBuffers(cmd, 0, 1, &vb->buffer, &offset);
            lastVB = batch.vertexBuffer;
        }

        if (batch.indexBuffer != lastIB || batch.index32 != lastIndex32) {
            VkIndexType idxType = batch.index32 ? VK_INDEX_TYPE_UINT32 : VK_INDEX_TYPE_UINT16;
            vkCmdBindIndexBuffer(cmd, ib->buffer, 0, idxType);
            lastIB = batch.indexBuffer;
            lastIndex32 = batch.index32;
        }

        if (bindMaterials && batch.material != lastMat) {
            auto* mat = _resources.getMaterial(batch.material);
            if (mat) {
                _resources.validateMaterialTextures(mat, _currentFrame);
                if (mat->descriptorSet[_currentFrame] != VK_NULL_HANDLE) {
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            layout, 1, 1, &mat->descriptorSet[_currentFrame], 0, nullptr);
                }
            }
            lastMat = batch.material;
        }

        vkCmdDrawIndexed(cmd, batch.indexCount, batch.instanceCount,
                         batch.firstIndex, batch.vertexOffset, batch.firstInstance);
    }
}

// P5c: Draw terrain batches with VK_INDEX_TYPE_UINT32
void VulkanEngine::drawTerrainBatchList(VkCommandBuffer cmd, VkPipelineLayout layout,
                                         const std::vector<DrawBatch>& batches, bool bindMaterials) {
    BufferHandle lastVB = INVALID_BUFFER;
    BufferHandle lastIB = INVALID_BUFFER;
    MaterialHandle lastMat = INVALID_MATERIAL;

    for (const auto& batch : batches) {
        auto* vb = _resources.getBuffer(batch.vertexBuffer);
        auto* ib = _resources.getBuffer(batch.indexBuffer);
        if (!vb || !ib) continue;

        if (batch.vertexBuffer != lastVB) {
            VkDeviceSize offset = (vb->isAtlasSuballoc) ?
                static_cast<VkDeviceSize>(vb->atlasOffset) : 0;
            vkCmdBindVertexBuffers(cmd, 0, 1, &vb->buffer, &offset);
            lastVB = batch.vertexBuffer;
        }

        if (batch.indexBuffer != lastIB) {
            vkCmdBindIndexBuffer(cmd, ib->buffer, 0, VK_INDEX_TYPE_UINT32);
            lastIB = batch.indexBuffer;
        }

        if (bindMaterials && batch.material != lastMat) {
            auto* mat = _resources.getMaterial(batch.material);
            if (mat) {
                _resources.validateMaterialTextures(mat, _currentFrame);
                if (mat->descriptorSet[_currentFrame] != VK_NULL_HANDLE) {
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            layout, 1, 1, &mat->descriptorSet[_currentFrame], 0, nullptr);
                }
            }
            lastMat = batch.material;
        }

        vkCmdDrawIndexed(cmd, batch.indexCount, batch.instanceCount,
                         batch.firstIndex, batch.vertexOffset, batch.firstInstance);
    }
}

// OPENGIRL_PAL_SPARSE_PUSH — persistent-slot support (render-thread only).

// Mark a palette's joint range dirty in BOTH per-FIF sets. Union with any pending
// range (each FIF consumes+clears its own on the palette's next draw, so a mutation
// followed by a quiet frame still propagates). No-op under bump mode so dirty state
// can never grow unbounded when sparse is off. Called from Renderer_PaletteUpdate[Range].
void VulkanEngine::markPaletteDirty(uint32_t pid, uint32_t first, uint32_t count) {
    std::lock_guard<std::recursive_mutex> lock(_paletteStateMx);
    if (!_palSparse || _palSparseDisabled || count == 0) return;
    const float* ptr = _paletteManager.getPalettePtr(pid);
    if (!ptr) return;
    uint32_t jc = _paletteManager.getJointCount(pid);
    if (first >= jc) return;
    if (first + count > jc) count = jc - first;   // clamp (defensive)
    const uint32_t end = first + count;
    auto unionDirty = [&](std::pair<uint32_t, uint32_t>& r) {
        // r stored as {start, end}; end==0 means empty.
        if (r.second == 0) { r.first = first; r.second = end; }
        else { r.first = std::min(r.first, first); r.second = std::max(r.second, end); }
    };
    // FIF-arm audit 2026-07-30: was two hardcoded slots. Every per-FIF device buffer
    // owes this range, so the mark must cover the whole clock — at depth 3 the old
    // form silently never marked slot 2, so that buffer would render stale palettes
    // even where it did not crash. (Reached from the anim-solve worker via
    // Renderer_PaletteUpdateGather; _paletteStateMx is held.)
    for (int f = 0; f < MAX_FRAMES_IN_FLIGHT; ++f)
        unionDirty(_palDirty[f][ptr]);
}

// Reset the persistent palette-slot pool. CPU-only — touches no device memory, so it
// needs no GPU sync even if in-flight frames still read _jointSSBO[f]: the map is empty
// afterward, nothing references those offsets until re-registration cold-fills from 0
// (that upload lands in a future frame behind the fence). Render-thread only (TP path).
void VulkanEngine::resetPalettePool() {
    std::lock_guard<std::recursive_mutex> lock(_paletteStateMx);
    _palResident.clear();
    _palColdOwed.clear();   // [PAL-COLDOWED] same lifetime as the slots
    _palPoolUsed = 0;
    for (int f = 0; f < MAX_FRAMES_IN_FLIGHT; ++f) _palDirty[f].clear();  // FIF-arm 2026-07-30: was [0]/[1]
    _palUploadRanges.clear();
    _palSparseDisabled = false;   // re-enable sparse per region
    // S1a: the gather-src map is keyed on the SAME entry.data ptrs the palette clear
    // (Renderer_PaletteClear→PaletteManager::clear) just freed; drop it so a
    // re-registered palette reusing a freed address can't alias a stale worldMats
    // COPY (aliasing hygiene — the values are engine-owned deep copies now, so this
    // is no longer load-bearing for memory safety). Oracle set is per-frame — drop too.
    _palGatherSrc.clear();
    // ★ HEAP-CORRUPTION FIX (2026-07-15): under depth-2 (default) setPaletteGatherSrc writes the gather
    // entries into _callerFrameInputs.palGatherSrc (:2472), NOT _palGatherSrc — so the clear above MISSES
    // them. The TP path (TeleportHandler frees every worldMats buffer + calls resetPalettePool) then leaves
    // slotKey->{freed worldMatsPtr} entries retained here; the next frame's snapshot transposes/deep-copies
    // from that freed GHC heap (:2764/2860, ownMatrices), which GHC has reused -> GC faults walking it later.
    // Clear the depth-2 map too. Unconditional: it's empty (no-op) when depth<2.
    _callerFrameInputs.palGatherSrc.clear();
    _palHeapWrittenThisFrame.clear();
}

// S1a palette engine-side gather (OPENGIRL_PALGATHER_CPP). Register/erase a
// row-major worldMats source keyed by the stable slot ptr. No device work.
// Register DEEP-COPIES the caller's [firstJoint, firstJoint+count) rows into
// engine-owned storage (see _palGatherSrc decl) — the borrowed ptr is dead the
// moment this returns. Grow-only resize: a re-registration at steady state is a
// pure memcpy (~10 KB/avatar at 159 bones, inside g_palSolveGatherMs).
// [ENGTHR] depth-2 routes into _callerFrameInputs (the caller-side input
// accumulator) so the one-frame-overlap snapshot sees a consistent set; the
// deep-copy-at-register semantics are identical on both routes.
void VulkanEngine::setPaletteGatherSrc(const float* slotKey, const float* src,
                                       uint32_t firstJoint, uint32_t count) {
    if (!slotKey || !src || count == 0) return;
    const size_t end16 = (static_cast<size_t>(firstJoint) + count) * 16;
    auto& own = (_engineThreadDepth == 2 ? _callerFrameInputs.palGatherSrc
                                         : _palGatherSrc)[slotKey];
    if (own.size() < end16) {
        // Extent grows (incl. first insert): copy the WHOLE new extent, not just
        // the vouched range — otherwise a partial-range register that lands first
        // (Haskell dirty path passes firstJoint=lo) would leave [0,firstJoint) as
        // zeros, which a full-range read (bump / cold-fill reads [0,jointCount))
        // would transpose as garbage poses. src is the BASE of the caller's full
        // worldMats buffer and firstJoint indexes into it, so the prefix is
        // in-bounds by construction. Normal flow (pushFull registers full-range
        // first) never takes this branch after birth.
        own.resize(end16);
        memcpy(own.data(), src, end16 * sizeof(float));
        return;
    }
    memcpy(own.data() + static_cast<size_t>(firstJoint) * 16,
           src + static_cast<size_t>(firstJoint) * 16,
           static_cast<size_t>(count) * 16 * sizeof(float));
}
void VulkanEngine::clearPaletteGatherSrc(const float* slotKey) {
    if (!slotKey) return;
    if (_engineThreadDepth == 2) _callerFrameInputs.palGatherSrc.erase(slotKey);
    else _palGatherSrc.erase(slotKey);
}
// S2g-ES.2 (authoritative flip): fed-set mark + device slot resolution. Both key off
// the stable palette slot ptr (== getPalettePtr == dc.jointMatrices == _palResident
// key). markS2gFedPalette runs during the fed avatars' solve (before updateJointSSBO
// consumes the set); paletteAuthSlot runs at RecordDispatch (after the slot is
// assigned). A 0/unknown palette id resolves to null and no-ops (no slot => the CPU
// stays authoritative, the compute drops that avatar).
void VulkanEngine::markS2gFedPalette(uint32_t paletteId) {
    std::lock_guard<std::recursive_mutex> lock(_paletteStateMx);
    const float* slotKey = _paletteManager.getPalettePtr(paletteId);
    if (!slotKey) return;
    if (_engineThreadDepth == 2) _callerFrameInputs.s2gFedPalettes.insert(slotKey);
    else _s2gFedPalettes.insert(slotKey);
}
void VulkanEngine::markS2gFedPaletteForBody(uint32_t paletteId) {
    std::lock_guard<std::recursive_mutex> lock(_paletteStateMx);
    const float* slotKey = _paletteManager.getPalettePtr(paletteId);
    if (slotKey) _s2gFedPalettes.insert(slotKey);
}
void VulkanEngine::clearS2gFedPalettes() {
    if (_engineThreadDepth == 2) _callerFrameInputs.s2gFedPalettes.clear();
    else _s2gFedPalettes.clear();
}
bool VulkanEngine::paletteAuthSlot(uint32_t paletteId, uint32_t* outJointOffset) const {
    std::lock_guard<std::recursive_mutex> lock(_paletteStateMx);
    if (!outJointOffset) return false;
    const float* slotKey = _paletteManager.getPalettePtr(paletteId);
    if (!slotKey) return false;
    auto it = _palResident.find(slotKey);
    if (it == _palResident.end()) return false;
    // [PAL-COLDOWED] resident, but some frame-in-flight device buffer has not yet had its full-range CPU
    // cold fill at this slot: not GPU-eligible. The S2G fresh-slot gate already meant "no device slot yet =>
    // CPU this frame"; this widens "slot" to "slot with defined bytes on every fif". Without it a palette
    // accepted on the frame after its mint skipped the CPU write on the other fif, and an S2G drop of that
    // avatar (blob miss) left the shaders reading a device slot nothing had ever written.
    if (auto co = _palColdOwed.find(slotKey); co != _palColdOwed.end() && co->second != 0u) return false;
    *outJointOffset = it->second.first;
    return true;
}
void VulkanEngine::notePaletteHeapWritten(uint32_t paletteId, uint32_t first, uint32_t count) {
    std::lock_guard<std::recursive_mutex> lock(_paletteStateMx);
    if (!_palGatherOracle || count == 0) return;
    const float* hp = _paletteManager.getPalettePtr(paletteId);
    if (!hp) return;
    const uint32_t end = first + count;
    auto& ranges = _engineThreadDepth == 2 ? _callerFrameInputs.palHeapWritten : _palHeapWrittenThisFrame;
    auto& r = ranges[hp];   // default {0,0} = empty
    if (r.second == 0) { r.first = first; r.second = end; }
    else { r.first = std::min(r.first, first); r.second = std::max(r.second, end); }
}
// S1a gather oracle: compare the transpose the engine just wrote to staging over
// [rs,rc) against the heap Haskell wrote (== the slotKey ptr) over the same range.
void VulkanEngine::oracleCheckPaletteGather(const float* heap, uint32_t jointOffset,
                                            uint32_t rs, uint32_t rc) {
    const float* staging = static_cast<const float*>(_resources.jointSSBOMapped());
    if (!staging || !heap || rc == 0) return;
    const float* s = staging + static_cast<size_t>(jointOffset + rs) * 16;
    const float* h = heap + static_cast<size_t>(rs) * 16;
    const size_t n = static_cast<size_t>(rc) * 16;
    // Identity test MUST be byte-exact (matches oracleCheckPalette's memcmp). The
    // transpose is a pure byte-permutation of the heap Haskell wrote, so identical
    // bytes ⇒ no drift. A float `s[i] != h[i]` here would false-positive on NaN
    // (NaN != NaN is true) even when the bytes are identical — NaN worldMats is a
    // documented class in this codebase (T-pose/explosion rigging). driftN must
    // stay 0 on ANY byte-identical fill, including NaN-carrying poses.
    bool diff = (memcmp(s, h, n * sizeof(float)) != 0);
    // maxAbsDiff is magnitude reporting ONLY; skip NaN so it can't poison the max
    // (a byte-identical NaN fill must report maxAbsDiff=0, not NaN).
    float maxAbs = 0.0f;
    for (size_t i = 0; i < n; ++i) {
        float d = s[i] - h[i];
        if (std::isnan(d)) continue;
        if (d < 0.0f) d = -d;
        if (d > maxAbs) maxAbs = d;
    }
    if (diff) {
        _palGatherOracleDiffN++;
        if (maxAbs > _palGatherOracleMaxDiff) _palGatherOracleMaxDiff = maxAbs;
    }
}

// OPENGIRL_PAL_SPARSE_ORACLE: staging[_currentFrame] at the palette's slot == the
// CPU-heap bytes (== what device[f] renders). Called once per drawn palette, after
// its dirty upload. Mismatch ⇒ a convergence / wrong-offset / partial-range bug.
void VulkanEngine::oracleCheckPalette(const float* heap, uint32_t jointOffset, uint32_t jointCount) {
    const float* staging = static_cast<const float*>(_resources.jointSSBOMapped()); // == staging[_currentFrame]
    if (!staging || !heap) return;
    if (memcmp(staging + static_cast<size_t>(jointOffset) * 16, heap,
               static_cast<size_t>(jointCount) * 16 * sizeof(float)) != 0) {
        _palOracleDiffN++;
    }
}

// P5b: Write joint matrices to SSBO and build skinned draw batches
// [SKMERGE-XMAT] one-time set-0 writes: bindings 13 (matIndex SSBO) + 14 (matTable
// SSBO) buffer infos, and ALL XMAT_TEX_ARRAY_SIZE binding-15 slots = default white
// (valid-from-frame-0; the per-frame writer only refreshes the live prefix).
void VulkanEngine::writeXmatSceneBindings(VkDescriptorSet set, int frame) {
    VkDescriptorBufferInfo matIdxInfo = {};
    matIdxInfo.buffer = _resources.matIndexSSBOForFrame(frame);
    matIdxInfo.offset = 0;
    matIdxInfo.range  = _resources.matIndexSSBOSize();
    VkDescriptorBufferInfo matTblInfo = {};
    matTblInfo.buffer = _resources.matTableSSBOForFrame(frame);
    matTblInfo.offset = 0;
    matTblInfo.range  = _resources.matTableSSBOSize();

    std::vector<VkDescriptorImageInfo> texInfos(XMAT_TEX_ARRAY_SIZE);
    for (uint32_t s = 0; s < XMAT_TEX_ARRAY_SIZE; s++) {
        texInfos[s].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        texInfos[s].imageView   = _resources.defaultWhiteView();
        texInfos[s].sampler     = _resources.defaultSampler();
    }
    texInfos[XMAT_SLOT_DEFAULT_NORMAL].imageView = _resources.defaultNormalView();
    texInfos[XMAT_SLOT_DEFAULT_DATA_NORMAL].imageView = _resources.defaultDataNormalView();
    texInfos[XMAT_SLOT_DEFAULT_MR].imageView     = _resources.defaultMRView();

    VkWriteDescriptorSet writes[3] = {};
    writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[0].dstSet = set;
    writes[0].dstBinding = 13;
    writes[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[0].descriptorCount = 1;
    writes[0].pBufferInfo = &matIdxInfo;
    writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[1].dstSet = set;
    writes[1].dstBinding = 14;
    writes[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[1].descriptorCount = 1;
    writes[1].pBufferInfo = &matTblInfo;
    writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[2].dstSet = set;
    writes[2].dstBinding = 15;
    writes[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    writes[2].descriptorCount = XMAT_TEX_ARRAY_SIZE;
    writes[2].pImageInfo = texInfos.data();
    vkUpdateDescriptorSets(_ctx.device, 3, writes, 0, nullptr);
}

// [SKMERGE-XMAT] per-frame binding-15 refresh: re-resolve every live handle (dead
// texture ⇒ default white — same downgrade validateMaterialTextures applies on the
// legacy path) and write slots [XMAT_SLOT_FIRST_DYNAMIC, FIRST_DYNAMIC+N) of the
// CURRENT frame's scene set. Runs inside updateJointSSBO — the frame slot's fence
// was waited in prepareFrame, so the set is not referenced by in-flight work.
void VulkanEngine::writeXmatTexArrayForFrame() {
    // [XMAT-TAIL] binding 15 has no PARTIALLY_BOUND flag and stays bound in every pass, so every
    // element must name a live view. Elements past this frame's N keep the views an earlier,
    // larger frame wrote on this slot; once those textures retire, the bound set holds dead
    // views (no stamp covers them). Reset the shrunken tail to default white, including N == 0.
    const uint32_t slotIdx = static_cast<uint32_t>(_currentFrame) % MAX_FRAMES_IN_FLIGHT;
    const uint32_t liveN = static_cast<uint32_t>(_xmatTexHandles.size());
    const uint32_t highN = _xmatTailHigh[slotIdx];
    if (highN > liveN) {
        std::vector<VkDescriptorImageInfo> tail(highN - liveN);
        for (auto& t : tail) {
            t.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
            t.imageView   = _resources.defaultWhiteView();
            t.sampler     = _resources.defaultSampler();
        }
        VkWriteDescriptorSet tw = {};
        tw.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        tw.dstSet = _sceneDescSet[_currentFrame];
        tw.dstBinding = 15;
        tw.dstArrayElement = XMAT_SLOT_FIRST_DYNAMIC + liveN;
        tw.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        tw.descriptorCount = static_cast<uint32_t>(tail.size());
        tw.pImageInfo = tail.data();
        vkUpdateDescriptorSets(_ctx.device, 1, &tw, 0, nullptr);
        _xmatTailResets += tail.size();
        static uint64_t s_lastTailPrint = UINT64_MAX;
        const uint64_t fc = _frameCount.load(std::memory_order_relaxed);
        if (s_lastTailPrint == UINT64_MAX || fc - s_lastTailPrint >= 600) {
            s_lastTailPrint = fc;
            printf("[XMAT-TAIL] slot=%u reset=%u live=%u high=%u total=%llu\n", slotIdx,
                   highN - liveN, liveN, highN, static_cast<unsigned long long>(_xmatTailResets));
            fflush(stdout);
        }
    }
    _xmatTailHigh[slotIdx] = liveN;
    if (_xmatTexHandles.empty()) return;
    std::vector<VkDescriptorImageInfo> infos(_xmatTexHandles.size());
    // [WHITEDIAG] dead-slot census (white-avatar-bodies telemetry): resolve with
    // a NULL fallback first so a dead handle (pool get()==nullptr — texture
    // evicted/destroyed and never rebound) is distinguishable, then bind exactly
    // what this lane always bound (dead => default white). deadN>0 here IS the
    // white-bodies symptom firing on the skinned lane.
    uint32_t whitediagDeadN = 0;
    TextureHandle whitediagFirst[4] = {};
    const bool uafStamp = uafStampsEnabled();
    for (size_t i = 0; i < _xmatTexHandles.size(); i++) {
        const XmatTexKey& key = _xmatTexHandles[i];
        if (uafStamp) _resources.uafStampTexture(key.handle);   // [UAF-WIT] skinned lane samples it
        VkImageView v = key.linearData ? _resources.resolveDataTextureView(key.handle,VK_NULL_HANDLE) : _resources.resolveTextureView(key.handle, VK_NULL_HANDLE);
        if (v == VK_NULL_HANDLE) {
            if (uafStamp) _resources.noteRetireFallback(key.handle);   // [UAF-FIX] skinned lane
            if (whitediagDeadN < 4) whitediagFirst[whitediagDeadN] = key.handle;
            whitediagDeadN++;
            v = _resources.defaultWhiteView();
        }
        infos[i].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        infos[i].imageView   = v;
        infos[i].sampler     = _resources.pbrSampler(key.samplerCode);
    }
    if (whitediagDeadN > 0) {
        // Throttle: at most ~1/s (60 frames). First occurrence prints immediately.
        static uint64_t s_lastPrintFrame = UINT64_MAX;
        const uint64_t fc = _frameCount.load(std::memory_order_relaxed);
        if (s_lastPrintFrame == UINT64_MAX || fc - s_lastPrintFrame >= 60) {
            s_lastPrintFrame = fc;
            printf("[WHITEDIAG] xmatWhiteSlots=%u/%zu firstDead=%llu %llu %llu %llu\n",
                   whitediagDeadN, _xmatTexHandles.size(),
                   (unsigned long long)whitediagFirst[0], (unsigned long long)whitediagFirst[1],
                   (unsigned long long)whitediagFirst[2], (unsigned long long)whitediagFirst[3]);
            fflush(stdout);
        }
    }
    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = _sceneDescSet[_currentFrame];
    write.dstBinding = 15;
    write.dstArrayElement = XMAT_SLOT_FIRST_DYNAMIC;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = static_cast<uint32_t>(infos.size());
    write.pImageInfo = infos.data();
    vkUpdateDescriptorSets(_ctx.device, 1, &write, 0, nullptr);
}

// [JSSBO-CD] one oracle mismatch: counted, the first one named (array + frame), printed once immediately.
void VulkanEngine::jcdNoteMism(const char* what, uint64_t frame) {
    if (_jcdCnt.oracleMism++ == 0) {
        _jcdCnt.oracleFirstMismFrame = frame;
        std::snprintf(_jcdCnt.firstMism, sizeof(_jcdCnt.firstMism), "%s", what);
        fprintf(stdout, "[JSSBO-CD-ORACLE] FIRST MISMATCH f=%llu what=%s\n", static_cast<unsigned long long>(frame), what);
        fflush(stdout);
    }
}

void VulkanEngine::updateJointSSBO() {
    _skinCombined.beginPlan();
    std::lock_guard<std::recursive_mutex> paletteLock(_paletteStateMx);
    // [PAL-COLDOWED] "every frame-in-flight slot owed". With >= 2 slots a mint always leaves another fif owed, so
    // the S2G dispatch of that same frame refuses the palette and the CPU cold fill is the slot's only writer.
    static_assert(MAX_FRAMES_IN_FLIGHT >= 2 && MAX_FRAMES_IN_FLIGHT < 32, "[PAL-COLDOWED] fif bitmask width");
    constexpr uint32_t palColdOwedAll = (1u << MAX_FRAMES_IN_FLIGHT) - 1u;
    // [S2G-ES.3a] echo prepare — runs BEFORE the staging loop so (in the later flip) the
    // echoed palettes can be fed-marked to skip staging. All feeds + fed marks are complete
    // here (pokePhase 31 precedes beginFrame). SHADOW: selects held avatars for the echo
    // dispatch only; no s2gFed marks, no staging change. No-op when disarmed / echo off.
    S2GProdFrameFeed& s2gFeed = _bodyFrameJob ? _bodyFrameJob->s2gFeed : _inlineS2gFeed;
    S2G_Prod_PrepareEcho(s2gFeed, _currentFrame);

    _jointCount = 0;
    _skinnedOpaqueBatches.clear();
    _skinnedTransparentBatches.clear();
    _skinnedShadowBatches.clear();
    const auto sk0AttrT0 = std::chrono::steady_clock::now();  // [SKDRAW-STAGE0 attr] batch span begin

    float* jointData = static_cast<float*>(_resources.jointSSBOMapped());
    float* transformData = static_cast<float*>(_resources.transformSSBOMapped());
    uint32_t* jointOffsetData = static_cast<uint32_t*>(_resources.jointOffsetSSBOMapped());
    // v2 Phase 2A.2: parallel per-skinned-draw UUID-hash SSBO writes.
    uint32_t* uuidHashData = static_cast<uint32_t*>(_resources.uuidHashSSBOMapped());
    // [SKMERGE-XMAT] per-frame state reset: the skinned lists rebuild every frame,
    // so the material table, texture-slot assignments, and counters are per-frame
    // (no cross-frame carry — the per-FIF staging + descriptor writes below always
    // reflect THIS frame's fill).
    uint32_t* matIndexData = _skMergeXmat
        ? static_cast<uint32_t*>(_resources.matIndexSSBOMapped()) : nullptr;
    MaterialTableRec* matTableData = _skMergeXmat
        ? static_cast<MaterialTableRec*>(_resources.matTableSSBOMapped()) : nullptr;
    if (_skMergeXmat) {
        _xmatMatToIdx.clear();
        _xmatTexToSlot.clear();
        _xmatTexHandles.clear();
        _xmatTableCount = 0;
        _xmatTableOverflow = 0;
        _xmatSlotOverflowMats = 0;
        _xmatNotReadyDraws = 0;
        _xmatOverflowDraws = 0;
        // Record 0 = identity fallback (used by not-ready draws whose index is
        // never read — instanceCount=0 — and by table-cap overflow).
        memset(&matTableData[0], 0, sizeof(MaterialTableRec));
        matTableData[0].texSlots[0] = XMAT_SLOT_DEFAULT_WHITE;
        matTableData[0].texSlots[1] = XMAT_SLOT_DEFAULT_NORMAL;
        matTableData[0].texSlots[2] = XMAT_SLOT_DEFAULT_MR;
        matTableData[0].texSlots[3] = XMAT_SLOT_DEFAULT_WHITE;
        _xmatTableCount = 1;
    }

    // Deduplicate palette copies: if multiple draws share the same jointMatrices
    // pointer (e.g., different faces of the same mesh on the same avatar), copy
    // the palette data only once and reuse the SSBO offset for all draws.
    std::unordered_map<const float*, uint32_t> seenPalettes;

    // OPENGIRL_GPU_SKIN_SPLIT: per-MESH invBind palette (binding 10) + per-draw
    // invBind offset (binding 11). 2026-07-02 PERSISTENT POOL: binding 10 is a
    // session-lifetime pool — _invBindResident (ptr→(offset,joints)) replaces the
    // per-frame seenInvBind dedup, invBindData is the pool's STAGING MIRROR (the
    // accessor returns it under split), and only NEW entries are written+appended
    // (steady state: zero writes, zero uploads; was a full re-fill + full
    // re-upload every rebuild frame + a full carry-memcpy every cache-hit frame).
    // Gated on _gpuSkinSplit; OFF ⇒ nullptr ptrs, resident map untouched,
    // binding 10/11 stay zero-init ⇒ the fill is byte-identical to the legacy path.
    static constexpr uint32_t kInvBindSentinel = 0xFFFFFFFFu;
    float*    invBindData       = _gpuSkinSplit ? static_cast<float*>(_resources.invBindSSBOMapped()) : nullptr;
    uint32_t* invBindOffsetData = _gpuSkinSplit ? static_cast<uint32_t*>(_resources.invBindOffsetSSBOMapped()) : nullptr;
    _invBindAppendsThisFrame.clear();

    // OPENGIRL_PAL_SPARSE_PUSH: latch the persistent-slot decision ONCE for the whole
    // frame (before any exhaustion latch this frame flips _palSparseDisabled) so the
    // recordSkinnedSSBOUpload call site agrees with what updateJointSSBO actually did.
    // processedThisFrame does the once-per-ptr staging-write+upload-record (the
    // persistent analog of seenPalettes' dedup). _palUploadRanges is this frame's
    // dirty staging→device copy list.
    _palUsePersistentThisFrame = _palSparse && !_palSparseDisabled;
    const bool usePersistent = _palUsePersistentThisFrame;
    std::unordered_set<const float*> processedThisFrame;
    _palUploadRanges.clear();
    if (_palSparseOracle) _palOracleDiffN = 0;

    // [JointSkip] missing-head diagnostic (2026-06-06): count skinned draws DROPPED
    // by the MAX_JOINT_MATRICES overflow `continue` below + the MAX_TRANSFORMS break.
    // Heads are large palettes (159 joints written per draw) drawn LAST in the
    // transparent pass (mesh-head parts emit RenderLayer::Transparent), so if the
    // joint pool ever overflows it is the heads/eyelashes that get the `continue`.
    // Logged unconditionally every 120 frames so a live run catches it with no
    // human + no overlay. jointPoolSkips/transformSkips are 0 in the common case
    // (pool is 1,048,576 joints — only saturates at extreme avatar counts), which
    // is itself the useful signal: if heads vanish while these read 0, the drop is
    // NOT the engine overflow (look upstream at the Haskell [HeadDiag] emit gap).
    uint32_t jointPoolSkips = 0;
    uint32_t transformSkips = 0;
    uint32_t invBindPoolSkips = 0;   /* 2026-07-02: invBind-pool overflow now SKIPS (was restW-only render) */
    uint32_t jointPalSkips = 0;      /* OPENGIRL_PAL_SPARSE_PUSH: persistent-slot pool exhaustion skips (expected 0) */

    /* ====================================================================
     * [PALFEED] — DOOR 2: the TRUE per-frame paletteId -> joint-matrices
     * consumption site, instrumented where it actually resolves.
     * ====================================================================
     * The 2026-08-05 [RESTPOSE] counter was placed at draw_builder's outDc
     * fill and read a constant zero because jointMatPtr is 0 BY DESIGN on the
     * retained-add lane -- the palette travels by paletteId, not by pointer,
     * until SceneGraph::commit() resolves it (scene_graph.cpp:601). THIS loop
     * is the site downstream of that resolve: it runs once per skinned draw
     * per frame, it turns dc.jointMatrices into the device jointOffset the
     * vertex shader reads, and it decides what BYTES land in that slot.
     *
     * A T-pose that is invisible to the animation layer (anim=N/N healthy in
     * the [SELFMOTION] corpus, TPOSE want=[] never fired) has to be born at or
     * below this point. The three ways it can be, all counted here:
     *
     *   nullPal   dc.jointMatrices == nullptr (or jointCount == 0). jointOffset
     *             stays 0 and the draw silently reads device slot 0 -- some
     *             OTHER avatar's palette, or unwritten memory. Sibling of
     *             SceneGraph's _commitPidDead/_commitPidZero, but counted at
     *             consumption rather than at commit, so it also catches a
     *             retained draw list whose commit did not re-run this frame.
     *
     *   heapFill  the staging fill fell back to memcpy-from-PaletteManager-heap
     *             because _palGatherSrc had no entry for this palette pointer,
     *             WHILE the gather lane is otherwise in use this session. That
     *             heap holds restW as seeded by registerPalette / re-pointed by
     *             Renderer_PaletteUpdate -- i.e. the REST POSE. This counter is
     *             literally "the resolution returned rest for a live palette".
     *             Baked eye/lash palettes legitimately take the heap path, so
     *             the gate below excludes 1-joint palettes; anything with a
     *             real skeleton reaching this branch is the defect.
     *
     *   fifStale  a palette that IS being written -- some frame-in-flight got
     *             fresh joints within the last 2 frames -- while the FIF this
     *             draw reads has had nothing for 8+. The slot therefore renders
     *             whatever was last put in it, and what was last put in it is
     *             the cold fill, i.e. the PaletteManager heap, i.e. restW. That
     *             is a bind-posed avatar on alternate frames with a perfectly
     *             healthy animation state. Reads 0 on the clean baseline leg.
     *
     *   heldPal   drawn, nothing written, and no FIF fresh either: the avatar
     *             budget's deliberate statue. CONTEXT ONLY -- ~19/frame on the
     *             baseline leg, so it can never be an offender class.
     *
     * `draws` is the denominator and the SELF-PROOF: the avinterp arc lost a
     * night to counters that read zero because their site never executed. A
     * [PALFEED] line with draws>0 proves this loop ran; a line with draws==0
     * says the instrument, not the engine, is the thing that is broken.
     * Cost: three predictable branches per skinned draw, one small-map lookup
     * that this loop already performs. Default-ON, no env gate -- a regression
     * oracle that ships off is not there. */
    uint32_t pfDraws = 0, pfNullPal = 0, pfColdFill = 0, pfGatherFill = 0,
             pfHeapFill = 0, pfFedSkip = 0, pfHeldPal = 0, pfFifStale = 0,
             pfHeapDark = 0;
    std::unordered_set<const float*> pfWroteThisFrame;   /* CPU upload landed for this ptr */
    uint32_t pfOffenderPid[6] = {0, 0, 0, 0, 0, 0};
    uint32_t pfOffenderN = 0;
    const bool pfGatherLaneLive = !_palGatherSrc.empty();
    /* [PALFEED] POSITIVE CONTROL (OPENGIRL_PALFEED_NEGCTL=1, DEFAULT OFF).
     * A zero from this counter after the owner's session reads identically for
     * "the mechanism did not fire" and "the counter is not on the firing path".
     * Reachability was argued in the 08-06 report, not witnessed -- and the
     * [RESTPOSE] counter was falsified only because its baseline was taken
     * before anyone trusted it. So: under the flag, force exactly ONE event per
     * class on one frame, once per process, and prove each reads 1.
     * The env is read once into a function-static; with it unset every site
     * below is a single predictable not-taken branch and no injection code runs. */
    static const bool pfNegCtl = [] {
        const char* v = og_getenv("OPENGIRL_PALFEED_NEGCTL");
        return v && v[0] == '1';
    }();
    static bool pfInjNull = false, pfInjHeap = false, pfInjFif = false;
    /* The window OPENS at frame 300 and stays open; the three one-shot latches
     * below are what make each class fire exactly once. An earlier revision
     * armed only on frame == 300 and the first control run proved that wrong:
     * nullPal fired, heapFill and fifStale did not, because on that one frame
     * 17 of 20 draws were s2gFed and neither branch was visited at all. A
     * positive control that can be starved by branch scheduling is not a
     * control -- it is a second thing that reads zero for two reasons. */
    const bool pfInjFrame = pfNegCtl
        && _frameCount.load(std::memory_order_relaxed) >= 300;
    auto pfNoteOffender = [&](const float* ptr) {
        if (pfOffenderN >= 6) return;
        uint32_t pid = _paletteManager.getIdFromPtr(ptr);   /* linear, offender-path only */
        for (uint32_t i = 0; i < pfOffenderN; ++i) if (pfOffenderPid[i] == pid) return;
        pfOffenderPid[pfOffenderN++] = pid;
    };

    /* ------------------------------------------------------------------------
     * [INVBIND] -- DOOR 4: the sentinel taken by a mesh that needed the multiply.
     *
     * The 08-06 instrument session exonerated nullPal / heapFill / fifStale with
     * the symptom on screen, and the twodoor report named this as the strongest
     * uncovered candidate: under OPENGIRL_GPU_SKIN_SPLIT the vertex shader does
     *
     *     boneMat = (ibOff == 0xFFFFFFFF) ? jointPalette[joOff+k]
     *                                     : jointPalette[joOff+k] * invBind[ibOff+k]
     *
     * (shaders/skinned_gbuffer_xmat.vert:80-85, skinned_pbr.vert:58-62). The
     * sentinel is CORRECT for a draw whose palette is already baked
     * (restW x invBind pre-multiplied on the CPU) -- 1-joint eye/lash units and
     * the legacy scene-graph baked lane. It is a DEFECT for a draw carrying a
     * full restW skeleton palette, because the shader then uses raw world
     * matrices as bone matrices and the mesh renders bind-like. Nothing counted
     * the difference; `invBindPoolSkips` covers only overflow, which reads 0.
     *
     * The discriminator available AT THIS SITE, with no new plumbing:
     *   dc.invBindMatrices == nullptr && dc.jointCount > 1
     * jointCount is the per-draw skeleton size (peNumBones == 159 for a real
     * avatar, 1 for the baked eye/lash units). So `sentBig` is exactly
     * "sentinel taken by a multi-joint draw" and `sentOne` is the by-design
     * legacy population, kept as context so the class is never a bare zero.
     *
     * Reachability is not argued here, it is code: the Haskell emitter at
     * src/Viewer/Frame/DrawLoopBody.hs:4050 falls back to
     *     if rw == nullPtr then (meshPalettePtr, nullPtr) else (rw, ib)
     * and pokes sdcJointCount = peNumBones UNCONDITIONALLY (:4346-4348). The
     * engine-owned twin at draw_builder.cpp:8345 reads invBindPtr = 0 on a
     * g_riggedMeshInvBind miss with r.jointCount = av.numBones and NO guard --
     * only its self-lane sibling (:9150) refuses the draw.
     *
     * heartbeat: ibDraws is incremented UNCONDITIONALLY for every draw that
     * reaches the resolve, and printed every window. The avinterp arc lost a
     * night to three counters placed off the executing path; a line whose
     * heartbeat is 0 says the instrument is broken, not the engine.
     * Cost: one compare per skinned draw on a value already loaded.
     * ------------------------------------------------------------------------ */
    uint32_t ibDraws = 0, ibSentBig = 0, ibSentOne = 0, ibResident = 0,
             ibAppend = 0, ibOvf = 0, ibSplitOff = 0;
    uint32_t ibOffenderMesh[6] = {0, 0, 0, 0, 0, 0};
    uint32_t ibOffenderN = 0;
    auto ibNoteOffender = [&](uint32_t meshHash) {
        if (ibOffenderN >= 6) return;
        for (uint32_t i = 0; i < ibOffenderN; ++i) if (ibOffenderMesh[i] == meshHash) return;
        ibOffenderMesh[ibOffenderN++] = meshHash;
    };
    /* [INVBIND] POSITIVE CONTROL (OPENGIRL_INVBIND_NEGCTL=1, DEFAULT OFF).
     * TRUE DATA-PATH injection, deliberately: for ONE multi-joint draw on one
     * frame the invBind resolve is forced down the null arm, so the draw really
     * does take the sentinel the defect takes and really does render bind-like
     * for a single frame (~10 ms at the owner's measured 91-150 fps). That is
     * the same standard heapFill's control met and the one nullPal's could not.
     * Window OPENS at frame 300 and STAYS open -- the twodoor control proved a
     * single-frame arm can be starved by branch scheduling (heapFill needed 73
     * frames and fifStale 133 to find a visit); the one-shot latch is what makes
     * it fire exactly once. Flags-off, every site below is one not-taken branch
     * off a function-static and no injection code runs. */
    static const bool ibNegCtl = [] {
        const char* v = og_getenv("OPENGIRL_INVBIND_NEGCTL");
        return v && v[0] == '1';
    }();
    static bool ibInjDone = false;
    const bool ibInjFrame = ibNegCtl
        && _frameCount.load(std::memory_order_relaxed) >= 300;

    // [SKMERGE-XMAT] texture-view slot resolution (opaque list only): first sight of
    // a handle claims the next dynamic slot; INVALID → the channel's default slot;
    // array full → *ovf (the material routes to the unmerged legacy lane, rider 2).
    auto xmatSlotFor = [&](TextureHandle h, uint8_t samplerCode,
                           uint32_t defSlot, bool* ovf, bool linearData=false) -> uint32_t {
        if (h == INVALID_TEXTURE) return defSlot;
        const XmatTexKey key{h, samplerCode,linearData};
        auto it = _xmatTexToSlot.find(key);
        if (it != _xmatTexToSlot.end()) return it->second;
        if (XMAT_SLOT_FIRST_DYNAMIC + _xmatTexHandles.size() >= XMAT_TEX_ARRAY_SIZE) {
            *ovf = true;
            return defSlot;
        }
        uint32_t slot = XMAT_SLOT_FIRST_DYNAMIC + static_cast<uint32_t>(_xmatTexHandles.size());
        _xmatTexHandles.push_back(key);
        _xmatTexToSlot.emplace(key, slot);
        return slot;
    };

    // SKLASTKEY compares canonical identities, but finding those identities
    // still walked the same immutable job maps once per draw. Cache only that
    // translation, within this function call, before the existing last-key path.
    static const bool identityMemoOn = [] {
        const char* e = og_getenv("OPENGIRL_SKIN_IDENTITY_MEMO");
        return skinCombinedEnabled() && (!e || e[0] != '0');
    }();
    const bool identityOracle = identityMemoOn && skinCombinedOracle();
    const bool identityNegative = identityOracle && [] {
        const char* e = og_getenv("OPENGIRL_SKIN_COMBINED_NEGCTL");
        return e && e[0] == '1';
    }();
    SkinResolvedIdentityMemo jointIdentityMemo, inverseBindIdentityMemo;
    const auto jointIdentityLookup = [this](const float* ptr) {
        if (!_bodyFrameJob) return ptr;
        auto it = _bodyFrameJob->jointIdentity.find(ptr);
        return it == _bodyFrameJob->jointIdentity.end() ? ptr : it->second;
    };
    const auto inverseBindIdentityLookup = [this](const float* ptr) {
        if (!_bodyFrameJob) return ptr;
        auto it = _bodyFrameJob->invBindIdentity.find(ptr);
        return it == _bodyFrameJob->invBindIdentity.end() ? ptr : it->second;
    };
    const auto jointIdentity = [&](const float* ptr) {
        return identityMemoOn ? jointIdentityMemo.resolve(ptr, jointIdentityLookup, identityOracle, identityNegative)
                              : jointIdentityLookup(ptr);
    };
    const auto invBindIdentity = [&](const float* ptr) {
        return identityMemoOn ? inverseBindIdentityMemo.resolve(ptr, inverseBindIdentityLookup, identityOracle, identityNegative)
                              : inverseBindIdentityLookup(ptr);
    };
    // [SSB-CHG] o1 stands down (today's loop verbatim, shadows voided) under skinPos16 (its path writes through a
    // getBuffer pointer) and under every older diagnostic / oracle env of this loop.
    bool ssbChgLive = ssbChgOn && !skinPos16Enabled() && !pfNegCtl && !ibNegCtl && !skLastKeyOracle
                      && !identityOracle && !_palSparseOracle && !_palGatherOracle;
#ifdef JOINT_NATIVE_RECORDER
    ssbChgLive = false;
#endif
    bool ssbChgGrew = false;   // a palette slot grow this pass: palette links off for the rest of the pass
    auto processList = [&](const std::vector<SkinnedDrawCommand>& drawList,
                           std::vector<SkinnedDrawBatch>& outBatches,
                           const std::vector<uint32_t>* drawHashes,
                           bool xmatFill) {
        double skT0 = 0.0, skTb = 0.0, skTprev = 0.0;   // [SKFILL-SPLIT]
        // [SKLASTKEY] per-frame one-entry memos (valid flags reset on every miss path; a
        // 'continue' inside a section leaves its flag false, so a skipped draw never seeds a hit).
        const float* skLkPal = nullptr; uint32_t skLkPalOff = 0; bool skLkPalValid = false;
        const float* skLkIb  = nullptr; uint32_t skLkIbOff  = 0; bool skLkIbValid  = false; uint32_t skLkIbCnt = 0;
        typename std::decay<decltype(drawList[0].material)>::type skLkMat{}; uint32_t skLkMatIdx = 0;
        bool skLkMatNR = false, skLkMatOvf = false, skLkMatValid = false;
        typename std::decay<decltype(drawList[0].indexBuffer)>::type skLkIbuf{}; uint32_t skLkIbufOff = 0;
        bool skLkIbufAtlas = false, skLkIbufValid = false;
        // [SSB-MEMO] rows for the opaque + transparent lists only: the shadow feed calls this lambda once per
        // source into one batch vector, so a draw position there has no stable meaning.
        std::vector<SsbIbRow>* ssbRows = nullptr;
        if (ssbMemoOn) {
            if (&outBatches == &_skinnedOpaqueBatches)           ssbRows = &_ssbIbRows[0];
            else if (&outBatches == &_skinnedTransparentBatches) ssbRows = &_ssbIbRows[1];
            if (ssbRows && ssbRows->size() < drawList.size()) ssbRows->resize(drawList.size());
        }
        // [SSB-CHG] o1 runs on the opaque list only (see VulkanEngine::_ssbChgShadow).
        const bool chgList = &outBatches == &_skinnedOpaqueBatches;
        const bool chg = chgList && ssbChgLive;
        const uint32_t chgF = _currentFrame;
        const uint32_t chgBase = _transformCount;
        uint32_t chgLo = 0, chgHi = 0;
        uint64_t chgGen = 0;
        bool chgLinks = false, chgKeyMiss = false;
        if (chgList && !chg) {
            _ssbChgHi[chgF] = 0;
            if (!ssbChgFirstFail) ssbChgFirstFail = 1;
        } else if (chg) {
            const void* mp[5] = {transformData, jointOffsetData, uuidHashData, matIndexData, invBindOffsetData};
            if (memcmp(mp, _ssbChgMapped[chgF], sizeof mp) != 0) {
                memcpy(_ssbChgMapped[chgF], mp, sizeof mp);
                _ssbChgHi[chgF] = 0; ssbChgInval++;
                if (!ssbChgFirstFail) ssbChgFirstFail = 2;
            }
            chgLo = _ssbChgLo[chgF]; chgHi = _ssbChgHi[chgF];
            if (_ssbChgShadow[chgF].size() < chgBase + drawList.size()) _ssbChgShadow[chgF].resize(chgBase + drawList.size());
            chgGen = _resources.bufferLayoutGen();
            if (chgGen != ssbChgLastGen) { ssbChgGenBumps++; ssbChgLastGen = chgGen; }
            chgLinks = _ssbChgLinksOk && _ssbChgRec.size() == drawList.size();
            if (!chgLinks && !ssbChgFirstFail) ssbChgFirstFail = 3;
            _ssbChgOk.assign(drawList.size(), 0);
            if (_ssbChgPalOff.size() < drawList.size()) {
                _ssbChgPalOff.resize(drawList.size()); _ssbChgMatRes.resize(drawList.size());
            }
        }
        const auto chgIbKey = [](SsbChgDrawRec* r, uint64_t h, uint64_t g) {
            if (r->ibuf != h || r->ibGen != g) { r->ibuf = h; r->ibGen = g; r->ibValid = r->rgValid = false; }
        };
        for (size_t idx = 0; idx < drawList.size(); ++idx) {
            const auto& dc = drawList[idx];
            skLkDraws++;
            if (g_skFillOn) { const double t = skNowMs(); if (skTprev > 0.0) g_skFillMs[2] += t - skTprev; skT0 = t; skTprev = 0.0; }
            if (_transformCount >= MAX_TRANSFORMS) {
                _frameWarnings.transformOverflow = true;
                // [JointSkip] every remaining draw in this list is dropped by the break.
                transformSkips += static_cast<uint32_t>(drawList.size() - idx);
                break;
            }

            // [SSB-CHG] this draw's record: link key equal to the record = links usable for this draw.
            SsbChgDrawRec* cr = (chg && idx < _ssbChgRec.size()) ? &_ssbChgRec[idx] : nullptr;
            const bool chgKey = cr && chgLinks && cr->pal == dc.jointMatrices && cr->jc == dc.jointCount
                                && cr->mat == dc.material;
            if (chg) { ssbChgDraws++; if (!chgKey) chgKeyMiss = true; }
            // Write joint matrices to SSBO (with pointer deduplication)
            uint32_t jointOffset = 0;
            // [PALFEED] denominator + the nullPal class. Taken BEFORE the guard
            // so a draw that falls through it is counted, not silently skipped.
            pfDraws++;
            if (!(dc.jointMatrices && dc.jointCount > 0)) pfNullPal++;
            /* [PALFEED] positive control, class nullPal. COUNTER-PATH injection:
             * bumps the counter, the offender list and the HIT print exactly as a
             * real null palette would, but does NOT zero the jointOffset the draw
             * actually renders with. Genuinely nulling it would bind-pose one
             * avatar for a frame, and the control has to be visually harmless.
             * So this proves the counting/naming/printing path is live; it does
             * not prove the upstream null can occur (nothing can prove that but
             * the defect). Single-shot per process. */
            if (pfInjFrame && !pfInjNull && dc.jointMatrices && dc.jointCount > 1) {
                pfInjNull = true; pfNullPal++;
            }
            const uint32_t chgPalRep = (chgKey && !ssbChgGrew) ? cr->palRep : UINT32_MAX;
            if (chgPalRep != UINT32_MAX && (_ssbChgOk[chgPalRep] & 1u)) {
                // [SSB-CHG] an earlier draw with this raw palette pointer (jointCount not smaller) resolved it THIS
                // frame with today's body; offsets never move within the pass unless a slot grows (ssbChgGrew).
                jointOffset = _ssbChgPalOff[chgPalRep]; ssbChgPalShort++;
            } else
            if (dc.jointMatrices && dc.jointCount > 0) {
              if (chg) ssbChgPalRep++;
              const float* paletteKey = jointIdentity(dc.jointMatrices);
              if (skLastKeyOn && skLkPalValid && paletteKey == skLkPal) {
                  // [SKLASTKEY] same palette as the previous draw: the slot is already resolved
                  // (both paths are append-only within the frame; the once-per-ptr staging and the
                  // dirty bookkeeping ran on the first draw). Only per-draw telemetry classes
                  // ([PALFEED] fifStale/coldFill counters) are now counted per palette, not per draw.
                  jointOffset = skLkPalOff; skLkHitPal++;
                  if (skLastKeyOracle) {
                      bool ok = false; uint32_t exp = 0;
                      if (!usePersistent) { auto o = seenPalettes.find(paletteKey); ok = o != seenPalettes.end(); if (ok) exp = o->second; }
                      else                { auto o = _palResident.find(paletteKey); ok = o != _palResident.end(); if (ok) exp = o->second.first; }
                      if (!ok || exp != jointOffset + (skLastKeyNegCtl ? 1u : 0u)) skLkMism++;
                  }
              } else {
              skLkPalValid = false;
              if (!usePersistent) {
                /* ---- LEGACY BUMP PATH (byte-identical to the pre-sparse fill) ---- */
                auto it = seenPalettes.find(paletteKey);
                if (it != seenPalettes.end()) {
                    // Reuse existing SSBO slot for this palette
                    jointOffset = it->second;
                } else {
                    // New palette — check for overflow then copy. Capacity is
                    // MODE-SIZED (2026-06-11): 128k joints under the skin split,
                    // 1M legacy — MUST match the device allocation or the memcpy
                    // below writes past the staging buffer.
                    if (_jointCount + dc.jointCount > _resources.jointCapacity()) {
                        _frameWarnings.jointOverflow = true;
                        _frameWarnings.jointsUsed = _jointCount;
                        // BUG-2 fix (BoxName-hardening): SKIP this one over-budget draw
                        // instead of break-ing the whole loop. The old `break` dropped
                        // EVERY skinned draw after the overflow point -> missing heads/
                        // bodies, and the "big shoe" giant-avatar distortion from later
                        // avatars losing their draw. `continue` drops only this new-palette
                        // draw and lets subsequent draws that reuse an already-seen palette
                        // (or whose new palette still fits) render. The parallel SSBO
                        // write-cursor (_transformCount) does NOT advance on skip, so
                        // jointOffsetData/transformData/uuidHashData stay index-consistent;
                        // _jointCount never advances on skip so it stays a correct high-water
                        // count + memcpy length. MUST stay a pure token-swap here (before the
                        // transform write below) so the skipped draw writes no transform/batch.
                        // [JointSkip] count this dropped over-budget draw (likely a head —
                        // large palette, drawn last in the transparent pass).
                        jointPoolSkips++;
                        continue;
                    }
                    jointOffset = _jointCount;
                    // S1a: transpose-gather from the ENGINE-OWNED row-major worldMats
                    // copy if a gather source is registered for this slot; else the
                    // legacy memcpy-from-heap. Key via paletteKey (jointIdentity maps
                    // the depth-2 job's owned copy back to the original slot ptr the
                    // register used; identity at depth<2). Clamp to the owned extent —
                    // callers always register the full palette ([0,numBones)) so the
                    // min is a free defensive guard, never a behavior change.
                    if (auto git = _palGatherSrc.find(paletteKey); git != _palGatherSrc.end()) {
                        const float* src = git->second.data();
                        const uint32_t nj = std::min(dc.jointCount,
                                                     static_cast<uint32_t>(git->second.size() / 16));
                        for (uint32_t j = 0; j < nj; ++j) {
                            const float* w = src + static_cast<size_t>(j) * 16;
                            float*       d = &jointData[(static_cast<size_t>(jointOffset) + j) * 16];
                            for (int c = 0; c < 4; ++c)
                              for (int r = 0; r < 4; ++r)
                                d[c*4 + r] = w[r*4 + c];   // == pokeM44ColMajor (pure permutation)
                        }
                    } else {
                        memcpy(&jointData[_jointCount * 16], dc.jointMatrices, dc.jointCount * 16 * sizeof(float));
                    }
                    _jointCount += dc.jointCount;
                    seenPalettes[paletteKey] = jointOffset;
                }
              } else {
                /* ---- PERSISTENT SLOT PATH (OPENGIRL_PAL_SPARSE_PUSH) ----
                 * Stable per-palette device slot (ptr-keyed, append-only until
                 * resetPalettePool). Upload only this-FIF dirty ranges; cold fill
                 * writes CURRENT fif + schedules the OTHER fif so both device
                 * buffers converge. Frame-in-flight-safe by construction: per-FIF
                 * buffers + the prepareFrame fence (frame N-2 done, N-1 uses 1-f). */
                const float* ptr = paletteKey;
                const float* paletteData = dc.jointMatrices;
                // FIF-arm audit 2026-07-30: `const uint32_t otherFif = 1u - _currentFrame;`
                // lived here. The complement idiom `1 - f` is binary-ONLY: at
                // _currentFrame==2 it underflows unsigned to 0xFFFFFFFF and _palDirty[
                // otherFif] became a wild write to a garbage address. "The other fif" is
                // not singular once the clock is 3 — see the cold-fill loop below.
                // S2g-ES.2 authoritative flip: the batched compute writes THIS palette's
                // device slot directly this frame, so SKIP the CPU transpose-gather staging
                // write + _palUploadRanges + cold-fill upload/otherFif scheduling below —
                // but KEEP the _palResident slot assignment + pool accounting (the GPU
                // targets that stable slot). Fed set is empty on non-AUTH frames ⇒ no-op.
                const bool s2gFed = !_s2gFedPalettes.empty() && _s2gFedPalettes.count(ptr) != 0;
                // [S2G-ES.3c] Move C — DIRTY-ERASE. Under the flip a fed OR echoed palette is
                // GPU-authoritative on BOTH fifs (the real dispatch writes _currentFrame, the
                // device echo writes the other fif on ITS own frame). Wipe any lingering /
                // this-frame both-FIF CPU dirty so a later drain can't (a) upload a stale
                // mini-only body pose or (b) WW-race the echo's compute write to the same slot.
                // A later CPU-authoritative transition (probe-FALSE full solve) re-registers a
                // fresh both-FIF dirty. Inert under ES.2/3a (S2G_Prod_Es3cActive()==false).
                if (s2gFed && S2G_Prod_Es3cActive()) {
                    // FIF-arm 2026-07-30: "both-FIF wipe" is an all-FIF wipe at depth N.
                    for (int df = 0; df < MAX_FRAMES_IN_FLIGHT; ++df) _palDirty[df].erase(ptr);
                }
                auto rit = _palResident.find(ptr);
                bool coldFill = false;
                if (rit == _palResident.end()) {
                    if (_palPoolUsed + dc.jointCount > _resources.jointCapacity()) {
                        // Pool exhausted (essentially unreachable: ~824 palettes/region):
                        // skip THIS palette this frame, latch auto-demote to the legacy
                        // bump path for the rest of the session (never crash).
                        _frameWarnings.jointOverflow = true;
                        _frameWarnings.jointsUsed = _palPoolUsed;
                        jointPalSkips++; _palSparseDisabled = true;
                        continue;
                    }
                    jointOffset = _palPoolUsed;
                    _palResident.emplace(ptr, std::make_pair(jointOffset, dc.jointCount));
                    _palPoolUsed += dc.jointCount;
                    _palColdOwed[ptr] = palColdOwedAll;   // [PAL-COLDOWED] fresh slot: every fif owed
                    coldFill = true;
                } else {
                    jointOffset = rit->second.first;
                    // jointCount is fixed per pid (copy semantics + constant 159 skeleton);
                    // the defensive re-slot handles the impossible-grow case (old slot
                    // leaks until clear — append-only, never corrupts).
                    if (dc.jointCount > rit->second.second) {
                        if (_palPoolUsed + dc.jointCount > _resources.jointCapacity()) {
                            _frameWarnings.jointOverflow = true; jointPalSkips++; _palSparseDisabled = true;
                            continue;
                        }
                        jointOffset = _palPoolUsed;
                        rit->second = std::make_pair(jointOffset, dc.jointCount);
                        ssbChgGrew = true; ssbChgGrow++;   // [SSB-CHG] an existing key's offset moved: links off
                        _palPoolUsed += dc.jointCount;
                        _palColdOwed[ptr] = palColdOwedAll;   // [PAL-COLDOWED] new slot: every fif owed
                        coldFill = true;
                    }
                }
                if (coldFill) pfColdFill++;
                // [PAL-COLDOWED] a cold fill is never skipped. A fed mark made before the slot was minted (pool
                // reset between the probe and this body, or the re-slot arm) used to suppress it; the dispatch
                // then refuses this palette (its slot is owed), so the CPU write is this slot's only writer.
                const bool palCpuWrite = !s2gFed || coldFill;
                if (!palCpuWrite) pfFedSkip++;
                if (palCpuWrite && processedThisFrame.insert(ptr).second) {   // once per ptr per frame; GPU-authoritative palettes skip the CPU staging path
                    uint32_t rs = 0, rc = 0;   // dirty range to upload (joints), relative to slot base
                    if (coldFill) {
                        rs = 0; rc = dc.jointCount;
                        // Cold fill writes THIS fif now and owes the full range to every
                        // OTHER per-FIF device buffer (two of them at clock=3, one at 2).
                        for (int df = 0; df < MAX_FRAMES_IN_FLIGHT; ++df)
                            if (df != static_cast<int>(_currentFrame))
                                _palDirty[df][ptr] = std::make_pair(0u, dc.jointCount);
                        _palDirty[_currentFrame].erase(ptr);
                    } else {
                        auto dit = _palDirty[_currentFrame].find(ptr);
                        if (dit != _palDirty[_currentFrame].end()) {
                            rs = dit->second.first;
                            rc = dit->second.second - dit->second.first;
                            _palDirty[_currentFrame].erase(dit);
                        }
                    }
                    if (rc > 0) {
                        // S1a: engine-side transpose-gather straight into the SSBO staging
                        // slot when a row-major worldMats source is registered for this
                        // slot ptr (default-ON split per-avatar palettes). Covers BOTH the
                        // dirty-range fill AND cold-fill (coldFill set rs=0,rc=jointCount).
                        // Under gather-ON the PaletteManager heap is stale (Haskell stopped
                        // writing it), so this MUST prefer the gather source. Miss ⇒ the
                        // legacy memcpy-from-heap (baked eye/lash palettes, gather-OFF).
                        // Reads the ENGINE-OWNED copy, clamped to its extent (defensive —
                        // registration always covers the full palette in practice).
                        /* [PALFEED] positive control, class heapFill. TRUE DATA-PATH
                         * injection: for one draw on one frame the gather lookup is
                         * forced to miss, so the fill really does take the
                         * memcpy-from-heap arm the defect would take. That writes
                         * restW into this palette's slot for a single frame; the
                         * per-frame feed re-marks it dirty and the next frame
                         * overwrites it, so the cost is at most one frame (~8 ms at
                         * the owner's rate) on one avatar, under a flag that is off
                         * unless deliberately set. Single-shot per process. */
                        const bool pfForceHeap =
                            pfInjFrame && !pfInjHeap && dc.jointCount > 1;
                        if (pfForceHeap) pfInjHeap = true;
                        auto pfGit = pfForceHeap ? _palGatherSrc.end()
                                                 : _palGatherSrc.find(ptr);
                        if (auto git = pfGit; git != _palGatherSrc.end()) {
                            pfGatherFill++;
                            const float* src = git->second.data();
                            const uint32_t je = std::min(rs + rc,
                                                         static_cast<uint32_t>(git->second.size() / 16));
                            for (uint32_t j = rs; j < je; ++j) {
                                const float* w = src + static_cast<size_t>(j) * 16;
                                float*       d = &jointData[(static_cast<size_t>(jointOffset) + j) * 16];
                                for (int c = 0; c < 4; ++c)
                                  for (int r = 0; r < 4; ++r)
                                    d[c*4 + r] = w[r*4 + c];   // == pokeM44ColMajor (pure permutation)
                            }
                            // Oracle: only compare over the intersection of the fill
                            // range [rs,rs+rc) with the range Haskell freshly wrote to the
                            // heap this frame (ground truth). The intersection guards
                            // against a FIF-convergence-widened fill range reading stale
                            // heap outside the pushed range (false positive).
                            if (_palGatherOracle) {
                                auto hw = _palHeapWrittenThisFrame.find(ptr);
                                if (hw != _palHeapWrittenThisFrame.end()) {
                                    uint32_t cs = std::max(rs, hw->second.first);
                                    uint32_t ce = std::min(rs + rc, hw->second.second);
                                    if (ce > cs) oracleCheckPaletteGather(paletteData, jointOffset, cs, ce - cs);
                                }
                            }
                        } else {
                            // [PALFEED] heapFill: the gather source for this palette is
                            // ABSENT, so what lands in the device slot is the
                            // PaletteManager heap = restW as seeded by registerPalette
                            // (OpenGirl.hs mints it from ensureAvatarRestW) or re-pointed
                            // by Renderer_PaletteUpdate. That is the rest pose. Baked
                            // 1-joint eye/lash palettes take this path by design and are
                            // excluded; a real skeleton here is the T-pose being born.
                            if (pfGatherLaneLive && dc.jointCount > 1) {
                                pfHeapFill++;
                                pfNoteOffender(ptr);
                            } else if (dc.jointCount > 1) {
                                /* [PALFEED] heapDark (DOOR-4 audit, 2026-08-06): the
                                 * SAME event as heapFill -- a real skeleton palette
                                 * whose device slot is being filled from the
                                 * PaletteManager heap, i.e. the rest pose -- but with
                                 * the `pfGatherLaneLive` guard suppressing the count
                                 * because _palGatherSrc is EMPTY. That is not a rare
                                 * state: PaletteManager::clear() on teleport wipes
                                 * _palGatherSrc, and the owner's 08-06 session read
                                 * gatherLane=0 for 840 frames after TP#1 and 900 after
                                 * TP#2 -- ~10% of the session, and the window in which
                                 * both of its `TPOSE` markers fired. heapFill is
                                 * deliberately left byte-identical (it is an existing
                                 * oracle with a witnessed baseline); this counts what
                                 * that guard was dropping so nothing is silent. */
                                pfHeapDark++;
                                pfNoteOffender(ptr);
                            }
                            memcpy(&jointData[(jointOffset + rs) * 16], paletteData + rs * 16,
                                   static_cast<size_t>(rc) * 16 * sizeof(float));   // heap → staging[f] at slot
                        }
                        _palUploadRanges.emplace_back(jointOffset + rs, rc);     // staging[f] → device[f]
                        pfWroteThisFrame.insert(ptr);   /* [PALFEED] this fif's slot got bytes */
                        // [PAL-COLDOWED] a full-range upload to THIS fif's device slot is now recorded: debt paid.
                        if (rs == 0u && rc >= dc.jointCount) {
                            if (auto co = _palColdOwed.find(ptr); co != _palColdOwed.end()) {
                                co->second &= ~(1u << _currentFrame);
                                if (co->second == 0u) _palColdOwed.erase(co);
                            }
                        }
                    } else if (dc.jointCount > 1) {
                        // [PALFEED] heldPal: drawn, not fed by the GPU compute and no
                        // CPU dirty range to upload -- nothing wrote this palette's
                        // device slot this frame. CONTEXT ONLY, never an offender: the
                        // 2026-08-06 baseline leg reads ~19/frame out of 2978 draws
                        // because the avatar budget deliberately freezes distant
                        // avatars, and a counter that is nonzero on a clean run is not
                        // an oracle. The pathological subset -- a palette that IS being
                        // written on another frame-in-flight but not on this one -- is
                        // isolated by fifStale below, which reads exactly 0 at baseline.
                        pfHeldPal++;
                    }
                    if (_palSparseOracle) oracleCheckPalette(paletteData, jointOffset, dc.jointCount);
                }
                /* [PALFEED] fifStale — the PER-FIF divergence class, and on this
                 * machine the one with a live precedent. With OPENGIRL_S2G
                 * AUTHORITATIVE (es3=1, which the owner's 2026-08-06 session ran:
                 * "[S2G-AUTH] ARMED ... AUTHORITATIVE"), a fed palette skips the CPU
                 * staging entirely and Move C ERASES its dirty on every frame-in-
                 * flight, while the compute writes only _currentFrame's buffer. The
                 * other FIF is then owed to the device echo — and that session logged
                 * `echoCount=0` for its whole length. A FIF whose slot never gets
                 * written keeps its cold-fill contents, which came from the
                 * PaletteManager heap = restW = BIND POSE. Alternate frames then draw
                 * a bind-posed avatar while the animation state stays perfectly
                 * healthy — precisely the symptom (anim=N/N, TPOSE want=[] silent).
                 *
                 * The counter deliberately does NOT trust the echo's own bookkeeping:
                 * it records, per (fif, palette), the frame its slot was last written
                 * by EITHER writer, and fires when this FIF is stale while some other
                 * FIF is fresh. That is an outcome measurement, so it stays correct no
                 * matter which of the three writers was supposed to have run. */
                {
                    static std::unordered_map<const float*, uint64_t>
                        sLastWriteFif[MAX_FRAMES_IN_FLIGHT];
                    const uint64_t fnow = _frameCount.load(std::memory_order_relaxed);
                    const bool wroteNow = s2gFed || pfWroteThisFrame.count(ptr) != 0;
                    if (wroteNow) {
                        sLastWriteFif[_currentFrame][ptr] = fnow;
                    } else if (dc.jointCount > 1) {
                        auto mine = sLastWriteFif[_currentFrame].find(ptr);
                        const uint64_t mineAge = (mine == sLastWriteFif[_currentFrame].end())
                                               ? UINT64_MAX : fnow - mine->second;
                        uint64_t bestOtherAge = UINT64_MAX;
                        for (int df = 0; df < MAX_FRAMES_IN_FLIGHT; ++df) {
                            if (df == static_cast<int>(_currentFrame)) continue;
                            auto o = sLastWriteFif[df].find(ptr);
                            if (o != sLastWriteFif[df].end())
                                bestOtherAge = std::min(bestOtherAge, fnow - o->second);
                        }
                        /* Another FIF written within 2 frames = this palette is
                         * actively animating; 8 frames of silence on THIS one is not
                         * a still avatar, it is a starved buffer. */
                        /* [PALFEED] positive control, class fifStale. COUNTER-PATH
                         * injection (same reasoning as nullPal): faking the per-FIF
                         * write history would corrupt real engine state, so the
                         * control forces the predicate for one palette on one frame
                         * and leaves the maps alone. Single-shot per process. */
                        const bool pfForceFif = pfInjFrame && !pfInjFif;
                        if (pfForceFif) pfInjFif = true;
                        if (pfForceFif || (bestOtherAge <= 2 && mineAge >= 8)) {
                            pfFifStale++;
                            pfNoteOffender(ptr);
                        }
                    }
                }
                // _jointCount tracks the drawn-slot high-water (telemetry + the
                // demote-frame legacy fallback upload size).
                if (jointOffset + dc.jointCount > _jointCount) _jointCount = jointOffset + dc.jointCount;
              }
              skLkPal = paletteKey; skLkPalOff = jointOffset; skLkPalValid = true;   // [SKLASTKEY]
              }
            }
            if (chgKey) { _ssbChgPalOff[idx] = jointOffset; _ssbChgOk[idx] |= 1u; }   // [SSB-CHG]

            // OPENGIRL_GPU_SKIN_SPLIT: resolve this draw's invBind offset (binding 11).
            // Sentinel 0xFFFFFFFF ⇒ "legacy, skip invBind multiply" — used for any draw
            // with no per-mesh invBind (eye/lash/parity baked palettes AND the
            // scene-graph PaletteManager baked draws, which carry invBindMatrices==nullptr)
            // AND on invBind-pool overflow. The shader then reads jointPalette directly,
            // so split + legacy-baked draws coexist correctly under one ON pipeline.
            if (g_skFillOn) { const double t = skNowMs(); g_skFillMs[0] += t - skT0; skTb = t; }
            uint32_t invBindOffset = kInvBindSentinel;
            /* [INVBIND] heartbeat -- UNCONDITIONAL, before every branch below, so a
             * zero in any class is separable from "the site did not run". */
            ibDraws++;
            const uint32_t ibMeshHash =
                (drawHashes && idx < drawHashes->size()) ? (*drawHashes)[idx] : 0u;
            /* [INVBIND] positive control: force ONE multi-joint draw down the null
             * arm (see the block header). Single-shot per process, flag-gated. */
            bool ibForceNull = false;
            if (ibInjFrame && !ibInjDone && _gpuSkinSplit
                && dc.invBindMatrices && dc.jointCount > 1) {
                ibInjDone = true; ibForceNull = true;
                fprintf(stdout, "[INVBIND-NEGCTL] forced ONE draw to the sentinel "
                        "f=%llu mesh=%08x joints=%u -- sentBig must read exactly 1\n",
                        static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                        ibMeshHash, dc.jointCount);
                fflush(stdout);
            }
            if (!_gpuSkinSplit) {
                ibSplitOff++;
            } else if (!dc.invBindMatrices || ibForceNull) {
                /* THE CLASS. jointCount > 1 == a real skeleton palette that needs
                 * the multiply; <= 1 == the by-design baked eye/lash + legacy
                 * scene-graph population, counted separately so sentBig is never a
                 * bare zero with no denominator beside it. */
                if (dc.jointCount > 1) { ibSentBig++; ibNoteOffender(ibMeshHash); }
                else                   { ibSentOne++; }
            } else if (dc.jointCount == 0) {
                ibSentOne++;
            }
            if (_gpuSkinSplit && dc.invBindMatrices && dc.jointCount > 0 && !ibForceNull) {
                const float* invBindKey = invBindIdentity(dc.invBindMatrices);
                SsbIbRow* ssbRow = ssbRows ? &(*ssbRows)[idx] : nullptr;   // [SSB-MEMO]
                const bool ssbRowHit = ssbRow && ssbRow->key == invBindKey;
                // [IB-RESERVED] joints reserved at invBindOffset. An append reserves exactly dc.jointCount; a hit
                // carries the count the key was FIRST seen with (the map entry's .second, copied into both memos).
                uint32_t ibReserved = dc.jointCount;
                if (skLastKeyOn && skLkIbValid && invBindKey == skLkIb) {   // [SKLASTKEY]
                    ibResident++; invBindOffset = skLkIbOff; ibReserved = skLkIbCnt; skLkHitIb++;
                    if (skLastKeyOracle) { auto o = _invBindResident.find(invBindKey); const bool ok = o != _invBindResident.end();
                        if (!ok || o->second.first != invBindOffset + (skLastKeyNegCtl ? 1u : 0u)) skLkMism++; }
                } else if (ssbRowHit) {   // [SSB-MEMO] same key at this position: the offset is final
                    // INVARIANT: this hit is exact only because _invBindResident is emplace-only (the one
                    // writer is the emplace below). An erase / clear / reassign anywhere breaks it; the
                    // shrink guard before processList catches a shrink, NOT a reassign in place.
                    ibResident++; ssbHit++;
                    invBindOffset = ssbRow->offset;
                    ibReserved = ssbRow->count;
                    skLkIb = invBindKey; skLkIbOff = invBindOffset; skLkIbCnt = ibReserved; skLkIbValid = true;
                } else if (auto it2 = _invBindResident.find(invBindKey); it2 != _invBindResident.end()) {
                    ibResident++;
                    invBindOffset = it2->second.first;
                    ibReserved = it2->second.second;
                    skLkIb = invBindKey; skLkIbOff = invBindOffset; skLkIbCnt = ibReserved; skLkIbValid = true;
                } else if (_invBindPoolUsed + dc.jointCount <= _resources.invBindCapacity()) {
                    ibAppend++;
                    /* First sight of this mesh's invBind THIS SESSION: write the
                     * staging mirror at the pool offset + record the append (the
                     * frame upload copies exactly this range staging→pool). */
                    invBindOffset = _invBindPoolUsed;
                    memcpy(&invBindData[_invBindPoolUsed * 16], dc.invBindMatrices,
                           dc.jointCount * 16 * sizeof(float));
                    _invBindAppendsThisFrame.emplace_back(_invBindPoolUsed, dc.jointCount);
                    // INVARIANT [SSB-MEMO]: this emplace is _invBindResident's ONLY writer; once a key is
                    // resident its offset never changes. The row memo's hit branch above relies on that.
                    // Do not add an erase / clear / reassign without dropping every _ssbIbRows row.
                    _invBindResident.emplace(invBindKey,
                                             std::make_pair(_invBindPoolUsed, dc.jointCount));
                    /* [INVBIND-IMMUT] first-sight fingerprint of the SOURCE buffer.
                     * Key/hash off invBindKey, never off dc.invBindMatrices: with INC-1
                     * they are the same pointer, but under the OPENGIRL_MATREUSE_INVBIND=0
                     * restore dc.invBindMatrices is a JOB-LOCAL copy that dies at the next
                     * snapshot clear — re-hashing it 240 frames later would itself be the
                     * use-after-free this witness exists to catch. invBindKey is the
                     * stable Haskell-owned pointer in both arms. */
                    if (_invBindImmutOn)
                        _invBindImmut.push_back({invBindKey, dc.jointCount,
                                                 fnv1a64Floats(invBindKey,
                                                               static_cast<size_t>(dc.jointCount) * 16)});
                    _invBindPoolUsed += dc.jointCount;
                } else {
                    /* invBind pool OVERFLOW (2026-07-02 white-mass root): the old
                     * fallback left the sentinel = restW-only render — "slightly
                     * wrong" for near-origin binds but SIM-SCALE MASSES for
                     * far-bind-space content (v at ±90m expects the invBind
                     * translation to pull it back; restW alone flings it) — the
                     * 2026-06-11 "giant mutation" mechanism, re-hit at TestVenue volume
                     * once the engine self-build drew the full frustum set
                     * (~11-12k rigged meshes > the 3.3k-mesh 32MB pool). SKIP the
                     * draw instead (invisible + counted beats exploded), mirroring
                     * the joint-pool overflow semantics. Pool default also raised +
                     * env-tunable (OPENGIRL_INVBIND_POOL_MB) AND is now
                     * SESSION-CUMULATIVE (persistent pool) — overflow means 13k+
                     * unique skinned meshes seen this session, not per-frame. */
                    invBindPoolSkips++;
                    ibOvf++;
                    continue;
                }
                if (dc.jointCount > ibReserved) {
                    /* [IB-RESERVED] a resident hit whose reservation is SHORTER than this draw's jointCount (the key
                     * was first seen with fewer joints: one invBind buffer drawn with two skeleton sizes, or a host
                     * pointer re-used). The shaders would read invBind rows past the reservation = the next mesh's
                     * rows, or past the pool end. SKIP + count, exactly as the pool-overflow branch above: same
                     * continue point, no transform row written, and the map stays emplace-only ([SSB-MEMO]).
                     * Not reachable today: every emitter passes the session-constant skeleton size. PIN_ENGINE. */
                    invBindPoolSkips++; ibOvf++; ibNoteOffender(ibMeshHash);
                    static bool ibShortOnce = false;
                    if (!ibShortOnce) {
                        ibShortOnce = true;
                        fprintf(stdout, "[IB-RESERVED] FIRST short reservation f=%llu mesh=%08x reserved=%u jointCount=%u"
                                " off=%u -- draw skipped (counted in [INVBIND] ovf=)\n",
                                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                                ibMeshHash, ibReserved, dc.jointCount, invBindOffset);
                        fflush(stdout);
                    }
                    continue;
                }
                if (ssbRow) {   // [SSB-MEMO] invBindOffset is resident here (every branch that reaches this line)
                    if (!ssbRowHit) { ssbFill++; ssbRow->key = invBindKey; ssbRow->offset = invBindOffset; ssbRow->count = ibReserved; }
                }
            }

            // Write model matrix to transform SSBO
            if (g_skFillOn) { const double t = skNowMs(); g_skFillMs[1] += t - skTb; skTprev = t; }
            uint32_t transformIdx = _transformCount;
            _skinCombined.addDraw(transformIdx, jointOffset, invBindOffset, dc.jointCount);
            if(skinPos16Enabled()) {
                auto* posBuffer = _resources.getBuffer(dc.vertexBuffer);
                _resources.skinPosition16.mapped(_currentFrame)[transformIdx] = posBuffer ? posBuffer->position16 : SkinPositionRecord{};
            }
            // [SSB-CHG] a row store is skipped only when the row lies in shadow f's range AND equals it (staging f
            // still holds what we stored there two frames ago); every store also lands in the shadow.
            SsbChgShadowRow chgDummy;
            SsbChgShadowRow& chgS = chg ? _ssbChgShadow[chgF][_transformCount] : chgDummy;
            const bool chgHit = chg && _transformCount >= chgLo && _transformCount < chgHi;
            if (!(chgHit && memcmp(chgS.m, dc.modelMatrix, sizeof chgS.m) == 0)) {
                memcpy(&transformData[_transformCount * 16], dc.modelMatrix, 16 * sizeof(float));
                if (chg) { memcpy(chgS.m, dc.modelMatrix, sizeof chgS.m); ssbChgRowsStored++; }
            }
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::transformWrite(_currentFrame,jr::bits(_resources.jointTransformSource(_currentFrame)),
        jr::bits(_resources.jointTransformDestination(_currentFrame)),_transformCount,dc.modelMatrix,3));
#endif

            // Write joint offset to SSBO (indexed by transform index = gl_InstanceIndex)
            if (!(chgHit && chgS.jo == jointOffset)) jointOffsetData[_transformCount] = jointOffset;
            chgS.jo = jointOffset;
            // OPENGIRL_GPU_SKIN_SPLIT: parallel invBind offset (binding 11), same index.
            if (invBindOffsetData) {
                if (!(chgHit && chgS.ibo == invBindOffset)) invBindOffsetData[_transformCount] = invBindOffset;
                chgS.ibo = invBindOffset;
            }

            // v2 Phase 2A Pivot B: read hash from parallel array (indexed identically to drawList).
            {
                const uint32_t uuidV = (drawHashes && idx < drawHashes->size()) ? (*drawHashes)[idx] : 0u;
                if (!(chgHit && chgS.uuid == uuidV)) uuidHashData[_transformCount] = uuidV;
                chgS.uuid = uuidV;
            }

            // [SKMERGE-XMAT] per-draw record + slot resolution (opaque list only —
            // the xmat shaders run only in the opaque gbuffer pass).
            bool xmatNotReady = false, xmatOverflow = false;
            if (matIndexData) {
                uint32_t tIdx = 0;
                const uint32_t chgMatRep = (chgKey && xmatFill) ? cr->matRep : UINT32_MAX;
                if (chgMatRep != UINT32_MAX && (_ssbChgOk[chgMatRep] & 2u)) {
                    // [SSB-CHG] an earlier draw with this material resolved it THIS frame with today's body (readiness,
                    // table record, slots); a material's verdict and table index are fixed after its first draw.
                    const uint32_t v = _ssbChgMatRes[chgMatRep];
                    tIdx = v & 0x3FFFFFFFu; xmatNotReady = ((v >> 30) & 1u) != 0; xmatOverflow = ((v >> 31) & 1u) != 0;
                    if (xmatNotReady) _xmatNotReadyDraws++;
                    if (xmatOverflow) _xmatOverflowDraws++;
                    ssbChgMatShort++;
                } else
                if (xmatFill && skLastKeyOn && skLkMatValid && dc.material == skLkMat) {   // [SKLASTKEY]
                    tIdx = skLkMatIdx; xmatNotReady = skLkMatNR; xmatOverflow = skLkMatOvf; skLkHitMat++;
                    if (xmatNotReady) _xmatNotReadyDraws++;
                    if (xmatOverflow) _xmatOverflowDraws++;
                    if (skLastKeyOracle && !xmatNotReady) { auto o = _xmatMatToIdx.find(dc.material); const bool ok = o != _xmatMatToIdx.end();
                        const uint32_t expIdx = (ok && !(o->second & 0x80000000u)) ? o->second : 0u; const bool expOvf = ok && (o->second & 0x80000000u);
                        if (!ok || expOvf != xmatOverflow || expIdx != tIdx + (skLastKeyNegCtl ? 1u : 0u)) skLkMism++; }
                } else if (xmatFill) {
                    skLkMatValid = false;
                    if (chg) ssbChgMatRep++;
                    auto* m = _resources.getMaterial(dc.material);
                    if (!m || m->descriptorSet[_currentFrame] == VK_NULL_HANDLE) {
                        // Parity with the legacy NRRETAIN group-skip: not-yet-created
                        // material/descriptor ⇒ the draw renders NOTHING this frame
                        // (instanceCount=0 in the merged lane).
                        xmatNotReady = true;
                        _xmatNotReadyDraws++;
                    } else {
                        auto itT = _xmatMatToIdx.find(dc.material);
                        if (itT == _xmatMatToIdx.end()) {
                            bool ovf = false;
                            uint32_t packed;
                            if (_xmatTableCount >= XMAT_TABLE_CAP) {
                                _xmatTableOverflow++;
                                packed = 0x80000000u;   // overflow bit ⇒ legacy lane
                            } else {
                                MaterialTableRec rec;
                                ResourceManager::packMaterialUBOData(m->params, rec.ubo);
                                rec.texSlots[0] = xmatSlotFor(m->params.albedoTexture,            m->params.samplerCodes[0], XMAT_SLOT_DEFAULT_WHITE,  &ovf);
                                rec.texSlots[1] = xmatSlotFor(m->params.normalTexture,            m->params.samplerCodes[1], (m->params.isPBR || m->params.legacyAuthored) ? XMAT_SLOT_DEFAULT_DATA_NORMAL : XMAT_SLOT_DEFAULT_NORMAL, &ovf,m->params.isPBR || m->params.legacyAuthored);
                                rec.texSlots[2] = xmatSlotFor(m->params.metallicRoughnessTexture, m->params.samplerCodes[2], XMAT_SLOT_DEFAULT_MR,     &ovf,m->params.isPBR || legacySpecularContract(m->params));
                                rec.texSlots[3] = xmatSlotFor(m->params.emissiveTexture,          m->params.samplerCodes[3], XMAT_SLOT_DEFAULT_WHITE,  &ovf);
                                // The merged XMAT record owns four texture slots.
                                // Clearcoat carries three additional, independently
                                // transformed/sampled views, so route it through the
                                // established per-material descriptor lane.
                                if (m->params.clearcoat) ovf = true;
                                if (ovf) {
                                    _xmatSlotOverflowMats++;
                                    packed = 0x80000000u;   // texArr full ⇒ legacy lane
                                } else {
                                    matTableData[_xmatTableCount] = rec;
                                    packed = _xmatTableCount;
                                    _xmatTableCount++;
                                }
                            }
                            itT = _xmatMatToIdx.emplace(dc.material, packed).first;
                        }
                        if (itT->second & 0x80000000u) {
                            xmatOverflow = true;
                            _xmatOverflowDraws++;
                        } else {
                            tIdx = itT->second;
                        }
                    }
                    skLkMat = dc.material; skLkMatIdx = tIdx; skLkMatNR = xmatNotReady; skLkMatOvf = xmatOverflow; skLkMatValid = true;   // [SKLASTKEY]
                }
                if (chgKey && xmatFill) {   // [SSB-CHG]
                    _ssbChgMatRes[idx] = tIdx | (xmatNotReady ? (1u << 30) : 0u) | (xmatOverflow ? (1u << 31) : 0u);
                    _ssbChgOk[idx] |= 2u;
                }
                if (!(chgHit && chgS.mat == tIdx)) matIndexData[_transformCount] = tIdx;
                chgS.mat = tIdx;
            }

            _transformCount++;

            /* [DRAWRANGE] skinned + [SKMERGE-XMAT]: extent sanity on the model matrix, then the
             * index range against the live index allocation. `dc.vertexCount` is repurposed in this
             * lane as the headClass flag and `dc.firstVertex` is not atlas-folded, so only the INDEX
             * range is judged here (same reason as the decimator-line build). */
            {
                const uint64_t skMeshKey = ((uint64_t)dc.vertexBuffer << 32) ^ (uint64_t)dc.indexBuffer;
                if (drgExtentBad(dc.modelMatrix, 1.0f)) {
                    drgNoteExtent("skinned", 0xFFFFFFFFu, skMeshKey, 1.0f);
                    continue;
                }
                if (drawRangeGuardOn()) {
                    g_drgChecked.fetch_add(1, std::memory_order_relaxed);
                    uint64_t ibCap = 0; bool ibJudge = false; bool haveIb;
                    if (cr && cr->rgValid && cr->ibuf == dc.indexBuffer && cr->ibGen == chgGen) {
                        haveIb = cr->rgHave; ibCap = cr->rgCap; ibJudge = cr->rgJudge; ssbChgRgHit++;   // [SSB-CHG]
                    } else {
                        haveIb = _resources.getBufferRange(dc.indexBuffer, ibCap, ibJudge);
                        if (cr) {
                            chgIbKey(cr, dc.indexBuffer, chgGen);
                            cr->rgHave = haveIb; cr->rgCap = ibCap; cr->rgJudge = ibJudge; cr->rgValid = true;
                        }
                    }
                    if (!haveIb) g_drgNullIB.fetch_add(1, std::memory_order_relaxed);
                    if (!ibJudge) g_drgUnjudged.fetch_add(1, std::memory_order_relaxed);
                    const uint32_t elemSize = dc.index32 ? 4u : 2u;
                    const uint64_t iEnd = (uint64_t)(dc.firstIndex + dc.indexCount) * elemSize;
                    if (ibJudge && iEnd > ibCap) {
                        g_drgSkippedRange.fetch_add(1, std::memory_order_relaxed);
                        if (drgLogOnce(skMeshKey)) {
                            g_drgLogged.fetch_add(1, std::memory_order_relaxed);
                            std::fprintf(stderr,
                                "[DRAWRANGE] kind=range lane=skinned lid=4294967295 mesh=%016llx alloc=[ib=%llu j=1]"
                                " draw=[fi=%u ic=%u elem=%u]\n",
                                (unsigned long long)skMeshKey, (unsigned long long)ibCap,
                                (unsigned)dc.firstIndex, (unsigned)dc.indexCount, (unsigned)elemSize);
                            std::fflush(stderr);
                        }
                        continue;
                    }
                }
            }

            SkinnedDrawBatch batch;
            batch.vertexBuffer = dc.vertexBuffer;
            batch.indexBuffer = dc.indexBuffer;
            batch.material = dc.material;
            // Adjust firstIndex for atlas IB offset (same strategy as opaque sortAndBatch)
            bool chgIbA = false; uint32_t chgIbO = 0;
            if (cr && cr->ibValid && cr->ibuf == dc.indexBuffer && cr->ibGen == chgGen) {
                chgIbA = cr->ibAtlas; chgIbO = cr->ibAtlasOff; ssbChgIbHit++;   // [SSB-CHG] cached value, same handle + gen
            } else {
            if (skLastKeyOn && skLkIbufValid && dc.indexBuffer == skLkIbuf) {   // [SKLASTKEY]
                skLkHitBuf++;
            } else {
                auto* sib = _resources.getBuffer(dc.indexBuffer);
                skLkIbufAtlas = (sib && sib->isAtlasSuballoc);
                skLkIbufOff   = skLkIbufAtlas ? static_cast<uint32_t>(sib->atlasOffset) : 0u;
                skLkIbuf = dc.indexBuffer; skLkIbufValid = true;
            }
            chgIbA = skLkIbufAtlas; chgIbO = skLkIbufOff;
            if (cr) { chgIbKey(cr, dc.indexBuffer, chgGen); cr->ibAtlas = chgIbA; cr->ibAtlasOff = chgIbO; cr->ibValid = true; }
            }
            if (chgIbA) {
                uint32_t elemSize = dc.index32 ? 4 : 2;
                batch.firstIndex = dc.firstIndex + chgIbO / elemSize;
            } else {
                batch.firstIndex = dc.firstIndex;
            }
            batch.indexCount = dc.indexCount;
            batch.vertexOffset = static_cast<int32_t>(dc.firstVertex);
            batch.firstInstance = transformIdx;
            batch.jointOffset = jointOffset;
            batch.feedIndex = static_cast<uint32_t>(idx);
            batch.tx = dc.modelMatrix[12]; batch.ty = dc.modelMatrix[13]; batch.tz = dc.modelMatrix[14];   // [GDIST-XLATE]
            batch.index32 = dc.index32;
            /* [SKMERGE] head-island: the flag rides the SDC's dead vertexCount field
             * (draw_builder assemble sets it from SkinInputRec.headClass = MESH
             * numJoints==70; dc.jointCount is the AVATAR palette size — wrong key,
             * the first island build tagged nothing). */
            batch.headClass = (dc.vertexCount != 0);
            batch.xmatNotReady = xmatNotReady;
            batch.xmatOverflow = xmatOverflow;
            outBatches.push_back(batch);
        }
        if (chg) {   // [SSB-CHG] every row of [chgBase, end) was stored or verified this pass: that is shadow f's range now
            _ssbChgLo[chgF] = chgBase; _ssbChgHi[chgF] = _transformCount;
            if (chgLinks && !chgKeyMiss) {
                ssbChgReplay++;
            } else {   // fill: re-record the link keys and relink (first earlier draw per palette ptr / material)
                ssbChgFill++;
                if (chgLinks && !ssbChgFirstFail) ssbChgFirstFail = 4;
                const size_t n = drawList.size();
                _ssbChgRec.resize(n);
                std::unordered_map<const float*, uint32_t> firstPal;
                std::unordered_map<uint64_t, uint32_t> firstMat;
                firstPal.reserve(n); firstMat.reserve(n);
                for (size_t i = 0; i < n; ++i) {
                    const auto& d = drawList[i];
                    SsbChgDrawRec& r = _ssbChgRec[i];
                    r.pal = d.jointMatrices; r.jc = d.jointCount; r.mat = d.material;
                    r.palRep = r.matRep = UINT32_MAX;
                    if (d.jointMatrices && d.jointCount > 0) {
                        const auto e = firstPal.emplace(d.jointMatrices, static_cast<uint32_t>(i));
                        if (!e.second && drawList[e.first->second].jointCount >= d.jointCount) r.palRep = e.first->second;
                    }
                    const auto m = firstMat.emplace(static_cast<uint64_t>(d.material), static_cast<uint32_t>(i));
                    if (!m.second) r.matRep = m.first->second;
                }
                _ssbChgUPal = static_cast<uint32_t>(firstPal.size());
                _ssbChgUMat = static_cast<uint32_t>(firstMat.size());
                _ssbChgLinksOk = true;
            }
        }
    };

    // Opaque skinned draws
    // [SSB-MEMO] shrink guard: rows are exact only while _invBindResident never loses an entry.
    if (_invBindResident.size() < _ssbIbMapSize) {
        for (auto& rows : _ssbIbRows) std::fill(rows.begin(), rows.end(), SsbIbRow{});
        ssbDropCum++;
    }
    processList(_skinnedOpaqueDrawList, _skinnedOpaqueBatches, &_skinnedOpaqueDrawHashes, /*xmatFill=*/true);

    // Transparent skinned draws — sort back-to-front by distance from camera.
    // 2026-07-03 BLINK FIX (threading-hazards memo, defensive-hardening item):
    // every part of one avatar shares modelMatrix[12..14] EXACTLY (mm = the
    // avatar rootM44) ⇒ equal sort keys for the whole avatar's alpha stack.
    // std::sort is UNSTABLE and the engine self-build feeds in snapshot order,
    // so the intra-avatar layer order flipped frame-to-frame → alpha layers
    // alternately over/under-drew → yeuph's per-frame "complementary sets"
    // blinking (still-camera-proof; membership probes all stable).
    // stable_sort + a deterministic (vb,firstIndex) tiebreak pins the order.
    if (_cameraSet && _skinnedTransparentDrawList.size() > 1) {
        const float cx = _frameCamera.position[0];
        const float cy = _frameCamera.position[1];
        const float cz = _frameCamera.position[2];
        std::stable_sort(_skinnedTransparentDrawList.begin(), _skinnedTransparentDrawList.end(),
            [this, cx, cy, cz](const SkinnedDrawCommand& a, const SkinnedDrawCommand& b) {
                // Extract translation from model matrix column 3 (indices 12,13,14)
                float dx = a.modelMatrix[12] - cx, dy = a.modelMatrix[13] - cy, dz = a.modelMatrix[14] - cz;
                float distA = dx*dx + dy*dy + dz*dz;
                dx = b.modelMatrix[12] - cx; dy = b.modelMatrix[13] - cy; dz = b.modelMatrix[14] - cz;
                float distB = dx*dx + dy*dy + dz*dz;
                if (distA != distB) return distA > distB;  // farthest first for alpha
                // Equal distance (same avatar's parts): deterministic content tiebreak
                // so the layer stack is IDENTICAL every frame regardless of feed order.
                if (a.vertexBuffer != b.vertexBuffer) return a.vertexBuffer < b.vertexBuffer;
                if (a.firstIndex != b.firstIndex) return a.firstIndex < b.firstIndex;
                // Same mesh range, two avatars at identical distance: palette ptr is
                // per-avatar-stable — the final deterministic discriminator.
                const auto key = [this](const float* ptr) {
                    if (!_bodyFrameJob) return ptr;
                    auto it = _bodyFrameJob->jointIdentity.find(ptr);
                    return it == _bodyFrameJob->jointIdentity.end() ? ptr : it->second;
                };
                return (uintptr_t)key(a.jointMatrices) < (uintptr_t)key(b.jointMatrices);
            });
    }
    processList(_skinnedTransparentDrawList, _skinnedTransparentBatches, &_skinnedTransparentDrawHashes, /*xmatFill=*/false);
    _ssbIbMapSize = _invBindResident.size();   // [SSB-MEMO] the shrink guard's reference (rows are filled only above)
    _shadowFeedSkinnedBatches.clear();
    _shadowFeedCapacityOK=false;
    if (_shadowDirty) {
        if (const auto* source=shadowSourceForPreparation()) {
            const size_t sourceCount=source->skinnedDraws.size()+source->staticDraws.size()
                +source->alphaDraws.size()+source->terrainDraws.size();
            _shadowFeedCapacityOK=sourceCount<=MAX_TRANSFORMS-_transformCount;
            if (!_shadowFeedCapacityOK && _frameCount.load(std::memory_order_relaxed)%120==0)
                std::fprintf(stderr,"[SHADOW-A1] capacity REFUSE main=%u source=%zu max=%u\n",
                             _transformCount,sourceCount,MAX_TRANSFORMS);
            if (_shadowFeedCapacityOK)
                processList(source->skinnedDraws,_shadowFeedSkinnedBatches,nullptr,/*xmatFill=*/false);
            for (auto& batch:_shadowFeedSkinnedBatches) batch.material=INVALID_MATERIAL;
        }
    }
    _skinCombined.finishPlan();

    if (identityMemoOn) {
        static uint64_t hits=0, misses=0, compares=0, mismatches=0, injections=0;
        hits += jointIdentityMemo.hits + inverseBindIdentityMemo.hits;
        misses += jointIdentityMemo.misses + inverseBindIdentityMemo.misses;
        compares += jointIdentityMemo.compares + inverseBindIdentityMemo.compares;
        mismatches += jointIdentityMemo.mismatches + inverseBindIdentityMemo.mismatches;
        injections += jointIdentityMemo.injections + inverseBindIdentityMemo.injections;
        // [TELPHASE R5b] site 63, P=120 (was residue 0).
        if (telphase::due(120, 63, _frameCount.load(std::memory_order_relaxed)))
            std::printf("[SKIN-IDENTITY-MEMO] on=1 hits=%llu misses=%llu cmp=%llu mism=%llu injections=%llu\n",
                        (unsigned long long)hits, (unsigned long long)misses, (unsigned long long)compares,
                        (unsigned long long)mismatches, (unsigned long long)injections);
    }

    // [INVBIND-IMMUT] — the INC-1 invariant test (2026-07-31), DEFAULT-ON.
    // Re-hash ONE resident invBind buffer per 240 frames, round-robin, and compare to
    // the fingerprint taken at first sight. Any mutation, free-and-rewrite, or ABA
    // pointer recycle of a peMeshInvBindRef buffer fires it — which is exactly the
    // hazard INC-1 makes load-bearing (the engine now reads that buffer directly
    // instead of a job-local copy). Cost: ~10 KB hashed per 240 frames.
    // NOT a rate measurement: the expected value is "never fires". If it does, the
    // never-freed/never-rewritten premise is dead and INC-1 must be reverted with
    // OPENGIRL_MATREUSE_INVBIND=0 pending a real fix.
    // [TELPHASE R5b] site 64, P=240 (was residue 0). COUPLED: the ok-print below is
    // nested at P=1200 and MUST carry the SAME id -- 240 divides 1200, so
    // ((13*64+7) mod 1200) mod 240 == (13*64+7) mod 240 == 119 and the inner gate keeps
    // firing on exactly 1 of every 5 outer firings. A different id there = silent forever.
    if (_invBindImmutOn && !_invBindImmut.empty() &&
        telphase::due(240, 64, _frameCount.load(std::memory_order_relaxed))) {
        const size_t idx = _invBindImmutCursor % _invBindImmut.size();
        _invBindImmutCursor++;
        const InvBindImmutEntry& w = _invBindImmut[idx];
        const uint64_t now = fnv1a64Floats(w.ptr, static_cast<size_t>(w.joints) * 16);
        _invBindImmutChecks++;
        const unsigned long long fr = _frameCount.load(std::memory_order_relaxed);
        if (now != w.hash) {
            _invBindImmutMism++;
            fprintf(stdout, "[INVBIND-IMMUT] !!!! MUTATED frame=%llu idx=%zu/%zu ptr=%p joints=%u "
                            "expected=%016llx got=%016llx checks=%u mism=%u -- the immutable/never-freed "
                            "invBind premise INC-1 relies on is BROKEN. Revert with OPENGIRL_MATREUSE_INVBIND=0.\n",
                    fr, idx, _invBindImmut.size(), (const void*)w.ptr, w.joints,
                    (unsigned long long)w.hash, (unsigned long long)now,
                    _invBindImmutChecks, _invBindImmutMism);
            fprintf(stderr, "[INVBIND-IMMUT] !!!! MUTATED frame=%llu ptr=%p expected=%016llx got=%016llx "
                            "(see stdout; revert OPENGIRL_MATREUSE_INVBIND=0)\n",
                    fr, (const void*)w.ptr, (unsigned long long)w.hash, (unsigned long long)now);
            fflush(stdout); fflush(stderr);
        } else if (telphase::due(1200, 64, fr)) {   // [TELPHASE R5b] site 64 -- SAME id as the P=240 outer gate.
            fprintf(stdout, "[INVBIND-IMMUT] frame=%llu entries=%zu checks=%u mism=%u ok\n",
                    fr, _invBindImmut.size(), _invBindImmutChecks, _invBindImmutMism);
            fflush(stdout);
        }
    }

    // OPENGIRL_PAL_SPARSE_ORACLE: shadow A/B result. diffN counts drawn palettes
    // whose staging[_currentFrame] slot != CPU-heap bytes (validates the full INV:
    // convergence + correct offset + partial-range). MUST be 0 (trivially 0 in S2
    // where ranges are always full; the real guard the moment S3 emits subsets).
    if (_palSparseOracle && usePersistent) {
        fprintf(stdout, "[PALSPARSE-ORACLE] frame=%llu fif=%u drawnPals=%zu diffN=%u\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), _currentFrame,
                processedThisFrame.size(), _palOracleDiffN);
        fflush(stdout);
    }

    // S1a gather oracle: cumulative driftN/maxAbsDiff (both 0 = engine transpose is
    // byte-identical to the Haskell writePaletteRestOnly bake). The heap-written set
    // is per-frame (populated by the push's updateRange ground-truth writes) — clear
    // it here after the fill loop has consumed it.
    if (_palGatherOracle) {
        // [TELPHASE R5b] site 65, P=240 (was residue 0).
        if (telphase::due(240, 65, _frameCount.load(std::memory_order_relaxed))) {
            fprintf(stdout, "[PALGATHER-ORACLE] frame=%llu driftN=%u maxAbsDiff=%.6f heapWritten=%zu gatherSlots=%zu\n",
                    static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), _palGatherOracleDiffN,
                    _palGatherOracleMaxDiff, _palHeapWrittenThisFrame.size(), _palGatherSrc.size());
            fflush(stdout);
        }
        _palHeapWrittenThisFrame.clear();
    }

    // Persistent pool: high-water joint count (session-cumulative). Gates the
    // cache-hit-frame OFFSET-array carry; the invBind DATA carry is gone (one
    // shared pool = one layout for every frame by construction).
    _invBindCountLast = _invBindPoolUsed;
    /* [CHG5 lane M 10-07] perf.csv ladSsboN: the unique palettes this frame's joint-SSBO update handled */
    g_ladJointsUsedFrame.store((uint32_t)(usePersistent ? processedThisFrame.size() : seenPalettes.size()), std::memory_order_relaxed);

    // [SkinConsume] consumed-set overlap probe (2026-07-03 blinking diag,
    // OPENGIRL_SKINOWN_DIAG-gated): the mesh-draw key set ACTUALLY submitted
    // this frame vs the previous — the eyes-level membership, downstream of
    // build/commit/sync. Paired with the build-side ovl= in [SKINOWN-DIAG]:
    // build-ovl≈1.0 + consume-ovl≈0 localizes the disjoint-alternation to
    // commit→consume; consume-ovl≈1.0 pushes it below submission (palette/
    // GPU content) where membership can't explain the blink.
    {
        static int sConsDiag = -1;
        if (sConsDiag == -1) { const char* e = og_getenv("OPENGIRL_SKINOWN_DIAG"); sConsDiag = (e && *e) ? 1 : 0; }
        if (sConsDiag) {
            static std::unordered_set<uint64_t> sConsPrev, sConsCur;
            sConsCur.clear();
            auto foldList = [&](const std::vector<SkinnedDrawCommand>& l) {
                for (const auto& d : l) {
                    uint64_t key = (uint64_t)d.vertexBuffer;
                    key ^= ((uint64_t)d.firstIndex << 20) ^ (uint64_t)d.indexCount
                           ^ ((uint64_t)d.firstVertex << 40);
                    sConsCur.insert(key);
                }
            };
            foldList(_skinnedOpaqueDrawList);
            foldList(_skinnedTransparentDrawList);
            uint32_t consOvl = 0;
            for (uint64_t k : sConsCur) if (sConsPrev.count(k)) consOvl++;
            static int sConsF = 0;
            if ((++sConsF % 30) == 0) {
                fprintf(stdout, "[SkinConsume] f=%llu fif=%d cur=%zu prev=%zu ovl=%u\n",
                        static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), _currentFrame,
                        sConsCur.size(), sConsPrev.size(), consOvl);
                /* [SkinDup] duplicate-key autopsy (2026-07-03): draws≈2×keys — every
                 * submitted skinned range appears TWICE. Print the first 3 duplicate
                 * PAIRS (both copies' palette ptr / count / material / layer / pos) —
                 * different jointMatrices per copy = a stale second record (the blink:
                 * unstable same-depth sort alternates the winner); identical = pure
                 * double-submit. */
                {
                    std::unordered_map<uint64_t, const SkinnedDrawCommand*> firstSeen;
                    int printed = 0;
                    auto scan = [&](const std::vector<SkinnedDrawCommand>& l, const char* ln) {
                        for (const auto& d : l) {
                            uint64_t key = (uint64_t)d.vertexBuffer;
                            key ^= ((uint64_t)d.firstIndex << 20) ^ (uint64_t)d.indexCount
                                   ^ ((uint64_t)d.firstVertex << 40);
                            auto it = firstSeen.find(key);
                            if (it == firstSeen.end()) { firstSeen.emplace(key, &d); continue; }
                            if (printed < 3) {
                                const SkinnedDrawCommand* a = it->second;
                                fprintf(stdout,
                                    "[SkinDup] %s key=%llx A(jm=%p jc=%u mat=%llu lay=%d pos=%.1f,%.1f,%.1f) "
                                    "B(jm=%p jc=%u mat=%llu lay=%d pos=%.1f,%.1f,%.1f)\n",
                                    ln, (unsigned long long)key,
                                    (const void*)a->jointMatrices, a->jointCount,
                                    (unsigned long long)a->material, (int)a->renderLayer,
                                    a->modelMatrix[12], a->modelMatrix[13], a->modelMatrix[14],
                                    (const void*)d.jointMatrices, d.jointCount,
                                    (unsigned long long)d.material, (int)d.renderLayer,
                                    d.modelMatrix[12], d.modelMatrix[13], d.modelMatrix[14]);
                                printed++;
                            }
                        }
                    };
                    scan(_skinnedOpaqueDrawList, "op");
                    scan(_skinnedTransparentDrawList, "tr");
                    fprintf(stdout, "[SkinDup] totalDraws=%zu uniqueKeys=%zu\n",
                            _skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size(),
                            firstSeen.size());
                }
                fflush(stdout);
            }
            sConsPrev.swap(sConsCur);
        }
    }

    /* [PALFEED] DOOR-2 print. Window semantics, NOT cumulative: a burst of rest
     * fills inside a big session total is exactly what a cumulative counter
     * hides. `ever=` preserves "did it ever happen", so a single frame of the
     * defect in an hour is still visible after the window clears. Printed every
     * 60 frames plus IMMEDIATELY on any frame where an offending class is
     * non-zero, so the owner's live log timestamps the T-pose rather than
     * averaging it away. `draws` proves the site executed -- read it first. */
    {
        static uint32_t sWinFrames = 0;
        static uint32_t sWinDraws = 0, sWinNull = 0, sWinCold = 0, sWinGather = 0,
                        sWinHeap = 0, sWinFed = 0, sWinHeld = 0, sWinFifStale = 0,
                        sWinHeapDark = 0;
        static uint32_t sEverNull = 0, sEverHeap = 0, sEverFifStale = 0, sEverHeapDark = 0;
        static uint64_t sLastHitPrint = 0;
        sWinFrames++;
        sWinDraws += pfDraws;   sWinNull += pfNullPal;  sWinCold += pfColdFill;
        sWinGather += pfGatherFill; sWinHeap += pfHeapFill; sWinFed += pfFedSkip;
        sWinHeld += pfHeldPal; sWinFifStale += pfFifStale; sWinHeapDark += pfHeapDark;
        sEverNull += pfNullPal; sEverHeap += pfHeapFill; sEverFifStale += pfFifStale;
        sEverHeapDark += pfHeapDark;
        const uint64_t fnowP = _frameCount.load(std::memory_order_relaxed);
        // A persistent defect must not drown the log it is meant to timestamp:
        // an offending frame prints immediately, then at most once per 30 frames
        // until it clears. The window totals keep accumulating either way, so no
        // offence is lost, only the duplicate lines announcing it.
        /* heapDark joins the immediate-print trigger (it is the same defect event,
         * merely one the gather-lane guard was dropping) but NOT the `HIT` tag or
         * the `ever(null/heap/fifStale)` triple -- those two strings are the
         * witnessed 08-06 baseline oracle and must stay byte-comparable. heapDark
         * carries its own ` DARK` tag and its own ever counter. */
        const bool offending = (pfNullPal | pfHeapFill | pfFifStale | pfHeapDark) != 0
                               && (sLastHitPrint == 0 || fnowP - sLastHitPrint >= 30);
        if (offending || sWinFrames >= 60) {
            if (offending) sLastHitPrint = fnowP;
            char pidBuf[64]; pidBuf[0] = '\0';
            if (pfOffenderN > 0) {
                int n = snprintf(pidBuf, sizeof(pidBuf), " pids=[");
                for (uint32_t i = 0; i < pfOffenderN && n < (int)sizeof(pidBuf) - 8; ++i)
                    n += snprintf(pidBuf + n, sizeof(pidBuf) - n, "%s%u",
                                  i ? "," : "", pfOffenderPid[i]);
                snprintf(pidBuf + n, sizeof(pidBuf) - n, "]");
            }
            fprintf(stdout,
                "[PALFEED] f=%llu win=%uf draws=%u nullPal=%u coldFill=%u gatherFill=%u"
                " heapFill=%u fedSkip=%u fifStale=%u heldPal=%u"
                " ever(null/heap/fifStale)=%u/%u/%u gatherLane=%d"
                " heapDark=%u everDark=%u%s%s%s\n",
                static_cast<unsigned long long>(fnowP),
                sWinFrames, sWinDraws, sWinNull, sWinCold, sWinGather,
                sWinHeap, sWinFed, sWinFifStale, sWinHeld,
                sEverNull, sEverHeap, sEverFifStale,
                pfGatherLaneLive ? 1 : 0,
                sWinHeapDark, sEverHeapDark,
                /* Label off the WINDOW totals, not off this frame's rate-limit
                 * decision: a rate-limited offence that happens to land on the
                 * 60-frame boundary print would otherwise show its counts with no
                 * HIT beside them, and the tag is what the owner greps for. */
                (sWinNull | sWinHeap | sWinFifStale) ? " HIT" : "",
                sWinHeapDark ? " DARK" : "", pidBuf);
            fflush(stdout);
            sWinFrames = 0; sWinDraws = 0; sWinNull = 0; sWinCold = 0;
            sWinGather = 0; sWinHeap = 0; sWinFed = 0; sWinHeld = 0; sWinFifStale = 0;
            sWinHeapDark = 0;
        }
    }

    /* [INVBIND] DOOR-4 print. Same window discipline as [PALFEED]: 60-frame
     * windows (a burst must not average away inside a session total), an `ever=`
     * latch so one offending frame in an hour survives the window clear, an
     * immediate print on any offending frame rate-limited to once per 30 frames,
     * and up to 6 offending mesh hashes named. `draws` is the heartbeat: it is
     * incremented before every branch at the resolve site, so a line reading
     * draws=0 says the instrument did not run, and a line reading draws>0 with
     * sentBig=0 is a real negative. `sentOne` is the by-design baked population
     * (1-joint eye/lash + legacy scene-graph draws) and is expected non-zero --
     * it is printed so sentBig is never a bare zero with no live neighbour. */
    {
        static uint32_t sIbFrames = 0;
        static uint32_t sIbDraws = 0, sIbSentBig = 0, sIbSentOne = 0, sIbResident = 0,
                        sIbAppend = 0, sIbOvf = 0, sIbSplitOff = 0;
        static uint32_t sIbEverBig = 0, sIbEverOvf = 0;
        static uint64_t sIbLastHit = 0;
        sIbFrames++;
        sIbDraws += ibDraws;       sIbSentBig += ibSentBig;   sIbSentOne += ibSentOne;
        sIbResident += ibResident; sIbAppend += ibAppend;     sIbOvf += ibOvf;
        sIbSplitOff += ibSplitOff;
        sIbEverBig += ibSentBig;   sIbEverOvf += ibOvf;
        const uint64_t fnowI = _frameCount.load(std::memory_order_relaxed);
        const bool ibOffending = (ibSentBig | ibOvf) != 0
                                 && (sIbLastHit == 0 || fnowI - sIbLastHit >= 30);
        if (ibOffending || sIbFrames >= 60) {
            if (ibOffending) sIbLastHit = fnowI;
            char ibBuf[80]; ibBuf[0] = '\0';
            if (ibOffenderN > 0) {
                int n = snprintf(ibBuf, sizeof(ibBuf), " meshes=[");
                for (uint32_t i = 0; i < ibOffenderN && n < (int)sizeof(ibBuf) - 12; ++i)
                    n += snprintf(ibBuf + n, sizeof(ibBuf) - n, "%s%08x",
                                  i ? "," : "", ibOffenderMesh[i]);
                snprintf(ibBuf + n, sizeof(ibBuf) - n, "]");
            }
            fprintf(stdout,
                "[INVBIND] f=%llu win=%uf draws=%u sentBig=%u sentOne=%u resident=%u"
                " append=%u ovf=%u splitOff=%u ever(sentBig/ovf)=%u/%u"
                " pool=%u/%u%s%s\n",
                static_cast<unsigned long long>(fnowI),
                sIbFrames, sIbDraws, sIbSentBig, sIbSentOne, sIbResident,
                sIbAppend, sIbOvf, sIbSplitOff, sIbEverBig, sIbEverOvf,
                _invBindPoolUsed, _resources.invBindCapacity(),
                (sIbSentBig | sIbOvf) ? " IBHIT" : "", ibBuf);
            fflush(stdout);
            sIbFrames = 0; sIbDraws = 0; sIbSentBig = 0; sIbSentOne = 0;
            sIbResident = 0; sIbAppend = 0; sIbOvf = 0; sIbSplitOff = 0;
        }
    }

    // [SkinFlap] split-oscillation triage probe (2026-06-12): print ONLY when the
    // per-frame skinned tuple CHANGES — a stable scene is silent; the observed
    // every-other-frame broken/correct alternation prints its A/B pair in
    // alternation with FIF parity attached, fingerprinting WHICH quantity flaps.
    {
        static size_t   sPrevDraws = SIZE_MAX;
        static uint32_t sPrevJoints = UINT32_MAX, sPrevInvBind = UINT32_MAX,
                        sPrevTransforms = UINT32_MAX, sPrevSkips = UINT32_MAX;
        size_t drawsNow = _skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size();
        if (drawsNow != sPrevDraws || _jointCount != sPrevJoints
            || _invBindPoolUsed != sPrevInvBind || _transformCount != sPrevTransforms
            || jointPoolSkips != sPrevSkips) {
            fprintf(stdout,
                "[SkinFlap] f=%llu fif=%d draws=%zu joints=%u invBind=%u (ovfSkip=%u) transforms=%u skips=%u"
                " sceneOn=%d pidOk=%u pidDead=%u pidZero=%u palMgr=%u\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), _currentFrame, drawsNow,
                _jointCount, _invBindPoolUsed, invBindPoolSkips, _transformCount, jointPoolSkips,
                _bodySceneGraphActive ? 1 : 0,
                _bodySceneCommitPidOk, _bodySceneCommitPidDead,
                _bodySceneCommitPidZero, _bodyPaletteCount);
            fflush(stdout);
            sPrevDraws = drawsNow; sPrevJoints = _jointCount; sPrevInvBind = _invBindPoolUsed;
            sPrevTransforms = _transformCount; sPrevSkips = jointPoolSkips;
        }
    }

    // [JointSkip] ungated missing-head telemetry: report how many skinned draws the
    // joint-pool overflow (`continue`) + transform-pool overflow (`break`) dropped
    // this frame, and the high-water joint usage so the headroom is visible. Every
    // 120 frames. opaque+transparent list sizes give the denominator (total skinned
    // draws this frame). If skips>0 the dropped draws are the LAST-processed ones =
    // the transparent heads/eyelashes → vanished faces. If skips==0 while heads are
    // missing, the engine is NOT the cause (look at the Haskell [HeadDiag] log).
    // [TELPHASE R5b] site 66, P=120 (was residue 0).
    if (telphase::due(120, 66, _frameCount.load(std::memory_order_relaxed))) {
        size_t totalSkinned = _skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size();
        // [JointSkip] empty-index batch count: a face submesh whose index range collapses to 0
        // is batched as a zero-index draw (submitted but renders nothing -> the "hole"). Opaque
        // skinned goes through the INDIRECT path, so this is the only place that catches it.
        uint32_t emptyBatchOp = 0, emptyBatchTr = 0;
        for (const auto& b : _skinnedOpaqueBatches)      if (b.indexCount == 0) emptyBatchOp++;
        for (const auto& b : _skinnedTransparentBatches) if (b.indexCount == 0) emptyBatchTr++;
        /* [INVBIND-WARN] (2026-07-31) LEADING indicator, not a ledger line. Measured
         * high-water across four arms: churn1 (dense club + 4 TPs) peaked 1,338,621 of
         * 2,097,152 = 64%, i.e. only 1.57x headroom — and scaling that ~80av peak to the
         * 100-avatar endgame target lands ~1.67M = ~1.25x. This pool is the one whose own
         * comment records 512k overflowing EVERY FRAME and rendering sim-scale masses at
         * TestVenue, so the failure mode is visible-and-wrong rather than a crash. A warning shot
         * before the endgame test season is worth one compare on a value already read.
         * Latched per threshold so a sustained crowd cannot spam the log; the latches never
         * re-arm within a run, so the FIRST crossing is what gets reported. NB this is the
         * opposite verdict to MAX_TRANSFORMS on the same afternoon (72x headroom, cut 8x) —
         * same surface presentation, and only the measurement separated them. */
        {
            const uint32_t ibCap = _resources.invBindCapacity();
            if (ibCap > 0) {
                static bool s_ib80 = false, s_ib90 = false;
                const double pct = 100.0 * (double)_invBindPoolUsed / (double)ibCap;
                if (!s_ib90 && pct >= 90.0) {
                    s_ib90 = true;
                    fprintf(stdout, "[INVBIND-WARN] invBindUsed %u/%u = %.1f%% — CROSSED 90%%. "
                            "Overflow renders sim-scale masses (TestVenue class), it does not crash. "
                            "Raise invBind capacity before the next dense arm.\n",
                            _invBindPoolUsed, ibCap, pct);
                    fflush(stdout);
                } else if (!s_ib80 && pct >= 80.0) {
                    s_ib80 = true;
                    fprintf(stdout, "[INVBIND-WARN] invBindUsed %u/%u = %.1f%% — crossed 80%%. "
                            "Measured 2026-07-31 headroom was 1.57x at 80av; this is the "
                            "endgame-readiness tripwire.\n",
                            _invBindPoolUsed, ibCap, pct);
                    fflush(stdout);
                }
            }
        }
        fprintf(stdout,
            "[JointSkip] frame=%llu skinnedDraws=%zu jointPoolSkips=%u transformSkips=%u "
            "invBindSkips=%u invBindUsed=%u/%u "
            "palSparse=%d jointPalSkips=%u palPoolUsed=%u/%u palResident=%zu palDemoted=%d "
            "recvOp=%zu recvTr=%zu batchedOp=%zu batchedTr=%zu emptyBatchOp=%u emptyBatchTr=%u "
            "jointsUsed=%u/%u transformsUsed=%u/%u\n",
            static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), totalSkinned,
            jointPoolSkips, transformSkips,
            invBindPoolSkips, _invBindPoolUsed, _resources.invBindCapacity(),
            usePersistent ? 1 : 0, jointPalSkips, _palPoolUsed, _resources.jointCapacity(),
            _palResident.size(), _palSparseDisabled ? 1 : 0,
            _skinnedOpaqueDrawList.size(), _skinnedTransparentDrawList.size(),
            _skinnedOpaqueBatches.size(), _skinnedTransparentBatches.size(),
            emptyBatchOp, emptyBatchTr,
            /* live mode-sized cap, NOT the struct constant — the constant masked
               the 128k split-sized pool while legacy ran (2026-06-12 blink bug) */
            _jointCount, _resources.jointCapacity(), _transformCount, MAX_TRANSFORMS);
        fflush(stdout);
    }

    // [SKDRAW-STAGE0 attr] batch span end / group+shadow span begin
    const auto sk0AttrT1 = std::chrono::steady_clock::now();
    _sk0Attr.batchMs = std::chrono::duration<float, std::milli>(sk0AttrT1 - sk0AttrT0).count();

    // ── [SKMERGE] Lane C: sort-then-collapse the OPAQUE-skinned batches ──────────
    // The retained skinned draws arrive in scene/feed order (avatar-by-avatar), so
    // identical mesh-asset instances worn across the crowd — which share ONE VB/IB
    // BufferHandle, because vbCache is keyed by the source mesh ptr, so N avatars in
    // the same mesh body get the SAME handle+atlasOffset — are SCATTERED. buildIndirect-
    // Groups only coalesces ADJACENT same-state batches, so today groups≈N and every
    // draw pays its own vb/ib/material bind. A total-order sort by (vb,ib,material)
    // makes shared-asset instances ADJACENT ⇒ buildIndirectGroups collapses each run
    // into ONE group = one vb+ib+material bind + K indirect sub-commands, each keeping
    // its own firstInstance ⇒ gl_InstanceIndex→jointOffset/transform SSBO resolution is
    // UNTOUCHED by the reorder (pure permutation of independent opaque draws). The GPU
    // still processes N sub-draws (same triangles/fill), but the interleaved bind/state
    // changes drop from ~N to ~groups — the front-end/submission cost the settled-crowd
    // gbuffer pass is bound on. Runs BEFORE the shadow-subset derivation below so the
    // shadow groups inherit the ordering for free.
    // OPENGIRL_VBMERGE extends the key across distinct handles that suballocate the same
    // VkBuffer. The 52B atlas alignment is not divisible by the 84B skinned stride, so
    // atlasOffset%84 remains in the vertex bind offset and only atlasOffset/84 is folded
    // into vertexOffset. This preserves the exact byte address without a dedicated atlas.
    //   Transparent list untouched (its back-to-front alpha sort is the blink fix).
    //   firstInstance is unique per draw ⇒ the comparator is a strict total order ⇒
    //   deterministic every frame (no unstable-sort blink).
    const auto sk0SortT0 = std::chrono::steady_clock::now();
    // [SKMERGE-ORACLE] pre-sort snapshot (permutation-invariant): the sort + collapse
    // must not add / drop / mutate any draw. Commutative fold of each batch's identity
    // tuple + total index (triangle) sum + per-material index sums, taken BEFORE the
    // in-place sort. Fires 1/240 + forced first frame; fully skipped otherwise (and when
    // _skMerge is off). Liveness (fired=N) prints so silence is never mistaken for green.
    const uint64_t frameCount = _frameCount.load(std::memory_order_relaxed);
    // [TELPHASE R5b] sites 67 / 68, P=240 (both were residue 0). INDEPENDENT oracles:
    // grpBuildOracleFrame's block reads no pre* state, so different ids are correct.
    // The `|| frameCount == 0` forced-first-frame liveness clause is preserved verbatim
    // -- it costs these two tags exactly ONE extra emission per process (at frame 0,
    // before any bench window), which is the safe direction; never drop a firing.
    const bool skMergeOracleFrame = _skMergeOracle && _skMerge && (telphase::due(240, 67, frameCount) || frameCount == 0);
    const bool grpBuildOracleFrame = _grpBuildNoCopy && (telphase::due(240, 68, frameCount) || frameCount == 0);
    uint64_t preSig = 0, preIdxSum = 0;
    size_t   preDraws = 0;
    std::unordered_map<MaterialHandle, uint64_t> preMatIdx;
    auto skMergeFold = [](const SkinnedDrawBatch& b) -> uint64_t {
        uint64_t h = static_cast<uint64_t>(b.vertexBuffer) * 0x9E3779B97F4A7C15ull;
        h ^= static_cast<uint64_t>(b.indexBuffer) + 0x165667B19E3779F9ull + (h << 6) + (h >> 2);
        h ^= static_cast<uint64_t>(b.material)
           ^ (static_cast<uint64_t>(b.firstIndex) << 1)
           ^ (static_cast<uint64_t>(b.indexCount) << 17)
           ^ (static_cast<uint64_t>(b.firstInstance) << 33)
           ^ (static_cast<uint64_t>(static_cast<uint32_t>(b.vertexOffset)) << 7)
           ^ (b.index32 ? 0xF00Dull : 0ull);
        return h;
    };
    if (skMergeOracleFrame) {
        preDraws = _skinnedOpaqueBatches.size();
        for (const auto& b : _skinnedOpaqueBatches) {
            preSig    += skMergeFold(b);          // commutative — order-independent
            preIdxSum += b.indexCount;
            preMatIdx[b.material] += b.indexCount;
        }
    }
    // [SKMERGE] head-island oracle input: the FEED-order sequence of head-class draws
    // (firstInstance is unique per draw). After the partition+sort, the island's
    // sequence must equal this exactly — the invariant the face-bug fix rests on.
    std::vector<uint32_t> preHeadOrder;
    if (skMergeOracleFrame) {
        for (const auto& b : _skinnedOpaqueBatches)
            if (b.headClass) preHeadOrder.push_back(b.firstInstance);
    }
    auto skBatchKeyLess = [this](const SkinnedDrawBatch& a, const SkinnedDrawBatch& b) {
        auto* avb = _resources.getBuffer(a.vertexBuffer);
        auto* aib = _resources.getBuffer(a.indexBuffer);
        auto* bvb = _resources.getBuffer(b.vertexBuffer);
        auto* bib = _resources.getBuffer(b.indexBuffer);
        const uint32_t aIndexSize = a.index32 ? 4u : 2u;
        const uint32_t bIndexSize = b.index32 ? 4u : 2u;
        const bool aAtlas = _vbMerge && avb && aib && avb->isAtlasSuballoc &&
                            (!aib->isAtlasSuballoc || (aib->atlasOffset % aIndexSize) == 0);
        const bool bAtlas = _vbMerge && bvb && bib && bvb->isAtlasSuballoc &&
                            (!bib->isAtlasSuballoc || (bib->atlasOffset % bIndexSize) == 0);
        if (aAtlas != bAtlas) return aAtlas > bAtlas;
        const uint32_t as=avb?avb->vertexStride():skinnedGpuStride(), bs=bvb?bvb->vertexStride():skinnedGpuStride();
        if(as!=bs)return as<bs;
        if (aAtlas) {
            if (avb->buffer != bvb->buffer)
                return std::less<VkBuffer>{}(avb->buffer, bvb->buffer);
            const uint32_t ar = avb->atlasOffset % avb->vertexStride();
            const uint32_t br = bvb->atlasOffset % bvb->vertexStride();
            if (ar != br) return ar < br;
            if (aib->buffer != bib->buffer)
                return std::less<VkBuffer>{}(aib->buffer, bib->buffer);
        } else {
            if (a.vertexBuffer != b.vertexBuffer) return a.vertexBuffer < b.vertexBuffer;
            if (a.indexBuffer  != b.indexBuffer)  return a.indexBuffer  < b.indexBuffer;
        }
        if (a.material     != b.material)     return a.material     < b.material;
        if (a.index32      != b.index32)      return a.index32      < b.index32;
        if (a.firstIndex   != b.firstIndex)   return a.firstIndex   < b.firstIndex;
        return false;
    };
    auto skBatchLess = [&skBatchKeyLess](const SkinnedDrawBatch& a, const SkinnedDrawBatch& b) {
        if (skBatchKeyLess(a, b)) return true;
        if (skBatchKeyLess(b, a)) return false;
        return a.firstInstance < b.firstInstance;
    };
    auto sortSkinnedBatches = [&skBatchLess](std::vector<SkinnedDrawBatch>& batches) {
        auto headStart = std::stable_partition(
            batches.begin(), batches.end(),
            [](const SkinnedDrawBatch& b) { return !b.headClass; });
        std::sort(batches.begin(), headStart, skBatchLess);
    };

    std::vector<SkinnedDrawBatch> skSortOracleFeed;
    if (skMergeOracleFrame && _skSortIncr) skSortOracleFeed = _skinnedOpaqueBatches;

    bool skSortReconcileOK = true;
    uint32_t skSortNegStaleFeed = UINT32_MAX;   // [SKSORT-PLACE] NEG: feedIndex of the slot left stale this frame
    const char* skSortPath = "off";             // [SKSORT-PLACE] this frame's path: full | skip | placed (off: not this path)
    uint32_t skSortPathChanged = 0;
    _jcdGrpKeyOk = false;
    if (_skMerge && _skSortIncr) {
        const uint32_t n = static_cast<uint32_t>(_skinnedOpaqueBatches.size());
        // [JSSBO-CD] structure keys in ONE cheap pass (no getBuffer: bufferLayoutGen covers the atlas-derived terms of the
        // [SKSORT-PLACE] POD keys below). Same fields + same layout => today's key pass would find every key unchanged and
        // take SKIP, so the fast path skips that per-batch getBuffer pass. Oracle frames ALWAYS run today's decision and
        // let it rule; a fast "reuse" claim that today's decision does not confirm as SKIP is a mismatch. NEG stale-perm
        // FORCES the fast reuse claim on frames whose key really changed (below), so today's decision differs and the
        // oracle must fire. (satdec merge 2026-10-14: master's FNV keyHash reuse == SKSORT-PLACE's SKIP path.)
        const bool jcdKeys = _jcdOn || _jcdCount;
        uint64_t jcdSortKey = 0;
        if (jcdKeys) jcd::structKeys(_skinnedOpaqueBatches, _skinnedOpaqueDrawList.size(), jcdSortKey, _jcdGrpKey);
        // _skSortPrevKeys + _skMergePermutation describe the last frame (false after a SKSORT-PLACE NEG frame).
        const bool skPrevOk = _skSortPrevValid && _skSortPrevKeys.size() == n && _skMergePermutation.size() == n;
        auto jcdSameAt = [&](uint64_t lg) {
            return jcdKeys && _jcdSortValid && jcdSortKey == _jcdSortKey && lg == _jcdSortLayoutGen && skPrevOk;
        };
        // NEG layout-bump (scheduled): a layout change mid-run. Nothing may reuse on this frame; it is a HIT only if the
        // sort or a lane WOULD have reused under the pre-bump generation (the lanes add to _jcdNegWould), else vacuous.
        _jcdNegLayoutArmed = false; _jcdNegWould = false;
        if (_jcdOracle && _jcdNeg && jcd::negForFrame(_jcdNeg, frameCount) == jcd::kNegLayoutBump) {
            _jcdNegPreGen = _resources.bufferLayoutGen();
            _jcdNegWould = jcdSameAt(_jcdNegPreGen);
            _resources.bumpBufferLayoutGen();
            _jcdNegLayoutArmed = true;
            _jcdNegReuseBefore = _jcdCnt.sortFast + _jcdCnt.laneReuse[0] + _jcdCnt.laneReuse[1] + _jcdCnt.laneReuse[2];
            _jcdCnt.negArmed[jcd::kNegLayoutBump]++;
            _jcdCnt.negInjected[jcd::kNegLayoutBump]++;
        }
        const uint64_t jcdLayoutGen = _resources.bufferLayoutGen();
        if (jcdLayoutGen != _jcdLastLayoutGen) { _jcdCnt.layoutBumpsSeen++; _jcdLastLayoutGen = jcdLayoutGen; }
        const bool jcdSame = jcdSameAt(jcdLayoutGen);
        // NEG stale-perm (review HIGH-3): on EVERY frame where the structure or the layout really changed (so the fast
        // path refuses) FORCE the fast "reuse" claim; today's decision, which rules, must disagree. hit = it did;
        // vacuous = today also took SKIP (a change that moves no term of the POD keys).
        const bool jcdNegStalePerm = _jcdOracle && _jcdOn && jcd::stalePermOn(_jcdNeg) && !jcdSame && jcdKeys &&
                                     _jcdSortValid && skPrevOk;
        const bool jcdFast = _jcdOn && (jcdSame || jcdNegStalePerm);
        bool reusePermutation = false;
        if (jcdFast && !_jcdOracle) {
            // SKSORT-PLACE's SKIP without its key pass: _skSortPrevKeys still describe this frame (same keys, same layout).
            reusePermutation = true;
            _jcdCnt.sortFast++;
            _skMergeResortsSkipped++;
            skSortPath = "skip";
        } else {
            // [SKSORT-PLACE] (lane-LB 2026-10-11) POD keys: exactly the fields skBatchKeyLess reads, resolved ONCE per batch, so
            // neither the full sort nor the re-place does buffer lookups inside the comparator. Replaces the FNV key hash: a lane
            // flip (~40 / frame with the rigged class) changed the hash every frame and forced a full std::sort of ~8.4k batches.
            _skSortKeys.resize(n);
            const auto vkKey = [](VkBuffer h) -> uint64_t { return static_cast<uint64_t>(reinterpret_cast<uintptr_t>(h)); };
            uint32_t nonHead = 0;
            for (uint32_t i = 0; i < n; i++) {
                const auto& bt = _skinnedOpaqueBatches[i];
                auto* vb = _resources.getBuffer(bt.vertexBuffer);
                auto* ib = _resources.getBuffer(bt.indexBuffer);
                const uint32_t indexSize = bt.index32 ? 4u : 2u;
                const bool atlas = _vbMerge && vb && ib && vb->isAtlasSuballoc &&
                                   (!ib->isAtlasSuballoc || (ib->atlasOffset % indexSize) == 0);
                SkSortKey& k = _skSortKeys[i];
                k.atlasRank = atlas ? 0u : 1u;
                k.stride = vb ? vb->vertexStride() : skinnedGpuStride();
                if (atlas) { k.a = vkKey(vb->buffer); k.b = vb->atlasOffset % vb->vertexStride(); k.c = vkKey(ib->buffer); }
                else       { k.a = bt.vertexBuffer;   k.b = 0;                                   k.c = bt.indexBuffer; }
                k.material = bt.material; k.index32 = bt.index32 ? 1u : 0u; k.firstIndex = bt.firstIndex;
                k.feedIndex = bt.feedIndex; k.head = bt.headClass ? 1u : 0u;
                if (!bt.headClass) nonHead++;
            }
            // (key, slot) is a TOTAL order and equals skBatchLess here: its last tiebreak, firstInstance, rises with the slot.
            const auto keyLess = [this](uint32_t x, uint32_t y) {
                const SkSortKey& p = _skSortKeys[x];
                const SkSortKey& q = _skSortKeys[y];
                if (p.atlasRank != q.atlasRank) return p.atlasRank < q.atlasRank;
                if (p.stride != q.stride) return p.stride < q.stride;
                if (p.a != q.a) return p.a < q.a;
                if (p.b != q.b) return p.b < q.b;
                if (p.c != q.c) return p.c < q.c;
                if (p.material != q.material) return p.material < q.material;
                if (p.index32 != q.index32) return p.index32 < q.index32;
                if (p.firstIndex != q.firstIndex) return p.firstIndex < q.firstIndex;
                return x < y;
            };
            // Same members as last frame (count, and per slot the same source draw + head class)? Then only changed keys move.
            bool sameMembers = skPrevOk;
            _skSortChanged.clear();
            for (uint32_t i = 0; sameMembers && i < n; i++) {
                const SkSortKey& p = _skSortPrevKeys[i];
                const SkSortKey& q = _skSortKeys[i];
                if (p.feedIndex != q.feedIndex || p.head != q.head) { sameMembers = false; break; }
                if (!q.head && (p.atlasRank != q.atlasRank || p.stride != q.stride || p.a != q.a || p.b != q.b || p.c != q.c ||
                                p.material != q.material || p.index32 != q.index32 || p.firstIndex != q.firstIndex))
                    _skSortChanged.push_back(i);
            }
            if (!sameMembers) {
                // Full sort: non-heads by (key, slot); heads at the tail in feed order (HEAD-ISLAND, below).
                _skMergePermutation.resize(n);
                std::iota(_skMergePermutation.begin(), _skMergePermutation.end(), 0u);
                auto headStart = std::stable_partition(_skMergePermutation.begin(), _skMergePermutation.end(),
                    [this](uint32_t i) { return _skSortKeys[i].head == 0u; });
                std::sort(_skMergePermutation.begin(), headStart, keyLess);
                if (n > 1) _skMergeResorts++;
                skSortPath = "full";
            } else if (_skSortChanged.empty()) {
                reusePermutation = true;
                _skMergeResortsSkipped++;
                skSortPath = "skip";
            } else {
                // Re-place: last frame's non-head order minus the changed slots is still sorted (their keys did not change);
                // sort the changed slots and merge them in. Heads keep their tail positions (feed order, same members).
                skSortPath = "placed";
                skSortPathChanged = static_cast<uint32_t>(_skSortChanged.size());
                _skSortIsChanged.assign(n, 0);
                for (uint32_t i : _skSortChanged) _skSortIsChanged[i] = 1;
                if (_skSortPlaceNegslot && skMergeOracleFrame) {
                    // NEG (oracle frames only): the first changed slot is NOT re-placed; it keeps last frame's position.
                    const uint32_t st = _skSortChanged[0];
                    _skSortIsChanged[st] = 0;
                    _skSortChanged.erase(_skSortChanged.begin());
                    skSortNegStaleFeed = _skSortKeys[st].feedIndex;
                }
                _skSortScratch.clear();
                for (uint32_t p = 0; p < nonHead; p++) {
                    const uint32_t i = _skMergePermutation[p];
                    if (!_skSortIsChanged[i]) _skSortScratch.push_back(i);
                }
                std::sort(_skSortChanged.begin(), _skSortChanged.end(), keyLess);
                size_t x = 0, y = 0, o = 0;
                while (x < _skSortScratch.size() && y < _skSortChanged.size())
                    _skMergePermutation[o++] = keyLess(_skSortChanged[y], _skSortScratch[x]) ? _skSortChanged[y++] : _skSortScratch[x++];
                while (x < _skSortScratch.size()) _skMergePermutation[o++] = _skSortScratch[x++];
                while (y < _skSortChanged.size()) _skMergePermutation[o++] = _skSortChanged[y++];
                _skSortPlaced++;
                _skSortPlacedSlots += _skSortChanged.size();
            }
            _skSortPrevKeys.swap(_skSortKeys);
            _skSortPrevValid = true;
            if (jcdFast) {   // ORACLE: the fast path claimed "reuse"; today's decision rules
                _jcdCnt.oracleChecks++; _jcdCnt.cmpSort++;
                if (jcdNegStalePerm) {
                    _jcdCnt.negArmed[jcd::kNegStalePerm]++; _jcdCnt.negInjected[jcd::kNegStalePerm]++;
                    if (!reusePermutation) _jcdCnt.negHits[jcd::kNegStalePerm]++;
                    else _jcdCnt.negVacuous[jcd::kNegStalePerm]++;
                } else if (!reusePermutation) {
                    jcdNoteMism("sort-reuse", frameCount);
                } else {
                    _jcdCnt.sortFast++;
                }
            } else {
                _jcdCnt.sortFull++;
                if (_jcdCount && jcdSame) _jcdCnt.sortFast++;   // witness: would have been fast (Hs = sortFast / sortFull)
            }
        }
        if (!reusePermutation) {
            // [JSSBO-CD] review MEDIUM-1: the opaque lane templates were built under the old permutation. Never replay them
            // after a full sort OR a re-place (both change the permutation), even if a later frame shows the same key.
            _jcdLane[0].invalidate(); _jcdLane[1].invalidate();
        }
        // [JSSBO-CD] the permutation now belongs to this frame's structure; the opaque lanes may replay
        // only when the sorted order is a reuse (SKIP; their own key + layout + config checks still apply).
        if (jcdKeys) { _jcdSortKey = jcdSortKey; _jcdSortLayoutGen = jcdLayoutGen; _jcdSortValid = true; }
        _jcdGrpKeyOk = jcdKeys && reusePermutation;

        _skMergeGatherBatches.clear();
        _skMergeGatherBatches.reserve(_skinnedOpaqueBatches.size());
        for (uint32_t i : _skMergePermutation)
            _skMergeGatherBatches.push_back(_skinnedOpaqueBatches[i]);
        _skinnedOpaqueBatches.swap(_skMergeGatherBatches);
    } else if (_skMerge && _skinnedOpaqueBatches.size() > 1) {
        // [SKMERGE] HEAD-ISLAND (2026-07-12 face-bug root fix, bisect d15af597 +
        // OPENGIRL_SKMERGE=0 kill-shot): mesh-HEAD-class (70j) draws carry coplanar
        // onion-layer faces whose depth-TIED winner is decided by DRAW ORDER. The
        // feed emits them in stable, correct layer order; sorting by (vb,ib,material)
        // re-decided the winner per-login (material handles are creation-order values
        // ⇒ the login race: face bake vs hair-panel layers swapped). Fix: stable-
        // partition heads to the TAIL in feed order (stable_partition preserves BOTH
        // groups' relative order) and sort ONLY the non-head prefix. Cost: heads
        // (~1-4 draws/avatar) don't cross-avatar-merge — adjacent same-mesh runs in
        // the island still collapse via buildIndirectGroups. Durable next-increment:
        // per-onion-layer depth lift, then this island can be removed. The oracle
        // below gains a headOrder term (island sequence == feed sequence).
        sortSkinnedBatches(_skinnedOpaqueBatches);
        _skMergeResorts++;
    }

    if (skMergeOracleFrame && _skSortIncr) {
        sortSkinnedBatches(skSortOracleFeed);
        // [SKSORT-PLACE] EXACT (before NEGCTL touches anything): the reused / re-placed order must equal the full sort
        // POSITION BY POSITION, firstInstance included, not merely per key group.
        // REFUSE when nothing was sorted (no batch, or no non-head batch): an oracle that sees zero inputs never passes.
        size_t skSortOracleNonHead = 0;
        for (const auto& ob : skSortOracleFeed) if (!ob.headClass) skSortOracleNonHead++;
        const bool skSortRefuse = skSortOracleFeed.empty() || skSortOracleNonHead == 0;
        bool skSortExactOK = !skSortRefuse && skSortOracleFeed.size() == _skinnedOpaqueBatches.size();
        for (size_t q = 0; skSortExactOK && q < skSortOracleFeed.size(); q++) {
            const auto& e = skSortOracleFeed[q];
            const auto& a = _skinnedOpaqueBatches[q];
            skSortExactOK = e.feedIndex == a.feedIndex && e.firstInstance == a.firstInstance &&
                            e.vertexBuffer == a.vertexBuffer && e.indexBuffer == a.indexBuffer &&
                            e.material == a.material && e.firstIndex == a.firstIndex &&
                            e.indexCount == a.indexCount && e.headClass == a.headClass;
        }
        bool skSortNegEffective = false;   // the stale slot sits where the full sort would NOT put it
        if (skSortNegStaleFeed != UINT32_MAX) {
            // NEG-armed frame: !exact counts under the NEG counters only (never as a real defect, even when pe == pa).
            size_t pe = SIZE_MAX, pa = SIZE_MAX;
            for (size_t q = 0; q < skSortOracleFeed.size(); q++) {
                if (skSortOracleFeed[q].feedIndex == skSortNegStaleFeed) pe = q;
                if (q < _skinnedOpaqueBatches.size() && _skinnedOpaqueBatches[q].feedIndex == skSortNegStaleFeed) pa = q;
            }
            skSortNegEffective = pe != pa;
            if (skSortNegEffective) {
                _skSortNegslotInjected++;
                if (!skSortExactOK) _skSortNegslotHits++;
            }
            _skSortPrevValid = false;   // the stale slot must not carry into later frames: next frame fully sorts
        } else if (skSortRefuse) {
            _skSortExactRefused++;
        } else {
            if (!skSortExactOK) _skSortExactMism++;
            if (skSortPathChanged > 0) _skSortExactPlacedChecks++;   // this check tested the merge path itself
        }
        fprintf(stdout, "[SKSORT-PLACE] frame=%llu exact=%s path=%s changed=%u n=%zu nonHead=%zu placedCum=%llu placedSlotsCum=%llu "
                        "resortsCum=%llu skippedCum=%llu exactMismCum=%u exactPlacedChecksCum=%u refusedCum=%u "
                        "neg(stale=%d effective=%d injectedCum=%u hitsCum=%u)\n",
                static_cast<unsigned long long>(frameCount), skSortRefuse ? "REFUSE" : (skSortExactOK ? "1" : "0"),
                skSortPath, skSortPathChanged, _skinnedOpaqueBatches.size(), skSortOracleNonHead,
                static_cast<unsigned long long>(_skSortPlaced), static_cast<unsigned long long>(_skSortPlacedSlots),
                static_cast<unsigned long long>(_skMergeResorts), static_cast<unsigned long long>(_skMergeResortsSkipped),
                _skSortExactMism, _skSortExactPlacedChecks, _skSortExactRefused,
                skSortNegStaleFeed != UINT32_MAX ? 1 : 0, skSortNegEffective ? 1 : 0,
                _skSortNegslotInjected, _skSortNegslotHits);
        bool negctlInjected = _skSortIncrNegctl && !_skinnedOpaqueBatches.empty();
        MaterialHandle negctlMaterial = INVALID_MATERIAL;
        if (negctlInjected) {
            negctlMaterial = _skinnedOpaqueBatches[0].material;
            _skinnedOpaqueBatches[0].material ^= 1ull;
        }
        auto sameBatch = [](const SkinnedDrawBatch& a, const SkinnedDrawBatch& b) {
            return a.vertexBuffer == b.vertexBuffer && a.indexBuffer == b.indexBuffer &&
                   a.material == b.material && a.firstIndex == b.firstIndex &&
                   a.indexCount == b.indexCount && a.vertexOffset == b.vertexOffset &&
                   a.firstInstance == b.firstInstance && a.jointOffset == b.jointOffset &&
                   a.feedIndex == b.feedIndex &&
                   a.index32 == b.index32 && a.headClass == b.headClass &&
                   a.xmatNotReady == b.xmatNotReady && a.xmatOverflow == b.xmatOverflow;
        };
        skSortReconcileOK = skSortOracleFeed.size() == _skinnedOpaqueBatches.size();
        if (skSortReconcileOK) {
            size_t i = 0;
            while (i < skSortOracleFeed.size()) {
                const auto& expected = skSortOracleFeed[i];
                const auto& actual = _skinnedOpaqueBatches[i];
                if (expected.headClass) {
                    // Head-island ordering is load-bearing.
                    if (!sameBatch(expected, actual)) skSortReconcileOK = false;
                    i++;
                    if (!skSortReconcileOK) break;
                    continue;
                }

                size_t groupEnd = i + 1;
                while (groupEnd < skSortOracleFeed.size() &&
                       !skSortOracleFeed[groupEnd].headClass &&
                       !skBatchKeyLess(expected, skSortOracleFeed[groupEnd]) &&
                       !skBatchKeyLess(skSortOracleFeed[groupEnd], expected)) {
                    groupEnd++;
                }
                std::unordered_map<uint32_t, const SkinnedDrawBatch*> actualByFeed;
                actualByFeed.reserve(groupEnd - i);
                for (size_t j = i; j < groupEnd; j++) {
                    const auto& candidate = _skinnedOpaqueBatches[j];
                    const bool sameKey = !candidate.headClass &&
                        !skBatchKeyLess(expected, candidate) &&
                        !skBatchKeyLess(candidate, expected);
                    if (!sameKey || !actualByFeed.emplace(candidate.feedIndex, &candidate).second) {
                        skSortReconcileOK = false;
                        break;
                    }
                }
                if (!skSortReconcileOK) break;
                for (size_t j = i; j < groupEnd; j++) {
                    auto it = actualByFeed.find(skSortOracleFeed[j].feedIndex);
                    if (it == actualByFeed.end() || !sameBatch(skSortOracleFeed[j], *it->second)) {
                        skSortReconcileOK = false;
                        break;
                    }
                }
                if (!skSortReconcileOK) break;
                i = groupEnd;
                if (i < _skinnedOpaqueBatches.size() &&
                    _skinnedOpaqueBatches[i].headClass != skSortOracleFeed[i].headClass) {
                    skSortReconcileOK = false;
                    break;
                }
            }
        }
        if (negctlInjected) {
            _skinnedOpaqueBatches[0].material = negctlMaterial;
            if (!skSortReconcileOK) _skSortNegctlHits++;
            fprintf(stdout, "[SKSORT-INCR-NEGCTL] frame=%llu fired=%d cumHits=%u\n",
                    static_cast<unsigned long long>(_frameCount), skSortReconcileOK ? 0 : 1,
                    _skSortNegctlHits);
        }
        _skSortReconciles++;
    }
    _sk0Attr.sortMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - sk0SortT0).count();

    // Shadow skinned draws: distance-limited subset (reuse opaque, material-agnostic)
    // Rung 1c (2026-07-11 bottleneck report): derive ONLY when this frame's shadow pass
    // will consume it (_shadowDirty, set in endFrame before this call). Shadows render
    // 1-in-60, so on clean frames this 8.4k-batch copy — incl. the transformSSBOMapped
    // (uncached/write-combined) distance read-back below — is skipped. The shadow pass is
    // gated on the same _shadowDirty, so a shadow frame always finds a fresh derive built
    // from THIS frame's _skinnedOpaqueBatches + transform SSBO. Opt-out=every-frame.
    if ((_shadowDeriveGate && !_shadowDirty) || _shadowsOff) {   // [SHADOWS-OFF] nothing consumes it while Off
        // clean shadow frame — _skinnedShadowBatches stays empty (cleared above); the
        // shadow render pass is skipped this frame so nothing consumes it.
    } else
    if (_cameraSet) {
        const float skCx = _frameCamera.position[0];
        const float skCy = _frameCamera.position[1];
        const float skCz = _frameCamera.position[2];
        float* xfData = static_cast<float*>(_resources.transformSSBOMapped());
        // [GDIST-XLATE] default: the translation processList carried on the batch (cached memory). The SSBO is
        // write-combined, so reading it back cost ~4.3 ms/call on BoxName on every moving frame (lane-LB [JSSBO-SPLIT] gdist).
        const bool oracleNow = _gdistOracle && (_gdistOracleDerives++ % 60u) == 0u;
        const size_t subsetBase = _skinnedShadowBatches.size();
        for (const auto& batch : _skinnedOpaqueBatches) {
            // Check distance using transform matrix translation (column 3)
            float dx, dy, dz;
            if (_gdistXlate) { dx = batch.tx - skCx; dy = batch.ty - skCy; dz = batch.tz - skCz; }
            else {
                dx = xfData[batch.firstInstance * 16 + 12] - skCx;
                dy = xfData[batch.firstInstance * 16 + 13] - skCy;
                dz = xfData[batch.firstInstance * 16 + 14] - skCz;
            }
            // AVATAR half of the split (2026-09-14): tuned by Advanced Graphics >
            // Shadows > "Avatar shadow distance", seeded to the same 24 m the object
            // half uses, so the default is the pre-split behaviour exactly.
            if (dx*dx + dy*dy + dz*dz > _skinnedShadowDistanceSq) continue;
            SkinnedDrawBatch shadowBatch = batch;
            shadowBatch.material = INVALID_MATERIAL;
            _skinnedShadowBatches.push_back(shadowBatch);
        }
        if (oracleNow) {
            // [GDIST-XLATE] ORACLE: per batch, the carried translation BIT-EQUAL to the SSBO slot's (xlateMism), the
            // carried in/out decision equal to the read-back's (decMism), and the drawn subset identical to the read-back
            // subset, same batches in the same order (walkMism; subsetMism = decMism + walkMism). REFUSE on zero batches.
            // NEG (lane M review_c21b66d4 #1 + Envy [5e82e4]): on ALTERNATE oracle frames (injected < armed; the others
            // are ordinary exact checks), batch negAt's ORACLE-LOCAL carried copy is moved across the shadow distance:
            // to the camera if the slot is outside, to camera + (2*dist + 1) on x if inside. batch.tx and the draw are
            // untouched. A hit needs all three terms to fire (memcmp, decision, ordered walk).
            const size_t nb = _skinnedOpaqueBatches.size();
            uint32_t mism = 0, decMism = 0, walkMism = 0;
            const bool negArmed = _gdistOracleNeg && nb > 0 && (_gdistOracleFrames & 1u) == 0u;
            const size_t negAt = negArmed ? (static_cast<size_t>(_gdistOracleFrames) * 7919u) % nb : SIZE_MAX;
            const float negDist = std::sqrt(_skinnedShadowDistanceSq);
            size_t s = subsetBase;
            for (size_t i = 0; i < nb; i++) {
                const auto& batch = _skinnedOpaqueBatches[i];
                const float* xf = &xfData[batch.firstInstance * 16 + 12];
                float carried[3] = { batch.tx, batch.ty, batch.tz };
                float ref[3];
                std::memcpy(ref, xf, sizeof(ref));   // one read of the SSBO slot
                const float rx = ref[0] - skCx, ry = ref[1] - skCy, rz = ref[2] - skCz;
                const bool inRef = rx*rx + ry*ry + rz*rz <= _skinnedShadowDistanceSq;
                if (i == negAt) {   // NEG: the oracle's local copy only
                    carried[0] = inRef ? skCx + (2.0f * negDist + 1.0f) : skCx;
                    carried[1] = skCy; carried[2] = skCz;
                }
                if (std::memcmp(carried, ref, sizeof(ref)) != 0) mism++;
                const float cx = carried[0] - skCx, cy = carried[1] - skCy, cz = carried[2] - skCz;
                const bool drawn = _gdistXlate ? (cx*cx + cy*cy + cz*cz <= _skinnedShadowDistanceSq) : inRef;
                if (drawn != inRef) decMism++;
                if (!drawn) continue;
                if (s >= _skinnedShadowBatches.size() || _skinnedShadowBatches[s].feedIndex != batch.feedIndex ||
                    _skinnedShadowBatches[s].firstInstance != batch.firstInstance) walkMism++;
                s++;
            }
            if (s != _skinnedShadowBatches.size()) walkMism++;
            const uint32_t subsetMism = decMism + walkMism;
            const bool refuse = nb == 0;
            _gdistOracleFrames++;
            if (refuse) _gdistOracleRefused++;
            else if (negArmed) { _gdistNegInjected++; if (mism > 0 && decMism > 0 && walkMism > 0) _gdistNegHits++; }
            else { _gdistOracleChecked += nb; _gdistOracleMism += mism; if (subsetMism > 0) _gdistOracleSubsetMism++; }
            fprintf(stdout, "[GDIST-XLATE] frame=%llu ok=%s n=%zu subset=%zu xlateMism=%u subsetMism=%u decMism=%u walkMism=%u "
                            "framesCum=%u checkedCum=%llu xlateMismCum=%u subsetMismFramesCum=%u refusedCum=%u "
                            "neg(armed=%d injectedCum=%u hitsCum=%u)\n",
                    static_cast<unsigned long long>(frameCount),
                    refuse ? "REFUSE" : (negArmed ? "NEG" : ((mism == 0 && subsetMism == 0) ? "1" : "0")),
                    nb, _skinnedShadowBatches.size() - subsetBase, mism, subsetMism, decMism, walkMism, _gdistOracleFrames,
                    static_cast<unsigned long long>(_gdistOracleChecked), _gdistOracleMism, _gdistOracleSubsetMism,
                    _gdistOracleRefused, negArmed ? 1 : 0, _gdistNegInjected, _gdistNegHits);
        }
    } else {
        for (const auto& batch : _skinnedOpaqueBatches) {
            SkinnedDrawBatch shadowBatch = batch;
            shadowBatch.material = INVALID_MATERIAL;
            _skinnedShadowBatches.push_back(shadowBatch);
        }
    }

    // Cache joint count for SSBO reuse on clean frames
    _cachedJointCount = _jointCount;

    // Build indirect groups for skinned draws (jointOffset now in SSBO, no push constants needed)
    _vbMergeAddressMismFrame = 0;
    bool grpBuildInstanceOK = true;

    // [JSSBO-CD] one skinned indirect-group lane. Replay the cached full build when the lane's key, the buffer
    // layout generation and the lane config are unchanged; otherwise today's full build, captured. On ORACLE
    // frames (every frame when armed) the replay runs LIVE exactly as in production, is snapshotted, and today's
    // full build then runs live over the same range (it is what draws); the final count must match, the groups
    // field for field and the commands byte for byte.
    const int jcdNegFrame = (_jcdOracle && _jcdNeg) ? jcd::negForFrame(_jcdNeg, frameCount) : 0;
    if (_jcdOracle) _jcdCnt.oracleFrames++;
    auto jcdLaneCfg =[&](SkinnedGroupLane lane, bool allowForce1Mat, bool ignoreMaterial, bool mergeAtlas) -> uint64_t {
        return static_cast<uint64_t>(lane) | (allowForce1Mat ? 0x10u : 0u) | (ignoreMaterial ? 0x20u : 0u) |
               (mergeAtlas ? 0x40u : 0u) | (_vbMerge ? 0x80u : 0u) | (_skinForce1Mat ? 0x100u : 0u) |
               (skinVertexQuantEnabled() ? 0x200u : 0u) | (skinPos16Enabled() ? 0x400u : 0u);
    };
    auto jcdSameGroup = [](const IndirectGroup& a, const IndirectGroup& b) {
        return a.vertexBuffer == b.vertexBuffer && a.indexBuffer == b.indexBuffer &&
               a.realVertexBuffer == b.realVertexBuffer && a.realIndexBuffer == b.realIndexBuffer &&
               a.vertexBindOffset == b.vertexBindOffset && a.material == b.material &&
               a.firstCommand == b.firstCommand && a.commandCount == b.commandCount &&
               a.index32 == b.index32 && a.atlasMerged == b.atlasMerged && a.position16 == b.position16;
    };
    auto jcdBuildLane = [&](int li, const char* laneName, const std::vector<SkinnedDrawBatch>& batches,
                            std::vector<IndirectGroup>& out, SkinnedGroupLane lane, bool allowForce1Mat,
                            bool ignoreMaterial, bool mergeAtlas, uint64_t key, bool keyOk) {
        const bool track = (_jcdOn || _jcdCount) && keyOk;
        const uint64_t lg  = _resources.bufferLayoutGen();
        const uint64_t cfg = jcdLaneCfg(lane, allowForce1Mat, ignoreMaterial, mergeAtlas);
        jcd::LaneCache<IndirectGroup>& lc = _jcdLane[li];
        const uint32_t start = _indirectCommandCount;
        auto* arena = static_cast<VkDrawIndexedIndirectCommand*>(_resources.indirectBufferMapped());
        // NEG layout-bump: would this lane have replayed under the PRE-bump generation? (makes the NEG non-vacuous)
        if (_jcdNegLayoutArmed && keyOk && lc.wouldReplay(key, _jcdNegPreGen, cfg, start, MAX_TRANSFORMS, batches.size()))
            _jcdNegWould = true;
        if (_jcdOn && keyOk && arena) {
            const int32_t negR = (_jcdOracle && jcdNegFrame == jcd::kNegWrongRebase) ? 1 : 0;
            const int32_t negI = (_jcdOracle && jcdNegFrame == jcd::kNegStaleGroups) ? 1 : 0;
            // THE production write path: live into the arena at start, count advanced to start + n. Oracle frames run it
            // too (review HIGH-2), then snapshot it, rerun today's full build live (it is what draws) and compare.
            if (lc.replay(key, lg, cfg, start, MAX_TRANSFORMS, batches, arena + start, out, negR, negI)) {
                const uint32_t cdEnd = start + static_cast<uint32_t>(lc.size());
                _indirectCommandCount = cdEnd;
                _jcdCnt.laneReuse[li]++;
                if (!_jcdOracle) return;
                const uint32_t n = cdEnd - start;
                _jcdScratchCmds.assign(arena + start, arena + cdEnd);   // write-combined read-back: an oracle-only cost
                _jcdScratchGroups = out;
                const int negKind = negR ? jcd::kNegWrongRebase : (negI ? jcd::kNegStaleGroups : 0);
                if (negKind) _jcdCnt.negArmed[negKind]++;
                _indirectCommandCount = start;
                lc.beginCapture(); _jcdCapture = &lc;   // today's full build, live, re-captured
                buildIndirectGroups(batches, out, lane, allowForce1Mat, ignoreMaterial, mergeAtlas);
                _jcdCapture = nullptr;
                lc.endCapture(out, start, key, lg, cfg);
                _jcdCnt.laneBuild[li]++;
                _jcdCnt.oracleChecks++; _jcdCnt.cmpLane[li]++;
                if (n) _jcdCnt.cmpLaneNonEmpty[li]++;
                const bool countOk = _indirectCommandCount == cdEnd;
                bool groupsOk = out.size() == _jcdScratchGroups.size();
                for (size_t g = 0; groupsOk && g < out.size(); ++g) groupsOk = jcdSameGroup(out[g], _jcdScratchGroups[g]);
                size_t nDiff = 0, firstDiff = ~static_cast<size_t>(0);
                if (countOk)
                    for (uint32_t j = 0; j < n; ++j)
                        if (std::memcmp(&arena[start + j], &_jcdScratchCmds[j], sizeof(VkDrawIndexedIndirectCommand)) != 0) {
                            if (nDiff++ == 0) firstDiff = j;
                        }
                if (negKind && n) {
                    // review LOW-2: a NEG hit is EXACTLY the perturbed command (n/2) differing; anything else is real
                    _jcdCnt.negInjected[negKind]++;
                    if (countOk && groupsOk && nDiff == 1 && firstDiff == n / 2) _jcdCnt.negHits[negKind]++;
                    else jcdNoteMism(laneName, frameCount);
                } else if (negKind) {
                    _jcdCnt.negInjected[negKind]++;  // counted, so hits + vacuous == injected holds (confirm-pass defect)
                    _jcdCnt.negVacuous[negKind]++;   // an empty lane: nothing to perturb
                    if (!(countOk && groupsOk)) jcdNoteMism(laneName, frameCount);
                } else if (!(countOk && groupsOk && nDiff == 0)) {
                    jcdNoteMism(laneName, frameCount);
                }
                return;
            }
        }
        // Today's full build (captured when tracked). Witness: count what would have replayed first.
        if (track && _jcdCount && !_jcdOn && lc.valid && lc.key == key && lc.layoutGen == lg && lc.cfg == cfg &&
            static_cast<uint64_t>(start) + lc.size() < MAX_TRANSFORMS)
            _jcdCnt.laneReuse[li]++;
        if (track) { lc.beginCapture(); _jcdCapture = &lc; }
        buildIndirectGroups(batches, out, lane, allowForce1Mat, ignoreMaterial, mergeAtlas);
        _jcdCapture = nullptr;
        if (track) lc.endCapture(out, start, key, lg, cfg);
        _jcdCnt.laneBuild[li]++;
    };

    if (_supportsMultiDrawIndirect) {
        if (_grpBuildNoCopy) {
            if (_skMergeXmat) {
                // Two direct, order-preserving source passes replace the temporary
                // DrawBatch vector plus merged/overflow struct copies.
                jcdBuildLane(0, "lane-merged", _skinnedOpaqueBatches, _skinnedOpaqueIndirectGroups,
                             SkinnedGroupLane::XmatMerged,
                             /*allowForce1Mat=*/false, /*ignoreMaterial=*/true,
                             /*mergeAtlas=*/true, _jcdGrpKey, _jcdGrpKeyOk);
                jcdBuildLane(1, "lane-overflow", _skinnedOpaqueBatches, _skinnedOpaqueOverflowGroups,
                             SkinnedGroupLane::XmatOverflow,
                             /*allowForce1Mat=*/false, /*ignoreMaterial=*/false,
                             /*mergeAtlas=*/true, _jcdGrpKey, _jcdGrpKeyOk);
            } else {
                jcdBuildLane(0, "lane-all", _skinnedOpaqueBatches, _skinnedOpaqueIndirectGroups,
                             SkinnedGroupLane::All,
                             /*allowForce1Mat=*/true, /*ignoreMaterial=*/false,
                             /*mergeAtlas=*/true, _jcdGrpKey, _jcdGrpKeyOk);
                _skinnedOpaqueOverflowGroups.clear();
            }
        } else {
            // Opt-out: retain the original copy-and-partition implementation.
            auto convertToDrawBatches = [](const std::vector<SkinnedDrawBatch>& skinned,
                                           std::vector<DrawBatch>& out) {
                out.clear();
                out.reserve(skinned.size());
                for (const auto& sb : skinned) {
                    DrawBatch db;
                    db.vertexBuffer = sb.vertexBuffer;
                    db.indexBuffer = sb.indexBuffer;
                    db.material = sb.material;
                    db.firstIndex = sb.firstIndex;
                    db.indexCount = sb.indexCount;
                    db.vertexOffset = sb.vertexOffset;
                    db.firstInstance = sb.firstInstance;
                    db.instanceCount = 1;
                    db.index32 = sb.index32;
                    out.push_back(db);
                }
            };
            std::vector<DrawBatch> skinnedDrawBatches;
            convertToDrawBatches(_skinnedOpaqueBatches, skinnedDrawBatches);
            if (_skMergeXmat) {
                std::vector<DrawBatch> mergedB, overflowB;
                mergedB.reserve(skinnedDrawBatches.size());
                for (size_t i = 0; i < skinnedDrawBatches.size(); i++) {
                    const SkinnedDrawBatch& sb = _skinnedOpaqueBatches[i];
                    DrawBatch db = skinnedDrawBatches[i];
                    if (sb.xmatOverflow && !sb.xmatNotReady) overflowB.push_back(db);
                    else {
                        db.instanceCount = sb.xmatNotReady ? 0 : 1;
                        mergedB.push_back(db);
                    }
                }
                buildIndirectGroups(mergedB, _skinnedOpaqueIndirectGroups,
                                    false, true, true);
                buildIndirectGroups(overflowB, _skinnedOpaqueOverflowGroups,
                                    false, false, true);
            } else {
                buildIndirectGroups(skinnedDrawBatches, _skinnedOpaqueIndirectGroups,
                                    true, false, true);
                _skinnedOpaqueOverflowGroups.clear();
            }
        }

        if (_skMergeXmat) writeXmatTexArrayForFrame();

        // Rung 1c (2026-07-11): the shadow indirect-group build is part of the same
        // per-frame derive — skip it on clean frames (_skinnedShadowBatches is empty then,
        // and _skinnedShadowIndirectGroups is consumed only under _shadowDirty at the
        // shadow pass, which rebuilds it on every dirty frame). Opt-out restores it.
        if (!_shadowsOff && (!_shadowDeriveGate || _shadowDirty)) {   // [SHADOWS-OFF] same gate as the derive
            if (_grpBuildNoCopy) {
                // [JSSBO-CD] the shadow subset is grouped in its own order: its key is over the list itself.
                const bool jcdShdTrack = _jcdOn || _jcdCount;
                jcdBuildLane(2, "lane-shadow", _skinnedShadowBatches, _skinnedShadowIndirectGroups,
                             SkinnedGroupLane::All,
                             /*allowForce1Mat=*/false, /*ignoreMaterial=*/false,
                             /*mergeAtlas=*/true,
                             jcdShdTrack ? jcd::laneKey(_skinnedShadowBatches) : 0ull, jcdShdTrack);
            } else {
                std::vector<DrawBatch> skinnedShadowDrawBatches;
                skinnedShadowDrawBatches.reserve(_skinnedShadowBatches.size());
                for (const auto& sb : _skinnedShadowBatches) {
                    DrawBatch db;
                    db.vertexBuffer = sb.vertexBuffer; db.indexBuffer = sb.indexBuffer;
                    db.material = sb.material; db.firstIndex = sb.firstIndex;
                    db.indexCount = sb.indexCount; db.vertexOffset = sb.vertexOffset;
                    db.firstInstance = sb.firstInstance; db.instanceCount = 1;
                    db.index32 = sb.index32;
                    skinnedShadowDrawBatches.push_back(db);
                }
                buildIndirectGroups(skinnedShadowDrawBatches, _skinnedShadowIndirectGroups,
                                    false, false, true);
            }
        }

        // [JSSBO-CD] NEG layout-bump verdict: after the mid-run bump nothing may reuse on this frame. A HIT needs something
        // that WOULD have reused under the pre-bump generation (review HIGH-3); otherwise the injection was vacuous.
        if (_jcdNegLayoutArmed) {
            const uint64_t now = _jcdCnt.sortFast + _jcdCnt.laneReuse[0] + _jcdCnt.laneReuse[1] + _jcdCnt.laneReuse[2];
            if (now != _jcdNegReuseBefore) jcdNoteMism("layout-bump-reused", frameCount);
            else if (_jcdNegWould) _jcdCnt.negHits[jcd::kNegLayoutBump]++;
            else _jcdCnt.negVacuous[jcd::kNegLayoutBump]++;
            _jcdNegLayoutArmed = false;
        }

        // Direct-path liveness: verify the per-command xmat instanceCount policy.
        // NEGCTL perturbs one mapped command and restores it before command recording.
        if (grpBuildOracleFrame) {
            VkDrawIndexedIndirectCommand* indirectCmds =
                static_cast<VkDrawIndexedIndirectCommand*>(_resources.indirectBufferMapped());
            const IndirectGroup* negGroup = !_skinnedOpaqueIndirectGroups.empty()
                ? &_skinnedOpaqueIndirectGroups.front()
                : (!_skinnedOpaqueOverflowGroups.empty() ? &_skinnedOpaqueOverflowGroups.front() : nullptr);
            uint32_t negCommand = 0, negSaved = 0;
            const bool negInjected = _grpBuildNoCopyNegctl && negGroup;
            if (negInjected) {
                negCommand = negGroup->firstCommand;
                negSaved = indirectCmds[negCommand].instanceCount;
                indirectCmds[negCommand].instanceCount = negSaved == 0 ? 1 : 0;
            }
            auto verifyLaneInstances = [&](const std::vector<IndirectGroup>& groups,
                                           SkinnedGroupLane lane) {
                uint64_t commandCount = 0;
                for (const auto& g : groups) commandCount += g.commandCount;
                uint64_t expectedCount = 0;
                uint32_t command = groups.empty() ? 0 : groups.front().firstCommand;
                for (const auto& b : _skinnedOpaqueBatches) {
                    const bool overflow = b.xmatOverflow && !b.xmatNotReady;
                    if ((lane == SkinnedGroupLane::XmatMerged && overflow) ||
                        (lane == SkinnedGroupLane::XmatOverflow && !overflow)) continue;
                    const uint32_t expectedInstance =
                        (lane == SkinnedGroupLane::XmatMerged && b.xmatNotReady) ? 0u : 1u;
                    if (expectedCount >= commandCount ||
                        indirectCmds[command + expectedCount].instanceCount != expectedInstance)
                        return false;
                    expectedCount++;
                }
                return expectedCount == commandCount;
            };
            auto verifyInstances = [&]() {
                return _skMergeXmat
                    ? (verifyLaneInstances(_skinnedOpaqueIndirectGroups, SkinnedGroupLane::XmatMerged) &&
                       verifyLaneInstances(_skinnedOpaqueOverflowGroups, SkinnedGroupLane::XmatOverflow))
                    : verifyLaneInstances(_skinnedOpaqueIndirectGroups, SkinnedGroupLane::All);
            };
            grpBuildInstanceOK = verifyInstances();
            if (negInjected) {
                const bool negctlFired = !grpBuildInstanceOK;
                indirectCmds[negCommand].instanceCount = negSaved;
                grpBuildInstanceOK = verifyInstances();
                if (negctlFired && grpBuildInstanceOK) _grpBuildNoCopyNegctlHits++;
                fprintf(stdout, "[GRPBUILD-NOCOPY-NEGCTL] frame=%llu fired=%d cumHits=%u\n",
                        static_cast<unsigned long long>(_frameCount), negctlFired ? 1 : 0,
                        _grpBuildNoCopyNegctlHits);
            }
            _grpBuildNoCopyOracleFired++;
            _grpBuildNoCopyOracleMism += !grpBuildInstanceOK;
            fprintf(stdout,
                    "[GRPBUILD-NOCOPY-ORACLE] frame=%llu fired=%u ok=%d cumMism=%u\n",
                    static_cast<unsigned long long>(_frameCount), _grpBuildNoCopyOracleFired,
                    grpBuildInstanceOK ? 1 : 0, _grpBuildNoCopyOracleMism);
        }
    }

    // Terrain is lower priority in the shared indirect arena than the skinned passes.
    // Build it last, only on frames that actually record a shadow pass.
    buildTerrainShadowGroups();

    // [SKDRAW-STAGE0] draw-merge measurement gate ruler (2026-07-06, DEFAULT-ON, cheap).
    // Per-frame shape of the OPAQUE-skinned gbuffer pass so the bound-type is readable:
    //   N        = skinned opaque draws (_skinnedOpaqueBatches, 1:1 with draw commands)
    //   M        = distinct materials over those draws (small sort, mod-120 print only)
    //   groups   = indirect groups after buildIndirectGroups (merge-substrate size; ==N
    //              today because per-mesh VB handles block coalescing — see recon §2)
    //   binds    = the ACTUAL vb/ib/material-descriptor binds issued by the opaque-skinned
    //              draw call (overwritten each frame in drawIndirectGroupList /
    //              drawSkinnedBatchList; 1-frame skew vs N/M/groups — negligible at steady
    //              state; static/hud/shadow/transparent binds are NOT counted)
    //   gbufSkMs = GPU skinned-gbuffer time (timestamps[17]-[16]); gpuTotMs = GPU total;
    //              cpuTotMs = CPU engine time (prev-frame timing). CPU/GPU-bound ratio =
    //              cpuTotMs vs gpuTotMs; if cpuTot >> gpuTot the merge/bindless GPU arc
    //              yields no FPS (redirect to CPU levers, per the Stage-0 gate).
    // [SKDRAW-STAGE0 attr] group+shadow span end (minus the [SKMERGE] sort, timed apart)
    _sk0Attr.grpMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - sk0AttrT1).count() - _sk0Attr.sortMs;

    // ── [SKMERGE-ORACLE] post-sort + post-collapse verification (same increment) ──
    // Placed after grpMs so its cost never pollutes the ruler. Re-fold the (now sorted)
    // batches: the permutation-invariant signature + triangle sum + per-material sums
    // MUST equal the pre-sort snapshot (sort is a pure reorder), and Σ group.commandCount
    // over the collapsed opaque-skinned groups MUST equal the draw count (no draw lost or
    // duplicated by the collapse). Any mism ⇒ a reorder/collapse defect (funnel + this
    // line both carry the cumulative count so a live run flags it with no human).
    if (skMergeOracleFrame) {
        uint64_t postSig = 0, postIdxSum = 0;
        std::unordered_map<MaterialHandle, uint64_t> postMatIdx;
        for (const auto& b : _skinnedOpaqueBatches) {
            postSig    += skMergeFold(b);
            postIdxSum += b.indexCount;
            postMatIdx[b.material] += b.indexCount;
        }
        uint64_t groupCmdSum = 0;
        for (const auto& g : _skinnedOpaqueIndirectGroups) groupCmdSum += g.commandCount;
        // [SKMERGE-XMAT] the overflow (legacy) lane's commands count toward the same
        // no-draw-lost-or-duplicated invariant.
        for (const auto& g : _skinnedOpaqueOverflowGroups) groupCmdSum += g.commandCount;
        const bool sigOK  = (postSig == preSig);
        const bool triOK  = (postIdxSum == preIdxSum);
        const bool drawOK = (_skinnedOpaqueBatches.size() == preDraws);
        const bool matOK  = (postMatIdx == preMatIdx);
        // groupCmdSum is only built when MDI is supported (else the batch-list path runs).
        const bool grpOK  = (!_supportsMultiDrawIndirect) || (groupCmdSum == preDraws);
        const bool vbAddrOK = (_vbMergeAddressMismFrame == 0);
        // [SKMERGE] head-island invariant: the head-class draws' post-sort sequence
        // must equal the FEED sequence exactly (the coplanar-layer order the face-bug
        // fix rests on). A mism here = the island regressed (or the partition broke).
        bool headOrderOK = true;
        {
            size_t hi = 0;
            for (const auto& b : _skinnedOpaqueBatches) {
                if (!b.headClass) continue;
                if (hi >= preHeadOrder.size() || b.firstInstance != preHeadOrder[hi]) {
                    headOrderOK = false;
                    break;
                }
                hi++;
            }
            if (hi != preHeadOrder.size()) headOrderOK = false;
        }

        // ── [SKMERGE-XMAT-ORACLE] same-increment per-draw RESULT identity ──
        // For every merged-lane draw that will actually render (not notReady, not
        // overflow), prove the per-draw record chain routes to EXACTLY the state the
        // legacy path would have bound:
        //   param: staging matTable[matIndex[firstInstance]].ubo must byte-equal a
        //          fresh packMaterialUBOData(material->params) — the same packer
        //          createMaterial/updateMaterial write into the set-1 UBO.
        //   tex:   each texSlot must map back to the material's own texture handle
        //          (or the channel default for INVALID) — the slot's view is then
        //          resolveTextureView(handle) == what writeMaterialDescriptors binds.
        // NEGCTL (OPENGIRL_SKMERGE_XMAT_NEGCTL): corrupt ONE staging record before the
        // verify and restore it after — proves the comparator is alive. The corruption
        // never reaches the GPU (the staging→device copy records later this frame).
        uint32_t xmatParamMism = 0, xmatTexMism = 0;
        if (_skMergeXmat) {
            uint32_t* matIndexStg = static_cast<uint32_t*>(_resources.matIndexSSBOMapped());
            MaterialTableRec* tableStg = static_cast<MaterialTableRec*>(_resources.matTableSSBOMapped());
            MaterialTableRec negSaved; uint32_t negIdx = 0; bool negArmed = false;
            if (_xmatNegctl && _xmatTableCount > 1) {
                negIdx = 1 + (frameCount / 240) % (_xmatTableCount - 1);
                negSaved = tableStg[negIdx];
                tableStg[negIdx].ubo.albedoFactor[0] += 1.0f;   // provably wrong param byte
                negArmed = true;
            }
            auto slotMatches = [&](uint32_t slot, TextureHandle h, uint8_t samplerCode,
                                   uint32_t defSlot,bool linearData=false) -> bool {
                if (h == INVALID_TEXTURE) return slot == defSlot;
                if (slot < XMAT_SLOT_FIRST_DYNAMIC)
                    return false;   // real handle must claim a dynamic slot this frame
                uint32_t di = slot - XMAT_SLOT_FIRST_DYNAMIC;
                return di < _xmatTexHandles.size()
                    && _xmatTexHandles[di].handle == h
                    && _xmatTexHandles[di].samplerCode == samplerCode && _xmatTexHandles[di].linearData==linearData;
            };
            uint32_t negctlAffected = 0;   // draws referencing the corrupted record that FAILED the byte-verify
            for (const auto& b : _skinnedOpaqueBatches) {
                if (b.xmatNotReady || b.xmatOverflow) continue;
                auto* m = _resources.getMaterial(b.material);
                if (!m) { xmatParamMism++; continue; }   // vanished between fill and oracle
                const uint32_t tIdx = matIndexStg[b.firstInstance];
                if (tIdx >= _xmatTableCount) { xmatParamMism++; continue; }
                MaterialUBOData expect;
                ResourceManager::packMaterialUBOData(m->params, expect);
                if (memcmp(&tableStg[tIdx].ubo, &expect, sizeof(expect)) != 0) {
                    // NEGCTL: K draws share the ONE corrupted record — count the whole
                    // injected class separately (the liveness signal), NOT as defects
                    // (first NEGCTL leg 2026-07-12: frame 480 had K=9 ⇒ 8 phantom mism).
                    if (negArmed && tIdx == negIdx) negctlAffected++;
                    else                            xmatParamMism++;
                }
                const uint32_t* ts = tableStg[tIdx].texSlots;
                if (!slotMatches(ts[0], m->params.albedoTexture,            m->params.samplerCodes[0], XMAT_SLOT_DEFAULT_WHITE)  ||
                    !slotMatches(ts[1], m->params.normalTexture,            m->params.samplerCodes[1], (m->params.isPBR || m->params.legacyAuthored) ? XMAT_SLOT_DEFAULT_DATA_NORMAL : XMAT_SLOT_DEFAULT_NORMAL,m->params.isPBR || m->params.legacyAuthored) ||
                    !slotMatches(ts[2], m->params.metallicRoughnessTexture, m->params.samplerCodes[2], XMAT_SLOT_DEFAULT_MR,m->params.isPBR || legacySpecularContract(m->params))     ||
                    !slotMatches(ts[3], m->params.emissiveTexture,          m->params.samplerCodes[3], XMAT_SLOT_DEFAULT_WHITE))
                    xmatTexMism++;
            }
            if (negArmed) {
                if (negctlAffected > 0) _xmatNegctlHits++;
                fprintf(stdout, "[SKMERGE-XMAT-NEGCTL] frame=%llu armed=1 fired=%d cumHits=%u "
                        "(injected-class draws=%u, real mism=%u — comparator %s)\n",
                        static_cast<unsigned long long>(frameCount), negctlAffected > 0 ? 1 : 0,
                        _xmatNegctlHits, negctlAffected, xmatParamMism,
                        negctlAffected > 0 ? "ALIVE" : "DEAD?!");
                tableStg[negIdx] = negSaved;   // restore — never reaches the GPU copy
            }
            _xmatOracleParamMism += xmatParamMism;
            _xmatOracleTexMism   += xmatTexMism;
        }

        const uint32_t mism = (!sigOK) + (!triOK) + (!drawOK) + (!matOK) + (!grpOK)
                            + (!grpBuildInstanceOK)
                            + (!skSortReconcileOK)
                            + (!headOrderOK)
                            + xmatParamMism + xmatTexMism;
        _skMergeOracleFired++;
        _skMergeOracleMism += mism;
        fprintf(stdout,
            "[SKMERGE-ORACLE] frame=%llu fired=%u mism=%u cumMism=%u "
            "(sig=%d tri=%d draw=%d mat=%d grpSum=%d grpInst=%d sortOrder=%d vbAddr=%d headOrder=%d xmatParam=%u xmatTex=%u) "
            "draws=%zu groups=%zu ovfGroups=%zu headIsland=%zu tris=%llu\n",
            static_cast<unsigned long long>(frameCount), _skMergeOracleFired, mism,
            _skMergeOracleMism, sigOK, triOK, drawOK, matOK, grpOK, grpBuildInstanceOK,
            skSortReconcileOK,
            vbAddrOK, headOrderOK,
            xmatParamMism, xmatTexMism,
            _skinnedOpaqueBatches.size(), _skinnedOpaqueIndirectGroups.size(),
            _skinnedOpaqueOverflowGroups.size(), preHeadOrder.size(),
            static_cast<unsigned long long>(postIdxSum / 3));
        fflush(stdout);
    }

    // [SKMERGE] Lane C steady-state funnel (draw-merge arc). draws = raw opaque-skinned
    // draws (pre-merge); groups = collapsed indirect groups (the submission count after
    // the sort); binds = realized vb/ib/mat binds of the opaque-skinned draw call
    // (_sk0Bind, 1-frame skew — same convention as [SKDRAW-STAGE0]); sortMs = this frame's
    // sort; resorts = cumulative sorts (== moving frames until Lane B's transform-tier
    // makes the sort incremental). Drops when off so the legacy path is silent.
    // [TELPHASE R5b] site 69, P=120 (was residue 0).
    if (_skMerge && telphase::due(120, 69, frameCount)) {
        fprintf(stdout,
            "[SKMERGE] frame=%llu on=1 draws=%zu groups=%zu binds(vb=%u ib=%u mat=%u) "
            "sortMs=%.3f resorts=%llu resortsSkipped=%llu placed=%llu placedSlots=%llu exactMism=%u exactPlaced=%u reconciles=%llu cumMism=%u vbAddrMism=%u "
            "xmat(on=%d var=%d ovfGroups=%zu ovfDraws=%u notReady=%u tblN=%u texN=%zu slotOvfMats=%u)\n",
            static_cast<unsigned long long>(frameCount), _skinnedOpaqueBatches.size(),
            _skinnedOpaqueIndirectGroups.size() + _skinnedOpaqueOverflowGroups.size(),
            _sk0Bind.vbBinds, _sk0Bind.ibBinds, _sk0Bind.matBinds,
            _sk0Attr.sortMs, static_cast<unsigned long long>(_skMergeResorts),
            static_cast<unsigned long long>(_skMergeResortsSkipped),
            static_cast<unsigned long long>(_skSortPlaced), static_cast<unsigned long long>(_skSortPlacedSlots),
            _skSortExactMism, _skSortExactPlacedChecks,
            static_cast<unsigned long long>(_skSortReconciles),
            _skMergeOracleMism, _vbMergeAddressMismCum,
            _skMergeXmat ? 1 : 0, _xmatVariant, _skinnedOpaqueOverflowGroups.size(),
            _xmatOverflowDraws, _xmatNotReadyDraws, _xmatTableCount,
            _xmatTexHandles.size(), _xmatSlotOverflowMats);
        fflush(stdout);
    }

    // ── [SKMERGE-XMAT-DIAG] cross-material design instrument (2026-07-12, diag-only) ──
    // WHY adjacent-in-sort draws still fail to merge: walk the SORTED opaque-skinned list
    // once (oracle cadence) and classify every group boundary by its breaking term:
    //   vb/ib = buffer differs (the 84-byte-atlas follow-up lane, not this arc)
    //   mat   = vb+ib same, only the material handle differs   ← the xmat target
    //   mode  = only index32 differs (expected ~0)
    // mat boundaries split by MaterialParams content:
    //   texSame = the 4 texture handles + alphaMode/doubleSided/fullbright/isPBR all equal
    //             ⇒ the two materials differ only in SSBO-able params (baseColor, metallic/
    //             roughness, emissive, alphaCutoff, uvTransform) ⇒ a per-draw PARAM-TABLE
    //             rung merges this boundary with NO descriptor-indexing dependency.
    //   texDiff = texture set differs ⇒ only the descriptor-array (bindless-lite) rung merges it.
    // prospect() = the group count each design rung collapses to, computed exactly:
    //   noMat    = contiguous runs of (vb,ib,index32) in the CURRENT sort order (mat sorts
    //              inside vb/ib, so dropping mat keeps runs contiguous) = descriptor-array rung.
    //   texClass = distinct (vb,ib,texClass,index32) tuples = param-table rung after re-sorting
    //              by texClass (distinct-tuple count == its contiguous-run count).
    // Diag-only: no behavior change, prints 1/240 frames + first; placed after the funnel so
    // its cost never touches the [SKDRAW-STAGE0] attr ruler.
    if (skMergeOracleFrame && _skinnedOpaqueBatches.size() > 1) {
        auto texClassOf = [this](MaterialHandle mh, bool* ok) -> uint64_t {
            auto* m = _resources.getMaterial(mh);
            if (!m) { *ok = false; return 0; }
            *ok = true;
            const MaterialParams& p = m->params;
            uint64_t h = p.albedoTexture * 0x9E3779B97F4A7C15ull;
            h ^= p.normalTexture            + 0x165667B19E3779F9ull + (h << 6) + (h >> 2);
            h ^= p.metallicRoughnessTexture + 0xC2B2AE3D27D4EB4Full + (h << 6) + (h >> 2);
            h ^= p.emissiveTexture          + 0x27D4EB2F165667C5ull + (h << 6) + (h >> 2);
            h ^= (static_cast<uint64_t>(p.alphaMode) << 1)
               ^ (p.doubleSided ? 0x100ull : 0ull) ^ (p.fullbright ? 0x200ull : 0ull)
               ^ (p.isPBR ? 0x400ull : 0ull);
            return h;
        };
        uint32_t bVb = 0, bIb = 0, bMat = 0, bMode = 0;
        uint32_t bMatTexSame = 0, bMatTexDiff = 0, bMatNull = 0;
        uint32_t runsNoMat = 1;
        std::unordered_set<uint64_t> matSet, texClassSet, vbIbSet, vbIbTexClassSet;
        std::unordered_set<size_t> realVbSet;
        for (size_t i = 0; i < _skinnedOpaqueBatches.size(); i++) {
            const auto& b = _skinnedOpaqueBatches[i];
            bool okB; uint64_t tcB = texClassOf(b.material, &okB);
            matSet.insert(b.material);
            if (okB) texClassSet.insert(tcB);
            uint64_t k1 = b.vertexBuffer * 0x9E3779B97F4A7C15ull;
            k1 ^= b.indexBuffer + 0x165667B19E3779F9ull + (k1 << 6) + (k1 >> 2);
            k1 ^= (b.index32 ? 0xF00Dull : 0ull);
            vbIbSet.insert(k1);
            if (auto* vb = _resources.getBuffer(b.vertexBuffer))
                realVbSet.insert(std::hash<VkBuffer>{}(vb->buffer));
            // null-material draws keep their own handle as the class (conservative: no merge)
            uint64_t cls = okB ? tcB : (b.material | 0x8000000000000000ull);
            uint64_t k2 = k1;
            k2 ^= cls + 0xC2B2AE3D27D4EB4Full + (k2 << 6) + (k2 >> 2);
            vbIbTexClassSet.insert(k2);
            if (i > 0) {
                const auto& a = _skinnedOpaqueBatches[i - 1];
                const bool sameVb   = a.vertexBuffer == b.vertexBuffer;
                const bool sameIb   = a.indexBuffer  == b.indexBuffer;
                const bool sameMat  = a.material     == b.material;
                const bool sameMode = a.index32      == b.index32;
                if (!(sameVb && sameIb && sameMode)) runsNoMat++;
                if (!(sameVb && sameIb && sameMat && sameMode)) {
                    if      (!sameVb) bVb++;
                    else if (!sameIb) bIb++;
                    else if (!sameMat) {
                        bMat++;
                        bool okA; uint64_t tcA = texClassOf(a.material, &okA);
                        if (!okA || !okB)      bMatNull++;
                        else if (tcA == tcB)   bMatTexSame++;
                        else                   bMatTexDiff++;
                    }
                    else bMode++;
                }
            }
        }
        fprintf(stdout,
            "[SKMERGE-XMAT-DIAG] frame=%llu draws=%zu groups=%zu "
            "bounds(vb=%u ib=%u mat=%u mode=%u) matBounds(texSame=%u texDiff=%u null=%u) "
            "distinct(mat=%zu texClass=%zu vbib=%zu realVkBuffers=%zu) "
            "groupCountBefore=%zu groupCountAfter=%zu prospect(noMat=%u texClass=%zu)\n",
            static_cast<unsigned long long>(frameCount), _skinnedOpaqueBatches.size(),
            _skinnedOpaqueIndirectGroups.size() + _skinnedOpaqueOverflowGroups.size(),
            bVb, bIb, bMat, bMode, bMatTexSame, bMatTexDiff, bMatNull,
            matSet.size(), texClassSet.size(), vbIbSet.size(), realVbSet.size(),
            vbIbSet.size(),
            _skinnedOpaqueIndirectGroups.size() + _skinnedOpaqueOverflowGroups.size(),
            runsNoMat, vbIbTexClassSet.size());
        fflush(stdout);
    }

    // [TELPHASE R5b] site 70, P=120 (was residue 0).
    if (telphase::due(120, 70, frameCount)) {
        size_t nDraws = _skinnedOpaqueBatches.size();
        std::vector<MaterialHandle> mats;
        mats.reserve(nDraws);
        for (const auto& b : _skinnedOpaqueBatches) mats.push_back(b.material);
        std::sort(mats.begin(), mats.end());
        mats.erase(std::unique(mats.begin(), mats.end()), mats.end());
        size_t mDistinct = mats.size();
        fprintf(stdout,
            "[SKDRAW-STAGE0] frame=%llu N=%zu M=%zu groups=%zu binds(vb=%u ib=%u mat=%u) "
            "gbufSkMs=%.2f gpuTotMs=%.2f cpuTotMs=%.2f force1mat=%d "
            "attr(commit=%.3f batch=%.3f grp=%.3f rec=%.3f)\n",
            static_cast<unsigned long long>(frameCount), nDraws, mDistinct,
            _skinnedOpaqueIndirectGroups.size() + _skinnedOpaqueOverflowGroups.size(),
            _sk0Bind.vbBinds, _sk0Bind.ibBinds, _sk0Bind.matBinds,
            _gpuTiming.gbufSkinnedMs, _gpuTiming.totalGpuMs, _cpuTiming.totalEngineMs,
            _skinForce1Mat ? 1 : 0,
            _bodySkinnedCommitMs, _sk0Attr.batchMs, _sk0Attr.grpMs, _sk0Attr.recMs);
        fflush(stdout);
    }

    // S2g-ES.2: consume the authoritative fed set (its skips are applied above). Per-
    // frame, never sticky — next frame's fed avatars re-mark before this runs again;
    // an un-fed palette is simply absent and takes the normal CPU staging path.
    _s2gFedPalettes.clear();
}

// P5b: Draw skinned batches (jointOffset in SSBO binding 8, no push constants)
// Atlas-aware: skinned VBs keep individual handles with atlasOffset for binding.
void VulkanEngine::drawSkinnedBatchList(VkCommandBuffer cmd, VkPipelineLayout layout,
                                         const std::vector<SkinnedDrawBatch>& batches, bool bindMaterials,
                                         int dbgLayer, SkDrawBindCounts* bindCounts) {
    VkPipeline lastSkinPipeline=VK_NULL_HANDLE;
    uint32_t dbgSubmitted = 0, dbgNullBuf = 0, dbgEmptyIdx = 0, dbgMinNZ = 0xFFFFFFFFu;  // [SkDraw] telemetry
    uint32_t dbgNullMat = 0;   // [SKNULLMAT] batches skipped this call (no material / no set this frame)
    uint64_t idxSum = 0;   // [GBSPAN] submitted indices this call (draws = dbgSubmitted)
    uint32_t vbBinds = 0, ibBinds = 0, matBinds = 0;   // [SKDRAW-STAGE0] realized binds this call
    BufferHandle lastVB = INVALID_BUFFER;
    BufferHandle lastIB = INVALID_BUFFER;
    MaterialHandle lastMat = INVALID_MATERIAL;
    // [SKDRAW-STAGE0] FORCE1MAT: opaque-skinned only (dbgLayer==1) — bind the FIRST valid
    // material ONCE, then suppress all subsequent material rebinds (the transparent path,
    // dbgLayer==2, is deliberately EXCLUDED so its back-to-front alpha bind order is
    // untouched). Fallback path only; on desktop the opaque-skinned pass runs through
    // drawIndirectGroupList (collapsed by the buildIndirectGroups material override).
    const bool force1 = _skinForce1Mat && bindMaterials && (dbgLayer == 1);
    bool forcedMatBound = false;

    for (const auto& batch : batches) {
        auto* vb = _resources.getBuffer(batch.vertexBuffer);
        auto* ib = _resources.getBuffer(batch.indexBuffer);
        if (!vb || !ib) { dbgNullBuf++; continue; }
        if (vqForeignSkinnedVB(batch.vertexBuffer, vb)) continue;   // VQUANT guard: a hole, never a shard
        const bool packed=vb->position16.reference[3]!=0;
        const VkPipeline wanted=dbgLayer==2 ? (packed?_deferred.skinnedForwardPipeline16():_deferred.skinnedForwardPipeline())
            : dbgLayer==1 ? (packed?_deferred.skinnedGbufPipeline16():_deferred.skinnedGbufPipeline())
            : (packed?_shadow.skinnedPipeline16():_shadow.skinnedPipeline());
        if(wanted!=lastSkinPipeline){vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,wanted);lastSkinPipeline=wanted;}
        if (batch.indexCount == 0) dbgEmptyIdx++;            // [SkDraw] submitted-but-empty (zero-index) face submesh?
        else if (batch.indexCount < dbgMinNZ) dbgMinNZ = batch.indexCount;

        if (batch.vertexBuffer != lastVB) {
            VkDeviceSize offset = (vb->isAtlasSuballoc) ?
                static_cast<VkDeviceSize>(vb->atlasOffset) : 0;
            VkBuffer bindVB = vb->buffer;
            if (skinVqProbeEnabled()) vqProbeTwinBind(batch.vertexBuffer, bindVB, offset);   // VQUANT probe
            vkCmdBindVertexBuffers(cmd, 0, 1, &bindVB, &offset);
            lastVB = batch.vertexBuffer;
            vbBinds++;
        }

        if (batch.indexBuffer != lastIB) {
            VkIndexType idxType = batch.index32 ? VK_INDEX_TYPE_UINT32 : VK_INDEX_TYPE_UINT16;
            vkCmdBindIndexBuffer(cmd, ib->buffer, 0, idxType);
            lastIB = batch.indexBuffer;
            ibBinds++;
        }

        if (force1) {
            // Bind the first valid material once; every later material collapses to it.
            if (!forcedMatBound) {
                auto* mat = _resources.getMaterial(batch.material);
                if (mat) {
                    _resources.validateMaterialTextures(mat, _currentFrame);
                    if (mat->descriptorSet[_currentFrame] != VK_NULL_HANDLE) {
                        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                                layout, 1, 1, &mat->descriptorSet[_currentFrame], 0, nullptr);
                        matBinds++;
                        forcedMatBound = true;
                    }
                }
            }
        } else if (bindMaterials && (batch.material != lastMat || batch.material == INVALID_MATERIAL)) {
            // [SKNULLMAT] same set-1 guard as drawBatchList (06-15 device-lost fix): a
            // batch whose material is gone (generation-checked null) or has no
            // descriptor this frame is SKIPPED, never drawn with the previous batch's
            // set 1. lastMat moves only on a real bind, so a later batch of the same
            // dead material is checked (and skipped) again.
            auto* mat = _resources.getMaterial(batch.material);
            if (!mat) { dbgNullMat++; continue; }
            _resources.validateMaterialTextures(mat, _currentFrame);
            if (mat->descriptorSet[_currentFrame] == VK_NULL_HANDLE) { dbgNullMat++; continue; }
            vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                    layout, 1, 1, &mat->descriptorSet[_currentFrame], 0, nullptr);
            matBinds++;
            lastMat = batch.material;
        }

        vkCmdDrawIndexed(cmd, batch.indexCount, 1,
                         batch.firstIndex, batch.vertexOffset, batch.firstInstance);
        dbgSubmitted++;
        idxSum += batch.indexCount;   // [GBSPAN] one instance per draw on this path
    }
    if (bindCounts) { bindCounts->vbBinds = vbBinds; bindCounts->ibBinds = ibBinds; bindCounts->matBinds = matBinds;
                      bindCounts->indices = idxSum; bindCounts->draws = dbgSubmitted; }
    // [SkDraw] received-vs-submitted telemetry (2026-06-06 missing-head hunt): per
    // render layer (1=opaque/gbuffer, 2=transparent/forward, 0=shadow) how many skinned
    // batches were actually issued to the GPU vs dropped at the null-buffer guard.
    // Cross-reference [JointSkip] batchedOp/batchedTr: if the face (mesh-head =>
    // transparent, BoM-body-face => opaque) is RECEIVED + BATCHED but submitted is
    // short, the engine drops it HERE (stale/freed buffer handle => nullBufSkip). If
    // submitted == batched yet the face is invisible, the draw IS issued => the loss is
    // downstream in the shader/material (alpha discard or wrong descriptor).
    // [TELPHASE R5b] site 71, P=120 (was residue 0). One id for every dbgLayer, so all
    // layers of a frame still print together exactly as before.
    if (dbgLayer != 0 && telphase::due(120, 71, _frameCount.load(std::memory_order_relaxed))) {
        fprintf(stdout, "[SkDraw] layer=%d batches=%zu submitted=%u nullBufSkip=%u emptyIdx=%u minNonZeroIdx=%u nullMatSkip=%u\n",
                dbgLayer, batches.size(), dbgSubmitted, dbgNullBuf, dbgEmptyIdx,
                (dbgMinNZ == 0xFFFFFFFFu ? 0u : dbgMinNZ), dbgNullMat);
        fflush(stdout);
    }
}

// ── [HIZNP] record one false-occlusion (= one draw the near-point fix saves) ──────
// Called when the CENTRE verdict said "occluded" and the sphere's near point says
// "visible". `culledCf` is master's 3-frame rule applied to the centre verdict —
// exact on the retreat arm, counterfactual on the fixed arm (this arm's pyramid is
// not master's, because it draws more). Bins by camera distance; owner's band = bin 1.
void VulkanEngine::hizNPRecord(uint64_t key, const HiZSystem::NearPointOracle& o, bool culledCf) {
    _hizNPSav++;
    const int b = (o.dist < 20.0f) ? 0 : (o.dist < 50.0f) ? 1 : (o.dist < 128.0f) ? 2 : 3;
    _hizNPBin[b]++;
    if (culledCf) { _hizNPSavCull++; _hizNPCBin[b]++; }

    /* [CACHE-CAP] discipline (memory/project_memstorm_tripwire_2026-07-03.md): keyed on
     * draw identity and can churn. Cap it, and make the reset LOUD via
     * _hizNPRecurCleared on the [HIZNP-TOP] line so a cleared map is never read as a
     * quiet one. */
    if (_hizNPRecur.size() > 200000) { _hizNPRecur.clear(); _hizNPRecurCleared++; }

    auto& r = _hizNPRecur[key];
    r.frames++;
    if (culledCf) r.culledFrames++;
    r.lastDist     = o.dist;
    r.lastNdcZ     = o.ndcZ;
    r.lastNdcZNear = o.ndcZNear;
    r.lastPyr      = o.pyramidDepth;
}

// [BLINKSET] record ONE draw the Hi-Z stage is about to remove. `idx` is the draw's
// index in the PRE-cull list: std::remove_if evaluates the predicate on elements in
// ascending order and only ever writes to positions it has already read, so the address
// of the element handed to the predicate is still its original slot — which is what makes
// the parallel lid/hash arrays joinable here. Screen position is computed from the same
// viewProj the occlusion test used, so a record's (px,py) is directly comparable to a
// pixel in the blink-catcher BMP once scaled by (640/w, 360/h).
void VulkanEngine::blinkSetNote(std::vector<BlinkRec>& out, const DrawCommand& cmd, size_t idx,
                                const std::vector<uint32_t>& lids, const std::vector<uint32_t>& hashes,
                                const float viewProj[16], const float camPos[3],
                                const HiZSystem::NearPointOracle& o) {
    if (out.size() >= 512) return;   // hard cap: this prints to stdout on the render thread
    BlinkRec r{};
    // [WALLSFIX] the actual comparison, so a row can be adjudicated rather than guessed at.
    r.ndcZ = o.ndcZ; r.ndcZNear = o.ndcZNear;
    r.pyrCentre = o.pyrCentre; r.pyrDepth = o.pyramidDepth; r.mip = o.mipLevel;
    r.lid   = (idx < lids.size())   ? lids[idx]   : 0xFFFFFFFFu;
    r.hash  = (idx < hashes.size()) ? hashes[idx] : 0u;
    r.idx   = static_cast<uint32_t>(idx);
    r.indexCount = cmd.indexCount;
    r.material   = static_cast<uint32_t>(cmd.material);
    r.wc[0] = cmd.worldCenter[0]; r.wc[1] = cmd.worldCenter[1]; r.wc[2] = cmd.worldCenter[2];
    r.radius = cmd.worldRadius;
    const float dx = cmd.worldCenter[0] - camPos[0];
    const float dy = cmd.worldCenter[1] - camPos[1];
    const float dz = cmd.worldCenter[2] - camPos[2];
    r.dist = sqrtf(dx*dx + dy*dy + dz*dz);
    // column-major viewProj: clip[row] = sum_col vp[col*4+row] * v[col]
    float clip[4];
    for (int row = 0; row < 4; row++) {
        clip[row] = viewProj[0*4+row]*cmd.worldCenter[0]
                  + viewProj[1*4+row]*cmd.worldCenter[1]
                  + viewProj[2*4+row]*cmd.worldCenter[2]
                  + viewProj[3*4+row];
    }
    if (clip[3] > 1e-6f) {
        const float invW = 1.0f / clip[3];
        const float W = static_cast<float>(_swapchain.renderExtent().width);
        const float H = static_cast<float>(_swapchain.renderExtent().height);
        r.px = (clip[0]*invW * 0.5f + 0.5f) * W;
        r.py = (clip[1]*invW * 0.5f + 0.5f) * H;
        // screen radius: project the sphere radius at the same depth (0.5*H*r/(dist*tanHalfFov))
        // approximated from the projection's y scale, viewProj row 1 col 1 is not directly
        // usable post-multiply, so use the clip-space delta of a radius offset in world Y.
        float clipR[4];
        for (int row = 0; row < 4; row++) {
            clipR[row] = viewProj[0*4+row]*cmd.worldCenter[0]
                       + viewProj[1*4+row]*(cmd.worldCenter[1] + cmd.worldRadius)
                       + viewProj[2*4+row]*cmd.worldCenter[2]
                       + viewProj[3*4+row];
        }
        if (clipR[3] > 1e-6f) r.pr = fabsf((clipR[1]/clipR[3] - clip[1]*invW) * 0.5f * H);
    } else {
        r.px = -1.0f; r.py = -1.0f; r.pr = 0.0f;   // behind camera
    }
    out.push_back(r);
}

void VulkanEngine::buildTerrainShadowGroups() {
    _terrainShadowIndirectGroups.clear();
    if (!_shadowDirty || !_supportsMultiDrawIndirect || !_terrainShadowGroup) return;

    // The flat terrain path always binds UINT32. Refuse grouping rather than changing
    // index interpretation if malformed input ever reaches this terrain-only list.
    for (const auto& batch : _terrainShadowBatches)
        if (!batch.index32) return;

    // buildIndirectGroups truncates at arena capacity. Terrain must be transactional:
    // an empty group list selects the byte-identical flat fallback instead of dropping
    // a tail of draws, and building last preserves all higher-priority skinned commands.
    if (_terrainShadowBatches.size() > MAX_TRANSFORMS - _indirectCommandCount) return;
    buildIndirectGroups(_terrainShadowBatches, _terrainShadowIndirectGroups);
    // [TELPHASE R5b] site 72, P=240 (was residue 0). NEGATED gate: `due` replaces the
    // `== 0` test in place, so the early-out still skips every non-due frame. The
    // `_frameCount != 0` forced-first clause is preserved verbatim (one extra emission
    // per process, at frame 0). `_frameCount` converts to uint64_t implicitly, exactly
    // as the original `%` and `!=` did -- same loads, same order.
    if (!telphase::due(240, 72, _frameCount) && _frameCount != 0) return;

    VkDrawIndexedIndirectCommand* commands =
        static_cast<VkDrawIndexedIndirectCommand*>(_resources.indirectBufferMapped());
    bool countOK = true, signatureOK = true, stateOK = true;
    auto verify = [&]() {
        uint64_t commandCount = 0;
        uint32_t expectedCommand = _terrainShadowIndirectGroups.empty()
            ? _indirectCommandCount : _terrainShadowIndirectGroups.front().firstCommand;
        size_t batchIndex = 0;
        stateOK = true;
        for (const auto& group : _terrainShadowIndirectGroups) {
            if (group.firstCommand != expectedCommand || group.commandCount == 0) stateOK = false;
            for (uint32_t j = 0; j < group.commandCount; j++) {
                if (batchIndex >= _terrainShadowBatches.size()) {
                    stateOK = false;
                    break;
                }
                const auto& batch = _terrainShadowBatches[batchIndex++];
                auto* vb = _resources.getBuffer(batch.vertexBuffer);
                auto* ib = _resources.getBuffer(batch.indexBuffer);
                const VkDeviceSize bindOffset = vb && vb->isAtlasSuballoc
                    ? static_cast<VkDeviceSize>(vb->atlasOffset) : 0;
                if (group.vertexBuffer != batch.vertexBuffer ||
                    group.indexBuffer != batch.indexBuffer ||
                    group.realVertexBuffer != (vb ? vb->buffer : VK_NULL_HANDLE) ||
                    group.realIndexBuffer != (ib ? ib->buffer : VK_NULL_HANDLE) ||
                    group.vertexBindOffset != bindOffset ||
                    group.material != INVALID_MATERIAL || !group.index32 || group.atlasMerged)
                    stateOK = false;
            }
            commandCount += group.commandCount;
            expectedCommand += group.commandCount;
        }
        countOK = commandCount == _terrainShadowBatches.size() &&
                  batchIndex == _terrainShadowBatches.size();
        signatureOK = countOK;
        if (signatureOK && !_terrainShadowBatches.empty()) {
            const uint32_t firstCommand = _terrainShadowIndirectGroups.front().firstCommand;
            for (size_t i = 0; i < _terrainShadowBatches.size(); i++) {
                const auto& batch = _terrainShadowBatches[i];
                const auto& cmd = commands[firstCommand + static_cast<uint32_t>(i)];
                if (cmd.indexCount != batch.indexCount ||
                    cmd.instanceCount != batch.instanceCount ||
                    cmd.firstIndex != batch.firstIndex ||
                    cmd.vertexOffset != batch.vertexOffset ||
                    cmd.firstInstance != batch.firstInstance) {
                    signatureOK = false;
                    break;
                }
            }
        }
        return countOK && signatureOK && stateOK;
    };

    const bool baselineOK = verify();
    bool oracleOK = baselineOK;
    if (_terrainShadowGroupNegctl && !_terrainShadowIndirectGroups.empty()) {
        const uint32_t negCommand = _terrainShadowIndirectGroups.front().firstCommand;
        const uint32_t negSaved = commands[negCommand].instanceCount;
        commands[negCommand].instanceCount = negSaved == 0 ? 1 : 0;
        const bool injectedOK = verify();
        commands[negCommand].instanceCount = negSaved;
        const bool restoredOK = verify();
        const bool negctlFired = baselineOK && !injectedOK && restoredOK;
        oracleOK = baselineOK && restoredOK;
        if (negctlFired) _terrainShadowGroupNegctlHits++;
        fprintf(stdout, "[TSHADOW-GRP-NEGCTL] frame=%llu fired=%d cumHits=%u\n",
                static_cast<unsigned long long>(_frameCount), negctlFired ? 1 : 0,
                _terrainShadowGroupNegctlHits);
    }
    _terrainShadowGroupOracleFired++;
    _terrainShadowGroupOracleMism += !oracleOK;
    fprintf(stdout,
            "[TSHADOW-GRP-ORACLE] frame=%llu fired=%u mism=%u cumMism=%u "
            "(drawCount=%d signature=%d state=%d) draws=%zu groups=%zu\n",
            static_cast<unsigned long long>(_frameCount), _terrainShadowGroupOracleFired,
            oracleOK ? 0u : 1u, _terrainShadowGroupOracleMism,
            countOK ? 1 : 0, signatureOK ? 1 : 0, stateOK ? 1 : 0,
            _terrainShadowBatches.size(), _terrainShadowIndirectGroups.size());
}

// P4b: Convert batch vector into indirect commands + groups
void VulkanEngine::buildIndirectGroups(const std::vector<DrawBatch>& batches,
                                        std::vector<IndirectGroup>& outGroups,
                                        bool allowForce1Mat,
                                        bool ignoreMaterial,
                                        bool mergeAtlas) {
    buildIndirectGroupsImpl(&batches, nullptr, outGroups, SkinnedGroupLane::All,
                            allowForce1Mat, ignoreMaterial, mergeAtlas);
}

void VulkanEngine::buildIndirectGroups(const std::vector<SkinnedDrawBatch>& batches,
                                        std::vector<IndirectGroup>& outGroups,
                                        SkinnedGroupLane lane,
                                        bool allowForce1Mat,
                                        bool ignoreMaterial,
                                        bool mergeAtlas) {
    buildIndirectGroupsImpl(nullptr, &batches, outGroups, lane,
                            allowForce1Mat, ignoreMaterial, mergeAtlas);
}

void VulkanEngine::buildIndirectGroupsImpl(const std::vector<DrawBatch>* drawBatches,
                                            const std::vector<SkinnedDrawBatch>* skinnedBatches,
                                            std::vector<IndirectGroup>& outGroups,
                                            SkinnedGroupLane lane,
                                            bool allowForce1Mat,
                                            bool ignoreMaterial,
                                            bool mergeAtlas) {
    outGroups.clear();
    const size_t batchCount = drawBatches ? drawBatches->size() : skinnedBatches->size();
    if (batchCount == 0) return;

    struct BatchView {
        BufferHandle vertexBuffer;
        BufferHandle indexBuffer;
        MaterialHandle material;
        uint32_t firstIndex;
        uint32_t indexCount;
        int32_t vertexOffset;
        uint32_t firstInstance;
        uint32_t instanceCount;
        bool index32;
    };
    auto readBatch = [&](size_t i) -> BatchView {
        if (drawBatches) {
            const auto& b = (*drawBatches)[i];
            return {b.vertexBuffer, b.indexBuffer, b.material, b.firstIndex, b.indexCount,
                    b.vertexOffset, b.firstInstance, b.instanceCount, b.index32};
        }
        const auto& b = (*skinnedBatches)[i];
        const uint32_t instanceCount =
            (lane == SkinnedGroupLane::XmatMerged && b.xmatNotReady) ? 0u : 1u;
        return {b.vertexBuffer, b.indexBuffer, b.material, b.firstIndex, b.indexCount,
                b.vertexOffset, b.firstInstance, instanceCount, b.index32};
    };
    auto includeBatch = [&](size_t i) {
        if (!skinnedBatches || lane == SkinnedGroupLane::All) return true;
        const auto& b = (*skinnedBatches)[i];
        const bool overflow = b.xmatOverflow && !b.xmatNotReady;
        return lane == SkinnedGroupLane::XmatOverflow ? overflow : !overflow;
    };

    VkDrawIndexedIndirectCommand* indirectCmds =
        static_cast<VkDrawIndexedIndirectCommand*>(_resources.indirectBufferMapped());

    // [SKDRAW-STAGE0] FORCE1MAT: for the opaque-skinned list only (allowForce1Mat),
    // override the material term of the group key with ONE constant so material never
    // breaks a group and every group carries a single valid material → drawIndirectGroupList
    // then binds set 1 exactly once. Pick the FIRST batch whose descriptor is live so the
    // NRRETAIN guard (drawIndirectGroupList) passes for every group (else the whole pass is
    // skipped and gbufSkinnedMs collapses to a MISLEADING ~0). VB/IB terms are left intact
    // (this probe isolates MATERIAL state-change cost only, not vertex/fill).
    const bool force1 = allowForce1Mat && _skinForce1Mat;
    if (force1 && _jcdCapture) _jcdCapture->spoil();   // [JSSBO-CD] forcedMat reads per-frame descriptor state
    MaterialHandle forcedMat = INVALID_MATERIAL;
    if (force1) {
        for (size_t i = 0; i < batchCount; i++) {
            if (!includeBatch(i)) continue;
            const BatchView b = readBatch(i);
            auto* m = _resources.getMaterial(b.material);
            if (m && m->descriptorSet[_currentFrame] != VK_NULL_HANDLE) { forcedMat = b.material; break; }
        }
        if (forcedMat == INVALID_MATERIAL) {
            for (size_t i = 0; i < batchCount; i++) {
                if (includeBatch(i)) { forcedMat = readBatch(i).material; break; }
            }
        }
    }

    for (size_t i = 0; i < batchCount; i++) {
        if (!includeBatch(i)) continue;
        if (_indirectCommandCount >= MAX_TRANSFORMS) { if (_jcdCapture) _jcdCapture->spoil(); break; }
        const BatchView batch = readBatch(i);

        auto* vb = _resources.getBuffer(batch.vertexBuffer);
        auto* ib = _resources.getBuffer(batch.indexBuffer);
        const uint32_t indexSize = batch.index32 ? 4u : 2u;
        if (skinnedBatches && vb && vqForeignSkinnedVB(batch.vertexBuffer, vb)) {   // VQUANT guard (skinned lists only): a hole, never a shard
            if (_jcdCapture) _jcdCapture->spoil();   // [JSSBO-CD] keep its counter + log truthful: never replay
            continue;
        }
        const bool atlasMerged = mergeAtlas && _vbMerge && vb && ib &&
                                 vb->isAtlasSuballoc &&
                                 (!ib->isAtlasSuballoc || (ib->atlasOffset % indexSize) == 0);
        const VkDeviceSize vertexBindOffset = atlasMerged
            ? static_cast<VkDeviceSize>(vb->atlasOffset % vb->vertexStride())
            : (vb && vb->isAtlasSuballoc ? static_cast<VkDeviceSize>(vb->atlasOffset) : 0);
        const VkBuffer realVB = vb ? vb->buffer : VK_NULL_HANDLE;
        const VkBuffer realIB = ib ? ib->buffer : VK_NULL_HANDLE;

        // [SKMERGE-XMAT] merged lane: the material NEVER breaks a group and the
        // group carries INVALID_MATERIAL (drawn with bindMaterials=false — material
        // state rides the per-draw record, set 1 untouched).
        const MaterialHandle effMat = ignoreMaterial ? INVALID_MATERIAL
                                    : (force1 ? forcedMat : batch.material);

        // Write VkDrawIndexedIndirectCommand
        VkDrawIndexedIndirectCommand& cmd = indirectCmds[_indirectCommandCount];
        const int32_t cmdVertexOffset = batch.vertexOffset + (atlasMerged
            ? static_cast<int32_t>(vb->atlasOffset / vb->vertexStride()) : 0);
        cmd.indexCount = batch.indexCount;
        cmd.instanceCount = batch.instanceCount;
        cmd.firstIndex = batch.firstIndex;
        cmd.vertexOffset = cmdVertexOffset;
        cmd.firstInstance = batch.firstInstance;
        // [JSSBO-CD] template of this command (from locals, never read back from the mapped arena)
        if (_jcdCapture) _jcdCapture->captureCmd(batch.indexCount, batch.instanceCount, batch.firstIndex, cmdVertexOffset, i);
        if(vb && vb->position16.reference[3]) {
            if (_jcdCapture) _jcdCapture->spoil();   // a per-frame, per-FIF side write the replay does not make
            _resources.skinPosition16.mapped(_currentFrame)[batch.firstInstance].reference[2] = atlasMerged ? vb->atlasOffset/vb->vertexStride() : 0;
        }
        if (atlasMerged) {
            const int64_t legacyByte = static_cast<int64_t>(vb->atlasOffset) +
                static_cast<int64_t>(batch.vertexOffset) * vb->vertexStride();
            const int64_t mergedByte = static_cast<int64_t>(vertexBindOffset) +
                static_cast<int64_t>(cmd.vertexOffset) * vb->vertexStride();
            if (legacyByte != mergedByte) {
                _vbMergeAddressMismFrame++;
                _vbMergeAddressMismCum++;
                _skMergeOracleMism++;
                if (_jcdCapture) _jcdCapture->spoil();   // [JSSBO-CD] keep today's counter firing every frame
            }
        }

        // Check if we can extend the current group (same bound state)
        if (!outGroups.empty()) {
            IndirectGroup& prev = outGroups.back();
            const bool sameBuffers = atlasMerged
                ? (prev.atlasMerged && prev.realVertexBuffer == realVB &&
                   prev.realIndexBuffer == realIB && prev.vertexBindOffset == vertexBindOffset)
                : (!prev.atlasMerged && prev.vertexBuffer == batch.vertexBuffer &&
                   prev.indexBuffer == batch.indexBuffer);
            if (sameBuffers && prev.position16 == (vb && vb->position16.reference[3]) &&
                prev.material == effMat &&
                prev.index32 == batch.index32 &&
                prev.firstCommand + prev.commandCount == _indirectCommandCount) {
                prev.commandCount++;
                prev.indexSum += static_cast<uint64_t>(batch.indexCount) * batch.instanceCount;   // [GBSPAN]
                _indirectCommandCount++;
                continue;
            }
        }

        // New group
        IndirectGroup group;
        group.vertexBuffer = batch.vertexBuffer;
        group.indexBuffer = batch.indexBuffer;
        group.realVertexBuffer = realVB;
        group.realIndexBuffer = realIB;
        group.vertexBindOffset = vertexBindOffset;
        group.material = effMat;
        group.firstCommand = _indirectCommandCount;
        group.commandCount = 1;
        group.index32 = batch.index32;
        group.atlasMerged = atlasMerged;
        group.position16 = vb && vb->position16.reference[3];
        group.indexSum = static_cast<uint64_t>(batch.indexCount) * batch.instanceCount;   // [GBSPAN]
        outGroups.push_back(group);

        _indirectCommandCount++;
    }
}

// P4b: Draw using indirect commands with state-change skipping
// Atlas-aware: canonical handles from sortAndBatchDrawList ensure atlas draws don't retrigger binding.
void VulkanEngine::drawIndirectGroupList(VkCommandBuffer cmd, VkPipelineLayout layout,
                                          const std::vector<IndirectGroup>& groups, bool bindMaterials,
                                          SkDrawBindCounts* bindCounts,
                                          VkPipeline noCullPipeline, VkPipeline backCullPipeline,
                                          VkPipeline skinnedPipeline, VkPipeline skinnedPackedPipeline) {
    VkBuffer lastVB = VK_NULL_HANDLE;
    VkBuffer lastIB = VK_NULL_HANDLE;
    VkDeviceSize lastVBOffset = ~VkDeviceSize{0};
    MaterialHandle lastMat = INVALID_MATERIAL;
    bool lastIndex32 = false;
    VkPipeline lastPipeline = noCullPipeline;
    uint32_t vbBinds = 0, ibBinds = 0, matBinds = 0;   // [SKDRAW-STAGE0] realized binds this call
    uint64_t idxSum = 0; uint32_t drawSum = 0;          // [GBSPAN] submitted indices / draws this call

    VkBuffer indirectBuf = _resources.indirectBuffer();
    constexpr uint32_t stride = sizeof(VkDrawIndexedIndirectCommand);

    for (const auto& group : groups) {
        auto* vb = _resources.getBuffer(group.vertexBuffer);
        auto* ib = _resources.getBuffer(group.indexBuffer);
        if (!vb || !ib) continue;

        // OPENGIRL_EOD_NRRETAIN device-lost fix (2026-06-15): when materials are
        // bound (set 1 = per-material descriptor), the gbuffer/forward pipeline
        // STATICALLY USES set 1. If a group's material handle is invalid (the C++
        // draw-builder emits g_fallbackMaterial==0 / INVALID_MATERIAL for a face
        // whose texture is not yet resident during fast-orbit cold-load) OR its
        // per-frame descriptor is VK_NULL_HANDLE, the set-1 bind below is skipped
        // — but issuing the indirect draw anyway runs the pipeline with set 1
        // UNBOUND => the shader samples an unbound descriptor => GPU fault / TDR
        // (VUID-vkCmdDrawIndexedIndirect-None-08600, observed in _a3devval.err.txt).
        // SKIP the draw instead. The legacy non-rigged + skinned paths always carry
        // valid (created-with-descriptors) materials, so they are never skipped;
        // this only drops the transient not-yet-loaded NRRETAIN faces (Haskell's
        // emit gated the same way — it never submits an unresolved material). The
        // face reappears next frame once its texture loads. lastMat is intentionally
        // NOT updated to the bad handle, so the next valid material still rebinds.
        auto* gm = bindMaterials ? _resources.getMaterial(group.material) : nullptr;
        if (bindMaterials) {
            if (!gm || gm->descriptorSet[_currentFrame] == VK_NULL_HANDLE)
                continue;
        }

        if(skinnedPipeline){const VkPipeline wanted=group.position16?skinnedPackedPipeline:skinnedPipeline;
            if(wanted!=lastPipeline){vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,wanted);lastPipeline=wanted;}}

        // G2B-B MDI uses the already material-homogeneous group boundary. The
        // command span and group sequence are untouched.
        if (gm && noCullPipeline != VK_NULL_HANDLE && backCullPipeline != VK_NULL_HANDLE) {
            const VkPipeline wanted = materialUsesPbrBackfaceCull(
                gm->params, _pbrCullEnabled) ? backCullPipeline : noCullPipeline;
            if (wanted != lastPipeline) {
                vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, wanted);
                lastPipeline = wanted;
            }
            if (gm->params.isPBR) {
                auto& population = gm->params.doubleSided
                    ? _pbrCullDoubleCum : _pbrCullSingleCum;
                population.fetch_add(group.commandCount, std::memory_order_relaxed);
            }
        }

        const VkBuffer realVB = group.realVertexBuffer != VK_NULL_HANDLE
            ? group.realVertexBuffer : vb->buffer;
        const VkBuffer realIB = group.realIndexBuffer != VK_NULL_HANDLE
            ? group.realIndexBuffer : ib->buffer;
        VkBuffer bindVB = realVB;
        VkDeviceSize bindOffset = group.vertexBindOffset;
        // VQUANT probe (diagnostic): a reference re-render binds the skinned VB's legacy twin.
        if (skinVqProbeEnabled() && vb->skinnedVerts) vqProbeTwinBind(group.vertexBuffer, bindVB, bindOffset);
        if (bindVB != lastVB || bindOffset != lastVBOffset) {
            vkCmdBindVertexBuffers(cmd, 0, 1, &bindVB, &bindOffset);
            lastVB = bindVB;
            lastVBOffset = bindOffset;
            vbBinds++;
        }

        if (realIB != lastIB || group.index32 != lastIndex32) {
            VkIndexType idxType = group.index32 ? VK_INDEX_TYPE_UINT32 : VK_INDEX_TYPE_UINT16;
            vkCmdBindIndexBuffer(cmd, realIB, 0, idxType);
            lastIB = realIB;
            lastIndex32 = group.index32;
            ibBinds++;
        }

        if (bindMaterials && group.material != lastMat) {
            auto* mat = _resources.getMaterial(group.material);
            if (mat) {
                _resources.validateMaterialTextures(mat, _currentFrame);
                if (mat->descriptorSet[_currentFrame] != VK_NULL_HANDLE) {
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            layout, 1, 1, &mat->descriptorSet[_currentFrame], 0, nullptr);
                    matBinds++;
                }
            }
            lastMat = group.material;
        }

        VkDeviceSize offset = static_cast<VkDeviceSize>(group.firstCommand) * stride;
        JR_HOOK(
            if(_gpuCullingEnabled)jr::gap(32,jr::bits(indirectBuf),offset);
            else {
                auto* mapped=static_cast<const VkDrawIndexedIndirectCommand*>(_resources.indirectBufferMapped());
                if(!mapped || group.firstCommand>_indirectCommandCount ||
                   group.commandCount>_indirectCommandCount-group.firstCommand)jr::gap(33,offset,group.commandCount);
                else for(uint32_t i=0;i<group.commandCount;i++){
                    auto r=jr::record(JR_INDIRECT_BYTES);r.command=jr::bits(cmd);r.commandGeneration=jr::generation(r.command);
                    if(r.commandGeneration)r.valid|=JR_V_COMMAND;
                    r.data[0]=jr::bits(indirectBuf);r.data[1]=offset+uint64_t(i)*stride;r.data[2]=stride;
                    memcpy(&r.data[3],&mapped[group.firstCommand+i],sizeof(VkDrawIndexedIndirectCommand));
                    jr::emit(r);
                }
            }
        );
        vkCmdDrawIndexedIndirect(cmd, indirectBuf, offset, group.commandCount, stride);
        idxSum += group.indexSum; drawSum += group.commandCount;   // [GBSPAN]
    }
    if (bindCounts) { bindCounts->vbBinds = vbBinds; bindCounts->ibBinds = ibBinds; bindCounts->matBinds = matBinds;
                      bindCounts->indices = idxSum; bindCounts->draws = drawSum; }
}

// S25: Wait the current frame's fence and set ResourceManager frame index.
// Called by shim BEFORE texture uploads / material resolution so that:
//   1. The staging pool slot for _currentFrame is guaranteed free (fence waited)
//   2. Descriptor writes via updateMaterial target the correct frame (VUID-03047 fix)
// If not called externally, endFrame() calls it automatically.
void VulkanEngine::prepareFrame() {
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::enterSlot(_currentFrame));
#endif

    // [FSPAN] 2026-08-11: end-to-end span of this call, so the per-mechanism spans below
    // tile to it by construction and the Haskell residual isolates only bracket overhead.
    LARGE_INTEGER fspanFreq, fspanT0, fspanAfterHandoff;
    QueryPerformanceFrequency(&fspanFreq);
    QueryPerformanceCounter(&fspanT0);
    const double fspanToMs = 1000.0 / static_cast<double>(fspanFreq.QuadPart);
    // Reset every call: an early return must publish honest zeros rather than carry the
    // previous frame's spans forward (the carry is how the legacy column acquired its lag).
    _fspanHandoffMs = 0.0f; _fspanFenceMs = 0.0f;
    _fspanAtlasMs = 0.0f;   _fspanOtherMs = 0.0f;
    if (_fspanNegctl < 0) {
        const char* ne = og_getenv("OPENGIRL_FSPAN_NEGCTL");
        _fspanNegctl = (ne && ne[0] == '1') ? 1 : 0;
        if (_fspanNegctl) {
            fprintf(stdout, "[FSPAN-NEGCTL] ARMED -- atlasDrain reported as 0 without "
                            "folding into prepOther; tiling residual must go non-zero\n");
            fflush(stdout);
        }
    }
    fspanAfterHandoff = fspanT0;

    if (_engineThreadDepth == 2 && !g_isEngineFrameThread) {
        engineThreadHandoff("prepareFrame");
        QueryPerformanceCounter(&fspanAfterHandoff);
        _fspanHandoffMs = static_cast<float>(
            (fspanAfterHandoff.QuadPart - fspanT0.QuadPart) * fspanToMs);
        _engSkipFrame = !recoverFrameBoundary();
        // [SKIPTEX] a skipped caller frame selects no ResourceManager slot below: no texture batch may start
        // on it (see ResourceManager::createTextureBatch). PIN_RENDER: caller thread, set on every depth-2 frame.
        _resources.setCallerFrameSkipped(_engSkipFrame);
        if (_engSkipFrame) return;
    }
    if (_framePrepared) {
        // Depth-1 calls prepareFrame once from the caller before texture/material
        // production, then again in endFrameBody before recording. Preserve
        // same-frame visibility by consuming operations queued between those
        // calls; the slot was already fence-retired and selected below.
        _resources.drainQueuedMaterialOperations();
        _resources.drainPendingDescriptorRewrites();
        // [FSPAN] this path is pure prepOther work (no join, no fence, no atlas drain).
        {
            LARGE_INTEGER fspanT1;
            QueryPerformanceCounter(&fspanT1);
            _fspanOtherMs = static_cast<float>(
                (fspanT1.QuadPart - fspanAfterHandoff.QuadPart) * fspanToMs);
        }
        return;
    }

    // Prior frame aborted before command submission: only an unrecorded source
    // can be cancelled here. Recorded/uncertain tickets await proven idle.
    _shadowTickets.cancelUnrecorded();

    // FENCE-DIAG: measure actual fence wait time
    LARGE_INTEGER fenceQpcA, fenceQpcB, fenceQpcFreq;
    QueryPerformanceFrequency(&fenceQpcFreq);
    QueryPerformanceCounter(&fenceQpcA);

    // [NFLIGHT] in-flight census -- see vk_engine.h. Count slots whose fence has not yet
    // signalled; that is how many frames the GPU still owns at this instant.
    {
        uint32_t inFlight = 0;
        for (int f = 0; f < MAX_FRAMES_IN_FLIGHT; ++f) {
            if (_inFlightFences[f] != VK_NULL_HANDLE &&
                vkGetFenceStatus(_ctx.device, _inFlightFences[f]) == VK_NOT_READY) {
                ++inFlight;
            }
        }
        ++_nflightCensus[inFlight];
        if (inFlight > _nflightMaxSeen) _nflightMaxSeen = inFlight;
    }

    // Check fence status without waiting first
    VkResult fenceStatus = vkGetFenceStatus(_ctx.device, _inFlightFences[_currentFrame]);

    LARGE_INTEGER fenceQpcCheck;
    QueryPerformanceCounter(&fenceQpcCheck);

    VkResult fenceResult = vkWaitForFences(_ctx.device, 1, &_inFlightFences[_currentFrame], VK_TRUE, UINT64_MAX);
    if (fenceResult == VK_SUCCESS) {   // [UAF-WIT] everything this slot last submitted has retired
        const uint64_t s = _uafSlotStamp[_currentFrame].load(std::memory_order_acquire);
        for (uint64_t c = g_gpuCompletedStamp.load(std::memory_order_relaxed);
             s > c && !g_gpuCompletedStamp.compare_exchange_weak(c, s, std::memory_order_acq_rel); ) {}
    }
    _shadowTickets.fence(_currentFrame,fenceResult==VK_SUCCESS);
    if (fenceResult==VK_SUCCESS && _shadowCurrentSource &&
        !_shadowCurrentSource->current(scene_get_generation(),scene_get_transform_generation(),
            engine_shadow_pose_generation_native(),_resources.shadowResourceRevision(),
            engine_shadow_geometry_generation_native(),_shadowRangePolicy.objectEffective,_shadowRangePolicy.avatarEffective))
        _shadowCurrentSource.reset();
#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::fenceWait(_currentFrame,jr::bits(_inFlightFences[_currentFrame]),fenceResult));
    rp977::lifetimeTrace(30,{_currentFrame,rp977::traceBits(_inFlightFences[_currentFrame]),uint64_t(fenceResult)});
#endif


    QueryPerformanceCounter(&fenceQpcB);
    float fenceCheckMs = (float)(fenceQpcCheck.QuadPart - fenceQpcA.QuadPart) * 1000.0f / (float)fenceQpcFreq.QuadPart;
    float fenceWaitMs = (float)(fenceQpcB.QuadPart - fenceQpcCheck.QuadPart) * 1000.0f / (float)fenceQpcFreq.QuadPart;
    // C1 instrument fix (2026-07-29): publish the REAL wait. This value was computed here
    // and thrown away outside DIAG_ENABLED, while the CSV's fenceWaitMs column was fed from
    // endFrameBody()'s window -- which brackets an empty branch on the default depth=2 path.
    _fenceWaitMsSaved = fenceWaitMs;
    // [FSPAN] mechanism 2 of SS5.2, unlagged. Same value as _fenceWaitMsSaved, but read
    // back through getFenceSpans() live rather than via the last-completed-frame
    // FrameStats snapshot that lags the legacy fenceWaitMs column by one frame.
    _fspanFenceMs = fenceWaitMs;

    // [SUBMITLAT] 2026-08-11. fenceQpcCheck is t_waitStart and fenceQpcB is t_fenceSeen --
    // both already taken above for _fspanFenceMs, so this is pure bookkeeping and adds no
    // syscall. Stored into the slot BEFORE anything downstream in prepareFrame can advance
    // or overwrite it. The slot index is _currentFrame, the same slot whose fence just
    // cleared and whose _timestampPools entry readTimestampResults() is about to read;
    // _currentFrame does not advance until after this frame's submit (:8486/:8614/:9116),
    // so the submit stamp sitting in the slot is still frame F's, not a later frame's.
    // fenceWaitMs == (t_fenceSeen - t_waitStart) is exactly the quantity the tiling
    // identity (pre + exec + post - cpuToFence) must reproduce.
    _qpcFenceWaitStartSlot[_currentFrame] = fenceQpcCheck;
    _qpcFenceSeenSlot[_currentFrame]      = fenceQpcB;
#if DIAG_ENABLED
    if (fenceWaitMs > 50.0f || (_frameCount.load(std::memory_order_relaxed) % 30) == 0) {
        static FILE* fenceDiagFile = nullptr;
        if (!fenceDiagFile) fenceDiagFile = fopen("fence_diag.log", "a");
        if (fenceDiagFile) {
            fprintf(fenceDiagFile, "FENCE-DIAG frame=%llu slot=%u status=%d(pre-wait) wait=%.1fms check=%.1fms result=%d\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), _currentFrame,
                (int)fenceStatus, fenceWaitMs, fenceCheckMs, (int)fenceResult);
            fflush(fenceDiagFile);
        }
    }
#endif

    if (fenceResult == VK_ERROR_DEVICE_LOST) {
        // KVM switch can cause device lost on fence wait. Mark surface lost and bail.
        fprintf(stderr, "KVM recovery: vkWaitForFences returned VK_ERROR_DEVICE_LOST\n");
        noteDeviceLost("prepareFrame/vkWaitForFences");
        _framePrepared = true;  // prevent retry loop within same endFrame call
        return;
    }

    // No slot-owned resource may be reused after an unsuccessful wait.
    VK_CHECK(fenceResult);

    // P10E: Clean up staging buffers from the frame that used this slot last.
    // The fence we just waited on guarantees those commands are done.
    _resources.cleanupStagingBuffers(_currentFrame);
    // [ATLAS-ASYNC-STAGING W2] release mesh staging buffers whose async staging->atlas
    // copy retired with this slot's fence (recorded FRAMES_IN_FLIGHT frames ago). Same
    // fence guarantee as cleanupStagingBuffers above; no-op unless the async ride-along
    // is armed (OPENGIRL_ATLAS_ASYNC_STAGING).
    _resources.releaseRetiredAtlasStaging(_currentFrame);
    _resources.growAtlasIfNeeded(_frameCount.load(std::memory_order_relaxed));
    // [ATLAS-SHRINK] the other direction, same lane, interleaved tick (frame%8==4):
    // returns fully-free atlas chunks to the driver while the texture governor sheds.
    _resources.shrinkAtlasIfNeeded(_frameCount.load(std::memory_order_relaxed));

    // Session-17 Option E: advance destroy-queue frame counter + drain pending
    // material destroys. Order matters:
    //   1. advanceFrameForDestroyQueue() increments the counter to make current
    //      frame's deferred-destroys eligible (FIF-deferred by construction).
    //   2. drainPendingMaterialDestroy() runs vkFreeDescriptorSets on entries
    //      whose notBeforeFrameIdx <= current counter. The fence just waited on
    //      guarantees the FIF-N-1 frame's GPU work is complete, so any descriptors
    //      queued FRAMES_IN_FLIGHT frames ago are safe to free.
    _resources.advanceFrameForDestroyQueue();
    _resources.drainPendingMaterialDestroy();

    // Session-22 Variant B: mesh-buffer destroy queue (mirrors Option E shape
    // but for BufferHandles released by MeshBuffersC refcount→0). Same frame
    // boundary + same FIF-deferred guarantee. Separate queue keeps Option E
    // MaterialHandle typing clean; see engine/mesh_cache.h for details.
    SSBO_SPLIT(2, mesh_cache_advance_destroy_frame_impl());
    SSBO_SPLIT(2, mesh_cache_drain_pending_destroys_impl());
    // Warm-tier async rework: apply tier-transition finalize records whose copy
    // fence has passed (same FIF clock + depth as the destroy queue) — swap handles,
    // FIF-defer the old slots, finalize tier, release the queue retain. Ordered after
    // the destroy advance so it compares against the just-advanced g_destroy_frame_idx.
    SSBO_SPLIT(2, mesh_cache_drain_pending_tier_finalize_impl());

    // Static batching (71c914c): flush pending atlas staging copies. Mesh decode
    // threads queue staging→DEVICE_LOCAL copies; render thread flushes here after
    // fence wait, with VkMemoryBarrier (TRANSFER_WRITE → VERTEX_READ) ensuring data
    // visible before vertex/index reads. Ordered after destroys so freed buffer
    // handles cannot mask new uploads.
    // [FSPAN] mechanism 3 of SS5.2 -- THE ONE NEVER MEASURED. endSingleTimeCommands is a
    // submit followed by vkQueueWaitIdle, a FULL graphics-queue drain, executed here on the
    // render thread inside the gpFence bracket, once per 64 MB atlas chunk, whenever the
    // mesh-decode threads have queued staging copies. Bursty by construction and invisible
    // to every pre-existing counter.
    {
        LARGE_INTEGER fspanAtlasA, fspanAtlasB;
        QueryPerformanceCounter(&fspanAtlasA);
        _resources.processPendingAtlasCopies();
    // R7.1 2026-09-18: the r71_gpu_decimate_drain() call that used to sit here was
    // DELETED. The GPU grid-weld is worker-owned now: the decode worker submits and
    // waits on its own fence (see mesh_decimate_gpu.h), so prepareFrame must not touch
    // that path at all. Do not reintroduce a render-thread drain.
        QueryPerformanceCounter(&fspanAtlasB);
        _fspanAtlasMs = static_cast<float>(
            (fspanAtlasB.QuadPart - fspanAtlasA.QuadPart) * fspanToMs);
    }
    // [OQWIT PLANT] must-fire probe, DIAG ONLY (OPENGIRL_OQWIT_PLANT unset = never true): once, after the plant arms, ONE
    // empty one-shot through the real begin/endSingleTimeCommands, at the site where processPendingAtlasCopies above
    // already issues them on this thread. Its END goes stale, so the PLANT dump must read lane 0 INFLIGHT naming this line.
    if (gpufx::oqwitPlantProbeDue()) {
        VkCommandBuffer oqProbe = _ctx.beginSingleTimeCommands();
        _ctx.endSingleTimeCommands(oqProbe);
    }

    // Set ResourceManager frame index so staging pool and UBO double-buffering
    // use the correct slot for the frame we're about to render.
    _resources.setCurrentFrame(_currentFrame);
    // Inc-1 Step 3: apply complete caller operations in FIFO order while this
    // slot is retired, before command recording and before older per-slot work.
    _resources.drainQueuedMaterialOperations();
    // Apply descriptor/UBO refreshes deferred from earlier slots after queued
    // operations, so this slot receives the latest logical material state.
    _resources.drainPendingDescriptorRewrites();
    // [TEXANIM] per-frame texture animation: UV writes into this retired slot's UBOs (PIN_RENDER, C++ over POD).
    if (g_materialFrameHook) g_materialFrameHook();

    // S44: Mark Hi-Z staging buffer readable (GPU work from this frame slot is done)
    _hiZ.markStagingReadable(_currentFrame);

    // [FSPAN] close the tiling: prepOther is everything in prepareFrame that is not the
    // join, the fence, or the atlas drain -- staging cleanup, the destroy/tier drains,
    // setCurrentFrame, the queued-material and descriptor-rewrite drains, markStagingReadable.
    // Measured BY DIFFERENCE from the end-to-end span so the four spans sum to the call
    // exactly and the Haskell residual isolates only FFI/bracket overhead.
    {
        LARGE_INTEGER fspanT1;
        QueryPerformanceCounter(&fspanT1);
        const double totalMs = (fspanT1.QuadPart - fspanT0.QuadPart) * fspanToMs;
        double other = totalMs - _fspanHandoffMs - _fspanFenceMs - _fspanAtlasMs;
        if (_fspanNegctl == 1) {
            // Negative control: drop the atlas span from the reported tiling WITHOUT
            // returning its time to prepOther. The residual must then go positive by
            // exactly the drain time on frames where the drain fired.
            _fspanAtlasMs = 0.0f;
        }
        _fspanOtherMs = static_cast<float>(other < 0.0 ? 0.0 : other);
    }

    _framePrepared = true;
}

// [AMCENSUS] auto-alpha-mask eligible-fraction census hooks — real impls in draw_builder.cpp
// (DLL target only). Plain extern "C", NOT via draw_builder.h, to match the cross-module
// convention (see engine_nr_push_ready_uuid in texture_manager.cpp:731) and avoid a
// dllimport-of-locally-defined-symbol warning: this TU compiles into the static lib, where
// RENDERER_API expands to __declspec(dllimport). tests/bridge_stubs.cpp carries the no-op
// stand-ins for the sl-engine-tests link, which does not pull the DLL target.
// Contract + bucket definitions: draw_builder.h [AMCENSUS] block.
extern "C" uint32_t engine_amcensus_sample_due(void);
extern "C" void     engine_amcensus_note(uint64_t material, uint32_t indexCount, uint32_t skinned);
extern "C" void     engine_amcensus_flush(uint64_t opaqueDraws);
extern "C" void     engine_attachment_follow_postcommit_probe(void);
void engine_certfix_post_sync(const DrawCommand* so, size_t nso, const DrawCommand* st, size_t nst);   /* draw_builder.cpp [MB5 CERTFIX, THROWAWAY] */

void VulkanEngine::syncCommittedSceneDraws() {
    if (!_sceneGraph.isActive()) return;

    EngineFrameJob* input = _engineThreadDepth == 2 ? &_callerFrameInputs : nullptr;
    const CameraParams& camera = input ? input->frameCamera : _frameCamera;
    _sceneGraph.commit(camera.position, &_paletteManager);

    // MISSION-09: consume the default-off attachment oracle request at the
    // committed boundary, before these exact arrays are copied for submission.
    engine_attachment_follow_postcommit_probe();

    // [AMCENSUS] auto-alpha-mask eligible-fraction census (war-table GPU lever 2).
    // INSTRUMENT ONLY: reads the committed lists, writes nothing back. Placed BEFORE the
    // isCommitDirty early-return deliberately — the retained set is what renders every
    // frame whether or not it was rebuilt this frame, so censusing only dirty frames
    // would sample the delta instead of the scene. Reads _sceneGraph.committed*()
    // directly rather than the synced copies for the same reason (the sync below is
    // skipped on clean frames). engine_amcensus_sample_due() self-throttles to 1 frame
    // in 8 and is idempotent within a frame. See draw_builder.h for the contract.
    if (engine_amcensus_sample_due()) {
        for (const DrawCommand& d : _sceneGraph.committedTransparent())
            engine_amcensus_note(static_cast<uint64_t>(d.material), d.indexCount, 0);
        for (const SkinnedDrawCommand& d : _sceneGraph.committedSkinnedTransparent())
            engine_amcensus_note(static_cast<uint64_t>(d.material), d.indexCount, 1);
        engine_amcensus_flush(
            static_cast<uint64_t>(_sceneGraph.committedOpaque().size()
                                + _sceneGraph.committedSkinnedOpaque().size()));
    }

    // [MB5 CERTFIX lane M 10-09; THROWAWAY DIAG, census env only, observer-only] the excluded-lid oracle reads commit t's lid
    // arrays and the copy submitted this frame: on a clean frame that is the previous copy (not re-synced), else the fresh one.
    auto& subOpaque = input ? input->opaqueDrawList : _opaqueDrawList;
    auto& subTransparent = input ? input->transparentDrawList : _transparentDrawList;
    if (!_sceneGraph.isCommitDirty() && _engineThreadDepth != 2) {
        engine_certfix_post_sync(subOpaque.data(), subOpaque.size(), subTransparent.data(), subTransparent.size());
        return;
    }

    const auto sync = [](auto& dst, const auto& src) {
        if (src.size() == dst.size() && !src.empty())
            memcpy(dst.data(), src.data(), src.size() * sizeof(typename std::decay_t<decltype(dst)>::value_type));
        else
            dst.assign(src.begin(), src.end());
    };
    sync(input ? input->opaqueDrawList : _opaqueDrawList, _sceneGraph.committedOpaque());
    sync(input ? input->transparentDrawList : _transparentDrawList, _sceneGraph.committedTransparent());
    sync(input ? input->skinnedOpaqueDrawList : _skinnedOpaqueDrawList, _sceneGraph.committedSkinnedOpaque());
    sync(input ? input->skinnedTransparentDrawList : _skinnedTransparentDrawList, _sceneGraph.committedSkinnedTransparent());
    engine_certfix_post_sync(subOpaque.data(), subOpaque.size(), subTransparent.data(), subTransparent.size());   /* [MB5 CERTFIX] */
    auto& opaqueHashes = input ? input->opaqueDrawHashes : _opaqueDrawHashes;
    auto& transparentHashes = input ? input->transparentDrawHashes : _transparentDrawHashes;
    auto& skinnedOpaqueHashes = input ? input->skinnedOpaqueDrawHashes : _skinnedOpaqueDrawHashes;
    auto& skinnedTransparentHashes = input ? input->skinnedTransparentDrawHashes : _skinnedTransparentDrawHashes;
    // [BLINKSET] the parallel LID arrays ride the same sync. Assigned to plain engine
    // members (never into EngineFrameJob) because they are read only by the instrument,
    // on the same thread that runs the Hi-Z cull, and both sides come from the one
    // SceneGraph — so no job-copy divergence is possible. The print still size-checks.
    _opaqueDrawLids.assign(_sceneGraph.committedOpaqueLids().begin(),
                           _sceneGraph.committedOpaqueLids().end());
    _transparentDrawLids.assign(_sceneGraph.committedTransparentLids().begin(),
                                _sceneGraph.committedTransparentLids().end());
    if (objectAttributionCaptureArmed()) {
        // The existing R32_UINT mesh-hash MRT is already the right size and is
        // written from this per-transform SSBO. During a diagnostic capture,
        // feed collision-free scene local IDs into that same channel. The side
        // table resolves those IDs to UUID/asset names. Disarmed, the original
        // hover hashes below remain byte-for-byte the submitted values.
        opaqueHashes.assign(_sceneGraph.committedOpaqueLids().begin(),
                            _sceneGraph.committedOpaqueLids().end());
        transparentHashes.assign(_sceneGraph.committedTransparentLids().begin(),
                                 _sceneGraph.committedTransparentLids().end());
        skinnedOpaqueHashes.assign(_sceneGraph.committedSkinnedOpaqueLids().begin(),
                                   _sceneGraph.committedSkinnedOpaqueLids().end());
        skinnedTransparentHashes.assign(_sceneGraph.committedSkinnedTransparentLids().begin(),
                                        _sceneGraph.committedSkinnedTransparentLids().end());
    } else {
        opaqueHashes.assign(_sceneGraph.committedOpaqueHashes().begin(),
                            _sceneGraph.committedOpaqueHashes().end());
        transparentHashes.assign(_sceneGraph.committedTransparentHashes().begin(),
                                 _sceneGraph.committedTransparentHashes().end());
        skinnedOpaqueHashes.assign(_sceneGraph.committedSkinnedOpaqueHashes().begin(),
                                   _sceneGraph.committedSkinnedOpaqueHashes().end());
        skinnedTransparentHashes.assign(_sceneGraph.committedSkinnedTransparentHashes().begin(),
                                        _sceneGraph.committedSkinnedTransparentHashes().end());
    }
}

// I-FB1 (2026-08-13). See the member block in vk_engine.h for why this exists.
// OBSERVATIONAL ONLY — it must never join, wait, or mutate anything the frame reads.
// Cheap enough to run unconditionally: one relaxed atomic-free compare under the same
// mutex the barrier already takes, and only until the first candidate of each job.
std::atomic<uint64_t> g_fb1NoteEntered{0};   // POSITIVE CONTROL: method entered at all
std::atomic<uint64_t> g_fb1NoteRejDepth{0};  // rejected: depth!=2 or on the engine thread
std::atomic<uint64_t> g_fb1NoteRejKick{0};   // rejected: no kick timestamp yet
void VulkanEngine::noteEarliestJoinCandidate(const char* site) {
    g_fb1NoteEntered.fetch_add(1, std::memory_order_relaxed);
    if (_engineThreadDepth != 2 || g_isEngineFrameThread) {
        g_fb1NoteRejDepth.fetch_add(1, std::memory_order_relaxed); return;
    }
    if (!_engKickTpValid) { g_fb1NoteRejKick.fetch_add(1, std::memory_order_relaxed); return; }
    const auto tEnter = std::chrono::steady_clock::now();
    std::lock_guard<std::mutex> lock(_engineThreadMx);
    const uint64_t stamp = _engineFrameJobs[_engKickedJobIndex].frameStamp;
    if (_engEarliestStamp == stamp) return;   // already stamped for this job
    _engEarliestStamp = stamp;
    _engEarliestSite = site ? site : "unknown";
    _engEarliestAtMs = std::chrono::duration<float, std::milli>(tEnter - _engKickTp).count();
    _engEarliestSeen = true;
}

extern std::atomic<uint64_t> g_fb1NoteEntered;
void VulkanEngine::callerMutationBarrier(const char* site) {
    if (_engineThreadDepth != 2 || g_isEngineFrameThread) {
        // [FB1S-OVL F1.1] FREE (count only: never joins, waits or aborts). On the engine lane this barrier is a
        // no-op, so a mutation that reaches it on engine-frame while the engine-build strand's front half is in
        // flight is not serialised against the strand. draw_builder.cpp counts it (efBarrier on the [FB1-OVL]
        // line, kept apart from efWrites) only on the kicking thread inside the front-in-flight window: never
        // on the strand.
        if (g_isEngineFrameThread) engine_skinned_body_ovl_ef_note(site);
        return;
    }
    uint64_t stamp = 0;
    bool first = false;
    bool second = false;
    std::string barrierSite;
    std::string barrierSite2;
    float slackMs = 0.0f;
    float gapMs = 0.0f;
    // D1 I-2/I-3: one clock read on the barrier path, reused for slack (first) and gap
    // (second). Only taken when depth==2, i.e. never on the inline/join arms.
    const auto tEnter = std::chrono::steady_clock::now();
    {
        std::lock_guard<std::mutex> lock(_engineThreadMx);
        if (_engineJobState == EngJob::Free) {
            // The frame's first barrier already joined. This call costs one uncontended
            // mutex acquire and returns — NOT a handoff. (The comments at
            // renderer_types.h:91-94 and draw_builder.cpp:1060-1063 say otherwise; their
            // CONCLUSION stands, their mechanism does not. Ledger §0.2.)
            // I-3: price the promotion. `_engKickedJobIndex`'s stamp is still the last
            // kicked frame here, so the same-frame test is exact.
            if (!_engBarrierSecondSeen && _engBarrierStamp == _engineFrameJobs[_engKickedJobIndex].frameStamp
                && _engKickTpValid) {
                const char* s = site ? site : "unknown";
                if (_engBarrierSite != s) {
                    _engBarrierSecondSeen = true;
                    _engBarrierSite2 = s;
                    _engBarrierGapMs = std::chrono::duration<float, std::milli>(
                        tEnter - _engKickTp).count() - _engBarrierFirstAtMs;
                    second = true;
                    stamp = _engBarrierStamp;
                    barrierSite = _engBarrierSite;
                    barrierSite2 = _engBarrierSite2;
                    gapMs = _engBarrierGapMs;
                }
            }
            if (!second) return;
        } else {
            stamp = _engineFrameJobs[_engKickedJobIndex].frameStamp;
            if (_engBarrierStamp != stamp) {
                _engBarrierStamp = stamp;
                _engBarrierSite = site ? site : "unknown";
                barrierSite = _engBarrierSite;
                first = true;
                _engBarrierSecondSeen = false;
                _engBarrierSite2.clear();
                _engBarrierGapMs = 0.0f;
                // I-2: how far into the overlap window the caller got before it had to
                // stop. Negative slack (arrival earlier than the body's own wall) is the
                // FB1 blocker: a body that grows by X adds ~X to waitMs on such frames.
                _engBarrierFirstAtMs = _engKickTpValid
                    ? std::chrono::duration<float, std::milli>(tEnter - _engKickTp).count()
                    : 0.0f;
                // NOTE: slack is NOT computed here. _engJobMs at this instant is the
                // PREVIOUS frame's body wall -- the in-flight body has not finished, which
                // is the whole reason we are about to wait for it. Computing slack here
                // over-reports by exactly the body's frame-to-frame delta, and it does so
                // WORST on body-spike frames, i.e. precisely the frames a slack number is
                // consulted about. Witnessed on the first D1 leg: frame=4559 printed
                // atMs=52.90 bodyMs=63.00 with a lagged slack of +37.68 when the true
                // value was -10.10 -- and the caller's own waitMs was 10.31, which closes
                // the arithmetic. Slack is computed after the handoff, below.
            }
        }
    }
    if (second) {
        // The job is already Free — nothing to hand off. Report and return.
        if ((stamp % 120) == 119) {
            fprintf(stdout, "[ENGTHR-BARRIER] frame=%llu second=%s after=%s gapMs=%.2f\n",
                    static_cast<unsigned long long>(stamp), barrierSite2.c_str(),
                    barrierSite.c_str(), gapMs);
            fflush(stdout);
        }
        return;
    }
    const auto t0 = std::chrono::steady_clock::now();
    engineThreadHandoff(site ? site : "unknown");
    const float waitMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - t0).count();
    if (first) {
        std::lock_guard<std::mutex> lock(_engineThreadMx);
        _engBarrierWaitMs = waitMs;
        // Handoff has returned, so _engJobMs is now the IN-FLIGHT job's own body wall.
        // This is the only point at which slack is well defined.
        _engBarrierSlackMs = _engBarrierFirstAtMs - _engJobMs;
        slackMs = _engBarrierSlackMs;
        // I-FB1: accumulate on EVERY first barrier, not on the printed subset (see the
        // sampling note in vk_engine.h). Same post-handoff timing rule as slackMs above.
        if (_engEarliestSeen && _engEarliestStamp == stamp) {
            _engEarliestFramesSeen++;
            if (_engEarliestSlackWin.size() < 4096)
                _engEarliestSlackWin.push_back(_engEarliestAtMs - _engJobMs);
        } else if (!_engEarliestSeen) {
            _engEarliestFramesMissed++;          // probe never fired at all
        } else {
            // Fired, but for a DIFFERENT job stamp. Split out so "no call before the
            // barrier" is distinguishable from "the stamp test is broken": a delta of
            // exactly 1 means the call landed AFTER this frame's barrier and stamped the
            // job that had already completed -- which is the finding, not a defect.
            _engEarliestFramesOther++;
            _engEarliestLastDelta = static_cast<int64_t>(stamp) - static_cast<int64_t>(_engEarliestStamp);
        }
    }
    if (first && (stamp % 120) == 119) {
        // I-FB1: earliestSlack is computed HERE, after the handoff, for the same reason
        // slackMs is (D1 R3) — this is the only point at which _engJobMs is the in-flight
        // job's OWN body wall. earliestSeen=0 means no FB1-read-set writer ran this frame
        // (the eviction pass is mod-2 gated), in which case the pair is not evaluable and
        // must be excluded from statistics rather than read as a zero.
        std::vector<float> win;
        std::string earliestSite;
        unsigned long long seenCum = 0, missCum = 0;
        {
            std::lock_guard<std::mutex> lock(_engineThreadMx);
            win.swap(_engEarliestSlackWin);
            earliestSite = _engEarliestSite.empty() ? std::string("none") : _engEarliestSite;
            seenCum = static_cast<unsigned long long>(_engEarliestFramesSeen);
            missCum = static_cast<unsigned long long>(_engEarliestFramesMissed);
        }
        fprintf(stdout, "[ENGTHR-BARRIER] frame=%llu first=%s waitMs=%.2f atMs=%.2f bodyMs=%.2f slackMs=%.2f\n",
                static_cast<unsigned long long>(stamp), barrierSite.c_str(), waitMs,
                _engBarrierFirstAtMs, _engJobMs, slackMs);
        // I-FB1 window line. n>0 is the probe-had-power witness; fitN are the counts of
        // frames whose EARLIEST-safe-join slack absorbs the three candidate FB1 deltas
        // (3.53 = the board's Blue Moon figure, 5.5 = settled fbBuild mean on this bench,
        // 10.2 = orbit mean). This is the number that decides whether FB1 survives the
        // barrier it actually needs.
        if (!win.empty()) {
            std::vector<float> s(win);
            std::sort(s.begin(), s.end());
            const size_t n = s.size();
            auto q = [&](double p) { return s[std::min(n - 1, static_cast<size_t>(n * p))]; };
            double sum = 0.0; for (float v : s) sum += v;
            auto fit = [&](float d) { size_t c = 0; for (float v : s) if (v >= d) c++; return c; };
            fprintf(stdout, "[FB1-DEADLINE] n=%zu site=%s slackP10=%.2f slackP50=%.2f slackMean=%.2f"
                            " slackMin=%.2f fit3.53=%zu fit5.5=%zu fit10.2=%zu seenCum=%llu missCum=%llu\n",
                    n, earliestSite.c_str(), q(0.10), q(0.50), sum / static_cast<double>(n),
                    s.front(), fit(3.53f), fit(5.5f), fit(10.2f), seenCum, missCum);
        } else {
            fprintf(stdout, "[FB1-DEADLINE] n=0 site=%s NOT-EVALUABLE seenCum=%llu missCum=%llu\n",
                    earliestSite.c_str(), seenCum, missCum);
        }
        // POSITIVE CONTROL for the probe itself. A zero above is evidence ONLY if these
        // show the probe had power to fire. entered=0 => the call site is never reached
        // (dead lane); entered>0 with rejDepth/rejKick>0 => an early return ate it.
        fprintf(stdout, "[FB1-PROBE] entered=%llu rejDepth=%llu rejKick=%llu"
                        " missNoStamp=%llu missOtherJob=%llu lastStampDelta=%lld\n",
                static_cast<unsigned long long>(g_fb1NoteEntered.load()),
                static_cast<unsigned long long>(g_fb1NoteRejDepth.load()),
                static_cast<unsigned long long>(g_fb1NoteRejKick.load()),
                static_cast<unsigned long long>(_engEarliestFramesMissed),
                static_cast<unsigned long long>(_engEarliestFramesOther),
                static_cast<long long>(_engEarliestLastDelta));
        fflush(stdout);
    }
}

uint64_t VulkanEngine::hashCurrentFrameInputs(uint64_t frameStamp, uint32_t frameSlot, bool sceneGraphActive,
                                               bool sceneCommitDirty) const {
    const EngineFrameJob* b = _engineThreadDepth == 2 ? &_callerFrameInputs : nullptr;
    CopysetHasher h;
    h.scalar(frameStamp); h.scalar(frameSlot);
    h.camera(b ? b->frameCamera : _frameCamera); h.boolean(b ? b->cameraSet : _cameraSet);
    h.environment(b ? b->frameEnv : _frameEnv); h.sky(b ? b->frameSky : _frameSky);
    h.water(b ? b->frameWater : _frameWater); h.camera(b ? b->hudCamera : _hudCamera);
    h.boolean(b ? b->hudCameraSet : _hudCameraSet);
    h.vector(b ? b->frameLights : _frameLights, [&h](const LightData& v) { h.light(v); });
    h.vector(b ? b->opaqueDrawList : _opaqueDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(b ? b->transparentDrawList : _transparentDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(b ? b->skinnedOpaqueDrawList : _skinnedOpaqueDrawList, [&h](const SkinnedDrawCommand& v) { h.skinnedDraw(v); });
    h.vector(b ? b->skinnedTransparentDrawList : _skinnedTransparentDrawList, [&h](const SkinnedDrawCommand& v) { h.skinnedDraw(v); });
    h.uintVector(b ? b->opaqueDrawHashes : _opaqueDrawHashes); h.uintVector(b ? b->transparentDrawHashes : _transparentDrawHashes);
    h.uintVector(b ? b->skinnedOpaqueDrawHashes : _skinnedOpaqueDrawHashes); h.uintVector(b ? b->skinnedTransparentDrawHashes : _skinnedTransparentDrawHashes);
    h.vector(b ? b->terrainDrawList : _terrainDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(b ? b->waterDrawList : _waterDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(b ? b->hudDrawList : _hudDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.boolean(b ? b->hudReuseRequested : _hudReuseRequested); h.boolean(b ? b->skipOverlay : _skipOverlay);
    h.boolean(b ? b->reuseScene : _renderGraph.reuseSceneRequested());
    h.boolean(sceneGraphActive); h.boolean(sceneCommitDirty);
    h.boolean(b ? b->invalidateBatchCache : false);
    h.scalar(b ? b->hoverHash : 0u); h.scalar(b ? b->hoverEnable : 0u);
    h.pointerSet(b ? b->s2gFedPalettes : _s2gFedPalettes);
    h.scalar(_sceneGraph.commitPidOk()); h.scalar(_sceneGraph.commitPidDead());
    h.scalar(_sceneGraph.commitPidZero()); h.scalar(_paletteManager.count());
    h.scalar(_sceneGraph.lastSkinnedCommitMs());
    h.paletteRanges(b ? b->palHeapWritten : _palHeapWrittenThisFrame);
    h.scalar(S2G_Prod_CallerFrameFeedHash());
    return h.value;
}

uint64_t VulkanEngine::hashFrameJob(const EngineFrameJob& job) const {
    CopysetHasher h;
    h.scalar(job.frameStamp); h.scalar(job.frameSlot);
    h.camera(job.frameCamera); h.boolean(job.cameraSet); h.environment(job.frameEnv);
    h.sky(job.frameSky); h.water(job.frameWater); h.camera(job.hudCamera); h.boolean(job.hudCameraSet);
    h.vector(job.frameLights, [&h](const LightData& v) { h.light(v); });
    h.vector(job.opaqueDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(job.transparentDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(job.skinnedOpaqueDrawList, [&h](const SkinnedDrawCommand& v) { h.skinnedDraw(v); });
    h.vector(job.skinnedTransparentDrawList, [&h](const SkinnedDrawCommand& v) { h.skinnedDraw(v); });
    h.uintVector(job.opaqueDrawHashes); h.uintVector(job.transparentDrawHashes);
    h.uintVector(job.skinnedOpaqueDrawHashes); h.uintVector(job.skinnedTransparentDrawHashes);
    h.vector(job.terrainDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(job.waterDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.vector(job.hudDrawList, [&h](const DrawCommand& v) { h.draw(v); });
    h.boolean(job.hudReuseRequested); h.boolean(job.skipOverlay); h.boolean(job.reuseScene);
    h.boolean(job.sceneGraphActive); h.boolean(job.sceneCommitDirty);
    h.boolean(job.invalidateBatchCache);
    h.scalar(job.hoverHash); h.scalar(job.hoverEnable);
    h.pointerSet(job.s2gFedPalettes);
    h.scalar(job.sceneCommitPidOk); h.scalar(job.sceneCommitPidDead);
    h.scalar(job.sceneCommitPidZero); h.scalar(job.paletteCount); h.scalar(job.skinnedCommitMs);
    h.paletteRanges(job.palHeapWritten);
    h.scalar(S2G_Prod_FrameFeedHash(job.s2gFeed));
    return h.value;
}

uint64_t VulkanEngine::hashPinnedFramePayload(const EngineFrameJob& job,
                                              uint32_t* outJmRef, uint32_t* outIbRef,
                                              uint64_t* outIbRefBytes) const {
    CopysetHasher h;
    std::unordered_map<const float*, size_t> jointSizes, invBindSizes;
    const auto collect = [&jointSizes, &invBindSizes](const std::vector<SkinnedDrawCommand>& draws) {
        for (const auto& draw : draws) {
            const size_t n = static_cast<size_t>(draw.jointCount) * 16;
            if (draw.jointMatrices) jointSizes[draw.jointMatrices] = std::max(jointSizes[draw.jointMatrices], n);
            if (draw.invBindMatrices) invBindSizes[draw.invBindMatrices] = std::max(invBindSizes[draw.invBindMatrices], n);
        }
    };
    collect(job.skinnedOpaqueDrawList);
    collect(job.skinnedTransparentDrawList);
    std::unordered_set<const float*> seenJoints, seenInvBinds;
    const auto hash = [&job, &h, &jointSizes, &invBindSizes, &seenJoints, &seenInvBinds]
                      (const std::vector<SkinnedDrawCommand>& draws) {
        for (const auto& draw : draws) {
            if (draw.jointMatrices && seenJoints.insert(draw.jointMatrices).second) {
                auto identity = job.jointIdentity.find(draw.jointMatrices);
                const float* jointKey = identity == job.jointIdentity.end()
                    ? draw.jointMatrices : identity->second;
                h.scalar(reinterpret_cast<uintptr_t>(jointKey));
                auto gather = job.palGatherSrc.find(jointKey);
                const bool gatherBacked = gather != job.palGatherSrc.end();
                h.boolean(gatherBacked);
                // MANDATORY INC-2 CORRECTION (2026-07-31): hash the bytes the FILL
                // ACTUALLY CONSUMES. For a gather-backed palette that is the
                // engine-owned gather copy (updateJointSSBO:2874/2982 prefer it and
                // never touch draw.jointMatrices) — and after INC-2 draw.jointMatrices
                // is the PaletteManager heap the CALLER thread may still write during
                // the snapshot->body window, so hashing it here would produce
                // FALSE-POSITIVE "pinned payload MISM". Gather-miss palettes (baked
                // eye/lash) still hold a job-owned copy and are hashed as before.
                if (gatherBacked)
                    h.floats(gather->second.data(),
                             std::min(gather->second.size(), jointSizes[draw.jointMatrices]));
                else
                    h.floats(draw.jointMatrices, jointSizes[draw.jointMatrices]);
            }
            // invBind: follows draw.invBindMatrices, which after INC-1 IS the source
            // buffer (no job-local storage is assumed anywhere here). The check
            // therefore proves the source is byte-stable across the whole
            // snapshot->body window — strictly stronger than the copy-fidelity test
            // it performed before, and exactly the invariant INC-1 leans on.
            if (draw.invBindMatrices && seenInvBinds.insert(draw.invBindMatrices).second) {
                auto identity = job.invBindIdentity.find(draw.invBindMatrices);
                const float* invBindKey = identity == job.invBindIdentity.end()
                    ? draw.invBindMatrices : identity->second;
                h.scalar(reinterpret_cast<uintptr_t>(invBindKey));
                h.floats(draw.invBindMatrices, invBindSizes[draw.invBindMatrices]);
            }
        }
    };
    hash(job.skinnedOpaqueDrawList);
    hash(job.skinnedTransparentDrawList);
    // Referenced-volume harvest — free, because the sets above already are exactly
    // the per-frame unique-referenced populations. This is the honest denominator for
    // the [ENGTHR-SNAPSHOT] "still copied" columns once INC-1/INC-2 drive them to ~0.
    if (outJmRef) *outJmRef = static_cast<uint32_t>(seenJoints.size());
    if (outIbRef) *outIbRef = static_cast<uint32_t>(seenInvBinds.size());
    if (outIbRefBytes) {
        size_t total = 0;
        for (const float* p : seenInvBinds) total += invBindSizes[p] * sizeof(float);
        *outIbRefBytes = static_cast<uint64_t>(total);
    }
    return h.value;
}

bool VulkanEngine::snapshotFrameJob(EngineFrameJob*& outJob) {
    const auto snapshotT0 = std::chrono::steady_clock::now();
    outJob = nullptr;
    {
        std::lock_guard<std::mutex> lock(_engineThreadMx);
        if (_engineJobState != EngJob::Free) return false;
        _engineJobState = EngJob::Reserved;
    }
    SSBO_SPLIT(0, syncCommittedSceneDraws());
    const auto snapshotTScene = std::chrono::steady_clock::now();
    const bool sceneGraphActive = _sceneGraph.isActive();
    const bool sceneCommitDirty = _sceneGraph.isCommitDirty();
    if (sceneCommitDirty) {
        _batchCacheValid = false;
        _renderGraph.invalidateSecondaries();
    }
    const uint32_t jobIndex = _engNextJobIndex;
    _engNextJobIndex = (_engNextJobIndex + 1) % MAX_FRAMES_IN_FLIGHT;
    _engKickedJobIndex = jobIndex;
    EngineFrameJob& job = _engineFrameJobs[jobIndex];
    EngineFrameJob* b = _engineThreadDepth == 2 ? &_callerFrameInputs : nullptr;

    job.frameStamp = _engPublishSequence++;
    job.completionToken = job.frameStamp;
    _engExpectedCompletionToken = job.frameStamp;
    // Copyset oracle sampling — same idiom as pinnedPayloadHash below, phase-offset
    // from it (29 vs 59) so the two oracles never stack onto one frame. copyMism has
    // never fired; re-hashing the whole copyset every frame spends ~2ms of endFrame
    // re-proving it. Sampled frames are unchanged: both hashes, real compare. Skipped
    // frames compute NEITHER hash and make NO compare — the zeroed hashes gate the
    // downstream snapshot-vs-body compare off, exactly as a zero pinnedPayloadHash does.
    // The NEGCTL injection frame always samples: an armed control nothing checks is
    // not a control.
    const bool copysetNegctlFrame =
        _engCopysetNegctl && (_frameCount.load(std::memory_order_relaxed) % 240) == 119;
    const bool copysetSample = (job.frameStamp % 120) == 29 || copysetNegctlFrame;
    job.sourceHash = copysetSample
        ? hashCurrentFrameInputs(job.frameStamp, _currentFrame, sceneGraphActive, sceneCommitDirty)
        : 0;
    const auto snapshotTSourceHash = std::chrono::steady_clock::now();
    job.frameSlot = _currentFrame;
    job.acquiredImageIndex = 0;
    job.status = EngineFrameJob::Status::Pending;
    job.result = VK_SUCCESS;
    job.submitted = false;
    job.advanceFrame = false;
    job.frameCamera = b ? b->frameCamera : _frameCamera;
    job.cameraSet = b ? b->cameraSet : _cameraSet;
    job.frameEnv = b ? b->frameEnv : _frameEnv;
    job.frameSky = b ? b->frameSky : _frameSky;
    job.frameWater = b ? b->frameWater : _frameWater;
    job.hudCamera = b ? b->hudCamera : _hudCamera;
    job.hudCameraSet = b ? b->hudCameraSet : _hudCameraSet;
    job.hudReuseRequested = b ? b->hudReuseRequested : _hudReuseRequested;
    job.skipOverlay = b ? b->skipOverlay : _skipOverlay;
    job.reuseScene = b ? b->reuseScene : _renderGraph.reuseSceneRequested();
    job.sceneGraphActive = sceneGraphActive;
    job.sceneCommitDirty = sceneCommitDirty;
    job.invalidateBatchCache = b ? b->invalidateBatchCache : false;
    job.hoverHash = b ? b->hoverHash : 0;
    job.hoverEnable = b ? b->hoverEnable : 0;
    job.sceneCommitPidOk = _sceneGraph.commitPidOk();
    job.sceneCommitPidDead = _sceneGraph.commitPidDead();
    job.sceneCommitPidZero = _sceneGraph.commitPidZero();
    job.paletteCount = _paletteManager.count();
    job.skinnedCommitMs = _sceneGraph.lastSkinnedCommitMs();
    if (b) {
        job.frameLights.swap(b->frameLights);
        job.opaqueDrawList.swap(b->opaqueDrawList); job.transparentDrawList.swap(b->transparentDrawList);
        job.skinnedOpaqueDrawList.swap(b->skinnedOpaqueDrawList);
        job.skinnedTransparentDrawList.swap(b->skinnedTransparentDrawList);
        job.opaqueDrawHashes.swap(b->opaqueDrawHashes); job.transparentDrawHashes.swap(b->transparentDrawHashes);
        job.skinnedOpaqueDrawHashes.swap(b->skinnedOpaqueDrawHashes);
        job.skinnedTransparentDrawHashes.swap(b->skinnedTransparentDrawHashes);
        job.terrainDrawList.swap(b->terrainDrawList); job.waterDrawList.swap(b->waterDrawList);
        job.hudDrawList.swap(b->hudDrawList);
    } else {
        job.frameLights = _frameLights;
        job.opaqueDrawList = _opaqueDrawList; job.transparentDrawList = _transparentDrawList;
        job.skinnedOpaqueDrawList = _skinnedOpaqueDrawList; job.skinnedTransparentDrawList = _skinnedTransparentDrawList;
        job.opaqueDrawHashes = _opaqueDrawHashes; job.transparentDrawHashes = _transparentDrawHashes;
        job.skinnedOpaqueDrawHashes = _skinnedOpaqueDrawHashes; job.skinnedTransparentDrawHashes = _skinnedTransparentDrawHashes;
        job.terrainDrawList = _terrainDrawList; job.waterDrawList = _waterDrawList; job.hudDrawList = _hudDrawList;
    }
    const auto snapshotTTransfer = std::chrono::steady_clock::now();

    job.skinnedJointStorage.clear();
    job.skinnedInvBindStorage.clear();
    job.jointIdentity.clear();
    job.invBindIdentity.clear();
    job.palGatherSrc.clear();
    job.palHeapWritten = b ? b->palHeapWritten : _palHeapWrittenThisFrame;
    job.s2gFedPalettes = b ? b->s2gFedPalettes : _s2gFedPalettes;
    S2G_Prod_DetachFrameFeed(job.s2gFeed);

    const size_t skinnedCount = job.skinnedOpaqueDrawList.size()
                              + job.skinnedTransparentDrawList.size();
    job.skinnedJointStorage.reserve(skinnedCount);
    if (!_matReuseInvBind) job.skinnedInvBindStorage.reserve(skinnedCount);

    /* ------------------------------------------------------------------------
     * ownMatrices — SINGLE PASS (2026-07-31, _MATRICES_REUSE_DESIGN_2026-07-31.md).
     *
     * Was: collectMatrixSizes (pass 1, 4 map ops/draw computing a per-pointer max of
     * a value that is CONSTANT per pointer) + ownMatrices (pass 2, 2 more map ops/draw
     * + a deep copy + a verifying memcmp per unique pointer). Six map operations and
     * two streams over ~10k x 136 B of SDC array per frame, to produce two copies the
     * engine no longer needs:
     *
     *   INC-1 (invBind): NOT COPIED AT ALL when _matReuseInvBind. The per-mesh invBind
     *     buffer is written once before publication and never freed (§2.5 of the doc;
     *     verified in-tree: writeInvBind159 has ONE call site, peMeshInvBindRef has one
     *     insert / zero deletes / zero frees, and the TP path OpenGirl.hs:9160 empties
     *     the map while DELIBERATELY LEAKING the buffers because the engine retains
     *     these exact pointers). _invBindResident and g_riggedMeshInvBind already hold
     *     them session-long. draw.invBindMatrices keeps the source pointer, so
     *     _invBindResident stays keyed by the SAME value as before the flip (no
     *     re-upload storm) and invBindIdentity's map-miss fall-through does the rest.
     *     Measured volume deleted: 17-25 MB/frame crowd-facing.
     *   INC-2 (joints): copy SKIPPED for palettes with a registered gather source when
     *     _matReuseJointGather. Those bytes are already dead — under gather-ON the
     *     PaletteManager heap is stale (:2977 says so outright) and both fill sites
     *     read job.palGatherSrc, the engine-owned deep copy, which is still carried
     *     wholesale below. draw.jointMatrices survives as a KEY only; it is deliberately
     *     LEFT AT THE SOURCE rather than repointed at the gather copy, because the
     *     gather copy is ROW-MAJOR worldMats and the opt-in oracles
     *     (oracleCheckPalette / oracleCheckPaletteGather) read draw.jointMatrices as
     *     the col-major heap ground truth — repointing would silently make them
     *     tautological. Palettes WITHOUT a gather source (baked eye/lash out of
     *     pePerMeshPaletteCache, which IS rewritten per frame and IS freed by the
     *     render-thread TP/invalidation paths) keep today's copy bit-for-bit. This is
     *     the discriminator the FILL ITSELF uses, so snapshot and fill cannot diverge —
     *     the 92126a2a T-pose class came from deleting the copy WHOLESALE, including
     *     those eye/lash palettes.
     *
     * Sizing: the pre-pass max is gone. jointCount is a function of the palette pointer
     * (scene_graph.cpp:601 takes both from one paletteId; the Haskell sites emit the
     * constant numBones=159), so the first draw on a pointer fixes the copy extent.
     * The `> extent` arm below is the guard that makes that premise falsifiable AND
     * safe: such a draw keeps its SOURCE pointer (never a short copy) and bumps
     * snapJcMismN, expected identically 0.
     * ---------------------------------------------------------------------- */
    const auto& gatherSources = b ? b->palGatherSrc : _palGatherSrc;
    // value = (pointer the draws must carry, extent in joints the decision was made at).
    // "Copy" is a historical name: with the increments on, .first is usually the source
    // pointer itself, and the map is purely the per-frame already-decided set.
    std::unordered_map<const float*, std::pair<const float*, uint32_t>> jointCopies, invBindCopies;
    bool matrixCopyMismatch = false;
    uint32_t jcMism = 0;
    uint32_t jmCopied = 0, ibCopied = 0;
    uint64_t ibCopiedBytes = 0;
    const bool reuseInvBind = _matReuseInvBind;
    const bool reuseJointGather = _matReuseJointGather;
    const auto ownMatrices = [&job, &gatherSources, &jointCopies, &invBindCopies,
                              &matrixCopyMismatch, &jcMism, &jmCopied, &ibCopied,
                              &ibCopiedBytes, reuseInvBind, reuseJointGather]
                             (std::vector<SkinnedDrawCommand>& draws) {
        for (auto& draw : draws) {
            if (draw.jointMatrices && draw.jointCount > 0) {
                const float* identity = draw.jointMatrices;
                auto copy = jointCopies.find(identity);
                if (copy == jointCopies.end()) {
                    const size_t floatCount = static_cast<size_t>(draw.jointCount) * 16;
                    auto gather = gatherSources.find(identity);
                    const bool gatherBacked = gather != gatherSources.end();
                    if (gatherBacked) {
                        // Source is already an engine-owned vector (deep-copied at
                        // register time) — copy it into the job wholesale. Consumers
                        // clamp to the vector extent, so a registered extent that
                        // differs from this draw's jointCount stays in-bounds. No
                        // torn-read tripwire needed: register and snapshot both run
                        // on the caller thread. THIS is the copy that carries the live
                        // pose under INC-2; it is not optional (INC-3 makes it a
                        // refcount bump).
                        job.palGatherSrc.emplace(identity, gather->second);
                    }
                    const float* owned = identity;
                    if (!gatherBacked || !reuseJointGather) {
                        job.skinnedJointStorage.emplace_back(identity, identity + floatCount);
                        owned = job.skinnedJointStorage.back().data();
                        matrixCopyMismatch |= memcmp(identity, owned, floatCount * sizeof(float)) != 0;
                        job.jointIdentity.emplace(owned, identity);
                        jmCopied++;
                    }
                    jointCopies.emplace(identity, std::make_pair(owned, draw.jointCount));
                    draw.jointMatrices = owned;
                } else if (draw.jointCount > copy->second.second) {
                    // Premise violation (never observed): a later draw on the same
                    // palette pointer wants MORE joints than the extent the copy was
                    // made at. Leave this draw on its source pointer — definitionally
                    // long enough for its own jointCount — instead of handing it a
                    // short copy, and count it.
                    jcMism++;
                } else {
                    draw.jointMatrices = copy->second.first;
                }
            }
            // INC-1: the entire invBind branch — both map operations per draw and the
            // whole byte copy — is gone when the reuse is on. draw.invBindMatrices is
            // already the pointer every consumer wants.
            if (!reuseInvBind && draw.invBindMatrices && draw.jointCount > 0) {
                const float* identity = draw.invBindMatrices;
                auto copy = invBindCopies.find(identity);
                if (copy == invBindCopies.end()) {
                    const size_t floatCount = static_cast<size_t>(draw.jointCount) * 16;
                    job.skinnedInvBindStorage.emplace_back(identity, identity + floatCount);
                    const float* owned = job.skinnedInvBindStorage.back().data();
                    matrixCopyMismatch |= memcmp(identity, owned, floatCount * sizeof(float)) != 0;
                    invBindCopies.emplace(identity, std::make_pair(owned, draw.jointCount));
                    job.invBindIdentity.emplace(owned, identity);
                    draw.invBindMatrices = owned;
                    ibCopied++; ibCopiedBytes += floatCount * sizeof(float);
                } else if (draw.jointCount > copy->second.second) {
                    jcMism++;   // same premise, invBind side: keep the source pointer
                } else {
                    draw.invBindMatrices = copy->second.first;
                }
            }
        }
    };
    ownMatrices(job.skinnedOpaqueDrawList);
    ownMatrices(job.skinnedTransparentDrawList);
    if (matrixCopyMismatch) {
        _engCopysetMism++;
        fprintf(stdout, "[ENGTHR-COPYSET] frame=%llu matrix payload copy MISM\n",
                static_cast<unsigned long long>(job.frameStamp));
    }

    if (b) {
        b->palHeapWritten.clear(); b->s2gFedPalettes.clear(); b->invalidateBatchCache = false;
        b->skipOverlay = false;
    } else {
        _palHeapWrittenThisFrame.clear();
    }
    // The async job owns every pointee it reads EXCEPT the invBind buffers under
    // INC-1 and the gather-backed joint palettes under INC-2, which it borrows from
    // storage the engine already retains session-long (invBind: immutable + never
    // freed, [INVBIND-IMMUT] proves it; joints: job.palGatherSrc carries the live
    // bytes and draw.jointMatrices is a key only). Identity maps retain the stable
    // palette/inv-bind keys; both readers fall through to the input pointer on a miss,
    // which is why an empty map is the correct post-INC-1 state.
    if ((job.frameStamp % 120) == 59) {
        uint32_t jmRef = 0, ibRef = 0;
        uint64_t ibRefBytes = 0;
        job.pinnedPayloadHash = hashPinnedFramePayload(job, &jmRef, &ibRef, &ibRefBytes);
        _engSnapshotJmRef = jmRef;
        _engSnapshotIbRef = ibRef;
        _engSnapshotIbRefBytes = ibRefBytes;
        _engSnapshotRefFrame = job.frameStamp;
    } else {
        job.pinnedPayloadHash = 0;
    }
    const auto snapshotTMatrices = std::chrono::steady_clock::now();

    if (copysetNegctlFrame) {
        uint32_t bits;
        memcpy(&bits, &job.frameEnv.ambientIntensity, sizeof(bits));
        bits ^= 1u;
        memcpy(&job.frameEnv.ambientIntensity, &bits, sizeof(bits));
        _engCopysetNegctlHits++;
    }
    job.snapshotHash = copysetSample ? hashFrameJob(job) : 0;
    const auto snapshotTJobHash = std::chrono::steady_clock::now();
    if (copysetSample) _engCopysetChecks++;
    if (copysetSample && job.sourceHash != job.snapshotHash) {
        _engCopysetMism++;
        fprintf(stdout, "[ENGTHR-COPYSET] frame=%llu source=%016llx snapshot=%016llx MISM%s\n",
                static_cast<unsigned long long>(job.frameStamp),
                static_cast<unsigned long long>(job.sourceHash),
                static_cast<unsigned long long>(job.snapshotHash),
                _engCopysetNegctl ? " [NEGCTL armed]" : "");
    }
    _engSnapshotSceneMs = std::chrono::duration<float, std::milli>(snapshotTScene - snapshotT0).count();
    _engSnapshotSourceHashMs = std::chrono::duration<float, std::milli>(snapshotTSourceHash - snapshotTScene).count();
    _engSnapshotTransferMs = std::chrono::duration<float, std::milli>(snapshotTTransfer - snapshotTSourceHash).count();
    _engSnapshotMatricesMs = std::chrono::duration<float, std::milli>(snapshotTMatrices - snapshotTTransfer).count();
    _engSnapshotJobHashMs = std::chrono::duration<float, std::milli>(snapshotTJobHash - snapshotTMatrices).count();
    _engSnapshotCopysetSampled = copysetSample;
    // WITNESS SEMANTICS (2026-07-31): these are what ownMatrices STILL DEEP-COPIED
    // this frame, counted at the copy sites — not the referenced volume. With both
    // increments on, ibUniq/ibBytes are 0 BY DESIGN and jmUniq counts only the
    // gather-miss (baked eye/lash) palettes. The referenced volume is jmRef/ibRef/
    // ibRefBytes, sampled separately on frameStamp%120==59 (see refF on the print).
    // Counting them here rather than from the storage containers keeps them honest if
    // a future path ever puts something else in those vectors.
    _engSnapshotJmUniq = jmCopied;
    _engSnapshotIbUniq = ibCopied;
    _engSnapshotIbBytes = ibCopiedBytes;
    _engSnapJcMismN += jcMism;

#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(
        jr::publish(job.frameStamp,job.frameSlot,job.completionToken);
        auto r=jr::record(JR_JOB);r.job=job.frameStamp;r.slot=job.frameSlot;
        r.valid|=JR_V_JOB|JR_V_SLOT;r.data[1]=2;r.data[2]=_engineThreadDepth;
        r.data[3]=_gpuCullingEnabled;jr::emit(r)
    );
#endif
    outJob = &job;
    return true;
}

void VulkanEngine::runFrameJob(EngineFrameJob& job) {
    // The caller owns _currentFrame and advances it only after handoff. The worker
    // consumes exactly the slot published in the job; it must never select a slot.
    assert(g_isEngineFrameThread && job.frameSlot == _currentFrame);
    if (job.pinnedPayloadHash != 0) {
        const uint64_t pinnedPayloadHash = hashPinnedFramePayload(job);
        _engPinnedPayloadChecks++;
        if (pinnedPayloadHash != job.pinnedPayloadHash) {
            _engCopysetMism++;
            fprintf(stdout, "[ENGTHR-COPYSET] frame=%llu pinned payload MISM expected=%016llx got=%016llx\n",
                    static_cast<unsigned long long>(job.frameStamp),
                    static_cast<unsigned long long>(job.pinnedPayloadHash),
                    static_cast<unsigned long long>(pinnedPayloadHash));
        }
    }
    // Zero snapshotHash == this frame was not sampled by the copyset oracle, so there
    // is nothing to compare against and the body hash is pure cost. Same gate shape as
    // the pinned payload check above.
    job.bodyHash = job.snapshotHash != 0 ? hashFrameJob(job) : 0;
    if (job.snapshotHash != 0 && job.snapshotHash != job.bodyHash) {
        _engCopysetMism++;
        fprintf(stdout, "[ENGTHR-COPYSET] frame=%llu snapshot=%016llx body=%016llx MISM\n",
                static_cast<unsigned long long>(job.frameStamp),
                static_cast<unsigned long long>(job.snapshotHash),
                static_cast<unsigned long long>(job.bodyHash));
    }

    const CameraParams callerCamera = _frameCamera;
    const EnvironmentParams callerEnv = _frameEnv;
    const SkyParams callerSky = _frameSky;
    const WaterParams callerWater = _frameWater;
    const CameraParams callerHudCamera = _hudCamera;
    const bool callerCameraSet = _cameraSet;
    const bool callerHudCameraSet = _hudCameraSet;
    const bool callerReuseScene = _renderGraph.reuseSceneRequested();

    _frameCamera = job.frameCamera; _cameraSet = job.cameraSet; _frameEnv = job.frameEnv;
    _frameSky = job.frameSky; _frameWater = job.frameWater; _hudCamera = job.hudCamera;
    _hudCameraSet = job.hudCameraSet; _hudReuseRequested = job.hudReuseRequested;
    _skipOverlay = job.skipOverlay; _renderGraph.setReuseScene(job.reuseScene);
    if (_engineThreadDepth == 2)
        _postProcess.setHoverHash(job.hoverHash, job.hoverEnable);
    _bodySceneGraphActive = job.sceneGraphActive;
    _bodySceneCommitDirty = job.sceneCommitDirty;
    _bodySceneCommitPidOk = job.sceneCommitPidOk;
    _bodySceneCommitPidDead = job.sceneCommitPidDead;
    _bodySceneCommitPidZero = job.sceneCommitPidZero;
    _bodyPaletteCount = job.paletteCount;
    _bodySkinnedCommitMs = job.skinnedCommitMs;
    _bodyFrameJob = &job;
#ifdef JOINT_NATIVE_RECORDER
    jr::ContextScope jointBodyScope;
    JR_HOOK(jr::enterJob(job.frameStamp,job.frameSlot));
#endif

    if (job.invalidateBatchCache) _batchCacheValid = false;
    _frameLights.swap(job.frameLights);
    _opaqueDrawList.swap(job.opaqueDrawList); _transparentDrawList.swap(job.transparentDrawList);
    _skinnedOpaqueDrawList.swap(job.skinnedOpaqueDrawList);
    _skinnedTransparentDrawList.swap(job.skinnedTransparentDrawList);
    _opaqueDrawHashes.swap(job.opaqueDrawHashes); _transparentDrawHashes.swap(job.transparentDrawHashes);
    _skinnedOpaqueDrawHashes.swap(job.skinnedOpaqueDrawHashes);
    _skinnedTransparentDrawHashes.swap(job.skinnedTransparentDrawHashes);
    _terrainDrawList.swap(job.terrainDrawList); _waterDrawList.swap(job.waterDrawList);
    _hudDrawList.swap(job.hudDrawList);
    _palGatherSrc.swap(job.palGatherSrc);
    _palHeapWrittenThisFrame.swap(job.palHeapWritten);
    _s2gFedPalettes.swap(job.s2gFedPalettes);

    endFrameBody();
    // Command recording has consumed the CPU clone. Per-slot Vulkan upload buffers
    // remain owned by the backend and are protected by this slot's fence.
    job.overlayDrawData.reset();

    _frameLights.swap(job.frameLights);
    _opaqueDrawList.swap(job.opaqueDrawList); _transparentDrawList.swap(job.transparentDrawList);
    _skinnedOpaqueDrawList.swap(job.skinnedOpaqueDrawList);
    _skinnedTransparentDrawList.swap(job.skinnedTransparentDrawList);
    _opaqueDrawHashes.swap(job.opaqueDrawHashes); _transparentDrawHashes.swap(job.transparentDrawHashes);
    _skinnedOpaqueDrawHashes.swap(job.skinnedOpaqueDrawHashes);
    _skinnedTransparentDrawHashes.swap(job.skinnedTransparentDrawHashes);
    _terrainDrawList.swap(job.terrainDrawList); _waterDrawList.swap(job.waterDrawList);
    _hudDrawList.swap(job.hudDrawList);
    _palGatherSrc.swap(job.palGatherSrc);
    _palHeapWrittenThisFrame.swap(job.palHeapWritten);
    _s2gFedPalettes.swap(job.s2gFedPalettes);
    _frameCamera = callerCamera; _cameraSet = callerCameraSet; _frameEnv = callerEnv;
    _frameSky = callerSky; _frameWater = callerWater; _hudCamera = callerHudCamera;
    _hudCameraSet = callerHudCameraSet;
    _hudReuseRequested = false;
    _skipOverlay = false;
    _renderGraph.setReuseScene(callerReuseScene);
    _bodySceneGraphActive = false;
    _bodySceneCommitDirty = false;
    _bodySceneCommitPidOk = _bodySceneCommitPidDead = _bodySceneCommitPidZero = 0;
    _bodyPaletteCount = 0;
    _bodySkinnedCommitMs = 0.0f;
    _bodyFrameJob = nullptr;
}

// [OODREBUILD] owner bug 2026-09-28 ("background freeze": minimize/background the windowed
// viewer -> no frames ever again, while input, music and the Haskell loop run on).
// Mechanism (reproduced on BoxName 2026-09-29, ppBaseW1): minimizing makes acquire/present
// return VK_ERROR_OUT_OF_DATE_KHR. The depth-2 job report only raised _framebufferResized with
// the pending extent left at the old size (the minimized surface reports 0x0), and
// recoverFrameBoundary rebuilds only on an extent CHANGE -- so after restore to the SAME size the
// out-of-date swapchain was never rebuilt, every acquire failed, and no frame completed again.
// An OUT_OF_DATE swapchain is now marked for an unconditional rebuild. PIN_ENGINE: called on the
// render thread at the frame boundary (job report) or inside the depth-1 present path.
void VulkanEngine::noteSwapchainOutOfDate(const char* site) {
    if (_oodRebuildOn < 0) {
        const char* e = og_getenv("OPENGIRL_OOD_REBUILD");
        _oodRebuildOn = (e && e[0] == '0') ? 0 : 1;
        fprintf(stdout, "[OODREBUILD] %s (default ON; OPENGIRL_OOD_REBUILD=0 restores the same-extent skip -- NEGCTL arm)\n",
                _oodRebuildOn ? "ON" : "OFF");
    }
    _oodEvents++;
    if (!_oodRebuildOn || _swapchainOutOfDate) return;
    _swapchainOutOfDate = true;
    fprintf(stdout, "[OODREBUILD] swapchain OUT_OF_DATE at %s frame=%llu event=%llu -- rebuild pending\n",
            site, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
            static_cast<unsigned long long>(_oodEvents));
    fflush(stdout);
}

/* [BUDGET lane M 10-06] RESTORE witness (owner's 10-05 restore-freeze rule): the first non-0x0 surface after skipped
 * frames is a restore; [RESTORE-FF] prints the ms to the first completed frame after it and the ladder slack builds in
 * flight at the restore and at that first frame (must be 0: a slack build yields within a frame). Render thread only. */
static bool     s_restorePending = false;
static uint64_t s_restoreFrame = 0;
static int      s_restoreInFlight = 0;
static std::chrono::steady_clock::time_point s_restoreT0;
static uint64_t s_restoreN = 0;
/* [RESTORE-VIS lane M 10-06] the same witness keyed on the own window's VISIBILITY edge (minimized/hidden -> shown): on BoxName a
 * minimize never gave the OOD 0x0 path (fR1/fR0: 0 [RESTORE-FF] in 12 restores). One IsIconic poll per frame boundary. The wall
 * clock lets the harness's click log be lined up with the edge. */
static bool     s_visHidden = false, s_visPending = false;
static uint64_t s_visFrame = 0, s_visN = 0;
static int      s_visInFlight = 0;
static std::chrono::steady_clock::time_point s_visT0;
static char     s_visWall[16] = "";
bool VulkanEngine::recoverFrameBoundary() {
    /* [RESTORE-VIS2] polled at most every 8 ms (a restore is seen within ~half a frame); OPENGIRL_RESTORE_VIS=0 = no poll
     * (gate scaffolding: the 4-arm block put +3 ms on the S2 engine with no edge ever firing - this arm attributes it). */
    static const bool s_visOn = [] { const char* e = og_getenv("OPENGIRL_RESTORE_VIS"); return !(e && e[0] == '0'); }();
    static std::chrono::steady_clock::time_point s_visLastPoll{};
    const auto visNow = std::chrono::steady_clock::now();
    if (s_visOn && visNow - s_visLastPoll >= std::chrono::milliseconds(8)) {
        s_visLastPoll = visNow;
        const bool hiddenNow = ladder_pool::own_window_hidden();
        if (s_visHidden && !hiddenNow && !s_visPending) {
            ladder_pool::note_restore();
            s_visT0 = std::chrono::steady_clock::now();
            s_visFrame = _frameCount.load(std::memory_order_relaxed);
            s_visInFlight = ladder_pool::slack_in_flight();
            SYSTEMTIME st; GetLocalTime(&st);
            std::snprintf(s_visWall, sizeof(s_visWall), "%02u:%02u:%02u.%03u", st.wHour, st.wMinute, st.wSecond, st.wMilliseconds);
            s_visPending = true;
        }
        s_visHidden = hiddenNow;
        if (s_visPending && _frameCount.load(std::memory_order_relaxed) > s_visFrame) {
            s_visPending = false;
            const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - s_visT0).count();
            fprintf(stdout, "[RESTORE-VIS] n=%llu frame=%llu edgeWall=%s edgeToFirstFrameMs=%.1f slackInFlightAtEdge=%d slackInFlightAtFirstFrame=%d\n",
                    static_cast<unsigned long long>(++s_visN), static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                    s_visWall, ms, s_visInFlight, ladder_pool::slack_in_flight());
            fflush(stdout);
        }
    }
    if (s_restorePending && _frameCount.load(std::memory_order_relaxed) > s_restoreFrame) {
        s_restorePending = false;
        const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - s_restoreT0).count();
        fprintf(stdout, "[RESTORE-FF] n=%llu frame=%llu restoreToFirstFrameMs=%.1f slackInFlightAtRestore=%d slackInFlightAtFirstFrame=%d\n",
                static_cast<unsigned long long>(++s_restoreN), static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                ms, s_restoreInFlight, ladder_pool::slack_in_flight());
        fflush(stdout);
    }
    if (_swapchainRecoveryPending) {
        if (!tryRecreateSwapchain() || _swapchain.swapchain() == VK_NULL_HANDLE) return false;
        _swapchainRecoveryPending = false;
        _framePrepared = false;
    }
    if (_surfaceLost) {
        recreateSurface();
        if (_surfaceLost) return false;
        if (!tryRecreateSwapchain()) {
            _surfaceLost = true;
            return false;
        }
        if (_swapchain.swapchain() == VK_NULL_HANDLE) return false;
        _framePrepared = false;
    }
    if (_swapchainOutOfDate) {
        // Rebuild at the surface's CURRENT extent. A 0x0 surface (minimized) has nothing to
        // present to: skip the frame (no GPU work) and try again next frame; the old swapchain
        // is left untouched until then. The skip ticks the hang watchdog's idle beat so a long
        // minimize is not reported as a stall.
        VkSurfaceCapabilitiesKHR caps{};
        if (vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx.physicalDevice, _ctx.surface, &caps) != VK_SUCCESS)
            return false;
        uint32_t w = caps.currentExtent.width, h = caps.currentExtent.height;
        if (w == 0xFFFFFFFFu || h == 0xFFFFFFFFu) { w = _pendingWidth; h = _pendingHeight; }
        if (w == 0 || h == 0) {
            _oodSkippedFrames++;
            HangWatchdog_IdleTick();
            return false;
        }
        _pendingWidth = w;
        _pendingHeight = h;
        if (_oodSkippedFrames > 0 && !s_restorePending) {   /* [BUDGET] a restore: the surface is back after 0x0 frames */
            ladder_pool::note_restore();
            s_restoreT0 = std::chrono::steady_clock::now();
            s_restoreFrame = _frameCount.load(std::memory_order_relaxed);
            s_restoreInFlight = ladder_pool::slack_in_flight();
            s_restorePending = true;
        }
        if (!tryRecreateSwapchain() || _swapchain.swapchain() == VK_NULL_HANDLE) return false;
        _swapchainOutOfDate = false;
        _framebufferResized = false;   // just rebuilt at the current extent
        _framePrepared = false;
        _oodRebuilds++;
        fprintf(stdout, "[OODREBUILD] rebuilt %ux%u after %llu skipped (0x0) frame(s); events=%llu rebuilds=%llu\n",
                w, h, static_cast<unsigned long long>(_oodSkippedFrames),
                static_cast<unsigned long long>(_oodEvents), static_cast<unsigned long long>(_oodRebuilds));
        fflush(stdout);
        _oodSkippedFrames = 0;
    }
    if (_framebufferResized) {
        _framebufferResized = false;
        const uint64_t frameCount = _frameCount.load(std::memory_order_relaxed);
        const VkExtent2D wanted = desiredRenderExtent(_pendingWidth, _pendingHeight);
        const bool presentChanged =
            _pendingWidth != _swapchain.presentExtent().width ||
            _pendingHeight != _swapchain.presentExtent().height;
        const bool renderChanged =
            wanted.width != _swapchain.renderExtent().width ||
            wanted.height != _swapchain.renderExtent().height;
        if (presentChanged || renderChanged || _windowModeDirty) {
            if (_windowModeDirty || _renderResolutionDirty || frameCount >= _resizeCooldownUntilFrame) {
                recreateSwapchain();
                _windowModeDirty = false;
                _resizeCooldownUntilFrame = frameCount + 10;
            } else {
                // Keep the final drag-resize queued until the cooldown expires.
                _framebufferResized = true;
            }
        }
        if (_swapchain.swapchain() == VK_NULL_HANDLE) return false;
    }
    return true;
}

void VulkanEngine::recreateFrameSync(uint32_t frameSlot) {
    if (frameSlot >= MAX_FRAMES_IN_FLIGHT || _ctx.device == VK_NULL_HANDLE) return;
    VkResult idle = ladder_gpu::device_wait_idle(_ctx.device);
    _shadowTickets.idle(idle==VK_SUCCESS);
    if (idle == VK_ERROR_DEVICE_LOST) {
        noteDeviceLost("depth=2 failed-frame sync recreation");
        _surfaceLost = true;
        return;
    }
    VkSemaphoreCreateInfo semCI{}; semCI.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
    VkFenceCreateInfo fenceCI{}; fenceCI.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
    fenceCI.flags = VK_FENCE_CREATE_SIGNALED_BIT;
    VkSemaphore newAvailable = VK_NULL_HANDLE, newFinished = VK_NULL_HANDLE;
    VkFence newFence = VK_NULL_HANDLE;
    VkResult a = vkCreateSemaphore(_ctx.device, &semCI, nullptr, &newAvailable);
    VkResult b = a == VK_SUCCESS
        ? vkCreateSemaphore(_ctx.device, &semCI, nullptr, &newFinished) : a;
    VkResult f = b == VK_SUCCESS
        ? vkCreateFence(_ctx.device, &fenceCI, nullptr, &newFence) : b;
    if (a != VK_SUCCESS || b != VK_SUCCESS || f != VK_SUCCESS) {
        if (newAvailable) vkDestroySemaphore(_ctx.device, newAvailable, nullptr);
        if (newFinished) vkDestroySemaphore(_ctx.device, newFinished, nullptr);
        if (newFence) vkDestroyFence(_ctx.device, newFence, nullptr);
        const VkResult failed = a != VK_SUCCESS ? a : b != VK_SUCCESS ? b : f;
        fprintf(stderr, "[ENGTHR] frame-sync recreation failed slot=%u VkResult=%d\n",
                frameSlot, static_cast<int>(failed));
        if (failed == VK_ERROR_DEVICE_LOST)
            noteDeviceLost("depth=2 frame-sync recreation");
        _surfaceLost = true;
        return;
    }
    if (_imageAvailableSemaphores[frameSlot])
        vkDestroySemaphore(_ctx.device, _imageAvailableSemaphores[frameSlot], nullptr);
    if (_renderFinishedSemaphores[frameSlot])
        vkDestroySemaphore(_ctx.device, _renderFinishedSemaphores[frameSlot], nullptr);
    if (_inFlightFences[frameSlot])
        vkDestroyFence(_ctx.device, _inFlightFences[frameSlot], nullptr);
    _imageAvailableSemaphores[frameSlot] = newAvailable;
    _renderFinishedSemaphores[frameSlot] = newFinished;
    _inFlightFences[frameSlot] = newFence;
}

void VulkanEngine::endFrame() {
    const auto callerEndStart = std::chrono::steady_clock::now();
    // TP device-lost arc: pick up -4s flagged by helper paths (endSingleTimeCommands,
    // texture batch, upload chunks — possibly other threads) and arm the policy.
    if (_ctx.deviceLostSeen.exchange(false, std::memory_order_acq_rel)) {
        noteDeviceLost("helper-path (deviceLostSeen)");
    }
    if (_engineThreadDepth == 2) {
        if (_engSkipFrame) { _overlay.endFrameNoRender(); return; }
        if (!_framePrepared) {
            fprintf(stderr, "[ENGTHR] depth=2 endFrame refused without Renderer_PrepareFrame handoff\n");
            _overlay.endFrameNoRender();
            return;
        }
    } else if (!recoverFrameBoundary()) {
        _overlay.endFrameNoRender();
        return;
    }

    // ── [ENGTHR] Inc-1 Step 4: the frame BODY below runs
    // on the engine-owned thread with a SAME-FRAME JOIN. Semantics are sequential —
    // the caller blocks until the body completes, so every cross-thread hazard the
    // carve recon enumerated (shared _ctx.commandPool, single graphicsQueue, per-slot
    // fence/semaphore rotation, descriptor-write fence discipline, recovery-object
    // lifetimes) is join-protected by construction: only one thread touches Vulkan
    // at any instant. Inc-0 exists to prove the thread plumbing + the sequence
    // oracle + RenderDoc survival; Inc-1 (the one-frame handoff = the ~10-15ms win)
    // adds the input copy set + queue funnel on top of this proven substrate.
    // Recovery/resize consumption stays ABOVE this line on the caller thread
    // (lane-3: recreate/TerminateProcess/WaitIdle paths must never run on the
    // engine thread; the preamble consumed them before the kick).
    // ImGui remains caller-affine: threaded mode emits, Render()s, and deep-clones
    // before publication. The engine thread only replays detached Vulkan draw data.
    // OPENGIRL_ENGINE_THREAD=0 retains the legacy inline overlay path without cloning.
    // Completed caller feed, after prepareFrame handoff and before worker kick.
    // Never scan caller registries from the overlapping body.
    _reflectionCallerGeometryRevision=rp977::residentGeometryRevision();
    prepareReflectionCapture();
    const CameraParams& shadowCamera = _engineThreadDepth==2
        ? _callerFrameInputs.frameCamera : _frameCamera;
    const bool shadowCameraSet = _engineThreadDepth==2
        ? _callerFrameInputs.cameraSet : _cameraSet;
    if (shadowCameraSet) engine_build_shadow_source_native(&shadowCamera,
        static_cast<uint32_t>(_frameCount.load(std::memory_order_relaxed)));
    if (!_engineThreadEnabled) {
        S2G_Prod_DetachFrameFeed(_inlineS2gFeed);
        SSBO_SPLIT(0, syncCommittedSceneDraws());
        _bodySceneGraphActive = _sceneGraph.isActive();
        _bodySceneCommitDirty = _sceneGraph.isCommitDirty();
        if (_bodySceneCommitDirty) {
            _batchCacheValid = false;
            _renderGraph.invalidateSecondaries();
        }
        _bodySceneCommitPidOk = _sceneGraph.commitPidOk();
        _bodySceneCommitPidDead = _sceneGraph.commitPidDead();
        _bodySceneCommitPidZero = _sceneGraph.commitPidZero();
        _bodyPaletteCount = _paletteManager.count();
        _bodySkinnedCommitMs = _sceneGraph.lastSkinnedCommitMs();
        endFrameBody();
        _bodySceneGraphActive = false;
        _bodySceneCommitDirty = false;
        _bodySceneCommitPidOk = _bodySceneCommitPidDead = _bodySceneCommitPidZero = 0;
        _bodyPaletteCount = 0;
        _bodySkinnedCommitMs = 0.0f;
        return;
    }
    if (_engineThreadDepth == 2) {
        // Caller-side same-frame material close: prepareFrame retired this slot.
        // The worker must never consume the live queue for the following frame.
        _resources.drainQueuedMaterialOperations();
        _resources.drainPendingDescriptorRewrites();
    }
    std::shared_ptr<OverlayDrawData> overlayDrawData;
    const auto imguiCloneStart = std::chrono::steady_clock::now();
    if (_overlay.isInitialized()) {
        if (_overlay.shouldRender()) {
            _overlay.emitContent();
            overlayDrawData = _overlay.finishAndClone();
        } else {
            _overlay.endFrameNoRender();
        }
    }
    _engImguiCloneMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - imguiCloneStart).count();
    EngineFrameJob* job = nullptr;
    const auto snapshotStart = std::chrono::steady_clock::now();
    if (!snapshotFrameJob(job)) {
        fprintf(stderr, "[ENGTHR] frame publication rejected before input snapshot\n");
        _overlay.endFrameNoRender();
        return;
    }
    _engSnapshotMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - snapshotStart).count();
    job->overlayDrawData = std::move(overlayDrawData);
    job->reflectionCapture = _reflectionCallerPending;
    job->reflectionGeometryRevision = _reflectionCallerGeometryRevision;
    if (_engineThreadDepth == 2) engineThreadKick();
    else engineThreadKickAndJoin();
    _engCallerEndMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - callerEndStart).count();
}

// ── [FB1S-OVL] 2026-11-26 (SPREAD paper): the `engine-build` strand ─────────────────────────
// The body was ONE serial chain on engine-frame: the frame part (SSBO writes -> record -> submit
// -> present) and THEN the skinned build for the next frame. The build's FRONT half (nearby
// snapshot, PASS-A walk, G2 decision, hydrate, PASS-B slots) is C++ over tables the caller
// cannot write while a body is in flight (every writer joins first: callerMutationBarrier) and
// it calls no ResourceManager / Vulkan API, so it now runs on this second strand WHILE the
// frame part runs. PASS-C mints materials (ResourceManager::createMaterial can grow the
// HandlePool vector that recording reads), so the build parks at its gate (draw_builder.cpp
// fbOvlGate) until the frame part is done. From there the order is exactly today's, with
// engine-frame parked in the join. The caller protocol is untouched: one kick, one body, one join.
//   PIN: strand front = FREE. Gate = PIN_SEQ(bodyBuildWindow). PASS-C..tail = PIN_ENGINE lane
//   (one engine-lane thread at a time). updateJointSSBO's serial dedup stays on engine-frame.
// Default ON; OPENGIRL_FB1S_OVL=0 = the serial tail build.
// The strand state is heap-held and never destroyed: a static std::thread would std::terminate
// at exit on any path that skips engineThreadStop().
extern "C" int  engine_skinned_body_ovl_arm(void);
extern "C" void engine_skinned_body_ovl_release(double framePartMs, int abandon);
extern "C" void engine_skinned_body_ovl_strand_enter(void);
extern "C" void engine_skinned_body_ovl_front_begin(void);   // [F1.1] opens the front-in-flight window
extern "C" int  engine_skinned_body_ovl_enabled(void);       // [F8] / [F5] 1 = the overlap arm (fixed per process)
static uint64_t bodyViewThreadCpu100ns();   // defined beside engineThreadLoop
namespace {
struct EngBuildStrand {
    std::thread th;
    std::mutex mx;
    std::condition_variable cv;
    enum State { Idle, Kicked, Done, Quit } st = Idle;   // guarded by mx
    double buildMs = 0.0;                                 // the build's WORK wall (the tick excludes the gate wait)
    uint64_t cpu100ns = 0, cycles = 0;                    // the strand's share of this body, for [BODYVIEW]
};
EngBuildStrand& engBuildStrand() { static EngBuildStrand* s = new EngBuildStrand; return *s; }
uint64_t g_ebsJobCpu100ns = 0, g_ebsJobCycles = 0;       // engine-frame only: the joined strand's share
uint64_t g_ebsNoStrandKicks = 0;                          // engine-frame only: [HPC #2] kicks refused, no strand
}
static void engBuildStrandLoop() {
    g_isEngineFrameThread = true;   // engine lane: barrier sites are no-ops here, exactly as on engine-frame
    ThreadLedger_RegisterThisThread("engine-build");
    engine_skinned_body_ovl_strand_enter();
    EngBuildStrand& s = engBuildStrand();
    for (;;) {
        {
            std::unique_lock<std::mutex> lk(s.mx);
            s.cv.wait(lk, [&s] { return s.st == EngBuildStrand::Kicked || s.st == EngBuildStrand::Quit; });
            if (s.st == EngBuildStrand::Quit) return;
        }
        const uint64_t c0 = bodyViewThreadCpu100ns(), y0 = ThreadLedger_ThreadCycles();
        const double ms = engine_skinned_body_build_tick();
        const uint64_t c1 = bodyViewThreadCpu100ns(), y1 = ThreadLedger_ThreadCycles();
        {
            std::lock_guard<std::mutex> lk(s.mx);
            s.buildMs = ms;
            s.cpu100ns = c1 >= c0 ? c1 - c0 : 0;
            s.cycles = y1 >= y0 ? y1 - y0 : 0;
            s.st = EngBuildStrand::Done;
        }
        s.cv.notify_all();
    }
}
// [F8] The strand is created ONCE, at engine-thread start (hs-render, before the engine-frame thread exists), when
// the overlap is enabled: a std::thread that cannot start then fails at startup, not inside a body with the gate
// closed. Not a frame node. st is reset because a stopped strand left Quit behind.
static void engBuildStrandStart() {
    if (!engine_skinned_body_ovl_enabled()) return;
    EngBuildStrand& s = engBuildStrand();
    std::lock_guard<std::mutex> lk(s.mx);
    if (s.th.joinable()) return;
    s.st = EngBuildStrand::Idle;
    s.th = std::thread(engBuildStrandLoop);
}
// PIN_ENGINE (engine-frame): start this body's build on the strand. Its gate is already closed.
// [HPC #2] false = there is no strand (not joinable): nothing is kicked, and the caller runs the serial tick. This
// replaces an assert, which NDEBUG compiles out; with no strand, the kick then hung engBuildStrandJoin forever.
// front_begin sits behind the test, because a window opened with no strand to close it would count every later
// engine-frame write. It still runs before the strand can start, since the strand waits for Kicked.
static bool engBuildStrandKick() {
    EngBuildStrand& s = engBuildStrand();
    {
        std::lock_guard<std::mutex> lk(s.mx);
        if (!s.th.joinable()) return false;   // [F8] engBuildStrandStart creates it; a miss is counted by the caller
        engine_skinned_body_ovl_front_begin();   // [F1.1] PIN_ENGINE: the window opens before the strand can start
        s.st = EngBuildStrand::Kicked;
    }
    s.cv.notify_all();
    return true;
}
// PIN_ENGINE (engine-frame): wait for the strand's build. The body is not Done before this returns.
// [ENGTHR-WAIT] 2026-12-13: `frame` names the line; the span covers the s.mx acquire + the wait.
static double engBuildStrandJoin(long long frame) {
    EngBuildStrand& s = engBuildStrand();
    const auto ewT0 = std::chrono::steady_clock::now();
    std::unique_lock<std::mutex> lk(s.mx);
    s.cv.wait(lk, [&s] { return s.st == EngBuildStrand::Done; });
    s.st = EngBuildStrand::Idle;
    g_ebsJobCpu100ns += s.cpu100ns;
    g_ebsJobCycles += s.cycles;
    const double buildMs = s.buildMs;
    const auto ewT1 = std::chrono::steady_clock::now();
    lk.unlock();
    engthrWaitNote("strandJoin", "ovlBody",
                   std::chrono::duration<double, std::milli>(ewT1 - ewT0).count(), frame, ewT1);
    return buildMs;
}
static void engBuildStrandStop() {
    EngBuildStrand& s = engBuildStrand();
    {
        std::lock_guard<std::mutex> lk(s.mx);
        if (!s.th.joinable()) return;
        s.st = EngBuildStrand::Quit;
    }
    s.cv.notify_all();
    s.th.join();
}

void VulkanEngine::endFrameBody() {
    // P10E: CPU timing instrumentation (saved to members for split-frame support)
    LARGE_INTEGER cpuEnd;
    QueryPerformanceFrequency(&_cpuFreqSaved);
    QueryPerformanceCounter(&_cpuStartSaved);

    // S25: Fence wait + staging cleanup may have been done early by prepareFrame()
    if (_bodyFrameJob && _engineThreadDepth == 2 && !_framePrepared) {
        fprintf(stderr, "[ENGTHR] depth=2 job published without Renderer_PrepareFrame boundary\n");
        _bodyFrameJob->status = EngineFrameJob::Status::RecordError;
        _bodyFrameJob->result = VK_ERROR_INITIALIZATION_FAILED;
        return;
    }
    if (!(_bodyFrameJob && _engineThreadDepth == 2))
        prepareFrame();

    QueryPerformanceCounter(&_cpuAfterFenceSaved);

    // P12c: UIRenderer beginFrame now in VulkanEngine::beginFrame() — must happen before
    // bridge capture window so LLUI draws aren't erased. Fence wait above ensures pool is safe.

    // P8a-1: Read back GPU timestamps from previous frame (same pool index as current)
    SSBO_SPLIT(1, readTimestampResults());
    QueryPerformanceCounter(&_cpuAfterTimestampsSaved);

    QueryPerformanceCounter(&_cpuBeforeAcquireSaved);
    uint32_t& acquiredImageIndex = (_bodyFrameJob && _engineThreadDepth == 2)
        ? _bodyFrameJob->acquiredImageIndex : _acquiredImageIndex;
    VkResult acquireResult = vkAcquireNextImageKHR(
        _ctx.device, _swapchain.swapchain(), UINT64_MAX,
        _imageAvailableSemaphores[_currentFrame], VK_NULL_HANDLE, &acquiredImageIndex);
    QueryPerformanceCounter(&_cpuAfterAcquireSaved);

    if (acquireResult == VK_ERROR_OUT_OF_DATE_KHR) {
        if (_bodyFrameJob && _engineThreadDepth == 2) {
            _bodyFrameJob->status = EngineFrameJob::Status::AcquireOutOfDate;
            _bodyFrameJob->result = acquireResult;
            return;
        }
        // Query fresh surface caps instead of reading stale swapchain extent
        VkSurfaceCapabilitiesKHR freshCaps = {};
        vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx.physicalDevice, _ctx.surface, &freshCaps);
        if (freshCaps.currentExtent.width > 0 && freshCaps.currentExtent.height > 0) {
            _pendingWidth = freshCaps.currentExtent.width;
            _pendingHeight = freshCaps.currentExtent.height;
        } else {
            // Surface transiently 0x0 (refresh rate change) — skip this frame, retry next
            if (!_bodyFrameJob) _overlay.endFrameNoRender(); return;
        }
        recreateSwapchain();
        if (!_bodyFrameJob) _overlay.endFrameNoRender(); return;
    }
    if (acquireResult == VK_ERROR_SURFACE_LOST_KHR || acquireResult == VK_ERROR_DEVICE_LOST) {
        if (_bodyFrameJob && _engineThreadDepth == 2) {
            _bodyFrameJob->status = acquireResult == VK_ERROR_DEVICE_LOST
                ? EngineFrameJob::Status::AcquireDeviceLost : EngineFrameJob::Status::AcquireSurfaceLost;
            _bodyFrameJob->result = acquireResult;
            return;
        }
        // KVM switch or display device change — surface is dead, rebuild next frame
        fprintf(stderr, "KVM recovery: acquire returned %d — rebuilding surface\n", (int)acquireResult);
        if (acquireResult == VK_ERROR_DEVICE_LOST) noteDeviceLost("vkAcquireNextImageKHR");
        _surfaceLost = true;
        if (!_bodyFrameJob) _overlay.endFrameNoRender(); return;
    }
    if (acquireResult != VK_SUCCESS && acquireResult != VK_SUBOPTIMAL_KHR) {
        fprintf(stderr, "Failed to acquire swapchain image: %d\n", (int)acquireResult);
        if (_bodyFrameJob && _engineThreadDepth == 2) {
            _bodyFrameJob->status = EngineFrameJob::Status::AcquireError;
            _bodyFrameJob->result = acquireResult;
        }
        if (!_bodyFrameJob) _overlay.endFrameNoRender(); return;
    }

    // [FB1S-OVL] PIN_SEQ(bodyBuildWindow). Acquire succeeded, so this body reaches the SSBO
    // writes: start the skinned build's front half on the engine-build strand NOW instead of
    // after present. The guard is the window's other end. It opens the build's gate (PASS-C
    // may start) and joins the strand where the tick used to run, and also on every early exit
    // below (record / submit error), so a body never reports Done with its build still running.
    // [F3] On such an early exit the destructor releases with abandon = 1: the build stops at its gate (no PASS-C,
    // no mint, no tail) and leaves the build owed, as the serial arm does when it never reaches its tail tick.
    // The normal join at the body's tail passes abandon = 0.
    struct OvlBodyGuard {
        VulkanEngine* eng; bool kicked = false, joined = false;
        std::chrono::steady_clock::time_point kickTp{};   // [F4] engine-frame clock: taken just before the kick
        void join(double framePartMs, int abandon = 0) {
            if (!kicked || joined) return;
            joined = true;
            engine_skinned_body_ovl_release(framePartMs, abandon);
            eng->_engBodyBuildMs = static_cast<float>(
                engBuildStrandJoin(static_cast<long long>(eng->engineFrameCount())));
        }
        ~OvlBodyGuard() { join(0.0, 1); }
    } ovlBody{this};
    if (_bodyFrameJob && _engineThreadDepth == 2 && engine_skinned_body_ovl_arm()) {
        ovlBody.kickTp = std::chrono::steady_clock::now();   // [F4] PIN_ENGINE: the frame part's clock starts here
        if (engBuildStrandKick()) {
            ovlBody.kicked = true;
        } else {
            // [HPC #2] PIN_ENGINE: no strand, so this body runs the serial tick at its tail (kicked stays false). The
            // gate that ovl_arm closed is a no-op off the strand, and the next arm reopens it. Counted, and printed at
            // count 1, 2, 4, ... so that a missing strand is loud but cannot flood the log.
            const uint64_t nNs = ++g_ebsNoStrandKicks;
            if ((nNs & (nNs - 1)) == 0) {
                fprintf(stdout, "[FB1S-OVL] NO-STRAND kick: no engine-build strand, serial tick instead (count=%llu)\n",
                        (unsigned long long)nNs);
                fflush(stdout);
            }
        }
    }

    // P10E: Moved fence reset to just before vkQueueSubmit (below) so that
    // if we bail out early (begin/end cmd buffer error), the fence stays signaled
    // and the next frame's WaitForFences doesn't deadlock.

    // S25: setCurrentFrame now done in prepareFrame() (called above or by shim earlier).
    // Redundant call removed — prepareFrame() is idempotent and already sets it.

    // PIN_ENGINE: prepareFrame retired this slot before the descriptor bridge.
    SSBO_SPLIT(7, updateCelestialTexturesForFrame());
    SSBO_SPLIT(6, updateSceneUBO());
    SSBO_SPLIT(5, updateLightSSBO());
    beginReflectionFrame();
    struct ReflectionRecordGuard {
        rp977::Owner& owner; unsigned slot; bool submitted=false;
        ~ReflectionRecordGuard(){if(!submitted)owner.abortedRecording(slot);}
    } reflectionRecordGuard{_reflectionOwner,_currentFrame};

    // Preserve the existing pre-batch count policy, then build this frame's
    // static batches before fingerprinting their alpha coverage. Joint/shadow
    // derivation remains below dirty detection as required by its lazy path.
    const auto shadowOpaqueInputCount = _opaqueDrawList.size();
    const auto shadowSkinnedInputCount = _skinnedOpaqueDrawList.size();
    const auto shadowTransparentInputCount = _transparentDrawList.size();
    SSBO_SPLIT(3, updateTransformSSBO());

    // --- Shadow dirty detection ---
    // Rung 1c (2026-07-11 bottleneck report): computed BEFORE updateJointSSBO so that
    // call's skinned-shadow batch derive can be gated on _shadowDirty (lazy-on-consume —
    // the shadow render pass further down consumes the derive on the same frame it is
    // built). This is a pure hoist of the detection: draw-list sizes + cam/sun are already
    // final after the scene-graph commit above and are independent of the SSBO uploads, so
    // _shadowDirty is bit-identical to computing it at the old post-SSBO site.
    {
        // S3 SHADOW-PASS witness emit (2026-08-01, task #40). Placed at the TOP of the
        // dirty block, BEFORE any of this frame's counters move, so every frame counted
        // here is fully retired and the invariant is exact with no off-by-one:
        //
        //     built == ran        (every pass put in the graph also recorded)
        //     built + skipped == shadow-eligible frames
        //
        // built > ran means the render graph carried a shadow pass whose commands never
        // got recorded — a frame rendered against a shadow map that was never drawn.
        // That is the dropout the owner saw as whole frames with no shading, and before
        // this line it was completely invisible: nothing logged it and the map silently
        // kept whatever it last held (or undefined contents on the first occurrence).
        {
            const uint64_t retired = _shadowPassBuilt + _shadowPassSkipped;
            const uint64_t kEvery = 300;
            if (retired && (retired % kEvery) == 0 && retired != _lastShadowWitnessEmit) {
                _lastShadowWitnessEmit = retired;
                if (_shadowPassBuilt > _shadowPassRan)
                    _shadowDropoutSeen = _shadowPassBuilt - _shadowPassRan;
                const double avgCasters = _shadowPassRan
                    ? static_cast<double>(_shadowCasterAccum) / static_cast<double>(_shadowPassRan)
                    : 0.0;
                fprintf(stdout,
                        "[SHADOW-PASS] ran=%llu skipped=%llu casters=avg%.0f res=%u maxSkipRun=%u%s\n",
                        static_cast<unsigned long long>(_shadowPassRan),
                        static_cast<unsigned long long>(_shadowPassSkipped),
                        avgCasters,
                        ShadowSystem::mapSize(),
                        _shadowMaxSkipRun,
                        _shadowDropoutSeen
                            ? " *** DROPOUT: built>ran, frames rendered against an undrawn"
                              " shadow map ***" : "");
                if (_shadowDropoutSeen)
                    fprintf(stderr, "[SHADOW-PASS] DROPOUT built=%llu ran=%llu (delta=%llu)\n",
                            static_cast<unsigned long long>(_shadowPassBuilt),
                            static_cast<unsigned long long>(_shadowPassRan),
                            static_cast<unsigned long long>(_shadowDropoutSeen));
            }
        }

        // ================================================================
        // V1-f SUBMIT CENSUS — publish + reset, once per frame ( 4.1 row V1-f)
        // ================================================================
        // This block is the engine's one provably per-frame site (bar P3's
        // dirtyFrames/totalFrames rests on that), so it is where the submit
        // tallies roll over. At this instant _frameSubmitsThisFrame holds the
        // PREVIOUS frame's submits -- which is the right lag anyway, since the
        // GPU timestamps it sits beside are read back a frame or two late.
        _frameSubmitsPublished = _frameSubmitsThisFrame;
        _frameSubmitsThisFrame = 0;
        {
            const uint64_t auxNow = submitcensus::auxSubmitTotal();
            _auxSubmitsPublished  = static_cast<uint32_t>(auxNow - _auxSubmitsAtFrameStart);
            _auxSubmitsAtFrameStart = auxNow;
        }

        // ================================================================
        // V1-e ARM RESOLVE (board _NEXTRUNG_BOARD_2026-08-10.md  4.1/ 4.3)
        // ================================================================
        // Resolved ONCE, then held. The arms differ ONLY in the two integers
        // handed to shadowtrig::countTriggerFires below — every other line of
        // this frame, including all seven census counters, is identical
        // between them. That is  4.1's both-arms-pay rail.
        //
        // Ships DEFAULT-ON (opt-OUT OPENGIRL_SHADOW_HYST=0), per the
        // ship-core-features-default-on rule.
        if (_shHystMode < 0) {
            const char* eOff  = og_getenv("OPENGIRL_SHADOW_HYST");
            const char* eNeg  = og_getenv("OPENGIRL_SHADOW_HYST_NEGCTL");
            const char* ePP   = og_getenv("OPENGIRL_SHADOW_HYST_PINGPONG");
            const char* eAbs  = og_getenv("OPENGIRL_SHADOW_HYST_ABS");
            const char* eRel  = og_getenv("OPENGIRL_SHADOW_HYST_REL_PM");
            const char* eVpNc = og_getenv("OPENGIRL_SHADOW_VP_NEGCTL");
            if (eAbs && eAbs[0]) _shHystAbs   = static_cast<uint32_t>(atoi(eAbs));
            if (eRel && eRel[0]) _shHystRelPm = static_cast<uint32_t>(atoi(eRel));
            _shHystPingPong = (ePP && ePP[0] == '1');
            _shadowVpNegCtl = (eVpNc && eVpNc[0] == '1');
            // ============================================================
            // *** V1-e IS WITHDRAWN AND SHIPS DORMANT (2026-08-10). ***
            // ============================================================
            // This is a deliberate exception to the ship-default-on rule, and the
            // rule's own text names the exception: a feature ships ON when the
            // project needs it. V1-e is not merely unproven -- it is proven to
            // AMPLIFY a convicted correctness defect, so shipping it on would ship
            // a known-worse frame.
            //
            // Bar P6 PASSED, and passed hugely: within-leg ping-pong measured the
            // dirty rate falling from armOff 91.4 % to armOn 8.1 %, +83.3 pp
            // against a >= 20 pp bar, at DROPOUT = 0. It is withdrawn on  4.7's
            // CORRECTNESS gate, not on magnitude.
            //
            // THE REASON, measured on the 2026-08-10 leg matrix:
            // the [SHADOW-VP] oracle fires on the hysteresis-OFF baseline too
            // (vpMismOff = 5/1002 reuse frames), which convicts the ENGINE, not
            // this rung -- updateSceneUBO() at vk_engine.cpp:6171 runs BEFORE
            // _shadowDirty is recomputed at :6238, so the cache-refresh guard at
            // :10171 branches on the PREVIOUS frame's dirty state. Because the
            // light VP is snapped to a 24 m SHADOW_GRID, one wrong refresh poisons
            // every subsequent reuse frame until the next rebuild (leg C1: 350
            // mismatches from only 81 rebuilds). The defect is motion-gated --
            // 0 of 5 259 settled reuse frames -- and its rate SCALES WITH REUSE:
            // 0.50 % baseline -> 1.21 % with hysteresis -> 10.9 % under the NEGCTL.
            //
            // V1-e's whole mechanism is "make reuse more common". It therefore
            // multiplies that defect ~2.4x. It stays dormant until :6171/:6238 is
            // fixed, at which point the [SHADOW-VP] NEGCTL also becomes
            // discriminating (today it is redundant with the bug it was meant to
            // detect, and read BELOW its own arm's baseline rate).
            //
            // Full evidence: _V1_LEG_RESULTS_2026-08-10.md.
            // DO NOT flip this to default-ON to satisfy the ship-default-on rule
            // without first fixing the ordering defect above.
            //
            // OPENGIRL_SHADOW_HYST=1 still arms it explicitly, for the re-proposal
            // leg. Unset now means OFF -- an opt-IN, and the one place in this tree
            // where that is the correct polarity.
            if (eNeg && eNeg[0] == '1')
                _shHystMode = static_cast<int>(shadowtrig::HystArm::NegCtl);
            else if (eOff && eOff[0] == '1')
                _shHystMode = static_cast<int>(shadowtrig::HystArm::On);
            else
                _shHystMode = static_cast<int>(shadowtrig::HystArm::Off);   // WITHDRAWN: dormant
            fprintf(stdout,
                    "[SHADOW-TRIG] INIT arm=%s pingPong=%d abs=%u relPm=%u vpNegCtl=%d"
                    "  (V1-b census UNCONDITIONAL; V1-e WITHDRAWN+DORMANT 2026-08-10 --"
                    " amplifies the :6171/:6238 shadow-VP defect; OPENGIRL_SHADOW_HYST=1"
                    " to arm for a re-proposal leg)\n",
                    shadowtrig::armName(static_cast<shadowtrig::HystArm>(_shHystMode)),
                    _shHystPingPong ? 1 : 0, _shHystAbs, _shHystRelPm,
                    _shadowVpNegCtl ? 1 : 0);
            fflush(stdout);
        }

        // Within-leg pairing ( 4.3): the ping-pong alternates the arm on frame
        // parity INSIDE one process, which is the only honest way to measure
        // this bench — the G2 lottery moved cands/build 3.3x on one binary
        // today, so nothing may be compared between legs.
        const shadowtrig::HystArm baseArm =
            static_cast<shadowtrig::HystArm>(_shHystMode);
        shadowtrig::HystArm armThisFrame = baseArm;
        if (_shHystPingPong && baseArm != shadowtrig::HystArm::NegCtl) {
            armThisFrame = ((_frameCount.load(std::memory_order_relaxed) & 1ull) == 0ull)
                             ? shadowtrig::HystArm::On : shadowtrig::HystArm::Off;
        }
        _shHystArmOnThisFrame = (armThisFrame != shadowtrig::HystArm::Off);
        const shadowtrig::HystParams hyst =
            shadowtrig::paramsFor(armThisFrame, _shHystAbs, _shHystRelPm);

        const float* sunDir = _frameEnv.sunDirection;
        const float* camPos = _frameCamera.position;
        bool sunChanged = (fabsf(sunDir[0] - _lastShadowSunDir[0]) > 0.001f ||
                           fabsf(sunDir[1] - _lastShadowSunDir[1]) > 0.001f ||
                           fabsf(sunDir[2] - _lastShadowSunDir[2]) > 0.001f);
        bool camMoved   = (fabsf(camPos[0] - _lastShadowCamXZ[0]) > 1.0f ||
                           fabsf(camPos[1] - _lastShadowCamY) > 1.0f ||
                           fabsf(camPos[2] - _lastShadowCamXZ[1]) > 1.0f);
        uint32_t opqCount = static_cast<uint32_t>(shadowOpaqueInputCount);
        uint32_t skCount  = static_cast<uint32_t>(shadowSkinnedInputCount);
        /* FOLIAGE-ALPHA shadow v2: the transparent pool casts shadows now, so a
         * transparent-count change (foliage streaming in/out) must dirty the map
         * too — else new trees cast nothing until the mod-60 rebuild. */
        uint32_t trCount  = static_cast<uint32_t>(shadowTransparentInputCount);

        // RAW (master-#5) count triggers, kept so the census can report what the
        // OLD policy would have done on the SAME frame — the hysteresis-damped
        // count is then just rawFired - effectiveFired, with no second leg.
        const bool drawCountChangedRaw   = (opqCount != _lastShadowOpaqueCount);
        const bool skinnedCountChangedRaw = (skCount != _lastShadowSkinnedCount);
        const bool transparentCountChangedRaw = (trCount != _lastShadowTransparentCount);

        // V1-e: the effective triggers. On the Off arm these are bit-identical
        // to the raw ones (witnessed exhaustively in
        // engine/tests/shadow_trigger_selftest.cpp, 0 mismatches).
        bool drawCountChanged =
            shadowtrig::countTriggerFires(opqCount, _lastShadowOpaqueCount, hyst);
        bool skinnedCountChanged =
            shadowtrig::countTriggerFires(skCount, _lastShadowSkinnedCount, hyst);
        bool transparentCountChanged =
            shadowtrig::countTriggerFires(trCount, _lastShadowTransparentCount, hyst);

        // Counts do not change when an alpha texture or material is replaced.
        // Bind shadow reuse to the current alpha batches and their actual base
        // texture views. Pack only coverage inputs, avoiding struct padding.
        uint64_t alphaSignature = 14695981039346656037ull;
        auto alphaWord = [&](uint64_t word) {
            alphaSignature ^= word;
            alphaSignature *= 1099511628211ull;
        };
        auto alphaFloat = [&](float value) {
            uint32_t bits;
            memcpy(&bits, &value, sizeof(bits));
            alphaWord(bits);
        };
        auto alphaBatches = [&](const std::vector<DrawBatch>& batches) {
            alphaWord(batches.size());
            for (const auto& batch : batches) {
                alphaWord(batch.material);
                const auto* material = _resources.getMaterial(batch.material);
                if (!material) continue;
                const auto& params = material->params;
                alphaWord((uint64_t)_resources.resolveTextureView(params.albedoTexture, VK_NULL_HANDLE));
                alphaWord(static_cast<uint32_t>(params.alphaMode));
                alphaFloat(params.baseColor[3]);
                alphaFloat(params.alphaCutoff);
                alphaWord(params.isPBR);
                alphaWord(params.fullbright);
                alphaWord(params.uvTransformIsKHR[0]);
                alphaWord(params.samplerCodes[0]);
                // [TEXANIM] an animated copy's UV moves every frame; hashing it re-rendered the shadow map on 99.6 % of
                // FSI frames (+3.5 ms GPU). Its shadow follows the other triggers + the periodic animation rebuild.
                if (material->texanimCopy) continue;
                for (float value : params.uvTransform[0].scale) alphaFloat(value);
                alphaFloat(params.uvTransform[0].rotation);
                for (float value : params.uvTransform[0].offset) alphaFloat(value);
            }
        };
        alphaBatches(_pbrMaskShadowBatches);
        alphaBatches(_transparentBatches);
        const bool alphaCoverageChanged = alphaSignature != _lastShadowAlphaSignature;

        const bool shadowFeedChanged=_shadowCurrentSource &&
            _shadowCurrentSource->sourceFrame != _shadowRecordedSourceFrame;
        _shadowDirty = !_shadowMapValid || !_farShadowMapValid || sunChanged || camMoved ||
                       shadowFeedChanged || drawCountChanged || skinnedCountChanged ||
                       transparentCountChanged || alphaCoverageChanged ||
                       _shadowSkipCount >= 60;  // periodic rebuild for animation
        const uint64_t pos16Frame=_frameCount.load(std::memory_order_relaxed);
        if(_resources.skinPosition16.probeDue(pos16Frame)) _shadowDirty=true;
        /* [DECIM-PROBE] a probe frame re-renders the SHADOW MAP in every arm (from that arm's batches): otherwise the
         * cached map, drawn earlier from other geometry, lights the reference HIGH surface with coarse casters (the
         * 09-23 dcP2 "darker body" samples). Diagnostic only; the probe is default OFF. */
        if(decimProbeDue(pos16Frame)) _shadowDirty=true;
        // [SHADOWS-OFF] while Off the pass runs only to (re)validate the map: once after the switch (setShadowsOff
        // cleared _shadowMapValid) or after any other invalidation. That run clears to "far" and draws no casters.
        if(_shadowsOff) _shadowDirty = !_shadowMapValid || !_farShadowMapValid;

        // ── FIX 2 (2026-08-10): the shadow-VP cache refresh, at last, on THIS frame's
        // dirty state. Must run here — after the assignment above, before the
        // [SHADOW-VP] oracle below (:6435) and before the shadow pass is added to the
        // render graph (:6639), which is what binds the UBO the map is drawn with.
        // Full mechanism + the flagged "did not move the call sites" deviation: vk_engine.h.
        applyShadowVpCachePolicy();

        // ================================================================
        // V1-b CENSUS — seven triggers, each evaluated and counted
        // INDEPENDENTLY of the OR above ( 4.1 row V1-b, bar P3)
        // ================================================================
        // The OR short-circuits, so by the time _shadowDirty is true only the
        // FIRST true trigger is known. That is exactly the evidence  2.1's
        // open question needs: "if camMoved dominates, G2 is dead and should be
        // struck from the board; if the count triggers dominate, G2 is the
        // largest cheap rung anywhere in this document." Seven uint64
        // increments per frame; unconditional, no flag, both arms pay.
        {
            shadowtrig::TriggerSet ts{};
            ts.invalid     = !_shadowMapValid;
            ts.sun         = sunChanged;
            ts.cam         = camMoved;
            ts.draw        = drawCountChanged;
            ts.skinned     = skinnedCountChanged;
            ts.transparent = transparentCountChanged;
            ts.backstop    = (_shadowSkipCount >= 60);

            ++_shTotalFrames;
            if (ts.invalid)     ++_shTrigInvalid;
            if (ts.sun)         ++_shTrigSun;
            if (ts.cam)         ++_shTrigCam;
            if (ts.draw)        ++_shTrigDraw;
            if (ts.skinned)     ++_shTrigSkinned;
            if (ts.transparent) ++_shTrigTrans;
            if (ts.backstop)    ++_shTrigBackstop;
            if (drawCountChangedRaw)        ++_shTrigDrawRaw;
            if (skinnedCountChangedRaw)     ++_shTrigSkinRaw;
            if (transparentCountChangedRaw) ++_shTrigTransRaw;
            if (ts.countsOnly()) ++_shCountsOnly;
            if (_shadowDirty)    ++_shDirtyFrames;
            // How many count changes the hysteresis actually swallowed.
            _shHystDamped += (drawCountChangedRaw && !drawCountChanged ? 1u : 0u)
                           + (skinnedCountChangedRaw && !skinnedCountChanged ? 1u : 0u)
                           + (transparentCountChangedRaw && !transparentCountChanged ? 1u : 0u);
            // Per-arm dirty rate, so bar P6 is read WITHIN one ping-pong leg.
            if (_shHystArmOnThisFrame) {
                ++_shArmOnFrames;  if (_shadowDirty) ++_shArmOnDirty;
            } else {
                ++_shArmOffFrames; if (_shadowDirty) ++_shArmOffDirty;
            }
        }

        // ================================================================
        // [SHADOW-VP] ORACLE — the load-bearing correctness gate ( 4.4)
        // ================================================================
        // On a reuse frame the lighting shader samples the shadow map with
        // whatever _cachedLightSpaceVP holds NOW (memcpy'd into the scene UBO at
        // updateSceneUBO(), :10190). It MUST equal the VP the map was actually
        // DRAWN with, captured at the shadow pass's own execute site. Hysteresis
        // makes reuse more common, so this path gets much more traffic.
        //
        // NOT the tautology  4.4 literally specifies: `ubo.lightSpaceVP ==
        // _cachedLightSpaceVP` cannot fail, because :10190 is an unconditional
        // memcpy of one into the other. An oracle that reads 0 must be proven
        // LIVE, not proven quiet (arc1e  2.4).
        //
        // ***REGISTERED BEFORE THE LEG (see _V1_BUILD_PREREG D-3): this is
        // EXPECTED to fire on the hysteresis-OFF arm too.*** updateSceneUBO() is
        // called at :6171, BEFORE _shadowDirty is recomputed here at :6238, so
        // the `if (_shadowDirty)` guard at :10171 branches on the PREVIOUS
        // frame's dirty state. On the first cached frame after a dirty one the
        // cache is refreshed with the CURRENT camera's VP while the map still
        // holds the previous frame's content. A baseline vpMismOff > 0 convicts
        // :6171-vs-:6238 — a pre-existing engine defect and a rung of its own —
        // NOT V1-e. Which is why the counter is split by arm.
        if (!_shadowDirty && _shadowDrawnVPValid) {
            ++_shVpReuseFrames;
            if (!shadowtrig::vpMatches(_cachedLightSpaceVP.m, _shadowDrawnVP.m)) {
                if (_shHystArmOnThisFrame) ++_shVpMismOn; else ++_shVpMismOff;
            }
        }

        // ================================================================
        // [SHADOW-TRIG] heartbeat — self-identifying, and it prints the
        // SELF-WITHDRAW VERDICT so that outcome is loud, not quiet ( 4.5)
        // ================================================================
        if (_shTotalFrames > 0 && (_shTotalFrames % 300) == 0
            && _shTotalFrames != _lastShTrigEmit) {
            _lastShTrigEmit = _shTotalFrames;
            const double tot = static_cast<double>(_shTotalFrames);
            const double dirtyRate = static_cast<double>(_shDirtyFrames) / tot;
            const uint64_t censusSum = _shTrigInvalid + _shTrigSun + _shTrigCam
                                     + _shTrigDraw + _shTrigSkinned + _shTrigTrans
                                     + _shTrigBackstop;
            // P3 non-vacuity: a rebuild no counter names would make the census
            // unreadable, so say so on the line instead of in someone's head.
            const bool p3Tiles = (censusSum >= _shDirtyFrames);
            // THE SELF-WITHDRAW CONDITION ( 2.1 /  4.7). camMoved dominant =>
            // the count triggers are not carrying the rebuilds, G2 is dead.
            //
            // *** FIX 2026-08-10 (post-leg): computed from the RAW, PRE-HYSTERESIS
            // counts. *** The first cut compared the EFFECTIVE counts, which are 0
            // by construction on the NEGCTL arm -- so leg C1 printed
            // "camMoved DOMINATES -- G2 IS DEAD" on the one leg where that verdict
            // is guaranteed wrong, while the same line's raw counts (draw=3184
            // trans=3001 vs cam=78) said the opposite. A verdict line that can
            // mis-settle the question it exists to settle is worse than no line.
            // Raw counts are arm-invariant, so this now reads the same on every arm.
            //
            // And it is suppressed entirely on the NEGCTL arm regardless: with the
            // count triggers forced off, camMoved's own reference (_lastShadowCamXZ,
            // refreshed only on rebuild) goes stale and its rate stops meaning what
            // the verdict needs it to mean. Measured: cam=1/6000 on the baseline arm
            // vs cam=78/3300 under NEGCTL, from staleness alone.
            const bool camDominates =
                (_shTrigCam > _shTrigDrawRaw + _shTrigSkinRaw + _shTrigTransRaw);
            const bool verdictMeaningful = (armThisFrame != shadowtrig::HystArm::NegCtl);
            const double armOnRate = _shArmOnFrames
                ? static_cast<double>(_shArmOnDirty) / static_cast<double>(_shArmOnFrames) : 0.0;
            const double armOffRate = _shArmOffFrames
                ? static_cast<double>(_shArmOffDirty) / static_cast<double>(_shArmOffFrames) : 0.0;
            fprintf(stdout,
                "[SHADOW-TRIG] f=%llu arm=%s%s | dirty=%llu/%llu (%.1f%%)"
                " | invalid=%llu sun=%llu cam=%llu draw=%llu skin=%llu trans=%llu backstop=%llu"
                " | raw draw=%llu skin=%llu trans=%llu damped=%llu"
                " | countsOnly=%llu censusSum=%llu P3tiles=%s"
                " | armOn=%llu/%llu (%.1f%%) armOff=%llu/%llu (%.1f%%) dPP=%+.1f"
                " | VERDICT=%s\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                shadowtrig::armName(armThisFrame), _shHystPingPong ? "/pingpong" : "",
                static_cast<unsigned long long>(_shDirtyFrames),
                static_cast<unsigned long long>(_shTotalFrames), dirtyRate * 100.0,
                static_cast<unsigned long long>(_shTrigInvalid),
                static_cast<unsigned long long>(_shTrigSun),
                static_cast<unsigned long long>(_shTrigCam),
                static_cast<unsigned long long>(_shTrigDraw),
                static_cast<unsigned long long>(_shTrigSkinned),
                static_cast<unsigned long long>(_shTrigTrans),
                static_cast<unsigned long long>(_shTrigBackstop),
                static_cast<unsigned long long>(_shTrigDrawRaw),
                static_cast<unsigned long long>(_shTrigSkinRaw),
                static_cast<unsigned long long>(_shTrigTransRaw),
                static_cast<unsigned long long>(_shHystDamped),
                static_cast<unsigned long long>(_shCountsOnly),
                static_cast<unsigned long long>(censusSum),
                p3Tiles ? "yes" : "*** NO — a rebuild no counter names ***",
                static_cast<unsigned long long>(_shArmOnDirty),
                static_cast<unsigned long long>(_shArmOnFrames), armOnRate * 100.0,
                static_cast<unsigned long long>(_shArmOffDirty),
                static_cast<unsigned long long>(_shArmOffFrames), armOffRate * 100.0,
                (armOffRate - armOnRate) * 100.0,
                !verdictMeaningful
                  ? "n/a on the NEGCTL arm (count triggers forced off; camMoved's"
                    " reference goes stale and its rate stops being comparable)"
                  : (camDominates
                       ? "*** camMoved DOMINATES (raw counts) — G2 IS DEAD ***"
                       : "count-triggers carry the rebuilds (G2 lives, raw counts)"));
            // [SHADOW-VP]: separate line so a grep for the oracle never has to
            // parse the census. Non-vacuity (reuse>0) is ON the line.
            fprintf(stdout,
                "[SHADOW-VP] f=%llu arm=%s | reuse=%llu vpMismOn=%llu vpMismOff=%llu"
                " negCtl=%d | %s\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                shadowtrig::armName(armThisFrame),
                static_cast<unsigned long long>(_shVpReuseFrames),
                static_cast<unsigned long long>(_shVpMismOn),
                static_cast<unsigned long long>(_shVpMismOff),
                _shadowVpNegCtl ? 1 : 0,
                (_shVpReuseFrames == 0)
                  ? "VACUOUS — no reuse frames yet, oracle proves nothing"
                  : ((_shVpMismOn + _shVpMismOff) == 0
                       ? "clean"
                       : "*** VP MISMATCH — see PREREG D-3 before attributing to V1-e ***"));
            fflush(stdout);
        }

        if (_shadowDirty) {
            _lastShadowSunDir[0] = sunDir[0];
            _lastShadowSunDir[1] = sunDir[1];
            _lastShadowSunDir[2] = sunDir[2];
            _lastShadowCamXZ[0] = camPos[0];
            _lastShadowCamY = camPos[1];
            _lastShadowCamXZ[1] = camPos[2];
            _lastShadowOpaqueCount = opqCount;
            _lastShadowSkinnedCount = skCount;
            _lastShadowTransparentCount = trCount;
            _lastShadowAlphaSignature = alphaSignature;
            _shadowSkipCount = 0;
        } else {
            _shadowSkipCount++;
            if (static_cast<uint32_t>(_shadowSkipCount) > _shadowMaxSkipRun) _shadowMaxSkipRun = static_cast<uint32_t>(_shadowSkipCount);
            _shadowCacheHits++;
            _shadowPassSkipped++;   // S3 witness
        }
    }

    SSBO_SPLIT(4, updateJointSSBO());
    appendShadowFeedStaticBatches();
    QueryPerformanceCounter(&_cpuAfterSSBOSaved);
    if (++g_ssboSplitN % 120u == 0u) {
        const double n = 120.0;
        fprintf(stdout, "[SSBO-SPLIT] f=%llu sync=%.2f ts=%.2f drains=%.2f xform=%.2f (hiz=%.2f sort=%.2f) joint=%.2f light=%.2f ubo=%.2f celestial=%.2f skfill(pal=%.2f ib=%.2f wr=%.2f) lastkey(on=%d draws=%llu pal=%llu ib=%llu mat=%llu buf=%llu mism=%llu)\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                g_ssboSplitMs[0]/n, g_ssboSplitMs[1]/n, g_ssboSplitMs[2]/n, g_ssboSplitMs[3]/n, (double)_xformHizMs, (double)_xformSortMs,
                g_ssboSplitMs[4]/n, g_ssboSplitMs[5]/n, g_ssboSplitMs[6]/n, g_ssboSplitMs[7]/n,
                g_skFillMs[0]/n, g_skFillMs[1]/n, g_skFillMs[2]/n,
                skLastKeyOn ? 1 : 0, (unsigned long long)skLkDraws, (unsigned long long)skLkHitPal, (unsigned long long)skLkHitIb,
                (unsigned long long)skLkHitMat, (unsigned long long)skLkHitBuf, (unsigned long long)skLkMism);
        skLkDraws = skLkHitPal = skLkHitIb = skLkHitMat = skLkHitBuf = 0;
        // [SSB-MEMO] hit / fill per 120-frame window; drops cumulative. Report-only.
        fprintf(stdout, "[SSB-MEMO] f=%llu on=%d hit=%llu fill=%llu rows=%zu/%zu drops=%llu\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                ssbMemoOn ? 1 : 0, (unsigned long long)ssbHit, (unsigned long long)ssbFill,
                _ssbIbRows[0].size(), _ssbIbRows[1].size(), (unsigned long long)ssbDropCum);
        ssbHit = ssbFill = 0;
        // [SSB-CHG] o1 per 120-frame window, report-only. fail = first non-replay reason in the window.
        fprintf(stdout, "[SSB-CHG] f=%llu on=%d replay=%llu fill=%llu fail=%u draws=%llu palRep=%llu matRep=%llu"
                " palShort=%llu matShort=%llu ibHit=%llu rgHit=%llu rowsStored=%llu inval=%llu grow=%llu"
                " genBumps=%llu uPal=%u uMat=%u\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), ssbChgOn ? 1 : 0,
                (unsigned long long)ssbChgReplay, (unsigned long long)ssbChgFill, ssbChgFirstFail,
                (unsigned long long)ssbChgDraws, (unsigned long long)ssbChgPalRep, (unsigned long long)ssbChgMatRep,
                (unsigned long long)ssbChgPalShort, (unsigned long long)ssbChgMatShort, (unsigned long long)ssbChgIbHit,
                (unsigned long long)ssbChgRgHit, (unsigned long long)ssbChgRowsStored, (unsigned long long)ssbChgInval,
                (unsigned long long)ssbChgGrow, (unsigned long long)ssbChgGenBumps, _ssbChgUPal, _ssbChgUMat);
        ssbChgReplay = ssbChgFill = ssbChgDraws = ssbChgPalRep = ssbChgMatRep = ssbChgPalShort = ssbChgMatShort = 0;
        ssbChgIbHit = ssbChgRgHit = ssbChgRowsStored = ssbChgInval = ssbChgGrow = ssbChgGenBumps = 0;
        ssbChgFirstFail = 0;
        // [JSSBO-CD] cumulative counters (the scorer differences successive lines). ok=0 once any oracle mismatch
        // was seen; oracleFrames / oracleChecks / cmpSort / cmpLane / cmpNonEmpty are the oracle's liveness + coverage.
        if (_jcdOn || _jcdCount) {
            char jcdNegBuf[512]; int jno = 0;
            static const int kJcdNk[4] = {jcd::kNegStaleGroups, jcd::kNegWrongRebase, jcd::kNegStalePerm, jcd::kNegLayoutBump};
            for (int q = 0; q < 4 && jno >= 0 && static_cast<size_t>(jno) < sizeof(jcdNegBuf); ++q) {
                const int k = kJcdNk[q];
                jno += std::snprintf(jcdNegBuf + jno, sizeof(jcdNegBuf) - static_cast<size_t>(jno), "%s%llu/%llu/%llu/%llu", q ? "," : "",
                                     (unsigned long long)_jcdCnt.negArmed[k], (unsigned long long)_jcdCnt.negInjected[k],
                                     (unsigned long long)_jcdCnt.negHits[k], (unsigned long long)_jcdCnt.negVacuous[k]);
            }
            fprintf(stdout, "[JSSBO-CD] f=%llu on=%d oracle=%d count=%d sortFast=%llu sortFull=%llu "
                    "reuse=%llu/%llu/%llu build=%llu/%llu/%llu layoutBumps=%llu oracleFrames=%llu oracleChecks=%llu "
                    "cmpSort=%llu cmpLane=%llu/%llu/%llu cmpNonEmpty=%llu/%llu/%llu mismCum=%llu firstMism=%s@%llu "
                    "neg[sg,wr,sp,lb](armed/inj/hit/vac)=%s ok=%d\n",
                    static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                    _jcdOn ? 1 : 0, _jcdOracle ? 1 : 0, _jcdCount ? 1 : 0,
                    (unsigned long long)_jcdCnt.sortFast, (unsigned long long)_jcdCnt.sortFull,
                    (unsigned long long)_jcdCnt.laneReuse[0], (unsigned long long)_jcdCnt.laneReuse[1],
                    (unsigned long long)_jcdCnt.laneReuse[2], (unsigned long long)_jcdCnt.laneBuild[0],
                    (unsigned long long)_jcdCnt.laneBuild[1], (unsigned long long)_jcdCnt.laneBuild[2],
                    (unsigned long long)_jcdCnt.layoutBumpsSeen, (unsigned long long)_jcdCnt.oracleFrames,
                    (unsigned long long)_jcdCnt.oracleChecks, (unsigned long long)_jcdCnt.cmpSort,
                    (unsigned long long)_jcdCnt.cmpLane[0], (unsigned long long)_jcdCnt.cmpLane[1], (unsigned long long)_jcdCnt.cmpLane[2],
                    (unsigned long long)_jcdCnt.cmpLaneNonEmpty[0], (unsigned long long)_jcdCnt.cmpLaneNonEmpty[1],
                    (unsigned long long)_jcdCnt.cmpLaneNonEmpty[2],
                    (unsigned long long)_jcdCnt.oracleMism,
                    _jcdCnt.firstMism[0] ? _jcdCnt.firstMism : "-", (unsigned long long)_jcdCnt.oracleFirstMismFrame,
                    jcdNegBuf, _jcdCnt.oracleMism == 0 ? 1 : 0);
        }
        for (double& v : g_skFillMs) v = 0.0;
        fflush(stdout);
        for (double& v : g_ssboSplitMs) v = 0.0;
    }

    // --- Build render graph for this frame ---
    _renderGraph.reset();

    // M9: Swapchain no longer in render graph (used by composite pass instead)

    RGHandle depthHandle = _renderGraph.importTexture(
        "depth", _swapchain.depthImage(), _swapchain.depthImageView(),
        _ctx.depthFormat, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);

    // Shadow map: import with correct layout based on cache state
    VkImageLayout shadowInitLayout = _shadowMapValid
        ? VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL   // already rendered in a previous frame
        : VK_IMAGE_LAYOUT_UNDEFINED;                  // first frame
    RGHandle shadowHandle = _renderGraph.importTexture(
        "shadow_map", _shadow.shadowImage(), _shadow.shadowView(),
        // CLIFF-HEADROOM (2026-08-04): the shadow map's own format, NOT _ctx.depthFormat.
        // render_graph::importTexture infers the barrier aspect mask from the format it
        // is handed; the shadow map is depth-ONLY (D32_SFLOAT where supported), so
        // passing the swapchain's stencil-capable format here would emit
        // DEPTH|STENCIL barriers against an image with no stencil plane.
        _shadow.depthFormat(), ShadowSystem::mapSize(), ShadowSystem::mapSize(),
        shadowInitLayout);

    RGHandle farShadowHandle = _renderGraph.importTexture(
        "shadow_far", _farShadow.shadowImage(), _farShadow.shadowView(),
        _farShadow.depthFormat(), ShadowSystem::mapSize(), ShadowSystem::mapSize(),
        _farShadowMapValid ? VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL
                           : VK_IMAGE_LAYOUT_UNDEFINED);

    RGHandle gbufAlbedoHandle = _renderGraph.importTexture(
        "gbuf_albedo", _deferred.gbufAlbedoImage(), _deferred.gbufAlbedoView(),
        VK_FORMAT_R8G8B8A8_SRGB, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);
    RGHandle gbufNormalHandle = _renderGraph.importTexture(
        "gbuf_normal", _deferred.gbufNormalImage(), _deferred.gbufNormalView(),
        VK_FORMAT_R16G16B16A16_SFLOAT, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);
    RGHandle gbufPositionHandle = _renderGraph.importTexture(
        "gbuf_position", _deferred.gbufPositionImage(), _deferred.gbufPositionView(),
        _deferred.gbufPositionFormat(), _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);
    RGHandle gbufEmissiveHandle = _renderGraph.importTexture(
        "gbuf_emissive", _deferred.gbufEmissiveImage(), _deferred.gbufEmissiveView(),
        VK_FORMAT_R16G16B16A16_SFLOAT, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);
    RGHandle gbufClearcoatHandle = _renderGraph.importTexture(
        "gbuf_clearcoat", _deferred.gbufClearcoatImage(), _deferred.gbufClearcoatView(),
        VK_FORMAT_R16G16B16A16_SFLOAT, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);

    // v2 Phase 2A: per-pixel mesh-UUID-hash buffer (R32_UINT). Phase 2A.1 imports the
    // attachment so render-graph transitions land correctly; pipeline does not write yet.
    RGHandle gbufMeshHashHandle = _renderGraph.importTexture(
        "gbuf_mesh_hash", _deferred.gbufMeshHashImage(), _deferred.gbufMeshHashView(),
        VK_FORMAT_R32_UINT, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);

    // M9: HDR render target (lighting + forward write here instead of swapchain)
    RGHandle hdrHandle = _renderGraph.importTexture(
        "hdr_scene", _postProcess.hdrImage(), _postProcess.hdrView(),
        VK_FORMAT_R16G16B16A16_SFLOAT, _swapchain.renderExtent().width, _swapchain.renderExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);

    // P1: Bloom ping-pong targets + swapchain
    RGHandle bloom0Handle = _renderGraph.importTexture(
        "bloom0", _postProcess.bloomImage(0), _postProcess.bloomView(0),
        VK_FORMAT_R16G16B16A16_SFLOAT, _postProcess.bloomWidth(), _postProcess.bloomHeight(),
        VK_IMAGE_LAYOUT_UNDEFINED);
    RGHandle bloom1Handle = _renderGraph.importTexture(
        "bloom1", _postProcess.bloomImage(1), _postProcess.bloomView(1),
        VK_FORMAT_R16G16B16A16_SFLOAT, _postProcess.bloomWidth(), _postProcess.bloomHeight(),
        VK_IMAGE_LAYOUT_UNDEFINED);
    RGHandle swapchainHandle = _renderGraph.importTexture(
        "swapchain", _swapchain.images()[acquiredImageIndex], _swapchain.imageViews()[acquiredImageIndex],
        _swapchain.format(), _swapchain.presentExtent().width, _swapchain.presentExtent().height,
        VK_IMAGE_LAYOUT_UNDEFINED);

    // Scene/HUD output is either the native swapchain (the unchanged default
    // path) or an explicit render-resolution image consumed by UpscalePass.
    RGHandle renderOutputHandle = swapchainHandle;
    if (_postProcess.scaledPresent()) {
        renderOutputHandle = _renderGraph.importTexture(
            "upscale_input", _postProcess.upscaleInputImage(), _postProcess.upscaleInputView(),
            _swapchain.format(), _swapchain.renderExtent().width,
            _swapchain.renderExtent().height, VK_IMAGE_LAYOUT_UNDEFINED);
    }

    // FXAA (default-ON, opt-out OPENGIRL_FXAA=0): when enabled, composite writes
    // this LDR intermediate (swapchain format) and the FXAA pass samples it and
    // writes the swapchain. When disabled, composite writes the swapchain directly
    // and ldrHandle stays RG_INVALID (no FXAA pass added — clean bypass).
    const bool fxaaOn = _postProcess.fxaaEnabled();
    RGHandle ldrHandle = RG_INVALID;
    if (fxaaOn) {
        ldrHandle = _renderGraph.importTexture(
            "ldr_composite", _postProcess.ldrImage(), _postProcess.ldrView(),
            _swapchain.format(), _swapchain.renderExtent().width, _swapchain.renderExtent().height,
            VK_IMAGE_LAYOUT_UNDEFINED);
    }

    // --- Pass 1: Shadow (skipped when cached) ---
    if (_shadowDirty) {
        // S3 witness: BUILT is incremented here, RAN inside the execute lambda below.
        // The gap between the two is the whole point — see the [SHADOW-PASS] emit.
        _shadowPassBuilt++;
        _renderGraph.addPass("shadow")
            .write(shadowHandle,
                   VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
                   VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT,
                   VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT)
            .setRenderPass(_shadow.renderPass())
            .setFramebuffer(_shadow.framebuffer())
            .setExtent(ShadowSystem::mapSize(), ShadowSystem::mapSize())
            .setClearValues({[]{ VkClearValue v = {}; v.depthStencil = {0.0f, 0}; return v; }()})
            .setExecute([this](VkCommandBuffer cmd) {
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 0);

                const bool useShadowFeed = _shadowFeedCapacityOK && shadowSourceForRecording()!=nullptr;
                // S3 witness: commands are genuinely being recorded for this frame.
                // Counted at the TOP so it registers even if a draw list below is empty.
                _shadowPassRan++;
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::context.pass=1; jr::setOutputWriter(jr::bits(cmd),jr::generation(jr::bits(cmd))));
#endif


                // [SHADOW-VP] ORACLE, capture half ( 4.4). The shadow draws below
                // bind _sceneDescSet[_currentFrame], whose lightSpaceVP field was
                // memcpy'd from _cachedLightSpaceVP by updateSceneUBO() earlier this
                // frame. Recording it HERE — at the pass's own execute site, not at
                // the UBO write — is what makes the oracle a real comparison rather
                // than a memcpy compared against itself: from this point on, any
                // later divergence between _cachedLightSpaceVP and this snapshot is
                // a frame whose lighting samples a map drawn with a different matrix.
                _shadowDrawnVP = _cachedLightSpaceVP;
                _shadowDrawnVPValid = true;

                // S3 HARDENING: mark the map valid HERE, not at render-graph build time.
                // This is the point past which the clear + depth writes are guaranteed to
                // be in the command buffer, so it is the earliest honest place to promise
                // the next frame that the image holds real depth in a real layout.
                // Failure mode of this move is benign: if the lambda somehow never runs,
                // the flag stays false and the map is simply re-rendered next frame
                // (a little perf, never a wrong image) — the opposite of the old bug.
                _shadowMapValid = true;

                // [SHADOWS-OFF] the render pass's clear (0.0 = far) is the whole map: lighting samples it fully lit.
                // No caster is recorded. The pass's later timestamp slots are written here so the GPU timing
                // read of a clear-only pass sees every slot it expects (gpuShadow ~0).
                if (_shadowsOff) {
                    if (_ctx.timestampsSupported) {
                        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 14);
                        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 15);
                        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 1);
                    }
                    return;
                }

                VkViewport viewport = {};
                viewport.width = static_cast<float>(ShadowSystem::mapSize());
                viewport.height = static_cast<float>(ShadowSystem::mapSize());
                viewport.maxDepth = 1.0f;
                vkCmdSetViewport(cmd, 0, 1, &viewport);

                VkRect2D scissor = {};
                scissor.extent = {ShadowSystem::mapSize(), ShadowSystem::mapSize()};
                vkCmdSetScissor(cmd, 0, 1, &scissor);

                vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _shadow.pipeline());
                vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                        _shadow.pipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);

                vkCmdPushConstants(cmd,_shadow.pipelineLayout(),VK_SHADER_STAGE_VERTEX_BIT,
                                   0,sizeof(float)*16,_cachedLightSpaceVP.m);
                if (useShadowFeed)
                    drawBatchList(cmd,_shadow.pipelineLayout(),_shadowFeedBatches,false);
                else if (_supportsMultiDrawIndirect && !_shadowIndirectGroups.empty())
                    drawIndirectGroupList(cmd, _shadow.pipelineLayout(), _shadowIndirectGroups, false);
                else
                    drawBatchList(cmd, _shadow.pipelineLayout(), _shadowBatches, false);
                _shadowRecordedSourceFrame = _shadowCurrentSource
                    ? _shadowCurrentSource->sourceFrame : 0;

                // Step 0c: shadow-static-end / shadow-skinned-begin (slot 14, BOTTOM_OF_PIPE)
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 14);

                // P5b: Skinned shadow draws
                if (!useShadowFeed && !_skinnedShadowBatches.empty()) {
                    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _shadow.skinnedPipeline());
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            _shadow.skinnedPipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                    if (_supportsMultiDrawIndirect && !_skinnedShadowIndirectGroups.empty())
                        drawIndirectGroupList(cmd, _shadow.skinnedPipelineLayout(), _skinnedShadowIndirectGroups, false, nullptr, VK_NULL_HANDLE, VK_NULL_HANDLE, _shadow.skinnedPipeline(), _shadow.skinnedPipeline16());
                    else
                        drawSkinnedBatchList(cmd, _shadow.skinnedPipelineLayout(), _skinnedShadowBatches, false);
                }
                if (useShadowFeed && !_shadowFeedSkinnedBatches.empty()) {
                    vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,_shadow.skinnedPipeline());
                    vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,
                        _shadow.skinnedPipelineLayout(),0,1,&_sceneDescSet[_currentFrame],0,nullptr);
                    drawSkinnedBatchList(cmd,_shadow.skinnedPipelineLayout(),
                                         _shadowFeedSkinnedBatches,false);
                }

                // Step 0c: shadow-skinned-end / shadow-terrain-begin (slot 15, BOTTOM_OF_PIPE)
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 15);

                // Diagnostic excludes only terrain depth writes, in both feed states.
                const size_t terrainCasterRows = useShadowFeed
                    ? _shadowFeedTerrainBatches.size() : _terrainShadowBatches.size();
                if (g_terrainShadowCasterDiagOff && terrainCasterRows != 0 &&
                    !g_terrainCasterNearLogged.exchange(true))
                    fprintf(stderr, "[TerrainCasterDiag] map=near feed=%u skipped=%zu\n",
                            unsigned(useShadowFeed), terrainCasterRows);
                // P5c: Terrain shadow draws (standard shadow pipeline, uint32 indices)
                if (!g_terrainShadowCasterDiagOff && !useShadowFeed && !_terrainShadowBatches.empty()) {
                    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _shadow.pipeline());
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            _shadow.pipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                    if (_terrainShadowGroup && _supportsMultiDrawIndirect &&
                        !_terrainShadowIndirectGroups.empty())
                        drawIndirectGroupList(cmd, _shadow.pipelineLayout(),
                                              _terrainShadowIndirectGroups, false);
                    else
                        drawTerrainBatchList(cmd, _shadow.pipelineLayout(),
                                             _terrainShadowBatches, false);
                }
                if (!g_terrainShadowCasterDiagOff && useShadowFeed && !_shadowFeedTerrainBatches.empty()) {
                    vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,_shadow.pipeline());
                    vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,
                        _shadow.pipelineLayout(),0,1,&_sceneDescSet[_currentFrame],0,nullptr);
                    drawTerrainBatchList(cmd,_shadow.pipelineLayout(),
                                         _shadowFeedTerrainBatches,false);
                }

                // FOLIAGE-ALPHA shadow v2 (2026-07-05): the transparent pool casts
                // alpha-tested shadows (LL POOL_ALPHA shadow parity). Draws the SAME
                // _transparentBatches the forward pass consumes — material handles and
                // transform-SSBO indices are already assigned; drawBatchList's
                // bindMaterials guard skips any batch without a valid set-1 descriptor.
                // Without this, a face routed to forward blend (soft-alpha foliage)
                // stops casting a ground shadow entirely — trees float. Ships
                // default-ON; opt-out OPENGIRL_ALPHA_SHADOW=0.
                static const bool s_alphaShadowOn = [](){
                    const char* e = og_getenv("OPENGIRL_ALPHA_SHADOW");
                    return !(e && e[0] == '0');
                }();
                if ((useShadowFeed && !_shadowFeedMaskBatches.empty()) ||
                    (!useShadowFeed && (!_pbrMaskShadowBatches.empty() ||
                                        (s_alphaShadowOn && !_transparentBatches.empty())))) {
                    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _shadow.alphaPipeline());
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            _shadow.alphaPipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                    // MASK coverage is independent of the optional BLEND foliage shadows.
                    if (useShadowFeed)
                        drawBatchList(cmd,_shadow.alphaPipelineLayout(),_shadowFeedMaskBatches,true);
                    else {
                        drawBatchList(cmd,_shadow.alphaPipelineLayout(),_pbrMaskShadowBatches,true);
                        if (s_alphaShadowOn)
                            drawBatchList(cmd,_shadow.alphaPipelineLayout(),_transparentBatches,true);
                    }
                }

                // S3 witness: total casters actually submitted to the map this frame.
                // Tallied here (not at the top) so the alpha-shadow pool is counted
                // only when that pass really ran — an over-count would mask the very
                // "casters collapsed to near-zero" signature this line exists to catch.
                _shadowCasterAccum += useShadowFeed
                    ? _shadowFeedBatches.size()+_shadowFeedMaskBatches.size()
                      +_shadowFeedSkinnedBatches.size()+(g_terrainShadowCasterDiagOff ? 0u : _shadowFeedTerrainBatches.size())
                    : _shadowBatches.size()+_pbrMaskShadowBatches.size()
                      +_skinnedShadowBatches.size()+(g_terrainShadowCasterDiagOff ? 0u : _terrainShadowBatches.size())
                      +(s_alphaShadowOn ? _transparentBatches.size() : 0u);

                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 1);
            });
        // S3 HARDENING (2026-08-01): moved INSIDE the execute lambda (below) — see the
        // note at the [SHADOW-PASS] emit. Setting it here marked the map valid at
        // render-graph BUILD time, so a frame that died before execute (the
        // vkBeginCommandBuffer bail at the "P10E" site) left _shadowMapValid=true over
        // an image that was never rendered or transitioned. The next frame then
        // imported it as SHADER_READ_ONLY_OPTIMAL while it was really UNDEFINED, and
        // the lighting pass sampled undefined depth.
    }

    if (_shadowDirty) {
        _renderGraph.addPass("shadow_far")
            .write(farShadowHandle,VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
                   VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT,
                   VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT |
                   VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT)
            .setRenderPass(_farShadow.renderPass())
            .setFramebuffer(_farShadow.framebuffer())
            .setExtent(ShadowSystem::mapSize(),ShadowSystem::mapSize())
            .setClearValues({[]{ VkClearValue v{}; v.depthStencil={0.0f,0}; return v; }()})
            .setExecute([this](VkCommandBuffer cmd) {
                // [SHADOWS-OFF] clear-only, as the near pass: the far map reads "far" (fully lit), no casters.
                if (_shadowsOff) { _farShadowMapValid=true; return; }
                const bool useShadowFeed=_shadowFeedCapacityOK && shadowSourceForRecording()!=nullptr;
                const auto size=ShadowSystem::mapSize();
                VkViewport viewport{}; viewport.width=float(size); viewport.height=float(size);
                viewport.maxDepth=1.0f; vkCmdSetViewport(cmd,0,1,&viewport);
                VkRect2D scissor{}; scissor.extent={size,size};
                vkCmdSetScissor(cmd,0,1,&scissor);
                auto bind=[&](VkPipeline pipeline,VkPipelineLayout layout) {
                    vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,pipeline);
                    vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,layout,
                                            0,1,&_sceneDescSet[_currentFrame],0,nullptr);
                    vkCmdPushConstants(cmd,layout,VK_SHADER_STAGE_VERTEX_BIT,
                                       0,sizeof(float)*16,_cachedFarLightSpaceVP.m);
                };
                bind(_farShadow.pipeline(),_farShadow.pipelineLayout());
                if (useShadowFeed)
                    drawBatchList(cmd,_farShadow.pipelineLayout(),_shadowFeedBatches,false);
                else if (_supportsMultiDrawIndirect && !_shadowIndirectGroups.empty())
                    drawIndirectGroupList(cmd,_farShadow.pipelineLayout(),_shadowIndirectGroups,false);
                else drawBatchList(cmd,_farShadow.pipelineLayout(),_shadowBatches,false);
                if (!useShadowFeed && !_skinnedShadowBatches.empty()) {
                    bind(_farShadow.skinnedPipeline(),_farShadow.skinnedPipelineLayout());
                    if (_supportsMultiDrawIndirect && !_skinnedShadowIndirectGroups.empty())
                        drawIndirectGroupList(cmd,_farShadow.skinnedPipelineLayout(),
                                              _skinnedShadowIndirectGroups,false,nullptr,
                                              VK_NULL_HANDLE,VK_NULL_HANDLE,
                                              _farShadow.skinnedPipeline(),_farShadow.skinnedPipeline16());
                    else drawSkinnedBatchList(cmd,_farShadow.skinnedPipelineLayout(),
                                               _skinnedShadowBatches,false);
                }
                if (useShadowFeed && !_shadowFeedSkinnedBatches.empty()) {
                    bind(_farShadow.skinnedPipeline(),_farShadow.skinnedPipelineLayout());
                    drawSkinnedBatchList(cmd,_farShadow.skinnedPipelineLayout(),
                                         _shadowFeedSkinnedBatches,false);
                }
                const size_t farTerrainCasterRows = useShadowFeed
                    ? _shadowFeedTerrainBatches.size() : _terrainShadowBatches.size();
                if (g_terrainShadowCasterDiagOff && farTerrainCasterRows != 0 &&
                    !g_terrainCasterFarLogged.exchange(true))
                    fprintf(stderr, "[TerrainCasterDiag] map=far feed=%u skipped=%zu\n",
                            unsigned(useShadowFeed), farTerrainCasterRows);
                if (!g_terrainShadowCasterDiagOff && !useShadowFeed && !_terrainShadowBatches.empty()) {
                    bind(_farShadow.pipeline(),_farShadow.pipelineLayout());
                    if (_terrainShadowGroup && _supportsMultiDrawIndirect &&
                        !_terrainShadowIndirectGroups.empty())
                        drawIndirectGroupList(cmd,_farShadow.pipelineLayout(),
                                              _terrainShadowIndirectGroups,false);
                    else drawTerrainBatchList(cmd,_farShadow.pipelineLayout(),
                                              _terrainShadowBatches,false);
                }
                if (!g_terrainShadowCasterDiagOff && useShadowFeed && !_shadowFeedTerrainBatches.empty()) {
                    bind(_farShadow.pipeline(),_farShadow.pipelineLayout());
                    drawTerrainBatchList(cmd,_farShadow.pipelineLayout(),
                                         _shadowFeedTerrainBatches,false);
                }
                static const bool alphaOn=[] {
                    const char* e=og_getenv("OPENGIRL_ALPHA_SHADOW");
                    return !(e && e[0]=='0');
                }();
                if ((useShadowFeed && !_shadowFeedMaskBatches.empty()) ||
                    (!useShadowFeed && (!_pbrMaskShadowBatches.empty() ||
                                        (alphaOn && !_transparentBatches.empty())))) {
                    bind(_farShadow.alphaPipeline(),_farShadow.alphaPipelineLayout());
                    if (useShadowFeed)
                        drawBatchList(cmd,_farShadow.alphaPipelineLayout(),
                                      _shadowFeedMaskBatches,true);
                    else {
                        drawBatchList(cmd,_farShadow.alphaPipelineLayout(),
                                      _pbrMaskShadowBatches,true);
                        if (alphaOn) drawBatchList(cmd,_farShadow.alphaPipelineLayout(),
                                                   _transparentBatches,true);
                    }
                }
                _farShadowMapValid=true; // recorded; submit failures revoke below
            });
    }

    // --- Pass 2: G-buffer ---
    _renderGraph.addPass("gbuffer")
        .write(gbufAlbedoHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .write(gbufNormalHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .write(gbufPositionHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .write(gbufEmissiveHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .write(gbufClearcoatHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        // v2 Phase 2A: mesh-UUID-hash attachment (slot 5, R32_UINT).
        .write(gbufMeshHashHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .write(depthHandle,
               VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
               VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT | VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT)
        .setRenderPass(_deferred.gbufRenderPass())
        .setFramebuffer(_deferred.gbufFramebuffer())
        .setExtent(_swapchain.renderExtent().width, _swapchain.renderExtent().height)
        .setClearValues({
            []{ VkClearValue v = {}; v.color = {{0.0f, 0.0f, 0.0f, 0.0f}}; return v; }(),
            []{ VkClearValue v = {}; v.color = {{0.0f, 0.0f, 0.0f, 0.0f}}; return v; }(),
            []{ VkClearValue v = {}; v.color = {{0.0f, 0.0f, 0.0f, 0.0f}}; return v; }(),
            []{ VkClearValue v = {}; v.color = {{0.0f, 0.0f, 0.0f, 0.0f}}; return v; }(),
            []{ VkClearValue v = {}; v.color = {{0.0f, 0.0f, 0.0f, 0.0f}}; return v; }(),
            // v2 Phase 2A slot 5 (mesh-hash, R32_UINT): clear to 0 = "no mesh".
            []{ VkClearValue v = {}; v.color.uint32[0] = 0u; v.color.uint32[1] = 0u;
                                     v.color.uint32[2] = 0u; v.color.uint32[3] = 0u; return v; }(),
            []{ VkClearValue v = {}; v.depthStencil = {0.0f, 0}; return v; }()
        })
        .setExecute([this](VkCommandBuffer cmd) {
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::context.pass=2);
#endif

            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 2);

            vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.gbufPipeline());

            VkViewport viewport = {};
            viewport.width = static_cast<float>(_swapchain.renderExtent().width);
            viewport.height = static_cast<float>(_swapchain.renderExtent().height);
            viewport.maxDepth = 1.0f;
            vkCmdSetViewport(cmd, 0, 1, &viewport);

            VkRect2D scissor = {};
            scissor.extent = _swapchain.renderExtent();
            vkCmdSetScissor(cmd, 0, 1, &scissor);

            vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                    _deferred.pipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);

            // [GBSPAN] static span counts (submitted). The non-MDI fallback lane carries no
            // counter: -1 there, unless it has nothing to draw (an exact 0).
            SkDrawBindCounts gbStCnt;
            bool gbStCounted = false;
            if (_supportsMultiDrawIndirect && !_opaqueIndirectGroups.empty()) {
                drawIndirectGroupList(cmd, _deferred.pipelineLayout(), _opaqueIndirectGroups, true,
                                      &gbStCnt, _deferred.gbufPipeline(), _deferred.gbufCullPipeline());
                gbStCounted = true;
            } else {
                drawBatchList(cmd, _deferred.pipelineLayout(), _opaqueBatches, true,
                              _deferred.gbufPipeline(), _deferred.gbufCullPipeline());
                gbStCounted = _opaqueBatches.empty();
            }
            _gbStIdxSlot[_currentFrame]   = gbStCounted ? static_cast<int64_t>(gbStCnt.indices) : -1;
            _gbStDrawsSlot[_currentFrame] = gbStCounted ? static_cast<int64_t>(gbStCnt.draws)   : -1;

            // Step 0c: gbuf-static-end / gbuf-skinned-begin (slot 16, BOTTOM_OF_PIPE)
            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 16);

            // P5b: Skinned G-buffer draws
            if (!_skinnedOpaqueBatches.empty()) {
                {   // [SKDRAW-STAGE0 attr] opaque-skinned record span
                    const auto sk0RecT0 = std::chrono::steady_clock::now();
                    if (_skMergeXmat && _supportsMultiDrawIndirect) {
                        // [SKMERGE-XMAT] merged lane: xmat pipeline, ZERO set-1 binds
                        // (bindMaterials=false — material state rides the per-draw
                        // record); groups span material handles.
                        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                                _deferred.skinnedPipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                        if (!_skinnedOpaqueIndirectGroups.empty()) {
                            vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.skinnedGbufPipelineXmat());
                            drawIndirectGroupList(cmd, _deferred.skinnedPipelineLayout(), _skinnedOpaqueIndirectGroups, false, &_sk0Bind, VK_NULL_HANDLE, VK_NULL_HANDLE, _deferred.skinnedGbufPipelineXmat(), _deferred.skinnedGbufPipelineXmat16());
                        } else {
                            _sk0Bind = SkDrawBindCounts{};
                        }
                        // Legacy (overflow) lane: original pipeline + per-material
                        // set-1 binds — the rider-2 never-dropped fallback. Bind
                        // counts SUM into the frame's ruler (matBinds = this lane only).
                        if (!_skinnedOpaqueOverflowGroups.empty()) {
                            vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.skinnedGbufPipeline());
                            SkDrawBindCounts ovfBind;
                            drawIndirectGroupList(cmd, _deferred.skinnedPipelineLayout(), _skinnedOpaqueOverflowGroups, true, &ovfBind, VK_NULL_HANDLE, VK_NULL_HANDLE, _deferred.skinnedGbufPipeline(), _deferred.skinnedGbufPipeline16());
                            _sk0Bind.vbBinds  += ovfBind.vbBinds;
                            _sk0Bind.ibBinds  += ovfBind.ibBinds;
                            _sk0Bind.matBinds += ovfBind.matBinds;
                            _sk0Bind.indices  += ovfBind.indices;   // [GBSPAN]
                            _sk0Bind.draws    += ovfBind.draws;
                        }
                    } else {
                        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.skinnedGbufPipeline());
                        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                                _deferred.skinnedPipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                        if (_supportsMultiDrawIndirect && !_skinnedOpaqueIndirectGroups.empty())
                            drawIndirectGroupList(cmd, _deferred.skinnedPipelineLayout(), _skinnedOpaqueIndirectGroups, true, &_sk0Bind, VK_NULL_HANDLE, VK_NULL_HANDLE, _deferred.skinnedGbufPipeline(), _deferred.skinnedGbufPipeline16());
                        else
                            drawSkinnedBatchList(cmd, _deferred.skinnedPipelineLayout(), _skinnedOpaqueBatches, true, 1, &_sk0Bind);
                    }
                    _sk0Attr.recMs = std::chrono::duration<float, std::milli>(
                        std::chrono::steady_clock::now() - sk0RecT0).count();
                }
            }

            // [GBSPAN] skinned span counts: _sk0Bind was just overwritten by this frame's one
            // opaque-skinned call (merged + overflow lanes summed above); an empty list draws
            // nothing and leaves _sk0Bind stale, so it is an exact 0 here.
            _gbSkIdxSlot[_currentFrame]   = _skinnedOpaqueBatches.empty() ? 0 : static_cast<int64_t>(_sk0Bind.indices);
            _gbSkDrawsSlot[_currentFrame] = _skinnedOpaqueBatches.empty() ? 0 : static_cast<int64_t>(_sk0Bind.draws);

            // Step 0c: gbuf-skinned-end / gbuf-terrain-begin (slot 17, BOTTOM_OF_PIPE)
            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 17);

            // P5c: Terrain G-buffer draws (separate pipeline + uint32 indices)
            if (!_terrainBatches.empty()) {
                vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.terrainGbufPipeline());
                vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                        _deferred.pipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                drawTerrainBatchList(cmd, _deferred.pipelineLayout(), _terrainBatches, true);
            }

            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 3);
        });

    // --- Pass 2.5: Hi-Z pyramid build (S44) ---
    _renderGraph.addPass("hiz_build")
        .read(depthHandle,
              VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT)
        .setExecute([this](VkCommandBuffer cmd) {
            _hiZ.recordBuildAndCopy(cmd, _swapchain.depthImage(), _currentFrame);
        });

    // --- Pass 2.5: SSAO (if enabled) ---
    if (_ssaoEnabled) {
        // R2V-003: SSAO fragment shader samples depthImage (binding 0,
        // sampler2D depthTex) + gbufNormalImage via descriptors in
        // _ssao.recordSSAOPass. Previously the SSAO pass declared no
        // render-graph reads, so the COLOR_/DEPTH_STENCIL_ATTACHMENT →
        // SHADER_READ_ONLY layout transitions were never emitted by the
        // graph's insertBarriersForPass(). On stricter drivers
        // (AMD-Radeon-680M, Intel iGPU) this is undefined-behavior layout
        // sampling. Sibling-class of BUG-A2-001 (composite missing
        // gbufMeshHashHandle .read, fixed in b6711ec1).
        //
        // Depth uses DEPTH_STENCIL_READ_ONLY_OPTIMAL to match the prior
        // hiz_build pass (line 2503) and minimize unnecessary transitions.
        _renderGraph.addPass("ssao")
            .read(depthHandle,
                  VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL,
                  VK_ACCESS_SHADER_READ_BIT,
                  VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
            .read(gbufNormalHandle,
                  VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
                  VK_ACCESS_SHADER_READ_BIT,
                  VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
            .setExecute([this](VkCommandBuffer cmd) {
                _ssao.recordSSAOPass(cmd, _currentFrame, _sceneDescSet[_currentFrame],
                                     _swapchain.depthImageView(), _deferred.gbufNormalView(),
                                     _swapchain.renderExtent().width, _swapchain.renderExtent().height);
                _ssao.recordBlurPass(cmd, _currentFrame, _swapchain.renderExtent().width, _swapchain.renderExtent().height);
            });
    }

    // --- Pass 3: Lighting ---
    _renderGraph.addPass("lighting")
        .read(gbufAlbedoHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(gbufNormalHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(gbufPositionHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(gbufEmissiveHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(gbufClearcoatHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(shadowHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(farShadowHandle,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .write(hdrHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .setRenderPass(_deferred.lightingRenderPass())
        .setFramebuffer(_postProcess.hdrFramebuffer())
        .setExtent(_swapchain.renderExtent().width, _swapchain.renderExtent().height)
        .setClearValues({
            []{ VkClearValue v = {}; v.color = {{0.02f, 0.02f, 0.03f, 1.0f}}; return v; }()
        })
        .setExecute([this](VkCommandBuffer cmd) {
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::context.pass=4);
#endif

            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 4);

            vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.lightingPipeline());

            VkViewport viewport = {};
            viewport.width = static_cast<float>(_swapchain.renderExtent().width);
            viewport.height = static_cast<float>(_swapchain.renderExtent().height);
            viewport.maxDepth = 1.0f;
            vkCmdSetViewport(cmd, 0, 1, &viewport);

            VkRect2D scissor = {};
            scissor.extent = _swapchain.renderExtent();
            vkCmdSetScissor(cmd, 0, 1, &scissor);

            vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                    _deferred.lightingPipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
            VkDescriptorSet lightDescSet = _deferred.lightingDescSet();
            vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                    _deferred.lightingPipelineLayout(), 1, 1, &lightDescSet, 0, nullptr);

            vkCmdDraw(cmd, 3, 1, 0, 0);

            // Sky moved to forward pass (which has depth attachment for depth testing)

            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 5);
        });

    // --- Pass 3.5: Volumetric light beams V1 (default-ON, opt-out OPENGIRL_VOLUMETRIC=0) ---
    // [VOLUMETRIC V1 2026-10-03] Half-res in-scatter from PROJECTOR lights, depth-aware
    // 2x upsample, ADDITIVE into the HDR target (VolumetricSystem). After lighting,
    // because it adds to the lit scene; before forward, so creator-made beam prims and
    // every other transparent still draw as authored on top. The hdr read+write pins it
    // between the two (lighting -> volumetric -> forward). No graph render pass: the
    // system begins its own two render passes inline, like SSAO, so both recording
    // paths record it on the primary. OFF = never added: the graph is the base graph.
    // PIN_ENGINE: Vulkan recording over POD state (read-once config, scene set handle).
    if (_volumetric.isReady()) {
        _renderGraph.addPass("volumetric")
            .read(depthHandle,
                  VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL,
                  VK_ACCESS_SHADER_READ_BIT,
                  VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
            .read(hdrHandle,
                  VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                  VK_ACCESS_COLOR_ATTACHMENT_READ_BIT,
                  VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
            .write(hdrHandle,
                   VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                   VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
                   VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
            .setExecute([this](VkCommandBuffer cmd) {
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 18);
                _volumetric.record(cmd, _sceneDescSet[_currentFrame]);
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 19);
            });
    }

    // --- Pass 4: Forward transparent + sky + water ---
    // Always runs: sky dome needs depth attachment (forward pass has HDR color + depth).
    // Transparent draws are already sorted back-to-front in updateTransformSSBO()
    // and skinned transparent draws in updateJointSSBO(), so batches are in correct order.
    {
        _renderGraph.addPass("forward")
            .read(hdrHandle,
                  VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                  VK_ACCESS_COLOR_ATTACHMENT_READ_BIT,
                  VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
            .read(depthHandle,
                  VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
                  VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT,
                  VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT)
            .write(hdrHandle,
                   VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                   VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
                   VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
            .setRenderPass(_deferred.forwardRenderPass())
            .setFramebuffer(_postProcess.hdrForwardFramebuffer())
            .setExtent(_swapchain.renderExtent().width, _swapchain.renderExtent().height)
            .setExecute([this](VkCommandBuffer cmd) {
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::context.pass=3);
#endif

                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 6);

                // Sky dome first: depth 0.0 (reversed-Z far plane) with GREATER_OR_EQUAL
                // only fills pixels where depth buffer is still 0.0 (no geometry).
                // PIN_ENGINE: POD-only pipeline selection during command
                // recording.  Ordinary skies retain the specialized default
                // shader; parcel celestial work exists only when requested.
                const bool parcelCelestial = !_frameSky.sunTextureId.isNull()
                    || !_frameSky.moonTextureId.isNull()
                    || std::abs(_frameSky.moonScale - 1.0f) > 1e-4f;
                _sky.record(cmd, _sceneDescSet[_currentFrame],
                            _swapchain.renderExtent(), parcelCelestial);

                VkViewport viewport = {};
                viewport.width = static_cast<float>(_swapchain.renderExtent().width);
                viewport.height = static_cast<float>(_swapchain.renderExtent().height);
                viewport.maxDepth = 1.0f;
                vkCmdSetViewport(cmd, 0, 1, &viewport);

                VkRect2D scissor = {};
                scissor.extent = _swapchain.renderExtent();
                vkCmdSetScissor(cmd, 0, 1, &scissor);

                // FOLIAGE-ALPHA horizon fix (2026-07-05, yeuph-found): water draws
                // BEFORE the alpha pool and WRITES depth (LL pool-order parity —
                // POOL_WATER precedes POOL_ALPHA). Blended foliage then depth-tests
                // against the surface: canopies in front of the waterline composite
                // over it instead of being stomped by the horizon stripe; anything
                // beyond the surface clips at the waterline like stock viewers.
                if (!_waterBatches.empty()) {
                    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.waterPipeline());
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            _deferred.pipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                    drawBatchList(cmd, _deferred.pipelineLayout(), _waterBatches, false);
                }

                vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.forwardPipeline());

                vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                        _deferred.pipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);

                drawBatchList(cmd, _deferred.pipelineLayout(), _transparentBatches, true,
                              _deferred.forwardPipeline(), _deferred.forwardCullPipeline());

                // P5b: Skinned transparent draws (no indirect — must preserve back-to-front order)
                if (!_skinnedTransparentBatches.empty()) {
                    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.skinnedForwardPipeline());
                    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                            _deferred.skinnedPipelineLayout(), 0, 1, &_sceneDescSet[_currentFrame], 0, nullptr);
                    drawSkinnedBatchList(cmd, _deferred.skinnedPipelineLayout(), _skinnedTransparentBatches, true, 2);
                }

            })
            .setDynamicSuffix([this](VkCommandBuffer cmd) {
                // Clouds and wire particles use current readiness/compute/camera
                // state while cached transparent world geometry is preserved.
                // [GRATE-VP] The serial render graph records this suffix into its OWN
                // secondary command buffer, and a secondary inherits no dynamic state:
                // the particle pipeline's dynamic viewport + scissor must be set here
                // (the body's vkCmdSetViewport lives in a different command buffer).
                VkViewport viewport = {};
                viewport.width = static_cast<float>(_swapchain.renderExtent().width);
                viewport.height = static_cast<float>(_swapchain.renderExtent().height);
                viewport.maxDepth = 1.0f;
                vkCmdSetViewport(cmd, 0, 1, &viewport);
                VkRect2D scissor = {};
                scissor.extent = _swapchain.renderExtent();
                vkCmdSetScissor(cmd, 0, 1, &scissor);
                _particles.recordRender(cmd, _sceneDescSet[_currentFrame],
                                        _frameCamera.viewMatrix, _frameCamera.projMatrix,
                                        _frameCamera.position, _currentFrame);
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 7);
            });
    }

    // --- Bloom passes (conditional) ---
    uint32_t bloomW = _postProcess.bloomWidth();
    uint32_t bloomH = _postProcess.bloomHeight();

    if (_postProcess.getBloomSettings().enabled) {
        // S48: Extract reads emissive G-buffer (not HDR scene) — only glow objects bloom
        _renderGraph.addPass("bloom_extract")
            .read(gbufEmissiveHandle,
                  VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
                  VK_ACCESS_SHADER_READ_BIT,
                  VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
            .write(bloom0Handle,
                   VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                   VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
                   VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
            .setRenderPass(_postProcess.bloomRenderPass())
            .setFramebuffer(_postProcess.bloomFramebuffer(0))
            .setExtent(bloomW, bloomH)
            .setExecute([this](VkCommandBuffer cmd) {
                if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 8);
                _postProcess.recordExtract(cmd);
            });

        // P12e-perf: Reduced from 8 to 3 iterations — each iteration is 2 render passes
        // (H blur + V blur) with full renderpass begin/end + barriers + secondary cmd buf.
        // 8 iterations = 16 render passes was the #1 GPU+CPU bottleneck (each pass ~0.3ms
        // barrier+recording overhead even at half-res). 3 iterations gives effective kernel
        // width ~48px at half-res (~96px full-res) which is sufficient for bloom halos.
        static constexpr int kBloomIterations = 3;
        char hName[32], vName[32];
        for (int i = 0; i < kBloomIterations; i++) {
            snprintf(hName, sizeof(hName), "bloom_blur_h%d", i);
            snprintf(vName, sizeof(vName), "bloom_blur_v%d", i);

            // H: read bloom[0] -> write bloom[1]
            _renderGraph.addPass(hName)
                .read(bloom0Handle,
                      VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
                      VK_ACCESS_SHADER_READ_BIT,
                      VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
                .write(bloom1Handle,
                       VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                       VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
                       VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
                .setRenderPass(_postProcess.bloomRenderPass())
                .setFramebuffer(_postProcess.bloomFramebuffer(1))
                .setExtent(bloomW, bloomH)
                .setExecute([this](VkCommandBuffer cmd) { _postProcess.recordBlurH(cmd); });

            // V: read bloom[1] -> write bloom[0]
            _renderGraph.addPass(vName)
                .read(bloom1Handle,
                      VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
                      VK_ACCESS_SHADER_READ_BIT,
                      VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
                .write(bloom0Handle,
                       VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                       VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
                       VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
                .setRenderPass(_postProcess.bloomRenderPass())
                .setFramebuffer(_postProcess.bloomFramebuffer(0))
                .setExtent(bloomW, bloomH)
                .setExecute([this, i](VkCommandBuffer cmd) {
                    _postProcess.recordBlurV(cmd);
                    if (i == kBloomIterations - 1 && _ctx.timestampsSupported)
                        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 9);
                });
        }
    }

    // --- Composite: always (reads HDR + bloom[0], writes swapchain) ---
    _renderGraph.addPass("composite")
        .read(hdrHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        .read(bloom0Handle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        // BUG-A2-001 (preserved through 28933bcf cherry-pick): composite samples
        // gbufMeshHashImage (binding 2) but previously did not declare it as a
        // render-graph read. Without this declaration the render graph could not
        // insert the COLOR_ATTACHMENT → SHADER_READ_ONLY layout transition
        // between gbuffer-write and composite-sample. Spec-compliance fix per
        // VUID-vkCmdDraw-imageView-06172. Master had this prior to iter-cluster
        // cherry-pick; re-applied here because the cherry-pick's --theirs
        // file-level resolution lost it.
        .read(gbufMeshHashHandle,
              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              VK_ACCESS_SHADER_READ_BIT,
              VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
        // FXAA-on: composite writes the LDR intermediate (ldrHandle) and the FXAA
        // pass below writes the swapchain. FXAA-off: composite writes the swapchain
        // directly (legacy path).
        .write(fxaaOn ? ldrHandle : renderOutputHandle,
               VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
               VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .setRenderPass(_postProcess.compositeRenderPass())
        .setFramebuffer(fxaaOn ? _postProcess.compositeLdrFramebuffer()
                               : _postProcess.compositeFramebuffer(acquiredImageIndex))
        .setExtent(_swapchain.renderExtent().width, _swapchain.renderExtent().height)
        .setExecute([this](VkCommandBuffer cmd) {
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::context.pass=5);
#endif

            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, _timestampPools[_currentFrame], 10);
            _postProcess.recordComposite(cmd, _swapchain.renderExtent());
            if (_ctx.timestampsSupported) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, _timestampPools[_currentFrame], 11);
        });

    // --- FXAA: full-screen anti-alias pass (default-ON; skipped when OPENGIRL_FXAA=0).
    // Reads the LDR intermediate composite just wrote, writes the swapchain. Reuses
    // the composite render pass (format-compatible) + the per-swapchain composite
    // framebuffers. The render graph inserts the COLOR_ATTACHMENT→SHADER_READ_ONLY
    // transition on ldrHandle and UNDEFINED→COLOR_ATTACHMENT on the swapchain.
    if (fxaaOn) {
        _renderGraph.addPass("fxaa")
            .read(ldrHandle,
                  VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
                  VK_ACCESS_SHADER_READ_BIT,
                  VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT)
            .write(renderOutputHandle,
                   VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                   VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT,
                   VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
            .setRenderPass(_postProcess.fxaaRenderPass())
            .setFramebuffer(_postProcess.compositeFramebuffer(acquiredImageIndex))
            .setExtent(_swapchain.renderExtent().width, _swapchain.renderExtent().height)
            .setExecute([this](VkCommandBuffer cmd) {
                _postProcess.recordFxaa(cmd, _swapchain.renderExtent());
            });
    }

    // --- F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): post-composite mesh-hash blit ---
    // After composite consumes BOTH the live (binding 2) and prev (binding 4)
    // mesh-hash textures, we blit live → prev so that the NEXT frame's composite
    // has the "previous frame" data to fall back to when its live texel is 0.
    // Bridges single-frame draw drops under sustained atlas-eviction churn.
    //
    // Ordering: declares read(gbufMeshHashHandle, TRANSFER_SRC_OPTIMAL) which
    // depends on the prior gbuffer write. Also declares read(swapchainHandle,
    // COLOR_ATTACHMENT_OPTIMAL) so render graph orders this pass AFTER composite
    // (which writes swapchain). That guarantees composite's prev-read finishes
    // before we overwrite prev.
    //
    // The prev image is not in the render graph; its layout is managed manually
    // in the execute callback. First frame uses UNDEFINED → TRANSFER_DST
    // (Vulkan-valid; previous contents don't matter — we're about to overwrite).
    // Subsequent frames use SHADER_READ_ONLY → TRANSFER_DST. We use UNDEFINED
    // uniformly because the prior contents are never preserved across the blit.
    _renderGraph.addPass("mesh_hash_blit")
        .read(gbufMeshHashHandle,
              VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
              VK_ACCESS_TRANSFER_READ_BIT,
              VK_PIPELINE_STAGE_TRANSFER_BIT)
        .read(renderOutputHandle,
              VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
              // Part B iter N+2 (2026-05-16): access=0 — this pass does NOT
              // actually access the swapchain (only blits live→prev mesh-hash
              // images in setExecute). Declaring COLOR_ATTACHMENT_WRITE_BIT
              // misled the render-graph compiler into inserting a barrier
              // that left swapchain in ambiguous state when the subsequent
              // ImGui overlay pass (outside the render graph) tried to
              // continue rendering to it — manifested as non-deterministic
              // IM-tab flicker. The swapchain read is purely an ordering
              // dep to guarantee composite finishes before this pass runs.
              0,
              VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT)
        .setExecute([this](VkCommandBuffer cmd) {
            VkImage prevImg = _deferred.gbufMeshHashImagePrev();
            VkImage liveImg = _deferred.gbufMeshHashImage();
            VkExtent2D ext  = _swapchain.renderExtent();
            if (prevImg == VK_NULL_HANDLE || liveImg == VK_NULL_HANDLE) return;

            VkImageMemoryBarrier bar = {};
            bar.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
            bar.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            bar.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            bar.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};

            // prev: UNDEFINED → TRANSFER_DST (discard old contents — we're about to overwrite)
            bar.image         = prevImg;
            bar.oldLayout     = VK_IMAGE_LAYOUT_UNDEFINED;
            bar.newLayout     = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
            bar.srcAccessMask = 0;
            bar.dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
            vkCmdPipelineBarrier(cmd,
                                 VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                                 VK_PIPELINE_STAGE_TRANSFER_BIT,
                                 0, 0, nullptr, 0, nullptr, 1, &bar);

            VkImageCopy region = {};
            region.srcSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
            region.dstSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
            region.extent = {ext.width, ext.height, 1};
            vkCmdCopyImage(cmd, liveImg, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                                prevImg, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                                1, &region);

            // prev: TRANSFER_DST → SHADER_READ_ONLY (ready for next frame's composite read)
            bar.oldLayout     = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
            bar.newLayout     = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
            bar.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
            bar.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
            vkCmdPipelineBarrier(cmd,
                                 VK_PIPELINE_STAGE_TRANSFER_BIT,
                                 VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                                 0, 0, nullptr, 0, nullptr, 1, &bar);

            // live: TRANSFER_SRC → COLOR_ATTACHMENT (ready for next frame's gbuffer write)
            // The gbuffer render pass initialLayout=COLOR_ATTACHMENT_OPTIMAL expects this.
            bar.image         = liveImg;
            bar.oldLayout     = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
            bar.newLayout     = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
            bar.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
            bar.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
            vkCmdPipelineBarrier(cmd,
                                 VK_PIPELINE_STAGE_TRANSFER_BIT,
                                 VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                                 0, 0, nullptr, 0, nullptr, 1, &bar);
        });

    _renderGraph.compile();
    _renderGraph.setCurrentFrame(_currentFrame);
    QueryPerformanceCounter(&_cpuAfterRGBuildSaved);
    // TXSPLIT: same-frame aux-submit baseline. The shipped auxSubmits column is published a
    // frame LATE by design (:7253 -- "the right lag anyway" for the GPU timestamps it sits
    // beside), which is the wrong alignment for conditioning on "did the chunk loop fire in
    // THIS bracket". Take our own delta across the bracket instead.
    const uint64_t txAux0 = txsplit::enabled() ? submitcensus::auxSubmitTotal() : 0;

    vkResetCommandBuffer(_commandBuffers[_currentFrame], 0);
    VkCommandBufferBeginInfo beginInfo = {};
    beginInfo.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
    {
        VkResult beginResult = vkBeginCommandBuffer(_commandBuffers[_currentFrame], &beginInfo);
        if (beginResult != VK_SUCCESS) {
            fprintf(stderr, "P10E: vkBeginCommandBuffer failed (%d) at frame %llu — skipping frame\n",
                    (int)beginResult, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
            if (_bodyFrameJob && _engineThreadDepth == 2) {
                _bodyFrameJob->status = EngineFrameJob::Status::RecordError;
                _bodyFrameJob->result = beginResult;
            } else {
                recreateFrameSync(_currentFrame);
                _swapchainRecoveryPending = true;
            }
            return;
        }
    }

    // P10E: Record any pending texture copy commands into this frame's command buffer.
    // Must happen BEFORE render graph execute so that the transfer→shader_read barrier
    // ensures texture data is ready before fragment shaders sample it.
    //
    // TP device-lost arc (2026-06-10): batches >= the chunk threshold leave the
    // frame command buffer and go through bounded fence-waited submissions
    // (flushPendingUploadsChunked) — a TP cold-load storm (up to 128 textures ×
    // mip-blit chains + BC7 encodes) recorded next to a 300ms cold-load render
    // formed a >2s GPU packet → Windows TDR → device lost (4 deaths 2026-06-10).
    // Small steady-state batches keep the zero-overhead in-frame path.
    // OPENGIRL_TEX_SUBMIT_CHUNK = threshold AND chunk size; 0 = legacy always.
    {
        static const uint32_t sUploadChunk = []() -> uint32_t {
            const char* e = og_getenv("OPENGIRL_TEX_SUBMIT_CHUNK");
            return e ? static_cast<uint32_t>(atoi(e)) : 16u;
        }();
        // [GQWIT] step 1 = the in-frame texture copies (BC7 encode inside); the chunked branch marks its own
        // submits as step 0 (resource_manager.cpp flushPendingUploadsChunked), so step 1 is empty there.
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqTexCopies, false, "texCopies(bc7)");
        if (sUploadChunk > 0 && _resources.pendingUploadCount() >= sUploadChunk) {
            _resources.flushPendingUploadsChunked(_currentFrame, sUploadChunk);
        } else {
            _resources.recordPendingTextureCopies(_commandBuffers[_currentFrame], _currentFrame);
        }
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqTexCopies, true, "texCopies(bc7)");
        // [VRAM-GOV] the governor's mip-tier downgrades: GPU image->image copies into
        // the frame command buffer, after the uploads and before any draw. Small
        // (<= a few dozen per shed pass, one pass per driver reading) -- no TDR shape.
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqMipDrops, false, "mipDrops");
        _resources.recordPendingMipDrops(_commandBuffers[_currentFrame]);
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqMipDrops, true, "mipDrops");
    }
    // TXSPLIT split 1/4: consumer (1), the :8356 branch as a whole (chunked OR in-frame).
    const bool    txOn   = txsplit::enabled();
    const int64_t txPend = txOn ? txsplit::now() : 0;
    // Warm-tier async rework: record the deferred device<->host tier copies into the
    // SAME per-frame command buffer (rides _inFlightFences[_currentFrame] — no extra
    // submit/wait). Bail-recovery for last-frame's un-submitted copies handled inside.
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqTierCopies, false, "tierCopies");
    _resources.recordPendingTierCopies(_commandBuffers[_currentFrame], _currentFrame);
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqTierCopies, true, "tierCopies");
    // [ATLAS-ASYNC-STAGING W2] fold the staging->atlas drain onto THIS frame's command
    // buffer (before the draws that read the atlas; own barrier inside). Rides the
    // frame's existing submit/fence — no per-chunk vkQueueWaitIdle. No-op unless armed
    // (OPENGIRL_ATLAS_ASYNC_STAGING); in the sync path the drain already ran in
    // prepareFrame and these lists are empty.
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqAtlasCopies, false, "atlasStaging");
    _resources.recordPendingAtlasStagingCopies(_commandBuffers[_currentFrame], _currentFrame);
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqAtlasCopies, true, "atlasStaging");
    // TXSPLIT split 2/4: consumer (2), warm-tier device<->host copies.
    const int64_t txTier = txOn ? txsplit::now() : 0;
    // 60-FPS arc (2026-06-11): upload this frame's live transform/joint/
    // jointOffset/uuidHash ranges from staging to the DEVICE_LOCAL SSBOs the
    // vertex shaders read (one barrier; ~1-2MB typical). See resource_manager
    // createStagedSSBO for the PCIe-starvation story this kills.
    // [S2G-ES] production batched anim eval+solve compute dispatch (opt-out
    // OPENGIRL_S2G, device-conditional default). Recorded on THIS frame's command
    // buffer immediately before recordSkinnedSSBOUpload — one vkCmdDispatch for all
    // fed avatars. v1 shadow writes a device-local SCRATCH palette (CPU authoritative);
    // the ES.2 flip (OPENGIRL_S2G_AUTH default-on) writes fed palettes COL-MAJOR
    // straight into the device _jointSSBO[_currentFrame] slot (GPU authoritative — the
    // matching CPU staging writes were skipped in updateJointSSBO). Pass the device
    // joint buffer for that direct write + the oracle readback. Also harvests the
    // previous same-FIF deferred readback. No-op when disarmed — ship path byte-
    // identical. Per-frame fence + per-FIF buffers keep it hazard-free.
    S2GProdFrameFeed& s2gFeed = _bodyFrameJob ? _bodyFrameJob->s2gFeed : _inlineS2gFeed;
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqS2G, false, "s2g");
    S2G_Prod_RecordDispatch(s2gFeed, _commandBuffers[_currentFrame], _currentFrame,
                            _resources.jointSSBOForFrame(_currentFrame));
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqS2G, true, "s2g");
    // ES.2: if the compute wrote _jointSSBO authoritatively this frame, widen the
    // skinned-upload barrier (compute-writer -> vertex-read) so it covers BOTH the
    // compute-written fed slots AND the transfer-written non-fed slots (disjoint by
    // _palResident offset — one barrier suffices).
    const bool s2gAuthWriters = S2G_Prod_DidAuthWrite();
    // TXSPLIT split 3/4: consumer (3), the batched anim eval/solve compute dispatch. Placed
    // AFTER DidAuthWrite() so the S2G span owns its own readback-harvest bookkeeping rather
    // than leaking it into the skinned-upload span.
    const int64_t txS2g = txOn ? txsplit::now() : 0;
    // OPENGIRL_PAL_SPARSE_PUSH: under the persistent path pass this frame's dirty
    // joint ranges (staging→device sparse copy); nullptr = legacy full [0,jointCount)
    // copy. Uses the top-of-frame latch so a mid-frame exhaustion demote still uploads
    // exactly the ranges updateJointSSBO recorded (next frame runs pure legacy).
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqSkinUpload, false, "skinUpload");
    _resources.recordSkinnedSSBOUpload(_commandBuffers[_currentFrame], _currentFrame,
                                       _jointCount, _transformCount, _invBindCountLast,
                                       &_invBindAppendsThisFrame,
                                       _palUsePersistentThisFrame ? &_palUploadRanges : nullptr,
                                       s2gAuthWriters,
                                       /*xmatTableCount=*/_skMergeXmat ? _xmatTableCount : 0);
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqSkinUpload, true, "skinUpload");
    if(skinPos16Enabled()) {
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqSkinPos16, false, "skinPos16");
        _resources.skinPosition16.record(_commandBuffers[_currentFrame],_currentFrame,_transformCount);
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqSkinPos16, true, "skinPos16");
    }
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqSkinCombined, false, "skinCombined");
    _skinCombined.record(_commandBuffers[_currentFrame], _currentFrame,
                         _frameCount.load(std::memory_order_relaxed), _transformCount);
    gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqSkinCombined, true, "skinCombined");
    // Appends are now recorded into this frame's command buffer — clear so
    // cache-hit frames (which skip updateJointSSBO) don't re-copy them.
    _invBindAppendsThisFrame.clear();
    _palUploadRanges.clear();   // mirror the invBind-append clear (defensive)
    QueryPerformanceCounter(&_cpuAfterTexCopySaved);
    // TXSPLIT split 4/4 + row. txcTotalMs is recomputed here from the SAME two stamps the
    // engine uses at :9071 for crTexCopyMs, so the row proves its own tiling with no join
    // and no last-completed-frame straddle. txcSkinMs (split 3 -> here) therefore also owns
    // the two .clear() calls above -- that is deliberate: it keeps txcResidMs a pure
    // misplaced-stamp detector instead of absorbing real work.
    if (txOn) {
        txsplit::writeRow(_frameCount.load(std::memory_order_relaxed),
                          _cpuAfterRGBuildSaved.QuadPart, txPend, txTier, txS2g,
                          _cpuAfterTexCopySaved.QuadPart,
                          static_cast<uint32_t>(submitcensus::auxSubmitTotal() - txAux0));
    }

    // GPU-driven Phase 2: Compute shader frustum culling.
    // After updateTransformSSBO() has built indirect commands and _indirectDrawBounds,
    // the compute shader zeros instanceCount for culled draws.
    if (_gpuCullingEnabled && _gpuCulling.pipeline() != VK_NULL_HANDLE
        && _cameraSet && !_indirectDrawBounds.empty()
        && _opaqueIndirectStart < MAX_TRANSFORMS /* [CULL-B4] no window inside the arena = no cull */) {
        uint32_t cullCount = std::min(static_cast<uint32_t>(_indirectDrawBounds.size()),
                                       _gpuCulling.maxObjects());
        // [CULL-B4] The shader writes commands[_opaqueIndirectStart + i] for i < cullCount (gpu_cull.comp:
        // commands[obj.drawIndex].instanceCount = 0). Keep that whole window inside the MAX_TRANSFORMS-command
        // arena (IndirectBufferData), and bind binding 4 over the window actually written (below). The block's
        // condition already refused a start at or past the arena end, so the window holds >= 1 command. Today
        // _opaqueIndirectStart is 0 on every frame (set once per frame straight after the command-count reset,
        // before the first group is built), so this changes nothing until something is built ahead of the
        // opaque groups. PIN_ENGINE (frame command-buffer recording).
        const uint32_t cullFirst = _opaqueIndirectStart;
        cullCount = std::min(cullCount, MAX_TRANSFORMS - cullFirst);

        // Build GPUCullObjectData from pre-computed bounds (1:1 with indirect cmds)
        std::vector<GPUCullObjectData> cullData(cullCount);
        for (uint32_t i = 0; i < cullCount; i++) {
            cullData[i].center[0] = _indirectDrawBounds[i].center[0];
            cullData[i].center[1] = _indirectDrawBounds[i].center[1];
            cullData[i].center[2] = _indirectDrawBounds[i].center[2];
            cullData[i].center[3] = _indirectDrawBounds[i].radius;
            cullData[i].drawIndex = cullFirst + i;  // offset past HUD commands ([CULL-B4]: clamped start)
            cullData[i].padding[0] = cullData[i].padding[1] = cullData[i].padding[2] = 0;
        }
        _gpuCulling.updateObjectData(cullData.data(), cullCount, _currentFrame);

        // Extract frustum planes from VP matrix (Gribb-Hartmann method)
        GPUCullParams cullParams = {};
        const float* V = _frameCamera.viewMatrix;
        const float* P = _frameCamera.projMatrix;
        float vp[16];
        for (int c = 0; c < 4; c++)
            for (int r = 0; r < 4; r++)
                vp[c*4+r] = P[0*4+r]*V[c*4+0] + P[1*4+r]*V[c*4+1]
                           + P[2*4+r]*V[c*4+2] + P[3*4+r]*V[c*4+3];
        memcpy(cullParams.viewProj, vp, sizeof(vp));
        // Planes: Left(+0), Right(-0), Bottom(+1), Top(-1), Near(+2), Far(-2)
        for (int i = 0; i < 6; i++) {
            int sign = (i % 2 == 0) ? 1 : -1;
            int row = i / 2;
            float a = vp[0*4+3] + sign * vp[0*4+row];
            float b = vp[1*4+3] + sign * vp[1*4+row];
            float c = vp[2*4+3] + sign * vp[2*4+row];
            float d = vp[3*4+3] + sign * vp[3*4+row];
            float len = sqrtf(a*a + b*b + c*c);
            if (len > 0.0f) { a /= len; b /= len; c /= len; d /= len; }
            cullParams.frustumPlanes[i*4+0] = a;
            cullParams.frustumPlanes[i*4+1] = b;
            cullParams.frustumPlanes[i*4+2] = c;
            cullParams.frustumPlanes[i*4+3] = d;
        }
        memcpy(cullParams.cameraPos, _frameCamera.position, sizeof(float) * 3);
        cullParams.objectCount = cullCount;
        cullParams.enableHiZ = 0;

        // Bind indirect buffer to compute shader (binding 4)
        // [CULL-B4] the range covers the window actually written, [0, cullFirst + cullCount) commands. It was
        // cullCount commands from 0: short by _opaqueIndirectStart whenever that is non-zero.
        _gpuCulling.setIndirectBuffer(
            _resources.indirectBuffer(),
            sizeof(VkDrawIndexedIndirectCommand) * (static_cast<VkDeviceSize>(cullFirst) + cullCount),
            _currentFrame);

        _gpuCulling.updateParams(cullParams, _currentFrame);
        // TDR-HUNT: this dispatch reads the per-object buffers the eviction and
        // resolve lanes write — a prime candidate for a stale-pointer read.
        gpufx::setCheckpoint(_commandBuffers[_currentFrame], "gpuCulling [begin]");
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqCulling, false, "gpuCulling");
        _gpuCulling.recordDispatch(_commandBuffers[_currentFrame], cullCount, _currentFrame);
        gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqCulling, true, "gpuCulling");
        gpufx::setCheckpoint(_commandBuffers[_currentFrame], "gpuCulling [end]");
    }

    // --- Particle system: CPU emitter update + compute simulation (must be OUTSIDE
    // any render pass — recordCompute issues vkCmdCopyBuffer + vkCmdDispatch). ---
    {
        // deltaTime: this QPC frame-start vs last; clamp to avoid huge first step / hitches.
        // totalTime: monotonically accumulated. (_totalTime engine member is dead/0.)
        static LARGE_INTEGER s_lastParticleQpc = {};
        static double        s_particleTotal   = 0.0;
        float dt = 1.0f / 60.0f;
        if (s_lastParticleQpc.QuadPart != 0 && _cpuFreqSaved.QuadPart != 0) {
            dt = static_cast<float>(
                static_cast<double>(_cpuStartSaved.QuadPart - s_lastParticleQpc.QuadPart)
                / static_cast<double>(_cpuFreqSaved.QuadPart));
        }
        s_lastParticleQpc = _cpuStartSaved;
        if (dt < 0.0f)      dt = 0.0f;
        if (dt > 0.1f)      dt = 0.1f;   // clamp hitches to 100ms
        s_particleTotal += dt;
        float totalT = static_cast<float>(s_particleTotal);

        // Cloud sources are driven by the held-avatar set: Haskell calls
        // syncCloudParticleSources (which creates/repositions/destroys sources) BEFORE
        // this drawFrame on the same thread. Here we only simulate whatever sources exist.
        if (_particles.getSourceCount() > 0) {
            Renderer_PrepareParticleSprites(_currentFrame);
            _particles.update(dt, totalT, _currentFrame);
            gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqParticles, false, "particles");
            _particles.recordCompute(_commandBuffers[_currentFrame], dt, totalT, _currentFrame);
            gqMark(_commandBuffers[_currentFrame], _currentFrame, gpufx::kGqParticles, true, "particles");
        }
    }

    // P8a-1: Reset timestamp query pool and write frame-start timestamp
    if (_ctx.timestampsSupported && _timestampPools[_currentFrame] != VK_NULL_HANDLE) {
        vkCmdResetQueryPool(_commandBuffers[_currentFrame], _timestampPools[_currentFrame], 0, TIMESTAMP_COUNT);
        vkCmdWriteTimestamp(_commandBuffers[_currentFrame], VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
                            _timestampPools[_currentFrame], 12); // frame start

        // Shadow cache: write dummy timestamps at indices 0-1 when shadow pass is skipped,
        // so vkGetQueryPoolResults succeeds for the full pool.
        if (!_shadowDirty) {
            vkCmdWriteTimestamp(_commandBuffers[_currentFrame], VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
                                _timestampPools[_currentFrame], 0);
            vkCmdWriteTimestamp(_commandBuffers[_currentFrame], VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT,
                                _timestampPools[_currentFrame], 1);
        }
    }

    // P12e-mt: Choose parallel or serial command recording path
    if (_mtCommandRecording && _mtWorkerCount > 0) {
        // --- PARALLEL PATH: Record render pass contents into secondary command buffers ---
        // Strategy: Dispatch ALL render-pass-based passes to worker threads simultaneously,
        // then execute them in sorted order on the primary (with barriers between).
        // Non-render-pass passes (compute) are recorded inline on primary.
        LARGE_INTEGER mtStart, mtEnd, mtAfterGetPasses, mtAfterPoolReset, mtAfterSecAlloc;
        QueryPerformanceCounter(&mtStart);

        VkCommandBuffer primaryCmd = _commandBuffers[_currentFrame];

        // Get sorted pass list (no barriers recorded yet)
        auto passes = _renderGraph.getPassesForParallelExec();
        _lastPassCount = static_cast<uint32_t>(passes.size());
        QueryPerformanceCounter(&mtAfterGetPasses);

        // Reset individual secondary command buffers (NOT pool reset — pool reset
        // grows to 13-19ms as accumulated buffers increase over thousands of frames).
        // Pre-allocated buffers: MT_SECONDARIES_PER_WORKER per worker.
        for (uint32_t w = 0; w < _mtWorkerCount; w++) {
            for (uint32_t b = 0; b < _workerCmdState[_currentFrame][w].cmdBufferCount; b++) {
                vkResetCommandBuffer(_workerCmdState[_currentFrame][w].cmdBuffers[b], 0);
            }
        }
        QueryPerformanceCounter(&mtAfterPoolReset);

        // Phase 1: Assign render-pass passes to pre-allocated secondaries (round-robin).
        struct SecondaryInfo {
            VkCommandBuffer cmdBuf;
            uint32_t workerIdx;
            size_t passIdx;
        };
        std::vector<SecondaryInfo> secondaries;

        // Count render-pass passes
        uint32_t rpPassCount = 0;
        for (size_t i = 0; i < passes.size(); i++) {
            if (passes[i].hasRenderPass) rpPassCount++;
        }

        // Use pre-allocated secondaries (no runtime allocation)
        {
            uint32_t assigned = 0;
            // Track per-worker secondary index
            uint32_t workerSecIdx[MT_MAX_WORKERS] = {};

            for (size_t pi = 0; pi < passes.size(); pi++) {
                if (!passes[pi].hasRenderPass) continue;

                uint32_t wIdx = assigned % _mtWorkerCount;
                uint32_t secIdx = workerSecIdx[wIdx];

                if (secIdx >= _workerCmdState[_currentFrame][wIdx].cmdBufferCount) {
                    // Out of secondaries (cannot happen with today's sizing, see vk_engine.h).
                    // Every remaining render pass stays unassigned and Phase 4 records it
                    // inline on the primary. It must NEVER reach vkCmdExecuteCommands as NULL.
                    break;
                }

                SecondaryInfo si;
                si.cmdBuf = _workerCmdState[_currentFrame][wIdx].cmdBuffers[secIdx];
                si.workerIdx = wIdx;
                si.passIdx = pi;
                secondaries.push_back(si);
                workerSecIdx[wIdx]++;
                assigned++;
            }
        }

        QueryPerformanceCounter(&mtAfterSecAlloc);

        // [PARREC] per-frame-cheap sanity counter: secondaries dispatched vs
        // render-pass passes expected. A shortfall means the Phase-1 round-robin
        // hit the `break` (ran out of pre-allocated secondaries); Phase 4 then
        // records those passes inline on the primary (PARREC-FIX 2026-12-11; it
        // used to execute a NULL secondary). This is two integer stores + a
        // compare; the warn is rate-limited to once per distinct mismatch so a
        // genuine regression is loud but never spammy.
        _mtSecRecordedLast = static_cast<uint32_t>(secondaries.size());
        _mtRpExpectedLast  = rpPassCount;
        if (_mtSecRecordedLast != _mtRpExpectedLast) {
            static uint32_t s_lastWarnedShortfall = UINT32_MAX;
            const uint32_t shortfall = _mtRpExpectedLast - _mtSecRecordedLast;
            if (shortfall != s_lastWarnedShortfall) {
                s_lastWarnedShortfall = shortfall;
                fprintf(stderr, "[PARREC] WARN secondaries=%u < renderPasses=%u: %u pass(es) recorded inline "
                                "on the primary (secondaries/worker=%u workers=%u)\n",
                        _mtSecRecordedLast, _mtRpExpectedLast, shortfall, _mtSecPerWorker, _mtWorkerCount);
                fflush(stderr);
            }
        }

        // Phase 2: Dispatch all secondary recordings to worker threads
        {
            std::lock_guard<std::mutex> lock(_workerMtx);
            _workItems.clear();
            _workItems.resize(secondaries.size());
            _workItemsDispatched = static_cast<uint32_t>(secondaries.size());
            _workItemsDone = 0;

            for (size_t i = 0; i < secondaries.size(); i++) {
                auto& si = secondaries[i];
                auto& passInfo = passes[si.passIdx];

                _workItems[i].secondary = si.cmdBuf;
                _workItems[i].renderPass = passInfo.renderPass;
                _workItems[i].framebuffer = passInfo.framebuffer;
                _workItems[i].subpass = 0;
                _workItems[i].assignedWorker = si.workerIdx;
                _workItems[i].callback = passInfo.callback;
                _workItems[i].ready = true;
                _workItems[i].done = false;
            }
        }
        // Wake all workers
        _workerCV.notify_all();

        LARGE_INTEGER mtPhase2End;
        QueryPerformanceCounter(&mtPhase2End);

        // Phase 3: Wait for ALL secondary recordings to complete
        {
            std::unique_lock<std::mutex> lock(_workerMtx);
            _workerDoneCV.wait(lock, [this] {
                return _workItemsDone >= _workItemsDispatched;
            });
        }

        LARGE_INTEGER mtPhase3End;
        QueryPerformanceCounter(&mtPhase3End);

        // Phase 4: Execute passes in sorted order on primary.
        // Lookup passIdx -> secondary. A vector, NOT an unordered_map: operator[] on the map
        // inserted VK_NULL_HANDLE for an unassigned pass and Phase 4 executed it (NVIDIA AV
        // NULL+0x240, PARREC-FIX 2026-12-11). Unassigned = VK_NULL_HANDLE = record inline below.
        std::vector<VkCommandBuffer> passToSecondary(passes.size(), VK_NULL_HANDLE);
        for (auto& si : secondaries) {
            passToSecondary[si.passIdx] = si.cmdBuf;
        }

        for (size_t pi = 0; pi < passes.size(); pi++) {
            auto& passInfo = passes[pi];

            // Insert barriers for this pass on primary
            _renderGraph.insertBarriersForPass(primaryCmd, static_cast<uint32_t>(pi));

            // TDR-HUNT 2026-08-04: bracket every graph pass with GPU checkpoints.
            // On device loss the driver reports the last marker retired at
            // TOP_OF_PIPE and at BOTTOM_OF_PIPE; the pass that has a "begin"
            // but no matching "end" is the one that was executing when the GPU
            // faulted. Two command-buffer writes per pass, no sync, no readback.
            // The armed check hoists the string concat out of the disarmed path,
            // so OPENGIRL_GPU_CHECKPOINTS=0 costs one predictable branch.
            const bool cpOn = gpufx::checkpointsArmed();
            if (cpOn) gpufx::setCheckpoint(primaryCmd, (passInfo.name + " [begin]").c_str());
            // [GQWIT] graph pass pi = step kGqGraphBase + pi; both marks sit outside the RP instance.
            const uint32_t gqStep = std::min<uint32_t>(gpufx::kGqGraphBase + static_cast<uint32_t>(pi), gpufx::kGqGraphLast);
            if (gpufx::kGqGraphBase + static_cast<uint32_t>(pi) > gpufx::kGqGraphLast) {
                // Unreachable today (max 18 passes -> step <= 28). If the graph ever grows past it, passes share step
                // kGqGraphLast and a hang there names a RANGE, not one pass: say so once per process.
                static bool s_gqClampSaid = false;   // single marking thread (gqwitMark's host-record rule)
                if (!s_gqClampSaid) {
                    s_gqClampSaid = true;
                    printf("[GQWIT] clamp hit pi=%u: graph passes from here on share step %u\n",
                           static_cast<unsigned>(pi), static_cast<unsigned>(gpufx::kGqGraphLast));
                    fflush(stdout);
                }
            }
            gqMark(primaryCmd, _currentFrame, gqStep, false, passInfo.name.c_str());

            if (!passInfo.hasRenderPass) {
                // Compute pass — record inline on primary
                if (passInfo.callback) {
                    passInfo.callback(primaryCmd);
                }
                gqMark(primaryCmd, _currentFrame, gqStep, true, passInfo.name.c_str());
                if (cpOn) gpufx::setCheckpoint(primaryCmd, (passInfo.name + " [end]").c_str());
                continue;
            }

            // Begin render pass with SECONDARY_COMMAND_BUFFERS content mode
            VkRenderPassBeginInfo rpBegin = {};
            rpBegin.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
            rpBegin.renderPass = passInfo.renderPass;
            rpBegin.framebuffer = passInfo.framebuffer;
            rpBegin.renderArea.offset = {0, 0};
            rpBegin.renderArea.extent = passInfo.extent;
            rpBegin.clearValueCount = static_cast<uint32_t>(passInfo.clearValues.size());
            rpBegin.pClearValues = passInfo.clearValues.data();

            VkCommandBuffer sec = passToSecondary[pi];
            if (sec != VK_NULL_HANDLE) {
                JR_vkCmdBeginRenderPass(primaryCmd, &rpBegin, VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);
                vkCmdExecuteCommands(primaryCmd, 1, &sec);
            } else {
                // [PARREC-FIX] No secondary for this pass: record it INLINE on the primary.
                // Same body a worker records (the callback = pass body + dynamic suffix); Phase 3
                // has joined every worker, so the primary is the only recorder now.
                JR_vkCmdBeginRenderPass(primaryCmd, &rpBegin, VK_SUBPASS_CONTENTS_INLINE);
                if (passInfo.callback) {
                    passInfo.callback(primaryCmd);
                }
            }

            JR_vkCmdEndRenderPass(primaryCmd);
            gqMark(primaryCmd, _currentFrame, gqStep, true, passInfo.name.c_str());
            if (cpOn) gpufx::setCheckpoint(primaryCmd, (passInfo.name + " [end]").c_str());
        }

        // Extra secondaries are freed when we reset the pool next frame — no manual free needed.

        QueryPerformanceCounter(&mtEnd);
        LARGE_INTEGER freq;
        QueryPerformanceFrequency(&freq);
        float msPerTick = 1000.0f / static_cast<float>(freq.QuadPart);
        _mtCmdRecordParallelMs = static_cast<float>(mtEnd.QuadPart - mtStart.QuadPart) * msPerTick;
        _mtDispatchMs = static_cast<float>(mtPhase2End.QuadPart - mtStart.QuadPart) * msPerTick;
        _mtWorkerWaitMs = static_cast<float>(mtPhase3End.QuadPart - mtPhase2End.QuadPart) * msPerTick;
        _mtPrimaryExecMs = static_cast<float>(mtEnd.QuadPart - mtPhase3End.QuadPart) * msPerTick;
        _mtGetPassesMs = static_cast<float>(mtAfterGetPasses.QuadPart - mtStart.QuadPart) * msPerTick;
        _mtPoolResetMs = static_cast<float>(mtAfterPoolReset.QuadPart - mtAfterGetPasses.QuadPart) * msPerTick;
        _mtSecAllocMs = static_cast<float>(mtAfterSecAlloc.QuadPart - mtAfterPoolReset.QuadPart) * msPerTick;
        // [ENGTHR-WAIT] 2026-12-13: Phase-3 worker wait (already timed above; no lock is
        // held here, the Phase-2/3 locks are block-scoped). endEpochMs is this call's time,
        // later than the wait's end by _mtPrimaryExecMs.
        engthrWaitNote("vkWorkers", "endFrameBody", static_cast<double>(_mtWorkerWaitMs),
                       static_cast<long long>(_frameCount.load(std::memory_order_relaxed)));
    } else {
        // --- SERIAL PATH: Original single-threaded recording ---
        LARGE_INTEGER mtStart, mtEnd;
        QueryPerformanceCounter(&mtStart);

        _renderGraph.execute(_commandBuffers[_currentFrame]);

        QueryPerformanceCounter(&mtEnd);
        LARGE_INTEGER freq;
        QueryPerformanceFrequency(&freq);
        _mtCmdRecordSerialMs = static_cast<float>(mtEnd.QuadPart - mtStart.QuadPart) * 1000.0f
                               / static_cast<float>(freq.QuadPart);
    }
    _reflectionOwner.record(_commandBuffers[_currentFrame], _currentFrame, _deferred, _sky);
    QueryPerformanceCounter(&_cpuAfterRecordingSaved);

    // G2B-B population ruler. Cumulative counts deliberately survive batching
    // cache reuse and make both direct and MDI coverage visible without reading
    // back pixels. Raster truth remains a separate owner gate.
    // [TELPHASE R5b] site 73, P=300 (was residue 0).
    if (telphase::due(300, 73, _frameCount.load(std::memory_order_relaxed))) {
        fprintf(stdout, "[PBR-CULL] f=%llu on=%d singleCum=%llu doubleCum=%llu\n",
                static_cast<unsigned long long>(
                    _frameCount.load(std::memory_order_relaxed)),
                _pbrCullEnabled ? 1 : 0,
                static_cast<unsigned long long>(
                    _pbrCullSingleCum.load(std::memory_order_relaxed)),
                static_cast<unsigned long long>(
                    _pbrCullDoubleCum.load(std::memory_order_relaxed)));
        fflush(stdout);
    }

    // P-HUD: HUD render pass (after composite, before ImGui)
    // Uses secondary command buffer caching: record once, re-execute until dirty.
    {
        bool hasHudContent = (!_hudBatches.empty() || _hudReuseRequested) && _hudCameraSet && _hudRenderPass != VK_NULL_HANDLE;
        // HUD secondary caching DISABLED — stale material descriptor set references
        // cause rainbow artifacts when textures are evicted/reloaded. The real fix for
        // HUD recording cost is disabling validation layers (Debug→RelWithDebInfo),
        // which drops per-call overhead from ~10μs to ~1μs (4ms → 0.4ms).
        bool canReuse = false;

        if (hasHudContent) {
            // Always update HUD scene UBO (camera may have changed)
            SceneUBOData hudUbo = {};
            memcpy(hudUbo.view, _hudCamera.viewMatrix, sizeof(float) * 16);
            memcpy(hudUbo.proj, _hudCamera.projMatrix, sizeof(float) * 16);
            hudUbo.cameraPos[0] = _hudCamera.position[0];
            hudUbo.cameraPos[1] = _hudCamera.position[1];
            hudUbo.cameraPos[2] = _hudCamera.position[2];
            hudUbo.cameraPos[3] = 0.0f;
            hudUbo.lightDir[0] = 0.0f; hudUbo.lightDir[1] = -1.0f; hudUbo.lightDir[2] = 0.0f; hudUbo.lightDir[3] = 0.0f;
            hudUbo.lightColor[0] = 1.0f; hudUbo.lightColor[1] = 1.0f; hudUbo.lightColor[2] = 1.0f; hudUbo.lightColor[3] = 1.0f;
            hudUbo.skyParam2[0] = 1.0f; hudUbo.skyParam2[1] = 1.0f; hudUbo.skyParam2[2] = 1.0f; hudUbo.skyParam2[3] = 1.0f;
            hudUbo.skyParam3[0] = 1.0f; hudUbo.skyParam3[1] = 1.0f; hudUbo.skyParam3[2] = 1.0f; hudUbo.skyParam3[3] = 1.0f;
            hudUbo.skyParam0[0] = 0.0f; hudUbo.skyParam0[1] = -1.0f; hudUbo.skyParam0[2] = 0.0f; hudUbo.skyParam0[3] = 1.0f;
            // [ATM-HOIST] the HUD sets share the frame's light SSBO (light[0] cosChi) but carry
            // their own sky fields, so the HUD tail is computed from hudUbo, not copied.
            const float hudCosChi = atmHoistFill(hudUbo, _atmLight0Directional ? _atmLight0Dir : nullptr);
            static uint64_t s_atmCensusHud = 0;
            atmHoistCensus("hud", hudUbo, hudCosChi, s_atmCensusHud);
            memcpy(_hudSceneUBOMapped[_currentFrame], &hudUbo, sizeof(SceneUBOData));

            if (canReuse) {
                // Fast path: execute cached secondary command buffer (~0.1ms vs 4.4ms)
                VkRenderPassBeginInfo rpBegin = {};
                rpBegin.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
                rpBegin.renderPass = _hudRenderPass;
                rpBegin.framebuffer = _hudFramebuffers[acquiredImageIndex];
                rpBegin.renderArea.extent = _swapchain.renderExtent();
                VkClearValue clearValues[2] = {};
                clearValues[1].depthStencil = { 0.0f, 0 };
                rpBegin.clearValueCount = 2;
                rpBegin.pClearValues = clearValues;
                JR_vkCmdBeginRenderPass(_commandBuffers[_currentFrame], &rpBegin, VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);
                vkCmdExecuteCommands(_commandBuffers[_currentFrame], 1, &_hudSecondaryCmdBuf[_currentFrame]);
                JR_vkCmdEndRenderPass(_commandBuffers[_currentFrame]);
            } else {
                // Slow path: record secondary command buffer and execute it
                // Allocate secondary if needed
                if (_hudCmdPool == VK_NULL_HANDLE) {
                    VkCommandPoolCreateInfo poolInfo = {};
                    poolInfo.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
                    poolInfo.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
                    poolInfo.queueFamilyIndex = _ctx.graphicsQueueFamily;
                    vkCreateCommandPool(_ctx.device, &poolInfo, nullptr, &_hudCmdPool);
                    VkCommandBufferAllocateInfo allocInfo2 = {};
                    allocInfo2.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
                    allocInfo2.commandPool = _hudCmdPool;
                    allocInfo2.level = VK_COMMAND_BUFFER_LEVEL_SECONDARY;
                    allocInfo2.commandBufferCount = MAX_FRAMES_IN_FLIGHT;
                    vkAllocateCommandBuffers(_ctx.device, &allocInfo2, _hudSecondaryCmdBuf);
                }

                // Record secondary command buffer
                VkCommandBufferInheritanceInfo inheritance = {};
                inheritance.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_INHERITANCE_INFO;
                inheritance.renderPass = _hudRenderPass;
                inheritance.subpass = 0;
                inheritance.framebuffer = VK_NULL_HANDLE;  // compatible with any framebuffer

                VkCommandBufferBeginInfo hudBeginInfo = {};
                hudBeginInfo.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
                hudBeginInfo.flags = VK_COMMAND_BUFFER_USAGE_RENDER_PASS_CONTINUE_BIT;
                hudBeginInfo.pInheritanceInfo = &inheritance;

                vkResetCommandBuffer(_hudSecondaryCmdBuf[_currentFrame], 0);
                vkBeginCommandBuffer(_hudSecondaryCmdBuf[_currentFrame], &hudBeginInfo);

                vkCmdBindPipeline(_hudSecondaryCmdBuf[_currentFrame], VK_PIPELINE_BIND_POINT_GRAPHICS, _deferred.hudPipeline());

                VkViewport viewport = {};
                viewport.width = static_cast<float>(_swapchain.renderExtent().width);
                viewport.height = static_cast<float>(_swapchain.renderExtent().height);
                viewport.maxDepth = 1.0f;
                vkCmdSetViewport(_hudSecondaryCmdBuf[_currentFrame], 0, 1, &viewport);

                VkRect2D scissor = {};
                scissor.extent = _swapchain.renderExtent();
                vkCmdSetScissor(_hudSecondaryCmdBuf[_currentFrame], 0, 1, &scissor);

                vkCmdBindDescriptorSets(_hudSecondaryCmdBuf[_currentFrame], VK_PIPELINE_BIND_POINT_GRAPHICS,
                                        _deferred.pipelineLayout(), 0, 1, &_hudDescSet[_currentFrame], 0, nullptr);

                if (_supportsMultiDrawIndirect && !_hudIndirectGroups.empty())
                    drawIndirectGroupList(_hudSecondaryCmdBuf[_currentFrame], _deferred.pipelineLayout(), _hudIndirectGroups, true);
                else
                    drawBatchList(_hudSecondaryCmdBuf[_currentFrame], _deferred.pipelineLayout(), _hudBatches, true);

                vkEndCommandBuffer(_hudSecondaryCmdBuf[_currentFrame]);
                _hudSecondaryValid[_currentFrame] = true;

                // Execute the newly recorded secondary
                VkRenderPassBeginInfo rpBegin = {};
                rpBegin.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
                rpBegin.renderPass = _hudRenderPass;
                rpBegin.framebuffer = _hudFramebuffers[acquiredImageIndex];
                rpBegin.renderArea.extent = _swapchain.renderExtent();
                VkClearValue clearValues[2] = {};
                clearValues[1].depthStencil = { 0.0f, 0 };
                rpBegin.clearValueCount = 2;
                rpBegin.pClearValues = clearValues;
                JR_vkCmdBeginRenderPass(_commandBuffers[_currentFrame], &rpBegin, VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);
                vkCmdExecuteCommands(_commandBuffers[_currentFrame], 1, &_hudSecondaryCmdBuf[_currentFrame]);
                JR_vkCmdEndRenderPass(_commandBuffers[_currentFrame]);
            }
        }
        _hudReuseRequested = false;
    }

    // M80 named upscale seam: scene + HUD are complete at render extent. A
    // spatial v1 pass fills the native WSI image before native-resolution UI.
    // Depth is exposed; motion vectors and jitter are explicitly absent.
    if (_postProcess.scaledPresent()) {
        UpscaleFrameData upscaleFrame = {};
        upscaleFrame.renderExtent = _swapchain.renderExtent();
        upscaleFrame.presentExtent = _swapchain.presentExtent();
        upscaleFrame.inputImage = _postProcess.upscaleInputImage();
        upscaleFrame.outputImage = _swapchain.images()[acquiredImageIndex];
        upscaleFrame.depthImage = _swapchain.depthImage();
        upscaleFrame.depthView = _swapchain.depthImageView();
        upscaleFrame.motionVectorsAvailable = false;
        upscaleFrame.jitterAvailable = false;
        _upscale.recordBeforePresent(_commandBuffers[_currentFrame], upscaleFrame);
    }

    QueryPerformanceCounter(&_cpuAfterHudSaved);

    // M8: ImGui render pass (after forward, before present)
    // P14: shouldRender() is true when debug overlay is enabled OR login panel is visible.
    if (_overlay.isInitialized()) {
        if (_bodyFrameJob) {
            _overlay.renderDetached(_bodyFrameJob->overlayDrawData,
                                    _commandBuffers[_currentFrame], acquiredImageIndex,
                                    _swapchain.presentExtent(), _bodyFrameJob->frameSlot, _swapchain.images()[acquiredImageIndex], _swapchain.format());
        } else if (_overlay.shouldRender()) {
            _overlay.emitContent();
            _overlay.render(_commandBuffers[_currentFrame], acquiredImageIndex,
                            _swapchain.presentExtent(), _swapchain.images()[acquiredImageIndex], _swapchain.format(), _currentFrame);
        } else {
            _overlay.endFrameNoRender();
        }
    }
    _skipOverlay = false;
    QueryPerformanceCounter(&_cpuAfterImguiSaved);

    // GPU-A oracle writes are complete in the scene, before either submit path.
    if (skinCombinedEnabled() && skinCombinedOracle()) {
        VkMemoryBarrier oracleHost{VK_STRUCTURE_TYPE_MEMORY_BARRIER};
        oracleHost.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
        oracleHost.dstAccessMask = VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(_commandBuffers[_currentFrame], VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,
                             VK_PIPELINE_STAGE_HOST_BIT, 0, 1, &oracleHost, 0, nullptr, 0, nullptr);
    }

    // P11 Step 5: If defer mode, scene is recorded — stop here and let
    // submitAndPresent() handle the UI render pass + submit + present.
    if (_deferSubmit) {
        _sceneRecorded = true;
        return;
    }


#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::captureRecord(_commandBuffers[_currentFrame],_ctx.device,_swapchain.images()[acquiredImageIndex],_swapchain.format(),_swapchain.presentExtent(),
        _swapchain.depthImage(),_ctx.depthFormat,_swapchain.renderExtent(),
        _shadow.shadowImage(),_shadow.depthFormat(),{ShadowSystem::mapSize(),ShadowSystem::mapSize()},
        _oracleDepthCamera.viewMatrix,_oracleDepthCamera.projMatrix,_jointShadowUBO,acquiredImageIndex,_jointImageGeneration));
#endif
    // Transition swapchain to present layout
    {
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.oldLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
        barrier.newLayout = VK_IMAGE_LAYOUT_PRESENT_SRC_KHR;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.image = _swapchain.images()[acquiredImageIndex];
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.levelCount = 1;
        barrier.subresourceRange.layerCount = 1;
        barrier.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        barrier.dstAccessMask = 0;

        vkCmdPipelineBarrier(_commandBuffers[_currentFrame],
                             VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                             VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,
                             0, 0, nullptr, 0, nullptr, 1, &barrier);
    }

    // BLINK-CATCHER (P10E path): append the ring blit to THIS command buffer -- no extra
    // submit, no stall. The swapchain image is in PRESENT_SRC_KHR here and carries the
    // fully composited frame including the ImGui frame-number overlay. Harvest of the
    // previous capture into this slot is safe because prepareFrame already waited
    // _inFlightFences[_currentFrame] (proof: the vkResetFences below).
    // PIN_RENDER. Design: _BLINKCATCHER_DESIGN_2026-08-17.md
    if (blink::Enabled()) {
        blink::FrameHook bh;
        bh.device         = _ctx.device;
        bh.physicalDevice = _ctx.physicalDevice;
        bh.cmd            = _commandBuffers[_currentFrame];
        bh.srcImage       = _swapchain.images()[acquiredImageIndex];
        bh.srcFormat      = _swapchain.format();
        bh.srcExtent      = _swapchain.presentExtent();
        bh.slot           = (uint32_t)_currentFrame;
        bh.engineFrame    = _frameCount.load(std::memory_order_relaxed);
        blink::RecordFrame(bh);
    }

    // P8a-1: Frame-end timestamp
    if (_ctx.timestampsSupported && _timestampPools[_currentFrame] != VK_NULL_HANDLE) {
        vkCmdWriteTimestamp(_commandBuffers[_currentFrame], VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,
                            _timestampPools[_currentFrame], 13); // frame end
    }

    {
        VkResult endResult = vkEndCommandBuffer(_commandBuffers[_currentFrame]);
        if (endResult != VK_SUCCESS) {
            fprintf(stderr, "P10E: vkEndCommandBuffer failed (%d) at frame %llu — skipping frame\n",
                    (int)endResult, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
            if (_bodyFrameJob && _engineThreadDepth == 2) {
                _bodyFrameJob->status = EngineFrameJob::Status::RecordError;
                _bodyFrameJob->result = endResult;
            } else {
                recreateFrameSync(_currentFrame);
                _swapchainRecoveryPending = true;
            }
            return;
        }
    }

    VkPipelineStageFlags waitStage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    VkSubmitInfo submitInfo = {};
    submitInfo.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
    submitInfo.waitSemaphoreCount = 1;
    submitInfo.pWaitSemaphores = &_imageAvailableSemaphores[_currentFrame];
    submitInfo.pWaitDstStageMask = &waitStage;
    submitInfo.commandBufferCount = 1;
    submitInfo.pCommandBuffers = &_commandBuffers[_currentFrame];
    submitInfo.signalSemaphoreCount = 1;
    if (_renderFinishedPerImage.size() != _swapchain.images().size()) ensureRenderFinishedPerImage();
    submitInfo.pSignalSemaphores = &_renderFinishedPerImage[acquiredImageIndex];

    // P10E: Reset fence right before submit so early-bail paths leave it signaled
    vkResetFences(_ctx.device, 1, &_inFlightFences[_currentFrame]);

    LARGE_INTEGER qpcBeforeSubmit, qpcAfterSubmit;
    QueryPerformanceCounter(&qpcBeforeSubmit);
    {
        // V1-f: frame-command-buffer submit census. Bar P7 judges frameSubmits == 1
        // on every frame; counted at the CALL rather than at success, so a failed
        // submit plus its recovery submit reads as 2 -- which is the truth, and the
        // truth is the point of a standing regression guard.
        ++_frameSubmitsThisFrame;
        VkResult submitResult = _ctx.withQueue([&] {
#ifdef JOINT_NATIVE_RECORDER
            return jr::submit(_ctx.graphicsQueue,1,&submitInfo,_inFlightFences[_currentFrame],1,_currentFrame,acquiredImageIndex);
#else
            return vkQueueSubmit(_ctx.graphicsQueue, 1, &submitInfo, _inFlightFences[_currentFrame]);
#endif
        });
        if (submitResult == VK_SUCCESS) uafNoteSubmitted();
        _shadowTickets.submit(_currentFrame,submitResult==VK_SUCCESS);
        reflectionRecordGuard.submitted = true;
        rp977::lifetimeTrace(31,{_currentFrame,rp977::traceBits(_inFlightFences[_currentFrame]),rp977::traceBits(_commandBuffers[_currentFrame]),rp977::traceBits(_ctx.graphicsQueue),uint64_t(submitResult)});
        _reflectionOwner.submitted(_currentFrame, submitResult == VK_SUCCESS);
        if (submitResult != VK_SUCCESS) {
            _shadowMapValid=false; _farShadowMapValid=false;
            fprintf(stderr, "P10E: vkQueueSubmit failed (%d) at frame %llu — recovering\n",
                    (int)submitResult, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
            if (_bodyFrameJob && _engineThreadDepth == 2) {
                _bodyFrameJob->status = submitResult == VK_ERROR_DEVICE_LOST
                    ? EngineFrameJob::Status::SubmitDeviceLost : EngineFrameJob::Status::SubmitError;
                _bodyFrameJob->result = submitResult;
            } else if (submitResult == VK_ERROR_DEVICE_LOST) {
                // KVM or GPU reset — mark surface lost for full recovery next frame
                noteDeviceLost("frame vkQueueSubmit (P10E)");
            }
            // Fence was reset but submit failed (never signaled). Try empty submit to re-signal it.
            // If device is lost, this will also fail — prepareFrame handles VK_ERROR_DEVICE_LOST
            // from vkWaitForFences so we won't deadlock.
            VkSubmitInfo recoverySubmit = {};
            recoverySubmit.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
            recoverySubmit.waitSemaphoreCount = 1;
            recoverySubmit.pWaitSemaphores = &_imageAvailableSemaphores[_currentFrame];
            recoverySubmit.pWaitDstStageMask = &waitStage;
            ++_frameSubmitsThisFrame;   // V1-f: the recovery submit is a submit too
            VkResult recoveryResult = _ctx.withQueue([&] {
#ifdef JOINT_NATIVE_RECORDER
                return jr::submit(_ctx.graphicsQueue,1,&recoverySubmit,_inFlightFences[_currentFrame],3,_currentFrame,0);
#else
                return vkQueueSubmit(_ctx.graphicsQueue, 1, &recoverySubmit,
                                     _inFlightFences[_currentFrame]);
#endif
            });
            if (recoveryResult != VK_SUCCESS) {
                fprintf(stderr, "P10E: recovery submit failed (%d) at frame %llu\n",
                        (int)recoveryResult, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
                if (recoveryResult == VK_ERROR_DEVICE_LOST && _bodyFrameJob)
                    _bodyFrameJob->status = EngineFrameJob::Status::SubmitDeviceLost;
            }
            return;
        }
    }
    if (_bodyFrameJob) {
        _bodyFrameJob->submitted = true;
        _bodyFrameJob->advanceFrame = true;
    }
    QueryPerformanceCounter(&qpcAfterSubmit);
    // [SUBMITLAT] submit site 1 of 2 (endFrameBody). Site 2 is submitAndPresent().
    captureSubmitStamp(qpcAfterSubmit);

    // Warm-tier async rework: the per-frame submit SUCCEEDED (failure paths returned
    // above), so the tier copies recorded into this command buffer are now in flight.
    // Clear them (Phase 2 done) and COMMIT the staged finalize records — stamp them
    // onto the FIF clock so they apply once the fence passes.
    _resources.onTierCopiesSubmitted();
    // [ATLAS-ASYNC-STAGING W2] submit succeeded — the async staging->atlas copies
    // recorded into this command buffer now ride this slot's fence. Move their staging
    // buffers into the release ring (freed at the next prepareFrame for this slot).
    _resources.onAtlasStagingCopiesSubmitted(_currentFrame);
    mesh_cache_commit_tier_finalize_impl();

    runSkinPos16PixelProbe(acquiredImageIndex);
    runSkinVqPixelProbe(acquiredImageIndex);   // diagnostic, OPENGIRL_SKIN_VQ_PROBE=1
    runDecimPixelProbe(acquiredImageIndex);    // diagnostic, OPENGIRL_DECIM_PROBE=1
    LARGE_INTEGER qpcBeforePresent, qpcAfterPresent;
    QueryPerformanceCounter(&qpcBeforePresent);
    VkPresentInfoKHR presentInfo = {};
    presentInfo.sType = VK_STRUCTURE_TYPE_PRESENT_INFO_KHR;
    presentInfo.waitSemaphoreCount = 1;
    presentInfo.pWaitSemaphores = &_renderFinishedPerImage[acquiredImageIndex];
    presentInfo.swapchainCount = 1;
    VkSwapchainKHR sc = _swapchain.swapchain();
    presentInfo.pSwapchains = &sc;
    presentInfo.pImageIndices = &acquiredImageIndex;
    uint32_t attributionPresent = 0;
    VkResult presentResult = _ctx.withQueue([&] {
        attributionPresent = rdocMaybeCapture();
        return vkQueuePresentKHR(_ctx.graphicsQueue, &presentInfo);
    });
    QueryPerformanceCounter(&qpcAfterPresent);
    if (attributionPresent != 0) {
        if (presentResult == VK_SUCCESS) captureObjectAttribution(attributionPresent);
        else fprintf(stderr, "[OBJID] trigger=1 readback=0 reason=present-failed present=%u vk=%d\n",
                     attributionPresent, static_cast<int>(presentResult));
    }
    if (presentResult == VK_SUCCESS) { gbufCaptureAtFrameTick(*this); r71FramePace(this->engineFrameCount()); }

    if (_bodyFrameJob && _engineThreadDepth == 2) {
        _bodyFrameJob->result = presentResult;
        if (presentResult == VK_SUCCESS) _bodyFrameJob->status = EngineFrameJob::Status::Success;
        else if (presentResult == VK_ERROR_OUT_OF_DATE_KHR || presentResult == VK_SUBOPTIMAL_KHR)
            _bodyFrameJob->status = EngineFrameJob::Status::PresentOutOfDate;
        else if (presentResult == VK_ERROR_SURFACE_LOST_KHR)
            _bodyFrameJob->status = EngineFrameJob::Status::PresentSurfaceLost;
        else if (presentResult == VK_ERROR_DEVICE_LOST)
            _bodyFrameJob->status = EngineFrameJob::Status::PresentDeviceLost;
        else
            _bodyFrameJob->status = EngineFrameJob::Status::PresentError;
    } else if (presentResult == VK_ERROR_OUT_OF_DATE_KHR || presentResult == VK_SUBOPTIMAL_KHR) {
        if (presentResult == VK_ERROR_OUT_OF_DATE_KHR) noteSwapchainOutOfDate("depth1-present-p10e");
        _framebufferResized = true;
        // Query fresh surface caps instead of reading stale swapchain extent
        VkSurfaceCapabilitiesKHR freshCaps = {};
        vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx.physicalDevice, _ctx.surface, &freshCaps);
        if (freshCaps.currentExtent.width > 0 && freshCaps.currentExtent.height > 0) {
            _pendingWidth = freshCaps.currentExtent.width;
            _pendingHeight = freshCaps.currentExtent.height;
        } else {
            // Fallback to window rect
            RECT rc;
            if (GetClientRect(static_cast<HWND>(_windowHandle), &rc)) {
                _pendingWidth = static_cast<uint32_t>(rc.right - rc.left);
                _pendingHeight = static_cast<uint32_t>(rc.bottom - rc.top);
            }
        }
    } else if (presentResult == VK_ERROR_SURFACE_LOST_KHR || presentResult == VK_ERROR_DEVICE_LOST) {
        // KVM switch or display device change — surface is dead, rebuild next frame
        fprintf(stderr, "KVM recovery: present returned %d — rebuilding surface\n", (int)presentResult);
        if (presentResult == VK_ERROR_DEVICE_LOST) noteDeviceLost("vkQueuePresentKHR (P10E)");
        _surfaceLost = true;
    } else if (presentResult != VK_SUCCESS) {
        fprintf(stderr, "P10E: generic present failure (%d) requires sync/swapchain recovery\n",
                (int)presentResult);
        recreateFrameSync(_currentFrame);
        _swapchainRecoveryPending = true;
    } else if (presentResult == VK_SUCCESS && _deviceLost) {
        // A completed present proves the device is alive — KVM-transient -4; disarm.
        fprintf(stderr, "[DEVICE-LOST] present OK — device recovered (transient); policy disarmed\n");
        fflush(stderr);
        _deviceLost = false;
    }

    // P10E: End CPU timing
    QueryPerformanceCounter(&cpuEnd);
    {
        float toMs = 1000.0f / static_cast<float>(_cpuFreqSaved.QuadPart);
        _cpuTiming.fenceWaitMs   = _fenceWaitMsSaved;  // C1 fix: real vkWaitForFences span (prepareFrame)
        _cpuTiming.ssboUpdateMs  = static_cast<float>(_cpuAfterSSBOSaved.QuadPart - _cpuAfterFenceSaved.QuadPart) * toMs;
        _cpuTiming.cmdRecordMs   = static_cast<float>(cpuEnd.QuadPart - _cpuAfterSSBOSaved.QuadPart) * toMs;
        _cpuTiming.totalEngineMs = static_cast<float>(cpuEnd.QuadPart - _cpuStartSaved.QuadPart) * toMs;
        _cpuTiming.shimBeginMs   = _viewerCpuTiming.shimBeginMs;
        _cpuTiming.shimSubmitMs  = _viewerCpuTiming.shimSubmitMs;
        _cpuTiming.shimEndMs     = _viewerCpuTiming.shimEndMs;
        _cpuTiming.viewerLoopMs  = _viewerCpuTiming.viewerLoopMs;
        _cpuTiming.wallClockMs   = _viewerCpuTiming.wallClockMs;
        // P12e-mt: Multi-threaded command recording timing
        _cpuTiming.mtCmdRecordSerialMs   = _mtCmdRecordSerialMs;
        _cpuTiming.mtCmdRecordParallelMs = _mtCmdRecordParallelMs;
        _cpuTiming.mtEnabled             = _mtCommandRecording;
        // P12e-perf: Sub-breakdown of cmdRecordMs
        _cpuTiming.renderGraphBuildMs = static_cast<float>(_cpuAfterRGBuildSaved.QuadPart - _cpuAfterSSBOSaved.QuadPart) * toMs;
        _cpuTiming.textureCopyMs      = static_cast<float>(_cpuAfterTexCopySaved.QuadPart - _cpuAfterRGBuildSaved.QuadPart) * toMs;
        _cpuTiming.parallelOverheadMs = static_cast<float>(_cpuAfterRecordingSaved.QuadPart - _cpuAfterTexCopySaved.QuadPart) * toMs
                                        - (_mtCommandRecording ? _mtCmdRecordParallelMs : _mtCmdRecordSerialMs);
        _cpuTiming.imguiMs            = static_cast<float>(_cpuAfterImguiSaved.QuadPart - _cpuAfterRecordingSaved.QuadPart) * toMs;
        // [IN1] rung B3: the post-ImGui tail. Without it the four spans above stop at
        // _cpuAfterImguiSaved while cmdRecordMs runs to cpuEnd, leaving ~0.28 ms
        // structurally unattributable. Added because the tiling bar caught it.
        _cpuTiming.cmdRecordTailMs    = static_cast<float>(cpuEnd.QuadPart - _cpuAfterImguiSaved.QuadPart) * toMs;
        _cpuTiming.uiPassMs           = 0.0f;  // no UI pass in direct endFrame path
        _cpuTiming.acquireMs          = static_cast<float>(_cpuAfterAcquireSaved.QuadPart - _cpuBeforeAcquireSaved.QuadPart) * toMs;
        _cpuTiming.queueSubmitMs      = static_cast<float>(qpcAfterSubmit.QuadPart - qpcBeforeSubmit.QuadPart) * toMs;
        _cpuTiming.queuePresentMs     = static_cast<float>(qpcAfterPresent.QuadPart - qpcBeforePresent.QuadPart) * toMs;
        // P12e-perf: Resource growth tracking
        _cpuTiming.occlusionHistorySize = static_cast<uint32_t>(_occlusionHistory.size());
        _cpuTiming.valid         = true;
    }

#if DIAG_ENABLED
    // Engine timing log (direct endFrame path) — every 10 frames or on >5ms spikes
    if (_cpuTiming.totalEngineMs > 5.0f || (_frameCount.load(std::memory_order_relaxed) % 10) == 0) {
        static FILE* engineTimingFile2 = nullptr;
        if (!engineTimingFile2) engineTimingFile2 = fopen("engine_timing.log", "a");
        if (engineTimingFile2) {
            float toMs2 = 1000.0f / static_cast<float>(_cpuFreqSaved.QuadPart);
            float tsMs2 = static_cast<float>(_cpuAfterTimestampsSaved.QuadPart - _cpuAfterFenceSaved.QuadPart) * toMs2;
            float xformMs2 = static_cast<float>(_cpuAfterSSBOSaved.QuadPart - _cpuAfterAcquireSaved.QuadPart) * toMs2;
            float hudMs2 = static_cast<float>(_cpuAfterHudSaved.QuadPart - _cpuAfterRecordingSaved.QuadPart) * toMs2;
            float imguiOnly2 = static_cast<float>(_cpuAfterImguiSaved.QuadPart - _cpuAfterHudSaved.QuadPart) * toMs2;
            fprintf(engineTimingFile2, "ENG frame=%llu total=%.1f fence=%.1f ssbo=%.1f(ts=%.1f xform=%.1f hiz=%.1f sort=%.1f) rgBuild=%.1f texCopy=%.1f record=%.1f hud=%.1f imgui=%.1f acquire=%.1f submit=%.1f present=%.1f gpu(total=%.1f shad=%.1f gbuf=%.1f light=%.1f fwd=%.1f bloom=%.1f comp=%.1f valid=%d) opq=%u/%uB/%uG trans=%u skOpq=%u/%uB/%uG skTr=%u hudB=%u hudG=%u indirect=%d shad$=%d\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                _cpuTiming.totalEngineMs, _cpuTiming.fenceWaitMs,
                _cpuTiming.ssboUpdateMs, tsMs2, xformMs2, _xformHizMs, _xformSortMs,
                _cpuTiming.renderGraphBuildMs, _cpuTiming.textureCopyMs,
                _mtCommandRecording ? _cpuTiming.mtCmdRecordParallelMs : _cpuTiming.mtCmdRecordSerialMs,
                hudMs2, imguiOnly2, _cpuTiming.acquireMs,
                _cpuTiming.queueSubmitMs, _cpuTiming.queuePresentMs,
                _gpuTiming.totalGpuMs, _gpuTiming.shadowMs, _gpuTiming.gbufferMs,
                _gpuTiming.lightingMs, _gpuTiming.forwardMs, _gpuTiming.bloomMs,
                _gpuTiming.compositeMs, _gpuTiming.valid ? 1 : 0,
                (unsigned)_opaqueDrawList.size(), (unsigned)_opaqueBatches.size(), (unsigned)_opaqueIndirectGroups.size(),
                (unsigned)_transparentDrawList.size(),
                (unsigned)_skinnedOpaqueDrawList.size(), (unsigned)_skinnedOpaqueBatches.size(),
                (unsigned)_skinnedOpaqueIndirectGroups.size(),
                (unsigned)_skinnedTransparentDrawList.size(),
                (unsigned)_hudBatches.size(),
                (unsigned)_hudIndirectGroups.size(),
                _supportsMultiDrawIndirect ? 1 : 0,
                _shadowDirty ? 0 : 1);
            fflush(engineTimingFile2);
        }
    }
#endif

    // M8: Compute frame stats
    {
        LARGE_INTEGER now;
        QueryPerformanceCounter(&now);
        FrameStats stats = _overlay.getFrameStats();
        int64_t lastCounter = _overlay.getLastPerfCounter();
        if (lastCounter != 0) {
            int64_t elapsed = now.QuadPart - lastCounter;
            float dt = static_cast<float>(elapsed) / static_cast<float>(_overlay.getPerfFrequency());
            stats.frameTimeMs = dt * 1000.0f;
            stats.fps = (dt > 0.0f) ? (1.0f / dt) : 0.0f;
        }
        _overlay.setLastPerfCounter(now.QuadPart);
        stats.drawCallsOpaque = static_cast<uint32_t>(_opaqueDrawList.size());
        stats.drawCallsTransparent = static_cast<uint32_t>(_transparentDrawList.size());
        stats.drawCallsSkinned = static_cast<uint32_t>(_skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size());
        stats.drawCallsTerrain = static_cast<uint32_t>(_terrainDrawList.size());
        stats.drawCallsWater = static_cast<uint32_t>(_waterDrawList.size());
        stats.batchCountOpaque = static_cast<uint32_t>(_opaqueBatches.size());
        stats.batchCountShadow = static_cast<uint32_t>(_shadowBatches.size() + _pbrMaskShadowBatches.size());
        stats.indirectGroupsOpaque = static_cast<uint32_t>(_opaqueIndirectGroups.size());
        stats.indirectGroupsShadow = static_cast<uint32_t>(_shadowIndirectGroups.size());
        stats.hizCulled = _hizCulledThisFrame;
        stats.hizCulledTerrain = _hizCulledTerrainThisFrame;
        stats.hizCulledTransparent = _hizCulledTransparentThisFrame;
        // S49: Hi-Z debug counters
        {
            const auto& dbg = _hiZ.debugCounters();
            stats.hizTested = dbg.tested;
            stats.hizSkipNoData = dbg.skip_no_data;
            stats.hizSkipTinyRadius = dbg.skip_tiny_radius;
            stats.hizSkipBehindCamera = dbg.skip_behind_camera;
            stats.hizSkipOffscreen = dbg.skip_offscreen;
            stats.hizSkipTooClose = dbg.skip_too_close;
            stats.hizSkipSkyTile = dbg.skip_sky_tile;
            stats.hizSkipNearTile = dbg.skip_near_tile;
            stats.hizSkipNearDist = dbg.skip_near_dist;
            stats.hizFailThreshold = dbg.fail_threshold;
            stats.hizOccludedRaw = dbg.culled;
        }
        // S49: Hysteresis diagnostics
        stats.hizHistorySize = static_cast<uint32_t>(_occlusionHistory.size());
        {
            uint8_t maxC = 0;
            for (const auto& kv : _occlusionHistory)
                if (kv.second.count > maxC) maxC = kv.second.count;
            stats.hizHistoryMaxCount = maxC;
        }
        stats.usingIndirectDraw = _supportsMultiDrawIndirect;
        const uint64_t frameCount = _frameCount.load(std::memory_order_relaxed);
        stats.frameNumber = frameCount;

        // P8a-1: GPU timing
        stats.gpuTiming = _gpuTiming;

        // P8b-1: Warnings
        _frameWarnings.transformsUsed = _transformCount;
        _frameWarnings.jointsUsed = _jointCount;
        _frameWarnings.lightsUsed = static_cast<uint32_t>(_frameLights.size());
        _frameWarnings.descriptorPoolLow = _resources.isDescriptorPoolNearFull();
        _frameWarnings.descriptorPoolFull = _resources.isDescriptorPoolFull();
        stats.warnings = _frameWarnings;

        // P8a-2: Resource stats
        stats.resources.buffersAllocated = _resources.getBufferCount();
        stats.resources.texturesAllocated = _resources.getTextureCount();
        stats.resources.materialsAllocated = _resources.getMaterialCount();
        stats.resources.descriptorSetsUsed = _resources.getDescriptorSetCount();
        stats.resources.descriptorSetsMax = _resources.getDescriptorSetMax();
        stats.resources.transformSSBOPct = (_transformCount * 100.0f) / static_cast<float>(MAX_TRANSFORMS);
        stats.resources.jointSSBOPct = (_jointCount * 100.0f) / static_cast<float>(MAX_JOINT_MATRICES);
        stats.resources.lightSSBOPct = (_frameLights.size() * 100.0f) / static_cast<float>(MAX_LIGHTS);

        // P10E: CPU timing
        stats.cpuTiming = _cpuTiming;

        _overlay.setFrameStats(stats);
        _overlay.recordFrameTime(stats.frameTimeMs);

#if DIAG_ENABLED
        // Engine FPS log — ground-truth present-to-present FPS
        if (frameCount > 0 && (frameCount % 60) == 0) {
            static FILE* fpsLog = nullptr;
            if (!fpsLog) fpsLog = fopen("engine_fps.log", "a");
            if (fpsLog) {
                fprintf(fpsLog, "[F%llu] %.1ffps %.2fms\n",
                        static_cast<unsigned long long>(frameCount), stats.fps, stats.frameTimeMs);
                fflush(fpsLog);
            }
        }
#endif
    }

    const uint64_t completedFrameCount =
        _frameCount.fetch_add(1, std::memory_order_relaxed) + 1;
    // Directive ③ thread-throughput ledger: sample every process thread once per
    // window (default 600 frames, env opt-out).
    //
    // ⛔ This comment used to end "Runs on the render thread here." IT WAS FALSE at the
    // shipping _engineThreadDepth=2: endFrameBody() is what the ENGINE thread runs, and it
    // is the function [ENGTHR] bodyMs brackets. The census therefore landed on engine-frame
    // and blew the frame's barrier deadline once per 600 frames (+28.45 ms measured).
    // LG1 (2026-08-12) hands the window census to a dedicated `ledger-census` thread; this
    // call is now cheap on every frame including boundaries. Three sibling copies of the
    // same false claim lived in thread_ledger.h and are corrected there.
    ThreadLedger_FrameTick(completedFrameCount);
    parrecCensusTick(completedFrameCount);   // L0: per-worker parrec receipt census
    job_pool_stats_tick(completedFrameCount); // J0(c): [JOBPOOL] on its own PRIME 601-frame period (coprime to 240/60/30 -- rule 6)
    // Hotfix C hang heartbeat. This point is reachable only via a Haskell FFI call
    // (renderer_end_frame), so a frozen counter here IS the freeze signature — see
    // hang_watchdog.h. One relaxed store.
    HangWatchdog_FrameTick(completedFrameCount);
    // TDR-HUNT: same reasoning as the watchdog above — the forensics heartbeat
    // rides the ONE counter that is proven to advance every frame, at BOTH
    // increment sites, so it cannot go silent on a path switch.
    gpufx::heartbeat();
    _totalTime += 0.0f; // Timing now managed by main.cpp
    // S40 Phase 3 RCA: VRAM spot-sample at frame 1000 (post-cold-load checkpoint).
    if (completedFrameCount == 1000) {
        logVRAMSpotSample("START");
    }
    // VRAM trajectory probe (BoxName VRAM-efficiency arc, 2026-06-07): periodic
    // device-VRAM + atlas-occupancy sample, gated behind OPENGIRL_VRAM_TRACK
    // (= sample period in frames; unset/<=0 disables). Diagnostic-only — captures
    // the climb from login (the START sample alone only fires at frame 1000) and
    // the live vertex/index atlas working set (to right-size the fixed reservation).
    {
        static int s_vramTrackEvery = -1;
        if (s_vramTrackEvery == -1) {
            const char* e = og_getenv("OPENGIRL_VRAM_TRACK");
            s_vramTrackEvery = (e && e[0]) ? atoi(e) : 0;
            if (s_vramTrackEvery < 0) s_vramTrackEvery = 0;
        }
        if (s_vramTrackEvery > 0 &&
            (completedFrameCount == 30 || (completedFrameCount % static_cast<uint64_t>(s_vramTrackEvery)) == 0)) {
            logVRAMSpotSample("TICK");
            auto as = _resources.getAtlasUsageStats();
            fprintf(stdout,
                "[VRAM-ATLAS] frame=%llu vtxUsedMB=%.1f vtxCapMB=%.1f "
                "vtxFreeContigMB=%.1f idxUsedMB=%.1f idxCapMB=%.1f\n",
                static_cast<unsigned long long>(completedFrameCount),
                as.vertexUsedBytes / 1048576.0, as.vertexCapacity / 1048576.0,
                as.vertexLargestFreeContiguous / 1048576.0,
                as.indexUsedBytes / 1048576.0, as.indexCapacity / 1048576.0);
            // Texture ImagePool: committed device bytes (blocks x 64MB) vs the
            // Haskell logical liveTexMB ([TEX-REFIT]) attributes the device-vs-logical
            // gap; emptyBlocks = allocated-but-refCount-0 = reclaimable fragmentation.
            fprintf(stdout,
                "[VRAM-TEXPOOL] frame=%llu imgPoolCommittedMB=%.1f blocks=%u emptyBlocks=%u\n",
                static_cast<unsigned long long>(completedFrameCount),
                _resources.getImagePoolUsedMB(),
                _resources.getImagePoolBlockCount(),
                _resources.getImagePoolEmptyBlockCount());
            fflush(stdout);
        }
    }
    if (completedFrameCount == 1 || completedFrameCount % 300 == 0) {
        fprintf(stdout, "[Frame %llu] passes: shadow + gbuffer + lighting%s + bloom + composite\n",
                static_cast<unsigned long long>(completedFrameCount),
                _transparentDrawList.empty() ? "" : " + forward");
    }
    // [NFLIGHT] count-primary readout. clock= is the compiled depth; census histogram is
    // MEASURED unsignaled-fence counts. A depth-3 build must show n3>0; a depth-2 build
    // must show n3==0 and max<=2 (that is the NEGCTL contrast).
    if (completedFrameCount == 1 || completedFrameCount % 300 == 0) {
        char histBuf[128];
        int off = 0;
        for (int f = 0; f <= MAX_FRAMES_IN_FLIGHT && off < (int)sizeof(histBuf) - 24; ++f) {
            off += snprintf(histBuf + off, sizeof(histBuf) - off, " n%d=%llu", f,
                            static_cast<unsigned long long>(_nflightCensus[f]));
        }
        fprintf(stdout, "[NFLIGHT] f=%llu clock=%d ring=%llu max=%llu census:%s\n",
                static_cast<unsigned long long>(completedFrameCount),
                MAX_FRAMES_IN_FLIGHT,
                static_cast<unsigned long long>(kDeferredDestroyRing),
                static_cast<unsigned long long>(_nflightMaxSeen),
                histBuf);
        fflush(stdout);
    }

    if (_engineThreadDepth != 2)
        _currentFrame = (_currentFrame + 1) % MAX_FRAMES_IN_FLIGHT;
    _framePrepared = false;

    // ── ★ FB1S M-1 (2026-08-13) — the skinned draw build, one frame ahead. ──────────────
    // Placed HERE, at the very tail of the body, deliberately:
    //   * after vkQueuePresentKHR, so it adds ZERO latency to acquire/submit/present. This
    //     box is GPU-bound (the GPU fills 77-90% of the frame, gpuBubbleMs is negative), so
    //     anything inserted ahead of the submit would delay GPU start ~1:1 into frame time.
    //   * after the _cpuTiming block closes, so it cannot pollute cmdRecordMs -- which B3
    //     tiled to residual 0.0000 and which a later rung will read.
    // It is inert unless depth==2 (at depth 0/1 the body runs inline on the caller: the
    // pipeline buys nothing and inherits all of its staleness -- D1 section 4.5's rule).
    // The contract, the frame ledger and the divergence bound live in draw_builder.cpp
    // above engine_skin_input_begin; read that before changing anything here.
    if (_engineThreadDepth == 2) {
        // [FB1S-OVL] PIN_SEQ(bodyBuildWindow): the frame part is complete (present returned, the
        // _cpuTiming block is closed). Overlap arm: open the gate and join the strand, so PASS-C
        // and the build's tail run now, in today's order. Serial arm: the unchanged tick.
        // [F4] PIN_ENGINE: the frame part's ms is the engine-frame WALL from the kick to this release, on one
        // steady_clock: everything the strand's front half ran beside (SSBO writes, record, submit, present).
        // It replaces ssboUpdateMs + cmdRecordMs, a sum of two brackets that is not that wall.
        if (ovlBody.kicked)
            ovlBody.join(std::chrono::duration<double, std::milli>(
                std::chrono::steady_clock::now() - ovlBody.kickTp).count());
        else
            _engBodyBuildMs = static_cast<float>(engine_skinned_body_build_tick());
    }
}

// ======================================================================
// P11 Step 5: Split frame — record scene, defer submit for UI pass
// ======================================================================

// ======================================================================
// [ENGTHR] engine-owned frame thread (Inc-1 Step 4: caller-affine ImGui + same-frame join)
// ======================================================================

// [BODYVIEW] 2026-11-01: the current thread's user + kernel time, 100 ns units. Tick-quantized
// by the OS (~15.6 ms), so a single body's delta is 0 or a tick multiple: read it summed.
static uint64_t bodyViewThreadCpu100ns() {
    FILETIME c, e, k, u;
    if (!GetThreadTimes(GetCurrentThread(), &c, &e, &k, &u)) return 0;
    return ((static_cast<uint64_t>(k.dwHighDateTime) << 32) | k.dwLowDateTime)
         + ((static_cast<uint64_t>(u.dwHighDateTime) << 32) | u.dwLowDateTime);
}

static uint64_t bodyViewNs(std::chrono::steady_clock::duration d) {
    const auto ns = std::chrono::duration_cast<std::chrono::nanoseconds>(d).count();
    return ns > 0 ? static_cast<uint64_t>(ns) : 0;
}

void VulkanEngine::engineThreadLoop() {
    g_isEngineFrameThread = true;
    ThreadLedger_RegisterThisThread("engine-frame");
    for (;;) {
        uint32_t jobIndex = 0;
        bool kickFresh = false;
        std::chrono::steady_clock::time_point kickTp{};
        {
            std::unique_lock<std::mutex> lk(_engineThreadMx);
            _engineThreadCv.wait(lk, [this] {
                return _engineJobState == EngJob::Kicked || _engineJobState == EngJob::Quit;
            });
            if (_engineJobState == EngJob::Quit) return;
            jobIndex = _engKickedJobIndex;
            // [BODYVIEW] the kick stamp, copied under the lock that published it. Only
            // engineThreadKick (depth 2) sets the flag, so wakeMs is 0 at depth 0/1.
            kickFresh = _engBvKickFresh;
            kickTp = _engKickTp;
            _engBvKickFresh = false;
            _engineJobState = EngJob::Running;
        }
        EngineFrameJob& job = _engineFrameJobs[jobIndex];
        const auto t0 = std::chrono::steady_clock::now();
        // [BODYVIEW] PIN_ENGINE stamps on engine-frame, inside the bodyMs bracket.
        const uint64_t bvCyc0 = ThreadLedger_ThreadCycles();
        const uint64_t bvCpu0 = bodyViewThreadCpu100ns();
        // [ENGTHR-ORACLE] one body per kick + monotonic frame stamp.
        if (_engLastBodyFrame != ~0ull && job.frameStamp <= _engLastBodyFrame) _engSeqMism++;
        _engLastBodyFrame = job.frameStamp;
        runFrameJob(job);
        if (_engNegctl && (job.frameStamp % 240) == 119) {
            job.completionToken ^= 1ull;
            _engNegctlHits++;
        }
        const uint64_t bvCpu1 = bodyViewThreadCpu100ns();
        const uint64_t bvCyc1 = ThreadLedger_ThreadCycles();
        const auto tEnd = std::chrono::steady_clock::now();
        _engJobMs = std::chrono::duration<float, std::milli>(tEnd - t0).count();
        {
            std::lock_guard<std::mutex> lk(_engineThreadMx);
            // [BODYVIEW] published with Done; the join folds it into the sums.
            _engBvLast.wallNs = bodyViewNs(tEnd - t0);
            _engBvLast.buildNs = _engBodyBuildMs > 0.0f
                ? static_cast<uint64_t>(std::llround(static_cast<double>(_engBodyBuildMs) * 1.0e6)) : 0;
            _engBvLast.wakeNs = kickFresh ? bodyViewNs(t0 - kickTp) : 0;
            // [FB1S-OVL] PIN_ENGINE: + the engine-build strand's share, so bodyCpuMs / bodyMcyc stay
            // "CPU spent for this body". With the overlap on, cpu / wall can exceed 1.
            _engBvLast.cycles = (bvCyc1 >= bvCyc0 ? bvCyc1 - bvCyc0 : 0) + g_ebsJobCycles;
            _engBvLast.cpu100ns = (bvCpu1 >= bvCpu0 ? bvCpu1 - bvCpu0 : 0) + g_ebsJobCpu100ns;
            g_ebsJobCycles = 0; g_ebsJobCpu100ns = 0;
            _engBodyEndTp = tEnd;
            _engineJobState = EngJob::Done;
        }
        _engineThreadCv.notify_all();
    }
}

// [BODYVIEW] 2026-11-01: fold the joined body's stamps into the per-row sums. Called by
// both join sites with _engineThreadMx held and the job state == Done. doneWakeNs is the
// caller's wake after the body's end; only engineThreadHandoff (depth 2) passes a nonzero
// one, the same sites joinWaitMs sums, so doneWakeMs <= joinWaitMs row for row.
void VulkanEngine::bodyViewFoldLocked(uint64_t doneWakeNs) {
    _engBvBodyNs.fetch_add(_engBvLast.wallNs, std::memory_order_relaxed);
    _engBvBuildNs.fetch_add(_engBvLast.buildNs, std::memory_order_relaxed);
    _engBvWakeNs.fetch_add(_engBvLast.wakeNs, std::memory_order_relaxed);
    _engBvDoneWakeNs.fetch_add(doneWakeNs, std::memory_order_relaxed);
    _engBvCycles.fetch_add(_engBvLast.cycles, std::memory_order_relaxed);
    _engBvCpu100ns.fetch_add(_engBvLast.cpu100ns, std::memory_order_relaxed);
    _engBvLast = EngBodyView{};
}

void VulkanEngine::engineThreadKickAndJoin() {
    {
        std::lock_guard<std::mutex> lk(_engineThreadMx);
        // [ENGTHR-ORACLE] join-before-kick: a prior job still not Done/Idle here is
        // a sequence break (can only happen if a join was skipped — the NEGCTL arm).
        if (_engineJobState != EngJob::Reserved) _engSeqMism++;
        _engineJobState = EngJob::Kicked;
        _engJobsKicked++;
    }
    _engineThreadCv.notify_all();
    {
        std::unique_lock<std::mutex> lk(_engineThreadMx);
        _engineThreadCv.wait(lk, [this] { return _engineJobState == EngJob::Done; });
        bodyViewFoldLocked(0);   // [BODYVIEW] depth 1: no joinWaitMs here, so no doneWake
        _engineJobState = EngJob::Free;
        _engJobsJoined++;
    }
    EngineFrameJob& completed = _engineFrameJobs[_engKickedJobIndex];
    if (completed.completionToken != _engExpectedCompletionToken) {
        _engSeqMism++;
        fprintf(stdout, "[ENGTHR-ORACLE] frame=%llu completion token mismatch expected=%llu got=%llu%s\n",
                static_cast<unsigned long long>(completed.frameStamp),
                static_cast<unsigned long long>(_engExpectedCompletionToken),
                static_cast<unsigned long long>(completed.completionToken),
                _engNegctl ? " [NEGCTL armed]" : "");
    }
    // [TELPHASE R5b] site 74, P=120 (was residue 0).
    if (telphase::due(120, 74, _frameCount.load(std::memory_order_relaxed))) {
        fprintf(stdout, "[ENGTHR] frame=%llu on=1 depth=1 callerEndMs=%.2f snapshotMs=%.2f bodyMs=%.2f kicked=%llu joined=%llu seqMism=%u negctlHits=%u copyMism=%u copyChecks=%u copyMod=120 copyNegctlHits=%u\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                _engCallerEndMs, _engSnapshotMs, _engJobMs,
                static_cast<unsigned long long>(_engJobsKicked),
                static_cast<unsigned long long>(_engJobsJoined),
                _engSeqMism, _engNegctlHits,
                _engCopysetMism, _engCopysetChecks, _engCopysetNegctlHits);
        fflush(stdout);
    }
}

void VulkanEngine::engineThreadKick() {
    {
        std::lock_guard<std::mutex> lk(_engineThreadMx);
        if (_engineJobState != EngJob::Reserved) {
            _engSeqMism++;
            fprintf(stderr, "[ENGTHR] depth=2 publish rejected: job state=%u\n",
                    static_cast<unsigned>(_engineJobState));
            return;
        }
        _engineJobState = EngJob::Kicked;
        _engJobsKicked++;
        // D1 I-2: origin of the overlap window. Everything the caller does from here
        // until its first barrier is time the body gets for free.
        _engKickTp = std::chrono::steady_clock::now();
        _engKickTpValid = true;
        _engBvKickFresh = true;   // [BODYVIEW] this job's wakeMs origin
    }
    _engineThreadCv.notify_all();
}

void VulkanEngine::engineThreadHandoff(const char* site) {
    // [ENGTHR-WAIT] 2026-12-13: declared BEFORE handoffLock, so its destructor runs
    // after handoffLock is released. Its span starts before the _engineHandoffMx
    // acquire (lock + wait); the JOINWAIT span (t0 below) is unchanged. Early
    // returns end the span at the destructor. Clock reads only; prints above the
    // threshold (engthr_wait.h). A local class has the member function's access.
    struct EngthrHandoffNote {
        VulkanEngine* eng;
        const char* site;
        std::chrono::steady_clock::time_point tLock;
        std::chrono::steady_clock::time_point tEnd{};
        bool ended = false;
        EngthrHandoffNote(VulkanEngine* e, const char* s)
            : eng(e), site(s), tLock(std::chrono::steady_clock::now()) {}
        ~EngthrHandoffNote() {
            const auto end = ended ? tEnd : std::chrono::steady_clock::now();
            engthrWaitNote("handoff", site,
                           std::chrono::duration<double, std::milli>(end - tLock).count(),
                           static_cast<long long>(eng->_frameCount.load(std::memory_order_relaxed)),
                           end);
        }
    } engthrWaitHandoff(this, site);
    // Free is not observable until frame ownership and recovery are fully processed.
    std::lock_guard<std::mutex> handoffLock(_engineHandoffMx);
    EngineFrameJob* completed = nullptr;
    const auto t0 = std::chrono::steady_clock::now();
    {
        std::unique_lock<std::mutex> lk(_engineThreadMx);
        if (_engineJobState == EngJob::Free) {
            return;
        }
        // [BODYVIEW] did this join actually wait? (state seen under the lock, before the wait)
        const bool bvWaited = _engineJobState != EngJob::Done;
        _engineThreadCv.wait(lk, [this] {
            return _engineJobState == EngJob::Done || _engineJobState == EngJob::Free;
        });
        if (_engineJobState == EngJob::Free) return;
        completed = &_engineFrameJobs[_engKickedJobIndex];
        _engJobsJoined++;
        // [BODYVIEW] PIN_RENDER side: body end -> this thread back from the wait (lock +
        // notify + OS wake), on joins that waited; 0 otherwise.
        bodyViewFoldLocked(bvWaited
            ? bodyViewNs(std::chrono::steady_clock::now() - _engBodyEndTp) : 0);
    }
    const auto handoffWait = std::chrono::steady_clock::now() - t0;
    engthrWaitHandoff.tEnd = t0 + handoffWait;   // [ENGTHR-WAIT] the wait's end
    engthrWaitHandoff.ended = true;
    _engHandoffWaitMs = std::chrono::duration<float, std::milli>(handoffWait).count();
    // [JOINWAIT] 2026-10-30: the SAME span, summed over every join of the frame (first
    // caller barrier or prepareFrame, whichever joined) and drained once per perf row by
    // takeJoinWaitMs(). See the getter for why this is not _engBarrierWaitMs.
    _engJoinWaitNs.fetch_add(static_cast<uint64_t>(
        std::chrono::duration_cast<std::chrono::nanoseconds>(handoffWait).count()),
        std::memory_order_relaxed);
    if (completed->completionToken != _engExpectedCompletionToken) {
        _engSeqMism++;
        fprintf(stdout, "[ENGTHR-ORACLE] frame=%llu completion token mismatch expected=%llu got=%llu%s\n",
                static_cast<unsigned long long>(completed->frameStamp),
                static_cast<unsigned long long>(_engExpectedCompletionToken),
                static_cast<unsigned long long>(completed->completionToken),
                _engNegctl ? " [NEGCTL armed]" : "");
        fprintf(stdout, "[ENGTHR-NEGCTL] frame=%llu ordinary comparator FIRED\n",
                static_cast<unsigned long long>(completed->frameStamp));
    }
    if (completed->advanceFrame)
        _currentFrame = (_currentFrame + 1) % MAX_FRAMES_IN_FLIGHT;
    _framePrepared = false;

    using Status = EngineFrameJob::Status;
    switch (completed->status) {
    case Status::Success:
        if (_deviceLost) {
            fprintf(stderr, "[DEVICE-LOST] present OK - device recovered; policy disarmed\n");
            _deviceLost = false;
        }
        break;
    case Status::AcquireOutOfDate:
    case Status::PresentOutOfDate: {
        // SUBOPTIMAL also lands here; only a true OUT_OF_DATE forces a rebuild.
        if (completed->result == VK_ERROR_OUT_OF_DATE_KHR)
            noteSwapchainOutOfDate(completed->status == Status::AcquireOutOfDate ? "depth2-acquire" : "depth2-present");
        _framebufferResized = true;
        // Acquisition cannot advance the successful-frame clock while out of
        // date. Waiting for its resize cooldown would freeze a dragged window.
        _resizeCooldownUntilFrame = 0;
        VkSurfaceCapabilitiesKHR caps = {};
        if (vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx.physicalDevice, _ctx.surface, &caps) == VK_SUCCESS &&
            caps.currentExtent.width > 0 && caps.currentExtent.height > 0) {
            _pendingWidth = caps.currentExtent.width;
            _pendingHeight = caps.currentExtent.height;
        }
        break;
    }
    case Status::AcquireSurfaceLost:
    case Status::PresentSurfaceLost:
        _surfaceLost = true;
        break;
    case Status::AcquireDeviceLost:
    case Status::SubmitDeviceLost:
    case Status::PresentDeviceLost:
        noteDeviceLost("depth=2 frame job report");
        _surfaceLost = true;
        break;
    case Status::RecordError:
    case Status::SubmitError:
    case Status::PresentError:
        fprintf(stderr, "[ENGTHR] failed frame requires sync/swapchain recovery status=%u slot=%u\n",
                static_cast<unsigned>(completed->status), completed->frameSlot);
        recreateFrameSync(completed->frameSlot);
        _swapchainRecoveryPending = true;
        break;
    case Status::AcquireError:
        recreateFrameSync(completed->frameSlot);
        _swapchainRecoveryPending = true;
        break;
    default:
        fprintf(stderr, "[ENGTHR] depth=2 frame=%llu failed status=%u VkResult=%d submitted=%d\n",
                static_cast<unsigned long long>(completed->frameStamp),
                static_cast<unsigned>(completed->status), static_cast<int>(completed->result),
                completed->submitted ? 1 : 0);
        recreateFrameSync(completed->frameSlot);
        _swapchainRecoveryPending = true;
        break;
    }
    // [TELPHASE R5b] site 75, P=120 (was residue 0). Mutually exclusive with the depth=1
    // path above (compiled frames-in-flight depth), so a distinct id is free either way.
    if (telphase::due(120, 75, _frameCount.load(std::memory_order_relaxed))) {
        fprintf(stdout, "[ENGTHR] frame=%llu on=1 depth=2 callerEndMs=%.2f snapshotMs=%.2f imguiCloneMs=%.2f bodyMs=%.2f bodyBuildMs=%.2f handoffWaitMs=%.2f kicked=%llu completed=%llu seqMism=%u copyMism=%u copyChecks=%u copyMod=120 negctlHits=%u copyNegctlHits=%u payloadChecks=%u\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)), _engCallerEndMs, _engSnapshotMs,
                _engImguiCloneMs, _engJobMs, _engBodyBuildMs, _engHandoffWaitMs, static_cast<unsigned long long>(_engJobsKicked),
                static_cast<unsigned long long>(_engJobsJoined), _engSeqMism, _engCopysetMism,
                _engCopysetChecks, _engNegctlHits, _engCopysetNegctlHits, _engPinnedPayloadChecks);
        // FB1S counters ride the SAME cadence and the SAME frames as [ENGTHR] -- deliberately
        // no new sampling phase, so nothing can collide with an existing periodic oracle
        // (campaign law 14, and the predecessor's parity trap).
        engine_skinned_body_print_stats(
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
        // jmUniq/ibUniq/ibBytes = STILL DEEP-COPIED this frame (MATREUSE ON => ~0 by
        // design). jmRef/ibRef/ibRefBytes = REFERENCED by the draws — the pre-change
        // copy volume — sampled on frame refF (frameStamp%120==59), NOT this frame.
        // See the one-shot [ENGTHR-SNAPSHOT] LEGEND line at init.
        fprintf(stdout, "[ENGTHR-SNAPSHOT] sceneMs=%.2f sourceHashMs=%.2f transferMs=%.2f matricesMs=%.2f jobHashMs=%.2f copySampled=%d jmUniq=%u ibUniq=%u ibBytes=%llu jmRef=%u ibRef=%u ibRefBytes=%llu refF=%llu jcMism=%u ibImmutChecks=%u ibImmutMism=%u\n",
                _engSnapshotSceneMs, _engSnapshotSourceHashMs, _engSnapshotTransferMs,
                _engSnapshotMatricesMs, _engSnapshotJobHashMs,
                _engSnapshotCopysetSampled ? 1 : 0,
                _engSnapshotJmUniq, _engSnapshotIbUniq,
                static_cast<unsigned long long>(_engSnapshotIbBytes),
                _engSnapshotJmRef, _engSnapshotIbRef,
                static_cast<unsigned long long>(_engSnapshotIbRefBytes),
                static_cast<unsigned long long>(_engSnapshotRefFrame),
                _engSnapJcMismN, _invBindImmutChecks, _invBindImmutMism);
        fflush(stdout);
    }
    {
        std::lock_guard<std::mutex> lk(_engineThreadMx);
        _engineJobState = EngJob::Free;
    }
    _engineThreadCv.notify_all();
}

void VulkanEngine::engineThreadStart() {
    if (_engineThread.joinable()) return;
    // [F2] The overlap runs only at depth 2 (the kick tests _engineThreadDepth == 2), and the flag has no depth
    // term: the strand and the arm tag both take it here, so a depth-1 run starts no strand and tags ovl=0.
    const int ovlArm = (_engineThreadDepth == 2 && engine_skinned_body_ovl_enabled()) ? 1 : 0;
    if (ovlArm) engBuildStrandStart();   // [F8] before the engine-frame thread: a strand that cannot start fails here
    // [F5] The arm tag for this run's [BODYVIEW] perf columns (see the doc at takeBodyView). The arm is fixed for
    // the process, so one line tags every row. Printed once.
    static bool bvTagged = false;
    if (!bvTagged) {
        bvTagged = true;
        fprintf(stdout, "[BODYVIEW] ovl=%d\n", ovlArm);
        fflush(stdout);
    }
    _engineJobState = EngJob::Free;
    _engineThread = std::thread([this] { engineThreadLoop(); });
}

void VulkanEngine::engineThreadStop() {
    if (!_engineThread.joinable()) return;
    {
        // A kicked-but-unjoined job (NEGCTL arm) must finish before Quit.
        std::unique_lock<std::mutex> lk(_engineThreadMx);
        _engineThreadCv.wait(lk, [this] {
            return _engineJobState == EngJob::Free || _engineJobState == EngJob::Done;
        });
        _engineJobState = EngJob::Quit;
    }
    _engineThreadCv.notify_all();
    _engineThread.join();
    engBuildStrandStop();   // [FB1S-OVL] no body can run now, so the strand is idle: quit + join it
}

void VulkanEngine::recordScene() {
    if (_engineThreadDepth == 2) {
        static bool warned = false;
        engineThreadHandoff("recordScene");
        if (!warned) {
            fprintf(stderr, "[ENGTHR] recordScene/submitAndPresent forces depth=1 (split path is not overlap-safe)\n");
            warned = true;
        }
        auto& b = _callerFrameInputs;
        _frameCamera = b.frameCamera; _cameraSet = b.cameraSet; _frameEnv = b.frameEnv;
        _frameSky = b.frameSky; _frameWater = b.frameWater; _hudCamera = b.hudCamera;
        _hudCameraSet = b.hudCameraSet; _hudReuseRequested = b.hudReuseRequested;
        _skipOverlay = b.skipOverlay; _renderGraph.setReuseScene(b.reuseScene);
        _postProcess.setHoverHash(b.hoverHash, b.hoverEnable);
        _frameLights.swap(b.frameLights); _opaqueDrawList.swap(b.opaqueDrawList);
        _transparentDrawList.swap(b.transparentDrawList);
        _skinnedOpaqueDrawList.swap(b.skinnedOpaqueDrawList);
        _skinnedTransparentDrawList.swap(b.skinnedTransparentDrawList);
        _opaqueDrawHashes.swap(b.opaqueDrawHashes); _transparentDrawHashes.swap(b.transparentDrawHashes);
        _skinnedOpaqueDrawHashes.swap(b.skinnedOpaqueDrawHashes);
        _skinnedTransparentDrawHashes.swap(b.skinnedTransparentDrawHashes);
        _terrainDrawList.swap(b.terrainDrawList); _waterDrawList.swap(b.waterDrawList);
        _hudDrawList.swap(b.hudDrawList);
        // Swap (not copy) the owned gather vectors — after this one-way 2->1
        // demotion the caller-inputs map is never read again, so a copy would
        // strand a dead duplicate of every ~10KB/avatar vector until teardown.
        _palGatherSrc.swap(b.palGatherSrc); b.palGatherSrc.clear();
        _palHeapWrittenThisFrame.swap(b.palHeapWritten); _s2gFedPalettes.swap(b.s2gFedPalettes);
        _engineThreadDepth = 1;
    }
    _sceneRecorded = false;
    _deferSubmit = true;
    endFrame();  // reuses endFrame logic, stops at the defer checkpoint
    _deferSubmit = false;
}

void VulkanEngine::submitAndPresent() {
    if (!_sceneRecorded) return;
    _sceneRecorded = false;

    // P12c: UIRenderer::beginFrame() moved to VulkanEngine::beginFrame() so that
    // the draw list is cleared BEFORE the bridge capture window, not after.
    // Previously it was here, which erased all bridge-captured UI draws before
    // recordCommands() could read them — making LLUI invisible through Vulkan.

    VkCommandBuffer cmd = _commandBuffers[_currentFrame];
    LARGE_INTEGER cpuEnd;

    // --- P12e-perf: Record deferred font texture copies into scene command buffer ---
    // This eliminates the 1-11 second vkWaitForFences stalls from separate GPU submissions.
    // Font texture image transitions + copies execute here, BEFORE the UI render pass that uses them.
    if (_resources.hasPendingFontCopies()) {
        _resources.recordPendingFontCopies(cmd, _currentFrame);
    }

    // --- P11 Step 5: Record UI render pass (after ImGui, before present barrier) ---
    // Always begin/end the pass — recordCommands is a no-op if no draws were recorded.
    LARGE_INTEGER qpcBeforeUI, qpcAfterUI;
    QueryPerformanceCounter(&qpcBeforeUI);
    {
        VkRenderPassBeginInfo rpInfo = {};
        rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
        rpInfo.renderPass = _overlay.renderPass();  // reuses LOAD_OP_LOAD pass
        rpInfo.framebuffer = _overlay.framebuffer(_acquiredImageIndex);
        rpInfo.renderArea.offset = {0, 0};
        rpInfo.renderArea.extent = _swapchain.presentExtent();
        // No clear values — LOAD_OP_LOAD preserves composite + ImGui output

        gpufx::setCheckpoint(cmd, "imguiOverlay [begin]");
        gqMark(cmd, _currentFrame, gpufx::kGqImgui, false, "imguiOverlay");
        JR_vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);
        _uiRenderer.recordCommands(cmd, _swapchain.presentExtent().width,
                                    _swapchain.presentExtent().height);
        JR_vkCmdEndRenderPass(cmd);
        gqMark(cmd, _currentFrame, gpufx::kGqImgui, true, "imguiOverlay");
        gpufx::setCheckpoint(cmd, "imguiOverlay [end]");
    }
    QueryPerformanceCounter(&qpcAfterUI);


#ifdef JOINT_NATIVE_RECORDER
    JR_HOOK(jr::captureRecord(cmd,_ctx.device,_swapchain.images()[_acquiredImageIndex],_swapchain.format(),_swapchain.presentExtent(),
        _swapchain.depthImage(),_ctx.depthFormat,_swapchain.renderExtent(),
        _shadow.shadowImage(),_shadow.depthFormat(),{ShadowSystem::mapSize(),ShadowSystem::mapSize()},
        _oracleDepthCamera.viewMatrix,_oracleDepthCamera.projMatrix,_jointShadowUBO,_acquiredImageIndex,_jointImageGeneration));
#endif
    // Transition swapchain to present layout
    {
        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.oldLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
        barrier.newLayout = VK_IMAGE_LAYOUT_PRESENT_SRC_KHR;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.image = _swapchain.images()[_acquiredImageIndex];
        barrier.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        barrier.subresourceRange.levelCount = 1;
        barrier.subresourceRange.layerCount = 1;
        barrier.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        barrier.dstAccessMask = 0;

        vkCmdPipelineBarrier(cmd,
                             VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                             VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,
                             0, 0, nullptr, 0, nullptr, 1, &barrier);
    }

    // BLINK-CATCHER (P11S5 path -- the shipping _engineThreadDepth=2 route). Same hook as
    // the P10E site above; both present paths are covered so the ring never silently
    // stops depending on which route a build takes.
    // PIN_RENDER. Design: _BLINKCATCHER_DESIGN_2026-08-17.md
    if (blink::Enabled()) {
        blink::FrameHook bh;
        bh.device         = _ctx.device;
        bh.physicalDevice = _ctx.physicalDevice;
        bh.cmd            = cmd;
        bh.srcImage       = _swapchain.images()[_acquiredImageIndex];
        bh.srcFormat      = _swapchain.format();
        bh.srcExtent      = _swapchain.presentExtent();
        bh.slot           = (uint32_t)_currentFrame;
        bh.engineFrame    = _frameCount.load(std::memory_order_relaxed);
        blink::RecordFrame(bh);
    }

    // P8a-1: Frame-end timestamp
    if (_ctx.timestampsSupported && _timestampPools[_currentFrame] != VK_NULL_HANDLE) {
        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT,
                            _timestampPools[_currentFrame], 13); // frame end
    }

    {
        VkResult endResult = vkEndCommandBuffer(cmd);
        if (endResult != VK_SUCCESS) {
            fprintf(stderr, "P11S5: vkEndCommandBuffer failed (%d) at frame %llu — skipping\n",
                    (int)endResult, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
            recreateFrameSync(_currentFrame);
            _swapchainRecoveryPending = true;
            return;
        }
    }

    VkPipelineStageFlags waitStage = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    VkSubmitInfo submitInfo = {};
    submitInfo.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
    submitInfo.waitSemaphoreCount = 1;
    submitInfo.pWaitSemaphores = &_imageAvailableSemaphores[_currentFrame];
    submitInfo.pWaitDstStageMask = &waitStage;
    submitInfo.commandBufferCount = 1;
    submitInfo.pCommandBuffers = &cmd;
    submitInfo.signalSemaphoreCount = 1;
    if (_renderFinishedPerImage.size() != _swapchain.images().size()) ensureRenderFinishedPerImage();
    submitInfo.pSignalSemaphores = &_renderFinishedPerImage[_acquiredImageIndex];

    vkResetFences(_ctx.device, 1, &_inFlightFences[_currentFrame]);

    LARGE_INTEGER qpcBeforeSubmit, qpcAfterSubmit;
    QueryPerformanceCounter(&qpcBeforeSubmit);
    {
        ++_frameSubmitsThisFrame;   // V1-f: engine-thread frame submit (same census)
        VkResult submitResult = _ctx.withQueue([&] {
#ifdef JOINT_NATIVE_RECORDER
            return jr::submit(_ctx.graphicsQueue,1,&submitInfo,_inFlightFences[_currentFrame],2,_currentFrame,_acquiredImageIndex);
#else
            return vkQueueSubmit(_ctx.graphicsQueue, 1, &submitInfo, _inFlightFences[_currentFrame]);
#endif
        });
        if (submitResult == VK_SUCCESS) uafNoteSubmitted();
        _shadowTickets.submit(_currentFrame,submitResult==VK_SUCCESS);
        if (submitResult != VK_SUCCESS) {
            _shadowMapValid=false; _farShadowMapValid=false;
            fprintf(stderr, "P11S5: vkQueueSubmit failed (%d) at frame %llu — recovering\n",
                    (int)submitResult, static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
            if (submitResult == VK_ERROR_DEVICE_LOST) {
                noteDeviceLost("frame vkQueueSubmit (P11S5)");
            }
            VkSubmitInfo recoverySubmit = {};
            recoverySubmit.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
            recoverySubmit.waitSemaphoreCount = 1;
            recoverySubmit.pWaitSemaphores = &_imageAvailableSemaphores[_currentFrame];
            recoverySubmit.pWaitDstStageMask = &waitStage;
            ++_frameSubmitsThisFrame;   // V1-f: the recovery submit is a submit too
            VkResult recoveryResult = _ctx.withQueue([&] {
#ifdef JOINT_NATIVE_RECORDER
                return jr::submit(_ctx.graphicsQueue,1,&recoverySubmit,_inFlightFences[_currentFrame],3,_currentFrame,0);
#else
                return vkQueueSubmit(_ctx.graphicsQueue, 1, &recoverySubmit,
                                     _inFlightFences[_currentFrame]);
#endif
            });
            if (recoveryResult != VK_SUCCESS) {
                fprintf(stderr, "P11S5: recovery submit failed (%d)\n", (int)recoveryResult);
                recreateFrameSync(_currentFrame);
            }
            _swapchainRecoveryPending = true;
            return;
        }
    }
    QueryPerformanceCounter(&qpcAfterSubmit);
    // [SUBMITLAT] submit site 2 of 2 (submitAndPresent). THIS is the one taken at the
    // shipping _engineThreadDepth = 2 / _deferSubmit path -- patching only endFrameBody
    // would leave the instrument reading zero in every leg that matters.
    captureSubmitStamp(qpcAfterSubmit);

    // Warm-tier async rework: the per-frame submit SUCCEEDED (failure paths returned
    // above), so the tier copies recorded into this command buffer are now in flight.
    // Clear them (Phase 2 done) and COMMIT the staged finalize records — stamp them
    // onto the FIF clock so they apply once the fence passes.
    _resources.onTierCopiesSubmitted();
    // [ATLAS-ASYNC-STAGING W2] submit succeeded — the async staging->atlas copies
    // recorded into this command buffer now ride this slot's fence. Move their staging
    // buffers into the release ring (freed at the next prepareFrame for this slot).
    _resources.onAtlasStagingCopiesSubmitted(_currentFrame);
    mesh_cache_commit_tier_finalize_impl();
    runDecimPixelProbe(_acquiredImageIndex);   /* [DECIM-PROBE] the engine-thread present path too */

    LARGE_INTEGER qpcBeforePresent, qpcAfterPresent;
    QueryPerformanceCounter(&qpcBeforePresent);
    VkPresentInfoKHR presentInfo = {};
    presentInfo.sType = VK_STRUCTURE_TYPE_PRESENT_INFO_KHR;
    presentInfo.waitSemaphoreCount = 1;
    presentInfo.pWaitSemaphores = &_renderFinishedPerImage[_acquiredImageIndex];
    presentInfo.swapchainCount = 1;
    VkSwapchainKHR sc = _swapchain.swapchain();
    presentInfo.pSwapchains = &sc;
    presentInfo.pImageIndices = &_acquiredImageIndex;
    uint32_t attributionPresent = 0;
    VkResult presentResult = _ctx.withQueue([&] {
        attributionPresent = rdocMaybeCapture();
        return vkQueuePresentKHR(_ctx.graphicsQueue, &presentInfo);
    });
    QueryPerformanceCounter(&qpcAfterPresent);
    if (attributionPresent != 0) {
        if (presentResult == VK_SUCCESS) captureObjectAttribution(attributionPresent);
        else fprintf(stderr, "[OBJID] trigger=1 readback=0 reason=present-failed present=%u vk=%d\n",
                     attributionPresent, static_cast<int>(presentResult));
    }
    if (presentResult == VK_SUCCESS) { gbufCaptureAtFrameTick(*this); r71FramePace(this->engineFrameCount()); }

    if (presentResult == VK_ERROR_OUT_OF_DATE_KHR || presentResult == VK_SUBOPTIMAL_KHR) {
        if (presentResult == VK_ERROR_OUT_OF_DATE_KHR) noteSwapchainOutOfDate("depth1-present-p11s5");
        _framebufferResized = true;
        VkSurfaceCapabilitiesKHR freshCaps = {};
        vkGetPhysicalDeviceSurfaceCapabilitiesKHR(_ctx.physicalDevice, _ctx.surface, &freshCaps);
        if (freshCaps.currentExtent.width > 0 && freshCaps.currentExtent.height > 0) {
            _pendingWidth = freshCaps.currentExtent.width;
            _pendingHeight = freshCaps.currentExtent.height;
        } else {
            RECT rc;
            if (GetClientRect(static_cast<HWND>(_windowHandle), &rc)) {
                _pendingWidth = static_cast<uint32_t>(rc.right - rc.left);
                _pendingHeight = static_cast<uint32_t>(rc.bottom - rc.top);
            }
        }
    } else if (presentResult == VK_ERROR_SURFACE_LOST_KHR || presentResult == VK_ERROR_DEVICE_LOST) {
        fprintf(stderr, "KVM recovery: present returned %d — rebuilding surface\n", (int)presentResult);
        if (presentResult == VK_ERROR_DEVICE_LOST) noteDeviceLost("vkQueuePresentKHR (P11S5)");
        _surfaceLost = true;
    } else if (presentResult != VK_SUCCESS) {
        fprintf(stderr, "P11S5: generic present failure (%d) requires sync/swapchain recovery\n",
                (int)presentResult);
        recreateFrameSync(_currentFrame);
        _swapchainRecoveryPending = true;
    } else if (presentResult == VK_SUCCESS && _deviceLost) {
        // A completed present proves the device is alive — KVM-transient -4; disarm.
        fprintf(stderr, "[DEVICE-LOST] present OK — device recovered (transient); policy disarmed\n");
        fflush(stderr);
        _deviceLost = false;
    }

    // P10E: End CPU timing
    QueryPerformanceCounter(&cpuEnd);
    {
        float toMs = 1000.0f / static_cast<float>(_cpuFreqSaved.QuadPart);
        _cpuTiming.fenceWaitMs   = _fenceWaitMsSaved;  // C1 fix: real vkWaitForFences span (prepareFrame)
        _cpuTiming.ssboUpdateMs  = static_cast<float>(_cpuAfterSSBOSaved.QuadPart - _cpuAfterFenceSaved.QuadPart) * toMs;
        _cpuTiming.cmdRecordMs   = static_cast<float>(cpuEnd.QuadPart - _cpuAfterSSBOSaved.QuadPart) * toMs;
        _cpuTiming.totalEngineMs = static_cast<float>(cpuEnd.QuadPart - _cpuStartSaved.QuadPart) * toMs;
        _cpuTiming.shimBeginMs   = _viewerCpuTiming.shimBeginMs;
        _cpuTiming.shimSubmitMs  = _viewerCpuTiming.shimSubmitMs;
        _cpuTiming.shimEndMs     = _viewerCpuTiming.shimEndMs;
        _cpuTiming.viewerLoopMs  = _viewerCpuTiming.viewerLoopMs;
        _cpuTiming.wallClockMs   = _viewerCpuTiming.wallClockMs;
        // P12e-mt: Multi-threaded command recording timing
        _cpuTiming.mtCmdRecordSerialMs   = _mtCmdRecordSerialMs;
        _cpuTiming.mtCmdRecordParallelMs = _mtCmdRecordParallelMs;
        _cpuTiming.mtEnabled             = _mtCommandRecording;
        // P12e-perf: Sub-breakdown of cmdRecordMs
        _cpuTiming.renderGraphBuildMs = static_cast<float>(_cpuAfterRGBuildSaved.QuadPart - _cpuAfterSSBOSaved.QuadPart) * toMs;
        _cpuTiming.textureCopyMs      = static_cast<float>(_cpuAfterTexCopySaved.QuadPart - _cpuAfterRGBuildSaved.QuadPart) * toMs;
        _cpuTiming.parallelOverheadMs = static_cast<float>(_cpuAfterRecordingSaved.QuadPart - _cpuAfterTexCopySaved.QuadPart) * toMs
                                        - (_mtCommandRecording ? _mtCmdRecordParallelMs : _mtCmdRecordSerialMs);
        _cpuTiming.imguiMs            = static_cast<float>(_cpuAfterImguiSaved.QuadPart - _cpuAfterRecordingSaved.QuadPart) * toMs;
        // [IN1] rung B3: the post-ImGui tail. Without it the four spans above stop at
        // _cpuAfterImguiSaved while cmdRecordMs runs to cpuEnd, leaving ~0.28 ms
        // structurally unattributable. Added because the tiling bar caught it.
        _cpuTiming.cmdRecordTailMs    = static_cast<float>(cpuEnd.QuadPart - _cpuAfterImguiSaved.QuadPart) * toMs;
        _cpuTiming.uiPassMs           = static_cast<float>(qpcAfterUI.QuadPart - qpcBeforeUI.QuadPart) * toMs;
        _cpuTiming.acquireMs          = static_cast<float>(_cpuAfterAcquireSaved.QuadPart - _cpuBeforeAcquireSaved.QuadPart) * toMs;
        _cpuTiming.queueSubmitMs      = static_cast<float>(qpcAfterSubmit.QuadPart - qpcBeforeSubmit.QuadPart) * toMs;
        _cpuTiming.queuePresentMs     = static_cast<float>(qpcAfterPresent.QuadPart - qpcBeforePresent.QuadPart) * toMs;
        // P12e-perf: Resource growth tracking
        _cpuTiming.occlusionHistorySize = static_cast<uint32_t>(_occlusionHistory.size());
        _cpuTiming.valid         = true;

#if DIAG_ENABLED
        // File-based timing log for spike diagnosis (submitAndPresent path only)
        if (_cpuTiming.totalEngineMs > 5.0f || (_frameCount.load(std::memory_order_relaxed) % 10) == 0) {
            static FILE* engineTimingFile = nullptr;
            if (!engineTimingFile) engineTimingFile = fopen("engine_timing.log", "a");
            if (engineTimingFile) {
                float tsMs = static_cast<float>(_cpuAfterTimestampsSaved.QuadPart - _cpuAfterFenceSaved.QuadPart) * toMs;
                float xformMs = static_cast<float>(_cpuAfterSSBOSaved.QuadPart - _cpuAfterAcquireSaved.QuadPart) * toMs;
                fprintf(engineTimingFile, "ENG frame=%llu total=%.1f fence=%.1f ssbo=%.1f(ts=%.1f xform=%.1f hiz=%.1f sort=%.1f) rgBuild=%.1f texCopy=%.1f record=%.1f(poolRst=%.1f work=%.1f exec=%.1f) imgui=%.1f ui=%.1f acquire=%.1f submit=%.1f present=%.1f vrf(begin=%.1f[prep=%.1f tex=%.1f mat=%.1f evict=%.1f] draws=%.1f scene=%.1f) viewerLoop=%.1f wall=%.1f disp(geom=%.1f[crObj=%.1f partQ=%.1f updG=%.1f] cull=%.1f sort=%.1f rbPool=%.1f img=%.1f) idle(coro=%.1f net=%.1f ui=%.1f obj=%.1f pipe=%.1f terr=%.1f other=%.1f) drawEx(pass=%.1f jInit=%.1f(%u) sub=%.1f jFix=%.1f engSub=%.1f rec=%.1f opq=%u/%uB/%uG trans=%u skOpq=%u/%uB/%uG skTr=%u) gpu(total=%.1f shad=%.1f gbuf=%.1f light=%.1f fwd=%.1f bloom=%.1f comp=%.1f valid=%d) res(tex=%u mat=%u desc=%u/%u bufs=%u) viewerDraws=%u uiDraws=%u passes=%u indirect=%d parrec=%d secRec=%u rpExp=%u\n",
                    static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                    _cpuTiming.totalEngineMs, _cpuTiming.fenceWaitMs,
                    _cpuTiming.ssboUpdateMs, tsMs, xformMs, _xformHizMs, _xformSortMs,
                    _cpuTiming.renderGraphBuildMs, _cpuTiming.textureCopyMs,
                    _mtCommandRecording ? _cpuTiming.mtCmdRecordParallelMs : _cpuTiming.mtCmdRecordSerialMs,
                    _mtPoolResetMs, _mtWorkerWaitMs, _mtPrimaryExecMs,
                    _cpuTiming.imguiMs,
                    _cpuTiming.uiPassMs, _cpuTiming.acquireMs,
                    _cpuTiming.queueSubmitMs, _cpuTiming.queuePresentMs,
                    _viewerCpuTiming.shimBeginMs,
                    _viewerCpuTiming.shimPrepareMs, _viewerCpuTiming.shimTexUploadMs,
                    _viewerCpuTiming.shimMatResolveMs, _viewerCpuTiming.shimEvictionMs,
                    _viewerCpuTiming.shimSubmitMs, _viewerCpuTiming.shimEndMs,
                    _cpuTiming.viewerLoopMs, _cpuTiming.wallClockMs,
                    _dispGeomUpdateMs, _dispCreateObjMs, _dispPartitionQMs, _dispUpdateGeomMs,
                    _dispUpdateCullMs, _dispStateSortMs, _dispRebuildPoolsMs, _dispImageUpdateMs,
                    _idleCoroutineMs, _idleNetworkMs, _idleUpdateUIMs, _idleObjectUpdateMs,
                    _idlePipelineMoveMs, _idleTerrainMs, _idleOtherMs,
                    _drawPassCollectMs, _drawJointInitMs, _drawRiggedInitCount,
                    _drawSubmitDrawMs, _drawJointFixupMs, _drawEngineSubmitMs, _drawRecordSceneMs,
                    _drawOpaqueCount, (unsigned)_opaqueBatches.size(), (unsigned)_opaqueIndirectGroups.size(),
                    _drawTransparentCount,
                    _drawSkinnedOpaqueCount, (unsigned)_skinnedOpaqueBatches.size(),
                    (unsigned)_skinnedOpaqueIndirectGroups.size(),
                    _drawSkinnedTransCount,
                    _gpuTiming.totalGpuMs, _gpuTiming.shadowMs, _gpuTiming.gbufferMs,
                    _gpuTiming.lightingMs, _gpuTiming.forwardMs, _gpuTiming.bloomMs,
                    _gpuTiming.compositeMs, _gpuTiming.valid ? 1 : 0,
                    (unsigned)_resources.getTextureCount(),
                    (unsigned)_resources.getMaterialCount(),
                    (unsigned)_resources.getDescriptorSetCount(),
                    (unsigned)_resources.getDescriptorSetMax(),
                    (unsigned)_resources.getBufferCount(),
                    (unsigned)_viewerDrawCount,
                    (unsigned)_uiRenderer.getBackend().getDrawCount(),
                    (unsigned)_lastPassCount,
                    _supportsMultiDrawIndirect ? 1 : 0,
                    _mtCommandRecording ? 1 : 0,
                    (unsigned)_mtSecRecordedLast, (unsigned)_mtRpExpectedLast);
                fflush(engineTimingFile);
            }
        }
#endif
    }

    // M8: Compute frame stats
    {
        LARGE_INTEGER now;
        QueryPerformanceCounter(&now);
        FrameStats stats = _overlay.getFrameStats();
        int64_t lastCounter = _overlay.getLastPerfCounter();
        if (lastCounter != 0) {
            int64_t elapsed = now.QuadPart - lastCounter;
            float dt = static_cast<float>(elapsed) / static_cast<float>(_overlay.getPerfFrequency());
            stats.frameTimeMs = dt * 1000.0f;
            stats.fps = (dt > 0.0f) ? (1.0f / dt) : 0.0f;
        }
        _overlay.setLastPerfCounter(now.QuadPart);
        stats.drawCallsOpaque = static_cast<uint32_t>(_opaqueDrawList.size());
        stats.drawCallsTransparent = static_cast<uint32_t>(_transparentDrawList.size());
        stats.drawCallsSkinned = static_cast<uint32_t>(_skinnedOpaqueDrawList.size() + _skinnedTransparentDrawList.size());
        stats.drawCallsTerrain = static_cast<uint32_t>(_terrainDrawList.size());
        stats.drawCallsWater = static_cast<uint32_t>(_waterDrawList.size());
        stats.batchCountOpaque = static_cast<uint32_t>(_opaqueBatches.size());
        stats.batchCountShadow = static_cast<uint32_t>(_shadowBatches.size() + _pbrMaskShadowBatches.size());
        stats.indirectGroupsOpaque = static_cast<uint32_t>(_opaqueIndirectGroups.size());
        stats.indirectGroupsShadow = static_cast<uint32_t>(_shadowIndirectGroups.size());
        stats.hizCulled = _hizCulledThisFrame;
        stats.hizCulledTerrain = _hizCulledTerrainThisFrame;
        stats.hizCulledTransparent = _hizCulledTransparentThisFrame;
        {
            const auto& dbg = _hiZ.debugCounters();
            stats.hizTested = dbg.tested;
            stats.hizSkipNoData = dbg.skip_no_data;
            stats.hizSkipTinyRadius = dbg.skip_tiny_radius;
            stats.hizSkipBehindCamera = dbg.skip_behind_camera;
            stats.hizSkipOffscreen = dbg.skip_offscreen;
            stats.hizSkipTooClose = dbg.skip_too_close;
            stats.hizSkipSkyTile = dbg.skip_sky_tile;
            stats.hizSkipNearTile = dbg.skip_near_tile;
            stats.hizSkipNearDist = dbg.skip_near_dist;
            stats.hizFailThreshold = dbg.fail_threshold;
            stats.hizOccludedRaw = dbg.culled;
        }
        stats.hizHistorySize = static_cast<uint32_t>(_occlusionHistory.size());
        {
            uint8_t maxC = 0;
            for (const auto& kv : _occlusionHistory)
                if (kv.second.count > maxC) maxC = kv.second.count;
            stats.hizHistoryMaxCount = maxC;
        }
        stats.usingIndirectDraw = _supportsMultiDrawIndirect;
        const uint64_t frameCount = _frameCount.load(std::memory_order_relaxed);
        stats.frameNumber = frameCount;
        stats.gpuTiming = _gpuTiming;
        _frameWarnings.transformsUsed = _transformCount;
        _frameWarnings.jointsUsed = _jointCount;
        _frameWarnings.lightsUsed = static_cast<uint32_t>(_frameLights.size());
        _frameWarnings.descriptorPoolLow = _resources.isDescriptorPoolNearFull();
        _frameWarnings.descriptorPoolFull = _resources.isDescriptorPoolFull();
        stats.warnings = _frameWarnings;

        stats.resources.buffersAllocated = _resources.getBufferCount();
        stats.resources.texturesAllocated = _resources.getTextureCount();
        stats.resources.materialsAllocated = _resources.getMaterialCount();
        stats.resources.descriptorSetsUsed = _resources.getDescriptorSetCount();
        stats.resources.descriptorSetsMax = _resources.getDescriptorSetMax();
        stats.resources.transformSSBOPct = (_transformCount * 100.0f) / static_cast<float>(MAX_TRANSFORMS);
        stats.resources.jointSSBOPct = (_jointCount * 100.0f) / static_cast<float>(MAX_JOINT_MATRICES);
        stats.resources.lightSSBOPct = (_frameLights.size() * 100.0f) / static_cast<float>(MAX_LIGHTS);

        stats.cpuTiming = _cpuTiming;
        _overlay.setFrameStats(stats);
        _overlay.recordFrameTime(stats.frameTimeMs);

#if DIAG_ENABLED
        // Engine FPS log — ground-truth present-to-present FPS
        if (frameCount > 0 && (frameCount % 60) == 0) {
            static FILE* fpsLog = nullptr;
            if (!fpsLog) fpsLog = fopen("engine_fps.log", "a");
            if (fpsLog) {
                fprintf(fpsLog, "[F%llu] %.1ffps %.2fms\n",
                        static_cast<unsigned long long>(frameCount), stats.fps, stats.frameTimeMs);
                fflush(fpsLog);
            }
        }
#endif
    }

    const uint64_t completedFrameCount =
        _frameCount.fetch_add(1, std::memory_order_relaxed) + 1;
    // Directive ③ thread-throughput ledger (split-submit frame path). Same window
    // cadence; the FrameTick dedupes on frameCount so only one path prints per window.
    ThreadLedger_FrameTick(completedFrameCount);
    parrecCensusTick(completedFrameCount);   // L0: per-worker parrec receipt census
    job_pool_stats_tick(completedFrameCount); // J0(c): [JOBPOOL] on its own PRIME 601-frame period (coprime to 240/60/30 -- rule 6)
    // Hotfix C hang heartbeat — BOTH increment sites, or the day the split-submit path
    // is switched on the watchdog starts firing on a perfectly healthy viewer.
    HangWatchdog_FrameTick(completedFrameCount);
    gpufx::heartbeat();   // TDR-HUNT: both increment sites (see the other)
    _totalTime += 0.0f;
    if (completedFrameCount == 1 || completedFrameCount % 300 == 0) {
        fprintf(stdout, "[Frame %llu] passes: shadow + gbuffer + lighting%s + bloom + composite + ui\n",
                static_cast<unsigned long long>(completedFrameCount),
                _transparentDrawList.empty() ? "" : " + forward");
    }

    _currentFrame = (_currentFrame + 1) % MAX_FRAMES_IN_FLIGHT;
    _framePrepared = false;
}

// ======================================================================
// Oracle: G-buffer readback to PPM files
// ======================================================================

static float halfToFloat(uint16_t h) {
    uint32_t sign = (h >> 15) & 0x1;
    uint32_t exp  = (h >> 10) & 0x1f;
    uint32_t mant = h & 0x3ff;
    uint32_t f;
    if (exp == 0) {
        if (mant == 0) {
            f = sign << 31;
        } else {
            // denormalized — normalize
            exp = 1;
            while (!(mant & 0x400)) { mant <<= 1; exp--; }
            mant &= 0x3ff;
            f = (sign << 31) | ((exp + 127 - 15) << 23) | (mant << 13);
        }
    } else if (exp == 31) {
        f = (sign << 31) | 0x7f800000 | (mant << 13);
    } else {
        f = (sign << 31) | ((exp + 127 - 15) << 23) | (mant << 13);
    }
    float result;
    memcpy(&result, &f, sizeof(float));
    return result;
}

static void writePPM_RGBA8(const char* path, uint32_t w, uint32_t h, const void* data) {
    FILE* f = fopen(path, "wb");
    if (!f) { fprintf(stderr, "Cannot write %s\n", path); return; }
    fprintf(f, "P6\n%u %u\n255\n", w, h);
    const uint8_t* src = (const uint8_t*)data;
    for (uint32_t i = 0; i < w * h; i++)
        fwrite(src + i * 4, 1, 3, f);  // drop alpha
    fclose(f);
}

static bool attributionUuidIsNull(const uint8_t uuid[16]) {
    for (int i = 0; i < 16; ++i) if (uuid[i] != 0) return false;
    return true;
}

static std::string attributionUuidName(const uint8_t uuid[16]) {
    char out[37];
    snprintf(out, sizeof(out),
             "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x",
             uuid[0], uuid[1], uuid[2], uuid[3], uuid[4], uuid[5], uuid[6], uuid[7],
             uuid[8], uuid[9], uuid[10], uuid[11], uuid[12], uuid[13], uuid[14], uuid[15]);
    return out;
}

static void attributionWriteStringArray(FILE* f, const std::set<std::string>& values) {
    bool first = true;
    fputc('[', f);
    for (const auto& value : values) {
        if (!first) fputs(", ", f);
        fprintf(f, "\"%s\"", value.c_str());
        first = false;
    }
    fputc(']', f);
}

void VulkanEngine::captureObjectAttribution(uint32_t presentNumber) {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B2 object-id capture: dev flavor only (owner ruling 2026-11-10)
    const auto started = std::chrono::steady_clock::now();
    VkExtent2D ext = _swapchain.renderExtent();
    const uint32_t w = ext.width, h = ext.height;
    if (w == 0 || h == 0) {
        fprintf(stderr, "[OBJID] trigger=1 readback=0 reason=zero-extent present=%u\n", presentNumber);
        return;
    }

    const char* rootEnv = og_getenv("OPENGIRL_OBJECT_ID_CAPTURE_DIR");
    const std::filesystem::path root = (rootEnv && *rootEnv)
        ? std::filesystem::path(rootEnv) : std::filesystem::path("_object_id_capture");
    char frameName[32];
    snprintf(frameName, sizeof(frameName), "frame_%06u", presentNumber);
    const std::filesystem::path outDir = root / frameName;
    std::error_code dirError;
    std::filesystem::create_directories(outDir, dirError);
    if (dirError) {
        fprintf(stderr, "[OBJID] trigger=1 readback=0 reason=mkdir-failed present=%u error=%s\n",
                presentNumber, dirError.message().c_str());
        return;
    }

    const VkDeviceSize pixelCount = static_cast<VkDeviceSize>(w) * h;
    const VkDeviceSize bytes = pixelCount * 4;
    VkBuffer colorStaging = VK_NULL_HANDLE, idStaging = VK_NULL_HANDLE;
    VkDeviceMemory colorMemory = VK_NULL_HANDLE, idMemory = VK_NULL_HANDLE;

    // Armed-only synchronous readback. It intentionally cannot contaminate a
    // performance leg: perf measurements run with the trigger disarmed.
    ladder_gpu::device_wait_idle(_ctx.device);
    _ctx.createVkBuffer(bytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                        colorStaging, colorMemory);
    _ctx.createVkBuffer(bytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                        idStaging, idMemory);

    VkImage images[2] = {_deferred.gbufAlbedoImage(), _deferred.gbufMeshHashImage()};
    VkImageMemoryBarrier barriers[2] = {};
    for (int i = 0; i < 2; ++i) {
        barriers[i].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barriers[i].oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barriers[i].newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barriers[i].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barriers[i].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barriers[i].image = images[i];
        barriers[i].subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        barriers[i].srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
        barriers[i].dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    }

    VkCommandBuffer cmd = _ctx.beginSingleTimeCommands();
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                         0, 0, nullptr, 0, nullptr, 2, barriers);
    VkBufferImageCopy region = {};
    region.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
    region.imageExtent = {w, h, 1};
    vkCmdCopyImageToBuffer(cmd, images[0], VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                           colorStaging, 1, &region);
    vkCmdCopyImageToBuffer(cmd, images[1], VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                           idStaging, 1, &region);
    for (int i = 0; i < 2; ++i) {
        barriers[i].oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barriers[i].newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barriers[i].srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        barriers[i].dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    }
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                         0, 0, nullptr, 0, nullptr, 2, barriers);
    _ctx.endSingleTimeCommands(cmd);

    std::vector<uint8_t> color(static_cast<size_t>(bytes));
    std::vector<uint32_t> objectIds(static_cast<size_t>(pixelCount));
    void* mapped = nullptr;
    VkResult colorMap = vkMapMemory(_ctx.device, colorMemory, 0, bytes, 0, &mapped);
    if (colorMap == VK_SUCCESS && mapped) {
        memcpy(color.data(), mapped, static_cast<size_t>(bytes));
        vkUnmapMemory(_ctx.device, colorMemory);
    }
    mapped = nullptr;
    VkResult idMap = vkMapMemory(_ctx.device, idMemory, 0, bytes, 0, &mapped);
    if (idMap == VK_SUCCESS && mapped) {
        memcpy(objectIds.data(), mapped, static_cast<size_t>(bytes));
        vkUnmapMemory(_ctx.device, idMemory);
    }
    vkDestroyBuffer(_ctx.device, colorStaging, nullptr);
    vkFreeMemory(_ctx.device, colorMemory, nullptr);
    vkDestroyBuffer(_ctx.device, idStaging, nullptr);
    vkFreeMemory(_ctx.device, idMemory, nullptr);

    if (colorMap != VK_SUCCESS || idMap != VK_SUCCESS) {
        fprintf(stderr, "[OBJID] trigger=1 readback=0 reason=map-failed present=%u colorVk=%d idVk=%d\n",
                presentNumber, static_cast<int>(colorMap), static_cast<int>(idMap));
        return;
    }

    const std::string colorPath = (outDir / "color.ppm").string();
    writePPM_RGBA8(colorPath.c_str(), w, h, color.data());

    // Raw format: 16-byte header (8-byte magic BGOID01\0, width LE u32,
    // height LE u32), then width*height little-endian R32_UINT values, row-major.
    const std::string rawPath = (outDir / "object_id.r32u").string();
    FILE* raw = fopen(rawPath.c_str(), "wb");
    if (raw) {
        const char magic[8] = {'B','G','O','I','D','0','1','\0'};
        fwrite(magic, 1, sizeof(magic), raw);
        fwrite(&w, sizeof(w), 1, raw);
        fwrite(&h, sizeof(h), 1, raw);
        fwrite(objectIds.data(), sizeof(uint32_t), objectIds.size(), raw);
        fclose(raw);
    }

    std::map<uint32_t, uint64_t> pixelsById;
    uint64_t attributedPixels = 0;
    std::vector<uint8_t> visual(static_cast<size_t>(pixelCount) * 4, 0);
    for (size_t i = 0; i < objectIds.size(); ++i) {
        const uint32_t id = objectIds[i];
        if (id == 0) continue;
        pixelsById[id]++;
        attributedPixels++;
        // Stable diagnostic color only; the raw integer buffer is authoritative.
        uint32_t c = id * 0x9e3779b9u;
        visual[i * 4 + 0] = static_cast<uint8_t>(64u + (c & 0xBFu));
        visual[i * 4 + 1] = static_cast<uint8_t>(64u + ((c >> 8) & 0xBFu));
        visual[i * 4 + 2] = static_cast<uint8_t>(64u + ((c >> 16) & 0xBFu));
        visual[i * 4 + 3] = 255;
    }
    const std::string visualPath = (outDir / "object_id_visual.ppm").string();
    writePPM_RGBA8(visualPath.c_str(), w, h, visual.data());

    uint32_t resolvedObjects = 0, unresolvedObjects = 0;
    const std::string tablePath = (outDir / "objects.json").string();
    FILE* table = fopen(tablePath.c_str(), "wb");
    if (table) {
        fprintf(table,
            "{\n  \"schema\": \"opengirl-object-id-attribution-v1\",\n"
            "  \"present\": %u,\n  \"width\": %u,\n  \"height\": %u,\n"
            "  \"object_id_format\": \"R32_UINT local scene object ID; 0 is background\",\n"
            "  \"raw_layout\": \"BGOID01\\u0000 + width:u32le + height:u32le + row-major u32le pixels\",\n"
            "  \"attributed_pixel_count\": %llu,\n  \"unique_object_id_count\": %zu,\n"
            "  \"objects\": [\n",
            presentNumber, w, h, static_cast<unsigned long long>(attributedPixels), pixelsById.size());

        bool firstObject = true;
        for (const auto& [id, pixelCountForId] : pixelsById) {
            CSceneObject obj{};
            const bool found = scene_get_object(id, &obj) != 0;
            if (found) resolvedObjects++; else unresolvedObjects++;
            if (!firstObject) fputs(",\n", table);
            firstObject = false;
            fprintf(table, "    {\"capture_id\": %u, \"local_id\": %u, \"pixel_count\": %llu, ",
                    id, id, static_cast<unsigned long long>(pixelCountForId));
            if (!found) {
                fputs("\"resolved\": false}", table);
                continue;
            }

            const std::string objectUuid = attributionUuidName(obj.fullId);
            const uint8_t* meshUuidBytes = obj.hasMeshID ? obj.meshID
                : (obj.hasSculptID ? obj.sculptID : nullptr);
            const std::string meshUuid = meshUuidBytes ? attributionUuidName(meshUuidBytes) : std::string();
            std::set<std::string> textureUuids;
            std::set<std::string> materialUuids;
            for (uint8_t i = 0; i < obj.texIdCount; ++i)
                if (!attributionUuidIsNull(obj.textureIDs[i]))
                    textureUuids.insert(attributionUuidName(obj.textureIDs[i]));
            for (uint8_t i = 0; i < obj.gltfOverrideCount; ++i)
                if (!attributionUuidIsNull(obj.gltfOverrideUUIDs[i]))
                    textureUuids.insert(attributionUuidName(obj.gltfOverrideUUIDs[i]));
            for (uint8_t i = 0; i < obj.renderMaterialCount; ++i)
                if (!attributionUuidIsNull(obj.renderMaterialUUIDs[i]))
                    materialUuids.insert(attributionUuidName(obj.renderMaterialUUIDs[i]));

            fprintf(table, "\"resolved\": true, \"object_uuid\": \"%s\", ", objectUuid.c_str());
            if (meshUuidBytes)
                fprintf(table, "\"mesh_asset_uuid\": \"%s\", \"object_label\": \"mesh:%s\", ",
                        meshUuid.c_str(), meshUuid.c_str());
            else
                fprintf(table, "\"mesh_asset_uuid\": null, \"object_label\": \"object:%s\", ",
                        objectUuid.c_str());
            fputs("\"bound_texture_uuids\": ", table);
            attributionWriteStringArray(table, textureUuids);
            fputs(", \"render_material_uuids\": ", table);
            attributionWriteStringArray(table, materialUuids);
            fputc('}', table);
        }
        fprintf(table,
                "\n  ],\n  \"metadata_resolved_count\": %u,\n"
                "  \"metadata_unresolved_count\": %u\n}\n",
                resolvedObjects, unresolvedObjects);
        fclose(table);
    }

    const float dumpMs = std::chrono::duration<float, std::milli>(
        std::chrono::steady_clock::now() - started).count();
    fprintf(stdout,
            "[OBJID] trigger=1 readback=1 present=%u pixels=%llu attributed=%llu unique=%zu metadataResolved=%u metadataUnresolved=%u dumpMs=%.2f dir=%s\n",
            presentNumber, static_cast<unsigned long long>(pixelCount),
            static_cast<unsigned long long>(attributedPixels), pixelsById.size(),
            resolvedObjects, unresolvedObjects, dumpMs, outDir.string().c_str());
    fflush(stdout);
#else
    (void)presentNumber;   /* user flavor: no object-id capture */
#endif
}

static void writePPM_RGBA16F(const char* path, uint32_t w, uint32_t h, const void* data, bool isNormal) {
    FILE* f = fopen(path, "wb");
    if (!f) { fprintf(stderr, "Cannot write %s\n", path); return; }
    fprintf(f, "P6\n%u %u\n255\n", w, h);
    const uint16_t* src = (const uint16_t*)data;
    for (uint32_t i = 0; i < w * h; i++) {
        uint8_t rgb[3];
        for (int c = 0; c < 3; c++) {
            float v = halfToFloat(src[i * 4 + c]);
            if (isNormal)
                v = v * 0.5f + 0.5f;  // [-1,1] -> [0,1]
            v = (v < 0.0f) ? 0.0f : (v > 1.0f) ? 1.0f : v;
            rgb[c] = (uint8_t)(v * 255.0f);
        }
        fwrite(rgb, 1, 3, f);
    }
    fclose(f);
}

static void writePPM_D32F(const char* path, uint32_t w, uint32_t h, const void* data) {
    FILE* f = fopen(path, "wb");
    if (!f) { fprintf(stderr, "Cannot write %s\n", path); return; }
    fprintf(f, "P6\n%u %u\n255\n", w, h);
    const float* src = (const float*)data;
    for (uint32_t i = 0; i < w * h; i++) {
        // Reversed-Z: 1.0 = near, 0.0 = far
        float d = src[i];
        d = (d < 0.0f) ? 0.0f : (d > 1.0f) ? 1.0f : d;
        uint8_t v = (uint8_t)(d * 255.0f);
        uint8_t rgb[3] = {v, v, v};
        fwrite(rgb, 1, 3, f);
    }
    fclose(f);
}

void VulkanEngine::captureScreenshot(const char* outputPath) {
    if (!outputPath || !*outputPath) return;
    ladder_gpu::device_wait_idle(_ctx.device);

    VkExtent2D ext = _swapchain.renderExtent();
    uint32_t w = ext.width, h = ext.height;
    if (w == 0 || h == 0) { fprintf(stderr, "captureScreenshot: extent is 0\n"); return; }

    VkImage src = _deferred.gbufAlbedoImage();
    if (src == VK_NULL_HANDLE) { fprintf(stderr, "captureScreenshot: gbufAlbedo NULL\n"); return; }

    VkDeviceSize size = (VkDeviceSize)w * h * 4;
    VkBuffer stagingBuf = VK_NULL_HANDLE;
    VkDeviceMemory stagingMem = VK_NULL_HANDLE;
    _ctx.createVkBuffer(size, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                       VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                       stagingBuf, stagingMem);

    VkCommandBuffer cmd = _ctx.beginSingleTimeCommands();

    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.image = src;
    barrier.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
    barrier.srcAccessMask = 0;
    barrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
        0, 0, nullptr, 0, nullptr, 1, &barrier);

    VkBufferImageCopy region = {};
    region.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
    region.imageExtent = {w, h, 1};
    vkCmdCopyImageToBuffer(cmd, src, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                          stagingBuf, 1, &region);

    barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
        0, 0, nullptr, 0, nullptr, 1, &barrier);

    _ctx.endSingleTimeCommands(cmd);

    void* mapped = nullptr;
    if (vkMapMemory(_ctx.device, stagingMem, 0, size, 0, &mapped) == VK_SUCCESS && mapped) {
        writePPM_RGBA8(outputPath, w, h, mapped);
        vkUnmapMemory(_ctx.device, stagingMem);
        fprintf(stdout, "captureScreenshot: wrote %s (%ux%u, gbufAlbedo RGBA8_SRGB)\n", outputPath, w, h);
    } else {
        fprintf(stderr, "captureScreenshot: vkMapMemory failed\n");
    }

    vkDestroyBuffer(_ctx.device, stagingBuf, nullptr);
    vkFreeMemory(_ctx.device, stagingMem, nullptr);
}

#ifdef BG_DEV_TOOLS  // [DEVTOOLS] C4 G-buffer capture: dev flavor only (Envy READ 11-13); user flavor = the no-op below
#include "gbuffer_capture_impl.h"
void VulkanEngine::captureGBuffer(const char* outputDir) {
    using namespace gbuffer_capture;
    try {
        const std::array<Target,5> targets{{
            {_deferred.gbufAlbedoImage(),albedoFormat,"albedo",VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,false},
            {_deferred.gbufNormalImage(),vectorFormat,"normal",VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,true},
            {_deferred.gbufPositionImage(),_deferred.gbufPositionFormat(),"position",VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,false},
            {_deferred.gbufEmissiveImage(),vectorFormat,"emissive",VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,false},
            {_swapchain.depthImage(),_ctx.depthFormat,"depth",VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,false}
        }};
        if (PostProcessing::hdrCaptureEnabled()) {
            // [LLAW] diagnostic: + the lighting/forward HDR target (resting layout after
            // the composite pass sampled it).
            const std::array<Target,6> withHdr{{targets[0],targets[1],targets[2],targets[3],targets[4],
                {_postProcess.hdrImage(),vectorFormat,"hdr",VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,false}}};
            // [VOLUMETRIC V1] DEV-only: + the half-res in-scatter image as the march wrote it
            // (before the upsample/blend), at its OWN extent, resting SHADER_READ_ONLY. Same
            // mechanics as "hdr": TRANSFER_SRC exists only under this env, the copy happens only
            // here (after run()'s device-idle), staging is allocated by run() for this capture,
            // and the layout is restored. NULL (VOL1 off, or nothing marched yet) = the 6 above.
            const VkImage volImg = _volumetric.captureImage();
            if (volImg != VK_NULL_HANDLE) {
                Target vol{volImg,vectorFormat,"volumetric",VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,false};
                vol.width = _volumetric.halfWidth();
                vol.height = _volumetric.halfHeight();
                const std::array<Target,7> withVol{{withHdr[0],withHdr[1],withHdr[2],withHdr[3],withHdr[4],withHdr[5],vol}};
                run(_ctx,_swapchain.renderExtent(),withVol,outputDir);
                fprintf(stdout,"G-buffer capture complete: 7 layers (+hdr +volumetric %ux%u) to %s\n",
                        vol.width,vol.height,outputDir);
                return;
            }
            run(_ctx,_swapchain.renderExtent(),withHdr,outputDir);
            fprintf(stdout,"G-buffer capture complete: 6 layers (+hdr) to %s\n",outputDir);
        } else {
            run(_ctx,_swapchain.renderExtent(),targets,outputDir);
            fprintf(stdout,"G-buffer capture complete: 5 layers to %s\n",outputDir);
        }
    } catch(const std::exception& e) {
        fprintf(stderr,"G-buffer capture FAILED: %s\n",e.what());
    }
}
#else
void VulkanEngine::captureGBuffer(const char*) {}
#endif  // BG_DEV_TOOLS

// --- G-buffer capture at an exact frame (default OFF) ------------------------
// Frame attribution. The perf CSV's `frame` column is `pfiFrameCount`
// (src/Viewer/Frame/PerfTrace.hs:2162), which is the Haskell main-loop counter
// (app/OpenGirl.hs:13249-13250 -> :26977). The counter telphase::due() uses is the
// engine's `_frameCount`, which engine/tel_phase.h:20-22 documents as ONE BEHIND
// that Haskell/CSV number. So the frame the CSV calls N is the frame whose
// PRE-increment `_frameCount` reads N-1 at this hook: both increments
// (vk_engine.cpp:10105 and :10887) happen after the present hook returns.
// The witness line prints BOTH engine_frame and csv_frame, so a leg's log still pins
// exactly which engine frame was captured even if that offset ever shifts.
//
// Placement. This runs after vkQueuePresentKHR has returned and OUTSIDE the
// _ctx.withQueue present lambda -- the same point where captureObjectAttribution
// already runs (vk_engine.cpp:9890 / :10678). That is mandatory, not stylistic:
// gbuffer_capture::run() takes the graphics-queue mutex itself
// (gbuffer_capture_impl.h:35) and calls vkDeviceWaitIdle (:58), so calling it inside
// the present lambda deadlocks. It also requires the output directory to already
// exist (:48), hence the create_directories below. Consequence: the capture is a
// readback of the G-buffer that the just-presented frame left behind (its GPU work
// complete, forced by that wait-idle), not a mid-frame snapshot -- and because the
// G-buffer images are a single shared set, that frame's content is still intact.
static void gbufCaptureAtFrameTick(VulkanEngine& engine) {
#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B4 G-buffer capture at frame: dev flavor only (owner ruling 2026-11-10)
    static const int s_target = [] {
        const char* e = og_getenv("OPENGIRL_CAPTURE_AT_FRAME");
        if (!e || !*e) e = og_getenv("OPENGIRL_RDCAPTURE_GBUF_FRAME");
        return (e && *e) ? atoi(e) : 0;
    }();
    if (s_target <= 0) return;              // default OFF: one cached int compare
    static bool s_fired = false;
    if (s_fired) return;                    // one-shot: never re-capture/overwrite
    const uint64_t engineFrame = engine.engineFrameCount();
    if (engineFrame + 1ull != static_cast<uint64_t>(s_target)) return;
    s_fired = true;
    static const std::string s_base = [] {
        const char* d = og_getenv("OPENGIRL_CAPTURE_DIR");
        return std::string((d && *d) ? d : "LocalDir/oracle");
    }();
    char frameName[32];
    snprintf(frameName, sizeof(frameName), "frame_%06d", s_target);
    const std::filesystem::path outDir = std::filesystem::path(s_base) / frameName;
    std::error_code dirError;
    std::filesystem::create_directories(outDir, dirError);
    if (dirError) {
        fprintf(stderr, "[CAPTURE-AT-FRAME] engine_frame=%llu csv_frame=%d dir=%s wrote=NONE reason=mkdir-failed error=%s\n",
                static_cast<unsigned long long>(engineFrame), s_target,
                outDir.string().c_str(), dirError.message().c_str());
        fflush(stdout);
        return;
    }
    engine.captureGBuffer(outDir.string().c_str());
    // run() removes gbuf_capture.json first and writes it LAST, so its existence is
    // the only honest completion witness.
    const bool wrote = std::filesystem::exists(outDir / "gbuf_capture.json");
    printf("[CAPTURE-AT-FRAME] engine_frame=%llu csv_frame=%d dir=%s wrote=%s\n",
           static_cast<unsigned long long>(engineFrame), s_target,
           outDir.string().c_str(), wrote ? "gbuf_capture.json" : "NONE");
    fflush(stdout);
#else
    (void)engine;   /* user flavor: no G-buffer capture at a frame */
#endif
}

// --- Frame-rate cap (default OFF) -------------------------------------------
// See the forward declaration for why. Sleep-then-spin: Sleep's granularity (~15 ms)
// is far too coarse for a 100 ms period, so Sleep covers all but the last 2 ms and a
// QueryPerformanceCounter spin closes the gap, making the achieved period accurate to
// microseconds. If a frame overruns its period the next deadline is re-based on "now"
// rather than banked as credit - banking would emit a catch-up burst whose frames
// advance the replay by less than 1/N s each, which is exactly the desync this exists
// to remove.
static void r71FramePace(uint64_t engineFrame) {
    static const double s_periodMs = [] {
        const char* e = og_getenv("OPENGIRL_FPS_CAP");
        if (!e || !*e) return 0.0;
        const double fps = atof(e);
        return (fps >= 0.1 && fps <= 1000.0) ? (1000.0 / fps) : 0.0;
    }();
    if (s_periodMs <= 0.0) return;              // default OFF: one cached compare
    static LARGE_INTEGER s_freq = [] {
        LARGE_INTEGER f; QueryPerformanceFrequency(&f); return f;
    }();
    static long long s_t0Qpc = 0;
    static bool s_announced = false;
    static uint64_t s_lastStatusFrame = 0;
    LARGE_INTEGER now;
    QueryPerformanceCounter(&now);
    if (!s_announced) {
        s_announced = true;
        s_t0Qpc = now.QuadPart;
        s_lastStatusFrame = engineFrame;
        fprintf(stdout, "[FPS-CAP] armed fps=%.4f periodMs=%.4f qpcFreq=%lld schedule=absolute-by-frame-index\n",
                1000.0 / s_periodMs, s_periodMs, static_cast<long long>(s_freq.QuadPart));
        fflush(stdout);
        return;
    }
    // Deadline for THIS frame index, measured from t0. Absolute, not incremental - that is
    // what makes skipped frames unable to leak rate.
    const long long deadlineQpc = s_t0Qpc + static_cast<long long>(
        (s_periodMs * static_cast<double>(engineFrame)) * 0.001 * static_cast<double>(s_freq.QuadPart));
    const long long remainingQpc = deadlineQpc - now.QuadPart;
    if (remainingQpc > 0) {
        const double remainingMs =
            static_cast<double>(remainingQpc) * 1000.0 / static_cast<double>(s_freq.QuadPart);
        if (remainingMs > 2.0) Sleep(static_cast<DWORD>(remainingMs - 2.0));
        for (;;) {                              // close the last <=2 ms precisely
            QueryPerformanceCounter(&now);
            if (now.QuadPart >= deadlineQpc) break;
        }
    }
    if (engineFrame >= s_lastStatusFrame + 300) {
        const double elapsedS =
            static_cast<double>(now.QuadPart - s_t0Qpc) / static_cast<double>(s_freq.QuadPart);
        const double achieved = (elapsedS > 0.0)
            ? (static_cast<double>(engineFrame) / elapsedS) : 0.0;
        fprintf(stdout, "[FPS-CAP] status frame=%llu elapsedS=%.2f achievedFps=%.3f targetFps=%.3f\n",
                static_cast<unsigned long long>(engineFrame), elapsedS,
                achieved, 1000.0 / s_periodMs);
        fflush(stdout);
        s_lastStatusFrame = engineFrame;
    }
}


void VulkanEngine::readWorldPosition(int x, int y, float* outXYZ) {
    if (!mapPresentPointToRender(x, y)) {
        outXYZ[0] = outXYZ[1] = outXYZ[2] = 0;
        return;
    }

    const VkFormat posFormat = _deferred.gbufPositionFormat();
    const VkDeviceSize posPixelBytes = posFormat == VK_FORMAT_R32G32B32A32_SFLOAT ? 16 : 8;
    // One typed position pixel; no 8-byte staging buffer for an RGBA32F image.
    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx.createVkBuffer(posPixelBytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                       VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                       staging, stagingMem);

    VkCommandBuffer cmd = _ctx.beginSingleTimeCommands();

    // Transition position image to TRANSFER_SRC
    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.image = _deferred.gbufPositionImage();
    barrier.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
    barrier.srcAccessMask = 0;
    barrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                        0, 0, nullptr, 0, nullptr, 1, &barrier);

    // Copy single pixel
    VkBufferImageCopy region = {};
    region.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
    region.imageOffset = {x, y, 0};
    region.imageExtent = {1, 1, 1};
    vkCmdCopyImageToBuffer(cmd, _deferred.gbufPositionImage(), VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                          staging, 1, &region);

    // Transition back
    barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                        0, 0, nullptr, 0, nullptr, 1, &barrier);

    _ctx.endSingleTimeCommands(cmd);

    void* mapped;
    VK_CHECK(vkMapMemory(_ctx.device, stagingMem, 0, posPixelBytes, 0, &mapped));
    if (posFormat == VK_FORMAT_R32G32B32A32_SFLOAT) {
        const float* values = static_cast<const float*>(mapped);
        for (int c = 0; c < 3; ++c) outXYZ[c] = values[c];
    } else {
        const uint16_t* values = static_cast<const uint16_t*>(mapped);
        for (int c = 0; c < 3; ++c) outXYZ[c] = halfToFloat(values[c]);
    }
    vkUnmapMemory(_ctx.device, stagingMem);

    vkDestroyBuffer(_ctx.device, staging, nullptr);
    vkFreeMemory(_ctx.device, stagingMem, nullptr);
}

// M2-C (geometry-oracle export hook): full-image readback of the G-buffer
// position (RGBA16F) + mesh-hash (R32_UINT) attachments. Probe-call shape:
// pass posOut==nullptr || hashOut==nullptr to skip readback and just learn
// current dimensions via *outWidth / *outHeight.
//
// Cost: synchronous; ~30-100 MB device→host transfer per call at typical
// resolutions. Caller MUST rate-limit (oracle-trigger only, NOT per-frame).
int VulkanEngine::readGBufferPositionHash(float* posOut, uint32_t* hashOut,
                                          int* outWidth, int* outHeight) {
    if (!outWidth || !outHeight) return 1;
    VkExtent2D ext = _swapchain.renderExtent();
    *outWidth  = (int)ext.width;
    *outHeight = (int)ext.height;

    // Probe-call path: caller only wants dimensions
    if (!posOut || !hashOut) {
        return 0;
    }

    const VkDeviceSize pixelCount = (VkDeviceSize)ext.width * (VkDeviceSize)ext.height;
    const VkFormat posFormat = _deferred.gbufPositionFormat();
    const VkDeviceSize posBytes = pixelCount *
        (posFormat == VK_FORMAT_R32G32B32A32_SFLOAT ? 16 : 8);
    const VkDeviceSize hashBytes  = pixelCount * 4;   // R32_UINT (1 channel x 4 bytes)

    // F3 [HARDENING-FROM-SWARM-WAVE-3] (2026-05-19): persistent staging
    // buffers. Was: vkCreateBuffer + vkAllocateMemory + vkDestroyBuffer +
    // vkFreeMemory PER readback. 360 alloc/free cycles per hour at 10s
    // interval is a documented Vulkan-on-AMD fragmentation smoking gun
    // (driver page-table churn → vkAllocateMemory latency grows over
    // multi-hour runs; combines with ImagePool bump-allocator pattern
    // to produce long-run AV class regression). Now: lazy-init + reuse,
    // recreate ONLY on extent change.
    static VkBuffer       s_stagingPos     = VK_NULL_HANDLE;
    static VkDeviceMemory s_stagingPosMem  = VK_NULL_HANDLE;
    static VkDeviceSize   s_stagingPosBytes = 0;
    static VkBuffer       s_stagingHash    = VK_NULL_HANDLE;
    static VkDeviceMemory s_stagingHashMem = VK_NULL_HANDLE;
    static VkDeviceSize   s_stagingHashBytes = 0;

    if (s_stagingPosBytes < posBytes) {
        if (s_stagingPos != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx.device, s_stagingPos, nullptr);
            vkFreeMemory(_ctx.device, s_stagingPosMem, nullptr);
        }
        _ctx.createVkBuffer(posBytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                           VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                           s_stagingPos, s_stagingPosMem);
        s_stagingPosBytes = posBytes;
        // Patch 23-engine [BUGFIX-FROM-SWARM-WAVE-7B] HIGH #2:
        // Fresh HOST_VISIBLE+HOST_COHERENT memory contains UNDEFINED bytes.
        // If vkCmdCopyImageToBuffer fails to overwrite every pixel (e.g.,
        // extent grew but G-buffer wasn't fully covered by drawn pixels —
        // letterboxed render, partial-frame render, mid-resize transient
        // state), the tail-pixel memory remains uninitialized. memcpy then
        // reads garbage into posOut. The hashOut==0 filter in the Haskell
        // consumer guards posOut at non-drawn pixels — BUT only IF hash
        // staging is ALSO zeroed (a stale non-zero garbage hash defeats
        // the filter, producing fictional mesh positions in the dump).
        // Zero the staging buffer on recreate to guarantee deterministic
        // tail-pixel behavior.
        void* z = nullptr;
        vkMapMemory(_ctx.device, s_stagingPosMem, 0, posBytes, 0, &z);
        memset(z, 0, (size_t)posBytes);
        vkUnmapMemory(_ctx.device, s_stagingPosMem);
    }
    if (s_stagingHashBytes < hashBytes) {
        if (s_stagingHash != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx.device, s_stagingHash, nullptr);
            vkFreeMemory(_ctx.device, s_stagingHashMem, nullptr);
        }
        _ctx.createVkBuffer(hashBytes, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                           VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                           s_stagingHash, s_stagingHashMem);
        s_stagingHashBytes = hashBytes;
        // Patch 23-engine [BUGFIX-FROM-SWARM-WAVE-7B] HIGH #2 (companion):
        // Hash staging zero-init is the LOAD-BEARING half of this fix.
        // The Haskell consumer treats hashOut==0 as "no drawn mesh here"
        // and skips posOut at those pixels. Uninitialized hash bytes
        // would forge a non-zero garbage hash on uncovered tail pixels,
        // defeating the filter and seeding fictional UUIDs into the dump.
        void* z = nullptr;
        vkMapMemory(_ctx.device, s_stagingHashMem, 0, hashBytes, 0, &z);
        memset(z, 0, (size_t)hashBytes);
        vkUnmapMemory(_ctx.device, s_stagingHashMem);
    }
    // Reference under the original names so the rest of the function body
    // doesn't change.
    VkBuffer       stagingPos     = s_stagingPos;
    VkDeviceMemory stagingPosMem  = s_stagingPosMem;
    VkBuffer       stagingHash    = s_stagingHash;
    VkDeviceMemory stagingHashMem = s_stagingHashMem;

    VkCommandBuffer cmd = _ctx.beginSingleTimeCommands();

    // Transition both G-buffer images SHADER_READ_ONLY → TRANSFER_SRC.
    VkImageMemoryBarrier barriers[2] = {};
    for (int i = 0; i < 2; ++i) {
        barriers[i].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barriers[i].oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barriers[i].newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barriers[i].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barriers[i].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barriers[i].subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        barriers[i].srcAccessMask = 0;
        barriers[i].dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    }
    barriers[0].image = _deferred.gbufPositionImage();
    barriers[1].image = _deferred.gbufMeshHashImage();
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                        0, 0, nullptr, 0, nullptr, 2, barriers);

    VkBufferImageCopy region = {};
    region.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
    region.imageOffset = {0, 0, 0};
    region.imageExtent = {ext.width, ext.height, 1};
    vkCmdCopyImageToBuffer(cmd, _deferred.gbufPositionImage(),
                          VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, stagingPos, 1, &region);
    vkCmdCopyImageToBuffer(cmd, _deferred.gbufMeshHashImage(),
                          VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL, stagingHash, 1, &region);

    // Transition back: TRANSFER_SRC → SHADER_READ_ONLY (next frame's fragment
    // shader will sample these images).
    for (int i = 0; i < 2; ++i) {
        barriers[i].oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barriers[i].newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barriers[i].srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        barriers[i].dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    }
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                        0, 0, nullptr, 0, nullptr, 2, barriers);

    _ctx.endSingleTimeCommands(cmd);

    // Map position staging + expand half-float RGB to float32 XYZ (alpha discarded).
    void* mappedPos = nullptr;
    vkMapMemory(_ctx.device, stagingPosMem, 0, posBytes, 0, &mappedPos);
    if (posFormat == VK_FORMAT_R32G32B32A32_SFLOAT) {
        const float* posFloat = static_cast<const float*>(mappedPos);
        for (VkDeviceSize i = 0; i < pixelCount; ++i)
            for (int c = 0; c < 3; ++c) posOut[i * 3 + c] = posFloat[i * 4 + c];
    } else {
        const uint16_t* posHalf = static_cast<const uint16_t*>(mappedPos);
        for (VkDeviceSize i = 0; i < pixelCount; ++i)
            for (int c = 0; c < 3; ++c) posOut[i * 3 + c] = halfToFloat(posHalf[i * 4 + c]);
    }
    vkUnmapMemory(_ctx.device, stagingPosMem);

    // Map hash staging + memcpy (raw R32_UINT, no conversion needed).
    void* mappedHash = nullptr;
    vkMapMemory(_ctx.device, stagingHashMem, 0, hashBytes, 0, &mappedHash);
    memcpy(hashOut, mappedHash, (size_t)hashBytes);
    vkUnmapMemory(_ctx.device, stagingHashMem);

    // F3 [HARDENING-FROM-SWARM-WAVE-3]: DO NOT destroy/free staging buffers
    // here — they are persistent statics, reused on the next readback.
    // Recreate-on-extent-change path above handles the size-grow case.
    // Driver cleans up on process exit; ImagePool-class fragmentation
    // avoided in the multi-hour-run path.

    return 0;
}

// v2 Phase 2A.4: sample mesh-hash G-buffer at a screen pixel for harness hover-
// target selection. Mirrors readWorldPosition's transfer pattern with R32_UINT
// format (4 bytes per pixel).
uint32_t VulkanEngine::sampleMeshHashAt(int x, int y) {
    // F0 (2026-05-16 bug-mesh-highlight-time-degrade-instrument): always-on
    // telemetry. Tracks per-call wall-time + returned hash + zero-rate so we
    // can disambiguate the degradation mechanism without re-shipping:
    //   * if avg wall-time grows over session → engine readback bottleneck
    //     (fence-wait on graphics queue saturated by skinning/atlas churn)
    //   * if wall-time stable + result returns valid hashes → Haskell-side
    //     loses the hash somewhere downstream (sticky logic / FFI / state)
    //   * if result returns 0 while cursor is on visible mesh → meshHashTex
    //     write path is dropping draws (eviction / frustum cull / LOD)
    // Periodic log every 60 calls (~1s @ 60fps annotation hover) keeps log
    // volume bounded; per-call timing is sub-microsecond on every modern CPU
    // so the instrumentation itself doesn't perturb the measurement.
    auto t0 = std::chrono::steady_clock::now();

    if (!mapPresentPointToRender(x, y)) {
        return 0u;
    }

    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx.createVkBuffer(4, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                       VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                       staging, stagingMem);

    VkCommandBuffer cmd = _ctx.beginSingleTimeCommands();

    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.image = _deferred.gbufMeshHashImage();
    barrier.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
    barrier.srcAccessMask = 0;
    barrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                        0, 0, nullptr, 0, nullptr, 1, &barrier);

    VkBufferImageCopy region = {};
    region.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
    region.imageOffset = {x, y, 0};
    region.imageExtent = {1, 1, 1};
    vkCmdCopyImageToBuffer(cmd, _deferred.gbufMeshHashImage(), VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                          staging, 1, &region);

    barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                        0, 0, nullptr, 0, nullptr, 1, &barrier);

    _ctx.endSingleTimeCommands(cmd);

    uint32_t result = 0u;
    void* mapped;
    vkMapMemory(_ctx.device, stagingMem, 0, 4, 0, &mapped);
    result = *static_cast<uint32_t*>(mapped);
    vkUnmapMemory(_ctx.device, stagingMem);

    vkDestroyBuffer(_ctx.device, staging, nullptr);
    vkFreeMemory(_ctx.device, stagingMem, nullptr);

    // F5 (2026-05-16 bug-mesh-highlight-time-degrade-fix-v2): if the live read
    // returned 0 (this frame's gbuffer didn't draw a mesh at this pixel —
    // could be sky, atlas-eviction-induced draw drop, or transient frustum
    // cull), fall back to the previous-frame mirror. Matches the composite
    // shader's binding-2 → binding-4 fallback semantics: outline persists
    // across single-frame draw drops without requiring the engine to do
    // anything different at the eviction layer.
    if (result == 0u && _deferred.gbufMeshHashImagePrev() != VK_NULL_HANDLE) {
        VkBuffer stagingPrev;
        VkDeviceMemory stagingMemPrev;
        _ctx.createVkBuffer(4, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                           VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                           stagingPrev, stagingMemPrev);

        VkCommandBuffer cmdP = _ctx.beginSingleTimeCommands();

        VkImageMemoryBarrier barP = {};
        barP.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barP.oldLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barP.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barP.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barP.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barP.image = _deferred.gbufMeshHashImagePrev();
        barP.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, 0, 1};
        barP.srcAccessMask = 0;
        barP.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(cmdP, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                            0, 0, nullptr, 0, nullptr, 1, &barP);

        VkBufferImageCopy regP = {};
        regP.imageSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0, 1};
        regP.imageOffset = {x, y, 0};
        regP.imageExtent = {1, 1, 1};
        vkCmdCopyImageToBuffer(cmdP, _deferred.gbufMeshHashImagePrev(),
                              VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                              stagingPrev, 1, &regP);

        barP.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        barP.newLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        barP.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
        barP.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(cmdP, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,
                            0, 0, nullptr, 0, nullptr, 1, &barP);

        _ctx.endSingleTimeCommands(cmdP);

        void* mappedP;
        vkMapMemory(_ctx.device, stagingMemPrev, 0, 4, 0, &mappedP);
        result = *static_cast<uint32_t*>(mappedP);
        vkUnmapMemory(_ctx.device, stagingMemPrev);
        vkDestroyBuffer(_ctx.device, stagingPrev, nullptr);
        vkFreeMemory(_ctx.device, stagingMemPrev, nullptr);
    }

    // F0 telemetry: aggregate over 60-call windows, log a single line per window.
    auto t1 = std::chrono::steady_clock::now();
    auto elapsedNs =
        std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count();
    static uint64_t s_callCount   = 0;
    static uint64_t s_winNs       = 0;
    static uint64_t s_winMaxNs    = 0;
    static uint32_t s_winZeros    = 0;
    static uint32_t s_winSamples  = 0;
    static uint32_t s_winLastHash = 0;
    static constexpr uint32_t kWindow = 60;
    s_callCount++;
    s_winNs += static_cast<uint64_t>(elapsedNs);
    if (static_cast<uint64_t>(elapsedNs) > s_winMaxNs) s_winMaxNs = static_cast<uint64_t>(elapsedNs);
    s_winSamples++;
    if (result == 0u) s_winZeros++;
    s_winLastHash = result;
    if (s_winSamples >= kWindow) {
        double avgUs = static_cast<double>(s_winNs) / 1000.0 / static_cast<double>(s_winSamples);
        double maxUs = static_cast<double>(s_winMaxNs) / 1000.0;
        fprintf(stdout,
                "[HoverPick-Native] callCount=%llu window=%u avgUs=%.1f maxUs=%.1f zeros=%u/%u lastHash=0x%08x curPx=(%d,%d) curFrame=%llu\n",
                static_cast<unsigned long long>(s_callCount),
                kWindow, avgUs, maxUs, s_winZeros, s_winSamples, s_winLastHash, x, y,
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)));
        fflush(stdout);
        s_winNs      = 0;
        s_winMaxNs   = 0;
        s_winZeros   = 0;
        s_winSamples = 0;
    }

    return result;
}

float VulkanEngine::readDepthAt(int x, int y) {
    if (!mapPresentPointToRender(x, y)) {
        return 1.0f;  // far plane
    }

    // D32_SFLOAT = 4 bytes per pixel
    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx.createVkBuffer(4, VK_BUFFER_USAGE_TRANSFER_DST_BIT,
                       VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                       staging, stagingMem);

    VkCommandBuffer cmd = _ctx.beginSingleTimeCommands();

    VkImageMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barrier.oldLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.image = _swapchain.depthImage();
    barrier.subresourceRange = {VK_IMAGE_ASPECT_DEPTH_BIT, 0, 1, 0, 1};
    barrier.srcAccessMask = 0;
    barrier.dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT,
                        0, 0, nullptr, 0, nullptr, 1, &barrier);

    VkBufferImageCopy region = {};
    region.imageSubresource = {VK_IMAGE_ASPECT_DEPTH_BIT, 0, 0, 1};
    region.imageOffset = {x, y, 0};
    region.imageExtent = {1, 1, 1};
    vkCmdCopyImageToBuffer(cmd, _swapchain.depthImage(), VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                          staging, 1, &region);

    barrier.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barrier.newLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    barrier.dstAccessMask = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT,
                        0, 0, nullptr, 0, nullptr, 1, &barrier);

    _ctx.endSingleTimeCommands(cmd);

    void* mapped;
    vkMapMemory(_ctx.device, stagingMem, 0, 4, 0, &mapped);
    float depth = *(float*)mapped;
    vkUnmapMemory(_ctx.device, stagingMem);

    vkDestroyBuffer(_ctx.device, staging, nullptr);
    vkFreeMemory(_ctx.device, stagingMem, nullptr);
    return depth;
}

// 2026-09-13 name-tag occlusion. Zero GPU work: the Hi-Z pyramid's mips 3+ are
// already copied into a persistently-mapped host buffer every frame by the
// "hiz_build" pass and fenced by markStagingReadable in prepareFrame, so this is
// a couple of float loads. PIN_RENDER read-only — it neither allocates nor mutates,
// and the same staging memory is read concurrently by the draw loop's testOcclusion.
float VulkanEngine::hizDepthAtNDC(float ndcX, float ndcY) const {
    return _hiZ.sampleReadbackNDC(ndcX, ndcY, _currentFrame);
}

void VulkanEngine::cleanup() {
    // Hotfix C: stop the hang watchdog before ANYTHING else. Teardown below is an
    // unbounded stall with zero frame advance (vkDeviceWaitIdle, pool drains, deferred
    // destroy queues), which is indistinguishable from the hang it watches for — a
    // watchdog left running here would write a multi-GB dump on every normal exit.
    HangWatchdog_Shutdown();

    // TAM teardown fix: stop admission, drain the bounded file-only queue, and
    // join tam-bc7-writer while the CRT and ThreadLedger are still alive. This
    // is the only call between watchdog and ledger shutdown. The drain has a
    // finite deadline and terminates loudly rather than strand the machine if
    // filesystem IO never returns. No Vulkan resource is touched by this writer.
    tam::shutdown();

    // LG1: stop + JOIN the ledger census thread for the same reason and in the same
    // position as the watchdog above — it writes to stdout and samples every process
    // thread, and a thread doing either while the CRT and the thread population are being
    // torn down is the banked post-shutdown AV class. Before the engine thread stops, so a
    // boundary that lands during teardown is drained rather than abandoned.
    ThreadLedger_Shutdown();

    // [ENGTHR] stop the engine frame thread FIRST — no frame body may run while
    // Vulkan objects are being destroyed below.
    engineThreadStop();

    // S40 Phase 3 RCA: VRAM spot-sample at pre-shutdown.
    logVRAMSpotSample("END");

    // BLINK-CATCHER: release the ring's staging images/buffers after the engine thread has
    // stopped (no frame body can be recording into them) and before the device goes away.
    blink::Shutdown(_ctx.device);

    if (_ctx.device != VK_NULL_HANDLE) {
        VkResult shadowIdle=rp977::traceShutdownIdle(_ctx.device,[&](){return ladder_gpu::device_wait_idle(_ctx.device);});
        _shadowTickets.idle(shadowIdle==VK_SUCCESS);
        if (shadowIdle==VK_SUCCESS) _shadowCurrentSource.reset();
    }

    // Vector 1 (a): drain + delete TextureManager + VBManager singletons
    // owned by renderer_api.cpp. Must run BEFORE _resources.cleanup() (so
    // TextureManager's ResourceManager pointer is severed before RM is
    // destroyed) and BEFORE vkDestroyDevice (so VBManager's
    // processDeferredDestroys can still touch live Vulkan handles).
    Renderer_CleanupSingletons();

    // P11 Step 5: UI renderer
    _uiRenderer.shutdown();

    // M8: ImGui
    _overlay.cleanup();

    // Render graph
    _renderGraph.cleanup();

    // P5c: Terrain
    _terrain.cleanup();

    // M10: IBL resources
    _reflectionOwner.cleanupAfterIdle();
    _reflectionCallerPending.reset();
    _reflectionCanPrepare.store(false);
    _reflectionNativeRevision=_reflectionSkyRevision=0;
    _reflectionSelection.cleanup();
    _ibl.cleanup();

    // Moon-texture arc (2026-07-05)
    if (_moonSampler) { vkDestroySampler(_ctx.device, _moonSampler, nullptr); _moonSampler = VK_NULL_HANDLE; }
    if (_moonView)    { vkDestroyImageView(_ctx.device, _moonView, nullptr); _moonView = VK_NULL_HANDLE; }
    if (_moonImage)   { vkDestroyImage(_ctx.device, _moonImage, nullptr); _moonImage = VK_NULL_HANDLE; }
    if (_moonMemory)  { vkFreeMemory(_ctx.device, _moonMemory, nullptr); _moonMemory = VK_NULL_HANDLE; }

    // Device is idle; release pinned combined-output atlas slots before their owner.
    _skinCombined.cleanup();
    // M6: Resource management (pools, default textures, descriptor pool, layouts, UBO)
    _resources.cleanup();

    // Shadow resources
    _farShadow.cleanup();
    _shadow.cleanup();

    // Particle system
    _particles.cleanup();

    // P-HUD: HUD resources
    for (auto& fb : _hudFramebuffers)
        if (fb != VK_NULL_HANDLE) JR_vkDestroyFramebuffer(_ctx.device, fb, nullptr);
    _hudFramebuffers.clear();
    if (_hudRenderPass != VK_NULL_HANDLE) {
        vkDestroyRenderPass(_ctx.device, _hudRenderPass, nullptr);
        _hudRenderPass = VK_NULL_HANDLE;
    }
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        if (_hudSceneUBO[i] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx.device, _hudSceneUBO[i], nullptr);
            vkFreeMemory(_ctx.device, _hudSceneUBOMemory[i], nullptr);
            _hudSceneUBO[i] = VK_NULL_HANDLE;
        }
    }

    // Deferred renderer (G-buffer, lighting, forward, legacy PBR pipeline)
    _deferred.cleanup();

    // S44: Hi-Z occlusion culling
    _hiZ.cleanup();
    _gpuDecimate.cleanup();

    // M1b-1: GPU BC7 encoder
    _bc7.cleanup();

    // Sky system
    _sky.cleanup();

    // Portal effect
    _portalEffect.cleanup();

    // GPU culling + indirect draw
    _gpuCulling.cleanup();
    _indirectDraw.cleanup();

    // Upscale
    _upscale.cleanup();

    // SSAO
    _ssao.cleanup();

    // [VOLUMETRIC V1] (no-op when it was never initialised)
    _volumetric.cleanup();

    // Ray tracing
    _rtReflections.cleanup();
    _rtShadows.cleanup();
    _rtAccel.cleanup();

    // M9: Post-processing (bloom/HDR/composite)
    _postProcess.cleanup();

    // P8a-1: Timestamp query pools
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        if (_timestampPools[i] != VK_NULL_HANDLE)
            vkDestroyQueryPool(_ctx.device, _timestampPools[i], nullptr);
    }

    // Sync (per-frame-in-flight)
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        if (_inFlightFences[i] != VK_NULL_HANDLE)
            vkDestroyFence(_ctx.device, _inFlightFences[i], nullptr);
        if (_renderFinishedSemaphores[i] != VK_NULL_HANDLE)
            vkDestroySemaphore(_ctx.device, _renderFinishedSemaphores[i], nullptr);
        if (_imageAvailableSemaphores[i] != VK_NULL_HANDLE)
            vkDestroySemaphore(_ctx.device, _imageAvailableSemaphores[i], nullptr);
    }
    for (VkSemaphore sem : _renderFinishedPerImage)
        if (sem != VK_NULL_HANDLE) vkDestroySemaphore(_ctx.device, sem, nullptr);
    _renderFinishedPerImage.clear();

    // P12e-mt: Worker command pools
    cleanupWorkerCommandPools();

    if (_ctx.commandPool != VK_NULL_HANDLE)
        vkDestroyCommandPool(_ctx.device, _ctx.commandPool, nullptr);
    if (_frameCommandPool != VK_NULL_HANDLE)
        vkDestroyCommandPool(_ctx.device, _frameCommandPool, nullptr);

    cleanupSwapchain();

    gpufx::shutdownGqwit();   // [GQWIT] its 4 KB buffer + memory, before the device goes
    if (_ctx.device != VK_NULL_HANDLE)
        vkDestroyDevice(_ctx.device, nullptr);
    ladder_gpu::engine_set_gfx_queue_lock(nullptr);   // [lane M 10-11] device gone: device_wait_idle stops taking _ctx.queueMx
    if (_ctx.surface != VK_NULL_HANDLE)
        vkDestroySurfaceKHR(_ctx.instance, _ctx.surface, nullptr);

    if (_ctx.debugMessenger != VK_NULL_HANDLE) {
        auto fn = (PFN_vkDestroyDebugUtilsMessengerEXT)
            vkGetInstanceProcAddr(_ctx.instance, "vkDestroyDebugUtilsMessengerEXT");
        if (fn) fn(_ctx.instance, _ctx.debugMessenger, nullptr);
    }
    if (_ctx.instance != VK_NULL_HANDLE)
        vkDestroyInstance(_ctx.instance, nullptr);

    fprintf(stdout, "Vulkan engine shut down.\n");
}

// ======================================================================
// Instance, Debug, Surface, Device, Swapchain, ImageViews, Depth
// ======================================================================

void VulkanEngine::initInstance() {
    VkApplicationInfo appInfo = {};
    appInfo.sType = VK_STRUCTURE_TYPE_APPLICATION_INFO;
    appInfo.pApplicationName = "SL Engine";
    appInfo.applicationVersion = VK_MAKE_VERSION(0, 6, 0);
    appInfo.pEngineName = "SL Engine";
    appInfo.engineVersion = VK_MAKE_VERSION(0, 6, 0);
    appInfo.apiVersion = VK_API_VERSION_1_2;

    std::vector<const char*> extensions = {
        VK_KHR_SURFACE_EXTENSION_NAME,
        VK_KHR_WIN32_SURFACE_EXTENSION_NAME,
    };
    std::vector<const char*> layers;

    bool wantDebugUtils = false;
    if (ENABLE_VALIDATION && isLayerAvailable("VK_LAYER_KHRONOS_validation")) {
        layers.push_back("VK_LAYER_KHRONOS_validation");
        wantDebugUtils = true;
        fprintf(stdout, "Validation layers enabled.\n");
    }
    // TDR-HUNT 2026-08-04: VK_EXT_device_address_binding_report is a DEVICE
    // extension whose reports are delivered through an INSTANCE-level debug-
    // utils messenger. The instance is created before we can query the device,
    // so debug_utils has to go on unconditionally when the instrument is wanted
    // — otherwise the messenger does not exist by the time the reports start.
    // No validation LAYER is loaded by this; only the messenger plumbing.
    if (gpufx::addrBindingWanted()) wantDebugUtils = true;
    if (wantDebugUtils) extensions.push_back(VK_EXT_DEBUG_UTILS_EXTENSION_NAME);

    VkInstanceCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO;
    ci.pApplicationInfo = &appInfo;
    ci.enabledExtensionCount = static_cast<uint32_t>(extensions.size());
    ci.ppEnabledExtensionNames = extensions.data();
    ci.enabledLayerCount = static_cast<uint32_t>(layers.size());
    ci.ppEnabledLayerNames = layers.data();

    VkDebugUtilsMessengerCreateInfoEXT debugCI = {};
    if (wantDebugUtils) {
        debugCI.sType = VK_STRUCTURE_TYPE_DEBUG_UTILS_MESSENGER_CREATE_INFO_EXT;
        debugCI.messageSeverity =
            VK_DEBUG_UTILS_MESSAGE_SEVERITY_WARNING_BIT_EXT |
            VK_DEBUG_UTILS_MESSAGE_SEVERITY_ERROR_BIT_EXT;
        debugCI.messageType =
            VK_DEBUG_UTILS_MESSAGE_TYPE_GENERAL_BIT_EXT |
            VK_DEBUG_UTILS_MESSAGE_TYPE_VALIDATION_BIT_EXT |
            VK_DEBUG_UTILS_MESSAGE_TYPE_PERFORMANCE_BIT_EXT;
        // TDR-HUNT: binding reports arrive at INFO severity under their own
        // message type. Subscribing to INFO here does NOT open the validation
        // firehose — no validation layer is loaded unless ENABLE_VALIDATION —
        // and the callback drops every INFO message that is not a binding event.
        if (gpufx::addrBindingWanted()) {
            debugCI.messageSeverity |= VK_DEBUG_UTILS_MESSAGE_SEVERITY_INFO_BIT_EXT;
            debugCI.messageType     |= VK_DEBUG_UTILS_MESSAGE_TYPE_DEVICE_ADDRESS_BINDING_BIT_EXT;
        }
        debugCI.pfnUserCallback = vulkanDebugCallback;
        ci.pNext = &debugCI;
    }

    VK_CHECK(vkCreateInstance(&ci, nullptr, &_ctx.instance));
}

void VulkanEngine::initDebugMessenger() {
    auto fn = (PFN_vkCreateDebugUtilsMessengerEXT)
        vkGetInstanceProcAddr(_ctx.instance, "vkCreateDebugUtilsMessengerEXT");
    if (!fn) return;

    VkDebugUtilsMessengerCreateInfoEXT ci = {};
    ci.sType = VK_STRUCTURE_TYPE_DEBUG_UTILS_MESSENGER_CREATE_INFO_EXT;
    ci.messageSeverity =
        VK_DEBUG_UTILS_MESSAGE_SEVERITY_WARNING_BIT_EXT |
        VK_DEBUG_UTILS_MESSAGE_SEVERITY_ERROR_BIT_EXT;
    ci.messageType =
        VK_DEBUG_UTILS_MESSAGE_TYPE_GENERAL_BIT_EXT |
        VK_DEBUG_UTILS_MESSAGE_TYPE_VALIDATION_BIT_EXT |
        VK_DEBUG_UTILS_MESSAGE_TYPE_PERFORMANCE_BIT_EXT;
    // TDR-HUNT: subscribe to the binding-report channel (see initInstance).
    if (gpufx::addrBindingWanted()) {
        ci.messageSeverity |= VK_DEBUG_UTILS_MESSAGE_SEVERITY_INFO_BIT_EXT;
        ci.messageType     |= VK_DEBUG_UTILS_MESSAGE_TYPE_DEVICE_ADDRESS_BINDING_BIT_EXT;
    }
    ci.pfnUserCallback = vulkanDebugCallback;
    VK_CHECK(fn(_ctx.instance, &ci, nullptr, &_ctx.debugMessenger));
}

void VulkanEngine::initSurface(void* windowHandle) {
    VkWin32SurfaceCreateInfoKHR ci = {};
    ci.sType = VK_STRUCTURE_TYPE_WIN32_SURFACE_CREATE_INFO_KHR;
    ci.hwnd = static_cast<HWND>(windowHandle);
    ci.hinstance = GetModuleHandle(nullptr);
    VK_CHECK(vkCreateWin32SurfaceKHR(_ctx.instance, &ci, nullptr, &_ctx.surface));
}

void VulkanEngine::initPhysicalDevice() {
    uint32_t count = 0;
    vkEnumeratePhysicalDevices(_ctx.instance, &count, nullptr);
    if (count == 0) { fprintf(stderr, "No Vulkan GPU.\n"); abort(); }

    std::vector<VkPhysicalDevice> devices(count);
    vkEnumeratePhysicalDevices(_ctx.instance, &count, devices.data());

    VkPhysicalDevice best = VK_NULL_HANDLE;
    uint32_t bestFam = 0;
    int bestScore = -1;

    for (auto& dev : devices) {
        VkPhysicalDeviceProperties props;
        vkGetPhysicalDeviceProperties(dev, &props);

        uint32_t qfCount = 0;
        vkGetPhysicalDeviceQueueFamilyProperties(dev, &qfCount, nullptr);
        std::vector<VkQueueFamilyProperties> qfProps(qfCount);
        vkGetPhysicalDeviceQueueFamilyProperties(dev, &qfCount, qfProps.data());

        for (uint32_t i = 0; i < qfCount; i++) {
            if (!(qfProps[i].queueFlags & VK_QUEUE_GRAPHICS_BIT)) continue;
            VkBool32 presentOk = VK_FALSE;
            vkGetPhysicalDeviceSurfaceSupportKHR(dev, i, _ctx.surface, &presentOk);
            if (!presentOk) continue;

            uint32_t extCount = 0;
            vkEnumerateDeviceExtensionProperties(dev, nullptr, &extCount, nullptr);
            std::vector<VkExtensionProperties> exts(extCount);
            vkEnumerateDeviceExtensionProperties(dev, nullptr, &extCount, exts.data());
            bool hasSC = false;
            for (auto& e : exts)
                if (strcmp(e.extensionName, VK_KHR_SWAPCHAIN_EXTENSION_NAME) == 0) { hasSC = true; break; }
            if (!hasSC) continue;

            int score = (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU) ? 1000 : 100;
            if (score > bestScore) { bestScore = score; best = dev; bestFam = i; }
            break;
        }
    }
    if (best == VK_NULL_HANDLE) { fprintf(stderr, "No suitable GPU.\n"); abort(); }

    _ctx.physicalDevice = best;
    _ctx.graphicsQueueFamily = bestFam;

    VkPhysicalDeviceProperties props;
    vkGetPhysicalDeviceProperties(_ctx.physicalDevice, &props);
    fprintf(stdout, "Selected GPU: %s\n", props.deviceName);

    // P8a-1: Query timestamp support
    _ctx.timestampPeriod = props.limits.timestampPeriod;
    // timestampPeriod > 0 means timestamps are supported on the graphics queue
    uint32_t qfCount2 = 0;
    vkGetPhysicalDeviceQueueFamilyProperties(_ctx.physicalDevice, &qfCount2, nullptr);
    std::vector<VkQueueFamilyProperties> qfProps2(qfCount2);
    vkGetPhysicalDeviceQueueFamilyProperties(_ctx.physicalDevice, &qfCount2, qfProps2.data());
    _ctx.timestampsSupported = (_ctx.timestampPeriod > 0.0f) &&
                                (_ctx.graphicsQueueFamily < qfCount2) &&
                                (qfProps2[_ctx.graphicsQueueFamily].timestampValidBits > 0);
    fprintf(stdout, "P8a-1: GPU timestamps %s (period=%.1f ns)\n",
            _ctx.timestampsSupported ? "supported" : "NOT supported", _ctx.timestampPeriod);

    // S40 Phase 3 RCA: detect VK_EXT_memory_budget for live VRAM accounting.
    {
        uint32_t extCount2 = 0;
        vkEnumerateDeviceExtensionProperties(_ctx.physicalDevice, nullptr, &extCount2, nullptr);
        std::vector<VkExtensionProperties> exts2(extCount2);
        vkEnumerateDeviceExtensionProperties(_ctx.physicalDevice, nullptr, &extCount2, exts2.data());
        for (auto& e : exts2) {
            if (strcmp(e.extensionName, VK_EXT_MEMORY_BUDGET_EXTENSION_NAME) == 0) {
                _memoryBudgetSupported = true;
            }
            // TP device-lost arc: VK_EXT_device_fault — zero-overhead until a
            // device loss, then vkGetDeviceFaultInfoEXT names the fault class
            // (page fault address / faulting shader) so intermittent TDR-vs-
            // use-after-free incidents stop being guesswork.
            if (strcmp(e.extensionName, VK_EXT_DEVICE_FAULT_EXTENSION_NAME) == 0) {
                _deviceFaultSupported = true;
            }
            // TDR-HUNT 2026-08-04: device_fault gives us an address; these two
            // give us the pass and the object behind it. See gpu_forensics.h.
            if (strcmp(e.extensionName, VK_NV_DEVICE_DIAGNOSTIC_CHECKPOINTS_EXTENSION_NAME) == 0) {
                _checkpointsSupported = true;
            }
            if (strcmp(e.extensionName, VK_EXT_DEVICE_ADDRESS_BINDING_REPORT_EXTENSION_NAME) == 0) {
                _addrBindingSupported = true;
            }
            gpufx::gqwitNoteOffered(e.extensionName);   // [GQWIT] VK_AMD_buffer_marker
            // [SUBMITLAT] 2026-08-11 (STALL348 Phase 2). VK_EXT_calibrated_timestamps is
            // the ONLY way to put a GPU timestamp and a QPC timestamp on one axis. Without
            // it the submit->execution gap can only be inferred by subtraction, which is
            // exactly the inference this instrument exists to replace with a measurement.
            if (strcmp(e.extensionName, VK_EXT_CALIBRATED_TIMESTAMPS_EXTENSION_NAME) == 0) {
                _calibratedTimestampsSupported = true;
            }
            // UI gamma fix: mutable-format swapchain lets the ImGui overlay pass
            // render through a UNORM view (no double sRGB-encode). Dependencies
            // maintenance2 + image_format_list are core in 1.1/1.2 but still
            // enumerated by drivers; require all three to be safe.
            if (strcmp(e.extensionName, VK_KHR_SWAPCHAIN_MUTABLE_FORMAT_EXTENSION_NAME) == 0)
                _swapchainMutableFormatExt = true;
            if (strcmp(e.extensionName, VK_KHR_IMAGE_FORMAT_LIST_EXTENSION_NAME) == 0)
                _imageFormatListExt = true;
            if (strcmp(e.extensionName, VK_KHR_MAINTENANCE2_EXTENSION_NAME) == 0)
                _maintenance2Ext = true;
        }
        _ctx.swapchainMutableFormat = _swapchainMutableFormatExt && _imageFormatListExt && _maintenance2Ext;
        fprintf(stdout, "[UI-gamma] VK_KHR_swapchain_mutable_format %s\n",
                _ctx.swapchainMutableFormat ? "supported — overlay renders via UNORM view (correct UI colors)"
                                            : "NOT supported — UI colors will render sRGB-double-encoded (washed out)");
        fprintf(stdout, "S40 Phase 3: VK_EXT_memory_budget %s\n",
                _memoryBudgetSupported ? "supported" : "NOT supported (will use fallback heap.size for budget)");
        fprintf(stdout, "[DeviceFault] VK_EXT_device_fault %s\n",
                _deviceFaultSupported ? "supported — fault reports armed" : "NOT supported");
        fprintf(stdout, "[GPUFX] VK_NV_device_diagnostic_checkpoints %s | "
                        "VK_EXT_device_address_binding_report %s\n",
                _checkpointsSupported ? "supported" : "NOT supported",
                _addrBindingSupported ? "supported" : "NOT supported");
        fprintf(stdout, "[SUBMITLAT] VK_EXT_calibrated_timestamps %s\n",
                _calibratedTimestampsSupported
                    ? "supported — submit->execution latency will be MEASURED"
                    : "NOT supported — qlat* columns will emit -1");
    }
}

void VulkanEngine::initLogicalDevice() {
    float prio = 1.0f;
    VkDeviceQueueCreateInfo qCI = {};
    qCI.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
    qCI.queueFamilyIndex = _ctx.graphicsQueueFamily;
    qCI.queueCount = 1;
    qCI.pQueuePriorities = &prio;

    // [lane M GI2 10-10] a PRIVATE queue for the ladder builder's GPU step 5b (ladder_gpu.h; prereg
    // lanes/lane-M_PREREG_gpuint_2026-10-10.md): a compute-only family first; else queue #1 of the graphics family when
    // it has two; else none, and the builder runs its CPU path ([PIXQ1 12-17] the pixel screen reverses the first two,
    // see below). The renderer never submits to it and the builder never
    // touches graphicsQueue. One edge joins the DAG (lane M 10-11, Envy ruling): ladder_gpu::device_wait_idle holds
    // g_queueMx THEN _ctx.queueMx (vkDeviceWaitIdle syncs every queue); order g_queueMx < queueMx. Graphics 1.0, builder 0.5.
    // OPENGIRL_LADDER_GPU=0 (opt-out) requests no extra queue at all: the device is created exactly as before.
    // [PLANB lane-OP 10-15] ladder_gpu::kBuilderGpu = false does the same, in code (ladder_gpu.h).
    // [HYB3 lane-OP 10-17, Envy ruling 77a8a00a ADDENDUM 1] the queue has a second user: the decimator's GPU pixel screen
    // (ladder_gpu MODE 3, own switch kPixelGpu + opt-out OPENGIRL_PIXEL_GPU=0, memo 4.11 STEP-4 ADDENDUM A1). The queue is
    // requested when EITHER user is on; with kBuilderGpu false the cert / flip requests still get the CPU path.
    static const float kGfxBuilderPrio[2] = { 1.0f, 0.5f };
    static const float kBuilderPrio = 0.5f;
    VkDeviceQueueCreateInfo bCI = {};
    uint32_t builderQueueIndex = 0;
    const char* builderOff = "no private compute queue";
    {
        const char* lg = og_getenv("OPENGIRL_LADDER_GPU");
        const char* pg = og_getenv("OPENGIRL_PIXEL_GPU");
        const bool certFlipOn = ladder_gpu::kBuilderGpu && !(lg && lg[0] == '0' && lg[1] == '\0');
        const bool pixelOn = ladder_gpu::kPixelGpu && !(pg && pg[0] == '0' && pg[1] == '\0');
        if (!certFlipOn && !pixelOn) {
            builderOff = !ladder_gpu::kBuilderGpu ? (ladder_gpu::kPixelGpu ? "kBuilderGpu=false (off in code) + OPENGIRL_PIXEL_GPU=0"
                                                                            : "kBuilderGpu=false (off in code)")
                                                  : "OPENGIRL_LADDER_GPU=0";
        } else {
            uint32_t nf = 0;
            vkGetPhysicalDeviceQueueFamilyProperties(_ctx.physicalDevice, &nf, nullptr);
            std::vector<VkQueueFamilyProperties> fams(nf);
            vkGetPhysicalDeviceQueueFamilyProperties(_ctx.physicalDevice, &nf, fams.data());
            // [PIXQ1 lane-HPFEED 2026-12-17, Envy ruling] WHEN THE PIXEL SCREEN IS ON, the order is the other way round: queue #1
            // of the GRAPHICS family first, the compute-only family only when the graphics family has a single queue.
            // Measured (our legs, RTX 3090 + RTX 4060 Ti, the pixel screen forced on): the service on the compute-only
            // family lost the device in 11 of 130 legs, on graphics-family queue #1 in 0 of 123; frame cost inside noise.
            // The cause is not named, so the old order is kept for a device whose graphics family has one queue.
            // Cert / flip alone (pixelOn false) keeps the GI2 order above. With both switches off this block is never
            // reached, so the device is created exactly as before.
            const bool gfxHasTwo = _ctx.graphicsQueueFamily < nf && fams[_ctx.graphicsQueueFamily].queueCount >= 2;
            if (!(pixelOn && gfxHasTwo))
                for (uint32_t i = 0; i < nf; ++i)
                    if ((fams[i].queueFlags & VK_QUEUE_COMPUTE_BIT) && !(fams[i].queueFlags & VK_QUEUE_GRAPHICS_BIT) && fams[i].queueCount > 0) {
                        _ctx.builderQueueFamily = i;
                        break;
                    }
            if (_ctx.builderQueueFamily != UINT32_MAX) {
                bCI.sType = VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO;
                bCI.queueFamilyIndex = _ctx.builderQueueFamily;
                bCI.queueCount = 1;
                bCI.pQueuePriorities = &kBuilderPrio;
            } else if (gfxHasTwo) {
                _ctx.builderQueueFamily = _ctx.graphicsQueueFamily;
                builderQueueIndex = 1;
                qCI.queueCount = 2;
                qCI.pQueuePriorities = kGfxBuilderPrio;
            }
            fprintf(stdout, "[LADDER-QUEUE] builder queue: pixel=%d certFlip=%d graphicsFamily=%u graphicsFamilyQueueCount=%u -> %s\n",
                    pixelOn ? 1 : 0, certFlipOn ? 1 : 0, _ctx.graphicsQueueFamily,
                    _ctx.graphicsQueueFamily < nf ? fams[_ctx.graphicsQueueFamily].queueCount : 0u,
                    _ctx.builderQueueFamily == UINT32_MAX ? "none (CPU path)"
                    : builderQueueIndex == 1 ? "graphics family, queue index 1"
                    : pixelOn ? "compute-only family (graphics family has one queue)" : "compute-only family");
        }
    }

    // S40 Phase 3: VK_EXT_memory_budget conditionally added when supported.
    std::vector<const char*> extsVec;
    extsVec.push_back(VK_KHR_SWAPCHAIN_EXTENSION_NAME);
    if (_memoryBudgetSupported) {
        extsVec.push_back(VK_EXT_MEMORY_BUDGET_EXTENSION_NAME);
    }
    if (_deviceFaultSupported) {
        extsVec.push_back(VK_EXT_DEVICE_FAULT_EXTENSION_NAME);
    }
    // TDR-HUNT 2026-08-04: opt-outs are for A/B isolation only — these ship ON
    // so the next Event-153 captures its own cause instead of another address.
    if (_checkpointsSupported && gpufx::checkpointsWanted()) {
        extsVec.push_back(VK_NV_DEVICE_DIAGNOSTIC_CHECKPOINTS_EXTENSION_NAME);
    }
    if (gpufx::gqwitEnableMarkerExt()) {   // [GQWIT] default ON; OPENGIRL_GQWIT=0 opts out
        extsVec.push_back(VK_AMD_BUFFER_MARKER_EXTENSION_NAME);
    }
    if (_addrBindingSupported && gpufx::addrBindingWanted()) {
        extsVec.push_back(VK_EXT_DEVICE_ADDRESS_BINDING_REPORT_EXTENSION_NAME);
    }
    // [SUBMITLAT] 2026-08-11. Enabled unconditionally when present: the extension adds
    // no GPU work, no command-buffer content and no query pool -- its entire cost is one
    // vkGetCalibratedTimestampsEXT call per submit. Enabling it even under the
    // OPENGIRL_SUBMITLAT=0 opt-out keeps the two arms byte-identical in device setup, so
    // an A/B on the flag isolates the CALL, not the device configuration.
    if (_calibratedTimestampsSupported) {
        extsVec.push_back(VK_EXT_CALIBRATED_TIMESTAMPS_EXTENSION_NAME);
    }
    if (_ctx.swapchainMutableFormat) {
        extsVec.push_back(VK_KHR_SWAPCHAIN_MUTABLE_FORMAT_EXTENSION_NAME);
        extsVec.push_back(VK_KHR_IMAGE_FORMAT_LIST_EXTENSION_NAME);
        extsVec.push_back(VK_KHR_MAINTENANCE2_EXTENSION_NAME);
    }
    const char* const* exts = extsVec.data();

    // TP device-lost arc: deviceFault feature chained via pNext when available.
    VkPhysicalDeviceFaultFeaturesEXT faultFeatures = {};
    faultFeatures.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FAULT_FEATURES_EXT;
    faultFeatures.deviceFault = VK_TRUE;

    // TDR-HUNT 2026-08-04: address-binding reporting is a FEATURE, not just an
    // extension — without this the extension is enabled and silently mute.
    VkPhysicalDeviceAddressBindingReportFeaturesEXT addrBindFeatures = {};
    addrBindFeatures.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_ADDRESS_BINDING_REPORT_FEATURES_EXT;
    addrBindFeatures.reportAddressBinding = VK_TRUE;

    // P4b: Query available features for multi-draw indirect support
    VkPhysicalDeviceFeatures availableFeatures = {};
    vkGetPhysicalDeviceFeatures(_ctx.physicalDevice, &availableFeatures);

    VkPhysicalDeviceFeatures features = {};
    features.samplerAnisotropy = VK_TRUE;
    // GPU-A sampled vertex-output oracle; production specialization removes atomics.
    features.vertexPipelineStoresAndAtomics = availableFeatures.vertexPipelineStoresAndAtomics;
    if (skinCombinedOracle() && !features.vertexPipelineStoresAndAtomics) {
        fprintf(stderr, "[SKIN-COMBINED] oracle requires vertexPipelineStoresAndAtomics\n");
        abort();
    }

    // Growable atlases preserve their VkBuffer/offset identities by appending
    // backing pages. Require residency too: sparseBinding alone forbids holes.
    uint32_t sparseQueueN=0;
    vkGetPhysicalDeviceQueueFamilyProperties(_ctx.physicalDevice,&sparseQueueN,nullptr);
    std::vector<VkQueueFamilyProperties> sparseQueues(sparseQueueN);
    vkGetPhysicalDeviceQueueFamilyProperties(_ctx.physicalDevice,&sparseQueueN,sparseQueues.data());
    _ctx.sparseAtlasSupported = atlasGrowEnabled() && _memoryBudgetSupported
        && availableFeatures.sparseBinding && availableFeatures.sparseResidencyBuffer
        && _ctx.graphicsQueueFamily<sparseQueueN
        && (sparseQueues[_ctx.graphicsQueueFamily].queueFlags&VK_QUEUE_SPARSE_BINDING_BIT);
    if (_ctx.sparseAtlasSupported) {
        features.sparseBinding=VK_TRUE;features.sparseResidencyBuffer=VK_TRUE;
    }
    fprintf(stdout,"[ATLAS-GROW] enabled=%d sparseSupported=%d queue=%u\n",
            atlasGrowEnabled(),_ctx.sparseAtlasSupported,_ctx.graphicsQueueFamily);

    // Enable multi-draw indirect if both features are available
    if (availableFeatures.multiDrawIndirect && availableFeatures.drawIndirectFirstInstance) {
        features.multiDrawIndirect = VK_TRUE;
        features.drawIndirectFirstInstance = VK_TRUE;
        _supportsMultiDrawIndirect = true;
        fprintf(stdout, "P4b: Multi-draw indirect enabled.\n");
    } else {
        _supportsMultiDrawIndirect = false;
        fprintf(stdout, "P4b: Multi-draw indirect NOT available, using P4 fallback.\n");
    }

    // v2 Phase 2A.4: fragmentStoresAndAtomics required for composite.frag's
    // atomicAdd into _hoverPixelCounterSSBO. AMD's RADV is permissive about
    // undeclared device features (which is why the AMD GREEN PASS worked
    // without this enable); NVIDIA's proprietary driver is strict. Universally
    // available on every modern desktop/iGPU per Vulkan capabilities database.
    if (availableFeatures.fragmentStoresAndAtomics) {
        features.fragmentStoresAndAtomics = VK_TRUE;
        fprintf(stdout, "v2 Phase 2A.4: fragmentStoresAndAtomics enabled.\n");
    } else {
        fprintf(stderr, "[hover] fragmentStoresAndAtomics unavailable on this device "
                        "— composite-frag atomic counter will silently no-op or fail validation.\n");
    }

    // Wave 5a Finding #3 [HARDENING-FROM-SWARM-WAVE-5] (2026-05-19):
    // independentBlend required for deferred_renderer.cpp:397 which sets
    // VK_COLOR_COMPONENT_R_BIT on MRT slot 4 (mesh-hash) while other slots
    // use RGBA writeMask. AMD's RADV is permissive about per-attachment
    // colorWriteMask differing without independentBlend enabled; NVIDIA's
    // proprietary driver is STRICT — would emit validation errors or
    // undefined behavior. Universally available on every modern GPU.
    if (availableFeatures.independentBlend) {
        features.independentBlend = VK_TRUE;
        fprintf(stdout, "Wave 5a fix: independentBlend enabled "
                        "(required by MRT slot 4 per-attachment writeMask).\n");
    } else {
        fprintf(stderr, "[oracle] independentBlend unavailable on this device "
                        "— MRT slot 4 R-bit-only writeMask may produce undefined "
                        "behavior on strict drivers (NVIDIA).\n");
    }

    // BC7: enable the core textureCompressionBC feature and verify the SRGB block format is sampleable.
    if (availableFeatures.textureCompressionBC) {
        features.textureCompressionBC = VK_TRUE;
        VkFormatProperties bc7fp = {};
        vkGetPhysicalDeviceFormatProperties(_ctx.physicalDevice, VK_FORMAT_BC7_SRGB_BLOCK, &bc7fp);
        if (bc7fp.optimalTilingFeatures & VK_FORMAT_FEATURE_SAMPLED_IMAGE_BIT) {
            if (og_getenv("OPENGIRL_BC7_DISABLE") != nullptr) {
                _supportsBC7 = false;
                fprintf(stdout, "[BC7] BC7_SRGB_BLOCK sampleable but DISABLED via OPENGIRL_BC7_DISABLE -> RGBA path.\n");
            } else {
                _supportsBC7 = true;
                fprintf(stdout, "[BC7] textureCompressionBC enabled; BC7_SRGB_BLOCK sampleable -> BC7 textures available.\n");
            }
        } else {
            fprintf(stdout, "[BC7] textureCompressionBC present but BC7_SRGB_BLOCK not sampleable -> RGBA fallback.\n");
        }
    } else {
        fprintf(stdout, "[BC7] textureCompressionBC unavailable on this device -> RGBA fallback.\n");
    }

    // Features2 migration (2026-07-12, BYTE-INERT commit — bisects apart from any
    // feature-enabling rung). The legacy 1.0 `pEnabledFeatures` path cannot enable
    // 1.1/1.2 features (descriptor-indexing class); this carries the SAME 1.0
    // feature set in features2.features (bitwise-unchanged) and chains EMPTY
    // Vulkan11/12Features structs (every member FALSE ⇒ zero behavior change).
    // The fault-features struct re-homes into the same chain (was the sole pNext).
    // Later rungs flip individual members of features11/features12 ONLY after a
    // vkGetPhysicalDeviceFeatures2 support query.
    VkPhysicalDeviceVulkan11Features features11 = {};
    features11.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_1_FEATURES;
    VkPhysicalDeviceVulkan12Features features12 = {};
    features12.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES;
    features11.pNext = &features12;
    if (_deviceFaultSupported) features12.pNext = &faultFeatures;
    // Chain the address-binding feature behind the fault feature (or directly on
    // features12 when device_fault is absent) so neither link is ever dropped.
    if (_addrBindingSupported && gpufx::addrBindingWanted()) {
        if (_deviceFaultSupported) faultFeatures.pNext = &addrBindFeatures;
        else                       features12.pNext    = &addrBindFeatures;
    }
    VkPhysicalDeviceFeatures2 features2 = {};
    features2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
    features2.features = features;   // the exact 1.0 set built above
    features2.pNext = &features11;

    // [SKMERGE-XMAT] sampler-array indexing feature enables — support-queried:
    //   floor:  shaderSampledImageArrayDynamicIndexing (1.0 core) — plain-dynamic
    //           frag variant, feature-less-device fallback ONLY (contested-spec
    //           per the MDI invocation-group reading; BoxName merge-bar policy).
    //   belt:   shaderSampledImageArrayNonUniformIndexing (1.2) — nonuniformEXT
    //           variant, PRIMARY wherever supported.
    // Neither supported ⇒ _xmat*Supported stay false ⇒ SKMERGE_XMAT auto-OFF.
    {
        VkPhysicalDeviceVulkan12Features q12 = {};
        q12.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_VULKAN_1_2_FEATURES;
        VkPhysicalDeviceFeatures2 q2 = {};
        q2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_FEATURES_2;
        q2.pNext = &q12;
        vkGetPhysicalDeviceFeatures2(_ctx.physicalDevice, &q2);
        if (q2.features.shaderSampledImageArrayDynamicIndexing) {
            features2.features.shaderSampledImageArrayDynamicIndexing = VK_TRUE;
            _xmatDynIndexSupported = true;
        }
        if (q12.shaderSampledImageArrayNonUniformIndexing) {
            features12.shaderSampledImageArrayNonUniformIndexing = VK_TRUE;
            _xmatNonUniformSupported = true;
        }
        fprintf(stdout, "[SKMERGE-XMAT] sampler-array indexing: dynamic=%d nonUniform=%d\n",
                _xmatDynIndexSupported ? 1 : 0, _xmatNonUniformSupported ? 1 : 0);

        /* CHUNKASYNC (R73 / TXSPLIT rung 2b, 2026-08-19). The async chunk-upload
         * path replaces the per-chunk vkWaitForFences at resource_manager.cpp:5712
         * with a TIMELINE semaphore: monotonic, never destroyed mid-session, and
         * waitable/queryable from any thread with no external synchronisation —
         * which is what lets hs-render gate the staging-pool recycle on engine-
         * thread submits without a fence-lifetime race. Support-queried exactly as
         * the comment above this chain requires; unsupported ⇒ the chunk loop keeps
         * its synchronous waits. Gated on the flag so OPENGIRL_CHUNK_ASYNC=0 is a
         * true control arm (identical device, identical feature set as before). */
        if (chunkasync::wanted() && q12.timelineSemaphore) {
            features12.timelineSemaphore = VK_TRUE;
            _ctx.timelineSemaphoreEnabled = true;
        }
        fprintf(stdout, "[CHUNKASYNC] timelineSemaphore: wanted=%d supported=%d enabled=%d\n",
                chunkasync::wanted() ? 1 : 0, q12.timelineSemaphore ? 1 : 0,
                _ctx.timelineSemaphoreEnabled ? 1 : 0);
    }

    VkDeviceCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO;
    const VkDeviceQueueCreateInfo qCIs[2] = { qCI, bCI };
    ci.queueCreateInfoCount = (bCI.sType == VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO) ? 2u : 1u;   // [lane M GI2] + builder family
    ci.pQueueCreateInfos = qCIs;
    ci.enabledExtensionCount = static_cast<uint32_t>(extsVec.size());
    ci.ppEnabledExtensionNames = exts;
    ci.pEnabledFeatures = nullptr;   // features ride the pNext chain
    ci.pNext = &features2;

    VK_CHECK(vkCreateDevice(_ctx.physicalDevice, &ci, nullptr, &_ctx.device));
    vkGetDeviceQueue(_ctx.device, _ctx.graphicsQueueFamily, 0, &_ctx.graphicsQueue);
    if (_ctx.builderQueueFamily != UINT32_MAX)
        vkGetDeviceQueue(_ctx.device, _ctx.builderQueueFamily, builderQueueIndex, &_ctx.builderQueue);
    ladder_gpu::engine_publish(_ctx.physicalDevice, _ctx.device, _ctx.builderQueueFamily, _ctx.builderQueue, builderOff);   // [lane M GI2]
    ladder_gpu::engine_set_gfx_queue_lock(&_ctx.queueMx);   // [lane M 10-11] device_wait_idle: g_queueMx, then this (ladder_gpu.h)
    ladder_pool::set_load_window_hook(&ladder_gpu::set_load_window);   // [lane M GI2 r5] lane-LB's [LOAD-WINDOW] edges -> the slice

    // TDR-HUNT 2026-08-04: arm the two forensics instruments the moment the
    // device exists — the fault class we are hunting has fired as early as
    // frame ~264, so there is no "warm up first" window to wait for.
    gpufx::initCheckpoints(_ctx.device, _checkpointsSupported);
    gpufx::initAddressBinding(_addrBindingSupported);
    {   // [OQWIT 2026-12-15] the builder's compute-only family marks the same page: CONCURRENT sharing when it exists
        const uint32_t oqFams[2] = { _ctx.graphicsQueueFamily, _ctx.builderQueueFamily };   // UINT32_MAX = no builder queue
        gpufx::initGqwit(_ctx.physicalDevice, _ctx.device, oqFams, 2);
    }
    if (uafStampsEnabled()) {
        s_uafEngine = this;
        g_uafPollCompleted = &uafPollCompletedThunk;
    }
    if (uafWitnessEnabled())
        fprintf(stdout, "[UAF-WIT] image-pool UAF witness ARMED (opt-out OPENGIRL_UAF_WITNESS=0)\n");
    fprintf(stdout, "[UAF-FIX] retire-gated texture destroy %s (opt-out OPENGIRL_TEX_RETIRE_GATE=0)\n",
            retireGateEnabled() ? "ON" : "OFF");

    // [SUBMITLAT] 2026-08-11. Resolve the entry point and the opt-out exactly once, here,
    // where the device has just been created and exactly one thread exists. Doing it lazily
    // at first use would put a getenv + vkGetDeviceProcAddr on a path the render thread and
    // the engine thread both reach. A driver may advertise the extension and still hand back
    // a null pfn; that is a supported outcome, not an error -- the instrument reports -1.
    if (_calibratedTimestampsSupported) {
        // Both time domains must be ENUMERATED as calibrateable before we may name them.
        // Passing a domain the implementation did not advertise is a spec violation, not a
        // graceful failure -- vkGetCalibratedTimestampsEXT is free to return garbage or
        // trip a validation error rather than an error code. Checking is what makes the
        // "degrade to -1" path a real degradation instead of undefined behaviour. DEVICE +
        // QUERY_PERFORMANCE_COUNTER are both standard on Windows, so this is a guard, not
        // an expected branch -- but a guard on the assumption the whole instrument rests on.
        auto pfnDomains = reinterpret_cast<PFN_vkGetPhysicalDeviceCalibrateableTimeDomainsEXT>(
            vkGetInstanceProcAddr(_ctx.instance, "vkGetPhysicalDeviceCalibrateableTimeDomainsEXT"));
        bool haveDevice = false, haveQpc = false;
        if (pfnDomains) {
            uint32_t domainCount = 0;
            if (pfnDomains(_ctx.physicalDevice, &domainCount, nullptr) == VK_SUCCESS && domainCount) {
                std::vector<VkTimeDomainEXT> domains(domainCount);
                if (pfnDomains(_ctx.physicalDevice, &domainCount, domains.data()) == VK_SUCCESS) {
                    for (uint32_t i = 0; i < domainCount; ++i) {
                        if (domains[i] == VK_TIME_DOMAIN_DEVICE_EXT) haveDevice = true;
                        if (domains[i] == VK_TIME_DOMAIN_QUERY_PERFORMANCE_COUNTER_EXT) haveQpc = true;
                    }
                }
            }
        }
        if (!haveDevice || !haveQpc) {
            fprintf(stderr, "[SUBMITLAT] calibrateable domains missing (device=%d qpc=%d) "
                            "— qlat* columns will emit -1\n", haveDevice ? 1 : 0, haveQpc ? 1 : 0);
            _calibratedTimestampsSupported = false;
        }
    }
    if (_calibratedTimestampsSupported) {
        _pfnGetCalibratedTimestamps = reinterpret_cast<PFN_vkGetCalibratedTimestampsEXT>(
            vkGetDeviceProcAddr(_ctx.device, "vkGetCalibratedTimestampsEXT"));
        if (!_pfnGetCalibratedTimestamps) {
            fprintf(stderr, "[SUBMITLAT] extension present but vkGetCalibratedTimestampsEXT "
                            "not resolvable — qlat* columns will emit -1\n");
            _calibratedTimestampsSupported = false;
        }
    }
    {
        // Opt-OUT only (project hard rule: features ship default-ON).
        const char* optOut = og_getenv("OPENGIRL_SUBMITLAT");
        _submitLatEnabled = !(optOut && optOut[0] == '0');
    }
    {
        // [HIZNP] oracle + per-frame heartbeat: LEG-ONLY debug instrument, default OFF,
        // OPENGIRL_HIZNP=1 arms it. Resolved HERE, before the first frame, because the
        // lazy [HIZNP] INIT block runs only at the first in-world cull pass: with the old
        // header default (true) every splash/menu frame printed + fflushed a line even
        // under OPENGIRL_HIZNP=0 (2026-12-14 BoxName, 82fa87501: 3,266 lines before login).
        // With =1 the output is the same as the old default-armed build, menu frames included.
        const char* arm = og_getenv("OPENGIRL_HIZNP");
        _hizNPArmed = (arm && arm[0] == '1');
    }
    fprintf(stdout, "[SUBMITLAT] %s | opt-out=OPENGIRL_SUBMITLAT=0 | "
                    "cost = 1 vkGetCalibratedTimestampsEXT + 2 QPC reads per frame, "
                    "no GPU work, TIMESTAMP_COUNT unchanged\n",
            (_calibratedTimestampsSupported && _submitLatEnabled)
                ? "ARMED — submit->execution gap is measured"
                : (_submitLatEnabled ? "OFF (extension unavailable) — qlat* emit -1"
                                     : "OFF (OPENGIRL_SUBMITLAT=0) — qlat* emit -1"));
    fflush(stdout);
}

void VulkanEngine::initRenderGraph() {
    _renderGraph.init(_ctx.device, _ctx.physicalDevice, _ctx.graphicsQueueFamily);
    fprintf(stdout, "Render graph initialized.\n");
}

// ======================================================================
// P12e-mt: Worker thread command pools for parallel cmd recording
// ======================================================================

void VulkanEngine::initWorkerCommandPools() {
    // This runs on the render/main thread during engine init — name it for the ledger.
    // (The Haskell render thread may later refine this to "hs-render" at its boot.)
    ThreadLedger_RegisterThisThread("render-main");

    // C3 2026-08-13: sized by the ONE authority (job_system.h PoolSizing).
    // Pre-C3: min(hardware_concurrency()-1, MT_MAX_WORKERS) off a local hw==0
    // fallback of 4. Reserve 1 thread for main, rest for workers, capped by
    // MT_MAX_WORKERS — the authority reproduces that exactly and additionally
    // REPORTS when the cap binds, which it does on any box with >8 physical cores.
    // MT_MAX_WORKERS is a compile-time bound on _workerCmdState[][], so it is NOT
    // raised here; the authority mirrors its value and this assert is what keeps
    // the mirror honest.
    static_assert(MT_MAX_WORKERS == 8,
                  "C3: job_system.cpp mirrors MT_MAX_WORKERS as kMtMaxWorkersMirror=8; "
                  "change both together or the [POOLSIZE] line lies about the ceiling");
    _mtWorkerCount = pool_sizing().vkCmdWorkers;
    if (_mtWorkerCount < 1) _mtWorkerCount = 1;
    if (_mtWorkerCount > MT_MAX_WORKERS) _mtWorkerCount = MT_MAX_WORKERS;
    pool_sizing_report_actual(PSR_VKCMD, _mtWorkerCount);

    // [PARREC] Parallel command recording is a SHIPPED, DEFAULT-ON feature: the
    // render-pass contents of each frame are recorded into per-worker secondary
    // command buffers on `_mtWorkerCount` worker threads (each owns its own
    // VkCommandPool per Vulkan spec), then executed in sorted order on the primary.
    // This is the endFrame/record-stage pipelining lever. It has been on since the
    // engine import but was UNLABELED (no startup print, no opt-out, no sanity
    // counter) — the classic "working feature that rots because nobody remembers
    // it's there" trap. Opt-out only: OPENGIRL_ENGINE_PARREC=0 forces the serial
    // path (single-thread _renderGraph.execute) for A/B and RenderDoc bisection.
    // NOTE: this is a DIFFERENT flag from g_rendererParallelMode (renderer_api.cpp),
    // which is only a resource-API lock-enable and does NOT gate this path.
    if (!_mtParEnvChecked) {
        const char* parOptOut = og_getenv("OPENGIRL_ENGINE_PARREC");
        if (parOptOut && parOptOut[0] == '0') {
            _mtCommandRecording = false;
        }
        _mtParEnvChecked = true;
    }

    // [PARREC-FIX 2026-12-11] size the per-worker secondaries so the frame total covers the pass
    // budget (vk_engine.h). 6+ workers: 4, unchanged.
    {
        uint32_t perWorker = (MT_RP_PASS_BUDGET + _mtWorkerCount - 1) / _mtWorkerCount;
        if (perWorker < MT_SECONDARIES_PER_WORKER) perWorker = MT_SECONDARIES_PER_WORKER;
        if (perWorker > MT_SECONDARY_CAP) perWorker = MT_SECONDARY_CAP;
#ifdef BG_DEV_TOOLS
        // DEV FLAVOR ONLY: force a per-worker count (e.g. 4 on 3 workers) to make a shortfall
        // and exercise the Phase-4 inline fallback. Never compiled into a user DLL.
        if (const char* pw = og_getenv("OPENGIRL_PARREC_PER_WORKER")) {
            const int n = std::atoi(pw);
            if (n >= 1 && n <= static_cast<int>(MT_SECONDARY_CAP)) {
                fprintf(stdout, "[PARREC] ***** PER_WORKER FORCE - DIAGNOSTIC ***** OPENGIRL_PARREC_PER_WORKER=%d "
                                "(sized %u)\n", n, perWorker);
                perWorker = static_cast<uint32_t>(n);
            } else {
                fprintf(stdout, "[PARREC] PER_WORKER FORCE REFUSED: OPENGIRL_PARREC_PER_WORKER=\"%s\" not in 1..%u\n",
                        pw, MT_SECONDARY_CAP);
            }
        }
#endif
        _mtSecPerWorker = perWorker;
    }

    fprintf(stdout, "[MT-CMD] Initializing %u worker command pools (%u hw threads detected)\n",
            _mtWorkerCount, pool_sizing().logicalEff);
    fprintf(stdout, "[PARREC] parallel command recording %s | workers=%u | secondaries/worker=%u | opt-out=OPENGIRL_ENGINE_PARREC=0\n",
            _mtCommandRecording ? "ON" : "OFF(serial)", _mtWorkerCount, _mtSecPerWorker);
    fflush(stdout);

    // L0 (JOBSYS design 2026-08-05 §4): publish the whole sizing budget on one line,
    // here because this is the one startup path guaranteed to run once with the render
    // thread live. Idempotent internally, so a second call is harmless.
    job_budget_publish();

    // C3: the sizing authority's own line, beside the budget line it supersedes.
    // [JOBSYS] stays: it prints the LEGACY expressions and their file:line anchors,
    // which is what makes a legacy-arm leg readable without a code read. [POOLSIZE]
    // prints what the authority decided and what it implies.
    pool_sizing_publish();

    for (uint32_t frame = 0; frame < MAX_FRAMES_IN_FLIGHT; frame++) {
        for (uint32_t w = 0; w < _mtWorkerCount; w++) {
            // Each worker gets its own command pool (Vulkan spec: pools are not thread-safe)
            VkCommandPoolCreateInfo ci = {};
            ci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
            ci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
            ci.queueFamilyIndex = _ctx.graphicsQueueFamily;
            VK_CHECK(vkCreateCommandPool(_ctx.device, &ci, nullptr, &_workerCmdState[frame][w].pool));

            // Pre-allocate all secondary command buffers per pool
            VkCommandBufferAllocateInfo ai = {};
            ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
            ai.commandPool = _workerCmdState[frame][w].pool;
            ai.level = VK_COMMAND_BUFFER_LEVEL_SECONDARY;
            ai.commandBufferCount = _mtSecPerWorker;
            VK_CHECK(vkAllocateCommandBuffers(_ctx.device, &ai, _workerCmdState[frame][w].cmdBuffers));
            _workerCmdState[frame][w].cmdBufferCount = _mtSecPerWorker;
        }
    }

    // Start worker threads
    _workerShutdown.store(false);
    for (uint32_t w = 0; w < _mtWorkerCount; w++) {
        _workerThreads.emplace_back(&VulkanEngine::workerThreadFunc, this, w);
    }
}

void VulkanEngine::cleanupWorkerCommandPools() {
    // Signal worker threads to shut down
    {
        std::lock_guard<std::mutex> lock(_workerMtx);
        _workerShutdown.store(true);
    }
    _workerCV.notify_all();

    for (auto& t : _workerThreads) {
        if (t.joinable()) t.join();
    }
    _workerThreads.clear();

    // Destroy command pools (this also frees the command buffers)
    for (uint32_t frame = 0; frame < MAX_FRAMES_IN_FLIGHT; frame++) {
        for (uint32_t w = 0; w < _mtWorkerCount; w++) {
            if (_workerCmdState[frame][w].pool != VK_NULL_HANDLE) {
                vkDestroyCommandPool(_ctx.device, _workerCmdState[frame][w].pool, nullptr);
                _workerCmdState[frame][w].pool = VK_NULL_HANDLE;
                memset(_workerCmdState[frame][w].cmdBuffers, 0, sizeof(_workerCmdState[frame][w].cmdBuffers));
                _workerCmdState[frame][w].cmdBufferCount = 0;
            }
        }
    }
}

// L0 (JOBSYS design 2026-08-05): publish per-worker parallel-command-recording RECEIPT.
// Rides the thread ledger's window cadence (same env knobs) so [PARREC-WORK] lands in
// the same log neighbourhood as the [THREAD-LEDGER] rows it explains. Reading a row of
// zeros for workers k..7 is the direct answer to "do the 8 parrec threads get work" —
// and it is an answer the CPU ranking alone cannot give, because an idle worker parked
// on a condition variable burns no cycles and therefore never enters the top-16.
void VulkanEngine::parrecCensusTick(uint64_t frameCount) {
    static const uint64_t s_every = [] {
        const char* e = og_getenv("OPENGIRL_THREAD_LEDGER_EVERY");
        long n = (e && *e) ? strtol(e, nullptr, 10) : 600;
        return (uint64_t)((n > 0) ? n : 600);
    }();
    static const bool s_on = [] {
        const char* e = og_getenv("OPENGIRL_THREAD_LEDGER");
        return !(e && e[0] == '0');
    }();
    if (!s_on || frameCount == 0 || (frameCount % s_every) != 0) return;

    uint64_t total = 0;
    uint32_t idle  = 0;
    for (uint32_t w = 0; w < _mtWorkerCount && w < MT_MAX_WORKERS; ++w) {
        total += _parrecItemsRecv[w];
        if (_parrecItemsRecv[w] == 0) ++idle;
    }
    fprintf(stdout, "[PARREC-WORK] f=%llu workers=%u recorded=%llu idleWorkers=%u perWorker:",
            (unsigned long long)frameCount, _mtWorkerCount,
            (unsigned long long)total, idle);
    for (uint32_t w = 0; w < _mtWorkerCount && w < MT_MAX_WORKERS; ++w) {
        fprintf(stdout, " w%u=%llu", w, (unsigned long long)_parrecItemsRecv[w]);
        _parrecItemsRecv[w] = 0;
    }
    fprintf(stdout, " | rpExpected=%u secDispatched=%u\n",
            _mtRpExpectedLast, _mtSecRecordedLast);
    fflush(stdout);
}

void VulkanEngine::workerThreadFunc(uint32_t threadIndex) {
    // Set thread name for debugging + the thread-ledger Toolhelp snapshot.
    char threadName[64];
    snprintf(threadName, sizeof(threadName), "vk-cmd-worker-%u", threadIndex);
    ThreadLedger_RegisterThisThread(threadName);

    while (true) {
        // Wait for work assigned to this specific thread
        {
            std::unique_lock<std::mutex> lock(_workerMtx);
            _workerCV.wait(lock, [this, threadIndex] {
                if (_workerShutdown.load()) return true;
                // Check if any work items are assigned to us and ready
                for (uint32_t i = 0; i < _workItems.size(); i++) {
                    if (_workItems[i].ready && _workItems[i].assignedWorker == threadIndex) {
                        return true;
                    }
                }
                return false;
            });
        }

        if (_workerShutdown.load()) return;

        // Process ALL work items assigned to this thread (a worker may have multiple
        // if there are more passes than workers — they all use this thread's pool)
        while (true) {
            uint32_t myItemIndex = UINT32_MAX;
            {
                std::lock_guard<std::mutex> lock(_workerMtx);
                for (uint32_t i = 0; i < _workItems.size(); i++) {
                    if (_workItems[i].ready && _workItems[i].assignedWorker == threadIndex) {
                        _workItems[i].ready = false; // claim it
                        myItemIndex = i;
                        break;
                    }
                }
            }

            if (myItemIndex == UINT32_MAX) break; // no more items for this thread

            // Record the secondary command buffer.
            // IMPORTANT: This thread owns the command pool, so recording is thread-safe.
            auto& item = _workItems[myItemIndex];
            VkCommandBuffer sec = item.secondary;
#ifdef JOINT_NATIVE_RECORDER
            jr::ContextScope jointWorkerScope;
            JR_HOOK(if(_bodyFrameJob)jr::enterJob(_bodyFrameJob->frameStamp,_bodyFrameJob->frameSlot);else JointRecorder_ClearContext());
#endif


            VkCommandBufferInheritanceInfo inheritance = {};
            inheritance.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_INHERITANCE_INFO;
            inheritance.renderPass = item.renderPass;
            inheritance.subpass = item.subpass;
            inheritance.framebuffer = item.framebuffer;

            VkCommandBufferBeginInfo beginInfo = {};
            beginInfo.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
            beginInfo.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
            if (item.renderPass != VK_NULL_HANDLE) {
                beginInfo.flags |= VK_COMMAND_BUFFER_USAGE_RENDER_PASS_CONTINUE_BIT;
            }
            beginInfo.pInheritanceInfo = &inheritance;

            VkResult res = vkBeginCommandBuffer(sec, &beginInfo);
            if (res == VK_SUCCESS) {
                if (item.callback) {
                    item.callback(sec);
                }
                vkEndCommandBuffer(sec);
            } else {
                fprintf(stderr, "[MT-CMD] Worker %u: vkBeginCommandBuffer failed (%d)\n",
                        threadIndex, (int)res);
            }

            // Mark done
            {
                std::lock_guard<std::mutex> lock(_workerMtx);
                item.done = true;
                _workItemsDone.fetch_add(1);
                // L0 receipt census: one non-atomic increment under a lock we already hold.
                if (threadIndex < MT_MAX_WORKERS) ++_parrecItemsRecv[threadIndex];
            }
            _workerDoneCV.notify_all();
        }
    }
}

void VulkanEngine::initCommandPool() {
    VkCommandPoolCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
    ci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
    ci.queueFamilyIndex = _ctx.graphicsQueueFamily;
    VK_CHECK(vkCreateCommandPool(_ctx.device, &ci, nullptr, &_ctx.commandPool));
    VK_CHECK(vkCreateCommandPool(_ctx.device, &ci, nullptr, &_frameCommandPool));
}

void VulkanEngine::initCommandBuffer() {
    VkCommandBufferAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
    ai.commandPool = _frameCommandPool;
    ai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
    ai.commandBufferCount = MAX_FRAMES_IN_FLIGHT;
    VK_CHECK(vkAllocateCommandBuffers(_ctx.device, &ai, _commandBuffers));
}

void VulkanEngine::ensureRenderFinishedPerImage() {
    const size_t n = _swapchain.images().size();
    if (_renderFinishedPerImage.size() == n) return;
    /* callers: initSyncObjects (fresh device), recreateSwapchain / the lazy check at the submit sites
     * (both after a vkDeviceWaitIdle in the recreate path) -> no old semaphore is pending on the GPU. */
    for (VkSemaphore sem : _renderFinishedPerImage) if (sem) vkDestroySemaphore(_ctx.device, sem, nullptr);
    _renderFinishedPerImage.assign(n, VK_NULL_HANDLE);
    VkSemaphoreCreateInfo semCI = {};
    semCI.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
    for (size_t i = 0; i < n; i++) VK_CHECK(vkCreateSemaphore(_ctx.device, &semCI, nullptr, &_renderFinishedPerImage[i]));
    fprintf(stdout, "[Swapchain] renderFinished semaphores per IMAGE: %u\n", (unsigned)n); fflush(stdout);
}

void VulkanEngine::initSyncObjects() {
    VkSemaphoreCreateInfo semCI = {};
    semCI.sType = VK_STRUCTURE_TYPE_SEMAPHORE_CREATE_INFO;
    VkFenceCreateInfo fenceCI = {};
    fenceCI.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
    fenceCI.flags = VK_FENCE_CREATE_SIGNALED_BIT;
    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        VK_CHECK(vkCreateSemaphore(_ctx.device, &semCI, nullptr, &_imageAvailableSemaphores[i]));
        VK_CHECK(vkCreateSemaphore(_ctx.device, &semCI, nullptr, &_renderFinishedSemaphores[i]));
        VK_CHECK(vkCreateFence(_ctx.device, &fenceCI, nullptr, &_inFlightFences[i]));
    }
    ensureRenderFinishedPerImage();
}

// ======================================================================
// Scene UBO
// ======================================================================

// Moon-texture arc (2026-07-05): load moon.png (next to the exe) into a static
// RGBA8 texture and bind it at scene-set binding 12 for sky.frag. When the file
// is absent, a 1x1 TRANSPARENT texture is bound instead — the shader's per-pixel
// alpha mix then renders its procedural moon (graceful fallback, nothing breaks).
// 2026-11-16 (lane-BUG MOONPATH): the shipped kit puts moon.png beside the exe (tried first,
// unchanged); the repo keeps it only in assets/ and every other asset is read from assets/
// (the logo: Splash.hs loadArt, cwd-relative). So also try <exeDir>/assets/moon.png, then the
// cwd's assets/moon.png (run.bat starts in the repo root). No ../ candidates, so a kit that is
// missing the file still shows the procedural moon on our boxes too.
void VulkanEngine::initMoonTexture() {
    int w = 0, h = 0, ch = 0;
    const std::string candidates[3] = {getExeDir() + "/moon.png", getExeDir() + "/assets/moon.png",
                                       std::string("assets/moon.png")};
    std::string path = candidates[0];
    stbi_uc* pixels = nullptr;
    for (const std::string& c : candidates) {
        pixels = stbi_load(c.c_str(), &w, &h, &ch, 4);
        if (pixels) { path = c; break; }
    }
    const uint8_t fallback[4] = {0, 0, 0, 0};
    const uint8_t* src = pixels ? (const uint8_t*)pixels : fallback;
    if (!pixels) {
        w = 1; h = 1;
        fprintf(stdout, "[Moon] %s not found — procedural moon fallback (also tried %s, %s)\n",
                bgMaskUserPath(path).c_str(), bgMaskUserPath(candidates[1]).c_str(), bgMaskUserPath(candidates[2]).c_str());
    } else {
        fprintf(stdout, "[Moon] loaded %s (%dx%d)\n", bgMaskUserPath(path).c_str(), w, h);
    }

    VkDeviceSize size = (VkDeviceSize)w * (VkDeviceSize)h * 4;
    VkBuffer staging = VK_NULL_HANDLE; VkDeviceMemory stagingMem = VK_NULL_HANDLE;
    _ctx.createVkBuffer(size, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                        staging, stagingMem);
    void* mapped = nullptr;
    vkMapMemory(_ctx.device, stagingMem, 0, size, 0, &mapped);
    memcpy(mapped, src, (size_t)size);
    vkUnmapMemory(_ctx.device, stagingMem);
    if (pixels) stbi_image_free(pixels);

    _ctx.createImage((uint32_t)w, (uint32_t)h, VK_FORMAT_R8G8B8A8_SRGB, VK_IMAGE_TILING_OPTIMAL,
                     VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                     VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, _moonImage, _moonMemory);
    _ctx.transitionImageLayout(_moonImage, VK_FORMAT_R8G8B8A8_SRGB,
                               VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL);
    _ctx.copyBufferToImage(staging, _moonImage, (uint32_t)w, (uint32_t)h);
    _ctx.transitionImageLayout(_moonImage, VK_FORMAT_R8G8B8A8_SRGB,
                               VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
    vkDestroyBuffer(_ctx.device, staging, nullptr);
    vkFreeMemory(_ctx.device, stagingMem, nullptr);

    _moonView = _ctx.createImageView(_moonImage, VK_FORMAT_R8G8B8A8_SRGB, VK_IMAGE_ASPECT_COLOR_BIT);

    VkSamplerCreateInfo sampCI = {};
    sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    sampCI.magFilter = VK_FILTER_LINEAR;
    sampCI.minFilter = VK_FILTER_LINEAR;
    sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_LINEAR;
    sampCI.maxLod = 0.0f;
    VK_CHECK(vkCreateSampler(_ctx.device, &sampCI, nullptr, &_moonSampler));

    for (uint32_t i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        VkDescriptorImageInfo info[2] = {};
        for (auto& celestial : info) {
            celestial.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
            celestial.imageView = _moonView;
            celestial.sampler = _moonSampler;
        }
        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _sceneDescSet[i];
        write.dstBinding = 12;
        write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        write.descriptorCount = 2;
        write.pImageInfo = info;
        vkUpdateDescriptorSets(_ctx.device, 1, &write, 0, nullptr);
    }
}

// M46 parcel EEP celestial texture bridge.
// PIN_ENGINE: endFrameBody calls this only after prepareFrame has waited the
// current slot's fence.  The descriptor set selected by _currentFrame is thus
// retired, and updating binding 12 cannot race GPU reads from an older frame.
void VulkanEngine::updateCelestialTexturesForFrame() {
    const TexUUID& requestedSun = _frameSky.sunTextureId;
    const TexUUID& requestedMoon = _frameSky.moonTextureId;
    const uint32_t slot = _currentFrame;

    // NEGCTL fast path: ordinary/non-EEP skies stay on initialized descriptors
    // and do not enter the texture manager or issue a Vulkan descriptor write.
    if (requestedSun.isNull() && requestedMoon.isNull()
        && _celestialSunId[slot].isNull() && _celestialMoonId[slot].isNull()
        && _celestialSunHandle[slot] == INVALID_TEXTURE
        && _celestialMoonHandle[slot] == INVALID_TEXTURE) {
        _celestialSunReady[slot] = false;
        _celestialMoonReady[slot] = false;
        return;
    }

    TextureHandle sunHandle = requestedSun.isNull()
        ? INVALID_TEXTURE : Renderer_LookupTexture(requestedSun.data);
    TextureHandle moonHandle = requestedMoon.isNull()
        ? INVALID_TEXTURE : Renderer_LookupTexture(requestedMoon.data);
    VkImageView sunView = _resources.resolveTextureView(sunHandle, VK_NULL_HANDLE);
    VkImageView moonView = _resources.resolveTextureView(moonHandle, VK_NULL_HANDLE);
    const bool sunReady = !requestedSun.isNull() && sunView != VK_NULL_HANDLE;
    const bool moonReady = !requestedMoon.isNull() && moonView != VK_NULL_HANDLE;

    _celestialSunReady[slot] = sunReady;
    _celestialMoonReady[slot] = moonReady;
    if (requestedSun == _celestialSunId[slot]
        && requestedMoon == _celestialMoonId[slot]
        && sunHandle == _celestialSunHandle[slot]
        && moonHandle == _celestialMoonHandle[slot]) {
        return;
    }

    // PIN_ENGINE: binding 12 is a system sampler outside the material draw
    // list, so its raw views are not covered by the visible-texture stamps.
    // Match the cloud-sprite contract and keep each resident celestial asset
    // alive for the session once a frame slot starts referencing it.
    if (sunReady) Renderer_PinTexture(sunHandle);
    if (moonReady) Renderer_PinTexture(moonHandle);

    VkDescriptorImageInfo info[2] = {};
    info[0].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    info[0].imageView = moonReady ? moonView : _moonView;
    info[0].sampler = _moonSampler;
    info[1].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    info[1].imageView = sunReady ? sunView : _moonView;
    info[1].sampler = _moonSampler;
    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = _sceneDescSet[slot];
    write.dstBinding = 12;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = 2;
    write.pImageInfo = info;
    vkUpdateDescriptorSets(_ctx.device, 1, &write, 0, nullptr);

    _celestialSunId[slot] = requestedSun;
    _celestialMoonId[slot] = requestedMoon;
    _celestialSunHandle[slot] = sunHandle;
    _celestialMoonHandle[slot] = moonHandle;
}

// ── FIX 2 (2026-08-10): shadow-VP cache refresh, evaluated on the CURRENT frame ─────
// Called from endFrame() immediately after _shadowDirty is assigned (:6362), i.e. after
// updateSceneUBO() has already computed and stashed this frame's light VP and written
// the scene UBO. lightSpaceVP is the ONLY UBO field that depends on _shadowDirty, so
// re-publishing those 16 floats is exactly the whole correction. The UBO is
// persistently mapped and its command buffer is not submitted until :7585, so this is
// ordered before every GPU read — including the shadow pass that DRAWS the map with it.
//
// Post-fix, on both transitions the old ordering got wrong:
//   dirty(N-1)->clean(N): no refresh, so the UBO keeps the VP the map was drawn with.
//   clean(N-1)->dirty(N): refresh, so the map is drawn with AND sampled with VP(cam N).
void VulkanEngine::applyShadowVpCachePolicy() {
    if (!_shVpOrderInit) {
        _shVpOrderInit = true;
        const char* off = og_getenv("OPENGIRL_SHADOW_VP_ORDER");
        _shVpOrderFix = !(off && off[0] == '0');
        fprintf(stdout,
                "[SHADOW-VPFIX] INIT arm=%s — cache refresh now branches on THIS frame's "
                "_shadowDirty (:6362), not the previous frame's. OPENGIRL_SHADOW_VP_ORDER=0 "
                "retreats to the master path.\n", _shVpOrderFix ? "fix" : "retreat");
        fflush(stdout);
    }

    _shVpFixFrames++;
    // The frame class on which the old and new orderings DISAGREE. Counted on both arms:
    // it is the proof that vpMismOff==0 on the fixed arm is a real zero and not an
    // absence of opportunity.
    const bool diverged = (_shadowDirtyPrev != _shadowDirty);
    if (diverged) _shVpDiverge++;
    _shadowDirtyPrev = _shadowDirty;

    // Retreat arm: master already ran the guard inside updateSceneUBO(), bit-identically,
    // so nothing is applied here — but the counters above and the heartbeat below still
    // run, because a control arm with no instrument is not a control.
    bool republish = false;
    if (_shVpOrderFix) {
    if (_shadowDirty) {
        _cachedLightSpaceVP = _liveLightSpaceVP;
        _cachedFarLightSpaceVP = _liveFarLightSpaceVP;
        republish = true;
    } else if (_shadowVpNegCtl) {
        // [SHADOW-VP] NEGCTL — now DISCRIMINATING. V1 recorded that it was previously
        // redundant with this very defect ("it forces cached := live on exactly the
        // frames the NEGCTL targets"); with the ordering fixed, this perturbation is
        // the only thing that can make the oracle fire, so it becomes a real control.
        shadowtrig::vpNegCtlApply(_cachedLightSpaceVP.m, _liveLightSpaceVP.m);
        republish = true;
    }
    } // _shVpOrderFix

    if (republish) {
        if (void* mapped = _resources.sceneUBOMapped()) {
            SceneUBOData* u = reinterpret_cast<SceneUBOData*>(mapped);
            memcpy(u->lightSpaceVP, _cachedLightSpaceVP.m, sizeof(float) * 16);
            memcpy(u->cascadeVP[1], _cachedFarLightSpaceVP.m, sizeof(float)*16);
#ifdef JOINT_NATIVE_RECORDER
            memcpy(_jointShadowUBO,u->lightSpaceVP,64);
            jr::inputAfterWrite(1,jr::bits(_resources.sceneUBO()),mapped,sizeof(SceneUBOData));
#endif
            _shVpRepublish++;
        }
    }

    if (_shVpFixFrames > 0 && (_shVpFixFrames % 300) == 0) {
        fprintf(stdout,
                "[SHADOW-VPFIX] f=%llu arm=%s frames=%llu diverge=%llu republish=%llu "
                "dirty=%llu vpReuse=%llu vpMismOff=%llu vpMismOn=%llu\n",
                static_cast<unsigned long long>(_frameCount.load(std::memory_order_relaxed)),
                _shVpOrderFix ? "fix" : "retreat",
                static_cast<unsigned long long>(_shVpFixFrames),
                static_cast<unsigned long long>(_shVpDiverge),
                static_cast<unsigned long long>(_shVpRepublish),
                static_cast<unsigned long long>(_shDirtyFrames),
                static_cast<unsigned long long>(_shVpReuseFrames),
                static_cast<unsigned long long>(_shVpMismOff),
                static_cast<unsigned long long>(_shVpMismOn));
        fflush(stdout);
    }
}

void VulkanEngine::writeFarShadowDescriptors() {
    if (_ctx.device==VK_NULL_HANDLE || _farShadow.shadowView()==VK_NULL_HANDLE) return;
    VkDescriptorImageInfo info{};
    info.imageLayout=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    info.imageView=_farShadow.shadowView();
    info.sampler=_farShadow.shadowSampler();
    VkWriteDescriptorSet writes[MAX_FRAMES_IN_FLIGHT*2]{};
    uint32_t n=0;
    for (int i=0;i<MAX_FRAMES_IN_FLIGHT;++i) {
        for (VkDescriptorSet set : {_sceneDescSet[i],_hudDescSet[i]}) {
            if (set==VK_NULL_HANDLE) continue;
            auto& w=writes[n++]; w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            w.dstSet=set; w.dstBinding=29;
            w.descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            w.descriptorCount=1; w.pImageInfo=&info;
        }
    }
    if (n) vkUpdateDescriptorSets(_ctx.device,n,writes,0,nullptr);
#ifdef JOINT_NATIVE_RECORDER
    if (n) jr::objectRecordDescriptors(_ctx.device,n,writes,0,nullptr);
#endif
}

// ── [ATM-HOIST] CPU twin of lighting.frag / forward.frag atmSlantColumn, atmOzoneColAbove and
// atmSunTau (fp32, same operation order). Every input is frame-uniform: hKm is a constant, cosChi
// comes from light[0] or skyParam0, the rest from skyParam4/7. The shaders evaluated these three
// calls per fragment (forward: per blended layer). Not bit-identical to the GPU's exp/sqrt/rcp:
// the A/B gate for this switch is <= 1 LSB, proven by a full-frame diff.
namespace {
namespace atmhoist {
constexpr float kRPlanet = 6371.0f, kHR = 8.0f, kHM = 1.2f, kCamAlt = 0.03f;
float slantColumn(float r, float h, float cosChi, float H) {
    float X = r / H;
    float c = std::sqrt(X * 1.5707963f);
    if (cosChi >= 0.0f) {
        return H * std::exp(-h / H) * c / ((c - 1.0f) * cosChi + 1.0f);
    }
    float sinChi = std::sqrt(std::max(1.0f - cosChi * cosChi, 0.0f));
    float h0 = r * sinChi - kRPlanet;
    float x0 = (r * sinChi) / H;
    float c0 = std::sqrt(x0 * 1.5707963f);
    float upward = H * std::exp(-h / H) * c / ((c - 1.0f) * (-cosChi) + 1.0f);
    return 2.0f * c0 * H * std::exp(-std::max(h0, 0.0f) / H) - upward;
}
float ozoneColAbove(float h) {
    if (h <= 10.0f) return 15.0f;
    if (h <= 25.0f) { float d = h - 10.0f; return 15.0f - d * d / 30.0f; }
    if (h <= 40.0f) { float d = 40.0f - h; return d * d / 30.0f; }
    return 0.0f;
}
void sunTau(float hKm, float cosChi, const float sky4[4], const float sky7[4], float out[3]) {
    float r = kRPlanet + hKm;
    float sinChi2 = std::max(1.0f - cosChi * cosChi, 0.0f);
    if (cosChi < 0.0f && r * r * sinChi2 < kRPlanet * kRPlanet) {
        out[0] = out[1] = out[2] = 1e9f;
        return;
    }
    const float rBase[3] = {5.802e-3f, 13.558e-3f, 33.1e-3f};
    const float ozone[3] = {0.650e-3f, 1.881e-3f, 0.085e-3f};
    float mBetaExt = 21.0e-3f * (0.05f + 0.45f * sky4[3]) * 1.11f;
    float densGain = std::min(std::max(sky7[3] * (1.0f / 0.00018f), 0.5f), 2.0f);
    float airR = slantColumn(r, hKm, cosChi, kHR) * densGain;
    float airM = slantColumn(r, hKm, cosChi, kHM) * densGain;
    float airO = ozoneColAbove(hKm) * airR / std::max(kHR * std::exp(-hKm / kHR) * densGain, 1e-6f);
    for (int i = 0; i < 3; ++i)
        out[i] = rBase[i] * (0.5f + sky4[i] * 2.0f) * airR + mBetaExt * airM + ozone[i] * airO;
}
float cosChiOf(const float d[3]) {
    float len = std::sqrt(d[0] * d[0] + d[1] * d[1] + d[2] * d[2]);
    return d[1] / len;
}
}  // namespace atmhoist

// Fills ubo.frameAtm from the UBO's own sky fields: rgb = the direct-luminary transmittance
// (lighting.frag sunTrans / forward.frag fwdSunTrans), a = duskAmb / fwdDuskAmb. light0Dir is
// light[0]'s packed direction when it is directional, else nullptr: the shaders then take cosChi
// from THIS UBO's skyParam0. Returns the cosChi used.
float atmHoistFill(SceneUBOData& ubo, const float* light0Dir) {
    const float cosChiSun = atmhoist::cosChiOf(light0Dir ? light0Dir : ubo.skyParam0);
    float tau[3], tauNoon[3], amb[3];
    atmhoist::sunTau(atmhoist::kCamAlt, cosChiSun, ubo.skyParam4, ubo.skyParam7, tau);
    atmhoist::sunTau(atmhoist::kCamAlt, 1.0f, ubo.skyParam4, ubo.skyParam7, tauNoon);
    for (int i = 0; i < 3; ++i) ubo.frameAtm[i] = std::exp(-std::max(tau[i] - tauNoon[i], 0.0f));
    atmhoist::sunTau(25.0f, atmhoist::cosChiOf(ubo.skyParam0), ubo.skyParam4, ubo.skyParam7, amb);
    ubo.frameAtm[3] = std::exp(-amb[0]) * 0.2126f + std::exp(-amb[1]) * 0.7152f + std::exp(-amb[2]) * 0.0722f;
    return cosChiSun;
}

// [ATM-HOIST] census: the tail values per UBO source (main / hud / capture), on the source's
// first write and every 3600th after it.
void atmHoistCensus(const char* source, const SceneUBOData& ubo, float cosChiSun, uint64_t& writes) {
    if (writes++ % 3600 != 0) return;
    std::fprintf(stdout, "[ATM-HOIST] src=%s cosChiSun=%.6f frameAtm=%.7g,%.7g,%.7g dusk=%.7g\n", source,
                 double(cosChiSun), double(ubo.frameAtm[0]), double(ubo.frameAtm[1]), double(ubo.frameAtm[2]),
                 double(ubo.frameAtm[3]));
    std::fflush(stdout);
}
}  // namespace

void VulkanEngine::updateSceneUBO() {
    // P10E: Bridge viewer's EEP sky params to frame environment for PBR lighting.
    // The shim calls setSkyParams() but never setEnvironment(), so _frameEnv stays
    // at hardcoded defaults unless we bridge here. Use _frameSky sun/ambient values
    // to drive PBR directional light, shadows, and IBL ambient.
    // Nighttime detection: if sun is below horizon, use moon for scene lighting
    bool isNight = _frameSky.sunDirection[1] < 0.0f;
    if (isNight) {
        // Use moon direction for directional light
        _frameEnv.sunDirection[0] = _frameSky.moonDirection[0];
        _frameEnv.sunDirection[1] = _frameSky.moonDirection[1];
        _frameEnv.sunDirection[2] = _frameSky.moonDirection[2];
        // Moonlight: cool blue-white, much dimmer than sunlight
        static constexpr float MOON_INTENSITY = 0.4f;
        _frameEnv.sunColor[0] = 0.7f * MOON_INTENSITY;
        _frameEnv.sunColor[1] = 0.75f * MOON_INTENSITY;
        _frameEnv.sunColor[2] = 0.9f * MOON_INTENSITY;
    } else {
        _frameEnv.sunDirection[0] = _frameSky.sunDirection[0];
        _frameEnv.sunDirection[1] = _frameSky.sunDirection[1];
        _frameEnv.sunDirection[2] = _frameSky.sunDirection[2];
        // EEP sun color is scene-referred [0,1] but PBR expects HDR intensity.
        // S57: Reduced from 4.0 to 2.0 — sRGB hardware textures (S54) removed the need for
        // overcompensation. Combined with bloom threshold 1.5->1.0, FLIP improved 0.4833->0.4812.
        static constexpr float SUN_INTENSITY_SCALE = 2.0f;
        _frameEnv.sunColor[0] = _frameSky.sunlightColor[0] * SUN_INTENSITY_SCALE;
        _frameEnv.sunColor[1] = _frameSky.sunlightColor[1] * SUN_INTENSITY_SCALE;
        _frameEnv.sunColor[2] = _frameSky.sunlightColor[2] * SUN_INTENSITY_SCALE;
    }
    // EEP ambient is RGB; convert to scalar intensity via luminance for flat ambient fill.
    // Do NOT multiply by SUN_INTENSITY_SCALE — that was pushing ambient to ~0.96 which
    // caused Reinhard tonemapping to compress everything to mid-gray, killing color saturation.
    // Ambient in [0.15, 0.35] range provides gentle fill without washing out textures.
    float ambientLum = 0.2126f * _frameSky.ambientColor[0]
                     + 0.7152f * _frameSky.ambientColor[1]
                     + 0.0722f * _frameSky.ambientColor[2];
    _frameEnv.ambientIntensity = isNight ? 0.15f : ((ambientLum > 0.15f) ? ambientLum : 0.15f);

    // M6: Read camera/environment from per-frame submission state
    // P8b-2: Guard against zero sun direction (fallback to straight-down)
    Vec3 rawLightDir = {_frameEnv.sunDirection[0], _frameEnv.sunDirection[1], _frameEnv.sunDirection[2]};
    Vec3 lightDir = normalize(rawLightDir);
    if (length(lightDir) < 0.5f) lightDir = {0.0f, -1.0f, 0.0f};

    // Compute light-space view-projection for shadow mapping
    // Shadow frustum sized to draw distance — tighter frustum = finer shadow texels.
    // 48m per side at 1024 = 9.4cm/texel (S2 2026-08-01: 4.7cm at the 2048 default,
    // 2.3cm at 4096 — see opengirlShadowMapSize()).
    // Snap frustum center to 24m grid — prevents shadow flicker from texel grid
    // shifts during indoor movement. The ±48m frustum always covers ≥24m around camera.
    static constexpr float SHADOW_GRID = 24.0f;
    Vec3 sceneCenter = {
        roundf(_frameCamera.position[0] / SHADOW_GRID) * SHADOW_GRID,
        roundf(_frameCamera.position[1] / SHADOW_GRID) * SHADOW_GRID,
        roundf(_frameCamera.position[2] / SHADOW_GRID) * SHADOW_GRID
    };
    Vec3 lightPos = sceneCenter + lightDir * 100.0f;
    Mat4 lightView = mat4LookAt(lightPos, sceneCenter, {0.0f, 1.0f, 0.0f});
    Mat4 lightProj = mat4Ortho(-48.0f, 48.0f, -48.0f, 48.0f, 0.1f, 250.0f);
    Mat4 lightSpaceVP = lightProj * lightView;

    // Shadow stabilization: snap to texel boundaries to prevent shadow swimming.
    // Without this, sub-texel shadow map shifts as camera moves cause self-shadow
    // on large flat surfaces to oscillate (visible as sliding light bands on walls).
    {
        // S2: MUST follow the env tier — this snaps the light matrix to whole shadow
        // TEXELS, so a halfMap that disagreed with the allocated map would snap to the
        // wrong grid and reintroduce exactly the swimming this block exists to kill.
        const float halfMap = static_cast<float>(ShadowSystem::mapSize()) * 0.5f;
        // Origin (0,0,0) in shadow clip space = translation column of lightSpaceVP
        float texX = lightSpaceVP.m[12] * halfMap;
        float texY = lightSpaceVP.m[13] * halfMap;
        // Snap to integer texel positions
        lightSpaceVP.m[12] += (roundf(texX) - texX) / halfMap;
        lightSpaceVP.m[13] += (roundf(texY) - texY) / halfMap;
    }

    // When shadow is re-rendered this frame, cache the VP. When shadow is cached
    // (reused from previous frame), use the CACHED VP so the lighting shader's
    // shadow lookup matches the shadow map content. Without this, the shadow slides
    // as the camera moves within the 1m cache threshold.
    // FIX 2 (2026-08-10): stash the live VP for applyShadowVpCachePolicy(), which runs
    // AFTER _shadowDirty is recomputed for this frame (:6362) and is where the guard
    // below now lives. See vk_engine.h for the full mechanism + the flagged deviation.
    _liveLightSpaceVP = lightSpaceVP;
    const float reach=std::max(_shadowRangePolicy.objectEffective,_shadowRangePolicy.avatarEffective);
    const auto farProjection=distance_shadow::build(Vec3{_frameCamera.position[0],_frameCamera.position[1],_frameCamera.position[2]},lightDir,true,ShadowSystem::mapSize(),reach);
    _liveFarLightSpaceVP=farProjection.vp;
    _shadowFarHalf=farProjection.halfExtent;

    // On the FIXED arm _cachedLightSpaceVP is deliberately NOT touched here: the guard
    // at this point can only see the PREVIOUS frame's _shadowDirty. The block below is
    // the retreat path (OPENGIRL_SHADOW_VP_ORDER=0) and is master's code verbatim.
    if (!_shVpOrderFix) {
    if (_shadowDirty) {
        _cachedLightSpaceVP = lightSpaceVP;
        _cachedFarLightSpaceVP = _liveFarLightSpaceVP;
    } else if (_shadowVpNegCtl) {
        // [SHADOW-VP] SECOND NEGCTL ( 4.5): force the cached VP to the LIVE VP on
        // a reuse frame. The oracle MUST then report vpMism > 0 — "an oracle that
        // reads 0 must be proven live, not proven quiet" (arc1e  2.4). Witnessed
        // pre-bench over 1 000 VP pairs, fired 1 000/1 000
        // (engine/tests/shadow_trigger_selftest.cpp).
        //
        // This is also, deliberately, the exact perturbation the :6171-vs-:6238
        // ordering already produces by accident on the first cached frame after a
        // dirty one (PREREG D-3) — running it makes the accidental version
        // legible instead of arguable.
        shadowtrig::vpNegCtlApply(_cachedLightSpaceVP.m, lightSpaceVP.m);
    }
    } // !_shVpOrderFix

    SceneUBOData ubo{};
#ifdef MATERIAL_ORACLE_DEPTH
    _oracleDepthCamera = _frameCamera;
#endif
    memcpy(ubo.view, _frameCamera.viewMatrix, sizeof(float) * 16);
    memcpy(ubo.proj, _frameCamera.projMatrix, sizeof(float) * 16);
    ubo.cameraPos[0] = _frameCamera.position[0];
    ubo.cameraPos[1] = _frameCamera.position[1];
    ubo.cameraPos[2] = _frameCamera.position[2];
    ubo.cameraPos[3] = 0.0f;
    ubo.lightDir[0] = lightDir.x;
    ubo.lightDir[1] = lightDir.y;
    ubo.lightDir[2] = lightDir.z;
    ubo.lightDir[3] = 0.0f;
    ubo.lightColor[0] = _frameEnv.sunColor[0];
    ubo.lightColor[1] = _frameEnv.sunColor[1];
    ubo.lightColor[2] = _frameEnv.sunColor[2];
    ubo.lightColor[3] = _frameEnv.ambientIntensity;
    memcpy(ubo.lightSpaceVP, _cachedLightSpaceVP.m, sizeof(float) * 16);
    memcpy(ubo.cascadeVP[1], _cachedFarLightSpaceVP.m, sizeof(float)*16);
    ubo.shadowAtlasSize[0]=_shadowFarHalf;
    ubo.shadowAtlasSize[1]=static_cast<float>(ShadowSystem::mapSize());
    ubo.shadowAtlasSize[2]=2.0f;
#ifdef JOINT_NATIVE_RECORDER
    memcpy(_jointShadowUBO,ubo.lightSpaceVP,64);
#endif

    // M7b: Compute inverse view-projection for sky ray reconstruction
    Mat4 viewMat, projMat;
    memcpy(viewMat.m, _frameCamera.viewMatrix, sizeof(float) * 16);
    memcpy(projMat.m, _frameCamera.projMatrix, sizeof(float) * 16);
    Mat4 viewProj = projMat * viewMat;
    Mat4 invVP = mat4Inverse(viewProj);
    memcpy(ubo.invViewProj, invVP.m, sizeof(float) * 16);

    // P7a: EEP sky parameters packed into vec4s
    // P8b-2: Guard against zero sun/moon direction
    Vec3 sunDir = normalize({_frameSky.sunDirection[0], _frameSky.sunDirection[1], _frameSky.sunDirection[2]});
    if (length(sunDir) < 0.5f) sunDir = {0.0f, 1.0f, 0.0f};
    Vec3 moonDir = normalize({_frameSky.moonDirection[0], _frameSky.moonDirection[1], _frameSky.moonDirection[2]});
    if (length(moonDir) < 0.5f) moonDir = {0.0f, -1.0f, 0.0f};

    ubo.skyParam0[0] = sunDir.x;  ubo.skyParam0[1] = sunDir.y;  ubo.skyParam0[2] = sunDir.z;
    ubo.skyParam0[3] = _frameSky.sunScale;

    ubo.skyParam1[0] = moonDir.x; ubo.skyParam1[1] = moonDir.y; ubo.skyParam1[2] = moonDir.z;
    ubo.skyParam1[3] = _frameSky.moonBrightness;

    ubo.skyParam2[0] = _frameSky.sunlightColor[0]; ubo.skyParam2[1] = _frameSky.sunlightColor[1];
    ubo.skyParam2[2] = _frameSky.sunlightColor[2]; ubo.skyParam2[3] = _frameSky.gamma;

    ubo.skyParam3[0] = _frameSky.ambientColor[0]; ubo.skyParam3[1] = _frameSky.ambientColor[1];
    ubo.skyParam3[2] = _frameSky.ambientColor[2]; ubo.skyParam3[3] = _frameSky.maxY;

    ubo.skyParam4[0] = _frameSky.blueDensity[0]; ubo.skyParam4[1] = _frameSky.blueDensity[1];
    ubo.skyParam4[2] = _frameSky.blueDensity[2]; ubo.skyParam4[3] = _frameSky.hazeDensity;

    ubo.skyParam5[0] = _frameSky.blueHorizon[0]; ubo.skyParam5[1] = _frameSky.blueHorizon[1];
    ubo.skyParam5[2] = _frameSky.blueHorizon[2]; ubo.skyParam5[3] = _frameSky.hazeHorizon;

    ubo.skyParam6[0] = _frameSky.cloudColor[0]; ubo.skyParam6[1] = _frameSky.cloudColor[1];
    ubo.skyParam6[2] = _frameSky.cloudColor[2]; ubo.skyParam6[3] = _frameSky.cloudShadow;

    // PIN_ENGINE: UBO packing remains on the existing engine frame node.
    ubo.skyParam7[0] = _frameSky.glow[0]; ubo.skyParam7[1] = _frameSky.moonScale;
    ubo.skyParam7[2] = _frameSky.glow[2]; ubo.skyParam7[3] = _frameSky.densityMultiplier;

    ubo.skyParam8[0] = _frameSky.distanceMultiplier; ubo.skyParam8[1] = _frameSky.starBrightness;
    ubo.skyParam8[2] = _frameSky.cloudScale;
    // Cloud scroll time — monotonic seconds for cloud UV animation
    {
        static auto startTime = std::chrono::steady_clock::now();
        auto now = std::chrono::steady_clock::now();
        float elapsed = std::chrono::duration<float>(now - startTime).count();
        ubo.skyParam8[3] = elapsed;
#ifdef JOINT_NATIVE_RECORDER
        static_assert(sizeof(SceneUBOData)==832 && offsetof(SceneUBOData,skyParam8)+12==444,
                      "J7 shader-time input layout");
        ubo.skyParam8[3] = jr::j7ShaderTime(elapsed);
#endif
    }

    // bug-fsi-cloudy-sky 2026-05-17: cloud coverage density. Parsed by EEPParser
    // from SL cloud_pos_density1.b channel; sky.frag scales procedural cloud
    // coverage smoothstep thresholds by this value to honor sim weather state.
    ubo.skyParam9[0] = _frameSky.cloudDensity;
    // SHADOW-CONTRAST (2026-07-05, yeuph): ambient attenuation factor inside sun shadow
    // (lighting.frag/forward.frag read skyParam9.y; <=0 means OFF there). Env-tunable
    // Owner-selected direct-only shadowing: OPENGIRL_SHADOW_AMBIENT, default 1.0.
    static const float s_shadowAmbient = [](){
        const char* e = og_getenv("OPENGIRL_SHADOW_AMBIENT");
        float v = e && *e ? (float)atof(e) : 1.0f;
        if (!(v > 0.0f && v <= 1.5f)) v = 1.0f;
        std::fprintf(stdout,"[ShadowAmbient] factor=%.6f default=1\n",double(v));
        return v;
    }();
    ubo.skyParam9[1] = s_shadowAmbient;
    ubo.skyParam9[2] = _celestialSunReady[_currentFrame] ? 1.0f : 0.0f;
    ubo.skyParam9[3] = _celestialMoonReady[_currentFrame] ? 1.0f : 0.0f;

    // P7d: Water parameters packed into 5 vec4s — water-arc Phase 1 layout
    ubo.waterParam0[0] = _frameWater.waterHeight;
    ubo.waterParam0[1] = _frameWater.fogColor[0];
    ubo.waterParam0[2] = _frameWater.fogColor[1];
    ubo.waterParam0[3] = _frameWater.fogColor[2];

    ubo.waterParam1[0] = _frameWater.fogDensity;
    ubo.waterParam1[1] = _frameWater.normalScale[0];
    ubo.waterParam1[2] = _frameWater.normalScale[1];
    ubo.waterParam1[3] = _frameWater.normalScale[2];

    // P8b-2: Clamp fresnel params to sane range
    float fScale = _frameWater.fresnelScale;
    float fOffset = _frameWater.fresnelOffset;
    if (fScale < 0.0f) fScale = 0.0f;
    if (fScale > 10.0f) fScale = 10.0f;
    if (fOffset < 0.0f) fOffset = 0.0f;
    if (fOffset > 1.0f) fOffset = 1.0f;
    ubo.waterParam2[0] = fScale;
    ubo.waterParam2[1] = fOffset;
    ubo.waterParam2[2] = _frameWater.phaseTime;
    ubo.waterParam2[3] = _frameWater.blurMultiplier;

    ubo.waterParam3[0] = _frameWater.waveDir1[0];
    ubo.waterParam3[1] = _frameWater.waveDir1[1];
    ubo.waterParam3[2] = _frameWater.waveDir2[0];
    ubo.waterParam3[3] = _frameWater.waveDir2[1];

    ubo.waterParam4[0] = _frameWater.scaleAbove;
    ubo.waterParam4[1] = _frameWater.scaleBelow;
    ubo.waterParam4[2] = _frameWater.underwaterFogMod;
    ubo.waterParam4[3] = 0.0f;

    // [ATM-HOIST] light[0] exactly as updateLightSSBO (called next) packs it: synthesized from
    // _frameEnv when no lights are set, else the first light. A non-directional light[0] makes the
    // shaders take cosChi from the bound UBO's skyParam0 instead (nullptr below, and for the HUD).
    _atmLight0Directional = _frameLights.empty() || _frameLights[0].type == LightType::Directional;
    if (_atmLight0Directional) {
        const float* src = _frameLights.empty() ? _frameEnv.sunDirection : _frameLights[0].direction;
        Vec3 s = normalize({src[0], src[1], src[2]});
        _atmLight0Dir[0] = s.x; _atmLight0Dir[1] = s.y; _atmLight0Dir[2] = s.z;
    }
    const float atmCosChi = atmHoistFill(ubo, _atmLight0Directional ? _atmLight0Dir : nullptr);
    static uint64_t s_atmCensusMain = 0;
    atmHoistCensus("main", ubo, atmCosChi, s_atmCensusMain);

    memcpy(_resources.sceneUBOMapped(), &ubo, sizeof(ubo));
    JR_HOOK(jr::inputAfterWrite(1,jr::bits(_resources.sceneUBO()),_resources.sceneUBOMapped(),sizeof(ubo)));
}

// ======================================================================
// M9: Bloom post-processing settings
// ======================================================================

void VulkanEngine::setBloomSettings(const BloomSettings& settings) { _postProcess.setBloomSettings(settings); }
BloomSettings VulkanEngine::getBloomSettings() const { return _postProcess.getBloomSettings(); }

void VulkanEngine::setExposure(float exposure) { _postProcess.setExposure(exposure); }
float VulkanEngine::getExposure() const { return _postProcess.getExposure(); }

// ======================================================================
// P3: Multi-light support
// ======================================================================

void VulkanEngine::setLights(const LightData* lights, uint32_t count) {
    auto& frameLights = _engineThreadDepth == 2 ? _callerFrameInputs.frameLights : _frameLights;
    frameLights.clear();
    uint32_t n = (count < MAX_LIGHTS) ? count : MAX_LIGHTS;
    frameLights.reserve(n);
    for (uint32_t i = 0; i < n; i++) {
        frameLights.push_back(lights[i]);
    }
}

void VulkanEngine::updateLightSSBO() {
    LightBufferData buf = {};

    // [LLAW 2026-10-01] Local-light law, default ON: radius-faithful window x authored
    // intensity, projector cone + ambiance (engine/shaders/local_light.glsl, PROVISIONAL
    // until calibrated). Opt-out OPENGIRL_LOCAL_LIGHT_LAW=legacy restores the pre-LLAW
    // law and packing exactly: x2 intensity, every local light omni, params.yzw = 0.
    static const bool s_llawLegacy = [](){
        const char* e = og_getenv("OPENGIRL_LOCAL_LIGHT_LAW");
        const bool legacy = e && std::strcmp(e, "legacy") == 0;
        std::fprintf(stdout, "[LLAW] local-light law=%s (opt-out OPENGIRL_LOCAL_LIGHT_LAW=legacy)\n",
                     legacy ? "legacy" : "provisional");
        return legacy;
    }();
    // (The incident-readback diagnostic is a pipeline specialization constant, set in
    // DeferredRenderer from OPENGIRL_LIGHT_DIAG; nothing here.)
    buf._pad[0] = s_llawLegacy ? 0u : 1u;

    // [LLAW-FALLOFF 2026-11-10, lane-NF] The authored light 'falloff' (0..2). Public LSL documentation
    // (PRIM_POINT_LIGHT): falloff "acts as a modifier to a light's overall intensity value", not a decay
    // shape. So under the provisional law it is a per-light intensity GAIN g(falloff), applied below at
    // pack time: the radius window, the colour and the footprint are unchanged, no shader change. g is
    // piecewise-linear over the 4 falloff values in kFalloffAt. CALIBRATION = the tool party's rendered
    // measurement M7 (LocalDir\nf\TOOLPARTY_ASK_M7_2026-11-10.md, numbers only). FILLED 2026-11-11 from
    // M7 (data only: rendered measurements, rule C55F684A, result F559889F): falloff 1.0 is the anchor (gain
    // 1.0 = today's provisional-law brightness); the table only scales the other falloffs relative to it.
    // Default ON; opt-out OPENGIRL_LLAW_FALLOFF=0 (every light then packs exactly as before the fill).
    // The legacy law never applies it (its opt-out arm stays bit-identical).
    // Same node as the pack (PIN_ENGINE): a few flops per light, no new frame node.
    static const float kFalloffAt[4]   = {0.0f, 0.5f, 1.0f, 2.0f};
    static const float kFalloffGain[4] = {2.251f, 1.439f, 1.0f, 0.562f};   // M7a 2026-11-11: rendered luma ratio falloff-X / falloff-1 (sRGB->linear, OFF subtracted, median over surviving d 0..8 m; C55F684A)
    static const bool s_llawFalloff = [](){
        const char* e = og_getenv("OPENGIRL_LLAW_FALLOFF");
        const bool on = !(e && std::strcmp(e, "0") == 0);
        std::fprintf(stdout, "[LLAW-FALLOFF] gain=%s table=(%.3f,%.3f,%.3f,%.3f) (opt-out OPENGIRL_LLAW_FALLOFF=0)\n",
                     on ? "on" : "off", kFalloffGain[0], kFalloffGain[1], kFalloffGain[2], kFalloffGain[3]);
        return on;
    }();
    auto falloffGain = [](float f) {
        f = std::min(std::max(f, 0.0f), 2.0f);
        for (int k = 0; k < 3; ++k) {
            if (f <= kFalloffAt[k + 1]) {
                const float t = (f - kFalloffAt[k]) / (kFalloffAt[k + 1] - kFalloffAt[k]);
                return kFalloffGain[k] + t * (kFalloffGain[k + 1] - kFalloffGain[k]);
            }
        }
        return kFalloffGain[3];
    };

    if (_frameLights.empty()) {
        // Auto-synthesize from _frameEnv so scene is never black
        Vec3 dir = normalize({_frameEnv.sunDirection[0], _frameEnv.sunDirection[1], _frameEnv.sunDirection[2]});
        buf.lightCount = 1;
        buf.lights[0].positionAndType[0] = dir.x;
        buf.lights[0].positionAndType[1] = dir.y;
        buf.lights[0].positionAndType[2] = dir.z;
        buf.lights[0].positionAndType[3] = 0.0f; // Directional
        buf.lights[0].colorAndIntensity[0] = _frameEnv.sunColor[0];
        buf.lights[0].colorAndIntensity[1] = _frameEnv.sunColor[1];
        buf.lights[0].colorAndIntensity[2] = _frameEnv.sunColor[2];
        buf.lights[0].colorAndIntensity[3] = 1.0f;
        buf.lights[0].params[0] = 0.0f;
        buf.lights[0].params[1] = 0.0f;
        buf.lights[0].params[2] = 0.0f;
        buf.lights[0].params[3] = 0.0f;
    } else {
        buf.lightCount = static_cast<uint32_t>(_frameLights.size());
        for (uint32_t i = 0; i < buf.lightCount; i++) {
            const LightData& ld = _frameLights[i];
            GPULightData& gpu = buf.lights[i];

            if (ld.type == LightType::Directional) {
                Vec3 dir = normalize({ld.direction[0], ld.direction[1], ld.direction[2]});
                gpu.positionAndType[0] = dir.x;
                gpu.positionAndType[1] = dir.y;
                gpu.positionAndType[2] = dir.z;
                gpu.positionAndType[3] = 0.0f;
            } else {
                gpu.positionAndType[0] = ld.position[0];
                gpu.positionAndType[1] = ld.position[1];
                gpu.positionAndType[2] = ld.position[2];
                gpu.positionAndType[3] = 1.0f;
            }

            // Point lights arrive with AUTHORED intensity; the legacy law's x2 gain
            // lives here now (exact power-of-two doubling: bit-identical to the old
            // Haskell-side 'plIntensity * 2.0').
            const bool point = ld.type != LightType::Directional;
            // [LLAW-FALLOFF] the authored falloff as an intensity gain (provisional law only).
            const float gain = (point && !s_llawLegacy && s_llawFalloff) ? falloffGain(ld.falloff) : 1.0f;
            const float intensity = (point && s_llawLegacy) ? ld.intensity * 2.0f : ld.intensity * gain;
            gpu.colorAndIntensity[0] = ld.color[0] * intensity;
            gpu.colorAndIntensity[1] = ld.color[1] * intensity;
            gpu.colorAndIntensity[2] = ld.color[2] * intensity;
            gpu.colorAndIntensity[3] = intensity;
            const float axLen2 = ld.axis[0] * ld.axis[0] + ld.axis[1] * ld.axis[1] + ld.axis[2] * ld.axis[2];
            const bool projector = point && !s_llawLegacy && ld.coneCos > -1.5f && axLen2 > 1e-12f;
            gpu.params[0] = ld.radius;
            gpu.params[1] = (point && !s_llawLegacy) ? ld.falloff : 0.0f;
            gpu.params[2] = projector ? ld.ambiance : 0.0f;
            // Cone edge band = 2 % of the cone's cos-width (local_light.glsl); 0 marks an
            // omni light, whose spot vec4 the shader then never loads.
            gpu.params[3] = projector ? 50.0f / std::max(1.0f - ld.coneCos, 1e-4f) : 0.0f;
            if (projector) {
                Vec3 ax = normalize({ld.axis[0], ld.axis[1], ld.axis[2]});
                gpu.spot[0] = ax.x;
                gpu.spot[1] = ax.y;
                gpu.spot[2] = ax.z;
                gpu.spot[3] = ld.coneCos;
            } else {
                gpu.spot[0] = gpu.spot[1] = gpu.spot[2] = 0.0f;
                gpu.spot[3] = -2.0f;  // omni
            }
        }
    }

    memcpy(_resources.lightSSBOMapped(), &buf, sizeof(buf));
    JR_HOOK(jr::inputAfterWrite(2,jr::bits(_resources.lightSSBO()),_resources.lightSSBOMapped(),sizeof(buf)));

    // [VOLUMETRIC r2] beam-light cap, from exactly the array just packed into the SSBO.
    // PIN_ENGINE (POD in: buf, this frame's camera); the volumetric pass reads the
    // selection when it records later this frame. Not reached with OPENGIRL_VOLUMETRIC=0.
    if (_volumetric.isReady()) {
        Mat4 volView, volProj;
        memcpy(volView.m, _frameCamera.viewMatrix, sizeof(float) * 16);
        memcpy(volProj.m, _frameCamera.projMatrix, sizeof(float) * 16);
        const Mat4 volViewProj = volProj * volView;
        _volumetric.selectBeams(buf, volViewProj.m, _frameCamera.position);
    }
}

// ======================================================================
// M6: Resource management
// ======================================================================

BufferHandle VulkanEngine::createBuffer(BufferType type, uint32_t size, const void* data) {
#ifdef JOINT_NATIVE_RECORDER
    auto handle = _resources.createBuffer(type, size, data);
    JR_HOOK(
        /* Exact mapped write and snapshot are recorded inside ResourceManager. */
        auto* b=_resources.getBuffer(handle);
        if(b){auto r=jr::record(JR_BUFFER_MAP);r.data[0]=handle;r.data[1]=jr::bits(b->buffer);
            r.data[2]=b->atlasOffset;r.data[3]=b->isAtlasSuballoc;r.data[4]=size;
            r.data[5]=static_cast<uint64_t>(type);jr::emit(r);}
        else jr::gap(31,handle)
    );
    return handle;
#else
    return _resources.createBuffer(type, size, data);
#endif
}

void VulkanEngine::destroyBuffer(BufferHandle handle) {
    _resources.destroyBuffer(handle);
}

MaterialHandle VulkanEngine::createMaterial(const MaterialParams& params, float legacyFaceSign) {
    return _resources.createMaterial(params, legacyFaceSign);
}

void VulkanEngine::updateMaterial(MaterialHandle handle, const MaterialParams& params) {
    _resources.updateMaterial(handle, params);
}

void VulkanEngine::destroyMaterial(MaterialHandle handle, bool gpuIdle) {
    _resources.destroyMaterial(handle, gpuIdle);
}

// ======================================================================
// Texture management (M7a)
// ======================================================================

TextureHandle VulkanEngine::createTexture(uint32_t width, uint32_t height, const void* rgbaPixels, VkFormat format) {
    return _resources.createTexture(width, height, rgbaPixels, format);
}

TextureHandle VulkanEngine::createTextureEx(uint32_t width, uint32_t height,
                                              const void* pixels, uint32_t components, bool flipY) {
    return _resources.createTextureEx(width, height, pixels, components, flipY);
}

std::vector<TextureHandle> VulkanEngine::createTextureExBatch(
    const ResourceManager::TextureExBatchItem* items, uint32_t count) {
    return _resources.createTextureExBatch(items, count);
}

std::vector<TextureHandle> VulkanEngine::createTextureBatchSync(
    const ResourceManager::TextureBatchItem* items, uint32_t count) {
    return _resources.createTextureBatchSync(items, count);
}

std::vector<TextureHandle> VulkanEngine::prepareFontTextureBatch(
    const ResourceManager::TextureBatchItem* items, uint32_t count) {
    return _resources.prepareFontTextureBatch(items, count);
}

void VulkanEngine::destroyTexture(TextureHandle handle, bool gpuIdle) {
    _resources.destroyTexture(handle, gpuIdle);
}

// ======================================================================
// P8a-1: GPU timestamp queries
// ======================================================================

void VulkanEngine::initTimestampQueries() {
    if (!_ctx.timestampsSupported) {
        // One line, always printed, so "why is gpuTotal n/a" is answerable from the log
        // instead of from a source read.
        fprintf(stdout, "[GPU-TS] readback=unsupported pools=0 period=0\n");
        fflush(stdout);
        return;
    }

    VkQueryPoolCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
    ci.queryType = VK_QUERY_TYPE_TIMESTAMP;
    ci.queryCount = TIMESTAMP_COUNT;

    for (int i = 0; i < MAX_FRAMES_IN_FLIGHT; i++) {
        VK_CHECK(vkCreateQueryPool(_ctx.device, &ci, nullptr, &_timestampPools[i]));
    }
    fprintf(stdout, "P8a-1: Created %d timestamp query pools (%u slots each)\n",
            MAX_FRAMES_IN_FLIGHT, TIMESTAMP_COUNT);
    // [GPU-TS] 2026-09-13. The one startup line that states the instrument's contract:
    // how results are fetched, how many pools the ring has, and the tick->ns scale every
    // reported GPU millisecond is derived from. `readback=64bit+availability` means
    // VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WITH_AVAILABILITY_BIT, no WAIT_BIT
    // (the ring makes waiting unnecessary) and no PARTIAL_BIT (illegal for timestamps).
    fprintf(stdout, "[GPU-TS] readback=64bit+availability pools=%d period=%.6gns\n",
            MAX_FRAMES_IN_FLIGHT, (double)_ctx.timestampPeriod);
    fflush(stdout);
}

// [SUBMITLAT] 2026-08-11 (STALL348 Phase 2, instrument A). See vk_engine.h
// getSubmitLatency() for the full timeline and the tiling identity.
//
// One calibration sample per submit, NOT one at device init. The device tick domain and
// QPC drift relative to each other; a calibration taken minutes earlier would fold that
// drift straight into the very column the arc is judged on. maxDeviation is the driver's
// own statement of how wide the sampling window was, and it ships as a column so the
// error bar is published beside the measurement instead of assumed away.
void VulkanEngine::captureSubmitStamp(const LARGE_INTEGER& qpcAfterSubmit) {
    const uint32_t slot = _currentFrame;
    _qpcAfterSubmitSlot[slot] = qpcAfterSubmit;
    _calValidSlot[slot] = false;
    if (!_submitLatEnabled || !_calibratedTimestampsSupported ||
        !_pfnGetCalibratedTimestamps) {
        return;
    }
    VkCalibratedTimestampInfoEXT infos[2] = {};
    infos[0].sType      = VK_STRUCTURE_TYPE_CALIBRATED_TIMESTAMP_INFO_EXT;
    infos[0].timeDomain = VK_TIME_DOMAIN_DEVICE_EXT;
    infos[1].sType      = VK_STRUCTURE_TYPE_CALIBRATED_TIMESTAMP_INFO_EXT;
    infos[1].timeDomain = VK_TIME_DOMAIN_QUERY_PERFORMANCE_COUNTER_EXT;

    uint64_t stamps[2]   = {};
    uint64_t maxDeviation = 0;
    VkResult r = _pfnGetCalibratedTimestamps(_ctx.device, 2, infos, stamps, &maxDeviation);
    if (r != VK_SUCCESS) {
        // Not fatal and not worth a per-frame log line: the slot simply stays invalid and
        // the six columns read -1 for this frame. A persistent failure shows up as an
        // all- -1 column, which is a legible instrument state rather than a silent zero.
        return;
    }
    _calDevTicksSlot[slot] = stamps[0];
    _calQpcTicksSlot[slot] = stamps[1];
    _calMaxDevNsSlot[slot] = maxDeviation;
    _calValidSlot[slot]    = true;
}

void VulkanEngine::readTimestampResults() {
    if (!_ctx.timestampsSupported) return;
    if (_timestampPools[_currentFrame] == VK_NULL_HANDLE) return;
    // [NFLIGHT-2026-08-11] THIS LITERAL 2 WAS A FRAME-DEPTH ASSUMPTION IN DISGUISE.
    // The pools are per-frame (_timestampPools[MAX_FRAMES_IN_FLIGHT]) and each one is
    // first WRITTEN by the frame that owns it. This guard must skip reading until EVERY
    // pool has been written once, i.e. until frameCount >= the clock -- not until 2.
    // At clock 2 the two are identical (byte-identical behaviour, 2 == 2), which is why
    // this survived the 2026-07-30 frame-depth audit: it is spelled `< 2`, not
    // FRAMES_IN_FLIGHT, so no literal-2 grep for a per-frame ARRAY BOUND finds it.
    // At clock 3 frame 2 passed this guard and read _timestampPools[2] before it had
    // ever been written -> VUID-vkGetQueryPoolResults-None-09401 ("all queries used by
    // the command must not be uninitialized"), undefined values back through
    // PARTIAL_BIT, and a deterministic access violation within ~5 frames under
    // synchronization validation (reproduced 3/3 at clock 3; 3/3 clean at clock 2).
    if (_frameCount.load(std::memory_order_relaxed) < (uint64_t)MAX_FRAMES_IN_FLIGHT) return;

    // ==================================================================
    // [GPU-TS] 2026-09-13 — LEGAL TIMESTAMP READBACK (replaces PARTIAL_BIT)
    // ==================================================================
    // THE DEFECT (OA1, 2026-09-13): this call passed
    // VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_PARTIAL_BIT.
    // VUID-vkGetQueryPoolResults-queryType-09439 forbids PARTIAL_BIT when the pool's
    // queryType is VK_QUERY_TYPE_TIMESTAMP — there is no such thing as a partial
    // timestamp, so what the driver writes for an unavailable slot is undefined, and
    // every ms derived from it (per-pass AND totalGpuMs) was an undefined-valued
    // subtraction wearing a measurement's clothes.
    //
    // THE REPLACEMENT — 64_BIT | WITH_AVAILABILITY_BIT, per-slot:
    //   * WITH_AVAILABILITY_BIT writes, after each 64-bit result, a second 64-bit word
    //     that is non-zero iff that query was actually written and complete. That turns
    //     the previously-invisible "which slots are garbage" question into data.
    //   * NO WAIT_BIT, and none is needed: the pools are a RING
    //     (_timestampPools[MAX_FRAMES_IN_FLIGHT]) and this function reads
    //     _timestampPools[_currentFrame] from inside endFrameBody(), AFTER
    //     prepareFrame() has waited on _inFlightFences[_currentFrame]. The slot we read
    //     therefore belongs to a frame the GPU has already finished — MAX_FRAMES_IN_FLIGHT
    //     frames ago — and the pool for the frame now being recorded is reset later, at
    //     the vkCmdResetQueryPool in recordCommandBuffer. We never read the in-flight
    //     frame's pool, so the readback cannot stall the render thread.
    //   * NO PARTIAL_BIT — it is both illegal here and mutually exclusive with
    //     WITH_AVAILABILITY_BIT (VUID-vkGetQueryPoolResults-flags-00815).
    //
    // WHAT THE FLICKER FIX BECOMES. Fix-1 (2026-05-17) reached for PARTIAL_BIT because a
    // gated pass (e.g. `if (_shadowDirty)`) leaves its slots unwritten, the whole call
    // then returned VK_NOT_READY, gpuValid went false, and the overlay's GPU sub-panel
    // appeared/disappeared frame to frame. Per-slot availability fixes that class
    // properly and generically: an unavailable pass reads n/a (GPU_TS_NA) and the frame
    // stays valid, because validity now depends only on the FRAME SPAN slots {12,13},
    // which are written unconditionally (recordCommandBuffer / endFrame). No conditional
    // pass can hide the panel any more, and no conditional pass can contribute a number
    // that was never measured. The dummy-writes of slots {0,1} on a cached-shadow frame
    // stay where they are — they now make shadowRawMs an honest ~0 instead of an n/a.
    //
    // GPU_TS_NA = -1.0f. Every field below is a DURATION, so a negative value cannot be a
    // real measurement; -1 reads as "not available this frame" wherever it lands (overlay,
    // FrameStats_C, perf CSV columns gpuShadow..gpuTotal). The one field that can be
    // legitimately negative is bubbleMs — see its own note below for how it is gated.
    uint64_t tsRaw[TIMESTAMP_COUNT * 2] = {};   // {value, availability} pairs
    VkResult result = vkGetQueryPoolResults(
        _ctx.device, _timestampPools[_currentFrame],
        0, TIMESTAMP_COUNT,
        sizeof(tsRaw), tsRaw,
        2 * sizeof(uint64_t),
        VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WITH_AVAILABILITY_BIT);

    // VK_NOT_READY is the NORMAL return whenever any slot in the range is unavailable —
    // which is every cached-shadow frame — and it does NOT mean the available slots were
    // not written. With WITH_AVAILABILITY_BIT the availability words are authoritative,
    // so the return code is only consulted for GENUINE errors (VK_DEVICE_LOST,
    // VK_ERROR_*), which still gate gpuValid to false.
    if (result != VK_SUCCESS && result != VK_NOT_READY) {
        _gpuTiming.valid = false;
        // [SUBMITLAT] the timestamps are unusable, so the conversion below cannot run.
        // Reset rather than leave last frame's values in place: a stale qlat row beside
        // gpuValid=0 would read as a real measurement of the wrong frame.
        _qlatSubmitToStartMs = -1.0; _qlatExecMs       = -1.0;
        _qlatEndToFenceMs    = -1.0; _qlatCpuToFenceMs = -1.0;
        _qlatMaxDevMs        = -1.0; _qlatQpcFrameMs   = -1.0;
        _gpuTiming.submitToStartMs = -1.0; _gpuTiming.execMs       = -1.0;
        _gpuTiming.endToFenceMs    = -1.0; _gpuTiming.cpuToFenceMs = -1.0;
        _gpuTiming.maxDevMs        = -1.0; _gpuTiming.qpcFrameMs   = -1.0;
        return;
    }

    // Convert ticks to milliseconds: ticks * period(ns) / 1,000,000
    float nsToMs = _ctx.timestampPeriod / 1000000.0f;

    // Deinterleave once; the two lambdas below are the ONLY way a timestamp value is
    // allowed to reach a reported field, so "did we check availability" is structural
    // rather than a thing each of the 16 spans has to remember.
    uint64_t timestamps[TIMESTAMP_COUNT] = {};
    uint32_t tsAvailMask = 0;
    for (uint32_t i = 0; i < TIMESTAMP_COUNT; ++i) {
        timestamps[i] = tsRaw[2 * i];
        if (tsRaw[2 * i + 1] != 0ull) tsAvailMask |= (1u << i);
    }
    const auto tsAvail = [&](uint32_t a, uint32_t b) -> bool {
        return (tsAvailMask & (1u << a)) && (tsAvailMask & (1u << b));
    };
    // A span is a measurement only when BOTH of its brackets were written. Otherwise it
    // is n/a — never the undefined bytes PARTIAL_BIT used to hand back.
    const auto tsSpanMs = [&](uint32_t a, uint32_t b) -> float {
        if (!tsAvail(a, b)) return GPU_TS_NA;
        return static_cast<float>(timestamps[b] - timestamps[a]) * nsToMs;
    };

    // The frame span {12,13} is written unconditionally, so in practice it is always
    // available; if it ever is not, the frame has no GPU number at all and says so.
    const bool spanAvail = tsAvail(12, 13);

    _gpuTiming.shadowMs    = _shadowDirty
        ? tsSpanMs(0, 1)
        : 0.0f;  // Shadow pass was skipped (cached) — 0 ms is the truth, not an n/a
    _gpuTiming.gbufferMs   = tsSpanMs(2, 3);
    _gpuTiming.lightingMs  = tsSpanMs(4, 5);
    _gpuTiming.forwardMs   = tsSpanMs(6, 7);
    _gpuTiming.bloomMs     = tsSpanMs(8, 9);
    _gpuTiming.compositeMs = tsSpanMs(10, 11);
    _gpuTiming.totalGpuMs  = tsSpanMs(12, 13);
    // [VOLUMETRIC V1] slots 18/19 bracket the volumetric pass. OFF = the pass is never
    // recorded, so 0 ms is the truth (the shadowMs convention), not an n/a.
    _gpuTiming.volumetricMs = _volumetric.isReady() ? tsSpanMs(18, 19) : 0.0f;

    // ==================================================================
    // [SUBMITLAT] 2026-08-11 — STALL348 Phase 2, instrument A
    // ==================================================================
    // Put ts[12]/ts[13] (GPU tick domain) onto the QPC axis so the gap between
    // "vkQueueSubmit returned" and "the GPU started executing" becomes a NUMBER instead
    // of a leftover in somebody's subtraction. See vk_engine.h getSubmitLatency().
    //
    // SLOT CORRECTNESS (verified, not assumed): this function reads
    // _timestampPools[_currentFrame]; prepareFrame() waited on
    // _inFlightFences[_currentFrame] and wrote the two fence QPCs into the same slot; the
    // submit that overwrites _qpcAfterSubmitSlot[_currentFrame] has not happened yet this
    // frame (it is later, in endFrameBody()/submitAndPresent(), and _currentFrame only
    // advances after it at :8486/:8614/:9116). So all five stamps in the slot belong to
    // ONE frame — the frame whose fence just cleared.
    //
    // SIGNED arithmetic is mandatory. The calibration is taken at submit, which can be
    // AFTER the driver's notion of ts[12] on some drivers; an unsigned (ts - calDev) would
    // wrap to ~1.8e19 ticks and land a ~1e13 ms value in a judged column instead of the
    // small negative that honestly says "within the calibration's error bar".
    //
    // [GPU-TS] ...and the whole block is additionally gated on spanAvail, because every
    // line in it is anchored on ts[12]/ts[13]. An unavailable span would put the
    // uninitialised zero of tsRaw on the QPC axis and produce a ~-1e13 ms submit latency.
    if (spanAvail && _submitLatEnabled && _calibratedTimestampsSupported && _calValidSlot[_currentFrame]) {
        const uint32_t slot = _currentFrame;
        LARGE_INTEGER qpcFreq;
        QueryPerformanceFrequency(&qpcFreq);
        const double freq      = static_cast<double>(qpcFreq.QuadPart);
        const double qpcToMs   = 1000.0 / freq;
        const double periodNs  = static_cast<double>(_ctx.timestampPeriod);
        const int64_t calDev   = static_cast<int64_t>(_calDevTicksSlot[slot]);
        const double  calQpc   = static_cast<double>(_calQpcTicksSlot[slot]);

        // GPU ticks -> QPC ticks, anchored on this slot's calibration pair.
        auto gpuTickToQpc = [&](uint64_t gpuTicks) -> double {
            const int64_t d = static_cast<int64_t>(gpuTicks) - calDev;   // SIGNED
            const double deltaNs = static_cast<double>(d) * periodNs;
            return calQpc + deltaNs * freq / 1.0e9;
        };

        const double qpcGpuStart = gpuTickToQpc(timestamps[12]);
        const double qpcGpuEnd   = gpuTickToQpc(timestamps[13]);
        const double tSubmit = static_cast<double>(_qpcAfterSubmitSlot[slot].QuadPart);
        const double tWait   = static_cast<double>(_qpcFenceWaitStartSlot[slot].QuadPart);
        const double tSeen   = static_cast<double>(_qpcFenceSeenSlot[slot].QuadPart);

        _qlatSubmitToStartMs = (qpcGpuStart - tSubmit) * qpcToMs;
        // Computed in the QPC domain rather than as (ts13-ts12)*period so the tiling
        // identity below holds EXACTLY by construction (the two qpcGpu* terms cancel).
        // Numerically identical to gpuTotal; it ships as the tiling control.
        _qlatExecMs          = (qpcGpuEnd   - qpcGpuStart) * qpcToMs;
        _qlatEndToFenceMs    = (tSeen       - qpcGpuEnd)   * qpcToMs;
        _qlatCpuToFenceMs    = (tWait       - tSubmit)     * qpcToMs;
        _qlatMaxDevMs        = static_cast<double>(_calMaxDevNsSlot[slot]) / 1.0e6;
        // ABSOLUTE QPC time of t_fenceSeen, in ms, for joining per-frame rows to the
        // external [VIDMM] CSV. Not a duration — do not aggregate it.
        _qlatQpcFrameMs      = tSeen * qpcToMs;
        // Identity: pre + exec + post - cpuToFence  ==  (tSeen - tWait)*qpcToMs
        //                                           ==  fspanFenceMs. Residual ~0 or the
        // instrument is wrong. Checked in analysis, not asserted here — an assert would
        // turn a measurement question into a crash.
    } else {
        _qlatSubmitToStartMs = -1.0; _qlatExecMs       = -1.0;
        _qlatEndToFenceMs    = -1.0; _qlatCpuToFenceMs = -1.0;
        _qlatMaxDevMs        = -1.0; _qlatQpcFrameMs   = -1.0;
    }

    // Step 0c: gbuffer + shadow sub-pass attribution (slots 14/15 shadow, 16/17 gbuf interior).
    // Each segment is the delta from prev-end to this-end. Shadow zeroed when shadow pass skipped.
    // [GPU-TS] Slots 14/15 are the ones Step A's WITH_AVAILABILITY probe caught unavailable
    // (unavailMask=0x0c000) on cached-shadow frames; they now read n/a by construction
    // instead of being covered by the _shadowDirty gate alone.
    _gpuTiming.gbufStaticMs    = tsSpanMs(2, 16);
    _gpuTiming.gbufSkinnedMs   = tsSpanMs(16, 17);
    _gpuTiming.gbufTerrainMs   = tsSpanMs(17, 3);
    // [GBSPAN] the record-time counts of the frame whose stamps were just read (ordering note
    // at _gbStIdxSlot in vk_engine.h): the same frame as gbufStaticMs / gbufSkinnedMs above.
    _gpuTiming.gbufStaticIdx    = static_cast<double>(_gbStIdxSlot[_currentFrame]);
    _gpuTiming.gbufStaticDraws  = static_cast<double>(_gbStDrawsSlot[_currentFrame]);
    _gpuTiming.gbufSkinnedIdx   = static_cast<double>(_gbSkIdxSlot[_currentFrame]);
    _gpuTiming.gbufSkinnedDraws = static_cast<double>(_gbSkDrawsSlot[_currentFrame]);
    _gpuTiming.shadowStaticMs  = _shadowDirty ? tsSpanMs(0, 14)  : 0.0f;
    _gpuTiming.shadowSkinnedMs = _shadowDirty ? tsSpanMs(14, 15) : 0.0f;
    _gpuTiming.shadowTerrainMs = _shadowDirty ? tsSpanMs(15, 1)  : 0.0f;

    // ==================================================================
    // V1-f — GPU-SPAN INTEGRITY ( 4.1 row V1-f, bar P7; PREREG D-2)
    // ==================================================================
    // gpShadowRawMs is the UNGATED ts[1]-ts[0]. The gated shadowMs above is
    // left EXACTLY as it was: removing the `_shadowDirty ? : 0.0f` would
    // reintroduce the Phase-3 flicker-arc Fix-1 class, because slots 14/15 are
    // genuinely undefined on a cached frame (they are not dummy-written) and
    // PARTIAL_BIT would feed their stale values to the overlay. The instrument
    // is added BESIDE the gate, never in place of it.
    //
    // Why this column exists at all:  1.3.1 attributes the cached-frame
    // +2.085 ms (+7.6 %) bubble to this very zeroing — "the reported sum is
    // missing a term the span still contains". But :7168 already dummy-writes
    // slots 0 and 1 back-to-back at TOP_OF_PIPE on cached frames, so the raw
    // delta should already be ~0 and the zeroing should be removing ~0, not a
    // real term. If that is right, the cached-frame bubble is UNEXPLAINED, not
    // an artefact. This column settles it from data instead of from source
    // reading — which is the whole reason it is a column and not an assertion.
    _gpuShadowRawMs = tsSpanMs(0, 1);
    _gpuTiming.shadowRawMs = _gpuShadowRawMs;   // ride the shared snapshot (see renderer_types.h)

    // bubble = span - sum(6 passes), using the RAW shadow term so the identity
    // is honest on cached frames too. Computed as a DIFFERENCE (the [FBBRK]
    // residMs pattern) so an unnamed occupant of the span shows up as a number
    // instead of hiding inside a bucket. Negative = the pass brackets overlap
    // at barrier boundaries, i.e. ordinary pipelined execution and *no room*
    // for an inter-pass bubble ( 1.3.1 TEST 1 measured median -0.475 ms).
    //
    // [GPU-TS] bubbleMs is the ONE field whose real values go negative, so GPU_TS_NA
    // (-1.0f) would be ambiguous in isolation. It is resolvable IN THE SAME ROW instead:
    // the bubble is n/a exactly when any of its eight inputs is, and all eight ship as
    // their own CSV columns (gpuTotal, gpShadowRawMs, gpuGbuffer, gpuLighting, gpuForward,
    // gpuBloom, gpuComposite, gpuVolumetric). A row whose bubble is -1 with all eight
    // inputs >= 0 is a real -1 ms bubble; a row with any input at -1 is an n/a bubble. We
    // refuse to build the sum out of n/a terms rather than let one silently poison it.
    // [VOLUMETRIC V1] volumetricMs is exactly 0 while the pass is off, so the sum (and
    // the bubble) is unchanged on that arm.
    const bool bubbleInputsAvail =
        _gpuTiming.totalGpuMs  >= 0.0f && _gpuShadowRawMs         >= 0.0f &&
        _gpuTiming.gbufferMs   >= 0.0f && _gpuTiming.lightingMs   >= 0.0f &&
        _gpuTiming.forwardMs   >= 0.0f && _gpuTiming.bloomMs      >= 0.0f &&
        _gpuTiming.compositeMs >= 0.0f && _gpuTiming.volumetricMs >= 0.0f;
    _gpuBubbleMs = bubbleInputsAvail
                 ? (_gpuTiming.totalGpuMs
                    - (_gpuShadowRawMs + _gpuTiming.gbufferMs + _gpuTiming.lightingMs
                       + _gpuTiming.forwardMs + _gpuTiming.bloomMs + _gpuTiming.compositeMs
                       + _gpuTiming.volumetricMs))
                 : GPU_TS_NA;
    _gpuTiming.bubbleMs = _gpuBubbleMs;
    // The submit tallies were published at the once-per-frame site; copy them into
    // the same struct so every V1-f value in a CSV row has ONE provenance.
    _gpuTiming.frameSubmits = _frameSubmitsPublished;
    _gpuTiming.auxSubmits   = _auxSubmitsPublished;
    // [SUBMITLAT-SNAPSHOT] Publish beside totalGpuMs in the same FrameStats copy.
    _gpuTiming.submitToStartMs = _qlatSubmitToStartMs;
    _gpuTiming.execMs          = _qlatExecMs;
    _gpuTiming.endToFenceMs    = _qlatEndToFenceMs;
    _gpuTiming.cpuToFenceMs    = _qlatCpuToFenceMs;
    _gpuTiming.maxDevMs        = _qlatMaxDevMs;
    _gpuTiming.qpcFrameMs      = _qlatQpcFrameMs;

    // [GPU-TS] gpuValid now means exactly one thing: THE FRAME SPAN WAS MEASURED, i.e.
    // totalGpuMs is a real number. It no longer collapses to false because some
    // conditionally-recorded pass had nothing to report (that was the flicker), and it no
    // longer says true over undefined PARTIAL_BIT bytes (that was the defect). Per-pass
    // availability rides in the fields themselves as GPU_TS_NA.
    _gpuTiming.valid = spanAvail;
    if (!spanAvail) {
        // Loud once per occurrence class rather than per frame: the frame span is written
        // unconditionally, so losing it means something structural, not a skipped pass.
        static uint32_t s_spanUnavailLogged = 0;
        if (s_spanUnavailLogged < 3) {
            ++s_spanUnavailLogged;
            fprintf(stderr, "[GPU-TS] frame-span slots {12,13} unavailable (availMask=0x%05x)"
                            " - totalGpuMs reported n/a this frame\n", tsAvailMask);
        }
    }
}

// V1-f: GPU-span integrity guard (board 2026-08-10  4.1 row V1-f, bar P7).
void VulkanEngine::getGpuSpanIntegrity(uint32_t* frameSubmits, uint32_t* auxSubmits,
                                       double* gpuBubbleMs, double* gpuShadowRawMs) const {
    // FIX 2026-08-10 (post-leg): read from the SAME snapshot getFrameStats()
    // returns -- NOT from the live engine members. The live-member version made
    // this getter and rendererGetFrameStats() two independent reads that could
    // straddle an engine-thread readTimestampResults(), and the v1 leg matrix
    // measured the consequence: 1.81 ms mean / 17.36 ms max disagreement between
    // this bubble and the one recomputed from the very columns it sits beside.
    // One call, one snapshot, one frame. See _V1_LEG_RESULTS_2026-08-10.md.
    const FrameStats fs = getFrameStats();
    if (frameSubmits)   *frameSubmits   = fs.gpuTiming.frameSubmits;
    if (auxSubmits)     *auxSubmits     = fs.gpuTiming.auxSubmits;
    if (gpuBubbleMs)    *gpuBubbleMs    = static_cast<double>(fs.gpuTiming.bubbleMs);
    if (gpuShadowRawMs) *gpuShadowRawMs = static_cast<double>(fs.gpuTiming.shadowRawMs);
}

// [VOLUMETRIC V1 2026-10-03] Same snapshot discipline as getGpuSpanIntegrity above, so
// the gpuVolumetric column and the bubble that subtracts it come from ONE frame.
void VulkanEngine::getGpuVolumetricMs(double* volumetricMs) const {
    const FrameStats fs = getFrameStats();
    if (volumetricMs) *volumetricMs = static_cast<double>(fs.gpuTiming.volumetricMs);
}

// [GBSPAN] lane-HP 11-21 (GBUF paper sec 5). Same snapshot discipline as the two getters above,
// so the gbSt* / gbSk* columns and the gbuf static / skinned span ms come from ONE frame.
void VulkanEngine::getGbufSpanCounts(double* stIdx, double* stDraws, double* skIdx, double* skDraws) const {
    const FrameStats fs = getFrameStats();
    if (stIdx)   *stIdx   = fs.gpuTiming.gbufStaticIdx;
    if (stDraws) *stDraws = fs.gpuTiming.gbufStaticDraws;
    if (skIdx)   *skIdx   = fs.gpuTiming.gbufSkinnedIdx;
    if (skDraws) *skDraws = fs.gpuTiming.gbufSkinnedDraws;
}

// [FSPAN] 2026-08-11. Deliberately reads the LIVE members, which is the opposite of the
// choice made directly above -- and for a reason that does not apply here. The bubble
// getter had to move to the snapshot because it raced the ENGINE thread's
// readTimestampResults(). These four spans are written by the RENDER thread inside
// prepareFrame() and read by the RENDER thread when it writes the trace row, later in the
// same frame. At the shipping _engineThreadDepth = 2, prepareFrame() early-returns on the
// engine thread (vk_engine.cpp:5386, guarded on !g_isEngineFrameThread) and endFrameBody
// skips its own call, so there is exactly one writer and it is the reader. No straddle is
// possible. Routing these through getFrameStats() instead is precisely what lags the legacy
// fenceWaitMs column by one frame (r=0.837 at lag -1 vs 0.042 at lag 0), which is the corpus
// defect this instrument exists to avoid repeating.
void VulkanEngine::getFenceSpans(double* handoffMs, double* fenceOnlyMs,
                                 double* atlasDrainMs, double* prepOtherMs) const {
    if (handoffMs)    *handoffMs    = static_cast<double>(_fspanHandoffMs);
    if (fenceOnlyMs)  *fenceOnlyMs  = static_cast<double>(_fspanFenceMs);
    if (atlasDrainMs) *atlasDrainMs = static_cast<double>(_fspanAtlasMs);
    if (prepOtherMs)  *prepOtherMs  = static_cast<double>(_fspanOtherMs);
}

// [JOINWAIT] 2026-10-30 (laneBox, measurement fix). The render thread's wait for the
// engine body, per frame. At depth 2 the frame's FIRST caller-mutation barrier joins the
// in-flight body, and that wait is billed to whichever caller span holds the barrier
// (on TestVenue replay: palSkinBatchMs, ~14 ms/frame on BoxName), so "totalMs - fenceWaitMs" counted
// it as render-thread CPU. Summed in engineThreadHandoff() at the exact point
// _engHandoffWaitMs is set, so a frame's value equals the [ENGTHR] handoffWaitMs print
// whenever the frame joined once (the oracle). Not _engBarrierWaitMs: that one is written
// only on first-barrier frames (stale otherwise), misses a prepareFrame join, and its span
// includes the handoff's own periodic prints. Read-and-reset; atomic because a non-render
// caller may also reach a barrier. 0 at depth 0/1 (no join).
void VulkanEngine::takeJoinWaitMs(double* joinWaitMs) {
    const uint64_t ns = _engJoinWaitNs.exchange(0, std::memory_order_relaxed);
    if (joinWaitMs) *joinWaitMs = static_cast<double>(ns) / 1.0e6;
}

// [BODYVIEW] 2026-11-01 (lane-MAT; proposal 9403F541, Envy GO with 5 changes). Splits the
// engine body that joinWaitMs waits on, per perf row, so the untimed part of the body can be
// read as running, descheduled, or clocked down:
//   bodyMs      body wall (== _engJobMs, the [ENGTHR] bodyMs print)
//   bodyBuildMs FB1S skinned build WORK wall (== the [ENGTHR] bodyBuildMs print). ovl=0: serial, inside bodyMs,
//               after the frame part. ovl=1: the build's front half runs on the engine-build strand BESIDE the
//               frame part and only PASS-C + the tail are serial inside bodyMs, so bodyMs - bodyBuildMs is NOT
//               the frame part on an ovl=1 run (the frame part's own clock is frPartMs on the [FB1-OVL] line).
//   wakeMs      engineThreadKick -> body start (depth 2 only; 0 at depth 0/1)
//   doneWakeMs  body end -> the waiting caller back from its wait (0 on joins that did not wait)
//   bodyMcyc    thread cycles spent FOR the body (QueryThreadCycleTime), millions: engine-frame, plus on an
//               ovl=1 run the engine-build strand's share of the same body
//   bodyCpuMs   user + kernel time spent FOR the body, the same threads; OS-tick quantized, read summed. On an
//               ovl=1 run cpu / wall can exceed 1.
// The arm is fixed per process: the one-time `[BODYVIEW] ovl=0|1` stdout line (engineThreadStart) tags every row.
// Each is the SUM over the bodies JOINED since the previous call (normally one), folded at the
// join under _engineThreadMx: the same footing as takeJoinWaitMs, so the two line up row for
// row. Read-and-reset; atomic for the same reason joinWait is. PIN_ENGINE stamps on
// engine-frame; this getter runs on hs-render (PIN_RENDER). No new lock.
void VulkanEngine::takeBodyView(double* bodyMs, double* bodyBuildMs, double* wakeMs,
                                double* doneWakeMs, double* bodyMcyc, double* bodyCpuMs) {
    const uint64_t body  = _engBvBodyNs.exchange(0, std::memory_order_relaxed);
    const uint64_t build = _engBvBuildNs.exchange(0, std::memory_order_relaxed);
    const uint64_t wake  = _engBvWakeNs.exchange(0, std::memory_order_relaxed);
    const uint64_t done  = _engBvDoneWakeNs.exchange(0, std::memory_order_relaxed);
    const uint64_t cyc   = _engBvCycles.exchange(0, std::memory_order_relaxed);
    const uint64_t cpu   = _engBvCpu100ns.exchange(0, std::memory_order_relaxed);
    if (bodyMs)      *bodyMs      = static_cast<double>(body)  / 1.0e6;
    if (bodyBuildMs) *bodyBuildMs = static_cast<double>(build) / 1.0e6;
    if (wakeMs)      *wakeMs      = static_cast<double>(wake)  / 1.0e6;
    if (doneWakeMs)  *doneWakeMs  = static_cast<double>(done)  / 1.0e6;
    if (bodyMcyc)    *bodyMcyc    = static_cast<double>(cyc)   / 1.0e6;
    if (bodyCpuMs)   *bodyCpuMs   = static_cast<double>(cpu)   / 1.0e4;
}

// [SUBMITLAT] 2026-08-11 (STALL348 Phase 2, instrument A). A STANDALONE getter, not six
// new FrameStats fields — the same choice V1-f and FSPAN made, for the same reason:
// FrameStats_C's layout is mirrored in Haskell by hand-written peekByteOff literals
// (src/Renderer/FFI.hs) guarded only by a TOTAL-SIZE static_assert. Inserting fields
// mid-struct passes both that assert and the runtime size check while silently shifting
// every column after the insertion point. A new symbol instead fails LOUDLY at load if
// the DLL and the exe disagree.
//
// These six are written by readTimestampResults() and read when the trace row is written,
// so they are last-completed-frame values on the same footing as gpuTotal — which is the
// correct footing, because they describe the same frame's GPU span. -1.0 in every field
// means the instrument was unavailable (see the header). Any out-pointer may be null.
void VulkanEngine::getSubmitLatency(double* preMs, double* execMs, double* postMs,
                                    double* cpuToFenceMs, double* maxDevMs,
                                    double* qpcFrameMs) const {
    const FrameStats fs = getFrameStats();
    if (preMs)        *preMs        = fs.gpuTiming.submitToStartMs;
    if (execMs)       *execMs       = fs.gpuTiming.execMs;
    if (postMs)       *postMs       = fs.gpuTiming.endToFenceMs;
    if (cpuToFenceMs) *cpuToFenceMs = fs.gpuTiming.cpuToFenceMs;
    if (maxDevMs)     *maxDevMs     = fs.gpuTiming.maxDevMs;
    if (qpcFrameMs)   *qpcFrameMs   = fs.gpuTiming.qpcFrameMs;
}

// P8a-2: Resource statistics
ResourceStats VulkanEngine::getResourceStats() const {
    ResourceStats stats;
    stats.buffersAllocated = _resources.getBufferCount();
    stats.texturesAllocated = _resources.getTextureCount();
    stats.materialsAllocated = _resources.getMaterialCount();
    stats.descriptorSetsUsed = _resources.getDescriptorSetCount();
    stats.descriptorSetsMax = _resources.getDescriptorSetMax();
    stats.transformSSBOPct = (_transformCount * 100.0f) / static_cast<float>(MAX_TRANSFORMS);
    stats.jointSSBOPct = (_jointCount * 100.0f) / static_cast<float>(MAX_JOINT_MATRICES);
    stats.lightSSBOPct = (_frameLights.size() * 100.0f) / static_cast<float>(MAX_LIGHTS);
    return stats;
}

// P6a: Set camera from raw matrices (viewer integration)
void VulkanEngine::setCameraMatrices(const float view[16], const float proj[16], const float pos[3]) {
    CameraParams& camera = _engineThreadDepth == 2 ? _callerFrameInputs.frameCamera : _frameCamera;
    memcpy(camera.viewMatrix, view, sizeof(float) * 16);
    memcpy(camera.projMatrix, proj, sizeof(float) * 16);
    camera.position[0] = pos[0]; camera.position[1] = pos[1]; camera.position[2] = pos[2];
    if (_engineThreadDepth == 2) _callerFrameInputs.cameraSet = true;
    else _cameraSet = true;
}

// Visual params for one avatar-placeholder cloud, centered at the avatar's world
// position. A soft, slowly-drifting white puff (the SL "you are a cloud" look). The
// shared cloud sprite is bound globally (set-2 sampler), so texture stays INVALID here.
static ParticleSourceParams makeCloudParams(float x, float y, float z) {
    // A soft, cloudy placeholder puff centered on the avatar. Volume comes from many
    // semi-transparent particles spread over a small radius with size variation and a
    // gentle drift; the fragment shader's radial soft-edge fade + the fade-out near death
    // give it wispy edges. Position is in ENGINE space (Y-up) — the caller converts.
    ParticleSourceParams sp = {};
    // TWEAK-3 (yeuph 2026-08-04): "lower it toward the floor, another 50%" — the bob
    // CENTER offset above the avatar root, halved 0.5f -> 0.25f (prior value: 0.5f).
    // Engine space is Y-up, so this is a straight -0.25m drop of the whole oscillation
    // (center AND both extremes) relative to the avatar's root position.
    sp.position[0] = x; sp.position[1] = y + 0.25f; sp.position[2] = z;
    // Single soft white "ball" placeholder per avatar. ONE particle + burstRadius 0 is
    // deliberate: the particle sim is double-buffered (MAX_FRAMES_IN_FLIGHT, the device-lost
    // fix); a multi-particle random spread scatters DIFFERENTLY per buffer → visible jitter.
    // One particle whose position the compute shader recomputes each frame as a pure
    // function of time (the follow-source path, flags bit 1) is identical in both buffers →
    // smooth. That path makes the ball FOLLOW the avatar (tracks the emitter X/Z + raised Y)
    // and bob vertically (0.375m peak-to-peak @ 0.33 Hz, per-avatar phase = out of sync).
    // Bob amplitude itself lives in shaders/particle_sim.comp (TWEAK-2).
    sp.velocity[0] = 0.0f; sp.velocity[1] = 0.0f; sp.velocity[2] = 0.0f;   // motion is shader-driven (follow+bob)
    sp.acceleration[0] = 0.0f; sp.acceleration[1] = 0.0f; sp.acceleration[2] = 0.0f;
    sp.startColor[0] = 1.0f; sp.startColor[1] = 1.0f; sp.startColor[2] = 1.0f; sp.startColor[3] = 0.65f;  // white, slightly transparent
    sp.endColor[0]   = 1.0f; sp.endColor[1] = 1.0f; sp.endColor[2] = 1.0f; sp.endColor[3] = 0.65f;       // no fade
    // TWEAK-1 (yeuph 2026-08-04): "half the size" — billboard EDGE length in metres
    // (particle.vert expands quadOffsets +/-0.5 * size, so this is the full width, not a
    // radius). Halved 2.0f -> 1.0f (prior values: startSize 2.0f, endSize 2.0f).
    sp.startSize = 1.0f; sp.endSize = 1.0f;
    sp.lifetime  = 1.0e6f;     // effectively permanent → no churn (1e6 is float-exact for the orphan-kill)
    sp.burstRate = 200.0f;     // spawns the single particle within a frame
    sp.burstRadius = 0.0f;     // no spread (position is shader-driven anyway)
    sp.burstSpeedMin = 0.0f; sp.burstSpeedMax = 0.0f;
    sp.windWeight = 0.0f;
    sp.texture = INVALID_TEXTURE;
    sp.maxParticles = 1;       // single billboard
    sp.flags = 2;              // bit 1 = follow-source + vertical bob (see particle_sim.comp)
    return sp;
}

void VulkanEngine::syncCloudParticleSources(const uint8_t* uuids, const float* positions,
                                            uint32_t count) {
    // Mark which avatar UUIDs want a cloud this frame; create new / reposition existing.
    std::unordered_set<std::string> wanted;
    wanted.reserve(count);
    for (uint32_t i = 0; i < count; ++i) {
        std::string key(reinterpret_cast<const char*>(uuids + i * 16), 16);
        wanted.insert(key);
        float x = positions[i * 3 + 0];
        float y = positions[i * 3 + 1];
        float z = positions[i * 3 + 2];
        ParticleSourceParams sp = makeCloudParams(x, y, z);
        auto it = _cloudSources.find(key);
        if (it != _cloudSources.end()) {
            _particles.updateSource(it->second, sp);          // stable handle: reposition only
        } else {
            ParticleSourceHandle h = _particles.createCloudSource(sp);
            if (h != INVALID_PARTICLE_SOURCE) _cloudSources.emplace(std::move(key), h);
        }
    }
    // Destroy clouds whose avatar is no longer held (loaded, departed, or out of scene).
    for (auto it = _cloudSources.begin(); it != _cloudSources.end(); ) {
        if (wanted.find(it->first) == wanted.end()) {
            _particles.destroySource(it->second);
            it = _cloudSources.erase(it);
        } else {
            ++it;
        }
    }
}

// PIN_RENDER, after callerMutationBarrier: accepted live emitters, not the
// requested set (which may include a failed source allocation).
void VulkanEngine::snapshotCloudParticleUuids(std::vector<uint8_t>& out) const {
    out.clear();
    out.reserve(_cloudSources.size() * 16);
    for (const auto& entry : _cloudSources)
        out.insert(out.end(), entry.first.begin(), entry.first.end());
}

#include "tests/material_oracle/depth_capture.inc"

#ifdef JOINT_NATIVE_RECORDER
int32_t VulkanEngine::jointRecorderPrepare() {
    if(jr::enabled())return JR_BAD_STATE;
    callerMutationBarrier("jointRecorderPrepare");
    _jointImageGeneration++;
    return jr::prepareCapture(_ctx.device,_ctx.physicalDevice);
}
int32_t VulkanEngine::jointRecorderFinish() {
    // Export/teardown boundary only, after all requested eligible frames.
    callerMutationBarrier("jointRecorderFinish");
    VkResult idle=ladder_gpu::device_wait_idle(_ctx.device);
    if(idle!=VK_SUCCESS)return JR_UNAVAILABLE;
    for(int f=0;f<MAX_FRAMES_IN_FLIGHT;f++){
        auto status=vkGetFenceStatus(_ctx.device,_inFlightFences[f]);
        JR_HOOK(jr::fenceWait(f,jr::bits(_inFlightFences[f]),status));
    }
    _resources.jointReleaseTextureLease();
    return JR_OK;
}
void VulkanEngine::jointRecorderDispose() {
    // Must follow successful Finish and export; no in-flight staging may remain.
    jr::shutdownCapture(_ctx.device);
}

#endif

void VulkanEngine::prepareReflectionCapture() {

    // All atlas/scene reads stay on the caller; worker receives immutable draws.
    if(rp977::animatedCaptureEnabled()) {
        std::array<rp977::Entry,rp977::MaxSources> entries;
        {std::lock_guard<std::mutex> lock(rp977::registryMutex);entries=rp977::registry.entries();}
        for(unsigned i=0;i<entries.size();++i) {
            const auto& e=entries[i];if(!e.occupied||e.retired||!e.committed)continue;
            uint64_t life=0,phase=0;
            rp977::animationCaptureKey(e.source.centerEngine,512.f,life,phase);
            std::lock_guard<std::mutex> lock(rp977::registryMutex);
            const auto& current=rp977::registry.entries()[i];
            if(current.source.objectGeneration==e.source.objectGeneration &&
               std::memcmp(current.source.uuid,e.source.uuid,16)==0)
                rp977::registry.observeAnimation(i,life,phase);
        }
    }
    if (_reflectionCallerPending) {
        std::lock_guard<std::mutex> lock(rp977::registryMutex);
        if (!rp977::registry.current(_reflectionCallerPending->ticket)) _reflectionCallerPending.reset();
    }
    if (_reflectionCallerPending || !_reflectionCanPrepare.load(std::memory_order_acquire)) return;
    // Fixed capture visibility policy: 512m far clip, independent of influence
    // sphere radius and primary visible membership. Only loaded static sources.
    auto prepared = std::make_shared<rp977::PreparedCapture>();

    const uint64_t nowNs=std::chrono::duration_cast<std::chrono::nanoseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
    if (!rp977::nextTicket(prepared->ticket,nowNs)) return;
    prepared->draws.animationLife=prepared->ticket.animationLife;
    prepared->draws.animationPhase=prepared->ticket.animationPhase;
    prepared->farClip = 512.0f;
    DBFrameParams params{}; params.frameCount = uint32_t(_frameCount.load(std::memory_order_relaxed));
    const bool preparationOK=rp977::prepareDrawFaces(params, prepared->ticket.source.centerEngine, prepared->farClip, prepared->draws, prepared->ticket.serial, _reflectionCallerGeometryRevision);
    {
        RP977DemandHeader h{};const auto& t=prepared->ticket;
        h.sceneEpoch=t.epoch;h.ticketSerial=t.serial;h.publication=t.publication;
        h.objectGeneration=t.source.objectGeneration;h.sourceRevision=t.source.sourceRevision;
        h.sceneRevision=prepared->draws.sceneGeneration;h.transformRevision=prepared->draws.transformGeneration;
        h.materialRevision=t.source.materialRevision;h.environmentRevision=t.source.environmentRevision;
        h.nativeFrame=params.frameCount;LARGE_INTEGER q{};QueryPerformanceCounter(&q);h.preparationQPC=q.QuadPart;
        h.rowCount=prepared->draws.demandCount;h.attemptedRows=prepared->draws.demandAttempted;
        h.gapMask=prepared->draws.gaps;h.flags=prepared->draws.demandFlags;
        if(preparationOK)h.flags|=RP977_DEMAND_PREPARATION_OK;
        if(h.gapMask&rp977::SourceChanged)h.flags|=RP977_DEMAND_STALE_SOURCE;
        if(h.gapMask && !h.rowCount)h.flags|=RP977_DEMAND_UNRESOLVED_IDENTITY;
        std::memcpy(h.probeUUID,t.source.uuid,16);
        std::lock_guard<std::mutex> lock(rp977::registryMutex);rp977::demandStore.publish(h,prepared->draws.demands.data());
    }
    if (!preparationOK) {
        // Removable bounded diagnostic: actual failed ticket, native frame and
        // snapshot, with first source site per kind. No readiness/scene changes.
        static uint32_t diagnosticSamples=0;
        const char* diagnosticPath=og_getenv("OA2_REFLECTION_GAP_FILE");
        if(diagnosticPath && *diagnosticPath && diagnosticSamples<64) {
            ++diagnosticSamples;
            if(FILE* f=std::fopen(diagnosticPath,"ab")) {
                LARGE_INTEGER qpc{}; QueryPerformanceCounter(&qpc);
                const auto& t=prepared->ticket;
                std::fprintf(f,"RP977 prep sample=%u qpc=%lld thread=%lu frame=%u epoch=%llu serial=%llu publication=%llu incarnation=%llu revision=%llu scene=%llu transform=%llu gaps=%u\n",
                  diagnosticSamples,(long long)qpc.QuadPart,(unsigned long)GetCurrentThreadId(),params.frameCount,
                  (unsigned long long)t.epoch,(unsigned long long)t.serial,(unsigned long long)t.publication,
                  (unsigned long long)t.source.objectGeneration,(unsigned long long)t.source.sourceRevision,
                  (unsigned long long)prepared->draws.sceneGeneration,(unsigned long long)prepared->draws.transformGeneration,prepared->draws.gaps);
                for(const auto& g:prepared->draws.gapSites) if(g.bit)
                  std::fprintf(f,"RP977 site sample=%u gap=%u localID=%u face=%u line=%u\n",diagnosticSamples,g.bit,g.localID,g.face,g.line);
                std::fclose(f);
            }
        }
        std::lock_guard<std::mutex> lock(rp977::registryMutex);
        rp977::registry.fail(prepared->ticket, RP977_NOT_READY);
        return;
    }
    _reflectionCallerPending = std::move(prepared);
}

void VulkanEngine::beginReflectionFrame() {
    // prepareFrame's existing successful fence wait retired this slot before
    // the worker was handed these inputs. No additional GPU wait is introduced.
    _reflectionOwner.retired(_currentFrame);
    SceneUBOData scene{}; LightBufferData lights{};
    std::memcpy(&scene, _resources.sceneUBOMapped(), sizeof(scene));
    std::memcpy(&lights, _resources.lightSSBOMapped(), sizeof(lights));
    static uint64_t s_atmCensusCapture = 0;   // [ATM-HOIST] captures inherit the main UBO's tail
    atmHoistCensus("capture", scene, atmhoist::cosChiOf(_atmLight0Directional ? _atmLight0Dir : scene.skyParam0),
                   s_atmCensusCapture);
    float skyKeyBytes[40]; std::memcpy(skyKeyBytes, scene.skyParam0, sizeof(skyKeyBytes));
    skyKeyBytes[35] = 0; // capture time is retained in radiance, not an endless dirty trigger
    uint64_t key = 1469598103934665603ull;
    auto hash = [&](const void* data, size_t bytes) {const auto* p=static_cast<const uint8_t*>(data);for(size_t i=0;i<bytes;++i){key^=p[i];key*=1099511628211ull;}};
    hash(skyKeyBytes,sizeof(skyKeyBytes));
    const TextureHandle handles[] = {_celestialSunHandle[_currentFrame],_celestialMoonHandle[_currentFrame]};
    for(auto handle:handles){hash(&handle,sizeof(handle));auto view=_resources.resolveTextureView(handle,VK_NULL_HANDLE);hash(&view,sizeof(view));}
    if(!key)key=1;
    const uint64_t nativeRevision=_resources.reflectionRevision();
    const uint64_t geometryRevision=_bodyFrameJob ? _bodyFrameJob->reflectionGeometryRevision : _reflectionCallerGeometryRevision;
    if(nativeRevision!=_reflectionNativeRevision || key!=_reflectionSkyRevision || geometryRevision!=_reflectionGeometryRevision){
        std::lock_guard<std::mutex> lock(rp977::registryMutex);rp977::registry.nativeRefresh();
        _reflectionNativeRevision=nativeRevision;_reflectionSkyRevision=key;_reflectionGeometryRevision=geometryRevision;
    }
    _reflectionOwner.expectSky(key);
    _reflectionOwner.bind(_currentFrame,_sceneDescSet[_currentFrame],_reflectionSelection,_frameCamera.position);
    _reflectionSelection.indoor(_currentFrame,_indoorCount,_indoorK,_indoorBoxes); // [INDOOR] after bind's disable()
    const bool celestial = !_frameSky.sunTextureId.isNull() || !_frameSky.moonTextureId.isNull()
                        || std::abs(_frameSky.moonScale-1.0f)>1e-4f;
    const bool ready = (_frameSky.sunTextureId.isNull() || _celestialSunReady[_currentFrame])
                    && (_frameSky.moonTextureId.isNull() || _celestialMoonReady[_currentFrame]);
    if (ready && !_reflectionOwner.busy()) {
        if (_reflectionOwner.skyKey()!=key) {
            _reflectionOwner.startSky(_ctx,_resources,_deferred,scene,lights,_sceneDescSet[_currentFrame],_currentFrame,key,celestial);
        } else {
            const auto prepared = _bodyFrameJob ? _bodyFrameJob->reflectionCapture : _reflectionCallerPending;
            if(prepared){
                const bool sourceCurrent = scene_get_generation()==prepared->draws.sceneGeneration
                    && scene_get_transform_generation()==prepared->draws.transformGeneration;
                static unsigned observedStarts=0;
                const char* diagnosticPath=og_getenv("OA2_ANIMATED_IBL_DIAGNOSTICS");
                if(diagnosticPath&&*diagnosticPath&&observedStarts<32){++observedStarts;if(FILE* f=std::fopen(diagnosticPath,"ab")){
                 std::fprintf(f,"RP1133 start sample=%u ticket=%llu sourceCurrent=%u scene=%llu/%llu transform=%llu/%llu nativeRevision=%llu phase=%llu atlas=%zu\n",observedStarts,(unsigned long long)prepared->ticket.serial,unsigned(sourceCurrent),(unsigned long long)prepared->draws.sceneGeneration,(unsigned long long)scene_get_generation(),(unsigned long long)prepared->draws.transformGeneration,(unsigned long long)scene_get_transform_generation(),(unsigned long long)nativeRevision,(unsigned long long)prepared->ticket.animationPhase,prepared->draws.atlas.size());std::fclose(f);
                }}
                if(!sourceCurrent || !_reflectionOwner.startLocal(_ctx,_resources,_deferred,scene,lights,_sceneDescSet[_currentFrame],_currentFrame,*prepared,celestial,_pbrCullEnabled)) {
                    std::lock_guard<std::mutex> lock(rp977::registryMutex);rp977::registry.fail(prepared->ticket,RP977_NOT_READY);
                }
            }
        }
    }
    _reflectionCanPrepare.store(ready && !_reflectionOwner.busy() && _reflectionOwner.skyKey()==key,std::memory_order_release);
}
#include "skin_pos16_pixel_probe.inl"
#include "skin_vq_probe.inl"

// VQUANT guard. Only when the quantised record is on: a skinned VB with skinnedVerts == 0 did not
// come through createSkinnedBuffer / createSkinnedBufferPacked (the ledger stamps every buffer they
// make, and tier copies carry the stamp), so its bytes are raw 84 B records. One line per buffer.
bool VulkanEngine::vqForeignSkinnedVB(BufferHandle h, const ResourceManager::InternalBuffer* vb) {
    if (!skinVertexQuantEnabled() || vb->skinnedVerts != 0 || vb->position16.reference[3]) return false;
    const uint64_t n = _vqForeignSkinnedDraws.fetch_add(1, std::memory_order_relaxed);
    static std::mutex seenMutex;                      // record may run on parallel recording threads
    static std::unordered_set<BufferHandle> seen;
    std::lock_guard<std::mutex> lock(seenMutex);      // slow path only: a foreign buffer exists at all
    if (seen.size() < 256 && seen.insert(h).second)
        std::fprintf(stderr, "[SKIN-VQ] FOREIGN skinned VB handle=%llu bytes=%u -- not created by the skinned upload; "
                     "draw SKIPPED (a hole, never a shard). Producer must use Renderer_CreateSkinnedBuffer or "
                     "renderer_create_buffer type 2. total=%llu\n",
                     (unsigned long long)h, vb->size, (unsigned long long)(n + 1));
    return true;
}

#include "decim_pixel_probe.inl"
