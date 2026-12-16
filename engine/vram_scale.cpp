// VRAM AUTO-SCALE — see vram_scale.h for the design and the scale-base argument.
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_scale.h"
#include "vk_context.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>

namespace vramscale {

namespace {

Result g_result;
bool   g_detected = false;

// Parse an env var as MB within [lo, hi]. Returns 0 (unset/invalid) otherwise, and
// says so on stderr — a silently-ignored knob is how an arm gets measured as its own
// control. Same discipline as atlasEnvSizeMB()/atlasTestMB() in resource_manager.cpp.
uint32_t envMB(const char* var, uint32_t lo, uint32_t hi) {
    const char* e = og_getenv(var);
    if (!e || !e[0]) return 0u;
    char* end = nullptr;
    const unsigned long v = std::strtoul(e, &end, 10);
    if (end == e || *end != '\0' || v < lo || v > hi) {
        std::fprintf(stderr, "[VRAMSCALE] %s=\"%s\" is not a size in %u..%u — ignored\n",
                     var, e, lo, hi);
        return 0u;
    }
    return static_cast<uint32_t>(v);
}

inline uint32_t clampU32(uint32_t v, uint32_t lo, uint32_t hi) {
    return v < lo ? lo : (v > hi ? hi : v);
}

// Snap to the nearest ATLAS_GRAIN_MB. Makes the fixed point robust to a card reporting
// its heap a few MB differently, instead of a one-MB difference flipping 2048 to 2047.
inline uint32_t snapMB(uint32_t mb) {
    const uint32_t g = ATLAS_GRAIN_MB;
    return ((mb + g / 2u) / g) * g;
}

}  // namespace

bool detected() { return g_detected; }

const Result& get() {
    if (!g_detected) {
        // HAZARD 1 MADE AUDIBLE. ResourceManager::vertexAtlasSize() latches its answer in
        // a function-local static on FIRST call. If anything reads it before detect() has
        // run, the shipped constant is pinned for the whole session and the auto-scale is
        // silently inert — the exact failure this project calls a collapsed state. So the
        // pre-detect read is not merely handled, it ANNOUNCES ITSELF. If this line ever
        // appears in a log, the call ordering in VulkanEngine::init has been broken.
        static bool warned = false;
        if (!warned) {
            warned = true;
            std::fprintf(stderr,
                "[VRAMSCALE] WARN pre-detect read — a budget was resolved BEFORE the device "
                "was queried, so the shipped constants are pinned for this session. The "
                "detect() call must precede ResourceManager::init(). Auto-scale is INERT.\n");
            std::fflush(stderr);
        }
        // Shipped constants, so a pre-detect read degrades to today's behaviour rather
        // than to zero. Never invent a number.
        g_result.vertexAtlasMB = SHIPPED_VERTEX_ATLAS_MB;
        g_result.indexAtlasMB  = SHIPPED_INDEX_ATLAS_MB;
        g_result.texFallbackMB = SHIPPED_TEX_FALLBACK_MB;
    }
    return g_result;
}

const Result& detect(VulkanContext* ctx, bool memoryBudgetSupported) {
    if (g_detected) return g_result;   // idempotent

    Result r;
    r.memBudgetExt = memoryBudgetSupported;

    // ---- DETECT ----------------------------------------------------------------
    // Device-local heaps of THE SELECTED physical device only. initPhysicalDevice has
    // already chosen one, so this cannot pick up an integrated GPU's shared heap — the
    // hazard that makes "sum over heaps" read dangerously.
    if (ctx && ctx->physicalDevice != VK_NULL_HANDLE) {
        uint64_t total = 0, budget = 0, mainHeap = 0;

        if (memoryBudgetSupported) {
            VkPhysicalDeviceMemoryBudgetPropertiesEXT mb = {};
            mb.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_BUDGET_PROPERTIES_EXT;
            VkPhysicalDeviceMemoryProperties2 p2 = {};
            p2.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_MEMORY_PROPERTIES_2;
            p2.pNext = &mb;
            vkGetPhysicalDeviceMemoryProperties2(ctx->physicalDevice, &p2);
            for (uint32_t i = 0; i < p2.memoryProperties.memoryHeapCount; ++i) {
                if (p2.memoryProperties.memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) {
                    const uint64_t sz = p2.memoryProperties.memoryHeaps[i].size;
                    total  += sz;                    // hardware constant, REPORTED only
                    budget += mb.heapBudget[i];      // allocation-aware
                    if (sz > mainHeap) mainHeap = sz;  // ⛔ the scale base
                    r.heapCount++;
                }
            }
        } else {
            VkPhysicalDeviceMemoryProperties p = {};
            vkGetPhysicalDeviceMemoryProperties(ctx->physicalDevice, &p);
            for (uint32_t i = 0; i < p.memoryHeapCount; ++i) {
                if (p.memoryHeaps[i].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) {
                    const uint64_t sz = p.memoryHeaps[i].size;
                    total += sz;
                    if (sz > mainHeap) mainHeap = sz;
                    r.heapCount++;
                }
            }
            // budget stays 0 → G3 simply does not fire. The SCALE BASE is unaffected,
            // which is the second reason heap.size is the right base: auto-scale
            // degrades to exactly its intended behaviour on a card with no
            // VK_EXT_memory_budget, instead of degrading to a guess.
        }
        r.totalMB    = static_cast<uint32_t>(total    / (1024u * 1024u));
        r.mainHeapMB = static_cast<uint32_t>(mainHeap / (1024u * 1024u));
        r.budgetMB   = static_cast<uint32_t>(budget   / (1024u * 1024u));
    }

    // ---- MODE ------------------------------------------------------------------
    const char* optOut = og_getenv("OPENGIRL_VRAM_AUTOSCALE");
    r.autoscale = !(optOut && optOut[0] == '0');

    // Diagnostic-only fake card size. Bounded 256..65536 because it is a CARD size, not
    // an atlas size — the 1..4095 uint32 bound belongs downstream, on the derived value.
    uint32_t scaleBase = r.mainHeapMB;   // ⛔ largest device-local heap, never the sum
    const uint32_t forced = envMB("OPENGIRL_VRAMSCALE_FORCE_MB", 256u, 65536u);
    if (forced) {
        r.forced  = true;
        scaleBase = forced;
        std::fprintf(stderr,
            "[VRAMSCALE] ***** FORCED vramHeapMB=%u (real %u) — DIAGNOSTIC ONLY. This run's "
            "VRAM footprint is synthetic and its performance numbers are not a "
            "measurement. *****\n", forced, r.mainHeapMB);
    }

    // ---- DERIVE ----------------------------------------------------------------
    if (!r.autoscale || scaleBase == 0) {
        // Pinned arm, or detection failed outright. Ship today's constants. A failed
        // detection must never silently produce a smaller atlas than shipped.
        r.vertexAtlasMB = SHIPPED_VERTEX_ATLAS_MB;
        r.indexAtlasMB  = SHIPPED_INDEX_ATLAS_MB;
        r.texFallbackMB = SHIPPED_TEX_FALLBACK_MB;
    } else {
        // ATLAS SIZING v2 (2026-09-07) — see vram_scale.h. The atlas is the SAFE budget
        // MINUS a fixed texture/framebuffer reserve, split 6:1 vtx:idx. Still derived off
        // heap.size (scaleBase) so it is reproducible on the bench box, but a fixed reserve
        // is a smaller slice of a bigger card, so the atlas grows with the GPU. All integer
        // arithmetic; uint64 on the multiplies (65536 * 900 overflows uint32 at the
        // FORCE_MB ceiling). texFB (the texture-governor budget) is UNCHANGED — still
        // 688/1000 of heap, an independent quantity from the atlas.
        const uint32_t usableBudgetMB = static_cast<uint32_t>(
            (static_cast<uint64_t>(scaleBase) * BUDGET_PERMILLE) / 1000ull);
        const uint32_t safeUsableMB = static_cast<uint32_t>(
            (static_cast<uint64_t>(usableBudgetMB) * SAFE_CEIL_PCT) / 100ull);
        // A/B knob: OPENGIRL_ATLAS_TEX_RESERVE_MB overrides the reserve (256..8192).
        const uint32_t reserveEnv = envMB("OPENGIRL_ATLAS_TEX_RESERVE_MB", 256u, 8192u);
        const uint32_t reserveMB  = reserveEnv ? reserveEnv : TEX_FB_RESERVE_MB;
        r.texReserveMB = reserveMB;
        const uint32_t atlasTotalMB =
            (safeUsableMB > reserveMB) ? (safeUsableMB - reserveMB) : 0u;
        // vtx = 6/7 of the atlas total (the other 1/7 is the index atlas, IDX_DIVISOR:1).
        uint32_t vtx = snapMB(static_cast<uint32_t>(
            (static_cast<uint64_t>(atlasTotalMB) * IDX_DIVISOR) / (IDX_DIVISOR + 1u)));
        uint32_t tfb = snapMB(static_cast<uint32_t>(
            (static_cast<uint64_t>(scaleBase) * TEXFB_PERMILLE) / 1000ull));
        // G1 — the uint32 wrap ceiling. `mb * 1024u * 1024u` in uint32 wraps to ZERO at
        // 4096, so 4095 is the largest representable atlas. Binds at vramHeapMB >= ~11900.
        if (vtx > ATLAS_MAX_MB) { vtx = ATLAS_MAX_MB; r.guardCeil = true; }
        // G2 — small-card floor. Below this a dense region black-shards (geometry never
        // uploaded), which is strictly worse than memory pressure.
        if (vtx < VTX_FLOOR_MB) { vtx = VTX_FLOOR_MB; r.guardFloor = true; }

        // ⛔ INDEX IS DERIVED FROM THE **FINAL** VERTEX SIZE, AFTER G1/G2 — NOT BEFORE.
        // The first build computed it before the clamps and the NEGCTL-2 witness caught
        // it: at a forced 12288 the vertex atlas clamps 4224 -> 4095 while the index
        // atlas kept following the UNCLAMPED 4224, giving 704 instead of 682 and a
        // 5.8:1 ratio where the shipped relationship is 6:1. Harmless in bytes, wrong in
        // kind -- "index follows the vertex atlas" has to mean the atlas actually built.
        uint32_t idx = vtx / IDX_DIVISOR;
        // Not snapped to the grid: the shipped 341 is not a multiple of 64, and forcing
        // it onto the grid would break the fixed point to make a number look tidier.
        if (idx > ATLAS_MAX_MB) { idx = ATLAS_MAX_MB; r.guardCeil  = true; }
        if (idx < IDX_FLOOR_MB) { idx = IDX_FLOOR_MB; r.guardFloor = true; }
        // [TEXFB-HEAP] (lane-ALPHA 2026-10-29; Envy ruling E80993C4 item 2, audit 57926F6D item 4). The fixed
        // 4,096 floor lifted the texture fallback ABOVE 688 per mille of every heap under ~5,953 MB -- ~100 % of
        // a 4 GB card -- i.e. the over-stating direction this fallback exists to avoid (texture_manager.cpp, the
        // 2026-08-04 note). The floor is now min(4,096, heap x 688 per mille): it never lifts the derived value,
        // so the derived value stands on every card. A heap >= ~5,953 MB never reached the floor, so nothing moves
        // there (BoxName, heap 5,954: 4,096 either way). DEFAULT-ON; OPENGIRL_TEXFB_FLOOR_HEAP=0 = the fixed 4,096.
        {
            const char* fe = og_getenv("OPENGIRL_TEXFB_FLOOR_HEAP");
            const bool floorFixed = (fe && fe[0] == '0');
            if (tfb < TEXFB_FLOOR_MB) {
                std::fprintf(stdout,
                    "[VRAMSCALE] TEXFB-HEAP texFallbackMB=%u (%u per mille of vramHeapMB=%u; the fixed floor would "
                    "give %u) floor=%s\n",
                    floorFixed ? TEXFB_FLOOR_MB : tfb, TEXFB_PERMILLE, scaleBase, TEXFB_FLOOR_MB,
                    floorFixed ? "fixed(OPENGIRL_TEXFB_FLOOR_HEAP=0)" : "heap");
                if (floorFixed) tfb = TEXFB_FLOOR_MB;
            }
        }

        // G3 — safe-ceiling clamp, DOWNWARD ONLY. Uses the allocation-aware budget (the
        // one job it is fit for): if another process — the voice stack is the live case —
        // has taken enough of the card that the derived atlases would breach 85% of what
        // we can actually allocate, scale BOTH down proportionally rather than let the
        // driver decide. On BoxName this is slack (the shipped configuration sits at
        // 78.5%) and does NOT fire, which is why the fixed point survives it.
        if (r.budgetMB > 0 && !r.forced) {
            const uint64_t ceil64 = (static_cast<uint64_t>(r.budgetMB) * SAFE_CEIL_PCT) / 100u;
            const uint64_t want   = static_cast<uint64_t>(vtx) + idx;
            if (want > ceil64 && want > 0) {
                const uint32_t nvtx = clampU32(static_cast<uint32_t>((vtx * ceil64) / want),
                                               VTX_FLOOR_MB, ATLAS_MAX_MB);
                const uint32_t nidx = clampU32(static_cast<uint32_t>((idx * ceil64) / want),
                                               IDX_FLOOR_MB, ATLAS_MAX_MB);
                std::fprintf(stderr,
                    "[VRAMSCALE] CLAMP vtx %u->%u idx %u->%u — derived atlases exceed %u%% of "
                    "the allocatable budget (%u MB). Another process is holding VRAM, or the "
                    "small-card floors do not fit this device.\n",
                    vtx, nvtx, idx, nidx, SAFE_CEIL_PCT, r.budgetMB);
                vtx = nvtx; idx = nidx; r.guardSafe = true;
            }
        }

        r.vertexAtlasMB = vtx;
        r.indexAtlasMB  = idx;
        r.texFallbackMB = tfb;
    }

    g_result   = r;
    g_detected = true;

    // ---- REPORT ----------------------------------------------------------------
    // BOTH columns: what was detected AND what was derived, plus which guards moved the
    // answer. A provenance line that records only the answer cannot be audited.
    char guards[96];
    guards[0] = '\0';
    if (r.guardCeil)  std::strcat(guards, "ceil,");
    if (r.guardFloor) std::strcat(guards, "floor,");
    if (r.guardSafe)  std::strcat(guards, "safe,");
    if (guards[0] == '\0') std::strcpy(guards, "none");
    else guards[std::strlen(guards) - 1] = '\0';

    // vramHeapMB is printed FIRST and totalMB beside it, because the two differing is
    // the finding: a device-local heap count above 1 means the card exposes a BAR window
    // that is device-local but cannot host a large allocation, and summing them would
    // silently oversize every budget derived here.
    std::fprintf(stdout,
        "[VRAMSCALE] INIT detected: vramHeapMB=%u totalDevLocalMB=%u budgetMB=%u "
        "devLocalHeaps=%u memBudgetExt=%d\n",
        r.mainHeapMB, r.totalMB, r.budgetMB, r.heapCount, r.memBudgetExt ? 1 : 0);
    std::fprintf(stdout,
        "[VRAMSCALE] DERIVED vertexAtlasMB=%u (shipped %u) indexAtlasMB=%u (shipped %u) "
        "texFallbackMB=%u (shipped %u) texReserveMB=%u mode=%s%s guards=%s\n",
        r.vertexAtlasMB, SHIPPED_VERTEX_ATLAS_MB,
        r.indexAtlasMB,  SHIPPED_INDEX_ATLAS_MB,
        r.texFallbackMB, SHIPPED_TEX_FALLBACK_MB,
        r.texReserveMB,
        r.autoscale ? "auto" : "pinned", r.forced ? "+forced" : "", guards);
    std::fflush(stdout);

    return g_result;
}

}  // namespace vramscale
