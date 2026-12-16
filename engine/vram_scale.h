// ===========================================================================
// VRAM AUTO-SCALE — one authority for every device-memory budget.
// ===========================================================================
// Owner directive 2026-08-11: "auto-scale vram usage for the discrete GPU
// vulkan detects at the start of each launch, that was always the plan."
// Full rationale, enumeration and bars: `_VRAMSCALE_PREREG_2026-08-12.md`.
//
// THE SYMPTOM THIS EXISTS FOR. On main (RTX 3070, 8 GB) buildings behind the
// avatar do not pop in during orbit; on BoxName (RTX 2060, 6 GB) they do.
// Buildings are mesh geometry, mesh geometry lives in the device vertex/index
// atlas, and that atlas was a hardcoded 2048 MB on every card in the world.
// The TEXTURE lane has been budget-relative for months (evict@0.80/skip@0.90 of
// the live queried budget, and the whole TextureCache.hs residency ladder) — it
// already grew with the card. The atlas lane never did. ~2.7 GB of a 3070 was
// unreachable by geometry.
//
// ⛔ THE SCALE BASE IS heap.size, NOT heapBudget — AND THAT IS THE WHOLE
// DESIGN. The obvious move is to scale off VkPhysicalDeviceMemoryBudgetProperties
// heapBudget. It is wrong here, for a MEASUREMENT reason rather than a
// correctness one: heapBudget is allocation-aware, so it moves with whatever
// else is resident on the GPU at launch. Size the atlas from it and two legs
// launched an hour apart get DIFFERENT ATLAS SIZES — every A/B this project runs
// silently becomes uninterpretable. A non-reproducible measurement rig is a
// worse defect than the one this module fixes. heap.size is a hardware constant:
// same number every launch, forever.
//
// heapBudget is therefore kept for exactly two jobs: a DOWNWARD-ONLY safety
// clamp (G3), and provenance printing. That also disposes of the voice-stack
// coexistence case — ~5.25 GB of voice residency on main would, under the naive
// design, have shrunk the atlas for a whole session on the strength of a
// transient.
//
// ⛔ AND THE SCALE BASE IS THE LARGEST DEVICE-LOCAL HEAP, NOT THEIR SUM.
// This was a PREDICTED hazard that FIRED, by a mechanism the prediction got wrong.
// The prereg flagged "sum over heaps reads dangerously" and guessed the danger was a
// second GPU. Measured on BoxName 2026-08-12, the real thing is on the SAME card:
//
//     heap[0] size=5.82 GB DEVICE_LOCAL   <- the VRAM
//     heap[1] size=15.93 GB               <- system RAM, not device-local
//     heap[2] size=0.21 GB DEVICE_LOCAL   <- the resizable-BAR / host-visible window
//
// Summing the device-local heaps gives 6169 MB and sizes the atlas as though 215 MB of
// BAR aperture were VRAM a 2 GB buffer could live in. It cannot: that window is a
// separate small aperture, and no single large allocation can draw on both heaps. The
// first build of this module did exactly that and derived 2056/342/4112 instead of
// 2048/341/4096 — a 0.4% error that the exact-fixed-point bar caught immediately.
// The largest device-local heap is "how much VRAM one big allocation can actually draw
// on", which is the only quantity an atlas size may be a fraction of.
//
// ATLAS SIZING v2 (2026-09-07, owner directive "grow the mesh atlas to the real VRAM
// limit"). The v1 flat 344/1000-of-heap left the geometry lane starving the card of its
// own headroom. Measured on BoxName at the TestVenue 52-avatar torture load ([POOL-SPLIT],
// 2026-09-07): the vertex atlas pinned at 93% (usedVMB 1907 / cap 2048) while the WHOLE
// card sat at 78.4% of budget (usedMB 4233 / 5400 = atlas 2389 + texTrue 630 + residual
// 1204 + imgSlack 10). ~1.5 GB of a 6 GB card was reachable by nothing. Eviction then
// had to either churn (evict/reload) or, if suppressed, starve new loads so avatars
// stayed clouds — a proven lose-lose. Neither eviction direction works; the atlas had to
// be bigger.
//
// v2 sizes the atlas as "the SAFE budget MINUS a fixed texture/framebuffer reserve",
// still derived off heap.size (so it is REPRODUCIBLE on the bench box — see the scale-
// base block above), but GROWING WITH THE CARD, because a fixed reserve is a smaller
// slice of a bigger card:
//
//     usableBudget = heap * BUDGET_PERMILLE/1000       (reproducible budget estimate)
//     safeUsable   = usableBudget * SAFE_CEIL_PCT/100   (85% safe ceiling)
//     atlasTotal   = safeUsable - TEX_FB_RESERVE_MB     (the atlas takes the rest)
//     vertex       = atlasTotal * 6/7  (snapped to 64 MB grid)  ; index = vertex / 6
//     texFB        = 688/1000 of heap  (UNCHANGED — the texture-governor budget, not an
//                                       allocation; still 2x the v1 vertex per-mille)
//
// BoxName (heap 5955): vertex 2048 -> 2304, index 341 -> 384; full-load device commit
//   climbs 78.4% -> ~83.9% of budget, staying under the 85% safe ceiling, and the vertex
//   atlas drops from 93% to ~83% occupied so it no longer churns/starves.
// an 8 GB card (heap ~8036): vertex ~3648, index ~608 — the owner's 3-3.5 GB target,
//   because 1900 MB of reserve is only ~24% of that card, not ~32% of a 6 GB one.
//
// The old byte-identical calibration (344/1000 reproduced the shipped 2048 exactly) is
// DELIBERATELY superseded: growing the atlas is the whole point. OPENGIRL_VRAM_AUTOSCALE=0
// still pins the historical 2048/341 (the SHIPPED_* constants below), and
// OPENGIRL_ATLAS_TEX_RESERVE_MB tunes the reserve for A/B.
// ===========================================================================
#pragma once

#include <cstdint>

struct VulkanContext;

namespace vramscale {

// What was DETECTED and what was DERIVED — both, because a provenance record
// that keeps only the answer cannot be audited.
struct Result {
    // --- detected ---
    uint32_t totalMB      = 0;      // SUM of device-local heap.size — reported, NOT the base
    uint32_t mainHeapMB   = 0;      // LARGEST device-local heap — ⛔ THIS is the scale base
    uint32_t budgetMB     = 0;      // sum of device-local heapBudget — allocation-aware
    uint32_t heapCount    = 0;      // how many device-local heaps (>1 means a BAR window exists)
    bool     memBudgetExt = false;  // VK_EXT_memory_budget enabled on the device
    // --- derived ---
    uint32_t vertexAtlasMB  = 0;
    uint32_t indexAtlasMB   = 0;
    uint32_t texFallbackMB  = 0;
    uint32_t texReserveMB   = 0;   // v2: device VRAM held back for textures/FB (the reserve)
    // --- how ---
    bool     autoscale    = false;  // false = OPENGIRL_VRAM_AUTOSCALE=0, shipped constants pinned
    bool     forced       = false;  // OPENGIRL_VRAMSCALE_FORCE_MB — diagnostic, run is not a measurement
    bool     guardCeil    = false;  // G1 — clamped to ATLAS_MAX_MB (the uint32 wrap bound)
    bool     guardFloor   = false;  // G2 — raised to the small-card floors
    bool     guardSafe    = false;  // G3 — scaled down under 0.85 * budgetMB
};

// Shipped constants — the fixed point, and what `OPENGIRL_VRAM_AUTOSCALE=0` pins.
// Mirrors ResourceManager::VERTEX_ATLAS_SIZE / INDEX_ATLAS_SIZE and the
// texture_manager fallback. Kept in MB so the derivation is integer arithmetic
// end to end (no float rounding between a detected number and a constant).
inline constexpr uint32_t SHIPPED_VERTEX_ATLAS_MB = 2048u;
inline constexpr uint32_t SHIPPED_INDEX_ATLAS_MB  =  341u;
inline constexpr uint32_t SHIPPED_TEX_FALLBACK_MB = 4096u;

// The VRAM heap this project was tuned on, AS VULKAN REPORTS IT — 5954 MB on a card sold
// as "6 GB". Used ONLY to document the calibration; the derivation never reads it.
inline constexpr uint32_t TUNED_HEAP_MB = 5954u;

// Per-mille of the VRAM heap. VTX_PERMILLE is the v1 vertex fraction — RETAINED only to
// document the v2 texFB relationship (TEXFB is still 2x it) and the autoscale-off pin; it
// no longer drives the vertex atlas size (v2 uses BUDGET_PERMILLE/reserve — see below and
// the header block). TEXFB_PERMILLE still derives the texture-governor budget off heap.
inline constexpr uint32_t VTX_PERMILLE   = 344u;   // v1 only; superseded for the atlas
inline constexpr uint32_t TEXFB_PERMILLE = 688u;   // deliberately 2 x VTX_PERMILLE
inline constexpr uint32_t IDX_DIVISOR    =   6u;   // the shipped 6:1 vertex:index ratio

// --- ATLAS SIZING v2 (2026-09-07) — see the header block for the derivation & budget ---
// Reproducible estimate of the ALLOCATABLE budget as a fraction of the VRAM heap.size.
// BoxName: 5955 * 900/1000 = 5360 vs the driver's live budget of 5400 — a hair
// conservative, and a FIXED fraction of a hardware constant so the bench box gets the
// same number every launch. (Do NOT scale off live heapBudget here: it moves with
// residency and destroys A/B reproducibility — the whole reason for the scale-base rule.)
inline constexpr uint32_t BUDGET_PERMILLE = 900u;

// Device VRAM held back for everything that is NOT the mesh atlas — textures, G-buffer,
// depth, swapchain, engine SSBOs, staging. Measured non-atlas at the TestVenue 52-avatar
// torture load = 630 (texTrue) + 1204 (residual) + 10 (imgSlack) = 1844 MB; 1900 keeps
// ~56 MB margin. The atlas takes the REST of the safe budget — the owner's "load until
// the real VRAM limit" directive. Env-tunable for A/B via OPENGIRL_ATLAS_TEX_RESERVE_MB
// (a LARGER reserve => a SMALLER atlas, more room for textures/FB).
// 1900 -> 1200 (2026-09-18). This reserve is SUBTRACTED from the safe budget before the atlas is
// derived (see the formula at the top of this header), so it is the lever that decides how big the vertex
// atlas can be. At 1900 the derivation gave 2304 MB on BoxName and the L3 ladder -- which needs ~556 MB
// more band bytes -- produced 38,385 allocation refusals and spilled to the host atlas over PCIe. At 1200
// the SAME per-card derivation gives 2880 MB and the refusals go to ZERO, with no host spill and no
// device-lost, and p99 frame time is unchanged. It stays a per-card derivation, so a bigger GPU gets a
// bigger atlas automatically. Opt-out: OPENGIRL_ATLAS_TEX_RESERVE_MB=1900 restores the old value.
// 1200 -> 1900 (2026-09-22, R2 / P0): 1200 existed only to hold decode-time band bytes, which R2 deletes. Left at
// 1200 it cost the texture side 700 MB: on the TestVenue eep replay (leg p0STOP, bands off, reserve 1200) the VRAM
// governor sat at 4,896 of 5,400 MB from the start, [TEX-BACKLOG] pinned at its 512 MB cap, and all 54 avatars
// were still waiting on textures at capture EOF. Ladder residency must earn atlas bytes (R4), not reserve them.
inline constexpr uint32_t TEX_FB_RESERVE_MB = 1900u;

// Atlas sizes snap to this grid so the fixed point tolerates driver/card reporting
// differences instead of depending on an exact MB.
inline constexpr uint32_t ATLAS_GRAIN_MB = 64u;

// ⚠ 4095, NOT 4096, AND THAT IS THE WHOLE POINT. ResourceManager::vertexAtlasSize()
// computes `mb * 1024u * 1024u` in UINT32; at mb=4096 that is 4294967296, which wraps
// to ZERO — a "4 GB atlas" request silently producing a 0-byte atlas. The existing
// OPENGIRL_ATLAS_TEST_MB range check (resource_manager.cpp) is 1..4095 for exactly this
// reason, and a derived value is under precisely the same constraint. A 12 GB card
// reaches this clamp, so it is exercised, not theoretical.
inline constexpr uint32_t ATLAS_MAX_MB = 4095u;

// Small-card floors. Below these a dense region black-shards — geometry never
// uploaded at all — which is strictly worse than memory pressure. 512 is one third
// of the 1536 MB value that shipped from 2026-06-02 to 2026-08-09, i.e. inside
// known-good territory rather than invented.
inline constexpr uint32_t VTX_FLOOR_MB   =  512u;
inline constexpr uint32_t IDX_FLOOR_MB   =   85u;   // 512/6, matching the shipped ratio
inline constexpr uint32_t TEXFB_FLOOR_MB = 4096u;   // [TEXFB-HEAP] 10-29: applied ONLY under OPENGIRL_TEXFB_FLOOR_HEAP=0;
                                                     // by default the floor is min(4096, heap x 688 per mille) (vram_scale.cpp)

// The safe ceiling already documented at resource_manager.h ("Safe ceiling 85% =
// 4590MB; DEVICE-LOST band starts at 90.6%"). G3 only ever clamps DOWNWARD.
inline constexpr uint32_t SAFE_CEIL_PCT = 85u;

// Run detection + derivation ONCE, from VulkanEngine::init, after the logical
// device exists (the extension must be ENABLED, not merely supported, for
// heapBudget to mean anything) and BEFORE ResourceManager::init reads the atlas
// sizes. Idempotent: a second call is a no-op and returns the first result.
// Prints the [VRAMSCALE] INIT + DERIVED block.
const Result& detect(VulkanContext* ctx, bool memoryBudgetSupported);

// The resolved values. Safe to call before detect() — returns the shipped
// constants and raises a loud [VRAMSCALE] WARN, which is how hazard #1
// (static-init order: vertexAtlasSize() latches its answer in a function-local
// static on first call) is made to announce itself rather than silently pin the
// pre-detection value.
const Result& get();
bool detected();

}  // namespace vramscale
