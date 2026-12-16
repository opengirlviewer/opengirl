#pragma once
/* =====================================================================
 * submit_census.h — V1-f auxiliary queue-submit census (2026-08-10)
 * =====================================================================
 * Board _NEXTRUNG_BOARD_2026-08-10.md  1.3.1 closes the "does the GPU span
 * contain idle bubbles" question with slope dGPU/dTotal = 0.0008 ms/ms, and
 * then names the one thing it did NOT directly count: vkQueueSubmit calls per
 * frame. If that were ever > 1, a future engine change could reintroduce a
 * real mid-frame CPU dependency that TEST 2 would only catch later, as a
 * rising slope, after the conclusion had already been built on.
 *
 * This is that counter's AUXILIARY half. The FRAME command buffer's own
 * submits live on VulkanEngine (_frameSubmitsThisFrame) and are what bar P7
 * judges (== 1 every frame). This global counts the OTHER submits that reach
 * the same graphics queue — texture-upload batches and endSingleTimeCommands —
 * which are exactly the mid-frame CPU-dependency class the guard exists for,
 * and which would make a single lumped counter read > 1 and fail P7 for the
 * wrong reason. Named, not lumped.
 *
 * One relaxed atomic increment per submit. There is no per-frame or per-draw
 * cost: these sites already do a full queue submit.
 * -------------------------------------------------------------------- */

#include <atomic>
#include <cstdint>

namespace submitcensus {

/* Monotonic across process life; the engine snapshots it at frame start and
 * publishes the per-frame delta. Relaxed ordering is correct: this is a
 * diagnostic tally, never a synchronisation edge. */
inline std::atomic<uint64_t> g_auxQueueSubmits{0};

inline void noteAuxSubmit() {
    g_auxQueueSubmits.fetch_add(1, std::memory_order_relaxed);
}

inline uint64_t auxSubmitTotal() {
    return g_auxQueueSubmits.load(std::memory_order_relaxed);
}

} // namespace submitcensus
