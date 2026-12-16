#pragma once
/* =====================================================================
 * txsplit.h — TXSPLIT: the crTexCopyMs attribution instrument (2026-08-19)
 * =====================================================================
 * Rung 1 of the arrival-record ladder. Spec: _ARRIVALRECORD_RUNG1_SPEC_2026-08-19.md,
 * prereg: _TXSPLIT_PREREG_2026-08-19.md.
 *
 * WHY. [IN1] rung B3 already ships crTexCopyMs and proved it is ~78 % of cmdRecordMs
 * settled and ~99 % of it on arrival-burst frames (f126: 135.66 of 137.01 ms). What it
 * does NOT say is WHICH of the four fused consumers inside vk_engine.cpp:8319-8402 owns
 * that mass:
 *
 *   (1) flushPendingUploadsChunked / recordPendingTextureCopies   (:8356 branch)
 *   (2) recordPendingTierCopies                                   (:8365)
 *   (3) S2G_Prod_RecordDispatch                                   (:8381)
 *   (4) recordSkinnedSSBOUpload                                   (:8392)
 *
 * Those four select four different, mutually exclusive rung-2 mechanisms. This header is
 * the ~150-line instrument that chooses between them from a menu declared in advance.
 *
 * CLASS: FREE. QueryPerformanceCounter reads and relaxed counters only. No lock is taken,
 * no node changes PIN class, no node moves lane, SE_max is unaffected, and PIN_SEQ is not
 * engaged (no draw, feed, or arming order is read or written). NOTHING MOVED.
 *
 * TRANSPORT — and the one deliberate divergence from the spec. The spec END-appends 13
 * columns to the leg perf CSV. That CSV is written by HASKELL (PerfTrace.hs:2429); there is
 * no engine-side append path into it, so columns would require a cabal build. This rung
 * writes an engine-side SIDECAR CSV instead. Two properties fall out, both good:
 *
 *   - the Haskell exe is untouched, so arm and control are the SAME opengirl.exe and the
 *     overhead guard is a pure DLL swap;
 *   - every value in a row, INCLUDING its own crTexCopyMs (txcTotalMs), comes from the same
 *     two QPC stamps in the same endFrameBody() call. The frame-alignment hazard the spec
 *     warns about (Renderer_GetFrameStats() returns the engine's LAST COMPLETED frame, which
 *     is how the legacy fenceWaitMs column earned its one-frame lag, r=0.837 at lag -1)
 *     CANNOT occur here. There is nothing to "harmonise" and nothing to straddle.
 *
 * THREADING. Two threads touch this:
 *   - the ENGINE frame thread runs the whole :8319-8402 bracket and every chunk counter,
 *     and is the SOLE writer of the row;
 *   - hs-render runs createTextureBatch and touches ONLY batchWaitTicks/batchN.
 * Disjoint fields, and every accumulator is a relaxed atomic anyway. This is a diagnostic
 * tally, never a synchronisation edge — same contract as submit_census.h, whose pattern
 * this header follows deliberately.
 *
 * FLAG. OPENGIRL_TXSPLIT, DEFAULT OFF, "=1" opts in (owner directive 2026-09-07, voice:
 * diagnostics never ship default-on — this wrote a `_txsplit.csv` row every frame + an
 * fflush every 60 frames, a per-frame file write and a prime hitch suspect on a busy or
 * full disk). Off = the QPC reads are skipped and no file is written. This is CLASS: FREE
 * (relaxed counters + QPC only); nothing feature-facing depends on it, so default-off
 * changes no drawn output. OPENGIRL_TXSPLIT_PATH overrides the sidecar path (default
 * "_txsplit.csv" in the run dir).
 * -------------------------------------------------------------------- */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <atomic>
#include <cstdint>
#include <cstdio>
#include <cstdlib>

#ifdef _WIN32
#include <windows.h>
#endif

namespace txsplit {

/* ---- arming ---------------------------------------------------------- */

inline bool enabled() {
    static const bool s_on = []() -> bool {
        const char* e = og_getenv("OPENGIRL_TXSPLIT");
        return e && e[0] == '1' && e[1] == '\0';   // default OFF; opt-in with =1
    }();
    return s_on;
}

#ifdef _WIN32
inline double ticksToMs() {
    static const double s_toMs = []() -> double {
        LARGE_INTEGER f;
        QueryPerformanceFrequency(&f);
        return f.QuadPart ? (1000.0 / static_cast<double>(f.QuadPart)) : 0.0;
    }();
    return s_toMs;
}

inline int64_t now() {
    LARGE_INTEGER t;
    QueryPerformanceCounter(&t);
    return t.QuadPart;
}
#else
inline double ticksToMs() { return 0.0; }
inline int64_t now() { return 0; }
#endif

/* ---- per-frame accumulators ------------------------------------------
 * QPC TICKS, not ms: converted once at row-write time, so no float rounding
 * accumulates across chunks. */

inline std::atomic<uint64_t> g_chunkSubTicks{0};   // sum of vkQueueSubmit walls   (:5673)
inline std::atomic<uint64_t> g_chunkWaitTicks{0};  // sum of vkWaitForFences walls (:5689)  <-- THE READ
inline std::atomic<uint64_t> g_chunkRecTicks{0};   // sum of record walls          (:5661)
inline std::atomic<uint32_t> g_chunkN{0};          // chunks this frame
inline std::atomic<uint32_t> g_texN{0};            // textures flushed this frame
inline std::atomic<uint32_t> g_mipN{0};            // vkCmdBlitImage calls this frame (exact)
inline std::atomic<uint64_t> g_batchWaitTicks{0};  // createTextureBatch UINT64_MAX wait (:5251)
inline std::atomic<uint32_t> g_batchN{0};          // createTextureBatch calls

/* CHUNKASYNC (rung 2b): the wait that rung 2b MOVED, measured where it landed.
 * awaitChunkUploads() runs on hs-render (prepareFrame -> cleanupStagingBuffers,
 * and createTextureBatch -> drainBC7Readback). If the chunk stall merely
 * relocated from PIN_ENGINE to PIN_RENDER instead of being deleted, THIS is the
 * column that says so, and the prereg's P-1 bar counts it against the win. */
inline std::atomic<uint64_t> g_lateWaitTicks{0};   // sum of awaitChunkUploads walls
inline std::atomic<uint32_t> g_lateWaitN{0};       // times the gate actually blocked
inline std::atomic<uint32_t> g_asyncLive{0};       // 1 = chunk uploads ran async this build+device

inline void addChunkSub(int64_t t0, int64_t t1) {
    g_chunkSubTicks.fetch_add(static_cast<uint64_t>(t1 - t0), std::memory_order_relaxed);
}
inline void addChunkWait(int64_t t0, int64_t t1) {
    g_chunkWaitTicks.fetch_add(static_cast<uint64_t>(t1 - t0), std::memory_order_relaxed);
}
inline void addChunkRec(int64_t t0, int64_t t1) {
    g_chunkRecTicks.fetch_add(static_cast<uint64_t>(t1 - t0), std::memory_order_relaxed);
    g_chunkN.fetch_add(1, std::memory_order_relaxed);
}
inline void addTex(uint32_t n)  { g_texN.fetch_add(n, std::memory_order_relaxed); }
inline void addMips(uint32_t n) { g_mipN.fetch_add(n, std::memory_order_relaxed); }
inline void addBatchWait(int64_t t0, int64_t t1) {
    g_batchWaitTicks.fetch_add(static_cast<uint64_t>(t1 - t0), std::memory_order_relaxed);
    g_batchN.fetch_add(1, std::memory_order_relaxed);
}
inline void addLateWait(int64_t t0, int64_t t1) {
    g_lateWaitTicks.fetch_add(static_cast<uint64_t>(t1 - t0), std::memory_order_relaxed);
    g_lateWaitN.fetch_add(1, std::memory_order_relaxed);
}
inline void setAsyncLive(bool on) { g_asyncLive.store(on ? 1u : 0u, std::memory_order_relaxed); }

/* ---- the row ---------------------------------------------------------
 * Written once per frame at :8402 by the engine frame thread, the sole writer.
 *
 * txcTotalMs IS crTexCopyMs, recomputed from the same two stamps the engine uses at
 * vk_engine.cpp:9071 — carried on the line so the tiling bar is self-contained and needs
 * no join to prove itself.
 *
 * Two residuals, deliberately:
 *   txcResidMs      = total - (pend+tier+s2g+skin). Near-zero BY CONSTRUCTION (the four
 *                     stamps partition the bracket), which is the strongest possible P-1
 *                     outcome but also a vacuous one on its own -- it can only catch a
 *                     MISPLACED stamp, which is exactly the failure the spec names as the
 *                     one real risk of this rung.
 *   txcChunkResidMs = pend - (sub+wait+rec). NOT vacuous: it is the real
 *                     vkAllocateCommandBuffers / vkCreateFence / vkDestroyFence /
 *                     vkFreeCommandBuffers overhead of the chunk loop, unattributed until
 *                     now. Added because P-1 alone would have been vacuous -- the crTailMs
 *                     lesson (complete the instrument, do not relax the bar).
 */
inline void writeRow(uint64_t frame,
                     int64_t tRGBuild, int64_t tPend, int64_t tTier,
                     int64_t tS2g, int64_t tSkin,
                     uint32_t auxDelta) {
    if (!enabled()) return;
    static FILE* s_f = nullptr;
    static bool  s_tried = false;
    if (!s_tried) {
        s_tried = true;
        const char* p = og_getenv("OPENGIRL_TXSPLIT_PATH");
        s_f = fopen(p && p[0] ? p : "_txsplit.csv", "w");
        if (s_f) {
            fprintf(s_f,
                "frame,txcTotalMs,txcPendMs,txcTierMs,txcS2gMs,txcSkinMs,txcResidMs,"
                "txcChunkN,txcChunkSubMs,txcChunkWaitMs,txcChunkRecMs,txcChunkResidMs,"
                "txcTexN,txcMipN,txcBatchWaitMs,txcBatchN,txcAuxDelta,"
                "txcLateWaitMs,txcLateWaitN,txcAsync\n");
        }
    }
    if (!s_f) return;

    const double toMs = ticksToMs();
    const double total = static_cast<double>(tSkin  - tRGBuild) * toMs;
    const double pend  = static_cast<double>(tPend  - tRGBuild) * toMs;
    const double tier  = static_cast<double>(tTier  - tPend)    * toMs;
    const double s2g   = static_cast<double>(tS2g   - tTier)    * toMs;
    const double skin  = static_cast<double>(tSkin  - tS2g)     * toMs;
    const double resid = total - (pend + tier + s2g + skin);

    const uint32_t chunkN = g_chunkN.exchange(0, std::memory_order_relaxed);
    const double   cSub   = static_cast<double>(g_chunkSubTicks.exchange(0, std::memory_order_relaxed)) * toMs;
    const double   cWait  = static_cast<double>(g_chunkWaitTicks.exchange(0, std::memory_order_relaxed)) * toMs;
    const double   cRec   = static_cast<double>(g_chunkRecTicks.exchange(0, std::memory_order_relaxed)) * toMs;
    const double   cResid = pend - (cSub + cWait + cRec);
    const uint32_t texN   = g_texN.exchange(0, std::memory_order_relaxed);
    const uint32_t mipN   = g_mipN.exchange(0, std::memory_order_relaxed);
    const double   bWait  = static_cast<double>(g_batchWaitTicks.exchange(0, std::memory_order_relaxed)) * toMs;
    const uint32_t batchN = g_batchN.exchange(0, std::memory_order_relaxed);
    const double   lWait  = static_cast<double>(g_lateWaitTicks.exchange(0, std::memory_order_relaxed)) * toMs;
    const uint32_t lWaitN = g_lateWaitN.exchange(0, std::memory_order_relaxed);
    const uint32_t async  = g_asyncLive.load(std::memory_order_relaxed);

    fprintf(s_f, "%llu,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,%u,%.4f,%.4f,%.4f,%.4f,%u,%u,%.4f,%u,%u,%.4f,%u,%u\n",
            static_cast<unsigned long long>(frame),
            total, pend, tier, s2g, skin, resid,
            chunkN, cSub, cWait, cRec, cResid,
            texN, mipN, bWait, batchN, auxDelta,
            lWait, lWaitN, async);

    /* Buffered writes; flush on a cadence so a leg that is cut short still lands its bulk.
     * 60 frames is ~1-3 s of tail at replay rates, and the flush costs nothing beside the
     * per-frame vkQueueSubmit this row is measuring. */
    if ((frame % 60) == 0) fflush(s_f);
}

} // namespace txsplit
