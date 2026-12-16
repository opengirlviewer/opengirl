#pragma once
/* =====================================================================
 * chunkasync.h — CHUNKASYNC: flags + bake-content oracle (2026-08-19)
 * =====================================================================
 * R73 / TXSPLIT rung 2b. Prereg: _CHUNKASYNC_PREREG_2026-08-19.md.
 *
 * WHAT THIS RUNG DOES. flushPendingUploadsChunked (resource_manager.cpp)
 * submits the pending texture upload in 16-texture chunks and then does a
 * SYNCHRONOUS vkWaitForFences per chunk on the ENGINE frame thread, inside
 * endFrameBody — the span the render thread is parked on through
 * callerMutationBarrier. TXSPLIT measured that wait at 93.61 % of txcPendMs on
 * chunked frames, 1 912 ms over a TestVenue_repair leg, with NEGATIVE work-slopes
 * (R² < 0.03) — i.e. pure CPU round-trip latency, not GPU work.
 *
 * THE CHUNKING STAYS. The 16-texture chunk size and the per-chunk submit are
 * the 2026-06-10 TDR packet-size fix (4 device-losses in one day when a cold
 * load's 128 textures × mip-blit chains + BC7 encodes rode into the frame
 * submission). This rung removes the WAITING and nothing else.
 *
 * FLAG. OPENGIRL_CHUNK_ASYNC, DEFAULT ON, "=0" restores the synchronous
 * per-chunk fence wait byte-for-byte (project law: if a flag exists it is
 * opt-OUT). Auto-OFF, with one stdout line, when the device does not support
 * timelineSemaphore.
 *
 * OPENGIRL_CHUNK_ASYNC_SABOTAGE=1 — ORACLE PROOF ONLY, never a ship path. It
 * restores the per-chunk `runningBlocks = 0` reset WHILE async is live, i.e. it
 * deliberately re-creates the cross-chunk WAR on _bc7BlockBuffers[fi] that the
 * removed fence used to prevent. O-2 (bake block-content identity) MUST fail
 * under it; if it does not, O-2 does not discriminate and this rung must not
 * ship on it.
 *
 * OPENGIRL_CHUNK_ORACLE=1 — writes _chunkoracle.csv. Default OFF: oracle
 * scaffolding, not a shipped feature.
 *
 * ⚠ WHICH ORACLE, AND WHY IT IS NOT THE ONE THE PREREG NAMED. The prereg's O-2
 * was a PIXEL-level check: hash every tam::store bake payload (the exact bytes
 * that travelled through _bc7BlockBuffers[fi]) and require byte-identity between
 * the arms. That oracle is NOT OBTAINABLE ON THIS BOX and the smoke leg proved
 * it before any bar was read: `[TAM-BAKE] writes=0 bakeCpuDecodes=0` over a full
 * arrival phase. The tee only fires for items flagged `isBake`, and
 * j2c_decode.cpp:555 sets that as `tookCpuLane && t_lastNumComps >= 5` — this box
 * decodes on the GPU, so no upload is ever flagged and tam::store is never
 * called. Forcing the CPU lane would change the whole leg, and writing bake files
 * would pollute the owner's shared cache.
 *
 * The substitute is STRUCTURAL, and its limits are stated rather than papered
 * over: one row per recording call with that call's claimed BC7 block range.
 * The hazard the removed fence protected against is intra-frame REUSE of that
 * range, so overlapping ranges within one flush is exactly the defect — and the
 * SABOTAGE flag reproduces it on demand, which is what makes the oracle proven
 * rather than merely wired. It does NOT witness pixels; it witnesses the
 * allocation that produces them.
 * -------------------------------------------------------------------- */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <atomic>
#include <cstdint>
#include <cstdio>
#include <cstdlib>

namespace chunkasync {

/* Env intent only — NOT "async is live". The live decision additionally needs
 * device support for timelineSemaphore and is published by ResourceManager. */
inline bool wanted() {
    static const bool s_on = []() -> bool {
        const char* e = og_getenv("OPENGIRL_CHUNK_ASYNC");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return s_on;
}

inline bool sabotage() {
    static const bool s_on = []() -> bool {
        const char* e = og_getenv("OPENGIRL_CHUNK_ASYNC_SABOTAGE");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return s_on;
}

inline bool oracle() {
    static const bool s_on = []() -> bool {
        const char* e = og_getenv("OPENGIRL_CHUNK_ORACLE");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return s_on;
}

/* ---- O-2 transport: the BC7 block-range ledger ------------------------
 * Engine-thread only (recordPendingTextureCopiesRange is PIN_ENGINE), so no
 * synchronisation is needed on the FILE*.
 *
 * One row per recording call: which slice of _bc7BlockBuffers[slot] that call
 * claimed. Grouped by flushId (one flush = one frame's upload), any two rows
 * whose [blockStart, blockEnd) intersect are a chunk writing over a range
 * another chunk of the same frame is still having read out of it — the exact
 * race the removed per-chunk fence used to serialise away. ZERO overlaps is the
 * bar; OPENGIRL_CHUNK_ASYNC_SABOTAGE must produce overlaps, or the oracle does
 * not discriminate and this rung must not ship on it. */

inline void rangeRow(uint64_t flushId, uint32_t slot, uint32_t chunkSeq,
                     uint32_t blockStart, uint32_t blockEnd,
                     uint32_t texN, uint32_t overflowed) {
    if (!oracle()) return;
    static FILE* s_f = nullptr;
    static bool  s_tried = false;
    if (!s_tried) {
        s_tried = true;
        const char* p = og_getenv("OPENGIRL_CHUNK_ORACLE_PATH");
        s_f = fopen(p && p[0] ? p : "_chunkoracle.csv", "w");
        if (s_f) fprintf(s_f, "flushId,slot,chunkSeq,blockStart,blockEnd,texN,overflowed\n");
    }
    if (!s_f) return;
    fprintf(s_f, "%llu,%u,%u,%u,%u,%u,%u\n",
            static_cast<unsigned long long>(flushId), slot, chunkSeq,
            blockStart, blockEnd, texN, overflowed);
    if ((flushId % 32) == 0) fflush(s_f);
}

} // namespace chunkasync
