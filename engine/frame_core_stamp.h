/* frame_core_stamp.h -- STAMP: the engine stamps touched / visible meshes directly (CPU arc lane B, rung 2).
 *
 * WHAT IT REPLACES (app/OpenGirl.hs + src/Viewer/Frame/MeshEviction.hs @ebfd52de): every drawn or kept-visible
 * mesh UUID was inserted into two boxed Haskell `Set LLUUID`s -- `mcTouchedRef` (the LRU age batch drained by
 * flushTouches into mesh_touch_batch) and `visibleThisFrameRef` (the eviction pass's visSet) -- and the eviction
 * pass rebuilt visSet as the union of the current window and the last K pushed windows. Two writer families
 * (fbTouch: the engine's own built-mesh set read back into Haskell; kept-touch: the visible list sorted into a
 * Set) now stamp HERE, and the eviction pass reads visSet from here.
 *
 * THE STAMP IDENTITY. Window w = the stamps between advance w-1 and advance w (fcst_vis_advance is called where
 * the Haskell pass resets visibleThisFrameRef). At window P the legacy visSet is W_P u W_{P-1} u ... u W_{P-K}.
 * Per UUID we keep epoch = the LAST window it was vis-stamped in, so
 *     visSet(P) = { u : epoch[u] >= P - K }
 * exactly (max epoch >= P-K  <=>  stamped in some window of [P-K, P]; no epoch exceeds P).
 *
 * TOUCH. A touch-stamped UUID is appended once (deduped by a per-entry flush generation) to a pending list that
 * fcst_touch_flush hands to mesh_touch_batch with the flush's frameNum, at the same site as the Haskell drain
 * (the engine_fp_touch precedent): last_used_frame = frameNum is idempotent and commutative over keys.
 *
 * ORDER. Every materialised set is sorted ascending by the 16 raw bytes (memcmp order) == Data.Set LLUUID order.
 *
 * PIN CLASSES (CLAUDE.md PIN TAXONOMY): every entry point is PIN_RENDER (one caller thread: hs-render).
 *   fcst_vis_advance and fcst_touch_flush are PIN_SEQ(protect): called exactly at the visibleThisFrameRef reset
 *   and inside flushTouches. The kernels are FREE (POD in, POD out, no Haskell thunks, no engine locks here).
 * Not thread-safe by design. The same source compiles standalone into the QuickCheck selftest (stamp-selftest,
 * FCST_STANDALONE): no engine headers; malloc/realloc + <algorithm> only, no exceptions.
 */
#ifndef FRAME_CORE_STAMP_H
#define FRAME_CORE_STAMP_H

#include <stdint.h>

#ifndef FCST_API
#  if defined(FCST_STANDALONE)
#    define FCST_API
#  elif defined(_WIN32)
#    ifdef RENDERER_DLL_EXPORT
#      define FCST_API __declspec(dllexport)
#    else
#      define FCST_API __declspec(dllimport)
#    endif
#  else
#    define FCST_API __attribute__((visibility("default")))
#  endif
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* fcst_stamp flags */
#define FCST_TOUCH   1u     /* append to the pending touch list (deduped per flush) */
#define FCST_VIS     2u     /* vis-stamp at the current window */
/* census family in bits 8..11 (counted, no semantic effect) */
#define FCST_FAM_SHIFT 8u
#define FCST_FAM_W1   1u    /* fbTouch: the skinned self-build's built meshes */
#define FCST_FAM_W2   2u    /* kept-touch: the visible list's mesh ids */
#define FCST_FAM_W3   3u    /* per-draw Haskell writers, shipped once per eviction pass */
#define FCST_FAM_WARM 4u    /* kept-touch warm half: WARM candidates */

/* NEGCTL mask (gate legs / selftest only). bit0: the vis materialisation drops its SMALLEST member (output only).
 * bit1: fcst_skbuilt_stamp skips its first UUID in both stamps. bit2: the warm half drops its first WARM member. */
#define FCST_NEG_VIS  1u
#define FCST_NEG_W1   2u
#define FCST_NEG_WARM 4u    /* the warm half drops its first WARM member (list + touch) */

/* K = the legacy history length (visHistoryK, >= 1). */
FCST_API void     fcst_config(uint32_t k);
/* Stamp n 16-byte UUIDs. Returns the number of NEW entries (vis: epoch moved to P; touch: newly pending). */
FCST_API uint32_t fcst_stamp(const uint8_t* uuids16, uint32_t n, uint32_t flags);
/* Close window P (P++). */
FCST_API void     fcst_vis_advance(void);
/* |visSet(P)| (materialises + caches per P). */
FCST_API uint32_t fcst_vis_size(void);
/* Copy visSet(P), sorted ascending, 16 B/member; returns the full size (writes min(size, cap)). */
FCST_API uint32_t fcst_vis_members(uint8_t* out, uint32_t cap);
/* Internal (protect union): pointer to the materialised flat 16N buffer, valid until the next fcst call that
 * stamps or advances. */
FCST_API uint32_t fcst_vis_flat(const uint8_t** out);
/* The UUIDs vis-stamped in window P (sorted); oracle only. */
FCST_API uint32_t fcst_window_members(uint8_t* out, uint32_t cap);
/* The pending touch list (sorted); oracle only. */
FCST_API uint32_t fcst_pending_members(uint8_t* out, uint32_t cap);
/* Hand the pending list to mesh_touch_batch(frameNum) and clear it. Returns the count handed over. In
 * FCST_STANDALONE nothing is called; the list is cleared. */
FCST_API uint32_t fcst_touch_flush(uint64_t frameNum);

/* W2 kept vector: sort + unique n UUIDs into the module's kept vector; returns the unique count. */
FCST_API uint32_t fcst_kept_set(const uint8_t* uuids16, uint32_t n);
FCST_API uint32_t fcst_kept_size(void);
/* Stamp the kept vector (flags as fcst_stamp). */
FCST_API uint32_t fcst_kept_stamp(uint32_t flags);
/* Warm-half candidates: skipLane != 0 -> kept u fp; else fp \ kept. fp = sorted ascending unique 16N.
 * Writes a pointer to a module buffer (flat 16N, ascending) and returns the count. */
FCST_API uint32_t fcst_kept_cand(const uint8_t* fpSorted16, uint32_t fpN, uint32_t skipLane,
                                 const uint8_t** outCand);

/* W2 warm half core: cand (as fcst_kept_cand) -> filt(cand, n, flags, ctx) marks the WARM members -> the WARM subset
 * (ascending, cand order) is pending-touched (FAM_WARM) and copied out. Returns |WARM| (writes at most cap);
 * *outCandN = |cand|. The engine passes the batch tier filter; the selftest passes a model. NEGCTL bit2 (FCST_NEG_WARM)
 * drops the first WARM member from both the returned list and the touch stamps. */
typedef void (*FcstWarmFilter)(const uint8_t* uuids16, uint32_t n, uint8_t* outFlags, void* ctx);
FCST_API uint32_t fcst_kept_warm_core(const uint8_t* fpSorted16, uint32_t fpN, uint32_t skipLane,
                                      FcstWarmFilter filt, void* ctx, uint8_t* out, uint32_t cap,
                                      uint32_t* outCandN);

FCST_API void     fcst_negctl_set(uint32_t mask);
FCST_API uint32_t fcst_negctl_get(void);

/* Counters (index: meaning):
 *  0 stamp calls   1 uuids in (all)   2 W1 uuids   3 W2 uuids   4 W3 uuids   5 WARM uuids
 *  6 new vis epochs   7 new pending   8 advances   9 flushes   10 flushed uuids   11 materialisations
 *  12 table live (occupied)   13 table cap   14 rehashes   15 kept sets   16 kept unique total
 *  17 window P   18 grows   19 ns total (0 in STANDALONE)   20 last materialised size   21 refusals
 * Returns the number written. */
FCST_API uint32_t fcst_stats(uint64_t* out, uint32_t cap);

/* Selftest only: drop all state (a fresh session). */
FCST_API void     fcst_reset_all(void);

#ifdef __cplusplus
}
#endif

#endif /* FRAME_CORE_STAMP_H */
