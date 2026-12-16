/* frame_core_vis.h -- VISCORE: the render thread's visible-set algebra in C++ (CPU arc lane B, rung 1).
 *
 * WHAT IT REPLACES (app/OpenGirl.hs @39cbc87b): on every scene-double-buffer (worker bundle) frame the
 * render thread re-derived, from the ~14k-row boxed `visible` list, (1) the sticky cull-departure hysteresis
 * (`applyCullHystSticky`), (2) the draw-cache fingerprint (`visFPHs`), (3) the committed-set diff
 * (`thisVisLIDs` / `v2Delta` / `v2Departed`). Each was an O(visible) walk or IntSet build. VISCORE computes all
 * three from ONE sorted uint32 vector (the bundle's raw visible localIds) with merge passes over reused
 * buffers: no per-frame heap allocation in steady state, 4 bytes per member, sequential access.
 *
 * SEMANTICS are the HASKELL ones (applyCullHystSticky), not the engine cullAndDiffImpl sticky (which holds only
 * lids still in the resolved set). Per frame, with raw = this frame's culled lids and prevFinal = last frame's
 * final set:
 *   departed_h = prevFinal \ raw  (ascending)
 *   for each lid in departed_h: cnt = absent[lid] + 1 (absent[lid] = 0 if missing);
 *                               cnt <= effK  =>  held += lid, absent'[lid] = cnt, nSticky += 1
 *   nAbsorbed  = |raw  intersect  keys(absent)|           (absent of the PREVIOUS frame)
 *   final      = raw  union  held                         (disjoint)
 *   visFP      = |final|  XOR  fold_xor(lid * 2654435761) (uint64, wrapping) == visFPHs with TIERHOLD on
 *   entered    = final \ committed,  departed = committed \ final
 * `committed` mirrors the Haskell lastVisibleLIDsRef: it advances only through fcvis_commit / fcvis_seed at the
 * GAP-3 commit point, and is cleared when the caller reports the Haskell set empty (TP clear).
 *
 * PIN CLASSES (CLAUDE.md PIN TAXONOMY):
 *   fcvis_frame / fcvis_reset_hyst / fcvis_stats : PIN_RENDER (render-owned module state). The kernel is FREE
 *                                                  (POD in, POD out; no Haskell thunks, no engine locks).
 *   fcvis_commit / fcvis_seed_committed          : PIN_SEQ(GAP-3 commit), called exactly where the Haskell
 *                                                  lastVisibleLIDsRef advance happens.
 * Not thread-safe by design: one caller thread (hs-render). The same source also compiles standalone into the
 * Haskell QuickCheck selftest (viscore-selftest) -- keep it free of engine headers and of the C++ runtime
 * (malloc/realloc only, no exceptions, no std containers).
 */
#ifndef FRAME_CORE_VIS_H
#define FRAME_CORE_VIS_H

#include <stdint.h>

#ifndef FCVIS_API
#  if defined(FCVIS_STANDALONE)
#    define FCVIS_API
#  elif defined(_WIN32)
#    ifdef RENDERER_DLL_EXPORT
#      define FCVIS_API __declspec(dllexport)
#    else
#      define FCVIS_API __declspec(dllimport)
#    endif
#  else
#    define FCVIS_API __attribute__((visibility("default")))
#  endif
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* flags in FcVisOut.flags */
#define FCVIS_F_DIFF_VALID   1u   /* entered/departed computed against a valid committed set */
#define FCVIS_F_NEED_SEED    2u   /* caller's committed set is non-empty but ours is not valid: seed at commit */
#define FCVIS_F_PREV_CLEARED 4u   /* caller reported its committed set empty; ours was cleared to match */
#define FCVIS_F_OOM          8u   /* a buffer could not grow: outputs invalid, caller must use its own path */
#define FCVIS_F_RAW_UNSORTED 16u  /* raw input not strictly ascending: outputs invalid */

typedef struct FcVisOut {
    uint32_t nRaw, nHeld, nFinal, nSticky, nAbsorbed, nDepartedHyst;
    uint32_t nEntered, nDeparted, nCommittedPrev, flags;
    uint64_t visFP;          /* |final| xor fold(lid*2654435761) */
    uint64_t finalHash;      /* fcvis_hash over final (ascending) */
    uint64_t committedHash;  /* fcvis_hash over the committed set as it was BEFORE this frame (the prev set) */
    const uint32_t* held;      /* ascending, nHeld */
    const uint32_t* entered;   /* ascending, nEntered */
    const uint32_t* departed;  /* ascending, nDeparted */
} FcVisOut;

/* Word-wise FNV-1a-64 over an ascending lid vector: h = 14695981039346656037; h = (h ^ lid) * 1099511628211.
 * The Haskell side folds the same function over IntSet.toAscList for its self-checks. */
FCVIS_API uint64_t fcvis_hash(const uint32_t* lids, uint32_t n);

/* One call per bundle frame. rawLidsAsc must be strictly ascending (checked). effK <= 0 holds nothing.
 * callerPrevEmpty != 0 means the caller's committed set is empty (e.g. cleared by a teleport). */
FCVIS_API int32_t fcvis_frame(const uint32_t* rawLidsAsc, uint32_t nRaw, int32_t effK,
                              int32_t callerPrevEmpty, FcVisOut* out);

/* committed := final (of the last fcvis_frame) when commit != 0. */
FCVIS_API void fcvis_commit(int32_t commit);

/* committed := lids (ascending; used on frames where the caller computed its set itself). */
FCVIS_API int32_t fcvis_seed_committed(const uint32_t* lidsAsc, uint32_t n);

/* Mirror of the Haskell hysteresis reset (no bundle this frame): prevFinal and absent cleared. */
FCVIS_API void fcvis_reset_hyst(void);

/* Fallback support (a bundle frame the caller computed itself): read our absent map (ascending lids + counts;
 * returns the count, writes at most cap), then hand the caller's resulting state back so the next frame starts
 * from exactly the caller's hysteresis state: finalLidsAsc = keys of its prev-final map, absent = its kept map. */
FCVIS_API uint32_t fcvis_get_absent(uint32_t* lids, uint32_t* cnts, uint32_t cap);
FCVIS_API int32_t fcvis_seed_hyst(const uint32_t* finalLidsAsc, uint32_t nFinal,
                                  const uint32_t* absentLidsAsc, const uint32_t* absentCnts, uint32_t nAbsent);

/* Diagnostic negative control. 0 = off, 1 = drop the smallest held lid from the OUTPUT, 2 = drop the smallest
 * entered lid from the OUTPUT (state is never perturbed). */
FCVIS_API void fcvis_set_negctl(int32_t mode);

/* Counters: [0]=frames [1]=commits [2]=seeds [3]=hyst resets [4]=buffer grows [5]=prev-cleared
 * [6]=need-seed [7]=oom/unsorted refusals [8]=cumulative ns in fcvis_frame (0 in STANDALONE). Returns n written. */
FCVIS_API uint32_t fcvis_stats(uint64_t* out, uint32_t cap);

#ifdef __cplusplus
}
#endif

#endif /* FRAME_CORE_VIS_H */
