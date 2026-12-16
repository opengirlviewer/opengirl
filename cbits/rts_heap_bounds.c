/* GHC RTS heap-bound bridge for the crash-address classifier.
 *
 * The RTS allocates its heap in megablocks and exposes a read-only iterator in
 * Rts.h. OpenGirl uses the coarse [lowest committed megablock, highest
 * committed megablock end) extent only for post-mortem address attribution;
 * it is not used for allocation or pointer validation. */

#include <Rts.h>

#include <stdint.h>
#include <stddef.h>

#if defined(THREADED_RTS)
/* The lock is LOAD-BEARING, and the invariant is two-part (verified against the
 * GHC 9.12.2 RTS sources, 2026-08-16 — do NOT weaken to "sm_mutex protects all
 * megablock-map mutation", which is false and would invite removing the lock):
 *   (i)  all NON-GC-context megablock mutation holds sm_mutex (Storage.c,
 *        BlockAlloc.c *_lock, NonMovingMark.c/NonMoving.c concurrent paths);
 *   (ii) GC-context mutation uses the gc_alloc_block_sync spinlock instead
 *        (GCUtils.c) — but only inside GarbageCollect, which holds sm_mutex
 *        for its entire body (GC.c ACQUIRE..RELEASE) with the world stopped,
 *        so holding sm_mutex excludes those writers transitively.
 * Under USE_LARGE_ADDRESS_SPACE (win64) the map is a doubly-linked free list
 * whose nodes are stgFree'd during decommit — an unlocked walk is a
 * use-after-free, not a torn read. This TU must be compiled with
 * -DTHREADED_RTS (opengirlH.cabal cc-options) or the locking silently
 * compiles out; verify the object still imports sm_mutex after build. */
extern Mutex sm_mutex;
#endif

/* Caller holds sm_mutex in the threaded RTS. */
static uint64_t
opengirl_rts_heap_bounds_locked(uint64_t *lo_out, uint64_t *hi_out)
{
    void *state = NULL;
    void *mblock;
    uintptr_t lo = UINTPTR_MAX;
    uintptr_t hi = 0;
    uint64_t count = 0;

    if (lo_out == NULL || hi_out == NULL) {
        return 0;
    }
    *lo_out = 0;
    *hi_out = 0;

    mblock = getFirstMBlock(&state);
    while (mblock != NULL) {
        const uintptr_t base = (uintptr_t)mblock;
        uintptr_t end;

        if (base > UINTPTR_MAX - (uintptr_t)MBLOCK_SIZE || count == UINT64_MAX) {
            count = 0;
            break;
        }
        end = base + (uintptr_t)MBLOCK_SIZE;
        if (base < lo) lo = base;
        if (end > hi) hi = end;
        count++;

        /* The iterator owns traversal order; it does not promise ascending
         * addresses. The extent calculation is deliberately order-agnostic. */
        mblock = getNextMBlock(&state, mblock);
    }

    if (count == 0 || lo == 0 || hi <= lo) {
        return 0;
    }
    *lo_out = (uint64_t)lo;
    *hi_out = (uint64_t)hi;
    return count;
}

uint64_t
opengirl_rts_heap_bounds(uint64_t *lo_out, uint64_t *hi_out)
{
    uint64_t count;

    if (lo_out == NULL || hi_out == NULL) return 0;
    *lo_out = 0;
    *hi_out = 0;

    #if defined(THREADED_RTS)
    ACQUIRE_LOCK(&sm_mutex);
    #endif
    count = opengirl_rts_heap_bounds_locked(lo_out, hi_out);
    #if defined(THREADED_RTS)
    RELEASE_LOCK(&sm_mutex);
    #endif
    return count;
}

/* Nonblocking periodic probe for the render thread.
 *
 * Return values:
 *   1..UINT64_MAX-1 = success, live megablock count
 *   0               = sm_mutex busy; caller must skip this cadence
 *   UINT64_MAX      = iterator/extent failure after acquiring the lock
 */
uint64_t
opengirl_rts_heap_bounds_try(uint64_t *lo_out, uint64_t *hi_out)
{
    uint64_t count;

    if (lo_out == NULL || hi_out == NULL) return UINT64_MAX;
    *lo_out = 0;
    *hi_out = 0;

    #if defined(THREADED_RTS)
    if (TRY_ACQUIRE_LOCK(&sm_mutex) != 0) return 0;
    #endif
    count = opengirl_rts_heap_bounds_locked(lo_out, hi_out);
    #if defined(THREADED_RTS)
    RELEASE_LOCK(&sm_mutex);
    #endif
    return count == 0 ? UINT64_MAX : count;
}
