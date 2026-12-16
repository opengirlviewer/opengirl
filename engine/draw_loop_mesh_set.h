/* Draw-loop kept-mesh set conversion. Design: _DRAWLOOP_RUNG_DESIGN_2026-09-05.md.
 * FREE: immutable POD keys in, caller-owned permutation out. Serial first.
 * No engine state, resource handles, locks, allocation, or persistent scratch.
 */
#ifndef DRAW_LOOP_MESH_SET_H
#define DRAW_LOOP_MESH_SET_H

#include <stdint.h>

#if defined(_WIN32) && !defined(DRAWLOOP_STATIC)
# if defined(RENDERER_DLL_EXPORT)
#  define DRAWLOOP_API __declspec(dllexport)
# else
#  define DRAWLOOP_API __declspec(dllimport)
# endif
#else
# define DRAWLOOP_API
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* Version 1, 16 bytes/key, uint32_t indices/counts. */
DRAWLOOP_API uint32_t drawloop_mesh_set_abi(void);

/* keys holds count consecutive 16-byte keys. outIndices has capacity >= count.
 * All three memory spans must be disjoint and valid for the synchronous call.
 * Returns 1 on success; *outCount sorted distinct indices are valid on return.
 * Keys compare by unsigned byte order; duplicate keys select the LAST input
 * index, matching repeated insertion. No input byte is modified.
 * Empty input permits null keys/outIndices. Refusal returns 0, sets *outCount
 * to zero (if non-null), and leaves keys/outIndices unchanged.
 */
DRAWLOOP_API uint32_t drawloop_mesh_set_run(
    const uint8_t* keys, uint32_t count,
    uint32_t* outIndices, uint32_t capacity, uint32_t* outCount);

#ifdef __cplusplus
}
#endif
#endif
