/* upload_levels.h: lower levels of detail for a model that brings none (lane-UPLOAD, 2026-12-22).
 *
 * The door between Viewer.Upload.Levels and the operator of mesh_simplify_seams.h. One handle is one object. The caller asks for
 * the medium level first, takes it, goes on to the low one, and so on: triangles only ever go. Work is done in short pieces, so
 * that the caller can stop between two of them when a newer file is there.
 *
 * Every call belongs to one thread at a time. No call throws and none keeps a pointer that it was given. PIN class: FREE. */
#ifndef OPENGIRL_UPLOAD_LEVELS_H
#define OPENGIRL_UPLOAD_LEVELS_H

#include <stdint.h>

#if defined(_WIN32) && defined(RENDERER_DLL_EXPORT)
#  define UPLOAD_LEVELS_API __declspec(dllexport)
#else
#  define UPLOAD_LEVELS_API
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* A copy of the model. positions, normals: x y z for each point. uvs: u v for each point. indices: three for each triangle.
 * parts: for each triangle the number of its part (0, 1, ...); a triangle never changes its part, and no point is in two of them.
 * Null: it cannot be read (no triangle, an index without a point, a number that is none), or there is not enough memory. */
UPLOAD_LEVELS_API void* upload_levels_open(const float* positions, const float* normals, const float* uvs, int32_t points,
                                           const uint32_t* indices, const int32_t* parts, int32_t triangles);

/* What hangs together and is smaller than this length goes from the model, as long as all of it has at most a hundredth of the surface.
 * Before upload_levels_work: such a part keeps four triangles whatever happens, and a hundred of them would leave none for the rest.
 * 0 = done, -1: it went wrong, and the handle can only be closed. */
UPLOAD_LEVELS_API int32_t upload_levels_drop(void* handle, double shell);

/* Takes triangles away until so many are left, or the next step would cost more than this error (a length; 0 = no limit), or about
 * so many milliseconds are over. 1: there is more to do, 0: it is done, -1: it went wrong, and the handle can only be closed. */
UPLOAD_LEVELS_API int32_t upload_levels_work(void* handle, int32_t triangles, double error, int32_t milliseconds);

/* How many triangles are left now. */
UPLOAD_LEVELS_API int32_t upload_levels_left(void* handle);

/* Makes a level out of what is left. grid: points go to places that take fewer bytes, by half of this length at most.
 * normal_parts: the same for normals, parts of 1. counts: points and triangles. 0 = done, -1 = it went wrong. */
UPLOAD_LEVELS_API int32_t upload_levels_take(void* handle, double grid, int32_t normal_parts, int32_t counts[2]);

/* The level that upload_levels_take has made, into tables of that size: 3, 3 and 2 numbers for each point, 3 and 1 for each
 * triangle. The triangles of a part lie side by side, in the order of the parts. 0 = done, -1 = other sizes than it has. */
UPLOAD_LEVELS_API int32_t upload_levels_copy(void* handle, float* positions, float* normals, float* uvs, int32_t points,
                                             uint32_t* indices, int32_t* parts, int32_t triangles);

UPLOAD_LEVELS_API void upload_levels_close(void* handle);

#ifdef __cplusplus
}
#endif

#endif
