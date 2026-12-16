/*
 * transform_hs.h — C/C++ interface to the Haskell-verified transform pipeline
 *
 * This header declares functions exported from the Haskell shared library
 * (transform_hs.dll / libtransform_hs.so). The Haskell implementations are
 * QuickCheck-verified and phantom-typed — if Haskell and C++ disagree,
 * Haskell wins.
 *
 * Usage:
 *   1. Call hs_init(&argc, &argv) once at engine startup
 *   2. Call transform functions as needed
 *   3. Call hs_exit() at engine shutdown
 *
 * Quaternion conventions:
 *   - SL protocol functions (build_model_matrix, child_world_transform)
 *     use [x, y, z, w] order (w-last), matching the SL wire protocol.
 *   - Math functions (quat_rotate_vector, camera_rotation_engine)
 *     use [w, x, y, z] order (w-first), matching standard math convention.
 *   - The header documents which convention each function uses.
 */

#ifndef TRANSFORM_HS_H
#define TRANSFORM_HS_H

#ifdef __cplusplus
extern "C" {
#endif

/* ================================================================== */
/* GHC Runtime System — call once at startup/shutdown                  */
/* ================================================================== */

/* Initialize the GHC runtime. Must be called before any other        */
/* Haskell function. Pass &argc, &argv from main().                   */
void hs_init(int* argc, char*** argv);

/* Shut down the GHC runtime. Call at engine exit.                    */
void hs_exit(void);

/* Transform-library-specific init/shutdown (currently no-ops,        */
/* reserved for future use such as caching or thread pools).          */
void hs_transform_init(void);
void hs_transform_shutdown(void);

/* ================================================================== */
/* Layer 1: Coordinate Conversions                                    */
/* ================================================================== */

/* Convert a position from SL space to Engine/Vulkan space.           */
/* sl_pos:     input  [x, y, z] in SL (CFR: X-fwd, Y-left, Z-up)    */
/* engine_pos: output [x, y, z] in Engine (X-right, Y-up, Z-back)    */
void sl_to_engine(const float* sl_pos, float* engine_pos);

/* Convert a position from Engine/Vulkan space to SL space.           */
/* engine_pos: input  [x, y, z] in Engine space                      */
/* sl_pos:     output [x, y, z] in SL space                          */
void engine_to_sl(const float* engine_pos, float* sl_pos);

/* ================================================================== */
/* Layer 2: Quaternion Rotation                                       */
/* ================================================================== */

/* Rotate a vector by a unit quaternion (Rodrigues form).             */
/* quat_wxyz: [w, x, y, z] — w-FIRST (math convention)              */
/* vec:       [x, y, z] input vector                                 */
/* out:       [x, y, z] rotated vector (output)                      */
void quat_rotate_vector(const float* quat_wxyz, const float* vec, float* out);

/* ================================================================== */
/* Layer 3: Model Matrix Construction                                 */
/* ================================================================== */

/* Build a 4x4 model matrix from SL-space TRS.                       */
/* pos3:      SL position [x, y, z]                                  */
/* quat_xyzw: SL rotation [x, y, z, w] — w-LAST (SL protocol order) */
/* scale3:    SL scale [sx, sy, sz]                                  */
/* out16:     output 16 floats, COLUMN-MAJOR 4x4 matrix for Vulkan   */
void build_model_matrix(const float* pos3, const float* quat_xyzw,
                        const float* scale3, float* out16);

/* ================================================================== */
/* Layer 4: Parent-Child Transform Composition                        */
/* ================================================================== */

/* Compute a child's world transform from parent + relative child.    */
/* All quaternions in [x, y, z, w] order (SL protocol, w-LAST).      */
/*                                                                    */
/* parent_quat_xyzw:    parent world rotation                        */
/* parent_pos3:         parent world position [x, y, z]              */
/* child_rel_pos3:      child position relative to parent [x, y, z]  */
/* child_quat_xyzw:     child rotation relative to parent            */
/* out_world_pos3:      output child world position [x, y, z]        */
/* out_world_quat_xyzw: output child world rotation [x, y, z, w]    */
void child_world_transform(
    const float* parent_quat_xyzw, const float* parent_pos3,
    const float* child_rel_pos3,   const float* child_quat_xyzw,
    float* out_world_pos3,         float* out_world_quat_xyzw);

/* ================================================================== */
/* Layer 5: Camera Pipeline                                           */
/* ================================================================== */

/* Compute camera world position in Engine space.                     */
/* heading_rad:    avatar heading in radians (around SL Z-up)        */
/* avatar_pos3:    avatar SL world position [x, y, z]                */
/* offset3:        camera offset in avatar-local SL space [x, y, z]  */
/* out_engine_pos3: output camera position in Engine space [x, y, z] */
void camera_world_pos_engine(float heading_rad, const float* avatar_pos3,
                             const float* offset3, float* out_engine_pos3);

/* Build camera yaw/pitch rotation in Engine space.                   */
/* yaw:          yaw in radians (around Engine Y-up)                 */
/* pitch:        pitch in radians (around Engine X-right)            */
/* out_quat_wxyz: output quaternion [w, x, y, z] — w-FIRST          */
void camera_rotation_engine(float yaw, float pitch, float* out_quat_wxyz);

/* ================================================================== */
/* Convenience: Vector Remap                                          */
/* ================================================================== */

/* Remap a vector from SL local to Engine local space.                */
/* Applies CFR remap: (a, b, c) -> (-b, c, -a)                      */
/* Useful for vertex positions, normals, tangents.                   */
/* sl_v3:     input  [a, b, c] in SL local space                    */
/* engine_v3: output [-b, c, -a] in Engine local space               */
void remap_vector_sl_to_engine(const float* sl_v3, float* engine_v3);

#ifdef __cplusplus
}
#endif

#endif /* TRANSFORM_HS_H */
