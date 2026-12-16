// scene_draw_oracle.h — engine-owned-draw DRAW-RECORD sub-slice 1, ADDITIVE
// diagnostic oracle (env OPENGIRL_DRAWREC_ORACLE, opt-IN, default OFF).
//
// PROVES: the engine can reconstruct the LOD-selector INPUTS (objRadius,
// effDistance) identically to Haskell, so a later slice can move the
// per-visible-object selectLODBuffers FFI round-trip into the engine
// bit-exactly. There is ONE selector (mesh_buffers_select_lod_impl, UNCHANGED);
// this oracle only checks that the engine-reconstructed inputs produce the SAME
// pick (LOD level + index count) as the inputs Haskell already feeds it.
//
// SHAPE (additive, zero production-draw change): Haskell drives the oracle. On
// mod-31 forced-rebuild frames (only — cache-hit frames have an empty Haskell
// draw list) with the env flag ON, Haskell calls scene_drawrec_oracle_record
// once per visible object being emitted. For each object the engine computes
// TWO picks over the SAME UNCHANGED selector:
//
//   (a) the "Haskell pick": selector called with the EXACT (effDistance,
//       effRadius) Haskell's selectLODBuffers already passed (MeshCache.hs:247).
//       This IS Haskell's pick by construction (same fn, same inputs).
//   (b) the "engine reconstruction": the engine recomputes
//         objRadius   = sqrt(sx^2+sy^2+sz^2)/2        (object-scale diagonal/2 —
//                       the SAME radius mesh_buffers_select_lod_impl clamps to
//                       max(0.5, r) internally; NOT the cull bounding-sphere wr)
//         effDistance = riggedDistanceLod ? dist : 0.0
//         effRadius   = riggedDistanceLod ? max(0.5, objRadius) : 0.5
//       from RAW per-object data (scale + distance + the flag) — i.e. exactly
//       what the engine WILL hold post-migration — then calls the SAME selector.
//
// The diff (a) vs (b) isolates the ONE migration risk: does the engine's
// reconstruction of (objRadius, effDistance) from raws match what Haskell fed
// the selector? EXACT-0 across a busy capture => the production flip is safe.
//
// We compare pickedLod (the LOD LEVEL enum the selector chose, 0..3) +
// indexCount — NEVER the raw vertex/index buffer HANDLE bits, which recycle on
// evict->realloc (false-fail). Render-thread only; the accumulator is reset at
// each gated frame start, filled during emit, read back + compared at frame end.
#pragma once
#include <cstdint>
#include "scene_object_manager.h"   // SCENE_API

#ifdef __cplusplus
extern "C" {
#endif

// One per-object oracle record (engine -> Haskell readback). Pack(1), natural
// scalar fields only (NO by-value struct ACROSS the FFI — Haskell reads this
// back via a flat readback getter, not as a passed-by-value argument). 24 bytes.
//   key      : the SAME slot-arithmetic draw key the live add uses (normal
//              objLID*256+slot, eye/lash 0xFF000000+avLID*4+slot). Opaque here.
//   lodHs    : LOD level the selector picked for side (a) (0=high,1=med,2=low,3=lowest).
//   icHs     : index count the selector returned for side (a).
//   lodEng   : LOD level the selector picked for side (b) engine-reconstructed inputs.
//   icEng    : index count for side (b).
#pragma pack(push, 1)
typedef struct {
    uint64_t key;      // 8
    uint32_t lodHs;    // 4
    uint32_t icHs;     // 4
    uint32_t lodEng;   // 4
    uint32_t icEng;    // 4
} DrawRecOracleRec;     // = 24
#pragma pack(pop)

// sizeof guard for the Haskell verifySceneSizes-style check (MUST == 24).
SCENE_API uint32_t scene_drawrec_oracle_sizeof_rec(void);

// Clear the engine-side accumulator. Call at the START of each gated
// (mod-31, flag-on) frame so the readback holds exactly this frame's records.
SCENE_API void scene_drawrec_oracle_reset(void);

// Record ONE visible object. Computes BOTH the Haskell-input pick (a) and the
// engine-reconstructed pick (b) over the UNCHANGED selector and stashes a
// DrawRecOracleRec. meshHandle is the opaque MeshBuffersC_S* (the same pointer
// Haskell holds as MeshBuffersH); a null handle is recorded with lod=0/ic=0 on
// both sides (matches MeshCache.hs:239 null short-circuit -> no false-fail).
//
//   key             : the live draw key (slot arithmetic — opaque to the engine).
//   meshHandle      : MeshBuffersC_S* (void* across the FFI; cast inside).
//   hsEffDistance   : the effDistance Haskell's selectLODBuffers passed (side a).
//   hsEffRadius     : the effRadius   Haskell's selectLODBuffers passed (side a).
//   scaleX/Y/Z      : the object's raw scale (engine reconstructs objRadius — side b).
//   dist            : the engine-space camera distance (engine reconstructs effDistance — side b).
//   riggedDistanceLod : the OPENGIRL_RIGGED_DISTANCE_LOD flag (0/1) — drives side b's effDistance.
SCENE_API void scene_drawrec_oracle_record(
    uint64_t key,
    const void* meshHandle,
    float hsEffDistance,
    float hsEffRadius,
    float scaleX, float scaleY, float scaleZ,
    float dist,
    uint32_t riggedDistanceLod);

// Number of records accumulated this frame (== scene_drawrec_oracle_record calls).
SCENE_API uint32_t scene_drawrec_oracle_count(void);

// Read back up to maxOut records into out[]. Returns the TRUE count (the caller
// treats true > maxOut as a cap hit -> oracle SKIP, never a silent truncation).
// Render-thread only; reads the file-static accumulator.
SCENE_API uint32_t scene_drawrec_oracle_get(DrawRecOracleRec* out, uint32_t maxOut);

// ===========================================================================
// DRAW-RECORD sub-slice 2 — PRODUCTION engine-driven LOD pick (OPENGIRL_EOD_DRAWREC).
//
// This is the FLIP: when the Haskell flag OPENGIRL_EOD_DRAWREC is ON, Haskell
// stops computing effDistance/effRadius/objRadius itself + stops the alloca x5 +
// 5-peek marshal around mesh_buffers_select_lod (MeshCache.hs:247-264). It instead
// hands the engine the RAW selector inputs (mesh handle + raw scale + the
// engine-space camera distance + the riggedDistanceLod flag); the engine
// reconstructs (objRadius, effDistance, effRadius) EXACTLY as MeshCache.hs would
// (proven bit-identical by sub-slice 1's oracle across 67k+ records) and calls
// the SAME mesh_buffers_select_lod_impl, returning the FULL picked-LOD output:
//   vb, ib, indexCount, AND the borrowed submesh-ranges pointer + range count.
//
// The submesh RANGES are the SAME engine-owned array the selector returns
// (mesh_cache.cpp:570/577 — h->submesh_ranges or lod.submesh_ranges); the
// borrowed pointer is valid while the mesh handle is retained, exactly like
// mesh_buffers_select_lod's out_ranges. Haskell reads these back unchanged and
// keeps its emit-shape (single vs per-face) + per-face material + face-cull logic
// byte-for-byte identical to the flag-OFF path — ONLY the pick + input
// reconstruction move into C++. Material/modelMatrix/worldCenter/renderLayer are
// still Haskell-poked this slice.
//
// Reconstruction (mirrors MeshCache.hs selectLODBuffers verbatim):
//   objRadius   = sqrt(sx^2 + sy^2 + sz^2) / 2
//   effDistance = riggedDistanceLod ? dist : 0.0
//   effRadius   = riggedDistanceLod ? max(0.5, objRadius) : 0.5
// (The -ffp-contract=off TU flag — see CMakeLists.txt — keeps the sqrt bit-exact
//  to the GHC-emitted sqrtf so the engine pick matches Haskell's.)
//
// Out struct (engine -> Haskell). pack(1), 24 bytes. Scalars only; the ranges are
// returned via a SEPARATE out-pointer (borrowed), NOT inlined (variable length).
//   vertexBuffer : BufferHandle_C (u64) of the picked LOD.
//   indexBuffer  : BufferHandle_C (u64) of the picked LOD.
//   indexCount   : u32 total index count of the picked LOD.
//   rangeCount   : u32 number of submesh ranges (== submesh_count of the picked LOD).
#pragma pack(push, 1)
typedef struct {
    uint64_t vertexBuffer;   // 8
    uint64_t indexBuffer;    // 8
    uint32_t indexCount;     // 4
    uint32_t rangeCount;     // 4
} DrawRecLodOut;             // = 24
#pragma pack(pop)

// sizeof guard (MUST == 24) for the Haskell stride check.
SCENE_API uint32_t scene_select_object_lod_sizeof_out(void);

// PRODUCTION engine-driven LOD pick. Reconstructs (objRadius, effDistance,
// effRadius) from the raw inputs (mirroring MeshCache.hs), runs the UNCHANGED
// mesh_buffers_select_lod_impl, and writes the picked LOD's {vb, ib, indexCount,
// rangeCount} into *out plus a BORROWED pointer to the engine-owned submesh-ranges
// array into *outRanges (nullptr when rangeCount==0). The ranges pointer is valid
// while meshHandle is retained (same lifetime contract as mesh_buffers_select_lod).
//
// Null/dead handle: writes {0,0,0,0} to *out and nullptr to *outRanges (matches
// MeshCache.hs:239 null short-circuit -> the draw-emit vb==0/ib==0 guards drop it).
//
//   meshHandle        : MeshBuffersC_S* (void* across FFI; cast inside).
//   scaleX/Y/Z        : the object's RAW scale (engine computes objRadius).
//   dist              : the engine-space camera distance (engine computes effDistance).
//   riggedDistanceLod : the OPENGIRL_RIGGED_DISTANCE_LOD flag (0/1).
//   out               : DrawRecLodOut* (scalars; never null).
//   outRanges         : const MeshBuffersRange_C** borrowed ranges (never null ptr-to-ptr).
SCENE_API void scene_select_object_lod(
    const void* meshHandle,
    float scaleX, float scaleY, float scaleZ,
    float dist,
    uint32_t riggedDistanceLod,
    DrawRecLodOut* out,
    const void** outRanges);

#ifdef __cplusplus
}
#endif
