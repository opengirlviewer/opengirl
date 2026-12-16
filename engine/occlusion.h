// engine/occlusion.h — Avatar-clothing occlusion culling: OFF-THREAD C++ worker.
//
// Phase 1 of the occlusion arc (project_occlusion_GPU_cpp_DESIGN_2026-06-06.md §2).
// The render thread used to decode each avatar's body+garment meshes and ray-cast
// coverage synchronously (~1s/avatar freeze). This moves the decode + ray-cast to
// a fixed pool of C++ worker threads; the render thread keeps only triage, an
// off-heap readFile, an enqueue memcpy, and a bounded per-frame drain that builds
// the filtered index buffer (Renderer_CreateBuffer stays render-thread).
//
// CORRECTNESS: the coverage math is a LITERAL port of the QC-verified Haskell
// oracle src/Viewer/Occlusion/Coverage.hs (rayTriangle / uniform tri grid /
// rayHitsGarment+enclosure / exposedTrianglesPerFace, conservative all-3-covered
// drop). occlusion_coverage_sync() runs that port on caller-supplied decoded
// geometry so a differential test can assert byte-equality vs the Haskell
// exposedTrianglesPerFace on the SAME floats (Stage-7 bug-for-bug methodology).
//
// THREAD-SAFETY: workers read ONLY their own copied byte/POD vectors (never a
// MeshCache TVar, SceneObject, lazy thunk, Vulkan, or engine state) — they decode
// via decode_asset_to_cpu (mesh_decode.h), which reads only gSkelMap (installed
// once at startup, read-only afterward). This sidesteps the GHC optimistic-
// blackholing / "no forkIO for scene resolution" landmine: the parallel work is
// pure C++ over POD, fully decoupled from the GHC heap. The ONLY render-thread GPU
// call is Renderer_CreateBuffer inside occlusion_drain_one.
#pragma once

#include <cstdint>
#include "renderer_c_api.h"   // RENDERER_API (dllexport/import), BufferHandle_C

#ifdef __cplusplus
extern "C" {
#endif

// POD mirror of Coverage.hs CoverageParams / defaultCoverageParams. The ray-cast
// production path uses cpMaxGap, cpMinGap, and the enclosure trio; the rest are
// carried for completeness (legacy vertex path / face aggregation) but unused by
// exposedTrianglesPerFace.
typedef struct OcclParams_C {
    float    cpMaxGap;            // gap band max + spatial-hash cell size (m)
    float    cpMinGap;            // gap band min (m)
    float    cpFacingDot;         // legacy vertex path only
    float    cpCoverThreshold;    // face-fraction aggregation (unused by ray tri path)
    int32_t  cpMinFaceVerts;      // unused by exposedTrianglesPerFace
    float    cpConeFrac;          // legacy vertex path only
    int32_t  cpEnclosureRays;     // 0 = single +normal ray (validated default)
    int32_t  cpEnclosureMinHits;  // min ray hits of (1+rays) to count covered
    float    cpEnclosureConeDeg;  // enclosure cone half-angle (deg)
} OcclParams_C;

// One worn garment mesh: raw .mesh asset bytes (caller-owned; copied at enqueue) +
// a per-FACE opacity mask. opaquePerFace[fi] != 0 => garment face fi is opaque and
// occludes (a valid ray target); 0 => sheer/transparent/invisible => excluded so
// we never cull body under see-through clothing. faceCount = mask length; for a
// decoded face index fi >= faceCount the face is treated OPAQUE (matches the
// Haskell faceCanOcclude `[] -> True`). opaquePerFace may be null (all opaque).
typedef struct OcclGarment_C {
    const uint8_t* asset;
    uint32_t       assetLen;
    const uint8_t* opaquePerFace;   // nullable; length = faceCount
    uint32_t       faceCount;
} OcclGarment_C;

// Enqueue one avatar's occlusion job. COPIES every input (asset bytes, garment
// list, masks, params) so the caller may free/reuse immediately. Returns a
// non-zero jobId on accept, 0 if rejected (e.g. empty body asset). Returns
// IMMEDIATELY; the decode + ray-cast run on a worker thread. residentIndexCount is
// the body's currently GPU-resident merged index count (the body is decoded at the
// LOD whose merged index count matches this, so the filtered indices reference the
// resident vertex buffer — LOD_MATCH_IC).
RENDERER_API uint64_t occlusion_enqueue(uint64_t avatarKey, uint32_t bodyLID,
                           const uint8_t* bodyAsset, uint32_t bodyLen,
                           uint32_t residentIndexCount,
                           const OcclGarment_C* garments, uint32_t nGarments,
                           const OcclParams_C* params);

// BATCH enqueue: one avatar, N body parts, ONE copy of the worn garment set.
//
// WHY: an avatar is enqueued as several body-part jobs that all wear the SAME
// garments. Calling occlusion_enqueue per part copies the whole worn set once
// PER PART on the render thread — measured as the dominant term of the arrival
// spike (HANDOFF-latest.md:828: enqOtherMs 219-1118 ms on 1316/414 ms frames,
// "garment buffers duplicated PER BODY"). This copies the garments once and
// shares them across every body job; only the per-part body asset is copied per
// job. garments x bodies -> garments.
//
// Same copy-everything contract as occlusion_enqueue: all inputs may be freed or
// reused as soon as this returns. Same Job, same worker consumption.
//
// bodyLIDs/bodyAssets/bodyLens/residentICs are parallel arrays of length
// nBodies. outJobIds (nullable) receives nBodies entries: the jobId per part, or
// 0 for a part that was skipped. A part with a null/empty body asset is SKIPPED,
// not fatal — one unreadable part must not cost the avatar its other parts.
// Returns the number of jobs actually queued.
// NOTE avatarKeys is PER BODY, not one key for the batch: today every caller
// passes avatarKey == bodyLID, and the drain hands outAvatarKey back for
// correlation, so collapsing them to a single key would silently mis-correlate
// every result after the first.
RENDERER_API uint32_t occlusion_enqueue_batch(const uint64_t* avatarKeys,
                           const uint32_t* bodyLIDs,
                           const uint8_t* const* bodyAssets, const uint32_t* bodyLens,
                           const uint32_t* residentICs, uint32_t nBodies,
                           const OcclGarment_C* garments, uint32_t nGarments,
                           const OcclParams_C* params, uint64_t* outJobIds);

// ---------------------------------------------------------------------------
// STAGED / BUDGETED ENQUEUE (2026-07-10, ARRIVAL-COST reduction)
// ---------------------------------------------------------------------------
// A single arriving avatar's one-shot occlusion_enqueue memcpies the WHOLE body +
// every garment asset in ONE render-thread frame (the [OCCL-DRAINSPIKE] enqMs, up to
// ~1s). These four calls let the render thread assemble the SAME Job incrementally
// across N frames (a byte-budget per frame — the caller's state machine), so the
// per-frame cost is bounded while the committed Job is byte-identical to the one-shot
// path (verified by the OPENGIRL_OCCL_STAGED_ORACLE leg). One staging slot is active at
// a time (mirrors the 1-pop-per-frame spread); RENDER THREAD ONLY (no lock — same
// convention as g_occlFiltered). Every add COPIES its bytes immediately (the caller's
// ByteString may be freed/GC'd after the call returns). The worker consumes the
// committed Job exactly as it consumes an occlusion_enqueue Job.
//
//   occlusion_stage_begin  : start a fresh staging slot (header = avatarKey/bodyLID/
//                            residentIndexCount/params). Resets any prior active slot.
//                            Returns 1 on accept, 0 if params is null.
//   occlusion_stage_add_garment : append ONE garment (raw .mesh bytes + per-face opaque
//                            mask; both nullable/empty) to the slot, in worn order. The
//                            job's garmentAssets[i]/garmentOpaque[i] stay index-aligned
//                            exactly like occlusion_enqueue. Returns 1, or 0 if no slot.
//   occlusion_stage_add_body : set the slot's body asset bytes. Returns 1, or 0 if no slot.
//   occlusion_stage_commit : move the staged Job into the worker queue (same Job struct,
//                            same worker consumption as occlusion_enqueue). Returns the
//                            jobId (0 if no slot / pool unavailable). *outJobHash (nullable)
//                            receives the FNV-1a64 over the committed Job's assembled bytes
//                            (body ++ per-garment asset++mask, in order) ONLY when the
//                            OPENGIRL_OCCL_STAGED_ORACLE leg is armed — the caller asserts it
//                            equals its independently-computed expected hash; 0 otherwise.
//   occlusion_stage_abort  : drop the active slot (avatar departed / worn-set changed
//                            mid-stage). No job is queued.
RENDERER_API int      occlusion_stage_begin(uint64_t avatarKey, uint32_t bodyLID,
                           uint32_t residentIndexCount, const OcclParams_C* params);
RENDERER_API int      occlusion_stage_add_garment(const uint8_t* bytes, uint32_t len,
                           const uint8_t* opaqueMask, uint32_t maskLen);
RENDERER_API int      occlusion_stage_add_body(const uint8_t* bytes, uint32_t len);
RENDERER_API uint64_t occlusion_stage_commit(uint64_t* outJobHash);
RENDERER_API void     occlusion_stage_abort(void);

// RENDER THREAD ONLY. Pop ONE finished result; if present, build its filtered
// index buffer via Renderer_CreateBuffer and fill the outputs, returning 1. If the
// result queue is empty, returns 0. Call up to maxPerFrame times per frame.
//   *outAvatarKey, *outBodyLID  : correlation back to the avatar/body part
//   *outBufferHandle            : filtered index buffer (BufferHandle/uint64).
//                                 0 == "draw the body normally" (nothing culled, OR
//                                 fully covered/empty garment/decode fail — never a
//                                 0-size buffer). The caller removes any existing
//                                 filter for this body when handle==0.
//   *outResidentIC              : the resident index count the filter was built for
//                                 (the draw uses the filter only while the live
//                                 resident IC still matches — LOD-swap guard).
//   outRangeFirsts/outRangeCounts (length rangeCap) : per-submesh (firstIndex,
//                                 indexCount) into the filtered buffer, same submesh
//                                 order as the body. *outNumRanges = count written
//                                 (clamped to rangeCap).
//   *outKeptHash (nullable)     : L2-i1 result-identity fingerprint of THIS drained
//                                 filter (kept indices + ranges + IC); 0 for a "draw
//                                 normally" (no-filter) result. The OPENGIRL_OCCL_IDCACHE
//                                 shadow oracle compares it against the installed filter's
//                                 fingerprint to prove a skip is output-identical.
// Returns 1 if a result was popped (outputs valid), 0 if the queue was empty.
RENDERER_API int occlusion_drain_one(uint64_t* outAvatarKey, uint32_t* outBodyLID,
                        uint64_t* outBufferHandle, uint32_t* outResidentIC,
                        int32_t* outRangeFirsts, int32_t* outRangeCounts,
                        uint32_t rangeCap, uint32_t* outNumRanges,
                        uint64_t* outKeptHash);

// Telemetry: current job-queue depth (not yet started + in flight) and finished
// results awaiting drain. Cheap, lock-guarded.
RENDERER_API uint32_t occlusion_pending_count(void);
RENDERER_API uint32_t occlusion_result_count(void);

// Diagnostic: out5 := {jobsProcessed, bodyDecodeFail, emptyGarment, nothingCulled,
// filtered} cumulative since start. For the OPENGIRL_OCCLUSION_DIAG funnel.
RENDERER_API void occlusion_stats(uint32_t* out5);

// L2-i0 (2026-07-10): drain+reset the per-frame OCCL drain/enqueue cost accumulator for
// the [OCCL-DRAINSPIKE] attribution instrument (the 182-855ms drain-frame spike splitter).
// out5 := {createN, createMsTotal(ms), createMsMax(ms), bytesBuilt, enqMemcpyMs(ms)}; all
// reset to 0 after read. Render-thread only (written by occlusion_drain_one's
// Renderer_CreateBuffer + occlusion_enqueue's whole-asset memcpy). OPENGIRL_OCCL_DRAINSPIKE=0
// opts the accumulation out.
RENDERER_API void occlusion_frame_stats(double* out5);

// ⑨ DIRTY-GATE HOOK (2026-07-10, skinned per-avatar dirty gate — BoxName G1 consumer):
// drain up to `cap` body LIDs whose installed occl filter changed (install / no-filter
// clear / hygiene erase) since the last drain. A changed filter changes that body's
// ib/ranges ⇒ its avatar must re-assemble. Render-thread only (mutators + consumer all
// render-thread). Entries persist until drained; duplicates possible — treat as a set.
// Intended call site: skinned build start (draw_builder), before the dirty-gate check.
RENDERER_API uint32_t occl_touched_lids_drain(uint32_t* out, uint32_t cap);

// ---- DEBUG / ORACLE (not used in production) -------------------------------
// Run the C++ coverage core SYNCHRONOUSLY (inline, no worker, no decode, no GPU)
// on caller-supplied DECODED geometry, returning the kept (exposed) index list.
// This takes geometry directly so the Haskell differential test can feed the SAME
// decoded floats to both this and exposedTrianglesPerFace and assert byte-equal
// kept-index sets — isolating the coverage port from the decode port.
//   bodyPos/bodyNrm : bodyVertCount * 3 floats each (avatar-local render frame;
//                     pos = BSM-baked, nrm = raw decoded normal — exactly what
//                     Coverage.hs reads from spvPos/spvNormal)
//   bodyIdx         : bodyIdxCount uint16 (merged body index buffer)
//   bodyRange{First,Count} : bodyNumRanges submesh ranges
//   garmentTris     : garmentTriCount * 9 floats (3 corner positions per triangle;
//                     OPAQUE faces only — the caller already filtered sheer)
//   outKept (len outKeptCap) : flat kept indices; *outNumRanges per-submesh ranges
//                     into outRange{First,Count} (len rangeCap).
// Returns the TOTAL kept-index count. If it exceeds outKeptCap the kept list is
// truncated (ranges still reflect the true counts) — caller re-calls with a larger
// buffer. Deterministic; safe to call from any thread (touches no shared state).
RENDERER_API uint32_t occlusion_coverage_sync(
    const float* bodyPos, const float* bodyNrm, uint32_t bodyVertCount,
    const uint16_t* bodyIdx, uint32_t bodyIdxCount,
    const int32_t* bodyRangeFirst, const int32_t* bodyRangeCount, uint32_t bodyNumRanges,
    const float* garmentTris, uint32_t garmentTriCount,
    const OcclParams_C* params,
    uint16_t* outKept, uint32_t outKeptCap,
    int32_t* outRangeFirst, int32_t* outRangeCount, uint32_t rangeCap,
    uint32_t* outNumRanges);

#ifdef __cplusplus
} // extern "C"
#endif
