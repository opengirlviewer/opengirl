/* draw_builder.h — C++ draw command builder for Haskell FFI.
 *
 * Replaces the Haskell draw loop (OpenGirl.hs:2884-3850) with a single
 * FFI call. Iterates scene_object_manager in-place (zero copy to Haskell),
 * resolves transforms, frustum culls, creates/caches materials, emits
 * DrawCommand_C and SkinnedDrawCommand into caller-owned arrays.
 *
 * Goal: eliminate 20-50MB/s Haskell allocation from render hot path,
 * reduce GHC heap from 350MB to <50MB, prevent GC freezes.
 */
#ifndef DRAW_BUILDER_H
#define DRAW_BUILDER_H

#include "renderer_c_api.h"
#include "scene_object_manager.h"

#ifdef __cplusplus
extern "C" {
#endif

/* ---- Mesh registration (called from Haskell when mesh decode completes) ---- */

#define DB_MAX_FACES 16

typedef struct {
    uint64_t vb;
    uint64_t ib;
    uint32_t indexCount;
    uint32_t numFaces;
    uint32_t faceStarts[DB_MAX_FACES];
    uint32_t faceCounts[DB_MAX_FACES];
    /* [SPLIT65536 lane-OP 10-19] per-face VERTEX BASE: a draw of face f sets firstVertex = faceVBase[f]. All zero except the
     * main slot of a mesh of more than 65,536 vertices, whose u16 indices are run-relative (MeshBuffersC_S::main_range_vbase).
     * Non-decreasing in face order, so the LOD is split iff faceVBase[numFaces - 1] != 0 (dbLodSplit). */
    uint32_t faceVBase[DB_MAX_FACES];
} DBMeshLOD;

typedef struct {
    uint8_t  uuid[16];
    DBMeshLOD high;
    DBMeshLOD medium;    /* vb==0 if not available */
    DBMeshLOD low;       /* vb==0 if not available */
    DBMeshLOD lowest;    /* vb==0 if not available */
    uint8_t  isRigged;
    uint16_t numJoints;  /* from SkinInfo, for visibility classification */
} DBMeshEntry;

/* Register mesh buffers. C++ copies the entry — caller can free after return. */
RENDERER_API void engine_register_mesh(const DBMeshEntry* entry);

/* Unregister a mesh (e.g., on cache eviction). */
RENDERER_API void engine_unregister_mesh(const uint8_t uuid[16]);

/* Clear all registered meshes (call on TP). */
RENDERER_API void engine_clear_mesh_registry(void);

/* Flush texture + material caches (call when GPU textures re-upload). */
RENDERER_API void engine_draw_builder_flush_caches(void);

/* Reset stable draw-builder membership/retry state at the live TP choke point. */
RENDERER_API void engine_draw_builder_tp_reset(void);

/* Query mesh registry count. */
RENDERER_API uint32_t engine_mesh_registry_count(void);
/* A1 native change event; Haskell waits off-thread and serves it below visible work. */
RENDERER_API int32_t engine_shadow_demand_wait_pop(uint8_t outUUID[16], uint64_t* outEpoch);
RENDERER_API uint64_t engine_shadow_demand_epoch(void);
RENDERER_API void engine_shadow_demand_rearm_if_current(const uint8_t uuid[16], uint64_t epoch);
RENDERER_API int32_t engine_shadow_demand_active(const uint8_t uuid[16], uint64_t epoch);
RENDERER_API void engine_shadow_demand_rearm_after(const uint8_t uuid[16], uint64_t epoch, uint32_t delayMs);
RENDERER_API void engine_shadow_demand_clear(void);
RENDERER_API void engine_shadow_demand_start(void);
RENDERER_API void engine_shadow_demand_stop(void);
RENDERER_API void engine_shadow_demand_stats(uint32_t out[3]);
// Native geometry publication epoch for shadow-source cache invalidation.
RENDERER_API uint64_t engine_shadow_geometry_generation_native(void);

/* ---- Sculpt registration ---- */

RENDERER_API void engine_register_sculpt(
    const uint8_t uuid[16], uint8_t sculptType,
    uint64_t vb, uint64_t ib, uint32_t indexCount);

RENDERER_API void engine_clear_sculpt_registry(void);

/* ---- Prim fallback geometry (registered once at startup) ---- */

/* meshType: 0=Box, 1=Cylinder, 2=Sphere, 3=Prism, 4=Torus */
RENDERER_API void engine_register_prim_fallback(
    uint32_t meshType,
    uint64_t vb, uint64_t ib, uint32_t indexCount,
    uint32_t numFaces,
    const uint32_t* faceStarts,
    const uint32_t* faceCounts);

/* ---- Generated-volume registration (EOD A1 step-2) ----
 * volKey = the raw 23-byte CVolumeParams image (== the Haskell dlbVolCacheRef
 * Map key). Registers the REAL generated prim geometry so the C++ build emits it
 * instead of fallback boxes. Idempotent; re-register the whole cache each frame. */
RENDERER_API void engine_register_volume(
    const uint8_t* volKey,
    uint64_t vb, uint64_t ib, uint32_t indexCount,
    uint32_t numFaces,
    const uint32_t* faceStarts,
    const uint32_t* faceCounts);

RENDERER_API void engine_clear_volume_registry(void);

/* ---- Per-face LOCAL centroids, for view-dependent transparent ordering ----
 * (2026-08-17, the lamp.) The transparent sort keys on DrawCommand.worldCenter,
 * which is per-OBJECT: every face of a prim shares it, so an object's own faces
 * can only be ordered by a fixed, view-INDEPENDENT rule. On a two-layer shell
 * (the hollow/cut sphere of a lamp shade) correct alpha compositing needs the
 * object's faces back-to-front PER VIEW -- inner-then-outer seen from outside,
 * reversed from inside -- so any fixed order is right for exactly half the
 * sphere. That is the owner's "whole inside fine, half the outside fine, one
 * quadrant wrong": on the bad quadrant the INNER surface composites on top of
 * the outer one.
 *
 * These are LOCAL-space face centroids; the engine transforms one per draw by
 * that draw's modelMatrix each frame and sorts on the resulting world position.
 * Keyed by (indexBuffer, firstIndex), which emitPerFace sets from ib and
 * faceStarts[fi] -- so the key identifies exactly one face of one geometry.
 * Purely additive: no existing signature or struct changes (DrawCommand_C is
 * reinterpret_cast to DrawCommand, so neither may gain a field).
 * `centroids` is 3 floats per face, LOCAL space, numFaces entries. */
RENDERER_API void engine_set_face_centroids(
    uint64_t ib,
    uint32_t numFaces,
    const uint32_t* faceStarts,
    const float* centroids);

/* ---- [LEGACY-FACE-SIGN] per-face legacy face sign s ((b') NEON back-face fix, 2026-11-06) ----
 * One float per face (+1 / -1 / 0; the generator's FROZEN s table, DrawLoopBody.hs
 * legacyFaceSignCells), keyed exactly like engine_set_face_centroids (indexBuffer, faceStart),
 * sent by the same caller right after it. emitPerFace hands s to getOrCreateMaterial; only a
 * single-sided legacy prim face material carries it (into forward.frag's back-face test).
 * The caller writes EVERY face of every new geometry, 0 included. Purely additive. */
RENDERER_API void engine_set_face_signs(
    uint64_t ib,
    uint32_t numFaces,
    const uint32_t* faceStarts,
    const float* signs);

#ifdef __cplusplus
/* Engine-internal lookup (same translation unit set as vk_engine). Returns
 * nullptr when the face has no registered centroid -- callers fall back to the
 * per-object worldCenter, which is exactly today's behaviour. */
const float* dbLookupFaceCentroid(uint64_t ib, uint32_t firstIndex);
/* [LEGACY-FACE-SIGN] s of one face; 0 when none is registered (= today's look). */
float dbLookupFaceSign(uint64_t ib, uint32_t firstIndex);
#endif

/* ---- GLTF/PBR material table (A1 step-3, D1; PBR phase-2) ----
 * factors = base RGBA, metallic, roughness, normal scale, occlusion strength,
 * emissive RGB. xforms contains five RAW glTF transforms (25 floats) and
 * xformMask and samplerCodes use base/normal/MR/occlusion/emissive order. */
RENDERER_API void scene_set_gltf_material(
    const uint8_t materialID[16], const uint8_t baseColorTex[16],
    const uint8_t normalTex[16], const uint8_t metallicRoughnessTex[16],
    const uint8_t occlusionTex[16], const uint8_t emissiveTex[16],
    const uint8_t clearcoatTex[16], const uint8_t clearcoatRoughnessTex[16],
    const uint8_t clearcoatNormalTex[16], const float factors[14],
    const float xforms[40], const uint8_t samplerCodes[8],
    uint8_t xformMask, uint8_t alphaMode,
    float alphaCutoff, uint8_t doubleSided, uint8_t unlit,
    uint8_t clearcoat);
RENDERER_API void scene_set_gltf_material_v2(
    const uint8_t materialID[16], const uint8_t baseColorTex[16],
    const uint8_t normalTex[16], const uint8_t metallicRoughnessTex[16],
    const uint8_t occlusionTex[16], const uint8_t emissiveTex[16],
    const uint8_t clearcoatTex[16], const uint8_t clearcoatRoughnessTex[16],
    const uint8_t clearcoatNormalTex[16], const uint8_t transmissionTex[16],
    const uint8_t thicknessTex[16], const float factors[21],
    const float xforms[50], const uint8_t samplerCodes[10],
    uint16_t xformMask, uint8_t alphaMode,
    float alphaCutoff, uint8_t doubleSided, uint8_t unlit,
    uint8_t clearcoat, uint8_t transmission, uint8_t volume);
/* Cumulative process-lifetime PBR resolver population. Instrumentation only;
 * these values never participate in material selection. */
RENDERER_API void scene_get_pbr_population(
    uint64_t* seenTotal, uint64_t* activeTotal, uint64_t* fallbackTotal);
/* [OVR-FALL] cumulative glTF-override face resolutions (see getFaceTextureUUID), then the distinct
 * face counts per class (fallFaces = on | off). Instrumentation only. */
RENDERER_API void scene_get_ovr_fallthrough(
    uint64_t* pbrOnTotal, uint64_t* pbrOffTotal, uint64_t* onlyTotal,
    uint64_t* pbrOnFaces, uint64_t* pbrOffFaces, uint64_t* onlyFaces, uint64_t* fallFaces);
/* Ship-of-Theseus item 4 (d): the engine OWNS g_gltfMatTable; it is fed event-driven
 * (set on material Ready, remove on FIFO-evict) by the Haskell GLTF cache, NOT cleared
 * + refed per frame. No clear entry point (would empty the retained table). */
struct LegacyMaterialC;
RENDERER_API void scene_set_legacy_material(const uint8_t id[16], const struct LegacyMaterialC* value);
RENDERER_API void scene_remove_legacy_material(const uint8_t id[16]);

RENDERER_API void scene_remove_gltf_material(const uint8_t materialID[16]);

/* Ship-of-Theseus item 5: the per-object picking hash is now computed ENGINE-side
 * (uuidToMeshHashCpp over the scene object's own fullId, draw_builder.cpp) — there is
 * no Haskell feed and no g_hoverHashTable. The set_object_hoverhash / clear / batch
 * FFIs are gone (the engine reads its own UUIDs). */

/* ---- Per-mesh CE-READY set (A3 stage-b NRDRAW flip-prep 4a) ----
 * Fed mod-31 from Map.keys meshSnapshot; the C++ static-mesh lane in
 * engine_build_draws skips any registered mesh NOT in this set, matching the
 * Haskell lookupMeshWithSnapshot draw gate exactly (under confirm-on-hot ON).
 * Closes NRDRAW cppOnly (stale-resident registry meshes). Flag-armed; no-op flags-off. */
RENDERER_API void engine_set_mesh_ready(const uint8_t meshID[16]);
RENDERER_API void engine_clear_mesh_ready(void);
/* A3 NRRETAIN ISSUE-2: arm the ready-set latch (g_meshReadyActive=true) WITHOUT
 * inserting a key, so an empty upload-confirmed feed means "draw nothing" (gate
 * active over an empty set) instead of bypassing the gate. See draw_builder.cpp. */
RENDERER_API void engine_arm_mesh_ready(void);

/* ---- NRRETAIN visible-membership feed (A3 flip component 1, churn close) ----
 * Keyed by localId (uint32_t), NOT a mesh UUID. Fed clear-then-mark every retain
 * frame from Haskell's exact `visible` list; the retain build emits ONLY objects in
 * this set so the C++ build-time cull cannot diverge from Haskell's cull-time set
 * under motion (no phantom gray retained draws). Latch-armed (g_nrVisibleActive set
 * by engine_nr_set_visible only); no-op flags-off. Render-thread only. */
RENDERER_API void engine_nr_clear_visible(void);
RENDERER_API void engine_nr_set_visible(uint32_t localId);

/* ---- NRRETAIN INCREMENTAL DELTA feed (A3 perf — close the under-motion regression) ----
 * NORMAL delta frame: feed entered ∪ changed ∪ forced via engine_nr_set_delta (the
 * build skips KEPT-UNCHANGED objects so perObjMs scales with |delta|) + the frustum-
 * exited via engine_nr_set_departed (explicit SceneRemove; replaces the prev\cur
 * derivation that would full-wipe under a delta emit). RESYNC frame: skip the delta
 * feed (latch stays false) and feed the FULL set via engine_nr_set_visible — the
 * build falls back to the full walk. Render-thread only; no-op flags-off. */
RENDERER_API void engine_nr_clear_delta(void);
RENDERER_API void engine_nr_set_delta(uint32_t localId);
RENDERER_API void engine_nr_set_departed(uint32_t localId);
/* FIX-A: force the delta latch true for an empty-delta no-op frame (armed, no member
 * inserted) — Haskell calls it on the delta branch so an EMPTY delta walks 0 objects
 * and retains committed draws instead of degenerating to the full resync walk. */
RENDERER_API void engine_nr_arm_delta(void);
/* D4 cold-load carrier: drain the UUIDs of meshes that became READY this frame (see the
 * g_mesh_ready_uuids block). Copies up to maxOut raw 16-byte UUIDs into out16, clears the
 * queue, returns the TOTAL that was pending. Mirrors mesh_cache_drain_buffer_swapped. */
RENDERER_API uint32_t engine_nr_drain_ready_uuids(uint8_t* out16, uint32_t maxOut);
/* [NRDRIFT-FIELD material-class close] Route a texture UUID whose RESOLVED-material input
 * flipped (soft-alpha analyzeAlpha verdict change on a higher-res / downgrade RE-UPLOAD)
 * into the SAME ready-UUID carrier drained by engine_nr_drain_ready_uuids, so the retained
 * non-rigged set re-resolves the owning objects' face materials via the DELTA path instead
 * of waiting for the mod-31 RESYNC to silently heal them. This is the journal event for the
 * [NRDRIFT-FIELD] material=100% class (a2e80210): the flipped `blend` key yields a different
 * getOrCreateMaterial handle for the same face with NO journal event on the owning object.
 * Thread-safe (locks g_mesh_ready_uuid_mutex); called from texture_manager on a verdict flip.
 * See the definition in draw_builder.cpp for the full rationale. */
RENDERER_API void engine_nr_push_ready_uuid(const uint8_t* uuid);

/* [JOURNALFIX] (2026-08-02, LOWS WAR battle 5) drain the ready-UUID FAN queue and return
 * the localIDs of every object naming one of those textures (textureIDs ++ gltfOverrides),
 * resolved C-side over the FAT scene store. Closes the published-and-dropped journal the
 * S6 slim marshal created by emptying soTextureIDs/soGLTFOverrides Haskell-side. Returns
 * LIDs written (<= maxOut); overflow delivery contract is below. Render-thread only.
 * engine_nr_journalfix_stats reads the cumulative funnel (pushes/owners/capHits). */
/* Delivery contract: *outTotal > returned count requires immediate conservative
 * visible-set invalidation. UINT32_MAX denotes key/expansion saturation.
 * Invalid output arguments retain pending work; no periodic resync is required. */
RENDERER_API uint32_t engine_nr_ready_fan_owners(uint32_t* outLids, uint32_t maxOut,
                                                 uint32_t* outTotal);
RENDERER_API void engine_nr_journalfix_stats(uint64_t* pushes, uint64_t* owners,
                                             uint64_t* capHits);
/* [JOURNALFIX] attribution: cumulative ms inside the fan, worst single call, resolving calls. */
RENDERER_API void engine_nr_journalfix_cost(double* totalMs, double* maxMs, uint64_t* calls);
/* [CHG5 lane M 10-07, Envy C4 ruling (A)] perf.csv DECCORE cost columns, read-and-reset once per row on hs-render:
 * out[0] ladder selection flips since the last read, out[1] this frame's recorded lane draws, out[2] this frame's
 * joint-SSBO palettes, out[3] bit 0 = the ladder residency tick ran since the last read, bit 1 = OPENGIRL_LADDER_AB off phase. */
RENDERER_API void engine_ladder_cost_frame(uint64_t* out);

/* ---- src⑩d skinned material-resolution event fan ----
 * PIN_RENDER: publishers, the sole prepare consumer, staged owners, and the pre-G2
 * bridge are all owned by hs-render. There is no cross-thread queue or new lock. */
enum SkMatAssetKind {
    SKMA_TEXTURE         = 1,
    SKMA_MESH_FALLBACK   = 2,
    SKMA_RENDER_MATERIAL = 3
};

enum SkMatEventReason {
    SKMR_TEXTURE_RESIDENT = 1u << 0,
    SKMR_TEXTURE_REPLACE  = 1u << 1,
    SKMR_MATERIAL_MINT    = 1u << 2,
    SKMR_GLTF_UPSERT      = 1u << 3,
    SKMR_GLTF_REMOVE      = 1u << 4,
    SKMR_FALLBACK_UPSERT  = 1u << 5,
    SKMR_FALLBACK_REMOVE  = 1u << 6,
    /* [BODYCD F3] a resident texture was evicted (TextureManager::evictResident, EVICT-HOLD on).
     * Its owners go dirty like a REPLACE's, and their faces skip the L5 fresh hit for the build
     * that takes the event, so a skipped avatar drops the face exactly when a rebuild does. */
    SKMR_TEXTURE_EVICT    = 1u << 7
};

#define SKMAT_EVENT_REASON_COUNT 8

typedef struct SkMatEventStats_C {
    uint32_t structSize, enabled;
    uint64_t prepareCalls, rawPublished, distinctInserted, coalescedDuplicates;
    uint64_t suppressedZero, suppressedAfterOverflow;
    uint64_t rawByReason[SKMAT_EVENT_REASON_COUNT];
    uint64_t distinctByReason[SKMAT_EVENT_REASON_COUNT];
    uint64_t coalescedByReason[SKMAT_EVENT_REASON_COUNT];
    uint64_t inboxPending, inboxHighWater, overflowCount, overflowDiscarded, drainedDistinct;
    uint64_t fanCalls, fanTextureKeys, fanMeshKeys, fanMaterialKeys, fanOwnersPrepared;
    uint64_t fanTwoPassRetries, fanMismatches;
    double fanMsTotal, fanMsMax;
    uint64_t stagedOwnerCount, stagedOwnerHighWater;
    uint64_t bridgeMatchedOwners, bridgeMatchedCandidates;
    uint64_t bridgeWouldSkipAv, bridgeOtherwiseDirtyAv, bridgeAppliedMatcapAv;
    uint64_t latencySamples;
    uint32_t latencyP50Frames, latencyMaxFrames;
    uint64_t activeWindowDistinct, activeWindowBridges;
    uint64_t latestWindowDistinct, latestWindowBridges, completedWindows;
    uint64_t negativeControlDrops;
} SkMatEventStats_C;

/* Public publisher used by texture_manager and deterministic mechanical injection.
 * Repeated identical typed UUIDs coalesce before the one prepare fan. */
RENDERER_API void engine_sk_material_asset_event(
    uint8_t kind, const uint8_t uuid[16], uint8_t reason);
/* Sole destructive inbox consumer. Returns staged owner count, or 1 for fail-open all. */
RENDERER_API uint32_t engine_sk_prepare_material_events(void);
/* Cumulative-since-TP funnel snapshot; coherent across publishers and consumer. */
RENDERER_API void engine_sk_material_event_stats(SkMatEventStats_C* out);

/* ---- Face-data fallback + skipUntextured gate (A1 step-4) ---- */
RENDERER_API void scene_set_facedata_fallback(
    const uint8_t meshID[16],
    const uint8_t* texIDs, uint8_t texIdCount,
    const CTextureEntry* faces, uint8_t faceCount);
RENDERER_API void scene_clear_facedata_fallback(void);
RENDERER_API void engine_mark_texture_failed(const uint8_t uuid[16]);
RENDERER_API void engine_clear_failed_textures(void);
RENDERER_API void engine_set_hide_untextured(uint8_t on);
RENDERER_API int  renderer_drain_held_textures(uint8_t* outBuf, int maxCount);

/* ---- Initialization ---- */

/* Call once after renderer_init. fallbackMaterial = primMat handle. */
RENDERER_API void engine_draw_builder_init(uint64_t fallbackMaterial);

/* ---- Per-frame parameters ---- */

typedef struct {
    /* SL-space camera (for nearby query + angVel) */
    float camSLx, camSLy, camSLz;
    float drawDist;

    /* Engine-space VP matrix (column-major, for frustum extraction) */
    float vpMatrix[16];

    /* Engine-space camera position (for LOD distance) */
    float camEngX, camEngY, camEngZ;

    /* Own avatar info */
    uint8_t  myAgentUUID[16];
    uint32_t myAvatarLocalID;    /* for always-visible check */

    /* Self-avatar rendering (predicted position + body rotation) */
    float myPredX, myPredY, myPredZ;       /* SL predicted pos */
    float myBodyRotX, myBodyRotY, myBodyRotZ, myBodyRotW;  /* SL body rot */

    /* Angular velocity total time (for rotation extrapolation) */
    float angvelTime;

    /* Frame count (for diagnostics) */
    uint32_t frameCount;
} DBFrameParams;

/* ---- Main draw builder ---- */

/* Build all draw commands for this frame.
 * Iterates scene_object_manager in-place (zero Haskell allocation).
 * Writes non-rigged draws to dcArray, skinned draws to sdcArray.
 * Returns total objects processed via return value.
 *
 * Phase 1: non-rigged only (outSkinnedDrawCount = 0).
 * Phase 2: adds skinned draws.
 */
RENDERER_API uint32_t engine_build_draws(
    const DBFrameParams* params,
    DrawCommand_C* dcArray, uint32_t maxDraws,
    void* sdcArray, uint32_t maxSkinnedDraws,
    uint32_t* outDrawCount,
    uint32_t* outSkinnedDrawCount);

/* W2-0 draw-cache Level-1 attribution. Called once per rendered frame with the
 * exact cache-fire conjunct mask and frame timings. The engine accumulates and
 * periodically reports per-bit causes, fire rate, conditional/unconditional
 * fbBuild cost, worker service, bundle age, total frame, and W2 refill upkeep. */
RENDERER_API void engine_drawcache_l1_frame(
    uint32_t fireMask, double fbBuildMs, double workerServiceMs,
    uint32_t bundleAge, double totalFrameMs);

/* ---- Frustum-membership query (frustum-aware mesh residency) ---- */

/* Returns the localIds of non-avatar scene objects whose bounding sphere is
 * inside the view frustum, reusing engine_build_draws' exact transform/bounds/
 * frustum math + the engine's CURRENT camera (renderer_get_camera, viewProj
 * computed identically to the live cull) so the residency set is a superset of
 * the drawn set — no "in view but not resident" holes. Pass the SL-space camera
 * (camSL*), draw distance, own-avatar localId (always-resident), and a margin:
 * marginScale >= 1.0 widens the kept set beyond the draw frustum for pre-load
 * hysteresis (promote pop-in mitigation); 1.0 == identical to the draw cull.
 * Writes up to maxOut localIds to outLocalIds; returns the count written.
 * Render-thread only. */
RENDERER_API uint32_t engine_query_frustum_membership(
    float camSLx, float camSLy, float camSLz,
    float drawDist,
    uint32_t myAvatarLocalID,
    float marginScale,
    uint32_t* outLocalIds, uint32_t maxOut);

/* ---- Stage A1: engine-authored frustum-membership {entered,left} LID delta ----
 * engine_query_frustum_membership stages, on every call, the localIds that ENTERED
 * (cur \ prev) and LEFT (prev \ cur) the in-frustum set vs the previous query. These
 * drains copy up to cap staged LIDs into out, clear the stage, and return the TOTAL
 * pending (n>cap => truncation, unreachable for {entered} at cap==65536). The status
 * returns 1 when Haskell must rebuild both membership sets from the full pull this
 * drain (scene-clear reset / walk truncation / would-exceed-cap). Render-thread only,
 * no lock (single producer+consumer). See draw_builder.cpp Stage A1 block. */
RENDERER_API uint32_t engine_frustum_drain_entered(uint32_t* out, uint32_t cap);
RENDERER_API uint32_t engine_frustum_drain_left(uint32_t* out, uint32_t cap);
RENDERER_API uint32_t engine_frustum_delta_status(void);

/* ---- Stage A2: the DELTA-LANE query variant (fills NO out-array) ----
 * Runs the SAME walk + {entered,left} staging as engine_query_frustum_membership but
 * transports nothing back through an array — Haskell drains {entered,left,status} to
 * maintain its frustumLidsSet incrementally (the frCall/frPeek transport deletion). The
 * walk cap is 65536 (identical to the full pull => identical truncation semantics).
 * Returns the member count (telemetry only). See draw_builder.cpp Stage A2 block. */
RENDERER_API uint32_t engine_query_frustum_membership_delta(
    float camSLx, float camSLy, float camSLz,
    float drawDist,
    uint32_t myAvatarLocalID,
    float marginScale);

/* ---- Stage B1 SHADOW: engine-side self-scheduled frustum-query due-decision ----
 * engine_build_nonrigged_draws_add_to_graph evaluates a port of the Haskell camera-eps
 * gate every frame (perf-inert, decision only — no walk/stage), gated on
 * OPENGIRL_EVICT_PROFILE2. These getters return the cumulative "due" (would-query) and
 * "consideration" (passed the mod-N min-gap) counts; MeshEviction's window emit diffs
 * them vs Haskell's actual query cadence (fpRebuilt) => the frSchedParity oracle that
 * validates the port before the B-flip (OPENGIRL_FRUST_SELF_SCHED) moves scheduling
 * engine-side. Plain cumulative reads, render-thread. See draw_builder.cpp Stage B1. */
RENDERER_API uint64_t engine_frustum_sched_shadow_due_count(void);
RENDERER_API uint64_t engine_frustum_sched_shadow_consider_count(void);

/* ---- Stage B THE B-FLIP: engine-AUTHORITATIVE self-scheduled frustum query ----
 * OPENGIRL_FRUST_SELF_SCHED (default-ON). engine_build_nonrigged_draws_add_to_graph runs the
 * membership walk + {entered,left} staging on its OWN due-decision; Haskell drains transport-
 * free. query_gen = cumulative self-scheduled walk count (the "a walk ran this frame" edge
 * Haskell keys its per-query semantics off — drain / derive-fp / reconcile / touch / timing
 * only when it advances). last_full = 1 if the last self-scheduled walk was a periodic/cold
 * full-reconcile frame (design section 3 — engine-owned full cadence, OPENGIRL_FRUST_FULL_EVERY).
 * read_members COPIES the full last-query in-frustum LID set (g_frustumPrev, NO clear) for the
 * frMembDrift oracle + rebuild-from-full self-heal. See draw_builder.cpp Stage B THE B-FLIP. */
RENDERER_API uint64_t engine_frustum_sched_query_gen(void);
RENDERER_API uint32_t engine_frustum_sched_last_full(void);
RENDERER_API uint32_t engine_frustum_read_members(uint32_t* out, uint32_t cap);

/* ---- FP-RELOCATE rung 1 (2026-09-08): the in-frustum residency mesh set lives here ----
 *
 * PIN_RENDER (all of them). The engine derives `fp` -- MeshEviction.hs's `frustumProtect`
 * -- from its own in-frustum LID set (g_frustumPrev) over its own scene store, KEEPS it,
 * stamps last_used_frame for it itself, and hands Haskell ONE SCALAR per query frame.
 * The set materialises back into Haskell only under the INCREMENT-1 fire gate and for the
 * cadenced periodic readers. Full rationale + the byte-identity argument: draw_builder.cpp.
 *
 *   engine_fp_build()      rebuild from g_frustumPrev; returns fpSize. Call ONLY where
 *                          Haskell used to run `fp = Set.fromList [...]` (query frames).
 *   engine_fp_size()       fpSize, no rebuild.
 *   engine_fp_gen()        build generation; a Haskell-side mirror memoises against it.
 *   engine_fp_members()    SORTED ASCENDING, UNIQUE, 16 B/member -> Set.fromDistinctAscList.
 *   engine_fp_minmax()     Set.findMin / Set.findMax; 0 == Set.null.
 *   engine_fp_touch(f)     stamp last_used_frame over the set (mesh_touch_batch semantics).
 *   mesh_frustum_resident_mask()  ONE crossing per pump for the request-side LOAD gate.
 *   engine_fp_negctl_set() N1 negative control (gate legs only).
 *   engine_fp_stats()      anti-vacuity counters for [EVSTAGE].
 */
RENDERER_API uint32_t engine_fp_build(void);
RENDERER_API uint32_t engine_fp_size(void);
RENDERER_API uint64_t engine_fp_gen(void);
RENDERER_API uint32_t engine_fp_contains(const uint8_t* uuid16);   /* [M6p] 1 = in fp (protected); render thread */
RENDERER_API void     engine_fp_negctl_set(uint32_t on);
RENDERER_API uint32_t engine_fp_members(uint8_t* out, uint32_t cap);
RENDERER_API uint32_t engine_fp_minmax(uint8_t* outMin, uint8_t* outMax);
RENDERER_API uint32_t engine_fp_touch(uint64_t frameNum);
RENDERER_API uint32_t mesh_frustum_resident_mask(const uint8_t* uuids, uint32_t n,
                                                 uint8_t* outMask);
RENDERER_API void     engine_fp_stats(uint64_t* outBuilds, uint64_t* outTouches,
                                      uint64_t* outTouchedN, uint64_t* outMaskCalls,
                                      uint64_t* outMaskUuids);

/* ---- FRTEX-RELOCATE rung 5 (2026-09-09): the in-frustum TEXTURE set is built here ----
 *
 * PIN_RENDER. MeshEviction.hs's frustum-texture set (frustTexCacheRef ->
 * setTextureCacheInFrustumSet, the SOFT upload-priority hint) was a Haskell rescan over
 * the in-frustum objects every 'frustTexEvery'-th query (2.9 ms mean / 80 ms p99 per pass
 * frame on main; the ffTex lane of the spike anatomy). The engine now derives the same set
 * from g_frustumPrev over its own store + material table and hands Haskell the SORTED
 * UNIQUE 16-byte members (Set.fromDistinctAscList). Contract + identity argument in
 * draw_builder.cpp (FRTEX-RELOCATE block).
 *
 *   engine_frtex_build()        rebuild from g_frustumPrev; returns the member count.
 *   engine_frtex_members()      SORTED ASCENDING, UNIQUE, 16 B/member.
 *   engine_frtex_negctl_set()   N1 negative control: drop the SMALLEST member per build.
 *   engine_frtex_builds()       build counter for the [EVSTAGE] anti-vacuity field.
 */
RENDERER_API uint32_t engine_frtex_build(void);
RENDERER_API uint32_t engine_frtex_members(uint8_t* out, uint32_t cap);
RENDERER_API void     engine_frtex_negctl_set(uint32_t on);
RENDERER_API uint64_t engine_frtex_builds(void);

/* ---- E-2 FRUSTSETS (lane-HP 2026-10-30): one walk per frustum drain, no dead work ----
 * Page memory/lanes/lane-HP_E2_FRUSTSETS_PAGE_2026-10-30.md; contract in draw_builder.cpp (E-2 block).
 * Default ON; OPENGIRL_FRUSTSETS=0 restores the three per-drain walks byte-identically.
 *   engine_frust_drain_sets(frame, flags)  the ONE fold over g_frustumPrev on a B-flip drain:
 *       builds fp (as engine_fp_build) AND the LOD reconcile's query rows + set (as
 *       engine_evict_stage_query) from it. Returns fpSize. flags bit0 = the [FILL-LAG] stamp is
 *       gated off this drain (witness count only). PIN_RENDER.
 *   engine_frust_sets_fixture(...)         QC: kind 0 = the E-2 texture dedup+sort, 1 = the pre-E-2
 *       sort+unique (both drop null keys), 2 = the E-2 fp key sort (nulls kept); sabotage drops the
 *       smallest output. Returns the output count (<= cap written, 16 B each). */
RENDERER_API uint32_t engine_frust_drain_sets(uint64_t frame, uint32_t flags);
RENDERER_API uint32_t engine_frust_sets_fixture(uint32_t kind, uint32_t sabotage, const uint8_t* keys,
                                                uint32_t n, uint8_t* out, uint32_t cap);

/* ---- DP-RELOCATE rung 2 (2026-09-08): the distance-protect near-floor set lives here --
 *
 * PIN_RENDER (all of them). The engine OWNS the grow-then-swap superset the
 * `distanceProtect` shard maintains (MeshEviction.hs distProtPublishedRef /
 * distProtAccumRef) and hands Haskell ONE SCALAR per pass. Haskell still runs the slice
 * SCAN over the `objectsRaw` snapshot it already holds and still owns the cursor and the
 * force-full decision — see the long WHY block in draw_builder.cpp for the two reasons an
 * engine-side rescan cannot be byte-identical (population: objectsRaw is the cached
 * nearby marshal, not _objects; position: the predicate reads the one volatile field).
 *
 *   engine_dp_slice_add()     accum := accum UNION this slice's hits (cursor = census only)
 *   engine_dp_freeze()        consumed := published UNION accum -- THIS PASS's value, taken
 *                             at the point the Haskell shard binds `consumed`. ⛔ MUST be
 *                             called BEFORE engine_dp_publish_accum: the Haskell binding
 *                             reads `published` before the swap, so a swap-then-answer port
 *                             would drop the old published set on the boundary pass =
 *                             UNDER-INCLUSION = the evict-a-visible-mesh class.
 *   engine_dp_publish_accum() published := accum; accum := empty   (the boundary swap)
 *   engine_dp_publish_full()  published := the full scan; accum := empty; consumed :=
 *                             published (bootstrap / the TP-cleared force-full)
 *   engine_dp_size()          |consumed| -- the scalar Haskell consumes
 *   engine_dp_members()       SORTED ASCENDING, UNIQUE, 16 B -> Set.fromDistinctAscList.
 *                             Oracle + capped diagnostics only; NOT on the ship path.
 *   engine_dp_negctl_set()    MASK. bit0 = N-dp (drops the SMALLEST member -- deliberately
 *                             not the largest, so it cannot cancel bit1). bit1 = REPRODUCE
 *                             evictGateNegCtlOn's `Set.deleteMax` (MeshEviction.hs:3583),
 *                             which is behaviour the relocated arm owes, not a control.
 *   engine_dp_stats()         anti-vacuity, incl. the shard-cursor BITMASK (must read 0xF).
 */
RENDERER_API uint32_t engine_dp_slice_add(const uint8_t* uuids, uint32_t n, uint32_t cursor);
RENDERER_API uint32_t engine_dp_freeze(void);
RENDERER_API uint32_t engine_dp_publish_accum(void);
RENDERER_API uint32_t engine_dp_publish_full(const uint8_t* uuids, uint32_t n);
RENDERER_API uint32_t engine_dp_size(void);
RENDERER_API uint32_t engine_dp_members(uint8_t* out, uint32_t cap);
RENDERER_API void     engine_dp_negctl_set(uint32_t mask);
RENDERER_API void     engine_dp_stats(uint64_t* outSlices, uint64_t* outFulls,
                                      uint64_t* outHits, uint64_t* outPublishes,
                                      uint32_t* outCursorSeen);

/* ---- PROTECT-UNION rung 4 (2026-09-08): the protect union + the demote pick ----------
 *
 * PIN_RENDER. `extra` is the Haskell REMAINDER of the protect algebra
 * (visSet UNION selfAttachProtect UNION hoverProtect UNION gracedMeshProtect UNION
 * avatarResidentProtect [UNION justDemoted for Tier 2]), already sorted-ascending-unique
 * because it comes from Set.toList on a Data.Set LLUUID. The engine unions its own fp
 * (rung 1) and dp (rung 2) components into it by 3-way merge and hands the RESULT to the
 * UNCHANGED mesh_query_oldest_hot_impl.
 *   flags bit0 = union fp, bit1 = union dp. Production arm passes 3.
 *
 * ⛔ mesh_query_oldest_hot_impl's "last_used_frame ASC, UUID ASC (memcmp)" tiebreak is a
 * standing PIN_SEQ obligation (mesh_cache.h:265-283) and v2 does not touch it: v2 changes
 * only WHERE THE PROTECT SET COMES FROM, not one line of the ranking.
 *
 * This deletes, on every FIRING frame: the ~6.2k-element `Set.unions` of five sets
 * (MeshEviction.hs), the rung-1 fp materialiser (~6.2k fresh 16-byte ByteStrings), the dp
 * materialiser, and the `Set.toList -> map uuidBytes -> BS.concat` 99 KB re-flattening at
 * MeshCache.hs:1783-1785. */
RENDERER_API uint32_t engine_protect_union_size(const uint8_t* extra, uint32_t extraN,
                                                uint32_t flags);
RENDERER_API uint32_t engine_protect_union_members(uint8_t* out, uint32_t cap);
/* N-prot (gate legs only): drop the LARGEST union member so protD MUST go > 0 -- and, since
 * the member really is removed from the set the pick sees, evictInFrustum can too.
 * ⛔ Never on a ship leg: it deliberately un-protects a mesh. */
RENDERER_API void     engine_protect_negctl_set(uint32_t on);
RENDERER_API uint32_t mesh_query_oldest_hot_v2(uint32_t n, uint64_t min_age, uint64_t cur_frame,
                                               const uint8_t* extra, uint32_t extra_n,
                                               uint32_t flags,
                                               uint8_t* out_uuids, uint64_t* out_frames);
RENDERER_API void     engine_protect_stats(uint64_t* outBuilds, uint64_t* outExtraN,
                                           uint64_t* outUnionN, uint64_t* outQueries);

/* ---- STAMP (CPU arc lane B rung 2, 2026-09-23): writers that stamp in the engine (frame_core_stamp.h) ----
 * PIN_RENDER. protect-union flags bit2 = union the fcst visSet (see protect_build_union).
 *   fcst_skbuilt_stamp()  W1 fbTouch: pending-touch + vis-stamp g_skBuiltMeshIds; returns the count stamped.
 *   fcst_kept_warm()      W2 warm half: cand over the fcst kept vector and g_fpMids (kept u fp on the skip
 *                         lane, fp \ kept on the rebuild lane), batch WARM filter, pending-touch the WARM
 *                         subset, copy it out ascending. Returns |WARM|; *outCandN = |cand|. */
RENDERER_API uint32_t fcst_skbuilt_stamp(void);
RENDERER_API uint32_t fcst_kept_warm(uint32_t skipLane, uint8_t* out, uint32_t cap, uint32_t* outCandN);

/* ---- SHADOW draw-build (OPENGIRL_DRAWBUILD_SHADOW, EOD Path A1 step-1) ----
 *
 * Non-production additive instrumentation. These two entry points let Haskell
 * RE-GROUND the existing (dead) engine_build_draws onto the live mesh handles
 * WITHOUT submitting anything: the production draw stays 100% Haskell. The
 * shadow build runs into an engine-internal scratch array and only the draw
 * COUNT is returned, so the C++ build can be proven to run + roughly match the
 * Haskell draw count before any production flip (the per-slot diff oracle +
 * the D1/D2/D3 material ports are the NEXT sub-step). Render-thread only.
 */

/* Register a mesh into g_meshRegistry directly from the live off-heap mesh
 * handle (MeshBuffersC_S*, passed as void*), reading the high + medium/low/lowest
 * LOD vertex/index buffers + submesh ranges straight out of the engine struct.
 * No DBMeshEntry marshal on the Haskell side — Haskell only passes the UUID +
 * the handle it already holds in dlbMeshCache/dlfMeshSnapshot. No-op on null
 * handle. Calls engine_draw_builder_init(0) lazily on first use so the shadow
 * build's g_initialized guard passes. Render-thread only. */
RENDERER_API void engine_register_mesh_from_handle(
    const uint8_t uuid[16], const void* meshBuffersHandle);

/* A1 step-4b: LIGHTWEIGHT mesh-only registry clear for the PRODUCTION submit lane,
 * called every frame BEFORE re-registering the resident snapshot so the mesh
 * registry holds ONLY this frame's resident meshes (no stale evicted entries →
 * no device-lost). Distinct from engine_clear_mesh_registry (the heavy TP clear
 * that also wipes material/texture caches). NOT used by the shadow oracle path. */
RENDERER_API void engine_clear_mesh_entries(void);

/* ITEM 3 — engine-OWNED mesh registry + upload-confirmation ready-set. Maintains
 * g_meshRegistry + g_meshReadySet from the engine's own g_mesh_by_uuid HOT inventory
 * using an incremental pointer-gated algorithm (rebuild an entry only on a handle-pointer
 * change; retain across in-place LOD swaps; prune on eviction; same-ptr upload-confirmation
 * gate) — the engine port of the deleted Haskell per-frame mesh + ready feed. Called once
 * per cache-miss frame. Render-thread only. */
RENDERER_API void engine_refeed_meshes_own(uint32_t frameCount);

/* SHADOW draw build: pulls the engine's CURRENT camera (renderer_get_camera,
 * computing viewProj identically to engine_query_frustum_membership / the live
 * cull) so Haskell passes only the SL-space camera + draw distance + own-avatar
 * localId + frame counter. Populates a DBFrameParams, calls engine_build_draws
 * into an engine-internal thread_local scratch array, and returns the non-rigged
 * draw count (outDrawCount). DOES NOT submit / DOES NOT touch the production
 * scene graph. Skinned draws are Phase-2 (count 0 in this step). Render-thread
 * only. Returns 0 if not initialized / on bad input. */
RENDERER_API uint32_t engine_build_draws_shadow(
    float camSLx, float camSLy, float camSLz,
    float drawDist,
    uint32_t myAvatarLocalID,
    uint32_t frameCount);

/* A1 step-4b: PRODUCTION submit of the C++ non-rigged draws (OPENGIRL_EOD_SUBMIT,
 * default-off, eyes-gated). Builds + submits straight to the GPU; returns the
 * non-rigged draw count. Skinned/rigged stays Haskell. */
RENDERER_API uint32_t engine_build_draws_submit(
    float camSLx, float camSLy, float camSLz,
    float drawDist,
    uint32_t myAvatarLocalID,
    uint32_t frameCount);

/* A3 RETAINED non-rigged add-to-graph (OPENGIRL_EOD_NRRETAIN, default-OFF). Builds
 * the C++ non-rigged draws (with the device-lost residency/null-buffer guards
 * active) and routes them per-object into the engine's RETAINED scene-graph lanes
 * (Renderer_SceneAddMultiWithHash) with object-picking hashes + per-frame tier
 * reconciliation (SceneRemove of departed/evicted objects). The retained sibling
 * of engine_build_draws_submit; mirrors engine_build_skinned_draws_add_to_graph.
 * Returns the number of objects added this frame. */
RENDERER_API uint32_t engine_build_nonrigged_draws_add_to_graph(
    float camSLx, float camSLy, float camSLz,
    float drawDist,
    uint32_t myAvatarLocalID,
    uint32_t frameCount);

/* MISSION-09 default-off committed-render probe. Called after every Haskell
 * transform writer to snapshot an independent semantic attachment universe and
 * authoritative matrices. Vulkan consumes the request after SceneGraph::commit
 * and compares every actual committed face that will be submitted. Read-only. */
RENDERER_API void engine_attachment_follow_probe(
    uint32_t myAvatarLocalID, uint32_t frameCount);

/* Default-on retained non-rigged attachment transform handoff. This is the final
 * non-rigged transform owner, after generic spinner writes. It independently
 * enumerates/reclassifies all engine-owned retained graph objects every frame,
 * then copies only changed authoritative resolver matrices. The maintained map
 * is reconciled but is not the follow universe. OPENGIRL_ATTACH_FOLLOW=0 opts out. */
RENDERER_API uint32_t engine_attachment_follow_tick(uint32_t frameCount);

/* [ATTORACLE] attachment bugs 1 + 2 (lane B, 2026-09-24): LEG-ONLY oracle driver, called right after the follow
 * tick under OPENGIRL_ATTACH_ORACLE=1 (draw_builder.cpp). roots7 = per sampled avatar the drawn render-root
 * pos xyz + rot xyzw (SL); wmBufs = their world-matrix buffers; lightPosSL3 = the lights' used positions. */
RENDERER_API void engine_attach_oracle_tick(uint32_t frame, const uint32_t* avLids, const float* roots7,
                                            const float* const* wmBufs, uint32_t nAv, uint32_t selfLid,
                                            float camYawRad, const uint32_t* lightLids, const float* lightPosSL3,
                                            uint32_t nLights);

/* Clear the NRRETAIN per-object tracking set (call on TP / scene clear so a stale
 * prev-set does not SceneRemove fresh-region objects). */
RENDERER_API void engine_nrretain_clear(void);

/* [NRDRIFT] LIVE retained-set drift oracle (engine-internal, same-instant). The
 * permanent replacement for the DEFUNCT [DRAWREC-A1DIFF] (whose HS-side capture died
 * with the 07-01 loop-delete arc). Re-runs the engine's OWN full non-rigged build into
 * a private SCRATCH buffer (NEVER committed) and diffs it vs the live retained _objects
 * set the g_nrDeltaSet delta feed maintains: per-object presence (retainedOnly /
 * rebuiltOnly) + per-DrawCommand STRUCTURAL field mismatch (fieldMism). Prints a
 * [NRDRIFT] window line EVERY call (incl. drift==0 and the RESYNC-frame SKIP) so
 * silence is distinguishable from not-running. Cadence + arming are Haskell-side
 * (OPENGIRL_NRDRIFT_EVERY, default 600, 0=off). Render-thread only; forces + restores
 * g_nrDeltaActive/g_nrRetainRanges around the scratch build; never touches the graph.
 *
 * READ THE VALIDITY ENVELOPE before citing this as the Stage-D re-land bar:
 *  - retainedOnly EXCLUDES legacy HS-owned entries (hoverHash==0 foliage lane, reported
 *    hsOwned) — the engine nearby-set build structurally never emits those (pcode 9/47).
 *  - fieldMism (surfaced as structDrift) is the MOTION-ROBUST core signal (a retained
 *    DrawCommand the delta feed left structurally STALE = the Stage-D danger class); it
 *    only compares objects present in BOTH sets, so camera motion cannot false-fire it.
 *  - the strict all-axes-0 bar (atRest) is authoritative only under a STATIC camera:
 *    under motion retainedOnly/rebuiltOnly can show transient CULL-BOUNDARY counts (the
 *    engine build-time sphereInFrustum cull vs Haskell's cull-time cppVisSet diverge at
 *    the frustum edge). Calibrate the per-axis noise floor at a live venue (static +
 *    orbit legs) before trusting atRest; structDrift is the load-bearing gate. */
RENDERER_API void engine_nrdrift_check(
    float camSLx, float camSLy, float camSLz,
    float drawDist,
    uint32_t myAvatarLocalID,
    uint32_t frameCount);

/* ---- A1 per-slot DIFF oracle (OPENGIRL_DRAWBUILD_SHADOW, EOD Path A1 step-2) ---
 *
 * Additive, non-production. The shadow build (engine_build_draws_shadow) runs the
 * C++ draw builder into a scratch array that is never submitted. This readback
 * lets Haskell diff the C++ shadow records vs its own production DrawCommand
 * records PER-SLOT, keyed by (objLID, faceSlot), to find where the C++ builder
 * DIVERGES before any production flip.
 *
 * SCOPE: only the MESH-STATIC lane (registered, NON-rigged, NON-avatar mesh
 * objects emitted via emitSingleDraw/emitPerFace). Sculpts / prim-fallback /
 * rigged / GLTF are NOT recorded here (g_a1CurIsStaticMesh stays 0 on those
 * branches) so the D1/D2/D3 material landmines do not pollute the diff — those
 * lanes are later sub-steps.
 *
 * KEY: objLID*256 + slot, where slot is the per-object EMIT ORDER among visible
 * faces (0 for single-draw; 0..n-1 for per-face, counting ONLY emitted faces).
 * This matches the Haskell production key (DrawLoopBody.hs:1121 meshId =
 * objLID*256 + (dcIdx - sgStartDcIdx)) so the two sides line up slot-for-slot.
 *
 * Handle bits (vb/ib/material) are DELIBERATELY EXCLUDED — they recycle on
 * evict->realloc and would false-fail. modelMatrix/worldCenter/worldRadius are
 * exposed for a TOLERANT (1e-4) compare on the Haskell side (the draw_builder's
 * own quatMul has different associativity than the resolve brick — transform
 * divergence is EXPECTED and is itself a quantified finding).
 *
 * 56 bytes, pack(1). Render-thread only. */
#pragma pack(push, 1)
typedef struct {
    uint32_t objLID;         /* source scene-object localId */
    uint32_t slot;           /* per-object visible-emit-order slot (0-based) */
    uint32_t firstVertex;    /* DrawCommand_C.firstVertex (always 0 today) */
    uint32_t vertexCount;    /* DrawCommand_C.vertexCount (always 0 today) */
    uint32_t firstIndex;     /* DrawCommand_C.firstIndex */
    uint32_t indexCount;     /* DrawCommand_C.indexCount */
    uint32_t renderLayer;    /* DrawCommand_C.renderLayer (0=opaque,1=transp) */
    float    mm[16];         /* DrawCommand_C.modelMatrix (column-major) */
    float    wc[3];          /* DrawCommand_C.worldCenter (engine space) */
    float    wr;             /* DrawCommand_C.worldRadius */
    uint64_t a1MaterialKey;  /* A1 step-3 canonical material key (resolved params; NOT the cache key) */
    uint32_t a1HoverHash;    /* A3 stage-b: Haskell-fed CRC32 picking hash (uuidToMeshHash); 0 if un-fed */
} DrawBuildA1Rec;            /* = 4*7 + 64 + 12 + 4 + 8 + 4 = 120 bytes */
#pragma pack(pop)

/* sizeof guard for the Haskell stride check (MUST == 120). */
RENDERER_API uint32_t engine_drawbuild_a1_sizeof_rec(void);

/* Arm A1 capture for the NEXT engine_build_draws_shadow call. Clears the
 * accumulator. engine_build_draws_shadow calls this internally so Haskell does
 * not need to — exposed for completeness. Zero cost when never armed (the emit
 * fast path checks one bool). */
RENDERER_API void engine_drawbuild_a1_capture_begin(void);

/* Number of mesh-static records captured by the last shadow build. */
RENDERER_API uint32_t engine_drawbuild_a1_count(void);

/* Read back up to maxOut records into out[]. Returns the TRUE count (caller
 * treats true > maxOut as a cap hit -> oracle SKIP, never silent truncation). */
RENDERER_API uint32_t engine_drawbuild_a1_get(DrawBuildA1Rec* out, uint32_t maxOut);

/* ---- A2 Stage-b slice-1: C++ SKINNED-draw BUILD + DIFF oracle ----
 *
 * Additive, non-production. The A1-analog for the rigged lane. Haskell registers
 * the per-emit skinned INPUTS (the values it already holds at its
 * emitSkinnedSingle'/emitSkinnedPerFace' poke sites — vb/ib/material/skinnedMM/
 * palette-ptrs/jointCount/renderLayer/hoverHash + the per-face ranges + per-face
 * visible bits the load-bearing visibility classifier decided), then
 * engine_build_skinned_draws ASSEMBLES the 136-byte SkinnedDrawCommand POD from
 * them (expanding per-face units, skipping invisible faces) into an engine
 * scratch array that is NEVER submitted, and records the per-slot SDC for the
 * [SKINREC-A2DIFF] diff. The palette pointers are pass-through ONLY (never
 * freed/owned C++-side). KEY = the SDC array slot (emit order). Render-thread
 * only. All dead unless the Haskell shadow oracle drives it. */

/* Begin a fresh registration cycle (clears the input + record tables). */
RENDERER_API void engine_skin_input_begin(void);

/* Register one per-emit skinned input unit (mode 0=single, 1=per-face). For
 * mode 0 pass nFaces=1 with faceStarts[0]=0, faceCounts[0]=totalIdxCount,
 * faceVisible[0]=1, faceMaterials[0]=the unit material. For mode 1 pass nFaces
 * ranges + their visible bits + per-FACE materials (Haskell pokes a distinct
 * getMaterialBaked fi per face). */
RENDERER_API void engine_register_skin_input(
    uint32_t avatarLID, uint32_t baseSlot, uint8_t mode,
    uint64_t vb, uint64_t ib,
    const float mm[16], uint32_t renderLayer, uint8_t index32,
    uint32_t jointCount, uint64_t jointMatPtr, uint64_t invBindPtr,
    uint32_t hoverHash,
    uint32_t paletteId, uint32_t meshIdBase, uint32_t removeRange,
    uint32_t nFaces,
    const uint32_t* faceStarts, const uint32_t* faceCounts,
    const uint8_t* faceVisible, const uint64_t* faceMaterials);

/* Assemble the SDCs from the registered inputs (NOT submitted). Returns count. */
RENDERER_API uint32_t engine_build_skinned_draws(void);

/* A3 RETAINED skinned add-to-graph (OPENGIRL_EOD_SKINRETAIN, default-OFF). The
 * retained sibling of engine_build_skinned_draws_submit: routes the assembled SDCs
 * into the engine's RETAINED scene-graph skinned lane (removeSkinnedMeshRange +
 * addSkinnedWithPalette per unit) so the cache-hit fast path re-renders avatars
 * with zero per-frame work. Requires the per-unit paletteId/meshIdBase/removeRange
 * forwarded via engine_register_skin_input. Returns the SDC count added. */
RENDERER_API uint32_t engine_build_skinned_draws_add_to_graph(void);

/* Visual-corpus/R9 readback. This is an observer-only diagnostic, not the
 * structural-differ export format. For each requested avatar LID, writes seven
 * uint32 words: [lid, buildMask, inputRecords, retainedRecords, stateFlags,
 * paletteId, buildSeq]. buildMask bits are: head-pass=1, no-avatar=2,
 * mesh-not-ready=4, stale-registry=8, no-invbind=16, slot-not-resident=32,
 * slot-invalid=64. stateFlags: present=1, gated=2. A zero buildMask means no
 * in-frustum registered-rigged candidate reached skBuildHead in that build.
 * Render-thread only; returns the number of records written. */
RENDERER_API uint32_t engine_visual_r9_snapshot_avatar_diag(
    const uint32_t* avatarLids, uint32_t count,
    uint32_t* outWords, uint32_t wordsPerRecord);

/* A2 Stage-b PRODUCTION submit (OPENGIRL_EOD_SKINSUBMIT, default-OFF). The
 * submit-twin of engine_build_skinned_draws: assembles the SDCs from the SAME
 * registered inputs into a persistent buffer + parallel hover-hash array and
 * submits them through Renderer_SubmitSkinnedDrawsWithHashes (picking survives).
 * Does NOT touch the oracle records. Returns the SDC count. */
RENDERER_API uint32_t engine_build_skinned_draws_submit(void);

/* The 141-byte readback record (pack(1)). MUST match the Haskell SkinDrawA2Rec
 * Storable stride. */
RENDERER_API uint32_t engine_skinbuild_a2_sizeof_rec(void);
RENDERER_API uint32_t engine_skinbuild_a2_count(void);
/* Read up to maxOut records; returns the TRUE count (caller treats true>maxOut
 * as a cap-hit -> oracle SKIP, never a silent truncation). The out type is the
 * opaque-to-Haskell SkinDrawA2Rec (declared in draw_builder.cpp). */
RENDERER_API uint32_t engine_skinbuild_a2_get(void* out, uint32_t maxOut);

/* ---- [AMCENSUS] auto-alpha-mask eligible-fraction census (war-table GPU lever 2) ----
 * INSTRUMENT ONLY — changes no routing, no material, no pipeline. Default-ON telemetry on
 * the same mod-120 cadence as [MATMINT]/[MATSTALE]. Caller contract, once per frame, on
 * the render/engine thread, against the COMMITTED transparent draw lists:
 *
 *   if (engine_amcensus_sample_due()) {
 *       for (d : committedTransparent())        engine_amcensus_note(d.material, d.indexCount, 0);
 *       for (d : committedSkinnedTransparent()) engine_amcensus_note(d.material, d.indexCount, 1);
 *       engine_amcensus_flush(committedOpaque().size() + committedSkinnedOpaque().size());
 *   }
 *
 * sample_due() self-throttles (every 8th frame) and is idempotent within a frame, so a
 * double-invoked caller cannot double-count. See the [AMCENSUS] block in draw_builder.cpp
 * for the bucket definitions and the handle-reuse caveat. */
RENDERER_API uint32_t engine_amcensus_sample_due(void);
RENDERER_API void     engine_amcensus_note(uint64_t material, uint32_t indexCount,
                                           uint32_t skinned);
RENDERER_API void     engine_amcensus_flush(uint64_t opaqueDraws);

/* ---- Struct size verification ---- */
RENDERER_API uint32_t engine_sizeof_mesh_lod(void);
RENDERER_API uint32_t engine_sizeof_mesh_entry(void);
RENDERER_API uint32_t engine_sizeof_frame_params(void);

#ifdef __cplusplus
}
#endif

#endif /* DRAW_BUILDER_H */
