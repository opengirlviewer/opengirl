/* scene_object_manager.h — C++ scene graph for Haskell FFI.
 *
 * Flat POD structs mirroring Haskell SceneObject (src/Viewer/SceneTypes.hs).
 * All data owned by C++ unordered_map — zero GC pressure on Haskell heap.
 *
 * Thread safety: std::shared_mutex (readers=render thread, writer=UDP thread).
 */
#ifndef SCENE_OBJECT_MANAGER_H
#define SCENE_OBJECT_MANAGER_H

#ifdef __cplusplus
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <cstdint>
#include <cstring>
#include <cstdlib>   /* getenv: scene_animesh_draw_enabled */
using std::uint8_t;
using std::uint16_t;
using std::uint32_t;
using std::uint64_t;
using std::int8_t;
#else
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

#ifdef _WIN32
#  ifdef RENDERER_DLL_EXPORT
#    define SCENE_API __declspec(dllexport)
#  else
#    define SCENE_API __declspec(dllimport)
#  endif
#else
#  define SCENE_API __attribute__((visibility("default")))
#endif

#define SCENE_MAX_FACES    16
#define SCENE_MAX_TEX_IDS  45   /* covers all SL baked-texture TE indices (up to 44) */

/* ---- Sub-structs (packed, no implicit padding) ---- */

#pragma pack(push, 1)

/* Per-face texture entry: mirrors LLTextureEntry in TextureEntry.hs (74 bytes) */
typedef struct {
    uint8_t  teID[16];        /* LLUUID — texture asset */
    float    colorR;
    float    colorG;
    float    colorB;
    float    colorA;
    float    scaleS;
    float    scaleT;
    float    offsetS;
    float    offsetT;
    float    rotation;
    uint8_t  bump;            /* packed: bump(0-4) | fullbright(5) | shiny(6-7) */
    uint8_t  mediaFlags;      /* packed: media(0) | texgen(1-2) */
    float    glow;
    uint8_t  materialID[16];  /* RenderMaterialID LLUUID */
} CTextureEntry;

/* Volume parameters: mirrors VolumeParams in SceneTypes.hs (23 bytes) */
typedef struct {
    uint8_t  pathCurve;
    uint8_t  profileCurve;
    uint16_t pathBegin;
    uint16_t pathEnd;
    uint8_t  pathScaleX;
    uint8_t  pathScaleY;
    int8_t   pathShearX;
    int8_t   pathShearY;
    int8_t   pathTwist;
    int8_t   pathTwistBegin;
    int8_t   pathRadiusOffset;
    int8_t   pathTaperX;
    int8_t   pathTaperY;
    uint8_t  pathRevolutions;
    int8_t   pathSkew;
    uint16_t profileBegin;
    uint16_t profileEnd;
    uint16_t profileHollow;
} CVolumeParams;

/* Complete scene object: mirrors SceneObject in SceneTypes.hs */
typedef struct {
    /* Identity */
    uint32_t localId;
    uint8_t  fullId[16];
    uint8_t  pcode;           /* 9=prim, 47=avatar */
    uint8_t  material;
    uint8_t  clickAction;
    uint8_t  state;           /* attachment state */
    uint32_t parentId;        /* 0 = root object */
    uint32_t updateFlags;

    /* Geometry (17 floats) */
    float    posX, posY, posZ;
    float    rotX, rotY, rotZ, rotW;
    float    scaleX, scaleY, scaleZ;
    float    velX, velY, velZ;
    float    angVelX, angVelY, angVelZ;

    /* Volume params */
    CVolumeParams volume;

    /* Texture IDs: texIdCount UUIDs (up to 45 for avatar baked regions) */
    uint8_t  faceCount;      /* geometric face count — for faceData/renderMat/gltf (max 16) */
    uint8_t  texIdCount;     /* texture ID count — for textureIDs (max 45) */
    uint8_t  textureIDs[SCENE_MAX_TEX_IDS][16];

    /* Per-face texture/material data (capped at SCENE_MAX_FACES) */
    CTextureEntry faceData[SCENE_MAX_FACES];

    /* Mesh / sculpt */
    uint8_t  hasMeshID;       /* 0=no mesh, 1=has mesh */
    uint8_t  meshID[16];
    uint8_t  isSculpt;
    uint8_t  hasSculptID;
    uint8_t  sculptID[16];
    uint8_t  sculptType;

    /* Render materials: face index -> UUID (sparse, up to 16) */
    uint8_t  renderMaterialCount;
    uint8_t  renderMaterialFaces[SCENE_MAX_FACES];
    uint8_t  renderMaterialUUIDs[SCENE_MAX_FACES][16];

    /* GLTF overrides: face index -> UUID (sparse, up to 16) */
    uint8_t  gltfOverrideCount;
    uint8_t  gltfOverrideFaces[SCENE_MAX_FACES];
    uint8_t  gltfOverrideUUIDs[SCENE_MAX_FACES][16];

    /* Sound */
    uint8_t  hasSoundUUID;
    uint8_t  soundUUID[16];
    float    soundGain;
    uint8_t  soundFlags;
    float    soundRadius;
} CSceneObject;

/* Authoritative store-resident orphan sample.  Unlike scene_get_nearby_objects,
 * this is populated by walking the complete _objects store, so a child hidden
 * behind its absent parent is observable.  Packed layout: 43 bytes. */
typedef struct {
    uint32_t childId;
    uint32_t missingParentId;
    uint8_t  fullId[16];
    uint8_t  pcode;
    uint8_t  state;
    uint8_t  hasMeshID;
    uint8_t  meshID[16];
} CSceneOrphan;

/* Mission 44a arrival-admission snapshot.  The scene store, not the camera
 * query, owns these counters.  `coveredParts` is the union of authoritative
 * material-ready replacements and still-live shelter records. */
typedef struct {
    uint32_t arrival;
    uint32_t rootLid;
    uint32_t expectedParts;
    uint32_t admittedParts;
    uint32_t shelteredParts;
    uint32_t coveredParts;
    uint32_t partialWindowMs;
    uint32_t beardState;       /* 0=system/raw, 1=suppressed, 2=fail-open */
    uint32_t enabled;          /* 0 only for OPENGIRL_PART_SHELTER=0 NEGCTL */
    uint32_t active;
} CPartAdmissionCensus;

/* SLIM two-tier snapshot (P3-reduce, 2026-07-06). The ~140 B resident tier bulk-copied
 * on the per-frame nearby refill in place of the 2633 B CSceneObject — the fat payload
 * (faceData/textureIDs/renderMaterial/gltfOverride/sound = 92.9% of the struct) is
 * fetched lazily per survivor at the documented consume point instead. Field names are
 * IDENTICAL to CSceneObject so the transform / avatarLID parent-walk helpers template
 * over both tiers with a single body (no drift). Every field carries the consumer that
 * requires it (design consumer matrix, red-team required change #2 — audited & oracle-
 * verified by [SNAPSLIM-ORACLE] field-by-field vs the full struct under one lock):
 *   C2 = engine_query_frustum_membership   (every frame, reads ZERO fat)
 *   C3 = engine_build_skinned_draws_own     (every frame; fat hydrated per rigged survivor)
 *   C1 = engine_build_nonrigged_draws (RESYNC): batch-hydrates the full struct from
 *        slim.localId, so it reads only localId from the slim tier; the remaining slim
 *        fields are retained to match the design (a future C1 slim-direct-read + reorder
 *        needs no tier change). "C1-slim" below marks those design-complete fields.
 * (Still inside the file-level pack(push,1) above, so SlimObj is packed like CSceneObject —
 * the projectSlim field copies + [SNAPSLIM-ORACLE] memcmp rely on no implicit padding.) */
typedef struct {
    /* Identity */
    uint32_t localId;         /* C1 batch-hydrate key; idx map key; always-visible test (C2/C3) */
    uint8_t  fullId[16];      /* C1-slim: uuidToMeshHashCpp hoverHash (design-complete) */
    uint8_t  pcode;           /* C2/C3 avatar-skip; C3 rigged filter; parent-walk avatar test */
    uint8_t  state;           /* resolveWorldTransform HUD/attachment gate (C2, C3) */
    uint32_t parentId;        /* parent-walk root + attachment test (C2, C3) */

    /* Geometry (13 floats — the cull inputs) */
    float    posX, posY, posZ;             /* transform resolve (C2, C3) */
    float    rotX, rotY, rotZ, rotW;       /* transform resolve (C2, C3) */
    float    scaleX, scaleY, scaleZ;       /* half-extent / world-radius (C2, C3) */
    float    angVelX, angVelY, angVelZ;    /* C1-slim: applyAngVel extrapolation (design-complete) */

    /* Volume params */
    CVolumeParams volume;     /* C1-slim: selectMeshType prim-fallback geometry (design-complete) */

    /* Face/tex counts (the fat-fallback pre-check gate — C1-slim, design-complete) */
    uint8_t  faceCount;
    uint8_t  texIdCount;

    /* Mesh / sculpt */
    uint8_t  hasMeshID;       /* C1 mesh lookup; C3 rigged filter + skBuildHead meshKey */
    uint8_t  meshID[16];      /* C1 mesh registry key; C3 rigged filter + skBuildHead meshKey */
    uint8_t  isSculpt;        /* C1-slim: sculpt draw path (design-complete) */
    uint8_t  hasSculptID;     /* C1-slim: sculpt draw path (design-complete) */
    uint8_t  sculptID[16];    /* C1-slim: sculpt draw path (design-complete) */
    uint8_t  sculptType;      /* C1-slim: sculpt draw path (design-complete) */
} SlimObj;

#pragma pack(pop)

/* ANIMESH (lane D, 2026-09-24, the crumpled avatar a8293cea): a linkset whose ROOT carries the
 * EXTENDED_MESH ExtraParam (0x70) with the animated-mesh flag (bit 0x1) deforms its OWN skeleton.
 * Worn as an attachment it must never be skinned to, or override the joints of, the avatar that
 * wears it. The Haskell parser (UdpCircuit.hs extraParamsAnimesh) records the flag as this bit of
 * sculptType on NON-sculpt objects; every sculptType consumer is isSculpt-gated, so the bit is
 * inert everywhere except the avatar-parent walks, which treat a marked attachment root as
 * "no avatar parent" (= how an unattached animesh is already handled). */
#define SCENE_ANIMESH_SCULPT_BIT 0x80u
static inline int scene_animesh_marked(uint8_t isSculpt, uint8_t sculptType) {
    return !isSculpt && (sculptType & SCENE_ANIMESH_SCULPT_BIT) != 0u;
}

/* CLASS HIDE (lane-PET 11-04, Envy ruling 3(b)): the parser sets this bit on a MARKED object iff it is
 * attached (parentId != 0) on attach point 40, 1 or 9 (40 = the class AS MEASURED on the B3 legs; 1 + 9 added
 * by PETS PLACEMENT, lane-PET-B 11-05, with scene_resolve.cpp attachBaseCompose). Only such a root
 * owns its skeleton; every other marked root takes the OPENGIRL_ANIMESH_DRAW=0 path per object (the
 * 09-24 hide). Twin of Viewer.Animesh.sculptTypeDrawsOwn. Inert elsewhere for the reason the mark is. */
#define SCENE_ANIMESH_DRAW_BIT 0x40u
static inline int scene_animesh_owner_draw(uint8_t isSculpt, uint8_t sculptType) {
    return scene_animesh_marked(isSculpt, sculptType) && (sculptType & SCENE_ANIMESH_DRAW_BIT) != 0u;
}

/* SKELETON OWNER (lane-PET H1, 2026-11-04): with this ON (default) the avatar-parent walks answer
 * the animesh linkset ROOT for every part of a pet (worn: the marked hop just below the avatar;
 * unattached: the marked parentId-0 root), so the pet skins to its OWN skeleton keyed by the root
 * lid. Opt-out OPENGIRL_ANIMESH_DRAW=0 = the 09-24 hide (objLID / no owner). Twin of
 * Viewer.Animesh.animeshDrawEnabled; env read once per TU (benign race: same value). */
static inline int scene_animesh_draw_enabled(void) {
    static int v = -1;
    if (v < 0) {
        const char* e = og_getenv("OPENGIRL_ANIMESH_DRAW");
        v = (e && (strcmp(e, "0") == 0 || strcmp(e, "false") == 0)) ? 0 : 1;
    }
    return v;
}

/* S2 (off-heap arc, 2026-07-16): batch avatar-root parent walk result.
 * status: 0 = input lid not in the store (arrival-window classification —
 *             distinguishable from an authoritative negative),
 *         1 = no avatar ancestor (Haskell findAvatarParent Nothing: root
 *             reached / chain break / depth cap),
 *         2 = found — root fields filled from the FIRST pcode==47 ancestor
 *             (seated avatars have parentId!=0 and are still a stop; this is
 *             NOT the scene_get_avatars root filter).
 * pos/rot are the root's RAW server fields — renderZ offsetting and the
 * self-avatar predicted-pose substitution stay Haskell-side by design. */
#pragma pack(push,1)
typedef struct {
    uint8_t  status;
    uint32_t rootLid;
    uint8_t  rootFullId[16];
    float    posX, posY, posZ;
    float    rotX, rotY, rotZ, rotW;
} CAvatarRoot;   /* 49 B packed */
#pragma pack(pop)

/* ---- Size verification ---- */
SCENE_API uint32_t scene_sizeof_object(void);
SCENE_API uint32_t scene_sizeof_texture_entry(void);
SCENE_API uint32_t scene_sizeof_volume_params(void);
SCENE_API uint32_t scene_sizeof_avatar_root(void);

/* ---- Write operations (called from Haskell UDP thread) ---- */
SCENE_API void     scene_insert(const CSceneObject* obj);
/* Atomic continuity restore: preserve wire rows and resolve parents by UUID.
 * Missing parents queue until arrival. World fallback copies coexist until
 * graph admission; existing HUD rows keep authoritative face state. Returns
 * a NEW synthetic LocalID, or zero for an existing/queued copy. Both producers
 * share native shelter provenance; later wire ID reuse relocates the copy. */
SCENE_API uint32_t scene_restore_cached_attachment(const CSceneObject* obj,
                       const uint8_t parentUuid[16]);
/* Deferred explicit expiry is scoped to a scene epoch and UUID, never a
 * recyclable LocalID. Removes continuity descendants, never live wire rows. */
SCENE_API uint64_t scene_cached_attachment_epoch(void);
SCENE_API uint32_t scene_expire_cached_attachment(const uint8_t uuid[16], uint64_t epoch);
SCENE_API void     scene_remove(uint32_t localId);
SCENE_API void     scene_remove_batch(const uint32_t* ids, uint32_t count);
SCENE_API void     scene_update_terse(uint32_t localId,
                       float px, float py, float pz,
                       float vx, float vy, float vz,
                       float rx, float ry, float rz, float rw,
                       float avx, float avy, float avz);
SCENE_API void     scene_update_sound(const uint8_t fullId[16],
                       const uint8_t* soundUUID,
                       float gain, uint8_t flags, float radius);
SCENE_API void     scene_update_sound_gain(const uint8_t fullId[16],
                       float gain);
SCENE_API void     scene_update_gltf_override(uint32_t localId,
                       uint8_t faceIndex, const uint8_t uuid[16]);
/* [OVR-BC] (lane-HP 11-08, Envy ruling BC_CARRY): the per-face glTF override's base colour
 * factor (bc, linear RGBA), alpha mode (am, 0=OPAQUE 1=BLEND 2=MASK), alpha cutoff (ac) and
 * double-sided flag (ds). mask names the fields the override carries; mask 0 clears the
 * face (back to the material asset's values). Stored beside the object, keyed by localId
 * and checked against the object's fullId on read, so a reused localId never inherits. */
#define SCENE_OVR_BC 0x01u
#define SCENE_OVR_AM 0x02u
#define SCENE_OVR_AC 0x04u
#define SCENE_OVR_DS 0x08u
/* [OVR-MRE] (Envy ruling BCCARRY_B2B4): metallic (mf), roughness (rf), emissive RGB (ec). */
#define SCENE_OVR_MF 0x10u
#define SCENE_OVR_RF 0x20u
#define SCENE_OVR_EC 0x40u
typedef struct {
    uint8_t mask;
    uint8_t alphaMode;
    uint8_t doubleSided;
    uint8_t pad;
    float   baseColor[4];
    float   alphaCutoff;
    float   metallic;
    float   roughness;
    float   emissive[3];
} COvrFactors;
SCENE_API void     scene_update_gltf_override_factors(uint32_t localId,
                       uint8_t faceIndex, uint8_t mask,
                       float r, float g, float b, float a,
                       uint8_t alphaMode, float alphaCutoff, uint8_t doubleSided,
                       float metallic, float roughness, float er, float eg, float eb);
/* Render side: 1 + *out when (localId, face) carries override factors for this fullId. */
SCENE_API int      scene_get_gltf_override_factors(uint32_t localId,
                       const uint8_t fullId[16], uint8_t faceIndex, COvrFactors* out);
SCENE_API void     scene_clear(void);
SCENE_API uint32_t scene_find_by_uuid(const uint8_t fullId[16]);
SCENE_API void     scene_update_texture_ids(const uint8_t fullId[16],
                       const uint8_t* texIds, uint8_t count);
SCENE_API void     scene_update_face_data(const uint8_t fullId[16],
                       const CTextureEntry* faces, uint8_t count);

/* ---- Read operations (called from Haskell render thread) ---- */
/* [FRUSTQ]-decomposition probe: read-and-reset the getNearbyObjects timing split
 * (shared-lock wait / root-scan / child-traversal / copy). Any out-param may be
 * NULL. Window semantics owned by the caller (the [FRUSTQ] print). */
SCENE_API void scene_get_nearby_perf(double* lockWaitTotMs, double* lockWaitMaxMs,
                                     double* p1TotMs, double* p2TotMs, double* p3TotMs,
                                     double* bodyMaxMs, uint32_t* calls);
SCENE_API uint64_t scene_get_generation(void);
SCENE_API uint64_t scene_get_transform_generation(void);
/* lane-HPFEED [FOLLOWGATHER] G1-global (2026-11-28), append-only export. Both gens read under ONE shared_lock on
 * the store mutex, so no writer is inside its region (writers write, then bump, in the same unique-lock region:
 * a lock-free read can see the old pair after the write). Census site SCENE_LOCK_SITE_FOLLOWGENS. Takes NO other
 * lock; the caller holds none (scene_attach_live_batch, just before its gather's first fetch). C++ only (no
 * Haskell foreign import). Null outputs are skipped. */
SCENE_API void scene_get_gens_locked(uint64_t* outGen, uint64_t* outTransformGen);
/* Structural generation: bumps ONLY on existence (new-lid insert / remove / clear) and
 * parenting/link changes. Content-only mutations (updateTextureIds / updateFaceData /
 * updateSound) bump scene_get_generation() but NOT this counter. Lets the per-frame
 * nearby-snapshot reuse across content updates for callers that do NOT read texture/face
 * data from the snapshot (frameNearbyEnsure).
 *
 * V4 (2026-07-04): a same-lid REPLACE (a full ObjectUpdate re-arriving for an EXISTING
 * localId — routine appearance/animation updates) bumps this counter ONLY when a
 * structural field changed (parentId / state / pcode — the fields that gate the
 * avatar/child/nearby set-membership predicates). A quiet replace (position/scale/rot/
 * texture/material only) no longer churns structGen.
 *
 * OPENGIRL_SNAP_REPLACE_STRUCT is a 3-way lever (see snapReplaceStructMode() in the .cpp):
 *   unset / "surg" / "2" -> SURGICAL (DEFAULT): v4 classification (structGen stays topology-
 *                           clean) + the draw_builder snapshot content-refresh route keeps
 *                           record-freshness consumers current within <=K frames.
 *   "1"                  -> V3 ALWAYS-struct (safe fallback: every replace bumps structGen).
 *   "0"                  -> LEGACY_V4 (raw v4, no refresh route — freeze/perf bisect lever). */
SCENE_API uint64_t scene_get_struct_generation(void);

/* 3-way OPENGIRL_SNAP_REPLACE_STRUCT mode, read once at first call (see the enum above the
 * struct-gen doc). draw_builder gates the snapshot content-refresh route on ==1 (SURGICAL).
 *   0 = V3_ALWAYS, 1 = SURGICAL (default), 2 = LEGACY_V4. */
SCENE_API uint32_t scene_get_snap_replace_mode(void);

/* V4 structGen churn-source attribution. Cumulative-since-start counters; the caller
 * (draw_builder [FRAMESNAP]) computes per-window deltas. Invariant over any window:
 *   d(sgInsertNew)+d(sgReplaceReparent)+d(sgRemove)+d(sgClear) == d(scene_get_struct_generation)
 * sgReplaceQuiet counts same-lid replaces that v4 no longer bumps (the savings — a
 * NON-bump). Any out-param may be NULL. */
SCENE_API void scene_get_struct_gen_counters(uint64_t* sgInsertNew,
                       uint64_t* sgReplaceReparent, uint64_t* sgReplaceQuiet,
                       uint64_t* sgRemove, uint64_t* sgClear);

/* Stage D (2026-07-10) gltf-override journal-bump PROBE. Cumulative-since-start count
 * of updateGLTFOverride content-only _generation bumps; the [FRAMESNAP] window computes
 * a per-window delta to prove the closed gltfOverride journal fires at a live venue. */
SCENE_API uint64_t scene_get_gltf_bump_count(void);
SCENE_API uint32_t scene_get_count(void);

/* Count objects resident in the authoritative store whose non-zero immediate
 * parent is absent from that same store.  Returns the total even when outBuf is
 * NULL/maxOut==0; writes up to maxOut identity samples when a buffer is supplied.
 * This is intentionally a read-only census: it does not repair or request. */
SCENE_API uint32_t scene_get_store_orphans(CSceneOrphan* outBuf, uint32_t maxOut);

/* Get nearby objects: PCode filter + distance + child traversal.
 * Returns count of objects written to outBuf (up to maxOut). */
SCENE_API uint32_t scene_get_nearby_objects(
                       float camX, float camY, float camZ,
                       float drawDist,
                       CSceneObject* outBuf, uint32_t maxOut);

/* Single object lookup. Returns 1 if found, 0 if not. */
SCENE_API uint8_t  scene_get_object(uint32_t localId, CSceneObject* out);

/* CAMERA-WALL ABI: naturally aligned, floats first, flags last. */
typedef struct {
    float probeRadius;      /* 0: sphere radius, metres */
    float minObstacle;      /* 4: size metric must be > this */
    float buffer;           /* 8: extra surface standoff, metres */
    int32_t sizeMetric;     /* 12: 0=min, 1=mid, 2=max, 3=diagonal */
    uint32_t ownAvatarLid;  /* 16: reserved=0; all avatar subtrees excluded */
    uint32_t flags;         /* 20: bit0=first occluder pull; off=endpoint collision only */
} CameraProbeParams;        /* 24 bytes */
typedef struct {
    float allowedDist;     /* 0: allowed sphere-centre travel along focus->ideal */
    float hitPointX, hitPointY, hitPointZ;    /* 4/8/12: centre at contact, ENGINE */
    float hitNormalX, hitNormalY, hitNormalZ; /* 16/20/24: ENGINE surface normal */
    uint32_t hitLocalId;    /* 28: zero when clear */
    uint8_t hit;            /* 32 */
    uint8_t originInside;   /* 33: focus inside UN-INFLATED solid OBB */
} CameraProbeResult;        /* 36 bytes, two tail padding bytes */
/* FREE: render-thread query over C++ POD, one shared scene lock, no Haskell forcing.
 * ENGINE positions in/out (store/composition use SL coordinates internally).
 * Returns 1 on success, 0 for invalid args. Only the nearest occluder is returned. */
SCENE_API uint8_t scene_camera_probe(const float focusEng[3], const float idealCamEng[3],
                                    const CameraProbeParams* p, CameraProbeResult* out);
/* Set from the SAME runtime Draw Distance setting before each probe. Separate
 * setter preserves the frozen 24-byte parameter layout. Render-thread caller. */
SCENE_API void scene_camera_probe_set_draw_distance(float metres);

/* Mission 44a / M30 closure truth API.  Resolve by (root UUID, expected current
 * LID), take one shared lock, and traverse the transitive parent index without
 * camera, distance, state, or singleton assumptions.  `authOnly` excludes
 * shelter synthetics while still traversing through them.  The return value and
 * *requiredOut are the true row count; at most cap rows are copied.  flags:
 * bit0 cycle/duplicate edge, bit1 dangling child-index edge, bit2 truncation. */
SCENE_API uint32_t scene_get_avatar_closure(const uint8_t rootUuid[16],
                       uint32_t expectedLid, uint8_t authOnly,
                       CSceneObject* out, uint32_t cap,
                       uint32_t* rootLidOut, uint32_t* directCountOut,
                       uint32_t* requiredOut, uint32_t* flagsOut,
                       uint64_t* generationOut);

/* Mission 44a fail-open arrival shelter.  refresh remembers the largest
 * authoritative SELF closure seen this session; arm pins it across the next
 * scene_clear.  A destination body insert publishes all shelter descendants in
 * the same scene-store generation. World render builders call *_admit only
 * after the real replacement is material-ready in their retained transaction.
 * HUDs bypass that renderer and hand off at authoritative scene insertion. */
SCENE_API uint32_t scene_part_shelter_refresh(const uint8_t rootUuid[16],
                       uint32_t expectedLid);
SCENE_API uint32_t scene_part_shelter_arm(const uint8_t rootUuid[16]);
/* Cheap transaction-level negative gate for retained feed builders.  A false
 * snapshot may conservatively defer a concurrently-opening handoff until the
 * next feed transaction; it must never reorder or weaken an active handoff. */
SCENE_API uint8_t scene_part_shelter_handoff_open(void);
/* Read-only provenance for interaction: retained local IDs are never wire IDs. */
SCENE_API uint8_t scene_part_shelter_is_synthetic(uint32_t lid);
SCENE_API uint32_t scene_part_shelter_lid_for_replacement(uint32_t realLid);
SCENE_API uint32_t scene_part_shelter_admit(uint32_t realLid);
/* Mission 44d post-classifier provenance. note records an authoritative
 * mesh-head object already classified for this avatar. has_mesh_head reports
 * whether that exact outfit evidence is still carried by the active arrival
 * shelter. Both calls are render-thread consumers; scene ownership remains
 * behind SceneObjectManager locking. */
SCENE_API void scene_part_shelter_note_mesh_head(uint32_t avatarLid,
                       uint32_t objectLid);
SCENE_API uint8_t scene_part_shelter_has_mesh_head(uint32_t avatarLid);
SCENE_API void scene_part_shelter_set_beard_state(uint32_t avatarLid,
                       uint32_t state);
SCENE_API uint8_t scene_part_shelter_census(CPartAdmissionCensus* out);
SCENE_API void scene_part_shelter_tick(void);

/* [SEATKEEP-CNT] the scene store's kept-lid ledger for removeBatch's seated-avatar keep
 * (OPENGIRL_SEAT_KEEP, default on). resolved = full + terse + kill + replace; lidReuse,
 * goneOther and clearDropped leave the list without counting as resolved. unresolved = kept
 * lids whose row is still present. Same numbers as the [SEATKEEP-CNT] stdout rows. */
typedef struct {
    uint64_t kept;
    uint64_t full;          /* own full update, same UUID */
    uint64_t terse;         /* own terse update */
    uint64_t kill;          /* own kill: remove / removeBatch naming the lid */
    uint64_t replace;       /* the same UUID arrived under a new lid */
    uint64_t lidReuse;      /* a full update on the lid carrying a different UUID */
    uint64_t goneOther;     /* row erased by a path outside the ledger */
    uint64_t clearDropped;  /* still kept at a scene_clear */
    uint32_t unresolved;
    uint32_t enabled;       /* 0 only for OPENGIRL_SEAT_KEEP=0 */
} CSeatKeepCensus;
SCENE_API void scene_seat_keep_census(CSeatKeepCensus* out);

/* Batch object lookup. Returns count of objects actually found. */
SCENE_API uint32_t scene_get_objects_batch(const uint32_t* ids, uint32_t count,
                       CSceneObject* outBuf, uint32_t maxOut);

/* FP-RELOCATE rung 1 (2026-09-08; substrate first proven on fpfold-cpp-2026-09-07, where
 * it measured fpFoldCppDrift == 0 against the Haskell objectsRaw fold): lean per-lid
 * mesh-id fold for the eviction in-frustum residency set (frustumProtect / "fp").
 * INDEX-ALIGNED (like scene_hydrate_batch_aligned, NOT compacted like
 * scene_get_objects_batch): outHasMesh[i] / outMesh[i*16] correspond to lids[i]. Copies
 * ONLY hasMeshID + the 16-byte meshID per lid (17 B/lid) under ONE shared_lock, instead
 * of the ~2.6 KB CSceneObject scene_get_objects_batch copies. outHasMesh[i]=1 and
 * outMesh[i*16..+16) set iff lid found AND has a mesh; else outHasMesh[i]=0
 * (absent-from-store == no-mesh, matching the Haskell objectsRaw fold's Map.lookup-miss
 * => Nothing). outMesh must have room for count*16 bytes. Returns the number of lids
 * found in the store (census only; callers must not use it as a length).
 * Census site: SCENE_LOCK_SITE_EVICTSTAGE. Pure reads; takes NO other lock; the caller
 * is the render thread. No job_parallel_for is issued under this lock (THE RAIL,
 * scene_object_manager.h:665-673). */
SCENE_API uint32_t scene_fold_mesh_ids(const uint32_t* lids, uint32_t count,
                       uint8_t* outHasMesh, uint8_t* outMesh);

/* E-2 FRUSTSETS (lane-HP 2026-10-30): the ONE fold per frustum drain. Same walk and lock as
 * scene_fold_mesh_ids, plus what the LOD reconcile's query rows carried (they came from a
 * SlimObj batch over the same lids): outFound[i]=1 iff lid i is in the store, outHasMesh[i] =
 * its hasMeshID, outMesh[i*16..+16) = its meshID bytes copied RAW whether or not hasMeshID
 * (the slim projection copies them raw too). Absent lids: found 0, has 0, mesh zeroed.
 * Census site SCENE_LOCK_SITE_EVICTSTAGE; render thread; no other lock; no job_parallel_for. */
SCENE_API uint32_t scene_fold_mesh_rows(const uint32_t* lids, uint32_t count,
                       uint8_t* outFound, uint8_t* outHasMesh, uint8_t* outMesh);

/* [M1-PF lane M 10-03] PROMOTE RANK for the mesh_cache tier drain (re-entry pop-in fix). For each of n
 * mesh uuids (16 B each), find the NEAREST owning object's top root (the parent chain up to
 * parentId==0) and return its squared distance to camSl. camSl is in SL region coords, the store's frame:
 * engine(-y,z,-x) -> SL(-z,-x,y). The group is the first pcode==47 ancestor on that chain
 * (outIsAvatar=1), else the top-root LID. No owner, a broken chain or the depth cap give
 * outDistSq=+inf, outGroup=0, outIsAvatar=0. Outputs are index-aligned with the query; returns the
 * number of uuids ranked. ONE full _objects walk under ONE shared_lock (the cameraProbeLocked pattern),
 * reads only, takes NO other lock; the caller holds none. Census site: SCENE_LOCK_SITE_OTHER. */
SCENE_API uint32_t scene_mesh_owner_rank(const uint8_t* uuids16, uint32_t n, const float camSl[3],
                       uint32_t* outGroup, float* outDistSq, uint8_t* outIsAvatar);

/* ══ M1 (arc1e, 2026-08-10): SceneManager::_mutex acquisition census, PER SITE ══════════
 * SceneManager::_mutex had NO counter at all, while arc1d measured a single draw_builder
 * site (the PASS-B skFat fat-hydrate) taking >=2,500 shared_lock acquisitions per motion
 * frame -- inside feedSubmit, which is not where the board's "~2,900 locks/frame" row was
 * looking (that row counted g_live_mesh_mutex).
 *
 * UNCONDITIONAL (no env gate: both arms of every A/B pay the identical accumulator) and
 * CUMULATIVE since process start; readers take per-window deltas, and a summed-since-start
 * total is always available so a per-window zero is never mistaken for a verdict.
 *
 * ATTRIBUTION: each reader accessor bumps its own DEFAULT bucket unless the calling thread
 * has pushed an explicit site tag via scene_lock_site_set, in which case the tag wins. The
 * tag is thread_local, so a job-pool worker hydrating a chunk attributes to the same site
 * as the render thread that dispatched it (each worker sets the tag at chunk entry).
 *
 * NOT COUNTED: writer (unique_lock) paths. Writer pressure is already visible through
 * scene_get_nearby_perf's lockWait fields; this census is read-side traffic only. Do not
 * quote it as "every SceneManager::_mutex acquisition in the process".
 *
 * COST: one relaxed fetch_add per acquisition (~15-20 cycles). At the pre-H1 baseline of
 * ~3,000 acquisitions/build that is ~15 us/build of instrument tax landing INSIDE bMs --
 * i.e. it inflates the un-collapsed arm, so it can never manufacture a win for a rung that
 * removes acquisitions. The COUNT bars are exact; the ms bars carry this ~1% tax. */
enum SceneLockSite {
    SCENE_LOCK_SITE_OTHER       = 0,  /* untagged caller of an accessor with no default */
    SCENE_LOCK_SITE_C3_HYDRATE  = 1,  /* draw_builder PASS-B skFat fat-hydrate (H1's target) */
    SCENE_LOCK_SITE_C3_PREFETCH = 2,  /* draw_builder A6c-v per-avatar avObj prefetch */
    SCENE_LOCK_SITE_ORACLE      = 3,  /* sampled W2-union / stable-sublist oracle walks */
    SCENE_LOCK_SITE_GETOBJ      = 4,  /* getObject, untagged callers */
    SCENE_LOCK_SITE_BATCH       = 5,  /* getObjectsBatch, untagged callers */
    SCENE_LOCK_SITE_SLIMBATCH   = 6,  /* getObjectsSlimBatch */
    SCENE_LOCK_SITE_NEARBY      = 7,  /* getNearbyObjects / getNearbySlim (one hold, any size) */
    SCENE_LOCK_SITE_AVPARENTS   = 8,  /* getAvatarParents */
    /* FP-RELOCATE rung 1 (2026-09-08, _STAGE_RELOCATION_PLAN section 4.2): the relocated
     * eviction stage's OWN site. Deliberately NOT reusing SCENE_LOCK_SITE_BATCH — that
     * bucket already has other callers, and hiding the stage inside it is exactly how
     * section 6.3 (lock hold time vs the UDP writer) goes unmeasured.
     *   ONE site, TWO acquirers (rung 1 + rung 3, composed 2026-09-08): rung 1's
     * scene_fold_mesh_ids (in-frustum residency fold, `fp`) and rung 3's
     * scene_evict_stage_snapshot (the reconcile stage's serial SlimObj snapshot). Both are
     * the SAME logical stage, so they share the bucket deliberately — rung 3's own report
     * ("retain one SCENE_LOCK_SITE_EVICTSTAGE=9 enum when resolving the shared addition")
     * pre-registered this resolution. A future rung that needs them separated must add a
     * NEW id and bump COUNT, never re-point either of these at BATCH. */
    SCENE_LOCK_SITE_EVICTSTAGE  = 9,  /* in-frustum residency fold (fp) + stage snapshot */
    SCENE_LOCK_SITE_FOLLOWGENS  = 10, /* lane-HPFEED [FOLLOWGATHER]: scene_get_gens_locked (one per follow tick) */
    SCENE_LOCK_SITE_COUNT       = 11
};

/* Set the calling thread's site tag; returns the PREVIOUS value so callers save/restore.
 * Passing SCENE_LOCK_SITE_OTHER clears the tag (accessors fall back to their defaults). */
SCENE_API uint32_t scene_lock_site_set(uint32_t site);

/* Cumulative-since-process-start acquisitions per site into out[0..COUNT). Returns the
 * number of buckets written. Never resets -- windowing is the reader's job. */
SCENE_API uint32_t scene_lock_acq_counts(uint64_t* out, uint32_t maxOut);

/* ── H1 (arc1e): INDEX-ALIGNED batch fat hydrate ────────────────────────────────────────
 * scene_get_objects_batch COMPACTS: it skips not-found and returns a count, so out[i] does
 * NOT correspond to ids[i] once any id is missing. The PASS-B hydrate needs the opposite
 * contract -- snapHydrateFat zero-fills a departed lid and PRESERVES the index, because
 * every downstream consumer (skBuildSlot, skFinishSlot) indexes skFat[k] positionally
 * against skCands[k]. Dropping scene_get_objects_batch in naively would silently shift
 * every candidate after the first miss by one slot: wrong avatar, wrong mesh, no crash.
 *
 * This entry point is getObjectsBatch with that one semantic changed: out[i] is ALWAYS
 * written for i in [0,count) -- the live struct when found, else memset-0 with localId set
 * -- and found[i] (nullable) reports which. Alignment is therefore STRUCTURAL, not a
 * property of the data. Returns the number FOUND (for the census / oracle only; callers
 * must not use it as a length). */
SCENE_API uint32_t scene_hydrate_batch_aligned(const uint32_t* ids, uint32_t count,
                       CSceneObject* out, uint8_t* found);

/* SLIM two-tier (2026-07-06): nearby membership IDENTICAL to scene_get_nearby_objects
 * (SAME P1 root-scan + P2 child-BFS via the shared computeNearbySet — under-inclusion is
 * structurally impossible), but P3 projects the ~140 B SlimObj instead of the 2633 B
 * struct. Returns the count written to outSlim (up to maxOut).
 *   oracleFullBuf (nullable): when non-null (OPENGIRL_SNAPSLIM_ORACLE), it MUST be
 *   maxOut-sized; the SAME locked P3 pass writes the full CSceneObject per element into
 *   it so the caller can field-audit slim[i] against oracleFullBuf[i] with 1:1 element
 *   correspondence (membership equality is then guaranteed by construction). */
SCENE_API uint32_t scene_get_nearby_slim(
                       float camX, float camY, float camZ, float drawDist,
                       SlimObj* outSlim, uint32_t maxOut,
                       CSceneObject* oracleFullBuf);

/* Slim batch lookup — the SlimObj analogue of scene_get_objects_batch, for the T2
 * partial-refill in-place re-read under SLIM. Returns count actually found. */
SCENE_API uint32_t scene_get_objects_slim_batch(const uint32_t* ids, uint32_t count,
                       SlimObj* outSlim, uint32_t maxOut);

/* S2 (off-heap arc): batch avatar-root parent walk under ONE shared_lock —
 * point-consistent across all n walks (unlike the per-hop re-lock of the
 * draw_builder resolveAvatarLIDOwn precedent). Bit-exact mirror of Haskell
 * findAvatarParent (DrawLoop.hs:219-234): start at lids[i]'s parentId, walk
 * up ≤64 hops, stop at the FIRST pcode==47 ancestor; parentId==0 / missing
 * lid mid-chain / depth cap ⇒ status=1 (Nothing). Fills out[i] 1:1 with lids.
 * Returns _generation and (via transformGenOut, may be NULL) _transformGen
 * read under the same lock: callers gen-gate structure compares on
 * _generation equality and pos/rot compares additionally on _transformGen
 * (terse moves bump only the latter). */
SCENE_API uint64_t scene_avatar_parents(const uint32_t* lids, uint32_t n,
                       CAvatarRoot* out, uint64_t* transformGenOut);

/* S3 (off-heap arc): material-fingerprint + readiness-texsig accessors — fold
 * the SAME packed bytes the Haskell folds marshal, to the SAME Word64, so the
 * two fat-force sites (objectMaterialFingerprint / readiness texSig) collapse
 * to a batch read. Bit-exact mirrors (asserted by [S3-FP-ORACLE]):
 *   material_fp = DrawLoopParity.objectMaterialFingerprint — xor-multiply
 *     mixer (0x9E3779B97F4A7C15) over FNV-offset seed: gltfOverrides map,
 *     renderMaterials map (each ascending face key, last-wins duplicates =
 *     Map.fromList semantics), textureIDs list, then lodTier*0x100000001B3.
 *   texsig = XOR over textureIDs of (u64)(getCRC32 mirror) — order-free.
 * Both walk under ONE shared_lock; outFound[i]=0 marks lids absent from the
 * store (arrival classification, like CAvatarRoot.status=0). Returns
 * _generation read under the same lock for gen-gated compares. */
SCENE_API uint64_t scene_object_material_fps(const uint32_t* lids,
                       const uint64_t* lodTiers, uint32_t n,
                       uint64_t* outFps, uint8_t* outFound);
SCENE_API uint64_t scene_object_texsigs(const uint32_t* lids, uint32_t n,
                       uint64_t* outSigs, uint8_t* outFound);

/* S4 (off-heap arc): per-lid referenced-asset UUIDs under ONE shared_lock —
 * replaces the texOf folds that force soTextureIDs/soGLTFOverrides/
 * soRenderMaterials. TWO tagged flat 16B-UUID lists per lid:
 *   outTex = textureIDs ++ gltfOverride UUIDs (real textures; consumer
 *            null-filters + Set-dedups), maxTex = capacity in UUIDs,
 *            texCounts[i] = count for lids[i],
 *   outMat = renderMaterial UUIDs (consumer resolves→baseColor Haskell-side),
 *            maxMat capacity, matCounts[i] = count.
 * gltf + renderMat get last-wins face dedup (Map.fromList→Map.elems mirror).
 * *totalTex/*totalMat = totals needed (caller detects overflow if > max*).
 * lid absent => texCounts[i]=matCounts[i]=0xFFFF. Returns _generation. */
SCENE_API uint64_t scene_referenced_asset_uuids(const uint32_t* lids, uint32_t n,
                       uint8_t* outTex, uint32_t maxTex, uint16_t* texCounts,
                       uint8_t* outMat, uint32_t maxMat, uint16_t* matCounts,
                       uint32_t* totalTex, uint32_t* totalMat);

/* Boundary-A diagnostic: exact render-material UUID set for supplied visible
 * local IDs. Applies S4 last-wins face semantics, then global sort+dedup. */
/* RICH1: POD copy-out of legacy TE material references for supplied owners.
 * d2/radius are parent-resolved by the existing render-thread collect caller.
 * Each output row is 24 bytes: UUID[16], distanceSquared F32, radius F32.
 * Capacity n*SCENE_MAX_FACES is sufficient. No callbacks while scene is locked. */
/* Render-only incremental legacy references. Input Object=36B, OldRow=16B,
 * output Delta=28B; Work=10 uint64. Output lives until the next advance. Caller
 * must copy it before yielding; no worker or native scene writer accesses it. */
/* Render-owned CacheUpdate=52B. Reset precedes cache updates and the full new
 * snapshot; flag4 advance selects texture deltas. Candidates is bounded100. */
// RICH2: PIN_RENDER native scene journal pump; output is borrowed until next pump.
SCENE_API uint32_t scene_legacy_reference_native(float x,float y,float z,uint32_t depth,
    const void** output,uint64_t* work);
// Same locked snapshot as the old reader; legacyCounts identifies each texture-row suffix.
SCENE_API uint64_t scene_referenced_asset_uuids_legacy(const uint32_t* lids,uint32_t n,
    uint8_t* outTex,uint32_t maxTex,uint16_t* texCounts,
    uint8_t* outMat,uint32_t maxMat,uint16_t* matCounts,
    uint32_t* totalTex,uint32_t* totalMat,uint16_t* legacyCounts);
SCENE_API uint32_t scene_legacy_reference_cache(const void* updates,uint32_t n,uint32_t reset);
SCENE_API uint32_t scene_legacy_reference_candidates(uint8_t* out,uint32_t capacity);
SCENE_API uint32_t scene_legacy_reference_advance(const void* rows,uint32_t n,
    const uint32_t* removed,uint32_t nr,float x,float y,float z,uint32_t depth,
    const void* oracle,uint32_t no,uint32_t flags,const void** output,uint64_t* work);
SCENE_API uint32_t scene_legacy_material_refs(const uint32_t* lids, const float* d2,
    const float* radius, uint32_t n, uint8_t* outRows, uint32_t capacity);
SCENE_API void scene_set_legacy_texture_maps(const uint8_t id[16],
    const uint8_t normal[16], const uint8_t specular[16]);
SCENE_API void scene_remove_legacy_texture_maps(const uint8_t id[16]);

SCENE_API uint64_t scene_visible_material_uuids(const uint32_t* lids, uint32_t n,
                       uint8_t* outMat, uint32_t maxOut,
                       uint32_t* total, uint32_t* missing, uint64_t* setDigest);

/* [JOURNALFIX] (2026-08-02, LOWS WAR battle 5) READY OWNER FAN.
 * Resolve just-became-ready / verdict-flipped assets to the localIDs of the objects that
 * reference them, C-side under ONE shared_lock. Restores the pre-slim Haskell fold that the
 * S6 slim marshal (2026-07-17) severed by emptying soTextureIDs/soGLTFOverrides.
 * THREE key sets, because the builder's effective-UUID precedence reaches a face by three
 * routes and a stored-textureIDs match only covers one:
 *   texUuids  -> matched against textureIDs ++ gltfOverrideUUIDs
 *   meshUuids -> matched against meshID / sculptID  (face-data fallback substitution)
 *   matUuids  -> matched against renderMaterialUUIDs (renderMaterial baseColorTex)
 * The caller owns the tables that widen a texture into mesh/material keys and does that
 * inversion itself, so this store needs no precedence table and no callback. Any set may be
 * empty. Returns localIDs written (<= maxOut); *outTotal = true owner count (cap detect).
 * See SceneObjectManager::fanReadyOwners. */
SCENE_API uint32_t scene_fan_ready_owners(const uint8_t* texUuids, uint32_t nTex,
                       const uint8_t* meshUuids, uint32_t nMesh,
                       const uint8_t* matUuids, uint32_t nMat,
                       uint32_t* outLids, uint32_t maxOut, uint32_t* outTotal);
/* Bounded variant: outTotal > return value means overflow, not an exact census. */
SCENE_API uint32_t scene_fan_ready_owners_bounded(const uint8_t* texUuids, uint32_t nTex,
                       const uint8_t* meshUuids, uint32_t nMesh,
                       const uint8_t* matUuids, uint32_t nMat,
                       uint32_t* outLids, uint32_t maxOut, uint32_t* outTotal);

/* Scene-graph→C++ migration B1 (additive keystone — the one missing read API
 * for the TP-time TVar readers; nothing consumes these yet).
 *
 * scene_get_avatars: enumerate all ROOT avatars (pcode==47 AND parentId==0),
 * mirroring the Haskell snapshotAll avatar predicate
 * (AvatarAttachmentCache.hs:120-123 — soPCode==47 && soParentID==0).
 * Returns count of CSceneObjects written to outBuf (up to maxOut). */
SCENE_API uint32_t scene_get_avatars(CSceneObject* outBuf, uint32_t maxOut);

// PASS 3 read-only full-population census, including seated avatars. Captures
// avatar textures and attachment asset references under ONE scene read lock.
// No frustum/distance/classifier gate. Counts are REQUIRED sizes, not written.
struct CAvatarWaitPart {
    uint32_t avatarLid;
    uint8_t meshId[16];
    uint8_t texIdCount;
    uint8_t textureIDs[SCENE_MAX_TEX_IDS][16];
    /* ANIMESH (lane D re-gate 2026-10-04): 1 = this part sits under an attachment root the animesh fix hid
     * (SCENE_ANIMESH_SCULPT_BIT; never set under OPENGIRL_ANIMESH_OWN_SKELETON=0). The census excludes it from the
     * wearer's waiting set and counts it as excludedParts: the pet keeps its own skeleton and is not drawn. */
    uint8_t animeshHidden;
};
SCENE_API uint32_t scene_avatar_wait_snapshot(CSceneObject* avatars, uint32_t avatarCap,
    CAvatarWaitPart* parts, uint32_t partCap, uint32_t* avatarCount, uint32_t* partCount);
/* [MUDDY P v3 DROP] ONE avatar's rows of scene_avatar_wait_snapshot, read through the parent -> children index instead of
 * every object (the change-driven cloud-keep drop, avatar_wait.cpp). Returns 1 with the avatar row (avatarOut may be null)
 * when avatarLid is an avatar, else 0. *partCount is the REQUIRED count, as above; *errors = parts past the 64-hop limit. */
SCENE_API uint8_t scene_avatar_wait_parts_of(uint32_t avatarLid, CSceneObject* avatarOut, CAvatarWaitPart* parts,
    uint32_t partCap, uint32_t* partCount, uint32_t* errors);
/* [MUDDY P v4 GHOST] compacts lids[0..n) in place to the ones that are an avatar in the store NOW (order kept) and returns
 * how many; one shared lock for the batch (the same find + pcode test as scene_avatar_wait_parts_of). The cloud-keep read
 * (engine_avwait_budget_held_ids) filters with it, so a kept avatar that left the scene stops holding a cloud on the next
 * frame instead of at the next census. */
SCENE_API uint32_t scene_filter_present_avatars(uint32_t* lids, uint32_t n);
/* [MUDDY P v5 KILLFILTER] keep[i] = 1 iff lids[i] is an avatar in the store NOW whose fullId is uuids[16*i..16*i+15]
 * (uuid + lid: a lid reused by another avatar is 0); returns the count of 1s. One shared lock for the batch. The cloud
 * block's held filter (engine_cloud_held_filter, avatar_wait.cpp) reads it, so a killed avatar's stale row stops holding a
 * cloud on the next frame on EVERY cloud path. */
SCENE_API uint32_t scene_present_avatar_pairs(const uint8_t* uuids, const uint32_t* lids, uint32_t n, uint8_t* keep);
/* [MUDDY P v4 D1] per lid: is the avatar inside the nearby query's set for (cam, drawDist)? out[i] 1 in range, 0 beyond
 * draw distance, 2 chain broken (no root reaches it), 3 not an avatar now; dist[i] = |root - cam|, reach[i] = drawDist +
 * half the root's largest scale (-1 when no root). The verdict is the store's own up-walk + rootInRange (seated avatars by
 * their root). One shared lock for the batch. Print-only reader: avatar_wait.cpp's v4 witness. */
SCENE_API void scene_avatar_range_batch(const uint32_t* lids, uint32_t n, float camX, float camY, float camZ,
                                        float drawDist, uint8_t* out, float* dist, float* reach);

/* scene_get_children: BFS the attachment subtree rooted at parentLid.
 * CRITICAL — the child filter is (soParentID==parent) AND (state>0), matching
 * the Haskell shelterSelf root-attachment predicate
 * (SelfAvatarShelter.hs:68-70 — soParentID==bodyLID && soState>0). This is NOT
 * the getNearbyObjects child filter (which gates on pcode only); a state==0
 * object is INCLUDED by getNearbyObjects but EXCLUDED here, so they must not be
 * conflated or the B1 oracle diverges.
 * Returns count of CSceneObjects written to outBuf (up to maxOut). */
SCENE_API uint32_t scene_get_children(uint32_t parentLid,
                       CSceneObject* outBuf, uint32_t maxOut);

/* Get changes since a given generation.
 * Writes added/modified localIds to addedBuf, removed localIds to removedBuf.
 * Returns 1 for a COMPLETE delta, 0 if too old or either lane exceeds maxPerType
 * (caller must resync). A capacity refusal writes no IDs and returns zero counts.
 * nAdded/nRemoved receive the actual counts written; exactly-full may succeed. */
SCENE_API uint8_t  scene_get_changes_since(uint64_t sinceGen,
                       uint32_t* addedBuf, uint32_t* removedBuf,
                       uint32_t maxPerType,
                       uint32_t* nAdded, uint32_t* nRemoved);

/* R1 (scSnap) — seq-ordered journal-window drains (R1 diagnostics / R2 prerequisite;
 * no per-frame consumer yet). Ordinals are 1-based push counts; sinceOrd==0 == "seen
 * nothing". Returns: 1 = OK (window (sinceOrd, pushed] written oldest-first, contiguous
 * ascending seq, *nOut rows); 0 = REFUSED, cap below ring size (no advance); 2 = REFUSED,
 * epoch moved (a scene_clear intervened → full resync); 3 = REFUSED, overflow (ring
 * wrapped past the cursor → full resync). *pushedNow / *epochNow are set on every path
 * except the cap refusal, so the caller can re-baseline after any refusal. Output buffers
 * must hold >= the ring size (32768) elements. */
SCENE_API uint8_t  scene_journal_drain(uint64_t sinceOrd, uint64_t sinceEpoch,
                       uint32_t cap, uint64_t* outSeq, uint32_t* outLid,
                       uint8_t* outAction, uint32_t* nOut,
                       uint64_t* pushedNow, uint64_t* epochNow);

SCENE_API uint8_t  scene_xform_drain(uint64_t sinceOrd, uint64_t sinceEpoch,
                       uint32_t cap, uint64_t* outSeq, uint32_t* outLid,
                       uint32_t* nOut, uint64_t* pushedNow, uint64_t* epochNow);

/* ==========================================================================
 * R2 (scSnap, 2026-09-04) — THE PERSISTENT INCREMENTAL SNAPSHOT.
 *
 * scene_snapshot_advance replaces the per-frame wholesale scene_get_nearby_objects
 * query + Haskell Map rebuild with an engine-resident snapshot advanced by the
 * journal (R1 rings) and a topology mirror, publishing ONE canonical unique delta
 * per frame (lid-ascending rows + kinds, and a removed-lid list).
 *
 * Modes (meta.mode): 0 quiet (same closures) · 1 xform-only window · 2 κ (camera
 * moved ≥4 m or drawDist changed: membership recomputed over the mirror, two-lock
 * seam protocol) · 3 small content window (<200 unique lids, non-κ) · 4 replaceAll
 * (base case: whole store enumerated under ONE lock; Haskell rebuilds from empty;
 * meta.replaceAll=1) · 5 policy-only (hudFull set changed, no store read) · 6
 * DISABLED for this clear-epoch (a mode-4 capacity refusal fired; caller runs its
 * legacy path until the next scene_clear) · 7 = κ selected from the ≥200 branch
 * or a changed journal with empty membership (2'). Empty membership retains a
 * valid mirror/cursor base; camera movement alone never requests replaceAll.
 *
 * Return: 1 = meta filled (mode 6 included — the caller must run legacy for mode 6);
 * 0 = REFUSED (capacity, wrong thread, bad args): NOTHING is committed except
 * snap.valid := false, so the next successful call is a replaceAll and no delta is
 * ever applied across a C++/Haskell base divergence (design §3.8).
 *
 * Kinds (outKinds[i]): 1 arrived (lid ∉ M_old), 2 full (policy flip or non-transform
 * bytes differ — caller re-marshals), 3 xform (only pos/rot/vel/angvel bytes differ —
 * caller patches its cached record), 4 replaced (replaceAll frames only).
 *
 * Contract: ONE caller thread (pinned on first call; a different thread is REFUSED,
 * not aborted). hudFullLids = the caller's full-marshal policy set (ignored when
 * slimObjects==0). outRows must hold rowCap rows, outKinds rowCap bytes, outRemoved
 * removeCap lids. oracleRows (nullable): when non-null the A-S oracle runs this frame
 * and freezes truth rows Σ|M* (lid-ascending, meta.nOracle rows, meta.oracleFrame=1)
 * into it for the caller's tier-B compare. The scene shared_lock is NEVER held across
 * a job_parallel_for (P2/P3/P6 dispatch between the two κ locks).
 * Diagnostic OPENGIRL_SCSNAP_NEGCTL=1 flips one exported position byte on sampled
 * κ frames with an emitted finite position. A-S exportMismatch and tier-B fieldMismatch must
 * detect it; negctlInjected>0 is required (no-candidate samples prove nothing). */
#pragma pack(push, 1)
typedef struct {
    uint64_t gen, tgen, sgen, epoch, cContent, cXform;      /* committed tags after this frame */
    uint32_t mode, nRows, nArrived, nFull, nXform, nReplaced, nRemoved, nMembers, nPolicy, nOracle;
    float    anchorX, anchorY, anchorZ;                     /* committed anchor (cam) */
    uint32_t lock1Us, lock2Us, p2Us, p3Us, p6Us, totalUs, parallelMask; /* mask: b0 P2, b1 P3, b2 P6 dispatched */
    uint8_t  seamClass;    /* κ: 0 accept/none, 1 epoch, 2 overflow, 3 existence, 4 topology, 5 flip */
    uint8_t  replaceAll;   /* 1 ⇒ caller rebuilds its view from empty over nRows rows */
    uint8_t  oracleFrame;  /* 1 ⇒ oracleRows frozen (nOracle rows); 2 ⇒ sampled but cap too small */
    uint8_t  contention;   /* 1 ⇒ g_snapMu try_lock failed (counted) */
} CSceneSnapMeta;          /* 132 B packed */
#pragma pack(pop)

SCENE_API uint32_t scene_sizeof_snap_meta(void);

SCENE_API uint8_t scene_snapshot_advance(
                       float camX, float camY, float camZ, float drawDist,
                       uint8_t forceFull, uint8_t slimObjects,
                       const uint32_t* hudFullLids, uint32_t hudFullCount,
                       CSceneObject* outRows, uint8_t* outKinds, uint32_t rowCap,
                       uint32_t* outRemoved, uint32_t removeCap,
                       CSceneObject* oracleRows, uint32_t oracleCap,
                       CSceneSnapMeta* meta);

/* Cumulative-since-start counters (the caller windows them). Slot layout: */
enum SceneSnapCounter {
    SCSNAP_CALLS = 0,
    SCSNAP_MODE0, SCSNAP_MODE1, SCSNAP_MODE2, SCSNAP_MODE3, SCSNAP_MODE4, SCSNAP_MODE5,
    SCSNAP_MODE6, SCSNAP_MODE2P,                                   /* 1..8 */
    SCSNAP_REFUSALS, SCSNAP_REFUSAL_THREAD, SCSNAP_REFUSAL_CAP,
    SCSNAP_REFUSAL_MODE4CAP, SCSNAP_REFUSAL_ARGS, SCSNAP_DISABLED_FRAMES, /* 9..14 */
    SCSNAP_SEAM_MUTATIONS, SCSNAP_SEAM_ACCEPTS, SCSNAP_SEAM_REJECTS,
    SCSNAP_REJ_EPOCH, SCSNAP_REJ_OVERFLOW, SCSNAP_REJ_EXISTENCE,
    SCSNAP_REJ_TOPOLOGY, SCSNAP_REJ_FLIP,                          /* 15..22 */
    SCSNAP_KAPPA_MEMBER_MISMATCH, SCSNAP_SEAM_ACCEPT_DISAGREEMENT,
    SCSNAP_TRANSITION_MISMATCH,                                    /* 23..25  A-T */
    SCSNAP_MEMBER_MISMATCH, SCSNAP_ROW_MISMATCH, SCSNAP_COMMITTED_MISMATCH,
    SCSNAP_EXPORT_MISMATCH, SCSNAP_ORACLE_FRAMES,                  /* 26..30  A-S */
    SCSNAP_MODE4_CLOSURE_MISMATCH,                                 /* 31 */
    SCSNAP_XFORM_ABSENT, SCSNAP_ENTRANT_ABSENT, SCSNAP_TOUCHED_ABSENT, /* 32..34 */
    SCSNAP_CONTENTION, SCSNAP_CSR_REBUILDS, SCSNAP_EMITTED_ROWS, SCSNAP_REMOVED_ROWS, /* 35..38 */
    SCSNAP_PAR_ORACLE_FRAMES, SCSNAP_PAR_MISMATCH,                 /* 39..40  R3 serial-vs-parallel */
    SCSNAP_OVERFLOW_REPLACEALL, SCSNAP_EPOCH_REPLACEALL,           /* 41..42 */
    SCSNAP_NEGCTL_INJECTED, SCSNAP_NEGCTL_NO_CANDIDATE,           /* 43..44 diagnostic */
    SCSNAP_EMPTY_BASE_DELTAS,                                    /* 45 successful empty-base κ */
    SCSNAP_COUNT
};
SCENE_API uint32_t scene_snapshot_counters(uint64_t* out, uint32_t maxOut);

/* TEST ONLY: a hook invoked on κ frames between lock #1 release and lock #2
 * acquire, so a fixture can mutate the store inside the seam deterministically.
 * NULL (default) disables. Never set from production code. */
SCENE_API void scene_snapshot_set_seam_hook(void (*fn)(void));

/* ==========================================================================
 * L2-R2 (2026-08-06): the SDB worker's palPre + spinner lanes, engine-side
 * and SHARDED. Both lanes are the L2 shape — large input (16.5k / 8.8k
 * objects), tiny output (hundreds of LIDs) — and every fact they need
 * (pcode, parentId, fullId, angVel) is already resident in CSceneObject.
 * L2-R1 measured them as 5.78 ms and 4.65 ms of a 7.39 ms three-lane max()
 * barrier (owning it 95%/5% of settled bundles), so BOTH must move or the
 * other simply becomes the new max.
 *
 * THE RAIL (L2-R1 §3, absolute): the scene shared_lock is NEVER held across
 * job_parallel_for. The gate is process-wide and job_parallel_for is
 * explicitly non-reentrant (job_system.cpp), so a worker holding the read
 * lock while waiting on the gate closes a cycle with a queued writer and the
 * render thread's own dispatch. Shape here is therefore strictly:
 *     serial snapshot into POD under ONE shared_lock -> RELEASE -> shard the
 *     pure walk over the POD with NO lock held -> serial compact.
 * The snapshot is honest serial cost and is reported by the caller.
 *
 * KEYSET EQUIVALENCE (proven, not assumed — L2-R2 §0). The Haskell folds walk
 * the slim spine, whose keyset is EXACTLY the engine's nearby set: the
 * objectsRaw build applies no membership predicate beyond what
 * scene_get_nearby_objects returned (every returned slot is inserted into
 * both maps). And computeNearbySetLocked is ANCESTOR-CLOSED by construction
 * (P1 seeds only parentId==0 roots; P2 BFS adds a node only after its
 * parent), so for any in-set lid the entire parent chain is in-set.
 * Haskell's "parent absent from the spine => chain break" therefore CANNOT
 * fire for an in-set lid, and this walk over _objects follows an identical
 * chain. `nbLids` is passed in rather than recomputed so the walk is pinned
 * to the SAME bundle's keyset the Haskell reference used (a store-wide walk
 * would traverse far objects the spine never had).
 *
 * ---- HISTORY ENDS HERE. The `nbLids`/`nbAngNz`/`selfFullId` parameters this
 * block described were DELETED by L2-R3 (they were the transport that ate the
 * win). The live signature, its arguments and the correctness argument that
 * replaced "pin the universe to nbLids" are in the L2-R3 block below. R2's
 * angVel-provenance FIX survives in a stronger form: the engine no longer reads
 * store angVel at all. */

/* ==========================================================================
 * L2-R3 (2026-08-06) — KILL THE TRANSPORT. L2-R2 relocated both lanes
 * bit-identically and the barrier's max() fell 5.38 -> 2.44 ms exactly as
 * predicted, and the WALL WENT UP 1.04 ms, because the call cost 4.01 ms in
 * series of which parMs = 0.21 ms was compute. Transport was ~17x the compute
 * it enabled. R3 attacks transport ONLY; it adds no shards and moves no
 * compute (the compute is 0.21 ms — any rung that does not attack transport is
 * arguing with the measurement).
 *
 * Three changes, each aimed at a measured term:
 *
 * (1) PERSISTENT MIRROR, structGen-KEYED (kills snapMs = 1.80 ms).
 *     R2 re-snapshotted all ~19.5k store objects into POD on EVERY call. But
 *     everything that snapshot carries is, by the engine's own mutation-site
 *     classification, STRUCTURAL: parentId/pcode/existence bump _structGen at
 *     insert() (new lid), insert() (replace with changed parentId|state|pcode),
 *     remove(), removeBatch() and clear(). So a mirror tagged with the
 *     _structGen it was built at is EXACTLY valid while _structGen is
 *     unchanged. R2 measured genSkew = 3 per ~1200 calls at this venue, so the
 *     snapshot amortises to ~1/400 of calls.
 *     KEY, STATED: (row content) is keyed on _structGen; (mirror identity) on
 *     _structGen + a clear()-driven epoch. NOT on lid alone — but no per-lid
 *     content survives a structGen change, because a rebuild replaces the whole
 *     mirror. RECYCLED LIDS ARE SAFE BY CONSTRUCTION here: a lid can only be
 *     recycled through remove()+insert() (two structGen bumps) or a same-lid
 *     replace; a same-lid replace that changes parentId/state/pcode bumps
 *     _structGen, and one that does NOT change them leaves every field this
 *     mirror stores genuinely identical. fullId is deliberately NOT mirrored —
 *     it is the one field a quiet replace can change without a structGen bump,
 *     so mirroring it would be the stale-identity hole. See (3).
 *     Guarded by a 1-in-N full-shadow memcmp oracle (scene_worker_lanes_census)
 *     with a single-shot fault injection (OPENGIRL_L2R3_MIRNEG=1).
 *
 * (2) SPINNER LANE = MULTI-SOURCE BFS *DOWN* (kills 2 x 16.4k of marshal).
 *     R2 sent nbLids[16440] + nbAngNz[16440] every bundle and had every one of
 *     the 16.4k walk UP a <=64-hop chain. The Haskell predicate is
 *         keep(x) <=> x in nearbySet, pcode(x) != 47, fullId(x) != self,
 *                     and SOME ancestor a of x at hop k <= 63 (chain intact
 *                     through the spine) has angVel != 0
 *     which is exactly: x is a depth-<=63 descendant of an angVel-carrying
 *     node. So the caller now sends only the angVel-NONZERO lids (`rootLids`,
 *     ~800 measured, and already materialised Haskell-side as `angPatch`'s
 *     keyset — RIP-OUT #1's patched-map form), and the engine BFSes DOWN the
 *     mirror's own parentId TRANSPOSE. Multi-source BFS with one visited stamp
 *     yields MIN depth over all roots, which is exactly what the up-walk's
 *     "first angVel ancestor within 64 nodes" computes.
 *
 *     THE TRANSPOSE IS THE MIRROR'S OWN, NOT _childIndex. _childIndex tolerates
 *     stale entries by design (phase2Indexed re-validates every entry against
 *     _objects), and a mirror walk cannot re-validate without the lock. Building
 *     the transpose from the SAME parentId values the up-walk would have read
 *     makes down == up a graph identity rather than an argument about two
 *     indices agreeing.
 *
 *     WHY THE WALK STAYS INSIDE THE BUNDLE'S NEARBY SET (this is the whole
 *     correctness argument, and it replaces R2's "pin the universe to nbLids"):
 *     computeNearbySetLocked is P1 (roots: parentId==0, pcode in {9,47}, within
 *     drawDist) + P2 (phase2Indexed: BFS adding EVERY child with pcode in
 *     {9,47}, NO distance test, recursively). The nearby set is therefore
 *     DESCENDANT-CLOSED over the pcode-in-{9,47} child relation, not just
 *     ancestor-closed. Roots come from the bundle's own objAng keyset, so every
 *     node this BFS reaches under the same pcode filter is in the bundle's
 *     spine. Under the caller's _structGen gate the child relation has not
 *     changed since the bundle's snapshot, so "the bundle's set" and "the
 *     mirror's relation" describe one graph. The caller COUNTS any returned lid
 *     that is not in objAng (`outOfSpine`) — a nonzero count falsifies this
 *     paragraph rather than silently dropping rows.
 *
 * (3) SELF-EXCLUSION MOVED TO THE CALLER (fixes a provenance hazard R2 left).
 *     R2 computed isSelf engine-side by memcmp'ing every store row's fullId
 *     against selfFullId — 19.5k memcmps per call, AND the wrong provenance:
 *     the shipped Haskell predicate reads fullId from the BUNDLE'S spine, which
 *     is a snapshot, while the store is live and fullId is NOT structGen-gated.
 *     That is the same shape as the angVel hazard that shipped wrong in R2 leg
 *     1. The engine now excludes ONLY pcode==47 (structural, gated) and the
 *     caller drops self from the ~800-element OUTPUT using its own boxed
 *     records — exact provenance, ~800 compares, and fullId leaves the engine
 *     entirely.
 *
 * R2's angVel-provenance fix is PRESERVED AND STRENGTHENED: the engine never
 * reads store angVel at all now. The roots ARE the caller's verdicts.
 *
 * THE RAIL IS UNCHANGED AND NOW ALSO COVERS THE MIRROR REBUILD: the scene
 * shared_lock is taken once, the gate is tested and (only on skew) the mirror
 * rebuilt inside it, and the lock is RELEASED before any BFS, any dispatch and
 * any compact. job_parallel_for is never reached with a scene lock held.
 * The mirror's own mutex is taken only by scene_worker_lanes and never from
 * inside a job, so it closes no cycle with the job gate.
 *
 * Inputs:
 *   rootLids/nRoots  the caller's angVel-NONZERO lids (its own verdicts, read
 *                    from the same records the reference fold reads). May be 0.
 *   visLids/nVis     the visible subset, in `visible` order (palPre lane).
 * Outputs:
 *   outSpinLids/maxSpin/outSpinTotal
 *                    spinner LIDs ASCENDING, pcode==47 already excluded, SELF
 *                    NOT excluded (the caller does that). Ceiling convention as
 *                    R2: the return is what was written, *outSpinTotal is true.
 *   outAvParent      nVis entries 1:1 with visLids: lid of the first pcode==47
 *                    ancestor within 64 hops, 0 == Haskell `Nothing`. Bit-exact
 *                    mirror of findAvatarParentSlim, unchanged from R2.
 *   outAttach/maxAttach/outAttachTotal
 *                    SORTED UNIQUE nonzero parentIds over visLids (`accP`).
 *   structGenOut     _structGen read under the SAME lock (caller's gen gate).
 * Returns _generation read under the same lock; 0 == refused. */
SCENE_API uint64_t scene_worker_lanes(
                       const uint32_t* rootLids, uint32_t nRoots,
                       const uint32_t* visLids, uint32_t nVis,
                       uint32_t* outSpinLids, uint32_t maxSpin, uint32_t* outSpinTotal,
                       uint32_t* outAvParent,
                       uint32_t* outAttach, uint32_t maxAttach, uint32_t* outAttachTotal,
                       uint64_t* structGenOut);

/* L2-R3 telemetry: the lane call's serial/parallel split. The MIRROR REBUILD is
 * its own term so the amortised snapshot can never hide inside the gate's.
 *   outMs[0] snapMs  lock + gen gate (EXCLUDING rebuild)
 *   outMs[1] mirMs   mirror rebuild (rows + hash + transpose), rebuild calls only
 *   outMs[2] parMs   the sharded avatar-parent stage
 *   outMs[3] cmpMs   spinner BFS + attach compact
 * Milliseconds accumulated since the last read; `reset` zeroes the window. */
SCENE_API void scene_worker_lanes_perf(double* outMs, uint32_t nMs,
                       uint64_t* calls, uint32_t reset);

/* L2-R3 mirror census + STALENESS ORACLE readout. Slot layout (uint64):
 *   [0] rebuildCold   mirror built with no prior mirror
 *   [1] rebuildGen    mirror rebuilt because _structGen moved
 *   [2] reuse         calls that reused the mirror wholesale (the win)
 *   [3] dropEmpty     mirror INVALIDATED because the store went empty
 *   [4] dropClear     mirror INVALIDATED by the clear() epoch hook (TP/region)
 *   [5] oracleChk     1-in-N full-shadow snapshots taken
 *   [6] oracleMism    rows where the shadow disagreed with the mirror (MUST be 0)
 *   [7] oracleEditSum sum of rows that CHANGED between consecutive shadows
 *   [8] oracleEditN   number of consecutive-shadow deltas in the sum ([7]/[8]
 *                     is the honest bundle-to-bundle change rate)
 *   [9] rootMiss      root lids absent from the mirror (should be 0)
 *  [10] visMiss       visible lids absent from the mirror
 *  [11] attOrphan     visible parentIds whose parent is absent from the mirror
 *  [12] mirRows       CURRENT mirror row count (not a counter; never reset)
 *  [13] bfsNodes      nodes touched by the last BFS (walk size, vs 16.4k before)
 *  [14] depthMax      deepest BFS level reached last call
 *  [15] mirNegArmed   1 if the fault injector is armed
 * Returns the number of slots written. `reset` zeroes [0..11]. */
SCENE_API uint32_t scene_worker_lanes_census(uint64_t* out, uint32_t maxOut,
                       uint32_t reset);

/* [HOVERTEXT] llSetText floating text (bug batch 2 s2). Change-driven: Haskell calls this only
 * when an object update carries the Text field. text = UTF-8 bytes (no NUL needed), len 0 = CLEAR.
 * rgba = wire TextColor bytes R,G,B,A in memory order (byte 0 = R); the A byte is INVERTED on the
 * wire (0 = opaque), per our captures. Erased with the object by scene_remove/_batch/_clear. */
SCENE_API void scene_set_hover_text(uint32_t localId, const uint8_t* text, uint32_t len, uint32_t rgba);

#ifdef __cplusplus
}
#endif

#ifdef __cplusplus
#include <string>
#include <vector>
/* [HOVERTEXT] One entry of the table, for the render-thread draw pass. */
struct HoverTextEntry {
    uint32_t    lid;
    uint32_t    rgba;
    std::string text;
};
/* Copy the table (render thread, once per frame; O(entries), typically < 50). */
void scene_hover_text_snapshot(std::vector<HoverTextEntry>& out, uint64_t* sets, uint64_t* clears);
#endif

#endif /* SCENE_OBJECT_MANAGER_H */
