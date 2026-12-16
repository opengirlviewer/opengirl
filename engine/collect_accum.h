/* collect_accum.h — COLLECT RIP rung 1 (2026-09-04): the sharded collect sweep's
 * per-object fold + eight Set/Map lanes of the Haskell CShard, in C++.
 *
 * See _COLLECT_RIP_SPEC_2026-09-04.md §1 rung 1. The Haskell fold this mirrors is
 * app/OpenGirl.hs cshardFoldObj (@9e49d7c1 :2280-2379) fed by sightedAssetsCached
 * (:2474-2523). Semantics are reproduced VERBATIM, lane by lane:
 *
 *   csTex    = admit(boxed textureIDs) ∪ admit(inner textures of materialIds)
 *              ∪ admit(boxed gltfOverride values)
 *   csMesh   = {meshId}                      csMat = materialIds
 *   csSculpt = {(sculptId, sculptType)} if isSculpt && hasSculpt
 *   csAvMesh = {meshId} if parentLid ∈ avLidCls
 *   csAvTex  = nonnull(boxed textureIDs) if pcode==47 || parentLid ∈ avLidCls
 *   csDist   = min over d2 for: nonnull(boxed textureIDs ++ sighted textures*),
 *              meshId, materialIds, inner textures of materialIds, sculptId
 *   csSize   = max over osz for: the same texture set + inner textures
 *   (* sighted textures only when sightedDistOn)
 *   materialIds = dedup(boxed renderMaterial values ∪ S4 sighted material UUIDs)
 *   admit(u)    = !null(u) && (u[0..3] != 0) && !bakedSentinel(u)
 *   d2/osz      = the exact float sequence of cshardFoldObj (TU built -ffp-contract=off)
 *
 * The avatar lanes (csAvatars, csAvLids) STAY in Haskell — they hold the folded
 * SceneObject values and are ~53 entries. Everything crossing this API is POD.
 *
 * THREADING: every entry point is render-thread only (PIN_RENDER for the feeds,
 * FREE for the fold: POD in, POD out; the scene shared_lock is taken only inside
 * scene_referenced_asset_uuids and never across a job dispatch — the L2-R1 rail).
 */
#ifndef COLLECT_ACCUM_H
#define COLLECT_ACCUM_H

#include <stdint.h>
#include "scene_object_manager.h"   /* SCENE_API + scene_referenced_asset_uuids */

#ifdef __cplusplus
extern "C" {
#endif

#pragma pack(push, 1)
/* One folded object. Haskell pokes this from the already-forced bundle nearbyAll
 * (the sole forcer stays on hs-render); world position is PARENT-RESOLVED by the
 * caller with the same Map.lookup cshardFoldObj does, so the row is snapshot-exact.
 * The three list ranges index the 16-byte UUID pool passed beside the rows and
 * carry the BOXED record fields (empty for S6-slim rows, populated for avatar
 * roots / self-HUD prims — exactly what the boxed record holds). 87 bytes. */
typedef struct {
    uint32_t lid;          /* 0  */
    uint32_t parentLid;    /* 4  */
    uint8_t  pcode;        /* 8  */
    uint8_t  hasMesh;      /* 9  */
    uint8_t  isSculpt;     /* 10 */
    uint8_t  hasSculpt;    /* 11 */
    uint8_t  sculptType;   /* 12 */
    float    wx, wy, wz;   /* 13 parent-resolved world position */
    float    sx, sy, sz;   /* 25 scale */
    uint8_t  meshId[16];   /* 37 */
    uint8_t  sculptId[16]; /* 53 */
    uint32_t texOff;       /* 69 boxed soTextureIDs        -> pool[texOff .. texOff+texCnt) */
    uint16_t texCnt;       /* 73 */
    uint32_t ovOff;        /* 75 boxed soGLTFOverrides values */
    uint16_t ovCnt;        /* 79 */
    uint32_t matOff;       /* 81 boxed soRenderMaterials values */
    uint16_t matCnt;       /* 85 */
} CollectRow;              /* 87 */

/* Per-batch dist/size contribution (withContrib=1): the batch's own min d2 / max
 * osz per UUID, i.e. what Map.unionWith min/max over the batch's objShards yields. */
typedef struct {
    uint8_t  uuid[16];
    float    d2;
    float    osz;
    uint8_t  hasD2;        /* 1 if this uuid received a dist entry in the batch */
    uint8_t  hasOsz;       /* 1 if this uuid received a size entry in the batch */
} CollectContrib;          /* 26 */
#pragma pack(pop)

/* Lanes for collect_export_count / collect_export. */
enum {
    COLLECT_LANE_TEX = 0, COLLECT_LANE_MESH = 1, COLLECT_LANE_MAT = 2, COLLECT_LANE_SCULPT = 3,
    COLLECT_LANE_AVMESH = 4, COLLECT_LANE_AVTEX = 5, COLLECT_LANE_DIST = 6, COLLECT_LANE_SIZE = 7,
    COLLECT_LANE_COUNT = 8,
    /* RICH2 MAT2: authored legacy normal/specular maps that no other source of a row
     * put in the request set. NOT one of the eight oracle lanes (COUNT stays 8): a
     * request-ORDER hint only -- every one of these UUIDs is also in COLLECT_LANE_TEX. */
    COLLECT_LANE_MAPONLY = 9,
    /* MAT S9 (lane-MAT 2026-10-31, prereg 42D79C7D): MAPONLY above = mapTex minus (texNonMap OR the window's sighted
     * S4 TE textures), so a dual-use UUID (a legacy map that some row also uses as a TE / colour texture) is not
     * map-only. MAPONLY_F3 = the pre-S9 set (mapTex minus texNonMap), read ONLY by the F3 in-frustum map admission,
     * so F3's coverage is unchanged by construction. Same export rules as MAPONLY. */
    COLLECT_LANE_MAPONLY_F3 = 10
};

/* Stats slots written by collect_fold (outStats[8], may be NULL). */
enum {
    COLLECT_STAT_ROWS = 0, COLLECT_STAT_SIGHTED_LIDS = 1, COLLECT_STAT_SIGHTED_TEX = 2,
    COLLECT_STAT_SIGHTED_MAT = 3, COLLECT_STAT_S4_CALLS = 4, COLLECT_STAT_PAR_CHUNKS = 5,
    COLLECT_STAT_DIST_N = 6, COLLECT_STAT_SIZE_N = 7
};

SCENE_API uint32_t collect_sizeof_row(void);      /* == 87, Haskell asserts at boot */
SCENE_API uint32_t collect_sizeof_contrib(void);  /* == 26 */

/* emptyCShard: clears all eight lanes (seed / after swap). */
SCENE_API void collect_reset(void);
/* prevSlCx/Cy/Cz — the camera the distance lanes key on; once per frame before any fold. */
SCENE_API void collect_set_camera(float cx, float cy, float cz);
/* The collect's OWN copy of gltfMatSnapshot (matId -> up to five texture UUIDs in
 * base/normal/MR/occlusion/emissive order; null slots are skipped exactly like
 * gltfMatTextureUUIDs' filter). Fed by Haskell whenever the GLTF cache version
 * moves (clear + set every Ready entry). NOT the engine's g_gltfMatTable. */
SCENE_API void collect_clear_materials(void);
SCENE_API void collect_set_material(const uint8_t matId[16], const uint8_t tex5[80]);
/* Core + clearcoat, clearcoat roughness/normal, transmission, thickness.
 * Same PIN_RENDER POD publication; old 80-byte API remains supported. */
SCENE_API void collect_set_material_v2(const uint8_t matId[16],const uint8_t tex10[160]);
SCENE_API uint32_t collect_material_count(void);

/* Fold n rows into the accumulator.
 *   avLidCls/nAvCls : the avatar-attachment classification set, FIXED for the whole
 *                     batch (matches Haskell's pre-loop avLidClsMirror / avLidCls).
 *   sightedDistOn   : OPENGIRL_SIGHTED_DIST (S4 textures contribute to dist/size).
 *   withContrib     : also return the batch's own dist/size contributions (the 1b
 *                     delta patch on the dirty path); outContribN = entries written,
 *                     capped at maxContrib (the true count is still returned in
 *                     outStats[COLLECT_STAT_DIST_N] so overflow is detectable).
 * Rows >= 2048 are sharded across the job pool into thread-local accumulators and
 * merged serially (union / min / max: commutative, so the result is K-independent).
 * Returns the store generation read under the S4 lock (oracle gen-skew tag). */
SCENE_API uint64_t collect_fold(const CollectRow* rows, uint32_t n,
                                const uint8_t* uuidPool, uint32_t poolN,
                                const uint32_t* avLidCls, uint32_t nAvCls,
                                uint8_t sightedDistOn, uint8_t withContrib,
                                CollectContrib* outContrib, uint32_t maxContrib,
                                uint32_t* outContribN, uint32_t* outStats);

/* Export one lane, memcmp-ascending (== Haskell Ord LLUUID), unique keys — the
 * caller builds Set.fromDistinctAscList / Map.fromDistinctAscList directly.
 *   outUuid : 16*count bytes (all lanes)
 *   outVal  : count floats (DIST: min d2, SIZE: max osz; NULL for other lanes)
 *   outType : count bytes (SCULPT: sculptType; NULL for other lanes)
 * Returns the number of entries written (<= max). Sort order for SCULPT is
 * (uuid, type) lexicographic — Ord (LLUUID, Word8). */
SCENE_API uint32_t collect_export_count(uint32_t lane);
SCENE_API uint32_t collect_export(uint32_t lane, uint8_t* outUuid, float* outVal,
                                  uint8_t* outType, uint32_t max);

/* The LAST collect_fold(withContrib=1) batch's contributions, two-step (exact
 * regardless of batch size): count, then export up to max rows. */
SCENE_API uint32_t collect_contrib_count(void);
SCENE_API uint32_t collect_contrib_export(CollectContrib* out, uint32_t max);

/* NEGCTL: when on, every d2 inserted into the DIST lane is d2 + 1.0f. The oracle
 * MUST report a dist mismatch on the first swap; if it does not, the oracle is dead. */
SCENE_API void collect_negctl(uint8_t on);

#ifdef __cplusplus
}
#endif
#endif /* COLLECT_ACCUM_H */
