/* refit_scan.h — REFITSCAN-MT (2026-09-05, BoxName, JobSys arc): the texture-refit
 * candidate scan of runTextureRefitPass as ONE lock-free chunked kernel over POD the
 * render thread froze before the dispatch.
 *
 * What it replaces (src/Viewer/TextureCache.hs runTextureRefitPass, the three candidate
 * comprehensions + their sortOn/take): for EVERY resident texture (the `decoded` map,
 * uuid -> curDiscard) the Haskell pass performs ~7 LLUUID-keyed Map/Set lookups
 * (distMap, sizeMap, engMaxMap, repMap, cooldown, selfTex, hudPinned, inflight,
 * selfBaked) TWICE (demote side, sharpen side) and once more for the self-baked side,
 * then computes the per-texture target discard and filters. That join is the
 * evRfPassMs mass (6-9.5 ms per firing pass at ~3-5k resident textures) — 16-byte
 * ByteString compares down a ~12-deep tree, ~70k of them, on hs-render.
 *
 * The kernel does exactly the same per-texture arithmetic over the SAME VALUES the
 * Haskell pass read (the caller pokes the maps it read, in Map.toAscList order, into
 * the tables below), so the result is byte-identical by construction: same inputs,
 * same pure function op-for-op (Float arithmetic in the same order; see refit_scan.cpp
 * and the -ffp-contract=off TU flag), same candidate ORDER (row order == ascending uuid
 * == the Haskell comprehension order), same STABLE sort on the same keys, same take.
 *
 * PIN classes (CLAUDE.md §PIN TAXONOMY):
 *   - the caller's marshal (reading the render-owned IORef maps, poking POD) is
 *     PIN_RENDER — hs-render is already the sole forcer of those maps;
 *   - the per-row decision chunks are FREE (POD in, POD out, no lock, no engine map,
 *     no Vulkan, no TextureManager — the tables are the caller's arena, read-only);
 *   - the serial gather (row order) + stable sort + take is PIN_SEQ(row order): the
 *     batch ORDER is a render input (cooldown stamps + decode enqueue order);
 *   - everything after (stampCooldown / decode / enqueue) is the unchanged Haskell
 *     apply, PIN_RENDER.
 *   No Haskell node moves off the render thread, so rule 2 (sole-forcer) is not engaged.
 *
 * THREADING: refit_scan_run is render-thread only (it owns a static decision scratch);
 * it dispatches job_parallel_for from the render thread outside every other dispatch
 * (the eviction pass runs no other kernel while it is inside runTextureRefitPass). The
 * job_system.h thread-locality contract applies verbatim to the chunk body.
 */
#ifndef REFIT_SCAN_H
#define REFIT_SCAN_H

#include <stddef.h>
#include <stdint.h>
#include "scene_object_manager.h"   /* SCENE_API */

#ifdef __cplusplus
extern "C" {
#endif

#pragma pack(push, 1)
/* One resident texture: the `decoded` map entry (uuid -> curDiscard). 20 bytes.
 * Rows MUST be in ascending memcmp order of uuid (== Haskell Ord LLUUID, ==
 * Map.toAscList order): the candidate lists are gathered in row order, and that order
 * is the Haskell comprehension order the stable sort's tie-break depends on. */
typedef struct {
    uint8_t uuid[16];
    int32_t curDiscard;
} RefitScanRow;

/* uuid -> Float side table (distMap, sizeMap, repMap). 20 bytes. */
typedef struct {
    uint8_t uuid[16];
    float   v;
} RefitScanKVF;

/* uuid -> Int side table (engMaxMap, cooldown last-refit frame). 20 bytes. */
typedef struct {
    uint8_t uuid[16];
    int32_t v;
} RefitScanKVI;

/* One selected candidate — the Haskell tuple (uuid, curDiscard, target, distSq).
 * distSq is the repeat-BOOSTED distSqF for demote/sharpen rows and the RAW
 * `Map.findWithDefault 0.0 uuid distMap` for self-baked rows, exactly as the three
 * comprehensions carry it. 28 bytes. */
typedef struct {
    uint8_t uuid[16];
    int32_t curDiscard;
    int32_t target;
    float   distSq;
} RefitScanOut;

/* A caller-owned table. `sorted`=1 declares ascending-unique uuid order (Map/Set
 * toAscList sources); `sorted`=0 means engine-snapshot order (rendererSnapshotResolution
 * / rendererSnapshotMaxRepeats lists) and the kernel sorts a private copy with
 * Map.fromList semantics: for duplicate keys the LAST entry wins. 16 bytes. */
typedef struct {
    const void* ptr;      /* 0  element array (RefitScanRow / KVF / KVI / uint8_t[16]) */
    uint32_t    n;        /* 8  element count */
    uint8_t     sorted;   /* 12 */
    uint8_t     pad[3];   /* 13 */
} RefitScanTable;

/* Every input the three Haskell comprehensions read, as POD. 160 bytes. */
typedef struct {
    RefitScanTable rows;       /* RefitScanRow[]  `decoded`            sorted=1 */
    RefitScanTable dist;       /* RefitScanKVF[]  distMap              sorted=1 */
    RefitScanTable size;       /* RefitScanKVF[]  sizeMap              sorted=1 */
    RefitScanTable engMax;     /* RefitScanKVI[]  native max dim       sorted=0 (engine list) */
    RefitScanTable rep;        /* RefitScanKVF[]  max repeat           sorted=0 (engine list) */
    RefitScanTable cooldown;   /* RefitScanKVI[]  last refit frame     sorted=1 */
    RefitScanTable selfTex;    /* uint8_t[16][]   selfTexUUIDs         sorted=1 */
    RefitScanTable hud;        /* uint8_t[16][]   hudPinnedSet         sorted=1 */
    RefitScanTable inflight;   /* uint8_t[16][]   refitInFlight        sorted=1 */
    RefitScanTable selfBaked;  /* uint8_t[16][]   selfBakedSet         sorted=1 */
} RefitScanInputs;

/* The scalar environment of the pass, computed by Haskell EXACTLY as today and passed
 * through (nothing is re-derived here that Haskell derives with different arithmetic).
 * 60 bytes, offsets in the comments are load-bearing for the Haskell poke. */
typedef struct {
    int32_t frameCount;       /* 0  */
    int32_t cooldownFrames;   /* 4  refitCooldownFrames */
    int32_t residencyOn;      /* 8  vramResidencyEnabled (demote target selector) */
    int32_t demoteEligible;   /* 12 caller's lagged vramP > 0.80 fire gate */
    int32_t sharpenOk;        /* 16 texSharpenEnabled && residency && vramFast < sharpenHardCeil */
    int32_t selfBakeOk;       /* 20 texSharpenEnabled && residency && !Set.null selfBakedSet */
    int32_t pressureFloor;    /* 24 the Haskell pressureFloor (fast-sensor ladder) */
    int32_t bufferSteps;      /* 28 vramBufferSteps */
    int32_t refitBatch;       /* 32 demote `take` */
    int32_t sharpenBatchN;    /* 36 sharpen `take` (refitBatch or 4x) */
    float   vramP;            /* 40 lagged driver-heap ratio (refitTargetOff ladder) */
    float   vramFast;         /* 44 fast byte sensor (fillsScreen carve-out) */
    float   hpx;              /* 48 viewport pixel height (screenFloorDiscard's guard) */
    float   kProj;            /* 52 hpx / (2 * tan (defaultVfov / 2)), computed in Haskell Float */
    float   severeVramP;      /* 56 refitSevereVramP */
    int32_t useEngineTables;  /* 60 REFITTABLES rung 8: engMax/rep tables come from the engine's own
                                    snapshot (Renderer_SnapshotResolution / _SnapshotMaxRepeats), the
                                    caller's tables 3/4 are ignored; see refit_scan_engine_tables */
} RefitScanParams;
#pragma pack(pop)

/* outStats slots. Times are microseconds. */
enum {
    REFIT_SCAN_STAT_ROWS = 0,        /* rows scanned */
    REFIT_SCAN_STAT_DEMOTE_CAND,     /* demote candidates before the take */
    REFIT_SCAN_STAT_SHARPEN_CAND,    /* sharpen candidates before the take */
    REFIT_SCAN_STAT_SELFBAKE_CAND,   /* self-baked candidates (== written unless capped) */
    REFIT_SCAN_STAT_DEMOTE_OUT,      /* rows written to outDemote */
    REFIT_SCAN_STAT_SHARPEN_OUT,     /* rows written to outSharpen */
    REFIT_SCAN_STAT_SELFBAKE_OUT,    /* rows written to outSelfBake */
    REFIT_SCAN_STAT_PAR_CHUNKS,      /* chunks the job pool ran (1 == serial cutoff arm) */
    REFIT_SCAN_STAT_KERNEL_US,       /* dispatch -> barrier, the FREE part */
    REFIT_SCAN_STAT_SORT_US,         /* gather + stable sort + take, the PIN_SEQ part */
    REFIT_SCAN_STAT_ANOMALIES,       /* rows whose Haskell twin would have thrown / NaN'd (see .cpp) */
    REFIT_SCAN_STAT_CAPPED,          /* 1 if any output array was too small (caller sized it wrong) */
    REFIT_SCAN_STAT_COUNT
};

/* Layout assertions for the Haskell side (Viewer.RefitScanFFI checks all seven once). */
SCENE_API uint32_t refit_scan_sizeof_row(void);      /* == 20 */
SCENE_API uint32_t refit_scan_sizeof_kvf(void);      /* == 20 */
SCENE_API uint32_t refit_scan_sizeof_kvi(void);      /* == 20 */
SCENE_API uint32_t refit_scan_sizeof_out(void);      /* == 28 */
SCENE_API uint32_t refit_scan_sizeof_table(void);    /* == 16 */
SCENE_API uint32_t refit_scan_sizeof_inputs(void);   /* == 160 */
SCENE_API uint32_t refit_scan_sizeof_params(void);   /* == 64 */

/* REFITTABLES rung 8 (2026-09-09): the raw 20-byte records (engine iteration order, exactly
 * the bytes Renderer_SnapshotResolution / Renderer_SnapshotMaxRepeats hand Haskell) that the
 * LAST refit_scan_run used when params->useEngineTables was set. *nMax / *nRep = record
 * counts (always written); up to capMax / capRep records are copied. Returns 1 when the
 * last run used engine tables, else 0 (buffers untouched, counts 0). Render-thread only. */
SCENE_API uint32_t refit_scan_engine_tables(uint8_t* outMax, uint32_t capMax, uint32_t* nMax,
                                            uint8_t* outRep, uint32_t capRep, uint32_t* nRep);

/* Run the scan. Writes up to max* selected candidates per side (the caller sizes
 * outDemote to refitBatch, outSharpen to sharpenBatchN, outSelfBake to the self-baked
 * set size — a self-baked candidate is by definition a member of that set, so it cannot
 * overflow); the demote/sharpen sides are the post-sort `take`, in Haskell order.
 * outStats[REFIT_SCAN_STAT_COUNT] is always written when non-NULL.
 * Returns 1 on success, 0 on a NULL input/params pointer (nothing written). */
SCENE_API uint32_t refit_scan_run(const RefitScanInputs* in, const RefitScanParams* params,
                                  RefitScanOut* outDemote,   uint32_t maxDemote,
                                  RefitScanOut* outSharpen,  uint32_t maxSharpen,
                                  RefitScanOut* outSelfBake, uint32_t maxSelfBake,
                                  uint32_t* outStats);

#ifdef __cplusplus
}

/* Internal entry with an explicit job_parallel_for cutoff — the unit test drives the
 * SAME body serially (cutoff = SIZE_MAX) and in parallel (default) and requires the
 * outputs byte-equal. Not exported from the DLL. */
uint32_t refitScanRunImpl(const RefitScanInputs* in, const RefitScanParams* params,
                          RefitScanOut* outDemote,   uint32_t maxDemote,
                          RefitScanOut* outSharpen,  uint32_t maxSharpen,
                          RefitScanOut* outSelfBake, uint32_t maxSelfBake,
                          uint32_t* outStats, size_t serialCutoff);

/* Default fan-out threshold: ~3-5k rows at the TestVenue crowd, ~200 ns of table probes
 * per row; below 512 the dispatch (F ~ 0.10 ms) is not worth paying. */
static const size_t kRefitScanDefaultCutoff = 512;
#endif

#endif /* REFIT_SCAN_H */
