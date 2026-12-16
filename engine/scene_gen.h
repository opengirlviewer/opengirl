/* scene_gen.h — CPU arc lane A, rung #2 (2026-09-24): generation-based CSceneObject access.
 * Design: memory/_OPUS55_ZERO_BASED_CPU_PROFILE_2026-09-23.md §15 + §15b (§15b wins), result §16.
 *
 * INTERNAL to sl-engine-dll. Nothing here is SCENE_API: the DLL export table and the Haskell FFI
 * (scene_get_object, scene_get_objects_slim_batch, evictSnapshot, SCSNAP) are untouched.
 *
 * Step 0 — [SCENE-COPY] witness (default ON, cheap: one relaxed add per accessor call or batch).
 *   Every fat CSceneObject copy the store hands out is counted at its SITE, split by the calling
 *   thread's role (hs-render / engine-frame / job workers / other). Store-side accessors count
 *   themselves (default site per accessor, overridden by the caller's thread-local tag or by the
 *   explicit *_at entry points below); consumer-side copies call sceneCopyNote directly. Printed
 *   every 120 frames by sceneCopyWindowTick (render thread) as per-frame means.
 *
 * Step 1 — the XformRec mirror. One 64-byte SceneXformRec per live lid, kept in the store and
 *   written by the SAME code that pushes the lid onto the content/xform rings (pushChange /
 *   pushXform, under the unique lock the writer already holds), plus per-lid sequence stamps
 *   {c, x} (the _mutSeq of the lid's last content / transform push). Readers that only need
 *   {parentId, pcode, state, pos, rot, scale, angVel} — the parent walks, resolveWorldTransform,
 *   classifyNrAttachment (attachment follow), resolveAvatarLIDOwn — read the record under the
 *   shared lock instead of copying 2,633 B per hop.
 *
 * Opt-outs (default ON): OPENGIRL_SCENE_GEN=0 (whole rung: no mirror, no stamps, fat reads),
 *   OPENGIRL_SCENE_GEN_XFORM=0 (fat reads, no mirror). Both arms print [SCENE-COPY].
 * Oracle (default OFF): OPENGIRL_SCENE_GEN_ORACLE=1 — every mirror read is byte-compared against
 *   a projection of the live row under the same lock, and every 120 frames the WHOLE mirror and
 *   the stamps are audited against the store and the two rings -> [SCENE-GEN-ORACLE].
 *   Negative control OPENGIRL_SCENE_GEN_NEGCTL=1: after OPENGIRL_SCENE_GEN_NEGCTL_AT (default
 *   2000) transform pushes, the next pushed lid becomes the victim and ALL its later mirror and
 *   stamp updates are skipped. The oracle must report mism > 0.
 *
 * PIN class: the mirror is store state under _mutex (writers = the existing unique-lock writers,
 *   readers = shared lock), exactly like _objects; no new thread, no thunk domain -> FREE readers,
 *   PIN_SEQ nothing. The witness counters are relaxed atomics (ordering nothing). */
#ifndef OPENGIRL_SCENE_GEN_H
#define OPENGIRL_SCENE_GEN_H

#include <cstdint>
#include <intrin.h>
#include <unordered_map>
#include "scene_object_manager.h"

/* TSC read for block-timed consumer-side notes (calibrated to ms at the window print). */
inline uint64_t sceneCopyTsc() { return __rdtsc(); }

/* Thread-local accumulator for per-record notes inside hot loops: add per record, flush once
 * per build (one relaxed add per counter instead of one per record). */
struct SceneCopyAcc {
    uint64_t rows = 0, bytes = 0, cyc = 0;
    void add(uint64_t r, uint64_t b, uint64_t c) { rows += r; bytes += b; cyc += c; }
};

/* ---- [SCENE-COPY] sites ------------------------------------------------------------------ */
enum SceneCopySite : uint32_t {
    SC_GETOBJ_OTHER = 0,  /* scene_get_object, untagged callers (incl. the Haskell FFI)          */
    SC_BATCH_OTHER,       /* scene_get_objects_batch, untagged callers                            */
    SC_NEARBY_FULL,       /* getNearbyObjects P3 fat copy (frameNearbyEnsure FULL tier, oracles)   */
    SC_SLIM,              /* SlimObj projections (getNearbySlim, slim batch, evict snapshot)       */
    SC_SCSNAP,            /* SCSNAP scratch hydrate (hydrateRow + touched-member patch)            */
    SC_C3_HYDRATE,        /* C3 PASS-B skFat (hydrateBatchAligned / batch fallback)                */
    SC_C3_AVOBJ,          /* C3 per-avatar avObj fetches (skAvPrefetch, slot / rigLean avatars)    */
    SC_C3_OTHER,          /* other skinned-path single fetches (hydrateForDraw, mesh lookups)      */
    SC_C1_DELTA,          /* C1 DELTA-frame batch fetch                                           */
    SC_C1_RESYNC,         /* C1 RESYNC hydrate (slim -> fat)                                      */
    SC_C1_LOCAL,          /* C1 per-object local copy `CSceneObject obj = nrSrc[i]` (consumer)     */
    SC_C1_PWALK,          /* C1 xformMiss avatar-chain walk                                       */
    SC_RWT,               /* resolveWorldTransform parent hops (C1, C2 frustum query, fallbacks)   */
    SC_NRCLASS,           /* classifyNrAttachment (attachment follow, NR add loop, oracle)         */
    SC_AVLID,             /* resolveAvatarLIDOwn parent hops                                      */
    SC_REFLECT,           /* reflectionSnapshot whole-store fat copy                              */
    SC_HEADGUARD,         /* headGuard plan: object fetch + attachment-root parent walk (hs-render) */
    /* Skinned-record copies (SkinInputRec ~1.26 KB), consumer-side notes, block-timed. These are
     * the candidates for the engine-frame memmove the profile could not attribute. */
    SC_SK_FBSORT,         /* FBSORT permute gather + copy-back of g_skinInputs                    */
    SC_SK_RETAPPEND,      /* retained append: clean records copied out of the retention store     */
    SC_SK_FINISH,         /* skFinishSlot: fresh record -> out + retention store                  */
    SC_SK_SLOTRESET,      /* SkSlot{} resets + skSlots / skFat resize growth (memset share)        */
    SC_SK_SPLICE,         /* engine_skinned_body_splice: g_skPending -> g_skinInputs (hs-render)  */
    SC_SITE_COUNT
};

enum SceneCopyRole : uint32_t { SCR_HS = 0, SCR_EF, SCR_JW, SCR_OTHER, SCR_COUNT };

/* Role of the calling thread = ThreadLedger_ThisThreadRole() (from the name it registered). */
uint32_t sceneCopyThreadRole();

/* Thread-local site tag for store-side accessors (0 = accessor default). Returns the previous. */
uint32_t sceneCopySiteSet(uint32_t site);

/* Consumer-side note: `rows` fat-equivalent rows of `bytes` total, `cycles` TSC (0 = untimed). */
void sceneCopyNote(uint32_t site, uint64_t rows, uint64_t bytes, uint64_t cycles);
inline void sceneCopyFlush(uint32_t site, SceneCopyAcc& a) {
    if (a.rows) sceneCopyNote(site, a.rows, a.bytes, a.cyc);
    a = SceneCopyAcc{};
}

/* Site-explicit fat accessors (same semantics as the C API versions; only the attribution
 * differs). */
uint8_t  scene_get_object_at(uint32_t localId, CSceneObject* out, uint32_t site);
uint32_t scene_get_objects_batch_at(const uint32_t* ids, uint32_t count, CSceneObject* outBuf,
                                    uint32_t maxOut, uint32_t site);

/* Render-thread window tick (once per frame). Prints [SCENE-COPY] (and, when the oracle is on,
 * runs the full audit and prints [SCENE-GEN-ORACLE]) every 120 frames. */
void sceneCopyWindowTick(uint32_t frameCount);

/* ---- XformRec mirror ---------------------------------------------------------------------- */
#pragma pack(push, 1)
typedef struct SceneXformRec {
    uint32_t localId;
    uint32_t parentId;
    uint8_t  pcode;
    uint8_t  state;
    uint8_t  _pad[2];
    float    posX, posY, posZ;
    float    rotX, rotY, rotZ, rotW;
    float    scaleX, scaleY, scaleZ;
    float    angVelX, angVelY, angVelZ;
} SceneXformRec;
#pragma pack(pop)
static_assert(sizeof(SceneXformRec) == 64, "SceneXformRec is one cache line");

/* ANIMESH (lane D, crumpled re-port 2026-10-04): _pad[0] carries the worn-animesh mark of the row's object
 * (scene_object_manager.h SCENE_ANIMESH_SCULPT_BIT), projected by projectXform on every content push, so the
 * templated avatar-parent walks that hop on the mirror can honour an animesh attachment root without a fat read. */
#define SCENE_XF_ANIMESH 0x01u
/* CLASS HIDE (lane-PET 11-04): _pad[0] bit 1 = the row's object is a DRAW-class root
 * (scene_animesh_owner_draw), projected beside the mark. */
#define SCENE_XF_ANIMESH_DRAW 0x02u
inline bool sceneAnimeshMarked(const SceneXformRec& r) { return (r._pad[0] & SCENE_XF_ANIMESH) != 0u; }
inline bool sceneAnimeshMarked(const CSceneObject& o) { return scene_animesh_marked(o.isSculpt, o.sculptType) != 0; }
inline bool sceneAnimeshDraws(const SceneXformRec& r) { return (r._pad[0] & SCENE_XF_ANIMESH_DRAW) != 0u; }
/* LINKPBR-STEP2 (lane-HOT 11-21): _pad[0] bit 2 = the row's object can have a PBR face (gltfOverrideCount != 0 ||
 * renderMaterialCount != 0 = draw_builder objCanHavePbrFace), projected by projectXform on every content push, so the
 * POPB2 pre-decision holds back only the link children the static-link PBR path can use. */
#define SCENE_XF_MAYPBR 0x04u
inline bool sceneMayPbr(const SceneXformRec& r) { return (r._pad[0] & SCENE_XF_MAYPBR) != 0u; }
inline bool sceneAnimeshDraws(const CSceneObject& o) { return scene_animesh_owner_draw(o.isSculpt, o.sculptType) != 0; }

/* true iff the mirror is maintained AND consumers read it (OPENGIRL_SCENE_GEN != 0 and
 * OPENGIRL_SCENE_GEN_XFORM != 0). Read once per process. */
bool sceneXformEnabled();

/* Mirror read (shared lock). false = lid not in the store (same contract as scene_get_object).
 * Counted as a mirror-served row at `site`. Oracle legs compare the row against the live
 * object under the same lock. */
bool scene_get_xform(uint32_t localId, SceneXformRec* out, uint32_t site);

/* Per-lid sequence stamps (c = last content push, x = last transform push). false = no row. */
bool scene_get_lid_seq(uint32_t localId, uint64_t* c, uint64_t* x);

/* ---- Step 2: the C3 skinned-content cache (design §15b) -------------------------------------
 * One instance per consumer (C3 PASS-B: PIN_ENGINE, sole owner; the FB1S inline fallback on
 * hs-render is serialized by the FB1S barrier, the rule g_frameSnap already lives under).
 * refresh() fills out[i] with a pointer to a row that is byte-identical to what
 * scene_hydrate_batch_aligned would write for ids[i] at this instant (a departed lid gets the
 * same zeroed row with localId kept, found 0). ONE shared lock; a row is recopied only when the
 * lid's stamps {c, x} moved since it was cached, or it (re)appeared / departed. Pointers stay
 * valid until the next refresh (rows unused for 64 refreshes are dropped after it).
 * Exactness rests on the writer contract (every row write moves a stamp). Known exception, opt-out
 * arm only: OPENGIRL_SCENE_GAIN_JOURNAL=0 writes soundGain without a stamp (C3 reads no sound).
 * Opt-out OPENGIRL_SCENE_GEN_C3=0 (or OPENGIRL_SCENE_GEN=0). Oracle: OPENGIRL_SCENE_GEN_ORACLE=1
 * memcmps every cache hit against the live row under the same lock. NEGCTL
 * OPENGIRL_SCENE_GEN_C3_NEGCTL=1 skips one real recopy (after refresh 100) and must be caught. */
bool sceneGenC3Enabled();
class SceneFatCache {
public:
    void refresh(const uint32_t* ids, uint32_t count, const CSceneObject** out, uint8_t* found);
    size_t rows() const { return rows_.size(); }
    uint64_t copiesCum = 0, hitsCum = 0, missCum = 0;   /* recopied / served / departed rows */
    struct Row { CSceneObject obj; uint64_t c, x; uint64_t lastUse; uint8_t found; uint8_t valid; };
    std::unordered_map<uint32_t, Row> rows_;
    uint64_t build_ = 0, clearEpoch_ = ~0ull;
    bool negDone_ = false;
};

/* Step 3 (C1 copy-on-write) switch: OPENGIRL_SCENE_GEN_C1=0 opts out (or OPENGIRL_SCENE_GEN=0). */
bool sceneGenC1Enabled();
/* Step 3 oracle hook: the C1 loop reports aliased (no-copy) iterations whose source row changed
 * during the iteration. Counted into [SCENE-GEN-ORACLE] c1Cmp/c1Mism. */
void sceneGenC1OracleNote(uint64_t cmp, uint64_t mism);
bool sceneGenOracleOn();
bool sceneGenC1Negctl();

/* Run one full mirror + stamp audit now (whatever the oracle switch says) and return the
 * cumulative oracle tallies {auditRows, auditMism, missing, extra, stampCmp, stampMism,
 * readCmp, readMism}. For the selftest; production reaches the audit via the window tick. */
void sceneGenAuditNow(uint64_t out[8]);

/* Parent fetch for the templated walks: one overload per record type, so a walk that holds a
 * SceneXformRec for its current node keeps hopping on the mirror. */
inline bool sceneParentFetch(uint32_t pid, SceneXformRec* out, uint32_t site) {
    return scene_get_xform(pid, out, site);
}
inline bool sceneParentFetch(uint32_t pid, CSceneObject* out, uint32_t site) {
    return scene_get_object_at(pid, out, site) != 0;
}

#endif /* OPENGIRL_SCENE_GEN_H */
