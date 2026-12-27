// scene_resolve.h — C++ world-transform resolve (cpp-scene-graph arc, SLICE 1).
//
// Moves the per-frame parent-child world-transform resolve off the GHC heap
// (resolveTransformsP2 in src/Viewer/SceneResolve.hs, ~118ms at an 81-av TestVenue
// crowd, the #1 CPU cost). The win is data-structure not arithmetic: kills the
// Data.Map.lookup per parent-walk level + boxed-Float/V4 alloc + thunk churn.
//
// SLICE 1 = the NON-ATTACHMENT path only (root + normal parent-child). The
// attachment/joint branch (soState>0 && parent is avatar) is SLICE 2 — the
// caller must NOT yet pass avatar-subtree objects; Haskell's avatarDyn still
// resolves those. The math is a BIT-FOR-BIT port of the Haskell oracle
// (TransformModel.hs + PrimGeom.hs); validated by the A/B oracle (EPS=0).
#pragma once
#include <cstdint>
#include "scene_object_manager.h"   // CSceneObject, SCENE_API

#ifdef __cplusplus
// Engine-internal POD transform seam. Bodies retain this TU's FP grouping.
namespace scene_transform {
struct V3 { float x, y, z; };
struct Q { float x, y, z, w; };
void childWorldTransform(Q parentRot, V3 parentPos, V3 childRelPos, Q childRot,
                         V3& outPos, Q& outRot);
}
extern "C" {
#endif

// ---- CullState (cullSort relocation INC-4) ----------------------------------
// The cull/resolve state these exports read and write is no longer a set of
// file statics: scene_resolve.cpp gathers it into one struct, CullState, with
// ONE instance -- g_render, the render thread's. The comments below therefore
// name fields as CullState::x. Every export keeps its EXACT pre-INC-4
// signature and forwards to g_render, so this header's ABI is unchanged and
// nothing became worker-accessible. INC-5 adds the _ex(handle, ...) variants
// that pass a SECOND instance for the SDB worker; until then g_render is the
// only instance and the render thread is its only reader.
// -----------------------------------------------------------------------------

// One resolved transform. mm = COLUMN-MAJOR 4x4 model matrix (the Haskell peek
// UN-transposes back to row-major). wc = engine-space world center, wr = radius.
// 84 bytes, pack(1) to match the CSceneObject convention.
#pragma pack(push, 1)
typedef struct {
    uint32_t localId;     // 4
    float    mm[16];      // 64  (column-major)
    float    wc[3];       // 12  (engine-space world center)
    float    wr;          // 4   (world radius)
} OutXform;                // = 84
#pragma pack(pop)

// sizeof guard for the Haskell verifySceneSizes check (MUST == 84).
SCENE_API uint32_t scene_resolve_sizeof_outxform(void);

// ResolveInput — the COMPACT per-object marshal input (cpp-scene-graph perf arc).
//
// The resolve only reads ~70 of CSceneObject's 2633 bytes. Marshaling the full
// struct (×~18k objs/frame = ~47MB) swamped the resolve. ResolveInput packs ONLY
// the resolve-relevant fields, in a fixed order, so the Haskell marshal copies
// ~70 bytes/object instead of 2633 (~37× less). SAME source data, SAME object set,
// SAME order → the bit-perfect A/B oracle stays GREEN.
//
// Field order/offsets (pack(1), no padding):
//   0:  localId   (4)
//   4:  parentId  (4)
//   8:  pcode     (1)
//   9:  state     (1)
//   10: fullId    (16)
//   26: posX/Y/Z  (12)
//   38: rotX/Y/Z/W(16)
//   54: scaleX/Y/Z(12)
//   66: angVelX/Y/Z (12)
//   78: petDraw   (1)  PETS PLACEMENT (lane-PET-B 11-05): 1 = a DRAW-class worn pet root
//                      (Viewer.Animesh.soAnimeshDrawsOwn, the raw class), else 0. The resolve
//                      ANDs it with scene_animesh_draw_enabled() into RObj.petDraw, which only
//                      resolveAttachment's attachBaseCompose reads.
//   Total: 79
#pragma pack(push, 1)
typedef struct {
    uint32_t localId;     // 4
    uint32_t parentId;    // 4
    uint8_t  pcode;       // 1
    uint8_t  state;       // 1
    uint8_t  fullId[16];  // 16
    float    posX, posY, posZ;          // 12
    float    rotX, rotY, rotZ, rotW;    // 16
    float    scaleX, scaleY, scaleZ;    // 12
    float    angVelX, angVelY, angVelZ; // 12
    uint8_t  petDraw;     // 1
} ResolveInput;            // = 79
#pragma pack(pop)

// sizeof guard for the Haskell verifySceneSizes check (MUST == 79).
SCENE_API uint32_t scene_resolve_sizeof_resolveinput(void);

// ResolvedCull — the per-object CULL input snapshot (engine-owned-draw arc,
// brick #2 SLICE 1). Stashed INSIDE scene_resolve_transforms' emit loop, one
// row per emitted OutXform (strictly inside the ++n block), so the snapshot
// domain == the Haskell `resolved` set EXACTLY (HUD/orphan/depth>64/unknown-
// attach objects are absent on BOTH sides — GAP-4 skip-set parity). The cull
// (a later slice) reads this snapshot marshal-FREE; nothing consumes it yet
// except the slice-1 boot sanity check + the EPS=0 readback oracle.
//
// Field order/offsets (pack(1), no padding):
//   0:  localId   (4)
//   4:  parentId  (4)
//   8:  pcode     (1)   (pcode 47 = llPcodeAvatar)
//   9:  _pad[3]   (3)
//   12: wc[3]     (12)  engine-space world center (== OutXform.wc)
//   24: wr        (4)   world radius (== OutXform.wr)
//   Total: 28
#pragma pack(push, 1)
typedef struct {
    uint32_t localId;     // 4
    uint32_t parentId;    // 4
    uint8_t  pcode;       // 1
    uint8_t  _pad[3];     // 3
    float    wc[3];       // 12  engine-space world center
    float    wr;          // 4   world radius
} ResolvedCull;            // = 28
#pragma pack(pop)

// sizeof guard for the Haskell verifySceneSizes check (MUST == 28).
SCENE_API uint32_t scene_resolve_sizeof_resolvedcull(void);

// Readback getter for the slice-1 EPS=0 field oracle (CORRECTION C1): copies up
// to maxOut ResolvedCull rows stashed by the LAST scene_resolve_transforms call
// and returns the actual count (== that call's emitted OutXform row count `n`).
// Render-thread only; reads g_render.resolvedCull, never threaded.
SCENE_API uint32_t scene_resolve_get_cull(ResolvedCull* out, uint32_t maxOut);

// engine-owned-draw A1 step-1: look up the AUTHORITATIVE resolved transform for
// `localId` from the LAST scene_resolve_transforms call. Returns 1 + fills mmOut
// (column-major 16) / wcOut (3) / *wrOut when present, else 0 (caller recomputes).
// Lets the C++ draw builder consume the SAME transform the production Haskell
// draw path consumes — bit-exact on animated movers. Render-thread only.
SCENE_API int scene_resolve_lookup_xform(
    uint32_t localId, float mmOut[16], float wcOut[3], float* wrOut);

// Engine-internal zero-copy twin for the attachment-follow batch. The returned
// matrix points into the currently bound resolver state and is consumed
// immediately on the render thread; null means absent/stale exactly as above.
// This is not an FFI surface.
const float* scene_resolve_lookup_xform_matrix(uint32_t localId);

// A1 step-1 freshness gen — bumped on every scene_resolve_transforms entry. The
// draw builder consumes scene_resolve_lookup_xform results ONLY when this gen
// advanced since its previous build call (proving the C++ resolve ran for the
// current frame); otherwise the map may be stale and must not be consumed.
SCENE_API uint64_t scene_resolve_gen(void);

// SLICE-2 handshake: register the attachmentJointIndices CAF (Skeleton.hs:241).
// Passes the NJ global-joint-index list ONCE at boot so the C++ can build a
// globalJointIndex -> per-avatar-slot reverse map (globalToSlot[]) WITHOUT
// hardcoding NJ or the index ordering — the jointMats buffer packs NJ joints
// per avatar in exactly this order. Returns the NJ it recorded (== n).
SCENE_API uint32_t scene_resolve_set_attachment_joints(
    const int32_t* jointIdxs,   // attachmentJointIndices (global joint indices)
    uint32_t       n);          // NJ (== length attachmentJointIndices, == 36)

// Number of attachment joints registered (NJ). 0 until the handshake runs.
SCENE_API uint32_t scene_resolve_num_attach_joints(void);

/* MISSION-04 read-only attachment-follow probe. Populated only when
 * OPENGIRL_ATTACH_PROBE=1, from the exact JointBuf consumed by the authoritative
 * resolve. */
typedef struct SceneAttachmentProbe {
    uint32_t localId;
    uint32_t avatarLocalId;
    uint8_t  attachId;
    uint8_t  animated;
    uint8_t  _pad[2];
    float    jointPos[3];
    float    jointRot[4];       /* x,y,z,w */
    float    resolvedRot[4];    /* x,y,z,w */
    float    avatarRot[4];      /* x,y,z,w */
} SceneAttachmentProbe;

/* Snapshot direct attachment roots from the currently draw-bound resolve state.
 * avatarLocalId==0 / attachId==0 mean "all". Returns the true matching count;
 * writes at most maxOut rows. Read-only, render thread. */
SCENE_API uint32_t scene_resolve_attachment_probe_rows(
    uint32_t avatarLocalId, uint32_t attachId,
    SceneAttachmentProbe* out, uint32_t maxOut);

// ============================================================================
// RESOLVE RELOCATION INC-1 — the engine-owned joint snapshot (PALETTE SAFETY).
//
// WHY THIS EXISTS. The SDB worker cannot call the C++ resolve because the joint
// world-matrices live in PaletteEngine's per-avatar wmBufs, which are FREED ON
// THE RENDER THREAD ONLY (CLAUDE.md names the use-after-free by hand). The safe
// bridge already shipped as snapshotJointLookup: it reads those same wmBufs on
// the RENDER thread and hands the worker a pure immutable value. This is the
// same move, off-heap: an engine-resident triple-buffered ring the render thread
// PUBLISHES into (deep copy, at the exact program point snapshotJointLookup
// reads today) and the worker CLAIMS a slot of for one build.
//
// The worker NEVER dereferences a palette pointer. CLAUDE.md's render-thread-
// frees rule is therefore satisfied VACUOUSLY rather than delicately, and the
// paletteInvalidQueueRef drain is untouched. The residual hazard is not
// use-after-free at all but a producer/consumer overwrite race on a scratch
// buffer -- which the claim-exclusion below closes.
//
// OWNERSHIP CONTRACT (the load-bearing part):
//   * 3 slots x 512 avatars x NJ(36) x 16 floats x 4 B = 3.5 MB, engine-resident,
//     allocated ONCE on first publish, NEVER freed.
//   * publish() deep-copies into a slot that is neither the worker's CLAIMED slot
//     nor the LAST-PUBLISHED slot, then flips the published index with a
//     release-store. With 3 slots one is always free.
//   * acquire() acquire-loads the published index, claims it, and RE-READS to
//     confirm the claim registered before the publisher moved past that slot
//     (bounded retry). So the worker can only ever claim a fully-written slot
//     that publish is now excluded from.
//   * n == 0 is a LEGAL snapshot, not a bail.
//   * The wmBuf reads inside publish() are legal because they happen
//     synchronously on the render thread, at the program point where
//     snapshotJointLookup/packJointMats read them today; the render thread
//     cannot free between them.
//
// SLOT LAYOUT (identical to the jointMats buffer packJointMats fills, so the
// resolve's existing globalToSlot[] addressing is unchanged):
//   mats[(slot*NJ + j)*16 .. +16] = the 16 row-major floats of attachment joint
//   j (j indexes the registered attachmentJointIndices order) for packed slot.
//   lids[slot] = that avatar's localId.
//
// FOLDED-IN SHAVE: packJointMats copies with a Haskell forM_ [0..15] peek/poke
// per joint (~49k peek/poke pairs at 85 avatars). publish() does NJ 64-byte
// memcpys per avatar in C++ -- the serializer law, applied where it is free.
//
// RENDER THREAD ONLY. Returns the slot index it published into; writes the
// running slot-exclusion counter to slotReuseNOut when non-null (the number of
// publishes that were pushed off their preferred slot BY THE WORKER'S CLAIM --
// the ring's whole reason to exist, and 0 at a quiet venue where the worker
// releases before the next publish).
//
// ROOT LIFT (contract 3): rootDz[i] is how much higher avatar i's skeleton stands than
// the default body's rule puts it (Haskell twin: Viewer.Avatar.RootLift). It is added to
// the z translation of that avatar's copied joints, so the resolve below, which composes
// an attachment as root + rot * joint, places it at the avatar's own height. A copied
// joint is therefore NOT bit-equal to its wmBuf row unless rootDz[i] == 0.
SCENE_API uint32_t scene_joint_snapshot_publish(
    const uint32_t*     avatarLids,   // n avatar localIds
    const float* const* wmBufs,       // n wmBuf pointers (NULL entry => avatar omitted)
    const float*        rootDz,       // n root lifts in metres (NULL => 0 for all)
    uint32_t            n,            // candidate count (0 is legal)
    uint32_t*           slotReuseNOut);

// WORKER ONLY. Claims the last-published slot for one bundle build. Returns the
// mats base pointer (NULL if nothing has been published yet, or if the bounded
// claim retry did not converge -- both are "no snapshot this build", never a
// torn read). *tokOut is the release token (0xFFFFFFFF => nothing claimed).
// Claiming while a previous claim is outstanding is DELIBERATELY allowed: there
// is exactly one worker, so the overwrite self-heals a claim leaked by an
// exception mid-build.
SCENE_API const float* scene_joint_snapshot_acquire(
    uint32_t*         nOut,     // avatars in the claimed slot
    const uint32_t**  lidsOut,  // the slot's lids array (nOut entries)
    uint32_t*         tokOut);  // release token

// WORKER ONLY. Releases a claim taken by acquire(). Compare-and-swap, so a stale
// token can never clear a newer claim. A no-op for 0xFFFFFFFF.
SCENE_API void scene_joint_snapshot_release(uint32_t tok);

// ---- INTENT PACING (added after the INC-1 cost review) ---------------------
//
// WHY. Measured settled pubMs was 0.33-0.66 ms at 45 avatars (median ~0.42),
// scaling with n -- 2-4x the design's 0.05-0.20 ms estimate, on the render thread,
// buying nothing until INC-3. The dominant term is not the memcpy: it is the
// render-side candidate walk over every nearby object to find the avatars. So the
// fix is not a faster publish, it is FEWER publishes.
//
// MECHANISM. The worker declares intent right after it claims a slot ("I have
// mine; I will want a fresh one for my NEXT build"). The render thread asks
// should_publish() at its publish site and does the whole thing -- candidate walk
// included -- only when the declaration is outstanding. Publish clears it.
//
// This yields EXACTLY ONE publish per worker build:
//   * quiet venue (bundleAge 1): one build per frame => one publish per frame,
//     pacedSkipN stays 0, behaviour identical to eager.
//   * crowd (bundleAge 2-4): one publish per 2-4 frames => the 2-4x cut.
// and it restores the old path's snapshot-at-build-start semantics: the worker's
// snapshot is at most one frame older than its work item, which is the SLICE-2
// one-frame-lag the code already tolerates.
//
// The design's "publish on the frame intent is set, or within one frame after"
// falls out rather than being built: intent set mid-frame f is observed at the
// publish site of f+1 at the latest, because that site runs every frame.
//
// FAIL-SAFE. A claim taken with no intervening publish is NOT an error and NOT a
// torn read -- acquire returns the NEWEST published slot, which is simply one build
// old. The oracle detects that case by pairing (see the Haskell side) rather than
// reporting it as drift.
//
// ⚠ CONSEQUENCE FOR THE SLOT-EXCLUSION WITNESS -- stated, not discovered later.
// Pacing makes exactly ONE publish happen per claim, and acquire always claims the
// then-last-published slot. So the next publish is pushed off that slot by the
// LAST-PUBLISHED exclusion alone, never by the CLAIM: under the paced default the
// ring degenerates to double buffering, only two slots are ever touched, and
// slotReuseN is 0 BY CONSTRUCTION at every venue -- crowd included. The design's
// 1.3c binding ("crowd leg needs slotReuseN > 0") therefore moves to the
// OPENGIRL_JOINTSNAP_EAGER=1 arm, where bundleAge publishes land per build and the
// claim genuinely collides. The third slot is KEPT: it is what makes the eager arm
// safe, it is 1.2 MB, and any future consumer that holds a claim across more than
// one publish needs it back.
//
// RENDER ONLY. Returns 1 if this frame should publish. eager != 0 forces 1
// (OPENGIRL_JOINTSNAP_EAGER=1, the A/B arm that restores every-frame publishing).
// Writes the running paced-skip count through pacedSkipNOut when non-null.
SCENE_API uint32_t scene_joint_snapshot_should_publish(uint32_t  eager,
                                                       uint32_t* pacedSkipNOut);

// WORKER ONLY. Declare that a fresh snapshot will be wanted for the NEXT build.
// Called immediately after acquire(). Idempotent; a plain release-store.
SCENE_API void scene_joint_snapshot_intent(void);

// FROZEN 3 -- the DLL-skew gate, checked in verifySceneSizes (SceneFFI.hs). A DLL
// built before these exports exist fails at LOAD (0xC0000139); a DLL whose
// contract moved reports a different integer HERE, loud at boot rather than
// silently mid-frame with a wrong snapshot. Never re-purpose a retired integer:
// 1 was the pre-pacing contract, 2 the one without root lifts, 3 is this one.
SCENE_API uint32_t scene_joint_snapshot_abi(void);

// SLICE-2 transform resolve (attachments included). Reads the EXACT snapshot
// Haskell holds (`in` = array of `count` ResolveInput — the compact marshal,
// do NOT re-query the live scene; the oracle needs identical inputs). Applies
// angVel (self-excluded by selfUUID) to every non-self object BEFORE the walk
// (reproduces objectsAngVel), then resolves root + normal parent-child AND
// avatar-attachment world transforms, writing OutXform rows.
//
// JOINT BUFFER (the per-frame Haskell->C++ datum, raw mat4 transport — PORT-Q):
//   avatarLids[nAvatars]  : the avatar localId for each packed slot.
//   jointMats[nAvatars * NJ * 16] : per avatar, the NJ joint world-matrices
//     (16 row-major floats each, copied RAW from PaletteEngine's wmBuf — NO
//     matrix->quat decompose on the Haskell side; the C++ decomposes verbatim).
//   The order within an avatar's NJ block matches the registered
//   attachmentJointIndices ordering (globalToSlot[] addressing).
// Only animated-set avatars with a live wmBuf are packed; attachments whose
// avatar/joint is not in the buffer (or whose joint decompose is degenerate)
// fall back to the rest-pose offset (mAnim all-or-nothing — matches Haskell).
//
// HUD / orphan(parent-absent) / depth-capped(>64) objects are SKIPPED.
// Returns the OutXform row count.
SCENE_API uint32_t scene_resolve_transforms(
    const ResolveInput* in,
    uint32_t            count,
    const uint8_t*      selfUUID,    // 16-byte agent UUID (own avatar; angVel-excluded)
    float               angvelTime,  // OpenGirl.hs angvelTime' (monotonic)
    const uint32_t*     avatarLids,  // nAvatars avatar localIds (jointMats addressing)
    const float*        jointMats,   // nAvatars * NJ * 16 floats (row-major joint world mats)
    uint32_t            nAvatars,    // number of packed avatars (0 => rest-pose only)
    OutXform*           out,
    uint32_t            maxOut);

// engine-owned-draw brick #2 SLICE 2: the C++ CULL over CullState::resolvedCull (the
// slice-1 snapshot, read marshal-FREE in the SAME TU). Port of the Haskell
// frustumCull (src/Viewer/SceneResolve.hs:399-425) + the visFP LOD-tier band
// (OpenGirl.hs:6061-6071). For each ResolvedCull entry: the per-plane sphere
// test on (wc, wr) with the LOAD-BEARING wr*1.5 margin, the always-visible
// (own-avatar + direct-attachment) override, and the distance-band LOD tier.
// Fills the internal CullState::thisVis (in-frustum lids) + CullState::thisTier (parallel tiers);
// returns the visible count. The 24 frustum planes are derived ONCE in Haskell
// (extractFrustumPlanes, the SAME derivation the Haskell-side frustumCull oracle
// path consumes) and shipped down, so a last-ULP VP divergence cannot fail the
// EPS=0 set test on margin-straddling objects. NOTHING in the draw path consumes
// the result yet (slice 3 wires the diff + visFP). myAvLid==0 short-circuits the
// always-visible test to false (matches frustumCull's myAvLocalID==0 ⇒ empty).
//
// Plane layout (24 floats = 6 planes × {a,b,c,d}, in the frustumCull order):
//   left, right, bottom, top, near, far  (each as a*x+b*y+c*z+d >= -wr*1.5).
SCENE_API uint32_t scene_cull_and_diff(
    const float* frustumPlanes,  // 24 floats (6 planes × abcd, frustumCull order)
    const float* camPos,         // 3 floats (engine-space camera position; tier distSq)
    float        lodFactor,      // LOD scale (RESERVED — tier bands use fixed consts)
    uint32_t     myAvLid,        // own avatar localId (always-visible; 0 => none)
    uint64_t     tierTransGen);  // RESERVED for slice-3 visFP seed (unused in slice 2)

// Readback for the slice-2 EPS=0 cull oracle: copies the last scene_cull_and_diff
// call's in-frustum lids (lidsOut) + parallel LOD tiers (tiersOut), up to maxOut,
// and returns the actual visible count. Render-thread only; reads g_render.
SCENE_API uint32_t scene_cull_get_vis(
    uint32_t* lidsOut, uint32_t* tiersOut, uint32_t maxOut);

// cullSort RELOCATION INC-1 — cull + nearest-first ORDER over a CALLER-owned
// ResolvedCull array. The engine-side ordering computation (cullOrderCore) is
// written ONCE and SHARES its predicate/key with scene_cull_and_diff's loop
// (cullIsMine / cullInFrustum / cullDistSq, scene_resolve.cpp): there is exactly
// one implementation of the cull, not two to keep in sync.
//
// IN  — rows[n]: the EXISTING 28-byte ResolvedCull struct (no new input struct,
//       no new sizeof guard). Offsets, pack(1):
//         0: localId(4)  4: parentId(4)  8: pcode(1)  9: _pad(3)
//        12: wc[3](12)  24: wr(4)   => 28
//       frustumPlanes: 24 floats (6 planes x abcd, frustumCull order) derived
//       ONCE in Haskell (extractFrustumPlanes) and shipped down — NOT re-derived
//       here, which is why a margin-straddling object cannot fail the oracle.
//       camPos: 3 floats. myAvLid: own avatar localId (0 => no always-visible).
// OUT — orderOut[nVis]: uint32 INDICES into rows[], NEAREST-FIRST. 4 B/row, so
//       the readback is 21x smaller than the 84 B/row OutXform emit and skips
//       nVis columnMajorToM44 un-transposes. The caller already holds the boxed
//       rows; it needs only the permutation.
//
// ORDER — strict TOTAL order on (distSq, inputIndex). Ties broken by input
// position == what a Haskell stable `sortOn d2` produces, so the sequence is
// byte-identical to the Haskell arm WITHOUT stability being part of the contract
// (any later sort swap is a drop-in). Non-finite distSq sorts LAST.
//
// Returns the TRUE nVis. nVis > maxOut => CAP HIT: orderOut is left UNWRITTEN and
// the caller discards + falls back for the frame (never a silent truncation).
// Caller-buffer-only: touches NO file static, so this may be called from the SDB
// worker thread CONCURRENTLY with the render thread's scene_cull_and_diff.
SCENE_API uint32_t scene_cull_order_rows(
    const ResolvedCull* rows,    // caller-owned input rows (28 B each)
    uint32_t            n,       // row count
    const float*        frustumPlanes,  // 24 floats
    const float*        camPos,         // 3 floats
    uint32_t            myAvLid,
    uint32_t*           orderOut,       // caller-owned, >= maxOut uint32s
    uint32_t            maxOut);        // orderOut capacity (elements)

// FROZEN ABI token for scene_cull_order_rows: returns 1. Checked by the Haskell
// verifySceneSizes boot pass so a SKEWED DLL fails LOUD at boot instead of
// silently mid-frame. 1 == the contract documented above; a contract change takes
// the NEXT integer (the QUAD-state rule: never re-purpose an existing value).
SCENE_API uint32_t scene_cull_order_abi(void);

// ============================================================================
// cullSort RELOCATION INC-5 — ENGINE-RESIDENT ROWS (worker-owned CullState).
//
// INC-1..3 shipped the rows down from a HASKELL-owned buffer each frame. INC-4
// gathered the render thread's cull/resolve statics into a CullState struct so a
// SECOND instance could exist. INC-5 creates that instance for the SDB worker and
// moves the row array INTO it: the caller asks for a pointer to the state's own
// storage and writes rows directly there. The rows are engine-resident and
// PERSIST across frames; there is no push and no copy.
//
// ---- THE UPDATE CONTRACT (what a caller must do, per frame) ----------------
//   1. rows = scene_cull_state_rows(st, nRes)      // stable for this frame
//   2. write rows[0 .. nRes)                        // 28-byte ResolvedCull each
//   3. scene_cull_order_state(st, nRes, planes24, cam3, myAvLid,
//                             orderOut, orderLidOut, &lidAsc, maxOut)
// Rows the caller does not write RETAIN their previous-frame contents — that is
// the whole point of residency, and it is what a future DELTA update lane will
// exploit. In THIS increment the caller rewrites all nRes rows every frame and
// reports that honestly as deltaN == nRes; see the arithmetic in
// SceneDoubleBuffer.hs 'cullSortRelocArm' for why a partial rewrite cannot pay at
// a crowd venue with the CURRENT shape of `res` (~84 % of it is avatar-subtree
// rows rebuilt from scratch every frame, and the remaining statics have no
// slot-stable index). NOTHING here forbids the delta lane; it is the substrate
// for it. The invariant a delta caller must maintain is stated once, here:
//
//   RESIDENCY INVARIANT — row i must describe the SAME object as it did on the
//   frame that last wrote it, for every i in [0, nRes) the caller does not
//   rewrite. If the caller's row-index -> object mapping can shift (an insert or
//   a departure that renumbers later rows), it MUST rewrite every shifted row or
//   RESYNC (rewrite all nRes). There is no engine-side check for this: the rows
//   carry no generation, and a stale row is silently plausible. That is why the
//   only shipped caller resyncs unconditionally, every frame.
//
// ---- RESYNC ----------------------------------------------------------------
// A full rewrite of rows[0, nRes) IS the resync; it needs no separate entry
// point. Triggers a caller must honour: (a) any fallback frame (the Haskell arm
// drove, so the resident rows did not advance), (b) a cap hit, (c) an ABI/skew
// bail, (d) a TP / scene reset, (e) any row-index renumbering. The shipped caller
// satisfies all five trivially because it resyncs every frame.
//
// ---- DLL-SKEW DEGRADATION --------------------------------------------------
// Three layers, in order of preference (the INC-1 §5.4 ladder, extended):
//  1. BOOT: scene_cull_state_abi() is a FROZEN 1, checked in the Haskell
//     verifySceneSizes pass. A DLL whose contract moved reports a different
//     integer and the relocation arm DISARMS at boot, loudly. It never runs with
//     a mismatched contract.
//  2. MISSING EXPORT: a DLL built before these symbols exist fails at LOAD with
//     0xC0000139. Loud by construction — and this is why both tracked import libs
//     must be regenerated from the SAME build that adds them.
//  3. PER-FRAME: scene_cull_state_rows returns nullptr (null state, or nRes over
//     the 65536 hard cap), and scene_cull_order_state returns the BAIL SENTINEL
//     0xFFFFFFFF (null state, or n beyond the resident size). The sentinel is
//     deliberately NOT 0: a 0 return would be indistinguishable from a
//     legitimately empty frustum and the caller would ship an empty `visible` as
//     a correct frame. 0xFFFFFFFF exceeds any possible maxOut, so it lands in the
//     caller's existing cap-hit branch — loud WARN, frame discarded, fall back,
//     counted in fbN. (Design §5.4 proposed the ambiguous "nVis == 0 && nRes > 0"
//     rule; a sentinel is strictly better because it cannot collide with a real
//     value.) A SKEWED-BUT-LOADABLE DLL therefore degrades to "the relocation arm
//     never drives a frame" — exactly the pre-INC-2 behaviour, slower and never
//     wrong. It cannot degrade to a wrong permutation: orderOut is left UNWRITTEN
//     on every bail path, and every index the caller reads back is range-checked
//     against nRes before it reaches an unchecked vector read.
// ============================================================================

// Create / destroy a CullState instance. The returned handle is opaque to the
// caller. Touched by exactly ONE thread (its owner); shares zero bytes with the
// render thread's instance. The only process-wide state either instance reads is
// the boot attachment-joint handshake, which is read-only after boot.
SCENE_API void* scene_cull_state_create(void);
SCENE_API void  scene_cull_state_destroy(void* st);

// Pointer to the state's OWN ResolvedCull storage, grown to >= minRows. Grows
// monotonically (never shrinks), so after warm-up there is no allocation and no
// value-init on this path, and the pointer is stable for the frame. Returns null
// if st is null or minRows > 65536 (the same hard cap the caller uses; refusing
// here means a ghost-growth object leak cannot silently reallocate the engine's
// row vector). A null return is a per-frame BAIL, not a skip.
SCENE_API ResolvedCull* scene_cull_state_rows(void* st, uint32_t minRows);

// Rows the state currently has room for (diagnostic; drives residentN=).
SCENE_API uint32_t scene_cull_state_resident(void* st);

// Cull + order over the state's RESIDENT rows [0, n). Binds the SAME TU-local
// cullOrderCore INC-1 proved byte-identical, now to state->resolvedCull, writing
// its scratch into state->thisVis / state->thisVisDist (design §2.1). The
// (distSq, inputIndex) total order is unchanged, so the existing
// [CULLSORT-MT-ORACLE] covers this path with no new oracle code.
//
//   orderOut    — nVis uint32 INDICES into rows[], NEAREST-FIRST.
//   orderLidOut — OPTIONAL, 2*nVis uint32s, INTERLEAVED (lid, rowIndex), in
//                 STRICTLY-ASCENDING LID order. Lets the caller build its
//                 lid-keyed visible index with an O(n) fromDistinctAscList
//                 instead of nVis inserts, and read each lid from this contiguous
//                 array instead of dereferencing a boxed per-object record. Null
//                 to skip the sort entirely.
//   lidAscOut   — OPTIONAL out-flag: 1 iff that lid sequence is STRICTLY
//                 ascending. The caller MUST check it before trusting the
//                 distinct-ascending precondition (SL localIds recycle after
//                 KillObject); 0 => build the index the ordinary way.
//
// Returns the TRUE nVis. nVis > maxOut => CAP HIT: NOTHING is written to either
// out buffer (never a silent truncation). Returns the BAIL SENTINEL 0xFFFFFFFF on
// a null state or an n beyond the resident size — which the caller's cap-hit
// branch already catches, since the sentinel exceeds any maxOut.
//
// SEMANTIC WARNING: on a state driven by THIS call, state->thisVis holds input
// INDICES, not localIds (cullOrderCore's scratch contract). On a state driven by
// scene_cull_and_diff it holds localIds. Never mix the two fillers on one
// instance, and never read an order_state-driven state with a lid-shaped getter.
SCENE_API uint32_t scene_cull_order_state(
    void*        st,
    uint32_t     n,
    const float* frustumPlanes,   // 24 floats
    const float* camPos,          // 3 floats
    uint32_t     myAvLid,
    uint32_t*    orderOut,        // >= maxOut uint32s
    uint32_t*    orderLidOut,     // OPTIONAL, >= 2*maxOut uint32s
    uint32_t*    lidAscOut,       // OPTIONAL, 1 = strictly ascending
    uint32_t     maxOut);

// FROZEN ABI token for the INC-5 state contract above: returns 1. Its OWN token,
// versioned independently of scene_cull_order_abi. Never re-purpose a value.
SCENE_API uint32_t scene_cull_state_abi(void);

// Brick 4 (frameprep): distance-ordered visible readback. After scene_resolve_
// transforms + scene_cull_and_diff for the SAME frame, emit one OutXform per
// in-frustum object (CullState::thisVis) in NEAREST-FIRST order, directly from the state's
// resolvedXform — so the Haskell front-half skips the full `resolved` rebuild + the cull
// re-walk + the Haskell sortOn. std::stable_sort by the captured distSq with the
// EMIT-ORDER tie-break (== Haskell stable sortOn distSq). Returns the TRUE
// visible count; the caller treats count > maxOut as a cap-hit (fall back). Emits
// min(count, maxOut) rows. Render-thread only. Reuses OutXform (84B) — no new
// struct, no sizeof guard needed.
SCENE_API uint32_t scene_resolve_get_ordered_visible(OutXform* out, uint32_t maxOut);

// ============================================================================
// RESOLVE RELOCATION INC-2 — THE SHADOW SURFACE (a worker-owned RESOLVE).
//
// WHAT THIS IS. cullSort INC-4 parameterized every impl on CullState& so a SECOND
// instance could exist; cullSort INC-5 created that instance for the SDB worker
// and moved the CULL rows into it. These exports finish the job for the RESOLVE:
// the worker can now run scene_resolve_transforms against ITS OWN CullState and
// read the nearest-first visible rows back out of it, with g_render untouched.
//
// WHAT IT IS NOT. In INC-2 nothing here drives a frame. The worker runs this in
// SHADOW alongside the Haskell resolve on a sampled cadence, compares, and
// DISCARDS ([RESOLVERELOC-SHADOW]). Like INC-1 it buys nothing and costs
// something; its entire purpose is to MEASURE `E` (the engine resolve itself) so
// that INC-3's go/no-go arithmetic stops being a guess. Anyone reporting an INC-2
// win is measuring noise.
//
// THREAD CONTRACT. The handle passed here must be touched by exactly ONE thread
// (its owner) and must NOT be g_render (the exports refuse it). It shares zero
// bytes with g_render; the only process-wide state it reads is the boot
// attachment-joint handshake, read-only after boot. The joint mats come from the
// INC-1 ring slot the worker CLAIMED — engine-resident memory, never a palette
// wmBuf — so CLAUDE.md's render-thread-frees rule stays satisfied VACUOUSLY.
//
// BAIL SENTINEL. A null (or g_render) state returns 0xFFFFFFFF, NOT 0, for the
// identical reason scene_cull_order_state does: a 0 return is indistinguishable
// from a legitimately empty frame and would be consumed as a correct one.
// 0xFFFFFFFF exceeds any possible maxOut, so it lands in the caller's EXISTING
// cap-hit branch — discard, fall back, counted.
// ============================================================================

// Resolve into the CALLER'S state. Byte-for-byte the scene_resolve_transforms
// contract above — same inputs, same skip set, same emit order, same OutXform
// rows, same st.resolvedCull/st.resolvedXform coupling invariant. The ONLY
// difference is WHICH CullState it fills. Returns the emitted row count, or the
// 0xFFFFFFFF bail sentinel when st is null / is g_render.
SCENE_API uint32_t scene_resolve_transforms_ex(
    void*               st,
    const ResolveInput* in,
    uint32_t            count,
    const uint8_t*      selfUUID,    // 16-byte agent UUID (own avatar; angVel-excluded)
    float               angvelTime,
    const uint32_t*     avatarLids,  // INC-1 claimed-slot lids
    const float*        jointMats,   // INC-1 claimed-slot mats (nAvatars * NJ * 16)
    uint32_t            nAvatars,    // 0 => rest-pose only (a LEGAL snapshot)
    OutXform*           out,
    uint32_t            maxOut);

// Nearest-first visible readback from the CALLER'S state.
//
// ⚠ THIS IS NOT A SIGNATURE-ONLY TWIN of scene_resolve_get_ordered_visible, and
// the difference is the one thing here that must not be got wrong. That export
// reads g_render's thisVis, which scene_cull_and_diff fills with localIds. A
// WORKER state is driven by scene_cull_order_state, whose scratch contract fills
// thisVis with INPUT INDICES into the state's resident rows — the SEMANTIC
// WARNING spelled out in the INC-5 block above. So this variant reads thisVis as
// INDICES and takes each lid from resolvedCull[idx].localId. Pointing the
// lid-shaped export at a worker state would look up index-valued "lids" in
// resolvedXform, miss, and silently emit ZEROED transform rows.
//
// PRECONDITION — in this order, on the SAME state, for the SAME frame:
//   1. scene_resolve_transforms_ex   (fills resolvedCull + resolvedXform)
//   2. scene_cull_order_state        (fills thisVis[INDICES] + thisVisDist)
//   3. this call
//
// ORDER. std::stable_sort over thisVisDist. thisVis is filled in ASCENDING INPUT
// INDEX order, so the stable tie-break IS the input-position tie-break: the same
// strict total order on (distSq, inputIndex) cullOrderCore computes, i.e. exactly
// the permutation scene_cull_order_state just wrote into its orderOut. NaN-safe
// comparator (non-NaN before NaN) for the same stable_sort UB reason as the
// sibling impl.
//
// Returns the TRUE nVis; nVis > maxOut is a CAP HIT (min(nVis,maxOut) rows
// emitted, caller discards the frame). 0xFFFFFFFF if st is null / is g_render.
SCENE_API uint32_t scene_resolve_get_ordered_visible_ex(
    void* st, OutXform* out, uint32_t maxOut);

// The CALLER STATE's resolve freshness generation — the st.resolveGen bumped on
// every scene_resolve_transforms_ex entry, early-outs included. INC-4 gates its
// engine-resident transform read-through on this; INC-2 prints it so "the shadow
// resolve actually ran this sample" is a WITNESSED fact rather than an inference
// drawn from a nonzero row count. 0 when st is null / is g_render.
SCENE_API uint64_t scene_resolve_gen_ex(void* st);

// lane-HPFEED SDBW (2026-11-26), append-only. The HUD CANDIDATE lids of the last
// scene_resolve_transforms_ex into `st`, in input order: a SUPERSET of the rows the Haskell HUD
// resolve accepts (rule and proof at sdbwBuildHudCandidates in scene_resolve.cpp). Returns the
// TRUE total and writes min(total, maxOut). 0xFFFFFFFF = not available: the caller scans itself.
SCENE_API uint32_t scene_resolve_hud_candidates_ex(void* st, uint32_t* outLids, uint32_t maxOut);

// ============================================================================
// RESOLVE RELOCATION INC-4 — THE DRAW BIND. Five exports, one idea.
//
// INC-3 left the draw builder blind. It gates its transform read-through on
// scene_resolve_gen() advancing (draw_builder.cpp:3993), and that gen belongs to
// g_render — which the render thread stopped filling the moment the worker's
// resolve started driving the frame. So since the INC-3 cutover EVERY object has
// been recomputing its transform from the engine-stored rotation while the
// authoritative one sat in the worker's CullState, was un-transposed in Haskell,
// and was re-boxed into 16 boxed Floats per visible row for a consumer that never
// read them. INC-4 deletes that boxing (~280 k allocations/frame at a crowd) and
// points the draw builder at the engine-resident row instead.
//
// The bind is the whole mechanism: the render thread names the (state, gen) the
// bundle it is drawing was published at, and the two exports the draw builder
// ALREADY calls answer against that binding. draw_builder.cpp is untouched.
//
// THE GEN IS THE CROSS-STATE GUARD, NOT A FRESHNESS FIELD. The worker builds the
// next bundle while the render thread draws this one, so the pair is a ping-pong:
// the worker asks scene_resolve_draw_bound_state() and takes the OTHER state.
// Belt and braces, every lookup re-checks the bound state's LIVE resolveGen
// against the bound one, and scene_resolve_transforms_ex bumps that gen ON ENTRY,
// before it clears resolvedXform — so a worker that starts overwriting the bound
// state announces itself before touching a row, and every lookup after that point
// misses and recomputes. A cross-state read cannot be silent, and its failure
// direction is the proven pre-INC-4 path. scene_resolve_bind_stats reports it.
// ============================================================================

// Bind the CullState + generation whose transforms the CURRENT frame is drawn
// against. st == nullptr CLEARS (restores exact pre-INC-4 g_render behaviour for
// that frame: Nothing-bundle frames, worker-bail frames, the =0 opt-out). Passing
// g_render is refused — it would be a no-op that LOOKS armed. Render-thread only.
SCENE_API void scene_resolve_bind_draw_state(void* st, uint64_t gen);

// The currently bound state, for the WORKER's ping-pong pick (take the other).
SCENE_API void* scene_resolve_draw_bound_state(void);

// staleOut = lookups rejected because the bound state's gen had already moved on
// (a writer caught mid-frame — nonzero on a settled leg is INC-4's REVERT
// condition). hitsOut = lookups served from the binding: the direct evidence the
// read-through, not the recompute, is what drew the frame.
SCENE_API void scene_resolve_bind_stats(uint64_t* staleOut, uint64_t* hitsOut);

// Caller-state transform lookup — the _ex twin of scene_resolve_lookup_xform,
// sharing its one body. INC-4's ORACLE reads it: the worker samples the mm it
// just published from its OWN state on its OWN thread and compares it against a
// Haskell buildObjectDrawAnimated recompute at EPS=0. 0 for null / for g_render.
SCENE_API int scene_resolve_lookup_xform_ex(
    void* st, uint32_t localId, float mmOut[16], float wcOut[3], float* wrOut);

// FROZEN 1 — the DLL-skew gate for the five INC-4 exports above. Its OWN token,
// versioned independently of scene_resolve_ex_abi. Never re-purpose.
SCENE_API uint32_t scene_resolve_bind_abi(void);

// FROZEN 1 — the DLL-skew gate for the three _ex exports above, checked in the
// Haskell verifySceneSizes boot pass. Its OWN token, versioned independently of
// scene_cull_order_abi / scene_cull_state_abi / scene_joint_snapshot_abi: sharing
// one would make a change to either contract silently disarm the other. A DLL
// built before these exports exist fails at LOAD (0xC0000139); a DLL whose
// contract moved reports a different integer HERE, loud at boot. Never
// re-purpose a retired integer.
SCENE_API uint32_t scene_resolve_ex_abi(void);

// engine-owned-draw brick #2 SLICE 3: the visFP fingerprint + the membership
// DIFF, both now ENGINE-owned. scene_cull_and_diff (above) additionally:
//   - folds the order-independent u64 visFP over CullState::thisVis
//     (OpenGirl.hs:6189-6217): seed = (u64)visCount ^ tierTransGen; per visible
//     acc ^= (localId*2654435761) ^ (tier*0x9E3779B97F4A7C15). XOR-commutative,
//     so iteration order is irrelevant — bit-exact vs the Haskell foldl'. The
//     seed uses C++'s OWN visCount, so a one-object set difference flips it.
//   - diffs CullState::thisVis against the engine-owned CullState::lastVisible PREV-frame set:
//     entered = thisVis \ lastVis, departed = lastVis \ thisVis, lodChanged =
//     lids in BOTH whose LOD tier flipped. CullState::lastVisible is the engine's single
//     prev-frame owner (replaces the Haskell lastVisibleLIDsRef on the cull lane).
//
// scene_cull_get_delta reads back the diff + returns the visFP. It does NOT swap
// CullState::lastVisible — the GAP-3 swap is a SEPARATE gated call (scene_cull_commit_
// lastvisible) so the swap fires at the EXACT frame position + under the EXACT
// composite predicate the Haskell lastVisibleLIDsRef advance uses (the readback
// is needed early, where v2Delta is consumed; the swap must wait until after the
// departed-Remove pass — splitting them mirrors the Haskell control flow).
SCENE_API uint64_t scene_cull_get_delta(
    uint32_t* enteredOut,    uint32_t* nEntered,
    uint32_t* departedOut,   uint32_t* nDeparted,
    uint32_t* lodChangedOut, uint32_t* nLodChanged,
    uint32_t  maxOut);  // returns the order-independent visFP(u64)

// GAP-3 swap gate (the #1 authority risk): swap CullState::lastVisible := CullState::thisVis ONLY
// when commit != 0. The caller passes the FULLY-EVALUATED Haskell composite
// (retained2Cv2On && (retained2Cv2 || sgRebuilding)) — the IDENTICAL predicate the
// Haskell lastVisibleLIDsRef advance uses (OpenGirl.hs:7478). The engine CANNOT
// re-derive it (retained2Cv2 is a 7-conjunct Haskell expression), so it is passed
// down. Dropping sgRebuilding desyncs on every full-rebuild frame = press-move
// pop-off. ONE prev-frame owner. Render-thread only.
SCENE_API void scene_cull_commit_lastvisible(int commit);

// SLICE 3 — drop the engine-owned prev-frame set (CullState::lastVisible := empty). The
// caller fires this in the SAME breath as the Haskell `writeIORef
// lastVisibleLIDsRef IntSet.empty` resets (TP / scene reset, OpenGirl.hs:5115)
// so the first frame in a new region diffs against an empty set (full rebuild),
// never against stale old-region lids. Render-thread only.
SCENE_API void scene_cull_reset_lastvisible(void);

// SLICE 3 post-TP probe (BLOCKER-2 hardening): the current size of the
// engine-owned prev-frame set CullState::lastVisible. Used by an UN-GATED Haskell probe
// on the first few frames after a TP reset to assert the reset closed the
// stale-prev-set window (CullState::lastVisible == 0 immediately post-reset, before the
// first GAP-3 commit re-fills it). Diagnostic only — no draw depends on it.
SCENE_API uint32_t scene_cull_get_lastvisible_count(void);

// EOD oracle — membership readback of CullState::lastVisible (lids, sorted ascending).
// Returns the TRUE count; caller treats count > maxOut as an oracle-SKIP
// (cap-hit). Diagnostic only — proves CullState::lastVisible == Haskell thisVisLIDs.
SCENE_API uint32_t scene_cull_get_lastvisible(uint32_t* lidsOut, uint32_t maxOut);

/* [ATTORACLE] attachment bugs 1 + 2 (lane B, 2026-09-24) — leg-only diagnostic support (scene_resolve.cpp). */
SCENE_API int scene_attach_num_joints(void);
SCENE_API int scene_attach_joint_gather(const float* wmBuf, float* outSlotMats);
SCENE_API int scene_attach_live_compose(uint32_t lid, uint32_t avatarLid, const float* root7,
                                        const float* slotMats, float* outMM16, float* outPosRotSL7);
/* [ATTLIVE] attachment bugs 1 + 2 FIX (lane B, 2026-09-24): default ON, OPENGIRL_ATTACH_LIVE=0 opts out. Bind each
 * avatar's drawn root (7 floats, SL) + world-matrix buffer for THIS frame; the follow tick composes rigid attachments
 * from them (scene_attach_live_batch), the avatar-rooted lights take their position (scene_attach_live_world_pos). */
SCENE_API void     scene_attach_live_bind(uint32_t frame, const uint32_t* avLids, const float* roots7,
                                          const float* const* wmBufs, uint32_t n);
SCENE_API uint32_t scene_attach_live_batch(uint32_t frame, const uint32_t* ids, uint32_t n, float* outMats,
                                           uint8_t* outOk);
SCENE_API int      scene_attach_live_world_pos(uint32_t frame, uint32_t lid, float* outPosSL3);
/* [GPLT] L1a BATCH-LIVE (lane-HPC, 2026-11-25): default ON, OPENGIRL_GPLT_BATCH=0 opts out (OpenGirl.hs). All n
 * avatar-rooted lights in ONE gather: outOk[i] = 1 exactly where scene_attach_live_world_pos(frame, lids[i]) returns 1,
 * with the same 3 floats at outPosSL3[3i..3i+2]. Returns the ok count. */
SCENE_API uint32_t scene_attach_live_world_pos_batch(uint32_t frame, const uint32_t* lids, uint32_t n,
                                                     float* outPosSL3, uint8_t* outOk);
/* [PETROOT] P1 FIX (lane-PET-B, 2026-11-07): default ON, OPENGIRL_PET_ROOT_LIVE=0 opts out (draw_builder.cpp). The
 * animesh owner-root lids (Viewer.Animesh animeshOwnerLidsRef), handed over change-driven by the 60-frame sweep. The
 * follow tick composes each WORN draw-class owner's skin root from this frame's bind: (lid, column-major mm at unit
 * scale) rows, at most cap; 0 if this frame is not bound. */
SCENE_API void     scene_attach_live_owners_set(const uint32_t* lids, uint32_t n);
SCENE_API uint32_t scene_attach_live_owner_roots(uint32_t frame, uint32_t* outLids, float* outMats, uint32_t cap);

/* lane-HPFEED [FOLLOWGATHER] G1-global (2026-11-28), append-only export. The follow gather-skip's cumulative
 * counters (order: calls hits misses gensDiff idsDiff oCmp oRaced oRowMism oOutMism oNC negTicks negQuiet
 * negRowTrip negOutTrip negNoTarget oCmpHit oMismHit), outMs2 = {missGatherMs, checkMs}, outFlags3 = {on, oracle,
 * negctl}. Returns the counter count (17). Read by draw_builder's [FOLLOWGATHER] line and by one Haskell foreign import,
 * the animesh-anim-selftest --followgather-race mode (app/AnimeshAnimSelftest.hs; M31_LINK_STUB in test/Gate/ffi_stubs.c). */
SCENE_API uint32_t scene_follow_gather_stats(uint64_t* out, uint32_t cap, double* outMs2, uint32_t* outFlags3);

#ifdef __cplusplus
}
#endif
