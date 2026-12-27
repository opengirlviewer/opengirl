// scene_resolve.cpp — C++ world-transform resolve (cpp-scene-graph SLICE 1+2).
// BIT-FOR-BIT port of the Haskell oracle (TransformModel.hs + PrimGeom.hs +
// OpenGirl.hs applyAngVel + Skeleton.hs tables + PaletteEngine decompose).
// Validated by the A/B oracle at EPS=0 (roots+normal) / 1e-4 (attachments).
// Compiled with -ffp-contract=off (see CMakeLists). Render-thread only.
//
// THREE distinct quaternion ops — each ported to match ITS Haskell source:
//  - hamiltonProduct (childWorldTransform worldRot): linear-1.23.3 `*` grouping
//    (D4 — must NOT reuse draw_builder quatMul; even w differs).
//  - rotateVector (childWorldTransform rotatedOffset): LEFT-assoc (D2 — must NOT
//    reuse draw_builder quatRotate which is right-assoc).
//  - applyAngVel dq*baseRot: the explicit OpenGirl.hs:2746-2749 grouping
//    (== draw_builder quatMul grouping — that one IS bit-faithful).
//
// SLICE 2 adds the attachment/joint branch (PrimGeom.hs:186-247): the mAnim
// animated path (composes against the LIVE joint world frame) + the rest-pose
// fallback (mAnim all-or-nothing). renderZ uses the recomputed bodySize
// (D1 — NOT the stale draw_builder constants). Joint mats arrive RAW (row-major
// mat4) and are decomposed to (pos,rot) here verbatim per PaletteEngine.hs:980.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "scene_resolve.h"
#include "scene_resolve_tables.h"
#include "tel_phase.h"     // [TELPHASE R5b] periodic-gate de-clustering (ids 60-89)
#include <cmath>
#include <cstring>
#include <cstdio>
#include <cstdlib>
#include <vector>
#include <unordered_map>
#include <algorithm>
#include <atomic>
#include <cstdint>  // D2: INT32_MAX for the memo need sentinel
#include <chrono>   // JOBSYS-1 phase bracket (steady_clock only; no math, no FP contract exposure)
#include <mutex>    // POPIN: the published self direct-attach set (cullBuildDirectAttach -> draw_builder)

namespace {

using namespace scene_resolve_tables;

using scene_transform::V3;
using scene_transform::Q;
using scene_transform::childWorldTransform;

static inline V3 v3add(V3 a, V3 b) { return {a.x+b.x, a.y+b.y, a.z+b.z}; }
static inline V3 v3scale(float s, V3 v) { return {s*v.x, s*v.y, s*v.z}; }
static inline V3 v3mul(V3 a, V3 b) { return {a.x*b.x, a.y*b.y, a.z*b.z}; }
static inline V3 v3cross(V3 a, V3 b) {
    return {a.y*b.z - a.z*b.y, a.z*b.x - a.x*b.z, a.x*b.y - a.y*b.x};
}

// hamiltonProduct q1*q2 — EXACT linear-1.23.3 Quaternion Num (*) grouping (D4).
// w = s1*s2 - ((x1*x2+y1*y2)+z1*z2); vec = (cross(v1,v2) + s1*^v2) + s2*^v1, left-assoc.
static inline Q hamilton(Q q1, Q q2) {
    float s1=q1.w, x1=q1.x, y1=q1.y, z1=q1.z;
    float s2=q2.w, x2=q2.x, y2=q2.y, z2=q2.z;
    Q r;
    r.w = s1*s2 - ((x1*x2 + y1*y2) + z1*z2);
    r.x = ((y1*z2 - z1*y2) + s1*x2) + s2*x1;
    r.y = ((z1*x2 - x1*z2) + s1*y2) + s2*y1;
    r.z = ((x1*y2 - y1*x2) + s1*z2) + s2*z1;
    return r;
}

// rotateVector — Rodrigues, LEFT-assoc (D2): (v + 2w*(u x v)) + 2*(u x (u x v)).
static inline V3 rotateVectorL(Q q, V3 v) {
    V3 u = {q.x, q.y, q.z};
    V3 uv  = v3cross(u, v);
    V3 uuv = v3cross(u, uv);
    return v3add(v3add(v, v3scale(2.0f * q.w, uv)), v3scale(2.0f, uuv));
}

// childWorldTransform — TransformModel.hs:212-219.
} // anonymous namespace: expose only the composition, keep its math in this TU.
void scene_transform::childWorldTransform(Q parentRot, V3 parentPos, V3 childRelPos, Q childRot,
                                       V3& outPos, Q& outRot) {
    V3 rotated = rotateVectorL(parentRot, childRelPos);
    outPos = v3add(parentPos, rotated);
    outRot = hamilton(parentRot, childRot);
}

namespace {

// slToEngine: SL(x,y,z) -> Engine(-y, z, -x).
static inline V3 slToEngine(V3 sl) { return {-sl.y, sl.z, -sl.x}; }

// buildModelMatrix -> column-major out[16]. Bit-faithful port of
// TransformModel.hs:161-189 (== draw_builder.cpp:241-268, reused exactly).
static void buildModelMatrix(V3 pos, Q rot, V3 scale, float out[16]) {
    float w=rot.w, x=rot.x, y=rot.y, z=rot.z;
    float r00 = 1 - 2*(y*y + z*z), r01 = 2*(x*y - w*z),     r02 = 2*(x*z + w*y);
    float r10 = 2*(x*y + w*z),     r11 = 1 - 2*(x*x + z*z), r12 = 2*(y*z - w*x);
    float r20 = 2*(x*z - w*y),     r21 = 2*(y*z + w*x),     r22 = 1 - 2*(x*x + y*y);
    float sx=scale.x, sy=scale.y, sz=scale.z;
    // transpose -> columns col0=(r00,r10,r20) etc; remap (a,b,c)->(-b,c,-a); scale
    float c0x=(-r10)*sx, c0y=r20*sx, c0z=(-r00)*sx;
    float c1x=(-r11)*sy, c1y=r21*sy, c1z=(-r01)*sy;
    float c2x=(-r12)*sz, c2y=r22*sz, c2z=(-r02)*sz;
    V3 t = slToEngine(pos);
    out[0]=c0x; out[1]=c0y; out[2]=c0z; out[3]=0;
    out[4]=c1x; out[5]=c1y; out[6]=c1z; out[7]=0;
    out[8]=c2x; out[9]=c2y; out[10]=c2z; out[11]=0;
    out[12]=t.x; out[13]=t.y; out[14]=t.z; out[15]=1;
}

static inline uint8_t attachmentIDFromState(uint8_t s) { return (uint8_t)((s >> 4) | (s << 4)); }
static inline bool isHUDAttachment(uint8_t state) {
    uint8_t ap = attachmentIDFromState(state);
    return ap >= 31 && ap <= 38;
}

// RESOLVE RELOCATION INC-1 ring geometry. JS_MAX_AV mirrors OpenGirl.hs's
// scResolveMaxAvatars (512); JS_MAX_NJ is a compile-time ceiling on NJ purely so
// g_slotToGlobal is a plain array -- the ring itself is sized at the REAL NJ the
// boot handshake reports (36), which is what makes it 3.5 MB and not 6 MB.
static const uint32_t JS_SLOTS   = 3;
static const uint32_t JS_MAX_AV  = 512;
static const int      JS_MAX_NJ  = 64;
static const uint32_t JS_TOK_NONE = 0xFFFFFFFFu;

// ---- SLICE-2 joint handshake (set once at boot) + per-frame joint buffer. ----
//
// NJ = number of attachment joints (== length attachmentJointIndices). The
// boot handshake registers the global joint indices; globalToSlot maps a global
// joint index -> its 0..NJ-1 slot in each avatar's jointMats block.
static int   g_numAttachJoints = 0;                 // NJ (0 => rest-pose only)
static int   g_globalToSlot[160];                   // global joint idx -> slot, -1 = absent
static bool  g_globalToSlotInit = false;
// RESOLVE RELOCATION INC-1: the FORWARD map (slot -> global joint idx). The
// pre-INC-1 engine only ever needed globalToSlot, because Haskell's packJointMats
// did the gather; scene_joint_snapshot_publish does the gather in C++, so it needs
// to walk slots in packing order and read the matching global joint out of a wmBuf.
// Filled by the SAME boot handshake, from the SAME array -- no new ordering contract.
static int   g_slotToGlobal[JS_MAX_NJ];             // slot 0..NJ-1 -> global joint idx, -1 = unset

// ---- RESOLVE RELOCATION INC-1: the engine-owned joint snapshot ring. ----
//
// Contract + rationale: scene_resolve.h's INC-1 block. Summary of the invariant
// this code must never break: the render thread writes ONLY slots that are
// neither claimed nor last-published; the worker reads ONLY the slot it claimed.
// Three slots make that always satisfiable. Nothing here is ever freed.
struct JointSnapSlot {
    std::vector<float>    mats;      // JS_MAX_AV * NJ * 16 (row-major, packing order)
    std::vector<uint32_t> lids;      // JS_MAX_AV
    uint32_t              n = 0;     // avatars actually written
};
static JointSnapSlot        g_jsSlots[JS_SLOTS];
static std::atomic<int32_t> g_jsPublished{-1};      // last FULLY-WRITTEN slot (-1 = none yet)
static std::atomic<int32_t> g_jsClaimed{-1};        // the worker's claimed slot (-1 = none)
static int                  g_jsNJ = 0;             // NJ the slots were sized at (0 = unallocated)
static uint32_t             g_jsSlotReuseN = 0;     // render-thread-only: claim-exclusion firings
// INTENT PACING (added after the INC-1 cost review). The worker declares that it
// will want a fresh snapshot for its NEXT build; the render thread publishes only
// on frames where that declaration is outstanding. Initialized to 1 so the FIRST
// frame publishes -- with 0 here the render would never publish, the worker would
// never acquire, and nothing would ever set intent: a boot deadlock.
static std::atomic<int32_t> g_jsIntent{1};
static uint32_t             g_jsPacedSkipN = 0;     // render-thread-only: frames the pacing skipped

// ============================================================================
// CullState — the cull/resolve context. INC-4 of the cullSort relocation.
//
// The fifteen render-thread file statics that used to live here are gathered
// into ONE struct with ONE instance (g_render). Same storage duration, same
// zero-init, same lifetime, reached from exactly the places the statics were
// reached: every export keeps its EXACT signature and forwards to g_render (the
// forwarding block sits at the bottom of the extern "C" section), so the DLL
// surface and the render path are BYTE-INERT. This increment adds no export and
// no behavior; it exists so INC-5 can bind cullOrderCore to ENGINE-RESIDENT rows
// plus a CullState's thisVis/thisVisDist, which needs a SECOND instance of
// exactly this state for the SDB worker. Nothing here becomes worker-accessible
// in INC-4 — g_render is still reached only from the render thread.
//
// DELIBERATELY NOT MOVED — each would be a behavior change, not a mechanical one:
//  - g_numAttachJoints / g_globalToSlot / g_globalToSlotInit (above): the BOOT
//    attachmentJointIndices handshake. Process-wide, read-only after boot; every
//    CullState instance must see the SAME globalToSlot table.
//  - the function-local statics inside cullAndDiffImpl (s_cullHystK,
//    s_cullHystNegctl, s_visFPTierHold, s_visFPTtGen): env-derived config with
//    magic-static LAZY init + a one-shot stderr banner. Keeping them
//    function-local preserves BOTH halves of that semantic — first-call init and
//    exactly ONE banner at the same point in the log, however many CullState
//    instances exist. Hoisting them to namespace scope would move the banner to
//    DLL-load time.
//  - cullOrderCore / scene_cull_order_rows stay file-static-FREE (that is INC-1's
//    worker-thread-safety proof). Do NOT couple them to CullState.
// ============================================================================

// A1 step-1: the AUTHORITATIVE resolved transform for one emitted object.
// mm = column-major 4x4 (== OutXform.mm); wc = engine-space world center; wr =
// world radius — the EXACT values the production Haskell draw path consumes.
struct ResolvedXform { float mm[16]; float wc[3]; float wr; };

// ============================================================================
// JOBSYS-1 2026-08-06 — THE XFORM STORE (Part 2, the largest measured chunk of
// the serial resolve remainder).
//
// WHAT IT REPLACES. `std::unordered_map<uint32_t, ResolvedXform> resolvedXform`,
// which the resolve cleared and refilled with one node-allocating insert per
// emitted object, EVERY call. Microbenchmark with the engine's own clang/allocator
// (scratchpad bench_resolve_maps.cpp, 200 iters):
//
//     n=7435    clear+reserve+7435 inserts  0.804 ms   consumer finds 0.056 ms
//     n=19000   clear+reserve+19000 inserts 2.889 ms   consumer finds 0.177 ms
//
// against a measured `resolveMs` of 1.901 ms mean at n≈7435 (_PARRESOLVE_RESULT
// §6). The map was the single largest item in the ~1.7 ms serial remainder that
// report identified — larger than the phase-1 hash build.
//
// THE SHAPE OF THE WIN IS "WORK NOT USED", NOT "WORK DONE SLOWLY". The dominant
// consumer, sceneResolveOrderedVisibleCore under ByIndex, ALREADY HOLDS THE EMIT
// INDEX (`slot`, an index into st.resolvedCull) and was throwing it away to look
// the row up by localId:
//
//     lid = st.resolvedCull[slot].localId;   // index -> lid
//     auto it = st.resolvedXform.find(lid);  // lid   -> row     <-- round trip
//
// So the whole per-row hash insert existed to serve a lookup whose key was
// derivable by array indexing. Dense rows in EMIT ORDER make that consumer a
// direct index and cost nothing to fill.
//
// WHAT STILL NEEDS A KEY. scene_resolve_lookup_xform(localId) — draw_builder.cpp
// :5024 — is genuinely lid-keyed and external. It is served by a small
// open-addressed, GENERATION-STAMPED index (lid -> row index): clear is O(1) (bump
// the generation), insert is a probe + 12-byte store, and after the first call it
// never allocates. 12-byte slots rather than 84-byte ones so the probe sequence
// stays in cache.
//
//     n=7435    dense rows + flat index + both consumers  0.089 ms   (was 0.860)
//     n=19000   dense rows + flat index + both consumers  0.391 ms   (was 3.066)
//
// WHY IT CANNOT PERTURB BIT-EXACTNESS. Nothing in the tree ITERATES resolvedXform
// — grep gives only find / operator[] / clear / reserve. So bucket order was never
// observable, and swapping the container cannot reorder anything. The stored value
// is memcpy'd in and memcpy'd out unchanged, so no arithmetic is added or removed;
// the -ffp-contract=off per-source property is untouched because no math moved.
//
// THE ONE SEMANTIC DIFFERENCE, AND ITS GUARD. `map[lid] = rx` OVERWRITES on a
// duplicate localId, so a lid-keyed find returns the LAST emitted row for that lid,
// whereas a direct index read returns the row AT that index. The input is a
// Data.Map keyed by localId so duplicates cannot occur — but "cannot occur" is an
// argument, not a measurement. dupN COUNTS them, and when dupN != 0 the ByIndex
// consumer falls back to the lid-keyed probe for that frame, restoring the map's
// exact semantics. So the fast path is correct-by-construction AND the assumption
// is instrumented rather than trusted.
// ============================================================================
struct XformStore {
    struct Slot { uint32_t lid; uint32_t gen; uint32_t idx; };

    std::vector<ResolvedXform> rows;   // EMIT ORDER — rows.size() == n, lockstep with resolvedCull
    std::vector<Slot>          tab;    // power-of-two open-addressed lid -> row index
    uint32_t mask = 0;
    uint32_t gen  = 0;                 // generation stamp; a slot with gen != this is EMPTY
    uint32_t dupN = 0;                 // duplicate-lid inserts THIS call (expected 0, counted anyway)

    // Size the table for `n` upcoming inserts at load factor <= 0.5. Never shrinks
    // (a post-TP sparse frame must not pay a realloc to get back to a dense one).
    // Growing RESETS the generation, which is correct: the new table is all-empty.
    void ensure(size_t n) {
        size_t want = 16;
        while (want < n * 2) want <<= 1;
        if (tab.size() < want) {
            tab.assign(want, Slot{0, 0, 0});
            mask = (uint32_t)(want - 1);
            gen  = 0;
        }
    }
    // O(1) clear. On the 2^32-th call the stamp would alias a live slot, so wrap
    // through an explicit memset — correctness that costs one memset per 4 billion
    // resolves rather than a branch nobody can reach in a leg.
    void beginFrame() {
        rows.clear();
        dupN = 0;
        if (++gen == 0) {
            if (!tab.empty()) std::memset(tab.data(), 0, tab.size() * sizeof(Slot));
            gen = 1;
        }
    }
    static inline uint32_t mix(uint32_t k) {   // splitmix-class finaliser; SL lids are
        k ^= k >> 16; k *= 0x7feb352du;        // dense-ish runs, so the low bits alone
        k ^= k >> 15; k *= 0x846ca68bu;        // would cluster badly under a mask.
        k ^= k >> 16; return k;
    }
    void put(uint32_t lid, uint32_t idx) {
        uint32_t i = mix(lid) & mask;
        for (;;) {
            Slot& s = tab[i];
            if (s.gen != gen) { s.gen = gen; s.lid = lid; s.idx = idx; return; }
            if (s.lid == lid) { s.idx = idx; ++dupN; return; }   // LAST wins == map[] semantics
            i = (i + 1) & mask;
        }
    }
    // -1 == absent. Terminates because ensure() keeps load factor <= 0.5, so an
    // empty slot always exists on the probe path.
    int find(uint32_t lid) const {
        if (tab.empty()) return -1;
        uint32_t i = mix(lid) & mask;
        for (;;) {
            const Slot& s = tab[i];
            if (s.gen != gen) return -1;
            if (s.lid == lid) return (int)s.idx;
            i = (i + 1) & mask;
        }
    }
};

// ============================================================================
// JOBSYS-1 Part 2 — ARM GATES. Both arms ship DEFAULT-ON and are opt-OUT; `=0`
// restores the previous code path VERBATIM (the old statements are still the ones
// that run under the =0 arm — not a re-transcription that could drift), so a
// bisect against this increment is a one-env flip. Defined here rather than beside
// the resolve because the lookup accessors below need them.
// ============================================================================

// Dense rows + gen-stamped lid index instead of unordered_map<lid, ResolvedXform>.
static bool xformFlatOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_RESOLVE_XFORMFLAT");
        return !(v && v[0] == '0');
    }();
    return on;
}

// Reuse the previous call's parentIdx when the (localId, parentId) COLUMNS of the
// input are unchanged — skipping the phase-1 lidIndex build and the phase-2 pass.
static bool hashReuseOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_RESOLVE_HASHREUSE");
        return !(v && v[0] == '0');
    }();
    return on;
}

// Both oracles. Default ON — a staleness/identity oracle that has to be switched on
// is an oracle that was never run.
static bool resolveOracleOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_RESOLVE_R2_ORACLE");
        return !(v && v[0] == '0');
    }();
    return on;
}

// ============================================================================
// D2 — RESOLVE-MEMO (2026-08-12). Serial ancestor memoization over resolveWalk.
//
// WHY. `resolveWalk` (below, ~:770) re-derives every object's ENTIRE ancestor
// chain from scratch, once per object. The census on branch bc435b95
// (_PARRESOLVE_RESULT_2026-08-05.md §3) measured maxDepth=3, 14943 ancestor steps
// for 7725 objects — redundancyFactor 1.934, i.e. 48.3% of all ancestor steps are
// re-derivations of a transform that was already computed in full.
//
// WHY SERIAL. This is the design that SURVIVED both shard refutations (R-SHARD and
// PARRESOLVE-2 S1, _RENDERTHREAD_CAMPAIGN_2026-08-12.md §3 G1). The parallel walk
// is already built and already closed as a placebo-floor win. The memo adds no
// dispatch, no fixed F, no gather copy, no barrier, no ordering contract and no
// contention covariate — and it works on the 4-core box where a shard self-disables.
// ⛔ IT MUST NOT DRIFT INTO A SHARD. draw_builder.cpp:10693-10696 is the banked
//    landmine: "A per-thread memo looks like a free win on a sharded walk. IT IS
//    THE BUG." A thread_local memo under a shard outlives the snapshot it
//    describes. Hence: scratch lives in CullState (below), the flags are cleared at
//    the top of EVERY call, and the memo's lifetime is a strict SUBSET of the
//    `objs` array's. No new threads are created by this increment.
//
// ⛔ THE DEPTH PARAMETER IS THE WHOLE HAZARD, and a naive memo is silently wrong.
//    resolveWalk carries a `depth` budget (RESOLVE_DEPTH = 64). On a chain of 100,
//    the top-level call for node 99 exhausts the budget at node 35 and returns
//    false. A naive memo stores ok=false for node 35 — but node 35's OWN top-level
//    call has a full budget and MUST succeed. The symptom is missing geometry with
//    no crash and no error.
//    THE INVARIANT THAT CLOSES IT (proof in _D2_RESOLVEMEMO_PREREG §4.1):
//        resolveWalk(i, d) succeeds  <=>  need(i) <= d,
//        and when it succeeds its VALUE does not depend on d at all,
//    where need(i) is the least budget at which i resolves (INF if never). So a
//    cached entry is reusable only when `need <= depth`, and a DEPTH-TRUNCATED
//    result is a THIRD state that is never stored and propagates up the unwind so
//    no caller stores either.
//    Cycles need no extra machinery: the retained depth budget terminates them
//    exactly as today, the result is TRUNCATED, and nothing is stored.
//
// Default-ON, opt-OUT. Under =0 the emit loop calls the UNTOUCHED `resolveWalk` —
// the old statements are still the ones that run, not a re-transcription.
// ============================================================================
static bool resolveMemoOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_RESOLVE_MEMO");
        return !(v && v[0] == '0');
    }();
    return on;
}

// NEGCTL: perturb the value returned on EVERY memo HIT. This is the minimal
// detectable defect and the real failure class — a memo hit serving a value the
// walk would not have derived, i.e. the g_skXformMemo stale-hit bug made
// deterministic. It fires IFF the memo fires, so `memoHits > 0 && mism == 0` on
// this arm means the ORACLE is broken (the LG1 precedent: an inert detector that
// its own NEGCTL caught). Never an arm of a timing comparison.
static bool resolveMemoNegctlOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_RESOLVE_MEMO_NEGCTL");
        return v && v[0] == '1';
    }();
    return on;
}

// One cached ancestor result. 32 B, half a cache line, no padding waste.
// `need` = the chain length this value cost, i.e. the least depth budget at which
// it resolves. Stored ONLY for exact results (never for a truncated one).
struct MemoVal { V3 pos; Q rot; int32_t need; };
static constexpr int32_t kMemoNeedInf = INT32_MAX;
// memoFlag values.
enum : uint8_t { MEMO_UNSET = 0, MEMO_OK = 1, MEMO_FAIL = 2 };

struct CullState {
    // ---- engine-owned-draw SLICE 1: per-object cull-input snapshot. ----
    // Stashed inside scene_resolve_transforms' emit loop — one push_back per emitted
    // OutXform row (strictly inside the ++n block), so st.resolvedCull.size() == n and
    // the snapshot domain == the Haskell `resolved` set. The later cull slice reads
    // this marshal-free; nothing consumes it yet except the slice-1 oracle/sanity.
    // Render-thread only (written then read within the SAME frame; never threaded).
    std::vector<ResolvedCull> resolvedCull;

    // ---- engine-owned-draw A1 step-1: the AUTHORITATIVE resolved transform per
    // emitted object, keyed by localId, for the C++ draw builder (draw_builder.cpp)
    // to CONSUME instead of recomputing from the engine-stored (lagged) rotation.
    // The Haskell draw path builds dcModelMatrix = columnMajorToM44 (oxMM),
    // dcWorldCenter = ox.wc, dcWorldRadius = ox.wr. Filled in lock-step with
    // st.resolvedCull inside the emit loop (so its domain == the resolve emit set);
    // cleared on every early-out. The draw builder reading this makes its mm/wc
    // bit-exact vs Haskell on animated movers (closes the A1 fixed-frame-lag
    // divergence). Render-thread only.
    // JOBSYS-1: kept as the OPT-OUT arm only. Under OPENGIRL_RESOLVE_XFORMFLAT=0
    // this is filled and read exactly as before; under the default arm it stays
    // empty and st.xstore answers instead. Both arms are served by the same two
    // accessors (xstoreLookup / the ordered-visible core), so the =0 arm restores
    // the previous behaviour rather than a lookalike transcription of it.
    std::unordered_map<uint32_t, ResolvedXform> resolvedXform;

    // JOBSYS-1 default arm: dense emit-ordered rows + gen-stamped lid index.
    XformStore xstore;

    // MISSION-04: direct attachment roots resolved in this state, carrying the
    // exact joint quaternion read from JointBuf. Default-off diagnostic only.
    std::vector<SceneAttachmentProbe> attachmentProbe;

    // JOBSYS-1 HASHREUSE: the cached TOPOLOGY of the previous call — the localId
    // and parentId COLUMNS of the input, plus the parentIdx array derived from
    // them. parentIdx is a pure function of exactly those two columns (phase 1
    // builds lidIndex from localId, phase 2 resolves parentId through it and
    // nothing else), so an unchanged pair of columns means an unchanged answer.
    // ripout4 measured the marshal buffer WHOLESALE unchanged on 86% of bundles;
    // the topology alone is unchanged at least that often, since pos/rot churn
    // without the id columns moving.
    std::vector<uint32_t> topoLid;       // in[i].localId of the last rebuild
    std::vector<uint32_t> topoPar;       // in[i].parentId of the last rebuild
    std::vector<int>      topoParentIdx; // the derived answer
    bool                  topoValid = false;

    // A1 step-1 FRESHNESS guard: a monotonic generation bumped on EVERY
    // scene_resolve_transforms entry. The draw builder consumes st.resolvedXform
    // ONLY when this gen ADVANCED since its previous build call (i.e. the C++
    // resolve actually ran for the current frame). If the Haskell side opts out of
    // the C++ resolve (OPENGIRL_SCENE_RESOLVE_CPP=0) the gen freezes, the map goes
    // stale, and the draw builder must NOT consume it (SL localIds recycle after
    // KillObject, so a present-but-stale entry could be a DIFFERENT object). This
    // makes the consume correct-by-construction, not correct-by-current-config.
    uint64_t resolveGen = 0;

    // ---- lane-HPFEED SDBW (2026-11-26): HUD candidate lids of the LAST resolve into this state,
    // in INPUT order. Written by sceneResolveTransformsImpl and read by
    // scene_resolve_hud_candidates_ex, both on the thread that owns this state for the build.
    // sdbwHudValid is false after an early-out or under OPENGIRL_SDBW_HUD=0: the caller then scans.
    std::vector<uint32_t> sdbwHudCand;
    bool sdbwHudValid = false;

    // ---- engine-owned-draw SLICE 2: per-frame cull output (in-frustum lids + LOD
    // tiers, parallel arrays). Filled by scene_cull_and_diff over st.resolvedCull;
    // read back by scene_cull_get_vis for the EPS=0 oracle. Render-thread only,
    // written then read within the SAME frame; never threaded. Nothing in the draw
    // path consumes these yet (slice 3 adds the diff/visFP + st.lastVisible).
    std::vector<uint32_t> thisVis;   // in-frustum localIds
    std::vector<uint32_t> thisTier;  // parallel LOD tier per st.thisVis entry
    // Brick 4 (frameprep): parallel distSq per st.thisVis entry, captured at the cull
    // push (the SAME single-precision distSq the LOD tier band computes from
    // rc.wc - camPos). Drives the stable distance sort in
    // scene_resolve_get_ordered_visible — bit-identical to the Haskell sortOn key.
    std::vector<float>    thisVisDist; // parallel distSq per st.thisVis entry

    // ---- cullSort RELOCATION INC-5: lid-ascending permutation scratch. ----
    // Persistent (never shrinks) so scene_cull_order_state does no per-frame
    // allocation. Only ever touched by scene_cull_order_state, i.e. only on the
    // SDB worker's instance — g_render never reaches this member.
    std::vector<uint32_t> lidOrderScratch;

    // ---- engine-owned-draw SLICE 3: visFP + the membership DIFF (engine-owned). ----
    // st.lastVisible = the PREV-frame committed set (lid -> tier), the single
    // engine-owned prev-frame owner that replaces the Haskell lastVisibleLIDsRef
    // on the cull lane. Swapped ONLY by scene_cull_commit_lastvisible(commit!=0) — the
    // GAP-3 swap gate, fired under the IDENTICAL composite the Haskell advance uses.
    // st.entered/st.departed/st.lodChanged = this frame's diff (filled by
    // scene_cull_and_diff, read back by scene_cull_get_delta). st.visFP = the u64
    // fingerprint folded over st.thisVis. Render-thread only; written then read within
    // the SAME frame, never threaded; st.lastVisible read this frame, swapped at frame
    // end (NEVER concurrently — single render thread).
    std::unordered_map<uint32_t, uint32_t> lastVisible;  // prev-frame lid -> tier
    std::vector<uint32_t> entered;     // thisVis \ lastVis
    std::vector<uint32_t> departed;    // lastVis \ thisVis
    std::vector<uint32_t> lodChanged;  // in both, tier flipped
    uint64_t              visFP = 0;   // order-independent visFP over st.thisVis

    // ---- STICKY-VISIBLE DEPARTURE HYSTERESIS (drawCache churn fix, 2026-07-11). ----
    // visFP = f(membership of st.thisVis). ~6 settled-crowd objects sit ON a frustum
    // plane; idle-animation jitter re-crosses the HARD cull threshold every frame ->
    // membership churn -> visFP churn -> ~60% spurious drawCache MISS on a PARKED
    // camera (each miss a ~138ms byte-identical re-emit). BRICK-1's tier-hold already
    // froze the LOD-BAND jitter out of the fingerprint; this freezes the MEMBERSHIP
    // jitter: a frustum-DEPARTED lid that was committed-visible last frame is HELD in
    // st.thisVis for <=K consecutive absent frames (st.absent = lid -> consecutive
    // absent count). Entry is NEVER delayed. Render-thread only (written+read same
    // frame, never threaded). Cleared on TP/scene reset (scene_cull_reset_lastvisible)
    // + every 240th cull frame (self-heal resync). Default-ON opt-OUT:
    // OPENGIRL_CULL_HYST_K=0.
    std::unordered_map<uint32_t, uint32_t> absent;   // held lid -> consecutive absent frames
    uint64_t cullFrame = 0;                          // cull-call counter (mod-240 oracle/resync phase)
    uint64_t stickyHeldCum = 0;                      // cumulative sticky-keep events (funnel)
    uint64_t flickersAbsorbedCum = 0;                // cumulative flickers absorbed (absent reset before >K)

    // ---- D2 RESOLVE-MEMO: the ancestor memo scratch. ----
    // ⛔ HERE, and not in a file static or a thread_local, and that is the whole
    // safety argument. g_render (render thread) and the SDB worker's own CullState
    // resolve CONCURRENTLY — the reason the parresolve lane put ITS scratch here
    // too (see the note above brk:: at the phase bracket). A shared static would be
    // a cross-state race that NO oracle could detect, because the two states have
    // different INPUTS, not different schedules.
    // LIFETIME IS ONE CALL. memoFlag is assign(count, 0)'d at the top of the emit
    // phase, so an entry can never outlive the `objs` array that produced it. That
    // is exactly the property draw_builder.cpp:10693-10696's landmine lacks.
    // Persistent (never shrunk) so a steady-state frame does no allocation — the
    // same discipline lidOrderScratch and topoParentIdx already use.
    std::vector<uint8_t>  memoFlag;   // MEMO_UNSET / MEMO_OK / MEMO_FAIL
    std::vector<MemoVal>  memoVal;    // valid only where memoFlag == MEMO_OK
};

// THE render thread's instance. A namespace-scope object of static storage
// duration: identical zero-init + lifetime to the fifteen statics it replaces.
static CullState g_render;

// ============================================================================
// RESOLVE RELOCATION INC-4 — THE DRAW BIND (the ping-pong read-through).
//
// WHY THIS EXISTS. INC-3 moved the production resolve onto the SDB worker's own
// CullState, so g_render.resolveGen stopped advancing on every DBUF-driven frame
// and the draw builder's `xformFresh` gate (draw_builder.cpp:3993) has been
// permanently FALSE since that cutover: it recomputes every object's transform
// from the engine-stored (lagged) rotation instead of consuming the resolve. The
// transform the frame is actually drawn against therefore lives in the worker's
// state, un-transposed in Haskell and re-boxed into 16 boxed Floats purely so a
// path that never reads it can carry it. INC-4 deletes that boxing and hands the
// draw builder the engine-resident row instead.
//
// HOW. The RENDER thread binds the state identity carried by the bundle it is
// drawing — (statePtr, resolveGen) — and the two EXISTING exports the draw
// builder already calls resolve against that binding instead of g_render. So
// draw_builder.cpp is UNCHANGED: `xformFresh` and scene_resolve_lookup_xform
// keep their exact meaning ("the resolve that produced this frame ran"), and the
// only thing that moved is WHICH state answers.
//
// THE GEN IS NOT A FRESHNESS FIELD HERE — IT IS THE CROSS-STATE GUARD. The
// worker keeps building while the render thread draws, so a two-state ping-pong
// is what keeps the writer off the reader's rows. The bind carries the gen the
// bundle was published at; EVERY lookup re-checks it against the state's LIVE
// resolveGen, and scene_resolve_transforms_ex bumps that gen on ENTRY, BEFORE it
// clears resolvedXform (scene_resolve.cpp `++st.resolveGen` precedes the clear).
// So a worker that starts overwriting the bound state announces itself before it
// touches a single row: every subsequent lookup mismatches, returns 0, and the
// draw builder recomputes — the proven pre-INC-4 path, for the rest of that
// frame. A cross-state read cannot be silent, and the failure direction is the
// old behaviour rather than a torn row. g_bindStale counts it; a nonzero count
// on a settled leg means the ping-pong is too shallow and the increment reverts.
//
// RENDER-THREAD ONLY for the bind + the lookups; the worker's only interaction
// is scene_resolve_draw_bound_state(), which it reads to pick the OTHER state.
// ============================================================================
// ATOMIC because the WORKER reads the pointer (scene_resolve_draw_bound_state) to
// pick a state neither reader can reach, while the RENDER thread writes it once a
// frame. Relaxed is the right order and not a shortcut: nothing is published
// THROUGH this pointer — it carries no ownership and orders no other memory, it
// only tells the worker which state to stay off. The rows it names were published
// by the bundle handoff, which has its own ordering. A worker that reads a
// one-frame-stale value picks a different free state and is still correct; what
// relaxed buys is that the read is not undefined behaviour.
//
// The gen and the two counters are RENDER-THREAD-ONLY (written and read inside
// drawReadState / scene_resolve_bind_stats, both render-side), so they stay plain.
static std::atomic<CullState*> g_drawBindState{nullptr}; // bound state (null = g_render)
static uint64_t   g_drawBindGen   = 0;         // the gen the bundle was published at
static uint64_t   g_bindStale     = 0;         // lookups rejected: bound gen went stale
static uint64_t   g_bindHits      = 0;         // lookups served from the bound state

// The state a lookup should read: the binding when it is still the generation the
// bundle published, else g_render. Counts the rejects so the ring's depth is a
// measured fact and not an assumption.
static inline CullState& drawReadState() {
    CullState* s = g_drawBindState.load(std::memory_order_relaxed);
    if (!s) return g_render;
    if (s->resolveGen != g_drawBindGen) { ++g_bindStale; return g_render; }
    ++g_bindHits;
    return *s;
}

static inline void initGlobalToSlot() {
    if (g_globalToSlotInit) return;
    for (int i = 0; i < 160; ++i) g_globalToSlot[i] = -1;
    g_globalToSlotInit = true;
}

// Live per-frame joint buffer view (passed each resolve call). avatarLid ->
// (jointMats base offset in floats). Built once per resolve from avatarLids.
struct JointBuf {
    const uint32_t* avatarLids;
    const float*    jointMats;   // nAvatars * NJ * 16
    uint32_t        nAvatars;
    int             nj;
    std::unordered_map<uint32_t, uint32_t> lidToSlot;  // avatar lid -> slot 0..nAvatars-1
};

// Decompose a row-major mat4 (16 floats at ptr) into (pos, rot, scale). Verbatim port
// of PaletteEngine.hs:968-1003 — column-norm scale, 1e-6 degenerate cull, the
// 4-branch trace quat-from-matrix. Returns false (=> rest fallback) on degenerate.
// ROW-MAJOR read: tx=ptr[3], m00=ptr[0], m10=ptr[4], m20=ptr[8] (column 0).
/* R93t-APPLIED-v1 census. Plain counters, no allocation, no lock: this function is called per joint
 * per frame, so anything heavier would be a confound. `nan` is the number of NON-FINITE matrices the
 * guard below rejected -- before R93t these were accepted, not rejected, so a non-zero value here is
 * a count of palette poisonings that used to happen. `degenerate` is the finite-but-collapsed case
 * the guard always handled. */
static unsigned long long r93t_nanJointMat = 0;
static unsigned long long r93t_degJointMat = 0;
static unsigned long long r93t_calls = 0;

static bool decomposeJointMat(const float* p, V3& outPos, Q& outRot, V3& outScale) {
    /* R93t POSITIVE CONTROL. A zero [JOINTNAN] count is evidence ONLY if this function was actually
     * called: a probe sitting in an unvisited path reports a clean silence that means nothing. The
     * caller chain is narrow -- jointLookup -> decomposeJointMat, reached only for an ANIMATED
     * attachment with a valid joint index -- so "the path is cold" is a live possibility, not a
     * theoretical one. [JOINTNAN-SUM] therefore prints on the first call and then every 200,000, so
     * `nan=0` can always be read next to `calls=N` instead of being taken on trust. */
    ++r93t_calls;
    if (r93t_calls == 1ull || (r93t_calls % 200000ull) == 0ull) {
        std::printf("[JOINTNAN-SUM] calls=%llu nan=%llu degenerate=%llu\n",
                    r93t_calls, r93t_nanJointMat, r93t_degJointMat);
        std::fflush(stdout);
    }
    float tx = p[3], ty = p[7], tz = p[11];
    float m00 = p[0],  m01 = p[1],  m02 = p[2];
    float m10 = p[4],  m11 = p[5],  m12 = p[6];
    float m20 = p[8],  m21 = p[9],  m22 = p[10];
    float sx = sqrtf(m00*m00 + m10*m10 + m20*m20);
    float sy = sqrtf(m01*m01 + m11*m11 + m21*m21);
    float sz = sqrtf(m02*m02 + m12*m12 + m22*m22);
    /* R93t: NaN-SAFE DEGENERATE CULL. The original `sx < 1.0e-6f` is zero-safe but NaN-UNSAFE --
     * `NaN < 1.0e-6f` is false, so a non-finite matrix was ACCEPTED by the guard whose whole job is to
     * reject matrices it cannot decompose, and became a NaN (pos,rot,scale) in the joint palette.
     * `!(x >= 1e-6f)` is the De Morgan form: same verdict for every finite value (byte-identical
     * behaviour), and it also rejects NaN. See the header of _dc_r93t_jointnan_patch.py for the
     * measured ~3147-sample arm-independent NaN in the normal G-buffer layer that motivates it. */
    if (!(sx >= 1.0e-6f) || !(sy >= 1.0e-6f) || !(sz >= 1.0e-6f)) {
        if (!(std::isfinite(sx) && std::isfinite(sy) && std::isfinite(sz))) {
            if (++r93t_nanJointMat <= 5ull || (r93t_nanJointMat % 1000ull) == 0ull) {
                std::printf("[JOINTNAN] non-finite joint matrix REJECTED n=%llu | colnorm sx=%g sy=%g sz=%g"
                            " | diag m00=%g m11=%g m22=%g | t=(%g,%g,%g)\n",
                            r93t_nanJointMat, (double)sx, (double)sy, (double)sz,
                            (double)m00, (double)m11, (double)m22,
                            (double)tx, (double)ty, (double)tz);
                std::fflush(stdout);
            }
        } else {
            ++r93t_degJointMat;
        }
        return false;
    }
    float r00 = m00/sx, r01 = m01/sy, r02 = m02/sz;
    float r10 = m10/sx, r11 = m11/sy, r12 = m12/sz;
    float r20 = m20/sx, r21 = m21/sy, r22 = m22/sz;
    float tr = r00 + r11 + r22;
    float qw, qx, qy, qz;
    if (tr > 0.0f) {
        float s = sqrtf(tr + 1.0f) * 2.0f;
        qw = 0.25f * s; qx = (r21 - r12)/s; qy = (r02 - r20)/s; qz = (r10 - r01)/s;
    } else if (r00 > r11 && r00 > r22) {
        float s = sqrtf(1.0f + r00 - r11 - r22) * 2.0f;
        qw = (r21 - r12)/s; qx = 0.25f * s; qy = (r01 + r10)/s; qz = (r02 + r20)/s;
    } else if (r11 > r22) {
        float s = sqrtf(1.0f + r11 - r00 - r22) * 2.0f;
        qw = (r02 - r20)/s; qx = (r01 + r10)/s; qy = 0.25f * s; qz = (r12 + r21)/s;
    } else {
        float s = sqrtf(1.0f + r22 - r00 - r11) * 2.0f;
        qw = (r10 - r01)/s; qx = (r02 + r20)/s; qy = (r12 + r21)/s; qz = 0.25f * s;
    }
    outPos = { tx, ty, tz };
    outRot = { qx, qy, qz, qw };
    // Keep the RAW norms above for quaternion normalization so existing rotation
    // bits do not move. Only the newly carried scale is snapped: a matrix whose
    // true scale is unity can accumulate a few norm ULPs after rotation.
    auto unitSnap = [](float s) { return fabsf(s - 1.0f) <= 1.0e-6f ? 1.0f : s; };
    outScale = { unitSnap(sx), unitSnap(sy), unitSnap(sz) };
    return true;
}

// jointLookup(avatarLid, globalJointIdx) -> (pos, rot, scale). Mirrors the Haskell
// JointLookup: returns false if the avatar isn't packed, the joint isn't a
// registered attachment joint, or the decompose is degenerate (=> rest fallback).
static bool jointLookup(const JointBuf& jb, uint32_t avatarLid, int globalJointIdx,
                        V3& outPos, Q& outRot, V3& outScale) {
    if (jb.nj == 0 || globalJointIdx < 0 || globalJointIdx >= 160) return false;
    int slot = g_globalToSlot[globalJointIdx];
    if (slot < 0) return false;
    auto it = jb.lidToSlot.find(avatarLid);
    if (it == jb.lidToSlot.end()) return false;
    uint32_t avSlot = it->second;
    const float* p = jb.jointMats + ((size_t)avSlot * jb.nj + slot) * 16;
    return decomposeJointMat(p, outPos, outRot, outScale);
}

// Flat resolve record parsed from one CSceneObject (the resolve-relevant fields).
struct RObj {
    uint32_t lid;
    uint32_t parentId;
    uint8_t  pcode;
    uint8_t  state;
    uint8_t  petDraw;   // PETS PLACEMENT: a DRAW-class pet root (draw bit, OPENGIRL_ANIMESH_DRAW on); see attachBaseCompose
    V3       pos;
    Q        rot;       // angVel-applied (see pre-pass)
    V3       scale;
    int      parentIdx; // index in the array, or -1 if parent not in set
};

// ---------------------------------------------------------------------------
// [NANHUNT] CATALOG #13 NaN-safety (2026-07-31) — COPY 3 OF 4.
// ---------------------------------------------------------------------------
// The angVel integrator exists in four places: SceneDoubleBuffer.applyAngVelFrom,
// OpenGirl.applyAngVel, here, and draw_builder.cpp. All four carried the same
// NaN-unsafe zero-guard, which is precisely why both resolve arms agreed at
// nanRef=9 nanShd=9 — the bit-faithful C++ port faithfully reproduced the
// poisoning. The FIX must be equally bit-faithful, or the two arms diverge and
// the drift oracle starts reporting our own guard as a difference.
//
// Default-ON; OPENGIRL_NANHUNT_GUARD=0 restores the pre-fix behaviour in all
// four copies (diagnostic-only lever — it re-enables the poison so the original
// detectors can prove themselves).
//
// File-static: no new exported symbol, so the DLL surface is unchanged.
static bool nanhuntGuardOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_NANHUNT_GUARD");
        return !(v && v[0] == '0');
    }();
    return on;
}
static inline bool nhBadF(float x) { return std::isnan(x) || std::isinf(x); }
static std::atomic<uint32_t> g_nanhuntGuardHits{0};
// Counted witness. A silent skip would be a new evidence-eater of exactly the
// class this arc exists to kill, so every refusal is named.
static void nanhuntGuardWitness(const char* site, float avx, float avy,
                                float avz, float speed) {
    uint32_t n = g_nanhuntGuardHits.fetch_add(1, std::memory_order_relaxed);
    if (n < 400) {
        std::fprintf(stderr,
            "[NANHUNT-GUARD] site=%s (scene_resolve.cpp) avx=%g avy=%g avz=%g "
            "speed=%g -> SKIPPED (object keeps its last-good rotation)\n",
            site, avx, avy, avz, speed);
    }
}

// applyAngVel — OpenGirl.hs:2733-2750. dq*baseRot via the explicit (quatMul) grouping.
static inline Q applyAngVel(Q rot, float avx, float avy, float avz, float angvelTime) {
    // (1) NaN-SAFETY FIRST. '== 0.0f' is False for NaN, so without this a
    //     non-finite omega reaches sqrtf/sinf and poisons all four components.
    if (nanhuntGuardOn() &&
        (nhBadF(avx) || nhBadF(avy) || nhBadF(avz) || nhBadF(angvelTime))) {
        nanhuntGuardWitness("angvel", avx, avy, avz, 0.0f);
        return rot;
    }
    if (avx == 0.0f && avy == 0.0f && avz == 0.0f) return rot;
    float speed = sqrtf(avx*avx + avy*avy + avz*avz);
    // (3) DEGENERATE SPEED. avx*avx underflows to 0 for |avx| < ~1.1e-19, so a
    //     tiny non-zero omega passes the zero-guard and divides by zero here
    //     (sinf(0)/0 = NaN). Reachable via the TargetOmega override, which
    //     bypasses the decoder's noise gate. !(speed > 0) is NaN-safe.
    if (nanhuntGuardOn() && !(speed > 0.0f)) {
        nanhuntGuardWitness("angvel-underflow", avx, avy, avz, speed);
        return rot;
    }
    float angle = speed * angvelTime;
    float halfA = angle * 0.5f;
    float s = sinf(halfA) / speed;
    float dqx = avx*s, dqy = avy*s, dqz = avz*s, dqw = cosf(halfA);
    float qx = rot.x, qy = rot.y, qz = rot.z, qw = rot.w;
    Q r;
    r.x = dqw*qx + dqx*qw + dqy*qz - dqz*qy;
    r.y = dqw*qy - dqx*qz + dqy*qw + dqz*qx;
    r.z = dqw*qz + dqx*qy - dqy*qx + dqz*qw;
    r.w = dqw*qw - dqx*qx - dqy*qy - dqz*qz;
    // (4) OUTPUT GUARD — the one that actually closes CATALOG #13, and the
    //     reason guarding inputs alone was not enough. Measured 2026-07-31 at
    //     TestVenue: the specimens arrive with FINITE angvel of absurd magnitude
    //     (avy = -4.7e30), so (1) and (3) both pass, and then avy*avy overflows
    //     float32 inside sqrtf -> speed = inf -> sinf/cosf(inf) = NaN in all
    //     four components at once. Exhaustive by construction: it does not care
    //     where in the arithmetic the poison was born.
    if (nanhuntGuardOn() &&
        (nhBadF(r.x) || nhBadF(r.y) || nhBadF(r.z) || nhBadF(r.w))) {
        nanhuntGuardWitness("angvel-output", avx, avy, avz, speed);
        return rot;
    }
    return r;
}

static constexpr int RESOLVE_DEPTH = 64;   // PrimGeom.hs C7 cap

// ---- D2 walk counters ------------------------------------------------------
// ONE thread_local visit counter, incremented at the top of BOTH walk bodies, and
// snapshotted/zeroed by each caller around its own loop. thread_local for the same
// reason every accumulator in brk:: is: g_render and the SDB worker resolve
// concurrently, and a raced counter is worse than no counter because it still
// prints a number.
// BOTH ARMS PAY IT. It is not a nicety — it is the arm proof (PRIMARY-B): on a
// sampled call the shipped path's own visit count must equal EXACTLY one of the two
// in-call reference counts, and which one it equals is how we know the flag armed.
namespace rmemo {
    static thread_local uint64_t t_visits = 0;   // walk-body entries (incl. top level)
    static thread_local uint64_t t_evals  = 0;   // memo probe MISSES
    static thread_local uint64_t t_hits   = 0;   // memo probe HITS
    static thread_local uint64_t t_trunc  = 0;   // RWM_TRUNC returns (depth cap bound)
    static thread_local bool     t_negctl = false;  // latched per call from the env gate
}

// Resolve the ATTACHMENT branch (PrimGeom.hs:186-247) for object `o` whose
// parent is the avatar `parent`. Returns false (SKIP / no-emit) if the
// attachment point is unknown (attachmentPelvisOffset Nothing). `jb` supplies
// the live joint pose; mAnim is all-or-nothing.
static bool attachmentProbeEnabled() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_ATTACH_PROBE");
        return v && (v[0] == '1' || std::strcmp(v, "true") == 0);
    }();
    return on;
}

// ---------------------------------------------------------------------------
// RUNG D10 (2026-09-15) — SEATED-AVATAR ATTACHMENT RESOLVE.
//
// 'resolveAttachment' reads 'parent.pos' / 'parent.rot' RAW. For a SEATED avatar
// the sim re-parents the agent to the seat prim and its ObjectUpdate Position/
// Rotation are SEAT-RELATIVE (a tiny offset, e.g. (0, 0.57, 0.48)) — so every
// attachment of a seated avatar resolved to ~region-origin, hundreds of metres
// from where the avatar actually is. The avatar ROOT itself resolved correctly,
// because it is not an attachment and therefore took the normal parent-child
// branch and composed through the seat. The two halves disagreed, and the
// consequence is a frustum cull: the root survives, EVERY part of the avatar is
// culled at the origin, and the avatar never reaches a draw call at all.
//
// This is the SAME defect 'Viewer.Frame.DrawLoop.seatCorrectAvatarRoot'
// (src/Viewer/Frame/DrawLoop.hs:298) already fixes on the Haskell body-skin feed
// — "seated avatars render as bubbles" — and that function's own doc comment
// asserts it is bringing the body path "into agreement with the object path
// scene_resolve.cpp resolveWalk". That assertion was FALSE: resolveWalk hands
// attachments to resolveAttachment, which never resolved the seated root. The
// object path was the half that was wrong. Fixing it here is what actually makes
// the claim true.
//
// The compose is the identical operation: resolve the avatar root's WORLD
// transform through the parent chain, then feed THAT as the attachment parent.
// A STANDING avatar (parent.parentId == 0) takes no new work and is
// byte-identical, so the whole change is inert on the common case.
//
// Default-ON, opt-OUT with OPENGIRL_SEAT_ATTACH_FIX=0 (the =0 arm is today's
// behaviour verbatim, so the A/B is one binary one flag apart). File-static: no
// new exported symbol, the DLL surface is unchanged.
static bool seatAttachFixEnabled() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_SEAT_ATTACH_FIX");
        return !(v && v[0] == '0' && v[1] == '\0');
    }();
    return on;
}

// ---------------------------------------------------------------------------
// ROOT LIFT (lane-AVATAR 2026-12-22): every avatar stands at its own height. The rule is Viewer.Avatar.RootLift
// (Haskell). Two pieces of it live here: an avatar seated on an object gets no standing lift (below), and each
// avatar's own number arrives inside the joints' z (scene_joint_snapshot_publish). Default ON;
// OPENGIRL_ROOT_LIFT=0 = the old picture, bit for bit (the Haskell side then sends 0 for everybody).
static bool rootLiftOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_ROOT_LIFT");
        return !(v && v[0] == '0' && v[1] == '\0');
    }();
    return on;
}

// ---------------------------------------------------------------------------
// ATTACH BASE ORDER (lane-PET-B 2026-11-06; PETS PLACEMENT 2026-11-05 did it for DRAW-class pets only). Twin of the
// PrimGeom.hs attachment branch's pointFrame case. EVERY attachment root on a point WITH a base rotation in our table
// (1 Chest / 2 Skull / 9 Spine) composes in the attach point's frame, joint -> base -> local:
//   wRot = jointWorldRot * base * localRot,  wPos = jointWorldPos + jointWorldRot * (base * localPos)
// (public LSL docs: an attachment root's local position and rotation are relative to its attach point; the public
// Animesh guide says the same of a worn pet's skeleton root). Until 11-06 every non-pet root put the base on the LEFT
// and did not rotate its offset by it, which displaced rigid items on these points: the 11-06 A/B (Envy LOOK) put a
// 141-prim hair back on its wearer's head (centroid 47 mm right / 60 mm back -> centred) and a pair of glasses back
// on the eyes, with no judgeable item worse. Rigged prims are skinned, so the order moves only rigid prims.
// Default ON; OPENGIRL_ATTACH_BASE_ORDER=0 opts out = the 11-05 rule (DRAW-class pets only), bit-identical.
// Shared by resolveAttachment (both walks + the probe), attachLiveWalk ([ATTORACLE]) and attachLiveRootFromBound
// ([ATTLIVE]), so the four composes cannot drift.
static bool attachBaseOrderEnabled() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_ATTACH_BASE_ORDER");
        return !(v && v[0] == '0' && v[1] == '\0');
    }();
    return on;
}
static inline bool attachBaseCompose(const RotEntry& br, bool petDraw, Q jointWorldRot, V3 jointWorldPos,
                                     V3 localPos, Q localRot, V3& outPos, Q& outRot) {
    if (!br.has || !(petDraw || attachBaseOrderEnabled())) return false;
    const Q baseRot = { br.x, br.y, br.z, br.w };
    childWorldTransform(hamilton(jointWorldRot, baseRot), jointWorldPos, localPos, localRot, outPos, outRot);
    return true;
}

static bool resolveAttachment(const RObj& o, const RObj& parent, uint32_t avatarLid,
                              const JointBuf& jb, V3& outPos, Q& outRot,
                              SceneAttachmentProbe* probe = nullptr) {
    uint8_t attachID = attachmentIDFromState(o.state);
    if (attachID > MAX_ATTACH_ID) return false;
    const OffEntry& off = ATTACH_PELVIS_OFFSET[attachID];
    if (!off.has) return false;   // unknown attachment point -> Nothing (skip)

    Q avatarRot = parent.rot;
    // renderZ = parent.posZ - 0.5*bodySize + pelvisToFoot  (D1: recomputed exprs). ROOT LIFT: an avatar
    // seated on an object has no standing part, its position is its root (PrimGeom.hs renderZ, same rule).
    const bool onSeat = rootLiftOn() && parent.parentId != 0;
    float renderZ = onSeat ? parent.pos.z : parent.pos.z - 0.5f * bodySize() + pelvisToFoot();
    V3 renderRootPos = { parent.pos.x, parent.pos.y, renderZ };
    Q identityRot = { 0.0f, 0.0f, 0.0f, 1.0f };

    // mAnim all-or-nothing: needs attachmentJointIndex AND jointLookup AND
    // attachmentJointLocalOffset all present.
    int jointIdx = ATTACH_JOINT_IDX[attachID];          // global joint index or -1
    bool hasLocalOff = ATTACH_LOCAL_OFFSET_HAS[attachID] != 0;
    V3 animPos, animScale, jointWorldPos; Q animRot, jointWorldRot;
    bool anim = false;
    if (jointIdx >= 0 && hasLocalOff) {
        if (jointLookup(jb, avatarLid, jointIdx, animPos, animRot, animScale)) {
            if (probe) {
                probe->animated = 1;
                probe->jointPos[0] = animPos.x; probe->jointPos[1] = animPos.y;
                probe->jointPos[2] = animPos.z;
                probe->jointRot[0] = animRot.x; probe->jointRot[1] = animRot.y;
                probe->jointRot[2] = animRot.z; probe->jointRot[3] = animRot.w;
            }
            // The table is rest-derived joint-local space. Carry the live joint's
            // per-axis scale into that vector before applying the existing rotation.
            V3 localOffRaw = { ATTACH_LOCAL_OFFSET[attachID][0],
                               ATTACH_LOCAL_OFFSET[attachID][1],
                               ATTACH_LOCAL_OFFSET[attachID][2] };
            V3 localOff = v3mul(animScale, localOffRaw);
            // attachPelvisPos = childWorldTransform(animRot, animPos, localOff, identity).pos
            //                 = animPos + rotateVector(animRot, localOff)
            V3 attachPelvisPos; Q ignoreRot;
            childWorldTransform(animRot, animPos, localOff, identityRot,
                                attachPelvisPos, ignoreRot);
            // (jointWorldPos, jointWorldRot) =
            //   childWorldTransform(avatarRot, renderRootPos, attachPelvisPos, animRot)
            // parent-rot of the FINAL compose = jointWorldRot = animRot (NOT avatarRot)!
            childWorldTransform(avatarRot, renderRootPos, attachPelvisPos, animRot,
                                jointWorldPos, jointWorldRot);
            anim = true;
        }
    }
    if (!anim) {
        // REST fallback: childWorldTransform(avatarRot, renderRootPos, pelvisOff, identity).
        V3 pelvisOff = { off.x, off.y, off.z };
        childWorldTransform(avatarRot, renderRootPos, pelvisOff, identityRot,
                            jointWorldPos, jointWorldRot);
    }

    V3 wPos; Q wRot;
    const RotEntry& br = ATTACH_PELVIS_ROT[attachID];
    if (!attachBaseCompose(br, o.petDraw != 0, jointWorldRot, jointWorldPos, o.pos, o.rot, wPos, wRot)) {
        // BOTH paths: (wPos, wRot0) = childWorldTransform(jointWorldRot, jointWorldPos, soPos, soRot)
        Q wRot0;
        childWorldTransform(jointWorldRot, jointWorldPos, o.pos, o.rot, wPos, wRot0);

        // Per-attachment base rotation composed ON LEFT via hamilton.
        if (br.has) {
            Q baseRot = { br.x, br.y, br.z, br.w };
            wRot = hamilton(baseRot, wRot0);
        } else {
            wRot = wRot0;
        }
    }
    outPos = wPos;
    outRot = wRot;
    if (probe) {
        probe->localId = o.lid;
        probe->avatarLocalId = avatarLid;
        probe->attachId = attachID;
        probe->_pad[0] = 0; probe->_pad[1] = 0;
        probe->resolvedRot[0] = wRot.x; probe->resolvedRot[1] = wRot.y;
        probe->resolvedRot[2] = wRot.z; probe->resolvedRot[3] = wRot.w;
        probe->avatarRot[0] = avatarRot.x; probe->avatarRot[1] = avatarRot.y;
        probe->avatarRot[2] = avatarRot.z; probe->avatarRot[3] = avatarRot.w;
    }
    return true;
}

// Recursive world-transform resolve. Replicates resolveWorldTransformAnimatedGo
// (PrimGeom.hs:175-253), now INCLUDING the attachment branch (SLICE 2).
// Returns false to SKIP (no OutXform row emitted).
//
// ★ D2 PAIRING NOTICE. This function is KEPT VERBATIM (one counter line aside): it
// is the OPENGIRL_RESOLVE_MEMO=0 arm, and it is the reference implementation the
// [RESOLVEMEMO-ORACLE] compares against. `resolveWalkMemo` immediately below is its
// memoized twin. THE TWO ARE A PAIR: an edit to one that is not mirrored in the
// other is a value divergence, and the always-on oracle will fire on the next
// sampled call. Do not "simplify" them into one body — the =0 arm must be the OLD
// STATEMENTS, not a re-transcription of them (the JOBSYS-1 rule stated in-file
// above the phase bracket). See _D2_RESOLVEMEMO_PREREG_2026-08-12.md §4.3.
static bool resolveWalk(const std::vector<RObj>& objs, int i, int depth,
                        const JointBuf& jb, V3& outPos, Q& outRot) {
    ++rmemo::t_visits;                                                      // D2 instrument (both arms)
    const RObj& o = objs[i];
    if (o.parentId == 0) { outPos = o.pos; outRot = o.rot; return true; }   // root
    if (depth <= 0) return false;                                           // depth cap
    if (isHUDAttachment(o.state)) return false;                             // HUD: skip 3D
    int pi = o.parentIdx;
    if (pi < 0) return false;                                               // orphan: parent absent
    const RObj& parent = objs[pi];
    if (isHUDAttachment(parent.state)) return false;                        // child of HUD: skip
    if (o.state > 0 && parent.pcode == 47) {                                // ATTACHMENT on avatar
        // D10: a SEATED avatar's own pos/rot are seat-relative — compose its
        // world transform first, else every part lands at ~region origin.
        if (seatAttachFixEnabled() && parent.parentId != 0) {
            V3 apos; Q arot;
            if (!resolveWalk(objs, pi, depth - 1, jb, apos, arot)) return false;
            RObj seatedAv = parent; seatedAv.pos = apos; seatedAv.rot = arot;
            return resolveAttachment(o, seatedAv, parent.lid, jb, outPos, outRot);
        }
        return resolveAttachment(o, parent, parent.lid, jb, outPos, outRot);
    }
    // normal parent-child
    V3 pPos; Q pRot;
    if (!resolveWalk(objs, pi, depth - 1, jb, pPos, pRot)) return false;
    childWorldTransform(pRot, pPos, o.pos, o.rot, outPos, outRot);
    return true;
}

// ---------------------------------------------------------------------------
// D2 — the memoized twin. Same branch order, same arithmetic, same recursion
// bound; the ONLY differences are the probe at the top, the stores, and the
// TRUNCATED third state.
//
// Returns RWM_OK / RWM_FAIL / RWM_TRUNC:
//   RWM_OK    — resolved; *outPos/*outRot valid, outNeed = exact chain length.
//   RWM_FAIL  — STRUCTURALLY unresolvable (root-less HUD, orphan, HUD parent,
//               unknown attachment point, or an ancestor that is). Depth-INDEPENDENT,
//               therefore safe to cache as need = INF.
//   RWM_TRUNC — the DEPTH BUDGET ran out (or a cached entry's `need` exceeds the
//               remaining budget). ⛔ DEPTH-DEPENDENT, therefore NOT CACHEABLE, and
//               it propagates so no caller caches either. This one line is what
//               keeps a >64-deep chain from poisoning its own ancestors' entries.
// The caller maps {RWM_OK -> emit, anything else -> skip}, which is exactly the
// boolean resolveWalk returns (proof: PREREG §4.1).
// ---------------------------------------------------------------------------
enum RWM : int { RWM_FAIL = 0, RWM_OK = 1, RWM_TRUNC = 2 };

static RWM resolveWalkMemo(const std::vector<RObj>& objs, int i, int depth,
                           const JointBuf& jb,
                           uint8_t* memoFlag, MemoVal* memoVal,
                           V3& outPos, Q& outRot, int32_t& outNeed) {
    ++rmemo::t_visits;                                                      // D2 instrument (both arms)
    // ---- the probe --------------------------------------------------------
    if (memoFlag[i] != MEMO_UNSET) {
        ++rmemo::t_hits;
        if (memoFlag[i] == MEMO_FAIL) { outNeed = kMemoNeedInf; return RWM_FAIL; }
        const MemoVal& mv = memoVal[i];
        // The depth gate. Legacy would have recursed and hit the cap; same answer,
        // reached without walking, and deliberately NOT cached by the caller.
        if (mv.need > depth) { ++rmemo::t_trunc; return RWM_TRUNC; }
        outPos = mv.pos; outRot = mv.rot; outNeed = mv.need;
        // NEGCTL: every hit is perturbed, so the oracle MUST see it whenever the
        // memo fires at all. Placed on the hit path only, so it is exactly the
        // "cache served a wrong value" failure and nothing else.
        if (rmemo::t_negctl) outPos.x += 1.0f;
        return RWM_OK;
    }
    ++rmemo::t_evals;
    const RObj& o = objs[i];
    if (o.parentId == 0) {                                                  // root
        outPos = o.pos; outRot = o.rot; outNeed = 0;
        memoVal[i] = { outPos, outRot, 0 }; memoFlag[i] = MEMO_OK;
        return RWM_OK;
    }
    if (depth <= 0) { ++rmemo::t_trunc; return RWM_TRUNC; }                 // depth cap — NO STORE
    if (isHUDAttachment(o.state)) {                                         // HUD: skip 3D
        memoFlag[i] = MEMO_FAIL; outNeed = kMemoNeedInf; return RWM_FAIL;
    }
    int pi = o.parentIdx;
    if (pi < 0) {                                                           // orphan: parent absent
        memoFlag[i] = MEMO_FAIL; outNeed = kMemoNeedInf; return RWM_FAIL;
    }
    const RObj& parent = objs[pi];
    if (isHUDAttachment(parent.state)) {                                    // child of HUD: skip
        memoFlag[i] = MEMO_FAIL; outNeed = kMemoNeedInf; return RWM_FAIL;
    }
    if (o.state > 0 && parent.pcode == 47) {                                // ATTACHMENT on avatar
        // D10 (memo arm): same seated compose. ⚠ The branch is TERMINAL only for
        // a STANDING avatar; once the seated root is walked it costs the parent's
        // chain too, so 'need' must carry that or a deeper caller could be served
        // a cached OK it should have TRUNCated. avNeed stays 0 on the standing
        // path, so 'need' is still exactly 1 there and the store is unchanged.
        const RObj* avp = &parent;
        RObj seatedAv;
        int32_t avNeed = 0;
        if (seatAttachFixEnabled() && parent.parentId != 0) {
            V3 apos; Q arot; int32_t an = 0;
            RWM ar = resolveWalkMemo(objs, pi, depth - 1, jb, memoFlag, memoVal,
                                     apos, arot, an);
            if (ar == RWM_TRUNC) return RWM_TRUNC;                          // ⛔ NO STORE, propagate
            if (ar == RWM_FAIL) { memoFlag[i] = MEMO_FAIL; outNeed = kMemoNeedInf; return RWM_FAIL; }
            seatedAv = parent; seatedAv.pos = apos; seatedAv.rot = arot;
            avp = &seatedAv; avNeed = an;
        }
        if (resolveAttachment(o, *avp, parent.lid, jb, outPos, outRot)) {
            outNeed = avNeed + 1;               // standing: exactly one level, as before
            memoVal[i] = { outPos, outRot, outNeed }; memoFlag[i] = MEMO_OK;
            return RWM_OK;
        }
        memoFlag[i] = MEMO_FAIL; outNeed = kMemoNeedInf; return RWM_FAIL;
    }
    // normal parent-child
    V3 pPos; Q pRot; int32_t pNeed = 0;
    RWM r = resolveWalkMemo(objs, pi, depth - 1, jb, memoFlag, memoVal, pPos, pRot, pNeed);
    if (r == RWM_TRUNC) return RWM_TRUNC;                                   // ⛔ NO STORE, propagate
    if (r == RWM_FAIL)  { memoFlag[i] = MEMO_FAIL; outNeed = kMemoNeedInf; return RWM_FAIL; }
    childWorldTransform(pRot, pPos, o.pos, o.rot, outPos, outRot);
    outNeed = pNeed + 1;
    memoVal[i] = { outPos, outRot, outNeed }; memoFlag[i] = MEMO_OK;
    return RWM_OK;
}

} // anon namespace

extern "C" {

SCENE_API uint32_t scene_resolve_sizeof_outxform(void) { return (uint32_t)sizeof(OutXform); }

SCENE_API uint32_t scene_resolve_sizeof_resolveinput(void) { return (uint32_t)sizeof(ResolveInput); }

SCENE_API uint32_t scene_resolve_sizeof_resolvedcull(void) { return (uint32_t)sizeof(ResolvedCull); }

// Copy the last resolve's cull snapshot out (slice-1 EPS=0 readback oracle, C1).
static uint32_t sceneResolveGetCullImpl(CullState& st, ResolvedCull* out, uint32_t maxOut) {
    uint32_t n = (uint32_t)st.resolvedCull.size();
    if (out && maxOut > 0) {
        uint32_t cnt = (n < maxOut) ? n : maxOut;
        std::memcpy(out, st.resolvedCull.data(), (size_t)cnt * sizeof(ResolvedCull));
    }
    return n;
}

// engine-owned-draw A1 step-1: look up the AUTHORITATIVE resolved transform for
// `localId` from the LAST scene_resolve_transforms call. Returns 1 + fills
// mmOut (column-major 16) / wcOut (3) / *wrOut when present, else 0 (the caller
// falls back to recompute). Lets the C++ draw builder (draw_builder.cpp) consume
// the SAME transform the production Haskell path consumes — bit-exact on movers.
// Render-thread only (reads the file-static st.resolvedXform, never threaded).
static int sceneResolveLookupXformImpl(CullState& st,
    uint32_t localId, float mmOut[16], float wcOut[3], float* wrOut) {
    // JOBSYS-1: THIS is the consumer that genuinely needs a key — draw_builder.cpp
    // :5024 arrives with a localId and nothing else. It is served by the flat
    // store's probe (one mix + a linear walk at load factor <= 0.5). The =0 arm
    // reads the untouched unordered_map, which is empty under the default arm, so
    // the two can never both answer.
    const ResolvedXform* rxp = nullptr;
    if (xformFlatOn()) {
        const int i = st.xstore.find(localId);
        if (i < 0 || (size_t)i >= st.xstore.rows.size()) return 0;
        rxp = &st.xstore.rows[(size_t)i];
    } else {
        auto it = st.resolvedXform.find(localId);
        if (it == st.resolvedXform.end()) return 0;
        rxp = &it->second;
    }
    const ResolvedXform& rx = *rxp;
    if (mmOut) std::memcpy(mmOut, rx.mm, sizeof(rx.mm));
    if (wcOut) { wcOut[0] = rx.wc[0]; wcOut[1] = rx.wc[1]; wcOut[2] = rx.wc[2]; }
    if (wrOut) *wrOut = rx.wr;
    return 1;
}

static const float* sceneResolveLookupXformMatrixImpl(CullState& st,
                                                       uint32_t localId) {
    if (xformFlatOn()) {
        const int i = st.xstore.find(localId);
        if (i < 0 || (size_t)i >= st.xstore.rows.size()) return nullptr;
        return st.xstore.rows[(size_t)i].mm;
    }
    auto it = st.resolvedXform.find(localId);
    return it == st.resolvedXform.end() ? nullptr : it->second.mm;
}

// A1 step-1 freshness gen — bumped on every scene_resolve_transforms entry. The
// draw builder consumes st.resolvedXform only when this advanced since its last
// build (i.e. the C++ resolve ran for the current frame). See st.resolveGen.
static uint64_t sceneResolveGenImpl(CullState& st) { return st.resolveGen; }

// ============================================================================
// THE CULL PREDICATE — ONE implementation, two callers.
//
// cullSort-relocation INC-1 factored these three helpers OUT of the
// scene_cull_and_diff loop below so the new worker-facing entry point
// (cullOrderCore / scene_cull_order_rows) consumes the SAME code rather than a
// second copy. A duplicate predicate would be a second thing to keep bit-
// identical with the Haskell reference (SceneDoubleBuffer.hs cullChunk `keep`
// / `isMine` / entD2), and the EPS=0 oracle cannot detect a copy that drifts on
// a path it does not exercise.
//
// -ffp-contract=off (engine/CMakeLists.txt) is LOAD-BEARING on all three: an FMA
// contraction of a*cx + b*cy flips the last ULP against GHC's separate mul+add
// and breaks the byte-identity oracle on a margin-straddling object or a tied
// distance. Do not move them to a TU without that flag.
// ============================================================================

// directAttach = { localId | parentId == myAvLid } over the row array.
// == the Haskell mkCullCtxWith `attachSet` scan (SceneDoubleBuffer.hs:2149-2155),
// including the myAvLid==0 short-circuit to the empty set.
// POPIN (lane E 2026-10-01, Envy [84bb1f]): the draw-side frustum gates (draw_builder.cpp: the NR build's always-visible
// test and the C2 membership query) exempted only DIRECT children of the self avatar, while this cull also exempts the LINK
// CHILDREN of self's direct attachments (cullIsMine). A self link child walked while off-frustum was therefore culled by the
// draw side, zero-emit removed, and -- never departing this cull -- never re-entered until its resync tick (owner: sunglasses
// pop in after looking away). The draw side now asks for the SAME set: each build of it publishes the self direct-attach lids
// (sorted) under a small mutex; draw_builder copies it once per build (immutable local; FRUSTWALK-MT readers are safe).
// PIN_SEQ(cull -> build): the cull runs before the build in the frame; a copy taken by a build is that frame's set.
extern "C++" {
static std::mutex            g_popinSelfDAMu;
static std::vector<uint32_t> g_popinSelfDA;      /* sorted lids with parentId == myAvLid, last cull */
static uint32_t              g_popinSelfDAAv = 0; /* the myAvLid that set was built for (0 = none) */
static void popinPublishSelfDA(const std::unordered_map<uint32_t, char>& da, uint32_t myAvLid) {
    std::vector<uint32_t> v; v.reserve(da.size());
    for (const auto& kv : da) v.push_back(kv.first);
    std::sort(v.begin(), v.end());
    std::lock_guard<std::mutex> lk(g_popinSelfDAMu);
    g_popinSelfDA.swap(v);
    g_popinSelfDAAv = myAvLid;
}
/* C++ linkage, used by draw_builder.cpp (same DLL). */
void scene_cull_self_direct_attach(std::vector<uint32_t>& out, uint32_t& myAvLidOut) {
    std::lock_guard<std::mutex> lk(g_popinSelfDAMu);
    out = g_popinSelfDA;
    myAvLidOut = g_popinSelfDAAv;
}
}  // extern "C++"

static inline void cullBuildDirectAttach(
    const ResolvedCull* rows, uint32_t n, uint32_t myAvLid,
    std::unordered_map<uint32_t, char>& out)
{
    out.clear();
    if (myAvLid == 0) { popinPublishSelfDA(out, 0); return; }      // frustumCull myAvLocalID==0 => Set.empty
    out.reserve((size_t)n * 2);
    for (uint32_t i = 0; i < n; ++i) {
        if (rows[i].parentId == myAvLid) out.emplace(rows[i].localId, (char)1);
    }
    popinPublishSelfDA(out, myAvLid);
}

// isMyAvatarOrAttach (SceneResolve.hs:417-420 / cullChunk `isMine`): myAvLid/=0
// AND (lid==myAvLid || parentId==myAvLid || directAttach has parentId).
static inline bool cullIsMine(
    const ResolvedCull& rc, uint32_t myAvLid,
    const std::unordered_map<uint32_t, char>& directAttach)
{
    return (myAvLid != 0) &&
        (rc.localId == myAvLid || rc.parentId == myAvLid ||
         directAttach.find(rc.parentId) != directAttach.end());
}

// sphereInFrustum (SceneResolve.hs:410-412 / cullChunk `keep`): all 6 planes,
//   a*cx + b*cy + c*cz + d >= -(wr*1.5f).  Single precision, AND-fold, the
// LOAD-BEARING wr*1.5f margin. The 24 normalized planes are derived ONCE in Haskell
// (extractFrustumPlanes) and shipped down — never re-derived here.
static inline bool cullInFrustum(const ResolvedCull& rc, const float* frustumPlanes) {
    const float cx = rc.wc[0], cy = rc.wc[1], cz = rc.wc[2];
    const float r    = rc.wr * 1.5f;
    const float negR = -r;              // matches `negate r` (== -(radius*1.5))
    for (int p = 0; p < 6; ++p) {
        const float a = frustumPlanes[p*4 + 0];
        const float b = frustumPlanes[p*4 + 1];
        const float c = frustumPlanes[p*4 + 2];
        const float d = frustumPlanes[p*4 + 3];
        const float sd = a*cx + b*cy + c*cz + d;
        if (!(sd >= negR)) return false;                // any plane fails => culled
    }
    return true;
}

// The distance sort key (SceneDoubleBuffer.hs entD2 :2264-2268) and the LOD-tier
// distSq (:580-581) are the SAME expression, same operand order:
//   dx = wc.x - cam.x; ...; (dx*dx + dy*dy) + dz*dz.
static inline float cullDistSq(const ResolvedCull& rc, float camx, float camy, float camz) {
    const float dx = rc.wc[0] - camx, dy = rc.wc[1] - camy, dz = rc.wc[2] - camz;
    return dx*dx + dy*dy + dz*dz;
}

// engine-owned-draw SLICE 2: the C++ cull. Port of frustumCull
// (SceneResolve.hs:399-425) + the visFP LOD-tier band (OpenGirl.hs:6061-6071).
// EPS=0 bit-exact: single precision throughout, no double intermediates, the
// LOAD-BEARING wr*1.5f margin, the myAvLid==0 always-visible short-circuit, and
// the fixed tier-band constants 68.89/1108.89/4448.89. The 24 planes are derived
// Haskell-side (extractFrustumPlanes) and shipped down so BOTH A/B sides consume
// IDENTICAL plane floats — the VP/lookAt/perspective math is NOT re-derived here.
static uint32_t cullAndDiffImpl(CullState& st,
    const float* frustumPlanes, const float* camPos,
    float /*lodFactor*/, uint32_t myAvLid, uint64_t tierTransGen)
{
    st.thisVis.clear();
    st.thisTier.clear();
    st.thisVisDist.clear();   // Brick 4: lockstep with st.thisVis
    st.entered.clear();
    st.departed.clear();
    st.lodChanged.clear();
    st.visFP = 0;
    if (!frustumPlanes || !camPos) return 0;

    const float camx = camPos[0], camy = camPos[1], camz = camPos[2];

    // STICKY-VISIBLE DEPARTURE HYSTERESIS config (default-ON opt-OUT; style mirrors
    // the OPENGIRL_VISFP_TIERHOLD banner at :504). K = how many consecutive frames a
    // frustum-departed but last-committed-visible lid is held in st.thisVis before it
    // is allowed to truly depart. K=0 disables sticky-keep entirely -> st.thisVis ==
    // rawVis BYTE-IDENTICAL to the pre-hysteresis engine (the revert lever).
    static const uint32_t s_cullHystK = []{
        const char* v = og_getenv("OPENGIRL_CULL_HYST_K");
        uint32_t k = 4;   // default
        if (v && v[0]) { long p = std::strtol(v, nullptr, 10); if (p >= 0) k = (uint32_t)p; }
        std::fprintf(stderr,
            "[SCENECULL] cull departure-hysteresis K=%u (OPENGIRL_CULL_HYST_K=%s): %s\n",
            k, v ? v : "(unset->4)",
            k == 0 ? "STICKY-KEEP DISABLED (st.thisVis == rawVis, byte-identical to pre-hysteresis)"
                   : "frustum-departures held <=K frames (absorbs plane-straddle jitter -> stable visFP -> drawCache hit)");
        return k;
    }();
    // NEGCTL (throwaway liveness): on mod-240 oracle frames, deliberately inject a lid
    // that PASSES the frustum test into the held set -> the held-lids-FAIL assert MUST
    // fire MISM. Proves the oracle assert is live, not vacuous.
    static const bool s_cullHystNegctl = []{
        const char* v = og_getenv("OPENGIRL_CULL_HYST_NEGCTL");
        return v && v[0] == '1' && v[1] == '\0';
    }();

    // Always-visible set: directAttach = { lid | parentId==myAvLid }, built once
    // over st.resolvedCull. myAvLid==0 => empty (SceneResolve.hs:414/417 short-
    // circuit: myAvLocalID==0 ⇒ Set.empty && isMyAvatarOrAttach==False). Because
    // st.resolvedCull holds ONLY non-skipped rows (the push_back is inside the ++n
    // block), a skipped avatar-root contributes no directAttach entry on EITHER
    // side — GAP-4/C8 skip-set parity, identical to the Haskell `resolved` domain.
    std::unordered_map<uint32_t, char> directAttach;
    cullBuildDirectAttach(st.resolvedCull.data(), (uint32_t)st.resolvedCull.size(),
                          myAvLid, directAttach);

    st.thisVis.reserve(st.resolvedCull.size());
    st.thisTier.reserve(st.resolvedCull.size());
    st.thisVisDist.reserve(st.resolvedCull.size());   // Brick 4

    // STICKY-VISIBLE DEPARTURE HYSTERESIS state for this frame. mod-240 RESYNC
    // (mirrors the OpenGirl.hs:9396 mod-256 resync idiom): every 240th cull frame
    // effK=0 (no sticky-keep) + st.absent cleared below, so ANY st.absent bookkeeping
    // drift self-heals within <=240 frames. That frame reads as ONE drawCache miss /
    // 240 = the accepted cost. frameNo increments once per cull call (every frame,
    // incl. cache-hit frames — the cull always runs to fold visFP for the gate).
    const uint64_t frameNo    = st.cullFrame++;
    // [TELPHASE R5b] site 88, P=240 (was residue 0). NOT only a print gate: this is the
    // sticky-visible hysteresis RESYNC frame (effK=0 + st.absent cleared) as well as the
    // [CULLHYST-ORACLE] line. Rate (1/240 cull calls), content and per-firing cost are
    // unchanged -- the self-heal still completes within <=240 frames, on a different one.
    // st.cullFrame increments once per cull call (every frame), so this gate landed on
    // engine residue 0 exactly like the _frameCount ones.
    const bool     oracleFrame = telphase::due(240, 88, frameNo);
    const uint32_t effK        = oracleFrame ? 0u : s_cullHystK;
    // ORACLE would-be-held capture (oracle frame only): the lids K>0 WOULD sticky-hold
    // + their frustum result, for the held-lids-FAIL assert + the [CULLHYST-ORACLE]
    // line + NEGCTL. Parallel vectors (lid, passedFrustum).
    std::vector<uint32_t> heldOracleLids;
    std::vector<char>     heldOraclePass;
    uint32_t rawVisCount = 0;   // lids passing the RAW frustum test this frame
    uint32_t stickyCount = 0;   // lids sticky-KEPT into st.thisVis this frame

    for (const ResolvedCull& rc : st.resolvedCull) {
        const float wr = rc.wr;
        const uint32_t lid = rc.localId;

        // The SHARED predicate (cullIsMine / cullInFrustum, factored above and
        // also driven by cullOrderCore). OR short-circuit preserved: an always-
        // visible row never runs the plane test. UNCHANGED semantics — the raw
        // frustum test builds rawVis; sticky-keep only decides whether a rawVis
        // MISS is HELD in the membership, never the test itself.
        const bool alwaysVis = cullIsMine(rc, myAvLid, directAttach);
        const bool inFrustum = alwaysVis || cullInFrustum(rc, frustumPlanes);

        // STICKY-KEEP membership decision.
        //  - rawVis pass  -> reset absent counter (flicker ABSORBED if it was held), keep.
        //  - frustum miss + last-committed-visible + still resident + count<=effK -> HOLD.
        //  - frustum miss + (>effK | not-committed-visible | resync) -> depart (drop).
        // Non-frustum removal (mesh eviction / skinRedispatch / derez) does NOT flow
        // through this cull membership: those land via evictDelta / structuralDirtyLids
        // / nrReadyLids — a SEPARATE dirty-set union (DrawLoopBody.hs:1860), NOT
        // st.departed. So a sticky-held lid is still Removed the frame its mesh evicts;
        // this only holds the FRUSTUM-boundary departure signal (the spurious churn).
        bool keep;
        if (inFrustum) {
            rawVisCount++;
            auto ait = st.absent.find(lid);
            if (ait != st.absent.end()) {
                st.flickersAbsorbedCum++;   // held then re-passed before exceeding K
                st.absent.erase(ait);
            }
            keep = true;
        } else if (effK > 0 && st.lastVisible.find(lid) != st.lastVisible.end()) {
            uint32_t &cnt = st.absent[lid];   // inserts 0 on first absence
            ++cnt;
            if (cnt <= effK) {
                keep = true;                 // STICKY-KEEP
                stickyCount++;
                st.stickyHeldCum++;
            } else {
                st.absent.erase(lid);         // exceeded hold window -> true departure
                keep = false;
            }
        } else {
            keep = false;                    // never-committed-visible, or K==0/resync
        }

        // ORACLE would-be-held capture: on the resync frame effK=0 drops sticky, but we
        // still report what a K>0 config WOULD hold and assert each such candidate FAILS
        // the frustum test (a held lid PASSING == bookkeeping bug). NEGCTL injects a
        // passing lid post-loop to prove the assert fires.
        if (oracleFrame && !inFrustum && s_cullHystK > 0 &&
            st.lastVisible.find(lid) != st.lastVisible.end()) {
            heldOracleLids.push_back(lid);
            heldOraclePass.push_back((char)0);   // failed frustum, by construction
        }

        if (!keep) continue;

        // LOD tier band (OpenGirl.hs:6061-6071): distSq over (wc - camPos),
        //   r = max(0.5f, wr); r2 = r*r;
        //   distSq < r2*68.89 -> 0, < r2*1108.89 -> 1, < r2*4448.89 -> 2, else 3.
        // Computed from the CURRENT resolved pos even for a held lid (it is still
        // resident in st.resolvedCull) — st.thisTier/st.thisVisDist stay lockstep + LOD-
        // correct; only the MEMBERSHIP is sticky, not the tier/dist.
        const float distSq = cullDistSq(rc, camx, camy, camz);   // SHARED key (== entD2)
        const float r  = (0.5f <= wr) ? wr : 0.5f;   // max 0.5 wr (Haskell: if 0.5<=wr then wr else 0.5)
        const float r2 = r * r;
        uint32_t tier;
        if      (distSq < r2 *   68.89f) tier = 0;
        else if (distSq < r2 * 1108.89f) tier = 1;
        else if (distSq < r2 * 4448.89f) tier = 2;
        else                             tier = 3;

        st.thisVis.push_back(lid);
        st.thisTier.push_back(tier);
        st.thisVisDist.push_back(distSq);   // Brick 4: distSq from :467, lockstep
    }

    // SLICE 3 — visFP fold (OpenGirl.hs:6189-6217). seed = visCount ^ tierTransGen;
    // per visible acc ^= (localId*2654435761) ^ (tier*0x9E3779B97F4A7C15). The
    // multipliers wrap mod 2^64 (Haskell Word64 arithmetic) — uint64_t wraps the
    // same. XOR-commutative ⇒ iteration order is irrelevant; the seed uses C++'s
    // OWN visCount (== st.thisVis.size()), matching `length visible`.
    // BRICK 1 (cache-hold, 2026-06-27): the per-object DISTANCE tier used to be
    // folded into st.visFP here, but a SETTLED-scene object jittering across an LOD
    // distance-band boundary (dance / FP-resolve noise) flipped its tier every frame
    // -> st.visFP churned -> 56% SPURIOUS cache MISS at TestVenue (CACHE-DIAG 2026-06-27:
    // 88% of visFP-only misses were memFP-STABLE = pure tier-band thrash, each a
    // ~138ms re-emit of a byte-identical scene). Drop the tier from the FINGERPRINT
    // (the cache key) ONLY: st.thisTier still drives LOD selection (scene_cull_get_vis),
    // st.lodChanged, and the oracle; a REAL async LOD buffer swap still invalidates via
    // tierTransGen (kept in the seed, BUG-A4-001). Mirrored in the Haskell visFPHs
    // fallback (OpenGirl.hs) under the SAME env so the EPS=0 oracle stays in sync.
    // Default-ON opt-OUT: OPENGIRL_VISFP_TIERHOLD=0 restores tier-in-fingerprint (A/B).
    static const bool s_visFPTierHold = []{
        const char* v = og_getenv("OPENGIRL_VISFP_TIERHOLD");
        const bool hold = !(v && v[0] == '0' && v[1] == '\0');
        std::fprintf(stderr,
            "[SCENECULL] visFP tier-hold %s (OPENGIRL_VISFP_TIERHOLD=%s): %s\n",
            hold ? "ON" : "OFF", v ? v : "(unset->ON)",
            hold ? "distance-tier DROPPED from cache fingerprint (kills tier-band thrash)"
                 : "legacy tier-in-fingerprint");
        return hold;
    }();

    // TTGEN-REDUNDANT (2026-07-11, RECON verdict REDUNDANT): drop the tier-transition
    // generation from the visFP seed by default. A completed transition that stales a
    // VISIBLE committed draw already forces its own cache-MISS via the frustum-independent
    // redispatch path — the retire chokepoints UNCONDITIONALLY erase committed draws naming
    // the retired buffer (engine_scene_remove_{skinned,nonrigged}_by_buffer, mesh_cache.cpp)
    // and push the touched LIDs, which Haskell drains into evictDelta (default-ON) +
    // nrReadyLids (refeed-own promote-into-HOT), both drawCacheHit conjuncts that re-dispatch
    // the SAME deltaLids the ttGen global miss would have re-emitted. So ttGen adds ONLY
    // spurious global misses (metadata-only demotes + off-screen transitions touching no
    // visible draw). Device-lost safety is the unconditional removal (before the FIF free),
    // NOT this seed. Default-ON drop; opt-OUT OPENGIRL_VISFP_TTGEN=1 restores the legacy XOR.
    // MIRRORS the Haskell visFPHs/visFPHsIndep flag (SAME env, SAME default) so the EPS=0
    // visFP oracle stays bit-exact.
    static const bool s_visFPTtGen = []{
        const char* v = og_getenv("OPENGIRL_VISFP_TTGEN");
        const bool inSeed = (v && v[0] == '1' && v[1] == '\0');   // default: DROPPED
        std::fprintf(stderr,
            "[SCENECULL] visFP ttGen-in-seed %s (OPENGIRL_VISFP_TTGEN=%s): %s\n",
            inSeed ? "ON" : "OFF", v ? v : "(unset->OFF)",
            inSeed ? "legacy tier-transition gen XOR'd into seed"
                   : "tier-transition gen DROPPED from seed (redundant with evictDelta/nrReadyLids redispatch)");
        return inSeed;
    }();

    const uint64_t visCount = (uint64_t)st.thisVis.size();
    uint64_t acc = visCount ^ (s_visFPTtGen ? tierTransGen : 0ull);
    for (size_t k = 0; k < st.thisVis.size(); ++k) {
        const uint64_t objHash  = (uint64_t)st.thisVis[k] * 2654435761ull;
        acc ^= objHash;
        if (!s_visFPTierHold) {
            const uint64_t tierHash = (uint64_t)st.thisTier[k] * 0x9E3779B97F4A7C15ull;
            acc ^= tierHash;
        }
    }
    st.visFP = acc;

    // SLICE 3 — membership DIFF vs the engine-owned st.lastVisible (prev-frame set).
    //   entered    = thisVis \ lastVis            (frustum-entered)
    //   departed   = lastVis \ thisVis            (frustum-exited)
    //   lodChanged = in BOTH, LOD tier flipped    (LOD-band crossings)
    // (lodChanged is exposed for completeness — the Haskell delta path drives
    //  v2Delta/v2Departed from entered/departed only; a tier flip re-emits via the
    //  visFP cache-miss, NOT the membership delta — but the engine computes it so
    //  the orchestrator can extend the gate matrix later if desired.)
    {
        // build a this-frame lid->tier map once (reused for the in-both tier compare)
        std::unordered_map<uint32_t, uint32_t> thisMap;
        thisMap.reserve(st.thisVis.size() * 2);
        for (size_t k = 0; k < st.thisVis.size(); ++k)
            thisMap.emplace(st.thisVis[k], st.thisTier[k]);
        // STICKY-HYST map bound: a held lid that LEFT st.resolvedCull entirely this
        // frame is no longer iterated, so its st.absent counter would leak (design:
        // "erase counters for lids absent from BOTH st.lastVisible and rawVis — left the
        // nearby set"). Robust form: erase every st.absent entry not in st.thisVis
        // (thisMap) — held lids ARE in st.thisVis; a leaked/departed lid is not. This
        // leaves st.absent == exactly the currently-held lids, all of which were added
        // under the st.lastVisible.find(lid)!=end precondition, so st.absent ⊆
        // st.lastVisible ⇒ the design invariant st.absent.size() <= st.lastVisible.size().
        for (auto it = st.absent.begin(); it != st.absent.end(); ) {
            if (thisMap.find(it->first) == thisMap.end()) it = st.absent.erase(it);
            else ++it;
        }
        if (st.absent.size() > st.lastVisible.size()) {   // invariant guard (cheap, O(1))
            std::fprintf(stderr,
                "[CULLHYST-ORACLE] MISM absentMap=%zu > lastVisible=%zu (sticky bookkeeping leak)\n",
                st.absent.size(), st.lastVisible.size());
        }
        // entered + lodChanged: walk thisVis, probe lastVis.
        for (size_t k = 0; k < st.thisVis.size(); ++k) {
            const uint32_t lid = st.thisVis[k];
            auto it = st.lastVisible.find(lid);
            if (it == st.lastVisible.end()) {
                st.entered.push_back(lid);
            } else if (it->second != st.thisTier[k]) {
                st.lodChanged.push_back(lid);
            }
        }
        // departed: walk lastVis, probe thisVis.
        for (const auto& kv : st.lastVisible) {
            if (thisMap.find(kv.first) == thisMap.end())
                st.departed.push_back(kv.first);
        }
    }

    // STICKY-VISIBLE DEPARTURE HYSTERESIS — mod-240 ORACLE + RESYNC.
    // On the resync frame effK was 0 ⇒ st.thisVis == rawVis (no sticky-keep). We (1)
    // recompute rawVisFP as a SECOND independent XOR fold over the rawVis membership
    // (== st.thisVis this frame) and confirm it equals st.visFP (the resync invariant:
    // sticky off ⇒ membership == raw); (2) assert every would-be-held candidate FAILS
    // the frustum test (NEGCTL injects a PASSING lid to prove the assert is live); (3)
    // log the funnel counters; (4) CLEAR st.absent so any bookkeeping drift self-heals.
    if (oracleFrame) {
        // (1) rawVisFP — second fold, SAME formula as the st.visFP fold at the visFP
        // site (tier dropped iff s_visFPTierHold). st.thisVis == rawVis on this frame.
        const uint64_t rawCount = (uint64_t)st.thisVis.size();
        uint64_t rawVisFP = rawCount ^ (s_visFPTtGen ? tierTransGen : 0ull);
        for (size_t k = 0; k < st.thisVis.size(); ++k) {
            rawVisFP ^= (uint64_t)st.thisVis[k] * 2654435761ull;
            if (!s_visFPTierHold)
                rawVisFP ^= (uint64_t)st.thisTier[k] * 0x9E3779B97F4A7C15ull;
        }
        // (2) NEGCTL: inject one PASSING lid into the held set (liveness).
        if (s_cullHystNegctl && !st.thisVis.empty()) {
            heldOracleLids.push_back(st.thisVis[0]);
            heldOraclePass.push_back((char)1);   // PASSES frustum -> assert MUST fire
        }
        uint32_t mism = 0;
        for (size_t i = 0; i < heldOracleLids.size(); ++i) {
            if (heldOraclePass[i]) {   // a held lid that PASSES the frustum = bug/negctl
                mism++;
                std::fprintf(stdout,
                    "[CULLHYST-ORACLE] MISM held lid %u PASSES frustum (sticky bookkeeping bug%s)\n",
                    heldOracleLids[i], s_cullHystNegctl ? " [NEGCTL-injected: EXPECTED]" : "");
                std::fprintf(stderr,
                    "[CULLHYST-ORACLE] MISM held lid %u PASSES frustum (sticky bookkeeping bug%s)\n",
                    heldOracleLids[i], s_cullHystNegctl ? " [NEGCTL-injected: EXPECTED]" : "");
            }
        }
        if (rawVisFP != st.visFP) {   // resync invariant: membership == raw ⇒ fps equal
            mism++;
            std::fprintf(stdout,
                "[CULLHYST-ORACLE] MISM rawVisFP=%llu != visFP=%llu on resync frame (membership != raw)\n",
                (unsigned long long)rawVisFP, (unsigned long long)st.visFP);
            std::fprintf(stderr,
                "[CULLHYST-ORACLE] MISM rawVisFP=%llu != visFP=%llu on resync frame (membership != raw)\n",
                (unsigned long long)rawVisFP, (unsigned long long)st.visFP);
        }
        // (3) funnel line (no per-frame prints — mod-240 only). held = would-be-held
        // candidate count; raw = rawVis size; sticky = actually kept (0 on resync).
        std::fprintf(stderr,
            "[CULLHYST-ORACLE] frame=%llu held=%zu raw=%u sticky=%u K=%u | "
            "visFP=%llu rawVisFP=%llu | cum stickyHeld=%llu flickersAbsorbed=%llu "
            "absentMap=%zu lastVis=%zu mism=%u%s\n",
            (unsigned long long)frameNo, heldOracleLids.size(), rawVisCount, stickyCount,
            s_cullHystK, (unsigned long long)st.visFP, (unsigned long long)rawVisFP,
            (unsigned long long)st.stickyHeldCum, (unsigned long long)st.flickersAbsorbedCum,
            st.absent.size(), st.lastVisible.size(), mism,
            s_cullHystNegctl ? " [NEGCTL]" : "");
        std::fflush(stderr);
        // (4) RESYNC: clear stickiness (effK was already 0 this frame ⇒ the held lids
        // already departed st.thisVis ⇒ the accepted one-miss-per-240).
        st.absent.clear();
    }

    return (uint32_t)st.thisVis.size();
}

// Readback for the slice-2 EPS=0 oracle (in-frustum lids + parallel LOD tiers).
static uint32_t cullGetVisImpl(CullState& st, uint32_t* lidsOut, uint32_t* tiersOut, uint32_t maxOut) {
    uint32_t n = (uint32_t)st.thisVis.size();
    uint32_t cnt = (n < maxOut) ? n : maxOut;
    if (lidsOut  && maxOut > 0) std::memcpy(lidsOut,  st.thisVis.data(),  (size_t)cnt * sizeof(uint32_t));
    if (tiersOut && maxOut > 0) std::memcpy(tiersOut, st.thisTier.data(), (size_t)cnt * sizeof(uint32_t));
    return n;
}

// ============================================================================
// cullSort RELOCATION INC-1 — cullOrderCore + scene_cull_order_rows.
//
// The ordering computation, written ONCE. INC-1..3 bind it to CALLER buffers
// (the rows array the SDB worker pushes down); INC-5 binds it to engine-resident
// rows + a CullState's thisVis/thisVisDist. It touches NO file static, so the SDB
// worker thread and the render thread's scene_cull_and_diff share zero bytes and
// may run concurrently.
//
// THE SORT KEY IS COMPLETE — this is load-bearing. The order is a strict TOTAL
// order on (distSq, inputIndex), so ANY correct sort (std::sort, std::stable_sort,
// radix, a future SIMD/parallel sort) yields the IDENTICAL permutation and no
// oracle argument has to be re-made when the sort is swapped. Ties broken by input
// position is exactly what a Haskell stable `sortOn d2` over the input list
// produces, so the result is byte-identical to the Haskell arm's `visible`
// sequence WITHOUT stability being part of the contract.
//
// NaN: a bare `<` is UB inside std::sort when a degenerate wc makes the relation
// non-transitive (crash class, same as scene_resolve_get_ordered_visible :815).
// Non-NaN sorts before NaN; NaN-vs-NaN falls through to the input-position
// tie-break, so the ordering stays a strict total order even on a degenerate
// frame. NOTE for the oracle: GHC's `compare` on Float returns GT for ANY NaN
// pair, which is NOT a strict weak order, so the two sides CAN legitimately
// differ on a frame with a non-finite d2 — the Haskell shadow reports nanN so
// such a frame is attributable (driftN>0 && nanN>0 == EXPECTED-DIVERGENT).
//
// Returns the TRUE nVis. nVis > maxOut is a CAP HIT: orderOut is NOT written and
// the caller must discard + fall back (never a silent truncation).
static uint32_t cullOrderCore(const ResolvedCull* rows, uint32_t n,
                              const float* planes24, const float* cam3,
                              uint32_t myAvLid,
                              uint32_t* orderOut, uint32_t maxOut,
                              std::vector<uint32_t>& scratchVis,
                              std::vector<float>&    scratchDist)
{
    scratchVis.clear();
    scratchDist.clear();
    if (!rows || n == 0 || !planes24 || !cam3) return 0;

    // attachSet — the scan the Haskell arm does serially over all 26k rows.
    std::unordered_map<uint32_t, char> directAttach;
    cullBuildDirectAttach(rows, n, myAvLid, directAttach);

    const float camx = cam3[0], camy = cam3[1], camz = cam3[2];
    scratchVis.reserve(n);
    scratchDist.reserve(n);
    for (uint32_t i = 0; i < n; ++i) {
        const ResolvedCull& rc = rows[i];
        if (cullIsMine(rc, myAvLid, directAttach) || cullInFrustum(rc, planes24)) {
            scratchVis.push_back(i);                       // INPUT index, ascending
            scratchDist.push_back(cullDistSq(rc, camx, camy, camz));
        }
    }
    const uint32_t nVis = (uint32_t)scratchVis.size();
    if (!orderOut || nVis > maxOut) return nVis;           // count probe / CAP HIT

    // Permute in orderOut itself (capacity >= nVis, proven by the cap check) so no
    // third scratch buffer is needed. k indexes scratchVis/scratchDist, which are
    // filled in ascending input-index order — so the `a < b` tie-break on k IS the
    // input-position tie-break.
    for (uint32_t k = 0; k < nVis; ++k) orderOut[k] = k;
    const float* dist = scratchDist.data();
    std::sort(orderOut, orderOut + nVis,
        [dist](uint32_t a, uint32_t b) {
            const float da = dist[a], db = dist[b];
            const bool na = !(da == da), nb = !(db == db);   // isnan, no <cmath>
            if (na != nb) return nb;                         // non-NaN before NaN
            if (!na && da != db) return da < db;
            return a < b;                                    // total order
        });
    // Map permutation -> input indices. Each write reads scratchVis (untouched)
    // at its own slot's value first, so the in-place rewrite is safe.
    for (uint32_t k = 0; k < nVis; ++k) orderOut[k] = scratchVis[orderOut[k]];
    return nVis;
}

// cullSort RELOCATION INC-1 export: cull + nearest-first ORDER over a CALLER-owned
// ResolvedCull array. Out is uint32 INDICES into that same array (4 B/row, not the
// 84 B/row scene_resolve_get_ordered_visible emits) — the caller already holds the
// boxed rows and needs only the permutation.
//
// Caller-buffer-only: reads `rows`, writes `orderOut`, touches no file static.
// SDB-worker-thread safe by construction. The two scratch vectors are function-
// local with reserve (NOT thread_local — dynamic-TLS caveats in a MinGW/clang DLL).
SCENE_API uint32_t scene_cull_order_rows(
    const ResolvedCull* rows, uint32_t n,
    const float* frustumPlanes, const float* camPos, uint32_t myAvLid,
    uint32_t* orderOut, uint32_t maxOut)
{
    std::vector<uint32_t> scratchVis;
    std::vector<float>    scratchDist;
    return cullOrderCore(rows, n, frustumPlanes, camPos, myAvLid,
                         orderOut, maxOut, scratchVis, scratchDist);
}

// FROZEN ABI token for the boot skew check. 1 == the contract above. Per the
// BoxName B1 QUAD-state rule: NEVER re-purpose 0/1 for a later meaning — a contract
// change takes the NEXT integer.
SCENE_API uint32_t scene_cull_order_abi(void) { return 1; }

// ============================================================================
// cullSort RELOCATION INC-5 — ENGINE-RESIDENT ROWS on a worker-owned CullState.
//
// INC-1..3 pushed the rows into a HASKELL-owned mallocBytes buffer and bound
// cullOrderCore to that caller pointer. INC-4 gathered the render thread's
// fifteen statics into CullState so a SECOND instance could exist. This block
// lands that second instance and moves the rows INTO it: the SDB worker asks the
// engine for a pointer to the state's own ResolvedCull storage
// (scene_cull_state_rows) and writes rows DIRECTLY there, so the array the cull
// reads is engine-resident and PERSISTS across frames. There is no push, no
// memcpy, and no Haskell-side rows buffer left in the loop.
//
// Design §2.1, verbatim: "increment 5 binds [cullOrderCore] to state->rows
// (engine-resident) and writes into state->thisVis / state->thisVisDist". That is
// exactly what scene_cull_order_state does — the SAME TU-local core, passed the
// state's own vectors as its scratch. No second predicate, no second sort, no
// change to the (distSq, inputIndex) total order, so INC-1's byte-identity proof
// and the live [CULLSORT-MT-ORACLE] carry over UNMODIFIED.
//
// WHAT RESIDENCY IS FOR — stated honestly so nobody reads a win into it:
//  * It does NOT by itself shrink the marshal. The same bytes are written; they
//    just land in the engine's vector instead of a Haskell mallocBytes block.
//    packMs must come out UNCHANGED (that is the increment's own falsifier).
//  * It DOES remove the last structural reason the endgame consumer cannot be
//    bound: scene_resolve_get_ordered_visible_ex / scene_cull_and_diff_ex can now
//    read the worker's rows with no further plumbing, and a future delta-update
//    entry point has somewhere to update INTO.
//
// WORKER-THREAD SAFETY. A CullState created here is touched by exactly one
// thread (the SDB worker). It shares zero bytes with g_render. The only process-
// wide state either instance reads is the BOOT joint handshake
// (g_numAttachJoints / g_globalToSlot / g_globalToSlotInit) which is read-only
// after boot — deliberately NOT per-instance, per the INC-4 header note.
//
// SEMANTIC WARNING, load-bearing: on a state driven by scene_cull_order_state,
// `thisVis` holds INPUT INDICES into `resolvedCull`, NOT localIds — because that
// is what cullOrderCore's scratch contract is. On a state driven by
// scene_cull_and_diff it holds localIds. Do NOT point scene_cull_get_vis (or a
// future _ex form of it) at an order_state-driven state and expect lids. The two
// fillers are never both used on one instance in this build: g_render only ever
// sees cull_and_diff, the worker's instance only ever sees order_state.
// ============================================================================

SCENE_API void* scene_cull_state_create(void) {
    return (void*)new CullState();
}

SCENE_API void scene_cull_state_destroy(void* st) {
    delete (CullState*)st;
}

// Hand back a pointer to the state's OWN ResolvedCull storage, grown to at least
// minRows. GROWS MONOTONICALLY and never shrinks, so after the first few frames
// there is no allocation and no value-init memset on this path at all — and the
// returned pointer is stable for the whole frame (nothing else touches the vector
// between this call and scene_cull_order_state).
//
// Returns nullptr if st is null or minRows exceeds the hard cap; the caller must
// treat nullptr as "fall back to the proven path this frame", never as "skip".
SCENE_API ResolvedCull* scene_cull_state_rows(void* st, uint32_t minRows) {
    if (!st) return nullptr;
    // 65536 is the same HARD-CORRECT cap the Haskell side uses (nearbyBufPtr is
    // 65536 => objectsRaw <= 65536 => nearbyAll subset => res subset). Refusing
    // above it here means a ghost-growth leak can never silently reallocate a
    // 100 MB row vector inside the engine.
    if (minRows > 65536u) return nullptr;
    CullState* s = (CullState*)st;
    if (s->resolvedCull.size() < (size_t)minRows) s->resolvedCull.resize(minRows);
    return s->resolvedCull.data();
}

// How many rows the state currently has room for (diagnostic / residentN).
SCENE_API uint32_t scene_cull_state_resident(void* st) {
    if (!st) return 0;
    return (uint32_t)((CullState*)st)->resolvedCull.size();
}

// Cull + order over the state's RESIDENT rows [0, n).
//
// orderOut       — nVis uint32 INDICES into rows[], NEAREST-FIRST (identical
//                  contract to scene_cull_order_rows).
// orderLidOut    — OPTIONAL, 2*nVis uint32s, INTERLEAVED (lid, rowIndex) pairs in
//                  STRICTLY-ASCENDING LID order. This is the visIndex builder's
//                  input: with it the caller uses IntMap.fromDistinctAscList (a
//                  bottom-up O(n) build, no comparisons, no rebalancing) instead
//                  of fromList's nVis separate inserts, AND reads each lid out of
//                  this contiguous array instead of dereferencing a ~2.6 KB boxed
//                  SceneObject per visible row. Pass null to skip the work.
// lidAscOut      — OPTIONAL out-flag: 1 iff the emitted lid sequence is STRICTLY
//                  ascending (i.e. the rows' localIds were distinct). The caller
//                  MUST check it before using fromDistinctAscList — a duplicate
//                  lid would build a malformed IntMap, and localIds DO recycle in
//                  SL after KillObject. 0 => caller falls back to fromList.
//
// Returns the TRUE nVis. nVis > maxOut => CAP HIT: NOTHING is written to either
// out buffer and the caller discards + falls back (never a silent truncation).
SCENE_API uint32_t scene_cull_order_state(
    void* st, uint32_t n,
    const float* frustumPlanes, const float* camPos, uint32_t myAvLid,
    uint32_t* orderOut, uint32_t* orderLidOut, uint32_t* lidAscOut,
    uint32_t maxOut)
{
    if (lidAscOut) *lidAscOut = 0;
    // BAIL SENTINEL, not 0. A failure return of 0 would be indistinguishable from
    // a legitimately empty frustum, and the caller would ship an empty `visible`
    // as a correct frame. UINT32_MAX is > any possible maxOut, so it lands in the
    // caller's EXISTING cap-hit branch: loud WARN, frame discarded, fall back.
    // (Design §5.4 proposed the ambiguous "nVis==0 && nRes>0" rule instead; a
    // sentinel is strictly better because it cannot collide with a real value.)
    if (!st) return 0xFFFFFFFFu;
    CullState* s = (CullState*)st;
    if (n > (uint32_t)s->resolvedCull.size()) return 0xFFFFFFFFu;  // caller/engine disagree
    const ResolvedCull* rows = s->resolvedCull.data();

    // THE binding design §2.1 specifies: the SAME core, over engine-resident
    // rows, writing into the state's thisVis / thisVisDist.
    const uint32_t nVis = cullOrderCore(rows, n, frustumPlanes, camPos, myAvLid,
                                        orderOut, maxOut,
                                        s->thisVis, s->thisVisDist);
    if (!orderOut || nVis > maxOut) return nVis;          // count probe / CAP HIT
    if (!orderLidOut) return nVis;

    // ---- lid-ascending permutation -----------------------------------------
    // s->thisVis holds the visible INPUT INDICES in ascending index order (the
    // cullOrderCore scratch contract). Sorting a COPY of it by localId gives the
    // lid-ascending permutation. std::sort (not stable_sort): the key is
    // (localId), lids are distinct on any well-formed frame, and the lidAsc flag
    // below is what makes "distinct" a checked precondition rather than a hope.
    s->lidOrderScratch.assign(s->thisVis.begin(), s->thisVis.begin() + nVis);
    std::sort(s->lidOrderScratch.begin(), s->lidOrderScratch.end(),
              [rows](uint32_t a, uint32_t b) {
                  return rows[a].localId < rows[b].localId;
              });
    uint32_t asc = 1;
    uint32_t prevLid = 0;
    for (uint32_t k = 0; k < nVis; ++k) {
        const uint32_t idx = s->lidOrderScratch[k];
        const uint32_t lid = rows[idx].localId;
        if (k > 0 && !(lid > prevLid)) asc = 0;   // duplicate (or unsorted) lid
        prevLid = lid;
        orderLidOut[2*k + 0] = lid;
        orderLidOut[2*k + 1] = idx;
    }
    if (lidAscOut) *lidAscOut = asc;
    return nVis;
}

// FROZEN ABI token for the INC-5 state contract above. Its OWN token, separate
// from scene_cull_order_abi: the two contracts version independently, and the
// QUAD-state rule (never re-purpose a value) applies to each.
SCENE_API uint32_t scene_cull_state_abi(void) { return 1; }

// ============================================================================
// Brick 4 (frameprep): distance-ordered visible readback. After scene_resolve_
// transforms (fills st.resolvedXform) + scene_cull_and_diff (fills st.thisVis +
// st.thisVisDist) for the SAME frame, emit one OutXform per in-frustum object
// (st.thisVis) in NEAREST-FIRST order, directly from st.resolvedXform — so the
// Haskell front-half skips the ~16-20k `resolved` rebuild + the cull re-walk +
// the Haskell sortOn over the visible subset.
//
// SORT (FIX #3): std::stable_sort over indices [0..st.thisVis.size()) keyed by
// st.thisVisDist. stable_sort preserves original index order for equal distSq;
// st.thisVis is filled in EMIT order (the scene_resolve_transforms ++n loop), so
// the tie-break is the immutable emit order — byte-identical to the Haskell stable
// sortOn distSq over visibleRaw (= `resolved` ∩ visSet, emit-ordered). NOT keyed
// on lid; NOT a recomputed post-cull index.
//
// Returns the TRUE visible count (== st.thisVis.size()). The caller treats
// (count > maxOut) as a cap-hit -> discards this readback + falls back to the OLD
// Haskell path for the frame (never a silent truncation). Emits min(count,maxOut)
// rows. Render-thread only (reads file statics, never threaded).
// ============================================================================
// RESOLVE RELOCATION INC-3, WORK ITEM 1 — the deviation-1 consolidation.
//
// WHAT THIS REPLACES. INC-2 shipped TWO ~60-line functions that differed in one
// expression — where the emitted localId comes from:
//
//   lid-shaped  lid = st.thisVis[order[k]]                        (g_render)
//   index-shaped lid = st.resolvedCull[st.thisVis[order[k]]].localId (worker)
//
// because a state driven by scene_cull_and_diff holds LIDS in thisVis while a
// state driven by scene_cull_order_state holds INPUT INDICES (cullOrderCore's
// scratch contract, and the SEMANTIC WARNING in the INC-5 header block). Pointing
// the lid-shaped read at a worker state would not crash: it would miss in
// resolvedXform and emit ZEROED transform rows — a silently wrong frame with a
// plausible row count.
//
// WHY IT IS CONSOLIDATED NOW, against INC-2's own stated reasoning. INC-2 argued
// two functions state the invariant more strongly than a flag. That was true while
// the copies were one day old and only ONE of them was on a live path. INC-3 puts
// the index-shaped read on EVERY frame, so from here the two bodies are both
// production and the copy becomes a standing sibling-drift hazard: the NaN-safe
// comparator, the thisVisDist lockstep FATAL, the cap-hit contract and the
// resolvedXform-miss defense are FOUR invariants that now have to be edited twice
// and can silently diverge once. The review filed this as deviation-1 for exactly
// that reason, and the cutover is the last moment where the merge is free.
//
// WHY A TEMPLATE AND NOT A bool PARAMETER — INC-2's objection, answered rather
// than overridden. The objection was that a runtime flag would be re-read per row
// on the render thread's hot readback. It is correct, and this consolidation does
// not incur it: `ByIndex` is a COMPILE-TIME parameter, so each shim instantiates a
// body with the branch already folded and the dead side eliminated. The generated
// code for each caller is what INC-2 hand-wrote; only the SOURCE is single. The
// invariant is still carried by the shim NAMES, which is where INC-2 wanted it.
//
// The two remaining differences are both compile-time:
//   * the FATAL tag ([FRAMEPREP] vs [RESOLVERELOC]) — names the caller, so a
//     crash report still says which path desynced;
//   * the index RANGE CHECK, which exists only on the index-shaped read (a lid is
//     not an index into anything, so there is nothing to bound-check there).
//
// extern "C++" IS REQUIRED, NOT STYLE. This whole impl region sits inside the
// file's `extern "C"` block (it ends at the bottom of the file), and a template
// cannot have C language linkage — clang rejects it outright ("templates must have
// C++ linkage"). Linkage specifications nest, so re-opening C++ linkage around the
// template alone is the minimal correct fix; the two shims below stay exactly where
// INC-2 put them and keep their C linkage, and no export or symbol name moves.
// ============================================================================
extern "C++" {
template <bool ByIndex>
static uint32_t sceneResolveOrderedVisibleCore(CullState& st, OutXform* out, uint32_t maxOut) {
    const uint32_t nVis = (uint32_t)st.thisVis.size();
    if (!out || maxOut == 0) return nVis;           // count-only probe
    // st.thisVisDist MUST be lockstep with st.thisVis (the cull-push coupling).
    // Matches the existing RESOLVECULL FATAL pattern.
    if (st.thisVisDist.size() != st.thisVis.size()) {
        std::fprintf(stderr,
            "[%s] FATAL: st.thisVisDist.size()=%zu != st.thisVis.size()=%zu "
            "(distSq push not coupled to the cull push)\n",
            ByIndex ? "RESOLVERELOC" : "FRAMEPREP",
            st.thisVisDist.size(), st.thisVis.size());
        std::fflush(stderr);
        std::abort();
    }
    // Stable distance sort over emit-ordered indices (FIX #3).
    std::vector<uint32_t> order(nVis);
    for (uint32_t i = 0; i < nVis; ++i) order[i] = i;
    std::stable_sort(order.begin(), order.end(),
        [&st](uint32_t a, uint32_t b) {
            // NaN-safe strict-weak-ordering: finite distances ascending; any NaN
            // (a degenerate resolve wc) sorts LAST. A bare `<` is UB in stable_sort
            // when a NaN makes the relation non-transitive (crash class). On normal
            // finite frames this is byte-identical to `<`, so the oracle is unaffected.
            const float da = st.thisVisDist[a], db = st.thisVisDist[b];
            const bool na = !(da == da), nb = !(db == db);  // isnan without <cmath>
            if (na || nb) return (!na) && nb;               // non-NaN < NaN; NaN !< x
            return da < db;
        });
    const uint32_t nRows = (uint32_t)st.resolvedCull.size();
    const uint32_t nEmit = (nVis < maxOut) ? nVis : maxOut;
    for (uint32_t k = 0; k < nEmit; ++k) {
        const uint32_t slot = st.thisVis[order[k]];
        OutXform& ox = out[k];
        uint32_t lid;
        if (ByIndex) {
            // RANGE CHECK, not an assert. thisVis was written by cullOrderCore over
            // the SAME rows array, so an out-of-range index means the caller resized
            // the state's rows between the cull and this call. Emit a zeroed lid-0
            // row rather than reading past the vector; the caller's oracle then
            // reports it as a miss instead of the process taking a heap read it
            // cannot justify.
            if (slot >= nRows) {
                ox.localId = 0;
                std::memset(ox.mm, 0, sizeof(ox.mm));
                ox.wc[0] = ox.wc[1] = ox.wc[2] = 0.0f;
                ox.wr = 0.0f;
                continue;
            }
            lid = st.resolvedCull[slot].localId;
        } else {
            lid = slot;                              // thisVis already holds lids
        }
        ox.localId = lid;
        // JOBSYS-1 — THE WORK THAT WAS NOT USED. Under ByIndex, `slot` already IS
        // the emit index, and xstore.rows is in emit order and range-checked above
        // against the SAME nRows. So the whole index -> lid -> hash -> row round
        // trip collapses to one array read, and the per-row hash INSERT that existed
        // to make it possible collapses with it.
        //
        // The lid-keyed probe is kept for the two cases that genuinely need it:
        // thisVis holding lids (!ByIndex), and a frame on which the resolve counted
        // a duplicate localId (dupN != 0) — where map[] semantics are "last write
        // wins" and only the probe reproduces them. dupN is expected to be 0 forever
        // (the input is a Data.Map keyed by localId), which is precisely why it is
        // counted rather than assumed.
        const ResolvedXform* rxp = nullptr;
        if (xformFlatOn()) {
            if (ByIndex && st.xstore.dupN == 0) {
                if ((size_t)slot < st.xstore.rows.size()) rxp = &st.xstore.rows[slot];
            } else {
                const int fi = st.xstore.find(lid);
                if (fi >= 0 && (size_t)fi < st.xstore.rows.size()) rxp = &st.xstore.rows[(size_t)fi];
            }
        } else {
            auto it = st.resolvedXform.find(lid);
            if (it != st.resolvedXform.end()) rxp = &it->second;
        }
        if (!rxp) {
            // PROVABLY DEAD per the cull/resolve coupling: every st.thisVis entry
            // came from st.resolvedCull, lockstep with the xform domain (same ++n
            // block). Zeroed row kept as pure defense; the caller's lid-sequence
            // diff would surface any real desync.
            std::memset(ox.mm, 0, sizeof(ox.mm));
            ox.wc[0] = ox.wc[1] = ox.wc[2] = 0.0f;
            ox.wr = 0.0f;
            continue;
        }
        const ResolvedXform& rx = *rxp;
        std::memcpy(ox.mm, rx.mm, sizeof(rx.mm));   // column-major (== the xform domain)
        ox.wc[0] = rx.wc[0]; ox.wc[1] = rx.wc[1]; ox.wc[2] = rx.wc[2];
        ox.wr    = rx.wr;
    }
    return nVis;   // TRUE count (caller detects cap-hit: nVis > maxOut)
}
}  // extern "C++" (the template only — C linkage resumes here)

// The two thin shims. The NAMES carry the invariant (INC-2's point, kept); the
// bodies are one line each (the review's point, applied).
static uint32_t sceneResolveGetOrderedVisibleImpl(CullState& st, OutXform* out, uint32_t maxOut) {
    return sceneResolveOrderedVisibleCore<false>(st, out, maxOut);   // thisVis = LIDS
}

static uint32_t sceneResolveGetOrderedVisibleIdxImpl(CullState& st, OutXform* out, uint32_t maxOut) {
    return sceneResolveOrderedVisibleCore<true>(st, out, maxOut);    // thisVis = INDICES
}

// SLICE 3 — read back the membership diff + return the visFP. NO st.lastVisible
// swap here (that is scene_cull_commit_lastvisible, the GAP-3 gate). Each *Out
// pointer/nOut may be null (caller takes only what it needs). Each n*Out gets the
// TRUE count (so the caller can detect a cap-truncation: n*Out > maxOut). Reads
// the file statics filled by the LAST scene_cull_and_diff.
static uint64_t cullGetDeltaImpl(CullState& st,
    uint32_t* enteredOut,    uint32_t* nEntered,
    uint32_t* departedOut,   uint32_t* nDeparted,
    uint32_t* lodChangedOut, uint32_t* nLodChanged,
    uint32_t  maxOut)
{
    const uint32_t ne = (uint32_t)st.entered.size();
    const uint32_t nd = (uint32_t)st.departed.size();
    const uint32_t nl = (uint32_t)st.lodChanged.size();
    if (nEntered)    *nEntered    = ne;
    if (nDeparted)   *nDeparted   = nd;
    if (nLodChanged) *nLodChanged = nl;
    if (enteredOut && maxOut > 0) {
        uint32_t c = (ne < maxOut) ? ne : maxOut;
        std::memcpy(enteredOut, st.entered.data(), (size_t)c * sizeof(uint32_t));
    }
    if (departedOut && maxOut > 0) {
        uint32_t c = (nd < maxOut) ? nd : maxOut;
        std::memcpy(departedOut, st.departed.data(), (size_t)c * sizeof(uint32_t));
    }
    if (lodChangedOut && maxOut > 0) {
        uint32_t c = (nl < maxOut) ? nl : maxOut;
        std::memcpy(lodChangedOut, st.lodChanged.data(), (size_t)c * sizeof(uint32_t));
    }
    return st.visFP;
}

// SLICE 3 — GAP-3 swap gate. Swap st.lastVisible := st.thisVis (lid -> tier) ONLY
// when commit != 0. The caller passes the FULLY-EVALUATED Haskell composite
// (retained2Cv2On && (retained2Cv2 || sgRebuilding)) so the engine owns ONE
// prev-frame set advanced on the EXACT predicate the Haskell lastVisibleLIDsRef
// advance uses (OpenGirl.hs:7478). When commit == 0 the prev-frame set is
// PRESERVED (cache-hit / sgWalking / retainStill frames kept the engine set).
static void cullCommitLastVisibleImpl(CullState& st, int commit) {
    if (!commit) return;
    st.lastVisible.clear();
    st.lastVisible.reserve(st.thisVis.size() * 2);
    for (size_t k = 0; k < st.thisVis.size(); ++k)
        st.lastVisible.emplace(st.thisVis[k], st.thisTier[k]);
}

// SLICE 3 — drop the engine-owned prev-frame set (mirrors the Haskell
// lastVisibleLIDsRef IntSet.empty reset on TP / scene reset).
static void cullResetLastVisibleImpl(CullState& st) {
    st.lastVisible.clear();
    st.absent.clear();   // STICKY-HYST: drop held-lid counters on TP/scene reset (mirror)
    // JOBSYS-1 HASHREUSE: this is the TP / scene-reset hook, i.e. the recycled-LID
    // boundary. SL reuses localIds after KillObject, so a topology cache that
    // survived a region change could be indexed by lids that now name different
    // objects. The identity scan would still have to see MATCHING columns to reuse,
    // which after a TP it will not — but "would not" is an argument and this is one
    // assignment. Same reason rwPrevRaw/rwPrevVisIdx are cleared here on the Haskell
    // side (ripout4 §2, recycled-LID class).
    st.topoValid = false;
}

// SLICE 3 post-TP probe (BLOCKER-2 hardening): size of the engine-owned
// prev-frame set. An un-gated Haskell probe reads this on the first frames
// after a TP reset to prove the reset emptied st.lastVisible (closes the
// stale-old-region-lids window). Diagnostic only.
static uint32_t cullGetLastVisibleCountImpl(CullState& st) {
    return (uint32_t)st.lastVisible.size();
}

// Membership readback of st.lastVisible (lids only). Sorted ascending = canonical
// (washes out unordered_map bucket order). Returns the TRUE count; caller treats
// count > maxOut as an oracle-SKIP (cap-hit), never a silent truncation.
static uint32_t cullGetLastVisibleImpl(CullState& st, uint32_t* lidsOut, uint32_t maxOut) {
    uint32_t n = (uint32_t)st.lastVisible.size();
    if (lidsOut && maxOut) {
        uint32_t w = 0;
        for (auto& kv : st.lastVisible) { if (w >= maxOut) break; lidsOut[w++] = kv.first; }
        std::sort(lidsOut, lidsOut + w);
    }
    return n;
}

SCENE_API uint32_t scene_resolve_set_attachment_joints(const int32_t* jointIdxs, uint32_t n) {
    initGlobalToSlot();
    // Reset (a re-handshake re-bakes the table — defensive against re-init).
    for (int i = 0; i < 160; ++i) g_globalToSlot[i] = -1;
    for (int s = 0; s < JS_MAX_NJ; ++s) g_slotToGlobal[s] = -1;   // INC-1 forward map
    g_numAttachJoints = (int)n;
    if (jointIdxs) {
        for (uint32_t s = 0; s < n; ++s) {
            int gi = jointIdxs[s];
            if (gi >= 0 && gi < 160) g_globalToSlot[gi] = (int)s;
            // INC-1: the same array read the other way round (slot -> global), for
            // scene_joint_snapshot_publish's gather. Same source, same ordering.
            if ((int)s < JS_MAX_NJ) g_slotToGlobal[s] = gi;
        }
    }
    return n;
}

// ============================================================================
// RESOLVE RELOCATION INC-1 — the engine-owned joint snapshot (palette safety).
// Contract: scene_resolve.h's INC-1 block. Read it before touching any of this.
// ============================================================================

SCENE_API uint32_t scene_joint_snapshot_publish(const uint32_t* avatarLids,
                                                const float* const* wmBufs,
                                                const float* rootDz,
                                                uint32_t n,
                                                uint32_t* slotReuseNOut)
{
    initGlobalToSlot();
    const int nj = g_numAttachJoints;
    // INTENT PACING: this publish SATISFIES the worker's outstanding declaration.
    // Cleared here rather than in should_publish so a render thread that queries and
    // then (for any future reason) declines to publish leaves the intent standing.
    g_jsIntent.store(0, std::memory_order_release);

    // Allocate ONCE, at the NJ the boot handshake reported, and NEVER free or
    // resize: the worker may be holding a pointer into a slot at any moment, so a
    // reallocation here would be the exact use-after-free this increment exists to
    // delete. A later handshake with a different NJ (there is none in practice --
    // the handshake runs once at boot, before the worker thread exists) is clamped
    // against the sizing NJ rather than honoured.
    if (g_jsNJ == 0) {
        if (nj <= 0) {                       // handshake has not run: nothing to publish
            if (slotReuseNOut) *slotReuseNOut = g_jsSlotReuseN;
            return JS_TOK_NONE;
        }
        for (uint32_t s = 0; s < JS_SLOTS; ++s) {
            g_jsSlots[s].mats.assign((size_t)JS_MAX_AV * (size_t)nj * 16, 0.0f);
            g_jsSlots[s].lids.assign(JS_MAX_AV, 0u);
            g_jsSlots[s].n = 0;
        }
        g_jsNJ = nj;
    }
    const int njW = (nj < g_jsNJ) ? nj : g_jsNJ;   // clamp; == nj in every real run

    // ---- slot selection: neither the worker's claim nor the last-published ----
    // 'pref' is what we WOULD take with no worker in the picture (lowest index that
    // is not last-published). 'slot' additionally excludes the claim. They differ
    // exactly when the claim pushed us off -- which is the event slotReuseN counts,
    // and which happens only when the worker still holds a slot from an earlier
    // dispatch (bundleAge >= 2, i.e. a crowd). At a quiet venue this stays 0 and
    // only two of the three slots are ever touched.
    const int32_t claimed = g_jsClaimed.load(std::memory_order_acquire);
    const int32_t lastPub = g_jsPublished.load(std::memory_order_relaxed);  // render owns writes
    uint32_t pref = JS_SLOTS, slot = JS_SLOTS;
    for (uint32_t s = 0; s < JS_SLOTS; ++s) {
        if ((int32_t)s == lastPub) continue;
        if (pref == JS_SLOTS) pref = s;
        if ((int32_t)s == claimed) continue;
        if (slot == JS_SLOTS) slot = s;
    }
    // Unreachable with 3 slots (2 non-lastPub candidates, at most 1 claimed), but a
    // silent out-of-range write is not a failure mode worth leaving to argument.
    if (slot == JS_SLOTS) slot = (pref == JS_SLOTS) ? 0u : pref;
    if (slot != pref) ++g_jsSlotReuseN;

    // ---- gather: NJ 64-byte memcpys per avatar, out of the RENDER-OWNED wmBufs ----
    JointSnapSlot& sl = g_jsSlots[slot];
    uint32_t w = 0;
    if (avatarLids && wmBufs) {
        for (uint32_t i = 0; i < n && w < JS_MAX_AV; ++i) {
            const float* src = wmBufs[i];
            if (!src) continue;              // no live wmBuf => omit (rest-pose fallback downstream)
            sl.lids[w] = avatarLids[i];
            float* dst = sl.mats.data() + (size_t)w * (size_t)g_jsNJ * 16;
            // ROOT LIFT: added to the joint's z translation (row-major element 11), the same single
            // float add as PaletteEngine.hs jointLookupFromBufs / packJointMats (raiseZ), so the
            // [JOINTSNAP-ORACLE] stays bit for bit. 0 leaves the copy untouched.
            const float dz = rootDz ? rootDz[i] : 0.0f;
            for (int j = 0; j < njW; ++j) {
                const int gi = g_slotToGlobal[j];
                if (gi < 0) { std::memset(dst + (size_t)j * 16, 0, 16 * sizeof(float)); continue; }
                std::memcpy(dst + (size_t)j * 16, src + (size_t)gi * 16, 16 * sizeof(float));
                if (dz != 0.0f) dst[(size_t)j * 16 + 11] += dz;
            }
            ++w;
        }
    }
    sl.n = w;

    // Release-store: everything written above HAPPENS-BEFORE any worker acquire that
    // observes this index. This is the whole ordering argument.
    g_jsPublished.store((int32_t)slot, std::memory_order_release);
    if (slotReuseNOut) *slotReuseNOut = g_jsSlotReuseN;
    return slot;
}

SCENE_API const float* scene_joint_snapshot_acquire(uint32_t* nOut,
                                                    const uint32_t** lidsOut,
                                                    uint32_t* tokOut)
{
    if (nOut)    *nOut    = 0;
    if (lidsOut) *lidsOut = nullptr;
    if (tokOut)  *tokOut  = JS_TOK_NONE;
    if (g_jsNJ == 0) return nullptr;         // nothing published yet

    // Claim, then RE-READ. Without the re-read there is a window in which two
    // publishes complete between our load of 'published' and our store of 'claimed',
    // the second of which could legally select the slot we are about to claim. If
    // 'published' still names our slot after the claim landed, no publish can be
    // writing it: a publish into slot s requires lastPub != s, and lastPub == s.
    int32_t s = -1;
    for (int tries = 0; tries < 4; ++tries) {
        s = g_jsPublished.load(std::memory_order_acquire);
        if (s < 0) return nullptr;
        g_jsClaimed.store(s, std::memory_order_release);
        if (g_jsPublished.load(std::memory_order_acquire) == s) break;
        s = -1;
    }
    if (s < 0) {                             // did not converge: no snapshot this build
        g_jsClaimed.store(-1, std::memory_order_release);
        return nullptr;
    }
    JointSnapSlot& sl = g_jsSlots[s];
    if (nOut)    *nOut    = sl.n;
    if (lidsOut) *lidsOut = sl.lids.data();
    if (tokOut)  *tokOut  = (uint32_t)s;
    return sl.mats.data();
}

SCENE_API void scene_joint_snapshot_release(uint32_t tok) {
    if (tok >= JS_SLOTS) return;             // includes JS_TOK_NONE
    int32_t expected = (int32_t)tok;
    // CAS, not a bare store: a stale token must never clear a NEWER claim.
    g_jsClaimed.compare_exchange_strong(expected, -1,
                                        std::memory_order_release,
                                        std::memory_order_relaxed);
}

SCENE_API uint32_t scene_joint_snapshot_should_publish(uint32_t eager,
                                                       uint32_t* pacedSkipNOut)
{
    uint32_t go = eager ? 1u
                        : (g_jsIntent.load(std::memory_order_acquire) ? 1u : 0u);
    if (!go) ++g_jsPacedSkipN;
    if (pacedSkipNOut) *pacedSkipNOut = g_jsPacedSkipN;
    return go;
}

SCENE_API void scene_joint_snapshot_intent(void) {
    g_jsIntent.store(1, std::memory_order_release);
}

SCENE_API uint32_t scene_joint_snapshot_abi(void) { return 3; }

SCENE_API uint32_t scene_resolve_num_attach_joints(void) {
    return (uint32_t)g_numAttachJoints;
}

SCENE_API uint32_t scene_resolve_attachment_probe_rows(
    uint32_t avatarLocalId, uint32_t attachId,
    SceneAttachmentProbe* out, uint32_t maxOut)
{
    CullState& st = drawReadState();
    uint32_t n = 0;
    for (const SceneAttachmentProbe& r : st.attachmentProbe) {
        if (avatarLocalId && r.avatarLocalId != avatarLocalId) continue;
        if (attachId && r.attachId != attachId) continue;
        if (out && n < maxOut) out[n] = r;
        ++n;
    }
    return n;
}

// ============================================================================
// JOBSYS-1 Part 2 — ARM GATES + THE PHASE BRACKET.
//
// Both arms ship DEFAULT-ON and are opt-OUT. `=0` restores the previous code path
// verbatim (not a re-transcription: the old statements are still the ones that
// run under the =0 arm), so a bisect against this increment is a one-env flip.
// ============================================================================

// (xformFlatOn / hashReuseOn / resolveOracleOn are defined above CullState — the
// lookup accessors need them and sit earlier in the file.)

// ---- the phase bracket -----------------------------------------------------
// Accumulates wall time per phase and prints every kBrkWindow calls. Six
// steady_clock reads per resolve (~120 ns total against a ~1.9 ms call) — below
// the noise floor of the thing it measures, and DEFAULT ON, because a bracket that
// only exists under a flag cannot price a shipped build.
//
// SPLIT BY ARM. `hit` = the HASHREUSE fast path, `miss` = the full rebuild. The
// miss rows are the UNMODIFIED phase-1/2 code, so the two columns are an
// in-process, same-data, same-regime before/after — the ripout4 trick, which is
// the only honest before-number available from a single leg.
// EVERY accumulator here is thread_local, and that is load-bearing, not tidiness.
// g_render (render thread) and the SDB worker's own CullState resolve CONCURRENTLY
// (the reason the parresolve lane put its scratch in CullState rather than a file
// static). File-static accumulators would therefore be a genuine data race — on the
// instrument, which is the worst place for one: a raced counter produces a number
// that looks like a measurement. Per-thread windows also SEPARATE the two resolves,
// which is strictly more informative than a blended average of two different
// workloads. `bt=` names the thread so two interleaved windows are never confused.
namespace brk {
    using clock_t_ = std::chrono::steady_clock;
    inline double msSince(clock_t_::time_point a, clock_t_::time_point b) {
        return std::chrono::duration<double, std::milli>(b - a).count();
    }
    struct Acc {
        double jb = 0, scan = 0, parse = 0, hash = 0, par2 = 0, emit = 0, total = 0;
        uint64_t n = 0, nIn = 0, nOut = 0;
        void add(double a, double b, double c, double d, double e, double f,
                 uint32_t cnt, uint32_t emitted) {
            jb += a; scan += b; parse += c; hash += d; par2 += e; emit += f;
            // total = the SUM OF THE PARTS, deliberately, not (end - start). The
            // gap between them is oracle work, and no published timing may contain
            // oracle work (the ripout4/ripout5b standard).
            total += a + b + c + d + e + f;
            ++n; nIn += cnt; nOut += emitted;
        }
    };
    static std::atomic<uint32_t> g_nextBt{0};
    static thread_local uint32_t t_bt          = 0xFFFFFFFFu;  // lazily assigned
    static thread_local Acc      t_hit, t_miss;
    static thread_local uint64_t t_calls       = 0;
    static thread_local uint64_t t_dupCum      = 0;   // cumulative duplicate-lid inserts (expect 0)
    static thread_local uint64_t t_dupFrames   = 0;   // calls where dupN != 0 (fallback engaged)
    // The two containers, built from the SAME emitted rows on ORACLE SAMPLES ONLY.
    // This is the in-process C-vs-F for the container swap: same process, same
    // frame, same data, no second launch and no cross-leg crowd drift.
    static thread_local double   t_legacyXfMs  = 0;   // std::unordered_map build (the BEFORE)
    static thread_local uint64_t t_legacyXfN   = 0;
    static thread_local double   t_flatXfMs    = 0;   // XformStore build       (the AFTER)
    static thread_local uint64_t t_flatXfN     = 0;
    static const uint64_t kBrkWindow = 240;
    inline uint32_t bt() {
        if (t_bt == 0xFFFFFFFFu) t_bt = g_nextBt.fetch_add(1, std::memory_order_relaxed);
        return t_bt;
    }
}

// ---- the oracles -----------------------------------------------------------
// Sampled first 20 calls, then 1-in-240, matching the existing resolve-shadow
// cadence so oracle work never lands on consecutive published frames.
static inline bool r2SampleThis(uint64_t call) {
    return call < 20 || (call % 240) == 0;
}
// thread_local for the same reason as brk:: above — a raced oracle counter is worse
// than no oracle, because it still prints a number.
namespace r2ora {
    // XFORMFLAT identity oracle: rebuild the legacy std::unordered_map from the
    // SAME emitted rows and byte-compare every row against what the flat store
    // answers, BOTH ways round (lid-keyed probe AND direct index).
    static thread_local uint64_t xfSamples = 0, xfRows = 0, xfBytes = 0, xfMismatch = 0;
    static thread_local long long xfFirstDiffRow = -1;
    static thread_local uint32_t  xfFirstDiffLid = 0;
    // HASHREUSE staleness oracle: on a REUSED call, rebuild lidIndex + parentIdx
    // from scratch and compare against the array that was reused. A stale topology
    // shows up here as a parentIdx mismatch BEFORE it can reach a transform.
    static thread_local uint64_t hrSamples = 0, hrRows = 0, hrMismatch = 0;
    static thread_local long long hrFirstDiffRow = -1;
    static thread_local uint64_t hrReuseCalls = 0, hrRebuildCalls = 0;
}

// ---- D2 probe cadence + accumulators ---------------------------------------
// ⛔ CADENCE LAW (§7 law 14). Occupied phases in the frame today: 30, 64, 97, 113,
// 120, 211, 240, 601. This file already runs TWO oracles and its bracket window on
// 240 (r2SampleThis / kBrkWindow above). 181 is prime, is not in the occupied set,
// and is coprime to every member of it. The offset 23 puts the FIRST sample outside
// r2SampleThis's `call < 20` warm-up window, so no TIMED probe ever shares a call
// with the XFORMFLAT map rebuild — which would have made the sampler measure the
// other oracle. Joint 181x240 cycle admits one coincidence per 43440 calls; a 300 s
// leg is ~7000 calls, so zero expected, and d2ora::collide counts them so the claim
// is checkable rather than asserted.
static const uint64_t kD2Period = 181;
static const uint64_t kD2Phase  = 23;
static inline bool d2SampleThis(uint64_t call) { return (call % kD2Period) == kD2Phase; }

namespace d2ora {
    // thread_local for the reason stated above brk:: — g_render and the SDB worker
    // resolve concurrently and a raced instrument still prints a number.
    static thread_local uint64_t samples = 0;
    static thread_local uint64_t collide = 0;   // samples that also hit r2SampleThis
    // Per-sample sums (means printed).
    static thread_local uint64_t nWalkedCum = 0;
    static thread_local uint64_t legVisits = 0, memoVisits = 0, memoEvals = 0, memoHits = 0;
    static thread_local double   legWalkMs = 0.0, memoWalkMs = 0.0;
    // PRIMARY-A / PRIMARY-B tallies. These are the merge gate, so they are counted
    // as FAILURES, not averaged: any nonzero is a hard fail.
    static thread_local uint64_t evalIdentityFails = 0;   // memoEvals != nWalked
    static thread_local uint64_t armProofFails     = 0;   // shipped counts match neither reference
    static thread_local uint64_t truncSeen         = 0;   // cumulative RWM_TRUNC returns (depth cap bound at all)
    // The value-identity oracle.
    static thread_local uint64_t cmp = 0, mism = 0;
    static thread_local long long firstDiffIdx = -1;
    static thread_local uint32_t  firstDiffLid = 0;
    // ---- PASS-ORDER CONTROL (added after the shakedown leg, and it is the
    // difference between a mechanism and a guess). The first shakedown reported
    // stepRatio == 1.0000 (the memo removes ZERO ancestor descents on this bench)
    // and STILL showed the memo walk running ~2x faster. Two explanations fit:
    //   (a) the second pass runs on a cache the first pass just warmed -> artifact;
    //   (b) the memo's 32 B/entry + L1-resident flag array genuinely beat random
    //       56 B reads into the ~1 MB objs array -> a LOCALITY win, real but not
    //       the win this rung was designed to deliver.
    // Four passes, L M L2 M2, settle it: (L vs L2) IS the cache-warming magnitude,
    // measured rather than argued, and (L2 vs M2) is the warm-vs-warm comparison
    // that (a) cannot explain.
    static thread_local double leg2WalkMs = 0.0, memo2WalkMs = 0.0;
    // ---- DEPTH HISTOGRAM. The campaign priced D2 off a census on ANOTHER capture
    // (n=7725, maxDepth=3, redundancyFactor 1.934). This bench measures 0.856, and
    // the step identity implies max chain depth 1 -- but implying is not measuring,
    // and this is the single most decision-relevant number for the rung. Same shape
    // as [PARRESOLVE-DEPTH] so the two are directly comparable.
    static thread_local uint64_t depthHist[9] = {0,0,0,0,0,0,0,0,0};
    static thread_local uint64_t maxDepthSeen = 0;
}

// ---------------------------------------------------------------------------
// lane-HPFEED SDBW (2026-11-26) -- HUD CANDIDATE ROWS.   PIN class: FREE (POD in, POD out).
// ---------------------------------------------------------------------------
// The SDB worker's HUD list is ~40 rows, but Haskell found them by trying EVERY nearby row
// (buildHudResolved: one parent Map.lookup per row over ~21k rows, 3.4-3.9 ms per bundle on the
// 1700). The resolve has just built the same table with parent indices, so the selection is done
// here and Haskell runs its unchanged HUD transform on the candidates only.
//
// THE SET IS A SUPERSET BY DESIGN, never a verdict. A non-avatar row is a candidate when its
// parent walk INSIDE this table (at most 64 hops) either
//   (a) visits a row whose state byte is a HUD attachment point, or
//   (b) stops at a nonzero parentId that is not in the table, or
//   (c) runs out of hops.
// Haskell's resolveHUDTransform accepts a row only if its chain (walked in the WHOLE object map,
// a superset of this table) ends at a HUD-state root within 64 levels. Every such chain either
// reaches that root inside this table (a), or leaves the table first (b), or is cut by the hop
// cap (c). So no accepted row is missing, and Haskell re-applies its full test to each candidate.
// Nothing here assumes the nearby set is ancestor-closed.
//
// Emitted in INPUT order (lid-ascending as marshaled), which is the order the Haskell fold walks.
// Default ON; OPENGIRL_SDBW_HUD=0 skips the pass (the export then reports "not available").
//
// CHANGE BOTH: the proof above is against resolveHUDTransformGo (src/Viewer/PrimGeom.hs) and the
// row tests in buildHudResolved (src/Viewer/SceneResolve.hs). Change either and this rule with it.
// It also needs this table's rows and the Haskell walk's rows to agree on pcode, state and parentId,
// and they are not the same records. This table holds the worker's RAW records, marshaled by
// pokeResolveInputFrom (src/Viewer/SceneFFI.hs; the Storable poke of sceneObjectToResolveInput on the
// OPENGIRL_INC5_MARSHAL=0 lane). The walk reads objAng, the records after the worker's angVel patch
// (applyAngVelFrom via patchOne / applyAngVelLocal, src/Viewer/SceneDoubleBuffer.hs), which today
// rewrites soRotX..W only. A patch or marshal change that touches pcode, state or parentId can drop
// HUD rows with no fallback and no witness, and the selftest cannot see it (it patches with its own
// rotation-only stand-in): keep those fields out of the patch, or change this rule with it.
// The sdbw-hud-selftest exe (app/SdbwHudSelftest.hs) checks the pair through the shipped export.
static bool sdbwHudOn() {
    static const bool on = []{
        const char* v = og_getenv("OPENGIRL_SDBW_HUD");
        return !(v && v[0] == '0');
    }();
    return on;
}

static void sdbwBuildHudCandidates(CullState& st, const std::vector<RObj>& objs) {
    st.sdbwHudCand.clear();
    const size_t n = objs.size();
    for (size_t i = 0; i < n; ++i) {
        if (objs[i].pcode == 47) continue;                         // the Haskell fold drops avatar rows first
        bool cand = false;
        size_t cur = i;
        for (int hop = 0; ; ++hop) {
            if (hop >= 64) { cand = true; break; }                 // (c)
            const RObj& o = objs[cur];
            if (isHUDAttachment(o.state)) { cand = true; break; }  // (a)
            if (o.parentId == 0) break;                            // a root that is not a HUD point
            if (o.parentIdx < 0) { cand = true; break; }           // (b)
            if (objs[(size_t)o.parentIdx].pcode == 47) break;      // avatar parent: o.state was tested above
            cur = (size_t)o.parentIdx;
        }
        if (cand) st.sdbwHudCand.push_back(objs[i].lid);
    }
    st.sdbwHudValid = true;
}

static uint32_t sceneResolveTransformsImpl(CullState& st,
    const ResolveInput* in, uint32_t count,
    const uint8_t* selfUUID, float angvelTime,
    const uint32_t* avatarLids, const float* jointMats, uint32_t nAvatars,
    OutXform* out, uint32_t maxOut)
{
    // POST-TP STALENESS FIX: st.resolvedCull is the C++ cull's input domain and is
    // cleared+repushed ONLY inside the resolve emit loop below (line ~619). On the
    // early-out paths (null buffers, OR an EMPTY input frame — count==0, e.g. the
    // first frames after a cross-region TP into a sparse region where the
    // objectsAngVel∩nearbyAll intersection is momentarily empty) the emit loop is
    // skipped, so st.resolvedCull would RETAIN the previous frame's rows — OLD-region
    // lids. The C++ cull (scene_cull_and_diff) then iterates those stale rows and
    // reports an in-frustum set the Haskell frustumCull (over the empty `resolved`
    // == this call's 0-row return) does NOT — phantom old-region avatars at the new
    // region (oracle: hsN=0 cppN=50, onlyCpp=[consecutive old-region lids]). Clear
    // the cull domain here so an empty resolve produces an empty cull domain,
    // keeping st.resolvedCull domain-coupled to the resolve emit set on EVERY path.
    ++st.resolveGen;  // A1 step-1 freshness: bump on every entry (incl. early-outs)
    st.sdbwHudCand.clear();     // lane-HPFEED SDBW: never serve a previous call's candidates
    st.sdbwHudValid = false;
    if (!in || !out || count == 0) {
        st.resolvedCull.clear();
        st.attachmentProbe.clear();
        st.resolvedXform.clear();
        // JOBSYS-1: the flat store must be cleared on EVERY early-out for the same
        // reason the map is — an empty resolve must produce an empty lookup domain,
        // or a post-TP frame serves OLD-region transforms to the draw builder. The
        // topology cache is invalidated here too: a count==0 frame is exactly the
        // cross-region TP shape, and a recycled localId after KillObject would
        // otherwise let a stale parentIdx survive into a different scene.
        st.xstore.beginFrame();
        st.topoValid = false;
        return 0;
    }
    initGlobalToSlot();

    const auto brkT0 = brk::clock_t_::now();

    // Build the per-frame joint buffer view.
    JointBuf jb;
    jb.avatarLids = avatarLids;
    jb.jointMats  = jointMats;
    jb.nAvatars   = nAvatars;
    jb.nj         = g_numAttachJoints;
    if (avatarLids && jointMats && nAvatars > 0 && g_numAttachJoints > 0) {
        jb.lidToSlot.reserve(nAvatars * 2);
        for (uint32_t s = 0; s < nAvatars; ++s) jb.lidToSlot.emplace(avatarLids[s], s);
    } else {
        jb.nj = 0;  // no buffer => rest-pose only (matches noJointLookup)
    }

    const auto brkT1 = brk::clock_t_::now();

    // ---- 0. TOPOLOGY IDENTITY SCAN (JOBSYS-1 HASHREUSE gate) -------------------
    // parentIdx depends on the input's localId and parentId columns and on NOTHING
    // ELSE — phase 1 builds lidIndex from localId alone, phase 2 resolves parentId
    // through it. So if both columns are byte-for-byte what they were on the call
    // that produced st.topoParentIdx, that array is still the right answer and the
    // hash build below is pure waste. Two u32 compares per row, measured at 0.007 ms
    // /7435 rows against 0.499 ms for the build it replaces.
    //
    // This scan reads the SAME cache lines the parse loop reads immediately after,
    // so it also prefetches them; the marginal cost is smaller than the standalone
    // number suggests.
    //
    // FAIL-SAFE DIRECTION: any doubt whatsoever (arm off, no cache, count changed,
    // one row different) falls through to the full rebuild, which is the unmodified
    // code. There is no path on which a mismatch is resolved in favour of the cache.
    bool topoReuse = hashReuseOn() && st.topoValid
                     && st.topoPar.size() == (size_t)count
                     && st.topoLid.size() == (size_t)count
                     && st.topoParentIdx.size() == (size_t)count;
    if (topoReuse) {
        for (uint32_t i = 0; i < count; ++i) {
            if (in[i].localId != st.topoLid[i] || in[i].parentId != st.topoPar[i]) {
                topoReuse = false;
                break;
            }
        }
    }
    const auto brkT2 = brk::clock_t_::now();

    // 1. Parse the snapshot -> flat RObj[], apply angVel (self-excluded).
    std::vector<RObj> objs;
    objs.reserve(count);
    const bool petOn = scene_animesh_draw_enabled() != 0;   // PETS PLACEMENT: OPENGIRL_ANIMESH_DRAW=0 = master's rule
    for (uint32_t i = 0; i < count; ++i) {
        const ResolveInput& c = in[i];
        RObj r;
        r.lid      = c.localId;
        r.parentId = c.parentId;
        r.pcode    = c.pcode;
        r.state    = c.state;
        r.petDraw  = (petOn && c.petDraw != 0) ? 1 : 0;   // PETS PLACEMENT: the row's draw class (ResolveInput @78)
        r.pos      = { c.posX, c.posY, c.posZ };
        r.scale    = { c.scaleX, c.scaleY, c.scaleZ };
        // Reused topology writes the answer straight in; otherwise -1 exactly as
        // before, and phase 2 below fills it.
        r.parentIdx = topoReuse ? st.topoParentIdx[i] : -1;
        Q raw = { c.rotX, c.rotY, c.rotZ, c.rotW };
        bool isSelf = selfUUID && (std::memcmp(c.fullId, selfUUID, 16) == 0);
        r.rot = isSelf ? raw : applyAngVel(raw, c.angVelX, c.angVelY, c.angVelZ, angvelTime);
        objs.push_back(r);
    }
    const auto brkT3 = brk::clock_t_::now();

    // 1b / 2. The lidIndex build + the parentIdx pass — SKIPPED WHOLESALE on reuse.
    std::unordered_map<uint32_t, int> lidIndex;
    if (!topoReuse) {
        lidIndex.reserve(count * 2);
        for (uint32_t i = 0; i < count; ++i) lidIndex.emplace(in[i].localId, (int)i);
    }
    const auto brkT4 = brk::clock_t_::now();
    if (!topoReuse) {
        // 2. Resolve parentIdx (array index of each object's parent, or -1).
        for (uint32_t i = 0; i < count; ++i) {
            if (objs[i].parentId != 0) {
                auto it = lidIndex.find(objs[i].parentId);
                if (it != lidIndex.end()) objs[i].parentIdx = it->second;
            }
        }
        // Re-arm the cache for the next call. Stored from `objs`, i.e. from the
        // values that were actually USED this call, not from a second read of `in`
        // — so the cache cannot describe a different input than the one resolved.
        if (hashReuseOn()) {
            st.topoLid.resize(count);
            st.topoPar.resize(count);
            st.topoParentIdx.resize(count);
            for (uint32_t i = 0; i < count; ++i) {
                st.topoLid[i]       = objs[i].lid;
                st.topoPar[i]       = objs[i].parentId;
                st.topoParentIdx[i] = objs[i].parentIdx;
            }
            st.topoValid = true;
        }
        ++r2ora::hrRebuildCalls;
    } else {
        ++r2ora::hrReuseCalls;
    }
    // lane-HPFEED SDBW: HUD candidates over the table just built. parentIdx is final here on both
    // the rebuild and the reuse arm. Sited BEFORE brkT5 on purpose: the cost lands inside the
    // published T4->T5 phase, not in the oracle gap below, which is charged to no phase.
    // Never for g_render: the render-thread resolve keeps its a851 work exactly.
    if (&st != &g_render && sdbwHudOn()) sdbwBuildHudCandidates(st, objs);
    const auto brkT5 = brk::clock_t_::now();

    // ---- HASHREUSE STALENESS ORACLE ------------------------------------------
    // NOTE THE BRACKET BOUNDARY: brkT5 was taken ABOVE this block and brkT5b is taken
    // BELOW it, so the oracle's own cost lands in the gap between two windows and is
    // charged to NO published phase — and `total` is the sum of the parts rather than
    // (end - start), so it cannot leak in there either.
    // On a sampled REUSED call, rebuild lidIndex + parentIdx from scratch and
    // compare row by row against the array that was actually used. This is the
    // negative control: it does not ask whether the scan is a good idea, it asks
    // whether the answer it authorised is the answer the full build produces. The
    // counts it prints are the proof it is not vacuous — a reuse-oracle that never
    // sampled a reused call would report a clean 0/0.
    const uint64_t r2call = brk::t_calls;
    if (topoReuse && resolveOracleOn() && r2SampleThis(r2call)) {
        std::unordered_map<uint32_t, int> chkIndex;
        chkIndex.reserve(count * 2);
        for (uint32_t i = 0; i < count; ++i) chkIndex.emplace(in[i].localId, (int)i);
        uint64_t bad = 0;
        for (uint32_t i = 0; i < count; ++i) {
            int want = -1;
            if (in[i].parentId != 0) {
                auto it = chkIndex.find(in[i].parentId);
                if (it != chkIndex.end()) want = it->second;
            }
            if (objs[i].parentIdx != want) {
                if (r2ora::hrFirstDiffRow < 0) r2ora::hrFirstDiffRow = (long long)i;
                ++bad;
            }
        }
        ++r2ora::hrSamples;
        r2ora::hrRows     += count;
        r2ora::hrMismatch += bad;
        if (bad) {
            std::fprintf(stderr,
                "[RESOLVE-R2-ORACLE] HASHREUSE MISMATCH call=%llu rows=%u bad=%llu firstRow=%lld\n",
                (unsigned long long)r2call, count, (unsigned long long)bad,
                r2ora::hrFirstDiffRow);
            std::fflush(stderr);
        }
    }

    const auto brkT5b = brk::clock_t_::now();

    // 3. Resolve + emit.
    st.resolvedCull.clear();                                              // SLICE 1: cull snapshot, kept == out[0..n)
    st.attachmentProbe.clear();
    if (xformFlatOn()) {
        st.xstore.ensure(count);
        st.xstore.beginFrame();
        st.xstore.rows.reserve(count);
        st.resolvedXform.clear();      // the opt-out arm's container stays EMPTY
    } else {
        st.xstore.beginFrame();        // keep the flat store's domain empty+coupled too
        st.resolvedXform.clear();                                         // A1 step-1: authoritative xform lookup, kept == out[0..n)
        st.resolvedXform.reserve(count * 2);
    }
    // ---- D2 RESOLVE-MEMO arm setup --------------------------------------------
    // The flag array is CLEARED HERE, every call, unconditionally. That single
    // statement is the whole lifetime argument: a memo entry can never outlive the
    // `objs` array that produced it, which is precisely what the banked
    // g_skXformMemo landmine (draw_builder.cpp:10693-10696) lacked. ~18 KB memset
    // against a ~2.6 ms bracket; chosen over a generation stamp deliberately,
    // because "one auditable line" beats "a wrap argument to get wrong".
    // memoVal is resized but never cleared — a value is only ever read behind a
    // MEMO_OK flag, so stale bytes are unreachable by construction.
    const bool memoArm = resolveMemoOn();
    rmemo::t_negctl = resolveMemoNegctlOn();
    if (memoArm) {
        if (st.memoVal.size() < (size_t)count) st.memoVal.resize(count);
        st.memoFlag.assign(count, MEMO_UNSET);
    }
    uint8_t* mFlag = memoArm ? st.memoFlag.data() : nullptr;
    MemoVal* mVal  = memoArm ? st.memoVal.data()  : nullptr;
    rmemo::t_visits = 0; rmemo::t_evals = 0; rmemo::t_hits = 0;
    uint32_t nWalked = 0;   // top-level walk calls this call == the probe's index range

    uint32_t n = 0;
    for (uint32_t i = 0; i < count && n < maxOut; ++i) {
        V3 wp; Q wr; int32_t need = 0;
        ++nWalked;
        // ONE branch on a call-invariant bool selects the arm. The =0 path is the
        // ORIGINAL statement, unchanged, so a bisect is a one-env flip.
        const bool resolved = memoArm
            ? (resolveWalkMemo(objs, (int)i, RESOLVE_DEPTH, jb, mFlag, mVal, wp, wr, need) == RWM_OK)
            : resolveWalk(objs, (int)i, RESOLVE_DEPTH, jb, wp, wr);
        if (!resolved) continue;                                              // skipped (HUD/orphan/depth/unknown-attach)
        if (attachmentProbeEnabled() && objs[i].state > 0 && objs[i].parentIdx >= 0) {
            const RObj& parent = objs[objs[i].parentIdx];
            if (parent.pcode == 47) {
                SceneAttachmentProbe pr{};
                V3 probePos; Q probeRot;
                if (resolveAttachment(objs[i], parent, parent.lid, jb,
                                      probePos, probeRot, &pr))
                    st.attachmentProbe.push_back(pr);
            }
        }
        OutXform& ox = out[n];
        ox.localId = objs[i].lid;
        buildModelMatrix(wp, wr, objs[i].scale, ox.mm);
        V3 ec = slToEngine(wp);                                          // world center, engine space
        ox.wc[0] = ec.x; ox.wc[1] = ec.y; ox.wc[2] = ec.z;
        // radius (PrimGeom.hs:347-356): avatar->3.0; attachment(parent!=0)->max(mx*0.87,3.0); else mx*0.87
        float mx = objs[i].scale.x;
        if (objs[i].scale.y > mx) mx = objs[i].scale.y;
        if (objs[i].scale.z > mx) mx = objs[i].scale.z;
        if (objs[i].pcode == 47)        ox.wr = 3.0f;
        else if (objs[i].parentId != 0) ox.wr = (mx * 0.87f > 3.0f) ? mx * 0.87f : 3.0f;
        else                            ox.wr = mx * 0.87f;
        // SLICE 1: stash the cull input for THIS emitted row — strictly inside the
        // ++n block so st.resolvedCull.size() == n and the snapshot domain ==
        // the Haskell `resolved` set (skipped objects are absent on both sides).
        ResolvedCull rc;
        rc.localId  = objs[i].lid;
        rc.parentId = objs[i].parentId;
        rc.pcode    = objs[i].pcode;
        rc._pad[0] = 0; rc._pad[1] = 0; rc._pad[2] = 0;
        rc.wc[0] = ox.wc[0]; rc.wc[1] = ox.wc[1]; rc.wc[2] = ox.wc[2];
        rc.wr    = ox.wr;
        st.resolvedCull.push_back(rc);
        // A1 step-1: stash the authoritative transform for the draw builder, in
        // lock-step with st.resolvedCull (same ++n block, same domain). lids are
        // unique per frame so the map insert never collides.
        ResolvedXform rx;
        std::memcpy(rx.mm, ox.mm, sizeof(rx.mm));
        rx.wc[0] = ox.wc[0]; rx.wc[1] = ox.wc[1]; rx.wc[2] = ox.wc[2];
        rx.wr    = ox.wr;
        if (xformFlatOn()) {
            // rows.size() BEFORE the push == this row's emit index == n, which is
            // the index st.resolvedCull just took. One statement keeps all three
            // domains (out[], resolvedCull, xstore.rows) coupled to the ++n block.
            st.xstore.put(objs[i].lid, (uint32_t)st.xstore.rows.size());
            st.xstore.rows.push_back(rx);
        } else {
            st.resolvedXform[objs[i].lid] = rx;
        }
        ++n;
    }
    // D2: snapshot the SHIPPED path's own walk counts for THIS call, before anything
    // else can touch them. PRIMARY-B compares these against the two in-call
    // references the probe builds below — and which one they equal IS the arm proof.
    const uint64_t shipVisits = rmemo::t_visits;
    const uint64_t shipEvals  = rmemo::t_evals;
    const uint64_t shipHits   = rmemo::t_hits;
    // SLICE 1 coupling invariant (HARD): the snapshot stays domain-coupled to the
    // resolve emit set. A future change that pushes outside the ++n block (or skips
    // a push) breaks the later cull's skip-set parity silently — assert it here.
    if (st.resolvedCull.size() != (size_t)n) {
        std::fprintf(stderr,
            "[RESOLVECULL] FATAL: st.resolvedCull.size()=%zu != n=%u — cull snapshot "
            "desynced from resolve emit set (push_back not coupled to ++n block)\n",
            st.resolvedCull.size(), n);
        std::fflush(stderr);
        std::abort();
    }
    // JOBSYS-1: the SAME coupling invariant for the flat store. The ByIndex consumer
    // indexes xstore.rows with an index it took from resolvedCull, so a size skew is
    // an out-of-range read waiting to happen, not a telemetry defect. Same FATAL
    // class as above, for the same reason.
    if (xformFlatOn() && st.xstore.rows.size() != (size_t)n) {
        std::fprintf(stderr,
            "[RESOLVECULL] FATAL: st.xstore.rows.size()=%zu != n=%u — flat xform store "
            "desynced from resolve emit set (push_back not coupled to ++n block)\n",
            st.xstore.rows.size(), n);
        std::fflush(stderr);
        std::abort();
    }
    const auto brkT6 = brk::clock_t_::now();

    // ---- XFORMFLAT IDENTITY ORACLE + the legacy-arm timing ---------------------
    // On a sampled call, build the LEGACY std::unordered_map from the same emitted
    // rows and byte-compare it against the flat store BOTH ways:
    //   (a) lid-keyed  : xstore.find(lid) must reach a row memcmp-equal to map[lid]
    //   (b) by index   : xstore.rows[i] must be memcmp-equal to map[rows[i].lid]
    // (b) is the one that matters — it is the assumption the ByIndex consumer makes
    // when it skips the hash entirely, and it is exactly what a duplicate localId
    // would break. memcmp rather than float ==: the NaN guard means NaNs legitimately
    // reach mm/wc, and NaN != NaN would report a schedule-independent value as a
    // difference (the false alarm that would eat this gate).
    //
    // The map build is TIMED here and reported as legacyXf — the C-arm number for
    // the container swap, taken in-process on the same frame and the same rows, so
    // the before/after does not depend on a second launch.
    if (xformFlatOn() && resolveOracleOn() && r2SampleThis(r2call) && n > 0) {
        const auto o0 = brk::clock_t_::now();
        std::unordered_map<uint32_t, ResolvedXform> legacy;
        legacy.reserve((size_t)count * 2);
        for (uint32_t i = 0; i < n; ++i) legacy[st.resolvedCull[i].localId] = st.xstore.rows[i];
        const auto o1 = brk::clock_t_::now();
        // The SAME rows into a scratch XformStore, so the two containers are timed
        // symmetrically on identical data on the same frame. `legacyXf` vs `flatXf`
        // in the bracket line IS the container A/B, and it needs no second launch and
        // survives crowd drift by construction. The scratch store is function-local
        // and touches nothing the frame reads.
        static thread_local XformStore scratch;
        scratch.ensure(count);
        scratch.beginFrame();
        scratch.rows.reserve(count);
        for (uint32_t i = 0; i < n; ++i) {
            scratch.put(st.resolvedCull[i].localId, (uint32_t)scratch.rows.size());
            scratch.rows.push_back(st.xstore.rows[i]);
        }
        const auto o2 = brk::clock_t_::now();
        brk::t_legacyXfMs += brk::msSince(o0, o1);  ++brk::t_legacyXfN;
        brk::t_flatXfMs   += brk::msSince(o1, o2);  ++brk::t_flatXfN;

        uint64_t bad = 0;
        for (uint32_t i = 0; i < n; ++i) {
            const uint32_t lid = st.resolvedCull[i].localId;
            auto it = legacy.find(lid);
            const int fi = st.xstore.find(lid);
            if (it == legacy.end() || fi < 0 || (uint32_t)fi >= n) { ++bad; }
            else if (std::memcmp(&st.xstore.rows[fi], &it->second, sizeof(ResolvedXform)) != 0
                  || std::memcmp(&st.xstore.rows[i],  &it->second, sizeof(ResolvedXform)) != 0) {
                ++bad;
            }
            if (bad && r2ora::xfFirstDiffRow < 0) {
                r2ora::xfFirstDiffRow = (long long)i;
                r2ora::xfFirstDiffLid = lid;
            }
        }
        ++r2ora::xfSamples;
        r2ora::xfRows     += n;
        r2ora::xfBytes    += (uint64_t)n * sizeof(ResolvedXform);
        r2ora::xfMismatch += bad;
        if (bad) {
            std::fprintf(stderr,
                "[RESOLVE-R2-ORACLE] XFORMFLAT MISMATCH call=%llu rows=%u bad=%llu "
                "firstRow=%lld firstLid=%u\n",
                (unsigned long long)r2call, n, (unsigned long long)bad,
                r2ora::xfFirstDiffRow, r2ora::xfFirstDiffLid);
            std::fflush(stderr);
        }
    }

    // ============================================================================
    // D2 — THE WALK PROBE: the value-identity oracle AND the magnitude A/B, in one
    // sampled pass, over the SAME frozen `objs` the call just resolved.
    //
    // WHY IT IS HERE AND NOT UNDER THE ARM GATE. Gating this on resolveMemoOn()
    // would make it vacuous on the off-arm and would destroy the off-arm baseline —
    // and §7 law 2 says a bar built on an unmeasured baseline is a defect. It runs
    // on BOTH arms, under the existing resolveOracleOn() gate, so one leg yields the
    // legacy reference, the memo reference and the shipped path's own counts.
    //
    // WHY IT IS AFTER brkT6. No published number may contain oracle work (the
    // ripout4/ripout5b standard, restated above at the R2 oracles, and `total` is
    // the SUM OF THE PARTS rather than end-start so it cannot leak in there either).
    //
    // WHY BOTH WALKS RUN HERE RATHER THAN COMPARING TWO LEGS. `emit` is an
    // O(candidates) bracket dominated by buildModelMatrix / xstore.put / two
    // push_backs, and nIn drifts 4% between launches. Timing both walks over ONE
    // frozen array in ONE call is crowd-drift-immune by construction — the same
    // trick the legacyXf/flatXf container A/B directly above uses, for the same
    // reason. ⚠ It measures the walk in ISOLATION, so it is an IDEALISED figure;
    // the enclosing-wall check is the emit falsifier in the result doc, not this.
    // ============================================================================
    if (resolveOracleOn() && nWalked > 0) {
        if (d2SampleThis(r2call)) {
            // Scratch is function-static thread_local (the precedent directly above:
            // `static thread_local XformStore scratch`). NOT file-static: two
            // CullStates resolve concurrently. Consumed entirely within this call.
            struct WR { V3 pos; Q rot; uint8_t ok; };
            static thread_local std::vector<WR> legRes, memoRes;
            static thread_local std::vector<uint8_t> pFlag;
            static thread_local std::vector<MemoVal> pVal;
            legRes.resize(nWalked); memoRes.resize(nWalked);

            // ---- pass H: the DEPTH CENSUS. UNTIMED, and deliberately first. -----
            // Per-object chain length comes free from the visit counter: the delta
            // across one top-level call, minus that call itself, IS the ancestor
            // descents that object paid. ⛔ It is a SEPARATE pass because putting two
            // counter reads and a histogram store inside the timed legacy loop would
            // inflate exactly the arm this probe is trying to exonerate — it would
            // MANUFACTURE the asymmetry it exists to test.
            // Running it first also pre-warms `objs` for BOTH timed arms equally, so
            // neither timed pass pays the cold-miss tax alone.
            rmemo::t_visits = 0;
            for (uint32_t i = 0; i < nWalked; ++i) {
                V3 wp; Q wr;
                const uint64_t v0 = rmemo::t_visits;
                (void)resolveWalk(objs, (int)i, RESOLVE_DEPTH, jb, wp, wr);
                const uint64_t d = rmemo::t_visits - v0 - 1;
                d2ora::depthHist[d < 8 ? d : 8]++;
                if (d > d2ora::maxDepthSeen) d2ora::maxDepthSeen = d;
            }

            // ---- the four TIMED passes: L M L2 M2 ------------------------------
            // ORDER-SYMMETRIC BY CONSTRUCTION. (L vs L2) and (M vs M2) are the same
            // work twice, so any residual pass-order/cache effect shows up as a gap
            // WITHIN an arm; the arms are then compared on their means, where the
            // order term cancels. This is the control the first shakedown lacked.
            auto memoPass = [&](std::vector<WR>& dst) {
                // Cleared every time: on the on-arm the shipped loop already filled
                // st.memoFlag, and a warm memo would be all hits and measure nothing.
                pFlag.assign(nWalked, MEMO_UNSET);
                if (pVal.size() < nWalked) pVal.resize(nWalked);
                for (uint32_t i = 0; i < nWalked; ++i) {
                    V3 wp; Q wr; int32_t need = 0;
                    dst[i].ok = (resolveWalkMemo(objs, (int)i, RESOLVE_DEPTH, jb,
                                                 pFlag.data(), pVal.data(),
                                                 wp, wr, need) == RWM_OK) ? 1 : 0;
                    dst[i].pos = wp; dst[i].rot = wr;
                }
            };
            auto legPass = [&](std::vector<WR>& dst) {
                for (uint32_t i = 0; i < nWalked; ++i) {
                    V3 wp; Q wr;
                    dst[i].ok = resolveWalk(objs, (int)i, RESOLVE_DEPTH, jb, wp, wr) ? 1 : 0;
                    dst[i].pos = wp; dst[i].rot = wr;
                }
            };

            rmemo::t_visits = 0;
            const auto p0 = brk::clock_t_::now();
            legPass(legRes);                                   // L
            const auto p1 = brk::clock_t_::now();
            const uint64_t legVisits = rmemo::t_visits;

            rmemo::t_visits = 0; rmemo::t_evals = 0; rmemo::t_hits = 0;
            const auto p2 = brk::clock_t_::now();
            memoPass(memoRes);                                 // M
            const auto p3 = brk::clock_t_::now();
            const uint64_t mVisits = rmemo::t_visits;
            const uint64_t mEvals  = rmemo::t_evals;
            const uint64_t mHits   = rmemo::t_hits;

            const auto p4 = brk::clock_t_::now();
            legPass(legRes);                                   // L2 (same values)
            const auto p5 = brk::clock_t_::now();
            memoPass(memoRes);                                 // M2 (same values)
            const auto p6 = brk::clock_t_::now();

            // --- the ORACLE: bitwise value identity, two DIFFERENT algorithms ---
            // memcmp, not float ==: the NaN guard (CATALOG #13) means NaNs
            // legitimately reach pos/rot, and NaN != NaN would report a
            // schedule-independent value as a difference. That false alarm ate the
            // parresolve gate once already.
            uint64_t bad = 0;
            for (uint32_t i = 0; i < nWalked; ++i) {
                bool d = (legRes[i].ok != memoRes[i].ok);
                if (!d && legRes[i].ok) {
                    d = (std::memcmp(&legRes[i].pos, &memoRes[i].pos, sizeof(V3)) != 0)
                     || (std::memcmp(&legRes[i].rot, &memoRes[i].rot, sizeof(Q))  != 0);
                }
                if (d) {
                    if (d2ora::firstDiffIdx < 0) {
                        d2ora::firstDiffIdx = (long long)i;
                        d2ora::firstDiffLid = objs[i].lid;
                        std::fprintf(stderr,
                            "[RESOLVEMEMO-ORACLE] FIRST-DIFF call=%llu idx=%u lid=%u "
                            "legOk=%u memoOk=%u legPos=(%g,%g,%g) memoPos=(%g,%g,%g) "
                            "legRot=(%g,%g,%g,%g) memoRot=(%g,%g,%g,%g)\n",
                            (unsigned long long)r2call, i, objs[i].lid,
                            legRes[i].ok, memoRes[i].ok,
                            legRes[i].pos.x, legRes[i].pos.y, legRes[i].pos.z,
                            memoRes[i].pos.x, memoRes[i].pos.y, memoRes[i].pos.z,
                            legRes[i].rot.x, legRes[i].rot.y, legRes[i].rot.z, legRes[i].rot.w,
                            memoRes[i].rot.x, memoRes[i].rot.y, memoRes[i].rot.z, memoRes[i].rot.w);
                        std::fflush(stderr);
                    }
                    ++bad;
                }
            }

            // --- PRIMARY-A: every object's body evaluated EXACTLY ONCE ---------
            // The emit loop walks EVERY index in [0,nWalked), so every node is a
            // top-level call and the legacy walk's DISTINCT-node count is exactly
            // nWalked. A perfect memo therefore evaluates exactly nWalked bodies.
            // A silent no-op reads mEvals == legVisits (the redundant total) and
            // fails this by construction. Truncation is the only legal way to break
            // it, and truncSeen says whether that happened.
            if (mEvals != nWalked) ++d2ora::evalIdentityFails;
            d2ora::truncSeen = rmemo::t_trunc;   // cumulative; expected 0 at maxDepth 3

            // --- PRIMARY-B: the arm proof --------------------------------------
            // The shipped path's own visit count must equal EXACTLY one of the two
            // references, and which one it equals is how the arm is proven from the
            // binary's behaviour rather than from the launcher's environment.
            const bool armLooksMemo   = (shipVisits == mVisits && shipEvals == mEvals
                                                              && shipHits == mHits);
            const bool armLooksLegacy = (shipVisits == legVisits && shipEvals == 0
                                                                 && shipHits == 0);
            if (resolveMemoOn() ? !armLooksMemo : !armLooksLegacy) ++d2ora::armProofFails;

            ++d2ora::samples;
            if (r2SampleThis(r2call)) ++d2ora::collide;
            d2ora::nWalkedCum += nWalked;
            d2ora::legVisits  += legVisits;
            d2ora::memoVisits += mVisits;
            d2ora::memoEvals  += mEvals;
            d2ora::memoHits   += mHits;
            d2ora::legWalkMs   += brk::msSince(p0, p1);
            d2ora::memoWalkMs  += brk::msSince(p2, p3);
            d2ora::leg2WalkMs  += brk::msSince(p4, p5);
            d2ora::memo2WalkMs += brk::msSince(p5, p6);
            d2ora::cmp        += nWalked;
            d2ora::mism       += bad;

            // Restore the shipped counters so nothing downstream reads probe state.
            rmemo::t_visits = shipVisits;
            rmemo::t_evals  = shipEvals;
            rmemo::t_hits   = shipHits;
        }
    }

    // ---- bracket bookkeeping + the window print --------------------------------
    {
        const double tJb    = brk::msSince(brkT0,  brkT1);
        const double tScan  = brk::msSince(brkT1,  brkT2);
        const double tParse = brk::msSince(brkT2,  brkT3);
        const double tHash  = brk::msSince(brkT3,  brkT4);
        const double tPar2  = brk::msSince(brkT4,  brkT5);
        const double tEmit  = brk::msSince(brkT5b, brkT6);
        (topoReuse ? brk::t_hit : brk::t_miss).add(tJb, tScan, tParse, tHash, tPar2,
                                                   tEmit, count, n);
        if (xformFlatOn()) {
            brk::t_dupCum += st.xstore.dupN;
            if (st.xstore.dupN) ++brk::t_dupFrames;
        }
        ++brk::t_calls;
        if ((brk::t_calls % brk::kBrkWindow) == 0) {
            const brk::Acc& H = brk::t_hit;
            const brk::Acc& M = brk::t_miss;
            const double hN = H.n ? (double)H.n : 1.0;
            const double mN = M.n ? (double)M.n : 1.0;
            // CUMULATIVE, not per-window: these are ms/call means over every call this
            // thread has made, so a late window is a whole-leg number and a reader
            // cannot accidentally quote one 240-call window as the leg.
            std::fprintf(stdout,
                "[RESOLVE-BRACKET] bt=%u calls=%llu flat=%d reuse=%d | "
                "HIT n=%llu nIn=%llu tot=%.3f jb=%.3f scan=%.3f parse=%.3f hash=%.3f par2=%.3f emit=%.3f | "
                "MISS n=%llu nIn=%llu tot=%.3f jb=%.3f scan=%.3f parse=%.3f hash=%.3f par2=%.3f emit=%.3f | "
                "hitPct=%.1f dupCum=%llu dupFrames=%llu | legacyXf=%.3f/%llu flatXf=%.3f/%llu\n",
                brk::bt(), (unsigned long long)brk::t_calls,
                xformFlatOn() ? 1 : 0, hashReuseOn() ? 1 : 0,
                (unsigned long long)H.n, H.n ? H.nIn / H.n : 0ull,
                H.total / hN, H.jb / hN, H.scan / hN, H.parse / hN, H.hash / hN, H.par2 / hN, H.emit / hN,
                (unsigned long long)M.n, M.n ? M.nIn / M.n : 0ull,
                M.total / mN, M.jb / mN, M.scan / mN, M.parse / mN, M.hash / mN, M.par2 / mN, M.emit / mN,
                (H.n + M.n) ? 100.0 * (double)H.n / (double)(H.n + M.n) : 0.0,
                (unsigned long long)brk::t_dupCum, (unsigned long long)brk::t_dupFrames,
                brk::t_legacyXfN ? brk::t_legacyXfMs / (double)brk::t_legacyXfN : 0.0,
                (unsigned long long)brk::t_legacyXfN,
                brk::t_flatXfN   ? brk::t_flatXfMs   / (double)brk::t_flatXfN   : 0.0,
                (unsigned long long)brk::t_flatXfN);
            std::fprintf(stdout,
                "[RESOLVE-R2-ORACLE] bt=%u calls=%llu | XFORMFLAT samples=%llu rows=%llu bytes=%llu MISMATCH=%llu firstDiffRow=%lld | "
                "HASHREUSE samples=%llu rows=%llu MISMATCH=%llu firstDiffRow=%lld reuseCalls=%llu rebuildCalls=%llu\n",
                brk::bt(), (unsigned long long)brk::t_calls,
                (unsigned long long)r2ora::xfSamples, (unsigned long long)r2ora::xfRows,
                (unsigned long long)r2ora::xfBytes,   (unsigned long long)r2ora::xfMismatch,
                r2ora::xfFirstDiffRow,
                (unsigned long long)r2ora::hrSamples, (unsigned long long)r2ora::hrRows,
                (unsigned long long)r2ora::hrMismatch, r2ora::hrFirstDiffRow,
                (unsigned long long)r2ora::hrReuseCalls, (unsigned long long)r2ora::hrRebuildCalls);
            // ---- D2 ------------------------------------------------------------
            // CUMULATIVE over every sample this thread has taken, like the two lines
            // above, so a late window is a whole-leg number.
            //   redundancy  = legacy ancestor DESCENTS per object == the census's
            //                 redundancyFactor (1.934 on the bc435b95 capture, which
            //                 is a PREDICTION for this bench, not its baseline).
            //   stepRatio   = memo descents / legacy descents. Perfect memo -> ~0.5.
            //   evalIdFail / armFail / mism MUST ALL BE ZERO. They are the gate.
            {
                const double S  = d2ora::samples ? (double)d2ora::samples : 1.0;
                const double NW = d2ora::nWalkedCum ? (double)d2ora::nWalkedCum : 1.0;
                const double legDesc  = (double)d2ora::legVisits  - NW;
                const double memoDesc = (double)d2ora::memoVisits - NW;
                std::fprintf(stdout,
                    "[RESOLVEMEMO] bt=%u calls=%llu memo=%d negctl=%d period=%llu/%llu | "
                    "samples=%llu collide=%llu nWalked=%.0f | "
                    "legVisits=%llu memoVisits=%llu memoEvals=%llu memoHits=%llu | "
                    "redundancy=%.4f stepRatio=%.4f | L=%.4f M=%.4f L2=%.4f M2=%.4f "
                    "legMean=%.4f memoMean=%.4f deltaMs=%.4f orderGapL=%.4f orderGapM=%.4f | "
                    "evalIdFail=%llu armFail=%llu truncCum=%llu\n",
                    brk::bt(), (unsigned long long)brk::t_calls,
                    resolveMemoOn() ? 1 : 0, resolveMemoNegctlOn() ? 1 : 0,
                    (unsigned long long)kD2Period, (unsigned long long)kD2Phase,
                    (unsigned long long)d2ora::samples, (unsigned long long)d2ora::collide,
                    NW / S,
                    (unsigned long long)d2ora::legVisits, (unsigned long long)d2ora::memoVisits,
                    (unsigned long long)d2ora::memoEvals, (unsigned long long)d2ora::memoHits,
                    legDesc / NW, legDesc > 0.0 ? memoDesc / legDesc : 0.0,
                    d2ora::legWalkMs / S, d2ora::memoWalkMs / S,
                    d2ora::leg2WalkMs / S, d2ora::memo2WalkMs / S,
                    (d2ora::legWalkMs + d2ora::leg2WalkMs) / (2.0 * S),
                    (d2ora::memoWalkMs + d2ora::memo2WalkMs) / (2.0 * S),
                    ((d2ora::legWalkMs + d2ora::leg2WalkMs)
                       - (d2ora::memoWalkMs + d2ora::memo2WalkMs)) / (2.0 * S),
                    (d2ora::legWalkMs - d2ora::leg2WalkMs) / S,
                    (d2ora::memoWalkMs - d2ora::memo2WalkMs) / S,
                    (unsigned long long)d2ora::evalIdentityFails,
                    (unsigned long long)d2ora::armProofFails,
                    (unsigned long long)d2ora::truncSeen);
            // The depth census, in [PARRESOLVE-DEPTH]'s own shape so the bc435b95
            // number (n=7725 maxDepth=3 redundancyFactor=1.934) and this bench's are
            // directly comparable rather than argued about.
            std::fprintf(stdout,
                "[RESOLVEMEMO-DEPTH] bt=%u n=%llu d0=%llu d1=%llu d2=%llu d3=%llu "
                "d4=%llu d5=%llu d6=%llu d7=%llu d8+=%llu maxDepth=%llu\n",
                brk::bt(), (unsigned long long)d2ora::nWalkedCum,
                (unsigned long long)d2ora::depthHist[0], (unsigned long long)d2ora::depthHist[1],
                (unsigned long long)d2ora::depthHist[2], (unsigned long long)d2ora::depthHist[3],
                (unsigned long long)d2ora::depthHist[4], (unsigned long long)d2ora::depthHist[5],
                (unsigned long long)d2ora::depthHist[6], (unsigned long long)d2ora::depthHist[7],
                (unsigned long long)d2ora::depthHist[8],
                (unsigned long long)d2ora::maxDepthSeen);
                std::fprintf(stdout,
                    "[RESOLVEMEMO-ORACLE] bt=%u samples=%llu cmp=%llu mism=%llu "
                    "firstDiffIdx=%lld firstDiffLid=%u\n",
                    brk::bt(), (unsigned long long)d2ora::samples,
                    (unsigned long long)d2ora::cmp, (unsigned long long)d2ora::mism,
                    d2ora::firstDiffIdx, d2ora::firstDiffLid);
            }
            std::fflush(stdout);
        }
    }
    return n;
}

// ============================================================================
// THE FORWARDING SURFACE (cullSort relocation INC-4).
//
// Every export above keeps its EXACT pre-INC-4 signature and forwards to
// g_render, the render thread's CullState. The DLL export table is UNCHANGED by
// this increment — no new export, so no import-lib regeneration and no
// 0xC0000139 exposure. The impls are already parameterized on CullState&, which
// is the entire point: INC-5 adds `_ex(handle, ...)` variants that pass the SDB
// worker's own instance, as pure one-line wrappers over these same impls.
//
// Not listed here (they touch no CullState and are unchanged):
// scene_resolve_sizeof_*, scene_resolve_set_attachment_joints,
// scene_resolve_num_attach_joints, scene_cull_order_rows, scene_cull_order_abi.
// ============================================================================

SCENE_API uint32_t scene_resolve_get_cull(ResolvedCull* out, uint32_t maxOut) {
    return sceneResolveGetCullImpl(g_render, out, maxOut);
}

SCENE_API int scene_resolve_lookup_xform(
    uint32_t localId, float mmOut[16], float wcOut[3], float* wrOut) {
    // INC-4: reads the BOUND state when the render thread bound one and its gen
    // still matches the bundle's, else g_render — byte-identical to the pre-INC-4
    // behaviour whenever nothing is bound (the =0 arm, and every Nothing-bundle
    // frame, where the render thread's own scene_resolve_transforms filled
    // g_render for this very frame).
    return sceneResolveLookupXformImpl(drawReadState(), localId, mmOut, wcOut, wrOut);
}

const float* scene_resolve_lookup_xform_matrix(uint32_t localId) {
    return sceneResolveLookupXformMatrixImpl(drawReadState(), localId);
}

SCENE_API uint64_t scene_resolve_gen(void) {
    // The gen the draw builder diffs against its previous build. Under a live
    // binding that is the BUNDLE's gen, so `xformFresh` means "the resolve that
    // produced the bundle I am drawing ran", which is the same proposition it
    // always meant — only the state that answers it moved. Two monotone counters
    // feed one inequality test; a collision across a bind/unbind boundary reads as
    // NOT-fresh, i.e. recompute, which is the safe direction.
    CullState* s = g_drawBindState.load(std::memory_order_relaxed);
    if (s && s->resolveGen == g_drawBindGen) return g_drawBindGen;
    return sceneResolveGenImpl(g_render);
}

// INC-4: the render thread names the CullState holding the transforms of the
// bundle it is about to draw. st == nullptr CLEARS the binding (every
// Nothing-bundle frame, every worker-bail frame, and the =0 opt-out), which
// restores the exact pre-INC-4 g_render behaviour for that frame. Passing
// g_render is refused for the same reason the _ex family refuses it: it would
// make the binding a no-op that LOOKS armed.
SCENE_API void scene_resolve_bind_draw_state(void* st, uint64_t gen) {
    CullState* s = (CullState*)st;
    if (s == &g_render) s = nullptr;
    // Gen FIRST, pointer SECOND. The worker only ever reads the pointer, and the
    // render thread is the only reader of the gen, so the order is not load-bearing
    // for correctness — but publishing the pointer last means there is never an
    // instant at which a bound state is paired with the PREVIOUS bundle's gen,
    // which would read as a spurious `stale` and put a false alarm on the witness.
    g_drawBindGen = s ? gen : 0;
    g_drawBindState.store(s, std::memory_order_relaxed);
}

// What the render thread currently has bound. The WORKER reads this to pick the
// OTHER half of the ping-pong pair, so the state it is about to clear and refill
// is never the one being read this frame. Combined with the per-lookup gen check
// that makes a cross-state read require BOTH a pick race AND a gen collision.
SCENE_API void* scene_resolve_draw_bound_state(void) {
    return (void*)g_drawBindState.load(std::memory_order_relaxed);
}

// Witness readback: staleOut = lookups rejected because the bound state's gen had
// moved on (a WRITER caught mid-frame — nonzero on a settled leg is the INC-4
// revert condition), hitsOut = lookups served from the binding, i.e. the direct
// evidence the read-through is the path the frame was drawn on.
SCENE_API void scene_resolve_bind_stats(uint64_t* staleOut, uint64_t* hitsOut) {
    if (staleOut) *staleOut = g_bindStale;
    if (hitsOut)  *hitsOut  = g_bindHits;
}

// Caller-state transform lookup — the _ex twin of scene_resolve_lookup_xform,
// sharing its one body. INC-4's ORACLE uses it: the worker samples the mm it just
// published, out of its own state, on its own thread, and compares it against a
// Haskell buildObjectDrawAnimated recompute at EPS=0. Returns 0 for null / for
// g_render (which has its own lid-shaped export above).
SCENE_API int scene_resolve_lookup_xform_ex(
    void* st, uint32_t localId, float mmOut[16], float wcOut[3], float* wrOut) {
    if (!st || (CullState*)st == &g_render) return 0;
    return sceneResolveLookupXformImpl(*(CullState*)st, localId, mmOut, wcOut, wrOut);
}

// FROZEN 1 — the DLL-skew gate for the five INC-4 exports above. Its OWN token,
// versioned independently of scene_resolve_ex_abi (sharing one would make a
// change to either contract silently disarm the other). Never re-purpose.
SCENE_API uint32_t scene_resolve_bind_abi(void) { return 1; }

SCENE_API uint32_t scene_cull_and_diff(
    const float* frustumPlanes, const float* camPos,
    float lodFactor, uint32_t myAvLid, uint64_t tierTransGen)
{
    return cullAndDiffImpl(g_render, frustumPlanes, camPos, lodFactor, myAvLid, tierTransGen);
}

SCENE_API uint32_t scene_cull_get_vis(uint32_t* lidsOut, uint32_t* tiersOut, uint32_t maxOut) {
    return cullGetVisImpl(g_render, lidsOut, tiersOut, maxOut);
}

SCENE_API uint32_t scene_resolve_get_ordered_visible(OutXform* out, uint32_t maxOut) {
    return sceneResolveGetOrderedVisibleImpl(g_render, out, maxOut);
}

SCENE_API uint64_t scene_cull_get_delta(
    uint32_t* enteredOut,    uint32_t* nEntered,
    uint32_t* departedOut,   uint32_t* nDeparted,
    uint32_t* lodChangedOut, uint32_t* nLodChanged,
    uint32_t  maxOut)
{
    return cullGetDeltaImpl(g_render, enteredOut, nEntered, departedOut, nDeparted,
                            lodChangedOut, nLodChanged, maxOut);
}

SCENE_API void scene_cull_commit_lastvisible(int commit) {
    cullCommitLastVisibleImpl(g_render, commit);
}

SCENE_API void scene_cull_reset_lastvisible(void) {
    cullResetLastVisibleImpl(g_render);
}

SCENE_API uint32_t scene_cull_get_lastvisible_count(void) {
    return cullGetLastVisibleCountImpl(g_render);
}

SCENE_API uint32_t scene_cull_get_lastvisible(uint32_t* lidsOut, uint32_t maxOut) {
    return cullGetLastVisibleImpl(g_render, lidsOut, maxOut);
}

SCENE_API uint32_t scene_resolve_transforms(
    const ResolveInput* in, uint32_t count,
    const uint8_t* selfUUID, float angvelTime,
    const uint32_t* avatarLids, const float* jointMats, uint32_t nAvatars,
    OutXform* out, uint32_t maxOut)
{
    return sceneResolveTransformsImpl(g_render, in, count, selfUUID, angvelTime,
                                      avatarLids, jointMats, nAvatars, out, maxOut);
}

// ============================================================================
// RESOLVE RELOCATION INC-2 — the CALLER-STATE resolve surface (the SHADOW).
//
// Thin forwarders to the impls above, with ONE guard the g_render forwarders do
// not need: the state must be a real, caller-created CullState and must not be
// g_render. `scene_cull_state_create` is the only way to obtain a handle, so the
// g_render case is unreachable today — it is refused anyway because the cost is
// two instructions and the failure it forecloses (a worker thread mutating the
// render thread's resolvedCull / resolvedXform / resolveGen mid-frame) is exactly
// the class this whole arc exists to keep impossible.
//
// Both bails return the 0xFFFFFFFF SENTINEL, never 0 — see the header block.
// ============================================================================

SCENE_API uint32_t scene_resolve_transforms_ex(
    void* st, const ResolveInput* in, uint32_t count,
    const uint8_t* selfUUID, float angvelTime,
    const uint32_t* avatarLids, const float* jointMats, uint32_t nAvatars,
    OutXform* out, uint32_t maxOut)
{
    if (!st || (CullState*)st == &g_render) return 0xFFFFFFFFu;
    return sceneResolveTransformsImpl(*(CullState*)st, in, count, selfUUID,
                                      angvelTime, avatarLids, jointMats,
                                      nAvatars, out, maxOut);
}

SCENE_API uint32_t scene_resolve_get_ordered_visible_ex(
    void* st, OutXform* out, uint32_t maxOut)
{
    if (!st || (CullState*)st == &g_render) return 0xFFFFFFFFu;
    return sceneResolveGetOrderedVisibleIdxImpl(*(CullState*)st, out, maxOut);
}

SCENE_API uint64_t scene_resolve_gen_ex(void* st) {
    if (!st || (CullState*)st == &g_render) return 0;
    return sceneResolveGenImpl(*(CullState*)st);
}

// FROZEN 1. Never re-purpose (the QUAD-state rule); a contract change takes 2.
SCENE_API uint32_t scene_resolve_ex_abi(void) { return 1; }


// ============================================================================
// [ATTORACLE] attachment bugs 1 + 2 (lane B, 2026-09-24) — LEG-ONLY diagnostic support.
// Memos: memory/_ATTACH_BUG1_SELF_ORIENTATION_ROOTCAUSE_2026-09-24.md, _ATTACH_BUG2_LAG_ROOTCAUSE_2026-09-24.md.
//
// A LIVE compose of an avatar attachment prim's world transform from
//   (a) the avatar root AS DRAWN this frame (root7 = render-root pos xyz + rot xyzw, SL; the same values the body
//       root poke builds its matrix from — the client predictor for self), and
//   (b) a set of attachment-joint matrices in SLOT order (the joint-snapshot layout, scene_attach_joint_gather),
// with resolveAttachment's arithmetic, tables and helpers — only the root and the joint source are swapped in.
// Linkset children compose on their parent's live world transform. Reads the live object store. Returns 0 when the
// chain is not an attachment of that avatar (HUD, depth, missing parent, unknown point) — the caller skips it.
// Angular-velocity integration is NOT applied (the oracle excludes omega chains). Nothing here runs unless the
// Haskell side calls it (OPENGIRL_ATTACH_ORACLE=1).
// ============================================================================
SCENE_API int scene_attach_num_joints(void) { return g_numAttachJoints; }

SCENE_API int scene_attach_joint_gather(const float* wmBuf, float* outSlotMats) {
    const int nj = g_numAttachJoints;
    if (!wmBuf || !outSlotMats || nj <= 0) return 0;
    for (int j = 0; j < nj && j < JS_MAX_NJ; ++j) {
        const int gi = g_slotToGlobal[j];
        if (gi < 0) { std::memset(outSlotMats + (size_t)j * 16, 0, 16 * sizeof(float)); continue; }
        std::memcpy(outSlotMats + (size_t)j * 16, wmBuf + (size_t)gi * 16, 16 * sizeof(float));
    }
    return nj;
}

static int attachLiveWalk(uint32_t lid, uint32_t avatarLid, const float* root7, const float* slotMats,
                          int depth, V3& outPos, Q& outRot, V3* outScale) {
    CSceneObject o;
    if (depth <= 0 || !scene_get_object(lid, &o)) return 0;
    if (o.parentId == 0 || isHUDAttachment(o.state)) return 0;
    CSceneObject p;
    if (!scene_get_object(o.parentId, &p)) return 0;
    if (isHUDAttachment(p.state)) return 0;
    const V3 opos = { o.posX, o.posY, o.posZ };
    const Q  orot = { o.rotX, o.rotY, o.rotZ, o.rotW };
    if (outScale) *outScale = { o.scaleX, o.scaleY, o.scaleZ };
    if (p.pcode == 47) {                                     // the attachment root: parent is the avatar
        if (p.localId != avatarLid || o.state == 0) return 0;
        const uint8_t attachID = attachmentIDFromState(o.state);
        if (attachID > MAX_ATTACH_ID) return 0;
        const OffEntry& off = ATTACH_PELVIS_OFFSET[attachID];
        if (!off.has) return 0;
        const Q  avatarRot     = { root7[3], root7[4], root7[5], root7[6] };
        const V3 renderRootPos = { root7[0], root7[1], root7[2] };   // already render-Z, as drawn
        const Q  identityRot   = { 0.0f, 0.0f, 0.0f, 1.0f };
        const int  jointIdx    = ATTACH_JOINT_IDX[attachID];
        const bool hasLocalOff = ATTACH_LOCAL_OFFSET_HAS[attachID] != 0;
        V3 jointWorldPos; Q jointWorldRot; bool anim = false;
        if (slotMats && jointIdx >= 0 && jointIdx < 160 && hasLocalOff) {
            const int slot = g_globalToSlot[jointIdx];
            V3 animPos, animScale; Q animRot;
            if (slot >= 0 && decomposeJointMat(slotMats + (size_t)slot * 16, animPos, animRot, animScale)) {
                const V3 localOffRaw = { ATTACH_LOCAL_OFFSET[attachID][0], ATTACH_LOCAL_OFFSET[attachID][1],
                                         ATTACH_LOCAL_OFFSET[attachID][2] };
                const V3 localOff = v3mul(animScale, localOffRaw);
                V3 attachPelvisPos; Q ignoreRot;
                childWorldTransform(animRot, animPos, localOff, identityRot, attachPelvisPos, ignoreRot);
                childWorldTransform(avatarRot, renderRootPos, attachPelvisPos, animRot, jointWorldPos, jointWorldRot);
                anim = true;
            }
        }
        if (!anim) {
            const V3 pelvisOff = { off.x, off.y, off.z };
            childWorldTransform(avatarRot, renderRootPos, pelvisOff, identityRot, jointWorldPos, jointWorldRot);
        }
        const RotEntry& br = ATTACH_PELVIS_ROT[attachID];
        const bool petDraw = scene_animesh_draw_enabled() && scene_animesh_owner_draw(o.isSculpt, o.sculptType);
        if (attachBaseCompose(br, petDraw, jointWorldRot, jointWorldPos, opos, orot, outPos, outRot)) return 1;
        V3 wPos; Q wRot0;
        childWorldTransform(jointWorldRot, jointWorldPos, opos, orot, wPos, wRot0);
        outPos = wPos;
        if (br.has) { const Q baseRot = { br.x, br.y, br.z, br.w }; outRot = hamilton(baseRot, wRot0); }
        else outRot = wRot0;
        return 1;
    }
    V3 pPos; Q pRot;                                          // a linkset child: compose on the parent's live world
    if (!attachLiveWalk(o.parentId, avatarLid, root7, slotMats, depth - 1, pPos, pRot, nullptr)) return 0;
    childWorldTransform(pRot, pPos, opos, orot, outPos, outRot);
    return 1;
}

SCENE_API int scene_attach_live_compose(uint32_t lid, uint32_t avatarLid, const float* root7,
                                        const float* slotMats, float* outMM16, float* outPosRotSL7) {
    if (!root7) return 0;
    V3 wp; Q wr; V3 sc = { 1.0f, 1.0f, 1.0f };
    if (!attachLiveWalk(lid, avatarLid, root7, slotMats, 64, wp, wr, &sc)) return 0;
    if (outMM16) buildModelMatrix(wp, wr, sc, outMM16);
    if (outPosRotSL7) {
        outPosRotSL7[0] = wp.x; outPosRotSL7[1] = wp.y; outPosRotSL7[2] = wp.z;
        outPosRotSL7[3] = wr.x; outPosRotSL7[4] = wr.y; outPosRotSL7[5] = wr.z; outPosRotSL7[6] = wr.w;
    }
    return 1;
}


// ============================================================================
// [ATTLIVE] attachment bugs 1 + 2 FIX (lane B, 2026-09-24). Default ON; OPENGIRL_ATTACH_LIVE=0 opts out (the follow
// tick then commits the SDB bundle resolve exactly as before, and the light list keeps its rest-pose resolve).
//
// Rigid (non-rigged) avatar attachments are composed on the RENDER thread from what the BODY is drawn with THIS frame:
// each avatar's drawn root (render-root pos + rot, SL; the client predictor for self - bug 1: the stored self rotation
// is the sim's echo of the camera yaw) and its world-matrix buffer after this frame's pose solve (bug 2: the bundle
// resolve trailed the body by ~2 frames, [ATTORACLE] bestK=2). The arithmetic is resolveAttachment's (the same as
// scene_attach_live_compose); linkset children compose on their root. A chain with angular velocity, a HUD point, an
// unbound avatar or an unknown point is NOT composed here (ok=0) and keeps the bundle's matrix.
// PIN_SEQ(skin-xform): bound after the pose solve + the drawn roots, consumed by the follow tick and the avatar-rooted
// lights in the same frame, before submit. Render thread only: the wmBuf pointers are the render-owned per-avatar
// buffers and are valid for the frame they are bound in (a frame mismatch refuses: ok=0).
// Memos: memory/_ATTACH_BUG1_SELF_ORIENTATION_ROOTCAUSE_2026-09-24.md, _ATTACH_BUG2_LAG_ROOTCAUSE_2026-09-24.md.
// ============================================================================
static uint32_t                               g_alFrame = 0xFFFFFFFFu;
static std::unordered_map<uint32_t, uint32_t> g_alIdx;     // avatar lid -> bound slot
static std::vector<float>                     g_alRoots;   // slot * 7
static std::vector<const float*>              g_alWm;      // slot -> world-matrix buffer (global joint index order)
static std::vector<SlimObj>                   g_alSlim;
static std::unordered_map<uint32_t, uint32_t> g_alSlimIdx;

SCENE_API void scene_attach_live_bind(uint32_t frame, const uint32_t* avLids, const float* roots7,
                                      const float* const* wmBufs, uint32_t n) {
    g_alFrame = frame;
    g_alIdx.clear();
    g_alRoots.assign((size_t)n * 7, 0.0f);
    g_alWm.assign(n, nullptr);
    if (!avLids || !roots7) { g_alFrame = 0xFFFFFFFFu; return; }
    std::memcpy(g_alRoots.data(), roots7, (size_t)n * 7 * sizeof(float));
    for (uint32_t i = 0; i < n; ++i) {
        g_alIdx[avLids[i]] = i;
        g_alWm[i] = wmBufs ? wmBufs[i] : nullptr;
    }
}

// The attachment ROOT's world transform: resolveAttachment's arithmetic with the drawn root and this frame's joint.
static bool attachLiveRootFromBound(uint32_t slot, uint8_t state, bool petDraw, V3 opos, Q orot,
                                    V3& outPos, Q& outRot) {
    const uint8_t attachID = attachmentIDFromState(state);
    if (attachID > MAX_ATTACH_ID) return false;
    const OffEntry& off = ATTACH_PELVIS_OFFSET[attachID];
    if (!off.has) return false;
    const float* root7 = g_alRoots.data() + (size_t)slot * 7;
    const Q  avatarRot     = { root7[3], root7[4], root7[5], root7[6] };
    const V3 renderRootPos = { root7[0], root7[1], root7[2] };
    const Q  identityRot   = { 0.0f, 0.0f, 0.0f, 1.0f };
    const int  jointIdx    = ATTACH_JOINT_IDX[attachID];
    const bool hasLocalOff = ATTACH_LOCAL_OFFSET_HAS[attachID] != 0;
    const float* wm = g_alWm[slot];
    V3 jointWorldPos; Q jointWorldRot; bool anim = false;
    if (wm && jointIdx >= 0 && jointIdx < 160 && hasLocalOff && g_globalToSlot[jointIdx] >= 0) {
        V3 animPos, animScale; Q animRot;
        if (decomposeJointMat(wm + (size_t)jointIdx * 16, animPos, animRot, animScale)) {
            const V3 localOffRaw = { ATTACH_LOCAL_OFFSET[attachID][0], ATTACH_LOCAL_OFFSET[attachID][1],
                                     ATTACH_LOCAL_OFFSET[attachID][2] };
            const V3 localOff = v3mul(animScale, localOffRaw);
            V3 attachPelvisPos; Q ignoreRot;
            childWorldTransform(animRot, animPos, localOff, identityRot, attachPelvisPos, ignoreRot);
            childWorldTransform(avatarRot, renderRootPos, attachPelvisPos, animRot, jointWorldPos, jointWorldRot);
            anim = true;
        }
    }
    if (!anim) {
        const V3 pelvisOff = { off.x, off.y, off.z };
        childWorldTransform(avatarRot, renderRootPos, pelvisOff, identityRot, jointWorldPos, jointWorldRot);
    }
    const RotEntry& br = ATTACH_PELVIS_ROT[attachID];
    if (attachBaseCompose(br, petDraw, jointWorldRot, jointWorldPos, opos, orot, outPos, outRot)) return true;
    V3 wPos; Q wRot0;
    childWorldTransform(jointWorldRot, jointWorldPos, opos, orot, wPos, wRot0);
    outPos = wPos;
    if (br.has) { const Q baseRot = { br.x, br.y, br.z, br.w }; outRot = hamilton(baseRot, wRot0); }
    else outRot = wRot0;
    return true;
}

// [FOLLOWGATHER] E1 (lane-HPFEED 2026-11-28): the fetch / walk / gather take their row buffers. The light, [GPLT] and
// [PETROOT] callers pass the shared pair above (the wrappers below the gather); the follow passes its own rows.
using AlSlimIdx = std::unordered_map<uint32_t, uint32_t>;

static void attachLiveFetch(const std::vector<uint32_t>& want, std::vector<SlimObj>& slim, AlSlimIdx& idx) {
    if (want.empty()) return;
    const size_t base = slim.size();
    slim.resize(base + want.size());
    const uint32_t got = scene_get_objects_slim_batch(want.data(), (uint32_t)want.size(), slim.data() + base,
                                                      (uint32_t)want.size());
    slim.resize(base + got);
    for (size_t k = base; k < slim.size(); ++k) idx[slim[k].localId] = (uint32_t)k;
}

// [LIGHTDEPTH] FIX-A (lane-BUG, 2026-11-26). One cap for the walk below and the gather after it: a prim up to 16
// parents below its avatar is composed live. The gather fetched 4 parent rounds, so a prim 5..16 parents down never
// found its avatar in the slim store and got ok=0 (a draw kept the bundle matrix, a light the rest-pose resolve).
// Rounds still stop once no fetched object has an unfetched parent, so a gather whose whole ancestry (a seat chain
// included) arrives within 4 rounds fetches exactly as before. Haskell twin: Viewer.PrimGeom.attachLiveMaxParents.
static constexpr int kAttachLiveMaxParents = 16;

static bool attachLiveOneIn(uint32_t lid, V3& wp, Q& wr, V3& sc, std::vector<SlimObj>& slim, AlSlimIdx& idx) {
    uint32_t chain[kAttachLiveMaxParents]; int depth = 0;   // lid, parent, ... up to (excluding) the avatar
    uint32_t cur = lid;
    for (;;) {
        auto it = idx.find(cur);
        if (it == idx.end() || depth >= kAttachLiveMaxParents) return false;
        const SlimObj& o = slim[it->second];
        if (o.angVelX != 0.0f || o.angVelY != 0.0f || o.angVelZ != 0.0f) return false;   // omega: bundle keeps it
        if (isHUDAttachment(o.state) || o.parentId == 0) return false;
        chain[depth++] = cur;
        auto pit = idx.find(o.parentId);
        if (pit == idx.end()) return false;
        const SlimObj& p = slim[pit->second];
        if (p.pcode == 47) {                                 // cur is the attachment root, p the avatar
            if (o.state == 0) return false;
            auto bit = g_alIdx.find(p.localId);
            if (bit == g_alIdx.end()) return false;
            V3 pos; Q rot;
            const bool petDraw = scene_animesh_draw_enabled() && scene_animesh_owner_draw(o.isSculpt, o.sculptType);
            if (!attachLiveRootFromBound(bit->second, o.state, petDraw, V3{ o.posX, o.posY, o.posZ },
                                         Q{ o.rotX, o.rotY, o.rotZ, o.rotW }, pos, rot)) return false;
            for (int k = depth - 2; k >= 0; --k) {           // children below the root, outermost first
                const SlimObj& c = slim[idx[chain[k]]];
                V3 cp; Q cr;
                childWorldTransform(rot, pos, V3{ c.posX, c.posY, c.posZ }, Q{ c.rotX, c.rotY, c.rotZ, c.rotW }, cp, cr);
                pos = cp; rot = cr;
            }
            const SlimObj& self = slim[idx[lid]];
            wp = pos; wr = rot; sc = { self.scaleX, self.scaleY, self.scaleZ };
            return true;
        }
        if (isHUDAttachment(p.state)) return false;
        cur = o.parentId;
    }
}

static void attachLiveGatherIn(const uint32_t* ids, uint32_t n, std::vector<SlimObj>& slim, AlSlimIdx& idx) {
    slim.clear(); idx.clear();
    std::vector<uint32_t> want(ids, ids + n);
    attachLiveFetch(want, slim, idx);
    for (int level = 0; level < kAttachLiveMaxParents; ++level) {   // parents (root, avatar), grandparents, ...
        want.clear();
        for (const SlimObj& o : slim)
            if (o.parentId && !idx.count(o.parentId)) want.push_back(o.parentId);
        std::sort(want.begin(), want.end());
        want.erase(std::unique(want.begin(), want.end()), want.end());
        if (want.empty()) break;
        const size_t before = slim.size();
        attachLiveFetch(want, slim, idx);
        if (slim.size() == before) break;   // nothing new arrived: every wanted parent is absent
    }
}

// The shared pair (g_alSlim / g_alSlimIdx): every caller except the follow's G1 path.
static inline bool attachLiveOne(uint32_t lid, V3& wp, Q& wr, V3& sc) {
    return attachLiveOneIn(lid, wp, wr, sc, g_alSlim, g_alSlimIdx);
}
static inline void attachLiveGather(const uint32_t* ids, uint32_t n) { attachLiveGatherIn(ids, n, g_alSlim, g_alSlimIdx); }

// ============================================================================
// [FOLLOWGATHER] G1-global (lane-HPFEED 2026-11-28). Default ON; OPENGIRL_FOLLOWGATHER=0 opts out (scene_attach_live_batch
// then gathers into the shared rows on every tick: the code before this rung, verbatim). Paper
// memory/lanes/lane-HPFEED_G1_GLOBAL_PAPER_2026-11-28.md E8A3ABB8 (Envy READ 5F360491); coverage
// memory/lanes/lane-HPFEED_G1_GENS_COVERAGE_2026-11-28.md E08F385F (Envy READ E63F9563).
// The follow skips its gather when the store's gens pair AND its id list (n + memcmp: exact, no hash) equal the last
// gathered tick's, and composes from that tick's rows; the compose (this frame's bound roots + joints) runs every tick.
// Exact: every store writer of a row field bumps _generation and/or _transformGen inside the same unique-lock region,
// and the gens never go back (E08F385F sec 2 + 5). So an unchanged pair = no write completed since the key's read, and
// the key's gather (run after that read) saw that very state.
//   E1: the follow owns its rows (g_fgSlim / g_fgIdx); the other callers' gathers clear the shared pair.
//   E2: the key's pair is read BEFORE the gather: a write racing the gather can only cause a later MISS.
//   E2b: the pair is read under the store's shared lock (scene_get_gens_locked): writers write and THEN bump, so a
//        lock-free read could see the old pair after a write and HIT on rows one tick stale.
// Oracle (OPENGIRL_FOLLOWGATHER_ORACLE=1, check mode): every tick also gathers into a third buffer (never the shared
// pair) and re-reads the pair under the lock. On a gate-quiet tick (pair unchanged) the rows (count + memcmp; SlimObj
// is packed, scene_object_manager.h) and the composed outMats / outOk are byte-compared. NEGCTL
// (OPENGIRL_FOLLOWGATHER_NEGCTL=1, oracle only): every 64th hit, the cached row of the last composed id gets
// posX += 1.0f with no gen bump, restored after the compares; both compares must trip. Counters:
// scene_follow_gather_stats -> the [FOLLOWGATHER] line (draw_builder.cpp, the [FOLLOWPREP] print block).
// PIN_SEQ(skin-xform) as before: render thread, same place in the chain; the cache is render-thread file statics.
// ============================================================================
static bool fgOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_FOLLOWGATHER"); return !(e && e[0] == '0'); }();
    return v;
}
static bool fgOracleOn() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_FOLLOWGATHER_ORACLE"); return e && e[0] == '1'; }();
    return v;
}
static bool fgNegOn() {
    static const bool v = [] {
        const char* e = og_getenv("OPENGIRL_FOLLOWGATHER_NEGCTL");
        return fgOracleOn() && e && e[0] == '1';
    }();
    return v;
}
enum : uint32_t { FG_CALLS, FG_HITS, FG_MISSES, FG_GENS_DIFF, FG_IDS_DIFF, FG_O_CMP, FG_O_RACED, FG_O_ROW_MISM,
                  FG_O_OUT_MISM, FG_O_NC, FG_NEG_TICKS, FG_NEG_QUIET, FG_NEG_ROW_TRIP, FG_NEG_OUT_TRIP, FG_NEG_NO_TARGET,
                  FG_O_CMP_HIT, FG_O_MISM_HIT, FG_N_STATS };
static uint64_t              g_fgStats[FG_N_STATS] = {0};
static double                g_fgMissGatherMs = 0.0, g_fgCheckMs = 0.0;
static std::vector<SlimObj>  g_fgSlim;                         // E1: the follow's own rows
static AlSlimIdx             g_fgIdx;
static std::vector<uint32_t> g_fgKeyIds;                       // the key: ids + the pair read before the gather
static uint64_t              g_fgKeyG = 0, g_fgKeyT = 0;
static bool                  g_fgKeyValid = false;
static std::vector<SlimObj>  g_fgOrSlim;                       // oracle rows
static AlSlimIdx             g_fgOrIdx;
static std::vector<float>    g_fgOrMats;
static std::vector<uint8_t>  g_fgOrOk;
static uint32_t              g_fgLastOkLid = 0;                // NEG target: the last tick's first composed id
static bool                  g_fgHaveLastOk = false;

static inline double fgNowMs() {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now().time_since_epoch()).count();
}
static inline bool fgBits(float a, float b) {
    uint32_t x, y; std::memcpy(&x, &a, 4); std::memcpy(&y, &b, 4); return x == y;
}
// The fields attachLiveOneIn reads: localId, angVel, state, parentId, pcode, isSculpt / sculptType, pos, rot, scale.
static bool fgComposeFieldsEqual(const SlimObj& a, const SlimObj& b) {
    return a.localId == b.localId && a.pcode == b.pcode && a.state == b.state && a.parentId == b.parentId &&
           a.isSculpt == b.isSculpt && a.sculptType == b.sculptType &&
           fgBits(a.posX, b.posX) && fgBits(a.posY, b.posY) && fgBits(a.posZ, b.posZ) &&
           fgBits(a.rotX, b.rotX) && fgBits(a.rotY, b.rotY) && fgBits(a.rotZ, b.rotZ) && fgBits(a.rotW, b.rotW) &&
           fgBits(a.scaleX, b.scaleX) && fgBits(a.scaleY, b.scaleY) && fgBits(a.scaleZ, b.scaleZ) &&
           fgBits(a.angVelX, b.angVelX) && fgBits(a.angVelY, b.angVelY) && fgBits(a.angVelZ, b.angVelZ);
}
// 0 = rows byte-equal; 1 = a count or compose-field difference; 2 = only non-compose fields differ (class NC).
static int fgRowsCompare(const std::vector<SlimObj>& a, const std::vector<SlimObj>& b) {
    if (a.size() != b.size()) return 1;
    if (a.empty() || std::memcmp(a.data(), b.data(), a.size() * sizeof(SlimObj)) == 0) return 0;
    for (size_t k = 0; k < a.size(); ++k)
        if (std::memcmp(&a[k], &b[k], sizeof(SlimObj)) != 0 && !fgComposeFieldsEqual(a[k], b[k])) return 1;
    return 2;
}
// scene_attach_live_batch's compose loop, over the given rows.
static uint32_t fgCompose(const uint32_t* ids, uint32_t n, float* outMats, uint8_t* outOk,
                          std::vector<SlimObj>& slim, AlSlimIdx& idx) {
    uint32_t ok = 0;
    for (uint32_t i = 0; i < n; ++i) {
        V3 wp; Q wr; V3 sc;
        if (!attachLiveOneIn(ids[i], wp, wr, sc, slim, idx)) continue;
        buildModelMatrix(wp, wr, sc, outMats + (size_t)i * 16);
        outOk[i] = 1; ++ok;
    }
    return ok;
}
// The G1 path (after scene_attach_live_batch's guards; outOk already zeroed).
static uint32_t fgBatch(const uint32_t* ids, uint32_t n, float* outMats, uint8_t* outOk) {
    const double c0 = fgNowMs();
    uint64_t g = 0, t = 0;
    scene_get_gens_locked(&g, &t);                               // E2 + E2b: under the store lock, before any gather
    const bool sameGens = g_fgKeyValid && g == g_fgKeyG && t == g_fgKeyT;
    const bool sameIds  = g_fgKeyValid && (size_t)n == g_fgKeyIds.size() &&
                          std::memcmp(ids, g_fgKeyIds.data(), (size_t)n * sizeof(uint32_t)) == 0;
    const bool hit = sameGens && sameIds;
    g_fgCheckMs += fgNowMs() - c0;
    ++g_fgStats[FG_CALLS];
    if (hit) {
        ++g_fgStats[FG_HITS];
    } else {
        ++g_fgStats[FG_MISSES];
        if (g_fgKeyValid && !sameGens) ++g_fgStats[FG_GENS_DIFF];
        if (g_fgKeyValid && !sameIds) ++g_fgStats[FG_IDS_DIFF];
        const double m0 = fgNowMs();
        attachLiveGatherIn(ids, n, g_fgSlim, g_fgIdx);
        g_fgMissGatherMs += fgNowMs() - m0;
        g_fgKeyIds.assign(ids, ids + n);
        g_fgKeyG = g; g_fgKeyT = t; g_fgKeyValid = true;
    }
    // NEGCTL (oracle legs only): one cached row perturbed with NO gen bump, restored after the compares.
    bool negArmed = false; size_t negRow = 0; float negSaved = 0.0f;
    if (hit && fgNegOn() && (g_fgStats[FG_HITS] % 64) == 0) {
        ++g_fgStats[FG_NEG_TICKS];
        const auto it = g_fgHaveLastOk ? g_fgIdx.find(g_fgLastOkLid) : g_fgIdx.end();
        if (it == g_fgIdx.end()) {
            ++g_fgStats[FG_NEG_NO_TARGET];
        } else {
            negRow = it->second; negSaved = g_fgSlim[negRow].posX;
            g_fgSlim[negRow].posX = negSaved + 1.0f; negArmed = true;
        }
    }
    const uint32_t ok = fgCompose(ids, n, outMats, outOk, g_fgSlim, g_fgIdx);
    if (fgOracleOn()) {
        attachLiveGatherIn(ids, n, g_fgOrSlim, g_fgOrIdx);
        uint64_t g2 = 0, t2 = 0;
        scene_get_gens_locked(&g2, &t2);
        if (g2 != g || t2 != t) {
            ++g_fgStats[FG_O_RACED];                             // a write landed between the two reads: excluded
        } else {
            g_fgOrMats.assign((size_t)n * 16, 0.0f);
            g_fgOrOk.assign(n, 0);
            fgCompose(ids, n, g_fgOrMats.data(), g_fgOrOk.data(), g_fgOrSlim, g_fgOrIdx);
            const int rc = fgRowsCompare(g_fgSlim, g_fgOrSlim);
            bool outEq = std::memcmp(outOk, g_fgOrOk.data(), n) == 0;
            for (uint32_t i = 0; outEq && i < n; ++i)
                if (outOk[i] && std::memcmp(outMats + (size_t)i * 16, g_fgOrMats.data() + (size_t)i * 16,
                                            16 * sizeof(float)) != 0) outEq = false;
            if (negArmed) {
                ++g_fgStats[FG_NEG_QUIET];
                if (rc != 0) ++g_fgStats[FG_NEG_ROW_TRIP];
                if (!outEq) ++g_fgStats[FG_NEG_OUT_TRIP];
            } else {
                ++g_fgStats[FG_O_CMP];
                if (hit) ++g_fgStats[FG_O_CMP_HIT];
                if (rc != 0) ++g_fgStats[FG_O_ROW_MISM];
                if (rc == 2) ++g_fgStats[FG_O_NC];
                if (!outEq) ++g_fgStats[FG_O_OUT_MISM];
                if (hit && (rc != 0 || !outEq)) ++g_fgStats[FG_O_MISM_HIT];
            }
        }
    }
    if (negArmed) g_fgSlim[negRow].posX = negSaved;
    if (fgNegOn()) {
        g_fgHaveLastOk = false;
        for (uint32_t i = 0; i < n; ++i)
            if (outOk[i]) { g_fgLastOkLid = ids[i]; g_fgHaveLastOk = true; break; }
    }
    return ok;
}

SCENE_API uint32_t scene_attach_live_batch(uint32_t frame, const uint32_t* ids, uint32_t n, float* outMats,
                                           uint8_t* outOk) {
    if (!ids || !outMats || !outOk || n == 0) return 0;
    std::memset(outOk, 0, n);
    if (frame != g_alFrame || g_alIdx.empty()) return 0;
    if (fgOn()) return fgBatch(ids, n, outMats, outOk);         // [FOLLOWGATHER] G1-global (default ON)
    attachLiveGather(ids, n);
    uint32_t ok = 0;
    for (uint32_t i = 0; i < n; ++i) {
        V3 wp; Q wr; V3 sc;
        if (!attachLiveOne(ids[i], wp, wr, sc)) continue;
        buildModelMatrix(wp, wr, sc, outMats + (size_t)i * 16);
        outOk[i] = 1; ++ok;
    }
    return ok;
}

// One prim's live world position (SL) - the avatar-rooted light list. 0 = not composed (caller keeps its resolve).
SCENE_API int scene_attach_live_world_pos(uint32_t frame, uint32_t lid, float* outPosSL3) {
    if (!outPosSL3 || frame != g_alFrame || g_alIdx.empty()) return 0;
    attachLiveGather(&lid, 1);
    V3 wp; Q wr; V3 sc;
    if (!attachLiveOne(lid, wp, wr, sc)) return 0;
    outPosSL3[0] = wp.x; outPosSL3[1] = wp.y; outPosSL3[2] = wp.z;
    return 1;
}

// ============================================================================
// [GPLT] L1a BATCH-LIVE (lane-HPC 2026-11-25). Default ON; OPENGIRL_GPLT_BATCH=0 opts out (OpenGirl.hs then makes the
// per-lid scene_attach_live_world_pos call above, the old loop verbatim). ONE gather over all n lids, then the per-lid
// call's arithmetic (attachLiveOne) for each lid, so n FFI calls and n gathers become one of each.
// Same rows: a per-lid gather holds the lid and up to kAttachLiveMaxParents ancestor levels above it, and
// attachLiveOne composes a lid only when its avatar is within that many levels ([LIGHTDEPTH] FIX-A). A batch gather
// also holds the other lids' ancestors, deeper ones included, but attachLiveOne's own depth check still refuses a
// lid past that reach, so every row equals the per-lid call bit for bit whenever the scene store does not change
// inside the loop: outOk[i] = 1 exactly where that call returns 1, with the same three floats. L1a also refused an
// avatar more than 4 levels up (the per-lid gather then fetched 4 parent rounds); with the gather at
// kAttachLiveMaxParents that refusal could never fire, so it and its walk are gone (attach-live-depth-selftest).
// PIN_RENDER (the light block, hs-render). g_alSlim is left holding this gather; the per-lid loop left the last lid's.
// Every other reader gathers its own first (scene_attach_live_batch, scene_attach_live_owner_roots).
// ============================================================================
SCENE_API uint32_t scene_attach_live_world_pos_batch(uint32_t frame, const uint32_t* lids, uint32_t n,
                                                     float* outPosSL3, uint8_t* outOk) {
    if (!lids || !outPosSL3 || !outOk || n == 0) return 0;
    std::memset(outOk, 0, n);
    if (frame != g_alFrame || g_alIdx.empty()) return 0;
    attachLiveGather(lids, n);
    uint32_t k = 0;
    for (uint32_t i = 0; i < n; ++i) {
        V3 wp; Q wr; V3 sc;
        if (!attachLiveOne(lids[i], wp, wr, sc)) continue;
        outPosSL3[3 * (size_t)i + 0] = wp.x; outPosSL3[3 * (size_t)i + 1] = wp.y; outPosSL3[3 * (size_t)i + 2] = wp.z;
        outOk[i] = 1; ++k;
    }
    return k;
}

// ============================================================================
// [PETROOT] P1 FIX (lane-PET-B, 2026-11-07; Yeuph's 11-07 "the creature follows AvatarName at ~1 Hz"). Default ON;
// OPENGIRL_PET_ROOT_LIVE=0 opts out (draw_builder.cpp: the follow tick then skips the call = the Haskell-only pokes).
// A worn pet's skin root reached the engine only from Haskell, on a cache miss or a terse move, so on cache-hit
// frames it held still while its wearer danced. The follow tick now composes it every frame by the rigid
// attachments' rule (attachLiveOne: this frame's drawn root + joint, the point frame for a draw-class root) at unit
// scale (= Viewer.Frame.DrawLoop.ownerRootM44's form). PIN_SEQ(skin-xform), render thread: the owner set is written
// by the hs-render 60-frame sweep (OpenGirl.hs, change-driven) and read by the same thread's follow tick.
// A lid that left the scene since the last sweep is not fetched (attachLiveFetch indexes found objects only) and is
// skipped; a lid that is not a worn draw-class owner root (re-used, re-parented, hide class) is skipped below.
// ============================================================================
static std::vector<uint32_t> g_alOwnerLids;

SCENE_API void scene_attach_live_owners_set(const uint32_t* lids, uint32_t n) {
    if (lids && n) g_alOwnerLids.assign(lids, lids + n);
    else g_alOwnerLids.clear();
}

SCENE_API uint32_t scene_attach_live_owner_roots(uint32_t frame, uint32_t* outLids, float* outMats, uint32_t cap) {
    if (!outLids || !outMats || cap == 0 || g_alOwnerLids.empty()) return 0;
    if (frame != g_alFrame || g_alIdx.empty() || !scene_animesh_draw_enabled()) return 0;
    attachLiveGather(g_alOwnerLids.data(), (uint32_t)g_alOwnerLids.size());
    uint32_t k = 0;
    for (const uint32_t lid : g_alOwnerLids) {
        if (k >= cap) break;
        const auto it = g_alSlimIdx.find(lid);
        if (it == g_alSlimIdx.end()) continue;                                  // left the scene
        const SlimObj& o = g_alSlim[it->second];
        if (o.parentId == 0 || !scene_animesh_owner_draw(o.isSculpt, o.sculptType)) continue;
        const auto pit = g_alSlimIdx.find(o.parentId);
        if (pit == g_alSlimIdx.end() || g_alSlim[pit->second].pcode != 47) continue;   // worn: parent is an avatar
        V3 wp; Q wr; V3 sc;
        if (!attachLiveOne(lid, wp, wr, sc)) continue;                          // unbound wearer, omega, HUD, ...
        buildModelMatrix(wp, wr, V3{ 1.0f, 1.0f, 1.0f }, outMats + (size_t)k * 16);
        outLids[k++] = lid;
    }
    return k;
}

// lane-HPFEED SDBW (2026-11-26), append-only export. The HUD candidate lids of the LAST
// scene_resolve_transforms_ex into `st`, in input order. Returns the TRUE total and writes
// min(total, maxOut) lids. 0xFFFFFFFF = not available (null / g_render state, OPENGIRL_SDBW_HUD=0,
// or that resolve took an early-out): the caller runs its own full scan. FREE: a bounded copy.
SCENE_API uint32_t scene_resolve_hud_candidates_ex(void* st, uint32_t* outLids, uint32_t maxOut) {
    if (!st || (CullState*)st == &g_render) return 0xFFFFFFFFu;
    const CullState& s = *(const CullState*)st;
    if (!s.sdbwHudValid) return 0xFFFFFFFFu;
    const uint32_t total = (uint32_t)s.sdbwHudCand.size();
    const uint32_t nw = (outLids && maxOut) ? (total < maxOut ? total : maxOut) : 0;
    if (nw) std::memcpy(outLids, s.sdbwHudCand.data(), (size_t)nw * sizeof(uint32_t));
    return total;
}

// lane-HPFEED [FOLLOWGATHER] G1-global (2026-11-28), append-only export. Cumulative since process start (the reader
// diffs prints). out[0..cap) = the counters in FG_* order; outMs2 = {missGatherMs, checkMs}; outFlags3 = {on, oracle,
// negctl}. Null outputs are skipped. Returns FG_N_STATS whatever cap is. Render thread (the follow tick's print block).
SCENE_API uint32_t scene_follow_gather_stats(uint64_t* out, uint32_t cap, double* outMs2, uint32_t* outFlags3) {
    if (out) for (uint32_t i = 0; i < cap && i < (uint32_t)FG_N_STATS; ++i) out[i] = g_fgStats[i];
    if (outMs2) { outMs2[0] = g_fgMissGatherMs; outMs2[1] = g_fgCheckMs; }
    if (outFlags3) { outFlags3[0] = fgOn() ? 1u : 0u; outFlags3[1] = fgOracleOn() ? 1u : 0u; outFlags3[2] = fgNegOn() ? 1u : 0u; }
    return (uint32_t)FG_N_STATS;
}

} // extern "C"
