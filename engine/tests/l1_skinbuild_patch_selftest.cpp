/* l1_skinbuild_patch_selftest.cpp — CPU oracle for L1 (the change-driven skinned add-to-graph) and its head-guard
 * per-avatar rung. No viewer, no GPU, no recordings.
 *
 * Two engines are fed the same synthetic world through the same frame pipeline as the viewer
 * (edits -> [armed] splice + add-to-graph of the build made at the end of the previous frame -> build):
 *   FULL : every avatar assembled from scratch every build, canonical sort, full splice, add-to-graph over every unit
 *          (the change-guard and the head-guard plan as in draw_builder.cpp engine_build_skinned_draws_add_to_graph).
 *   L1   : the G2-style build (clean avatars served from retention, dirty ones assembled fresh, per-avatar retention
 *          generation), then l1sk::plan (engine/l1_skin_patch.h, the code the viewer runs) decides FULL or PATCH;
 *          PATCH splices and processes only the avatars in D and refreshes the kept units' guard entries in place.
 *          A kept avatar that feeds the head-guard plan is re-checked by l1sk::hgRecheckAvatar (the viewer's code) and
 *          demoted into D when its plan from its own records + the live state differs from what it committed.
 * Both engines run the viewer's head-guard plan (engine/head_guard_plan.h: hgp::buildPlan, hgp::readyDowngrade,
 * hgp::beardStates) through one synthetic environment that reads the live world: attachment transforms, palette
 * structural readiness, attachment state, the minted fallback material, the shelter. Those change WITHOUT a record
 * change (no G2 mark), which is exactly what the rung must not PATCH stale.
 * After EVERY armed frame the oracle compares, byte for byte: the effective record list (prefix + body, P order), the
 * scene graph (committed draws, in their stored order), the guard table (sig, emit count, generation), the add-to-graph
 * return value, this add's mesh-head notes and this add's beard census states.
 *
 * Arms (exit 0 only if POS passes, every scenario holds, and every other arm is CAUGHT):
 *   POS              as shipped: must match on every frame of every stream; witness skips > 0, patches > 0, fulls > 0,
 *                    re-checked avatars kept > 0, per-avatar re-plans > 0 AND crowd-wide FULLs avoided > 0 (in one run).
 *   NEG-mark / NEG-gen / MOCK-noop / -nostamp / -noretired / -noinval / -nohilite / -nocollide: the L1 checks (as before).
 *   NEG-crowdfull    the old crowd-wide rule (any kept contributor => FULL): correct but nothing avoided; the witness
 *                    must FAIL.
 *   NEG-noeval       a PATCH keyed on the records alone (the re-check sees the live inputs as they were at the last
 *                    commit): must mismatch.
 *   MOCK-nodemote    the re-check runs but a changed avatar is kept anyway: must mismatch.
 *   MOCK-nobeard / MOCK-nonotes: a kept re-checked avatar's beard state / mesh-head notes are not replayed: must mismatch.
 *   MOCK-nocache     the committed head-guard action is not cached (stored RAW): most re-checks demote and an avatar
 *                    whose action went back to RAW is kept stale: must mismatch (in the S1 scenario: nothing is kept,
 *                    the scenario's witness FAILS).
 * Scenarios (deterministic crowds, each run under POS and its NEG / mock, with its own witness):
 *   S1 same-avatar hidden-head pair, S2 system-bake candidate, S3 a kept avatar's live transform changes, S4 a kept
 *   avatar's palette readiness changes (S3 / S4: records unchanged, the avatar must re-plan).
 *
 * Build: g++ -std=c++17 -O2 -Wall -I engine engine/tests/l1_skinbuild_patch_selftest.cpp -o l1_selftest
 */
#include "l1_skin_patch.h"

#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <cstdlib>
#include <functional>
#include <map>
#include <random>
#include <set>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace {

/* ---------------------------------------------------------------- records (POD, memset: byte-comparable) */
struct Rec {
    uint32_t avatarLID, objectLID, meshIdBase, removeRange;
    uint64_t vb, ib;
    float    mm[16];
    uint32_t pid, nFaces;
    uint64_t mat[4];
    uint8_t  vis[4];
    uint8_t  headPredicateHidden, meshHead, guardSigValid, headClass;
    uint8_t  factsValid, sysCand, mode, pad[5];
    uint64_t guardSig;
};

static constexpr uint64_t kFbMat = 0xF00Dull;    /* g_fallbackMaterial: never drawn */
static constexpr uint64_t kMint = 0xFA11ull;     /* the head guard's minted fallback once its mint succeeded */

static uint64_t mix64(uint64_t x) {
    x ^= x >> 33; x *= 0xff51afd7ed558ccdull; x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ull; x ^= x >> 33;
    return x;
}
static uint64_t fnv(const void* p, size_t n, uint64_t h = 1469598103934665603ull) {
    const uint8_t* b = (const uint8_t*)p;
    for (size_t i = 0; i < n; ++i) { h ^= b[i]; h *= 1099511628211ull; }
    return h;
}
/* The guard signature excludes mm (render-inert, rides the per-avatar pokes) and the signature cache fields. */
static uint64_t recSig(const Rec& r) {
    Rec c = r;
    std::memset(c.mm, 0, sizeof(c.mm));
    c.guardSig = 0; c.guardSigValid = 0;
    return fnv(&c, sizeof(c));
}
/* headGuardActionSig: the action and its fallback ride the base signature. */
static uint64_t actionSig(uint64_t base, uint8_t action, uint64_t fb) {
    base = fnv(&action, 1, base);
    return fnv(&fb, 8, base);
}

/* ---------------------------------------------------------------- world */
struct Part {
    uint32_t obj = 0, av = 0;
    int lod = 0;
    uint32_t mint = 0;        /* buffer re-mint epoch (retire / re-upload) */
    uint64_t mat[4] = {};
    uint8_t vis[4] = {};
    uint32_t nFaces = 1;
    bool culled = false, hidden = false, meshHead = false, headClass = false, sysCand = false, factsValid = true;
    /* LIVE, not in the record (the scene object): attachment slot, local transform, attached */
    uint32_t slot = 0;
    float pos[3] = {}, rot[4] = {0, 0, 0, 1};
    bool attached = true;
};
struct Avatar {
    bool present = true, gated = false, hilite = false;
    uint32_t pid = 1;
    float root[16] = {};
    std::vector<uint32_t> parts;
};
struct World {
    std::map<uint32_t, Avatar> av;
    std::map<uint32_t, Part> parts;
    std::vector<uint32_t> snap;     /* nearby snapshot order (unitIdx source) */
    bool idxKeys = true;            /* false = the live TestVenue case: unitIdx = 0xFFFFFFFF for every record */
    bool handoff = false;
    /* LIVE inputs of the head-guard plan that no record carries */
    std::set<uint32_t> palNotReady;  /* palette ids not structurally ready */
    uint64_t minted = kMint;         /* 0 = the fallback mint has not succeeded yet */
    std::set<uint32_t> sheltered;    /* avatars whose shelter holds a mesh head (read only while the handoff is open) */
    bool palReady(uint32_t pid) const { return pid != 0 && !palNotReady.count(pid); }
};
static uint64_t partVb(const Part& p) { return mix64(((uint64_t)p.obj << 20) ^ ((uint64_t)p.lod << 8) ^ ((uint64_t)p.mint << 40) ^ 1); }
static uint64_t partIb(const Part& p) { return mix64(((uint64_t)p.obj << 20) ^ ((uint64_t)p.lod << 8) ^ ((uint64_t)p.mint << 40) ^ 2); }

static Rec assemble(const World& w, const Part& p) {
    Rec r; std::memset(&r, 0, sizeof(r));
    const Avatar& a = w.av.at(p.av);
    r.avatarLID = p.av; r.objectLID = p.obj; r.meshIdBase = p.obj * 256u; r.removeRange = 256;
    r.vb = partVb(p); r.ib = partIb(p);
    std::memcpy(r.mm, a.root, sizeof(r.mm));
    r.pid = a.pid; r.nFaces = p.nFaces;
    for (int f = 0; f < 4; ++f) { r.mat[f] = p.mat[f]; r.vis[f] = p.hidden ? 0 : p.vis[f]; }
    r.headPredicateHidden = p.hidden ? 1 : 0;
    r.headClass = p.headClass ? 1 : 0;
    r.factsValid = p.factsValid ? 1 : 0;
    r.sysCand = (p.factsValid && !p.hidden && p.sysCand) ? 1 : 0;
    r.meshHead = (p.factsValid && !p.hidden && p.meshHead) ? 1 : 0;
    r.mode = p.nFaces == 1 ? 0 : 1;
    r.guardSig = recSig(r); r.guardSigValid = 1;
    return r;
}
static uint64_t recKey(const World& w, const Rec& r) {
    uint64_t ix = 0xFFFFFFFFull;
    if (w.idxKeys) {
        auto it = std::find(w.snap.begin(), w.snap.end(), r.objectLID);
        if (it != w.snap.end()) ix = (uint64_t)(it - w.snap.begin());
    }
    return (ix << 32) | (uint64_t)r.meshIdBase;
}
static void canonicalSort(const World& w, std::vector<Rec>& v) {
    std::stable_sort(v.begin(), v.end(), [&](const Rec& a, const Rec& b) { return recKey(w, a) < recKey(w, b); });
}

/* ---------------------------------------------------------------- the rung's per-unit predicates (draw_builder.cpp) */
static bool hgFactslessInert(const Rec& r) { return !r.factsValid && (r.objectLID == 0 || r.avatarLID == r.objectLID); }
static bool liveSysCand(const Rec& r) { return r.factsValid ? r.sysCand != 0 : false; }   /* facts-less: no root = false */
static bool liveMeshHead(const Rec& r) { return r.factsValid ? r.meshHead != 0 : false; }
static bool unitContrib(const Rec& r) { return r.headPredicateHidden || liveSysCand(r); }          /* l1UnitContrib */
static bool unitContribCached(const Rec& r) { return !r.factsValid || unitContrib(r); }            /* l1UnitContribCached */
static bool hgEvalUnit(const Rec& r) {                                                              /* l1HgEvalUnit */
    if (r.factsValid) return unitContrib(r);
    if (hgFactslessInert(r)) return r.headPredicateHidden != 0;
    return true;
}
static bool hgRelevant(const Rec& r) {                                                              /* l1HgRelevant */
    return r.headClass || r.headPredicateHidden || !r.factsValid || r.sysCand || r.meshHead;
}
static uint8_t hgOldKind(const Rec& r, bool cachedRule) {                                           /* l1HgOldKind */
    if (!(cachedRule ? unitContribCached(r) : unitContrib(r))) return 0;
    if (r.headPredicateHidden) return 1;
    if (r.factsValid) return 2;
    return hgFactslessInert(r) ? 4 : 8;
}

/* ---------------------------------------------------------------- engine (graph + guard + pipeline state) */
struct Draw {
    uint32_t av, meshId, obj, pid;
    uint64_t vb, ib, mat;
    float mm[16];
    uint32_t twin, pad;
};
struct GuardEnt { uint64_t sig; uint32_t emitCount; uint64_t gen; };

enum class Arm { POS, NEG_MARK, NEG_GEN, MOCK_NOOP, MOCK_NOSTAMP, MOCK_NORETIRED, MOCK_NOINVAL, MOCK_NOHILITE, MOCK_NOCOLLIDE,
                 NEG_CROWDFULL, NEG_NOEVAL, MOCK_NODEMOTE, MOCK_NOBEARD, MOCK_NONOTES, MOCK_NOCACHE };
static const char* armName(Arm a) {
    switch (a) {
        case Arm::POS: return "POS"; case Arm::NEG_MARK: return "NEG-mark"; case Arm::NEG_GEN: return "NEG-gen";
        case Arm::MOCK_NOOP: return "MOCK-noop"; case Arm::MOCK_NOSTAMP: return "MOCK-nostamp";
        case Arm::MOCK_NORETIRED: return "MOCK-noretired"; case Arm::MOCK_NOINVAL: return "MOCK-noinval";
        case Arm::MOCK_NOHILITE: return "MOCK-nohilite"; case Arm::MOCK_NOCOLLIDE: return "MOCK-nocollide";
        case Arm::NEG_CROWDFULL: return "NEG-crowdfull"; case Arm::NEG_NOEVAL: return "NEG-noeval";
        case Arm::MOCK_NODEMOTE: return "MOCK-nodemote"; case Arm::MOCK_NOBEARD: return "MOCK-nobeard";
        case Arm::MOCK_NONOTES: return "MOCK-nonotes"; case Arm::MOCK_NOCACHE: return "MOCK-nocache";
    }
    return "?";
}

/* Small prune constants so the generation prune actually runs in a short stream (same in both engines). */
static constexpr uint64_t kPruneMask = 15, kPruneIdle = 24;

struct Engine {
    bool l1 = false;
    std::vector<Draw> graph;
    std::unordered_map<uint64_t, GuardEnt> guard;
    uint64_t gen = 0;
    std::set<std::pair<uint32_t, uint32_t>> addNotes;   /* this add's mesh-head notes (av, obj) */
    std::map<uint32_t, uint32_t> addBeard;              /* this add's beard census calls: av -> state */
    std::unordered_set<uint64_t> retired;        /* buffers retired since the last splice */
    std::vector<Rec> pending;                    /* the build made at the end of the last frame */
    std::vector<l1sk::VEnt> pendV; bool pendValid = false;
    std::vector<Rec> lastList;                   /* the effective list of the last add (prefix + body) */
    uint32_t lastOut = 0;
    /* G2 model (L1 engine only) */
    std::unordered_map<uint32_t, std::vector<Rec>> retain;
    std::unordered_map<uint32_t, uint64_t> avGen;
    uint64_t genCtr = 0;
    std::unordered_set<uint32_t> marks;
    bool tpAll = true;
    /* L1 state (what the last L1 add committed) */
    std::vector<l1sk::VEnt> S; std::vector<l1sk::UnitCache> cacheS; bool sValid = false;
    std::vector<Rec> sList;                      /* body records aligned with S (pre-restamp) */
    std::unordered_map<uint32_t, l1sk::AvStamp> stamps;
    std::unordered_set<uint32_t> invAv; bool allInval = false;
    World frozen; bool haveFrozen = false;       /* NEG-noeval only: the world as it was at the last L1 commit */
    /* witnesses */
    uint64_t skips = 0, patches = 0, fulls = 0, keptUnits = 0, procUnits = 0;
    uint64_t hgEvalAv = 0, hgKeptAv = 0, hgReplanAv = 0, hgDAv = 0, hgAvoided = 0, hgDup = 0, planActive = 0;
    uint64_t suppress = 0, retain_ = 0, sysSuppress = 0;
    bool dangling = false;                       /* a kept unit's cached guard entry was not the live node */
    bool inL1Add = false;                        /* inside an L1 (deferred) add */
    uint32_t nonL1Run = 0;                       /* non-L1 adds since the last L1 add (the viewer's bound is 512) */
    uint64_t whyCount[l1sk::WHY_BITS] = {};      /* FULL decisions by l1sk::WHY_* bit */

    /* hooks: every graph removal erases the guard (renderer_api.cpp -> engine_drawbuilder_skinadd_invalidate_*) */
    void hookRange(uint32_t av, uint32_t base) { guard.erase(((uint64_t)av << 32) | base); invAv.insert(av); }
    void hookAvatar(uint32_t av) {
        for (auto it = guard.begin(); it != guard.end();) { if ((uint32_t)(it->first >> 32) == av) it = guard.erase(it); else ++it; }
        invAv.insert(av);
    }
    void hookAll() { guard.clear(); allInval = true; }
    void removeRange(uint32_t av, uint32_t base, uint32_t count) {
        graph.erase(std::remove_if(graph.begin(), graph.end(), [&](const Draw& d) {
            return d.av == av && d.meshId >= base && (uint64_t)d.meshId < (uint64_t)base + count; }), graph.end());
        hookRange(av, base);
    }
    void hardRemoveAvatar(uint32_t av) {
        graph.erase(std::remove_if(graph.begin(), graph.end(), [&](const Draw& d) { return d.av == av; }), graph.end());
        hookAvatar(av);
    }
    void retireBuffer(uint64_t b) {
        std::unordered_set<uint32_t> touched;
        graph.erase(std::remove_if(graph.begin(), graph.end(), [&](const Draw& d) {
            if (d.vb == b || d.ib == b) { touched.insert(d.av); return true; } return false; }), graph.end());
        for (uint32_t a : touched) hookAvatar(a);
        retired.insert(b);
    }
    void tpClear() { graph.clear(); hookAll(); tpAll = true; }
};

/* ---------------------------------------------------------------- the head-guard plan's live environment */
static bool realMat(uint64_t m) { return m != 0 && m != kFbMat; }
static uint32_t faceN(const Rec& r) { return r.mode == 0 ? 1u : std::min<uint32_t>(r.nFaces, 4); }
/* headGuardVisibleFacesReady: buffers, palette structurally ready, one visible face with a real material */
static bool facesReady(const World& w, const Rec& r) {
    if (r.vb == 0 || r.ib == 0 || !w.palReady(r.pid)) return false;
    for (uint32_t f = 0; f < faceN(r); ++f) if (r.vis[f] && realMat(r.mat[f])) return true;
    return false;
}
static uint32_t expectedDraws(const Rec& r) {   /* headGuardExpectedDraws */
    uint32_t n = 0;
    for (uint32_t f = 0; f < faceN(r); ++f) if (r.vis[f] && realMat(r.mat[f])) ++n;
    return (r.mode == 0 && n) ? 1u : n;
}
struct ModelEnv {
    const World* w = nullptr;
    std::set<std::pair<uint32_t, uint32_t>>* notes = nullptr;          /* the add's notes */
    std::vector<std::pair<uint32_t, uint32_t>>* sink = nullptr;        /* the re-check's notes (replayed only if kept) */
    bool guardOn() const { return true; }
    bool systemOn() const { return true; }
    bool pair2On() const { return true; }
    bool meshHeadPresent(const Rec& r) const { return liveMeshHead(r); }
    void noteMeshHead(const Rec& r) {
        if (sink) sink->emplace_back(r.avatarLID, r.objectLID); else notes->emplace(r.avatarLID, r.objectLID);
    }
    bool systemBakeCandidate(const Rec& r) const { return liveSysCand(r); }
    uint64_t fallbackFor(const Rec& r) const { return realMat(r.mat[0]) ? r.mat[0] : w->minted; }
    bool shelteredMeshHead(uint32_t av) const { return w->handoff && w->sheltered.count(av) != 0; }
    void describe(const Rec* in, const std::vector<size_t>& cands, std::vector<HeadGuardNode>& nodes) {
        for (size_t i : cands) {
            const Rec& r = in[i];
            if (r.objectLID == 0 || !r.headClass) continue;
            auto pit = w->parts.find(r.objectLID);                         /* the live scene object */
            if (pit == w->parts.end() || !pit->second.attached || pit->second.av != r.avatarLID) continue;
            const Part& p = pit->second;
            HeadGuardNode nd;
            nd.inputIndex = i; nd.avatarLID = r.avatarLID;
            nd.rootLID = 7000 + p.slot; nd.parentLID = 8000 + p.slot; nd.lodFaces = 4 + p.slot;
            std::memcpy(nd.pos, p.pos, sizeof nd.pos); std::memcpy(nd.rot, p.rot, sizeof nd.rot);
            nd.scale[0] = nd.scale[1] = nd.scale[2] = 1;
            nd.hidden = r.headPredicateHidden != 0;
            nd.visible = false;
            if (!nd.hidden) for (uint32_t f = 0; f < faceN(r); ++f) if (r.vis[f]) { nd.visible = true; break; }
            nd.ready = nd.visible && facesReady(*w, r);
            nodes.push_back(nd);
        }
    }
    void phase(int, size_t) {}
};
/* Renderer_SceneHasReadySkinnedRange for an ON record, over the engine's graph and the live palette state. */
static bool graphReady(const Engine& E, const World& w, const Rec& on) {
    const uint32_t exp = expectedDraws(on);
    if (exp == 0) return false;
    const uint32_t attr = on.objectLID ? on.objectLID : on.avatarLID;
    uint32_t n = 0;
    for (const Draw& d : E.graph) {
        if (d.av != on.avatarLID || d.twin || d.obj != attr) continue;
        if (d.meshId < on.meshIdBase || d.meshId - on.meshIdBase >= on.removeRange) continue;
        if (!w.palReady(d.pid) || !realMat(d.mat)) return false;
        ++n;
    }
    return n == exp;
}

/* ---------------------------------------------------------------- add-to-graph (the guard), one unit */
struct AddCtx { uint32_t out = 0, hits = 0, runs = 0; };
static void processUnit(Engine& E, const World& w, const Rec& in, uint8_t action, uint64_t fb, AddCtx& c) {
    const uint64_t gkey = ((uint64_t)in.avatarLID << 32) | in.meshIdBase;
    const uint64_t base = in.guardSigValid ? in.guardSig : recSig(in);
    const uint64_t sig = action == HEADGUARD_RAW ? base : actionSig(base, action, fb);
    const bool unresolved = action == HEADGUARD_RETAIN && fb == 0;
    const bool hil = w.av.count(in.avatarLID) && w.av.at(in.avatarLID).hilite;
    if (!hil && !unresolved) {
        auto it = E.guard.find(gkey);
        if (it != E.guard.end() && it->second.sig == sig) {
            it->second.gen = E.gen; c.out += it->second.emitCount; ++c.hits; return;
        }
    }
    ++c.runs;
    if (E.l1 && !E.inL1Add) E.invAv.insert(in.avatarLID);   /* a non-L1 add that runs a unit: S may not keep it (viewer: same) */
    if (action != HEADGUARD_RETAIN && in.removeRange > 0 && in.pid != 0) E.removeRange(in.avatarLID, in.meshIdBase, in.removeRange);
    uint32_t slot = 0, emits = 0;
    auto emit = [&](uint32_t twin) {
        const uint32_t n = headGuardSuppresses(action) && !twin ? 0u : faceN(in);
        for (uint32_t f = 0; f < n; ++f) {
            uint64_t m;
            if (in.mode == 0) {
                if (!in.vis[0] && !(action == HEADGUARD_RETAIN && !twin)) continue;
                m = (action == HEADGUARD_RETAIN && !twin) ? fb : in.mat[0];
            } else {
                if (!in.vis[f]) continue;
                m = in.mat[f];
            }
            if (!realMat(m)) continue;
            if (in.pid != 0) {
                Draw d; std::memset(&d, 0, sizeof(d));
                d.av = in.avatarLID; d.meshId = in.meshIdBase + slot; d.obj = in.objectLID ? in.objectLID : in.avatarLID;
                d.pid = in.pid; d.vb = in.vb; d.ib = in.ib; d.mat = twin ? 0xABCDull : m;
                std::memcpy(d.mm, in.mm, sizeof(d.mm));
                d.twin = twin;
                E.graph.push_back(d);
            }
            ++slot; ++c.out; if (!twin) ++emits;
        }
    };
    emit(0);
    if (hil) { slot = 0; emit(1); }
    if (!unresolved) E.guard[gkey] = GuardEnt{ sig, emits, E.gen };
}
static void addBegin(Engine& E) {
    ++E.gen;
    if ((E.gen & kPruneMask) == 0)
        for (auto it = E.guard.begin(); it != E.guard.end();) { if (E.gen - it->second.gen > kPruneIdle) it = E.guard.erase(it); else ++it; }
}
/* The head-guard phase of one add over `list` (the plan, its notes, early ON units, the graph-ready downgrade, the
 * beard census) followed by every unit; the order of draw_builder.cpp. extraBeforeProcess runs between the census and
 * the main loop (L1 replays its kept re-checked avatars' beard states there). Returns the plan (final actions). */
template <class Extra>
static HeadGuardPlan headPhaseAndProcess(Engine& E, const World& w, const std::vector<Rec>& list, AddCtx& c,
                                         Extra extraBeforeProcess, std::function<void()>* keptNotes) {
    ModelEnv env; env.w = &w; env.notes = &E.addNotes;
    HeadGuardPlan plan = hgp::buildPlan(list.data(), list.size(), env);
    if (keptNotes && *keptNotes) (*keptNotes)();
    std::vector<uint8_t> processed;
    auto act = [&](size_t i) { return plan.active ? plan.action[i] : (uint8_t)HEADGUARD_RAW; };
    auto fbOf = [&](size_t i) { return plan.active ? plan.fallbackMaterial[i] : (uint64_t)0; };
    if (plan.active) {
        ++E.planActive;
        processed.assign(list.size(), 0);
        for (size_t on : plan.earlyOn) { processed[on] = 1; processUnit(E, w, list[on], act(on), fbOf(on), c); }
        hgp::readyDowngrade(plan, list.data(), list.size(), [&](const Rec& on) { return graphReady(E, w, on); });
        std::unordered_map<uint32_t, uint32_t> beard;
        hgp::beardStates(plan, list.data(), list.size(), beard);
        for (const auto& kv : beard) E.addBeard[kv.first] = kv.second;
    }
    extraBeforeProcess();
    for (size_t i = 0; i < list.size(); ++i) {
        if (plan.active && processed[i]) continue;
        processUnit(E, w, list[i], act(i), fbOf(i), c);
    }
    if (plan.active)
        for (size_t i = 0; i < list.size(); ++i) {
            E.suppress += plan.action[i] == HEADGUARD_SUPPRESS; E.retain_ += plan.action[i] == HEADGUARD_RETAIN;
            E.sysSuppress += plan.action[i] == HEADGUARD_SYSTEM_SUPPRESS;
        }
    return plan;
}

/* ---------------------------------------------------------------- splice (restamp + drops), shared */
static bool restampOk(const World& w, const std::unordered_set<uint64_t>& retired, Rec& r) {
    auto it = w.av.find(r.avatarLID);
    if (it == w.av.end() || !it->second.present) return false;     /* departed */
    if (it->second.gated) return false;                              /* gated */
    if (!retired.empty() && (retired.count(r.vb) || retired.count(r.ib))) return false;
    std::memcpy(r.mm, it->second.root, sizeof(r.mm));
    if (r.pid != it->second.pid) { r.pid = it->second.pid; r.guardSigValid = 0; }
    return true;
}
static std::vector<Rec> prefixUnits(const World& w) {
    std::vector<Rec> v;
    for (const auto& kv : w.av) {
        if (!kv.second.present || kv.second.gated) continue;
        Rec r; std::memset(&r, 0, sizeof(r));
        r.avatarLID = kv.first; r.objectLID = 0; r.meshIdBase = 0xFF000000u + kv.first * 4u; r.removeRange = 0;
        r.vb = mix64(kv.first * 77ull + 5); r.ib = mix64(kv.first * 77ull + 6);
        std::memcpy(r.mm, kv.second.root, sizeof(r.mm));
        r.pid = kv.second.pid; r.nFaces = 1; r.mat[0] = 0xE7Eull; r.vis[0] = 1;
        v.push_back(r);
    }
    return v;
}

/* ---------------------------------------------------------------- builds */
static std::vector<Rec> buildFull(const World& w) {
    std::vector<Rec> out;
    for (const auto& kv : w.av) {
        if (!kv.second.present || kv.second.gated) continue;
        for (uint32_t o : kv.second.parts) { const Part& p = w.parts.at(o); if (!p.culled) out.push_back(assemble(w, p)); }
    }
    canonicalSort(w, out);
    return out;
}
/* G2-style build into E.pending / E.pendV. negDropMarkAv / negDropGenAv: the NEG hooks (0 = none). */
static void buildG2(Engine& E, const World& w, uint32_t negDropMarkAv, uint32_t negDropGenAv) {
    std::vector<Rec> fresh, ret;
    std::vector<uint32_t> order;
    for (const auto& kv : w.av) if (kv.second.present && !kv.second.gated) order.push_back(kv.first);
    std::vector<uint32_t> dirty, clean;
    for (uint32_t a : order) {
        bool d = E.tpAll || E.marks.count(a) || !E.retain.count(a);
        if (a == negDropMarkAv && E.marks.count(a) && E.retain.count(a) && !E.tpAll) d = false;   /* NEG-mark */
        (d ? dirty : clean).push_back(a);
    }
    if (E.tpAll) E.retain.clear();
    for (uint32_t a : dirty) {
        std::vector<Rec>& rv = E.retain[a];
        rv.clear();
        for (uint32_t o : w.av.at(a).parts) {
            const Part& p = w.parts.at(o);
            if (p.culled) continue;
            Rec r = assemble(w, p);
            fresh.push_back(r); rv.push_back(r);
        }
        if (a != negDropGenAv) E.avGen[a] = ++E.genCtr;                                          /* NEG-gen */
    }
    /* retained append in hash order (std::unordered_map iteration), mm refreshed from the live root */
    std::unordered_set<uint32_t> cleanSet(clean.begin(), clean.end());
    for (auto& kv : E.retain) {
        if (!cleanSet.count(kv.first)) continue;
        for (Rec r : kv.second) { std::memcpy(r.mm, w.av.at(kv.first).root, sizeof(r.mm)); ret.push_back(r); }
    }
    /* departed avatars drop their retention (goneAv) */
    for (auto it = E.retain.begin(); it != E.retain.end();) {
        auto a = w.av.find(it->first);
        if (a == w.av.end() || !a->second.present) it = E.retain.erase(it); else ++it;
    }
    E.pending = fresh;
    E.pending.insert(E.pending.end(), ret.begin(), ret.end());
    canonicalSort(w, E.pending);
    E.pendV.clear();
    for (const Rec& r : E.pending)
        E.pendV.push_back(l1sk::VEnt{ recKey(w, r), E.avGen[r.avatarLID], r.vb, r.ib, r.avatarLID, 0 });
    E.pendValid = true;
    E.marks.clear();
    E.tpAll = false;
}

/* ---------------------------------------------------------------- splice + add, both paths */
static void fullSpliceAdd(Engine& E, const World& w) {
    std::vector<Rec> list = prefixUnits(w);
    for (Rec r : E.pending) if (restampOk(w, E.retired, r)) list.push_back(r);
    E.retired.clear();
    addBegin(E);
    E.addNotes.clear(); E.addBeard.clear();
    AddCtx c;
    headPhaseAndProcess(E, w, list, c, [] {}, nullptr);
    E.lastOut = c.out;
    E.lastList = list;
    E.invAv.clear(); E.allInval = false;
}

/* the S cache entry of one spliced unit (list index li in the add's list, plan = the add's final plan) */
static l1sk::UnitCache cacheOf(Engine& E, const Rec& r, const HeadGuardPlan& plan, size_t li, bool hgPer, Arm arm) {
    l1sk::UnitCache u;
    auto it = E.guard.find(((uint64_t)r.avatarLID << 32) | r.meshIdBase);
    u.ent = it == E.guard.end() ? nullptr : &it->second;
    u.objectLID = r.objectLID;
    u.meshHeadNote = liveMeshHead(r) ? 1 : 0;
    u.planContrib = (hgPer ? hgEvalUnit(r) : unitContribCached(r)) ? 1 : 0;
    u.hgAction = (plan.active && arm != Arm::MOCK_NOCACHE) ? plan.action[li] : (uint8_t)HEADGUARD_RAW;
    u.hgFallback = (plan.active && arm != Arm::MOCK_NOCACHE) ? plan.fallbackMaterial[li] : 0;
    u.hgKind = hgOldKind(r, true);
    return u;
}

/* the L1 path: plan -> FULL (today's path + cache) or PATCH (D only) */
static void l1SpliceAdd(Engine& E, const World& w, Arm arm) {
    const std::vector<Rec> prefix = prefixUnits(w);
    const bool l1Eligible = E.pendValid && !E.pending.empty();
    const bool hgPer = arm != Arm::NEG_CROWDFULL;
    E.inL1Add = l1Eligible;
    E.addNotes.clear(); E.addBeard.clear();
    l1sk::Plan pl;
    std::vector<std::pair<uint32_t, uint32_t>> hgNotes, hgBeard;
    std::unordered_set<uint32_t> hgKeptSet;
    if (l1Eligible) {
        uint32_t why = 0;
        if (E.allInval) why |= l1sk::WHY_ALL_INVAL;
        if (w.handoff) why |= l1sk::WHY_HANDOFF;
        const bool pValid = (arm == Arm::MOCK_NOCOLLIDE)
            ? [&] { for (size_t i = 1; i < E.pendV.size(); ++i) if (!(E.pendV[i - 1].key < E.pendV[i].key)) return false; return true; }()
            : l1sk::seqValid(E.pendV);
        auto live = [&](uint32_t av, bool& present, bool& gated, uint32_t& pid) {
            auto it = w.av.find(av);
            if (it == w.av.end()) { present = false; gated = true; pid = 0; return; }
            present = it->second.present; gated = it->second.gated; pid = it->second.pid;
        };
        l1sk::AvStamp fake;
        auto stamp = [&](uint32_t av) -> const l1sk::AvStamp* {
            if (arm == Arm::MOCK_NOSTAMP) {   /* broken: trusts the live pid as if it had been stamped */
                auto it = w.av.find(av);
                fake.pid = it == w.av.end() ? 0 : it->second.pid; fake.spliced = 1; return &fake;
            }
            auto it = E.stamps.find(av); return it == E.stamps.end() ? nullptr : &it->second;
        };
        auto retiredF = [&](uint64_t h) { return arm != Arm::MOCK_NORETIRED && E.retired.count(h) != 0; };
        auto invalF   = [&](uint32_t av) { return arm != Arm::MOCK_NOINVAL && E.invAv.count(av) != 0; };
        auto hiliteF  = [&](uint32_t av) { return arm != Arm::MOCK_NOHILITE && w.av.count(av) && w.av.at(av).hilite; };
        l1sk::plan(E.S, E.cacheS, E.sValid, E.pendV, pValid, why, live, stamp, retiredF, invalF, hiliteF, pl, hgPer);
        if (pl.patch && !hgPer) {   /* the crowd-wide rule: a prefix or proc record that contributes => FULL */
            bool contrib = false;
            for (const Rec& r : prefix) contrib |= unitContrib(r);
            for (uint32_t i : pl.proc) contrib |= unitContrib(E.pending[i]);
            if (contrib) { pl.clear(); pl.why = l1sk::WHY_CONTRIB; }
        } else if (pl.patch) {
            uint8_t kinds = 0;
            for (const Rec& r : prefix) kinds |= hgOldKind(r, false);
            for (uint32_t i : pl.proc) kinds |= hgOldKind(E.pending[i], false);
            for (uint32_t s : pl.keptFromS) kinds |= E.cacheS[s].hgKind;
            const bool oldFull = kinds != 0;
            bool prefixContrib = false;
            for (const Rec& r : prefix) prefixContrib |= unitContrib(r);
            if (prefixContrib) { pl.clear(); pl.why = l1sk::WHY_CONTRIB; }
            else {
                bool dup = false;
                std::unordered_set<uint32_t> demoteAv;
                std::unordered_map<uint32_t, std::vector<std::pair<uint32_t, uint32_t>>> unitsOf;
                for (uint32_t av : pl.hgEvalAv) unitsOf[av];
                for (size_t k = 0; k < pl.kept.size(); ++k) {
                    auto it = unitsOf.find(E.pendV[pl.kept[k]].av);
                    if (it != unitsOf.end()) it->second.emplace_back(pl.kept[k], pl.keptFromS[k]);
                }
                std::vector<Rec> scratch; std::vector<uint32_t> scratchS;
                for (uint32_t av : pl.hgEvalAv) {
                    ++E.hgEvalAv;
                    /* NEG-noeval: a PATCH keyed on the records alone: the re-check sees the live inputs as they were
                     * at the last commit (transforms, palette readiness, attachment, mint, shelter), not as they are. */
                    const World& lw = (arm == Arm::NEG_NOEVAL && E.haveFrozen) ? E.frozen : w;
                    const uint32_t pid = w.av.count(av) ? w.av.at(av).pid : 0;
                    std::vector<std::pair<uint32_t, uint32_t>> notes;
                    ModelEnv env; env.w = &lw; env.sink = &notes;
                    std::unordered_map<uint32_t, uint32_t> beard;
                    int r = l1sk::hgRecheckAvatar(unitsOf[av], E.pending.data(), E.cacheS, hgRelevant,
                        [pid](Rec& x) { if (x.pid != pid) { x.pid = pid; x.guardSigValid = 0; } }, env,
                        [&](const Rec& on) { return graphReady(E, lw, on); }, scratch, scratchS, beard);
                    if (r == 1 && arm == Arm::MOCK_NODEMOTE) r = 0;   /* broken: keeps a changed avatar */
                    if (r == 0) {
                        ++E.hgKeptAv; hgKeptSet.insert(av);
                        if (arm != Arm::MOCK_NONOTES) hgNotes.insert(hgNotes.end(), notes.begin(), notes.end());
                        if (arm != Arm::MOCK_NOBEARD) for (const auto& kv : beard) hgBeard.emplace_back(kv.first, kv.second);
                    } else if (r == 1) { ++E.hgReplanAv; demoteAv.insert(av); }
                    else { dup = true; break; }
                }
                if (!dup) {
                    l1sk::demote(pl, E.pendV, demoteAv);
                    dup = !hgp::headObjectsUniqueIdx(E.pending.data(), pl.proc.data(), pl.proc.size());
                }
                if (dup) {
                    ++E.hgDup; hgNotes.clear(); hgBeard.clear(); hgKeptSet.clear();
                    pl.clear(); pl.why = l1sk::WHY_HG_DUP;
                }
            }
            if (pl.patch) {
                std::unordered_set<uint32_t> dAv;
                for (uint32_t k : pl.proc) if (hgEvalUnit(E.pending[k])) dAv.insert(E.pending[k].avatarLID);
                E.hgDAv += dAv.size();
                if (oldFull) ++E.hgAvoided;
            }
        }
    }
    if (arm == Arm::MOCK_NOOP && l1Eligible && E.sValid) {
        /* broken mechanism: keep the last list, process no body unit */
        addBegin(E);
        AddCtx c;
        headPhaseAndProcess(E, w, prefix, c, [] {}, nullptr);
        std::vector<Rec> list = prefix;
        for (Rec r : E.sList) if (restampOk(w, E.retired, r)) list.push_back(r);
        E.retired.clear();
        E.lastOut = c.out; E.lastList = list;
        ++E.skips;
        E.invAv.clear(); E.allInval = false;
        return;
    }
    if (!l1Eligible || !pl.patch) {
        /* FULL: today's path; afterwards the cache describes P when this was an L1-eligible build */
        std::vector<Rec> list = prefix;
        std::vector<int64_t> bodyOf;   /* list index - prefix -> P index */
        for (size_t i = 0; i < E.pending.size(); ++i) {
            Rec r = E.pending[i];
            if (restampOk(w, E.retired, r)) { list.push_back(r); bodyOf.push_back((int64_t)i); }
        }
        E.retired.clear();
        addBegin(E);
        AddCtx c;
        const HeadGuardPlan plan = headPhaseAndProcess(E, w, list, c, [] {}, nullptr);
        E.lastOut = c.out; E.lastList = list;
        if (l1Eligible) {
            ++E.fulls;
            for (int b = 0; b < l1sk::WHY_BITS; ++b) if (pl.why & (1u << b)) ++E.whyCount[b];
            E.S = E.pendV; E.sList = E.pending; E.sValid = true;
            E.cacheS.assign(E.S.size(), l1sk::UnitCache{});
            for (size_t m = 0; m < bodyOf.size(); ++m)
                E.cacheS[(size_t)bodyOf[m]] = cacheOf(E, list[prefix.size() + m], plan, prefix.size() + m, hgPer, arm);
        }
        /* not eligible: S survives (its runs went into invAv above); the stamps and sets stay for the next L1 add */
    } else {
        /* PATCH */
        if (pl.proc.empty()) ++E.skips; else ++E.patches;
        E.keptUnits += pl.kept.size(); E.procUnits += pl.proc.size();
        std::vector<Rec> list = prefix;
        std::vector<int64_t> procAt(pl.proc.size(), -1);   /* list index of each spliced proc unit */
        for (size_t k = 0; k < pl.proc.size(); ++k) {
            Rec r = E.pending[pl.proc[k]];
            if (restampOk(w, E.retired, r)) { procAt[k] = (int64_t)list.size(); list.push_back(r); }
        }
        addBegin(E);
        /* kept units: refresh the guard entry in place (before any processing, like the viewer) */
        AddCtx c;
        for (size_t k = 0; k < pl.kept.size(); ++k) {
            /* oracle-only pointer check: a kept unit's cached entry must still be the live node (the viewer would
             * dereference it). A dangling one is a mechanism failure, reported as a mismatch, never dereferenced. */
            const Rec& pr = E.pending[pl.kept[k]];
            auto it = E.guard.find(((uint64_t)pr.avatarLID << 32) | pr.meshIdBase);
            GuardEnt* g = (GuardEnt*)E.cacheS[pl.keptFromS[k]].ent;
            if (it == E.guard.end() || &it->second != g) { E.dangling = true; continue; }
            g->gen = E.gen; c.out += g->emitCount; ++c.hits;
        }
        std::function<void()> keptNotes = [&] {   /* after the plan's own notes, as the viewer */
            for (size_t k = 0; k < pl.kept.size(); ++k) {
                const l1sk::UnitCache& u = E.cacheS[pl.keptFromS[k]];
                const uint32_t av = E.pendV[pl.kept[k]].av;
                if (!u.meshHeadNote || hgKeptSet.count(av)) continue;
                E.addNotes.emplace(av, u.objectLID);
            }
            for (const auto& nt : hgNotes) E.addNotes.insert(nt);
        };
        const HeadGuardPlan plan = headPhaseAndProcess(E, w, list, c, [&] {
            for (const auto& b : hgBeard) E.addBeard[b.first] = b.second;   /* kept re-checked avatars' census states */
        }, &keptNotes);
        E.lastOut = c.out;
        /* the effective list (oracle only): P order, kept units from the S list */
        std::vector<Rec> body;
        l1sk::applyList(E.sList, E.pending, pl, [&](Rec& r) { return restampOk(w, E.retired, r); }, body);
        E.retired.clear();
        E.lastList = prefix; E.lastList.insert(E.lastList.end(), body.begin(), body.end());
        /* the new cache, aligned with P */
        std::vector<l1sk::UnitCache> nc(E.pendV.size());
        for (size_t k = 0; k < pl.kept.size(); ++k) nc[pl.kept[k]] = E.cacheS[pl.keptFromS[k]];
        for (size_t k = 0; k < pl.proc.size(); ++k) {
            if (procAt[k] < 0) continue;
            nc[pl.proc[k]] = cacheOf(E, list[(size_t)procAt[k]], plan, (size_t)procAt[k], hgPer, arm);
        }
        E.S = E.pendV; E.sList = E.pending; E.cacheS.swap(nc); E.sValid = true;
    }
    E.inL1Add = false;
    if (!l1Eligible) {   /* a non-L1 add: S, stamps and the invalidation sets carry over, within the prune's reach */
        if (++E.nonL1Run > kPruneIdle / 2) E.sValid = false;
        return;
    }
    E.nonL1Run = 0;
    if (arm == Arm::NEG_NOEVAL) { E.frozen = w; E.haveFrozen = true; }
    /* stamps: the live state at this splice, per avatar of P */
    E.stamps.clear();
    if (E.sValid)
        for (const l1sk::VEnt& e : E.S) {
            auto it = w.av.find(e.av);
            l1sk::AvStamp st;
            if (it != w.av.end()) { st.pid = it->second.pid; st.spliced = (it->second.present && !it->second.gated) ? 1 : 0; }
            E.stamps[e.av] = st;
        }
    E.invAv.clear(); E.allInval = false;
}

/* ---------------------------------------------------------------- compare */
static bool sameGraph(const Engine& a, const Engine& b) {
    return a.graph.size() == b.graph.size()
        && (a.graph.empty() || std::memcmp(a.graph.data(), b.graph.data(), a.graph.size() * sizeof(Draw)) == 0);
}
static bool sameGuard(const Engine& a, const Engine& b) {
    if (a.guard.size() != b.guard.size()) return false;
    for (const auto& kv : a.guard) {
        auto it = b.guard.find(kv.first);
        if (it == b.guard.end() || it->second.sig != kv.second.sig || it->second.emitCount != kv.second.emitCount
            || it->second.gen != kv.second.gen) return false;
    }
    return true;
}
static bool sameList(const std::vector<Rec>& a, const std::vector<Rec>& b) {
    return a.size() == b.size() && (a.empty() || std::memcmp(a.data(), b.data(), a.size() * sizeof(Rec)) == 0);
}

/* ---------------------------------------------------------------- edit streams */
enum Stream { ST_POSE, ST_MATERIAL, ST_ATTACH, ST_ENTERLEAVE, ST_LOD, ST_TP, ST_HEAD, ST_MIXED, ST_N };
static const char* streamName(int s) {
    static const char* n[] = { "pose", "material", "attach-detach", "enter-leave", "lod", "tp-clear", "head-live", "mixed" };
    return n[s];
}

struct Sim {
    World w;
    Engine F, L;
    std::mt19937_64 rng;
    uint32_t nextAv = 1000, nextObj = 1u << 20;
    Arm arm;
    int stream;
    uint32_t negAv = 0;       /* NEG target avatar (armed on the first matching material edit) */
    bool negUsed = false;
    uint64_t frames = 0, mism = 0, firstMismFrame = 0;
    std::string firstWhat;

    Sim(uint64_t seed, Arm a, int s) : rng(seed), arm(a), stream(s) { F.l1 = false; L.l1 = true; }
    uint32_t rnd(uint32_t n) { return (uint32_t)(rng() % n); }
    bool chance(double p) { return std::uniform_real_distribution<double>(0, 1)(rng) < p; }

    void mark(uint32_t av) { L.marks.insert(av); }
    uint32_t pickAv(bool presentOnly = true) {
        std::vector<uint32_t> v;
        for (const auto& kv : w.av) if (!presentOnly || kv.second.present) v.push_back(kv.first);
        return v.empty() ? 0 : v[rnd((uint32_t)v.size())];
    }
    uint32_t pickPart(uint32_t av) {
        const auto& ps = w.av.at(av).parts;
        return ps.empty() ? 0 : ps[rnd((uint32_t)ps.size())];
    }
    uint32_t pickHeadPart(uint32_t av) {
        std::vector<uint32_t> v;
        for (uint32_t o : w.av.at(av).parts) if (w.parts.at(o).headClass) v.push_back(o);
        return v.empty() ? 0 : v[rnd((uint32_t)v.size())];
    }
    Part& newPart(uint32_t av, uint32_t objOverride = 0) {
        Part p; p.obj = objOverride ? objOverride : nextObj++; p.av = av; p.lod = (int)rnd(3); p.nFaces = 1 + rnd(4);
        for (int f = 0; f < 4; ++f) { p.mat[f] = 1 + rnd(5); p.vis[f] = chance(0.85) ? 1 : 0; }
        p.meshHead = chance(0.1);
        p.slot = rnd(3);
        p.pos[0] = (float)p.slot; p.pos[1] = 1; p.pos[2] = 2;
        w.parts[p.obj] = p; w.av[av].parts.push_back(p.obj);
        w.snap.insert(w.snap.begin() + rnd((uint32_t)w.snap.size() + 1), p.obj);
        return w.parts[p.obj];
    }
    /* a head part in a given slot, at a transform offset; hidden or visible */
    Part& headPart(uint32_t av, uint32_t slot, float dx, bool hidden, int nFaces = 1) {
        Part& p = newPart(av);
        p.headClass = true; p.slot = slot; p.hidden = hidden; p.meshHead = false; p.sysCand = false;
        p.nFaces = (uint32_t)nFaces;
        p.pos[0] = (float)slot + dx; p.pos[1] = 1; p.pos[2] = 2;
        for (int f = 0; f < 4; ++f) p.vis[f] = 1;
        if (hidden && chance(0.3)) p.mat[0] = 0;   /* no own material: the minted fallback */
        return p;
    }
    void headSet(uint32_t a) {
        const uint32_t slot = rnd(3);
        headPart(a, slot, 0.0f, false);                       /* the visible head */
        headPart(a, slot, 0.002f * (float)(1 + rnd(3)), true);   /* its hidden twin, inside the 0.01 envelope */
        if (chance(0.4)) headPart(a, slot, 0.5f, false);       /* an ambiguous second visible part in the same slot */
        if (chance(0.4)) { Part& s = newPart(a); s.sysCand = true; s.meshHead = false; }   /* a system-bake candidate */
        if (chance(0.5)) { Part& m = newPart(a); m.meshHead = true; m.headClass = chance(0.5); }   /* outfit proof */
    }
    void enterAvatar(uint32_t lidOverride = 0) {
        uint32_t a = lidOverride ? lidOverride : nextAv++;
        Avatar A; A.pid = 1 + rnd(1000);
        for (int k = 0; k < 16; ++k) A.root[k] = (float)rnd(100);
        w.av[a] = A;
        if (!lidOverride && chance(0.05)) {
            /* a facts-less unit that is its own skeleton owner (animesh): avatarLID == objectLID, inert but for hidden */
            Part& p = newPart(a, a); p.factsValid = false; p.attached = false; p.hidden = chance(0.3);
            p.headClass = chance(0.5);
            mark(a);
            return;
        }
        const int n = 2 + (int)rnd(7);
        for (int i = 0; i < n; ++i) newPart(a);
        if (chance(0.5)) headSet(a);
        mark(a);
    }
    void dropPart(uint32_t obj) {
        const Part p = w.parts.at(obj);
        auto& ps = w.av.at(p.av).parts;
        ps.erase(std::find(ps.begin(), ps.end(), obj));
        w.parts.erase(obj);
        w.snap.erase(std::find(w.snap.begin(), w.snap.end(), obj));
        F.removeRange(p.av, obj * 256u, 256); L.removeRange(p.av, obj * 256u, 256);   /* object kill -> range purge */
    }
    void leaveAvatar(uint32_t a) {
        for (uint32_t o : std::vector<uint32_t>(w.av.at(a).parts)) {
            w.parts.erase(o); w.snap.erase(std::find(w.snap.begin(), w.snap.end(), o));
        }
        w.av.at(a).parts.clear(); w.av.at(a).present = false;
        F.hardRemoveAvatar(a); L.hardRemoveAvatar(a);
    }
    /* LIVE head-guard inputs: no record changes, no G2 mark */
    void liveHeadEdit(uint32_t a) {
        const int k = (int)rnd(5);
        if (k == 0 || k == 1) {   /* move a head part: out of / back into the envelope, or a small jiggle */
            const uint32_t o = pickHeadPart(a); if (!o) return;
            Part& p = w.parts[o];
            p.pos[0] = (float)p.slot + (k == 0 ? (chance(0.5) ? 0.5f : 0.0f) : 0.001f * (float)rnd(4));
            if (chance(0.2)) { p.rot[0] = p.rot[0] == 0 ? 0.05f : 0.0f; p.rot[3] = p.rot[0] == 0 ? 1.0f : 0.9987f; }
        } else if (k == 2) {      /* palette structural readiness of the avatar's pid flips */
            const uint32_t pid = w.av[a].pid;
            if (w.palNotReady.count(pid)) w.palNotReady.erase(pid); else w.palNotReady.insert(pid);
        } else if (k == 3) {      /* attachment state of a head part flips (topology) */
            const uint32_t o = pickHeadPart(a); if (o && w.parts[o].factsValid) w.parts[o].attached = !w.parts[o].attached;
        } else {                  /* the shelter (only read while the handoff is open) or the fallback mint */
            if (chance(0.5)) { if (w.sheltered.count(a)) w.sheltered.erase(a); else w.sheltered.insert(a); }
            else if (w.minted == 0) w.minted = kMint;
        }
    }

    /* one random edit of the stream's kind; the NEG hooks fire on the first material edit after frame 20 */
    void edit() {
        int kind = stream;
        if (stream == ST_MIXED) kind = (int)rnd(ST_MIXED);
        const uint32_t a = pickAv();
        if (!a) { enterAvatar(); return; }
        switch (kind) {
            case ST_POSE:
                for (int k = 0; k < 16; ++k) w.av[a].root[k] += 0.25f;   /* no mark: pose rides the pokes */
                break;
            case ST_MATERIAL: {
                const uint32_t o = pickPart(a); if (!o) break;
                Part& p = w.parts[o]; p.mat[rnd(4)] += 1 + rnd(3);
                if ((arm == Arm::NEG_MARK || arm == Arm::NEG_GEN) && !negUsed && frames > 20) { negAv = a; negUsed = true; }
                mark(a);
                break;
            }
            case ST_ATTACH:
                if (chance(0.5) || w.av[a].parts.size() <= 1) { if (chance(0.3)) headSet(a); else newPart(a); }
                else dropPart(pickPart(a));
                mark(a);
                break;
            case ST_ENTERLEAVE:
                if (chance(0.5)) enterAvatar(chance(0.1) ? [&] { uint32_t g = pickAv(false); return (g && !w.av[g].present) ? g : 0u; }() : 0u);
                else leaveAvatar(a);
                break;
            case ST_LOD: {
                const uint32_t o = pickPart(a); if (!o) break;
                Part& p = w.parts[o];
                if (chance(0.7)) p.lod = (p.lod + 1 + (int)rnd(2)) % 3; else p.culled = !p.culled;
                mark(a);
                break;
            }
            case ST_TP:
                if (chance(0.2)) { F.tpClear(); L.tpClear(); }
                else for (int k = 0; k < 16; ++k) w.av[a].root[k] -= 0.5f;
                break;
            case ST_HEAD:
                if (chance(0.7)) liveHeadEdit(a);
                else {   /* a record-changing head edit (marked) */
                    const uint32_t o = pickPart(a);
                    if (o) {
                        Part& p = w.parts[o];
                        const int k = (int)rnd(3);
                        if (k == 0) p.sysCand = !p.sysCand; else if (k == 1) p.meshHead = !p.meshHead; else p.hidden = !p.hidden;
                        mark(a);
                    }
                }
                break;
        }
        /* the extras every stream carries at a low rate: they are what L1's per-avatar checks exist for */
        if (chance(0.04)) { w.av[a].pid += 1; mark(a); }   /* palette re-mint (G2 src5 sees it; the splice restamps it first) */
        if (chance(0.03)) { w.av[a].gated = !w.av[a].gated; mark(a); }                         /* load gate */
        if (chance(0.04)) {   /* buffer retire; half of them aimed at a part that commits no draw (no removal hook fires) */
            uint32_t o = pickPart(a);
            if (chance(0.5))
                for (uint32_t q : w.av[a].parts) {
                    const Part& pq = w.parts[q]; bool any = false;
                    for (uint32_t f = 0; f < pq.nFaces && f < 4; ++f) any |= pq.vis[f] != 0;
                    if (!any) { o = q; break; }
                }
            if (o) { Part& p = w.parts[o]; const uint64_t vb = partVb(p); F.retireBuffer(vb); L.retireBuffer(vb); p.mint++; mark(a); }
        }
        if (chance(0.02)) w.av[a].hilite = !w.av[a].hilite;                                     /* highlight target */
        if (chance(0.01)) { const uint32_t o = pickPart(a); if (o) { w.parts[o].hidden = !w.parts[o].hidden; mark(a); } }
        if (chance(0.05)) liveHeadEdit(a);                                                      /* live head-guard inputs */
        if (chance(0.01)) w.handoff = true;                     /* shelter handoff: open for the frame (run() closes it) */
        if (chance(0.08) && (a % 64u) == 0u) {                                                  /* eye/lash key collision */
            const uint32_t o = (0xFF000000u + a * 4u) / 256u + (1u << 24);   /* o * 256 wraps to a's eye/lash base */
            if (!w.parts.count(o)) { newPart(a, o); mark(a); }
        }
    }

    /* one frame: edits already applied; arm the build or drop it; compare. false = a mismatch (recorded). */
    bool frame(bool verbose, bool armed) {
        ++frames;
        if (!armed) {
            F.pending.clear(); L.pending.clear(); L.pendV.clear(); L.pendValid = false;   /* pending dropped */
            return true;   /* G2 marks persist to the next build */
        }
        fullSpliceAdd(F, w);
        l1SpliceAdd(L, w, arm);
        std::string what;
        if (!sameList(F.lastList, L.lastList)) what += " list";
        if (!sameGraph(F, L)) what += " graph";
        if (!sameGuard(F, L)) what += " guard";
        if (F.lastOut != L.lastOut) what += " out";
        if (F.addNotes != L.addNotes) what += " notes";
        if (F.addBeard != L.addBeard) what += " beard";
        if (L.dangling) what += " dangling";
        if (!what.empty()) {
            if (!mism) { firstMismFrame = frames; firstWhat = what; }
            ++mism;
            if (verbose) std::printf("  mism frame=%llu:%s listF=%zu listL=%zu\n", (unsigned long long)frames, what.c_str(),
                                     F.lastList.size(), L.lastList.size());
            return false;
        }
        /* the build for the next frame (end of frame) */
        F.pending = buildFull(w);
        const uint32_t dm = (arm == Arm::NEG_MARK && negUsed && negAv) ? negAv : 0;
        const uint32_t dg = (arm == Arm::NEG_GEN && negUsed && negAv) ? negAv : 0;
        buildG2(L, w, dm, dg);
        if (dm || dg) negAv = 0;   /* one dropped mark only */
        w.handoff = false;
        return true;
    }

    bool run(int nFrames, bool verbose) {
        w.idxKeys = chance(0.5);
        if (chance(0.5)) w.minted = 0;   /* the fallback mint has not succeeded yet (a live edit may land it) */
        for (int i = 0; i < 6; ++i) enterAvatar();
        if (chance(0.5)) {   /* an avatar whose eye/lash key can collide (LID a multiple of 64, below the 1000+ range) */
            const uint32_t a = 64u * (1 + rnd(15));
            if (!w.av.count(a)) enterAvatar(a);
        }
        for (int f = 0; f < nFrames; ++f) {
            /* edits: about a third of frames are quiet (G2 p50 dirty = 0) */
            const uint32_t nEd = chance(0.35) ? 0 : 1 + rnd(3);
            for (uint32_t e = 0; e < nEd; ++e) edit();
            const bool armed = !chance(0.1);   /* ~89 % of frames arm a build */
            if (!frame(verbose, armed)) return false;
        }
        return true;
    }
};

/* ---------------------------------------------------------------- scenarios (deterministic crowds) */
struct ScenarioOut { bool ok = true; uint64_t mism = 0, keptAv = 0, replanAv = 0, avoided = 0, patches = 0, sysSup = 0, sup = 0; };
/* kind: 1 hidden pair, 2 system bake, 3 live transform, 4 live palette readiness */
static ScenarioOut runScenario(int kind, Arm arm, uint64_t seed) {
    Sim s(seed, arm, ST_MATERIAL);
    s.w.idxKeys = true;
    std::vector<uint32_t> others;
    for (int i = 0; i < 6; ++i) {
        const uint32_t a = s.nextAv++;
        Avatar A; A.pid = 10 + (uint32_t)i; s.w.av[a] = A;
        for (int k = 0; k < 4; ++k) { Part& p = s.newPart(a); p.meshHead = false; }
        others.push_back(a);
        s.mark(a);
    }
    const uint32_t A = s.nextAv++;
    { Avatar Av; Av.pid = 99; s.w.av[A] = Av; }
    for (int k = 0; k < 3; ++k) { Part& p = s.newPart(A); p.meshHead = false; }
    uint32_t vObj = 0, v2Obj = 0;
    if (kind == 1 || kind == 3 || kind == 4) {
        Part& V = s.headPart(A, 1, 0.0f, false); V.mat[0] = 3; vObj = V.obj;
        Part& H = s.headPart(A, 1, 0.003f, true); H.mat[0] = 4;
        if (kind == 3) { Part& V2 = s.headPart(A, 1, 0.5f, false); V2.mat[0] = 5; v2Obj = V2.obj; }
    }
    if (kind == 2) {
        Part& S = s.newPart(A); S.sysCand = true; S.meshHead = false;
        Part& M = s.newPart(A); M.meshHead = true; M.headClass = true; M.slot = 2;
    }
    s.mark(A);
    (void)v2Obj;
    ScenarioOut o;
    for (int f = 0; f < 60; ++f) {
        if (f > 3 && (f % 3) == 0) {   /* a material edit on another avatar: a PATCH frame with that avatar in D */
            const uint32_t b = others[(size_t)f % others.size()];
            Part& p = s.w.parts[s.w.av[b].parts[0]]; p.mat[1] += 1; s.mark(b);
        }
        if (kind == 3 && (f == 20 || f == 40)) {   /* A's visible twin leaves (then re-enters) the envelope: LIVE only */
            Part& V = s.w.parts[vObj]; V.pos[0] = (f == 20) ? 1.5f : 1.0f;
        }
        if (kind == 4 && (f == 20 || f == 40)) {   /* A's palette loses (then regains) structural readiness: LIVE only */
            if (f == 20) s.w.palNotReady.insert(99); else s.w.palNotReady.erase(99);
        }
        if (!s.frame(false, true)) { o.ok = false; break; }
    }
    o.mism = s.mism; o.keptAv = s.L.hgKeptAv; o.replanAv = s.L.hgReplanAv; o.avoided = s.L.hgAvoided;
    o.patches = s.L.patches + s.L.skips; o.sysSup = s.F.sysSuppress; o.sup = s.F.suppress;
    return o;
}

/* ---------------------------------------------------------------- unit checks of the pure core */
static int unitChecks() {
    int bad = 0;
    using l1sk::VEnt;
    std::vector<VEnt> v = { {1, 1, 1, 1, 7, 0}, {2, 1, 1, 1, 7, 0}, {3, 1, 1, 1, 8, 0} };
    if (!l1sk::seqValid(v)) { std::printf("  unit: ascending rejected\n"); ++bad; }
    std::vector<VEnt> t = v; t[1].key = 1;
    if (l1sk::seqValid(t)) { std::printf("  unit: tie accepted\n"); ++bad; }
    std::vector<VEnt> c = v; c[2].key = 0xFF000000ull + 8 * 4;   /* av 8's own eye/lash key */
    if (l1sk::seqValid(c)) { std::printf("  unit: eye/lash collision accepted\n"); ++bad; }
    /* plan: invalid P => FULL with the reason */
    l1sk::Plan pl;
    std::vector<l1sk::UnitCache> cs(v.size());
    auto live = [](uint32_t, bool& p, bool& g, uint32_t& pid) { p = true; g = false; pid = 1; };
    l1sk::AvStamp st; st.pid = 1; st.spliced = 1;
    auto stamp = [&](uint32_t) { return &st; };
    auto no64 = [](uint64_t) { return false; };
    auto no32 = [](uint32_t) { return false; };
    l1sk::plan(v, cs, true, t, false, 0, live, stamp, no64, no32, no32, pl);
    if (pl.patch || !(pl.why & l1sk::WHY_P_INVALID)) { std::printf("  unit: invalid P not FULL\n"); ++bad; }
    /* plan: identical S and P with committed units => PATCH with D empty (a skip) */
    int dummy = 0;
    for (auto& u : cs) u.ent = &dummy;
    l1sk::plan(v, cs, true, v, true, 0, live, stamp, no64, no32, no32, pl);
    if (!pl.patch || !pl.proc.empty() || pl.kept.size() != 3) { std::printf("  unit: identical not a skip\n"); ++bad; }
    /* a generation change on av 8 => only its unit is processed */
    std::vector<VEnt> g = v; g[2].gen = 2;
    l1sk::plan(v, cs, true, g, true, 0, live, stamp, no64, no32, no32, pl);
    if (!pl.patch || pl.proc.size() != 1 || pl.proc[0] != 2 || pl.dirtyAvN != 1) { std::printf("  unit: gen change not a 1-unit patch\n"); ++bad; }
    /* head-guard: a kept contributor => FULL (crowd-wide) vs listed for a re-check (per avatar) */
    cs[0].planContrib = 1;
    l1sk::plan(v, cs, true, v, true, 0, live, stamp, no64, no32, no32, pl, false);
    if (pl.patch || pl.why != l1sk::WHY_CONTRIB) { std::printf("  unit: crowd-wide contrib not FULL\n"); ++bad; }
    l1sk::plan(v, cs, true, v, true, 0, live, stamp, no64, no32, no32, pl, true);
    if (!pl.patch || pl.hgEvalAv != std::vector<uint32_t>{7} || pl.kept.size() != 3) { std::printf("  unit: per-avatar contrib not listed\n"); ++bad; }
    /* demote av 7: its two units join proc in P order, av 8 stays kept */
    std::unordered_set<uint32_t> d7 = {7};
    l1sk::demote(pl, v, d7);
    if (pl.proc != std::vector<uint32_t>{0, 1} || pl.kept != std::vector<uint32_t>{2} || pl.keptFromS != std::vector<uint32_t>{2}
        || pl.dirtyAvN != 1) { std::printf("  unit: demote wrong\n"); ++bad; }
    /* the locality precondition: two head records of one avatar with one objectLID => the re-check refuses (2) */
    {
        World w; w.av[5] = Avatar{};
        std::vector<Rec> pend(2);
        for (Rec& r : pend) { std::memset(&r, 0, sizeof r); r.avatarLID = 5; r.objectLID = 77; r.headClass = 1; r.factsValid = 1; }
        std::vector<l1sk::UnitCache> cache(2);
        std::vector<std::pair<uint32_t, uint32_t>> units = { {0, 0}, {1, 1} };
        ModelEnv env; env.w = &w; std::set<std::pair<uint32_t, uint32_t>> nt; env.notes = &nt;
        std::vector<Rec> sc; std::vector<uint32_t> ss; std::unordered_map<uint32_t, uint32_t> beard;
        Engine E;
        const int r = l1sk::hgRecheckAvatar(units, pend.data(), cache, hgRelevant, [](Rec&) {}, env,
                                            [&](const Rec& on) { return graphReady(E, w, on); }, sc, ss, beard);
        const uint32_t idx[2] = {0, 1};
        if (r != 2 || hgp::headObjectsUniqueIdx(pend.data(), idx, 2)) { std::printf("  unit: dup precondition not refused\n"); ++bad; }
        pend[1].objectLID = 78;
        const int r2 = l1sk::hgRecheckAvatar(units, pend.data(), cache, hgRelevant, [](Rec&) {}, env,
                                             [&](const Rec& on) { return graphReady(E, w, on); }, sc, ss, beard);
        if (r2 != 0) { std::printf("  unit: a quiet head-class avatar not kept\n"); ++bad; }
        /* a committed non-RAW action on a unit the plan no longer touches => re-plan */
        cache[1].hgAction = HEADGUARD_SYSTEM_SUPPRESS;
        const int r3 = l1sk::hgRecheckAvatar(units, pend.data(), cache, hgRelevant, [](Rec&) {}, env,
                                             [&](const Rec& on) { return graphReady(E, w, on); }, sc, ss, beard);
        if (r3 != 1) { std::printf("  unit: a changed action not re-planned\n"); ++bad; }
    }
    return bad;
}

}   /* namespace */

int main(int argc, char** argv) {
    const int seeds = argc > 1 ? std::atoi(argv[1]) : 40;
    const int nFrames = argc > 2 ? std::atoi(argv[2]) : 400;
    const char* only = argc > 3 ? argv[3] : nullptr;   /* optional: run one arm by name */
    int failures = 0;

    const int ub = unitChecks();
    std::printf("[L1-SELFTEST] unit checks: %s\n", ub ? "FAIL" : "PASS");
    failures += ub;

    /* scenarios */
    if (!only) {
        struct ScDef { int kind; const char* name; Arm neg; Arm mock; };
        const ScDef scs[] = {
            { 1, "S1 same-avatar hidden-head pair", Arm::NEG_CROWDFULL, Arm::MOCK_NOCACHE },
            { 2, "S2 system-bake candidate", Arm::NEG_CROWDFULL, Arm::MOCK_NOBEARD },
            { 3, "S3 kept avatar, live transform changes", Arm::NEG_NOEVAL, Arm::MOCK_NODEMOTE },
            { 4, "S4 kept avatar, live palette readiness changes", Arm::NEG_NOEVAL, Arm::MOCK_NODEMOTE },
        };
        for (const ScDef& sc : scs) {
            const ScenarioOut P = runScenario(sc.kind, Arm::POS, 0x4847ull + (uint64_t)sc.kind);
            const ScenarioOut N = runScenario(sc.kind, sc.neg, 0x4847ull + (uint64_t)sc.kind);
            const ScenarioOut M = runScenario(sc.kind, sc.mock, 0x4847ull + (uint64_t)sc.kind);
            /* witness per scenario: crowd-wide FULLs avoided, and the scenario's own mechanism */
            bool posOk = P.ok && P.avoided > 0 && P.keptAv > 0;
            if (sc.kind == 1) posOk = posOk && P.sup > 0;
            if (sc.kind == 2) posOk = posOk && P.sysSup > 0;
            if (sc.kind >= 3) posOk = posOk && P.replanAv > 0;
            /* NEG / mock: caught = a mismatch, or (crowd-wide / no-cache) the witness the rung exists for is gone */
            auto caught = [&](const ScenarioOut& o, Arm a) {
                if (!o.ok) return true;
                if (a == Arm::NEG_CROWDFULL) return o.avoided == 0;
                if (a == Arm::MOCK_NOCACHE) return o.keptAv == 0;
                return false;
            };
            const bool negOk = caught(N, sc.neg), mockOk = caught(M, sc.mock);
            std::printf("[L1-SELFTEST] scenario %-46s POS: %s (mism=%llu keptAv=%llu replanAv=%llu avoided=%llu patchOrSkip=%llu "
                        "suppress=%llu sysSuppress=%llu) | %s: %s (mism=%llu avoided=%llu keptAv=%llu) | %s: %s (mism=%llu keptAv=%llu)\n",
                        sc.name, posOk ? "PASS" : "FAIL", (unsigned long long)P.mism, (unsigned long long)P.keptAv,
                        (unsigned long long)P.replanAv, (unsigned long long)P.avoided, (unsigned long long)P.patches,
                        (unsigned long long)P.sup, (unsigned long long)P.sysSup,
                        armName(sc.neg), negOk ? "CAUGHT (expected)" : "NOT CAUGHT (selftest FAIL)", (unsigned long long)N.mism,
                        (unsigned long long)N.avoided, (unsigned long long)N.keptAv,
                        armName(sc.mock), mockOk ? "CAUGHT (expected)" : "NOT CAUGHT (selftest FAIL)", (unsigned long long)M.mism,
                        (unsigned long long)M.keptAv);
            if (!posOk || !negOk || !mockOk) ++failures;
        }
    }

    const Arm arms[] = { Arm::POS, Arm::NEG_MARK, Arm::NEG_GEN, Arm::MOCK_NOOP, Arm::MOCK_NOSTAMP, Arm::MOCK_NORETIRED,
                         Arm::MOCK_NOINVAL, Arm::MOCK_NOHILITE, Arm::MOCK_NOCOLLIDE, Arm::NEG_CROWDFULL, Arm::NEG_NOEVAL,
                         Arm::MOCK_NODEMOTE, Arm::MOCK_NOBEARD, Arm::MOCK_NONOTES, Arm::MOCK_NOCACHE };
    for (Arm arm : arms) {
        if (only && std::strcmp(only, armName(arm)) != 0) continue;
        uint64_t frames = 0, caughtRuns = 0, runs = 0, skips = 0, patches = 0, fulls = 0, kept = 0, proc = 0;
        uint64_t evalAv = 0, keptAv = 0, replanAv = 0, dAv = 0, avoided = 0, dup = 0, bothInOneRun = 0, active = 0;
        uint64_t sup = 0, ret = 0, sysSup = 0;
        uint64_t firstCatch = 0; std::string firstWhat; int firstSeed = -1, firstStream = -1;
        uint64_t perStreamOk[ST_N] = {}, perStreamRuns[ST_N] = {};
        uint64_t why[l1sk::WHY_BITS] = {};
        for (int s = 0; s < ST_N; ++s) {
            for (int seed = 0; seed < seeds; ++seed) {
                Sim sim(0x149ull * 1000003ull + (uint64_t)seed * 7919ull + (uint64_t)s * 104729ull, arm, s);
                const bool ok = sim.run(nFrames, std::getenv("L1_VERBOSE") != nullptr);
                ++runs; ++perStreamRuns[s];
                frames += sim.frames;
                skips += sim.L.skips; patches += sim.L.patches; fulls += sim.L.fulls;
                kept += sim.L.keptUnits; proc += sim.L.procUnits;
                evalAv += sim.L.hgEvalAv; keptAv += sim.L.hgKeptAv; replanAv += sim.L.hgReplanAv; dAv += sim.L.hgDAv;
                avoided += sim.L.hgAvoided; dup += sim.L.hgDup; active += sim.F.planActive;
                sup += sim.F.suppress; ret += sim.F.retain_; sysSup += sim.F.sysSuppress;
                if (sim.L.hgReplanAv > 0 && sim.L.hgAvoided > 0) ++bothInOneRun;
                for (int b = 0; b < l1sk::WHY_BITS; ++b) why[b] += sim.L.whyCount[b];
                if (ok) ++perStreamOk[s];
                else {
                    ++caughtRuns;
                    if (firstSeed < 0) { firstSeed = seed; firstStream = s; firstCatch = sim.firstMismFrame; firstWhat = sim.firstWhat; }
                }
            }
        }
        const bool witness = skips > 0 && patches > 0;
        const bool hgWitness = keptAv > 0 && replanAv > 0 && avoided > 0 && bothInOneRun > 0;
        bool pass;
        if (arm == Arm::POS) pass = caughtRuns == 0 && witness && fulls > 0 && hgWitness;
        else if (arm == Arm::MOCK_NOOP) pass = caughtRuns > 0 && skips > 0;   /* caught, and the mock was the one that ran */
        else if (arm == Arm::NEG_CROWDFULL) pass = caughtRuns == 0 && !hgWitness && avoided == 0;   /* correct, but the witness FAILS */
        else if (arm == Arm::MOCK_NOCACHE) pass = caughtRuns > 0 && replanAv > keptAv;   /* stale keeps: caught */
        else pass = caughtRuns > 0 && patches > 0;   /* caught, and the mechanism ran in this arm */
        std::printf("[L1-SELFTEST] arm=%-14s runs=%llu frames=%llu skips=%llu patches=%llu fulls=%llu keptUnits=%llu procUnits=%llu "
                    "mismRuns=%llu | hg: evalAv=%llu keptAv=%llu replanAv=%llu dAv=%llu avoided=%llu dup=%llu runsWithReplanAndAvoided=%llu -> %s",
                    armName(arm), (unsigned long long)runs, (unsigned long long)frames, (unsigned long long)skips,
                    (unsigned long long)patches, (unsigned long long)fulls, (unsigned long long)kept, (unsigned long long)proc,
                    (unsigned long long)caughtRuns, (unsigned long long)evalAv, (unsigned long long)keptAv,
                    (unsigned long long)replanAv, (unsigned long long)dAv, (unsigned long long)avoided, (unsigned long long)dup,
                    (unsigned long long)bothInOneRun,
                    arm == Arm::POS ? (pass ? "PASS" : "FAIL")
                    : (arm == Arm::NEG_CROWDFULL)
                        ? (pass ? "WITNESS FAILS (expected)" : "WITNESS HOLDS (selftest FAIL)")
                        : (pass ? "CAUGHT (expected)" : "NOT CAUGHT (selftest FAIL)"));
        if (firstSeed >= 0)
            std::printf(" | first: stream=%s seed=%d frame=%llu what=%s", streamName(firstStream), firstSeed,
                        (unsigned long long)firstCatch, firstWhat.c_str());
        std::printf("\n");
        if (arm == Arm::POS || arm == Arm::NEG_CROWDFULL) {
            std::printf("[L1-SELFTEST]   %s FULL reasons: off=%llu sInvalid=%llu pInvalid=%llu allInval=%llu handoff=%llu contrib=%llu hgDup=%llu"
                        " | FULL-engine plans active=%llu suppress=%llu retain=%llu sysSuppress=%llu\n", armName(arm),
                        (unsigned long long)why[0], (unsigned long long)why[1], (unsigned long long)why[2],
                        (unsigned long long)why[3], (unsigned long long)why[4], (unsigned long long)why[5],
                        (unsigned long long)why[6], (unsigned long long)active, (unsigned long long)sup,
                        (unsigned long long)ret, (unsigned long long)sysSup);
            std::printf("[L1-SELFTEST]   per stream ok/runs:");
            for (int s = 0; s < ST_N; ++s)
                std::printf(" %s=%llu/%llu", streamName(s), (unsigned long long)perStreamOk[s], (unsigned long long)perStreamRuns[s]);
            std::printf("\n");
        }
        if (!pass) ++failures;
    }
    std::printf("[L1-SELFTEST] %s\n", failures ? "FAIL" : "PASS");
    return failures ? 1 : 0;
}
