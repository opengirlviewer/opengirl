/* l1_skin_patch.h — L1 (Duet item 149, 2026-12-20): the skinned add-to-graph follows what changed.
 *
 * The pure, viewer-free core of L1. draw_builder.cpp uses it on the render thread (PIN_RENDER); the CPU oracle
 * engine/tests/l1_skinbuild_patch_selftest.cpp drives the SAME functions over synthetic avatar sets.
 *
 * THE PROBLEM. The body build hands ~7,000 skinned records to the render thread every armed frame. The splice copies
 * all of them (~1.2 KB each) into g_skinInputs and add-to-graph walks all of them, although its change-guard turns
 * nearly every unit into a no-op hit: about 3 records change per build.
 *
 * THE MECHANISM. Each record the build outputs gets a compact entry (VEnt: canonical key, avatar, the avatar's
 * retention generation, vb, ib). The generation moves whenever the avatar is assembled fresh (G2 dirty), so two
 * entries with the same key, avatar, generation, vb and ib describe byte-identical records up to the volatile mm
 * (which the splice restamps from the live feed and which the guard signature excludes). plan() compares the
 * pending build's entries P with the entries S of the build the LAST add-to-graph committed, plus the live
 * per-avatar state, and returns either FULL (today's path) or PATCH: the avatars D whose units must be spliced and
 * processed (in canonical order, so the graph sees the same mutation sequence as the full path, whose other units
 * are guard hits), and the kept units, whose guard entries are refreshed in place. D empty = nothing is spliced.
 *
 * An avatar is in D when any of: a unit of it appears / disappears / moves between avatars; its generation, vb or
 * ib differs; its S unit was not committed (dropped or never stored); it is not present or gated now; it was not
 * spliced last time; its palette id differs from the one stamped at the last splice (the splice restamps it and it
 * is in the guard signature); a guard-invalidation hook named it since the last add; it is a highlight target
 * (those bypass the guard); one of its buffers was retired since the last splice.
 * FULL when: L1 is off; S or P is not a valid canonical sequence (not strictly ascending keys = a tie the canonical
 * sort breaks by input order, or a body key that collides with the avatar's own eye/lash key); the whole guard was
 * invalidated; the shelter handoff is open (per-unit admits run even on hits); or, with hgPerAvatar off, any kept unit
 * contributes to the head-guard plan (the crowd-wide rule: the plan then needs every record).
 *
 * HEAD-GUARD PER AVATAR (hgPerAvatar, default ON in the viewer). The head-guard plan is avatar-local (head_guard_plan.h;
 * engine/tests/head_guard_locality_selftest.cpp), so a kept unit that feeds the plan no longer forces FULL: its avatar
 * is listed in hgEvalAv, and the caller re-runs that avatar's plan from its own records and the live state. If the
 * actions it gets equal the ones committed (UnitCache::hgAction / hgFallback), the full path would hit every unit of
 * that avatar and it stays kept; otherwise demote() moves the avatar into D (it re-plans and is processed; the rest of
 * the crowd stays PATCH). The live state the plan reads (transforms, palette readiness, graph readiness, ...) is read
 * afresh by that re-run, so a change of it while the avatar's records stand still re-plans the avatar, never PATCHes
 * it stale.
 *
 * ORDER (PIN_SEQ, unchanged): the canonical order of P is the build's (PASS-C ascending candidates, retained append,
 * canonical sort); proc is ascending in it, and the caller processes prefix -> proc exactly as the full path would
 * process prefix -> all (hits are no-ops). Nothing here sorts or reorders records.
 */
#pragma once
#include <cstdint>
#include <cstddef>
#include <vector>
#include <unordered_map>
#include <utility>
#include <algorithm>
#include <iterator>

#include "head_guard_plan.h"

namespace l1sk {

/* One output record of a build, in the build's canonical order. */
struct VEnt {
    uint64_t key;   /* the canonical sort key: (unitIdx << 32) | meshIdBase */
    uint64_t gen;   /* the avatar's retention generation (moves on every fresh assembly of that avatar) */
    uint64_t vb;
    uint64_t ib;
    uint32_t av;
    uint32_t pad;
};

/* What the last L1 add-to-graph left for one S unit. */
struct UnitCache {
    void*    ent = nullptr;     /* the unit's guard entry (a node-stable map value), null = not committed */
    uint32_t objectLID = 0;
    uint8_t  meshHeadNote = 0;  /* the head plan noted this unit's mesh head (re-noted when kept) */
    uint8_t  planContrib = 0;   /* this unit feeds the head-guard plan (its avatar's plan must be re-checked) */
    uint8_t  hgAction = 0;      /* the head-guard action this unit was committed with (0 = RAW) */
    uint64_t hgFallback = 0;    /* ... and its RETAIN fallback material (both are in the committed guard signature) */
    uint8_t  hgKind = 0;        /* counters only: the contributor kind the crowd-wide rule would see (caller-defined bits) */
};

/* The live state of one avatar at the last splice. */
struct AvStamp { uint32_t pid = 0; uint8_t spliced = 0; /* present and ungated */ };

enum : uint32_t {
    WHY_OFF       = 1u << 0,
    WHY_S_INVALID = 1u << 1,
    WHY_P_INVALID = 1u << 2,
    WHY_ALL_INVAL = 1u << 3,
    WHY_HANDOFF   = 1u << 4,
    WHY_CONTRIB   = 1u << 5,
    WHY_HG_DUP    = 1u << 6,   /* the head-guard locality precondition failed (two head records of one avatar share an object) */
};
static constexpr int WHY_BITS = 7;

struct Plan {
    bool     patch = false;          /* false = FULL (today's path) */
    uint32_t why = 0;                /* FULL reasons (WHY_*) */
    std::vector<uint32_t> proc;      /* P indices to splice + process, ascending (avatars in D) */
    std::vector<uint32_t> kept;      /* P indices whose committed unit is kept, ascending */
    std::vector<uint32_t> keptFromS; /* the S index of each kept unit */
    uint32_t dirtyAvN = 0;           /* |D| among P's avatars */
    std::vector<uint32_t> hgEvalAv;  /* hgPerAvatar: kept avatars with a unit that feeds the head-guard plan (first-kept order) */
    void clear() { patch = false; why = 0; proc.clear(); kept.clear(); keptFromS.clear(); dirtyAvN = 0; hgEvalAv.clear(); }
};

/* The eye/lash prefix units key the guard as meshIdBase = 0xFF000000 + avatar * 4 (draw_builder.cpp SkinInputRec). */
inline bool bodyKeyCollidesWithPrefix(const VEnt& e) {
    return (uint32_t)(e.key & 0xFFFFFFFFull) == 0xFF000000u + e.av * 4u;
}

/* A canonical sequence: strictly ascending keys (no tie for the sort's input order to break) and no body key that
 * shares the guard key of its own avatar's eye/lash prefix unit. */
inline bool seqValid(const std::vector<VEnt>& v) {
    for (size_t i = 0; i < v.size(); ++i) {
        if (i > 0 && !(v[i - 1].key < v[i].key)) return false;
        if (bodyKeyCollidesWithPrefix(v[i])) return false;
    }
    return true;
}

/* live(av, present&, gated&, pid&); stamp(av) -> const AvStamp* (null = not stamped); retired(handle) -> bool;
 * invalidated(av) -> bool; hilite(av) -> bool. globalWhy carries the caller's FULL reasons (WHY_OFF, WHY_ALL_INVAL,
 * WHY_HANDOFF). cacheS is aligned with S. */
template <class LiveF, class StampF, class RetiredF, class InvalF, class HiliteF>
inline void plan(const std::vector<VEnt>& S, const std::vector<UnitCache>& cacheS, bool sValid,
                 const std::vector<VEnt>& P, bool pValid, uint32_t globalWhy,
                 LiveF live, StampF stamp, RetiredF retired, InvalF invalidated, HiliteF hilite, Plan& out,
                 bool hgPerAvatar = false) {
    out.clear();
    uint32_t why = globalWhy;
    if (!sValid || cacheS.size() != S.size()) why |= WHY_S_INVALID;
    if (!pValid) why |= WHY_P_INVALID;
    if (why) { out.why = why; return; }

    /* avatar status: 1 = clean so far, 2 = dirty (in D) */
    std::unordered_map<uint32_t, uint8_t> st;
    st.reserve(128);
    auto mark = [&](uint32_t av) { st[av] = 2; };
    std::vector<int64_t> sOf(P.size(), -1);

    /* 1. two-pointer walk over the two canonical sequences */
    size_t i = 0, j = 0;
    while (i < P.size() || j < S.size()) {
        if (j >= S.size() || (i < P.size() && P[i].key < S[j].key)) { mark(P[i].av); ++i; continue; }
        if (i >= P.size() || S[j].key < P[i].key) { mark(S[j].av); ++j; continue; }
        const VEnt& a = P[i];
        const VEnt& b = S[j];
        if (a.av != b.av) { mark(a.av); mark(b.av); }
        else if (a.gen != b.gen || a.vb != b.vb || a.ib != b.ib || cacheS[j].ent == nullptr) mark(a.av);
        else sOf[i] = (int64_t)j;
        ++i; ++j;
    }

    /* 2. live state, once per avatar of P; retired buffers, per unit */
    for (size_t k = 0; k < P.size(); ++k) {
        const VEnt& e = P[k];
        auto it = st.find(e.av);
        if (it == st.end()) {
            bool present = false, gated = true; uint32_t pid = 0;
            live(e.av, present, gated, pid);
            const AvStamp* sp = stamp(e.av);
            const bool clean = present && !gated && sp != nullptr && sp->spliced && sp->pid == pid
                            && !invalidated(e.av) && !hilite(e.av);
            it = st.emplace(e.av, (uint8_t)(clean ? 1 : 2)).first;
        }
        if (it->second == 1 && (retired(e.vb) || retired(e.ib))) it->second = 2;
    }

    /* 3. split P */
    for (size_t k = 0; k < P.size(); ++k) {
        if (st[P[k].av] == 2) { out.proc.push_back((uint32_t)k); continue; }
        out.kept.push_back((uint32_t)k);
        out.keptFromS.push_back((uint32_t)sOf[k]);   /* >= 0: an unmatched unit marked its avatar in step 1 */
    }
    for (const auto& kv : st) if (kv.second == 2) ++out.dirtyAvN;
    if (!hgPerAvatar) {
        for (uint32_t s : out.keptFromS)
            if (cacheS[s].planContrib) { out.clear(); out.why = WHY_CONTRIB; return; }
    } else {
        for (size_t k = 0; k < out.kept.size(); ++k) {
            if (!cacheS[out.keptFromS[k]].planContrib) continue;
            const uint32_t av = P[out.kept[k]].av;
            if (st[av] == 3) continue;
            st[av] = 3;                                   /* listed once */
            out.hgEvalAv.push_back(av);
        }
    }
    out.patch = true;
}

/* Move every kept unit of the avatars in `avs` into proc (their avatars join D). Both lists stay ascending in P. */
template <class AvSet>
inline void demote(Plan& pl, const std::vector<VEnt>& P, const AvSet& avs) {
    if (avs.empty()) return;
    std::vector<uint32_t> moved, kept, keptFromS;
    for (size_t k = 0; k < pl.kept.size(); ++k) {
        if (avs.count(P[pl.kept[k]].av)) moved.push_back(pl.kept[k]);
        else { kept.push_back(pl.kept[k]); keptFromS.push_back(pl.keptFromS[k]); }
    }
    if (moved.empty()) return;
    std::vector<uint32_t> proc;
    proc.reserve(pl.proc.size() + moved.size());
    std::merge(pl.proc.begin(), pl.proc.end(), moved.begin(), moved.end(), std::back_inserter(proc));
    pl.proc.swap(proc); pl.kept.swap(kept); pl.keptFromS.swap(keptFromS);
    std::unordered_map<uint32_t, uint8_t> seen;
    for (uint32_t k : moved) if (seen.emplace(P[k].av, 1).second) ++pl.dirtyAvN;
}

/* HEAD-GUARD PER AVATAR: re-check one KEPT avatar (every unit of it is kept). units = (P index, S index) of its units.
 * Its relevant records (relevant(r): the ones the plan can act on or read; the rest must have been committed RAW /
 * fallback 0) are copied, restamped as the splice would (restamp(r)), and planned through env (head_guard_plan.h) with
 * the add's graph-ready downgrade (ready(on)). Returns 0 when every unit gets exactly the action + fallback it was
 * committed with (the full path would hit every unit: keep the avatar; beardOut = its beard states; env collected its
 * mesh-head notes), 1 when anything differs or a unit would be RETAIN without a fallback (the guard bypass: the full
 * path processes such a unit on every add): re-plan, 2 when the locality precondition fails for it. */
template <class Rec, class Pend, class Env, class RelevantF, class RestampF, class ReadyF>   /* Pend: a pointer, or anything with operator[] */
inline int hgRecheckAvatar(const std::vector<std::pair<uint32_t, uint32_t>>& units, const Pend& pending,
                           const std::vector<UnitCache>& cacheS, RelevantF relevant, RestampF restamp, Env& env,
                           ReadyF ready, std::vector<Rec>& scratch, std::vector<uint32_t>& scratchS,
                           std::unordered_map<uint32_t, uint32_t>& beardOut) {
    scratch.clear(); scratchS.clear(); beardOut.clear();
    for (const auto& u : units) {
        const Rec& r = pending[u.first];
        const UnitCache& c = cacheS[u.second];
        if (!relevant(r)) {
            if (c.hgAction != HEADGUARD_RAW || c.hgFallback != 0) return 1;
            continue;
        }
        scratch.push_back(r);
        restamp(scratch.back());
        scratchS.push_back(u.second);
    }
    if (!hgp::headObjectsUnique(scratch.data(), scratch.size())) return 2;
    HeadGuardPlan p = hgp::buildPlan(scratch.data(), scratch.size(), env);
    if (p.active) hgp::readyDowngrade(p, scratch.data(), scratch.size(), ready);
    for (size_t j = 0; j < scratch.size(); ++j) {
        const uint8_t a = p.active ? p.action[j] : (uint8_t)HEADGUARD_RAW;
        const uint64_t fb = p.active ? p.fallbackMaterial[j] : 0;
        if (a == HEADGUARD_RETAIN && fb == 0) return 1;
        const UnitCache& c = cacheS[scratchS[j]];
        if (c.hgAction != a || c.hgFallback != fb) return 1;
    }
    if (p.active) hgp::beardStates(p, scratch.data(), scratch.size(), beardOut);
    return 0;
}

/* The effective list a PATCH leaves, in P order: proc units from P, kept units from the S list, both through the
 * caller's restamp (which may drop a record: it returns false). The live viewer never materialises this list (the
 * kept records are already committed in the scene graph); the oracle uses it to show that P's order with kept units
 * taken from S reproduces the full splice record for record. */
template <class Rec, class Restamp>
inline void applyList(const std::vector<Rec>& sList, const std::vector<Rec>& pList, const Plan& pl,
                      Restamp restamp, std::vector<Rec>& out) {
    out.clear();
    size_t a = 0, b = 0;
    while (a < pl.proc.size() || b < pl.kept.size()) {
        const bool takeProc = b >= pl.kept.size() || (a < pl.proc.size() && pl.proc[a] < pl.kept[b]);
        Rec r = takeProc ? pList[pl.proc[a]] : sList[pl.keptFromS[b]];
        if (takeProc) ++a; else ++b;
        if (restamp(r)) out.push_back(r);
    }
}

} /* namespace l1sk */
