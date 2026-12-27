/* head_guard_plan.h — the hidden-head / system-bake plan of the retained skinned add-to-graph, as a pure core.
 *
 * Lifted verbatim (logic, order of every call, order of every container) from draw_builder.cpp's
 * headGuardBuildPlan. draw_builder.cpp runs it through a live environment (scene, mesh registry, palette manager,
 * part shelter: all PIN_RENDER reads, as before); engine/tests/ drive the SAME code through synthetic environments.
 * Nothing here touches a viewer type: the record type is a template parameter and every live read is an Env call.
 *
 * Rec must expose: avatarLID, objectLID (uint32_t), headPredicateHidden, headClass (uint8_t).
 * Env must expose:
 *   bool     guardOn(), systemOn(), pair2On()               process-lifetime switches
 *   bool     meshHeadPresent(const Rec&)                    M44d outfit proof for this record
 *   void     noteMeshHead(const Rec&)                       side effect: the shelter's mesh-head note
 *   bool     systemBakeCandidate(const Rec&)                M44a candidate verdict for this record
 *   uint64_t fallbackFor(const Rec&)                        RETAIN material for a hidden record
 *   void     describe(const Rec* in, const std::vector<size_t>& cands, std::vector<HeadGuardNode>& nodes)
 *                                                           one node per describable candidate, in cands order
 *   bool     shelteredMeshHead(uint32_t avatarLID)          the shelter's still-sheltered mesh head
 *   void     phase(int ph, size_t count)                    instrumentation only (no effect on the plan)
 *
 * AVATAR LOCALITY (what the L1 per-avatar rung rests on; engine/tests/head_guard_locality_selftest.cpp checks it).
 * Every decision is keyed by one avatar: pairs need off.avatarLID == on.avatarLID (both passes); the outfit proof is
 * a per-avatar set; the system rule reads its own avatar's proof and shelter; the M28 donor set holds same-avatar
 * pairs only. The crowd-wide parts are (a) activity (any hidden / any candidate anywhere), which changes nothing for
 * an avatar without a contributor (its units stay RAW / fallback 0 / unpaired either way), and (b) the ORDER of the
 * edge sort and of the node list. Restricting the input to a set of avatars keeps every avatar's relative order, and
 * the envelope pass is greedy per connected set of edges (edges never join two avatars), so an avatar's pairs depend
 * only on its own edges' relative order. ONE precondition: no comparator tie inside one avatar. A tie needs two edges
 * with equal delta and equal off and on objectLIDs, i.e. two head nodes of one avatar with the same objectLID; then
 * std::sort may break it by position, which depends on the rest of the crowd. Callers that rely on locality check
 * that precondition (draw_builder.cpp falls back to the crowd-wide path when it fails).
 * The live inputs an avatar's plan reads are listed at draw_builder.cpp's HG-LIVE-INPUTS block.
 */
#pragma once
#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#include "head_detail_admission.h"

enum HeadGuardAction : uint8_t {
    HEADGUARD_RAW = 0,
    HEADGUARD_RETAIN = 1,
    HEADGUARD_SUPPRESS = 2,
    /* M44a extension only: system head/hair bake suppressed after a real mesh
     * head is admitted.  Keeping a distinct action preserves every M28 census
     * and fallback transition byte-for-byte. */
    HEADGUARD_SYSTEM_SUPPRESS = 3
};

static inline bool headGuardSuppresses(uint8_t action) {
    return action == HEADGUARD_SUPPRESS
        || action == HEADGUARD_SYSTEM_SUPPRESS;
}

struct HeadGuardNode {
    size_t inputIndex = 0;
    uint32_t avatarLID = 0;
    uint32_t rootLID = 0;
    uint32_t parentLID = 0;
    uint32_t lodFaces = 0;
    float pos[3] = {};
    float rot[4] = {};
    float scale[3] = {};
    bool hidden = false;
    bool visible = false;
    bool ready = false;
};

struct HeadGuardPlan {
    bool active = false;
    std::vector<uint8_t> action;
    std::vector<uint64_t> fallbackMaterial;
    std::vector<int32_t> pairInput;
    std::vector<size_t> earlyOn;
    std::vector<uint8_t> systemBakeCandidate;
};

static inline float headGuardTransformDelta(const HeadGuardNode& a,
                                            const HeadGuardNode& b) {
    float d = 0.0f;
    for (int i = 0; i < 3; ++i) d += std::fabs(a.pos[i] - b.pos[i]);
    float qMinus = 0.0f, qPlus = 0.0f;
    for (int i = 0; i < 4; ++i) {
        qMinus += std::fabs(a.rot[i] - b.rot[i]);
        qPlus += std::fabs(a.rot[i] + b.rot[i]);
    }
    d += std::min(qMinus, qPlus); // q and -q encode the same rotation.
    for (int i = 0; i < 3; ++i) d += std::fabs(a.scale[i] - b.scale[i]);
    return d;
}

namespace hgp {

enum : int { PH_START = 0, PH_NOTES = 1, PH_SCAN = 2, PH_ACTIVE = 3, PH_FALLBACK = 4, PH_DESCRIBE = 5, PH_EDGES = 6,
             PH_PAIR = 7, PH_SYSTEM = 8 };

template <class Rec, class Env>
inline HeadGuardPlan buildPlan(const Rec* in, size_t n, Env& env) {
    HeadGuardPlan plan;
    env.phase(PH_START, 0);
    const bool guardOn = env.guardOn();
    const bool systemOn = env.systemOn();
    if (!guardOn && !systemOn) return plan;

    /* This producer must run even on a rebuild with no system-detail row: the
     * immediate pre-TP shelter refresh consumes the remembered outfit proof. */
    std::unordered_set<uint32_t> currentOutfitMeshHead;
    if (systemOn) {
        for (size_t i = 0; i < n; ++i) {
            if (!env.meshHeadPresent(in[i])) continue;
            currentOutfitMeshHead.insert(in[i].avatarLID);
            env.noteMeshHead(in[i]);
        }
    }
    env.phase(PH_NOTES, 0);

    bool anyHidden = false;
    for (size_t i = 0; guardOn && i < n; ++i) {
        if (in[i].headPredicateHidden) { anyHidden = true; break; }
    }
    std::vector<size_t> systemCandidates;
    if (systemOn) {
        for (size_t i = 0; i < n; ++i)
            if (env.systemBakeCandidate(in[i]))
                systemCandidates.push_back(i);
    }
    env.phase(PH_SCAN, 0);
    if (!anyHidden && systemCandidates.empty()) return plan;
    plan.active = true;
    env.phase(PH_ACTIVE, 0);
    plan.action.assign(n, HEADGUARD_RAW);
    plan.fallbackMaterial.assign(n, 0);
    plan.pairInput.assign(n, -1);
    plan.systemBakeCandidate.assign(n, 0);
    for (size_t i = 0; i < n; ++i) {
        if (!guardOn || !in[i].headPredicateHidden) continue;
        plan.action[i] = HEADGUARD_RETAIN;
        plan.fallbackMaterial[i] = env.fallbackFor(in[i]);
    }
    env.phase(PH_FALLBACK, 0);

    /* First restrict the topology walk to affected avatars. Describing every
     * head candidate in the crowd would make one hidden link pay scene lookups
     * for unrelated avatars, contrary to this rebuild-only PIN_RENDER node's
     * bounded-work contract. */
    std::unordered_set<uint32_t> affectedAvatars;
    for (size_t i = 0; i < n; ++i) {
        if (guardOn && in[i].headPredicateHidden)
            affectedAvatars.insert(in[i].avatarLID);
    }

    std::vector<HeadGuardNode> nodes;
    nodes.reserve(affectedAvatars.size() * 8u);
    /* Candidate inputs in the legacy's exact order: hidden units first, then the non-hidden units
     * of affected avatars. Both describe arms consume this one list. */
    static std::vector<size_t> s_hgCands;
    s_hgCands.clear();
    for (size_t i = 0; i < n; ++i) {
        if (!guardOn || !in[i].headPredicateHidden) continue;
        s_hgCands.push_back(i);
    }
    for (size_t i = 0; i < n; ++i) {
        if (!guardOn || in[i].headPredicateHidden
            || affectedAvatars.count(in[i].avatarLID) == 0) continue;
        s_hgCands.push_back(i);
    }
    env.describe(in, s_hgCands, nodes);
    env.phase(PH_DESCRIBE, nodes.size());

    struct Edge { float delta; int32_t offNode; int32_t onNode; };
    std::vector<Edge> edges;
    for (int32_t oi = 0; oi < static_cast<int32_t>(nodes.size()); ++oi) {
        const HeadGuardNode& off = nodes[oi];
        if (!off.hidden) continue;
        for (int32_t vi = 0; vi < static_cast<int32_t>(nodes.size()); ++vi) {
            const HeadGuardNode& on = nodes[vi];
            if (!on.visible || off.avatarLID != on.avatarLID
                || off.rootLID != on.rootLID || off.parentLID != on.parentLID
                || off.lodFaces != on.lodFaces) continue;
            const float delta = headGuardTransformDelta(off, on);
            /* The M24 working rule's true pairs occupy a tight local-transform
             * neighbourhood (largest observed L1 delta 0.007927).  Keep a small
             * conservative envelope: anything farther is not proved to be a
             * sibling and therefore fails open. */
            if (delta <= 0.01f) edges.push_back(Edge{ delta, oi, vi });
        }
    }
    env.phase(PH_EDGES, edges.size());
    std::sort(edges.begin(), edges.end(), [&](const Edge& a, const Edge& b) {
        if (a.delta != b.delta) return a.delta < b.delta;
        const HeadGuardNode& ao = nodes[a.offNode];
        const HeadGuardNode& bo = nodes[b.offNode];
        if (in[ao.inputIndex].objectLID != in[bo.inputIndex].objectLID)
            return in[ao.inputIndex].objectLID < in[bo.inputIndex].objectLID;
        return in[nodes[a.onNode].inputIndex].objectLID
             < in[nodes[b.onNode].inputIndex].objectLID;
    });

    std::vector<uint8_t> offUsed(nodes.size(), 0), onUsed(nodes.size(), 0);
    std::unordered_set<size_t> earlySeen;
    for (const Edge& edge : edges) {
        if (offUsed[edge.offNode] || onUsed[edge.onNode]) continue;
        offUsed[edge.offNode] = onUsed[edge.onNode] = 1;
        const HeadGuardNode& off = nodes[edge.offNode];
        const HeadGuardNode& on = nodes[edge.onNode];
        plan.pairInput[off.inputIndex] = static_cast<int32_t>(on.inputIndex);
        if (on.ready) {
            plan.action[off.inputIndex] = HEADGUARD_SUPPRESS;
            if (earlySeen.insert(on.inputIndex).second) plan.earlyOn.push_back(on.inputIndex);
        }
    }

    /* M28b unique-twin pass. A creator can rotate or scale one link of a HUD head
     * switch away from its twin (Lilith: same avatar/root/parent/LOD faces, local
     * rotation 5.6 deg apart = L1 0.098), so the envelope above leaves the hidden
     * half unpaired and RETAIN draws it for the whole session. Rigged vertices do
     * not follow the link's local transform, so proximity is only a tie-breaker.
     * This pass touches ONLY nodes the envelope pass left unused on both sides, so
     * every envelope pair (M24: 51/51) is unchanged by construction. It pairs a
     * still-unpaired hidden node with a visible node only when the match is
     * bi-unique on avatar/root/parent/lodFaces: the hidden node has exactly one
     * unused candidate AND that candidate has exactly one unpaired hidden
     * contender. Anything ambiguous stays RETAIN (fail-open, as before). The
     * suppression still needs on.ready here and the graph-ready proof in the add
     * transaction, exactly like an envelope pair. PIN_RENDER: a bounded phase of
     * this same rebuild-only plan node (affected avatars only, O(hidden x nodes)). */
    if (env.pair2On()) {
        auto sameSlot = [](const HeadGuardNode& a, const HeadGuardNode& b) {
            return a.avatarLID == b.avatarLID && a.rootLID == b.rootLID
                && a.parentLID == b.parentLID && a.lodFaces == b.lodFaces;
        };
        std::vector<int32_t> soleOn(nodes.size(), -1);
        std::vector<uint32_t> candN(nodes.size(), 0), contenders(nodes.size(), 0);
        for (int32_t oi = 0; oi < static_cast<int32_t>(nodes.size()); ++oi) {
            if (!nodes[oi].hidden || offUsed[oi]) continue;
            for (int32_t vi = 0; vi < static_cast<int32_t>(nodes.size()); ++vi) {
                if (!nodes[vi].visible || onUsed[vi] || !sameSlot(nodes[oi], nodes[vi])) continue;
                ++candN[oi]; soleOn[oi] = vi; ++contenders[vi];
            }
        }
        for (int32_t oi = 0; oi < static_cast<int32_t>(nodes.size()); ++oi) {
            if (!nodes[oi].hidden || offUsed[oi]) continue;
            if (candN[oi] != 1 || contenders[soleOn[oi]] != 1) continue;   /* none or ambiguous: RETAIN */
            const HeadGuardNode& off = nodes[oi];
            const int32_t vi = soleOn[oi];
            const HeadGuardNode& on = nodes[vi];
            offUsed[oi] = onUsed[vi] = 1;
            plan.pairInput[off.inputIndex] = static_cast<int32_t>(on.inputIndex);
            if (on.ready) {
                plan.action[off.inputIndex] = HEADGUARD_SUPPRESS;
                if (earlySeen.insert(on.inputIndex).second) plan.earlyOn.push_back(on.inputIndex);
            }
        }
    }

    env.phase(PH_PAIR, 0);
    /* M44d post-classifier outfit gate. Record every current mesh-head identity
     * before considering system rows so refresh/arm can carry that provenance
     * across the next circuit handoff. During an active arrival, either a
     * current classified head or its still-sheltered predecessor is sufficient:
     * the system detail is not supposed to be drawn while materials resolve.
     *
     * M28 gets first claim on its ON siblings. Suppressing one of those
     * siblings as a system-bake row would make the established OFF proof fail
     * later in this transaction and change M28's SUPPRESS/RETAIN census. Keep
     * every M28 donor out of this independent post-classifier rule. */
    std::unordered_set<size_t> m28Donors;
    for (size_t i = 0; i < plan.pairInput.size(); ++i) {
        if (in[i].headPredicateHidden && plan.pairInput[i] >= 0)
            m28Donors.insert(static_cast<size_t>(plan.pairInput[i]));
    }
    for (size_t systemIndex : systemCandidates) {
        const Rec& system = in[systemIndex];
        const bool isM28Donor = m28Donors.count(systemIndex) != 0;
        const bool currentHead =
            currentOutfitMeshHead.count(system.avatarLID) != 0;
        const bool shelteredHead = env.shelteredMeshHead(system.avatarLID);
        const bool suppress = headDetailShouldSuppress(
            systemOn, true, isM28Donor, currentHead, shelteredHead);
        if (isM28Donor) continue;
        plan.systemBakeCandidate[systemIndex] = 1;
        if (!suppress) continue;
        plan.action[systemIndex] = HEADGUARD_SYSTEM_SUPPRESS;
    }
    env.phase(PH_SYSTEM, 0);
    return plan;
}

/* The add transaction's graph-ready proof, run after the early ON units were processed: an M28 SUPPRESS whose ON
 * sibling is missing, or whose retained range is not ready in the graph, falls back to RETAIN. readyF(on) is the
 * graph query for the ON record. M44d system suppression is proved by outfit provenance, not here. */
template <class Rec, class ReadyF>
inline void readyDowngrade(HeadGuardPlan& plan, const Rec* in, size_t n, ReadyF readyF) {
    for (size_t offIndex = 0; offIndex < n; ++offIndex) {
        const uint8_t suppressAction = plan.action[offIndex];
        if (!headGuardSuppresses(suppressAction)) continue;
        if (suppressAction == HEADGUARD_SYSTEM_SUPPRESS) continue;
        const int32_t onIndex = plan.pairInput[offIndex];
        if (onIndex < 0 || static_cast<size_t>(onIndex) >= n) {
            plan.action[offIndex] = HEADGUARD_RETAIN;
            continue;
        }
        if (!readyF(in[static_cast<size_t>(onIndex)])) plan.action[offIndex] = HEADGUARD_RETAIN;
    }
}

/* The beard census of one add: per avatar with a system candidate, 1 = every candidate SYSTEM_SUPPRESS, 2 = at
 * least one drawn (the explicit classic fail-open). The map's iteration order is not part of the result (the
 * consumer keeps one state per avatar). */
template <class Rec>
inline void beardStates(const HeadGuardPlan& plan, const Rec* in, size_t n,
                        std::unordered_map<uint32_t, uint32_t>& beardState) {
    for (size_t i = 0; i < n; ++i) {
        if (i >= plan.systemBakeCandidate.size()
            || !plan.systemBakeCandidate[i]) continue;
        const uint32_t av = in[i].avatarLID;
        const uint32_t state = plan.action[i] == HEADGUARD_SYSTEM_SUPPRESS
                             ? 1u : 2u;
        auto it = beardState.find(av);
        if (it == beardState.end()) beardState.emplace(av, state);
        else if (state == 2u) it->second = 2u;
    }
}

} /* namespace hgp */

namespace hgp {
/* The locality precondition (see the header comment): no two head records (headClass, objectLID != 0: the only
 * records describe can turn into nodes) of one avatar share an objectLID. When it holds, no two distinct edges of
 * one avatar compare equal, so the edge sort's result restricted to that avatar does not depend on the rest of the
 * input. O(k log k) over the head records only. */
template <class Rec>
inline bool headObjectsUnique(const Rec* in, size_t n) {
    std::vector<uint64_t> keys;
    for (size_t i = 0; i < n; ++i)
        if (in[i].headClass && in[i].objectLID != 0)
            keys.push_back(((uint64_t)in[i].avatarLID << 32) | in[i].objectLID);
    std::sort(keys.begin(), keys.end());
    return std::adjacent_find(keys.begin(), keys.end()) == keys.end();
}
} /* namespace hgp */

namespace hgp {
/* headObjectsUnique over base[idx[0..n)]: the same precondition for records named by index. */
template <class Base>   /* a pointer, or anything whose operator[] gives a record */
inline bool headObjectsUniqueIdx(const Base& base, const uint32_t* idx, size_t n) {
    std::vector<uint64_t> keys;
    for (size_t k = 0; k < n; ++k) {
        const auto& r = base[idx[k]];
        if (r.headClass && r.objectLID != 0) keys.push_back(((uint64_t)r.avatarLID << 32) | r.objectLID);
    }
    std::sort(keys.begin(), keys.end());
    return std::adjacent_find(keys.begin(), keys.end()) == keys.end();
}
} /* namespace hgp */
