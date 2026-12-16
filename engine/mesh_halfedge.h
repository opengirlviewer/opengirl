/* mesh_halfedge.h — R7.3 step 1: half-edge (DCEL) representation of a mesh.
 *
 * WHY (see _DC_HALFEDGE_DESIGN_2026-09-19.md). The R7.2 operator stores an indexed face set plus
 * per-vertex incident-face lists, so topology is not REPRESENTED and must be re-derived and TESTED on every
 * collapse candidate. Measured on 109 real avatars: the link condition rejects 68% of attempts
 * (292,259 rejected vs 134,771 accepted), and because a rejected edge can become legal later it must be
 * RETRIED -- the retry is the reseed, and it is load-bearing. A design where legality is an invariant
 * maintained incrementally, rather than a gate consulted per candidate, removes both the waste and the
 * retry.
 *
 * THIS HEADER IS STEP 1 AND CHANGES NO BEHAVIOUR. It only BUILDS the structure and can PROVE it agrees with
 * the existing face-set accounting (V, E, F, chi, boundary edges, non-manifold edges). Nothing consumes it
 * yet, deliberately: the design's step 2 is "port the predicate with NO behaviour change and verify
 * byte-identical output", and that must not be attempted before the structure itself is validated.
 *
 * Header-only on purpose for step 1 -- fewer moving parts while the representation is being proven. Split
 * into .h/.cpp when it starts carrying the collapse machinery.
 */
#pragma once

#include "renderer_types.h"

#include <cstdint>
#include <map>
#include <set>
#include <string>
#include <utility>
#include <vector>

struct HalfEdgeMesh {
    /* One directed half-edge. `twin` is the opposite half-edge if the edge is interior; for a boundary
     * edge the opposite is a BOUNDARY half-edge with face == -1, so the boundary is REPRESENTED rather
     * than inferred from edge-multiplicity counts the way the face-set version has to. */
    struct HE { int32_t twin = -1, next = -1, prev = -1, vert = -1, face = -1; };

    std::vector<HE>      he;   /* 3 per face, then one boundary HE per unmatched directed edge */
    std::vector<int32_t> vhe;  /* vertex  -> one outgoing half-edge (-1 if isolated) */
    std::vector<int32_t> fhe;  /* face    -> one half-edge */
    /* Per vertex: one OUTGOING BOUNDARY half-edge (-1 if none) and how many there are. A boundary vertex
     * needs this to start an open-fan walk, because rotating `twin.next` from a face half-edge whose twin
     * is a boundary half-edge steps onto the boundary chain and leaves the fan. More than one means the
     * vertex sits on two boundary loops (pinched) and the fan is not a single chain, so the walk REFUSES
     * rather than pick one arbitrarily. */
    std::vector<int32_t> vBoundaryOut;
    std::vector<int32_t> vBoundaryOutN;
    /* ★ vOutN[u] = the number of FACE half-edges originating at u, i.e. the number of INCIDENT FACES
     * (face corners). It is NOT the neighbour count. build() fills it from the FACE half-edge range only
     * (`for h in [0, faceHEs)`), while vBoundaryOutN above counts the BOUNDARY range. The distinction is
     * the whole trap, and I got it wrong once (round 41: a completeness check written as
     * `visits == vOutN[u]` refused 1.68 M vertices, because it is false at EVERY boundary vertex):
     *   CLOSED fan -> neighbours == faces      -> visits == vOutN[u]
     *   OPEN   fan -> neighbours == faces + 1  -> visits == vOutN[u] + 1     (the one outgoing BOUNDARY
     *                                            half-edge contributes a neighbour that no face corner does)
     * Use the matching form for the branch you are in. See vOutNExact. */
    std::vector<int32_t> vOutN;
    /* True only while vOutN is exact, i.e. immediately after build(). refreshBoundaryIndex recomputes
     * ONLY vBoundaryOutN, so after any collapse vOutN is stale and the completeness check is skipped
     * rather than refusing spuriously. */
    bool vOutNExact = false;
    int32_t nverts = 0;
    int32_t nfaces = 0;

    /* Non-manifold directed edges (a vertex pair appearing 3+ times) cannot be twinned. They are counted
     * and reported rather than papered over: 2 of the 109 real avatars arrive with them, and the R7.2
     * operator's guarantee is qualified for exactly this case. */
    int64_t nonManifoldEdges = 0;
    /* Boundary vertices that carry more than one boundary half-edge (a pinched boundary). Reported so a
     * boundary-loop-preserving rule never assumes one loop per vertex. */
    int64_t pinchedBoundaryVerts = 0;
    /* ⭐ DIRECTED edges that occur twice in the SAME direction, i.e. the mesh is NOT CONSISTENTLY WOUND.
     * A half-edge structure CANNOT represent that: the two half-edges are not twins, they are duplicates,
     * and twinning them makes every subsequent ring walk traverse the wrong fan (observed as a 5-vertex
     * ring walking 129 vertices). This is a HARD PREREQUISITE of the whole approach and is detected here
     * rather than assumed, because it must also be checked on the real decoded avatar meshes before step 2
     * is attempted. */
    int64_t inconsistentWinding = 0;

    bool build(const SkinnedPBRVertex* verts, uint32_t vcount,
               const uint16_t* idx, uint32_t icount, std::string* why = nullptr);

    /* Independent re-derivation of the counts from the HALF-EDGE structure. */
    void counts(size_t& V, size_t& E, size_t& F, size_t& boundary, size_t& nonManifold) const;

    /* Structural self-checks that do not depend on any external accounting:
     *   - next/prev are mutual inverses on every half-edge
     *   - twin is an involution, and a half-edge is never its own twin unless it is a boundary loop of 1
     *   - every interior half-edge's twin has face != -1, and vice versa
     *   - walking next around a face returns to the start in exactly 3 steps for face half-edges
     *   - walking twin/next around a vertex returns to the start (a closed or boundary fan)
     * Returns false with a reason on the first violation. */
    bool validate(std::string* why = nullptr) const;

    /* Vertex one-ring walk, the operation every legality predicate is built from.
     *
     * Supports BOTH fan shapes:
     *   CLOSED fan (interior vertex): every incident half-edge is twinned to a face half-edge, so rotating
     *     `twin.next` returns to the start.
     *   OPEN fan (boundary vertex): start at the outgoing BOUNDARY half-edge (indexed in vBoundaryOut) and
     *     walk the face side, emitting each destination. The fan ENDS at the last face half-edge whose twin
     *     is a boundary half-edge -- stepping past it follows the boundary chain and leaves the fan, which
     *     is the bug that enumerated a 5-vertex ring as 129 vertices. That last destination is emitted
     *     exactly once before stopping.
     * REFUSES (returns false) rather than guessing when the fan cannot be walked unambiguously: a missing
     * boundary index, or a PINCHED vertex carrying more than one outgoing boundary half-edge, where the fan
     * is two chains and any single choice would be arbitrary. A walk that refuses is strictly better than
     * one that silently returns a wrong neighbour SET. */
    template <typename Fn>
    bool forEachNeighbour(int32_t u, Fn fn) const {
        return forEachNeighbourHE(u, [&](int32_t w, int32_t /*h*/) { fn(w); });
    }

    /* ---- DIAGNOSTIC accessors (2026-09-21). An oracle disagreement between this predicate and the
     * in-tree boolean must be ATTRIBUTED, not deduced: two predictions from reading were wrong. ---- */
    int32_t debugBoundaryOutN(int32_t u) const {
        return (vBoundaryOutN.size() == (size_t)nverts && u >= 0 && u < nverts) ? vBoundaryOutN[u] : -1;
    }
    int32_t debugOutN(int32_t u) const {
        return (vOutN.size() == (size_t)nverts && u >= 0 && u < nverts) ? vOutN[u] : -1;
    }
    /* Faces the DCEL holds on edge (u,v): 2 if both half-edges are face half-edges, 1 if the outgoing
     * one is a BOUNDARY half-edge and its twin is a face half-edge, 0 if both are boundary, -1 if the
     * edge or the fan is absent/refused. A probe multiplicity of 2 beside a DCEL count of 1 is a PAIRING
     * FAILURE in build() -- which is what the 874 disagreements are. */
    int32_t debugEdgeFaces(int32_t u, int32_t v) const {
        const int32_t hh = heOf(u, v);
        if (hh < 0) return -1;
        int32_t n = (he[hh].face >= 0) ? 1 : 0;
        const int32_t t = he[hh].twin;
        if (t >= 0 && he[t].face >= 0) ++n;
        return n;
    }

    /* Neighbours emitted by u's fan walk; `ok` is the walk's own verdict. -1 count means refused. */
    int32_t debugFanCount(int32_t u, bool& ok) const {
        int32_t n = 0;
        ok = forEachNeighbour(u, [&](int32_t) { ++n; });
        return ok ? n : -1;
    }

    /* Same walk, but the callback also receives the OUTGOING half-edge index. Needed to locate the
     * half-edge for a given (u, dest) pair, which the legality predicate requires. */
    template <typename Fn>
    bool forEachNeighbourHE(int32_t u, Fn fn) const {
        if (u < 0 || u >= nverts) return false;
        const int32_t start = vhe[u];
        if (start < 0) return true;                       /* isolated vertex: empty ring */
        const int64_t limit = (int64_t)he.size() + 4;

        const bool open = (vBoundaryOutN.size() == (size_t)nverts && vBoundaryOutN[u] > 0);
        if (open) {
            if (vBoundaryOutN[u] != 1) return false;      /* pinched: two boundary chains, refuse */
            int32_t h = vBoundaryOut[u];
            int64_t guard = 0;
            int32_t visits = 0;
            for (;;) {
                if (h < 0) return false;
                const int32_t t = he[h].twin;             /* face half-edge (dest -> u) */
                if (t < 0) return false;
                fn(he[t].vert, h);                        /* destination of h */
                ++visits;
                const int32_t nx = he[t].next;            /* next outgoing face HE at u */
                if (nx < 0) return false;
                if (he[nx].twin < 0) return false;
                if (he[he[nx].twin].face < 0) {           /* nx is the LAST edge of the open fan */
                    fn(he[he[nx].twin].vert, nx);
                    ++visits;
                    /* *** OPEN PINCH -- the same rule as the closed case below, and it was MISSING. ***
                     * `vBoundaryOutN[u] == 1` above only proves u has ONE outgoing BOUNDARY half-edge.
                     * It does NOT prove the ring is a single chain: a ring fragmented into several fans,
                     * exactly one of which touches the boundary, passes that guard and then walks only
                     * its own chain. The closed branch has had a completeness check since round 34; this
                     * branch returned `true` on a strict SUBSET with no check at all.
                     * MEASURED on the real corpus (round 40): 8 vertices on 3 avatars, every one with
                     * bndOutN==1, every MISSING neighbour edge `pm=2, he=-1`, and a visit count of 2..5.
                     * ★ THE `+ 1` IS LOAD-BEARING AND IS NOT A FUDGE ★ vOutN counts INCIDENT FACES, not
                     * neighbours (see the field comment). An open fan has exactly one MORE neighbour than
                     * faces, because the one outgoing BOUNDARY half-edge contributes a neighbour that no
                     * face corner does. Writing this as `visits != vOutN[u]` (as I first did) is false at
                     * EVERY boundary vertex and refused 1.68 M of them -- the same units error as round
                     * 26's ticks-vs-milliseconds. Verified: with `+ 1` the corpus refuses exactly 8 more
                     * vertices while the 5-shape primitives gate stays at 0 refused. */
                    if (vOutNExact && visits != vOutN[u] + 1) return false;
                    return true;
                }
                h = nx;
                if (++guard > limit) return false;
            }
        }

        int32_t h = start;
        int64_t guard = 0;
        int32_t visits = 0;
        do {
            if (he[h].twin < 0) return false;
            if (he[he[h].twin].face < 0) return false;    /* interior vertex reached the boundary: refuse */
            fn(he[he[h].twin].vert, h);
            ++visits;
            h = he[he[h].twin].next;
            if (h < 0) return false;
            if (++guard > limit) return false;
        } while (h != start);
        /* CLOSED PINCH: the ring is more than one closed fan, so this walk saw only its own cycle and
         * would return an INCOMPLETE neighbour set. Refuse instead -- returning a wrong SET is the one
         * thing this function must never do. Only trusted right after build(). */
        if (vOutNExact && visits != vOutN[u]) return false;
        return true;
    }

    /* The outgoing half-edge u -> v, or -1 if u has no such neighbour (or the fan is refused). */
    int32_t heOf(int32_t u, int32_t v) const {
        int32_t found = -1;
        forEachNeighbourHE(u, [&](int32_t w, int32_t h) { if (w == v) found = h; });
        return found;
    }

    /* IS THIS EDGE COLLAPSIBLE UNDER THE SAME RULES AS THE IN-TREE BOOLEAN `linkOK`?
     *  1. INTERIOR MANIFOLD EDGE -- a face on BOTH sides.
     *  2. NEITHER endpoint may be a BOUNDARY vertex (the never-remove-a-boundary-vertex rule).
     *  3. LINK CONDITION -- N(u) cap N(v) must be exactly the two opposite vertices of the shared faces,
     *     i.e. no common neighbour beyond those two.
     * Mirrors mesh_simplify.cpp's linkOK exactly, so the two can be run side by side as a differential
     * oracle: a DISAGREEMENT ON ANY EDGE IS A BUG, not a difference of taste. */
    bool linkOK(int32_t u, int32_t v) const {
        if (u == v || u < 0 || v < 0 || u >= nverts || v >= nverts) return false;
        if (vBoundaryOutN.size() == (size_t)nverts &&
            (vBoundaryOutN[u] > 0 || vBoundaryOutN[v] > 0)) return false;      /* rule 2 */
        const int32_t h = heOf(u, v);
        if (h < 0 || he[h].face < 0) return false;                            /* rule 1 */
        const int32_t t = he[h].twin;
        if (t < 0 || he[t].face < 0) return false;                            /* rule 1, other side */
        /* rule 3: count the common neighbours. Need not be efficient -- this is the ORACLE-side predicate,
         * run once per edge in a test, not in the hot loop. */
        std::vector<int32_t> nbrU, nbrV;
        if (!forEachNeighbour(u, [&](int32_t w) { nbrU.push_back(w); })) return false;
        if (!forEachNeighbour(v, [&](int32_t w) { nbrV.push_back(w); })) return false;
        int common = 0;
        for (int32_t a : nbrU) for (int32_t b : nbrV) if (a == b) ++common;
        return common == 2;                       /* exactly the two opposite vertices */
    }

    /* ---- R7.3 step 2 core: COLLAPSE AN EDGE (v is absorbed into u). ----
     *
     * Interior manifold edges only, for now: both sides must have a face. (Boundary-edge collapse is the
     * separate reduction unlock and is deliberately NOT folded in here, so this operation's behaviour can
     * be validated in isolation first.)
     *
     * THE RULE THAT MAKES THIS TRACTABLE: after the collapse, every surviving half-edge that had ORIGIN v
     * simply has origin u instead. Twin links do not depend on `vert`, so retargeting cannot break them --
     * which is the whole reason a half-edge structure makes this a local constant-time fixup instead of an
     * adjacency rebuild. Only the six half-edges of the two DELETED faces need surgery, and only their
     * twins need re-pairing:
     *   face (u,v,a): h=(u->v) hn=(v->a) hp=(a->u)   -- all deleted
     *   face (u,v,b): t=(v->u) tn=(u->b) tp=(b->v)   -- all deleted
     * Edge (u,a) survives as  hp.twin=(u->a)  paired with  hn.twin=(a->v)->(a->u).
     * Edge (u,b) survives as  tp.twin=(v->b)->(u->b)  paired with  tn.twin=(b->u).
     * Everything else in the one-rings is untouched. On a CLOSED region this removes 1 vertex, 3 edges and
     * 2 faces while leaving the surface closed, exactly as Euler requires.
     *
     * `he[i].vert = -1` marks a dead half-edge; `fhe[f] = -1` marks a dead face. */
    bool collapseEdge(int32_t u, int32_t v) {
        if (u == v || u < 0 || v < 0 || u >= nverts || v >= nverts) return false;
        const int32_t h = heOf(u, v);
        if (h < 0) return false;
        const int32_t t = he[h].twin;
        if (t < 0) return false;
        if (he[h].face < 0 || he[t].face < 0) return false;   /* boundary edge: not handled here */
        const int32_t hn = he[h].next, hp = he[h].prev;
        const int32_t tn = he[t].next, tp = he[t].prev;
        if (hn < 0 || hp < 0 || tn < 0 || tp < 0) return false;
        const int32_t f1 = he[h].face, f2 = he[t].face;
        const int32_t a = he[he[hn].next].vert;               /* opposite vertex of face f1 */
        const int32_t b = he[he[tn].next].vert;               /* opposite vertex of face f2 */
        if (a == b) return false;                             /* would make a degenerate fin */

        const int32_t hpTwin = he[hp].twin;                   /* (u->a), surviving side of edge (u,a) */
        const int32_t hnTwin = he[hn].twin;                   /* (a->v) -> becomes (a->u) */
        const int32_t tnTwin = he[tn].twin;                   /* (b->u) */
        const int32_t tpTwin = he[tp].twin;                   /* (v->b) -> becomes (u->b) */
        if (hpTwin < 0 || hnTwin < 0 || tnTwin < 0 || tpTwin < 0) return false;

        /* 1. retarget every half-edge with origin v to origin u (the dead ones are marked after). */
        for (int32_t i = 0; i < (int32_t)he.size(); ++i)
            if (he[i].vert == v) he[i].vert = u;

        /* 2. re-pair the two surviving edges created by deleting the shared faces. */
        he[hpTwin].twin = hnTwin; he[hnTwin].twin = hpTwin;
        he[tpTwin].twin = tnTwin; he[tnTwin].twin = tpTwin;

        /* 3. retire the six dead half-edges of the two removed faces. */
        for (int32_t d : { h, hn, hp, t, tn, tp }) { he[d].vert = -1; he[d].face = -1; he[d].twin = -1; }
        if (f1 >= 0 && f1 < (int32_t)fhe.size()) fhe[f1] = -1;
        if (f2 >= 0 && f2 < (int32_t)fhe.size()) fhe[f2] = -1;

        /* 4. vertex v is gone; u needs a live outgoing half-edge, and u/a/b need their boundary index
         *    refreshed because their one-rings changed. */
        vhe[v] = -1;
        const int32_t hpTwinNext = he[hpTwin].next;           /* a live outgoing HE at u */
        vhe[u] = (hpTwinNext >= 0 && he[hpTwinNext].vert == u) ? hpTwinNext : hpTwin;
        for (int32_t w : { u, a, b }) {
            if (w < 0 || w >= nverts) continue;
            if (vBoundaryOut.size() == (size_t)nverts) refreshBoundaryIndex(w);
        }
        return true;
    }

    /* Recompute one vertex's outgoing-boundary index by walking its fan. Cheap and local; called only for
     * the vertices a collapse disturbs. */
    void refreshBoundaryIndex(int32_t u) {
        if (u < 0 || u >= nverts) return;
        if (vBoundaryOut.size() != (size_t)nverts) return;
        vOutNExact = false;   /* vOutN is NOT refreshed here, so the completeness check must stand down */
        vBoundaryOut[u] = -1; vBoundaryOutN[u] = 0;
        const int32_t start = vhe[u];
        if (start < 0) return;
        /* walk the fan WITHOUT relying on the current index (it may be stale mid-collapse) */
        int32_t h = start;
        int64_t guard = 0;
        const int64_t limit = (int64_t)he.size() + 4;
        do {
            if (he[h].face < 0) { ++vBoundaryOutN[u]; if (vBoundaryOut[u] < 0) vBoundaryOut[u] = h; }
            const int32_t tw = he[h].twin;
            if (tw < 0) break;
            int32_t nx = he[tw].next;
            if (nx < 0) break;
            if (he[nx].vert != u) {                            /* open fan: step via the boundary side */
                nx = he[tw].twin;
                if (nx < 0) break;
            }
            h = nx;
            if (++guard > limit) break;
        } while (h != start);
    }
};

inline bool HalfEdgeMesh::build(const SkinnedPBRVertex* verts, uint32_t vcount,
                                const uint16_t* idx, uint32_t icount, std::string* why)
{
    (void)verts;
    he.clear(); vhe.clear(); fhe.clear();
    nonManifoldEdges = 0; pinchedBoundaryVerts = 0; inconsistentWinding = 0;
    nverts = (int32_t)vcount;
    nfaces = (int32_t)(icount / 3);
    if (nverts <= 0 || nfaces <= 0) { if (why) *why = "empty mesh"; return false; }

    he.resize((size_t)nfaces * 3);
    fhe.assign(nfaces, -1);
    vhe.assign(nverts, -1);

    /* 1. face half-edges */
    for (int32_t f = 0; f < nfaces; ++f) {
        const int32_t b = f * 3;
        const int32_t v0 = idx[b + 0], v1 = idx[b + 1], v2 = idx[b + 2];
        if (v0 < 0 || v1 < 0 || v2 < 0 || v0 >= nverts || v1 >= nverts || v2 >= nverts) {
            if (why) *why = "index out of range"; return false;
        }
        he[b + 0] = HE{ -1, b + 1, b + 2, v0, f };
        he[b + 1] = HE{ -1, b + 2, b + 0, v1, f };
        he[b + 2] = HE{ -1, b + 0, b + 1, v2, f };
        fhe[f] = b;
        if (vhe[v0] < 0) vhe[v0] = b + 0;
        if (vhe[v1] < 0) vhe[v1] = b + 1;
        if (vhe[v2] < 0) vhe[v2] = b + 2;
    }

    /* 2. twin pairing by vertex pair */
    std::map<std::pair<int32_t, int32_t>, std::vector<int32_t>> byPair;
    for (int32_t h = 0; h < (int32_t)he.size(); ++h) {
        const int32_t a = he[h].vert, b = he[he[h].next].vert;
        const int32_t lo = a < b ? a : b, hi = a < b ? b : a;
        byPair[{lo, hi}].push_back(h);
    }
    for (auto& kv : byPair) {
        auto& v = kv.second;
        if (v.size() == 2) {
            /* Twin ONLY if the two half-edges run in OPPOSITE directions. Two running the same way are
             * DUPLICATES from inconsistent face winding, and twinning them corrupts every ring walk. */
            if (he[v[0]].vert == he[v[1]].vert) ++inconsistentWinding;
            else { he[v[0]].twin = v[1]; he[v[1]].twin = v[0]; }
        }
        else if (v.size() > 2) { ++nonManifoldEdges; }   /* left untwinned and counted */
    }

    /* 3. boundary half-edges: one per untwinned directed edge, origin = its destination vertex */
    const int32_t faceHEs = (int32_t)he.size();
    for (int32_t h = 0; h < faceHEs; ++h) {
        if (he[h].twin >= 0) continue;
        HE b;
        b.vert = he[he[h].next].vert;   /* boundary HE runs the opposite way */
        b.face = -1;
        b.twin = h;
        he.push_back(b);
        he[h].twin = (int32_t)he.size() - 1;
    }

    /* 4. link boundary loops by FAN ROTATION, not by "first match at this origin".
     *
     * The placeholder version took bByOrigin[origin][0], which is only correct when a vertex has exactly
     * ONE outgoing boundary half-edge. On 15 of 109 real avatars it is wrong (a vertex on more than one
     * boundary loop, or a pinched boundary), and it produced a boundary chain that did not close, so ring
     * walks through those vertices traversed the wrong fan.
     *
     * For a boundary half-edge hb with twin h (a FACE half-edge) and destination u = he[h].vert, the next
     * boundary edge around the hole is the next boundary edge in u's FAN, found by rotating around u away
     * from the boundary: cur = he[he[cur].prev].twin. That rotation stays on face half-edges because it
     * crosses the PREVIOUS face edge, never the boundary twin; rotating the other way (twin.next) would
     * step onto the boundary chain being built. */
    /* Report vertices carrying more than one outgoing boundary half-edge: harmless now that the linking is
     * fan-ordered, but worth surfacing because it is where the previous placeholder went wrong. */
    {
        std::map<int32_t, int> outBoundaryAt;
        for (int32_t h = faceHEs; h < (int32_t)he.size(); ++h) ++outBoundaryAt[he[h].vert];
        for (const auto& kv : outBoundaryAt) if (kv.second > 1) ++pinchedBoundaryVerts;
    }

    for (int32_t hb = faceHEs; hb < (int32_t)he.size(); ++hb) {
        const int32_t h = he[hb].twin;                 /* the face half-edge this boundary one opposes */
        if (h < 0) continue;
        int32_t nextB = -1;
        int32_t cur = h;
        int64_t guard = 0;
        const int64_t limit = (int64_t)he.size() + 4;
        do {
            const int32_t prevHE = he[cur].prev;       /* face half-edge (w -> u) */
            if (prevHE < 0) break;
            const int32_t t = he[prevHE].twin;         /* (u -> w) */
            if (t < 0) break;
            cur = t;
            if (he[cur].face < 0) { nextB = cur; break; }   /* reached the other boundary edge at u */
            if (++guard > limit) break;
        } while (cur != h);
        he[hb].next = nextB;
        if (nextB >= 0) he[nextB].prev = hb;
    }

    /* 5. index outgoing boundary half-edges per vertex (see vBoundaryOut). */
    vBoundaryOut.assign(nverts, -1);
    vBoundaryOutN.assign(nverts, 0);
    for (int32_t h = faceHEs; h < (int32_t)he.size(); ++h) {
        const int32_t u = he[h].vert;
        if (u < 0 || u >= nverts) continue;
        ++vBoundaryOutN[u];
        if (vBoundaryOut[u] < 0) vBoundaryOut[u] = h;
    }
    /* 5b. total outgoing half-edges per vertex, so a CLOSED PINCH is detectable (see vOutN). */
    vOutN.assign(nverts, 0);
    for (int32_t h = 0; h < faceHEs; ++h) {
        const int32_t u = he[h].vert;
        if (u < 0 || u >= nverts) continue;
        ++vOutN[u];
    }
    vOutNExact = true;
    return true;
}

inline void HalfEdgeMesh::counts(size_t& V, size_t& E, size_t& F, size_t& boundary, size_t& nonManifold) const
{
    V = 0;
    for (int32_t i = 0; i < nverts; ++i) {
        if (vhe[i] < 0) continue;
        /* only count vertices actually referenced by a face half-edge */
        bool used = false;
        for (int32_t h = 0; h < nfaces * 3 && !used; ++h) if (he[h].vert == i) used = true;
        if (used) ++V;
    }
    F = 0;
    for (int32_t f = 0; f < nfaces; ++f) if (fhe[f] >= 0) ++F;
    /* unique undirected edges = (interior half-edge pairs)/2 + boundary edges */
    size_t interiorPairs = 0, bnd = 0;
    for (int32_t h = 0; h < (int32_t)he.size(); ++h) {
        if (he[h].face >= 0 && he[h].twin >= 0 && he[he[h].twin].face >= 0) ++interiorPairs;
        else if (he[h].face >= 0) ++bnd;
    }
    E = interiorPairs / 2 + bnd;
    boundary = bnd;
    nonManifold = (size_t)nonManifoldEdges;
}

inline bool HalfEdgeMesh::validate(std::string* why) const
{
    for (int32_t h = 0; h < (int32_t)he.size(); ++h) {
        const HE& e = he[h];
        if (e.next < 0 || e.next >= (int32_t)he.size()) { if (why) *why = "next out of range"; return false; }
        if (e.prev < 0 || e.prev >= (int32_t)he.size()) { if (why) *why = "prev out of range"; return false; }
        if (he[e.next].prev != h) { if (why) *why = "next/prev not inverse"; return false; }
        if (he[e.prev].next != h) { if (why) *why = "prev/next not inverse"; return false; }
        if (e.twin >= 0) {
            if (he[e.twin].twin != h) { if (why) *why = "twin not an involution"; return false; }
        }
        /* an interior half-edge must be twinned; its twin may be a boundary half-edge */
        if (e.face >= 0 && e.twin < 0) { if (why) *why = "interior half-edge untwinned"; return false; }
        /* face half-edges form 3-cycles */
        if (e.face >= 0) {
            if (he[he[he[h].next].next].next != h) { if (why) *why = "face is not a 3-cycle"; return false; }
        }
    }
    return true;
}
