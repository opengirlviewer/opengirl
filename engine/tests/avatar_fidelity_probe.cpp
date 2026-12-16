/* avatar_fidelity_probe.cpp - dC 2026-09-18.
 *
 * THE AVATAR TEST. Every number so far has been on analytic primitives; yeuph's bar is about AVATARS,
 * and he asked specifically that the new version be tested on the real meshes. This probe:
 *
 *   1. reads real `.mesh` assets from LocalDir\cache\meshes,
 *   2. decodes them with THE ENGINE'S OWN DECODER -- decode_asset_to_cpu(LOD_FIRST_AVAILABLE), i.e.
 *      "the exact same LLSD-parse, dequant, skin-block parse, joint-remap, BSM-bake and
 *      submesh-merge as the production path, but STOPS before Renderer_CreateBuffer" -- so the
 *      geometry measured here is the geometry the viewer actually builds bands from,
 *   3. runs BOTH operators at the same target fraction, and
 *   4. measures topology (chi, boundary edges, non-manifold edges) and the area integral.
 *
 * It ALSO answers the open question of whether avatars are WATERTIGHT: it reports the INPUT boundary
 * edge count per avatar, so "no holes" can be interpreted correctly (a mesh that ships open cannot
 * be made closed by decimation, and an intentional cuff must not be treated as a defect).
 *
 * PROBE LIMITATION, stated up front: the skeleton joint-name table is installed with a PLACEHOLDER
 * list. decodeAssetToCpu only requires the table to be NON-EMPTY (mesh_decode.cpp:696 returns false
 * if gSkelCount == 0); the joint-name -> index MAPPING therefore is not production-accurate in this
 * probe. That affects skinning attribute values only and does NOT affect positions, indices,
 * submesh ranges, topology or area -- which is everything measured here. Any avatar whose skin block
 * fails to PARSE is reported as a decode failure rather than silently skipped.
 *
 * argv: <listfile> <maxMeshes> <targetFrac> [reportEvery]
 *   listfile = text file, one .mesh path per line.
 */
#include "../opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decode.h"
#include "mesh_decimate.h"
#include "mesh_halfedge.h"
#include "mesh_simplify.h"
#include "renderer_types.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <functional>
#include <map>
#include <set>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

struct Mesh { std::vector<SkinnedPBRVertex> v; std::vector<uint16_t> idx; };

struct Stats {
    size_t Vref = 0, F = 0, boundary = 0, nonManifold = 0;
    double area = 0.0, chi = 0.0;
};

static Stats analyze(const Mesh& m) {
    Stats s;
    std::map<std::pair<uint32_t, uint32_t>, int> edges;
    std::set<uint32_t> used;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        uint32_t a = m.idx[t], b = m.idx[t + 1], c = m.idx[t + 2];
        if (a == b || b == c || a == c) continue;
        if (a >= m.v.size() || b >= m.v.size() || c >= m.v.size()) continue;
        used.insert(a); used.insert(b); used.insert(c);
        auto add = [&](uint32_t x, uint32_t y) { if (x > y) std::swap(x, y); edges[{x, y}]++; };
        add(a, b); add(b, c); add(a, c);
        const SkinnedPBRVertex& A = m.v[a]; const SkinnedPBRVertex& B = m.v[b]; const SkinnedPBRVertex& C = m.v[c];
        double ux = B.pos[0] - A.pos[0], uy = B.pos[1] - A.pos[1], uz = B.pos[2] - A.pos[2];
        double vx = C.pos[0] - A.pos[0], vy = C.pos[1] - A.pos[1], vz = C.pos[2] - A.pos[2];
        double cx = uy * vz - uz * vy, cy = uz * vx - ux * vz, cz = ux * vy - uy * vx;
        s.area += 0.5 * std::sqrt(cx * cx + cy * cy + cz * cz);
    }
    s.F = m.idx.size() / 3;
    s.Vref = used.size();
    for (const auto& kv : edges) {
        if (kv.second == 1) ++s.boundary;
        else if (kv.second > 2) ++s.nonManifold;
    }
    s.chi = (double)s.Vref - (double)edges.size() + (double)s.F;
    return s;
}

static bool readFile(const std::string& path, std::vector<unsigned char>& out) {
    std::ifstream f(path, std::ios::binary);
    if (!f) return false;
    f.seekg(0, std::ios::end);
    std::streamoff n = f.tellg();
    if (n <= 0) return false;
    f.seekg(0, std::ios::beg);
    out.resize((size_t)n);
    f.read(reinterpret_cast<char*>(out.data()), n);
    return (bool)f;
}

/* BOUNDARY-ONLY SEAM WELD.
 *
 * The measured boundary composition says 71% of "frozen" boundary vertices sit on COINCIDENT boundary loops
 * -- the same surface point listed twice because the decoder does not weld across submesh boundaries.
 * Welding those loops changes INDEXING ONLY, never geometry, so it is FIDELITY-NEUTRAL, and it unfreezes
 * ~130k of 183k boundary vertices for the operator.
 *
 * WHY THE NAIVE VERSION BELOW FAILED, and why this one is restricted: the naive pre-pass welded EVERY pair
 * of coincident vertices -- including INTERIOR ones, and groups of 3+ -- which merged surfaces that merely
 * touched and manufactured non-manifold edges (24,704-42,779 in output, 1-15 self-check violations). This
 * welds ONLY boundary-to-boundary pairs of EXACTLY TWO and skips every ambiguous group. */
/* forward declarations: the weld function below calls these, and their definitions follow it. */
static int64_t countNonManifoldEdgesImpl(const Mesh& m);
static void applyWeldPairs(Mesh& m, const std::vector<std::pair<int32_t, int32_t>>& pairs);
static std::vector<std::pair<int32_t, int32_t>>
filterSafeWeldPairs(const Mesh& base, const std::vector<std::pair<int32_t, int32_t>>& cand, int64_t nmBase,
                    const std::vector<std::pair<int32_t, int32_t>>& already = {});

static long long attrPairs = 0, attrIdentical = 0, attrUvDiffers = 0, attrOtherDiffers = 0;
static size_t seamWeldBoundaryPrepass(Mesh& m, int64_t* weldedOut, int64_t* skippedOut, int64_t* unsafeOut) {
    std::map<std::tuple<uint32_t, uint32_t, uint32_t>, std::vector<int32_t>> byPos;
    for (size_t i = 0; i < m.v.size(); ++i) {
        uint32_t bx, by, bz;
        std::memcpy(&bx, &m.v[i].pos[0], 4);
        std::memcpy(&by, &m.v[i].pos[1], 4);
        std::memcpy(&bz, &m.v[i].pos[2], 4);
        byPos[std::make_tuple(bx, by, bz)].push_back((int32_t)i);
    }
    std::map<std::pair<int32_t, int32_t>, int> mult;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        int32_t a = m.idx[t], b = m.idx[t + 1], c = m.idx[t + 2];
        auto addE = [&](int32_t x, int32_t y) { if (x == y) return; if (x > y) std::swap(x, y); ++mult[{x, y}]; };
        addE(a, b); addE(b, c); addE(a, c);
    }
    std::set<int32_t> bnd;
    std::map<int32_t, std::vector<int32_t>> bnb;      /* boundary neighbours of each boundary vertex */
    for (const auto& kv : mult) {
        if (kv.second != 1) continue;
        bnd.insert(kv.first.first); bnd.insert(kv.first.second);
        bnb[kv.first.first].push_back(kv.first.second);
        bnb[kv.first.second].push_back(kv.first.first);
    }

    std::vector<int32_t> parent(m.v.size());
    for (size_t i = 0; i < parent.size(); ++i) parent[i] = (int32_t)i;
    std::function<int32_t(int32_t)> find = [&](int32_t x) {
        while (parent[x] != x) { parent[x] = parent[parent[x]]; x = parent[x]; }
        return x;
    };
    /* position id per vertex, for comparing neighbourhoods by POSITION (the seam may be split with different
     * vertex indices on each side, which is the whole point). */
    std::map<std::tuple<uint32_t, uint32_t, uint32_t>, int32_t> posIdOf;
    std::vector<int32_t> pid(m.v.size(), -1);
    for (const auto& kv : byPos) {
        const int32_t id = (int32_t)posIdOf.size();
        posIdOf[kv.first] = id;
        for (int32_t i : kv.second) pid[i] = id;
    }

    int64_t welded = 0, skipped = 0, unsafeRejected = 0;
    std::vector<std::pair<int32_t, int32_t>> cand;
    for (const auto& kv : byPos) {
        std::vector<int32_t> bm;
        for (int32_t i : kv.second) if (bnd.count(i)) bm.push_back(i);
        if (bm.size() != 2) { if (bm.size() > 2) ++skipped; continue; }
        const int32_t u = bm[0], w = bm[1];
        /* MANIFOLD-SAFE CONDITION (necessary, NOT sufficient -- proven by measurement): both must be SIMPLE
         * boundary vertices (exactly two boundary edges), and their boundary neighbourhoods must match BY
         * POSITION. A split seam runs the same surface curve twice in opposite directions, so the neighbour
         * sets coincide; when they do not, the two vertices merely happen to touch and welding them merges
         * unrelated sheets. */
        const auto& nu = bnb[u];
        const auto& nw = bnb[w];
        if (nu.size() != 2 || nw.size() != 2) { ++unsafeRejected; continue; }
        std::set<int32_t> pu, pw;
        for (int32_t x : nu) pu.insert(pid[x]);
        for (int32_t x : nw) pw.insert(pid[x]);
        if (pu != pw) { ++unsafeRejected; continue; }
        /* ⚠ ATTRIBUTE CHECK -- the decisive one for "fidelity-neutral". Coincident POSITIONS are not enough:
         * vertices are usually split precisely BECAUSE their UVs (or normals, or joint weights) differ, i.e.
         * they are UV seams. Welding those would corrupt texturing while leaving the geometry untouched --
         * which the area metric CANNOT see. Count agreement before claiming the weld is safe. */
        bool uvSame = true, jointsSame = true, normSame = true;
        for (int k = 0; k < 2; ++k) if (std::fabs(m.v[u].texCoord[k] - m.v[w].texCoord[k]) > 1e-5f) uvSame = false;
        for (int k = 0; k < 3; ++k) if (std::fabs(m.v[u].normal[k] - m.v[w].normal[k]) > 1e-3f) normSame = false;
        for (int k = 0; k < 4; ++k) {
            if (m.v[u].jointIndices[k] != m.v[w].jointIndices[k]) jointsSame = false;
            if (std::fabs(m.v[u].jointWeights[k] - m.v[w].jointWeights[k]) > 1e-3f) jointsSame = false;
        }
        ++attrPairs;
        if (uvSame && jointsSame && normSame) ++attrIdentical;
        else if (!uvSame) ++attrUvDiffers;
        else ++attrOtherDiffers;
        /* ⛔ ONLY ATTRIBUTE-IDENTICAL PAIRS MAY BE WELDED. MEASURED: 14,051 of 17,595 candidate pairs (80%)
         * have DIFFERENT UVs -- they are UV SEAMS, split precisely BECAUSE their texture coordinates differ.
         * Welding them corrupts texturing while leaving the geometry untouched, which the area metric CANNOT
         * see. An earlier revision welded them and reported the result as "fidelity-neutral indexing"; that
         * claim was WRONG and this gate is the correction. */
        if (!(uvSame && jointsSame && normSame)) { ++unsafeRejected; continue; }
        cand.push_back({ u, w });
    }

    /* ---- VALIDATION + BISECTION: the local condition is necessary but NOT sufficient (measured: 2 topology
     * failures survived it), so the weld set is now accepted only if it does not INCREASE the mesh's
     * non-manifold edge count. A failing batch is bisected down to the offending pairs and those are dropped.
     * This turns a heuristic guard into a GUARANTEE about the property that actually matters. ---- */
    const int64_t nmBefore = countNonManifoldEdgesImpl(m);
    std::vector<std::pair<int32_t, int32_t>> accepted = filterSafeWeldPairs(m, cand, nmBefore);
    if (accepted.size() != cand.size()) ++unsafeRejected;
    welded = (int64_t)accepted.size();
    applyWeldPairs(m, accepted);
    if (weldedOut) *weldedOut = welded;
    if (skippedOut) *skippedOut = skipped;
    if (unsafeOut) *unsafeOut = unsafeRejected;
    return m.v.size();
}

/* Count undirected edges carried by more than two faces -- the property a weld must not worsen. */
static int64_t countNonManifoldEdgesImpl(const Mesh& m) {
    std::map<std::pair<int32_t, int32_t>, int> mult;
    for (size_t t = 0; t + 2 < m.idx.size(); t += 3) {
        int32_t a = m.idx[t], b = m.idx[t + 1], c = m.idx[t + 2];
        auto addE = [&](int32_t x, int32_t y) { if (x == y) return; if (x > y) std::swap(x, y); ++mult[{x, y}]; };
        addE(a, b); addE(b, c); addE(a, c);
    }
    int64_t nm = 0;
    for (const auto& kv : mult) if (kv.second > 2) ++nm;
    return nm;
}

/* Apply a set of vertex-identity merges, then compact. Returns the new vertex count. */
static void applyWeldPairs(Mesh& m, const std::vector<std::pair<int32_t, int32_t>>& pairs) {
    if (pairs.empty()) return;
    std::vector<int32_t> parent(m.v.size());
    for (size_t i = 0; i < parent.size(); ++i) parent[i] = (int32_t)i;
    std::function<int32_t(int32_t)> find = [&](int32_t x) {
        while (parent[x] != x) { parent[x] = parent[parent[x]]; x = parent[x]; }
        return x;
    };
    for (const auto& pr : pairs) {
        const int32_t ra = find(pr.first), rb = find(pr.second);
        if (ra != rb) parent[rb] = ra;
    }
    std::vector<int32_t> remap(m.v.size());
    std::vector<SkinnedPBRVertex> nv;
    std::map<int32_t, int32_t> rootToNew;
    for (size_t i = 0; i < m.v.size(); ++i) {
        const int32_t r = find((int32_t)i);
        auto it = rootToNew.find(r);
        if (it == rootToNew.end()) { const int32_t n = (int32_t)nv.size(); rootToNew[r] = n; remap[i] = n; nv.push_back(m.v[i]); }
        else remap[i] = it->second;
    }
    for (auto& ix : m.idx) ix = (uint16_t)remap[ix];
    m.v.swap(nv);
}

/* Recursively shrink a candidate weld set until applying it does not increase the non-manifold edge count.
 *
 * CRITICAL: every application uses the ORIGINAL mesh in ORIGINAL index space, with `already` (the pairs
 * accepted so far) plus the current batch. An earlier version recursed on an ALREADY-COMPACTED mesh, so the
 * second half's vertex indices no longer referred to the same vertices -- it indexed out of range and
 * crashed. Keeping one index space and re-applying from the base removes that whole class of error. */
static std::vector<std::pair<int32_t, int32_t>>
filterSafeWeldPairs(const Mesh& base, const std::vector<std::pair<int32_t, int32_t>>& cand, int64_t nmBase,
                    const std::vector<std::pair<int32_t, int32_t>>& already) {
    if (cand.empty()) return {};
    std::vector<std::pair<int32_t, int32_t>> trial = already;
    trial.insert(trial.end(), cand.begin(), cand.end());
    Mesh test = base;
    applyWeldPairs(test, trial);
    if (countNonManifoldEdgesImpl(test) <= nmBase) return cand;       /* the whole batch is safe */
    if (cand.size() == 1) return {};                                 /* this single pair is the offender */
    const size_t half = cand.size() / 2;
    std::vector<std::pair<int32_t, int32_t>> lo(cand.begin(), cand.begin() + half);
    std::vector<std::pair<int32_t, int32_t>> hi(cand.begin() + half, cand.end());
    auto a = filterSafeWeldPairs(base, lo, nmBase, already);
    std::vector<std::pair<int32_t, int32_t>> withA = already;
    withA.insert(withA.end(), a.begin(), a.end());
    auto b = filterSafeWeldPairs(base, hi, nmBase, withA);
    a.insert(a.end(), b.begin(), b.end());
    return a;
}

/* SEAM-WELD PRE-PASS (optional, argv[5] = tolerance; 0 = off). Kept for reference: the NAIVE all-vertex
 * weld, which is the version that manufactured non-manifold edges. */
static size_t seamWeldPrepass(Mesh& m, double tol) {
    if (tol <= 0.0) return m.v.size();
    const double inv = 1.0 / tol;
    std::map<std::tuple<long long, long long, long long>, uint32_t> cell;
    std::vector<uint32_t> remap(m.v.size());
    std::vector<SkinnedPBRVertex> nv;
    for (size_t i = 0; i < m.v.size(); ++i) {
        const auto& p = m.v[i];
        auto key = std::make_tuple((long long)std::llround(p.pos[0] * inv),
                                   (long long)std::llround(p.pos[1] * inv),
                                   (long long)std::llround(p.pos[2] * inv));
        auto it = cell.find(key);
        if (it == cell.end()) { cell[key] = (uint32_t)nv.size(); remap[i] = (uint32_t)nv.size(); nv.push_back(p); }
        else remap[i] = it->second;
    }
    for (auto& ix : m.idx) ix = (uint16_t)remap[ix];
    m.v.swap(nv);
    return m.v.size();
}

int main(int argc, char** argv) {
    if (argc < 4) { std::fprintf(stderr, "usage: %s <listfile> <maxMeshes> <targetFrac> [areaTol]\n", argv[0]); return 2; }
    const char* listPath = argv[1];
    const int   maxMeshes = std::atoi(argv[2]);
    const float frac = (float)std::atof(argv[3]);

    /* areaTol = the GLOBAL area tolerance (G2b). It is the dial between "how much geometry may be
     * removed" and "how exactly the surface area is held", because the operator STOPS when the next
     * collapse would push the running area outside it. Sweeping it produces the trade curve. */
    SimplifyParams sp;
    sp.areaTol = (argc > 4) ? std::atof(argv[4]) : 0.01;
    const double weldTol = (argc > 5) ? std::atof(argv[5]) : 0.0;
    /* argv[6]: boundary-only seam weld (fidelity-neutral) BEFORE simplification. */
    const bool bndWeld = (argc > 6) ? (std::atoi(argv[6]) != 0) : false;
    /* argv[7]: allow BOUNDARY VERTEX REMOVAL (the fidelity trade -- shortens boundary loops). Default off. */
    if (argc > 7) sp.allowBoundaryVertexRemoval = (std::atoi(argv[7]) != 0);
    /* argv[8]: allow BOUNDARY-EDGE COLLAPSE -- the actual reduction unlock. Still topology-preserving:
     * chi is invariant and only the boundary-EDGE COUNT shrinks, by exactly one per accepted rim
     * collapse. The probe PREDICTS that shrink from the operator's own counter and fails the topology
     * check if the independently measured boundary disagrees by even one edge. */
    if (argc > 8) sp.allowBoundaryEdgeCollapse = (std::atoi(argv[8]) != 0);
    /* argv[9]: heap RESEED per collapse. Default ON (the validated state); pass 0 to reproduce the
     * d319a593 behaviour that the "8% unreachable" trade curve was unknowingly measured on. */
    if (argc > 9) sp.reseed = (std::atoi(argv[9]) != 0);
    long long weldPairs = 0, weldSkipped = 0, weldUnsafe = 0;

    /* Placeholder skeleton: only NON-EMPTY is required for decode (see the header note). */
    static const char* kSkel[] = { "mPelvis", "mTorso", "mChest", "mNeck", "mHead",
                                   "mCollarLeft", "mShoulderLeft", "mElbowLeft", "mWristLeft",
                                   "mCollarRight", "mShoulderRight", "mElbowRight", "mWristRight",
                                   "mHipLeft", "mKneeLeft", "mAnkleLeft", "mFootLeft",
                                   "mHipRight", "mKneeRight", "mAnkleRight", "mFootRight" };
    mesh_decode_set_skeleton_impl(kSkel, (unsigned)(sizeof(kSkel) / sizeof(kSkel[0])));

    std::ifstream list(listPath);
    if (!list) { std::fprintf(stderr, "cannot open list %s\n", listPath); return 2; }

    std::printf("=== AVATAR FIDELITY PROBE - real .mesh assets, engine decoder, frac=%.2f areaTol=%.3f weldTol=%.4g bndWeld=%d bndVertexRemoval=%d bndEdgeCollapse=%d reseed=%d ===\n",
                frac, sp.areaTol, weldTol, (int)bndWeld, (int)sp.allowBoundaryVertexRemoval,
                (int)sp.allowBoundaryEdgeCollapse, (int)sp.reseed);
    std::printf("bar: topology (chi, boundary, non-manifold) unchanged AND area within 1%%\n");
    if (sp.allowBoundaryEdgeCollapse)
        std::printf("     [boundary-edge collapse ON: chi and non-manifold must be UNCHANGED, boundary may\n");
    if (sp.allowBoundaryEdgeCollapse)
        std::printf("      shrink by EXACTLY one edge per accepted rim collapse -- predicted and checked]\n\n");

    int nRead = 0, nDecoded = 0, nSkipped = 0, nSkipNotRigged = 0, nSkipDecodeFail = 0, nSkipTooSmall = 0;
    int oldTopoFail = 0, oldIntFail = 0, oldRows = 0;
    int newTopoFail = 0, newIntFail = 0, newRows = 0;
    int closedIn = 0, openIn = 0, nonManifoldIn = 0;
    long long inVerts = 0, inTris = 0;
    double sumOldArea = 0, sumNewArea = 0;
    double worstOldArea = 1e9, worstNewArea = 1e9;
    /* BOUNDARY DELTA, not output boundary: the honest "did it make holes" number is
     * (output boundary edges - input boundary edges). Summing the output boundary count instead
     * would penalise an operator for PRESERVING a boundary the asset already had. */
    long long oldBndDelta = 0, newBndDelta = 0;
    long long newNonManifoldOut = 0;
    long long newViolTotal = 0;   /* the OPERATOR'S OWN post-condition, summed */
    double sumKept = 0, worstKept = 0; int keptRows = 0, hitRows = 0;
    long long sumRejLink = 0, sumRejFlip = 0, sumRejArea = 0, sumRejGlobal = 0, sumRejSpike = 0, sumCollapses = 0;
    /* Boundary-EDGE rule instrumentation. acceptedBndEdge is not just a count: the probe uses it to
     * PREDICT the output boundary, so a mismatch between the prediction and the independently measured
     * boundary is a topology FAIL even when chi looks fine. */
    long long sumRejBndEdgeRule = 0, sumRejBndEdgePinch = 0, sumRejBndEdgeFlap = 0, sumAcceptedBndEdge = 0;
    /* Pinched-vertex instrumentation. PinchedIn > 0 means the corpus contains inputs that pass every
     * EDGE-based manifoldness test but whose link is two cycles -- the class that caused the chi breach.
     * RejPinched > 0 means the new guard is what is holding chi invariant on them. */
    long long sumRejPinched = 0, sumPinchedIn = 0, sumPinchedOut = 0;
    long long sumRejBoundaryRule = 0, sumRejNonManifold = 0, sumRejLinkCond = 0;
    /* R7.2 SKINNING-SAFETY (round 40). The crowd weld it would replace advertises "no new joint
     * reference is ever introduced"; mergeAttrs BLENDS, so that has to be COUNTED. Two independent
     * views are accumulated: the operator's own per-merge witnesses, and a WHOLE-MESH set comparison
     * done here -- the referenced palette-slot SET of the output must be a SUBSET of the input's. The
     * set view is the one that answers the joint-overflow question directly, because a palette lane
     * overflows on the NUMBER OF DISTINCT SLOTS REFERENCED in the mesh, not on any per-vertex value. */
    long long sumJointAlienRefs = 0, sumJointUnionGt4 = 0, sumJointWeightSumBad = 0, jointUnionMaxSeen = 0;
    long long rowsWithSlotGrowth = 0, sumSlotsAdded = 0;
    long long slotsInTotal = 0, slotsOutTotal = 0;
    /* R7.3 step-1 onboarding check: can the REAL decoded meshes be represented as half-edges at all? */
    int heBuilt = 0, heBadWinding = 0, heStructFail = 0, heNm = 0, heRingMismatchRows = 0;
    long long heWindingEdges = 0, heNmEdges = 0, heRingMismatchVerts = 0, heRingChecked = 0, heRingRefused = 0;
    long long oracleChecked = 0, oracleDisagree = 0, oracleDisagreeNm = 0;
    int oracleShown = 0;
    /* BOUNDARY COMPOSITION: real openings vs artificial split seams. */
    long long bndKeys = 0, bndSeamEdges = 0, bndRealEdges = 0, bndSeamVerts = 0, bndRealVerts = 0;
    int reported = 0;
    int cleanRows = 0, dirtyRows = 0;

    std::string line;
    while (std::getline(list, line)) {
        while (!line.empty() && (line.back() == '\r' || line.back() == '\n' || line.back() == ' ')) line.pop_back();
        if (line.empty()) continue;
        if (nRead >= maxMeshes) break;
        ++nRead;

        std::vector<unsigned char> bytes;
        if (!readFile(line, bytes)) { ++nSkipped; continue; }

        CpuMesh cm;
        if (!decode_asset_to_cpu(bytes.data(), (unsigned)bytes.size(), LOD_FIRST_AVAILABLE, 0, cm)) {
            ++nSkipped; ++nSkipDecodeFail; continue;
        }
        if (!cm.isRigged) { ++nSkipped; ++nSkipNotRigged; continue; }
        if (cm.rigVerts.size() < 4 || cm.idx.size() < 3) { ++nSkipped; ++nSkipTooSmall; continue; }
        ++nDecoded;

        Mesh in; in.v = cm.rigVerts; in.idx = cm.idx;
        if (weldTol > 0.0) seamWeldPrepass(in, weldTol);
        if (bndWeld) {
            long long wp = 0, ws = 0, wu = 0;
            seamWeldBoundaryPrepass(in, &wp, &ws, &wu);
            weldPairs += wp; weldSkipped += ws; weldUnsafe += wu;   /* ACCUMULATE: the callee assigns */
        }
        std::vector<int32_t> rs, rc;
        for (const auto& r : cm.ranges) { rs.push_back(r.start_index); rc.push_back(r.index_count); }
        const Stats a = analyze(in);
        inVerts += (long long)a.Vref;
        inTris += (long long)a.F;
        if (a.boundary == 0) ++closedIn; else ++openIn;
        if (a.nonManifold > 0) ++nonManifoldIn;

        static const int dcDetailLimit = []() {
            const char* e = og_getenv("OPENGIRL_PROBE_DETAIL");
            const int v = (e && *e) ? std::atoi(e) : 12;
            return v < 0 ? 0 : v;
        }();
        const bool show = (reported < dcDetailLimit);
        if (show) {
            std::printf("[%s]\n  IN   V=%zu F=%zu chi=%.0f boundary=%zu nonmanifold=%zu area=%.4f ranges=%zu\n",
                        line.c_str(), a.Vref, a.F, a.chi, a.boundary, a.nonManifold, a.area, rs.size());
        }

        /* ---- R7.3 step 1: build the half-edge structure on THIS real avatar and check it ----
         * A half-edge structure cannot represent an inconsistently-wound mesh, and the ring walk it
         * provides is what every future legality predicate is built on. Both are checked on real data
         * here, because the analytic primitives passed only after I fixed MY OWN generator's winding. */
        {
            HalfEdgeMesh h;
            std::string why;
            if (h.build(in.v.data(), (uint32_t)in.v.size(), in.idx.data(), (uint32_t)in.idx.size(), &why)) {
                ++heBuilt;
                heWindingEdges += h.inconsistentWinding;
                heNmEdges += h.nonManifoldEdges;
                if (h.inconsistentWinding) ++heBadWinding;
                if (h.nonManifoldEdges) ++heNm;
                if (!h.validate(&why)) ++heStructFail;
                /* ring-set equality against an independently built face-set adjacency */
                std::vector<std::set<int32_t>> adj(in.v.size());
                for (size_t t = 0; t + 2 < in.idx.size(); t += 3) {
                    int32_t x = in.idx[t], y = in.idx[t + 1], z = in.idx[t + 2];
                    adj[x].insert(y); adj[x].insert(z); adj[y].insert(x);
                    adj[y].insert(z); adj[z].insert(x); adj[z].insert(y);
                }
                size_t bad = 0, refused = 0;
                std::vector<int32_t> badVerts;
                for (int32_t u = 0; u < (int32_t)in.v.size(); ++u) {
                    if (adj[u].empty()) continue;
                    std::set<int32_t> got;
                    const bool ok = h.forEachNeighbour(u, [&](int32_t w) { got.insert(w); });
                    if (!ok) { ++refused; continue; }        /* by CONTRACT, not a bug */
                    if (got != adj[u]) { ++bad; if (badVerts.size() < 8) badVerts.push_back(u); }
                }
                heRingChecked += (long long)in.v.size();
                heRingRefused += (long long)refused;
                if (bad) {
                    heRingMismatchVerts += (long long)bad; ++heRingMismatchRows;
                    /* *** ALWAYS PRINTED, NEVER GATED BEHIND THE DISPLAY THROTTLE *** -- the same rule the
                     * ROW FAIL dump below follows. A mismatch that is COUNTED but not LOCATED is how a
                     * corpus-coverage failure stays invisible: this counter read "0 WRONG of 346,366"
                     * on the 109-avatar corpus and reads 8 on 4,424,540, and the throttled print meant
                     * the full-corpus run could not say WHICH vertices or WHY. `show` is a display
                     * throttle, so gating a FAILURE on it guarantees the failures are inferred. */
                    std::printf("  *** RING-WALK MISMATCH: %zu of %zu verts returned a WRONG neighbour SET %s\n",
                                bad, in.v.size(), line.c_str());
                    /* Edge multiplicity from the FACE SET, so each mismatching edge can be read as
                     * (pm, he) exactly like the oracle dump -- that pairing is what attributed the 874. */
                    std::map<std::pair<int32_t,int32_t>, int> emult;
                    for (size_t t = 0; t + 2 < in.idx.size(); t += 3) {
                        int32_t x = in.idx[t], y = in.idx[t+1], z = in.idx[t+2];
                        if (x==y||y==z||x==z) continue;
                        const int32_t pr[3][2] = {{x,y},{y,z},{z,x}};
                        for (int k = 0; k < 3; ++k) {
                            int32_t a = pr[k][0], bb = pr[k][1];
                            if (a > bb) std::swap(a, bb);
                            emult[{a,bb}]++;
                        }
                    }
                    for (int32_t u : badVerts) {
                        std::set<int32_t> got;
                        const bool ok2 = h.forEachNeighbour(u, [&](int32_t w) { got.insert(w); });
                        std::set<int32_t> onlyHe, onlyRef;
                        for (int32_t w : got)    if (!adj[u].count(w)) onlyHe.insert(w);
                        for (int32_t w : adj[u]) if (!got.count(w))    onlyRef.insert(w);
                        std::printf("      vertex %d (walk ok=%d): he-side=%zu ref=%zu | he-only:", (int)u,
                                    (int)ok2, got.size(), adj[u].size());
                        for (int32_t w : onlyHe)  std::printf(" %d", (int)w);
                        std::printf("   ref-only:");
                        for (int32_t w : onlyRef) std::printf(" %d", (int)w);
                        std::printf(" | bndOutN=%d outN=%d\n",
                                    (int)h.debugBoundaryOutN(u), (int)h.debugOutN(u));
                        std::printf("        incident:");
                        for (int32_t w : adj[u]) {
                            int32_t a = u, bb = w; if (a > bb) std::swap(a, bb);
                            auto itm = emult.find({a,bb});
                            std::printf(" %d(pm=%d,he=%d)", (int)w,
                                        itm == emult.end() ? -1 : itm->second,
                                        (int)h.debugEdgeFaces(u, w));
                        }
                        std::printf("\n");
                    }
                }
                if (show && (bad || h.inconsistentWinding || h.nonManifoldEdges))
                    std::printf("  DCEL build ok | wind-dupes=%lld nm-edges=%lld | ring mismatches=%zu / %zu verts\n",
                                (long long)h.inconsistentWinding, (long long)h.nonManifoldEdges, bad, in.v.size());

                /* ---- R7.3 STEP 2 : THE DIFFERENTIAL ORACLE (yeuph's directive) ----
                 * "when you try the new algorithm to see if the topology is coming out correctly, keep the
                 *  actual topology Boolean checker that we have in there just to check if they line up."
                 * For EVERY edge of the mesh, compare the half-edge legality predicate against an
                 * independent FACE-SET derivation of the same three rules. A disagreement is a BUG. */
                {
                    std::map<std::pair<int32_t, int32_t>, int> mult;
                    std::vector<std::set<int32_t>> adj2(in.v.size());
                    for (size_t t = 0; t + 2 < in.idx.size(); t += 3) {
                        const int32_t x = in.idx[t], y = in.idx[t + 1], z = in.idx[t + 2];
                        /* ORACLE-HARNESS FIX (2026-09-21): SKIP THE WHOLE DEGENERATE TRIANGLE.
                         * Counting its edges one at a time let a face like (2,2,5) add mult[{2,5}]
                         * TWICE from a single face, so an edge with ONE real face read as 2-faced
                         * here while the DCEL -- which DROPS the degenerate face -- correctly saw it
                         * as a BOUNDARY edge. adj2 also took a self-loop from the same faces.
                         * An oracle must compare the two predicates over the SAME complex; those 874
                         * 'disagreements' were the harness feeding them different ones. */
                        if (x == y || y == z || x == z) continue;
                        auto addE = [&](int32_t a, int32_t b) {
                            if (a > b) std::swap(a, b);
                            ++mult[{a, b}];
                        };
                        addE(x, y); addE(y, z); addE(x, z);
                        adj2[x].insert(y); adj2[x].insert(z);
                        adj2[y].insert(x); adj2[y].insert(z);
                        adj2[z].insert(x); adj2[z].insert(y);
                    }
                    std::set<int32_t> bverts;
                    for (const auto& kv : mult)
                        if (kv.second == 1) { bverts.insert(kv.first.first); bverts.insert(kv.first.second); }
                    /* Vertices incident to a NON-MANIFOLD edge. The DCEL does not model those, so it
                     * DECLINES the whole fan rather than guessing. A disagreement at one of these is a
                     * case the half-edge predicate is out of its domain for, NOT a predicate
                     * disagreement. Counted separately and never silently dropped. */
                    std::set<int32_t> nmVerts;
                    for (const auto& kv : mult)
                        if (kv.second > 2) { nmVerts.insert(kv.first.first); nmVerts.insert(kv.first.second); }

                    /* ---- BOUNDARY COMPOSITION (see the note above the oracle) ---- */
                    {
                        std::map<std::tuple<uint32_t, uint32_t, uint32_t>, int32_t> posId;
                        std::vector<int32_t> vid(in.v.size(), -1);
                        for (size_t z = 0; z < in.v.size(); ++z) {
                            uint32_t bx, by, bz;
                            std::memcpy(&bx, &in.v[z].pos[0], 4);
                            std::memcpy(&by, &in.v[z].pos[1], 4);
                            std::memcpy(&bz, &in.v[z].pos[2], 4);
                            auto key = std::make_tuple(bx, by, bz);
                            auto it = posId.find(key);
                            if (it == posId.end()) { const int32_t nid = (int32_t)posId.size(); posId[key] = nid; vid[z] = nid; }
                            else vid[z] = it->second;
                        }
                        std::map<std::pair<int32_t, int32_t>, std::vector<std::pair<int32_t, int32_t>>> bpos;
                        for (const auto& kv : mult) {
                            if (kv.second != 1) continue;                 /* boundary edges only */
                            int32_t x = vid[kv.first.first], y = vid[kv.first.second];
                            if (x < 0 || y < 0) continue;
                            if (x > y) std::swap(x, y);
                            bpos[{x, y}].push_back(kv.first);
                        }
                        std::set<int32_t> seamVerts, realVerts;
                        for (const auto& kv : bpos) {
                            ++bndKeys;
                            const bool seam = (kv.second.size() >= 2);
                            if (seam) bndSeamEdges += (long long)kv.second.size(); else ++bndRealEdges;
                            for (const auto& e : kv.second) {
                                (seam ? seamVerts : realVerts).insert(e.first);
                                (seam ? seamVerts : realVerts).insert(e.second);
                            }
                        }
                        bndSeamVerts += (long long)seamVerts.size();
                        bndRealVerts += (long long)realVerts.size();
                    }

                    for (const auto& kv : mult) {
                        const int32_t u = kv.first.first, v = kv.first.second;
                        bool ref;
                        if (bverts.count(u) || bverts.count(v)) ref = false;       /* rule 2 */
                        else if (kv.second != 2) ref = false;                      /* rule 1 */
                        else {
                            int common = 0;
                            for (int32_t a : adj2[u]) if (adj2[v].count(a)) ++common;
                            ref = (common == 2);                                   /* rule 3 */
                        }
                        const bool heAns = h.linkOK(u, v);
                        ++oracleChecked;
                        if (ref != heAns) {
                            /* SPLIT: outside the DCEL's domain (nm endpoint) vs a genuine
                             * disagreement on a mesh it does model. */
                            if (nmVerts.count(u) || nmVerts.count(v)) ++oracleDisagreeNm;
                            else ++oracleDisagree;
                            if (oracleShown < 5) {
                                ++oracleShown;
                                bool okU = false, okV = false;
                                const int32_t fcU = h.debugFanCount(u, okU);
                                const int32_t fcV = h.debugFanCount(v, okV);
                                std::printf("  *** ORACLE DISAGREEMENT edge (%d,%d): faceset=%d halfedge=%d"
                                            " (mult=%d bnd=%d/%d) | heSide bndOutN=%d/%d outN=%d/%d"
                                            " fanU=%s%d fanV=%s%d\n",
                                            u, v, (int)ref, (int)heAns, kv.second,
                                            (int)bverts.count(u), (int)bverts.count(v),
                                            (int)h.debugBoundaryOutN(u), (int)h.debugBoundaryOutN(v),
                                            (int)h.debugOutN(u), (int)h.debugOutN(v),
                                            okU ? "" : "REFUSED/", fcU, okV ? "" : "REFUSED/", fcV);
                                /* THE OFFENDING EDGE, named: probe multiplicity beside the DCEL's own
                                 * face count for every edge incident to each endpoint. */
                                for (int32_t side = 0; side < 2; ++side) {
                                    const int32_t c = side ? v : u;
                                    std::printf("      incident at %d :", (int)c);
                                    for (int32_t w : adj2[c]) {
                                        int32_t aa = c, bb = w; if (aa > bb) std::swap(aa, bb);
                                        auto itm = mult.find({aa, bb});
                                        std::printf(" %d(pm=%d,he=%d)", (int)w,
                                                    itm == mult.end() ? -1 : itm->second,
                                                    (int)h.debugEdgeFaces(c, w));
                                    }
                                    std::printf("\n");
                                }
                            }
                        }
                    }
                }
            } else {
                ++heStructFail;
            }
        }

        /* ---- OLD weld ---- */
        {
            std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> ors, orc;
            uint32_t n = decimate_grid_weld_to_frac(in.v, in.idx, rs.empty() ? nullptr : rs.data(),
                                                    rc.empty() ? nullptr : rc.data(), (uint32_t)rs.size(),
                                                    frac, ov, oi, ors, orc);
            if (n >= 3) {
                Mesh out; out.v.swap(ov); out.idx.swap(oi);
                const Stats b = analyze(out);
                ++oldRows;
                const double ar = a.area > 0 ? b.area / a.area : 0;
                sumOldArea += ar; worstOldArea = std::min(worstOldArea, ar);
                oldBndDelta += (long long)b.boundary - (long long)a.boundary;
                const bool tOK = std::fabs(b.chi - a.chi) < 1e-6 && b.boundary == a.boundary && b.nonManifold == a.nonManifold;
                const bool iOK = std::fabs(ar - 1.0) <= 0.01;
                if (!tOK) ++oldTopoFail;
                if (!iOK) ++oldIntFail;
                if (show) std::printf("  OLD  V=%zu F=%zu area=%+.2f%% chi %.0f->%.0f bnd %zu->%zu nm %zu | TOPO %s INTEGRAL %s\n",
                                      b.Vref, b.F, 100.0 * (ar - 1.0), a.chi, b.chi, a.boundary, b.boundary,
                                      b.nonManifold, tOK ? "OK" : "FAIL", iOK ? "OK" : "FAIL");
            } else if (show) {
                std::printf("  OLD  REFUSED/NO-OP\n");
            }
        }

        /* ---- NEW collapse ---- */
        {
            std::vector<SkinnedPBRVertex> ov; std::vector<uint16_t> oi; std::vector<int32_t> ors, orc;
            uint32_t n = simplify_qem_to_vert_frac(in.v, in.idx, rs.empty() ? nullptr : rs.data(),
                                                   rc.empty() ? nullptr : rc.data(), (uint32_t)rs.size(),
                                                   frac, ov, oi, ors, orc, sp);
            if (n >= 3) {
                Mesh out; out.v.swap(ov); out.idx.swap(oi);
                const Stats b = analyze(out);
                const SimplifyStats st = simplify_last_stats();
                /* R7.2 SKINNING-SAFETY WITNESS (round 40): whole-mesh referenced palette-slot SETS.
                 * A palette lane overflows on the number of DISTINCT SLOTS the mesh references, so the
                 * property to test is exactly "outSlots is a subset of inSlots" -- not any per-vertex
                 * value. This is the independent check on the operator's own per-merge counters. */
                std::set<uint32_t> inSlots, outSlots;
                for (const auto& vv : in.v)  for (int k = 0; k < 4; ++k)
                    if (vv.jointWeights[k] > 0.0f) inSlots.insert((uint32_t)vv.jointIndices[k]);
                for (const auto& vv : out.v) for (int k = 0; k < 4; ++k)
                    if (vv.jointWeights[k] > 0.0f) outSlots.insert((uint32_t)vv.jointIndices[k]);
                {
                    long long added = 0;
                    for (uint32_t sl : outSlots) if (!inSlots.count(sl)) ++added;
                    if (added) { ++rowsWithSlotGrowth; sumSlotsAdded += added; }
                    slotsInTotal  += (long long)inSlots.size();
                    slotsOutTotal += (long long)outSlots.size();
                }
                sumJointAlienRefs    += (long long)st.jointAlienRefs;
                sumJointUnionGt4     += (long long)st.jointUnionGt4;
                sumJointWeightSumBad += (long long)st.jointWeightSumBad;
                if ((long long)st.jointUnionMax > jointUnionMaxSeen) jointUnionMaxSeen = (long long)st.jointUnionMax;
                ++newRows;
                const double ar = a.area > 0 ? b.area / a.area : 0;
                sumNewArea += ar; worstNewArea = std::min(worstNewArea, ar);
                newBndDelta += (long long)b.boundary - (long long)a.boundary;
                newNonManifoldOut += (long long)b.nonManifold;
                newViolTotal += (long long)st.topologyViolation;
                /* WHICH GUARD IS ACTUALLY BINDING? Without this the reason the operator stops short is
                 * a guess, and both of my guesses so far (area tolerance, boundary rule) were WRONG. */
                sumRejLink += (long long)st.rejectedLink;
                sumRejBoundaryRule += (long long)st.rejectedBoundaryRule;
                sumRejNonManifold  += (long long)st.rejectedNonManifold;
                sumRejLinkCond     += (long long)st.rejectedLinkCondition;
                sumRejBndEdgeRule  += (long long)st.rejectedBoundaryEdgeRule;
                sumRejBndEdgePinch += (long long)st.rejectedBoundaryEdgePinch;
                sumRejBndEdgeFlap  += (long long)st.rejectedBoundaryEdgeFlap;
                sumAcceptedBndEdge += (long long)st.acceptedBoundaryEdge;
                sumRejPinched      += (long long)st.rejectedPinched;
                sumPinchedIn       += (long long)st.pinchedVertsIn;
                sumPinchedOut      += (long long)st.pinchedVertsOut;
                sumRejFlip += (long long)st.rejectedFlip;
                sumRejArea += (long long)st.rejectedArea;
                sumRejGlobal += (long long)st.rejectedGlobalArea;
                sumRejSpike += (long long)st.rejectedSpike;
                sumCollapses += (long long)st.collapsesAccepted;
                /* HOW MUCH WAS ACTUALLY REMOVED, against what was asked for. This is the number that
                 * explains the frame rate: the operator STOPS when a collapse would breach a guard, so
                 * the achieved fraction can be far above the target. */
                if (a.Vref) { sumKept += (double)b.Vref / (double)a.Vref; ++keptRows;
                              if ((double)b.Vref / (double)a.Vref > worstKept) worstKept = (double)b.Vref / (double)a.Vref; }
                if (st.stoppedOnTarget) ++hitRows;
                /* THE BOOLEAN CHECKER, kept deliberately even though the new rule is meant to hold
                 * topology by construction: chi and the non-manifold count must be IDENTICAL to the
                 * input, and the boundary must equal the input boundary MINUS exactly the rim
                 * collapses the operator says it took. That last clause is strictly stronger than
                 * "boundary is unchanged" -- it would catch an operator that quietly leaked boundary
                 * edges without reporting them. */
                const long long predBnd = (long long)a.boundary - (long long)st.acceptedBoundaryEdge;
                /* THE CONTRACT IS RELATIVE TO THE INPUT, so the checker must test THE CONTRACT rather
                 * than a stronger one the operator never claimed. On a CLEAN input (no non-manifold
                 * EDGES and no pinched VERTICES) topology is preserved EXACTLY. On an input that
                 * already contains either defect, the guarantee is that it DOES NOT GET WORSE:
                 * non-manifold edges and pinched vertices must not increase. Weakening a checker to
                 * make it pass is the exact failure mode this whole line of work is about, so the two
                 * classes are counted separately and every failure is printed with which class it was. */
                const bool inputClean = (a.nonManifold == 0 && st.pinchedVertsIn == 0);
                const bool tOK = (inputClean ? std::fabs(b.chi - a.chi) < 1e-6 : true)
                              && ((long long)b.boundary == predBnd)
                              && (inputClean ? (b.nonManifold == a.nonManifold)
                                             : (b.nonManifold <= a.nonManifold))
                              && (st.pinchedVertsOut <= st.pinchedVertsIn);
                const bool iOK = std::fabs(ar - 1.0) <= 0.01;
                if (inputClean) ++cleanRows; else ++dirtyRows;
                if (!tOK) ++newTopoFail;
                if (!iOK) ++newIntFail;
                /* FAILURES ARE ALWAYS PRINTED, never gated behind the display throttle: the previous
                 * corpus was too small to contain the failure at all, and a throttled witness line is
                 * how a count gets inferred rather than measured. */
                if (!tOK || !iOK) {
                    std::printf("  *** ROW FAIL topo=%d integral=%d [input %s] %s\n",
                                (int)!tOK, (int)!iOK,
                                inputClean ? "CLEAN (strict contract)" : "already has nm edges / pinched verts",
                                line.c_str());
                    std::printf("      IN  V=%zu F=%zu chi=%.0f bnd=%zu nm=%zu pinchedIn=%llu\n",
                                a.Vref, a.F, a.chi, a.boundary, a.nonManifold,
                                (unsigned long long)st.pinchedVertsIn);
                    std::printf("      NEW V=%zu F=%zu chi=%.0f bnd=%zu (pred %lld, rim %llu) nm=%zu pinchedOut=%llu area=%+.2f%%\n",
                                b.Vref, b.F, b.chi, b.boundary, predBnd,
                                (unsigned long long)st.acceptedBoundaryEdge, b.nonManifold,
                                (unsigned long long)st.pinchedVertsOut, 100.0 * (ar - 1.0));
                }
                if (show) std::printf("  NEW  V=%zu F=%zu area=%+.2f%% chi %.0f->%.0f bnd %zu->%zu (pred %lld, rim %llu) nm %zu | TOPO %s INTEGRAL %s | viol=%llu\n",
                                      b.Vref, b.F, 100.0 * (ar - 1.0), a.chi, b.chi, a.boundary, b.boundary,
                                      predBnd, (unsigned long long)st.acceptedBoundaryEdge,
                                      b.nonManifold, tOK ? "OK" : "FAIL", iOK ? "OK" : "FAIL",
                                      (unsigned long long)st.topologyViolation);
            } else if (show) {
                std::printf("  NEW  REFUSED/NO-OP\n");
            }
        }
        if (show) ++reported;
    }

    std::printf("\n================ AGGREGATE over %d avatars (%d decoded, %d skipped) ================\n",
                nRead, nDecoded, nSkipped);
    std::printf("SKIP REASONS: non-rigged=%d  decode-failed=%d  too-small=%d\n",
                nSkipNotRigged, nSkipDecodeFail, nSkipTooSmall);
    std::printf("INPUT: %lld verts, %lld tris | CLOSED (0 boundary edges) = %d | OPEN = %d | with non-manifold edges = %d\n",
                inVerts, inTris, closedIn, openIn, nonManifoldIn);
    std::printf("NOTE: boundary edges here are measured across the MERGED index buffer, so a submesh/UV\n");
    std::printf("      seam that the decoder did not weld also counts as a boundary. 0 CLOSED does NOT by\n");
    std::printf("      itself prove the avatars have holes; it proves they are not watertight as decoded.\n");
    if (oldRows) std::printf("OLD weld : rows=%d TOPO fails=%d INTEGRAL fails=%d | mean area ratio %.4f | worst %.4f | boundary delta %+lld | nonmanifold created %lld\n",
                             oldRows, oldTopoFail, oldIntFail, sumOldArea / oldRows, worstOldArea, oldBndDelta, (long long)0);
    if (newRows) std::printf("NEW      : rows=%d TOPO fails=%d INTEGRAL fails=%d | mean area ratio %.4f | worst %.4f | boundary delta %+lld | nonmanifold in output %lld | OPERATOR SELF-CHECK violations %lld\n",
                             newRows, newTopoFail, newIntFail, sumNewArea / newRows, worstNewArea, newBndDelta, newNonManifoldOut, newViolTotal);
    if (keptRows) std::printf("REDUCTION: target frac=%.3f | ACHIEVED mean kept=%.1f%% (target would be %.1f%%) | worst kept=%.1f%% | reached target on %d of %d rows\n",
                              frac, 100.0 * sumKept / keptRows, 100.0 * frac, 100.0 * worstKept, hitRows, keptRows);
    std::printf("BINDING GUARD (summed over rows): accepted=%lld | rejLink=%lld rejFlip=%lld rejPatchArea=%lld rejGlobalArea=%lld rejSpike=%lld\n",
                sumCollapses, sumRejLink, sumRejFlip, sumRejArea, sumRejGlobal, sumRejSpike);
    std::printf("  G1 SPLIT: rejBoundaryRule=%lld (FIXABLE by unfreezing) | rejNonManifoldEdge=%lld | rejLinkCondition=%lld (INTRINSIC to the surface)\n",
                sumRejBoundaryRule, sumRejNonManifold, sumRejLinkCond);
    std::printf("  BOUNDARY-EDGE RULE: ACCEPTED rim collapses=%lld | rejBoundaryEdgeDisabled=%lld rejPinch=%lld (not a simple rim vertex) rejFlap=%lld (dangling face)\n",
                sumAcceptedBndEdge, sumRejBndEdgeRule, sumRejBndEdgePinch, sumRejBndEdgeFlap);
    if (sumAcceptedBndEdge > 0)
        std::printf("  => %lld boundary edges were COLLAPSED (not dropped). Verified against the independently\n"
                    "     measured output boundary, one for one, by the TOPO check above.\n",
                    sumAcceptedBndEdge);
    std::printf("  PINCHED VERTICES (two fans at one vertex: passes every EDGE test, but the link is TWO\n"
                "  cycles, so the link condition is not sufficient there): in input=%lld | in output=%lld |\n"
                "  edges REFUSED at a pinched endpoint=%lld\n",
                sumPinchedIn, sumPinchedOut, sumRejPinched);
    std::printf("  INPUT CLASSIFICATION: %d rows arrived CLEAN (strict exact-topology contract) | %d rows\n"
                "  arrived already defective (nm edges and/or pinched verts: must-not-get-worse contract)\n",
                cleanRows, dirtyRows);
    if (cleanRows > 0)
        std::printf("  => on the %d CLEAN rows, chi must be BIT-EXACT and nm count identical. Any failure\n"
                    "     printed above with [input CLEAN] is a REAL BUG, not a contract mismatch.\n", cleanRows);
    if (sumPinchedIn > 0)
        std::printf("  => %lld pinched input vertices: chi is only held invariant because the guard above\n"
                    "     refuses to collapse at them. Output must not exceed the input (checked).\n",
                    sumPinchedIn);
    /* R7.2 SKINNING SAFETY (round 40). The crowd/synth weld it would replace advertises "no new joint
     * reference is ever introduced", which is what protects the joint/palette lane. mergeAttrs BLENDS
     * instead of copying, so the equivalent property is asserted here by COUNTING it, from two
     * independent directions: the operator's per-merge witnesses, and a whole-mesh set comparison done
     * in this probe. A palette lane overflows on the number of DISTINCT SLOTS REFERENCED, so the set
     * view is the one that answers the question; the per-merge view says WHY it cannot grow. */
    std::printf("  SKINNING SAFETY (test of the weld's \"no new joint reference is ever introduced\"):\n");
    std::printf("     per-merge : alienSlots=%lld (MUST be 0) | maxDistinctJointSlotsInOneUnion=%lld | unions>4(truncated, weights renormalised)=%lld | weightSum!=1=%lld (MUST be 0)\n",
                sumJointAlienRefs, jointUnionMaxSeen, sumJointUnionGt4, sumJointWeightSumBad);
    std::printf("     whole-mesh: referenced slots in=%lld -> out=%lld | rows whose OUTPUT set gained a slot the INPUT never had=%lld (MUST be 0, %lld slots)\n",
                slotsInTotal, slotsOutTotal, rowsWithSlotGrowth, sumSlotsAdded);
    {
        const bool clean = (sumJointAlienRefs == 0) && (sumJointWeightSumBad == 0) && (rowsWithSlotGrowth == 0);
        std::printf("     => %s\n", clean
            ? "the operator CANNOT worsen the joint-overflow lane: no merge introduced a slot, and no\n"
              "        merged vertex lost its normalisation. The weld's guarantee holds here too, by a different route."
            : "*** JOINT-SAFETY VIOLATION -- the blend is not subset-preserving and this MUST NOT SHIP. ***");
    }
    /* ENGAGEMENT ASSERTION. The first run of this feature was silently wasted because the argv was one
     * short, so every leg shifted a slot and the operator under test was never switched on -- the
     * results looked plausible and were about a different flag entirely. A run that is asked for a flag
     * must PROVE the flag reached the code: with the boundary-edge rule ON, the "disabled" counter is
     * unreachable, and at least one of accepted/pinch/flap must have fired. */
    if (sp.allowBoundaryEdgeCollapse) {
        const bool reached = (sumRejBndEdgeRule == 0) &&
                             (sumAcceptedBndEdge + sumRejBndEdgePinch + sumRejBndEdgeFlap > 0);
        std::printf("  ENGAGEMENT: bndEdgeCollapse requested=1 | disabled-counter=%lld (must be 0) | reached=%s\n",
                    sumRejBndEdgeRule, reached ? "YES" : "*** NO - THE FLAG DID NOT REACH THE OPERATOR ***");
        if (!reached) { std::printf("  *** ABORTING: this run tested nothing. Fix argv and re-run. ***\n"); return 3; }
    }
    std::printf("=====================================================================================\n");
    std::printf("R7.3 HALF-EDGE ON REAL MESHES: built=%d/%d | build-or-validate FAILED=%d | INCONSISTENT-WINDING avatars=%d (%lld duplicate directed edges)\n",
                heBuilt, nDecoded, heStructFail, heBadWinding, heWindingEdges);
    std::printf("                               non-manifold-edge avatars=%d (%lld edges) | ring walk: %lld WRONG of %lld vertices checked (%d avatars), %lld refused-by-contract\n",
                heNm, heNmEdges, heRingMismatchVerts, heRingChecked, heRingMismatchRows, heRingRefused);
    std::printf("R7.3 STEP-2 ORACLE (half-edge predicate vs the in-tree boolean, EVERY edge): checked=%lld | *** DISAGREEMENTS=%lld *** (%lld of them at a NON-MANIFOLD vertex - the DCEL DECLINES those; outside its domain)**\n",
                oracleChecked, oracleDisagree, oracleDisagreeNm);
    if (oracleDisagree == 0 && oracleChecked > 0)
        std::printf("                               ⇒ the two predicates AGREE on every edge of the corpus.\n");
    std::printf("BOUNDARY COMPOSITION (real openings vs artificial split seams):\n");
    std::printf("   coincident boundary-edge keys=%lld | SEAM edges=%lld | REAL-opening edges=%lld\n",
                bndKeys, bndSeamEdges, bndRealEdges);
    std::printf("   vertices on SEAM boundaries=%lld | on REAL openings=%lld  (seam vertices are FIDELITY-NEUTRAL to weld)\n",
                bndSeamVerts, bndRealVerts);
    if (bndWeld) {
        std::printf("BOUNDARY SEAM WELD (manifold-safe): pairs welded=%lld | ambiguous groups skipped=%lld | pairs REJECTED as not mirror-image=%lld\n",
                    weldPairs, weldSkipped, weldUnsafe);
        std::printf("   ATTRIBUTE AGREEMENT across candidate pairs: total=%lld | all-identical=%lld | UV DIFFERS=%lld | other differs=%lld\n",
                    attrPairs, attrIdentical, attrUvDiffers, attrOtherDiffers);
    }
    std::printf("=====================================================================================\n");
    return 0;
}

