#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "scene_graph.h"
#include "palette_manager.h"
#include <cstring>
#include <cstdio>
#include <cstdlib>   // [PALDUMP] getenv; diagnostic scaffolding, remove with the block below
#include <algorithm>
#include <chrono>
#include <cmath>
#include <unordered_set>   // [MUDDY ORACLE v2] skinnedFaceReasons

// ======================================================================
// SceneGraph — Engine-owned persistent draw list management
//
// Incremental commit: committed draw lists cached between frames.
// - Clean frames (nothing dirty): commit() returns immediately (0 work).
// - Transform-only: in-place update at tracked indices — O(dirty_count).
// - Sort dirty / first commit: full rebuild from stored objects.
// ======================================================================

// [MB5 CERTV A2, lane M 10-08; THROWAWAY DIAG, deleted pre-merge with the census] per-object count of in-place
// transform writes that CHANGED the matrix (updateTransform / batch / FromLookupIfChanged), census env only.
// draw_builder.cpp reads it at a static ladder emission and again at a census CERT violation (xf = writes since emitF).
#include <mutex>
static const bool g_sgCertvXfOn = [] { const char* e = og_getenv("OPENGIRL_STATIC_CENSUS"); return e && e[0] == '1'; }();
static std::mutex g_sgCertvXfMu;
static std::unordered_map<uint32_t, uint32_t> g_sgCertvXf;
static void sgCertvXfHit(uint32_t objectId) {
    if (!g_sgCertvXfOn) return;
    std::lock_guard<std::mutex> lk(g_sgCertvXfMu);
    ++g_sgCertvXf[objectId];
}
uint32_t scene_graph_certv_xf_hits(uint32_t objectId) {
    if (!g_sgCertvXfOn) return 0;
    std::lock_guard<std::mutex> lk(g_sgCertvXfMu);
    auto it = g_sgCertvXf.find(objectId);
    return it == g_sgCertvXf.end() ? 0u : it->second;
}
// [MB5 CERTV B, lane M 10-08; THROWAWAY DIAG, deleted pre-merge with the census] census env only, OBSERVER-ONLY (writes these
// stamps, reads nothing back into a draw, a commit or the queue). Which writer last moved an object's centre, and when, on the
// render-frame clock draw_builder.cpp sets right after g_renderFrameNo++ (so a write after frame f's retain build carries f; the
// census at f + 1 reads it). Writer ids: 1 W1 updateTransform, 2 W2 deferred, 3 W2 direct, 4 W3 addMulti, 5 W3 addMultiWithHash
// changed, 6 W3 new object. Commit paths: per object 1 C1 patch / 2 C2 rebuild / 3 C3 direct; global 0 clean / 1 patch / 2 rebuild.
static uint64_t g_sgCvF = 0, g_sgCvCommitF = 0, g_sgCvRebuilds = 0, g_sgCvC1SkipTot = 0;
static uint8_t  g_sgCvCommitPath = 0;
static std::unordered_map<uint32_t, uint64_t> g_sgCvRemovedF;   // frame of the last remove (rare)
void scene_graph_certv_frame(uint64_t f) { if (g_sgCertvXfOn) g_sgCvF = f; }
// [MB5 C1FIX lane M 10-09] see commit(). g_sgC1Esc / g_sgC1EscMs are production counters (a few adds per escalation), read
// only by the census line. NEGCTL (THROWAWAY, census env + OPENGIRL_C1_NEGCTL=1): every 10th transform-only commit arms it; an
// armed commit treats its first patchable dirty object with c1Mismatch > 0 as stale (none: stays armed to the next patch commit,
// counted negNoCand), so negOldPos == negN by construction; oldMis = that object's committed-vs-draws faces before the
// escalation (what the old skip leaves), newMis after the commit. C1a: every commit's dirty set, committed copy vs draws, after.
static const bool g_sgC1FixOn = [] { const char* e = og_getenv("OPENGIRL_C1FIX"); return !(e && e[0] == '0'); }();
static const bool g_sgC1NegOn = [] { const char* e = og_getenv("OPENGIRL_C1_NEGCTL"); return g_sgCertvXfOn && e && e[0] == '1'; }();
static uint64_t g_sgC1Esc = 0, g_sgC1PatchCommits = 0, g_sgC1NegN = 0, g_sgC1NegOldPos = 0, g_sgC1NegNewBad = 0;
static uint64_t g_sgC1PostCommits = 0, g_sgC1PostChecked = 0, g_sgC1PostMis = 0, g_sgC1NegNoCand = 0;
static double g_sgC1EscMs = 0.0;
static bool g_sgC1NegArmed = false;
static bool sgC1NegctlDue() {
    if (!g_sgC1NegOn) return false;
    if ((++g_sgC1PatchCommits % 10u) == 0) g_sgC1NegArmed = true;
    return g_sgC1NegArmed;
}
void scene_graph_c1_stats(uint64_t o[9], double* escMs) {
    o[0] = g_sgC1Esc; o[1] = g_sgC1PatchCommits; o[2] = g_sgC1NegN; o[3] = g_sgC1NegOldPos; o[4] = g_sgC1NegNewBad;
    o[5] = g_sgC1PostCommits; o[6] = g_sgC1PostChecked; o[7] = g_sgC1PostMis; o[8] = g_sgC1NegNoCand;
    *escMs = g_sgC1EscMs;
}
uint32_t SceneGraph::c1Mismatch(const SceneObject& obj) const {
    const size_t n = obj.draws.size();
    if (obj.committedIdx.size() != n) return (uint32_t)n;   // stale tracking: no face is known to be committed right
    uint32_t mis = 0;
    for (size_t i = 0; i < n; ++i) {
        const auto [isTrans, cidx] = obj.committedIdx[i];
        const auto& list = isTrans ? _committedTransparent : _committedOpaque;
        if (cidx >= list.size() || std::memcmp(list[cidx].modelMatrix, obj.draws[i].modelMatrix, 16 * sizeof(float)) != 0 ||
            std::memcmp(list[cidx].worldCenter, obj.draws[i].worldCenter, 3 * sizeof(float)) != 0) ++mis;
    }
    return mis;
}
void SceneGraph::c1NegOld(const SceneObject& obj) {
    ++g_sgC1NegN;
    if (c1Mismatch(obj) != 0) ++g_sgC1NegOldPos;
}
void SceneGraph::c1PostCheck(uint32_t negId) {
    ++g_sgC1PostCommits;
    for (uint32_t id : _transformsDirty) {
        auto it = _objects.find(id);
        if (it == _objects.end()) continue;
        ++g_sgC1PostChecked;
        const uint32_t mis = c1Mismatch(it->second);
        g_sgC1PostMis += mis;
        if (negId != 0 && id == negId && mis != 0) ++g_sgC1NegNewBad;
    }
}
void SceneGraph::certvSelQCheck(uint64_t out[3]) const {
    out[0] = _selMoved.size(); out[1] = 0; out[2] = 0;
    for (size_t i = 0; i < _selMoved.size(); ++i) {
        const SelMv& e = _selMoved[i];
        auto it = _objects.find(e.id);
        if (e.obj) {
            if (it == _objects.end() || &it->second != e.obj || !e.obj->selMoved || e.obj->selQ != i) ++out[1];
        } else if (it != _objects.end()) {
            ++out[2];
            if (it->second.selMoved && it->second.selQ == i) ++out[1];
        }
    }
}
static bool sgCvCentreDiffers(const SceneObject& obj, const float* wc) {
    return !obj.draws.empty() && std::memcmp(obj.draws.front().worldCenter, wc, 3 * sizeof(float)) != 0;
}
static void sgCvW(SceneObject& obj, uint8_t w) {
    obj.cvLastW = w; obj.cvLastWF = g_sgCvF;
    if (w == 1) obj.cvW1F = g_sgCvF; else if (w <= 3) obj.cvW2F = g_sgCvF; else obj.cvW3F = g_sgCvF;
}
// W3: called BEFORE draws[] is replaced, so the face-0 centre move is measured against the old draws.
static void sgCvW3(SceneObject& obj, bool fresh, const DrawCommand* cmds, uint8_t w) {
    if (!g_sgCertvXfOn) return;
    obj.cvW3d = 0.0f;
    if (fresh) { obj.cvBornF = g_sgCvF; w = 6; }
    else if (!obj.draws.empty()) {
        const float* a = obj.draws.front().worldCenter; const float* b = cmds[0].worldCenter;
        obj.cvW3d = std::sqrt((a[0] - b[0]) * (a[0] - b[0]) + (a[1] - b[1]) * (a[1] - b[1]) + (a[2] - b[2]) * (a[2] - b[2]));
    }
    obj.cvW3s = (obj.cvW3F == g_sgCvF ? obj.cvW3s : 0.0f) + obj.cvW3d;   /* [MB5 CERTV T] W3 sum in this frame (cvW3F = previous W3) */
    sgCvW(obj, w);
}
static void sgCvRemoved(uint32_t objectId) { if (g_sgCertvXfOn) g_sgCvRemovedF[objectId] = g_sgCvF; }
static double sgCvDist(const float* a, const float* b) {
    const double x = (double)a[0] - b[0], y = (double)a[1] - b[1], z = (double)a[2] - b[2];
    return std::sqrt(x * x + y * y + z * z);
}
// One census CERTV line's scene-graph fields (draw_builder.cpp slCertvCensusLine, dc > 0.01 only). cwc = the census centre
// (the object's first committed draw, opaque list first), swc = the selector's centre. Fields:
//  pb found | sm selMoved | sq in _selMoved | td in _transformsDirty | iv committedIdx.size() == draws.size() | nd draws
//  f0t face 0 transparent | fo first opaque face (-1 none) | dD0 / dDfo |draws[0 / fo].wc - cwc| | dC0 / dCfo the committed
//  copies via committedIdx (-1 = no valid slot) | sp max |draws[i].wc - draws[0].wc| | dS0 |swc - draws[0].wc|
//  born / w1F / w2F / w3F frames | lw last writer id @ frame (lwn: W1 / W2d / W2x / W3a addMulti / W3h addMultiWithHash
//  changed / W3n new) | w3d face-0 move of the last W3 | w3s sum of the W3 face-0 moves in frame w3F | cF / cP last committed-copy write
//  | lc last commit path @ frame | c1s / c1F / c1t C1 stale skips (object count / its last frame / all) | rb full rebuilds
//  | rmF last remove frame of this id (0 none)
int SceneGraph::certvProbe(uint32_t objectId, const float cwc[3], const float swc[3], char* buf, int cap) const {
    if (cap <= 0) return 0;
    auto rm = g_sgCvRemovedF.find(objectId);
    const unsigned long long rmF = rm == g_sgCvRemovedF.end() ? 0ull : (unsigned long long)rm->second;
    int n = 0;
    auto put = [&](int k) { if (k > 0) n = std::min(cap - 1, n + k); };
    auto it = _objects.find(objectId);
    if (it == _objects.end()) {
        put(std::snprintf(buf, cap, " pb=0 lc=%u@%llu c1t=%llu rb=%llu rmF=%llu", (unsigned)g_sgCvCommitPath,
                          (unsigned long long)g_sgCvCommitF, (unsigned long long)g_sgCvC1SkipTot, (unsigned long long)g_sgCvRebuilds, rmF));
        return n;
    }
    const SceneObject& obj = it->second;
    const size_t nd = obj.draws.size();
    const bool iv = nd != 0 && obj.committedIdx.size() == nd;
    const bool sq = std::any_of(_selMoved.begin(), _selMoved.end(), [&](const SelMv& e) { return e.id == objectId && e.obj; });
    int fo = -1;
    double sp = 0.0;
    for (size_t i = 0; i < nd; ++i) {
        if (fo < 0 && obj.draws[i].renderLayer != RenderLayer::Transparent) fo = (int)i;
        sp = std::max(sp, sgCvDist(obj.draws[i].worldCenter, obj.draws[0].worldCenter));
    }
    auto comD = [&](int face) -> double {   // |committed copy of face - cwc|, -1 = no valid committed slot
        if (!iv || face < 0) return -1.0;
        const auto [isTrans, cidx] = obj.committedIdx[(size_t)face];
        const auto& list = isTrans ? _committedTransparent : _committedOpaque;
        return cidx < list.size() ? sgCvDist(list[cidx].worldCenter, cwc) : -1.0;
    };
    const double dD0 = nd ? sgCvDist(obj.draws[0].worldCenter, cwc) : -1.0;
    const double dDfo = fo >= 0 ? sgCvDist(obj.draws[(size_t)fo].worldCenter, cwc) : -1.0;
    const double dS0 = nd ? sgCvDist(obj.draws[0].worldCenter, swc) : -1.0;
    put(std::snprintf(buf + n, cap - n, " pb=1 sm=%d sq=%d td=%d iv=%d nd=%zu f0t=%d fo=%d dD0=%.4f dDfo=%.4f dC0=%.4f dCfo=%.4f sp=%.4f "
                      "dS0=%.4f", obj.selMoved ? 1 : 0, sq ? 1 : 0, _transformsDirty.count(objectId) ? 1 : 0, iv ? 1 : 0, nd,
                      nd && obj.draws[0].renderLayer == RenderLayer::Transparent ? 1 : 0, fo, dD0, dDfo, comD(0), comD(fo), sp, dS0));
    static const char* const kLwName[7] = {"-", "W1", "W2d", "W2x", "W3a", "W3h", "W3n"};   /* [MB5 CERTV T] lw by name */
    put(std::snprintf(buf + n, cap - n, " born=%llu w1F=%llu w2F=%llu w3F=%llu lw=%u@%llu lwn=%s w3d=%.4f w3s=%.4f cF=%llu cP=%u "
                      "lc=%u@%llu c1s=%u c1F=%llu c1t=%llu rb=%llu rmF=%llu", (unsigned long long)obj.cvBornF, (unsigned long long)obj.cvW1F,
                      (unsigned long long)obj.cvW2F, (unsigned long long)obj.cvW3F, (unsigned)obj.cvLastW,
                      (unsigned long long)obj.cvLastWF, kLwName[obj.cvLastW <= 6 ? obj.cvLastW : 0], (double)obj.cvW3d,
                      (double)obj.cvW3s, (unsigned long long)obj.cvCF, (unsigned)obj.cvCPath,
                      (unsigned)g_sgCvCommitPath, (unsigned long long)g_sgCvCommitF, obj.cvC1Skip,
                      (unsigned long long)obj.cvC1SkipF, (unsigned long long)g_sgCvC1SkipTot, (unsigned long long)g_sgCvRebuilds, rmF));
    return n;
}

// --- Non-skinned objects ---

bool SceneGraph::add(uint32_t objectId, const DrawCommand* cmd) {
    if (!cmd) return false;
    return addMulti(objectId, cmd, 1);
}

bool SceneGraph::addMulti(uint32_t objectId, const DrawCommand* cmds, uint32_t count) {
    if (!cmds || count == 0) return false;

    SceneObject& obj = _objects[objectId];
    sgCvW3(obj, obj.objectId != objectId, cmds, 4);   /* [MB5 CERTV B, THROWAWAY] */
    obj.objectId = objectId;
    obj.draws.assign(cmds, cmds + count);
    obj.committedIdx.clear();  // invalidate tracked indices

    _sortDirty = true;
    return true;
}

bool SceneGraph::addMultiWithHash(uint32_t objectId, const DrawCommand* cmds,
                                  uint32_t count, uint32_t hoverHash) {
    if (!cmds || count == 0) return false;

    auto it = _objects.find(objectId);
    if (it != _objects.end()) {
        // Existing object: only flip the dirty flag if the draws OR the hash
        // ACTUALLY changed. The C++ retained non-rigged add re-registers every
        // visible object on every cache-MISS frame; an unchanged object that still
        // set _sortDirty would rebuild the committed opaque list every frame and the
        // retained-cache win would evaporate. Movers flow through updateTransform
        // (in-place, no rebuild) — they do NOT come through here on cache-HIT frames
        // (the Haskell loop short-circuits), so a memcmp-equal draw vector + same
        // hover-hash is a true no-op. Mirrors addSkinnedWithPalette:149-166.
        SceneObject& obj = it->second;
        bool changed =
            obj.hoverHash != hoverHash ||
            obj.draws.size() != count ||
            memcmp(obj.draws.data(), cmds, (size_t)count * sizeof(DrawCommand)) != 0;
        if (changed) {
            sgCvW3(obj, false, cmds, 5);   /* [MB5 CERTV B, THROWAWAY] */
            obj.draws.assign(cmds, cmds + count);
            obj.committedIdx.clear();  // invalidate tracked indices
            obj.hoverHash = hoverHash;
            _sortDirty = true;
        }
        return true;
    }

    // New object.
    SceneObject& obj = _objects[objectId];
    sgCvW3(obj, true, cmds, 6);   /* [MB5 CERTV B, THROWAWAY] */
    obj.objectId = objectId;
    obj.draws.assign(cmds, cmds + count);
    obj.committedIdx.clear();
    obj.hoverHash = hoverHash;
    _sortDirty = true;
    return true;
}

// [NRDRIFT] structural equality of two DrawCommands — every field EXCEPT the
// transform block (modelMatrix/worldCenter/worldRadius). The delta journal is
// responsible for these fields (buffers/ranges/material/layer); the transform block
// is maintained separately by the mover batch feed (updateTransform), so it is
// deliberately excluded from the drift gate (see nrdriftCompare doc in scene_graph.h).
static inline bool nrdriftStructEqual(const DrawCommand& a, const DrawCommand& b) {
    return a.vertexBuffer == b.vertexBuffer
        && a.indexBuffer  == b.indexBuffer
        && a.firstVertex  == b.firstVertex
        && a.vertexCount  == b.vertexCount
        && a.firstIndex   == b.firstIndex
        && a.indexCount   == b.indexCount
        && a.material     == b.material
        && a.renderLayer  == b.renderLayer
        && a.index32      == b.index32;
}

int SceneGraph::nrdriftCompare(uint32_t objectId, const DrawCommand* cmds,
                               uint32_t count, uint32_t hoverHash,
                               NrdriftFieldInfo* outField) const {
    if (!cmds) return 0;
    auto it = _objects.find(objectId);
    if (it == _objects.end()) return 1;  // ABSENT — rebuild has it, retained does not
    const SceneObject& obj = it->second;
    // Same change-guard shape as addMultiWithHash (count + hoverHash), structural per
    // face. Any of these differing means the retained draw would have been re-committed
    // had the delta feed carried the change = a STALE retained DrawCommand.

    // Fast path (no field breakdown requested): the original short-circuit compare. The
    // hot diff loop uses this for every non-sampled object, so its cost is unchanged.
    if (!outField) {
        if (obj.hoverHash != hoverHash ||
            static_cast<uint32_t>(obj.draws.size()) != count) return 2;  // STRUCT_MISMATCH
        for (uint32_t i = 0; i < count; ++i) {
            if (!nrdriftStructEqual(obj.draws[i], cmds[i])) return 2;    // STRUCT_MISMATCH
        }
        return 0;  // MATCH
    }

    // [NRDRIFT-FIELD] classify path (sampler only): accumulate the FULL divergence mask
    // across all faces + capture the FIRST diverging field's {face, retained, rebuilt}
    // value pair (field order: object-level count/hoverHash, then per-face
    // buffers/ranges/material/renderLayer/index32). Returns 2 iff any bit set (identical
    // verdict to the fast path). Pure read — never mutates the graph.
    uint32_t mask = 0, firstFace = 0;
    uint64_t firstRet = 0, firstReb = 0;
    bool haveFirst = false;
    #define NRDF_OBJ(bit, rv, bv) do {                                         \
        if (static_cast<uint64_t>(rv) != static_cast<uint64_t>(bv)) {          \
            mask |= (bit);                                                     \
            if (!haveFirst) { haveFirst = true; firstFace = NRDF_OBJLEVEL_FACE;\
                firstRet = static_cast<uint64_t>(rv);                          \
                firstReb = static_cast<uint64_t>(bv); }                        \
        } } while (0)
    NRDF_OBJ(NRDF_COUNT,     static_cast<uint32_t>(obj.draws.size()), count);
    NRDF_OBJ(NRDF_HOVERHASH, obj.hoverHash,                          hoverHash);
    #undef NRDF_OBJ
    uint32_t n = static_cast<uint32_t>(obj.draws.size());
    if (count < n) n = count;   // compare the overlap only (count-mismatch already flagged)
    for (uint32_t i = 0; i < n; ++i) {
        const DrawCommand& a = obj.draws[i];  // retained
        const DrawCommand& b = cmds[i];       // freshly rebuilt
        #define NRDF_FLD(bit, rv, bv) do {                                     \
            if (static_cast<uint64_t>(rv) != static_cast<uint64_t>(bv)) {      \
                mask |= (bit);                                                 \
                if (!haveFirst) { haveFirst = true; firstFace = i;             \
                    firstRet = static_cast<uint64_t>(rv);                      \
                    firstReb = static_cast<uint64_t>(bv); }                    \
            } } while (0)
        NRDF_FLD(NRDF_VERTEXBUFFER, a.vertexBuffer, b.vertexBuffer);
        NRDF_FLD(NRDF_INDEXBUFFER,  a.indexBuffer,  b.indexBuffer);
        NRDF_FLD(NRDF_FIRSTVERTEX,  a.firstVertex,  b.firstVertex);
        NRDF_FLD(NRDF_VERTEXCOUNT,  a.vertexCount,  b.vertexCount);
        NRDF_FLD(NRDF_FIRSTINDEX,   a.firstIndex,   b.firstIndex);
        NRDF_FLD(NRDF_INDEXCOUNT,   a.indexCount,   b.indexCount);
        NRDF_FLD(NRDF_MATERIAL,     a.material,     b.material);
        NRDF_FLD(NRDF_RENDERLAYER,  static_cast<uint32_t>(a.renderLayer),
                                    static_cast<uint32_t>(b.renderLayer));
        NRDF_FLD(NRDF_INDEX32,      a.index32 ? 1u : 0u, b.index32 ? 1u : 0u);
        #undef NRDF_FLD
    }
    outField->mask        = mask;
    outField->faceIdx     = haveFirst ? firstFace : 0;
    outField->retainedVal = firstRet;
    outField->rebuiltVal  = firstReb;
    return mask ? 2 : 0;  // STRUCT_MISMATCH iff any diverging bit, else MATCH
}

uint32_t SceneGraph::snapshotObjectIds(uint32_t* outIds, uint8_t* outEngineOwned,
                                       uint32_t cap) const {
    uint32_t n = 0;
    for (const auto& kv : _objects) {
        if (n < cap) {
            if (outIds) outIds[n] = kv.first;
            // hoverHash==0 = legacy HS addMulti lane (e.g. foliage) the engine build
            // never emits; !=0 = engine-owned addMultiWithHash retain add (uuidToMeshHashCpp
            // never yields 0, so the split is exact). See header + nrdriftCompare doc.
            if (outEngineOwned) outEngineOwned[n] = (kv.second.hoverHash != 0) ? 1 : 0;
        }
        ++n;
    }
    return n;  // TRUE count (n>cap = overflow, caller handles)
}

uint32_t SceneGraph::snapshotCommittedObjectIds(uint32_t* outIds,
                                                uint32_t cap) const {
    // Probe-only path (OPENGIRL_ATTACH_PROBE): allocation and hash iteration are
    // intentionally outside the production frame cost. The LID arrays are the
    // exact parallel metadata for the committed draw entries copied by Vulkan.
    std::unordered_set<uint32_t> ids;
    ids.reserve(_committedOpaqueLids.size() + _committedTransparentLids.size());
    ids.insert(_committedOpaqueLids.begin(), _committedOpaqueLids.end());
    ids.insert(_committedTransparentLids.begin(), _committedTransparentLids.end());
    uint32_t n = 0;
    for (uint32_t id : ids) {
        if (n < cap && outIds) outIds[n] = id;
        ++n;
    }
    return n;
}

bool SceneGraph::compareCommittedObjectTransform(
    uint32_t objectId, const float expected[16], float firstActualOut[16],
    uint32_t* facesOut, uint32_t* mismatchedFacesOut, float* maxAbsOut) const {
    uint32_t faces = 0;
    uint32_t mismatchedFaces = 0;
    float maxAbs = 0.0f;
    bool copiedFirst = false;
    const auto scan = [&](const std::vector<DrawCommand>& draws,
                          const std::vector<uint32_t>& lids) {
        const size_t n = std::min(draws.size(), lids.size());
        for (size_t i = 0; i < n; ++i) {
            if (lids[i] != objectId) continue;
            const float* actual = draws[i].modelMatrix;
            if (!copiedFirst && firstActualOut) {
                std::memcpy(firstActualOut, actual, 16 * sizeof(float));
                copiedFirst = true;
            }
            ++faces;
            if (std::memcmp(actual, expected, 16 * sizeof(float)) != 0) {
                ++mismatchedFaces;
            }
            for (uint32_t j = 0; j < 16; ++j) {
                maxAbs = std::max(maxAbs, std::fabs(actual[j] - expected[j]));
            }
        }
    };
    scan(_committedOpaque, _committedOpaqueLids);
    scan(_committedTransparent, _committedTransparentLids);
    if (facesOut) *facesOut = faces;
    if (mismatchedFacesOut) *mismatchedFacesOut = mismatchedFaces;
    if (maxAbsOut) *maxAbsOut = maxAbs;
    return faces != 0;
}

// [MOVEFIX lane M 10-08] see scene_graph.h drainSelMoved. Default ON; OPENGIRL_STATIC_MOVEFIX=0 opts out.
static const bool g_sgMoveFixOn = [] { const char* e = og_getenv("OPENGIRL_STATIC_MOVEFIX"); return !(e && e[0] == '0'); }();
// The write moves the object's worldCenter (the translation lands in draw.worldCenter): rotation-only writes do not queue.
static bool sgCentreMoves(const SceneObject& obj, const float modelMatrix[16]) {
    return g_sgMoveFixOn && !obj.draws.empty() && std::memcmp(obj.draws.front().worldCenter, modelMatrix + 12, 3 * sizeof(float)) != 0;
}
// [MB5 MVFAST lane M 10-09] the drain's cost cut (Envy [04e36d] 10-09: drain 0.088-0.097 ms/build > the selector). Same values
// by construction: the queue reaches the object through its node (no _objects.find), the _transformsDirty probe is skipped when
// the set is empty (count() on an empty set is 0), and the selector's slot rides SceneObject::slHint. Default ON;
// OPENGIRL_STATIC_MVFAST=0 opts out (the map lookups as before, hint 0).
static const bool g_sgMvFastOn = [] { const char* e = og_getenv("OPENGIRL_STATIC_MVFAST"); return !(e && e[0] == '0'); }();
void SceneGraph::noteSelMoved(uint32_t objectId, SceneObject& obj) {
    if (obj.selMoved) return;
    obj.selMoved = true;
    obj.selQ = (uint32_t)_selMoved.size();
    _selMoved.push_back({objectId, &obj});
}
uint32_t SceneGraph::drainSelMoved(uint32_t (*apply)(uint32_t, uint32_t, const float[3], void*), void* user) {
    uint32_t applied = 0;
    size_t keep = 0;
    const bool tdEmpty = g_sgMvFastOn && _transformsDirty.empty();
    for (size_t i = 0; i < _selMoved.size(); ++i) {
        const SelMv e = _selMoved[i];
        SceneObject* op = e.obj;
        if (!g_sgMvFastOn) {
            auto it = _objects.find(e.id);
            op = it == _objects.end() ? nullptr : &it->second;
        }
        if (!op || !op->selMoved) continue;                             // gone (entry nulled at the erase), or already taken
        SceneObject& obj = *op;
        if (obj.draws.empty()) { obj.selMoved = false; continue; }
        if (tdEmpty || _transformsDirty.count(e.id) == 0) {             // committed == draws: take it, done
            obj.selMoved = false;
            obj.slHint = apply(e.id, g_sgMvFastOn ? obj.slHint : 0u, obj.draws.front().worldCenter, user);
            ++applied;
            continue;
        }
        obj.selQ = (uint32_t)keep;
        _selMoved[keep++] = e;                                          // commit() has not patched it yet: stay queued
        if (obj.committedIdx.size() != obj.draws.size()) continue;     // not (validly) committed: nothing drawn to mirror
        const auto [isTrans, cidx] = obj.committedIdx.front();
        const auto& list = isTrans ? _committedTransparent : _committedOpaque;
        if (cidx >= list.size()) continue;
        obj.slHint = apply(e.id, g_sgMvFastOn ? obj.slHint : 0u, list[cidx].worldCenter, user);
        ++applied;
    }
    _selMoved.resize(keep);
    return applied;
}
// [MB5 MVFAST] an object leaving _objects takes its queue entry with it (the entry holds the node's address).
void SceneGraph::dropSelMoved(SceneObject& obj) {
    if (!obj.selMoved) return;
    if (obj.selQ < _selMoved.size() && _selMoved[obj.selQ].obj == &obj) _selMoved[obj.selQ].obj = nullptr;
    else for (SelMv& e : _selMoved) if (e.obj == &obj) e.obj = nullptr;   // never expected; kept exact rather than fast
    obj.selMoved = false;
}

void SceneGraph::updateTransform(uint32_t objectId, const float modelMatrix[16]) {
    auto it = _objects.find(objectId);
    if (it == _objects.end()) return;
    if (!it->second.draws.empty() &&   /* [MB5 CERTV A2, THROWAWAY] */
        std::memcmp(it->second.draws.front().modelMatrix, modelMatrix, 16 * sizeof(float)) != 0)
        sgCertvXfHit(objectId);
    if (sgCentreMoves(it->second, modelMatrix)) noteSelMoved(objectId, it->second);   /* [MOVEFIX] */
    if (g_sgCertvXfOn && sgCvCentreDiffers(it->second, modelMatrix + 12)) sgCvW(it->second, 1);   /* [MB5 CERTV B, THROWAWAY] */

    for (auto& draw : it->second.draws) {
        memcpy(draw.modelMatrix, modelMatrix, 16 * sizeof(float));
        // Update worldCenter from model matrix translation (column 3)
        draw.worldCenter[0] = modelMatrix[12];
        draw.worldCenter[1] = modelMatrix[13];
        draw.worldCenter[2] = modelMatrix[14];
    }
    _transformsDirty.insert(objectId);
}

bool SceneGraph::getObjectTransform(uint32_t objectId, float modelMatrixOut[16]) const {
    auto it = _objects.find(objectId);
    if (it == _objects.end() || it->second.draws.empty() || !modelMatrixOut) return false;
    memcpy(modelMatrixOut, it->second.draws.front().modelMatrix, 16 * sizeof(float));
    return true;
}

void SceneGraph::updateTransformsBatch(const uint32_t* objectIds,
                                       const float* matrices, uint32_t count) {
    // Loop the single-object primitive so the committed state (draw modelMatrix
    // + worldCenter + _transformsDirty membership) is provably identical to N
    // updateTransform() calls (Stage 2 batch-FFI parity anchor). Index i's
    // matrix is matrices + i*16.
    for (uint32_t i = 0; i < count; ++i) {
        updateTransform(objectIds[i], matrices + static_cast<size_t>(i) * 16);
    }
}

uint32_t SceneGraph::updateTransformsFromLookupIfChanged(
    const uint32_t* objectIds, uint32_t count, TransformLookup lookup,
    uint32_t* missingOut, uint32_t* committedDirectOut,
    uint32_t* deferredOut) {
    uint32_t changed = 0;
    uint32_t missing = 0;
    uint32_t committedDirect = 0;
    uint32_t deferred = 0;
    for (uint32_t i = 0; i < count; ++i) {
        const float* modelMatrix = lookup ? lookup(objectIds[i]) : nullptr;
        if (!modelMatrix) {
            ++missing;
            continue;
        }
        auto it = _objects.find(objectIds[i]);
        if (it == _objects.end() || it->second.draws.empty()) {
            ++missing;
            continue;
        }
        // Preserve the old tick's exact comparator: getObjectTransform read the
        // first draw and the caller compared all 64 matrix bytes.
        if (std::memcmp(it->second.draws.front().modelMatrix, modelMatrix,
                        16 * sizeof(float)) == 0) {
            continue;
        }
        sgCertvXfHit(objectIds[i]);   /* [MB5 CERTV A2, THROWAWAY] */
        SceneObject& obj = it->second;
        if (sgCentreMoves(obj, modelMatrix)) noteSelMoved(objectIds[i], obj);   /* [MOVEFIX] before the writes below */
        bool direct = _committed && !_sortDirty
                   && obj.committedIdx.size() == obj.draws.size();
        // Validate the entire mapping before writing either list. A stale index
        // falls back to the existing transform-only commit path; never partly
        // publish one object.
        if (direct) {
            for (const auto& slot : obj.committedIdx) {
                const auto& list = slot.first ? _committedTransparent : _committedOpaque;
                if (slot.second >= list.size()) { direct = false; break; }
            }
        }
        if (g_sgCertvXfOn) {   /* [MB5 CERTV B, THROWAWAY] */
            if (sgCvCentreDiffers(obj, modelMatrix + 12)) sgCvW(obj, direct ? 3 : 2);
            if (direct) { obj.cvCF = g_sgCvF; obj.cvCPath = 3; }
        }
        for (size_t face = 0; face < obj.draws.size(); ++face) {
            auto& draw = obj.draws[face];
            std::memcpy(draw.modelMatrix, modelMatrix, 16 * sizeof(float));
            draw.worldCenter[0] = modelMatrix[12];
            draw.worldCenter[1] = modelMatrix[13];
            draw.worldCenter[2] = modelMatrix[14];
            if (direct) {
                const auto [isTrans, cidx] = obj.committedIdx[face];
                auto& committedDraw =
                    (isTrans ? _committedTransparent : _committedOpaque)[cidx];
                std::memcpy(committedDraw.modelMatrix, modelMatrix, 16 * sizeof(float));
                committedDraw.worldCenter[0] = modelMatrix[12];
                committedDraw.worldCenter[1] = modelMatrix[13];
                committedDraw.worldCenter[2] = modelMatrix[14];
            }
        }
        if (direct) {
            _directCommitDirty = true;
            ++committedDirect;
        } else {
            _transformsDirty.insert(objectIds[i]);
            ++deferred;
        }
        ++changed;
    }
    if (missingOut) *missingOut = missing;
    if (committedDirectOut) *committedDirectOut = committedDirect;
    if (deferredOut) *deferredOut = deferred;
    return changed;
}

void SceneGraph::updateMaterial(uint32_t objectId, uint32_t faceIndex, MaterialHandle material) {
    auto it = _objects.find(objectId);
    if (it == _objects.end()) return;
    if (faceIndex >= static_cast<uint32_t>(it->second.draws.size())) return;

    it->second.draws[faceIndex].material = material;
    _sortDirty = true;  // material change affects sort order
}

void SceneGraph::remove(uint32_t objectId) {
    auto it = _objects.find(objectId);
    if (it != _objects.end()) dropSelMoved(it->second);   /* [MB5 MVFAST] before the node goes */
    if (_objects.erase(objectId)) {
        sgCvRemoved(objectId);   /* [MB5 CERTV B, THROWAWAY] */
        _sortDirty = true;
        _transformsDirty.erase(objectId);
    }
}

uint32_t SceneGraph::snapshotCommittedSkinnedBodyAvatarIds(uint32_t* out, uint32_t cap) const {
    uint32_t n = 0;
    for (const auto& entry : _committedSkinnedDrawParts) {
        if (out && n < cap) out[n] = entry.first;
        ++n;
    }
    return n;
}

uint32_t SceneGraph::committedSkinnedDrawParts(uint32_t avatarId) const {
    const auto it = _committedSkinnedDrawParts.find(avatarId);
    return it == _committedSkinnedDrawParts.end() ? 0 : it->second;
}

// [MUDDY ORACLE v2] print-only: the commit loop's minimum-ready clauses (commit(),
// the committedSkinnedDrawParts count) restated per registered face. Census only.
void SceneGraph::skinnedFaceReasons(uint32_t avatarId, bool (*paletteReady)(uint32_t),
                                    uint32_t out[8]) const {
    for (int i = 0; i < 8; ++i) out[i] = 0;
    const auto it = _skinnedObjects.find(avatarId);
    if (it == _skinnedObjects.end()) return;
    const SkinnedAvatar& avatar = it->second;
    const bool avatarJoints = !avatar.jointData.empty() && avatar.jointCount > 0;
    std::unordered_set<uint32_t> parts;
    for (const auto& mesh : avatar.meshes) {
        const SkinnedDrawCommand& d = mesh.draw;
        const bool pal = mesh.paletteId > 0 ? (paletteReady && paletteReady(mesh.paletteId)) : avatarJoints;
        if (!mesh.diagnosticHighlight && mesh.attributionId != avatarId) parts.insert(mesh.attributionId);
        if (!pal) ++out[3];
        else if (d.vertexBuffer == INVALID_BUFFER) ++out[4];
        else if (d.indexBuffer == INVALID_BUFFER) ++out[5];
        else if (d.indexCount == 0) ++out[6];
        else if (mesh.diagnosticHighlight) ++out[2];
        else if (mesh.attributionId == avatarId) ++out[1];
        else ++out[0];
    }
    out[7] = static_cast<uint32_t>(parts.size());
}

uint32_t SceneGraph::snapshotCommittedSkinnedAvatarIds(uint32_t* out,
                                                        uint32_t cap) const {
    const uint32_t total = static_cast<uint32_t>(_committedSkinnedAvatarIds.size());
    if (!out || cap == 0) return total;
    const uint32_t n = total < cap ? total : cap;
    for (uint32_t i = 0; i < n; ++i) out[i] = _committedSkinnedAvatarIds[i];
    return total;
}

uint32_t SceneGraph::snapshotCommittedSkinnedHighlightAvatarIds(
        uint32_t* out, uint32_t cap) const {
    const uint32_t total =
        static_cast<uint32_t>(_committedSkinnedHighlightAvatarIds.size());
    if (!out || cap == 0) return total;
    const uint32_t n = total < cap ? total : cap;
    for (uint32_t i = 0; i < n; ++i)
        out[i] = _committedSkinnedHighlightAvatarIds[i];
    return total;
}

// --- Skinned avatars ---

bool SceneGraph::addSkinned(uint32_t avatarId, uint32_t meshId, const SkinnedDrawCommand* cmd) {
    if (!cmd) return false;

    SkinnedAvatar& avatar = _skinnedObjects[avatarId];
    avatar.avatarId = avatarId;

    // Check if this meshId already exists — replace if so
    for (auto& mesh : avatar.meshes) {
        if (mesh.meshId == meshId) {
            mesh.draw = *cmd;
            mesh.draw.jointMatrices = nullptr;  // engine owns joint data
            mesh.attributionId = avatarId;
            _sortDirty = true;
            _skinnedDirty = true;
            return true;
        }
    }

    // New mesh
    SkinnedMesh mesh;
    mesh.meshId = meshId;
    mesh.attributionId = avatarId;
    mesh.draw = *cmd;
    mesh.draw.jointMatrices = nullptr;  // engine owns joint data
    avatar.meshes.push_back(mesh);

    _sortDirty = true;
    _skinnedDirty = true;
    return true;
}

void SceneGraph::updateSkinnedTransform(uint32_t avatarId, const float modelMatrix[16]) {
    auto it = _skinnedObjects.find(avatarId);
    if (it == _skinnedObjects.end()) return;

    memcpy(it->second.rootTransform, modelMatrix, 16 * sizeof(float));
    for (auto& mesh : it->second.meshes) {
        memcpy(mesh.draw.modelMatrix, modelMatrix, 16 * sizeof(float));
        if (mesh.diagnosticHighlight) {
            mesh.draw.modelMatrix[12] += _skinnedHighlightBias[0];
            mesh.draw.modelMatrix[13] += _skinnedHighlightBias[1];
            mesh.draw.modelMatrix[14] += _skinnedHighlightBias[2];
        }
    }
    _skinnedDirty = true;
}

// [PETROOT] P1 FIX (lane-PET-B, 2026-11-07): the follow tick's per-frame pet-root writer. It compares against the
// LIVE record, the root and every mesh matrix (a same-frame re-add resets the mesh matrices from its command), so it
// writes whenever anything earlier in the frame left a different value, and an equal frame touches nothing
// (no _skinnedDirty). A highlighted mesh carries a bias, so it always counts as different (diagnostic only).
bool SceneGraph::updateSkinnedTransformIfChanged(uint32_t avatarId, const float modelMatrix[16]) {
    auto it = _skinnedObjects.find(avatarId);
    if (it == _skinnedObjects.end()) return false;
    bool same = memcmp(it->second.rootTransform, modelMatrix, 16 * sizeof(float)) == 0;
    for (const auto& mesh : it->second.meshes) {
        if (!same) break;
        if (mesh.diagnosticHighlight || memcmp(mesh.draw.modelMatrix, modelMatrix, 16 * sizeof(float)) != 0)
            same = false;
    }
    if (same) return false;
    updateSkinnedTransform(avatarId, modelMatrix);
    return true;
}

void SceneGraph::updateSkinnedMeshTransform(uint32_t avatarId, uint32_t meshId, const float modelMatrix[16]) {
    auto it = _skinnedObjects.find(avatarId);
    if (it == _skinnedObjects.end()) return;

    bool updated = false;
    for (auto& mesh : it->second.meshes) {
        if (mesh.meshId == meshId) {
            memcpy(mesh.draw.modelMatrix, modelMatrix, 16 * sizeof(float));
            if (mesh.diagnosticHighlight) {
                mesh.draw.modelMatrix[12] += _skinnedHighlightBias[0];
                mesh.draw.modelMatrix[13] += _skinnedHighlightBias[1];
                mesh.draw.modelMatrix[14] += _skinnedHighlightBias[2];
            }
            updated = true;
        }
    }
    if (updated) _skinnedDirty = true;
}

void SceneGraph::setSkinnedHighlightBias(const float bias[3]) {
    if (!bias) return;
    const float dx = bias[0] - _skinnedHighlightBias[0];
    const float dy = bias[1] - _skinnedHighlightBias[1];
    const float dz = bias[2] - _skinnedHighlightBias[2];
    if (dx == 0.0f && dy == 0.0f && dz == 0.0f) return;
    _skinnedHighlightBias[0] = bias[0];
    _skinnedHighlightBias[1] = bias[1];
    _skinnedHighlightBias[2] = bias[2];
    bool changed = false;
    for (auto& avatar : _skinnedObjects) {
        for (auto& mesh : avatar.second.meshes) {
            if (!mesh.diagnosticHighlight) continue;
            mesh.draw.modelMatrix[12] += dx;
            mesh.draw.modelMatrix[13] += dy;
            mesh.draw.modelMatrix[14] += dz;
            changed = true;
        }
    }
    if (changed) _skinnedDirty = true;
}

void SceneGraph::updateJoints(uint32_t avatarId, const float* jointMatrices, uint32_t jointCount) {
    if (!jointMatrices || jointCount == 0) return;

    auto it = _skinnedObjects.find(avatarId);
    if (it == _skinnedObjects.end()) return;

    auto& avatar = it->second;
    avatar.jointCount = jointCount;
    avatar.jointData.resize(static_cast<size_t>(jointCount) * 16);
    memcpy(avatar.jointData.data(), jointMatrices, static_cast<size_t>(jointCount) * 16 * sizeof(float));
    _skinnedDirty = true;  // pointer may change if vector reallocates
}

bool SceneGraph::addSkinnedWithPalette(uint32_t avatarId, uint32_t meshId,
                                       const SkinnedDrawCommand* cmd, uint32_t paletteId,
                                       uint32_t hoverHash, uint32_t attributionId,
                                       bool diagnosticHighlight) {
    if (!cmd) return false;

    SkinnedAvatar& avatar = _skinnedObjects[avatarId];
    avatar.avatarId = avatarId;
    const uint32_t effectiveAttributionId = attributionId ? attributionId : avatarId;

    // Check if this meshId already exists — replace if so.
    // A3 retention: only flip the dirty flags when the inputs ACTUALLY changed.
    // The C++ retained add re-registers every visible avatar on every cache-MISS
    // frame; if an unchanged mesh still set _skinnedDirty, commit() would rebuild
    // the committed skinned lists every frame and the retained-cache win would
    // evaporate. Pose-only animation flows through the palette SSBO (updatePalette,
    // in-place) and does NOT come through here, so an unchanged (memcmp-equal) draw
    // + same paletteId + same hoverHash is a true no-op.
    for (auto& mesh : avatar.meshes) {
        if (mesh.meshId == meshId && mesh.diagnosticHighlight == diagnosticHighlight) {
            SkinnedDrawCommand newDraw = *cmd;
            newDraw.jointMatrices = nullptr;  // engine manages via palette
            if (diagnosticHighlight) {
                newDraw.modelMatrix[12] += _skinnedHighlightBias[0];
                newDraw.modelMatrix[13] += _skinnedHighlightBias[1];
                newDraw.modelMatrix[14] += _skinnedHighlightBias[2];
            }
            const bool changed =
                mesh.paletteId != paletteId ||
                mesh.hoverHash != hoverHash ||
                mesh.attributionId != effectiveAttributionId ||
                memcmp(&mesh.draw, &newDraw, sizeof(SkinnedDrawCommand)) != 0;
            if (changed) {
                mesh.draw = newDraw;
                mesh.paletteId = paletteId;
                mesh.hoverHash = hoverHash;
                mesh.attributionId = effectiveAttributionId;
                _sortDirty = true;
                _skinnedDirty = true;
            }
            return true;
        }
    }

    // New mesh
    SkinnedMesh mesh;
    mesh.meshId = meshId;
    mesh.diagnosticHighlight = diagnosticHighlight;
    mesh.draw = *cmd;
    mesh.draw.jointMatrices = nullptr;
    if (diagnosticHighlight) {
        mesh.draw.modelMatrix[12] += _skinnedHighlightBias[0];
        mesh.draw.modelMatrix[13] += _skinnedHighlightBias[1];
        mesh.draw.modelMatrix[14] += _skinnedHighlightBias[2];
    }
    mesh.paletteId = paletteId;
    mesh.hoverHash = hoverHash;
    mesh.attributionId = effectiveAttributionId;
    avatar.meshes.push_back(mesh);

    _sortDirty = true;
    _skinnedDirty = true;
    return true;
}

bool SceneGraph::hasReadySkinnedRange(uint32_t avatarId, uint32_t meshIdBase,
                                      uint32_t meshIdCount, uint32_t expectedDrawCount,
                                      uint32_t attributionId,
                                      uint64_t excludedMaterial,
                                      const PaletteManager* paletteManager) const {
    if (meshIdCount == 0 || expectedDrawCount == 0 || !paletteManager) return false;
    auto ait = _skinnedObjects.find(avatarId);
    if (ait == _skinnedObjects.end()) return false;

    uint32_t readyDrawCount = 0;
    for (const SkinnedMesh& mesh : ait->second.meshes) {
        if (mesh.diagnosticHighlight || mesh.attributionId != attributionId) continue;
        // Difference form avoids overflow in meshIdBase + meshIdCount.
        if (mesh.meshId < meshIdBase || mesh.meshId - meshIdBase >= meshIdCount) continue;
        const SkinnedDrawCommand& sdc = mesh.draw;
        const float* joints = mesh.paletteId > 0
            ? paletteManager->getPalettePtr(mesh.paletteId)
            : (ait->second.jointData.empty() ? nullptr : ait->second.jointData.data());
        const uint32_t jointCount = mesh.paletteId > 0
            ? paletteManager->getJointCount(mesh.paletteId)
            : ait->second.jointCount;
        if (joints != nullptr && jointCount > 0
            && sdc.vertexBuffer != INVALID_BUFFER
            && sdc.indexBuffer != INVALID_BUFFER
            && sdc.indexCount > 0
            && sdc.material != 0
            && static_cast<uint64_t>(sdc.material) != excludedMaterial) {
            ++readyDrawCount;
        } else {
            return false;
        }
    }
    return readyDrawCount == expectedDrawCount;
}

void SceneGraph::removeSkinned(uint32_t avatarId) {
    if (_skinnedObjects.erase(avatarId)) {
        _sortDirty = true;
        _skinnedDirty = true;
    }
}

void SceneGraph::removeSkinnedMeshRange(uint32_t avatarId, uint32_t meshIdBase, uint32_t count) {
    // Stale-emit-shape purge (2026-06-13, the split-era "exploding avatar"):
    // skinned records key by meshId = objLID*256 + faceIdx. When an object's
    // emit shape flips PER-FACE -> SINGLE (LOD ladder / tier demote changes
    // mRanges), the single emit replaces face 0 only — faces 1..N stayed
    // committed FOREVER and double-drew stale geometry/poses over the fresh
    // draw ([SkinFlap] 26<->168 fingerprint; retained frames broken, rebuild
    // frames correct). Callers purge [meshIdBase, meshIdBase+count) BEFORE
    // re-adding an object's skinned draws, making every re-emit authoritative
    // for its whole meshId range.
    auto it = _skinnedObjects.find(avatarId);
    if (it == _skinnedObjects.end()) return;
    auto& meshes = it->second.meshes;
    const uint32_t lo = meshIdBase, hi = meshIdBase + count;
    size_t before = meshes.size();
    meshes.erase(std::remove_if(meshes.begin(), meshes.end(),
                     [lo, hi](const SkinnedMesh& m) {
                         return m.meshId >= lo && m.meshId < hi;
                     }),
                 meshes.end());
    if (meshes.size() != before) {
        _sortDirty = true;
        _skinnedDirty = true;
    }
}

uint32_t SceneGraph::removeSkinnedByBuffer(BufferHandle old_vb, BufferHandle old_ib,
                                           std::vector<uint32_t>* touchedAvatarsOut) {
    // Stage-4 freed-buffer FIX (2026-06-21). The LOD-swap reconciler + warm-release free
    // the old main-slot GPU buffers (FIF-deferred), but a SKINNED-committed draw can keep
    // referencing the now-freed handle past the FIF horizon (off-frustum membership gap +
    // memcmp-equal commit-skip + zero-emit held avatars — see the fix memo). The OBVIOUS
    // patch (repoint draw.vertexBuffer/indexBuffer in place) is FATAL: the old LOD's
    // firstIndex/indexCount against the new smaller buffer = OOB GPU index fetch =
    // device-lost, AND oracle-green-while-faulting. The engine cannot reconstruct the new
    // per-face range (emit-slot != geometry-face-index), so REMOVAL is the only safe fix:
    // erase the stale records ⇒ _skinnedDirty ⇒ commit rebuilds clean; Haskell re-dispatches
    // the erased avatars' draws fresh. Handle-keyed ⇒ frustum-independent.
    uint32_t erasedTotal = 0;
    for (auto& kv : _skinnedObjects) {
        auto& meshes = kv.second.meshes;
        const size_t before = meshes.size();
        meshes.erase(std::remove_if(meshes.begin(), meshes.end(),
                         [old_vb, old_ib](const SkinnedMesh& m) {
                             // Match a NON-INVALID retired handle only — INVALID_BUFFER must
                             // never match (an empty/placeholder draw would be wrongly erased).
                             return (old_vb != INVALID_BUFFER && m.draw.vertexBuffer == old_vb)
                                 || (old_ib != INVALID_BUFFER && m.draw.indexBuffer  == old_ib);
                         }),
                     meshes.end());
        const size_t erased = before - meshes.size();
        if (erased > 0) {
            erasedTotal += static_cast<uint32_t>(erased);
            if (touchedAvatarsOut) touchedAvatarsOut->push_back(kv.first);
        }
    }
    if (erasedTotal > 0) {
        _skinnedDirty = true;
        _sortDirty = true;
    }
    return erasedTotal;
}

uint32_t SceneGraph::removeNonRiggedByBuffer(BufferHandle old_vb, BufferHandle old_ib,
                                             std::vector<uint32_t>* touchedLidsOut) {
    // Stage-4 freed-buffer FIX (2026-06-21) — NON-RIGGED sibling of removeSkinnedByBuffer.
    // The oracle HALTed on lane=1 (non-rigged transparent) @frame 14656: a committed
    // non-rigged draw kept naming a buffer freed at a generic release site (warm-release /
    // tier-finalize demote / TP force-finalize). Those sites set no _sortDirty edge in the
    // default lane, so commit() never rebuilds and the stale handle survives in
    // _committedOpaque/_committedTransparent = latent device-lost. ERASE the whole object
    // (mirrors remove() @96-101) whenever ANY of its draws still names a non-INVALID retired
    // handle — frustum-independent (covers off-frustum KEPT objects the visible-scan fan
    // misses) ⇒ _sortDirty ⇒ commit() FULL-REBUILDs the committed lists + their lock-step
    // hover-hash arrays clean; Haskell re-dispatches the touched LIDs (drainNonRiggedRedispatch
    // → evictDelta). In-place handle-repoint is FATAL (coarser LOD = fewer indices → OOB GPU
    // index fetch, oracle-invisible) — same rationale as removeSkinnedByBuffer @255-264.
    // Render-thread only (same retire chokepoints as the skinned remove).
    if (old_vb == INVALID_BUFFER && old_ib == INVALID_BUFFER) return 0;
    uint32_t erasedTotal = 0;
    for (auto it = _objects.begin(); it != _objects.end(); ) {
        const SceneObject& obj = it->second;
        bool match = false;
        for (const auto& draw : obj.draws) {
            // Match a NON-INVALID retired handle only — INVALID_BUFFER must never match
            // (a placeholder / not-yet-uploaded draw would be wrongly erased).
            if ((old_vb != INVALID_BUFFER && draw.vertexBuffer == old_vb)
             || (old_ib != INVALID_BUFFER && draw.indexBuffer  == old_ib)) {
                match = true;
                break;
            }
        }
        if (match) {
            if (touchedLidsOut) touchedLidsOut->push_back(it->first);
            _transformsDirty.erase(it->first);  // mirror remove():99
            sgCvRemoved(it->first);             /* [MB5 CERTV B, THROWAWAY] */
            dropSelMoved(it->second);           /* [MB5 MVFAST] before the node goes */
            it = _objects.erase(it);            // unordered_map: erase returns next valid it
            ++erasedTotal;
        } else {
            ++it;
        }
    }
    if (erasedTotal > 0) _sortDirty = true;
    return erasedTotal;
}

// --- Frame control ---

void SceneGraph::setActive(bool active) {
    if (_active && !active) {
        // Transitioning to inactive: invalidate committed state so
        // re-activation forces a full rebuild.
        _committed = false;
    }
    _active = active;
}

void SceneGraph::clear() {
    _objects.clear();
    _skinnedObjects.clear();
    _sortDirty = false;
    _transformsDirty.clear();
    _selMoved.clear();
    _directCommitDirty = false;
    _skinnedDirty = false;
    // Clear committed lists
    _committedOpaque.clear();
    _committedTransparent.clear();
    _committedOpaqueHashes.clear();
    _committedTransparentHashes.clear();
    _committedOpaqueLids.clear();        // [BLINKSET]
    _committedTransparentLids.clear();   // [BLINKSET]
    _committedSkinnedOpaque.clear();
    _committedSkinnedTransparent.clear();
    _committedSkinnedOpaqueHashes.clear();
    _committedSkinnedTransparentHashes.clear();
    _committedSkinnedOpaqueLids.clear();
    _committedSkinnedTransparentLids.clear();
    _committedSkinnedAvatarIds.clear();
    _committedSkinnedDrawParts.clear();
    _committedSkinnedHighlightAvatarIds.clear();
    _committed = false;
    _commitDirty = false;
}

void SceneGraph::commit(
    const float /*cameraPos*/[3],
    const PaletteManager* paletteManager
) {
    if (!_active) return;

    // A direct attachment-follow publication changed committed matrices before
    // this call. Carry that signal exactly as the transform-only arm would.
    _commitDirty = _directCommitDirty;

    // =====================================================================
    // Non-skinned objects: three paths
    // =====================================================================

    if (g_sgCertvXfOn) {   /* [MB5 CERTV B, THROWAWAY] this commit's path + frame */
        g_sgCvCommitF = g_sgCvF;
        g_sgCvCommitPath = (!_sortDirty && _transformsDirty.empty() && _committed) ? 0 : (!_sortDirty && _committed) ? 1 : 2;
        if (g_sgCvCommitPath == 2) ++g_sgCvRebuilds;
    }
    // [MB5 C1FIX lane M 10-09] A dirty object whose tracked indices are stale (committedIdx.size() != draws.size(), or an index
    // past its list) cannot be patched in place; it used to be skipped while _transformsDirty was still cleared below, so its
    // committed copy kept the old transform until some later full rebuild. Now it escalates THIS commit to the full rebuild,
    // which re-derives every committed draw from draws[] (any partial patch before it is overwritten). Default ON;
    // OPENGIRL_C1FIX=0 opts out (the skip as before). PIN_RENDER (commit's own thread).
    bool fullRebuild = _sortDirty || !_committed;
    bool c1Escalated = false;
    uint32_t c1NegId = 0;
    if (!fullRebuild && !_transformsDirty.empty()) {
        // TRANSFORM-ONLY: update committed lists in-place at tracked indices.
        // O(dirty_count) — typically ~100 angVel objects on walking frames.
        _commitDirty = true;
        bool negctl = sgC1NegctlDue();   /* [MB5 C1FIX NEGCTL, THROWAWAY, census env] */
        for (uint32_t dirtyId : _transformsDirty) {
            auto it = _objects.find(dirtyId);
            if (it == _objects.end()) continue;
            auto& obj = it->second;
            size_t n = obj.draws.size();
            bool stale = obj.committedIdx.size() != n;
            if (negctl && !stale && n != 0 && c1Mismatch(obj) != 0) {
                negctl = false; g_sgC1NegArmed = false; stale = true; c1NegId = dirtyId; c1NegOld(obj);
            }
            for (size_t i = 0; i < n && !stale && g_sgC1FixOn; i++) {
                auto [isTrans, cidx] = obj.committedIdx[i];
                if (cidx >= (isTrans ? _committedTransparent : _committedOpaque).size()) stale = true;
            }
            if (stale) {
                if (g_sgCertvXfOn) { ++obj.cvC1Skip; obj.cvC1SkipF = g_sgCvF; ++g_sgCvC1SkipTot; }   /* [MB5 CERTV B, THROWAWAY] */
                if (g_sgC1FixOn) { fullRebuild = true; c1Escalated = true; break; }
                continue;
            }
            if (g_sgCertvXfOn) { obj.cvCF = g_sgCvF; obj.cvCPath = 1; }     /* [MB5 CERTV B, THROWAWAY] */
            for (size_t i = 0; i < n; i++) {
                auto [isTrans, cidx] = obj.committedIdx[i];
                auto& list = isTrans ? _committedTransparent : _committedOpaque;
                if (cidx >= list.size()) continue;  // safety (only the OPENGIRL_C1FIX=0 opt-out reaches it)
                memcpy(list[cidx].modelMatrix, obj.draws[i].modelMatrix, 16 * sizeof(float));
                list[cidx].worldCenter[0] = obj.draws[i].worldCenter[0];
                list[cidx].worldCenter[1] = obj.draws[i].worldCenter[1];
                list[cidx].worldCenter[2] = obj.draws[i].worldCenter[2];
            }
        }
        if (negctl) ++g_sgC1NegNoCand;   /* [MB5 C1FIX NEGCTL, THROWAWAY]: armed, no forced case this commit */
    }
    const auto c1T0 = std::chrono::steady_clock::now();
    if (c1Escalated && g_sgCertvXfOn) { g_sgCvCommitPath = 2; ++g_sgCvRebuilds; }   /* [MB5 CERTV B, THROWAWAY] */
    if (fullRebuild) {
        // FULL REBUILD: sort dirty, first commit, or [C1FIX] a stale-tracked dirty object.
        _commitDirty = true;
        _committedOpaque.clear();
        _committedTransparent.clear();
        // A3 non-rigged retain: the parallel hover-hash lists are rebuilt in
        // lock-step with the draw lists below (1:1 per emitted draw) so the
        // retained non-rigged render path can keep object-picking alive.
        _committedOpaqueHashes.clear();
        _committedTransparentHashes.clear();
        _committedOpaqueLids.clear();        // [BLINKSET] lock-step with the hash arrays
        _committedTransparentLids.clear();   // [BLINKSET]

        // Iterate objects in sorted objectId order for deterministic draw
        // submission. unordered_map iteration is hash-bucket order which
        // differs from the old Haskell Map.toList (ascending localID) path.
        // Different draw order causes z-fighting on coplanar surfaces.
        // Sorting ~2000 uint32_ts costs ~0.02ms — only on full rebuild.
        std::vector<uint32_t> sortedIds;
        sortedIds.reserve(_objects.size());
        for (const auto& [id, _] : _objects)
            sortedIds.push_back(id);
        std::sort(sortedIds.begin(), sortedIds.end());

        for (uint32_t id : sortedIds) {
            auto& obj = _objects[id];
            if (g_sgCertvXfOn) { obj.cvCF = g_sgCvF; obj.cvCPath = 2; }   /* [MB5 CERTV B, THROWAWAY] */
            obj.committedIdx.resize(obj.draws.size());
            for (size_t i = 0; i < obj.draws.size(); i++) {
                const auto& draw = obj.draws[i];
                if (draw.renderLayer == RenderLayer::Transparent) {
                    obj.committedIdx[i] = {true, static_cast<uint32_t>(_committedTransparent.size())};
                    _committedTransparent.push_back(draw);
                    _committedTransparentHashes.push_back(obj.hoverHash);
                    _committedTransparentLids.push_back(id);   // [BLINKSET]
                } else {
                    obj.committedIdx[i] = {false, static_cast<uint32_t>(_committedOpaque.size())};
                    _committedOpaque.push_back(draw);
                    _committedOpaqueHashes.push_back(obj.hoverHash);
                    _committedOpaqueLids.push_back(id);        // [BLINKSET]
                }
            }
        }
    }
    if (c1Escalated) {   /* [MB5 C1FIX] escalations + their full-rebuild ms (Envy (iii)); the counters are a few adds */
        ++g_sgC1Esc;
        g_sgC1EscMs += std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - c1T0).count();
    }
    if (g_sgCertvXfOn) c1PostCheck(c1NegId);   /* [MB5 C1FIX C1a + NEGCTL newMis, THROWAWAY]: before _transformsDirty clears */

    // =====================================================================
    // Skinned objects: rebuild when dirty, skip when clean.
    // Only ~200 draws — fast even on full rebuild.
    // PaletteManager pointers are stable (heap-allocated, updated in-place),
    // so committed list pointers remain valid across palette updates.
    // =====================================================================

    _lastSkinnedCommitMs = 0.0f;  // clean-skip frames read 0 in the STAGE0 attr
    const auto skCommitT0 = std::chrono::steady_clock::now();
    if (_skinnedDirty || _sortDirty || !_committed) {
        _commitDirty = true;
        _committedSkinnedOpaque.clear();
        _committedSkinnedTransparent.clear();
        _committedSkinnedOpaqueHashes.clear();
        _committedSkinnedTransparentHashes.clear();
        _committedSkinnedOpaqueLids.clear();
        _committedSkinnedTransparentLids.clear();
        _committedSkinnedAvatarIds.clear();
        _committedSkinnedDrawParts.clear();
        _committedSkinnedHighlightAvatarIds.clear();
        // [SkinFlap] guilt-class counters (2026-06-13 oscillation triage): split the
        // null-palette commits into their causes. Read by the vk_engine probe print.
        _commitPidOk = _commitPidDead = _commitPidZero = 0;

        // 2026-07-03 BLINK FIX (threading-hazards memo hardening item (b)): the
        // skinned commit iterated _skinnedObjects in unordered_map order, which
        // RESHUFFLES whenever the map mutates (eviction-thrash removes + re-adds
        // churn it every frame at pressure). Club crowds stack dancers at
        // IDENTICAL positions; superimposed same-depth skinned geometry resolves
        // its z-fight by SUBMISSION ORDER — so the visible winner ALTERNATED
        // per frame = yeuph's complementary-set blinking (still-camera-proof,
        // membership stable at every stage). Sort by avatarId like the
        // non-rigged commit sorts by objectId (:407-416) — deterministic order
        // ⇒ one stable winner regardless of map churn.
        std::vector<uint32_t> sortedAvIds;
        sortedAvIds.reserve(_skinnedObjects.size());
        for (const auto& [sid, _] : _skinnedObjects)
            sortedAvIds.push_back(sid);
        std::sort(sortedAvIds.begin(), sortedAvIds.end());

        for (uint32_t id : sortedAvIds) {
            auto& avatar = _skinnedObjects[id];
            bool avatarHasCommittedDraw = false;
            uint32_t bodyDrawParts = 0;
            bool avatarHasCommittedHighlightDraw = false;
            // Intra-avatar determinism (same fix, layer 2): meshes arrive in
            // add/remove-churn order; same-depth clothing-over-skin ties within
            // ONE avatar need a stable paint order too. meshId is per-part-unique.
            std::stable_sort(avatar.meshes.begin(), avatar.meshes.end(),
                [](const SkinnedMesh& a, const SkinnedMesh& b) {
                    if (a.meshId != b.meshId) return a.meshId < b.meshId;
                    return a.diagnosticHighlight < b.diagnosticHighlight;
                });
            const float* avatarJointPtr = avatar.jointData.empty() ? nullptr : avatar.jointData.data();

            for (const auto& mesh : avatar.meshes) {
                SkinnedDrawCommand sdc = mesh.draw;

                if (mesh.paletteId > 0 && paletteManager) {
                    // PaletteManager: stable pointer enables SSBO dedup.
                    sdc.jointMatrices = paletteManager->getPalettePtr(mesh.paletteId);
                    sdc.jointCount = paletteManager->getJointCount(mesh.paletteId);
                    if (sdc.jointMatrices) _commitPidOk++; else _commitPidDead++;
                } else {
                    // Fallback: avatar-level joint data
                    sdc.jointMatrices = avatarJointPtr;
                    sdc.jointCount = avatar.jointCount;
                    _commitPidZero++;
                }

#ifdef BG_DEV_TOOLS  // [DEVTOOLS] B5 palette dump: dev flavor only (owner ruling 2026-11-10)
                // [PALDUMP] Backwards-head diagnosis 2026-08-21. Every upstream stage
                // (texture entry, asset UVs, asset bind pose, submitted transform) has
                // been cleared, so the remaining suspect is the posed skinning input
                // itself. Writes the index for EVERY skinned mesh, plus the full posed
                // palette + invBind for meshes named in OPENGIRL_PALDUMP_IDS, so the
                // broken heads can be diffed against a correct one joint-by-joint.
                // Diagnostic scaffolding: default-OFF, delete when the bug is closed.
                {
                    static const char* dumpPath = og_getenv("OPENGIRL_PALDUMP_OUT");
                    static const char* dumpIds  = og_getenv("OPENGIRL_PALDUMP_IDS");
                    if (dumpPath) {
                        static FILE* pf = std::fopen(dumpPath, "w");
                        if (pf) {
                            std::fprintf(pf, "IDX av=%u mesh=%u hover=%u pal=%u joints=%u\n",
                                         id, mesh.meshId, mesh.hoverHash,
                                         mesh.paletteId, sdc.jointCount);
                            bool wanted = false;
                            if (dumpIds) {
                                char key[32];
                                std::snprintf(key, sizeof(key), "%u", mesh.meshId);
                                wanted = std::strstr(dumpIds, key) != nullptr;
                                if (!wanted) {
                                    std::snprintf(key, sizeof(key), "%u", mesh.hoverHash);
                                    wanted = std::strstr(dumpIds, key) != nullptr;
                                }
                            }
                            if (wanted && sdc.jointMatrices && sdc.jointCount) {
                                for (uint32_t j = 0; j < sdc.jointCount; ++j) {
                                    std::fprintf(pf, "JM mesh=%u j=%u", mesh.meshId, j);
                                    for (int k = 0; k < 16; ++k)
                                        std::fprintf(pf, " %.6f", sdc.jointMatrices[j * 16 + k]);
                                    std::fprintf(pf, "\n");
                                }
                                if (sdc.invBindMatrices) {
                                    for (uint32_t j = 0; j < sdc.jointCount; ++j) {
                                        std::fprintf(pf, "IB mesh=%u j=%u", mesh.meshId, j);
                                        for (int k = 0; k < 16; ++k)
                                            std::fprintf(pf, " %.6f", sdc.invBindMatrices[j * 16 + k]);
                                        std::fprintf(pf, "\n");
                                    }
                                }
                            }
                            std::fflush(pf);
                        }
                    }
                }
#endif  // BG_DEV_TOOLS

                // Push the hover-hash 1:1 with the SDC so object-picking survives
                // on the retained lane (vk_engine syncs these into the draw-hash
                // arrays that feed picking + the uuidHash SSBO).
                if (sdc.renderLayer == RenderLayer::Transparent) {
                    _committedSkinnedTransparent.push_back(sdc);
                    _committedSkinnedTransparentHashes.push_back(mesh.hoverHash);
                    _committedSkinnedTransparentLids.push_back(mesh.attributionId);
                } else {
                    _committedSkinnedOpaque.push_back(sdc);
                    _committedSkinnedOpaqueHashes.push_back(mesh.hoverHash);
                    _committedSkinnedOpaqueLids.push_back(mesh.attributionId);
                }
                // Structural minimum-ready contract: record only commands which
                // made the committed list with a palette, buffers, and non-zero
                // indices. Absence means the avatar cannot reach a draw call;
                // presence is conservative because later batch/resource limits
                // may still skip it. Deliberately not framebuffer/lighting truth.
                if (sdc.jointMatrices != nullptr && sdc.jointCount > 0
                    && sdc.vertexBuffer != INVALID_BUFFER
                    && sdc.indexBuffer != INVALID_BUFFER
                    && sdc.indexCount > 0) {
                    avatarHasCommittedDraw = true;
                    if (!mesh.diagnosticHighlight && mesh.attributionId != id)
                        ++bodyDrawParts;
                    if (mesh.diagnosticHighlight)
                        avatarHasCommittedHighlightDraw = true;
                }
            }
            if (bodyDrawParts) _committedSkinnedDrawParts.emplace(id, bodyDrawParts);
            if (avatarHasCommittedDraw) _committedSkinnedAvatarIds.push_back(id);
            if (avatarHasCommittedHighlightDraw)
                _committedSkinnedHighlightAvatarIds.push_back(id);
        }
        _skinnedDirty = false;
        _lastSkinnedCommitMs = std::chrono::duration<float, std::milli>(
            std::chrono::steady_clock::now() - skCommitT0).count();
    }
    // else: skinned committed lists already valid

    _sortDirty = false;
    _transformsDirty.clear();
    _directCommitDirty = false;
    _committed = true;
}
