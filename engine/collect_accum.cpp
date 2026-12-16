/* collect_accum.cpp — COLLECT RIP rung 1 (2026-09-04). See collect_accum.h.
 *
 * BIT-EXACT port of app/OpenGirl.hs cshardFoldObj (@9e49d7c1 :2280-2379) plus the
 * S4 sighted-asset substitute (sightedAssetsCached / sightedRawRows :2408-2523).
 * This TU is built with -ffp-contract=off (CMakeLists) so clang's separate
 * mul+add matches GHC's; do NOT add -ffast-math here.
 *
 * Structure (the L2-R1 rail): phase A snapshots the S4 rows to POD under the scene
 * shared_lock (inside scene_referenced_asset_uuids, one chunk at a time) and
 * RELEASES; phase B folds over POD with no lock held (sharded for large batches);
 * phase C merges thread-local accumulators serially. Every lane is a commutative
 * monoid (set union / min / max), so the merge — and the thread count — cannot
 * change the result.
 */
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "collect_accum.h"
#include "job_system.h"

#include <algorithm>
#include <cstdlib>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace {

struct CUuid {
    uint8_t d[16];
    bool operator==(const CUuid& o) const { return std::memcmp(d, o.d, 16) == 0; }
};
struct CUuidHash {
    size_t operator()(const CUuid& u) const {
        uint64_t a, b;
        std::memcpy(&a, u.d, 8);
        std::memcpy(&b, u.d + 8, 8);
        uint64_t h = a ^ (b * 0x9E3779B97F4A7C15ull);
        h ^= h >> 29; h *= 0xBF58476D1CE4E5B9ull; h ^= h >> 32;
        return (size_t)h;
    }
};
struct CSculptKey {
    CUuid id;
    uint8_t type;
    bool operator==(const CSculptKey& o) const { return id == o.id && type == o.type; }
};
struct CSculptKeyHash {
    size_t operator()(const CSculptKey& k) const { return CUuidHash()(k.id) ^ ((size_t)k.type * 0x9E37ull); }
};

inline bool uuidLess(const uint8_t* a, const uint8_t* b) { return std::memcmp(a, b, 16) < 0; }
inline bool uuidNull(const uint8_t* p) {
    uint64_t a, b; std::memcpy(&a, p, 8); std::memcpy(&b, p + 8, 8);
    return (a | b) == 0;
}
/* Viewer.PrimGeom.isLikelyRealUUID: first four bytes not all zero. */
inline bool likelyReal(const uint8_t* p) { return !(p[0] == 0 && p[1] == 0 && p[2] == 0 && p[3] == 0); }

/* LLCommon.UUID.isBakedSentinel: the eleven IMG_USE_BAKED_* sentinels. */
static CUuid g_baked[11];
static bool  g_bakedInit = false;
static int hexNib(char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return c - 'a' + 10;
    if (c >= 'A' && c <= 'F') return c - 'A' + 10;
    return 0;
}
static void parseUuid(const char* s, uint8_t out[16]) {
    int n = 0;
    for (const char* p = s; *p && n < 32; ++p) {
        if (*p == '-') continue;
        int v = hexNib(*p);
        if (n % 2 == 0) out[n / 2] = (uint8_t)(v << 4); else out[n / 2] |= (uint8_t)v;
        ++n;
    }
}
static void bakedInit() {
    if (g_bakedInit) return;
    static const char* kS[11] = {
        "5a9f4a74-30f2-821c-b88d-70499d3e7183",  /* head    */
        "ae2de45c-d252-50b8-5c6e-19f39ce79317",  /* upper   */
        "24daea5f-0539-cfcf-047f-fbc40b2786ba",  /* lower   */
        "52cc6bb6-2ee5-e632-d3ad-50197b1dcb8a",  /* eyes    */
        "43529ce8-7faa-ad92-165a-bc4078371687",  /* skirt   */
        "09aac1fb-6bce-0bee-7d44-caac6dbb6c63",  /* hair    */
        "ff62763f-d60a-9855-890b-0c96f8f8cd98",  /* leftarm */
        "8e915e25-31d1-cc95-ae08-d58a47488251",  /* leftleg */
        "9742065b-19b5-297c-858a-29711d539043",  /* aux1    */
        "03642e83-2bd1-4eb9-34b4-4c47ed586d2d",  /* aux2    */
        "edd51b77-fc10-ce7a-4b3d-011dfc349e4f",  /* aux3    */
    };
    for (int i = 0; i < 11; ++i) parseUuid(kS[i], g_baked[i].d);
    g_bakedInit = true;
}
inline bool bakedSentinel(const uint8_t* p) {
    for (int i = 0; i < 11; ++i) if (std::memcmp(p, g_baked[i].d, 16) == 0) return true;
    return false;
}
/* cshardFoldObj `admit`: non-null && isLikelyRealUUID && !isBakedSentinel. */
inline bool admit(const uint8_t* p) { return !uuidNull(p) && likelyReal(p) && !bakedSentinel(p); }

inline CUuid mk(const uint8_t* p) { CUuid u; std::memcpy(u.d, p, 16); return u; }

struct MatTex { uint8_t n; CUuid t[10]; };

/* One accumulator = the eight non-avatar lanes of CShard. */
struct Accum {
    std::unordered_set<CUuid, CUuidHash> tex, mesh, mat, avMesh, avTex;
    std::unordered_set<CSculptKey, CSculptKeyHash> sculpt;
    std::unordered_map<CUuid, float, CUuidHash> dist, size;
    /* RICH2 MAT2 (request order only): legacy maps, and every UUID a non-map source
     * put in `tex`. Export = mapTex minus texNonMap (COLLECT_LANE_MAPONLY). */
    std::unordered_set<CUuid, CUuidHash> mapTex, texNonMap;

    void clear() { tex.clear(); mesh.clear(); mat.clear(); avMesh.clear(); avTex.clear(); sculpt.clear(); dist.clear(); size.clear(); mapTex.clear(); texNonMap.clear(); }
    inline void distMin(const uint8_t* p, float d2) {
        auto r = dist.emplace(mk(p), d2);
        if (!r.second && d2 < r.first->second) r.first->second = d2;   /* Map.insertWith min */
    }
    inline void sizeMax(const uint8_t* p, float osz) {
        auto r = size.emplace(mk(p), osz);
        if (!r.second && osz > r.first->second) r.first->second = osz; /* Map.insertWith max */
    }
    void mergeFrom(Accum& o) {
        tex.insert(o.tex.begin(), o.tex.end());
        mesh.insert(o.mesh.begin(), o.mesh.end());
        mat.insert(o.mat.begin(), o.mat.end());
        avMesh.insert(o.avMesh.begin(), o.avMesh.end());
        avTex.insert(o.avTex.begin(), o.avTex.end());
        sculpt.insert(o.sculpt.begin(), o.sculpt.end());
        mapTex.insert(o.mapTex.begin(), o.mapTex.end());
        texNonMap.insert(o.texNonMap.begin(), o.texNonMap.end());
        for (auto& kv : o.dist) { auto r = dist.emplace(kv.first, kv.second); if (!r.second && kv.second < r.first->second) r.first->second = kv.second; }
        for (auto& kv : o.size) { auto r = size.emplace(kv.first, kv.second); if (!r.second && kv.second > r.first->second) r.first->second = kv.second; }
    }
};

static Accum g_acc;
static float g_cx = 0.f, g_cy = 0.f, g_cz = 0.f;
struct Contrib { float d2; float osz; uint8_t hasD2; uint8_t hasOsz; };
typedef std::unordered_map<CUuid, Contrib, CUuidHash> ContribMap;
static ContribMap g_lastContrib;   /* the last withContrib batch (two-step export) */
static std::unordered_map<CUuid, MatTex, CUuidHash> g_mats;
static bool g_negctl = false;

/* Phase-A POD: per row, dedup'd non-null S4 texture + material UUIDs (makeSightedAssets). */
struct SightedRange { uint32_t texOff, texN, matOff, matN, legacyOff, legacyN; };
static std::vector<CUuid>        g_sPool;     /* sighted UUIDs, all rows of the batch */
static std::vector<SightedRange> g_sRanges;   /* 1:1 with rows */
static std::vector<uint8_t>      g_s4Tex, g_s4Mat;   /* raw S4 output buffers (reused) */
static std::vector<uint16_t>     g_s4Tc, g_s4Mc, g_s4Lc;
static std::vector<uint32_t>     g_s4Lids;

/* MAT S9 (lane-MAT 2026-10-31, prereg 42D79C7D): every non-null raw S4 TE texture (textureIDs ++ gltf overrides, the
 * positions before the legacy-map suffix) of every row folded in this window. ONE window-level set, filled serially in
 * sightedSnapshot (no shard copy, no merge), cleared in collect_reset beside g_acc. The MAPONLY export subtracts it, so a
 * map UUID that any row also uses as a TE texture is not map-only; texNonMap's writers are untouched. Since S6 slim a
 * slim row's TE textures reach no collector lane, so without this set a dual-use colour texture classed as map-only. */
static std::unordered_set<CUuid, CUuidHash> g_teSighted;
static std::vector<uint32_t> g_s9TeOff, g_s9TeN;      /* per chunk row: the raw TE range in g_s4Tex */

/* makeSightedAssets: Set.toList . Set.fromList . filter (not . isNull) — unique,
 * non-null; the order is irrelevant to every consumer (sets / min / max). */
static void dedupAppend(const uint8_t* raw, uint32_t n, uint32_t& off, uint32_t& cnt) {
    off = (uint32_t)g_sPool.size();
    CUuid tmp[128];
    uint32_t k = 0;
    for (uint32_t i = 0; i < n && k < 128; ++i) {
        const uint8_t* p = raw + (size_t)i * 16;
        if (uuidNull(p)) continue;
        bool dup = false;
        for (uint32_t j = 0; j < k; ++j) if (std::memcmp(tmp[j].d, p, 16) == 0) { dup = true; break; }
        if (!dup) tmp[k++] = mk(p);
    }
    for (uint32_t j = 0; j < k; ++j) g_sPool.push_back(tmp[j]);
    cnt = k;
}

/* Phase A: one S4 read, chunked at 2048 lids. RICH2 permits 93 texture UUIDs
 * (45 ordinary + 16 overrides + 32 authored maps), with the existing overflow clamp
 * (tN = min tc (maxTex - tOff) within the chunk). Returns the last generation. */
static uint64_t sightedSnapshot(const CollectRow* rows, uint32_t n, uint32_t* outCalls,
                                uint32_t* outLidsHit, uint32_t* outTexN, uint32_t* outMatN) {
    const uint32_t kChunk = 2048, kTexPer = SCENE_MAX_TEX_IDS + 3 * SCENE_MAX_FACES, kMatPer = 32;
    g_sPool.clear();
    g_sRanges.resize(n);
    uint64_t gen = 0;
    uint32_t calls = 0, lidsHit = 0, texN = 0, matN = 0;
    for (uint32_t base = 0; base < n; base += kChunk) {
        const uint32_t c = std::min(kChunk, n - base);
        const uint32_t maxTex = c * kTexPer, maxMat = c * kMatPer;
        g_s4Lids.resize(c);
        for (uint32_t i = 0; i < c; ++i) g_s4Lids[i] = rows[base + i].lid;
        g_s4Tex.resize((size_t)maxTex * 16);
        g_s4Mat.resize((size_t)maxMat * 16);
        g_s4Tc.resize(c); g_s4Mc.resize(c); g_s4Lc.resize(c);
        g_s9TeOff.resize(c); g_s9TeN.resize(c);
        uint32_t tt = 0, mt = 0;
        gen = scene_referenced_asset_uuids_legacy(g_s4Lids.data(), c,
                                           g_s4Tex.data(), maxTex, g_s4Tc.data(),
                                           g_s4Mat.data(), maxMat, g_s4Mc.data(), &tt, &mt, g_s4Lc.data());
        ++calls;
        uint32_t tOff = 0, mOff = 0;
        for (uint32_t i = 0; i < c; ++i) {
            const uint16_t tc = g_s4Tc[i], mc = g_s4Mc[i];
            const uint32_t tN = (tc == 0xFFFF) ? 0u : std::min<uint32_t>(tc, maxTex - tOff);
            const uint32_t mN = (mc == 0xFFFF) ? 0u : std::min<uint32_t>(mc, maxMat - mOff);
            SightedRange& r = g_sRanges[base + i];
            dedupAppend(g_s4Tex.data() + (size_t)tOff * 16, tN, r.texOff, r.texN);
            dedupAppend(g_s4Mat.data() + (size_t)mOff * 16, mN, r.matOff, r.matN);
            const uint32_t firstLegacy = tc == 0xFFFF ? 0u : uint32_t(tc - g_s4Lc[i]);
            const uint32_t legacyN = tN > firstLegacy ? tN - firstLegacy : 0u;
            dedupAppend(g_s4Tex.data() + (size_t)(tOff + std::min(tN,firstLegacy)) * 16,
                        legacyN,r.legacyOff,r.legacyN);
            g_s9TeOff[i] = tOff; g_s9TeN[i] = std::min(tN, firstLegacy);   /* MAT S9: the raw TE range */
            if (r.texN > 0 || r.matN > 0) ++lidsHit;
            texN += r.texN; matN += r.matN;
            tOff += tN; mOff += mN;
        }
        /* MAT S9: this chunk's raw TE textures (non-null only, not admit: the wider subtraction) join g_teSighted. */
        for (uint32_t i = 0; i < c; ++i) {
            const uint8_t* q = g_s4Tex.data() + (size_t)g_s9TeOff[i] * 16;
            for (uint32_t k = 0; k < g_s9TeN[i]; ++k, q += 16) if (!uuidNull(q)) g_teSighted.insert(mk(q));
        }
    }
    if (outCalls) *outCalls = calls;
    if (outLidsHit) *outLidsHit = lidsHit;
    if (outTexN) *outTexN = texN;
    if (outMatN) *outMatN = matN;
    return gen;
}

inline void contribD2(ContribMap* cm, const uint8_t* p, float d2) {
    if (!cm) return;
    auto r = cm->emplace(mk(p), Contrib{d2, 0.f, 1, 0});
    if (!r.second) { Contrib& c = r.first->second; if (!c.hasD2 || d2 < c.d2) c.d2 = d2; c.hasD2 = 1; }
}
inline void contribOsz(ContribMap* cm, const uint8_t* p, float osz) {
    if (!cm) return;
    auto r = cm->emplace(mk(p), Contrib{0.f, osz, 0, 1});
    if (!r.second) { Contrib& c = r.first->second; if (!c.hasOsz || osz > c.osz) c.osz = osz; c.hasOsz = 1; }
}

/* Phase B: ONE row, the verbatim cshardFoldObj lane order. */
static void foldRow(Accum& a, const CollectRow& r, const uint8_t* pool,
                    const SightedRange& sr,
                    const std::unordered_set<uint32_t>& cls,
                    bool sightedDistOn, ContribMap* cm)
{
    const uint8_t* boxedTex = pool + (size_t)r.texOff * 16;
    const uint8_t* boxedOv  = pool + (size_t)r.ovOff * 16;
    const uint8_t* boxedMat = pool + (size_t)r.matOff * 16;
    const CUuid* sTex = g_sPool.data() + sr.texOff;
    const CUuid* sMat = g_sPool.data() + sr.matOff;
    const CUuid* legacyTex = g_sPool.data() + sr.legacyOff;

    /* materialIds = materialIdsForSlimRow: Set(boxed renderMaterial values ++ sighted mats). */
    CUuid mats[96]; uint32_t nMats = 0;
    auto addMat = [&](const uint8_t* p) {
        for (uint32_t j = 0; j < nMats; ++j) if (std::memcmp(mats[j].d, p, 16) == 0) return;
        if (nMats < 96) mats[nMats++] = mk(p);
    };
    for (uint32_t i = 0; i < r.matCnt; ++i) addMat(boxedMat + (size_t)i * 16);
    for (uint32_t i = 0; i < sr.matN; ++i) addMat(sMat[i].d);

    /* ts1 / ts2 / ts3 -> csTex */
    for (uint32_t i = 0; i < r.texCnt; ++i) { const uint8_t* p = boxedTex + (size_t)i * 16; if (admit(p)) { a.tex.insert(mk(p)); a.texNonMap.insert(mk(p)); } }
    for (uint32_t m = 0; m < nMats; ++m) {
        auto it = g_mats.find(mats[m]);
        if (it == g_mats.end()) continue;
        for (uint8_t k = 0; k < it->second.n; ++k) { const uint8_t* p = it->second.t[k].d; if (admit(p)) { a.tex.insert(mk(p)); a.texNonMap.insert(mk(p)); } }
    }
    for (uint32_t i = 0; i < r.ovCnt; ++i) { const uint8_t* p = boxedOv + (size_t)i * 16; if (admit(p)) { a.tex.insert(mk(p)); a.texNonMap.insert(mk(p)); } }
    /* msL / matsL / scsL */
    if (r.hasMesh) a.mesh.insert(mk(r.meshId));
    for (uint32_t m = 0; m < nMats; ++m) a.mat.insert(mats[m]);
    if (r.isSculpt && r.hasSculpt) { CSculptKey k; k.id = mk(r.sculptId); k.type = r.sculptType; a.sculpt.insert(k); }
    /* avatar-class lanes */
    const bool isAv = (r.pcode == 47);
    const bool onAvatar = cls.find(r.parentLid) != cls.end();
    if (onAvatar && r.hasMesh) a.avMesh.insert(mk(r.meshId));
    if (isAv || onAvatar)
        for (uint32_t i = 0; i < r.texCnt; ++i) { const uint8_t* p = boxedTex + (size_t)i * 16; if (!uuidNull(p)) a.avTex.insert(mk(p)); }
    /* distance / radius — the exact float sequence of cshardFoldObj */
    const float dx = r.wx - g_cx;
    const float dy = r.wy - g_cy;
    const float dz = r.wz - g_cz;
    const float d2c = dx*dx + dy*dy + dz*dz;
    const float sx = r.sx, sy = r.sy, sz = r.sz;
    const float osz = std::sqrt(sx*sx + sy*sy + sz*sz) / 2.0f;
    const float dSurf = std::sqrt(d2c) - osz;
    float d2 = (dSurf <= 0.0f) ? 0.0f : dSurf * dSurf;
    if (g_negctl) d2 = d2 + 1.0f;
    // RICH2 FREE: copied authored-map POD joins the EXISTING request/priority
    // accumulators. No legacy Haskell membership or priority merge is required.
    // RICH2 MAT4: only AVATAR maps join the scene-wide request set (off-screen avatars
    // are drawn on purpose; their maps stay unconditional). A structure map is requested
    // while its object is in frustum: Haskell unions (in-frustum set AND map-only) into the
    // request set at the swap. distMin/sizeMax stay for every map (priority + refit).
    static const bool mapsSeenOnly=[]{const char* e=og_getenv("OPENGIRL_MAP_SEEN_ONLY");return !e||e[0]!='0';}();
    for(uint32_t i=0;i<sr.legacyN;++i) {
        const auto* p=legacyTex[i].d;
        if(uuidNull(p))continue;
        if(!mapsSeenOnly||isAv||onAvatar)a.tex.insert(mk(p));
        a.mapTex.insert(mk(p));a.distMin(p,d2);a.sizeMax(p,osz);
        contribD2(cm,p,d2);contribOsz(cm,p,osz);
        if(isAv||onAvatar)a.avTex.insert(mk(p));
    }
    /* dacc1: distTexIDs = boxed textureIDs ++ sighted (null-filtered only, NOT admit) */
    for (uint32_t i = 0; i < r.texCnt; ++i) { const uint8_t* p = boxedTex + (size_t)i * 16; if (!uuidNull(p)) { a.distMin(p, d2); contribD2(cm, p, d2); } }
    if (sightedDistOn)
        for (uint32_t i = 0; i < sr.texN; ++i) { const uint8_t* p = sTex[i].d; a.distMin(p, d2); contribD2(cm, p, d2); }
    /* dacc2: mesh */
    if (r.hasMesh) { a.distMin(r.meshId, d2); contribD2(cm, r.meshId, d2); }
    /* dacc3: material ids, then their inner textures */
    for (uint32_t m = 0; m < nMats; ++m) { a.distMin(mats[m].d, d2); contribD2(cm, mats[m].d, d2); }
    for (uint32_t m = 0; m < nMats; ++m) {
        auto it = g_mats.find(mats[m]);
        if (it == g_mats.end()) continue;
        for (uint8_t k = 0; k < it->second.n; ++k) { const uint8_t* p = it->second.t[k].d; a.distMin(p, d2); contribD2(cm, p, d2); }
    }
    /* dacc4: sculpt */
    if (r.isSculpt && r.hasSculpt) { a.distMin(r.sculptId, d2); contribD2(cm, r.sculptId, d2); }
    /* sacc1: sizes for distTexIDs, then inner material textures */
    for (uint32_t i = 0; i < r.texCnt; ++i) { const uint8_t* p = boxedTex + (size_t)i * 16; if (!uuidNull(p)) { a.sizeMax(p, osz); contribOsz(cm, p, osz); } }
    if (sightedDistOn)
        for (uint32_t i = 0; i < sr.texN; ++i) { const uint8_t* p = sTex[i].d; a.sizeMax(p, osz); contribOsz(cm, p, osz); }
    for (uint32_t m = 0; m < nMats; ++m) {
        auto it = g_mats.find(mats[m]);
        if (it == g_mats.end()) continue;
        for (uint8_t k = 0; k < it->second.n; ++k) { const uint8_t* p = it->second.t[k].d; a.sizeMax(p, osz); contribOsz(cm, p, osz); }
    }
}

template <typename Set>
static uint32_t exportSet(const Set& s, uint8_t* outUuid, uint32_t max) {
    std::vector<const CUuid*> v; v.reserve(s.size());
    for (const auto& u : s) v.push_back(&u);
    std::sort(v.begin(), v.end(), [](const CUuid* a, const CUuid* b) { return uuidLess(a->d, b->d); });
    const uint32_t n = std::min<uint32_t>((uint32_t)v.size(), max);
    for (uint32_t i = 0; i < n; ++i) std::memcpy(outUuid + (size_t)i * 16, v[i]->d, 16);
    return n;
}
static uint32_t exportMap(const std::unordered_map<CUuid, float, CUuidHash>& m, uint8_t* outUuid, float* outVal, uint32_t max) {
    std::vector<std::pair<const CUuid*, float>> v; v.reserve(m.size());
    for (const auto& kv : m) v.emplace_back(&kv.first, kv.second);
    std::sort(v.begin(), v.end(), [](const std::pair<const CUuid*, float>& a, const std::pair<const CUuid*, float>& b) { return uuidLess(a.first->d, b.first->d); });
    const uint32_t n = std::min<uint32_t>((uint32_t)v.size(), max);
    for (uint32_t i = 0; i < n; ++i) { std::memcpy(outUuid + (size_t)i * 16, v[i].first->d, 16); if (outVal) outVal[i] = v[i].second; }
    return n;
}

} // namespace

extern "C" {

SCENE_API uint32_t collect_sizeof_row(void)     { return (uint32_t)sizeof(CollectRow); }
SCENE_API uint32_t collect_sizeof_contrib(void) { return (uint32_t)sizeof(CollectContrib); }

SCENE_API void collect_reset(void) {
    g_acc.clear();
    g_teSighted.clear();   /* MAT S9: the sighted TE set is window-level, like every lane */
}
SCENE_API void collect_set_camera(float cx, float cy, float cz) { g_cx = cx; g_cy = cy; g_cz = cz; }
SCENE_API void collect_clear_materials(void) { g_mats.clear(); }
SCENE_API void collect_set_material(const uint8_t matId[16], const uint8_t tex5[80]) {
    if (!matId || !tex5) return;
    MatTex m; m.n = 0;
    for (int k = 0; k < 5; ++k) {                    /* gltfMatTextureUUIDs: filter (not . isNull), slot order */
        const uint8_t* p = tex5 + k * 16;
        if (uuidNull(p)) continue;
        m.t[m.n++] = mk(p);
    }
    g_mats[mk(matId)] = m;
}
SCENE_API void collect_set_material_v2(const uint8_t matId[16],const uint8_t tex10[160]) {
    if(!matId||!tex10)return;
    // PIN_RENDER POD feed. Extend the existing material table, not Haskell
    // request/distance folds. The PBR opt-out retains master's first five slots.
    static const bool pbr=[] {const char* e=og_getenv("OPENGIRL_PBR");return !e||e[0]!='0';}();
    MatTex m{};const int count=pbr?10:5;
    for(int k=0;k<count;++k){const uint8_t* p=tex10+k*16;if(!uuidNull(p))m.t[m.n++]=mk(p);}
    g_mats[mk(matId)]=m;
}
SCENE_API uint32_t collect_material_count(void) { return (uint32_t)g_mats.size(); }
SCENE_API void collect_negctl(uint8_t on) { g_negctl = (on != 0); }

SCENE_API uint64_t collect_fold(const CollectRow* rows, uint32_t n,
                                const uint8_t* uuidPool, uint32_t poolN,
                                const uint32_t* avLidCls, uint32_t nAvCls,
                                uint8_t sightedDistOn, uint8_t withContrib,
                                CollectContrib* outContrib, uint32_t maxContrib,
                                uint32_t* outContribN, uint32_t* outStats)
{
    if (outContribN) *outContribN = 0;
    if (outStats) for (int i = 0; i < 8; ++i) outStats[i] = 0;
    if (!rows || n == 0) return 0;
    bakedInit();
    (void)poolN;
    static const uint8_t kEmptyPool[16] = {0};
    const uint8_t* pool = uuidPool ? uuidPool : kEmptyPool;

    /* Classification set is FIXED for the batch (Haskell's pre-loop avLidClsMirror / avLidCls). */
    std::unordered_set<uint32_t> cls;
    cls.reserve(nAvCls * 2 + 8);
    for (uint32_t i = 0; i < nAvCls; ++i) cls.insert(avLidCls[i]);

    /* Phase A: S4 snapshot to POD (lock inside the call, released before any fold). */
    uint32_t calls = 0, lidsHit = 0, texN = 0, matN = 0;
    const uint64_t gen = sightedSnapshot(rows, n, &calls, &lidsHit, &texN, &matN);

    const bool wantContrib = (withContrib != 0);
    const uint32_t kParFloor = 2048;
    uint32_t parChunks = 0;
    if (!wantContrib && n >= kParFloor) {
        /* Phase B sharded: K pre-cut ranges, one thread-local Accum each; phase C merge. */
        const uint32_t K = 8;
        const uint32_t step = (n + K - 1) / K;
        std::vector<Accum> parts(K);
        job_parallel_for(K, [&](size_t i, size_t j) {
            for (size_t k = i; k < j; ++k) {
                const uint32_t b = (uint32_t)k * step;
                const uint32_t e = std::min(n, b + step);
                Accum& a = parts[k];
                for (uint32_t r = b; r < e; ++r) foldRow(a, rows[r], pool, g_sRanges[r], cls, sightedDistOn != 0, nullptr);
            }
        }, "collect_fold", 1);
        for (uint32_t k = 0; k < K; ++k) g_acc.mergeFrom(parts[k]);
        parChunks = K;
    } else {
        ContribMap* cmp = nullptr;
        if (wantContrib) { g_lastContrib.clear(); cmp = &g_lastContrib; }
        for (uint32_t r = 0; r < n; ++r) foldRow(g_acc, rows[r], pool, g_sRanges[r], cls, sightedDistOn != 0, cmp);
        if (wantContrib) {
            uint32_t w = 0;
            if (outContrib) w = collect_contrib_export(outContrib, maxContrib);
            if (outContribN) *outContribN = w;
            if (outStats) outStats[COLLECT_STAT_DIST_N] = (uint32_t)g_lastContrib.size();   /* true count: overflow detect */
        }
    }
    if (outStats) {
        outStats[COLLECT_STAT_ROWS] = n;
        outStats[COLLECT_STAT_SIGHTED_LIDS] = lidsHit;
        outStats[COLLECT_STAT_SIGHTED_TEX] = texN;
        outStats[COLLECT_STAT_SIGHTED_MAT] = matN;
        outStats[COLLECT_STAT_S4_CALLS] = calls;
        outStats[COLLECT_STAT_PAR_CHUNKS] = parChunks;
        if (!wantContrib) outStats[COLLECT_STAT_DIST_N] = (uint32_t)g_acc.dist.size();
        outStats[COLLECT_STAT_SIZE_N] = (uint32_t)g_acc.size.size();
    }
    return gen;
}

SCENE_API uint32_t collect_contrib_count(void) { return (uint32_t)g_lastContrib.size(); }
SCENE_API uint32_t collect_contrib_export(CollectContrib* out, uint32_t max) {
    if (!out || max == 0) return 0;
    uint32_t w = 0;
    for (const auto& kv : g_lastContrib) {
        if (w >= max) break;
        CollectContrib& o = out[w++];
        std::memcpy(o.uuid, kv.first.d, 16);
        o.d2 = kv.second.d2; o.osz = kv.second.osz; o.hasD2 = kv.second.hasD2; o.hasOsz = kv.second.hasOsz;
    }
    return w;
}

SCENE_API uint32_t collect_export_count(uint32_t lane) {
    switch (lane) {
        case COLLECT_LANE_TEX:    return (uint32_t)g_acc.tex.size();
        case COLLECT_LANE_MESH:   return (uint32_t)g_acc.mesh.size();
        case COLLECT_LANE_MAT:    return (uint32_t)g_acc.mat.size();
        case COLLECT_LANE_SCULPT: return (uint32_t)g_acc.sculpt.size();
        case COLLECT_LANE_AVMESH: return (uint32_t)g_acc.avMesh.size();
        case COLLECT_LANE_AVTEX:  return (uint32_t)g_acc.avTex.size();
        case COLLECT_LANE_DIST:   return (uint32_t)g_acc.dist.size();
        case COLLECT_LANE_SIZE:   return (uint32_t)g_acc.size.size();
        case COLLECT_LANE_MAPONLY: return (uint32_t)g_acc.mapTex.size();   // upper bound
        case COLLECT_LANE_MAPONLY_F3: return (uint32_t)g_acc.mapTex.size();   // upper bound (MAT S9)
        default: return 0;
    }
}

SCENE_API uint32_t collect_export(uint32_t lane, uint8_t* outUuid, float* outVal,
                                  uint8_t* outType, uint32_t max) {
    if (!outUuid || max == 0) return 0;
    switch (lane) {
        case COLLECT_LANE_TEX:    return exportSet(g_acc.tex, outUuid, max);
        case COLLECT_LANE_MESH:   return exportSet(g_acc.mesh, outUuid, max);
        case COLLECT_LANE_MAT:    return exportSet(g_acc.mat, outUuid, max);
        case COLLECT_LANE_AVMESH: return exportSet(g_acc.avMesh, outUuid, max);
        case COLLECT_LANE_AVTEX:  return exportSet(g_acc.avTex, outUuid, max);
        case COLLECT_LANE_DIST:   return exportMap(g_acc.dist, outUuid, outVal, max);
        case COLLECT_LANE_SIZE:   return exportMap(g_acc.size, outUuid, outVal, max);
        case COLLECT_LANE_MAPONLY: {
            /* MAT S9: mapTex minus (texNonMap OR g_teSighted). The dual-use maps leave map-only. */
            std::unordered_set<CUuid, CUuidHash> only;
            only.reserve(g_acc.mapTex.size());
            for (const auto& u : g_acc.mapTex) if (!g_acc.texNonMap.count(u) && !g_teSighted.count(u)) only.insert(u);
            return exportSet(only, outUuid, max);
        }
        case COLLECT_LANE_MAPONLY_F3: {
            /* MAT S9: the pre-S9 set, for F3 only (its coverage unchanged by construction). Exported AFTER MAPONLY at the
             * same swap. */
            std::unordered_set<CUuid, CUuidHash> only;
            only.reserve(g_acc.mapTex.size());
            for (const auto& u : g_acc.mapTex) if (!g_acc.texNonMap.count(u)) only.insert(u);
            return exportSet(only, outUuid, max);
        }
        case COLLECT_LANE_SCULPT: {
            std::vector<const CSculptKey*> v; v.reserve(g_acc.sculpt.size());
            for (const auto& k : g_acc.sculpt) v.push_back(&k);
            std::sort(v.begin(), v.end(), [](const CSculptKey* a, const CSculptKey* b) {
                const int c = std::memcmp(a->id.d, b->id.d, 16);
                return c != 0 ? c < 0 : a->type < b->type;          /* Ord (LLUUID, Word8) */
            });
            const uint32_t n = std::min<uint32_t>((uint32_t)v.size(), max);
            for (uint32_t i = 0; i < n; ++i) { std::memcpy(outUuid + (size_t)i * 16, v[i]->id.d, 16); if (outType) outType[i] = v[i]->type; }
            return n;
        }
        default: return 0;
    }
}

} /* extern "C" */
