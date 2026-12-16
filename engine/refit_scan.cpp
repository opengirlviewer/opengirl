/* refit_scan.cpp — REFITSCAN-MT (2026-09-05, BoxName, JobSys arc). See refit_scan.h.
 *
 * BIT-EXACT PORT of the per-texture arithmetic in src/Viewer/TextureCache.hs
 * runTextureRefitPass (cooledOut / pressureFloor(passed in) / nativeDimOf / repBoostSq /
 * screenFloorDiscard / refitTargetOn / refitTargetOff / computeDiscardLevel) and of the
 * three candidate comprehensions' guards, sort keys and takes. Every Float expression
 * is written in the Haskell evaluation order; this TU is built -ffp-contract=off (see
 * CMakeLists.txt) so clang may not fuse a mul+add GHC keeps separate. Do NOT add
 * -ffast-math. Haskell `min`/`max` on Float are `if x <= y` forms, reproduced as such
 * (std::min/max use `<` and differ on -0.0/+0.0 ties).
 *
 * The one call this TU cannot make constructive is logf(): GHC lowers `log :: Float`
 * to the C library's logf and `logBase 2 x` to `log x / log 2`; we call the same two
 * logf's and divide. Whether the engine's CRT logf and GHC's CRT logf agree to the bit
 * is what the in-viewer [REFITSCAN-ORACLE] proves on every Nth pass — it is not
 * assumed here.
 *
 * THREADING: refit_scan_run is render-thread only (static scratch below). The chunk body
 * touches nothing but the caller's read-only arena and its own disjoint decision slots
 * (job_system.h contract). No lock, no engine map, no Vulkan, no TextureManager.
 */
#include "refit_scan.h"
#include "job_system.h"
#include "renderer_c_api.h"
#include "renderer_api.h"   /* REFITTABLES rung 8: Renderer_SnapshotResolution / _SnapshotMaxRepeats */

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <cstring>
#include <vector>

namespace {

/* ---- helpers ------------------------------------------------------------------- */

static inline int uuidCmp(const uint8_t* a, const uint8_t* b) { return std::memcmp(a, b, 16); }

/* Haskell Ord Float: min x y = if x <= y then x else y ; max x y = if x <= y then y else x */
static inline float   hsMinF(float x, float y) { return (x <= y) ? x : y; }
static inline float   hsMaxF(float x, float y) { return (x <= y) ? y : x; }
static inline int32_t imin(int32_t a, int32_t b) { return (a <= b) ? a : b; }
static inline int32_t imax(int32_t a, int32_t b) { return (a <= b) ? b : a; }

/* Unaligned-safe field loads (the arrays are pack(1)). */
static inline float   loadF(const uint8_t* p) { float v;   std::memcpy(&v, p, 4); return v; }
static inline int32_t loadI(const uint8_t* p) { int32_t v; std::memcpy(&v, p, 4); return v; }

/* A sorted-unique uuid-keyed array: element `i` starts at base + i*stride, uuid first. */
struct KeyView {
    const uint8_t* base;
    size_t         stride;
    uint32_t       n;
};

static inline uint32_t lowerBound(const KeyView& kv, const uint8_t* key) {
    uint32_t lo = 0, hi = kv.n;
    while (lo < hi) {
        const uint32_t mid = lo + ((hi - lo) >> 1);
        if (uuidCmp(kv.base + (size_t)mid * kv.stride, key) < 0) lo = mid + 1; else hi = mid;
    }
    return lo;
}
/* Map.lookup / Set.member: index of the equal key, or false. */
static inline bool findKey(const KeyView& kv, const uint8_t* key, uint32_t* idx) {
    const uint32_t i = lowerBound(kv, key);
    if (i < kv.n && uuidCmp(kv.base + (size_t)i * kv.stride, key) == 0) { *idx = i; return true; }
    return false;
}
static inline bool hasKey(const KeyView& kv, const uint8_t* key) {
    uint32_t i; return findKey(kv, key, &i);
}
/* value of a KVF/KVI element: uuid[16] then the 4-byte payload */
static inline const uint8_t* valPtr(const KeyView& kv, uint32_t i) { return kv.base + (size_t)i * kv.stride + 16; }

/* Present a table as a KeyView. sorted=1: view the caller's memory directly. sorted=0
 * (the two engine snapshot lists): stable-sort a private copy by uuid and keep the LAST
 * of each equal-key run — exactly Map.fromList's later-entry-wins. */
template <class KV>
static void normalizeTable(const RefitScanTable& t, std::vector<KV>& scratch, KeyView& view) {
    static_assert(sizeof(KV) == 20, "KV tables are pack(1) uuid[16] + 4-byte payload");
    if (t.n == 0 || t.ptr == nullptr) { view = { nullptr, sizeof(KV), 0 }; return; }
    if (t.sorted) { view = { (const uint8_t*)t.ptr, sizeof(KV), t.n }; return; }
    scratch.resize(t.n);
    std::memcpy(scratch.data(), t.ptr, (size_t)t.n * sizeof(KV));
    std::stable_sort(scratch.begin(), scratch.end(),
                     [](const KV& a, const KV& b) { return uuidCmp(a.uuid, b.uuid) < 0; });
    size_t w = 0;
    for (size_t i = 0; i < scratch.size();) {
        size_t j = i;
        while (j + 1 < scratch.size() && uuidCmp(scratch[j + 1].uuid, scratch[i].uuid) == 0) ++j;
        scratch[w++] = scratch[j];   /* last duplicate wins */
        i = j + 1;
    }
    scratch.resize(w);
    view = { (const uint8_t*)scratch.data(), sizeof(KV), (uint32_t)w };
}
static inline KeyView setView(const RefitScanTable& t) {
    if (t.n == 0 || t.ptr == nullptr) return { nullptr, 16, 0 };
    return { (const uint8_t*)t.ptr, 16, t.n };
}

/* ---- the Haskell arithmetic, op for op ------------------------------------------ */

/* computeDiscardLevel distSq vramP = min maxDiscard (distLvl + vramBoost) */
static inline int32_t computeDiscardLevel(float distSq, float vramP) {
    int32_t distLvl;
    if      (distSq < 576.0f)  distLvl = 0;
    else if (distSq < 2304.0f) distLvl = 1;
    else if (distSq < 9216.0f) distLvl = 2;
    else                       distLvl = 3;
    int32_t vramBoost;
    if      (vramP < 0.78f) vramBoost = 0;
    else if (vramP < 0.86f) vramBoost = 1;
    else if (vramP < 0.92f) vramBoost = 2;
    else                    vramBoost = 3;
    return imin(4, distLvl + vramBoost);
}

/* screenFloorDiscard nativeDim objRadius hpx distSq
 *   | nativeDim <= 0 || objRadius <= 0 || hpx <= 0 || distSq <= 0 = 0
 *   | projectedPx <= 0 = 4
 *   | otherwise = max 0 (min 4 (floor (logBase 2 (fromIntegral nativeDim / projectedPx))))
 *   where projectedPx = objRadius * (hpx / (2 * tan (defaultVfov / 2))) / sqrt distSq
 * kProj IS the parenthesised constant, computed by Haskell in Float and passed through.
 * The max/min/floor composition is folded into range tests on l so a huge or NaN l
 * never reaches an int conversion (UB in C++; Haskell's `floor` on those is a garbage
 * Int that the clamp then maps to 4 / 0). NaN is counted as an anomaly (Haskell would
 * clamp a garbage floor to 0; we return 0 and count it — see the header). */
static inline int32_t screenFloorDiscard(int32_t nativeDim, float objRadius, float hpx, float distSq,
                                         float kProj, uint32_t* anomaly) {
    if (nativeDim <= 0 || objRadius <= 0.0f || hpx <= 0.0f || distSq <= 0.0f) return 0;
    const float projectedPx = objRadius * kProj / sqrtf(distSq);
    if (projectedPx <= 0.0f) return 4;
    const float ratio = (float)nativeDim / projectedPx;
    const float l = logf(ratio) / logf(2.0f);
    if (!(l == l)) { if (anomaly) ++*anomaly; return 0; }
    if (l >= 4.0f) return 4;
    if (l <  0.0f) return 0;
    return (int32_t)floorf(l);
}

/* refitTargetOn nativeDim objRadius distSqF */
static inline int32_t refitTargetOn(int32_t nativeDim, float objRadius, float distSqF,
                                    const RefitScanParams& p, uint32_t* anomaly) {
    const int32_t screenFloor  = screenFloorDiscard(nativeDim, objRadius, p.hpx, distSqF, p.kProj, anomaly);
    const int32_t screenTarget = imax(0, imin(4, screenFloor - p.bufferSteps));
    const bool    fillsScreen  = screenTarget <= 0;
    const int32_t effFloor     = (fillsScreen && p.vramFast < p.severeVramP) ? 0 : p.pressureFloor;
    return imax(screenTarget, effFloor);
}

/* refitTargetOff distSqF */
static inline int32_t refitTargetOff(float distSqF, const RefitScanParams& p) {
    const int32_t t    = computeDiscardLevel(distSqF, p.vramP);
    const int32_t tEsc = (p.vramP >= p.severeVramP) ? imin(4, t + 1) : t;
    return imax(p.pressureFloor, tEsc);
}

/* Per-row decision. Disjoint slots: chunk k writes [b,e) and nothing else. */
struct Decision {
    float   distSqF;       /* rawDsq / repBoostSq — the demote/sharpen tuple's distSq */
    float   rawDsq;        /* Map.findWithDefault 0.0 uuid distMap — the self-baked tuple's distSq */
    int32_t targetDemote;  /* residencyOn ? refitTargetOn : refitTargetOff */
    int32_t targetOn;      /* refitTargetOn (the sharpen side's target) */
    uint8_t flags;         /* bit0 demote, bit1 sharpen, bit2 selfBake */
    uint8_t pad[3];
};
enum { F_DEMOTE = 1, F_SHARPEN = 2, F_SELFBAKE = 4 };

struct Tables {
    KeyView rows, dist, size, engMax, rep, cooldown, selfTex, hud, inflight, selfBaked;
};

static inline void decideRow(size_t i, const Tables& T, const RefitScanParams& p,
                             Decision& d, uint32_t* anomaly) {
    const uint8_t* rowP = T.rows.base + i * T.rows.stride;
    const uint8_t* u    = rowP;
    const int32_t  cur  = loadI(rowP + 16);

    d.flags = 0; d.pad[0] = d.pad[1] = d.pad[2] = 0;
    d.distSqF = 0.0f; d.rawDsq = 0.0f; d.targetDemote = 0; d.targetOn = 0;

    const bool inSelf  = hasKey(T.selfTex,   u);   /* Set.member uuid selfTexUUIDs */
    const bool inHud   = hasKey(T.hud,       u);   /* Set.member uuid hudPinnedSet */
    const bool inInfl  = hasKey(T.inflight,  u);   /* Set.member uuid inflight */
    const bool inBaked = hasKey(T.selfBaked, u);   /* Set.member uuid selfBakedSet */

    uint32_t ix;
    const bool  hasDist = findKey(T.dist, u, &ix);                 /* Just rawDsq <- [Map.lookup uuid distMap] */
    const float rawDsq  = hasDist ? loadF(valPtr(T.dist, ix)) : 0.0f;
    d.rawDsq = rawDsq;

    /* cooledOut uuid */
    bool cooled = true;
    if (findKey(T.cooldown, u, &ix)) {
        const int32_t lf = loadI(valPtr(T.cooldown, ix));
        cooled = (p.frameCount - lf) >= p.cooldownFrames;
    }

    /* self-baked side needs no distance, no target: guards only */
    if (p.selfBakeOk && inBaked && !inInfl && cur > 0 && cooled) d.flags |= F_SELFBAKE;

    if (!hasDist) return;   /* both other comprehensions require a distMap entry */

    /* repBoostSq uuid = let b = max 1.0 (min 32.0 (findWithDefault 0 uuid repMap)) in b*b */
    const float rep     = findKey(T.rep, u, &ix) ? loadF(valPtr(T.rep, ix)) : 0.0f;
    const float b       = hsMaxF(1.0f, hsMinF(32.0f, rep));
    const float boostSq = b * b;
    const float distSqF = rawDsq / boostSq;
    d.distSqF = distSqF;

    /* nativeDimOf uuid curDiscard = case Map.lookup uuid engMaxMap of
     *   Just m | m > 0 -> m * (2 ^ curDiscard) ; _ -> 0                          */
    const int32_t engMax = findKey(T.engMax, u, &ix) ? loadI(valPtr(T.engMax, ix)) : 0;
    int32_t nativeDim = 0;
    if (engMax > 0) {
        if (cur >= 0 && cur < 31) nativeDim = engMax * (int32_t)(1 << cur);
        else if (anomaly) ++*anomaly;   /* Haskell: 2 ^ negative throws; >= 31 is not a discard */
    }
    /* objRadius = Map.findWithDefault 0 uuid sizeMap */
    const float osz = findKey(T.size, u, &ix) ? loadF(valPtr(T.size, ix)) : 0.0f;

    const int32_t tOn  = refitTargetOn(nativeDim, osz, distSqF, p, anomaly);
    const int32_t tOff = refitTargetOff(distSqF, p);
    d.targetOn     = tOn;
    d.targetDemote = p.residencyOn ? tOn : tOff;

    /* candidates: not self, not hud, Just rawDsq, target > cur, cooled (demoteEligible gates the list) */
    if (p.demoteEligible && !inSelf && !inHud && d.targetDemote > cur && cooled) d.flags |= F_DEMOTE;
    /* sharpenCandidates: sharpenOk, (not self || hud), not inflight, Just rawDsq, target < cur, cooled */
    if (p.sharpenOk && (!inSelf || inHud) && !inInfl && tOn < cur && cooled) d.flags |= F_SHARPEN;
}

/* render-thread-only scratch (the header's THREADING note) */
static std::vector<Decision>     g_decision;
static std::vector<RefitScanKVI> g_maxSorted;
static std::vector<RefitScanKVF> g_repSorted;
static std::vector<uint32_t>     g_dIdx, g_sIdx, g_bIdx;

static inline void writeOut(RefitScanOut* out, uint32_t k, const uint8_t* rowP, int32_t target, float distSq) {
    RefitScanOut o;
    std::memcpy(o.uuid, rowP, 16);
    o.curDiscard = loadI(rowP + 16);
    o.target     = target;
    o.distSq     = distSq;
    std::memcpy(out + k, &o, sizeof(RefitScanOut));
}

} // namespace

uint32_t refitScanRunImpl(const RefitScanInputs* in, const RefitScanParams* params,
                          RefitScanOut* outDemote,   uint32_t maxDemote,
                          RefitScanOut* outSharpen,  uint32_t maxSharpen,
                          RefitScanOut* outSelfBake, uint32_t maxSelfBake,
                          uint32_t* outStats, size_t serialCutoff)
{
    if (outStats) std::memset(outStats, 0, sizeof(uint32_t) * REFIT_SCAN_STAT_COUNT);
    if (!in || !params) return 0;

    RefitScanParams p;
    std::memcpy(&p, params, sizeof(RefitScanParams));   /* pack(1) source → aligned local */

    Tables T;
    normalizeTable<RefitScanKVI>(in->engMax, g_maxSorted, T.engMax);
    normalizeTable<RefitScanKVF>(in->rep,    g_repSorted, T.rep);
    T.rows      = (in->rows.n && in->rows.ptr) ? KeyView{ (const uint8_t*)in->rows.ptr, sizeof(RefitScanRow), in->rows.n } : KeyView{ nullptr, sizeof(RefitScanRow), 0 };
    T.dist      = (in->dist.n && in->dist.ptr) ? KeyView{ (const uint8_t*)in->dist.ptr, sizeof(RefitScanKVF), in->dist.n } : KeyView{ nullptr, sizeof(RefitScanKVF), 0 };
    T.size      = (in->size.n && in->size.ptr) ? KeyView{ (const uint8_t*)in->size.ptr, sizeof(RefitScanKVF), in->size.n } : KeyView{ nullptr, sizeof(RefitScanKVF), 0 };
    T.cooldown  = (in->cooldown.n && in->cooldown.ptr) ? KeyView{ (const uint8_t*)in->cooldown.ptr, sizeof(RefitScanKVI), in->cooldown.n } : KeyView{ nullptr, sizeof(RefitScanKVI), 0 };
    T.selfTex   = setView(in->selfTex);
    T.hud       = setView(in->hud);
    T.inflight  = setView(in->inflight);
    T.selfBaked = setView(in->selfBaked);

    const size_t n = T.rows.n;
    if (g_decision.size() < n) g_decision.resize(n);
    Decision* dec = g_decision.data();

    /* ---- FREE: the chunked decision kernel --------------------------------------- */
    std::atomic<uint32_t> chunks{0};
    std::atomic<uint32_t> anomalies{0};
    const auto t0 = std::chrono::steady_clock::now();
    if (n > 0) {
        job_parallel_for(n, [&](size_t b, size_t e) {
            chunks.fetch_add(1u, std::memory_order_relaxed);
            uint32_t localAnom = 0;
            for (size_t i = b; i < e; i++) decideRow(i, T, p, dec[i], &localAnom);
            if (localAnom) anomalies.fetch_add(localAnom, std::memory_order_relaxed);
        }, "refit-scan", serialCutoff);
    }
    const auto t1 = std::chrono::steady_clock::now();

    /* ---- PIN_SEQ(row order): gather, stable sort on the Haskell keys, take ---------- */
    g_dIdx.clear(); g_sIdx.clear(); g_bIdx.clear();
    for (uint32_t i = 0; i < (uint32_t)n; i++) {
        const uint8_t f = dec[i].flags;
        if (f & F_DEMOTE)   g_dIdx.push_back(i);
        if (f & F_SHARPEN)  g_sIdx.push_back(i);
        if (f & F_SELFBAKE) g_bIdx.push_back(i);
    }
    const uint32_t nDemoteCand   = (uint32_t)g_dIdx.size();
    const uint32_t nSharpenCand  = (uint32_t)g_sIdx.size();
    const uint32_t nSelfBakeCand = (uint32_t)g_bIdx.size();

    const uint8_t* rowsBase = T.rows.base;
    auto curOf = [rowsBase](uint32_t i) -> int32_t { return loadI(rowsBase + (size_t)i * sizeof(RefitScanRow) + 16); };

    /* batchSort: residency ⇒ sortOn (negate dsq, cd); else sortOn cd. Both stable; ties
     * keep row order == the comprehension order. Float compare mirrors GHC's Ord Float
     * (LT iff <, EQ iff ==) for non-NaN keys. */
    if (p.residencyOn) {
        std::stable_sort(g_dIdx.begin(), g_dIdx.end(), [&](uint32_t a, uint32_t b) {
            const float ka = -dec[a].distSqF, kb = -dec[b].distSqF;
            if (ka < kb) return true;
            if (kb < ka) return false;
            return curOf(a) < curOf(b);
        });
    } else {
        std::stable_sort(g_dIdx.begin(), g_dIdx.end(), [&](uint32_t a, uint32_t b) {
            return curOf(a) < curOf(b);
        });
    }
    /* sharpenBatch = take sharpenBatchN (sortOn (\(_,_,_,dsq) -> dsq) sharpenCandidates) */
    std::stable_sort(g_sIdx.begin(), g_sIdx.end(), [&](uint32_t a, uint32_t b) {
        return dec[a].distSqF < dec[b].distSqF;
    });

    /* take (negative take == empty, like Haskell) */
    const uint32_t takeD = (uint32_t)imax(0, p.refitBatch);
    const uint32_t takeS = (uint32_t)imax(0, p.sharpenBatchN);
    uint32_t wantD = nDemoteCand   < takeD ? nDemoteCand   : takeD;
    uint32_t wantS = nSharpenCand  < takeS ? nSharpenCand  : takeS;
    uint32_t wantB = nSelfBakeCand;
    uint32_t capped = 0;
    if (wantD > maxDemote   || (wantD && !outDemote))   { capped = 1; wantD = outDemote   ? maxDemote   : 0; }
    if (wantS > maxSharpen  || (wantS && !outSharpen))  { capped = 1; wantS = outSharpen  ? maxSharpen  : 0; }
    if (wantB > maxSelfBake || (wantB && !outSelfBake)) { capped = 1; wantB = outSelfBake ? maxSelfBake : 0; }

    for (uint32_t k = 0; k < wantD; k++) {
        const uint32_t i = g_dIdx[k];
        writeOut(outDemote, k, rowsBase + (size_t)i * sizeof(RefitScanRow), dec[i].targetDemote, dec[i].distSqF);
    }
    for (uint32_t k = 0; k < wantS; k++) {
        const uint32_t i = g_sIdx[k];
        writeOut(outSharpen, k, rowsBase + (size_t)i * sizeof(RefitScanRow), dec[i].targetOn, dec[i].distSqF);
    }
    for (uint32_t k = 0; k < wantB; k++) {
        const uint32_t i = g_bIdx[k];
        /* (uuid, curDiscard, 0 :: Int, Map.findWithDefault 0.0 uuid distMap) */
        writeOut(outSelfBake, k, rowsBase + (size_t)i * sizeof(RefitScanRow), 0, dec[i].rawDsq);
    }
    const auto t2 = std::chrono::steady_clock::now();

    if (outStats) {
        auto us = [](std::chrono::steady_clock::time_point a, std::chrono::steady_clock::time_point b) -> uint32_t {
            const long long v = std::chrono::duration_cast<std::chrono::microseconds>(b - a).count();
            return v < 0 ? 0u : (uint32_t)v;
        };
        outStats[REFIT_SCAN_STAT_ROWS]          = (uint32_t)n;
        outStats[REFIT_SCAN_STAT_DEMOTE_CAND]   = nDemoteCand;
        outStats[REFIT_SCAN_STAT_SHARPEN_CAND]  = nSharpenCand;
        outStats[REFIT_SCAN_STAT_SELFBAKE_CAND] = nSelfBakeCand;
        outStats[REFIT_SCAN_STAT_DEMOTE_OUT]    = wantD;
        outStats[REFIT_SCAN_STAT_SHARPEN_OUT]   = wantS;
        outStats[REFIT_SCAN_STAT_SELFBAKE_OUT]  = wantB;
        outStats[REFIT_SCAN_STAT_PAR_CHUNKS]    = chunks.load(std::memory_order_relaxed);
        outStats[REFIT_SCAN_STAT_KERNEL_US]     = us(t0, t1);
        outStats[REFIT_SCAN_STAT_SORT_US]       = us(t1, t2);
        outStats[REFIT_SCAN_STAT_ANOMALIES]     = anomalies.load(std::memory_order_relaxed);
        outStats[REFIT_SCAN_STAT_CAPPED]        = capped;
    }
    return 1;
}

/* ---- C API ------------------------------------------------------------------------ */

extern "C" {

SCENE_API uint32_t refit_scan_sizeof_row(void)    { return (uint32_t)sizeof(RefitScanRow); }
SCENE_API uint32_t refit_scan_sizeof_kvf(void)    { return (uint32_t)sizeof(RefitScanKVF); }
SCENE_API uint32_t refit_scan_sizeof_kvi(void)    { return (uint32_t)sizeof(RefitScanKVI); }
SCENE_API uint32_t refit_scan_sizeof_out(void)    { return (uint32_t)sizeof(RefitScanOut); }
SCENE_API uint32_t refit_scan_sizeof_table(void)  { return (uint32_t)sizeof(RefitScanTable); }
SCENE_API uint32_t refit_scan_sizeof_inputs(void) { return (uint32_t)sizeof(RefitScanInputs); }
SCENE_API uint32_t refit_scan_sizeof_params(void) { return (uint32_t)sizeof(RefitScanParams); }

/* ---- REFITTABLES rung 8 (2026-09-09): the two ENGINE-OWNED tables never round-trip ----
 * Every pass Haskell snapshotted the engine's texture-resolution and max-repeat maps into
 * lists (a 16-byte ByteString + tuple per record, ~5k each), re-poked them into the arena as
 * tables 3/4 and the kernel normalised them. With params->useEngineTables the wrapper
 * snapshots the SAME two maps through the SAME two functions into engine-side scratch (same
 * 20-byte records, same iteration order) and hands them to the kernel as tables 3/4
 * (sorted=0 -> the same normalizeTable, last duplicate wins). Byte-identical by construction.
 * The oracle keeps its exactness because refit_scan_engine_tables returns the very records
 * the kernel used, and Haskell builds its reference maps from those. */
static std::vector<uint8_t> g_engMaxRaw, g_engRepRaw, g_engMaxDim;
static uint32_t g_engMaxN = 0, g_engRepN = 0;
static uint32_t g_engUsed = 0;
static uint32_t engFill(std::vector<uint8_t>& raw, uint32_t& n, uint32_t (*snap)(uint8_t*, uint32_t)) {
    uint32_t cap = n ? n + 512u : 8192u;
    uint32_t tot = 0;
    for (int attempt = 0; attempt < 4; ++attempt) {
        raw.resize((size_t)cap * 20u);
        tot = snap(raw.data(), cap);
        if (tot <= cap) break;
        cap = tot + 1024u;
    }
    n = (tot <= cap) ? tot : cap;
    return n;
}
SCENE_API uint32_t refit_scan_run(const RefitScanInputs* in, const RefitScanParams* params,
                                  RefitScanOut* outDemote,   uint32_t maxDemote,
                                  RefitScanOut* outSharpen,  uint32_t maxSharpen,
                                  RefitScanOut* outSelfBake, uint32_t maxSelfBake,
                                  uint32_t* outStats)
{
    if (!in || !params) return 0;
    RefitScanParams p; std::memcpy(&p, params, sizeof p);
    g_engUsed = p.useEngineTables ? 1u : 0u;
    if (!g_engUsed)
        return refitScanRunImpl(in, params, outDemote, maxDemote, outSharpen, maxSharpen,
                                outSelfBake, maxSelfBake, outStats, kRefitScanDefaultCutoff);
    RefitScanInputs in2; std::memcpy(&in2, in, sizeof in2);
    engFill(g_engMaxRaw, g_engMaxN, Renderer_SnapshotResolution);
    engFill(g_engRepRaw, g_engRepN, Renderer_SnapshotMaxRepeats);
    /* The kernel's table 3 holds the native MAX DIMENSION, not the raw pixel count: Haskell
     * poked `resolutionMaxDim r = if r <= 0 then 0 else round (sqrt (fromIntegral r :: Double))`
     * -- IEEE sqrt is correctly rounded in both, and Haskell's `round` is round-half-to-even,
     * which is nearbyint() under the default rounding mode. The copy-out keeps the RAW records
     * (the Haskell reference applies resolutionMaxDim itself), so g_engMaxDim is a second buffer. */
    g_engMaxDim.resize((size_t)g_engMaxN * 20u);
    for (uint32_t i = 0; i < g_engMaxN; ++i) {
        const uint8_t* src = g_engMaxRaw.data() + (size_t)i * 20u;
        uint8_t* dst = g_engMaxDim.data() + (size_t)i * 20u;
        std::memcpy(dst, src, 16);
        uint32_t r; std::memcpy(&r, src + 16, 4);
        int32_t d = 0;
        if (r > 0) d = (int32_t)std::nearbyint(std::sqrt((double)r));
        std::memcpy(dst + 16, &d, 4);
    }
    in2.engMax.ptr = g_engMaxDim.data(); in2.engMax.n = g_engMaxN; in2.engMax.sorted = 0;
    in2.rep.ptr    = g_engRepRaw.data(); in2.rep.n    = g_engRepN; in2.rep.sorted    = 0;
    return refitScanRunImpl(&in2, params, outDemote, maxDemote, outSharpen, maxSharpen,
                            outSelfBake, maxSelfBake, outStats, kRefitScanDefaultCutoff);
}
SCENE_API uint32_t refit_scan_engine_tables(uint8_t* outMax, uint32_t capMax, uint32_t* nMax,
                                            uint8_t* outRep, uint32_t capRep, uint32_t* nRep) {
    if (nMax) *nMax = g_engUsed ? g_engMaxN : 0u;
    if (nRep) *nRep = g_engUsed ? g_engRepN : 0u;
    if (!g_engUsed) return 0;
    if (outMax && capMax) { const uint32_t c = std::min(capMax, g_engMaxN); if (c) std::memcpy(outMax, g_engMaxRaw.data(), (size_t)c * 20u); }
    if (outRep && capRep) { const uint32_t c = std::min(capRep, g_engRepN); if (c) std::memcpy(outRep, g_engRepRaw.data(), (size_t)c * 20u); }
    return 1;
}

} // extern "C"

static_assert(sizeof(RefitScanRow)    == 20,  "RefitScanRow layout drifted (Haskell pokes 20)");
static_assert(sizeof(RefitScanKVF)    == 20,  "RefitScanKVF layout drifted (Haskell pokes 20)");
static_assert(sizeof(RefitScanKVI)    == 20,  "RefitScanKVI layout drifted (Haskell pokes 20)");
static_assert(sizeof(RefitScanOut)    == 28,  "RefitScanOut layout drifted (Haskell peeks 28)");
static_assert(sizeof(RefitScanParams) == 64,  "RefitScanParams layout drifted (Haskell pokes 64)");
static_assert(sizeof(void*) == 8 && sizeof(RefitScanTable) == 16, "RefitScanTable assumes a 64-bit pointer (16 bytes)");
static_assert(sizeof(RefitScanInputs) == 160, "RefitScanInputs layout drifted (Haskell pokes 160)");
