// engine/occlusion.cpp — Avatar-clothing occlusion culling: OFF-THREAD C++ worker.
//
// Phase 1 of the occlusion arc. See occlusion.h for the threading/correctness
// contract. The coverage math here is a LITERAL port of the QC-verified Haskell
// oracle src/Viewer/Occlusion/Coverage.hs — function-by-function, matching the
// floating-point operation order and the Linear-library `normalize` nearZero
// guard, so occlusion_coverage_sync() can be diffed byte-for-byte against the
// Haskell exposedTrianglesPerFace on identical decoded geometry.
//
// CRITICAL float-parity notes (must build with strict IEEE — no -ffast-math, no
// FMA contraction, matching GHC's strict Float arithmetic):
//   * dot    = a.x*b.x + a.y*b.y + a.z*b.z   (left-assoc; Linear's `sum . liftI2 (*)`
//              has a leading 0+ that is an exact no-op for finite values)
//   * cross  = (ay*bz-az*by, az*bx-ax*bz, ax*by-ay*bx)  (Linear V3 cross)
//   * normalize v: q=dot v v; if |q|<=1e-6 || |1-q|<=1e-6 then v else v / sqrtf(q)
//              (Linear.Metric.normalize + Epsilon Float nearZero = 1e-6); sqrtf
//              evaluated once, each component divided by it.
//   * rayTriangle: Möller–Trumbore exactly as Coverage.hs:277-293.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <memory>
#include "occlusion.h"
#include "mesh_decode.h"     // decode_asset_to_cpu, CpuMesh, LodSelect
#include "mesh_cache.h"      // [R3] mesh_cache_ladder_live, g_occlNum
#include "ladder_pool.h"     // [R3] perm_for_asset: the ladder numbering of this body
#include "renderer_api.h"    // Renderer_CreateBuffer, BufferType, BufferHandle, INVALID_BUFFER
#include "renderer_types.h"  // SkinnedPBRVertex
#include "thread_ledger.h"   // ThreadLedger_RegisterThisThread (name occlusion workers)
#include "job_system.h"      // C3: pool_sizing() — the ONE sizing authority

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cmath>
#include <vector>
#include <utility>
#include <deque>
#include <thread>
#include <mutex>
#include <condition_variable>
#include <atomic>
#include <unordered_map>
#include <algorithm>
#include <chrono>          // L2-i0 drain-frame attribution timing (steady_clock)

namespace {

// ---------------------------------------------------------------------------
// vec3 — literal port of the Linear V3 Float ops Coverage.hs uses.
// ---------------------------------------------------------------------------
struct V3 { float x, y, z; };

inline V3    vsub(V3 a, V3 b)   { return V3{ a.x - b.x, a.y - b.y, a.z - b.z }; }
inline V3    vadd(V3 a, V3 b)   { return V3{ a.x + b.x, a.y + b.y, a.z + b.z }; }
inline V3    vscale(float s, V3 a) { return V3{ s * a.x, s * a.y, s * a.z }; }
inline float vdot(V3 a, V3 b)   { return a.x * b.x + a.y * b.y + a.z * b.z; }
inline V3    vcross(V3 a, V3 b) {
    return V3{ a.y * b.z - a.z * b.y,
               a.z * b.x - a.x * b.z,
               a.x * b.y - a.y * b.x };
}
inline float vquad(V3 a) { return vdot(a, a); }

// Linear.Metric.normalize with Epsilon Float (nearZero a = |a| <= 1e-6).
inline V3 vnormalize(V3 v) {
    float q  = vdot(v, v);
    float aq = q < 0.0f ? -q : q;
    float d  = 1.0f - q;
    float ad = d < 0.0f ? -d : d;
    if (aq <= 1.0e-6f || ad <= 1.0e-6f) return v;   // near-zero or already unit -> unchanged
    float s = std::sqrt(q);
    return V3{ v.x / s, v.y / s, v.z / s };
}

constexpr float kPi = 3.14159265358979323846f;

// Möller–Trumbore (Coverage.hs:277-293). Returns the forward hit distance t>0, or
// -1.0f on a miss (the Nothing sentinel).
inline float rayTriangle(V3 orig, V3 dir, V3 v0, V3 v1, V3 v2) {
    V3 e1 = vsub(v1, v0);
    V3 e2 = vsub(v2, v0);
    V3 pv = vcross(dir, e2);
    float det = vdot(e1, pv);
    if (std::fabs(det) < 1.0e-12f) return -1.0f;
    float invDet = 1.0f / det;
    V3 tvec = vsub(orig, v0);
    float u = vdot(tvec, pv) * invDet;
    if (u < 0.0f || u > 1.0f) return -1.0f;
    V3 qv = vcross(tvec, e1);
    float vv = vdot(dir, qv) * invDet;
    if (vv < 0.0f || u + vv > 1.0f) return -1.0f;
    float t = vdot(e2, qv) * invDet;
    return (t > 0.0f) ? t : -1.0f;
}

// floor(a / cell) :: Int  (Coverage.hs cellKey :247 — toward -inf, matches Haskell floor).
inline int cellOf(float a, float cell) { return (int)std::floor(a / cell); }

// Pack a cell coord triple into one 63-bit key (21 bits each, biased by 2^20 to
// cover negatives). Mesh coords / cell are at most a few hundred cells, so no wrap
// and no collisions — required: a collision would merge two cells -> extra
// candidate tris -> a result divergence from the oracle.
inline int64_t packCell(int i, int j, int k) {
    int64_t bi = ((int64_t)i + 0x100000) & 0x1FFFFF;
    int64_t bj = ((int64_t)j + 0x100000) & 0x1FFFFF;
    int64_t bk = ((int64_t)k + 0x100000) & 0x1FFFFF;
    return bi | (bj << 21) | (bk << 42);
}

// Two orthonormal vectors perpendicular to a unit vector (Coverage.hs perpAxes :359).
inline void perpAxes(V3 nn, V3& u, V3& v) {
    V3 a = (std::fabs(nn.x) < 0.9f) ? V3{ 1, 0, 0 } : V3{ 0, 1, 0 };
    u = vnormalize(vcross(nn, a));
    v = vcross(nn, u);
}

// The ray directions for coverage (Coverage.hs enclosureDirs :344). Default
// (cpEnclosureRays<=0) = just the central outward normal.
std::vector<V3> enclosureDirs(const OcclParams_C& cp, V3 nn) {
    std::vector<V3> dirs;
    if (cp.cpEnclosureRays <= 0) { dirs.push_back(nn); return dirs; }
    const int k = cp.cpEnclosureRays;
    const float theta = cp.cpEnclosureConeDeg * kPi / 180.0f;
    const float ct = std::cos(theta);
    const float st = std::sin(theta);
    V3 u, v; perpAxes(nn, u, v);
    dirs.reserve((size_t)k + 1);
    dirs.push_back(nn);                                  // central ray FIRST
    for (int i = 0; i < k; ++i) {
        const float phi = 2.0f * kPi * (float)i / (float)k;
        const float cphi = std::cos(phi);
        const float sphi = std::sin(phi);
        // normalize ((ct *^ nn) ^+^ (st *^ ((cphi *^ u) ^+^ (sphi *^ v))))
        V3 ring = vadd(vscale(ct, nn),
                       vscale(st, vadd(vscale(cphi, u), vscale(sphi, v))));
        dirs.push_back(vnormalize(ring));
    }
    return dirs;
}

// ---------------------------------------------------------------------------
// The coverage core — shared by the worker AND occlusion_coverage_sync.
// gtris: 3 entries per garment triangle (tri t = gtris[3t..3t+2]). OPAQUE faces
// only (the caller filters sheer). Returns per-submesh kept (exposed) index lists
// concatenated flat + (offset,count) ranges (Coverage.hs exposedTrianglesPerFace
// + AvatarOcclusion.hs concatWithRanges).
// ---------------------------------------------------------------------------
struct ExposedResult {
    std::vector<uint16_t> keptFlat;
    std::vector<std::pair<int32_t, int32_t>> ranges;   // (offset into keptFlat, count) per submesh
    // D4 (2026-09-15): how many body vertices the ray test marked covered. A filter that
    // keeps everything and a filter that keeps nothing are OPPOSITE diagnoses ("the cloth
    // never registers" vs "no faces were eligible"), and the outcome counters alone cannot
    // tell them apart -- this is the term that does. Diagnostic only; no behaviour.
    size_t coveredVerts = 0;
};

ExposedResult compute_exposed(
    const std::vector<V3>& bpos, const std::vector<V3>& bnrm,
    const std::vector<uint16_t>& bidx,
    const std::vector<std::pair<int32_t, int32_t>>& branges,
    const std::vector<V3>& gtris,
    const OcclParams_C& cp,
    const std::vector<uint32_t>* bbase = nullptr)   /* [SPLIT65536] per-range vertex base (CpuMesh::rangeBase); null/empty = 0 */
{
    ExposedResult R;
    const size_t nv      = bpos.size();
    const int    nIdx    = (int)bidx.size();
    const size_t nGarTri = gtris.size() / 3;

    // cell = max 1e-4 cpMaxGap  (Coverage.hs buildGarmentRayIndex :314)
    const float cell = (cp.cpMaxGap > 1.0e-4f) ? cp.cpMaxGap : 1.0e-4f;

    // --- pathological-content guards (2026-07-04: the memstorm root cause).
    //     The 2026-07-03/04 host-RAM storm WAS this grid: degenerate/exploded
    //     rigged garment verts (NaN/huge — the known avatar-explosion class) or
    //     the cpMaxGap→1e-4 cell floor make a triangle's AABB span millions of
    //     cells, so the triple loop below allocates 10^7-10^8 live map nodes
    //     (27GB private, page-thrash, render-thread freeze on the sync path →
    //     sim circuit drop). Guards, healthy content never trips (a few cells
    //     per tri — oracle parity unaffected):
    //       (1) per tri: skip if its FLOAT cell coords leave ±1e6 (catches
    //           NaN/huge via failed compare — note (int)floor of a huge/NaN
    //           float is UB, so the check must precede the int casts) or its
    //           AABB spans > kMaxCellsPerTri cells;
    //       (2) whole grid: beyond kMaxGridCells, release the grid and bail
    //           with cov=∅ — every tri kept → callers' totalKept>=ic ⇒ draw
    //           normally (the AvatarOcclusion.hs:335 no-filter contract) =
    //           occlusion off for THAT avatar only, the visually-safe direction.
    //     OPENGIRL_OCCL_GRID_GUARD=0 restores the unguarded build (repro only).
    static const bool kGuardOn = [] {
        const char* e = og_getenv("OPENGIRL_OCCL_GRID_GUARD");
        return !(e && e[0] == '0');
    }();
    const int64_t kMaxCellsPerTri = 512;
    const size_t  kMaxGridCells   = 2000000;
    size_t skippedTris = 0;
    bool   gridBailed  = false;

    // --- build the garment triangle grid: each tri into every cell its AABB
    //     touches (triCellKeys :302). ---
    std::unordered_map<int64_t, std::vector<int>> grid;
    grid.reserve(nGarTri * 2 + 16);
    for (int t = 0; t < (int)nGarTri; ++t) {
        const V3 a = gtris[(size_t)3 * t + 0];
        const V3 b = gtris[(size_t)3 * t + 1];
        const V3 c = gtris[(size_t)3 * t + 2];
        const float fx0 = std::floor(std::min(a.x, std::min(b.x, c.x)) / cell);
        const float fx1 = std::floor(std::max(a.x, std::max(b.x, c.x)) / cell);
        const float fy0 = std::floor(std::min(a.y, std::min(b.y, c.y)) / cell);
        const float fy1 = std::floor(std::max(a.y, std::max(b.y, c.y)) / cell);
        const float fz0 = std::floor(std::min(a.z, std::min(b.z, c.z)) / cell);
        const float fz1 = std::floor(std::max(a.z, std::max(b.z, c.z)) / cell);
        if (kGuardOn) {
            const bool inRange = fx0 >= -1.0e6f && fx1 <= 1.0e6f
                              && fy0 >= -1.0e6f && fy1 <= 1.0e6f
                              && fz0 >= -1.0e6f && fz1 <= 1.0e6f;   // NaN compares false
            if (!inRange) { ++skippedTris; continue; }
            const int64_t span = ((int64_t)fx1 - (int64_t)fx0 + 1)
                               * ((int64_t)fy1 - (int64_t)fy0 + 1)
                               * ((int64_t)fz1 - (int64_t)fz0 + 1);
            if (span <= 0 || span > kMaxCellsPerTri) { ++skippedTris; continue; }
        }
        const int ix0 = (int)fx0, ix1 = (int)fx1;
        const int iy0 = (int)fy0, iy1 = (int)fy1;
        const int iz0 = (int)fz0, iz1 = (int)fz1;
        for (int i = ix0; i <= ix1; ++i)
            for (int j = iy0; j <= iy1; ++j)
                for (int k = iz0; k <= iz1; ++k)
                    grid[packCell(i, j, k)].push_back(t);
        if (kGuardOn && grid.size() > kMaxGridCells) {
            gridBailed = true;
            std::unordered_map<int64_t, std::vector<int>>().swap(grid);   // release NOW
            break;
        }
    }
    if (kGuardOn && (gridBailed || skippedTris > 0)) {
        printf("[OCCL-GRID-GUARD] nGarTri=%zu cell=%.6f gridCells=%zu skippedTris=%zu bailed=%d\n",
               nGarTri, (double)cell, grid.size(), skippedTris, (int)gridBailed);
        fflush(stdout);
    }

    // --- per body vertex: covered iff a ray (central + enclosure) hits garment
    //     cloth within [minGap, maxGap] (rayHitsGarment :327). ---
    std::vector<uint8_t> cov(nv, 0);
    const float minGap = cp.cpMinGap;
    const float maxGap = cp.cpMaxGap;
    const int   minHits = cp.cpEnclosureMinHits > 1 ? cp.cpEnclosureMinHits : 1;  // max 1 (...)
    std::vector<int> cands;   // candidate tri indices (reused per vertex)
    for (size_t vi = 0; vi < nv && !gridBailed; ++vi) {
        const V3 p  = bpos[vi];
        // body verts can be NaN/huge too (same exploded-rig class) — the int
        // casts below would be UB; an out-of-range vertex is just "uncovered".
        if (kGuardOn) {
            const float fcx = std::floor(p.x / cell);
            const float fcy = std::floor(p.y / cell);
            const float fcz = std::floor(p.z / cell);
            const bool inRange = fcx >= -1.0e6f && fcx <= 1.0e6f
                              && fcy >= -1.0e6f && fcy <= 1.0e6f
                              && fcz >= -1.0e6f && fcz <= 1.0e6f;
            if (!inRange) { cov[vi] = 0; continue; }
        }
        const V3 nn = vnormalize(bnrm[vi]);
        // gather the 3x3x3 cell neighborhood candidates ONCE (Haskell `cands`).
        cands.clear();
        const int cx = cellOf(p.x, cell);
        const int cy = cellOf(p.y, cell);
        const int cz = cellOf(p.z, cell);
        for (int dx = -1; dx <= 1; ++dx)
            for (int dy = -1; dy <= 1; ++dy)
                for (int dz = -1; dz <= 1; ++dz) {
                    auto it = grid.find(packCell(cx + dx, cy + dy, cz + dz));
                    if (it != grid.end())
                        cands.insert(cands.end(), it->second.begin(), it->second.end());
                }
        if (cands.empty()) { cov[vi] = 0; continue; }

        const std::vector<V3> dirs = enclosureDirs(cp, nn);
        int nHits = 0;
        for (const V3& dir : dirs) {
            bool hit = false;
            for (int ti : cands) {
                float t = rayTriangle(p, dir,
                                      gtris[(size_t)3 * ti + 0],
                                      gtris[(size_t)3 * ti + 1],
                                      gtris[(size_t)3 * ti + 2]);
                if (t >= minGap && t <= maxGap) { hit = true; break; }
            }
            if (hit) ++nHits;
        }
        cov[vi] = (nHits >= minHits) ? 1 : 0;
    }

    // D4: record the coverage population before it is consumed (diagnostic only).
    for (size_t vi = 0; vi < nv; ++vi) if (cov[vi]) ++R.coveredVerts;

    // --- per submesh: drop a triangle ONLY when all three vertices are covered
    //     (exposedTrianglesPerFace :431, conservative all-3 drop :445). ---
    auto isCov = [&](uint32_t vi) -> bool { return vi < nv && cov[vi] != 0; };
    for (size_t ri = 0; ri < branges.size(); ++ri) {
        const auto& fr = branges[ri];
        /* [SPLIT65536] a split body's indices are run-relative: the coverage array is indexed by the absolute vertex.
         * keptFlat keeps them RELATIVE, so the filtered IB draws each face at the main slot's base for that face. */
        const uint32_t vb = (bbase && ri < bbase->size()) ? (*bbase)[ri] : 0u;
        int lo = fr.first  < 0 ? 0 : fr.first;
        int cnt = fr.second < 0 ? 0 : fr.second;
        long hiL = (long)lo + (long)cnt;
        int hi = (hiL > nIdx) ? nIdx : (int)hiL;
        const int faceStart = (int)R.keptFlat.size();
        for (int i = lo; i + 2 < hi; i += 3) {
            uint16_t a = bidx[i], b = bidx[i + 1], c = bidx[i + 2];
            if (isCov(vb + a) && isCov(vb + b) && isCov(vb + c)) continue;   // fully covered -> drop
            R.keptFlat.push_back(a);
            R.keptFlat.push_back(b);
            R.keptFlat.push_back(c);
        }
        const int faceCount = (int)R.keptFlat.size() - faceStart;
        R.ranges.push_back({ faceStart, faceCount });
    }
    return R;
}

// CpuMesh vertex position/normal accessor (garments + bodies are rigged ->
// rigVerts; matches the Haskell decodedVerts reading dmSkinnedVerts). A
// non-rigged decode leaves rigVerts empty -> contributes nothing (== Haskell).
inline size_t rigCount(const CpuMesh& m) { return m.rigVerts.size(); }
inline V3 rigPos(const CpuMesh& m, size_t i) {
    const SkinnedPBRVertex& v = m.rigVerts[i];
    return V3{ v.pos[0], v.pos[1], v.pos[2] };
}
inline V3 rigNrm(const CpuMesh& m, size_t i) {
    const SkinnedPBRVertex& v = m.rigVerts[i];
    return V3{ v.normal[0], v.normal[1], v.normal[2] };
}

// ---------------------------------------------------------------------------
// Worker pool + queues (leaked singleton; workers run for process lifetime).
// ---------------------------------------------------------------------------
// Immutable, reference-counted asset bytes. See Job::garmentAssets.
using AssetBuf = std::shared_ptr<const std::vector<uint8_t>>;

// Build an AssetBuf, copying the caller's bytes exactly once. A null/zero input
// yields a shared EMPTY vector rather than a null pointer, preserving the
// "entries are never null" invariant that keeps the read sites unconditional.
static inline AssetBuf makeAssetBuf(const uint8_t* p, uint32_t n) {
    if (p && n > 0) return std::make_shared<const std::vector<uint8_t>>(p, p + n);
    return std::make_shared<const std::vector<uint8_t>>();
}

struct Job {
    uint64_t jobId;
    uint64_t avatarKey;
    uint32_t bodyLID;
    uint32_t residentIC;
    std::vector<uint8_t> bodyAsset;
    // SHARED garment buffers (2026-07-26). Was std::vector<std::vector<uint8_t>>,
    // i.e. a private deep copy per Job. One avatar is enqueued as N separate
    // body-part Jobs that all wear the SAME garments, so the worn set was
    // memcpy'd N times on the render thread -- measured as the dominant term of
    // the arrival spike (HANDOFF-latest.md:828, enqOtherMs 219-1118 ms on
    // 1316/414 ms frames, "garment buffers duplicated PER BODY"). Sharing makes
    // it garments x bodies -> garments.
    //
    // const because the buffers are now aliased across Jobs and across worker
    // threads: nothing may mutate one in place. INVARIANT: entries are NEVER
    // null -- an absent garment/mask is a shared_ptr to an EMPTY vector, so
    // every read site can dereference unconditionally, exactly as it did when
    // these were value vectors.
    std::vector<AssetBuf> garmentAssets;
    std::vector<AssetBuf> garmentOpaque;   // per-face mask (empty = all opaque)
    OcclParams_C params;
};

struct ResultItem {
    uint64_t avatarKey;
    uint32_t bodyLID;
    uint32_t residentIC;
    bool     filter;                                   // false => draw normally
    uint64_t numberingHash = 0;                        // [9.1] numbering the filter was built in (the asset's own)
    /* [R3] the same filter in the LADDER's numbering: filled when the body's ladder is cached. The drain installs this
     * variant (remapping keptFlat through perm) only while a live handle was created from that ladder. */
    uint64_t ladderHash = 0;
    uint64_t numberingHashL = 0;
    std::vector<uint16_t> perm;
    std::vector<uint16_t> keptFlat;
    std::vector<std::pair<int32_t, int32_t>> ranges;
};

struct Pool {
    std::mutex                jm;
    std::condition_variable   jcv;
    std::deque<Job>           jobs;
    std::mutex                rm;
    std::deque<ResultItem>    results;
    std::vector<std::thread>  workers;
    std::atomic<uint64_t>     nextId{ 1 };
};

ResultItem processJob(const Job& job);   // fwd

void workerLoop(Pool* p) {
    // Name this worker for the thread ledger's Toolhelp snapshot.
    {
        static std::atomic<int> s_occlIdx{0};
        char nm[32];
        snprintf(nm, sizeof(nm), "occl-worker-%d", s_occlIdx.fetch_add(1));
        ThreadLedger_RegisterThisThread(nm);
    }
    for (;;) {
        Job job;
        {
            std::unique_lock<std::mutex> lk(p->jm);
            p->jcv.wait(lk, [&] { return !p->jobs.empty(); });
            job = std::move(p->jobs.front());
            p->jobs.pop_front();
        }
        ResultItem r = processJob(job);
        {
            std::lock_guard<std::mutex> lk(p->rm);
            p->results.push_back(std::move(r));
        }
    }
}

Pool* g_pool = nullptr;
std::once_flag g_init;

// Diagnostic outcome counters (OPENGIRL_OCCLUSION_DIAG side): why a job produced no
// filter. Read via occlusion_stats.
std::atomic<uint32_t> g_stJobs{0};         // processJob calls
std::atomic<uint32_t> g_stBodyFail{0};     // body decode/match-IC failed or empty
std::atomic<uint32_t> g_stEmptyGarment{0}; // no opaque garment triangles
std::atomic<uint32_t> g_stNothing{0};      // coverage culled nothing (or fully covered)
std::atomic<uint32_t> g_stFiltered{0};     // produced a real filtered buffer

// D4 (2026-09-15): g_stNothing MERGED two opposite diagnoses into one bucket, which is
// how a lane stays stuck -- "culled nothing because everything was kept" and "culled
// nothing because nothing was eligible" demand different fixes. g_stNothing is retained
// as their sum so occlusion_stats' out5 ABI is unchanged; these two say WHICH.
std::atomic<uint32_t> g_stKeptAll{0};       // totalKept == ic : coverage found nothing covered
std::atomic<uint32_t> g_stZeroKept{0};      // totalKept == 0  : every tri dropped, OR no submesh ranges at all

// Per-job diagnostic, gated on the SAME env the Haskell funnel line uses so one flag
// lights the whole path. Capped so a churning crowd cannot flood a log.
inline bool occlJobDiagOn() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_OCCLUSION_DIAG");
        return e && e[0] && e[0] != '0';
    }();
    return on;
}
std::atomic<uint32_t> g_stJobDiagPrinted{0};
const uint32_t kJobDiagMax = 200u;

Pool* pool() {
    std::call_once(g_init, [] {
        Pool* p = new Pool();   // intentionally leaked: workers run until process exit
        // C3 2026-08-13: sized by the ONE authority (job_system.h PoolSizing).
        // Pre-C3 this was a local clamp(hw-2, 1, 4) — one of six independent copies
        // of the same shape. The authority reproduces it exactly for every box with
        // <=8 physical cores, and keeps the ceiling of 4 by design (latency-tolerant
        // background pool; occlusion is the one row that deliberately does not scale).
        int n = (int)pool_sizing().occlWorkers;
        if (n < 1) n = 1;
        p->workers.reserve((size_t)n);
        for (int i = 0; i < n; ++i) p->workers.emplace_back(workerLoop, p);
        pool_sizing_report_actual(PSR_OCCL, (unsigned)p->workers.size());
        g_pool = p;
    });
    return g_pool;
}

// Decode the worn garments at the named LOD, emit OPAQUE faces' triangles.
// Production always passes LOD_COARSE (the cheaper ray target); the D7 coverage
// probe passes LOD_FIRST_AVAILABLE to SIZE the LOD term. `lodSel` is the only
// addition -- every other byte is the pre-D7 function.
void buildGarmentTrisLod(const Job& job, int lodSel, std::vector<V3>& out, bool ignoreMask = false) {
    for (size_t gi = 0; gi < job.garmentAssets.size(); ++gi) {
        const std::vector<uint8_t>& asset = *job.garmentAssets[gi];
        if (asset.empty()) continue;
        CpuMesh gm;
        /* [SPLIT65536] a split garment (only when it has no smaller LOD) reads its run bases below */
        if (!decode_asset_to_cpu(asset.data(), (unsigned)asset.size(), lodSel | LOD_ALLOW_RUNS, -1, gm)) continue;
        const size_t gnv = rigCount(gm);
        if (gnv == 0) continue;
        const int gnIdx = (int)gm.idx.size();
        const std::vector<uint8_t>& mask = *job.garmentOpaque[gi];
        const size_t faceCount = mask.size();
        for (size_t fi = 0; fi < gm.ranges.size(); ++fi) {
            // fi >= faceCount => opaque (matches faceCanOcclude `[] -> True`)
            bool opaque = ignoreMask || ((fi < faceCount) ? (mask[fi] != 0) : true);
            if (!opaque) continue;
            const uint32_t gb = cpu_mesh_range_base(gm, fi);
            int lo = gm.ranges[fi].start_index < 0 ? 0 : gm.ranges[fi].start_index;
            int cnt = gm.ranges[fi].index_count < 0 ? 0 : gm.ranges[fi].index_count;
            long hiL = (long)lo + (long)cnt;
            int hi = (hiL > gnIdx) ? gnIdx : (int)hiL;
            for (int i = lo; i + 2 < hi; i += 3) {
                const uint32_t a = gb + gm.idx[i], b = gb + gm.idx[i + 1], c = gb + gm.idx[i + 2];
                if (a < gnv && b < gnv && c < gnv) {
                    out.push_back(rigPos(gm, a));
                    out.push_back(rigPos(gm, b));
                    out.push_back(rigPos(gm, c));
                }
            }
        }
    }
}

inline void buildGarmentTris(const Job& job, std::vector<V3>& out) {
    buildGarmentTrisLod(job, LOD_COARSE, out);
}

// ===========================================================================
// RUNG D7 (2026-09-15) -- THE COVERAGE PROBE. Diagnostic scaffolding, DEFAULT-OFF
// (OPENGIRL_OCCL_COVER_PROBE=<N>, probe every Nth job; unset/0 = inert). ZERO
// behaviour: production's ExposedResult is computed and returned unchanged and
// this only measures it. Delete when the coverage term is settled.
//
// WHY. D6 opened the lane end to end and the realised cull came out at 4.9% of the
// addressable BoM mass where the ceiling arithmetic had assumed ~40%. The
// production test answers a YES/NO at ONE margin, which structurally cannot say
// WHY a vertex was left uncovered. This measures the DISTANCE to the nearest
// opaque garment triangle instead, so ONE leg yields all four candidate terms:
//
//   * MARGIN -- culled indices as a FUNCTION of the owner's slider 6138 across its
//     whole 0..10 cm band. That is his dial; the finding is which default serves
//     him, not a constant we pick.
//   * H2 / NORMALS (out of date since WORNNRM, 2026-12-22: the decode turns the normal
//     with the position) -- production rays along the RAW DECODED normal from a position
//     that IS BSM-baked (mesh_decode.cpp:745-746 transforms pos and copies normal
//     verbatim). If the two frames disagree the ray leaves in the wrong direction:
//     the sibling of 05905d8a, the LAMP bug where path-cut CAP normals were never
//     rotated by the path frame. The probe re-rays along the GEOMETRIC normal
//     rebuilt from the body's own BSM-baked triangles, which is in the position
//     frame BY CONSTRUCTION, and reports the angle between the two.
//   * SIGN -- how many body vertices have cloth BEHIND them (-normal), i.e. the
//     garment surface is inside the body there and a +normal ray can never hit it.
//   * GARMENT LOD -- production decodes the ray target at LOD_COARSE
//     (medium->low->high). The probe repeats the whole test against the garment's
//     FIRST_AVAILABLE (high) LOD.
//
// The probe grid uses cell = kProbeCell (10 cm = occlMarginMax), so its 3x3x3
// gather guarantees a reach of 10 cm -- a strict superset of production's reach at
// every margin in the slider band. It keeps the NaN/huge guard (those casts are UB)
// but NOT production's 512-cells-per-tri span cap, so probe-minus-production at
// m=6cm isolates the grid-guard term on its own.
// ===========================================================================
const float kProbeCell = 0.10f;   // == occlMarginMax; guarantees a 10 cm gather
const int   kProbeMargins = 10;   // m = 1..10 cm, the slider band

inline int occlCoverProbeEvery() {
    static const int n = [] {
        const char* e = og_getenv("OPENGIRL_OCCL_COVER_PROBE");
        if (!e || !*e) return 0;
        long v = atol(e);
        return (int)(v < 0 ? 0 : v);
    }();
    return n;
}
std::atomic<uint64_t> g_probeSeq{0};

struct ProbeGrid {
    std::unordered_map<int64_t, std::vector<int>> g;
    float  cell = kProbeCell;
    size_t skipped = 0;
    size_t nTri = 0;
};

void probeBuildGrid(const std::vector<V3>& tris, ProbeGrid& G) {
    const size_t nT = tris.size() / 3;
    G.nTri = nT;
    G.g.reserve(nT * 2 + 16);
    for (int t = 0; t < (int)nT; ++t) {
        const V3 a = tris[(size_t)3 * t + 0];
        const V3 b = tris[(size_t)3 * t + 1];
        const V3 c = tris[(size_t)3 * t + 2];
        const float fx0 = std::floor(std::min(a.x, std::min(b.x, c.x)) / G.cell);
        const float fx1 = std::floor(std::max(a.x, std::max(b.x, c.x)) / G.cell);
        const float fy0 = std::floor(std::min(a.y, std::min(b.y, c.y)) / G.cell);
        const float fy1 = std::floor(std::max(a.y, std::max(b.y, c.y)) / G.cell);
        const float fz0 = std::floor(std::min(a.z, std::min(b.z, c.z)) / G.cell);
        const float fz1 = std::floor(std::max(a.z, std::max(b.z, c.z)) / G.cell);
        // NaN/huge: the int casts below would be UB. This guard production has too.
        const bool inRange = fx0 >= -1.0e6f && fx1 <= 1.0e6f
                          && fy0 >= -1.0e6f && fy1 <= 1.0e6f
                          && fz0 >= -1.0e6f && fz1 <= 1.0e6f;
        if (!inRange) { ++G.skipped; continue; }
        const int64_t span = ((int64_t)fx1 - (int64_t)fx0 + 1)
                           * ((int64_t)fy1 - (int64_t)fy0 + 1)
                           * ((int64_t)fz1 - (int64_t)fz0 + 1);
        // 200k cells at 10 cm == a 58-cell axis == a 5.8 m triangle. Nothing real,
        // and far looser than production's 512, which is the point.
        if (span <= 0 || span > 200000) { ++G.skipped; continue; }
        const int ix0 = (int)fx0, ix1 = (int)fx1;
        const int iy0 = (int)fy0, iy1 = (int)fy1;
        const int iz0 = (int)fz0, iz1 = (int)fz1;
        for (int i = ix0; i <= ix1; ++i)
            for (int j = iy0; j <= iy1; ++j)
                for (int k = iz0; k <= iz1; ++k)
                    G.g[packCell(i, j, k)].push_back(t);
    }
}

// The SMALLEST forward hit distance that is >= minGap. Production asks "does ANY
// candidate hit in [minGap, maxGap]" with an early break; the minimum taken over
// t >= minGap is <= m exactly when such a hit exists, so this reproduces the
// production predicate at every margin at once. Hits BELOW minGap (cloth
// intersecting the body) are counted separately rather than silently shadowing a
// good hit further out. Returns -1 on no hit.
float probeMinT(const ProbeGrid& G, const std::vector<V3>& tris, V3 p, V3 dir,
                float minGap, uint64_t* subMinGap) {
    const float fcx = std::floor(p.x / G.cell);
    const float fcy = std::floor(p.y / G.cell);
    const float fcz = std::floor(p.z / G.cell);
    if (!(fcx >= -1.0e6f && fcx <= 1.0e6f && fcy >= -1.0e6f && fcy <= 1.0e6f
       && fcz >= -1.0e6f && fcz <= 1.0e6f)) return -1.0f;
    const int cx = (int)fcx, cy = (int)fcy, cz = (int)fcz;
    float best = -1.0f;
    for (int dx = -1; dx <= 1; ++dx)
        for (int dy = -1; dy <= 1; ++dy)
            for (int dz = -1; dz <= 1; ++dz) {
                auto it = G.g.find(packCell(cx + dx, cy + dy, cz + dz));
                if (it == G.g.end()) continue;
                for (int ti : it->second) {
                    const float t = rayTriangle(p, dir,
                                                tris[(size_t)3 * ti + 0],
                                                tris[(size_t)3 * ti + 1],
                                                tris[(size_t)3 * ti + 2]);
                    if (t < 0.0f) continue;
                    if (t < minGap) { if (subMinGap) ++*subMinGap; continue; }
                    if (best < 0.0f || t < best) best = t;
                }
            }
    return best;
}

// Indices a margin would REMOVE, under production's conservative all-3-covered
// triangle rule (compute_exposed's drop loop, counting instead of copying).
uint64_t probeCulled(const std::vector<uint8_t>& cov, const std::vector<uint16_t>& bidx,
                     const std::vector<std::pair<int32_t, int32_t>>& branges, size_t nv) {
    const int nIdx = (int)bidx.size();
    uint64_t dropped = 0;
    for (const auto& fr : branges) {
        int lo = fr.first < 0 ? 0 : fr.first;
        int cnt = fr.second < 0 ? 0 : fr.second;
        long hiL = (long)lo + (long)cnt;
        int hi = (hiL > nIdx) ? nIdx : (int)hiL;
        for (int i = lo; i + 2 < hi; i += 3) {
            const uint16_t a = bidx[i], b = bidx[i + 1], c = bidx[i + 2];
            if (a < nv && b < nv && c < nv && cov[a] && cov[b] && cov[c]) dropped += 3;
        }
    }
    return dropped;
}

// Per-vertex GEOMETRIC normals rebuilt from the body's OWN BSM-baked positions:
// area-weighted face normals accumulated onto their vertices. In the position
// frame by construction, which is precisely what the stored normal may not be.
// The merge keeps the file's winding, which has the outside in front once the BSM is
// on (mirrored or not), so the sign convention matches the stored normals' intended
// outward direction.
void probeGeoNormals(const std::vector<V3>& bpos, const std::vector<uint16_t>& bidx,
                     std::vector<V3>& out) {
    const size_t nv = bpos.size();
    out.assign(nv, V3{ 0.0f, 0.0f, 0.0f });
    for (size_t i = 0; i + 2 < bidx.size(); i += 3) {
        const uint16_t a = bidx[i], b = bidx[i + 1], c = bidx[i + 2];
        if (a >= nv || b >= nv || c >= nv) continue;
        const V3 fn = vcross(vsub(bpos[b], bpos[a]), vsub(bpos[c], bpos[a]));
        out[a] = vadd(out[a], fn); out[b] = vadd(out[b], fn); out[c] = vadd(out[c], fn);
    }
    for (size_t i = 0; i < nv; ++i) {
        const float q = vquad(out[i]);
        out[i] = (q > 1.0e-20f) ? vscale(1.0f / std::sqrt(q), out[i]) : V3{ 0.0f, 0.0f, 0.0f };
    }
}

void runCoverProbe(const Job& job, const std::vector<V3>& bpos, const std::vector<V3>& bnrm,
                   const std::vector<uint16_t>& bidx,
                   const std::vector<std::pair<int32_t, int32_t>>& branges,
                   const std::vector<V3>& gtrisCoarse, size_t prodCoveredVerts)
{
    const size_t nv = bpos.size();
    if (nv == 0) return;
    const float minGap = job.params.cpMinGap;

    ProbeGrid Gc; probeBuildGrid(gtrisCoarse, Gc);
    std::vector<V3> gtrisHi;
    buildGarmentTrisLod(job, LOD_FIRST_AVAILABLE, gtrisHi);
    ProbeGrid Gh; probeBuildGrid(gtrisHi, Gh);

    std::vector<V3> geo; probeGeoNormals(bpos, bidx, geo);

    // CO-LOCATION. "No cloth within 10 cm of this body vertex" has two very
    // different causes -- the body really is bare there, or the ray target is
    // somewhere else entirely -- and a coverage number cannot tell them apart.
    // These measure it directly: both AABBs, and how many garment triangles
    // actually land inside the body's AABB grown by 10 cm. gAll repeats the
    // COARSE soup with the sheer/alpha mask IGNORED, which sizes what
    // faceCanOcclude removes.
    auto aabb = [](const std::vector<V3>& v, V3& lo, V3& hi) {
        lo = V3{  1e30f,  1e30f,  1e30f }; hi = V3{ -1e30f, -1e30f, -1e30f };
        for (const V3& p : v) {
            if (!(p.x > -1e6f && p.x < 1e6f && p.y > -1e6f && p.y < 1e6f
               && p.z > -1e6f && p.z < 1e6f)) continue;
            lo.x = std::min(lo.x, p.x); lo.y = std::min(lo.y, p.y); lo.z = std::min(lo.z, p.z);
            hi.x = std::max(hi.x, p.x); hi.y = std::max(hi.y, p.y); hi.z = std::max(hi.z, p.z);
        }
    };
    V3 bLo, bHi, gLo, gHi; aabb(bpos, bLo, bHi); aabb(gtrisCoarse, gLo, gHi);
    const float pad = 0.10f;
    auto nearBody = [&](const std::vector<V3>& tris) {
        uint64_t n = 0;
        for (size_t t = 0; t + 2 < tris.size(); t += 3) {
            float tlo[3] = { std::min(tris[t].x, std::min(tris[t+1].x, tris[t+2].x)),
                             std::min(tris[t].y, std::min(tris[t+1].y, tris[t+2].y)),
                             std::min(tris[t].z, std::min(tris[t+1].z, tris[t+2].z)) };
            float thi[3] = { std::max(tris[t].x, std::max(tris[t+1].x, tris[t+2].x)),
                             std::max(tris[t].y, std::max(tris[t+1].y, tris[t+2].y)),
                             std::max(tris[t].z, std::max(tris[t+1].z, tris[t+2].z)) };
            if (thi[0] >= bLo.x - pad && tlo[0] <= bHi.x + pad
             && thi[1] >= bLo.y - pad && tlo[1] <= bHi.y + pad
             && thi[2] >= bLo.z - pad && tlo[2] <= bHi.z + pad) ++n;
        }
        return n;
    };
    const uint64_t nearC = nearBody(gtrisCoarse);
    const uint64_t nearH = nearBody(gtrisHi);
    std::vector<V3> gtrisAll;
    buildGarmentTrisLod(job, LOD_COARSE, gtrisAll, /*ignoreMask=*/true);
    const size_t gAll = gtrisAll.size() / 3;
    const uint64_t nearA = nearBody(gtrisAll);

    std::vector<float> tRaw(nv, -1.0f), tGeo(nv, -1.0f), tHi(nv, -1.0f);
    uint64_t subRaw = 0, negHit = 0, angGt15 = 0, angGt45 = 0, geoZero = 0;
    double angSum = 0.0; float angMax = 0.0f; uint64_t angN = 0;

    for (size_t vi = 0; vi < nv; ++vi) {
        const V3 p  = bpos[vi];
        const V3 nr = vnormalize(bnrm[vi]);
        const V3 ng = geo[vi];
        tRaw[vi] = probeMinT(Gc, gtrisCoarse, p, nr, minGap, &subRaw);
        tHi[vi]  = probeMinT(Gh, gtrisHi,     p, nr, minGap, nullptr);
        if (vquad(ng) > 0.5f) {
            tGeo[vi] = probeMinT(Gc, gtrisCoarse, p, ng, minGap, nullptr);
            float d = vdot(nr, ng);
            d = d > 1.0f ? 1.0f : (d < -1.0f ? -1.0f : d);
            const float a = std::acos(d) * 180.0f / kPi;
            angSum += (double)a; ++angN;
            if (a > angMax) angMax = a;
            if (a > 15.0f) ++angGt15;
            if (a > 45.0f) ++angGt45;
        } else ++geoZero;
        const V3 back = V3{ -nr.x, -nr.y, -nr.z };
        const float tb = probeMinT(Gc, gtrisCoarse, p, back, minGap, nullptr);
        if (tb >= 0.0f && tb <= 0.06f) ++negHit;
    }

    // Distance histogram of the nearest COARSE cloth along the RAW normal.
    // Bands (cm): [0,1) [1,2) [2,3) [3,4) [4,6) [6,8) [8,10) none
    uint64_t hist[8] = { 0, 0, 0, 0, 0, 0, 0, 0 };
    for (size_t vi = 0; vi < nv; ++vi) {
        const float t = tRaw[vi];
        if (t < 0.0f)       ++hist[7];
        else if (t < 0.01f) ++hist[0];
        else if (t < 0.02f) ++hist[1];
        else if (t < 0.03f) ++hist[2];
        else if (t < 0.04f) ++hist[3];
        else if (t < 0.06f) ++hist[4];
        else if (t < 0.08f) ++hist[5];
        else                ++hist[6];
    }

    uint64_t covR[kProbeMargins], culR[kProbeMargins];
    uint64_t covG[kProbeMargins], culG[kProbeMargins];
    uint64_t covH[kProbeMargins], culH[kProbeMargins];
    std::vector<uint8_t> cov(nv, 0);
    auto sweep = [&](const std::vector<float>& tv, uint64_t* covOut, uint64_t* culOut) {
        for (int mi = 0; mi < kProbeMargins; ++mi) {
            const float m = 0.01f * (float)(mi + 1);
            uint64_t n = 0;
            for (size_t vi = 0; vi < nv; ++vi) {
                const bool c = (tv[vi] >= 0.0f && tv[vi] <= m);
                cov[vi] = c ? 1 : 0; if (c) ++n;
            }
            covOut[mi] = n;
            culOut[mi] = probeCulled(cov, bidx, branges, nv);
        }
    };
    sweep(tRaw, covR, culR);
    sweep(tGeo, covG, culG);
    sweep(tHi,  covH, culH);

    char bufR[192], bufG[192], bufH[192];
    auto fmt = [](char* b, size_t n, const uint64_t* v) {
        int o = 0;
        for (int i = 0; i < kProbeMargins && o < (int)n - 1; ++i)
            o += std::snprintf(b + o, n - o, i ? ",%llu" : "%llu", (unsigned long long)v[i]);
    };
    fmt(bufR, sizeof(bufR), culR); fmt(bufG, sizeof(bufG), culG); fmt(bufH, sizeof(bufH), culH);

    printf("[OCCL-PROBE] job=%llu lid=%u nv=%zu ic=%zu prodCov=%zu"
           " bAABB=%.2f,%.2f,%.2f..%.2f,%.2f,%.2f gAABB=%.2f,%.2f,%.2f..%.2f,%.2f,%.2f"
           " gAll=%zu near=C%llu/H%llu/A%llu"
           " gC=%zu/%zu gH=%zu/%zu"
           " hist=%llu/%llu/%llu/%llu/%llu/%llu/%llu/none%llu"
           " sub=%llu neg=%llu"
           " ang=%.2f/%.2f gt15=%llu gt45=%llu geo0=%llu"
           " cov6=R%llu/G%llu/H%llu"
           " culR=[%s] culG=[%s] culH=[%s]\n",
           (unsigned long long)job.jobId, job.bodyLID, nv, bidx.size(), prodCoveredVerts,
           (double)bLo.x, (double)bLo.y, (double)bLo.z, (double)bHi.x, (double)bHi.y, (double)bHi.z,
           (double)gLo.x, (double)gLo.y, (double)gLo.z, (double)gHi.x, (double)gHi.y, (double)gHi.z,
           gAll, (unsigned long long)nearC, (unsigned long long)nearH, (unsigned long long)nearA,
           Gc.nTri, Gc.skipped, Gh.nTri, Gh.skipped,
           (unsigned long long)hist[0], (unsigned long long)hist[1], (unsigned long long)hist[2],
           (unsigned long long)hist[3], (unsigned long long)hist[4], (unsigned long long)hist[5],
           (unsigned long long)hist[6], (unsigned long long)hist[7],
           (unsigned long long)subRaw, (unsigned long long)negHit,
           angN ? angSum / (double)angN : 0.0, (double)angMax,
           (unsigned long long)angGt15, (unsigned long long)angGt45, (unsigned long long)geoZero,
           (unsigned long long)covR[5], (unsigned long long)covG[5], (unsigned long long)covH[5],
           bufR, bufG, bufH);
    fflush(stdout);
}

ResultItem processJob(const Job& job) {
    g_stJobs.fetch_add(1);
    ResultItem r;
    r.avatarKey  = job.avatarKey;
    r.bodyLID    = job.bodyLID;
    r.residentIC = job.residentIC;
    r.filter     = false;

    // 1. decode the body at the RESIDENT LOD (matched index count).
    CpuMesh body;
    /* [SPLIT65536] a resident split HIGH is matched as split: same run-relative indices, same numbering hash */
    if (!decode_asset_to_cpu(job.bodyAsset.data(), (unsigned)job.bodyAsset.size(),
                             LOD_MATCH_IC | LOD_ALLOW_RUNS, (int)job.residentIC, body)) {
        g_stBodyFail.fetch_add(1);
        return r;   // decode fail / no matching LOD -> draw normally
    }
    /* [residency review 9.1 -> R3] THE FILTER MUST BE DRAWN IN THE RESIDENT'S NUMBERING. The resident body is either
     * HIGH in the asset's own numbering (this decode's) or, created from its ladder, the ladder's LEVEL 0: the same
     * triangles in the same order, renumbered through the ladder's perm[] (an index COUNT match proves neither).
     * Stamp the asset numbering, and when the ladder is cached also the ladder numbering; the drain picks the variant
     * whose ladder is live, and the draw refuses any fib whose numbering hash differs from the main slot's. */
    g_occlNum[0].fetch_add(1, std::memory_order_relaxed);
    r.numberingHash = mesh_numbering_hash(body.idx.data(), body.idx.size(), rigCount(body));
    if (occl_numbering_fix_enabled() && body.rangeBase.empty()) {   /* [SPLIT65536] a split body has no ladder */
        uint64_t lh = 0; uint32_t lv = 0;
        if (ladder_pool::perm_for_asset(job.bodyAsset.data(), (uint32_t)job.bodyAsset.size(),
                                        (uint32_t)rigCount(body), r.perm, lh, lv) && r.perm.size() == rigCount(body)) {
            std::vector<uint16_t> rem(body.idx.size());
            bool okp = true;
            for (size_t k = 0; okp && k < body.idx.size(); ++k) {
                const uint16_t x = body.idx[k];
                okp = x < r.perm.size() && r.perm[x] != 0xFFFFu;
                if (okp) rem[k] = r.perm[x];
            }
            if (okp) {
                r.ladderHash = lh;
                r.numberingHashL = mesh_numbering_hash(rem.data(), rem.size(), lv);
                g_occlNum[1].fetch_add(1, std::memory_order_relaxed);
            } else {
                r.perm.clear();
            }
        } else {
            r.perm.clear();
        }
    }
    const size_t nv = rigCount(body);
    const int    ic = (int)body.idx.size();
    if (nv == 0 || ic == 0) { g_stBodyFail.fetch_add(1); return r; }
    r.residentIC = (uint32_t)ic;

    // 2. opaque garment triangle soup (COARSE LOD).
    std::vector<V3> gtris;
    buildGarmentTris(job, gtris);
    if (gtris.empty()) { g_stEmptyGarment.fetch_add(1); return r; }   // nothing to cull

    // 3. body geometry views (pos + nrm = with the bind shape [WORNNRM]).
    std::vector<V3> bpos, bnrm;
    bpos.reserve(nv); bnrm.reserve(nv);
    for (size_t i = 0; i < nv; ++i) { bpos.push_back(rigPos(body, i)); bnrm.push_back(rigNrm(body, i)); }
    std::vector<std::pair<int32_t, int32_t>> branges;
    branges.reserve(body.ranges.size());
    for (const auto& rg : body.ranges) branges.push_back({ rg.start_index, rg.index_count });

    // 4. coverage.
    ExposedResult ex = compute_exposed(bpos, bnrm, body.idx, branges, gtris, job.params, &body.rangeBase);
    const int totalKept = (int)ex.keptFlat.size();

    // 5. filter only when something was culled and the body isn't fully covered
    //    (AvatarOcclusion.hs:335 — totalKept>=ic or ==0 => draw normally).
    const bool didFilter = (totalKept > 0 && totalKept < ic);

    // D7 COVERAGE PROBE -- measurement only, and deliberately AFTER didFilter so it
    // cannot reach anything the result depends on. Runs on every Nth job so the
    // sample spans the whole leg (load-in AND steady state) at a bounded cost.
    {
        const int every = occlCoverProbeEvery();
        if (every > 0 && body.rangeBase.empty()) {   /* [SPLIT65536] the probe reads unsplit numbering only */
            const uint64_t s = g_probeSeq.fetch_add(1);
            if ((s % (uint64_t)every) == 0)
                runCoverProbe(job, bpos, bnrm, body.idx, branges, gtris, ex.coveredVerts);
        }
    }

    // D4: the 8 fields that discriminate the four ways this can produce no filter.
    //   branges==0            -> no faces were ever considered (the loop body never ran)
    //   cov==0 with gtri>0    -> the cloth never registers (frame/LOD), not a face problem
    //   cov healthy, kept==ic -> the all-3-vertices drop rule, not coverage
    //   nv/ic tiny            -> this is not the body we think it is
    if (occlJobDiagOn() && g_stJobDiagPrinted.fetch_add(1) < kJobDiagMax) {
        // The residentIC-matched decode alone cannot say whether a 10-triangle body is a
        // TINY ATTACHMENT or a real body whose resident slot holds a decimated LOD -- and
        // those are opposite findings. Decode the SAME asset at its own top LOD and print
        // both. assetNv/assetIc >> nv/ic => the cull is operating on lowest-LOD geometry.
        CpuMesh top;
        size_t assetNv = 0; int assetIc = 0;
        if (decode_asset_to_cpu(job.bodyAsset.data(), (unsigned)job.bodyAsset.size(),
                                LOD_FIRST_AVAILABLE | LOD_ALLOW_RUNS, -1, top)) {   /* [SPLIT65536] the true top LOD */
            assetNv = rigCount(top); assetIc = (int)top.idx.size();
        }
        printf("[OCCL-JOB] lid=%u residentIC=%u nv=%zu ic=%d branges=%zu gtri=%zu cov=%zu kept=%d"
               " assetNv=%zu assetIc=%d assetRanges=%zu verdict=%s\n",
               job.bodyLID, job.residentIC, nv, ic, branges.size(), gtris.size() / 3,
               ex.coveredVerts, totalKept, assetNv, assetIc, top.ranges.size(),
               didFilter ? "FILTERED" : (totalKept == 0 ? "ZERO-KEPT" : "KEPT-ALL"));
        fflush(stdout);
    }

    if (didFilter) {
        g_stFiltered.fetch_add(1);
        r.filter   = true;
        r.keptFlat = std::move(ex.keptFlat);
        r.ranges   = std::move(ex.ranges);
    } else {
        g_stNothing.fetch_add(1);
        if (totalKept == 0) g_stZeroKept.fetch_add(1); else g_stKeptAll.fetch_add(1);
    }
    return r;
}

// L2-i1 (2026-07-10): result-identity fingerprint. FNV-1a 64 over a drained filter
// (residentIC + kept-index bytes + submesh ranges). The OPENGIRL_OCCL_IDCACHE reduce
// skips re-enqueuing a body whose identity key is unchanged; its shadow oracle re-fires
// anyway and compares this fingerprint against the installed filter's stored one to prove
// a skip would have been byte-identical (a mismatch = the invisible/over-cull class the
// requirement bans). Deterministic, ~kilobytes/call, only on filtered drains. No behaviour.
inline uint64_t occl_result_hash(const std::vector<uint16_t>& kept,
                                 const std::vector<std::pair<int32_t, int32_t>>& ranges,
                                 uint32_t residentIC) {
    uint64_t h = 0xcbf29ce484222325ULL;
    auto mix8  = [&](uint8_t b)  { h ^= b; h *= 0x100000001b3ULL; };
    auto mix32 = [&](uint32_t v) { mix8((uint8_t)v); mix8((uint8_t)(v >> 8));
                                   mix8((uint8_t)(v >> 16)); mix8((uint8_t)(v >> 24)); };
    mix32(residentIC);
    mix32((uint32_t)kept.size());
    for (uint16_t k : kept) { mix8((uint8_t)k); mix8((uint8_t)(k >> 8)); }
    mix32((uint32_t)ranges.size());
    for (const auto& r : ranges) { mix32((uint32_t)r.first); mix32((uint32_t)r.second); }
    return h;
}

// STAGED-ENQUEUE ORACLE (2026-07-10): FNV-1a 64 over an assembled Job's raw bytes —
// body, then each garment's asset bytes followed by its opaque-mask bytes, in worn order.
// Same seed/prime as the Haskell fnv1a64, so the render-thread caller can assert the
// incrementally-STAGED Job is byte-identical to the ONE-SHOT Job the disabled path builds
// (any dropped/reordered/corrupted garment or wrong body diverges the hash). Oracle leg
// only (walks every byte again) — never on the ship path.
inline uint64_t occl_job_hash(const Job& job) {
    uint64_t h = 0xcbf29ce484222325ULL;
    for (uint8_t b : job.bodyAsset) { h ^= b; h *= 0x100000001b3ULL; }
    for (size_t gi = 0; gi < job.garmentAssets.size(); ++gi) {
        for (uint8_t b : *job.garmentAssets[gi]) { h ^= b; h *= 0x100000001b3ULL; }
        if (gi < job.garmentOpaque.size())
            for (uint8_t b : *job.garmentOpaque[gi]) { h ^= b; h *= 0x100000001b3ULL; }
    }
    return h;
}

} // anonymous namespace

// ---------------------------------------------------------------------------
// L2-i0 (2026-07-10): OCCL drain-frame attribution instrument.
// The 182-855ms occl evict spike lands on mod-1+ DRAIN frames where no timer
// existed (the [OCCLSPIKE] profiler only covers the mod-0 scan). This per-frame
// accumulator splits the two un-instrumented render-thread costs on the drain
// frame — (a) Renderer_CreateBuffer per filtered body in occlusion_drain_one,
// (b) the whole-asset memcpy in occlusion_enqueue — plus createMsMax to expose
// (c) a single heap-growth CreateBuffer stall vs many cheap builds. It is
// written ONLY on the render thread (both call sites are render-thread-only, same
// convention as g_occlFiltered — no lock) and drained+reset every frame by the
// Haskell [OCCL-DRAINSPIKE] print via occlusion_frame_stats. Instrument only:
// zero behaviour change. OPENGIRL_OCCL_DRAINSPIKE=0 opts the accumulation out
// (both sides inert).
static bool occl_drainspike_on() {
    // Diagnostic default-OFF (owner directive 2026-09-07); opt-in with =1. Kept
    // consistent with the Haskell side (AvatarOcclusion.hs occlDrainSpikeEnabled).
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_OCCL_DRAINSPIKE");
        return e && e[0] == '1';
    }();
    return on;
}
// STAGED-ENQUEUE oracle/negctl legs (throwaway, default-OFF). ORACLE: fingerprint the
// committed staged Job so the caller can assert byte-identity vs the one-shot Job. NEGCTL:
// corrupt one staged garment's first byte before commit so the oracle MUST fire mism>0
// (liveness proof). Read once at startup.
static bool occl_staged_oracle_on() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_OCCL_STAGED_ORACLE");
        return e && (e[0] == '1' || e[0] == 't');
    }();
    return on;
}
static bool occl_staged_negctl_on() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_OCCL_STAGED_NEGCTL");
        return e && (e[0] == '1' || e[0] == 't');
    }();
    return on;
}
struct OcclFrameStats {
    uint64_t createN;        // # Renderer_CreateBuffer calls this frame (filtered-ib builds)
    double   createMsTotal;  // total ms in Renderer_CreateBuffer
    double   createMsMax;    // slowest single CreateBuffer this frame (heap-growth-stall detector)
    uint64_t bytesBuilt;     // total filtered-index bytes built this frame
    double   enqMemcpyMs;    // total ms in occlusion_enqueue whole-asset memcpy this frame
};
static OcclFrameStats g_occlFrameStats = {0, 0.0, 0.0, 0, 0.0};

// ===========================================================================
// C ABI
// ===========================================================================
extern "C" {

RENDERER_API uint64_t occlusion_enqueue(uint64_t avatarKey, uint32_t bodyLID,
                           const uint8_t* bodyAsset, uint32_t bodyLen,
                           uint32_t residentIndexCount,
                           const OcclGarment_C* garments, uint32_t nGarments,
                           const OcclParams_C* params) {
    if (!bodyAsset || bodyLen == 0 || !params) return 0;
    Pool* p = pool();
    if (!p) return 0;

    Job job;
    job.avatarKey  = avatarKey;
    job.bodyLID    = bodyLID;
    job.residentIC = residentIndexCount;
    job.params     = *params;
    // L2-i0: time the whole-asset memcpy (the occl-spike (b) candidate). Render-thread.
    const bool _dsOn = occl_drainspike_on();
    std::chrono::steady_clock::time_point _e0;
    if (_dsOn) _e0 = std::chrono::steady_clock::now();
    job.bodyAsset.assign(bodyAsset, bodyAsset + bodyLen);
    job.garmentAssets.reserve(nGarments);
    job.garmentOpaque.reserve(nGarments);
    for (uint32_t i = 0; i < nGarments; ++i) {
        const OcclGarment_C& g = garments[i];
        // makeAssetBuf handles the null/zero cases, so BOTH branches produce a
        // non-null shared_ptr. Do not "simplify" either of these to
        // emplace_back() -- that default-constructs a NULL shared_ptr and the
        // worker dereferences these unconditionally.
        job.garmentAssets.push_back(makeAssetBuf(g.asset, g.assetLen));
        job.garmentOpaque.push_back(makeAssetBuf(g.opaquePerFace, g.faceCount));
    }
    if (_dsOn) {
        auto _e1 = std::chrono::steady_clock::now();
        g_occlFrameStats.enqMemcpyMs += std::chrono::duration<double, std::milli>(_e1 - _e0).count();
    }

    uint64_t id = p->nextId.fetch_add(1);
    job.jobId = id;
    {
        std::lock_guard<std::mutex> lk(p->jm);
        p->jobs.push_back(std::move(job));
    }
    p->jcv.notify_one();
    return id;
}

// One avatar, N body parts, ONE copy of the worn set. See occlusion.h.
//
// This is the whole point of the shared-buffer change: N calls to
// occlusion_enqueue copy the same garments N times on the render thread, which
// HANDOFF-latest.md:828 measured as the dominant term of the arrival spike.
// Here the garments are copied ONCE and every body Job shares them.
RENDERER_API uint32_t occlusion_enqueue_batch(const uint64_t* avatarKeys,
                           const uint32_t* bodyLIDs,
                           const uint8_t* const* bodyAssets, const uint32_t* bodyLens,
                           const uint32_t* residentICs, uint32_t nBodies,
                           const OcclGarment_C* garments, uint32_t nGarments,
                           const OcclParams_C* params, uint64_t* outJobIds) {
    // avatarKeys is per body — collapsing it would mis-correlate the drain.
    if (!avatarKeys || !bodyLIDs || !bodyAssets || !bodyLens || !residentICs
        || nBodies == 0 || !params)
        return 0;
    Pool* p = pool();
    if (!p) return 0;

    const bool _dsOn = occl_drainspike_on();
    std::chrono::steady_clock::time_point _e0;
    if (_dsOn) _e0 = std::chrono::steady_clock::now();

    // THE copy of the worn set — once, not once per body.
    std::vector<AssetBuf> sharedAssets;
    std::vector<AssetBuf> sharedOpaque;
    sharedAssets.reserve(nGarments);
    sharedOpaque.reserve(nGarments);
    for (uint32_t i = 0; i < nGarments; ++i) {
        const OcclGarment_C& g = garments[i];
        sharedAssets.push_back(makeAssetBuf(g.asset, g.assetLen));
        sharedOpaque.push_back(makeAssetBuf(g.opaquePerFace, g.faceCount));
    }

    uint32_t accepted = 0;
    for (uint32_t b = 0; b < nBodies; ++b) {
        // Skip a bad body rather than failing the batch: one unreadable part
        // must not cost the avatar its other parts' occlusion.
        if (!bodyAssets[b] || bodyLens[b] == 0) {
            if (outJobIds) outJobIds[b] = 0;
            continue;
        }
        Job job;
        job.avatarKey  = avatarKeys[b];
        job.bodyLID    = bodyLIDs[b];
        job.residentIC = residentICs[b];
        job.params     = *params;
        // The body asset is genuinely per-part, so it is still copied per Job.
        job.bodyAsset.assign(bodyAssets[b], bodyAssets[b] + bodyLens[b]);
        // Shared: refcount bumps, no bytes moved.
        job.garmentAssets = sharedAssets;
        job.garmentOpaque = sharedOpaque;

        const uint64_t id = p->nextId.fetch_add(1);
        job.jobId = id;
        {
            std::lock_guard<std::mutex> lk(p->jm);
            p->jobs.push_back(std::move(job));
        }
        p->jcv.notify_one();
        if (outJobIds) outJobIds[b] = id;
        ++accepted;
    }

    if (_dsOn) {
        auto _e1 = std::chrono::steady_clock::now();
        g_occlFrameStats.enqMemcpyMs += std::chrono::duration<double, std::milli>(_e1 - _e0).count();
    }
    return accepted;
}

// ---------------------------------------------------------------------------
// STAGED / BUDGETED ENQUEUE (2026-07-10, ARRIVAL-COST reduction)
// ---------------------------------------------------------------------------
// One active staging slot, assembled incrementally by the render thread over N frames
// (the caller budgets bytes/frame). The committed Job is byte-identical to the one-shot
// occlusion_enqueue Job, so the worker consumes it unchanged. Render-thread only (no lock;
// same convention as g_occlFiltered). The stage-add memcpies accumulate into the SAME
// [OCCL-DRAINSPIKE] enqMemcpyMs bucket as the one-shot memcpy — the instrument now sees the
// per-frame slice instead of one big pop.
struct OcclStagingSlot {
    bool active = false;
    Job  job;
};
static OcclStagingSlot g_occlStage;

RENDERER_API int occlusion_stage_begin(uint64_t avatarKey, uint32_t bodyLID,
                           uint32_t residentIndexCount, const OcclParams_C* params) {
    if (!params) return 0;
    g_occlStage.active = true;
    g_occlStage.job = Job{};                       // fresh (drop any prior active slot)
    g_occlStage.job.avatarKey  = avatarKey;
    g_occlStage.job.bodyLID    = bodyLID;
    g_occlStage.job.residentIC = residentIndexCount;
    g_occlStage.job.params     = *params;
    return 1;
}

RENDERER_API int occlusion_stage_add_garment(const uint8_t* bytes, uint32_t len,
                           const uint8_t* opaqueMask, uint32_t maskLen) {
    if (!g_occlStage.active) return 0;
    // Time the copy into the same enqMemcpyMs bucket as the one-shot path (render-thread).
    const bool _dsOn = occl_drainspike_on();
    std::chrono::steady_clock::time_point _e0;
    if (_dsOn) _e0 = std::chrono::steady_clock::now();
    // Never emplace_back() here — see the note in occlusion_enqueue; a
    // default-constructed shared_ptr is NULL and the worker derefs these.
    g_occlStage.job.garmentAssets.push_back(makeAssetBuf(bytes, len));
    g_occlStage.job.garmentOpaque.push_back(makeAssetBuf(opaqueMask, maskLen));
    if (_dsOn) {
        auto _e1 = std::chrono::steady_clock::now();
        g_occlFrameStats.enqMemcpyMs += std::chrono::duration<double, std::milli>(_e1 - _e0).count();
    }
    return 1;
}

RENDERER_API int occlusion_stage_add_body(const uint8_t* bytes, uint32_t len) {
    if (!g_occlStage.active) return 0;
    const bool _dsOn = occl_drainspike_on();
    std::chrono::steady_clock::time_point _e0;
    if (_dsOn) _e0 = std::chrono::steady_clock::now();
    if (bytes && len > 0) g_occlStage.job.bodyAsset.assign(bytes, bytes + len);
    if (_dsOn) {
        auto _e1 = std::chrono::steady_clock::now();
        g_occlFrameStats.enqMemcpyMs += std::chrono::duration<double, std::milli>(_e1 - _e0).count();
    }
    return 1;
}

RENDERER_API uint64_t occlusion_stage_commit(uint64_t* outJobHash) {
    if (outJobHash) *outJobHash = 0;
    if (!g_occlStage.active) return 0;
    // NEGCTL (throwaway): corrupt one staged garment's first byte so the caller's CLEAN
    // expected-hash disagrees with the actual-hash below → the oracle MUST fire mism>0.
    if (occl_staged_negctl_on()) {
        // COPY-ON-WRITE. The buffers are shared and const now, so the old
        // in-place `g[0] ^= 0xFF` is both illegal and, worse, would corrupt
        // every other Job aliasing the same garment. Replace this one entry
        // with a private mutated copy instead — the diagnostic is unchanged,
        // the blast radius is one Job.
        for (auto& g : g_occlStage.job.garmentAssets) {
            if (g && !g->empty()) {
                std::vector<uint8_t> corrupted = *g;
                corrupted[0] ^= 0xFF;
                g = std::make_shared<const std::vector<uint8_t>>(std::move(corrupted));
                break;
            }
        }
    }
    // ORACLE (throwaway): fingerprint the assembled Job so the caller can assert it equals
    // its independently-computed expected hash (byte-identity of the staged vs one-shot Job).
    if (outJobHash && occl_staged_oracle_on())
        *outJobHash = occl_job_hash(g_occlStage.job);
    Pool* p = pool();
    if (!p) { g_occlStage.active = false; g_occlStage.job = Job{}; return 0; }
    uint64_t id = p->nextId.fetch_add(1);
    g_occlStage.job.jobId = id;
    {
        std::lock_guard<std::mutex> lk(p->jm);
        p->jobs.push_back(std::move(g_occlStage.job));   // SAME Job struct + worker path as enqueue
    }
    p->jcv.notify_one();
    g_occlStage.active = false;
    g_occlStage.job = Job{};                              // clear the moved-from slot
    return id;
}

RENDERER_API void occlusion_stage_abort(void) {
    g_occlStage.active = false;
    g_occlStage.job = Job{};
}

// ---------------------------------------------------------------------------
// STEP-7 loop-delete #4: ENGINE-persisted filtered ib. occlusion_drain_one (render
// thread) stores the filtered ib + ranges here so the engine self-build
// (buildRiggedSkinInputOwn) can read it DIRECTLY, decoupled from the Haskell
// dispatchRigged occlVb feed. Key = bodyLID (== obj.localId == g_riggedDecisions key).
// Overwrite on re-fire (the old fib leaks — leak-don't-free, device-lost-safe). Erase
// on no-filter (body draws full again). Render-thread only (no lock; same convention as
// the draw_builder g_* tables). ⚠ threading: freeze before any parallel skin-build region.
struct OcclFilteredEntry {
    uint64_t fib;
    uint32_t residentIC;
    uint32_t nRanges;
    int32_t  firsts[64];
    int32_t  counts[64];
    uint64_t keptHash;   // L2-i1: result-identity fingerprint of the installed filter (shadow oracle)
    uint64_t numberingHash;   // [residency review 9.1] numbering the fib indexes (0 = unknown)
};
static std::unordered_map<uint32_t, OcclFilteredEntry> g_occlFiltered;

// ⑨ DIRTY-GATE HOOK (2026-07-10, skinned per-avatar dirty gate — BoxName G1 consumer):
// body LIDs whose installed occl filter CHANGED (install, no-filter clear, or hygiene
// erase). A changed filter changes the body's ib/ranges → its draw records → the avatar
// must re-assemble. The skinned build drains this at build start (in-DLL call is fine;
// RENDERER_API for tooling). Render-thread only — all three mutation sites AND the
// consumer are render-thread, no lock. Entries persist until drained (no per-frame
// reset ⇒ a lagging consumer loses nothing); duplicates possible, treat as a set.
static std::vector<uint32_t> g_occlTouchedLids;
static inline void occl_touch_lid(uint32_t bodyLID) { g_occlTouchedLids.push_back(bodyLID); }

RENDERER_API uint32_t occl_touched_lids_drain(uint32_t* out, uint32_t cap) {
    uint32_t n = (uint32_t)g_occlTouchedLids.size(); if (n > cap) n = cap;
    for (uint32_t i = 0; i < n; ++i) out[i] = g_occlTouchedLids[i];
    if ((size_t)n >= g_occlTouchedLids.size()) g_occlTouchedLids.clear();
    else g_occlTouchedLids.erase(g_occlTouchedLids.begin(), g_occlTouchedLids.begin() + n);
    return n;
}

RENDERER_API int occlusion_drain_one(uint64_t* outAvatarKey, uint32_t* outBodyLID,
                        uint64_t* outBufferHandle, uint32_t* outResidentIC,
                        int32_t* outRangeFirsts, int32_t* outRangeCounts,
                        uint32_t rangeCap, uint32_t* outNumRanges,
                        uint64_t* outKeptHash) {
    Pool* p = pool();
    if (!p) return 0;
    ResultItem r;
    {
        std::lock_guard<std::mutex> lk(p->rm);
        if (p->results.empty()) return 0;
        r = std::move(p->results.front());
        p->results.pop_front();
    }
    /* I-FB1 (2026-08-13) — OBSERVATIONAL, not a barrier. Below this point the drain
     * mutates `g_occlFiltered`, which the skinned build reads per candidate in
     * skBuildSlot. Reached from OpenGirl.hs:11242, ahead of every barrier site in the
     * frame. Stamped AFTER the early-outs so it marks a real mutation, not a poll.
     * See engine_query_frustum_membership for the twin, and _FB1_RESULT_2026-08-13.md. */
    Renderer_NoteEarliestJoinCandidate("occlusion_drain_one");
    /* ★ FB1S M-7 barrier: below this point the drain MUTATES g_occlFiltered, which the
     * skinned build reads per candidate in skBuildSlot. Same reasoning as the
     * frameNearbyEnsure twin — measured free on this capture (nDrained=0 in both FB1
     * legs), shipped regardless because that is traffic, not structure. BOTH arms. */
    Renderer_CallerMutationBarrier("occlusion_drain_one");
    if (outAvatarKey)  *outAvatarKey  = r.avatarKey;
    if (outBodyLID)    *outBodyLID    = r.bodyLID;
    if (outResidentIC) *outResidentIC = r.residentIC;
    if (outNumRanges)  *outNumRanges  = 0;
    if (outBufferHandle) *outBufferHandle = 0;
    if (outKeptHash)   *outKeptHash   = 0;   // L2-i1: 0 = "draw normally" (no filter) fingerprint

    if (!r.filter || r.keptFlat.empty()) {
        if (g_occlFiltered.erase(r.bodyLID))         // STEP-7 #4: body no longer occluded -> engine draws full
            occl_touch_lid(r.bodyLID);               // ⑨ filter cleared ⇒ body's ranges changed
        return 1;   // draw normally (handle 0)
    }

    /* [R3] a body created from its ladder draws in the ladder's numbering: remap the kept triangles through perm[]
     * (positions in the list, hence the ranges, are unchanged) and stamp the ladder numbering. */
    if (r.ladderHash != 0 && !r.perm.empty() && mesh_cache_ladder_live(r.ladderHash)) {
        bool okp = true;
        for (uint16_t x : r.keptFlat) if (x >= r.perm.size() || r.perm[x] == 0xFFFFu) { okp = false; break; }
        if (okp) {
            for (uint16_t& x : r.keptFlat) x = r.perm[x];
            r.numberingHash = r.numberingHashL;
            g_occlNum[2].fetch_add(1, std::memory_order_relaxed);
        }
    }
    // build the filtered index buffer on the RENDER THREAD (this call).
    const uint32_t bytes = (uint32_t)(r.keptFlat.size() * sizeof(uint16_t));
    // L2-i0: time this CreateBuffer (the occl-spike (a) buffer-build + (c) heap-growth-stall
    // candidates — createMsMax separates one big stall from many cheap builds). Render-thread.
    const bool _dsOn = occl_drainspike_on();
    std::chrono::steady_clock::time_point _t0;
    if (_dsOn) _t0 = std::chrono::steady_clock::now();
    BufferHandle ib = Renderer_CreateBuffer(BufferType::Index, bytes, r.keptFlat.data());
    if (_dsOn) {
        auto _t1 = std::chrono::steady_clock::now();
        double _ms = std::chrono::duration<double, std::milli>(_t1 - _t0).count();
        g_occlFrameStats.createN       += 1;
        g_occlFrameStats.createMsTotal += _ms;
        if (_ms > g_occlFrameStats.createMsMax) g_occlFrameStats.createMsMax = _ms;
        g_occlFrameStats.bytesBuilt    += bytes;
    }
    if (ib == INVALID_BUFFER) return 1;              // alloc failed -> draw normally

    if (outBufferHandle) *outBufferHandle = (uint64_t)ib;
    uint32_t n = (uint32_t)r.ranges.size();
    if (n > rangeCap) n = rangeCap;
    for (uint32_t i = 0; i < n; ++i) {
        if (outRangeFirsts) outRangeFirsts[i] = r.ranges[i].first;
        if (outRangeCounts) outRangeCounts[i] = r.ranges[i].second;
    }
    if (outNumRanges) *outNumRanges = n;
    // L2-i1: fingerprint the drained result (kept indices + ranges + IC) so the reduce's
    // shadow oracle can prove a would-be-skip is output-identical. Returned to Haskell and
    // stored in the persisted entry.
    const uint64_t keptHash = occl_result_hash(r.keptFlat, r.ranges, r.residentIC);
    if (outKeptHash) *outKeptHash = keptHash;
    // STEP-7 #4: persist the filtered ib for the engine self-build (ALL ranges, own 64 cap,
    // independent of the Haskell rangeCap above).
    {
        OcclFilteredEntry e;
        e.fib = (uint64_t)ib; e.residentIC = r.residentIC;
        uint32_t m = (uint32_t)r.ranges.size(); if (m > 64) m = 64;
        e.nRanges = m;
        for (uint32_t i = 0; i < m; ++i) { e.firsts[i] = r.ranges[i].first; e.counts[i] = r.ranges[i].second; }
        e.keptHash = keptHash;
        e.numberingHash = r.numberingHash;
        g_occlFiltered[r.bodyLID] = e;
        occl_touch_lid(r.bodyLID);                   // ⑨ filter installed/replaced ⇒ re-assemble
    }
    return 1;
}

// STEP-7 #4: read the engine-persisted filtered ib for one body (== obj.localId). Returns 1
// if present (fills outFib/outResidentIC + up to rangeCap ranges), 0 if not occluded.
// Render-thread only. Used by buildRiggedSkinInputOwn at the flip (and the SKINSELF shadow
// cross-check that g_occlFiltered.fib == HS dec.occlIb).
RENDERER_API int engine_occl_filtered_get(uint32_t bodyLID, uint64_t* outFib,
        uint32_t* outResidentIC, int32_t* outFirsts, int32_t* outCounts,
        uint32_t rangeCap, uint32_t* outNRanges) {
    auto it = g_occlFiltered.find(bodyLID);
    if (it == g_occlFiltered.end()) { if (outNRanges) *outNRanges = 0; return 0; }
    const OcclFilteredEntry& e = it->second;
    if (outFib) *outFib = e.fib;
    if (outResidentIC) *outResidentIC = e.residentIC;
    uint32_t k = e.nRanges; if (k > rangeCap) k = rangeCap;
    for (uint32_t i = 0; i < k; ++i) { if (outFirsts) outFirsts[i] = e.firsts[i]; if (outCounts) outCounts[i] = e.counts[i]; }
    if (outNRanges) *outNRanges = k;
    return 1;
}
/* [residency review 9.1] the numbering an installed filter was built in; 0 = no filter / unknown.
 * Engine-internal (not exported), render-thread only like the map it reads. */
uint64_t engine_occl_filtered_numbering(uint32_t bodyLID) {
    auto it = g_occlFiltered.find(bodyLID);
    return (it == g_occlFiltered.end()) ? 0ull : it->second.numberingHash;
}

RENDERER_API uint32_t engine_occl_filtered_count(void) { return (uint32_t)g_occlFiltered.size(); }

// H3 HYGIENE (2026-07-04 skin-through fix): erase ONE stale filtered map entry (the body
// departed, or its localID was re-assigned by KillObject + sim LID-reuse during an
// interest-list settle). Erases the MAP ENTRY ONLY — the fib buffer is intentionally LEAKED
// (leak-don't-free: a stale ib handle must stay valid for any in-flight frame that already
// captured it — the hard buffer-lifecycle rule above). Render-thread only (called from the
// Haskell presentLids prune, which runs before the skin-build reads this map). Keeps
// g_occlFiltered's size (occlN) tracking the live filteredBodies set instead of leaking keys.
RENDERER_API void engine_occl_filtered_erase(uint32_t bodyLID) {
    if (g_occlFiltered.erase(bodyLID))
        occl_touch_lid(bodyLID);                     // ⑨ hygiene erase ⇒ body draws full again
}

RENDERER_API uint32_t occlusion_pending_count(void) {
    Pool* p = pool();
    if (!p) return 0;
    std::lock_guard<std::mutex> lk(p->jm);
    return (uint32_t)p->jobs.size();
}

RENDERER_API uint32_t occlusion_result_count(void) {
    Pool* p = pool();
    if (!p) return 0;
    std::lock_guard<std::mutex> lk(p->rm);
    return (uint32_t)p->results.size();
}

// Diagnostic: fill out[0..4] = {jobs, bodyFail, emptyGarment, nothingCulled, filtered}.
RENDERER_API void occlusion_stats(uint32_t* out5) {
    if (!out5) return;
    out5[0] = g_stJobs.load();
    out5[1] = g_stBodyFail.load();
    out5[2] = g_stEmptyGarment.load();
    out5[3] = g_stNothing.load();
    out5[4] = g_stFiltered.load();

    // D4: out5's ABI is FROZEN (the Haskell caller allocates exactly five words -- writing
    // a sixth here would overrun it), so the split that out5[3] hides is surfaced on its
    // own line instead, from the side that owns the counters. Diag-gated and change-gated,
    // so a quiet funnel prints once and a moving one prints only when it moves.
    if (occlJobDiagOn()) {
        static std::atomic<uint32_t> lastSum{0xFFFFFFFFu};
        const uint32_t keptAll = g_stKeptAll.load();
        const uint32_t zeroKep = g_stZeroKept.load();
        const uint32_t sum     = keptAll + zeroKep;
        if (sum != lastSum.exchange(sum)) {
            printf("[OCCL-NOTHING-SPLIT] nothingCulled=%u = keptAll=%u (coverage found nothing covered)"
                   " + zeroKept=%u (every tri dropped OR no submesh ranges)\n",
                   g_stNothing.load(), keptAll, zeroKep);
            fflush(stdout);
        }
    }
}

// L2-i0 (2026-07-10): drain+reset the per-frame OCCL drain/enqueue cost accumulator
// (the [OCCL-DRAINSPIKE] instrument). out5 := {createN, createMsTotal(ms), createMsMax(ms),
// bytesBuilt, enqMemcpyMs(ms)}; all reset to 0 after read so each frame reports only its own
// work (both accumulation sites live inside computeOcclusionForAvatars). Render-thread only.
RENDERER_API void occlusion_frame_stats(double* out5) {
    if (out5) {
        out5[0] = (double)g_occlFrameStats.createN;
        out5[1] = g_occlFrameStats.createMsTotal;
        out5[2] = g_occlFrameStats.createMsMax;
        out5[3] = (double)g_occlFrameStats.bytesBuilt;
        out5[4] = g_occlFrameStats.enqMemcpyMs;
    }
    g_occlFrameStats = OcclFrameStats{0, 0.0, 0.0, 0, 0.0};
}

RENDERER_API uint32_t occlusion_coverage_sync(
    const float* bodyPos, const float* bodyNrm, uint32_t bodyVertCount,
    const uint16_t* bodyIdx, uint32_t bodyIdxCount,
    const int32_t* bodyRangeFirst, const int32_t* bodyRangeCount, uint32_t bodyNumRanges,
    const float* garmentTris, uint32_t garmentTriCount,
    const OcclParams_C* params,
    uint16_t* outKept, uint32_t outKeptCap,
    int32_t* outRangeFirst, int32_t* outRangeCount, uint32_t rangeCap,
    uint32_t* outNumRanges)
{
    if (outNumRanges) *outNumRanges = 0;
    if (!params) return 0;

    std::vector<V3> bpos, bnrm;
    bpos.reserve(bodyVertCount); bnrm.reserve(bodyVertCount);
    for (uint32_t i = 0; i < bodyVertCount; ++i) {
        bpos.push_back(V3{ bodyPos[3 * i + 0], bodyPos[3 * i + 1], bodyPos[3 * i + 2] });
        bnrm.push_back(V3{ bodyNrm[3 * i + 0], bodyNrm[3 * i + 1], bodyNrm[3 * i + 2] });
    }
    std::vector<uint16_t> bidx(bodyIdx, bodyIdx + bodyIdxCount);
    std::vector<std::pair<int32_t, int32_t>> branges;
    branges.reserve(bodyNumRanges);
    for (uint32_t i = 0; i < bodyNumRanges; ++i)
        branges.push_back({ bodyRangeFirst[i], bodyRangeCount[i] });
    std::vector<V3> gtris;
    gtris.reserve((size_t)garmentTriCount * 3);
    for (uint32_t t = 0; t < garmentTriCount; ++t) {
        gtris.push_back(V3{ garmentTris[9 * t + 0], garmentTris[9 * t + 1], garmentTris[9 * t + 2] });
        gtris.push_back(V3{ garmentTris[9 * t + 3], garmentTris[9 * t + 4], garmentTris[9 * t + 5] });
        gtris.push_back(V3{ garmentTris[9 * t + 6], garmentTris[9 * t + 7], garmentTris[9 * t + 8] });
    }

    ExposedResult ex = compute_exposed(bpos, bnrm, bidx, branges, gtris, *params);

    const uint32_t total = (uint32_t)ex.keptFlat.size();
    const uint32_t ncopy = total > outKeptCap ? outKeptCap : total;
    for (uint32_t i = 0; i < ncopy; ++i) outKept[i] = ex.keptFlat[i];
    uint32_t n = (uint32_t)ex.ranges.size();
    if (n > rangeCap) n = rangeCap;
    for (uint32_t i = 0; i < n; ++i) {
        if (outRangeFirst) outRangeFirst[i] = ex.ranges[i].first;
        if (outRangeCount) outRangeCount[i] = ex.ranges[i].second;
    }
    if (outNumRanges) *outNumRanges = n;
    return total;
}

} // extern "C"
