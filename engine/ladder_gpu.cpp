/* ladder_gpu.cpp -- [lane M GI1 10-10, engine since GI2] see ladder_gpu.h. The packing below is the gated hosts'
 * (lane M's CERTGPU / FLIPGPU bench hosts, MODE 1 / MODE 2), moved, not rewritten: the same BVHs (median split on the longest
 * centroid axis, leaf <= 4, children adjacent, conservative float boxes), the same double unit normals / sliver heights /
 * aggregates, the same push constants (wg 64, cert MODE 1 with the stride-64 seed pass, flip MODE 2, band = 1e-6 x scale,
 * eps 1e-6). The submit threads own every Vulkan object after create; callers never touch Vulkan.
 * GI2 r2 (Envy's GI1 review, lanes/lane-M_GI1_REVIEW_2026-10-10.md): F2 close rejects + fails queued jobs; F3 two slots, sliced
 * submissions, submit under the queue lock and fence waits outside it, teardown on our own fences; F4 OOM fails the job and trims the
 * slot (dead only on other errors), no leak in make(), a 256 MB cap per slot; F5 rho rounded up + a proven margin + non-finite
 * results fail; F6 tickets own the outputs, catch(...); F7 cancel checked at pop and between slices; F1 b the all-sliver ball.
 * The kernels are embedded: CMake runs glslc --target-env=vulkan1.2 -O -mfmt=c on shaders/ladder_{cert,flip}gpu.comp into the
 * build directory (ladder_certgpu.inc / ladder_flipgpu.inc). Port gate: the words' md5 = C04DDF95... / D4A8501A... */
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"   /* FIRST: the arena's vkAllocateMemory / vkFreeMemory are attributed to this file */
#include "ladder_gpu.h"
#include "ladder_pool.h"   /* [r8 DIAG] qpc_ms: the perf CSV's qpcFrameMs clock */
#include "thread_ledger.h" /* [r8 DIAG] ThreadLedger_ThisThreadRole */

#include "fidelity_raster.h"
#include "gpu_forensics.h"   /* [OQWIT] the builder queue's GPU-side submit witness */

#include <windows.h>

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <condition_variable>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <fstream>
#include <mutex>
#include <new>
#include <stdexcept>
#include <system_error>
#include <thread>

namespace ladder_gpu {

/* [PACK-R lane M 10-10] a median-split BVH topology over one triangle list (ladder_gpu.h build_src_topo): the shared source
 * surface's, or a packer's private one. Nodes in BFS order (children appended as a pair, so a child index is always > its
 * parent's); box = 6 doubles per node (lo, hi over the node's triangles' vertices); agg = 5 doubles per node (the flip
 * kernel's area vector + area, then the perimeter sum), only when built for flip. */
struct SrcTopo {
    struct Node { uint32_t start, count, child; int depth; };
    const double* v = nullptr; const int* T = nullptr; uint32_t nT = 0;   /* identity: what it was built over */
    std::vector<uint32_t> perm;
    std::vector<Node> nodes;
    std::vector<double> box, agg;
    int deepest = 0;
};

namespace {

namespace fr = fidelity_raster;

/* [review #2] selftest-only fault injection (set_fault, ladder_gpu.h): one relaxed load per site in the viewer, which never sets it */
std::atomic<int> g_fault{ 0 };
std::atomic<uint32_t> g_faultHits{ 0 };
void faultAt(int site) {
    if (g_fault.load(std::memory_order_relaxed) != site) return;
    g_faultHits.fetch_add(1, std::memory_order_relaxed);
    if (site == FAULT_THREAD_START) throw std::system_error(std::make_error_code(std::errc::resource_unavailable_try_again), "fault inject");
    throw std::bad_alloc();
}

const uint32_t kCertWords[] =
#include "ladder_certgpu.inc"
;
const uint32_t kFlipWords[] =
#include "ladder_flipgpu.inc"
;

struct VkFail { VkResult r; const char* what; };
#define LG_VK(x) do { const VkResult r_ = (x); if (r_ != VK_SUCCESS) throw VkFail{ r_, #x }; } while (0)

double msSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}

constexpr int kWg = 64, kLeafN = 4, kMaxDepth = 60;   /* the kernels' traversal stacks hold 64 entries */

/* ---- double geometry (the gated hosts') ---- */
const double kDegen = 1e-8, kSliver = 1e-6;
struct D3 { double x, y, z; };
D3 sub(D3 a, D3 b) { return { a.x - b.x, a.y - b.y, a.z - b.z }; }
double dot(D3 a, D3 b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
D3 crs(D3 a, D3 b) { return { a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x }; }
D3 P3(const double* v, int i) { return { v[3 * (size_t)i], v[3 * (size_t)i + 1], v[3 * (size_t)i + 2] }; }
/* unit normal from the two edges at the vertex opposite the longest edge; false = degenerate (min height <= 1e-8 x longest) */
bool triNormal(const double* a, const double* b, const double* c, double nOut[3]) {
    const D3 A{ a[0], a[1], a[2] }, Bv{ b[0], b[1], b[2] }, C{ c[0], c[1], c[2] };
    const D3 ab = sub(Bv, A), bc = sub(C, Bv), ca = sub(A, C);
    const double lab = dot(ab, ab), lbc = dot(bc, bc), lca = dot(ca, ca), lmax = std::max({ lab, lbc, lca });
    const D3 n = lab >= lbc && lab >= lca ? crs(sub(A, C), sub(Bv, C)) : (lbc >= lca ? crs(ab, sub(C, A)) : crs(sub(C, Bv), sub(A, Bv)));
    const double nn = std::sqrt(dot(n, n));
    nOut[0] = nOut[1] = nOut[2] = 0.0;
    if (!(nn > kDegen * lmax)) return false;
    nOut[0] = n.x / nn; nOut[1] = n.y / nn; nOut[2] = n.z / nn;
    return true;
}
double coordScale(const double* v, uint32_t nV) {
    double s = 0.0;
    for (size_t i = 0; i < 3 * (size_t)nV; ++i) s = std::max(s, std::fabs(v[i]));
    return s;
}

/* ---- cert packing (ladder_certgpu.cpp) ---- */
struct CertPack {
    std::vector<float> posF, nodeF, rhoF, nrmF;
    std::vector<int32_t> triAll, qtri;
    std::vector<uint32_t> nodeAux, leaf, jobU, jobPt{ 0 }, qpt{ 0 };
    std::vector<uint32_t> jobPts;   /* points per job (0: the job's cert is exactly 0, no margin) */
    uint32_t nJobs = 0, nPts = 0;
};
/* [PACK-R lane M 10-10] The split rule both packers always used (median on the longest centroid-bounds axis, nth_element at
 * count / 2, BFS, leaves <= kLeafN), with the per-node rescans cut: the centroid bounds are scanned only where a node splits,
 * and the vertex boxes are built BOTTOM-UP (leaf: its triangles; parent: min / max of its two children: the same set, and
 * min / max is exact, so every box equals the old per-node rescan bit for bit EXCEPT the sign of a zero bound: std::min / max
 * keep the first of two equal operands, so when a node's extreme on an axis is a zero and both +0.0 and -0.0 occur among its
 * vertices, the old rescan kept the zero that came first in perm order and this keeps the left child's. Every box read in
 * ladder_certgpu.comp / ladder_flipgpu.comp squares or abs-es that sign away, so kernel outputs are unchanged (lane-OP review
 * lanes/lane-OP_PACKR_REVIEW_2026-10-11.md section 3); a kernel that reads a bound through sign / copysign / 1/x makes this
 * case live). The flip sums (withAgg) are float SUMS, so
 * they are taken top-down over the node's range in the perm order it has when the node is processed, before its own split:
 * exactly the old order, so they are bit-identical. Gate: lanes/lane-M_PACK_RESIDUAL_2026-10-10.md. */
void buildTopo(SrcTopo& S, const double* v, const int32_t* T, uint32_t nT, bool withAgg) {
    S.v = v; S.T = T; S.nT = nT;
    std::vector<uint32_t>& perm = S.perm;
    perm.resize(nT); for (uint32_t k = 0; k < nT; ++k) perm[k] = k;
    std::vector<double> cen(3 * (size_t)nT), tarea(withAgg ? 4 * (size_t)nT : 0), tper(withAgg ? nT : 0);
    for (uint32_t k = 0; k < nT; ++k)
        for (int e = 0; e < 3; ++e) cen[3 * (size_t)k + e] = (v[3 * (size_t)T[3 * (size_t)k] + e] + v[3 * (size_t)T[3 * (size_t)k + 1] + e] + v[3 * (size_t)T[3 * (size_t)k + 2] + e]) / 3;
    if (withAgg)
        for (uint32_t k = 0; k < nT; ++k) {
            const D3 a = P3(v, T[3 * k]), b = P3(v, T[3 * k + 1]), cz = P3(v, T[3 * k + 2]); const D3 n = crs(sub(b, a), sub(cz, a));
            tarea[4 * (size_t)k] = 0.5 * n.x; tarea[4 * (size_t)k + 1] = 0.5 * n.y; tarea[4 * (size_t)k + 2] = 0.5 * n.z; tarea[4 * (size_t)k + 3] = 0.5 * std::sqrt(dot(n, n));
            tper[k] = std::sqrt(dot(sub(b, a), sub(b, a))) + std::sqrt(dot(sub(cz, b), sub(cz, b))) + std::sqrt(dot(sub(a, cz), sub(a, cz)));
        }
    S.nodes.clear(); S.nodes.push_back({ 0, nT, 0, 1 }); S.deepest = 1;
    S.agg.clear();
    for (size_t ni = 0; ni < S.nodes.size(); ++ni) {
        const SrcTopo::Node nd = S.nodes[ni];
        if (withAgg) {
            double ag[4] = { 0, 0, 0, 0 }, per = 0;
            for (uint32_t j = nd.start; j < nd.start + nd.count; ++j) {
                const uint32_t k = perm[j];
                for (int e = 0; e < 4; ++e) ag[e] += tarea[4 * (size_t)k + e];
                per += tper[k];
            }
            S.agg.insert(S.agg.end(), { ag[0], ag[1], ag[2], ag[3], per });
        }
        if ((int)nd.count <= kLeafN) continue;
        double clo[3] = { 1e300, 1e300, 1e300 }, chi[3] = { -1e300, -1e300, -1e300 };
        for (uint32_t j = nd.start; j < nd.start + nd.count; ++j) {
            const double* c = &cen[3 * (size_t)perm[j]];
            for (int e = 0; e < 3; ++e) { clo[e] = std::min(clo[e], c[e]); chi[e] = std::max(chi[e], c[e]); }
        }
        int ax = 0; for (int e = 1; e < 3; ++e) if (chi[e] - clo[e] > chi[ax] - clo[ax]) ax = e;
        const uint32_t mid = nd.start + nd.count / 2;
        std::nth_element(perm.begin() + nd.start, perm.begin() + mid, perm.begin() + nd.start + nd.count,
                         [&](uint32_t x, uint32_t y) { return cen[3 * (size_t)x + ax] < cen[3 * (size_t)y + ax]; });
        S.nodes[ni].child = (uint32_t)S.nodes.size();
        S.nodes.push_back({ nd.start, mid - nd.start, 0, nd.depth + 1 });
        S.nodes.push_back({ mid, nd.start + nd.count - mid, 0, nd.depth + 1 });
        S.deepest = std::max(S.deepest, nd.depth + 1);
    }
    S.box.assign(6 * S.nodes.size(), 0.0);
    for (size_t i = S.nodes.size(); i-- > 0;) {   /* children before parents */
        const SrcTopo::Node& nd = S.nodes[i]; double* B = &S.box[6 * i];
        if (nd.child) {
            const double* L = &S.box[6 * (size_t)nd.child]; const double* R = L + 6;
            for (int e = 0; e < 3; ++e) { B[e] = std::min(L[e], R[e]); B[3 + e] = std::max(L[3 + e], R[3 + e]); }
            continue;
        }
        double lo[3] = { 1e300, 1e300, 1e300 }, hi[3] = { -1e300, -1e300, -1e300 };
        for (uint32_t j = nd.start; j < nd.start + nd.count; ++j) {
            const uint32_t k = perm[j];
            for (int e = 0; e < 3; ++e)
                for (int vtx = 0; vtx < 3; ++vtx) { const double x = v[3 * (size_t)T[3 * (size_t)k + vtx] + e]; lo[e] = std::min(lo[e], x); hi[e] = std::max(hi[e], x); }
        }
        for (int e = 0; e < 3; ++e) { B[e] = lo[e]; B[3 + e] = hi[e]; }
    }
}
/* the shared topology when it was built over exactly this vertex array + triangle list (+ the flip sums when needed) */
const SrcTopo* usableTopo(const SrcTopo* s, const double* v, const int* T, uint32_t nT, bool needAgg) {
    if (!s || s->v != v || s->T != T || s->nT != nT) return nullptr;
    if (needAgg && s->agg.size() != 5 * s->nodes.size()) return nullptr;
    return s;
}
uint32_t buildCertBvh(CertPack& B, const double* v, const int32_t* T, uint32_t nT, uint32_t triBase, const SrcTopo* pre = nullptr) {
    const uint32_t root = (uint32_t)(B.nodeAux.size() / 2), leafBase = (uint32_t)B.leaf.size();
    SrcTopo own;
    const SrcTopo* S = pre;
    if (!S) { buildTopo(own, v, T, nT, false); S = &own; }
    const std::vector<uint32_t>& perm = S->perm;
    for (size_t i = 0; i < S->nodes.size(); ++i) {
        const SrcTopo::Node& nd = S->nodes[i]; const double* box = &S->box[6 * i]; float F[8];
        for (int e = 0; e < 3; ++e) {   /* conservative float box */
            float l = (float)box[e], h = (float)box[3 + e];
            if ((double)l > box[e]) l = std::nextafter(l, -INFINITY);
            if ((double)h < box[3 + e]) h = std::nextafter(h, INFINITY);
            F[e] = l; F[4 + e] = h;
        }
        const uint32_t first = nd.child ? root + nd.child : leafBase + nd.start, count = nd.child ? 0u : nd.count;
        std::memcpy(&F[3], &first, 4); std::memcpy(&F[7], &count, 4);
        B.nodeF.insert(B.nodeF.end(), F, F + 8);
        B.nodeAux.insert(B.nodeAux.end(), { first, count });
    }
    for (uint32_t j = 0; j < nT; ++j) {
        const uint32_t k = perm[j];
        const double* a = &v[3 * (size_t)T[3 * (size_t)k]]; const double* b = &v[3 * (size_t)T[3 * (size_t)k + 1]]; const double* c = &v[3 * (size_t)T[3 * (size_t)k + 2]];
        double nd[3]; const bool degen = !triNormal(a, b, c, nd);
        B.leaf.push_back((triBase + k) | (degen ? 0x80000000u : 0u));
    }
    return root;
}
int certBvhDepth(const CertPack& B, uint32_t root) {
    std::vector<std::pair<uint32_t, int>> st{ { root, 1 } }; int deepest = 0;
    while (!st.empty()) {
        const auto [i, dep] = st.back(); st.pop_back(); deepest = std::max(deepest, dep);
        if (B.nodeAux[2 * (size_t)i + 1] == 0) { const uint32_t f = B.nodeAux[2 * (size_t)i]; st.push_back({ f, dep + 1 }); st.push_back({ f + 1, dep + 1 }); }
    }
    return deepest;
}
bool packCert(const CertIn& in, CertPack& p, std::string& why) {
    faultAt(FAULT_PACK_CERT);
    const double* v = in.v;
    if (in.nSrcT == 0) { why = "empty source surface"; return false; }
    for (const CertLevel& l : in.levels) if (l.nT == 0) { why = "empty level surface"; return false; }
    p.triAll.assign(in.srcT, in.srcT + 3 * (size_t)in.nSrcT);
    const uint32_t rootS = buildCertBvh(p, v, in.srcT, in.nSrcT, 0, usableTopo(in.srcTopo, v, in.srcT, in.nSrcT, false));
    std::vector<uint32_t> roots{ rootS };
    auto addQueries = [&](const int32_t* At, uint32_t nt, const uint8_t* ns) -> bool {
        for (uint32_t f = 0; f < nt; ++f) {
            const double* a = &v[3 * (size_t)At[3 * f]]; const double* b = &v[3 * (size_t)At[3 * f + 1]]; const double* c = &v[3 * (size_t)At[3 * f + 2]];
            const double edge = std::sqrt(std::max(fr::ptSegDist2(a, b, b), std::max(fr::ptSegDist2(b, c, c), fr::ptSegDist2(c, a, a))));
            const int n = ns[f];
            if (n < 1 || n > 8) return false;
            const double rho = (edge / (double)n) / std::sqrt(3.0);
            p.qtri.insert(p.qtri.end(), { At[3 * f], At[3 * f + 1], At[3 * f + 2], n });
            float rf = (float)rho;   /* [GI2 r2, review F5] rounded UP: the float radius never undercuts the CPU's */
            if ((double)rf < rho) rf = std::nextafter(rf, INFINITY);
            p.rhoF.push_back(rf);
            p.qpt.push_back(p.qpt.back() + (uint32_t)((n + 1) * (n + 2) / 2));
        }
        return true;
    };
    for (const CertLevel& l : in.levels) {
        const uint32_t base = (uint32_t)(p.triAll.size() / 3);
        p.triAll.insert(p.triAll.end(), l.t, l.t + 3 * (size_t)l.nT);
        const uint32_t rootL = buildCertBvh(p, v, l.t, l.nT, base);
        roots.push_back(rootL);
        for (int dir = 0; dir < 2; ++dir) {   /* job 2L: level -> source (root S), job 2L+1: source -> level (root L) */
            const uint32_t q0 = (uint32_t)p.rhoF.size(), slot = (uint32_t)(p.jobU.size() / 4), pt0 = p.qpt.back();
            const bool ok = dir == 0 ? addQueries(l.t, l.nT, l.nsLS) : addQueries(in.srcT, in.nSrcT, l.nsSL);
            if (!ok) { why = "lattice n out of range"; return false; }
            p.jobU.insert(p.jobU.end(), { dir == 0 ? rootS : rootL, q0, (uint32_t)p.rhoF.size(), slot });
            p.jobPt.push_back(p.qpt.back());
            p.jobPts.push_back(p.qpt.back() - pt0);
        }
    }
    for (uint32_t r : roots) if (certBvhDepth(p, r) > kMaxDepth) { why = "BVH deeper than the kernel stack"; return false; }
    p.nJobs = (uint32_t)(p.jobU.size() / 4);
    p.nPts = p.qpt.back();
    p.posF.resize(3 * (size_t)in.nV);
    for (size_t i = 0; i < p.posF.size(); ++i) p.posF[i] = (float)v[i];
    p.nrmF.assign(p.triAll.size() / 3 * 4, 0.0f);   /* per global triangle: the double unit normal (0 if degenerate) */
    for (size_t t = 0; t < p.triAll.size() / 3; ++t) {
        double nd[3]; triNormal(&v[3 * (size_t)p.triAll[3 * t]], &v[3 * (size_t)p.triAll[3 * t + 1]], &v[3 * (size_t)p.triAll[3 * t + 2]], nd);
        for (int e = 0; e < 3; ++e) p.nrmF[4 * t + e] = (float)nd[e];
    }
    return true;
}

/* ---- flip packing (ladder_flipgpu.cpp, MODE 2 only: no grid, no debug bitsets) ---- */
struct FlipPack {
    std::vector<float> posF, box, nodeF, qv;
    std::vector<int32_t> tri, qt;
    std::vector<uint32_t> leafTri;
    float lo[3] = { 0, 0, 0 };
    double scale = 0;
    uint32_t nQ = 0;
};
bool packFlip(const FlipIn& in, FlipPack& p, std::string& why) {
    const uint32_t nV = in.nV, nT = in.nSrcT; const double* v = in.v; const int32_t* t = in.srcT;
    if (nT == 0) { why = "empty source surface"; return false; }
    auto P = [&](int i) { return P3(v, i); };
    D3 lo{ 1e300, 1e300, 1e300 }, hi{ -1e300, -1e300, -1e300 };
    for (uint32_t i = 0; i < nV; ++i) {
        const D3 q = P((int)i);
        lo = { std::min(lo.x, q.x), std::min(lo.y, q.y), std::min(lo.z, q.z) };
        hi = { std::max(hi.x, q.x), std::max(hi.y, q.y), std::max(hi.z, q.z) };
    }
    p.lo[0] = (float)lo.x; p.lo[1] = (float)lo.y; p.lo[2] = (float)lo.z;
    p.scale = std::max({ std::fabs(lo.x), std::fabs(lo.y), std::fabs(lo.z), std::fabs(hi.x), std::fabs(hi.y), std::fabs(hi.z) });
    p.box.assign(8 * (size_t)nT, 0.0f);
    for (uint32_t k = 0; k < nT; ++k) {
        const D3 a = P(t[3 * k]), b = P(t[3 * k + 1]), cz = P(t[3 * k + 2]);
        const double l3[3] = { std::min({ a.x, b.x, cz.x }), std::min({ a.y, b.y, cz.y }), std::min({ a.z, b.z, cz.z }) };
        const double h3[3] = { std::max({ a.x, b.x, cz.x }), std::max({ a.y, b.y, cz.y }), std::max({ a.z, b.z, cz.z }) };
        float* Bx = &p.box[8 * (size_t)k];
        for (int e = 0; e < 3; ++e) { Bx[e] = (float)l3[e]; Bx[4 + e] = (float)h3[e]; }   /* float(min) == min(float) per axis */
        const D3 ab = sub(b, a), ac = sub(cz, a), n = crs(ab, ac);   /* sliver: carries its height for the kernel's band */
        if (dot(n, n) <= kSliver * dot(ab, ab) * dot(ac, ac)) {
            const double longest = std::sqrt(std::max({ dot(ab, ab), dot(ac, ac), dot(sub(cz, b), sub(cz, b)) }));
            Bx[7] = (float)std::max(longest > 0 ? std::sqrt(dot(n, n)) / longest : 0.0, 1e-30);
        }
    }
    /* [PACK-R] the mesh's shared source topology when the caller built one (the baseline flip job reuses it too), else a
     * private one; either way the split rule, boxes and sums are the old loop's, bit for bit (buildTopo). */
    SrcTopo own;
    const SrcTopo* S = usableTopo(in.srcTopo, v, t, nT, true);
    if (!S) { buildTopo(own, v, t, nT, true); S = &own; }
    if (S->deepest > kMaxDepth) { why = "BVH deeper than the kernel stack"; return false; }
    p.leafTri = S->perm;
    p.nodeF.assign(16 * S->nodes.size(), 0.0f);
    for (size_t i = 0; i < S->nodes.size(); ++i) {
        const SrcTopo::Node& nd = S->nodes[i]; const double* box = &S->box[6 * i]; const double* ag = &S->agg[5 * i];
        float* F = &p.nodeF[16 * i];
        for (int e = 0; e < 3; ++e) {   /* conservative float box */
            float l = (float)box[e], hh = (float)box[3 + e];
            if ((double)l > box[e]) l = std::nextafter(l, -INFINITY);
            if ((double)hh < box[3 + e]) hh = std::nextafter(hh, INFINITY);
            F[e] = l; F[4 + e] = hh;
        }
        std::memcpy(&F[3], &nd.start, 4); std::memcpy(&F[7], &nd.count, 4);
        for (int e = 0; e < 4; ++e) F[8 + e] = (float)ag[e];
        std::memcpy(&F[12], &nd.child, 4); F[13] = (float)(ag[4] * (1 + 1e-6)); F[14] = F[15] = 0;
    }
    p.posF.resize(3 * (size_t)nV);
    for (size_t i = 0; i < p.posF.size(); ++i) p.posF[i] = (float)v[i];
    p.tri.assign(t, t + 3 * (size_t)nT);
    for (uint32_t i = 0; i < in.nQ; ++i) {   /* centroid in double then rounded, exactly the CPU's c[] */
        const int* q = &in.q[3 * (size_t)i];
        const D3 A = P(q[0]), B = P(q[1]), C = P(q[2]);
        p.qv.insert(p.qv.end(), { (float)((A.x + B.x + C.x) / 3.0), (float)((A.y + B.y + C.y) / 3.0), (float)((A.z + B.z + C.z) / 3.0), (float)in.r[i] });
        p.qt.insert(p.qt.end(), { q[0], q[1], q[2], 0 });
    }
    p.nQ = in.nQ;
    return true;
}

struct CertPC { uint32_t nPts, base, nJobs, stride; float rhoScale, dScale; uint32_t neg, flags; };
struct FlipPC { float lo[3]; float invh; uint32_t G, nQ, base; float rScale; uint32_t words; float band, epsC, epsO, scale; };
static_assert(sizeof(CertPC) == 32 && sizeof(FlipPC) == 52, "push constants");
constexpr int kCertBinds = 12, kFlipBinds = 13, kSlots = 2;   /* kSlots = the most; Service::nSlots of them run (L1 below) */
constexpr VkDeviceSize kArenaCap = 256ull << 20;   /* per slot: device arena + staging + readback (review F4) */
/* [lane-QD 10-17m, memory lever L1; Envy 18:3x formula] 2 slots iff 1.1 x kPeak2cMB <= 5 % of vramBudgetMB, i.e. T = 22 x
 * kPeak2cMB. kPeak2cMB = the MEASURED 2-slot CONCURRENT device-local arena peak of the POINT pixel screen (pix6dp2 1cd5fe7a,
 * prereg lanes/lane-OP_PEAK2C_POINT_PREREG_2026-10-18.md 743CC080; st40 + A5 x 4 poses), the MAX over the boxes measured,
 * rounded up to 0.1 MB, re-derived by Envy 10-18: BoxName (2060) 214.6, BoxName (iGPU) 193.9 -> 214.6, T = 4,721 MB; kPeak2cFrom
 * names the max box (printed in slotRule). Population: product population; fallback meshes screened as their shipped LOD.
 * PER ARENA: the peak of THIS arena (B_SMP <= 64 MB, no projection buffer, B_BIG <= kBigCapTris per slot); any pix- or
 * cert-buffer resize changes it -> re-measure peak2c before shipping the resize. */
constexpr double kPeak2cMB = 214.6;
constexpr const char* kPeak2cFrom = "BoxName-pix6dp2-1cd5fe7a-concurrent";
std::atomic<uint32_t> g_budgetMB{ 0 };   /* set_vram_budget_mb: the viewer's vramBudgetMB; 0 = unset */
bool oneSlotOptedOut() {
    const char* e = og_getenv("OPENGIRL_LADDER_GPU_ONE_SLOT");
    return e && e[0] == '0' && e[1] == '\0';
}
/* The slot count for a new service (engine: the published budget; standalone: OPENGIRL_LADDER_GPU_BUDGET_MB or the old 2) */
int decideSlots(bool engine, std::string& why) {
    /* the rule's own reading FIRST, so every ON line names the budget it read even when an override wins (Envy 10-17n F4: the
     * product keeps the LIVE budget; legs label their slot count + its budget, never mix 1- and 2-slot runs) */
    char b[200];
    int rule = 2;
    std::string ruleWhy;
    uint32_t mb = engine ? g_budgetMB.load(std::memory_order_acquire) : 0;
    const char* e = engine ? nullptr : og_getenv("OPENGIRL_LADDER_GPU_BUDGET_MB");
    if (!engine && !(e && e[0])) {
        ruleWhy = "standalone-default(no OPENGIRL_LADDER_GPU_BUDGET_MB)";
    } else {
        if (!engine) mb = (uint32_t)std::max(0, std::atoi(e));
        if (mb == 0) {
            rule = 1; ruleWhy = "budget-unset(1slot,the-5pct-arena-rule's-safe-side)";
        } else {
            rule = 0.05 * (double)mb >= 1.1 * kPeak2cMB ? 2 : 1;   /* one token below: the ON line is key=value */
            std::snprintf(b, sizeof b, "budget(vramBudgetMB=%u,cap5pct=%.1fMB,1.1xpeak2c=%.1fMB,peak2c=%.1f@%s)", mb, 0.05 * (double)mb,
                          1.1 * kPeak2cMB, kPeak2cMB, kPeak2cFrom);
            ruleWhy = b;
        }
    }
    /* OPENGIRL_LADDER_GPU_SLOTS = LEG SCAFFOLDING (a leg pins its count and is labelled with it), not a feature switch */
    if (const char* f = og_getenv("OPENGIRL_LADDER_GPU_SLOTS"))
        if ((f[0] == '1' || f[0] == '2') && f[1] == '\0') {
            std::snprintf(b, sizeof b, "forced-%c(OPENGIRL_LADDER_GPU_SLOTS,leg-diagnostic;rule-says-%d:", f[0], rule);
            why = std::string(b) + ruleWhy + ")";
            return f[0] - '0';
        }
    if (oneSlotOptedOut()) {
        std::snprintf(b, sizeof b, "opt-out(OPENGIRL_LADDER_GPU_ONE_SLOT=0;rule-says-%d:", rule);
        why = std::string(b) + ruleWhy + ")";
        return 2;
    }
    why = ruleWhy;
    return rule;
}
constexpr uint32_t kMaxDispatch = 65535u * (uint32_t)kWg;   /* invocations per vkCmdDispatch */
/* slices (review F3; [T4-B lane M 10-12] sized PER JOB): items per submission = THIS job's measured rate (its previous slice of
 * the same class) x the target GPU ms, whole workgroups, clamped to [kMinSlice, one dispatch] and to kSliceGrow x that previous
 * slice; a job's first slice of each class is kMinSlice. Classes: 0 = the cert seed pass (every 64th point, full searches),
 * 1 = the cert full pass, 2 = flip queries. Why per job (C1 desk memo 1DDAE4AF (2)): the old per-CLASS rate sized a big mesh's
 * first slices on the rate of earlier small meshes, so load-window slices overshot their 16 ms target 5-16x (C1 maxSliceMs
 * 257.6 / 83.2) and the frame's graphics waited behind them. The target is 2 ms in the load window too (was 16). */
constexpr uint32_t kMinSlice = 4u * (uint32_t)kWg, kSliceGrow = 4u;
constexpr double kSliceMsLoad = 2.0, kSliceMsPlay = 2.0;
std::atomic<bool> g_loadWindow{ false };
struct Ramp { int cls = -1; uint32_t last = 0; double rate = 0; };   /* [T4-B] one job's slice sizing (its submit thread only) */
/* [GI2 r4, G2 item 5] the builder queue lock: every service's vkQueueSubmit + every engine vkDeviceWaitIdle (device_wait_idle).
 * A submit thread takes nothing while it holds it. LOCK ORDER (lane M 10-11, Envy ruling): g_queueMx < the engine's queueMx;
 * only device_wait_idle holds both, and takes them in that order (ladder_gpu.h). */
std::mutex g_queueMx;
std::atomic<std::mutex*> g_gfxQueueMx{ nullptr };   /* the engine's VulkanContext::queueMx (engine_set_gfx_queue_lock); null = standalone */
/* [GI2 r8 DIAG - throwaway, delete after the G2 freeze diagnosis (lanes/lane-M_GI2_G2_RESULT_2026-10-10.md); all default absent]
 * OPENGIRL_LADDER_GPU_TRACE=1: one [LADDER-GPU-TRACE] line per builder submission and per device_wait_idle, qpcMs on the perf
 * CSV's qpcFrameMs clock (ladder_pool::qpc_ms). OPENGIRL_LADDER_GPU_PAUSE_MS=N: no builder submission for N ms after any
 * device_wait_idle (POS arm: builder paused across a swapchain recreate). OPENGIRL_LADDER_GPU_SLICE_MS=x: slice target x ms
 * in and out of the load window (POS arm: per-dispatch GPU-time cap; [T4-B] the offline 2 / 16 ms ladder-identity check). */
bool diagTrace() { static const bool v = [] { const char* e = og_getenv("OPENGIRL_LADDER_GPU_TRACE"); return e && e[0] == '1'; }(); return v; }
double diagEnvMs(const char* name) { const char* e = og_getenv(name); return (e && e[0]) ? std::max(0.0, std::atof(e)) : 0.0; }
double diagPauseMs() { static const double v = diagEnvMs("OPENGIRL_LADDER_GPU_PAUSE_MS"); return v; }
double diagSliceMs() { static const double v = diagEnvMs("OPENGIRL_LADDER_GPU_SLICE_MS"); return v; }
std::atomic<double> g_pauseUntilQpc{ 0.0 };
/* [PIXUNION, from Duet item 38 ad2299a23] a device-loss line goes to BOTH streams, like gpufx::dumpCheckpoints: the launcher
 * keeps them in separate files and the stderr copy is the one that survives a truncated stdout. */
void lostLine(const char* fmt, ...) {
    char b[512];
    va_list ap; va_start(ap, fmt); std::vsnprintf(b, sizeof b, fmt, ap); va_end(ap);
    for (FILE* out : { stderr, stdout }) { std::fputs(b, out); std::fflush(out); }
}

struct Buf { VkBuffer b = VK_NULL_HANDLE; VkDeviceMemory m = VK_NULL_HANDLE; void* map = nullptr; VkDeviceSize size = 0, alloc = 0;
             bool devHeap = false; };   /* the SELECTED memory type's heap is DEVICE_LOCAL (ON1 review A4: not the requested bits) */
struct Pipe { VkDescriptorSetLayout dsl = VK_NULL_HANDLE; VkPipelineLayout pl = VK_NULL_HANDLE; VkShaderModule sm = VK_NULL_HANDLE; VkPipeline pipe = VK_NULL_HANDLE; int nBinds = 0; };
struct KSlot { VkDescriptorSet ds = VK_NULL_HANDLE; Buf dev[16]; };   /* one kernel's descriptor set + device arena in one slot */
/* One of the service's two lanes: everything a job in flight touches, so two jobs never share a Vulkan object but the queue. */
struct Slot {
    VkCommandPool pool = VK_NULL_HANDLE; VkCommandBuffer cb = VK_NULL_HANDLE; VkFence fence = VK_NULL_HANDLE;
    VkQueryPool qp = VK_NULL_HANDLE;   /* null when the queue has no timestamps (then no GPU ms, wall ms sizes the slices) */
    VkDescriptorPool dp = VK_NULL_HANDLE;
    KSlot cert, flip, pix;   /* [HYB3] pix: MODE 3's device buffers (pix_buffer); its descriptor sets are pixSet */
    Buf staging, readback;
    VkDescriptorPool pixDp = VK_NULL_HANDLE;   /* [HYB3] made on the slot's first pix_set, from the service's PixKernels layouts */
    VkDescriptorSet pixSet[kPixLayouts] = {};
    int pixNSets = 0;
    VkDeviceSize pixAsk[kPixBufs] = {};   /* [L2] this slot's current pix job: per buffer, the largest size it asked for */
    bool inFlight = false;   /* a submission whose fence has not been waited (this slot's thread only; close after the join) */
    uint32_t oqSeq = 0;      /* [OQWIT 2026-12-15] this slot's GPU-side witness seq (begin -> submitWait); 0 = not marked */
    uint32_t trimSeen = 0;   /* [fix #2 B3] the Service::trimSeq this slot last honoured (this slot's thread only) */
    double cpuMs = 0;        /* under totMu: this slot thread's own CPU time */
    /* [PIXUNION, from Duet item 38] what note_device_lost prints: written by this slot's thread around each submission, read by
     * the render thread at a device loss. qpc_ms clock (the perf CSV's qpcFrameMs). An in-flight submission = subQpc > doneQpc.
     * No extension needed: the builder-queue localizer that also works where NV checkpoints are absent (AMD). */
    std::atomic<double> subQpc{ 0.0 }, doneQpc{ 0.0 };
    std::atomic<int> subCls{ -1 };
    std::atomic<uint32_t> subItems{ 0 };
    std::atomic<uint64_t> subN{ 0 };
    std::thread th;
};

struct Job {
    int kind = 0;   /* 0 cert, 1 flip, 2 pix ([HYB3] MODE 3) */
    CertPack cp; std::shared_ptr<CertOut> co;   /* review F6: the job owns a reference to its outputs */
    FlipPack fp; std::shared_ptr<FlipOut> fo;
    std::shared_ptr<PixWork> pw; std::shared_ptr<PixOut> po;
    std::promise<void> done;
    bool cancelled() const { return (kind == 0 ? co->cancel : kind == 1 ? fo->cancel : po->cancel).load(std::memory_order_relaxed); }
    std::string& why() { return kind == 0 ? co->why : kind == 1 ? fo->why : po->why; }
    bool ok() const { return kind == 0 ? co->ok : kind == 1 ? fo->ok : po->ok; }
};
struct Cancelled {};
struct Closing {};   /* close() ran: a job in flight stops at its next slice ("service closed", the CPU path) */
struct ArenaCap { VkDeviceSize need; };
std::string failText(const VkFail& f) { char b[200]; std::snprintf(b, sizeof b, "%s -> VkResult %d", f.what, (int)f.r); return b; }
bool isOom(VkResult r) { return r == VK_ERROR_OUT_OF_DEVICE_MEMORY || r == VK_ERROR_OUT_OF_HOST_MEMORY; }

}  // namespace

/* [HYB3] one slot, one pix job, one slice: what the pix_* accessors reach (ladder_gpu.h MODE 3). */
struct PixSliceCtx {
    Service* svc = nullptr;
    Slot* slot = nullptr;
    Job* job = nullptr;
    VkDeviceSize stOff = 0;   /* this slice's staging bump offset (pix_upload) */
};

struct Service {
    VkInstance inst = VK_NULL_HANDLE; VkPhysicalDevice pd = VK_NULL_HANDLE; VkDevice dev = VK_NULL_HANDLE; VkQueue q = VK_NULL_HANDLE;
    uint32_t fam = 0, tsBits = 0; VkPhysicalDeviceProperties props{}; VkPhysicalDeviceMemoryProperties mem{};
    Pipe certP, flipP;
    Buf dummy;   /* the flip kernel's unused bindings (MODE 2, no debug): never read or written */
    Slot slots[kSlots];
    int nSlots = kSlots;   /* [L1] how many of them run (decideSlots, before startThreads); the rest stay idle, no arena, no thread */
    std::string slotsWhy;
    std::mutex mu; std::condition_variable cv; std::deque<Job*> jobs;
    bool stop = false, closed = false;   /* under mu: closed = close() ran; every later job completes at once with ok = false */
    std::mutex closeMu; bool closeDone = false; size_t queuedFailed = 0;   /* under closeMu */
    bool owned = true;   /* standalone: the service owns the instance + device. Engine: the renderer's device, not ours */
    std::atomic<int> neg{ 0 };
    std::atomic<uint32_t> maxSlice{ 0 };
    std::atomic<bool> dead{ false };   /* a non-OOM Vulkan error: every later job fails at once (the callers run the CPU path) */
    std::atomic<bool> stopping{ false };   /* close() ran: the jobs in flight stop at their next slice */
    std::atomic<uint32_t> trimSeq{ 0 };    /* [fix #2 B3] request_trim bumps it: a slot holding an arena trims it */
    std::mutex totMu; Totals tot; VkDeviceSize arenaNow = 0, arenaDevNow = 0;   /* under totMu; Dev = the device-local share */
    /* [T4-B] in the load window ONE builder submission is on the GPU at a time: a slot holds it from vkQueueSubmit to its fence
     * (the other slot records its next slice meanwhile), so the frame's graphics never share the GPU with two builder slices.
     * LOCK ORDER: serialMu < g_queueMx; nothing that holds g_queueMx or the engine's queueMx takes it. */
    std::mutex serialMu;
    /* [HYB3] MODE 3's kernels: made by the first pix job's PixWork and created on that caller's thread (ensurePixKernels),
     * destroyed in destroyObjects. Under pixMu; LOCK ORDER: pixMu is a leaf (nothing else is taken while it is held). */
    std::mutex pixMu; std::unique_ptr<PixKernels> pixK; bool pixFailed = false; std::string pixWhy;
    std::string name;
    std::vector<uint32_t> certSpv, flipSpv;

    uint32_t memType(uint32_t bits, VkMemoryPropertyFlags want, VkMemoryPropertyFlags prefer = 0) const {
        for (int pass = 0; pass < 2; ++pass)
            for (uint32_t i = 0; i < mem.memoryTypeCount; ++i) {
                const VkMemoryPropertyFlags f = mem.memoryTypes[i].propertyFlags, need = pass == 0 ? want | prefer : want;
                if ((bits & (1u << i)) && (f & need) == need) return i;
            }
        throw VkFail{ VK_ERROR_FEATURE_NOT_PRESENT, "no matching memory type" };   /* permanent: not an OOM */
    }
    void account(VkDeviceSize add, VkDeviceSize sub, bool devLocal) {
        std::lock_guard<std::mutex> lk(totMu);
        arenaNow = arenaNow + add - sub;
        tot.arenaPeakMB = std::max(tot.arenaPeakMB, (double)arenaNow / (1024.0 * 1024.0));
        if (devLocal) {   /* [lane-QD 10-17j, Envy Q2] the VRAM rule counts the device-local buffers only */
            arenaDevNow = arenaDevNow + add - sub;
            tot.arenaDevPeakMB = std::max(tot.arenaDevPeakMB, (double)arenaDevNow / (1024.0 * 1024.0));
        }
    }
    Buf make(VkDeviceSize size, VkBufferUsageFlags usage, VkMemoryPropertyFlags want, VkMemoryPropertyFlags prefer = 0) {
        Buf b; b.size = std::max<VkDeviceSize>(size, 16);
        VkBufferCreateInfo bi{ VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO }; bi.size = b.size; bi.usage = usage;
        LG_VK(vkCreateBuffer(dev, &bi, nullptr, &b.b));
        try {
            VkMemoryRequirements req; vkGetBufferMemoryRequirements(dev, b.b, &req);
            VkMemoryAllocateInfo ai{ VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO }; ai.allocationSize = req.size;
            ai.memoryTypeIndex = memType(req.memoryTypeBits, want, prefer);
            b.devHeap = (mem.memoryHeaps[mem.memoryTypes[ai.memoryTypeIndex].heapIndex].flags & VK_MEMORY_HEAP_DEVICE_LOCAL_BIT) != 0;
            LG_VK(vkAllocateMemory(dev, &ai, nullptr, &b.m)); LG_VK(vkBindBufferMemory(dev, b.b, b.m, 0));
            if (want & VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) LG_VK(vkMapMemory(dev, b.m, 0, VK_WHOLE_SIZE, 0, &b.map));
            b.alloc = req.size;
        } catch (...) {   /* review F4: a failed allocation never leaks the buffer (or its memory) */
            if (b.m) vkFreeMemory(dev, b.m, nullptr);
            vkDestroyBuffer(dev, b.b, nullptr);
            throw;
        }
        account(b.alloc, 0, b.devHeap);
        return b;
    }
    void release(Buf& b) {
        if (b.b == VK_NULL_HANDLE) return;
        if (b.map) vkUnmapMemory(dev, b.m);
        vkDestroyBuffer(dev, b.b, nullptr); vkFreeMemory(dev, b.m, nullptr);
        account(0, b.alloc, b.devHeap);   /* the classification make() stored: the same at allocation and release */
        b = Buf{};
    }
    /* Release the slot's arena (after an OOM, or to stay under the cap). Nothing of it may be in flight: a pending submission
     * is waited on its own fence first; if that wait fails the device is gone (dead) and the buffers are left alone. */
    void trim(Slot& s) {
        if (s.inFlight) {
            if (vkWaitForFences(dev, 1, &s.fence, VK_TRUE, UINT64_MAX) != VK_SUCCESS) { dead = true; return; }
            s.inFlight = false;
        }
        for (Buf& b : s.cert.dev) release(b);
        for (Buf& b : s.flip.dev) release(b);
        for (Buf& b : s.pix.dev) release(b);
        release(s.staging); release(s.readback);
    }
    /* Size the slot's buffers for one job (review F4). A job that alone needs more than kArenaCap fails ("arena cap", the CPU
     * path runs). If growing with headroom (x1.5) would pass the cap, the slot is trimmed and sized exactly. The arena's memory
     * is ordinary device memory: inside VK_EXT_memory_budget's heapUsage (resource_manager's "occupied"), attributed by
     * vram_ledger to this file. */
    void reserve(Slot& s, KSlot& k, const size_t* need, const bool* used, int n, size_t stagingNeed, size_t readbackNeed) {
        auto at16 = [](size_t x) { return std::max<VkDeviceSize>((VkDeviceSize)x, 16); };
        auto grown = [&](size_t x) { return at16(x) + at16(x) / 2 + 256; };
        auto fits = [&](const Buf& b, size_t x) { return b.b != VK_NULL_HANDLE && b.size >= at16(x); };
        VkDeviceSize exact = at16(stagingNeed) + at16(readbackNeed);
        for (int i = 0; i < n; ++i) if (used[i]) exact += at16(need[i]);
        if (exact > kArenaCap) throw ArenaCap{ exact };
        VkDeviceSize proj = 0;
        for (const KSlot* o : { &s.cert, &s.flip, &s.pix })   /* [HYB3] every other kernel's buffers this slot holds */
            if (o != &k) for (const Buf& b : o->dev) proj += b.alloc;
        for (int i = 0; i < n; ++i) if (used[i]) proj += fits(k.dev[i], need[i]) ? k.dev[i].alloc : grown(need[i]);
        proj += fits(s.staging, stagingNeed) ? s.staging.alloc : grown(stagingNeed);
        proj += fits(s.readback, readbackNeed) ? s.readback.alloc : grown(readbackNeed);
        const bool tight = proj > kArenaCap;
        if (tight) {
            trim(s);
            if (dead) throw VkFail{ VK_ERROR_DEVICE_LOST, "trim: fence wait" };
        }
        auto size = [&](size_t x) { return tight ? at16(x) : grown(x); };
        const VkBufferUsageFlags devUse = VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT;
        const VkMemoryPropertyFlags hostVis = VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
        for (int i = 0; i < n; ++i)
            if (used[i] && !fits(k.dev[i], need[i])) { release(k.dev[i]); k.dev[i] = make(size(need[i]), devUse, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT); }
        if (!fits(s.staging, stagingNeed)) { release(s.staging); s.staging = make(size(stagingNeed), VK_BUFFER_USAGE_TRANSFER_SRC_BIT, hostVis, VK_MEMORY_PROPERTY_HOST_CACHED_BIT); }
        if (!fits(s.readback, readbackNeed)) { release(s.readback); s.readback = make(size(readbackNeed), VK_BUFFER_USAGE_TRANSFER_DST_BIT, hostVis, VK_MEMORY_PROPERTY_HOST_CACHED_BIT); }
    }
    void makePipe(Pipe& k, const uint32_t* spv, size_t spvBytes, int nBinds, uint32_t pcBytes, const uint32_t* sc, uint32_t nSc) {
        k.nBinds = nBinds;
        VkDescriptorSetLayoutBinding lb[16];
        for (uint32_t i = 0; i < (uint32_t)nBinds; ++i) lb[i] = { i, VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 1, VK_SHADER_STAGE_COMPUTE_BIT, nullptr };
        VkDescriptorSetLayoutCreateInfo li{ VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO }; li.bindingCount = (uint32_t)nBinds; li.pBindings = lb;
        LG_VK(vkCreateDescriptorSetLayout(dev, &li, nullptr, &k.dsl));
        VkPushConstantRange pcr{ VK_SHADER_STAGE_COMPUTE_BIT, 0, pcBytes };
        VkPipelineLayoutCreateInfo pli{ VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO }; pli.setLayoutCount = 1; pli.pSetLayouts = &k.dsl;
        pli.pushConstantRangeCount = 1; pli.pPushConstantRanges = &pcr;
        LG_VK(vkCreatePipelineLayout(dev, &pli, nullptr, &k.pl));
        VkShaderModuleCreateInfo mi{ VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO }; mi.codeSize = spvBytes;
        mi.pCode = spv;
        LG_VK(vkCreateShaderModule(dev, &mi, nullptr, &k.sm));
        VkSpecializationMapEntry me[4];
        for (uint32_t i = 0; i < nSc; ++i) me[i] = { i, 4 * i, 4 };
        VkSpecializationInfo si{ nSc, me, 4 * (size_t)nSc, sc };
        VkComputePipelineCreateInfo ci{ VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO };
        ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO; ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
        ci.stage.module = k.sm; ci.stage.pName = "main"; ci.stage.pSpecializationInfo = &si; ci.layout = k.pl;
        LG_VK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &ci, nullptr, &k.pipe));
    }
    void bindAll(VkDescriptorSet ds, int nBinds, Buf* const* binds) {
        VkDescriptorBufferInfo dbi[16]; VkWriteDescriptorSet wr[16];
        for (uint32_t i = 0; i < (uint32_t)nBinds; ++i) {
            dbi[i] = { binds[i]->b, 0, VK_WHOLE_SIZE };
            wr[i] = { VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET }; wr[i].dstSet = ds; wr[i].dstBinding = i; wr[i].descriptorCount = 1;
            wr[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wr[i].pBufferInfo = &dbi[i];
        }
        vkUpdateDescriptorSets(dev, (uint32_t)nBinds, wr, 0, nullptr);
    }
    /* uploads: (dst arena slot, bytes); staged back to back (16-byte aligned) and copied in the job's first submission */
    struct Up { Buf* dst; const void* src; size_t bytes; };
    static size_t stagingBytes(const std::vector<Up>& ups) {
        size_t total = 0;
        for (const Up& u : ups) total += (u.bytes + 15) & ~(size_t)15;
        return total;
    }
    void upload(Slot& s, const std::vector<Up>& ups) {
        size_t off = 0;
        for (const Up& u : ups) {
            if (u.bytes) {
                std::memcpy((uint8_t*)s.staging.map + off, u.src, u.bytes);
                VkBufferCopy cp{ off, 0, u.bytes };
                vkCmdCopyBuffer(s.cb, s.staging.b, u.dst->b, 1, &cp);
            }
            off += (u.bytes + 15) & ~(size_t)15;
        }
    }
    void begin(Slot& s) {
        LG_VK(vkResetCommandBuffer(s.cb, 0));
        VkCommandBufferBeginInfo bi{ VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO }; bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
        LG_VK(vkBeginCommandBuffer(s.cb, &bi));
        /* [OQWIT] BEGIN mark, lane = this slot. Only on the engine's device: the selftest's own device never marks. */
        const int si = static_cast<int>(&s - slots);
        s.oqSeq = gpufx::oqwitBegin(dev, s.cb, gpufx::kOqBuilder0 + static_cast<uint32_t>(si), "builder slot", si);
        if (s.qp) vkCmdResetQueryPool(s.cb, s.qp, 0, 2);
    }
    static void barrier(Slot& s, VkPipelineStageFlags src, VkAccessFlags srcA, VkPipelineStageFlags dst, VkAccessFlags dstA) {
        VkMemoryBarrier mb{ VK_STRUCTURE_TYPE_MEMORY_BARRIER }; mb.srcAccessMask = srcA; mb.dstAccessMask = dstA;
        vkCmdPipelineBarrier(s.cb, src, dst, 0, 1, &mb, 0, nullptr, 0, nullptr);
    }
    /* A continuation slice: the earlier submissions' shader writes (atomics, the seed pass) before this one's reads + writes.
     * A pipeline barrier's first scope covers every command earlier in submission order on the queue. */
    static void continuation(Slot& s) {
        barrier(s, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_WRITE_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT);
    }
    /* One submission (review F3): submitted under g_queueMx only (vkQueueSubmit on q is the only queue call after create),
     * waited on the slot's own fence outside any lock. gpuMs = the
     * timestamps' span (-1 without timestamps); wallMs = submit -> fence. */
    void submitWait(Slot& s, double& gpuMs, double& wallMs, int cls, uint32_t items) {
        gpufx::oqwitEnd(s.cb, gpufx::kOqBuilder0 + static_cast<uint32_t>(&s - slots), s.oqSeq);   /* [OQWIT] END: last command */
        LG_VK(vkEndCommandBuffer(s.cb));
        LG_VK(vkResetFences(dev, 1, &s.fence));
        VkSubmitInfo si{ VK_STRUCTURE_TYPE_SUBMIT_INFO }; si.commandBufferCount = 1; si.pCommandBuffers = &s.cb;
        if (diagPauseMs() > 0)   /* [r8 DIAG] */
            while (ladder_pool::qpc_ms() < g_pauseUntilQpc.load(std::memory_order_relaxed)) std::this_thread::sleep_for(std::chrono::milliseconds(1));
        const bool tr = diagTrace();
        double serMs = 0;
        std::unique_lock<std::mutex> ser(serialMu, std::defer_lock);   /* [T4-B] the load window: one submission on the GPU */
        if (g_loadWindow.load(std::memory_order_relaxed)) {
            const auto ts = std::chrono::steady_clock::now();
            ser.lock();
            if (tr) serMs = msSince(ts);
        }
        const double q0 = tr ? ladder_pool::qpc_ms() : 0.0;
        double lockMs = 0, subMs = 0;
        s.subCls.store(cls, std::memory_order_relaxed); s.subItems.store(items, std::memory_order_relaxed);   /* [PIXUNION] */
        s.subN.fetch_add(1, std::memory_order_relaxed);
        s.subQpc.store(ladder_pool::qpc_ms(), std::memory_order_release);
        const auto t0 = std::chrono::steady_clock::now();
        {
            std::lock_guard<std::mutex> lk(g_queueMx);
            if (tr) lockMs = msSince(t0);
            LG_VK(vkQueueSubmit(q, 1, &si, s.fence));
            if (tr) subMs = msSince(t0) - lockMs;
        }
        gpufx::oqwitSubmitted(gpufx::kOqBuilder0 + static_cast<uint32_t>(&s - slots), s.oqSeq);   /* [OQWIT] host stamp */
        s.oqSeq = 0;
        s.inFlight = true;
        LG_VK(vkWaitForFences(dev, 1, &s.fence, VK_TRUE, UINT64_MAX));
        s.inFlight = false;
        s.doneQpc.store(ladder_pool::qpc_ms(), std::memory_order_release);   /* [PIXUNION] */
        wallMs = msSince(t0);
        gpuMs = -1.0;
        if (s.qp) {
            uint64_t ts[2] = { 0, 0 };
            LG_VK(vkGetQueryPoolResults(dev, s.qp, 0, 2, sizeof ts, ts, 8, VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT));
            const uint64_t mask = tsBits >= 64 ? ~0ull : ((1ull << tsBits) - 1);
            gpuMs = (double)((ts[1] - ts[0]) & mask) * props.limits.timestampPeriod * 1e-6;
        }
        const bool inLoad = ser.owns_lock();
        if (inLoad) ser.unlock();
        if (tr && slDiagLineOk())
            std::fprintf(stdout, "[LADDER-GPU-TRACE] sub qpcMs=%.1f tid=%lu slot=%d cls=%d items=%u lockMs=%.2f submitMs=%.2f wallMs=%.2f gpuMs=%.2f"
                                 " load=%d serMs=%.2f\n",
                         q0, (unsigned long)GetCurrentThreadId(), (int)(&s - slots), cls, items, lockMs, subMs, wallMs, gpuMs, inLoad ? 1 : 0, serMs);
        std::lock_guard<std::mutex> lk(totMu);
        ++tot.submits;
        tot.maxSliceGpuMs = std::max(tot.maxSliceGpuMs, gpuMs >= 0 ? gpuMs : wallMs);
    }
    /* Items for the job's next submission of class cls ([T4-B] the job's own ramp rp, above the slice constants): kMinSlice
     * first, then its previous slice's rate x the target (2 ms), at most kSliceGrow x that slice, whole workgroups, clamped to
     * [kMinSlice, one dispatch]. Slicing changes no result (header: flip per query; cert max up to cert_margin's rounding). */
    uint32_t sliceItems(Ramp& rp, int cls) {
        double target = g_loadWindow.load(std::memory_order_relaxed) ? kSliceMsLoad : kSliceMsPlay;
        if (diagSliceMs() > 0) target = diagSliceMs();   /* [r8 DIAG] */
        if (rp.cls != cls) rp = Ramp{ cls, 0, 0.0 };   /* a new class (the cert full pass after the seed pass) starts over */
        double n = rp.rate > 0 ? std::min(rp.rate * target, (double)rp.last * kSliceGrow) : (double)kMinSlice;
        n = std::min(std::max(n, (double)kMinSlice), (double)kMaxDispatch);
        uint32_t items = (uint32_t)n;
        const uint32_t forced = maxSlice.load(std::memory_order_relaxed);
        if (forced) items = std::min(items, forced);
        return std::max((items / (uint32_t)kWg) * (uint32_t)kWg, (uint32_t)kWg);
    }
    static void noteRate(Ramp& rp, uint32_t items, double ms) {
        if (items < kMinSlice) return;   /* a tail slice: too small to time */
        rp.last = items;
        rp.rate = (double)items / std::max(ms, 0.05);
    }
    void checkCancel(const Job& j) const {   /* at pop and before every slice */
        if (stopping.load(std::memory_order_relaxed)) throw Closing{};
        if (j.cancelled()) throw Cancelled{};
    }

    void runCert(Slot& s, Job& j) {
        CertPack& p = j.cp; CertOut& o = *j.co;
        Buf* d = s.cert.dev;   /* 0 pos, 1 tri, 2 node, 3 leaf, 4 job, 5 jobPt, 6 qtri, 7 qpt, 8 rho, 9 out, 10 dbg, 11 nrm */
        const size_t bytes[kCertBinds] = { p.posF.size() * 4, p.triAll.size() * 4, p.nodeF.size() * 4, p.leaf.size() * 4, p.jobU.size() * 4,
                                           p.jobPt.size() * 4, p.qtri.size() * 4, p.qpt.size() * 4, p.rhoF.size() * 4, (size_t)p.nJobs * 12, 16,
                                           p.nrmF.size() * 4 };
        const bool used[kCertBinds] = { true, true, true, true, true, true, true, true, true, true, true, true };
        const std::vector<Up> ups = { { &d[0], p.posF.data(), bytes[0] }, { &d[1], p.triAll.data(), bytes[1] }, { &d[2], p.nodeF.data(), bytes[2] },
                                      { &d[3], p.leaf.data(), bytes[3] }, { &d[4], p.jobU.data(), bytes[4] }, { &d[5], p.jobPt.data(), bytes[5] },
                                      { &d[6], p.qtri.data(), bytes[6] }, { &d[7], p.qpt.data(), bytes[7] }, { &d[8], p.rhoF.data(), bytes[8] },
                                      { &d[11], p.nrmF.data(), bytes[11] } };
        reserve(s, s.cert, bytes, used, kCertBinds, stagingBytes(ups), (size_t)p.nJobs * 4);
        Buf* binds[kCertBinds]; for (int i = 0; i < kCertBinds; ++i) binds[i] = &d[i];
        bindAll(s.cert.ds, kCertBinds, binds);
        const int ng = neg.load();
        const float rhoScale = ng == 1 ? 0.97f : 1.0f;
        const uint32_t kneg = ng == 2 ? 1u : (ng == 5 ? 3u : 0u);   /* the kernel's neg: 1 greedy descent, 3 plain inside test */
        /* MODE 1: a seed pass over every 64th point, then the full pass; each pass in slices. A point stops only below the
         * running maximum (minus its rho), so the slicing changes which points stop, never the maximum beyond the stop
         * compare's rounding (cert_margin covers it). */
        const uint32_t nInv[2] = { (p.nPts + 63u) / 64u, p.nPts };
        uint32_t pass = 0, base = 0;
        bool first = true, haveGpu = true;
        double gpuSum = 0;
        Ramp rp;   /* [T4-B] this job's slice ramp */
        while (pass < 2) {
            checkCancel(j);
            begin(s);
            if (s.qp) vkCmdWriteTimestamp(s.cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, s.qp, 0);   /* [C1B] before the upload: a slice's GPU time covers its copies */
            if (first) {
                upload(s, ups);
                vkCmdFillBuffer(s.cb, d[9].b, 0, VK_WHOLE_SIZE, 0);
                barrier(s, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT);
            } else {
                continuation(s);
            }
            vkCmdBindPipeline(s.cb, VK_PIPELINE_BIND_POINT_COMPUTE, certP.pipe);
            vkCmdBindDescriptorSets(s.cb, VK_PIPELINE_BIND_POINT_COMPUTE, certP.pl, 0, 1, &s.cert.ds, 0, nullptr);
            const int cls = pass == 0 ? 0 : 1;
            const uint32_t stride = pass == 0 ? 64u : 1u, items = std::min(sliceItems(rp, cls), nInv[pass] - base);
            for (uint32_t b = base; b < base + items; b += kMaxDispatch) {
                const CertPC pc{ p.nPts, b, p.nJobs, stride, rhoScale, 1.0f, kneg, 0u };
                vkCmdPushConstants(s.cb, certP.pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof pc, &pc);
                const uint32_t m = std::min(kMaxDispatch, base + items - b);
                vkCmdDispatch(s.cb, (m + (uint32_t)kWg - 1) / (uint32_t)kWg, 1, 1);
            }
            base += items;
            if (base >= nInv[pass]) { ++pass; base = 0; }
            if (pass == 2) {   /* the last slice reads the maxima back */
                barrier(s, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_READ_BIT);
                VkBufferCopy cp{ 0, 0, (VkDeviceSize)p.nJobs * 4 };
                vkCmdCopyBuffer(s.cb, d[9].b, s.readback.b, 1, &cp);
                barrier(s, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_HOST_BIT, VK_ACCESS_HOST_READ_BIT);
            }
            if (s.qp) vkCmdWriteTimestamp(s.cb, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, s.qp, 1);   /* [C1B] after the readback */
            double g = 0, w = 0;
            submitWait(s, g, w, cls, items);
            ++o.submits;
            noteRate(rp, items, g >= 0 ? g : w);
            if (g >= 0) gpuSum += g; else haveGpu = false;
            first = false;
        }
        o.msGpu = haveGpu ? gpuSum : 0.0;
        const float* outF = (const float*)s.readback.map;
        for (uint32_t i = 0; i < p.nJobs; ++i)   /* review F5: a NaN / Inf wins atomicMax (its bits sort above every finite) */
            if (p.jobPts[i] && !std::isfinite(outF[i])) { o.why = "non-finite certificate"; return; }
        const size_t nL = o.dLS.size();
        for (size_t L = 0; L < nL; ++L) {
            o.dLS[L] = p.jobPts[2 * L] ? (double)outF[2 * L] + cert_margin(o.scale, outF[2 * L]) : 0.0;
            o.dSL[L] = p.jobPts[2 * L + 1] ? (double)outF[2 * L + 1] + cert_margin(o.scale, outF[2 * L + 1]) : 0.0;
        }
        o.ok = true;
        std::lock_guard<std::mutex> lk(totMu);
        ++tot.certJobs; tot.certLevelJobs += p.nJobs; tot.certPoints += p.nPts; tot.gpuMsCert += o.msGpu;
    }
    void runFlip(Slot& s, Job& j) {
        FlipPack& p = j.fp; FlipOut& o = *j.fo;
        Buf* d = s.flip.dev;   /* 0 pos, 1 tri, 2 box, 3/4 grid (unused), 5 query, 6 qtri, 7 outS, 8 outU, 9/10 debug (unused), 11 node, 12 leafTri */
        const size_t outBytes = (size_t)p.nQ * 16;
        const size_t need[kFlipBinds] = { p.posF.size() * 4, p.tri.size() * 4, p.box.size() * 4, 0, 0, p.qv.size() * 4, p.qt.size() * 4, outBytes, outBytes,
                                          0, 0, p.nodeF.size() * 4, p.leafTri.size() * 4 };
        const bool used[kFlipBinds] = { true, true, true, false, false, true, true, true, true, false, false, true, true };
        const std::vector<Up> ups = { { &d[0], p.posF.data(), need[0] }, { &d[1], p.tri.data(), need[1] }, { &d[2], p.box.data(), need[2] },
                                      { &d[5], p.qv.data(), need[5] }, { &d[6], p.qt.data(), need[6] }, { &d[11], p.nodeF.data(), need[11] },
                                      { &d[12], p.leafTri.data(), need[12] } };
        reserve(s, s.flip, need, used, kFlipBinds, stagingBytes(ups), 2 * outBytes);   /* readback: outU, then outS (review F1 b) */
        Buf* binds[kFlipBinds];
        for (int i = 0; i < kFlipBinds; ++i) binds[i] = used[i] ? &d[i] : &dummy;
        bindAll(s.flip.ds, kFlipBinds, binds);
        const FlipPC pcBase{ { p.lo[0], p.lo[1], p.lo[2] }, 1.0f, 1u, p.nQ, 0u, 1.0f, 1u, (float)(1e-6 * p.scale), 1e-6f, 1e-6f, (float)p.scale };
        uint32_t base = 0;
        bool first = true, haveGpu = true;
        double gpuSum = 0;
        Ramp rp;   /* [T4-B] this job's slice ramp */
        while (base < p.nQ) {   /* one invocation per query: slices are disjoint query ranges */
            checkCancel(j);
            begin(s);
            if (s.qp) vkCmdWriteTimestamp(s.cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, s.qp, 0);   /* [C1B] before the upload */
            if (first) {
                upload(s, ups);
                barrier(s, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_READ_BIT);
            } else {
                continuation(s);
            }
            vkCmdBindPipeline(s.cb, VK_PIPELINE_BIND_POINT_COMPUTE, flipP.pipe);
            vkCmdBindDescriptorSets(s.cb, VK_PIPELINE_BIND_POINT_COMPUTE, flipP.pl, 0, 1, &s.flip.ds, 0, nullptr);
            const uint32_t items = std::min(sliceItems(rp, 2), p.nQ - base);
            for (uint32_t b = base; b < base + items; b += kMaxDispatch) {
                FlipPC pc = pcBase; pc.base = b;
                vkCmdPushConstants(s.cb, flipP.pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof pc, &pc);
                const uint32_t nq = std::min(kMaxDispatch, base + items - b);
                vkCmdDispatch(s.cb, (nq + (uint32_t)kWg - 1) / (uint32_t)kWg, 1, 1);
            }
            base += items;
            if (base >= p.nQ) {
                barrier(s, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_READ_BIT);
                const VkBufferCopy cu{ 0, 0, outBytes }, cs{ 0, outBytes, outBytes };
                vkCmdCopyBuffer(s.cb, d[8].b, s.readback.b, 1, &cu);
                vkCmdCopyBuffer(s.cb, d[7].b, s.readback.b, 1, &cs);
                barrier(s, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_HOST_BIT, VK_ACCESS_HOST_READ_BIT);
            }
            if (s.qp) vkCmdWriteTimestamp(s.cb, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, s.qp, 1);   /* [C1B] after the readback */
            double g = 0, w = 0;
            submitWait(s, g, w, 2, items);
            ++o.submits;
            noteRate(rp, items, g >= 0 ? g : w);
            if (g >= 0) gpuSum += g; else haveGpu = false;
            first = false;
        }
        o.msGpu = haveGpu ? gpuSum : 0.0;
        const uint32_t* oU = (const uint32_t*)s.readback.map;
        const float* oS = (const float*)((const uint8_t*)s.readback.map + outBytes);
        const int ng = neg.load();
        o.res.assign(p.nQ, 0);
        o.uncertain = 0; o.sliverBalls = 0;
        for (uint32_t i = 0; i < p.nQ; ++i) {
            const uint32_t m = oU[4 * (size_t)i], y = oU[4 * (size_t)i + 1];
            const float* S = &oS[4 * (size_t)i];   /* normal sum xyz, area total */
            bool unc = ((y >> 2) & 28u) != 0;   /* bits 2-4 of the flags: coherence, orientation, fallback */
            /* review F1 b: members whose float areas sum to 0 (an all-sliver ball) -- every band test of the kernel needs
             * tot > 0, while the CPU's double total may be positive and its verdict a flip */
            if (ng != 4 && m > 0 && !(S[3] > 0.0f)) { if (!unc) ++o.sliverBalls; unc = true; }
            if (!(std::isfinite(S[0]) && std::isfinite(S[1]) && std::isfinite(S[2]) && std::isfinite(S[3]))) unc = true;
            if (ng == 3) unc = false;
            o.res[i] = (uint8_t)((y & 1u) | (unc ? 2u : 0u));
            o.uncertain += unc ? 1u : 0u;
        }
        o.ok = true;
        std::lock_guard<std::mutex> lk(totMu);
        ++tot.flipJobs; tot.flipQueries += p.nQ; tot.gpuMsFlip += o.msGpu;
    }
    /* One slot's submit thread (PIN_ENGINE(builder-queue)). Every job completes exactly once, whatever happens (review F6). */
    static bool holdsArena(const Slot& s) {
        if (s.staging.b != VK_NULL_HANDLE || s.readback.b != VK_NULL_HANDLE) return true;
        for (const Buf& b : s.cert.dev) if (b.b != VK_NULL_HANDLE) return true;
        for (const Buf& b : s.flip.dev) if (b.b != VK_NULL_HANDLE) return true;
        for (const Buf& b : s.pix.dev) if (b.b != VK_NULL_HANDLE) return true;
        return false;
    }
    /* ---- [HYB3] MODE 3 ---- */
    /* Items for a pix slice: the PixWork's own unit (a tile-view, a dispatch...), so no workgroup rounding: 1 unit first, then the
     * job's measured rate x the target (2 ms play / 16 ms load), at most kSliceGrow x the previous slice. */
    uint32_t pixSliceItems(Ramp& rp) {
        double target = g_loadWindow.load(std::memory_order_relaxed) ? kSliceMsLoad : kSliceMsPlay;
        if (diagSliceMs() > 0) target = diagSliceMs();
        if (rp.cls != 3) rp = Ramp{ 3, 0, 0.0 };
        double n = rp.rate > 0 ? std::min(rp.rate * target, (double)rp.last * kSliceGrow) : 1.0;
        n = std::min(std::max(n, 1.0), 1e9);
        uint32_t items = (uint32_t)n;
        const uint32_t forced = maxSlice.load(std::memory_order_relaxed);
        if (forced) items = std::min(items, forced);
        return std::max(items, 1u);
    }
    VkDeviceSize slotAlloc(const Slot& s) const {
        VkDeviceSize t = s.staging.alloc + s.readback.alloc;
        for (const KSlot* k : { &s.cert, &s.flip, &s.pix }) for (const Buf& b : k->dev) t += b.alloc;
        return t;
    }
    VkBuffer pixBuffer(Slot& s, int i, VkDeviceSize bytes) {
        if (i < 0 || i >= kPixBufs) throw std::out_of_range("pix_buffer: index");
        const VkDeviceSize need = std::max<VkDeviceSize>(bytes, 16);
        s.pixAsk[i] = std::max(s.pixAsk[i], need);   /* [L2] asked, whether or not the held buffer already fits */
        Buf& b = s.pix.dev[i];
        if (b.b != VK_NULL_HANDLE && b.size >= need) return b.b;
        if (slotAlloc(s) - b.alloc + need > kArenaCap) {   /* the other kernels' buffers are not this job's: free them first */
            for (Buf& x : s.cert.dev) release(x);
            for (Buf& x : s.flip.dev) release(x);
            const VkDeviceSize proj = slotAlloc(s) - b.alloc + need;
            if (proj > kArenaCap) throw ArenaCap{ proj };
        }
        release(b);
        b = make(need, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                 VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
        {
            std::lock_guard<std::mutex> lk(totMu);
            tot.pixBufPeakMB[i] = std::max(tot.pixBufPeakMB[i], (double)b.alloc / (1024.0 * 1024.0));
        }
        return b.b;
    }
    VkDescriptorSet pixSet(Slot& s, int which) {
        if (s.pixDp == VK_NULL_HANDLE) {
            PixKernels* k;
            { std::lock_guard<std::mutex> lk(pixMu); k = pixK.get(); }
            if (!k) throw std::runtime_error("pix_set: no kernels");
            VkDescriptorSetLayout L[kPixLayouts] = {}; uint32_t nd[kPixLayouts] = {};
            const int n = k->layouts(L, nd);
            if (n < 1 || n > kPixLayouts) throw std::runtime_error("pix_set: layouts() out of range");
            uint32_t total = 0;
            for (int i = 0; i < n; ++i) total += nd[i];
            VkDescriptorPoolSize ps{ VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, std::max(total, 1u) };
            VkDescriptorPoolCreateInfo dpi{ VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO }; dpi.maxSets = (uint32_t)n; dpi.poolSizeCount = 1; dpi.pPoolSizes = &ps;
            LG_VK(vkCreateDescriptorPool(dev, &dpi, nullptr, &s.pixDp));
            VkDescriptorSetAllocateInfo dai{ VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO }; dai.descriptorPool = s.pixDp;
            dai.descriptorSetCount = (uint32_t)n; dai.pSetLayouts = L;
            LG_VK(vkAllocateDescriptorSets(dev, &dai, s.pixSet));
            s.pixNSets = n;
        }
        if (which < 0 || which >= s.pixNSets) throw std::out_of_range("pix_set: which");
        return s.pixSet[which];
    }
    /* The kernels, once per service, on the first pix_async caller's thread. A failure is remembered: every later pix job fails
     * at once with the same why (the callers route their bands to the CPU walk). */
    bool ensurePixKernels(const PixWork& w, std::string& why) {
        std::lock_guard<std::mutex> lk(pixMu);
        if (pixK) return true;
        if (pixFailed) { why = pixWhy; return false; }
        if (stopping.load()) { why = "service closed"; return false; }
        std::unique_ptr<PixKernels> k;
        try {
            k = w.make_kernels();
            if (!k) pixWhy = "make_kernels returned null";
            else if (!k->create(dev, pd, &pixWhy)) { k->destroy(dev); k.reset(); if (pixWhy.empty()) pixWhy = "kernel create failed"; }
        } catch (const std::exception& e) {
            if (k) k->destroy(dev);
            k.reset(); pixWhy = std::string("kernel create: ") + e.what();
        }
        if (!k) { pixFailed = true; why = pixWhy; return false; }
        pixK = std::move(k);
        return true;
    }
    void runPix(Slot& s, Job& j) {
        PixWork& w = *j.pw; PixOut& o = *j.po;
        PixKernels* k;
        { std::lock_guard<std::mutex> lk(pixMu); k = pixK.get(); }
        if (!k) { o.why = "pix kernels unavailable"; return; }
        for (VkDeviceSize& a : s.pixAsk) a = 0;   /* [L2] */
        reserve(s, s.pix, nullptr, nullptr, 0, w.staging_bytes(), w.readback_bytes());
        PixSliceCtx c; c.svc = this; c.slot = &s; c.job = &j;
        Ramp rp;
        bool haveGpu = true;
        double gpuSum = 0;
        for (;;) {
            checkCancel(j);
            begin(s);
            if (s.qp) vkCmdWriteTimestamp(s.cb, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, s.qp, 0);
            c.stOff = 0;
            const uint32_t n = w.record(c, *k, pixSliceItems(rp));
            if (n == 0) { LG_VK(vkEndCommandBuffer(s.cb)); break; }   /* finished: nothing recorded, nothing submitted */
            if (s.qp) vkCmdWriteTimestamp(s.cb, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, s.qp, 1);
            double g = 0, wl = 0;
            submitWait(s, g, wl, 3, n);
            ++o.submits;
            rp.last = n; rp.rate = (double)n / std::max(g >= 0 ? g : wl, 0.05);   /* noteRate's kMinSlice floor is in cert / flip units */
            o.sliceMsMax = std::max(o.sliceMsMax, g >= 0 ? g : wl);              /* [F2] */
            if (g >= 0) gpuSum += g; else haveGpu = false;
            if (!w.collect(c, *k)) { if (o.why.empty()) o.why = "collect failed"; return; }
        }
        o.msGpu = haveGpu ? gpuSum : 0.0;
        VkDeviceSize need = 0;   /* [L2] what ONE slot needs for this job (PixOut::devNeedMB) */
        for (VkDeviceSize a : s.pixAsk) need += a;
        if (s.staging.devHeap) need += std::max<VkDeviceSize>(w.staging_bytes(), 16);
        if (s.readback.devHeap) need += std::max<VkDeviceSize>(w.readback_bytes(), 16);
        o.devNeedMB = (double)need / (1024.0 * 1024.0);
        o.ok = true;
        std::lock_guard<std::mutex> lk(totMu);
        ++tot.pixJobs; tot.gpuMsPix += o.msGpu;
        tot.pixJobNeedPeakMB = std::max(tot.pixJobNeedPeakMB, o.devNeedMB);
    }
    void loop(Slot& s) {
        for (;;) {
            Job* j = nullptr;
            bool idleTrim = false;
            {
                std::unique_lock<std::mutex> lk(mu);
                /* [SATDEC fix #2, review B3] a slot that holds an arena waits at most 5 s for a job, or until request_trim; then
                 * it releases the arena (the next job re-reserves). A slot with no arena waits for a job as before. */
                for (;;) {
                    if (stop || !jobs.empty()) break;
                    if (!holdsArena(s)) {
                        s.trimSeen = trimSeq.load(std::memory_order_relaxed);
                        cv.wait(lk, [&] { return stop || !jobs.empty(); });
                        continue;
                    }
                    if (s.trimSeen != trimSeq.load(std::memory_order_relaxed)) { idleTrim = true; break; }
                    if (!cv.wait_for(lk, std::chrono::seconds(5), [&] {
                            return stop || !jobs.empty() || s.trimSeen != trimSeq.load(std::memory_order_relaxed); })) { idleTrim = true; break; }
                }
                if (!idleTrim) {
                    if (stop) break;
                    j = jobs.front(); jobs.pop_front();
                }
            }
            if (idleTrim) {   /* no job is held: the slot's buffers are this thread's alone */
                s.trimSeen = trimSeq.load(std::memory_order_relaxed);
                trim(s);
                std::lock_guard<std::mutex> lk(totMu);
                ++tot.idleTrims;
                continue;
            }
            bool cancelled = false, closing = false, oom = false;
            try {
                checkCancel(*j);
                if (dead.load()) j->why() = "device unusable after an earlier Vulkan error";
                else if (j->kind == 0) runCert(s, *j);
                else if (j->kind == 1) runFlip(s, *j);
                else runPix(s, *j);
            } catch (const Cancelled&) {
                j->why() = "cancelled"; cancelled = true;
            } catch (const Closing&) {
                j->why() = "service closed"; closing = true;
            } catch (const ArenaCap& a) {
                char b[120]; std::snprintf(b, sizeof b, "arena cap: the job needs %.0f MB > %.0f MB", (double)a.need / 1048576.0, (double)kArenaCap / 1048576.0);
                j->why() = b; oom = true;
            } catch (const VkFail& f) {
                j->why() = failText(f);
                if (f.r == VK_ERROR_DEVICE_LOST) {   /* [PIXUNION, from Duet item 38] which call of THIS slot saw the loss: the fence wait = in flight */
                    lostLine("[LADDER-GPU-LOST] slot=%d saw qpcMs=%.1f call=%s cls=%d items=%u submits=%llu lastSubmitQpcMs=%.3f"
                             " lastDoneQpcMs=%.3f\n",
                             (int)(&s - slots), ladder_pool::qpc_ms(), f.what, s.subCls.load(std::memory_order_relaxed),
                             s.subItems.load(std::memory_order_relaxed), (unsigned long long)s.subN.load(std::memory_order_relaxed),
                             s.subQpc.load(std::memory_order_acquire), s.doneQpc.load(std::memory_order_acquire));
                }
                if (isOom(f.r)) { oom = true; trim(s); }   /* review F4: this job fails, the slot retries from an empty arena */
                else dead = true;
            } catch (const std::bad_alloc&) {
                j->why() = "host OOM"; oom = true; trim(s);
            } catch (const std::exception& e) {
                j->why() = std::string("exception: ") + e.what();
            } catch (...) {
                j->why() = "exception";
            }
            {
                FILETIME c, e, k, u;   /* this thread's own CPU time so far (the B2 thread-time ledger counts it) */
                const bool okT = GetThreadTimes(GetCurrentThread(), &c, &e, &k, &u) != 0;
                auto ms = [](const FILETIME& f) { return (double)(((uint64_t)f.dwHighDateTime << 32) | f.dwLowDateTime) / 1e4; };
                std::lock_guard<std::mutex> lk(totMu);
                if (okT) s.cpuMs = ms(k) + ms(u);
                tot.submitThreadCpuMs = 0;
                for (const Slot& x : slots) tot.submitThreadCpuMs += x.cpuMs;
                if (cancelled) ++tot.cancelled;
                else if (!j->ok() && !closing) ++tot.failures;
                if (oom) ++tot.oom;
            }
            j->done.set_value();
            delete j;
        }
    }
    static void failJob(Job* j, const char* why) {
        j->why() = why;   /* ok stays false: the caller runs the CPU path */
        j->done.set_value();
        delete j;
    }
    std::future<void> enqueue(Job* j) {
        std::future<void> f = j->done.get_future();
        bool queued = false, oom = false;
        {
            std::lock_guard<std::mutex> lk(mu);
            if (!closed && !stop) {   /* review F2: never queue behind a stopping service */
                /* review #2: the caller already released the job; a throwing push_back fails it here (ok = false), never leaks */
                try { faultAt(FAULT_ENQUEUE); jobs.push_back(j); queued = true; } catch (const std::bad_alloc&) { oom = true; }
            }
        }
        if (!queued) failJob(j, oom ? "host OOM" : "service closed");
        else cv.notify_one();
        return f;
    }
    /* Everything the service creates on its device (either mode): both pipelines, the dummy binding, and per slot a pool,
     * command buffer, fence, the timestamp pool when the queue has timestamps, and a descriptor set per kernel. */
    void createObjects() {
        const uint32_t scC[2] = { (uint32_t)kWg, 1u }, scF[3] = { (uint32_t)kWg, 2u, 0u };
        makePipe(certP, certSpv.data(), certSpv.size() * 4, kCertBinds, sizeof(CertPC), scC, 2);
        makePipe(flipP, flipSpv.data(), flipSpv.size() * 4, kFlipBinds, sizeof(FlipPC), scF, 3);
        dummy = make(16, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
        for (Slot& s : slots) {
            VkCommandPoolCreateInfo cp{ VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO }; cp.queueFamilyIndex = fam;
            cp.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
            LG_VK(vkCreateCommandPool(dev, &cp, nullptr, &s.pool));
            VkCommandBufferAllocateInfo ca{ VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO }; ca.commandPool = s.pool;
            ca.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY; ca.commandBufferCount = 1;
            LG_VK(vkAllocateCommandBuffers(dev, &ca, &s.cb));
            VkFenceCreateInfo fi{ VK_STRUCTURE_TYPE_FENCE_CREATE_INFO }; LG_VK(vkCreateFence(dev, &fi, nullptr, &s.fence));
            if (tsBits != 0) {
                VkQueryPoolCreateInfo qpi{ VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO }; qpi.queryType = VK_QUERY_TYPE_TIMESTAMP; qpi.queryCount = 2;
                LG_VK(vkCreateQueryPool(dev, &qpi, nullptr, &s.qp));
            }
            VkDescriptorPoolSize ps{ VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, (uint32_t)(kCertBinds + kFlipBinds) };
            VkDescriptorPoolCreateInfo dpi{ VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO }; dpi.maxSets = 2; dpi.poolSizeCount = 1; dpi.pPoolSizes = &ps;
            LG_VK(vkCreateDescriptorPool(dev, &dpi, nullptr, &s.dp));
            const VkDescriptorSetLayout layouts[2] = { certP.dsl, flipP.dsl };
            VkDescriptorSet sets[2] = { VK_NULL_HANDLE, VK_NULL_HANDLE };
            VkDescriptorSetAllocateInfo dai{ VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO }; dai.descriptorPool = s.dp; dai.descriptorSetCount = 2; dai.pSetLayouts = layouts;
            LG_VK(vkAllocateDescriptorSets(dev, &dai, sets));
            s.cert.ds = sets[0]; s.flip.ds = sets[1];
        }
    }
    /* review #2: may throw std::system_error with some slots already running; the caller unwinds with close() (joins them) */
    void startThreads() {
        for (int i = 0; i < nSlots; ++i) {   /* [L1] slots >= nSlots get no thread: they never pop a job, never hold an arena */
            Slot& s = slots[i];
            if (i == nSlots - 1) faultAt(FAULT_THREAD_START);   /* the last slot (2 slots: one running; review 10-17n F8: fires with 1 too) */
            s.th = std::thread([this, &s] { loop(s); });
        }
    }
    /* After the threads are joined (or never started). Waits only on the slots' own fences, never the queue or the device
     * (review F3: the engine's queues are not ours to wait on). Leaves the device (and instance) alone. */
    void destroyObjects() {
        if (!dev) return;
        for (Slot& s : slots) {
            if (s.inFlight && s.fence) { vkWaitForFences(dev, 1, &s.fence, VK_TRUE, UINT64_MAX); s.inFlight = false; }
            for (Buf& b : s.cert.dev) release(b);
            for (Buf& b : s.flip.dev) release(b);
            for (Buf& b : s.pix.dev) release(b);
            release(s.staging); release(s.readback);
            if (s.pixDp) vkDestroyDescriptorPool(dev, s.pixDp, nullptr);   /* [HYB3] frees its sets */
            s.pixDp = VK_NULL_HANDLE; s.pixNSets = 0;
            for (VkDescriptorSet& d : s.pixSet) d = VK_NULL_HANDLE;
            if (s.dp) vkDestroyDescriptorPool(dev, s.dp, nullptr);
            if (s.qp) vkDestroyQueryPool(dev, s.qp, nullptr);
            if (s.fence) vkDestroyFence(dev, s.fence, nullptr);
            if (s.pool) vkDestroyCommandPool(dev, s.pool, nullptr);
            s.dp = VK_NULL_HANDLE; s.qp = VK_NULL_HANDLE; s.fence = VK_NULL_HANDLE; s.pool = VK_NULL_HANDLE; s.cb = VK_NULL_HANDLE;
            s.cert.ds = VK_NULL_HANDLE; s.flip.ds = VK_NULL_HANDLE;
        }
        for (Pipe* k : { &certP, &flipP }) {
            if (k->pipe) vkDestroyPipeline(dev, k->pipe, nullptr);
            if (k->sm) vkDestroyShaderModule(dev, k->sm, nullptr);
            if (k->pl) vkDestroyPipelineLayout(dev, k->pl, nullptr);
            if (k->dsl) vkDestroyDescriptorSetLayout(dev, k->dsl, nullptr);
            *k = Pipe{};
        }
        {   /* [HYB3] after every slot's pool (their sets use the kernels' layouts); later pix jobs fail "service closed" */
            std::lock_guard<std::mutex> lk(pixMu);
            if (pixK) { pixK->destroy(dev); pixK.reset(); }
            pixFailed = true; pixWhy = "service closed";
        }
        release(dummy);
    }
    /* review F2: queued jobs fail (never run, never hang), the jobs in flight finish their current slice, the threads are
     * joined, the objects destroyed. Idempotent; never called from a slot thread. */
    void close() {
        std::lock_guard<std::mutex> cl(closeMu);
        if (closeDone) return;
        stopping = true;
        std::deque<Job*> pending;
        {
            std::lock_guard<std::mutex> lk(mu);
            closed = stop = true;
            pending.swap(jobs);
        }
        cv.notify_all();
        for (Job* j : pending) failJob(j, "service closed");
        for (Slot& s : slots) if (s.th.joinable()) s.th.join();
        destroyObjects();
        queuedFailed = pending.size();
        closeDone = true;
    }
};

namespace {
bool readSpv(const std::string& path, std::vector<uint32_t>& out) {
    std::ifstream f(path.c_str(), std::ios::binary);
    if (!f) return false;
    const std::vector<char> b((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    if (b.empty() || b.size() % 4 != 0) return false;
    out.resize(b.size() / 4);
    std::memcpy(out.data(), b.data(), b.size());
    return true;
}
std::future<void> ready() { std::promise<void> p; p.set_value(); return p.get_future(); }
void embedded(Service* s) {
    s->certSpv.assign(kCertWords, kCertWords + sizeof kCertWords / 4);
    s->flipSpv.assign(kFlipWords, kFlipWords + sizeof kFlipWords / 4);
}

/* ---- the engine's slot (one per published VkDevice) ---- */
std::mutex g_engMu;
struct EngineSlot {
    VkPhysicalDevice pd = VK_NULL_HANDLE; VkDevice dev = VK_NULL_HANDLE; VkQueue q = VK_NULL_HANDLE;
    uint32_t fam = UINT32_MAX;
    std::string off;          /* why there is no private queue (publish) */
    bool published = false, tried = false;
    Service* svc = nullptr;   /* created on the first engine_service() after a publish */
};
EngineSlot g_eng;                           /* under g_engMu */
std::atomic<Service*> g_engFast{ nullptr };   /* the live service, lock-free reads */
std::atomic<bool> g_engTried{ false };        /* engine_service() already decided for this slot */

bool optedOut() {
    const char* e = og_getenv("OPENGIRL_LADDER_GPU");
    return e && e[0] == '0' && e[1] == '\0';
}
/* [HYB3] the pixel screen's opt-out (kPixelGpu, ladder_gpu.h) and what the decided slot serves: cert / flip, MODE 3 */
bool pixelOptedOut() {
    const char* e = og_getenv("OPENGIRL_PIXEL_GPU");
    return e && e[0] == '0' && e[1] == '\0';
}
std::atomic<bool> g_engCertFlip{ false }, g_engPixel{ false };   /* stored before g_engTried (release) */
/* [GI2 r4] the forced-no-queue NEG (G2 item 2; diagnostic, default absent): the CPU route must run every build */
bool negNoQueue() {
    const char* e = og_getenv("OPENGIRL_LADDER_GPU_NEG");
    return e && std::strcmp(e, "noqueue") == 0;
}
/* [OPEN 1 b9 AV] the null-handle guard's NEG: set ONLY by test_disable_null_guard (ladder-gpu-selftest's G2c child). No env
 * var reaches it (Envy: no env var may switch a safety guard off in the product); the product never calls the setter. */
std::atomic<bool> g_testNullGuardOff{ false };
bool negNullGuard() { return g_testNullGuardOff.load(std::memory_order_relaxed); }
/* [GI2 r7] the no-leaf-lock NEG (G2 item 5c's VUID oracle; diagnostic, default absent): device_wait_idle skips g_queueMx, so
 * the validation layer's thread-safety check must report vkDeviceWaitIdle against a builder vkQueueSubmit (selftest G2a). */
bool negNoLock() {
    static const bool v = [] { const char* e = og_getenv("OPENGIRL_LADDER_GPU_NEG"); return e && std::strcmp(e, "nolock") == 0; }();
    return v;
}
std::atomic<uint64_t> g_engCpuRouted{ 0 };   /* engine_service() returned nullptr (engine_cpu_routed) */
}  // namespace

/* [GI2 r3, review F5] lanes/lane-M_GI2_CERTBOUND_2026-10-10.md (Opus derivation, float32 emulation probe): with the kernel's
 * toleranced inside test and stop threshold, the float value falls below the exact one by at most 30 ulp(scale) (lattice point
 * 9.5 + plane distance 19.4 + slack) + 13 u value (sqrt, the add, pn^2); the over side is at most 121 ulp(scale) + 17 u value. */
double cert_margin(double scale, double value) {
    if (!(scale > 0.0) || !std::isfinite(scale)) return 0.0;
    return 30.0 * std::ldexp(1.0, std::ilogb(scale) - 23) + 13.0 * std::ldexp(std::fabs(value), -24);
}
double cert_gate_excess(double scale, double value) {
    if (!(scale > 0.0) || !std::isfinite(scale)) return 0.0;
    return std::max(1e-6 * scale, 151.0 * std::ldexp(1.0, std::ilogb(scale) - 23) + 30.0 * std::ldexp(std::fabs(value), -24));
}

bool flip_route_cpu(const double* P, const double* Q, const double* R, double scale) {
    const D3 A{ P[0], P[1], P[2] }, B{ Q[0], Q[1], Q[2] }, C{ R[0], R[1], R[2] };
    const D3 n = crs(sub(B, A), sub(C, A));   /* mesh_ladder.cpp triN's order */
    const double perim = std::sqrt(dot(sub(B, A), sub(B, A))) + std::sqrt(dot(sub(C, B), sub(C, B))) + std::sqrt(dot(sub(A, C), sub(A, C)));
    /* 4 x the kernel's errN = 4 u scale perimeter (shaders/ladder_flipgpu.comp, u = 5.97e-8) */
    return std::sqrt(dot(n, n)) <= 16.0 * 5.97e-8 * scale * perim;
}

void request_trim(Service* s) {   /* [fix #2 B3] no lock: a lost wake-up is covered by the slot's 5 s idle timeout */
    if (!s) return;
    s->trimSeq.fetch_add(1, std::memory_order_relaxed);
    s->cv.notify_all();
}
void request_trim() { request_trim(g_engFast.load(std::memory_order_acquire)); }
void set_load_window(bool loading) {
    g_loadWindow.store(loading, std::memory_order_relaxed);
    if (!loading) request_trim();   /* [fix #2 B3] */
}

bool diag_trace() { return diagTrace(); }

VkResult device_wait_idle(VkDevice dev, const char* site, int line) {
    if (negNoLock()) return vkDeviceWaitIdle(dev);   /* the NEG only: the host-sync violation the lock exists to prevent */
    const bool tr = diagTrace();   /* [r8 DIAG] */
    const double q0 = tr ? ladder_pool::qpc_ms() : 0.0;
    const auto t0 = std::chrono::steady_clock::now();
    double lockMs = 0, gfxMs = 0;
    VkResult r;
    std::mutex* const gm = g_gfxQueueMx.load(std::memory_order_acquire);   /* null = standalone (no engine) */
    {
        std::lock_guard<std::mutex> lk(g_queueMx);   /* 1st: the builder queue (order g_queueMx < queueMx) */
        if (tr) lockMs = msSince(t0);
        std::unique_lock<std::mutex> lg;
        if (gm) lg = std::unique_lock<std::mutex>(*gm);   /* 2nd: the engine's graphics queue (withQueue's lock) */
        if (tr) gfxMs = msSince(t0) - lockMs;
        r = vkDeviceWaitIdle(dev);
    }
    /* the POS-pause arms at the RECREATE sites only (recreateSwapchain / tryRecreateSwapchain / recreateSurface / recreateFrameSync /
     * *::recreateOnResize): arming at every idle would turn the builder off whenever idles are frequent (e.g. per texture destroy) */
    if (diagPauseMs() > 0 && site && std::strstr(site, "ecreate"))
        g_pauseUntilQpc.store(ladder_pool::qpc_ms() + diagPauseMs(), std::memory_order_relaxed);
    if (tr && slDiagLineOk()) std::fprintf(stdout, "[LADDER-GPU-TRACE] idle qpcMs=%.1f tid=%lu role=%u lockMs=%.2f gfx=%d gfxMs=%.2f idleMs=%.1f site=%s:%d\n",
                         q0, (unsigned long)GetCurrentThreadId(), ThreadLedger_ThisThreadRole(), lockMs, gm ? 1 : 0, gfxMs,
                         msSince(t0) - lockMs - gfxMs, site ? site : "?", line);
    return r;
}

void engine_set_gfx_queue_lock(std::mutex* m) { g_gfxQueueMx.store(m, std::memory_order_release); }

/* [PIXUNION] ladder_gpu.h. Reads only the slots' atomics: takes no lock, so it cannot block on the device-lost path. */
void note_device_lost() {   /* [PIXUNION, from Duet item 38] */
    Service* s = g_engFast.load(std::memory_order_acquire);
    const double now = ladder_pool::qpc_ms();
    if (!s) {
        lostLine("[LADDER-GPU-LOST] qpcMs=%.1f service=none (not born yet, off or closed: no builder GPU work live)\n", now);
    } else {
        for (int i = 0; i < s->nSlots; ++i) {
            const Slot& t = s->slots[i];
            const double sub = t.subQpc.load(std::memory_order_acquire), done = t.doneQpc.load(std::memory_order_acquire);
            lostLine("[LADDER-GPU-LOST] qpcMs=%.1f slot=%d inFlight=%d cls=%d items=%u submits=%llu lastSubmitQpcMs=%.3f"
                     " lastDoneQpcMs=%.3f\n",
                     now, i, sub > done ? 1 : 0, t.subCls.load(std::memory_order_relaxed), t.subItems.load(std::memory_order_relaxed),
                     (unsigned long long)t.subN.load(std::memory_order_relaxed), sub, done);
        }
    }
}

uint64_t engine_cpu_routed() { return g_engCpuRouted.load(std::memory_order_relaxed); }

void test_disable_null_guard(bool off) { g_testNullGuardOff.store(off, std::memory_order_relaxed); }

void engine_publish(VkPhysicalDevice pd, VkDevice dev, uint32_t queueFamily, VkQueue queue, const char* offReason) {
    std::lock_guard<std::mutex> lk(g_engMu);
    g_eng = EngineSlot();   /* a previous slot's Service (closed) stays allocated for its stragglers */
    g_eng.pd = pd; g_eng.dev = dev; g_eng.fam = queueFamily; g_eng.q = queue; g_eng.published = true;
    g_eng.off = offReason ? offReason : "";
    if (negNoQueue()) { g_eng.q = VK_NULL_HANDLE; g_eng.off = "NEG noqueue (OPENGIRL_LADDER_GPU_NEG, diagnostic)"; }
    g_engFast.store(nullptr, std::memory_order_release);
    g_engTried.store(false, std::memory_order_release);
}

static Service* engineServiceDecide() {
    if (g_engTried.load(std::memory_order_acquire)) return g_engFast.load(std::memory_order_acquire);
    std::lock_guard<std::mutex> lk(g_engMu);
    if (g_eng.tried) return g_eng.svc;
    if (!g_eng.published) return nullptr;   /* no device yet: not decided, ask again later */
    g_eng.tried = true;
    /* [HYB3] two users of one service: cert / flip (kBuilderGpu, OPENGIRL_LADDER_GPU=0) and the pixel screen (kPixelGpu,
     * OPENGIRL_PIXEL_GPU=0). Each prints its own ON / OFF line; the [LADDER-GPU] lines keep their pre-HYB3 meaning (cert / flip). */
    const bool cf = kBuilderGpu && !optedOut();
    const bool px = kPixelGpu && !pixelOptedOut();
    const std::string cfWhy = !kBuilderGpu ? "kBuilderGpu=false (off in code)" : "OPENGIRL_LADDER_GPU=0";
    const std::string pxWhy = !kPixelGpu ? "kPixelGpu=false (off in code)" : "OPENGIRL_PIXEL_GPU=0";
    g_engCertFlip.store(false, std::memory_order_relaxed); g_engPixel.store(false, std::memory_order_relaxed);
    auto off = [&](const std::string& why) -> Service* {
        std::fprintf(stdout, "[LADDER-GPU] OFF reason=%s (the builder runs its CPU path)\n", cf ? why.c_str() : cfWhy.c_str());
        std::fprintf(stdout, "[LADDER-PIXGPU] OFF reason=%s (the decimator's pixel screen routes every band to the CPU walk)\n",
                     px ? why.c_str() : pxWhy.c_str());
        std::fflush(stdout);
        g_engTried.store(true, std::memory_order_release);
        return nullptr;
    };
    if (!cf && !px) return off(cfWhy);   /* [PLANB] first: never touches the slot's handles */
    if (g_eng.q == VK_NULL_HANDLE) return off(g_eng.off.empty() ? std::string("no private compute queue") : g_eng.off);
    /* [OPEN 1 b9 AV] a null physical device / device is GPU-off, never dereferenced. Since HYB3 the pixel screen is a second
     * user of the slot, so kBuilderGpu=false alone no longer keeps the handles untouched (b9's G2c: a dummy queue with null
     * pd / device reached vkGetPhysicalDeviceProperties(VK_NULL_HANDLE) = an AV in vulkan-1.dll). The one product publisher
     * (vk_engine.cpp, after vkCreateDevice's VK_CHECK, which aborts on failure) never publishes null; this is the backstop. */
    if ((g_eng.pd == VK_NULL_HANDLE || g_eng.dev == VK_NULL_HANDLE) && !negNullGuard())
        return off("null physical device / device handle (never dereferenced)");
    Service* s = new Service();
    s->owned = false;
    s->pd = g_eng.pd; s->dev = g_eng.dev; s->q = g_eng.q; s->fam = g_eng.fam;
    vkGetPhysicalDeviceProperties(s->pd, &s->props); vkGetPhysicalDeviceMemoryProperties(s->pd, &s->mem);
    s->name = s->props.deviceName;
    uint32_t n = 0;
    vkGetPhysicalDeviceQueueFamilyProperties(s->pd, &n, nullptr);
    std::vector<VkQueueFamilyProperties> fams(n); vkGetPhysicalDeviceQueueFamilyProperties(s->pd, &n, fams.data());
    s->tsBits = (s->fam < n && s->props.limits.timestampComputeAndGraphics) ? fams[s->fam].timestampValidBits : 0;
    const bool computeOnly = s->fam < n && !(fams[s->fam].queueFlags & VK_QUEUE_GRAPHICS_BIT);
    embedded(s);
    s->nSlots = decideSlots(true, s->slotsWhy);   /* [L1] */
    try {
        s->createObjects();
    } catch (const VkFail& f) {
        s->destroyObjects();
        delete s;
        return off("create: " + failText(f));
    } catch (const std::bad_alloc&) {
        s->destroyObjects();
        delete s;
        return off("create: host OOM");
    }
    try {
        s->startThreads();
    } catch (const std::system_error&) {   /* review #2: a partial start is unwound (the started slot joined), never left running */
        s->close();
        delete s;
        return off("thread start");
    }
    g_eng.svc = s;
    g_engCertFlip.store(cf, std::memory_order_relaxed); g_engPixel.store(px, std::memory_order_relaxed);
    g_engFast.store(s, std::memory_order_release);
    g_engTried.store(true, std::memory_order_release);
    if (cf)
        std::fprintf(stdout, "[LADDER-GPU] ON device=%s fam=%u %s ts=%u slots=%d sliceMs=%.0f/%.0f arenaCapMB=%.0f slotRule=%s (builder step 5b: certs + flip verdicts; opt-out OPENGIRL_LADDER_GPU=0)\n",
                     s->name.c_str(), s->fam, computeOnly ? "compute-only" : "graphics-family-queue1", s->tsBits, s->nSlots, kSliceMsPlay, kSliceMsLoad,
                     (double)kArenaCap / 1048576.0, s->slotsWhy.c_str());
    else
        std::fprintf(stdout, "[LADDER-GPU] OFF reason=%s (the builder runs its CPU path)\n", cfWhy.c_str());
    if (px)
        std::fprintf(stdout, "[LADDER-PIXGPU] ON device=%s fam=%u %s ts=%u slots=%d sliceMs=%.0f/%.0f arenaCapMB=%.0f slotRule=%s (decimator pixel screen, MODE 3; opt-out OPENGIRL_PIXEL_GPU=0)\n",
                     s->name.c_str(), s->fam, computeOnly ? "compute-only" : "graphics-family-queue1", s->tsBits, s->nSlots, kSliceMsPlay, kSliceMsLoad,
                     (double)kArenaCap / 1048576.0, s->slotsWhy.c_str());
    else
        std::fprintf(stdout, "[LADDER-PIXGPU] OFF reason=%s (the decimator's pixel screen routes every band to the CPU walk)\n", pxWhy.c_str());
    if (diagTrace()) {   /* [r8 DIAG] the device's queue families (Envy's item 2) */
        std::string f;
        for (uint32_t i = 0; i < n; ++i) {
            char b[80]; std::snprintf(b, sizeof b, " %u:flags=0x%x,count=%u", i, (unsigned)fams[i].queueFlags, fams[i].queueCount); f += b;
        }
        std::fprintf(stdout, "[LADDER-GPU-TRACE] families%s builderFam=%u deviceType=%d pauseMs=%.0f sliceMs=%.1f\n", f.c_str(), s->fam,
                     (int)s->props.deviceType, diagPauseMs(), diagSliceMs());
    }
    std::fflush(stdout);
    return s;
}

Service* engine_service() {
    Service* s = engineServiceDecide();
    if (s && !g_engCertFlip.load(std::memory_order_relaxed)) s = nullptr;   /* [HYB3] the service may be up for MODE 3 alone */
    if (!s) g_engCpuRouted.fetch_add(1, std::memory_order_relaxed);
    return s;
}

Service* engine_pixel_service() {
    Service* s = engineServiceDecide();
    return s && g_engPixel.load(std::memory_order_relaxed) ? s : nullptr;
}

void engine_close() {
    std::lock_guard<std::mutex> lk(g_engMu);
    g_engFast.store(nullptr, std::memory_order_release);
    g_engTried.store(true, std::memory_order_release);   /* until the next publish: the CPU path */
    g_eng.tried = true;
    Service* s = g_eng.svc;
    g_eng.svc = nullptr;
    g_eng.published = false;
    if (!s) {
        std::fprintf(stdout, "[LADDER-GPU] CLOSED no service cpuRouted=%llu\n", (unsigned long long)engine_cpu_routed());
        std::fflush(stdout);
        return;
    }
    s->close();
    const Totals t = totals(s);
    std::fprintf(stdout, "[LADDER-GPU] CLOSED device=%s certJobs=%llu flipJobs=%llu failures=%llu oom=%llu cancelled=%llu queuedFailed=%zu submits=%llu "
                 "maxSliceMs=%.1f arenaPeakMB=%.1f gpuMsCert=%.0f gpuMsFlip=%.0f submitCpuMs=%.0f cpuRouted=%llu idleTrims=%llu arenaDevPeakMB=%.1f\n",
                 s->name.c_str(), (unsigned long long)t.certJobs, (unsigned long long)t.flipJobs, (unsigned long long)t.failures,
                 (unsigned long long)t.oom, (unsigned long long)t.cancelled, s->queuedFailed, (unsigned long long)t.submits,
                 t.maxSliceGpuMs, t.arenaPeakMB, t.gpuMsCert, t.gpuMsFlip, t.submitThreadCpuMs, (unsigned long long)engine_cpu_routed(),
                 (unsigned long long)t.idleTrims, t.arenaDevPeakMB);
    std::fflush(stdout);
    /* s stays allocated on purpose (ladder_gpu.h): a worker past ladder_pool's bounded shutdown wait may still hold it */
}

Service* create_standalone(const char* spvDir, int deviceIndex, std::string* why) {
    Service* s = new Service();
    if (spvDir && spvDir[0]) {
        const std::string dir = spvDir;
        if (!readSpv(dir + "/ladder-certgpu.spv", s->certSpv) || !readSpv(dir + "/ladder-flipgpu.spv", s->flipSpv)) {
            if (why) *why = "cannot read ladder-certgpu.spv / ladder-flipgpu.spv under " + dir;
            delete s;
            return nullptr;
        }
    } else {
        embedded(s);
    }
    try {
        VkApplicationInfo app{ VK_STRUCTURE_TYPE_APPLICATION_INFO }; app.apiVersion = VK_API_VERSION_1_2;
        VkInstanceCreateInfo ic{ VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO }; ic.pApplicationInfo = &app;
        LG_VK(vkCreateInstance(&ic, nullptr, &s->inst));
        uint32_t n = 0; LG_VK(vkEnumeratePhysicalDevices(s->inst, &n, nullptr));
        if (n == 0) throw VkFail{ VK_ERROR_INITIALIZATION_FAILED, "no Vulkan device" };
        std::vector<VkPhysicalDevice> pds(n); LG_VK(vkEnumeratePhysicalDevices(s->inst, &n, pds.data()));
        int pick = -1;
        for (uint32_t i = 0; i < n; ++i) {
            VkPhysicalDeviceProperties p; vkGetPhysicalDeviceProperties(pds[i], &p);
            if (pick < 0 && p.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU) pick = (int)i;
        }
        if (deviceIndex >= 0) pick = deviceIndex;
        if (pick < 0) pick = 0;
        if (pick >= (int)n) throw VkFail{ VK_ERROR_INITIALIZATION_FAILED, "device index" };
        s->pd = pds[(size_t)pick];
        vkGetPhysicalDeviceProperties(s->pd, &s->props); vkGetPhysicalDeviceMemoryProperties(s->pd, &s->mem);
        s->name = s->props.deviceName;
        vkGetPhysicalDeviceQueueFamilyProperties(s->pd, &n, nullptr);
        std::vector<VkQueueFamilyProperties> fams(n); vkGetPhysicalDeviceQueueFamilyProperties(s->pd, &n, fams.data());
        s->fam = 0; while (s->fam < n && !(fams[s->fam].queueFlags & VK_QUEUE_COMPUTE_BIT)) ++s->fam;
        if (s->fam == n) throw VkFail{ VK_ERROR_INITIALIZATION_FAILED, "no compute queue" };
        s->tsBits = fams[s->fam].timestampValidBits;
        if (s->tsBits == 0 || !s->props.limits.timestampComputeAndGraphics) throw VkFail{ VK_ERROR_INITIALIZATION_FAILED, "no compute timestamps" };
        float prio = 1;
        VkDeviceQueueCreateInfo qi{ VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO }; qi.queueFamilyIndex = s->fam; qi.queueCount = 1; qi.pQueuePriorities = &prio;
        VkDeviceCreateInfo dc{ VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO }; dc.queueCreateInfoCount = 1; dc.pQueueCreateInfos = &qi;
        LG_VK(vkCreateDevice(s->pd, &dc, nullptr, &s->dev)); vkGetDeviceQueue(s->dev, s->fam, 0, &s->q);
        s->nSlots = decideSlots(false, s->slotsWhy);   /* [L1] standalone: 2 unless OPENGIRL_LADDER_GPU_BUDGET_MB / a force */
        s->createObjects();
    } catch (const VkFail& f) {
        if (why) *why = failText(f);
        destroy(s);
        return nullptr;
    }
    try {
        s->startThreads();
    } catch (const std::system_error&) {   /* review #2: as engineServiceDecide */
        if (why) *why = "thread start";
        destroy(s);
        return nullptr;
    }
    return s;
}

void close(Service* s) { if (s) s->close(); }

void destroy(Service* s) {
    if (!s) return;
    s->close();
    if (s->owned) {
        if (s->dev) vkDestroyDevice(s->dev, nullptr);
        if (s->inst) vkDestroyInstance(s->inst, nullptr);
    }
    delete s;
}

const char* device_name(const Service* s) { return s ? s->name.c_str() : "(none)"; }
VkDevice device_handle(const Service* s) { return s ? s->dev : VK_NULL_HANDLE; }
void set_neg(Service* s, int n) { if (s) s->neg.store(n); }
void set_max_slice(Service* s, uint32_t items) { if (s) s->maxSlice.store(items); }
void set_fault(int site) { g_fault.store(site, std::memory_order_relaxed); }
uint32_t fault_hits() { return g_faultHits.load(std::memory_order_relaxed); }

Totals totals(Service* s) {
    if (!s) return Totals();
    std::lock_guard<std::mutex> lk(s->totMu);
    Totals t = s->tot;
    t.arenaNowMB = (double)s->arenaNow / (1024.0 * 1024.0);
    t.arenaDevNowMB = (double)s->arenaDevNow / (1024.0 * 1024.0);
    t.slots = s->nSlots;
    return t;
}

void set_vram_budget_mb(uint32_t mb) { g_budgetMB.store(mb, std::memory_order_release); }
int slot_count(const Service* s) { return s ? s->nSlots : 0; }
const char* slot_reason(const Service* s) { return s ? s->slotsWhy.c_str() : "(none)"; }

std::shared_ptr<const SrcTopo> build_src_topo(const double* v, const int* srcT, uint32_t nSrcT) {
    if (!v || !srcT || nSrcT == 0) return nullptr;
    faultAt(FAULT_SRC_TOPO);
    auto s = std::make_shared<SrcTopo>();
    buildTopo(*s, v, srcT, nSrcT, true);
    return s;
}

CertTicket cert_async(Service* s, const CertIn& in) {
    const auto t0 = std::chrono::steady_clock::now();
    CertTicket t;
    t.out = std::make_shared<CertOut>();
    CertOut& out = *t.out;
    out.dLS.assign(in.levels.size(), 0.0); out.dSL.assign(in.levels.size(), 0.0);
    out.scale = coordScale(in.v, in.nV);
    if (!s) { out.why = "no GPU service"; t.done = ready(); return t; }
    if (in.levels.empty()) { out.ok = true; t.done = ready(); return t; }
    std::unique_ptr<Job> j(new Job());
    j->kind = 0; j->co = t.out;
    if (!packCert(in, j->cp, out.why)) { out.msHost = msSince(t0); t.done = ready(); return t; }
    out.points = j->cp.nPts;
    out.msHost = msSince(t0);
    t.done = s->enqueue(j.release());
    return t;
}

FlipTicket flip_async(Service* s, const FlipIn& in) {
    const auto t0 = std::chrono::steady_clock::now();
    FlipTicket t;
    t.out = std::make_shared<FlipOut>();
    FlipOut& out = *t.out;
    if (!s) { out.why = "no GPU service"; t.done = ready(); return t; }
    if (in.nQ == 0) { out.ok = true; t.done = ready(); return t; }
    std::unique_ptr<Job> j(new Job());
    j->kind = 1; j->fo = t.out;
    if (!packFlip(in, j->fp, out.why)) { out.msHost = msSince(t0); t.done = ready(); return t; }
    out.msHost = msSince(t0);
    t.done = s->enqueue(j.release());
    return t;
}

/* ---- [HYB3] MODE 3 ---- */
VkCommandBuffer pix_cb(PixSliceCtx& c) { return c.slot->cb; }
VkBuffer pix_buffer(PixSliceCtx& c, int i, VkDeviceSize bytes) { return c.svc->pixBuffer(*c.slot, i, bytes); }
void pix_upload(PixSliceCtx& c, VkBuffer dst, VkDeviceSize dstOff, const void* src, VkDeviceSize bytes) {
    if (!bytes) return;
    Buf& st = c.slot->staging;
    if (c.stOff + bytes > st.size) throw std::out_of_range("pix_upload: more than PixWork::staging_bytes() in one slice");
    std::memcpy((uint8_t*)st.map + c.stOff, src, (size_t)bytes);
    VkBufferCopy cp{ c.stOff, dstOff, bytes };
    vkCmdCopyBuffer(c.slot->cb, st.b, dst, 1, &cp);
    c.stOff += (bytes + 15) & ~(VkDeviceSize)15;
}
void pix_download(PixSliceCtx& c, VkBuffer src, VkDeviceSize srcOff, VkDeviceSize rbOff, VkDeviceSize bytes) {
    if (!bytes) return;
    Slot& s = *c.slot;
    if (rbOff + bytes > s.readback.size) throw std::out_of_range("pix_download: past PixWork::readback_bytes()");
    Service::barrier(s, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_SHADER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_READ_BIT);
    VkBufferCopy cp{ srcOff, rbOff, bytes };
    vkCmdCopyBuffer(s.cb, src, s.readback.b, 1, &cp);
    Service::barrier(s, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_HOST_BIT, VK_ACCESS_HOST_READ_BIT);
}
const void* pix_readback_map(PixSliceCtx& c) { return c.slot->readback.map; }
VkDescriptorSet pix_set(PixSliceCtx& c, int which) { return c.svc->pixSet(*c.slot, which); }
void pix_barrier(PixSliceCtx& c, VkPipelineStageFlags src, VkAccessFlags srcA, VkPipelineStageFlags dst, VkAccessFlags dstA) {
    Service::barrier(*c.slot, src, srcA, dst, dstA);
}
bool pix_cancelled(const PixSliceCtx& c) { return c.job->cancelled() || c.svc->stopping.load(std::memory_order_relaxed); }

PixTicket pix_async(Service* s, std::shared_ptr<PixWork> w) {
    PixTicket t;
    t.out = std::make_shared<PixOut>();
    if (!s) { t.out->why = "no GPU service"; t.done = ready(); return t; }
    if (!w) { t.out->why = "no work"; t.done = ready(); return t; }
    std::string why;
    if (!s->ensurePixKernels(*w, why)) { t.out->why = why; t.done = ready(); return t; }
    std::unique_ptr<Job> j(new Job());
    j->kind = 2; j->pw = std::move(w); j->po = t.out;
    t.done = s->enqueue(j.release());
    return t;
}

}  // namespace ladder_gpu
