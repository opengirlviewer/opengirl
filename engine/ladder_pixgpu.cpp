/* ladder_pixgpu.cpp -- (b1) HYB3 item 2: the decimator's GPU pixel screen (ladder_gpu MODE 3). [lane-QD 2026-10-17]
 * See ladder_pixgpu.h for the contract. This file packs one mesh, plans the job's slices and records them through ladder_gpu's
 * MODE-3 accessors (ladder_gpu.h PixSliceCtx); ladder_gpu owns every Vulkan object of a slot, the queue, slicing and the cap.
 *
 * Per slice (ladder_gpu's ramp gives `items` cost units; at least one level tile is always recorded):
 *   start barrier -> descriptor uploads (jobs, tiles, chunks) -> fills (big-list count = 0; the new tiles' samples = empty;
 *   first slice: the counters) -> raster depth (small, big) -> raster id (small, big) -> compare -> (last slice) download.
 * Work order: groups (band, view) in band-major order; per group the HIGH tile, then every level tile. A group may be split
 * across slices only when its HIGH tile sits at sample offset 0 of the sample buffer (then the next slice re-uses it as is:
 * buffer contents persist across the slices of one job). The mesh arrays upload first, <= kUploadChunk per slice.
 * Units: a tile costs 1 + (samples + 2 x triangles) / 32768; an upload slice reports 1 unit (the ramp then starts small). */
#include "ladder_pixgpu.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <stdexcept>
#include <vector>

namespace ladder_pixgpu {

namespace {

const uint32_t kRasterWords[] =
#include "ladder_pix_raster.inc"
;
const uint32_t kCmpWords[] =
#include "ladder_pix_cmp.inc"
;

constexpr int kHist = 4000, kHistSlot = kHist + 2, kChunk = 1024, kCnt = 16;
constexpr uint32_t kBigGroups = 1024;                    /* workgroups of the big-triangle passes (grid-stride over the list) */
constexpr VkDeviceSize kUploadChunk = 16ull << 20;       /* mesh bytes uploaded per slice */
constexpr uint64_t kSbCapSamples = 8ull << 20;           /* sample buffer: (key, id) pairs, 64 MB at most */
/* [lane-QD 10-17m, Envy 18:4x] a BYTE cap on the slice beside the 2 ms time target: B_BIG holds 4 B per triangle rastered in
 * the slice, and the time target lets a faster GPU take bigger slices, so without it one slot's peak grows with GPU speed. A
 * slice takes no further tile past 4 M triangles (16 MB); its first level tile always goes in (a single huge arm pair may
 * exceed it: bounded by the mesh). Slicing changes no row: tiles are independent, the counters integer sums. */
constexpr uint64_t kBigCapTris = 4ull << 20;
/* [G6, b11] TEST ONLY: the cap both slice tests read; test_set_big_cap_tris (ladder_pixgpu.h) lowers it so the slicing exactness
 * check can force it to bind. The viewer never sets it: one relaxed load per slice plan. */
std::atomic<uint64_t> g_bigCapTris{ kBigCapTris };
constexpr int kMaxTilesPerSlice = 4096;
/* [F2, FF review F2, lane-OP 10-18, Envy GO] the big-triangle passes (modes 1 / 3) scan each big triangle's WHOLE clamped bbox, so a
 * tile's real work is its samples + 2 x triangles (the small passes) + 2 x the sum of its big triangles' bbox samples: a thin
 * diagonal triangle has a tiny area and a tile-sized bbox. pack() counts that sum per (group, arm) on the host (bigSamples) and
 * cost() charges it, so the 2 ms ramp gives such tiles their own slices (exact: tiles are independent, rows are integer sums).
 * The planner cannot go below a slice's FORCED part (a group's HIGH tile + one level tile, or one level tile of a split group):
 * a mesh whose forced part exceeds kRouteBigSamples is ROUTED (start() returns null: every band to the CPU walk, the safe side). */
constexpr uint64_t kSmallBbox = 256;                 /* ladder_pix_raster.comp kSmall: a bbox above this many samples is big */
/* kRouteBigSamples: Envy 10-18 STALL-CLASS ruling (not the TDR-class 2^30). Measured big-pass rate (ladder-pix-f2-unit S4) on
 * BoxName's iGPU, the slowest GPU class we have: 0.327 ms per 1 M samples -> ~22 ms for one forced part at 64 M (BoxName iGPU 0.130 ->
 * ~8.7 ms), vs ~350 ms at 2^30. The TestVenue census: 0 routed, largest forced part 30.5 M static / 15.3 M rigged. A rarer giant is
 * ROUTED (the CPU walk, the same certified ladder: ladder-pix-f2-route) instead of a long submission. */
constexpr uint64_t kRouteBigSamples = 64ull << 20;   /* bbox samples in one forced part */
std::atomic<int> g_f2Mode{0};                        /* [F2] TEST ONLY (test_set_f2_mode): 1 = the pre-F2 planner, no routing */
std::atomic<bool> g_forceRoute{false};               /* [F2 B2] TEST ONLY (test_set_force_route): every mesh ROUTED */
std::atomic<uint64_t> c_routedBig{0}, c_bigHostUs{0}, c_bigMeshes{0};
constexpr double kPi = 3.14159265358979323846;
const double kViewAzEl[kViews][2] = { { 0, 20 }, { 90, 20 }, { 180, 20 }, { 270, 20 }, { 45, 50 }, { 135, 50 }, { 225, 50 }, { 315, 50 } };

enum : int { B_POS, B_NRM, B_UV, B_IDX, B_FACE, B_JOBS, B_BIG, B_SMP, B_TILES, B_CHUNKS, B_CNT, B_HIST, B_COUNT };
static_assert(B_COUNT <= ladder_gpu::kPixBufs, "pix buffers");

struct RJob { int32_t a[4], b[4]; float r[4], u[4], f[4]; };          /* ladder_pix_raster.comp RJob, std430 */
struct CTile { int32_t a[4], b[4], c[4]; float r[4], u[4], z[4]; };   /* ladder_pix_cmp.comp CTile, std430 */
struct RasterPC { int32_t p[4], q[4]; };
struct CmpPC { int32_t p[4]; float sun[3][4]; };
static_assert(sizeof(RJob) == 80 && sizeof(CTile) == 96 && sizeof(RasterPC) == 32 && sizeof(CmpPC) == 64, "layouts");

inline double dot3(const double* a, const double* b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
inline void cross3(const double* a, const double* b, double* o) {
    o[0] = a[1] * b[2] - a[2] * b[1]; o[1] = a[2] * b[0] - a[0] * b[2]; o[2] = a[0] * b[1] - a[1] * b[0];
}
inline void norm3(double* a) { const double l = std::sqrt(dot3(a, a)); if (l > 0) { a[0] /= l; a[1] /= l; a[2] /= l; } }

/* ---------------------------------------------------------------- kernels (once per service) */
struct Kernels final : ladder_gpu::PixKernels {
    VkDevice dev = VK_NULL_HANDLE;
    VkDescriptorSetLayout dsl[2] = {};
    VkPipelineLayout pl[2] = {};
    VkPipeline pipe[2] = {};
    static constexpr uint32_t kN[2] = { 5, 10 };

    bool create(VkDevice d, VkPhysicalDevice pd, std::string* why) override {
        dev = d;
        VkPhysicalDeviceProperties pr; vkGetPhysicalDeviceProperties(pd, &pr);
        if (pr.limits.maxPerStageDescriptorStorageBuffers < kN[1] || pr.limits.maxComputeWorkGroupCount[0] < 65535u ||
            pr.limits.maxComputeWorkGroupCount[1] < 65535u || pr.limits.maxComputeWorkGroupInvocations < 256u ||
            pr.limits.maxPushConstantsSize < sizeof(CmpPC)) {
            if (why) *why = "pix: device limits (storage buffers / workgroups / push constants)";
            return false;
        }
        const uint32_t* words[2] = { kRasterWords, kCmpWords };
        const size_t bytes[2] = { sizeof(kRasterWords), sizeof(kCmpWords) };
        const uint32_t pcBytes[2] = { (uint32_t)sizeof(RasterPC), (uint32_t)sizeof(CmpPC) };
        for (int k = 0; k < 2; ++k) {
            VkDescriptorSetLayoutBinding b[10] = {};
            for (uint32_t i = 0; i < kN[k]; ++i) {
                b[i].binding = i; b[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; b[i].descriptorCount = 1;
                b[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
            }
            VkDescriptorSetLayoutCreateInfo li{ VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO };
            li.bindingCount = kN[k]; li.pBindings = b;
            if (vkCreateDescriptorSetLayout(dev, &li, nullptr, &dsl[k]) != VK_SUCCESS) { if (why) *why = "pix: set layout"; destroy(dev); return false; }
            VkPushConstantRange pcr{ VK_SHADER_STAGE_COMPUTE_BIT, 0, pcBytes[k] };
            VkPipelineLayoutCreateInfo pli{ VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO };
            pli.setLayoutCount = 1; pli.pSetLayouts = &dsl[k]; pli.pushConstantRangeCount = 1; pli.pPushConstantRanges = &pcr;
            if (vkCreatePipelineLayout(dev, &pli, nullptr, &pl[k]) != VK_SUCCESS) { if (why) *why = "pix: pipeline layout"; destroy(dev); return false; }
            VkShaderModuleCreateInfo si{ VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO };
            si.codeSize = bytes[k]; si.pCode = words[k];
            VkShaderModule sm = VK_NULL_HANDLE;
            if (vkCreateShaderModule(dev, &si, nullptr, &sm) != VK_SUCCESS) { if (why) *why = "pix: shader module"; destroy(dev); return false; }
            VkComputePipelineCreateInfo ci{ VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO };
            ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO; ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
            ci.stage.module = sm; ci.stage.pName = "main"; ci.layout = pl[k];
            const VkResult r = vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &ci, nullptr, &pipe[k]);
            vkDestroyShaderModule(dev, sm, nullptr);
            if (r != VK_SUCCESS) { if (why) *why = "pix: compute pipeline"; destroy(dev); return false; }
        }
        return true;
    }
    int layouts(VkDescriptorSetLayout out[ladder_gpu::kPixLayouts], uint32_t storage[ladder_gpu::kPixLayouts]) const override {
        for (int k = 0; k < 2; ++k) { out[k] = dsl[k]; storage[k] = kN[k]; }
        return 2;
    }
    void destroy(VkDevice d) override {
        for (int k = 0; k < 2; ++k) {
            if (pipe[k]) vkDestroyPipeline(d, pipe[k], nullptr);
            if (pl[k]) vkDestroyPipelineLayout(d, pl[k], nullptr);
            if (dsl[k]) vkDestroyDescriptorSetLayout(d, dsl[k], nullptr);
            pipe[k] = VK_NULL_HANDLE; pl[k] = VK_NULL_HANDLE; dsl[k] = VK_NULL_HANDLE;
        }
    }
};
constexpr uint32_t Kernels::kN[2];

/* ---------------------------------------------------------------- one mesh's job */
struct Group { int band = 0, view = 0; Frame F; };

struct Work final : ladder_gpu::PixWork {
    /* packed inputs (owned: the slices run later, on the submit thread) */
    std::vector<float> pos, nrm, uv;
    std::vector<int32_t> idx;       /* arm 0 = HIGH, arm 1 + l = level l */
    std::vector<uint32_t> face;     /* per triangle, same arm order */
    int nLevels = 0;
    std::vector<int64_t> armIdx, armFace;   /* offsets (ints / triangles) */
    std::vector<int32_t> armTri;
    double pxMesh[ladder_hyb::kBands] = {};
    std::vector<Group> groups;      /* the non-atlasRef bands only */
    float sun[3][4] = {};
    /* plan state */
    VkDeviceSize upTotal = 0, upDone = 0;
    uint64_t sbCap = 0;
    size_t gi = 0; int li = 0;      /* cursor: next level tile of group gi */
    bool carry = false;             /* group gi's HIGH tile is resident at sample offset 0 */
    bool firstRaster = true, downloaded = false, downloadPending = false;
    /* results */
    int slots = 0;
    std::vector<uint32_t> cnt, hist;
    /* per-slice scratch */
    std::vector<RJob> jobs; std::vector<CTile> tiles; std::vector<int32_t> chunks;
    uint64_t rasterSlices = 0, bigCapBinds = 0;   /* [kBigCapTris] slices planned; slices the byte cap alone ended */
    mutable uint64_t persistReqB = 0;             /* [G6] the bytes persistentBuffers() last asked pix_buffer for (vs Screen::plannedB) */
    /* [F2] per (group, arm), arm 0 = HIGH: the big passes' bbox samples (bigSamples); the largest forced part; witnesses per job:
     * the largest per-slice big samples and units, and the slices whose big work alone (2 x big / 32768 units) exceeds
     * max(items, the forced part's F2 units): 0 by construction under F2, > 0 under the pre-F2 cost on big content (the NEG). */
    std::vector<uint64_t> bigS;
    uint64_t forcedBigMax = 0, bigSum = 0, bigHostUs = 0, bigEdgeUs = 0, bigProjUs = 0, bigLoopUs = 0;
    uint64_t sliceBigMax = 0, sliceUnitsMax = 0, overBudget = 0;
    uint64_t bigOf(size_t g, int arm) const { return bigS.empty() ? 0 : bigS[g * (size_t)(1 + nLevels) + (size_t)arm]; }

    std::unique_ptr<ladder_gpu::PixKernels> make_kernels() const override { return std::unique_ptr<ladder_gpu::PixKernels>(new Kernels()); }
    size_t staging_bytes() const override {
        const size_t desc = (size_t)kMaxTilesPerSlice * (sizeof(RJob) + sizeof(CTile)) + (size_t)(kSbCapSamples / kChunk + kMaxTilesPerSlice) * 8 + 4096;
        return std::max((size_t)std::min<VkDeviceSize>(upTotal, kUploadChunk), desc);
    }
    size_t readback_bytes() const override { return (size_t)slots * (kCnt + kHistSlot) * 4; }

    static uint64_t tileSamples(const Frame& F) { return (uint64_t)F.W * (uint64_t)F.H; }
    static uint32_t cost(uint64_t samples, uint64_t tris, uint64_t big) {   /* [F2] + 2 x big: the depth + id big passes */
        return 1u + (uint32_t)std::min<uint64_t>((samples + 2 * tris + 2 * big) / 32768u, 1u << 30);
    }

    void segment(int k, const void*& p, VkDeviceSize& n) const {
        switch (k) {
        case 0: p = pos.data(); n = pos.size() * 4; break;
        case 1: p = nrm.data(); n = nrm.size() * 4; break;
        case 2: p = uv.data(); n = uv.size() * 4; break;
        case 3: p = idx.data(); n = idx.size() * 4; break;
        default: p = face.data(); n = face.size() * 4; break;
        }
    }
    void persistentBuffers(ladder_gpu::PixSliceCtx& c, VkBuffer b[B_COUNT]) const {
        uint64_t req = 0;
        auto ask = [&](int k, VkDeviceSize n) { req += n; return ladder_gpu::pix_buffer(c, k, n); };
        for (int k = 0; k < 5; ++k) { const void* p; VkDeviceSize n; segment(k, p, n); b[k] = ask(k, std::max<VkDeviceSize>(n, 16)); }
        b[B_SMP] = ask(B_SMP, sbCap * 8);
        b[B_CNT] = ask(B_CNT, (VkDeviceSize)slots * kCnt * 4);
        b[B_HIST] = ask(B_HIST, (VkDeviceSize)slots * kHistSlot * 4);
        persistReqB = req;
    }

    uint32_t record(ladder_gpu::PixSliceCtx& c, ladder_gpu::PixKernels& kk, uint32_t items) override {
        if (downloaded || groups.empty()) return 0;
        Kernels& K = static_cast<Kernels&>(kk);
        VkCommandBuffer cb = ladder_gpu::pix_cb(c);
        VkBuffer B[B_COUNT] = {};
        /* ---- upload slices ---- */
        if (upDone < upTotal) {
            persistentBuffers(c, B);
            VkDeviceSize budget = kUploadChunk, base = 0;
            for (int k = 0; k < 5 && budget > 0; ++k) {
                const void* p; VkDeviceSize n; segment(k, p, n);
                if (upDone < base + n) {
                    const VkDeviceSize off = upDone - base, m = std::min(n - off, budget);
                    ladder_gpu::pix_upload(c, B[k], off, (const char*)p + off, m);
                    upDone += m; budget -= m;
                }
                base += n;
            }
            return 1;
        }
        /* ---- plan one raster slice ---- */
        jobs.clear(); tiles.clear(); chunks.clear();
        uint64_t sbUsed = carry ? tileSamples(groups[gi].F) : 0, triPrefix = 0, fillFrom = sbUsed;
        uint64_t units = 0;   /* [F2] 64-bit: a big term must never wrap a sum below items */
        bool anyLevel = false;
        const uint64_t capTris = g_bigCapTris.load(std::memory_order_relaxed);   /* kBigCapTris unless a test lowered it */
        const bool f2 = g_f2Mode.load(std::memory_order_relaxed) != 1;
        auto costOf = [&](uint64_t ts, size_t g, int arm) {   /* what the planner charges a tile */
            return (uint64_t)cost(ts, (uint64_t)std::max(0, armTri[(size_t)arm]), f2 ? bigOf(g, arm) : 0);
        };
        uint64_t sliceBig = 0, forcedU = 0;   /* [F2] witnesses: this slice's big samples; its forced part in F2 units */
        auto forced = [&](uint64_t ts, size_t g, int arm) { forcedU += cost(ts, (uint64_t)std::max(0, armTri[(size_t)arm]), bigOf(g, arm)); };
        auto addJob = [&](int arm, const Frame& F, uint64_t off) {
            const int32_t nt = armTri[(size_t)arm];
            if (nt <= 0) return;
            RJob j{};
            j.a[0] = (int32_t)triPrefix; j.a[1] = nt; j.a[2] = (int32_t)armIdx[(size_t)arm]; j.a[3] = (int32_t)off;
            j.b[0] = F.W; j.b[1] = F.H;
            for (int e = 0; e < 3; ++e) { j.r[e] = (float)F.r[e]; j.u[e] = (float)F.u[e]; j.f[e] = (float)F.f[e]; }
            j.r[3] = (float)F.ox; j.u[3] = (float)F.oy; j.f[3] = (float)F.ss;
            jobs.push_back(j); triPrefix += (uint64_t)nt;
        };
        uint64_t hOff = 0;
        while (gi < groups.size()) {
            const Group& G = groups[gi];
            const uint64_t ts = tileSamples(G.F);
            if (!carry) {
                /* a fresh group: mid-slice only if the whole rest of it fits; at offset 0 it may be split */
                uint64_t restS = ts, restT = (uint64_t)std::max(0, armTri[0]);
                uint64_t restU = costOf(ts, gi, 0);
                uint64_t restTris = restT;   /* [kBigCapTris] the whole rest of the group's triangles */
                for (int l = li; l < nLevels; ++l) {
                    restS += ts; restU += costOf(ts, gi, l + 1);
                    restTris += (uint64_t)std::max(0, armTri[(size_t)l + 1]);
                }
                if (sbUsed > 0) {
                    const bool other = units + restU > items || sbUsed + restS > sbCap || (int)tiles.size() + (nLevels - li) > kMaxTilesPerSlice;
                    if (other || triPrefix + restTris > capTris) { if (!other) ++bigCapBinds; break; }
                }
                if (sbUsed == 0) forced(ts, gi, 0);   /* the slice's first HIGH always goes in */
                hOff = sbUsed;
                addJob(0, G.F, hOff);
                sbUsed += ts; units += costOf(ts, gi, 0); sliceBig += bigOf(gi, 0);
                carry = hOff == 0;   /* only an offset-0 HIGH may carry into the next slice */
            } else {
                hOff = 0;
            }
            bool groupDone = true;
            while (li < nLevels) {
                const uint64_t lt = (uint64_t)std::max(0, armTri[(size_t)li + 1]);
                const uint64_t u = costOf(ts, gi, li + 1);
                if (anyLevel) {
                    const bool other = units + u > items || sbUsed + ts > sbCap || (int)tiles.size() >= kMaxTilesPerSlice;
                    if (other || triPrefix + lt > capTris) { if (!other) ++bigCapBinds; groupDone = false; break; }
                } else {
                    forced(ts, gi, li + 1);   /* the slice's first level tile always goes in */
                }
                sliceBig += bigOf(gi, li + 1);
                if (sbUsed + ts > sbCap) throw std::runtime_error("pix: sample buffer smaller than two tiles");
                const uint64_t oOff = sbUsed;
                addJob(li + 1, G.F, oOff);
                CTile t{};
                t.a[0] = (int32_t)oOff; t.a[1] = (int32_t)hOff; t.a[2] = G.F.W; t.a[3] = G.F.H;
                t.b[0] = G.band * nLevels + li; t.b[1] = (int32_t)armIdx[0]; t.b[2] = (int32_t)armIdx[(size_t)li + 1]; t.b[3] = G.F.SS;
                t.c[0] = (int32_t)armFace[0]; t.c[1] = (int32_t)armFace[(size_t)li + 1];
                for (int e = 0; e < 3; ++e) { t.r[e] = (float)G.F.r[e]; t.u[e] = (float)G.F.u[e]; }
                t.r[3] = (float)G.F.ox; t.u[3] = (float)G.F.oy; t.z[0] = (float)G.F.ss; t.z[1] = (float)(3.0 * G.F.sPx);
                const int ti = (int)tiles.size();
                tiles.push_back(t);
                for (uint64_t s0 = 0; s0 < ts; s0 += kChunk) { chunks.push_back(ti); chunks.push_back((int32_t)s0); }
                sbUsed += ts; units += u; anyLevel = true; ++li;
            }
            if (!groupDone) break;
            ++gi; li = 0; carry = false;
            if (units >= items) break;
        }
        if (tiles.empty()) throw std::runtime_error("pix: empty slice plan");
        ++rasterSlices;
        if (2 * sliceBig / 32768u > std::max<uint64_t>(items, forcedU)) ++overBudget;   /* [F2] witness */
        sliceBigMax = std::max(sliceBigMax, sliceBig); sliceUnitsMax = std::max(sliceUnitsMax, units);
        const bool last = gi >= groups.size();
        /* ---- buffers + descriptors ---- */
        persistentBuffers(c, B);
        const VkDeviceSize jb = std::max<VkDeviceSize>(jobs.size() * sizeof(RJob), 16), tb = tiles.size() * sizeof(CTile), chb = chunks.size() * 4;
        const VkDeviceSize bigCap = std::max<uint64_t>(triPrefix, 1);
        B[B_JOBS] = ladder_gpu::pix_buffer(c, B_JOBS, jb);
        B[B_BIG] = ladder_gpu::pix_buffer(c, B_BIG, (bigCap + 1) * 4);
        B[B_TILES] = ladder_gpu::pix_buffer(c, B_TILES, tb);
        B[B_CHUNKS] = ladder_gpu::pix_buffer(c, B_CHUNKS, chb);
        VkDescriptorSet set[2] = { ladder_gpu::pix_set(c, 0), ladder_gpu::pix_set(c, 1) };
        const int bind0[5] = { B_POS, B_IDX, B_JOBS, B_BIG, B_SMP };
        const int bind1[10] = { B_POS, B_NRM, B_UV, B_IDX, B_FACE, B_TILES, B_CHUNKS, B_SMP, B_CNT, B_HIST };
        VkDescriptorBufferInfo bi[15]; VkWriteDescriptorSet w[15];
        for (int i = 0; i < 15; ++i) {
            const int b = i < 5 ? bind0[i] : bind1[i - 5];
            bi[i] = VkDescriptorBufferInfo{ B[b], 0, VK_WHOLE_SIZE };
            w[i] = VkWriteDescriptorSet{ VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET };
            w[i].dstSet = set[i < 5 ? 0 : 1]; w[i].dstBinding = (uint32_t)(i < 5 ? i : i - 5); w[i].descriptorCount = 1;
            w[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; w[i].pBufferInfo = &bi[i];
        }
        vkUpdateDescriptorSets(K.dev, 15, w, 0, nullptr);
        /* ---- commands ---- */
        const VkPipelineStageFlags CS = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, TR = VK_PIPELINE_STAGE_TRANSFER_BIT;
        const VkAccessFlags SW = VK_ACCESS_SHADER_WRITE_BIT, SR = VK_ACCESS_SHADER_READ_BIT, TW = VK_ACCESS_TRANSFER_WRITE_BIT;
        ladder_gpu::pix_barrier(c, TR | CS, TW | SW, TR | CS, TW | SR | SW);   /* earlier slices' uploads / writes before anything here */
        ladder_gpu::pix_upload(c, B[B_JOBS], 0, jobs.data(), jobs.size() * sizeof(RJob));
        ladder_gpu::pix_upload(c, B[B_TILES], 0, tiles.data(), tb);
        ladder_gpu::pix_upload(c, B[B_CHUNKS], 0, chunks.data(), chb);
        vkCmdFillBuffer(cb, B[B_BIG], 0, 4, 0u);
        vkCmdFillBuffer(cb, B[B_SMP], fillFrom * 8, (sbUsed - fillFrom) * 8, 0xFFFFFFFFu);
        if (firstRaster) {
            vkCmdFillBuffer(cb, B[B_CNT], 0, VK_WHOLE_SIZE, 0u);
            vkCmdFillBuffer(cb, B[B_HIST], 0, VK_WHOLE_SIZE, 0u);
            firstRaster = false;
        }
        ladder_gpu::pix_barrier(c, TR, TW, CS, SR | SW);
        vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, K.pipe[0]);
        vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, K.pl[0], 0, 1, &set[0], 0, nullptr);
        const uint64_t nWg = (triPrefix + 255) / 256;
        const uint32_t gx = (uint32_t)std::min<uint64_t>(std::max<uint64_t>(nWg, 1), 65535u), gy = (uint32_t)((std::max<uint64_t>(nWg, 1) + gx - 1) / gx);
        for (int mode = 0; mode < 4; ++mode) {
            RasterPC pc{ { mode, (int32_t)jobs.size(), (int32_t)triPrefix, (int32_t)gx }, { (int32_t)bigCap, 0, 0, 0 } };
            vkCmdPushConstants(cb, K.pl[0], VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof pc, &pc);
            if (!jobs.empty()) {
                if (mode == 0 || mode == 2) vkCmdDispatch(cb, gx, gy, 1);
                else vkCmdDispatch(cb, kBigGroups, 1, 1);
            }
            ladder_gpu::pix_barrier(c, CS, SW, CS, SR | SW);
        }
        vkCmdBindPipeline(cb, VK_PIPELINE_BIND_POINT_COMPUTE, K.pipe[1]);
        vkCmdBindDescriptorSets(cb, VK_PIPELINE_BIND_POINT_COMPUTE, K.pl[1], 0, 1, &set[1], 0, nullptr);
        const uint64_t nCh = chunks.size() / 2;
        const uint32_t cx = (uint32_t)std::min<uint64_t>(nCh, 65535u), cy = (uint32_t)((nCh + cx - 1) / cx);
        CmpPC cp{}; cp.p[0] = (int32_t)nCh; cp.p[1] = (int32_t)cx;
        std::memcpy(cp.sun, sun, sizeof sun);
        vkCmdPushConstants(cb, K.pl[1], VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof cp, &cp);
        vkCmdDispatch(cb, cx, cy, 1);
        if (last) {
            const VkDeviceSize cntB = (VkDeviceSize)slots * kCnt * 4;
            ladder_gpu::pix_download(c, B[B_CNT], 0, 0, cntB);
            ladder_gpu::pix_download(c, B[B_HIST], 0, cntB, (VkDeviceSize)slots * kHistSlot * 4);
            downloadPending = true;
        }
        return (uint32_t)std::min<uint64_t>(std::max<uint64_t>(units, 1), 0xFFFFFFFFu);
    }
    bool collect(ladder_gpu::PixSliceCtx& c, ladder_gpu::PixKernels&) override {
        if (!downloadPending) return true;
        const char* rb = (const char*)ladder_gpu::pix_readback_map(c);
        if (!rb) return false;
        cnt.resize((size_t)slots * kCnt); hist.resize((size_t)slots * kHistSlot);
        std::memcpy(cnt.data(), rb, cnt.size() * 4);
        std::memcpy(hist.data(), rb + cnt.size() * 4, hist.size() * 4);
        downloadPending = false; downloaded = true;
        return true;
    }
};

/* qd histQ (qd.cpp L1284): the bucket's upper edge at quantile q; 0 when empty */
double histQ(const uint32_t* h, double binW, double q) {
    double tot = 0; for (int i = 0; i < kHistSlot; ++i) tot += h[i];
    if (!(tot > 0)) return 0.0;
    double c = 0;
    for (int i = 0; i < kHistSlot; ++i) { c += h[i]; if (c >= q * tot) return i * binW; }
    return kHistSlot * binW;
}

/* [F2] per (group, arm): the bbox samples the big passes will scan, the same rule as the raster's setupTri (bbox clamped to
 * [-1, W + 1] then floor / ceil and the tile, a bbox of more than kSmallBbox samples goes to the big list, back faces skipped),
 * counted on the host in double from the same frames. An FP32 bbox may differ by a sample at an edge: this is a COST, never a row.
 * A sliver (|area| < 1 % of its bbox) is counted whatever its sign, since its FP32 sign may differ (the safe side).
 * Cost (Envy bar B3, <= 1 % of the prepare): a projected bbox is at most the longest edge L wide and tall, and nS <= (w / ss + 3)
 * x (h / ss + 3), so a triangle with L <= 13 x ss_min (the finest band's sample) is small in EVERY (view, band): one
 * view-independent edge test per arm triangle rejects it. Only the rest (rare in real content) is projected per view, and a
 * per-band bound (w / ss + 3)(h / ss + 3) <= kSmallBbox skips the exact count there. */
void bigSamples(Work& W, bool naive = false) {   /* naive (big_census's check, Envy 14:5x): no edge test, no per-band bound */
    const auto t0 = std::chrono::steady_clock::now();
    const int A = 1 + W.nLevels;
    W.bigS.assign(W.groups.size() * (size_t)A, 0);
    double ssMin = 1e300;
    for (const Group& G : W.groups) ssMin = std::min(ssMin, G.F.ss);
    const double lim2 = (13.0 * ssMin) * (13.0 * ssMin);
    const float* P = W.pos.data();
    std::vector<int32_t> cand;   /* (arm, triangle) pairs that may be big somewhere */
    for (int a = 0; a < A; ++a) {
        const int32_t* t = W.idx.data() + W.armIdx[(size_t)a];
        const int32_t nt = W.armTri[(size_t)a];
        for (int32_t k = 0; k < nt; ++k) {
            const float* p0 = P + 3 * (size_t)t[3 * k]; const float* p1 = P + 3 * (size_t)t[3 * k + 1]; const float* p2 = P + 3 * (size_t)t[3 * k + 2];
            auto d2 = [](const float* x, const float* y) {
                const double dx = (double)x[0] - y[0], dy = (double)x[1] - y[1], dz = (double)x[2] - y[2];
                return dx * dx + dy * dy + dz * dz;
            };
            if (naive || !(std::max(d2(p0, p1), std::max(d2(p1, p2), d2(p2, p0))) <= lim2)) { cand.push_back(a); cand.push_back(k); }
        }
    }
    std::vector<size_t> gs;
    std::vector<double> PX, PY;   /* [B3'] each vertex projected ONCE per view (it is shared by ~6 triangles x the arms) */
    if (!cand.empty()) { PX.resize(W.pos.size() / 3); PY.resize(W.pos.size() / 3); }
    const auto tEdge = std::chrono::steady_clock::now();
    uint64_t projUs = 0;   /* [B3' phases, reported by big_census: edge test / projection / the candidate loop] */
    for (int v = 0; v < kViews && !cand.empty(); ++v) {
        gs.clear();
        for (size_t g = 0; g < W.groups.size(); ++g) if (W.groups[g].view == v) gs.push_back(g);
        if (gs.empty()) continue;
        const Frame& F0 = W.groups[gs[0]].F;   /* right / up depend on the view only */
        const auto tp0 = std::chrono::steady_clock::now();
        for (size_t i = 0; i < PX.size(); ++i) {   /* the same expression as per triangle before: bit-identical values */
            const double p[3] = { P[3 * i], P[3 * i + 1], P[3 * i + 2] };
            PX[i] = dot3(F0.r, p); PY[i] = dot3(F0.u, p);
        }
        projUs += (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - tp0).count();
        for (size_t c = 0; c < cand.size(); c += 2) {
            const int a = cand[c];
            const int32_t* t = W.idx.data() + W.armIdx[(size_t)a] + 3 * (size_t)cand[c + 1];
            const double X[3] = { PX[(size_t)t[0]], PX[(size_t)t[1]], PX[(size_t)t[2]] };
            const double Y[3] = { PY[(size_t)t[0]], PY[(size_t)t[1]], PY[(size_t)t[2]] };
            {
                const double xl = std::min(X[0], std::min(X[1], X[2])), xh = std::max(X[0], std::max(X[1], X[2]));
                const double yl = std::min(Y[0], std::min(Y[1], Y[2])), yh = std::max(Y[0], std::max(Y[1], Y[2]));
                const double area = (X[1] - X[0]) * (Y[2] - Y[0]) - (X[2] - X[0]) * (Y[1] - Y[0]);
                if (!(area > -0.01 * (xh - xl) * (yh - yl))) continue;   /* a back face (not a sliver), or non-finite */
                for (size_t g : gs) {
                    const Frame& F = W.groups[g].F;
                    const double s = 1.0 / F.ss;
                    if (!naive && ((xh - xl) * s + 3.0) * ((yh - yl) * s + 3.0) <= (double)kSmallBbox) continue;
                    const double mnx = std::min(std::max((xl - F.ox) * s, -1.0), F.W + 1.0), mxx = std::min(std::max((xh - F.ox) * s, -1.0), F.W + 1.0);
                    const double mny = std::min(std::max((yl - F.oy) * s, -1.0), F.H + 1.0), mxy = std::min(std::max((yh - F.oy) * s, -1.0), F.H + 1.0);
                    const int64_t x0 = std::max<int64_t>(0, (int64_t)std::floor(mnx)), x1 = std::min<int64_t>(F.W - 1, (int64_t)std::ceil(mxx));
                    const int64_t y0 = std::max<int64_t>(0, (int64_t)std::floor(mny)), y1 = std::min<int64_t>(F.H - 1, (int64_t)std::ceil(mxy));
                    if (x0 > x1 || y0 > y1) continue;
                    const uint64_t nS = (uint64_t)(x1 - x0 + 1) * (uint64_t)(y1 - y0 + 1);
                    if (nS > kSmallBbox) W.bigS[g * (size_t)A + (size_t)a] += nS;
                }
            }
        }
    }
    const auto tEnd = std::chrono::steady_clock::now();
    W.bigEdgeUs = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(tEdge - t0).count();
    W.bigProjUs = projUs;
    const uint64_t viewsUs = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(tEnd - tEdge).count();
    W.bigLoopUs = viewsUs > projUs ? viewsUs - projUs : 0;
    W.forcedBigMax = W.bigSum = 0;
    for (size_t g = 0; g < W.groups.size(); ++g) {   /* a group's forced part: its HIGH + its largest level tile */
        uint64_t lv = 0;
        for (int a = 1; a < A; ++a) lv = std::max(lv, W.bigOf(g, a));
        W.forcedBigMax = std::max(W.forcedBigMax, W.bigOf(g, 0) + lv);
        for (int a = 0; a < A; ++a) W.bigSum += W.bigOf(g, a);
    }
    W.bigHostUs = (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now() - t0).count();
    c_bigHostUs.fetch_add(W.bigHostUs, std::memory_order_relaxed);
    c_bigMeshes.fetch_add(1, std::memory_order_relaxed);
}

}  // namespace

struct Screen {
    std::shared_ptr<Work> w;
    ladder_gpu::PixTicket t;
    bool atlasRef[ladder_hyb::kBands] = {};
    double pxMesh[ladder_hyb::kBands] = {};
    int nLevels = 0;
    bool submitted = false;
    uint64_t plannedB = 0;   /* [L2] the persistent buffers persistentBuffers() asks for (planned_mb) */
};

void make_frame(const float* pos, uint32_t nVerts, double sPx, int v, Frame& F) {
    const double az = kViewAzEl[v][0] * kPi / 180.0, el = kViewAzEl[v][1] * kPi / 180.0;
    const double cdir[3] = { std::cos(el) * std::cos(az), std::cos(el) * std::sin(az), std::sin(el) };
    F.f[0] = -cdir[0]; F.f[1] = -cdir[1]; F.f[2] = -cdir[2];
    const double up[3] = { 0, 0, 1 };
    cross3(F.f, up, F.r); norm3(F.r);
    cross3(F.r, F.f, F.u); norm3(F.u);
    double xl = 1e300, xh = -1e300, yl = 1e300, yh = -1e300;
    for (uint32_t i = 0; i < nVerts; ++i) {
        const double p[3] = { pos[3 * (size_t)i], pos[3 * (size_t)i + 1], pos[3 * (size_t)i + 2] };
        const double x = dot3(F.r, p), y = dot3(F.u, p);
        xl = std::min(xl, x); xh = std::max(xh, x); yl = std::min(yl, y); yh = std::max(yh, y);
    }
    F.sPx = sPx;
    F.Wpx = std::min(1920, (int)std::ceil((xh - xl) / sPx) + 2);
    F.Hpx = std::min(1080, (int)std::ceil((yh - yl) / sPx) + 2);
    F.SS = std::max(1, std::min(8, (int)std::ceil(std::sqrt(16384.0 / std::max(1.0, (double)F.Wpx * F.Hpx)))));
    F.ss = sPx / F.SS; F.W = F.Wpx * F.SS; F.H = F.Hpx * F.SS;
    F.ox = 0.5 * (xl + xh) - 0.5 * F.Wpx * sPx; F.oy = 0.5 * (yl + yh) - 0.5 * F.Hpx * sPx;
}

void px_mesh_qd(double mx, double out[ladder_hyb::kBands]) {
    for (int b = 0; b < ladder_hyb::kBands; ++b) out[b] = ladder_hyb::kBandM[b] / (kPxPerM * mx);
}

/* start()'s packing without a service (the job's inputs, frames, slots, plannedB and [F2] the big counts); big_census packs the same */
static std::shared_ptr<Screen> pack(const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands]) {
    auto S = std::make_shared<Screen>();
    auto W = std::make_shared<Work>();
    S->nLevels = W->nLevels = std::min(g.nLevels, ladder_hyb::kGridLevels);
    W->pos.assign(g.pos, g.pos + 3 * (size_t)g.nVerts);
    W->nrm.assign(g.nrm, g.nrm + 3 * (size_t)g.nVerts);
    W->uv.assign(g.uv, g.uv + 2 * (size_t)g.nVerts);
    const int A = 1 + W->nLevels;
    W->armIdx.resize((size_t)A); W->armFace.resize((size_t)A); W->armTri.resize((size_t)A);
    for (int a = 0; a < A; ++a) {
        const int32_t* t = a == 0 ? g.srcTri : g.lvTri[a - 1];
        const uint16_t* f = a == 0 ? g.srcFace : g.lvFace[a - 1];
        const uint32_t nt = a == 0 ? g.nSrcTri : g.lvNTri[a - 1];
        W->armIdx[(size_t)a] = (int64_t)W->idx.size(); W->armFace[(size_t)a] = (int64_t)W->face.size(); W->armTri[(size_t)a] = (int32_t)nt;
        if (nt && !t) return nullptr;
        W->idx.insert(W->idx.end(), t, t + 3 * (size_t)nt);
        for (uint32_t i = 0; i < nt; ++i) W->face.push_back(f ? f[i] : 0u);
    }
    for (int32_t x : W->idx) if (x < 0 || (uint32_t)x >= g.nVerts) return nullptr;
    if (W->idx.size() > (size_t)INT32_MAX || W->face.size() > (size_t)INT32_MAX) return nullptr;
    /* frames; atlasRef bands are not rasterised */
    uint64_t maxTile = 1, totalSamples = 0;
    for (int b = 0; b < ladder_hyb::kBands; ++b) {
        S->pxMesh[b] = W->pxMesh[b] = pxMesh[b];
        if (!(pxMesh[b] > 0) || !std::isfinite(pxMesh[b])) return nullptr;
        Group G[kViews];
        for (int v = 0; v < kViews; ++v) {
            G[v].band = b; G[v].view = v;
            make_frame(g.pos, g.nVerts, pxMesh[b], v, G[v].F);
            if (G[v].F.W > kAtlasW || G[v].F.H > kAtlasH) S->atlasRef[b] = true;
        }
        if (S->atlasRef[b]) continue;
        for (int v = 0; v < kViews; ++v) {
            W->groups.push_back(G[v]);
            const uint64_t ts = (uint64_t)G[v].F.W * G[v].F.H;
            maxTile = std::max(maxTile, ts); totalSamples += ts * (uint64_t)(1 + W->nLevels);
        }
    }
    if (W->nLevels == 0) W->groups.clear();
    if (!W->groups.empty()) bigSamples(*W);   /* [F2] */
    W->sbCap = std::max<uint64_t>(std::min<uint64_t>(totalSamples, kSbCapSamples), 2 * maxTile);
    W->slots = ladder_hyb::kBands * std::max(W->nLevels, 1);
    for (int k = 0; k < 5; ++k) { const void* p; VkDeviceSize n; W->segment(k, p, n); W->upTotal += n; }
    const double sunAz = 30.0 * kPi / 180.0, els[3] = { 30.0, 60.0, 90.0 };
    for (int s = 0; s < 3; ++s) {
        const double el = els[s] * kPi / 180.0;
        W->sun[s][0] = (float)(std::cos(el) * std::cos(sunAz)); W->sun[s][1] = (float)(std::cos(el) * std::sin(sunAz)); W->sun[s][2] = (float)std::sin(el);
    }
    S->w = W;
    /* [L2] persistentBuffers()'s sizes, term by term (the point screen: 5 mesh segments floored at 16 B, B_SMP (key, id) pairs) */
    for (int k = 0; k < 5; ++k) { const void* p; VkDeviceSize n; W->segment(k, p, n); S->plannedB += std::max<VkDeviceSize>(n, 16); }
    S->plannedB += W->sbCap * 8 + (uint64_t)W->slots * kCnt * 4 + (uint64_t)W->slots * kHistSlot * 4;
    return S;
}

std::shared_ptr<Screen> start(ladder_gpu::Service* svc, const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands]) {
    if (!svc) return nullptr;
    std::shared_ptr<Screen> S = pack(g, pxMesh);
    if (!S) return nullptr;
    const Work& W = *S->w;
    if ((g_f2Mode.load(std::memory_order_relaxed) != 1 && W.forcedBigMax > kRouteBigSamples) ||   /* [F2] no slice can hold it */
        g_forceRoute.load(std::memory_order_relaxed)) {
        const uint64_t n = c_routedBig.fetch_add(1, std::memory_order_relaxed) + 1;
        if (n <= 64 || (n % 256) == 0) {
            std::fprintf(stdout, "[LADDER-PIXGPU] ROUTED-BIG n=%llu key=%016llx forcedBig=%llu bound=%llu bigSum=%llu hostUs=%llu"
                                 " (every band to the CPU walk)\n",
                         (unsigned long long)n, (unsigned long long)g.key, (unsigned long long)W.forcedBigMax,
                         (unsigned long long)kRouteBigSamples, (unsigned long long)W.bigSum, (unsigned long long)W.bigHostUs);
            std::fflush(stdout);
        }
        return nullptr;
    }
    if (!W.groups.empty()) { S->t = ladder_gpu::pix_async(svc, S->w); S->submitted = true; }
    return S;
}

void cancel(Screen& s) { if (s.submitted && s.t.out) s.t.out->cancel.store(true); }

double dev_need_mb(const Screen& s) { return s.submitted && s.t.out ? s.t.out->devNeedMB : 0.0; }
double planned_mb(const Screen& s) { return (double)s.plannedB / (1024.0 * 1024.0); }
uint64_t raster_slices(const Screen& s, uint64_t* bigCapBinds) {
    if (bigCapBinds) *bigCapBinds = s.w ? s.w->bigCapBinds : 0;
    return s.w ? s.w->rasterSlices : 0;
}
bool persistent_bytes(const Screen& s, uint64_t* planned, uint64_t* requested) {
    if (planned) *planned = s.plannedB;
    if (requested) *requested = s.submitted && s.w ? s.w->persistReqB : 0;
    return s.submitted && s.w;
}
void test_set_big_cap_tris(uint64_t tris) { g_bigCapTris.store(tris ? tris : kBigCapTris, std::memory_order_relaxed); }
void test_set_f2_mode(int mode) { g_f2Mode.store(mode, std::memory_order_relaxed); }
void test_set_force_route(bool on) { g_forceRoute.store(on, std::memory_order_relaxed); }
uint64_t route_bound() { return kRouteBigSamples; }
bool test_raw_counts(const Screen& s, RawCounts* o) {
    if (!o || !s.submitted || !s.w || !s.w->downloaded) return false;
    o->slots = s.w->slots; o->nLevels = s.w->nLevels; o->cntPerSlot = kCnt; o->histPerSlot = kHistSlot; o->histTop = kHist;
    o->cnt = s.w->cnt; o->hist = s.w->hist;
    return true;
}
bool slice_stats(const Screen& s, SliceStats* o) {
    if (!o) return false;
    *o = SliceStats{};
    if (!s.w) return false;
    const Work& W = *s.w;
    o->slices = W.rasterSlices; o->overBudget = W.overBudget; o->sliceBigMax = W.sliceBigMax; o->sliceUnitsMax = W.sliceUnitsMax;
    o->forcedBigMax = W.forcedBigMax; o->bigSum = W.bigSum; o->hostUs = W.bigHostUs;
    o->sliceMsMax = s.submitted && s.t.out ? s.t.out->sliceMsMax : 0.0;
    return s.submitted;
}
bool big_census(const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands], BigCensus* o) {
    if (!o) return false;
    *o = BigCensus{};
    const std::shared_ptr<Screen> S = pack(g, pxMesh);
    if (!S) return false;
    const Work& W = *S->w;
    o->groups = W.groups.size(); o->tiles = W.groups.size() * (size_t)(1 + W.nLevels);
    o->forcedBigMax = W.forcedBigMax; o->bigSum = W.bigSum; o->hostUs = W.bigHostUs;
    for (uint64_t b : W.bigS) o->tileBigMax = std::max(o->tileBigMax, b);
    o->bound = kRouteBigSamples; o->routed = W.forcedBigMax > kRouteBigSamples;
    o->edgeUs = W.bigEdgeUs; o->projUs = W.bigProjUs; o->loopUs = W.bigLoopUs;   /* the fast count's phases */
    if (!W.groups.empty()) {   /* [Envy 14:5x] the fast count == the naive per-view count, cell by cell (shown, not asserted) */
        const std::vector<uint64_t> fast = W.bigS;
        const uint64_t fastForced = W.forcedBigMax, fastUs = W.bigHostUs;
        bigSamples(*S->w, true);
        o->naiveUs = S->w->bigHostUs;
        for (size_t i = 0; i < fast.size(); ++i) if (fast[i] != S->w->bigS[i]) ++o->naiveMismatch;
        if (S->w->forcedBigMax != fastForced) ++o->naiveMismatch;
        o->hostUs = fastUs;
    }
    return true;
}
uint64_t routed_big(double* hostMs, uint64_t* meshes) {
    if (hostMs) *hostMs = (double)c_bigHostUs.load(std::memory_order_relaxed) / 1000.0;
    if (meshes) *meshes = c_bigMeshes.load(std::memory_order_relaxed);
    return c_routedBig.load(std::memory_order_relaxed);
}

bool finish(Screen& s, ladder_hyb::MeshRows& m, std::string* why, double* msGpu) {
    bool ok = true;
    if (s.submitted) {
        s.t.done.wait();
        ok = s.t.out && s.t.out->ok && s.w->downloaded;
        if (!ok && why) *why = s.t.out ? (s.t.out->why.empty() ? std::string("pix: no download") : s.t.out->why) : std::string("pix: no ticket");
        if (msGpu) *msGpu = s.t.out ? s.t.out->msGpu : 0.0;
    } else if (msGpu) *msGpu = 0.0;
    for (int b = 0; b < ladder_hyb::kBands; ++b) m.pxMesh[b] = s.pxMesh[b];
    if (!ok) { m.screen = 0; return false; }
    const Work& W = *s.w;
    for (int b = 0; b < ladder_hyb::kBands; ++b)
        for (int l = 0; l < s.nLevels; ++l) {
            ladder_hyb::Row& r = m.row[b][l];
            r.g = ladder_hyb::Pix{};
            if (s.atlasRef[b]) { r.atlasRef = 1; r.have |= ladder_hyb::HAVE_G; continue; }
            const int slot = b * W.nLevels + l;
            const uint32_t* c = &W.cnt[(size_t)slot * kCnt];
            const double gH = std::max(1.0, (double)c[0]);
            r.g.covH = c[0]; r.g.covO = c[1]; r.g.xorPct = 100.0 * c[2] / gH;
            for (int k = 0; k < 3; ++k) r.g.b5[k] = 100.0 * c[4 + k] / gH;
            r.g.slideP99 = histQ(&W.hist[(size_t)slot * kHistSlot], 0.025, 0.99);
            r.atlasRef = 0; r.have |= ladder_hyb::HAVE_G;
        }
    m.screen = 1;
    return true;
}

}  // namespace ladder_pixgpu
