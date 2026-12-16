// s2g_shadow.cpp — [S2G-SHADOW] GPU eval+solve SHADOW PROTOTYPE (morphism P2 / S2g-ES).
//
// _DEFORMATION_MORPHISM_DESIGN_2026-07-06.md §3 (S2g-ES) + §4 (oracle factorization).
// Re-lands the S1e fused C++ anim eval+solve unit as a compute dispatch (anim_unit.comp)
// and runs it in SHADOW for a bounded set of fed avatars, comparing the GPU worldMats
// against the C++ unit's output the SAME frame:
//   * LAYER-1 selection (discrete) = EXACT by construction — the GPU consumes the
//     per-joint winner table the C++ eval (anim_solve.cpp) produced; a checksum
//     asserts the CPU->GPU transfer.
//   * LAYER-2 continuous math (curve-sample/nlerp/hierarchy solve) = norm-banded:
//     per-matrix Frobenius relative error vs a ~1e-5 band (env OPENGIRL_S2G_EPS).
//
// DEFAULT-OFF (OPENGIRL_S2G_SHADOW=1). All GPU resources are lazily created on the
// first armed run and live for the process (a diagnostic; teardown is at exit). The
// dispatch is a one-shot submit+wait PER shadowed avatar (like P0Probe) — a real
// per-frame STALL, acceptable only because it is flag-gated diagnostic scaffolding
// (a production S2g-ES would run on the graphics-queue timeline, no wait). Bounds:
// <=4 avatars/frame, round-robin so all fed avatars get covered over time.
//
// Follows the p0_probe.cpp compute-pipeline + timestamp pattern, INCLUDING the
// fail-soft .spv existence pre-check (loadShaderFile abort()s on a missing file; a
// diagnostic must skip softly — the supervisor hand-copies .spv to the runtime
// shaders dirs and a DLL-only fan-out can lag it).

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "s2g_shadow.h"
#include "vk_context.h"
#include "renderer_api.h"   // Renderer_SkeletonEcho (S0 store echo)

#include <cstdio>
#include <cstdlib>
#include <cstdint>
#include <cstring>
#include <cmath>
#include <vector>
#include <chrono>
#include <fstream>
#include <unordered_map>

namespace {

constexpr uint32_t kBones      = 159u;
constexpr uint32_t kDistFloats = kBones * 3u * 2u;                 // 954
constexpr uint32_t kBlobBytes  = 8u * 1024u * 1024u;              // 8 MB device blob buffer
constexpr uint32_t kBudget     = 4u;                              // <=4 avatars/frame
constexpr uint32_t kWindow     = 240u;                            // print cadence
constexpr uint32_t kLocalSizeX = 64u;                             // must match anim_unit.comp

// GPU-side selection entry (std430, 32 bytes) — MUST match struct GpuSel in the shader.
struct GpuSelC {
    int32_t  feedIdx;
    uint32_t rotWordOff;
    int32_t  numRot;
    uint32_t posWordOff;
    int32_t  numPos;
    uint32_t hasPos;
    float    t;
    uint32_t _pad;
};

// GPU-side override entry (std430, 16 bytes) — MUST match struct Ovr in the shader.
struct OvrC { uint32_t has; float px, py, pz; };

// 128-bit anim/avatar key (same shape anim_solve.cpp uses).
struct Key { uint64_t hi, lo; };
struct KeyHash {
    size_t operator()(const Key& k) const {
        uint64_t h = k.hi * 1099511628211ull;
        h ^= (k.lo + 0x9e3779b97f4a7c15ull + (h << 6) + (h >> 2));
        return static_cast<size_t>(h);
    }
};
struct KeyEq {
    bool operator()(const Key& a, const Key& b) const { return a.hi == b.hi && a.lo == b.lo; }
};

// ---- module state ------------------------------------------------------------
VulkanContext* g_ctx        = nullptr;
int            g_armed      = -1;      // -1 unknown, 0 off, 1 on (cached env read)
float          g_eps        = 1.0e-5f;
bool           g_inited     = false;   // GPU pipeline/buffers built
bool           g_initFailed = false;   // build failed -> stay disarmed

// Vulkan resources (persistent).
VkShaderModule        g_shader   = VK_NULL_HANDLE;
VkDescriptorSetLayout g_dsl      = VK_NULL_HANDLE;
VkPipelineLayout      g_pl       = VK_NULL_HANDLE;
VkPipeline            g_pipe     = VK_NULL_HANDLE;
VkDescriptorPool      g_pool     = VK_NULL_HANDLE;
VkDescriptorSet       g_ds       = VK_NULL_HANDLE;
VkQueryPool           g_qpool    = VK_NULL_HANDLE;
bool                  g_haveTs   = false;

struct Buf { VkBuffer buf = VK_NULL_HANDLE; VkDeviceMemory mem = VK_NULL_HANDLE; void* map = nullptr; };
Buf g_skelBuf, g_blobBuf, g_selBuf, g_distBuf, g_ovrBuf, g_outBuf, g_metaBuf;

// Skeleton (uploaded once) + push-constant meta.
bool     g_skelUploaded = false;
uint32_t g_cvBaseStart  = 133u;
uint32_t g_numCv        = 26u;

// GPU blob residency (upload-once LRU by a simple bump allocator; reset on overflow).
std::unordered_map<Key, uint32_t, KeyHash, KeyEq> g_gpuBlobOff;   // key -> byte offset
uint32_t g_blobBump = 0u;

// Round-robin + per-frame budget.
uint32_t g_rrStart      = 0u;
uint32_t g_frameFedIdx  = 0u;   // per-frame fed-avatar index (reset each frame)
uint32_t g_frameMaxK    = 0u;   // max index seen this frame
uint32_t g_frameShadow  = 0u;   // shadowed this frame (<= kBudget)

// 240-frame window accumulators.
uint32_t g_winFrames  = 0u;
uint32_t g_accAvatars = 0u;
uint64_t g_accMats    = 0u;
uint64_t g_accWithin  = 0u;
double   g_accMaxErr  = 0.0;
uint32_t g_accSelMism = 0u;
double   g_accDispMs  = 0.0;
uint32_t g_accDispN   = 0u;

inline uint32_t alignUp16(uint32_t v) { return (v + 15u) & ~15u; }

// FNV-1a over the discrete selection fields — MUST match the shader's checksum fold.
uint32_t selChecksumCPU(const GpuSelC* sel) {
    uint32_t h = 2166136261u;
    for (uint32_t j = 0; j < kBones; ++j) {
        uint32_t tb; std::memcpy(&tb, &sel[j].t, 4);
        h = (h ^ (uint32_t)sel[j].feedIdx) * 16777619u;
        h = (h ^ sel[j].rotWordOff)        * 16777619u;
        h = (h ^ (uint32_t)sel[j].numRot)  * 16777619u;
        h = (h ^ sel[j].posWordOff)        * 16777619u;
        h = (h ^ (uint32_t)sel[j].numPos)  * 16777619u;
        h = (h ^ sel[j].hasPos)            * 16777619u;
        h = (h ^ tb)                       * 16777619u;
    }
    return h;
}

bool makeBuf(VkDeviceSize bytes, VkMemoryPropertyFlags props, Buf& b, bool mapIt) {
    g_ctx->createVkBuffer(bytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, props, b.buf, b.mem);
    if (b.buf == VK_NULL_HANDLE) return false;
    if (mapIt) {
        if (vkMapMemory(g_ctx->device, b.mem, 0, bytes, 0, &b.map) != VK_SUCCESS) return false;
    }
    return true;
}

bool lazyInit() {
    if (g_initFailed) return false;

    // Fail-soft .spv existence pre-check (p0_probe.cpp:67 lesson: loadShaderFile
    // abort()s on a missing REQUIRED shader; a diagnostic must skip softly).
    {
        std::ifstream f("shaders/anim_unit.comp.spv", std::ios::binary);
        if (!f.good()) {
            fprintf(stderr, "[S2G-SHADOW] shaders/anim_unit.comp.spv not deployed — shadow disabled\n");
            g_initFailed = true; return false;
        }
    }
    auto code = g_ctx->loadShaderFile("shaders/anim_unit.comp.spv");
    if (code.empty()) {
        fprintf(stderr, "[S2G-SHADOW] shaders/anim_unit.comp.spv not found — shadow disabled\n");
        g_initFailed = true; return false;
    }
    g_shader = g_ctx->createShaderModule(code);

    // Descriptor set layout: 7 storage buffers (bindings 0..6).
    VkDescriptorSetLayoutBinding bindings[7] = {};
    for (uint32_t i = 0; i < 7; ++i) {
        bindings[i].binding         = i;
        bindings[i].descriptorType  = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[i].descriptorCount = 1;
        bindings[i].stageFlags      = VK_SHADER_STAGE_COMPUTE_BIT;
    }
    VkDescriptorSetLayoutCreateInfo dslCI = {};
    dslCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslCI.bindingCount = 7; dslCI.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(g_ctx->device, &dslCI, nullptr, &g_dsl));

    VkPushConstantRange pcr = {};
    pcr.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    pcr.offset = 0; pcr.size = 2u * sizeof(uint32_t);
    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plCI.setLayoutCount = 1; plCI.pSetLayouts = &g_dsl;
    plCI.pushConstantRangeCount = 1; plCI.pPushConstantRanges = &pcr;
    VK_CHECK(vkCreatePipelineLayout(g_ctx->device, &plCI, nullptr, &g_pl));

    VkComputePipelineCreateInfo pipeCI = {};
    pipeCI.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    pipeCI.stage.sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    pipeCI.stage.stage  = VK_SHADER_STAGE_COMPUTE_BIT;
    pipeCI.stage.module = g_shader;
    pipeCI.stage.pName  = "main";
    pipeCI.layout       = g_pl;
    VK_CHECK(vkCreateComputePipelines(g_ctx->device, VK_NULL_HANDLE, 1, &pipeCI, nullptr, &g_pipe));

    // Buffers (all host-visible coherent for simple memcpy upload + readback — a
    // prototype convenience; a production path would stage device-local).
    const VkMemoryPropertyFlags hv =
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
    // +128 floats = the Fix R collision-volume rest-rotation quaternion table
    // (32 slots x w,x,y,z), appended after cvScale. Matches SkeletonBuf in
    // shaders/anim_unit.comp + anim_unit_batch.comp and s2g_prod.cpp kSkelBytes.
    const VkDeviceSize skelBytes = (VkDeviceSize)(256 + 768 + 96 + 128) * sizeof(float); // 4992
    bool ok = true;
    ok &= makeBuf(skelBytes,                              hv, g_skelBuf, true);
    ok &= makeBuf(kBlobBytes,                             hv, g_blobBuf, true);
    ok &= makeBuf((VkDeviceSize)kBones * sizeof(GpuSelC), hv, g_selBuf,  true);
    ok &= makeBuf((VkDeviceSize)kDistFloats * sizeof(float), hv, g_distBuf, true);
    ok &= makeBuf((VkDeviceSize)kBones * sizeof(OvrC),    hv, g_ovrBuf,  true);
    ok &= makeBuf((VkDeviceSize)kBones * 16u * sizeof(float), hv, g_outBuf, true);
    ok &= makeBuf((VkDeviceSize)4u * sizeof(uint32_t),    hv, g_metaBuf, true);
    if (!ok) {
        fprintf(stderr, "[S2G-SHADOW] buffer allocation failed — shadow disabled\n");
        g_initFailed = true; return false;
    }

    // Descriptor pool + set (all bindings point at the persistent buffers; updated once).
    VkDescriptorPoolSize psz = {}; psz.type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; psz.descriptorCount = 7;
    VkDescriptorPoolCreateInfo dpCI = {};
    dpCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpCI.maxSets = 1; dpCI.poolSizeCount = 1; dpCI.pPoolSizes = &psz;
    VK_CHECK(vkCreateDescriptorPool(g_ctx->device, &dpCI, nullptr, &g_pool));

    VkDescriptorSetAllocateInfo dsAI = {};
    dsAI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    dsAI.descriptorPool = g_pool; dsAI.descriptorSetCount = 1; dsAI.pSetLayouts = &g_dsl;
    VK_CHECK(vkAllocateDescriptorSets(g_ctx->device, &dsAI, &g_ds));

    VkBuffer bufs[7]     = { g_skelBuf.buf, g_blobBuf.buf, g_selBuf.buf, g_distBuf.buf, g_ovrBuf.buf, g_outBuf.buf, g_metaBuf.buf };
    VkDeviceSize sizes[7]= { skelBytes, kBlobBytes, (VkDeviceSize)kBones*sizeof(GpuSelC), (VkDeviceSize)kDistFloats*sizeof(float), (VkDeviceSize)kBones*sizeof(OvrC), (VkDeviceSize)kBones*16u*sizeof(float), (VkDeviceSize)4u*sizeof(uint32_t) };
    VkDescriptorBufferInfo bi[7] = {};
    VkWriteDescriptorSet   wr[7] = {};
    for (uint32_t i = 0; i < 7; ++i) {
        bi[i] = { bufs[i], 0, sizes[i] };
        wr[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        wr[i].dstSet = g_ds; wr[i].dstBinding = i; wr[i].descriptorCount = 1;
        wr[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER; wr[i].pBufferInfo = &bi[i];
    }
    vkUpdateDescriptorSets(g_ctx->device, 7, wr, 0, nullptr);

    g_haveTs = g_ctx->timestampsSupported && g_ctx->timestampPeriod > 0.0f;
    if (g_haveTs) {
        VkQueryPoolCreateInfo qpCI = {};
        qpCI.sType = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
        qpCI.queryType = VK_QUERY_TYPE_TIMESTAMP; qpCI.queryCount = 2;
        VK_CHECK(vkCreateQueryPool(g_ctx->device, &qpCI, nullptr, &g_qpool));
    }
    return true;
}

// Upload the S0 skeleton once (Renderer_SkeletonEcho). Returns false if not registered.
bool ensureSkeleton() {
    if (g_skelUploaded) return true;
    static int32_t parent[256];
    static float   restPos[256 * 3];
    static float   cvScale[32 * 3];
    uint32_t meta[3] = {};
    std::memset(parent, 0, sizeof(parent));
    std::memset(restPos, 0, sizeof(restPos));
    std::memset(cvScale, 0, sizeof(cvScale));
    Renderer_SkeletonEcho(parent, restPos, cvScale, meta);
    if (meta[1] == 0u) return false;   // numBones==0 => not registered yet
    g_cvBaseStart = meta[0]; g_numCv = meta[2];

    // Pack: int parent[256] | float restPos[768] | float cvScale[96]
    //     | float cvRestRot[128]  (4-byte units; the last block is Fix R, 2026-09-15).
    uint8_t* dst = static_cast<uint8_t*>(g_skelBuf.map);
    std::memcpy(dst, parent, sizeof(parent));                                    // 1024 B
    std::memcpy(dst + sizeof(parent), restPos, sizeof(restPos));                 // 3072 B
    std::memcpy(dst + sizeof(parent) + sizeof(restPos), cvScale, sizeof(cvScale)); // 384 B
    std::memcpy(dst + sizeof(parent) + sizeof(restPos) + sizeof(cvScale),
                Renderer_CvRestRotTable(), 32u * 4u * sizeof(float));            // 512 B
    g_skelUploaded = true;
    return true;
}

// Ensure every anim referenced by the selection table is GPU-resident; reset the
// bump allocator (coarse LRU) if this avatar's new blobs would overflow the 8 MB
// buffer. Small per avatar (feedCount distinct anims); reset is astronomically rare.
void ensureBlobs(const S2GJointSel* sel) {
    // Collect this avatar's distinct NEW anims (not yet resident) + their aligned byte
    // total, so we can decide up-front whether they fit before assigning any offsets.
    Key needKeys[kBones]; uint32_t needN = 0;
    uint32_t newBytes = 0;
    for (uint32_t j = 0; j < kBones; ++j) {
        if (sel[j].feedIdx < 0) continue;
        Key k{ sel[j].animHi, sel[j].animLo };
        if (g_gpuBlobOff.count(k)) continue;
        bool dup = false;
        for (uint32_t q = 0; q < needN; ++q) if (needKeys[q].hi == k.hi && needKeys[q].lo == k.lo) { dup = true; break; }
        if (dup) continue;
        uint32_t len = 0;
        if (!S2G_FetchAnimBlob(k.hi, k.lo, nullptr, &len) || len == 0) continue;
        needKeys[needN++] = k;
        newBytes += alignUp16(len);
    }

    // Overflow -> reset residency (coarse LRU). Every referenced anim is now missing;
    // re-collect (skip the residency-count test since the map is cleared).
    if (g_blobBump + newBytes > kBlobBytes) {
        g_gpuBlobOff.clear();
        g_blobBump = 0;
        needN = 0;
        for (uint32_t j = 0; j < kBones; ++j) {
            if (sel[j].feedIdx < 0) continue;
            Key k{ sel[j].animHi, sel[j].animLo };
            bool dup = false;
            for (uint32_t q = 0; q < needN; ++q) if (needKeys[q].hi == k.hi && needKeys[q].lo == k.lo) { dup = true; break; }
            if (dup) continue;
            uint32_t len = 0;
            if (!S2G_FetchAnimBlob(k.hi, k.lo, nullptr, &len) || len == 0) continue;
            needKeys[needN++] = k;
        }
    }

    // Upload the missing anims (bump-allocate, 16-byte aligned).
    uint8_t* blobDst = static_cast<uint8_t*>(g_blobBuf.map);
    for (uint32_t q = 0; q < needN; ++q) {
        const Key k = needKeys[q];
        if (g_gpuBlobOff.count(k)) continue;
        const uint8_t* p = nullptr; uint32_t len = 0;
        if (!S2G_FetchAnimBlob(k.hi, k.lo, &p, &len) || len == 0 || !p) continue;
        if (g_blobBump + alignUp16(len) > kBlobBytes) continue;   // still no room (giant blob) -> skip
        std::memcpy(blobDst + g_blobBump, p, len);
        g_gpuBlobOff[k] = g_blobBump;
        g_blobBump += alignUp16(len);
    }
}

} // namespace

// ============================================================================

void S2G_Shadow_Init(VulkanContext* ctx) { g_ctx = ctx; }

bool S2G_Shadow_Armed() {
    if (g_armed < 0) {
        const char* e = og_getenv("OPENGIRL_S2G_SHADOW");
        g_armed = (e && e[0] == '1') ? 1 : 0;
        if (g_armed) {
            const char* ee = og_getenv("OPENGIRL_S2G_EPS");
            if (ee && ee[0]) { double v = std::atof(ee); if (v > 0.0) g_eps = (float)v; }
            fprintf(stdout, "[S2G-SHADOW] ARMED (OPENGIRL_S2G_SHADOW=1) eps=%.2e budget=%u/frame "
                            "(submit+wait per avatar — diagnostic STALL)\n", (double)g_eps, kBudget);
            fflush(stdout);
        }
    }
    return g_armed == 1;
}

void S2G_Shadow_MaybeRun(uint64_t avatarHi, uint64_t avatarLo,
                         const S2GJointSel* sel,
                         const float* refWorldMats,
                         const float* distortions, uint32_t distFloatCount,
                         const int32_t* ovIdx, const float* ovPos, uint32_t ovCount) {
    (void)avatarHi; (void)avatarLo;
    if (!S2G_Shadow_Armed()) return;
    if (!g_ctx || g_ctx->device == VK_NULL_HANDLE || g_initFailed) return;
    if (!sel || !refWorldMats) return;

    // Round-robin selection (advance the window each frame in FrameBoundary). Count
    // EVERY fed avatar; shadow only those in [rrStart, rrStart+budget) this frame.
    const uint32_t k = g_frameFedIdx++;
    if (k > g_frameMaxK) g_frameMaxK = k;
    if (k < g_rrStart || k >= g_rrStart + kBudget) return;
    if (g_frameShadow >= kBudget) return;

    if (!g_inited) { if (!lazyInit()) return; g_inited = true; }
    if (!ensureSkeleton()) return;      // S0 not registered yet

    ensureBlobs(sel);

    // --- build the per-joint GPU selection table (absolute word offsets) ---
    GpuSelC* gs = static_cast<GpuSelC*>(g_selBuf.map);
    for (uint32_t j = 0; j < kBones; ++j) {
        GpuSelC& e = gs[j];
        e._pad = 0u;
        if (sel[j].feedIdx < 0) {
            e.feedIdx = -1; e.rotWordOff = 0; e.numRot = 0; e.posWordOff = 0;
            e.numPos = 0; e.hasPos = 0; e.t = 0.0f;
            continue;
        }
        Key key{ sel[j].animHi, sel[j].animLo };
        auto it = g_gpuBlobOff.find(key);
        if (it == g_gpuBlobOff.end()) {
            // Blob not resident (fetch failed / giant) -> treat as default pose so the
            // GPU produces rest (the C++ solve already ran; a mismatch would be flagged,
            // but a missing blob is a residency gap, not a math error — default is safe).
            e.feedIdx = -1; e.rotWordOff = 0; e.numRot = 0; e.posWordOff = 0;
            e.numPos = 0; e.hasPos = 0; e.t = 0.0f;
            continue;
        }
        const uint32_t baseByte = it->second;
        e.feedIdx    = sel[j].feedIdx;
        e.rotWordOff = (baseByte + sel[j].rotByteOff) / 4u;
        e.numRot     = sel[j].numRot;
        e.posWordOff = (baseByte + sel[j].posByteOff) / 4u;
        e.numPos     = sel[j].numPos;
        e.hasPos     = sel[j].hasPos;
        e.t          = sel[j].t;
    }

    // --- distortions (954 floats; zero-fill any shortfall) ---
    float* dd = static_cast<float*>(g_distBuf.map);
    const uint32_t dn = distFloatCount < kDistFloats ? distFloatCount : kDistFloats;
    if (distortions && dn > 0) std::memcpy(dd, distortions, dn * sizeof(float));
    for (uint32_t i = dn; i < kDistFloats; ++i) dd[i] = 0.0f;

    // --- overrides (dense per joint) ---
    OvrC* ov = static_cast<OvrC*>(g_ovrBuf.map);
    for (uint32_t j = 0; j < kBones; ++j) { ov[j].has = 0u; ov[j].px = ov[j].py = ov[j].pz = 0.0f; }
    for (uint32_t c = 0; c < ovCount; ++c) {
        const int32_t idx = ovIdx ? ovIdx[c] : -1;
        if (idx < 0 || idx >= (int32_t)kBones) continue;
        ov[idx].has = 1u;
        if (ovPos) { ov[idx].px = ovPos[c*3+0]; ov[idx].py = ovPos[c*3+1]; ov[idx].pz = ovPos[c*3+2]; }
    }

    // Clear meta (checksum out).
    static_cast<uint32_t*>(g_metaBuf.map)[0] = 0u;

    // --- dispatch (one-shot submit+wait — the documented prototype STALL) ---
    const uint32_t groupCount = (kBones + kLocalSizeX - 1u) / kLocalSizeX;   // 3
    const uint32_t pc[2] = { g_cvBaseStart, g_numCv };

    auto t0 = std::chrono::high_resolution_clock::now();
    VkCommandBuffer cmd = g_ctx->beginSingleTimeCommands();
    if (g_haveTs) {
        vkCmdResetQueryPool(cmd, g_qpool, 0, 2);
        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, g_qpool, 0);
    }
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, g_pipe);
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, g_pl, 0, 1, &g_ds, 0, nullptr);
    vkCmdPushConstants(cmd, g_pl, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof(pc), pc);
    vkCmdDispatch(cmd, groupCount, 1, 1);
    if (g_haveTs) vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, g_qpool, 1);
    g_ctx->endSingleTimeCommands(cmd);    // submit + wait-idle (STALL)
    auto t1 = std::chrono::high_resolution_clock::now();

    if (g_ctx->deviceLostSeen.load(std::memory_order_acquire)) {
        fprintf(stderr, "[S2G-SHADOW] device lost during dispatch — disabling shadow\n");
        g_initFailed = true; return;
    }

    double dispMs = std::chrono::duration<double, std::milli>(t1 - t0).count();  // submit+wait wall (fallback)
    if (g_haveTs) {
        uint64_t ts[2] = {};
        VkResult qr = vkGetQueryPoolResults(g_ctx->device, g_qpool, 0, 2, sizeof(ts), ts,
                                            sizeof(uint64_t), VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT);
        if (qr == VK_SUCCESS && ts[1] > ts[0])
            dispMs = ((double)(ts[1] - ts[0]) * (double)g_ctx->timestampPeriod) / 1.0e6;
    }

    // --- checksum (Layer-1 transfer assertion) ---
    const uint32_t gpuCk = static_cast<uint32_t*>(g_metaBuf.map)[0];
    const uint32_t cpuCk = selChecksumCPU(gs);
    const bool selMism = (gpuCk != cpuCk);

    // --- compare worldMats: per-matrix Frobenius relative error vs the C++ reference ---
    const float* gpuOut = static_cast<const float*>(g_outBuf.map);
    uint32_t within = 0;
    double avatarMaxErr = 0.0;
    for (uint32_t j = 0; j < kBones; ++j) {
        const float* G = gpuOut + (size_t)j * 16;
        const float* C = refWorldMats + (size_t)j * 16;
        double diffSq = 0.0, refSq = 0.0;
        for (uint32_t e = 0; e < 16; ++e) {
            const double d = (double)G[e] - (double)C[e];
            diffSq += d * d;
            refSq  += (double)C[e] * (double)C[e];
        }
        const double relErr = std::sqrt(diffSq) / (std::sqrt(refSq) + 1.0e-8);
        if (relErr <= (double)g_eps) within++;
        if (relErr > avatarMaxErr) avatarMaxErr = relErr;
    }

    // --- accumulate ---
    g_accAvatars++;
    g_accMats   += kBones;
    g_accWithin += within;
    if (avatarMaxErr > g_accMaxErr) g_accMaxErr = avatarMaxErr;
    if (selMism) g_accSelMism++;
    g_accDispMs += dispMs;
    g_accDispN++;
    g_frameShadow++;
}

void S2G_Shadow_FrameBoundary() {
    if (!S2G_Shadow_Armed()) return;

    // Advance the round-robin window (covers all fed avatars over successive frames).
    if (g_rrStart > g_frameMaxK) g_rrStart = 0u; else g_rrStart += kBudget;
    g_frameFedIdx = 0u; g_frameMaxK = 0u; g_frameShadow = 0u;

    if (++g_winFrames >= kWindow) {
        if (g_accAvatars > 0) {
            const double pct = g_accMats > 0 ? (100.0 * (double)g_accWithin / (double)g_accMats) : 0.0;
            const double avgMs = g_accDispN > 0 ? (g_accDispMs / (double)g_accDispN) : 0.0;
            fprintf(stdout,
                "[S2G-SHADOW] window=%uf avatarsCompared=%u matsCompared=%llu "
                "withinBand=%llu (%.3f%%) maxNormErr=%.3e selChecksumMism=%u "
                "gpuDispatchMs(avg)=%.4f eps=%.2e%s\n",
                kWindow, g_accAvatars, (unsigned long long)g_accMats,
                (unsigned long long)g_accWithin, pct, g_accMaxErr, g_accSelMism,
                avgMs, (double)g_eps, g_haveTs ? "" : " [dispMs=submit+wait wall]");
            fflush(stdout);
        }
        g_winFrames = 0; g_accAvatars = 0; g_accMats = 0; g_accWithin = 0;
        g_accMaxErr = 0.0; g_accSelMism = 0; g_accDispMs = 0.0; g_accDispN = 0;
    }
}
