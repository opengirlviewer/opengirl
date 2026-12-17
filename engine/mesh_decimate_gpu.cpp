/* mesh_decimate_gpu.cpp — R7.1 GPU grid-weld decimation (see mesh_decimate_gpu.h). */

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "mesh_decimate_gpu.h"

#include "mesh_decimate.h"  // decimate_grid_weld + decimate_compact_from_rep

#include <algorithm>
#include <atomic>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <mutex>

#include "diag_waits.h"   // [GI2 r8 DIAG, throwaway] blocking-call trace (OPENGIRL_LADDER_GPU_TRACE=1)
#include "gpu_forensics.h"   // [OQWIT] out-of-frame submit witness

namespace {

uint32_t nextPow2(uint32_t v) {
    uint32_t r = 1;
    while (r < v) r <<= 1;
    return r;
}

/* Rep-table size multiplier for the GPU weld's direct-mapped representative table.
 *
 * WHY IT IS A KNOB. Two different cell keys can hash to the same slot; atomicMin then elects ONE
 * representative for both cells, and the weld oracle counts the merged group as a cell whose members
 * follow different joints. The CPU weld uses an exact-key map and never does that, which is the whole
 * of the difference between the two welders once the key itself is joint-aware. Raising the multiplier
 * shrinks that collision rate; it costs 4 bytes per vertex per unit.
 *
 * BOTH sites that size the table MUST use this one function, or tableMask stops matching the region
 * that gets reset to 0xFF in ensureScratch() and stale representatives leak in from the previous mesh.
 *
 * Default 4 = the shipped value. OPENGIRL_GENLOD_REPTABLE_MULT overrides it for measurement. */
uint32_t repTableMultiplier() {
    static const uint32_t m = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_REPTABLE_MULT");
        if (e && *e) {
            const int v = atoi(e);
            if (v >= 4 && v <= 256) return (uint32_t)v;
        }
        /* 2026-09-18: 4 -> 16. With the joint-aware key default and hashSlot() fixed, the weld oracle
         * on real meshes still measured 4,902 / 1,726,809 = 0.28% of cells merging DIFFERENT JOINTS,
         * and the CPU weld is 0 by construction (exact unordered_map). The residual can only be two
         * different keys sharing one direct-mapped slot; a collision merges two spatially unrelated
         * cells, which is the long-spike shape. 4x more slots ~= 4x fewer collisions. The table is a
         * reused scratch buffer, so this costs memory only while a mesh is being welded. */
        return 16u;
    }();
    return m;
}

}  // namespace


void GpuDecimateSystem::init(VulkanContext* ctx) {
    _ctx = ctx;
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;

    VkDevice dev = _ctx->device;

    // Descriptor set layout: 3 storage buffers (verts, reps, remap).
    VkDescriptorSetLayoutBinding bindings[4] = {};
    for (uint32_t b = 0; b < 4; ++b) {
        bindings[b].binding = b;
        bindings[b].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[b].descriptorCount = 1;
        bindings[b].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    }
    VkDescriptorSetLayoutCreateInfo dslci = {};
    dslci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslci.bindingCount = 4;
    dslci.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(dev, &dslci, nullptr, &_descLayout));

    VkPushConstantRange pcRange = {};
    pcRange.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    pcRange.offset = 0;
    pcRange.size = sizeof(PushConstants);

    VkPipelineLayoutCreateInfo plci = {};
    plci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plci.setLayoutCount = 1;
    plci.pSetLayouts = &_descLayout;
    plci.pushConstantRangeCount = 1;
    plci.pPushConstantRanges = &pcRange;
    VK_CHECK(vkCreatePipelineLayout(dev, &plci, nullptr, &_pipelineLayout));

    auto code = _ctx->loadShaderFile("shaders/grid_weld.comp.spv");
    VkShaderModule module = _ctx->createShaderModule(code);
    VkComputePipelineCreateInfo cpci = {};
    cpci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    cpci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    cpci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
    cpci.stage.module = module;
    cpci.stage.pName = "main";
    cpci.layout = _pipelineLayout;
    VK_CHECK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &cpci, nullptr, &_pipeline));
    vkDestroyShaderModule(dev, module, nullptr);

    VkDescriptorPoolSize poolSize = {};
    poolSize.type = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    poolSize.descriptorCount = 4;
    VkDescriptorPoolCreateInfo dpci = {};
    dpci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpci.maxSets = 1;
    dpci.poolSizeCount = 1;
    dpci.pPoolSizes = &poolSize;
    VK_CHECK(vkCreateDescriptorPool(dev, &dpci, nullptr, &_descPool));

    VkDescriptorSetAllocateInfo dsai = {};
    dsai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    dsai.descriptorPool = _descPool;
    dsai.descriptorSetCount = 1;
    dsai.pSetLayouts = &_descLayout;
    VK_CHECK(vkAllocateDescriptorSets(dev, &dsai, &_descSet));

    /* 2026-09-18 worker-owned submission: a PRIVATE command pool (Vulkan command pools are not
     * thread-safe, so the worker may not touch ctx->commandPool), one reusable command buffer, and one
     * fence that is waited on by the submitting worker — never vkQueueWaitIdle. */
    VkCommandPoolCreateInfo pci = {};
    pci.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
    pci.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
    pci.queueFamilyIndex = _ctx->graphicsQueueFamily;
    VK_CHECK(vkCreateCommandPool(dev, &pci, nullptr, &_weldPool));

    VkCommandBufferAllocateInfo cbai = {};
    cbai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
    cbai.commandPool = _weldPool;
    cbai.level = VK_COMMAND_BUFFER_LEVEL_PRIMARY;
    cbai.commandBufferCount = 1;
    VK_CHECK(vkAllocateCommandBuffers(dev, &cbai, &_weldCmd));

    VkFenceCreateInfo fci = {};
    fci.sType = VK_STRUCTURE_TYPE_FENCE_CREATE_INFO;
    fci.flags = 0;  // created UNSIGNALED so it is valid to pass to the first vkQueueSubmit
    VK_CHECK(vkCreateFence(dev, &fci, nullptr, &_weldFence));
    _weldDead = false;
}

void GpuDecimateSystem::cleanup() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) { _ctx = nullptr; return; }
    VkDevice dev = _ctx->device;
    // Free scratch buffers.
    auto destroyBuf = [&](VkBuffer& b, VkDeviceMemory& m, void*& mapped) {
        if (mapped) { vkUnmapMemory(dev, m); mapped = nullptr; }
        if (b) { vkDestroyBuffer(dev, b, nullptr); b = VK_NULL_HANDLE; }
        if (m) { vkFreeMemory(dev, m, nullptr); m = VK_NULL_HANDLE; }
    };
    destroyBuf(_vertsBuf, _vertsMem, _vertsMapped);
    destroyBuf(_repsBuf, _repsMem, _repsMapped);
    destroyBuf(_remapBuf, _remapMem, _remapMapped);
    destroyBuf(_sigBuf, _sigMem, _sigMapped);
    _vertsCapacity = _repsCapacity = _remapCapacity = _sigCapacity = 0;
    if (_weldFence) { vkDestroyFence(dev, _weldFence, nullptr); _weldFence = VK_NULL_HANDLE; }
    if (_weldCmd) { vkFreeCommandBuffers(dev, _weldPool, 1, &_weldCmd); _weldCmd = VK_NULL_HANDLE; }
    if (_weldPool) { vkDestroyCommandPool(dev, _weldPool, nullptr); _weldPool = VK_NULL_HANDLE; }
    if (_descPool) { vkDestroyDescriptorPool(dev, _descPool, nullptr); _descPool = VK_NULL_HANDLE; }
    if (_pipeline) { vkDestroyPipeline(dev, _pipeline, nullptr); _pipeline = VK_NULL_HANDLE; }
    if (_pipelineLayout) { vkDestroyPipelineLayout(dev, _pipelineLayout, nullptr); _pipelineLayout = VK_NULL_HANDLE; }
    if (_descLayout) { vkDestroyDescriptorSetLayout(dev, _descLayout, nullptr); _descLayout = VK_NULL_HANDLE; }
    _ctx = nullptr;
}

bool GpuDecimateSystem::ensureScratch(uint32_t vertCount) {
    if (!_ctx || _pipeline == VK_NULL_HANDLE) return false;
    VkDevice dev = _ctx->device;

    const uint32_t needVerts = vertCount;
    const uint32_t needRemap = vertCount;
    const uint32_t needReps = nextPow2(vertCount * repTableMultiplier());
    const uint32_t needSig = vertCount;

    if (needVerts <= _vertsCapacity && needRemap <= _remapCapacity && needReps <= _repsCapacity
        && needSig <= _sigCapacity)
        return true;

    // Grow (doubling from current, min 1).
    uint32_t nv = _vertsCapacity ? _vertsCapacity : 1;
    uint32_t nr = _remapCapacity ? _remapCapacity : 1;
    uint32_t np = _repsCapacity ? _repsCapacity : 1;
    uint32_t ns = _sigCapacity ? _sigCapacity : 1;
    while (nv < needVerts) nv <<= 1;
    while (nr < needRemap) nr <<= 1;
    while (np < needReps) np <<= 1;
    while (ns < needSig) ns <<= 1;

    auto freeBuf = [&](VkBuffer& b, VkDeviceMemory& m, void*& mapped) {
        if (mapped) { vkUnmapMemory(dev, m); mapped = nullptr; }
        if (b) { vkDestroyBuffer(dev, b, nullptr); b = VK_NULL_HANDLE; }
        if (m) { vkFreeMemory(dev, m, nullptr); m = VK_NULL_HANDLE; }
    };
    /* [SATDEC fix #2, review B6] an allocation or map failure fails THIS weld (the caller runs the CPU weld), never abort():
     * createVkBuffer aborts on OOM and this runs on a decode worker. */
    auto makeBuf = [&](VkDeviceSize bytes, VkBuffer& b, VkDeviceMemory& m, void*& mapped) {
        if (_ctx->tryCreateVkBuffer(bytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
                                    VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                                    b, m) != VK_SUCCESS) { b = VK_NULL_HANDLE; m = VK_NULL_HANDLE; return false; }
        if (vkMapMemory(dev, m, 0, bytes, 0, &mapped) != VK_SUCCESS) { mapped = nullptr; freeBuf(b, m, mapped); return false; }
        return true;
    };

    freeBuf(_vertsBuf, _vertsMem, _vertsMapped);
    freeBuf(_repsBuf, _repsMem, _repsMapped);
    freeBuf(_remapBuf, _remapMem, _remapMapped);
    freeBuf(_sigBuf, _sigMem, _sigMapped);
    if (!makeBuf((VkDeviceSize)nv * 16, _vertsBuf, _vertsMem, _vertsMapped) ||
        !makeBuf((VkDeviceSize)np * 4, _repsBuf, _repsMem, _repsMapped) ||
        !makeBuf((VkDeviceSize)nr * 4, _remapBuf, _remapMem, _remapMapped) ||
        !makeBuf((VkDeviceSize)ns * 4, _sigBuf, _sigMem, _sigMapped)) {
        freeBuf(_vertsBuf, _vertsMem, _vertsMapped); freeBuf(_repsBuf, _repsMem, _repsMapped);
        freeBuf(_remapBuf, _remapMem, _remapMapped); freeBuf(_sigBuf, _sigMem, _sigMapped);
        _vertsCapacity = _repsCapacity = _remapCapacity = _sigCapacity = 0;
        return false;
    }
    _vertsCapacity = nv;
    _repsCapacity = np;
    _remapCapacity = nr;
    _sigCapacity = ns;

    // (Re)write the descriptor set bindings to the (re)created buffers.
    VkDescriptorBufferInfo infos[4] = {};
    infos[0].buffer = _vertsBuf; infos[0].offset = 0; infos[0].range = VK_WHOLE_SIZE;
    infos[1].buffer = _repsBuf;  infos[1].offset = 0; infos[1].range = VK_WHOLE_SIZE;
    infos[2].buffer = _remapBuf; infos[2].offset = 0; infos[2].range = VK_WHOLE_SIZE;
    infos[3].buffer = _sigBuf;   infos[3].offset = 0; infos[3].range = VK_WHOLE_SIZE;
    VkWriteDescriptorSet writes[4] = {};
    for (uint32_t b = 0; b < 4; ++b) {
        writes[b].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[b].dstSet = _descSet;
        writes[b].dstBinding = b;
        writes[b].descriptorCount = 1;
        writes[b].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        writes[b].pBufferInfo = &infos[b];
    }
    vkUpdateDescriptorSets(dev, 4, writes, 0, nullptr);
    return true;
}

bool GpuDecimateSystem::decimateRemap(const SkinnedPBRVertex* verts, uint32_t vertCount,
                                      float targetFrac, std::vector<uint32_t>& outRepOf) {
    outRepOf.clear();
    if (!_ctx || _pipeline == VK_NULL_HANDLE || !verts || vertCount < 3) return false;

    // Bounding box + cell size (same heuristic as decimate_cell_size_for_frac).
    float bmin[3] = { verts[0].pos[0], verts[0].pos[1], verts[0].pos[2] };
    float bmax[3] = { bmin[0], bmin[1], bmin[2] };
    for (uint32_t i = 1; i < vertCount; ++i) {
        for (int k = 0; k < 3; ++k) {
            bmin[k] = std::min(bmin[k], verts[i].pos[k]);
            bmax[k] = std::max(bmax[k], verts[i].pos[k]);
        }
    }
    const double dx = (double)(bmax[0] - bmin[0]);
    const double dy = (double)(bmax[1] - bmin[1]);
    const double dz = (double)(bmax[2] - bmin[2]);
    const double volume = std::max(dx * dy * dz, 1e-12);
    const float frac = std::max(0.01f, std::min(0.99f, targetFrac));
    const double targetCells = (double)vertCount * (double)frac;
    const float cellSize = (float)std::max(std::cbrt(volume / targetCells), 1e-6);

    return decimateRemapExplicit(verts, vertCount, bmin, cellSize, outRepOf);
}

bool GpuDecimateSystem::decimateRemapExplicit(const SkinnedPBRVertex* verts, uint32_t vertCount,
                                              const float bboxMin[3], float cellSize,
                                              std::vector<uint32_t>& outRepOf) {
    outRepOf.clear();
    if (!_ctx || _pipeline == VK_NULL_HANDLE || !verts || vertCount < 3 || !bboxMin) return false;
    if (!(cellSize > 0.0f)) return false;

    /* Single choke point for the single-instance scratch set + the private command buffer/fence, so
     * every caller (worker, oracle probe) is serialised without having to remember to lock. */
    std::lock_guard<std::mutex> lk(_weldMx);
    if (_weldDead || _weldCmd == VK_NULL_HANDLE || _weldFence == VK_NULL_HANDLE) return false;

    if (!ensureScratch(vertCount)) return false;

    const uint32_t tableSize = nextPow2(vertCount * repTableMultiplier());

    // Upload compacted vec4 positions (pos.xyz, w=0) + reset the rep table.
    float* dst = static_cast<float*>(_vertsMapped);
    for (uint32_t i = 0; i < vertCount; ++i) {
        dst[i * 4 + 0] = verts[i].pos[0];
        dst[i * 4 + 1] = verts[i].pos[1];
        dst[i * 4 + 2] = verts[i].pos[2];
        dst[i * 4 + 3] = 0.0f;
    }
    // Per-vertex joint signature. Computed with the SAME exported rule the CPU weld uses, so the
    // two welders cannot drift apart. jointMode 0 uploads zeros AND selects the original layout,
    // so the shipped path is unchanged.
    const bool jointAware = r71_genlod_jointweld();
    uint32_t* sigDst = static_cast<uint32_t*>(_sigMapped);
    for (uint32_t i = 0; i < vertCount; ++i)
        sigDst[i] = jointAware ? r71_genlod_dominant_joint_sig(verts[i]) : 0u;

    std::memset(_repsMapped, 0xFF, (size_t)tableSize * sizeof(uint32_t));

    VkCommandBuffer cmd = _weldCmd;
    /* [fix #2 B6] a failed command-buffer call marks the weld dead (CPU weld from now on) instead of abort() */
    if (vkResetCommandBuffer(cmd, 0) != VK_SUCCESS) { _weldDead = true; return false; }
    VkCommandBufferBeginInfo bi = {};
    bi.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
    bi.flags = VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;
    if (vkBeginCommandBuffer(cmd, &bi) != VK_SUCCESS) { _weldDead = true; return false; }
    const uint32_t oqSeq = gpufx::oqwitBegin(_ctx->device, cmd, gpufx::kOqWeld, "weld", static_cast<int>(vertCount));   // [OQWIT] line = vertCount

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipeline);
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipelineLayout,
                            0, 1, &_descSet, 0, nullptr);

    PushConstants pc = {};
    pc.bminX = bboxMin[0]; pc.bminY = bboxMin[1]; pc.bminZ = bboxMin[2];
    pc.cellSize = cellSize;
    pc.vertCount = vertCount;
    pc.tableMask = tableSize - 1;
    pc.jointMode = jointAware ? 1u : 0u;

    // Pass 0: claim (atomicMin).
    pc.pass = 0;
    vkCmdPushConstants(cmd, _pipelineLayout, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof(pc), &pc);
    vkCmdDispatch(cmd, (vertCount + 255u) / 256u, 1, 1);

    // Barrier: claim writes must be visible to the remap read.
    VkMemoryBarrier mb = {};
    mb.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    mb.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
    mb.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                         VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                         0, 1, &mb, 0, nullptr, 0, nullptr);

    // Pass 1: remap read.
    pc.pass = 1;
    vkCmdPushConstants(cmd, _pipelineLayout, VK_SHADER_STAGE_COMPUTE_BIT, 0, sizeof(pc), &pc);
    vkCmdDispatch(cmd, (vertCount + 255u) / 256u, 1, 1);

    /* Submit on the calling (worker) thread and wait on OUR OWN fence.
     *
     * DO NOT replace this with endSingleTimeCommands(): that helper calls vkQueueWaitIdle, which waits
     * for EVERY submission on the graphics queue — including the render thread's in-flight frames — and
     * that is exactly the render-thread interference this path was rewritten to remove. */
    gpufx::oqwitEnd(cmd, gpufx::kOqWeld, oqSeq);   // [OQWIT] END: the last command
    if (vkEndCommandBuffer(cmd) != VK_SUCCESS) { _weldDead = true; return false; }   /* [fix #2 B6] */
    VkSubmitInfo si = {};
    si.sType = VK_STRUCTURE_TYPE_SUBMIT_INFO;
    si.commandBufferCount = 1;
    si.pCommandBuffers = &cmd;

    VkResult sr = VK_SUCCESS;
    _ctx->withQueue([&] { sr = vkQueueSubmit(_ctx->graphicsQueue, 1, &si, _weldFence); });
    if (sr == VK_SUCCESS) gpufx::oqwitSubmitted(gpufx::kOqWeld, oqSeq);   // [OQWIT] host stamp
    if (sr != VK_SUCCESS) {
        if (sr == VK_ERROR_DEVICE_LOST) _ctx->deviceLostSeen.store(true, std::memory_order_release);
        _weldDead = (sr == VK_ERROR_DEVICE_LOST);
        return false;   // caller falls back to the CPU weld
    }
    const VkResult wr = vkWaitForFences(_ctx->device, 1, &_weldFence, VK_TRUE, UINT64_MAX);
    if (wr != VK_SUCCESS) {
        if (wr == VK_ERROR_DEVICE_LOST) {
            _ctx->deviceLostSeen.store(true, std::memory_order_release);
            _weldDead = true;
        }
        return false;
    }
    if (vkResetFences(_ctx->device, 1, &_weldFence) != VK_SUCCESS) { _weldDead = true; return false; }   /* [fix #2 B6] */

    outRepOf.resize(vertCount);
    std::memcpy(outRepOf.data(), _remapMapped, (size_t)vertCount * sizeof(uint32_t));
    return true;
}

// ---- R7.1 oracle gate: GPU vs CPU byte-identical on a synthetic mesh ----

namespace {

SkinnedPBRVertex gwProbeVert(float x, float y, float z) {
    SkinnedPBRVertex v{};
    v.pos[0] = x; v.pos[1] = y; v.pos[2] = z;
    return v;
}

}  // namespace

void r71_gpu_decimate_probe(VulkanContext* ctx, GpuDecimateSystem& sys) {
    (void)ctx;
    // 4 distinct cells at integer coords (cellSize = 1.0), each duplicated once -> 8
    // verts, 4 triangles (every triangle spans 3 distinct cells, so none collapse).
    const float P[4][3] = { {0,0,0}, {1,0,0}, {0,1,0}, {0,0,1} };
    std::vector<SkinnedPBRVertex> verts;
    verts.reserve(8);
    for (int i = 0; i < 4; ++i) {
        verts.push_back(gwProbeVert(P[i][0], P[i][1], P[i][2]));
        verts.push_back(gwProbeVert(P[i][0], P[i][1], P[i][2]));
    }
    const std::vector<uint16_t> idx = { 0,2,4, 0,4,6, 1,3,5, 1,5,7 };
    const int32_t rs[1] = { 0 };
    const int32_t rc[1] = { (int32_t)idx.size() };
    const float bmin[3] = { 0, 0, 0 };
    const float cell = 1.0f;

    // CPU reference (the shipped off-thread decimator).
    std::vector<SkinnedPBRVertex> cpuVerts; std::vector<uint16_t> cpuIdx;
    std::vector<int32_t> cpuRS, cpuRC;
    const uint32_t cpuN = decimate_grid_weld(verts, idx, rs, rc, 1, cell,
                                             cpuVerts, cpuIdx, cpuRS, cpuRC);

    // GPU half (grid-weld) + CPU compaction.
    std::vector<uint32_t> repOf;
    const bool ok = sys.available() &&
        sys.decimateRemapExplicit(verts.data(), (uint32_t)verts.size(), bmin, cell, repOf);
    std::vector<SkinnedPBRVertex> gpuVerts; std::vector<uint16_t> gpuIdx;
    std::vector<int32_t> gpuRS, gpuRC;
    uint32_t gpuN = 0;
    if (ok)
        gpuN = decimate_compact_from_rep(verts, idx, repOf.data(), rs, rc, 1,
                                         gpuVerts, gpuIdx, gpuRS, gpuRC);

    bool match = ok && cpuN == gpuN &&
        cpuVerts.size() == gpuVerts.size() &&
        cpuIdx.size() == gpuIdx.size() &&
        cpuRS.size() == gpuRS.size() && cpuRC.size() == gpuRC.size() &&
        (cpuVerts.empty() || std::memcmp(cpuVerts.data(), gpuVerts.data(),
            cpuVerts.size() * sizeof(SkinnedPBRVertex)) == 0) &&
        (cpuIdx.empty() || std::memcmp(cpuIdx.data(), gpuIdx.data(),
            cpuIdx.size() * sizeof(uint16_t)) == 0) &&
        (cpuRS.empty() || std::memcmp(cpuRS.data(), gpuRS.data(),
            cpuRS.size() * sizeof(int32_t)) == 0) &&
        (cpuRC.empty() || std::memcmp(cpuRC.data(), gpuRC.data(),
            cpuRC.size() * sizeof(int32_t)) == 0);

    fprintf(stderr, "[R71-GPU-DECIMATE] gate %s (pipeline=%s cpuN=%u gpuN=%u verts=%zu idx=%zu)\n",
            match ? "PASS" : "FAIL",
            sys.available() ? "up" : "down",
            cpuN, gpuN, cpuVerts.size(), cpuIdx.size());
    fflush(stderr);
}

// ---- R7.1 GPU-decimation feature gate + worker -> render-thread hand-off ----

bool r71_genlod_gpu_enabled() {
    /* R7.1 2026-09-17: the GPU decimator is now the SHIPPED DEFAULT (it was opt-in).
     * The CPU grid-weld decimator is DEPRECATED: it no longer runs on the shipped
     * path, is kept only as an explicit fallback for one more gate cycle, and can be
     * removed if convenient (see mesh_decode.cpp band-generation fallback).
     * Opt-OUT: OPENGIRL_GENLOD_GPU=0 restores the CPU weld. */
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_GENLOD_GPU");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

namespace {

/* Published once during engine init (vk_engine.cpp), before any decode worker can exist. There is no
 * job queue and no condvar any more: the thread that calls r71_gpu_decimate_submit() IS the thread that
 * runs the weld, and it waits only on the weld's own fence. */
std::atomic<GpuDecimateSystem*> g_gdSys{nullptr};

}  // namespace

void r71_gpu_decimate_register(GpuDecimateSystem* sys) {
    g_gdSys.store(sys, std::memory_order_release);
}

bool r71_gpu_decimate_submit(const SkinnedPBRVertex* verts, uint32_t vertCount,
                             const float bboxMin[3], float cellSize,
                             std::vector<uint32_t>& outRepOf) {
    GpuDecimateSystem* sys = g_gdSys.load(std::memory_order_acquire);
    if (!sys || !sys->available()) return false;

    /* Runs the dispatches HERE, on the calling thread; blocks on the weld fence only. The render thread
     * is not involved: it does not record, submit, wait, or drain. */
    const bool ok = sys->decimateRemapExplicit(verts, vertCount, bboxMin, cellSize, outRepOf);
    if (!ok) outRepOf.clear();

    /* Witness note: this line REPLACES the old "[R71-GPU-DECIMATE] drained job #N" print, which lived in
     * the deleted drain(). Any gate script grepping for "drained" must be updated — in particular, the
     * silent-CPU-fallback check (a leg with registered bands but no GPU activity) now keys on "weld #". */
    static std::atomic<uint64_t> g_welds{0};
    const uint64_t n = g_welds.fetch_add(1, std::memory_order_relaxed) + 1;
    if (n <= 8 || (n % 50) == 0) {
        fprintf(stderr, "[R71-GPU-DECIMATE] weld #%llu vertCount=%u ok=%d\n",
                (unsigned long long)n, vertCount, ok ? 1 : 0);
        fflush(stderr);
    }
    return ok;
}
