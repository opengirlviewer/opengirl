#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
// p0_probe.cpp — [P0-DISPATCH] synthetic eval+solve headroom probe.
//
// morphism-P0 (_DEFORMATION_MORPHISM_DESIGN_2026-07-06.md §8 / §3 S2g-ES). One-shot
// GPU compute dispatch approximating the S1e anim eval+solve workload (curve-sample
// + nlerp blend + 4-level parent-chain hierarchy solve) over 64 avatars x 159 joints
// = 10176 invocations, timed with a timestamp query pool. Answers: can the GPU
// absorb the deformation operator alongside raster? Gate: dispatch << 1 ms dGPU
// (<< 2 ms iGPU) => S2g-ES viable (per-frame CPU cost collapses to feeding playback
// state instead of solving + transporting palettes).
//
// Opt-in diagnostic (OPENGIRL_P0_DISPATCH=1). Every Vulkan object it creates
// (pipeline, descriptors, ~2 MB of buffers, query pool) is destroyed before return.
// Follows the compute-pipeline pattern of gpu_culling.cpp (descriptor set layout ->
// pipeline layout -> compute pipeline -> descriptor pool/set) and the timestamp
// idiom of vk_engine.cpp (reset -> TOP write -> dispatch -> BOTTOM write ->
// vkGetQueryPoolResults, ticks * timestampPeriod / 1e6).

#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "p0_probe.h"
#include "vk_context.h"

#include <cstdio>
#include <cstdlib>
#include <cstdint>
#include <cstring>
#include <vector>
#include <chrono>
#include <algorithm>
#include <fstream>

namespace {

constexpr uint32_t kAvatars      = 64u;
constexpr uint32_t kJoints       = 159u;
constexpr uint32_t kTotal        = kAvatars * kJoints;   // 10176 invocations (one per joint)
constexpr uint32_t kKfPerInv     = 8u;                   // 8 keyframe float4 read per invocation
constexpr uint32_t kFloat4Bytes  = 16u;                  // vec4
constexpr uint32_t kMat4Bytes    = 64u;                  // mat4 palette entry
constexpr uint32_t kLocalSizeX   = 64u;                  // must match p0_probe.comp
constexpr uint32_t kDispatchRuns = 8u;                   // repeat count (first = pipeline warm)

// Deterministic non-degenerate keyframe fill — avalanche hash so normalize() in the
// shader never hits a zero vector (every vec4's .w component is forced to 1.0).
inline uint32_t p0Hash(uint32_t n) {
    n = n * 747796405u + 2891336453u;
    n = ((n >> ((n >> 28) + 4u)) ^ n) * 277803737u;
    return (n >> 22) ^ n;
}

} // namespace

void P0Probe_RunOnce(VulkanContext* ctx) {
    const char* e = og_getenv("OPENGIRL_P0_DISPATCH");
    if (!(e && e[0] == '1')) return;                       // opt-in diagnostic only
    if (!ctx || ctx->device == VK_NULL_HANDLE) {
        fprintf(stderr, "[P0-DISPATCH] no device — probe skipped\n");
        return;
    }
    VkDevice dev = ctx->device;

    // Physical-device context (helps interpret dGPU vs iGPU gate).
    VkPhysicalDeviceProperties props = {};
    vkGetPhysicalDeviceProperties(ctx->physicalDevice, &props);
    const char* devClass =
        (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU)   ? "dGPU" :
        (props.deviceType == VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU) ? "iGPU" : "other";

    // ---- shader module (runtime SPIR-V load, same path as gpu_culling.cpp) ----
    // Pre-check existence: loadShaderFile abort()s on a missing file (the engine's
    // convention for REQUIRED shaders) — a diagnostic probe must skip softly instead.
    // The .spv deploys with run.bat's shader copy; a DLL-only fan-out can lag it
    // (2026-07-07 p0probe1 incident: armed probe abort()ed the viewer at init).
    {
        std::ifstream probeF("shaders/p0_probe.comp.spv", std::ios::binary);
        if (!probeF.good()) {
            fprintf(stderr, "[P0-DISPATCH] shaders/p0_probe.comp.spv not deployed — probe skipped\n");
            return;
        }
    }
    auto code = ctx->loadShaderFile("shaders/p0_probe.comp.spv");
    if (code.empty()) {
        fprintf(stderr, "[P0-DISPATCH] shaders/p0_probe.comp.spv not found — probe skipped\n");
        return;
    }
    VkShaderModule shaderModule = ctx->createShaderModule(code);

    // ---- descriptor set layout: binding 0 = keyframe SSBO (read), 1 = out SSBO (write) ----
    VkDescriptorSetLayoutBinding bindings[2] = {};
    for (uint32_t i = 0; i < 2; ++i) {
        bindings[i].binding         = i;
        bindings[i].descriptorType  = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[i].descriptorCount = 1;
        bindings[i].stageFlags      = VK_SHADER_STAGE_COMPUTE_BIT;
    }
    VkDescriptorSetLayoutCreateInfo dslCI = {};
    dslCI.sType        = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslCI.bindingCount = 2;
    dslCI.pBindings    = bindings;
    VkDescriptorSetLayout descSetLayout = VK_NULL_HANDLE;
    VK_CHECK(vkCreateDescriptorSetLayout(dev, &dslCI, nullptr, &descSetLayout));

    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType          = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plCI.setLayoutCount = 1;
    plCI.pSetLayouts    = &descSetLayout;
    VkPipelineLayout pipelineLayout = VK_NULL_HANDLE;
    VK_CHECK(vkCreatePipelineLayout(dev, &plCI, nullptr, &pipelineLayout));

    VkComputePipelineCreateInfo pipeCI = {};
    pipeCI.sType        = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    pipeCI.stage.sType  = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    pipeCI.stage.stage  = VK_SHADER_STAGE_COMPUTE_BIT;
    pipeCI.stage.module = shaderModule;
    pipeCI.stage.pName  = "main";
    pipeCI.layout       = pipelineLayout;
    VkPipeline pipeline = VK_NULL_HANDLE;
    VK_CHECK(vkCreateComputePipelines(dev, VK_NULL_HANDLE, 1, &pipeCI, nullptr, &pipeline));

    // ---- buffers (created + destroyed inside the probe) ----
    const VkDeviceSize kfBytes  = (VkDeviceSize)kTotal * kKfPerInv * kFloat4Bytes;  // ~1.24 MB
    const VkDeviceSize outBytes = (VkDeviceSize)kTotal * kMat4Bytes;                // ~0.62 MB

    VkBuffer       kfBuf = VK_NULL_HANDLE, outBuf = VK_NULL_HANDLE;
    VkDeviceMemory kfMem = VK_NULL_HANDLE, outMem = VK_NULL_HANDLE;
    ctx->createVkBuffer(kfBytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
        kfBuf, kfMem);
    ctx->createVkBuffer(outBytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT,
        VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, outBuf, outMem);

    // Fill keyframe input with deterministic non-degenerate data (.w == 1.0).
    {
        void* mapped = nullptr;
        VK_CHECK(vkMapMemory(dev, kfMem, 0, kfBytes, 0, &mapped));
        float* f = static_cast<float*>(mapped);
        const uint32_t floats = kTotal * kKfPerInv * 4u;
        for (uint32_t i = 0; i < floats; ++i) {
            if ((i & 3u) == 3u) { f[i] = 1.0f; continue; }               // vec4.w
            f[i] = ((float)(p0Hash(i) & 0xFFFFu) / 65535.0f) * 0.8f - 0.4f; // [-0.4, 0.4]
        }
        vkUnmapMemory(dev, kfMem);
    }

    // ---- descriptor pool + set ----
    VkDescriptorPoolSize poolSize = {};
    poolSize.type            = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    poolSize.descriptorCount = 2;
    VkDescriptorPoolCreateInfo dpCI = {};
    dpCI.sType         = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpCI.maxSets       = 1;
    dpCI.poolSizeCount = 1;
    dpCI.pPoolSizes    = &poolSize;
    VkDescriptorPool descPool = VK_NULL_HANDLE;
    VK_CHECK(vkCreateDescriptorPool(dev, &dpCI, nullptr, &descPool));

    VkDescriptorSetAllocateInfo dsAI = {};
    dsAI.sType              = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    dsAI.descriptorPool     = descPool;
    dsAI.descriptorSetCount = 1;
    dsAI.pSetLayouts        = &descSetLayout;
    VkDescriptorSet descSet = VK_NULL_HANDLE;
    VK_CHECK(vkAllocateDescriptorSets(dev, &dsAI, &descSet));

    VkDescriptorBufferInfo kfInfo  = { kfBuf,  0, kfBytes  };
    VkDescriptorBufferInfo outInfo = { outBuf, 0, outBytes };
    VkWriteDescriptorSet writes[2] = {};
    writes[0].sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[0].dstSet          = descSet;
    writes[0].dstBinding      = 0;
    writes[0].descriptorCount = 1;
    writes[0].descriptorType  = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[0].pBufferInfo     = &kfInfo;
    writes[1].sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    writes[1].dstSet          = descSet;
    writes[1].dstBinding      = 1;
    writes[1].descriptorCount = 1;
    writes[1].descriptorType  = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    writes[1].pBufferInfo     = &outInfo;
    vkUpdateDescriptorSets(dev, 2, writes, 0, nullptr);

    // ---- timestamp query pool (2 slots: start / end) ----
    VkQueryPool queryPool = VK_NULL_HANDLE;
    const bool haveTimestamps = ctx->timestampsSupported && ctx->timestampPeriod > 0.0f;
    if (haveTimestamps) {
        VkQueryPoolCreateInfo qpCI = {};
        qpCI.sType      = VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO;
        qpCI.queryType  = VK_QUERY_TYPE_TIMESTAMP;
        qpCI.queryCount = 2;
        VK_CHECK(vkCreateQueryPool(dev, &qpCI, nullptr, &queryPool));
    }

    const uint32_t groupCount = (kTotal + kLocalSizeX - 1u) / kLocalSizeX;   // ceil(10176/64) = 159

    double gpuMs[kDispatchRuns] = {};
    double cpuMs[kDispatchRuns] = {};
    bool   gpuOk[kDispatchRuns] = {};

    for (uint32_t run = 0; run < kDispatchRuns; ++run) {
        auto t0 = std::chrono::high_resolution_clock::now();

        VkCommandBuffer cmd = ctx->beginSingleTimeCommands();
        if (haveTimestamps) {
            vkCmdResetQueryPool(cmd, queryPool, 0, 2);
            vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, queryPool, 0);
        }
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, pipeline);
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE,
            pipelineLayout, 0, 1, &descSet, 0, nullptr);
        vkCmdDispatch(cmd, groupCount, 1, 1);
        if (haveTimestamps) {
            vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT, queryPool, 1);
        }
        ctx->endSingleTimeCommands(cmd);    // submit + vkQueueWaitIdle

        auto t1 = std::chrono::high_resolution_clock::now();
        cpuMs[run] = std::chrono::duration<double, std::milli>(t1 - t0).count();

        if (ctx->deviceLostSeen.load(std::memory_order_acquire)) {
            fprintf(stderr, "[P0-DISPATCH] device lost during probe — aborting probe (run %u)\n", run);
            break;
        }

        if (haveTimestamps) {
            uint64_t ts[2] = {};
            VkResult qr = vkGetQueryPoolResults(dev, queryPool, 0, 2,
                sizeof(ts), ts, sizeof(uint64_t),
                VK_QUERY_RESULT_64_BIT | VK_QUERY_RESULT_WAIT_BIT);
            if (qr == VK_SUCCESS && ts[1] > ts[0]) {
                gpuMs[run] = ((double)(ts[1] - ts[0]) * (double)ctx->timestampPeriod) / 1.0e6;
                gpuOk[run] = true;
            }
        }
    }

    // ---- reduce + report (first = warm; min/avg over the steady runs) ----
    auto reduce = [](const double* v, const bool* ok, bool useOk,
                     double& first, double& mn, double& avg, uint32_t& n) {
        first = v[0]; mn = 0.0; avg = 0.0; n = 0;
        for (uint32_t i = 0; i < kDispatchRuns; ++i) {
            if (useOk && !ok[i]) continue;
            if (n == 0 || v[i] < mn) mn = v[i];
            avg += v[i];
            n++;
        }
        if (n > 0) avg /= (double)n;
    };

    double gFirst, gMin, gAvg, cFirst, cMin, cAvg;
    uint32_t gN, cN;
    reduce(gpuMs, gpuOk, true,  gFirst, gMin, gAvg, gN);
    reduce(cpuMs, nullptr, false, cFirst, cMin, cAvg, cN);

    if (haveTimestamps && gN > 0) {
        fprintf(stdout,
            "[P0-DISPATCH] %s '%s'  avatars=%u joints=%u invocations=%u groups=%u runs=%u  "
            "gpuDispatchMs first=%.4f min=%.4f avg=%.4f (%u timed)  "
            "cpuSubmitMs first=%.4f min=%.4f avg=%.4f  "
            "(gate: <1ms dGPU / <2ms iGPU => S2g-ES viable)\n",
            devClass, props.deviceName, kAvatars, kJoints, kTotal, groupCount, kDispatchRuns,
            gFirst, gMin, gAvg, gN, cFirst, cMin, cAvg);
    } else {
        // No GPU timestamps — report CPU submit+wait wall time (includes submit +
        // queue-idle overhead; an UPPER BOUND on the dispatch, honestly labeled).
        fprintf(stdout,
            "[P0-DISPATCH] %s '%s'  avatars=%u joints=%u invocations=%u groups=%u runs=%u  "
            "gpuTimestamps=UNAVAILABLE  cpuSubmitMs(upper-bound) first=%.4f min=%.4f avg=%.4f  "
            "(gate: <1ms dGPU / <2ms iGPU => S2g-ES viable)\n",
            devClass, props.deviceName, kAvatars, kJoints, kTotal, groupCount, kDispatchRuns,
            cFirst, cMin, cAvg);
    }
    fflush(stdout);

    // ---- teardown (device idle after endSingleTimeCommands' waits) ----
    if (queryPool != VK_NULL_HANDLE) vkDestroyQueryPool(dev, queryPool, nullptr);
    vkDestroyDescriptorPool(dev, descPool, nullptr);
    vkDestroyBuffer(dev, kfBuf, nullptr);
    vkFreeMemory(dev, kfMem, nullptr);
    vkDestroyBuffer(dev, outBuf, nullptr);
    vkFreeMemory(dev, outMem, nullptr);
    vkDestroyPipeline(dev, pipeline, nullptr);
    vkDestroyPipelineLayout(dev, pipelineLayout, nullptr);
    vkDestroyDescriptorSetLayout(dev, descSetLayout, nullptr);
    vkDestroyShaderModule(dev, shaderModule, nullptr);
}
