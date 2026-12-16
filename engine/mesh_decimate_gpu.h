/* mesh_decimate_gpu.h — R7.1 GPU grid-weld decimation (compute-shader half).
 *
 * The module owns the Vulkan half of the grid weld: a grid_weld.comp compute pipeline plus a small
 * reused scratch buffer set. decimateRemapExplicit() runs the two dispatches (claim via atomicMin,
 * then remap read) and reads back repOf[vert] = ORIGINAL index of the cell representative. The caller
 * then compacts on the CPU with decimate_compact_from_rep(), so the heavy O(N) weld lives on the GPU
 * while the O(8% N) compaction stays off the GPU.
 *
 * ---- 2026-09-18: WORKER-OWNED SUBMISSION (the render-thread hand-off is GONE) ----
 * This module used to hand work to the render thread: the decode worker pushed a job onto a queue and
 * blocked on a condvar, and prepareFrame drained ONE job per frame, each drain ending in
 * vkQueueWaitIdle. Two costs followed: the weld rate was pinned to the frame rate (the refine loop in
 * mesh_decode.cpp submits up to FIVE times per mesh => ~9 welds/s at 6 fps against ~35/s for the CPU
 * path), and every drained job stalled the render thread on a full queue idle.
 *
 * NOW the weld is entirely worker-owned. The system owns a private command pool, one command buffer and
 * one fence; a worker records, submits under ctx->withQueue(), and waits on ITS OWN fence. There is no
 * job queue, no drain, and prepareFrame does not touch this module at all. vkQueueWaitIdle is never
 * called from here, because it would also wait for the render thread's own in-flight frames.
 *
 * THREADING: decimateRemap()/decimateRemapExplicit() may be called from any thread; the scratch set is
 * single-instance and is serialised internally by _weldMx. init()/cleanup() are render-thread-only
 * (they create/destroy Vulkan objects at device init/teardown).
 */
#pragma once

#include "renderer_types.h"  // SkinnedPBRVertex
#include "vk_context.h"
#include <cstdint>
#include <mutex>
#include <vector>

class GpuDecimateSystem {
public:
    void init(VulkanContext* ctx);
    void cleanup();
    bool available() const { return _pipeline != VK_NULL_HANDLE; }

    /* GPU grid-weld. Computes the bounding box from `verts` (object-local, already BSM-baked), derives
     * cellSize from targetFrac via the same heuristic as the CPU path, then runs claim + remap
     * dispatches and reads back repOf (size vertCount). Returns false on any failure — caller must fall
     * back to the CPU decimator. Requires available(). Callable from any thread. */
    bool decimateRemap(const SkinnedPBRVertex* verts, uint32_t vertCount,
                       float targetFrac, std::vector<uint32_t>& outRepOf);

    /* Explicit-cell variant (the oracle gate uses a fixed cellSize + bbox so the
     * GPU and CPU grid-weld are byte-comparable without the heuristic in the way). */
    bool decimateRemapExplicit(const SkinnedPBRVertex* verts, uint32_t vertCount,
                               const float bboxMin[3], float cellSize,
                               std::vector<uint32_t>& outRepOf);

private:
    struct PushConstants {
        float bminX, bminY, bminZ;
        float cellSize;
        uint32_t vertCount;
        uint32_t tableMask;
        uint32_t pass;
        uint32_t jointMode;   // 0 = position-only key, 1 = joint-aware key
    };
    static_assert(sizeof(PushConstants) == 32, "grid_weld push constants must be 32 bytes");

    bool ensureScratch(uint32_t vertCount);

    VulkanContext* _ctx = nullptr;
    VkDescriptorSetLayout _descLayout = VK_NULL_HANDLE;
    VkPipelineLayout _pipelineLayout = VK_NULL_HANDLE;
    VkPipeline _pipeline = VK_NULL_HANDLE;
    VkDescriptorPool _descPool = VK_NULL_HANDLE;
    VkDescriptorSet _descSet = VK_NULL_HANDLE;

    /* Worker-owned submission objects (2026-09-18). Created in init(), destroyed in cleanup(). The
     * pool is private because Vulkan command pools are not thread-safe and ctx->commandPool belongs to
     * the render thread. */
    VkCommandPool _weldPool = VK_NULL_HANDLE;
    VkCommandBuffer _weldCmd = VK_NULL_HANDLE;
    VkFence _weldFence = VK_NULL_HANDLE;
    bool _weldDead = false;        // set on device-lost; submit() then fails fast forever
    std::mutex _weldMx;            // serialises the single-instance scratch set

    VkBuffer _vertsBuf = VK_NULL_HANDLE;
    VkDeviceMemory _vertsMem = VK_NULL_HANDLE;
    VkBuffer _repsBuf = VK_NULL_HANDLE;
    VkDeviceMemory _repsMem = VK_NULL_HANDLE;
    VkBuffer _remapBuf = VK_NULL_HANDLE;
    VkDeviceMemory _remapMem = VK_NULL_HANDLE;
    void* _vertsMapped = nullptr;
    void* _repsMapped = nullptr;
    void* _remapMapped = nullptr;
    VkBuffer _sigBuf = VK_NULL_HANDLE;
    VkDeviceMemory _sigMem = VK_NULL_HANDLE;
    void* _sigMapped = nullptr;
    uint32_t _vertsCapacity = 0;   // vec4 slots
    uint32_t _repsCapacity = 0;    // uint slots (table size, power of two)
    uint32_t _remapCapacity = 0;   // uint slots
    uint32_t _sigCapacity = 0;     // uint slots (one signature per vertex)
};

/* R7.1 oracle gate: verify the GPU grid-weld + compaction is byte-identical to the
 * CPU decimator on a synthetic mesh (exact-cell positions, so no float-boundary
 * ambiguity). Prints a [R71-GPU-DECIMATE] witness line. Runs at init, on the render thread. */
void r71_gpu_decimate_probe(VulkanContext* ctx, GpuDecimateSystem& sys);

/* R7.1 GPU-decimation feature gate: DEFAULT-ON since 2026-09-17, opt-OUT
 * OPENGIRL_GENLOD_GPU=0. The CPU grid-weld decimator is DEPRECATED -- it is no longer
 * the shipped path; it survives only as the opt-out fallback for one more gate cycle
 * and can be removed if convenient. Read once (cached). */
bool r71_genlod_gpu_enabled();

/* ---- Worker-owned weld entry point ----
 * r71_gpu_decimate_register() publishes the system once, at engine init. The decode worker then calls
 * r71_gpu_decimate_submit() directly: it runs the dispatches on the calling thread and blocks only on
 * the weld's own fence. There is deliberately NO job queue and NO render-thread drain function; the
 * render thread must never be asked to do anything for this path. */
void r71_gpu_decimate_register(GpuDecimateSystem* sys);
bool r71_gpu_decimate_submit(const SkinnedPBRVertex* verts, uint32_t vertCount,
                             const float bboxMin[3], float cellSize,
                             std::vector<uint32_t>& outRepOf);
