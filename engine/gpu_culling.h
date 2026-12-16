#pragma once

#include "vk_context.h"
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)
#include <cstdint>

// GPU-driven frustum + occlusion culling via compute shader.
// Reads object bounds from an SSBO, tests against the view-projection frustum
// and an optional Hi-Z depth pyramid, then atomically appends visible draw
// indices to an output buffer for indirect rendering.

struct GPUCullObjectData {
    float center[4];        // xyz = world center, w = radius
    float aabbMin[4];       // xyz = AABB min, w = unused
    float aabbMax[4];       // xyz = AABB max, w = unused
    uint32_t drawIndex;     // index into the indirect draw command buffer
    uint32_t padding[3];
};

struct GPUCullParams {
    float viewProj[16];     // combined view-projection matrix
    float frustumPlanes[24]; // 6 planes, each vec4 (normal.xyz, distance)
    float cameraPos[4];     // xyz = camera position, w = unused
    uint32_t objectCount;   // number of objects to cull
    uint32_t enableHiZ;     // 1 = use Hi-Z occlusion, 0 = frustum only
    float hiZWidth;         // Hi-Z pyramid width (mip 0)
    float hiZHeight;        // Hi-Z pyramid height (mip 0)
};

class GPUCulling {
public:
    void init(VulkanContext* ctx, uint32_t maxObjects);
    void cleanup();

    // Upload object bounds for this frame. Must be called before dispatch.
    void updateObjectData(const GPUCullObjectData* objects, uint32_t count, uint32_t frameIndex);

    // Set culling parameters (frustum planes, camera, etc.)
    void updateParams(const GPUCullParams& params, uint32_t frameIndex);

    // Record compute dispatch into command buffer.
    // After dispatch, the visible-index buffer contains atomically compacted
    // draw indices, and the count buffer holds the number of visible objects.
    void recordDispatch(VkCommandBuffer cmd, uint32_t objectCount, uint32_t frameIndex);

    // Read back the visible count from the previous frame (CPU-side).
    uint32_t readVisibleCount(uint32_t frameIndex) const;

    // Access the visible-index output buffer (for building indirect draws).
    VkBuffer visibleIndexBuffer(uint32_t frameIndex) const { return _visibleIndexBuffer[frameIndex]; }

    // Access the atomic counter buffer.
    VkBuffer counterBuffer(uint32_t frameIndex) const { return _counterBuffer[frameIndex]; }

    uint32_t maxObjects() const { return _maxObjects; }

    // Pipeline accessor (non-null = shader loaded, ready to dispatch)
    VkPipeline pipeline() const { return _pipeline; }

    // Bind the indirect draw command buffer (binding 4) for instanceCount zeroing.
    // Must be called after init() and before first dispatch.
    void setIndirectBuffer(VkBuffer indirectBuf, VkDeviceSize size, uint32_t frameIndex);

private:
    VulkanContext* _ctx = nullptr;
    uint32_t _maxObjects = 0;

    static constexpr int FRAMES_IN_FLIGHT = kEngineFramesInFlight;  // SHARED-CLOCK alias

    // Compute pipeline
    VkPipelineLayout _pipelineLayout = VK_NULL_HANDLE;
    VkPipeline       _pipeline = VK_NULL_HANDLE;
    VkDescriptorSetLayout _descSetLayout = VK_NULL_HANDLE;
    VkDescriptorPool _descPool = VK_NULL_HANDLE;
    VkDescriptorSet  _descSets[FRAMES_IN_FLIGHT] = {};

    // Object data SSBO (input: bounding spheres + AABB per object)
    VkBuffer       _objectBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _objectMemory[FRAMES_IN_FLIGHT] = {};
    void*          _objectMapped[FRAMES_IN_FLIGHT] = {};

    // Cull params UBO
    VkBuffer       _paramsBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _paramsMemory[FRAMES_IN_FLIGHT] = {};
    void*          _paramsMapped[FRAMES_IN_FLIGHT] = {};

    // Visible index output SSBO (compacted list of visible draw indices)
    VkBuffer       _visibleIndexBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _visibleIndexMemory[FRAMES_IN_FLIGHT] = {};

    // Atomic counter buffer (uint32_t count of visible objects)
    VkBuffer       _counterBuffer[FRAMES_IN_FLIGHT] = {};
    VkDeviceMemory _counterMemory[FRAMES_IN_FLIGHT] = {};
    void*          _counterMapped[FRAMES_IN_FLIGHT] = {};

    void createBuffers();
    void createComputePipeline();
    void createDescriptors();
};
