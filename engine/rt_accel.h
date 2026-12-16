#pragma once

#include "vk_context.h"
#include "renderer_types.h"

#include <vector>
#include <unordered_map>
#include <cstdint>

// ======================================================================
// RTAccel -- Vulkan ray tracing acceleration structure management
//
// Manages BLAS (Bottom-Level Acceleration Structure) per unique mesh
// and a single TLAS (Top-Level Acceleration Structure) rebuilt each
// frame from the current draw list transforms.
//
// Requires VK_KHR_acceleration_structure + VK_KHR_ray_tracing_pipeline.
// Gracefully falls back (no-op) when RT hardware is unavailable.
// ======================================================================

// Per-BLAS tracking (one per unique vertex+index buffer pair)
struct BLASEntry {
    VkAccelerationStructureKHR accel = VK_NULL_HANDLE;
    VkBuffer buffer = VK_NULL_HANDLE;
    VkDeviceMemory memory = VK_NULL_HANDLE;
    VkDeviceAddress deviceAddress = 0;
    uint64_t key = 0;  // hash of (vertexBuffer, indexBuffer)
};

// Per-instance data for TLAS build
struct RTInstance {
    float transform[12];   // 3x4 row-major transform
    uint32_t blasIndex;    // index into _blasEntries
    uint32_t customIndex;  // SBT offset / material index
    uint8_t mask;          // visibility mask
    uint8_t flags;         // VkGeometryInstanceFlagsKHR
};

class RTAccel {
public:
    void init(VulkanContext* ctx);
    void cleanup();

    // Query device RT support (call after physical device selection)
    bool isSupported() const { return _rtSupported; }

    // Build BLAS for a mesh (idempotent -- skips if already built)
    // Returns BLAS index for use in TLAS instances
    uint32_t getOrCreateBLAS(BufferHandle vertexBuffer, BufferHandle indexBuffer,
                              VkBuffer vkVertBuf, VkBuffer vkIdxBuf,
                              uint32_t vertexCount, uint32_t vertexStride,
                              uint32_t indexCount, bool index32);

    // Rebuild TLAS from current frame's instances
    void buildTLAS(const std::vector<RTInstance>& instances);

    // Getters for shader binding
    VkAccelerationStructureKHR tlas() const { return _tlas; }

    // RT pipeline properties (for SBT sizing)
    uint32_t shaderGroupHandleSize() const { return _rtProps.shaderGroupHandleSize; }
    uint32_t shaderGroupHandleAlignment() const { return _rtProps.shaderGroupHandleAlignment; }
    uint32_t shaderGroupBaseAlignment() const { return _rtProps.shaderGroupBaseAlignment; }
    uint32_t maxRayRecursionDepth() const { return _rtProps.maxRayRecursionDepth; }

    // Function pointers for RT extension (loaded dynamically)
    PFN_vkGetAccelerationStructureBuildSizesKHR vkGetAccelerationStructureBuildSizesKHR = nullptr;
    PFN_vkCreateAccelerationStructureKHR vkCreateAccelerationStructureKHR = nullptr;
    PFN_vkDestroyAccelerationStructureKHR vkDestroyAccelerationStructureKHR = nullptr;
    PFN_vkCmdBuildAccelerationStructuresKHR vkCmdBuildAccelerationStructuresKHR = nullptr;
    PFN_vkGetAccelerationStructureDeviceAddressKHR vkGetAccelerationStructureDeviceAddressKHR = nullptr;
    PFN_vkGetBufferDeviceAddress vkGetBufferDeviceAddress_fn = nullptr;
    PFN_vkCreateRayTracingPipelinesKHR vkCreateRayTracingPipelinesKHR = nullptr;
    PFN_vkGetRayTracingShaderGroupHandlesKHR vkGetRayTracingShaderGroupHandlesKHR = nullptr;
    PFN_vkCmdTraceRaysKHR vkCmdTraceRaysKHR = nullptr;

    // Get buffer device address (needed by RTShadows/RTReflections for SBT)
    VkDeviceAddress getBufferDeviceAddress(VkBuffer buffer);

private:
    VulkanContext* _ctx = nullptr;
    bool _rtSupported = false;

    // RT pipeline properties
    VkPhysicalDeviceRayTracingPipelinePropertiesKHR _rtProps = {};

    // BLAS cache (key = hash of vertexBuffer + indexBuffer handles)
    std::vector<BLASEntry> _blasEntries;
    std::unordered_map<uint64_t, uint32_t> _blasMap;  // key -> index

    // TLAS
    VkAccelerationStructureKHR _tlas = VK_NULL_HANDLE;
    VkBuffer _tlasBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _tlasMemory = VK_NULL_HANDLE;

    // Instance buffer (for TLAS build input)
    VkBuffer _instanceBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _instanceMemory = VK_NULL_HANDLE;
    uint32_t _instanceCapacity = 0;

    // Scratch buffer (reused across builds)
    VkBuffer _scratchBuffer = VK_NULL_HANDLE;
    VkDeviceMemory _scratchMemory = VK_NULL_HANDLE;
    VkDeviceSize _scratchSize = 0;

    // Helpers
    bool queryRTSupport();
    void loadFunctionPointers();
    void createBuffer(VkDeviceSize size, VkBufferUsageFlags usage,
                      VkMemoryPropertyFlags properties,
                      VkBuffer& buffer, VkDeviceMemory& memory);
    void ensureScratchBuffer(VkDeviceSize requiredSize);
    void ensureInstanceBuffer(uint32_t instanceCount);
};
